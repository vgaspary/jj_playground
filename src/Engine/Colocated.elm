module Engine.Colocated exposing
    ( ColocatedRepo
    , applyCommitWithDescription
    , applyDescription
    , applyResolve
    , initColocate
    , projectJjToGit
    , removeJjDir
    , runColocatedGit
    , runColocatedJj
    , syncJjToGit
    )

import Dict exposing (Dict)
import Engine.Git as Git exposing (GitCommit, GitHead(..), GitRepo)
import Engine.Hash as Hash
import Engine.Jj as Jj exposing (JjCommit, JjRepo)
import Engine.Types
    exposing
        ( AnsiColor(..)
        , CommandResult
        , FileState(..)
        , ansi
        , bold
        , dim
        , errorLines
        , plain
        , resultWithLines
        )
import Set


type alias ColocatedRepo =
    { git : GitRepo
    , jj : Maybe JjRepo
    , gitSawLogAfterColocate : Bool
    , jjRemoved : Bool
    }


{-| Initialize jujutsu on top of an existing Git repo (`jj git init --colocate`).
-}
initColocate : ColocatedRepo -> ( ColocatedRepo, CommandResult )
initColocate col =
    case col.jj of
        Just _ ->
            ( col, resultWithLines [ plain "This repository is already colocated with jj." ] )

        Nothing ->
            let
                git =
                    col.git

                -- Deterministic changeId mapping from Git SHA -> reverse-hex changeId
                shaToChange sha =
                    Hash.changeIdFromSeed ("colocate:" ++ sha)

                headSha =
                    Git.headCommitId git

                -- Ancestors of remoteBranches are considered immutable
                immutableShas =
                    Dict.values git.remoteBranches
                        |> List.foldl
                            (\start acc ->
                                collectAncestors git start acc
                            )
                            Set.empty

                jjCommits =
                    Dict.values git.commits
                        |> List.foldl
                            (\gc acc ->
                                let
                                    chgId =
                                        shaToChange gc.id

                                    jc : JjCommit
                                    jc =
                                        { changeId = chgId
                                        , commitId = gc.id ++ "0" |> String.left 8
                                        , parents = List.map shaToChange gc.parents
                                        , description = gc.message
                                        , files = Dict.map (\_ v -> Clean v) gc.files
                                        , immutable = Set.member gc.id immutableShas
                                        , timestamp = gc.timestamp
                                        }
                                in
                                Dict.insert chgId jc acc
                            )
                            Dict.empty

                bookmarks =
                    Dict.map (\_ sha -> shaToChange sha) git.branches

                remoteBookmarks =
                    Dict.foldl
                        (\k sha acc ->
                            let
                                name =
                                    if String.startsWith "origin/" k then
                                        String.dropLeft 7 k ++ "@origin"

                                    else
                                        k
                            in
                            Dict.insert name (shaToChange sha) acc
                        )
                        Dict.empty
                        git.remoteBranches

                headChgId =
                    shaToChange headSha

                headFiles =
                    Dict.get headSha git.commits
                        |> Maybe.map .files
                        |> Maybe.withDefault Dict.empty

                wcChgId =
                    Hash.changeIdFromSeed ("colocate-wc:" ++ headSha)

                wcCommit : JjCommit
                wcCommit =
                    { changeId = wcChgId
                    , commitId = Hash.commitIdFromSeed wcChgId
                    , parents = [ headChgId ]
                    , description = ""
                    , files = Dict.map (\_ v -> Clean v) headFiles
                    , immutable = False
                    , timestamp = git.stepCounter + 10
                    }

                trackedBookmarks =
                    Dict.keys bookmarks
                        |> List.filter (\n -> Dict.member (n ++ "@origin") remoteBookmarks)
                        |> Set.fromList

                jjRepo : JjRepo
                jjRepo =
                    { commits = Dict.insert wcChgId wcCommit jjCommits
                    , workingCopyId = wcChgId
                    , bookmarks = bookmarks
                    , remoteBookmarks = remoteBookmarks
                    , trackedBookmarks = trackedBookmarks
                    , remoteUpstream = Nothing
                    , opLog = []
                    , undoCursor = Nothing
                    , stepCounter = git.stepCounter + 11
                    }
                        |> Jj.recordOp "git init --colocate"
            in
            ( { col | jj = Just jjRepo, jjRemoved = False }
            , resultWithLines
                [ [ bold BrightGreen "Initialized repo in \".jj\" (colocated with \".git\")!" ]
                , [ ansi Cyan "Imported existing Git commits & branches as jj bookmarks." ]
                , [ dim "Both 'jj' and 'git' now operate on the exact same repository." ]
                ]
            )


collectAncestors : GitRepo -> String -> Set.Set String -> Set.Set String
collectAncestors git start visited =
    if start == "" || Set.member start visited then
        visited

    else
        let
            parents =
                Dict.get start git.commits
                    |> Maybe.map .parents
                    |> Maybe.withDefault []
        in
        List.foldl (collectAncestors git) (Set.insert start visited) parents


{-| Remove `.jj` directory, leaving the underlying Git repository 100% intact.
-}
removeJjDir : ColocatedRepo -> ( ColocatedRepo, CommandResult )
removeJjDir col =
    case col.jj of
        Nothing ->
            ( col, errorLines "No .jj directory found." )

        Just _ ->
            let
                syncedGit =
                    syncJjToGit col.git (Maybe.withDefault (emptyJj) col.jj)

                restoredHead =
                    if Dict.member "master" syncedGit.branches then
                        Attached "master"

                    else if Dict.member "main" syncedGit.branches then
                        Attached "main"

                    else
                        syncedGit.head
            in
            ( { col
                | jj = Nothing
                , git = { syncedGit | head = restoredHead }
                , jjRemoved = True
              }
            , resultWithLines
                [ [ ansi Yellow "Removed .jj/ directory." ]
                , [ ansi Green "Your .git/ repository is completely intact — run 'git log --oneline' to verify!" ]
                ]
            )


emptyJj : JjRepo
emptyJj =
    { commits = Dict.empty
    , workingCopyId = ""
    , bookmarks = Dict.empty
    , remoteBookmarks = Dict.empty
    , trackedBookmarks = Set.empty
    , remoteUpstream = Nothing
    , opLog = []
    , undoCursor = Nothing
    , stepCounter = 0
    }


{-| Project any JjRepo into its live equivalent GitRepo for display.
-}
projectJjToGit : JjRepo -> GitRepo
projectJjToGit jj =
    let
        emptyGit : GitRepo
        emptyGit =
            { commits = Dict.empty
            , branches = Dict.empty
            , remoteBranches = Dict.empty
            , remoteCommits = Dict.empty
            , head = Detached ""
            , index = Dict.empty
            , workingTree = Dict.empty
            , stashes = []
            , reflog = []
            , rebaseState = Nothing
            , stepCounter = 0
            }
    in
    syncJjToGit emptyGit jj


{-| Sync a jj repo's DAG and bookmarks back into the colocated Git repo so `git log` / `git status` reflect jj edits.
-}
syncJjToGit : GitRepo -> JjRepo -> GitRepo
syncJjToGit git jj =
    let
        toGitSha chgId =
            case Dict.get chgId jj.commits of
                Just jc ->
                    String.left 7 jc.commitId

                Nothing ->
                    String.left 7 chgId

        gitCommits =
            Dict.values jj.commits
                |> List.filter (\jc -> jc.changeId /= jj.workingCopyId || not (Jj.isCommitEmpty jc jj))
                |> List.foldl
                    (\jc acc ->
                        let
                            sha =
                                String.left 7 jc.commitId

                            gc : GitCommit
                            gc =
                                { id = sha
                                , parents = List.map toGitSha jc.parents
                                , message =
                                    if jc.description == "" then
                                        "(no description set)"

                                    else
                                        jc.description
                                , files = Engine.Types.fileTreeToCleanDict jc.files
                                , timestamp = jc.timestamp
                                }
                        in
                        Dict.insert sha gc acc
                    )
                    Dict.empty

        gitBranches =
            Dict.map (\_ chgId -> toGitSha chgId) jj.bookmarks

        gitRemotes =
            Dict.foldl
                (\name chgId acc ->
                    let
                        gitName =
                            if String.endsWith "@origin" name then
                                "origin/" ++ String.dropRight 7 name

                            else
                                name
                    in
                    Dict.insert gitName (toGitSha chgId) acc
                )
                Dict.empty
                jj.remoteBookmarks

        headSha =
            case Jj.workingCopyCommit jj of
                Just wc ->
                    if Jj.isCommitEmpty wc jj then
                        List.head wc.parents
                            |> Maybe.map toGitSha
                            |> Maybe.withDefault (Git.headCommitId git)

                    else
                        String.left 7 wc.commitId

                Nothing ->
                    Git.headCommitId git

        headFiles =
            Dict.get headSha gitCommits
                |> Maybe.map .files
                |> Maybe.withDefault git.index
    in
    { git
        | commits = gitCommits
        , branches = gitBranches
        , remoteBranches = gitRemotes
        , head = Detached headSha
        , index = headFiles
        , workingTree = Dict.map (\_ v -> Clean v) headFiles
        , stepCounter = max git.stepCounter jj.stepCounter
    }


runColocatedJj : List String -> ColocatedRepo -> ( ColocatedRepo, CommandResult )
runColocatedJj args col =
    case args of
        [ "git", "init", "--colocate" ] ->
            initColocate col

        [ "git", "init" ] ->
            initColocate col

        _ ->
            case col.jj of
                Nothing ->
                    ( col
                    , errorLines "This repo is currently a plain Git repo. Run 'jj git init --colocate' first!"
                    )

                Just jjRepo ->
                    let
                        ( nextJj, res ) =
                            Jj.runJjCommand args jjRepo

                        nextGit =
                            syncJjToGit col.git nextJj
                    in
                    ( { col | jj = Just nextJj, git = nextGit }, res )


applyDescription : String -> String -> ColocatedRepo -> ( ColocatedRepo, CommandResult )
applyDescription cid rawText col =
    case col.jj of
        Nothing ->
            ( col, errorLines "Not in a colocated jj repo." )

        Just jjRepo ->
            let
                ( nextJj, res ) =
                    Jj.applyDescription cid rawText jjRepo

                nextGit =
                    syncJjToGit col.git nextJj
            in
            ( { col | jj = Just nextJj, git = nextGit }, res )


applyCommitWithDescription : String -> ColocatedRepo -> ( ColocatedRepo, CommandResult )
applyCommitWithDescription rawText col =
    case col.jj of
        Nothing ->
            ( col, errorLines "Not in a colocated jj repo." )

        Just jjRepo ->
            let
                ( nextJj, res ) =
                    Jj.applyCommitWithDescription rawText jjRepo

                nextGit =
                    syncJjToGit col.git nextJj
            in
            ( { col | jj = Just nextJj, git = nextGit }, res )


applyResolve : String -> String -> String -> ColocatedRepo -> ( ColocatedRepo, CommandResult )
applyResolve cid path resolvedText col =
    case col.jj of
        Nothing ->
            ( col, errorLines "Not in a colocated jj repo." )

        Just jjRepo ->
            let
                ( nextJj, res ) =
                    Jj.applyResolve cid path resolvedText jjRepo

                nextGit =
                    syncJjToGit col.git nextJj
            in
            ( { col | jj = Just nextJj, git = nextGit }, res )


runColocatedGit : List String -> ColocatedRepo -> ( ColocatedRepo, CommandResult )
runColocatedGit args col =
    let
        ( nextGit, res ) =
            Git.runGitCommand args col.git

        sawLog =
            col.gitSawLogAfterColocate
                || (col.jj /= Nothing && List.head args == Just "log")
    in
    ( { col | git = nextGit, gitSawLogAfterColocate = sawLog }, res )
