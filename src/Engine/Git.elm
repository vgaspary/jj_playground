module Engine.Git exposing
    ( GitCommit
    , GitHead(..)
    , GitRepo
    , RebaseState
    , ReflogEntry
    , StashEntry
    , applyInteractiveRebase
    , deleteWorkingFile
    , editWorkingFile
    , headCommitId
    , headLabel
    , isDirty
    , isStaged
    , resolveRef
    , runGitCommand
    , stagedFiles
    , topoSortNewestFirst
    , touchWorkingFile
    , workingDiffLines
    , stagedDiffLines
    , commitDiffLines
    , dirtyFiles
    , conflictedFiles
    )

import Dict exposing (Dict)
import Engine.Hash as Hash
import Engine.Merge as Merge
import Engine.Types
    exposing
        ( AnsiColor(..)
        , CommandResult
        , FileState(..)
        , FileTree
        , RepoMode(..)
        , TermLine
        , TodoAction(..)
        , TodoItem
        , UiAction(..)
        , ansi
        , blankLine
        , bold
        , dim
        , emptyResult
        , errorLines
        , plain
        , resultWithLines
        )
import Set exposing (Set)


type alias GitCommit =
    { id : String
    , parents : List String
    , message : String
    , files : Dict String String
    , timestamp : Int
    }


type GitHead
    = Attached String
    | Detached String


type alias StashEntry =
    { message : String
    , index : Dict String String
    , workingTree : FileTree
    , branch : String
    }


type alias RebaseState =
    { onto : String
    , originalBranch : Maybe String
    , remaining : List GitCommit -- oldest-first commits still to replay
    , current : Maybe GitCommit
    , currentTip : String
    , conflicted : Bool
    , isInteractiveEdit : Bool
    , pendingActions : List ( TodoAction, GitCommit )
    }


type alias ReflogEntry =
    { target : String
    , action : String
    }


type alias GitRepo =
    { commits : Dict String GitCommit
    , branches : Dict String String
    , remoteBranches : Dict String String
    , remoteCommits : Dict String GitCommit
    , head : GitHead
    , index : Dict String String
    , workingTree : FileTree
    , stashes : List StashEntry
    , rebaseState : Maybe RebaseState
    , reflog : List ReflogEntry
    , stepCounter : Int
    }


headCommitId : GitRepo -> String
headCommitId repo =
    case repo.head of
        Attached branch ->
            Dict.get branch repo.branches |> Maybe.withDefault ""

        Detached id ->
            id


headLabel : GitRepo -> String
headLabel repo =
    case repo.head of
        Attached branch ->
            branch

        Detached id ->
            "HEAD@" ++ String.left 7 id


headFiles : GitRepo -> Dict String String
headFiles repo =
    Dict.get (headCommitId repo) repo.commits
        |> Maybe.map .files
        |> Maybe.withDefault Dict.empty


dirtyFiles : GitRepo -> List String
dirtyFiles repo =
    let
        allPaths =
            Set.union (Set.fromList (Dict.keys repo.index)) (Set.fromList (Dict.keys repo.workingTree))
                |> Set.toList
    in
    List.filter
        (\p ->
            case ( Dict.get p repo.index, Dict.get p repo.workingTree ) of
                ( Just idx, Just (Clean wt) ) ->
                    idx /= wt

                ( Just _, Just (Conflict _) ) ->
                    True

                ( Nothing, Just _ ) ->
                    True

                ( Just _, Nothing ) ->
                    True

                ( Nothing, Nothing ) ->
                    False
        )
        allPaths


stagedFiles : GitRepo -> List String
stagedFiles repo =
    let
        hf =
            headFiles repo

        allPaths =
            Set.union (Set.fromList (Dict.keys hf)) (Set.fromList (Dict.keys repo.index))
                |> Set.toList
    in
    List.filter (\p -> Dict.get p hf /= Dict.get p repo.index) allPaths


conflictedFiles : GitRepo -> List String
conflictedFiles repo =
    Dict.toList repo.workingTree
        |> List.filterMap
            (\( p, st ) ->
                case st of
                    Conflict _ ->
                        Just p

                    Clean _ ->
                        Nothing
            )


isDirty : GitRepo -> Bool
isDirty repo =
    not (List.isEmpty (dirtyFiles repo))


isStaged : GitRepo -> Bool
isStaged repo =
    not (List.isEmpty (stagedFiles repo))


editWorkingFile : String -> String -> GitRepo -> GitRepo
editWorkingFile path content repo =
    { repo | workingTree = Dict.insert path (Clean content) repo.workingTree }


touchWorkingFile : String -> GitRepo -> GitRepo
touchWorkingFile path repo =
    if Dict.member path repo.workingTree then
        repo

    else
        { repo | workingTree = Dict.insert path (Clean "") repo.workingTree }


deleteWorkingFile : String -> GitRepo -> GitRepo
deleteWorkingFile path repo =
    { repo | workingTree = Dict.remove path repo.workingTree }


workingDiffLines : GitRepo -> List TermLine
workingDiffLines repo =
    let
        allPaths =
            Set.union (Set.fromList (Dict.keys repo.index)) (Set.fromList (Dict.keys repo.workingTree))
                |> Set.toList
    in
    List.concatMap
        (\p ->
            let
                oldTxt =
                    Dict.get p repo.index |> Maybe.withDefault ""

                newTxt =
                    Dict.get p repo.workingTree
                        |> Maybe.map (Engine.Types.fileToDisplayText GitMode)
                        |> Maybe.withDefault ""
            in
            Merge.unifiedDiff p oldTxt newTxt
        )
        allPaths


stagedDiffLines : GitRepo -> List TermLine
stagedDiffLines repo =
    let
        hf =
            headFiles repo

        allPaths =
            Set.union (Set.fromList (Dict.keys hf)) (Set.fromList (Dict.keys repo.index))
                |> Set.toList
    in
    List.concatMap
        (\p ->
            let
                oldTxt =
                    Dict.get p hf |> Maybe.withDefault ""

                newTxt =
                    Dict.get p repo.index |> Maybe.withDefault ""
            in
            Merge.unifiedDiff p oldTxt newTxt
        )
        allPaths


commitDiffLines : String -> GitRepo -> List TermLine
commitDiffLines commitId repo =
    case Dict.get commitId repo.commits of
        Nothing ->
            []

        Just c ->
            let
                parentFiles =
                    case c.parents of
                        pId :: _ ->
                            Dict.get pId repo.commits
                                |> Maybe.map .files
                                |> Maybe.withDefault Dict.empty

                        [] ->
                            Dict.empty

                allPaths =
                    Set.union (Set.fromList (Dict.keys parentFiles)) (Set.fromList (Dict.keys c.files))
                        |> Set.toList
            in
            List.concatMap
                (\p ->
                    let
                        oldTxt =
                            Dict.get p parentFiles |> Maybe.withDefault ""

                        newTxt =
                            Dict.get p c.files |> Maybe.withDefault ""
                    in
                    Merge.unifiedDiff p oldTxt newTxt
                )
                allPaths


resolveRef : String -> GitRepo -> Maybe String
resolveRef raw repo =
    let
        trimmed =
            String.trim raw

        parseTilde str =
            case String.split "~" str of
                [ base, nStr ] ->
                    String.toInt nStr
                        |> Maybe.andThen
                            (\n ->
                                resolveBase base
                                    |> Maybe.map (\cid -> walkFirstParent n cid repo)
                            )

                _ ->
                    Nothing

        parseCaret str =
            if String.endsWith "^" str then
                let
                    carets =
                        countTrailingCarets str

                    base =
                        String.dropRight carets str
                in
                resolveBase base
                    |> Maybe.map (\cid -> walkFirstParent carets cid repo)

            else
                Nothing

        resolveBase base =
            if base == "HEAD" || base == "@" then
                let
                    h =
                        headCommitId repo
                in
                if h == "" then
                    Nothing

                else
                    Just h

            else if Dict.member base repo.branches then
                Dict.get base repo.branches

            else if Dict.member base repo.remoteBranches then
                Dict.get base repo.remoteBranches

            else if Dict.member base repo.commits then
                Just base

            else
                -- Unique prefix match on commit ID
                let
                    matches =
                        Dict.keys repo.commits
                            |> List.filter (\id -> String.startsWith base id)
                in
                case matches of
                    [ single ] ->
                        Just single

                    _ ->
                        Nothing
    in
    if String.contains "~" trimmed then
        parseTilde trimmed

    else if String.endsWith "^" trimmed then
        parseCaret trimmed

    else
        resolveBase trimmed


countTrailingCarets : String -> Int
countTrailingCarets s =
    if String.endsWith "^" s then
        1 + countTrailingCarets (String.dropRight 1 s)

    else
        0


walkFirstParent : Int -> String -> GitRepo -> String
walkFirstParent steps cid repo =
    if steps <= 0 then
        cid

    else
        case Dict.get cid repo.commits |> Maybe.andThen (\c -> List.head c.parents) of
            Just p ->
                walkFirstParent (steps - 1) p repo

            Nothing ->
                cid


ancestorsOf : String -> GitRepo -> Set String
ancestorsOf start repo =
    let
        loop frontier visited =
            case frontier of
                [] ->
                    visited

                x :: xs ->
                    if Set.member x visited then
                        loop xs visited

                    else
                        let
                            parents =
                                Dict.get x repo.commits
                                    |> Maybe.map .parents
                                    |> Maybe.withDefault []
                        in
                        loop (parents ++ xs) (Set.insert x visited)
    in
    if start == "" then
        Set.empty

    else
        loop [ start ] Set.empty


commonAncestor : String -> String -> GitRepo -> Maybe String
commonAncestor a b repo =
    let
        ancA =
            ancestorsOf a repo

        bfs frontier visited =
            case frontier of
                [] ->
                    Nothing

                x :: xs ->
                    if Set.member x ancA then
                        Just x

                    else if Set.member x visited then
                        bfs xs visited

                    else
                        let
                            parents =
                                Dict.get x repo.commits
                                    |> Maybe.map .parents
                                    |> Maybe.withDefault []
                        in
                        bfs (xs ++ parents) (Set.insert x visited)
    in
    bfs [ b ] Set.empty


topoSortNewestFirst : GitRepo -> List GitCommit
topoSortNewestFirst repo =
    Dict.values repo.commits
        |> List.sortBy (\c -> -c.timestamp)


{-| Oldest-first list of commits reachable from `tip` but NOT from `base`.
-}
commitsBetween : String -> String -> GitRepo -> List GitCommit
commitsBetween base tip repo =
    let
        baseAnc =
            ancestorsOf base repo

        tipAnc =
            ancestorsOf tip repo

        diffIds =
            Set.diff tipAnc baseAnc
    in
    Dict.values repo.commits
        |> List.filter (\c -> Set.member c.id diffIds)
        |> List.sortBy .timestamp


cleanDictToTree : Dict String String -> FileTree
cleanDictToTree d =
    Dict.map (\_ v -> Clean v) d


treeToCleanDict : FileTree -> Dict String String
treeToCleanDict tree =
    Dict.foldl
        (\k v acc ->
            case v of
                Clean s ->
                    Dict.insert k s acc

                Conflict _ ->
                    acc
        )
        Dict.empty
        tree


addReflog : String -> String -> GitRepo -> GitRepo
addReflog target action repo =
    { repo | reflog = { target = target, action = action } :: repo.reflog }


nextSha : String -> GitRepo -> ( String, GitRepo )
nextSha label repo =
    let
        n =
            repo.stepCounter + 1

        sha =
            Hash.gitShaFromSeed (label ++ ":" ++ String.fromInt n)
    in
    ( sha, { repo | stepCounter = n } )



-- COMMAND DISPATCH


runGitCommand : List String -> GitRepo -> ( GitRepo, CommandResult )
runGitCommand args repo =
    case args of
        [] ->
            ( repo, errorLines "usage: git <command> [<args>]. Try 'git status', 'git log --oneline', or 'help'." )

        "status" :: _ ->
            ( repo, cmdStatus repo )

        "diff" :: rest ->
            ( repo, cmdDiff rest repo )

        "log" :: rest ->
            ( repo, cmdLog rest repo )

        "add" :: rest ->
            cmdAdd rest repo

        "commit" :: rest ->
            cmdCommit rest repo

        "switch" :: rest ->
            cmdSwitch rest repo

        "checkout" :: rest ->
            cmdCheckout rest repo

        "branch" :: rest ->
            cmdBranch rest repo

        "stash" :: rest ->
            cmdStash rest repo

        "reset" :: rest ->
            cmdReset rest repo

        "rebase" :: rest ->
            cmdRebase rest repo

        "cherry-pick" :: rest ->
            cmdCherryPick rest repo

        "reflog" :: _ ->
            ( repo, cmdReflog repo )

        "fetch" :: _ ->
            cmdFetch repo

        "push" :: rest ->
            cmdPush rest repo

        unknown :: _ ->
            ( repo, errorLines ("git: '" ++ unknown ++ "' is not supported in this toy shell. Try: status, diff, log, add, commit, switch, checkout, branch, stash, reset, rebase, cherry-pick, reflog, fetch, push.") )


cmdStatus : GitRepo -> CommandResult
cmdStatus repo =
    let
        headLine =
            case repo.head of
                Attached b ->
                    [ ansi Default "On branch ", bold Green b ]

                Detached id ->
                    [ bold Yellow ("HEAD detached at " ++ id) ]

        rebaseBanner =
            case repo.rebaseState of
                Just rs ->
                    [ [ bold Yellow ("interactive rebase in progress; onto " ++ rs.onto) ]
                    , if rs.conflicted then
                        [ ansi Red "  Fix conflicts and run 'git add <file>' then 'git rebase --continue'" ]

                      else if rs.isInteractiveEdit then
                        [ ansi Yellow "  Stopped for editing. Amend with 'git commit --amend', then 'git rebase --continue'" ]

                      else
                        [ ansi Yellow "  Run 'git rebase --continue' or 'git rebase --abort'" ]
                    , blankLine
                    ]

                Nothing ->
                    []

        conflicts =
            conflictedFiles repo

        conflictBlock =
            if List.isEmpty conflicts then
                []

            else
                [ [ bold Red "Unmerged paths:" ] ]
                    ++ List.map (\p -> [ ansi Red ("        both modified:   " ++ p) ]) conflicts
                    ++ [ blankLine ]

        staged =
            stagedFiles repo

        stagedBlock =
            if List.isEmpty staged then
                []

            else
                let
                    hf =
                        headFiles repo
                in
                [ [ ansi Default "Changes to be committed:" ] ]
                    ++ List.map
                        (\p ->
                            let
                                tag =
                                    if Dict.member p hf then
                                        if Dict.member p repo.index then
                                            "modified:   "

                                        else
                                            "deleted:    "

                                    else
                                        "new file:   "
                            in
                            [ ansi Green ("        " ++ tag ++ p) ]
                        )
                        staged
                    ++ [ blankLine ]

        dirty =
            List.filter (\p -> not (List.member p conflicts)) (dirtyFiles repo)

        dirtyBlock =
            if List.isEmpty dirty then
                []

            else
                [ [ ansi Default "Changes not staged for commit / untracked:" ] ]
                    ++ List.map
                        (\p ->
                            let
                                tag =
                                    if Dict.member p repo.index then
                                        if Dict.member p repo.workingTree then
                                            "modified:   "

                                        else
                                            "deleted:    "

                                    else
                                        "untracked:  "
                            in
                            [ ansi Red ("        " ++ tag ++ p) ]
                        )
                        dirty
                    ++ [ blankLine ]

        stashNote =
            if List.isEmpty repo.stashes then
                []

            else
                [ [ dim ("(" ++ String.fromInt (List.length repo.stashes) ++ " stash entry/entries on stash stack)") ] ]

        cleanNote =
            if List.isEmpty conflicts && List.isEmpty staged && List.isEmpty dirty then
                [ plain "nothing to commit, working tree clean" ]

            else
                []
    in
    resultWithLines (headLine :: rebaseBanner ++ conflictBlock ++ stagedBlock ++ dirtyBlock ++ cleanNote ++ stashNote)


cmdDiff : List String -> GitRepo -> CommandResult
cmdDiff args repo =
    let
        isStagedFlag =
            List.member "--staged" args || List.member "--cached" args

        lines =
            if isStagedFlag then
                stagedDiffLines repo

            else
                workingDiffLines repo
    in
    if List.isEmpty lines then
        resultWithLines [ [ dim "(no diff)" ] ]

    else
        resultWithLines lines


cmdLog : List String -> GitRepo -> CommandResult
cmdLog args repo =
    let
        oneline =
            List.member "--oneline" args

        showAll =
            List.member "--all" args || List.member "--graph" args

        visibleIds =
            if showAll then
                Dict.keys repo.commits |> Set.fromList

            else
                ancestorsOf (headCommitId repo) repo

        commits =
            topoSortNewestFirst repo
                |> List.filter (\c -> Set.member c.id visibleIds)

        labelsFor cid =
            let
                headTag =
                    case repo.head of
                        Attached b ->
                            if Dict.get b repo.branches == Just cid then
                                [ "HEAD -> " ++ b ]

                            else
                                []

                        Detached h ->
                            if h == cid then
                                [ "HEAD" ]

                            else
                                []

                branchTags =
                    Dict.toList repo.branches
                        |> List.filterMap
                            (\( name, target ) ->
                                if target == cid && repo.head /= Attached name then
                                    Just name

                                else
                                    Nothing
                            )

                remoteTags =
                    Dict.toList repo.remoteBranches
                        |> List.filterMap
                            (\( name, target ) ->
                                if target == cid then
                                    Just name

                                else
                                    Nothing
                            )
            in
            headTag ++ branchTags ++ remoteTags

        formatCommit c =
            let
                tags =
                    labelsFor c.id

                tagSpans =
                    if List.isEmpty tags then
                        []

                    else
                        [ ansi Cyan (" (" ++ String.join ", " tags ++ ")") ]
            in
            if oneline then
                [ [ ansi Yellow ("* " ++ c.id) ]
                    ++ tagSpans
                    ++ [ ansi Default (" " ++ c.message) ]
                ]

            else
                [ [ ansi Yellow ("commit " ++ c.id) ] ++ tagSpans
                , plain ("    " ++ c.message)
                , blankLine
                ]
    in
    resultWithLines (List.concatMap formatCommit commits)


cmdAdd : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdAdd args repo =
    if List.isEmpty args then
        ( repo, errorLines "Nothing specified, nothing added. Try 'git add <file>' or 'git add .'." )

    else
        let
            stageAll =
                List.member "." args || List.member "-A" args || List.member "--all" args

            targets =
                if stageAll then
                    Set.union (Set.fromList (Dict.keys repo.workingTree)) (Set.fromList (Dict.keys repo.index))
                        |> Set.toList

                else
                    args

            stageOne path ( accRepo, errs ) =
                case Dict.get path accRepo.workingTree of
                    Just (Clean content) ->
                        ( { accRepo | index = Dict.insert path content accRepo.index }, errs )

                    Just (Conflict c) ->
                        let
                            text =
                                Engine.Types.fileToDisplayText GitMode (Conflict c)
                        in
                        if Merge.hasConflictMarkers text then
                            ( accRepo, ("Unresolved conflict markers in " ++ path ++ " — resolve first") :: errs )

                        else
                            ( { accRepo | index = Dict.insert path text accRepo.index, workingTree = Dict.insert path (Clean text) accRepo.workingTree }, errs )

                    Nothing ->
                        if Dict.member path accRepo.index then
                            ( { accRepo | index = Dict.remove path accRepo.index }, errs )

                        else
                            ( accRepo, ("pathspec '" ++ path ++ "' did not match any files") :: errs )

            ( nextRepo, errors ) =
                List.foldl stageOne ( repo, [] ) targets
        in
        if List.isEmpty errors then
            ( nextRepo, emptyResult )

        else
            ( nextRepo, errorLines (String.join "; " (List.reverse errors)) )


cmdCommit : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdCommit args repo =
    let
        isAmend =
            List.member "--amend" args

        isAll =
            List.member "-a" args || List.member "-am" args

        isNoEdit =
            List.member "--no-edit" args

        fixupTarget =
            findFlagValue "--fixup" args

        maybeMsg =
            findFlagValue "-m" args
                |> (\m ->
                        case m of
                            Just _ ->
                                m

                            Nothing ->
                                findFlagValue "-am" args
                   )

        repoAfterAutoAdd =
            if isAll then
                Dict.foldl
                    (\p st acc ->
                        case st of
                            Clean s ->
                                if Dict.member p acc.index then
                                    { acc | index = Dict.insert p s acc.index }

                                else
                                    acc

                            Conflict _ ->
                                acc
                    )
                    repo
                    repo.workingTree

            else
                repo

        hasConflict =
            not (List.isEmpty (conflictedFiles repoAfterAutoAdd))
    in
    if hasConflict then
        ( repo, errorLines "You have unmerged paths. Fix conflicts and run 'git add <file>'." )

    else if isAmend then
        let
            oldId =
                headCommitId repoAfterAutoAdd
        in
        case Dict.get oldId repoAfterAutoAdd.commits of
            Nothing ->
                ( repo, errorLines "No HEAD commit to amend." )

            Just oldCommit ->
                let
                    newMsg =
                        case maybeMsg of
                            Just m ->
                                m

                            Nothing ->
                                oldCommit.message

                    ( newId, r1 ) =
                        nextSha newMsg repoAfterAutoAdd

                    newCommit =
                        { id = newId
                        , parents = oldCommit.parents
                        , message = newMsg
                        , files = r1.index
                        , timestamp = r1.stepCounter
                        }

                    r2 =
                        updateHeadCommit newCommit r1
                            |> addReflog newId ("commit (amend): " ++ newMsg)
                in
                ( r2
                , resultWithLines
                    [ [ ansi Green ("[" ++ headLabel r2 ++ " " ++ newId ++ "] "), ansi Default newMsg ]
                    , [ dim " (amended previous commit)" ]
                    ]
                )

    else
        case fixupTarget of
            Just targetRef ->
                case resolveRef targetRef repoAfterAutoAdd of
                    Nothing ->
                        ( repo, errorLines ("Cannot resolve fixup target '" ++ targetRef ++ "'.") )

                    Just targetId ->
                        let
                            targetMsg =
                                Dict.get targetId repoAfterAutoAdd.commits
                                    |> Maybe.map .message
                                    |> Maybe.withDefault targetRef

                            msg =
                                "fixup! " ++ targetMsg
                        in
                        createNormalCommit msg repoAfterAutoAdd

            Nothing ->
                if not (isStaged repoAfterAutoAdd) then
                    ( repo, errorLines "Nothing added to commit (use 'git add <file>' first)." )

                else
                    case maybeMsg of
                        Just msg ->
                            createNormalCommit msg repoAfterAutoAdd

                        Nothing ->
                            if isNoEdit then
                                createNormalCommit "WIP commit" repoAfterAutoAdd

                            else
                                ( repo, errorLines "Please supply a commit message with -m \"...\"." )


createNormalCommit : String -> GitRepo -> ( GitRepo, CommandResult )
createNormalCommit msg repo =
    let
        parentId =
            headCommitId repo

        ( newId, r1 ) =
            nextSha msg repo

        newCommit =
            { id = newId
            , parents =
                if parentId == "" then
                    []

                else
                    [ parentId ]
            , message = msg
            , files = r1.index
            , timestamp = r1.stepCounter
            }

        r2 =
            updateHeadCommit newCommit r1
                |> addReflog newId ("commit: " ++ msg)
    in
    ( r2
    , resultWithLines
        [ [ ansi Green ("[" ++ headLabel r2 ++ " " ++ newId ++ "] "), ansi Default msg ]
        ]
    )


updateHeadCommit : GitCommit -> GitRepo -> GitRepo
updateHeadCommit commit repo =
    let
        commits =
            Dict.insert commit.id commit repo.commits
    in
    case repo.head of
        Attached branch ->
            { repo
                | commits = commits
                , branches = Dict.insert branch commit.id repo.branches
            }

        Detached _ ->
            { repo
                | commits = commits
                , head = Detached commit.id
            }


cmdSwitch : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdSwitch args repo =
    case args of
        "-c" :: newBranch :: rest ->
            let
                startPoint =
                    case rest of
                        ref :: _ ->
                            resolveRef ref repo

                        [] ->
                            Just (headCommitId repo)
            in
            createAndSwitchBranch newBranch startPoint repo

        [ target ] ->
            switchToBranch target False repo

        _ ->
            ( repo, errorLines "usage: git switch <branch> | git switch -c <new-branch> [start]" )


cmdCheckout : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdCheckout args repo =
    case args of
        "-b" :: newBranch :: rest ->
            let
                startPoint =
                    case rest of
                        ref :: _ ->
                            resolveRef ref repo

                        [] ->
                            Just (headCommitId repo)
            in
            createAndSwitchBranch newBranch startPoint repo

        [ target ] ->
            switchToBranch target True repo

        _ ->
            ( repo, errorLines "usage: git checkout <branch|commit> | git checkout -b <new-branch>" )


createAndSwitchBranch : String -> Maybe String -> GitRepo -> ( GitRepo, CommandResult )
createAndSwitchBranch name maybeStart repo =
    if Dict.member name repo.branches then
        ( repo, errorLines ("A branch named '" ++ name ++ "' already exists.") )

    else
        case maybeStart of
            Nothing ->
                ( repo, errorLines "Cannot resolve starting commit." )

            Just cid ->
                if isDirty repo || isStaged repo then
                    ( repo, errorLines "Your local changes would be overwritten. Commit or 'git stash' first." )

                else
                    let
                        files =
                            Dict.get cid repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                        nextRepo =
                            { repo
                                | branches = Dict.insert name cid repo.branches
                                , head = Attached name
                                , index = files
                                , workingTree = cleanDictToTree files
                            }
                                |> addReflog cid ("checkout: created branch " ++ name)
                    in
                    ( nextRepo, resultWithLines [ plain ("Switched to a new branch '" ++ name ++ "'") ] )


switchToBranch : String -> Bool -> GitRepo -> ( GitRepo, CommandResult )
switchToBranch target allowDetach repo =
    if isDirty repo || isStaged repo then
        ( repo
        , errorLines "error: Your local changes to the following files would be overwritten by checkout. Please commit your changes or stash them ('git stash') before you switch branches."
        )

    else if Dict.member target repo.branches then
        let
            cid =
                Dict.get target repo.branches |> Maybe.withDefault ""

            files =
                Dict.get cid repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

            nextRepo =
                { repo
                    | head = Attached target
                    , index = files
                    , workingTree = cleanDictToTree files
                }
                    |> addReflog cid ("checkout: moving to " ++ target)
        in
        ( nextRepo, resultWithLines [ plain ("Switched to branch '" ++ target ++ "'") ] )

    else if allowDetach then
        case resolveRef target repo of
            Just cid ->
                let
                    files =
                        Dict.get cid repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                    nextRepo =
                        { repo
                            | head = Detached cid
                            , index = files
                            , workingTree = cleanDictToTree files
                        }
                            |> addReflog cid ("checkout: detached at " ++ cid)
                in
                ( nextRepo, resultWithLines [ [ ansi Yellow ("HEAD is now at " ++ cid) ] ] )

            Nothing ->
                ( repo, errorLines ("pathspec '" ++ target ++ "' did not match any branch or commit.") )

    else
        ( repo, errorLines ("invalid reference: " ++ target) )


cmdBranch : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdBranch args repo =
    case args of
        [] ->
            let
                lines =
                    Dict.keys repo.branches
                        |> List.map
                            (\b ->
                                if repo.head == Attached b then
                                    [ bold Green ("* " ++ b) ]

                                else
                                    plain ("  " ++ b)
                            )
            in
            ( repo, resultWithLines lines )

        [ "-d", name ] ->
            deleteBranch name repo

        [ "-D", name ] ->
            deleteBranch name repo

        [ newName ] ->
            if Dict.member newName repo.branches then
                ( repo, errorLines ("branch '" ++ newName ++ "' already exists.") )

            else
                let
                    cid =
                        headCommitId repo
                in
                ( { repo | branches = Dict.insert newName cid repo.branches }
                , emptyResult
                )

        _ ->
            ( repo, errorLines "usage: git branch [<name> | -d <name>]" )


deleteBranch : String -> GitRepo -> ( GitRepo, CommandResult )
deleteBranch name repo =
    if repo.head == Attached name then
        ( repo, errorLines ("Cannot delete checked-out branch '" ++ name ++ "'.") )

    else if not (Dict.member name repo.branches) then
        ( repo, errorLines ("branch '" ++ name ++ "' not found.") )

    else
        ( { repo | branches = Dict.remove name repo.branches }
        , resultWithLines [ plain ("Deleted branch " ++ name) ]
        )


cmdStash : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdStash args repo =
    case args of
        "list" :: _ ->
            if List.isEmpty repo.stashes then
                ( repo, resultWithLines [ [ dim "(no stashes)" ] ] )

            else
                let
                    lines =
                        List.indexedMap
                            (\i s -> [ ansi Yellow ("stash@{" ++ String.fromInt i ++ "}: "), ansi Default s.message ])
                            repo.stashes
                in
                ( repo, resultWithLines lines )

        "pop" :: _ ->
            applyStash True repo

        "apply" :: _ ->
            applyStash False repo

        "drop" :: _ ->
            case repo.stashes of
                [] ->
                    ( repo, errorLines "No stash entries found." )

                _ :: rest ->
                    ( { repo | stashes = rest }, resultWithLines [ plain "Dropped stash@{0}" ] )

        "push" :: rest ->
            pushStash (findFlagValue "-m" rest) repo

        [] ->
            pushStash Nothing repo

        _ ->
            ( repo, errorLines "usage: git stash [push [-m msg] | pop | apply | list | drop]" )


pushStash : Maybe String -> GitRepo -> ( GitRepo, CommandResult )
pushStash maybeMsg repo =
    if not (isDirty repo) && not (isStaged repo) then
        ( repo, resultWithLines [ plain "No local changes to save" ] )

    else
        let
            branch =
                headLabel repo

            msg =
                Maybe.withDefault ("WIP on " ++ branch) maybeMsg

            entry =
                { message = msg
                , index = repo.index
                , workingTree = repo.workingTree
                , branch = branch
                }

            hf =
                headFiles repo

            nextRepo =
                { repo
                    | stashes = entry :: repo.stashes
                    , index = hf
                    , workingTree = cleanDictToTree hf
                }
        in
        ( nextRepo
        , resultWithLines [ plain ("Saved working directory and index state: " ++ msg) ]
        )


applyStash : Bool -> GitRepo -> ( GitRepo, CommandResult )
applyStash dropAfter repo =
    case repo.stashes of
        [] ->
            ( repo, errorLines "No stash entries found." )

        top :: rest ->
            let
                hf =
                    headFiles repo

                -- Keep stash changes merged onto current working tree
                mergedTree =
                    Merge.mergeFileTrees
                        { base = cleanDictToTree (Dict.get (Dict.get top.branch repo.branches |> Maybe.withDefault "") repo.commits |> Maybe.map .files |> Maybe.withDefault hf)
                        , left = cleanDictToTree hf
                        , right = top.workingTree
                        , leftLabel = "Updated upstream"
                        , rightLabel = "Stashed changes"
                        }

                hasC =
                    Engine.Types.fileTreeHasConflicts mergedTree

                nextRepo =
                    { repo
                        | workingTree = mergedTree
                        , index =
                            if hasC then
                                repo.index

                            else
                                top.index
                        , stashes =
                            if dropAfter && not hasC then
                                rest

                            else
                                repo.stashes
                    }
            in
            ( nextRepo
            , if hasC then
                resultWithLines [ [ ansi Red "CONFLICT (content): Merge conflict applying stash. Stash entry kept." ] ]

              else
                resultWithLines [ plain ("Restored stashed changes" ++ (if dropAfter then " and dropped stash@{0}." else ".")) ]
            )


cmdReset : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdReset args repo =
    let
        mode =
            if List.member "--hard" args then
                "hard"

            else if List.member "--soft" args then
                "soft"

            else
                "mixed"

        targetRef =
            args
                |> List.filter (\a -> not (String.startsWith "--" a))
                |> List.head
                |> Maybe.withDefault "HEAD"
    in
    case resolveRef targetRef repo of
        Nothing ->
            ( repo, errorLines ("ambiguous argument '" ++ targetRef ++ "': unknown revision") )

        Just targetId ->
            let
                targetFiles =
                    Dict.get targetId repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                nextBranches =
                    case repo.head of
                        Attached b ->
                            Dict.insert b targetId repo.branches

                        Detached _ ->
                            repo.branches

                nextHead =
                    case repo.head of
                        Attached _ ->
                            repo.head

                        Detached _ ->
                            Detached targetId

                nextIndex =
                    if mode == "soft" then
                        repo.index

                    else
                        targetFiles

                nextWorking =
                    if mode == "hard" then
                        cleanDictToTree targetFiles

                    else
                        repo.workingTree

                nextRepo =
                    { repo
                        | branches = nextBranches
                        , head = nextHead
                        , index = nextIndex
                        , workingTree = nextWorking
                    }
                        |> addReflog targetId ("reset: moving to " ++ targetRef)
            in
            ( nextRepo
            , resultWithLines
                [ plain ("HEAD is now at " ++ targetId ++ (if mode == "mixed" then " (unstaged changes preserved)" else if mode == "soft" then " (staged changes preserved)" else " (working tree reset)"))
                ]
            )


cmdRebase : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdRebase args repo =
    case args of
        [ "--abort" ] ->
            case repo.rebaseState of
                Nothing ->
                    ( repo, errorLines "No rebase in progress." )

                Just rs ->
                    let
                        origCid =
                            rs.originalBranch
                                |> Maybe.andThen (\b -> Dict.get b repo.branches)
                                |> Maybe.withDefault (headCommitId repo)

                        files =
                            Dict.get origCid repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                        nextHead =
                            case rs.originalBranch of
                                Just b ->
                                    Attached b

                                Nothing ->
                                    Detached origCid
                    in
                    ( { repo
                        | rebaseState = Nothing
                        , head = nextHead
                        , index = files
                        , workingTree = cleanDictToTree files
                      }
                    , resultWithLines [ plain "Rebase aborted." ]
                    )

        [ "--continue" ] ->
            continueRebase repo

        "--onto" :: newBaseRef :: upstreamRef :: rest ->
            let
                branchRef =
                    List.head rest
            in
            startRebaseOnto newBaseRef upstreamRef branchRef repo

        "-i" :: rest ->
            let
                autoSquash =
                    List.member "--autosquash" rest

                baseRef =
                    rest
                        |> List.filter (\a -> a /= "--autosquash")
                        |> List.head
                        |> Maybe.withDefault "HEAD~1"
            in
            startInteractiveRebase autoSquash baseRef repo

        [ targetRef ] ->
            startRebase targetRef repo

        _ ->
            ( repo, errorLines "usage: git rebase <target> | git rebase --onto <newbase> <upstream> [branch] | git rebase -i [--autosquash] <base> | --continue | --abort" )


startRebase : String -> GitRepo -> ( GitRepo, CommandResult )
startRebase targetRef repo =
    if isDirty repo || isStaged repo then
        ( repo, errorLines "error: cannot rebase: You have unstaged or uncommitted changes. Commit or stash them first." )

    else
        case resolveRef targetRef repo of
            Nothing ->
                ( repo, errorLines ("invalid upstream '" ++ targetRef ++ "'") )

            Just targetId ->
                let
                    headId =
                        headCommitId repo

                    toReplay =
                        commitsBetween targetId headId repo

                    origBranch =
                        case repo.head of
                            Attached b ->
                                Just b

                            Detached _ ->
                                Nothing
                in
                if List.isEmpty toReplay then
                    ( repo, resultWithLines [ plain ("Current branch is up to date with " ++ targetRef ++ ".") ] )

                else
                    let
                        rs =
                            { onto = targetId
                            , originalBranch = origBranch
                            , remaining = toReplay
                            , current = Nothing
                            , currentTip = targetId
                            , conflicted = False
                            , isInteractiveEdit = False
                            , pendingActions = []
                            }
                    in
                    replayNextRebaseCommit { repo | rebaseState = Just rs }


startRebaseOnto : String -> String -> Maybe String -> GitRepo -> ( GitRepo, CommandResult )
startRebaseOnto newBaseRef upstreamRef maybeBranch repo =
    if isDirty repo || isStaged repo then
        ( repo, errorLines "error: cannot rebase: You have unstaged or uncommitted changes." )

    else
        case ( resolveRef newBaseRef repo, resolveRef upstreamRef repo ) of
            ( Just newBaseId, Just upstreamId ) ->
                let
                    tipId =
                        maybeBranch
                            |> Maybe.andThen (\b -> resolveRef b repo)
                            |> Maybe.withDefault (headCommitId repo)

                    origBranch =
                        case maybeBranch of
                            Just b ->
                                if Dict.member b repo.branches then
                                    Just b

                                else
                                    Nothing

                            Nothing ->
                                case repo.head of
                                    Attached b ->
                                        Just b

                                    Detached _ ->
                                        Nothing

                    toReplay =
                        commitsBetween upstreamId tipId repo
                in
                if List.isEmpty toReplay then
                    ( repo, resultWithLines [ plain "Nothing to rebase." ] )

                else
                    let
                        rs =
                            { onto = newBaseId
                            , originalBranch = origBranch
                            , remaining = toReplay
                            , current = Nothing
                            , currentTip = newBaseId
                            , conflicted = False
                            , isInteractiveEdit = False
                            , pendingActions = []
                            }
                    in
                    replayNextRebaseCommit { repo | rebaseState = Just rs }

            _ ->
                ( repo, errorLines "Could not resolve rebase --onto refs." )


startInteractiveRebase : Bool -> String -> GitRepo -> ( GitRepo, CommandResult )
startInteractiveRebase autoSquash baseRef repo =
    if isDirty repo || isStaged repo then
        ( repo, errorLines "error: cannot rebase: You have unstaged or uncommitted changes." )

    else
        case resolveRef baseRef repo of
            Nothing ->
                ( repo, errorLines ("invalid base '" ++ baseRef ++ "'") )

            Just baseId ->
                let
                    commits =
                        commitsBetween baseId (headCommitId repo) repo
                in
                if List.isEmpty commits then
                    ( repo, resultWithLines [ plain "Nothing to rebase." ] )

                else if autoSquash then
                    let
                        ordered =
                            reorderAutosquash commits

                        origBranch =
                            case repo.head of
                                Attached b ->
                                    Just b

                                Detached _ ->
                                    Nothing

                        actions =
                            List.map
                                (\c ->
                                    if String.startsWith "fixup! " c.message then
                                        ( TodoFixup, c )

                                    else if String.startsWith "squash! " c.message then
                                        ( TodoSquash, c )

                                    else
                                        ( TodoPick, c )
                                )
                                ordered

                        rs =
                            { onto = baseId
                            , originalBranch = origBranch
                            , remaining = []
                            , current = Nothing
                            , currentTip = baseId
                            , conflicted = False
                            , isInteractiveEdit = False
                            , pendingActions = actions
                            }
                    in
                    replayNextRebaseCommit { repo | rebaseState = Just rs }

                else
                    let
                        todos =
                            List.map (\c -> { action = TodoPick, commitId = c.id, message = c.message }) commits
                    in
                    ( repo
                    , { output = [ [ ansi Cyan "Opening interactive rebase todo editor..." ] ]
                      , isError = False
                      , uiActions = [ OpenInteractiveRebase todos ]
                      }
                    )


reorderAutosquash : List GitCommit -> List GitCommit
reorderAutosquash commits =
    let
        isFixup c =
            String.startsWith "fixup! " c.message || String.startsWith "squash! " c.message

        fixupTarget c =
            if String.startsWith "fixup! " c.message then
                String.dropLeft 7 c.message

            else if String.startsWith "squash! " c.message then
                String.dropLeft 8 c.message

            else
                ""

        normals =
            List.filter (not << isFixup) commits

        fixups =
            List.filter isFixup commits

        insertMatching c acc =
            let
                matching =
                    List.filter (\f -> fixupTarget f == c.message) fixups
            in
            acc ++ (c :: matching)
    in
    List.foldl insertMatching [] normals


applyInteractiveRebase : List TodoItem -> GitRepo -> ( GitRepo, CommandResult )
applyInteractiveRebase todos repo =
    let
        actions =
            List.filterMap
                (\t ->
                    Dict.get t.commitId repo.commits
                        |> Maybe.map (\c -> ( t.action, c ))
                )
                todos

        baseId =
            case actions of
                ( _, first ) :: _ ->
                    List.head first.parents |> Maybe.withDefault (headCommitId repo)

                [] ->
                    headCommitId repo

        origBranch =
            case repo.head of
                Attached b ->
                    Just b

                Detached _ ->
                    Nothing

        rs =
            { onto = baseId
            , originalBranch = origBranch
            , remaining = []
            , current = Nothing
            , currentTip = baseId
            , conflicted = False
            , isInteractiveEdit = False
            , pendingActions = actions
            }
    in
    replayNextRebaseCommit { repo | rebaseState = Just rs }


continueRebase : GitRepo -> ( GitRepo, CommandResult )
continueRebase repo =
    case repo.rebaseState of
        Nothing ->
            ( repo, errorLines "No rebase in progress." )

        Just rs ->
            if not (List.isEmpty (conflictedFiles repo)) then
                ( repo, errorLines "You must resolve all conflicts and 'git add <file>' before continuing." )

            else if rs.conflicted then
                -- Commit the resolved conflict commit and continue replaying
                case rs.current of
                    Just c ->
                        let
                            ( newId, r1 ) =
                                nextSha c.message repo

                            newCommit =
                                { id = newId
                                , parents = [ rs.currentTip ]
                                , message = c.message
                                , files = r1.index
                                , timestamp = r1.stepCounter
                                }

                            nextRs =
                                { rs
                                    | current = Nothing
                                    , currentTip = newId
                                    , conflicted = False
                                }

                            r2 =
                                { r1
                                    | commits = Dict.insert newId newCommit r1.commits
                                    , head = Detached newId
                                    , rebaseState = Just nextRs
                                }
                        in
                        replayNextRebaseCommit r2

                    Nothing ->
                        replayNextRebaseCommit { repo | rebaseState = Just { rs | conflicted = False } }

            else if rs.isInteractiveEdit then
                let
                    newTip =
                        headCommitId repo

                    nextRs =
                        { rs | currentTip = newTip, isInteractiveEdit = False, current = Nothing }
                in
                replayNextRebaseCommit { repo | rebaseState = Just nextRs }

            else
                replayNextRebaseCommit repo


replayNextRebaseCommit : GitRepo -> ( GitRepo, CommandResult )
replayNextRebaseCommit repo =
    case repo.rebaseState of
        Nothing ->
            ( repo, emptyResult )

        Just rs ->
            let
                nextStep =
                    case rs.pendingActions of
                        ( act, c ) :: rest ->
                            Just { action = act, commit = c, restActions = rest, restRemaining = rs.remaining }

                        [] ->
                            case rs.remaining of
                                c :: rest ->
                                    Just { action = TodoPick, commit = c, restActions = [], restRemaining = rest }

                                [] ->
                                    Nothing
            in
            case nextStep of
                Nothing ->
                    -- Finished! Update original branch to currentTip
                    let
                        tipFiles =
                            Dict.get rs.currentTip repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                        ( nextBranches, nextHead ) =
                            case rs.originalBranch of
                                Just b ->
                                    ( Dict.insert b rs.currentTip repo.branches, Attached b )

                                Nothing ->
                                    ( repo.branches, Detached rs.currentTip )

                        finalRepo =
                            { repo
                                | branches = nextBranches
                                , head = nextHead
                                , index = tipFiles
                                , workingTree = cleanDictToTree tipFiles
                                , rebaseState = Nothing
                            }
                                |> addReflog rs.currentTip "rebase finished"
                    in
                    ( finalRepo
                    , resultWithLines
                        [ [ bold Green ("Successfully rebased and updated " ++ headLabel finalRepo ++ ".") ] ]
                    )

                Just step ->
                    let
                        action =
                            step.action

                        commit =
                            step.commit

                        restActions =
                            step.restActions

                        restRemaining =
                            step.restRemaining
                    in
                    if action == TodoDrop then
                        replayNextRebaseCommit
                            { repo
                                | rebaseState = Just { rs | pendingActions = restActions, remaining = restRemaining }
                            }

                    else
                    let
                        parentFiles =
                            case commit.parents of
                                pId :: _ ->
                                    Dict.get pId repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                                [] ->
                                    Dict.empty

                        tipFiles =
                            Dict.get rs.currentTip repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                        merged =
                            Merge.mergeFileTrees
                                { base = cleanDictToTree parentFiles
                                , left = cleanDictToTree tipFiles
                                , right = cleanDictToTree commit.files
                                , leftLabel = "HEAD"
                                , rightLabel = commit.id ++ " (" ++ commit.message ++ ")"
                                }
                    in
                    if Engine.Types.fileTreeHasConflicts merged then
                        let
                            haltedRs =
                                { rs
                                    | pendingActions = restActions
                                    , remaining = restRemaining
                                    , current = Just commit
                                    , conflicted = True
                                    , isInteractiveEdit = False
                                }

                            haltedRepo =
                                { repo
                                    | head = Detached rs.currentTip
                                    , index = tipFiles
                                    , workingTree = merged
                                    , rebaseState = Just haltedRs
                                }
                        in
                        ( haltedRepo
                        , resultWithLines
                            [ [ bold Red ("CONFLICT (content): Merge conflict while replaying " ++ commit.id ++ " (" ++ commit.message ++ ")") ]
                            , [ ansi Yellow "Rebase halted in detached HEAD state!" ]
                            , [ dim "Resolve the conflict, run 'git add <file>', then 'git rebase --continue' (or 'git rebase --abort')." ]
                            ]
                        )

                    else
                        let
                            mergedClean =
                                treeToCleanDict merged

                            isFoldIntoPrev =
                                action == TodoFixup || action == TodoSquash

                            ( newId, r1 ) =
                                nextSha (commit.message ++ ":r") repo

                            newCommit =
                                if isFoldIntoPrev then
                                    case Dict.get rs.currentTip r1.commits of
                                        Just prev ->
                                            { id = newId
                                            , parents = prev.parents
                                            , message =
                                                if action == TodoFixup then
                                                    prev.message

                                                else
                                                    prev.message ++ " + " ++ commit.message
                                            , files = mergedClean
                                            , timestamp = r1.stepCounter
                                            }

                                        Nothing ->
                                            { id = newId
                                            , parents = [ rs.currentTip ]
                                            , message = commit.message
                                            , files = mergedClean
                                            , timestamp = r1.stepCounter
                                            }

                                else
                                    { id = newId
                                    , parents = [ rs.currentTip ]
                                    , message = commit.message
                                    , files = mergedClean
                                    , timestamp = r1.stepCounter
                                    }

                            updatedRs =
                                { rs
                                    | pendingActions = restActions
                                    , remaining = restRemaining
                                    , currentTip = newId
                                    , current = Just newCommit
                                    , conflicted = False
                                    , isInteractiveEdit = action == TodoEdit
                                }

                            r2 =
                                { r1
                                    | commits = Dict.insert newId newCommit r1.commits
                                    , head = Detached newId
                                    , index = mergedClean
                                    , workingTree = cleanDictToTree mergedClean
                                    , rebaseState = Just updatedRs
                                }
                        in
                        if action == TodoEdit then
                            ( r2
                            , resultWithLines
                                [ [ ansi Yellow ("Stopped at " ++ newId ++ "... " ++ newCommit.message) ]
                                , [ dim "Edit files, stage with 'git add <file>', run 'git commit --amend', then 'git rebase --continue'." ]
                                ]
                            )

                        else
                            replayNextRebaseCommit r2


cmdCherryPick : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdCherryPick args repo =
    case args of
        [ ref ] ->
            case resolveRef ref repo of
                Nothing ->
                    ( repo, errorLines ("bad revision '" ++ ref ++ "'") )

                Just cid ->
                    case Dict.get cid repo.commits of
                        Nothing ->
                            ( repo, errorLines ("commit not found: " ++ cid) )

                        Just commit ->
                            let
                                parentFiles =
                                    case commit.parents of
                                        pId :: _ ->
                                            Dict.get pId repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

                                        [] ->
                                            Dict.empty

                                curFiles =
                                    headFiles repo

                                merged =
                                    Merge.mergeFileTrees
                                        { base = cleanDictToTree parentFiles
                                        , left = cleanDictToTree curFiles
                                        , right = cleanDictToTree commit.files
                                        , leftLabel = "HEAD"
                                        , rightLabel = commit.id
                                        }
                            in
                            if Engine.Types.fileTreeHasConflicts merged then
                                ( { repo | workingTree = merged }
                                , resultWithLines [ [ bold Red ("CONFLICT applying " ++ commit.id ++ " (" ++ commit.message ++ ")") ] ]
                                )

                            else
                                let
                                    cleanFiles =
                                        treeToCleanDict merged

                                    ( newId, r1 ) =
                                        nextSha (commit.message ++ ":cp") repo

                                    newCommit =
                                        { id = newId
                                        , parents = [ headCommitId r1 ]
                                        , message = commit.message
                                        , files = cleanFiles
                                        , timestamp = r1.stepCounter
                                        }

                                    r2 =
                                        updateHeadCommit newCommit { r1 | index = cleanFiles, workingTree = cleanDictToTree cleanFiles }
                                            |> addReflog newId ("cherry-pick: " ++ commit.message)
                                in
                                ( r2
                                , resultWithLines [ [ ansi Green ("[" ++ headLabel r2 ++ " " ++ newId ++ "] "), ansi Default commit.message ] ]
                                )

        _ ->
            ( repo, errorLines "usage: git cherry-pick <commit>" )


cmdReflog : GitRepo -> CommandResult
cmdReflog repo =
    if List.isEmpty repo.reflog then
        resultWithLines [ [ dim "(reflog empty)" ] ]

    else
        let
            lines =
                List.indexedMap
                    (\i entry ->
                        [ ansi Yellow entry.target
                        , ansi Cyan (" HEAD@{" ++ String.fromInt i ++ "}: ")
                        , ansi Default entry.action
                        ]
                    )
                    repo.reflog
        in
        resultWithLines lines


cmdFetch : GitRepo -> ( GitRepo, CommandResult )
cmdFetch repo =
    if Dict.isEmpty repo.remoteCommits then
        ( repo, resultWithLines [ [ dim "Already up to date." ] ] )

    else
        let
            mergedCommits =
                Dict.union repo.remoteCommits repo.commits

            latestMain =
                Dict.values repo.remoteCommits
                    |> List.sortBy (\c -> -c.timestamp)
                    |> List.head
                    |> Maybe.map .id

            nextRemote =
                case latestMain of
                    Just id ->
                        Dict.insert "origin/master" id repo.remoteBranches

                    Nothing ->
                        repo.remoteBranches
        in
        ( { repo | commits = mergedCommits, remoteBranches = nextRemote, remoteCommits = Dict.empty }
        , resultWithLines
            [ [ ansi Cyan "From origin" ]
            , [ ansi Default "   updated origin/master" ]
            ]
        )


cmdPush : List String -> GitRepo -> ( GitRepo, CommandResult )
cmdPush args repo =
    let
        branch =
            case args of
                [ _, b ] ->
                    b

                _ ->
                    case repo.head of
                        Attached b ->
                            b

                        Detached _ ->
                            ""
    in
    if branch == "" then
        ( repo, errorLines "You are in detached HEAD state. Specify a branch to push." )

    else
        case Dict.get branch repo.branches of
            Nothing ->
                ( repo, errorLines ("src refspec '" ++ branch ++ "' does not match any branch.") )

            Just cid ->
                ( { repo | remoteBranches = Dict.insert ("origin/" ++ branch) cid repo.remoteBranches }
                , resultWithLines
                    [ [ ansi Green (" * [new branch] " ++ branch ++ " -> origin/" ++ branch) ] ]
                )


findFlagValue : String -> List String -> Maybe String
findFlagValue flag args =
    case args of
        [] ->
            Nothing

        x :: y :: rest ->
            if x == flag then
                Just y

            else
                findFlagValue flag (y :: rest)

        _ :: rest ->
            findFlagValue flag rest
