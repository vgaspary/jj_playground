module Engine.Jj exposing
    ( JjCommit
    , JjRepo
    , JjSnapshot
    , OpEntry
    , UpstreamState
    , applyCommitWithDescription
    , applyDescription
    , applyResolve
    , applySplit
    , childrenOf
    , commitDiffLines
    , deleteWorkingFile
    , editWorkingFile
    , evalRevset
    , fileDiffLines
    , filesChangedInCommit
    , formatLogEntries
    , isCommitEmpty
    , parentTreeOf
    , pushOp
    , recordOp
    , resolveOne
    , runJjCommand
    , shortestPrefixes
    , topoSortNewestFirst
    , touchWorkingFile
    , workingCopyCommit
    )

import Dict exposing (Dict)
import Engine.Hash as Hash
import Engine.Merge as Merge
import Engine.Revset as Revset
import Engine.Types
    exposing
        ( AnsiColor(..)
        , CommandResult
        , ConflictData
        , DescribeMode(..)
        , FileState(..)
        , FileTree
        , RepoMode(..)
        , TermLine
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


type alias JjCommit =
    { changeId : String
    , commitId : String
    , parents : List String -- changeIds of parents
    , description : String
    , files : FileTree
    , immutable : Bool
    , timestamp : Int
    }


type alias JjSnapshot =
    { commits : Dict String JjCommit
    , workingCopyId : String
    , bookmarks : Dict String String
    , remoteBookmarks : Dict String String
    , trackedBookmarks : Set String
    }


type alias OpEntry =
    { opId : String
    , description : String
    , snapshot : JjSnapshot
    }


type alias UpstreamState =
    { newCommits : List JjCommit
    , updatedRemoteBookmarks : Dict String String
    }


type alias JjRepo =
    { commits : Dict String JjCommit
    , workingCopyId : String
    , bookmarks : Dict String String
    , remoteBookmarks : Dict String String
    , trackedBookmarks : Set String
    , remoteUpstream : Maybe UpstreamState
    , opLog : List OpEntry -- newest first
    , undoCursor : Maybe Int
    , stepCounter : Int
    }


workingCopyCommit : JjRepo -> Maybe JjCommit
workingCopyCommit repo =
    Dict.get repo.workingCopyId repo.commits


childrenOf : String -> JjRepo -> List String
childrenOf targetId repo =
    Dict.values repo.commits
        |> List.filter (\c -> List.member targetId c.parents)
        |> List.map .changeId


ancestorsOf : String -> JjRepo -> Set String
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
    loop [ start ] Set.empty


descendantsOf : String -> JjRepo -> Set String
descendantsOf start repo =
    let
        loop frontier visited =
            case frontier of
                [] ->
                    visited

                x :: xs ->
                    if Set.member x visited then
                        loop xs visited

                    else
                        loop (childrenOf x repo ++ xs) (Set.insert x visited)
    in
    loop [ start ] Set.empty


topoSortNewestFirst : JjRepo -> List JjCommit
topoSortNewestFirst repo =
    let
        uniqueInRepoParents c =
            c.parents
                |> List.filter (\p -> Dict.member p repo.commits)
                |> List.foldl
                    (\p ( seen, acc ) ->
                        if Set.member p seen then
                            ( seen, acc )

                        else
                            ( Set.insert p seen, p :: acc )
                    )
                    ( Set.empty, [] )
                |> Tuple.second
                |> List.reverse

        headPriority c =
            ( if c.changeId == repo.workingCopyId then
                0

              else
                1
            , -c.timestamp
            , c.changeId
            )

        childCountDict =
            Dict.values repo.commits
                |> List.foldl
                    (\c acc ->
                        uniqueInRepoParents c
                            |> List.foldl
                                (\p d -> Dict.update p (\mv -> Just (Maybe.withDefault 0 mv + 1)) d)
                                acc
                    )
                    Dict.empty

        initialHeads =
            Dict.values repo.commits
                |> List.filter (\c -> (Dict.get c.changeId childCountDict |> Maybe.withDefault 0) == 0)
                |> List.sortBy headPriority
                |> List.map .changeId

        dfs stack counts visited acc =
            case stack of
                [] ->
                    ( visited, List.reverse acc )

                cid :: rest ->
                    if Set.member cid visited then
                        dfs rest counts visited acc

                    else
                        case Dict.get cid repo.commits of
                            Nothing ->
                                dfs rest counts visited acc

                            Just commit ->
                                let
                                    ( nextCounts, readyRev ) =
                                        uniqueInRepoParents commit
                                            |> List.foldl
                                                (\p ( cDict, ready ) ->
                                                    let
                                                        remaining =
                                                            (Dict.get p cDict |> Maybe.withDefault 1) - 1
                                                    in
                                                    ( Dict.insert p remaining cDict
                                                    , if remaining == 0 then
                                                        p :: ready

                                                      else
                                                        ready
                                                    )
                                                )
                                                ( counts, [] )
                                in
                                dfs (List.reverse readyRev ++ rest) nextCounts (Set.insert cid visited) (commit :: acc)

        ( visitedIds, ordered ) =
            dfs initialHeads childCountDict Set.empty []

        unvisited =
            Dict.values repo.commits
                |> List.filter (\c -> not (Set.member c.changeId visitedIds))
                |> List.sortBy headPriority
    in
    ordered ++ unvisited


{-| Merge all parents' file trees (for single-parent commits just returns parent's tree;
for multi-parent megamerges, performs 3-way merge relative to common ancestor!).
-}
parentTreeOf : JjCommit -> JjRepo -> FileTree
parentTreeOf commit repo =
    case commit.parents of
        [] ->
            Dict.empty

        [ pId ] ->
            Dict.get pId repo.commits
                |> Maybe.map .files
                |> Maybe.withDefault Dict.empty

        first :: rest ->
            let
                firstTree =
                    Dict.get first repo.commits
                        |> Maybe.map .files
                        |> Maybe.withDefault Dict.empty

                mergeNext pId ( accId, accTree ) =
                    let
                        pTree =
                            Dict.get pId repo.commits
                                |> Maybe.map .files
                                |> Maybe.withDefault Dict.empty

                        baseTree =
                            commonAncestor accId pId repo
                                |> Maybe.andThen (\bid -> Dict.get bid repo.commits)
                                |> Maybe.map .files
                                |> Maybe.withDefault Dict.empty

                        merged =
                            Merge.mergeFileTrees
                                { base = baseTree
                                , left = accTree
                                , right = pTree
                                , leftLabel = String.left 4 accId
                                , rightLabel = String.left 4 pId
                                }
                    in
                    ( accId, merged )
            in
            List.foldl mergeNext ( first, firstTree ) rest
                |> Tuple.second


commonAncestor : String -> String -> JjRepo -> Maybe String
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


isCommitEmpty : JjCommit -> JjRepo -> Bool
isCommitEmpty commit repo =
    Merge.treesEqual commit.files (parentTreeOf commit repo)


filesChangedInCommit : JjCommit -> JjRepo -> List String
filesChangedInCommit commit repo =
    let
        pTree =
            parentTreeOf commit repo

        allPaths =
            Set.union (Set.fromList (Dict.keys pTree)) (Set.fromList (Dict.keys commit.files))
                |> Set.toList
    in
    List.filter (\p -> Dict.get p pTree /= Dict.get p commit.files) allPaths


shortestPrefixes : JjRepo -> Dict String Int
shortestPrefixes repo =
    Hash.shortestUniquePrefixes (Dict.keys repo.commits)


fileDiffLines : String -> String -> JjRepo -> List TermLine
fileDiffLines changeId path repo =
    case Dict.get changeId repo.commits of
        Nothing ->
            []

        Just commit ->
            let
                pTree =
                    parentTreeOf commit repo

                oldTxt =
                    Dict.get path pTree
                        |> Maybe.map (Engine.Types.fileToDisplayText JjMode)
                        |> Maybe.withDefault ""

                newTxt =
                    Dict.get path commit.files
                        |> Maybe.map (Engine.Types.fileToDisplayText JjMode)
                        |> Maybe.withDefault ""
            in
            Merge.unifiedDiff path oldTxt newTxt


commitDiffLines : String -> JjRepo -> List TermLine
commitDiffLines changeId repo =
    case Dict.get changeId repo.commits of
        Nothing ->
            []

        Just commit ->
            let
                pTree =
                    parentTreeOf commit repo

                paths =
                    filesChangedInCommit commit repo
            in
            List.concatMap
                (\p ->
                    let
                        oldTxt =
                            Dict.get p pTree
                                |> Maybe.map (Engine.Types.fileToDisplayText JjMode)
                                |> Maybe.withDefault ""

                        newTxt =
                            Dict.get p commit.files
                                |> Maybe.map (Engine.Types.fileToDisplayText JjMode)
                                |> Maybe.withDefault ""
                    in
                    Merge.unifiedDiff p oldTxt newTxt
                )
                paths



-- SNAPSHOT / OP LOG


takeSnapshot : JjRepo -> JjSnapshot
takeSnapshot repo =
    { commits = repo.commits
    , workingCopyId = repo.workingCopyId
    , bookmarks = repo.bookmarks
    , remoteBookmarks = repo.remoteBookmarks
    , trackedBookmarks = repo.trackedBookmarks
    }


recordOp : String -> JjRepo -> JjRepo
recordOp desc repo =
    let
        n =
            repo.stepCounter + 1

        opId =
            Hash.opIdFromSeed (desc ++ ":" ++ String.fromInt n)

        entry =
            { opId = opId
            , description = desc
            , snapshot = takeSnapshot repo
            }
    in
    { repo
        | opLog = entry :: repo.opLog
        , undoCursor = Nothing
        , stepCounter = n
    }


pushOp : String -> JjRepo -> JjRepo
pushOp =
    recordOp


nextCommitId : String -> JjRepo -> ( String, JjRepo )
nextCommitId label repo =
    let
        n =
            repo.stepCounter + 1
    in
    ( Hash.commitIdFromSeed (label ++ ":" ++ String.fromInt n), { repo | stepCounter = n } )


nextChangeId : String -> JjRepo -> ( String, JjRepo )
nextChangeId label repo =
    let
        n =
            repo.stepCounter + 1
    in
    ( Hash.changeIdFromSeed (label ++ ":" ++ String.fromInt n), { repo | stepCounter = n } )



-- WORKING COPY EDITING (with auto-snapshot + auto-rebase of descendants!)


editWorkingFile : String -> String -> JjRepo -> ( JjRepo, Int )
editWorkingFile path content repo =
    case Dict.get repo.workingCopyId repo.commits of
        Nothing ->
            ( repo, 0 )

        Just wc ->
            let
                oldTree =
                    wc.files

                newTree =
                    Dict.insert path (Clean content) oldTree

                ( newCid, r1 ) =
                    nextCommitId (wc.changeId ++ ":edit:" ++ path) repo

                updatedWc =
                    { wc | files = newTree, commitId = newCid }

                r2 =
                    { r1 | commits = Dict.insert wc.changeId updatedWc r1.commits }

                ( r3, rebased ) =
                    rebaseDescendantsOf wc.changeId oldTree r2
            in
            ( recordOp ("snapshot working copy (" ++ path ++ ")") r3, rebased )


touchWorkingFile : String -> JjRepo -> JjRepo
touchWorkingFile path repo =
    case Dict.get repo.workingCopyId repo.commits of
        Nothing ->
            repo

        Just wc ->
            if Dict.member path wc.files then
                repo

            else
                Tuple.first (editWorkingFile path "" repo)


deleteWorkingFile : String -> JjRepo -> ( JjRepo, Int )
deleteWorkingFile path repo =
    case Dict.get repo.workingCopyId repo.commits of
        Nothing ->
            ( repo, 0 )

        Just wc ->
            let
                oldTree =
                    wc.files

                newTree =
                    Dict.remove path oldTree

                ( newCid, r1 ) =
                    nextCommitId (wc.changeId ++ ":rm:" ++ path) repo

                updatedWc =
                    { wc | files = newTree, commitId = newCid }

                r2 =
                    { r1 | commits = Dict.insert wc.changeId updatedWc r1.commits }

                ( r3, rebased ) =
                    rebaseDescendantsOf wc.changeId oldTree r2
            in
            ( recordOp ("snapshot delete " ++ path) r3, rebased )


{-| Rebase every descendant of `ancestorId` using `oldAncestorTree` as the base for direct children
(propagating upward in topological order so grandchildren receive updated parent trees too!).
-}
rebaseDescendantsOf : String -> FileTree -> JjRepo -> ( JjRepo, Int )
rebaseDescendantsOf ancestorId oldAncestorTree repo =
    let
        descSet =
            Set.remove ancestorId (descendantsOf ancestorId repo)

        -- Order oldest-first (smallest depth first)
        ordered =
            topoSortNewestFirst repo
                |> List.reverse
                |> List.filter (\c -> Set.member c.changeId descSet)

        oldTrees =
            Dict.insert ancestorId oldAncestorTree
                (List.foldl (\c acc -> Dict.insert c.changeId c.files acc) Dict.empty ordered)

        rebaseOne c ( accRepo, count, prevTrees ) =
            let
                oldParentTree =
                    case c.parents of
                        [] ->
                            Dict.empty

                        [ pId ] ->
                            Dict.get pId prevTrees
                                |> Maybe.withDefault
                                    (Dict.get pId accRepo.commits
                                        |> Maybe.map .files
                                        |> Maybe.withDefault Dict.empty
                                    )

                        _ ->
                            -- For multi-parent commits compute old merged parent tree using prevTrees
                            let
                                tempCommits =
                                    Dict.foldl
                                        (\k v d ->
                                            case Dict.get k d of
                                                Just existing ->
                                                    Dict.insert k { existing | files = v } d

                                                Nothing ->
                                                    d
                                        )
                                        accRepo.commits
                                        prevTrees
                            in
                            parentTreeOf c { accRepo | commits = tempCommits }

                newParentTree =
                    parentTreeOf c accRepo

                mergedTree =
                    Merge.mergeFileTrees
                        { base = oldParentTree
                        , left = newParentTree
                        , right = c.files
                        , leftLabel = "rebased parent"
                        , rightLabel = String.left 4 c.changeId
                        }

                ( newCid, r1 ) =
                    nextCommitId (c.changeId ++ ":rebase") accRepo

                updated =
                    { c | files = mergedTree, commitId = newCid }
            in
            ( { r1 | commits = Dict.insert c.changeId updated r1.commits }
            , count + 1
            , prevTrees
            )
    in
    if List.isEmpty ordered then
        ( repo, 0 )

    else
        let
            ( finalRepo, count, _ ) =
                List.foldl rebaseOne ( repo, 0, oldTrees ) ordered
        in
        ( finalRepo, count )



-- REVSET INTEGRATION


buildRevsetContext : JjRepo -> Revset.RevsetContext
buildRevsetContext repo =
    let
        allCommits =
            topoSortNewestFirst repo

        allIds =
            List.map .changeId allCommits

        bIds =
            Dict.values repo.bookmarks |> Set.fromList

        rbIds =
            Dict.values repo.remoteBookmarks |> Set.fromList
    in
    { allIds = allIds
    , parentsOf =
        \cid -> Dict.get cid repo.commits |> Maybe.map .parents |> Maybe.withDefault []
    , childrenOf = \cid -> childrenOf cid repo
    , workingCopyId = repo.workingCopyId
    , isMutable =
        \cid ->
            Dict.get cid repo.commits
                |> Maybe.map (not << .immutable)
                |> Maybe.withDefault False
    , isEmpty =
        \cid ->
            Dict.get cid repo.commits
                |> Maybe.map (\c -> isCommitEmpty c repo)
                |> Maybe.withDefault False
    , hasConflict =
        \cid ->
            Dict.get cid repo.commits
                |> Maybe.map (\c -> Engine.Types.fileTreeHasConflicts c.files)
                |> Maybe.withDefault False
    , bookmarkIds = bIds
    , remoteBookmarkIds = rbIds
    , descriptionOf =
        \cid -> Dict.get cid repo.commits |> Maybe.map .description |> Maybe.withDefault ""
    , filesChangedOf =
        \cid ->
            Dict.get cid repo.commits
                |> Maybe.map (\c -> filesChangedInCommit c repo)
                |> Maybe.withDefault []
    , resolveAtom = \sym -> resolveAtom sym repo
    }


resolveAtom : String -> JjRepo -> Result String (Set String)
resolveAtom sym repo =
    if sym == "@" then
        Ok (Set.singleton repo.workingCopyId)

    else if sym == "root" then
        Ok (Set.singleton "root")

    else if String.endsWith "@origin" sym then
        case Dict.get sym repo.remoteBookmarks of
            Just cid ->
                Ok (Set.singleton cid)

            Nothing ->
                Err ("Remote bookmark '" ++ sym ++ "' does not exist.")

    else if Dict.member sym repo.bookmarks then
        case Dict.get sym repo.bookmarks of
            Just cid ->
                Ok (Set.singleton cid)

            Nothing ->
                Err ("Bookmark '" ++ sym ++ "' not found.")

    else
        let
            chgMatches =
                Dict.values repo.commits
                    |> List.filter (\c -> String.startsWith sym c.changeId)
                    |> List.map .changeId

            cidMatches =
                Dict.values repo.commits
                    |> List.filter (\c -> String.startsWith sym c.commitId)
                    |> List.map .changeId
        in
        case chgMatches of
            [ single ] ->
                Ok (Set.singleton single)

            [] ->
                case cidMatches of
                    [ single ] ->
                        Ok (Set.singleton single)

                    [] ->
                        Err ("Revision '" ++ sym ++ "' doesn't exist.")

                    _ ->
                        Err ("Commit ID prefix '" ++ sym ++ "' is ambiguous.")

            _ ->
                Err ("Change ID prefix '" ++ sym ++ "' is ambiguous.")


evalRevset : String -> JjRepo -> Result String (List String)
evalRevset expr repo =
    Revset.evaluate (buildRevsetContext repo) expr


resolveOne : String -> JjRepo -> Result String String
resolveOne expr repo =
    case evalRevset expr repo of
        Err e ->
            Err e

        Ok [ single ] ->
            Ok single

        Ok [] ->
            Err ("Revset '" ++ expr ++ "' matched no revisions.")

        Ok many ->
            Err ("Revset '" ++ expr ++ "' matched " ++ String.fromInt (List.length many) ++ " revisions (expected 1).")



-- COMMAND DISPATCH


runJjCommand : List String -> JjRepo -> ( JjRepo, CommandResult )
runJjCommand args repo =
    case args of
        [] ->
            ( repo, cmdLog [] repo )

        "status" :: _ ->
            ( repo, cmdStatus repo )

        "st" :: _ ->
            ( repo, cmdStatus repo )

        "log" :: rest ->
            ( repo, cmdLog rest repo )

        "diff" :: rest ->
            ( repo, cmdDiff rest repo )

        "show" :: rest ->
            ( repo, cmdShow rest repo )

        "prev" :: rest ->
            cmdPrev rest repo

        "next" :: rest ->
            cmdNext rest repo

        "restore" :: rest ->
            cmdRestore rest repo

        "duplicate" :: rest ->
            cmdDuplicate rest repo

        "describe" :: rest ->
            cmdDescribe rest repo

        "desc" :: rest ->
            cmdDescribe rest repo

        "new" :: rest ->
            cmdNew rest repo

        "commit" :: rest ->
            cmdCommit rest repo

        "ci" :: rest ->
            cmdCommit rest repo

        "edit" :: rest ->
            cmdEdit rest repo

        "squash" :: rest ->
            cmdSquash rest repo

        "split" :: rest ->
            cmdSplit rest repo

        "rebase" :: rest ->
            cmdRebase rest repo

        "resolve" :: rest ->
            cmdResolve rest repo

        "absorb" :: _ ->
            cmdAbsorb repo

        "abandon" :: rest ->
            cmdAbandon rest repo

        "undo" :: _ ->
            cmdUndo repo

        "op" :: rest ->
            cmdOp rest repo

        "bookmark" :: rest ->
            cmdBookmark rest repo

        "b" :: rest ->
            cmdBookmark rest repo

        "git" :: rest ->
            cmdGit rest repo

        "help" :: _ ->
            ( repo, cmdHelp )

        unknown :: _ ->
            ( repo
            , errorLines
                ("Unknown jj command '" ++ unknown ++ "'. Try: log, status, diff, show, describe, new, commit, edit, prev, next, restore, duplicate, squash, split, rebase, resolve, absorb, abandon, undo, op log, bookmark, git fetch/push.")
            )


cmdHelp : CommandResult
cmdHelp =
    resultWithLines
        [ [ bold Magenta "Available jj commands:" ]
        , plain "  jj log [-r <revset>] [-n N] [-p]  Show commit graph (revsets, limit, patches)"
        , plain "  jj status                         Show working copy (@) changes & conflicts"
        , plain "  jj diff [-r <rev>] [--stat]       Show diff or concise file summary"
        , plain "  jj show [rev]                     Show commit metadata and full diff"
        , plain "  jj describe [-r <rev>] [-m msg]   Set description (opens editor if -m omitted)"
        , plain "  jj new [revs...] [-m msg]         Create a new commit (megamerge supported)"
        , plain "  jj commit [-m msg]                Describe @ (or open editor) and start empty @"
        , plain "  jj edit <rev>                     Point working copy (@) directly at <rev>"
        , plain "  jj prev / jj next [--edit] [N]    Step down/up a linear stack"
        , plain "  jj restore [--from rev] [files]   Restore files in @ from parent or <rev>"
        , plain "  jj duplicate [rev]                Duplicate a commit with a fresh Change ID"
        , plain "  jj squash [--into <rev>]          Move changes from @ into parent or target"
        , plain "  jj split [-r rev] [files] [-m m]  Split commit (:builtin TUI or file args)"
        , plain "  jj rebase -s|-r|-b X -o|-d Y      Rebase subtree (-s), single (-r), or branch (-b)"
        , plain "  jj resolve [-r rev] [-l] [--tool] Resolve conflicts (:editor, :ours, :theirs)"
        , plain "  jj absorb                         Route each changed file in @ to its owner"
        , plain "  jj abandon [revset]               Remove commit(s) and reparent children"
        , plain "  jj op log [-n N] / jj undo        Inspect operation history or undo last op"
        , plain "  jj op restore <op-id>             Restore repo atomically to an earlier op"
        , plain "  jj bookmark create|set|track    Manage and track bookmarks (branches)"
        , plain "  jj git fetch / jj git push        Sync with simulated origin remote"
        ]


cmdStatus : JjRepo -> CommandResult
cmdStatus repo =
    case workingCopyCommit repo of
        Nothing ->
            errorLines "No working copy commit found."

        Just wc ->
            let
                pTree =
                    parentTreeOf wc repo

                changed =
                    filesChangedInCommit wc repo

                prefixes =
                    shortestPrefixes repo

                empty =
                    isCommitEmpty wc repo

                wcHeader =
                    [ ansi Default "Working copy  (@) : " ]
                        ++ formatCommitSummary repo prefixes wc empty True

                parentLines =
                    wc.parents
                        |> List.filterMap (\pId -> Dict.get pId repo.commits)
                        |> List.map
                            (\p ->
                                [ ansi Default "Parent commit (@-): " ]
                                    ++ formatCommitSummary repo prefixes p (isCommitEmpty p repo) False
                            )

                changeLines =
                    if List.isEmpty changed then
                        [ plain "The working copy has no changes." ]

                    else
                        [ plain "Working copy changes:" ]
                            ++ List.map
                                (\path ->
                                    case ( Dict.get path pTree, Dict.get path wc.files ) of
                                        ( _, Just (Conflict _) ) ->
                                            [ bold BrightRed ("C " ++ path), ansi Red " (conflict)" ]

                                        ( Nothing, Just _ ) ->
                                            [ ansi Green ("A " ++ path) ]

                                        ( Just _, Nothing ) ->
                                            [ ansi Red ("D " ++ path) ]

                                        ( Just _, Just _ ) ->
                                            [ ansi Cyan ("M " ++ path) ]

                                        ( Nothing, Nothing ) ->
                                            plain path
                                )
                                changed

                conflictBanner =
                    if Engine.Types.fileTreeHasConflicts wc.files then
                        [ [ bold BrightRed "There are unresolved conflicts at these paths:" ]
                        , [ dim "Edit the file(s) to resolve — or switch away with 'jj new' anytime!" ]
                        ]

                    else
                        []
            in
            resultWithLines (changeLines ++ conflictBanner ++ wcHeader :: parentLines)


bookmarksForCommit : JjRepo -> String -> List String
bookmarksForCommit repo cid =
    let
        locals =
            Dict.toList repo.bookmarks
                |> List.filterMap
                    (\( n, t ) ->
                        if t == cid then
                            Just n

                        else
                            Nothing
                    )

        remotes =
            Dict.toList repo.remoteBookmarks
                |> List.filterMap
                    (\( n, t ) ->
                        if t == cid then
                            Just n

                        else
                            Nothing
                    )
    in
    locals ++ remotes


formatCommitSummary : JjRepo -> Dict String Int -> JjCommit -> Bool -> Bool -> List Engine.Types.AnsiSpan
formatCommitSummary repo prefixes c empty isWcRow =
    let
        pfxLen =
            Dict.get c.changeId prefixes |> Maybe.withDefault 2

        chgSpans =
            [ bold
                (if isWcRow then
                    BrightMagenta

                 else
                    Magenta
                )
                (String.left pfxLen c.changeId)
            , dim (String.dropLeft pfxLen c.changeId)
            ]

        cidSpans =
            [ ansi Default " "
            , bold
                (if isWcRow then
                    BrightBlue

                 else
                    Blue
                )
                (String.left 1 c.commitId)
            , dim (String.dropLeft 1 c.commitId)
            , ansi Default " "
            ]

        bms =
            bookmarksForCommit repo c.changeId

        bmSpans =
            if List.isEmpty bms then
                []

            else
                [ ansi Magenta (String.join " " bms), dim " | " ]

        emptySpans =
            if empty then
                [ ansi Green "(empty) " ]

            else
                []

        descSpans =
            if c.description == "" then
                if empty then
                    [ ansi Green "(no description set)" ]

                else
                    [ ansi BrightYellow "(no description set)" ]

            else if isWcRow then
                [ bold Default c.description ]

            else
                [ ansi Default c.description ]
    in
    chgSpans ++ cidSpans ++ bmSpans ++ emptySpans ++ descSpans


formatLogEntries : JjRepo -> List { changeId : String, lines : List TermLine }
formatLogEntries repo =
    let
        allIds =
            topoSortNewestFirst repo |> List.map .changeId
    in
    renderLogGraph False repo allIds


renderLogGraph : Bool -> JjRepo -> List String -> List { changeId : String, lines : List TermLine }
renderLogGraph showPatch repo orderedIds =
    let
        prefixes =
            shortestPrefixes repo

        validIds =
            List.filter (\cid -> Dict.member cid repo.commits) orderedIds

        dedupeKeepFirst list =
            List.foldl
                (\item ( seen, acc ) ->
                    if Set.member item seen then
                        ( seen, acc )

                    else
                        ( Set.insert item seen, item :: acc )
                )
                ( Set.empty, [] )
                list
                |> Tuple.second
                |> List.reverse

        indexOf target list =
            let
                go idx items =
                    case items of
                        [] ->
                            Nothing

                        x :: xs ->
                            if x == target then
                                Just idx

                            else
                                go (idx + 1) xs
            in
            go 0 list

        setAt idx val list =
            List.indexedMap
                (\i x ->
                    if i == idx then
                        val

                    else
                        x
                )
                list

        removeAt idx list =
            List.indexedMap (\i x -> ( i, x )) list
                |> List.filterMap
                    (\( i, x ) ->
                        if i == idx then
                            Nothing

                        else
                            Just x
                    )

        step cid ( lanes, remainingList, acc ) =
            case Dict.get cid repo.commits of
                Nothing ->
                    ( lanes, remainingList, acc )

                Just c ->
                    let
                        restIds =
                            case remainingList of
                                _ :: tl ->
                                    tl

                                [] ->
                                    []

                        remainingAfter =
                            Set.fromList restIds

                        cleanLanes =
                            dedupeKeepFirst lanes

                        ( col, lanesWithNode ) =
                            case indexOf cid cleanLanes of
                                Just idx ->
                                    ( idx, cleanLanes )

                                Nothing ->
                                    ( List.length cleanLanes, cleanLanes ++ [ cid ] )

                        oldLen =
                            List.length lanesWithNode

                        hasC =
                            Engine.Types.fileTreeHasConflicts c.files

                        isWc =
                            c.changeId == repo.workingCopyId

                        empty =
                            isCommitEmpty c repo

                        glyphChar =
                            if isWc then
                                bold BrightGreen "@ "

                            else if hasC then
                                bold BrightRed "× "

                            else if c.immutable then
                                bold BrightCyan "◆ "

                            else
                                ansi Default "○ "

                        nodePrefix =
                            List.range 0 (oldLen - 1)
                                |> List.map
                                    (\k ->
                                        if k == col then
                                            glyphChar

                                        else
                                            dim "│ "
                                    )

                        pfxLen =
                            Dict.get c.changeId prefixes |> Maybe.withDefault 2

                        chgSpans =
                            [ bold
                                (if isWc then
                                    BrightMagenta

                                 else
                                    Magenta
                                )
                                (String.left pfxLen c.changeId)
                            , dim (String.dropLeft pfxLen c.changeId)
                            ]

                        bms =
                            bookmarksForCommit repo c.changeId

                        bmSpans =
                            if List.isEmpty bms then
                                []

                            else
                                [ ansi Magenta (" " ++ String.join " " bms) ]

                        cidSpans =
                            [ ansi Default " "
                            , bold
                                (if isWc then
                                    BrightBlue

                                 else
                                    Blue
                                )
                                (String.left 1 c.commitId)
                            , dim (String.dropLeft 1 c.commitId)
                            ]

                        conflictSpan =
                            if hasC then
                                [ bold BrightRed " conflict" ]

                            else
                                []

                        emptySpan =
                            if empty then
                                [ ansi Green "(empty) " ]

                            else
                                []

                        descSpan =
                            if c.description == "" then
                                if empty then
                                    [ ansi Green "(no description set)" ]

                                else
                                    [ ansi BrightYellow "(no description set)" ]

                            else if isWc then
                                [ bold Default c.description ]

                            else
                                [ ansi Default c.description ]

                        visibleParents =
                            c.parents
                                |> List.filter (\p -> Set.member p remainingAfter)
                                |> dedupeKeepFirst

                        drawMerge minC maxC =
                            List.range 0 (oldLen - 1)
                                |> List.map
                                    (\k ->
                                        if k < minC then
                                            dim "│ "

                                        else if k == minC then
                                            dim "├─"

                                        else if k < maxC then
                                            dim "┼─"

                                        else if k == maxC then
                                            dim "╯ "

                                        else
                                            dim "╱ "
                                    )

                        ( connPrefix, nextLanes ) =
                            case visibleParents of
                                [] ->
                                    let
                                        colGlyph =
                                            if List.isEmpty c.parents then
                                                dim "  "

                                            else
                                                dim "~ "

                                        conn =
                                            List.range 0 (oldLen - 1)
                                                |> List.map
                                                    (\k ->
                                                        if k < col then
                                                            dim "│ "

                                                        else if k == col then
                                                            colGlyph

                                                        else
                                                            dim "╱ "
                                                    )
                                    in
                                    ( conn, removeAt col lanesWithNode )

                                [ p ] ->
                                    case indexOf p lanesWithNode of
                                        Nothing ->
                                            ( List.repeat oldLen (dim "│ ")
                                            , setAt col p lanesWithNode
                                            )

                                        Just otherCol ->
                                            let
                                                minC =
                                                    min col otherCol

                                                maxC =
                                                    max col otherCol
                                            in
                                            ( drawMerge minC maxC
                                            , removeAt maxC (setAt minC p lanesWithNode)
                                            )

                                _ ->
                                    let
                                        unassigned =
                                            List.filter (\p -> not (List.member p lanesWithNode)) visibleParents
                                    in
                                    case unassigned of
                                        [] ->
                                            let
                                                existingCols =
                                                    List.filterMap (\p -> indexOf p lanesWithNode) visibleParents

                                                minC =
                                                    List.minimum (col :: existingCols) |> Maybe.withDefault col

                                                maxC =
                                                    List.maximum (col :: existingCols) |> Maybe.withDefault col
                                            in
                                            ( drawMerge minC maxC
                                            , removeAt col lanesWithNode
                                            )

                                        firstNew :: tailNew ->
                                            let
                                                updated =
                                                    setAt col firstNew lanesWithNode ++ tailNew

                                                addedCount =
                                                    List.length tailNew
                                            in
                                            if addedCount == 0 then
                                                ( List.repeat oldLen (dim "│ "), updated )

                                            else
                                                let
                                                    lastNew =
                                                        oldLen + addedCount - 1

                                                    conn =
                                                        List.range 0 lastNew
                                                            |> List.map
                                                                (\k ->
                                                                    if k < col then
                                                                        dim "│ "

                                                                    else if k == col then
                                                                        dim "├─"

                                                                    else if k < oldLen then
                                                                        dim "┼─"

                                                                    else if k < lastNew then
                                                                        dim "┬─"

                                                                    else
                                                                        dim "╮ "
                                                                )
                                                in
                                                ( conn, updated )

                        patchLines =
                            if showPatch then
                                let
                                    railPrefix =
                                        List.repeat (List.length nextLanes) (dim "│ ")
                                            ++ [ ansi Default "  " ]
                                in
                                commitDiffLines cid repo
                                    |> List.map (\dl -> railPrefix ++ dl)

                            else
                                []

                        entry =
                            { changeId = cid
                            , lines =
                                [ nodePrefix ++ [ ansi Default " " ] ++ chgSpans ++ bmSpans ++ cidSpans ++ conflictSpan
                                , connPrefix ++ [ ansi Default " " ] ++ emptySpan ++ descSpan
                                ]
                                    ++ patchLines
                            }
                    in
                    ( nextLanes, restIds, entry :: acc )
    in
    List.foldl step ( [], validIds, [] ) validIds
        |> (\( _, _, acc ) -> List.reverse acc)


cmdLog : List String -> JjRepo -> CommandResult
cmdLog args repo =
    let
        maybeRevset =
            findFlagValue "-r" args

        maybeLimit =
            case findFlagValue "-n" args of
                Just s ->
                    String.toInt s

                Nothing ->
                    findFlagValue "--limit" args |> Maybe.andThen String.toInt

        showPatch =
            List.member "-p" args || List.member "--patch" args

        revsetRes =
            case maybeRevset of
                Nothing ->
                    Ok (topoSortNewestFirst repo |> List.map .changeId)

                Just expr ->
                    evalRevset expr repo
    in
    case revsetRes of
        Err err ->
            errorLines err

        Ok matchedIds ->
            let
                limitedIds =
                    case maybeLimit of
                        Just n ->
                            List.take (max 0 n) matchedIds

                        Nothing ->
                            matchedIds
            in
            if List.isEmpty limitedIds then
                resultWithLines [ [ dim "(no commits matched revset)" ] ]

            else
                resultWithLines (renderLogGraph showPatch repo limitedIds |> List.concatMap .lines)


formatChangeId : Dict String Int -> String -> List Engine.Types.AnsiSpan
formatChangeId prefixes cid =
    let
        pfxLen =
            Dict.get cid prefixes |> Maybe.withDefault 2
    in
    [ bold BrightMagenta (String.left pfxLen cid)
    , dim (String.dropLeft pfxLen cid)
    ]


diffStatLines : JjCommit -> JjRepo -> List TermLine
diffStatLines commit repo =
    let
        pTree =
            parentTreeOf commit repo

        changed =
            filesChangedInCommit commit repo

        rowFor path =
            case ( Dict.get path pTree, Dict.get path commit.files ) of
                ( _, Just (Conflict _) ) ->
                    [ bold BrightRed ("C " ++ path), ansi Red " (conflict)" ]

                ( Nothing, Just _ ) ->
                    [ ansi Green ("A " ++ path) ]

                ( Just _, Nothing ) ->
                    [ ansi Red ("D " ++ path) ]

                _ ->
                    [ ansi Cyan ("M " ++ path) ]

        count =
            List.length changed
    in
    if count == 0 then
        [ [ dim "(no changes)" ] ]

    else
        List.map rowFor changed
            ++ [ [ dim (String.fromInt count ++ " file(s) changed") ] ]


cmdDiff : List String -> JjRepo -> CommandResult
cmdDiff args repo =
    let
        isStat =
            List.member "--stat" args || List.member "--summary" args || List.member "-s" args

        positional =
            stripFlagsWithValues [ "-r" ] args
                |> List.filter (\a -> a /= "--stat" && a /= "--summary" && a /= "-s")

        targetExpr =
            case findFlagValue "-r" args of
                Just r ->
                    r

                Nothing ->
                    List.head positional |> Maybe.withDefault "@"
    in
    case resolveOne targetExpr repo of
        Err err ->
            errorLines err

        Ok cid ->
            if isStat then
                case Dict.get cid repo.commits of
                    Nothing ->
                        errorLines "Commit not found."

                    Just c ->
                        resultWithLines (diffStatLines c repo)

            else
                let
                    lines =
                        commitDiffLines cid repo
                in
                if List.isEmpty lines then
                    resultWithLines [ [ dim "(empty diff)" ] ]

                else
                    resultWithLines lines


cmdShow : List String -> JjRepo -> CommandResult
cmdShow args repo =
    let
        positional =
            stripFlagsWithValues [ "-r" ] args

        targetExpr =
            case findFlagValue "-r" args of
                Just r ->
                    r

                Nothing ->
                    List.head positional |> Maybe.withDefault "@"
    in
    case resolveOne targetExpr repo of
        Err err ->
            errorLines err

        Ok cid ->
            case Dict.get cid repo.commits of
                Nothing ->
                    errorLines "Commit not found."

                Just c ->
                    let
                        prefixes =
                            shortestPrefixes repo

                        bms =
                            bookmarksForCommit repo c.changeId

                        bmLine =
                            if List.isEmpty bms then
                                []

                            else
                                [ [ ansi Default "Bookmarks: ", ansi Magenta (String.join " " bms) ] ]

                        isWc =
                            c.changeId == repo.workingCopyId

                        header =
                            [ [ ansi Default "Commit ID: "
                              , bold (if isWc then BrightBlue else Blue) (String.left 1 c.commitId)
                              , dim (String.dropLeft 1 c.commitId)
                              ]
                            , [ ansi Default "Change ID: " ] ++ formatChangeId prefixes c.changeId
                            ]
                                ++ bmLine
                                ++ [ []
                                   , if c.description == "" then
                                        [ ansi (if isCommitEmpty c repo then Green else BrightYellow) "    (no description set)" ]

                                     else
                                        [ ansi Default ("    " ++ c.description) ]
                                   , []
                                   ]

                        diffLines =
                            commitDiffLines cid repo

                        body =
                            if List.isEmpty diffLines then
                                [ [ dim "(empty diff)" ] ]

                            else
                                diffLines
                    in
                    resultWithLines (header ++ body)


cmdPrev : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdPrev args repo =
    let
        editMode =
            List.member "--edit" args || List.member "-e" args

        offset =
            args
                |> List.filter (\a -> a /= "--edit" && a /= "-e")
                |> List.head
                |> Maybe.andThen String.toInt
                |> Maybe.withDefault 1
                |> max 1

        walkParent cid steps =
            if steps <= 0 then
                Ok cid

            else
                case Dict.get cid repo.commits |> Maybe.map .parents of
                    Just (p :: _) ->
                        walkParent p (steps - 1)

                    _ ->
                        Err "Already at root commit — no earlier parent."
    in
    case walkParent repo.workingCopyId offset of
        Err e ->
            ( repo, errorLines e )

        Ok targetId ->
            moveWorkingCopyTo "prev" editMode targetId repo


cmdNext : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdNext args repo =
    let
        editMode =
            List.member "--edit" args || List.member "-e" args

        offset =
            args
                |> List.filter (\a -> a /= "--edit" && a /= "-e")
                |> List.head
                |> Maybe.andThen String.toInt
                |> Maybe.withDefault 1
                |> max 1

        walkChild cid steps =
            if steps <= 0 then
                Ok cid

            else
                case childrenOf cid repo of
                    [] ->
                        Err "No child commit to move to."

                    [ single ] ->
                        walkChild single (steps - 1)

                    _ ->
                        Err "Ambiguous next commit: multiple children exist. Use 'jj edit <rev>' or 'jj new <rev>'."
    in
    case walkChild repo.workingCopyId offset of
        Err e ->
            ( repo, errorLines e )

        Ok targetId ->
            moveWorkingCopyTo "next" editMode targetId repo


moveWorkingCopyTo : String -> Bool -> String -> JjRepo -> ( JjRepo, CommandResult )
moveWorkingCopyTo cmdName editMode targetId repo =
    case Dict.get targetId repo.commits of
        Nothing ->
            ( repo, errorLines "Target commit not found." )

        Just target ->
            if editMode then
                if target.immutable then
                    ( repo, errorLines ("Commit " ++ String.left 4 targetId ++ " is immutable and cannot be edited directly.") )

                else
                    let
                        r1 =
                            { repo | workingCopyId = targetId }
                                |> recordOp (cmdName ++ " --edit " ++ String.left 4 targetId)

                        prefixes =
                            shortestPrefixes r1
                    in
                    ( r1
                    , resultWithLines
                        [ [ ansi Default "Working copy  (@) now at: " ]
                            ++ formatCommitSummary r1 prefixes target (isCommitEmpty target r1) True
                        ]
                    )

            else
                let
                    cleanedCommits =
                        case workingCopyCommit repo of
                            Just wc ->
                                if wc.changeId /= targetId && not wc.immutable && isCommitEmpty wc repo then
                                    Dict.remove wc.changeId repo.commits
                                        |> Dict.map
                                            (\_ c ->
                                                if List.member wc.changeId c.parents then
                                                    { c
                                                        | parents =
                                                            List.concatMap
                                                                (\p ->
                                                                    if p == wc.changeId then
                                                                        wc.parents

                                                                    else
                                                                        [ p ]
                                                                )
                                                                c.parents
                                                    }

                                                else
                                                    c
                                            )

                                else
                                    repo.commits

                            Nothing ->
                                repo.commits

                    ( newChgId, r1 ) =
                        nextChangeId (cmdName ++ ":" ++ targetId) repo

                    ( newCid, r2 ) =
                        nextCommitId newChgId r1

                    newWc =
                        { changeId = newChgId
                        , commitId = newCid
                        , parents = [ targetId ]
                        , description = ""
                        , files = target.files
                        , immutable = False
                        , timestamp = r2.stepCounter
                        }

                    r3 =
                        { r2
                            | commits = Dict.insert newChgId newWc cleanedCommits
                            , workingCopyId = newChgId
                        }
                            |> recordOp (cmdName ++ " to " ++ String.left 4 targetId)

                    prefixes =
                        shortestPrefixes r3
                in
                ( r3
                , resultWithLines
                    [ [ ansi Default "Working copy  (@) now at: " ]
                        ++ formatCommitSummary r3 prefixes newWc True True
                    , [ ansi Default "Parent commit (@-): " ]
                        ++ formatCommitSummary r3 prefixes target (isCommitEmpty target r3) False
                    ]
                )


cmdRestore : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdRestore args repo =
    case workingCopyCommit repo of
        Nothing ->
            ( repo, errorLines "No working copy commit." )

        Just wc ->
            if wc.immutable then
                ( repo, errorLines "Working copy commit is immutable." )

            else
                let
                    maybeFrom =
                        case findFlagValue "--from" args of
                            Just f ->
                                Just f

                            Nothing ->
                                findFlagValue "-f" args

                    fileArgs =
                        stripFlagsWithValues [ "--from", "-f" ] args

                    srcTreeRes =
                        case maybeFrom of
                            Nothing ->
                                Ok (parentTreeOf wc repo)

                            Just fromExpr ->
                                resolveOne fromExpr repo
                                    |> Result.andThen
                                        (\fid ->
                                            case Dict.get fid repo.commits of
                                                Just fc ->
                                                    Ok fc.files

                                                Nothing ->
                                                    Err "Source commit not found."
                                        )
                in
                case srcTreeRes of
                    Err e ->
                        ( repo, errorLines e )

                    Ok srcTree ->
                        let
                            targetPaths =
                                if List.isEmpty fileArgs then
                                    filesChangedInCommit wc repo

                                else
                                    fileArgs
                        in
                        if List.isEmpty targetPaths then
                            ( repo, resultWithLines [ [ dim "Nothing to restore." ] ] )

                        else
                            let
                                oldTree =
                                    wc.files

                                restoredTree =
                                    List.foldl
                                        (\p acc ->
                                            case Dict.get p srcTree of
                                                Just v ->
                                                    Dict.insert p v acc

                                                Nothing ->
                                                    Dict.remove p acc
                                        )
                                        oldTree
                                        targetPaths

                                ( newCid, r1 ) =
                                    nextCommitId (wc.changeId ++ ":restore") repo

                                updatedWc =
                                    { wc | files = restoredTree, commitId = newCid }

                                r2 =
                                    { r1 | commits = Dict.insert wc.changeId updatedWc r1.commits }

                                ( r3, rebased ) =
                                    rebaseDescendantsOf wc.changeId oldTree r2

                                r4 =
                                    recordOp ("restore " ++ String.join ", " targetPaths) r3

                                rebaseNote =
                                    if rebased > 0 then
                                        [ [ ansi Cyan ("Rebased " ++ String.fromInt rebased ++ " descendant commit(s).") ] ]

                                    else
                                        []
                            in
                            ( r4
                            , resultWithLines
                                ([ [ ansi Green ("Restored " ++ String.fromInt (List.length targetPaths) ++ " file(s): " ++ String.join ", " targetPaths) ] ]
                                    ++ rebaseNote
                                )
                            )


cmdDuplicate : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdDuplicate args repo =
    let
        positional =
            stripFlagsWithValues [ "-r" ] args

        targetExpr =
            case findFlagValue "-r" args of
                Just r ->
                    r

                Nothing ->
                    List.head positional |> Maybe.withDefault "@"
    in
    case resolveOne targetExpr repo of
        Err e ->
            ( repo, errorLines e )

        Ok cid ->
            case Dict.get cid repo.commits of
                Nothing ->
                    ( repo, errorLines "Commit not found." )

                Just orig ->
                    let
                        ( newChgId, r1 ) =
                            nextChangeId ("dup:" ++ orig.changeId) repo

                        ( newCid, r2 ) =
                            nextCommitId newChgId r1

                        dup =
                            { changeId = newChgId
                            , commitId = newCid
                            , parents = orig.parents
                            , description = orig.description
                            , files = orig.files
                            , immutable = False
                            , timestamp = r2.stepCounter
                            }

                        r3 =
                            { r2 | commits = Dict.insert newChgId dup r2.commits }
                                |> recordOp ("duplicate commit " ++ String.left 4 cid)

                        prefixes =
                            shortestPrefixes r3
                    in
                    ( r3
                    , resultWithLines
                        [ [ ansi Default "Duplicated " ]
                            ++ formatChangeId prefixes orig.changeId
                            ++ [ ansi Default " as " ]
                            ++ formatCommitSummary r3 prefixes dup (isCommitEmpty dup r3) False
                        ]
                    )


cmdDescribe : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdDescribe args repo =
    let
        positionalArgs =
            stripFlagsWithValues [ "-r", "-m", "--message" ] args

        targetExpr =
            case findFlagValue "-r" args of
                Just r ->
                    r

                Nothing ->
                    List.head positionalArgs |> Maybe.withDefault "@"

        maybeMsg =
            case findFlagValue "-m" args of
                Just m ->
                    Just m

                Nothing ->
                    findFlagValue "--message" args
    in
    case resolveOne targetExpr repo of
        Err err ->
            ( repo, errorLines err )

        Ok cid ->
            case Dict.get cid repo.commits of
                Nothing ->
                    ( repo, errorLines "Commit not found." )

                Just c ->
                    if c.immutable then
                        ( repo, errorLines ("Commit " ++ String.left 4 cid ++ " is immutable.") )

                    else
                        case maybeMsg of
                            Just msg ->
                                setCommitDescription cid msg repo

                            Nothing ->
                                let
                                    tpl =
                                        buildDescribeTemplate c repo
                                in
                                ( repo
                                , { output = [ [ dim ("Opening editor for " ++ tpl.shortId ++ " (Ctrl+S to save, Esc to cancel)...") ] ]
                                  , isError = False
                                  , uiActions =
                                        [ OpenDescribeBuffer
                                            { changeId = cid
                                            , shortId = tpl.shortId
                                            , initialText = tpl.initialText
                                            , mode = ModeDescribe
                                            }
                                        ]
                                  }
                                )


buildDescribeTemplate : JjCommit -> JjRepo -> { shortId : String, initialText : String }
buildDescribeTemplate c repo =
    let
        prefixes =
            shortestPrefixes repo

        shortLen =
            max 4 (Dict.get c.changeId prefixes |> Maybe.withDefault 4)

        shortId =
            String.left shortLen c.changeId

        pTree =
            parentTreeOf c repo

        changed =
            filesChangedInCommit c repo

        changedSection =
            if List.isEmpty changed then
                "JJ: (This commit is currently empty.)"

            else
                "JJ: This commit contains the following changes:\n"
                    ++ (changed
                            |> List.map
                                (\path ->
                                    case ( Dict.get path pTree, Dict.get path c.files ) of
                                        ( _, Just (Conflict _) ) ->
                                            "JJ:     C " ++ path

                                        ( Nothing, Just _ ) ->
                                            "JJ:     A " ++ path

                                        ( Just _, Nothing ) ->
                                            "JJ:     D " ++ path

                                        _ ->
                                            "JJ:     M " ++ path
                                )
                            |> String.join "\n"
                       )

        initialText =
            c.description
                ++ "\n\n"
                ++ "JJ: Change ID: "
                ++ shortId
                ++ "\n"
                ++ "JJ: Enter or edit the description above.\n"
                ++ "JJ: Press Ctrl+S to save and apply, or Esc to cancel.\n"
                ++ "JJ: Lines starting with \"JJ: \" are ignored.\n"
                ++ "JJ:\n"
                ++ changedSection
    in
    { shortId = shortId, initialText = initialText }


applyDescription : String -> String -> JjRepo -> ( JjRepo, CommandResult )
applyDescription cid rawText repo =
    let
        cleaned =
            String.lines rawText
                |> List.filter (\line -> not (String.startsWith "JJ:" line))
                |> String.join "\n"
                |> String.trim
    in
    setCommitDescription cid cleaned repo


setCommitDescription : String -> String -> JjRepo -> ( JjRepo, CommandResult )
setCommitDescription cid msg repo =
    case Dict.get cid repo.commits of
        Nothing ->
            ( repo, errorLines "Commit not found." )

        Just c ->
            if c.immutable then
                ( repo, errorLines ("Commit " ++ String.left 4 cid ++ " is immutable.") )

            else
                let
                    ( newCommitId, r1 ) =
                        nextCommitId (cid ++ ":desc") repo

                    updated =
                        { c | description = msg, commitId = newCommitId }

                    r2 =
                        { r1 | commits = Dict.insert cid updated r1.commits }
                            |> recordOp ("describe commit " ++ String.left 4 cid)

                    prefixes =
                        shortestPrefixes r2

                    isWc =
                        cid == r2.workingCopyId

                    label =
                        if isWc then
                            "Working copy  (@) now at: "

                        else
                            "Updated commit: "
                in
                ( r2
                , resultWithLines
                    [ [ ansi Default label ]
                        ++ formatCommitSummary r2 prefixes updated (isCommitEmpty updated r2) isWc
                    ]
                )


cmdNew : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdNew args repo =
    let
        maybeMsg =
            case findFlagValue "-m" args of
                Just m ->
                    Just m

                Nothing ->
                    findFlagValue "--message" args

        revArgs =
            stripFlagsWithValues [ "-m", "--message" ] args

        targetExprs =
            if List.isEmpty revArgs then
                [ "@" ]

            else
                revArgs

        resolvedRes =
            List.foldl
                (\expr acc ->
                    case acc of
                        Err e ->
                            Err e

                        Ok ids ->
                            resolveOne expr repo |> Result.map (\id -> ids ++ [ id ])
                )
                (Ok [])
                targetExprs
    in
    case resolvedRes of
        Err e ->
            ( repo, errorLines e )

        Ok parentIds ->
            let
                ( newChgId, r1 ) =
                    nextChangeId ("new:" ++ String.join "," parentIds) repo

                ( newCid, r2 ) =
                    nextCommitId newChgId r1

                tempCommit =
                    { changeId = newChgId
                    , commitId = newCid
                    , parents = parentIds
                    , description = Maybe.withDefault "" maybeMsg
                    , files = Dict.empty
                    , immutable = False
                    , timestamp = r2.stepCounter
                    }

                mergedFiles =
                    parentTreeOf tempCommit r2

                finalCommit =
                    { tempCommit | files = mergedFiles }

                r3 =
                    { r2
                        | commits = Dict.insert newChgId finalCommit r2.commits
                        , workingCopyId = newChgId
                    }
                        |> recordOp
                            (if List.length parentIds > 1 then
                                "new megamerge commit (" ++ String.join ", " (List.map (String.left 4) parentIds) ++ ")"

                             else
                                "new empty commit"
                            )

                mergeNote =
                    if List.length parentIds > 1 then
                        [ [ ansi BrightGreen ("Created megamerge with " ++ String.fromInt (List.length parentIds) ++ " parents!") ] ]

                    else
                        []

                conflictNote =
                    if Engine.Types.fileTreeHasConflicts mergedFiles then
                        [ [ bold BrightRed "Note: merged working copy contains conflicts." ] ]

                    else
                        []

                prefixes =
                    shortestPrefixes r3
            in
            ( r3
            , resultWithLines
                ([ [ ansi Default "Working copy  (@) now at: " ]
                    ++ formatCommitSummary r3 prefixes finalCommit (isCommitEmpty finalCommit r3) True
                 ]
                    ++ mergeNote
                    ++ conflictNote
                )
            )


cmdCommit : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdCommit args repo =
    let
        maybeMsg =
            case findFlagValue "-m" args of
                Just m ->
                    Just m

                Nothing ->
                    findFlagValue "--message" args
    in
    case maybeMsg of
        Just msg ->
            commitWorkingCopyWithMsg msg repo

        Nothing ->
            case workingCopyCommit repo of
                Nothing ->
                    ( repo, errorLines "No working copy commit." )

                Just wc ->
                    if wc.immutable then
                        ( repo, errorLines ("Commit " ++ String.left 4 wc.changeId ++ " is immutable.") )

                    else
                        let
                            tpl =
                                buildDescribeTemplate wc repo
                        in
                        ( repo
                        , { output = [ [ dim ("Opening editor to commit " ++ tpl.shortId ++ " (Ctrl+S to save, Esc to cancel)...") ] ]
                          , isError = False
                          , uiActions =
                                [ OpenDescribeBuffer
                                    { changeId = wc.changeId
                                    , shortId = tpl.shortId
                                    , initialText = tpl.initialText
                                    , mode = ModeCommit
                                    }
                                ]
                          }
                        )


applyCommitWithDescription : String -> JjRepo -> ( JjRepo, CommandResult )
applyCommitWithDescription rawText repo =
    let
        cleaned =
            String.lines rawText
                |> List.filter (\line -> not (String.startsWith "JJ:" line))
                |> String.join "\n"
                |> String.trim
    in
    commitWorkingCopyWithMsg cleaned repo


commitWorkingCopyWithMsg : String -> JjRepo -> ( JjRepo, CommandResult )
commitWorkingCopyWithMsg msg repo =
    case workingCopyCommit repo of
        Nothing ->
            ( repo, errorLines "No working copy commit." )

        Just wc ->
            let
                ( descCid, r1 ) =
                    nextCommitId (wc.changeId ++ ":ci") repo

                updatedWc =
                    { wc | description = msg, commitId = descCid }

                ( newChgId, r2 ) =
                    nextChangeId ("after:" ++ wc.changeId) r1

                ( newCid, r3 ) =
                    nextCommitId newChgId r2

                newWc =
                    { changeId = newChgId
                    , commitId = newCid
                    , parents = [ wc.changeId ]
                    , description = ""
                    , files = updatedWc.files
                    , immutable = False
                    , timestamp = r3.stepCounter
                    }

                r4 =
                    { r3
                        | commits =
                            r3.commits
                                |> Dict.insert wc.changeId updatedWc
                                |> Dict.insert newChgId newWc
                        , workingCopyId = newChgId
                    }
                        |> recordOp ("commit: " ++ msg)

                prefixes =
                    shortestPrefixes r4
            in
            ( r4
            , resultWithLines
                [ [ ansi Default "Working copy  (@) now at: " ]
                    ++ formatCommitSummary r4 prefixes newWc True True
                , [ ansi Default "Parent commit (@-): " ]
                    ++ formatCommitSummary r4 prefixes updatedWc (isCommitEmpty updatedWc r4) False
                ]
            )


cmdEdit : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdEdit args repo =
    case args of
        [ expr ] ->
            case resolveOne expr repo of
                Err e ->
                    ( repo, errorLines e )

                Ok targetId ->
                    case Dict.get targetId repo.commits of
                        Nothing ->
                            ( repo, errorLines "Commit not found." )

                        Just c ->
                            if c.immutable then
                                ( repo, errorLines ("Commit " ++ String.left 4 targetId ++ " is immutable and cannot be edited directly.") )

                            else
                                let
                                    r1 =
                                        { repo | workingCopyId = targetId }
                                            |> recordOp ("edit commit " ++ String.left 4 targetId)

                                    prefixes =
                                        shortestPrefixes r1
                                in
                                ( r1
                                , resultWithLines
                                    [ [ ansi Default "Working copy  (@) now at: " ]
                                        ++ formatCommitSummary r1 prefixes c (isCommitEmpty c r1) True
                                    ]
                                )

        _ ->
            ( repo, errorLines "usage: jj edit <rev>" )


cmdSquash : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdSquash args repo =
    let
        srcExpr =
            findFlagValue "-r" args |> Maybe.withDefault "@"

        intoExpr =
            findFlagValue "--into" args
                |> (\m ->
                        case m of
                            Just _ ->
                                m

                            Nothing ->
                                findFlagValue "-t" args
                   )

        maybeMsg =
            findFlagValue "-m" args

        fileArgs =
            stripFlagsWithValues [ "-r", "--into", "-t", "-m", "--message" ] args
    in
    case resolveOne srcExpr repo of
        Err e ->
            ( repo, errorLines e )

        Ok srcId ->
            case Dict.get srcId repo.commits of
                Nothing ->
                    ( repo, errorLines "Source commit not found." )

                Just src ->
                    let
                        targetRes =
                            case intoExpr of
                                Just t ->
                                    resolveOne t repo

                                Nothing ->
                                    case src.parents of
                                        p :: _ ->
                                            Ok p

                                        [] ->
                                            Err "Source commit has no parent to squash into."
                    in
                    case targetRes of
                        Err e ->
                            ( repo, errorLines e )

                        Ok dstId ->
                            if srcId == dstId then
                                ( repo, errorLines "Cannot squash a commit into itself." )

                            else
                                case Dict.get dstId repo.commits of
                                    Nothing ->
                                        ( repo, errorLines "Target commit not found." )

                                    Just dst ->
                                        if dst.immutable then
                                            ( repo, errorLines ("Target commit " ++ String.left 4 dstId ++ " is immutable.") )

                                        else
                                            squashInto src dst fileArgs maybeMsg repo


squashInto : JjCommit -> JjCommit -> List String -> Maybe String -> JjRepo -> ( JjRepo, CommandResult )
squashInto src dst fileArgs maybeMsg repo =
    let
        srcParentTree =
            parentTreeOf src repo

        changedInSrc =
            filesChangedInCommit src repo

        filesToMove =
            if List.isEmpty fileArgs then
                changedInSrc

            else
                List.filter (\p -> List.member p fileArgs) changedInSrc

        -- Apply only selected files' deltas from src into dst
        movedSrcTree =
            List.foldl
                (\p acc ->
                    case Dict.get p src.files of
                        Just v ->
                            Dict.insert p v acc

                        Nothing ->
                            Dict.remove p acc
                )
                srcParentTree
                filesToMove

        newDstTree =
            Merge.mergeFileTrees
                { base = srcParentTree
                , left = dst.files
                , right = movedSrcTree
                , leftLabel = String.left 4 dst.changeId
                , rightLabel = String.left 4 src.changeId
                }

        remainingSrcTree =
            List.foldl
                (\p acc ->
                    case Dict.get p srcParentTree of
                        Just v ->
                            Dict.insert p v acc

                        Nothing ->
                            Dict.remove p acc
                )
                src.files
                filesToMove

        oldDstTree =
            dst.files

        ( newDstCid, r1 ) =
            nextCommitId (dst.changeId ++ ":squash") repo

        newDstDesc =
            case maybeMsg of
                Just m ->
                    m

                Nothing ->
                    if dst.description == "" then
                        src.description

                    else
                        dst.description

        updatedDst =
            { dst | files = newDstTree, commitId = newDstCid, description = newDstDesc }

        ( newSrcCid, r2 ) =
            nextCommitId (src.changeId ++ ":after-squash") r1

        updatedSrc =
            { src | files = remainingSrcTree, commitId = newSrcCid }

        r3 =
            { r2
                | commits =
                    r2.commits
                        |> Dict.insert dst.changeId updatedDst
                        |> Dict.insert src.changeId updatedSrc
            }

        ( r4, rebased ) =
            rebaseDescendantsOf dst.changeId oldDstTree r3

        r5 =
            recordOp ("squash " ++ String.left 4 src.changeId ++ " into " ++ String.left 4 dst.changeId) r4

        rebaseLines =
            if rebased > 0 then
                [ [ ansi Cyan ("Rebased " ++ String.fromInt rebased ++ " descendant commit(s).") ] ]

            else
                []

        prefixes =
            shortestPrefixes r5
    in
    ( r5
    , resultWithLines
        ([ [ ansi Green ("Squashed " ++ String.fromInt (List.length filesToMove) ++ " file(s) from ") ]
            ++ formatChangeId prefixes src.changeId
            ++ [ ansi Default " into " ]
            ++ formatChangeId prefixes dst.changeId
         ]
            ++ rebaseLines
        )
    )


cmdSplit : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdSplit args repo =
    let
        targetExpr =
            findFlagValue "-r" args |> Maybe.withDefault "@"

        maybeMsg =
            case findFlagValue "-m" args of
                Just m ->
                    Just m

                Nothing ->
                    findFlagValue "--message" args

        fileArgs =
            stripFlagsWithValues [ "-r", "-m", "--message" ] args
    in
    case resolveOne targetExpr repo of
        Err e ->
            ( repo, errorLines e )

        Ok targetId ->
            case Dict.get targetId repo.commits of
                Nothing ->
                    ( repo, errorLines "Commit not found." )

                Just c ->
                    let
                        changed =
                            filesChangedInCommit c repo
                    in
                    if c.immutable then
                        ( repo, errorLines "Cannot split an immutable commit." )

                    else if List.length changed < 2 then
                        ( repo, errorLines "Commit needs at least 2 changed files to split." )

                    else if List.isEmpty fileArgs then
                        ( repo
                        , { output =
                                [ [ ansi Cyan "Opening :builtin split editor in terminal (or pass files: 'jj split src/config.rs -m \"...\"')." ] ]
                          , isError = False
                          , uiActions =
                                [ OpenSplitTui
                                    { commitId = targetId
                                    , files = changed
                                    , message = maybeMsg
                                    }
                                ]
                          }
                        )

                    else
                        applySplit targetId fileArgs maybeMsg repo


applySplit : String -> List String -> Maybe String -> JjRepo -> ( JjRepo, CommandResult )
applySplit targetId selectedFiles maybeMsg repo =
    case Dict.get targetId repo.commits of
        Nothing ->
            ( repo, errorLines "Commit not found." )

        Just orig ->
            let
                changed =
                    filesChangedInCommit orig repo

                validSelected =
                    List.filter (\p -> List.member p changed) selectedFiles
                        |> Set.fromList
                        |> Set.toList
            in
            if List.isEmpty validSelected || List.length validSelected >= List.length changed then
                ( repo, errorLines "Select at least 1 changed file (and not all files) to split." )

            else
                let
                    pTree =
                        parentTreeOf orig repo

                    firstTree =
                        List.foldl
                            (\p acc ->
                                case Dict.get p orig.files of
                                    Just v ->
                                        Dict.insert p v acc

                                    Nothing ->
                                        Dict.remove p acc
                            )
                            pTree
                            validSelected

                    ( secondChgId, r1 ) =
                        nextChangeId (orig.changeId ++ ":split2") repo

                    ( firstCid, r2 ) =
                        nextCommitId (orig.changeId ++ ":split1") r1

                    ( secondCid, r3 ) =
                        nextCommitId secondChgId r2

                    firstCommit =
                        { orig
                            | commitId = firstCid
                            , files = firstTree
                            , description = Maybe.withDefault orig.description maybeMsg
                        }

                    secondCommit =
                        { changeId = secondChgId
                        , commitId = secondCid
                        , parents = [ orig.changeId ]
                        , description = orig.description ++ " (part 2)"
                        , files = orig.files
                        , immutable = False
                        , timestamp = r3.stepCounter
                        }

                    -- Reparent orig's children onto secondCommit
                    reparentedCommits =
                        Dict.map
                            (\cid c ->
                                if cid /= secondChgId && List.member orig.changeId c.parents then
                                    { c
                                        | parents =
                                            List.map
                                                (\p ->
                                                    if p == orig.changeId then
                                                        secondChgId

                                                    else
                                                        p
                                                )
                                                c.parents
                                    }

                                else
                                    c
                            )
                            r3.commits
                            |> Dict.insert orig.changeId firstCommit
                            |> Dict.insert secondChgId secondCommit

                    nextWc =
                        if r3.workingCopyId == orig.changeId then
                            secondChgId

                        else
                            r3.workingCopyId

                    r4 =
                        { r3
                            | commits = reparentedCommits
                            , workingCopyId = nextWc
                        }
                            |> recordOp ("split commit " ++ String.left 4 orig.changeId)

                    editorActions =
                        case maybeMsg of
                            Just _ ->
                                []

                            Nothing ->
                                let
                                    tpl =
                                        buildDescribeTemplate firstCommit r4
                                in
                                [ OpenDescribeBuffer
                                    { changeId = orig.changeId
                                    , shortId = tpl.shortId
                                    , initialText = tpl.initialText
                                    , mode = ModeDescribe
                                    }
                                ]

                    editorNote =
                        case maybeMsg of
                            Just _ ->
                                []

                            Nothing ->
                                [ [ dim "Opening editor for first commit description (Ctrl+S to save, Esc to skip)..." ] ]
                    prefixes =
                        shortestPrefixes r4
                in
                ( r4
                , { output =
                        [ [ ansi Green "Split into 2 commits:" ]
                        , [ ansi Default "  First  : " ] ++ formatChangeId prefixes orig.changeId ++ [ ansi Default (" (" ++ String.join ", " validSelected ++ ")") ]
                        , [ ansi Default "  Second : " ] ++ formatChangeId prefixes secondChgId ++ [ ansi Default " (remaining changes)" ]
                        ]
                            ++ editorNote
                  , isError = False
                  , uiActions = editorActions
                  }
                )


cmdRebase : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdRebase args repo =
    let
        maybeSrc =
            findFirstFlagValue [ "-s", "--source" ] args |> Maybe.map (\s -> ( "s", s ))

        maybeRev =
            findFirstFlagValue [ "-r", "--revisions" ] args |> Maybe.map (\s -> ( "r", s ))

        maybeBranch =
            findFirstFlagValue [ "-b", "--branch" ] args |> Maybe.map (\s -> ( "b", s ))

        maybeDst =
            findFirstFlagValue [ "-o", "--onto", "-d", "--destination" ] args

        modePair =
            case ( maybeRev, maybeSrc, maybeBranch ) of
                ( Just p, _, _ ) ->
                    p

                ( _, Just p, _ ) ->
                    p

                ( _, _, Just p ) ->
                    p

                ( Nothing, Nothing, Nothing ) ->
                    ( "s", "@" )
    in
    case maybeDst of
        Nothing ->
            ( repo, errorLines "Please supply a destination with -o or -d <rev> (e.g. 'jj rebase -s @ -o master')." )

        Just dstExpr ->
            case ( resolveOne (Tuple.second modePair) repo, resolveOne dstExpr repo ) of
                ( Err e, _ ) ->
                    ( repo, errorLines e )

                ( _, Err e ) ->
                    ( repo, errorLines e )

                ( Ok srcId, Ok dstId ) ->
                    if srcId == dstId then
                        ( repo, errorLines "Cannot rebase a commit onto itself." )

                    else
                        case Dict.get srcId repo.commits of
                            Nothing ->
                                ( repo, errorLines "Source commit not found." )

                            Just srcCommit ->
                                if srcCommit.immutable then
                                    ( repo, errorLines "Cannot rebase an immutable commit." )

                                else if Tuple.first modePair == "r" then
                                    rebaseSingleCommit srcCommit dstId repo

                                else
                                    rebaseSubtree srcCommit dstId repo


rebaseSubtree : JjCommit -> String -> JjRepo -> ( JjRepo, CommandResult )
rebaseSubtree srcCommit dstId repo =
    let
        oldParentTree =
            parentTreeOf srcCommit repo

        ( newCid, r1 ) =
            nextCommitId (srcCommit.changeId ++ ":rebased") repo

        -- Reparent src onto dst
        dstTree =
            Dict.get dstId r1.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

        mergedSrcTree =
            Merge.mergeFileTrees
                { base = oldParentTree
                , left = dstTree
                , right = srcCommit.files
                , leftLabel = String.left 4 dstId
                , rightLabel = String.left 4 srcCommit.changeId
                }

        updatedSrc =
            { srcCommit
                | parents = [ dstId ]
                , files = mergedSrcTree
                , commitId = newCid
            }

        r2 =
            { r1 | commits = Dict.insert srcCommit.changeId updatedSrc r1.commits }

        ( r3, descCount ) =
            rebaseDescendantsOf srcCommit.changeId srcCommit.files r2

        r4 =
            recordOp ("rebase " ++ String.left 4 srcCommit.changeId ++ " onto " ++ String.left 4 dstId) r3

        hadConflicts =
            Engine.Types.fileTreeHasConflicts srcCommit.files

        hasC =
            Engine.Types.fileTreeHasConflicts mergedSrcTree

        descConflicts =
            if not hasC then
                Set.remove srcCommit.changeId (descendantsOf srcCommit.changeId r4)
                    |> Set.toList
                    |> List.filterMap (\id -> Dict.get id r4.commits)
                    |> List.filter (\c -> Engine.Types.fileTreeHasConflicts c.files)

            else
                []

        conflictMsg =
            if hasC then
                [ [ bold BrightRed ("New conflicts appeared in " ++ String.left 4 srcCommit.changeId ++ " (and any descendants)!") ]
                , [ ansi BrightGreen "Notice: jj SUCCEEDED anyway — the conflict is stored right inside the commit." ]
                ]

            else if hadConflicts then
                [ [ ansi BrightGreen ("Existing conflicts in " ++ String.left 4 srcCommit.changeId ++ " resolved automatically!") ] ]
                    ++ (if List.isEmpty descConflicts then
                            []

                        else
                            [ [ ansi Yellow
                                    ("Note: descendant(s) still have conflicts: "
                                        ++ String.join ", " (List.map (\c -> String.left 4 c.changeId) descConflicts)
                                        ++ ". Run 'jj resolve -r <rev>' to resolve."
                                    )
                              ]
                            ]
                       )

            else
                []
        prefixes =
            shortestPrefixes r4
    in
    ( r4
    , resultWithLines
        ([ [ ansi Green ("Rebased " ++ String.fromInt (1 + descCount) ++ " commit(s) onto ") ]
            ++ formatChangeId prefixes dstId
         ]
            ++ conflictMsg
        )
    )


rebaseSingleCommit : JjCommit -> String -> JjRepo -> ( JjRepo, CommandResult )
rebaseSingleCommit srcCommit dstId repo =
    let
        oldParents =
            srcCommit.parents

        oldParentTree =
            parentTreeOf srcCommit repo

        dstTree =
            Dict.get dstId repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty

        -- Stitch direct children of src onto src's old parents
        oldChildren =
            childrenOf srcCommit.changeId repo

        reparented =
            List.foldl
                (\chId accCommits ->
                    case Dict.get chId accCommits of
                        Just ch ->
                            let
                                newParents =
                                    ch.parents
                                        |> List.concatMap
                                            (\p ->
                                                if p == srcCommit.changeId then
                                                    oldParents

                                                else
                                                    [ p ]
                                            )

                                ( chNewCid, _ ) =
                                    nextCommitId (chId ++ ":stitch") repo

                                newChFiles =
                                    Merge.mergeFileTrees
                                        { base = srcCommit.files
                                        , left = oldParentTree
                                        , right = ch.files
                                        , leftLabel = "old parent"
                                        , rightLabel = String.left 4 chId
                                        }

                                updatedCh =
                                    { ch | parents = newParents, files = newChFiles, commitId = chNewCid }
                            in
                            Dict.insert chId updatedCh accCommits

                        Nothing ->
                            accCommits
                )
                repo.commits
                oldChildren

        mergedSrcTree =
            Merge.mergeFileTrees
                { base = oldParentTree
                , left = dstTree
                , right = srcCommit.files
                , leftLabel = String.left 4 dstId
                , rightLabel = String.left 4 srcCommit.changeId
                }

        ( newSrcCid, r1 ) =
            nextCommitId (srcCommit.changeId ++ ":pluck") repo

        updatedSrc =
            { srcCommit
                | parents = [ dstId ]
                , files = mergedSrcTree
                , commitId = newSrcCid
            }

        r2 =
            { r1 | commits = Dict.insert srcCommit.changeId updatedSrc reparented }

        -- Also rebase stitched old children onto src's old parent tree
        ( r3, _ ) =
            List.foldl
                (\chId ( acc, n ) ->
                    let
                        ( a2, m ) =
                            rebaseDescendantsOf chId
                                (Dict.get chId repo.commits |> Maybe.map .files |> Maybe.withDefault Dict.empty)
                                acc
                    in
                    ( a2, n + m )
                )
                ( r2, 0 )
                oldChildren

        r4 =
            recordOp ("rebase -r " ++ String.left 4 srcCommit.changeId ++ " onto " ++ String.left 4 dstId) r3

        stitchNote =
            if List.isEmpty oldChildren then
                []

            else
                [ [ ansi Cyan ("Rebased " ++ String.fromInt (List.length oldChildren) ++ " child commit(s) onto old parent.") ] ]
        prefixes =
            shortestPrefixes r4
    in
    ( r4
    , resultWithLines
        ([ [ ansi Green "Rebased 1 commit (" ]
            ++ formatChangeId prefixes srcCommit.changeId
            ++ [ ansi Green ") onto " ]
            ++ formatChangeId prefixes dstId
         ]
            ++ stitchNote
        )
    )


conflictedFilesIn : JjCommit -> List ( String, ConflictData )
conflictedFilesIn commit =
    Dict.toList commit.files
        |> List.filterMap
            (\( path, state ) ->
                case state of
                    Conflict cd ->
                        Just ( path, cd )

                    Clean _ ->
                        Nothing
            )


mkResolveBufferAction : JjRepo -> String -> String -> ConflictData -> UiAction
mkResolveBufferAction repo changeId path cd =
    let
        prefixes =
            shortestPrefixes repo

        pfxLen =
            Dict.get changeId prefixes |> Maybe.withDefault 2

        shortId =
            String.left pfxLen changeId
    in
    OpenResolveBuffer
        { changeId = changeId
        , shortId = shortId
        , path = path
        , initialText = Engine.Types.fileToDisplayText JjMode (Conflict cd)
        , leftText = cd.left
        , rightText = cd.right
        , leftLabel = cd.leftLabel
        , rightLabel = cd.rightLabel
        }


cmdResolve : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdResolve args repo =
    let
        targetExpr =
            findFirstFlagValue [ "-r", "--revision" ] args |> Maybe.withDefault "@"

        isList =
            List.member "-l" args || List.member "--list" args

        maybeTool =
            findFlagValue "--tool" args

        pathArgs =
            stripFlagsWithValues [ "-r", "--revision", "--tool" ] args
                |> List.filter (\a -> a /= "-l" && a /= "--list")
    in
    case resolveOne targetExpr repo of
        Err err ->
            ( repo, errorLines err )

        Ok cid ->
            case Dict.get cid repo.commits of
                Nothing ->
                    ( repo, errorLines "Commit not found." )

                Just commit ->
                    let
                        allConflicts =
                            conflictedFilesIn commit

                        invalidPaths =
                            pathArgs
                                |> List.filter (\p -> not (List.any (\( cp, _ ) -> cp == p) allConflicts))

                        matched =
                            if List.isEmpty pathArgs then
                                allConflicts

                            else
                                allConflicts
                                    |> List.filter (\( cp, _ ) -> List.member cp pathArgs)
                    in
                    if List.isEmpty allConflicts then
                        ( repo, errorLines "No conflicts found at this revision." )

                    else if not (List.isEmpty invalidPaths) then
                        ( repo, errorLines ("No conflict found in: " ++ String.join ", " invalidPaths) )

                    else if isList then
                        let
                            lines =
                                matched
                                    |> List.map (\( p, _ ) -> [ bold Red p, dim "    2-sided conflict" ])
                        in
                        ( repo, resultWithLines lines )

                    else if commit.immutable then
                        ( repo, errorLines "Cannot resolve conflicts in an immutable commit." )

                    else
                        case maybeTool of
                            Just ":ours" ->
                                resolveWithSide True commit matched repo

                            Just ":theirs" ->
                                resolveWithSide False commit matched repo

                            Nothing ->
                                openResolveFirst commit matched repo

                            Just ":editor" ->
                                openResolveFirst commit matched repo

                            Just other ->
                                ( repo, errorLines ("Unknown merge tool '" ++ other ++ "'. Supported: :editor, :ours, :theirs.") )


openResolveFirst : JjCommit -> List ( String, ConflictData ) -> JjRepo -> ( JjRepo, CommandResult )
openResolveFirst commit matched repo =
    case matched of
        [] ->
            ( repo, errorLines "No conflicts found at this revision." )

        ( path, cd ) :: _ ->
            ( repo
            , { output =
                    [ [ dim ("Opening merge editor for " ++ path ++ " (Accept side 1 / side 2 or edit + Ctrl+S, Esc to cancel)...") ] ]
              , isError = False
              , uiActions = [ mkResolveBufferAction repo commit.changeId path cd ]
              }
            )


resolveWithSide : Bool -> JjCommit -> List ( String, ConflictData ) -> JjRepo -> ( JjRepo, CommandResult )
resolveWithSide useLeft commit matched repo =
    let
        oldTree =
            commit.files

        resolvedPaths =
            List.map Tuple.first matched

        newFiles =
            List.foldl
                (\( path, cd ) acc ->
                    Dict.insert path
                        (Clean
                            (if useLeft then
                                cd.left

                             else
                                cd.right
                            )
                        )
                        acc
                )
                commit.files
                matched

        ( newCid, r1 ) =
            nextCommitId (commit.changeId ++ ":resolve") repo

        updatedCommit =
            { commit | files = newFiles, commitId = newCid }

        r2 =
            { r1 | commits = Dict.insert commit.changeId updatedCommit r1.commits }

        ( r3, rebased ) =
            rebaseDescendantsOf commit.changeId oldTree r2

        r4 =
            recordOp ("resolve conflicts in " ++ String.join ", " resolvedPaths) r3

        rebaseLines =
            if rebased > 0 then
                [ [ ansi Cyan ("Rebased " ++ String.fromInt rebased ++ " descendant commit(s).") ] ]

            else
                []
    in
    ( r4
    , resultWithLines
        ([ [ ansi Green ("Resolved conflicts in: " ++ String.join ", " resolvedPaths) ] ]
            ++ rebaseLines
        )
    )


applyResolve : String -> String -> String -> JjRepo -> ( JjRepo, CommandResult )
applyResolve changeId path resolvedText repo =
    case Dict.get changeId repo.commits of
        Nothing ->
            ( repo, errorLines "Commit not found." )

        Just commit ->
            if commit.immutable then
                ( repo, errorLines "Cannot resolve conflicts in an immutable commit." )

            else if Merge.hasConflictMarkers resolvedText then
                ( repo, errorLines "Conflict markers still remain — edit them out or click Accept side 1 / side 2, then press Ctrl+S." )

            else
                let
                    oldTree =
                        commit.files

                    newFiles =
                        Dict.insert path (Clean resolvedText) commit.files

                    ( newCid, r1 ) =
                        nextCommitId (commit.changeId ++ ":resolve:" ++ path) repo

                    updatedCommit =
                        { commit | files = newFiles, commitId = newCid }

                    r2 =
                        { r1 | commits = Dict.insert commit.changeId updatedCommit r1.commits }

                    ( r3, rebased ) =
                        rebaseDescendantsOf commit.changeId oldTree r2

                    r4 =
                        recordOp ("resolve conflicts in " ++ path) r3

                    remaining =
                        conflictedFilesIn updatedCommit

                    nextActions =
                        case remaining of
                            ( nextPath, nextCd ) :: _ ->
                                [ mkResolveBufferAction r4 commit.changeId nextPath nextCd ]

                            [] ->
                                []

                    rebaseLines =
                        if rebased > 0 then
                            [ [ ansi Cyan ("Rebased " ++ String.fromInt rebased ++ " descendant commit(s).") ] ]

                        else
                            []

                    nextLines =
                        case remaining of
                            ( nextPath, _ ) :: _ ->
                                [ [ dim ("Opening next conflicted file: " ++ nextPath ++ "...") ] ]

                            [] ->
                                []
                in
                ( r4
                , { output =
                        [ [ ansi Green ("Resolved conflicts in " ++ path) ] ]
                            ++ rebaseLines
                            ++ nextLines
                  , isError = False
                  , uiActions = nextActions
                  }
                )


cmdAbsorb : JjRepo -> ( JjRepo, CommandResult )
cmdAbsorb repo =
    case workingCopyCommit repo of
        Nothing ->
            ( repo, errorLines "No working copy commit." )

        Just wc ->
            let
                pTree =
                    parentTreeOf wc repo

                changedFiles =
                    filesChangedInCommit wc repo

                -- Mutable ancestors ordered newest-first
                mutableAncestors =
                    topoSortNewestFirst repo
                        |> List.filter
                            (\c ->
                                c.changeId /= wc.changeId
                                    && not c.immutable
                                    && Set.member c.changeId (ancestorsOf wc.changeId repo)
                            )

                findOwner path =
                    mutableAncestors
                        |> List.filter (\c -> List.member path (filesChangedInCommit c repo))
                        |> List.head

                absorbOne path ( accRepo, absorbedList, skippedList ) =
                    case findOwner path of
                        Nothing ->
                            ( accRepo, absorbedList, path :: skippedList )

                        Just owner ->
                            case Dict.get wc.changeId accRepo.commits of
                                Nothing ->
                                    ( accRepo, absorbedList, path :: skippedList )

                                Just curWc ->
                                    let
                                        curOwner =
                                            Dict.get owner.changeId accRepo.commits |> Maybe.withDefault owner

                                        oldOwnerTree =
                                            curOwner.files

                                        newOwnerTree =
                                            case Dict.get path curWc.files of
                                                Just v ->
                                                    Dict.insert path v curOwner.files

                                                Nothing ->
                                                    Dict.remove path curOwner.files

                                        ( newOwnerCid, r1 ) =
                                            nextCommitId (curOwner.changeId ++ ":absorb:" ++ path) accRepo

                                        updatedOwner =
                                            { curOwner | files = newOwnerTree, commitId = newOwnerCid }

                                        -- Remove absorbed file change from wc (revert to parent's copy before descendant rebase)
                                        cleanedWcFiles =
                                            case Dict.get path pTree of
                                                Just v ->
                                                    Dict.insert path v curWc.files

                                                Nothing ->
                                                    Dict.remove path curWc.files

                                        ( newWcCid, r2 ) =
                                            nextCommitId (curWc.changeId ++ ":post-absorb:" ++ path) r1

                                        updatedWc =
                                            { curWc | files = cleanedWcFiles, commitId = newWcCid }

                                        r3 =
                                            { r2
                                                | commits =
                                                    r2.commits
                                                        |> Dict.insert curOwner.changeId updatedOwner
                                                        |> Dict.insert curWc.changeId updatedWc
                                            }

                                        ( r4, _ ) =
                                            rebaseDescendantsOf curOwner.changeId oldOwnerTree r3
                                    in
                                    ( r4, ( path, curOwner.changeId ) :: absorbedList, skippedList )
            in
            if List.isEmpty changedFiles then
                ( repo, resultWithLines [ [ dim "Nothing to absorb (working copy is empty)." ] ] )

            else
                let
                    ( finalRepo, absorbed, skipped ) =
                        List.foldl absorbOne ( repo, [], [] ) changedFiles

                    recorded =
                        if List.isEmpty absorbed then
                            finalRepo

                        else
                            recordOp ("absorb " ++ String.fromInt (List.length absorbed) ++ " file(s)") finalRepo

                    prefixes =
                        shortestPrefixes recorded

                    absorbedLines =
                        List.reverse absorbed
                            |> List.map
                                (\( path, cid ) ->
                                    [ ansi Green ("  ✓ " ++ path ++ " -> ") ] ++ formatChangeId prefixes cid
                                )

                    skippedLines =
                        if List.isEmpty skipped then
                            []

                        else
                            [ [ dim ("  (remained in @: " ++ String.join ", " (List.reverse skipped) ++ ")") ] ]
                in
                ( recorded
                , resultWithLines
                    ([ [ bold BrightGreen ("Absorbed changes into " ++ String.fromInt (List.length absorbed) ++ " commit(s):") ] ]
                        ++ absorbedLines
                        ++ skippedLines
                    )
                )


cmdAbandon : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdAbandon args repo =
    let
        expr =
            if List.isEmpty args then
                "@"

            else
                String.join " " args
    in
    case evalRevset expr repo of
        Err e ->
            ( repo, errorLines e )

        Ok [] ->
            ( repo, resultWithLines [ [ dim "No revisions matched to abandon." ] ] )

        Ok toAbandon ->
            let
                mutableTargets =
                    toAbandon
                        |> List.filter
                            (\cid ->
                                Dict.get cid repo.commits
                                    |> Maybe.map (not << .immutable)
                                    |> Maybe.withDefault False
                            )
            in
            if List.isEmpty mutableTargets then
                ( repo, errorLines "Refusing to abandon immutable commits." )

            else
                let
                    abandonOne cid accRepo =
                        case Dict.get cid accRepo.commits of
                            Nothing ->
                                accRepo

                            Just victim ->
                                let
                                    withoutVictim =
                                        Dict.remove cid accRepo.commits

                                    reparented =
                                        Dict.map
                                            (\_ c ->
                                                if List.member cid c.parents then
                                                    { c
                                                        | parents =
                                                            List.concatMap
                                                                (\p ->
                                                                    if p == cid then
                                                                        victim.parents

                                                                    else
                                                                        [ p ]
                                                                )
                                                                c.parents
                                                    }

                                                else
                                                    c
                                            )
                                            withoutVictim

                                    -- Update bookmarks pointing to victim
                                    updatedBookmarks =
                                        case victim.parents of
                                            p :: _ ->
                                                Dict.map
                                                    (\_ t ->
                                                        if t == cid then
                                                            p

                                                        else
                                                            t
                                                    )
                                                    accRepo.bookmarks

                                            [] ->
                                                accRepo.bookmarks

                                    ( nextWc, nextCommits, nextStep ) =
                                        if accRepo.workingCopyId == cid then
                                            let
                                                pId =
                                                    List.head victim.parents |> Maybe.withDefault "root"

                                                pFiles =
                                                    Dict.get pId reparented |> Maybe.map .files |> Maybe.withDefault Dict.empty

                                                newWcId =
                                                    Hash.changeIdFromSeed ("abandon-wc:" ++ String.fromInt (accRepo.stepCounter + 1))

                                                newWcCid =
                                                    Hash.commitIdFromSeed (newWcId ++ ":" ++ String.fromInt (accRepo.stepCounter + 1))

                                                newWc =
                                                    { changeId = newWcId
                                                    , commitId = newWcCid
                                                    , parents = [ pId ]
                                                    , description = ""
                                                    , files = pFiles
                                                    , immutable = False
                                                    , timestamp = accRepo.stepCounter + 1
                                                    }
                                            in
                                            ( newWcId, Dict.insert newWcId newWc reparented, accRepo.stepCounter + 1 )

                                        else
                                            ( accRepo.workingCopyId, reparented, accRepo.stepCounter )
                                in
                                { accRepo
                                    | commits = nextCommits
                                    , bookmarks = updatedBookmarks
                                    , workingCopyId = nextWc
                                    , stepCounter = nextStep
                                }

                    afterAbandon =
                        List.foldl abandonOne repo mutableTargets
                            |> recordOp ("abandon " ++ String.fromInt (List.length mutableTargets) ++ " commit(s)")
                in
                ( afterAbandon
                , resultWithLines
                    [ [ ansi Yellow ("Abandoned " ++ String.fromInt (List.length mutableTargets) ++ " commit(s).") ]
                    , [ dim "Tip: changed your mind? Run 'jj undo'!" ]
                    ]
                )


cmdOp : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdOp args repo =
    case args of
        "log" :: rest ->
            let
                maybeLimit =
                    case findFlagValue "-n" rest of
                        Just s ->
                            String.toInt s

                        Nothing ->
                            findFlagValue "--limit" rest |> Maybe.andThen String.toInt

                entries =
                    case maybeLimit of
                        Just n ->
                            List.take (max 0 n) repo.opLog

                        Nothing ->
                            repo.opLog

                lines =
                    List.indexedMap
                        (\idx entry ->
                            let
                                marker =
                                    if idx == 0 then
                                        bold BrightGreen "@  "

                                    else
                                        ansi Default "○  "
                            in
                            [ marker
                            , bold BrightBlue (String.left 8 entry.opId)
                            , dim (String.dropLeft 8 entry.opId)
                            , ansi Default ("  " ++ entry.description)
                            ]
                        )
                        entries
            in
            ( repo, resultWithLines lines )

        [ "restore", opPrefix ] ->
            let
                matches =
                    List.filter (\e -> String.startsWith opPrefix e.opId) repo.opLog
            in
            case matches of
                [ entry ] ->
                    let
                        restored =
                            { repo
                                | commits = entry.snapshot.commits
                                , workingCopyId = entry.snapshot.workingCopyId
                                , bookmarks = entry.snapshot.bookmarks
                                , remoteBookmarks = entry.snapshot.remoteBookmarks
                                , trackedBookmarks = entry.snapshot.trackedBookmarks
                            }
                                |> recordOp ("restore to operation " ++ String.left 8 entry.opId)

                        prefixes =
                            shortestPrefixes restored

                        wcLines =
                            case workingCopyCommit restored of
                                Just wc ->
                                    [ [ ansi Default "Working copy  (@) now at: " ]
                                        ++ formatCommitSummary restored prefixes wc (isCommitEmpty wc restored) True
                                    ]

                                Nothing ->
                                    []
                    in
                    ( restored
                    , resultWithLines
                        ([ [ ansi Default "Restored to operation: "
                           , bold BrightBlue (String.left 8 entry.opId)
                           , dim (String.dropLeft 8 entry.opId)
                           , ansi Default ("  " ++ entry.description)
                           ]
                         ]
                            ++ wcLines
                        )
                    )

                [] ->
                    ( repo, errorLines ("No operation found matching prefix '" ++ opPrefix ++ "'.") )

                _ ->
                    ( repo, errorLines ("Operation prefix '" ++ opPrefix ++ "' is ambiguous.") )

        _ ->
            ( repo, errorLines "usage: jj op log [-n <N>] | jj op restore <op-id>" )


cmdUndo : JjRepo -> ( JjRepo, CommandResult )
cmdUndo repo =
    let
        targetIdx =
            case repo.undoCursor of
                Nothing ->
                    1

                Just k ->
                    k + 1

        maybeEntry =
            List.drop targetIdx repo.opLog |> List.head
    in
    case maybeEntry of
        Nothing ->
            ( repo, errorLines "Nothing earlier in the operation log to undo." )

        Just entry ->
            let
                undone =
                    List.drop (targetIdx - 1) repo.opLog
                        |> List.head
                        |> Maybe.map .description
                        |> Maybe.withDefault "operation"

                restoredBase =
                    { repo
                        | commits = entry.snapshot.commits
                        , workingCopyId = entry.snapshot.workingCopyId
                        , bookmarks = entry.snapshot.bookmarks
                        , remoteBookmarks = entry.snapshot.remoteBookmarks
                        , trackedBookmarks = entry.snapshot.trackedBookmarks
                    }
                        |> recordOp ("undo: restore to operation " ++ String.left 8 entry.opId)

                restored =
                    { restoredBase | undoCursor = Just (targetIdx + 1) }

                prefixes =
                    shortestPrefixes restored

                wcLines =
                    case workingCopyCommit restored of
                        Just wc ->
                            [ [ ansi Default "Working copy  (@) now at: " ]
                                ++ formatCommitSummary restored prefixes wc (isCommitEmpty wc restored) True
                            ]

                        Nothing ->
                            []
            in
            ( restored
            , resultWithLines
                ([ [ ansi Default "Undid operation: ", ansi Default undone ]
                 , [ ansi Default "Restored to operation: "
                   , bold BrightBlue (String.left 8 entry.opId)
                   , dim (String.dropLeft 8 entry.opId)
                   , ansi Default ("  " ++ entry.description)
                   ]
                 ]
                    ++ wcLines
                )
            )


cmdBookmark : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdBookmark args repo =
    case args of
        [] ->
            listBookmarks repo

        "list" :: _ ->
            listBookmarks repo

        "l" :: _ ->
            listBookmarks repo

        "create" :: name :: rest ->
            let
                targetExpr =
                    findFlagValue "-r" rest |> Maybe.withDefault "@"
            in
            if Dict.member name repo.bookmarks then
                ( repo, errorLines ("Bookmark '" ++ name ++ "' already exists. Use 'jj bookmark set " ++ name ++ " -r ...'.") )

            else
                setBookmark name targetExpr repo

        "c" :: name :: rest ->
            setBookmark name (findFlagValue "-r" rest |> Maybe.withDefault "@") repo

        "set" :: name :: rest ->
            let
                targetExpr =
                    findFlagValue "-r" rest
                        |> (\m ->
                                case m of
                                    Just _ ->
                                        m

                                    Nothing ->
                                        findFlagValue "--to" rest
                           )
                        |> Maybe.withDefault "@"
            in
            setBookmark name targetExpr repo

        "s" :: name :: rest ->
            setBookmark name (findFlagValue "-r" rest |> Maybe.withDefault "@") repo

        "move" :: name :: rest ->
            let
                targetExpr =
                    findFlagValue "--to" rest
                        |> (\m ->
                                case m of
                                    Just _ ->
                                        m

                                    Nothing ->
                                        findFlagValue "-r" rest
                           )
                        |> Maybe.withDefault "@"
            in
            setBookmark name targetExpr repo

        "m" :: name :: rest ->
            setBookmark name (findFlagValue "--to" rest |> Maybe.withDefault "@") repo

        "delete" :: name :: _ ->
            if Dict.member name repo.bookmarks then
                ( { repo
                    | bookmarks = Dict.remove name repo.bookmarks
                    , trackedBookmarks = Set.remove name repo.trackedBookmarks
                  }
                    |> recordOp ("delete bookmark " ++ name)
                , resultWithLines [ plain ("Deleted bookmark '" ++ name ++ "'.") ]
                )

            else
                ( repo, errorLines ("Bookmark '" ++ name ++ "' not found.") )

        "track" :: rest ->
            let
                positional =
                    rest
                        |> stripFlagsWithValues [ "--remote" ]
                        |> List.filter (\a -> not (String.startsWith "--remote=" a))
            in
            case List.head positional of
                Nothing ->
                    ( repo, errorLines "usage: jj bookmark track <name>[@origin] [--remote=origin]" )

                Just rawName ->
                    let
                        name =
                            if String.endsWith "@origin" rawName then
                                String.dropRight 7 rawName

                            else
                                rawName

                        remoteKey =
                            name ++ "@origin"

                        hasLocal =
                            Dict.member name repo.bookmarks

                        remoteTarget =
                            Dict.get remoteKey repo.remoteBookmarks
                    in
                    if not hasLocal && remoteTarget == Nothing then
                        ( repo, errorLines ("Bookmark '" ++ name ++ "' does not exist locally or on origin.") )

                    else
                        let
                            nextBookmarks =
                                case ( hasLocal, remoteTarget ) of
                                    ( False, Just cid ) ->
                                        Dict.insert name cid repo.bookmarks

                                    _ ->
                                        repo.bookmarks

                            r1 =
                                { repo
                                    | bookmarks = nextBookmarks
                                    , trackedBookmarks = Set.insert name repo.trackedBookmarks
                                }
                                    |> recordOp ("track bookmark " ++ name)
                        in
                        ( r1
                        , resultWithLines
                            [ [ ansi Green ("Started tracking bookmark " ++ remoteKey ++ ".") ]
                            , [ dim "Future 'jj git push' commands will push it automatically." ]
                            ]
                        )

        _ ->
            ( repo, errorLines "usage: jj bookmark list | create <name> [-r rev] | set <name> [-r rev] | move <name> --to <rev> | track <name>[@origin] | delete <name>" )


setBookmark : String -> String -> JjRepo -> ( JjRepo, CommandResult )
setBookmark name targetExpr repo =
    case resolveOne targetExpr repo of
        Err e ->
            ( repo, errorLines e )

        Ok cid ->
            let
                r1 =
                    { repo | bookmarks = Dict.insert name cid repo.bookmarks }
                        |> recordOp ("set bookmark " ++ name ++ " to " ++ String.left 4 cid)
            in
            ( r1
            , resultWithLines
                [ [ ansi Magenta name, ansi Default " now points to ", bold BrightMagenta (String.left 4 cid) ] ]
            )


listBookmarks : JjRepo -> ( JjRepo, CommandResult )
listBookmarks repo =
    let
        locals =
            Dict.toList repo.bookmarks
                |> List.map (\( n, cid ) -> [ bold Magenta n, ansi Default ": ", bold BrightMagenta (String.left 4 cid) ])

        remotes =
            Dict.toList repo.remoteBookmarks
                |> List.map (\( n, cid ) -> [ ansi Cyan n, ansi Default ": ", dim (String.left 4 cid) ])
    in
    if List.isEmpty locals && List.isEmpty remotes then
        ( repo, resultWithLines [ [ dim "(no bookmarks)" ] ] )

    else
        ( repo, resultWithLines (locals ++ remotes) )


cmdGit : List String -> JjRepo -> ( JjRepo, CommandResult )
cmdGit args repo =
    case args of
        "fetch" :: _ ->
            case repo.remoteUpstream of
                Nothing ->
                    ( repo, resultWithLines [ [ dim "Nothing changed." ] ] )

                Just upstream ->
                    let
                        mergedCommits =
                            List.foldl (\c acc -> Dict.insert c.changeId c acc) repo.commits upstream.newCommits

                        mergedRemotes =
                            Dict.union upstream.updatedRemoteBookmarks repo.remoteBookmarks

                        r1 =
                            { repo
                                | commits = mergedCommits
                                , remoteBookmarks = mergedRemotes
                                , remoteUpstream = Nothing
                            }
                                |> recordOp "git fetch"

                        lines =
                            Dict.keys upstream.updatedRemoteBookmarks
                                |> List.map (\b -> [ ansi Cyan ("bookmark: " ++ b ++ " [updated]") ])
                    in
                    ( r1
                    , resultWithLines ([ [ ansi Green "Fetched from origin:" ] ] ++ lines)
                    )

        "push" :: rest ->
            let
                maybeBookmark =
                    findFlagValue "-b" rest
                        |> (\m ->
                                case m of
                                    Just _ ->
                                        m

                                    Nothing ->
                                        findFlagValue "--bookmark" rest
                           )

                maybeChange =
                    findFlagValue "-c" rest
                        |> (\m ->
                                case m of
                                    Just _ ->
                                        m

                                    Nothing ->
                                        findFlagValue "--change" rest
                           )
            in
            case ( maybeChange, maybeBookmark ) of
                ( Just revExpr, _ ) ->
                    case resolveOne revExpr repo of
                        Err e ->
                            ( repo, errorLines e )

                        Ok cid ->
                            let
                                bmName =
                                    "push-" ++ String.left 6 cid

                                r1 =
                                    { repo
                                        | bookmarks = Dict.insert bmName cid repo.bookmarks
                                        , remoteBookmarks = Dict.insert (bmName ++ "@origin") cid repo.remoteBookmarks
                                        , trackedBookmarks = Set.insert bmName repo.trackedBookmarks
                                    }
                                        |> recordOp ("git push -c " ++ String.left 4 cid)
                            in
                            ( r1
                            , resultWithLines
                                [ [ ansi Green ("Created bookmark " ++ bmName ++ " and pushed to origin!") ]
                                , [ ansi Cyan ("  " ++ bmName ++ "@origin -> " ++ String.left 4 cid) ]
                                ]
                            )

                ( _, Just bmName ) ->
                    case Dict.get bmName repo.bookmarks of
                        Nothing ->
                            ( repo, errorLines ("Bookmark '" ++ bmName ++ "' does not exist. Create it with 'jj bookmark create " ++ bmName ++ " -r @-'.") )

                        Just cid ->
                            let
                                r1 =
                                    { repo
                                        | remoteBookmarks = Dict.insert (bmName ++ "@origin") cid repo.remoteBookmarks
                                        , trackedBookmarks = Set.insert bmName repo.trackedBookmarks
                                    }
                                        |> recordOp ("git push -b " ++ bmName)
                            in
                            ( r1
                            , resultWithLines
                                [ [ ansi Green ("Changes to push to origin:") ]
                                , [ ansi Cyan ("  Add/update bookmark " ++ bmName ++ " -> " ++ String.left 4 cid) ]
                                , [ bold BrightGreen "Done!" ]
                                ]
                            )

                ( Nothing, Nothing ) ->
                    if List.member "--all" rest then
                        let
                            updatedRemotes =
                                Dict.foldl (\n cid acc -> Dict.insert (n ++ "@origin") cid acc) repo.remoteBookmarks repo.bookmarks

                            allTracked =
                                Set.union repo.trackedBookmarks (Set.fromList (Dict.keys repo.bookmarks))

                            r1 =
                                { repo
                                    | remoteBookmarks = updatedRemotes
                                    , trackedBookmarks = allTracked
                                }
                                    |> recordOp "git push --all"
                        in
                        ( r1, resultWithLines [ [ bold BrightGreen "Pushed all bookmarks to origin." ] ] )

                    else
                        let
                            wcAncestors =
                                ancestorsOf repo.workingCopyId repo

                            isBehindOrEqual name cid =
                                case Dict.get (name ++ "@origin") repo.remoteBookmarks of
                                    Just remoteCid ->
                                        Set.member cid (ancestorsOf remoteCid repo)

                                    Nothing ->
                                        False

                            pending =
                                Dict.toList repo.bookmarks
                                    |> List.filter
                                        (\( name, cid ) ->
                                            Set.member cid wcAncestors
                                                && not (isBehindOrEqual name cid)
                                        )

                            isTracked name =
                                Set.member name repo.trackedBookmarks || Dict.member (name ++ "@origin") repo.remoteBookmarks

                            ( trackedPending, untrackedPending ) =
                                List.partition (\( name, _ ) -> isTracked name) pending
                        in
                        if not (List.isEmpty trackedPending) then
                            let
                                nextRemotes =
                                    List.foldl (\( n, cid ) acc -> Dict.insert (n ++ "@origin") cid acc) repo.remoteBookmarks trackedPending

                                nextTracked =
                                    List.foldl (\( n, _ ) acc -> Set.insert n acc) repo.trackedBookmarks trackedPending

                                r1 =
                                    { repo
                                        | remoteBookmarks = nextRemotes
                                        , trackedBookmarks = nextTracked
                                    }
                                        |> recordOp "git push"

                                bmLines =
                                    trackedPending
                                        |> List.map (\( n, cid ) -> [ ansi Cyan ("  Add/update bookmark " ++ n ++ " -> " ++ String.left 4 cid) ])
                            in
                            ( r1
                            , resultWithLines
                                ([ [ ansi Green "Changes to push to origin:" ] ]
                                    ++ bmLines
                                    ++ [ [ bold BrightGreen "Done!" ] ]
                                )
                            )

                        else if not (List.isEmpty untrackedPending) then
                            let
                                sample =
                                    List.head untrackedPending |> Maybe.map Tuple.first |> Maybe.withDefault "feat"

                                names =
                                    List.map Tuple.first untrackedPending |> String.join ", "
                            in
                            ( repo
                            , resultWithLines
                                [ [ ansi Yellow ("Warning: Bookmark(s) not yet tracked on origin: " ++ names) ]
                                , [ dim ("Hint: run 'jj bookmark track " ++ sample ++ " --remote=origin' and then 'jj git push',") ]
                                , [ dim ("      or push and auto-track with 'jj git push -b " ++ sample ++ "'.") ]
                                ]
                            )

                        else
                            ( repo, resultWithLines [ [ dim "Nothing changed." ] ] )

        _ ->
            ( repo, errorLines "usage: jj git fetch | jj git push [-b <bookmark> | -c <rev> | --all]" )



-- HELPERS


findFirstFlagValue : List String -> List String -> Maybe String
findFirstFlagValue flags args =
    case flags of
        [] ->
            Nothing

        f :: rest ->
            case findFlagValue f args of
                Just val ->
                    Just val

                Nothing ->
                    findFirstFlagValue rest args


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


stripFlagsWithValues : List String -> List String -> List String
stripFlagsWithValues flags args =
    case args of
        [] ->
            []

        x :: y :: rest ->
            if List.member x flags then
                stripFlagsWithValues flags rest

            else
                x :: stripFlagsWithValues flags (y :: rest)

        [ x ] ->
            if List.member x flags then
                []

            else
                [ x ]
