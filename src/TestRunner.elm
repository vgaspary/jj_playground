port module TestRunner exposing (main)

import Dict
import Engine.Colocated as Colocated
import Engine.Git as Git exposing (GitHead(..))
import Engine.Jj as Jj
import Engine.Merge as Merge
import Engine.Shell as Shell exposing (RepoState(..))
import Engine.Types exposing (AnsiColor(..), FileState(..), RepoMode(..), UiAction(..))
import Json.Encode as Encode
import Lessons.Catalog as Catalog
import Lessons.ToyRepo as Toy
import Lessons.Types exposing (Chapter, StepContext)
import Platform


port reportResults : Encode.Value -> Cmd msg


type alias TestResult =
    { name : String
    , passed : Bool
    , detail : String
    }


main : Program () () ()
main =
    Platform.worker
        { init =
            \_ ->
                ( ()
                , reportResults (encodeResults allTests)
                )
        , update = \_ _ -> ( (), Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


encodeResults : List TestResult -> Encode.Value
encodeResults results =
    let
        passedCount =
            List.filter .passed results |> List.length

        totalCount =
            List.length results
    in
    Encode.object
        [ ( "passed", Encode.int passedCount )
        , ( "total", Encode.int totalCount )
        , ( "results"
          , Encode.list
                (\r ->
                    Encode.object
                        [ ( "name", Encode.string r.name )
                        , ( "passed", Encode.bool r.passed )
                        , ( "detail", Encode.string r.detail )
                        ]
                )
                results
          )
        ]


assert : String -> Bool -> String -> TestResult
assert name cond detail =
    { name = name
    , passed = cond
    , detail =
        if cond then
            "ok"

        else
            detail
    }


runSteps : List String -> RepoState -> RepoState
runSteps cmds initial =
    List.foldl (\cmd st -> Tuple.first (Shell.executeLine cmd st)) initial cmds


allTests : List TestResult
allTests =
    mergeTests
        ++ revsetTests
        ++ shellSedAndColorTests
        ++ gitUnitTests
        ++ jjUnitTests
        ++ colocatedUnitTests
        ++ List.concatMap verifyChapterPlaythrough Catalog.allChapters



-- ============================================================================
-- MERGE TESTS
-- ============================================================================


mergeTests : List TestResult
mergeTests =
    let
        base =
            "line1\nline2\nline3\nline4\nline5"

        cleanMerged =
            Merge.mergeThreeWay
                { base = base
                , left = "LINE1\nline2\nline3\nline4\nline5"
                , right = "line1\nline2\nline3\nline4\nLINE5"
                , leftLabel = "L"
                , rightLabel = "R"
                }

        conflictMerged =
            Merge.mergeThreeWay
                { base = base
                , left = "line1\nLEFT\nline3\nline4\nline5"
                , right = "line1\nRIGHT\nline3\nline4\nline5"
                , leftLabel = "L"
                , rightLabel = "R"
                }

        inheritedTree =
            Merge.mergeFileTrees
                { base = Dict.singleton "f.txt" conflictMerged
                , left = Dict.singleton "f.txt" (Clean "RESOLVED")
                , right = Dict.singleton "f.txt" conflictMerged
                , leftLabel = "ancestor"
                , rightLabel = "child"
                }

        jjMarkers =
            Merge.formatConflictMarkers JjMode
                { base = "a", left = "b", right = "c", leftLabel = "main", rightLabel = "feat" }
    in
    [ assert "Merge: disjoint edits merge cleanly"
        (cleanMerged == Clean "LINE1\nline2\nline3\nline4\nLINE5")
        "Expected clean merged text"
    , assert "Merge: overlapping edits produce Conflict"
        (Engine.Types.hasConflicts conflictMerged)
        "Expected Conflict"
    , assert "Merge: ancestor conflict resolution clears unchanged child"
        (Dict.get "f.txt" inheritedTree == Just (Clean "RESOLVED"))
        "Expected child to inherit resolved Clean value"
    , assert "Merge: marker detection works"
        (Merge.hasConflictMarkers jjMarkers && not (Merge.hasConflictMarkers "clean text"))
        "Marker detection mismatch"
    ]



-- ============================================================================
-- REVSET TESTS
-- ============================================================================


revsetTests : List TestResult
revsetTests =
    let
        c0 =
            Toy.mkJjCommit { changeSeed = "rs:0", parents = [], description = "root", files = Toy.baseFiles, immutable = True, timestamp = 1 }

        c1 =
            Toy.mkJjCommit { changeSeed = "rs:1", parents = [ c0.changeId ], description = "feature api", files = Dict.insert "api.ts" (Toy.apiBase ++ "\n// api") Toy.baseFiles, immutable = False, timestamp = 2 }

        c2 =
            Toy.mkJjCommit { changeSeed = "rs:2", parents = [ c1.changeId ], description = "", files = Dict.insert "api.ts" (Toy.apiBase ++ "\n// api") Toy.baseFiles, immutable = False, timestamp = 3 }

        jj =
            Toy.mkJjRepo
                { commits = [ c0, c1, c2 ]
                , workingCopyId = c2.changeId
                , bookmarks = [ ( "main", c0.changeId ) ]
                , remoteBookmarks = []
                , remoteUpstream = Nothing
                }
    in
    [ assert "Revset: @ resolves to working copy"
        (Jj.evalRevset "@" jj == Ok [ c2.changeId ])
        "Expected @"
    , assert "Revset: @- resolves to parent"
        (Jj.evalRevset "@-" jj == Ok [ c1.changeId ])
        "Expected @-"
    , assert "Revset: @-- resolves to grandparent"
        (Jj.evalRevset "@--" jj == Ok [ c0.changeId ])
        "Expected @--"
    , assert "Revset: empty() & mutable() & ~@ returns empty non-wc"
        (Jj.evalRevset "empty() & mutable() & ~@" jj == Ok [])
        "Expected empty list"
    , assert "Revset: main..@ returns mutable stack"
        (Jj.evalRevset "main..@" jj == Ok [ c2.changeId, c1.changeId ])
        "Expected [c2, c1]"
    , assert "Revset: description(feature) matches c1"
        (Jj.evalRevset "description(feature)" jj == Ok [ c1.changeId ])
        "Expected [c1]"
    , assert "Revset: file(api.ts) matches c1 and root"
        (Jj.evalRevset "file(api.ts)" jj == Ok [ c1.changeId, c0.changeId ])
        "Expected [c1, c0]"
    ]



-- ============================================================================
-- SHELL SED & TRUE JJ ST COLOR TESTS
-- ============================================================================


shellSedAndColorTests : List TestResult
shellSedAndColorTests =
    let
        c0 =
            Toy.mkJjCommit { changeSeed = "sc:0", parents = [], description = "init", files = Toy.baseFiles, immutable = True, timestamp = 1 }

        wc =
            Toy.mkJjCommit { changeSeed = "sc:wc", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 2 }

        s0 =
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, wc ]
                    , workingCopyId = wc.changeId
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = []
                    , remoteUpstream = Nothing
                    }
                )

        ( s1, sedRes ) =
            Shell.executeLine "sed -i 's/3000/8080/' config.json" s0

        ( _, stRes ) =
            Shell.executeLine "jj st" s1

        sedUpdated =
            case Shell.currentFileTree s1 |> Dict.get "config.json" of
                Just (Clean txt) ->
                    String.contains "8080" txt && not (String.contains "3000" txt)

                _ ->
                    False

        hasCyanM =
            stRes.output
                |> List.concat
                |> List.any (\sp -> sp.color == Cyan && sp.text == "M config.json")

        hasBrightMagWc =
            stRes.output
                |> List.concat
                |> List.any (\sp -> sp.color == BrightMagenta && sp.bold)

        hasBrightYellowNoDesc =
            stRes.output
                |> List.concat
                |> List.any (\sp -> sp.color == BrightYellow && sp.text == "(no description set)")
    in
    [ assert "Shell: sed -i edits file cleanly and silently"
        (sedUpdated && not sedRes.isError && List.isEmpty sedRes.output)
        "sed -i failed or produced unexpected output"
    , assert "jj st: emits true jj colors (cyan M, bright-magenta @, bright-yellow undescribed)"
        (hasCyanM && hasBrightMagWc && hasBrightYellowNoDesc)
        "Missing authentic jj st ANSI color spans"
    ]



-- ============================================================================
-- GIT / JJ / COLOCATED UNIT TESTS
-- ============================================================================


gitUnitTests : List TestResult
gitUnitTests =
    let
        c0 =
            Toy.mkGitCommit "gu:0" [] "init" Toy.baseFiles 1

        g0 =
            Toy.mkGitRepo
                { commits = [ c0 ]
                , branches = [ ( "main", c0.id ) ]
                , remoteBranches = []
                , remoteCommits = []
                , head = Attached "main"
                }

        ( s1, _ ) =
            Shell.executeLine "sed -i 's/3000/9999/' config.json" (InGit g0)

        s2 =
            runSteps [ "git add config.json", "git commit -m \"port 9999\"" ] s1

        okCommit =
            case s2 of
                InGit g ->
                    Dict.size g.commits == 2 && not (Git.isDirty g) && not (Git.isStaged g)

                _ ->
                    False

        ( sDirty, _ ) =
            Shell.editFileInState "auth.ts" "// wip" s2

        sStashed =
            runSteps [ "git stash", "git switch -c hotfix", "git switch main", "git stash pop" ] sDirty

        okStash =
            case sStashed of
                InGit g ->
                    List.isEmpty g.stashes && Git.isDirty g

                _ ->
                    False
    in
    [ assert "Git: add + commit creates clean commit" okCommit "Commit failed"
    , assert "Git: stash + switch + stash pop preserves WIP" okStash "Stash workflow failed"
    ]


jjUnitTests : List TestResult
jjUnitTests =
    let
        c0 =
            Toy.mkJjCommit { changeSeed = "ju:0", parents = [], description = "init", files = Toy.baseFiles, immutable = True, timestamp = 1 }

        c1 =
            Toy.mkJjCommit { changeSeed = "ju:1", parents = [ c0.changeId ], description = "step 1", files = Dict.insert "config.json" (Toy.replaceLine "3000" "8080" Toy.configBase) Toy.baseFiles, immutable = False, timestamp = 2 }

        c2 =
            Toy.mkJjCommit { changeSeed = "ju:2", parents = [ c1.changeId ], description = "step 2", files = Dict.insert "config.json" (Toy.replaceLine "3000" "8080" Toy.configBase) Toy.baseFiles |> Dict.insert "api.ts" (Toy.replaceLine "\"ok\"" "\"v2\"" Toy.apiBase), immutable = False, timestamp = 3 }

        jj0 =
            Toy.mkJjRepo
                { commits = [ c0, c1, c2 ]
                , workingCopyId = c2.changeId
                , bookmarks = [ ( "main", c0.changeId ) ]
                , remoteBookmarks = []
                , remoteUpstream = Nothing
                }

        afterAbandon =
            runSteps [ "jj abandon " ++ String.left 4 c2.changeId ] (InJj jj0)

        afterUndo =
            runSteps [ "jj undo" ] afterAbandon

        okUndo =
            case ( afterAbandon, afterUndo ) of
                ( InJj a, InJj u ) ->
                    not (Dict.member c2.changeId a.commits) && Dict.member c2.changeId u.commits

                _ ->
                    False

        ( afterEditC1, _ ) =
            runSteps [ "jj edit " ++ String.left 4 c1.changeId ] (InJj jj0)
                |> Shell.editFileInState "utils.ts" (Toy.utilsBase ++ "\n// auto-rebased")

        okAutoRebase =
            case afterEditC1 of
                InJj jj ->
                    case Dict.get c2.changeId jj.commits of
                        Just newC2 ->
                            newC2.commitId /= c2.commitId
                                && (case Dict.get "utils.ts" newC2.files of
                                        Just (Clean txt) ->
                                            String.contains "auto-rebased" txt

                                        _ ->
                                            False
                                   )

                        Nothing ->
                            False

                _ ->
                    False
    in
    [ assert "jj: abandon then undo restores commit atomically" okUndo "Undo failed"
    , assert "jj: editing ancestor auto-rebases descendant with same changeId" okAutoRebase "Descendant did not auto-rebase"
    ]
        ++ lesson2AndDescribeTests


linesToText : List Engine.Types.TermLine -> String
linesToText lines =
    lines
        |> List.map (\row -> List.map .text row |> String.concat)
        |> String.join "\n"


lesson2AndDescribeTests : List TestResult
lesson2AndDescribeTests =
    let
        ch2Init =
            Catalog.chapterById "the-interruption"
                |> Maybe.map (\ch -> ch.setup ())
                |> Maybe.withDefault (InJj (Toy.mkJjRepo { commits = [], workingCopyId = "", bookmarks = [], remoteBookmarks = [], remoteUpstream = Nothing }))

        ( afterNewMain, _ ) =
            Shell.executeLine "jj new main" ch2Init

        ( _, logRes ) =
            Shell.executeLine "jj log" afterNewMain

        logText =
            linesToText logRes.output

        logLines =
            String.lines logText

        lastLine =
            List.reverse logLines |> List.head |> Maybe.withDefault ""

        ( okNewMainParent, okAuthReset, mainShortPfx ) =
            case afterNewMain of
                InJj jj ->
                    let
                        mainId =
                            Dict.get "main" jj.bookmarks |> Maybe.withDefault ""

                        pfxLen =
                            Dict.get mainId (Jj.shortestPrefixes jj) |> Maybe.withDefault 1

                        wcOk =
                            case Jj.workingCopyCommit jj of
                                Just wc ->
                                    ( wc.parents == [ mainId ]
                                    , case Dict.get "auth.ts" wc.files of
                                        Just (Clean txt) ->
                                            not (String.contains "token.length > 8" txt)

                                        _ ->
                                            False
                                    )

                                Nothing ->
                                    ( False, False )
                    in
                    ( Tuple.first wcOk, Tuple.second wcOk, String.left pfxLen mainId )

                _ ->
                    ( False, False, "" )

        ( afterNewPrefix, _ ) =
            Shell.executeLine ("jj new " ++ mainShortPfx) ch2Init

        okNewPrefixParent =
            case ( ch2Init, afterNewPrefix ) of
                ( InJj initJj, InJj jj ) ->
                    let
                        mainId =
                            Dict.get "main" initJj.bookmarks |> Maybe.withDefault ""
                    in
                    Jj.workingCopyCommit jj
                        |> Maybe.map (\wc -> wc.parents == [ mainId ])
                        |> Maybe.withDefault False

                _ ->
                    False

        okBranchGraph =
            String.contains "│ ○" logText
                && String.contains "├─╯" logText
                && not (String.startsWith "│" (String.trimLeft lastLine))

        -- Megamerge 2-parent and 3-parent log graph tests
        mBase =
            Toy.mkJjCommit { changeSeed = "mg:base", parents = [], description = "base", files = Toy.baseFiles, immutable = True, timestamp = 1 }

        mA =
            Toy.mkJjCommit { changeSeed = "mg:a", parents = [ mBase.changeId ], description = "branch a", files = Dict.insert "a.txt" "a" Toy.baseFiles, immutable = False, timestamp = 2 }

        mB =
            Toy.mkJjCommit { changeSeed = "mg:b", parents = [ mBase.changeId ], description = "branch b", files = Dict.insert "b.txt" "b" Toy.baseFiles, immutable = False, timestamp = 3 }

        mC =
            Toy.mkJjCommit { changeSeed = "mg:c", parents = [ mBase.changeId ], description = "branch c", files = Dict.insert "c.txt" "c" Toy.baseFiles, immutable = False, timestamp = 4 }

        mgRepo =
            InJj
                (Toy.mkJjRepo
                    { commits = [ mBase, mA, mB, mC ]
                    , workingCopyId = mA.changeId
                    , bookmarks = [ ( "main", mBase.changeId ), ( "a", mA.changeId ), ( "b", mB.changeId ), ( "c", mC.changeId ) ]
                    , remoteBookmarks = []
                    , remoteUpstream = Nothing
                    }
                )

        ( mg2Repo, _ ) =
            Shell.executeLine "jj new a b" mgRepo

        ( _, mg2Log ) =
            Shell.executeLine "jj log" mg2Repo

        mg2Text =
            linesToText mg2Log.output

        ( mg3Repo, _ ) =
            Shell.executeLine "jj new a b c" mgRepo

        ( _, mg3Log ) =
            Shell.executeLine "jj log" mg3Repo

        mg3Text =
            linesToText mg3Log.output

        okMg2 =
            String.contains "├─╮" mg2Text && (List.length (Jj.formatLogEntries (unwrapJj mg2Repo)) == 5)

        okMg3 =
            String.contains "├─┬─╮" mg3Text && (List.length (Jj.formatLogEntries (unwrapJj mg3Repo)) == 5)

        -- Bare `jj describe` + `applyDescription` tests
        ( afterHotfixEdit, _ ) =
            Shell.executeLine "sed -i 's/5000/1000/' config.json" afterNewMain

        ( _, descOpenRes ) =
            Shell.executeLine "jj describe" afterHotfixEdit

        maybeBuf =
            descOpenRes.uiActions
                |> List.filterMap
                    (\act ->
                        case act of
                            OpenDescribeBuffer info ->
                                Just info

                            _ ->
                                Nothing
                    )
                |> List.head

        okDescOpen =
            not descOpenRes.isError
                && (case maybeBuf of
                        Just info ->
                            String.contains "JJ:" info.initialText
                                && String.contains "M config.json" info.initialText

                        Nothing ->
                            False
                   )

        okApplyDesc =
            case ( afterHotfixEdit, maybeBuf ) of
                ( InJj jj, Just info ) ->
                    let
                        ( updatedJj, applyRes ) =
                            Jj.applyDescription info.changeId "hotfix: lower timeout\n\nJJ: ignored comment\nJJ: M config.json" jj
                    in
                    not applyRes.isError
                        && (Jj.workingCopyCommit updatedJj
                                |> Maybe.map (\wc -> wc.description == "hotfix: lower timeout")
                                |> Maybe.withDefault False
                           )

                _ ->
                    False

        ( _, descImmRes ) =
            Shell.executeLine "jj describe -r main" afterHotfixEdit

        okDescImmutable =
            descImmRes.isError
                && List.all
                    (\act ->
                        case act of
                            OpenDescribeBuffer _ ->
                                False

                            _ ->
                                True
                    )
                    descImmRes.uiActions

        -- Ch2 Step 4 example command uses exact shortest unique prefix (1 char)
        ch2BackCmd =
            Catalog.chapterById "the-interruption"
                |> Maybe.andThen (\ch -> List.filter (\s -> s.id == "c2-back") ch.steps |> List.head)
                |> Maybe.map (\s -> s.exampleCmd afterHotfixEdit)
                |> Maybe.withDefault ""

        okCh2ShortestPrefix =
            String.startsWith "jj edit " ch2BackCmd
                && String.length (String.dropLeft 8 ch2BackCmd) == 1

        -- Ch3 fixing typo in commit A keeps commit A non-empty and rebases C
        okCh3NonEmpty =
            case Catalog.chapterById "edit-older-commit" of
                Nothing ->
                    False

                Just ch3 ->
                    let
                        s0 =
                            ch3.setup ()

                        cmd1 =
                            List.head ch3.steps
                                |> Maybe.map (\s -> s.exampleCmd s0)
                                |> Maybe.withDefault ""

                        ( s1, _ ) =
                            Shell.executeLine cmd1 s0

                        ( s2, _ ) =
                            Shell.executeLine "sed -i 's/admn_/admin_/' auth.ts" s1
                    in
                    case s2 of
                        InJj jj ->
                            let
                                hasAdmin pfx =
                                    Dict.values jj.commits
                                        |> List.any
                                            (\c ->
                                                String.startsWith pfx c.description
                                                    && (case Dict.get "auth.ts" c.files of
                                                            Just (Clean txt) ->
                                                                String.contains "admin_" txt

                                                            _ ->
                                                                False
                                                       )
                                            )

                                aNotEmpty =
                                    Dict.values jj.commits
                                        |> List.any (\c -> String.startsWith "A:" c.description && not (Jj.isCommitEmpty c jj))
                            in
                            hasAdmin "A:" && hasAdmin "C:" && aNotEmpty

                        _ ->
                            False
    in
    [ assert "Ch2: jj new main sets working copy parent to main" okNewMainParent "wc.parents did not equal [main]"
    , assert "Ch2: jj new main resets working copy files to main" okAuthReset "auth.ts still contained WIP edit"
    , assert ("Ch2: jj new " ++ mainShortPfx ++ " resolves prefix to main") okNewPrefixParent "wc.parents did not match main via prefix"
    , assert "jj log: renders real branching graph with no root dangle" okBranchGraph ("Unexpected log:\n" ++ logText)
    , assert "jj log: 2-parent megamerge renders ├─╮ once per commit" okMg2 ("Unexpected 2-parent log:\n" ++ mg2Text)
    , assert "jj log: 3-parent megamerge renders ├─┬─╮ once per commit" okMg3 ("Unexpected 3-parent log:\n" ++ mg3Text)
    , assert "jj describe: bare call opens .jjdescription buffer with JJ: comments" okDescOpen "Did not emit OpenDescribeBuffer"
    , assert "jj describe: applyDescription strips JJ: lines and updates commit" okApplyDesc "Description did not update cleanly"
    , assert "jj describe: rejects immutable commit without opening buffer" okDescImmutable "Immutable commit was not rejected"
    , assert ("Ch2: example command uses exact shortest prefix (" ++ ch2BackCmd ++ ")") okCh2ShortestPrefix ("Expected 1-char prefix, got: " ++ ch2BackCmd)
    , assert "Ch3: fixing typo in commit A keeps A non-empty and rebases C" okCh3NonEmpty "Commit A became empty or C did not get admin_"
    ]


unwrapJj : RepoState -> Jj.JjRepo
unwrapJj st =
    case st of
        InJj jj ->
            jj

        _ ->
            Toy.mkJjRepo { commits = [], workingCopyId = "", bookmarks = [], remoteBookmarks = [], remoteUpstream = Nothing }


colocatedUnitTests : List TestResult
colocatedUnitTests =
    let
        c0 =
            Toy.mkGitCommit "cu:0" [] "init" Toy.baseFiles 1

        col0 =
            InColocated
                { git =
                    Toy.mkGitRepo
                        { commits = [ c0 ]
                        , branches = [ ( "main", c0.id ) ]
                        , remoteBranches = [ ( "origin/main", c0.id ) ]
                        , remoteCommits = []
                        , head = Attached "main"
                        }
                , jj = Nothing
                , gitSawLogAfterColocate = False
                , jjRemoved = False
                }

        col3 =
            col0
                |> runSteps
                    [ "jj git init --colocate"
                    , "sed -i 's/\"ok\"/\"col\"/' api.ts"
                    , "jj commit -m \"from jj\""
                    , "git log --oneline"
                    ]

        col4 =
            runSteps [ "rm -rf .jj" ] col3

        okSynced =
            case col3 of
                InColocated col ->
                    col.jj /= Nothing
                        && col.gitSawLogAfterColocate
                        && (Dict.values col.git.commits |> List.any (\c -> c.message == "from jj"))

                _ ->
                    False

        okRemoved =
            case col4 of
                InColocated col ->
                    col.jj == Nothing
                        && col.jjRemoved
                        && (Dict.values col.git.commits |> List.any (\c -> c.message == "from jj"))

                _ ->
                    False
    in
    [ assert "Colocated: jj commits sync straight into git log" okSynced "Git did not see jj commit"
    , assert "Colocated: rm -rf .jj preserves intact Git repo" okRemoved "Removing .jj broke Git repo"
    ]



-- ============================================================================
-- AUTOMATED END-TO-END PLAYTHROUGH OF ALL 12 STORY CHAPTERS
-- ============================================================================


verifyChapterPlaythrough : Chapter -> List TestResult
verifyChapterPlaythrough ch =
    let
        initRepo =
            ch.setup ()

        initCtx : StepContext
        initCtx =
            { repo = initRepo, ranCommands = [] }

        firstStepNotDone =
            case ch.steps of
                first :: _ ->
                    not (first.check initCtx)

                [] ->
                    False

        stepOneByOne steps ( curRepo, ran, failures ) =
            case steps of
                [] ->
                    ( curRepo, ran, failures )

                s :: rest ->
                    let
                        cmd =
                            s.exampleCmd curRepo

                        ( nextRepo, res ) =
                            Shell.executeLine cmd curRepo

                        nextRan =
                            cmd :: ran

                        ctx : StepContext
                        ctx =
                            { repo = nextRepo, ranCommands = nextRan }

                        nextFailures =
                            if res.isError then
                                (s.id ++ ": command errored -> " ++ cmd) :: failures

                            else if not (s.check ctx) then
                                (s.id ++ ": check failed after -> " ++ cmd) :: failures

                            else
                                failures
                    in
                    stepOneByOne rest ( nextRepo, nextRan, nextFailures )

        ( _, _, failedSteps ) =
            stepOneByOne ch.steps ( initRepo, [], [] )

        label =
            "Chapter " ++ String.fromInt ch.number ++ " (" ++ ch.title ++ ")"
    in
    [ assert (label ++ " starts unsolved") firstStepNotDone "Step 1 was already satisfied initially"
    , assert (label ++ " all " ++ String.fromInt (List.length ch.steps) ++ " steps pass")
        (List.isEmpty failedSteps)
        (String.join " | " (List.reverse failedSteps))
    ]
