port module TestRunner exposing (main)

import Dict
import Engine.Colocated as Colocated
import Engine.Git as Git exposing (GitHead(..))
import Engine.Jj as Jj
import Engine.Merge as Merge
import Engine.Shell as Shell exposing (RepoState(..))
import Engine.Types exposing (AnsiColor(..), DescribeMode(..), FileState(..), RepoMode(..), UiAction(..), fileTreeHasConflicts, hasConflicts)
import Json.Encode as Encode
import Lessons.Catalog as Catalog
import Lessons.ToyRepo as Toy
import Lessons.Types exposing (Chapter, StepContext, advanceCompletedSteps)
import Platform
import Set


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
        ++ overnightFeatureTests
        ++ colocatedUnitTests
        ++ sequentialProgressTests
        ++ rebaseAndGraphTests
        ++ resolveAndCh7Tests
        ++ undoAndPushTests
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
                { base = "a", left = "b", right = "c", leftLabel = "master", rightLabel = "feat" }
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
            Toy.mkJjCommit { changeSeed = "rs:1", parents = [ c0.changeId ], description = "feature api", files = Dict.insert "src/main.rs" (Toy.mainBase ++ "\n// api") Toy.baseFiles, immutable = False, timestamp = 2 }

        c2 =
            Toy.mkJjCommit { changeSeed = "rs:2", parents = [ c1.changeId ], description = "", files = Dict.insert "src/main.rs" (Toy.mainBase ++ "\n// api") Toy.baseFiles, immutable = False, timestamp = 3 }

        jj =
            Toy.mkJjRepo
                { commits = [ c0, c1, c2 ]
                , workingCopyId = c2.changeId
                , bookmarks = [ ( "master", c0.changeId ) ]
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
    , assert "Revset: master..@ returns mutable stack"
        (Jj.evalRevset "master..@" jj == Ok [ c2.changeId, c1.changeId ])
        "Expected [c2, c1]"
    , assert "Revset: description(feature) matches c1"
        (Jj.evalRevset "description(feature)" jj == Ok [ c1.changeId ])
        "Expected [c1]"
    , assert "Revset: file(src/main.rs) matches c1 and root"
        (Jj.evalRevset "file(src/main.rs)" jj == Ok [ c1.changeId, c0.changeId ])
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
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = []
                    , remoteUpstream = Nothing
                    }
                )

        ( s1, sedRes ) =
            Shell.executeLine "sed -i 's/20/30/' src/config.rs" s0

        ( _, stRes ) =
            Shell.executeLine "jj st" s1

        sedUpdated =
            case Shell.currentFileTree s1 |> Dict.get "src/config.rs" of
                Just (Clean txt) ->
                    String.contains "30" txt && not (String.contains "width: 20" txt)

                _ ->
                    False

        hasCyanM =
            stRes.output
                |> List.concat
                |> List.any (\sp -> sp.color == Cyan && sp.text == "M src/config.rs")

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
                , branches = [ ( "master", c0.id ) ]
                , remoteBranches = []
                , remoteCommits = []
                , head = Attached "master"
                }

        ( s1, _ ) =
            Shell.executeLine "sed -i 's/20/40/' src/config.rs" (InGit g0)

        s2 =
            runSteps [ "git add src/config.rs", "git commit -m \"width 40\"" ] s1

        okCommit =
            case s2 of
                InGit g ->
                    Dict.size g.commits == 2 && not (Git.isDirty g) && not (Git.isStaged g)

                _ ->
                    False

        ( sDirty, _ ) =
            Shell.editFileInState "src/snake.rs" "// wip" s2

        sStashed =
            runSteps [ "git stash", "git switch -c hotfix", "git switch master", "git stash pop" ] sDirty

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
            Toy.mkJjCommit { changeSeed = "ju:1", parents = [ c0.changeId ], description = "step 1", files = Dict.insert "src/config.rs" (Toy.replaceLine "width: 20" "width: 30" Toy.configBase) Toy.baseFiles, immutable = False, timestamp = 2 }

        c2 =
            Toy.mkJjCommit { changeSeed = "ju:2", parents = [ c1.changeId ], description = "step 2", files = Dict.insert "src/config.rs" (Toy.replaceLine "width: 20" "width: 30" Toy.configBase) Toy.baseFiles |> Dict.insert "src/main.rs" (Toy.replaceLine "\"SNAKE\"" "\"SNAKE v2\"" Toy.mainBase), immutable = False, timestamp = 3 }

        jj0 =
            Toy.mkJjRepo
                { commits = [ c0, c1, c2 ]
                , workingCopyId = c2.changeId
                , bookmarks = [ ( "master", c0.changeId ) ]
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
                |> Shell.editFileInState "src/render.rs" (Toy.renderBase ++ "\n// auto-rebased")

        okAutoRebase =
            case afterEditC1 of
                InJj jj ->
                    case Dict.get c2.changeId jj.commits of
                        Just newC2 ->
                            newC2.commitId /= c2.commitId
                                && (case Dict.get "src/render.rs" newC2.files of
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
            Shell.executeLine "jj new master" ch2Init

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
                            Dict.get "master" jj.bookmarks |> Maybe.withDefault ""

                        pfxLen =
                            Dict.get mainId (Jj.shortestPrefixes jj) |> Maybe.withDefault 1

                        wcOk =
                            case Jj.workingCopyCommit jj of
                                Just wc ->
                                    ( wc.parents == [ mainId ]
                                    , case Dict.get "src/snake.rs" wc.files of
                                        Just (Clean txt) ->
                                            not (String.contains "score < 200" txt)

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
                            Dict.get "master" initJj.bookmarks |> Maybe.withDefault ""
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
                    , bookmarks = [ ( "master", mBase.changeId ), ( "a", mA.changeId ), ( "b", mB.changeId ), ( "c", mC.changeId ) ]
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
            Shell.executeLine "sed -i 's/120/80/' src/config.rs" afterNewMain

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
                                && String.contains "M src/config.rs" info.initialText

                        Nothing ->
                            False
                   )

        okApplyDesc =
            case ( afterHotfixEdit, maybeBuf ) of
                ( InJj jj, Just info ) ->
                    let
                        ( updatedJj, applyRes ) =
                            Jj.applyDescription info.changeId "hotfix: lower timeout\n\nJJ: ignored comment\nJJ: M src/config.rs" jj
                    in
                    not applyRes.isError
                        && (Jj.workingCopyCommit updatedJj
                                |> Maybe.map (\wc -> wc.description == "hotfix: lower timeout")
                                |> Maybe.withDefault False
                           )

                _ ->
                    False

        ( _, descImmRes ) =
            Shell.executeLine "jj describe -r master" afterHotfixEdit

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
                            Shell.executeLine "sed -i 's/trubo/turbo/' src/snake.rs" s1
                    in
                    case s2 of
                        InJj jj ->
                            let
                                hasTurbo pfx =
                                    Dict.values jj.commits
                                        |> List.any
                                            (\c ->
                                                String.startsWith pfx c.description
                                                    && (case Dict.get "src/snake.rs" c.files of
                                                            Just (Clean txt) ->
                                                                String.contains "turbo" txt

                                                            _ ->
                                                                False
                                                       )
                                            )

                                aNotEmpty =
                                    Dict.values jj.commits
                                        |> List.any (\c -> String.startsWith "A:" c.description && not (Jj.isCommitEmpty c jj))
                            in
                            hasTurbo "A:" && hasTurbo "C:" && aNotEmpty

                        _ ->
                            False
    in
    [ assert "Ch2: jj new master sets working copy parent to master" okNewMainParent "wc.parents did not equal [master]"
    , assert "Ch2: jj new master resets working copy files to master" okAuthReset "src/snake.rs still contained WIP edit"
    , assert ("Ch2: jj new " ++ mainShortPfx ++ " resolves prefix to master") okNewPrefixParent "wc.parents did not match master via prefix"
    , assert "jj log: renders real branching graph with no root dangle" okBranchGraph ("Unexpected log:\n" ++ logText)
    , assert "jj log: 2-parent megamerge renders ├─╮ once per commit" okMg2 ("Unexpected 2-parent log:\n" ++ mg2Text)
    , assert "jj log: 3-parent megamerge renders ├─┬─╮ once per commit" okMg3 ("Unexpected 3-parent log:\n" ++ mg3Text)
    , assert "jj describe: bare call opens .jjdescription buffer with JJ: comments" okDescOpen "Did not emit OpenDescribeBuffer"
    , assert "jj describe: applyDescription strips JJ: lines and updates commit" okApplyDesc "Description did not update cleanly"
    , assert "jj describe: rejects immutable commit without opening buffer" okDescImmutable "Immutable commit was not rejected"
    , assert ("Ch2: example command uses exact shortest prefix (" ++ ch2BackCmd ++ ")") okCh2ShortestPrefix ("Expected 1-char prefix, got: " ++ ch2BackCmd)
    , assert "Ch3: fixing typo in commit A keeps A non-empty and rebases C" okCh3NonEmpty "Commit A became empty or C did not get turbo"
    ]


unwrapJj : RepoState -> Jj.JjRepo
unwrapJj st =
    case st of
        InJj jj ->
            jj

        _ ->
            Toy.mkJjRepo { commits = [], workingCopyId = "", bookmarks = [], remoteBookmarks = [], remoteUpstream = Nothing }


overnightFeatureTests : List TestResult
overnightFeatureTests =
    let
        -- Split tests using Chapter 4 setup (mixed commit with src/config.rs + src/render.rs)
        ch4Repo =
            Catalog.chapterById "split-commit"
                |> Maybe.map (\ch -> ch.setup ())
                |> Maybe.withDefault (InJj (unwrapJj (InGit (Toy.mkGitRepo { commits = [], branches = [], remoteBranches = [], remoteCommits = [], head = Detached "" }))))

        ( _, bareSplitRes ) =
            Shell.executeLine "jj split" ch4Repo

        okBareSplitTui =
            not bareSplitRes.isError
                && List.any
                    (\act ->
                        case act of
                            OpenSplitTui info ->
                                List.length info.files == 2 && info.message == Nothing

                            _ ->
                                False
                    )
                    bareSplitRes.uiActions

        ch4Jj =
            unwrapJj ch4Repo

        ( afterSplitNoMsg, splitNoMsgRes ) =
            Jj.applySplit ch4Jj.workingCopyId [ "src/config.rs" ] Nothing ch4Jj

        okSplitNoMsgOpensEditor =
            not splitNoMsgRes.isError
                && Dict.size afterSplitNoMsg.commits == 3
                && List.any
                    (\act ->
                        case act of
                            OpenDescribeBuffer info ->
                                info.mode == ModeDescribe && info.changeId == ch4Jj.workingCopyId

                            _ ->
                                False
                    )
                    splitNoMsgRes.uiActions

        ( afterSplitWithMsg, splitWithMsgRes ) =
            Jj.applySplit ch4Jj.workingCopyId [ "src/config.rs" ] (Just "bump port") ch4Jj

        okSplitWithMsgNoEditor =
            not splitWithMsgRes.isError
                && Dict.size afterSplitWithMsg.commits == 3
                && List.isEmpty splitWithMsgRes.uiActions

        ( _, badSplitEmpty ) =
            Jj.applySplit ch4Jj.workingCopyId [] Nothing ch4Jj

        ( _, badSplitAll ) =
            Jj.applySplit ch4Jj.workingCopyId [ "src/config.rs", "src/render.rs" ] Nothing ch4Jj

        okSplitValidation =
            badSplitEmpty.isError && badSplitAll.isError

        -- jj split -r <rev> on an older commit
        olderSplitSetup =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "sp:base", parents = [], description = "base", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                mixedFiles =
                    Toy.baseFiles
                        |> Dict.insert "src/config.rs" (Toy.replaceLine "width: 20" "width: 30" Toy.configBase)
                        |> Dict.insert "src/render.rs" (Toy.replaceLine "{}pts" "{} pts" Toy.renderBase)

                c1 =
                    Toy.mkJjCommit { changeSeed = "sp:mid", parents = [ c0.changeId ], description = "mixed", files = mixedFiles, immutable = False, timestamp = 2 }

                wc =
                    Toy.mkJjCommit { changeSeed = "sp:wc", parents = [ c1.changeId ], description = "top", files = mixedFiles, immutable = False, timestamp = 3 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, c1, wc ]
                    , workingCopyId = wc.changeId
                    , bookmarks = [ ( "master", c0.changeId ), ( "mid", c1.changeId ) ]
                    , remoteBookmarks = []
                    , remoteUpstream = Nothing
                    }
                )

        ( afterOlderSplit, olderSplitRes ) =
            Shell.executeLine "jj split -r mid src/config.rs -m \"first part\"" olderSplitSetup

        okSplitOlderRev =
            not olderSplitRes.isError
                && Dict.size (unwrapJj afterOlderSplit).commits == 4

        -- Bare jj commit + applyCommitWithDescription (pure jj fixture)
        ch1Repo =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "ci:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                wc =
                    Toy.mkJjCommit { changeSeed = "ci:wc", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, wc ]
                    , workingCopyId = wc.changeId
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )

        ( ch1Edited, _ ) =
            Shell.executeLine "sed -i 's/20/30/' src/config.rs" ch1Repo

        ( _, bareCommitRes ) =
            Shell.executeLine "jj commit" ch1Edited

        okBareCommitOpensEditor =
            not bareCommitRes.isError
                && List.any
                    (\act ->
                        case act of
                            OpenDescribeBuffer info ->
                                info.mode == ModeCommit

                            _ ->
                                False
                    )
                    bareCommitRes.uiActions

        ( afterApplyCommit, applyCommitRes ) =
            Jj.applyCommitWithDescription "widen board\n\nJJ: ignored line\nJJ: M src/config.rs" (unwrapJj ch1Edited)

        okApplyCommit =
            not applyCommitRes.isError
                && (Jj.workingCopyCommit afterApplyCommit
                        |> Maybe.map
                            (\wc ->
                                Jj.isCommitEmpty wc afterApplyCommit
                                    && (List.head wc.parents
                                            |> Maybe.andThen (\p -> Dict.get p afterApplyCommit.commits)
                                            |> Maybe.map (\pc -> pc.description == "widen board")
                                            |> Maybe.withDefault False
                                       )
                            )
                        |> Maybe.withDefault False
                   )

        -- jj show & jj diff --stat
        ( _, showRes ) =
            Shell.executeLine "jj show" ch1Edited

        showText =
            linesToText showRes.output

        okShow =
            not showRes.isError
                && String.contains "Change ID:" showText
                && String.contains "30" showText

        ( _, statRes ) =
            Shell.executeLine "jj diff --stat" ch1Edited

        statText =
            linesToText statRes.output

        okDiffStat =
            not statRes.isError
                && String.contains "M src/config.rs" statText
                && String.contains "1 file(s) changed" statText
                && not (String.contains "@@" statText)

        -- jj log -n 2 & jj log -p & jj op log -n 2
        ch3Repo =
            Catalog.chapterById "edit-older-commit"
                |> Maybe.map (\ch -> ch.setup ())
                |> Maybe.withDefault ch4Repo

        ( _, logLimitRes ) =
            Shell.executeLine "jj log -n 2" ch3Repo

        okLogLimit =
            not logLimitRes.isError && List.length logLimitRes.output == 4

        ( _, logPatchRes ) =
            Shell.executeLine "jj log -p -n 1" ch1Edited

        logPatchText =
            linesToText logPatchRes.output

        okLogPatch =
            not logPatchRes.isError
                && String.contains "src/config.rs" logPatchText
                && String.contains "+        width: 30" logPatchText

        ch3WithOps =
            runSteps [ "jj prev --edit", "jj next --edit" ] ch3Repo

        ( _, opLimitRes ) =
            Shell.executeLine "jj op log -n 2" ch3WithOps

        okOpLimit =
            not opLimitRes.isError && List.length opLimitRes.output == 2

        -- jj prev / next / --edit / immutable guard / multi-child error
        ( afterPrevEdit, prevEditRes ) =
            Shell.executeLine "jj prev --edit" ch3Repo

        okPrevEdit =
            not prevEditRes.isError
                && (Jj.workingCopyCommit (unwrapJj afterPrevEdit)
                        |> Maybe.map (\wc -> String.startsWith "B:" wc.description)
                        |> Maybe.withDefault False
                   )

        ( afterNextEdit, nextEditRes ) =
            Shell.executeLine "jj next --edit" afterPrevEdit

        okNextEdit =
            not nextEditRes.isError
                && (Jj.workingCopyCommit (unwrapJj afterNextEdit)
                        |> Maybe.map (\wc -> String.startsWith "C:" wc.description)
                        |> Maybe.withDefault False
                   )

        ( _, prevImmRes ) =
            Shell.executeLine "jj prev --edit 3" ch3Repo

        okPrevImmutable =
            prevImmRes.isError

        ( afterPrevNew, prevNewRes ) =
            Shell.executeLine "jj prev" ch3Repo

        okPrevNew =
            not prevNewRes.isError
                && (let
                        jj =
                            unwrapJj afterPrevNew
                    in
                    Jj.workingCopyCommit jj
                        |> Maybe.map
                            (\wc ->
                                Jj.isCommitEmpty wc jj
                                    && (List.head wc.parents
                                            |> Maybe.andThen (\p -> Dict.get p jj.commits)
                                            |> Maybe.map (\pc -> String.startsWith "B:" pc.description)
                                            |> Maybe.withDefault False
                                       )
                            )
                        |> Maybe.withDefault False
                   )

        -- Multi-child jj next error
        branchBase =
            Toy.mkJjCommit { changeSeed = "nx:base", parents = [], description = "base", files = Toy.baseFiles, immutable = False, timestamp = 1 }

        branchC1 =
            Toy.mkJjCommit { changeSeed = "nx:c1", parents = [ branchBase.changeId ], description = "c1", files = Toy.baseFiles, immutable = False, timestamp = 2 }

        branchC2 =
            Toy.mkJjCommit { changeSeed = "nx:c2", parents = [ branchBase.changeId ], description = "c2", files = Toy.baseFiles, immutable = False, timestamp = 3 }

        ambigRepo =
            InJj
                (Toy.mkJjRepo
                    { commits = [ branchBase, branchC1, branchC2 ]
                    , workingCopyId = branchBase.changeId
                    , bookmarks = []
                    , remoteBookmarks = []
                    , remoteUpstream = Nothing
                    }
                )

        ( _, ambigNextRes ) =
            Shell.executeLine "jj next" ambigRepo

        okAmbigNext =
            ambigNextRes.isError

        -- jj restore & jj restore --from
        ( afterRestore, restoreRes ) =
            Shell.executeLine "jj restore src/config.rs" ch1Edited

        okRestore =
            not restoreRes.isError
                && (Jj.workingCopyCommit (unwrapJj afterRestore)
                        |> Maybe.andThen (\wc -> Dict.get "src/config.rs" wc.files)
                        |> Maybe.map
                            (\st ->
                                case st of
                                    Clean txt ->
                                        String.contains "width: 20" txt

                                    _ ->
                                        False
                            )
                        |> Maybe.withDefault False
                   )

        ( afterRestoreFrom, restoreFromRes ) =
            Shell.executeLine "jj restore --from master src/snake.rs" ch3Repo

        okRestoreFrom =
            not restoreFromRes.isError
                && (Jj.workingCopyCommit (unwrapJj afterRestoreFrom)
                        |> Maybe.andThen (\wc -> Dict.get "src/snake.rs" wc.files)
                        |> Maybe.map
                            (\st ->
                                case st of
                                    Clean txt ->
                                        not (String.contains "mode_label" txt)

                                    _ ->
                                        False
                            )
                        |> Maybe.withDefault False
                   )

        -- jj duplicate
        ( afterDup, dupRes ) =
            Shell.executeLine "jj duplicate" ch1Edited

        okDup =
            not dupRes.isError
                && (let
                        jjOrig =
                            unwrapJj ch1Edited

                        jjDup =
                            unwrapJj afterDup
                    in
                    Dict.size jjDup.commits == Dict.size jjOrig.commits + 1
                   )

        -- Shell.autocomplete tests
        ( completedShow, _ ) =
            Shell.autocomplete ch1Edited "jj sh"

        ( _, opHints ) =
            Shell.autocomplete ch3WithOps "jj op restore "

        ( _, newHints ) =
            Shell.autocomplete ch3Repo "jj new "

        okAutocomplete =
            completedShow == "jj show "
                && not (List.isEmpty opHints)
                && List.member "master" newHints
    in
    [ assert "jj split: bare command emits OpenSplitTui" okBareSplitTui "Did not emit OpenSplitTui"
    , assert "jj split: applySplit without -m emits OpenDescribeBuffer" okSplitNoMsgOpensEditor "Expected ModeDescribe buffer after split"
    , assert "jj split: applySplit with -m skips editor" okSplitWithMsgNoEditor "Unexpected uiActions when -m provided"
    , assert "jj split: rejects empty or all-files selection" okSplitValidation "Invalid split selection was accepted"
    , assert "jj split -r: splits an older commit cleanly" okSplitOlderRev "Older commit split failed"
    , assert "jj commit: bare call emits OpenDescribeBuffer (ModeCommit)" okBareCommitOpensEditor "Expected ModeCommit buffer"
    , assert "jj commit: applyCommitWithDescription strips JJ: and creates empty @" okApplyCommit "Commit editor flow failed"
    , assert "jj show: outputs Change ID and diff content" okShow ("Unexpected show output:\n" ++ showText)
    , assert "jj diff --stat: outputs file summary without hunks" okDiffStat ("Unexpected stat output:\n" ++ statText)
    , assert "jj log -n 2: limits output to 2 commits" okLogLimit "Expected 4 lines (2 commits)"
    , assert "jj log -p: includes patch diff lines" okLogPatch ("Unexpected log -p output:\n" ++ logPatchText)
    , assert "jj op log -n 2: limits op entries to 2" okOpLimit "Expected 2 op log lines"
    , assert "jj prev --edit: moves @ to parent commit B" okPrevEdit "Failed to move @ to B"
    , assert "jj next --edit: moves @ back to child commit C" okNextEdit "Failed to move @ to C"
    , assert "jj prev --edit: refuses immutable root commit" okPrevImmutable "Should reject immutable commit"
    , assert "jj prev: creates new empty @ on parent commit" okPrevNew "Failed to create empty @ on parent"
    , assert "jj next: errors when multiple children exist" okAmbigNext "Expected ambiguous child error"
    , assert "jj restore: reverts src/config.rs to parent content" okRestore "src/config.rs was not restored"
    , assert "jj restore --from: restores src/snake.rs from master" okRestoreFrom "src/snake.rs still contained mode_label"
    , assert "jj duplicate: creates a new commit copy" okDup "Commit count did not increase"
    , assert "autocomplete: completes jj show, op IDs, and bookmarks" okAutocomplete ("show=" ++ completedShow)
    ]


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
                        , branches = [ ( "master", c0.id ) ]
                        , remoteBranches = [ ( "origin/master", c0.id ) ]
                        , remoteCommits = []
                        , head = Attached "master"
                        }
                , jj = Nothing
                , gitSawLogAfterColocate = False
                , jjRemoved = False
                }

        col3 =
            col0
                |> runSteps
                    [ "jj git init --colocate"
                    , "sed -i 's/\"SNAKE\"/\"COL\"/' src/main.rs"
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


rebaseAndGraphTests : List TestResult
rebaseAndGraphTests =
    let
        ch5Tests =
            case Catalog.chapterById "pluck-commit" of
                Nothing ->
                    [ assert "Ch5 loaded" False "Chapter 'pluck-commit' not found" ]

                Just ch5 ->
                    let
                        initRepo =
                            ch5.setup ()

                        findByDesc needle jj =
                            Dict.values jj.commits
                                |> List.filter (\c -> String.contains needle c.description)
                                |> List.head

                        prefixOf needle state =
                            case state of
                                InJj jj ->
                                    let
                                        prefixes =
                                            Jj.shortestPrefixes jj
                                    in
                                    findByDesc needle jj
                                        |> Maybe.map (\c -> String.left (Dict.get c.changeId prefixes |> Maybe.withDefault 1) c.changeId)
                                        |> Maybe.withDefault ""

                                _ ->
                                    ""

                        vPfx =
                            prefixOf "format_score" initRepo

                        mainPfx =
                            prefixOf "docs: list restart key" initRepo

                        ( afterOntoMain, resOntoMain ) =
                            Shell.executeLine ("jj rebase -r " ++ vPfx ++ " -o master") initRepo

                        ( _, resOntoPrefix ) =
                            Shell.executeLine ("jj rebase -r " ++ vPfx ++ " -o " ++ mainPfx) initRepo

                        okOntoMain =
                            not resOntoMain.isError

                        okOntoPrefix =
                            not resOntoPrefix.isError

                        ( okPluckClean, okCh5Order, ch5Detail ) =
                            case afterOntoMain of
                                InJj jj ->
                                    let
                                        mainId =
                                            Dict.get "master" jj.bookmarks |> Maybe.withDefault ""

                                        widenCommit =
                                            findByDesc "Widen board" jj

                                        plucked =
                                            findByDesc "format_score" jj

                                        tip =
                                            findByDesc "exclamation" jj

                                        pluckedOk =
                                            case plucked of
                                                Just p ->
                                                    List.member mainId p.parents
                                                        && (case Dict.get "src/config.rs" p.files of
                                                                Just (Clean txt) ->
                                                                    String.contains "width: 20" txt

                                                                _ ->
                                                                    False
                                                           )
                                                        && Jj.filesChangedInCommit p jj == [ "src/render.rs" ]

                                                Nothing ->
                                                    False

                                        tipOk =
                                            case ( tip, widenCommit ) of
                                                ( Just t, Just w ) ->
                                                    t.parents == [ w.changeId ]
                                                        && Jj.filesChangedInCommit t jj == [ "src/main.rs" ]

                                                _ ->
                                                    False

                                        order =
                                            Jj.topoSortNewestFirst jj |> List.map .description

                                        expectedOrder =
                                            [ "Add exclamation to banner"
                                            , "Widen board to 30"
                                            , "Add space in format_score"
                                            , "docs: list restart key"
                                            , "Initial snake game"
                                            ]
                                    in
                                    ( pluckedOk && tipOk
                                    , order == expectedOrder
                                    , "order=" ++ String.join " | " order
                                    )

                                _ ->
                                    ( False, False, "Expected InJj" )
                    in
                    [ assert "Ch5: jj rebase -r ... -o master succeeds" okOntoMain "Expected -o master to work"
                    , assert ("Ch5: jj rebase -r ... -o " ++ mainPfx ++ " succeeds") okOntoPrefix ("Expected -o " ++ mainPfx ++ " to work")
                    , assert "Ch5: plucked commit and stitched child keep exact diffs" okPluckClean "Plucked commit or child carried wrong diff"
                    , assert "Ch5: jj log keeps branches contiguous (DFS)" okCh5Order ch5Detail
                    ]

        ch7Test =
            case Catalog.chapterById "first-class-conflicts" of
                Nothing ->
                    assert "Ch7 loaded" False "Chapter 'first-class-conflicts' not found"

                Just ch7 ->
                    let
                        initRepo =
                            ch7.setup ()

                        feat1Pfx =
                            case initRepo of
                                InJj jj ->
                                    let
                                        prefixes =
                                            Jj.shortestPrefixes jj
                                    in
                                    Dict.values jj.commits
                                        |> List.filter (\c -> String.startsWith "feat 1:" c.description)
                                        |> List.head
                                        |> Maybe.map (\c -> String.left (Dict.get c.changeId prefixes |> Maybe.withDefault 1) c.changeId)
                                        |> Maybe.withDefault ""

                                _ ->
                                    ""

                        ( afterRebase, _ ) =
                            Shell.executeLine ("jj rebase -s " ++ feat1Pfx ++ " -d master") initRepo

                        ( afterNewMain, _ ) =
                            Shell.executeLine "jj new master" afterRebase

                        ( okOrder, detail ) =
                            case afterNewMain of
                                InJj jj ->
                                    let
                                        order =
                                            Jj.topoSortNewestFirst jj
                                                |> List.map
                                                    (\c ->
                                                        if c.changeId == jj.workingCopyId then
                                                            "@"

                                                        else
                                                            c.description
                                                    )

                                        expected =
                                            [ "@"
                                            , "feat 2: v2 banner"
                                            , "feat 1: set width 36"
                                            , "master: set width 24"
                                            , "Initial snake game"
                                            ]
                                    in
                                    ( order == expected, "order=" ++ String.join " | " order )

                                _ ->
                                    ( False, "Expected InJj" )
                    in
                    assert "Ch7: after jj new master, jj log keeps @ and feat stack contiguous" okOrder detail
    in
    ch5Tests ++ [ ch7Test ]


resolveAndCh7Tests : List TestResult
resolveAndCh7Tests =
    case Catalog.chapterById "first-class-conflicts" of
        Nothing ->
            [ assert "Resolve/Ch7 loaded" False "Chapter 'first-class-conflicts' not found" ]

        Just ch7 ->
            let
                initRepo =
                    ch7.setup ()

                findByDesc needle jj =
                    Dict.values jj.commits
                        |> List.filter (\c -> String.contains needle c.description)
                        |> List.head

                prefixOf needle state =
                    case state of
                        InJj jj ->
                            let
                                prefixes =
                                    Jj.shortestPrefixes jj
                            in
                            findByDesc needle jj
                                |> Maybe.map (\c -> String.left (Dict.get c.changeId prefixes |> Maybe.withDefault 1) c.changeId)
                                |> Maybe.withDefault ""

                        _ ->
                            ""

                f1Pfx =
                    prefixOf "feat 1:" initRepo

                -- Before rebase, repo is clean so jj resolve -l errors
                ( _, cleanListRes ) =
                    Shell.executeLine "jj resolve -l" initRepo

                okCleanListErrors =
                    cleanListRes.isError

                -- Step 1: rebase conflicted stack onto master
                ( afterRebaseMain, _ ) =
                    Shell.executeLine ("jj rebase -s " ++ f1Pfx ++ " -o master") initRepo

                -- jj resolve -l lists src/config.rs on feat 1
                ( _, listRes ) =
                    Shell.executeLine ("jj resolve -l -r " ++ f1Pfx) afterRebaseMain

                listText =
                    linesToText listRes.output

                okList =
                    not listRes.isError && String.contains "src/config.rs" listText

                -- Bare jj resolve emits OpenResolveBuffer
                ( _, openRes ) =
                    Shell.executeLine ("jj resolve -r " ++ f1Pfx) afterRebaseMain

                okOpenBuffer =
                    case openRes.uiActions of
                        [ OpenResolveBuffer info ] ->
                            info.path == "src/config.rs"
                                && String.contains "24" info.leftText
                                && String.contains "36" info.rightText

                        _ ->
                            False

                -- applyResolve rejects remaining conflict markers
                ( _, rejectMarkersRes ) =
                    case afterRebaseMain of
                        InJj jj ->
                            case findByDesc "feat 1:" jj of
                                Just f1 ->
                                    Jj.applyResolve f1.changeId "src/config.rs" "<<<<<<< conflict\nfoo\n>>>>>>>" jj

                                Nothing ->
                                    ( jj, { output = [], isError = False, uiActions = [] } )

                        _ ->
                            ( initRepo |> (\_ -> Toy.mkJjRepo { commits = [], workingCopyId = "", bookmarks = [], remoteBookmarks = [], remoteUpstream = Nothing }), { output = [], isError = False, uiActions = [] } )

                okRejectMarkers =
                    rejectMarkersRes.isError

                -- applyResolve with clean text clears feat 1 AND auto-rebases feat 2 cleanly
                okApplyResolvesDesc =
                    case afterRebaseMain of
                        InJj jj ->
                            case findByDesc "feat 1:" jj of
                                Just f1 ->
                                    let
                                        ( nextJj, r ) =
                                            Jj.applyResolve f1.changeId "src/config.rs" (Toy.replaceLine "width: 20" "width: 32" Toy.configBase) jj
                                    in
                                    not r.isError
                                        && (Dict.values nextJj.commits |> List.all (\c -> not (fileTreeHasConflicts c.files)))

                                Nothing ->
                                    False

                        _ ->
                            False

                -- jj resolve --tool :ours / :theirs resolve directly
                ( afterOurs, oursRes ) =
                    Shell.executeLine ("jj resolve -r " ++ f1Pfx ++ " --tool :ours") afterRebaseMain

                okOurs =
                    not oursRes.isError
                        && (case afterOurs of
                                InJj jj ->
                                    findByDesc "feat 1:" jj
                                        |> Maybe.andThen (\c -> Dict.get "src/config.rs" c.files)
                                        |> Maybe.map
                                            (\st ->
                                                case st of
                                                    Clean txt ->
                                                        String.contains "width: 24" txt

                                                    _ ->
                                                        False
                                            )
                                        |> Maybe.withDefault False

                                _ ->
                                    False
                           )

                -- Chapter 7 algebraic auto-resolution flow
                ( afterFetch, _ ) =
                    Shell.executeLine "jj git fetch" afterRebaseMain

                ( afterRebaseOrigin, rebaseOriginRes ) =
                    Shell.executeLine ("jj rebase -s " ++ f1Pfx ++ " -o master@origin") afterFetch

                rebaseOriginText =
                    linesToText rebaseOriginRes.output

                ( okAlgebraic, algebraicDetail ) =
                    case afterRebaseOrigin of
                        InJj jj ->
                            case ( findByDesc "feat 1:" jj, findByDesc "feat 2:" jj ) of
                                ( Just f1, Just f2 ) ->
                                    let
                                        f1Clean =
                                            not (fileTreeHasConflicts f1.files)

                                        f1Width36 =
                                            case Dict.get "src/config.rs" f1.files of
                                                Just (Clean txt) ->
                                                    String.contains "width: 36" txt

                                                _ ->
                                                    False

                                        f2ConfigClean =
                                            case Dict.get "src/config.rs" f2.files of
                                                Just (Clean txt) ->
                                                    String.contains "width: 36" txt

                                                _ ->
                                                    False

                                        f2MainConflict =
                                            Dict.get "src/main.rs" f2.files
                                                |> Maybe.map hasConflicts
                                                |> Maybe.withDefault False

                                        ok =
                                            f1Clean && f1Width36 && f2ConfigClean && f2MainConflict && String.contains "resolved automatically" rebaseOriginText
                                    in
                                    ( ok
                                    , "f1Clean="
                                        ++ (if f1Clean then "T" else "F")
                                        ++ " f1Width36="
                                        ++ (if f1Width36 then "T" else "F")
                                        ++ " f2ConfigClean="
                                        ++ (if f2ConfigClean then "T" else "F")
                                        ++ " f2MainConflict="
                                        ++ (if f2MainConflict then "T" else "F")
                                        ++ " output="
                                        ++ rebaseOriginText
                                    )

                                _ ->
                                    ( False, "Missing feat 1 or feat 2" )

                        _ ->
                            ( False, "Expected InJj" )

                f2PfxAfterFetch =
                    prefixOf "feat 2:" afterRebaseOrigin

                ( afterResolveF2, resolveF2Res ) =
                    Shell.executeLine ("jj resolve -r " ++ f2PfxAfterFetch ++ " --tool :theirs") afterRebaseOrigin

                okResolveF2 =
                    not resolveF2Res.isError
                        && (case afterResolveF2 of
                                InJj jj ->
                                    Dict.values jj.commits |> List.all (\c -> not (fileTreeHasConflicts c.files))

                                _ ->
                                    False
                           )
            in
            [ assert "jj resolve -l: errors when revision has no conflicts" okCleanListErrors "Expected error on clean revision"
            , assert "jj resolve -l: lists conflicted src/config.rs" okList ("Unexpected output: " ++ listText)
            , assert "jj resolve: bare command emits OpenResolveBuffer with both sides" okOpenBuffer "Did not emit expected OpenResolveBuffer"
            , assert "jj resolve: applyResolve rejects remaining conflict markers" okRejectMarkers "Expected marker check error"
            , assert "jj resolve: applyResolve clears commit and auto-rebases descendants" okApplyResolvesDesc "Conflicts remained after applyResolve"
            , assert "jj resolve --tool :ours picks left side" okOurs "Expected width: 24 after :ours"
            , assert "Ch7: rebase onto master@origin auto-resolves feat 1 and keeps only feat 2 main.rs conflict" okAlgebraic algebraicDetail
            , assert "Ch7: jj resolve -r <f2> --tool :theirs clears all conflicts" okResolveF2 "Conflicts remained after resolving feat 2"
            ]


undoAndPushTests : List TestResult
undoAndPushTests =
    let
        ch9Test =
            case Catalog.chapterById "time-travel" of
                Nothing ->
                    assert "Ch9 loaded" False "Chapter 'time-travel' not found"

                Just ch9 ->
                    let
                        ( afterAbandon, _ ) =
                            Shell.executeLine "jj abandon feat" (ch9.setup ())

                        ( afterUndo, _ ) =
                            Shell.executeLine "jj undo" afterAbandon

                        ( okUndoLog, detail ) =
                            case afterUndo of
                                InJj jj ->
                                    let
                                        descs =
                                            List.map .description jj.opLog

                                        hasUndoHead =
                                            List.head descs
                                                |> Maybe.map (String.startsWith "undo:")
                                                |> Maybe.withDefault False

                                        keptAbandon =
                                            List.any (String.startsWith "abandon ") descs
                                    in
                                    ( hasUndoHead && keptAbandon && List.length jj.opLog >= 3
                                    , "opLog=" ++ String.join " | " descs
                                    )

                                _ ->
                                    ( False, "Expected InJj" )
                    in
                    assert "Ch9: jj undo appends undo op while keeping abandon in op log" okUndoLog detail

        ch11Tests =
            case Catalog.chapterById "bookmarks-and-push" of
                Nothing ->
                    [ assert "Ch11 loaded" False "Chapter 'bookmarks-and-push' not found" ]

                Just ch11 ->
                    let
                        r0 =
                            ch11.setup ()

                        ( r1, _ ) =
                            Shell.executeLine "jj git fetch" r0

                        ( r2, _ ) =
                            Shell.executeLine "jj rebase -s @- -d master@origin" r1

                        ( r3, _ ) =
                            Shell.executeLine "jj bookmark create feat/scoring -r @-" r2

                        ( rBareWarn, bareWarnRes ) =
                            Shell.executeLine "jj git push" r3

                        bareWarnText =
                            linesToText bareWarnRes.output

                        notPushedYet =
                            case rBareWarn of
                                InColocated col ->
                                    col.jj
                                        |> Maybe.map (\jj -> not (Dict.member "feat/scoring@origin" jj.remoteBookmarks))
                                        |> Maybe.withDefault False

                                _ ->
                                    False

                        okWarn =
                            not bareWarnRes.isError
                                && notPushedYet
                                && String.contains "jj bookmark track feat/scoring" bareWarnText

                        ( rTracked, trackRes ) =
                            Shell.executeLine "jj bookmark track feat/scoring --remote=origin" rBareWarn

                        ( rPushed, pushRes ) =
                            Shell.executeLine "jj git push" rTracked

                        okPushed =
                            not trackRes.isError
                                && not pushRes.isError
                                && (case rPushed of
                                        InColocated col ->
                                            col.jj
                                                |> Maybe.map (\jj -> Dict.member "feat/scoring@origin" jj.remoteBookmarks)
                                                |> Maybe.withDefault False

                                        _ ->
                                            False
                                   )
                    in
                    [ assert "Ch11: bare jj git push warns on untracked bookmark with track hint" okWarn ("Unexpected: " ++ bareWarnText)
                    , assert "Ch11: jj bookmark track + bare jj git push pushes feat/scoring@origin" okPushed "Bookmark did not push after tracking"
                    ]
    in
    ch9Test :: ch11Tests


sequentialProgressTests : List TestResult
sequentialProgressTests =
    let
        ch2Test =
            case Catalog.chapterById "the-interruption" of
                Nothing ->
                    assert "Progress: Ch2 loaded" False "Chapter 'the-interruption' not found"

                Just ch2 ->
                    let
                        initRepo =
                            ch2.setup ()

                        ( afterLog, _ ) =
                            Shell.executeLine "jj log" initRepo

                        ctx : StepContext
                        ctx =
                            { repo = afterLog, ranCommands = [ "jj log" ] }

                        nextCompleted =
                            advanceCompletedSteps ch2.steps ctx Set.empty
                    in
                    assert "Progress: running jj log at Ch2 start does not complete later steps"
                        (Set.isEmpty nextCompleted)
                        ("Unexpectedly completed: " ++ String.join ", " (Set.toList nextCompleted))
    in
    [ ch2Test ]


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

        stepOneByOne steps acc =
            case steps of
                [] ->
                    acc

                s :: rest ->
                    let
                        cmd =
                            s.exampleCmd acc.curRepo

                        ( nextRepo, res ) =
                            Shell.executeLine cmd acc.curRepo

                        nextRan =
                            cmd :: acc.ran

                        ctx : StepContext
                        ctx =
                            { repo = nextRepo, ranCommands = nextRan }

                        nextCompleted =
                            advanceCompletedSteps ch.steps ctx acc.completed

                        nextFailures =
                            if res.isError then
                                (s.id ++ ": command errored -> " ++ cmd) :: acc.failures

                            else if not (Set.member s.id nextCompleted) then
                                (s.id ++ ": check failed after -> " ++ cmd) :: acc.failures

                            else if Set.size nextCompleted /= Set.size acc.completed + 1 then
                                (s.id ++ ": expected exactly 1 step completed, got " ++ String.fromInt (Set.size nextCompleted - Set.size acc.completed)) :: acc.failures

                            else
                                acc.failures
                    in
                    stepOneByOne rest
                        { curRepo = nextRepo
                        , ran = nextRan
                        , completed = nextCompleted
                        , failures = nextFailures
                        }

        failedSteps =
            (stepOneByOne ch.steps
                { curRepo = initRepo
                , ran = []
                , completed = Set.empty
                , failures = []
                }
            ).failures

        label =
            "Chapter " ++ String.fromInt ch.number ++ " (" ++ ch.title ++ ")"
    in
    [ assert (label ++ " starts unsolved") firstStepNotDone "Step 1 was already satisfied initially"
    , assert (label ++ " all " ++ String.fromInt (List.length ch.steps) ++ " steps pass")
        (List.isEmpty failedSteps)
        (String.join " | " (List.reverse failedSteps))
    ]
