module Lessons.Catalog exposing
    ( allChapters
    , chapterById
    , nextChapterAfter
    , rosettaStone
    )

import Dict
import Engine.Colocated as Colocated
import Engine.Git as Git exposing (GitHead(..))
import Engine.Jj as Jj
import Engine.Shell exposing (RepoState(..))
import Engine.Types exposing (FileState(..), fileTreeHasConflicts)
import Lessons.ToyRepo as Toy
import Lessons.Types
    exposing
        ( Act(..)
        , Chapter
        , RosettaEntry
        , StepContext
        )


allChapters : List Chapter
allChapters =
    [ ch01ColocateStart
    , ch02Interruption
    , ch03EditOlderCommit
    , ch04SplitCommit
    , ch05PluckCommit
    , ch06AbsorbFeedback
    , ch07FirstClassConflicts
    , ch08Megamerge
    , ch09TimeTravel
    , ch10Revsets
    , ch11BookmarksAndPush
    , ch12ZeroLockIn
    ]


chapterById : String -> Maybe Chapter
chapterById id =
    List.filter (\c -> c.id == id) allChapters |> List.head


nextChapterAfter : String -> Maybe Chapter
nextChapterAfter id =
    let
        findNext list =
            case list of
                x :: y :: rest ->
                    if x.id == id then
                        Just y

                    else
                        findNext (y :: rest)

                _ ->
                    Nothing
    in
    findNext allChapters



-- ============================================================================
-- PREDICATE & LOOKUP HELPERS
-- ============================================================================


ranPrefix : String -> StepContext -> Bool
ranPrefix pfx ctx =
    List.any (\cmd -> String.startsWith pfx (String.trim cmd)) ctx.ranCommands


ranContains : String -> StepContext -> Bool
ranContains needle ctx =
    List.any (\cmd -> String.contains needle cmd) ctx.ranCommands


ranAnyPrefix : List String -> StepContext -> Bool
ranAnyPrefix pfxs ctx =
    List.any (\p -> ranPrefix p ctx) pfxs


wcFileContains : String -> String -> RepoState -> Bool
wcFileContains path needle state =
    case Engine.Shell.currentFileTree state |> Dict.get path of
        Just (Clean txt) ->
            String.contains needle txt

        _ ->
            False


jjAnyCommitContains : String -> String -> RepoState -> Bool
jjAnyCommitContains path needle state =
    let
        inJj jj =
            Dict.values jj.commits
                |> List.any
                    (\c ->
                        case Dict.get path c.files of
                            Just (Clean s) ->
                                String.contains needle s

                            _ ->
                                False
                    )
    in
    case state of
        InJj jj ->
            inJj jj

        InColocated col ->
            col.jj |> Maybe.map inJj |> Maybe.withDefault False

        InGit _ ->
            False


jjCommitIdByDesc : String -> RepoState -> String
jjCommitIdByDesc needle state =
    let
        findIn jj =
            let
                prefixes =
                    Jj.shortestPrefixes jj
            in
            Dict.values jj.commits
                |> List.filter (\c -> String.contains needle c.description)
                |> List.head
                |> Maybe.map
                    (\c ->
                        let
                            len =
                                Dict.get c.changeId prefixes |> Maybe.withDefault 1
                        in
                        String.left len c.changeId
                    )
                |> Maybe.withDefault ""
    in
    case state of
        InJj jj ->
            findIn jj

        InColocated col ->
            col.jj |> Maybe.map findIn |> Maybe.withDefault ""

        InGit _ ->
            ""


jjWcIsEmpty : RepoState -> Bool
jjWcIsEmpty state =
    case state of
        InJj jj ->
            Jj.workingCopyCommit jj
                |> Maybe.map (\wc -> Jj.isCommitEmpty wc jj)
                |> Maybe.withDefault False

        InColocated col ->
            col.jj
                |> Maybe.andThen Jj.workingCopyCommit
                |> Maybe.map
                    (\wc ->
                        case col.jj of
                            Just jj ->
                                Jj.isCommitEmpty wc jj

                            Nothing ->
                                False
                    )
                |> Maybe.withDefault False

        InGit _ ->
            False


jjHasNoConflicts : RepoState -> Bool
jjHasNoConflicts state =
    case state of
        InJj jj ->
            Dict.values jj.commits |> List.all (\c -> not (fileTreeHasConflicts c.files))

        _ ->
            False


jjWcMatchesDesc : String -> RepoState -> Bool
jjWcMatchesDesc needle state =
    case state of
        InJj jj ->
            Jj.workingCopyCommit jj
                |> Maybe.map (\wc -> String.contains needle wc.description)
                |> Maybe.withDefault False

        _ ->
            False



-- ============================================================================
-- ACT I — THE MENTAL MODEL SHIFT
-- ============================================================================


ch01ColocateStart : Chapter
ch01ColocateStart =
    let
        setup () =
            let
                c0 =
                    Toy.mkGitCommit "c1:base" [] "Initial snake game" Toy.baseFiles 1

                c1 =
                    Toy.mkGitCommit "c1:c1" [ c0.id ] "Add wall check helper" (Dict.insert "src/snake.rs" (Toy.snakeBase ++ "\n// bounds checked") Toy.baseFiles) 2
            in
            InColocated
                { git =
                    Toy.mkGitRepo
                        { commits = [ c0, c1 ]
                        , branches = [ ( "master", c1.id ) ]
                        , remoteBranches = [ ( "origin/master", c0.id ) ]
                        , remoteCommits = []
                        , head = Attached "master"
                        }
                , jj = Nothing
                , gitSawLogAfterColocate = False
                , jjRemoved = False
                }
    in
    { id = "colocate-start"
    , number = 1
    , act = Act1MentalModel
    , title = "Drop jj Into Your Git Repo"
    , subtitle = "Layer jj onto .git — use both side by side with zero risk."
    , story = "You're already inside a Git repo for the snake terminal game (only .git/ exists). Drop jj right on top with --colocate, widen the board from 20 to 30 in src/config.rs with no branch or staging area, and watch Git stay 100% in sync."
    , gitAside = "In Git, you'd pause to create a branch, edit, git add, and git commit. With jj colocated beside .git/, you edit immediately — and git log still sees everything."
    , initialFile = "src/config.rs"
    , setup = setup
    , steps =
        [ { id = "c1-init"
          , title = "Initialize colocated mode"
          , instruction = "Create .jj/ right alongside .git/ — your existing commits and branches are imported automatically."
          , exampleCmd = \_ -> "jj git init --colocate"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj /= Nothing

                        _ ->
                            False
          }
        , { id = "c1-edit"
          , title = "Edit src/config.rs"
          , instruction = "Change width 20 to 30 right in the editor (Ctrl+S to save) or in the terminal — no branch, no staging area."
          , exampleCmd = \_ -> "sed -i 's/20/30/' src/config.rs"
          , check = \ctx -> jjAnyCommitContains "src/config.rs" "30" ctx.repo
          }
        , { id = "c1-st"
          , title = "Check status"
          , instruction = "Run jj st and notice the true jj colors: cyan M, magenta Change ID, blue Commit ID."
          , exampleCmd = \_ -> "jj st"
          , check = \ctx -> jjAnyCommitContains "src/config.rs" "30" ctx.repo && ranAnyPrefix [ "jj st", "jj status" ] ctx
          }
        , { id = "c1-desc"
          , title = "Describe your change"
          , instruction = "Give commit @ a clear message (or run bare jj describe to open the editor)."
          , exampleCmd = \_ -> "jj describe -m \"widen board to 30\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj
                                |> Maybe.andThen Jj.workingCopyCommit
                                |> Maybe.map (\wc -> wc.description /= "")
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c1-gitlog"
          , title = "Verify Git sees it live"
          , instruction = "Run git log --oneline in the exact same repo — both tools share the same history."
          , exampleCmd = \_ -> "git log --oneline"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.gitSawLogAfterColocate

                        _ ->
                            False
          }
        , { id = "c1-new"
          , title = "Start the next task"
          , instruction = "Create a fresh empty @ commit on top and keep moving."
          , exampleCmd = \_ -> "jj new"
          , check = \ctx -> jjAnyCommitContains "src/config.rs" "30" ctx.repo && jjWcIsEmpty ctx.repo
          }
        ]
    , recapNote = "No branch created, nothing staged, and Git saw your commit live. At the end of the course we'll even delete .jj/ to prove zero lock-in."
    }


ch02Interruption : Chapter
ch02Interruption =
    let
        speedWip =
            Toy.replaceLine "if score >= 50" "if score >= 50 && score < 200" Toy.snakeBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c2:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                feat =
                    Toy.mkJjCommit { changeSeed = "c2:feat", parents = [ c0.changeId ], description = "WIP: cap speed curve", files = Dict.insert "src/snake.rs" speedWip Toy.baseFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, feat ]
                    , workingCopyId = feat.changeId
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "the-interruption"
    , number = 2
    , act = Act1MentalModel
    , title = "The Interruption"
    , subtitle = "Urgent fix on master with zero stashing."
    , story = "You're halfway through tuning src/snake.rs when a friend says the game feels sluggish: tick_ms in src/config.rs should drop from 120 to 80 right on top of master."
    , gitAside = "In Git, switching to master would fail with a dirty tree — forcing git stash, switch, fix, commit, switch back, and stash pop."
    , initialFile = "src/snake.rs"
    , setup = setup
    , steps =
        [ { id = "c2-new-master"
          , title = "Jump straight off master"
          , instruction = "Start a brand new commit directly on top of master. Your WIP src/snake.rs commit stays safely right where it is."
          , exampleCmd = \_ -> "jj new master"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "master" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits |> List.any (\c -> not c.immutable && List.member mainId c.parents && not (String.startsWith "WIP:" c.description))

                        _ ->
                            False
          }
        , { id = "c2-fix"
          , title = "Speed up tick_ms"
          , instruction = "Lower tick_ms from 120 to 80 in src/config.rs (edit directly + Ctrl+S, or run sed below)."
          , exampleCmd = \_ -> "sed -i 's/120/80/' src/config.rs"
          , check = \ctx -> jjAnyCommitContains "src/config.rs" "80" ctx.repo
          }
        , { id = "c2-desc"
          , title = "Describe the fix"
          , instruction = "Label this commit so it's clear in jj log."
          , exampleCmd = \_ -> "jj describe -m \"hotfix: faster tick rate\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.values jj.commits
                                |> List.any
                                    (\c ->
                                        c.description
                                            /= ""
                                            && not (String.startsWith "WIP:" c.description)
                                            && not c.immutable
                                            && (case Dict.get "src/config.rs" c.files of
                                                    Just (Clean t) ->
                                                        String.contains "80" t

                                                    _ ->
                                                        False
                                               )
                                    )

                        _ ->
                            False
          }
        , { id = "c2-back"
          , title = "Hop right back to your WIP"
          , instruction = "Use jj edit to move @ directly back to your src/snake.rs feature commit. Notice you only need the bold highlighted prefix of the Change ID (often a single letter!) — unlike Git's longer SHAs."
          , exampleCmd = \repo -> "jj edit " ++ jjCommitIdByDesc "WIP:" repo
          , check = \ctx -> jjWcMatchesDesc "WIP:" ctx.repo
          }
        ]
    , recapNote = "You didn't run git stash, and you didn't invent a throwaway branch name."
    }


ch03EditOlderCommit : Chapter
ch03EditOlderCommit =
    let
        snakeBuggy =
            Toy.snakeBase ++ "\n\npub fn mode_label(fast: bool) -> &'static str {\n    if fast { \"trubo\" } else { \"normal\" }\n}"

        mainAdd =
            Toy.mainBase ++ "\n\npub fn pause_banner() -> &'static str {\n    \"PAUSED\"\n}"

        renderAdd =
            Toy.renderBase ++ "\n\npub fn border_char() -> char {\n    '#'\n}"

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c3:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                a =
                    Toy.mkJjCommit { changeSeed = "c3:a", parents = [ c0.changeId ], description = "A: add mode_label helper", files = Dict.insert "src/snake.rs" snakeBuggy Toy.baseFiles, immutable = False, timestamp = 2 }

                b =
                    Toy.mkJjCommit { changeSeed = "c3:b", parents = [ a.changeId ], description = "B: add pause banner", files = Dict.insert "src/snake.rs" snakeBuggy Toy.baseFiles |> Dict.insert "src/main.rs" mainAdd, immutable = False, timestamp = 3 }

                c =
                    Toy.mkJjCommit { changeSeed = "c3:c", parents = [ b.changeId ], description = "C: add grid border", files = Dict.insert "src/snake.rs" snakeBuggy Toy.baseFiles |> Dict.insert "src/main.rs" mainAdd |> Dict.insert "src/render.rs" renderAdd, immutable = False, timestamp = 4 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, a, b, c ]
                    , workingCopyId = c.changeId
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "edit-older-commit"
    , number = 3
    , act = Act1MentalModel
    , title = "Fixing an Older Commit"
    , subtitle = "Edit commit A directly — B and C auto-rebase."
    , story = "You built a 3-commit stack (A → B → C). While testing C, you spot a typo in commit A's src/snake.rs: mode_label returns \"trubo\" instead of \"turbo\"."
    , gitAside = "In Git, you'd run git rebase -i master, mark A as edit, amend, and rebase --continue."
    , initialFile = "src/snake.rs"
    , setup = setup
    , steps =
        [ { id = "c3-edit-a"
          , title = "Jump straight into commit A"
          , instruction = "Point @ directly at commit A with jj edit."
          , exampleCmd = \repo -> "jj edit " ++ jjCommitIdByDesc "A:" repo
          , check = \ctx -> jjWcMatchesDesc "A:" ctx.repo
          }
        , { id = "c3-fix"
          , title = "Fix the typo in src/snake.rs"
          , instruction = "Replace trubo with turbo. Watch jj automatically rebase commits B and C on top!"
          , exampleCmd = \_ -> "sed -i 's/trubo/turbo/' src/snake.rs"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                ok descNeedle =
                                    Dict.values jj.commits
                                        |> List.any
                                            (\c ->
                                                String.startsWith descNeedle c.description
                                                    && (case Dict.get "src/snake.rs" c.files of
                                                            Just (Clean txt) ->
                                                                String.contains "turbo" txt

                                                            _ ->
                                                                False
                                                       )
                                            )

                                aNotEmpty =
                                    Dict.values jj.commits
                                        |> List.any
                                            (\c ->
                                                String.startsWith "A:" c.description
                                                    && not (Jj.isCommitEmpty c jj)
                                            )
                            in
                            ok "A:" && ok "C:" && aNotEmpty

                        _ ->
                            False
          }
        , { id = "c3-log"
          , title = "Verify the rebased stack"
          , instruction = "Run jj log — notice A, B, and C kept their Change IDs while getting fresh Commit IDs."
          , exampleCmd = \_ -> "jj log"
          , check = \ctx -> jjAnyCommitContains "src/snake.rs" "turbo" ctx.repo && ranPrefix "jj log" ctx
          }
        ]
    , recapNote = "Every mutable commit in your stack is directly editable. Descendants auto-rebase every single time."
    }



-- ============================================================================
-- ACT II — REWRITING HISTORY WITHOUT FEAR
-- ============================================================================


ch04SplitCommit : Chapter
ch04SplitCommit =
    let
        bothFiles =
            Toy.baseFiles
                |> Dict.insert "src/config.rs" (Toy.replaceLine "width: 20" "width: 30" Toy.configBase)
                |> Dict.insert "src/render.rs" (Toy.replaceLine "score: {}pts" "SCORE: {}pts" Toy.renderBase)

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c4:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                mixed =
                    Toy.mkJjCommit { changeSeed = "c4:mixed", parents = [ c0.changeId ], description = "Widen board and uppercase score", files = bothFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, mixed ]
                    , workingCopyId = mixed.changeId
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "split-commit"
    , number = 4
    , act = Act2Rewriting
    , title = "Splitting a Tangled Commit"
    , subtitle = "Separate unrelated changes without git reset."
    , story = "Oops — one commit mixes a src/config.rs board resize with a src/render.rs score label tweak. Let's split them into two clean atomic commits."
    , gitAside = "In Git, splitting HEAD means uncommitting with git reset HEAD~1 and carefully re-staging each piece."
    , initialFile = "src/config.rs"
    , setup = setup
    , steps =
        [ { id = "c4-st"
          , title = "See what's tangled in @"
          , instruction = "Run jj st to see both modified files inside @."
          , exampleCmd = \_ -> "jj st"
          , check = \ctx -> ranAnyPrefix [ "jj st", "jj status" ] ctx
          }
        , { id = "c4-split"
          , title = "Split src/config.rs into its own commit"
          , instruction = "Pass src/config.rs to jj split — src/render.rs stays neatly in the second commit (or run bare jj split for the in-terminal :builtin TUI)."
          , exampleCmd = \_ -> "jj split src/config.rs -m \"widen board to 30\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.size jj.commits >= 3

                        _ ->
                            False
          }
        , { id = "c4-log"
          , title = "Inspect the clean split"
          , instruction = "Run jj log to see your two atomic commits."
          , exampleCmd = \_ -> "jj log"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.size jj.commits >= 3 && ranPrefix "jj log" ctx

                        _ ->
                            False
          }
        ]
    , recapNote = "jj split works non-destructively on ANY commit in your graph, not just HEAD."
    }


ch05PluckCommit : Chapter
ch05PluckCommit =
    let
        mainUpdate =
            Toy.replaceLine "- q to quit" "- q to quit\n- r to restart" Toy.readmeBase

        c1Files =
            Dict.insert "src/config.rs" (Toy.replaceLine "width: 20" "width: 30" Toy.configBase) Toy.baseFiles

        c2Files =
            Dict.insert "src/render.rs" (Toy.replaceLine "{}pts" "{} pts" Toy.renderBase) c1Files

        c3Files =
            Dict.insert "src/main.rs" (Toy.replaceLine "\"SNAKE\"" "\"SNAKE!\"" Toy.mainBase) c2Files

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c5:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                m1 =
                    Toy.mkJjCommit { changeSeed = "c5:main1", parents = [ c0.changeId ], description = "docs: list restart key", files = Dict.insert "README.md" mainUpdate Toy.baseFiles, immutable = True, timestamp = 2 }

                a =
                    Toy.mkJjCommit { changeSeed = "c5:a", parents = [ c0.changeId ], description = "Widen board to 30", files = c1Files, immutable = False, timestamp = 3 }

                b =
                    Toy.mkJjCommit { changeSeed = "c5:b", parents = [ a.changeId ], description = "Add space in format_score", files = c2Files, immutable = False, timestamp = 4 }

                c =
                    Toy.mkJjCommit { changeSeed = "c5:c", parents = [ b.changeId ], description = "Add exclamation to banner", files = c3Files, immutable = False, timestamp = 5 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, m1, a, b, c ]
                    , workingCopyId = c.changeId
                    , bookmarks = [ ( "master", m1.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", m1.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "pluck-commit"
    , number = 5
    , act = Act2Rewriting
    , title = "Plucking a Single Commit"
    , subtitle = "Move one commit (-r) and watch its children stitch cleanly."
    , story = "A friend asks to land just the middle commit \"Add space in format_score\" directly on top of master — without bringing \"Widen board\" along."
    , gitAside = "In Git, that means 3-argument git rebase --onto or duplicating the commit with git cherry-pick."
    , initialFile = "src/render.rs"
    , setup = setup
    , steps =
        [ { id = "c5-log"
          , title = "Check the stack in jj log"
          , instruction = "Spot the Change ID of \"Add space in format_score\" sitting between A and C."
          , exampleCmd = \_ -> "jj log"
          , check = \ctx -> ranPrefix "jj log" ctx
          }
        , { id = "c5-rebase"
          , title = "Pluck the middle commit onto master"
          , instruction = "Use -r (single revision) to move only that commit onto master. Its child stitches onto \"Widen board\" automatically!"
          , exampleCmd = \repo -> "jj rebase -r " ++ jjCommitIdByDesc "format_score" repo ++ " -d master"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "master" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits
                                |> List.any (\c -> String.contains "format_score" c.description && List.member mainId c.parents)

                        _ ->
                            False
          }
        ]
    , recapNote = "jj rebase -r X -d Y plucks one commit; swap -r for -s to move the entire subtree."
    }


ch06AbsorbFeedback : Chapter
ch06AbsorbFeedback =
    let
        s1 =
            Dict.insert "src/snake.rs" (Toy.replaceLine "80" "60" Toy.snakeBase) Toy.baseFiles

        s2 =
            Dict.insert "src/main.rs" (Toy.replaceLine "\"SNAKE\"" "\"SNAKE RS\"" Toy.mainBase) s1

        s3 =
            Dict.insert "src/render.rs" (Toy.replaceLine "{}pts" "{} pts" Toy.renderBase) s2

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c6:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                c1 =
                    Toy.mkJjCommit { changeSeed = "c6:speed", parents = [ c0.changeId ], description = "feat: faster turbo speed", files = s1, immutable = False, timestamp = 2 }

                c2 =
                    Toy.mkJjCommit { changeSeed = "c6:banner", parents = [ c1.changeId ], description = "feat: update title banner", files = s2, immutable = False, timestamp = 3 }

                c3 =
                    Toy.mkJjCommit { changeSeed = "c6:render", parents = [ c2.changeId ], description = "feat: format score label", files = s3, immutable = False, timestamp = 4 }

                wc =
                    Toy.mkJjCommit { changeSeed = "c6:wc", parents = [ c3.changeId ], description = "", files = s3, immutable = False, timestamp = 5 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, c1, c2, c3, wc ]
                    , workingCopyId = wc.changeId
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "absorb-feedback"
    , number = 6
    , act = Act2Rewriting
    , title = "Absorbing PR Feedback"
    , subtitle = "One command routes every review fix to the right commit."
    , story = "A reviewer left 3 comments across your 3-commit stack: one in src/snake.rs, one in src/main.rs, and one in src/render.rs."
    , gitAside = "In Git, you'd hunt down 3 SHAs, make 3 git commit --fixup commits, then run git rebase -i --autosquash."
    , initialFile = "src/snake.rs"
    , setup = setup
    , steps =
        [ { id = "c6-speed"
          , title = "Fix review comment 1 (src/snake.rs)"
          , instruction = "Change base speed 120 to 110 right here in @."
          , exampleCmd = \_ -> "sed -i 's/120/110/' src/snake.rs"
          , check = \ctx -> jjAnyCommitContains "src/snake.rs" "110" ctx.repo
          }
        , { id = "c6-banner"
          , title = "Fix review comment 2 (src/main.rs)"
          , instruction = "Uppercase \"game over\" to \"GAME OVER\"."
          , exampleCmd = \_ -> "sed -i 's/game over/GAME OVER/' src/main.rs"
          , check = \ctx -> jjAnyCommitContains "src/main.rs" "GAME OVER" ctx.repo
          }
        , { id = "c6-render"
          , title = "Fix review comment 3 (src/render.rs)"
          , instruction = "Change the snake head glyph from '@' to 'O'."
          , exampleCmd = \_ -> "sed -i \"s/'@'/'O'/\" src/render.rs"
          , check = \ctx -> jjAnyCommitContains "src/render.rs" "'O'" ctx.repo
          }
        , { id = "c6-absorb"
          , title = "Absorb all 3 fixes at once"
          , instruction = "Run jj absorb and watch each file route straight into the ancestor commit that introduced it."
          , exampleCmd = \_ -> "jj absorb"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                has descNeedle file needle =
                                    Dict.values jj.commits
                                        |> List.any
                                            (\c ->
                                                String.contains descNeedle c.description
                                                    && (case Dict.get file c.files of
                                                            Just (Clean t) ->
                                                                String.contains needle t

                                                            _ ->
                                                                False
                                                       )
                                            )
                            in
                            has "turbo speed" "src/snake.rs" "110"
                                && has "title banner" "src/main.rs" "GAME OVER"
                                && has "score label" "src/render.rs" "'O'"

                        _ ->
                            False
          }
        ]
    , recapNote = "PR review rounds drop from ten commands to a single jj absorb."
    }



-- ============================================================================
-- ACT III — JJ SUPERPOWERS
-- ============================================================================


ch07FirstClassConflicts : Chapter
ch07FirstClassConflicts =
    let
        mainConfig =
            Toy.replaceLine "width: 20" "width: 24" Toy.configBase

        mainV2Banner =
            Toy.replaceLine "\"SNAKE\"" "\"SNAKE 1.0\"" Toy.mainBase

        featConfig =
            Toy.replaceLine "width: 20" "width: 36" Toy.configBase

        feat2Main =
            Toy.replaceLine "\"SNAKE\"" "\"SNAKE v2\"" Toy.mainBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c7:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                m1 =
                    Toy.mkJjCommit { changeSeed = "c7:main", parents = [ c0.changeId ], description = "master: set width 24", files = Dict.insert "src/config.rs" mainConfig Toy.baseFiles, immutable = True, timestamp = 2 }

                m2 =
                    Toy.mkJjCommit { changeSeed = "c7:main2", parents = [ m1.changeId ], description = "master: revert width 24, brand SNAKE 1.0", files = Dict.insert "src/main.rs" mainV2Banner Toy.baseFiles, immutable = True, timestamp = 5 }

                f1 =
                    Toy.mkJjCommit { changeSeed = "c7:f1", parents = [ c0.changeId ], description = "feat 1: set width 36", files = Dict.insert "src/config.rs" featConfig Toy.baseFiles, immutable = False, timestamp = 3 }

                f2 =
                    Toy.mkJjCommit { changeSeed = "c7:f2", parents = [ f1.changeId ], description = "feat 2: v2 banner", files = Dict.insert "src/config.rs" featConfig Toy.baseFiles |> Dict.insert "src/main.rs" feat2Main, immutable = False, timestamp = 4 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, m1, f1, f2 ]
                    , workingCopyId = f2.changeId
                    , bookmarks = [ ( "master", m1.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", m1.changeId ) ]
                    , remoteUpstream =
                        Just
                            { newCommits = [ m2 ]
                            , updatedRemoteBookmarks = Dict.singleton "master@origin" m2.changeId
                            }
                    }
                )
    in
    { id = "first-class-conflicts"
    , number = 7
    , act = Act3Superpowers
    , title = "First-Class Conflicts"
    , subtitle = "Rebases never fail — and conflicts can even vanish on their own."
    , story = "Both master (width 24) and feat 1 (width 36) edited src/config.rs. Rebase anyway, leave the conflict alone while you keep working, then fetch upstream and watch feat 1's conflict disappear automatically!"
    , gitAside = "In Git, a conflict halts rebase in detached HEAD limbo until you resolve or abort right now."
    , initialFile = "src/config.rs"
    , setup = setup
    , steps =
        [ { id = "c7-rebase"
          , title = "Rebase the conflicted stack"
          , instruction = "Notice jj succeeds immediately! The conflict is simply stored inside feat 1 (and propagated to feat 2)."
          , exampleCmd = \repo -> "jj rebase -s " ++ jjCommitIdByDesc "feat 1:" repo ++ " -o master"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "master" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits
                                |> List.any (\c -> String.startsWith "feat 1:" c.description && List.member mainId c.parents)

                        _ ->
                            False
          }
        , { id = "c7-switch"
          , title = "Switch away while still conflicted"
          , instruction = "Prove you aren't trapped: jump cleanly onto master with jj new master."
          , exampleCmd = \_ -> "jj new master"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "master" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Jj.workingCopyCommit jj
                                |> Maybe.map (\wc -> List.member mainId wc.parents && not (String.startsWith "feat 1:" wc.description))
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c7-fetch"
          , title = "Fetch upstream updates"
          , instruction = "A teammate reverted width 24 back to 20 and updated the banner to \"SNAKE 1.0\". Fetch master@origin."
          , exampleCmd = \_ -> "jj git fetch"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            jj.remoteUpstream == Nothing

                        _ ->
                            False
          }
        , { id = "c7-rebase-origin"
          , title = "Rebase onto master@origin"
          , instruction = "Rebase your conflicted stack onto master@origin. Because upstream reverted width 24, feat 1's src/config.rs conflict cancels out algebraically and vanishes!"
          , exampleCmd = \repo -> "jj rebase -s " ++ jjCommitIdByDesc "feat 1:" repo ++ " -o master@origin"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                originId =
                                    Dict.get "master@origin" jj.remoteBookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits
                                |> List.any
                                    (\c ->
                                        String.startsWith "feat 1:" c.description
                                            && List.member originId c.parents
                                            && not (fileTreeHasConflicts c.files)
                                    )

                        _ ->
                            False
          }
        , { id = "c7-resolve"
          , title = "Resolve feat 2's remaining conflict"
          , instruction = "Only feat 2's src/main.rs banner conflict remains. Run bare jj resolve -r <rev> to open the merge editor (Accept side 1 / side 2 + Ctrl+S), or pass --tool :theirs directly."
          , exampleCmd = \repo -> "jj resolve -r " ++ jjCommitIdByDesc "feat 2:" repo ++ " --tool :theirs"
          , check = \ctx -> jjHasNoConflicts ctx.repo
          }
        ]
    , recapNote = "Conflicts are first-class algebraic data. Leave them alone while you work — they can even cancel out automatically on rebase, and jj resolve handles whatever's left."
    }


ch08Megamerge : Chapter
ch08Megamerge =
    let
        speedNew =
            Toy.replaceLine "80" "70" Toy.snakeBase

        bannerNew =
            Toy.replaceLine "\"SNAKE\"" "\"SNAKE+\"" Toy.mainBase

        renderNew =
            Toy.replaceLine "{}pts" "{} pts" Toy.renderBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c8:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                fSpeed =
                    Toy.mkJjCommit { changeSeed = "c8:speed", parents = [ c0.changeId ], description = "feat-speed: turbo 70ms", files = Dict.insert "src/snake.rs" speedNew Toy.baseFiles, immutable = False, timestamp = 2 }

                fBanner =
                    Toy.mkJjCommit { changeSeed = "c8:banner", parents = [ c0.changeId ], description = "feat-banner: SNAKE+", files = Dict.insert "src/main.rs" bannerNew Toy.baseFiles, immutable = False, timestamp = 3 }

                fRender =
                    Toy.mkJjCommit { changeSeed = "c8:render", parents = [ c0.changeId ], description = "feat-render: score spacing", files = Dict.insert "src/render.rs" renderNew Toy.baseFiles, immutable = False, timestamp = 4 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, fSpeed, fBanner, fRender ]
                    , workingCopyId = fSpeed.changeId
                    , bookmarks =
                        [ ( "master", c0.changeId )
                        , ( "speed", fSpeed.changeId )
                        , ( "banner", fBanner.changeId )
                        , ( "render", fRender.changeId )
                        ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "megamerge"
    , number = 8
    , act = Act3Superpowers
    , title = "The Megamerge"
    , subtitle = "Test 3 independent PRs together without tangling them."
    , story = "You have three independent features (speed, banner, render) branched off master. Combine them temporarily in @ so you can playtest all three together."
    , gitAside = "In Git, octopus merges are painful to rewrite through. In jj, disposable megamerges are a daily superpower."
    , initialFile = "src/snake.rs"
    , setup = setup
    , steps =
        [ { id = "c8-mega"
          , title = "Create a 3-parent megamerge"
          , instruction = "Pass all three bookmarks to jj new. Now src/snake.rs, src/main.rs, and src/render.rs all reflect your in-flight features together."
          , exampleCmd = \_ -> "jj new speed banner render"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.values jj.commits |> List.any (\c -> List.length c.parents >= 3)

                        _ ->
                            False
          }
        , { id = "c8-tweak"
          , title = "Tweak src/snake.rs in the combined tree"
          , instruction = "Tune turbo speed from 70 to 65 while playtesting all 3 features together."
          , exampleCmd = \_ -> "sed -i 's/70/65/' src/snake.rs"
          , check = \ctx -> jjAnyCommitContains "src/snake.rs" "65" ctx.repo
          }
        , { id = "c8-squash"
          , title = "Absorb the tweak straight into speed"
          , instruction = "Run jj absorb — jj traces your src/snake.rs edit straight back into the speed branch, keeping banner and render completely separate."
          , exampleCmd = \_ -> "jj absorb"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.get "speed" jj.bookmarks
                                |> Maybe.andThen (\id -> Dict.get id jj.commits)
                                |> Maybe.andThen (\c -> Dict.get "src/snake.rs" c.files)
                                |> Maybe.map
                                    (\st ->
                                        case st of
                                            Clean txt ->
                                                String.contains "65" txt

                                            _ ->
                                                False
                                    )
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        ]
    , recapNote = "Work across multiple PRs simultaneously while keeping every branch's history crystal clean."
    }


ch09TimeTravel : Chapter
ch09TimeTravel =
    let
        featFiles =
            Dict.insert "src/main.rs" (Toy.replaceLine "\"SNAKE\"" "\"SUPER SNAKE\"" Toy.mainBase) Toy.baseFiles

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c9:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                precious =
                    Toy.mkJjCommit { changeSeed = "c9:precious", parents = [ c0.changeId ], description = "Important feature work", files = featFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, precious ]
                    , workingCopyId = precious.changeId
                    , bookmarks = [ ( "master", c0.changeId ), ( "feat", precious.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "time-travel"
    , number = 9
    , act = Act3Superpowers
    , title = "Time Travel with jj undo"
    , subtitle = "Atomic whole-repo snapshots before every single command."
    , story = "Break things on purpose. Abandon your feature commit, inspect the immutable operation log, and rewind the entire repository in one keystroke."
    , gitAside = "Git reflog only tracks HEAD and branch tips. jj snapshots commits, bookmarks, AND your working copy together."
    , initialFile = "src/main.rs"
    , setup = setup
    , steps =
        [ { id = "c9-abandon"
          , title = "Accidentally abandon feat"
          , instruction = "Wipe out \"Important feature work\" with jj abandon feat."
          , exampleCmd = \_ -> "jj abandon feat"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            List.length jj.opLog >= 2

                        _ ->
                            False
          }
        , { id = "c9-oplog"
          , title = "Inspect the operation log"
          , instruction = "Run jj op log (or open the Op log tab below) to see every atomic snapshot."
          , exampleCmd = \_ -> "jj op log"
          , check = \ctx -> ranPrefix "jj op log" ctx
          }
        , { id = "c9-undo"
          , title = "Undo it atomically"
          , instruction = "Run jj undo — your commit, bookmark, and working copy all snap straight back."
          , exampleCmd = \_ -> "jj undo"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            (jj.undoCursor /= Nothing || List.any (\op -> String.startsWith "restore" op.description) jj.opLog)
                                && jjAnyCommitContains "src/main.rs" "SUPER SNAKE" ctx.repo

                        _ ->
                            False
          }
        ]
    , recapNote = "You literally cannot lose committed or snapshotted work in jj. Experiment fearlessly."
    }


ch10Revsets : Chapter
ch10Revsets =
    let
        conflictedTree =
            Dict.insert "src/config.rs"
                (Conflict
                    { base = Toy.configBase
                    , left = Toy.replaceLine "width: 20" "width: 24" Toy.configBase
                    , right = Toy.replaceLine "width: 20" "width: 36" Toy.configBase
                    , leftLabel = "master"
                    , rightLabel = "exp"
                    }
                )
                (Dict.map (\_ v -> Clean v) Toy.baseFiles)

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c10:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                realWork =
                    Toy.mkJjCommit
                        { changeSeed = "c10:real"
                        , parents = [ c0.changeId ]
                        , description = "feat: add v2 title banner"
                        , files = Dict.insert "src/main.rs" (Toy.replaceLine "\"SNAKE\"" "\"SNAKE (v2)\"" Toy.mainBase) Toy.baseFiles
                        , immutable = False
                        , timestamp = 2
                        }

                empty1 =
                    Toy.mkJjCommit { changeSeed = "c10:e1", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 3 }

                empty2 =
                    Toy.mkJjCommit { changeSeed = "c10:e2", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 4 }

                expConflict =
                    { changeId = (Toy.mkJjCommit { changeSeed = "c10:exp", parents = [ c0.changeId ], description = "experiment: port conflict", files = Toy.baseFiles, immutable = False, timestamp = 5 }).changeId
                    , commitId = "dead1001"
                    , parents = [ c0.changeId ]
                    , description = "experiment: port conflict"
                    , files = conflictedTree
                    , immutable = False
                    , timestamp = 5
                    }

                wc =
                    Toy.mkJjCommit { changeSeed = "c10:wc", parents = [ realWork.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 6 }

                wcClean =
                    { wc | files = realWork.files }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, realWork, empty1, empty2, expConflict, wcClean ]
                    , workingCopyId = wcClean.changeId
                    , bookmarks = [ ( "master", c0.changeId ) ]
                    , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "revsets"
    , number = 10
    , act = Act3Superpowers
    , title = "Revsets: Query Your Graph"
    , subtitle = "Filter and batch-operate on commits with one expression."
    , story = "This repo has clutter: two stray empty commits and one conflicted experiment. Query them cleanly and sweep the empties away in one command."
    , gitAside = "Instead of fragile bash loops around git log --format=%H, jj ships a composable algebraic query language."
    , initialFile = "src/main.rs"
    , setup = setup
    , steps =
        [ { id = "c10-conflicts"
          , title = "Query conflicted commits"
          , instruction = "Filter jj log to show only commits with conflicts."
          , exampleCmd = \_ -> "jj log -r 'conflicts()'"
          , check = \ctx -> ranContains "conflicts()" ctx
          }
        , { id = "c10-empties"
          , title = "Query empty mutable commits"
          , instruction = "Combine predicates with & to spot empty commits you own."
          , exampleCmd = \_ -> "jj log -r 'empty() & mutable()'"
          , check = \ctx -> ranContains "empty()" ctx
          }
        , { id = "c10-clean"
          , title = "Batch-abandon the clutter"
          , instruction = "Exclude @ with ~@ and abandon both stray empty commits in a single shot."
          , exampleCmd = \_ -> "jj abandon 'empty() & mutable() & ~@'"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                emptyNonWc =
                                    Dict.values jj.commits
                                        |> List.filter (\c -> not c.immutable && c.changeId /= jj.workingCopyId && Jj.isCommitEmpty c jj)
                            in
                            List.isEmpty emptyNonWc && jjAnyCommitContains "src/main.rs" "SNAKE (v2)" ctx.repo

                        _ ->
                            False
          }
        ]
    , recapNote = "Revsets compose everywhere (-r): &, |, ~, .., ::, mutable(), empty(), conflicts(), description(), file()."
    }



-- ============================================================================
-- ACT IV — ADOPTING JJ TOMORROW
-- ============================================================================


ch11BookmarksAndPush : Chapter
ch11BookmarksAndPush =
    let
        upstreamReadme =
            Toy.readmeBase ++ "\n\n## Scoring\n10 pts per food item."

        featConfig =
            Toy.replaceLine "food_points: 10" "food_points: 25" Toy.configBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c11:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                upstreamMain =
                    Toy.mkJjCommit { changeSeed = "c11:upstream", parents = [ c0.changeId ], description = "docs: document scoring", files = Dict.insert "README.md" upstreamReadme Toy.baseFiles, immutable = True, timestamp = 2 }

                localWork =
                    Toy.mkJjCommit { changeSeed = "c11:local", parents = [ c0.changeId ], description = "feat: raise food points to 25", files = Dict.insert "src/config.rs" featConfig Toy.baseFiles, immutable = False, timestamp = 3 }

                wc =
                    Toy.mkJjCommit { changeSeed = "c11:wc", parents = [ localWork.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 4 }

                wcClean =
                    { wc | files = localWork.files }

                jjRepo =
                    Toy.mkJjRepo
                        { commits = [ c0, localWork, wcClean ]
                        , workingCopyId = wcClean.changeId
                        , bookmarks = [ ( "master", c0.changeId ) ]
                        , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                        , remoteUpstream =
                            Just
                                { newCommits = [ upstreamMain ]
                                , updatedRemoteBookmarks = Dict.singleton "master@origin" upstreamMain.changeId
                                }
                        }

                baseGit =
                    Toy.mkGitRepo
                        { commits = [ Toy.mkGitCommit "c11:g0" [] "Initial snake game" Toy.baseFiles 1 ]
                        , branches = []
                        , remoteBranches = []
                        , remoteCommits = []
                        , head = Detached ""
                        }
            in
            InColocated
                { git = Colocated.syncJjToGit baseGit jjRepo
                , jj = Just jjRepo
                , gitSawLogAfterColocate = False
                , jjRemoved = False
                }
    in
    { id = "bookmarks-and-push"
    , number = 11
    , act = Act4Adoption
    , title = "Bookmarks, Fetch & Push"
    , subtitle = "Ship clean PRs to GitHub/GitLab teammates."
    , story = "Your scoring commit is ready to share, and a teammate just pushed a docs update to origin. Fetch, rebase, attach a bookmark, and push."
    , gitAside = "#1 Git-user gotcha: jj bookmarks do NOT auto-advance like Git branches. You move them explicitly (or let jj git push -c @- auto-name one)."
    , initialFile = "src/config.rs"
    , setup = setup
    , steps =
        [ { id = "c11-fetch"
          , title = "Fetch upstream updates"
          , instruction = "Pull new commits into master@origin with jj git fetch."
          , exampleCmd = \_ -> "jj git fetch"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj |> Maybe.map (\jj -> jj.remoteUpstream == Nothing) |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c11-rebase"
          , title = "Rebase onto master@origin"
          , instruction = "Move your scoring commit cleanly on top of the fetched master@origin."
          , exampleCmd = \_ -> "jj rebase -s @- -d master@origin"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            case col.jj of
                                Just jj ->
                                    let
                                        remoteMain =
                                            Dict.get "master@origin" jj.remoteBookmarks |> Maybe.withDefault ""
                                    in
                                    Dict.values jj.commits
                                        |> List.any (\c -> String.contains "food points" c.description && List.member remoteMain c.parents)

                                Nothing ->
                                    False

                        _ ->
                            False
          }
        , { id = "c11-bookmark"
          , title = "Attach a bookmark"
          , instruction = "Name @- with feat/scoring so origin knows what branch to create."
          , exampleCmd = \_ -> "jj bookmark create feat/scoring -r @-"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj
                                |> Maybe.map (\jj -> Dict.size jj.bookmarks > 1 || (Dict.keys jj.remoteBookmarks |> List.any (\k -> k /= "master@origin")))
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c11-push"
          , title = "Push to origin"
          , instruction = "Use -b feat/scoring to auto-track and push on the first time — or run 'jj bookmark track feat/scoring --remote=origin' and then bare 'jj git push' (which works on every push after tracking)."
          , exampleCmd = \_ -> "jj git push -b feat/scoring"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj
                                |> Maybe.map (\jj -> Dict.keys jj.remoteBookmarks |> List.any (\k -> k /= "master@origin"))
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        ]
    , recapNote = "Your teammates only ever see clean standard Git branches on origin."
    }


ch12ZeroLockIn : Chapter
ch12ZeroLockIn =
    let
        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c12:base", parents = [], description = "Initial snake game", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                wc =
                    Toy.mkJjCommit { changeSeed = "c12:wc", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 2 }

                jjRepo =
                    Toy.mkJjRepo
                        { commits = [ c0, wc ]
                        , workingCopyId = wc.changeId
                        , bookmarks = [ ( "master", c0.changeId ) ]
                        , remoteBookmarks = [ ( "master@origin", c0.changeId ) ]
                        , remoteUpstream = Nothing
                        }

                baseGit =
                    Toy.mkGitRepo
                        { commits = [ Toy.mkGitCommit "c12:g0" [] "Initial snake game" Toy.baseFiles 1 ]
                        , branches = []
                        , remoteBranches = []
                        , remoteCommits = []
                        , head = Detached ""
                        }
            in
            InColocated
                { git = Colocated.syncJjToGit baseGit jjRepo
                , jj = Just jjRepo
                , gitSawLogAfterColocate = False
                , jjRemoved = False
                }
    in
    { id = "zero-lock-in"
    , number = 12
    , act = Act4Adoption
    , title = "Zero Lock-In: The Escape Hatch"
    , subtitle = "Prove rm -rf .jj leaves your .git repository 100% intact."
    , story = "You've used jj alongside Git across your whole workflow. Make one final commit with jj, delete .jj/ completely, and verify git log still has every commit untouched."
    , gitAside = "Try jj on a real work repo tomorrow without convincing anyone first. Your .git/ directory is always standard Git."
    , initialFile = "src/main.rs"
    , setup = setup
    , steps =
        [ { id = "c12-edit"
          , title = "Make one final edit"
          , instruction = "Update the title banner in src/main.rs directly in the editor (Ctrl+S) or run sed below."
          , exampleCmd = \_ -> "sed -i 's/\"SNAKE\"/\"SNAKE!\"/' src/main.rs"
          , check = \ctx -> jjAnyCommitContains "src/main.rs" "SNAKE!" ctx.repo
          }
        , { id = "c12-commit"
          , title = "Commit with jj"
          , instruction = "Describe @ and advance to a new empty working copy in one step."
          , exampleCmd = \_ -> "jj commit -m \"feat: hype title banner\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            jjAnyCommitContains "src/main.rs" "SNAKE!" ctx.repo
                                && (col.jj
                                        |> Maybe.map (\jj -> Dict.values jj.commits |> List.any (\c -> String.contains "hype title" c.description))
                                        |> Maybe.withDefault False
                                   )

                        _ ->
                            False
          }
        , { id = "c12-remove"
          , title = "Delete .jj/ completely"
          , instruction = "Remove the .jj/ directory just like you would if you decided to stop using jj."
          , exampleCmd = \_ -> "rm -rf .jj"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jjRemoved && col.jj == Nothing

                        _ ->
                            False
          }
        , { id = "c12-verify"
          , title = "Verify Git kept everything"
          , instruction = "Run git log --oneline — your commit made with jj is safely stored inside standard .git/."
          , exampleCmd = \_ -> "git log --oneline"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jjRemoved
                                && ranPrefix "git log" ctx
                                && (Dict.values col.git.commits |> List.any (\c -> String.contains "hype title" c.message))

                        _ ->
                            False
          }
        ]
    , recapNote = "You completed all 12 chapters! .jj/ is gone and .git/ kept every single commit."
    }



-- ============================================================================
-- ROSETTA STONE
-- ============================================================================


rosettaStone : List RosettaEntry
rosettaStone =
    [ { category = "Everyday", gitCmd = "git status", jjCmd = "jj st", note = "Always snapshotted — no staging area" }
    , { category = "Everyday", gitCmd = "git log --oneline --graph --all", jjCmd = "jj log [-n N] [-p]", note = "Concise DAG by default with Change IDs" }
    , { category = "Everyday", gitCmd = "git show <rev>", jjCmd = "jj show [rev]", note = "Commit metadata plus colored diff" }
    , { category = "Everyday", gitCmd = "git add . && git commit -m \"msg\"", jjCmd = "jj commit [-m \"msg\"]", note = "Bare jj commit or jj describe opens the editor" }
    , { category = "Everyday", gitCmd = "git commit --amend", jjCmd = "jj squash (or jj describe)", note = "Edit files directly inside any commit" }
    , { category = "Everyday", gitCmd = "git checkout -- <file>", jjCmd = "jj restore [--from rev] [files]", note = "Discard edits or restore from any revision" }
    , { category = "Context", gitCmd = "git stash && git switch master", jjCmd = "jj new master", note = "Your WIP stays safely in its own commit" }
    , { category = "Context", gitCmd = "git switch <branch>", jjCmd = "jj edit <rev>", note = "No branch name required" }
    , { category = "Context", gitCmd = "git checkout HEAD~1 / HEAD@{1}", jjCmd = "jj prev / jj next [--edit]", note = "Walk up/down a linear stack effortlessly" }
    , { category = "Rewrite", gitCmd = "git rebase -i HEAD~3 (edit)", jjCmd = "jj edit <rev>", note = "Descendants auto-rebase on every edit" }
    , { category = "Rewrite", gitCmd = "git reset HEAD~1 (split)", jjCmd = "jj split [-r rev] [files]", note = "Bare jj split launches :builtin terminal TUI" }
    , { category = "Rewrite", gitCmd = "git rebase --onto new old tip", jjCmd = "jj rebase -r <rev> -d <dst>", note = "Plucks 1 commit, stitches children cleanly" }
    , { category = "Rewrite", gitCmd = "git commit --fixup + rebase -i --autosquash", jjCmd = "jj absorb", note = "Auto-routes every file fix to its owner" }
    , { category = "Rewrite", gitCmd = "git mergetool (mid-rebase)", jjCmd = "jj resolve [-r rev] [-l] [--tool]", note = "Resolve anytime — or watch conflicts vanish on rebase" }
    , { category = "Safety", gitCmd = "git reflog + reset --hard", jjCmd = "jj undo / jj op restore <op>", note = "Atomic whole-repo operation log" }
    , { category = "Remote", gitCmd = "git fetch", jjCmd = "jj git fetch", note = "Updates remote bookmarks (name@origin)" }
    , { category = "Remote", gitCmd = "git push origin feat", jjCmd = "jj git push -b feat", note = "Or `jj git push -c @-` to auto-name a PR bookmark" }
    ]
