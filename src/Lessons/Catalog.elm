module Lessons.Catalog exposing
    ( allChapters
    , chapterById
    , nextChapterAfter
    , rosettaStone
    , sandboxPresets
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
        , SandboxPreset
        , StepContext
        )


allChapters : List Chapter
allChapters =
    [ ch01FreshClone
    , ch02Interruption
    , ch03EditOlderCommit
    , ch04SplitCommit
    , ch05PluckCommit
    , ch06AbsorbFeedback
    , ch07FirstClassConflicts
    , ch08Megamerge
    , ch09TimeTravel
    , ch10Revsets
    , ch11Colocated
    , ch12BookmarksAndPush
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


ch01FreshClone : Chapter
ch01FreshClone =
    let
        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c1:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                wc =
                    Toy.mkJjCommit { changeSeed = "c1:wc", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, wc ]
                    , workingCopyId = wc.changeId
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "fresh-clone"
    , number = 1
    , act = Act1MentalModel
    , title = "A Fresh Clone"
    , subtitle = "Edit immediately — @ is already a commit."
    , story = "You just cloned pulse-api and opened config.json. Port 3000 collides with another local service — it needs to be 8080."
    , gitAside = "In Git, you'd pause right here: create a branch first, or edit on main and remember to branch later? Then stage, then commit. In jj, skip all of that."
    , initialFile = "config.json"
    , setup = setup
    , steps =
        [ { id = "c1-edit"
          , title = "Edit config.json"
          , instruction = "Change port 3000 to 8080 right in the editor (Ctrl+S to save) or in the terminal — no branch, no staging area."
          , exampleCmd = \_ -> "sed -i 's/3000/8080/' config.json"
          , check = \ctx -> jjAnyCommitContains "config.json" "8080" ctx.repo
          }
        , { id = "c1-diff"
          , title = "Inspect the diff"
          , instruction = "Your edit is already snapshotted inside commit @. Check it directly with jj diff."
          , exampleCmd = \_ -> "jj diff"
          , check = \ctx -> jjAnyCommitContains "config.json" "8080" ctx.repo && ranPrefix "jj diff" ctx
          }
        , { id = "c1-st"
          , title = "Check status"
          , instruction = "Run jj st and notice the true jj colors: cyan M, magenta Change ID, blue Commit ID."
          , exampleCmd = \_ -> "jj st"
          , check = \ctx -> jjAnyCommitContains "config.json" "8080" ctx.repo && ranAnyPrefix [ "jj st", "jj status" ] ctx
          }
        , { id = "c1-desc"
          , title = "Describe your change"
          , instruction = "Give commit @ a clear message whenever you're ready."
          , exampleCmd = \_ -> "jj describe -m \"bind port 8080\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.values jj.commits
                                |> List.any (\c -> not c.immutable && c.description /= "" && not (Jj.isCommitEmpty c jj))

                        _ ->
                            False
          }
        , { id = "c1-new"
          , title = "Start the next task"
          , instruction = "Create a fresh empty @ commit on top and keep moving."
          , exampleCmd = \_ -> "jj new"
          , check = \ctx -> jjAnyCommitContains "config.json" "8080" ctx.repo && jjWcIsEmpty ctx.repo
          }
        ]
    , recapNote = "No branch created, nothing staged, nothing stashed. Every file save snapshots straight into @."
    }


ch02Interruption : Chapter
ch02Interruption =
    let
        authWip =
            Toy.replaceLine "return token.startsWith(\"pls_\");" "return token.startsWith(\"pls_\") && token.length > 8;" Toy.authBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c2:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                feat =
                    Toy.mkJjCommit { changeSeed = "c2:feat", parents = [ c0.changeId ], description = "WIP: strengthen token validation", files = Dict.insert "auth.ts" authWip Toy.baseFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, feat ]
                    , workingCopyId = feat.changeId
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "the-interruption"
    , number = 2
    , act = Act1MentalModel
    , title = "The Interruption"
    , subtitle = "Urgent hotfix on main with zero stashing."
    , story = "You're halfway through strengthening auth.ts when prod pings: config.json needs timeoutMs lowered to 1000 immediately on top of main."
    , gitAside = "In Git, switching to main would fail with a dirty tree — forcing git stash, switch, fix, commit, switch back, and stash pop."
    , initialFile = "auth.ts"
    , setup = setup
    , steps =
        [ { id = "c2-new-main"
          , title = "Jump straight off main"
          , instruction = "Start a brand new commit directly on top of main. Your WIP auth.ts commit stays safely right where it is."
          , exampleCmd = \_ -> "jj new main"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "main" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits |> List.any (\c -> not c.immutable && List.member mainId c.parents && not (String.startsWith "WIP:" c.description))

                        _ ->
                            False
          }
        , { id = "c2-fix"
          , title = "Apply the hotfix"
          , instruction = "Lower timeoutMs from 5000 to 1000 in config.json (edit directly + Ctrl+S, or run sed below)."
          , exampleCmd = \_ -> "sed -i 's/5000/1000/' config.json"
          , check = \ctx -> jjAnyCommitContains "config.json" "1000" ctx.repo
          }
        , { id = "c2-desc"
          , title = "Describe the hotfix"
          , instruction = "Label this commit so it's clear in jj log."
          , exampleCmd = \_ -> "jj describe -m \"hotfix: lower timeout\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.values jj.commits
                                |> List.any
                                    (\c ->
                                        c.description /= ""
                                            && not (String.startsWith "WIP:" c.description)
                                            && not c.immutable
                                            && (case Dict.get "config.json" c.files of
                                                    Just (Clean t) ->
                                                        String.contains "1000" t

                                                    _ ->
                                                        False
                                               )
                                    )

                        _ ->
                            False
          }
        , { id = "c2-back"
          , title = "Hop right back to your WIP"
          , instruction = "Use jj edit to move @ directly back to your auth.ts feature commit. Notice you only need the bold highlighted prefix of the Change ID (often a single letter!) — unlike Git's longer SHAs."
          , exampleCmd = \repo -> "jj edit " ++ jjCommitIdByDesc "WIP:" repo
          , check = \ctx -> jjWcMatchesDesc "WIP:" ctx.repo
          }
        ]
    , recapNote = "You didn't run git stash, and you didn't invent a throwaway branch name."
    }


ch03EditOlderCommit : Chapter
ch03EditOlderCommit =
    let
        authBuggy =
            Toy.authBase ++ "\n\nexport function isAdmin(token: string): boolean {\n  return token.startsWith(\"admn_\");\n}"

        apiAdd =
            Toy.apiBase ++ "\nexport function ping(): string { return \"pong\"; }"

        utilsAdd =
            Toy.utilsBase ++ "\nexport const VERSION = \"1.1\";"

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c3:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                a =
                    Toy.mkJjCommit { changeSeed = "c3:a", parents = [ c0.changeId ], description = "A: add isAdmin check", files = Dict.insert "auth.ts" authBuggy Toy.baseFiles, immutable = False, timestamp = 2 }

                b =
                    Toy.mkJjCommit { changeSeed = "c3:b", parents = [ a.changeId ], description = "B: add ping endpoint", files = Dict.insert "auth.ts" authBuggy Toy.baseFiles |> Dict.insert "api.ts" apiAdd, immutable = False, timestamp = 3 }

                c =
                    Toy.mkJjCommit { changeSeed = "c3:c", parents = [ b.changeId ], description = "C: bump VERSION", files = Dict.insert "auth.ts" authBuggy Toy.baseFiles |> Dict.insert "api.ts" apiAdd |> Dict.insert "utils.ts" utilsAdd, immutable = False, timestamp = 4 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, a, b, c ]
                    , workingCopyId = c.changeId
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "edit-older-commit"
    , number = 3
    , act = Act1MentalModel
    , title = "Fixing an Older Commit"
    , subtitle = "Edit commit A directly — B and C auto-rebase."
    , story = "You built a 3-commit stack (A → B → C). While testing C, you notice commit A has a typo in auth.ts: isAdmin checks for \"admn_\" instead of \"admin_\"."
    , gitAside = "In Git, you'd run git rebase -i main, mark A as edit, amend, and rebase --continue."
    , initialFile = "auth.ts"
    , setup = setup
    , steps =
        [ { id = "c3-edit-a"
          , title = "Jump straight into commit A"
          , instruction = "Point @ directly at commit A with jj edit."
          , exampleCmd = \repo -> "jj edit " ++ jjCommitIdByDesc "A:" repo
          , check = \ctx -> jjWcMatchesDesc "A:" ctx.repo
          }
        , { id = "c3-fix"
          , title = "Fix the typo in auth.ts"
          , instruction = "Replace admn_ with admin_. Watch jj automatically rebase commits B and C on top!"
          , exampleCmd = \_ -> "sed -i 's/admn_/admin_/' auth.ts"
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
                                                    && (case Dict.get "auth.ts" c.files of
                                                            Just (Clean txt) ->
                                                                String.contains "admin_" txt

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
          , check = \ctx -> jjAnyCommitContains "auth.ts" "admin_" ctx.repo && ranPrefix "jj log" ctx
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
                |> Dict.insert "config.json" (Toy.replaceLine "\"port\": 3000" "\"port\": 8080" Toy.configBase)
                |> Dict.insert "utils.ts" (Toy.replaceLine "return `[${level}] ${msg}`;" "return `[pulse:${level}] ${msg}`;" Toy.utilsBase)

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c4:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                mixed =
                    Toy.mkJjCommit { changeSeed = "c4:mixed", parents = [ c0.changeId ], description = "Update port and logger prefix", files = bothFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, mixed ]
                    , workingCopyId = mixed.changeId
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "split-commit"
    , number = 4
    , act = Act2Rewriting
    , title = "Splitting a Tangled Commit"
    , subtitle = "Separate unrelated changes without git reset."
    , story = "Oops — one commit mixes a config.json port bump with a utils.ts logger prefix change. Let's split them into two clean atomic commits."
    , gitAside = "In Git, splitting HEAD means uncommitting with git reset HEAD~1 and carefully re-staging each piece."
    , initialFile = "config.json"
    , setup = setup
    , steps =
        [ { id = "c4-st"
          , title = "See what's tangled in @"
          , instruction = "Run jj st to see both modified files inside @."
          , exampleCmd = \_ -> "jj st"
          , check = \ctx -> ranAnyPrefix [ "jj st", "jj status" ] ctx
          }
        , { id = "c4-split"
          , title = "Split config.json into its own commit"
          , instruction = "Pass config.json to jj split — utils.ts stays neatly in the second commit (or run bare jj split for the in-terminal :builtin TUI)."
          , exampleCmd = \_ -> "jj split config.json -m \"bump port to 8080\""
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
            Toy.replaceLine "- GET /metrics" "- GET /metrics\n- GET /ready" Toy.readmeBase

        c1Files =
            Dict.insert "config.json" (Toy.replaceLine "\"port\": 3000" "\"port\": 8080" Toy.configBase) Toy.baseFiles

        c2Files =
            Dict.insert "utils.ts" (Toy.replaceLine "return `${ms}ms`;" "return `${ms} ms`;" Toy.utilsBase) c1Files

        c3Files =
            Dict.insert "api.ts" (Toy.replaceLine "return \"ok\";" "return \"ok!\";" Toy.apiBase) c2Files

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c5:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                m1 =
                    Toy.mkJjCommit { changeSeed = "c5:main1", parents = [ c0.changeId ], description = "docs: list /ready endpoint", files = Dict.insert "README.md" mainUpdate Toy.baseFiles, immutable = True, timestamp = 2 }

                a =
                    Toy.mkJjCommit { changeSeed = "c5:a", parents = [ c0.changeId ], description = "Bump port to 8080", files = c1Files, immutable = False, timestamp = 3 }

                b =
                    Toy.mkJjCommit { changeSeed = "c5:b", parents = [ a.changeId ], description = "Add space in formatMs", files = c2Files, immutable = False, timestamp = 4 }

                c =
                    Toy.mkJjCommit { changeSeed = "c5:c", parents = [ b.changeId ], description = "Add exclamation to health", files = c3Files, immutable = False, timestamp = 5 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, m1, a, b, c ]
                    , workingCopyId = c.changeId
                    , bookmarks = [ ( "main", m1.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", m1.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "pluck-commit"
    , number = 5
    , act = Act2Rewriting
    , title = "Plucking a Single Commit"
    , subtitle = "Move one commit (-r) and watch its children stitch cleanly."
    , story = "A teammate asks to land just the middle commit \"Add space in formatMs\" directly on top of main — without bringing \"Bump port\" along."
    , gitAside = "In Git, that means 3-argument git rebase --onto or duplicating the commit with git cherry-pick."
    , initialFile = "utils.ts"
    , setup = setup
    , steps =
        [ { id = "c5-log"
          , title = "Check the stack in jj log"
          , instruction = "Spot the Change ID of \"Add space in formatMs\" sitting between A and C."
          , exampleCmd = \_ -> "jj log"
          , check = \ctx -> ranPrefix "jj log" ctx
          }
        , { id = "c5-rebase"
          , title = "Pluck the middle commit onto main"
          , instruction = "Use -r (single revision) to move only that commit onto main. Its child stitches onto \"Bump port\" automatically!"
          , exampleCmd = \repo -> "jj rebase -r " ++ jjCommitIdByDesc "formatMs" repo ++ " -d main"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "main" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits
                                |> List.any (\c -> String.contains "formatMs" c.description && List.member mainId c.parents)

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
            Dict.insert "auth.ts" (Toy.replaceLine "return token.startsWith(\"pls_\");" "return token.startsWith(\"pk_\");" Toy.authBase) Toy.baseFiles

        s2 =
            Dict.insert "api.ts" (Toy.replaceLine "return \"ok\";" "return \"alive\";" Toy.apiBase) s1

        s3 =
            Dict.insert "utils.ts" (Toy.replaceLine "return `${ms}ms`;" "return `${ms} ms`;" Toy.utilsBase) s2

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c6:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                c1 =
                    Toy.mkJjCommit { changeSeed = "c6:auth", parents = [ c0.changeId ], description = "feat: update token prefix", files = s1, immutable = False, timestamp = 2 }

                c2 =
                    Toy.mkJjCommit { changeSeed = "c6:api", parents = [ c1.changeId ], description = "feat: update health status", files = s2, immutable = False, timestamp = 3 }

                c3 =
                    Toy.mkJjCommit { changeSeed = "c6:utils", parents = [ c2.changeId ], description = "feat: format durations", files = s3, immutable = False, timestamp = 4 }

                wc =
                    Toy.mkJjCommit { changeSeed = "c6:wc", parents = [ c3.changeId ], description = "", files = s3, immutable = False, timestamp = 5 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, c1, c2, c3, wc ]
                    , workingCopyId = wc.changeId
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "absorb-feedback"
    , number = 6
    , act = Act2Rewriting
    , title = "Absorbing PR Feedback"
    , subtitle = "One command routes every review fix to the right commit."
    , story = "A reviewer left 3 comments across your 3-commit stack: one in auth.ts, one in api.ts, and one in utils.ts."
    , gitAside = "In Git, you'd hunt down 3 SHAs, make 3 git commit --fixup commits, then run git rebase -i --autosquash."
    , initialFile = "auth.ts"
    , setup = setup
    , steps =
        [ { id = "c6-auth"
          , title = "Fix review comment 1 (auth.ts)"
          , instruction = "Change guest to anonymous right here in @."
          , exampleCmd = \_ -> "sed -i 's/guest/anonymous/' auth.ts"
          , check = \ctx -> jjAnyCommitContains "auth.ts" "anonymous" ctx.repo
          }
        , { id = "c6-api"
          , title = "Fix review comment 2 (api.ts)"
          , instruction = "Shorten \"401 unauthorized\" to \"unauthorized\"."
          , exampleCmd = \_ -> "sed -i 's/401 unauthorized/unauthorized/' api.ts"
          , check = \ctx -> jjAnyCommitContains "api.ts" "\"unauthorized\"" ctx.repo
          }
        , { id = "c6-utils"
          , title = "Fix review comment 3 (utils.ts)"
          , instruction = "Uppercase the log level in utils.ts."
          , exampleCmd = \_ -> "sed -i 's/${level}/${level.toUpperCase()}/' utils.ts"
          , check = \ctx -> jjAnyCommitContains "utils.ts" "toUpperCase" ctx.repo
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
                            has "token prefix" "auth.ts" "anonymous"
                                && has "health status" "api.ts" "\"unauthorized\""
                                && has "format durations" "utils.ts" "toUpperCase"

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
            Toy.replaceLine "\"port\": 3000" "\"port\": 4000" Toy.configBase

        featConfig =
            Toy.replaceLine "\"port\": 3000" "\"port\": 9000" Toy.configBase

        feat2Api =
            Toy.replaceLine "return \"ok\";" "return \"v2-ok\";" Toy.apiBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c7:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                m1 =
                    Toy.mkJjCommit { changeSeed = "c7:main", parents = [ c0.changeId ], description = "main: set port 4000", files = Dict.insert "config.json" mainConfig Toy.baseFiles, immutable = True, timestamp = 2 }

                f1 =
                    Toy.mkJjCommit { changeSeed = "c7:f1", parents = [ c0.changeId ], description = "feat 1: set port 9000", files = Dict.insert "config.json" featConfig Toy.baseFiles, immutable = False, timestamp = 3 }

                f2 =
                    Toy.mkJjCommit { changeSeed = "c7:f2", parents = [ f1.changeId ], description = "feat 2: v2 health", files = Dict.insert "config.json" featConfig Toy.baseFiles |> Dict.insert "api.ts" feat2Api, immutable = False, timestamp = 4 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, m1, f1, f2 ]
                    , workingCopyId = f2.changeId
                    , bookmarks = [ ( "main", m1.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", m1.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "first-class-conflicts"
    , number = 7
    , act = Act3Superpowers
    , title = "First-Class Conflicts"
    , subtitle = "Rebases never fail — resolve conflicts on your own schedule."
    , story = "Both main (port 4000) and feat 1 (port 9000) edited config.json. Let's rebase the feat stack onto main and see what happens."
    , gitAside = "In Git, a conflict halts rebase in detached HEAD limbo until you resolve or abort right now."
    , initialFile = "config.json"
    , setup = setup
    , steps =
        [ { id = "c7-rebase"
          , title = "Rebase the conflicted stack"
          , instruction = "Notice jj succeeds immediately! The conflict is simply stored inside feat 1 (and propagated to feat 2)."
          , exampleCmd = \repo -> "jj rebase -s " ++ jjCommitIdByDesc "feat 1:" repo ++ " -d main"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "main" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Dict.values jj.commits
                                |> List.any (\c -> String.startsWith "feat 1:" c.description && List.member mainId c.parents)

                        _ ->
                            False
          }
        , { id = "c7-switch"
          , title = "Switch away while still conflicted"
          , instruction = "Prove you aren't trapped: jump cleanly onto main with jj new main."
          , exampleCmd = \_ -> "jj new main"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            let
                                mainId =
                                    Dict.get "main" jj.bookmarks |> Maybe.withDefault ""
                            in
                            Jj.workingCopyCommit jj
                                |> Maybe.map (\wc -> List.member mainId wc.parents && not (String.startsWith "feat 1:" wc.description))
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c7-return"
          , title = "Return to feat 1"
          , instruction = "Now jump back to the conflicted commit whenever you're ready."
          , exampleCmd = \repo -> "jj edit " ++ jjCommitIdByDesc "feat 1:" repo
          , check = \ctx -> jjWcMatchesDesc "feat 1:" ctx.repo
          }
        , { id = "c7-resolve"
          , title = "Resolve once — feat 2 clears automatically"
          , instruction = "Edit config.json directly in the editor (Ctrl+S to save) and set clean port 9090, or run the command below."
          , exampleCmd = \_ -> "echo '{\"service\": \"pulse-api\", \"port\": 9090, \"timeoutMs\": 5000}' > config.json"
          , check = \ctx -> jjHasNoConflicts ctx.repo && jjAnyCommitContains "config.json" "9090" ctx.repo
          }
        ]
    , recapNote = "Conflicts are just data inside commits. Resolve once in feat 1 and every descendant clears automatically."
    }


ch08Megamerge : Chapter
ch08Megamerge =
    let
        authNew =
            Toy.replaceLine "\"guest\"" "\"viewer\"" Toy.authBase

        apiNew =
            Toy.replaceLine "return \"ok\";" "return \"ok-metrics\";" Toy.apiBase

        utilsNew =
            Toy.replaceLine "return `${ms}ms`;" "return `${ms}ms (fast)`;" Toy.utilsBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c8:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                fAuth =
                    Toy.mkJjCommit { changeSeed = "c8:auth", parents = [ c0.changeId ], description = "feat-auth: viewer role", files = Dict.insert "auth.ts" authNew Toy.baseFiles, immutable = False, timestamp = 2 }

                fApi =
                    Toy.mkJjCommit { changeSeed = "c8:api", parents = [ c0.changeId ], description = "feat-api: ok-metrics", files = Dict.insert "api.ts" apiNew Toy.baseFiles, immutable = False, timestamp = 3 }

                fUtils =
                    Toy.mkJjCommit { changeSeed = "c8:utils", parents = [ c0.changeId ], description = "feat-utils: fast suffix", files = Dict.insert "utils.ts" utilsNew Toy.baseFiles, immutable = False, timestamp = 4 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, fAuth, fApi, fUtils ]
                    , workingCopyId = fAuth.changeId
                    , bookmarks =
                        [ ( "main", c0.changeId )
                        , ( "auth", fAuth.changeId )
                        , ( "api", fApi.changeId )
                        , ( "utils", fUtils.changeId )
                        ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                    , remoteUpstream = Nothing
                    }
                )
    in
    { id = "megamerge"
    , number = 8
    , act = Act3Superpowers
    , title = "The Megamerge"
    , subtitle = "Test 3 independent PRs together without tangling them."
    , story = "You have three independent features (auth, api, utils) branched off main. Combine them temporarily in @ so you can run & test all three together."
    , gitAside = "In Git, octopus merges are painful to rewrite through. In jj, disposable megamerges are a daily superpower."
    , initialFile = "auth.ts"
    , setup = setup
    , steps =
        [ { id = "c8-mega"
          , title = "Create a 3-parent megamerge"
          , instruction = "Pass all three bookmarks to jj new. Now auth.ts, api.ts, and utils.ts all reflect your in-flight features together."
          , exampleCmd = \_ -> "jj new auth api utils"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.values jj.commits |> List.any (\c -> List.length c.parents >= 3)

                        _ ->
                            False
          }
        , { id = "c8-tweak"
          , title = "Tweak auth.ts in the combined tree"
          , instruction = "Rename viewer to member-viewer while testing all 3 features together."
          , exampleCmd = \_ -> "sed -i 's/viewer/member-viewer/' auth.ts"
          , check = \ctx -> jjAnyCommitContains "auth.ts" "member-viewer" ctx.repo
          }
        , { id = "c8-squash"
          , title = "Route the tweak back into auth"
          , instruction = "Squash your change straight back into the auth branch — keeping api and utils completely separate."
          , exampleCmd = \_ -> "jj squash --into auth"
          , check =
                \ctx ->
                    case ctx.repo of
                        InJj jj ->
                            Dict.get "auth" jj.bookmarks
                                |> Maybe.andThen (\id -> Dict.get id jj.commits)
                                |> Maybe.andThen (\c -> Dict.get "auth.ts" c.files)
                                |> Maybe.map
                                    (\st ->
                                        case st of
                                            Clean txt ->
                                                String.contains "member-viewer" txt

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
            Dict.insert "api.ts" (Toy.replaceLine "return \"ok\";" "return \"precious\";" Toy.apiBase) Toy.baseFiles

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c9:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                precious =
                    Toy.mkJjCommit { changeSeed = "c9:precious", parents = [ c0.changeId ], description = "Important feature work", files = featFiles, immutable = False, timestamp = 2 }
            in
            InJj
                (Toy.mkJjRepo
                    { commits = [ c0, precious ]
                    , workingCopyId = precious.changeId
                    , bookmarks = [ ( "main", c0.changeId ), ( "feat", precious.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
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
    , initialFile = "api.ts"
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
                                && jjAnyCommitContains "api.ts" "precious" ctx.repo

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
            Dict.insert "config.json"
                (Conflict
                    { base = Toy.configBase
                    , left = Toy.replaceLine "\"port\": 3000" "\"port\": 4000" Toy.configBase
                    , right = Toy.replaceLine "\"port\": 3000" "\"port\": 9000" Toy.configBase
                    , leftLabel = "main"
                    , rightLabel = "exp"
                    }
                )
                (Dict.map (\_ v -> Clean v) Toy.baseFiles)

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c10:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                realWork =
                    Toy.mkJjCommit
                        { changeSeed = "c10:real"
                        , parents = [ c0.changeId ]
                        , description = "feat: add health banner"
                        , files = Dict.insert "api.ts" (Toy.replaceLine "return \"ok\";" "return \"ok (v2)\";" Toy.apiBase) Toy.baseFiles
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
                    , bookmarks = [ ( "main", c0.changeId ) ]
                    , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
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
    , initialFile = "api.ts"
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
                            List.isEmpty emptyNonWc && jjAnyCommitContains "api.ts" "ok (v2)" ctx.repo

                        _ ->
                            False
          }
        ]
    , recapNote = "Revsets compose everywhere (-r): &, |, ~, .., ::, mutable(), empty(), conflicts(), description(), file()."
    }



-- ============================================================================
-- ACT IV — ADOPTING JJ TOMORROW
-- ============================================================================


ch11Colocated : Chapter
ch11Colocated =
    let
        setup () =
            let
                c0 =
                    Toy.mkGitCommit "c11:base" [] "Initial pulse-api" Toy.baseFiles 1

                c1 =
                    Toy.mkGitCommit "c11:c1" [ c0.id ] "Add auth helper" (Dict.insert "auth.ts" (Toy.authBase ++ "\n// ready") Toy.baseFiles) 2
            in
            InColocated
                { git =
                    Toy.mkGitRepo
                        { commits = [ c0, c1 ]
                        , branches = [ ( "main", c1.id ) ]
                        , remoteBranches = [ ( "origin/main", c0.id ) ]
                        , remoteCommits = []
                        , head = Attached "main"
                        }
                , jj = Nothing
                , gitSawLogAfterColocate = False
                , jjRemoved = False
                }
    in
    { id = "colocated-repos"
    , number = 11
    , act = Act4Adoption
    , title = "Colocated Repos"
    , subtitle = "Adopt jj inside any existing Git repo with zero risk."
    , story = "You're inside an ordinary Git repository (only .git/ exists). Layer jj right on top, commit with jj, and prove Git sees it instantly."
    , gitAside = "Your teammates don't have to switch — and removing .jj/ always leaves a 100% clean standard Git repo behind."
    , initialFile = "api.ts"
    , setup = setup
    , steps =
        [ { id = "c11-init"
          , title = "Initialize colocated mode"
          , instruction = "Create .jj/ right alongside .git/."
          , exampleCmd = \_ -> "jj git init --colocate"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj /= Nothing

                        _ ->
                            False
          }
        , { id = "c11-edit"
          , title = "Make a small edit"
          , instruction = "Update api.ts's health check string."
          , exampleCmd = \_ -> "sed -i 's/\"ok\"/\"colocated-ok\"/' api.ts"
          , check = \ctx -> jjAnyCommitContains "api.ts" "colocated-ok" ctx.repo
          }
        , { id = "c11-commit"
          , title = "Commit using jj"
          , instruction = "Describe @ and advance to a new empty working copy in one step."
          , exampleCmd = \_ -> "jj commit -m \"feat: colocated check\""
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            jjAnyCommitContains "api.ts" "colocated-ok" ctx.repo
                                && (col.jj
                                        |> Maybe.map (\jj -> Dict.values jj.commits |> List.any (\c -> String.contains "colocated" c.description))
                                        |> Maybe.withDefault False
                                   )

                        _ ->
                            False
          }
        , { id = "c11-gitlog"
          , title = "Verify Git sees your jj commit"
          , instruction = "Run git log --oneline in the exact same terminal."
          , exampleCmd = \_ -> "git log --oneline"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.gitSawLogAfterColocate

                        _ ->
                            False
          }
        ]
    , recapNote = "You can try jj on a real Git repo today. If you change your mind, rm -rf .jj reverts cleanly."
    }


ch12BookmarksAndPush : Chapter
ch12BookmarksAndPush =
    let
        upstreamReadme =
            Toy.readmeBase ++ "\n\n## Rate Limits\nDefault 100 req/min."

        featConfig =
            Toy.replaceLine "\"rateLimit\": 100" "\"rateLimit\": 250" Toy.configBase

        setup () =
            let
                c0 =
                    Toy.mkJjCommit { changeSeed = "c12:base", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                upstreamMain =
                    Toy.mkJjCommit { changeSeed = "c12:upstream", parents = [ c0.changeId ], description = "docs: document rate limits", files = Dict.insert "README.md" upstreamReadme Toy.baseFiles, immutable = True, timestamp = 2 }

                localWork =
                    Toy.mkJjCommit { changeSeed = "c12:local", parents = [ c0.changeId ], description = "feat: raise rate limit to 250", files = Dict.insert "config.json" featConfig Toy.baseFiles, immutable = False, timestamp = 3 }

                wc =
                    Toy.mkJjCommit { changeSeed = "c12:wc", parents = [ localWork.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 4 }

                wcClean =
                    { wc | files = localWork.files }

                jjRepo =
                    Toy.mkJjRepo
                        { commits = [ c0, localWork, wcClean ]
                        , workingCopyId = wcClean.changeId
                        , bookmarks = [ ( "main", c0.changeId ) ]
                        , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                        , remoteUpstream =
                            Just
                                { newCommits = [ upstreamMain ]
                                , updatedRemoteBookmarks = Dict.singleton "main@origin" upstreamMain.changeId
                                }
                        }

                baseGit =
                    Toy.mkGitRepo
                        { commits = [ Toy.mkGitCommit "c12:g0" [] "Initial pulse-api" Toy.baseFiles 1 ]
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
    , number = 12
    , act = Act4Adoption
    , title = "Bookmarks, Fetch & Push"
    , subtitle = "Ship clean PRs to GitHub/GitLab teammates."
    , story = "Your rate-limit commit is ready to share, and a teammate just pushed a docs update to origin. Fetch, rebase, attach a bookmark, and push."
    , gitAside = "#1 Git-user gotcha: jj bookmarks do NOT auto-advance like Git branches. You move them explicitly (or let jj git push -c @- auto-name one)."
    , initialFile = "config.json"
    , setup = setup
    , steps =
        [ { id = "c12-fetch"
          , title = "Fetch upstream updates"
          , instruction = "Pull new commits into main@origin with jj git fetch."
          , exampleCmd = \_ -> "jj git fetch"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj |> Maybe.map (\jj -> jj.remoteUpstream == Nothing) |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c12-rebase"
          , title = "Rebase onto main@origin"
          , instruction = "Move your rate-limit commit cleanly on top of the fetched main@origin."
          , exampleCmd = \_ -> "jj rebase -s @- -d main@origin"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            case col.jj of
                                Just jj ->
                                    let
                                        remoteMain =
                                            Dict.get "main@origin" jj.remoteBookmarks |> Maybe.withDefault ""
                                    in
                                    Dict.values jj.commits
                                        |> List.any (\c -> String.contains "rate limit" c.description && List.member remoteMain c.parents)

                                Nothing ->
                                    False

                        _ ->
                            False
          }
        , { id = "c12-bookmark"
          , title = "Attach a bookmark"
          , instruction = "Name @- with feat/rate so origin knows what branch to create."
          , exampleCmd = \_ -> "jj bookmark create feat/rate -r @-"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj
                                |> Maybe.map (\jj -> Dict.size jj.bookmarks > 1 || (Dict.keys jj.remoteBookmarks |> List.any (\k -> k /= "main@origin")))
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        , { id = "c12-push"
          , title = "Push to origin"
          , instruction = "Push feat/rate to your simulated remote."
          , exampleCmd = \_ -> "jj git push -b feat/rate"
          , check =
                \ctx ->
                    case ctx.repo of
                        InColocated col ->
                            col.jj
                                |> Maybe.map (\jj -> Dict.keys jj.remoteBookmarks |> List.any (\k -> k /= "main@origin"))
                                |> Maybe.withDefault False

                        _ ->
                            False
          }
        ]
    , recapNote = "You completed all 12 chapters! Jump into the Sandbox anytime to experiment freely."
    }



-- ============================================================================
-- SANDBOX PRESETS
-- ============================================================================


sandboxPresets : List SandboxPreset
sandboxPresets =
    [ { id = "sandbox-jj-stack"
      , title = "Stacked PRs (jj)"
      , modeLabel = "jj"
      , description = "3-commit stack off main — edit, split, rebase, and absorb freely."
      , initialFile = "config.json"
      , setup =
            \() ->
                let
                    c0 =
                        Toy.mkJjCommit { changeSeed = "sb1:0", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                    c1 =
                        Toy.mkJjCommit { changeSeed = "sb1:1", parents = [ c0.changeId ], description = "feat: port 8080", files = Dict.insert "config.json" (Toy.replaceLine "3000" "8080" Toy.configBase) Toy.baseFiles, immutable = False, timestamp = 2 }

                    c2 =
                        Toy.mkJjCommit { changeSeed = "sb1:2", parents = [ c1.changeId ], description = "feat: health v2", files = Dict.insert "config.json" (Toy.replaceLine "3000" "8080" Toy.configBase) Toy.baseFiles |> Dict.insert "api.ts" (Toy.replaceLine "\"ok\"" "\"ok-v2\"" Toy.apiBase), immutable = False, timestamp = 3 }

                    wc =
                        Toy.mkJjCommit { changeSeed = "sb1:wc", parents = [ c2.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 4 }

                    wcClean =
                        { wc | files = c2.files }
                in
                InJj
                    (Toy.mkJjRepo
                        { commits = [ c0, c1, c2, wcClean ]
                        , workingCopyId = wcClean.changeId
                        , bookmarks = [ ( "main", c0.changeId ) ]
                        , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                        , remoteUpstream = Nothing
                        }
                    )
      }
    , { id = "sandbox-conflict"
      , title = "Conflict & Megamerge Lab"
      , modeLabel = "jj"
      , description = "Diverging branches ready for rebasing, first-class conflicts, and megamerges."
      , initialFile = "config.json"
      , setup =
            \() ->
                let
                    c0 =
                        Toy.mkJjCommit { changeSeed = "sb2:0", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                    m1 =
                        Toy.mkJjCommit { changeSeed = "sb2:m", parents = [ c0.changeId ], description = "main: timeout 2000", files = Dict.insert "config.json" (Toy.replaceLine "5000" "2000" Toy.configBase) Toy.baseFiles, immutable = True, timestamp = 2 }

                    fa =
                        Toy.mkJjCommit { changeSeed = "sb2:a", parents = [ c0.changeId ], description = "feat-a: timeout 9000", files = Dict.insert "config.json" (Toy.replaceLine "5000" "9000" Toy.configBase) Toy.baseFiles, immutable = False, timestamp = 3 }

                    fb =
                        Toy.mkJjCommit { changeSeed = "sb2:b", parents = [ c0.changeId ], description = "feat-b: health endpoint", files = Dict.insert "api.ts" (Toy.replaceLine "\"ok\"" "\"alive\"" Toy.apiBase) Toy.baseFiles, immutable = False, timestamp = 4 }
                in
                InJj
                    (Toy.mkJjRepo
                        { commits = [ c0, m1, fa, fb ]
                        , workingCopyId = fa.changeId
                        , bookmarks = [ ( "main", m1.changeId ), ( "feat-a", fa.changeId ), ( "feat-b", fb.changeId ) ]
                        , remoteBookmarks = [ ( "main@origin", m1.changeId ) ]
                        , remoteUpstream = Nothing
                        }
                    )
      }
    , { id = "sandbox-colocated"
      , title = "Colocated Git + jj"
      , modeLabel = "jj+git"
      , description = "Run both jj and git side by side on the exact same repository."
      , initialFile = "api.ts"
      , setup =
            \() ->
                let
                    c0 =
                        Toy.mkJjCommit { changeSeed = "sb3:0", parents = [], description = "Initial pulse-api", files = Toy.baseFiles, immutable = True, timestamp = 1 }

                    wc =
                        Toy.mkJjCommit { changeSeed = "sb3:wc", parents = [ c0.changeId ], description = "", files = Toy.baseFiles, immutable = False, timestamp = 2 }

                    jjRepo =
                        Toy.mkJjRepo
                            { commits = [ c0, wc ]
                            , workingCopyId = wc.changeId
                            , bookmarks = [ ( "main", c0.changeId ) ]
                            , remoteBookmarks = [ ( "main@origin", c0.changeId ) ]
                            , remoteUpstream = Nothing
                            }

                    baseGit =
                        Toy.mkGitRepo
                            { commits = [ Toy.mkGitCommit "sb3:g0" [] "Initial pulse-api" Toy.baseFiles 1 ]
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
      }
    , { id = "sandbox-git"
      , title = "Classic Git Repo"
      , modeLabel = "git"
      , description = "Free play with Git staging, stash, branches, rebase, and cherry-pick."
      , initialFile = "config.json"
      , setup =
            \() ->
                let
                    c0 =
                        Toy.mkGitCommit "sb4:0" [] "Initial pulse-api" Toy.baseFiles 1

                    c1 =
                        Toy.mkGitCommit "sb4:1" [ c0.id ] "feat: bump port" (Dict.insert "config.json" (Toy.replaceLine "3000" "8080" Toy.configBase) Toy.baseFiles) 2
                in
                InGit
                    (Toy.mkGitRepo
                        { commits = [ c0, c1 ]
                        , branches = [ ( "main", c0.id ), ( "feat", c1.id ) ]
                        , remoteBranches = [ ( "origin/main", c0.id ) ]
                        , remoteCommits = []
                        , head = Attached "feat"
                        }
                    )
      }
    ]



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
    , { category = "Context", gitCmd = "git stash && git switch main", jjCmd = "jj new main", note = "Your WIP stays safely in its own commit" }
    , { category = "Context", gitCmd = "git switch <branch>", jjCmd = "jj edit <rev>", note = "No branch name required" }
    , { category = "Context", gitCmd = "git checkout HEAD~1 / HEAD@{1}", jjCmd = "jj prev / jj next [--edit]", note = "Walk up/down a linear stack effortlessly" }
    , { category = "Rewrite", gitCmd = "git rebase -i HEAD~3 (edit)", jjCmd = "jj edit <rev>", note = "Descendants auto-rebase on every edit" }
    , { category = "Rewrite", gitCmd = "git reset HEAD~1 (split)", jjCmd = "jj split [-r rev] [files]", note = "Bare jj split launches :builtin terminal TUI" }
    , { category = "Rewrite", gitCmd = "git rebase --onto new old tip", jjCmd = "jj rebase -r <rev> -d <dst>", note = "Plucks 1 commit, stitches children cleanly" }
    , { category = "Rewrite", gitCmd = "git commit --fixup + rebase -i --autosquash", jjCmd = "jj absorb", note = "Auto-routes every file fix to its owner" }
    , { category = "Safety", gitCmd = "git reflog + reset --hard", jjCmd = "jj undo / jj op restore <op>", note = "Atomic whole-repo operation log" }
    , { category = "Remote", gitCmd = "git fetch", jjCmd = "jj git fetch", note = "Updates remote bookmarks (name@origin)" }
    , { category = "Remote", gitCmd = "git push origin feat", jjCmd = "jj git push -b feat", note = "Or `jj git push -c @-` to auto-name a PR bookmark" }
    ]
