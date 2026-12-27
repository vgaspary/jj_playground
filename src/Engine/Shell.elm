module Engine.Shell exposing
    ( RepoState(..)
    , autocomplete
    , currentFileNames
    , currentFileTree
    , editFileInState
    , executeLine
    , repoModeOf
    , tokenize
    )

import Dict
import Engine.Colocated as Colocated exposing (ColocatedRepo)
import Engine.Git as Git exposing (GitRepo)
import Engine.Jj as Jj exposing (JjRepo)
import Engine.Types
    exposing
        ( AnsiColor(..)
        , CommandResult
        , FileState(..)
        , FileTree
        , RepoMode(..)
        , UiAction(..)
        , ansi
        , bold
        , dim
        , emptyResult
        , errorLines
        , plain
        , resultWithLines
        )
import Set


type RepoState
    = InGit GitRepo
    | InJj JjRepo
    | InColocated ColocatedRepo


repoModeOf : RepoState -> RepoMode
repoModeOf state =
    case state of
        InGit _ ->
            GitMode

        InJj _ ->
            JjMode

        InColocated _ ->
            ColocatedMode


currentFileTree : RepoState -> FileTree
currentFileTree state =
    case state of
        InGit git ->
            git.workingTree

        InJj jj ->
            Jj.workingCopyCommit jj |> Maybe.map .files |> Maybe.withDefault Dict.empty

        InColocated col ->
            case col.jj of
                Just jj ->
                    Jj.workingCopyCommit jj |> Maybe.map .files |> Maybe.withDefault Dict.empty

                Nothing ->
                    col.git.workingTree


currentFileNames : RepoState -> List String
currentFileNames state =
    currentFileTree state |> Dict.keys |> List.sort


editFileInState : String -> String -> RepoState -> ( RepoState, List String )
editFileInState path content state =
    case state of
        InGit git ->
            ( InGit (Git.editWorkingFile path content git), [] )

        InJj jj ->
            let
                ( nextJj, rebased ) =
                    Jj.editWorkingFile path content jj

                notes =
                    if rebased > 0 then
                        [ "Auto-rebased " ++ String.fromInt rebased ++ " descendant commit(s)!" ]

                    else
                        []
            in
            ( InJj nextJj, notes )

        InColocated col ->
            case col.jj of
                Just jj ->
                    let
                        ( nextJj, rebased ) =
                            Jj.editWorkingFile path content jj

                        nextGit =
                            Colocated.syncJjToGit col.git nextJj

                        notes =
                            if rebased > 0 then
                                [ "Auto-rebased " ++ String.fromInt rebased ++ " descendant commit(s)!" ]

                            else
                                []
                    in
                    ( InColocated { col | jj = Just nextJj, git = nextGit }, notes )

                Nothing ->
                    ( InColocated { col | git = Git.editWorkingFile path content col.git }, [] )



-- TOKENIZER (handles single/double quotes)


tokenize : String -> List String
tokenize input =
    let
        chars =
            String.toList input

        skipWs cs =
            case cs of
                c :: rest ->
                    if c == ' ' || c == '\t' then
                        skipWs rest

                    else
                        cs

                [] ->
                    []

        readQuoted quote cs acc =
            case cs of
                [] ->
                    ( String.fromList (List.reverse acc), [] )

                c :: rest ->
                    if c == quote then
                        ( String.fromList (List.reverse acc), rest )

                    else if c == '\\' && quote == '"' then
                        case rest of
                            next :: rest2 ->
                                readQuoted quote rest2 (next :: acc)

                            [] ->
                                ( String.fromList (List.reverse acc), [] )

                    else
                        readQuoted quote rest (c :: acc)

        readWord cs acc =
            case cs of
                [] ->
                    ( String.fromList (List.reverse acc), [] )

                c :: rest ->
                    if c == ' ' || c == '\t' then
                        ( String.fromList (List.reverse acc), rest )

                    else if c == '"' || c == '\'' then
                        let
                            ( seg, after ) =
                                readQuoted c rest []
                        in
                        readWord after (List.reverse (String.toList seg) ++ acc)

                    else
                        readWord rest (c :: acc)

        loop cs acc =
            case skipWs cs of
                [] ->
                    List.reverse acc

                c :: rest ->
                    if c == '"' || c == '\'' then
                        let
                            ( tok, after ) =
                                readQuoted c rest []
                        in
                        loop after (tok :: acc)

                    else
                        let
                            ( tok, after ) =
                                readWord (c :: rest) []
                        in
                        loop after (tok :: acc)
    in
    loop chars []



-- EXECUTE SHELL COMMAND


executeLine : String -> RepoState -> ( RepoState, CommandResult )
executeLine rawLine state =
    let
        trimmed =
            String.trim rawLine
    in
    if trimmed == "" then
        ( state, emptyResult )

    else
        case parseEchoRedirect trimmed of
            Just ( mode, text, path ) ->
                let
                    existing =
                        Dict.get path (currentFileTree state)
                            |> Maybe.map (Engine.Types.fileToDisplayText (repoModeOf state))
                            |> Maybe.withDefault ""

                    nextContent =
                        if mode == "append" && existing /= "" then
                            existing ++ "\n" ++ text

                        else
                            text

                    ( nextState, notes ) =
                        editFileInState path nextContent state

                    uiActs =
                        List.map RebaseNote notes
                in
                ( nextState
                , { output =
                        List.map (\n -> [ ansi Cyan n ]) notes
                  , isError = False
                  , uiActions = uiActs
                  }
                )

            Nothing ->
                let
                    tokens =
                        tokenize trimmed
                in
                case tokens of
                    [] ->
                        ( state, emptyResult )

                    "clear" :: _ ->
                        ( state, { output = [], isError = False, uiActions = [ ClearTerminal ] } )

                    "ls" :: _ ->
                        ( state, cmdLs state )

                    "cat" :: path :: _ ->
                        ( state, cmdCat path state )

                    "touch" :: path :: _ ->
                        ( touchFileInState path state, emptyResult )

                    "edit" :: path :: _ ->
                        if Dict.member path (currentFileTree state) then
                            ( state
                            , { output = [ [ dim ("Opened " ++ path ++ " in file editor.") ] ]
                              , isError = False
                              , uiActions = [ FocusEditor path ]
                              }
                            )

                        else
                            ( state, errorLines ("File not found: " ++ path) )

                    "rm" :: rest ->
                        cmdRm rest state

                    "sed" :: rest ->
                        cmdSed rest state

                    "help" :: _ ->
                        ( state, cmdHelp state )

                    "git" :: rest ->
                        case state of
                            InGit git ->
                                let
                                    ( nextGit, res ) =
                                        Git.runGitCommand rest git
                                in
                                ( InGit nextGit, res )

                            InJj _ ->
                                ( state
                                , errorLines "You're in jj mode! Try 'jj log' or switch to Git / Act IV colocated lessons to run git commands."
                                )

                            InColocated col ->
                                let
                                    ( nextCol, res ) =
                                        Colocated.runColocatedGit rest col
                                in
                                ( InColocated nextCol, res )

                    "jj" :: rest ->
                        case state of
                            InGit _ ->
                                ( state
                                , errorLines "You're currently in the Git phase! Finish the Git task (or click 'Skip to jj →') to try jj."
                                )

                            InJj jj ->
                                let
                                    ( nextJj, res ) =
                                        Jj.runJjCommand rest jj
                                in
                                ( InJj nextJj, res )

                            InColocated col ->
                                let
                                    ( nextCol, res ) =
                                        Colocated.runColocatedJj rest col
                                in
                                ( InColocated nextCol, res )

                    unknown :: _ ->
                        ( state
                        , errorLines ("Command not found: " ++ unknown ++ ". Type 'help' for available commands.")
                        )


parseEchoRedirect : String -> Maybe ( String, String, String )
parseEchoRedirect line =
    if String.startsWith "echo " line then
        let
            body =
                String.dropLeft 5 line

            findRedirect idx quote chars =
                case chars of
                    [] ->
                        Nothing

                    '\\' :: _ :: rest ->
                        findRedirect (idx + 2) quote rest

                    c :: rest ->
                        case quote of
                            Just q ->
                                if c == q then
                                    findRedirect (idx + 1) Nothing rest

                                else
                                    findRedirect (idx + 1) quote rest

                            Nothing ->
                                if c == '\'' || c == '"' then
                                    findRedirect (idx + 1) (Just c) rest

                                else if c == '>' then
                                    case rest of
                                        '>' :: _ ->
                                            Just ( "append", idx, 2 )

                                        _ ->
                                            Just ( "write", idx, 1 )

                                else
                                    findRedirect (idx + 1) Nothing rest
        in
        case findRedirect 0 Nothing (String.toList body) of
            Just ( mode, idx, opLen ) ->
                let
                    lhs =
                        String.left idx body |> String.trim |> stripQuotes

                    rhs =
                        String.dropLeft (idx + opLen) body |> String.trim
                in
                if rhs == "" then
                    Nothing

                else
                    Just ( mode, lhs, rhs )

            Nothing ->
                Nothing

    else
        Nothing


stripQuotes : String -> String
stripQuotes s =
    if String.length s >= 2 then
        if (String.startsWith "\"" s && String.endsWith "\"" s) || (String.startsWith "'" s && String.endsWith "'" s) then
            String.slice 1 -1 s

        else
            s

    else
        s


touchFileInState : String -> RepoState -> RepoState
touchFileInState path state =
    case state of
        InGit git ->
            InGit (Git.touchWorkingFile path git)

        InJj jj ->
            InJj (Jj.touchWorkingFile path jj)

        InColocated col ->
            case col.jj of
                Just jj ->
                    let
                        nextJj =
                            Jj.touchWorkingFile path jj
                    in
                    InColocated { col | jj = Just nextJj, git = Colocated.syncJjToGit col.git nextJj }

                Nothing ->
                    InColocated { col | git = Git.touchWorkingFile path col.git }


cmdLs : RepoState -> CommandResult
cmdLs state =
    let
        files =
            currentFileNames state

        hiddenDirs =
            case state of
                InGit _ ->
                    [ ".git/" ]

                InJj _ ->
                    [ ".jj/" ]

                InColocated col ->
                    if col.jj /= Nothing then
                        [ ".git/", ".jj/" ]

                    else
                        [ ".git/" ]
    in
    resultWithLines
        [ [ ansi Cyan (String.join "  " hiddenDirs)
          , ansi Default ("  " ++ String.join "  " files)
          ]
        ]


cmdCat : String -> RepoState -> CommandResult
cmdCat path state =
    case Dict.get path (currentFileTree state) of
        Nothing ->
            errorLines ("cat: " ++ path ++ ": No such file")

        Just st ->
            let
                text =
                    Engine.Types.fileToDisplayText (repoModeOf state) st
            in
            resultWithLines (String.lines text |> List.map plain)


cmdRm : List String -> RepoState -> ( RepoState, CommandResult )
cmdRm args state =
    let
        paths =
            List.filter (\a -> not (String.startsWith "-" a)) args
    in
    case paths of
        [ ".jj" ] ->
            case state of
                InColocated col ->
                    let
                        ( nextCol, res ) =
                            Colocated.removeJjDir col
                    in
                    ( InColocated nextCol, res )

                InJj _ ->
                    ( state, errorLines "Can't remove .jj in a pure jj lesson. Try Chapter 1 or Chapter 12 for colocated repos!" )

                InGit _ ->
                    ( state, errorLines "No .jj directory in this Git repo." )

        [ path ] ->
            if Dict.member path (currentFileTree state) then
                let
                    nextState =
                        case state of
                            InGit git ->
                                InGit (Git.deleteWorkingFile path git)

                            InJj jj ->
                                InJj (Tuple.first (Jj.deleteWorkingFile path jj))

                            InColocated col ->
                                case col.jj of
                                    Just jj ->
                                        let
                                            nextJj =
                                                Tuple.first (Jj.deleteWorkingFile path jj)
                                        in
                                        InColocated { col | jj = Just nextJj, git = Colocated.syncJjToGit col.git nextJj }

                                    Nothing ->
                                        InColocated { col | git = Git.deleteWorkingFile path col.git }
                in
                ( nextState, emptyResult )

            else
                ( state, errorLines ("rm: cannot remove '" ++ path ++ "': No such file") )

        _ ->
            ( state, errorLines "usage: rm [-rf] <path>" )


cmdSed : List String -> RepoState -> ( RepoState, CommandResult )
cmdSed args state =
    let
        nonFlags =
            List.filter (\a -> not (String.startsWith "-" a)) args
    in
    case nonFlags of
        [ expr, path ] ->
            case parseSedExpr expr of
                Nothing ->
                    ( state, errorLines ("sed: unsupported expression '" ++ expr ++ "'. Try: sed -i 's/old/new/' <file>") )

                Just ( oldStr, newStr, replaceAll ) ->
                    case Dict.get path (currentFileTree state) of
                        Nothing ->
                            ( state, errorLines ("sed: can't read " ++ path ++ ": No such file") )

                        Just fileState ->
                            let
                                currentText =
                                    Engine.Types.fileToDisplayText (repoModeOf state) fileState

                                updatedText =
                                    if replaceAll then
                                        String.replace oldStr newStr currentText

                                    else
                                        replaceFirst oldStr newStr currentText
                            in
                            if updatedText == currentText then
                                ( state, emptyResult )

                            else
                                let
                                    ( nextState, notes ) =
                                        editFileInState path updatedText state
                                in
                                ( nextState
                                , { output = List.map (\n -> [ ansi Cyan n ]) notes
                                  , isError = False
                                  , uiActions = List.map RebaseNote notes
                                  }
                                )

        _ ->
            ( state, errorLines "usage: sed -i 's/old/new/' <file>" )


parseSedExpr : String -> Maybe ( String, String, Bool )
parseSedExpr raw =
    if String.startsWith "s/" raw then
        case String.split "/" (String.dropLeft 2 raw) of
            [ oldStr, newStr, flags ] ->
                Just ( oldStr, newStr, String.contains "g" flags )

            [ oldStr, newStr ] ->
                Just ( oldStr, newStr, False )

            _ ->
                Nothing

    else if String.startsWith "s|" raw then
        case String.split "|" (String.dropLeft 2 raw) of
            [ oldStr, newStr, flags ] ->
                Just ( oldStr, newStr, String.contains "g" flags )

            [ oldStr, newStr ] ->
                Just ( oldStr, newStr, False )

            _ ->
                Nothing

    else
        Nothing


replaceFirst : String -> String -> String -> String
replaceFirst needle replacement haystack =
    case String.indexes needle haystack of
        idx :: _ ->
            String.left idx haystack ++ replacement ++ String.dropLeft (idx + String.length needle) haystack

        [] ->
            haystack


cmdHelp : RepoState -> CommandResult
cmdHelp state =
    let
        common =
            [ [ bold Default "Shell commands:" ]
            , plain "  ls, cat <file>, sed -i 's/old/new/' <file>, edit <file>, touch <file>, rm <file>, clear"
            ]

        vcsLines =
            case state of
                InGit _ ->
                    [ [ bold Yellow "Git commands:" ]
                    , plain "  git status, diff [--staged], log --oneline --graph --all"
                    , plain "  git add <file|.>, commit -m \"...\", commit --amend, commit --fixup <rev>"
                    , plain "  git switch [-c] <branch>, branch, stash [pop|list], reset [--hard|--mixed|--soft]"
                    , plain "  git rebase <target> | --onto <new> <old> | -i [--autosquash] <base> | --continue | --abort"
                    , plain "  git cherry-pick <rev>, reflog, fetch, push"
                    ]

                InJj _ ->
                    [ [ bold Magenta "jj commands:" ]
                    , plain "  jj log [-r <revset>] [-n N] [-p], status, diff [-r <rev>] [--stat], show [rev]"
                    , plain "  jj describe [-r <rev>] [-m \"...\"], new [revs...], commit [-m \"...\"]"
                    , plain "  jj edit <rev>, prev/next [--edit] [N], restore [--from rev] [files], duplicate [rev]"
                    , plain "  jj squash [--into <rev>], split [-r rev] [files...] [-m \"...\"]"
                    , plain "  jj rebase -s|-r|-b <src> -d <dst>, absorb, abandon [revset]"
                    , plain "  jj op log [-n N], undo, op restore <op-id>"
                    , plain "  jj bookmark create|set|list|move|delete, git fetch, git push -b|-c"
                    ]

                InColocated _ ->
                    [ [ bold BrightGreen "Colocated mode — BOTH git and jj work!" ]
                    , plain "  jj git init --colocate   Initialize jj alongside .git"
                    , plain "  jj log / jj describe / jj new / jj rebase / jj bookmark / jj git fetch / jj git push"
                    , plain "  git log --oneline / git status / git branch"
                    , plain "  rm -rf .jj               Safely remove jj, keeping .git 100% intact"
                    ]
    in
    resultWithLines (common ++ [ [] ] ++ vcsLines)



-- TAB AUTOCOMPLETE


autocomplete : RepoState -> String -> ( String, List String )
autocomplete state input =
    let
        tokens =
            String.split " " input

        isNewWord =
            String.endsWith " " input

        prefix =
            List.reverse tokens |> List.head |> Maybe.withDefault ""

        preceding =
            List.reverse tokens |> List.drop 1 |> List.reverse

        candidates =
            candidatePool state preceding

        matches =
            candidates
                |> List.filter (\c -> String.startsWith prefix c)
                |> Set.fromList
                |> Set.toList
    in
    case matches of
        [] ->
            ( input, [] )

        [ single ] ->
            let
                completed =
                    String.join " " (preceding ++ [ single ])
                        ++ (if isNewWord then
                                ""

                            else
                                " "
                           )
            in
            ( completed, [] )

        many ->
            let
                lcp =
                    longestCommonPrefix many

                completed =
                    if String.length lcp > String.length prefix then
                        String.join " " (preceding ++ [ lcp ])

                    else
                        input
            in
            ( completed, many )


candidatePool : RepoState -> List String -> List String
candidatePool state preceding =
    let
        files =
            currentFileNames state

        gitRefs =
            case state of
                InGit git ->
                    Dict.keys git.branches ++ Dict.keys git.remoteBranches

                InColocated col ->
                    Dict.keys col.git.branches ++ Dict.keys col.git.remoteBranches

                InJj _ ->
                    []

        jjRefsIn jj =
            let
                prefixes =
                    Jj.shortestPrefixes jj

                shortChangeIds =
                    Dict.keys jj.commits
                        |> List.map
                            (\cid ->
                                let
                                    len =
                                        Dict.get cid prefixes |> Maybe.withDefault 1
                                in
                                String.left len cid
                            )
            in
            Dict.keys jj.bookmarks ++ Dict.keys jj.remoteBookmarks ++ shortChangeIds

        jjRefs =
            case state of
                InJj jj ->
                    jjRefsIn jj

                InColocated col ->
                    col.jj |> Maybe.map jjRefsIn |> Maybe.withDefault []

                InGit _ ->
                    []

        jjBookmarks =
            case state of
                InJj jj ->
                    Dict.keys jj.bookmarks

                InColocated col ->
                    col.jj |> Maybe.map (\jj -> Dict.keys jj.bookmarks) |> Maybe.withDefault []

                InGit _ ->
                    []

        jjOpIds =
            case state of
                InJj jj ->
                    List.map (\op -> String.left 8 op.opId) jj.opLog

                InColocated col ->
                    col.jj |> Maybe.map (\jj -> List.map (\op -> String.left 8 op.opId) jj.opLog) |> Maybe.withDefault []

                InGit _ ->
                    []
    in
    case preceding of
        [] ->
            [ "git", "jj", "ls", "cat", "sed", "edit", "touch", "rm", "echo", "clear", "help" ]

        [ "git" ] ->
            [ "status", "diff", "log", "add", "commit", "switch", "checkout", "branch", "stash", "reset", "rebase", "cherry-pick", "reflog", "fetch", "push" ]

        [ "jj" ] ->
            [ "log", "status", "st", "diff", "show", "describe", "desc", "new", "commit", "ci", "edit", "prev", "next", "restore", "duplicate", "squash", "split", "rebase", "resolve", "absorb", "abandon", "op", "undo", "bookmark", "git", "help" ]

        [ "jj", "op" ] ->
            [ "log", "restore" ]

        [ "jj", "op", "restore" ] ->
            jjOpIds

        [ "jj", "bookmark" ] ->
            [ "list", "create", "set", "move", "track", "delete" ]

        [ "jj", "bookmark", "track" ] ->
            jjBookmarks

        [ "jj", "bookmark", "set" ] ->
            jjBookmarks

        [ "jj", "bookmark", "move" ] ->
            jjBookmarks

        [ "jj", "bookmark", "delete" ] ->
            jjBookmarks

        [ "jj", "git" ] ->
            [ "init", "fetch", "push" ]

        [ "jj", "git", "push" ] ->
            [ "-b", "-c", "--all", "--bookmark", "--change" ]

        [ "jj", "git", "push", "-b" ] ->
            jjBookmarks

        [ "jj", "git", "push", "--bookmark" ] ->
            jjBookmarks

        [ "cat" ] ->
            files

        [ "edit" ] ->
            files

        [ "rm" ] ->
            files ++ [ "-rf" ]

        [ "git", "add" ] ->
            files ++ [ "." ]

        [ "git", "switch" ] ->
            gitRefs ++ [ "-c" ]

        [ "git", "rebase" ] ->
            gitRefs ++ [ "--continue", "--abort", "--onto", "-i" ]

        [ "jj", "edit" ] ->
            jjRefs

        [ "jj", "new" ] ->
            jjRefs ++ [ "-m" ]

        [ "jj", "describe" ] ->
            jjRefs ++ [ "-r", "-m" ]

        [ "jj", "show" ] ->
            jjRefs ++ [ "-r" ]

        [ "jj", "diff" ] ->
            [ "-r", "--stat", "--summary", "-s" ] ++ jjRefs

        [ "jj", "log" ] ->
            [ "-r", "-n", "--limit", "-p", "--patch" ]

        [ "jj", "squash" ] ->
            [ "--into", "-r", "-m" ] ++ files

        [ "jj", "abandon" ] ->
            jjRefs

        [ "jj", "duplicate" ] ->
            jjRefs ++ [ "-r" ]

        [ "jj", "prev" ] ->
            [ "--edit", "-e" ]

        [ "jj", "next" ] ->
            [ "--edit", "-e" ]

        [ "jj", "restore" ] ->
            files ++ [ "--from", "-f" ]

        [ "jj", "restore", "--from" ] ->
            jjRefs

        [ "jj", "restore", "-f" ] ->
            jjRefs

        [ "jj", "split" ] ->
            files ++ [ "-r", "-m" ]

        [ "jj", "rebase" ] ->
            jjRefs ++ [ "-s", "-r", "-b", "-o", "-d" ]

        [ "jj", "resolve" ] ->
            files ++ [ "-r", "--revision", "-l", "--list", "--tool" ]

        [ "jj", "resolve", "-r" ] ->
            jjRefs

        [ "jj", "resolve", "--revision" ] ->
            jjRefs

        [ "jj", "resolve", "--tool" ] ->
            [ ":editor", ":ours", ":theirs" ]

        _ ->
            files ++ jjRefs ++ gitRefs


longestCommonPrefix : List String -> String
longestCommonPrefix list =
    case list of
        [] ->
            ""

        first :: rest ->
            List.foldl commonPrefix2 first rest


commonPrefix2 : String -> String -> String
commonPrefix2 a b =
    let
        step ca cb =
            case ( ca, cb ) of
                ( x :: xs, y :: ys ) ->
                    if x == y then
                        x :: step xs ys

                    else
                        []

                _ ->
                    []
    in
    step (String.toList a) (String.toList b) |> String.fromList
