module View.VsCode exposing
    ( ansiClass
    , promptForState
    , viewVsCodeWindow
    )

import Dict
import Engine.Colocated as Colocated
import Engine.Git as Git
import Engine.Jj as Jj
import Engine.Merge as Merge
import Engine.Shell exposing (RepoState(..), currentFileTree, repoModeOf)
import Engine.Types exposing (AnsiColor(..), AnsiSpan, FileState(..), fileToDisplayText, hasConflicts)
import Html exposing (Html, button, div, footer, header, input, span, text, textarea)
import Html.Attributes as Attr
import Html.Events as Evt
import Json.Decode as Decode
import Set
import View.Graph as Graph
import View.Types exposing (CenterTab(..), DescribeBuffer, Msg(..), ResolveBuffer, SplitTuiState, TermEntry)


promptForState : RepoState -> String
promptForState state =
    case state of
        InGit git ->
            "git (" ++ Git.headLabel git ++ ") $"

        InJj _ ->
            "dev@jj:~/snake$"

        InColocated col ->
            case col.jj of
                Just _ ->
                    "dev@jj+git:~/snake$"

                Nothing ->
                    "git (" ++ Git.headLabel col.git ++ ") $"


viewVsCodeWindow :
    { repoState : RepoState
    , activeFile : String
    , editorDraft : String
    , editorDirty : Bool
    , describeBuffer : Maybe DescribeBuffer
    , resolveBuffer : Maybe ResolveBuffer
    , selectedCommit : Maybe String
    , centerTab : CenterTab
    , termEntries : List TermEntry
    , termInput : String
    , completionHints : List String
    , splitTui : Maybe SplitTuiState
    , statusRight : String
    }
    -> Html Msg
viewVsCodeWindow cfg =
    let
        tree =
            currentFileTree cfg.repoState

        fileList =
            Dict.keys tree |> List.sort

        modifiedFiles =
            modifiedFileSet cfg.repoState

        conflictFiles =
            Dict.toList tree
                |> List.filterMap
                    (\( p, st ) ->
                        if hasConflicts st then
                            Just p

                        else
                            Nothing
                    )
                |> Set.fromList

        wcBadge =
            case cfg.repoState of
                InGit git ->
                    "HEAD " ++ String.left 7 (Git.headCommitId git)

                InJj jj ->
                    let
                        cid =
                            Jj.workingCopyCommit jj |> Maybe.map (.commitId >> String.left 6) |> Maybe.withDefault ""
                    in
                    "@ " ++ String.left 4 jj.workingCopyId ++ " " ++ cid

                InColocated col ->
                    case col.jj of
                        Just jj ->
                            let
                                cid =
                                    Jj.workingCopyCommit jj |> Maybe.map (.commitId >> String.left 6) |> Maybe.withDefault ""
                            in
                            "@ " ++ String.left 4 jj.workingCopyId ++ " " ++ cid ++ " (colocated)"

                        Nothing ->
                            "HEAD " ++ String.left 7 (Git.headCommitId col.git)

        modCount =
            Set.size (Set.union modifiedFiles conflictFiles)

        modLabel =
            if not (Set.isEmpty conflictFiles) then
                String.fromInt (Set.size conflictFiles) ++ " conflict"

            else if modCount > 0 then
                String.fromInt modCount ++ " modified"

            else
                "clean"

        showOpLogTab =
            case cfg.repoState of
                InGit _ ->
                    False

                InJj _ ->
                    True

                InColocated col ->
                    col.jj /= Nothing
    in
    Html.section [ Attr.class "vscode-float", Attr.attribute "aria-label" "VS Code workbench" ]
        [ header [ Attr.class "vsc-titlebar" ]
            [ span [ Attr.class "vsc-title-text" ] [ text "snake — Visual Studio Code" ]
            ]
        , div [ Attr.class "vsc-body" ]
            [ Html.aside [ Attr.class "vsc-sidebar" ]
                [ div [ Attr.class "vsc-sb-head" ] [ text "Explorer" ]
                , div [ Attr.class "vsc-folder-row" ] [ text "▾ SNAKE" ]
                , viewExplorerFiles cfg.activeFile (cfg.describeBuffer == Nothing && cfg.resolveBuffer == Nothing && cfg.selectedCommit == Nothing) modifiedFiles conflictFiles fileList
                , viewSidebarLog cfg.repoState cfg.selectedCommit
                ]
            , div
                [ Attr.id "vsc-sidebar-resizer"
                , Attr.class "vsc-sidebar-resizer"
                , Attr.title "Drag to resize sidebar"
                ]
                []
            , div [ Attr.class "vsc-center" ]
                [ viewEditorArea cfg modifiedFiles conflictFiles
                , div [ Attr.class "vsc-panel" ]
                    [ div [ Attr.class "vsc-panel-tabs" ]
                        [ button
                            [ Attr.class ("vsc-ptab" ++ (if cfg.centerTab == TabTerminal then " active" else ""))
                            , Evt.onClick (SelectCenterTab TabTerminal)
                            ]
                            [ text "Terminal" ]
                        , button
                            [ Attr.class ("vsc-ptab" ++ (if cfg.centerTab == TabGraph then " active" else ""))
                            , Evt.onClick (SelectCenterTab TabGraph)
                            ]
                            [ text "Graph" ]
                        , if showOpLogTab then
                            button
                                [ Attr.class ("vsc-ptab" ++ (if cfg.centerTab == TabOpLog then " active" else ""))
                                , Evt.onClick (SelectCenterTab TabOpLog)
                                ]
                                [ text "Op log" ]

                          else
                            text ""
                        , span [ Attr.class "vsc-panel-hint" ] [ text "Ctrl+C cancel · Ctrl+L clear · ↑/↓ history · Tab complete" ]
                        ]
                    , case cfg.centerTab of
                        TabTerminal ->
                            viewInlineTerminal cfg

                        TabGraph ->
                            div [ Attr.class "vsc-panel-graph" ]
                                [ Graph.viewGraphCanvas cfg.repoState cfg.selectedCommit ]

                        TabOpLog ->
                            viewOpLogPanel cfg.repoState
                    ]
                ]
            ]
        , footer [ Attr.class "vsc-statusbar mono" ]
            [ div [ Attr.class "sb-group" ]
                [ span [] [ text wcBadge ]
                , span [] [ text modLabel ]
                ]
            , div [ Attr.class "sb-group" ]
                [ span [] [ text cfg.statusRight ] ]
            ]
        ]


viewExplorerFiles : String -> Bool -> Set.Set String -> Set.Set String -> List String -> Html Msg
viewExplorerFiles activeFile showActive modifiedFiles conflictFiles fileList =
    let
        rootFiles =
            List.filter (\p -> not (String.startsWith "src/" p)) fileList

        srcFiles =
            List.filter (String.startsWith "src/") fileList

        renderRow isNested label path =
            let
                isActive =
                    showActive && path == activeFile

                isMod =
                    Set.member path modifiedFiles

                isConf =
                    Set.member path conflictFiles
            in
            button
                [ Attr.class
                    ("vsc-file-btn"
                        ++ (if isNested then " is-nested" else "")
                        ++ (if isActive then " active" else "")
                        ++ (if isConf then " conflicted" else if isMod then " modified" else "")
                    )
                , Evt.onClick (SelectFile path)
                ]
                [ span [ Attr.class "fname" ] [ text label ]
                , if isConf then
                    span [ Attr.class "f-badge f-conflict" ] [ text "C" ]

                  else if isMod then
                    span [ Attr.class "f-badge f-mod" ] [ text "M" ]

                  else
                    text ""
                ]

        srcGroup =
            if List.isEmpty srcFiles then
                []

            else
                div [ Attr.class "vsc-subfolder-row" ] [ text "▾ src" ]
                    :: List.map (\p -> renderRow True (String.dropLeft 4 p) p) srcFiles
    in
    div [ Attr.class "vsc-file-list" ]
        (List.map (\p -> renderRow False p p) rootFiles ++ srcGroup)


modifiedFileSet : RepoState -> Set.Set String
modifiedFileSet state =
    case state of
        InGit git ->
            Set.fromList (Git.dirtyFiles git ++ Git.stagedFiles git)

        InJj jj ->
            Jj.workingCopyCommit jj
                |> Maybe.map (\wc -> Set.fromList (Jj.filesChangedInCommit wc jj))
                |> Maybe.withDefault Set.empty

        InColocated col ->
            case col.jj of
                Just jj ->
                    Jj.workingCopyCommit jj
                        |> Maybe.map (\wc -> Set.fromList (Jj.filesChangedInCommit wc jj))
                        |> Maybe.withDefault Set.empty

                Nothing ->
                    Set.fromList (Git.dirtyFiles col.git ++ Git.stagedFiles col.git)


viewSidebarLog : RepoState -> Maybe String -> Html Msg
viewSidebarLog state selectedCommit =
    case state of
        InJj jj ->
            div [ Attr.class "vsc-sb-logs" ]
                [ renderJjSidebarLog jj selectedCommit
                , renderGitSidebarLog (Colocated.projectJjToGit jj) selectedCommit
                ]

        InColocated col ->
            case col.jj of
                Just jj ->
                    div [ Attr.class "vsc-sb-logs" ]
                        [ renderJjSidebarLog jj selectedCommit
                        , renderGitSidebarLog col.git selectedCommit
                        ]

                Nothing ->
                    div [ Attr.class "vsc-sb-logs" ]
                        [ renderGitSidebarLog col.git selectedCommit ]

        InGit git ->
            div [ Attr.class "vsc-sb-logs" ]
                [ renderGitSidebarLog git selectedCommit ]


renderGitSidebarLog : Git.GitRepo -> Maybe String -> Html Msg
renderGitSidebarLog git selectedCommit =
    let
        headHint =
            case git.head of
                Git.Detached _ ->
                    "detached"

                Git.Attached branch ->
                    branch

        renderRefDecorations cid =
            let
                headDecor =
                    case git.head of
                        Git.Attached b ->
                            if Dict.get b git.branches == Just cid then
                                [ span [ Attr.class "ansi-bcyan ansi-bold" ] [ text "HEAD -> " ]
                                , span [ Attr.class "ansi-bgreen ansi-bold" ] [ text b ]
                                ]

                            else
                                []

                        Git.Detached h ->
                            if h == cid then
                                [ span [ Attr.class "ansi-bcyan ansi-bold" ] [ text "HEAD" ] ]

                            else
                                []

                branchDecors =
                    Dict.toList git.branches
                        |> List.filterMap
                            (\( name, t ) ->
                                if t == cid && git.head /= Git.Attached name then
                                    Just (span [ Attr.class "ansi-bgreen ansi-bold" ] [ text name ])

                                else
                                    Nothing
                            )

                remoteDecors =
                    Dict.toList git.remoteBranches
                        |> List.filterMap
                            (\( name, t ) ->
                                if t == cid then
                                    Just (span [ Attr.class "ansi-red ansi-bold" ] [ text name ])

                                else
                                    Nothing
                            )

                parts =
                    (if List.isEmpty headDecor then
                        []

                     else
                        [ headDecor ]
                    )
                        ++ List.map (\n -> [ n ]) branchDecors
                        ++ List.map (\n -> [ n ]) remoteDecors
            in
            if List.isEmpty parts then
                []

            else
                ([ [ span [ Attr.class "ansi-yellow" ] [ text " (" ] ] ]
                    ++ List.intersperse [ span [ Attr.class "ansi-yellow" ] [ text ", " ] ] parts
                    ++ [ [ span [ Attr.class "ansi-yellow" ] [ text ")" ] ] ]
                )
                    |> List.concat

        renderRow c =
            let
                decorations =
                    renderRefDecorations c.id
            in
            button
                [ Attr.class ("vsc-log-row" ++ (if selectedCommit == Just c.id then " selected" else ""))
                , Evt.onClick (SelectCommit c.id)
                ]
                [ div []
                    ([ span [ Attr.class "ansi-red" ] [ text "* " ]
                     , span [ Attr.class "ansi-yellow" ] [ text (String.left 7 c.id) ]
                     ]
                        ++ decorations
                        ++ [ text (" " ++ c.message) ]
                    )
                ]
    in
    div [ Attr.class "vsc-sb-log-wrap" ]
        [ div [ Attr.class "vsc-sb-head vsc-sb-head-row" ]
            [ span [] [ text "git log" ]
            , span [ Attr.class "vsc-sb-head-hint mono" ] [ text headHint ]
            ]
        , div [ Attr.class "vsc-sb-log mono" ]
            (Git.topoSortNewestFirst git |> List.map renderRow)
        ]


renderJjSidebarLog : Jj.JjRepo -> Maybe String -> Html Msg
renderJjSidebarLog jj selectedCommit =
    div [ Attr.class "vsc-sb-log-wrap" ]
        [ div [ Attr.class "vsc-sb-head" ] [ text "jj log" ]
        , div [ Attr.class "vsc-sb-log mono" ]
            (Jj.formatLogEntries jj
                |> List.map
                    (\entry ->
                        button
                            [ Attr.class ("vsc-log-row" ++ (if selectedCommit == Just entry.changeId then " selected" else ""))
                            , Evt.onClick (SelectCommit entry.changeId)
                            ]
                            (List.map
                                (\line ->
                                    div [] (List.map renderSpan line)
                                )
                                entry.lines
                            )
                    )
            )
        ]


viewEditorArea :
    { a
        | repoState : RepoState
        , activeFile : String
        , editorDraft : String
        , editorDirty : Bool
        , describeBuffer : Maybe DescribeBuffer
        , resolveBuffer : Maybe ResolveBuffer
        , selectedCommit : Maybe String
    }
    -> Set.Set String
    -> Set.Set String
    -> Html Msg
viewEditorArea cfg modifiedFiles conflictFiles =
    case ( cfg.describeBuffer, cfg.resolveBuffer, cfg.selectedCommit ) of
        ( Just buf, _, _ ) ->
            viewDescribeBufferEditor buf

        ( Nothing, Just buf, _ ) ->
            viewResolveBufferEditor buf

        ( Nothing, Nothing, Just cid ) ->
            viewCommitDiffEditor cfg.repoState cid

        ( Nothing, Nothing, Nothing ) ->
            let
                        isMod =
                            Set.member cfg.activeFile modifiedFiles

                        isConf =
                            Set.member cfg.activeFile conflictFiles

                        hasMarkers =
                            Merge.hasConflictMarkers cfg.editorDraft

                        parentContent =
                            parentFileText cfg.activeFile cfg.repoState

                        parentLines =
                            String.lines parentContent

                        draftLines =
                            String.lines cfg.editorDraft

                        fileLang =
                            if String.endsWith ".rs" cfg.activeFile then
                                "UTF-8 · Rust"

                            else if String.endsWith ".toml" cfg.activeFile then
                                "UTF-8 · TOML"

                            else if String.endsWith ".json" cfg.activeFile then
                                "UTF-8 · JSON"

                            else if String.endsWith ".ts" cfg.activeFile then
                                "UTF-8 · TypeScript"

                            else if String.endsWith ".md" cfg.activeFile then
                                "UTF-8 · Markdown"

                            else
                                "UTF-8 · Text"
                    in
                    div [ Attr.class "vsc-editor-area" ]
                        [ div [ Attr.class "vsc-tab-bar" ]
                            [ div [ Attr.class "vsc-tab active" ]
                                [ span [] [ text cfg.activeFile ]
                                , if isConf then
                                    span [ Attr.class "vsc-tab-dot is-conflict", Attr.title "Unresolved conflict" ] []

                                  else if cfg.editorDirty then
                                    span [ Attr.class "vsc-tab-dot is-unsaved", Attr.title "Unsaved changes (Ctrl+S)" ] []

                                  else if isMod then
                                    span [ Attr.class "vsc-tab-dot", Attr.title "Modified in working copy" ] []

                                  else
                                    text ""
                                ]
                            , div [ Attr.class "vsc-tab-actions" ]
                                [ if isConf || hasMarkers then
                                    button [ Attr.class "vsc-mini-btn btn-warn", Evt.onClick ResolveConflictClean ]
                                        [ text "Strip markers" ]

                                  else
                                    text ""
                                , if cfg.editorDirty then
                                    span [ Attr.class "vsc-tab-hint mono" ] [ text "Ctrl+S to save" ]

                                  else
                                    text ""
                                , span [ Attr.class "vsc-tab-meta mono" ] [ text fileLang ]
                                ]
                            ]
                        , viewEditableCodeBody
                            { filename = cfg.activeFile
                            , text = cfg.editorDraft
                            , lines = draftLines
                            , parentLines = parentLines
                            , isMod = isMod || cfg.editorDirty
                            , cursorStart = False
                            }
                        ]


viewDescribeBufferEditor : DescribeBuffer -> Html Msg
viewDescribeBufferEditor buf =
    div [ Attr.class "vsc-editor-area" ]
        [ div [ Attr.class "vsc-tab-bar" ]
            [ div [ Attr.class "vsc-tab active" ]
                [ span [ Attr.class "mono" ] [ text buf.filename ]
                , span [ Attr.class "vsc-tab-tmp-badge mono" ] [ text "TMP" ]
                , button
                    [ Attr.class "vsc-tab-close"
                    , Attr.title "Cancel (Esc)"
                    , Evt.onClick CancelDescribeBuffer
                    ]
                    [ text "×" ]
                ]
            , div [ Attr.class "vsc-tab-actions" ]
                [ span [ Attr.class "vsc-tab-hint mono" ] [ text "Ctrl+S to apply · Esc to cancel" ] ]
            ]
        , viewEditableCodeBody
            { filename = buf.filename
            , text = buf.draft
            , lines = String.lines buf.draft
            , parentLines = []
            , isMod = False
            , cursorStart = True
            }
        ]


viewResolveBufferEditor : ResolveBuffer -> Html Msg
viewResolveBufferEditor buf =
    div [ Attr.class "vsc-editor-area" ]
        [ div [ Attr.class "vsc-tab-bar" ]
            [ div [ Attr.class "vsc-tab active" ]
                [ span [ Attr.class "mono" ] [ text buf.filename ]
                , span [ Attr.class "vsc-tab-tmp-badge mono" ] [ text "RESOLVE" ]
                , button
                    [ Attr.class "vsc-tab-close"
                    , Attr.title "Cancel (Esc)"
                    , Evt.onClick CancelResolveBuffer
                    ]
                    [ text "×" ]
                ]
            , div [ Attr.class "vsc-tab-actions" ]
                [ button
                    [ Attr.class "vsc-mini-btn"
                    , Attr.title ("Accept side 1 (" ++ buf.leftLabel ++ ")")
                    , Evt.onClick (AcceptResolveSide True)
                    ]
                    [ text "Accept side 1" ]
                , button
                    [ Attr.class "vsc-mini-btn"
                    , Attr.title ("Accept side 2 (" ++ buf.rightLabel ++ ")")
                    , Evt.onClick (AcceptResolveSide False)
                    ]
                    [ text "Accept side 2" ]
                , span [ Attr.class "vsc-tab-hint mono" ] [ text "Ctrl+S to apply · Esc to cancel" ]
                ]
            ]
        , viewEditableCodeBody
            { filename = buf.path
            , text = buf.draft
            , lines = String.lines buf.draft
            , parentLines = []
            , isMod = False
            , cursorStart = True
            }
        ]


viewEditableCodeBody :
    { filename : String
    , text : String
    , lines : List String
    , parentLines : List String
    , isMod : Bool
    , cursorStart : Bool
    }
    -> Html Msg
viewEditableCodeBody cfg =
    let
        gutterItems =
            cfg.lines
                |> List.indexedMap
                    (\idx line ->
                        let
                            oldLine =
                                List.drop idx cfg.parentLines |> List.head |> Maybe.withDefault ""

                            isChanged =
                                cfg.isMod && line /= oldLine

                            isMarker =
                                String.startsWith "<<<<<<< " line
                                    || String.startsWith ">>>>>>> " line
                                    || String.startsWith "%%%%%%% " line
                                    || String.startsWith "+++++++ " line
                                    || line == "======="
                        in
                        div
                            [ Attr.class
                                ("vsc-gutter-ln"
                                    ++ (if isMarker then
                                            " is-conflict-line"

                                        else if isChanged then
                                            " is-changed"

                                        else
                                            ""
                                       )
                                )
                            ]
                            [ text (String.fromInt (idx + 1)) ]
                    )

        underlayLines =
            cfg.lines
                |> List.indexedMap
                    (\idx line ->
                        let
                            oldLine =
                                List.drop idx cfg.parentLines |> List.head |> Maybe.withDefault ""

                            isChanged =
                                cfg.isMod && line /= oldLine

                            isMarker =
                                String.startsWith "<<<<<<< " line
                                    || String.startsWith ">>>>>>> " line
                                    || String.startsWith "%%%%%%% " line
                                    || String.startsWith "+++++++ " line
                                    || line == "======="
                        in
                        div
                            [ Attr.class
                                ("vsc-code-row"
                                    ++ (if isMarker then
                                            " is-conflict-line"

                                        else if isChanged then
                                            " is-changed"

                                        else
                                            ""
                                       )
                                )
                            ]
                            (if line == "" then
                                [ text "\u{00A0}" ]

                             else
                                highlightLine cfg.filename line
                            )
                    )

        cursorStartAttr =
            if cfg.cursorStart then
                [ Attr.attribute "data-cursor-start" "true" ]

            else
                []
    in
    div [ Attr.class "vsc-editor-scroll" ]
        [ div [ Attr.class "vsc-editor-grid mono" ]
            [ div [ Attr.class "vsc-gutter" ] gutterItems
            , div [ Attr.class "vsc-code-stage" ]
                [ div [ Attr.class "vsc-code-underlay", Attr.attribute "aria-hidden" "true" ] underlayLines
                , textarea
                    ([ Attr.id "code-editor-textarea"
                     , Attr.class "vsc-code-textarea mono"
                     , Attr.value cfg.text
                     , Attr.spellcheck False
                     , Attr.attribute "wrap" "off"
                     , Attr.attribute "autocapitalize" "off"
                     , Attr.attribute "autocomplete" "off"
                     , Attr.attribute "autocorrect" "off"
                     , Evt.onInput EditorContentChanged
                     ]
                        ++ cursorStartAttr
                    )
                    []
                ]
            ]
        ]


viewCommitDiffEditor : RepoState -> String -> Html Msg
viewCommitDiffEditor repoState cid =
    let
        diffForJjAndGit jj maybeGit =
            if Dict.member cid jj.commits then
                ( "diff: " ++ String.left 6 cid, Jj.commitDiffLines cid jj )

            else
                case Dict.values jj.commits |> List.filter (\c -> String.startsWith cid c.commitId) |> List.head of
                    Just match ->
                        ( "diff: " ++ String.left 7 cid, Jj.commitDiffLines match.changeId jj )

                    Nothing ->
                        ( "diff: " ++ String.left 7 cid
                        , Git.commitDiffLines cid (Maybe.withDefault (Colocated.projectJjToGit jj) maybeGit)
                        )

        ( label, lines ) =
            case repoState of
                InGit git ->
                    ( "diff: " ++ cid, Git.commitDiffLines cid git )

                InJj jj ->
                    diffForJjAndGit jj Nothing

                InColocated col ->
                    case col.jj of
                        Just jj ->
                            diffForJjAndGit jj (Just col.git)

                        Nothing ->
                            ( "diff: " ++ cid, Git.commitDiffLines cid col.git )
    in
    div [ Attr.class "vsc-editor-area" ]
        [ div [ Attr.class "vsc-tab-bar" ]
            [ div [ Attr.class "vsc-tab active" ]
                [ span [ Attr.class "mono" ] [ text label ]
                , button [ Attr.class "vsc-tab-close", Evt.onClick CloseCommitDiff ] [ text "×" ]
                ]
            , div [ Attr.class "vsc-tab-actions" ]
                [ span [ Attr.class "vsc-tab-meta mono" ] [ text "read-only diff" ] ]
            ]
        , div [ Attr.class "vsc-diff-view mono" ]
            (if List.isEmpty lines then
                [ div [ Attr.class "ansi-dim" ] [ text "(empty commit — no file changes)" ] ]

             else
                List.map (\spans -> div [ Attr.class "vsc-diff-line" ] (List.map renderSpan spans)) lines
            )
        ]


parentFileText : String -> RepoState -> String
parentFileText path repoState =
    case repoState of
        InGit git ->
            Dict.get path git.index |> Maybe.withDefault ""

        InJj jj ->
            Jj.workingCopyCommit jj
                |> Maybe.map (\wc -> Jj.parentTreeOf wc jj)
                |> Maybe.andThen (Dict.get path)
                |> Maybe.map (fileToDisplayText (repoModeOf repoState))
                |> Maybe.withDefault ""

        InColocated col ->
            case col.jj of
                Just jj ->
                    Jj.workingCopyCommit jj
                        |> Maybe.map (\wc -> Jj.parentTreeOf wc jj)
                        |> Maybe.andThen (Dict.get path)
                        |> Maybe.map (fileToDisplayText (repoModeOf repoState))
                        |> Maybe.withDefault ""

                Nothing ->
                    Dict.get path col.git.index |> Maybe.withDefault ""


viewInlineTerminal :
    { a
        | repoState : RepoState
        , termEntries : List TermEntry
        , termInput : String
        , completionHints : List String
        , splitTui : Maybe SplitTuiState
    }
    -> Html Msg
viewInlineTerminal cfg =
    case cfg.splitTui of
        Just tui ->
            viewSplitTui cfg.repoState tui

        Nothing ->
            let
                promptHtml =
                    renderStyledPrompt cfg.repoState

                keyDecoder =
                    Decode.map3
                        (\code ctrl shift ->
                            ( TerminalKeyDown code ctrl shift
                            , code == 9 || code == 13 || code == 38 || code == 40 || (ctrl && (code == 76 || code == 67))
                            )
                        )
                        (Decode.field "keyCode" Decode.int)
                        (Decode.field "ctrlKey" Decode.bool)
                        (Decode.field "shiftKey" Decode.bool)
            in
            div [ Attr.class "vsc-term-canvas mono", Attr.id "terminal-output", Evt.onClick FocusTerminal ]
                [ div []
                    (List.map (viewTermEntry cfg.repoState) cfg.termEntries
                        ++ (if List.isEmpty cfg.completionHints then
                                []

                            else
                                [ div [ Attr.class "t-completions" ]
                                    (List.map (\h -> span [] [ text h ]) cfg.completionHints)
                                ]
                           )
                    )
                , div [ Attr.class "t-live-row" ]
                    [ span [ Attr.class "t-prompt" ] promptHtml
                    , input
                        [ Attr.id "terminal-input"
                        , Attr.class "t-live-input mono"
                        , Attr.type_ "text"
                        , Attr.value cfg.termInput
                        , Attr.autocomplete False
                        , Attr.spellcheck False
                        , Evt.onInput TerminalInputChanged
                        , Evt.preventDefaultOn "keydown" keyDecoder
                        ]
                        []
                    ]
                ]


viewSplitTui : RepoState -> SplitTuiState -> Html Msg
viewSplitTui repoState tui =
    let
        focusedFile =
            List.drop tui.cursor tui.files
                |> List.head
                |> Maybe.withDefault ""

        diffLines =
            case repoState of
                InJj jj ->
                    Jj.fileDiffLines tui.commitId focusedFile jj

                InColocated col ->
                    col.jj
                        |> Maybe.map (Jj.fileDiffLines tui.commitId focusedFile)
                        |> Maybe.withDefault []

                InGit _ ->
                    []

        selectedCount =
            List.length tui.selected

        totalCount =
            List.length tui.files

        canConfirm =
            selectedCount > 0 && selectedCount < totalCount

        tuiKeyDecoder =
            Decode.field "key" Decode.string
                |> Decode.andThen
                    (\key ->
                        case key of
                            "ArrowUp" ->
                                Decode.succeed ( SplitTuiMove -1, True )

                            "k" ->
                                Decode.succeed ( SplitTuiMove -1, True )

                            "ArrowDown" ->
                                Decode.succeed ( SplitTuiMove 1, True )

                            "j" ->
                                Decode.succeed ( SplitTuiMove 1, True )

                            " " ->
                                Decode.succeed ( SplitTuiToggleCurrent, True )

                            "c" ->
                                Decode.succeed ( ConfirmSplit, True )

                            "Enter" ->
                                Decode.succeed ( ConfirmSplit, True )

                            "q" ->
                                Decode.succeed ( CancelSplit, True )

                            "Escape" ->
                                Decode.succeed ( CancelSplit, True )

                            _ ->
                                Decode.fail "ignored"
                    )
    in
    div
        [ Attr.id "split-tui"
        , Attr.class "vsc-split-tui mono"
        , Attr.tabindex 0
        , Evt.preventDefaultOn "keydown" tuiKeyDecoder
        ]
        [ div [ Attr.class "vsc-tui-head" ]
            [ span [ Attr.class "vsc-tui-title" ]
                [ text ("jj split (" ++ String.left 4 tui.commitId ++ ") — :builtin diff editor") ]
            , span [ Attr.class "vsc-tui-keys" ]
                [ text "↑/↓ j/k move · Space toggle · c confirm · q cancel" ]
            ]
        , div [ Attr.class "vsc-tui-body" ]
            [ div [ Attr.class "vsc-tui-files" ]
                (List.indexedMap
                    (\idx path ->
                        let
                            isCur =
                                idx == tui.cursor

                            checked =
                                List.member path tui.selected
                        in
                        button
                            [ Attr.class
                                ("vsc-tui-file"
                                    ++ (if isCur then " is-cursor" else "")
                                    ++ (if checked then " is-checked" else "")
                                )
                            , Evt.onClick (ToggleSplitFile path)
                            ]
                            [ span [ Attr.class "vsc-tui-ptr" ] [ text (if isCur then "▸ " else "  ") ]
                            , span [ Attr.class "vsc-tui-box" ] [ text (if checked then "[x] " else "[ ] ") ]
                            , span [] [ text path ]
                            ]
                    )
                    tui.files
                )
            , div [ Attr.class "vsc-tui-diff" ]
                (if List.isEmpty diffLines then
                    [ div [ Attr.class "ansi-dim" ] [ text "(no diff preview)" ] ]

                 else
                    List.map (\spans -> div [] (List.map renderSpan spans)) diffLines
                )
            ]
        , div [ Attr.class "vsc-tui-foot" ]
            [ span [ Attr.class (if canConfirm then "ansi-green" else "ansi-byellow") ]
                [ text
                    ("First commit: "
                        ++ String.fromInt selectedCount
                        ++ "/"
                        ++ String.fromInt totalCount
                        ++ " file(s)"
                        ++ (if canConfirm then
                                ""

                            else
                                " — select at least 1, not all"
                           )
                    )
                ]
            , div [ Attr.class "vsc-tui-actions" ]
                [ button
                    [ Attr.class "vsc-tui-btn btn-confirm"
                    , Attr.disabled (not canConfirm)
                    , Evt.onClick ConfirmSplit
                    ]
                    [ text "[c] confirm" ]
                , button
                    [ Attr.class "vsc-tui-btn"
                    , Evt.onClick CancelSplit
                    ]
                    [ text "[q] cancel" ]
                ]
            ]
        ]


viewTermEntry : RepoState -> TermEntry -> Html Msg
viewTermEntry _ entry =
    div [ Attr.class "t-entry" ]
        ([ case ( entry.prompt, entry.command ) of
            ( Just p, Just cmd ) ->
                div []
                    [ span [ Attr.class "t-echo-prompt" ] [ text (p ++ " ") ]
                    , span [ Attr.class "t-echo-cmd" ] [ text cmd ]
                    ]

            _ ->
                text ""
         ]
            ++ List.map
                (\line ->
                    div []
                        (if List.isEmpty line then
                            [ text "\u{00A0}" ]

                         else
                            List.map renderSpan line
                        )
                )
                entry.lines
        )


renderStyledPrompt : RepoState -> List (Html Msg)
renderStyledPrompt state =
    case state of
        InGit git ->
            [ span [ Attr.class "p-git" ] [ text ("git (" ++ Git.headLabel git ++ ") $") ] ]

        InJj _ ->
            [ span [ Attr.class "p-user" ] [ text "dev@jj" ]
            , text ":"
            , span [ Attr.class "p-path" ] [ text "~/snake" ]
            , text "$"
            ]

        InColocated col ->
            case col.jj of
                Just _ ->
                    [ span [ Attr.class "p-user" ] [ text "dev@jj+git" ]
                    , text ":"
                    , span [ Attr.class "p-path" ] [ text "~/snake" ]
                    , text "$"
                    ]

                Nothing ->
                    [ span [ Attr.class "p-git" ] [ text ("git (" ++ Git.headLabel col.git ++ ") $") ] ]


viewOpLogPanel : RepoState -> Html Msg
viewOpLogPanel state =
    let
        ops =
            case state of
                InJj jj ->
                    Just ( jj.opLog, jj.undoCursor )

                InColocated col ->
                    col.jj |> Maybe.map (\jj -> ( jj.opLog, jj.undoCursor ))

                InGit _ ->
                    Nothing
    in
    case ops of
        Nothing ->
            div [ Attr.class "vsc-oplog mono ansi-dim" ] [ text "Op log available in jj mode." ]

        Just ( list, cursor ) ->
            let
                activeIdx =
                    Maybe.withDefault 0 cursor
            in
            div [ Attr.class "vsc-oplog mono" ]
                (List.indexedMap
                    (\idx entry ->
                        div [ Attr.class ("vsc-op-row" ++ (if idx == activeIdx then " is-cur" else "")) ]
                            [ span [ Attr.class "jj-bgreen" ] [ text (if idx == activeIdx then "@" else "○") ]
                            , span [ Attr.class "jj-bblue" ] [ text (" " ++ String.left 8 entry.opId) ]
                            , span [ Attr.class "vsc-op-desc" ] [ text ("  " ++ entry.description) ]
                            , button
                                [ Attr.class "vsc-mini-btn"
                                , Evt.onClick (RestoreOp (String.left 8 entry.opId))
                                ]
                                [ text "restore" ]
                            ]
                    )
                    list
                )


highlightLine : String -> String -> List (Html Msg)
highlightLine file line =
    if String.endsWith ".jjdescription" file then
        if String.startsWith "JJ:" line then
            [ span [ Attr.class "s-comment" ] [ text line ] ]

        else
            [ text line ]

    else if String.endsWith ".json" file then
        case String.split ":" line of
            [ k, v ] ->
                if String.contains "\"" k then
                    [ span [ Attr.class "s-key" ] [ text k ]
                    , text ":"
                    , span
                        [ Attr.class
                            (if String.contains "\"" v then
                                "s-str"

                             else
                                "s-num"
                            )
                        ]
                        [ text v ]
                    ]

                else
                    [ text line ]

            _ ->
                [ text line ]

    else if String.endsWith ".md" file then
        if String.startsWith "#" line then
            [ span [ Attr.class "s-key" ] [ text line ] ]

        else if String.startsWith "-" line then
            [ span [ Attr.class "s-str" ] [ text line ] ]

        else
            [ text line ]

    else if String.endsWith ".rs" file then
        highlightRustLine line

    else if String.endsWith ".toml" file then
        highlightTomlLine line

    else if String.endsWith ".ts" file then
        highlightTsLine line

    else
        [ text line ]


rustKeywords : Set.Set String
rustKeywords =
    Set.fromList
        [ "pub"
        , "fn"
        , "struct"
        , "enum"
        , "impl"
        , "mod"
        , "use"
        , "let"
        , "mut"
        , "const"
        , "return"
        , "if"
        , "else"
        , "match"
        , "true"
        , "false"
        , "static"
        , "self"
        , "super"
        , "crate"
        ]


rustTypes : Set.Set String
rustTypes =
    Set.fromList
        [ "bool"
        , "char"
        , "str"
        , "String"
        , "u8"
        , "u16"
        , "u32"
        , "u64"
        , "usize"
        , "i32"
        , "i64"
        , "f64"
        , "Config"
        , "Option"
        , "Result"
        ]


highlightRustLine : String -> List (Html Msg)
highlightRustLine line =
    let
        isIdentStart c =
            Char.isAlpha c || c == '_'

        isIdentChar c =
            Char.isAlphaNum c || c == '_'

        takeString quote cs acc =
            case cs of
                [] ->
                    ( String.fromList (List.reverse acc), [] )

                '\\' :: next :: rest ->
                    takeString quote rest (next :: '\\' :: acc)

                c :: rest ->
                    if c == quote then
                        ( String.fromList (List.reverse (c :: acc)), rest )

                    else
                        takeString quote rest (c :: acc)

        takeWhile pred cs acc =
            case cs of
                [] ->
                    ( String.fromList (List.reverse acc), [] )

                c :: rest ->
                    if pred c then
                        takeWhile pred rest (c :: acc)

                    else
                        ( String.fromList (List.reverse acc), cs )

        go cs acc =
            case cs of
                [] ->
                    List.reverse acc

                '/' :: '/' :: _ ->
                    List.reverse (span [ Attr.class "s-comment" ] [ text (String.fromList cs) ] :: acc)

                c :: rest ->
                    if c == '"' then
                        let
                            ( strTok, after ) =
                                takeString c rest [ c ]
                        in
                        go after (span [ Attr.class "s-str" ] [ text strTok ] :: acc)

                    else if c == '\'' then
                        case rest of
                            ch :: '\'' :: tail ->
                                go tail (span [ Attr.class "s-str" ] [ text ("'" ++ String.fromChar ch ++ "'") ] :: acc)

                            '\\' :: ch :: '\'' :: tail ->
                                go tail (span [ Attr.class "s-str" ] [ text ("'\\" ++ String.fromChar ch ++ "'") ] :: acc)

                            _ ->
                                go rest (text "'" :: acc)

                    else if isIdentStart c then
                        let
                            ( word, after ) =
                                takeWhile isIdentChar rest [ c ]
                        in
                        case after of
                            '!' :: tail ->
                                go tail (span [ Attr.class "s-key" ] [ text (word ++ "!") ] :: acc)

                            _ ->
                                let
                                    node =
                                        if Set.member word rustKeywords then
                                            span [ Attr.class "s-kw" ] [ text word ]

                                        else if Set.member word rustTypes then
                                            span [ Attr.class "s-key" ] [ text word ]

                                        else
                                            text word
                                in
                                go after (node :: acc)

                    else if Char.isDigit c then
                        let
                            ( numTok, after ) =
                                takeWhile (\ch -> Char.isDigit ch || ch == '.' || ch == '_') rest [ c ]
                        in
                        go after (span [ Attr.class "s-num" ] [ text numTok ] :: acc)

                    else
                        let
                            ( plainTok, after ) =
                                takeWhile
                                    (\ch ->
                                        ch /= '"'
                                            && ch /= '\''
                                            && ch /= '/'
                                            && not (isIdentStart ch)
                                            && not (Char.isDigit ch)
                                    )
                                    rest
                                    [ c ]
                        in
                        go after (text plainTok :: acc)
    in
    go (String.toList line) []


highlightTomlLine : String -> List (Html Msg)
highlightTomlLine line =
    let
        trimmed =
            String.trimLeft line
    in
    if String.startsWith "#" trimmed then
        [ span [ Attr.class "s-comment" ] [ text line ] ]

    else if String.startsWith "[" trimmed then
        [ span [ Attr.class "s-kw" ] [ text line ] ]

    else
        case String.indexes "=" line of
            idx :: _ ->
                let
                    k =
                        String.left idx line

                    rest =
                        String.dropLeft (idx + 1) line

                    valClass =
                        if String.contains "\"" rest then
                            "s-str"

                        else
                            "s-num"
                in
                [ span [ Attr.class "s-key" ] [ text k ]
                , text "="
                , span [ Attr.class valClass ] [ text rest ]
                ]

            [] ->
                [ text line ]


tsKeywords : Set.Set String
tsKeywords =
    Set.fromList
        [ "export"
        , "import"
        , "from"
        , "function"
        , "const"
        , "let"
        , "var"
        , "return"
        , "if"
        , "else"
        , "boolean"
        , "string"
        , "number"
        , "true"
        , "false"
        , "void"
        ]


highlightTsLine : String -> List (Html Msg)
highlightTsLine line =
    let
        isIdentStart c =
            Char.isAlpha c || c == '_' || c == '$'

        isIdentChar c =
            Char.isAlphaNum c || c == '_' || c == '$'

        takeString quote cs acc =
            case cs of
                [] ->
                    ( String.fromList (List.reverse acc), [] )

                '\\' :: next :: rest ->
                    takeString quote rest (next :: '\\' :: acc)

                c :: rest ->
                    if c == quote then
                        ( String.fromList (List.reverse (c :: acc)), rest )

                    else
                        takeString quote rest (c :: acc)

        takeWhile pred cs acc =
            case cs of
                [] ->
                    ( String.fromList (List.reverse acc), [] )

                c :: rest ->
                    if pred c then
                        takeWhile pred rest (c :: acc)

                    else
                        ( String.fromList (List.reverse acc), cs )

        go cs acc =
            case cs of
                [] ->
                    List.reverse acc

                '/' :: '/' :: _ ->
                    let
                        commentTxt =
                            String.fromList cs
                    in
                    List.reverse (span [ Attr.class "s-comment" ] [ text commentTxt ] :: acc)

                c :: rest ->
                    if c == '"' || c == '\'' || c == '`' then
                        let
                            ( strTok, after ) =
                                takeString c rest [ c ]
                        in
                        go after (span [ Attr.class "s-str" ] [ text strTok ] :: acc)

                    else if isIdentStart c then
                        let
                            ( word, after ) =
                                takeWhile isIdentChar rest [ c ]

                            node =
                                if Set.member word tsKeywords then
                                    span [ Attr.class "s-kw" ] [ text word ]

                                else
                                    text word
                        in
                        go after (node :: acc)

                    else if Char.isDigit c then
                        let
                            ( numTok, after ) =
                                takeWhile (\ch -> Char.isDigit ch || ch == '.') rest [ c ]
                        in
                        go after (span [ Attr.class "s-num" ] [ text numTok ] :: acc)

                    else
                        let
                            ( plainTok, after ) =
                                takeWhile
                                    (\ch ->
                                        ch /= '"'
                                            && ch /= '\''
                                            && ch /= '`'
                                            && ch /= '/'
                                            && not (isIdentStart ch)
                                            && not (Char.isDigit ch)
                                    )
                                    rest
                                    [ c ]
                        in
                        go after (text plainTok :: acc)
    in
    go (String.toList line) []


renderSpan : AnsiSpan -> Html Msg
renderSpan sp =
    span [ Attr.class (ansiClass sp.color sp.bold) ] [ text sp.text ]


ansiClass : AnsiColor -> Bool -> String
ansiClass color isBold =
    let
        c =
            case color of
                Default ->
                    "ansi-default"

                Dim ->
                    "ansi-dim"

                Bold ->
                    "ansi-bold"

                Red ->
                    "ansi-red"

                Green ->
                    "ansi-green"

                Yellow ->
                    "ansi-yellow"

                Blue ->
                    "ansi-blue"

                Magenta ->
                    "ansi-magenta"

                Cyan ->
                    "ansi-cyan"

                BrightBlue ->
                    "ansi-bblue"

                BrightCyan ->
                    "ansi-bcyan"

                BrightMagenta ->
                    "ansi-bmagenta"

                BrightGreen ->
                    "ansi-bgreen"

                BrightYellow ->
                    "ansi-byellow"

                BrightRed ->
                    "ansi-bred"
    in
    if isBold then
        c ++ " ansi-bold"

    else
        c
