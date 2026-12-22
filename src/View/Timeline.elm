module View.Timeline exposing (viewTimelineColumn)

import Engine.Shell exposing (RepoState)
import Html exposing (Html, button, code, div, h1, h2, main_, p, section, span, text)
import Html.Attributes as Attr
import Html.Events as Evt
import Lessons.Catalog as Catalog
import Lessons.Types exposing (Chapter, SandboxPreset, StoryStep, actLabel)
import Set exposing (Set)
import View.Types exposing (Msg(..), Theme(..))


viewTimelineColumn :
    { activeChapter : Maybe Chapter
    , activeSandbox : Maybe SandboxPreset
    , repoState : RepoState
    , completedSteps : Set String
    , completedChapters : Set String
    , copiedCmd : Maybe String
    , theme : Theme
    }
    -> Html Msg
viewTimelineColumn cfg =
    let
        themeBtnLabel =
            case cfg.theme of
                Dark ->
                    "[light]"

                Light ->
                    "[dark]"
    in
    main_ [ Attr.class "timeline-col" ]
        [ div [ Attr.class "tl-util-row mono" ]
            [ span [ Attr.class "tl-brand" ] [ text "jj playground" ]
            , div [ Attr.class "tl-util-links" ]
                [ button [ Attr.class "tl-util-btn", Evt.onClick ToggleRosettaModal ] [ text "[git→jj]" ]
                , button [ Attr.class "tl-util-btn", Evt.onClick (OpenSandbox "sandbox-jj-stack") ] [ text "[sandbox]" ]
                , button [ Attr.class "tl-util-btn tl-theme-btn", Evt.onClick ToggleTheme ] [ text themeBtnLabel ]
                ]
            ]
        , case cfg.activeSandbox of
            Just preset ->
                viewSandboxTimeline preset

            Nothing ->
                case cfg.activeChapter of
                    Just activeCh ->
                        viewStoryTimeline cfg activeCh

                    Nothing ->
                        text ""
        ]


viewStoryTimeline :
    { a
        | repoState : RepoState
        , completedSteps : Set String
        , completedChapters : Set String
        , copiedCmd : Maybe String
    }
    -> Chapter
    -> Html Msg
viewStoryTimeline cfg activeCh =
    let
        totalChapters =
            List.length Catalog.allChapters

        renderChapter ch =
            let
                isCurrent =
                    ch.id == activeCh.id

                isDone =
                    Set.member ch.id cfg.completedChapters

                isPast =
                    ch.number < activeCh.number
            in
            if isCurrent then
                renderActiveChapter cfg ch

            else
                div
                    [ Attr.class
                        ("tl-chapter"
                            ++ (if isDone then
                                    " is-done"

                                else if isPast then
                                    " is-past"

                                else
                                    " is-locked"
                               )
                        )
                    , Attr.id ("chapter-" ++ ch.id)
                    ]
                    [ span [ Attr.class "tl-chapter-node" ] []
                    , div [ Attr.class "tl-ch-compact" ]
                        [ div []
                            [ span [ Attr.class "tl-ch-kicker mono" ]
                                [ text
                                    ((if isDone then "✓ " else "")
                                        ++ "Chapter "
                                        ++ pad2 ch.number
                                    )
                                ]
                            , div [ Attr.class "tl-ch-compact-title" ] [ text ch.title ]
                            , div [ Attr.class "tl-ch-compact-sub" ] [ text ch.subtitle ]
                            ]
                        , button
                            [ Attr.class "tl-jump-btn mono"
                            , Evt.onClick (JumpToChapter ch.id)
                            ]
                            [ text "[jump]" ]
                        ]
                    ]
    in
    div []
        [ div [ Attr.class "tl-top" ]
            [ div [ Attr.class "tl-eyebrow mono" ]
                [ text (actLabel activeCh.act ++ " · " ++ String.fromInt (Set.size cfg.completedChapters) ++ "/" ++ String.fromInt totalChapters ++ " done") ]
            , h1 [ Attr.class "tl-hero" ] [ text "Learning jj, one real moment at a time." ]
            , p [ Attr.class "tl-sub" ]
                [ text "Work inside the VS Code window on the left. This timeline records every step as you go — scroll back anytime to revisit earlier commands or jump to any chapter." ]
            ]
        , div [ Attr.class "timeline" ]
            (List.map renderChapter Catalog.allChapters)
        ]


renderActiveChapter :
    { a
        | repoState : RepoState
        , completedSteps : Set String
        , completedChapters : Set String
        , copiedCmd : Maybe String
    }
    -> Chapter
    -> Html Msg
renderActiveChapter cfg ch =
    let
        stepCount =
            List.length ch.steps

        -- First step NOT yet completed is the active step
        firstOpenIdx =
            ch.steps
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, s ) -> not (Set.member s.id cfg.completedSteps))
                |> List.head
                |> Maybe.map Tuple.first

        allDone =
            firstOpenIdx == Nothing

        nextChBtn =
            case Catalog.nextChapterAfter ch.id of
                Just next ->
                    button [ Attr.class "tl-next-btn", Evt.onClick AdvanceToNextChapter ]
                        [ text ("Continue to Chapter " ++ pad2 next.number ++ ": " ++ next.title ++ " →") ]

                Nothing ->
                    button [ Attr.class "tl-next-btn", Evt.onClick (OpenSandbox "sandbox-jj-stack") ]
                        [ text "Open Free-Play Sandbox →" ]

        renderStep idx step =
            let
                done =
                    Set.member step.id cfg.completedSteps

                isActive =
                    firstOpenIdx == Just idx

                cmd =
                    step.exampleCmd cfg.repoState
            in
            if done then
                div [ Attr.class "tl-step is-done", Attr.id ("step-" ++ step.id) ]
                    [ span [ Attr.class "tl-dot" ] []
                    , div [ Attr.class "step-row-done" ]
                        [ div [ Attr.class "sd-title" ] [ text ("✓ " ++ step.title) ]
                        , div [ Attr.class "sd-cmd mono" ] [ text cmd ]
                        ]
                    ]

            else if isActive then
                let
                    isCopied =
                        cfg.copiedCmd == Just cmd
                in
                div [ Attr.class "tl-step is-active", Attr.id ("step-" ++ step.id) ]
                    [ span [ Attr.class "tl-dot" ] []
                    , div [ Attr.class "step-card-active" ]
                        [ div [ Attr.class "sca-kicker mono" ]
                            [ text ("Step " ++ String.fromInt (idx + 1) ++ " of " ++ String.fromInt stepCount) ]
                        , div [ Attr.class "sca-title" ] [ text step.title ]
                        , div [ Attr.class "sca-desc" ] [ text step.instruction ]
                        , div [ Attr.class "cmd-block mono" ]
                            [ code [] [ text cmd ]
                            , div [ Attr.class "cmd-btns" ]
                                [ button [ Evt.onClick (CopyCommand cmd) ]
                                    [ text (if isCopied then "copied!" else "copy") ]
                                , button [ Evt.onClick (RunCommand cmd) ]
                                    [ text "run" ]
                                ]
                            ]
                        ]
                    ]

            else
                div [ Attr.class "tl-step", Attr.id ("step-" ++ step.id) ]
                    [ span [ Attr.class "tl-dot" ] []
                    , div [ Attr.class "step-upcoming-title" ] [ text step.title ]
                    ]
    in
    div []
        [ section
            [ Attr.class ("tl-chapter is-current" ++ (if allDone then " is-done" else ""))
            , Attr.id ("chapter-" ++ ch.id)
            ]
            [ span [ Attr.class "tl-chapter-node" ] []
            , div [ Attr.class "tl-ch-meta" ]
                [ span [ Attr.class "tl-ch-kicker mono" ] [ text ("Chapter " ++ pad2 ch.number) ]
                , button [ Attr.class "rewind-btn mono", Evt.onClick RewindChapter ] [ text "[rewind]" ]
                ]
            , h2 [ Attr.class "tl-ch-title" ] [ text ch.title ]
            , p [ Attr.class "tl-ch-story" ] [ text ch.story ]
            , p [ Attr.class "tl-ch-aside" ] [ text ch.gitAside ]
            ]
        , div [ Attr.class "tl-steps-group" ]
            (List.indexedMap renderStep ch.steps
                ++ (if allDone then
                        [ div [ Attr.class "tl-step is-done", Attr.id ("chapter-done-" ++ ch.id) ]
                            [ span [ Attr.class "tl-dot" ] []
                            , div [ Attr.class "chapter-done-card" ]
                                [ div [ Attr.class "cdc-kicker mono" ] [ text "Chapter complete" ]
                                , p [ Attr.class "cdc-note" ] [ text ch.recapNote ]
                                , nextChBtn
                                ]
                            ]
                        ]

                    else
                        []
                   )
            )
        ]


viewSandboxTimeline : SandboxPreset -> Html Msg
viewSandboxTimeline preset =
    div []
        [ div [ Attr.class "tl-top" ]
            [ div [ Attr.class "tl-eyebrow mono" ] [ text ("Free-Play Sandbox · " ++ preset.modeLabel) ]
            , h1 [ Attr.class "tl-hero" ] [ text preset.title ]
            , p [ Attr.class "tl-sub" ] [ text preset.description ]
            , button [ Attr.class "tl-back-link mono", Evt.onClick ExitSandbox ] [ text "← back to chapters" ]
            ]
        , div [ Attr.class "timeline" ]
            (List.map
                (\p ->
                    div
                        [ Attr.class ("tl-chapter" ++ (if p.id == preset.id then " is-current" else " is-locked")) ]
                        [ span [ Attr.class "tl-chapter-node" ] []
                        , div [ Attr.class "tl-ch-compact" ]
                            [ div []
                                [ span [ Attr.class "tl-ch-kicker mono" ] [ text p.modeLabel ]
                                , div [ Attr.class "tl-ch-compact-title" ] [ text p.title ]
                                , div [ Attr.class "tl-ch-compact-sub" ] [ text p.description ]
                                ]
                            , button [ Attr.class "tl-jump-btn mono", Evt.onClick (OpenSandbox p.id) ] [ text "[load]" ]
                            ]
                        ]
                )
                Catalog.sandboxPresets
            )
        , div [ Attr.class "sandbox-cmds mono" ]
            [ div [ Attr.class "sc-head" ] [ text "Quick commands" ]
            , div [ Attr.class "sc-list" ]
                (List.map
                    (\c ->
                        button [ Attr.class "sc-btn", Evt.onClick (RunCommand c) ] [ text c ]
                    )
                    (if preset.modeLabel == "git" then
                        [ "git status", "git log --oneline --all", "git reflog" ]

                     else
                        [ "jj log", "jj st", "jj log -r 'mutable()'", "jj op log", "jj undo" ]
                    )
                )
            ]
        ]


pad2 : Int -> String
pad2 n =
    if n < 10 then
        "0" ++ String.fromInt n

    else
        String.fromInt n
