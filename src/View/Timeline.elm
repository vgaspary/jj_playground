module View.Timeline exposing (viewTimelineColumn)

import Engine.Shell exposing (RepoState)
import Html exposing (Html, a, button, code, div, h1, main_, p, span, text)
import Html.Attributes as Attr
import Html.Events as Evt
import Lessons.Catalog as Catalog
import Lessons.Types exposing (Chapter, actLabel)
import Set exposing (Set)
import View.Types exposing (Msg(..), Theme(..))


viewTimelineColumn :
    { activeChapter : Maybe Chapter
    , isComplete : Bool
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
    main_ [ Attr.class "timeline-col mono" ]
        [ div [ Attr.class "ck-util-row" ]
            [ span [ Attr.class "ck-brand" ] [ text "jj playground" ]
            , div [ Attr.class "ck-util-links" ]
                [ button [ Attr.class "ck-util-btn", Evt.onClick ToggleRosettaModal ] [ text "[git→jj]" ]
                , button [ Attr.class "ck-util-btn ck-theme-btn", Evt.onClick ToggleTheme ] [ text themeBtnLabel ]
                ]
            ]
        , if cfg.isComplete then
            viewCourseComplete cfg

          else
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
viewStoryTimeline cfg ch =
    let
        totalChapters =
            List.length Catalog.allChapters

        firstOpenIdx =
            ch.steps
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, s ) -> not (Set.member s.id cfg.completedSteps))
                |> List.head
                |> Maybe.map Tuple.first

        allDone =
            firstOpenIdx == Nothing

        doneSteps =
            ch.steps
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, s ) -> Set.member s.id cfg.completedSteps)

        upcomingSteps =
            case firstOpenIdx of
                Just activeIdx ->
                    ch.steps
                        |> List.indexedMap Tuple.pair
                        |> List.filter (\( i, s ) -> i > activeIdx && not (Set.member s.id cfg.completedSteps))

                Nothing ->
                    []

        activeStepBlock =
            case firstOpenIdx of
                Just activeIdx ->
                    case List.drop activeIdx ch.steps |> List.head of
                        Just step ->
                            let
                                cmd =
                                    step.exampleCmd cfg.repoState

                                isCopied =
                                    cfg.copiedCmd == Just cmd
                            in
                            div [ Attr.class "ck-active-box", Attr.id ("step-" ++ step.id) ]
                                [ div [ Attr.class "ck-active-title" ]
                                    [ span [ Attr.class "ck-prompt-arrow" ] [ text "> " ]
                                    , text step.title
                                    ]
                                , div [ Attr.class "ck-active-desc" ] [ text step.instruction ]
                                , div [ Attr.class "ck-cmd" ]
                                    [ code []
                                        [ span [ Attr.class "ck-cmd-sigil" ] [ text "$ " ]
                                        , text cmd
                                        ]
                                    , span [ Attr.class "ck-acts" ]
                                        [ button
                                            [ Attr.class ("ck-act-btn" ++ (if isCopied then " is-copied" else ""))
                                            , Evt.onClick (CopyCommand cmd)
                                            ]
                                            [ text (if isCopied then "[copied]" else "[copy]") ]
                                        , button
                                            [ Attr.class "ck-act-btn"
                                            , Evt.onClick (RunCommand cmd)
                                            ]
                                            [ text "[run]" ]
                                        ]
                                    ]
                                ]

                        Nothing ->
                            text ""

                Nothing ->
                    let
                        nextBtn =
                            case Catalog.nextChapterAfter ch.id of
                                Just next ->
                                    button [ Attr.class "ck-next-btn", Evt.onClick AdvanceToNextChapter ]
                                        [ text ("continue to chapter " ++ pad2 next.number ++ ": " ++ next.title ++ " →") ]

                                Nothing ->
                                    button [ Attr.class "ck-next-btn", Evt.onClick AdvanceToNextChapter ]
                                        [ text "finish & install jj →" ]
                    in
                    div [ Attr.class "ck-done-box", Attr.id ("chapter-done-" ++ ch.id) ]
                        [ div [ Attr.class "ck-done-kicker" ] [ text "✓ chapter complete" ]
                        , p [ Attr.class "ck-done-note" ] [ text ch.recapNote ]
                        , nextBtn
                        ]

        nextLabelHtml =
            case Catalog.nextChapterAfter ch.id of
                Just next ->
                    button [ Attr.class "ck-bar-next", Evt.onClick (JumpToChapter next.id) ]
                        [ text ("next: " ++ pad2 next.number ++ " " ++ next.title ++ " →") ]

                Nothing ->
                    button [ Attr.class "ck-bar-next", Evt.onClick AdvanceToNextChapter ]
                        [ text "finish →" ]

        renderSeg segCh =
            let
                isCur =
                    segCh.id == ch.id

                isDone =
                    Set.member segCh.id cfg.completedChapters
            in
            button
                [ Attr.class
                    ("ck-seg"
                        ++ (if isCur then
                                " is-cur"

                            else if isDone then
                                " is-done"

                            else
                                ""
                           )
                    )
                , Attr.title (pad2 segCh.number ++ " " ++ segCh.title)
                , Attr.attribute "aria-label" ("Jump to chapter " ++ String.fromInt segCh.number ++ ": " ++ segCh.title)
                , Evt.onClick (JumpToChapter segCh.id)
                ]
                []
    in
    div [ Attr.class "ck", Attr.id ("chapter-" ++ ch.id) ]
        [ div [ Attr.class "ck-kicker-row" ]
            [ span [ Attr.class "ck-kicker" ]
                [ text
                    ("chapter "
                        ++ pad2 ch.number
                        ++ " / "
                        ++ String.fromInt totalChapters
                        ++ " · "
                        ++ actLabel ch.act
                    )
                ]
            , button [ Attr.class "ck-util-btn", Evt.onClick RewindChapter ] [ text "[rewind]" ]
            ]
        , h1 [ Attr.class "ck-title" ] [ text ch.title ]
        , p [ Attr.class "ck-story" ] [ text ch.story ]
        , if List.isEmpty doneSteps then
            text ""

          else
            div [ Attr.class "ck-list ck-done-list" ]
                (List.map
                    (\( _, step ) ->
                        div [ Attr.class "ck-item done", Attr.id ("step-" ++ step.id) ]
                            [ span [ Attr.class "ck-box" ] [ text "[x]" ]
                            , span [ Attr.class "ck-done-text" ]
                                [ text step.title
                                , span [ Attr.class "ck-done-cmd" ] [ text (" · " ++ step.exampleCmd cfg.repoState) ]
                                ]
                            ]
                    )
                    doneSteps
                )
        , activeStepBlock
        , if List.isEmpty upcomingSteps || allDone then
            text ""

          else
            div [ Attr.class "ck-list ck-later-list" ]
                (List.map
                    (\( _, step ) ->
                        div [ Attr.class "ck-item later", Attr.id ("step-" ++ step.id) ]
                            [ span [ Attr.class "ck-box" ] [ text "[ ]" ]
                            , span [] [ text step.title ]
                            ]
                    )
                    upcomingSteps
                )
        , div [ Attr.class "ck-bar" ] (List.map renderSeg Catalog.allChapters)
        , div [ Attr.class "ck-bar-label" ]
            [ span [] [ text (pad2 ch.number ++ " " ++ ch.title) ]
            , nextLabelHtml
            ]
        , div [ Attr.class "ck-aside" ]
            [ span [ Attr.class "ck-aside-tag" ] [ text "git aside: " ]
            , text ch.gitAside
            ]
        , viewChapterIndex (Just ch.id) cfg.completedChapters
        ]


viewCourseComplete :
    { a
        | completedChapters : Set String
        , copiedCmd : Maybe String
    }
    -> Html Msg
viewCourseComplete cfg =
    let
        total =
            List.length Catalog.allChapters

        renderInstallCmd cmd =
            let
                isCopied =
                    cfg.copiedCmd == Just cmd
            in
            div [ Attr.class "ck-install-row" ]
                [ code []
                    [ span [ Attr.class "ck-cmd-sigil" ] [ text "$ " ]
                    , text cmd
                    ]
                , button
                    [ Attr.class ("ck-act-btn" ++ (if isCopied then " is-copied" else ""))
                    , Evt.onClick (CopyCommand cmd)
                    ]
                    [ text (if isCopied then "[copied]" else "[copy]") ]
                ]
    in
    div [ Attr.class "ck" ]
        [ div [ Attr.class "ck-kicker-row" ]
            [ span [ Attr.class "ck-kicker" ]
                [ text (String.fromInt total ++ " / " ++ String.fromInt total ++ " · complete") ]
            , button [ Attr.class "ck-util-btn ck-back-btn", Evt.onClick RewindChapter ] [ text "[restart]" ]
            ]
        , h1 [ Attr.class "ck-title" ] [ text "You're ready for real jj." ]
        , p [ Attr.class "ck-story" ]
            [ text "Thanks for playing through all 12 chapters. Try running jj git init --colocate inside any real Git repo — your teammates won't even notice, and rm -rf .jj is always a clean exit." ]
        , div [ Attr.class "ck-active-box" ]
            [ div [ Attr.class "ck-active-title" ]
                [ span [ Attr.class "ck-prompt-arrow" ] [ text "> " ]
                , text "Install Jujutsu (jj)"
                ]
            , div [ Attr.class "ck-install-list" ]
                [ renderInstallCmd "brew install jj"
                , renderInstallCmd "cargo binstall --strategies crate-meta-data jj-cli"
                , renderInstallCmd "pacman -S jujutsu"
                ]
            , div [ Attr.class "ck-ext-links" ]
                [ a
                    [ Attr.class "ck-ext-link"
                    , Attr.href "https://github.com/jj-vcs/jj"
                    , Attr.target "_blank"
                    , Attr.rel "noopener noreferrer"
                    ]
                    [ text "[github.com/jj-vcs/jj ↗]" ]
                , a
                    [ Attr.class "ck-ext-link"
                    , Attr.href "https://jj-vcs.github.io/jj/latest/install-and-setup/"
                    , Attr.target "_blank"
                    , Attr.rel "noopener noreferrer"
                    ]
                    [ text "[install & docs ↗]" ]
                ]
            ]
        , viewChapterIndex Nothing cfg.completedChapters
        ]


viewChapterIndex : Maybe String -> Set String -> Html Msg
viewChapterIndex activeId completedChapters =
    let
        renderIndexRow rowCh =
            let
                isCur =
                    activeId == Just rowCh.id

                isDone =
                    Set.member rowCh.id completedChapters

                marker =
                    if isDone then
                        span [ Attr.class "ck-idx-box is-done" ] [ text "[x]" ]

                    else if isCur then
                        span [ Attr.class "ck-idx-box is-cur" ] [ text "[>]" ]

                    else
                        span [ Attr.class "ck-idx-box" ] [ text "[ ]" ]
            in
            button
                [ Attr.class
                    ("ck-index-row"
                        ++ (if isCur then
                                " is-cur"

                            else if isDone then
                                " is-done"

                            else
                                ""
                           )
                    )
                , Evt.onClick (JumpToChapter rowCh.id)
                ]
                [ marker
                , span [ Attr.class "ck-idx-num" ] [ text (pad2 rowCh.number) ]
                , span [ Attr.class "ck-idx-title" ] [ text rowCh.title ]
                ]
    in
    div [ Attr.class "ck-index" ]
        [ div [ Attr.class "ck-index-head" ] [ text "── chapters ──" ]
        , div [ Attr.class "ck-index-list" ] (List.map renderIndexRow Catalog.allChapters)
        ]


pad2 : Int -> String
pad2 n =
    if n < 10 then
        "0" ++ String.fromInt n

    else
        String.fromInt n
