module View.Inspector exposing
    ( viewInteractiveRebaseModal
    , viewSplitPickerModal
    )

import Engine.Types exposing (TodoAction(..), TodoItem)
import Html exposing (Html, button, div, h3, option, p, select, span, text)
import Html.Attributes as Attr
import Html.Events as Evt
import View.Types exposing (Msg(..), SplitPickerState)


viewInteractiveRebaseModal : List TodoItem -> Html Msg
viewInteractiveRebaseModal todos =
    let
        actionValue act =
            case act of
                TodoPick ->
                    "pick"

                TodoEdit ->
                    "edit"

                TodoSquash ->
                    "squash"

                TodoFixup ->
                    "fixup"

                TodoDrop ->
                    "drop"

        parseAction s =
            case s of
                "edit" ->
                    TodoEdit

                "squash" ->
                    TodoSquash

                "fixup" ->
                    TodoFixup

                "drop" ->
                    TodoDrop

                _ ->
                    TodoPick
    in
    div [ Attr.class "modal-backdrop" ]
        [ div [ Attr.class "modal-card" ]
            [ div [ Attr.class "modal-header" ]
                [ h3 [] [ text "git rebase -i todo" ]
                , button [ Attr.class "btn-close", Evt.onClick CancelRebaseTodo ] [ text "×" ]
                ]
            , p [ Attr.class "modal-sub" ] [ text "Choose an action for each commit (oldest at top):" ]
            , div [ Attr.class "todo-list" ]
                (List.indexedMap
                    (\idx item ->
                        div [ Attr.class "todo-row" ]
                            [ select
                                [ Attr.class "todo-select mono"
                                , Attr.value (actionValue item.action)
                                , Evt.onInput (\v -> RebaseTodoActionChanged idx (parseAction v))
                                ]
                                [ option [ Attr.value "pick" ] [ text "pick" ]
                                , option [ Attr.value "edit" ] [ text "edit" ]
                                , option [ Attr.value "squash" ] [ text "squash" ]
                                , option [ Attr.value "fixup" ] [ text "fixup" ]
                                , option [ Attr.value "drop" ] [ text "drop" ]
                                ]
                            , span [ Attr.class "todo-sha mono" ] [ text item.commitId ]
                            , span [ Attr.class "todo-msg" ] [ text item.message ]
                            ]
                    )
                    todos
                )
            , div [ Attr.class "modal-actions" ]
                [ button [ Attr.class "btn-secondary", Evt.onClick CancelRebaseTodo ] [ text "Abort" ]
                , button [ Attr.class "btn-primary", Evt.onClick ApplyRebaseTodo ] [ text "Start Rebase" ]
                ]
            ]
        ]


viewSplitPickerModal : SplitPickerState -> Html Msg
viewSplitPickerModal picker =
    div [ Attr.class "modal-backdrop" ]
        [ div [ Attr.class "modal-card" ]
            [ div [ Attr.class "modal-header" ]
                [ h3 [] [ text ("jj split (" ++ String.left 4 picker.commitId ++ ")") ]
                , button [ Attr.class "btn-close", Evt.onClick CancelSplit ] [ text "×" ]
                ]
            , p [ Attr.class "modal-sub" ] [ text "Select the files to move into the FIRST commit:" ]
            , div [ Attr.class "split-file-list" ]
                (List.map
                    (\path ->
                        let
                            checked =
                                List.member path picker.selected
                        in
                        button
                            [ Attr.class ("split-file-row" ++ (if checked then " is-selected" else ""))
                            , Evt.onClick (ToggleSplitFile path)
                            ]
                            [ span [] [ text (if checked then "☑" else "☐") ]
                            , span [ Attr.class "mono" ] [ text path ]
                            ]
                    )
                    picker.files
                )
            , div [ Attr.class "modal-actions" ]
                [ button [ Attr.class "btn-secondary", Evt.onClick CancelSplit ] [ text "Cancel" ]
                , button
                    [ Attr.class "btn-primary"
                    , Attr.disabled (List.isEmpty picker.selected || List.length picker.selected == List.length picker.files)
                    , Evt.onClick ConfirmSplit
                    ]
                    [ text "Split Commit" ]
                ]
            ]
        ]
