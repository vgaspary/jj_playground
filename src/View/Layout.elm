module View.Layout exposing (viewRosettaModal)

import Html exposing (Html, button, code, div, h3, table, tbody, td, text, th, thead, tr)
import Html.Attributes as Attr
import Html.Events as Evt
import Json.Decode
import Lessons.Catalog as Catalog
import View.Types exposing (Msg(..))


viewRosettaModal : Html Msg
viewRosettaModal =
    div [ Attr.class "modal-backdrop", Evt.onClick CloseModals ]
        [ div
            [ Attr.class "rosetta-card"
            , Evt.stopPropagationOn "click" (Json.Decode.succeed ( NoOp, True ))
            ]
            [ div [ Attr.class "modal-header" ]
                [ h3 [] [ text "Git → jj Command Reference" ]
                , button [ Attr.class "btn-close", Evt.onClick CloseModals ] [ text "×" ]
                ]
            , div [ Attr.class "rosetta-scroll" ]
                [ table [ Attr.class "rosetta-table" ]
                    [ thead []
                        [ tr []
                            [ th [] [ text "Category" ]
                            , th [] [ text "Git" ]
                            , th [] [ text "jj" ]
                            , th [] [ text "Note" ]
                            ]
                        ]
                    , tbody []
                        (List.map
                            (\row ->
                                tr []
                                    [ td [ Attr.class "ros-cat" ] [ text row.category ]
                                    , td [] [ code [ Attr.class "ros-git mono" ] [ text row.gitCmd ] ]
                                    , td [] [ code [ Attr.class "ros-jj mono" ] [ text row.jjCmd ] ]
                                    , td [ Attr.class "ros-note" ] [ text row.note ]
                                    ]
                            )
                            Catalog.rosettaStone
                        )
                    ]
                ]
            ]
        ]
