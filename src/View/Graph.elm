module View.Graph exposing (viewGraphCanvas)

import Dict exposing (Dict)
import Engine.Git as Git exposing (GitHead(..), GitRepo)
import Engine.Jj as Jj exposing (JjRepo)
import Engine.Shell exposing (RepoState(..))
import Engine.Types exposing (fileTreeHasConflicts)
import Html exposing (Html, div, span, text)
import Html.Attributes as Attr
import Set
import Svg exposing (Svg)
import Svg.Attributes as SAttr
import Svg.Events as SEvt
import Svg.Keyed
import View.Types exposing (Msg(..))


type alias LayoutNode =
    { key : String
    , shortId : String
    , idPrefixLen : Int
    , commitId : String
    , parents : List String
    , title : String
    , badges : List Badge
    , isWorkingCopy : Bool
    , isImmutable : Bool
    , isEmpty : Bool
    , hasConflict : Bool
    , isJj : Bool
    , lane : Int
    , row : Int
    , x : Float
    , y : Float
    }


type alias Badge =
    { label : String
    , kind : BadgeKind
    }


type BadgeKind
    = BadgeHead
    | BadgeBranch
    | BadgeRemote
    | BadgeBookmark
    | BadgeConflict


viewGraphCanvas : RepoState -> Maybe String -> Html Msg
viewGraphCanvas repoState selectedId =
    case repoState of
        InGit git ->
            div [ Attr.class "graph-canvas" ]
                [ viewQuietGitBar git
                , viewGitRebaseBanner git
                , viewSvgDag (layoutGit git) selectedId True
                ]

        InJj jj ->
            div [ Attr.class "graph-canvas" ]
                [ viewQuietJjBar jj False
                , viewSvgDag (layoutJj jj) selectedId False
                ]

        InColocated col ->
            case col.jj of
                Just jj ->
                    div [ Attr.class "graph-canvas" ]
                        [ viewQuietJjBar jj True
                        , viewSvgDag (layoutJj jj) selectedId False
                        ]

                Nothing ->
                    div [ Attr.class "graph-canvas" ]
                        [ viewQuietGitBar col.git
                        , div [ Attr.class "canvas-note" ]
                            [ text "Plain Git repository — run "
                            , span [ Attr.class "mono-code" ] [ text "jj git init --colocate" ]
                            , text " to attach jj."
                            ]
                        , viewSvgDag (layoutGit col.git) selectedId True
                        ]


viewQuietGitBar : GitRepo -> Html Msg
viewQuietGitBar git =
    let
        dirty =
            List.length (Git.dirtyFiles git)

        staged =
            List.length (Git.stagedFiles git)

        conflicts =
            List.length (Git.conflictedFiles git)

        stashes =
            List.length git.stashes

        headDetached =
            case git.head of
                Detached id ->
                    Just id

                Attached _ ->
                    Nothing

        chips =
            List.filterMap identity
                [ if conflicts > 0 then
                    Just (span [ Attr.class "quiet-stat stat-conflict" ] [ text (String.fromInt conflicts ++ " conflict") ])

                  else
                    Nothing
                , if dirty > 0 then
                    Just (span [ Attr.class "quiet-stat stat-git" ] [ text (String.fromInt dirty ++ " unstaged") ])

                  else
                    Nothing
                , if staged > 0 then
                    Just (span [ Attr.class "quiet-stat stat-ok" ] [ text (String.fromInt staged ++ " staged") ])

                  else
                    Nothing
                , if stashes > 0 then
                    Just (span [ Attr.class "quiet-stat stat-warn" ] [ text (String.fromInt stashes ++ " stashed") ])

                  else
                    Nothing
                , headDetached
                    |> Maybe.map (\id -> span [ Attr.class "quiet-stat stat-warn mono-code" ] [ text ("detached HEAD@" ++ id) ])
                ]
    in
    div [ Attr.class "canvas-topbar" ]
        [ span [ Attr.class "canvas-label" ]
            [ text
                (if List.isEmpty chips then
                    "Git · working tree clean"

                 else
                    "Git"
                )
            ]
        , div [ Attr.class "canvas-stats" ] chips
        ]


viewGitRebaseBanner : GitRepo -> Html Msg
viewGitRebaseBanner git =
    case git.rebaseState of
        Nothing ->
            text ""

        Just rs ->
            div [ Attr.class "rebase-banner" ]
                [ span [ Attr.class "alert-dot" ] []
                , text
                    (if rs.conflicted then
                        "Rebase halted on conflict — resolve, 'git add <file>', then 'git rebase --continue' (or '--abort')."

                     else if rs.isInteractiveEdit then
                        "Rebase paused for edit — amend, then 'git rebase --continue'."

                     else
                        "Rebase in progress onto " ++ rs.onto
                    )
                ]


viewQuietJjBar : JjRepo -> Bool -> Html Msg
viewQuietJjBar jj isColocated =
    let
        conflictCount =
            Dict.values jj.commits
                |> List.filter (\c -> fileTreeHasConflicts c.files)
                |> List.length
    in
    div [ Attr.class "canvas-topbar" ]
        [ span [ Attr.class "canvas-label" ]
            [ text
                (if isColocated then
                    "jj + git synced · click any commit to inspect"

                 else
                    "jj · click any commit to inspect"
                )
            ]
        , div [ Attr.class "canvas-stats" ]
            [ if conflictCount > 0 then
                span [ Attr.class "quiet-stat stat-conflict" ]
                    [ text (String.fromInt conflictCount ++ " conflicted commit(s)") ]

              else
                text ""
            ]
        ]



-- LAYOUT


rowHeight : Float
rowHeight =
    72.0


laneWidth : Float
laneWidth =
    68.0


leftPad : Float
leftPad =
    54.0


topPad : Float
topPad =
    52.0


layoutGit : GitRepo -> List LayoutNode
layoutGit git =
    let
        commits =
            Git.topoSortNewestFirst git

        headId =
            Git.headCommitId git

        laneMap =
            assignLanes (List.map (\c -> ( c.id, c.parents )) commits)

        badgesFor cid =
            let
                headB =
                    case git.head of
                        Attached b ->
                            if Dict.get b git.branches == Just cid then
                                [ { label = "HEAD → " ++ b, kind = BadgeHead } ]

                            else
                                []

                        Detached h ->
                            if h == cid then
                                [ { label = "HEAD", kind = BadgeHead } ]

                            else
                                []

                branches =
                    Dict.toList git.branches
                        |> List.filterMap
                            (\( name, t ) ->
                                if t == cid && git.head /= Attached name then
                                    Just { label = name, kind = BadgeBranch }

                                else
                                    Nothing
                            )

                remotes =
                    Dict.toList git.remoteBranches
                        |> List.filterMap
                            (\( name, t ) ->
                                if t == cid then
                                    Just { label = name, kind = BadgeRemote }

                                else
                                    Nothing
                            )
            in
            headB ++ branches ++ remotes
    in
    List.indexedMap
        (\row c ->
            let
                lane =
                    Dict.get c.id laneMap |> Maybe.withDefault 0
            in
            { key = c.id
            , shortId = c.id
            , idPrefixLen = String.length c.id
            , commitId = ""
            , parents = c.parents
            , title = c.message
            , badges = badgesFor c.id
            , isWorkingCopy = c.id == headId
            , isImmutable = False
            , isEmpty = False
            , hasConflict = False
            , isJj = False
            , lane = lane
            , row = row
            , x = leftPad + toFloat lane * laneWidth
            , y = topPad + toFloat row * rowHeight
            }
        )
        commits


layoutJj : JjRepo -> List LayoutNode
layoutJj jj =
    let
        commits =
            Jj.topoSortNewestFirst jj

        prefixes =
            Jj.shortestPrefixes jj

        laneMap =
            assignLanes (List.map (\c -> ( c.changeId, c.parents )) commits)

        badgesFor c =
            let
                locals =
                    Dict.toList jj.bookmarks
                        |> List.filterMap
                            (\( name, t ) ->
                                if t == c.changeId then
                                    Just { label = name, kind = BadgeBookmark }

                                else
                                    Nothing
                            )

                remotes =
                    Dict.toList jj.remoteBookmarks
                        |> List.filterMap
                            (\( name, t ) ->
                                if t == c.changeId then
                                    Just { label = name, kind = BadgeRemote }

                                else
                                    Nothing
                            )

                conflictB =
                    if fileTreeHasConflicts c.files then
                        [ { label = "conflict", kind = BadgeConflict } ]

                    else
                        []
            in
            locals ++ remotes ++ conflictB
    in
    List.indexedMap
        (\row c ->
            let
                lane =
                    Dict.get c.changeId laneMap |> Maybe.withDefault 0

                pfxLen =
                    Dict.get c.changeId prefixes |> Maybe.withDefault 2
            in
            { key = c.changeId
            , shortId = c.changeId
            , idPrefixLen = pfxLen
            , commitId = String.left 7 c.commitId
            , parents = c.parents
            , title =
                if c.description == "" then
                    "(no description set)"

                else
                    c.description
            , badges = badgesFor c
            , isWorkingCopy = c.changeId == jj.workingCopyId
            , isImmutable = c.immutable
            , isEmpty = Jj.isCommitEmpty c jj
            , hasConflict = fileTreeHasConflicts c.files
            , isJj = True
            , lane = lane
            , row = row
            , x = leftPad + toFloat lane * laneWidth
            , y = topPad + toFloat row * rowHeight
            }
        )
        commits


assignLanes : List ( String, List String ) -> Dict String Int
assignLanes items =
    let
        findFreeLane used =
            let
                try n =
                    if Set.member n used then
                        try (n + 1)

                    else
                        n
            in
            try 0

        step ( id, parents ) ( lanes, usedLanes ) =
            let
                myLane =
                    case Dict.get id lanes of
                        Just l ->
                            l

                        Nothing ->
                            findFreeLane usedLanes

                nextLanes0 =
                    Dict.insert id myLane lanes

                nextUsed0 =
                    Set.insert myLane usedLanes

                assignParents ps ( ls, us ) isFirst =
                    case ps of
                        [] ->
                            ( ls, us )

                        p :: rest ->
                            if Dict.member p ls then
                                assignParents rest ( ls, us ) False

                            else if isFirst then
                                assignParents rest ( Dict.insert p myLane ls, us ) False

                            else
                                let
                                    free =
                                        findFreeLane us
                                in
                                assignParents rest ( Dict.insert p free ls, Set.insert free us ) False
            in
            assignParents parents ( nextLanes0, nextUsed0 ) True
    in
    List.foldl step ( Dict.empty, Set.empty ) items
        |> Tuple.first



-- SVG RENDERING (theme-aware via CSS classes)


laneCountColorClass : Bool -> Int -> String
laneCountColorClass isGit lane =
    if isGit && lane == 0 then
        "lane-git"

    else
        "lane-" ++ String.fromInt (modBy 5 lane)


viewSvgDag : List LayoutNode -> Maybe String -> Bool -> Html Msg
viewSvgDag nodes selectedId isGit =
    let
        nodeByKey =
            List.foldl (\n acc -> Dict.insert n.key n acc) Dict.empty nodes

        maxLane =
            List.map .lane nodes |> List.maximum |> Maybe.withDefault 0

        rowCount =
            List.length nodes

        svgHeight =
            max 260 (topPad + toFloat rowCount * rowHeight + 36)

        svgWidth =
            max 520 (leftPad + toFloat (maxLane + 1) * laneWidth + 460)

        labelColumnX =
            leftPad + toFloat (maxLane + 1) * laneWidth + 16

        edges =
            List.concatMap
                (\child ->
                    List.filterMap
                        (\pKey ->
                            Dict.get pKey nodeByKey
                                |> Maybe.map (\parent -> renderEdge isGit child parent)
                        )
                        child.parents
                )
                nodes

        keyedNodes =
            List.map
                (\n ->
                    ( n.key
                    , renderNode isGit (selectedId == Just n.key) labelColumnX n
                    )
                )
                nodes
    in
    div [ Attr.class "dag-scroll" ]
        [ Svg.svg
            [ SAttr.class "dag-svg"
            , SAttr.width (String.fromFloat svgWidth)
            , SAttr.height (String.fromFloat svgHeight)
            , SAttr.viewBox ("0 0 " ++ String.fromFloat svgWidth ++ " " ++ String.fromFloat svgHeight)
            ]
            [ Svg.Keyed.node "g" [ SAttr.class "dag-edges" ] edges
            , Svg.Keyed.node "g" [ SAttr.class "dag-nodes" ] keyedNodes
            ]
        ]


renderEdge : Bool -> LayoutNode -> LayoutNode -> ( String, Svg Msg )
renderEdge isGit child parent =
    let
        edgeKey =
            child.key ++ "->" ++ parent.key

        x1 =
            child.x

        y1 =
            child.y

        x2 =
            parent.x

        y2 =
            parent.y

        midY =
            (y1 + y2) / 2

        d =
            if x1 == x2 then
                "M " ++ f x1 ++ " " ++ f y1 ++ " L " ++ f x2 ++ " " ++ f y2

            else
                "M "
                    ++ f x1
                    ++ " "
                    ++ f y1
                    ++ " C "
                    ++ f x1
                    ++ " "
                    ++ f midY
                    ++ ", "
                    ++ f x2
                    ++ " "
                    ++ f midY
                    ++ ", "
                    ++ f x2
                    ++ " "
                    ++ f y2

        laneCls =
            laneCountColorClass isGit (max child.lane parent.lane)
    in
    ( edgeKey
    , Svg.path
        [ SAttr.d d
        , SAttr.class ("dag-edge " ++ laneCls)
        , SAttr.strokeWidth "2"
        , SAttr.fill "none"
        ]
        []
    )


renderNode : Bool -> Bool -> Float -> LayoutNode -> Svg Msg
renderNode isGit isSelected labelColX node =
    let
        roleCls =
            if node.hasConflict then
                "node-conflict"

            else if node.isWorkingCopy then
                if isGit then
                    "node-wc-git"

                else
                    "node-wc-jj"

            else if node.isImmutable then
                "node-immutable"

            else
                laneCountColorClass isGit node.lane

        nodeGlyph =
            if node.isWorkingCopy && not isGit then
                "@"

            else if node.hasConflict then
                "×"

            else if node.isImmutable then
                "◆"

            else
                ""

        textOffsetX =
            labelColX - node.x

        badgeEls =
            renderBadges (textOffsetX + 148) -10 node.badges

        idLabel =
            if node.isJj then
                [ Svg.tspan [ SAttr.class "dag-change-prefix" ] [ Svg.text (String.left node.idPrefixLen node.shortId) ]
                , Svg.tspan [ SAttr.class "dag-change-suffix" ] [ Svg.text (String.dropLeft node.idPrefixLen node.shortId) ]
                , Svg.tspan [ SAttr.class "dag-commit-id" ] [ Svg.text ("  " ++ node.commitId) ]
                ]

            else
                [ Svg.tspan [ SAttr.class "dag-git-sha" ] [ Svg.text node.shortId ] ]

        emptyTag =
            if node.isJj && node.isEmpty then
                " (empty)"

            else
                ""

        transformStyle =
            "transform: translate(" ++ f node.x ++ "px, " ++ f node.y ++ "px)"
    in
    Svg.g
        [ SAttr.class
            ("commit-node "
                ++ roleCls
                ++ (if isSelected then
                        " is-selected"

                    else
                        ""
                   )
            )
        , SAttr.style transformStyle
        , SEvt.onClick (SelectCommit node.key)
        ]
        ([ Svg.rect
            [ SAttr.x (f (textOffsetX - 10))
            , SAttr.y "-22"
            , SAttr.width "440"
            , SAttr.height "44"
            , SAttr.rx "8"
            , SAttr.class "dag-row-bg"
            ]
            []
         , if node.isWorkingCopy || node.hasConflict then
            Svg.circle
                [ SAttr.r "18"
                , SAttr.class
                    (if node.hasConflict then
                        "dag-halo dag-halo-conflict"

                     else
                        "dag-halo dag-halo-wc"
                    )
                , SAttr.fill "none"
                , SAttr.strokeWidth "1.5"
                ]
                []

           else
            Svg.text ""
         , Svg.circle
            [ SAttr.r "12"
            , SAttr.class "dag-circle"
            , SAttr.strokeWidth "2.2"
            ]
            []
         , if nodeGlyph /= "" then
            Svg.text_
                [ SAttr.x "0"
                , SAttr.y "4.5"
                , SAttr.textAnchor "middle"
                , SAttr.class "dag-glyph"
                ]
                [ Svg.text nodeGlyph ]

           else
            Svg.text ""
         , Svg.text_
            [ SAttr.x (f textOffsetX)
            , SAttr.y "-4"
            , SAttr.class "dag-id-line"
            ]
            idLabel
         , Svg.text_
            [ SAttr.x (f textOffsetX)
            , SAttr.y "14"
            , SAttr.class
                ("dag-desc-line"
                    ++ (if String.startsWith "(" node.title then
                            " is-muted"

                        else
                            ""
                       )
                )
            ]
            [ Svg.text (truncate 44 (node.title ++ emptyTag)) ]
         ]
            ++ badgeEls
        )


renderBadges : Float -> Float -> List Badge -> List (Svg Msg)
renderBadges startX y badges =
    let
        step b ( x, els ) =
            let
                w =
                    toFloat (String.length b.label) * 6.5 + 14

                cls =
                    case b.kind of
                        BadgeHead ->
                            "dag-badge badge-head"

                        BadgeBranch ->
                            "dag-badge badge-branch"

                        BadgeRemote ->
                            "dag-badge badge-remote"

                        BadgeBookmark ->
                            "dag-badge badge-bookmark"

                        BadgeConflict ->
                            "dag-badge badge-conflict"

                el =
                    Svg.g [ SAttr.transform ("translate(" ++ f x ++ "," ++ f y ++ ")") ]
                        [ Svg.rect
                            [ SAttr.width (f w)
                            , SAttr.height "16"
                            , SAttr.y "-7"
                            , SAttr.rx "4"
                            , SAttr.class cls
                            ]
                            []
                        , Svg.text_
                            [ SAttr.x (f (w / 2))
                            , SAttr.y "4"
                            , SAttr.textAnchor "middle"
                            , SAttr.class "dag-badge-text"
                            ]
                            [ Svg.text b.label ]
                        ]
            in
            ( x + w + 6, el :: els )
    in
    List.foldl step ( startX, [] ) badges
        |> Tuple.second
        |> List.reverse


truncate : Int -> String -> String
truncate maxLen s =
    if String.length s <= maxLen then
        s

    else
        String.left (maxLen - 1) s ++ "…"


f : Float -> String
f =
    String.fromFloat
