module Engine.Merge exposing
    ( formatConflictMarkers
    , hasConflictMarkers
    , mergeFileTrees
    , mergeThreeWay
    , treesEqual
    , unifiedDiff
    )

import Array exposing (Array)
import Dict exposing (Dict)
import Engine.Types
    exposing
        ( ConflictData
        , FileState(..)
        , FileTree
        , RepoMode(..)
        , TermLine
        , ansi
        , bold
        , AnsiColor(..)
        )
import Set


{-| Fast equality check on FileTree.
-}
treesEqual : FileTree -> FileTree -> Bool
treesEqual a b =
    Dict.toList a == Dict.toList b


{-| Detect unresolved Git or jj conflict markers inside edited text.
-}
hasConflictMarkers : String -> Bool
hasConflictMarkers text =
    String.lines text
        |> List.any
            (\line ->
                String.startsWith "<<<<<<< " line
                    || String.startsWith ">>>>>>> " line
                    || line == "======="
                    || String.startsWith "%%%%%%% " line
                    || String.startsWith "+++++++ " line
            )


{-| Format a conflict according to the active VCS mode.
-}
formatConflictMarkers : RepoMode -> ConflictData -> String
formatConflictMarkers mode c =
    Engine.Types.fileToDisplayText mode (Conflict c)


{-| 3-way merge of a single text file with line-level merge for clean non-overlapping edits.
-}
mergeThreeWay :
    { base : String
    , left : String
    , right : String
    , leftLabel : String
    , rightLabel : String
    }
    -> FileState
mergeThreeWay { base, left, right, leftLabel, rightLabel } =
    if left == right then
        Clean left

    else if left == base then
        Clean right

    else if right == base then
        Clean left

    else
        case lineMerge3 base left right of
            Just merged ->
                Clean merged

            Nothing ->
                Conflict
                    { base = base
                    , left = left
                    , right = right
                    , leftLabel = leftLabel
                    , rightLabel = rightLabel
                    }


{-| Attempt a line-level 3-way merge.
Returns Just mergedText if all changed regions are disjoint or identical;
returns Nothing if any region has overlapping incompatible changes.
-}
lineMerge3 : String -> String -> String -> Maybe String
lineMerge3 baseStr leftStr rightStr =
    let
        baseLines =
            if baseStr == "" then
                Array.empty

            else
                Array.fromList (String.lines baseStr)

        leftLines =
            if leftStr == "" then
                Array.empty

            else
                Array.fromList (String.lines leftStr)

        rightLines =
            if rightStr == "" then
                Array.empty

            else
                Array.fromList (String.lines rightStr)

        baseLen =
            Array.length baseLines

        leftHunks =
            diffHunks baseLines leftLines

        rightHunks =
            diffHunks baseLines rightLines
    in
    combineHunks baseLines baseLen leftHunks rightHunks


type alias Hunk =
    { start : Int -- inclusive in base
    , end : Int -- exclusive in base
    , replacement : List String
    }


{-| Simple prefix/suffix-stripped single-region or LCS-anchored hunk extraction.
Uses LCS to split changes into separate non-overlapping hunks so editing line 1
and line 10 independently merges cleanly!
-}
diffHunks : Array String -> Array String -> List Hunk
diffHunks base target =
    let
        bList =
            Array.toList base

        tList =
            Array.toList target

        anchors =
            lcsAnchors base target

        buildHunks bPos tPos remaining acc =
            case remaining of
                [] ->
                    let
                        bEnd =
                            Array.length base

                        tEnd =
                            Array.length target
                    in
                    if bPos == bEnd && tPos == tEnd then
                        List.reverse acc

                    else
                        List.reverse
                            ({ start = bPos
                             , end = bEnd
                             , replacement = List.take (tEnd - tPos) (List.drop tPos tList)
                             }
                                :: acc
                            )

                ( bi, ti ) :: rest ->
                    if bi == bPos && ti == tPos then
                        buildHunks (bPos + 1) (tPos + 1) rest acc

                    else
                        let
                            hunk =
                                { start = bPos
                                , end = bi
                                , replacement = List.take (ti - tPos) (List.drop tPos tList)
                                }
                        in
                        buildHunks (bi + 1) (ti + 1) rest (hunk :: acc)
    in
    if bList == tList then
        []

    else
        buildHunks 0 0 anchors []


{-| Compute LCS index pairs (baseIdx, targetIdx) with DP table.
Bounded cleanly for toy repo files (typically < 100 lines).
-}
lcsAnchors : Array String -> Array String -> List ( Int, Int )
lcsAnchors a b =
    let
        m =
            Array.length a

        n =
            Array.length b

        -- For very large files fall back to single-span diff
        fillCell i j dp =
            let
                ai =
                    Array.get (i - 1) a

                bj =
                    Array.get (j - 1) b

                val =
                    if ai == bj && ai /= Nothing then
                        getDp (i - 1) (j - 1) dp + 1

                    else
                        max (getDp (i - 1) j dp) (getDp i (j - 1) dp)
            in
            Dict.insert ( i, j ) val dp

        getDp i j dp =
            Dict.get ( i, j ) dp |> Maybe.withDefault 0

        dpTable =
            List.foldl
                (\i acc1 ->
                    List.foldl
                        (\j acc2 -> fillCell i j acc2)
                        acc1
                        (List.range 1 n)
                )
                Dict.empty
                (List.range 1 m)

        backtrack i j acc =
            if i == 0 || j == 0 then
                acc

            else if Array.get (i - 1) a == Array.get (j - 1) b then
                backtrack (i - 1) (j - 1) (( i - 1, j - 1 ) :: acc)

            else if getDp (i - 1) j dpTable >= getDp i (j - 1) dpTable then
                backtrack (i - 1) j acc

            else
                backtrack i (j - 1) acc
    in
    if m * n > 4000 then
        []

    else
        backtrack m n []


combineHunks : Array String -> Int -> List Hunk -> List Hunk -> Maybe String
combineHunks base baseLen leftHunks rightHunks =
    let
        sliceBase s e =
            Array.slice s e base |> Array.toList

        step pos ls rs acc =
            case ( ls, rs ) of
                ( [], [] ) ->
                    Just (List.reverse acc ++ sliceBase pos baseLen)

                ( l :: lRest, [] ) ->
                    step l.end lRest [] (List.reverse l.replacement ++ List.reverse (sliceBase pos l.start) ++ acc)

                ( [], r :: rRest ) ->
                    step r.end [] rRest (List.reverse r.replacement ++ List.reverse (sliceBase pos r.start) ++ acc)

                ( l :: lRest, r :: rRest ) ->
                    let
                        lIsInsert =
                            l.start == l.end

                        rIsInsert =
                            r.start == r.end

                        sameSpan =
                            l.start == r.start && l.end == r.end

                        disjointLeftFirst =
                            if lIsInsert && rIsInsert then
                                l.start < r.start

                            else if lIsInsert then
                                l.start < r.start

                            else if rIsInsert then
                                l.end < r.start

                            else
                                l.end <= r.start

                        disjointRightFirst =
                            if lIsInsert && rIsInsert then
                                r.start < l.start

                            else if rIsInsert then
                                r.start < l.start

                            else if lIsInsert then
                                r.end < l.start

                            else
                                r.end <= l.start
                    in
                    if sameSpan && l.replacement == r.replacement then
                        step l.end lRest rRest (List.reverse l.replacement ++ List.reverse (sliceBase pos l.start) ++ acc)

                    else if disjointLeftFirst then
                        step l.end lRest rs (List.reverse l.replacement ++ List.reverse (sliceBase pos l.start) ++ acc)

                    else if disjointRightFirst then
                        step r.end ls rRest (List.reverse r.replacement ++ List.reverse (sliceBase pos r.start) ++ acc)

                    else
                        Nothing
    in
    step 0 leftHunks rightHunks []
        |> Maybe.map (String.join "\n")


{-| 3-way merge of entire FileTrees, with first-class conflict inheritance!
Crucial jj behavior:
- If `base` had a `Conflict` and `right` did NOT modify that file (`right == base`),
  the result inherits `left` (so fixing a conflict in an ancestor commit automatically
  clears the conflict in all descendant commits when jj auto-rebases!).
- If `right` resolved a `Conflict` (so `right` is `Clean`) and `left` equals `base`,
  keep `right`.
-}
mergeFileTrees :
    { base : FileTree
    , left : FileTree
    , right : FileTree
    , leftLabel : String
    , rightLabel : String
    }
    -> FileTree
mergeFileTrees { base, left, right, leftLabel, rightLabel } =
    let
        allPaths =
            Set.empty
                |> Set.union (Set.fromList (Dict.keys base))
                |> Set.union (Set.fromList (Dict.keys left))
                |> Set.union (Set.fromList (Dict.keys right))
                |> Set.toList

        mergeOne path acc =
            let
                b =
                    Dict.get path base

                l =
                    Dict.get path left

                r =
                    Dict.get path right
            in
            case ( b, l, r ) of
                -- Identical on both sides
                ( _, Just lv, Just rv ) ->
                    if lv == rv then
                        Dict.insert path lv acc

                    else if b == Just lv then
                        -- Only right changed
                        Dict.insert path rv acc

                    else if b == Just rv then
                        -- Only left changed (or ancestor conflict was resolved in left!)
                        Dict.insert path lv acc

                    else
                        case ( b, lv, rv ) of
                            ( Just (Clean bs), Clean ls, Clean rs ) ->
                                Dict.insert path
                                    (mergeThreeWay
                                        { base = bs
                                        , left = ls
                                        , right = rs
                                        , leftLabel = leftLabel
                                        , rightLabel = rightLabel
                                        }
                                    )
                                    acc

                            -- If base was already a conflict and right kept the conflict while left updated
                            ( Just (Conflict _), Clean ls, Conflict _ ) ->
                                Dict.insert path (Clean ls) acc

                            -- If right explicitly resolved it to Clean and left is still a Conflict
                            ( Just (Conflict _), Conflict _, Clean rs ) ->
                                Dict.insert path (Clean rs) acc

                            -- Algebraic conflict cancellation: left changed from bs to ls, right carries conflict rc.
                            -- Computes (ls - bs) + (rc.right - rc.base) when bs matches one side of rc.
                            ( Just (Clean bs), Clean ls, Conflict rc ) ->
                                if bs == rc.left then
                                    Dict.insert path
                                        (mergeThreeWay
                                            { base = rc.base
                                            , left = ls
                                            , right = rc.right
                                            , leftLabel = leftLabel
                                            , rightLabel = rc.rightLabel
                                            }
                                        )
                                        acc

                                else if bs == rc.right then
                                    Dict.insert path
                                        (mergeThreeWay
                                            { base = rc.base
                                            , left = ls
                                            , right = rc.left
                                            , leftLabel = leftLabel
                                            , rightLabel = rc.leftLabel
                                            }
                                        )
                                        acc

                                else
                                    Dict.insert path
                                        (Conflict
                                            { base = bs
                                            , left = ls
                                            , right = stateToString (Conflict rc)
                                            , leftLabel = leftLabel
                                            , rightLabel = rightLabel
                                            }
                                        )
                                        acc

                            -- Both sides changed incompatibly (with conflicts involved)
                            ( _, _, _ ) ->
                                let
                                    bs =
                                        b |> Maybe.map stateToString |> Maybe.withDefault ""

                                    ls =
                                        stateToString lv

                                    rs =
                                        stateToString rv
                                in
                                Dict.insert path
                                    (Conflict
                                        { base = bs
                                        , left = ls
                                        , right = rs
                                        , leftLabel = leftLabel
                                        , rightLabel = rightLabel
                                        }
                                    )
                                    acc

                -- Deleted on right, unchanged on left
                ( Just bv, Just lv, Nothing ) ->
                    if bv == lv then
                        acc

                    else
                        Dict.insert path lv acc

                -- Deleted on left, unchanged on right
                ( Just bv, Nothing, Just rv ) ->
                    if bv == rv then
                        acc

                    else
                        Dict.insert path rv acc

                -- Added on left only
                ( Nothing, Just lv, Nothing ) ->
                    Dict.insert path lv acc

                -- Added on right only
                ( Nothing, Nothing, Just rv ) ->
                    Dict.insert path rv acc

                -- Deleted on both or absent
                ( _, Nothing, Nothing ) ->
                    acc
    in
    List.foldl mergeOne Dict.empty allPaths


stateToString : FileState -> String
stateToString state =
    case state of
        Clean s ->
            s

        Conflict c ->
            Engine.Types.fileToDisplayText JjMode (Conflict c)


{-| Produce colored unified diff lines between oldText and newText for a given path.
-}
unifiedDiff : String -> String -> String -> List TermLine
unifiedDiff path oldText newText =
    if oldText == newText then
        []

    else
        let
            oldLines =
                if oldText == "" then
                    Array.empty

                else
                    Array.fromList (String.lines oldText)

            newLines =
                if newText == "" then
                    Array.empty

                else
                    Array.fromList (String.lines newText)

            anchors =
                lcsAnchors oldLines newLines

            header =
                [ [ bold Default ("diff -- " ++ path) ]
                , [ ansi Red ("--- a/" ++ path) ]
                , [ ansi Green ("+++ b/" ++ path) ]
                ]

            emitRange oStart oEnd nStart nEnd =
                let
                    dels =
                        Array.slice oStart oEnd oldLines
                            |> Array.toList
                            |> List.map (\l -> [ ansi Red ("-" ++ l) ])

                    adds =
                        Array.slice nStart nEnd newLines
                            |> Array.toList
                            |> List.map (\l -> [ ansi Green ("+" ++ l) ])
                in
                dels ++ adds

            build oPos nPos remaining acc =
                case remaining of
                    [] ->
                        let
                            tail =
                                emitRange oPos (Array.length oldLines) nPos (Array.length newLines)
                        in
                        acc ++ tail

                    ( oi, ni ) :: rest ->
                        let
                            changes =
                                emitRange oPos oi nPos ni

                            ctx =
                                case Array.get oi oldLines of
                                    Just l ->
                                        [ [ ansi Dim (" " ++ l) ] ]

                                    Nothing ->
                                        []
                        in
                        build (oi + 1) (ni + 1) rest (acc ++ changes ++ ctx)

            body =
                build 0 0 anchors []
        in
        header ++ body
