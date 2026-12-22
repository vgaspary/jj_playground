module Engine.Hash exposing
    ( changeIdFromSeed
    , commitIdFromSeed
    , gitShaFromSeed
    , opIdFromSeed
    , shortestUniquePrefixes
    )

import Bitwise
import Dict exposing (Dict)


hexAlphabet : List Char
hexAlphabet =
    [ '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', 'a', 'b', 'c', 'd', 'e', 'f' ]


{-| jj's reverse-hex alphabet used for Change IDs (k..z).
-}
changeAlphabet : List Char
changeAlphabet =
    [ 'z', 'y', 'x', 'w', 'v', 'u', 't', 's', 'r', 'q', 'p', 'o', 'n', 'm', 'l', 'k' ]


fnv1a : String -> Int
fnv1a input =
    String.foldl
        (\ch acc ->
            let
                xored =
                    Bitwise.xor acc (Char.toCode ch)

                -- Multiply by FNV prime-like odd multiplier kept safely inside 31 bits
                mixed =
                    modBy 2147483647 (xored * 16777619 + 1013904223)
            in
            abs mixed
        )
        216613626
        input


encodeWithAlphabet : List Char -> Int -> String -> String
encodeWithAlphabet alphabet length seed =
    let
        chars =
            List.range 0 (length - 1)
                |> List.map
                    (\i ->
                        let
                            h =
                                fnv1a (seed ++ "#" ++ String.fromInt i)

                            idx =
                                modBy 16 (Bitwise.xor h (Bitwise.shiftRightZfBy 4 h))
                        in
                        nthChar idx alphabet
                    )
    in
    String.fromList chars


nthChar : Int -> List Char -> Char
nthChar idx list =
    case list of
        [] ->
            '0'

        x :: xs ->
            if idx <= 0 then
                x

            else
                nthChar (idx - 1) xs


gitShaFromSeed : String -> String
gitShaFromSeed seed =
    encodeWithAlphabet hexAlphabet 7 ("git:" ++ seed)


commitIdFromSeed : String -> String
commitIdFromSeed seed =
    encodeWithAlphabet hexAlphabet 8 ("jjc:" ++ seed)


changeIdFromSeed : String -> String
changeIdFromSeed seed =
    encodeWithAlphabet changeAlphabet 8 ("chg:" ++ seed)


opIdFromSeed : String -> String
opIdFromSeed seed =
    encodeWithAlphabet hexAlphabet 12 ("op:" ++ seed)


{-| Compute shortest unique prefix length (minimum 1) for every ID in the list.
-}
shortestUniquePrefixes : List String -> Dict String Int
shortestUniquePrefixes ids =
    let
        uniqueIds =
            List.foldl (\id acc -> Dict.insert id () acc) Dict.empty ids
                |> Dict.keys

        prefixLenFor id =
            let
                others =
                    List.filter (\o -> o /= id) uniqueIds

                maxLen =
                    String.length id

                findLen n =
                    if n >= maxLen then
                        maxLen

                    else
                        let
                            pfx =
                                String.left n id
                        in
                        if List.any (\o -> String.startsWith pfx o) others then
                            findLen (n + 1)

                        else
                            n
            in
            findLen 1
    in
    List.foldl (\id acc -> Dict.insert id (prefixLenFor id) acc) Dict.empty uniqueIds
