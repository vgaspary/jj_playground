module Engine.Revset exposing
    ( RevsetContext
    , evaluate
    )

import Dict exposing (Dict)
import Parser exposing ((|.), (|=), Parser)
import Set exposing (Set)


type alias RevsetContext =
    { allIds : List String -- newest-first topological order
    , parentsOf : String -> List String
    , childrenOf : String -> List String
    , workingCopyId : String
    , isMutable : String -> Bool
    , isEmpty : String -> Bool
    , hasConflict : String -> Bool
    , bookmarkIds : Set String
    , remoteBookmarkIds : Set String
    , descriptionOf : String -> String
    , filesChangedOf : String -> List String
    , resolveAtom : String -> Result String (Set String)
    }


type Expr
    = Union Expr Expr
    | Intersect Expr Expr
    | Range Expr Expr -- a..b = ancestors(b) & ~ancestors(a)
    | DagRange Expr Expr -- a::b = descendants(a) & ancestors(b)
    | Ancestors Expr -- ::a
    | Descendants Expr -- a::
    | Negate Expr -- ~a
    | ParentOf Expr -- a-
    | Call String (Maybe Expr)
    | CallText String String
    | Atom String


evaluate : RevsetContext -> String -> Result String (List String)
evaluate ctx raw =
    let
        trimmed =
            String.trim raw
    in
    if trimmed == "" then
        Ok []

    else
        case Parser.run (exprParser |. Parser.end) trimmed of
            Err deadEnds ->
                let
                    loc =
                        case deadEnds of
                            d :: _ ->
                                " at column " ++ String.fromInt d.col

                            [] ->
                                ""
                in
                Err ("Invalid revset syntax: " ++ trimmed ++ loc)

            Ok expr ->
                evalExpr ctx expr
                    |> Result.map
                        (\matched ->
                            List.filter (\id -> Set.member id matched) ctx.allIds
                        )


-- PARSER


ws : Parser ()
ws =
    Parser.chompWhile (\c -> c == ' ' || c == '\t' || c == '\n' || c == '\r')


exprParser : Parser Expr
exprParser =
    ws |> Parser.andThen (\_ -> unionParser)


unionParser : Parser Expr
unionParser =
    intersectParser
        |> Parser.andThen (unionTail)


unionTail : Expr -> Parser Expr
unionTail left =
    Parser.oneOf
        [ Parser.backtrackable
            (Parser.succeed identity
                |. ws
                |. Parser.symbol "|"
            )
            |. ws
            |= intersectParser
            |> Parser.andThen (\right -> unionTail (Union left right))
        , Parser.succeed left
        ]


intersectParser : Parser Expr
intersectParser =
    unaryParser
        |> Parser.andThen intersectTail


intersectTail : Expr -> Parser Expr
intersectTail left =
    Parser.oneOf
        [ Parser.backtrackable
            (Parser.succeed identity
                |. ws
                |. Parser.symbol "&"
            )
            |. ws
            |= unaryParser
            |> Parser.andThen (\right -> intersectTail (Intersect left right))
        , Parser.succeed left
        ]


unaryParser : Parser Expr
unaryParser =
    Parser.oneOf
        [ Parser.succeed Negate
            |. Parser.symbol "~"
            |. ws
            |= Parser.lazy (\_ -> unaryParser)
        , Parser.succeed Ancestors
            |. Parser.symbol "::"
            |. ws
            |= Parser.lazy (\_ -> postfixParser)
        , rangeOrPostfixParser
        ]


rangeOrPostfixParser : Parser Expr
rangeOrPostfixParser =
    postfixParser
        |> Parser.andThen
            (\left ->
                Parser.oneOf
                    [ Parser.backtrackable
                        (Parser.succeed identity
                            |. ws
                            |. Parser.symbol ".."
                        )
                        |. ws
                        |= postfixParser
                        |> Parser.map (\right -> Range left right)
                    , Parser.backtrackable
                        (Parser.succeed identity
                            |. ws
                            |. Parser.symbol "::"
                            |. ws
                            |= postfixParser
                        )
                        |> Parser.map (\right -> DagRange left right)
                    , Parser.backtrackable
                        (Parser.succeed (Descendants left)
                            |. ws
                            |. Parser.symbol "::"
                        )
                    , Parser.succeed left
                    ]
            )


postfixParser : Parser Expr
postfixParser =
    atomParser
        |> Parser.andThen applyPostfixes


applyPostfixes : Expr -> Parser Expr
applyPostfixes expr =
    Parser.oneOf
        [ Parser.succeed (ParentOf expr)
            |. Parser.symbol "-"
            |> Parser.andThen applyPostfixes
        , Parser.succeed expr
        ]


atomParser : Parser Expr
atomParser =
    Parser.oneOf
        [ Parser.succeed identity
            |. Parser.symbol "("
            |. ws
            |= Parser.lazy (\_ -> unionParser)
            |. ws
            |. Parser.symbol ")"
        , Parser.succeed (Atom "@")
            |. Parser.symbol "@"
        , Parser.backtrackable textCallParser
        , Parser.backtrackable funcCallParser
        , bareWordParser
        ]


textCallParser : Parser Expr
textCallParser =
    Parser.succeed (\name arg -> CallText name arg)
        |= identParser
        |. Parser.symbol "("
        |. ws
        |= argStringParser
        |. ws
        |. Parser.symbol ")"
        |> Parser.andThen
            (\e ->
                case e of
                    CallText name _ ->
                        if name == "description" || name == "file" || name == "substring" then
                            Parser.succeed e

                        else
                            Parser.problem "not a text call"

                    _ ->
                        Parser.problem "not a text call"
            )


argStringParser : Parser String
argStringParser =
    Parser.oneOf
        [ Parser.succeed identity
            |. Parser.symbol "\""
            |= (Parser.getChompedString (Parser.chompWhile (\c -> c /= '"')))
            |. Parser.symbol "\""
        , Parser.succeed identity
            |. Parser.symbol "'"
            |= (Parser.getChompedString (Parser.chompWhile (\c -> c /= '\'')))
            |. Parser.symbol "'"
        , Parser.getChompedString (Parser.chompWhile (\c -> c /= ')' && c /= ' '))
        ]


funcCallParser : Parser Expr
funcCallParser =
    Parser.succeed Call
        |= identParser
        |. Parser.symbol "("
        |. ws
        |= Parser.oneOf
            [ Parser.succeed Nothing
                |. Parser.symbol ")"
            , Parser.succeed Just
                |= Parser.lazy (\_ -> unionParser)
                |. ws
                |. Parser.symbol ")"
            ]


identParser : Parser String
identParser =
    Parser.getChompedString
        (Parser.chompIf (\c -> Char.isAlpha c || c == '_')
            |. Parser.chompWhile (\c -> Char.isAlphaNum c || c == '_')
        )


bareWordParser : Parser Expr
bareWordParser =
    Parser.getChompedString
        (Parser.chompIf isBareStart
            |. Parser.chompWhile isBareCont
        )
        |> Parser.andThen
            (\w ->
                if w == "" then
                    Parser.problem "expected revision expression"

                else
                    Parser.succeed (Atom w)
            )


isBareStart : Char -> Bool
isBareStart c =
    Char.isAlphaNum c || c == '_'


isBareCont : Char -> Bool
isBareCont c =
    -- Stop before '-' so @-, feat-, kmzp- parse postfix parent operator properly
    Char.isAlphaNum c || c == '_' || c == '/' || c == '@'



-- EVALUATOR


evalExpr : RevsetContext -> Expr -> Result String (Set String)
evalExpr ctx expr =
    case expr of
        Union a b ->
            Result.map2 Set.union (evalExpr ctx a) (evalExpr ctx b)

        Intersect a b ->
            Result.map2 Set.intersect (evalExpr ctx a) (evalExpr ctx b)

        Range a b ->
            Result.map2 (\sa sb -> Set.diff (ancestorsOf ctx sb) (ancestorsOf ctx sa))
                (evalExpr ctx a)
                (evalExpr ctx b)

        DagRange a b ->
            Result.map2 (\sa sb -> Set.intersect (descendantsOf ctx sa) (ancestorsOf ctx sb))
                (evalExpr ctx a)
                (evalExpr ctx b)

        Ancestors a ->
            Result.map (ancestorsOf ctx) (evalExpr ctx a)

        Descendants a ->
            Result.map (descendantsOf ctx) (evalExpr ctx a)

        Negate a ->
            let
                universe =
                    Set.fromList ctx.allIds
            in
            Result.map (\sa -> Set.diff universe sa) (evalExpr ctx a)

        ParentOf a ->
            Result.map
                (\sa ->
                    Set.foldl
                        (\id acc -> List.foldl Set.insert acc (ctx.parentsOf id))
                        Set.empty
                        sa
                )
                (evalExpr ctx a)

        Call "all" Nothing ->
            Ok (Set.fromList ctx.allIds)

        Call "root" Nothing ->
            Ok (Set.singleton "root")

        Call "mutable" Nothing ->
            Ok (Set.fromList (List.filter ctx.isMutable ctx.allIds))

        Call "immutable" Nothing ->
            Ok (Set.fromList (List.filter (not << ctx.isMutable) ctx.allIds))

        Call "empty" Nothing ->
            Ok (Set.fromList (List.filter ctx.isEmpty ctx.allIds))

        Call "conflicts" Nothing ->
            Ok (Set.fromList (List.filter ctx.hasConflict ctx.allIds))

        Call "bookmarks" Nothing ->
            Ok ctx.bookmarkIds

        Call "remote_bookmarks" Nothing ->
            Ok ctx.remoteBookmarkIds

        Call "heads" maybeArg ->
            let
                baseRes =
                    case maybeArg of
                        Nothing ->
                            Ok (Set.fromList ctx.allIds)

                        Just arg ->
                            evalExpr ctx arg
            in
            baseRes
                |> Result.map
                    (\pool ->
                        Set.filter
                            (\id ->
                                ctx.childrenOf id
                                    |> List.any (\ch -> Set.member ch pool)
                                    |> not
                            )
                            pool
                    )

        Call "roots" (Just arg) ->
            evalExpr ctx arg
                |> Result.map
                    (\pool ->
                        Set.filter
                            (\id ->
                                ctx.parentsOf id
                                    |> List.any (\p -> Set.member p pool)
                                    |> not
                            )
                            pool
                    )

        Call "ancestors" (Just arg) ->
            Result.map (ancestorsOf ctx) (evalExpr ctx arg)

        Call "descendants" (Just arg) ->
            Result.map (descendantsOf ctx) (evalExpr ctx arg)

        Call "mine" Nothing ->
            Ok (Set.fromList (List.filter ctx.isMutable ctx.allIds))

        Call name _ ->
            Err ("Unknown revset function: " ++ name ++ "()")

        CallText "description" needle ->
            let
                low =
                    String.toLower needle
            in
            Ok
                (ctx.allIds
                    |> List.filter (\id -> String.contains low (String.toLower (ctx.descriptionOf id)))
                    |> Set.fromList
                )

        CallText "substring" needle ->
            let
                low =
                    String.toLower needle
            in
            Ok
                (ctx.allIds
                    |> List.filter (\id -> String.contains low (String.toLower (ctx.descriptionOf id)))
                    |> Set.fromList
                )

        CallText "file" path ->
            Ok
                (ctx.allIds
                    |> List.filter (\id -> List.any (\p -> p == path || String.contains path p) (ctx.filesChangedOf id))
                    |> Set.fromList
                )

        CallText name _ ->
            Err ("Unknown revset function: " ++ name ++ "()")

        Atom "@" ->
            Ok (Set.singleton ctx.workingCopyId)

        Atom sym ->
            ctx.resolveAtom sym


ancestorsOf : RevsetContext -> Set String -> Set String
ancestorsOf ctx starts =
    walk ctx.parentsOf (Set.toList starts) Set.empty


descendantsOf : RevsetContext -> Set String -> Set String
descendantsOf ctx starts =
    walk ctx.childrenOf (Set.toList starts) Set.empty


walk : (String -> List String) -> List String -> Set String -> Set String
walk next frontier visited =
    case frontier of
        [] ->
            visited

        x :: xs ->
            if Set.member x visited then
                walk next xs visited

            else
                walk next (next x ++ xs) (Set.insert x visited)
