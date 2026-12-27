module Engine.Types exposing
    ( AnsiColor(..)
    , AnsiSpan
    , CommandResult
    , ConflictData
    , DescribeMode(..)
    , FileState(..)
    , FileTree
    , RepoMode(..)
    , TermLine
    , TodoAction(..)
    , TodoItem
    , UiAction(..)
    , ansi
    , blankLine
    , bold
    , dim
    , emptyResult
    , errorLines
    , fileToDisplayText
    , fileTreeHasConflicts
    , fileTreeToCleanDict
    , hasConflicts
    , isClean
    , plain
    , plainLines
    , resultWithLines
    )

import Dict exposing (Dict)


type alias ConflictData =
    { base : String
    , left : String
    , right : String
    , leftLabel : String
    , rightLabel : String
    }


type FileState
    = Clean String
    | Conflict ConflictData


type alias FileTree =
    Dict String FileState


type AnsiColor
    = Default
    | Dim
    | Bold
    | Red
    | Green
    | Yellow
    | Blue
    | Magenta
    | Cyan
    | BrightBlue
    | BrightCyan
    | BrightMagenta
    | BrightGreen
    | BrightYellow
    | BrightRed


type alias AnsiSpan =
    { color : AnsiColor
    , bold : Bool
    , text : String
    }


type alias TermLine =
    List AnsiSpan


type RepoMode
    = GitMode
    | JjMode
    | ColocatedMode


type TodoAction
    = TodoPick
    | TodoEdit
    | TodoSquash
    | TodoFixup
    | TodoDrop


type alias TodoItem =
    { action : TodoAction
    , commitId : String
    , message : String
    }


type DescribeMode
    = ModeDescribe
    | ModeCommit


type UiAction
    = ClearTerminal
    | FocusEditor String
    | OpenDescribeBuffer { changeId : String, shortId : String, initialText : String, mode : DescribeMode }
    | OpenResolveBuffer
        { changeId : String
        , shortId : String
        , path : String
        , initialText : String
        , leftText : String
        , rightText : String
        , leftLabel : String
        , rightLabel : String
        }
    | OpenInteractiveRebase (List TodoItem)
    | OpenSplitTui { commitId : String, files : List String, message : Maybe String }
    | RebaseNote String


type alias CommandResult =
    { output : List TermLine
    , isError : Bool
    , uiActions : List UiAction
    }


ansi : AnsiColor -> String -> AnsiSpan
ansi color text =
    { color = color, bold = False, text = text }


bold : AnsiColor -> String -> AnsiSpan
bold color text =
    { color = color, bold = True, text = text }


dim : String -> AnsiSpan
dim text =
    { color = Dim, bold = False, text = text }


plain : String -> TermLine
plain text =
    [ ansi Default text ]


blankLine : TermLine
blankLine =
    []


plainLines : String -> List TermLine
plainLines str =
    if str == "" then
        []

    else
        String.lines str |> List.map plain


errorLines : String -> CommandResult
errorLines msg =
    { output =
        [ [ bold Red "Error: ", ansi Red msg ] ]
    , isError = True
    , uiActions = []
    }


emptyResult : CommandResult
emptyResult =
    { output = [], isError = False, uiActions = [] }


resultWithLines : List TermLine -> CommandResult
resultWithLines lines =
    { output = lines, isError = False, uiActions = [] }


hasConflicts : FileState -> Bool
hasConflicts state =
    case state of
        Clean _ ->
            False

        Conflict _ ->
            True


isClean : FileState -> Bool
isClean state =
    not (hasConflicts state)


fileTreeHasConflicts : FileTree -> Bool
fileTreeHasConflicts tree =
    Dict.values tree |> List.any hasConflicts


fileTreeToCleanDict : FileTree -> Dict String String
fileTreeToCleanDict tree =
    Dict.map
        (\_ state ->
            case state of
                Clean content ->
                    content

                Conflict c ->
                    formatRawConflictJj c
        )
        tree


fileToDisplayText : RepoMode -> FileState -> String
fileToDisplayText mode state =
    case state of
        Clean content ->
            content

        Conflict c ->
            case mode of
                GitMode ->
                    formatRawConflictGit c

                JjMode ->
                    formatRawConflictJj c

                ColocatedMode ->
                    formatRawConflictJj c


formatRawConflictGit : ConflictData -> String
formatRawConflictGit c =
    "<<<<<<< "
        ++ c.leftLabel
        ++ "\n"
        ++ ensureTrailingNewline c.left
        ++ "=======\n"
        ++ ensureTrailingNewline c.right
        ++ ">>>>>>> "
        ++ c.rightLabel


formatRawConflictJj : ConflictData -> String
formatRawConflictJj c =
    "<<<<<<< Conflict 1 of 1\n"
        ++ "%%%%%%% Changes from base to side #1 ("
        ++ c.leftLabel
        ++ ")\n"
        ++ prefixLines "-" c.base
        ++ prefixLines "+" c.left
        ++ "+++++++ Contents of side #2 ("
        ++ c.rightLabel
        ++ ")\n"
        ++ ensureTrailingNewline c.right
        ++ ">>>>>>> Conflict 1 of 1 ends"


ensureTrailingNewline : String -> String
ensureTrailingNewline s =
    if s == "" then
        ""

    else if String.endsWith "\n" s then
        s

    else
        s ++ "\n"


prefixLines : String -> String -> String
prefixLines pfx s =
    if s == "" then
        ""

    else
        String.lines s
            |> List.map (\l -> pfx ++ l)
            |> String.join "\n"
            |> (\res -> res ++ "\n")
