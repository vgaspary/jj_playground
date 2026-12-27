module View.Types exposing
    ( CenterTab(..)
    , DescribeBuffer
    , Msg(..)
    , ResolveBuffer
    , SplitTuiState
    , TermEntry
    , Theme(..)
    , ViewMode(..)
    )

import Engine.Types exposing (DescribeMode, TermLine, TodoAction)


type Theme
    = Dark
    | Light


type CenterTab
    = TabTerminal
    | TabGraph
    | TabOpLog


type alias DescribeBuffer =
    { changeId : String
    , shortId : String
    , filename : String
    , draft : String
    , mode : DescribeMode
    }


type alias ResolveBuffer =
    { changeId : String
    , shortId : String
    , path : String
    , filename : String
    , draft : String
    , leftText : String
    , rightText : String
    , leftLabel : String
    , rightLabel : String
    }


type ViewMode
    = ModeChapter String
    | ModeComplete


type alias TermEntry =
    { prompt : Maybe String
    , command : Maybe String
    , lines : List TermLine
    , isError : Bool
    }


type alias SplitTuiState =
    { commitId : String
    , files : List String
    , selected : List String
    , cursor : Int
    , message : Maybe String
    }


type Msg
    = NoOp
    | TerminalInputChanged String
    | TerminalKeyDown Int Bool Bool
    | SubmitCommand String
    | FocusTerminal
    | SelectFile String
    | SelectCommit String
    | CloseCommitDiff
    | EditorContentChanged String
    | SaveCurrentBuffer
    | CancelDescribeBuffer
    | AcceptResolveSide Bool
    | CancelResolveBuffer
    | HandleEscape
    | ResolveConflictClean
    | SelectCenterTab CenterTab
    | CopyCommand String
    | RunCommand String
    | ClearCopiedFlag
    | JumpToChapter String
    | RewindChapter
    | AdvanceToNextChapter
    | ToggleTheme
    | ToggleRosettaModal
    | CloseModals
    | RestoreOp String
    | RebaseTodoActionChanged Int TodoAction
    | ApplyRebaseTodo
    | CancelRebaseTodo
    | SplitTuiMove Int
    | SplitTuiToggleCurrent
    | ToggleSplitFile String
    | ConfirmSplit
    | CancelSplit
