module View.Types exposing
    ( CenterTab(..)
    , DescribeBuffer
    , Msg(..)
    , SplitPickerState
    , TermEntry
    , Theme(..)
    , ViewMode(..)
    )

import Engine.Types exposing (TermLine, TodoAction)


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
    }


type ViewMode
    = ModeChapter String
    | ModeSandbox String


type alias TermEntry =
    { prompt : Maybe String
    , command : Maybe String
    , lines : List TermLine
    , isError : Bool
    }


type alias SplitPickerState =
    { commitId : String
    , files : List String
    , selected : List String
    , message : String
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
    | HandleEscape
    | ResolveConflictClean
    | SelectCenterTab CenterTab
    | CopyCommand String
    | RunCommand String
    | ClearCopiedFlag
    | JumpToChapter String
    | RewindChapter
    | AdvanceToNextChapter
    | OpenSandbox String
    | ExitSandbox
    | ToggleTheme
    | ToggleRosettaModal
    | CloseModals
    | RestoreOp String
    | RebaseTodoActionChanged Int TodoAction
    | ApplyRebaseTodo
    | CancelRebaseTodo
    | ToggleSplitFile String
    | SplitMessageChanged String
    | ConfirmSplit
    | CancelSplit
