port module Main exposing (main)

import Browser
import Browser.Events
import Dict
import Engine.Colocated as Colocated
import Engine.Git as Git
import Engine.Jj as Jj
import Engine.Shell as Shell exposing (RepoState(..))
import Engine.Types exposing (AnsiColor(..), DescribeMode(..), TodoItem, UiAction(..), ansi, fileToDisplayText)
import Html exposing (Html, div)
import Html.Attributes as Attr
import Json.Decode as Decode
import Json.Encode as Encode
import Lessons.Catalog as Catalog
import Lessons.ToyRepo as Toy
import Lessons.Types exposing (Act(..), Chapter, StepContext, StoryStep, advanceCompletedSteps)
import Set exposing (Set)
import View.Inspector as Inspector
import View.Layout as Layout
import View.Timeline as Timeline
import View.Types exposing (CenterTab(..), DescribeBuffer, Msg(..), ResolveBuffer, SplitTuiState, TermEntry, Theme(..), ViewMode(..))
import View.VsCode as VsCode



-- PORTS


port scrollToBottom : String -> Cmd msg


port scrollIntoView : String -> Cmd msg


port focusElement : String -> Cmd msg


port copyToClipboard : String -> Cmd msg


port saveProgress : Encode.Value -> Cmd msg


port saveTheme : String -> Cmd msg



-- MODEL


type alias Flags =
    { completedChapters : List String
    , theme : String
    }


type alias Model =
    { mode : ViewMode
    , repoState : RepoState
    , activeFile : String
    , editorDraft : String
    , editorDirty : Bool
    , describeBuffer : Maybe DescribeBuffer
    , resolveBuffer : Maybe ResolveBuffer
    , selectedCommit : Maybe String
    , centerTab : CenterTab
    , termEntries : List TermEntry
    , termInput : String
    , cmdHistory : List String
    , historyIndex : Maybe Int
    , completionHints : List String
    , ranCommands : List String
    , completedSteps : Set String
    , completedChapters : Set String
    , copiedCmd : Maybe String
    , theme : Theme
    , showRosettaModal : Bool
    , rebaseTodoModal : Maybe (List TodoItem)
    , splitTui : Maybe SplitTuiState
    }


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }


subscriptions : Model -> Sub Msg
subscriptions _ =
    Browser.Events.onKeyDown
        (Decode.map4
            (\alt ctrl meta key ->
                if (ctrl || meta) && (key == "s" || key == "S") then
                    SaveCurrentBuffer

                else if alt && (key == "t" || key == "T") then
                    ToggleTheme

                else if key == "Escape" then
                    HandleEscape

                else
                    NoOp
            )
            (Decode.field "altKey" Decode.bool)
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.field "metaKey" Decode.bool)
            (Decode.field "key" Decode.string)
        )


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        firstChapter =
            Catalog.allChapters |> List.head |> Maybe.withDefault fallbackChapter

        initialRepo =
            firstChapter.setup ()

        initialTheme =
            if flags.theme == "light" then
                Light

            else
                Dark

        model =
            { mode = ModeChapter firstChapter.id
            , repoState = initialRepo
            , activeFile = firstChapter.initialFile
            , editorDraft = readFileText firstChapter.initialFile initialRepo
            , editorDirty = False
            , describeBuffer = Nothing
            , resolveBuffer = Nothing
            , selectedCommit = Nothing
            , centerTab = TabTerminal
            , termEntries = []
            , termInput = ""
            , cmdHistory = []
            , historyIndex = Nothing
            , completionHints = []
            , ranCommands = []
            , completedSteps = Set.empty
            , completedChapters = Set.fromList flags.completedChapters
            , copiedCmd = Nothing
            , theme = initialTheme
            , showRosettaModal = False
            , rebaseTodoModal = Nothing
            , splitTui = Nothing
            }
    in
    ( model, focusElement "terminal-input" )


fallbackChapter : Chapter
fallbackChapter =
    { id = "fallback"
    , number = 0
    , act = Act1MentalModel
    , title = "jj playground"
    , subtitle = ""
    , story = ""
    , gitAside = ""
    , initialFile = "src/config.rs"
    , setup = \_ -> InGit (Toy.mkGitRepo { commits = [], branches = [], remoteBranches = [], remoteCommits = [], head = Git.Detached "" })
    , steps = []
    , recapNote = ""
    }


readFileText : String -> RepoState -> String
readFileText path repoState =
    Dict.get path (Shell.currentFileTree repoState)
        |> Maybe.map (fileToDisplayText (Shell.repoModeOf repoState))
        |> Maybe.withDefault ""



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NoOp ->
            ( model, Cmd.none )

        TerminalInputChanged val ->
            ( { model | termInput = val, historyIndex = Nothing, completionHints = [] }, Cmd.none )

        TerminalKeyDown keyCode ctrl _ ->
            if ctrl && keyCode == 76 then
                ( { model | termEntries = [], completionHints = [] }, focusElement "terminal-input" )

            else if ctrl && keyCode == 67 then
                let
                    promptStr =
                        VsCode.promptForState model.repoState

                    entry =
                        { prompt = Just promptStr
                        , command = Just (model.termInput ++ "^C")
                        , lines = []
                        , isError = False
                        }
                in
                ( { model
                    | termEntries = model.termEntries ++ [ entry ]
                    , termInput = ""
                    , historyIndex = Nothing
                    , completionHints = []
                  }
                , scrollToBottom "terminal-output"
                )

            else if keyCode == 13 then
                runCommand model.termInput model

            else if keyCode == 9 then
                let
                    ( completed, hints ) =
                        Shell.autocomplete model.repoState model.termInput
                in
                ( { model | termInput = completed, completionHints = hints }
                , scrollToBottom "terminal-output"
                )

            else if keyCode == 38 then
                stepHistory 1 model

            else if keyCode == 40 then
                stepHistory -1 model

            else
                ( model, Cmd.none )

        SubmitCommand raw ->
            runCommand raw model

        FocusTerminal ->
            ( model, focusElement "terminal-input" )

        SelectFile path ->
            ( { model
                | activeFile = path
                , selectedCommit = Nothing
                , describeBuffer = Nothing
                , resolveBuffer = Nothing
                , editorDraft = readFileText path model.repoState
                , editorDirty = False
              }
            , Cmd.none
            )

        SelectCommit cid ->
            ( { model | selectedCommit = Just cid, describeBuffer = Nothing, resolveBuffer = Nothing }, Cmd.none )

        CloseCommitDiff ->
            ( { model | selectedCommit = Nothing }, Cmd.none )

        EditorContentChanged val ->
            case model.describeBuffer of
                Just buf ->
                    ( { model | describeBuffer = Just { buf | draft = val } }, Cmd.none )

                Nothing ->
                    case model.resolveBuffer of
                        Just buf ->
                            ( { model | resolveBuffer = Just { buf | draft = val } }, Cmd.none )

                        Nothing ->
                            ( { model | editorDraft = val, editorDirty = True }, Cmd.none )

        SaveCurrentBuffer ->
            case model.describeBuffer of
                Just buf ->
                    applyDescribeBuffer buf model

                Nothing ->
                    case model.resolveBuffer of
                        Just buf ->
                            applyResolveBuffer buf model

                        Nothing ->
                            if model.selectedCommit == Nothing && model.editorDirty then
                                applyFileEdit model.activeFile model.editorDraft model

                            else
                                ( model, Cmd.none )

        CancelDescribeBuffer ->
            cancelDescribeBuffer model

        AcceptResolveSide isLeft ->
            case model.resolveBuffer of
                Just buf ->
                    let
                        nextDraft =
                            if isLeft then
                                buf.leftText

                            else
                                buf.rightText
                    in
                    ( { model | resolveBuffer = Just { buf | draft = nextDraft } }
                    , focusElement "code-editor-textarea"
                    )

                Nothing ->
                    ( model, Cmd.none )

        CancelResolveBuffer ->
            cancelResolveBuffer model

        HandleEscape ->
            if model.describeBuffer /= Nothing then
                cancelDescribeBuffer model

            else if model.resolveBuffer /= Nothing then
                cancelResolveBuffer model

            else if model.splitTui /= Nothing then
                cancelSplitTui model

            else if model.showRosettaModal || model.rebaseTodoModal /= Nothing then
                ( { model
                    | showRosettaModal = False
                    , rebaseTodoModal = Nothing
                  }
                , focusElement "terminal-input"
                )

            else
                ( model, Cmd.none )

        ResolveConflictClean ->
            let
                cleaned =
                    stripConflictMarkers model.editorDraft
            in
            applyFileEdit model.activeFile cleaned model

        SelectCenterTab tab ->
            ( { model | centerTab = tab }
            , if tab == TabTerminal then
                focusElement "terminal-input"

              else
                Cmd.none
            )

        CopyCommand cmd ->
            ( { model | copiedCmd = Just cmd }
            , Cmd.batch [ copyToClipboard cmd, focusElement "terminal-input" ]
            )

        RunCommand cmd ->
            runCommand cmd { model | centerTab = TabTerminal, copiedCmd = Nothing }

        ClearCopiedFlag ->
            ( { model | copiedCmd = Nothing }, Cmd.none )

        JumpToChapter chId ->
            loadChapter chId model

        RewindChapter ->
            case model.mode of
                ModeChapter chId ->
                    loadChapter chId model

                ModeComplete ->
                    loadChapter "colocate-start" model

        AdvanceToNextChapter ->
            case model.mode of
                ModeChapter chId ->
                    case Catalog.nextChapterAfter chId of
                        Just next ->
                            loadChapter next.id model

                        Nothing ->
                            ( { model | mode = ModeComplete }, Cmd.none )

                ModeComplete ->
                    ( model, Cmd.none )

        ToggleTheme ->
            let
                nextTheme =
                    case model.theme of
                        Dark ->
                            Light

                        Light ->
                            Dark

                themeStr =
                    case nextTheme of
                        Dark ->
                            "dark"

                        Light ->
                            "light"
            in
            ( { model | theme = nextTheme }, saveTheme themeStr )

        ToggleRosettaModal ->
            ( { model | showRosettaModal = not model.showRosettaModal }, Cmd.none )

        CloseModals ->
            ( { model | showRosettaModal = False }, Cmd.none )

        RestoreOp opId ->
            runCommand ("jj op restore " ++ opId) { model | centerTab = TabTerminal }

        RebaseTodoActionChanged idx newAction ->
            case model.rebaseTodoModal of
                Nothing ->
                    ( model, Cmd.none )

                Just todos ->
                    let
                        updated =
                            List.indexedMap
                                (\i item ->
                                    if i == idx then
                                        { item | action = newAction }

                                    else
                                        item
                                )
                                todos
                    in
                    ( { model | rebaseTodoModal = Just updated }, Cmd.none )

        ApplyRebaseTodo ->
            case ( model.rebaseTodoModal, model.repoState ) of
                ( Just todos, InGit git ) ->
                    let
                        ( nextGit, res ) =
                            Git.applyInteractiveRebase todos git

                        entry =
                            { prompt = Nothing
                            , command = Nothing
                            , lines = res.output
                            , isError = res.isError
                            }
                    in
                    finalizeStateUpdate
                        { model
                            | repoState = InGit nextGit
                            , rebaseTodoModal = Nothing
                            , termEntries = model.termEntries ++ [ entry ]
                        }
                        []
                        (Just "terminal-input")

                _ ->
                    ( { model | rebaseTodoModal = Nothing }, Cmd.none )

        CancelRebaseTodo ->
            ( { model | rebaseTodoModal = Nothing }, focusElement "terminal-input" )

        SplitTuiMove delta ->
            case model.splitTui of
                Nothing ->
                    ( model, Cmd.none )

                Just tui ->
                    let
                        maxIdx =
                            max 0 (List.length tui.files - 1)

                        nextCursor =
                            clamp 0 maxIdx (tui.cursor + delta)
                    in
                    ( { model | splitTui = Just { tui | cursor = nextCursor } }, Cmd.none )

        SplitTuiToggleCurrent ->
            case model.splitTui of
                Nothing ->
                    ( model, Cmd.none )

                Just tui ->
                    case List.drop tui.cursor tui.files |> List.head of
                        Nothing ->
                            ( model, Cmd.none )

                        Just path ->
                            let
                                nextSelected =
                                    if List.member path tui.selected then
                                        List.filter (\p -> p /= path) tui.selected

                                    else
                                        path :: tui.selected
                            in
                            ( { model | splitTui = Just { tui | selected = nextSelected } }, Cmd.none )

        ToggleSplitFile path ->
            case model.splitTui of
                Nothing ->
                    ( model, Cmd.none )

                Just tui ->
                    let
                        nextCursor =
                            tui.files
                                |> List.indexedMap (\i f -> ( i, f ))
                                |> List.filterMap
                                    (\( i, f ) ->
                                        if f == path then
                                            Just i

                                        else
                                            Nothing
                                    )
                                |> List.head
                                |> Maybe.withDefault tui.cursor

                        nextSelected =
                            if List.member path tui.selected then
                                List.filter (\p -> p /= path) tui.selected

                            else
                                path :: tui.selected
                    in
                    ( { model | splitTui = Just { tui | selected = nextSelected, cursor = nextCursor } }, Cmd.none )

        ConfirmSplit ->
            case ( model.splitTui, model.repoState ) of
                ( Just tui, InJj jj ) ->
                    let
                        valid =
                            List.length tui.selected > 0 && List.length tui.selected < List.length tui.files
                    in
                    if not valid then
                        ( model, Cmd.none )

                    else
                        let
                            ( nextJj, res ) =
                                Jj.applySplit tui.commitId tui.selected tui.message jj

                            entry =
                                { prompt = Nothing
                                , command = Nothing
                                , lines = res.output
                                , isError = res.isError
                                }
                        in
                        finalizeStateUpdate
                            { model
                                | repoState = InJj nextJj
                                , splitTui = Nothing
                                , termEntries = model.termEntries ++ [ entry ]
                            }
                            res.uiActions
                            (Just "terminal-input")

                ( Just tui, InColocated col ) ->
                    case col.jj of
                        Just jj ->
                            let
                                valid =
                                    List.length tui.selected > 0 && List.length tui.selected < List.length tui.files
                            in
                            if not valid then
                                ( model, Cmd.none )

                            else
                                let
                                    ( nextJj, res ) =
                                        Jj.applySplit tui.commitId tui.selected tui.message jj

                                    nextGit =
                                        Colocated.syncJjToGit col.git nextJj

                                    entry =
                                        { prompt = Nothing
                                        , command = Nothing
                                        , lines = res.output
                                        , isError = res.isError
                                        }
                                in
                                finalizeStateUpdate
                                    { model
                                        | repoState = InColocated { col | jj = Just nextJj, git = nextGit }
                                        , splitTui = Nothing
                                        , termEntries = model.termEntries ++ [ entry ]
                                    }
                                    res.uiActions
                                    (Just "terminal-input")

                        Nothing ->
                            ( { model | splitTui = Nothing }, focusElement "terminal-input" )

                _ ->
                    ( { model | splitTui = Nothing }, focusElement "terminal-input" )

        CancelSplit ->
            cancelSplitTui model


loadChapter : String -> Model -> ( Model, Cmd Msg )
loadChapter chId model =
    case Catalog.chapterById chId of
        Nothing ->
            ( model, Cmd.none )

        Just ch ->
            let
                repo =
                    ch.setup ()

                stepIdsToClear =
                    List.map .id ch.steps |> Set.fromList

                nextCompletedSteps =
                    Set.diff model.completedSteps stepIdsToClear
            in
            ( { model
                | mode = ModeChapter ch.id
                , repoState = repo
                , activeFile = ch.initialFile
                , editorDraft = readFileText ch.initialFile repo
                , editorDirty = False
                , describeBuffer = Nothing
                , resolveBuffer = Nothing
                , selectedCommit = Nothing
                , centerTab = TabTerminal
                , termEntries = []
                , termInput = ""
                , completionHints = []
                , ranCommands = []
                , completedSteps = nextCompletedSteps
                , copiedCmd = Nothing
                , showRosettaModal = False
                , rebaseTodoModal = Nothing
                , splitTui = Nothing
              }
            , Cmd.batch [ scrollIntoView ("chapter-" ++ ch.id), focusElement "terminal-input" ]
            )



runCommand : String -> Model -> ( Model, Cmd Msg )
runCommand raw model =
    let
        trimmed =
            String.trim raw

        promptStr =
            VsCode.promptForState model.repoState
    in
    if trimmed == "" then
        let
            blankEntry =
                { prompt = Just promptStr, command = Just "", lines = [], isError = False }
        in
        ( { model | termEntries = model.termEntries ++ [ blankEntry ], termInput = "" }
        , scrollToBottom "terminal-output"
        )

    else
        let
            ( nextRepo, res ) =
                Shell.executeLine trimmed model.repoState

            echoEntry =
                { prompt = Just promptStr
                , command = Just trimmed
                , lines = res.output
                , isError = res.isError
                }

            clearRequested =
                List.any (\a -> a == ClearTerminal) res.uiActions

            nextEntries =
                if clearRequested then
                    []

                else
                    model.termEntries ++ [ echoEntry ]

            nextHistory =
                if List.head model.cmdHistory == Just trimmed then
                    model.cmdHistory

                else
                    trimmed :: model.cmdHistory

            -- Auto-focus file in editor if command mentions a known repo file
            mentionedFile =
                Shell.currentFileNames nextRepo
                    |> List.filter (\f -> String.contains f trimmed)
                    |> List.head

            nextActiveFile =
                Maybe.withDefault model.activeFile mentionedFile

            nextSelectedCommit =
                if mentionedFile /= Nothing then
                    Nothing

                else
                    model.selectedCommit

            m1 =
                { model
                    | repoState = nextRepo
                    , activeFile = nextActiveFile
                    , selectedCommit = nextSelectedCommit
                    , termEntries = nextEntries
                    , termInput = ""
                    , cmdHistory = nextHistory
                    , historyIndex = Nothing
                    , completionHints = []
                    , ranCommands = trimmed :: model.ranCommands
                    , copiedCmd = Nothing
                }
        in
        finalizeStateUpdate m1 res.uiActions (Just "terminal-input")


applyFileEdit : String -> String -> Model -> ( Model, Cmd Msg )
applyFileEdit path content model =
    let
        ( nextRepo, notes ) =
            Shell.editFileInState path content model.repoState

        m1 =
            { model
                | repoState = nextRepo
                , activeFile = path
                , editorDraft = content
                , editorDirty = False
            }
    in
    finalizeStateUpdate m1 (List.map RebaseNote notes) Nothing


applyDescribeBuffer : DescribeBuffer -> Model -> ( Model, Cmd Msg )
applyDescribeBuffer buf model =
    let
        ( nextRepo, res ) =
            case model.repoState of
                InJj jj ->
                    let
                        ( r, cr ) =
                            case buf.mode of
                                ModeDescribe ->
                                    Jj.applyDescription buf.changeId buf.draft jj

                                ModeCommit ->
                                    Jj.applyCommitWithDescription buf.draft jj
                    in
                    ( InJj r, cr )

                InColocated col ->
                    let
                        ( r, cr ) =
                            case buf.mode of
                                ModeDescribe ->
                                    Colocated.applyDescription buf.changeId buf.draft col

                                ModeCommit ->
                                    Colocated.applyCommitWithDescription buf.draft col
                    in
                    ( InColocated r, cr )

                InGit _ ->
                    ( model.repoState
                    , { output = [ [ ansi Red "Not in a jj repository." ] ], isError = True, uiActions = [] }
                    )

        entry =
            { prompt = Nothing
            , command = Nothing
            , lines = res.output
            , isError = res.isError
            }

        m1 =
            { model
                | repoState = nextRepo
                , describeBuffer = Nothing
                , termEntries = model.termEntries ++ [ entry ]
            }
    in
    finalizeStateUpdate m1 res.uiActions (Just "terminal-input")


cancelDescribeBuffer : Model -> ( Model, Cmd Msg )
cancelDescribeBuffer model =
    let
        cancelMsg =
            case model.describeBuffer |> Maybe.map .mode of
                Just ModeCommit ->
                    "Commit cancelled."

                _ ->
                    "Description unchanged."

        entry =
            { prompt = Nothing
            , command = Nothing
            , lines = [ [ Engine.Types.dim cancelMsg ] ]
            , isError = False
            }
    in
    ( { model
        | describeBuffer = Nothing
        , termEntries = model.termEntries ++ [ entry ]
      }
    , Cmd.batch [ scrollToBottom "terminal-output", focusElement "terminal-input" ]
    )


applyResolveBuffer : ResolveBuffer -> Model -> ( Model, Cmd Msg )
applyResolveBuffer buf model =
    let
        ( nextRepo, res ) =
            case model.repoState of
                InJj jj ->
                    let
                        ( r, cr ) =
                            Jj.applyResolve buf.changeId buf.path buf.draft jj
                    in
                    ( InJj r, cr )

                InColocated col ->
                    let
                        ( r, cr ) =
                            Colocated.applyResolve buf.changeId buf.path buf.draft col
                    in
                    ( InColocated r, cr )

                InGit _ ->
                    ( model.repoState
                    , { output = [ [ ansi Red "Not in a jj repository." ] ], isError = True, uiActions = [] }
                    )

        entry =
            { prompt = Nothing
            , command = Nothing
            , lines = res.output
            , isError = res.isError
            }

        m1 =
            { model
                | repoState = nextRepo
                , resolveBuffer =
                    if res.isError then
                        model.resolveBuffer

                    else
                        Nothing
                , termEntries = model.termEntries ++ [ entry ]
            }

        focusTarget =
            if res.isError then
                Just "code-editor-textarea"

            else
                Just "terminal-input"
    in
    finalizeStateUpdate m1 res.uiActions focusTarget


cancelResolveBuffer : Model -> ( Model, Cmd Msg )
cancelResolveBuffer model =
    let
        entry =
            { prompt = Nothing
            , command = Nothing
            , lines = [ [ Engine.Types.dim "Resolve cancelled." ] ]
            , isError = False
            }
    in
    ( { model
        | resolveBuffer = Nothing
        , termEntries = model.termEntries ++ [ entry ]
      }
    , Cmd.batch [ scrollToBottom "terminal-output", focusElement "terminal-input" ]
    )


cancelSplitTui : Model -> ( Model, Cmd Msg )
cancelSplitTui model =
    let
        entry =
            { prompt = Nothing
            , command = Nothing
            , lines = [ [ Engine.Types.dim "Split cancelled." ] ]
            , isError = False
            }
    in
    ( { model
        | splitTui = Nothing
        , termEntries = model.termEntries ++ [ entry ]
      }
    , Cmd.batch [ scrollToBottom "terminal-output", focusElement "terminal-input" ]
    )


finalizeStateUpdate : Model -> List UiAction -> Maybe String -> ( Model, Cmd Msg )
finalizeStateUpdate model actions defaultFocus =
    let
        nextFile =
            ensureValidFile model.activeFile model.repoState

        nextDraft =
            if model.editorDirty && nextFile == model.activeFile then
                model.editorDraft

            else
                readFileText nextFile model.repoState

        applyAction act ( m, focusTarget ) =
            case act of
                ClearTerminal ->
                    ( { m | termEntries = [] }, focusTarget )

                FocusEditor path ->
                    ( { m
                        | activeFile = path
                        , selectedCommit = Nothing
                        , describeBuffer = Nothing
                        , resolveBuffer = Nothing
                        , editorDraft = readFileText path m.repoState
                        , editorDirty = False
                      }
                    , Just "code-editor-textarea"
                    )

                OpenDescribeBuffer info ->
                    ( { m
                        | selectedCommit = Nothing
                        , resolveBuffer = Nothing
                        , describeBuffer =
                            Just
                                { changeId = info.changeId
                                , shortId = info.shortId
                                , filename = "editor-" ++ info.shortId ++ ".jjdescription"
                                , draft = info.initialText
                                , mode = info.mode
                                }
                      }
                    , Just "code-editor-textarea"
                    )

                OpenResolveBuffer info ->
                    ( { m
                        | selectedCommit = Nothing
                        , describeBuffer = Nothing
                        , resolveBuffer =
                            Just
                                { changeId = info.changeId
                                , shortId = info.shortId
                                , path = info.path
                                , filename = "resolve-" ++ info.shortId ++ "/" ++ info.path
                                , draft = info.initialText
                                , leftText = info.leftText
                                , rightText = info.rightText
                                , leftLabel = info.leftLabel
                                , rightLabel = info.rightLabel
                                }
                      }
                    , Just "code-editor-textarea"
                    )

                OpenInteractiveRebase todos ->
                    ( { m | rebaseTodoModal = Just todos }, focusTarget )

                OpenSplitTui info ->
                    ( { m
                        | centerTab = TabTerminal
                        , splitTui =
                            Just
                                { commitId = info.commitId
                                , files = info.files
                                , selected = List.take 1 info.files
                                , cursor = 0
                                , message = info.message
                                }
                      }
                    , Just "split-tui"
                    )

                RebaseNote note ->
                    ( { m
                        | termEntries =
                            m.termEntries
                                ++ [ { prompt = Nothing
                                     , command = Nothing
                                     , lines = [ [ ansi Cyan note ] ]
                                     , isError = False
                                     }
                                   ]
                      }
                    , focusTarget
                    )

        ( mAfterActs, finalFocus ) =
            List.foldl applyAction
                ( { model
                    | activeFile = nextFile
                    , editorDraft = nextDraft
                    , editorDirty =
                        if nextFile /= model.activeFile then
                            False

                        else
                            model.editorDirty
                  }
                , defaultFocus
                )
                actions

        ( mWithProgress, progressCmd ) =
            evaluateChapterProgress mAfterActs

        focusCmd =
            case finalFocus of
                Just targetId ->
                    focusElement targetId

                Nothing ->
                    Cmd.none
    in
    ( mWithProgress
    , Cmd.batch [ scrollToBottom "terminal-output", focusCmd, progressCmd ]
    )


evaluateChapterProgress : Model -> ( Model, Cmd Msg )
evaluateChapterProgress model =
    case model.mode of
        ModeComplete ->
            ( model, Cmd.none )

        ModeChapter chId ->
            case Catalog.chapterById chId of
                Nothing ->
                    ( model, Cmd.none )

                Just ch ->
                    let
                        ctx : StepContext
                        ctx =
                            { repo = model.repoState
                            , ranCommands = model.ranCommands
                            }

                        prevActive =
                            ch.steps
                                |> List.filter (\s -> not (Set.member s.id model.completedSteps))
                                |> List.head
                                |> Maybe.map .id

                        -- Only check the current (first uncompleted) step; never skip ahead.
                        nextCompletedSteps =
                            advanceCompletedSteps ch.steps ctx model.completedSteps

                        nextActiveStep =
                            ch.steps
                                |> List.filter (\s -> not (Set.member s.id nextCompletedSteps))
                                |> List.head

                        nextActive =
                            nextActiveStep |> Maybe.map .id

                        allDone =
                            nextActive == Nothing && not (List.isEmpty ch.steps)

                        nextCompletedChapters =
                            if allDone then
                                Set.insert ch.id model.completedChapters

                            else
                                model.completedChapters

                        saveCmd =
                            if nextCompletedChapters /= model.completedChapters then
                                saveProgress (Encode.list Encode.string (Set.toList nextCompletedChapters))

                            else
                                Cmd.none

                        scrollCmd =
                            if nextActive /= prevActive then
                                case nextActive of
                                    Just stepId ->
                                        scrollIntoView ("step-" ++ stepId)

                                    Nothing ->
                                        scrollIntoView ("chapter-done-" ++ ch.id)

                            else
                                Cmd.none

                        nextFocusFile =
                            if nextActive /= prevActive && model.describeBuffer == Nothing && model.resolveBuffer == Nothing && model.splitTui == Nothing then
                                nextActiveStep
                                    |> Maybe.andThen (\s -> stepTargetFile s model.repoState)

                            else
                                Nothing

                        mWithFile =
                            case nextFocusFile of
                                Just targetPath ->
                                    { model
                                        | activeFile = targetPath
                                        , selectedCommit = Nothing
                                        , editorDraft = readFileText targetPath model.repoState
                                        , editorDirty = False
                                    }

                                Nothing ->
                                    model
                    in
                    ( { mWithFile
                        | completedSteps = nextCompletedSteps
                        , completedChapters = nextCompletedChapters
                      }
                    , Cmd.batch [ saveCmd, scrollCmd ]
                    )


stepTargetFile : StoryStep -> RepoState -> Maybe String
stepTargetFile step repo =
    let
        cmd =
            String.trim (step.exampleCmd repo)
    in
    if String.startsWith "sed " cmd || (String.startsWith "echo " cmd && String.contains ">" cmd) then
        Shell.currentFileNames repo
            |> List.filter (\f -> String.contains f cmd)
            |> List.head

    else
        Nothing


stepHistory : Int -> Model -> ( Model, Cmd Msg )
stepHistory delta model =
    let
        len =
            List.length model.cmdHistory
    in
    if len == 0 then
        ( model, Cmd.none )

    else
        let
            nextIdx =
                case model.historyIndex of
                    Nothing ->
                        if delta > 0 then
                            Just 0

                        else
                            Nothing

                    Just i ->
                        let
                            candidate =
                                i + delta
                        in
                        if candidate < 0 then
                            Nothing

                        else if candidate >= len then
                            Just (len - 1)

                        else
                            Just candidate

            nextInput =
                case nextIdx of
                    Nothing ->
                        ""

                    Just i ->
                        List.drop i model.cmdHistory |> List.head |> Maybe.withDefault ""
        in
        ( { model | historyIndex = nextIdx, termInput = nextInput }, Cmd.none )


ensureValidFile : String -> RepoState -> String
ensureValidFile current repoState =
    let
        files =
            Shell.currentFileNames repoState
    in
    if List.member current files then
        current

    else
        List.head files |> Maybe.withDefault current


stripConflictMarkers : String -> String
stripConflictMarkers text =
    String.lines text
        |> List.filter
            (\line ->
                not
                    (String.startsWith "<<<<<<< " line
                        || String.startsWith ">>>>>>> " line
                        || line
                        == "======="
                        || String.startsWith "%%%%%%% " line
                        || String.startsWith "+++++++ " line
                    )
            )
        |> String.join "\n"



-- VIEW


view : Model -> Html Msg
view model =
    let
        ( activeChapter, isComplete, statusRight ) =
            case model.mode of
                ModeChapter id ->
                    let
                        ch =
                            Catalog.chapterById id

                        lbl =
                            ch
                                |> Maybe.map (\c -> "Chapter " ++ pad2 c.number ++ " / " ++ String.fromInt (List.length Catalog.allChapters))
                                |> Maybe.withDefault ""
                    in
                    ( ch, False, lbl )

                ModeComplete ->
                    ( Nothing, True, "Complete · " ++ String.fromInt (List.length Catalog.allChapters) ++ " / " ++ String.fromInt (List.length Catalog.allChapters) )
    in
    div [ Attr.class "page-shell" ]
        [ div [ Attr.class "layout" ]
            [ VsCode.viewVsCodeWindow
                { repoState = model.repoState
                , activeFile = model.activeFile
                , editorDraft = model.editorDraft
                , editorDirty = model.editorDirty
                , describeBuffer = model.describeBuffer
                , resolveBuffer = model.resolveBuffer
                , selectedCommit = model.selectedCommit
                , centerTab = model.centerTab
                , termEntries = model.termEntries
                , termInput = model.termInput
                , completionHints = model.completionHints
                , splitTui = model.splitTui
                , statusRight = statusRight
                }
            , Timeline.viewTimelineColumn
                { activeChapter = activeChapter
                , isComplete = isComplete
                , repoState = model.repoState
                , completedSteps = model.completedSteps
                , completedChapters = model.completedChapters
                , copiedCmd = model.copiedCmd
                , theme = model.theme
                }
            ]
        , if model.showRosettaModal then
            Layout.viewRosettaModal

          else
            Html.text ""
        , case model.rebaseTodoModal of
            Just todos ->
                Inspector.viewInteractiveRebaseModal todos

            Nothing ->
                Html.text ""
        ]


pad2 : Int -> String
pad2 n =
    if n < 10 then
        "0" ++ String.fromInt n

    else
        String.fromInt n
