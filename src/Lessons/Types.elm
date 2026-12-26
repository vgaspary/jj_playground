module Lessons.Types exposing
    ( Act(..)
    , Chapter
    , RosettaEntry
    , StepContext
    , StoryStep
    , actDescription
    , actLabel
    , advanceCompletedSteps
    , allActs
    )

import Engine.Shell exposing (RepoState)
import Set exposing (Set)


type Act
    = Act1MentalModel
    | Act2Rewriting
    | Act3Superpowers
    | Act4Adoption


allActs : List Act
allActs =
    [ Act1MentalModel, Act2Rewriting, Act3Superpowers, Act4Adoption ]


actLabel : Act -> String
actLabel act =
    case act of
        Act1MentalModel ->
            "Act I · Mental Model"

        Act2Rewriting ->
            "Act II · Rewriting History"

        Act3Superpowers ->
            "Act III · jj Superpowers"

        Act4Adoption ->
            "Act IV · Adopting jj"


actDescription : Act -> String
actDescription act =
    case act of
        Act1MentalModel ->
            "Colocate on top of Git, edit without staging, handle interruptions, and fix older commits."

        Act2Rewriting ->
            "Split, pluck, rebase, and absorb PR feedback without rebase anxiety."

        Act3Superpowers ->
            "First-class conflicts, megamerges, atomic undo, and revset queries."

        Act4Adoption ->
            "Syncing bookmarks with Git remotes and proving zero lock-in with rm -rf .jj."


type alias StepContext =
    { repo : RepoState
    , ranCommands : List String
    }


type alias StoryStep =
    { id : String
    , title : String
    , instruction : String
    , exampleCmd : RepoState -> String
    , check : StepContext -> Bool
    }


type alias Chapter =
    { id : String
    , number : Int
    , act : Act
    , title : String
    , subtitle : String
    , story : String
    , gitAside : String
    , initialFile : String
    , setup : () -> RepoState
    , steps : List StoryStep
    , recapNote : String
    }


type alias RosettaEntry =
    { category : String
    , gitCmd : String
    , jjCmd : String
    , note : String
    }


advanceCompletedSteps : List StoryStep -> StepContext -> Set String -> Set String
advanceCompletedSteps steps ctx completed =
    case List.filter (\s -> not (Set.member s.id completed)) steps of
        currentStep :: _ ->
            if currentStep.check ctx then
                Set.insert currentStep.id completed

            else
                completed

        [] ->
            completed
