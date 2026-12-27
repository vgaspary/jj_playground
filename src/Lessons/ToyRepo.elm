module Lessons.ToyRepo exposing
    ( baseFiles
    , cargoTomlBase
    , configBase
    , mainBase
    , mkGitCommit
    , mkGitRepo
    , mkJjCommit
    , mkJjRepo
    , readmeBase
    , renderBase
    , replaceLine
    , snakeBase
    )

import Dict exposing (Dict)
import Engine.Git as Git exposing (GitCommit, GitHead(..), GitRepo)
import Engine.Hash as Hash
import Engine.Jj as Jj exposing (JjCommit, JjRepo, UpstreamState)
import Engine.Types exposing (FileState(..), FileTree)
import Set


cargoTomlBase : String
cargoTomlBase =
    """[package]
name = "snake"
version = "0.1.0"
edition = "2021"

[profile.release]
lto = true"""


readmeBase : String
readmeBase =
    """# snake

Tiny terminal Snake game written in Rust.

## Controls
- w / a / s / d to steer
- p to pause
- q to quit"""


configBase : String
configBase =
    """pub struct Config {
    pub width: usize,
    pub height: usize,
    pub tick_ms: u64,
    pub food_points: u32,
}

pub fn default_config() -> Config {
    Config {
        width: 20,
        height: 12,
        tick_ms: 120,
        food_points: 10,
    }
}"""


snakeBase : String
snakeBase =
    """pub fn hit_wall(x: i32, y: i32, width: i32, height: i32) -> bool {
    x < 0 || y < 0 || x >= width || y >= height
}

pub fn next_speed(score: u32) -> u64 {
    if score >= 50 { 80 } else { 120 }
}"""


renderBase : String
renderBase =
    """pub fn head_glyph() -> char {
    '@'
}

pub fn format_score(score: u32) -> String {
    format!("score: {}pts", score)
}"""


mainBase : String
mainBase =
    """mod config;
mod render;
mod snake;

pub fn title_banner() -> &'static str {
    "SNAKE"
}

pub fn status_line(alive: bool, score: u32) -> String {
    if !alive {
        return "game over".to_string();
    }
    render::format_score(score)
}

fn main() {
    let cfg = config::default_config();
    println!("{} ({}x{})", title_banner(), cfg.width, cfg.height);
    println!("{}", status_line(true, 0));
}"""


baseFiles : Dict String String
baseFiles =
    Dict.fromList
        [ ( "Cargo.toml", cargoTomlBase )
        , ( "README.md", readmeBase )
        , ( "src/config.rs", configBase )
        , ( "src/main.rs", mainBase )
        , ( "src/render.rs", renderBase )
        , ( "src/snake.rs", snakeBase )
        ]


replaceLine : String -> String -> String -> String
replaceLine old new text =
    String.replace old new text


mkGitCommit : String -> List String -> String -> Dict String String -> Int -> GitCommit
mkGitCommit seed parents message files ts =
    { id = Hash.gitShaFromSeed seed
    , parents = parents
    , message = message
    , files = files
    , timestamp = ts
    }


mkGitRepo :
    { commits : List GitCommit
    , branches : List ( String, String )
    , remoteBranches : List ( String, String )
    , remoteCommits : List GitCommit
    , head : GitHead
    }
    -> GitRepo
mkGitRepo cfg =
    let
        commitDict =
            List.foldl (\c acc -> Dict.insert c.id c acc) Dict.empty cfg.commits

        remoteCommitDict =
            List.foldl (\c acc -> Dict.insert c.id c acc) Dict.empty cfg.remoteCommits

        headId =
            case cfg.head of
                Git.Attached branch ->
                    List.filter (\( b, _ ) -> b == branch) cfg.branches
                        |> List.head
                        |> Maybe.map Tuple.second
                        |> Maybe.withDefault ""

                Git.Detached id ->
                    id

        headFiles =
            Dict.get headId commitDict
                |> Maybe.map .files
                |> Maybe.withDefault baseFiles
    in
    { commits = commitDict
    , branches = Dict.fromList cfg.branches
    , remoteBranches = Dict.fromList cfg.remoteBranches
    , remoteCommits = remoteCommitDict
    , head = cfg.head
    , index = headFiles
    , workingTree = Dict.map (\_ v -> Clean v) headFiles
    , stashes = []
    , reflog =
        if headId == "" then
            []

        else
            [ { target = headId, action = "initial HEAD" } ]
    , rebaseState = Nothing
    , stepCounter = List.length cfg.commits + 1
    }


mkJjCommit :
    { changeSeed : String
    , parents : List String
    , description : String
    , files : Dict String String
    , immutable : Bool
    , timestamp : Int
    }
    -> JjCommit
mkJjCommit cfg =
    let
        chgId =
            Hash.changeIdFromSeed cfg.changeSeed

        cid =
            Hash.commitIdFromSeed (cfg.changeSeed ++ ":" ++ cfg.description)
    in
    { changeId = chgId
    , commitId = cid
    , parents = cfg.parents
    , description = cfg.description
    , files = Dict.map (\_ v -> Clean v) cfg.files
    , immutable = cfg.immutable
    , timestamp = cfg.timestamp
    }


mkJjRepo :
    { commits : List JjCommit
    , workingCopyId : String
    , bookmarks : List ( String, String )
    , remoteBookmarks : List ( String, String )
    , remoteUpstream : Maybe UpstreamState
    }
    -> JjRepo
mkJjRepo cfg =
    let
        localBookmarks =
            Dict.fromList cfg.bookmarks

        remoteBookmarks =
            Dict.fromList cfg.remoteBookmarks

        trackedBookmarks =
            Dict.keys localBookmarks
                |> List.filter (\n -> Dict.member (n ++ "@origin") remoteBookmarks)
                |> Set.fromList

        base =
            { commits = List.foldl (\c acc -> Dict.insert c.changeId c acc) Dict.empty cfg.commits
            , workingCopyId = cfg.workingCopyId
            , bookmarks = localBookmarks
            , remoteBookmarks = remoteBookmarks
            , trackedBookmarks = trackedBookmarks
            , remoteUpstream = cfg.remoteUpstream
            , opLog = []
            , undoCursor = Nothing
            , stepCounter = List.length cfg.commits + 1
            }
    in
    Jj.recordOp "initial repo state" base
