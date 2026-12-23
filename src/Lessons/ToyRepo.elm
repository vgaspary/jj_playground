module Lessons.ToyRepo exposing
    ( authBase
    , baseFiles
    , cargoTomlBase
    , configBase
    , formatBase
    , mainBase
    , mkGitCommit
    , mkGitRepo
    , mkJjCommit
    , mkJjRepo
    , readmeBase
    , replaceLine
    )

import Dict exposing (Dict)
import Engine.Git as Git exposing (GitCommit, GitHead(..), GitRepo)
import Engine.Hash as Hash
import Engine.Jj as Jj exposing (JjCommit, JjRepo, UpstreamState)
import Engine.Types exposing (FileState(..), FileTree)


cargoTomlBase : String
cargoTomlBase =
    """[package]
name = "pulse"
version = "0.1.0"
edition = "2021"

[profile.release]
lto = true"""


readmeBase : String
readmeBase =
    """# pulse

Tiny Rust CLI for checking service health and tokens.

## Commands
- pulse check
- pulse metrics
- pulse version"""


configBase : String
configBase =
    """pub struct Config {
    pub service: &'static str,
    pub port: u16,
    pub timeout_ms: u64,
    pub rate_limit: u32,
}

pub fn default_config() -> Config {
    Config {
        service: "pulse",
        port: 3000,
        timeout_ms: 5000,
        rate_limit: 100,
    }
}"""


authBase : String
authBase =
    """pub fn verify_token(token: &str) -> bool {
    !token.is_empty() && token.starts_with("pls_")
}

pub fn get_role(token: &str) -> &'static str {
    if verify_token(token) { "member" } else { "guest" }
}"""


mainBase : String
mainBase =
    """mod auth;
mod config;
mod format;

pub fn handle_health() -> &'static str {
    "ok"
}

pub fn handle_metrics(token: &str) -> &'static str {
    if !auth::verify_token(token) {
        return "401 unauthorized";
    }
    "uptime=99.9%"
}

fn main() {
    let cfg = config::default_config();
    println!("{}", format::log_line("info", handle_health()));
    println!("listening on :{}", cfg.port);
}"""


formatBase : String
formatBase =
    """pub fn log_line(level: &str, msg: &str) -> String {
    format!("[{}] {}", level, msg)
}

pub fn format_ms(ms: u64) -> String {
    format!("{}ms", ms)
}"""


baseFiles : Dict String String
baseFiles =
    Dict.fromList
        [ ( "Cargo.toml", cargoTomlBase )
        , ( "README.md", readmeBase )
        , ( "src/auth.rs", authBase )
        , ( "src/config.rs", configBase )
        , ( "src/format.rs", formatBase )
        , ( "src/main.rs", mainBase )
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
        base =
            { commits = List.foldl (\c acc -> Dict.insert c.changeId c acc) Dict.empty cfg.commits
            , workingCopyId = cfg.workingCopyId
            , bookmarks = Dict.fromList cfg.bookmarks
            , remoteBookmarks = Dict.fromList cfg.remoteBookmarks
            , remoteUpstream = cfg.remoteUpstream
            , opLog = []
            , undoCursor = Nothing
            , stepCounter = List.length cfg.commits + 1
            }
    in
    Jj.recordOp "initial repo state" base
