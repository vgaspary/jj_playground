module Lessons.ToyRepo exposing
    ( apiBase
    , authBase
    , baseFiles
    , configBase
    , mkGitCommit
    , mkGitRepo
    , mkJjCommit
    , mkJjRepo
    , readmeBase
    , replaceLine
    , utilsBase
    )

import Dict exposing (Dict)
import Engine.Git as Git exposing (GitCommit, GitHead(..), GitRepo)
import Engine.Hash as Hash
import Engine.Jj as Jj exposing (JjCommit, JjRepo, UpstreamState)
import Engine.Types exposing (FileState(..), FileTree)


readmeBase : String
readmeBase =
    """# pulse-api

Tiny health & auth service used across the jj playground.

## Endpoints
- GET /health
- POST /login
- GET /metrics"""


configBase : String
configBase =
    """{
  "service": "pulse-api",
  "port": 3000,
  "timeoutMs": 5000,
  "logLevel": "info",
  "rateLimit": 100
}"""


authBase : String
authBase =
    """export function verifyToken(token: string): boolean {
  if (!token) return false;
  return token.startsWith("pls_");
}

export function getRole(token: string): string {
  return verifyToken(token) ? "member" : "guest";
}"""


apiBase : String
apiBase =
    """import { verifyToken } from "./auth";

export function handleHealth(): string {
  return "ok";
}

export function handleMetrics(token: string): string {
  if (!verifyToken(token)) return "401 unauthorized";
  return "uptime=99.9%";
}"""


utilsBase : String
utilsBase =
    """export function log(level: string, msg: string): string {
  return `[${level}] ${msg}`;
}

export function formatMs(ms: number): string {
  return `${ms}ms`;
}"""


baseFiles : Dict String String
baseFiles =
    Dict.fromList
        [ ( "README.md", readmeBase )
        , ( "config.json", configBase )
        , ( "auth.ts", authBase )
        , ( "api.ts", apiBase )
        , ( "utils.ts", utilsBase )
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

        branchDict =
            Dict.fromList cfg.branches

        headId =
            case cfg.head of
                Attached b ->
                    Dict.get b branchDict |> Maybe.withDefault ""

                Detached id ->
                    id

        headFiles =
            Dict.get headId commitDict
                |> Maybe.map .files
                |> Maybe.withDefault baseFiles

        maxTs =
            List.map .timestamp cfg.commits |> List.maximum |> Maybe.withDefault 1
    in
    { commits = commitDict
    , branches = branchDict
    , remoteBranches = Dict.fromList cfg.remoteBranches
    , remoteCommits = List.foldl (\c acc -> Dict.insert c.id c acc) Dict.empty cfg.remoteCommits
    , head = cfg.head
    , index = headFiles
    , workingTree = Dict.map (\_ v -> Clean v) headFiles
    , stashes = []
    , rebaseState = Nothing
    , reflog = [ { target = headId, action = "initial state" } ]
    , stepCounter = maxTs + 1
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
            if cfg.changeSeed == "root" then
                "zzzzzzzz"

            else
                Hash.changeIdFromSeed cfg.changeSeed

        cid =
            Hash.commitIdFromSeed (cfg.changeSeed ++ ":" ++ String.fromInt cfg.timestamp)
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
        commitDict =
            List.foldl (\c acc -> Dict.insert c.changeId c acc) Dict.empty cfg.commits

        maxTs =
            List.map .timestamp cfg.commits |> List.maximum |> Maybe.withDefault 1
    in
    { commits = commitDict
    , workingCopyId = cfg.workingCopyId
    , bookmarks = Dict.fromList cfg.bookmarks
    , remoteBookmarks = Dict.fromList cfg.remoteBookmarks
    , remoteUpstream = cfg.remoteUpstream
    , opLog = []
    , undoCursor = Nothing
    , stepCounter = maxTs + 1
    }
        |> Jj.recordOp "initial repository state"
