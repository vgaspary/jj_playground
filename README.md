# jj playground

An interactive browser-based playground for learning [Jujutsu (`jj`)](https://github.com/jj-vcs/jj) tailored for developers who already know Git.

Built with **Elm** — zero npm, zero Node build tooling, pure static output (`public/`).

## Features

- **Do it in Git, then in jj**: Every comparison lesson lets you solve the scenario in Git first (or skip straight to jj), then solve the exact same scenario in jj, ending with a side-by-side recap.
- **Animated SVG commit DAG**: Keyed SVG transitions let commits visibly glide when rebased, split, absorbed, or megamerged.
- **Real mental-model simulation**:
  - Git mode explicitly models Working Tree, Staging Index, Stash Stack, `HEAD`, and mid-rebase conflict halts.
  - jj mode models Change IDs (with reverse-hex unique prefixes), Commit IDs, `@` auto-snapshotting, automatic descendant rebasing, first-class conflicts, megamerges, immutable operation log (`jj undo` / `jj op restore`), revsets, and bookmarks.
  - Colocated mode bridges `git` and `jj` over the same repo.
- **12 curated lessons across 4 Acts**, plus a **Free-Play Sandbox** and a **Git → jj Rosetta Stone**.

## Development

Requires `elm` installed on your `PATH`:

```bash
make build      # compile public/app.js
make build-opt  # optimized production build
make test       # run pure-Elm automated test suite
make serve      # serve public/ on http://localhost:8000
```

## Deployment

See [DEPLOY.md](DEPLOY.md) for serving `public/` on Linode with Caddy and automatic HTTPS.
