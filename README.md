# jj playground

An interactive browser-based playground for learning [Jujutsu (`jj`)](https://github.com/jj-vcs/jj) tailored for developers who already know Git.

Built with **Elm** — zero npm, zero Node build tooling, pure static output (`public/`).

## Features

- **12-chapter story-driven walkthrough**: Learn `jj` on a small pure-Rust `snake` game, starting by colocating `jj` into an existing Git repo (`jj git init --colocate`) and ending with zero lock-in (`rm -rf .jj`).
- **Floating VS Code workbench & monospace timeline**: Always-editable Rust files (`Ctrl+S`), `.jjdescription` editor tabs for bare `jj describe` / `jj commit` / `jj split`, an in-terminal `:builtin` split TUI, integrated terminal with true `jj` ANSI colors, Tab completion, and Dark+/Light+ themes.
- **Live `jj log` + `git log` projection**: Inspect both the `jj` graph and the underlying colocated Git history simultaneously while practicing `@` auto-snapshotting, short Change ID prefixes, automatic descendant rebasing, first-class conflicts, megamerges, `jj absorb`, `jj undo` / `jj op restore`, revsets, and bookmarks.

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
