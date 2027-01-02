# Agent instructions for this repository

Personal dotfiles managed with [Home Manager](https://github.com/nix-community/home-manager) and Nix flakes.

## Scope: stay in this repository

This is a **dotfiles configuration** repo. The files here are the source of
truth; live paths under `~/` are installed from them (`just switch`). To change
dotfiles, **edit tracked files in this repo**. Do not search, read, or edit
live home-directory copies, package installs (e.g. `~/doom-emacs`), or other
paths outside the tree.

If you think you need to look outside the repo (untracked `local.el`, a live
symlink target, another clone, the web for a personal snippet, …), **ask
first** and give a rationale: what is missing from the repo, what path you
want, and why. Wait for agreement before leaving the tree.

Exceptions that do not need asking: repo git, `just build` / `just fmt` / other
repo recipes, and skills already listed in the session (deployed copies under
`~/.agents/` or `~/.grok/`).

## Home Manager

Use **`just`** from the repo root (see `justfile`). Managed paths are declared in `home/default.nix` (and `home/grok.nix` / `home/themes.nix` where noted).

Home Manager **builds** a home configuration and, on switch, **installs symlinks and managed files** under `~/`. Editing files in this repo does not change what apps read until you apply — e.g. `home/files/doom/config.el` here is not live at `~/.config/doom/` until switch runs.

**After editing dotfiles, verify with a build** (does not change the live system):

```sh
just                  # default: build
just build
```

This runs `home-manager build --flake .#${USER}-${system}` and checks the configuration compiles.

### Nix flakes only see git-tracked files

This flake's source is the git tree. **New or edited paths are invisible to `just build` until they are at least staged** (`git add`). If build fails with "not tracked by Git", stage the paths (or commit them) and rebuild.

The same applies to new files under `home/files/agents/skills/` referenced from `home/default.nix`.

**Apply changes** (makes the built config live — rewrites symlinks and managed files under `~/`):

```sh
just switch           # alias: just apply
```

The flake attribute must match `$USER` and the current system (for example `richard.goulter-aarch64-darwin`, `rgoulter-x86_64-linux`). See `flake.nix` → `homeConfigurations` if build or switch fails.

Other recipes:

```sh
just fmt              # treefmt via the flake
```

Agents: prefer **`just build`** as the post-change check. Do not run `just switch` unless the user asks to apply.

## Emacs: Doom is primary

Day-to-day Emacs is **Doom Emacs**, launched via **Chemacs2**.

| What | Path |
| --- | --- |
| Doom install (not in this repo) | `~/doom-emacs` |
| `$DOOMDIR` (symlinked from repo) | `~/.config/doom/` → `home/files/doom/` |
| Chemacs profile selector | `~/.emacs-profile` → `home/files/chemacs/profile` (default: `doom`) |
| Chemacs profiles | `home/files/chemacs/profiles.el` |
| Machine-local Emacs Lisp | `~/.config/doom/local.el` (not tracked; see `home/files/local.el.template`) |

Tracked Doom files (via `just switch` → `~/.config/doom/`):

- `home/files/doom/init.el` — enabled modules (`doom sync` after changes)
- `home/files/doom/packages.el` — extra packages (`doom sync` after changes)
- `home/files/doom/config.el` — private config (`use-package!`, `after!`, `map!`, etc.)
- `home/files/doom/lisp/*.el` — local libraries (e.g. `ffmpeg-device.el`)

A legacy **straight.el** profile still exists as Chemacs `"default"` (`home/files/emacs-rgoulter/`), but treat **Doom** as the canonical Emacs setup unless asked otherwise.

### Doom conventions in `home/files/doom/config.el`

- Prefer **`use-package!`** for packages you own (hooks, keys, defer) — see `blamer`, `copilot`, `ranger`.
- Use **`after!`** for post-load tweaks to Doom modules; keep **`after!` blocks in alphabetical order** at the end of the file.
- Use **`use-package!`** for extra packages from `packages.el` (especially when they need `:commands` autoloads or keybindings at startup).
- Wrap package-specific settings in `after!` / `use-package!` so Doom loads them in the right order.
- After changing `home/files/doom/packages.el` or `home/files/doom/init.el`, also run **`doom sync`** in `~/doom-emacs`.
- A running Emacs session may need `M-x doom/reload` to pick up `config.el` / `lisp/` keybinding changes after switch.

### AI agents in Emacs

Grok Build is first-class in **agent-shell** (`agent-shell-xai`; `agent-shell-xai-start-grok`). Wired from `home/files/doom/config.el` with `use-package! agent-shell` (no preferred agent). Leader keys under `SPC o l`: picker `a`, Claude `c`, Codex `x`, Cursor `u`, Grok `g`, Pi `p`. Only `(package! agent-shell)` is needed in `packages.el`; straight installs `acp` and `shell-maker` as dependencies. Builtin agents need their ACP CLIs on PATH (`grok` for Grok Build).

**Sandboxed `gh`:** CLI and Doom agent-shell launches use `agent-run`, which chains `agent-run-jj` and `agent-run-gh`.
The GH wrapper reads the bot token from `pass` (default `pat/github/rgoulter-bot`) and exports `GH_TOKEN` and `GITHUB_TOKEN` only for the child process.
Override the password-store entry with `AGENT_RUN_GH_PASS_ENTRY`, or inject an explicit bot token using `AGENT_RUN_GH_TOKEN`.
The wrapper fails if the token is unavailable, rather than falling back to personal auth; use `agent-run-jj` for a local-only command.
This scopes `gh` authentication, not SSH Git pushes.

## Other layout notes

- **Shell**: fish — `home/files/fish/`
- **Grok CLI config**: `home/files/grok/config.toml` and `home/files/grok/sandbox.toml` → `~/.grok/` (via `home/grok.nix`)
- **Pi agent assets**: `home/files/pi/agent/` (themes/extensions; separate from Doom)
- **Nix module entrypoint**: `home/default.nix` exports `homeManagerModules.dotfiles`
- **Agent skills**: `home/files/agents/skills/` → `~/.agents/skills/` via Home Manager (cross-runtime; see [Agent Skills](https://agentskills.io))

When editing config, match existing style in the target file. Keep changes focused; do not refactor unrelated dotfiles.

## Git and pull requests

For commit and PR conventions across Richard's repositories, follow the user-scope **`vcs-workflow`** skill (`home/files/agents/skills/vcs-workflow/`, deployed to `~/.agents/skills/vcs-workflow/`). Summary: organised atomic commits; smaller focused PRs; amend or squash fixups instead of chains of "fixed …" commits.
