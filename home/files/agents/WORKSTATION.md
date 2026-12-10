# Workstation

Agent-facing notes on how this machine is laid out.

## Where things go

`~/org-agentic` is the agents' org repository.
Notes and todos live there; its `AGENTS.md` describes the conventions.
Notes and agent outputs go in that repository, not in `~/tmp`.

Worktrees live at `~/github/rgoulter/<repo>--<branch>`.

`~/tmp` is scratch space only.
Anything worth keeping moves to `~/org-agentic` or a repository.

## Changes to the system

Ask before making system or setup changes.
This covers installing packages, editing files outside a repository,
and applying a Home Manager or NixOS configuration.

## Recommendations

Make recommendations obvious, phrased as "I recommend X because Y".
Explain even basic points.
For example, say that a file is a log output and not a source,
so that the user need not infer which files matter.

## Deleting files

Agents may delete scratch files they created themselves without asking.
This covers logs, outputs, temp files under `~/tmp`, and other non-source files.
Ask before deleting the user's own files or any sources.

## Allowed roots

The directories that sandboxed agents may write to are listed in
`home/files/agents/sandbox-roots.txt` in the dotfiles repository.
That file is the only list.
Check it rather than relying on a copy here.
