---
name: vcs-workflow
description: >
  Git and Jujutsu (jj) workflow for Richard's repositories.
  Use for commit subjects, agent trailers, fixups, restacking, pull requests,
   and separating upstream tracking branches from downstream fork defaults.
metadata:
  short-description: "Git, Jujutsu, and fork conventions"
---

# VCS workflow

## Commits

- **Commit subjects in Richard's repositories:** prefer `<component>: <what changed>`.
  Name the subsystem or file being changed and use an imperative verb,
   for example, `usb: cancel pending IN transfers on reset`.
- **Commit subjects for upstream contributions:** follow the target repository's conventions.
  Check its contributor guide and recent commits in the area you're changing.
  If the project has no convention, use component-first when the component is useful context.

- **Organised, atomic commits** — one logical change each.
  Not one commit of everything, and not a new commit per tweak or review comment.
- **Amend or squash**
  `"fix"`, `"address review"`, `"typo"`, and `"oops"` into the commit they belong to.
  An open PR is still work in progress:
  prefer rewriting the branch (amend, squash, restack, force-push)
  over stacking fixup commits.

- **Agent commits:** use the configured bot identity when authorised, never Richard's identity by default.
  Record the agent or harness in an `Agent:` trailer and the actual model in a `Model:` trailer when verifiable.
  If the model is unknown, omit the trailer; do not infer it from the harness or current session.
  Preserve attribution for existing commits when rewriting history.
  In a squash, retain accurate credit for the work being combined.

## Fork branches

- Keep a clean fork branch named after the upstream default branch.
  Fast-forward it from upstream; do not put fork-only changes there.
- Use `rgoulter` for the default downstream integration branch.
  Base new downstream review branches on it and keep upstream contributions based on upstream.
  Leave existing pull request bases alone unless their scope is deliberately being changed.
- Check workflow branch filters, branch protection, release triggers, and open pull requests before changing a default branch.
  Verify builds on the integration branch before bringing in downstream changes.
- Rebase unpublished downstream patches onto the new upstream tip in a separate branch or worktree.
  Before rewriting a published branch, check who depends on it and get explicit approval.
  In Git, use an explicit lease against the reviewed remote tip; never force-push a tracking branch to fix drift.

## Jujutsu

- Use change IDs to identify work across rewrites and bookmarks to name branches for review.
  Inspect `jj log` and the resulting diff after restacking.
- With multiple remotes, set the repository's `trunk()` alias to the verified upstream default ref
   (for example, `main@upstream`), not the fork default.
  Fetch upstream first and check the resolved ref with `jj log -r 'trunk()'`.
- Start CLI agents with `agent-run COMMAND ...`. Doom's agent-shell does this automatically.
  Use `agent-run jj ...` (or `agent-plain jj ...` for captured output)
  when the agent was not started through the wrapper.
  These wrappers set the bot's Jujutsu author for the child process, not the user's interactive shell.
- Fetch and compare the remote bookmark before publishing; use an explicit remote and bookmark.
  The rules on push approval and published history apply to both Git and jj.

## Pull requests

- **Prefer several smaller, focused PRs**
  over one large PR when the work naturally splits.
- Clear scope and title; no unrelated drive-by changes.
  Don't expand an approved PR - open a follow-up.

### Contribution rules for Richard's repositories

- Put repo-specific coding conventions and contribution requirements in `CONTRIBUTING.md`.
  Give contributors the actual format, lint, and test commands and explain when hardware checks are needed.
- AI-assisted contributions are welcome.
  Open the pull request body with a few sentences written by its human author explaining what they want to change and why.
  Keep that opening in their words; ask for it if it is missing.
  AI can help with the change and the rest of the description.
- Keep commits focused and reviewable.
  Test the behaviour that changed, make tests readable, and report what ran and what remains unverified.
- When contributing elsewhere, follow the target repository's contribution and AI-use rules.
