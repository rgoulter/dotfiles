# Shared GitHub branch rulesets

Applied 2026-11-30 to dotfiles, keyboard-labs, my-hakyll-blog,
nix-user-repository and smart-keymap (see the org-agentic rollout item).

One `master-protect` ruleset for the tracked public repos, so agent-driven
work goes through green pull requests while Richard keeps leeway via a
bypass. Source of truth for the rollout task in org-agentic
(`GitHub: shared master-protect rulesets ...`).

## Layout

- `ruleset-base.json` — shared body: block direct pushes, deletion and
  force-pushes on the default branch; pull requests need one approval and
  green required checks; rebase-only merges. Bypass: `rgoulter` exempt.
- `required-checks.json` — per-repo required status-check contexts, plus
  notes on the shaky entries.
- `apply.sh` — dry-run by default; `--apply` creates or updates the
  `master-protect` ruleset on each repo via `gh api`.

## Usage

```sh
./apply.sh            # preview payloads, no writes
./apply.sh --apply    # create or update the rulesets
```

## Before enforcing

- Verify every context name against a live pull request
  (`gh pr checks <n> --repo rgoulter/<repo>`). Matrix jobs without an
  explicit `name:` produce contexts like `check (ubuntu-latest)`.
- smart-keymap: the list comes from PR 739; drop paths-filtered jobs.
- my-hakyll-blog: two workflows emit `build (ubuntu-latest)`; consider
  distinct job names.
- Rollout adds a `* @rgoulter` CODEOWNERS file to the repos missing one
  (all except keyboard-labs), since the base requires code-owner review.
- Open decisions: rebase-only merges, strict up-to-date policy,
  `require_extra_approval_for_unattributed_changes` (copied from the
  current keyboard-labs ruleset; confirm the semantics are wanted).

## Excluded

- private-config and the org tree are private repos on the free plan:
  the API refuses rulesets there (HTTP 403, needs Pro). Convention only.
- smart-keymap currently has no pull-request rule and keyboard-labs has no
  required checks; applying the base tightens both. That is intended.
