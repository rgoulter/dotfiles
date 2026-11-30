#!/usr/bin/env bash
# Apply (or preview) the shared master-protect ruleset to tracked public repos.
#
# Default is dry-run: print what would change. Pass --apply to create or
# update the rulesets via the GitHub API. OWNER overrides the account.
#
# Usage:
#   ./apply.sh [--apply]          # OWNER defaults to rgoulter
set -euo pipefail

OWNER="${OWNER:-rgoulter}"
MODE="${1:---dry-run}"

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
BASE="$SCRIPT_DIR/ruleset-base.json"
CHECKS="$SCRIPT_DIR/required-checks.json"

command -v gh >/dev/null || {
  echo "gh is required" >&2
  exit 1
}
command -v jq >/dev/null || {
  echo "jq is required" >&2
  exit 1
}

NAME="$(jq -r '.name' "$BASE")"

mapfile -t REPOS < <(jq -r '.repos | keys[]' "$CHECKS")

for repo in "${REPOS[@]}"; do
  body="$(mktemp)"
  jq --slurpfile checks "$CHECKS" --arg repo "$repo" '
		(.rules[] | select(.type == "required_status_checks")
			| .parameters.required_status_checks) = (
			$checks[0].repos[$repo] | map({context: .}))
	' "$BASE" >"$body"

  existing_id="$(gh api "repos/${OWNER}/${repo}/rulesets" --jq "[.[] | select(.name == \"${NAME}\") | .id][0] // empty")"

  if [ "$MODE" = "--apply" ]; then
    if [ -n "$existing_id" ]; then
      gh api --method PUT "repos/${OWNER}/${repo}/rulesets/${existing_id}" --input "$body" --jq '{id, name, enforcement}'
    else
      gh api --method POST "repos/${OWNER}/${repo}/rulesets" --input "$body" --jq '{id, name, enforcement}'
    fi
  else
    if [ -n "$existing_id" ]; then
      action="update ruleset $existing_id"
    else
      action="create ruleset"
    fi
    echo "== $OWNER/$repo: would $action =="
    jq '{name, enforcement, required_checks: [.rules[] | select(.type == "required_status_checks") | .parameters.required_status_checks[].context]}' "$body"
  fi
  rm -f "$body"
done
