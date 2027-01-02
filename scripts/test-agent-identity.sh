#!/usr/bin/env sh
# Exercise the composable Jujutsu identity wrappers with a disposable Jujutsu repository.
set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
bin="$root/home/files/bin"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT HUP INT TERM

export JJ_CONFIG="$tmp/jj.toml"
unset JJ_USER JJ_EMAIL
# Avoid reading real credentials when testing the composed launcher.
export AGENT_RUN_GH_TOKEN=synthetic-token
cat >"$JJ_CONFIG" <<'CONFIG'
[user]
name = "Interactive Test"
email = "test@example.invalid"
CONFIG

jj git init --colocate "$tmp/repo"
cd "$tmp/repo"

author() {
  jj log --no-graph -r @ -T 'author.name() ++ " <" ++ author.email() ++ ">"'
}

interactive="Interactive Test <test@example.invalid>"
bot="rgoulter-bot <326525579+rgoulter-bot@users.noreply.github.com>"

jj new --message interactive
test "$(author)" = "$interactive"

"$bin/agent-run-jj" jj new --message agent-run-jj
test "$(author)" = "$bot"

"$bin/agent-run" jj new --message agent-run
test "$(author)" = "$bot"

"$bin/agent-plain" jj new --message agent-plain
test "$(author)" = "$bot"

jj new --message interactive-again
test "$(author)" = "$interactive"

echo "Agent identity is process-local."
