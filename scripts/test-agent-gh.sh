#!/usr/bin/env sh
# Exercise GitHub token scoping without using real credentials.
# The sh -c snippets intentionally expand variables in the wrapped child.
# shellcheck disable=SC2016
set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
bin="$root/home/files/bin"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT HUP INT TERM

export LOOKUP_LOG="$tmp/lookup.log"
unset AGENT_RUN_GH_TOKEN AGENT_RUN_GH_PASS_ENTRY
export GH_TOKEN=interactive-gh GITHUB_TOKEN=interactive-github
cat >"$tmp/pass" <<'FAKE'
#!/usr/bin/env sh
set -eu
printf '%s\n' "$@" >>"$LOOKUP_LOG"
test "$1" = show
case "$2" in
  pat/github/rgoulter-bot) printf 'synthetic-bot\nmetadata\n' ;;
  custom/entry) printf 'synthetic-custom\n' ;;
  empty) : ;;
  *) exit 1 ;;
esac
FAKE
chmod +x "$tmp/pass"
export PATH="$tmp:$PATH"

# The standalone wrapper overrides personal auth only in its child.
"$bin/agent-run-gh" sh -c 'test "$GH_TOKEN" = synthetic-bot && test "$GITHUB_TOKEN" = synthetic-bot'
printf 'show\npat/github/rgoulter-bot\n' >"$tmp/expected.log"
cmp "$LOOKUP_LOG" "$tmp/expected.log"
test "$GH_TOKEN" = interactive-gh
test "$GITHUB_TOKEN" = interactive-github

# Composition carries both identities, without looking up the token again.
rm "$LOOKUP_LOG"
"$bin/agent-run" "$bin/agent-run-gh" sh -c 'test "$JJ_USER" = rgoulter-bot && test "$GH_TOKEN" = synthetic-bot'
cmp "$LOOKUP_LOG" "$tmp/expected.log"

# A caller can specify another password-store entry or an explicit agent token.
AGENT_RUN_GH_PASS_ENTRY=custom/entry "$bin/agent-run-gh" sh -c 'test "$GH_TOKEN" = synthetic-custom'
AGENT_RUN_GH_TOKEN=synthetic-override "$bin/agent-run-gh" sh -c 'test "$GH_TOKEN" = synthetic-override'

# Missing or empty credentials must fail without running the command.
for entry in missing empty; do
  status=0
  AGENT_RUN_GH_PASS_ENTRY="$entry" "$bin/agent-run-gh" touch "$tmp/ran" 2>"$tmp/error.log" || status=$?
  test "$status" -eq 1
  test ! -e "$tmp/ran"
done

echo "Agent GitHub auth is process-local."
