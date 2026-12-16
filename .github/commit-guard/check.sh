#!/bin/sh
# commit-guard CI check (MAN-242). Fails if any commit in the range has:
#   - an author or committer name not in allowed-names, or
#   - a Co-authored-by / Coauthored-by / Co-author line, or a Claude attribution line
#     (Generated with Claude Code footer, *-by: Claude trailer, claude.ai/code link), in its message.
# Usage: check.sh [RANGE...]   (git rev-list args; default: derived from GitHub event env)
# Env (set by the workflow): EVENT, BASE_SHA, HEAD_SHA, BEFORE, AFTER, DEFAULT_BRANCH
#   ALLOW_WEB_FLOW=1 (default) accepts committer "GitHub <noreply@github.com>", which
#   GitHub uses for merges and edits made in the web UI. The author is still checked.
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
ALLOWED="${ALLOWED_NAMES_FILE:-$HERE/allowed-names}"
[ -f "$ALLOWED" ] || { echo "commit-guard: missing $ALLOWED" >&2; exit 2; }
ALLOW_WEB_FLOW="${ALLOW_WEB_FLOW:-1}"
ZERO=0000000000000000000000000000000000000000

norm() { printf '%s' "$1" | tr '[:upper:]' '[:lower:]' | tr -cd '[:alnum:]'; }
ALLOWED_NORM=$(grep -v '^[[:space:]]*#' "$ALLOWED" | while IFS= read -r a; do norm "$a"; echo; done | grep -v '^$' || true)
name_ok() { n=$(norm "$1"); [ -n "$n" ] && printf '%s\n' "$ALLOWED_NORM" | grep -qx "$n"; }
# Same pattern as GUARD_ATTRIB_RE in ~/.git-hooks/hooks/_guard.sh (MAN-301): co-author
# trailers plus Claude attribution lines. Keep the two in sync.
COAUTHOR_RE='^[[:space:]]*co[-_ ]?authored[-_ ]?by[[:space:]]*:|^[[:space:]]*co[-_ ]?author[[:space:]]*:|^[[:space:]]*[a-z][a-z_-]*[-_ ]by[[:space:]]*:.*(claude|anthropic)|(generated|created|written|made|built|authored)[[:space:]]+(with|by|using|via)[^a-z0-9]*(anthropic[^a-z0-9]*s?[^a-z0-9]+)?claude|^[^a-z0-9]*(authored|written|created|co-written)[[:space:]]+by[[:space:]]+claude|claude[.]com/claude-code|claude[.]ai/code|noreply@anthropic[.]com'

if [ $# -gt 0 ]; then
  set -- "$@"
else
  case "${EVENT:-}" in
    pull_request|pull_request_target|merge_group)
      set -- "${BASE_SHA:?}..${HEAD_SHA:?}" ;;
    push)
      if [ "${BEFORE:-$ZERO}" != "$ZERO" ] && git cat-file -e "${BEFORE}^{commit}" 2>/dev/null; then
        set -- "${BEFORE}..${AFTER:?}"
      elif git rev-parse -q --verify "refs/remotes/origin/${DEFAULT_BRANCH:-main}" >/dev/null \
           && [ "$(git rev-parse "origin/${DEFAULT_BRANCH:-main}")" != "$(git rev-parse "${AFTER:?}")" ]; then
        set -- "${AFTER}" --not "origin/${DEFAULT_BRANCH:-main}"   # new branch / force push
      else
        set -- "${AFTER:?}"                                        # first push: whole history
      fi ;;
    *) set -- HEAD ;;
  esac
fi

echo "commit-guard: checking git rev-list $*"
fail=0; count=0
for c in $(git rev-list "$@"); do
  count=$((count+1))
  an=$(git log -1 --format=%an "$c"); cn=$(git log -1 --format=%cn "$c"); ce=$(git log -1 --format=%ce "$c")
  short=$(git log -1 --format='%h %s' "$c")
  if ! name_ok "$an"; then echo "::error::$short: author '$an' is not authorized"; fail=1; fi
  if ! name_ok "$cn"; then
    if [ "$ALLOW_WEB_FLOW" = 1 ] && [ "$cn" = GitHub ] && [ "$ce" = noreply@github.com ]; then :; else
      echo "::error::$short: committer '$cn' is not authorized"; fail=1; fi
  fi
  if git log -1 --format=%B "$c" | awk -v re="$COAUTHOR_RE" 'tolower($0) ~ re {f=1} END {exit !f}'; then
    echo "::error::$short: message contains a co-author or Claude attribution line"; fail=1
  fi
done
echo "commit-guard: $count commit(s) checked"
if [ "$fail" = 1 ]; then
  echo "commit-guard: allowed names: $(printf '%s' "$ALLOWED_NORM" | tr '\n' ' ')"
  echo "commit-guard: fix locally (git rebase -i / git commit --amend --reset-author, remove trailers) and force-push the branch."
  exit 1
fi
