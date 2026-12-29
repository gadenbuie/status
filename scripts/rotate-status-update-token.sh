#!/usr/bin/env bash
# Rotate the status-update token in every repo that dispatches a status-update
# event to gadenbuie/status.
#
# The repo list is discovered on each run with GitHub code search, so you can
# point it at your user account or an org:
#
#   ./scripts/rotate-status-update-token.sh --owner gadenbuie
#   ./scripts/rotate-status-update-token.sh --dry-run --owner gadenbuie my-org
#
# For each repo, the secret name is read from the workflow's
# `github-token-repo-scope: ${{ secrets.NAME }}` input, because the name differs
# between repos (GADENBUIE_STATUS vs GADENBUIE_STATUS_TOKEN). Use
# `--secret-name NAME` to force one name everywhere instead.
#
# The new token value is read from the GITHUB_STATUS_UPDATE_TOKEN environment
# variable if set, otherwise it is prompted for with hidden input. It is never
# passed on the command line or exported to child processes (only piped to
# `gh secret set` over stdin) and is cleared when the script exits. The token
# is not needed for --dry-run.
#
# To keep the token out of your shell and model context, inject it for this one
# run: npx nopeek run .env --only GITHUB_STATUS_UPDATE_TOKEN -- \
#   ./scripts/rotate-status-update-token.sh --owner gadenbuie
#
# Requires: gh (authenticated with code-search access and admin rights to
# write repo secrets).

set -euo pipefail

SECRET_NAME=""
ACTION_REF="${STATUS_ACTION_REF:-gadenbuie/status/actions/status-update-rcmdcheck}"
DRY_RUN=false
OWNERS=()
TOKEN_VALUE=""

cleanup() {
  TOKEN_VALUE=""
  unset TOKEN_VALUE
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
trap 'exit 129' HUP

usage() {
  awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); print; next } NR > 1 { exit }' "$0"
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --dry-run) DRY_RUN=true; shift ;;
    --secret-name) SECRET_NAME="$2"; shift 2 ;;
    --owner) OWNERS+=("$2"); shift 2 ;;
    -h|--help) usage; exit 0 ;;
    -*) echo "Unknown option: $1" >&2; exit 2 ;;
    *) OWNERS+=("$1"); shift ;;
  esac
done

if [[ ${#OWNERS[@]} -eq 0 ]]; then
  OWNERS=("${OWNER:-gadenbuie}")
fi

if ! command -v gh >/dev/null 2>&1; then
  echo "gh CLI not found on PATH" >&2
  exit 1
fi

# Pull the secret name out of the workflow block that uses the action.
parse_secret_name() {
  local block="$1" name
  name=$(grep -E 'github-token-repo-scope:' <<<"$block" |
    grep -oE 'secrets\.[A-Za-z0-9_]+' | head -1 | cut -d. -f2) || true
  if [[ -z "$name" ]]; then
    name=$(grep -oE 'secrets\.[A-Za-z0-9_]+' <<<"$block" |
      head -1 | cut -d. -f2) || true
  fi
  printf '%s' "$name"
}

# Find every repo under an owner whose workflow files reference the action, and
# report the secret name that workflow passes to it. Code search locates
# candidates; the actual file is then checked for a `uses:` line so stale
# comments or docs don't end up in the list.
discover_repos() {
  local owner="$1" repo path candidates file block secret
  if ! candidates=$(gh search code "$ACTION_REF" --owner "$owner" --limit 1000 \
    --json repository,path --jq '.[] | "\(.repository.nameWithOwner)\t\(.path)"'); then
    echo "Code search failed for owner $owner." >&2
    return 1
  fi
  while IFS=$'\t' read -r repo path; do
    [[ -n "$repo" && -n "$path" ]] || continue
    case "$path" in
      .github/workflows/*.yml|.github/workflows/*.yaml) ;;
      *) continue ;;
    esac
    file=$(gh api "repos/$repo/contents/$path" -H "Accept: application/vnd.github.raw" 2>/dev/null) || continue
    block=$(grep -A6 -E "uses:[[:space:]]*${ACTION_REF}@" <<<"$file") || continue
    secret="$SECRET_NAME"
    if [[ -z "$secret" ]]; then
      secret=$(parse_secret_name "$block")
    fi
    printf '%s\t%s\t%s\n' "$repo" "$path" "$secret"
  done <<< "$candidates" | sort -u
}

ENTRIES=()
search_failed=()
for owner in "${OWNERS[@]}"; do
  echo "Searching repos in $owner for $ACTION_REF..." >&2
  if ! found=$(discover_repos "$owner"); then
    search_failed+=("$owner")
    continue
  fi
  while IFS= read -r entry; do
    [[ -n "$entry" ]] && ENTRIES+=("$entry")
  done <<< "$found"
done

if [[ ${#search_failed[@]} -gt 0 ]]; then
  echo "Could not search: ${search_failed[*]}" >&2
  if [[ ${#ENTRIES[@]} -eq 0 ]]; then
    exit 1
  fi
fi

if [[ ${#ENTRIES[@]} -eq 0 ]]; then
  echo "No repos found using $ACTION_REF." >&2
  exit 1
fi

# Collapse to unique repo/secret pairs.
declare -a WORK=()
seen_keys=" "
while IFS=$'\t' read -r repo path secret; do
  [[ -n "$repo" ]] || continue
  key="$repo|$secret"
  case "$seen_keys" in
    *" $key "*) continue ;;
  esac
  seen_keys="$seen_keys$key "
  WORK+=("$key")
done < <(printf '%s\n' "${ENTRIES[@]}" | sort -u)

echo "Found ${#WORK[@]} repo/secret pair(s) using $ACTION_REF:" >&2
problems=0
for item in "${WORK[@]}"; do
  repo="${item%%|*}"
  secret="${item#*|}"
  if [[ -z "$secret" ]]; then
    echo "  ! $repo: no \`github-token-repo-scope\` secret found in workflow" >&2
    problems=$((problems + 1))
  elif [[ "$secret" == GITHUB_* ]]; then
    echo "  ! $repo: secret name $secret starts with GITHUB_, which GitHub forbids; rename it in the workflow" >&2
    problems=$((problems + 1))
  else
    echo "  - $repo: $secret" >&2
  fi
done

if [[ "$DRY_RUN" == true ]]; then
  echo >&2
  for item in "${WORK[@]}"; do
    repo="${item%%|*}"
    secret="${item#*|}"
    if [[ -z "$secret" || "$secret" == GITHUB_* ]]; then
      echo "[dry-run] would SKIP $repo (no valid secret name)"
    else
      echo "[dry-run] would set $secret on $repo"
    fi
  done
  exit 0
fi

if [[ $problems -gt 0 ]]; then
  echo >&2
  echo "Fix the problems above (or pass --secret-name) before rotating." >&2
  exit 1
fi

# Acquire the token only after discovery, so --dry-run never needs it.
if [[ -n "${GITHUB_STATUS_UPDATE_TOKEN:-}" ]]; then
  TOKEN_VALUE="$GITHUB_STATUS_UPDATE_TOKEN"
elif [[ -t 0 ]]; then
  printf 'New token value (input hidden): ' >&2
  IFS= read -rs TOKEN_VALUE
  printf '\n' >&2
else
  echo "No token given: set GITHUB_STATUS_UPDATE_TOKEN or run interactively." >&2
  exit 2
fi

# Strip a trailing newline if the token came from a file or heredoc.
TOKEN_VALUE="${TOKEN_VALUE%$'\n'}"

if [[ -z "$TOKEN_VALUE" ]]; then
  echo "Refusing to set an empty token." >&2
  exit 2
fi

failures=()
for item in "${WORK[@]}"; do
  repo="${item%%|*}"
  secret="${item#*|}"
  printf 'Setting %s on %s... ' "$secret" "$repo"
  if printf '%s' "$TOKEN_VALUE" | gh secret set "$secret" --repo "$repo" >/dev/null; then
    echo "ok"
  else
    echo "FAILED"
    failures+=("$repo ($secret)")
  fi
done

cleanup

if [[ ${#failures[@]} -gt 0 ]]; then
  echo >&2
  echo "Failed to set:" >&2
  printf '  - %s\n' "${failures[@]}" >&2
  exit 1
fi

echo
echo "Done. Confirm with:"
for item in "${WORK[@]}"; do
  repo="${item%%|*}"
  secret="${item#*|}"
  echo "  gh secret list --repo $repo | grep $secret"
done
