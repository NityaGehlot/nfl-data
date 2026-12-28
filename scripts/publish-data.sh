#!/usr/bin/env bash
# Commit this job's generated data and push it to main, even when another data job pushed
# while this one was running (the news job takes ~45 min; injuries/projections push meanwhile).
#
# Usage: scripts/publish-data.sh "<commit message>" <path> [<path> ...]
#
# Each job owns its own paths, so instead of rebasing (which conflicts on generated JSON such
# as data/news/link_cache.json) it saves its output, starts from the latest main, puts the
# output back and commits. Retries a few times if main moves again before the push.
set -euo pipefail

msg="$1"; shift
[ "$#" -gt 0 ] || { echo "publish-data: no paths given" >&2; exit 2; }

git config --local user.email "github-actions@github.com"
git config --local user.name "github-actions"

save="$(mktemp -d)"
for p in "$@"; do
  if [ -e "$p" ]; then
    mkdir -p "$save/$(dirname "$p")"
    cp -a "$p" "$save/$p"
  fi
done

for attempt in 1 2 3 4 5; do
  git fetch --quiet origin main
  git reset --quiet --hard origin/main
  for p in "$@"; do
    if [ -e "$save/$p" ]; then
      rm -rf "$p"
      mkdir -p "$(dirname "$p")"
      cp -a "$save/$p" "$p"
    fi
  done
  git add -- "$@"
  if git diff --cached --quiet; then
    echo "publish-data: no changes"
    exit 0
  fi
  git commit --quiet -m "$msg"
  if git push --quiet origin HEAD:main; then
    echo "publish-data: pushed on attempt $attempt"
    exit 0
  fi
  echo "publish-data: main moved, retrying ($attempt)"
  sleep $((attempt * 5))
done
echo "publish-data: could not push after 5 attempts" >&2
exit 1
