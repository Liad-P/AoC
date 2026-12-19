#!/usr/bin/env bash
# Sync AoC2026/ into synthesis-labs/AoC_2026 under liad/, on branch "liad".
#   AoC2026/<path> -> AoC_2026/liad/<path>
# Usage: ./sync.sh [-p|--push] [-n|--dry-run] ["commit message"]   (prompts if no message given)
#   --dry-run shows what would be committed, then undoes it (no commit, no push).
set -euo pipefail

REMOTE="git@github.com:synthesis-labs/AoC_2026.git"
BRANCH="liad"
SRC_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CLONE_DIR="$SRC_DIR/.sync/AoC_2026"
DEST="$CLONE_DIR/liad"
SELF="$(basename "${BASH_SOURCE[0]}")"

PUSH=0
DRY_RUN=0
MSG=""
for arg in "$@"; do
  case "$arg" in
    -p|--push) PUSH=1 ;;
    -n|--dry-run) DRY_RUN=1 ;;
    *) MSG="$arg" ;;
  esac
done

# Clone or fetch the target repo.
if [[ -d "$CLONE_DIR/.git" ]]; then
  git -C "$CLONE_DIR" fetch --prune origin
else
  mkdir -p "$(dirname "$CLONE_DIR")"
  git clone "$REMOTE" "$CLONE_DIR"
fi

cd "$CLONE_DIR"
git reset -q --hard # drop leftovers from an interrupted run (commits are kept)

# Switch to the branch, creating it if needed, and pull the latest.
if git show-ref --verify --quiet "refs/heads/$BRANCH"; then
  git checkout -q "$BRANCH"
  if git show-ref --verify --quiet "refs/remotes/origin/$BRANCH"; then
    git pull --rebase origin "$BRANCH"
  fi
elif git show-ref --verify --quiet "refs/remotes/origin/$BRANCH"; then
  git checkout -q -b "$BRANCH" --track "origin/$BRANCH"
else
  git checkout -q -b "$BRANCH" origin/HEAD
fi

# Replace liad/ with the current contents of AoC2026/ (tracked + untracked, minus gitignored).
rm -rf "$DEST"
mkdir -p "$DEST"
cd "$SRC_DIR"
git ls-files -z --cached --others --exclude-standard . | while IFS= read -r -d '' f; do
  [[ "$f" == "$SELF" ]] && continue
  [[ -e "$f" ]] || continue # deleted locally but not yet committed
  mkdir -p "$DEST/$(dirname "$f")"
  cp -p "$f" "$DEST/$f"
done

cd "$CLONE_DIR"
git add -A liad
if (( DRY_RUN )); then
  if git diff --cached --quiet; then
    echo "Dry run: nothing new to commit."
  else
    git status --short
    git diff --cached --stat | tail -1
    echo "Dry run: the changes above would be committed to $BRANCH."
  fi
  git reset -q --hard
  exit 0
fi
if git diff --cached --quiet; then
  echo "Nothing new to commit."
else
  git status --short
  if [[ -z "$MSG" ]]; then
    read -r -p "Commit message: " MSG
  fi
  [[ -n "$MSG" ]] || { echo "Empty commit message, aborting." >&2; exit 1; }
  git commit -m "$MSG"
fi

if (( PUSH )); then
  git push -u origin "$BRANCH"
else
  echo "Not pushed. Rerun with --push to push $BRANCH."
fi
