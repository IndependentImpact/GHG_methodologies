#!/usr/bin/env bash
# Sync cdm-concepts.ttl from ~/cdmVocabulary into the cdmSemantic bundle.
# Run this after every change to ~/cdmVocabulary/cdm-concepts.ttl.
# When cdmVocabulary is published at a canonical URL this script can be retired.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
SRC="$HOME/cdmVocabulary/cdm-concepts.ttl"
DST="$REPO_ROOT/CDMSemantic/cdmSemantic/inst/concepts/cdm-concepts.ttl"

if [[ ! -f "$SRC" ]]; then
  echo "ERROR: source not found: $SRC" >&2
  exit 1
fi

SRC_LINES=$(wc -l < "$SRC")
cp "$SRC" "$DST"
echo "Synced $SRC_LINES lines → $DST"

if command -v git &>/dev/null && git -C "$REPO_ROOT" rev-parse --git-dir &>/dev/null; then
  git -C "$REPO_ROOT" diff --stat HEAD -- CDMSemantic/cdmSemantic/inst/concepts/cdm-concepts.ttl
fi
