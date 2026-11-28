#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
SRC_SKILL="$REPO_ROOT/skills/gremlin/SKILL.md"
SRC_OPENAI="$REPO_ROOT/skills/gremlin/agents/openai.yaml"

usage() {
  cat <<'EOF'
Install the Gremlin agent skill for Codex, Claude Code, and Antigravity.

Usage:
  scripts/install-skills.sh [TARGETS...] [--dry-run] [--check]

Targets (defaults to --all when none are given):
  --all          Install for Codex, Claude Code, and Antigravity
  --codex        Install to ~/.codex/skills/gremlin/
  --claude       Install to ~/.claude/skills/gremlin/
  --antigravity  Install to ~/.gemini/config/skills/gremlin/ (alias: --gemini)

Options:
  --dry-run      Print target paths and unified diffs without writing files
  --check        Exit non-zero if any selected target differs from canonical source
  -h, --help     Show this help
EOF
}

WANT_CODEX=0
WANT_CLAUDE=0
WANT_AGY=0
DRY_RUN=0
CHECK_ONLY=0

while (($# > 0)); do
  case "$1" in
    --all)
      WANT_CODEX=1
      WANT_CLAUDE=1
      WANT_AGY=1
      ;;
    --codex)
      WANT_CODEX=1
      ;;
    --claude)
      WANT_CLAUDE=1
      ;;
    --antigravity|--gemini)
      WANT_AGY=1
      ;;
    --dry-run)
      DRY_RUN=1
      ;;
    --check)
      CHECK_ONLY=1
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Unknown option: $1" >&2
      usage >&2
      exit 2
      ;;
  esac
  shift
done

if ((WANT_CODEX == 0 && WANT_CLAUDE == 0 && WANT_AGY == 0)); then
  WANT_CODEX=1
  WANT_CLAUDE=1
  WANT_AGY=1
fi

if [[ ! -f "$SRC_SKILL" ]]; then
  echo "Canonical skill not found: $SRC_SKILL" >&2
  exit 1
fi

TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

render_skill() {
  local target="$1"
  local out="$2"
  case "$target" in
    codex)
      cp "$SRC_SKILL" "$out"
      ;;
    claude)
      sed \
        -e 's/`codex-ch02-review`/`claude-ch02-review`/g' \
        -e 's/`codex-ch02-review-parser`/`claude-ch02-review-parser`/g' \
        "$SRC_SKILL" > "$out"
      ;;
    antigravity)
      sed \
        -e 's/`codex-ch02-review`/`agy-ch02-review` (Antigravity sessions use the `agy-` prefix)/g' \
        -e 's/`codex-ch02-review-parser`/`agy-ch02-review-parser`/g' \
        "$SRC_SKILL" > "$out"
      ;;
    *)
      echo "Internal error: unknown target $target" >&2
      exit 1
      ;;
  esac
}

DRIFT=0

sync_file() {
  local label="$1"
  local src="$2"
  local dst="$3"
  if [[ -f "$dst" ]] && cmp -s "$src" "$dst"; then
    echo "up-to-date: $label ($dst)"
    return 0
  fi
  if ((CHECK_ONLY)); then
    echo "drift: $label ($dst)" >&2
    DRIFT=1
    return 0
  fi
  if ((DRY_RUN)); then
    echo "would install: $label -> $dst"
    if [[ -f "$dst" ]]; then
      diff -u "$dst" "$src" || true
    else
      echo "  (new file)"
    fi
    return 0
  fi
  mkdir -p "$(dirname "$dst")"
  local tmp_dst
  tmp_dst="$(mktemp "$(dirname "$dst")/.gremlin-skill.XXXXXX")"
  cp "$src" "$tmp_dst"
  mv -f "$tmp_dst" "$dst"
  echo "installed: $label -> $dst"
}

if ((WANT_CODEX)); then
  render_skill codex "$TMP_DIR/codex-SKILL.md"
  sync_file "codex SKILL.md" "$TMP_DIR/codex-SKILL.md" "$HOME/.codex/skills/gremlin/SKILL.md"
  if [[ -f "$SRC_OPENAI" ]]; then
    sync_file "codex openai.yaml" "$SRC_OPENAI" "$HOME/.codex/skills/gremlin/agents/openai.yaml"
  fi
fi

if ((WANT_CLAUDE)); then
  render_skill claude "$TMP_DIR/claude-SKILL.md"
  sync_file "claude SKILL.md" "$TMP_DIR/claude-SKILL.md" "$HOME/.claude/skills/gremlin/SKILL.md"
fi

if ((WANT_AGY)); then
  render_skill antigravity "$TMP_DIR/agy-SKILL.md"
  sync_file "antigravity SKILL.md" "$TMP_DIR/agy-SKILL.md" "$HOME/.gemini/config/skills/gremlin/SKILL.md"
fi

if ((CHECK_ONLY && DRIFT)); then
  exit 1
fi
