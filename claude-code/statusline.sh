#!/bin/bash
# Wrapper to invoke TypeScript statusline script only for OpenRouter

# Only run for OpenRouter
if [[ "${ANTHROPIC_BASE_URL:-}" != *openrouter* ]]; then
    # Exit silently to let Claude Code fall back to default status line
    exit 0
fi

# Ensure npx exists
if ! command -v npx >/dev/null 2>&1; then
    # Exit silently to fall back to default
    exit 0
fi

# Ensure tsx is available through npx
if ! npx --yes tsx --version >/dev/null 2>&1; then
    # Exit silently to fall back to default
    exit 0
fi

exec npx tsx "$(dirname "$0")/statusline.ts"

