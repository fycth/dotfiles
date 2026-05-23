#!/bin/bash

# Read the full JSON payload from Claude Code stdin
INPUT_DATA=$(cat)

# Extract core Anthropic variables
MODEL=$(echo "$INPUT_DATA" | jq -r '.model.display_name // "Claude"')
DIR=$(echo "$INPUT_DATA" | jq -r '.workspace.current_dir // "."')
PCT=$(echo "$INPUT_DATA" | jq -r '.context_window.used_percentage // 0' | cut -d. -f1)
DURATION_MS=$(echo "$INPUT_DATA" | jq -r '.cost.total_duration_ms // 0')

# Extract fields needed for OpenRouter fallback tracking
SESSION_ID=$(echo "$INPUT_DATA" | jq -r '.session_id // empty')
TRANSCRIPT_PATH=$(echo "$INPUT_DATA" | jq -r '.transcript_path // empty')

# Default colors
CYAN='\033[36m'; GREEN='\033[32m'; YELLOW='\033[33m'; RED='\033[31m'; RESET='\033[0m'

# Build the context window progress bar
if [ "$PCT" -ge 90 ]; then BAR_COLOR="$RED"
elif [ "$PCT" -ge 70 ]; then BAR_COLOR="$YELLOW"
else BAR_COLOR="$GREEN"; fi

FILLED=$((PCT / 10)); EMPTY=$((10 - FILLED))
printf -v FILL "%${FILLED}s"; printf -v PAD "%${EMPTY}s"
BAR="${FILL// /█}${PAD// /░}"

MINS=$((DURATION_MS / 60000)); SECS=$(((DURATION_MS % 60000) / 1000))

# Grab current Git branch if inside a repo
BRANCH=""
git rev-parse --git-dir > /dev/null 2>&1 && BRANCH=" | 🌿 $(git branch --show-current 2>/dev/null)"

# --- Cost Resolution (Native vs OpenRouter) ---
# Check if ANTHROPIC_BASE_URL contains "openrouter"
if [[ -n "$ANTHROPIC_BASE_URL" && "$ANTHROPIC_BASE_URL" == *"openrouter"* ]]; then
    API_KEY="${ANTHROPIC_AUTH_TOKEN:-$ANTHROPIC_API_KEY}"
    STATE_FILE="/tmp/claude-openrouter-cost-${SESSION_ID:-default}.json"
    
    # Initialize state file if it doesn't exist or is empty
    if [ ! -s "$STATE_FILE" ]; then
        echo '{"seen_ids":[],"total_cost":0,"total_discount":0,"provider":""}' > "$STATE_FILE"
    fi

    # Read current state values safely
    TOTAL_COST=$(jq -r '.total_cost // 0' "$STATE_FILE")
    TOTAL_DISCOUNT=$(jq -r '.total_discount // 0' "$STATE_FILE")
    PROVIDER=$(jq -r '.provider // ""' "$STATE_FILE")

    # If transcript file exists, look for new OpenRouter generation IDs
    if [[ -n "$TRANSCRIPT_PATH" && -f "$TRANSCRIPT_PATH" ]]; then
        # Extract unique generation IDs matching "gen-*" from the transcript
        ALL_IDS=$(grep -o '"id":"gen-[^"]*"' "$TRANSCRIPT_PATH" | cut -d'"' -f4 | sort -u)
        
        for GEN_ID in $ALL_IDS; do
            # Check if we have already tracked this specific generation ID
            ALREADY_SEEN=$(jq --arg id "$GEN_ID" '.seen_ids | contains([$id])' "$STATE_FILE")
            
            if [ "$ALREADY_SEEN" = "false" ]; then
                # Fetch details from OpenRouter API
                RESPONSE=$(curl -s -H "Authorization: Bearer $API_KEY" "https://openrouter.ai/api/v1/generation?id=$GEN_ID")
                
                if echo "$RESPONSE" | jq -e '.data' >/dev/null 2>&1; then
                    GEN_COST=$(echo "$RESPONSE" | jq -r '.data.total_cost // 0')
                    GEN_DISCOUNT=$(echo "$RESPONSE" | jq -r '.data.cache_discount // 0')
                    GEN_PROVIDER=$(echo "$RESPONSE" | jq -r '.data.provider_name // empty')

                    # Accumulate calculations
                    TOTAL_COST=$(echo "$TOTAL_COST + $GEN_COST" | bc -l 2>/dev/null || echo "$TOTAL_COST")
                    TOTAL_DISCOUNT=$(echo "$TOTAL_DISCOUNT + $GEN_DISCOUNT" | bc -l 2>/dev/null || echo "$TOTAL_DISCOUNT")
                    [ -n "$GEN_PROVIDER" ] && PROVIDER="$GEN_PROVIDER"

                    # Update local state file
                    jq --arg id "$GEN_ID" \
                       --arg cost "$TOTAL_COST" \
                       --arg disc "$TOTAL_DISCOUNT" \
                       --arg prov "$PROVIDER" \
                       '.seen_ids += [$id] | .total_cost = ($cost|tonumber) | .total_discount = ($disc|tonumber) | .provider = $prov' \
                       "$STATE_FILE" > "${STATE_FILE}.tmp" && mv "${STATE_FILE}.tmp" "$STATE_FILE"
                fi
            fi
        done
    fi

    # Format final outputs for OpenRouter string
    [ -n "$PROVIDER" ] && MODEL="$PROVIDER: $MODEL"
    COST_FMT=$(printf '$%.4f' "$TOTAL_COST")
    DISCOUNT_FMT=$(printf ' (saved $%.2f via cache)' "$TOTAL_DISCOUNT")
else
    # Fallback to standard native Anthropic cost formatting
    NATIVE_COST=$(echo "$INPUT_DATA" | jq -r '.cost.total_cost_usd // 0')
    COST_FMT=$(printf '$%.2f' "$NATIVE_COST")
    DISCOUNT_FMT=""
fi

# --- Print Statusline Output ---
echo -e "${CYAN}[$MODEL]${RESET} 📁 ${DIR##*/}$BRANCH"
echo -e "${BAR_COLOR}${BAR}${RESET} ${PCT}% | ${YELLOW}${COST_FMT}${RESET}${DISCOUNT_FMT} | ⏱️ ${MINS}m ${SECS}s"

