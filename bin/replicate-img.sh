#!/usr/bin/env bash

# Generate an image with black-forest-labs/flux-schnell via the Replicate
# API and save it locally.

set -u

MODEL="black-forest-labs/flux-schnell"
API_BASE="https://api.replicate.com/v1"

usage() {
    cat <<'EOF'
Usage:
  replicate-img [options] <output-file>

Generate an image with black-forest-labs/flux-schnell on Replicate
and save it to <output-file>.

Options (all required):
  --prompt <text>           What the image should show
  --aspect-ratio <w:h>      Aspect ratio, e.g. 16:9, 1:1, 4:3
  --megapixels <n>          Output size, e.g. 1
  --output-format <fmt>     jpg, png or webp
  --output-quality <1-100>  JPEG/WebP quality (ignored for png)
  --dry-run                 Print the API payload and exit without calling
                            the API
  -h, --help                Show this help

Requires the REPLICATE_API_TOKEN environment variable.

Example:
  replicate-img \
    --prompt "Make an illustration for a news article with the following summary: ..." \
    --aspect-ratio 16:9 \
    --megapixels 1 \
    --output-format jpg \
    --output-quality 95 \
    banner.jpg

EOF
}

# ─────────────────────────────────────────────
# Arguments
# ─────────────────────────────────────────────

while [[ $# -gt 0 ]]; do
    opt="$1"
    case "$opt" in
        -h|--help)
            usage
            exit 0
            ;;
        --prompt|--aspect-ratio|--megapixels|--output-format|--output-quality)
            [[ $# -ge 2 ]] || { echo "Error: $opt requires a value." >&2; exit 2; }
            case "$opt" in
                --prompt)         PROMPT="$2" ;;
                --aspect-ratio)   ASPECT_RATIO="$2" ;;
                --megapixels)     MEGAPIXELS="$2" ;;
                --output-format)  OUTPUT_FORMAT="$2" ;;
                --output-quality) OUTPUT_QUALITY="$2" ;;
            esac
            shift 2
            ;;
        --dry-run)
            DRY_RUN=1
            shift
            ;;
        --*)
            echo "Error: unknown option: $opt" >&2
            usage >&2
            exit 2
            ;;
        *)
            [[ -z "${OUTPUT_FILE:-}" ]] || { echo "Error: unexpected extra argument: $opt" >&2; exit 2; }
            OUTPUT_FILE="$opt"
            shift
            ;;
    esac
done

missing=()
[[ -n "${PROMPT:-}" ]]         || missing+=(--prompt)
[[ -n "${ASPECT_RATIO:-}" ]]   || missing+=(--aspect-ratio)
[[ -n "${MEGAPIXELS:-}" ]]     || missing+=(--megapixels)
[[ -n "${OUTPUT_FORMAT:-}" ]]  || missing+=(--output-format)
[[ -n "${OUTPUT_QUALITY:-}" ]] || missing+=(--output-quality)
[[ -n "${OUTPUT_FILE:-}" ]]    || missing+=("<output-file>")

if (( ${#missing[@]} )); then
    echo "Error: missing required argument(s): ${missing[*]}" >&2
    usage >&2
    exit 2
fi

# ─────────────────────────────────────────────
# Validate arguments
# ─────────────────────────────────────────────

if ! [[ "$ASPECT_RATIO" =~ ^[0-9]+:[0-9]+$ ]]; then
    echo "Error: invalid aspect ratio: $ASPECT_RATIO (expected e.g. 16:9)" >&2
    exit 2
fi

if ! [[ "$MEGAPIXELS" =~ ^[0-9]+(\.[0-9]+)?$ ]]; then
    echo "Error: invalid megapixels: $MEGAPIXELS (expected a number, e.g. 1)" >&2
    exit 2
fi

case "$OUTPUT_FORMAT" in
    jpg|png|webp) ;;
    *)
        echo "Error: invalid output format: $OUTPUT_FORMAT (expected jpg, png or webp)" >&2
        exit 2
        ;;
esac

if ! [[ "$OUTPUT_QUALITY" =~ ^[0-9]+$ ]] || (( OUTPUT_QUALITY < 1 || OUTPUT_QUALITY > 100 )); then
    echo "Error: invalid output quality: $OUTPUT_QUALITY (expected an integer between 1 and 100)" >&2
    exit 2
fi

case "$OUTPUT_FILE" in
    *.jpg|*.jpeg|*.png|*.webp) ;;
    *)
        echo "Warning: output file has no image extension: $OUTPUT_FILE" >&2
        ;;
esac

# ─────────────────────────────────────────────
# Build the prediction request
# ─────────────────────────────────────────────

payload=$(jq -n \
    --arg prompt "$PROMPT" \
    --arg aspect_ratio "$ASPECT_RATIO" \
    --arg megapixels "$MEGAPIXELS" \
    --arg output_format "$OUTPUT_FORMAT" \
    --argjson output_quality "$OUTPUT_QUALITY" \
    --arg model "$MODEL" \
    '{version: $model,
      input: {
        aspect_ratio: $aspect_ratio,
        go_fast: true,
        megapixels: $megapixels,
        num_outputs: 1,
        output_format: $output_format,
        output_quality: $output_quality,
        prompt: $prompt
      }}') || exit 1

if [[ -n "${DRY_RUN:-}" ]]; then
    echo "Payload (dry run, API not called):"
    echo "$payload" | jq .
    exit 0
fi

# ─────────────────────────────────────────────
# Dependencies and token
# ─────────────────────────────────────────────

if ! command -v curl >/dev/null 2>&1 || ! command -v jq >/dev/null 2>&1; then
    echo "Error: this script requires curl and jq." >&2
    exit 1
fi

if [[ -z "${REPLICATE_API_TOKEN:-}" ]]; then
    echo "Error: REPLICATE_API_TOKEN is not set." >&2
    exit 1
fi

# ─────────────────────────────────────────────
# Create the prediction
# ─────────────────────────────────────────────

echo "Creating prediction with $MODEL ..."

response=$(curl -sS --fail-with-body -X POST \
    -H "Authorization: Bearer $REPLICATE_API_TOKEN" \
    -H 'Content-Type: application/json' \
    -d "$payload" \
    "$API_BASE/predictions") || {
    echo "Error: failed to create prediction:" >&2
    echo "$response" >&2
    exit 1
}

get_url=$(jq -r '.urls.get // empty' <<< "$response")
web_url=$(jq -r '.urls.web // empty' <<< "$response")

if [[ -z "$get_url" ]]; then
    echo "Error: unexpected response from the API:" >&2
    echo "$response" >&2
    exit 1
fi

# ─────────────────────────────────────────────
# Wait for the prediction to finish
# ─────────────────────────────────────────────

echo "Waiting for the prediction to finish ..."

status=""
prev_status=""
for _ in {1..200}; do
    response=$(curl -sS --fail-with-body \
        -H "Authorization: Bearer $REPLICATE_API_TOKEN" \
        "$get_url") || {
        echo "Error: failed to poll the prediction:" >&2
        echo "$response" >&2
        exit 1
    }

    status=$(jq -r '.status // empty' <<< "$response")

    case "$status" in
        succeeded)
            break
            ;;
        failed|canceled)
            echo "Error: prediction $status: $(jq -r '.error // "unknown error"' <<< "$response")" >&2
            exit 1
            ;;
        "")
            echo "Error: unexpected response while polling:" >&2
            echo "$response" >&2
            exit 1
            ;;
    esac

    [[ "$status" == "$prev_status" ]] || { echo "  status: $status"; prev_status="$status"; }
    sleep 1.5
done

if [[ "$status" != "succeeded" ]]; then
    echo "Error: prediction did not finish within 5 minutes. See: $web_url" >&2
    exit 1
fi

# ─────────────────────────────────────────────
# Download the image
# ─────────────────────────────────────────────

output_url=$(jq -r '.output | if type == "array" then .[0] else . end' <<< "$response")

if [[ -z "$output_url" || "$output_url" == "null" || "$output_url" != http* ]]; then
    echo "Error: no image URL in the prediction output:" >&2
    echo "$response" >&2
    exit 1
fi

echo "Downloading image ..."

curl -sS --fail-with-body -o "$OUTPUT_FILE" "$output_url" || {
    rm -f "$OUTPUT_FILE"
    echo "Error: failed to download the image from $output_url" >&2
    exit 1
}

echo
echo "Saved: $OUTPUT_FILE"
