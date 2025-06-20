#!/bin/bash
set -euo pipefail

topic="${1:-}"
content="$(cat)"
url="${ZULIP_WEBHOOK_URL:-}"
key="${ZULIP_API_KEY:-}"

if [ -z "$url" ] || [ -z "$key" ]; then
  missing=""
  [ -n "$url" ] || missing="ZULIP_WEBHOOK_URL"
  [ -n "$key" ] || missing="${missing:+$missing and }ZULIP_API_KEY"
  echo "$missing unset, message not sent:"
  echo "--- ${topic:-(no topic)}"
  echo "$content"
  exit 0
fi

# a Zulip API key is alphanumeric and goes into the query string
# unencoded; refuse anything else
case "$key" in
  *[!A-Za-z0-9]*)
    echo "ZULIP_API_KEY holds characters that are not alphanumeric" >&2
    exit 1 ;;
esac
case "$url" in
  *\?*) url="$url&api_key=$key" ;;
  *)    url="$url?api_key=$key" ;;
esac

sent_topic="(pinned by the URL)"
case "$url" in
  *topic=*) ;;  # the URL decides which thread
  *)
    if [ -n "$topic" ]; then
      # only the space is encoded below; refuse a topic that needs more
      case "$topic" in
        *[!A-Za-z0-9\ ._-]*)
          echo "topic '$topic' holds characters this script does not encode" >&2
          exit 1 ;;
      esac
      case "$url" in
        *\?*) url="$url&topic=${topic// /%20}" ;;
        *)    url="$url?topic=${topic// /%20}" ;;
      esac
      sent_topic="$topic"
    fi ;;
esac

# json.dumps: the content carries newlines and quotes
payload="$(printf '%s' "$content" |
           python3 -c 'import json,sys; print(json.dumps({"text": sys.stdin.read()}))')"

# on failure, print the URL that was tried, with the key removed
echo "$url"
if ! curl -sSf -X POST "$url" \
     -H 'Content-Type: application/json' \
     --data-binary "$payload" -o /dev/null; then
  echo "POST failed against $(printf '%s' "$url" | sed 's/api_key=[^&]*/api_key=REDACTED/')" >&2
  exit 1
fi
echo "posted to $sent_topic"
