#!/bin/sh
# Writes this job's short-lived GitHub identity to $ANTHROPIC_IDENTITY_TOKEN_FILE and
# renews it every four minutes (it expires after about five). The Anthropic SDK
# exchanges it for an access token by itself. No API key is stored anywhere.
set -eu
umask 077
fetch() {
  curl -sSf -H "Authorization: Bearer $ACTIONS_ID_TOKEN_REQUEST_TOKEN" \
    "$ACTIONS_ID_TOKEN_REQUEST_URL&audience=https://api.anthropic.com" |
    jq -er .value > "$ANTHROPIC_IDENTITY_TOKEN_FILE.new" &&
  # Only a complete identity replaces the one in use.
  mv "$ANTHROPIC_IDENTITY_TOKEN_FILE.new" "$ANTHROPIC_IDENTITY_TOKEN_FILE"
}
fetch
(while sleep 240; do fetch || true; done) > /dev/null 2>&1 &
