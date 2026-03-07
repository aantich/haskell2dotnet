#!/bin/bash
# Serve the output directory over HTTP for browser testing
# ES modules require HTTP(S) — they won't work via file:// due to CORS

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
RTS_DIR="$SCRIPT_DIR/../rts-js"

# Copy RTS files alongside generated code
cp "$RTS_DIR"/stg.mjs "$SCRIPT_DIR/"
cp "$RTS_DIR"/primops.mjs "$SCRIPT_DIR/"
cp "$RTS_DIR"/jsops.mjs "$SCRIPT_DIR/" 2>/dev/null
cp "$RTS_DIR"/marshal.mjs "$SCRIPT_DIR/" 2>/dev/null

echo "Serving at http://localhost:8000"
echo "Open http://localhost:8000/index.html in your browser"
echo "Press Ctrl+C to stop"
cd "$SCRIPT_DIR" && python3 -m http.server 8000
