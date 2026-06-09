#!/bin/bash
# MyMiniPaint launcher — double-click to open the app.
# Starts a local static server in the project directory if one isn't already
# running, then opens the page in your default browser.

set -e

APP_DIR="/Users/giannettig/myminipaint"
PORT=5273
URL="http://localhost:${PORT}/index.html"

if [ ! -f "${APP_DIR}/index.html" ]; then
  echo "❌ MyMiniPaint project not found at ${APP_DIR}"
  echo "   Edit this script and set APP_DIR to the correct path."
  read -n 1 -s -r -p "Press any key to close…"
  exit 1
fi

cd "$APP_DIR"

# Start the static server in the background only if nothing is already
# listening on the port.
if ! lsof -ti tcp:${PORT} >/dev/null 2>&1; then
  echo "Starting MyMiniPaint server on port ${PORT}…"
  nohup /usr/bin/python3 -m http.server ${PORT} >/tmp/myminipaint.log 2>&1 &
  # give it a moment to bind the socket
  for i in 1 2 3 4 5 6 7 8; do
    if lsof -ti tcp:${PORT} >/dev/null 2>&1; then break; fi
    sleep 0.25
  done
fi

# Open in default browser.
open "${URL}"

# Close the launching Terminal window so it doesn't linger.
osascript -e 'tell application "Terminal" to close (every window whose name contains "MyMiniPaint")' >/dev/null 2>&1 &
exit 0
