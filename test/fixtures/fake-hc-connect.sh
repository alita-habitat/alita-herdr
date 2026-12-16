#!/bin/sh
set -eu

if [ "${1:-}" != "connect" ]; then
  exit 64
fi

IFS= read -r hello || exit 65
case "$hello" in
  *'"method":"hello"'*'"framed":true'*) ;;
  *) exit 66 ;;
esac

cat <<'JSON'
{"jsonrpc":"2.0","id":0,"result":{"framed":true,"generation":1,"version":"0.1.23","methods":["terminal.run","terminal.list","terminal.kill","terminal.label","terminal.attach","terminal.keep","doc.get","doc.set","events.subscribe","machine.list"]}}
JSON

# Wait until the frontend sends the first framed header, then leave the
# process.  The pending request must observe reader EOF immediately.
dd bs=1 count=9 2>/dev/null >/dev/null || exit 0
exit 0
