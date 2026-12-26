#!/bin/bash
# Checks the MCP server of Kirin with the conformance suite of the protocol
# (https://github.com/modelcontextprotocol/conformance), for each revision that
# has requirements. Needs Node and a build of everything_server.exe:
#
#   dune build ./test/mcp_conformance/everything_server.exe
#   test/mcp_conformance/run.sh
#
# What went over the wire is in _build/mcp_conformance.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
server=$root/_build/default/test/mcp_conformance/everything_server.exe
results=$root/_build/mcp_conformance
port=9002

rm -rf "$results"
mkdir -p "$results"
"$server" $port &
trap 'kill $! 2>/dev/null || true' EXIT
for _ in $(seq 50); do
  if (exec 3<> "/dev/tcp/127.0.0.1/$port") 2> /dev/null; then break; fi
  sleep 0.2
done

failed=0
for revision in 2026-07-28 2025-11-25; do
  npx --yes @modelcontextprotocol/conformance@0.2.0 server \
    --url "http://localhost:$port/mcp" \
    --requirements "$revision" \
    --expected-failures "$here/expected-failures.yml" \
    --output-dir "$results/$revision" || failed=1
done
exit $failed
