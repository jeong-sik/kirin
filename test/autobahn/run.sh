#!/bin/bash
# Checks the WebSocket connections of Kirin with the Autobahn test suite
# (https://github.com/crossbario/autobahn-testsuite), about 300 cases. Needs
# Docker, jq and a build of echo_server.exe:
#
#   dune build ./test/autobahn/echo_server.exe
#   test/autobahn/run.sh          # all cases
#   test/autobahn/run.sh '7.*'    # some of them
#
# The report is in _build/autobahn/index.html.
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
server=$root/_build/default/test/autobahn/echo_server.exe
reports=$root/_build/autobahn
port=9001
image=crossbario/autobahn-testsuite:25.10.1

# 12 and 13 are about compression, which Kirin does not support.
cases=("$@")
[ ${#cases[@]} -gt 0 ] || cases=('1.*' '2.*' '3.*' '4.*' '5.*' '6.*' '7.*' '9.*' '10.*')

# RFC 6455 allows what Kirin does in these cases, but the suite wants more.
# 2.10 sends ten pings at once and waits for ten answers. Kirin answers the last
# one of those that came while an answer was on its way (section 5.5.3): so there
# is nothing that could pile up for a client that sends pings and never reads.
# 6.4.2 to 6.4.4 want the end after the first wrong byte of a text. Kirin looks at
# the text when the message is complete.
known='{
  "2.10": "FAILED",
  "6.4.2": "NON-STRICT", "6.4.3": "NON-STRICT", "6.4.4": "NON-STRICT"
}'

# On Linux the container shares the network of the host. Elsewhere Docker runs
# in a virtual machine.
if [ "$(uname)" = Linux ]; then
  host=127.0.0.1
  network=(--network host)
else
  host=host.docker.internal
  network=()
fi

rm -rf "$reports"
mkdir -p "$reports"
printf '%s\n' "${cases[@]}" | jq -R . | jq -s --arg url "ws://$host:$port" '{
  outdir: "/reports",
  servers: [{ agent: "kirin", url: $url }],
  cases: .,
  "exclude-cases": [],
  "exclude-agent-cases": {}
}' > "$reports/fuzzingclient.json"

"$server" $port &
trap 'kill $! 2>/dev/null || true' EXIT
for _ in $(seq 50); do
  if (exec 3<> "/dev/tcp/127.0.0.1/$port") 2> /dev/null; then break; fi
  sleep 0.2
done

docker run --rm ${network[@]+"${network[@]}"} -v "$reports:/reports" \
  "$image" \
  wstest -m fuzzingclient -s /reports/fuzzingclient.json > "$reports/log.txt" 2>&1 ||
  { tail -20 "$reports/log.txt"; exit 1; }

jq -r '[.kirin[].behavior] | group_by(.) | map("\(length) \(.[0])") | join(", ")' \
  "$reports/index.json"
failures=$(jq -r --argjson known "$known" '
  .kirin | to_entries[]
  | select((.value.behavior | IN("OK", "INFORMATIONAL") | not)
           or (.value.behaviorClose | IN("OK", "INFORMATIONAL") | not))
  | select((.value.behavior == $known[.key] and .value.behaviorClose == "OK") | not)
  | "\(.key): \(.value.behavior), close: \(.value.behaviorClose)"' "$reports/index.json")
if [ -n "$failures" ]; then
  echo "$failures"
  exit 1
fi
