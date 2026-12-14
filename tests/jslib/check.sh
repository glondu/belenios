#!/usr/bin/env bash

# Check the JavaScript API used by voting booths (see doc/jslib.md): use
# it in Node.js to create ballots, and check them with belenios-tool.

set -eo pipefail

export BELENIOS_USE_URANDOM=1

ROOT="$(realpath "$(dirname "$0")/../..")"
JSLIB="$ROOT/_build/default/src/web/clients/jslib/belenios_jslib.bc.js"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

belenios-tool () {
    "$ROOT/_run/tool-debug/bin/belenios-tool" "$@"
}

cd "$TMP"

echo "Setting up an election with all types of questions..."
uuid="--uuid $(belenios-tool setup generate-token)"
group="--group Ed25519"
(cd "$ROOT/tests/tool/templates" &&
     jq -s '.[0] + {questions: map(.questions) | add}' \
        questions.json questions-mj.json questions-stv.json questions-l.json
) > template.json
echo '[{"login":"voter","address":"voter@example.com"}]' > voters.json
belenios-tool setup generate-credentials $uuid $group --file voters.json > /dev/null
mv *.pubcreds public_creds.json
mv *.privcreds private_creds.json
belenios-tool setup generate-trustee-key $group --name "Trustee" > /dev/null
cat *.pubkey > public_keys.jsons
belenios-tool setup make-trustees
belenios-tool setup make-election $uuid $group --template template.json
belenios-tool archive init > /dev/null

echo "Creating a ballot with jslib..."
node "$ROOT/tests/jslib/check.js" "$JSLIB" \
     election.json private_creds.json ballot.json
belenios-tool election verify-ballot --ballot ballot.json

echo "All checks on jslib passed!"
