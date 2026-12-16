#!/usr/bin/env bash

set -e

export BELENIOS_USE_URANDOM=1

BELENIOS=${BELENIOS:-$(dirname $(dirname $PWD))}

belenios-tool () {
    $BELENIOS/_run/tool-debug/bin/belenios-tool "$@"
}

header () {
    echo
    echo "=-=-= $1 =-=-="
    echo
}

header "Setup election"

UUID=`belenios-tool setup generate-token`
echo "UUID of the election is $UUID"

DIR=$BELENIOS/tests/tool/data/$UUID
mkdir -p $DIR
cd $DIR

# Common options
uuid="--uuid $UUID"
group="--group Ed25519"

# Generate voters
VOTERS="["
FIRST=y
while read login weight; do
    if [ $FIRST = y ]; then
        FIRST=n
    else
        VOTERS="$VOTERS,"
    fi
    VOTERS="$VOTERS$(printf '{"login":"%s","address":"%s@example.com","weight":%s}' $login $login $weight)"
done <<EOF
voter1 1000000000
voter2 2000000000
voter3 3000000000
voter4 4000000000
voter5 90000000000
EOF
VOTERS="$VOTERS]"
echo "$VOTERS" > voters.json

# Generate credentials
belenios-tool setup generate-credentials $uuid $group --file voters.json | tee generate-credentials.out
mv *.pubcreds public_creds.json
mv *.privcreds private_creds.json

# Generate trustee keys
belenios-tool setup generate-trustee-key $group --name "Trustee 1"
belenios-tool setup generate-trustee-key $group --name "Trustee 2"
belenios-tool setup generate-trustee-key $group --name "Trustee 3"
cat *.pubkey > public_keys.jsons

# Generate trustee parameters
belenios-tool setup make-trustees
rm public_keys.jsons

# Generate election parameters
belenios-tool setup make-election $uuid $group --template $BELENIOS/tests/tool/templates/questions.json

# Initialize events
belenios-tool archive init
rm -f election.json trustees.json public_creds.json

# Check public credential fingerprint
EXPECTED_PUBLIC_CREDENTIAL_FINGERPRINT="$(tail -n1 generate-credentials.out| awk '{print $(NF)}')"
ACTUAL_PUBLIC_CREDENTIAL_FINGERPRINT="$(tar -xOf $UUID.bel $(tar -tf $UUID.bel | head -n4 | tail -n1) | belenios-tool sha256-b64)"
if [ "$EXPECTED_PUBLIC_CREDENTIAL_FINGERPRINT" != "$ACTUAL_PUBLIC_CREDENTIAL_FINGERPRINT" ]; then
    echo "Discrepancy in public credential fingerprint"
    exit 2
fi
rm -f generate-credentials.out

header "Acknowledge the election"

# the last trustee acknowledges the election after the votes
NB_TRUSTEES=$(ls *.privkey | wc -l)
acknowledge () {
    trustee_id=1
    for u in *.privkey; do
        if [ "$1" = "$((trustee_id == NB_TRUSTEES))" ]; then
            belenios-tool election acknowledge --privkey $u --trustee-id $trustee_id | belenios-tool archive add-event --type=Acknowledgement
        fi
        : $((trustee_id++))
    done
    belenios-tool election verify
}
acknowledge 0

header "Simulate votes"

cat > votes.txt <<EOF
voter1 [[1,0],[1,0,0]]
voter2 [[1,0],[0,1,0]]
voter3 [[0,1],[0,0,1]]
voter4 [[1,0],[1,0,0]]
voter5 [[0,0],[0,1,0]]
EOF

cat votes.txt | while read login vote; do
    cred="$(jq --raw-output .[\""$login"\"] private_creds.json)"
    BALLOT="$(belenios-tool election generate-ballot --privcred <(echo "$cred") --choice <(echo "$vote"))"
    belenios-tool election verify-ballot --ballot <(echo "$BALLOT")
    HASH="$(printf "%s" "$BALLOT" | belenios-tool sha256-b64)"
    echo "$BALLOT" | belenios-tool archive add-event --type=Ballot
    echo "Voter $login voted with $HASH" >&2
    echo >&2
done

header "Acknowledge the election (last trustee)"

acknowledge 1

header "Perform verification (skip-ballot-check)"

belenios-tool election verify --skip-ballot-check

header "Perform verification"

belenios-tool election verify

header "Simulate revotes and verify diff"

tdir="$(mktemp -d)"
cp $UUID.bel "$tdir"
head -n 3 votes.txt | while read login vote; do
    cred="$(jq --raw-output .[\""$login"\"] private_creds.json)"
    BALLOT="$(belenios-tool election generate-ballot --privcred <(echo "$cred") --choice <(echo "$vote"))"
    HASH="$(printf "%s" "$BALLOT" | belenios-tool sha256-b64)"
    echo "$BALLOT" | belenios-tool archive add-event --type=Ballot
    echo "Voter $login voted with $HASH" >&2
    echo >&2
done
belenios-tool election verify-diff --dir1="$tdir" --dir2=.
rm -rf "$tdir"

header "End voting phase"

belenios-tool archive add-event --type=EndBallots < /dev/null
belenios-tool election compute-encrypted-tally | belenios-tool archive add-event --type=EncryptedTally
belenios-tool election verify

header "Check voters"

NUMBER_OF_VOTERS="$(belenios-tool election compute-voters --privcreds private_creds.json | wc -l)"
if [ "$NUMBER_OF_VOTERS" -eq "5" ]; then
    echo "Number of voters is correct"
else
    echo "Number of voters does not match!"
    exit 1
fi

header "Perform decryption"

trustee_id=1
for u in *.privkey; do
    belenios-tool election decrypt --privkey $u --trustee-id $trustee_id | belenios-tool archive add-event --type=PartialDecryption
    echo >&2
    : $((trustee_id++))
done

header "Finalize tally"

belenios-tool election compute-result | belenios-tool archive add-event --type=Result

header "Perform final verification"

belenios-tool election verify

header "Check result"

cat > result.reference <<EOF
[[7000000000,3000000000],[5000000000,92000000000,3000000000]]
EOF

RESULT=$(tar -tf $UUID.bel | tail -n2 | head -n1)
if command -v jq > /dev/null; then
    if diff -u result.reference <(tar -xOf $UUID.bel $RESULT | jq --compact-output '.result'); then
        echo "Result is correct!"
    else
        echo "Result is incorrect!"
        exit 1
    fi
else
    echo "Could not find jq command, test skipped!"
fi

echo
echo "=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-="
echo
echo "The simulated election was successful! Its result can be seen in"
echo "  $DIR"
echo
echo "=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-="
echo
