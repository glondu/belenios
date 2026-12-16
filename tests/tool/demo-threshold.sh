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
mkdir $DIR
cd $DIR

# Common options
uuid="--uuid $UUID"
group_name="Ed25519"
group="--group $group_name"
trustees=3
names='["Trustee 1","Trustee 2","Trustee 3"]'
trustees="$(echo $names | jq length)"
threshold=2

# Generate credentials
belenios-tool setup generate-credentials $uuid $group --count 5 | tee generate-credentials.out
mv *.pubcreds public_creds.json
mv *.privcreds private_creds.json
paste <(jq --raw-output 'keys_unsorted[]' < private_creds.json) <(jq --raw-output '.[]' < private_creds.json) > private_creds.txt

# Generate trustee keys
echo "{\"algorithm\":\"AES-GCM\",\"group\":\"$group_name\",\"names\":$names,\"threshold\":$threshold}" > threshold_context.json
ttkeygen () {
    belenios-tool setup generate-trustee-key-threshold $group --threshold-context threshold_context.json "$@"
}
for i in $(seq $trustees); do
    ttkeygen --index $i --step 1 > $i.trustee
done
for i in $(seq $trustees); do cat $(cat $i.trustee).cert; done > certs.jsons
ttkeygen --certs certs.jsons --step 2
for i in $(seq $trustees); do
    ttkeygen --certs certs.jsons --key $(cat $i.trustee).privkey --step 3
done > polynomials.jsons
ttkeygen --certs certs.jsons --step 4 --polynomials polynomials.jsons
for i in $(seq $trustees); do
    id=$(cat $i.trustee)
    ttkeygen --certs certs.jsons --key $id.privkey --step 5 < $id.vinput > $id.voutput
done
for i in $(seq $trustees); do
    cat $(cat $i.trustee).voutput
done | ttkeygen --certs certs.jsons --step 6 --polynomials polynomials.jsons > threshold.json

# Generate mandatory (server) key
belenios-tool setup generate-trustee-key $group --name "server"
cat *.pubkey > public_keys.jsons

# Generate trustee parameters
belenios-tool setup make-trustees
rm threshold.json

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

# the mandatory (server) key is trustee 1, the threshold trustees follow
for u in *.pubkey; do
    belenios-tool election acknowledge --privkey ${u%.pubkey}.privkey --trustee-id 1 | belenios-tool archive add-event --type=Acknowledgement
done
for i in $(seq $trustees); do
    belenios-tool election acknowledge --privkey $(cat $i.trustee).privkey --trustee-id $(( $i + 1 )) | belenios-tool archive add-event --type=Acknowledgement
done
belenios-tool election verify

header "Simulate votes"

cat > votes.txt <<EOF
[[1,0],[1,0,0]]
[[1,0],[0,1,0]]
[[0,1],[0,0,1]]
[[1,0],[1,0,0]]
[[0,0],[0,1,0]]
EOF

paste private_creds.txt votes.txt | while read id cred vote; do
    belenios-tool election generate-ballot --privcred <(echo "$cred") --choice <(echo "$vote") | belenios-tool archive add-event --type=Ballot
    echo "Voter $id voted" >&2
    echo >&2
done

header "Perform verification"

belenios-tool election verify

header "Simulate revotes and verify diff"

tdir="$(mktemp -d)"
cp $UUID.bel "$tdir"
paste <(head -n 3 private_creds.txt) <(head -n 3 votes.txt) | while read id cred vote; do
    belenios-tool election generate-ballot --privcred <(echo "$cred") --choice <(echo "$vote") | belenios-tool archive add-event --type=Ballot
    echo "Voter $id voted" >&2
    echo >&2
done
belenios-tool election verify-diff --dir1="$tdir" --dir2=.
rm -rf "$tdir"

header "End voting phase"

belenios-tool archive add-event --type=EndBallots < /dev/null
belenios-tool election compute-encrypted-tally | belenios-tool archive add-event --type=EncryptedTally
belenios-tool election verify

header "Perform decryption (threshold)"

for i in $(seq $threshold); do
    id=$(cat $i.trustee)
    belenios-tool election decrypt-threshold --key $id.privkey --decryption-key $id.dkey --trustee-id $(( $i + 1 )) | belenios-tool archive add-event --type=PartialDecryption
    echo >&2
done

header "Perform decryption (mandatory)"

# (only the mandatory key has a .pubkey file)
for u in *.pubkey; do
    belenios-tool election decrypt --privkey ${u%.pubkey}.privkey --trustee-id 1 | belenios-tool archive add-event --type=PartialDecryption
    echo >&2
done

header "Check rejection of an unneeded invalid partial decryption"

# Trustees 2 and 3 are enough to decrypt, so an invalid partial
# decryption from trustee 4 is not needed, but must still be rejected
# (work in a subdirectory, left for inspection in case of failure)
tdir="$DIR/unneeded-pd"
mkdir "$tdir"
cp $UUID.bel "$tdir"
id=$(cat 3.trustee)
belenios-tool election decrypt-threshold --dir "$tdir" --key $id.privkey --decryption-key $id.dkey --trustee-id 4 | {
    IFS= read -r pd
    pd="$(echo "$pd" | jq --compact-output '.signature.response = "1"')"
    echo "$pd"
    jq --compact-output --arg h "$(printf "%s" "$pd" | sha256sum | cut -d" " -f1)" '.payload = $h'
} | belenios-tool archive add-event --dir "$tdir" --type=PartialDecryption
belenios-tool election compute-result --dir "$tdir" | belenios-tool archive add-event --dir "$tdir" --type=Result
if belenios-tool election verify --dir "$tdir" > "$tdir/verify.out" 2>&1; then
    cat "$tdir/verify.out"
    echo "verify accepted an invalid partial decryption!"
    exit 1
elif grep -q "invalid partial decryption from trustee 4" "$tdir/verify.out"; then
    echo "verify rejected it as expected"
else
    cat "$tdir/verify.out"
    echo "verify rejected it, but not for the expected reason!"
    exit 1
fi
rm -rf "$tdir"

header "Finalize tally"

belenios-tool election compute-result | belenios-tool archive add-event --type=Result

header "Perform final verification"

belenios-tool election verify

echo
echo "=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-="
echo
echo "The simulated election was successful! Its result can be seen in"
echo "  $DIR"
echo
echo "=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-="
echo
