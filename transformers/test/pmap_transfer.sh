# A vanished caller also exits successfully. Check both postcondition results.
set -eu
status=0
output=$("$1" verify pmap_transfer.js --no-lemma-proof -l disabled 2>&1) || status=$?
trap 'echo "$output" >&2' ERR
test "$status" -eq 1
grep -Fxq 'Verifying one spec of procedure touch... s Success' <<< "$output"
grep -Fxq 'Verifying one spec of procedure valid... s Success' <<< "$output"
grep -Fxq 'Verifying one spec of procedure framed... s Success' <<< "$output"
grep -Fxq 'Verifying one spec of procedure invalid... f Failure' <<< "$output"
grep -Fq "Couldn't satisfy postcondition" <<< "$output"
