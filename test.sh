#!/bin/sh
set -eu
exe=${1:-./pattern-linux-x86_64}
sh "$(dirname "$0")/v2.sh" "$exe"
passed=0
expect() {
  if ! printf '%s\n' "$out" | grep -Fq -- "$1"; then
    printf 'Missing %s\nReceived %s\n' "$1" "$out" >&2
    exit 1
  fi
  passed=$((passed+1))
}
out=$("$exe" --holdout 4 1 2 4 7 11 16 22)
expect 'predicted 8    observed 7    MISS'
expect 'Searching again using only the first 4 terms.'
expect 'predicted 11    observed 11    MATCH'
expect 'Exact matches = 3 / 4'
expect 'a(8) = 29'
# Same prefix and same first actual value. Future data cannot alter either forecast.
out=$("$exe" --holdout 3 1 2 4 7 12 58)
expect 'predicted 8    observed 7    MISS'
expect 'predicted 11    observed 12    MISS'
out=$(printf 'invalid\n7\n11\n16\n\n' | "$exe" --live 1 2 4)
expect 'Forecast unchanged.'
expect 'Locked forecast for a(4) = 8'
expect 'Locked forecast for a(5) = 11'
expect 'Final live score   matches 2   misses 1   no forecast 0'
out=$(printf '4\n1\n4\n9\n16\n25\n36\n\n' | "$exe")
expect 'Final live score   matches 2   misses 0   no forecast 0'
out=$(printf 'D\nF\n\n' | "$exe" --text --live A B C)
expect 'Locked forecast = "D"'
expect 'Final live score   matches 1   misses 1   no forecast 0'
out=$("$exe" --text --holdout 2 A1 B4 C9 D16 E25 F36)
expect 'Exact matches = 2 / 2'
expect 'Possible next string = "G49"'
out=$("$exe" --holdout 3 225 1225 10609 96721 815409 6265009 44395569 294431281 1850290225 11125819441 64495173681 362547290161 1985368358961)
expect 'Exact matches = 3 / 3'
expect 'a(14) = 10630358138929'
out=$("$exe" --top 1 --holdout 3 1 0 0 0 0 0 0 0 0 0 0 0 0 1 1 1 1 1 1 1 1 1 1 1 1 1 2 3 4 5 6 7 8 9 10 11 12 13)
expect 'a(n-1)+a(n-13)'
expect 'a(41) = 19'
out=$("$exe" --depth 5 --beam 12 --explain --holdout 0 1 4 9 16 25 36)
expect 'depth limit 5   beam 12'
out=$("$exe" --holdout 1 3 7 21 61 193 1231 42)
expect 'NO FORECAST'
expect 'Misses = 0   No forecast = 1'
out=$(printf '0.5\n\n' | "$exe" --live 1/10 1/5 3/10 2/5)
expect 'Final live score   matches 1   misses 0   no forecast 0'
for opt in '--depth 25' '--depth 0' '--beam 3' '--beam 97' '--live --batch' '--fast --depth 10'; do
  if "$exe" $opt 1 2 3 >/dev/null 2>&1; then echo "Unexpectedly accepted $opt"; exit 1; fi
  passed=$((passed+1))
done
printf '%s new checks passed.\n' "$passed"
