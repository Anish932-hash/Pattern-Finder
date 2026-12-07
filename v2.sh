#!/bin/sh
set -eu
exe=${1:-./pattern-linux-x86_64}
sh "$(dirname "$0")/regression.sh" "$exe"
passed=0
match() {
  expected=$1
  shift
  got=$("$exe" "$@")
  if ! printf '%s\n' "$got" | grep -Fq -- "$expected"; then
    printf 'Expected %s\nGot %s\n' "$expected" "$got" >&2
    exit 1
  fi
  passed=$((passed+1))
}
fail() {
  if "$exe" "$@" >/dev/null 2>&1; then
    printf 'Accepted invalid arguments %s\n' "$*" >&2
    exit 1
  fi
  passed=$((passed+1))
}
match 'a(13) = 208012' 1 1 2 5 14 42 132 429 1430 4862
match 'Exact matches = 2 / 2' --holdout 2 1 1 2 5 14 42 132 429 1430 4862
match 'Exact matches = 1 / 2' --holdout 2 1 2 4 8 16 32 64 129
match 'a(11) = 36' 1 100 4 90 9 80 16 70 25 60
match 'a(12) = 50' 1 100 4 90 9 80 16 70 25 60
match 'a(13) = 49' 1 100 4 90 9 80 16 70 25 60
match 'a(14) = 40' --next 5 1 100 4 90 9 80 16 70 25
match 'Inferred a(3) = 9' 1 4 '?' 16 25 36
match 'Inferred a(6) = 8' 1 1 2 3 5 '?' 13 21 34 55
match 'Inferred a(6) = 12' 2 4 '?' 8 10 '?' 14
match 'Inferred a(1) = 0' '?' 0 0 0 0
match 'Inferred a(4) = 1/4' 1 1/2 1/3 '?' 1/5 1/6
match 'a(36) = 1296' --next 32 1 4 9 16
match 'a(257) = 257' $(seq 1 256)
match 'constant across this row' --explain 1 4 9 16 25
match 'a(8) = 8/9' --fast 1/2 2/3 3/4 4/5 5/6 6/7 7/8
match '#2' --top 2 1 1 2 3
match 'Stopped at an undefined operation' --next 32 1 2 6 24 120 720
match 'Possible next string = "KLMNO"' A BC DEF GHIJ
match 'Possible next string = "AAAAABBBBB"' AB AABB AAABBB AAAABBBB
match 'Possible next string = "ABBABAABBAABABBA"' A AB ABBA ABBABAAB
match 'Possible next string = "0110100110010110"' --text 0 01 0110 01101001
match 'Possible next string = "ABAABABAABAAB"' A AB ABA ABAAB ABAABABA
match 'Possible next string = "005"' --text 001 002 003 004
match 'Possible next string = "E25"' -- A1 B4 C9 D16
match 'a(6) = 36' --numbers 1 4 9 16 25
fail --numbers 1 D 3
fail --holdout 5 1 2 3 4 5
fail --holdout 1 1 '?' 3 4
fail --next 33 1 2
fail --top 0 1 2 3
fail --text --numbers 4 5
fail --unknown
fail --numbers '?' '?' 1
fail --numbers $(seq 1 257)
printf '%s additional checks passed.\n' "$passed"
