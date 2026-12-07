#!/bin/sh
# Run from the extracted directory. Optionally pass the executable path.
set -eu
exe=${1:-./pattern-linux-x86_64}
passed=0
check() {
    match=$1
    shift
    result=$(printf '%s\n' "$#" "$@" | "$exe")
    if ! printf '%s\n' "$result" | grep -Fq -- "$match"; then
        printf 'Expected %s\nGot %s\n' "$match" "$result" >&2
        exit 1
    fi
    passed=$((passed+1))
}
check 'a(n) = n^2' 1 4 9 16
check 'a(6) = 32' 1 2 4 8 16
check 'a(6) = 720' 1 2 6 24 120
check 'a(8) = 21' 1 1 2 3 5 8 13
check 'a(10) = 149' 1 1 2 4 7 13 24 44 81
check 'a(5) = 1/5' 1 1/2 1/3 1/4
check 'a(5) = 1/2' 0.1 0.2 0.3 0.4
check 'a(5) = 19' 7 10 13 16
check 'a(6) = 1' -1 1 -1 1 -1
check 'a(5) = 0' 0 0 0 0
check 'a(8) = 2' 1 2 3 1 2 3 1
check 'Another fit' 1 1 2 3
check 'Interpolation only' 3 7 21 61 193 1231
check 'Possible next string = "E25"' A1 B4 C9 D16
check 'Possible next string = "EEEEE"' A BB CCC DDDD
check 'Possible next string = "ABCDE"' A AB ABC ABCD
check 'Possible next string = "xyxyxyxy"' xy xyxy xyxyxy
check 'Possible next string = "ID 005"' 'ID 001' 'ID 002' 'ID 003' 'ID 004'
check 'Possible next string = "Z"' V W X Y
check 'Possible next string = "E"' A B C D
printf '%s\n' 3 001 002 003 | "$exe" --text | grep -Fq 'Possible next string = "004"'
passed=$((passed+1))
reject() {
    if printf '%s\n' "$@" | "$exe" --numbers >/dev/null 2>&1; then
        echo "Invalid input accepted: $*" >&2
        exit 1
    fi
    passed=$((passed+1))
}
reject 0
reject 65
reject 3 1 2
reject 2 1/0 1
reject 2 1 nope
reject 1 ''
reject 1 1000000000000000001
echo "$passed checks passed."
