#!/bin/sh
set -eu

if [ "$#" -ne 1 ]; then
    echo "Usage: $0 <day 1-25>" >&2
    exit 1
fi
day=${1#0}
case "$day" in
    [1-9]|1[0-9]|2[0-5]) ;;
    *) echo "Usage: $0 <day 1-25>" >&2; exit 1 ;;
esac

cd "$(dirname "$0")"
day_padded=$(printf '%02d' "$day")
program="day_$day_padded.py"
test_program="day_${day_padded}_test.py"

if [ ! -e "$program" ]; then
    cp template.py "$program"
fi
if [ ! -e "$test_program" ]; then
    sed "s/DAY/$day_padded/g" template_test.py > "$test_program"
fi
if [ ! -s "${day_padded}_input.txt" ]; then
    (cd .. && ./aoc.sh 2026 "$day")
fi

code --reuse-window "$program" "$test_program"
exec uv run --with watchfiles watchfiles "sh -c 'clear; exec python -B $test_program'" .
