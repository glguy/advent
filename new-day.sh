#!/bin/sh
# Set up a new Advent of Code day.
# Usage: ./new-day.sh [YEAR] [DAY]    (defaults to tomorrow's date,
#                                      since puzzles unlock at 9pm the day before)

set -eu

cd "$(dirname "$0")"

# tomorrow FMT: BSD/macOS date, falling back to GNU date
tomorrow() { date -v+1d "+$1" 2>/dev/null || date -d tomorrow "+$1"; }

year=${1:-$(tomorrow %Y)}
# expr (not $((..))) so zero-padded days like 08/09 are not read as octal
# shellcheck disable=SC2003
day=$(expr "${2:-$(tomorrow %d)}" + 0)
pday=$(printf '%02d' "$day")

input="inputs/$year/$pday.txt"
src="solutions/src/$year/$pday.hs"
cabal="solutions/solutions.cabal"

for f in "$input" "$src"; do
  if [ -e "$f" ]; then
    echo "error: $f already exists" >&2
    exit 1
  fi
done
if grep -q "^executable sln_${year}_${pday}\$" "$cabal"; then
  echo "error: sln_${year}_${pday} already in $cabal" >&2
  exit 1
fi

mkdir -p "inputs/$year" "solutions/src/$year"

: > "$input"
sed -e "s/YEAR/$year/g" -e "s/DAY/$day/g" Template.hs > "$src"
cat >> "$cabal" <<CABAL

executable sln_${year}_${pday}
  import:              day
  build-depends:       containers, array
  main-is:             $year/$pday.hs
CABAL

echo "created $input"
echo "created $src"
echo "added sln_${year}_${pday} to $cabal"
