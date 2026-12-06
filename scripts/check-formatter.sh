#!/bin/sh
set -eu

TYPIFY_CHECKOUT=$(git rev-parse --show-toplevel)
formatter=$TYPIFY_CHECKOUT/node_modules/.bin/formatter
corpus=$TYPIFY_CHECKOUT/test/corpus/001-line-shapes-all-clean
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
export FORMATTER_TYPIFY="$TYPIFY_CHECKOUT/scripts/typify-from-source.sh"

git init --quiet "$work/example"
cd "$work/example"
cp "$corpus/declarations.typify" "$corpus/program.typify" .
printf '\n\n' >> declarations.typify
git add declarations.typify program.typify

"$FORMATTER_TYPIFY" fmt declarations.typify > "$work/expected-declarations"
"$FORMATTER_TYPIFY" fmt declarations.typify KernelShapes program.typify > "$work/expected-program"

format() {
  "$formatter" "$1" --typify-program declarations.typify KernelShapes program.typify
}

status=0
format check || status=$?
if [ "$status" -ne 1 ]; then
  printf 'expected the shared formatter to report changes (exit 1), got %s\n' "$status" >&2
  exit 1
fi
git diff --exit-code
format write
cmp declarations.typify "$work/expected-declarations"
cmp program.typify "$work/expected-program"
format check
