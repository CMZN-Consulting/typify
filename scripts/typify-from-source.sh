#!/bin/sh
set -eu
exec racket "$(dirname "$0")/../src/main.rkt" "$@"
