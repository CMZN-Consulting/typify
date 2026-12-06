#!/bin/sh
set -eu
exec racket -y "$(dirname "$0")/../src/main.rkt" "$@"
