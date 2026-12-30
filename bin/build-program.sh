#!/usr/bin/env bash

# Synopsis:
# Build the program in a folder once, so bin/run-program.sh can run it any number of times.

# Arguments:
# $1: path to the folder that holds the program, with main.rkt as its entry file

# Output:
# The compiler's output, error output and exit code.
# The compiled program is left in the folder's `compiled` folder.

# Example:
# ./bin/build-program.sh path/to/program/folder/

if [ -z "$1" ]; then
    echo "usage: ./bin/build-program.sh path/to/program/folder/" >&2
    exit 1
fi

if [ -n "${INTEROP_CALLS:-}" ]; then
    printf '@launched\tprograms.stdout\tprograms.executed_lines\tprograms.structured_errors\tprograms.stdout_per_line\n' > "${INTEROP_CALLS}"
fi

bin_dir="$(cd "$(dirname "$0")" && pwd)"

cd "$1" || exit 1

# Compiles main.rkt as raco make does, with each pass in bin/pass-*.rkt.
exec racket "${bin_dir}/compile-program.rkt"
