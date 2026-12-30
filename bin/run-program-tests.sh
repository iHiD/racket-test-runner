#!/usr/bin/env bash

# Synopsis:
# Test bin/build-program.sh and bin/run-program.sh by building the programs in
# program-tests/ and running them with a stand-in for the caller on the other
# end of the two named pipes.

# Output:
# Outputs what differs from the expected calls, output and exit codes.

# Example:
# ./bin/run-program-tests.sh

exit_code=0
work_dir=$(mktemp -d)

# Copies a program's folder to a place the build can write to, and builds it.
# $1: program folder
build_program() {
    rm -rf "${work_dir}/program"
    cp -r "$1" "${work_dir}/program"
    bin/build-program.sh "${work_dir}/program" > "${work_dir}/build-output" 2>&1
    build_exit_code=$?
}

# Runs the built program, records each line it sends, and answers each one with the given reply.
# $1: reply to each call
run_program() {
    rm -f "${work_dir}/calls" "${work_dir}/replies"
    mkfifo "${work_dir}/calls" "${work_dir}/replies"
    : > "${work_dir}/received"

    INTEROP_CALLS="${work_dir}/calls" INTEROP_REPLIES="${work_dir}/replies" \
        bin/run-program.sh "${work_dir}/program" > "${work_dir}/output" 2>&1 &
    program=$!

    # A program that never opens the pipes would leave these opens waiting, so they run in the background.
    (
        exec 3< "${work_dir}/calls" 4> "${work_dir}/replies"
        while IFS= read -r call <&3; do
            echo "${call}" >> "${work_dir}/received"
            case "${call}" in @*) continue ;; esac
            case "${call}" in
                program_started*) printf 'ok\n' >&4 ;;
                *) printf '%b\n' "$1" >&4 ;;
            esac
        done
    ) &
    caller=$!

    wait "${program}"
    program_exit_code=$?
    kill "${caller}" 2> /dev/null
    wait "${caller}" 2> /dev/null
}

check() {
    if [ "$2" != "$3" ]; then
        echo "$1: expected '$3', got '$2'"
        exit_code=1
    fi
}

echo "maze: one build, then three runs of it"
build_program program-tests/maze
check "maze: build exit code" "${build_exit_code}" 0
# The runs below would fail if they needed the code, because Racket can't compile what isn't there.
rm "${work_dir}/program/main.rkt"

echo "maze: comparing the calls to expected_calls.txt"
run_program 'ok\ttrue'
diff "${work_dir}/received" program-tests/maze/expected_calls.txt || exit_code=1
check "maze: exit code" "${program_exit_code}" 0
# The program's output reaches the caller as @stdout_written, in place of its output.
check "maze: output" "$(cat "${work_dir}/output")" ""

echo "maze: a failed call stops the program"
run_program 'error\tYou walked into a wall'
check "maze, failed call: calls" "$(tr '\n\t' ', ' < "${work_dir}/received")" "@launched programs.stdout programs.executed_lines programs.structured_errors programs.stdout_per_line,program_started 0,@line_started 4,move 4,"
check "maze, failed call: exit code" "${program_exit_code}" 1

echo "maze: a done reply ends the program"
run_program 'done'
check "maze, done: calls" "$(tr '\n\t' ', ' < "${work_dir}/received")" "@launched programs.stdout programs.executed_lines programs.structured_errors programs.stdout_per_line,program_started 0,@line_started 4,move 4,"
check "maze, done: exit code" "${program_exit_code}" 0

echo "lines: each line that runs, and each variable that a line sets"
build_program program-tests/lines
check "lines: build exit code" "${build_exit_code}" 0
check "lines: build output" "$(cat "${work_dir}/build-output")" ""
rm "${work_dir}/program/main.rkt"
run_program 'ok\ttrue'
diff "${work_dir}/received" program-tests/lines/expected_calls.txt || exit_code=1
check "lines: exit code" "${program_exit_code}" 0

echo "lines: the trace stops after 10,000 lines, and the program carries on"
mkdir "${work_dir}/long"
cp program-tests/maze/interop.rkt program-tests/maze/maze.rkt "${work_dir}/long/"
printf '#lang racket\n(require "maze.rkt")\n(for ([i 20000]) (void))\n(move)\n' > "${work_dir}/long/main.rkt"
build_program "${work_dir}/long"
run_program 'ok'
check "long: line events" "$(grep -c '^@line_started' "${work_dir}/received")" 1
check "long: last events" "$(tail -n 2 "${work_dir}/received" | tr '\n\t' ', ')" "@lines_stopped 3,move 4,"
check "long: exit code" "${program_exit_code}" 0

echo "runtime-error: the error and the places in main.rkt come back as data"
build_program program-tests/runtime-error
check "runtime-error: build exit code" "${build_exit_code}" 0
rm "${work_dir}/program/main.rkt"
run_program 'ok'
diff "${work_dir}/received" program-tests/runtime-error/expected_calls.txt || exit_code=1
check "runtime-error: exit code" "${program_exit_code}" 1
grep -q "^/: division by zero" "${work_dir}/output" || {
    echo "runtime-error: the output doesn't have Racket's error"
    exit_code=1
}

echo "output: each print comes with the line that printed it"
build_program program-tests/output
check "output: build exit code" "${build_exit_code}" 0
check "output: build output" "$(cat "${work_dir}/build-output")" ""
rm "${work_dir}/program/main.rkt"
run_program 'ok'
diff "${work_dir}/received" program-tests/output/expected_calls.txt || exit_code=1
check "output: exit code" "${program_exit_code}" 0
check "output: output" "$(cat "${work_dir}/output")" ""

echo "does-not-compile: the compiler's error and exit code come back from the build"
build_program program-tests/does-not-compile
check "does-not-compile: build exit code" "${build_exit_code}" 1
grep -q "main.rkt:4:1: walk: unbound identifier" "${work_dir}/build-output" || {
    echo "does-not-compile: the build's output has no compile error for line 4"
    cat "${work_dir}/build-output"
    exit_code=1
}

echo "does-not-compile: the build also sends the error as data"
INTEROP_CALLS="${work_dir}/build-calls" bin/build-program.sh "${work_dir}/program" > /dev/null 2>&1
check "does-not-compile: error event" "$(sed -n 2p "${work_dir}/build-calls" | cut -f 1-8)" "$(printf '@error_raised\tsyntax\t4\texn:fail:syntax:unbound\twalk: unbound identifier\\n  in: walk\tfile\tmain.rkt\tstart_column')"

echo "does-not-compile: a program that wasn't built doesn't run"
run_program 'ok'
check "does-not-compile: exit code" "${program_exit_code}" 1
grep -q "Run bin/build-program.sh first" "${work_dir}/output" || {
    echo "does-not-compile: the output doesn't say that the program wasn't built"
    exit_code=1
}

rm -r "${work_dir}"
exit ${exit_code}
