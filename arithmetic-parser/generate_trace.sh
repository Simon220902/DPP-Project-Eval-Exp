#!/usr/bin/env bash
set -euo pipefail

if [ $# -ne 1 ]; then
  echo "Usage: $0 \"expression\""
  exit 1
fi

INPUT="$1"

{
  echo ":load parallel_tree_contraction.fut"
  echo "parse_and_evaluate_animate_trace2 \"${INPUT}\""
} | futhark repl \
  | awk '
    /^[[:space:]]*\[[0-9]+\]>[[:space:]]*trace:/ {
        in_trace = 1
        sub(/^[[:space:]]*\[[0-9]+\]>[[:space:]]*/, "")
        print
        next
    }

    /^trace:/ {
        in_trace = 1
        print
        next
    }

    in_trace {
        if (/^[[:space:]]+/) {
        print
        next
        }

        if (/^\)/) {
        print
        in_trace = 0
        next
        }

        in_trace = 0
    }
    ' | tee trace

#THIS FILE IS GENERATED USING CHATGBT!!!