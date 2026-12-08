#!/bin/bash
# Run callgrind on the timed goal of a benchmark of the tabling benchmark
# suite.  Uses cg/1 from library(valgrind) to collect only while the goal
# runs.  Best with a build using -DVMI_FUNCTIONS=ON.
#
# usage: BENCH=<suite dir> SWIPL=<swipl> cgbench.sh bench [outdir]
SWIPL=${SWIPL-swipl}
BENCH=${BENCH-$HOME/src/prolog/tabling_benchmarks}
out=$(realpath ${2-.})
cd $BENCH
valgrind --tool=callgrind --instr-atstart=no --callgrind-out-file=$out/$1.cg \
  $SWIPL -f none -O --stack_limit=8g \
  -g "use_module(library(valgrind)),abolish_all_tables,entry(G),cg(G),halt" \
  $1-swi.pl tabling.pl </dev/null 2>&1 | grep -E 'Collected|rror'
