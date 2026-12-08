#!/bin/bash
# Compare two builds on benchmarks of the tabling benchmark suite using
# the best of N runs of the timed goal.
#
# usage: BENCH=<suite dir> N=5 PIN=<cpu> cmp.sh <old swipl> <new swipl> bench ...
BENCH=${BENCH-$HOME/src/prolog/tabling_benchmarks}
N=${N-5}
old=$1; new=$2; shift 2
if [ -n "$PIN" ]; then
  old="taskset -c $PIN $old"
  new="taskset -c $PIN $new"
fi
cd $BENCH
best() {
  for i in $(seq $N); do
    $1 -f none -O --stack_limit=8g \
       -g "abolish_all_tables,entry(G),statistics(cputime,T0),once(G),statistics(cputime,T1),T is (T1-T0)*1000,format('~3f~n',[T]),halt" \
       $2-swi.pl tabling.pl </dev/null
  done | sort -n | head -1
}
for b in "$@"; do
  o=$(best "$old" $b); n=$(best "$new" $b)
  echo "$b $o $n" | awk '{printf "%-18s %9.1f %9.1f %5.0f%%\n", $1, $2, $3, 100*$3/$2}'
done
