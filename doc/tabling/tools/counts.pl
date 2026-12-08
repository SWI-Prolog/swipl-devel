% Count tables, answers and inferences of the timed goal of a benchmark.
% usage: swipl -g counts,halt <bench>-swi.pl tabling.pl counts.pl

counts :-
    abolish_all_tables, entry(G),
    statistics(inferences, I0), statistics(cputime, T0),
    once(G),
    statistics(cputime, T1), statistics(inferences, I1),
    I is I1-I0, T is round((T1-T0)*1000),
    aggregate_all(count-sum(A), (current_table(_:_, Tr), trie_property(Tr, value_count(A))), NT-NA0),
    ( NA0 == 0 -> NA = 0 ; NA = NA0 ),
    statistics(table_space_used, Sp),
    format("~w ms, ~D inferences, ~D tables, ~D answers, ~D bytes~n", [T, I, NT, NA, Sp]).
