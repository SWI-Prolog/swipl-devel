/* Regression tests for the optional QLF loader. */

:- module(test_qlf_lazy, [test_qlf_lazy/0]).
:- use_module(library(plunit)).
:- use_module(library(debug), [assertion/1]).
:- set_prolog_flag(optimise_debug, false).
:- use_module(library(aggregate), [aggregate_all/3]).
:- use_module(library(filesex), [copy_file/2, set_time_file/3]).
:- use_module(library(modules), [in_temporary_module/3]).
:- if(current_prolog_flag(threads,true)).
:- use_module(library(thread), [concurrent_maplist/2]).
:- endif.
:- use_module(library(prolog_wrap)).
:- autoload(library(qlf_lazy), [qlf_statistics/2]).

test_qlf_lazy :-
    run_tests(qlf_lazy).

% The first and last answers for the same key are on different pages.
% The eager predicate after the facts uses a functor and atom first
% introduced in the deferred range.
fixture(Pl, Qlf) :-
    paths(Pl, Qlf),
    compile_generation(Pl, one).

paths(Pl, Qlf) :-
    tmp_file(qlf_pages, Base),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, Qlf).

compile_generation(Pl, Value) :-
    setup_call_cleanup(open(Pl, write, Out, [encoding(utf8)]),
                       write_generation(Out, Value), close(Out)),
    qcompile(Pl, [directory(true),imports([])]),
    unload_file(Pl).

write_generation(S, V) :-
    format(S, ':- module(qlf_book, [lookup/2]).~n', []),
    format(S, ':- dynamic item/3.~n', []),
    format(S, 'catalog(~q).~n', [V]),
    format(S, 'item(repo,shared,value(~q,first)).~n', [V]),
    forall(between(1, 65536, I),
           format(S, 'item(repo,~d,pair(~q,shared_atom,~d)).~n', [I,V,I])),
    format(S, 'item(repo,shared,value(~q,last)).~n', [V]),
    format(S, 'item(repo,shared,value(~q,last)).~n', [V]),
    format(S, 'after(pair(~q,shared_atom,0)).~n', [V]),
    format(S, 'lookup(K,V) :- item(repo,K,V).~n', []).

static_fixture(Pl, Qlf, Extra) :-
    paths(Pl, Qlf),
    setup_call_cleanup(
        open(Pl, write, S, [encoding(utf8)]),
        ( format(S, ':- module(qlf_static, [row/2]).~n', []),
          forall(between(1,65536,I),
                 ( ( I mod 1024 =:= 0 -> Key = all ; Key = I ),
                   format(S, 'row(~w, cell(雪, ~d)).~n', [Key,I])
                 )),
          format(S, '~s~n', [Extra])
        ), close(S)),
    qcompile(Pl, [directory(true),imports([])]),
    unload_file(Pl).

mixed_fixture(Pl, Qlf) :-
    mixed_fixture(Pl, Qlf, "").

mixed_fixture(Pl, Qlf, Extra) :-
    paths(Pl, Qlf),
    setup_call_cleanup(open(Pl, write, Out, [encoding(utf8)]),
                       (mixed_source(Out), format(Out, '~s~n', [Extra])),
                       close(Out)),
    qcompile(Pl, [directory(true),imports([])]),
    unload_file(Pl).

mixed_source(S) :-
    format(S, ':- module(qlf_mixed, [compute/2, walk/2, data/2]).~n', []),
    format(S, ':- use_module(library(lists), [member/2]).~n', []),
    format(S, ':- dynamic choice/2.~n', []),
    format(S, ':- multifile hook/1.~n', []),
    format(S, 'tiny(yes).~n', []),
    % Same clause count, but very different costs. The large heads
    % must be split even though there are fewer than 1,024 rows.
    length(Chars, 8192), maplist(=(0'x), Chars), string_codes(Text, Chars),
    forall(between(1,96,I), format(S, 'data(~d,~q).~n', [I,Text])),
    forall(between(1,96,I),
           format(S, 'compute(~d,X) :- helper(~d,Y), (Y>30 -> X is Y+1 ; X is Y-1).~n',
                  [I,I])),
    forall(between(1,96,I), format(S, 'helper(~d,~d).~n', [I,I])),
    % JITI can index the first argument, but every key hits every page.
    forall(between(1,3072,I),
           ( K is I mod 16,
             format(S, 'repeated(~d,cell(~d)).~n', [K,I])
           )),
    forall(between(1,96,I),
           format(S, 'choice(~d,X) :- member(X,[~d,other]).~n', [I,I])),
    forall(between(1,96,I), format(S, 'match(~d,X) => X = ~d.~n', [I,I])),
    forall(between(1,96,I), format(S, 'hook(~d).~n', [I])),
    forall(between(1,96,_), format(S, 'available :- fail.~n', [])),
    format(S, 'available.~n', []),
    format(S, 'walk(0,done) :- !.~n', []),
    format(S, 'walk(N,X) :- N>0, !, M is N-1, walk(M,X).~n', []),
    forall(between(1,96,I), format(S, 'walk(-~d,negative).~n', [I])).

declarations(Pl, F) :-
    paths(Pl, F),
    setup_call_cleanup(open(Pl, write, S),
        ( format(S, ':- module(qlf_decls, [item/2]).~n', []),
          format(S, ':- set_prolog_flag(double_quotes, string).~n', []),
          format(S, ':- op(600, xfx, fits).~n:- style_check(-singleton).~n', []),
          format(S, ':- det(answer/1).~n:- table tab/1.~n', []),
          format(S, 'answer(42).~ntab(x fits y).~n', []),
          forall(between(1,4096,I),
                 format(S, 'item(~d, d{value:~d,unit:bytes}).~n', [I,I]))
        ), close(S)),
    qcompile(Pl, [directory(true)]),
    unload_file(Pl).

cleanup(Pl, Qlf) :-
    unload_file(Pl),
    % unload_file/1 deliberately preserves application assertions.
    (   predicate_property(qlf_book:item(_,_,_), dynamic)
    ->  retractall(qlf_book:item(_,_,_))
    ;   true
    ),
    forall(member(File,[Pl,Qlf]), catch(delete_file(File),_,true)).

lazy(Qlf) :-
    load_files(Qlf, [loading(lazy),imports([])]),
    qlf_statistics(qlf_book, Stats),
    assertion(Stats.mode == lazy),
    assertion(Stats.indexed == [item/3-[2]]),
    assertion(Stats.loaded_pages == 0).

:- begin_tests(qlf_lazy).

test(sparse, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    assertion(qlf_book:after(pair(one,shared_atom,0))),
    assertion(\+ qlf_book:lookup(unknown,_)),
    qlf_statistics(qlf_book, Miss),
    assertion(Miss.loaded_pages == 0),
    findall(X,qlf_book:lookup(shared,X),Answers),
    assertion(Answers == [value(one,first),value(one,last),value(one,last)]),
    assertion(qlf_book:lookup(43001,pair(one,shared_atom,43001))),
    qlf_statistics(qlf_book, S),
    assertion(S.loaded_pages == 3),
    assertion(S.pages == 65),
    ensure_loaded(F),
    qlf_statistics(qlf_book, S).

test(static, [setup(static_fixture(Pl,F,"")),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy), imports([row/2])]),
    qlf_statistics(qlf_static, Before),
    assertion(Before.loaded_pages == 0),
    assertion(row(61000, cell(雪,61000))),
    garbage_collect_atoms,
    assertion(row(1, cell(雪,1))),
    materialize_module(qlf_static),
    assertion(predicate_property(qlf_static:row(_,_), static)),
    assertion(\+ predicate_property(qlf_static:row(_,_), discontiguous)),
    assertion(row(32001, cell(雪,32001))).

test(key_spans_every_page,
     [setup(static_fixture(Pl,F,"")),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy), imports([])]),
    qlf_statistics(qlf_static, Before),
    assertion(Before.indexed == [row/2-[1]]),
    findall(I, qlf_static:row(all,cell(雪,I)), Is),
    findall(I, (between(1,64,N), I is N*1024), Is),
    qlf_statistics(qlf_static, After),
    assertion(After.mode == eager).

test(nonground_whole_predicate,
     [setup(static_fixture(Pl,F,"row(_,default).")),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qlf_static, Before),
    assertion(Before.predicates == [row/2]),
    assertion(Before.indexed == []),
    findall(X, qlf_static:row(2,X), Answers),
    assertion(Answers == [cell(雪,2),default]),
    assertion(\+ predicate_property(qlf_static:row(_,_),wrapped(_))),
    qlf_statistics(qlf_static, After),
    assertion(After.mode == eager).

test(cost_and_rules, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([compute/2,walk/2,data/2])]),
    qlf_statistics(qlf_mixed, Before),
    assertion(Before.indexed == [data/2-[1]]),
    assertion(Before.pages > 1),
    assertion(Before.loaded_pages == 0),
    assertion(memberchk(compute/2, Before.predicates)),
    assertion(memberchk(helper/2, Before.predicates)),
    assertion(memberchk(repeated/2, Before.predicates)),
    assertion(memberchk(walk/2, Before.predicates)),
    assertion(memberchk(available/0, Before.predicates)),
    assertion(predicate_property(qlf_mixed:hook(_), number_of_clauses(96))),
    assertion(\+ predicate_property(qlf_mixed:tiny(_), wrapped(_))),
    assertion(qlf_mixed:tiny(yes)),
    assertion(qlf_mixed:available),
    assertion(\+ predicate_property(qlf_mixed:available, wrapped(_))),
    assertion(compute(65,66)),
    assertion(compute(2,1)),
    aggregate_all(count, qlf_mixed:repeated(1,_), 192),
    qlf_statistics(qlf_mixed, Middle),
    assertion(Middle.loaded_pages == 0),
    assertion(\+ memberchk(compute/2, Middle.predicates)),
    assertion(\+ memberchk(helper/2, Middle.predicates)),
    assertion(memberchk(walk/2, Middle.predicates)),
    assertion(\+ predicate_property(qlf_mixed:compute(_,_),wrapped(_))),
    assertion(predicate_property(qlf_mixed:compute(_,_),static)),
    assertion(walk(300,done)),
    findall(V, qlf_mixed:choice(21,V), Choices),
    assertion(Choices == [21,other]),
    assertion(predicate_property(qlf_mixed:choice(_,_),dynamic)),
    once(data(96,Value)),
    string_length(Value,8192),
    qlf_statistics(qlf_mixed, Partial),
    assertion(Partial.loaded_pages == 1),
    assertion(Partial.mode == lazy),
    materialize_module(qlf_mixed),
    findall(Id,data(Id,_),Ids),
    numlist(1,96,Ids),
    assertion(compute(71,72)).

test(scan_one_predicate, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [imports([])]),
    source_file_property(Pl, number_of_clauses(EagerCount)),
    unload_file(Pl),
    load_files(F, [loading(lazy),imports([])]),
    assertion(source_file_property(Pl,number_of_clauses(EagerCount))),
    aggregate_all(count, qlf_mixed:data(_,_), 96),
    assertion(source_file_property(Pl,number_of_clauses(EagerCount))),
    qlf_statistics(qlf_mixed, S),
    assertion(S.mode == lazy),
    assertion(S.indexed == []),
    assertion(S.pages == S.loaded_pages),
    assertion(memberchk(compute/2, S.predicates)),
    assertion(\+ predicate_property(qlf_mixed:data(_,_), wrapped(_))),
    materialize_module(qlf_mixed),
    assertion(qlf_mixed:compute(3,2)),
    assertion(qlf_mixed:walk(15,done)),
    assertion(\+ predicate_property(qlf_mixed:walk(_,_), wrapped(_))),
    assertion(source_file_property(Pl,number_of_clauses(EagerCount))).

test(hot_key, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(qlf_mixed:data(5,_)),
    qlf_statistics(qlf_mixed, Cold),
    assertion(Cold.loaded_pages == 1),
    forall(between(1,10000,_), once(qlf_mixed:data(5,_))),
    qlf_statistics(qlf_mixed, Hot),
    assertion(Hot.indexed == []),
    assertion(Hot.predicates == Cold.predicates),
    assertion(predicate_property(qlf_mixed:data(_,_), number_of_clauses(96))),
    assertion(\+ predicate_property(qlf_mixed:data(_,_), wrapped(_))).

test(snapshot_first_use, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    snapshot((qlf_mixed:compute(8,7), qlf_mixed:data(4,_))),
    qlf_statistics(qlf_mixed, S),
    assertion(S.loaded_pages == 1),
    assertion(\+ memberchk(compute/2, S.predicates)),
    assertion(qlf_mixed:compute(8,7)),
    assertion(qlf_mixed:data(4,_)),
    snapshot((qlf_mixed:choice(21,21), assertz(qlf_mixed:choice(21,third)))),
    qlf_statistics(qlf_mixed, After),
    assertion(\+ memberchk(choice/2, After.predicates)),
    assertion(memberchk(walk/2, After.predicates)),
    findall(X, qlf_mixed:choice(21,X), [21,other]).

test(load_inside_transaction,
     [forall(member(Context,[transaction,snapshot])),
      setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    call(Context, ( load_files(F, [loading(lazy),imports([])]),
                    \+ qlf_statistics(qlf_mixed,_),
                    findall(X, qlf_mixed:choice(4,X), [4,other]),
                    qlf_mixed:compute(7,6) )),
    assertion(\+ current_stream(F,read,_)).

test(snapshot_reconsult,
     [forall(member(Mode,[eager,lazy])),
      setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(Mode),imports([])]),
    snapshot(( load_files(F, [if(true),loading(Mode),imports([])]),
               transaction_updates(Updates),
               findall(X, qlf_mixed:choice(4,X), Inside),
               retractall(qlf_mixed:choice(4,_)) )),
    garbage_collect_clauses,
    findall(X, qlf_mixed:choice(4,X), After),
    assertion(Updates == []),
    assertion(Inside == [4,other]),
    assertion(After == [4,other]),
    assertion(predicate_property(qlf_mixed:choice(_,_), number_of_clauses(96))).

test(first_call_inference_limit,
     [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(call_with_inference_limit(qlf_mixed:data(3,_), 1000, Page)),
    assertion(Page \== inference_limit_exceeded),
    once(call_with_inference_limit(qlf_mixed:compute(7,6), 50, Rule)),
    assertion(Rule \== inference_limit_exceeded),
    once(call_with_inference_limit(qlf_mixed:walk(1000,done), 50, Real)),
    assertion(Real == inference_limit_exceeded).

test(first_call_depth_limit,
     [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(call_with_depth_limit(qlf_mixed:data(4,_), 3, Page)),
    assertion(Page == 1),
    once(call_with_depth_limit(qlf_mixed:compute(7,6), 3, Rule)),
    assertion(Rule == 2),
    once(call_with_depth_limit(qlf_mixed:walk(1000,done), 3, Real)),
    assertion(Real == depth_limit_exceeded).

test(dict_and_declarations,
     [setup(declarations(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qlf_decls, S),
    assertion(S.indexed == [item/2-[1]]),
    assertion(predicate_property(qlf_decls:tab(_), tabled)),
    assertion(predicate_property(qlf_decls:answer(_), det)),
    assertion(qlf_decls:tab(fits(x,y))),
    assertion(qlf_decls:item(2049,d{unit:bytes,value:2049})),
    qlf_statistics(qlf_decls, Used),
    assertion(Used.loaded_pages == 1),
    materialize_module(qlf_decls),
    assertion(qlf_decls:item(1,d{value:1,unit:bytes})).

test(after_load,
     [setup(mixed_fixture(Pl,F,
             ":- initialization((prolog_load_context(module,M), once(data(2,_)), assertz(choice(started,M)))).")),
      cleanup((retractall(qlf_mixed:choice(started,_)),cleanup(Pl,F)))]) :-
    retractall(qlf_mixed:choice(started,_)), % initialization by qcompile
    load_files(F, [loading(lazy),imports([])]),
    findall(M, qlf_mixed:choice(started,M), [qlf_mixed]),
    qlf_statistics(qlf_mixed, S),
    assertion(S.loaded_pages == 1),
    assertion(memberchk(compute/2, S.predicates)),
    load_files(F, [if(true),loading(lazy),imports([])]),
    % The reconsult preflight must not execute the initialization again.
    findall(M, qlf_mixed:choice(started,M), [qlf_mixed,qlf_mixed]),
    qlf_statistics(qlf_mixed, S2),
    assertion(S2.loaded_pages == 1).

test(initialization_now,
     [setup(mixed_fixture(Pl,F,":- initialization(once(data(2,_)),now).")),
      cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    assertion(\+ qlf_statistics(qlf_mixed,_)),
    assertion(qlf_mixed:compute(7,6)).

test(import_barrier,
     [setup((format(string(Extra),
                    ':- use_module(library(pairs),[pairs_keys/2]).~nsuffix("~*c").',
                    [8192,0'x]),
             mixed_fixture(Pl,F,Extra))),
      cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qlf_mixed, S),
    assertion(S.indexed == []),
    assertion(S.predicates == [suffix/1]),
    assertion(qlf_mixed:compute(7,6)),
    assertion(qlf_mixed:pairs_keys([a-1,b-2], [a,b])),
    qlf_mixed:suffix(Text),
    string_length(Text,8192).

test(eviction, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    current_prolog_flag(qlf_page_cache_bytes, Old),
    setup_call_cleanup(
        set_prolog_flag(qlf_page_cache_bytes, 310000),
        lazy(F),
        set_prolog_flag(qlf_page_cache_bytes, Old)),
    forall(member(Id,[1,2100,4200,6300,1]),
           ( once(qlf_book:lookup(Id,pair(one,shared_atom,Id))),
             qlf_statistics(qlf_book, S),
             assertion(S.mode == lazy),
             assertion(S.cached_bytes > 0),
             assertion(S.cached_bytes =< 310000)
           )),
    qlf_statistics(qlf_book, Evicted),
    assertion(Evicted.loaded_pages < 4),
    materialize_module(qlf_book),
    qlf_statistics(qlf_book, Promoted),
    assertion(Promoted.cached_bytes == 0),
    aggregate_all(count, qlf_book:item(_,_,_), 65539).

test(no_cache, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    current_prolog_flag(qlf_page_cache_bytes, Old),
    setup_call_cleanup(
        set_prolog_flag(qlf_page_cache_bytes, 0),
        lazy(F),
        set_prolog_flag(qlf_page_cache_bytes, Old)),
    once(qlf_book:lookup(4200,pair(one,shared_atom,4200))),
    qlf_statistics(qlf_book, S),
    assertion(S.mode == eager),
    assertion(S.cached_bytes == 0),
    assertion(\+ current_stream(F,read,_)),
    aggregate_all(count, qlf_book:item(_,_,_), 65539).

test(pinned_budget, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    % Measure the two pages needed by shared on this VM, then allow
    % exactly those pages. A third page must not evict a live answer.
    lazy(F),
    once(qlf_book:lookup(shared,_)),
    qlf_statistics(qlf_book, Sample),
    Budget = Sample.cached_bytes,
    assertion(Budget > 0),
    unload_file(F),
    current_prolog_flag(qlf_page_cache_bytes, Old),
    setup_call_cleanup(
        set_prolog_flag(qlf_page_cache_bytes, Budget),
        lazy(F),
        set_prolog_flag(qlf_page_cache_bytes, Old)),
    findall(X, ( qlf_book:lookup(shared,X),
                 (   X == value(one,first)
                 ->  once(qlf_book:lookup(4200,pair(one,shared_atom,4200))),
                     qlf_statistics(qlf_book, During),
                     assertion(During.mode == eager),
                     assertion(During.cached_bytes > 0)
                 ;   true
                 )
               ), Answers),
    assertion(Answers == [value(one,first),value(one,last),value(one,last)]),
    qlf_statistics(qlf_book, After),
    assertion(After.cached_bytes == 0).

test(variables_and_backtracking, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    findall(K-R-X, (member(K,[2,shared]),
                    qlf_book:item(R,K,X), garbage_collect),
            [2-repo-pair(one,shared_atom,2),shared-repo-value(one,first),
             shared-repo-value(one,last),shared-repo-value(one,last)]),
    assertion(\+ qlf_book:item(X,shared,X)),
    freeze(V, V = pair(one,shared_atom,4000)),
    once(qlf_book:item(_,4000,V)),
    assertion(V == pair(one,shared_atom,4000)).

test(concurrent_first_rule,
     [condition(current_prolog_flag(threads,true)),
      setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    concurrent_maplist(test_qlf_lazy:check_rule, [35,66,71,35,66,71]),
    assertion(predicate_property(qlf_mixed:compute(_,_), number_of_clauses(96))),
    assertion(predicate_property(qlf_mixed:helper(_,_), number_of_clauses(96))),
    qlf_statistics(qlf_mixed, S),
    assertion(S.loaded_pages == 0),
    assertion(memberchk(walk/2, S.predicates)).

test(partial_reload, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qlf_mixed, Original),
    once(current_stream(F, read, In)),
    once(qlf_mixed:compute(8,7)),
    once(qlf_mixed:data(5,_)),
    load_files(F, [if(true),loading(lazy),imports([])]),
    assertion(\+ is_stream(In)),
    qlf_statistics(qlf_mixed, Original),
    assertion(qlf_mixed:compute(8,7)),
    assertion(qlf_mixed:walk(80,done)),
    once(current_stream(F, read, In2)),
    unload_file(F),
    assertion(\+ is_stream(In2)),
    assertion(\+ qlf_statistics(qlf_mixed,_)),
    assertion(\+ current_predicate(qlf_mixed:compute/2)),
    assertion(\+ current_predicate(qlf_mixed:walk/2)).

test(preexisting_dynamic,
     [setup(mixed_fixture(Pl,F)),
      cleanup((retractall(qlf_mixed:choice(101,local)),cleanup(Pl,F)))]) :-
    assertz(qlf_mixed:choice(101,local)),
    load_files(F, [loading(lazy),imports([])]),
    assertion(predicate_property(qlf_mixed:choice(_,_),number_of_clauses(97))),
    assertion(qlf_mixed:choice(101,local)),
    findall(X, qlf_mixed:choice(2,X), [2,other]),
    qlf_statistics(qlf_mixed, S),
    assertion(\+ memberchk(choice/2, S.predicates)),
    assertion(memberchk(compute/2, S.predicates)),
    assertion(qlf_mixed:compute(7,6)).

test(reload_dynamic, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    assertz(qlf_book:item(repo,local,custom)),
    load_files(F, [if(true),loading(lazy),imports([])]),
    load_files(F, [if(not_loaded),loading(lazy),imports([])]),
    assertion(\+ current_stream(F, read, _)),
    assertion(predicate_property(qlf_book:item(_,_,_),number_of_clauses(65540))),
    findall(X, qlf_book:lookup(local,X), [custom]),
    findall(X, qlf_book:lookup(shared,X),
            [value(one,first),value(one,last),value(one,last)]).

test(reload_wrapper, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    setup_call_cleanup(
        wrap_predicate(qlf_mixed:compute(X,Y), keep, Wrapped, (X>3, Wrapped)),
        ( load_files(F, [if(true),loading(lazy),imports([])]),
          assertion(predicate_property(qlf_mixed:compute(X,Y),wrapped([keep]))),
          assertion(qlf_mixed:compute(7,6)),
          assertion(\+ qlf_mixed:compute(2,1)),
          qlf_statistics(qlf_mixed, S),
          assertion(S.indexed == [data/2-[1]]),
          assertion(\+ memberchk(compute/2, S.predicates)),
          assertion(qlf_mixed:data(3,_))
        ), unwrap_predicate(qlf_mixed:compute/2, keep)),
    assertion(qlf_mixed:compute(2,1)).

test(duplicate_module,
     [forall(member(First,[eager,lazy])),
      setup((mixed_fixture(P1,F1),mixed_fixture(P2,F2))),
      cleanup((cleanup(P2,F2),cleanup(P1,F1)))]) :-
    load_files(F1, [loading(First),imports([])]),
    setup_call_cleanup(
        asserta(user:message_hook(qlf(module_conflict(F2,qlf_mixed,P1)),error,_), Ref),
        with_output_to(string(Out),
                       (load_files(F2, [loading(lazy),imports([])]), write(done))),
        erase(Ref)),
    assertion(Out == "done"),
    assertion(module_property(qlf_mixed, file(P1))),
    assertion(\+ current_stream(F2, read, _)),
    (   First == lazy
    ->  qlf_statistics(qlf_mixed, S), assertion(S.file == F1)
    ;   assertion(\+ qlf_statistics(qlf_mixed, _))
    ),
    assertion(qlf_mixed:compute(7,6)).

test(failed_staging, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    setup_call_cleanup(
        wrap_predicate(qlf_lazy:guard(M,_,_,Region,_), stage_error, Guard,
                       ( Guard,
                         ( M == qlf_mixed, Region = region(compute/2,_,_,_,_,_)
                         -> throw(interrupted_stage)
                         ;  true
                         )
                       )),
        catch(load_files(F, [if(true),loading(lazy),imports([])]), E, true),
        unwrap_predicate(qlf_lazy:guard/5, stage_error)),
    assertion(E == interrupted_stage),
    assertion(\+ qlf_lazy:opening(qlf_mixed)),
    assertion(\+ qlf_lazy:deferred(qlf_mixed,_,_,_,_)),
    assertion(\+ current_stream(F, read, _)),
    assertion(qlf_mixed:compute(7,6)),
    assertion(qlf_mixed:data(5,_)),
    load_files(F, [if(true),loading(lazy),imports([])]),
    qlf_statistics(qlf_mixed, S),
    assertion(S.mode == lazy).

test(reload_pinned, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    findall(V, ( qlf_book:lookup(shared,V),
                 (   V = value(_,first)
                 ->  load_files(F, [if(true),loading(lazy),imports([])]),
                     assertion(qlf_lazy:retired(qlf_book,_,_))
                 ;   true
                 )
               ), Answers),
    assertion(Answers == [value(one,first),value(one,last),value(one,last)]),
    assertion(\+ qlf_lazy:retired(qlf_book,_,_)),
    qlf_statistics(qlf_book, S),
    assertion(S.loaded_pages == 0),
    assertion(qlf_book:lookup(512,_)).

test(reload_releases_pages,
     [condition(current_prolog_flag(threads,true)),
      setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(qlf_mixed:data(5,_)),
    once(qlf_lazy:deferred(qlf_mixed, data/2, _, _, PageLock)),
    % Inspect the lock while a different range is being decoded, then
    % interrupt the reload. Both old definitions must still be complete.
    setup_call_cleanup(
        wrap_predicate(qlf_lazy:install_range(M,_,Range), test_locks, Read,
                       (   M == qlf_mixed, Range = compute/2-_
                       ->  mutex_property(PageLock, status(Status)),
                           throw(interrupted_reload(Status))
                       ;   Read
                       )),
        catch(load_files(F, [if(true),loading(lazy),imports([])]), E, true),
        unwrap_predicate(qlf_lazy:install_range/3, test_locks)),
    assertion(E == interrupted_reload(unlocked)),
    assertion(qlf_mixed:compute(7,6)),
    aggregate_all(count, qlf_mixed:data(_,_), 96),
    load_files(F, [if(true),loading(lazy),imports([])]),
    assertion(qlf_mixed:compute(8,7)).

test(stale_promotion, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(qlf_lazy:deferred(qlf_mixed, compute/2, _, _, Old)),
    % A waiter selected Old, but reconsult finished before it got the lock.
    load_files(F, [if(true),loading(lazy),imports([])]),
    qlf_statistics(qlf_mixed, Before),
    assertion(memberchk(compute/2, Before.predicates)),
    with_mutex(Old, qlf_lazy:promote(qlf_mixed, compute/2, Old)),
    with_mutex(Old, qlf_lazy:promote(qlf_mixed, _, Old)),
    qlf_statistics(qlf_mixed, Before),
    findall(X, qlf_mixed:compute(7,X), [6]).

test(concurrent_reload,
     [condition(current_prolog_flag(threads,true)),
      setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    thread_self(Me),
    setup_call_cleanup(
        thread_create(test_qlf_lazy:read_reloading(Me), Id, []),
        ( thread_get_message(ready(Id)),
          forall(between(1,20,_), load_files(F, [if(true),loading(lazy),imports([])]))
        ),
        ( catch(thread_send_message(Id, stop), error(existence_error(thread,_),_), true),
          thread_join(Id, Result)
        )),
    assertion(Result == true).

test(reconsult_ownership, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(qlf_mixed:data(3,_)),
    load_files(F, [if(true),loading(lazy),imports([])]),
    materialize_module(qlf_mixed),
    forall(member(H, [data(_,_),compute(_,_),helper(_,_),walk(_,_),available]),
           assertion(source_file(qlf_mixed:H,Pl))),
    unload_file(Pl),
    assertion(\+ (current_predicate(qlf_mixed:Name/Arity),
                  functor(H, Name, Arity),
                  \+ predicate_property(qlf_mixed:H, imported_from(_)),
                  predicate_property(qlf_mixed:H,number_of_clauses(Count)),
                  Count > 0)).

test(compile_deferred, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    compile_predicates([qlf_mixed:choice/2]),
    qlf_statistics(qlf_mixed, S),
    assertion(\+ memberchk(choice/2, S.predicates)),
    assertion(predicate_property(qlf_mixed:choice(_,_), static)),
    findall(V, qlf_mixed:choice(4,V), [4,other]).

test(ssu_property, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qlf_mixed, Before),
    assertion(memberchk(match/2, Before.predicates)),
    assertion(predicate_property(qlf_mixed:match(_,_), ssu)),
    qlf_statistics(qlf_mixed, After),
    assertion(\+ memberchk(match/2, After.predicates)),
    assertion(qlf_mixed:match(6,6)).

test(late_import, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    in_temporary_module(Caller,
                        assertz(Caller:(ask(X) :- compute(42,X))),
                        ( add_import_module(Caller, qlf_mixed, start),
                          once(Caller:ask(43))
                        )),
    qlf_statistics(qlf_mixed, S),
    assertion(\+ memberchk(compute/2, S.predicates)),
    assertion(S.loaded_pages == 0).

test(directive_fallback,
     [setup(static_fixture(Pl,F,":- row(4,cell(雪,4)).")),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    assertion(\+ qlf_statistics(qlf_static,_)),
    assertion(qlf_static:row(2,cell(雪,2))).

test(reflection, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    once(qlf_book:lookup(2,_)),
    assertion(predicate_property(qlf_book:item(_,_,_), dynamic)),
    assertion(\+ predicate_property(qlf_book:item(_,_,_), wrapped(_))),
    assertion(\+ (current_predicate(qlf_book:Name/_),
                  sub_atom(Name, 0, _, _, '$wrap$'))),
    qlf_statistics(qlf_book, Before),
    assertion(Before.loaded_pages == 1),
    aggregate_all(count, clause(qlf_book:item(_,_,_), true), 65539),
    qlf_statistics(qlf_book, After),
    assertion(After.mode == eager),
    assertion(predicate_property(qlf_book:item(_,_,_), number_of_clauses(65539))),
    assertion(predicate_property(qlf_book:item(_,_,_), file(Pl))),
    assertion(\+ (current_predicate(qlf_book:Name/_),
                  sub_atom(Name, 0, _, _, '$wrap$'))).

test(property_and_nth, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    assertion(predicate_property(qlf_mixed:compute(_,_), number_of_rules(96))),
    nth_clause(qlf_mixed:data(_,_), 2, Ref),
    assertion(clause(qlf_mixed:data(2,_), true, Ref)),
    assertion(clause_property(Ref, file(Pl))),
    qlf_statistics(qlf_mixed, S),
    assertion(S.indexed == []),
    assertion(\+ memberchk(compute/2, S.predicates)),
    assertion(memberchk(helper/2, S.predicates)).

test(dynamic_update, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    once(qlf_book:lookup(shared,_)),
    asserta(qlf_book:item(repo,shared,before)),
    assertz(qlf_book:item(repo,shared,after)),
    once(retract(qlf_book:item(repo,shared,value(one,last)))),
    findall(X, qlf_book:lookup(shared,X),
            [before,value(one,first),value(one,last),after]),
    qlf_statistics(qlf_book, S),
    assertion(S.mode == eager).

test(retract_first, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(retract(qlf_mixed:choice(1,_) :- _)),
    assertion(\+ qlf_mixed:choice(1,_)),
    assertion(qlf_mixed:choice(2,other)).

test(transaction_first_update, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    assertion(\+ transaction((retractall(qlf_book:item(repo,shared,_)),
                              assertz(qlf_book:item(repo,shared,new)), fail))),
    findall(X, qlf_book:lookup(shared,X),
            [value(one,first),value(one,last),value(one,last)]),
    transaction((retractall(qlf_book:item(repo,shared,_)),
                 assertz(qlf_book:item(repo,shared,new)))),
    findall(X, qlf_book:lookup(shared,X), [new]).

test(retractall_first, [setup(fixture(Pl,F)), cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    retractall(qlf_book:item(_,_,_)),
    assertion(\+ qlf_book:lookup(1,_)),
    materialize_module(qlf_book),
    assertion(\+ qlf_book:lookup(1,_)).

test(static_write, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F)),
                    error(permission_error(modify,static_procedure,_))]) :-
    load_files(F, [loading(lazy),imports([])]),
    assertz(qlf_mixed:compute(1,2)).

test(user_wrapper, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    setup_call_cleanup(
        wrap_predicate(qlf_mixed:compute(A,B), user_test, Wrapped,
                       (A > 10, Wrapped)),
        ( assertion(qlf_mixed:compute(65,66)),
          assertion(\+ qlf_mixed:compute(2,1)),
          assertion(predicate_property(qlf_mixed:compute(A,B),wrapped([user_test])))
        ), unwrap_predicate(qlf_mixed:compute/2, user_test)),
    assertion(qlf_mixed:compute(2,1)).

test(active_unload, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    once((qlf_book:lookup(shared,_), catch(unload_file(F), E, true))),
    assertion(nonvar(E)),
    assertion(E = error(permission_error(unload,active_module,qlf_book),_)),
    assertion(qlf_book:lookup(1,_)).

test(stream_lifetime, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    once(current_stream(F, read, In)),
    unload_file(Pl),
    assertion(\+ is_stream(In)),
    lazy(F),
    once(current_stream(F, read, In2)),
    materialize_module(qlf_book),
    assertion(\+ is_stream(In2)).

test(stream_budget,
     [setup((fixture(P1,F1),mixed_fixture(P2,F2))),
      cleanup((cleanup(P2,F2),cleanup(P1,F1)))]) :-
    current_prolog_flag(qlf_max_open_files, Old),
    setup_call_cleanup(
        ( set_prolog_flag(qlf_max_open_files, 1),
          asserta(user:message_hook(qlf(open_limit), warning, _), Ref) ),
        ( lazy(F1),
          load_files(F2, [loading(lazy),imports([])]),
          assertion(\+ qlf_statistics(qlf_mixed,_)),
          assertion(\+ current_stream(F2,read,_)),
          assertion(qlf_mixed:compute(7,6)),
          assertion(qlf_book:lookup(65000,_)),
          materialize_module(qlf_book),
          unload_file(P2),
          load_files(F2, [loading(lazy),imports([])]),
          qlf_statistics(qlf_mixed, S),
          assertion(S.mode == lazy)
        ),
        (erase(Ref),set_prolog_flag(qlf_max_open_files, Old))).

test(caller_stream, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    setup_call_cleanup(
        open(F, read, In, [type(binary)]),
        ( load_files(Pl, [stream(In),format(qlf),loading(lazy),imports([])]),
          assertion(is_stream(In)),
          assertion(\+ qlf_statistics(qlf_book,_)),
          assertion(qlf_book:lookup(4,pair(one,shared_atom,4)))
        ), close(In)).

test(scan, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    assertion(qlf_book:lookup(45001,_)),
    aggregate_all(count,qlf_book:item(_,_,_),Count),
    assertion(Count == 65539),
    assertion(\+ predicate_property(qlf_book:item(_,_,_),wrapped(_))),
    assertion(predicate_property(qlf_book:item(_,_,_),dynamic)),
    assertion(source_file_property(Pl, number_of_clauses(65542))),
    once(clause(qlf_book:item(repo,45001,_), true, Ref)),
    assertion(clause_property(Ref, file(Pl))),
    assertz(qlf_book:item(repo,additional,ok)),
    retract(qlf_book:item(repo,additional,ok)).

test(promote_during_backtracking,
     [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    findall(X,(qlf_book:lookup(shared,X), materialize_module(qlf_book)),Values),
    assertion(Values == [value(one,first),value(one,last),value(one,last)]),
    qlf_statistics(qlf_book, Stats),
    assertion(Stats.mode == eager),
    unload_file(F),
    assertion(\+ qlf_statistics(qlf_book,_)),
    assertion(\+ qlf_book:item(_,_,_)).

test(unlink, [condition(current_prolog_flag(unix,true)),
              setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    delete_file(F),
    assertion(qlf_book:lookup(65000,pair(one,shared_atom,65000))),
    materialize_module(qlf_book),
    assertion(qlf_book:lookup(11,pair(one,shared_atom,11))),
    unload_file(F),
    assertion(\+ qlf_statistics(qlf_book,_)).

test(replace, [condition(current_prolog_flag(unix,true)),
               setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    tmp_file(qlf_next, Next),
    setup_call_cleanup(
        copy_file(F, Next),
        ( compile_generation(Pl, two),
          tmp_file(qlf_old, Old),
          rename_file(F, Old),
          rename_file(Next, F),
          lazy(F),
          rename_file(Old, F),
          assertion(qlf_book:lookup(64000,pair(one,shared_atom,64000))),
          unload_file(F),
          lazy(F),
          assertion(qlf_book:lookup(64000,pair(two,shared_atom,64000)))
        ), catch(delete_file(Next),_,true)).

test(reload, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    assertion(qlf_book:lookup(1,_)),
    load_files(F, [if(true),loading(lazy),imports([])]),
    qlf_statistics(qlf_book, S),
    assertion(S.loaded_pages == 0),
    assertion(qlf_book:lookup(64000,pair(one,shared_atom,64000))),
    load_files(F, [if(true),imports([])]),
    assertion(\+ qlf_statistics(qlf_book, _)),
    assertion(predicate_property(qlf_book:item(_,_,_),number_of_clauses(65539))).

test(truncate, [condition(current_prolog_flag(unix,true)),
                setup(fixture(Pl,F)),cleanup(cleanup(Pl,F)),
                error(existence_error(qlf_generation,_))]) :-
    lazy(F),
    setup_call_cleanup(open(F, write, Out, [type(binary)]), true, close(Out)),
    qlf_book:lookup(60000,_).

test(modified_during_promotion,
     [condition(current_prolog_flag(unix,true)),
      setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    assertion(qlf_book:lookup(1,pair(one,shared_atom,1))),
    time_file(F, Old),
    Changed is Old+10,
    set_time_file(F, _, [modified(Changed)]),
    catch(materialize_module(qlf_book), Error, true),
    assertion(nonvar(Error)),
    assertion(Error = error(existence_error(qlf_generation,_),_)),
    qlf_statistics(qlf_book, Stats),
    assertion(Stats.mode == lazy),
    assertion(Stats.loaded_pages == 1),
    catch(clause(qlf_book:item(_,_,_),_), Error2, true),
    assertion(nonvar(Error2)),
    assertion(Error2 = error(existence_error(qlf_generation,_),_)),
    assertion(qlf_book:lookup(1,pair(one,shared_atom,1))).

test(failed_replacement,
     [condition(current_prolog_flag(unix,true)),
      setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    once(qlf_book:lookup(1,_)),
    tmp_file(qlf_invalid, Next),
    setup_call_cleanup(
        open(Next, write, Out, [type(binary)]),
        put_byte(Out, 0),
        close(Out)),
    rename_file(Next, F),
    assertion(\+ catch(load_files(F, [if(true),loading(lazy),imports([])]),
                       error(qlf_format_error(_,_),_), fail)),
    assertion(qlf_book:lookup(64000,pair(one,shared_atom,64000))).

% A failure after more than one decoded range must leave neither the
% partial definition nor a double charge to the source-file counters.
test(interrupted_promotion,
     [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    once(qlf_mixed:data(2,_)),
    qlf_statistics(qlf_mixed, Before),
    source_file_property(Pl, number_of_clauses(N)),
    setup_call_cleanup(
        wrap_predicate(qlf_lazy:install_range(M,_,R), interrupt_test, Load,
                       ( Load,
                         ( M == qlf_mixed, R = compute/2-_
                         -> throw(interrupted_load)
                         ;  true
                         )
                       )),
        catch(materialize_module(qlf_mixed), E, true),
        unwrap_predicate(qlf_lazy:install_range/3, interrupt_test)),
    assertion(E == interrupted_load),
    qlf_statistics(qlf_mixed, Before),
    assertion(source_file_property(Pl,number_of_clauses(N))),
    garbage_collect_clauses,
    materialize_module(qlf_mixed),
    assertion(source_file_property(Pl,number_of_clauses(N))),
    aggregate_all(count, qlf_mixed:data(_,_), 96),
    findall(X, qlf_mixed:compute(61,X), [62]).

test(copy_and_abolish, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    setup_call_cleanup(
        copy_predicate_clauses(qlf_mixed:helper/2, qlf_test_copy:helper/2),
        aggregate_all(count, qlf_test_copy:helper(_,_), 96),
        abolish(qlf_test_copy:helper/2)),
    abolish(qlf_mixed:choice/2),
    materialize_module(qlf_mixed),
    assertion(\+ current_predicate(qlf_mixed:choice/2)).

test(reentrant_promotion, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qlf_mixed, Before),
    setup_call_cleanup(
        wrap_predicate(qlf_lazy:install_range(M,_,_), reenter_test, Load,
                       (Load, materialize_module(M))),
        catch(materialize_module(qlf_mixed), E, true),
        unwrap_predicate(qlf_lazy:install_range/3, reenter_test)),
    assertion(nonvar(E)),
    assertion(E = error(permission_error(materialize,active_module,qlf_mixed),_)),
    qlf_statistics(qlf_mixed, Before),
    materialize_module(qlf_mixed),
    aggregate_all(count, qlf_mixed:data(_,_), 96).

test(concurrent_read, [condition(current_prolog_flag(threads,true)),
                       setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    concurrent_maplist(test_qlf_lazy:check_item, [2,2,2048,2048,2,2048]),
    qlf_statistics(qlf_book, Stats),
    assertion(Stats.loaded_pages == 2).

test(read_during_update, [condition(current_prolog_flag(threads,true)),
                          setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    findall(X, ( qlf_book:lookup(shared, X),
                 ( X == value(one,first)
                 -> thread_create(retractall(qlf_book:item(repo,shared,_)), T),
                    thread_join(T, true),
                    garbage_collect_clauses, garbage_collect_atoms
                 ;  true
                 )
               ), Answers),
    assertion(Answers == [value(one,first),value(one,last),value(one,last)]),
    assertion(\+ qlf_book:lookup(shared,_)),
    assertion(\+ qlf_lazy:retired(qlf_book,_,_)).

test(repeated_lifetime, [setup(mixed_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    statistics(clauses, Before),
    statistics(modules, M0),
    forall(between(1,30,I),
           ( load_files(F, [loading(lazy),imports([])]),
             once(qlf_mixed:data(I,_)),
             ( I mod 2 =:= 0 -> materialize_module(qlf_mixed) ; true ),
             unload_file(F),
             garbage_collect_clauses, garbage_collect_atoms,
             assertion(\+ current_stream(F,read,_)),
             assertion(\+ qlf_lazy:deferred(qlf_mixed,_,_,_,_)),
             assertion(\+ qlf_statistics(qlf_mixed,_))
           )),
    statistics(clauses, After),
    % Counts must not go negative when reclaimed pages are subtracted.
    assertion(After > 0),
    assertion(After < Before+4000),
    (   current_prolog_flag(gc_code, clause)
    ->  statistics(modules, M1),
        assertion(M1 =< M0+1)
    ;   true
    ).

test(concurrent_promotion, [condition(current_prolog_flag(threads,true)),
                            setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    lazy(F),
    concurrent_maplist(test_qlf_lazy:stress_worker,
                       [read, read, collect, promote, read, inspect, read]),
    qlf_statistics(qlf_book, S),
    assertion(S.mode == eager),
    assertion(S.cached_bytes == 0),
    aggregate_all(count, qlf_book:item(_,_,_), 65539).

test(eager_and_sources, [setup(fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    '$qlf_sources'(F, Sources),
    assertion(memberchk(source(Pl,_), Sources)),
    assertion(\+ '$qlf_out_of_date'(Pl, F, _)),
    load_files(F, [imports([])]),
    assertion(\+ qlf_statistics(qlf_book,_)),
    assertion(predicate_property(qlf_book:item(_,_,_), number_of_clauses(65539))),
    materialize_module(qlf_book).

:- end_tests(qlf_lazy).

read_reloading(Owner) :-
    thread_self(Me),
    thread_send_message(Owner, ready(Me)),
    repeat,
    (   thread_get_message(Me, stop, [timeout(0)])
    ->  !
    ;   (   qlf_mixed:compute(7,6),
            qlf_mixed:choice(4,4),
            qlf_mixed:data(5,_)
        ->  fail
        ;   throw(missing_during_reload)
        )
    ).

check_item(N) :-
    once(qlf_book:lookup(N,pair(one,shared_atom,N))).

check_rule(N) :-
    M is N+1,
    once(qlf_mixed:compute(N,M)).

stress_worker(read) :-
    forall(between(1,500,I),
           ( K is 1+(I*149 mod 65536),
             check_item(K),
             findall(V, qlf_book:lookup(shared,V),
                     [value(one,first),value(one,last),value(one,last)])
           )).
stress_worker(collect) :-
    forall(between(1,8,_), (garbage_collect_clauses, garbage_collect_atoms)).
stress_worker(promote) :-
    materialize_module(qlf_book).
stress_worker(inspect) :-
    aggregate_all(count, clause(qlf_book:item(_,_,_), true), 65539).
