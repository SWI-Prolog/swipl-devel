/*  Part of SWI-Prolog

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.
    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

:- module(qlf_lazy, [qlf_statistics/2]).
:- use_module(library(aggregate)).
:- use_module(library(apply)).
:- use_module(library(gensym)).
:- use_module(library(lists)).
:- use_module(library(pairs)).
:- use_module(library(solution_sequences), [limit/2]).

/** <module> Demand loading for QLF predicates

Use qcompile/2 with directory(true) to request a directory, then
load_files/2 with loading(lazy) to use it. Both options are independent.

The normal QLF stream is authoritative. The optional QLF directory records
predicate offsets and, when worthwhile, indexes of ground facts. Rules
and nonground heads always load as a whole predicate in the owner module.
Pages are consecutive ranges, never partitions that reorder answers.
*/

                 /*******************************
                 *        INDEX SELECTION       *
                 *******************************/

save_directory(Module, BufferBytes, Marks) :-
    maplist(mark_predicate, Marks, Pairs),
    group_pairs_by_key(Pairs, Groups),
    findall(Region, (member(PI-Group, Groups),
                     region(Module, PI, Group, BufferBytes, Region)), Regions),
    (   Regions == []
    ->  true
    ;   '$qlf_write_directory'(directory(Module, Regions))
    ).

mark_predicate(mark(Name, Arity, N, At, XR, End, Next, Native, Refs),
               Name/Arity-mark(N, At, XR, End, Next, Bytes, Refs)) :-
    Bytes is End-At+Native.

% A separate read costs a stream buffer plus the encoded offsets of the
% symbols introduced by this predicate. Compare that with the combined
% on-disk and in-memory size of its clauses, before considering any key.
region(M, PI, Marks, Buffer, region(PI, Kind, span(Start,XR,Count), End, Next, Plan)) :-
    aggregate_all(sum(N)+sum(Bytes-Refs), member(mark(N,_,_,_,_,Bytes,Refs), Marks),
                  Count+Saving),
    Saving > Buffer,
    Marks = [mark(_, Start, XR, _, _, _, _)|_],
    contiguous(Marks),
    last(Marks, mark(_, _, _, End, Next, _, _)),
    PI = Name/Arity,
    functor(H, Name, Arity),
    predicate_property(M:H, number_of_clauses(Count)),
    \+ predicate_property(M:H, multifile),
    \+ predicate_property(M:H, discontiguous),
    \+ predicate_property(M:H, tabled),
    \+ predicate_property(M:H, incremental),
    \+ predicate_property(M:H, monotonic),
    ( predicate_property(M:H, dynamic) -> Kind = 'dynamic' ; Kind = static ),
    (   Marks = [_,_|_],
        Arity > 0,
        \+ predicate_property(M:H, det),
        \+ predicate_property(M:H, ssu),
        predicate_property(M:H, number_of_rules(0)),
        page_plan(M, PI, H, Marks, Buffer, Index)
    ->  Plan = Index
    ;   Plan = predicate
    ).

% Keep the posting lists encoded until the first *keyed* call. An
% unused predicate, a scan or immediate promotion never builds a trie.
page_plan(M, PI, H, Marks, Buffer, pages(Cols, PageCount, Data)) :-
    '$candidate_indexes'(M:PI, Hints, 10),
    Hints \== [],
    findall(Rows, limit(8, clause_chunk(M, H, Marks, Rows)), Sample),
    same_length(Sample, SampleMarks),
    append(SampleMarks, _, Marks),
    best_key(Sample, SampleMarks, Hints, Buffer, Cols),
    findall(Keys,
            ( clause_chunk(M, H, Marks, Rows),
              ground(Rows),
              page_keys(Cols, Rows, Keys)
            ), Lists),
    % An unindexable row anywhere, not just in the sample, disqualifies
    % the entire predicate. Never let a partial page list become an index.
    maplist(page_keys_at, Marks, Lists, Pages),
    length(Pages, PageCount),
    fast_term_serialized(Pages, Data).

% A large head may fill a page well before the row limit. Follow the
% actual boundaries emitted by the writer in a single clause traversal.
clause_chunk(M, H, [mark(N,_,_,_,_,_,_)|Rest], Rows) :-
    Window = count(N),
    Cursor = marks(Rest),
    findnsols(Window, H, clause(M:H, true), Rows),
    Rows \== [],
    (   arg(1, Cursor, [mark(Next,_,_,_,_,_,_)|Tail])
    ->  nb_setarg(1, Window, Next),
        nb_linkarg(1, Cursor, Tail)
    ;   true
    ).

% Do not skip an intervening rule, predicate or directive, even if the
% surrounding runs of the same predicate both end on page boundaries.
contiguous([_]).
contiguous([mark(_,_,_,End,Next,_,_),Mark|Rest]) :-
    Mark = mark(_,End,Next,_,_,_,_),
    contiguous([Mark|Rest]).

page_keys_at(mark(Count, At, XR, _, _, _, _), Keys, page(At, XR, Count, Keys)).

% JITI proposes clause indexes. Estimate page costs in bytes, weighting
% each distinct key equally. Include the encoded postings, actual trie
% footprint and a stream buffer per seek. If the index costs more than
% decoding the predicate, use a single first-call range instead.
best_key(Sample, Marks, Hints, Buffer, Cols) :-
    aggregate_all(sum(B), member(mark(_,_,_,_,_,B,_), Marks), Whole),
    findall(Cost-Args,
            ( member(Hint, Hints),
              get_dict(arguments, Hint, Args),
              maplist(page_keys(Args), Sample, Lists),
              maplist(page_keys_at, Marks, Lists, Pages),
              index_cost(Pages, Marks, Buffer, Cost),
              Cost < Whole
            ), Costs),
    keysort(Costs, [_-Cols|_]).

index_cost(Pages, Marks, Buffer, Cost) :-
    fast_term_serialized(Pages, Data),
    string_length(Data, Encoded),
    setup_call_cleanup(
        trie_new(Index),
        ( maplist(index_page(Index), Pages),
          trie_property(Index, size(Heap)),
          trie_property(Index, value_count(Distinct))
        ), trie_destroy(Index)),
    maplist(page_cost(Buffer), Marks, Pages, Costs),
    sum_list(Costs, Total),
    Cost is Encoded + Heap + Total/Distinct.

page_cost(Buffer, mark(_,_,_,_,_,Bytes,_), page(_,_,_,Keys), Cost) :-
    length(Keys, Links),
    Cost is (Bytes+Buffer)*Links.

page_keys(Cols, Rows, Keys) :-
    maplist(key(Cols), Rows, Raw),
    sort(Raw, Keys).

key([], _, []).
key([I|Is], Head, [A|As]) :-
    arg(I, Head, A),
    atomic(A),
    key(Is, Head, As).

                 /*******************************
                 *       FILE GENERATIONS       *
                 *******************************/

:- create_prolog_flag(qlf_page_cache_bytes, 134217728,
                      [type(integer), keep(true)]).
:- create_prolog_flag(qlf_max_open_files, 128,
                      [type(integer), keep(true)]).
:- dynamic
    opening/1,                          % Module with a reserved stream
    mounted/5,                          % Module, QLF, Source, State, PageCount
    deferred/5,                         % Module, PI, Span, Plan, Mutex
    postings/2,                         % Mutex, packed(...) or ready(Trie)
    resident/4,                         % Mutex, Offset, PrivateModule, Bytes
    idle_page/1,                        % Empty slots when module GC is off
    retired/3.                          % Module, Mutex, still-pinned Trie
:- volatile opening/1, mounted/5, deferred/5, postings/2, resident/4, idle_page/1, retired/3.
:- thread_local installing/1.
% The stream, caches and native supervisor outlive the caller's transaction.
:- '$notransact'((opening/1, mounted/5, deferred/5, postings/2, resident/4, idle_page/1, retired/3)).
:- '$notransact'(installing/1).

% A saved state must not refer to the stream or the private page modules.
:- initialization(materialize_mounts, prepare_state).

materialize_mounts :-
    forall(mounted(M, _, _, lazy(_,_), _), materialize(M)).

mount(File, In, Directory, Context, M) :-
    (   ground(Directory), acyclic_term(Directory),
        Directory = directory(M, Regions), atom(M),
        Regions = [_|_], is_list(Regions),
        current_prolog_flag(max_procedure_arity, MaxArity),
        maplist(check_region(MaxArity), Regions, PIs),
        sort(PIs, Unique), same_length(PIs, Unique)
    ->  true
    ;   throw(error(qlf_format_error(File, 'Invalid predicate directory'), _))
    ),
    open_limit(In, Limit),
    setup_call_cleanup(
        with_mutex('$qlf_mounts', reserve(M, Limit, Ticket)),
        (   Ticket = reserved(_)
        ->  attach(M, File, In, Context, Regions, Source)
        ;   (   Ticket == limit
            ->  with_mutex('$qlf_limit_warning', print_message(warning, qlf(open_limit)))
            ;   true
            ),
            '$qlf_load'(Context:In, M)
        ),
        ( Ticket = reserved(Ref) -> with_mutex('$qlf_mounts', erase(Ref)) ; true )),
    % The regular reader already ran initialization if it skipped the
    % module or loaded every definition eagerly. Otherwise it is only
    % safe to call user code now, after releasing all the mount locks.
    (   nonvar(Source)
    ->  setup_call_cleanup(
            system:'$set_source_module'(Old, M),
            system:'$run_initialization'(Source, []),
            '$set_source_module'(Old))
    ;   true
    ).

% Reserve at least half the descriptors for other users. Even with few
% mounts, a high descriptor suggests little room for nested imports.
open_limit(In, Limit) :-
    (   '$qlf_file_limit'(Soft)
    ->  (   stream_property(In, file_no(Fd)),
            Fd >= Soft-min(32, Soft//4)
        ->  Limit = 0
        ;   Limit is Soft//2
        )
    ;   Limit = 64
    ).

% Only admission is global. A reservation survives until the new mount is
% visible, so concurrent admissions cannot both take the last slot. Do not
% hold the registry lock across imports that may wait for another loader.
reserve(M, _, conflict) :-
    ( mounted(M, _, _, _, _) ; opening(M) ),
    !.
reserve(M, Limit, Ticket) :-
    current_prolog_flag(qlf_max_open_files, Max),
    aggregate_all(count, mounted(_, _, _, lazy(_,_), _), Active),
    aggregate_all(count, opening(_), Opening),
    (   Active+Opening < min(Max, Limit)
    ->  assertz(opening(M), Ref),
        Ticket = reserved(Ref)
    ;   Ticket = limit
    ).

% Validate the directory grammar here. The native reader checks byte
% and symbol boundaries against the open stream.
check_region(MaxArity, region(PI,Kind,span(At,XR,N),End,Next,Plan), PI) :-
    PI = Name/Arity, atom(Name), integer(Arity), between(0, MaxArity, Arity),
    memberchk(Kind, [static, 'dynamic']),
    maplist(integer, [At,XR,N,End,Next]),
    At > 0, At < End, XR >= 0, XR =< Next, N > 0,
    (   Plan == predicate
    ->  true
    ;   Plan = pages(Cols, Count, Data),
        Cols = [_|_], is_list(Cols),
        sort(Cols, Distinct), same_length(Cols, Distinct),
        string(Data), string_length(Data, Bytes), Bytes > 0,
        integer(Count), between(1, N, Count),
        forall(member(I, Cols), (integer(I), between(1, Arity, I)))
    ).

% Stage the policies before changing the first definition. The native
% reader decides under the predicate lock, before each skip, whether an
% existing definition needs ordinary reconsult. Calls that see a new
% supervisor wait here until the whole generation is ready.
attach(M, File, In, Context, Regions, Source) :-
    aggregate_all(sum(N), member(region(_,_,_,_,_,pages(_,N,_)), Regions), Total),
    current_prolog_flag(qlf_page_cache_bytes, Bytes),
    new_lock(IO),
    maplist(region_lock(IO), Regions, Locks),
    exclude(==(IO), Locks, PageLocks),
    locked_pages(PageLocks, IO,
        setup_call_catcher_cleanup(
            true,
            once(( maplist(guard(M, Bytes, Total), Regions, Locks),
                   '$qlf_mount'(Context:In, M, Regions, Eager)
                 )),
            Exit,
            (   Exit == exit
            ->  finish_mount(M, File, lazy(In, IO), Eager, Source)
            ;   abandon(M)
            ))).

region_lock(IO, region(_,_,_,_,_,predicate), IO) :- !.
region_lock(_, _, Lock) :- new_lock(Lock).

finish_mount(M, File, State, Eager, Source) :-
    maplist(discard_policy(M), Eager),
    (   deferred(M, _, _, _, _)
    ->  module_property(M, file(Source)),
        aggregate_all(sum(N), deferred(M, _, _, pages(_,N), _), Pages),
        assertz(mounted(M, File, Source, State, Pages))
    ;   true
    ).

% A failed read can precede even the first predicate header.
abandon(M) :-
    forall(deferred(M, PI, _, _, _),
           ( ignore('$qlf_defer'(M:PI, complete)), discard_policy(M, PI) )),
    retractall(mounted(M, _, _, _, _)).

:- if(current_predicate(mutex_create/1)).
new_lock(Lock) :- mutex_create(Lock).
:- else.
% with_mutex/2 is a no-op without threads. We still need a cache identity.
new_lock(Lock) :- gensym(qlf_lock_, Lock).
:- endif.

% S_VIRGIN sees the flag only after its policy is available.  No wrapper
% predicate is created in the user's module.  Each page cache has a
% separate lock and a proportional share of the mount's byte budget.
guard(M, Bytes, Total, region(PI, _, Span, End, Next, Strategy), Lock) :-
    (   Strategy = pages(Cols, Count, Data)
    ->  Limit is max(0, Bytes)*Count//Total,
        assertz(deferred(M, PI, Span, pages(Cols, Count), Lock)),
        assertz(postings(Lock, packed(Data, End, Next, Limit)))
    ;   assertz(deferred(M, PI, Span, predicate, Lock))
    ).

owns_stream(In) :-
    mounted(_, _, _, lazy(In, _), _).

% Keep the physical source accounting used by unload/reconsult separate
% from the count observed through source_file_property/2.
source_clauses(Source, Total) :-
    mounted(M, _, Source, lazy(_,IO), _),
    with_mutex(IO,
        ( '$source_file_property'(Source, number_of_clauses, Loaded),
          aggregate_all(sum(N), deferred(M, _, span(_,_,N), _, _), Cold),
          Total is Loaded+Cold
        )).

mounted_source(Spec, Source) :-
    mounted(_, File, Source, _, _),
    (   Spec == File
    ;   absolute_file_name(Spec, File, [file_errors(fail)])
    ),
    !.

% Reconsult must leave the previous clauses available if opening or
% validating the replacement fails. Finish them from the pinned stream
% before handing the old definition to the normal reconsult machinery.
prepare_reload(Path) :-
    detach(Path, reload).

detach(Path) :-
    detach(Path, unload).

detach(Path, Reason) :-
    (   mounted(M, File, Source, _, _),
        ( Path == File ; Path == Source )
    ->  check_installing(M),
        with_mutex('$qlf_mounts', detach_module(M, Reason))
    ;   true
    ).

% All definitions here still belong to the old generation. Finish each
% independently so a cached lookup need not wait while unrelated ranges
% are decoded. A failed promotion leaves the other definitions usable.
% Only the final handoff needs to wait for the last stream user.
detach_module(M, reload) :-
    (   mounted(M, _, _, lazy(_,IO), _)
    ->  forall(deferred(M, PI, _, _, _), '$qlf_materialize'(M, PI)),
        with_mutex(IO, forget(M))
    ;   forget(M)
    ).
detach_module(M, unload) :-
    locked_module(M, _, unload_mount(M)).

% Take page locks in directory order, then the stream lock, never the
% reverse. Ordinary keyed hits need just one lock and no stream access.
locked_module(M, IO, Goal) :-
    (   mounted(M, _, _, lazy(_,IO), _)
    ->  findall(Lock, deferred(M, _, _, pages(_,_), Lock), Locks),
        locked_pages(Locks, IO, Goal)
    ;   IO = native,
        call(Goal)
    ).

locked_pages([], IO, Goal) :-
    with_mutex(IO, Goal).
locked_pages([H|T], IO, Goal) :-
    with_mutex(H, locked_pages(T, IO, Goal)).

unload_mount(M) :-
    (   active_reader(M)
    ->  throw(error(permission_error(unload, active_module, M), _))
    ;   mounted(M, _, _, State, _)
    ->  forget(M),
        ( State = lazy(In, _) -> close(In) ; true )
    ;   true
    ).

forget(M) :-
    forall(deferred(M, PI, _, _, _), remove_guard(M, PI)),
    retractall(mounted(M, _, _, _, _)).

                 /*******************************
                 *          EXECUTION           *
                 *******************************/

% The VM hands a paged call here. A scan, reflection or modification
% uses the same promotion barrier as an ordinary deferred rule.
'$qlf_dispatch'(M:Head) :-
    functor(Head, Name, Arity),
    PI = Name/Arity,
    (   deferred(M, PI, Span, pages(Cols,Count), Lock),
        key(Cols, Head, Key)
    ->  setup_call_cleanup(
            with_mutex(Lock, targets(M, PI, Lock, Span, Count, Key, Modules, Lease)),
            ( member(Module, Modules), call(Module:Head) ),
            with_mutex(Lock, unpin(M, Lock, Lease)))
    ;   '$qlf_materialize'(M, PI),
        call(M:Head)
    ).

'$qlf_materialize'(M, PI) :-
    check_installing(M),
    (   deferred(M, PI, _, _, Lock)
    ->  with_mutex(Lock, promote_one(M, PI, Lock))
    ;   true
    ).

promote_one(M, PI, Lock) :-
    (   deferred(M, PI, _, _, Lock),
        mounted(M, _, _, lazy(_,IO), _)
    ->  with_mutex(IO, promote(M, PI, IO))
    ;   true
    ).

targets(M, PI, Lock, Span, Count, Key, Modules, Lease) :-
    page_index(M, Lock, Span, Count, Index),
    !,
    get_time(Start),
    trie_lookup(Index, Key, Spans),
    (   \+ length(Spans, Count),
        maplist(ensure_page(M, PI, Lock, Index, Spans), Spans, Cached),
        within_budget(Index, Span, Start)
    ->  Modules = Cached,
        Lease = Index,
        trie_lookup(Index, readers, N),
        N1 is N+1,
        trie_update(Index, readers, N1)
    ;   promote_one(M, PI, Lock),
        Modules = [M], Lease = native
    ).
targets(M, _, _, _, _, _, [M], native). % promoted while waiting for the lock

% Charge measured dispatch and page fault time, never time spent in
% the caller or in downstream goals. Estimate a full decode using this
% predicate's observed cost per row. No machine-specific conversion
% between dispatches and serialized bytes is needed.
within_budget(Index, span(_,_,Rows), Start) :-
    get_time(End),
    trie_lookup(Index, work, Previous),
    trie_lookup(Index, decoded, decoded(N, Seconds)),
    % Do not interpret a clock step or a scheduling pause as evidence
    % that a single lookup cost more than all the pages read so far.
    Spent is Previous+min(Seconds,max(0,End-Start)),
    Spent*N < Seconds*Rows,
    trie_update(Index, work, Spent).

% Publish only a complete index. Missing keys fail without any I/O.
page_index(_, Lock, _, _, Index) :-
    postings(Lock, ready(Index)),
    !.
page_index(M, Lock, Span, Count, Index) :-
    postings(Lock, packed(Data, End, Next, Limit)),
    (   fast_term_serialized(Pages, Data),
        length(Pages, Count),
        Span = span(At, XR, Rows),
        Pages = [page(At,XR,_,_)|_],
        valid_pages(Pages, At, XR, End, Next, Rows)
    ->  true
    ;   throw(error(qlf_format_error(M, 'Invalid page index'), _))
    ),
    reverse(Pages, Reverse),
    setup_call_catcher_cleanup(
        trie_new(Index),
        ( maplist(index_page(Index), Reverse),
          trie_insert(Index, readers, 0),
          trie_insert(Index, work, 0),
          trie_insert(Index, decoded, decoded(0,0)),
          trie_insert(Index, bytes, 0),
          trie_insert(Index, limit, Limit),
          assertz(postings(Lock, ready(Index)))
        ), Exit,
        ( Exit == exit -> true ; trie_destroy(Index) )),
    retractall(postings(Lock, packed(_,_,_,_))).

valid_pages([], _, _, _, _, 0).
valid_pages([page(At,XR,N,Keys)|T], Min, Base, End, Next, Rows) :-
    integer(At), At >= Min, At < End,
    integer(XR), XR >= Base, XR =< Next,
    integer(N), between(1,1024,N), N =< Rows,
    Keys = [_|_], is_list(Keys), ground(Keys),
    Rest is Rows-N, After is At+1,
    valid_pages(T, After, XR, End, Next, Rest).

index_page(Index, page(At, XR, N, Keys)) :-
    Span = span(At, XR, N),
    forall(member(Key, Keys),
           ( ( trie_lookup(Index, Key, Old) -> true ; Old = [] ),
             trie_update(Index, Key, [Span|Old])
           )).

% A choice point can outlive a promotion. Pin its pages without adding
% and erasing a dynamic clause (and changing the generation) on every hit.
active_reader(M) :-
    retired(M, _, _).
active_reader(M) :-
    deferred(M, _, _, pages(_,_), Lock),
    postings(Lock, ready(Index)),
    \+ trie_lookup(Index, readers, 0).

unpin(_, _, native) :- !.
unpin(M, Lock, Index) :-
    trie_lookup(Index, readers, N),
    N1 is N-1,
    (   N1 == 0, retired(M, Lock, Index)
    ->  retract(retired(M, Lock, Index)),
        drop_pages(Lock, Index)
    ;   trie_update(Index, readers, N1)
    ).

ensure_page(_, _, Lock, _, _, span(At,_,_), Private) :-
    resident(Lock, At, Private, _),
    !.
ensure_page(M, PI, Lock, Index, Wanted, Span, Private) :-
    mounted(M, _, _, lazy(In, IO), _),
    Span = span(At, _, Rows),
    setup_call_catcher_cleanup(
        new_page(Private),
        ( dynamic(Private:PI),
          '$notransact'(Private:PI),
          with_mutex(IO,
                     ( get_time(T0),
                       '$qlf_load_page'(In, M, Private:PI, Span),
                       get_time(T1)
                     )),
          % size/1 also counts erased clauses from a previous use of a
          % slot until the next clause GC. Charge just the live program.
          module_property(Private, program_size(Bytes)),
          reserve_space(Lock, Index, Wanted, Bytes),
          trie_lookup(Index, decoded, decoded(OldN,OldTime)),
          N is OldN+Rows, Time is OldTime+max(0.000001,T1-T0),
          trie_update(Index, decoded, decoded(N,Time)),
          assertz(resident(Lock, At, Private, Bytes))
        ), Result,
        ( Result == exit -> true ; release_page(Private) )).

% With the default gc_code(clause), destroying a temporary module
% abolishes its predicates but retains the module itself. Reuse those
% empty slots, never a page still pinned by a choice point. Taking the
% first solution of retract/1 gives concurrent allocators distinct slots.
new_page(Private) :-
    (   retract(idle_page(Private))
    ->  true
    ;   repeat,
        gensym(qlf_page_, Private),
        \+ current_module(Private),
        !
    ),
    set_module(Private:class(temporary)).

release_page(Private) :-
    '$destroy_module'(Private),
    (   current_prolog_flag(gc_code, module)
    ->  true
    ;   asserta(idle_page(Private))
    ).

% Evict the oldest unneeded page. If a choice point still pins the
% cache, or a single request exceeds the budget, use native execution.
reserve_space(Lock, Index, Wanted, Bytes) :-
    trie_lookup(Index, bytes, Used),
    trie_lookup(Index, limit, Limit),
    New is Used+Bytes,
    (   New =< Limit
    ->  trie_update(Index, bytes, New)
    ;   trie_lookup(Index, readers, 0),
        once((resident(Lock, At, Private, Size), \+ memberchk(span(At,_,_), Wanted))),
        once(retract(resident(Lock, At, Private, Size))),
        release_page(Private),
        Left is Used-Size,
        trie_update(Index, bytes, Left),
        reserve_space(Lock, Index, Wanted, Bytes)
    ).

materialize(M) :-
    check_installing(M),
    locked_module(M, IO, promote(M, _, IO)).

% A recursive mutex does not stop a callback on the installing thread
% from trying to publish the same clauses again.
check_installing(M) :-
    (   installing(M)
    ->  throw(error(permission_error(materialize, active_module, M), _))
    ;   true
    ).

% A reload can win the race between selecting and acquiring a lock.
% Never install a replacement generation under the old stream's lock.
% A module-wide promotion installs every range before publishing any.
promote(M, Which, IO) :-
    mounted(M, _, _, lazy(In, IO), _),
    findall(Which-Span, deferred(M, Which, Span, _, _), Ranges),
    Ranges \== [],
    !,
    check_installing(M),
    aggregate_all(sum(N), member(_-span(_,_,N), Ranges), Count),
    setup_call_catcher_cleanup(
        asserta(installing(M), Ref),
        once(maplist(install_range(M, In), Ranges)),
        Result,
        call_cleanup(
            (   Result == exit
            ->  publish(M, Ranges, Count)
            ;   rollback(M, Ranges)
            ),
            erase(Ref))).
promote(_, _, _).

publish(M, Ranges, Count) :-
    mounted(M, File, Source, lazy(In, IO), Total),
    catch(( '$qlf_commit_ranges'(In, M, Count)
          -> true
          ;  throw(error(qlf_format_error(File, 'Unpublished QLF range'), _))
          ), E, (rollback(M, Ranges), throw(E))),
    forall(member(PI-_, Ranges), remove_guard(M, PI)),
    (   deferred(M, _, _, _, _)
    ->  true
    ;   % A concurrent reconsult must always find the owner, and the
        % boot loader must not close a stream we are still releasing.
        assertz(mounted(M, File, Source, native, Total)),
        call_cleanup(close(In),
                     retractall(mounted(M, _, _, lazy(_,IO), _)))
    ).

rollback(M, Ranges) :-
    forall(member(PI-_, Ranges), '$qlf_defer'(M:PI, rollback)).

% A single sequential decode also works after eviction, while choice
% points in the old private modules continue to see their original rows.
install_range(M, In, PI-Span) :-
    '$qlf_load_page'(In, M, M:PI, Span).

remove_guard(M, PI) :-
    '$qlf_defer'(M:PI, complete),
    discard_policy(M, PI).

discard_policy(M, PI) :-
    retract(deferred(M, PI, _, Plan, Lock)),
    (   Plan = pages(_,_)
    ->  (   retract(postings(Lock, ready(Index)))
        ->  retire_pages(M, Lock, Index)
        ;   retractall(postings(Lock, _))
        )
    ;   true
    ).

retire_pages(M, Lock, Index) :-
    (   trie_lookup(Index, readers, 0)
    ->  drop_pages(Lock, Index)
    ;   assertz(retired(M, Lock, Index))
    ).

drop_pages(Lock, Index) :-
    trie_destroy(Index),
    forall(retract(resident(Lock, _, Private, _)), release_page(Private)).

%!  qlf_statistics(+Module, -Stats) is semidet.
%
%   Report the QLF file and loading mode. Fail for an ordinary eager
%   load. `predicates` lists whole definitions awaiting their first
%   call; `indexed` lists remaining page indexes. Page counts exclude
%   whole definitions and include pages already promoted to native
%   clauses. `cached_bytes` includes pages pinned by active calls.

qlf_statistics(M, Stats) :-
    locked_module(M, _, stats(M, Stats)).

stats(M, Stats) :-
    mounted(M, File, _, State, Pages),
    ( State == native -> Mode = eager ; Mode = lazy ),
    aggregate_all(sum(N), deferred(M, _, _, pages(_,N), _), Pending),
    aggregate_all(count+sum(B), (deferred(M, _, _, pages(_,_), Lock),
                                 resident(Lock, _, _, B)), Cached+Live),
    aggregate_all(sum(B), (retired(M, Lock, _),
                           resident(Lock, _, _, B)), Pinned),
    Bytes is Live+Pinned,
    Loaded is Pages-Pending+Cached,
    findall(PI, deferred(M, PI, _, predicate, _), Predicates),
    findall(PI-Cols, deferred(M, PI, _, pages(Cols,_), _), Indexes),
    Stats = qlf{file:File, mode:Mode, indexed:Indexes,
                predicates:Predicates, pages:Pages, loaded_pages:Loaded,
                cached_bytes:Bytes}.
