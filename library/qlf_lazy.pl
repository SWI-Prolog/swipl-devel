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

/** <module> Demand loading for QLF predicates

Use qcompile/2 with directory(true) to request a directory, then
load_files/2 with loading(lazy) to use it. Both options are independent.

Keep the ordinary clause stream. Group consecutive marks into
single-source predicates that the reader can load independently.
*/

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
region(M, PI, Marks, Buffer, region(PI, Kind, span(Start,XR,Count), End, Next, predicate)) :-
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
    ( predicate_property(M:H, dynamic) -> Kind = 'dynamic' ; Kind = static ).

% Do not skip an intervening rule, predicate or directive, even if the
% surrounding runs of the same predicate both end on page boundaries.
contiguous([_]).
contiguous([mark(_,_,_,End,Next,_,_),Mark|Rest]) :-
    Mark = mark(_,End,Next,_,_,_,_),
    contiguous([Mark|Rest]).

                 /*******************************
                 *       FILE GENERATIONS       *
                 *******************************/

:- create_prolog_flag(qlf_max_open_files, 128,
                      [type(integer), keep(true)]).
:- dynamic
    opening/1,                          % Module with a reserved stream
    mounted/4,                          % Module, QLF, Source, State
    deferred/4.                         % Module, PI, Span, Mutex
:- volatile opening/1, mounted/4, deferred/4.
:- thread_local installing/1.
% The stream and native supervisor outlive the caller's transaction.
:- '$notransact'((opening/1, mounted/4, deferred/4)).
:- '$notransact'(installing/1).

% A saved state must not refer to a stream in the creating process.
:- initialization(materialize_mounts, prepare_state).

materialize_mounts :-
    forall(mounted(M, _, _, lazy(_,_)), materialize(M)).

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
    ( mounted(M, _, _, _) ; opening(M) ),
    !.
reserve(M, Limit, Ticket) :-
    current_prolog_flag(qlf_max_open_files, Max),
    aggregate_all(count, mounted(_, _, _, lazy(_,_)), Active),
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
    new_lock(IO),
    with_mutex(IO,
        setup_call_catcher_cleanup(
            true,
            once(( maplist(guard(M, IO), Regions),
                   '$qlf_mount'(Context:In, M, Regions, Eager)
                 )),
            Exit,
            (   Exit == exit
            ->  finish_mount(M, File, lazy(In, IO), Eager, Source)
            ;   abandon(M)
            ))).

finish_mount(M, File, State, Eager, Source) :-
    maplist(discard_policy(M), Eager),
    (   deferred(M, _, _, _)
    ->  module_property(M, file(Source)),
        assertz(mounted(M, File, Source, State))
    ;   true
    ).

% A failed read can precede even the first predicate header.
abandon(M) :-
    forall(deferred(M, PI, _, _),
           ( ignore('$qlf_defer'(M:PI, complete)), discard_policy(M, PI) )),
    retractall(mounted(M, _, _, _)).

:- if(current_predicate(mutex_create/1)).
new_lock(Lock) :- mutex_create(Lock).
:- else.
% with_mutex/2 is a no-op without threads.
new_lock(Lock) :- gensym(qlf_lock_, Lock).
:- endif.

guard(M, IO, region(PI, _, Span, _, _, _)) :-
    assertz(deferred(M, PI, Span, IO)).

owns_stream(In) :-
    mounted(_, _, _, lazy(In, _)).

% Keep the physical source accounting used by unload/reconsult separate
% from the count observed through source_file_property/2.
source_clauses(Source, Total) :-
    mounted(M, _, Source, lazy(_,IO)),
    with_mutex(IO,
        ( '$source_file_property'(Source, number_of_clauses, Loaded),
          aggregate_all(sum(N), deferred(M, _, span(_,_,N), _), Cold),
          Total is Loaded+Cold
        )).

mounted_source(Spec, Source) :-
    mounted(_, File, Source, _),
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
    (   mounted(M, File, Source, _),
        ( Path == File ; Path == Source )
    ->  check_installing(M),
        with_mutex('$qlf_mounts', detach_module(M, Reason))
    ;   true
    ).

% Complete the original definition before handing it to reconsult.
detach_module(M, reload) :-
    (   mounted(M, _, _, lazy(_,IO))
    ->  forall(deferred(M, PI, _, _), '$qlf_materialize'(M, PI)),
        with_mutex(IO, forget(M))
    ;   forget(M)
    ).
detach_module(M, unload) :-
    locked_module(M, _, unload_mount(M)).

locked_module(M, IO, Goal) :-
    (   mounted(M, _, _, lazy(_,IO))
    ->  with_mutex(IO, Goal)
    ;   IO = native,
        call(Goal)
    ).

unload_mount(M) :-
    (   mounted(M, _, _, State)
    ->  forget(M),
        ( State = lazy(In, _) -> close(In) ; true )
    ;   true
    ).

forget(M) :-
    forall(deferred(M, PI, _, _), remove_guard(M, PI)),
    retractall(mounted(M, _, _, _)).

                 /*******************************
                 *          EXECUTION           *
                 *******************************/

'$qlf_materialize'(M, PI) :-
    check_installing(M),
    (   deferred(M, PI, _, IO)
    ->  with_mutex(IO, promote(M, PI, IO))
    ;   true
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
    mounted(M, _, _, lazy(In, IO)),
    findall(Which-Span, deferred(M, Which, Span, _), Ranges),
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
    mounted(M, File, Source, lazy(In, IO)),
    catch(( '$qlf_commit_ranges'(In, M, Count)
          -> true
          ;  throw(error(qlf_format_error(File, 'Unpublished QLF range'), _))
          ), E, (rollback(M, Ranges), throw(E))),
    forall(member(PI-_, Ranges), remove_guard(M, PI)),
    (   deferred(M, _, _, _)
    ->  true
    ;   % A concurrent reconsult must always find the owner, and the
        % boot loader must not close a stream we are still releasing.
        assertz(mounted(M, File, Source, native)),
        call_cleanup(close(In),
                     retractall(mounted(M, _, _, lazy(_,IO))))
    ).

rollback(M, Ranges) :-
    forall(member(PI-_, Ranges), '$qlf_defer'(M:PI, rollback)).

install_range(M, In, PI-Span) :-
    '$qlf_load_page'(In, M, M:PI, Span).

remove_guard(M, PI) :-
    '$qlf_defer'(M:PI, complete),
    discard_policy(M, PI).

discard_policy(M, PI) :-
    retract(deferred(M, PI, _, _)).

%!  qlf_statistics(+Module, -Stats) is semidet.
%
%   Report the QLF file, the loading mode and the predicates still
%   waiting for their first call. Fail for an ordinary eager load.

qlf_statistics(M, Stats) :-
    locked_module(M, _, stats(M, Stats)).

stats(M, Stats) :-
    mounted(M, File, _, State),
    ( State == native -> Mode = eager ; Mode = lazy ),
    findall(PI, deferred(M, PI, _, _), Predicates),
    Stats = qlf{file:File, mode:Mode, predicates:Predicates}.
