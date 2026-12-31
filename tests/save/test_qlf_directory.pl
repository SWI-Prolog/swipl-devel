/* Wire format tests.  All images are disposable copies of a small
   qcompile/2 fixture.  No prebuilt, VM-specific QLF is required. */

:- module(test_qlf_directory, [test_qlf_directory/0]).
:- use_module(library(plunit)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(predicate_options), [current_predicate_option/3]).
:- use_module(library(readutil)).
:- use_module(library(qlf_lazy), [qlf_statistics/2]).

test_qlf_directory :-
    run_tests(qlf_directory).

source_fixture(Pl, F) :-
    tmp_file(qld, Base),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, F),
    setup_call_cleanup(open(Pl, write, S), source(S), close(S)).

fixture(Pl, F, Image) :-
    source_fixture(Pl, F),
    qcompile(Pl, [directory(true),imports([])]),
    unload_file(Pl),
    read_image(F, Image).

source(S) :-
    format(S, ':- module(qld_example, [late/2, tail/1]).~n', []),
    format(S, 'pad("~*c").~n', [4096,0'x]),
    forall(between(1,96,I),
           format(S, 'late(~d, payload(shared_atom,~d)).~n', [I,I])),
    % Forces a backwards XR fetch into the deferred late/2.
    format(S, 'tail(payload(shared_atom,0)).~n', []).

cleanup(Pl, F) :-
    unload_file(Pl),
    forall(member(Path, [Pl,F]), catch(delete_file(Path), _, true)).

% Independent encoders for the fixed-width big-endian fields, and for
% the low-seven-bits-first, high-bit-on-last-byte XR deltas.
be(N, Value, Bytes) :-
    length(Bytes, N),
    (   nonvar(Value)
    ->  be_bytes(Bytes, N, Value)
    ;   foldl(add_byte, Bytes, 0, Value)
    ).

be_bytes([], _, _).
be_bytes([B|Bs], N, V) :-
    M is N-1,
    B is (V >> (M*8)) /\ 255,
    be_bytes(Bs, M, V).

add_byte(B, V, W) :- W is (V << 8) + B.

packed(Value) -->
    { nonvar(Value) }, !,
    (   { Value < 128 }
    ->  { Last is Value+128 }, [Last]
    ;   { Byte is Value /\ 127, More is Value >> 7 }, [Byte], packed(More)
    ).
packed(Value) -->
    [Byte],
    (   { Byte >= 128 }
    ->  { Value is Byte-128 }
    ;   packed(More), { Value is (More << 7) + Byte }
    ).

deltas(0, _, []) --> !.
deltas(N, Prev, [Pos|Rest]) -->
    { M is N-1, (nonvar(Pos) -> D is Pos-Prev ; true) },
    packed(D),
    { D > 0, Pos is Prev+D },
    deltas(M, Pos, Rest).

checksum(Bytes, Hash) :-
    foldl(fnv, Bytes, 0xcbf29ce484222325, Value),
    be(8, Value, Hash).

fnv(B, H, N) :- N is ((B xor H)*0x100000001b3) /\ 0xffffffffffffffff.

split(N, Bytes, Prefix, Rest) :-
    length(Prefix, N),
    append(Prefix, Rest, Bytes).

read_image(F, image(VM, ABI, XRs, Dir, Marks)) :-
    read_file_to_codes(F, Bytes, [type(binary)]),
    length(Bytes, Size),
    Last is Size-4,
    split(Last, Bytes, _, M),
    be(4, Count, M),
    Footer is Last-4*Count-20,
    split(Footer, Bytes, Before, After),
    split(8, After, Hash, Tail),
    split(8, Tail, Offset, [0'Q,0'L,0'D,0'1|Marks]),
    be(8, Start, Offset),
    split(Start, Before, VM, Body),
    ( current_prolog_flag(bounded, false) -> checksum(Body, Hash) ; true ),
    split(4, Body, ABI, Rest),
    split(4, Rest, NBytes, Encoded),
    be(4, N, NBytes),
    phrase(deltas(N, 0, XRs), Encoded, Record),
    string_codes(Data, Record),
    fast_term_serialized(Dir, Data).

write_bytes(File, Bytes) :-
    setup_call_cleanup(open(File, write, S, [type(binary)]),
                       maplist(put_byte(S), Bytes), close(S)).

trailer(Start, ABI, XRs, Directory, Marks, Bytes) :-
    length(XRs, Count),
    phrase(deltas(Count, 0, XRs), Refs),
    trailer(Start, ABI, Count, Refs, Directory, Marks, Bytes).

trailer(Start, ABI, Count, Refs, Directory, Marks, Bytes) :-
    be(4, Count, Header),
    fast_term_serialized(Directory, Record), string_codes(Record, Data),
    append([ABI,Header,Refs,Data], Body),
    checksum(Body, Hash),
    be(8, Start, Pointer),
    append([Body,Hash,Pointer,[0'Q,0'L,0'D,0'1],Marks], Bytes).

% Reproduce a directory made by a writer that also indexed the caller's
% import after the root X. The import defines an XR_PRED and XR_MODULE
% and refers to the first exported functor (#3) and module name (#1).
import_tail(F, image(VM,ABI,XRs,Dir,Marks), Tag) :-
    length(VM, Size),
    Proc is Size+1, Module is Size+4,
    append(XRs, [Proc,Module], More),
    Tail = [Tag,5,0,131,10,0,129,130],
    Start is Size+8,
    trailer(Start, ABI, More, Dir, Marks, End),
    append([VM,Tail,End], Bytes),
    write_bytes(F, Bytes).

% Recompute the checksum so malformed terms exercise directory validation.
write_image(F, image(VM, ABI, XRs, Dir, Marks)) :-
    length(VM, Start),
    trailer(Start, ABI, XRs, Dir, Marks, Footer),
    append(VM, Footer, File),
    write_bytes(F, File).

probe(F, Directory) :-
    setup_call_cleanup(
        open(F, read, S, [type(binary)]),
        ( '$qlf_directory'(S, Directory),
          seek(S, 0, current, 0)
        ),
        close(S)).

% Give the first predicate a large but valid byte string using a sparse
% hole. The later predicate, an XR fetched by tail/1, and the entire
% directory now lie beyond 2 or 4 GiB. Never materialize the padding predicate.
sparse_image(Bits, F, image(VM, ABI, XRs, directory(M,[Pad,Late]), Marks)) :-
    Pad = region(P,K,Span,End,X,predicate),
    Late = region(L,K2,span(A,XR,N),B,Y,predicate),
    once(append(Before, [2,192,0'B,0'x,0'x,0'x|After], VM)), % zigzag(4097)
    Gap is 1<<Bits,
    Encoded is 2*(4097+Gap),
    phrase(packed(Encoded), Len),
    length(Len, LenSize),
    Shift is Gap+LenSize-2,
    length(Before, Pos),
    maplist(shift_pos(Pos, Shift), XRs, NewXRs),
    E1 is End+Shift, A1 is A+Shift, B1 is B+Shift,
    Dir = directory(M,[region(P,K,Span,E1,X,predicate),
                       region(L,K2,span(A1,XR,N),B1,Y,predicate)]),
    length(VM, OldStart),
    DepAt is OldStart+Shift,
    late_dependency(Bits, DepAt, Marks, Dep, NewMarks),
    length(Dep, DepSize),
    Start is DepAt+DepSize,
    trailer(Start, ABI, NewXRs, Dir, NewMarks, Footer),
    append([Before,Len,[0'B]], First),
    append([[0'x,0'x,0'x],After,Dep,Footer], Last),
    Resume is Pos+LenSize+1+Gap,
    setup_call_cleanup(open(F, write, S, [type(binary)]),
                       ( maplist(put_byte(S), First),
                         seek(S, Resume, bof, Resume),
                         maplist(put_byte(S), Last)
                       ), close(S)).

% Exercise the high bit of an ordinary four-byte mark at 2 GiB. At
% 4 GiB only the source mark in the original header is representable.
late_dependency(32, _, Marks, [], Marks).
late_dependency(31, At, Marks, Dep, NewMarks) :-
    string_codes("/tmp/qld-dependency.pl", Name),
    length(Name, NameSize),
    Tag is 128+2*NameSize,
    append([[0'D,Tag],Name,[128]], Dep),
    be(4, At, NewMark),
    length(Marks, Size),
    Bytes is Size-4,
    split(Bytes, Marks, Existing, _),
    Count is Size//4,
    be(4, Count, NewCount),
    append([Existing,NewMark,NewCount], NewMarks).

shift_pos(Bound, Delta, Old, New) :-
    ( Old > Bound -> New is Old+Delta ; New = Old ).

bad_regions(duplicate, P, R, [P,R,R]).
bad_regions(unordered, P, R, [R,P]).
bad_regions(unknown_plan, P, region(I,K,S,E,X,_), [P,region(I,K,S,E,X,other)]).
bad_regions(bad_column, P, region(I,K,S,E,X,_), [P,region(I,K,S,E,X,pages([3],1,"x"))]).
bad_regions(invalid_xr, P, region(I,K,span(A,XR,N),E,X,_),
            [P,region(I,K,span(A,Wrong,N),E,X,predicate)]) :-
    Wrong is XR-1.
bad_regions(nonground, P, region(I,K,S,E,_,Plan), [P,region(I,K,S,E,_,Plan)]).

:- begin_tests(qlf_directory).

test(compiler_option) :-
    once(current_predicate_option(qcompile/2, 2, directory(true))),
    \+ current_predicate_option(load_files/2, 2, directory(_)).

test(default, [setup(source_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    qcompile(Pl),
    unload_file(Pl),
    \+ probe(F, _),
    '$qlf_sources'(F, [source(Pl,_)|_]),
    \+ '$qlf_out_of_date'(Pl, F, _),
    load_files(F, [imports([])]),
    qld_example:late(96,payload(shared_atom,96)).

test(auto, [setup(source_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    file_name_extension(Base, pl, Pl),
    load_files(Base, [qcompile(auto),imports([])]),
    '$qlf_sources'(F, [source(Pl,_)|_]),
    \+ probe(F, _).

test(include, [setup(source_fixture(Pl,F)),cleanup(cleanup(Pl,F))]) :-
    qcompile([Pl], [include(user),directory(true),imports([])]),
    probe(F, directory(qld_example,_)).

test(recompile_without_directory,
     [forall(member(Options, [[],[directory(false)]])),
      setup(fixture(Pl,F,_)),cleanup(cleanup(Pl,F))]) :-
    qcompile(Pl, Options),
    unload_file(Pl),
    \+ probe(F, _),
    '$qlf_sources'(F, [source(Pl,_)|_]).

test(invalid_directory_option,
     [forall(member(Value-Error, [maybe-type_error(boolean,maybe),
                                 _-instantiation_error])),
      setup(fixture(Pl,F,Image)),cleanup(cleanup(Pl,F))]) :-
    catch(qcompile(Pl, [directory(Value)]), E, true),
    nonvar(E), E = error(Error,_),
    \+ source_file(Pl),
    read_image(F, Image).

test(probe, [setup(fixture(Pl,F,image(_,_,_,D,_))),cleanup(cleanup(Pl,F))]) :-
    probe(F, D),
    D = directory(qld_example,[_,region(late/2,static,span(_,_,96),_,_,predicate)]),
    '$qlf_sources'(F, [source(Pl,_)|_]),
    load_files(F, [imports([])]),
    qld_example:late(42,payload(shared_atom,42)).

test(no_trailer, [setup(fixture(Pl,F,image(VM,_,_,_,Marks))),cleanup(cleanup(Pl,F))]) :-
    append(VM, Marks, Plain),
    write_bytes(F, Plain),
    setup_call_cleanup(
        open(F, read, S, [type(binary)]),
        ( \+ '$qlf_directory'(S, _),
          seek(S, 0, current, 0),
          '$qlf_load'(user:S, qld_example)
        ), close(S)),
    qld_example:tail(payload(shared_atom,0)).

test(default_imports, [setup(fixture(Pl,F,image(_,_,XRs,_,_))), cleanup(cleanup(Pl,F))]) :-
    qcompile(Pl, [directory(true)]),
    unload_file(Pl),
    read_image(F, image(_,_,XRs,_,_)),
    load_files(F, [loading(lazy)]),
    qlf_statistics(qld_example, S),
    memberchk(late/2, S.predicates),
    tail(payload(shared_atom,0)),
    late(96,payload(shared_atom,96)).

test(counted_import_tail, [condition(current_prolog_flag(bounded,false)),
                           setup(fixture(Pl,F,Image)),cleanup(cleanup(Pl,F))]) :-
    import_tail(F, Image, 0'I),
    load_files(F, [loading(lazy),imports([])]),
    qlf_statistics(qld_example, S),
    memberchk(late/2, S.predicates),
    qld_example:late(42,payload(shared_atom,42)).

test(non_import_tail, [condition(current_prolog_flag(bounded,false)),
                       setup(fixture(Pl,F,Image)),cleanup(cleanup(Pl,F))]) :-
    import_tail(F, Image, 0'D),
    catch(load_files(F, [loading(lazy),imports([])]), E, true),
    nonvar(E), E = error(qlf_format_error(F,_),_),
    \+ qlf_lazy:opening(qld_example),
    \+ qlf_lazy:deferred(qld_example,_,_,_,_),
    \+ qlf_statistics(qld_example,_),
    \+ current_stream(F,read,_),
    \+ source_file(Pl),
    import_tail(F, Image, 0'I),
    load_files(F, [if(not_loaded),loading(lazy),imports([])]),
    qld_example:late(1,payload(shared_atom,1)).

test(inconsistent_replacement,
     [condition((current_prolog_flag(unix,true), current_prolog_flag(bounded,false))),
      setup(fixture(Pl,F,Image)),cleanup(cleanup(Pl,F))]) :-
    load_files(F, [loading(lazy),imports([])]),
    source_file_property(Pl, number_of_clauses(Count)),
    tmp_file(qld_replacement, Next),
    setup_call_cleanup(true,
                       (import_tail(Next, Image, 0'D), rename_file(Next,F)),
                       catch(delete_file(Next),_,true)),
    catch(load_files(F, [if(true),loading(lazy),imports([])]), E, true),
    nonvar(E), E = error(qlf_format_error(F,_),_),
    \+ qlf_lazy:opening(qld_example),
    \+ current_stream(F, read, _),
    source_file_property(Pl, number_of_clauses(Count)),
    qld_example:pad(Pad), string_length(Pad, 4096),
    predicate_property(qld_example:late(_,_), number_of_clauses(96)),
    qld_example:late(42,payload(shared_atom,42)),
    qld_example:tail(payload(shared_atom,0)).

test(unknown_marker, [forall(member(Suffix, [[0'D,0'0],[0'D,0'2],[0'P,0'3]])),
                      setup(fixture(Pl,F,image(_,_,_,_,Marks))),cleanup(cleanup(Pl,F))]) :-
    length(Marks, N),
    Pos is -N-2,
    setup_call_cleanup(open(F, update, S, [type(binary)]),
                       (seek(S, Pos, eof, _), maplist(put_byte(S), Suffix)), close(S)),
    \+ probe(F, _),
    load_files(F, [loading(lazy),imports([])]),
    \+ qlf_statistics(qld_example, _),
    \+ current_stream(F, read, _),
    predicate_property(qld_example:late(_,_), number_of_clauses(96)).

test(plain, [setup(source_fixture(Pl,F)), cleanup(cleanup(Pl,F))]) :-
    % Requesting lazy reads must not opt the compiler into writing a directory.
    qcompile(Pl, [loading(lazy),imports([])]),
    unload_file(Pl),
    \+ probe(F, _),
    load_files(F, [loading(lazy),imports([])]),
    \+ qlf_statistics(qld_example, _),
    \+ current_stream(F,read,_),
    qld_example:late(1,payload(shared_atom,1)).

test(incompatible_record, [setup(fixture(Pl,F,image(VM,_,_,_,_))),
                           cleanup(cleanup(Pl,F))]) :-
    length(VM, Start),
    setup_call_cleanup(open(F, update, S, [type(binary)]),
                       (seek(S, Start, bof, _), put_byte(S, 255)), close(S)),
    setup_call_cleanup(
        asserta((user:message_hook(qlf(incompatible_directory(F)), warning, _) :-
                    nb_setval(qlf_warned, true)), Ref),
        ( load_files(F, [loading(lazy),imports([])]),
          nb_current(qlf_warned, true)
        ),
        (erase(Ref),nb_delete(qlf_warned))),
    \+ qlf_statistics(qld_example, _),
    qld_example:late(96,payload(shared_atom,96)).

test(checksum, [setup(fixture(Pl,F,image(_,_,_,_,Marks))), cleanup(cleanup(Pl,F))]) :-
    length(Marks, Size),
    Pos is -Size-20,
    setup_call_cleanup(open(F, read, In, [type(binary)]),
                       (seek(In, Pos, eof, _), get_byte(In, B)), close(In)),
    Changed is B xor 1,
    setup_call_cleanup(open(F, update, Out, [type(binary)]),
                       (seek(Out, Pos, eof, _), put_byte(Out, Changed)), close(Out)),
    catch(probe(F, _), E, true),
    nonvar(E), E = error(qlf_format_error(_,_),_),
    % Public loading must propagate the decoder error, close the
    % stream and restore the caller's flags before it retries eagerly.
    current_prolog_flag(optimise, Old),
    ( Old == true -> ChangedFlag = false ; ChangedFlag = true ),
    catch(load_files(F, [loading(lazy),optimise(ChangedFlag),imports([])]), E2, true),
    nonvar(E2), E2 = error(qlf_format_error(F,_),_),
    current_prolog_flag(optimise, Old),
    \+ current_stream(F, read, _),
    \+ qlf_statistics(qld_example, _),
    load_files(F, [loading(eager),imports([])]),
    qld_example:late(1,payload(shared_atom,1)).

test(footer_offset, [setup(fixture(Pl,F,image(_,_,_,_,Marks))), cleanup(cleanup(Pl,F)),
                     error(qlf_format_error(_,_))]) :-
    length(Marks, Size),
    Pos is -Size-12,
    setup_call_cleanup(open(F, update, S, [type(binary)]),
                       (seek(S, Pos, eof, _), put_byte(S, 128)), close(S)),
    probe(F, _).

test(invalid_delta, [condition(current_prolog_flag(bounded,false)),
                     forall(member(Bad,[[128],[1,128],[0,0,0,0,0,0,0,0,0,129]])),
                     setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F)),
                     error(qlf_format_error(_,_))]) :-
    % Keep the checksum valid to reach the packed integer decoder.
    Image = image(VM,ABI,XRs,Dir,Marks),
    length(VM, Start),
    length(XRs, Count),
    phrase(deltas(Count,0,XRs), Refs),
    phrase(packed(_), Refs, Rest),
    append(Bad, Rest, Invalid),
    trailer(Start, ABI, Count, Invalid, Dir, Marks, Footer),
    append(VM, Footer, Bytes),
    write_bytes(F, Bytes),
    probe(F, _).

test(invalid_directory, [condition(current_prolog_flag(bounded,false)),
                         forall(member(Reason,[duplicate,unordered,unknown_plan,
                                               bad_column,invalid_xr,nonground])),
                         setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F))]) :-
    Image = image(VM,ABI,XRs,directory(M,[P,R]),Marks),
    bad_regions(Reason, P, R, Regions),
    write_image(F, image(VM,ABI,XRs,directory(M,Regions),Marks)),
    catch(load_files(F, [loading(lazy),imports([])]), E, true),
    nonvar(E), E = error(qlf_format_error(F,_),_),
    \+ current_stream(F,read,_),
    \+ qlf_lazy:opening(M),
    \+ qlf_statistics(M,_).

test(wrong_span, [setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F)),
                  error(qlf_format_error(_,_))]) :-
    Image = image(_,_,_,directory(M,[_,region(_,_,span(At,XR,N),_,_,_)]),_),
    load_files(F, [loading(lazy),imports([])]),
    once(current_stream(F, read, S)),
    Wrong is XR+1,
    '$qlf_load_page'(S, M, M:late/2, span(At,Wrong,N)).

test(short_count, [condition(current_prolog_flag(bounded,false)),
                   setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F)),
                   error(qlf_format_error(_,_))]) :-
    Image = image(VM,ABI,XRs,directory(M,[P,R]),Marks),
    R = region(PI,K,span(At,XR,N),End,Next,predicate),
    Short is N-1,
    R2 = region(PI,K,span(At,XR,Short),End,Next,predicate),
    write_image(F, image(VM,ABI,XRs,directory(M,[P,R2]),Marks)),
    load_files(F, [loading(lazy),imports([])]),
    materialize_module(M).

test(missing_symbol, [setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F)),
                      error(qlf_format_error(_,_))]) :-
    Image = image(_,_,XRs,directory(_,[_,region(_,_,span(_,XR,_),_,_,_)]),_),
    nth0(XR, XRs, Symbol),
    setup_call_cleanup(open(F, update, S, [type(binary)]),
                       (seek(S, Symbol, bof, _), put_byte(S, 0)), close(S)),
    load_files(F, [loading(lazy),imports([])]).

test(truncated_clause, [forall(member(Part,[header,code])),
                        setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F)),
                        error(qlf_format_error(_,_))]) :-
    Image = image(VM,_,_,directory(_,[_,region(_,_,span(At,_,_),End,_,_)]),_),
    ( Part == header -> Stop is At+1 ; Stop is End-2 ),
    split(Stop, VM, Short, _),
    write_bytes(F, Short),
    setup_call_cleanup(open(F, read, S, [type(binary)]),
                       '$qlf_load'(user:S, _), close(S)).

test(public_truncation, [forall(member(Mode,[default,eager,lazy,list])),
                         setup(fixture(Pl,F,Image)),cleanup(cleanup(Pl,F)),
                         error(qlf_format_error(_,_))]) :-
    Image = image(VM,_,_,directory(_,[_,region(_,_,span(At,_,_),_,_,_)]),_),
    Stop is At+1,
    split(Stop, VM, Short, _),
    write_bytes(F, Short),
    (   Mode == list
    ->  load_files([F], [imports([])])
    ;   Mode == default
    ->  load_files(F, [imports([])])
    ;   load_files(F, [loading(Mode),imports([])])
    ).

test(retry_after_partial_load, [setup(fixture(Pl,F,Image)),cleanup(cleanup(Pl,F))]) :-
    Image = image(VM,_,_,directory(_,[_,region(_,_,span(At,_,_),_,_,_)]),Marks),
    Stop is At+1,
    split(Stop, VM, Short, _),
    write_bytes(F, Short),
    catch(load_files(F, [if(not_loaded),imports([])]), E, true),
    nonvar(E), E = error(qlf_format_error(F,_),_),
    \+ source_file(Pl),
    \+ current_predicate(qld_example:pad/1),
    \+ current_stream(F, read, _),
    append(VM, Marks, Plain),
    write_bytes(F, Plain),
    load_files(F, [if(not_loaded),imports([])]),
    predicate_property(qld_example:late(_,_), number_of_clauses(96)).

test(sparse, [forall(member(Bits, [31,32])),
              condition((current_prolog_flag(unix,true), current_prolog_flag(bounded,false))),
              setup(fixture(Pl,F,Image)), cleanup(cleanup(Pl,F))]) :-
    sparse_image(Bits, F, Image),
    '$qlf_sources'(F, [source(_,_)|More]),
    ( Bits == 31 -> last(More, dependency(_,0)) ; true ),
    load_files(F, [loading(lazy),imports([])]),
    qld_example:tail(payload(shared_atom,0)),
    findall(I, qld_example:late(I,payload(shared_atom,I)), Is),
    numlist(1,96,Is),
    qlf_statistics(qld_example, S),
    S.predicates == [pad/1].

:- end_tests(qlf_directory).
