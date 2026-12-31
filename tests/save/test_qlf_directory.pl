/* Wire format tests.  All images are disposable copies of a small
   qcompile/2 fixture.  No prebuilt, VM-specific QLF is required. */

:- module(test_qlf_directory, [test_qlf_directory/0]).
:- use_module(library(plunit)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(predicate_options), [current_predicate_option/3]).
:- use_module(library(readutil)).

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

trailer(Start, ABI, Count, Refs, Directory, Marks, Bytes) :-
    be(4, Count, Header),
    fast_term_serialized(Directory, Record), string_codes(Record, Data),
    append([ABI,Header,Refs,Data], Body),
    checksum(Body, Hash),
    be(8, Start, Pointer),
    append([Body,Hash,Pointer,[0'Q,0'L,0'D,0'1],Marks], Bytes).

probe(F, Directory) :-
    setup_call_cleanup(
        open(F, read, S, [type(binary)]),
        ( '$qlf_directory'(S, Directory),
          seek(S, 0, current, 0)
        ),
        close(S)).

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

test(unknown_marker, [forall(member(Suffix, [[0'D,0'0],[0'D,0'2],[0'P,0'3]])),
                      setup(fixture(Pl,F,image(_,_,_,_,Marks))),cleanup(cleanup(Pl,F))]) :-
    length(Marks, N),
    Pos is -N-2,
    setup_call_cleanup(open(F, update, S, [type(binary)]),
                       (seek(S, Pos, eof, _), maplist(put_byte(S), Suffix)), close(S)),
    \+ probe(F, _),
    load_files(F, [imports([])]),
    qld_example:late(42,payload(shared_atom,42)).

test(incompatible_record, [setup(fixture(Pl,F,image(VM,_,_,_,_))),
                           cleanup(cleanup(Pl,F))]) :-
    length(VM, Start),
    setup_call_cleanup(open(F, update, S, [type(binary)]),
                       (seek(S, Start, bof, _), put_byte(S, 255)), close(S)),
    setup_call_cleanup(
        asserta((user:message_hook(qlf(incompatible_directory(F)), warning, _) :-
                    nb_setval(qlf_warned, true)), Ref),
        ( \+ probe(F, _),
          nb_current(qlf_warned, true)
        ),
        (erase(Ref),nb_delete(qlf_warned))),
    load_files(F, [imports([])]),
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
    load_files(F, [imports([])]),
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

:- end_tests(qlf_directory).
