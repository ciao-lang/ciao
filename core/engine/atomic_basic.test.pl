:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for atomic_basic.pl").

:- use_module(engine(atomic_basic)).
:- use_module(engine(io_basic), [display/2, nl/1]).

:- test atom_codes(A,B): (A='año') => (B = "año") + (not_fails, is_det).

%atom_codes(A,B) :- atomic_basic:atom_codes(A,B).

% (GitHub #132)
:- export(codes_cyclic/1).
:- test codes_cyclic(L) : (L = [0'a|L])
   + exception(error(representation_error(term), _))
   # "A cyclic list, from its first element".
:- test codes_cyclic(L) : (L = [0'a,0'b,0'c,0'd,0'e|L1], L1 = [0'f,0'g,0'h|L1])
   + exception(error(representation_error(term), _))
   # "A cyclic list, from a later element".
:- test codes_cyclic(L) : (L = [_|L])
   + exception(error(representation_error(term), _))
   # "A cyclic list, with variables".
codes_cyclic(L) :- atom_codes(_, L).

:- export(name_layout/0).
:- test name_layout + not_fails
   # "Layout text with comments is for number_codes/2, not for name/2".
name_layout :-
    name(A, "- 1"), atom(A),
    name(B, "/**/1"), atom(B),
    number_codes(C, "- 1"), C == -1.

:- export(flt_base/1).
flt_base(10).

:- test number_codes(A, B, C) : ( A = 0.0, flt_base(B) ) => C = "0.0".
:- test number_codes(A, B, C) : ( flt_base(B), C="0.0" ) => A = 0.0.
:- test number_codes(A, B, C) : ( A = 1.0, flt_base(B) ) => C = "1.0".
:- test number_codes(A, B, C) : ( flt_base(B), C="1.0" ) => A = 1.0.
:- test number_codes(A, B, C) : ( A = 0.Inf, flt_base(B) ) => C = "0.Inf".
:- test number_codes(A, B, C) : ( flt_base(B), C="0.Inf" ) => A = 0.Inf.
:- test number_codes(A, B, C) : ( A = -1.0, flt_base(B) ) => C = "-1.0".
:- test number_codes(A, B, C) : ( flt_base(B), C="-1.0" ) => A = -1.0.
:- test number_codes(A, B, C) : ( A = -1.0, flt_base(B) ) => C = "-1.0".
:- test number_codes(A, B, C) : ( flt_base(B), C = "-1.0" ) => A = -1.0.
:- test number_codes(A, B, C) : ( A = -0.Inf, flt_base(B) ) => C = "-0.Inf".
:- test number_codes(A, B, C) : ( flt_base(B), C = "-0.Inf" ) => A = -0.Inf.
:- test number_codes(A, B, C) : ( A = 0.Nan, flt_base(B) ) => C = "0.Nan".
:- test number_codes(A, B, C) : ( flt_base(B), C = "0.Nan" ) => A = 0.Nan.

%% (temporarily disabled -- this is not a test but a test generator, it should
%%  not be here since it is not deterministic and it may not appear)
%%
%% % TODO: number_codes_/3 should not be needed. Fix rtchecks.
%% :- prop number_codes_/3 # "We defined number_codes_/3 as a property to
%%         use it in the tests.".
%% number_codes_(A,B,C) :- number_codes(A,B,C).
%%
%% % TODO: strange test (head should not be number_codes, e.g., like if testing that "reverse o reverse = id")
%% :- test number_codes(A, B, C) :
%%      (
%%          float_random(A),
%%          flt_base(B)
%%      ) =>
%%      call((
%%          number_codes_(A1, B, C),
%%          near(A1, A, 0.0000000001)
%%      )) + times(50) # "Reversibility test 1".
%%
%% :- test number_codes(A, B, C) :
%%      (
%%          float_random(A0),
%%          flt_base(B),
%%          number_codes_(A0, B, C)
%%      ) =>
%%      (
%%          near(A, A0, 0.0000000001)
%%      ) + times(50) # "Reversibility test 2".
%%
%% :- impl_defined(float_random/1).
%% :- impl_defined(near/3).

:- test number_codes(A, B, C) : ( A = 19.26, B = 10 ) => C = "19.26".
:- test number_codes(A, B, C) : ( B = 10, C = "19.26" ) => A = 19.26.

:- export(char_code_escapes/0).
:- test char_code_escapes + not_fails
   # "Escapes in a character code (0'c), as read/1".
char_code_escapes :-
    check_code("0'\\x1F600\\", 0x1F600),
    check_code("0'\\x10FFFF\\", 0x10FFFF),
    check_code("0'\\u00e9", 0xe9),
    check_code("0'\\U0001F600", 0x1F600),
    check_code("-0'\\101\\", -65),
    check_code("0'\\s", 32),
    check_code("0'\\'", 39),
    check_code("0'''", 39),
    check_code("0'\\x110000\\", error), % not a character
    check_code("0'\\xffffffffffffffff\\", error),
    check_code("0'\\xD800\\", error), % a surrogate
    check_code("0'\\uD800", error),
    check_code("0'\\u00e", error), % too few digits
    check_code("0'\\8\\", error),
    check_code("0'\\x41", error), % not closed
    check_code("0'\\x41\\1", error), % text after it
    check_code("0'''1", error),
    check_code("0'\\", error).

check_code(Cs, X) :-
    catch(number_codes(N, Cs), error(syntax_error(_), _), N = error),
    N == X.

% :- export(valid_base/1).
% :- prop valid_base/1 + regtype # "Valid numeric base to convert
%    numbers to strings or atoms".
% 
% valid_base(2).  valid_base(3).  valid_base(4).  valid_base(5).  valid_base(6).
% valid_base(7).  valid_base(8).  valid_base(9).  valid_base(10). valid_base(11).
% valid_base(12). valid_base(13). valid_base(14). valid_base(15). valid_base(16).
% valid_base(17). valid_base(18). valid_base(19). valid_base(20). valid_base(21).
% valid_base(22). valid_base(23). valid_base(24). valid_base(25). valid_base(26).
% valid_base(27). valid_base(28). valid_base(29). valid_base(30). valid_base(31).
% valid_base(32). valid_base(33). valid_base(34). valid_base(35). valid_base(36).

%number_codes(A,B,C) :- atomic_basic:number_codes(A,B,C).

:- test atom_number(A, B) : ( B = 0.0 ) => ( A = '0.0' ).
:- test atom_number(A, B) : ( A = '0.0' ) => ( B = 0.0 ).
:- test atom_number(A, B) : ( B = -0.0 ) => ( A = '-0.0' ).
:- test atom_number(A, B) : ( A = '-0.0' ) => ( B0 = -0.0, B = B0 ).
:- test atom_number(A, B) : ( B = 1.0 ) => ( A = '1.0' ).
:- test atom_number(A, B) : ( A = '1.0' ) => ( B = 1.0 ).
:- test atom_number(A, B) : ( B = 0.Inf ) => ( A = '0.Inf' ).
:- test atom_number(A, B) : ( A = '0.Inf' ) => ( B = 0.Inf ).
:- test atom_number(A, B) : ( B =  -1.0 ) => ( A = '-1.0' ).
:- test atom_number(A, B) : ( A = '-1.0' ) => ( B = -1.0 ).
:- test atom_number(A, B) : ( B =  -1.0 ) => ( A = '-1.0' ).
:- test atom_number(A, B) : ( A = '-1.0' ) => ( B = -1.0 ).
:- test atom_number(A, B) : ( B =  -0.Inf ) => ( A = '-0.Inf' ).
:- test atom_number(A, B) : ( A = '-0.Inf' ) => ( B = -0.Inf ).
:- test atom_number(A, B) : ( B =  -0.Inf ) => ( A = '-0.Inf' ).
:- test atom_number(A, B) : ( B = 0.Nan ) => ( A = '0.Nan' ).
:- test atom_number(A, B) : ( A = '0.Nan' ) => ( B = 0.Nan ).

%atom_number(A,B) :- atomic_basic:atom_number(A,B).

% ---------------------------------------------------------------------------
% Bignums in base 16 (with 32-bit and 64-bit bytecode digits)

:- export(bn_number_codes16/0).
:- test bn_number_codes16 + not_fails
   # "number_codes/3 in base 16 of bignums of 1 to 5 digits".
bn_number_codes16 :-
    bn_hex(0x1234, "1234"), % smallint32; smallint64
    bn_hex(0x12345678, "12345678"), % bn32 1; smallint64
    bn_hex(0x123456789abc, "123456789abc"), % bn32 2; smallint64
    bn_hex(0x123456789abcdef0, "123456789abcdef0"), % bn32 2; bc64 1
    bn_hex(0x123456789abcdef01234, "123456789abcdef01234"), % bn32 3; bc64 2
    bn_hex(0x123456789abcdef012345678, "123456789abcdef012345678"), % bn32 3; bc64 2
    bn_hex(0x123456789abcdef0123456789abc, "123456789abcdef0123456789abc"), % bn32 4; bc64 2
    bn_hex(0x123456789abcdef0123456789abcdef0, "123456789abcdef0123456789abcdef0"), % bn32 4; bc64 2
    bn_hex(0x123456789abcdef0123456789abcdef01234, "123456789abcdef0123456789abcdef01234"), % bn32 5; bc64 3
    %
    bn_hex(-0x1234, "-1234"), % smallint32; smallint64
    bn_hex(-0x12345678, "-12345678"), % bn32 1; smallint64
    bn_hex(-0x123456789abc, "-123456789abc"), % bn32 2; smallint64
    bn_hex(-0x123456789abcdef0, "-123456789abcdef0"), % bn32 2; bc64 1
    bn_hex(-0x123456789abcdef01234, "-123456789abcdef01234"), % bn32 3; bc64 2
    bn_hex(-0x123456789abcdef012345678, "-123456789abcdef012345678"), % bn32 3; bc64 2
    bn_hex(-0x123456789abcdef0123456789abc, "-123456789abcdef0123456789abc"), % bn32 4; bc64 2
    bn_hex(-0x123456789abcdef0123456789abcdef0, "-123456789abcdef0123456789abcdef0"), % bn32 4; bc64 2
    bn_hex(-0x123456789abcdef0123456789abcdef01234, "-123456789abcdef0123456789abcdef01234"). % bn32 5; bc64 3

bn_hex(X, Cs) :-
    number_codes(X, 16, Cs0),
    ( Cs0 = Cs -> true
    ; atom_codes(A0, Cs0), atom_codes(A, Cs),
      display(user_error, wrong_hex(A0, expected(A))), nl(user_error),
      fail
    ).

% ---------------------------------------------------------------------------
% Floats to text: number_codes/2 writes the shortest digits that read
% back as the same float (cases of the Ryu algorithm, in Prolog syntax)

% Flt is written as Cs, and Cs reads back as Flt
check_d2s(Cs, Flt) :-
    number_codes(Flt, Ds),
    ( Ds = Cs -> true
    ; atom_codes(A, Cs), atom_codes(B, Ds),
      display(user_error, wrong_output(A, B)), nl(user_error),
      fail
    ),
    number_codes(Flt2, Ds),
    ( Flt2 = Flt -> true
    ; display(user_error, wrong_roundtrip(Flt, Flt2)), nl(user_error),
      fail
    ).

:- export(d2s_basic/0).
:- test d2s_basic + not_fails # "Zeros, one, infinities and NaN".
d2s_basic :-
    check_d2s("0.0", 0.0),
    check_d2s("-0.0", -0.0),
    check_d2s("1.0", 1.0),
    check_d2s("-1.0", -1.0),
%    number_codes(Nan, "0.Nan"),
%    check_d2s("0.Nan", Nan), % 1.5NaN
    check_d2s("0.Nan", 0.Nan), % 1.5NaN
    check_d2s("-0.Nan", -0.Nan), % -1.5NaN
    check_d2s("0.Inf", 0.Inf), % 1.0Inf
    check_d2s("-0.Inf", -0.Inf). % -1.0Inf

:- export(d2s_switch_to_subnormal/0).
:- test d2s_switch_to_subnormal + not_fails # "The smallest normal float".
d2s_switch_to_subnormal :-
    check_d2s("2.2250738585072014e-308", 2.2250738585072014e-308).

:- export(d2s_min_and_max/0).
:- test d2s_min_and_max + not_fails # "The largest float and the smallest subnormal".
d2s_min_and_max :-
    check_d2s("1.7976931348623157e308", 1.7976931348623157e308),
    check_d2s("5.0e-324", 5.0e-324).

:- export(d2s_lots_of_trailing_zeros/0).
:- test d2s_lots_of_trailing_zeros + not_fails # "A float with many trailing zeros".
d2s_lots_of_trailing_zeros :-
    check_d2s("2.9802322387695312e-8", 2.98023223876953125e-8).

:- export(d2s_regression/0).
:- test d2s_regression + not_fails # "Regression cases".
d2s_regression :-
    check_d2s("-21098088986959630.0", -2.109808898695963e16),
    check_d2s("4.940656e-318", 4.940656e-318),
    check_d2s("1.18575755e-316", 1.18575755e-316),
    check_d2s("2.989102097996e-312", 2.989102097996e-312),
    check_d2s("9060801153433600.0", 9.0608011534336e15),
    check_d2s("4708356024711512000.0", 4.708356024711512e18),
    check_d2s("9409340012568248000.0", 9.409340012568248e18),
    check_d2s("1.2345678", 1.2345678).

:- export(d2s_looks_like_pow5/0).
:- test d2s_looks_like_pow5 + not_fails # "Mantissas that are multiples of a power of 5".
d2s_looks_like_pow5 :-
    % These numbers have a mantissa that is a multiple of the largest power of 5 that fits,
    % and an exponent that causes the computation for q to result in 22, which is a corner
    % case for Ryu.
    check_d2s("5.764607523034235e39", 5.764607523034235e39),
    check_d2s("1.152921504606847e40", 1.152921504606847e40),
    check_d2s("2.305843009213694e40", 2.305843009213694e40).

:- export(d2s_output_length/0).
:- test d2s_output_length + not_fails # "Outputs of 1 to 17 digits".
d2s_output_length :-
    check_d2s("1.0", 1.0), % already tested in Basic
    check_d2s("1.2", 1.2),
    check_d2s("1.23", 1.23),
    check_d2s("1.234", 1.234),
    check_d2s("1.2345", 1.2345),
    check_d2s("1.23456", 1.23456),
    check_d2s("1.234567", 1.234567),
    check_d2s("1.2345678", 1.2345678), % already tested in Regression
    check_d2s("1.23456789", 1.23456789),
    check_d2s("1.234567895", 1.234567895), % 1.234567890 would be trimmed
    check_d2s("1.2345678901", 1.2345678901),
    check_d2s("1.23456789012", 1.23456789012),
    check_d2s("1.234567890123", 1.234567890123),
    check_d2s("1.2345678901234", 1.2345678901234),
    check_d2s("1.23456789012345", 1.23456789012345),
    check_d2s("1.234567890123456", 1.234567890123456),
    check_d2s("1.2345678901234567", 1.2345678901234567),
    % Test 32-bit chunking
    check_d2s("4.294967294", 4.294967294), % 2^32 - 2
    check_d2s("4.294967295", 4.294967295), % 2^32 - 1
    check_d2s("4.294967296", 4.294967296), % 2^32
    check_d2s("4.294967297", 4.294967297), % 2^32 + 1
    check_d2s("4.294967298", 4.294967298). % 2^32 + 2

% Test min, max shift values in shiftright128
:- export(d2s_min_max_shift/0).
:- test d2s_min_max_shift + not_fails # "Minimum and maximum shifts".
d2s_min_max_shift :-
    check_d2s("1.7800590868057611e-307", 1.7800590868057611e-307),
    check_d2s("2.8480945388892175e-306", 2.8480945388892175e-306),
    check_d2s("2.446494580089078e-296", 2.446494580089078e-296),
    check_d2s("4.8929891601781557e-296", 4.8929891601781557e-296),
    check_d2s("18014398509481984.0", 1.8014398509481984e16),
    check_d2s("36028797018963964.0", 3.6028797018963964e16),
    check_d2s("2.900835519859558e-216", 2.900835519859558e-216),
    check_d2s("5.801671039719115e-216", 5.801671039719115e-216),
    check_d2s("3.196104012172126e-27", 3.196104012172126e-27).

:- export(d2s_small_integers/0).
:- test d2s_small_integers + not_fails # "Integral floats up to 2^53".
d2s_small_integers :-
    check_d2s("9007199254740991.0", 9007199254740991.0), % 2^53-1
    check_d2s("9007199254740992.0", 9007199254740992.0), % 2^53
    %
    check_d2s("1.0", 1.0e+0),
    check_d2s("12.0", 1.2e+1),
    check_d2s("123.0", 1.23e+2),
    check_d2s("1234.0", 1.234e+3),
    check_d2s("12345.0", 1.2345e+4),
    check_d2s("123456.0", 1.23456e+5),
    check_d2s("1234567.0", 1.234567e+6),
    check_d2s("12345678.0", 1.2345678e+7),
    check_d2s("123456789.0", 1.23456789e+8),
    check_d2s("1234567890.0", 1.23456789e+9),
    check_d2s("1234567895.0", 1.234567895e+9),
    check_d2s("12345678901.0", 1.2345678901e+10),
    check_d2s("123456789012.0", 1.23456789012e+11),
    check_d2s("1234567890123.0", 1.234567890123e+12),
    check_d2s("12345678901234.0", 1.2345678901234e+13),
    check_d2s("123456789012345.0", 1.23456789012345e+14),
    check_d2s("1234567890123456.0", 1.234567890123456e+15),
    % 10^i
    check_d2s("1.0", 1.0e+0),
    check_d2s("10.0", 1.0e+1),
    check_d2s("100.0", 1.0e+2),
    check_d2s("1000.0", 1.0e+3),
    check_d2s("10000.0", 1.0e+4),
    check_d2s("100000.0", 1.0e+5),
    check_d2s("1000000.0", 1.0e+6),
    check_d2s("10000000.0", 1.0e+7),
    check_d2s("100000000.0", 1.0e+8),
    check_d2s("1000000000.0", 1.0e+9),
    check_d2s("10000000000.0", 1.0e+10),
    check_d2s("100000000000.0", 1.0e+11),
    check_d2s("1000000000000.0", 1.0e+12),
    check_d2s("10000000000000.0", 1.0e+13),
    check_d2s("100000000000000.0", 1.0e+14),
    check_d2s("1000000000000000.0", 1.0e+15),
    % 10^15 + 10^i
    check_d2s("1000000000000001.0", 1.000000000000001e15),
    check_d2s("1000000000000010.0", 1.00000000000001e15),
    check_d2s("1000000000000100.0", 1.0000000000001e15),
    check_d2s("1000000000001000.0", 1.000000000001e15),
    check_d2s("1000000000010000.0", 1.00000000001e15),
    check_d2s("1000000000100000.0", 1.0000000001e15),
    check_d2s("1000000001000000.0", 1.000000001e15),
    check_d2s("1000000010000000.0", 1.00000001e15),
    check_d2s("1000000100000000.0", 1.0000001e15),
    check_d2s("1000001000000000.0", 1.000001e15),
    check_d2s("1000010000000000.0", 1.00001e15),
    check_d2s("1000100000000000.0", 1.0001e15),
    check_d2s("1001000000000000.0", 1.001e15),
    check_d2s("1010000000000000.0", 1.01e15),
    check_d2s("1100000000000000.0", 1.1e15),
    % Largest power of 2 <= 10^(i+1)
    check_d2s("8.0", 8.0),
    check_d2s("64.0", 64.0),
    check_d2s("512.0", 512.0),
    check_d2s("8192.0", 8192.0),
    check_d2s("65536.0", 65536.0),
    check_d2s("524288.0", 524288.0),
    check_d2s("8388608.0", 8388608.0),
    check_d2s("67108864.0", 67108864.0),
    check_d2s("536870912.0", 536870912.0),
    check_d2s("8589934592.0", 8589934592.0),
    check_d2s("68719476736.0", 68719476736.0),
    check_d2s("549755813888.0", 549755813888.0),
    check_d2s("8796093022208.0", 8796093022208.0),
    check_d2s("70368744177664.0", 70368744177664.0),
    check_d2s("562949953421312.0", 562949953421312.0),
    check_d2s("9007199254740992.0", 9007199254740992.0),
    % 1000 * (Largest power of 2 <= 10^(i+1))
    check_d2s("8000.0", 8.0e+3),
    check_d2s("64000.0", 64.0e+3),
    check_d2s("512000.0", 512.0e+3),
    check_d2s("8192000.0", 8192.0e+3),
    check_d2s("65536000.0", 65536.0e+3),
    check_d2s("524288000.0", 524288.0e+3),
    check_d2s("8388608000.0", 8388608.0e+3),
    check_d2s("67108864000.0", 67108864.0e+3),
    check_d2s("536870912000.0", 536870912.0e+3),
    check_d2s("8589934592000.0", 8589934592.0e+3),
    check_d2s("68719476736000.0", 68719476736.0e+3),
    check_d2s("549755813888000.0", 549755813888.0e+3),
    check_d2s("8796093022208000.0", 8796093022208.0e+3).

% ---------------------------------------------------------------------------
% Roundtrip checks

:- export(d2s_roundtrip/0).
:- test d2s_roundtrip + not_fails # "Floats that read back from shorter digits".
d2s_roundtrip :-
    T1 is 44410+61129*1.0e20,
    check_d2s("6.1129e24", T1),
    check_d2s("6.1129e24", 6.1129e24),
    check_d2s("6.1129e24", 6.1129000000000001e24),
    T2 is 38901+52676*1.0e20,
    check_d2s("5.2676e24", T2),
    check_d2s("5.2676e24", 5.2676e+24),
    check_d2s("5.2676e24", 5.2676000000000001e+24),
    check_d2s("5.2676e24", 5.2676000000000002e+24),
    check_d2s("5.2676e24", 5.2676000000000004e+24).

% ---------------------------------------------------------------------------
% Human readable formatting

:- export(d2s_formatting/0).
:- test d2s_formatting + not_fails # "Plain or exponent notation".
d2s_formatting :-
    check_d2s("1.0e-8", 1.0e-8),
    check_d2s("1.0e-7", 1.0e-7),
    check_d2s("0.000001", 1.0e-6),
    check_d2s("0.00001", 1.0e-5),
    check_d2s("0.0001", 1.0e-4),
    check_d2s("0.001", 1.0e-3),
    check_d2s("0.01", 1.0e-2),
    check_d2s("0.1", 1.0e-1),
    check_d2s("1.0", 1.0),
    check_d2s("10.0", 1.0e1),
    check_d2s("100.0", 1.0e2),
    check_d2s("1000.0", 1.0e3),
    check_d2s("100000000000000.0", 1.0e14),
    check_d2s("1000000000000000.0", 1.0e15),
    check_d2s("10000000000000000.0", 1.0e16),
    check_d2s("100000000000000000.0", 1.0e17),
    check_d2s("1000000000000000000.0", 1.0e18),
    check_d2s("10000000000000000000.0", 1.0e19),
    check_d2s("100000000000000000000.0", 1.0e20),
    check_d2s("1.0e21", 1.0e21),
    check_d2s("1.0e80", 1.0e80),
    check_d2s("1.000000000000001", 1.000000000000001),
    check_d2s("10.00000000000001", 1.000000000000001e1),
    check_d2s("100.0000000000001", 1.000000000000001e2),
    check_d2s("1000.000000000001", 1.000000000000001e3),
    check_d2s("100000000000000.1", 1.000000000000001e14),
    check_d2s("1000000000000001.0", 1.000000000000001e15),
    check_d2s("10000000000000010.0", 1.000000000000001e16),
    check_d2s("100000000000000100.0", 1.000000000000001e17),
    check_d2s("1000000000000001000.0", 1.000000000000001e18),
    check_d2s("10000000000000010000.0", 1.000000000000001e19),
    check_d2s("100000000000000100000.0", 1.000000000000001e20),
    check_d2s("1.000000000000001e21", 1.000000000000001e21),
    check_d2s("1.000000000000001e80", 1.000000000000001e80),
    check_d2s("4.80351e25", 4.80351e25),
    check_d2s("4.80351e25", 4.8035100000000004e25).

% ---------------------------------------------------------------------------

:- export(d2s_precision/0).
:- test d2s_precision + not_fails # "Sums that are not exact".
d2s_precision :-
    T1 is 0.1+0.2,
    check_d2s("0.30000000000000004", T1),
    T2 is 0.1+0.7,
    check_d2s("0.7999999999999999", T2),
    check_d2s("0.7999999999999999", 7.999999999999999e-1),
    check_d2s("0.7999999999999999", 0.79999999999999993),
    check_d2s("0.8", 0.8),
    check_d2s("1.0", 1.0),
    check_d2s("0.7", 0.7),
    check_d2s("0.1", 0.1),
    check_d2s("0.3", 0.3).
