# Changelog

## [1.27.0] - 2026-12-24

Upgrading: from 1.26.0, install 1.27.0 afresh, with the installer
(`curl https://ciao-lang.org/boot -sSfL | sh`) or in a new clone, and
fetch the extra bundles again (`ciao get ...`); do not use
`./ciao-boot.sh update`, which stops when it builds the fetched
bundles (e.g., `lpdoc`, `ciaopp`) at their old versions.  Every
module is compiled again by itself (the `.po` and `.itf` version
changed), except compiled foreign code: in a workspace of your own
built before, delete `build/cache/*_<ARCH>*` and the `.po` files of
the modules with foreign code (e.g., `library(sockets)` crashes with
the old code).  Changes that may need edits of the sources:

 - Character codes are Unicode code points (they were the bytes of
   UTF-8): code that took code lists, `get_code/2` or `atom_length/2`
   as bytes must use `string_bytes/2`, `atom_bytes/2` or the byte
   input/output instead.
 - The streams of `open/3,4` with no type, and the standard streams,
   are text streams: byte input/output on them is a permission error;
   open the file with `type(binary)` or `bytes(true)`, or call
   `set_stream(S, bytes(true))`.
 - Source text beyond ASCII is read as in PIP 0112 (Unicode support
   for Prolog): a symbol beyond ASCII is an atom by itself (`≤≤` and
   `=≤` are two atoms each: declare operators of one such character,
   or quote longer ones); NBSP and the other spaces outside
   Pattern_White_Space, the ASCII control characters other than TAB,
   LF, VT, FF and CR, fractions and circled digits (`½`, `①`), and the
   bidirectional overrides (also in quoted text and comments) are
   syntax errors; bracket pairs such as `〈〉` read as `@{@}` does, and
   quote pairs such as `«»` and `‹›` around a text.  Sources that used
   them unquoted must quote them (or use escapes in quoted text).
 - An escape sequence that ISO does not define (e.g., `\\q`, `\\_`,
   `\\%`, `\\=`) in quoted text is a syntax error: write the character
   alone, or `\\\\` for a backslash (`'\\\\=='`, not `'\\=='`); the flag
   `character_escapes` set to `sicstus` keeps the old reading.
 - `absolute_file_name/2` no longer looks for a source: code that
   relied on it to add `.pl`, or to find `Dir/Dir.pl` for a directory
   `Dir`, must use `absolute_file_name(Spec, F, [file_type(source)])`;
   `absolute_file_name/7` is removed (see its replacement in Engine).
 - `library(iso_char)` is removed: `char_code/2`, `atom_chars/2`,
   `number_chars/2`, `get_char/1,2`, `peek_char/1,2` and `put_char/1,2`
   are builtins; delete the imports of it (`char_codes/2`, not ISO, is
   gone).

Unicode and source syntax:

 - NEW: `atom_bytes/2`, the bytes (UTF-8) of the name of an atom
 - NEW: `char_type/2` and `code_type/2` (in `engine(io_basic)`, next to
   `code_class/2`) classify characters as the reader does, with the
   types of PIP 0112:
   `prolog_layout`, `prolog_end_of_line`, `end_of_line`,
   `pattern_syntax`, `paren(Close)`, `quote(Close)`, and
   `prolog_var_start`, `prolog_atom_start`,
   `prolog_identifier_continue`, `prolog_symbol`
 - NEW: the read-only flag `unicode_syntax_version`, the version of
   Unicode by which the reader classifies characters (`'18.0.0'`), as
   proposed in PIP 0112 (4.10)
 - NEW: the bracket pairs beyond ASCII (the opening and closing
   punctuation of BidiMirroring.txt, e.g. `〈〉`, `⟦⟧`, `「」`) read as
   `@{@}` does, as in PIP 0112 (4.3): `〈a, b〉` is `'〈〉'((a, b))` and
   `〈〉` the atom `'〈〉'`; `writeq/1` writes them so; an unmatched or
   mismatched bracket, or one with no pair (e.g. U+FE35), is a syntax
   error
 - NEW: the quote pairs beyond ASCII (the initial and final
   punctuation of BidiMirroring.txt, e.g. `«»`, `‹›`) read around a
   text, as in PIP 0112 (4.3): `«a b»` is `'«»'(T)`,
   with `T` the term of `"a b"` by the flag `double_quotes`; escapes
   are as in `"..."`, but the closing quote is not doubled (it is
   written `\\»`); an unterminated text, or a closing quote alone, is a
   syntax error, and `writeq/1` quotes an atom of a quote alone; the
   curly quotes `‘’` and `“”`, which the PIP adds, are not quote
   pairs: editors write them for `'` and `"`, and such text would read
   as something else instead of being an error
 - NEW: the flag `unicode_atoms` and the option `unicode_atoms/1` of
   `read_term/2,3`, as in PIP 0112 (4.11), with the modes `accept`
   (the default) and `reject`: with `reject`, an unquoted atom with a
   character beyond ASCII is a syntax error (the PIP's modes `nfc` and
   `error`, which need normalisation data in the reader, are not
   provided)
 - NEW: the option `pattern_syntax_solo/1` of `write_term/2,3`, as in
   PIP 0112 (4.2.1): with `quoted(true)`, an atom of one symbol beyond
   ASCII that is not in Pattern_Syntax is quoted (`'€'`, but not `≤`), so
   the text reads back the same with later versions of Unicode;
   `write_canonical/1,2` sets it
 - NEW: `open/4` accepts the option `encoding(utf8)`, the encoding of
   every text stream (other encodings are a domain error)
 - CHANGED: character codes are Unicode code points, as ISO says (they
   were the bytes of UTF-8): the character input/output
   (`get_code/2`, `peek_code/2`, `put_code/2`, `get_char/2`, ...) reads
   and writes UTF-8; `atom_codes/2`, `atom_chars/2`, `char_code/2`,
   `name/2`, `number_codes/2`, `atom_length/2`, `sub_atom/5` and
   `atom_concat/3` take atoms by characters; a string in the source is a
   list of code points; `line_position/2` and `character_count/2` count
   characters.  E.g., `atom_length('é€', 2)` (it was 5),
   `atom_codes('€', [8364])`, and `put_code(8364)` writes E2 82 AC (it
   was a representation error).  A byte that is not valid UTF-8 reads
   as 0xDC00 plus the byte, and writing that code gives the byte back,
   so any file can be copied with `get_code/2` and `put_code/2`; such
   escaped bytes written next to each other may form a character (e.g.,
   joining atoms with `atom_concat/3`), see the note on character codes
   in `io_basic`
 - CHANGED: `string_bytes/2` is in C; a byte that is not part of valid
   UTF-8 decodes as the code 0xDC00 plus the byte (it was 0xFFFD), and
   that code encodes as the byte, so any list of bytes decodes and
   encodes again to itself; a code that has no encoding (a surrogate,
   above 0x10FFFF) is `representation_error(character_code)` (it was
   encoded, or failed)
 - CHANGED: the reader classifies characters by Unicode 18.0 (it was
   13.0): letters, digits and symbols added since are read as such
   (they were invalid characters), and the katakana middle dots
   U+30FB and U+FF65 continue a name (`ア・イ` is one atom; they were
   symbol characters)
 - CHANGED: a symbol or punctuation character beyond ASCII (Unicode
   categories Sm, Sc, Sk, So, Pc, Pd, Po) is an atom by itself and
   never glues with the characters next to it, as `!` and `;`, as in
   PIP 0112 (4.2): `≤≤` and `=≤` are two atoms each (they were one),
   and `a≤.` ends a clause; ASCII symbol characters glue as before
   (`==`, `=..`); `code_class/2` gives 5 for them (it gave 4), and
   `writeq/1` quotes atoms of more than one character with them
   (`'≤≤'`, but `≤`)
 - CHANGED: a combining mark (Unicode categories Mn and Mc), ZWNJ
   (U+200C) or ZWJ (U+200D) is an illegal character at the start of a
   token (it was an atom of one character), and continues a name as
   before (`é` written as `e` and U+0301); `writeq/1` quotes atoms that
   start with one
 - CHANGED: layout is exactly Pattern_White_Space (PIP 0112, 4.4): TAB,
   LF, VT, FF, CR, space, NEL, LRM (U+200E), RLM (U+200F), LS and PS.
   NBSP (U+00A0) and the other spaces (U+1680, U+2000..200A, U+202F,
   U+205F, U+3000), and the ASCII control characters other than TAB,
   LF, VT, FF and CR, are illegal characters outside quotes (they were
   layout); LRM and RLM are layout (they were illegal); `writeq/1`
   writes control characters in atoms as escapes
 - CHANGED: a line ends at each of the line terminators of PIP 0112
   (4.4.1), LF, VT, FF, CR, NEL (U+0085), LS (U+2028) and PS (U+2029),
   with CR LF one line: `line_count/2` and `line_position/2` of text
   streams (read and written; not bytes) and the lines of syntax
   errors count them (VT, FF, NEL, LS and PS were not counted), and a
   `%` comment ends at any of them (it ran to the next LF or CR)
 - CHANGED: a bidirectional override or isolate (U+202A..202E,
   U+2066..2069) is a syntax error, "bidi override", wherever it is
   written as is: in code, in quoted atoms and strings, and in comments
   (a defence against Trojan Source, CVE-2021-42574, as in PIP 0112,
   4.4.3); in quoted text it must be an escape (`'\\x202E\\'`), and
   `writeq/1` writes it so
 - CHANGED: of the other numbers (Unicode category No), only the
   super- and subscript digits (`¹²³⁰⁴`..`⁹`, `₀`..`₉`) continue a name,
   as in PIP 0112 (4.1): `X²` and `x₁` read as before, but fractions,
   circled digits and the like (`½`, `①`, 885 characters) are illegal
   characters outside quotes (`a½` was an atom), and `writeq/1` quotes
   atoms with them
 - CHANGED: the escapes `\\uXXXX` and `\\UXXXXXXXX` take exactly four and
   eight hexadecimal digits, as in PIP 0112 (4.5) (with fewer they took
   what there was: `'\\u00e'` was `'\\x0E\\'`, `'\\u00zz'` a NUL and `zz`), and
   `0'` followed by an escape that is not a character (a surrogate, or
   beyond U+10FFFF) is a syntax error, as it was in quoted atoms and
   strings (it read as that number)
 - CHANGED: an escape sequence that ISO does not define (`\\` followed by
   a character other than those of ISO and the extensions `\\e`, `\\s`,
   `\\d`, `\\c`, `\\^`, `\\u`, `\\U` and layout) is a syntax error, as ISO
   says (the backslash was dropped: `'\\=='` read as `'=='`); with the
   flag `character_escapes` set to `sicstus` the backslash is still
   dropped
 - CHANGED: the foreign interface type `string` is a list of character
   codes, passed to C in UTF-8 (it was a byte per element; a code above
   255 was rejected); `c_uint8_list` checks bytes, with the new
   `ciao_is_byte_list()`
 - FIXED: reading a character outside every syntax class (e.g. U+00AD
   SOFT HYPHEN, U+200B ZERO WIDTH SPACE, U+037A) outside quotes raises
   a syntax error, "illegal character" (`read/1` failed silently); the
   next read starts after the clause, as for other syntax errors
 - IMPROVED: the class of a character beyond ASCII is read from a
   four-level table, with no search: reading text in other scripts is
   about 13% faster (the tables take 9.7 KB, 9.2 KB before)

Compiler:

 - CHANGED: the `.po` and `.itf` version is 73 (every module is compiled
   again by itself), and that of `.asr` 1.3.4; one step of the `.po`
   defines a predicate with all its properties (it was one more for
   each of `multifile`, `dynamic` and `concurrent`)
 - FIXED: an error raised by a sentence translation (e.g., a grammar
   rule with a number) is a compilation error with the lines of the
   sentence (the compiler aborted), and a goal translation that gives a
   number as a goal is an error (the compiler crashed)
 - FIXED: user files (with no module declaration) and the toplevel call
   multifile predicates that they do not declare, as in ISO, where the
   directive is only needed to add clauses (they raised an existence
   error); modules still need the declaration (GitHub #33)
 - NEW: the Prolog flag `unresolved_preds` (`error`, the default,
   `warning` or `silent`) says what the compiler does with a goal that
   refers to no visible predicate (not defined, not imported, or
   qualified with a module that is not imported, also in the arguments
   of meta-predicates, e.g., `abolish(foo/2)`): an error, as before, a
   warning, or nothing.  The directive
   `:- set_prolog_flag(unresolved_preds, Mode)` sets it for the module
   or user file where it is; setting the flag at run time does not
   change how modules are compiled.  With `warning` or `silent`, such a
   goal does what the flag `unknown` says when it runs (by default,
   `existence_error(procedure, Name/Arity)`), and nothing if it never
   runs; without a qualification it refers to a predicate of its own
   module, so it runs the clauses asserted at run time.  See "Goals that
   refer to no visible predicate" in the module system chapter

Engine:

 - CHANGED: `fast_write/1` writes the format version `D`: counted names
   and string records (a run of character codes in a list, in UTF-8,
   0 included; it was a byte per code 1..255), variable-length
   integers, a table of the atoms of each term, and a header with the
   number of variables and of heap cells; `fast_read/1` reads `D` and
   the previous `C`
 - FIXED: `fast_write/1` and `fast_read/1`: an arity above 255 was
   written as a byte (`f/300` was read back as `f/44`), more than 1024
   variables overwrote the C stack, and a large term was read past the
   heap (1,000,000 integers read back as a longer list, 10,000,000
   crashed)
 - NEW: `absolute_file_name/3` in `engine(stream_basic)`, with the
   options `file_type(source)` (the search for the source of a module,
   with `opt/1` and `suffix/1`, and `base/1` to get the name without
   the suffix), `file_type(directory)`, `access/1`,
   `file_errors/1` and `relative_to/1`; without `access/1` or
   `file_type(directory)`, nothing is checked and the first candidate
   is returned
 - NEW: `absolute_file_name/3` takes the spec `at_bundle(Bundle, Path)`,
   `Path` in the source directory of the bundle `Bundle`
 - CHANGED: `absolute_file_name/2` is `absolute_file_name/3` with no
   options: the path as given, relative to the current directory, with
   no suffix added (it was the search for the source of a module: `.pl`
   added, `Dir/Dir.pl` for a directory `Dir`)
 - CHANGED: `absolute_file_name(user, F)` gives the file `user` of the
   current directory, as for any other name (it gave `user`)
 - CHANGED: the existence error for a module or file to load that is
   not found names `find_pl_filename/5` (it named
   `absolute_file_name/7`)
 - REMOVED: `ext_absolute_file_name/3` and `ext_find_pl_filename/3` of
   `library(bundle/bundle_paths)`: use `absolute_file_name/3`, which
   takes `at_bundle/2` specs (with `relative_to/1`; for the source,
   `file_type(source)`)
 - REMOVED: `fixed_absolute_file_name/3` of `engine(stream_basic)`:
   use `absolute_file_name(Spec, F, [relative_to(Dir)])`, or
   `absolute_file_name/2` when `Dir` is `'.'`
 - REMOVED: `absolute_file_name/7` of `engine(stream_basic)`: for
   `absolute_file_name(Spec, Opt, Suffix, CurrDir, AbsFile, AbsBase,
   AbsDir)` use `absolute_file_name(Spec, AbsFile, [file_type(source),
   opt(Opt), suffix(Suffix), relative_to(CurrDir), base(AbsBase)])`
   and `path_dirname(AbsFile, AbsDir)` (`library(pathnames)`); add
   `access(read)` to check that the file exists, as `/7` did for an
   alias
 - NEW: evaluable constants `e/0` and `epsilon/0` (the difference between
   1.0 and the next float) (GitHub #21)
 - NEW: `predicate_property/2` gives `exported` for the predicates that
   their module exports
 - FIXED: `format/2,3` with `~Nf`, `~Ne` and `~Ng` writes the N
   digits asked for; at most 1023 were written (GitHub #105)
 - FIXED: `float/1` of a large integer gives the nearest float (ties to
   even); it could be one unit away (GitHub #77)
 - FIXED: `random/3` with integer bounds gives each number of the
   interval with the same probability, also with bignum bounds (it gave
   0) and wide intervals; it fails if `Up < Low`.  The integers drawn
   after `srandom/1` with a given seed are not the same as before
   (GitHub #76)
 - FIXED: the context of the errors of `tan/1`, `asin/1`, `acos/1`,
   `atan/2`, `atan2/2`, `(^)/2`, `div/2`, `max/2` and `min/2` is `is/2`,
   as for the other functions (it was an internal predicate)
 - IMPROVED: `between/3` leaves no choicepoint for the last value, nor
   `sub_atom/5` for the last position; `sub_atom/5` computes the lengths
   that it can instead of searching, and creates no atoms when the
   sub-atom is known (GitHub #37)
 - IMPROVED: the module expansion at run time (of goals known only at
   run time, in `call/1`, `call/N`, `findall/3`, `\\+/1`, ..., and of
   the bodies of clauses given to `assert/1` and the like) keeps what
   each predicate refers to from each module, instead of looking it up
   among all the imports of the module each time: in a module with 545
   imports, a call to an imported predicate takes about 0.2 us instead
   of 20 us, a qualified one 0.9 us instead of 12 us, and asserting a
   clause whose body calls two imported predicates 6 us instead of 65 us
 - IMPROVED: `term_variables/2,3` takes time linear in the size of the
   term (it was quadratic in the number of variables: 10,000 variables
   took about 1 s), and ends for cyclic terms
 - FIXED: after a query from C (e.g., `ciao_commit_call_term()` in
   foreign code, or a call of a tabled predicate with constraints,
   `active_tclp`), the next error of a builtin in C (e.g., a type error
   in `is/2`) crashed the engine, also inside `catch/3`
 - FIXED: when the heap (or the local stack) was moved to a larger area
   while a tabled call was evaluated, later bindings could be missed
   when backtracking, and the call lost answers with no error
 - FIXED: `trie_lookup/3`, `trie_gen/2,3` and `trie_nth/3` left their
   result unbound, or crashed the engine, when the heap had
   to grow to hold it; this also lost values of tables with
   `lattice(Join)` or `po(Leq)` (e.g., sets of some thousand elements)
 - FIXED: `trie_destroy/1` crashed the engine if the trie had a very
   long term (e.g., a list of 150,000 elements), and so did
   `abolish_table/1` with such an answer and the calls to tables with
   `lattice(Join)` or `po(Leq)` with such a value
 - FIXED: a tabled call with constraints (`active_tclp`) lost answers,
   or crashed the engine, when the garbage collector ran or
   the heap was moved while the projection hooks of its store ran
 - FIXED: `findall/3` and assert of a term with many variables could
   crash the engine or make a wrong copy, if the trail had to grow (e.g.,
   with a list of 5000 attributed variables) or, for attributed
   variables, if the heap was nearly full; programs with large `clpq` or
   `clpr` stores crashed, also with the search rules `sr/bf` and `sr/af`
 - FIXED: `findall/3` and assert of a term with more than about 245
   variables that appear several times could give the error "term too
   large in assert or record" (e.g., `length(L, 300), findall(L-L, true,
   _)`)
 - FIXED: `T =.. L` with a long list `L` (from about 90,000 elements)
   and `copy_term/2` of a structure with many arguments (from about
   150,000) could crash or give a wrong term when the heap had to
   grow
 - FIXED: a goal that refers to no visible predicate, when it is
   expanded at run time (by `call/N`, in toplevel queries), printed a
   "Bad module qualification" or "not defined" message; it now only
   does what the flag `unknown` says when it runs, e.g., in the
   toplevel, `predicate_property(lists:append(_,_,_), P)` with `lists`
   not imported fails with no message (GitHub #134)

ISO conformance:

 - CHANGED: the ISO predicates on characters are C builtins, next to
   their code versions: `char_code/2`, `atom_chars/2` and
   `number_chars/2` in `engine(atomic_basic)` (so available by
   default), and `get_char/1,2`, `peek_char/1,2` and `put_char/1,2` in
   `engine(io_basic)`; `library(iso_char)`, where they were written in
   Prolog, is removed, and with it `char_codes/2` (not ISO)
 - NEW: `open/4` takes the ISO options `type/1` (`text`, the default, or
   `binary`), `alias/1` (the alias names the stream until it is closed,
   in every predicate that takes a stream), `eof_action/1` (`error`, the
   default, `eof_code` or `reset`) and `reposition/1`; before, they were
   only in the `iso_strict` package
 - NEW: `stream_property/2`, `close/2` (with `force/1`) and
   `set_stream_position/2`, as ISO says, in `engine(stream_basic)`;
   before, they were only in the `iso_strict` package
 - NEW: the `open/4` option and stream property `bytes(Bool)` (whether
   byte input/output is allowed on the stream), and `set_stream/2`, to
   change `type/1` and `bytes/1` of an open stream (also of the
   standard streams)
 - CHANGED: a stream opened by `open/3,4` with no type, and the standard
   streams (`user_input`, `user_output`, `user_error`), are text
   streams, as ISO says: byte input/output on them (`get_byte/1,2`,
   `peek_byte/1,2`, `put_byte/1,2`) is `permission_error(input|output,
   text_stream, S)` (before, every stream allowed it).  Programs that
   read or write bytes open the file with `type(binary)`, or with
   `bytes(true)` to mix characters and bytes, or call
   `set_stream(S, bytes(true))` (e.g., on `user_output`).  The streams
   made by other libraries (pipes of `library(process)`, sockets,
   memory streams) still allow bytes
 - CHANGED: a stream opened with `type(text)` or `type(binary)` is an
   ISO text or binary stream: byte input/output on a text one, and
   character input/output on a binary one (including `read/1,2`,
   `write/1,2` and `display/1,2`), give `permission_error(input|output,
   text_stream|binary_stream, S)`
 - CHANGED: reading past the end of a stream whose `eof_action` is
   `eof_code` gives the end again (`-1`, `end_of_file`), and with
   `reset` (the standard streams) it reads again: so reading past the
   end of the standard input from a file or a pipe gives the end again
   (before, `permission_error(input, past_end_of_stream, S)`);
   `skip_code/1,2` stop at the end of such a stream
 - CHANGED: `current_input/1` and `current_output/1` give the standard
   streams as stream terms, as ISO says, not as the atoms `user_input`
   and `user_output` (an alias can still be given wherever a stream is
   expected); so `current_output(user_output)` fails: use
   `current_output(S), stream_property(S, alias(user_output))`.  With
   an argument that is not a stream they give `domain_error(stream,
   X)` (it was `domain_error(stream_or_alias, X)`)
 - CHANGED: `open/4` gives the ISO errors for its options: an unknown
   option is `domain_error(stream_option, Option)` (it was
   `domain_error(open_option_list, Options)`), a non-list is
   `type_error(list, Options)`; `open/3,4` with a wrong mode give the
   error about the mode (it was `domain_error(source_sink, File)`)
 - CHANGED: the I/O predicates give the ISO permission errors: reading
   from an output stream is `permission_error(input, stream, S)`,
   writing to an input stream `permission_error(output, stream, S)`,
   reading past the end of a stream `permission_error(input,
   past_end_of_stream, S)` (they were `access` and `modify`); in the
   forms without a stream argument (e.g., `get_code/1`) S is the current
   input (it was `[]`)
 - CHANGED: a stream argument that is an atom naming no stream raises
   `existence_error(stream, A)` (it was `domain_error(stream_or_alias,
   A)`), and `stream_property/2` fails for a closed stream (it raised
   an existence error), as ISO says for queries
 - CHANGED: `get_code/1,2`, `peek_code/1,2`, `get_byte/1,2`,
   `peek_byte/1,2`, `get_char/1,2` and `peek_char/1,2` check the
   argument that receives the input before reading, as ISO says (e.g.,
   `get_code(p)` is `type_error(integer, p)`, `get_byte(300)`
   `type_error(in_byte, 300)`, `get_char(1)` `type_error(in_character,
   1)`; before, they read and then failed); `put_code/2` and
   `put_byte/2` report an unbound argument before a wrong stream
 - CHANGED: `put_byte/2` does not count characters, as `put_byte/1`
 - FIXED: `write/2`, `writeq/2`, `print/2`, `printq/2`,
   `write_canonical/2`, `write_term/3`, `portray_clause/2` and
   `format/3` restore the current output when the write raises an
   exception (e.g., a wrong write option); `write/2` and the others
   also when it fails
 - NEW: the ISO evaluable `div/2` (integer division rounding toward
   negative infinity) and its operator, `op(400, yfx, div)`
 - NEW: write option `variable_names/1` (ISO Cor.3): writes variables
   with the given names (GitHub #91)
 - CHANGED: `number_chars/2` reads a list of characters as a number
   and unifies it with the first argument, also when that is bound (as
   in Cor.2): `number_chars(1, ['0','1'])` succeeds (it failed), and
   `number_chars(1, [a])` is a syntax error (it failed); `atom_chars/2`
   and `number_chars/2` check the elements of the list that are bound
   (`type_error(character, E)`, `type_error(list, L)`)
 - FIXED: `arg/3` gives a domain error for any negative position (it
   failed with big integers) (GitHub #129)
 - FIXED: `number_codes/2` and `number_chars/2` accept what `read/1`
   accepts: comments before the number, layout after the minus sign
   (GitHub #132), all the escapes in a character code (e.g.,
   `0'\\x41\\`, `0'\\7\\`) and the quote `0'''`
 - FIXED: `atom_codes/2`, `atom_chars/2`, `number_codes/2`,
   `number_chars/2` and `name/2` do not loop with a cyclic list; they
   raise `representation_error(term)` (GitHub #132)
 - FIXED: an option of `write_term/2,3` or `open/4` with an unbound value
   (e.g., `quoted(_)`, `type(_)`) gives an instantiation error (it was
   taken as `true`, or gave a domain error)
 - FIXED: the read options `variable_names/1` and `singletons/1` list
   the variables in the order of their first occurrence, as ISO
   requires; they were sorted by name (GitHub #23)
 - FIXED: `phrase/2,3` with a body that is not callable (e.g.,
   `phrase((1,@{2@}),[])`) raises `type_error(callable,1)` (it was
   `type_error(atom,1)`), and in a toplevel query `catch/3` catches it
   (the query was aborted) (GitHub #111); a body with `@{N@}` gives the
   same error written in the goal as through a variable (it failed, or
   crashed the engine when `@{N@}` came first)
 - FIXED: in a toplevel query, `phrase/2,3` with a body known only
   when the query runs (e.g., `K = [], phrase(K, L)`) failed (GitHub
   #104)
 - FIXED: `round/1` rounds halves up, as ISO defines it
   (`floor(X + 1/2)`): `round(-2.5)` is `-2` (it was `-3`)
 - FIXED: the ISO flag `char_conversion` exists (always `off`; `on` is
   a `domain_error(flag_value, ...)`)
 - CHANGED: `clause/2` returns the body in source form, as ISO says:
   goals of the predicate's module and control constructs unqualified,
   a goal G of another module M as `M:G`, a variable goal G as
   `call(G)` (it returned the compiled body: `'M:p'(...)`,
   `'basiccontrol:,'(...)`, and `rt_module_exp/6` for a variable
   goal); `retract/1` matches the body of its clause against that
   form (it matched only a compiled body, so a variable body or a
   variable goal did not match)
 - CHANGED: `clause/2`, `asserta/1`, `assertz/1`, `assert/1` and
   `retract/1` raise the ISO errors: `instantiation_error` for a
   variable head (`clause/2` and `retract/1` failed, `clause/2` with
   a message), and `type_error(callable, X)` for a head or a body goal
   X that is not callable, also inside control constructs (they
   failed, raised `type_error(clause, _)`, or added a clause that
   raised the error when called); `retract/1` of such a clause fails
   (it raised `type_error(atom, X)`)
 - CHANGED: on a static procedure, `clause/2` raises the ISO
   `permission_error(access, private_procedure, F/A)` (it raised
   `permission_error(modify, static_procedure, 'M:F'/A)`), and
   `asserta/1`, `assertz/1`, `assert/1`, `retract/1` and
   `retractall/1` raise `permission_error(modify, static_procedure,
   F/A)` (F was module-qualified, `'M:F'/A`)
 - CHANGED: `abolish/1` on a static procedure (compiled, consulted or
   built-in) raises the ISO `permission_error(modify, static_procedure,
   F/A)` (it removed it, a built-in included)
 - CHANGED: `op/3` and `current_op/3` give the ISO errors, in the ISO
   order: e.g., `op(max, xfy, ++)` is `type_error(integer, max)` (it was
   a domain error), `op(100, 200, [a])` `type_error(atom, 200)`,
   `op(100, xfx, [a|_])` an instantiation error; `current_op/3` checks
   its arguments (`current_op(1201, _, _)` is
   `domain_error(operator_priority, 1201)`, `current_op(_, _, 5)`
   `type_error(atom, 5)`; they failed)
 - CHANGED: an existence error for an undefined procedure has the ISO
   predicate indicator as culprit (`foo/0`, it was `'m:foo'/0`); the
   context keeps the module
 - FIXED: `subsumes_term/2` as in ISO Cor.2 when both terms share
   variables: `subsumes_term(X, f(X))` and `subsumes_term(f(X,X), f(_,X))`
   fail (they succeeded); the manual described it as an instance check
   (GitHub #84)
 - FIXED: `clause/2` and `retract/1` on a procedure that does not exist
   fail and leave it undefined (they made it dynamic: a later call
   failed instead of raising `existence_error`, and
   `current_predicate/1` found it); `retractall/1` still creates it, as
   ISO says
 - FIXED: `op/3` with `','` in a list of operators (e.g., `op(100, xfx,
   [a, ','])`) redefined `','`; it is `permission_error(modify,
   operator, ',')`, as for `','` alone
 - FIXED: the error handler prints the ISO `evaluation_error/1` (e.g.,
   `X is 1//0` at the toplevel printed "No handle found")
 - NEW: the `iso` package (ISO-Prolog plus Ciao functionality that
   does not conflict with it), and the `--iso` option of `ciaoc` and
   `ciaosh`; it is what `iso_strict` was, and `iso_strict` is meant for
   the strict mode of the standard.  The `iso` documentation describes
   the ISO levels
 - CHANGED: the `iso_strict` package (or compiling with
   `--iso-strict`) only restricts which predicates a module sees: the
   ISO predicates of the default dialect, which follow ISO (not, e.g.,
   `atom_number/2`, `length/2`, `format/2` or DCGs); flags, evaluable
   functors and stream, read and write options are not restricted yet.
   `library(iso_incomplete)`, its own versions of the I/O, atom and
   database predicates, is removed.  Its documentation lists the known
   differences from ISO; use the `iso` package for ISO-Prolog with Ciao
   extensions
 - FIXED: the default dialect (classic) has the ISO predicates
   `term_variables/2`, `subsumes_term/2`, `acyclic_term/1`,
   `callable/1` and `call/2..8`
 - CHANGED: the `iso` and `iso_strict` packages set
   `unresolved_preds` to `silent`, as the standard asks: a goal that
   refers to no visible predicate compiles with no message, and does
   what the flag `unknown` says when it runs (it was a compilation
   error).  See "Modules and the standard" in the `iso` documentation

Language extensions:

 - NEW: `pmrule`: predicates defined by pattern-matching rules
   (`Head, Guard => Body`; `?=>` for a rule that does not commit), whose
   heads match the call one way (they do not bind it); a call that no
   rule matches raises `error(no_matching_head, Name/Arity)` when every
   clause of the predicate is a `=>` rule, and fails otherwise
 - FIXED: `hiord`, `hiordx`, `statevars`, `loops`:
   `M:@{...@}` is the term `@{...@}` for the predicate `@{@}` of `M`, not a
   block (it was a "bad module qualification" error) or a predicate
   abstraction (`hiordx` ignored `M`, and `hiord` qualified with it the
   first goal of the body: qualify the goals of the body instead)
 - FIXED: `functional`: a relation can be qualified when
   arithmetic is evaluated (e.g., `arithmetic:(X > 2)`; it was a "bad
   module qualification" error)
 - FIXED: `functional`: the arithmetic in the arguments of `=:=` is
   not evaluated apart, as in the other comparisons, and `=:=`
   is `.=.` with `fun_eval arith(clpq)` or `arith(clpr)` (`#=` with
   `arith(clpfd)`)
 - FIXED: `sr/bf`, `sr/af`, `sr/bfall`, `sr/afall`: a variable as a goal
   of a body hung the compiler
 - NEW: `tabling`: the join of `lattice(Join)` and the order of
   `po(Leq)` can also be written as predicate indicators
   (`lattice(or/3)`, `po(leq/2)`; another arity is an error at compile
   time)
 - FIXED: `tabling`: answer subsumption with `lattice(Join)` at a single
   argument lost the value built by the join when it was neither the
   old value nor the new one (e.g., a term `or(Old, New)`), and kept the
   old one; with several lattice arguments, a call joined the answers
   of the table again, which nested the old values into the result
   (`or(or(a,or(a,b)),...)`) for a join that does not absorb them; and
   two moded declarations with `lattice(Join)` in one module (or two
   with `po(Leq)`) warned that the clauses of `tabling_rt:$agg_join/4`
   (or `$agg_leq/3`) were discontiguous.  Since the value built is now
   kept, a join that builds a larger term each time (`or(Old, New)`)
   does not terminate where the derivations have a cycle: see the
   documentation of `tabling` for what it needs of a join

Libraries:

 - FIXED: `variant/2` (`library(terms_check)`) gave wrong answers when
   both terms share variables: `variant(f(_,X), f(X,X))` succeeded and
   `variant(f(_,Y), f(Y,_))` failed; it does not bind attributed
   variables (their hooks were called). It is also faster
 - FIXED: `instance/2` (and `ask/2`) gave wrong answers when both terms
   share variables, as in `instance(f(_,X), f(X,X))`, and took small
   integers for variables, as in `instance(f(_,0), f(Y,Y))` (both fail
   now)
 - CHANGED: JSON (`library(pillow/json)`): a `\\u` escape is its code (a
   surrogate pair one code; it was the bytes of its UTF-8), and an
   unpaired surrogate is kept as its code (it was an error);
   `json_to_string/2` writes surrogates as `\\u` escapes, so that they
   read back
 - CHANGED: HTML (`library(pillow/html)`): a character code in a term is
   any code point (it was 0..255)
 - CHANGED: HTTP messages are bytes, the text in them characters: the
   header of requests and responses is decoded from UTF-8 when parsed
   and encoded when printed (`http_request_str/4`,
   `http_response_str/3`; a header byte that is not valid UTF-8 is
   0xDC00 plus the byte), and the content stays bytes; `html_string`,
   `json_string` and `string_` responses are sent in UTF-8, with the
   number of bytes as `Content-Length`; form values
   (`form_decode_value/3`, `form_encode_value/3`, `http_parse_form/2`,
   cookies, multipart field names, file names and values) are decoded
   from and encoded to UTF-8 (they were bytes); `fetch_url/3` gives the
   content as bytes, as before, and its users (e.g., `provrml` and
   the `check_links` example of PiLLoW) decode it
 - CHANGED: `format_to_string/3` and `sformat/3` give code points;
   `writeq/1` writes each character of a string literally if
   `printable_char/1` accepts it (any code point, not only those below
   256); `pg_code_url/4` takes code points and encodes their UTF-8
 - REMOVED: `copy_stream/3` of `library(stream_utils)` (it copied
   bytes): `file_to_string/2` and `write_string/1,2` copy a text file
 - NEW: `clpq`, `clpr`: `@{@}/1`, which posts constraints written with the
   ISO comparison operators (`@{2*X+Y =:= 10, X >= 1@}`; only for
   compatibility, as `statevars`, `loops`, etc. use `@{...@}` for blocks:
   the dot operators are recommended), and `entailed/1`
   and `dump/3` as the standard names of `clpq_entailed/1` (or
   `clpr_entailed/1`) and `dump_constraints/3`, as proposed in PIP 0113
   (P11); `clpq_entailed/1` and `clpr_entailed/1` also accept a single
   constraint, on which they failed
 - CHANGED: `clpq`, `clpr`: unifying a constrained variable with a term
   that is not a number does not evaluate the term: it fails if the
   value of the variable is known, and otherwise raises
   `type_error(number, T)`, as in `clpfd` (`clpr` evaluated it, e.g.,
   `X .>. 3, X = 2+3` gave `X = 5.0`, or raised an error of `is/2`, and
   `clpq` failed); to equate it with an expression, use `.=.`
 - FIXED: `clpq` and `clpr` can be used by different modules of one
   process: once both were loaded, both solvers ran on every binding of
   a constrained variable, which gave extra or wrong solutions (or
   none); now each solver acts only on its own variables, and answers
   and `dump_constraints/3` give the constraints of both; a variable of
   one meeting one of the other (unified, or given a constraint of the
   other solver) is an error (`permission_error`, which gives the
   unification and the constraints of both variables)
 - FIXED: `clpq`, `clpr`: `sup/2`, `inf/2`, `maximize/1` and `minimize/1`
   of an expression (e.g., `sup(2*X+Y, S)`), which failed if it was not a
   variable
 - FIXED: `clpq`, `clpr`: a constraint with the dot operators on a
   variable bound to an expression at run time gave a wrong answer
   (`E = 1+2, X .=. E` gave `X = 1+2`), failed, or raised an error
   (`X = A+B, X .=. 3` in `clpr`); the compiled constraints now give
   the answers of `clpq_meta/1` (or `clpr_meta/1`)
 - FIXED: `clpq`, `clpr` with `sr/bf` and `sr/af`: a constraint store
   copied by these packages at each step could make later constraints
   fail wrongly (its linear forms lost their order)
 - IMPROVED: `clpq`, `clpr`: qualified constraints with the dot operators
   (`clpq_meta:(X .>. 3)`) are compiled, as the unqualified ones
 - NEW: `clpfd`: `fd_var/1`, `fd_dom/2`, `fd_size/2`, `fd_min/2` and
   `fd_max/2`, with `fd_inf/2` and `fd_sup/2` as synonyms, as proposed in
   PIP 0113 (P9); domains, also in attribute goals, nest their unions
   to the left (`1..3\\/5\\/7..9`)
 - NEW: `clpfd`: FD expressions accept `//`, `div/2`, `mod`, `rem`,
   `min/2`, `max/2`, `abs/1` and `^`, as proposed in PIP 0113 (P7);
   `abs/1` and even powers prune their argument to two intervals
   (`abs(X) #= 3` gives `X in -3\\/3`), and `//` and `div/2` by a constant
   their dividend; a divisor of 0 makes the constraint fail
 - NEW: `clpfd`: reified constraints and the propositional connectives
   of PIP 0113 (P3), `#\\` (negation), `#/\\`, `#\\/`, `#\\` (exclusive
   or), `#==>`, `#<==` and `#<==>`, with `#=>`, `#<=` and `#<=>` as
   synonyms (priorities from 760 for `#<==>` down to 710 for the
   negation); the six relations and `in/2` can be reified (e.g.,
   `(X #= 1) #<==> B`)
 - NEW: `clpfd`: labeling options for the order of the variables,
   `forward` (the default), `backward` and `inout` (from the middle
   out), which also decides how `ff`, `ffc`, `min` and `max` break ties
   (thanks to Paula Corral); `minimize/2` and `maximize/2` are
   documented
 - CHANGED: `clpfd`: a malformed domain in `in/2` raises
   `domain_error(clpfd_domain, D)`, and unifying an FD variable with a
   non-integer `type_error(integer, T)` (both printed a message and
   failed); `in/2` accepts `inf` and `sup` bounds (also in unions) and
   evaluates ground arithmetic in bounds (`X in 0..N-1`)
 - CHANGED: `clpfd`: a term that is not an FD expression raises
   `type_error(evaluable, F/N)` (e.g., `X #= 7/2`), and a float
   `type_error(integer, F)`, instead of failing; FD expressions accept
   unary minus, and a variable bound to an expression when the
   constraint is called, in compiled code as at run time (e.g.,
   `A = X+Y, A #> Z`)
 - FIXED: `clpfd`: the labeling options `ffc` and `random_variable/1`
   failed, `random_value/1` raised an error, `enum` ignored `down`, and
   labeling a variable with an infinite domain looped (it now raises an
   instantiation error); an unknown option raises
   `domain_error(labeling_option, O)` (was `label_option`)
 - FIXED: `clpfd`: multiplication failed with negative factors (e.g.,
   `X #= -2*Y, Y = 2`, or `X #= Y*Z` with `Z` in `-3..3`), and raised
   `type_error(evaluable, inf/0)` with unbounded ones (`X #= Y*Y,
   Y = 3`); the bounds of products and quotients are computed with
   interval arithmetic, which also prunes more with constant factors
   (a cryptarithmetic puzzle runs in less than half the time)
 - FIXED: `clpfd`: `minimize/2` and `maximize/2` find the optimum
   whatever its value (they only searched from 0 to 99999), raise an
   instantiation error if the variable is left unbounded, and no longer
   loop when the goal ends with a unification that the bound rejects
 - IMPROVED: `clpfd`: the attribute goals of FD variables, as given by
   `copy_term/3` and in the answers of the toplevel, include the
   constraints posted on them, not only their domains, so that calling
   them constrains a copy as the original (e.g., `A #= B+1`, which was
   lost); they include the variables related to those copied
 - IMPROVED: `clpfd`: `abs(X-Y) #\\= C`, with `C` an integer when it
   is called, removes from the domain of `Y` the values at distance
   `C` of `X` as soon as `X` is known, and conversely.  In compiled
   constraints, a variable equal to an expression of `+`, `-` and `*`
   whose variables are integers when it is called (e.g., `D1 #= D0+1`)
   gets its value, with no constraint posted
 - NEW: `unittest`: the test command `xfail` marks a test as
   expected to fail; it still runs, and counts as XFailed if it fails
   (with no details shown) or as XPassed if it passes, apart from the
   passed and failed tests: neither makes the status of `run_tests/3`
   nonzero.  The term of `stats(Stats)` has two more arguments, the
   number of XFailed and XPassed tests
 - FIXED: `unittest`: tests at the same lines of a module and of a file
   that it includes have each their own results (they shared them, and
   were counted twice: a failure in one showed in both)

Toplevel:

 - CHANGED: a query that starts with goals that load code or declare
   predicates (`use_module/1,2`, `ensure_loaded/1`, `consult/1`,
   `compile/1`, `[File|Files]`, `use_package/1`, `multifile/1`,
   `dynamic/1`, `data/1`) runs them first, as directives, and then the
   rest, so the rest can use what they load or declare, e.g.,
   `?- use_module(library(lists)), lists:append(X, Y, [a]).`; before,
   the whole query was resolved before it ran, and such calls failed
   (or, for a predicate exported by two loaded modules, called the one
   imported before the query); only for such goals at the start of a
   query (see "Shell interaction" in the toplevel manual)
 - IMPROVED: the culprit of permission errors is written with its
   operators (`lists:append/3`; before, `/(lists:append,3)`)

Builder and installation:

 - FIXED: the boot (e.g., `./ciao-boot.sh configure` from new sources)
   failed where `diff` has no `-x` option, e.g., in Alpine Linux (the
   `diff` of BusyBox): each stage of the compiler seemed to differ from
   the one before, and the boot stopped with "the compiler does not
   reach a fixpoint"; the stages are now compared with `cmp`, only on
   the files of the bootstrap (thanks to Manuel Hermenegildo)
 - FIXED: in Alpine Linux (musl), making an executable with foreign
   code (e.g., `rundaemon`, when building Ciao) printed "Error
   relocating ...: symbol not found" for each symbol of the engine that
   its library uses (harmless: the engine provides them when it loads
   the library), and a library that it needs and that is not found was
   not reported; the standard error of `ldd`, where the `ldd` of musl
   writes both, is now read, not shown

Ciao emacs mode:

 - FIXED: Emacs 31 warned that the files of the mode (and others that
   Ciao loads into Emacs) had no `lexical-binding` cookie, when
   building and when loading them: they now use lexical binding; the
   commands in the manual of the mode no longer show a `(fn ARG)` line

Other bundles:

 - CHANGED: `ciao_java`: a Java string is the list of its code points
   and back (`PLList(String)`, `PLString.toPLList()`, `toPLString()`,
   string arguments of methods; they were bytes of the platform
   encoding, or chars below 256); the sockets carry the fast format
   version `D` as bytes (they were read and written as text in the
   platform encoding)
 - FIXED: `tclp`: `t_clpq` and `t_clpr` can be used by different
   modules of one process (the hooks of each solver also took the calls
   and answers of the other, and answers were lost)

## [1.26.0] - 2026-12-01

Upgrading: build from a clean state once.  From a tree built before
1.26, use `./ciao-boot.sh emergency-clean` (a shell script that removes
`build/`; `distclean` would run the builder of the old tree) and remove
`build-boot/`, no longer used, by hand, then configure and build again,
e.g., `./ciao-boot.sh local-install`, giving your configure options
again (the configuration is removed too); later, `./ciao-boot.sh
distclean` does the same.
The formats of `.itf` and `.po` files, the bundle registry and the
bundle hooks changed; later changes of the compiled formats compile
every module again by themselves (see "one version" below).

Compiler:

 - CHANGED: parametric `modedef` declarations take the property first:
   `+(T)` now expands to `+(T,X)` instead of `+(X,T)`; user-defined
   modes with arguments must be declared as e.g.
   `:- modedef +(P,A) : (nonvar(A),P(A)).`
 - FIXED: an unknown declaration was reported as an error but the
   compilation went on (the declaration ignored); it now stops the
   compilation of its module
 - FIXED: when only an included file changed and the change brought in
   a different module (e.g., a `use_module` under `:- if`), the first
   recompilation failed with "undefined in source" or did not load the
   new module
 - FIXED: when only an included file changed so that the module no
   longer imports another one that does not compile any more (e.g., a
   `use_module` under `:- if` on a configuration fact of a bundle just
   disabled), every build failed on that module and never compiled the
   includer again
 - CHANGED: `.itf` and `.po` files have one version: a file of another
   version is compiled again from its source (a `.po` of another
   version was refused when loaded, "wrong .po version", and never
   compiled again)
 - CHANGED: conditional compilation: `:- compilation_fact((H :- fail))`
   declares `H` with no clauses (a condition that calls it is false; a
   call to an undeclared name is an error), and `defined(F/N)` means
   that `F/N` has a clause; the errors of conditional compilation (a
   condition that cannot be evaluated, `:- endif` without `:- if`, end
   of file inside a block) stop the compilation of the module (before,
   the condition was taken as false)
 - CHANGED: a compilation module (e.g., the translation of a package)
   that has errors is reported once and stops the compilation of the
   file that loads it, also in the toplevel (its hooks are not
   installed); before, the compiler could stop with an existence error
 - FIXED: a build from an empty cache could fail with syntax errors or
   unknown declarations, and a compiler session with "imported
   predicate ... not exported", when a compilation module loaded in the
   middle depended on a file being compiled
 - FIXED: the `.po` of a module could repeat the meta-predicate data of
   its module (e.g., 150 to 324 clauses for the 33 declarations of
   `basic_props`), depending on the other modules compiled in the same
   session; it is now the same however it is compiled
 - NEW: the doc declarations of each module are kept in a separate
   `.docdecl` file (written with the `.asr`), read by LPdoc only when a
   reexport needs them
 - FIXED: the `pp` package did not clean its internal state between
   compilations
 - FIXED: assertion normalization looped on a conjunction with a
   variable conjunct
 - FIXED: `ciao build` did not compile again a module when only a file it
   includes changed (e.g., a generated `*_config_auto.pl`); the same for
   `.asr` files
 - FIXED: a module was not compiled again when a module it imports
   changed (since 1.21): e.g., the imported module stopped exporting a
   predicate, declared it a meta-predicate, or changed a declaration in
   its interface; the same through reexports, for modules loaded with
   `use_module/1` at run time, and for a module whose compilation
   module (e.g., the translation of a package) imports a module that
   changed, which before was compiled again only by a later build.
   Importers are compiled again only when the interface of the module
   they import changes (what they read from it: exports, declarations,
   reexports), not on every change of its source; included files and
   compilation modules still go by the time of their sources
 - NEW: a multifile predicate that its module exports belongs to that
   module: its importers call it as any imported predicate (no
   multifile declaration), and add clauses to it with a head qualified
   by the owner, `owner:area(S, A) :- ...`, also when it is reexported;
   data and dynamic ones too.  A qualified head that names no such
   predicate is an error (it defined a local `(:)/2` silently).
   Non-exported multifile predicates are unchanged
 - NEW: clause translations may write such qualified heads, checked
   and declared as those in the source (the multifile declaration
   before the first clause, with the owner's dynamic mode); and report
   errors with `translation_error/1` (`library(compiler/c_itf)`), with
   the lines of the clause: the module is not compiled (before, clause
   and goal translations had no way to stop it)
 - NEW: a clause translation may answer `clauses(L)`, a list of
   clauses, possibly empty, instead of one clause (`expand_clauses/6` in
   `library(compiler/translation)`, `module_expansions/6` in
   `library(compiler/c_itf)`); the compiler, CiaoPP and LPdoc read each
   of them
 - FIXED: loading a module at run time (`use_module/1`, the toplevel,
   the builder's bundle hooks) whose reading reports an error, and that
   imports a module with a package not loaded yet, stopped with "Bad
   module qualification" instead of reporting the error
 - FIXED: fsyntax: a functional head qualified by a module,
   `owner:area(S) := ...`, or dotted (with `read_infix_dot`),
   `a.b(X) := ...`, puts the result in the predicate (the result went
   into the qualification or the dot: a local `:/3`, or a dot with
   three arguments)
 - FIXED: a module whose `.itf` names a module that no longer exists
   (e.g., removed with its bundle) stopped the build with "not found"
   instead of being compiled again from its source
 - NEW: `ciaoc --no-header`: executables without an exec header (run as
   `ciaoengine ARGS -C -b Exec`)
 - NEW: `ciaoc --car` makes a C+bytecode archive (a car: a directory
   with the C and the bytecode of a program or an engine, and the
   intermediate results of their build), used to build executables and
   engines natively; with `--emit c`, only the generated C (and the boot
   archive), with no native build; `--car-clean` cleans one.
   `--absmach` selects the abstract machine of the compilation (an
   engine name or the directory of an engine car), and `--absmach-opts`
   the C defines of the engine that a car builds; `--target`
   (`<arch>-<os>`, e.g., `x86_64-linux`, `wasm32-emscripten`) and
   `--debug-level` select the native build of the engine, for `--car`
   and `-S`
 - CHANGED: `ciaoc -SS EngCfg` is gone: use `-S` with `--target` and
   `--debug-level`; the options `-l` and `-ll` (executables that load
   modules lazily) and `-na` (an internal flag) are gone too
 - IMPROVED: `ciaoc -h` shows the options in sections, common ones
   first and advanced ones after them
 - IMPROVED: the compiler compares modification times with the
   precision of the file system (microseconds, instead of seconds): a
   source changed in the same second in which it was compiled is now
   compiled again (also for loaded modules, foreign libraries and
   LPdoc); new `modif_time_us/2` and `modif_time0_us/2` in
   `library(system)`

Engine:

 - CHANGED: a program whose standard output or error is a pipe that
   nothing reads any more (e.g., `prog | head -1`) ends at its next
   write, as by SIGPIPE (exit status 141 in a shell), with no error
   message; it raised `resource_error(undefined)`, which programs that
   keep writing after errors (e.g., the toplevel) could not get out of.
   Writes to other pipes and to sockets still raise the error
 - CHANGED: a failed flush raises the same error as a failed write: in
   `flush_output/0,1` (they printed a message and succeeded) and in the
   flush after each output on a stream that is not a regular file (it
   was ignored: e.g., on Linux, writes to a pipe to a process that had
   exited were lost with no error); errors on a terminal are still
   ignored
 - FIXED: reporting an exception with no handler failed again, without
   bound, when `user_error` could not be written (e.g., a closed pipe);
   it is reported once, or not at all
 - CHANGED: the engine checks the version of each `.po` of an
   executable before anything runs, and refuses one it cannot run with
   an error naming the file and both versions (exit status 70); before,
   it failed silently
 - CHANGED: queries from C (`ciao_query_begin_term_s()` and the like):
   an exception not caught inside the query, or `abort/0`, makes the
   query fail (it could be caught by a `catch/3` of the Prolog code
   below the C caller, which then ran inside the C call, and the query
   looked successful); `halt/1` inside a query exits the process with
   its status, as in an executable; an abort after a query restarts the
   program (it exited with status 0)
 - CHANGED: `ciao_boot_lib(ctx, &status)` returns true only if the start
   of the program completed (a `halt(0)` during it also counts as not
   completed), with its exit status; the `NAME_open()` of a library
   made with `ciaoc --lib` returns `NULL` when the start fails (the host
   went on with an engine half started)
 - FIXED: a fault in the C host of a library image, after the start,
   looped forever (segmentation violation, then bus errors); it is
   reported and the process is killed by the signal
 - FIXED: executables failed at startup without `HOME` (e.g., under `env
   -i` or in a daemon): the home directory is `HOME`, else `APPDATA`
   (Windows), else that of the user's passwd entry; the default
   workspace `~/.ciao` is used only when there is one
 - IMPROVED: reading `.po` files is about 25% faster; with the
   executables that load bundle modules at run time, `ciaopp -h` starts
   in 126 ms instead of 142 ms
 - IMPROVED: `sort/2` and `keysort/2` implemented in C (Powersort,
   adaptive, O(n) on already sorted data): about 10x faster on average,
   13-17x on integer/variable lists, 3.4x on atom lists
 - IMPROVED: garbage collection no longer takes time quadratic in the
   depth of a recursion that keeps no permanent variables and leaves a
   choicepoint at each level (e.g., one collection under 40,000 such
   frames: from 1,630 ms to 1.4 ms)
 - NEW: in-memory streams: `open_buf_read/2` (input stream over a list
   of bytes), `open_buf_write/1` and `buf_stream_contents/2`; they are
   byte oriented and work with all the usual stream predicates
 - NEW: pipes in memory: `open_buf_pipe(In, Out)`, what is written on
   `Out` is read once, in order, from `In` (the bytes read are
   dropped); a read that finds no data calls the feeder of the pipe
   (`set_pipe_feeder/2`), and `set_pipe_drainer/2` takes what is
   written on each flush and at the close; `pipe_writer/2`.  The
   terminal of the WebAssembly engine is such a pipe
 - NEW: configure flags to select the engine features to build:
   `--core:tabled_execution=freezing|no` (tabling support; default
   `freezing`), `--core:frozen_segments=yes|no` (needed by tabling;
   costs 6-7% on backtracking-heavy code when compiled in) and
   `--core:tries=yes|no` (term tries, needed by tabling and
   `library(tries)`); setting them to `no` gives a smaller engine
 - IMPROVED: faster output of repeated characters (`tab/2`, `~Nc` in
   `format/2`)
 - FIXED: `X*X` gave a wrong (negative) result for negative bignums
 - FIXED: `current_stream/3` crashed when pipes or other unnamed streams
   were open; it reports a pipe with its file descriptor and a memory
   stream with `[]` (as documented), so `stream_property/2` works on
   pipes again (e.g., `set_stream_position/2` on a pipe raises a
   permission error)
 - FIXED: sockets: reading after end of stream reports `end_of_file` as
   for files, waiting for input on sockets, and writing to a socket no
   longer flushes all open streams
 - IMPROVED: `fast_read/1` (which reads `.itf` files) locks a file stream
   once per term instead of twice per byte (macOS and glibc)

ISO conformance:

 - NEW: arithmetic: `max/2`, `min/2`, `(^)/2`, `xor/2` (also as an
   operator), `pi/0`, `tan/1`, `asin/1`, `acos/1`, `atan2/2`;
   `type_error(evaluable, Name/Arity)` for unknown functions; ISO
   `^/2` with negative exponents (e.g., `2^(-1)` is a type error,
   `1^(-1)` is 1), and `max/2` and `min/2` on mixed integer/float ties
   independent of the argument order
 - CHANGED: `number_codes/2` and `number_chars/2` accept leading
   layout, `0x`/`0o`/`0b` prefixes and `0'c` character codes (including
   escapes such as `0'\\n`), and raise `syntax_error(illegal_number)` on
   malformed input instead of failing (`number_codes/3`, with a radix,
   still fails)
 - IMPROVED: ISO argument checking and error terms (instead of silent
   failure or non-ISO errors) for `set_prolog_flag/2`,
   `current_prolog_flag/2`, `sub_atom/5`, `abolish/1`,
   `current_predicate/1`, `char_code/2`, `atom_chars/2`,
   `number_chars/2`, `atom_length/2` (negative length), `clause/2`,
   `asserta/1` and `assertz/1` (non-callable body), and the result list
   of `findall/3`, `bagof/3` and `setof/3`
 - NEW: `double_quotes` flag (`codes` (default), `chars`, `atom`, and
   the experimental `string`; `read_string_data_type` is deprecated);
   `debug` flag; `max_integer` and `min_integer` are read-only flags
   that fail (integers are unbounded)
 - NEW: stream repositioning: `set_stream_position/2`, the `position/1`
   and `reposition/1` stream properties, and `open/4` with
   `reposition(true)` raises a permission error on non-repositionable
   devices
 - FIXED: a cut in the condition of an if-then-else or inside `\\+` is
   local to it, both in compiled and in meta-called code (where it was
   rejected before); a variable in a goal position bound at run time to
   a control construct is expanded at run time, and `call/1` of a
   non-callable term raises `type_error(callable, _)`
 - IMPROVED: `iso_strict` package: atom and character predicates
   (`atom_codes/2`, `atom_length/2`, `sub_atom/5`, `atom_concat/3`,
   ...) count characters (UTF-8 code points) instead of bytes;
   `close/2` with `force(true)`; `current_input/1` and
   `current_output/1` on closed streams; `clause/2` with the logical
   update view; `abolish/1` restricted to dynamic predicates
 - IMPROVED: the ISO conformance suite (`iso_tests` bundle): tests are
   tagged by role (`[ISO]`, `[XFAIL-ISO]` for intentional divergences,
   `[Ciao]`) and provenance, and `ciao test iso_tests` runs conformance
   and divergence tests separately; all current conformance tests pass

Language extensions:

 - IMPROVED: tabling is part of the engine and much faster, with
   smaller answer nodes; garbage collection works during tabled
   execution (no more oversized fixed stacks), table memory and the
   generator stack grow on demand, and deeply nested tabled calls no
   longer overflow the local stack
 - NEW: tabling: per-table abolish (`abolish_table/1`,
   `abolish_table_pred/1`, `abolish_module_tables/1`); moded tables are
   answer subsumption (`library(tabling/lattice_ops)`), with several
   aggregated positions folded componentwise, and moded `min`/`max`
   tables no longer use answers that a better one has superseded;
   `:- table Spec as variant` is accepted, and unsupported features
   are refused at compile time with the reason
 - FIXED: tabling: crashes when loading a module whose tabled predicate
   clashed with an internal name, on answers or keys with long lists,
   and on a tabled call in a module whose compilation aborted
 - NEW: `xsyntax` extensions (`loops`, `hiordx`, `statevars`) can be
   used in toplevel queries
 - FIXED: `xsyntax`: state variables in higher-order calls inside loops;
   sentence expansions producing ill-formed lists (broke composition
   with other expansions such as doccomments)
 - IMPROVED: `id` package (iterative deepening) rewritten: fixed lost
   solutions, option-based control (`iterative_opts/1`,
   `iterative/2`), `call_depth` and `steps` metrics, new `sr/idall`
   package
 - FIXED: rtchecks: extra period in run-time check error messages

Libraries:

 - NEW: `library(tries)`: variant-keyed term sets and maps over the
   engine term tries (`trie_new/1`, `trie_insert/2,3`, `trie_lookup/3`,
   `trie_contains/2`, `trie_count/2`, `trie_gen/2,3`, ...)
 - NEW: `library(random_utils)`: random permutations, random and
   pseudo-random enumeration, and `clause_rnd/2` (randomized
   `clause/2`)
 - IMPROVED: `format_to_string/3` and `read_from_atom/2` use in-memory
   streams (no temporary files or pipes; large inputs no longer
   deadlock)
 - FIXED: `writeq/1` with `write_strings` split UTF-8 sequences
   containing the bytes 0x85 or 0xA0 (the output could not be read
   back); `read_from_string` with quoted atoms
 - FIXED: `sha1/2` returned a wrong digest; it now returns the 40
   hexadecimal digits
 - IMPROVED: `pretty_print`: `comment_true/1` and `base_indent/1`
   options, fewer parentheses in disjunctions
 - CHANGED: `hiordlib:minimum/3` requires a non-empty list
 - IMPROVED: `markdown` (used by LPdoc): blockquotes, tables,
   horizontal rules, `--`/`---` as en/em dashes, nested emphasis,
   attributes in code blocks, `\\subtitle` and `\\author` lines, and
   several parsing fixes
 - NEW: `openpg:pg_code_url/4` builds Ciao playground URLs for code
 - FIXED: `fsmemo`: tasks whose output did not change were rerun on
   every build; tasks can declare extra files they write
 - CHANGED: `system:find_executable/2` only finds executable files that
   are not directories (it accepted any existing path), and looks up a
   name without a directory only in `PATH` (not in the current
   directory)
 - CHANGED: `mkpath/1,2` are in `library(system)` (the mode as for
   `make_directory/2`); `library(system_extra)` no longer has
   `mkpath/1,2,3` and `mkpath_mode/1,2,3`, and its `relpath/3` is
   `path_relative_to/3` in `library(pathnames)`
 - NEW: `update_file/2` in `library(stream_utils)`: writes a file only
   if its contents change (an unchanged file keeps its time)
 - NEW: `optparse`: `:- option_section(Title)` groups the options that
   follow it in the help
 - FIXED: `json`: `string_to_json/2` decodes `\\uXXXX` escapes (and
   surrogate pairs) and `\\/` (they were taken as plain characters), and
   `json_to_string/2` writes control characters with hexadecimal digits
   (e.g., code 11 was written as `\\u000;`, which `JSON.parse` rejects)
 - CHANGED: `library(foreign_compilation)`: `compiler_and_opts/2` is now
   `c_compiler_and_opts/2`, with `cxx_compiler_and_opts/2` for C++
 - FIXED: `clpq` and `clpr` constraints in clauses executed by the
   search rule packages `sr/bf`, `sr/bfall`, `sr/af` and `sr/afall`
   raised existence errors (`.=./2`, etc.); a constraint called as a
   goal (also through `call/1`) is now translated when it is called,
   as by `clpq_meta/1`
 - FIXED: `clpfd`: a constraint called as a goal (through `call/1`, or
   in clauses executed by the search rule packages) failed when its
   expressions had a subtraction or the product of an integer and an
   unknown (e.g., `call(X #= Y - 1)`, `call(2 * X #= 6)`)
 - NEW (experimental): `library(objtraits)`, traits for objects given
   by a datum, with nested objects and maps of elements; the bundle
   hooks are written with it; it aims at replacing `library(traits)`

Toplevel:

 - FIXED: `ciao` uses `rlwrap` only when stdin and stdout are terminals
 - FIXED: once `clpq` or `clpr` had been loaded, the answers of `clpfd`
   (also in answers with variables of both) showed the attributes of
   the variables (`_G attributed range(10,[(4,10)])`) instead of their
   domains (`X in 4..10`); also in `dump_constraints/3`
 - IMPROVED: the constraints of answers are written with spaces around
   their operator (`X .=. 3.0`, `X .>. 3`; before, `X.=.3.0`), as
   bindings are (`X = 3`)

Builder and installation:

 - NEW: lock files pin the commits of fetched bundles: `ciao fetch` and
   `ciao get` use `ciao.lock` at the root of the Ciao sources if it
   exists (e.g., in a snapshot of Ciao), or the file given with
   `--lock=File`; `--no-lock` uses none; bundles not in the lock file
   are fetched from their master branch (with a note)
 - CHANGED: `ciao fetch` and `ciao get` fetch bundles by default from
   the same place as the Ciao sources (next to the `ciao` git remote of
   the system); they also accept git repository URLs ending in `.git`
 - NEW: configure checks what bundle flag values need (other flag
   values, source directories) and lets bundles refuse flag
   combinations they cannot build; such configurations are reported
   and not saved
 - IMPROVED: local installations: building the documentation registers
   the info manuals in `build/doc/dir`, usable without `ciao install`;
   images of manuals are installed with them
 - FIXED: the engine build tracks header dependencies (a header change
   or a reconfiguration could link stale objects); foreign code
   (`use_foreign_source`) is compiled with the optimization and warning
   options of the engine, and C sources (and the gluecode) also with
   its C standard and C-only warnings (`-std=gnu11
   -Wstrict-prototypes`), but not C++ sources (`.cc`, `.cpp`, `.cxx`,
   `.c++`), which get the compiler's default standard; rebuilding after
   a source file moved or was renamed; build scripts work with the
   uutils coreutils of Ubuntu 25.10
 - CHANGED: the engine configuration no longer defines the OS macros
   `LINUX`, `DARWIN`, `EMSCRIPTEN` and `BSD`: foreign code tests the
   compiler's `__linux__`, `__APPLE__`, `__EMSCRIPTEN__` and
   `__FreeBSD__`, `__NetBSD__`, `__OpenBSD__`, `__DragonFly__` instead
   (`emscripten.h` defines `EMSCRIPTEN` as deprecated, and code that
   tested it after including that header got warnings; `<sys/param.h>`
   defines `BSD`, also on macOS); `Win32` and `Solaris` are still
   defined
 - FIXED: a builder command whose bundle hook runs queries in ciaosh
   (e.g., `ciao test`) exited with status 0 when one of the queries
   threw an exception or failed (e.g., a test hook passing an option
   unknown to unittest); the tests of ciao_java, ciao_python and
   ciaopp_llvm now fail when a test fails
 - CHANGED: the version of Ciao is only in `core/Manifest/Manifest.pl`
 - CHANGED: GitHub release tags with `-` (e.g., `v1.26.0-rc.1`) are
   published as pre-releases
 - IMPROVED: for Ciao maintainers: `ciao publish` rewritten (exports
   with merges, private staging and public sides, snapshots of all
   bundles with a `ciao.lock`, releases as snapshots), and a new
   `ciao deploy` for the web site
 - CHANGED: `configure` is incremental: the flags given are recorded for
   each bundle and given again in its next configurations; `--fresh`
   gives the previous behavior and `--unset <flag>` forgets one
 - CHANGED: the bundle registry (`build/bundlereg`) stores no paths to
   bundles: each workspace has a bundle search path (its `bndls/`
   catalog, then its top level) where bundles are found by name, so a
   built workspace can be moved (and a bundle moved between `bndls/`
   and the top level) without a rescan; bundle names come from the
   Manifest, and only `bndls/` at the top of a workspace is a catalog.
   After updating, run `./ciao-boot.sh boot-rebuild` and then a build
 - IMPROVED: the bundle registry stores the dependencies of each bundle
   with their properties (e.g., `optional`, `host`, `fragment`); the
   groups of a host and its fragments, `ciao update` and `ciao get`
   read them from the registry instead of reading the manifests
 - IMPROVED: the bundle registry is written again only for the bundles
   whose `Manifest.pl` changed; `ciao build`, `install` and `configure`
   of a bundle rescan only that bundle and the bundles it depends on in
   its workspace (e.g., `ciao build --bin core` reads one manifest
   instead of all of them); `ciao rescan-bundles` still writes the
   whole registry again
 - CHANGED: bundle hooks (`Manifest/<bundle>.hooks.pl`, package
   `ciaobld(bundlehooks)`) are the clauses whose head is a hook (a
   member of the traits grouped by the alias `bundledef`, defined in
   the builder module `bundledef_traits` with `library(objtraits)`):
   `H` for the bundle and `I.H` for its item `I` (declared by a block
   `I @{ ... @}`, `I @{@}` with no hooks, or by the manifest; blocks
   nest);
   configuration flags are `flag(Name) @{ ... @}` blocks, and foreign
   dependencies that the builder can download and build
   `foreign_dep(Lib) @{ ... @}` blocks, also for commands and npm
   packages from the system (was the multifile
   `m_bundle_foreign_dep/4`; see below); a hook of a bundle is called
   as `(B as bundledef).H`.  An unknown hook or
   property is an error with its lines.  The old form
   `'$builder_hook'(H)` is an error, `:- bundle_flag(Name, Props)` and
   `:- def_third_party(Lib, Props)` are unknown declarations, and a
   hooks module that does not compile stops the build.  See "Bundle
   hooks" in the reference manual
 - NEW: `ciao configure --disable B` and `--enable B` (repeatable)
   switch bundles off and on, without removing anything, before the
   bundles are configured; the choice is kept until changed, or until
   a `distclean` of the bundle (as the flags given to configure).  A disabled bundle is not loaded (its modules
   are not visible, `has_B` does not hold for the bundles that depend
   on it); the builder lists it (`ciao list`), configures it, cleans
   and uninstalls what an earlier build left, and skips it for every
   other command.  `--disable` refuses a bundle that an enabled bundle
   requires (not `-[optional]`), and `--enable` one that requires a
   disabled bundle; each error prints the options for the whole chain.
 - NEW: the bundle hook `can_enable(R)` (`yes` or `no(Why)`): whether
   the bundle can be enabled here (e.g., Java is installed), asked
   after its flags are configured.  `configure` asks it for the
   bundles that it names, those given a flag on the command line, and
   those not configured yet: with `no(Why)` the bundle is disabled,
   with the bundles that require it, each with its reason; a disabled
   one is enabled when it can be.  A bundle given `--enable` that
   cannot be enabled is an error, with the reason.
 - CHANGED: the configuration flag `enabled` is gone: `ciao_java`,
   `ciao_python`, `ciao_emacs`, `mathematica` and `persdb_mysql`
   define `can_enable/1` instead, the bundles with foreign
   dependencies (e.g., `ciao_gsl`, `ciao_ppl`) are enabled when they
   can be obtained (see `L.origin` below), and a disabled bundle is not
   built at all (before, only its foreign part was skipped).  The dummy
   bindings of `ciao_gsl` and `ciao_ppl` and the declaration
   `:- foreign_dep_flags` (with its options `allow_dummy` and
   `bindings_name`) are gone: a dependent declares the dependency
   `-[optional]` and guards its code with `:- if(has_B)`.
   `--B:enabled=no` and `--B:enabled=yes` are now `--disable B` and
   `--enable B`
 - CHANGED: the arguments of a builder command (`ciao`,
   `ciao-boot.sh`) are options, configuration flags and targets in any
   order (as GNU `getopt_long`): e.g., `ciao build ciaopp --bin` (before,
   options came first, then targets, then flags); `--` ends options and
   flags; an option with a value accepts both `--name=value` and
   `--name value`
 - CHANGED: the commands for foreign third-party code are
   `foreign:install B.L`, `foreign:uninstall`, `foreign:activate` and
   `foreign:deactivate` (were `third-party-install`, ...), for the block
   `foreign_dep(L) @{ ... @}` of the bundle `B` (an error if `B` has none);
   `foreign:info B` (or `B.L`) shows how its foreign dependencies are
   obtained: per dependency its flag `L.origin` and the choice, the
   system's copy found, and our own build
 - CHANGED: the builder modules for foreign dependencies are
   `ciaobld(foreign_config)`, `ciaobld(foreign_install)` and
   `ciaobld(foreign_custom)` (were `third_party_config`,
   `third_party_install` and `third_party_custom`), and
   `third_party_custom_install/1`, `_ensure/1` and `_path/2` are
   `foreign_custom_install/1`, `_ensure/1` and `_path/2`;
   `third_party_path/2` and the `third-party/` directory keep their
   names
 - CHANGED: the configuration flags `preinstalled` and `auto_install`
   of a bundle with `:- foreign_dep_flags` (and its option
   `allow_auto_install`) are now a flag per foreign dependency, from
   its block `foreign_dep(L) @{ ... @}`: `L.origin` (e.g.,
   `--ciao_ppl:gmp.origin=only_system`), `system_then_own` (the
   default: the system's copy if found, else our own build, when the
   block has a source for the platform), `only_system` or `only_own`;
   a choice that cannot be satisfied disables the bundle, with the
   reason.  The system's copy is detected by the block:
   `config_tool(Tool)` (e.g., `gsl-config`, also for the location and
   version, `--prefix` and `--version`) or `pkg_config(Name)`; the
   block's `version(V)` is also the oldest system copy accepted (an
   older one is not used); the hook `foreign_dep_preinstalled` is
   gone (a block with no detection has no usable system copy), and so
   is `m_bundle_foreign_config_tool/3`: the tool of `config_tool(Tool)`
   may be a path (e.g., a script of the bundle)
 - CHANGED: the builder installs the foreign dependencies of a bundle
   whose choice is our own build before its `prepare_build_bin` (the
   hooks no longer call `auto_install/2`); `ciao foreign:install B`
   does the same on request (`B.L` for one of them); the downloaded
   source stays in `third-party/cache/` until `foreign:uninstall`; an
   entry of `third-party/store/` records the bundle that installed it
   and the properties of its block that affect the build, and a block
   with other properties is an error (they are shared by name and
   version)
 - CHANGED: commands and npm packages from outside are blocks too
   (the hook `foreign_dep(Kind, Name, Desc)` is gone): a command in the
   `PATH`, `foreign_dep(node) @{ cmd(node). comment("Node.js"). @}`,
   checked at configure (a missing one disables the bundle, with the
   reason; with `version(V)`, also one older than `V`, read from
   `Name --version`), and npm packages, `foreign_dep(npm_packages) @{
   build_system(npm). package('esbuild'). ... @}`, installed with npm
   (which it needs) into `third-party/3rd-npm/`, at build if one is
   missing, or with `ciao foreign:install B`; the hooks
   `custom_run(fetch_externals, [])`, and `foreign_custom_install/1`
   and `foreign_custom_ensure/1`, are gone; a block with a fixed choice
   (no detection, or no source) has no flag `L.origin`
 - NEW: a block with `config_tool(Tool)` or `cmd(Tool)` gives the
   bundle the flag `L.path`, the system's tool (by default `Tool` in
   the `PATH`, empty if not found; e.g.,
   `--ciao_emacs:emacs.path=/usr/local/bin/emacs-29`); a block has at
   most one of `config_tool/1`, `pkg_config/1` and `cmd/1`
 - CHANGED: ciao_emacs is a block `foreign_dep(emacs) @{ cmd(emacs).
   @}`; its flag `emacs_for_ciao` is now `emacs.path`
 - CHANGED: in a block with `version(V)`, a system copy whose version
   cannot be read (none, or not numbers separated by dots with an
   optional `-Pre`) is not used (it was accepted, and text was compared
   as a version), e.g., the macOS stub `/usr/bin/javac` without a JDK
   (`javac --version` fails)
 - CHANGED: ciao_java detects Java with the blocks `javac` and
   `javadoc` (Java 9 or later); it rejected every JDK since Java 9
   (it required `javac 1.`)
 - NEW: a clause of a block `D(K) @{ ... @}` can also be written after
   it as `D(K).H :- B` (e.g., under `:- if(...)`); any other head `X.H`
   that is not an item path is an error (it was a local predicate)
 - NEW: `ciaoc --lib static|shared` makes a library to embed in C
   programs instead of an executable: the bytecode in a section, the
   foreign code linked in (from the `.a` of its modules and of the
   libraries they need), the engine too with `-S`; with `libNAME.h`
   (`NAME_open()`, which initializes Ciao, loads the program and runs
   the initialization of its modules, and `NAME_close()`) and
   `libNAME.pc` (pkg-config, relocatable); a shared library exports
   only those and the `ciao_*` API.  With `-S` the API of
   `ciao_prolog.h` is inlined in `libNAME.h` and the three files can be
   distributed alone (compile with `-I<dir>`; the flags are also in a
   comment of `libNAME.h`); otherwise `libNAME.h` includes the
   `ciao_prolog.h` of the Ciao whose engine the host links.
   `ciao-config --pc FILE --cflags|--libs` reads such a `.pc` without
   pkg-config.  In `ciao_prolog.h`: `ciao_boot_lib()`
   (boot with no main entry) and `ciao_load_qfile_mem()`
 - CHANGED: `ciao_prolog.h` is self-contained: `ciao_ctx` and
   `ciao_query` are opaque, it includes no engine header and needs no
   engine `-D` flags.  C code that used engine internals through it
   includes `ciao/eng.h`; `ciao_refer()`/`ciao_unrefer()` (`tagged_t`)
   are in `ciao/ciao_gluecode.h`; `ciao_query_suspended()` returns a
   `ciao_bool`
 - CHANGED: `ciaoc -S` links the executable with the C toolchain by
   default (`--po-embed section`): the engine library, the foreign code
   of its modules (from their `.a`), and the bytecode in a section; a
   single file that can be signed and notarized on macOS.  Without the
   C toolchain this is an error: `--po-embed tail` makes it as before,
   the bytecode appended to a copy of the engine executable and the
   foreign libraries in `lib/` next to it
 - CHANGED: a standalone executable with `--po-embed tail` ends with a
   trailer that gives the offset of its bytecode, which the engine reads
   from the end of its own file: the engine is no longer patched with
   its own size after the link (`fix_size` is gone, and on macOS it is
   signed once); executables made before keep working (each carries its
   engine).  The engine can also boot from bytecode in memory
   (`eng_set_boot_bytecode()`), for images that carry it in a section
 - CHANGED: an executable (any mode: the program's own modules by
   default, all of them with `-s` and `-S`; the modules of bundles
   loaded at run time use those of their bundle) has the foreign
   libraries of the modules that it includes copied, with the shared
   libraries they need (transitively, not those of the operating
   system), into `lib/` next to it (`--foreign-libdir REL`; the
   builder uses `../lib`: `build/lib` for the commands of `build/bin`
   and `build/libexec`, installed with them), relocated (`@@rpath`
   names, `@@loader_path` or `$ORIGIN` rpaths, signed again on macOS),
   and loads them from there (the real directory of the executable,
   symbolic links resolved).  Before, it loaded them from the build
   tree or the bundle, so a library rebuilt later could disagree with
   the bytecode in the executable; now the directory can be copied to
   another machine of the same platform.  A library of the system
   (not built by Ciao, e.g., from Homebrew or a Linux distribution) is
   referred to where it is (`-s` and `-S` list them), or copied too
   with `--system-libs copy`; the base libraries of the OS are never
   copied.
   This is an extension of ciaoc that it loads dynamically, only for
   such executables (`compiler/nativelink`); `ciaoc_sdyn` is
   gone
 - NEW: the builder flag `foreign_origin`, the default of every
   `L.origin` (`--builder:foreign_origin=only_own` builds every foreign
   dependency here: needed for a tree copied to other machines, since a
   system copy is referred to by its location in this machine)
 - NEW: the properties `depends(Ls)` (the blocks that our build of this
   one needs, e.g., `depends([gmp])` for PPL) and `indirect` (the bundle
   uses it only through the blocks that depend on it) of a block
   `foreign_dep(L) @{ ... @}`: a bundle has one copy of each library (a
   system copy is used only with the system's copies of its
   dependencies; our own build gets the location of each dependency's
   chosen copy, after building our own ones), and an indirect library
   is not needed when the libraries that use it come from the system
 - CHANGED: `Manifest.pl` is compiled with the hooks module of its
   bundle (its sentences come first): an unknown sentence stops the
   build, with its file and lines (it was reported and ignored); a
   bundle without hooks gets a module of its manifest in
   `build/manifest/`
 - NEW: optional items: an item with `optional(Path)` (present when
   `Path` exists, e.g., sources left out of a distribution) or
   `optional` in its block is built only when its flag is `yes` (the
   flag `B:I`, e.g., `--ciaopp:tr_parallel=no`, with the item's
   `comment/1` and `details/1`; `yes` by default when present), and
   gives the configuration fact `has_B__I`; `item_dep(I2, [optional])`
   uses `I2` only when it is on; the `lib/1` directories of an item
   belong to it (the other `lib/1` directories of the bundle leave them
   out); `ciao info` shows the flags.  E.g., ciaopp's `tr_parallel` and
   `polyhedra_clpq`, and the parts of `ciaopp_cost`
 - NEW: `needs_dep(D)` in an optional item: the item needs the optional
   dependency `D` of its bundle; its flag defaults to `no`, and `yes` is
   refused, when `D` is not active (absent, disabled, or not accepted by
   `optional_dep_active/1`)
 - NEW: the bundle hook `skip_lib(Dir)` (bin grade): a subdirectory
   that `lib/1` leaves out
 - CHANGED: the configuration facts generated by
   `generate_config_auto/2` also declare those that do not hold (with no
   clauses): `has_B` for each optional dependency, present or not, and
   the facts of the flags and optional items; guard code with
   `:- if(has_B)` (not `:- if(defined(has_B))`), so that a misspelled
   name, or a module that does not include the configuration, is an
   error
 - FIXED: `configure` (also when `ciao build` configures a new bundle)
   did not check whether the new bundles of a group (a host and its
   fragments) can be enabled: a fragment whose foreign dependency is
   missing (e.g., ciaopp_llvm without `llvm-config`) was built and
   stopped the build
 - CHANGED: an executable linked by default loads the modules of
   registered bundles when it starts, by their path in the bundle,
   wherever the bundle is (also after moving or installing the tree);
   the files of the program outside any bundle stay in it.  Executables
   built from bundles are much smaller (`build/bin` from 92 MB to 22
   MB, `ciaopp` from 17.3 MB to 0.7 MB) and start faster, since `.po`
   files are read faster (see "Engine"); `ciaoc` and `ciao-shell`, which
   were static, are such executables too.  Static (`-s`, `-S`) and
   library (`--lib`) images still contain everything; `ciaoc -d` makes
   every module not needed to boot dynamic, and no longer takes an
   alias; `dynamic_search_path/1` is gone
 - NEW: the boot archive: `ciaoengine.boot`, next to the engine, holds
   the modules every program needs to start; executables linked by
   default include it instead of a copy of those modules.  `ciaoc
   --archive -o OUT FILE...` makes such an archive.  Without it, or
   with another one, a link is an error and an executable exits with
   status 70
 - CHANGED: an executable that cannot be assembled when it starts (a
   library not found, a `.po` of another version, a module compiled
   against another interface of a module of the program, bytecode of a
   version the engine does not run, or a foreign library that does not
   load) exits with status 70 (`EX_SOFTWARE`) instead of 1, so that a
   caller can tell it from a failure of the program; before, a foreign
   library that did not load only printed an error, and the program ran
   without it
 - NEW: loading a module at run time (`use_module/1,2`,
   `ensure_loaded/1`, a compilation module) that was compiled against
   another interface of a module already in the executable throws
   `error(interface_mismatch(M, Dep, Hash, ExecHash), _)` and loads
   nothing (the toplevel shows it and goes on); before, it was loaded
   and could misbehave
 - NEW: the `ciao` command rebuilds the builder (with `ciaoc` and the
   boot archive) when it exits with status 70 because a library it
   loads changed since it was compiled, and runs the command again,
   once
 - FIXED: `ciaoc` exits with status 1 when the executable is not
   generated (e.g., a module without `main/0`, or `-S` without a C
   toolchain); it exited with 0
 - FIXED: `ciao test` fails when a module of the tests does not compile
   (its tests did not run, and the status was 0)
 - FIXED: unit tests: the time limit of a test covers the whole test;
   a test that had to be stopped from outside (e.g., in a long C call)
   could run for its time limit again after each solution it sent
 - CHANGED: `ciao` stops, with the command that makes them, when the
   builder (`build/bin/ciao_builder`) or the engine it runs on is
   missing (e.g., after `ciao clean core`)
 - FIXED: with `CIAOROOT` already defined (e.g., by another tree),
   `ciao-env` left it, so the executables of this tree ran with that
   root and its engine; it now sets it to this root
 - CHANGED: the results of unit tests (`.testin`, `.testout`) are
   written with the compilation output of the module (e.g., in
   `build/cache`), not next to its source; the saved ones for
   regression (`.testin-saved`, `.testout-saved`) stay next to the
   source.  `clean` removes `.testin` files too (left next to the
   sources by earlier versions)
 - FIXED: an installation changed the permissions of the source files
   instead of those of the copies, and stopped at a dangling symbolic
   link
 - CHANGED: `distclean` with no targets removes everything that
   configuring and building created: `build/`, with the bootstrap build
   area in it (the bootstrap compiler in `core/bootstrap` stays), as the
   standard `distclean`; `realclean`, which did that after a
   `distclean`, is gone.  `distclean B` removes the
   configuration of the bundle `B` (also the flags given to configure,
   and its `--disable`, unless it requires a disabled bundle); before,
   it removed none (only that of core, for the whole system)
 - FIXED: `clean B` (also `clean --docs B` and `distclean B`) removes
   the manuals of `B` from `build/doc`, their entries in its Info
   index (`build/doc/dir`) and their man page links (`build/doc/manl`);
   they were left (only a clean of the whole
   system removed `build/doc`).  Cleaning a manual needs `lpdoc`: without
   it, the clean stops and says so
 - FIXED: `clean B` (also `clean --bin B` and `distclean B`) removes the
   commands of `B` from `build/bin` and `build/libexec`; they were left
   (only a clean of the whole system removed them), and, with their
   modules cleaned, exited with status 70
 - FIXED: `distclean` (and the former `realclean`) stopped when cleaning
   an engine that was never built (e.g., the wasm engines of `ciaowasm`
   without emscripten)
 - FIXED: a builder command (even `clean`) stopped with
   `unknown_bundle_flag` when the configuration of a bundle predated one
   of its optional items; commands that also run on what is off
   (`clean`, `distclean`, `uninstall`, ...) visit every item without
   reading its flag (an item switched off is cleaned too), and a build
   configures such a bundle again, with the recorded input
 - IMPROVED: engines of several configurations (e.g., debug levels, the
   wasm engines) no longer rebuild each other on a build with no
   changes: each has its own `configure.<CIAO_CFG>.h`; the engine option
   `absmach_opts(Defs)` adds other `-D` options
 - IMPROVED: a new commit recompiles only the version file of the
   engine (it recompiled 42 of its 50 objects), and compiling the
   engine module again with the same instructions recompiles no C
 - NEW: the manifest entry `test_dir(Dir)` (test grade): `ciao test`
   runs the unit tests of the modules under `Dir` when the bundle has
   no `test` hook (`builder`, `lpdoc` and `ciao_zlib` use it instead
   of a hook)
 - NEW: a grade defined outside the builder has a trait for its steps,
   defined in a module that hooks modules import, and implemented with
   `:- impl(T)` (e.g., `build_wasm` and `install_wasm` of the `wasm`
   grade of ciaowasm, in `ciaobld(grade_wasm)`)
 - CHANGED: the C headers of the engine are in the source tree, under
   `core/engine/ciao/` (included as `<ciao/...>`), instead of symbolic
   links in the build directory; foreign C code is compiled with an
   `-I` for each directory of the new `ciao_c_headers_path/1` (the
   engine's `include/`, with the generated headers, and `core/engine`).
   `<ciao/ciao_prolog.h>` is no longer available: include
   `<ciao_prolog.h>`.  After updating, run `./ciao-boot.sh
   boot-rebuild` and then a build
 - CHANGED: `configure --set-flag` renamed to `--force-flag` (it sets
   the value without the configuration rules and without recording
   it; `configure --<bundle>:<flag>=<value>` is the normal way)
 - NEW: dependency properties `host` and `fragment`: a host and its
   fragments (extensions that must be available when the host is
   compiled) are configured and built together, in any order (all of
   them are prepared, e.g., their generated files, before any is
   compiled)
 - NEW: active optional dependencies (present, enabled, and accepted by
   the hook `optional_dep_active/1` of the bundle); a bundle can
   generate its configuration facts for them with
   `generate_config_auto/2`
 - IMPROVED: `ciao build` compiles the modules of each directory in one
   compiler session (e.g., a clean build of CiaoPP about 7% faster)
 - CHANGED: the compiled files of the bundles in `bndls/` no longer have
   names starting with `bndls.`
 - CHANGED: the bootstrap compiler has no exec header
 - CHANGED: the bootstrap build is in `build/tmpcomp/` (the bootstrap
   compiler and its engine in `stage1/`); `build-boot/` is no longer
   used and can be removed
 - FIXED: the network installer no longer generates again the manuals
   of `get devenv` that it fetched prebuilt, and generates them when the
   release has none (it finished without them)
 - CHANGED: `ciao-boot.sh boot-build` brings the bootstrap up to date
   (it compiles again only what changed; it did nothing when the
   bootstrap existed) and `boot-rebuild` builds it from scratch (as
   `boot-clean` and then `boot-build`)
 - CHANGED: `ciao-boot.sh boot-promote` (no longer `boot-promote
   core.engine`) promotes stage F, the compiler checked by the boot,
   and only right after a boot from scratch that reached a fixpoint
   (e.g., `boot-rebuild`); it no longer needs the engine configured
   with the flags of the bootstrap, and asks before a promotion that
   changes them (core/engine/ciaoengine_config_bootstrap.pl)
 - IMPROVED: executables and the engine no longer depend on the
   absolute path where Ciao was built: an executable finds the engine
   next to it (also through symlinks), or else next to the `ciao`
   command in `PATH` (e.g., programs made with `ciaoc -o`), and the
   engine finds its root from its own location; `CIAOROOT` and
   `CIAOENGINE` still override them (a first step towards relocatable
   installations)
 - NEW: `ciao update` updates the bundles fetched with `ciao get` and
   builds again the changed ones and the bundles that depend on them;
   `ciao-boot.sh update` updates Ciao itself (git clones only) and then
   runs `ciao update`; `ciao-boot.sh update REF` switches to a branch,
   a snapshot or a release (e.g., `master`, `snapshot/NAME`,
   `vX.Y.Z`), and `ciao update` moves the fetched bundles to the
   commits in its `ciao.lock`; `ciao get` keeps git checkouts for git
   origins and records the origin and commit of each fetched bundle

WebAssembly (ciaowasm):

 - NEW: `ciao wasm:install` builds and installs bundles for the Wasm
   and Web targets (e.g., `ciao wasm:install --all`), including their
   manuals, replacing the `build.sh` scripts of `ciaowasm` and
   `ciao_playground`; it checks the `emcc` and `node` versions
 - NEW: `ciaosh-wasm`, a toplevel on NodeJS for testing or debugging the
   Wasm backend without a browser
 - IMPROVED: JS code ported to ES modules and bundled with `esbuild`;
   foreign JS code declared per command; Web Workers also on NodeJS
 - IMPROVED: bundles are fetched dynamically, also from `use_bundle/1`
   in the toplevel; fixed a race condition in bundle loading
 - IMPROVED: `foreign_js`: JS reference and definition tables local to
   each worker, deduplicated foreign handlers
 - NEW: experimental libraries for some JS and Web APIs (`js_timers`,
   `web_dom`, `web_window`) and for the playground (`web_pg`)
 - IMPROVED: exceptions raised by a query are printed as in the
   standard toplevel instead of as a raw term
 - FIXED: Web Workers (and the playground in documents generated by
   LPdoc) work again when loaded from `file://`
 - CHANGED: the files of each bundle are packaged as two zip files in
   `build/dist/` (`B.src.zip` and `B.mods.zip`, inflated on demand in
   the browser), instead of the `.data` files of `file_packager.py`:
   packaging needs no emsdk, Python or Node, and the packages take half
   the space (core, builder and ciaowasm: 5.1 MB instead of 10.4 MB);
   the `.bundle.json` files are gone
   (no paths of the build machine), and all bundles go into one
   workspace at a root chosen when the engine starts (`/ciao` by
   default)
 - CHANGED: `ciaosh-wasm` options `--mount-ciaoroot`, `--mount-wksp DIR`
   and `--mount-dir HOST[:GUEST]` instead of `CIAOMOUNTROOT=1`; the
   current directory is no longer mounted at `/local` by default
 - CHANGED: `ciaowasm` (and `ciao_zlib`) are on by default; `ciaowasm`
   is disabled at configure, with the reason, without `emcc` 6.0.0 or
   later; wasm64 is built with `-m64`
 - FIXED: the HTTP assets of a bundle (`.html`, `.js`, ...) were placed
   apart from its other files, and left out for a bundle in an
   implicit workspace
 - NEW: processes: `process_call/3` and the rest of `library(process)`
   run Ciao executables (of the file system or of the dist area) as
   child engines in workers, with their arguments, directory and
   environment; their standard streams can be pipes, files of the
   parent or null (and `stderr(stdout)`), and the exit status is that
   of a process.  Unit tests run their runner in a child there too, so
   their time limits are enforced (the engine has no timeouts)
 - CHANGED: the wasm engine starts as a process: the program gets its
   arguments and its main entry runs as a query; `halt/1` ends the
   engine with its status (`ciaosh-wasm` exits with it, and the
   playground starts a new engine for the next query)
 - CHANGED: `ciaowasm` loads its modules at run time (21 KB instead of
   3.7 MB; their `.po` files are in the bundles' zip files); after
   changing a bundle or the engine, install it again, as it stops at
   start (status 70) on stale files.  The site has commands where a
   native build puts them (`build/bin`, `build/libexec`) and the engine
   in its objects directory (`build/eng/ENG/objs/CFG`)
 - IMPROVED: a faster start: the zip files of the bundles are mounted
   in 12 ms instead of about 300 ms (core, builder and ciaowasm, 1962
   files, in node), and output reaches JS byte by byte (6.9 MB in 1.27
   s instead of 1.48 s), with no marker lines to strip
 - FIXED: a failed start of `ciaosh-wasm` reported "terminate needs Web
   Worker" instead of its error
 - FIXED: Ciao (wasm) did not load in WebKit views whose user agent
   claims an old Safari, e.g., Emacs's xwidgets: the wasm engine is
   now linked without Emscripten's assertions, which made that check
   (and did not make the engine faster)

Ciao emacs mode:

 - NEW: a new mode for LPdoc documents (`.md` and `.lpdoc` files, e.g.,
   active logic documents), `ciao-lpdoc-mode`: the text is highlighted
   as LPdoc's markdown and each code block as the language's mode 
   does; in the blocks of Ciao code, syntax, indentation, comments,
   help, and completion work as in a Ciao file, and the commands to
   load, check, analyze, or test act on the code that the playground
   loads for the cell, with their messages marked in the document;
   `C-c C-c` and `C-c C-v` generate and view the document with LPdoc
   (also C-cDB and C-cDV). 
 - IMPROVED: the documentation text of programs (strings of `doc`
   declarations and of assertions, `%!` comments) is highlighted with
   the rules of LPdoc documents: also items, quotations, tables,
   emphasis, links, and the arguments of commands such as `@@var`
 - FIXED: LPdoc commands in documentation text were not highlighted
   after a match of them outside it, e.g., a newline escape in a string
 - NEW: the code blocks in the documentation text of programs (fenced
   ones, e.g., in language `ciao`, and `@@begin@{verbatim@}`, in doc
   strings and `%!` comments) are highlighted as the mode of their
   language does, as in documents, or as plain text if they give none
 - NEW: the source debugger works on the blocks of Ciao code of
   documents: `C-c d` and `C-c m` act on the module of the block's
   file, and the lines the debugger is at are shown in the document
   (breakpoints are not available there yet)
 - FIXED: the steps of `C-c d` and `C-c m` that wait for the top level
   ran in whatever buffer was current then; `C-c m` failed if the top
   level was not running yet; `C-c d` to stop debugging a module took
   its name from the buffer name
 - NEW: comments in documents: the commands on comments (`M-;`,
   `C-x C-;`, `comment-region`, ...) use the comments of the language
   in code blocks, and LPdoc's `@@comment@{...@}` in the text, around
   whole lines and the code blocks in them, which are then no longer
   blocks, as LPdoc does not show them; these comments are highlighted
   as such, also in the documentation text of programs
 - FIXED: HTML comments were highlighted as comments in documentation
   text, but LPdoc shows them
 - NEW: tables are aligned as in org mode: `C-c C-c` in a table of a
   document, or of the documentation text of a program, pads its cells
   so that the `|` that separate them line up, each column placed as
   its separator row says (`:---:` centered, `---:` to the right);
   elsewhere `C-c C-c` does what it did (generate the document, or
   consult the predicate)
 - NEW: font-lock for internal documentation sections (titles starting
   with `_`)
 - FIXED: clicking a URL in Info follows the whole URL (long links were
   truncated)
 - FIXED: the `:=` font-lock rule colored the preceding character; an
   unnecessary warning about `ciao-inferior-mode`; `*.docdecl` files in
   the clean operations

Other bundles:

 - NEW: `ciao_zlib`: bindings to the system zlib (raw deflate of a
   file into a buffer written to a Prolog stream by C,
   `zlib_deflate_file/7` and `zlib_write_buf/2`) and a zip writer
   (`zip_write/2`, reproducible: the same files give the same bytes);
   enabled when the C compiler finds `zlib.h`; required by `ciaowasm`
 - CHANGED: `ciaopp_llvm` works with LLVM 20 (also tested with 23; the
   pass of Clausify uses the new pass manager); LLVM is found with
   `llvm-config` (`--ciaopp_llvm:llvm.path=...` for another one, e.g., a
   keg-only Homebrew llvm), and the bundle is disabled without it (the
   flags `llvm_dir` and `with_llvm` are gone).  NEW: C programs can be
   compiled, translated and run (`exec_c/2,3,4`), with a memory checked
   as by AddressSanitizer and MemorySanitizer (invalid or uninitialized
   accesses, use after free, double free) and a subset of the C library
 - FIXED: `tclp` (`t_clpq`, `t_clpr`): stored answers only consistent
   with (not entailed by) a new answer were wrongly removed
 - NEW: `ciaomath`: `poly_roots` library (`poly_real_roots/2`, the
   sorted distinct real roots of a polynomial)
 - NEW: `poly_clpq`: widening operations (`widen2/3`, `widen3/4`) and a
   naive `simplify/2`
 - FIXED: `ciao_chr`: the CHR compiler depended on an undefined
   `verbose` prolog flag
 - IMPROVED: Ciao manual: an index of prolog flags; the release policy
   in the developers manual (SemVer, tags on master, optional release
   candidates)

## [1.25.0] - 2025-6-21

Compiler:

 - IMPROVED: new treatment of multifile predicates by per-clause marks
   (from optim-comp): fixes many multifile issues (e.g., proper indexing
   when modules are dynamically loaded), and faster dynamic loading of
   modules with many dependencies (e.g., `use_module(ciaopp(ciaopp))`
   goes from 1.2 to 0.8s)
 - FIXED: debug mode with the new multifile handling (mixed compilation
   modes)

Engine:

 - IMPROVED: much faster loading of large executables (incore
   optimization, from optim-comp): minor speedups for `ciaosh` and
   `lpdoc`, around 3x faster for `ciaopp`
 - IMPROVED: better trailing for `setarg/3` (no trailing when the
   structure lives in the unconditional region, no linear scan of the
   trail otherwise)
 - IMPROVED: garbage collection can happen within `functor/3` and `=../2`
 - IMPROVED: `max_arity` raised to 134217727 in 64-bit builds; new
   `max_procedure_arity` prolog flag
 - IMPROVED: builds for Emscripten 4, better timing in wasm, support for
   wasm64 and wasm32p64
 - FIXED: `atom_concat(X,X,aaaa)` produced infinite (garbage) solutions
   (thanks to Ulrich Neumerkel for reporting the bug)
 - FIXED: `THREAD_T` and `THREAD_ID` definitions when threads are disabled

Language extensions:

 - CHANGED: fsyntax: parentheses are now needed in `_ := (_ ? _ | _)`
   (lower precedence of `:=`, which can now be used for assignment)
 - CHANGED: fsyntax: `abbrev` replaced by `notation`, with a different
   application order for better modularity; `notation` declarations no
   longer need the `fun_eval` prefix
 - ADDED: `xsyntax`, a framework for syntactic extensions with flags to
   control each extension (goal and expression blocks, etc.), with the
   `statevars` (state variables), `hiordx` and (experimental) `loops`
   packages, and array notation and interfaces
 - FIXED: fsyntax: arithmetic expansion when `~` is combined with
   `fun_eval arith(true)`

Libraries:

 - CHANGED: `arrays` renamed to `logarrays`; new `array_length/2`; fixed
   a bug due to the ISO `functor/3` semantics
 - ADDED: `system_info:eng_supports/1`, to check whether the engine build
   or system supports some features (e.g., calls with timeouts,
   spawning processes)
 - IMPROVED: assertions for `length/2`
 - IMPROVED: tabling: proper detection of 32 vs 64 bits for all OS/arch
 - FIXED: sockets: more space for socket names
 - FIXED: `p_unit`: unexpansion of `call/N`

Toplevel:

 - CHANGED: `use_package` and `include` are not verbose by default (see
   the `verbose_compilation` prolog flag)
 - FIXED: `use_package/1` did not accept `foo/bar` specs

WebAssembly (ciaowasm):

 - ADDED: multi-architecture builds; wasm64 and wasm32p64 support
 - ADDED: `get_bundle_srcdir` (no assumption on the location of bundle
   sources)
 - FIXED: node toplevel with input from a pipe

Ciao emacs mode:

 - IMPROVED: updates for newer Emacs versions; font-lock for `notation`
   and `notation_macro`; toolbar icons without white borders (dark
   modes)

Deepfind:

 - ADDED: domain customization
 - FIXED: passing custom clauses to deepfind queries

## [1.24.0] - 2024-10-13

Compiler:

 - CHANGED: `primitive_meta_predicate` replaced by `primitive(_)` metatype
 - IMPROVED: (experimental) support for more efficient predicate abstractions
 - IMPROVED: predicates from modules imported later have priority
 - IMPROVED: `dynamic_clauses` improvements (source preserving dynamic
   predicates): work in toplevel, preserving indexing, no `clause/2`
   duplication
 - FIXED: same visibility rules in toplevel and compiler (latest imported wins)
 - IMPROVED: updated rtchecks documentation
 - IMPROVED: better rtcheck messages when checking program points
 - FIXED: fix rtchecks for empty calls assertions
 - FIXED: do not generate rtchecks for data/dynamic predicates
 - FIXED: do not ignore empty calls assertions (it was a wrong fix for issue above)
 - FIXED: rtcheck for `gnd/1` is `ground/1`

Engine:

 - ADDED: recover naive (low-overhead) profiler 
 - ADDED: (disabled) experimental code to raise arity limit
 - IMPROVED: naive (cheap) builtin profiler
 - IMPROVED: select engine variant and options with CIAODBG, CIAORTOPTS
 - IMPROVED: better options for profile engine build (no need for
   debugging or C level profiling)
 - IMPROVED: `functor/3` and `arg/3` are ISO compliant
 - FIXED: fix `prolog_wait` for win32
 - FIXED: `select()` is not available in mingw64, dummy version of `$input_wait`
 - FIXED: avoid warning for unused var in `get_execpath()` for some architectures
 - FIXED: setup `SIGINT` handler when forcing interactive
 - FIXED: fix ciaowasm build for more recent Emscripten (emcc 3.1.69)

Libraries:

 - ADDED: new `io_port_reify:call_with_std_redirect/3` predicate
   (fine-grained redirection of stdout/stderr)
 - IMPROVED: dependencies for installation under Guix and Termux
 - IMPROVED: better modes package documentation
 - IMPROVED: `markdown_parser`: richer language ids in fenced code blocks
 - IMPROVED: `stream_wait` moved into engine
 - IMPROVED: `system:wait(Pid,Status)` unifies `Status` with negative
   number if the process terminated due to a signal, instead of
   failing.
 - IMPROVED: `system:shell/\{0,1,2\}` simplified based on a common
   `'$exec_shell'/2` predicate and `wait/2`.
 - FIXED: fsyntax: `^X` (with X variable) is kept as it is
 - FIXED: fsyntax do not expand inside CLP(Q,R,fd) constraints
 - FIXED: allow `;/2`, `=/2`, `false/0` in 'pure' package 
 - FIXED: clpfd: fix labeling option bisect, fix `clpfd:maximize/2`
 - FIXED: missing check in `atom_chars/2`
 - FIXED: Fixed several errors in documentation: dangling references
   to sections, wrong commands, syntactic errors, etc. Also some local
   improvements in the text itself as part of these fixes.

Documentation:

 - ADDED: added `openpg` library to the manual
 - ADDED: added `library(profile)` (naive profiler) to the manual

ISO conformance:

 - IMPROVED: iso_strict: using `dynamic_clauses` by default
 - IMPROVED: using ISO semantics for `functor/3` and `arg/3` in compiler and libraries
 - FIXED: `iso_strict`: fix `stream_property/2`, fix checks in `io_mode`
   type for `open/\{3,4\}`, `eof_action` in `open/4`, (dummy) reposition
   properties, `current_input/1` works with stream aliases too.

Ciao emacs mode:

 - FIXED: Associate temporary directory for LPdoc generation to full path, not basename
 - FIXED: set `text-quoting-style` to 'straight' (needed for `emacs_mode`
   doc generation for Emacs>=25.1)

Unit Tests:

 - ADDED: `setup/2` and `cleanup/2` test properties
 - ADDED: regexp and label filters
 - IMPROVED: unittest moved to core bundle
 - IMPROVED: Allow lists of targets in `run_tests/3` (which can be modules or
   directories)
 - IMPROVED: Major pass over unittest runner and driver implementation
 - IMPROVED: use `ciaosh` as loader for unittest runner (no longer an executable)
 - IMPROVED: Fine-grained communication with runner process (one test at a time)
 - IMPROVED: Better pretty print solutions and cases in test reports
 - FIXED: Warning if a target is a directory and `dir_rec` is not specified.
 - FIXED: Fixed treatment of filters (and multiple modules) when
   computing/showing summaries.
 - FIXED: Handling of variables shared in calls/success parts but not appearing
   in the predicate head.
 - FIXED: Mark tests with missing output as aborted in all cases
 - FIXED: Set unbuffered input in runner process

Debugger:

 - IMPROVED: document the new d/w/p <av> commands.
 - IMPROVED: print option 'v' shows all variables in scope (not only uninstantiated)
 - IMPROVED: new source var printing (p a, p av, p ao)

## [1.23.0] - 2024-3-04

Build system:

 - ADDED: Publish commands to manage tags.
 - ADDED: Instructions to publish bundles.
 - FIXED: Include `nodefs.js` for `EMSCRIPTENwasm32`.

Compiler:

 - ADDED: Experimental support for clause translation after module expansion.
 - ADDED: `'$meta_exp'/3` builtin (explicit meta expansions).
 - ADDED: Hooks to customize handling source debugging information.
 - ADDED: Hooks for toplevel get line.
 - CHANGED: Factorized toplevel and debugger IO (`toplevel_io:top_get_line/1`).
 - FIXED: Debugger must not enter internal `foreign_js_rt` module.
 - ADDED: The `p_unit` library has been promoted from CiaoPP, as part
   of Ciao compiler. This component is used by CiaoPP (and potentially
   other static analysis tools) to read, manipulate, and output
   programs.
 - IMPROVED: `p_unit`: Code cleanups, simplifications, optimizations.
 - IMPROVED: `p_unit`: Incremental loading.
 - IMPROVED: `p_unit`: Initial multimodular output support.
 - FIXED: `p_unit`: `linear/1` is not printed as a list of all linear terms but individually.
 - FIXED: `p_unit`: Fixes in module unexpansions.
 - FIXED: `p_unit`: Simplified predicate visibilify checks.
 - FIXED: `p_unit`: Do not apply goal expansions in assertion heads.

Engine:

 - CHANGED: Do not complain about disabled dynlink in `wasm32`, until it
   is supported.

Ciao WASM backend:

 - ADDED: Support for debugger.
 - ADDED: Toplevel simulation code moved from playground.
 - ADDED: Initial support for NodeJS (with a readline-based toplevel).
   Local directory is mounted as `/local`.
 - CHANGED: `ciao-async.js` renamed to `ciao-prolog.js` (this is the
   main file to load and interface with the Ciao wasm version).
 - CHANGED: `ciao-worker.js` stored as a Blob object (better CORS
   behaviour), passed absolute URL.
 - IMPROVED: Allow execution in both Web Workers and window (not
   worker) contexts.
 - IMPROVED: Initial support for binary-only bundle distributions.
 - FIXED: Disable emscripten image/audio decoding (suppress warning).
 - FIXED: `emcc` options to avoid nodejs showing whole code on exceptions

Libraries and language extensions:

 - ADDED: `fsyntax`: new syntax for hiord terms (`hiord(true)` flag).
 - IMPROVED: `fsyntax`: allow `fun_eval` declaration in toplevel.
 - IMPROVED: `fsyntax`: Using index notation in array example.
 - IMPROVED: `library(opendoc)`: open native apps in WSL.
 - CHANGED: `fsyntax`: Remove support for deprecated `function` decl.
 - FIXED: `fsyntax`: do not rename arithmetic relations in non-goal positions.
 - FIXED: `fsyntax`: handling of `@{@}`
 - FIXED: Lazy primes example.
 - FIXED: `library(emacs_batch)`: fixes for emacs 29.
 - FIXED: Base case for `llist_to_disj/2` (false) `llist_to_conj/2` (true)
 - FIXED: Allow copying symlinks in `library(source_tree)`.
 - IMPROVED: Minor mostly aesthetic improvements in core/examples.
 - FIXED: `library(json)`: escaping of <32 non-ascii chars in JSON encoding of strings.
 - FIXED: Markdown parser do not treat `@@author@{...@}` as front cmd.

Assertions, runtime checks, unit tests:

 - ADDED: Warning when test success part contains existential variables.
 - CHANGED: `fails/1` moved from `native_props` into `basic_props`
 - CHANGED: Do not expand modes in test assertions.
 - CHANGED: Support empty calls in calls assertions.
 - FIXED: Fixing rtcheck implementation for several properties
   (`clique/1`, `instance/2`, `mshare/2`, `constraint/1`, `fails/1`),
 - FIXED: Program-point rtchecks for conjunction of properties.

Documentation:

 - IMPROVED: Pass over installation instructions.
 - CHANGED: Enable markdown syntax in all manuals.

Emacs mode:

 - ADDED: Additions to flycheck-ciao instructions.
 - ADDED: Syntax highlighting to flycheck-ciao messages.
 - CHANGED: Do not highlight 'function' decl (it was deprecated).
 - FIXED: coloring in lpdoc-genereated info nodes due to info changes.
 - FIXED: Eliminated more compile warnings due to wrong single quotes.
 - FIXED: Eliminated obsolete/noop calls to easy-menu-add.
 - FIXED: Eliminated compile warnings due to wrong single quotes.
 - FIXED: Improve coloring of CiaoPP inferior buffers in Emacs.
 - FIXED: `comint-dynamic-complete` obsolete.

Other environments:

 - ADDED: Enable support for github Codespaces.
 - ADDED: New VSCode extension.

Website:

 - IMPROVED: Installation section reproduces `INSTALLATION.md`.
 - CHANGED: Enable syntax highlight in website generation.
 
## [1.22.0] - 2022-9-28 

Build system:

 - ADDED: Add initial support for implicit workspaces. This enables builds of
   bundles (and dependencies) under a bundle-local `.wksp/` directory,
   without need to setup workspaces. Currently `CIAOPATH` still needs
   to be modified.
 - ADDED: Using prebuilt docs in curl-based installation skips doc gen.
 - IMPROVED: Improved ciao-boot.sh (network-based installer)
 - FIX: Fixed curl installation examples.

Compiler:

 - IMPROVED: minor improvements in emugen generator
 - CHANGED: assume implicit `library(...)` in `_/_` package names
   E.g., `sr/bfall` works in the package list without single quotes.

Libraries:

 - ADDED: New additional `modes` package.
 - IMPROVED: Allow more standard code fences in markdown parser.
 - IMPROVED: Colors for dark background in htmlfontify CSS (`syntax_highlight` library)
 - CHANGED: `bf/` moved to `sr/`
 - CHANGED: `system:time/1` renamed to `system:now/1` (compatible with SICStus).
 - ADDED: `time/1` metapredicate to measure execution time.

Foreign interface:

 - ADDED: new `foreign_interface` example for creating custom type translations
 - ADDED: new `use_foreign_gluecode_header/1` foreign interface directive
 - CHANGED: removed `use_foreign_source/2` (it should not depend on os/arch)

Engine (mostly internal changes):

 - ADDED: internal `'$yield'/0` predicate to suspend the current wam()
   function.
 - FIX: limit internal buffer in `copy_file` (workaround EMSCRIPTEN issue)
 - CHANGED: Removed NECK_PROCEED profile trace hook
 - IMPROVED: Some progress on merging with optim-comp branch (merged
   most of the support C code, faster emugen, simpler instruction set
   descriptions, avoid local variable reuse when the C compiler is
   smart enough). See commit logs for much detailed description of
   changes.

Runtime checks, testing, and debugging:

 - ADDED: allow unittest runners in the same process (e.g., for wasm32)
 - IMPROVED: better detection of failed tests
 - IMPROVED: unittest summary now shows line numbers of assertion that failed
 - IMPROVED: simplify stdout/stderr redirection code
 - FIX: fix bug in pretty-printing of rtchecks (locate asrloc properly)
 - FIX: no timeout for architectures not supporting them (yet)

Ciao WASM backend:

 - ADDED: new `terminate` function
 - ADDED: experimental internal support for JS foreign interface
 - IMPROVED: using JS classes in a few places
 - IMPROVED: allow query expansion and solution printing in high level interface
 - FIX: remove special (and now wrong) case for `open()` in EMSCRIPTEN
 - FIX: Fixes to path when locating `file_packager.py` (for brew versions of emscripten)
 - FIX: adding missing `site_link_npm_node_modules`
 - FIX: Capture errors in `writeFile`/`readFile`
 - FIX: Avoid op issues with solution serialization
 - FIX: Make sure that promises return promises, other minor changes
 - FIX: static dep to `library(timeout)` to avoid dynamic recompilation
 - FIX: workaround stdout stderr flush after queries
 - FIX: `wait_no_deps()` wait until all deps has been loaded
 - CHANGED: wasm grade installation copies CSS and SVG files
 - CHANGED: Use `sols` instead of `sol` in query iterator solution
 - CHANGED: Deprecate `use_module_from_string`
 - CHANGED: replace OS/ARCH by EMSCRIPTEN/wasm32, build grade from asmjs by wasm

Emacs mode:

 - IMPROVEMENT: Allow `ciao-inferior-mode` in buffers without process (useful for
   syntax highlight).
 - CHANGED: Format buffer key binding changed to `C-c C-f`
 - FIX: Fix bug in `ciao-show-inferior-process`, minor simplifications.
 - FIX: Support for `_doc.pl` files for info and ascii output (lpdoc
   correctly eliminates `_doc` in output but Emacs still tried to open
   `_doc.info`, `_doc_ascii`, etc.).

Website: 

 - ADDED: Added/updated pointers to CiaoPP tutorials.
 - ADDED: Added/updated pointers main documentation items from
   frontpage.
 - ADDED: Theme button.
 - IMPROVED: Ported all text to markdown
 - IMPROVED: Bundle catalog runs locally in the browser (see dynamic
   preview lpdoc cells).
 - IMPROVED: Better playground integration.

Continuous integration scripts (github):

 - FIX: Use emsdk only if needed.
 - ADDED: Updated build script to compile wasm engine and release
   website.
 
## [1.21.0] - 2022-3-2 

Build system:
 - IMPROVED: Partial rewrite of network-based installation
   (better selection of releases, allow prebuilt docs and
   binaries).
 - IMPROVED: Tighter integration of `ciao publish` into the
   builder.
 - IMPROVED: Third-party commands moved to "advanced" help. 

Core (compiler/engine, toplevel, libraries):
 - ADDED: Support PowerPC 64-bit in little-endian mode.
 - ADDED: Replaced `using_tty/0` with `system_extra:istty/1`
   (specify fd).
 - ADDED: cgoal/1 property (to distinguish from callable/1 ISO
   pred).
 - ADDED: `binexec` option for automatic spawning of active
   modules. This produces multi-purpose binaries that can start
   as either normal processes or active modules.
 - ADDED: Added `ivar/1` meta-property in assertions
   (expands to `var/1` plus independence from all other vars).
 - ADDED: New rtchecks (run-time assertion checking) code for
   `det/1`, `semidet/1`, `multidet/1`, `nondet/1` 
   properties.
 - ADDED: Option to run unit tests in the same process.
 - ADDED: Custom headers in foreign interface gluecode (useful
   for custom type translations).
 - IMPROVED: Faster dependency checks in the compiler (see
   `itf_sections`). Improves x2 loading time of large
   executables.
 - IMPROVED: `iso` package renamed `iso_strict`, code
   adapted.
 - IMPROVED: merged `bf` and `af` search rule
   translation modules.
 - IMPROVED: Document need for `devenv` for running tests.
 - IMPROVED: Preserve timestamps when engine metadata does not
   change.
 - IMPROVED: More resilient unit test runner.
 - FIXED: Fixes to termux compilation (Android).
 - FIXED: Cleanup of itf when `opt_suff/1` used.
 - FIXED: Default hostname to `localhost` in active modules.
 - FIXED: Location of relative paths in `reexport`.
 - FIXED: Documentation of timeout library.
 - FIXED: Allow multiple doccomments before condcomp directives.
 - FIXED: Markdown parser issues.
 - FIXED: Fix `|` operator priority to 1105 (ISO DCG draft).
 - FIXED: Bug in `sub_atom/5`.
 - FIXED: Removed bashism in `config-sysdep.sh`.
 - FIXED: Use stderr consistently in unit test output. 

Ciao emacs mode:
 - ADDED: Distribute flycheck and company support for
   ciao-mode.
 - ADDED: New `ciao-emacs` command (start emacs with
   "batteries included"). It preinstalls markdown mode and
   contrib packages.
 - IMPROVED: library for navigating options menus (used in,
   e.g., CiaoPP): allow cursor navigation, eliminated need for
   OK/cancel buttons, allow integer values in responses.
 - CHANGED: Change check assertions binding to `C-c V`.
 - FIXED: `=>` is no longer a prompt recognised my ciao-emacs.
 - FIXED: Issue in passing of system-args to ciao process.  
 
## [1.20.0] - 2021-3-18 

Build system:
 - ADDED: Experimental `analyze` build grade for analyzing whole
   bundles (depends on CiaoPP).
 - FIXED: Fix activation links for `pkgconfig` files in
   3rd-party installation.
 - DEPRECATED: Removed support for 3rd-party `bower` package
   system (all existing uses ported to `npm`). 

Language, compiler, and toplevel:
 - FIXED: Fix a bug that redirected `main/1` calls from the
   toplevel to the `ciaosh` `main/1` predicate (accidentally via
   the `user` module).
 - FIXED: Detect wrong arity in `add_goal_trans` directives.
 - IMPROVED: Towards a more modular `native_props.pl`,
   documentation improvements.
 - IMPROVED: Progress towards merging optim-comp branch for native
   compilation.
 - IMPROVED: Refactored default language packages (they can be used
   from modules and toplevels).
 - CHANGED: `note` messages go to user error (like other
   compiler messages). 

Engine:
 - ADDED: Support for new Apple M1. This port is based on existing
   support for the aarch64 (ARM64) architecture. NOTE: some
   executable formats depend on redoing 'codesign' after the
   executable is linked (this may cause issues when distributing
   binaries). 

Runtime checks, testing, and debugging:
 - IMPROVED: `mshare/1` internally represented as
   `mshare/2`, with explicit relevant arguments (for
   `rtchecks`).
 - IMPROVED: Refactor pieces of embedded debugger.
 - IMPROVED: Note message for modules compiled with the trace
   or debug packages.
 - FIXED: Do not ignore assertions with empty compats, calls,
   success, and comps fields (also for `texec`).
 - FIXED: Improve debugging of modules with rtcheck instrumentation.
 - FIXED: Expansion for runtime checks preserve `?- ...` 
   directives. 

Libraries:
 - ADDED: Support for Unicode (UTF8) in source code:
   - Pre-generated character code classes for 0..127
   - Documented code class types and identifier syntax for Unicode
     source code (see `tokenize.pl`).
   - Very efficient and compact (8KB) code class table (see
     `unicode_gen.pl` for details). 
 - ADDED: Unicode escape \\uDDDD and \\UDDDDDDDD in strings and atoms.
 - ADDED: Added byte-oriented predicates (see `stream_utils.pl`) and
   types (`basic_props:bytelist/1`), using them when needed.
 - ADDED: Added string_bytes/2 predicate. This predicate bidirectionally
   transforms between lists of character codes and lists of bytes
   (using UTF8 encoding/decoding). It is equivalent to =/2 when at
   least one of the lists is already a list of ASCII codes (0..127).
 - ADDED: Stronger redirection predicates (`open_std_redirect/3` and
   `close_std_redirect/1`), which allow the redirection of the standard
   output/error file descriptors together with the default output
   stream, `user_output`, and `user_error`. Added `system:fd_dup/2` and
   `system:fd_close/1` predicates to manipulate POSIX file
   descriptors.
 - ADDED: Added `stream_utils:copy_stream/3` predicate (copies bytes from one
   stream to the other).
 - ADDED: Extended `io_once_port_reify/@{3,4@}` with better redirections
   (subset of process channels available for `process_call/3`).
 - ADDED: Parsing of version strings (`version_strings:version_parse/4`).
 - IMPROVED: Heuristics in `write_assertion/@{6,7@}`, more
   readable output.
 - IMPROVED: Allow JSON values (not only lists) as top argument for
   JSON write and parse.
 - IMPROVED: Faster and more reliable sockets predicates. New
   `socket_sendall/2`, `socket_send_stream/2`, changed
   `socket_send/3`. `socket_recv_code/3` is replaced by
   `socket_recv/3` (treating the returned length is encouraged, do
   not use `socket_recv/2`).
 - IMPROVED: Faster and more robust HTTP libraries (sockets improvements,
   faster IO). Several bug fixes.
 - FIXED: Fixed bug in markdown parser which confused some
   predicate heads with items.
 - FIXED: Allow numbers (as constants) in assertion head arguments.
 - FIXED: Fixed bug in `attrdump.pl` introduced when `assoc` replaced
   `dict`.
 - FIXED: Write blanks before -0.Nan if needed. Fixed some corner cases in
   parser for 0.Inf, 0.Nan .
 - FIXED: Cleanups in messages_basic:messages/1.
 - FIXED: Allow `use_package(tabling)` in a toplevel. 

ISO and Portability:
 - ADDED: Implemented `at_end_of_stream/0`,
   `at_end_of_stream/1`. Peek byte in `at_end_of_stream/@{0,1@}` for
   improved ISO compatibility.
 - ADDED: Implemented `peek_byte/1`, `peek_byte/2`.
 - ADDED: Added call_det/2 predicate (compatible with `gprolog`).
 - ADDED: Added forall/2 predicate (compatible with `gprolog`).
 - FIXED: callable/1 is an instantiation check.
 - IMPROVED: Added version_data flag as
   `ciao(Major,Minor,Patch,Extra)`.
 - IMPROVED: Added stream property `type(_)` in `open/4` 
   predicate (for compatibility).
 - ADDED: `--iso-strict` flag in `ciaoc` and `ciaosh` to enable
   stricter compatibility ISO mode by default. Use with care, switching the flag
   will not enforce the recompilation of already compiled user files
   and modules (i.e., .po files).
 - IMPROVED: Additions to the `iso_strict.pl` package (only for code
   using this package):
   - More compatible version of `absolute_file_name/2` (do not
     repeat last path component when resolving library paths).
   - Allow stream aliases in most IO operations.
   - Import `keysort/2` and `format/?` predicates by default.
   - Enable `call/N` by default.
   - Enable `runtime_ops` package by default.

Ciao emacs mode:
 - ADDED: Initial support for `flycheck`, integrating ciaoc,
   ciaopp, lpdoc, and testing.
 - ADDED: Support for company mode (text completion). Manuals
   are located dynamically. Completion list obtained using
   @lib{librowser}.
 - ADDED: Extended Ciao mode (`ciao-emacs-plus.el`) using
   `flycheck` and `company` extensions.
 - ADDED: `M-x ciao-server-start`, `M-x ciao-server-stop` 
   to start/stop the `ciao-serve` process (serving local HTML
   documentation and hub for HTTP based interface to active
   modules).
 - ADDED: Mark and color new `passed`, `failed`,
   `aborted` message types (for unit tests).
 - IMPROVED: Replace outdated `word-help` by
   `info-look`.
 - IMPROVED: Better binding for next error, better code
   highlight, narrow error location.
 - IMPROVED: Allow short location paths (resolved from the
   elisp side). See `bundle_paths:bundle_extend_path/2` for
   details on path extension.
 - IMPROVED: Faster font-lock in `ciao-inferior-mode`, only
   treat keywords.
 - FIXED: Fixed indentation and coloring of `=:=`.
 - FIXED: Fix build errors when compiling using emacs 27.1.

Unit Tests:
 - ADDED: Allow `opt_suff/1` in unit tests (for alternative
   source files, e.g., for flycheck).
 - ADDED: New options for handling tests for stdout and stderr
   in unittest.
 - ADDED: Added support for test filters (see options in
   `run_tests/4`).
 - ADDED: Using 'passed', 'failed', and 'aborted' message types.
 - ADDED: Test timeout.
 - ADDED: Initial support for integrated regression testing
   (see `save`, `compare`, etc. actions in `run_tests/3`).
 - IMPROVED: More flexible quering of results and statistics
   (`get_statistical_summary/2`, `print_statistical_summary/1`,
   `status(S)` option).
 - IMPROVED: Simpler one-line output per test.
 - IMPROVED: Warnings when predicate fails/throws and there were no
   failure/exception properties in test assertion.
 - FIXED: Unittest regression does not depend on Ciao root path.  
 
## [1.19.0] - 2020-3-20 

Highlights of this release:

 - Build system: optional (weak) dependencies in bundle
   Manifest, out-of-tree builds by default in bundles (sources are
   no longer polluted with .po/.itf files).
 - Language and libraries: a more natural argument order in
   partial applications, clarified semantics of shared variables in
   predicate abstractions (and faster implementation), improvements
   in tabling with constraints (TCLP).
 - System: several fixes in small and large integer operations,
   new algorithm for float to string conversion (based on Ryu,
   fixing the round-trip property), and thread-safe exception
   handling mechanism.
 - Runtime checks and unit tests: major cleanups, fixes, and
   improvements in functionality and efficiency.
 - Top level: cyclic terms detected by default (`check_cycles` 
   flag no longer needed), faster pretty printing of solutions.
 - Ciao emacs mode: 4-space indentation by default. Improvements
   to syntax coloring. Coloring of info manuals generated by
   LPdoc. Connection with ciao-serve. Dropped support for xemacs.
 - Installation: new instructions for Windows based on WSL and
   for Android based on Termux. 
 
Bellow is a detailed list of new features and changes.

Builder and installation:
 - ADDED: Optional (weak) dependencies in bundle
   Manifests. Weak dependencies allow bundles with conditional
   code which depends on the availability of other bundles.
 - ADDED: Allow gitlab aliases in `ciao get`, i.e.,
   `ciao get gitlab.x.y.z/some/path` will recognize (as a
   heuristic) that we are trying to install a bundle from a Gitlab
   repository. It should work for any instance of gitlab (as long
   as there is public access to the repository).
 - ADDED: Exposed `third-party-install` command (e.g.,
   `ciao third-party-install ciao_ppl.ppl` to install `ppl` 
   3rd-party from `ciao_ppl` bundle).
 - ADDED: Execute `autoreconf -i` when GNU build system is
   selected and the `configure` file is not available
   (3rd-party installer).
 - ADDED: Support for `zsh` shell, unified config in
   `--core:update_shell=[yes|no]` 
 - ENHANCED: Improved interactive `ciao-boot.sh` (reordered
   questions, check deps).
 - EXPERIMENTAL: Support for `--parallel=yes` build option.
 - FIXED: Throw exception if foreign config tool is not found.
 - FIXED: Absolute path in rpath for 3rd-party libs.
 - FIXED: Make sure that `cache/` dir exists before loading
   bundle manifest hooks.
 - FIXED: `ciao clean-tree` works with non-absolute paths.
 - FIXED: Do not assume `/bin/rm` is there, use `TMPDIR` 
   if defined.
 - FIXED: Make `./ciao-boot.sh clean` work even if
   `core` is not built.
 - FIXED: Make sure that building `core` prepares the bin grade
   (`core.ciaobase`). 

Language, compiler, and toplevel:
 - ADDED: Out-of-tree builds, enabled by default. Use
   `CIAOCCACHE=0` to disable it. The compilation of modules
   under a bundle produces `.itf` and `.po` files located in
   the build/cache directory of their corresponding workspace.
 - ENHANCED: Using atomic file writes everywhere in the
   compiler. Now several processes may compile simultaneously the
   same code base without corrupting the `.po`/`.itf` 
   compiler output files (there are a few documented bugs in the
   build scripts that should be fixed in the next commits to allow
   parallel systems builds).
 - ENHANCED: New internal representation for predicate
   abstraction, which fixes a potential performance problem due to
   unnecessary renaming of shared variables.
 - ENHANCED: Pretty printing of solutions from the toplevel is
   now orders of magnitude faster for some corner cases.
 - CHANGED: Using standard hiord argument order. This changes
   the argument ordering for predicate abstractions for `hiord` 
   to make it compatible with other systems and languages. The old
   order was implemented to favor 1st argument indexing, but it
   can be confusing because of the difference with other languages
   with higher-order (specially for partial applications).
   Note that was overdue because it was a complicated backwards
   incompatible change that required many changes in the compiler
   and libraries (including the assertion language, parametric
   properties, runtime checks, and parts of the CiaoPP analysis
   framework).
 - CHANGED: Made the semantics of shared variables in
   predicate abstractions more strict. Now only the variables
   specified in `ShVs` for `call((ShVs -> ''(...) :- ...), ...)` 
   will share with the caller's body variables. No other
   variables will be implicitly shared.
 - CHANGED: Conditional compilation is built-in in the
   compiler now. This improves the portability of some
   experimental libraries.
 - EXPERIMENTAL: `string_type` package for native strings.
 - EXPERIMENTAL: a default behavior was defined for
   `ciao-serve` so that it provides the available manuals in
   `index.html` (via the HTTP protocol).
 - FIXED: Make partial application work as expected (e.g.,
   `X=append, Y = X([1]), Y([2], Z)`)
 - FIXED: Syntactic errors in assertion normalization are now
   treated correctly by `c_itf.pl`.
 - FIXED: Program point assertions
   (`check/1`,`true/1`,etc.) are not removed by
   `mexpand.pl` 
 - FIXED: `load_compilation_module/1` was incorrectly
   ignoring modules that were already processed (e.g., compiled)
   but not loaded in the context of `c_itf.pl`.
 - ENHANCED: Pretty printing of solutions detects cyclic terms
   automatically. The `check_cycles` flag is no longer needed
   and has been removed.
 - REMOVED: `check_cycles` flag is no longer needed. 

Engine:
 - ADDED: Support for `aarch64` on Android (using Termux).
 - ADDED: Support for 64-bits in tabling libraries. Trie
   adapted to allow the use of big numbers.
 - FIXED: using C `-fno-stack-check` option as a workaround
   for Darwin19/Xcode-11 bug (macOS Catalina)
 - FIXED: Using C `MoveFileEx()` intead of `rename()` in
   Win32.
 - FIXED: Normalize `c_headers_directory()` in Win32.
 - FIXED: Fix C warnings due to casts of integers of different
   sizes.
 - FIXED: Using `__builtin_mul_overflow()` for better
   32-bit/64-bit portability.
 - FIXED: Fix evaluation of right shift with large numbers.
 - FIXED: Fixed round-trip property in float to string and
   string to float conversions. The new code is based on the
   extremely fast Ryu algorithm (see 2018 paper).
 - FIXED: Added `lib(engine)` to `core/Manifest` (this
   ensures that `engine/` files are copied in global
   installations).
 - FIXED: Thread-safe and more efficient reimplementation of
   exceptions.
 - FIXED: Handler for signals that are not intercepted.
 - FIXED: Fix right shift of negative `smallint`. For
   `Shift` in 0..70 and `V=(-1<<57)` or `V=(-1)`, `X
   is V>>Shift` produced `X=0` instead of a negative number. 

Runtime checks, testing, and debugging:
 - ADDED: New `timeout/2` property for test assertions (10
   min default).
 - ADDED: New `generate_from_calls_n/2` property for test
   assertions (generate multiple test states from the calls field,
   1 by default).
 - ENHANCED: Major cleanups in `rtchecks` package.
 - CHANGED: Default value of `try_sols/2` is 2 (rather than
   infinite).
 - CHANGED: `unittest` aborts on compilation errors.
 - CHANGED: Replaced `num_solutions('>'(N))` by
   `num_solutions('<'(N))` (due to new hiord).
 - FIXED: rtchecks for exception properties rethrow rtcheck
   error exceptions.
 - FIXED: Added `@@` option also in embedded debugger (see
   `debug` or `trace` package). 

Libraries:
 - ADDED: Improvements to TCLP: support for 64 bits, interface
   with the Mod TCLP modular framework, new solver interfaces
   (difference constraints, CLP(Q), CLP(R)), new constraint solver
   over lattices (`abs_new_constraint`), a new framework for
   incremental evaluation of lattice-based aggregates
   (`tclp_aggregates`).
 - ADDED: New `system:get_numcores/1`, obtains the number
   of logical CPU cores.
 - ENHANCED: Updated pretty printing-style formatting of
   clauses and assertions.
 - CHANGED: Inline foreign code feature moved to
   `foreign_inliner` package.
 - CHANGED: Update indentation rules in
   `write:portray_clause/@{1,2@}`.
 - CHANGED: All code ported to the new hiord argument order
   and predicate abstraction sharing rules.
 - FIXED: Bug in fastrw due to wrong integer casting (64-bit).
 - FIXED: `C-c` restarts the toplevel only if it was
   started (for embedded toplevels).
 - FIXED: `bfall` and `afall` search rules compatible
   with more language extensions.
 - FIXED: Add missing parenthesis for `(,)/2` in
   `assrt_write` predicates.
 - FIXED: Fix foreign interface C embedding example.
 - FIXED: Missing cuts, `==/2`, and meta_predicate
   declarations in `assoc.pl`.
 - FIXED: Avoid invalid cross-device link errors in
   `file_buffer.pl` predicates.
 - FIXED: Missing GC roots in `system:extract_paths/2`. 

Reference manual:
 - ADDED: Installation instructions for Windows based on WSL
   and for Android based on Termux.
 - ENHANCED: Improved documentation of several libraries
   (`regexp`, `runtime_control`, read).
 - ENHANCED: Separate language conventions from introduction.
 - FIXED: Document that `call_with_time_limit/@{2,3@}` behaves
   as `once/1`.
 - FIXED: Added `classic_predicates.pl` (for classic
   compatibility package) 

Ciao emacs mode:
 - ENHANCED: Indentation code rewritten (supporting block
   syntax, better indentation of if-then-else, argument-based
   indentation for columns).
 - ENHANCED: New syntax coloring code (better multiline
   coloring of strings and comments, quoted atoms, doccomments
   blocks, documentation commands, assertion syntax)
 - ENHANCED: Coloring of info manuals generated by LPdoc.
 - ENHANCED: Do not set tty colors for ciao faces (modern
   terminals look great with the default colors).
 - CHANGED: Using 4-space indentation by default.
 - CHANGED: `C-g` clears compilation error marks.
 - CHANGED: Blanks instead of tabs in ciao-mode.
 - CHANGED: Set default emacs init file to
   `~/.emacs.d/init.d` (`~/.emacs.el`, `~/.emacs` are
   still detected if present)
 - EXPERIMENTAL: `M-x ciao-serve` (starts a Ciao server),
   `M-x ciao-dist` (prepares data for a Ciao service).
 - FIXED: `word-help-extract-index` ignore missing indices.
 - FIXED: use the lpdoc toplevel to generate/view buffer
   documentation (instead of a shell).
 - FIXED: Modified error location colors for clarity when
   background is dark.
 - FIXED: Fixing many elisp compilation warnings.
 - REMOVED: Dropped support for xemacs.  
 
## [1.18.0] - 2018-12-06 

Backward-incompatible changes in this version:
 - Changed the defaults for modules declared with
   `module/3`. The following predicates and features are no
   longer included by default in module/3. They should be
   enabled explicitly with the following packages or modules:
   - `call/N`: `hiord` package.
   - `data`, `concurrent` declarations,
     `assertz_fact/1`, etc.: `datafacts` package.
   - `dynamic` declarations, `assertz/1`, etc.:
     `dynamic` package.
   - `set_prolog_flag/2`, etc.:
     `engine(runtime_control)` (which merges deprecated
     `engine(prolog_flags)` and `engine(prolog_sys)`).
   - nl/0, nl/1, display/0, open/3, etc.: library(streams)
     (which reexports stream handling and operations, namely
     `engine(stream_basic)` and `engine(io_basic)`). 
 - Added `noprelude` that prevents loading the prelude
   (default definitions).
 - The `pure` package now includes a minimum set of
   control constructs `(,)/2`, `true/0`, `fail/0`. 

Language, compiler, toplevel:
 - Major update of the Ciao manual (basic language, language
   extensions, Ciao standard library, additional libraries,
   abstract data types, ISO and compatibility, etc.).
 - Built-in build system and software packaging system
   (*bundles*) (see documentation for details).
 - Added (optional) `CIAOROOT` and `CIAOPATH` 
   environment variables (replace `CIAOLIB`). `CIAOROOT` 
   points to the root of the Ciao sources rather than the lib
   directory.
 - New `ciao-env` command to set up the environment for
   some specific Ciao installations.
 - Fix `MANPATH`,`INFOPATH` in `ciao-env` (trailing
   `:` was incorrectly removed, it is meaningful and
   represents default paths).
 - Fixed `ciaosh -e Goal` (accepts any goal), removed
   `-g` option.
 - DCG `phrase/3` available by default in classic mode
   (toplevel, user modules, and modules declared with
   `module/2`).
 - Fixes in runtime check versions of `mshare/1`,
   `indep/1`, `indep/2`, and `covered/2`.
 - Fixed issues with cyclic terms in debugger (when
   `check_cycles` flag is activated).
 - (experimental) `ciao-serve` command to start a Ciao
   server to serve both HTTP and active module requests. 

Ciao emacs mode:
 - Added `M-x ciao-set-ciao-root`, `M-x
   ciao-set-ciao-path` (see `CIAOROOT` and `CIAOPATH` 
   changes).
 - Improved syntax highlighting. 

Engine:
 - Fixed a bug while freeing sources in `eng_call/@{3,4@}`.
 - Fixed bug in dynamic/data predicates (uninitialized
   registers may lead to memory corruption during garbage
   collection).
 - Added `ciao_root/1`, replaces `ciao_lib_dir/1`.
 - Improved documentation and examples for interfacing with
   C/C++ (including embedding engines in C/C++ applications). 

Libraries:
 - Fixed bug in tokenizer (dealing with `\\^` escape
   sequences in strings).
 - Refurbished HTTP libraries (separated from pillow, see
   documentation).
 - Added `library(io_port_reify)` (like `port_reify` 
   but allows IO redirection).
 - Added `filter/3`, `partition/4`, `maplist/N` to
   `library(hiordlib)`.
 - Added `library(opendoc)` (opens a document with the
   default OS viewer).
 - Revamped active modules model and implementation (see
   documentation for details).
 - Renamed `library(file_utils)` to
   `library(stream_utils)`.
 - Predicates `stream_to_string/@{2,3@}` replaced by
   `read_to_end/@{2,3@}` (which do not close the stream).
 - Added `library(terms_io)` (`terms_to_file/2`,
   `file_to_terms/2`).
 - (experimental) `library(timeout)` 
   (`call_with_time_limit/@{2,3@}`).
 - (experimental) package for traits (interfaces).  
 
## [1.17.0] - 2020-3-20

(Skipped version)
 
## [1.16.0] - 2016-12-31 

Engine:
 - Generating the emulator loop with our own code expansion
   and emulator generator (emugen).
 - Refactor, clean up, rewrite some engine parts.
 - Reworking custom engine compilation (under `build/` 
   directory). Ciao headers must be included now using
   `#include <ciao/...>` rather than double quotes.
 - Fix bug in arithmetic shifting operators by 0.
 - Fix `X is (1<<20)*(1<<10)` returned `X=0` (detect
   multiplication overflows using `__builtin_smul_overflow` 
   to avoid C undefined behaviours, i.e., in clang).
 - Fixes in bignums and float to integer conversion in
   64-bits mode.
 - `lib/engine/` merged into `engine/` (no need to
   separate Prolog and C files).
 - 64-bit port, enabled by default (this was a very large
   change which required rewriting some parts of the engine).
 - Adding `--trace-instr` engine option (traces
   instructions, for debugging).
 - Faster implementation of `unify_with_occurs_check/2`.
 - Fix potential overflow in string to number conversion.
 - Better support for `UTF8`.
 - Properly escaping all control characters in quoted atom
   print (ISO compliance).
 - Fix ending of quoted atom and strings (ISO compliance).
 - Fix `get_char/1` (ISO conformance, past end of file).
 - Fix in treatment of `EOF` in IO predicates (do not
   assume `EOF == -1`).
 - `CIAOARCH` replaced by `CIAOOS` (e.g., Linux) and
   `CIAOARCH` (e.g., `i686`). New `ciao_sysconf` 
   command (replaces `ciao_get_arch` script), which accepts
   the arguments `--os`, `--arch`, and `--osarch`. 

Portability and OS support:
 - Using `clang` as default C compiler in MacOS.
 - Identify `MINGW64_NT` as Win32 (which is commonly
   accepted as a generic OS name which does not necessarily mean
   32-bits).
 - Drop support for IRIX and SunOS4.
 - Improved support for NetBSD (NetBSD 7), FreeBSD.
 - Support for Raspberry Pi.
 - (experimental) support for MINGW32 and MINGW64 (and MSYS2)
   builds (for Windows).
 - (experimental) support for EMSCRIPTEN as compilation
   target. 

Language, compiler, toplevel:
 - Conditional compilation library `library(condcomp)` 
   enabled by default.
 - Deprecated `alias(a(b(...)))` as a module specifier
   name (using the more compatible `alias(a/b/...)` instead).
 - Fix exit status (returns 1) for toplevel and executables
   on abort, e.g., due to uncaught exceptions or unexpected
   failure.
 - New `ciaoc_sdyn` tool to help in the distribution of
   standalone executables with foreign code (collects all
   required dynamic libraries).
 - Starting work on new build system.
 - (experimental) syntax extension for infix dot `(A.B)` 
   (see `set_prolog_flag(read_infix_dot, on)`).
 - (experimental) syntax extension for string data type (see
   `set_prolog_flag(read_string_data_type, on)`). 

Libraries:
 - Fix `system:touch/1`, implemented through C
   `utime()`.
 - Fix buffer overflow in `absolute_file_name/?` with
   `nul/NUL` in Win32 (it is a reserved name).
 - Fix bug in check for cyclic terms, implemented faster C
   (low-level) version.
 - Fix `get_tmp_dir/1` so that it always produces a
   normalized path, with no trailing `/`, and considering
   `TMPDIR` on POSIX systems.
 - Better use of `current_executable/1` implementation
   (macOS: `_NSGetExecutablePath()`, Linux: `readlink` on
   `/proc/self/exe`, Windows: `GetModuleFileName()` with
   `hModule = NULL`).
 - Added support for `phrase/2` and `phrase/3` in DCGs
   (in `dcg_phrase` package).
 - Added `library(global_vars)`, backtrackable global
   variables.
 - Added `library(datetime)`, manipulate date and time in
   different formats.
 - Added `library(clpfd)`, new CLP(FD) implementation.
 - Added `library(glob)`, support *glob* patterns,
   filenames with wildcard characters.
 - Added `library(pathnames)`, predicates for file path
   name manipulation, compatible with common semantics in other
   languages.
 - Added `library(port_reify)`, metacalls which reify the
   `exit` port so that it can be delayed.
 - Added `library(process)`, portable high-level
   interface for child process creation, supporting stream
   redirection, background processes, signals, etc.
 - Added `library(text_template)`, text-based templates.
 - Added `library(http_get)`, retrieve files via
   HTTP/HTTPs/FTP protocol.
 - Added `system:get_home/1`,
   `system:find_executable/2`.
 - Added `system:extract_paths/2`, split atom containing a
   colon-separated path list as individual paths.
 - Deprecated `exec/?` from `library(system)`.
 - Deprecated `system:get_exec_dir/1`, can be replaced
   by `current_executable/1` and `path_dirname/2`.
 - (experimental) `library(indexer)`, a package that
   extends first-argument indexing.
 - (experimental) heap limits exceptions
   (`set_heap_limit/1`).
 - (experimental) `library(stream_wait)`, wait for input
   to be available, with timeouts. 

Ciao emacs mode:
 - Cleanups, refactoring into smaller individual components
   (highlighting, interaction with Ciao, etc.).
 - `M-x ciao-grep*` emacs command (search over all code). 

Foreign interface:
 - Fix exception throw from C builtins during shallow
   backtracking.
 - Allow exception throwing using arbitrary terms.
 - Foreign interface types corresponding to different
   fixed-width C types
   (`c_int`,`c_size`,`c_uint8`, etc.).
 
## [1.14.2] - 2011-08-12 

Merging r13606 (trunk) into 1.14.
This backports an optimization for DARWIN platforms (Jose Morales)
 
## [1.14.1] - 2011-08-10 

Merging r13583 through r13586 (trunk) into 1.14. This fixes problems
in the Windows version of Ciao (Edison Mera, Jose Morales)
 
## [1.15.0] - 2011-07-08 

New development version (Jose Morales)
 
## [1.14.0] - 2011-07-08 

It has been a long while since declaring the last major version
(basically since moving to subversion after 1.10/1.12), so quite a bit
is included in this release. Here is the (longish) summary.
 
Extensions to functional notation:
 - Introduced `fsyntax` package (just functional
   syntax). (Daniel Cabeza)
 - Added support to define on the fly a return argument
   different from the default one
   (e.g. `~functor(~,f,2)`). (Daniel Cabeza)
 - Use of '`:- function(defined(true)).`' so that the
   defined function does not need to be preceded by `~` in the
   return expression of a functional clause. (Daniel Cabeza)
 - Functional notation: added to documentation to reflect more
   of the FLOPS paper text and explanations. Added new
   functional syntax examples: arrays, combination with
   constraints, using func notation for properties, lazy
   evaluation, etc. (Manuel Hermenegildo)
 - Added functional abstractions to `fsyntax` and correct
   handling of predicate abstractions (the functions in the body
   where expanded outside the abstraction). (Jose Morales)
 - Improved translation of functions. In particular, old
   translation could lose last call optimization for functions
   with body or with conditional expressions. Furthermore, the
   translation avoids now some superfluous intermediate
   unifications. To be studied more involved
   optimizations. (Daniel Cabeza, Jose Morales).
 - More superfluous unifications taken out from translated code,
   in cases where a goal `~f(X) = /Term/` appears in the
   body. (Daniel Cabeza)
 - Added `library/argnames_fsyntax.pl`: Package to be able to
   use `$~/2` as an operator. (Daniel Cabeza)
 - Added a new example for lazy evaluation, saving memory using
   lazy instead of eager evaluation. (Amadeo Casas) 

Improvements to signals and exceptions:
 - Distinguished between exceptions and signals. Exceptions are
   thrown and caught (using @pred{throw/1} and @pred{catch/3}).
   Signals are sent and intercepted (using @pred{send_signal/1} 
   and @pred{intercept/3}). (Jose Morales, Remy Haemmerle)
 - Back-port of the (improved) low-level exception handling from
   `optim_comp` branch. (Jose Morales)
 - Fixed @pred{intercept/3} bug, with caused the toplevel to not
   properly handle exceptions after one was handled and
   displayed (bug reported by Samir Genaim on 04 Dec 05, in ciao
   mailing list, subject ```ciao top-level : exception
   handling`''). Updated documentation. (Daniel Cabeza)
 - @pred{intercept/3} does not leave pending choice points if
   the called goal is deterministic (the same optimization that
   was done for @pred{catch/3}). (Jose Morales) 

New/improved libraries:
 - New `assoc` library to represent association tables.
   (Manuel Carro, Pablo Chico)
 - New `regexp` library to handle regular expressions.
   (Manuel Carro, Pablo Chico)
 - Fixed bug in string_to_number that affected ASCII to
   floating point number conversions (@pred{number_codes/2} 
   and bytecode read). (Jose Morales)
 - `system.pl`: Added predicates @pred{copy_file/2} and
   @pred{copy_file/3}. Added predicates @pred{get_uid/1},
   @pred{get_gid/1}, @pred{get_pwnam/1}, @pred{get_grnam/1} 
   implemented natively to get default user and groups of the
   current process. (Edison Mera)
 - Added library for mutable variables. (Remy Haemmerle)
 - Added package for block declarations (experimental). (Remy
   Haemmerle)
 - Ported CHR as a Ciao package (experimental). (Tom
   Schrijvers)
 - Debugged and improved performance of the CHR library port.
   (Remy Haemmerle)
 - `contrib/math`: A library with several math functions
   that depends on the GNU Scientific Library (GSL). (Edison
   Mera)
 - `io_aux.pl`: Added @pred{messages/1} 
   predicate. Required to facilitate printing of compact
   messages (compatible with emacs). (Edison Mera)
 - Added library `hrtimer.pl` that allow us to measure the
   time using the higest resolution timer available in the
   current system. (Edison Mera)
 - Global logical (backtrackable) variables (experimental).
   (Jose Morales)
 - New dynamic handling (`dynamic_clauses` package). Not
   yet documented. (Daniel Cabeza)
 - Moved `\\=` from `iso_misc` to
   `term_basic`. (Daniel Cabeza)
 - `lib/lists.pl`: Added predicate
   @pred{sequence_to_list/2}. (Daniel Cabeza)
 - `lib/lists.pl`: Codification of @pred{subordlist/2} 
   improved. Solutions are given in other order. (Daniel
   Cabeza)
 - `lib/filenames.pl`: Added
   @pred{file_directory_base_name/3}. (Daniel Cabeza)
 - `library/symlink_locks.pl`: preliminary library to make
   locks a la emacs. (Daniel Cabeza)
 - `lib/between.pl`: Bug in `between/3` fixed: when the
   low bound was a float, an smaller integer was
   generated. (Daniel Cabeza)
 - Fixed bug related to implication operator `->` in Fuzzy
   Prolog (Claudio Vaucheret)
 - `contrib/gendot`: Generator of dot files, for drawing graphs
   using the dot tool. (Claudio Ochoa)
 - Addded `zeromq` library (bindings for the Zero Message
   Queue (ZeroMQ, 0MQ) cross-platform messaging middleware)
   (Dragan Ivanovic)
 - Minor documentation changes in `javall` library (Jesus
   Correas)
 - Fix a bug in calculator `pl2java` example (Jesus
   Correas)
 - `lib/aggregates.pl`: Deleted duplicated clauses of
   @pred{findnsols/4}, detected by Pawel. (Daniel Cabeza)
 - Added library to transform between color spaces (HSL and
   HVS) (experimental). (Jose Morales)
 - Added module qualification in DCGs. (Remy Haemmerle, Jose
   Morales)
 - @pred{prolog_sys:predicate_property/2} behaves similar to
   other Prolog systems (thanks to Paulo Moura for reporting
   this bug). (Jose Morales)
 - Added DHT library (implementation of distributed hash
   table) (Arsen Kostenko)
 - Adding property `intervals/2` in `native_props.pl` 
   (for intervals information) (Luthfi Darmawan)
 - Added code to call polynomial root finding of GSL (Luthfi
   Darmawan)
 - Some improvements (not total, but easy to complete) to
   error messages given by errhandle.pl . Also, some of the
   errors in `sockets_c.c` are now proper exceptions
   instead of faults. (Manuel Carro)
 - `sockets` library: added a library (`nsl`) needed
   for Solaris (Manuel Carro)
 - Driver, utilities, and benchmarking programs from the ECRC
   suite. These are aimed at testing some well-defined
   characteristics of a Prolog system. (Manuel Carro)
 - `library/getopts.pl`: A module to get command-line
   options and values. Intended to be used by Ciao
   executables. (Manuel Carro) 

Improved ISO compliance:
 - Ported the Prolog ISO conformance testing.
 - Fixed read of files containing single ```%`'' char
   (reported by Ulrich Neumerkel). (Jose Morales)
 - Added exceptions in @pred{=../2}. (Remy Haemmerle)
 - Added exceptions in arithmetic predicates. (Remy
   Haemmerle)
 - Arithmetics integer functions throw exceptions when used
   with floats. (Remy Haemmerle)
 - Added exceptions for resource errors. (Remy Haemmerle) 

Improvements to constraint solvers:
 - Improved CLPQ documentation. (Manuel Hermenegildo)
 - Added `clp_meta/1` and `clp_entailed/1` to the clpq and clpr
   packages (Samir Genaim):
   - `clp_meta/1`: meta-programming with clp constraints,
     e.g, `clp_meta([A.>.B,B.>.1])`.
   - `clp_entailed/1`: checks if the store entails
     specific cnstraints, e.g, `clp_entailed([A.>.B])` 
     succeeds if the current store entailes `A.>.B`,
     otherwise fails. 
 - Exported the simplex predicates from CLP(Q,R). (Samir Genaim) 

Other language extensions:
 - Added new `bf/bfall` package. It allows running all
   predicates in a given module in breadth-first mode without
   changing the syntax of the clauses (i.e., no `<-` 
   needed). Meant basically for experimentation and,
   specially, teaching pure logic programming. (Manuel
   Hermenegildo)
 - Added `afall` package in the same line as `bf/bfall` 
   (very useful!). (Manuel Hermenegildo)
 - Improved documentation of `bf` and `af` 
   packages. (Manuel Hermenegildo)
 - Added partial commons-style dialect support, including
   dialect flag. (Manuel Hermenegildo)
 - `yap_compat` and `commons_compat` compatibility
   packages (for Yap and Prolog Commons dialects). (Jose
   Morales)
 - `argnames` package: enhanced to allow argument name
   resolution at runtime. (Jose Morales)
 - A package for conditional compilation of code (`:-
   use_package(condcomp)`). (Jose Morales) 

Extensions for parallelism (And-Prolog):
 - Low-level support for andprolog library has been taken out
   of the engine and moved to `library/apll` in a similar
   way as the sockets library. We are planning to reduce the
   size of the actual engine further, by taking some
   components out of engine, such as locks, in future
   releases. (Amadeo Casas)
 - Improved support for deterministic parallel goals,
   including some bug fixes. (Amadeo Casas)
 - Goal stack definition added to the engine. (Amadeo Casas)
 - And-parallel code and the definition of goal stacks in the
   engine are now wrapped with conditionals (via
   `AND_PARALLEL_EXECUTION` variable), to avoid the
   machinery necessary to run programs in parallel affects in
   any case the sequential execution. (Amadeo Casas)
 - Stack expansion supported when more than one agent is
   present in the execution of parallel deterministic
   programs. This feature is still in experimental. Support
   for stack expansion in nondeterministic benchmarks will be
   added in a future release. (Amadeo Casas)
 - Support for stack unwinding in deterministic parallel
   programs, via `metachoice`/`metacut`. However,
   garbage collection in parallel programs is still
   unsupported. We are planning to include support for it in
   a future release. (Amadeo Casas)
 - Backward execution of nondeterministic parallel goals made
   via events, without speculation and continuation
   join. (Amadeo Casas)
 - Improved agents support. New primitives included that aim
   at increasing the flexibility of creation and management
   of agents. (Amadeo Casas)
 - Agents synchronization is done now by using locks, instead
   of using `assertz`/`retract`, to improve efficiency
   in the execution of parallel programs. (Amadeo Casas)
 - Optimized version of `call/1` to invoke deterministic
   goals in parallel has been added
   (`call_handler_det/1`). (Amadeo Casas)
 - Optimization: locks/`new_atom` only created when the
   goal is stolen by other process, and not when this is
   pushed on to the `goal_stack`. (Amadeo Casas)
 - Integration with the new annotation algorithms supported
   by CiaoPP, both with and without preservation of the order
   of the solutions. (Amadeo Casas)
 - New set of examples added to the `andprolog` 
   library. (Amadeo Casas)
 - Several bug fixes to remove some cases in execution of
   parallel code in which races could appear. (Amadeo Casas)
 - `andprolog_rt:&` by `par_rt:&` have been moved to
   `native_builtin` (Amadeo Casas)
 - `indep/1` and `indep/2` have been moved to
   `native_props`, as `ground/1`, `var/1`,
   etc. (Amadeo Casas)
 - Added assertions to the `library/apll` and
   `library/andprolog` libraries. (Amadeo Casas)
 - Removed clauses in `pretty_print` for the `&>/2` and
   `<&/1` operators. (Amadeo Casas)
 - Shorter code for `<& / 1` and `<&! / 1` (Manuel
   Carro)
 - Trying to solve some problems when resetting WAM pointers
   (Manuel Carro)
 - Better code to clean the stacks (Manuel Carro) 

Improvements to foreign (C language) interface:
 - Better support for cygwin and handling of dll libraries in
   Windows. Now usage of external dll libraries are supported
   in Windows under cygwin. (Edison Mera)
 - Improvements to documentation of foreign interface (examples).
   (Manuel Hermenegildo)
 - Allow reentrant calls from Prolog to C and then from C to
   Prolog. (Jose Morales)
 - Fix bug that prevented `ciaoc -c MODULE` from generating
   dynamic `.so` libraries files. (Jose Morales)
 - Fix bug that prevented `ciaoc MODULE && rm MODULE && ciaoc
   MODULE` from emitting correct executables (previously,
   dynamic `.so` libraries files where ignored in executable
   recompilations when only the main file was missing). (Jose
   Morales) 

Run-Time Checking and Unit Tests:
 - Added support to perfom run-time checking of assertions
   and predicates outside @apl{ciaopp} (see the documentation
   for more details). In addition to those already
   available, the new properties that can be run-time checked
   are: `exception/1`, `exception/2`,
   `no_exception/1`, `no_exception/2`,
   `user_output/2`, `solutions/2`,
   `num_solutions/2`, `no_signal/1`, `no_signal/2`,
   `signal/1`, `signal/2`, `signals/2`,
   `throws/2`. See library
   `assertions/native_props.pl` (Edison Mera)
 - Added support for testing via the @lib{unittest} library.
   Documentation available at
   `library(unittest/unittest)`. (Edison Mera) 

Profiling:
 - Improved profiler, now it is cost center-based and works
   together with the run-time checking machinery in order to
   also validate execution time-related properties. (Edison
   Mera)
 - A tool for automatic bottleneck detection has been
   developed, which is able to point at the predicates
   responsible of lack of performance in a program. (Edison
   Mera)
 - Improved profiler documentation. (Manuel Hermenegildo) 

Debugger enhancements:
 - Added the flag `check_cycles` to control whether the
   debugger takes care of cyclic terms while displaying
   goals. The rationale is that to check for cyclic terms
   may lead to very high response times when having big
   terms. By default the flag is in off, which implies that
   a cyclic term in the execution could cause infinite loops
   (but otherwise the debugger is much more speedy). (Daniel
   Cabeza)
 - Show the variable names instead of underscores with
   numbers. Added option `v` to show the variables
   list. Added `v <N>` option, where `N` is the
   `Name` of the variable you like to watch
   (experimental). (Edison Mera)
 - Distinguish between program variables and
   compiler-introduced variables. Show variables modified in
   the current goal. (Edison Mera)
 - `debug_mode` does not leave useless choicepoints (Jose
   Morales) 

Emacs mode:
 - Made ciao mode NOT ask by default if one wants to set up
   version control when first saving a file. This makes more
   sense if using other version control systems and probably
   in any case (several users had asked for this). There is a
   global customizable variable (which appears in the LPdoc
   area) which can be set to revert to the old behaviour.
   Updated the manual accordingly. (Manuel Hermenegildo)
 - Added possibility of chosing which emacs Ciao should use
   during compilation, by LPdoc, etc. Previously only a
   default emacs was used which is not always the right
   thing, specially, e.g., in Mac OS X, where the
   latest/right emacs may not even be in the paths. Other
   minor typos etc. (Manuel Hermenegildo)
 - Moved the version control menu entries to the LPdoc
   menu. (Manuel Hermenegildo)
 - Updated highlighting for new functional syntax, unit
   tests, and all other new features. (Manuel Hermenegildo)
 - Completed CiaoPP-java environment (menus, buttons, etc.)
   and automated loading when visiting Java files (still
   through hand modification of .emacs). CiaoPP help (e.g.,
   for properties) now also available in Java mode. (Manuel
   Hermenegildo)
 - Changes to graphical interface to adapt better to current
   functionality of CiaoPP option browser. Also some minor
   aesthetic changes. (Manuel Hermenegildo)
 - Various changes and fixes to adapt to emacs-22/23 lisp. In
   particular, fixed cursor error in emacs 23 in Ciao shell
   (from Emilio Gallego). Also fixed prompt in ciaopp and
   LPdoc buffers for emacs 23. (Manuel Hermenegildo)
 - Unified several versions of the Ciao emacs mode (including
   the one with the experimental toolbar in xemacs) that had
   diverged. Sorely needed to be able to make progress
   without duplication. (Manuel Hermenegildo)
 - New version of ciao.el supporting tool bar in xemacs and
   also, and perhaps more importantly, in newer emacsen (>=
   22), where it previously did not work either. New icons
   with opaque background for xemacs tool bar. (Manuel
   Hermenegildo)
 - Using `key-description` instead of a combination of
   `text-char-description` and `string-to-char`. This
   fixes a bug in the Ciao Emacs Mode when running in emacs
   23, that shows wrong descriptions for `M-...` key
   bindings. The new code runs correctly in emacs 21 and 22.
   (Jose Morales)
 - Coloring strings before functional calls and `0'` 
   characters (strings like `"~w"` were colored
   incorrectly) (Jose Morales)
 - `@@begin@{verbatim@}` and `@@include` colored as
   LPdoc commands only inside LPdoc comments. (Jose Morales)
 - Fixed colors for dark backgrounds (workaround to avoid a
   bug in emacs) (Jose Morales)
 - Added an automatic indenter (contrib/plindent) and
   formatting tool, under emacs you can invoque it using the
   keyword `C-c I` in the current buffer containing your
   prolog source. (Edison Mera) 

Packaging and distribution:
 - User-friendly, binary installers for several systems are
   now generated regularly and automatically: Ubuntu/Debian,
   Fedora/RedHat, Windows (XP, Vista, 7) and MacOSX. (Edison
   Mera, Remy Haemmerle) 

Improvements in Ciao toplevel:
 - Introduced `check_cycles` `prolog_flag` which
   controls whether the toplevel handles or not cyclic terms.
   Flag is set to false by default (cycles not detected and
   handled) in order to speed up responses. (Daniel Cabeza)
 - Modified @pred{valid_solution/2} so that it asks no
   question when there are no pending choice points and the
   `prompt_alternatives_no_bindings` prolog flag is
   on. (Jose Morales)
 - Now 'Y' can be used as well as 'y' to accept a solution of a
   query. (Daniel Cabeza)
 - Added newline before `true` when displaying empty
   solutions. (Jose Morales)
 - Multifile declarations of packages used by the toplevel were
   not properly handled. Fixed. (Daniel Cabeza)
 - Fixed bug in output of bindings when current output
   changed.
 - Changes so that including files in the toplevel (or loading
   packages) does not invoke an expansion of the ending
   `end_of_file`. This makes sense because the toplevel code is
   never completed, and thus no cleanup code of translations is
   invoked. (Daniel Cabeza) 

Compiler enhancements and bug fixes:
 - Added a command line option to `ciaoc` for generating code
   with runtime checks. (Daniel Cabeza)
 - Now the compiler reads assertions by default (when using the
   assertion package), and verifies their syntax. (Edison Mera)
 - Added option `-w` to `ciaoc` compiler to generate the
   WAM code of the specified prolog files. (Edison Mera)
 - Fixed bug in exemaker: now when
   @pred{main/0} and @pred{main/1} exists, @pred{main/0} is
   always the program entry (before in modules either could
   be). (Daniel Cabeza)
 - Fixed bug: when compiling a file, if an imported file had no
   itf and it used the redefining declaration, the declaration was
   forgotten between the reading of the imported file (to get
   its interface) and its later compilation. By now those
   declarations are never forgotten, but perhaps it could be
   done better. (Daniel Cabeza)
 - The unloading of files kept some data related to them, which
   caused in some cases errors or warnings regarding module
   redefinitions. Now this is fixed. (Daniel Cabeza)
 - Undefined predicate warnings also for predicate calls
   qualified with current module (bug detected by Pawel
   Pietrzak). (Daniel Cabeza)
 - Fixed bug `debugger_include` (that is, now a change in a
   file included from a module which is debugged is detected
   when the module is reloaded). (Daniel Cabeza)
 - Fixed `a(B) :- _=B, b, c(B)` bug in compilation of
   unification. (Jose Morales) 

Improving general support for language extensions:
 - Every package starts with '`:- package(...)`' declaration
   now. This allows a clear distinction between packages,
   modules, and files that are just included; all of them using
   the same `.pl` extension. (Jose Morales)
 - Added priority in syntax translations. Users are not required
   to know the details of translations in order to use them
   (experimental: the the correct order for all the Ciao
   packages is still not fixed) (Jose Morales)
 - Now the initialization of sentence translations is done in
   the translation package, when they are added. In this way,
   previous active translations cannot affect the initialization
   of new translations, and initializations are not started each
   time a new sentence translation is added. Additionally, now
   the initialization of sentence translations in the toplevel
   is done (there was a bug). (Daniel Cabeza)
 - Added `addterm(Meta)` meta-data specification for the
   implementation of the changes to provide a correct
   @pred{clause/2} predicate. (Daniel Cabeza)
 - Generalized `addmodule` meta-data specification to
   `addmodule(Meta)`, `addmodule` is now an alias for
   `addmodule(?)`. Needed for the implementation of the
   changes to provide a correct @pred{clause/2} 
   predicate. (Daniel Cabeza) 

Improvements to system assertions:
 - Added regtype @pred{basic_props:num_code/1} and more
   assertions to `basic_props.pl` (German Puebla)
 - Added trust assertion for
   @pred{atomic_basic:number_codes/2} in order to have more
   accurate analysis info (first argument a number and second
   argument is a list of num_codes) (German Puebla)
 - Added some more binding insensitivity assertions in
   `basic_props.pl` (German Puebla)
 - Added the @pred{basic_props:filter/2} property which is
   used at the global control level in order to guarantee
   termination. (German Puebla)
 - Added `equiv` assertion for @pred{basiccontrol:fail/0} 
   (German Puebla)
 - Modified eval assertion so that partial evaluation does
   not loop with ill-typed, semi-instantiated calls to
   @pred{is/2} (this problem was reported some time ago)
   (German Puebla)
 - Replaced `true` assertions for arithmetic predicates
   with `trust` assertions (`arithmetic.pl`). (German
   Puebla)
 - Added assertions for @pred{term_basic:'\\='/2} (the *not
   unification*) (German Puebla)
 - Added assertions for @pred{lists:nth/3} predicate and
   @pred{lists:reverse/3}. (German Puebla)
 - Changed calls to @pred{atom/1} to @pred{atm/1} in
   @pred{c_itf_props:moddesc/1} (it is a regular type) (Jesus
   Correas)
 - @pred{formulae:assert_body_type/1} switched to `prop`,
   it is not a `regtype`. (Jesus Correas)
 - Added assertions to @pred{atom_concat/2}. (Jesus Correas)
 - Added some assertions to `dec10_io`, `lists`,
   `strings` libraries. (Jesus Correas)
 - Removed `check` from pred and success froom many
   library assertions. (Jesus Correas)
 - Fixed a problem when reading multiple disjunction in
   assertions (`library/formulae.pl` and
   `lib/assertions/assrt_write.pl`). (Pawel Pietrzak)
 - Added/improved assertions in several modules under
   `lib/` (Pawel Pietrzak) 

Engine enhancements:
 - Added support for Ciao compilation in `ppc64` 
   architecture. (Manuel Carro)
 - `sun4v` added in `ciao_get_arch`. (Amadeo Casas)
 - Solved compilation issue in Sparc. (Manuel Carro, Amadeo
   Casas)
 - Support for 64 bits Intel processor (in 32-bit compatibility
   mode). (Manuel Carro)
 - Switched the default memory manager from linear to the binary
   tree version (which improves management of small memory
   blocks). (Remy Haemmerle)
 - Using `mmap` in Linux/i86, Linux/Sparc and Mac OS X
   (Manuel Carro)
 - A rename of the macro `REGISTER` to `CIAO_REGISTER`.
   There have been reports of the macro name clashing with an
   equally-named one in third-party packages (namely, the PPL
   library). (Manuel Carro)
 - A set of macros `CIAO_REG_n` (`n` currently goes from
   `1` to `4`, but it can be enlarged) to force the GCC
   compiler to store a variable in a register. This includes
   assignments of hardware registers for `n = 1` to `3`,
   in seemingly ascending order of effectiveness. See coments
   in registers.h (Manuel Carro)
 - An assignement of (local) variables to be definitely stored
   in registers for some (not all) functions in the engine --
   notably `wam.c`. These were decided making profiling of C
   code to find out bottlenecks and many test runs with
   different assignments of C variables to registers. (Manuel
   Carro)
 - Changed symbol name to avoid clashes with other third-party
   packages (such as minisat). (Manuel Carro)
 - Fixed a memory alignment problem (for RISC architectures
   where words must be word-aligned, like Sparc). (Jose Morales)
 - Unifying some internal names (towards merge with optim_comp
   experimental branch). (Jose Morales) 

Attributed variables:
 - Attributes of variables are correctly displayed in the
   toplevel even if they contain cyclic terms. Equations added
   in order to define cyclic terms in attributes are output
   after the attributes, and do use always new variable names
   (doing otherwise was very involved). (Daniel Cabeza)
 - `lib/attrdump.pl`: The library now works for infinite
   (cyclic) terms. (Daniel Cabeza)
 - Changed multifile predicate @pred{dump/3} to
   @pred{dump_constraints/3}. (Daniel Cabeza)
 - Added @pred{copy_extract_attr_nc/3} which is a faster version
   of @pred{copy_extract_attr/3} but does not handle cyclic
   terms properly. (Daniel Cabeza)
 - Added @pred{term_basic:copy_term_nat/2} to copy a term
   taking out attributes. (Daniel Cabeza) 

Documentation:
 - Added `deprecated/1`. (Manuel Hermenegildo)
 - Improvements to documentation of `rtchecks` and
   tests. (Manuel Hermenegildo)
 - Many updates to manuals: dates, copyrights, etc. Some text
   updates also. (Manuel Hermenegildo)
 - Fixed all manual generation errors reported by LPdoc
   (still a number of warnings and notes left). (Manuel
   Hermenegildo)
 - Adding some structure (minor) to all manuals (Ciao, LPdoc,
   CiaoPP) using new LPdoc `doc_structure/1`. (Jose
   Morales) 

Ciao Website:
 - Redesigned the Ciao website. It is generated again through
   LPdoc, but with new approach. (Jose Morales)  
 
## [1.10.8] - 2007-01-28 

Backports and bug fixes to stable 1.10:

 - Changes to make Ciao 1.10 compile with the latest GCC
   releases.
 - Imported from
   `CiaoDE/branches/CiaoDE-memory_management-20051016`,
   changes from revisions 4909 to 4910: Changes to make Ciao
   issue a better message at startup if the allocated memory
   does not fall within the limits precomputed at compile time
   (plus some code tidying).
 - Port of revisions 5415, 5426, 5431, 5438, 5546, 5547 applied
   to Ciao 1.13 to Ciao 1.10 in order to make it use `mmap()` 
   when possible and to make it compile on newer Linux kernels.
   Tested in Ubuntu, Fedora (with older kernel) and MacOSX.
 - Configuration files for DARWIN (ppc) and 64-bit platforms
   (Intel and Sparc, both in 32-bit compatibility mode).
 - Force the creation of the module containing the foreign
   interface compilation options before they are needed. 
 
@comment{approximate release date, check SVN r7508} 

## [1.13.0] - 2005-07-03 

New development version after 1.12. (Jose Morales)
 
## [1.12.0] - 2005-07-03 

Temporary version before transition to SVN. (Jose Morales)

## [1.11.247] - 2004-07-02

Improved front cover (old authors are now listed as editors, mention
UNM, new TR number including system version, pointer to
`www.ciaohome.org`, mention multi-paradigm, etc.). Also changed
mention of GPL in summary to LGPL.  (Manuel Hermenegildo)
 
## [1.11.1] - 2003-04-04 

New development version to begin the builtin modularization (Jose
Morales)
 
@comment{TODO: (pre SVN) missing notes from 1.10.0 to 1.10.7} 
 
## [1.10.0] - 2004-07-29 

 - Classical prolog mode as default behavior.
 - Emacs-based environment improved.
   - Improved emacs inferior (interaction) mode for Ciao and CiaoPP.
   - Xemacs compatibility improved (thanks to A. Rigo).
   - New icons and modifications in the environment for the
     preprocessor.
   - Icons now installed in a separate dir.
   - Compatibility with newer versions of @apl{Cygwin}.
   - Changes to programming environment:
     - Double-click startup of programming environment.
     - Reorganized menus: help and customization grouped in
       separate menus.
     - Error location extended.
     - Automatic/Manual location of errors produced when
       running Ciao tools now customizable.
     - Presentation of CiaoPP preprocessor output improved. 
   - Faces and coloring improved:
     - Faces for syntax-based highlighting more customizable.
     - Syntax-based coloring greatly
       improved. Literal-level assertions also correctly
       colored now.
     - Syntax-based coloring now also working on ASCII
       terminals (for newer versions of emacs).
     - Listing user-defined directives allowed to be colored in
       special face.
     - Syntax errors now colored also in inferior buffers.
     - Customizable faces now appear in the documentation.
     - Added new tool bar button (and binding) to refontify
       block/buffer.
     - Error marks now cleared automatically also when
       generating docs.
     - Added some fixes to hooks in lpdoc buffer.  
 - Bug fixes in compiler.
   - Replication of clauses in some cases (thanks to S. Craig). 
 
 - Improvements related to supported platforms
   - Compilation and installation in different palatforms have been
     improved.
   - New Mac OS X kernels supported. 
 
 - Improvement and bugs fixes in the engine:
   - Got rid of several segmentation violation problems.
   - Number of significant decimal digits to be printed now computed
     accurately.
   - Added support to test conversion of a Ciao integer into a machine
     int.
   - Unbound length atoms now always working.
   - C interface .h files reachable through a more standard location
     (thanks to R. Bagnara).
   - Compatibility with newer versions of gcc. 
 
 - New libraries and utilities added to the system:
   - Factsdb: facts defined in external files can now be automatically
     cached on-demand.
   - Symfnames: File aliasing to internal streams added. 
 
 - New libraries added (in beta state):
   - fd: clp(FD)
   - xml_path: XML querying and transformation to Prolog.
   - xdr_handle: XDR schema to HTML forms utility.
   - ddlist: Two-way traversal list library.
   - gnuplot: Interface to GnuPlot.
   - time_analyzer: Execution time profiling. 
 
 - Some libraries greatly improved:
   - Interface to Tcl/Tk very improved.
     - Corrected many bugs in both interaction Prolog to
       Tcl/Tk and viceversa.
     - Execution of Prolog goals from TclTk revamped.
     - Treatment of Tcl events corrected.
     - Predicate @pred{tcl_eval/3} now allows the execution of Tcl
       procedures running multiple Prolog goals.
     - Documentation heavily reworked.
     - Fixed unification of prolog goals run from the Tcl side. 
   - Pillow library improved in many senses.
     - HTTP media type parameter values returned are always strings
       now, not atoms.
     - Changed verbatim() pillow term so that newlines are translated
       to `<br>`.
     - Changed management of cookies so that special characters in
       values are correctly handled.
     - Added predicate @pred{url_query_values/2}, reversible.
       Predicate @pred{url_query/2} now obsolete.
     - Now attribute values in tags are escaped to handle values
       which have double quotes.
     - Improved @pred{get_form_input/1} and @pred{url_query/2} so
       that names of parameters having unusual characters are always
       correctly handled. 
   - Fixed bug in tokenizer regarding non-terminated single or
     multiple-line comments. When the last line of a file has a
     single-line comment and does not end in a newline, it is accepted
     as correct. When an open-comment /\* sequence is not terminated in
     a file, a syntax error exception is thrown. 
 
 - Other libraries improved:
   - Added native_props to assertions package and included
     @pred{nonground/1}.
   - In atom2terms, changed interpretation of double quoted strings so
     that they are not parsed to terms.
   - Control on exceptions improved.
   - Added @pred{native/1,2} to basic_props.
   - Davinci error processing improved.
   - Foreign predicates are now automatically declared as
     implementation-defined.
   - In lists, added @pred{cross_product/2} to compute the cartesian
     product of a list of lists. Also added
     @pred{delete_non_ground/3}, enabling deletion of nonground terms
     from a list.
   - In llists added @pred{transpose/2} and changed @pred{append/2} 
     implementation with a much more efficient code.
   - The make library has been improved.
   - In persdb, added @pred{pretractall_fact/1} and
     @pred{retractall_fact/1} as persdb native capabilities.
   - Improved behavior with user environment from persdb.
   - In persdb, added support for @pred{persistent_dir/4},
     which includes arguments to specify permission modes for
     persistent directory and files.
   - Some minor updates in persdb_sql.
   - Added treatment of operators and module:pred calls to
     pretty-printer.
   - Updated report of read of syntax errors.
   - File locking capabilities included in @pred{open/3}.
   - Several improvements in library system.
   - New input/output facilities added to sockets.
   - Added @pred{most_specific_generalization/3} and
     @pred{most_general_instance/3} to terms_check.
   - Added @pred{sort_dict/2} to library vndict.
   - The xref library now treats also empty references. 
 
 - Miscellaneous updates:
   - Extended documentation in libraries actmods, arrays,
     foreign_interface, javall, persdb_mysql, prolog_sys, old_database,
     and terms_vars.  
 
## [1.9.38] - 2002-12-12

Manual now posted in pdf format (since lpdoc now generates much better pdf).
(Manuel Hermenegildo)
 
## [1.9.34] - 2002-11-30

Installation can now be done in Test distribution directory (for
testing purposes).  (Manuel Hermenegildo)
 
## [1.9.33] - 2002-11-30

Modified installation site text to make more explicit the fact that we
support Mac OS X and XP.  (Manuel Hermenegildo)
 
## [1.9.0] - 2002-05-16 

New development version after stable 1.8p0 (MCL, DCG)
 
@comment{TODO: (pre SVN) missing notes from 1.8.0 to 1.8.3} 
 
## [1.8.0] - 2002-05-16 

 - Improvements related to supported platforms:
   - Support for Mac OS X 10.1, based on the Darwin kernel.
   - Initial support for compilation on Linux for Power PC
     (contributed by @author{Paulo Moura}).
   - Workaround for incorrect C compilation while using newer
     (> 2.95) gcc compilers.
   - .bat files generated in Windows. 
 
 - Changes in compiler behavior and user interface:
   - Corrected a bug which caused wrong code generation in some cases.
   - Changed execution of initialization directives. Now the
     initialization of a module/file never runs before the
     initializations of the modules from which the module/file
     imports (excluding circular dependences).
   - The engine is more intelligent when looking for an engine
     to execute bytecode; this caters for a variety of
     situations when setting explicitly the CIAOLIB
     environment variable.
   - Fixed bugs in the toplevel: behaviour of `module:main` 
     calls and initialization of a module (now happens after
     related modules are loaded).
   - Layout char not needed any more to end Prolog files.
   - Syntax errors now disable .itf creation, so that they
     show next time the code is used without change.
   - Redefinition warnings now issued only when an unqualified call
     is seen.
   - Context menu in Windows can now load a file into the toplevel.
   - Updated Windows installation in order to run CGI
     executables under Windows: a new information item is
     added to the registry.
   - Added new directories found in recent Linux distributions to
     INFOPATH.
   - Emacs-based environment and debugger improved:
     - Errors located immediataly after code loading.
     - Improved ciao-check-types-modes (preprocessor progress
       now visible).
     - Fixed loading regions repeatedly (no more predicate
       redefinition warnings).
     - Added entries in @apl{ciaopp} menu to set verbosity of output.
     - Fixed some additional xemacs compatibility issues
       (related to searches).
     - Errors reported by inferior processes are now
       explored in forward order (i.e., the first error
       rewported is the first one highlighted). Improved
       tracking of errors.
     - Specific tool bar now available, with icons for main
       fuctions (works from emacs 21.1 on). Also, other
       minor adaptations for working with emacs 21.1 and
       later.
     - Debugger faces are now locally defined (and better
       customization). This also improves comtability with xemacs
       (which has different faces).
     - Direct access to a common use of the preprocessor
       (checking modes/types and locating errors) from toolbar.
     - Inferior modes for Ciao and CiaoPP improved: contextual
       help turned on by default.
     - Fixes to set-query. Also, previous query now appears
       in prompt.
     - Improved behaviour of stored query.
     - Improved behaviour of recentering, finding errors, etc.
     - Wait for prompt has better termination characteristics.
     - Added new interactive entry points (M-x): ciao,
       prolog, ciaopp.
     - Better tracking of last inferior buffer used.
     - Miscellanous bugs removed; some colors changed to
       adapt to different Emacs versions.
     - Fixed some remaining incompatibilities with xemacs.
     - `:- doc` now also supported and highlighted.
     - Eliminated need for calendar.el
     - Added some missing library directives to fontlock
       list, organized this better.  
 
 - New libraries added to the system:
   - hiord: new library which needs to be loaded in order to use
     higher-order call/N and P(X) syntax. Improved model for predicate
     abstractions.
   - fuzzy: allows representing fuzzy information in the form or
     Prolog rules.
   - use_url: allows loading a module remotely by using a WWW
     address of the module source code
   - andorra: alternative search method where goals which become
     deterministic at run time are executed before others.
   - iterative deepening (id): alternative search method which makes a
     depth-first search until a predetermined depth is reached.
     Complete but in general cheaper than breadth first.
   - det_hook: allows making actions when a deterministic
     situation is reached.
   - ProVRML: read VRML code and translate it into Prolog terms,
     and the other way around.
   - `io_alias_redirection`: change where stdin/stdout/stderr point to
     from within Ciao programs.
   - `tcl_tk`: an interface to Tcl/Tk programs.
   - `tcl_tk_obj`: object-based interface to Tcl/Tk graphical
     objects.
   - CiaoPP: options to interface with the CiaoPP Prolog preprocessor. 
 
 - Some libraries greatly improved:
   - WebDB: utilities to create WWW-based database interfaces.
   - Improved java interface implementation (this forced
     renaming some interface primitives).
   - User-transparent persistent predicate database revamped:
     - Implemented `passerta_fact/1` (`asserta_fact/1`).
     - Now it is never necessary to explicitly call
       `init_persdb`, a call to `initialize_db` is only needed
       after dynamically defining facts of `persistent_dir/2`.
       Thus, `pcurrent_fact/1` predicate eliminated.
     - Facts of persistent predicates included in the
       program code are now included in the persistent
       database when it is created. They are ignored in
       successive executions.
     - Files where persistent predicates reside are now
       created inside a directory named as the module where
       the persistent predicates are defined, and are named
       as F_A\* for predicate F/A.
     - Now there are two packages: `persdb` and `persdb/ll`
       (for low level). In the first, the standard builtins
       `asserta_fact/1`, `assertz_fact/1`, and retract_fact/1
       are replaced by new versions which handle persistent
       data predicates, behaving as usual for normal data
       predicates. In the second package, predicates with
       names starting with 'p' are defined, so that there is
       not overhead in calling the standard builtins.
     - Needed declarations for `persistent_dir/2` are now
       included in the packages. 
   
   - SQL now works with mysql.
   - system: expanded to contain more predicates which act as
     interface to the underlying system / operating system. 
 
 - Other libraries improved:
   - xref: creates cross-references among Prolog files.
   - concurrency: new predicates to create new concurrent
     predicates on-the-fly.
   - sockets: bugs corrected.
   - objects: concurrent facts now properly recognized.
   - fast read/write: bugs corrected.
   - Added 'webbased' protocol for active modules: publication of
     active module address can now be made through WWW.
   - Predicates in library(dynmods) moved to library(compiler).
   - Expansion and meta predicates improved.
   - Pretty printing.
   - Assertion processing.
   - Module-qualified function calls expansion improved.
   - Module expansion calls goal expansion even at runtime. 
 
 - Updates to builtins (there are a few more; these are the most
   relevant):
   
   - Added a prolog_flag to retrieve the version and patch.
   - `current_predicate/1` in `library(dynamic)` now enumerates
     non-engine modules, `prolog_sys:current_predicate/2` no longer
     exists.
   - `exec/*` bug fixed.
   - `srandom/1` bug fixed. 
 
 - Updates for C interface:
   - Fixed bugs in already existing code.
   - Added support for creation and traversing of Prolog data
     structures from C predicates.
   - Added support for raising Prolog exceptions from C
     predicates.
   - Preliminary support for calling Prolog from C. 
 
 - Miscellaneous updates:
   - Installation made more robust.
   - Some pending documentation added.
   - 'ciao' script now adds (locally) to path the place where
     it has been installed, so that other programs can be located
     without being explicitly in the \$PATH.
   - Loading programs is somewhat faster now.
   - Some improvement in printing path names in Windows.
 
## [1.7.203] - 2002-04-20

Minor changes to Ciao description.  (Manuel Hermenegildo)
 
## [1.7.155] - 2001-11-24

Minor changes to installation scripts to make sure permissions are
left correctly if installation is aborted.  (Manuel Hermenegildo)
 
## [1.7.154] - 2001-11-23

`ciao` script now locally adds `CIAOBIN` path to `PATH` if not already
present (MCL)
 
## [1.7.108] - 2001-06-02

Minor bug in main `Makefile` during uninstallation fixed: added `rm -f`
of engine `Makefile` before linking.  (Manuel Hermenegildo)
 
## [1.7.101] - 2001-05-15

Minor error in manual fixed: the section explaining the Ciao name did
not appear.  (Manuel Hermenegildo)
 
## [1.7.100] - 2001-05-13

Added `/usr/share/info` to default `INFOPATH` paths.  (Manuel
Hermenegildo)
 
## [1.7.87] - 2001-04-08

Added `doc` and `install_doc` targets to top level installation
`Makefile` (can be used to regenerate and reinstall documentation
if @apl{lpdoc} is available.  (Manuel Hermenegildo)
 
## [1.7.14] - 2000-08-29

Updated `COMMON` to include makefile-sysindep; changed `SETLOCAL\{CIAOC,CIAOSHELL\}` to
`SETLOCALCIAO` (MCL)
 
## [1.7.12] - 2000-08-22

Changed a bug in the installation: the .sta engine was not being
copied!  (MCL)
 
## [1.7.0] - 2000-07-12 

Development version following even 1.6 distribution.
 
@comment{TODO: (pre SVN) missing notes from 1.6.0 to 1.6.3} 
 
## [1.6.0] - 2000-07-12 

 - Source-level debugger in emacs, breakpts.
 - Emacs environment improved, added menus for Ciaopp and LPDoc.
 - Debugger embeddable in executables.
 - Standalone executables available for Unix-like operating
   systems.
 - Many improvements to emacs interface.
 - Menu-based interface to autodocumenter.
 - Threads now available in Win32.
 - Many improvements to threads.
 - Modular clp(R) / clp(Q).
 - Libraries implementing And-fair breadth-first and iterative
   deepening included.
 - Improved syntax for predicate abstractions.
 - Library of higher-order list predicates.
 - Better code expansion facilities (macros).
 - New delay predicates (when/2).
 - Compressed object code/executables on demand.
 - The size of atoms is now unbound.
 - Fast creation of new unique atoms.
 - Number of clauses/predicates essentially unbound.
 - Delayed goals with freeze restored.
 - Faster compilation and startup.
 - Much faster fast write/read.
 - Improved documentation.
 - Other new libraries.
 - Improved installation/deinstallation on all platforms.
 - Many improvements to autodocumenter.
 - Many bug fixes in libraries and engine. 
 
## [1.5.134] - 2000-05-09

Changed location of suite to examples, updated documentation.  (MCL)
 
## [1.5.94] - 2000-03-28

The manual intro now provides an overview of the different parts of
the manual.  (Manuel Hermenegildo)
 
## [1.5.0] - 1999-11-29

Development version following even 1.4 distribution.
 
## [1.4.0] - 1999-11-27 

 - Documentation greatly improved.
 - Automatic (re)compilation of foreign files.
 - Concurrency primitives revamped; restored &Prolog-like
   multiengine capability.
 - Windows installation and overall operation greatly improved.
 - New version of O'Ciao class/object library, with improved performance.
 - Added support for *predicate abstractions* in `call/N`.
 - Implemented reexportation through reexport declarations.
 - Changed precedence of importations, last one is now higher.
 - Modules can now implicitly export all predicates.
 - Many minor bugs fixed. 
 
## [1.3.0] - 1999-06-16 

Development version following even 1.2 distribution.
 
@comment{TODO: this version does not seem to have been distributed} 
 
## [1.2.0] - 1999-06-14 

Temporary version distributed locally for extensive testing of
reexportation and other 1.3 features.
 
## [1.1.0] - 1999-06-04 

Development version following even 1.0 distribution.
 
@comment{TODO: (pre SVN) missing notes from 1.0.0 to 1.0.7} 
 
## [1.0.0] - 1999-06-04 

 - Added Tcl/Tk interface library to distribution.
 - Added push_prolog_flag/2 and pop_prolog_flag/1 declarations/builtins.
 - Filename processing in Windows improved.
 - Added redefining/1 declaration to avoid redefining warnings.
 - Changed syntax/1 declaration to use_package/1.
 - Added add_clause_trans/1 declaration.
 - Changed format of .itf files such that a '+' stands for all
   the standard imports from engine, which are included in c_itf
   source internally (from engine(builtin_exports)). Further
   changes in itf data handling, so that once an .itf file is
   read in a session, the file is cached and next time it is
   needed no access to the file system is required.
 - Many bugs fixed. 
 
## [0.9.32] - 1999-04-05

Improved uninstallation makefiles so that (almost) nothing is left
behind. (Manuel Hermenegildo)
 
## [0.9.0] - 1999-03-10 

 - Test version before 1.0 release. Many bugs fixed. 
 
@comment{Previously to 0.8, all versions where released as stable.} 
@comment{TODO: (pre SVN) missing notes from 0.8.0 to 0.8.44} 
 
## [0.8.0] - 1998-10-27 

 - Changed compiler so that only one pass is done, eliminated `.dep` 
   files.
 - New concurrency primitives.
 - Changed assertion comment operator to #.
 - Implemented higher-order with call/N.
 - Integrated SQL-interface to external databases with
   persistent predicate concept.
 - First implementation of object oriented programming package.
 - Some bugs fixed. 
 
@comment{TODO: (pre SVN) missing notes from 0.7.0 to 0.7.28} 
 
## [0.7.0] - 1998-09-15 

 - Improved debugger capabilities and made easier to use.
 - Simplified assertion format.
 - New arithmetic functions added, which complete all ISO functions.
 - Some bugs fixed. 
 
@comment{TODO: (pre SVN) missing notes from 0.6.0 to 0.6.18} 
 
## [0.6.0] - 1998-07-16 
 - Defining other path aliases (in addition to 'library') which can
   be loaded dynamically in executables is now possible.
 - Added the posibility to define multifile predicates in the shell.
 - Added the posibility to define dynamic predicates dynamically.
 - Added addmodule meta-argument type.
 - Implemented persistent data predicates.
 - New version of PiLLoW WWW library (XML, templates, etc.).
 - Ported active modules from *distributed Ciao* (independent
   development version of Ciao).
 - Implemented lazy loading in executables.
 - Modularized engine(builtin).
 - Some bugs fixed. 
 
@comment{TODO: (pre SVN) missing notes from 0.5.0 to 0.5.50} 
 
## [0.5.0] - 1998-3-23 

 - First Windows version.
 - Integrated debugger in toplevel.
 - Implemented DCG's as (Ciao-style) expansions.
 - Builtins renamed to match ISO-Prolog.
 - Made ISO the default syntax/package. 
 
@comment{TODO: (pre SVN) missing notes from 0.4.0 to 0.4.12} 
 
## [0.4.0] - 1998-2-24 
 - First version with the new Ciao emacs mode.
 - Full integration of concurrent engine and compiler/library.
 - Added new_declaration/1 directive.
 - Added modular syntax enhancements.
 - Shell script interpreter separated from toplevel shell.
 - Added new compilation warnings. 
 
## [0.3.0] - 1997-8-20 

 - Ciao builtins modularized.
 - New prolog flags can be defined by libraries.
 - Standalone comand-line compiler available, with automatic `make`.
 - Added assertions and regular types.
 - First version using the automatic documentation generator. 
 
## [0.2.0] - 1997-4-16 

 - First module system implemented.
 - Implemented exceptions using catch/3 and throw/1.
 - Added functional & record syntax (functions, argnames).
 - Added modular sentence, term, and goal translations.
 - Implemented attributed variables.
 - First CLPQ/CLPR implementation.
 - Added the posibility of linking external .so files.
 - Changes in syntax to allow `P(X)` and `"string"||L`.
 - Changed to be closer to ISO-Prolog.
 - Implemented Prolog shell scripts.
 - Implemented data predicates. 
 
## [0.1.0] - 1997-2-13 

First fully integrated, standalone Ciao distribution. Based on
integrating into an evolution of the &-Prolog
engine/libraries/preprocessor @cite{Hampaper,ngc-and-prolog} many
functionalities from several previous independent development versions
of Ciao
@cite{ciao-prolog-compulog,ciao-ppcp,att-var-iclp,ciao-manual-tr,
ciao-comp-dist-tr-deliv,ciao-ilps95,ciao-jicslp96-ws-update,pillow-ws-dist,
ciao-novascience}.
 
