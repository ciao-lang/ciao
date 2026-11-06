% (Included from engine(internals), keep it small and simple!)

:- doc(section, "Bundle registry database").

% Definition of bundles (as stored in the bundleregs)

:- export('$bundle_id'/1).
:- data '$bundle_id'/1.
% '$bundle_id_off'(Bundle): a disabled bundle (B.bundlereg-off),
% loaded only on request (reload_bundleregs_off/0): its srcdir and
% props, never its alias paths
:- export('$bundle_id_off'/1).
:- data '$bundle_id_off'/1.
% '$bundle_regfile'(Bundle, Path): path of regfile (a-la module base)
:- export('$bundle_regfile'/2).
:- data '$bundle_regfile'/2.
% '$bundle_srcdir'(Bundle, Path): path to bundle source
:- export('$bundle_srcdir'/2).
:- data '$bundle_srcdir'/2.
% '$bundle_alias_path'(Alias, Bundle, Path)
:- export('$bundle_alias_path'/3).
:- data '$bundle_alias_path'/3.
% Other bundle properties. Currently supported:
%   depends(Bundles)
% TODO: anything else?
:- export('$bundle_prop'/2).
:- data '$bundle_prop'/2.

clean_bundlereg_db :-
    retractall_fact('$bundle_id'(_)),
    retractall_fact('$bundle_id_off'(_)),
    retractall_fact('$bundle_regfile'(_, _)),
    retractall_fact('$bundle_prop'(_, _)),
    retractall_fact('$bundle_srcdir'(_, _)),
    retractall_fact('$bundle_alias_path'(_, _, _)).
