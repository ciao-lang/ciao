:- package(bundledef_calls).

% Package for builder modules that call members of the traits of bundle
% definitions: (X as T).m(...), with T a trait or the alias bundledef
% (see bundlehooks_defs.pl), is the direct call of the member's dispatch
% predicate (see library(objtraits)); obj_invoke/3 stays for a trait or
% member known only at run time
:- use_package(library(objtraits)).
:- trait_calls_only. % (the declarations to call them, see objtraits_tr)
:- include(ciaobld(bundlehooks/bundlehooks_defs)).
