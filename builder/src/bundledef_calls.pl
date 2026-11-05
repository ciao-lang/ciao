:- package(bundledef_calls).

% Package for builder modules that call members of the traits of bundle
% definitions: (X as T).m(...), with T a trait or the alias bundledef
% (defined in bundledef_traits), is the direct call of the member's
% dispatch predicate (see library(objtraits)); obj_invoke/3 stays for a
% trait or member known only at run time
:- use_package(library(objtraits)).
:- use_module(ciaobld(bundlehooks/bundledef_traits)).
