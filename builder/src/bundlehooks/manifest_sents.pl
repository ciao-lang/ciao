:- module(manifest_sents, [], [assertions]).

:- doc(title, "Sentences of Manifest.pl").

:- doc(module, "What a @tt{Manifest.pl} may contain, with the trait of
   each sentence, and the normalization of its dependencies.  The
   policy of both readers of manifests: the compiled one (the
   bundlehooks package includes Manifest.pl in the hooks module of
   its bundle, see @tt{bundlehooks_tr}) and the one that writes the
   bundle registry (@tt{manifest_compiler:make_bundlereg/3}).").

:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(system), [file_exists/1]).

:- export(locate_manifest_file/2).
:- pred locate_manifest_file(BundleDir, ManifestFile) # "Given
   @var{BundleDir} a bundle directory, @var{ManifestFile} is unified
   with the name of the manifest file".

locate_manifest_file(BundleDir, ManifestFile) :-
    ( BundleDir2 = BundleDir
    ; path_concat(BundleDir, 'Manifest', BundleDir2)
    ),
    path_concat(BundleDir2, 'Manifest.pl', ManifestFile),
    file_exists(ManifestFile),
    !.

:- export(manifest_def/2).
% Sentences allowed in Manifest.pl (data), with their trait
manifest_def(version(_), bundledef_desc).
manifest_def(alias_paths(_), bundledef_desc).
%manifest_def(depends(_,_)). % (normalized as dep/2)
manifest_def(lib(_), bundledef_bin). % TODO: bintgt/1?
manifest_def(cmd(_), bundledef_bin). % TODO: bintgt/1?
manifest_def(cmd(_,_), bundledef_bin). % TODO: bintgt/1?
manifest_def(eng(_,_), bundledef_bin). % TODO: bintgt/1?
manifest_def(readme(_,_), bundledef_docs). % TODO: docstgt/1?
manifest_def(manual(_,_), bundledef_docs). % TODO: docstgt/1?
manifest_def(test_dir(_), bundledef_tasks).
manifest_def(service(_,_), bundledef_desc). % TODO: for service_registry.pl

:- export(manifest_item_def/2).
% Sentences allowed for an item (Path.Def), with their trait
manifest_item_def(cmd(_), bundledef_bin).
manifest_item_def(cmd(_,_), bundledef_bin).
manifest_item_def(eng(_,_), bundledef_bin).
manifest_item_def(explicit_only, bundledef_item).

% ---------------------------------------------------------------------------

:- export(normalize_depprop/3).
% Normalize a dependency:
%  - add properties (possibly empty)
%  - add origin=Origin to properties if Dep is a bundle_alias

:- use_module(ciaobld(bundle_alias), [check_bundle_alias/3]).

normalize_depprop(DepProps, Dep2, Props2) :-
    ( DepProps = Dep-Props -> true
    ; Dep = DepProps, Props = []
    ),
    ( check_bundle_alias(Dep, DepOrigin, Dep2) ->
        Props2 = [origin=DepOrigin|Props]
    ; Dep2 = Dep,
      Props2 = Props
    ).
