:- use_package(assertions).

:- doc(filetype, application).

:- doc(title,"The Ciao Engine"). 

:- doc(module, "An efficient, high-performance, bytecode-based engine,
   with garbage collection, unbound precision integer arithmetic,
   built-in concurrency capabilities, and many other features.

   This is the program that loads and runs Ciao bytecode binaries.

   @begin{alert}
   Eventually, this should contain a description of the engine
   @end{alert}
   ").

:- doc(usage, "The command @tt{ciao build core.engine} automatically
   builds the engine binary, including auto-generated engine C
   files. Do not compile this module directly.").
