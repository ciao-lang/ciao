:- module('markdown_translate.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the translation of LPdoc-flavored markdown").

:- use_module(library(markdown/markdown_translate), [translate_markdown/2]).

:- pred translate(From, To) # "@var{To} is the markup for the markdown
   @var{From}.".

translate(From, To) :- translate_markdown(From, To).

:- test translate(From, To) :
       (From = "\\author Ada Lovelace\n\nAs @author{Kowalski} said.\n")
   => (To = "@docauthor{Ada Lovelace}As @author{Kowalski} said.")
   + not_fails
   # "An author line declares an author, while @tt{@@author} in the text
      is left as a mention of one.".
