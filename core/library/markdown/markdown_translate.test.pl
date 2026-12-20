:- module('markdown_translate.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the translation of LPdoc-flavored markdown").

:- use_module(library(markdown/markdown_translate),
    [translate_markdown/2, markdown_to_docdecls/3]).
:- use_module(library(lists), [member/2, append/3]).

:- pred translate(From, To) # "@var{To} is the markup for the markdown
   @var{From}.".

translate(From, To) :- translate_markdown(From, To).

:- test translate(From, To) :
       (From = "\\author Ada Lovelace\n\nAs @author{Kowalski} said.\n")
   => (To = "@docauthor{Ada Lovelace}As @author{Kowalski} said.")
   + not_fails
   # "An author line declares an author, while @tt{@@author} in the text
      is left as a mention of one.".

:- test translate(From, To) :
       (From = "Intro.\n\nfoo(X, Y): looks like a head.\n")
   => (To = "Intro.\n\nfoo(X, Y): looks like a head.")
   + not_fails
   # "A paragraph that begins with a predicate head and a colon is
      ordinary text (it used to abort the translation).".

:- pred documented(From, F/A) # "The doc comment @var{From} documents
   predicate @var{F}/@var{A}.".

documented(From, F/A) :-
    markdown_to_docdecls(From, Decls, []),
    member((:- doc(Head, _)), Decls),
    Head \= text,
    functor(Head, F, A).

:- test documented(From, P) : (From = "foo(X): a foo.") => (P = foo/1)
   + not_fails
   # "In a doc comment the same paragraph documents the predicate.".

:- test translate(From, To) :
       (From = "- first\n- [x] second\n- [link](url) third\n")
   => (To = "@begin{itemize}\n@item first\n@itemlabel{x} second\n@item @href{url}{link} third\n@end{itemize}\n")
   + not_fails
   # "An item with a label of its own, which replaces the bullet; an item
      that begins with a link is an ordinary one.".

:- test translate(From, To) :
       (From = "```c\nif (x) {\n  y = \"@}\";\n```\n")
   => (To = "@codeblock{c}{}{if (x) @{\n  y = \"@@@}\";}")
   + not_fails
   # "In a code block @, { and } are escaped, so that its braces need not
      be balanced.".

:- test translate(From, To) :
       (From = "\\begin{codeblock}{c}{x}\nif (x) {\n# a\n\\end{codeblock}\n")
   => (To = "@codeblock{c}{x}{if (x) @{\n# a}")
   + not_fails
   # "A code block written as an environment, with a language and
      attributes: its code is not markdown, and is escaped as that of a
      fence.".

:- test translate(From, To) :
       (From = "@begin{codeblock}\n- b }\n@end{codeblock}\n")
   => (To = "@codeblock{text}{}{- b @}}")
   + not_fails
   # "The same, written with @tt{@@}, and with no language.".

:- pred translation_has(From, Part) # "The markup for the markdown
   @var{From} contains @var{Part}.".

translation_has(From, Part) :-
    translate_markdown(From, To),
    append(_, Rest, To),
    append(Part, _, Rest),
    !.

:- test translation_has(From, Part) :
       (From = "- item:\n\n  | a | b |\n  |---|---|\n  | 1 | 2 |\n",
        Part = "@begin{table}\n@hrow a @& b @br\n1 @& 2 @br\n@end{table}")
   + not_fails
   # "A table in a list item (it used to abort the translation).".

:- test translation_has(From, Part) :
       (From = "- item:\n\n  > one\n  > two\n",
        Part = "@begin{quotation}\none two\n@end{quotation}")
   + not_fails
   # "A quotation in a list item (its lines used to be lost).".

:- test translate(From, To) :
       (From = "Text.\n\n\\begin{html}\n<style> /* *a* */ @media x { b > c } </style>\n\\end{html}\n\nMore.\n")
   => (To = "Text.\n\n@begin{html}\n<style> /* *a* */ @@media x { b > c } </style>\n@end{html}\nMore.")
   + not_fails
   # "A raw html block is not markdown: only the command characters
      are escaped (for the markup).".

:- test translate(From, To) :
       (From = "> *alpha beta\n> gamma delta*\n")
   => (To = "@begin{quotation}\n@em{alpha beta gamma delta}\n@end{quotation}\n")
   + not_fails
   # "Emphasis across the lines of a quotation leaves out their @tt{>}
      (it used to keep it).".

:- test translate(From, To) :
       (From = "> **one\n> two** x\n")
   => (To = "@begin{quotation}\n@bf{one two} x\n@end{quotation}\n")
   + not_fails
   # "Also bold.".

:- test translation_has(From, Part) :
       (From = "> *a\n>\n> b*\n", Part = "*a \n\nb*")
   + not_fails
   # "But not across the paragraphs of a quotation (an empty line).".

:- test translate(From, To) :
       (From = "> one\n> two\n\n> three\n")
   => (To = "@begin{quotation}\none two\n@end{quotation}\n@begin{quotation}\nthree\n@end{quotation}\n")
   + not_fails
   # "An empty line separates two quotations (they used to be one).".

:- test translate(From, To) :
       (From = "- a\n- b\n\n1. one\n2. two\n")
   => (To = "@begin{itemize}\n@item a\n@item b\n@end{itemize}\n@begin{enumerate}\n@item{1} one\n@item{2} two\n@end{enumerate}\n")
   + not_fails
   # "Numbered items after other ones start a new list (they used to make
      all of them one numbered list).".

:- test translate(From, To) :
       (From = "1. one\n- a\n")
   => (To = "@begin{enumerate}\n@item{1} one\n@end{enumerate}\n@begin{itemize}\n@item a\n@end{itemize}\n")
   + not_fails
   # "And other items after numbered ones, also with no empty line.".

:- test translate(From, To) :
       (From = "-# x\n3. y\n\n- a\n\n- b\n")
   => (To = "@begin{enumerate}\n@item{} x\n@item{3} y\n@end{enumerate}\n@begin{itemize}\n@item a\n@item b\n@end{itemize}\n")
   + not_fails
   # "Items of the same kind are still one list, also with empty lines
      between them, and both kinds of numbered items are of one kind.".

:- test translate(From, To) :
       (From = "Up to version\n1.26, or\n4.4.3) and\n3.7 MB.\n")
   => (To = "Up to version 1.26, or 4.4.3) and 3.7 MB.")
   + not_fails
   # "A line of text can start with a number with a dot in it (it used to
      be taken for a numbered item).".

:- test translate(From, To) :
       (From = "1.\tone\n2.\n   two\n")
   => (To = "@begin{enumerate}\n@item{1} one\n@item{2} two\n@end{enumerate}\n")
   + not_fails
   # "The number of an item can also be followed by a tab or the end of
      the line.".
