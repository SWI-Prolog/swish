/*  Part of SWISH

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2015, VU University Amsterdam
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

:- module(swish_markdown,
	  [ wiki_file_codes_to_dom/3,		% +Code, +Files, -DOM
	    wiki_html//1			% :HTML
	  ]).
:- use_module(library(http/http_dispatch)).
:- use_module(library(http/http_parameters)).
:- use_module(library(http/http_client)).
:- use_module(library(http/html_write)).
:- use_module(library(http/html_head)).
:- use_module(library(pldoc/doc_html),
	      except([ file//2
		     ])).
:- use_module(library(pldoc/doc_wiki)).
:- use_module(library(option)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(filesex)).

:- use_module(storage).
:- use_module(config).

:- html_meta
	wiki_html(html,?,?).

:- multifile
	dom_expansion/2.


/** <module> SWISH Notebook markdown support

This module translates markdown cells for teh SWISH Notebook into HTML
*/

:- http_handler(swish(markdown), markdown, [id(markdown)]).

%%	markdown(+Request)
%
%	Translate a Markdown text for the   SWISH  Notebook into an HTML
%	document.

markdown(Request) :-
	option(method(get), Request), !,
        http_parameters(Request,
                        [ text(Data, [optional(true), default('')])
                        ]),
        atom_codes(Data, Codes),
        wiki_file_codes_to_dom(Codes, '/', DOM), % FIXME: What file to pass?
        phrase(html(DOM), Tokens),
        format('Content-type: text/html; charset=UTF-8\n\n'),
        print_html(Tokens).
markdown(Request) :-
	option(method(post), Request), !,
	http_read_data(Request, Codes, [to(codes)]),
	wiki_file_codes_to_dom(Codes, '/', DOM),
	phrase(html(DOM), Tokens),
        format('Content-type: text/html; charset=UTF-8\n\n'),
        print_html(Tokens).

%%      wiki_codes_to_dom(+Codes, +File, -DOM)
%
%       DOM is the HTML dom representation for Codes that originate from
%       File.

wiki_file_codes_to_dom(String, File, DOM) :-
        (   nb_current(pldoc_file, OrgFile)
        ->  setup_call_cleanup(
                b_setval(pldoc_file, File),
                wiki_codes_to_dom(String, [], DOM0),
                b_setval(pldoc_file, OrgFile))
        ;   setup_call_cleanup(
                b_setval(pldoc_file, File),
                wiki_codes_to_dom(String, [], DOM0),
                nb_delete(pldoc_file))
        ),
	expand_dom(DOM0, DOM1),
	safe_dom(DOM1, DOM).

expand_dom(DOM0, DOM) :-
	dom_expansion(DOM0, DOM), !.
expand_dom(DOM, DOM).

%%	safe_dom(+DOM0, -DOM) is det.
%
%	Remove links using unsafe URL schemes such as `javascript:` from
%	the DOM.  Such links are replaced by `#`.

safe_dom(Var, Var) :-
	var(Var), !.
safe_dom(List0, List) :-
	is_list(List0), !,
	maplist(safe_dom, List0, List).
safe_dom(\include(Target, Type, Options), DOM) :- !,
	(   unsafe_url(Target)
	->  DOM = []
	;   DOM = \include(Target, Type, Options)
	).
safe_dom(\Goal, \Goal) :- !.
safe_dom(Elem0, Elem) :-
	compound(Elem0),
	compound_name_arguments(Elem0, Tag, [Attrs0, Content0]), !,
	safe_attrs(Attrs0, Attrs),
	safe_dom(Content0, Content),
	compound_name_arguments(Elem, Tag, [Attrs, Content]).
safe_dom(Elem0, Elem) :-
	compound(Elem0),
	compound_name_arguments(Elem0, Tag, [Content0]),
	atom(Tag), Tag \== (\), !,
	safe_dom(Content0, Content),
	compound_name_arguments(Elem, Tag, [Content]).
safe_dom(DOM, DOM).

safe_attrs(List0, List) :-
	is_list(List0), !,
	maplist(safe_attr, List0, List).
safe_attrs(Attr0, Attr) :-
	safe_attr(Attr0, Attr).

safe_attr(Attr0, Attr) :-
	(   Attr0 = (Name=Value)
	;   compound(Attr0),
	    compound_name_arguments(Attr0, Name, [Value])
	),
	url_attribute(Name),
	unsafe_url(Value), !,
	(   Attr0 = (Name=_)
	->  Attr = (Name='#')
	;   compound_name_arguments(Attr, Name, ['#'])
	).
safe_attr(Attr, Attr).

url_attribute(href).
url_attribute(src).
url_attribute(action).
url_attribute(formaction).
url_attribute(data).
url_attribute(poster).

%%	unsafe_url(+URL) is semidet.
%
%	True if URL has a scheme other than `http`, `https`, `mailto`
%	or `ftp`.  Browsers ignore leading white space and control
%	characters as well as tabs and newlines inside the scheme, so we
%	remove these before checking.

unsafe_url(URL) :-
	atomic(URL),
	atom_codes(URL, Codes0),
	exclude(ignored_url_char, Codes0, Codes),
	atom_codes(Clean, Codes),
	sub_atom(Clean, B, _, _, :),
	sub_atom(Clean, 0, B, _, Scheme0),
	\+ ( sub_atom(Scheme0, _, _, _, Sep),
	      memberchk(Sep, [/, ?, #])
	    ),
	!,
	downcase_atom(Scheme0, Scheme),
	\+ memberchk(Scheme, [http, https, mailto, ftp]).

ignored_url_char(C) :-
	C =< 0' .


		 /*******************************
		 *	     HOOK WIKI		*
		 *******************************/


wiki_html(_:HTML) -->
	html(swish_markdown:HTML).


:- multifile
	prolog:doc_autolink_extension/2.

prolog:doc_autolink_extension(swinb, notebook).
prolog:doc_autolink_extension(lnk,   permalink).

:- public
	file//2.

%%	file(+File, +Options)//
%
%	Hook that deals with linking other notebooks using the following
%	markdown syntax:
%
%	  ```
%	  - [My first book](mybook.swinb)
%	  - [Label](store.pl)
%	  - [Label](library/lists.pl)
%	  ```

:- multifile
	swish_config:source_alias/2.

file(File, Options) -->
	{ once(sub_atom(File, Pre, _, _Post, /)),
	  sub_atom(File, 0, Pre, _, Alias),
	  swish_config:source_alias(Alias, _Options),
	  option(label(Label), Options),
	  http_location_by_id(swish, Swish),
	  directory_file_path(Swish, File, HREF)
	}, !,
	html(a([class([alias,file]), href(HREF)], Label)).
file(File, Options) -->
	{ storage_file(File),
	  option(label(Label), Options, File),
	  http_location_by_id(swish, Swish),
	  directory_file_path(Swish, p, StoreDir),
	  directory_file_path(StoreDir, File, HREF)
	}, !,
	html(a([class(store), href(HREF)], Label)).
file(File, Options) -->
	pldoc_html:file(File, Options).

