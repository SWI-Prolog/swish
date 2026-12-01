/*  Part of SWISH

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@cs.vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (C): 2026, SWI-Prolog Solutions b.v.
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


:- module(swish_safe_url,
          [ unsafe_url/1                % +URL
          ]).
:- use_module(library(apply)).
:- use_module(library(lists)).

/** <module> Check URLs in user-provided content

Used to remove links with schemes such as `javascript:` or `data:` from
HTML and SVG generated from user-provided content.
*/

%!  unsafe_url(+URL) is semidet.
%
%   True if URL has a scheme other  than   `http`,  `https`, `mailto` or
%   `ftp`. Browsers ignore leading white space  and control characters
%   as well as tabs and newlines inside   the scheme, so we remove these
%   before checking.  URLs without a scheme (relative URLs) are safe.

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
