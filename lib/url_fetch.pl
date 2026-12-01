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


:- module(swish_url_fetch,
          [ url_fetch_options/1,        % -Options
            url_fetch_allowed/2         % +Host, +IP
          ]).
:- use_module(library(socket), [ip_class/2]).
:- use_module(library(debug)).

/** <module> Restrict server-side fetching of URLs

SWISH fetches URLs on behalf of its users, e.g., `?code=URL` and the
`csv`, `scrape` and `sparql` data sources.  These requests come from
the server's network position.  This module provides http_open/3
options that refuse connections to addresses that are not globally
routable, such as the loopback device, private networks and link-local
addresses (including cloud metadata services).

A deployment may allow additional hosts or addresses by defining the
hook swish_config:url_fetch_allowed/2, e.g.

    :- multifile swish_config:url_fetch_allowed/2.

    swish_config:url_fetch_allowed('data.example.org', _IP).

Use `?- debug(url_fetch).` to see refused connections.
*/

:- multifile
    swish_config:url_fetch_allowed/2.   % +Host, +IP

%!  url_fetch_options(-Options) is det.
%
%   Options to add to http_open/3 when fetching a URL on behalf of a
%   user.

url_fetch_options([address_filter(swish_url_fetch:url_fetch_allowed)]).

%!  url_fetch_allowed(+Host, +IP) is semidet.
%
%   True when SWISH may connect to IP, the resolved address of Host, on
%   behalf of a user.  This is the case if IP is a global address or
%   the hook swish_config:url_fetch_allowed/2 succeeds.

url_fetch_allowed(Host, IP) :-
    (   ip_class(IP, global)
    ->  true
    ;   swish_config:url_fetch_allowed(Host, IP)
    ->  true
    ;   debug(url_fetch, 'Refused to fetch from ~p (~p)', [Host, IP]),
        fail
    ).
