/*  Part of SWISH

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@cs.vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (C): 2017, VU University Amsterdam
			 CWI Amsterdam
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

:- module(swish_session, []).

/** <module> Setup SWISH sessions

Various parts of SWISH require HTTP sessions.  At some point the session
options need to be set.  That  is   achieved  by  loading this file just
before all is finished and this   _after_ loading config files, plugins,
etc.

Currently we set global  session  options.   In  later  versions  we may
examine settings and configuration provided  by   the  modules that need
sessions.
*/

% if sessions are loaded
:- if(current_predicate(http_session:http_in_session/1)).
:- use_module(library(http/http_session)).

:- initialization setup_sessions.

setup_sessions :-
    http_set_session_options(
        [ create(noauto),
          timeout(7200),                        % 2 hours
          gc(active)
        ]),
    set_http_only,
    set_secure.

%!  set_http_only
%
%   Set session cookie ``HttpOnly`` if  this   is  supported  by Prolog.
%   Requires SWI-Prolog 9.3.33 or later.

set_http_only :-
    http_session:session_setting(http_only(_)),
    !,
    http_set_session_options(
        [ http_only(true)
        ]).
set_http_only.

%!  set_secure
%
%   Set the ``Secure`` attribute on the session cookie if the session is
%   created over HTTPS, so local deployments can still use plain HTTP.
%   Behind a reverse proxy this requires the session option
%   proxy_enabled(true).  Requires a SWI-Prolog version that supports
%   secure(auto).

set_secure :-
    catch(http_set_session_options([secure(auto)]), error(_,_), true).

:- endif.
