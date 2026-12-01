:- module(swish_config_trusted_proxy, []).
:- use_module(library(http/http_wrapper)).

/** <module> Trust a reverse proxy at a public address

http_peer/2 finds the address of the  client from the =X-Forwarded-For=,
=X-Real-IP= or =Fastly-Client-IP= headers only if the connection comes
from a trusted proxy.  Any client can add these headers, so by default
only proxies on the local host or a  private network are trusted. SWISH
uses the client address for the `peer_limit` setting of pengines and the
`allow_from` and `deny_from` settings.

If SWISH runs behind a reverse proxy or  load balancer that connects
from a public address, all requests appear to come from that proxy.
Copy this file to `config-enabled` and list the proxy addresses below.

To find out whether this is needed, run the following in the SWISH
toplevel of a worker.  If it prints messages for normal requests, the
proxy connects from a public address and must be listed here.  If it
prints nothing, the proxy is already trusted.

```
?- debug(http(proxy)).
% Ignored forwarded client '...' from untrusted proxy ip(...)
```
*/

:- multifile
    http:trusted_proxy/1.

% Addresses are ip/4 or ip/8 terms.  For example:
%
% http:trusted_proxy(ip(192,0,2,10)).
% http:trusted_proxy(ip(192,0,2,11)).
