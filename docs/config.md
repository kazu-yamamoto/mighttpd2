---
layout: default
title: Configuration
rank: 3
---

## Configuration

[Mighttpd2 can be executed without any arguments](operation.html).

Alternatively, you can specify two files when starting Mighttpd2.

```shell
% mighty <config_file> <route_file>
```

You can specify how many cores are used with GHC&#8217;s RTS `-N` option:

```shell
% mighty <config_file> <route_file> +RTS -N4
```

### Configuration file

The old configuration style is still supported, but Mighttpd 2 version 4 or later officially supports the new Dhall-style configuration. Here are the contents of [`example.dhall`](https://github.com/kazu-yamamoto/mighttpd2/blob/master/conf/example.dhall).

```
-- { port : Natural
-- , host : Text
-- , debugMode : Bool
-- , user : Text
-- , group : Text
-- , pidFile : Text
-- , reportFile : Text
-- , logging : Bool
-- , logFile : Text
-- , logFileSize : Natural
-- , logBackupNumber : Natural
-- , indexFile : Text
-- , indexCgi  : Text
-- , statusFileDir : Text
-- , connectionTimeout : Natural
-- , proxyTimeout      : Natural
-- , fdCacheDuration   : Natural
-- , service : Natural
-- , tlsPort : Natural
-- , tlsCertFile   : Text
-- , tlsChainFiles : Text
-- , tlsKeyFile    : Text
-- , quicAddr : List Text
-- , quicPort : Natural
-- , quicDebugDir : Optional Text
-- , quicQlogDir  : Optional Text
-- }
{ port = 80
-- IP address or "*"
, host = "*"
, debugMode = True
-- If available, "nobody" is much more secure for user
, user  = "root"
-- If available, "nobody" is much more secure for group
, group = "root"
, pidFile    = "/var/run/mighty.pid"
, reportFile = "/tmp/mighty_report"
, logging = True
-- The directory must be writable by the user.
, logFile = "/var/log/mighty"
, logFileSize = 16777216 -- bytes
, logBackupNumber = 10
, indexFile = "index.html"
, indexCgi  = "index.cgi"
, statusFileDir = "/usr/local/share/mighty/status"
, connectionTimeout = 30 -- seconds
, proxyTimeout      = 0  -- seconds, 0 is default of http-client, i.e. 30 seconds
, fdCacheDuration   = 10 -- seconds
-- 0 is HTTP only
-- 1 is HTTPS only
-- 2 is for both HTTP and HTTPS
-- 3 is for HTTP, HTTPS and QUIC (HTTP/3)
, service = 0
, tlsPort = 443
-- should change this with an absolute path
, tlsCertFile   = "cert.pem"
-- should change this with an absolute path
, tlsChainFiles = "chain.pem"
-- Currently, tlsKeyFile must not be encrypted
, tlsKeyFile    = "privkey.pem"
, quicPort = 443
, quicAddr = ["127.0.0.1","::1"]
, quicDebugDir = None Text
, quicQlogDir  = None Text
}
```

### Route file

Here are the contents of [`example.route`](https://github.com/kazu-yamamoto/mighttpd2/blob/master/conf/example.route).

```shell
# Example routing for Mighttpd 2

# Domain lists
[localhost www.example.com]

# Entries are looked up in the specified order
# All paths must end with "/"

# A path to CGI scripts should be specified with "=>"
/~alice/cgi-bin/ => /home/alice/public_html/cgi-bin/

# A path to static files should be specified with "->"
/~alice/         -> /home/alice/public_html/
/cgi-bin/        => /export/cgi-bin/

# Reverse proxy rules should be specified with ">>"
# /path >> host:port/path2
# Either "host" or ":port" can be omitted, but not both.
/app/cal/        >> example.net/calendar/
# Yesod app in the same server
/app/wiki/       >> 127.0.0.1:3000/

/                -> /export/www/
```

- A route file consists of blocks.
- A block consists of a domain list and route information.
- A domain list is in the form `[domain1 domain2 ...]`.
- Route information consists of lines for PATHINFO mapping.
- Characters after `#` are ignored.

If `*` is specified as a domain, any `Host:` value is accepted.
Domains are compared case-insensitively and a trailing dot is ignored.

There are four operators to map PATHINFOs (URL parts after `http://domain`) to resources:

- `->`: mapping the PATHINFO of a normal resource to a file/directory. (Note that `index.html` is automatically added internally for directories. You don&#8217;t have to specify `index.html` in the route file.)
- `=>`: mapping the PATHINFO of a CGI path to a directory that contains CGI scripts.
- `>>`: rewriting rules for reverse proxying. You can rewrite the domain, the port and the prefix of PATHINFO.
- `<<`: rewriting rules for URL rewriting with HTTP redirects. You can rewrite the domain, the port and the prefix of PATHINFO.

Routes are matched from the top, and the first match is used. So the following is wrong.

```
# Caution: this is a wrong mapping
[*]
/            -> /export/www/
/~user/      -> /home/user/public_html/
```

The correct route file looks like this:

```
[*]
/~user/      -> /home/user/public_html/
/            -> /export/www/
```
