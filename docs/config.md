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

Here are the contents of [`example.conf`](https://github.com/kazu-yamamoto/mighttpd2/blob/main/conf/example.conf).

```
# Example configuration for Mighttpd 2
Port: 80
# IP address or "*"
Host: *
Debug_Mode: Yes # Yes or No
# If available, "nobody" is much more secure for User:
User: root
# If available, "nobody" is much more secure for Group:
Group: root
Pid_File: /var/run/mighty.pid
Report_File: /tmp/mighty_report
Logging: Yes # Yes or No
# The directory must be writable by User:
Log_File: /var/log/mighty
Log_File_Size: 16777216 # bytes
Log_Backup_Number: 10
Index_File: index.html
Index_Cgi: index.cgi
Status_File_Dir: /usr/local/share/mighty/status
Connection_Timeout: 30 # seconds
Proxy_Timeout: 0 # seconds, 0 is default of http-client, i.e. 30 seconds
Fd_Cache_Duration: 10 # seconds
# 0 is HTTP only
# 1 is HTTPS only
# 2 is for both HTTP and HTTPS
# 3 is for HTTP, HTTPS and QUIC (HTTP/3)
Service: 0
Tls_Port: 443
# should change this with an absolute path
Tls_Cert_File: cert.pem
# should change this with comma-separated absolute paths
Tls_Chain_Files: chain.pem
# Currently, Tls_Key_File must not be encrypted
Tls_Key_File: privkey.pem # should change this with an absolute path
Quic_Addr: 0.0.0.0,::
Quic_Port: 443
#Quic_Debug_Dir: /var/log/mighty/quic-debug/
#Quic_Qlog_Dir: /var/log/mighty/qlog/
```

#### Dhall (deprecated)

If Mighttpd2 is built with the `dhall` flag and the suffix of `<config_file>` is `.dhall`, the file is parsed as [Dhall](https://dhall-lang.org/). See [`example.dhall`](https://github.com/kazu-yamamoto/mighttpd2/blob/main/conf/example.dhall). Due to a limitation of Dhall, its path should start with `./` (e.g. `./example.dhall`).

Dhall support is deprecated and may be removed in a future version. Please use the format above.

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

#### Hidden files

For security reasons, a path containing a segment that starts with `.` (e.g. `/.git/config`) is answered with 400 Bad Request. The only exception is `/.well-known/` at the top of the path, which is used by ACME (e.g. Let's Encrypt).
