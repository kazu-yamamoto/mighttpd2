# ChangeLog for mighttpd2

## 4.0.13

Dhall support is deprecated and may be removed in a future version.

* Reload the certificate on SIGHUP
  [#30](https://github.com/kazu-yamamoto/mighttpd2/pull/30)
* Require warp 3.5, warp-tls 3.4.20, quic 0.4 and warp-quic 0.1
  [#31](https://github.com/kazu-yamamoto/mighttpd2/pull/31)
* Fix typos and grammar
  [#32](https://github.com/kazu-yamamoto/mighttpd2/pull/32)
* Fix 502 for POST through the reverse proxy
  [#33](https://github.com/kazu-yamamoto/mighttpd2/pull/33)
* Fix running as root on macOS
  [#34](https://github.com/kazu-yamamoto/mighttpd2/pull/34)

## 4.0.12

* Retiring stops the servers through warp's shutdown handler instead of
  closing their sockets: each stops accepting and finishes what it is
  serving, and HTTP/3 connections are sent GOAWAY and finish too.
* Requiring warp 3.4.21, warp-tls 3.4.17, quic 0.3.20 and warp-quic
  0.0.5.
* Building with unix < 2.8 again.

## 4.0.11

* Requiring wai-app-file-cgi 3.3, which decodes paths by itself.
  The original request is passed to it so that paths containing
  `%` are not decoded twice.
* Security:
  * Hidden files/directories are checked on the decoded path
    split by both `/` and `\`. Previously, `/%2egit/config` was
    served.
  * The supplementary groups of root are dropped when switching
    the user.
  * The report file is not written through a symbolic link.
  * `mighty-mkindex` escapes file names.
* SIGCHLD is not ignored anymore since wai-app-file-cgi reaps CGI
  processes.
* `Index_Cgi:` is used instead of the fixed `index.cgi`.
* Domains in routing files are matched case-insensitively ignoring
  a trailing dot.
* Mighty exits with failure if it cannot bind ports.
  `utils/restart.sh` retries starting a new Mighty.
* Values of wrong types in configuration files are rejected and
  unknown keys are reported.
* `mightyctl` finds Mighty by its exact process name.
* Showing why TLS credentials cannot be loaded.
* Flushing stdout after reporting in the debug mode.

## 4.0.10

* Allowing latest libraries.

## 4.0.9

* Mighty does not allow hidden files/directories in URL but
  now "/.well-known/" is allowed for Let's Encrypt.
* Adding utils/restart.sh which can be used with `certbot` (Let's Encrypt).
* Don't write error messages to `mighty_report`.

## 4.0.8

* `mightyctl info` now lets `mighty` display running threads to stdout.
* Removing `unliftio`.
* Fixing a bug where multiple addresses cannot be specified to
  `opt_quic_addr`.

## 4.0.7

* Using runQUICSocket. Requiring quic v0.2 implicitly.

## 4.0.6

* Fixing the "trailing" parser.

## 4.0.5

* Using session tickets instead of in-memory session DB.

## 4.0.4

* Proper RTS options.
* Fix for "-f tls" but opt_service is 0.
  [#27](https://github.com/kazu-yamamoto/mighttpd2/pull/27)

## 4.0.3

* IMPORTANT: using TLS 1.2 and TLS 1.3 only.
* IMPORTANT: stop using server push.
* Supporting QUIC v2.

## 4.0.2

* Supporting GHC 9.0.

## 4.0.1

* Including Program/Mighty/Dhall/Option.dhall.

## 4.0.0

* HTTP/3 on QUIC support: the "Service" field should be 3.
  New configuration fields:
  - Quic_Addr
  - Quic_Port
  - Quic_Debug_Dir
  - Quic_Qlog_Dir
* Dhall configuration support by Alex Mouton: if the suffix of the first argument is ".dhall", it is parsed as Dhall. Due to Dhall limitation, it should start with "./":
  - mighty ./conf.dhall route
* Dropping capability except BIND on Linux:
  - see https://kazu-yamamoto.hatenablog.jp/entry/2020/12/04/141308
  - see https://kazu-yamamoto.hatenablog.jp/entry/2020/12/10/150731
