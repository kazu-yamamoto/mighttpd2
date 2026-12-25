---
layout: default
title: Installation
rank: 2
---

## Installation

Mighttpd2 is registered on [Hackage](http://hackage.haskell.org/packages/hackage.html). So you can install Mighttpd2 with the `cabal` command.

### Updating the index of Hackage

You should download the updated index of Hackage.

```shell
% cabal update
```

Note that `cabal` uses the `http_proxy` environment variable.

### Installing Mighttpd2

The following command installs mighttpd2 with HTTP, CGI, reverse proxy and URL rewriting enabled.

```shell
% cabal install mighttpd2
```

Note that the `-jN` option enables parallel installation to save time.

Here is a list of installation flags:

- `tls`: TLS support
- `quic`: QUIC support
- `dhall`: Dhall configuration support (deprecated)

For example, to enable TLS and QUIC, type:

```shell
% cabal install --flags="tls" --flags="quic" mighttpd2
```

### Files installed

Now you can find the following commands in `~/.local/bin`, or in `~/.cabal/bin` if you have the `~/.cabal` directory:

- `mighty`: Mighttpd2, an HTTP server in Haskell
- `mightyctl`: the command to operate Mighttpd2
- `mighty-mkindex`: the command to make `index.html` for files in a directory

Example files are available on GitHub:

- [`example.conf`](https://github.com/kazu-yamamoto/mighttpd2/blob/main/conf/example.conf): an example configuration file for Mighttpd2
- [`example.route`](https://github.com/kazu-yamamoto/mighttpd2/blob/main/conf/example.route): an example route file, which maps URIs to directories
