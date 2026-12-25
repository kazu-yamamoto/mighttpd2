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

Now you can find the following:

- `~/.cabal/bin/mighty`: Mighttpd2, an HTTP server in Haskell
- `~/.cabal/bin/mightyctl`: the command to operate Mighttpd2
- `~/.cabal/bin/mighty-mkindex`: the command to make index.html for files in a directory
- `~/.cabal/share/mighttpd-x.y.z/example.conf`: an example configuration file for Mighttpd2
- `~/.cabal/share/mighttpd-x.y.z/example.route`: an example route file, which maps URIs to directories

If you use a Mac, please check `~/Library/Haskell`.
