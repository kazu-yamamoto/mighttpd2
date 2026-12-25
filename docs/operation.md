---
layout: default
title: Operation
rank: 4
---

## Operation

### Executing Mighttpd2 without configuration files

If Mighttpd2 built without TLS and QUIC is executed without any arguments, it runs in debug mode,
taking the current directory as the document root. If executed with
root privileges, it binds to port 80.

```shell
% sudo mighty
http://localhost/
```

Otherwise, it binds to port 8080.

```shell
% mighty
http://localhost:8080/
```

### Executing Mighttpd2 with configuration files

If you want to use a port less than 1024, typically port 80, you need root privileges.

```shell
% sudo mighty <config_file> <route_file>
Serving on port 80 and detaching this terminal...
(If errors occur, they will be written in "/tmp/mighty_report".)
```

The suffix of `<config_file>` should be `.dhall`. Due to a limitation of Dhall, its path should start with `./` (e.g. `./example.dhall`).

Otherwise (e.g. port 8000), you can execute Mighttpd2 without root privileges.

```shell
% mighty <config_file> <route_file>
Serving on port 8000 and detaching this terminal...
(If errors occur, they will be written in "/tmp/mighty_report".)
```

The process creates a file which contains its process ID. `pidFile` in `<config_file>` is used for the file name.

### Specifying how many cores are used

To specify how many cores are used, use GHC's RTS `-Nx` option. The following
is an example of using 4 cores:

```shell
% sudo mighty <config_file> <route_file> +RTS -N4
Serving on port 80 and detaching this terminal...
(If errors occur, they will be written in "/tmp/mighty_report".)
```

If you want to use all cores, specify `-N` without a number:

```shell
% sudo mighty <config_file> <route_file> +RTS -N
Serving on port 80 and detaching this terminal...
(If errors occur, they will be written in "/tmp/mighty_report".)
```

### Troubleshooting

Runtime errors are written to `/tmp/mighty_report`. This file also contains some status information.

### Stopping

Use `mightyctl stop`.

```shell
% sudo mightyctl stop
```

Or

```shell
% mightyctl stop
```

### Reloading the route file and the certificate

Use `mightyctl reload`.
It reads the route file and, for HTTPS and HTTP/3, the certificate,
the chain and the key files again.
If a file cannot be read, Mighttpd 2 keeps using the old one.
Since Mighttpd 2 has switched to `User` and `Group` by then,
these files must be readable by them.

```shell
% sudo mightyctl reload
```

Or

```shell
% mightyctl reload
```

You can see what happened in `/tmp/mighty_report`:

```shell
18 May 2012 11:34:04: pid = 21476: Mighty started
18 May 2012 11:35:02: pid = 21476: Mighty reloaded
18 May 2012 11:35:02: pid = 21476: Mighty reloaded credentials
```

### Upgrading

Use `mightyctl retire` to let the current processes enter retiring mode.
In this mode, Mighttpd 2 stops accepting new connections but keeps serving existing ones. After all existing connections are completed, Mighttpd 2 exits.

```shell
sudo mightyctl retire; sudo <new-mighty> conf route
```

or

```shell
mightyctl retire; <new-mighty> conf route
```

The new Mighttpd 2 exits with failure if the retiring one still holds
the port. In this case, run it again. `utils/restart.sh` retries it.

You can see what happened in `/tmp/mighty_report`:

```shell
21 May 2012 10:59:39: pid = 21476: Mighty retiring
21 May 2012 10:59:39: pid = 29837: Mighty started
21 May 2012 10:59:39: pid = 21479: Mighty retired
```

### Watching

If you want to know how many connections exist, use `mightyctl info`. If both a serving Mighttpd2 and a retiring Mighttpd2 exist, you need to specify one of their process IDs.

```shell
% sudo mightyctl info
```

or

```shell
% mightyctl info
```

You can see the results in `/tmp/mighty_report`:

```shell
19 May 2012 18:19:41: pid = 21479: Retiring: # of connections = 9
```

### Making an index of files in a directory

Mighttpd2 does not dynamically create `index.html` for a directory even if the directory does not contain one. This is for security reasons. If you want to make the files in a directory public, you need to create `index.html` with the `mighty-mkindex` command beforehand.

```shell
% cd <target_directory>
% mighty-mkindex
```
