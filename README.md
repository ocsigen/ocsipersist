Ocsipersist
===========

Description
-----------

Ocsipersist is a collection of libraries defining a unified frontend for a number of key/value storage implementations. Ocsipersist is used pervasively in Eliom/Ocsigen to handle sessions and references. It can be used as an extension for ocsigenserver or as a library. Implementations of the following backends currently exist: DBM, PostgreSQL, SQLite.

Installation
------------

Install the backend you want, for instance:

```
opam install ocsipersist-sqlite
```

`ocsipersist` is a virtual library: a program chooses the backend by linking
`ocsipersist-sqlite`, `ocsipersist-dbm` or `ocsipersist-pgsql`. To configure
the backend from Ocsigen Server's configuration file, install and load
`ocsipersist-sqlite-config`, `ocsipersist-dbm-config` or
`ocsipersist-pgsql-config`.

API Reference
-------------

https://ocsigen.org/ocsipersist/latest/
