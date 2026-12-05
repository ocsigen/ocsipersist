# ocsipersist-pgsql

PostgreSQL backend for Ocsipersist. For the API documentation, see module [`Ocsipersist`](https://ocsigen.org/ocsipersist/latest/ocsipersist/Ocsipersist/index.html) of package `ocsipersist`. This page describes how to configure the PostgreSQL backend.

## Using as a library

If you are not using Ocsigen Server's configuration file, add libraries `ocsipersist-pgsql` and `ocsipersist-pgsql.settings` to the executable in your Dune file, and use module [`Ocsipersist_settings`](./Ocsipersist_settings.md) to configure the connection to the database. Every setting is optional: by default, the connection follows the usual PostgreSQL environment variables (`$PGHOST`, `$PGPORT`, `$PGUSER`, `$PGPASSWORD`), and the name of the database is `ocsipersist`. In practice, set the host (or `$PGHOST`): otherwise PG'OCaml uses a Unix domain socket directory chosen when it was built, which may not exist on your machine. The database must exist: Ocsipersist creates its tables, not the database. Set the settings before `Ocsipersist.init ()`, which must be called before the first access to the database.

```ocaml
let () =
  Ocsipersist_settings.set_host "localhost";
  Ocsipersist_settings.set_user "ocsipersist";
  Ocsipersist.init ()
```

## Using with Ocsigen Server: ocsipersist-pgsql-config

If you want to configure Ocsipersist-pgsql from Ocsigen Server's configuration file, use package [ocsipersist-pgsql-config](https://ocsigen.org/ocsipersist/latest/ocsipersist-pgsql-config/Ocsipersist_config/index.html).
