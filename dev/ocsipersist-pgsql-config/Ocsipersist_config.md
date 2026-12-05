# Module `Ocsipersist_config`

If you are using the PostgreSQL backend of Ocsipersist with Ocsigen Server with a configuration file, install package `ocsipersist-pgsql-config` and use the following configuration tags. All attributes of the `database` tag are optional: `host`, `port`, `user`, `password`, `database` (the name of the database, `"ocsipersist"` by default), `unix_domain_socket_dir` and `size_conn_pool` (the maximum number of connections, `16` by default). They have the same meaning and defaults as the functions of `Ocsipersist_settings` in package `ocsipersist-pgsql`. The database must exist: Ocsipersist creates its tables, not the database.

One can either define a host to connect to (the values below are examples):

```xml
<extension findlib-package="ocsipersist-pgsql-config">
  <database
     host="localhost"
     port="5432"
     user="ocsipersist"
     password="<secret>"
     database="ocsipersist"
     size_conn_pool = "16"
  />
</extension>
```
Or a UNIX domain socket:

```xml
<extension findlib-package="ocsipersist-pgsql-config">
  <database
    unix_domain_socket_dir = "pgsql_socket"
    user="ocsipersist"
    password="<secret>"
    size_conn_pool = "16"
  />
</extension>
```
