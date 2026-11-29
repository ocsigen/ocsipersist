(** Settings of the PostgreSQL backend, for programs that do not use Ocsigen
    Server's configuration file. Set them before [Ocsipersist.init ()].

    Unless stated otherwise, a setting that is not set falls back on the
    default of PG'OCaml, which reads the usual PostgreSQL environment
    variables. The database must exist: Ocsipersist creates its tables, not
    the database. *)

val set_host : string -> unit
(** [set_host host] sets the host of the PostgreSQL server. A [host] starting
    with [/] is the directory of a Unix domain socket. Defaults to [$PGHOST],
    or else a Unix domain socket in a directory chosen when PG'OCaml was
    built, which may not suit your system: in practice, set the host, or
    [$PGHOST]. Setting both a host and {!set_unix_domain_socket_dir} makes
    the first access to the database fail. *)

val set_port : int -> unit
(** [set_port port] sets the port of the PostgreSQL server. Defaults to
    [$PGPORT], or else [5432]. *)

val set_user : string -> unit
(** [set_user user] sets the user name. Defaults to [$PGUSER], or else the
    name of the user running the program. *)

val set_password : string -> unit
(** [set_password password] sets the password. Defaults to [$PGPASSWORD], or
    else an empty password. *)

val set_database : string -> unit
(** [set_database name] sets the name of the database. Defaults to
    ["ocsipersist"]: [$PGDATABASE] is not used. *)

val set_unix_domain_socket_dir : string -> unit
(** [set_unix_domain_socket_dir dir] connects through the Unix domain socket
    of the server in directory [dir], instead of a host. *)

val set_connexion_pool_size : int -> unit
(** [set_connexion_pool_size n] sets the maximum number of connections to the
    database. Defaults to [16]. *)

(**/**)

val host : string option ref
val port : int option ref
val user : string option ref
val password : string option ref
val database : string ref
val unix_domain_socket_dir : string option ref
val size_conn_pool : int ref
