val clients : Lwt_io.output_channel list ref
(** the list of client output channel *)

val string_of_sockaddr : Unix.sockaddr -> string
(** converts a Unix.sockaddr object to string *)

val client_handler : Unix.sockaddr -> 'a * Lwt_io.output_channel -> unit Lwt.t
(** function executed by server on the client *)

val run_server : unit -> 'a
(** starts the server *)

val run_client : unit -> unit
(** creates a client *)
