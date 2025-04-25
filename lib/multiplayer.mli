val clients : Lwt_io.output_channel list ref
(** the list of client output channel *)

val get_outbound_ip : unit -> string
(** returns the IP used to connect to the server *)

val string_of_sockaddr : Unix.sockaddr -> string
(** converts a Unix.sockaddr object to string *)

val client_handler : Unix.sockaddr -> 'a * Lwt_io.output_channel -> unit Lwt.t
(** sever-side function to handle client connection *)

val run_server : string -> 'a
(** starts the server *)

val run_client : string -> unit
(** creates a client *)
