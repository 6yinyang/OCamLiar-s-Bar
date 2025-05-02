type game_state
(** AF: [game_state] represents the current state of the game.

    RI: server will not parse any client input unless server is ready for that
    client's input. The state of the game must be consistent with the current
    state of game logic. *)

val clients : (string * (Lwt_io.input_channel * Lwt_io.output_channel)) list ref
(** The association list of (name, (input channel, output channel)) *)

val get_outbound_ip : unit -> string
(** Returns the IP used to connect to the server *)

val string_of_sockaddr : Unix.sockaddr -> string
(** [string_of_sockaddr] converts a Unix.sockaddr type to string *)

(* TODO: perhaps remove this to hide it? No need to expose this function
   currently *)
val client_handler :
  Unix.sockaddr -> Lwt_io.input_channel * Lwt_io.output_channel -> unit Lwt.t
(** [client_handler] is a server-side function to handle client connection

    Raises: Failure if there are no empty spots left in the server *)

val run_server : string -> ?port:int -> unit -> 'a
(** [run_server ip] starts the server on the IPv4 address [ip] *)

val run_client : string -> string -> ?port:int -> unit -> unit
(** [run_client ip] creates a client that connects to an IPv4 address [ip] *)
