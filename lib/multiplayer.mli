type c
(** AF: [c] represents an option client type consisting of its out channel and
    name, which the client must input upon connecting to the server.

    RI: If the client is connected, c must be [Some] of a valid client out
    channel and a name. If there is no client connected (at a specific array
    index in [clients]), [c] must be [None] *)

type game_state
(** AF: [game_state] represents the current state of the game.

    RI: server will not parse any client input unless server is ready for that
    client's input. The state of the game must be consistent with the current
    state of game logic. *)

val clients : c array
(** The array of client output channel and name *)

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

val run_server : string -> 'a
(** [run_server ip] starts the server on the IPv4 address [ip] *)

val run_client : string -> unit
(** [run_client ip] creates a client that connects to an IPv4 address [ip] *)
