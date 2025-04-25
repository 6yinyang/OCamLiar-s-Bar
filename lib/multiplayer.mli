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
(** Converts a Unix.sockaddr object to string *)

val client_handler :
  Unix.sockaddr -> Lwt_io.input_channel * Lwt_io.output_channel -> unit Lwt.t
(** Sever-side function to handle client connection

    Raises: Failure if there are no empty spots left in the server *)

val run_server : string -> 'a
(** Starts the server *)

val run_client : string -> unit
(** Creates a client *)
