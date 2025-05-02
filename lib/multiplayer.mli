open Lwt_io

type game_state
(** AF: [game_state] represents the current state of the game.

    RI: server will not parse any client input unless server is ready for that
    client's input. The state of the game must be consistent with the current
    state of game logic. *)

type client = {
  username : string;
  input : input_channel;
  output : output_channel;
}
(** A connected client is a username plus its input/output channels. *)

val clients : client list ref
(** The current list of connected clients. *)

val broadcast_message : ?exclude:string -> string -> unit Lwt.t
(** Broadcast a message to all clients, optionally excluding one by username. *)

val remove_client : string -> unit
(** Remove a client (by username) from the list of connected clients. *)

val get_outbound_ip : unit -> string
(** Returns the IP used to connect to the server *)

val string_of_sockaddr : Unix.sockaddr -> string
(** [string_of_sockaddr] converts a Unix.sockaddr type to string *)

(* TODO: perhaps remove this to hide it? No need to expose this function
   currently *)
val client_handler :
  Unix.sockaddr -> Lwt_io.input_channel * Lwt_io.output_channel -> unit Lwt.t
(** [client_handler] is a server-side function to handle client connection *)

val run_server : string -> ?port:int -> unit -> 'a
(** [run_server ip ?port] starts the server on the IPv4 address [ip] and
    optional [port] *)

val run_client : string -> string -> ?port:int -> unit -> unit
(** [run_client name ip ?port] creates a client named [name] that connects to an
    IPv4 address [ip] and optional [port] *)
