open Unix
open Lwt
open Lwt_io

type client = {
  address : sockaddr;
  username : string;
  output : output_channel;
}

(** The various states a game can be in. *)
type game_state =
  | Waiting  (** Waiting for players to join. *)
  | Starting  (** Starting the game, dealing cards, etc. *)
  | TurnAction  (** Player is picking cards or accusing. *)
  | TurnEnd  (** Player has acted; wrap up turn. *)
  | RouletteAction  (** Player is playing Roulette. *)
  | RouletteEnd  (** Roulette round finished. *)
  | Resetting  (** Redeal cards, select new table card. *)
  | GameEnd  (** Only one player remains; game over. *)

val server_port : int
(** The default port the server listens on. *)

val clients : client list ref
(** Mutable reference to the list of connected clients. *)

val get_outbound_ip : unit -> string
(** Get the machine’s outbound IP (e.g. by connecting to 8.8.8.8:53). *)

val string_of_sockaddr : sockaddr -> string
(** Convert a Unix.sockaddr to a human-readable string. *)

val broadcast_message : ?exclude:sockaddr -> string -> unit Lwt.t
(** Broadcast [message] to all connected clients.
    @param exclude optionally skip the client at this address *)

val remove_client : sockaddr -> unit
(** Remove the client at [address] from {!clients}. *)

val count_players : ?count:int -> 'a list -> int
(** Count the number of elements in a list.
    @param count start the counter at [count] (default 0) *)

val client_handler : sockaddr -> input_channel * output_channel -> unit Lwt.t
(** Handle a newly connected client. The first argument is the peer’s sockaddr;
    the second is their input/output channels. *)

val run_server : ip_address:string -> port:int -> unit
(** Start the server: bind to [ip_address]:[port] and begin accepting clients.
    This call does not return until the server exits (via exception or
    shutdown). *)

val run_client : ip_address:string -> port:int -> username:string -> unit
(** Connect as a client to [ip_address]:[port] under the given [username]. This
    call does not return until the client disconnects. *)
