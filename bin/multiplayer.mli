open Unix
open Lwt
open Lwt_io
open Final_proj
open Player

type client = {
  address : Unix.sockaddr;
  input : input_channel;
  output : output_channel;
  player : player;
  mutable is_admin : bool;
}
(** AF: represents a client with its address, input channel, output channel, the
    ingame player it corresponds to, and if its the host/admin (can start game)

    RI: client must be connected to server *)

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

val run_server : string -> ?port:int -> unit -> unit
(** [run_server ip ?port] starts the server on the IPv4 address [ip] and
    optional [port] to begin accepting clients. This call does not return until
    the server exits (via exception or shutdown). *)

val run_client : string -> string -> ?port:int -> unit -> unit
(** [run_client name ip ?port] creates a client named [name] that connects to an
    IPv4 address [ip] and optional [port]. This call does not return until the
    client disconnects. *)
