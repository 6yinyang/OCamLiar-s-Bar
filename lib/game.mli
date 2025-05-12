open Card
open Roulette

(** The various states a game could be in. *)
type game_state =
  | Static
  | Waiting
  | PlacingCards
  | DecidingAction
  | Accusation
  | RouletteAction
  | Resetting
  | GameEnd

type player = {
  id : int;
  mutable hand : Card.t list;
  mutable alive : bool;
  mutable roulette : Roulette.t;
}
(**  *)

type table_card = Card.t
(**  *)

type t
(**  *)

val update_game_state : t -> game_state -> unit
(** [update_game_state game state] changes the state of [game] to [state] *)

val update_players : t -> player list -> unit
(** [update_players game lst] changes the players of [game] to [lst] *)

val update_table_card : t -> table_card -> unit
(** [update_table_card game card] changes the table card of [game] to [card] *)

val update_curr_deck : t -> Card.t list -> unit
(** [update_curr_deck game deck] changes the deck of [game] to [deck] *)

val update_curr_player : t -> player -> unit
(** [update_curr_player game player] changes the current player of [game] to
    [player] *)

val get_game_state : t -> game_state
(** [get_game_state game] returns the game state of [game] *)

val get_players : t -> player list
(** [get_players game] returns the players list of [game] *)

val get_table_card : t -> table_card
(** [get_table_card game] returns the table card of [game] *)

val get_curr_deck : t -> Card.t list
(** [get_curr_deck game] returns the current deck of [game] *)

val get_curr_player : t -> player
(** [get_curr_player game] returns the current player of [game] *)

val remove_cards : t -> int -> Card.t -> unit

val random_table_card : unit -> table_card
(** [random_table_card ()] returns a random table card *)

val next_player : t -> player
(** [next_player game] recursively searches for the next consecutive alive
    player by id in [game] and returns the next player. If the next player is
    the current player, that mean it is the only player remaining (alive).

    Requires: [game.players] is not empty and [game.current_player] still exists
    and is alive. *)

val init_game : int -> t
(**  *)

val reset_round : t -> unit

val print_game_status : t -> unit
(**  *)
