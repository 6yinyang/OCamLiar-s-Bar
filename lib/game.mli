open Card
open Roulette
open Player

(** The various states a game could be in. *)
type game_state =
  | Static
  | Waiting
  | Starting
  | PlacingCards of player
  | DecidingAction of player
  | RouletteAction of player
  | GameEnd

type table_card =
  | Ace
  | King
  | Queen  (**  *)

type game
(**  *)

val empty_game : game
(** placeholder game for assigning a reference in server concurrency *)

val update_game_state : game -> game_state -> unit
(** [update_game_state game state] changes the state of [game] to [state] *)

val update_players : game -> player list -> unit
(** [update_players game lst] changes the players of [game] to [lst] *)

val update_table_card : game -> table_card -> unit
(** [update_table_card game card] changes the table card of [game] to [card] *)

val update_curr_deck : game -> Card.t list -> unit
(** [update_curr_deck game deck] changes the deck of [game] to [deck] *)

val update_curr_player : game -> player -> unit
(** [update_curr_player game player] changes the current player of [game] to
    [player] *)

val get_game_state : game -> game_state
(** [get_game_state game] returns the game state of [game] *)

val get_players : game -> player list
(** [get_players game] returns the players list of [game] *)

val get_table_card : game -> table_card
(** [get_table_card game] returns the table card of [game] *)

val get_curr_deck : game -> Card.t list
(** [get_curr_deck game] returns the current deck of [game] *)

val get_curr_player : game -> player
(** [get_curr_player game] returns the current player of [game] *)

val random_table_card : unit -> table_card
(** [random_table_card ()] returns a random table card *)

val next_player : game -> player
(** [next_player game] searches for the next consecutive alive player by
    position in [game.players] and returns the next player.

    Requires: [game.players] is not empty and [game.current_player] still exists
    and is alive. Otherwise raises [Failure]. *)

val prev_player : game -> player
(** [prev_player game] searches for the previous consecutive alive player by
    position in [game.players] and returns the previous player.

    Requires: [game.players] is not empty and [game.current_player] still exists
    and is alive. Otherwise raises [Failure]. *)

val init_game : int -> game
(** Creates a Static game *)

val init_game_conc : player list -> game
(** The concurrency version of [init_game] *)

val game_to_string : game -> string
(** Converts the game to a string *)

val string_of_tabl_card : table_card -> string
val reset_game_for_round : game -> unit
