open Card
open Roulette
open Player

(** AF: The various states a game could be in.

    RI: A concurrency game's game state should never be Static *)
type game_state =
  | Static
  | Waiting
  | Starting
  | PlacingCards of player
  | DecidingAction of player
  | RouletteAction of player
  | GameEnd

(** AF: The rank of the table card *)
type table_card =
  | Ace
  | King
  | Queen

type game
(** AF: represents a game with a game state, list of players, the current table
    card, a deck, and the current player *)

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

val init_game : int -> game
(** Creates a Static game *)

val init_game_conc : player list -> game
(** The concurrency version of [init_game], creates a game with a list of
    players with the first player as the starting player *)

val game_state_to_string : game_state -> string
(* Converts the game state to a string *)

val game_to_string : game -> string
(** Converts the game to a string *)

val string_of_tabl_card : table_card -> string
(** [string_of_tabl_card] converts a [table_card] to its string representation.
*)

val reset_game_for_round : game -> unit
(** [reset_game_for_round game] resets the deck and hands for a new round,
    preserving alive players and setting the next current player appropriately.
*)
