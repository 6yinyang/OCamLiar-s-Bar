open Card
open Roulette

type player = {
  id : int;
  mutable hand : Card.t list;
  mutable alive : bool;
  mutable roulette : Roulette.t;
}

type table_card =
  | Ace
  | King
  | Queen

type t

val init_game : int -> t
val players : t -> player list
val table_card : t -> table_card
val current_deck : t -> Card.t list
val print_game_state : t -> unit
