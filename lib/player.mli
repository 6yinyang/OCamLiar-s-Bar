type player

(* Create a new player *)
val create : int -> string -> player
(** Create a new player with the given ID and name *)

(* Card management *)
val set_hand : player -> Card.t list -> player
(** updates a player's hand to a new list of cards *)

val add_cards : player -> Card.t list -> player
(** adds a card to a player's hand *)

val remove_cards : player -> Card.t list -> player
(** remove a list of specified cards from a player's hand *)

val has_cards : player -> bool
(** returns true if player has cards *)

val get_hand : player -> Card.t list
(** gets the Card list of a player *)

(* Roulette mechanics *)
val play_roulette : player -> bool
(** Triggers a roulette play on player, returns if player was shot or not *)

val reset_roulette : player -> player
(** Resets a player's roulette revolver *)

val get_roulette_probability : player -> float
(** Gets a float of the player's probability of being shot *)

val get_roulette_chance : player -> string
(** Gets a string fraction representation of the player's probability of being
    shot *)

(* Player status *)
val kill : player -> player
(** Kills a player, making their alive status = false *)

val is_alive : player -> bool
(** Checks if a player is alive *)

val get_id : player -> int
(** Gets a player's id *)

val get_name : player -> string
(** Gets a player's name *)

(* Reset functions *)
val reset_for_round : player -> player
(** resets a player for a new round *)

val reset_for_game : player -> player
(** resets a player for a new game *)
