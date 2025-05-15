type player

(* Create a new player *)
val create : int -> string -> player

(* Card management *)
val set_hand : player -> Card.t list -> player
val add_cards : player -> Card.t list -> player
val remove_cards : player -> Card.t list -> player
val has_cards : player -> bool
val get_hand : player -> Card.t list

(* Roulette mechanics *)
val play_roulette : player -> bool
val reset_roulette : player -> player
val get_roulette_probability : player -> float
val get_roulette_chance : player -> string

(* Player status *)
val kill : player -> player
val is_alive : player -> bool
val get_id : player -> int
val get_name : player -> string

(* Reset functions *)
val reset_for_round : player -> player
val reset_for_game : player -> player
