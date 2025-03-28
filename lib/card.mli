(** Card Interface *)

(* Types of cards in Liar's Bar *)
type t

val string_of_card : t -> string

(* 6 Aces, 6 Kings, 6 Queens, 2 Jokers *)
val full_deck : t list
val shuffle : t list -> t list

(* Deals [num_cards] to [num_players] from the deck. Returns a pair where the
   first element is a list of hands (where each hand is a list of cards) and the
   second element is the remaining deck after dealing. *)
val deal_cards : t list -> int -> int -> t list list * t list
val is_joker : t -> bool
