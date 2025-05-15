type t =
  | Ace
  | King
  | Queen
  | Joker  (** Types of cards in Liar's Bar *)

val string_of_card : t -> string
(**  *)

val full_deck : t list
(** How many cards are in a full deck: 6 Aces, 6 Kings, 6 Queens, 2 Jokers *)

val shuffle : t list -> t list
(**  *)

val deal_cards : t list -> int -> int -> t list list * t list
(** Deals [num_cards] to [num_players] from the deck. Returns a pair where the
    first element is a list of hands (where each hand is a list of cards) and
    the second element is the remaining deck after dealing. *)

val is_joker : t -> bool
(**  *)

val string_of_cards : t list -> string
val string_of_hand_w_indices : t list -> string
