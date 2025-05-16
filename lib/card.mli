type t =
  | Ace
  | King
  | Queen
  | Joker  (** Types of cards in Liar's Bar *)

val string_of_card : t -> string
(** [string_of_card c] returns the string representation of card [c]. *)

val full_deck : t list
(** How many cards are in a full deck: 6 Aces, 6 Kings, 6 Queens, 2 Jokers *)

val shuffle : t list -> t list
(** [shuffle deck] returns a new list with the elements of [deck] in random
    order. *)

val deal_cards : t list -> int -> int -> t list list * t list
(** Deals [num_cards] to [num_players] from the deck. Returns a pair where the
    first element is a list of hands (where each hand is a list of cards) and
    the second element is the remaining deck after dealing. *)

val is_joker : t -> bool
(** [is_joker c] returns [true] if card [c] is a Joker, [false] otherwise. *)

val string_of_cards : t list -> string
(** [string_of_cards cards] returns a string representation of the list [cards],
    e.g. "[Ace,King,Queen]". *)

val string_of_hand_w_indices : t list -> string
(** [string_of_hand_w_indices hand] returns a display string of [hand] with each
    card preceded by its index, e.g. "0:Ace, 1:Queen". *)
