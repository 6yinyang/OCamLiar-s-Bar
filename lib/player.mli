module Player : sig
  type t

  (* Create a new player *)
  val create : int -> string -> Unix.file_descr option -> t

  (* Card management *)
  val add_cards : t -> Card.t list -> unit
  val remove_cards : t -> Card.t list -> unit
  val has_cards : t -> bool
  val get_hand : t -> Card.t list

  (* Roulette mechanics *)
  val play_roulette : t -> bool
  val reset_roulette : t -> unit
  val get_roulette_probability : t -> float

  (* Player status *)
  val kill : t -> unit
  val is_alive : t -> bool
  val get_id : t -> int
  val get_name : t -> string

  (* Reset functions *)
  val reset_for_round : t -> t
  val reset_for_game : t -> t
end
