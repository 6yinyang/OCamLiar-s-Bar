type t
(** Represents a revolver with 6 chambers, one of which contains a bullet *)

val create : unit -> t
(** [create ()] creates a new roulette with a bullet in a random chamber *)

val pull_trigger : t -> bool
(** [pull_trigger roulette] pulls the trigger and returns whether the bullet was
    fired The cylinder rotates to the next chamber after firing *)

val current_probability : t -> float
(** [current_probability roulette] returns the current probability of being shot
    as a float between 0.0 and 1.0 *)

val current_chance : t -> string
(** [current_chance roulette] returns the current chance (1/5, 1/6, 1/2, etc.)
    of being shot as a string. Returns "x/x" if unemptied chambers do not
    contain a bullet. *)

val reset : t -> unit
(** [reset roulette] resets the roulette with a new random bullet position and
    returns the chamber to the initial position *)
