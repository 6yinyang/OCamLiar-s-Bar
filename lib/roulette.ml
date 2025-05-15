type t = {
  mutable chambers : bool array; (* false = empty, true = bullet *)
  mutable current_chamber : int; (* 0-5 *)
}

(* Create a new roulette with a bullet in a random chamber *)
let create () =
  let chambers = Array.make 6 false in
  let bullet_position = Random.int 6 in
  chambers.(bullet_position) <- true;
  { chambers; current_chamber = 0 }

(* Pull the trigger and return whether the bullet was fired *)
let pull_trigger roulette =
  let result = roulette.chambers.(roulette.current_chamber) in
  roulette.current_chamber <- (roulette.current_chamber + 1) mod 6;
  result

(* Get the current probability of being shot *)
let current_probability roulette =
  let remaining_chambers = 6 - roulette.current_chamber in
  let bullet_in_remaining =
    Array.fold_left
      (fun count has_bullet -> if has_bullet then count + 1 else count)
      0
      (Array.sub roulette.chambers roulette.current_chamber remaining_chambers)
  in
  if remaining_chambers = 0 then 0.0
  else float_of_int bullet_in_remaining /. float_of_int remaining_chambers

let current_chance roulette =
  let remaining_chambers = 6 - roulette.current_chamber in
  let bullet_in_remaining =
    Array.fold_left
      (fun count has_bullet -> if has_bullet then count + 1 else count)
      0
      (Array.sub roulette.chambers roulette.current_chamber remaining_chambers)
  in
  if remaining_chambers = 0 || bullet_in_remaining = 0 then "x/x"
  else Printf.sprintf "1/%d" remaining_chambers

(* Reset the roulette with a new random bullet position *)
let reset roulette =
  let chambers = Array.make 6 false in
  let bullet_position = Random.int 6 in
  chambers.(bullet_position) <- true;
  roulette.chambers <- chambers;
  roulette.current_chamber <- 0
