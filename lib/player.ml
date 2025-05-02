open Card
open Roulette

module Player = struct
  type t = {
    id : int;
    name : string;
    mutable hand : Card.t list;
    roulette : Roulette.t;
    mutable alive : bool;
    socket : Unix.file_descr option;
  }

  (* Create a new player with the given ID, name, and optional socket *)
  let create id name socket =
    { id; name; hand = []; roulette = Roulette.create (); alive = true; socket }

  (* Add cards to the player's hand *)
  let add_cards player new_cards = player.hand <- player.hand @ new_cards

  (* Remove specific cards from the player's hand *)
  let remove_cards player cards_to_remove =
    let rec remove_one hand card =
      match hand with
      | [] -> []
      | x :: xs when x = card -> xs
      | x :: xs -> x :: remove_one xs card
    in
    (* Fold over the cards_to_remove, removing one copy each time *)
    player.hand <- List.fold_left remove_one player.hand cards_to_remove

  (* Check if the player has any cards in hand *)
  let has_cards player = List.length player.hand > 0

  (* Get the player's current hand *)
  let get_hand player = player.hand

  (* Play a round of Russian roulette and return whether the player was shot *)
  let play_roulette player =
    let result = Roulette.pull_trigger player.roulette in
    if result then player.alive <- false;
    result

  (* Reset the player's roulette for a new game *)
  let reset_roulette player = Roulette.reset player.roulette

  (* Get the current probability of the player being shot *)
  let get_roulette_probability player =
    Roulette.current_probability player.roulette

  (* Explicitly kill a player *)
  let kill player = player.alive <- false

  (* Check if a player is still alive *)
  let is_alive player = player.alive

  (* Get the player's ID *)
  let get_id player = player.id

  (* Get the player's name *)
  let get_name player = player.name

  (* Reset player hand for new round *)
  let reset_for_round player =
    player.hand <- [];
    player

  (* Reset player for a new game *)
  let reset_for_game player =
    player.hand <- [];
    player.alive <- true;
    reset_roulette player;
    player
end
