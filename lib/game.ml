open Card
open Roulette

let () = Random.self_init ()

(* TODO: add or remove states as needed *)
type game_state =
  | Static
    (* Game.t object created, nothing meaningful has happened yet. Also used as
       placeholder game_state for demo *)
  | Waiting (* Waiting for players to join *)
  (* Start game, deal cards, etc. *)
  | PlacingCards (* Waiting for player to make a move *)
  (* TODO: clear/flush client input when server is not ready to accept it to
     avoid bugs *)
  | DecidingAction
    (* Next player prompted if they want to accuse or not. If yes, move to
       Accusation. If no, move to PlacingCards *)
  | Accusation (* Next player decides to call liar *)
  | RouletteAction
    (* Player is playing Roulette. Move to Resetting after player plays
       (implement type anything to shoot for dramatic effect?). Move to GameEnd
       if only 1 player alive *)
  | Resetting
  (* After all cards are played or RouletteAction, redeal cards and reselect
     table card *)
  | GameEnd (* Only 1 player alive, game is over *)

type player = {
  id : int;
  mutable hand : Card.t list;
  mutable alive : bool;
  mutable roulette : Roulette.t;
}

type table_card = Card.t

type t = {
  mutable curr_game_state : game_state;
  mutable players : player list;
  mutable table_card : table_card;
  mutable deck : Card.t list;
  mutable current_player : player;
}

let random_table_card () =
  let cards = [ Ace; King; Queen ] in
  let idx = Random.int (List.length cards) in
  List.nth cards idx

let update_game_state game new_state = game.curr_game_state <- new_state
let update_players game new_players_lst = game.players <- new_players_lst
let update_table_card game new_card = game.table_card <- new_card
let update_curr_deck game new_deck = game.deck <- new_deck

let update_curr_player game new_curr_player =
  game.current_player <- new_curr_player

let get_game_state game = game.curr_game_state
let get_players game = game.players
let get_table_card game = game.table_card
let get_curr_deck game = game.deck
let get_curr_player game = game.current_player

let remove_cards game pid card =
  let player = List.find (fun p -> p.id = pid) game.players in
  player.hand <- List.filter (fun c -> c <> card) player.hand

let rec next_player game =
  try
    let next_id = (game.current_player.id + 1) mod 4 in
    try List.find (fun x -> x.id = next_id && x.alive) game.players
    with Not_found -> (
      let next_id = (next_id + 1) mod 4 in
      try List.find (fun x -> x.id = next_id && x.alive) game.players
      with Not_found -> (
        let next_id = (next_id + 1) mod 4 in
        try List.find (fun x -> x.id = next_id && x.alive) game.players
        with Not_found -> game.current_player))
  with Failure _ ->
    Printf.printf "Error searching for next player: no players left";
    exit 1

let init_game num_players =
  if num_players < 2 || num_players > 4 then
    failwith "Number of players must be between 2 and 4"
  else
    let deck = Card.full_deck |> Card.shuffle in
    let hands, remaining_deck = Card.deal_cards deck 5 num_players in
    let players =
      List.mapi
        (fun i hand ->
          { id = i; hand; alive = true; roulette = Roulette.create () })
        hands
    in
    let tbl_card = random_table_card () in
    {
      players;
      table_card = tbl_card;
      deck = remaining_deck;
      current_player = List.nth players 0;
      curr_game_state = Static;
    }

let reset_round game =
  let survivors = List.filter (fun p -> p.alive) game.players in
  let num_survivors = List.length survivors in
  let new_deck = Card.shuffle Card.full_deck in
  let new_hands, remaining_deck = Card.deal_cards new_deck 5 num_survivors in
  List.iter2 (fun p h -> p.hand <- h) survivors new_hands;
  game.deck <- remaining_deck;
  game.table_card <- random_table_card ();
  ()

let print_game_status game =
  let table_str =
    match game.table_card with
    | Ace -> "Ace"
    | King -> "King"
    | Queen -> "Queen"
    | _ -> failwith "Unreachable: Joker"
  in
  Printf.printf "Table Card: %s\n\n" table_str;
  Printf.printf "Player Hands:\n";
  List.iter
    (fun player ->
      let hand_str =
        String.concat "; " (List.map Card.string_of_card player.hand)
      in
      Printf.printf "Player %i: hand = [%s]\n" player.id hand_str)
    game.players;
  Printf.printf "\nRemaining deck: %i cards\n" (List.length game.deck)
