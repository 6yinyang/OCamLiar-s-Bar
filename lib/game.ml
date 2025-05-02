open Card
open Roulette

let () = Random.self_init ()

type player = {
  id : int;
  mutable hand : Card.t list;
  mutable alive : bool;
  mutable roulette : Roulette.t;
}

type table_card =
  | Ace
  | King
  | Queen

type t = {
  players : player list;
  table_card : table_card;
  deck : Card.t list;
  current_player : int;
}

let random_table_card () =
  let cards = [ Ace; King; Queen ] in
  let idx = Random.int (List.length cards) in
  List.nth cards idx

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
      current_player = 0;
    }

let players game = game.players
let table_card game = game.table_card
let current_deck game = game.deck

let print_game_state game =
  let table_str =
    match game.table_card with
    | Ace -> "Ace"
    | King -> "King"
    | Queen -> "Queen"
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
