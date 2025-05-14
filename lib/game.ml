open Card
open Roulette
open Player

let () = Random.self_init ()

(* TODO: add or remove states as needed *)
type game_state =
  | Static
    (* Game.t object created, nothing meaningful has happened yet. Also used as
       placeholder game_state for demo *)
  | Waiting (* Waiting for players to join *)
  (* Start game, deal cards, etc. *)
  | Starting (* Can start the game *)
  | PlacingCards of player (* Waiting for player to make a move *)
  (* TODO: clear/flush client input when server is not ready to accept it to
     avoid bugs *)
  | DecidingAction of player
    (* Next player prompted if they want to accuse or not. If yes, move to
       Accusation. If no, move to PlacingCards *)
  | Accusation of
      player * player (* Next player decides to call liar (accuser, accused) *)
  | RouletteAction of player
    (* Player is playing Roulette. Move to Resetting after player plays
       (implement type anything to shoot for dramatic effect?). Move to GameEnd
       if only 1 player alive *)
  | Resetting
  (* After all cards are played or RouletteAction, redeal cards and reselect
     table card *)
  | GameEnd (* Only 1 player alive, game is over *)

type table_card =
  | Ace
  | King
  | Queen

type game = {
  mutable state : game_state;
  mutable players : player list;
  mutable table_card : table_card;
  mutable deck : Card.t list;
  mutable current_player : player;
}

let empty_game =
  {
    state = Static;
    players = [];
    table_card = Ace;
    deck = [];
    current_player = Player.create (-1) "placeholder";
  }

let random_table_card () =
  let cards = [ Ace; King; Queen ] in
  let idx = Random.int (List.length cards) in
  List.nth cards idx

let update_game_state game new_state = game.state <- new_state
let update_players game new_players_lst = game.players <- new_players_lst
let update_table_card game new_card = game.table_card <- new_card
let update_curr_deck game new_deck = game.deck <- new_deck

let update_curr_player game new_curr_player =
  game.current_player <- new_curr_player

let get_game_state game = game.state
let get_players game = game.players
let get_table_card game = game.table_card
let get_curr_deck game = game.deck
let get_curr_player game = game.current_player

let rec next_player game =
  try
    let next_id = (get_id game.current_player + 1) mod 4 in
    try List.find (fun x -> get_id x = next_id && is_alive x) game.players
    with Not_found -> (
      let next_id = (next_id + 1) mod 4 in
      try List.find (fun x -> get_id x = next_id && is_alive x) game.players
      with Not_found -> (
        let next_id = (next_id + 1) mod 4 in
        try List.find (fun x -> get_id x = next_id && is_alive x) game.players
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
      List.mapi (fun i hand -> Player.set_hand (Player.create i "") hand) hands
    in
    let tbl_card = random_table_card () in
    {
      players;
      table_card = tbl_card;
      deck = remaining_deck;
      current_player = List.nth players 0;
      state = Static;
    }

let init_game_conc players_list =
  let num_players = List.length players_list in
  if num_players < 2 || num_players > 4 then
    failwith "Number of players must be between 2 and 4"
  else
    let deck = Card.full_deck |> Card.shuffle in
    let hands, remaining_deck = Card.deal_cards deck 5 num_players in
    let players =
      List.rev
        (List.mapi
           (fun i hand ->
             let player = List.nth players_list i in
             Player.set_hand player hand)
           hands)
    in
    let tbl_card = random_table_card () in
    let first_player = List.nth players 0 in
    {
      players;
      table_card = tbl_card;
      deck = remaining_deck;
      current_player = first_player;
      state = PlacingCards first_player;
    }

let game_state_to_string = function
  | Static -> "Static"
  | Waiting -> "Waiting"
  | Starting -> "Starting"
  | PlacingCards p -> Printf.sprintf "id:%d is placing cards" (get_id p)
  | DecidingAction p ->
      Printf.sprintf "id:%d is deciding to play or accuse" (get_id p)
  | Accusation (accuser, accused) ->
      Printf.sprintf "id:%d accused id:%d of lying" (get_id accuser)
        (get_id accused)
  | RouletteAction p -> Printf.sprintf "id:%d is playing roulette" (get_id p)
  | Resetting -> "game is resetting for another round"
  | GameEnd -> "game is over"

let game_to_string game =
  let table_str =
    match game.table_card with
    | Ace -> "Ace"
    | King -> "King"
    | Queen -> "Queen"
  in
  let table_card_str = Printf.sprintf "Table Card: %s\n\n" table_str in
  let player_hands = Printf.sprintf "Player Hands:\n" in
  let players_str =
    List.fold_left
      (fun players_str player ->
        let hand_str =
          String.concat "; " (List.map Card.string_of_card (get_hand player))
        in
        players_str
        ^ Printf.sprintf "Player id=%i name=%s: hand = [%s]\n" (get_id player)
            (get_name player) hand_str)
      "" game.players
  in
  let remaining_cards_str =
    Printf.sprintf "\nRemaining deck: %i cards\n" (List.length game.deck)
  in
  let game_state =
    Printf.sprintf "\nGame state: %s\n"
      (game_state_to_string (get_game_state game))
  in
  table_card_str ^ player_hands ^ players_str ^ remaining_cards_str ^ game_state
