open OUnit2
open Final_proj.Card
open Final_proj.Game

let test_full_deck_length _ =
  let deck = full_deck in
  assert_equal 20 (List.length deck) ~printer:string_of_int

let print_card_list deck =
  let card_strings = List.map string_of_card deck in
  "[" ^ String.concat "; " card_strings ^ "]"

let test_shuffle _ =
  let deck = full_deck in
  let shuffled = shuffle deck in
  let sorted_deck = List.sort compare deck in
  let sorted_shuffled = List.sort compare shuffled in
  assert_equal sorted_deck sorted_shuffled ~printer:print_card_list

let test_deal_cards _ =
  let deck = full_deck |> shuffle in
  let hands, remaining = deal_cards deck 5 4 in
  List.iter
    (fun hand -> assert_equal 5 (List.length hand) ~printer:string_of_int)
    hands;
  assert_equal 0 (List.length remaining) ~printer:string_of_int

let card_suite =
  "CardTests"
  >::: [
         "test_full_deck_length" >:: test_full_deck_length;
         "test_shuffle" >:: test_shuffle;
         "test_deal_cards" >:: test_deal_cards;
       ]

let test_init_game _ =
  let num_players = 4 in
  let game = init_game num_players in
  assert_equal 4 (List.length (players game)) ~printer:string_of_int;
  List.iter
    (fun player ->
      assert_equal 5 (List.length player.hand) ~printer:string_of_int)
    (players game);
  let expected_remaining = 20 - (num_players * 5) in
  assert_equal expected_remaining
    (List.length (current_deck game))
    ~printer:string_of_int

let game_suite = "GameTests" >::: [ "test_init_game" >:: test_init_game ]
let suite = "All Final Project Tests" >::: [ card_suite; game_suite ]
let () = run_test_tt_main suite
