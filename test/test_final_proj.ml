open OUnit2
open Final_proj.Card
open Final_proj.Game
open Final_proj.Roulette

(* Deck Initalization Tests *)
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

let test_roulette_single_bullet _ =
  let roulette = Roulette.create () in
  (* Shoots 6 times and counts bullets *)
  let rec count_bullets n acc =
    if n <= 0 then acc
    else
      let fired = Roulette.pull_trigger roulette in
      let new_acc = if fired then acc + 1 else acc in
      count_bullets (n - 1) new_acc
  in
  let bullet_count = count_bullets 6 0 in
  assert_equal 1 bullet_count

let test_roulette_probability _ =
  let roulette = Roulette.create () in

  (* Check initial probability to be 1/6 *)
  let initial_prob = Roulette.current_probability roulette in
  assert_equal true (abs_float (initial_prob -. (1.0 /. 6.0)) < 0.001);

  (* Pull trigger and check probability changes *)
  let rec check_probability_changes i =
    if i > 3 then ()
    else begin
      let _ = Roulette.pull_trigger roulette in
      let new_prob = Roulette.current_probability roulette in

      (* If we haven't reached the 6th chamber, check the probability *)
      if i < 6 then
        assert_equal true
          (abs_float (new_prob -. (1.0 /. float_of_int (6 - i))) < 0.001
          || new_prob = 0.0);

      check_probability_changes (i + 1)
    end
  in
  check_probability_changes 1

let test_roulette_reset _ =
  let roulette = Roulette.create () in

  (* Pull the trigger three times *)
  let rec pull_n_times n =
    if n <= 0 then ()
    else begin
      ignore (Roulette.pull_trigger roulette);
      pull_n_times (n - 1)
    end
  in
  pull_n_times 3;

  (* Reset the roulette *) Roulette.reset roulette;

  let prob_after_reset = Roulette.current_probability roulette in
  assert_bool "Probability after reset should be 1/6"
    (abs_float (prob_after_reset -. (1.0 /. 6.0)) < 0.001)

let roulette_suite =
  "RouletteTests"
  >::: [
         "test_roulette_single_bullet" >:: test_roulette_single_bullet;
         "test_roulette_probability" >:: test_roulette_probability;
         "test_roulette_reset" >:: test_roulette_reset;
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

let suite =
  "All Final Project Tests" >::: [ card_suite; roulette_suite; game_suite ]

let () = run_test_tt_main suite
