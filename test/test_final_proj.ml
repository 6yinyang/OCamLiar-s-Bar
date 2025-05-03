open OUnit2
open Final_proj.Card
open Final_proj.Game
open Final_proj.Roulette
open Final_proj.Player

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

open OUnit2
open Final_proj.Card
open Final_proj.Game
open Final_proj.Roulette
open Final_proj.Player

(*Deck Initalization Tests*)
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
  (*Shoots 6 times and counts bullets*)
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

  (* Check initial probability to be 1/6*)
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

let create_test_player id name = Player.create id name None

(* We'll need to work with the full_deck since we can't create cards directly *)
let sample_cards n =
  let shuffled = shuffle full_deck in
  List.filteri (fun i _ -> i < n) shuffled

(* Test player creation *)
let test_player_create _ =
  let player = create_test_player 1 "TestPlayer" in
  assert_equal 1 (Player.get_id player) ~printer:string_of_int;
  assert_equal "TestPlayer" (Player.get_name player);
  assert_equal [] (Player.get_hand player);
  assert_equal true (Player.is_alive player)

(* Test adding cards to player's hand *)
let test_add_cards _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in
  Player.add_cards player cards;
  assert_equal cards (Player.get_hand player);

  (* Add more cards *)
  let more_cards = sample_cards 2 in
  Player.add_cards player more_cards;
  assert_equal (cards @ more_cards) (Player.get_hand player)

(* Test removing cards from player's hand *)
let test_remove_cards _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in

  (* Add cards to player's hand *)
  Player.add_cards player cards;
  assert_equal 3 (List.length (Player.get_hand player));

  (* Remove a single card *)
  let single_card = [ List.hd (Player.get_hand player) ] in
  Player.remove_cards player single_card;

  (* Verify two cards remain *)
  assert_equal 2 (List.length (Player.get_hand player))

(* Test has_cards function *)
let test_has_cards _ =
  let player = create_test_player 1 "TestPlayer" in
  assert_equal false (Player.has_cards player);

  let cards = sample_cards 1 in
  Player.add_cards player cards;
  assert_equal true (Player.has_cards player);

  Player.remove_cards player cards;
  assert_equal false (Player.has_cards player)

(* Test roulette functionality *)
let test_play_roulette _ =
  let player = create_test_player 1 "TestPlayer" in

  (* Test multiple games to ensure sometimes player survives, sometimes not *)
  let rec play_until_shot attempts =
    if attempts <= 0 then
      assert_failure "Player should have been shot after numerous attempts"
    else if Player.play_roulette player then
      assert_equal false (Player.is_alive player)
    else play_until_shot (attempts - 1)
  in
  let _ = Player.reset_for_game player in
  assert_equal true (Player.is_alive player);

  play_until_shot 6

let test_roulette_probability_player _ =
  let player = create_test_player 1 "TestPlayer" in

  (* Initial probability should be 1/6 *)
  let initial_prob = Player.get_roulette_probability player in
  assert_equal true (abs_float (initial_prob -. (1.0 /. 6.0)) < 0.001);

  (* Pull trigger and check probability changes *)
  ignore (Player.play_roulette player);
  let new_prob = Player.get_roulette_probability player in
  assert_equal true
    (abs_float (new_prob -. (1.0 /. 5.0)) < 0.001 || new_prob = 0.0)

(* Test resetting roulette *)
let test_reset_roulette_player _ =
  let player = create_test_player 1 "TestPlayer" in

  (* Pull trigger a few times *)
  ignore (Player.play_roulette player);
  ignore (Player.play_roulette player);

  (* Reset roulette *)
  Player.reset_roulette player;

  (* Probability should be back to 1/6 *)
  let prob_after_reset = Player.get_roulette_probability player in
  assert_equal true (abs_float (prob_after_reset -. (1.0 /. 6.0)) < 0.001)

(* Test killing player explicitly *)
let test_kill_player _ =
  let player = create_test_player 1 "TestPlayer" in
  assert_equal true (Player.is_alive player);

  Player.kill player;
  assert_equal false (Player.is_alive player)

(* Test resetting player for a new round *)
let test_reset_for_round _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in
  Player.add_cards player cards;

  let player_after_reset = Player.reset_for_round player in
  assert_equal [] (Player.get_hand player_after_reset);
  assert_equal true (Player.is_alive player_after_reset)

(* Test resetting player for a new game *)
let test_reset_for_game _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in
  Player.add_cards player cards;
  Player.kill player;

  (* Verify player is dead and has cards *)
  assert_equal false (Player.is_alive player);
  assert_equal 3 (List.length (Player.get_hand player));

  (* Reset for new game *)
  let player_after_reset = Player.reset_for_game player in

  (* Verify player is alive again and has no cards *)
  assert_equal true (Player.is_alive player_after_reset);
  assert_equal [] (Player.get_hand player_after_reset);

  (* Check roulette was reset by verifying probability is 1/6 *)
  let prob_after_reset = Player.get_roulette_probability player_after_reset in
  assert_equal true (abs_float (prob_after_reset -. (1.0 /. 6.0)) < 0.001)

(* Assemble the player test suite *)
let player_suite =
  "PlayerTests"
  >::: [
         "test_player_create" >:: test_player_create;
         "test_add_cards" >:: test_add_cards;
         "test_remove_cards" >:: test_remove_cards;
         "test_has_cards" >:: test_has_cards;
         "test_play_roulette" >:: test_play_roulette;
         "test_roulette_probability_player" >:: test_roulette_probability_player;
         "test_reset_roulette_player" >:: test_reset_roulette_player;
         "test_kill_player" >:: test_kill_player;
         "test_reset_for_round" >:: test_reset_for_round;
         "test_reset_for_game" >:: test_reset_for_game;
       ]

let test_init_game _ =
  let num_players = 4 in
  let game = init_game num_players in
  assert_equal 4 (List.length (get_players game)) ~printer:string_of_int;
  List.iter
    (fun player ->
      assert_equal 5 (List.length player.hand) ~printer:string_of_int)
    (get_players game);
  let expected_remaining = 20 - (num_players * 5) in
  assert_equal expected_remaining
    (List.length (get_curr_deck game))
    ~printer:string_of_int

(* Test invalid initialization *)
let msg = "Number of players must be between 2 and 4"
let test_init_game_zero _ = assert_raises (Failure msg) (fun () -> init_game 0)
let test_init_game_one _ = assert_raises (Failure msg) (fun () -> init_game 1)

let test_init_game_negative _ =
  assert_raises (Failure msg) (fun () -> init_game (-1))

let test_init_game_too_many _ =
  assert_raises (Failure msg) (fun () -> init_game 5)

let test_init_game_valid_two _ =
  let g = init_game 2 in
  (* should return a game with exactly 2 players *)
  assert_equal 2 (List.length (get_players g))

let test_init_game_valid_three _ =
  let g = init_game 3 in
  (* should return a game with exactly 2 players *)
  assert_equal 3 (List.length (get_players g))

let test_init_game_valid_four _ =
  let g = init_game 4 in
  (* should return a game with exactly 2 players *)
  assert_equal 4 (List.length (get_players g))

(* Test that table_card accessor only ever returns Ace, King or Queen *)
let test_table_card_accessor _ =
  let c = get_table_card (init_game 3) in
  assert_bool "table_card must be Ace, King, or Queen"
    (match c with
    | Ace | King | Queen -> true)

(* Test that current_deck and players accessors match the underlying record *)
let test_accessors_consistency _ =
  let num = 4 in
  let game = init_game num in
  let ps = get_players game in
  assert_equal num (List.length ps) ~printer:string_of_int;
  let rem = get_curr_deck game in
  assert_equal (20 - (num * 5)) (List.length rem) ~printer:string_of_int

(* Test print_game_state runs without raising *)
let test_print_game_state_runs _ =
  let game = init_game 2 in
  print_game_status game

let game_suite =
  "GameTests"
  >::: [
         "test_init_game" >:: test_init_game;
         "zero_players" >:: test_init_game_zero;
         "one_player" >:: test_init_game_one;
         "negative_players" >:: test_init_game_negative;
         "too_many_players" >:: test_init_game_too_many;
         "valid_two_players" >:: test_init_game_valid_two;
         "valid_three_players" >:: test_init_game_valid_three;
         "valid_four_players" >:: test_init_game_valid_four;
         "test_table_card_accessor" >:: test_table_card_accessor;
         "test_accessors_consistency" >:: test_accessors_consistency;
         "test_print_game_state_runs" >:: test_print_game_state_runs;
       ]

let suite =
  "All Final Project Tests"
  >::: [ card_suite; roulette_suite; player_suite; game_suite ]

let () = run_test_tt_main suite
