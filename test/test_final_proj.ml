open OUnit2
open Final_proj

(* Deck Initalization Tests *)
let test_full_deck_length _ =
  let deck = Card.full_deck in
  assert_equal 20 (List.length deck) ~printer:string_of_int

let print_card_list deck =
  let card_strings = List.map Card.string_of_card deck in
  "[" ^ String.concat "; " card_strings ^ "]"

let test_shuffle _ =
  let deck = Card.full_deck in
  let shuffled = Card.shuffle deck in
  let sorted_deck = List.sort compare deck in
  let sorted_shuffled = List.sort compare shuffled in
  assert_equal sorted_deck sorted_shuffled ~printer:print_card_list

let test_deal_cards _ =
  let deck = Card.full_deck |> Card.shuffle in
  let hands, remaining = Card.deal_cards deck 5 4 in
  List.iter
    (fun hand -> assert_equal 5 (List.length hand) ~printer:string_of_int)
    hands;
  assert_equal 0 (List.length remaining) ~printer:string_of_int

let test_string_of_cards _ =
  let cards = [ Card.Ace; Card.Joker; Card.Queen ] in
  let s = Card.string_of_cards cards in
  assert_equal "[Ace,Joker,Queen]" s

let test_string_of_hand _ =
  let hand = [ Card.King; Card.Queen; Card.Joker ] in
  let s = Card.string_of_hand_w_indices hand in
  assert_equal "0:King, 1:Queen, 2:Joker" s

let card_suite =
  "CardTests"
  >::: [
         "test_full_deck_length" >:: test_full_deck_length;
         "test_shuffle" >:: test_shuffle;
         "test_deal_cards" >:: test_deal_cards;
         "test_string_of_cards" >:: test_string_of_cards;
         "test_string_of_hand" >:: test_string_of_hand;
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

let test_roulette_chance _ =
  let roulette = Roulette.create () in

  (* Check initial probability to be 1/6 *)
  let initial_prob = Roulette.current_chance roulette in
  assert_equal "1/6" initial_prob;

  (* Pull trigger and check probability changes *)
  let rec check_probability_changes i =
    if i > 3 then ()
    else begin
      let _ = Roulette.pull_trigger roulette in
      let new_prob = Roulette.current_chance roulette in

      (* If we haven't reached the 6th chamber, check the probability *)
      if i < 6 then
        assert_equal true
          ("1/" ^ string_of_int (6 - i) = new_prob || new_prob = "x/x");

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
         "test_roulette_chance" >:: test_roulette_chance;
         "test_roulette_reset" >:: test_roulette_reset;
       ]

let create_test_player id name = Player.create id name

(* We'll need to work with the full_deck since we can't create cards directly *)
let sample_cards n =
  let shuffled = Card.shuffle Card.full_deck in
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
  let _ = Player.add_cards player cards in
  assert_equal cards (Player.get_hand player);

  (* Add more cards *)
  let more_cards = sample_cards 2 in
  let _ = Player.add_cards player more_cards in
  assert_equal (cards @ more_cards) (Player.get_hand player)

(* Test removing cards from player's hand *)
let test_remove_cards _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in

  (* Add cards to player's hand *)
  let _ = Player.add_cards player cards in
  assert_equal 3 (List.length (Player.get_hand player));

  (* Remove a single card *)
  let single_card = [ List.hd (Player.get_hand player) ] in
  let _ = Player.remove_cards player single_card in

  (* Verify two cards remain *)
  assert_equal 2 (List.length (Player.get_hand player))

(* Test has_cards function *)
let test_has_cards _ =
  let player = create_test_player 1 "TestPlayer" in
  assert_equal false (Player.has_cards player);

  let cards = sample_cards 1 in
  let _ = Player.add_cards player cards in
  assert_equal true (Player.has_cards player);

  let _ = Player.remove_cards player cards in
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
  let _ = Player.reset_roulette player in

  (* Probability should be back to 1/6 *)
  let prob_after_reset = Player.get_roulette_probability player in
  assert_equal true (abs_float (prob_after_reset -. (1.0 /. 6.0)) < 0.001)

(* Test killing player explicitly *)
let test_kill_player _ =
  let player = create_test_player 1 "TestPlayer" in
  assert_equal true (Player.is_alive player);

  let _ = Player.kill player in
  assert_equal false (Player.is_alive player)

(* Test resetting player for a new round *)
let test_reset_for_round _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in
  let _ = Player.add_cards player cards in

  let player_after_reset = Player.reset_for_round player in
  assert_equal [] (Player.get_hand player_after_reset);
  assert_equal true (Player.is_alive player_after_reset)

(* Test resetting player for a new game *)
let test_reset_for_game _ =
  let player = create_test_player 1 "TestPlayer" in
  let cards = sample_cards 3 in
  let _ = Player.add_cards player cards in
  let _ = Player.kill player in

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

(* Test init_game deals 5 cards to each of 4 players and leaves correct
   remaining deck *)
let test_init_game _ =
  let num_players = 4 in
  let game = Game.init_game num_players in
  assert_equal 4 (List.length (Game.get_players game)) ~printer:string_of_int;
  List.iter
    (fun player ->
      assert_equal 5
        (List.length (Player.get_hand player))
        ~printer:string_of_int)
    (Game.get_players game);
  let expected_remaining = 20 - (num_players * 5) in
  assert_equal expected_remaining
    (List.length (Game.get_curr_deck game))
    ~printer:string_of_int

(* Test invalid initialization *)
let msg = "Number of players must be between 2 and 4"

(*Fail with initializing with 0 players*)
let test_init_game_zero _ =
  assert_raises (Failure msg) (fun () -> Game.init_game 0)

(*Fail with initializing with 1 players*)
let test_init_game_one _ =
  assert_raises (Failure msg) (fun () -> Game.init_game 1)

(*Fail with initializing with negative players*)
let test_init_game_negative _ =
  assert_raises (Failure msg) (fun () -> Game.init_game (-1))

(*Fail with initializing with too many players*)
let test_init_game_too_many _ =
  assert_raises (Failure msg) (fun () -> Game.init_game 5)

(* Check that valid initializations return correct player counts *)
let test_init_game_valid_two _ =
  let g = Game.init_game 2 in
  assert_equal 2 (List.length (Game.get_players g))

let test_init_game_valid_three _ =
  let g = Game.init_game 3 in
  assert_equal 3 (List.length (Game.get_players g))

let test_init_game_valid_four _ =
  let g = Game.init_game 4 in
  assert_equal 4 (List.length (Game.get_players g))

(* Test that table_card accessor only ever returns Ace, King or Queen *)
let test_table_card_accessor _ =
  let c = Game.get_table_card (Game.init_game 3) in
  assert_bool "table_card must be Ace, King, or Queen"
    (match c with
    | Ace | King | Queen -> true)

(* Test that current_deck and players accessors match the underlying record *)
let test_accessors_consistency _ =
  let num = 4 in
  let game = Game.init_game num in
  let ps = Game.get_players game in
  assert_equal num (List.length ps) ~printer:string_of_int;
  let rem = Game.get_curr_deck game in
  assert_equal (20 - (num * 5)) (List.length rem) ~printer:string_of_int

(* Test print_game_state runs without raising *)
let test_print_game_state_runs _ =
  let game = Game.init_game 2 in
  Printf.printf "%s" (Game.game_to_string game)

(* Confirm next_player on a 2-player game is never the same as current *)
let test_next_player_not_curr _ =
  let game = Game.init_game 2 in
  assert_equal (Game.get_curr_player game) (Game.next_player game) ~cmp:( <> )

(* Confirm next_player on a 2-player game returns the other player *)
let test_next_player _ =
  let game = Game.init_game 2 in
  assert_equal (List.nth (Game.get_players game) 1) (Game.next_player game)

(* Check empty_game defaults: Static state, no players or deck, table Ace,
   placeholder player *)
let test_empty_game _ =
  let g = Game.empty_game in
  assert_equal Game.Static (Game.get_game_state g);
  assert_equal [] (Game.get_players g);
  assert_equal [] (Game.get_curr_deck g);
  assert_equal Game.Ace (Game.get_table_card g);
  let p = Game.get_curr_player g in
  assert_equal (-1) (Player.get_id p) ~printer:string_of_int;
  assert_equal "placeholder" (Player.get_name p)

(* Ensure next_player skips over a dead player in the list *)
let test_skip_dead _ =
  let g = Game.init_game 3 in
  let players = Game.get_players g in
  let p1 = List.nth players 0 in
  let p2 = List.nth players 1 in
  let p3 = List.nth players 2 in
  let p2_dead = Player.kill p2 in
  Game.update_players g [ p1; p2_dead; p3 ];
  Game.update_curr_player g p1;
  let next = Game.next_player g in
  assert_equal (Player.get_id p3) (Player.get_id next) ~printer:string_of_int

(* Fails when calling next_player on an empty_game *)
let test_next_empty _ =
  let g = Game.empty_game in
  assert_raises (Failure "current player no longer exists (next)") (fun () ->
      ignore (Game.next_player g))

(* Fails for invalid player counts in init_game_conc *)
let test_init_conc_fail _ =
  let bad_counts = [ 0; 1; 5; 6 ] in
  List.iter
    (fun n ->
      let ps = List.init n (fun i -> Player.create i "") in
      assert_raises (Failure msg) (fun () -> ignore (Game.init_game_conc ps)))
    bad_counts

(* Updating to Static does not alter the current player *)
let test_static_no_change _ =
  let g = Game.init_game 2 in
  let before = Game.get_curr_player g in
  Game.update_game_state g Static;
  let after = Game.get_curr_player g in
  assert_equal (Player.get_id before) (Player.get_id after)
    ~printer:string_of_int

(* Update state to DecidingAction and check current_player is updated *)
let test_upd_state_deciding _ =
  let g = Game.init_game 3 in
  let p = List.nth (Game.get_players g) 2 in
  Game.update_game_state g (Game.DecidingAction p);
  assert_equal (Game.DecidingAction p) (Game.get_game_state g);
  assert_equal p (Game.get_curr_player g)

(* Update state to RouletteAction and check current_player is updated *)
let test_upd_state_roulette _ =
  let g = Game.init_game 3 in
  let p = List.nth (Game.get_players g) 1 in
  Game.update_game_state g (Game.RouletteAction p);
  assert_equal (Game.RouletteAction p) (Game.get_game_state g);
  assert_equal p (Game.get_curr_player g)

open Str

(* Helper to check for a substring *)
let contains sub s =
  try
    let _ = search_forward (regexp_string sub) s 0 in
    true
  with Not_found -> false

(* Test that game_to_string reflects every game_state variant *)
let test_game_to_string_states _ =
  let g = Game.init_game 2 in
  let p = List.hd (Game.get_players g) in
  List.iter
    (fun (st, keyword) ->
      Game.update_game_state g st;
      let s = Game.game_to_string g in
      assert_bool
        ("Expected \"" ^ keyword ^ "\" in output")
        (contains keyword s))
    [
      (Game.Waiting, "Waiting");
      (Game.Starting, "Starting");
      (Game.PlacingCards p, "placing cards");
      (Game.DecidingAction p, "deciding to play or accuse");
      (Game.RouletteAction p, "playing roulette");
      (Game.GameEnd, "game is over");
    ]

(* string_of_tabl_card covers all variants *)
let test_str_table_card _ =
  assert_equal "Ace" (Game.string_of_tabl_card Game.Ace);
  assert_equal "King" (Game.string_of_tabl_card Game.King);
  assert_equal "Queen" (Game.string_of_tabl_card Game.Queen)

(* next_player should skip over a player with no cards *)
let test_skip_no_cards _ =
  let g = Game.init_game 3 in
  let ps = Game.get_players g in
  let p1 = List.nth ps 0 and p2 = List.nth ps 1 and p3 = List.nth ps 2 in
  let p2_empty = Player.remove_cards p2 (Player.get_hand p2) in
  Game.update_players g [ p1; p2_empty; p3 ];
  Game.update_curr_player g p1;
  let next = Game.next_player g in
  assert_equal (Player.get_id p3) (Player.get_id next) ~printer:string_of_int

(* next_player raises when current_player is not in the list *)
let test_next_missing_current _ =
  let g = Game.init_game 2 in
  let ghost = Player.create 99 "Ghost" in
  Game.update_curr_player g ghost;
  assert_raises (Failure "current player no longer exists (next)") (fun () ->
      ignore (Game.next_player g))

(* reset_game_for_round reassigns a new current_player when the old one is
   dead *)
let test_reset_dead_current _ =
  let g = Game.init_game 3 in
  let ps = Game.get_players g in
  let p1 = List.nth ps 0 in
  let p1_dead = Player.kill p1 in
  Game.update_players g [ p1_dead; List.nth ps 1; List.nth ps 2 ];
  Game.update_curr_player g p1_dead;
  Game.reset_game_for_round g;
  let new_curr = Game.get_curr_player g in
  assert_bool "current_player should not be the dead one"
    (Player.is_alive new_curr && Player.get_id new_curr <> Player.get_id p1_dead)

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
         "test_next_player" >:: test_next_player;
         "test_next_player_not_curr" >:: test_next_player_not_curr;
         "empty_game" >:: test_empty_game;
         "skip_dead" >:: test_skip_dead;
         "next_empty" >:: test_next_empty;
         "init_conc_fail" >:: test_init_conc_fail;
         "static_no_change" >:: test_static_no_change;
         "upd_state_deciding" >:: test_upd_state_deciding;
         "upd_state_roulette" >:: test_upd_state_roulette;
         "game_to_string_states" >:: test_game_to_string_states;
         "str_table_card" >:: test_str_table_card;
         "skip_no_cards" >:: test_skip_no_cards;
         "next_missing_current" >:: test_next_missing_current;
         "reset_dead_current" >:: test_reset_dead_current;
       ]

let suite =
  "All Final Project Tests"
  >::: [ card_suite; roulette_suite; player_suite; game_suite ]

let () = run_test_tt_main suite
