open OUnit2
open Final_proj.Card

let test_full_deck_length _ =
  let deck = full_deck in
  assert_equal 20 (List.length deck)

let test_shuffle _ =
  let deck = full_deck in
  let shuffled = shuffle deck in
  let sorted_deck = List.sort compare deck in
  let sorted_shuffled = List.sort compare shuffled in
  assert_equal sorted_deck sorted_shuffled

let test_deal_cards _ =
  let deck = full_deck |> shuffle in
  let hands, remaining = deal_cards deck 5 4 in
  List.iter (fun hand -> assert_equal 5 (List.length hand)) hands;
  assert_equal 0 (List.length remaining)

let suite =
  "CardTests"
  >::: [
         "test_full_deck_length" >:: test_full_deck_length;
         "test_shuffle" >:: test_shuffle;
         "test_deal_cards" >:: test_deal_cards;
       ]

let () = run_test_tt_main suite
