(* Card Implementation *)

let () = Random.self_init ()

type t =
  | Ace
  | King
  | Queen
  | Joker

let string_of_card = function
  | Ace -> "Ace"
  | King -> "King"
  | Queen -> "Queen"
  | Joker -> "Joker"

let full_deck =
  let aces = List.init 6 (fun _ -> Ace) in
  let kings = List.init 6 (fun _ -> King) in
  let queens = List.init 6 (fun _ -> Queen) in
  let jokers = List.init 2 (fun _ -> Joker) in
  aces @ kings @ queens @ jokers

let shuffle deck =
  let deck_arr = Array.of_list deck in
  let len = Array.length deck_arr in
  for i = 0 to len - 1 do
    let j = Random.int len in
    let temp = deck_arr.(i) in
    deck_arr.(i) <- deck_arr.(j);
    deck_arr.(j) <- temp
  done;
  Array.to_list deck_arr

let deal_cards deck num_cards num_players =
  let rec deal_one_hand deck n =
    if n = 0 then ([], deck)
    else
      match deck with
      | [] -> ([], [])
      | card :: rest ->
          let hand, remaining = deal_one_hand rest (n - 1) in
          (card :: hand, remaining)
  in
  let rec loop deck players_left hands =
    if players_left = 0 then (List.rev hands, deck)
    else
      let hand, new_deck = deal_one_hand deck num_cards in
      loop new_deck (players_left - 1) (hand :: hands)
  in
  loop deck num_players []

let is_joker = function
  | Joker -> true
  | _ -> false

let string_of_cards cards =
  let ss = List.map string_of_card cards in
  "[" ^ String.concat "," ss ^ "]"

let string_of_hand_w_indices hand =
  let rec aux idx = function
    | [] -> ""
    | [ c ] -> Printf.sprintf "%i:%s" idx (string_of_card c)
    | c :: cs ->
        Printf.sprintf "%i:%s, " idx (string_of_card c) ^ aux (idx + 1) cs
  in
  aux 0 hand
