open Final_proj.Game
open Final_proj.Card
open Final_proj.Roulette

let print_card_list deck =
  let card_strings = List.map string_of_card deck in
  "[" ^ String.concat "; " card_strings ^ "]"

let () =
  Random.self_init ();

  let num_players =
    if Array.length Sys.argv > 1 then (
      try int_of_string Sys.argv.(1)
      with Failure _ ->
        Printf.printf "Error: Expects 1 command-line argument for # of players.";
        exit 0)
    else 4
  in
  if num_players < 2 then begin
    Printf.printf "Error: At least 2 players are required.";
    exit 0
  end;

  Printf.printf "\nWelcome to Liar's Bar!\n";
  Printf.printf "Initializing game with %i players.\n\n" num_players;

  let game = init_game num_players in
  print_game_state game;

  Printf.printf "\n--- Turn Simulation ---\n";

  let players = players game in
  let current_player = List.nth players 0 in
  let next_player = List.nth players 1 in
  Printf.printf "\nPlayer %i, it's your turn.\n" current_player.id;
  Printf.printf "Your hand: %s\n" (print_card_list current_player.hand);
  Printf.printf "Enter number of cards to play (max %i): "
    (List.length current_player.hand);
  let num_to_play =
    try int_of_string (read_line ())
    with Failure _ ->
      Printf.printf "Invalid input. Defaulting to 1 card.\n";
      1
  in

  let rec split n lst =
    if n <= 0 then ([], lst)
    else
      match lst with
      | [] -> ([], [])
      | x :: xs ->
          let front, back = split (n - 1) xs in
          (x :: front, back)
  in
  let played_cards, remaining_hand = split num_to_play current_player.hand in

  Printf.printf "Player %i played: %s\n" current_player.id
    (print_card_list played_cards);
  Printf.printf "\nPlayer %i, do you call liar on player %i's play? (y/n): "
    next_player.id current_player.id;
  let call_liar =
    match String.lowercase_ascii (read_line ()) with
    | "y" | "yes" -> true
    | _ -> false
  in

  let table_str =
    match table_card game with
    | Ace -> "Ace"
    | King -> "King"
    | Queen -> "Queen"
  in
  let is_truthful =
    List.for_all
      (fun card ->
        if is_joker card then true
        else
          let card_str = string_of_card card in
          card_str = table_str)
      played_cards
  in

  if call_liar then
    if is_truthful then begin
      Printf.printf "\nPlayer %i was truthful!\n" current_player.id;
      Printf.printf
        "Player %i, since your accusation was wrong, you must play roulette.\n"
        next_player.id;
      let roulette = Roulette.create () in
      let result = Roulette.pull_trigger roulette in
      if result then Printf.printf "Bang! Player %i got shot.\n" next_player.id
      else
        Printf.printf "Click! Player %i survives the roulette.\n" next_player.id
    end
    else begin
      Printf.printf "\nPlayer %i was lying!\n" current_player.id;
      Printf.printf "Player %i must play roulette.\n" current_player.id;
      let roulette = Roulette.create () in
      let result = Roulette.pull_trigger roulette in
      if result then
        Printf.printf "Bang! Player %i got shot.\n" current_player.id
      else
        Printf.printf "Click! Player %i survives the roulette.\n"
          current_player.id
    end
  else
    Printf.printf "\nPlayer %i did not call liar. The move continues.\n"
      next_player.id;

  Printf.printf "\nTurn simulation complete. Press Enter to exit...\n";
  ignore (read_line ());
  ()
