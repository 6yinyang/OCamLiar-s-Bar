open Final_proj.Game
open Final_proj.Card
open Final_proj.Roulette
open Final_proj.Multiplayer

let () = Random.self_init ()

let print_card_list deck =
  let card_strings = List.map string_of_card deck in
  "[" ^ String.concat "; " card_strings ^ "]"

let print_hand_with_indices hand =
  let rec aux idx = function
    | [] -> ""
    | [ c ] -> Printf.sprintf "%i:%s" idx (string_of_card c)
    | c :: cs ->
        Printf.sprintf "%i:%s, " idx (string_of_card c) ^ aux (idx + 1) cs
  in
  aux 0 hand

let rec take n lst =
  if n <= 0 then []
  else
    match lst with
    | [] -> []
    | x :: xs -> x :: take (n - 1) xs

let read_indices max_index =
  Printf.printf "Enter space-separated indices of cards to play (max 3): ";
  let line = read_line () in
  let indices =
    try List.map int_of_string (Str.split (Str.regexp "[ \t]+") line)
    with _ ->
      Printf.printf "Invalid input, defaulting to first card.\n";
      [ 0 ]
  in
  let indices = if List.length indices > 3 then take 3 indices else indices in
  List.filter (fun idx -> idx >= 0 && idx < max_index) indices

let remove_cards_by_indices hand indices =
  let indexed_hand = List.mapi (fun idx card -> (idx, card)) hand in
  let remaining =
    List.filter (fun (idx, _) -> not (List.mem idx indices)) indexed_hand
  in
  List.map snd remaining

let select_cards_by_indices hand indices =
  let indexed_hand = List.mapi (fun idx card -> (idx, card)) hand in
  let selected =
    List.filter (fun (idx, _) -> List.mem idx indices) indexed_hand
  in
  List.map snd selected

let perform_accusation current accuser played_cards current_table =
  Printf.printf "\nPlayer %i, do you call liar on player %i's play? (y/n): "
    (accuser.id + 1) (current.id + 1);
  match String.lowercase_ascii (read_line ()) with
  | "y" | "yes" ->
      let table_str =
        match current_table with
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
      if is_truthful then begin
        Printf.printf "\nPlayer %i was truthful!\n" (current.id + 1);
        Printf.printf
          "Player %i, since your accusation was wrong, you must play roulette.\n"
          (accuser.id + 1);
        let result = Roulette.pull_trigger accuser.roulette in
        if result then begin
          Printf.printf "Bang! Player %i got shot.\n" (accuser.id + 1);
          accuser.alive <- false
        end
        else
          Printf.printf "Click! Player %i survives the roulette.\n"
            (accuser.id + 1)
      end
      else begin
        Printf.printf "\nPlayer %i was lying!\n" (current.id + 1);
        Printf.printf "Player %i must play roulette.\n" (current.id + 1);
        let result = Roulette.pull_trigger current.roulette in
        if result then begin
          Printf.printf "Bang! Player %i got shot.\n" (current.id + 1);
          current.alive <- false
        end
        else
          Printf.printf "Click! Player %i survives the roulette.\n"
            (current.id + 1)
      end;
      true
  | _ -> false

let reset_round players_arr =
  Printf.printf "\n--- Round Over. Redistributing Cards. ---\n";
  let survivors =
    List.filter (fun player -> player.alive) (Array.to_list players_arr)
  in
  let num_survivors = List.length survivors in
  let deck = shuffle full_deck in
  let new_hands, _ = deal_cards deck 5 num_survivors in
  List.iter2 (fun player hand -> player.hand <- hand) survivors new_hands;
  let new_table =
    match Random.int 3 with
    | 0 -> Ace
    | 1 -> King
    | _ -> Queen
  in
  new_table

let () =
  let start_game num_players =
    Printf.printf "\nWelcome to Liar's Bar!\n";
    Printf.printf "Initializing game with %i players.\n" num_players;

    let game = init_game num_players in
    let current_table = ref (get_table_card game) in
    let players_arr = Array.of_list (get_players game) in

    let rec game_loop current_index =
      let alive_players =
        List.filter (fun player -> player.alive) (Array.to_list players_arr)
      in
      if List.length alive_players <= 1 then begin
        Printf.printf "\nGame over! ";
        match alive_players with
        | [ winner ] -> Printf.printf "Player %i wins!\n" (winner.id + 1)
        | [] ->
            Printf.printf
              "No winners, all players eliminated (this should never happen).\n"
        | _ -> ()
      end
      else begin
        let current_table_str =
          match !current_table with
          | Ace -> "Ace"
          | King -> "King"
          | Queen -> "Queen"
        in
        Printf.printf "\nCurrent Table Card: %s\n" current_table_str;

        let rec find_alive idx =
          if players_arr.(idx).alive then idx
          else find_alive ((idx + 1) mod num_players)
        in
        let current = players_arr.(find_alive current_index) in

        let next_index =
          let rec find_next idx =
            if idx = current.id then find_next ((idx + 1) mod num_players)
            else if players_arr.(idx).alive then idx
            else find_next ((idx + 1) mod num_players)
          in
          find_next ((current.id + 1) mod num_players)
        in

        let accuser = players_arr.(next_index) in

        Printf.printf "\n--- Turn ---\n";
        Printf.printf "Current player: %i\n" (current.id + 1);
        Printf.printf "Your hand: %s\n" (print_card_list current.hand);
        Printf.printf "Your hand (with indices): %s\n"
          (print_hand_with_indices current.hand);

        let indices = read_indices (List.length current.hand) in
        let played_cards = select_cards_by_indices current.hand indices in
        current.hand <- remove_cards_by_indices current.hand indices;
        Printf.printf "Player %i played: %s\n" (current.id + 1)
          (print_card_list played_cards);

        if current.hand = [] then begin
          Printf.printf "\nPlayer %i has played all their cards.\n"
            (current.id + 1);
          let _ =
            perform_accusation current accuser played_cards !current_table
          in
          current_table := reset_round players_arr;
          Array.iter
            (fun player ->
              Printf.printf "Player %i: hand = %s, alive = %b\n" (player.id + 1)
                (print_card_list player.hand)
                player.alive)
            players_arr;
          game_loop ((current.id + 1) mod num_players)
        end
        else begin
          let accused =
            perform_accusation current accuser played_cards !current_table
          in
          if accused then begin
            current_table := reset_round players_arr;
            Array.iter
              (fun player ->
                Printf.printf "Player %i: hand = %s, alive = %b\n"
                  (player.id + 1)
                  (print_card_list player.hand)
                  player.alive)
              players_arr;
            game_loop ((current.id + 1) mod num_players)
          end
          else begin
            Array.iter
              (fun player ->
                Printf.printf "Player %i: hand = %s, alive = %b\n"
                  (player.id + 1)
                  (print_card_list player.hand)
                  player.alive)
              players_arr;
            game_loop ((current.id + 1) mod num_players)
          end
        end
      end
    in
    game_loop 0;

    Printf.printf "\nGame simulation complete. Press Enter to exit...\n";
    ignore (read_line ())
  in

  if Array.length Sys.argv >= 2 then
    if Sys.argv.(1) = "client" then
      if Array.length Sys.argv = 4 then
        let name = Sys.argv.(2) in
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(3)
          with Failure _ ->
            Printf.printf "Argument 3: Invalid IP\n";
            exit 1
        in
        run_client name Sys.argv.(3) ()
      else if Array.length Sys.argv = 5 then
        let name = Sys.argv.(2) in
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(3)
          with Failure _ ->
            Printf.printf "Argument 3: Invalid IP\n";
            exit 1
        in
        let port =
          try int_of_string Sys.argv.(4)
          with Failure _ ->
            Printf.printf "Argument 4: Invalid port\n";
            exit 1
        in
        if port > 65535 || port < 0 then (
          Printf.printf "Argument 4: Invalid port\n";
          exit 1)
        else run_client name Sys.argv.(3) ~port ()
      else (
        Printf.printf
          "Missing or extra argument(s). Usage: client <name> <ip> [port]\n";
        exit 1)
    else if Sys.argv.(1) = "server" then
      if Array.length Sys.argv = 2 then run_server (get_outbound_ip ()) ()
      else if Array.length Sys.argv = 3 then
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(2)
          with Failure _ ->
            Printf.printf "Argument 2: Invalid IP\n";
            exit 1
        in
        run_server Sys.argv.(2) ()
      else if Array.length Sys.argv = 4 then
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(2)
          with Failure _ ->
            Printf.printf "Argument 2: Invalid IP\n";
            exit 1
        in
        let port =
          try int_of_string Sys.argv.(3)
          with Failure _ ->
            Printf.printf "Argument 3: Invalid port\n";
            exit 1
        in
        if port > 65535 || port < 0 then (
          Printf.printf "Argument 3: Invalid port\n";
          exit 1)
        else run_server Sys.argv.(2) ~port ()
      else (
        Printf.printf
          "Missing or extra argument(s). Usage: client <name> <ip> [port]\n";
        exit 1)
    else if Sys.argv.(1) = "game_demo" then
      if Array.length Sys.argv = 2 then start_game 4
      else if Array.length Sys.argv = 3 then
        let num_players =
          try int_of_string Sys.argv.(2)
          with Failure _ ->
            Printf.printf "Usage: game_demo [player_count].\n";
            exit 1
        in
        if num_players < 2 || num_players > 4 then (
          Printf.printf "Error: Game can only start with 2-4 players.\n";
          exit 1)
        else start_game num_players
      else (
        Printf.printf
          "Missing or extra argument(s). Usage: game_demo [player_count]\n";
        exit 1)
    else (
      Printf.printf
        "Argument 1: unknown command, try 'client <name> <ip> [port]' or \
         'server [ip] [port]' or 'game_demo [player_count]'.\n";
      exit 1)
  else
    Printf.printf
      "Usage: 'client <name> <ip> [port]' or 'server [ip] [port]' or \
       'game_demo [player_count]'.\n";
  exit 1
