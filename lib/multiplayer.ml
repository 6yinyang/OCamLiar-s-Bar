open Unix
open Lwt
open Lwt.Infix
open Lwt_io
open Game
open Player
open Card

type client = {
  address : Unix.sockaddr;
  input : input_channel;
  output : output_channel;
  player : player;
  mutable is_admin : bool; (* Track admin status for each client *)
}

let server_port = 6969
let clients = ref []
let id = ref 0
let turn = ref 0
let game = ref empty_game

(* Track the last played cards and player for accusation *)
let last_played_cards = ref None

(* Helper function to find a client by player ID *)
let find_client_by_player_id player_id =
  List.find_opt (fun c -> get_id c.player = player_id) !clients

(* Helper function to get outbound IP *)
let get_outbound_ip () =
  let dummy_sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let google_dns = Unix.ADDR_INET (Unix.inet_addr_of_string "8.8.8.8", 53) in
  try
    Unix.connect dummy_sock google_dns;
    let local = Unix.getsockname dummy_sock in
    let ip =
      match local with
      | Unix.ADDR_INET (addr, _) -> Unix.string_of_inet_addr addr
      | _ -> "Could not get address"
    in
    Unix.close dummy_sock;
    ip
  with _ -> "Error trying to get IP"

let string_of_sockaddr = function
  | Unix.ADDR_UNIX s -> s
  | Unix.ADDR_INET (ip, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr ip) port

(* Send a message to a specific client *)
let send_message_to_client client message =
  Lwt.catch
    (fun () ->
      write_line client.output message >>= fun () -> flush client.output)
    (fun _ -> return_unit)

(* Broadcast a message to all clients *)
let broadcast_message ?exclude message =
  Lwt_list.iter_p
    (fun c ->
      if Some c.address = exclude then return_unit
      else send_message_to_client c message)
    !clients

(* prints the current game state to server *)
let game_state () =
  let game_str = Game.game_to_string !game in
  let%lwt () = Lwt_io.printl ("Game State Update:\n" ^ game_str) in
  Lwt_io.flush stdout

(* Remove a client and reassign admin if needed *)
let remove_client address =
  let admin_leaving =
    try
      let admin = List.find (fun c -> c.is_admin) !clients in
      admin.address = address
    with Not_found -> false
  in

  clients := List.filter (fun c -> c.address != address) !clients;

  (* If admin left and there are still clients, assign admin to the oldest
     client (sort by ID) *)
  if admin_leaving && !clients <> [] then (
    let sorted_clients =
      List.sort
        (fun c1 c2 -> compare (get_id c1.player) (get_id c2.player))
        !clients
    in
    let new_admin = List.hd sorted_clients in
    new_admin.is_admin <- true;
    Lwt.ignore_result
      (send_message_to_client new_admin
         "Previous host disconnected. You are now the host. Type 'start' to \
          start (if game is not ongoing)"))

(* Count the number of connected players *)
let rec count_players ?(count = 0) (lst : 'a list) =
  match lst with
  | [] -> count
  | _ :: t -> count_players ~count:(count + 1) t

(* Send hand information to a specific player *)
let send_hand_to_player client =
  let hand_str =
    Card.string_of_hand_w_indices (Player.get_hand client.player)
  in
  send_message_to_client client (Printf.sprintf "\nYour hand: %s\n" hand_str)

(* Send all players their current hands *)
let send_hands_to_all_players () =
  Lwt_list.iter_p (fun client -> send_hand_to_player client) !clients

(* Process a card placement action *)
let process_card_placement player_id indices_str =
  try
    let client_opt = find_client_by_player_id player_id in
    match client_opt with
    | None -> return ("Error: Player not found", false)
    | Some client ->
        if player_id <> get_id (Game.get_curr_player !game) then
          return ("Error: Not your turn", false)
        else
          (* Try to parse the indices *)
          let indices =
            List.map int_of_string
              (String.split_on_char ' ' (String.trim indices_str))
          in

          if List.length indices = 0 then
            return
              ("Error: Please enter at least one card index. Try again.", true)
          else if List.length indices > 3 then
            return
              ( "Error: You can only place up to 3 cards per turn. Try again.",
                true )
          else
            let hand = Player.get_hand client.player in

            (* Validate indices *)
            let valid_indices =
              List.for_all
                (fun idx -> idx >= 0 && idx < List.length hand)
                indices
            in

            if not valid_indices then
              let max_idx = List.length hand - 1 in
              return
                ( Printf.sprintf
                    "Error: Invalid card indices. Your indices must be between \
                     0 and %d. Try again."
                    max_idx,
                  true )
            else
              let selected_cards =
                List.map (fun idx -> List.nth hand idx) indices
              in

              let _ = Player.remove_cards client.player selected_cards in

              let rec find_next_player_with_cards player =
                if Player.has_cards player then player
                else
                  let next = Game.next_player !game in
                  update_curr_player !game next;
                  find_next_player_with_cards next
                (* TODO: factor this out to game.ml*)
              in

              let next_player = Game.next_player !game in
              let next_player_with_cards =
                find_next_player_with_cards next_player
              in

              (* Check if any other players have cards left *)
              let other_players_have_cards =
                if next_player_with_cards = Game.get_curr_player !game then
                  false
                else
                  List.exists
                    (fun p -> Player.has_cards p && Player.is_alive p)
                    (Game.get_players !game)
              in

              if not other_players_have_cards then (
                (*Reset the round *)
                let%lwt () =
                  broadcast_message
                    "Players are out of cards! Resetting for a new round..."
                in
                Game.reset_game_for_round !game;

                (* Clear the last played cards in new round *)
                last_played_cards := None;

                let%lwt () =
                  broadcast_message
                    (Printf.sprintf "New round!\n\nTable Card: %s\n"
                       (Game.string_of_tabl_card (Game.get_table_card !game)))
                in

                let%lwt () = game_state () in
                let%lwt () = send_hands_to_all_players () in

                let starting_player = Game.get_curr_player !game in
                let%lwt () =
                  broadcast_message
                    (Printf.sprintf "It's %s's turn to place cards."
                       (get_name starting_player))
                in
                Game.update_game_state !game (PlacingCards starting_player);

                return
                  ( "Round reset - Your turn! Pick your card(s) by typing \
                     space-separated indices (e.g., '0 2').",
                    false ))
              else
                (* Continue the round as normal and check if next player has
                   cards *)
                let next_player_with_cards =
                  find_next_player_with_cards next_player
                in

                Game.update_game_state !game
                  (DecidingAction next_player_with_cards);

                let%lwt () =
                  broadcast_message
                    (Printf.sprintf "Player %s placed %d card(s)"
                       (get_name client.player) (List.length indices))
                in

                (* Broadcast updated game state *)
                let%lwt () = game_state () in
                let%lwt () = send_hands_to_all_players () in

                (* Store the last played cards for verification when someone
                   accuses *)
                last_played_cards := Some (client.player, selected_cards);

                return ("Move processed", false)
  with
  | Failure msg ->
      return
        ( "Invalid input format. Please enter space-separated numbers (e.g., \
           '0 2'). Try again.",
          true )
  | Invalid_argument _ ->
      return ("Error: Invalid card indices. Try again.", true)
  | exn -> return ("Error: " ^ Printexc.to_string exn, false)

(* Check if a card matches the table card *)
let card_matches_table card table_card =
  match card with
  | Card.Joker -> true
  | Card.Ace -> table_card = Game.Ace
  | Card.King -> table_card = Game.King
  | Card.Queen -> table_card = Game.Queen

(* Check if all cards in a list match the table card *)
let all_cards_match cards table_card =
  List.for_all (fun card -> card_matches_table card table_card) cards

(* Process a player's decision to accuse or continue *)
let process_decision player_id decision =
  try
    if player_id <> get_id (Game.get_curr_player !game) then
      return ("Error: Not your turn", false)
    else
      match String.lowercase_ascii (String.trim decision) with
      | "accuse" | "a" -> (
          match !last_played_cards with
          | None ->
              (* Should not happen *)
              return ("Error: No cards were played to accuse", true)
          | Some (last_player, last_cards) ->
              let table_card = Game.get_table_card !game in
              let all_match = all_cards_match last_cards table_card in

              (* Reveal the cards that were played *)
              let card_names =
                String.concat ", " (List.map Card.string_of_card last_cards)
              in
              let%lwt () =
                broadcast_message
                  (Printf.sprintf
                     "\nPlayer %s accused! %s's cards are revealed: [%s]\n"
                     (get_name (Game.get_curr_player !game))
                     (get_name last_player) card_names)
              in

              if all_match then (
                let%lwt () =
                  broadcast_message
                    (Printf.sprintf
                       "All cards match the table card (%s)! Player %s must \
                        play roulette."
                       (Game.string_of_tabl_card (Game.get_table_card !game))
                       (get_name (Game.get_curr_player !game)))
                in
                Game.update_game_state !game
                  (RouletteAction (Game.get_curr_player !game));
                let%lwt () = game_state () in
                return ("Accusation unsuccessful.", false))
              else
                (* At least one card doesn't match *)
                let%lwt () =
                  broadcast_message
                    (Printf.sprintf
                       "At least one card doesn't match the table card (%s)! \
                        Player %s must play roulette."
                       (Game.string_of_tabl_card (Game.get_table_card !game))
                       (get_name last_player))
                in
                Game.update_game_state !game (RouletteAction last_player);
                let%lwt () = game_state () in
                return ("Accusation successful.", false))
      | "continue" | "c" ->
          Game.update_game_state !game
            (PlacingCards (Game.get_curr_player !game));
          let%lwt () =
            broadcast_message
              (Printf.sprintf "Player %s decided to continue."
                 (get_name (Game.get_curr_player !game)))
          in
          let%lwt () = game_state () in
          return ("Continue selected. Your turn to place cards.", false)
      | _ ->
          return
            ( "Error: Invalid decision. Type 'accuse' (or 'a') or 'continue' \
               (or 'c'). Try again.",
              true )
  with exn -> return ("Error: " ^ Printexc.to_string exn, false)

(* Process a roulette action *)
let process_roulette player_id =
  try
    if player_id <> get_id (Game.get_curr_player !game) then
      return ("Error: Not your turn", false)
    else
      let player = Game.get_curr_player !game in
      let shot = Player.play_roulette player in
      let%lwt () = Lwt_unix.sleep 2. in

      let%lwt () =
        broadcast_message
          (Printf.sprintf "\nPlayer %s pulled the trigger...\n"
             (get_name player))
      in
      let%lwt () = Lwt_unix.sleep 2. in

      if shot then (
        let%lwt () =
          broadcast_message
            (Printf.sprintf "\nBANG! Player %s was shot!\n" (get_name player))
        in

        let%lwt () = Lwt_unix.sleep 2. in

        (* Check if only one player left *)
        let alive_players =
          List.filter Player.is_alive (Game.get_players !game)
        in

        if List.length alive_players = 1 then (
          let winner = List.hd alive_players in
          Game.update_game_state !game GameEnd;
          let%lwt () =
            broadcast_message
              (Printf.sprintf "\nGame Over! Player %s is the winner!\n"
                 (get_name winner))
          in
          let%lwt () = game_state () in
          return ("Game ended", false))
        else
          (* Reset for next round; player died *)
          let%lwt () =
            broadcast_message "Player was eliminated! Redistributing cards..."
          in
          Game.reset_game_for_round !game;

          last_played_cards := None;

          let next_player = Game.get_curr_player !game in

          let%lwt () =
            broadcast_message
              (Printf.sprintf "\nNew round!\n\nTable Card: %s\n"
                 (Game.string_of_tabl_card (Game.get_table_card !game)))
          in

          let%lwt () = game_state () in
          let%lwt () = send_hands_to_all_players () in
          Game.update_game_state !game (PlacingCards next_player);

          let%lwt () =
            broadcast_message
              (Printf.sprintf "It's %s's turn to place cards."
                 (get_name next_player))
          in

          return ("Round reset after elimination", false))
      else
        (* Player survived *)
        let%lwt () =
          broadcast_message
            (Printf.sprintf
               "\nClick! Player %s survived!\n\nResetting for next round...\n"
               (get_name player))
        in

        let%lwt () = Lwt_unix.sleep 2. in

        Game.reset_game_for_round !game;

        last_played_cards := None;
        let%lwt () =
          broadcast_message
            (Printf.sprintf "\nNew round!\n\nTable Card: %s\n"
               (Game.string_of_tabl_card (Game.get_table_card !game)))
        in
        let next = Game.get_curr_player !game in

        let%lwt () = game_state () in
        let%lwt () = send_hands_to_all_players () in
        Game.update_game_state !game (PlacingCards next);

        let%lwt () =
          broadcast_message
            (Printf.sprintf "It's %s's turn to place cards." (get_name next))
        in

        return ("Round reset after survival", false)
  with exn -> return ("Error: " ^ Printexc.to_string exn, false)

let client_handler sock_addr (client_in, client_out) =
  let peer = string_of_sockaddr sock_addr in
  let%lwt () = printlf "Connection from %s" peer in

  let%lwt name =
    Lwt.catch
      (fun () -> read_line client_in)
      (function
        | End_of_file -> return ""
        | exn ->
            printlf "Error reading from %s: %s" peer (Printexc.to_string exn)
            >>= fun () -> return "")
  in

  if name = "" then
    (* Client disconnected immediately *)
    return_unit
  else if
    List.length !clients >= 4
    || Game.get_game_state !game <> Waiting
       && Game.get_game_state !game <> Starting
  then
    (* Too many players or game already started *)
    let%lwt () =
      write_line client_out "Error: server full/game already started."
    in
    let%lwt () = flush client_out in
    Lwt_io.printlf "Client %s closed: Server full/game already started." peer
  else
    let this_player = create !id name in
    let new_client =
      {
        address = sock_addr;
        input = client_in;
        output = client_out;
        player = this_player;
        is_admin = List.length !clients = 0;
        (* First client to connect is admin *)
      }
    in

    clients := new_client :: !clients;
    id := !id + 1;

    (* Check if enough players to start *)
    let count_msg () =
      let count = count_players !clients in
      Lwt.ignore_result
        (if count >= 2 then (
           let%lwt () =
             Lwt_io.printlf
               "Game ready to start (%d/4). Waiting for host to start." count
           in
           Game.update_game_state !game Starting;
           Lwt_io.flush stdout)
         else
           let%lwt () =
             Lwt_io.printlf
               "Game awaiting players (%d/4). Needs at least 2 players." count
           in
           Game.update_game_state !game Waiting;
           Lwt_io.flush stdout)
    in

    try%lwt
      let%lwt () =
        broadcast_message (Printf.sprintf "%s joined the game" name)
      in
      count_msg ();
      let%lwt () =
        write_line client_out
          (Printf.sprintf "You are player #%d named %s with id: %d"
             (List.length !clients) name (get_id new_client.player))
      in
      let%lwt () = flush client_out in

      (* Host message *)
      Lwt.ignore_result
        (if new_client.is_admin then
           let%lwt () =
             write_line client_out
               "You are the host. Type 'start' when all players are ready."
           in
           flush client_out
         else Lwt.return_unit);

      let rec comm_loop () =
        let%lwt msg = Lwt_io.read_line client_in in

        if
          new_client.is_admin
          && Game.get_game_state !game = Starting
          && String.trim (String.lowercase_ascii msg) = "start"
        then
          (* Start the game *)
          let player_count = List.length !clients in
          if player_count >= 2 then (
            game := init_game_conc (List.map (fun x -> x.player) !clients);
            let%lwt () =
              Lwt_io.printl
                (Printf.sprintf "Game started by %s!"
                   (get_name new_client.player))
            in
            let%lwt () = Lwt_io.flush stdout in
            let%lwt () =
              broadcast_message
                (Printf.sprintf "Game started by %s!"
                   (get_name new_client.player))
            in
            let%lwt () =
              broadcast_message
                (Printf.sprintf "\nTable Card: %s\n"
                   (Game.string_of_tabl_card (Game.get_table_card !game)))
            in
            let%lwt () = game_state () in
            let%lwt () = send_hands_to_all_players () in
            let curr_player = Game.get_curr_player !game in
            let%lwt () =
              broadcast_message
                (Printf.sprintf "It's %s's turn to place cards."
                   (get_name curr_player))
            in

            (* Send special message to the first player *)
            let first_client_opt =
              find_client_by_player_id (get_id curr_player)
            in
            match first_client_opt with
            | Some first_client ->
                let%lwt () =
                  send_message_to_client first_client
                    "Your turn! Pick your card(s) by typing space-separated \
                     indices (e.g., '0 2')."
                in
                comm_loop ()
            | None -> comm_loop ())
          else
            let%lwt () =
              send_message_to_client new_client
                "Need at least 2 players to start. Waiting for more players..."
            in
            comm_loop ()
        else
          (* Process game state commands *)
          match Game.get_game_state !game with
          | PlacingCards p ->
              if p = new_client.player then
                (* This player's turn to place cards *)
                let%lwt result, retry = process_card_placement (get_id p) msg in
                let%lwt () = write_line new_client.output result in
                let%lwt () = flush new_client.output in

                if retry then
                  let%lwt () =
                    write_line new_client.output
                      ("\nYour hand: "
                      ^ Card.string_of_hand_w_indices
                          (Player.get_hand new_client.player)
                      ^ "\n\n\
                         Please enter valid card indices (space-separated \
                         numbers).")
                  in
                  let%lwt () = flush new_client.output in
                  comm_loop ()
                else
                  (* If next state is DecidingAction, prompt the next player *)
                  match Game.get_game_state !game with
                  | DecidingAction next_p -> (
                      let next_client_opt =
                        find_client_by_player_id (get_id next_p)
                      in
                      match next_client_opt with
                      | Some next_client ->
                          let%lwt () =
                            broadcast_message
                              (Printf.sprintf
                                 "It's %s's turn to decide: accuse or continue?"
                                 (get_name next_p))
                          in
                          let%lwt () =
                            write_line next_client.output
                              "Your turn! Type 'accuse' (or 'a') to play \
                               roulette or 'continue' (or 'c') to place cards."
                          in
                          let%lwt () = flush next_client.output in
                          comm_loop ()
                      | None -> comm_loop ())
                  | _ -> comm_loop ()
              else comm_loop ()
          | DecidingAction p ->
              if p = new_client.player then
                (* This player's turn to decide *)
                let%lwt result, retry = process_decision (get_id p) msg in
                let%lwt () = write_line new_client.output result in
                let%lwt () = flush new_client.output in

                if retry then
                  let%lwt () =
                    write_line new_client.output
                      "Please type 'accuse' (or 'a') to play roulette or \
                       'continue' (or 'c') to place cards."
                  in
                  let%lwt () = flush new_client.output in
                  comm_loop ()
                else
                  (* Decision result state *)
                  match Game.get_game_state !game with
                  | RouletteAction rp -> (
                      (* Prompt roulette *)
                      let c = find_client_by_player_id (get_id rp) in
                      match c with
                      | None -> comm_loop ()
                      | Some c ->
                          let%lwt () =
                            write_line c.output
                              "Type your final message to shoot\n"
                          in
                          let%lwt () = flush c.output in
                          comm_loop ())
                  | PlacingCards pp ->
                      let%lwt () =
                        write_line new_client.output
                          ("\nYour hand: "
                          ^ Card.string_of_hand_w_indices
                              (Player.get_hand new_client.player)
                          ^ "\n\n\
                             Pick your card(s) by typing space-separated \
                             indices (e.g., '0 2').")
                      in
                      let%lwt () = flush new_client.output in
                      comm_loop ()
                  | _ -> comm_loop ()
              else comm_loop ()
          | RouletteAction p ->
              if p = new_client.player then
                (* Any input will trigger *)
                let%lwt () =
                  broadcast_message
                    (Printf.sprintf "[%s] my final message: %s" (get_name p) msg)
                in
                let%lwt result, _ = process_roulette (get_id p) in
                let%lwt () = write_line new_client.output result in
                let%lwt () = flush new_client.output in

                (* If not game end, prompt next player *)
                match Game.get_game_state !game with
                | PlacingCards next_p -> (
                    let next_client_opt =
                      find_client_by_player_id (get_id next_p)
                    in
                    match next_client_opt with
                    | Some next_client ->
                        let%lwt () =
                          write_line next_client.output
                            ("\nYour turn! Your hand: "
                            ^ Card.string_of_hand_w_indices
                                (Player.get_hand next_client.player)
                            ^ "\n\n\
                               Pick your card(s) by typing space-separated \
                               indices (e.g., '0 2').")
                        in
                        let%lwt () = flush next_client.output in
                        comm_loop ()
                    | None -> comm_loop ())
                | GameEnd ->
                    comm_loop ()
                    (* If GameEnd then do something (gameend location 1/2);
                       currently just hangs *)
                | _ -> comm_loop ()
              else comm_loop ()
          | _ -> comm_loop ()
      in
      comm_loop ()
    with
    | End_of_file ->
        (* Handle client disconnection *)
        let%lwt () = Lwt_io.printlf "Client %s closed with EOF" peer in
        let%lwt () =
          broadcast_message
            (Printf.sprintf "Player %s has disconnected"
               (get_name new_client.player))
        in

        remove_client sock_addr;

        (* Check if game can continue *)
        if
          Game.get_game_state !game <> Waiting
          && Game.get_game_state !game <> Starting
        then
          let remaining = count_players !clients in
          if remaining < 2 then (
            let%lwt () = Lwt_io.printl "Not enough players, ending game" in
            let%lwt () =
              broadcast_message "Not enough players remaining. Game ended."
            in
            Game.update_game_state !game GameEnd;
            Lwt.return ()
            (* If GameEnd then do something (gameend location 2/2); currently
               just hangs *))
          else if get_id (Game.get_curr_player !game) = get_id new_client.player
          then (
            (* Current player disconnected, move to next player *)
            let next_player = Game.next_player !game in
            Game.update_players !game (List.map (fun c -> c.player) !clients);
            (* remove disconnected player *)
            let old_state = get_game_state !game in
            Game.update_game_state !game (PlacingCards next_player);
            let%lwt () =
              broadcast_message
                (Printf.sprintf
                   "Current player disconnected. It's now %s's turn."
                   (get_name next_player))
            in
            let next_client_opt =
              find_client_by_player_id (get_id next_player)
            in
            let was_roulette =
              match old_state with
              | RouletteAction _ -> true
              | _ -> false
            in
            if was_roulette then (
              Game.reset_game_for_round !game;

              last_played_cards := None;

              let%lwt () =
                broadcast_message
                  (Printf.sprintf "\nNew round!\n\nTable Card: %s\n"
                     (Game.string_of_tabl_card (Game.get_table_card !game)))
              in

              let%lwt () = send_hands_to_all_players () in
              match next_client_opt with
              | Some next_client ->
                  let%lwt () =
                    send_message_to_client next_client
                      "Pick your card(s) by typing space-separated indices \
                       (e.g., '0 2')."
                  in
                  game_state ()
              | None -> return ())
            else
              match next_client_opt with
              | Some next_client ->
                  let%lwt () = send_hand_to_player next_client in
                  let%lwt () =
                    send_message_to_client next_client
                      "Pick your card(s) by typing space-separated indices \
                       (e.g., '0 2')."
                  in
                  game_state ()
              | None -> return ())
          else return ()
        else (
          count_msg ();
          return ())
    | exn ->
        (* Handle other exceptions *)
        let%lwt () =
          Lwt_io.printlf "Client %s disconnected with: %s" peer
            (Printexc.to_string exn)
        in
        let%lwt () =
          broadcast_message
            (Printf.sprintf "Player %s has disconnected"
               (get_name new_client.player))
        in

        remove_client sock_addr;
        count_msg ();
        Lwt.return ()

let run_server ip ?(port = server_port) () =
  let serve () =
    let%lwt _server =
      try%lwt
        establish_server_with_client_address
          (ADDR_INET (inet_addr_of_string ip, port))
          client_handler
      with Unix_error _ ->
        Printf.printf "Something went wrong trying to establish server\n%!";
        exit 1
    in
    let%lwt () = printlf "Server running on %s:%d" ip port in
    let%lwt () = printlf "Waiting for players to connect..." in
    update_game_state !game Waiting;
    fst (wait ())
  in
  Lwt_main.run (serve ())

(* Run the client *)
let run_client (name : string) ip ?(port = server_port) () =
  let client () =
    let%lwt () = printlf "Starting client for user '%s'." name in
    let%lwt server_in, server_out =
      try%lwt
        Lwt_io.open_connection
          (Unix.ADDR_INET (Unix.inet_addr_of_string ip, port))
      with Unix.Unix_error _ ->
        Printf.printf "Something went wrong while connecting\n%!";
        let%lwt () = Lwt_io.flush stdout in
        exit 1
    in

    try%lwt
      let%lwt () = Lwt_io.fprintlf server_out "%s" name in
      let%lwt () = Lwt_io.flush server_out in

      Lwt_io.printlf "Connected as %s." name >>= fun () ->
      let rec loop () =
        let client_promise =
          let%lwt msg = Lwt_io.read_line Lwt_io.stdin in
          let%lwt () = Lwt_io.fprintlf server_out "%s" msg in
          let%lwt () = Lwt_io.flush server_out in
          Lwt.return msg
        in

        let server_promise =
          try%lwt
            let%lwt server_response = Lwt_io.read_line server_in in
            Lwt.return (Some server_response)
          with
          | End_of_file ->
              let%lwt () =
                Lwt_io.printl "Server closed or terminated connection"
              in
              Lwt.return None
          | exn ->
              let%lwt () =
                Lwt_io.printlf "Something went wrong: %s"
                  (Printexc.to_string exn)
              in
              Lwt.return None
        in
        let%lwt result =
          Lwt.choose
            [
              (let%lwt msg = client_promise in
               Lwt.return (`User msg));
              (let%lwt msg = server_promise in
               Lwt.return (`Server msg));
            ]
        in
        match result with
        | `Server None -> Lwt.return ()
        | `Server (Some msg) ->
            let%lwt () = Lwt_io.printlf "%s" msg in
            loop ()
        | `User msg -> loop ()
      in
      loop ()
    with
    | End_of_file ->
        let%lwt () = Lwt_io.printlf "Server closed or terminated connection" in
        Lwt.return ()
    | e ->
        let%lwt () =
          Lwt_io.printlf "Something went wrong: %s" (Printexc.to_string e)
        in
        Lwt.return ()
  in
  Lwt_main.run (client ())
