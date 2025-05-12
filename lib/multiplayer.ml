open Unix
open Lwt
open Lwt.Infix
open Lwt_io
module G = Game
module C = Card
module R = Roulette

let string_of_table = function
  | C.Ace -> "Ace"
  | C.King -> "King"
  | C.Queen -> "Queen"
  | _ -> "Error"

let string_of_cards cards =
  let ss = List.map C.string_of_card cards in
  "[" ^ String.concat "," ss ^ "]"

let parse_indices s =
  s |> String.split_on_char ' '
  |> List.filter_map (fun tok -> try Some (int_of_string tok) with _ -> None)

let select_cards_by_indices hand indices =
  let indexed_hand = List.mapi (fun idx card -> (idx, card)) hand in
  indexed_hand
  |> List.filter (fun (idx, _) -> List.mem idx indices)
  |> List.map snd

type client = {
  id : int;
  username : string;
  input : input_channel;
  output : output_channel;
}

let server_port = 6969
let backlog = 10

let run_server ip port num_players () =
  let sock = Lwt_unix.(socket PF_INET SOCK_STREAM 0) in
  Lwt_unix.setsockopt sock SO_REUSEADDR true;
  Lwt_unix.bind sock (ADDR_INET (inet_addr_of_string ip, port)) >>= fun () ->
  Lwt_unix.listen sock backlog;
  Lwt_io.printf "Server listening on %s:%i\n%!" ip port >>= fun () ->
  let rec accept_loop acc next_id =
    if List.length acc >= num_players then Lwt.return (List.rev acc)
    else
      Lwt_unix.accept sock >>= fun (fd, _addr) ->
      let in_ch = of_fd ~mode:Input fd in
      let out_ch = of_fd ~mode:Output fd in
      read_line in_ch >>= fun name ->
      let cli =
        { id = next_id; username = name; input = in_ch; output = out_ch }
      in
      write_line out_ch (Printf.sprintf "ASSIGN %i" next_id) >>= fun () ->
      flush out_ch >>= fun () ->
      let join_msg = Printf.sprintf "JOIN %i %s" next_id name in
      Lwt_list.iter_p
        (fun c -> write_line c.output join_msg >>= fun () -> flush c.output)
        acc
      >>= fun () -> accept_loop (cli :: acc) (next_id + 1)
  in
  accept_loop [] 0 >>= fun clients ->
  let client_table = Hashtbl.create num_players in
  List.iter (fun c -> Hashtbl.add client_table c.id c) clients;

  let game = G.init_game num_players in
  let game_players : G.player list = G.get_players game in

  Lwt_list.iter_p
    (fun c ->
      let gp = List.nth game_players c.id in
      let hand = gp.G.hand in
      let msg =
        Printf.sprintf "INIT %s %s"
          (string_of_table (G.get_table_card game))
          (string_of_cards hand)
      in
      write_line c.output msg >>= fun () -> flush c.output)
    clients
  >>= fun () ->
  let rec turn_loop current_pid =
    let alive = List.filter (fun gp -> gp.G.alive) game_players in
    if List.length alive <= 1 then
      let winner =
        match alive with
        | [ w ] -> w.G.id
        | _ -> -1
      in
      let msg = Printf.sprintf "GAMEOVER %i" winner in
      Lwt_list.iter_p
        (fun c -> write_line c.output msg >>= fun () -> flush c.output)
        clients
    else
      let curr_gp = List.find (fun gp -> gp.G.id = current_pid) game_players in
      let hand = curr_gp.G.hand in
      let table = G.get_table_card game in
      let turn_msg =
        Printf.sprintf "TURN %s %s" (string_of_table table)
          (string_of_cards hand)
      in
      let me = Hashtbl.find client_table current_pid in
      write_line me.output turn_msg >>= fun () ->
      flush me.output >>= fun () ->
      Lwt_list.iter_p
        (fun c ->
          if c.id <> current_pid then
            write_line c.output "WAIT" >>= fun () -> flush c.output
          else Lwt.return_unit)
        clients
      >>= fun () ->
      read_line me.input >>= fun play_line ->
      let idxs =
        match String.split_on_char ' ' play_line with
        | "PLAY" :: rest -> parse_indices (String.concat " " rest)
        | _ -> []
      in
      let played = select_cards_by_indices hand idxs in
      List.iter (fun card -> G.remove_cards game current_pid card) played;

      let bmsg =
        Printf.sprintf "PLAYED %i %s" current_pid (string_of_cards played)
      in
      Lwt_list.iter_p
        (fun c -> write_line c.output bmsg >>= fun () -> flush c.output)
        clients
      >>= fun () ->
      let acc_gp = G.next_player game in
      let acc_cli = Hashtbl.find client_table acc_gp.G.id in
      let acc_msg =
        Printf.sprintf "ACCUSE %i %s" current_pid (string_of_cards played)
      in
      write_line acc_cli.output acc_msg >>= fun () ->
      flush acc_cli.output >>= fun () ->
      read_line acc_cli.input >>= fun resp ->
      let truthful =
        List.for_all
          (fun card ->
            C.is_joker card || C.string_of_card card = string_of_table table)
          played
      in
      let shooter_id =
        if resp = "LIAR" then if truthful then acc_gp.G.id else current_pid
        else -1
      in

      (if shooter_id >= 0 then (
         let shooter_gp = List.nth game_players shooter_id in
         ignore (R.pull_trigger shooter_gp.G.roulette);
         let result_msg = Printf.sprintf "RESULT %i %b" shooter_id truthful in
         Lwt_list.iter_p
           (fun c ->
             write_line c.output result_msg >>= fun () -> flush c.output)
           clients)
       else Lwt.return_unit)
      >>= fun () ->
      let need_reset = resp = "LIAR" in
      (if need_reset then (
         G.reset_round game;
         let table' = G.get_table_card game in
         let hands' = List.map (fun gp -> gp.G.hand) game_players in
         let reset_msg =
           "RESET " ^ string_of_table table' ^ " "
           ^ String.concat " " (List.map string_of_cards hands')
         in
         Lwt_list.iter_p
           (fun c -> write_line c.output reset_msg >>= fun () -> flush c.output)
           clients)
       else Lwt.return_unit)
      >>= fun () ->
      let next_pid =
        if need_reset then current_pid else (current_pid + 1) mod num_players
      in
      turn_loop next_pid
  in
  turn_loop 0

let run_client name ip port () =
  Lwt_main.run
    begin
      Lwt_io.printf "Connecting to %s:%i as %s...\n%!" ip port name
      >>= fun () ->
      Lwt_io.open_connection (ADDR_INET (inet_addr_of_string ip, port))
      >>= fun (in_ch, out_ch) ->
      write_line out_ch name >>= fun () ->
      flush out_ch >>= fun () ->
      let rec loop () =
        read_line in_ch >>= fun line ->
        match String.split_on_char ' ' line with
        | [ "ASSIGN"; pid ] ->
            Lwt_io.printf "Assigned you ID %s\n%!" pid >>= loop
        | [ "JOIN"; pid; uname ] ->
            Lwt_io.printf "Player %s (%s) joined\n%!" pid uname >>= loop
        | [ "INIT"; t; hand ] ->
            Lwt_io.printf "Start: Table=%s Hand=%s\n%!" t hand >>= loop
        | [ "TURN"; table; hand_str ] ->
            Lwt_io.printf "Your turn! Table=%s, Hand=%s\n%!" table hand_str
            >>= fun () ->
            let stripped =
              let s = String.trim hand_str in
              String.sub s 1 (String.length s - 2)
            in
            let cards = String.split_on_char ',' stripped in
            let num_cards = List.length cards in

            Lwt_io.printf
              "Enter the indices (0-%i) of cards to play, separated by spaces: "
              (num_cards - 1)
            >>= fun () ->
            Lwt_io.read_line Lwt_io.stdin >>= fun line ->
            let idxs =
              line |> String.split_on_char ' '
              |> List.filter_map (fun tok ->
                     try
                       let i = int_of_string tok in
                       if i >= 0 && i < num_cards then Some i else None
                     with _ -> None)
            in
            let play_msg =
              "PLAY " ^ String.concat " " (List.map string_of_int idxs)
            in
            write_line out_ch play_msg >>= fun () -> flush out_ch >>= loop
        | "PLAYED" :: pid :: cards ->
            let cards_str = String.concat " " cards in
            Lwt_io.printf "Player %s played %s\n%!" pid cards_str >>= loop
        | [ "ACCUSE"; pid; cards ] ->
            Lwt_io.printf "Accuse %s of lying on %s? (y/n)\n%!" pid cards
            >>= fun () ->
            Lwt_io.read_line Lwt_io.stdin >>= fun ans ->
            let cmd =
              if String.lowercase_ascii ans = "y" then "LIAR" else "PASS"
            in
            write_line out_ch cmd >>= fun () -> flush out_ch >>= loop
        | [ "RESULT"; pid; truth ] ->
            Lwt_io.printf "Accusation on %s was %s\n%!" pid truth >>= loop
        | "RESET" :: t :: hands ->
            Lwt_io.printf "Round reset. Table=%s Hands=%s\n%!" t
              (String.concat " " hands)
            >>= loop
        | [ "GAMEOVER"; winner ] ->
            Lwt_io.printf "Game over! Winner: %s\n%!" winner
        | _ -> Lwt_io.printf "Unknown message: %s\n%!" line >>= loop
      in
      loop ()
    end
