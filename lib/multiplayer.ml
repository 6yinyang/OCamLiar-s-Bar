(* WIP rebuild of networking using recently learned Lwt module *)
open Unix
open Lwt
open Lwt.Infix
open Lwt_io
type client = {
  address : Unix.sockaddr;
  username : string;
  output : Lwt_io.output_channel;
}

(* TODO: add or remove states as needed *)
type game_state =
  | Waiting (* Waiting for players to join *)
  | Starting (* Starting the game, dealing cards, etc. *)
  | TurnAction
  (* Player is picking which cards to put on the table or accusing. *)
  (* TODO: clear/flush client input when server is not ready to accept it to avoid bugs *)
  | TurnEnd (* Player put down cards or accused someone *)
  | RouletteAction (* Player is playing Roulette *)
  | RouletteEnd (* Player played Roulette and either survived or died *)
  | Resetting
  (* After all cards are played or Roulette is played, redeal cards and reselect
     table card *)
  | GameEnd (* Only 1 player alive, game is over *)

let server_port = 6969
let clients = ref []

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

let broadcast_message ?exclude message =
  Lwt_list.iter_p
    (fun client ->
      if Some client.address <> exclude then
        try%lwt
          let%lwt () = Lwt_io.write_line client.output message in
          Lwt_io.flush client.output
        with _ -> Lwt.return ()
      else Lwt.return ())
    !clients

let remove_client address =
  clients := List.filter (fun c -> c.address != address) !clients
(** Helper function to count how many clients/players are connected (max 4
    players) *)
let rec count_players ?(count = 0) (lst : 'a list) =
  match lst with
  | [] -> count
  | h :: t -> count_players ~count:(count + 1) t

let client_handler client_socket_address (client_in, client_out) =
  let%lwt () =
    Lwt_io.printlf "Received connection from client %s."
      (string_of_sockaddr client_socket_address)
  in

  let%lwt username =
    try%lwt Lwt_io.read_line client_in
    with e ->
      let%lwt () =
        Lwt_io.printlf "Error reading username from %s: %s"
          (string_of_sockaddr client_socket_address)
          (Printexc.to_string e)
      in
      Lwt.fail e
  in

  let client =
    { address = client_socket_address; username; output = client_out }
  in
  clients := client :: !clients;
  let join_message = Printf.sprintf "%s has entered the chat" username in
  let%lwt () = broadcast_message ~exclude:client_socket_address join_message in
  let%lwt () = Lwt_io.printlf "Broadcasting: %s" join_message in

  let rec message_loop () =
    try%lwt
      let%lwt message = Lwt_io.read_line client_in in

      let%lwt () =
        Lwt_io.printlf "Message received from client %s (%s): %s" username
          (string_of_sockaddr client_socket_address)
          message
      in

      let formatted_message = Printf.sprintf "%s says: %s" username message in
      let%lwt () =
        broadcast_message ~exclude:client_socket_address formatted_message
      in
      message_loop ()
    with
    | End_of_file ->
        let%lwt () =
          Lwt_io.printlf "Client %s (%s) disconnected (EOF)" username
            (string_of_sockaddr client_socket_address)
        in
        remove_client client_socket_address;
        broadcast_message (Printf.sprintf "%s has left the chat" username)
    | e ->
        let%lwt () =
          Lwt_io.printlf "Error with client %s (%s): %s" username
            (string_of_sockaddr client_socket_address)
            (Printexc.to_string e)
        in
        remove_client client_socket_address;
        broadcast_message (Printf.sprintf "%s has left the chat" username)
  in

  message_loop ()

let run_server ~ip_address ~port =
  let server () =
    let%lwt () =
      printlf "Starting server on %s:%d." ip_address port
    in
    let addr = ADDR_INET (inet_addr_of_string ip_address, port) in
    let%lwt _ =
      try%lwt
        establish_server_with_client_address addr client_handler
      with e ->
        let%lwt () =
          printlf "Error starting server: %s"
            (Printexc.to_string e)
        in
        Lwt.fail e
    in
    fst (Lwt.wait ())
  in
  try Lwt_main.run (server ())
  with exn ->
    Printf.printf "Server error: %s\n" (Printexc.to_string exn)

let run_client ~ip_address ~port ~username =
  let client () =
    let%lwt () =
      printlf "Starting client for user '%s'." username
    in
    let addr = ADDR_INET (inet_addr_of_string ip_address, port) in
    let%lwt server_in, server_out =
      try%lwt open_connection addr
      with e ->
        let%lwt () =
          printlf "Error connecting: %s" (Printexc.to_string e)
        in
        Lwt.fail e
    in
    let%lwt () = write_line server_out username in
    let%lwt () = flush server_out in
    let%lwt () =
      printl "Welcome to the chat! Type your messages and press Enter to send."
    in

    let handle_user_input () =
      let%lwt msg = read_line stdin in
      if msg = "/quit" then Lwt.fail End_of_file
      else
        let%lwt () = write_line server_out msg in
        flush server_out
    in

    let handle_server_msg () =
      let%lwt msg = read_line server_in in
      printlf "%s" msg
    in

    let rec loop () =
      try%lwt
        let%lwt () =
          Lwt.choose
            [ (let%lwt () = handle_user_input () in Lwt.return ());
              (let%lwt () = handle_server_msg ()   in Lwt.return ()) ]
        in
        loop ()
      with
      | End_of_file -> printl "Disconnected from server."
      | e           -> printlf "Error: %s" (Printexc.to_string e)
    in
    loop ()
  in
  try Lwt_main.run (client ())
  with exn ->
    Printf.printf "Client error: %s\n" (Printexc.to_string exn)

let () =
  let print_usage () =
    Printf.printf "Usage:\n  As server: %s server <ip_address> <port>\n"
      Sys.argv.(0);
    Printf.printf "  As client: %s client <ip_address> <port> <username>\n"
      Sys.argv.(0)
  in
  try
    match Sys.argv with
    | [| _; "server"; ip; prt |] ->
        run_server ~ip_address:ip ~port:(int_of_string prt)
    | [| _; "client"; ip; prt; user |] ->
        run_client
          ~ip_address:ip
          ~port:(int_of_string prt)
          ~username:user
    | _ ->
        print_usage ()
  with _ ->
    print_usage ()
