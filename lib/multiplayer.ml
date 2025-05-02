(* TODO: add or remove states as needed *)
type game_state =
  | Waiting (* Waiting for players to join *)
  (* Start game, deal cards, etc. *)
  | PlacingCards (* Waiting for initial player to make a move *)
  (* TODO: clear/flush client input when server is not ready to accept it to
     avoid bugs *)
  | DecidingAction
    (* Next player prompted if they want to accuse or not. If yes, move to
       Accusation. If no, move to PlacingCards *)
  | Accusation (* Next player decides to call liar *)
  | RouletteAction
    (* Player is playing Roulette. Move to Resetting after player plays
       (implement type anything to shoot for dramatic effect?). Move to GameEnd
       if only 1 player alive *)
  | Resetting
  (* After all cards are played or RouletteAction, redeal cards and reselect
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
  | ADDR_INET (ip, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr ip) port

(** Helper function to count how many clients/players are connected (max 4
    players) *)
let rec count_players ?(count = 0) (lst : 'a list) =
  match lst with
  | [] -> count
  | h :: t -> count_players ~count:(count + 1) t

let client_handler client_socket_address (client_in, client_out) =
  (* stretch TODO: clear out dead connections? Prolly will happen if implement
     functionality from A7 *)
  let client_sock_addr = string_of_sockaddr client_socket_address in
  let%lwt () = Lwt_io.printlf "I got a connection from %s" client_sock_addr in
  let%lwt name =
    try%lwt Lwt_io.read_line client_in with
    | End_of_file ->
        let%lwt () = Lwt_io.printlf "Client %s closed" client_sock_addr in
        Lwt.return ""
    | e ->
        let%lwt () =
          Lwt_io.printlf "Client %s disconnected with: %s" client_sock_addr
            (Printexc.to_string e)
        in
        Lwt.return ""
  in
  if name = "" then Lwt.return ()
  else begin
    try%lwt
      if count_players !clients > 4 then
        let%lwt () = Lwt_io.fprintl client_out "Error: Server Full." in
        let%lwt () = Lwt_io.flush client_out in
        Lwt.return ()
      else begin
        clients := (name, (client_in, client_out)) :: !clients;
        let client_num = count_players !clients in
        let%lwt () =
          Lwt_io.printlf
            "I got a connection from %s with name %s\n\
             There are currently %d player(s) connected."
            client_sock_addr name (count_players !clients)
        in
        let%lwt () =
          Lwt_list.iter_p
            (fun (_, (_, out)) ->
              let%lwt () = Lwt_io.fprintlf out "%s joined the game" name in
              Lwt_io.flush out)
            !clients
        in
        let%lwt () = Lwt_io.flush client_out in
        let%lwt () =
          Lwt_io.fprintlf client_out "You are player %d with name: \"%s\""
            client_num name
        in
        let%lwt () = Lwt_io.flush client_out in
        Lwt.return ()
      end
    with
    | End_of_file ->
        let%lwt () =
          Lwt_io.printlf "Client %s closed with EOF" client_sock_addr
        in
        clients := List.remove_assq name !clients;
        Lwt.return ()
    | exn ->
        let%lwt () =
          Lwt_io.printlf "Client %s disconnected with: %s" client_sock_addr
            (Printexc.to_string exn)
        in
        Lwt.return ()
  end

let run_server ip ?(port = server_port) () =
  let server () =
    let%lwt () = Lwt_io.printlf "I am the server running on %s:%d" ip port in
    let%lwt running_server =
      Lwt_io.establish_server_with_client_address
        (Unix.ADDR_INET (Unix.inet_addr_of_string ip, port))
        client_handler
    in
    fst (Lwt.wait ())
  in
  Lwt_main.run (server ())

let run_client (name : string) ip ?(port = server_port) () =
  let client () =
    let%lwt () = Lwt_io.printlf "I am a client." in
    let%lwt server_in, server_out =
      try%lwt
        Lwt_io.open_connection
          (Unix.ADDR_INET (Unix.inet_addr_of_string ip, port))
      with Unix.Unix_error _ ->
        Printf.printf "Something went wrong while connecting\n%!";
        exit 1
    in
    let%lwt () = Lwt_io.printl "Enter your username:" in
    let%lwt name = Lwt_io.read_line Lwt_io.stdin in
    let%lwt () = Lwt_io.fprintlf server_out "%s" name in
    let%lwt () = Lwt_io.printlf "I am connected to the server." in
    let%lwt response = Lwt_io.read_line server_in in
    let%lwt () = Lwt_io.printlf "Server response: %s" response in
    (* TODO: implement some sort of input loop here *)
    Lwt.return ()
  in
  Lwt_main.run (client ())
