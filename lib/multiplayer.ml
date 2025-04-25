(* WIP rebuild of networking using recently learned Lwt module *)

type c =
  | Some of Lwt_io.output_channel * string
  | None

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
let clients = Array.make 4 None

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

(** Helper function to find an empty index ([None]) in the [clients] array *)
let rec find_empty_spot ?(index = 0) () =
  if index >= 4 then failwith "Server full"
  else
    match clients.(index) with
    | Some (_, _) -> find_empty_spot ~index:(index + 1) ()
    | None -> index

(** Helper function to count how many clients/players are connected *)
let rec count_players ?(index = 0) ?(count = 0) () =
  if index >= 4 then count
  else
    match clients.(index) with
    | Some (_, _) -> count_players ~index:(index + 1) ~count:(count + 1) ()
    | None -> count_players ~index:(index + 1) ~count ()

let client_handler client_socket_address (client_in, client_out) =
  (* stretch TODO: clear out dead connections *)
  let client_addr = string_of_sockaddr client_socket_address in
  let%lwt name = Lwt_io.read_line client_in in
  let spot = try find_empty_spot () with Failure e -> failwith e in
  clients.(spot) <- Some (client_out, name);
  let%lwt () =
    Lwt_io.printlf
      "I got a connection from %s with name %s\n\
       There are currently %d player(s) connected."
      client_addr name (count_players ())
  in
  let%lwt () =
    Lwt_io.fprintlf client_out "You are player %d with name: \"%s\"" (spot + 1)
      name
  in
  let%lwt () = Lwt_io.flush client_out in
  Lwt.return ()

let run_server ip =
  let server () =
    let%lwt () =
      Lwt_io.printlf "I am the server running on %s:%d" ip server_port
    in
    let%lwt running_server =
      Lwt_io.establish_server_with_client_address
        (Unix.ADDR_INET (Unix.inet_addr_of_string ip, server_port))
        client_handler
    in
    fst (Lwt.wait ())
  in
  Lwt_main.run (server ())

let run_client ip =
  let client () =
    let%lwt () = Lwt_io.printlf "I am a client." in
    let%lwt server_in, server_out =
      Lwt_io.open_connection
        (Unix.ADDR_INET (Unix.inet_addr_of_string ip, server_port))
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
