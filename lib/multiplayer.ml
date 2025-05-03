open Unix
open Lwt
open Lwt.Infix
open Lwt_io

type client = {
  address : Unix.sockaddr;
  username : string;
  input : input_channel;
  output : output_channel;
}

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
  | Unix.ADDR_INET (ip, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr ip) port

let broadcast_message ?exclude message =
  Lwt_list.iter_p
    (fun c ->
      if Some c.address = exclude then return_unit
      else
        Lwt.catch
          (fun () -> write_line c.output message >>= fun () -> flush c.output)
          (fun _ -> return_unit))
    !clients

let remove_client address =
  clients := List.filter (fun c -> c.address != address) !clients

(** Helper function to count how many clients/players are connected (max 4
    players) *)
let rec count_players ?(count = 0) (lst : 'a list) =
  match lst with
  | [] -> count
  | h :: t -> count_players ~count:(count + 1) t

let client_handler sock_addr (client_in, client_out) =
  let peer = string_of_sockaddr sock_addr in
  let%lwt () = printlf "Connection from %s" peer in

  (* read their chosen username, bail out on EOF *)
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
    (* client disconnected immediately *)
    return_unit
  else if List.length !clients >= 4 then
    (* too many players *)
    let%lwt () = write_line client_out "Error: server full." in
    let%lwt () = flush client_out in
    Lwt_io.printlf "Client %s closed: Server full" peer
  else
    let new_client =
      {
        address = sock_addr;
        username = name;
        input = client_in;
        output = client_out;
      }
    in
    clients := new_client :: !clients;

    try%lwt
      (* announce the join *)
      let%lwt () =
        broadcast_message (Printf.sprintf "%s joined the game" name)
      in
      let%lwt () =
        write_line client_out
          (Printf.sprintf "You are player #%d (%s)" (List.length !clients) name)
      in
      let%lwt () = flush client_out in

      let rec comm_loop () =
        let%lwt msg = Lwt_io.read_line client_in in
        let%lwt () = Lwt_io.printlf "Received message from %s: %s" peer msg in
        let%lwt () = broadcast_message (Printf.sprintf "[%s] %s" name msg) in
        let%lwt () = Lwt_io.flush client_out in
        comm_loop ()
      in
      comm_loop ()
    with
    | End_of_file ->
        let%lwt () = Lwt_io.printlf "Client %s closed with EOF" peer in
        remove_client sock_addr;
        Lwt.return ()
    | exn ->
        let%lwt () =
          Lwt_io.printlf "Client %s disconnected with: %s" peer
            (Printexc.to_string exn)
        in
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
    fst (wait ())
  in
  Lwt_main.run (serve ())

let run_client (name : string) ip ?(port = server_port) () =
  let client () =
    let%lwt () = printlf "Starting client for user '%s'." name in
    let%lwt server_in, server_out =
      try%lwt
        Lwt_io.open_connection
          (Unix.ADDR_INET (Unix.inet_addr_of_string ip, port))
      with Unix.Unix_error _ ->
        Printf.printf "Something went wrong while connecting\n%!";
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
