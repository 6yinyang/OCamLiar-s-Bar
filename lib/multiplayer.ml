(* WIP rebuild of networking using recently learned Lwt module, currently just
   copied lab code *)

let count = ref 0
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

let client_handler client_socket_address (client_in, client_out) =
  let%lwt () =
    Lwt_io.printlf "I got a connection from %s"
      (string_of_sockaddr client_socket_address)
  in
  count := !count + 1;
  let my_num = !count in
  let%lwt () =
    Lwt_io.fprintlf client_out "You are connection number %d" my_num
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
    let%lwt () = Lwt_io.printlf "I am connected to the server." in
    let%lwt num = Lwt_io.read_line server_in in
    let%lwt () = Lwt_io.printlf "Server response: %s" num in
    Lwt.return ()
  in
  Lwt_main.run (client ())

(* extraneous lab code -- let _ = let print_usage () = Printf.printf "Usage: %s
   <server | client>\n" Sys.argv.(0) in if Array.length Sys.argv < 2 then
   print_usage () else match Sys.argv.(1) with | "server" -> run_server () |
   "client" -> run_client () | _ -> print_usage () *)
