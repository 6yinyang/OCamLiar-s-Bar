(* WIP rebuild of networking using recently learned Lwt module, currently just
   copied lab code *)

let count = ref 0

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

let run_server () =
  let server () =
    let%lwt () = Lwt_io.printlf "I am the server." in
    let%lwt running_server =
      Lwt_io.establish_server_with_client_address
        (Unix.ADDR_INET (Unix.inet_addr_loopback, 5000))
        client_handler
    in
    fst (Lwt.wait ())
  in
  Lwt_main.run (server ())

let run_client () =
  let client () =
    let%lwt () = Lwt_io.printlf "I am a client." in
    let%lwt server_in, server_out =
      Lwt_io.open_connection (Unix.ADDR_INET (Unix.inet_addr_loopback, 5000))
    in
    let%lwt () = Lwt_io.printlf "I am connected to the server." in
    let%lwt num = Lwt_io.read_line server_in in
    let%lwt () = Lwt_io.printlf "Server response: %s" num in
    Lwt.return ()
  in
  Lwt_main.run (client ())
