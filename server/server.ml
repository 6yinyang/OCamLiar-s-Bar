open Unix

let () =
  (* arbitrary funny port *)
  let port = 6969 in
  let server_socket = socket PF_INET SOCK_STREAM 0 in
  setsockopt server_socket SO_REUSEADDR true;
  bind server_socket (ADDR_INET (inet_addr_any, port));
  listen server_socket 4;

  Printf.printf "server started with port:%d\n" port;
  Printf.printf "local ip addresses:\n";

  let host_entry = gethostbyname (gethostname ()) in
  Array.iter
    (fun address ->
      let ip = string_of_inet_addr address in
      Printf.printf " - %s\n" ip)
    host_entry.h_addr_list;

  let handle_client client_socket client_addr =
    match client_addr with
    | ADDR_INET (addr, client_port) ->
        Printf.printf "client connected from %s:%d\n" (string_of_inet_addr addr)
          client_port;
        flush Stdlib.stdout;

        (* fixed size byte buffer *)
        let buffer = Bytes.create 1024 in

        (* communication loop *)
        let rec comm_loop () =
          Printf.printf "waiting for client data...\n";
          flush Stdlib.stdout;

          let bytes_read = recv client_socket buffer 0 1024 [] in

          if bytes_read > 0 then begin
            let message = Bytes.sub_string buffer 0 bytes_read in
            Printf.printf "received: %s\n" message;

            let response = "server got message: " ^ message in
            let _ =
              send_substring client_socket response 0 (String.length response)
                []
            in

            if message <> "quit" then comm_loop ()
            else Printf.printf "closing connection...\n"
          end
          else begin
            Printf.printf "client disconnected\n";
            close client_socket
          end
        in

        (try comm_loop ()
         with Unix_error (err, _, _) ->
           Printf.printf "socket error: %s\n" (error_message err);
           close client_socket);

        Printf.printf "connection closed\n"
    | _ ->
        Printf.printf "client address format error\n";
        close client_socket
  in

  let rec accept_connections () =
    Printf.printf "waiting for client connection...\n";
    flush Stdlib.stdout;

    let client_socket, client_addr = accept server_socket in
    match fork () with
    | 0 ->
        close server_socket;
        handle_client client_socket client_addr
    | _ ->
        close client_socket;
        accept_connections ()
  in

  (* Start accepting connections *)
  try accept_connections ()
  with e ->
    Printf.printf "Server error: %s\n" (Printexc.to_string e);
    close server_socket
