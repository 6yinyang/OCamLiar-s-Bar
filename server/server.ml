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

  (* track players *)
  let player_id_count = ref 0 in
  let active_players = ref [] in

  (* prints host IPs *)
  let host_entry = gethostbyname (gethostname ()) in
  Array.iter
    (fun address ->
      let ip = string_of_inet_addr address in
      Printf.printf " - %s\n" ip)
    host_entry.h_addr_list;

  (* establishes a client connection *)
  let handle_client client_socket client_addr player_id =
    match client_addr with
    | ADDR_INET (addr, client_port) ->
        Printf.printf "client connected from %s:%d\n" (string_of_inet_addr addr)
          client_port;
        flush Stdlib.stdout;

        (* confirms new player, added read buffer before player input in
           client *)
        let new_player_msg =
          Printf.sprintf "player %d joined the game\n" player_id
        in
        let _ =
          send_substring client_socket new_player_msg 0
            (String.length new_player_msg)
            []
        in

        (* fixed size byte buffer *)
        let buffer = Bytes.create 1024 in

        (* communication loop between client and server *)
        let rec comm_loop () =
          Printf.printf "waiting for player %d data...\n" player_id;
          flush Stdlib.stdout;

          let bytes_read = recv client_socket buffer 0 1024 [] in

          if bytes_read > 0 then begin
            let message = Bytes.sub_string buffer 0 bytes_read in
            Printf.printf "received from player %d: %s\n" player_id message;

            let response =
              Printf.sprintf "server got message from player %d: %s" player_id
                message
            in
            let _ =
              send_substring client_socket response 0 (String.length response)
                []
            in

            if message <> "quit" then comm_loop ()
            else
              Printf.printf "closing connection with player %d from %s:%d\n"
                player_id (string_of_inet_addr addr) client_port
          end
          else begin
            Printf.printf "player %d disconnected\n" player_id;
            close client_socket
          end
        in

        (try comm_loop ()
         with Unix_error (err, _, _) ->
           Printf.printf "socket error for player %d: %s\n" player_id
             (error_message err);
           close client_socket);

        Printf.printf "connection closed for player %d\n" player_id
    | _ ->
        Printf.printf "client address format error\n";
        close client_socket
  in

  (* connects new clients *)
  let rec accept_connections () =
    Printf.printf "waiting for client connection...\n";
    flush Stdlib.stdout;

    (* assigns a player id and increments the id for the next player *)
    let player_id = !player_id_count in
    incr player_id_count;

    (* creates processes for parent (server) and children (clients) *)
    let client_socket, client_addr = accept server_socket in
    match fork () with
    | 0 ->
        close server_socket;
        handle_client client_socket client_addr player_id
    | pid ->
        active_players := (player_id, pid) :: !active_players;
        Printf.printf "assigned player id [%d] (pid: %d)\n" player_id pid;

        let rec clean_zombie_processes () =
          try
            (* awaits any child with the same group id as the calling process *)
            let pid, status = waitpid [ WNOHANG ] 0 in
            if pid > 0 then begin
              (* remove from active players list *)
              active_players :=
                List.filter
                  (fun (_, player_pid) -> player_pid <> pid)
                  !active_players;
              clean_zombie_processes ()
            end
          with Unix_error (ECHILD, _, _) -> ()
        in
        clean_zombie_processes ();

        close client_socket;
        accept_connections ()
  in

  (* start accepting connections *)
  try accept_connections ()
  with e ->
    Printf.printf "server error: %s\n" (Printexc.to_string e);
    close server_socket
