open Unix

let () =
  (* local ip *)
  let server_ip = ref "127.0.0.1" in
  let port = ref 6969 in

  let spec_list =
    [
      ("-ip", Arg.Set_string server_ip, "server ip (default: 127.0.0.1)");
      ("-port", Arg.Set_int port, "server port (default: 6969)");
    ]
  in

  Arg.parse spec_list
    (fun _ -> ())
    "command: client [-ip address] [-port number]";

  let client_socket = socket PF_INET SOCK_STREAM 0 in

  (* Connect to the server *)
  Printf.printf "connecting to server at %s:%d...\n" !server_ip !port;
  flush Stdlib.stdout;

  try
    connect client_socket (ADDR_INET (inet_addr_of_string !server_ip, !port));
    Printf.printf "connected to server\n";

    (* fixed size byte buffer *)
    let buffer = Bytes.create 1024 in

    (* initial server acknowledgment of client/player connection *)
    let init_bytes_read = recv client_socket buffer 0 1024 [] in
    if init_bytes_read > 0 then begin
      let response = Bytes.sub_string buffer 0 init_bytes_read in
      Printf.printf "initial server response: %s\n" response
    end;

    (* communication loop *)
    let rec comm_loop () =
      (* start listening for user input *)
      Printf.printf "> ";
      flush Stdlib.stdout;

      let user_input = read_line () in

      let _ =
        send_substring client_socket user_input 0 (String.length user_input) []
      in

      let bytes_read = recv client_socket buffer 0 1024 [] in

      (* server response *)
      if bytes_read > 0 then begin
        let response = Bytes.sub_string buffer 0 bytes_read in
        Printf.printf "server response: %s\n" response;

        if user_input <> "quit" then comm_loop ()
        else Printf.printf "closing connection with %s:%d\n" !server_ip !port
      end
      else begin
        Printf.printf "server disconnected\n"
      end
    in

    (try comm_loop () with
    | Unix_error (err, _, _) ->
        Printf.printf "socket error: %s\n" (error_message err)
    | End_of_file -> Printf.printf "server connection lost\n");

    close client_socket;
    Printf.printf "connection closed\n"
  with
  | Unix_error (err, _, _) ->
      Printf.printf "connection failed: %s\n" (error_message err);
      close client_socket
  | e ->
      Printf.printf "error: %s\n" (Printexc.to_string e);
      close client_socket
