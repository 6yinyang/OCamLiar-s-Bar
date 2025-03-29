open Lwt
open Cohttp
open Cohttp_lwt_unix

let receive_send_requests uri =
  let open Syntax in
  let open Stdlib in
  let rec comm_loop () =
    print_string "> ";
    flush stdout;

    let user_input = read_line () in
    if user_input = "quit" then Lwt.return_unit
    else
      let* response, body =
        Client.post
          ~body:(Cohttp_lwt.Body.of_string user_input)
          ~headers:(Header.init_with "content-type" "text")
          uri
      in
      let status = Response.status response in
      let stat_code = Code.code_of_status status in

      let* body_str = Cohttp_lwt.Body.to_string body in
      Printf.printf "server response (status %d): %s\n" stat_code body_str;

      comm_loop ()
  in
  comm_loop ()

(* let main = Client.get (Uri.of_string "https://www.reddit.com/") >>= fun
   (resp, body) -> let code = resp |> Response.status |> Code.code_of_status in
   Printf.printf "Response code: %d\n" code; Printf.printf "Headers: %s\n" (resp
   |> Response.headers |> Header.to_string); body |> Cohttp_lwt.Body.to_string
   >|= fun body -> Printf.printf "Body of length: %d\n" (String.length body);
   body *)

let () =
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

  let server_uri =
    Uri.make ~scheme:"http" ~host:!server_ip ~port:!port ~path:"/" ()
  in

  Printf.printf "connecting to server %s:%d...\n" !server_ip !port;
  flush stdout;

  try
    let check_connection =
      let open Syntax in
      Lwt_main.run
        (Lwt.catch
           (fun () ->
             let* _ = Client.head server_uri in
             Lwt.return true)
           (fun _ -> Lwt.return false))
    in

    if check_connection then begin
      Printf.printf "connected to server\n";
      Lwt_main.run (receive_send_requests server_uri)
    end
    else raise (Failure "could not connect to server")
  with
  | Failure msg -> Printf.printf "connection failed: %s\n" msg
  | Unix.Unix_error (err, _, _) ->
      Printf.printf "connection failed: %s\n" (Unix.error_message err)
  | e -> Printf.printf "error: %s\n" (Printexc.to_string e)

(* let body = Lwt_main.run main in print_endline ("Received body\n" ^ body) *)
