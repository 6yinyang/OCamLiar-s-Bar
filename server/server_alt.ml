open Unix
open Lwt
open Cohttp
open Cohttp_lwt_unix

let server =
  let port = 6969 in
  let callback _conn req body =
    let uri = req |> Request.uri |> Uri.to_string in
    let meth = req |> Request.meth |> Code.string_of_method in
    let headers = req |> Request.headers |> Header.to_string in

    Printf.printf "received request: \nuri: %s\nmethod: %s\nheaders: %s" uri
      meth headers;
    flush Stdlib.stdout;

    ( body |> Cohttp_lwt.Body.to_string >|= fun body ->
      Printf.sprintf "server received body: %s" body )
    >>= fun body -> Server.respond_string ~status:`OK ~body ()
  in
  let server_run =
    Server.create
      ~mode:(`TCP (`Port port))
      (Server.make ~callback ())
      ~on_exn:(fun e ->
        Printf.printf "server error: %s\n" (Printexc.to_string e))
  in

  Printf.printf "server started on port %d\n" port;
  Printf.printf "local IP addresses:\n";
  begin
    try
      let host_entry = gethostbyname (gethostname ()) in
      Array.iter
        (fun address ->
          let ip = string_of_inet_addr address in
          Printf.printf " - %s\n" ip)
        host_entry.h_addr_list
    with _ -> Printf.printf " - failed to get iP addresses\n"
  end;

  flush Stdlib.stdout;
  server_run

let () = ignore (Lwt_main.run server)
