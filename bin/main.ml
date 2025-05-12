open Final_proj.Game
open Final_proj.Card
open Final_proj.Roulette
open Final_proj.Multiplayer
open Unix

let usage_msg =
  "Usage:\nserver <ip> <port> <num_players>\nclient <name> <ip> <port>\n"

let () =
  if Array.length Sys.argv < 2 then (
    Printf.printf "%s" usage_msg;
    exit 0)
  else
    match Sys.argv.(1) with
    | "server" -> begin
        if Array.length Sys.argv <> 5 then (
          Printf.printf "%s" usage_msg;
          exit 1);
        let ip = Sys.argv.(2) in
        let port = int_of_string Sys.argv.(3) in
        let np = int_of_string Sys.argv.(4) in
        if port <= 0 || port > 65535 || np < 2 || np > 4 then (
          Printf.printf "Bad arguments!\n%s" usage_msg;
          exit 0);
        Lwt_main.run (Final_proj.Multiplayer.run_server ip port np ())
      end
    | "client" -> begin
        if Array.length Sys.argv <> 5 then (
          Printf.printf "%s" usage_msg;
          exit 0);
        let name = Sys.argv.(2) in
        let ip = Sys.argv.(3) in
        let port = int_of_string Sys.argv.(4) in
        if port <= 0 || port > 65535 then (
          Printf.printf "Bad port!\n%s" usage_msg;
          exit 0);
        Final_proj.Multiplayer.run_client name ip port ()
      end
    | _ ->
        Printf.printf "%s" usage_msg;
        exit 0
