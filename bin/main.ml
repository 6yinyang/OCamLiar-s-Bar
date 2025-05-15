open Final_proj.Game
open Final_proj.Card
open Final_proj.Roulette
open Final_proj.Multiplayer

let () =
  if Array.length Sys.argv >= 2 then
    if Sys.argv.(1) = "client" then
      if Array.length Sys.argv = 4 then
        let name = Sys.argv.(2) in
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(3)
          with Failure _ ->
            Printf.printf
              "Missing or extra argument(s). Usage: client <name> <ip> [port]\n";
            exit 1
        in
        run_client name Sys.argv.(3) ()
      else if Array.length Sys.argv = 5 then
        let name = Sys.argv.(2) in
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(3)
          with Failure _ ->
            Printf.printf "Argument 3: Invalid IP\n";
            exit 1
        in
        let port =
          try int_of_string Sys.argv.(4)
          with Failure _ ->
            Printf.printf "Argument 4: Invalid port\n";
            exit 1
        in
        if port > 65535 || port < 0 then (
          Printf.printf "Argument 4: Invalid port\n";
          exit 1)
        else run_client name Sys.argv.(3) ~port ()
      else (
        Printf.printf
          "Missing or extra argument(s). Usage: client <name> <ip> [port]\n";
        exit 1)
    else if Sys.argv.(1) = "server" then
      if Array.length Sys.argv = 2 then run_server (get_outbound_ip ()) ()
      else if Array.length Sys.argv = 3 then
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(2)
          with Failure _ ->
            Printf.printf "Argument 2: Invalid IP\n";
            exit 1
        in
        run_server Sys.argv.(2) ()
      else if Array.length Sys.argv = 4 then
        let _ =
          try Unix.inet_addr_of_string Sys.argv.(2)
          with Failure _ ->
            Printf.printf "Argument 2: Invalid IP\n";
            exit 1
        in
        let port =
          try int_of_string Sys.argv.(3)
          with Failure _ ->
            Printf.printf "Argument 3: Invalid port\n";
            exit 1
        in
        if port > 65535 || port < 0 then (
          Printf.printf "Argument 3: Invalid port\n";
          exit 1)
        else run_server Sys.argv.(2) ~port ()
      else (
        Printf.printf
          "Missing or extra argument(s). Usage: client <name> <ip> [port]\n";
        exit 1)
    else (
      Printf.printf
        "Argument 1: unknown command, try 'client <name> <ip> [port]' or \
         'server [ip] [port]' or 'game_demo [player_count]'.\n";
      exit 1)
  else
    Printf.printf
      "Usage: 'client <name> <ip> [port]' or 'server [ip] [port]' or \
       'game_demo [player_count]'.\n";
  exit 1
