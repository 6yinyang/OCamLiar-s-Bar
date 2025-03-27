# Liar's Bar: cs3110 final project

Net IDs
- st2255 Sixinyang (Tom) Tian
- ay367 Andrew Yuen
- yj539 Younha Jeong
- is435 Ishan Sinha

Basic setup (tested on local machine, will test with Younha later)
1. compile server
> ocamlc -o server_exec unix.cma server/server.ml
2. compile client
> ocamlc -o client_exec unix.cma client/client.ml
3. run server
> ./server_exec
4. run client (in a different terminal)
> ./client_exec -ip 127.0.0.1
5. have fun or something (only able to send/receive texts)

Troubleshooting
- if accidentally did something to terminal running the server and cannot kill it with "quit" on client terminal, just close the server terminal