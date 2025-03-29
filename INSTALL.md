Dependencies
Ounit2

Prerequisites:
- OCaml
- Dune
- OUnit2

To install:

On Ubuntu 
sudo apt-get update
opam install ounit2

On MacOS
brew install ocaml opam

To build the project:
dune build

To run:

Current Prototype Start Game Command:
- Start the game with 4 players
> dune exec bin/main.exe -- 4

Server Set Up (Additional - may not fully work)
1. compile server
> ocamlc -o server_exec unix.cma server/server.ml
2. compile client
> ocamlc -o client_exec unix.cma client/client.ml
3. run server
> ./server_exec
4. run client (in a different terminal)
> ./client_exec -ip 127.0.1.1
