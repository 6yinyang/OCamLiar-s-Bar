Dependencies:
Ounit2

To install:

On Ubuntu/WSL
sudo apt-get update
opam install ounit2

On MacOS
brew install ocaml opam

To build the project:
dune build

To run:

Server Set Up \[WIP\]
1. build the project
> dune build
2. run server
> dune exec server/server.exe
3. run client
> dune exec client/client.exe

Deprecated
1. compile server
> ocamlc -o server_exec unix.cma server/server.ml
2. compile client
> ocamlc -o client_exec unix.cma client/client.ml
3. run server
> ./server_exec
4. run client (in a different terminal)
> ./client_exec -ip \[ip\]

Current Prototype Start Game Command:
- Start the game with 4 players
> dune exec bin/main.exe -- 4