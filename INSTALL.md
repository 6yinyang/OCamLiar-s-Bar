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
1. build the project
> dune build
2. run server
> dune exec server/server.exe
3. run client
> dune exec client/client.exe