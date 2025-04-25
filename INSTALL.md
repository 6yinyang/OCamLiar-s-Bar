Dependencies
Ounit2

Prerequisites:
- OCaml
- Dune
- OUnit2
- Lwt

To install:

On Ubuntu 
sudo apt-get update
opam install ounit2
opam install lwt_ppx

On MacOS
brew install ocaml opam

To build the project:
dune build

To run:

Arguments (after bin/main.exe):
- `<>` indicates a required argument and `[]` indicates an optional argument
- `client <ip>`
- `server [ip]`
- `game_demo [player_count]`

Current Prototype Start Game Command:
- Start the game with 4 players
> dune exec bin/main.exe game_demo 4

Server & Client Set Up (Rewrite in progress)