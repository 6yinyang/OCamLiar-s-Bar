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
- `server [ip]` default `ip` is the local machine's outbound IPv4
- `game_demo [player_count]` default `player_count` is `4`

Current Prototype Start Game Command:
- Start the game with 4 players
> dune exec bin/main.exe game_demo

Server Set Up:
- Start the server on local device
> dune exec bin/main.exe server

Client Set Up:
- Start the client on local device and connect to server at `<ip>`
> dune exec bin/main.exe client `<ip>`