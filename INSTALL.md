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

To test the project:
dune test

To run:

Arguments (after bin/main.exe):
- `<>` indicates a required argument and `[]` indicates an optional argument
- `client <name> <ip> [port]` default `port` is 6969
- `server [ip] [port]` default `ip` is the local machine's outbound IPv4, default `port` is 6969

Server Set Up:
- Start the server on local device
> dune exec bin/main.exe server

Client Set Up:
- Start the client on local device named 'player1' and connect to server at `<ip>`
> dune exec bin/main.exe client player1 `<ip>`

Notes:
- the first client to conenct is the host, only they can type `start` to start the game
  - There must be more than 2 clients connected for the game to start
- Windows devices have aggressive firewalls which needs to be configured to allow incoming connections. MacOS devices do not, and is preferred for running the server (Windows devices can still connect).