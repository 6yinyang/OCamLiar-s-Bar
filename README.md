# Liar's Bar: cs3110 final project

### Net IDs
- st2255 Sixinyang (Tom) Tian
- ay367 Andrew Yuen
- yj539 Younha Jeong
- is435 Ishan Sinha

---

## How to Play
1. Set up the server and clients according to `INSTALL.md`
2. The host (first player to connect to server) types `start` to start the game once >2 players have joined
3. A table card is set and a deck is distributed, each player has 5 cards.
4. Players take turns placing down cards that are hidden from other players, claiming that it matches the table card.
5. The player after the one who has just placed cards can either accuse the previous player of lying or continue on and place their own cards. If a player has no cards left or is not alive, their turn is skipped.
6. When a player accuses, if the accuser is right, the accused must play Russian roulette, if the accused is right, the accuser must play Roussian roulette. The round also resets, a new table card is selected, and a new deck is distributed.
7. When everyone runs out of cards or there is no one with cards left to accuse, the round resets (same reset process as above).
8. When only one player remains, that player is the winner.