# CamlChefs 🐪🍔
 
CS3110 Fall 26 Group Project
 
- Willow Chen, wc697
- Mylan Pham, mtp72
- Gurnoor Makkad, gm626
- Sree Vaishnavi Bachiraju, sb2763

CamlChefs is a cooperative, terminal-based kitchen game for 4 players. Each
player runs one station, and the team has to prep ingredients and assemble as
many burgers as possible before time runs out.

## How to play
 
### Roles
 
Every player picks a role (the letter in parentheses is what you type into the terminal to choose that role):
 
| Role               | Station  | Job                                    |
| ------------------ | -------- | -------------------------------------- |
| Lettucer 👩‍🌾 (`l`)  | 🔪      | Chops raw lettuce                     |
| Tomatoer 👨‍🎨 (`t`)  | 🪓      | Chops raw tomatoes                    |
| Griller 👩‍🍳 (`g`)   | 🔥      | Cooks raw patties                     |
| Assembler 🤖 (`a`) | 🥣      | Collects the parts and builds burgers |
 
The game only starts once all 4 roles are filled (the server player plus 3 clients). A round lasts 180 seconds.

### Controls
 
| Key        | Action                                        |
| ---------- | --------------------------------------------- |
| `W A S D`  | Move up / left / down / right                 |
| `E`        | Interact (pick up an item or work at station) |
| `Q`        | Quit (server window only)                     |
| `Ctrl+C`   | Leave the game (client windows)               |

### Gameplay loop
 
1. Raw ingredients (🥗 lettuce, 🍅 tomato, 🥩 patty, 🍞 bun) spawn at random
   on the kitchen floor. The longer the round goes, the faster extra
   ingredients appear.
2. **Pick up:** stand directly *below* an item you are allowed to take and
   press `E`. The item moves into your station. Lettucers take raw lettuce,
   Tomatoers raw tomatoes, Grillers raw patties, and the Assembler takes any
   finished burger part (chopped lettuce, chopped tomato, cooked patty, bun).
3. **Work:** stand on the tile directly below your station and press `E`
   5 times. The finished item drops onto a free tile on the floor.
4. **Pass it on:** the Assembler picks up the prepped items. Each one goes
   into its own section of the assembly station.
5. **Assemble:** once all four sections are filled, the Assembler stands below
   the station and presses `E` 5 times to make a burger. Each burger adds 1 to
   the score.

Items on the floor block movement, so you can't walk over them. The HUD at the
bottom of the screen shows your role, the time left, the score, and the burgers
made so far.
 
If a player disconnects mid-game, the game pauses until someone takes their
role again.

## Running the game

### Requirements
 
- OCaml with [dune](https://dune.build)
- The `lwt` and `lwt_ppx` libraries

### Start the server

From the project root:

```
dune build
dune exec bin/main.exe
```

Choose a role for the server's player (`l`, `t`, `g` or `a`) and press Enter.
When you see `Listening. Press q to stop.`, players can join. Pressing `q` in the server window shuts the server down.

> **Mac users:** if the server crashes with `Unix.EADDRINUSE`, port 5000 is
> being used by AirPlay Receiver. Turn it off in System Settings → General →
> AirDrop & Handoff → AirPlay Receiver.

### Join as a player

Open a new terminal for each player and run:

```
stty -icanon min 1 -echo; nc 127.0.0.1 5000; stty sane
```

This makes each keypress go to the server right away, without pressing Enter.
Type a role letter from the list and press Enter (what you type won't be
shown). Then move with W/A/S/D. Press Ctrl+C to leave.

To join from another computer, replace `127.0.0.1` with the server computer's
IP address. Both computers must be on the same network.

## Project layout
 
| File              | Purpose                                                          |
| ----------------- | ---------------------------------------------------------------- |
| `bin/main.ml`     | Server and client entry point (Lwt networking, role selection)   |
| `display.ml(i)`   | Kitchen map, station lookup, terminal rendering, raw-mode input  |
| `game.ml(i)`      | Shared round state: players, floor items, stations, score, timer |
| `order.ml(i)`     | Ingredients, prep states, items, and the burger recipe           |
| `player.ml(i)`    | Player roles, positions, and movement                            |
| `station.ml(i)`   | A single workstation: its slot and press count                   |
