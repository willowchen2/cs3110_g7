# Installing and running CamlChefs

CamlChefs is a multiplayer terminal cooking game. One person runs a server,
and up to three more players connect from other terminals. These instructions
take you from a fresh clone to playing a round.

## Supported systems

- **Operating systems:** macOS and Linux. On Windows, use WSL (Ubuntu); native
  Windows terminals are not supported, because joining uses `stty` and `nc`.
- **OCaml:** 5.3.0 (the commands below install it in a new OPAM switch).
- **Dune:** 3.24 or newer.
- **Tested setup:** macOS 15.1 on MacBookAir, MacBook Pro m5, and Windows 11

## 1. Install system tools

You need `git`, `opam`, and `nc` (netcat). `stty` is already part of macOS and
Linux.

**macOS** (with [Homebrew](https://brew.sh)):

```
brew install git opam
```

`nc` is already installed on macOS.

**Ubuntu / Debian / WSL:**

```
sudo apt update
sudo apt install git opam netcat-openbsd bubblewrap build-essential
```

If you have never used OPAM before, initialize it once:

```
opam init --bare -y
```

## 2. Get the code

Clone the repository (or unzip the submitted ZIP) and move into the project
folder. **Run every remaining command from this folder**, the one that
contains `dune-project`.

```
git clone https://github.com/willowchen2/cs3110_g7.git
cd cs3110_g7
```

## 3. Create a fresh OPAM switch and install packages

```
opam switch create camlchefs ocaml-base-compiler.5.3.0
eval $(opam env --switch=camlchefs)
opam install -y "dune>=3.24" lwt lwt_ppx ounit2
```

- `lwt` and `lwt_ppx` run the networked server; `ounit2` runs the tests.
- In every new terminal you open, run `eval $(opam env --switch=camlchefs)`
  first so it uses this switch. Check with `ocaml -version` (should print
  5.3.0).

## 4. Build and run the tests

No data files, assets, accounts, or external services are needed.

```
dune build
dune test
```

`dune build` should finish with no output. `dune test` runs the Order,
Player, Station, and Game test suites and prints a summary for each, ending
in `OK`.

## 5. Try it: play one round on one computer

You need **four terminal windows**, all in the project folder, because the
round starts once all four roles are taken.

**Terminal 1 (server and first player):**

```
dune exec bin/main.exe
```

**Terminals 2, 3, and 4 (the other players):** in each one, run:

```
stty -icanon min 1 -echo; nc 127.0.0.1 5000; stty sane
```
To join from another computer, replace `127.0.0.1` with the server computer's
IP address. Both computers must be on the same network.

**What should happen:**

- Until all four players have joined, key presses show "Waiting for all 4
  players...". Once the fourth player joins, the 3-minute timer at the top
  starts counting down, and more ingredients appear as time goes on.
- In any window, **W/A/S/D** moves that player one tile, and every window
  shows the move. Players can't walk through walls, stations, each other, or
  ingredients.
- **Try a job as the Lettucer (terminal 1):** walk to the tile directly
  *below* the raw lettuce 🥗 and press `e`. The lettuce moves to the lettuce
  station 🔪 at the top left. Walk to the tile directly below that station and
  press `e` five times. A chopped lettuce 🥬 appears on the floor.
- The Tomatoer (🪓 station) and Griller (🔥 station) work the same way with
  tomatoes and patties.
- **Assembler:** pick up a chopped lettuce, chopped tomato, cooked patty 🍖,
  and bun the same way (stand below each and press `e`). Each fills one of the
  four 🥣 assembly sections. Then stand below any section and press `e` five
  times to make a burger, which adds 1 to the burger count at the top.
- When the timer reaches 0, every window shows the game-over screen with the
  final number of burgers.

To leave, press Ctrl+C in a player window, or `q` in the server window.

## Troubleshooting

- **`Unix.EADDRINUSE` when starting the server (macOS):** port 5000 is used by
  AirPlay Receiver. Turn it off in System Settings → General → AirDrop &
  Handoff → AirPlay Receiver, or make sure no other copy of the server is
  still running.
- **A player window stops showing what you type after leaving:** type
  `stty sane` and press Enter to reset the terminal.
- **The map looks broken or the walls are shifted:** the window is too narrow.
  Make it at least 70 columns wide, or zoom out, before joining.
- **`Unbound module Lwt_io` or a missing-library error:** the terminal isn't
  using the switch. Run `eval $(opam env --switch=camlchefs)` and build again.
- **Playing on separate computers:** replace `127.0.0.1` with the server
  computer's IP address. All computers must be on the same network, and some
  campus or public Wi-Fi blocks device-to-device connections.