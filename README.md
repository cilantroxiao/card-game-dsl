# Card Game DSL

A DSL for turn-based card games, written in Racket. Games are defined with
`define-deck` and `define-game`; the runtime runs them with pluggable choosers
(human, scripted, random bots). See `design-docs/spec.md` for the language.

## Usage

Build everything and run the tests:

    make          # compile
    make test     # run the test suite

Play a game in the terminal, against random bots:

    racket play.rkt <game> [players] [seed]
    racket play.rkt uno 3
    racket play.rkt go-fish 4 42

- `game` is one of `go-fish`, `uno`. An unknown name lists the available games.
- `players` defaults to 3 and must be within the game's allowed range.
- `seed` defaults to a random one. It is printed at the start, together with
  the command that replays the same game (same shuffle, same bot choices).

You are seat 0 ("You"); the other seats are bots. On your turn you pick an
option by number. You see everything the table sees, plus your own hand and
the cards you draw. Ctrl-D quits.

`racket play-go-fish.rkt [seed]` (or `make play-go-fish`) is a shortcut for
`racket play.rkt go-fish 3 [seed]`.

Watch bots play one game of each:

    make demo                # seed 7
    racket demo.rkt 42       # another seed

## Layout

- `runtime/`: the runtime and the `define-deck` / `define-game` macros
- `games/`: Go Fish and Simplified Uno
- `tests/`: unit, property and random-bot tests
- `play.rkt`, `play-go-fish.rkt`, `demo.rkt`: the programs above

To add a game to `play.rkt` and the demo, require its file in `play.rkt` and
add one line to the `games` table.
