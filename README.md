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

- `game` is one of `go-fish`, `uno`, `draw-race`. An unknown name lists the
  available games.
- `players` defaults to 3 (or the nearest number the game allows) and must be
  within the game's allowed range.
- `seed` defaults to a random one. It is printed at the start, together with
  the command that replays the same game (same shuffle, same bot choices).

You are seat 0 ("You"); the other seats are bots. On your turn you pick an
option by number. You see everything the table sees, plus your own hand and
the cards you draw. Ctrl-D quits.

Watch bots play one game of each:

    make demo                # seed 7
    racket demo.rkt 42       # another seed

## Layout

- `runtime/`: the runtime and the `define-deck` / `define-game` macros
- `games/`: Go Fish, Simplified Uno, and Draw Race (the example below)
- `tests/`: unit, property and random-bot tests
- `play.rkt`, `demo.rkt`: the programs above

## Writing your own game

A game is one `define-game` form. Here is the whole of
`games/draw-race.rkt`: two players take turns drawing a card until the deck
is empty, and whoever holds the most hearts wins.

```racket
#lang racket
(require "../runtime/main.rkt")
(provide draw-race)

(define-game draw-race
  (players 2 2)                  ; the fewest and the most players: exactly 2
  (deck standard52)              ; 52 cards, each with a suit and a rank
  ;; [name visibility scope]: hidden = nobody may look, owner = only the
  ;; player it belongs to; shared = one for the table, per-player = one each
  (zones [deck hidden shared]
         [hand owner per-player])
  (allowed-moves [deck -> hand]) ; the only way cards may move
  (turn-limit 52)                ; the default is 50, two short of a full deck
  ;; The rest are functions of the game state `st`. Every card starts in deck.
  (setup (st) (shuffle st (zone st 'deck)))
  ;; one turn of the current player; the loop then passes play to the next
  (turn (st) (draw st 1 (zone st 'deck) (current-player st)))
  (end-when (st) (null? (cards-in st (zone st 'deck))))  ; checked before each turn
  (winner (st)                   ; returns a list: everyone tied for the most hearts
    (define (hearts p)
      (count (where (cards-in st (zone st 'hand p))
                    (λ (c) (equal? (card-ref c 'suit) 'hearts)))))
    (define most (apply max (map hearts (game-state-players st))))
    (filter (λ (p) (= (hearts p) most)) (game-state-players st))))
```

The bodies are ordinary Racket that calls the runtime: `zone`, `cards-in`,
`shuffle`, `draw`, `move`, `choose` and the rest. You don't list which zones,
moves and card attributes the code uses: `define-game` works that out from
the bodies and checks it while compiling. A move that isn't in
`allowed-moves`, a zone that isn't declared, or a misspelled attribute such
as `'siut` is a compile error that points at the line.

To play it, require the file in `play.rkt` and add one line to the `games`
table:

```racket
(list "draw-race" draw-race (make-parameter void))
```

The third item is the game's log parameter, which `play.rkt` uses to narrate
the game. Draw Race has none, so it gets one that ignores messages; see
`games/uno.rkt` for a game that reports each turn. The new game then also
appears in `make demo`. For tests, see `tests/draw-race-test.rkt`.
