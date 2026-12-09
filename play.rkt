#lang racket
;; Play any game in the terminal: you against random bots.
;;
;;   racket play.rkt <game> [players] [seed]
;;   racket play.rkt uno 3
;;   racket play.rkt go-fish 4 42
;;
;; Players defaults to 3 (or the nearest number the game allows). The seed defaults to a random one and is printed at
;; the start, so the same deal (and the same bot choices) can be played again.
;; Seat 0 is you; the other seats are bots. Ctrl-D quits.
;;
;; demo.rkt and play-go-fish.rkt use the pieces below too.

(require "runtime/main.rkt" "games/go-fish.rkt" "games/uno.rkt" "games/draw-race.rkt")

(provide games default-players narrator report bots play-main)

;; name, game, and the parameter the game reports what happens through.
;; Adding a game is one line here (plus requiring its file above). A game
;; with no log gets a parameter that ignores messages.
(define games
  (list (list "go-fish" go-fish-game current-go-fish-log)
        (list "uno" simplified-uno current-uno-log)
        (list "draw-race" draw-race (make-parameter void))))

;; 3 players, or the nearest number the game allows
(define (default-players g)
  (define def (game-definition g))
  (max (game-def-min-players def) (min 3 (game-def-max-players def))))

(define bot-names '("Bob" "John" "Mia" "Raj" "Sue" "Tom" "Uma" "Vic" "Wen"))

(define usage
  (format "usage: racket play.rkt <game> [players] [seed]\n  games: ~a\n  e.g.   racket play.rkt uno 3\n         racket play.rkt go-fish 4 42"
          (string-join (map first games) ", ")))

;; n random bots; bot i's choices come from seed + i + 1
(define (bots seed n)
  (for/list ([i (in-range n)]) (random-chooser (+ seed i 1))))

;; A game log printer. viewer = a seat number: print what everyone sees plus
;; that player's private messages. viewer = #f: print everything, marking
;; private messages (for demos).
(define ((narrator viewer) msg to)
  (cond
    [(not to) (displayln msg)]
    [(not viewer) (printf "  (only ~a sees: ~a)\n" (player-name to) msg)]
    [(= (player-index to) viewer) (displayln msg)]))

;; How the game ended, how many cards each player holds in each of their
;; zones, and the winners.
(define (report result)
  (define st (game-result-state result))
  (define players (game-state-players st))
  (define own-zones
    (for/list ([z (in-list (game-def-zones (game-state-def st)))]
               #:when (eq? (zone-decl-scope z) 'per-player))
      (zone-decl-name z)))
  ;; counted through a view, which sees every zone's size
  (define v (make-view st (first players)))
  (define (size p z)
    (define c (view-cards v (zone-ref z (player-index p))))
    (if (hidden-zone? c) (hidden-zone-count c) (length c)))
  (printf "\n== ~a after ~a turns ==\n"
          (if (eq? (game-result-reason result) 'end-condition)
              "The game ended normally"
              "The game stopped at the turn limit")
          (game-result-turns result))
  (for ([p (in-list players)])
    (printf "  ~a: ~a\n" (player-name p)
            (string-join (for/list ([z (in-list own-zones)]) (format "~a in ~a" (size p z) z))
                         ", ")))
  (define winners (map player-name (game-result-winners result)))
  (printf "~a\n"
          (cond
            [(equal? winners '("You")) "You win!"]
            [(= 1 (length winners)) (format "~a wins." (first winners))]
            [else (format "Shared win: ~a." (string-join winners " and "))])))

(define (fail fmt . args)
  (eprintf "~a\n" (apply format fmt args))
  (exit 1))

;; argv: the command-line arguments, as a vector of strings
(define (play-main argv)
  (define args (vector->list argv))
  (when (null? args)
    (displayln usage)
    (exit 1))
  (define name (first args))
  (define entry (assoc name games))
  (unless entry
    (fail "Unknown game: ~a\nAvailable games: ~a" name (string-join (map first games) ", ")))
  (match-define (list _ g log) entry)
  (define def (game-definition g))
  (define lo (game-def-min-players def))
  (define hi (game-def-max-players def))
  (define n
    (let ([v (if (>= (length args) 2) (string->number (second args)) (default-players g))])
      (unless (and (exact-integer? v) (<= lo v hi))
        (fail "~a needs ~a to ~a players, got ~a" name lo hi
              (if (>= (length args) 2) (second args) v)))
      v))
  (define seed
    (if (>= (length args) 3)
        (let ([v (string->number (third args))])
          (unless (exact-nonnegative-integer? v)
            (fail "The seed must be a whole number, got ~a" (third args)))
          v)
        (random 1000000)))
  (when (> (length args) 3)
    (fail "Too many arguments.\n~a" usage))

  (printf "~a with ~a players, seed ~a. Replay it with: racket play.rkt ~a ~a ~a\n"
          name n seed name n seed)
  (printf "You are seat 0, against ~a (bots that choose at random). Ctrl-D quits.\n"
          (string-join (take bot-names (sub1 n)) ", "))
  (define result
    (with-handlers ([exn:card-game:bad-choice?
                     (λ (e) (printf "\nNo more input. Bye!\n") (exit 0))])
      (parameterize ([log (narrator 0)])
        (play-game g n
                   #:seed seed
                   #:names (cons "You" (take bot-names (sub1 n)))
                   #:choosers (cons (human-chooser) (bots seed (sub1 n)))))))
  (report result))

(module+ main
  (play-main (current-command-line-arguments)))
