#lang racket
;; demo.rkt: a narrated game of Go Fish and one of Simplified Uno, each played
;; by three bots that choose at random. The seeds are fixed, so the games are
;; the same every run.
;;
;;   make demo        (or: racket demo.rkt)
;;   racket demo.rkt 42    the same, with another seed

(require "runtime/main.rkt" "games/go-fish.rkt" "games/uno.rkt")

(define names '("Ana" "Bo" "Cy"))

(define (bots seed n)
  (for/list ([i (in-range n)]) (random-chooser (+ seed i))))

;; Everything is shown; what only one player would see is marked.
(define (narrate msg to)
  (if to
      (printf "  (only ~a sees: ~a)\n" (player-name to) msg)
      (displayln msg)))

;; Why the game stopped, each player's score, and the winners.
(define (report result score-name score)
  (define st (game-result-state result))
  (printf "\n== ~a after ~a turns ==\n"
          (if (eq? (game-result-reason result) 'end-condition)
              "Game over"
              "Turn limit reached")
          (game-result-turns result))
  (for ([p (in-list (game-state-players st))])
    (printf "  ~a: ~a ~a\n" (player-name p) (score st p) score-name))
  (define winners (map player-name (game-result-winners result)))
  (printf "~a\n\n"
          (if (= 1 (length winners))
              (format "~a wins." (first winners))
              (format "Shared win: ~a." (string-join winners " and ")))))

(module+ main
  (define seed
    (command-line
     #:program "demo"
     #:args ([seed-arg "7"])
     (let ([n (string->number seed-arg)])
       (unless (exact-nonnegative-integer? n)
         (raise-user-error 'demo "the seed must be a whole number, got ~a" seed-arg))
       n)))

  (printf "=== Go Fish: Ana, Bo and Cy (all bots), seed ~a ===\n" seed)
  (define go-fish-result
    (parameterize ([current-go-fish-log narrate])
      (play-go-fish 3 #:seed seed #:names names #:choosers (bots seed 3))))
  (report go-fish-result "pairs"
          (λ (st p) (quotient (length (cards-in st (zone st 'pairs p))) 2)))

  (printf "=== Simplified Uno: Ana, Bo and Cy (all bots), seed ~a ===\n" seed)
  (define uno-result
    (parameterize ([current-uno-log narrate])
      (play-uno 3 #:seed seed #:names names #:choosers (bots seed 3))))
  (report uno-result "cards left in hand"
          (λ (st p) (length (cards-in st (zone st 'hand p))))))
