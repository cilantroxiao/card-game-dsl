#lang racket
;; demo.rkt: one narrated game of every game in play.rkt's table, each played
;; by bots that choose at random (3, or as many as the game allows). The seed is fixed, so the games are
;; the same every run.
;;
;;   make demo        (or: racket demo.rkt)
;;   racket demo.rkt 42    the same, with another seed

(require "runtime/main.rkt" "play.rkt")

(module+ main
  (define seed
    (command-line
     #:program "demo"
     #:args ([seed-arg "7"])
     (let ([n (string->number seed-arg)])
       (unless (exact-nonnegative-integer? n)
         (raise-user-error 'demo "the seed must be a whole number, got ~a" seed-arg))
       n)))

  (for ([entry (in-list games)])
    (match-define (list name g log) entry)
    (define n (default-players g))
    (define names (take '("Ana" "Bo" "Cy") n))
    (printf "=== ~a: ~a (all bots), seed ~a ===\n" name (string-join names ", ") seed)
    (report (parameterize ([log (narrator #f)])
              (play-game g n #:seed seed #:names names #:choosers (bots seed n))))
    (newline)))
