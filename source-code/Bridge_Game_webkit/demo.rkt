#lang racket
;; demo.rkt -- play one deal in the terminal, with no window.
;;
;; The computer bids and plays all four seats, using the same pure game
;; logic that the WebKit user interface drives. This runs on any platform:
;;     racket demo.rkt          ; a random deal
;;     racket demo.rkt 7        ; a repeatable deal from random seed 7

(require "cards.rkt" "bidding.rkt" "play.rkt" "scoring.rkt" "engine.rkt")

(define (show-hand p hand)
  (printf "  ~a (~a HCP): ~a\n"
          (~a p #:min-width 5) (hand-hcp hand) (string-join (map card->string hand))))

;; The AI bids for every seat, including South
(define (auction g)
  (if (eq? (game-phase g) 'Bidding)
      (let ([actor (current-actor g)])
        (auction (apply-bid (ai-select-bid (hand-of g actor) (game-bid-history g) actor) g)))
      g))

;; The AI plays every card, printing each completed trick
(define (play-out g)
  (cond
    [(not (eq? (game-phase g) 'Playing)) g]
    [else
     (define leader (current-actor g))
     (define g4 (for/fold ([g g]) ([_ 4]) (apply-card-play (ai-card g) g)))
     ;; The four cards just played are the ones missing from the hands
     (define played
       (for/list ([p (take (players-from leader) 4)])
         (define gone (remove* (hand-of g4 p) (hand-of g p)))
         (format "~a:~a" (string-ref (symbol->string p) 0) (card->string (car gone)))))
     (printf "  Trick ~a: ~a  won by ~a\n"
             (~a (game-tricks-played g4) #:min-width 2 #:align 'right)
             (string-join played) (game-trick-lead g4))
     (play-out g4)]))

(module+ main
  (define args (current-command-line-arguments))
  (when (> (vector-length args) 0)
    (random-seed (string->number (vector-ref args 0))))
  (define g (new-game 'North "None" 'South))
  (displayln "The deal:")
  (for ([p players]) (show-hand p (hand-of g p)))

  (define g2 (auction g))
  (printf "\nThe auction: ~a\n"
          (string-join (for/list ([e (reverse (game-bid-history g2))])
                         (format "~a ~a" (car e) (bid->string (cdr e))))
                       ", "))
  (cond
    [(eq? (game-phase g2) 'Done) (displayln "Passed out. No contract.")]
    [else
     (unless (equal? (hand-of g2 'South) (hand-of g 'South))
       (displayln "North won the contract, so the North and South hands are swapped."))
     (printf "Contract: ~a~a by ~a, ~a leads\n\n"
             (bid->string (game-contract g2))
             (case (game-doubled g2) [(1) " doubled"] [(2) " redoubled"] [else ""])
             (game-declarer g2) (game-trick-lead g2))
     (define g3 (play-out g2))
     (match-define (suit-bid level strain) (game-contract g3))
     (define declarer (game-declarer g3))
     (define won (if (= (side declarer) 0) (game-tricks-ns g3) (game-tricks-ew g3)))
     (define-values (rs score)
       (score-deal level strain won declarer (game-doubled g3) (new-rubber)))
     (printf "\nDeclarer took ~a tricks and needed ~a. Score for declarer: ~a\n"
             won (+ level 6) score)
     (printf "Rubber so far: N-S ~a below / ~a above, E-W ~a below / ~a above\n"
             (rubber-ns-below rs) (rubber-ns-above rs)
             (rubber-ew-below rs) (rubber-ew-above rs))]))
