# Rubber Bridge with Heuristic AI and a Native WebKit UI

## Why contract bridge is an interesting AI problem

Board games like chess and Go have perfect information: both players see the whole board. Contract bridge does not. Each of the four players (North, East, South, and West) holds 13 hidden cards from a standard 52-card deck, and the two opposite seats form a partnership (North-South against East-West). Every decision happens under uncertainty.

Bridge also splits each deal into two distinct games:

1. **The auction (bidding).** Starting with the dealer and moving clockwise, players call a contract (a level from 1 to 7 and a strain: Clubs, Diamonds, Hearts, Spades, or Notrump), or they pass, double an opponent's bid, or redouble a double. Each contract bid must outrank the previous one. A contract of level `L`$ commits the winning side to take `L + 6`$ tricks. Because partners cannot show each other their cards, they rely on a shared language of *bidding conventions* to describe hand strength and suit lengths.
2. **Card play (trick taking).** The player to the left of the *declarer* (the first player on the winning side to name the final strain) makes the opening lead. After that lead, the declarer's partner (*dummy*) lays all 13 cards face up on the table, and the declarer plays both hands. Players must follow the led suit if they can. A trump card beats any non-trump card; otherwise the highest card of the led suit wins the trick and leads to the next one.

In **rubber bridge**, deals accumulate into games and rubbers. Only *contract tricks* count **below the line** toward game (100 points). Overtricks, slam bonuses, doubled-contract bonuses, and undertrick penalties go **above the line**. Once either side reaches 100 points below the line, that side wins a game, becomes *vulnerable* (raising both bonuses and penalties), and both sides reset their below-the-line counters to zero. The first side to win two games completes the rubber and earns a bonus of 700 points (if the opponents won zero games) or 500 points (if the opponents won one game).

Building a bridge program in Racket demonstrates two engineering ideas that carry over to larger AI systems:

- **Heuristic domain modeling.** Before reaching for Monte Carlo tree search or neural networks, a small set of clean, deterministic rules can play legal, recognizable Standard American bridge (opening bids, responses, Stayman, Blackwood, Gerber, weak twos, preempts, and standard card play heuristics).
- **Clean separation between pure logic and UI.** All game rules and AI decisions live in pure functional Racket modules that transform immutable structs. A thin JSON API module holds the single mutable session variable. On macOS, a small Objective-C library wraps **WKWebView** and connects to Racket through **ffi/unsafe**. Because the game logic knows nothing about WebKit, the same code runs headlessly in a terminal on any operating system and plays 20 full rubbers in the test suite without opening a window.

## Architecture and data flow

The example lives in **Racket-AI-book/source-code/Bridge_Game_webkit**. The layers stack from the browser view at the top down to the pure game rules at the bottom:

```
  index.html  (felt table, card fan, bidding box, score sheet)
      |   window.webkit_racket.invoke(command, payload)  -> Promise
      v
  webkit_racket.m -> libwebkit_racket.dylib   (NSWindow + WKWebView)
      |   C callback: const char* cb(command, payload_json, userdata)
      v
  webkit.rkt      (ffi/unsafe binding, JSON in/out)
      v
  bridge-api.rkt  (session state, command handlers, JSON marshalling)
      v
  engine.rkt  bidding.rkt  play.rkt  scoring.rkt  cards.rkt   (pure game logic)
```

Before looking at the code, look at the data that crosses the boundary between Racket and JavaScript. Cards are short strings such as `"AS"` (Ace of Spades) and `"10D"` (Ten of Diamonds). Bids are `"1C"` through `"7NT"`, `"Pass"`, `"Dbl"`, or `"Rdbl"`.

The UI sends one of six commands with a JSON payload:

- `get-state` with `{}` returns the current state.
- `bid` with `{"bid": "1H"}` applies South's bid and runs the AI seats until South's next turn or the end of the auction.
- `play-card` with `{"card": "10D"}` plays a card for South (or for North when North is dummy for North-South).
- `ai-play-single` with `{}` asks the computer to play one card for the active AI seat.
- `next-deal` with `{}` deals the next hand in the rubber.
- `reset-game` with `{}` starts a fresh rubber.

Every command returns either an error object such as `{"error":"Failed to parse bid: 9Z"}` or a JSON snapshot of the whole table. Here is an abridged snapshot right after North opens `1NT` and East passes:

```json
{
  "activeActor": "South",
  "bidHistory": [
    {"beBid": "1NT", "bePlayer": "North"},
    {"beBid": "Pass", "bePlayer": "East"}
  ],
  "contract": null,
  "dealNum": 1,
  "dealer": "North",
  "legalCards": [],
  "phase": "Bidding",
  "vulnerability": "None"
}
```

Sending the full state after every action keeps the front end simple: JavaScript never duplicates bridge rules and simply renders the latest JSON object.

## Cards, hands, and evaluation: cards.rkt

The foundation module defines players, suits, ranks, cards, deck shuffling, and Standard American hand evaluation. Representing suits as integers `0..3` (Clubs, Diamonds, Hearts, Spades) and ranks as `2..14` (Ace = 14) turns suit ranking and card comparison into plain numeric comparisons.

High Card Points (HCP) follow the Milton Work count: Ace = 4, King = 3, Queen = 2, Jack = 1. A hand is *balanced* if its sorted suit lengths are `4-3-3-3`, `4-4-3-2`, or `5-3-3-2`.

```racket
#lang racket
;; cards.rkt -- players, cards, deck, and hand evaluation for contract bridge.
;;
;; Suits are the integers 0..3 (clubs, diamonds, hearts, spades) so that
;; suit order comparisons are just numeric comparisons. Ranks are 2..14
;; (14 = Ace). Players are the symbols North, East, South, West.

(provide (all-defined-out))

;; ---------------------------------------------------------------------------
;; Players
;; ---------------------------------------------------------------------------

(define players '(North East South West))

(define (partner p)
  (case p [(North) 'South] [(South) 'North] [(East) 'West] [(West) 'East]))

(define (next-player p)
  (case p [(North) 'East] [(East) 'South] [(South) 'West] [(West) 'North]))

;; Side 0 is North-South, side 1 is East-West
(define (side p) (if (memq p '(North South)) 0 1))

;; ---------------------------------------------------------------------------
;; Suits, ranks and cards
;; ---------------------------------------------------------------------------

(define CLUBS 0)
(define DIAMONDS 1)
(define HEARTS 2)
(define SPADES 3)
(define all-suits '(0 1 2 3))

(define JACK 11)
(define QUEEN 12)
(define KING 13)
(define ACE 14)

(struct card (suit rank) #:transparent)

(define (suit-letter s) (string-ref "CDHS" s))
(define (suit-name s) (vector-ref #("Clubs" "Diamonds" "Hearts" "Spades") s))

(define (rank->string r)
  (case r [(14) "A"] [(13) "K"] [(12) "Q"] [(11) "J"] [else (number->string r)]))

;; Card codes used by the UI: "AS", "10D", "7C", ...
(define (card->string c)
  (string-append (rank->string (card-rank c)) (string (suit-letter (card-suit c)))))

(define (string->card str)
  (define s (string-upcase (string-trim str)))
  (define n (string-length s))
  (and (>= n 2)
       (let ([suit (case (string-ref s (sub1 n))
                     [(#\C) CLUBS] [(#\D) DIAMONDS] [(#\H) HEARTS] [(#\S) SPADES]
                     [else #f])]
             [rank (match (substring s 0 (sub1 n))
                     ["A" ACE] ["K" KING] ["Q" QUEEN] ["J" JACK]
                     [r (let ([v (string->number r)]) (and v (<= 2 v 10) v))])])
         (and suit rank (card suit rank)))))

;; ---------------------------------------------------------------------------
;; Deck and dealing
;; ---------------------------------------------------------------------------

(define (make-deck)
  (for*/list ([s all-suits] [r (in-range 2 15)]) (card s r)))

;; Sort for display: spades first, high cards first within a suit
(define (sort-hand cards)
  (sort cards (lambda (a b)
                (or (> (card-suit a) (card-suit b))
                    (and (= (card-suit a) (card-suit b))
                         (> (card-rank a) (card-rank b)))))))

;; Deal a 52-card deck round robin. Returns an immutable hash player -> hand.
(define (deal-hands deck)
  (for/hash ([p players] [i (in-naturals)])
    (values p (sort-hand (for/list ([c deck] [j (in-naturals)] #:when (= (modulo j 4) i)) c)))))

;; ---------------------------------------------------------------------------
;; Hand evaluation
;; ---------------------------------------------------------------------------

(define (card-hcp c)
  (case (card-rank c) [(14) 4] [(13) 3] [(12) 2] [(11) 1] [else 0]))

(define (hand-hcp hand) (for/sum ([c hand]) (card-hcp c)))

(define (hand-suit-cards hand suit)
  (filter (lambda (c) (= (card-suit c) suit)) hand))

(define (suit-length suit hand) (length (hand-suit-cards hand suit)))

;; Suit lengths sorted longest first, e.g. '(5 3 3 2)
(define (hand-shape-sorted hand)
  (sort (for/list ([s all-suits]) (suit-length s hand)) >))

(define (balanced? hand)
  (and (member (hand-shape-sorted hand) '((4 3 3 3) (4 4 3 2) (5 3 3 2))) #t))

(define (hand-has-major? hand min-len)
  (or (>= (suit-length HEARTS hand) min-len)
      (>= (suit-length SPADES hand) min-len)))

;; Longest suit among SUITS; ties go to the higher-ranking suit
(define (longest-suit-of hand suits)
  (for/fold ([best #f]) ([s (sort suits >)])
    (if (or (not best) (> (suit-length s hand) (suit-length best hand))) s best)))

(define (hand-longest-suit hand) (longest-suit-of hand all-suits))

;; Number of cards ten or higher in a suit
(define (suit-honor-count hand suit)
  (count (lambda (c) (>= (card-rank c) 10)) (hand-suit-cards hand suit)))
```

A few Racket idioms keep this file compact:

- `for*/list` in `make-deck` produces the Cartesian product of suits and ranks in two lines.
- `for/hash` in `deal-hands` builds an immutable hash table mapping each player symbol to a sorted 13-card list.
- `longest-suit-of` iterates over suits sorted descending (`>`) so that when two suits tie in length, the higher-ranking suit wins.

## Auction rules and the heuristic bidder: bidding.rkt

The bidding module has two halves: the legal rules of a bridge auction and a heuristic Standard American AI bidder.

Bid histories are stored **newest first** as a list of `(cons player bid)` pairs. That choice makes inspecting the last call a constant-time `car` and checking for three consecutive passes a simple `(take bids 3)`.

### Bid representation and auction rules

```racket
#lang racket
;; bidding.rkt -- auction rules and a heuristic Standard American bidder.
;;
;; A bid is either a contract bid (suit-bid level strain) or one of the
;; symbols 'pass, 'double, 'redouble. A strain is a suit 0..3 or NT (4).
;;
;; Bid histories are lists of (cons player bid) stored NEWEST FIRST,
;; which makes "what was the last bid?" a simple car.

(require "cards.rkt")
(provide (all-defined-out))

(define NT 4)

(struct suit-bid (level strain) #:transparent)

(define (strain->string s) (if (= s NT) "NT" (string (suit-letter s))))

(define (bid->string b)
  (match b
    [(suit-bid l s) (format "~a~a" l (strain->string s))]
    ['pass "Pass"]
    ['double "Dbl"]
    ['redouble "Rdbl"]))

;; Parse user input such as "1H", "3NT", "pass", "X", "XX"
(define (string->bid raw)
  (define s (string-upcase (string-trim raw)))
  (cond
    [(member s '("PASS" "P")) 'pass]
    [(member s '("DOUBLE" "DBL" "X")) 'double]
    [(member s '("REDOUBLE" "RDBL" "XX")) 'redouble]
    [(and (>= (string-length s) 2) (char<=? #\1 (string-ref s 0) #\7))
     (define strain (string->strain (substring s 1)))
     (and strain (suit-bid (- (char->integer (string-ref s 0)) 48) strain))]
    [else #f]))

(define (string->strain s)
  (cond [(member s '("C" "CLUBS")) CLUBS]
        [(member s '("D" "DIAMONDS")) DIAMONDS]
        [(member s '("H" "HEARTS")) HEARTS]
        [(member s '("S" "SPADES")) SPADES]
        [(member s '("N" "NT" "NOTRUMP" "NO TRUMP")) NT]
        [else #f]))

;; ---------------------------------------------------------------------------
;; Auction rules
;; ---------------------------------------------------------------------------

;; 1C = 0, 1D = 1, ..., 7NT = 34
(define (bid-index b) (+ (* 5 (sub1 (suit-bid-level b))) (suit-bid-strain b)))

(define (bid-higher? b1 b2)
  (and (suit-bid? b1) (suit-bid? b2) (> (bid-index b1) (bid-index b2))))

(define (last-suit-bid history)
  (for/first ([e history] #:when (suit-bid? (cdr e))) (cdr e)))

(define (passed-out? history)
  (and (= (length history) 4) (andmap (lambda (e) (eq? (cdr e) 'pass)) history)))

;; Auction ends after four opening passes, or three passes following any bid
(define (bidding-complete? history)
  (define bids (map cdr history))
  (or (passed-out? history)
      (and (>= (length bids) 4)
           (equal? (take bids 3) '(pass pass pass))
           (ormap suit-bid? bids))))

;; Is a double / redouble legal for PLAYER right now?
(define (legal-call? b player history)
  (define last-call (for/first ([e history] #:unless (eq? (cdr e) 'pass)) e))
  (match b
    ['pass #t]
    [(suit-bid _ _) (let ([hi (last-suit-bid history)]) (or (not hi) (bid-higher? b hi)))]
    ['double (and last-call (suit-bid? (cdr last-call))
                  (not (= (side (car last-call)) (side player))))]
    ['redouble (and last-call (eq? (cdr last-call) 'double)
                    (not (= (side (car last-call)) (side player))))]))

;; Returns (list contract declarer doubled) or #f for a passed-out deal.
;; doubled is 0 (none), 1 (doubled) or 2 (redoubled).
(define (extract-contract history)
  (define last (for/first ([e history] #:when (suit-bid? (cdr e))) e))
  (and last
       (let* ([contract (cdr last)]
              [strain (suit-bid-strain contract)]
              [decl-side (side (car last))]
              ;; Declarer: first player of the winning side to name the strain
              [declarer (or (for/first ([e (reverse history)]
                                        #:when (and (suit-bid? (cdr e))
                                                    (= (suit-bid-strain (cdr e)) strain)
                                                    (= (side (car e)) decl-side)))
                              (car e))
                            (car last))]
              ;; The most recent double or redouble after the final contract bid wins
              [doubled (or (for/first ([e history]
                                       #:break (suit-bid? (cdr e))
                                       #:when (memq (cdr e) '(double redouble)))
                             (if (eq? (cdr e) 'double) 1 2))
                           0)])
         (list contract declarer doubled))))

;; First contract bid made by a given player, in auction order
(define (first-suit-bid-by history who)
  (for/first ([e (reverse history)] #:when (and (eq? (car e) who) (suit-bid? (cdr e))))
    (cdr e)))
```

`bid-index` maps `1C` through `7NT` onto `0..34`, so `bid-higher?` reduces to integer comparison. `extract-contract` handles two subtle rules:

1. **Declarer identification.** The declarer is not necessarily the player who made the final bid; it is the *first* player on the winning side who named that strain. Scanning `(reverse history)` finds that player directly.
2. **Doubles and redoubles.** Scanning `history` newest first with `#:break (suit-bid? (cdr e))` stops at the final contract bid and returns `2` if a redouble came last, `1` if a double came last, or `0` otherwise.

### Opening bids and responses

The AI opening rules follow textbook Standard American thresholds:

- 22+ HCP: strong artificial `2C`.
- 20-21 HCP balanced: `2NT`.
- 15-17 HCP balanced: `1NT`.
- 13-21 HCP: one of a five-card major, or the longer minor.
- Under 13 HCP with a seven-card suit holding at least two honors (Ten or higher): three-level preempt.
- 5-12 HCP with a six-card suit (Diamonds, Hearts, or Spades): weak two.

```racket
;; ---------------------------------------------------------------------------
;; AI bidding: opening bids
;; ---------------------------------------------------------------------------

(define (ai-opening-bid hand)
  (define hcp (hand-hcp hand))
  (define bal (balanced? hand))
  (define (opening-suit)
    (cond [(>= (suit-length SPADES hand) 5) SPADES]
          [(>= (suit-length HEARTS hand) 5) HEARTS]
          [(> (suit-length DIAMONDS hand) (suit-length CLUBS hand)) DIAMONDS]
          [else CLUBS]))
  (define seven-card-suits
    (for/list ([s all-suits] #:when (and (>= (suit-length s hand) 7)
                                         (>= (suit-honor-count hand s) 2)))
      s))
  (define weak-two-suits
    (for/list ([s (list DIAMONDS HEARTS SPADES)] #:when (>= (suit-length s hand) 6)) s))
  (cond
    [(>= hcp 22) (suit-bid 2 CLUBS)]
    [(and bal (<= 20 hcp 21)) (suit-bid 2 NT)]
    [(and bal (<= 15 hcp 17)) (suit-bid 1 NT)]
    [(<= 13 hcp 21) (suit-bid 1 (opening-suit))]
    [(and (< hcp 13) (pair? seven-card-suits)) (suit-bid 3 (car seven-card-suits))]
    [(and (<= 5 hcp 12) (pair? weak-two-suits)) (suit-bid 2 (car weak-two-suits))]
    [else #f]))

;; ---------------------------------------------------------------------------
;; AI bidding: responses to partner's opening bid
;; ---------------------------------------------------------------------------

(define (ai-responding-bid hand partner-bid)
  (define hcp (hand-hcp hand))
  (define (len s) (suit-length s hand))
  (match-define (suit-bid p-level p-strain) partner-bid)
  (cond
    ;; Partner opened 1NT (15-17)
    [(and (= p-strain NT) (= p-level 1))
     (cond
       [(<= hcp 7) (cond [(>= (len SPADES) 5) (suit-bid 2 SPADES)]
                         [(>= (len HEARTS) 5) (suit-bid 2 HEARTS)]
                         [(>= (len DIAMONDS) 5) (suit-bid 2 DIAMONDS)]
                         [else #f])]
       [(or (>= (len HEARTS) 4) (>= (len SPADES) 4)) (suit-bid 2 CLUBS)] ; Stayman
       [(<= hcp 9) (suit-bid 2 NT)]
       [(and (<= hcp 15) (>= (len SPADES) 6)) (suit-bid 4 SPADES)]
       [(and (<= hcp 15) (>= (len HEARTS) 6)) (suit-bid 4 HEARTS)]
       [(and (<= hcp 15) (>= (len SPADES) 5)) (suit-bid 3 SPADES)]
       [(and (<= hcp 15) (>= (len HEARTS) 5)) (suit-bid 3 HEARTS)]
       [(<= hcp 15) (suit-bid 3 NT)]
       [else (suit-bid 4 NT)])]
    ;; Partner opened 2NT (20-21)
    [(= p-strain NT)
     (cond
       [(and (<= hcp 4) (andmap (lambda (s) (< (len s) 5)) all-suits)) #f]
       [(and (>= hcp 4) (or (>= (len HEARTS) 4) (>= (len SPADES) 4))) (suit-bid 3 CLUBS)]
       [(>= hcp 5) (suit-bid 3 NT)]
       [else #f])]
    ;; Partner opened one of a major
    [(and (= p-level 1) (>= p-strain HEARTS))
     (cond
       [(<= hcp 5) #f]
       [(<= hcp 10) (cond [(>= (len p-strain) 3) (suit-bid 2 p-strain)]
                          [(and (= p-strain HEARTS) (>= (len SPADES) 4)) (suit-bid 1 SPADES)]
                          [else (suit-bid 1 NT)])]
       [(<= hcp 12) (cond [(>= (len p-strain) 3) (suit-bid 3 p-strain)]
                          [(> (hand-longest-suit hand) p-strain)
                           (suit-bid 2 (hand-longest-suit hand))]
                          [else (suit-bid 2 NT)])]
       [(>= (len p-strain) 3) (suit-bid 4 p-strain)]
       [else (suit-bid 3 NT)])]
    ;; Partner opened one of a minor
    [(= p-level 1)
     (cond
       [(< hcp 6) #f]
       [(or (>= (len HEARTS) 4) (>= (len SPADES) 4))
        (if (or (and (>= (len HEARTS) 5) (>= (len SPADES) 5)) (< (len HEARTS) 4))
            (suit-bid 1 SPADES)
            (suit-bid 1 HEARTS))]
       [(<= hcp 10) (suit-bid 1 NT)]
       [(<= hcp 12) (if (>= (len p-strain) 4) (suit-bid 3 p-strain) (suit-bid 2 NT))]
       [(<= hcp 15) (if (>= (len p-strain) 4) (suit-bid 5 p-strain) (suit-bid 3 NT))]
       [else (suit-bid 4 NT)])]
    ;; Partner opened a strong 2C
    [(= p-strain CLUBS)
     (define bal (balanced? hand))
     (cond
       [(< hcp 8) (suit-bid 2 DIAMONDS)]
       [(and (not bal) (>= (len SPADES) 5)) (suit-bid 2 SPADES)]
       [(and (not bal) (>= (len HEARTS) 5)) (suit-bid 2 HEARTS)]
       [(and (not bal) (>= (len DIAMONDS) 5)) (suit-bid 3 DIAMONDS)]
       [(and (not bal) (>= (len CLUBS) 5)) (suit-bid 3 CLUBS)]
       [else (suit-bid 2 NT)])]
    ;; Partner opened a weak two
    [(= p-level 2)
     (cond [(and (>= (len p-strain) 3) (>= hcp 14)) (suit-bid 4 p-strain)]
           [(and (>= (len p-strain) 3) (>= hcp 10)) (suit-bid 3 p-strain)]
           [else #f])]
    ;; Partner made a three-level preempt
    [(and (>= (len p-strain) 3) (>= hcp 14))
     (suit-bid (if (>= p-strain HEARTS) 4 5) p-strain)]
    [else #f]))
```

`ai-responding-bid` branches on partner's opening bid. Over `1NT`, a hand with 8+ HCP and a four-card major bids `2C` (Stayman) to look for an 8-card major fit. Over `2C`, a hand under 8 HCP makes the waiting `2D` response.

### Opener's rebid, conventions, and top-level selection

```racket
;; ---------------------------------------------------------------------------
;; AI bidding: opener's rebid, including Stayman, Blackwood and Gerber replies
;; ---------------------------------------------------------------------------

(define (count-rank hand rank) (count (lambda (c) (= (card-rank c) rank)) hand))

(define (ai-opener-rebid hand my-opening partner-response)
  (define hcp (hand-hcp hand))
  (define (len s) (suit-length s hand))
  (match-define (suit-bid my-level my-strain) my-opening)
  (match-define (suit-bid p-level p-strain) partner-response)
  (define (gerber-reply level n)
    (case n
      [(0) (suit-bid level DIAMONDS)] [(1) (suit-bid level HEARTS)]
      [(2) (suit-bid level SPADES)] [(3) (suit-bid level NT)]
      [else (suit-bid (add1 level) CLUBS)]))
  (cond
    ;; Stayman: 2C over 1NT or 3C over 2NT asks for a four-card major
    [(and (= my-strain NT) (= p-strain CLUBS) (= p-level (add1 my-level)) (<= my-level 2))
     (define lvl p-level)
     (cond [(>= (len HEARTS) 4) (suit-bid lvl HEARTS)]
           [(>= (len SPADES) 4) (suit-bid lvl SPADES)]
           [else (suit-bid lvl DIAMONDS)])]
    ;; Blackwood 4NT asks for aces, 5NT for kings (step responses)
    [(equal? partner-response (suit-bid 4 NT))
     (suit-bid 5 (modulo (count-rank hand ACE) 5))]
    [(equal? partner-response (suit-bid 5 NT))
     (suit-bid 6 (modulo (count-rank hand KING) 5))]
    ;; Gerber 4C over notrump asks for aces, 5C for kings
    [(and (equal? partner-response (suit-bid 4 CLUBS)) (= my-strain NT))
     (gerber-reply 4 (count-rank hand ACE))]
    [(equal? partner-response (suit-bid 5 CLUBS))
     (gerber-reply 5 (count-rank hand KING))]
    ;; Partner responded in notrump
    [(= p-strain NT)
     (cond [(and (< my-strain NT) (>= (len my-strain) 6)) (suit-bid (add1 p-level) my-strain)]
           [(<= hcp 15) #f]
           [(<= hcp 17) (suit-bid (add1 p-level) NT)]
           [else (suit-bid (+ 2 p-level) NT)])]
    ;; Partner raised my suit
    [(and (< my-strain NT) (= p-strain my-strain))
     (cond [(<= hcp 15) #f]
           [(and (>= hcp 19) (>= my-strain HEARTS)) (suit-bid 4 NT)] ; Blackwood
           [else (suit-bid (if (>= my-strain HEARTS) 4 5) my-strain)])]
    ;; Partner bid a new suit
    [(>= (len p-strain) 4) (suit-bid (add1 p-level) p-strain)]
    [(and (< my-strain NT) (>= (len my-strain) 6)) (suit-bid 2 my-strain)]
    [(and (<= hcp 15) (balanced? hand)) (suit-bid (if (>= p-level 2) p-level 1) NT)]
    [(and (< my-strain NT) (>= (len my-strain) 5)) (suit-bid 2 my-strain)]
    [else (suit-bid 1 NT)]))

;; ---------------------------------------------------------------------------
;; AI bidding: top level
;; ---------------------------------------------------------------------------

(define (ai-overcall hand)
  (define hcp (hand-hcp hand))
  (cond [(and (>= hcp 13) (hand-has-major? hand 5))
         (suit-bid 1 (if (>= (suit-length SPADES hand) 5) SPADES HEARTS))]
        [(and (<= 15 hcp 18) (balanced? hand)) (suit-bid 1 NT)]
        [else #f]))

;; Choose a bid for player ME. Anything that would be insufficient becomes a pass.
(define (ai-select-bid hand history me)
  (define highest (last-suit-bid history))
  (define partner-bid (first-suit-bid-by history (partner me)))
  (define my-bid (first-suit-bid-by history me))
  (define raw
    (cond [(and my-bid partner-bid) (ai-opener-rebid hand my-bid partner-bid)]
          [partner-bid (ai-responding-bid hand partner-bid)]
          [(not highest) (ai-opening-bid hand)]
          [else (ai-overcall hand)]))
  (if (and raw (or (not highest) (bid-higher? raw highest)))
      raw
      'pass))
```

`ai-opener-rebid` answers three classic conventions:

- **Stayman (`2C` over `1NT`, `3C` over `2NT`):** bids Hearts with four Hearts, Spades with four Spades, or Diamonds to deny a four-card major.
- **Blackwood (`4NT` for aces, `5NT` for kings):** replies in steps at the 5 or 6 level (`0 -> Clubs`, `1 -> Diamonds`, `2 -> Hearts`, `3 -> Spades`, `4 -> Clubs` via `modulo 5`).
- **Gerber (`4C` over notrump for aces, `5C` for kings):** replies in steps starting at Diamonds for zero.

Finally, `ai-select-bid` picks the right rule based on whether the player or partner has already bid, and converts any insufficient bid into `'pass` so the AI never makes an illegal call.

## Trick rules and heuristic card play: play.rkt

During card play, tricks are passed in **play order** (leader first). `card-score` assigns trumps `100 + rank`, cards of the led suit `50 + rank`, and off-suit cards `rank`. That single scoring function makes `trick-winner` a one-line `argmax`.

```racket
#lang racket
;; play.rkt -- trick taking rules and heuristic card play for the AI players.
;;
;; A trick is a list of cards in PLAY ORDER (leader's card first).
;; TRUMP is a suit 0..3, or #f for notrump.

(require "cards.rkt")
(provide (all-defined-out))

;; Must follow the led suit when possible
(define (legal-plays hand lead-suit)
  (define in-suit (if lead-suit (hand-suit-cards hand lead-suit) '()))
  (if (null? in-suit) hand in-suit))

(define (players-from leader)
  (list leader (next-player leader)
        (next-player (next-player leader))
        (next-player (next-player (next-player leader)))))

;; Trumps beat the led suit, which beats everything else
(define (card-score c lead-suit trump)
  (cond [(and trump (= (card-suit c) trump)) (+ 100 (card-rank c))]
        [(= (card-suit c) lead-suit) (+ 50 (card-rank c))]
        [else (card-rank c)]))

(define (best-score trick trump)
  (define lead-suit (card-suit (car trick)))
  (apply max (map (lambda (c) (card-score c lead-suit trump)) trick)))

(define (trick-winner trick leader trump)
  (if (null? trick)
      leader
      (let ([lead-suit (card-suit (car trick))])
        (cdr (argmax (lambda (pc) (card-score (car pc) lead-suit trump))
                     (map cons trick (take (players-from leader) (length trick))))))))

(define (lowest-card cards) (argmin card-rank cards))
(define (highest-card cards) (argmax card-rank cards))

(define (partner-winning? trick leader trump me)
  (and (pair? trick) (= (side (trick-winner trick leader trump)) (side me))))

;; Cards from IN-SUIT that would currently win the trick
(define (winning-cards in-suit trick trump)
  (if (null? trick)
      in-suit
      (let ([lead-suit (card-suit (car trick))]
            [to-beat (best-score trick trump)])
        (filter (lambda (c) (> (card-score c lead-suit trump) to-beat)) in-suit))))

;; Play the cheapest card that wins, otherwise the lowest card
(define (cheapest-winner in-suit trick trump)
  (define winners (winning-cards in-suit trick trump))
  (lowest-card (if (null? winners) in-suit winners)))

(define (longest-non-trump hand trump)
  (longest-suit-of hand (if trump (remove trump all-suits) all-suits)))

;; Discard the lowest card of the longest side suit
(define (best-discard cards trump)
  (define in-longest (hand-suit-cards cards (longest-non-trump cards trump)))
  (lowest-card (if (null? in-longest) cards in-longest)))

;; ---------------------------------------------------------------------------
;; Opening leads
;; ---------------------------------------------------------------------------

(define (high-to-low cards) (sort cards > #:key card-rank))

;; Top of a three card sequence headed by the jack or better (e.g. KQJ)
(define (lead-top-of-sequence hand trump)
  (for/first ([s (if trump (remove trump all-suits) all-suits)]
              #:when (match (high-to-low (hand-suit-cards hand s))
                       [(list* c1 c2 c3 _)
                        (and (>= (card-rank c1) JACK)
                             (= (card-rank c1) (add1 (card-rank c2)))
                             (= (card-rank c2) (add1 (card-rank c3))))]
                       [_ #f]))
    (car (high-to-low (hand-suit-cards hand s)))))

;; Fourth highest card of the longest side suit
(define (lead-fourth-best hand trump)
  (define cards (high-to-low (hand-suit-cards hand (longest-non-trump hand trump))))
  (and (>= (length cards) 4) (list-ref cards 3)))

;; Top card of the shortest side suit, hoping for a ruff later
(define (lead-short-suit hand trump)
  (and trump
       (let ([suits (filter (lambda (s) (positive? (suit-length s hand)))
                            (remove trump all-suits))])
         (and (pair? suits)
              (highest-card (hand-suit-cards hand (argmin (lambda (s) (suit-length s hand))
                                                          suits)))))))

(define (ai-select-lead hand trump me declarer)
  (define defending? (not (= (side me) (side declarer))))
  (define trumps (if trump (hand-suit-cards hand trump) '()))
  (cond
    [defending?
     (or (lead-top-of-sequence hand trump)
         (lead-fourth-best hand trump)
         (lead-short-suit hand trump)
         (best-discard hand trump))]
    ;; Declarer side: draw trumps when holding three or more including the queen+
    [(and (>= (length trumps) 3) (ormap (lambda (c) (>= (card-rank c) QUEEN)) trumps))
     (highest-card trumps)]
    [else
     (or (lead-top-of-sequence hand trump)
         (lead-fourth-best hand trump)
         (car hand))]))

;; ---------------------------------------------------------------------------
;; Following to a trick
;; ---------------------------------------------------------------------------

(define (ai-select-follow hand trick leader trump me)
  (define lead-suit (card-suit (car trick)))
  (define legal (legal-plays hand lead-suit))
  (define partner-wins? (partner-winning? trick leader trump me))
  (cond
    [(= (length legal) 1) (car legal)]
    [(= (card-suit (car legal)) lead-suit)
     ;; Fourth hand ducks when partner already has the trick won
     (if (and (= (length trick) 3) partner-wins?)
         (lowest-card legal)
         (cheapest-winner legal trick trump))]
    [else
     ;; Void in the led suit: ruff if partner isn't winning, else discard
     (define trumps (if trump (hand-suit-cards legal trump) '()))
     (define others (if trump (filter (lambda (c) (not (= (card-suit c) trump))) legal) legal))
     (cond [(and (not partner-wins?) (pair? trumps))
            (let ([ruffs (winning-cards trumps trick trump)])
              (if (pair? ruffs) (lowest-card ruffs) (best-discard (if (pair? others) others legal) trump)))]
           [else (best-discard (if (pair? others) others legal) trump)])]))

;; Main entry point: HAND is the player's cards, TRICK the cards played so far
(define (ai-select-card hand trick leader trump me declarer)
  (define choice
    (if (null? trick)
        (ai-select-lead hand trump me declarer)
        (ai-select-follow hand trick leader trump me)))
  (define legal (legal-plays hand (and (pair? trick) (card-suit (car trick)))))
  (if (member choice legal) choice (car legal)))
```

The play heuristics separate **leading** (`ai-select-lead`) from **following** (`ai-select-follow`):

- **Defending leads** try, in order: top of a three-card honor sequence (such as `KQJ`), fourth highest of the longest side suit, top of the shortest side suit (looking for a ruff), or a safe discard.
- **Declarer leads** draw trumps when holding three or more trumps including at least the Queen, and otherwise fall back to sequence or fourth-best leads.
- **Following suit** plays the cheapest card that currently wins the trick, except in fourth seat when partner is already winning, in which case the player ducks with the lowest card.
- **Void in the led suit** ruffs with the lowest winning trump if partner is not winning; otherwise it discards the lowest card from the longest side suit.

The final guard in `ai-select-card` checks `(member choice legal)` and falls back to `(car legal)` so a bug in a heuristic can never crash the game with an illegal card.

## Rubber bridge scoring: scoring.rkt

The `rubber` struct tracks below-the-line and above-the-line totals, games won, vulnerability, current dealer, and deals played. `score-deal` returns two values with `(values new-rubber-state score-for-declarer)`.

```racket
#lang racket
;; scoring.rkt -- rubber bridge scoring.

(require "cards.rkt" "bidding.rkt")
(provide (all-defined-out))

(struct rubber (ns-below ew-below ns-above ew-above ns-games ew-games
                ns-vul? ew-vul? dealer deals-played)
  #:transparent)

(define (new-rubber) (rubber 0 0 0 0 0 0 #f #f 'North 0))

;; Points per trick bid and made
(define (trick-value strain doubled)
  (* (if (< strain HEARTS) 20 30)
     (case doubled [(1) 2] [(2) 4] [else 1])))

(define (contract-trick-score level strain doubled)
  (+ (* level (trick-value strain doubled))
     (if (= strain NT) (case doubled [(1) 20] [(2) 40] [else 10]) 0)))

(define (undertrick-penalty down doubled vul?)
  (define doubled-penalty
    (if vul?
        (+ 200 (* 300 (sub1 down)))
        (case down [(1) 100] [(2) 300] [(3) 500] [else (+ 500 (* 300 (- down 3)))])))
  (case doubled
    [(0) (* down (if vul? 100 50))]
    [(1) doubled-penalty]
    [else (* 2 doubled-penalty)]))

;; Score one deal. Returns (values new-rubber-state score-for-declarer).
(define (score-deal level strain tricks-won declarer doubled rs)
  (define ns? (= (side declarer) 0))
  (define vul? (if ns? (rubber-ns-vul? rs) (rubber-ew-vul? rs)))
  (define overtricks (- tricks-won (+ level 6)))
  (cond
    [(>= overtricks 0)
     (define below (contract-trick-score level strain doubled))
     (define overtrick-value
       (case doubled [(0) (trick-value strain 0)] [(1) (if vul? 200 100)] [else (if vul? 400 200)]))
     (define above (+ (* overtricks overtrick-value)
                      (case doubled [(1) 50] [(2) 100] [else 0])
                      (case level [(6) (if vul? 750 500)] [(7) (if vul? 1500 1000)] [else 0])))
     (define rs1
       (if ns?
           (struct-copy rubber rs [ns-below (+ (rubber-ns-below rs) below)]
                        [ns-above (+ (rubber-ns-above rs) above)])
           (struct-copy rubber rs [ew-below (+ (rubber-ew-below rs) below)]
                        [ew-above (+ (rubber-ew-above rs) above)])))
     ;; 100 points below the line wins a game; part scores are wiped out.
     ;; Below-the-line points also count toward the rubber total, so they are
     ;; carried above the line when the game ends.
     (define game? (>= (if ns? (rubber-ns-below rs1) (rubber-ew-below rs1)) 100))
     (define rs2
       (if game?
           (struct-copy rubber rs1
                        [ns-above (+ (rubber-ns-above rs1) (rubber-ns-below rs1))]
                        [ew-above (+ (rubber-ew-above rs1) (rubber-ew-below rs1))]
                        [ns-below 0] [ew-below 0]
                        [ns-games (+ (rubber-ns-games rs1) (if ns? 1 0))]
                        [ew-games (+ (rubber-ew-games rs1) (if ns? 0 1))]
                        [ns-vul? (or ns? (rubber-ns-vul? rs1))]
                        [ew-vul? (or (not ns?) (rubber-ew-vul? rs1))])
           rs1))
     (values rs2 (+ below above))]
    [else
     (define penalty (undertrick-penalty (- overtricks) doubled vul?))
     (values (if ns?
                 (struct-copy rubber rs [ew-above (+ (rubber-ew-above rs) penalty)])
                 (struct-copy rubber rs [ns-above (+ (rubber-ns-above rs) penalty)]))
             (- penalty))]))

(define (rubber-complete? rs)
  (or (>= (rubber-ns-games rs) 2) (>= (rubber-ew-games rs) 2)))

;; Returns (values bonus winner) where winner is "N-S", "E-W" or #f
(define (rubber-bonus rs)
  (cond [(>= (rubber-ns-games rs) 2) (values (if (zero? (rubber-ew-games rs)) 700 500) "N-S")]
        [(>= (rubber-ew-games rs) 2) (values (if (zero? (rubber-ns-games rs)) 700 500) "E-W")]
        [else (values 0 #f)]))
```

Notice how `score-deal` handles winning a game: when either side reaches 100 below the line, both sides' below-the-line points are rolled into their above-the-line totals before the below-the-line counters reset to zero. That preserves every point earned toward the final rubber score while wiping out partial game progress, matching official rubber bridge scoring.

## The deal state machine: engine.rkt

The `game` struct captures the complete state of a single deal. Every transition (`apply-bid` and `apply-card-play`) returns a new `game` via `struct-copy` without mutating the old one.

```racket
#lang racket
;; engine.rkt -- the deal state machine: dealing, the auction, and card play.
;;
;; game is an immutable struct; apply-bid and apply-card-play return a new
;; game. Phases: 'Bidding -> 'Playing -> 'Scoring, or 'Done for a passed-out deal.

(require "cards.rkt" "bidding.rkt" "play.rkt")
(provide (all-defined-out))

(struct game
  (hands            ; immutable hash: player -> list of cards
   original-hands
   dealer
   vulnerability    ; "None", "NsOnly", "EwOnly" or "Both"
   human            ; the seat the person plays (always South here)
   bid-history      ; newest first: (cons player bid)
   contract         ; suit-bid or #f
   declarer
   doubled          ; 0, 1 or 2
   dummy
   current-trick    ; newest first: (cons player card)
   trick-lead       ; who led (or will lead) the current trick
   tricks-ns
   tricks-ew
   tricks-played
   trump            ; suit 0..3 or #f for notrump
   phase)
  #:transparent)

(define (new-game dealer vulnerability human [deck (shuffle (make-deck))])
  (define hands (deal-hands deck))
  (game hands hands dealer vulnerability human
        '() #f #f 0 #f '() dealer 0 0 0 #f 'Bidding))

(define (hand-of g p) (hash-ref (game-hands g) p))

;; Whose turn is it? #f once the deal is over.
(define (current-actor g)
  (case (game-phase g)
    [(Bidding) (match (game-bid-history g)
                 ['() (game-dealer g)]
                 [(cons (cons who _) _) (next-player who)])]
    [(Playing) (match (game-current-trick g)
                 ['() (game-trick-lead g)]
                 [(cons (cons who _) _) (next-player who)])]
    [else #f]))

;; Cards of the current trick in play order
(define (trick-cards g) (map cdr (reverse (game-current-trick g))))

(define (lead-suit g)
  (match (trick-cards g) ['() #f] [(cons c _) (card-suit c)]))

;; The human plays South, and also North when North is dummy for N-S
(define (human-controls? g p)
  (or (eq? p (game-human g))
      (and (eq? p (game-dummy g))
           (game-declarer g)
           (= (side (game-declarer g)) (side (game-human g))))))

(define (legal-cards-for g p) (legal-plays (hand-of g p) (lead-suit g)))

;; ---------------------------------------------------------------------------
;; Bidding
;; ---------------------------------------------------------------------------

(define (apply-bid b g)
  (define actor (current-actor g))
  (define history (cons (cons actor b) (game-bid-history g)))
  (cond
    [(not (bidding-complete? history)) (struct-copy game g [bid-history history])]
    [(extract-contract history)
     => (match-lambda
          [(list contract declarer doubled)
           ;; When partner North declares, swap the North and South hands so the
           ;; person sits in the declarer's chair and North becomes dummy.
           (define swap? (and (eq? declarer (partner (game-human g)))
                              (eq? (game-human g) 'South)))
           (define hands
             (if swap?
                 (hash-set* (game-hands g)
                            'North (hand-of g 'South)
                            'South (hand-of g 'North))
                 (game-hands g)))
           (define eff-declarer (if swap? 'South declarer))
           (define strain (suit-bid-strain contract))
           (struct-copy game g
                        [hands hands]
                        [bid-history history]
                        [contract contract]
                        [declarer eff-declarer]
                        [doubled doubled]
                        [dummy (partner eff-declarer)]
                        [trump (and (< strain NT) strain)]
                        [trick-lead (next-player eff-declarer)]
                        [phase 'Playing])])]
    [else (struct-copy game g [bid-history history] [phase 'Done])]))

;; Let the computer bid for every seat until it is the human's turn
(define (run-ai-bidding g)
  (define actor (current-actor g))
  (if (and (eq? (game-phase g) 'Bidding) (not (eq? actor (game-human g))))
      (run-ai-bidding
       (apply-bid (ai-select-bid (hand-of g actor) (game-bid-history g) actor) g))
      g))

;; ---------------------------------------------------------------------------
;; Card play
;; ---------------------------------------------------------------------------

(define (apply-card-play c g)
  (define actor (current-actor g))
  (define hands (hash-update (game-hands g) actor (lambda (h) (remove c h))))
  (define trick (cons (cons actor c) (game-current-trick g)))
  (cond
    [(< (length trick) 4)
     (struct-copy game g [hands hands] [current-trick trick])]
    [else
     (define winner (trick-winner (map cdr (reverse trick)) (game-trick-lead g) (game-trump g)))
     (define ns? (= (side winner) 0))
     (define played (add1 (game-tricks-played g)))
     (struct-copy game g
                  [hands hands]
                  [current-trick '()]
                  [trick-lead winner]
                  [tricks-ns (+ (game-tricks-ns g) (if ns? 1 0))]
                  [tricks-ew (+ (game-tricks-ew g) (if ns? 0 1))]
                  [tricks-played played]
                  [phase (if (= played 13) 'Scoring 'Playing)])]))

;; The computer's choice of card for the seat whose turn it is
(define (ai-card g)
  (define actor (current-actor g))
  (ai-select-card (hand-of g actor) (trick-cards g) (game-trick-lead g)
                  (game-trump g) actor (game-declarer g)))
```

One detail improves playability for a single human player: in `apply-bid`, when partner North wins the contract, `engine.rkt` swaps the North and South hands and sets South as declarer and North as dummy. The human player always plays the declarer's hand from the bottom of the screen and controls dummy at the top. `human-controls?` reflects this by granting control whenever the active seat is South or is North acting as dummy for North-South.

## Session state and JSON API: bridge-api.rkt

All mutable state in the entire application lives in one variable, `current`, inside `bridge-api.rkt`. Every command from the UI passes through `handle-command`, which validates the request, updates `current`, and returns a JSON-ready hash table.

```racket
#lang racket
;; bridge-api.rkt -- the commands the web UI sends, and the JSON it gets back.
;;
;; This module knows nothing about WebKit: (handle-command name payload)
;; takes a command string and a jsexpr payload and returns a jsexpr. That
;; keeps the whole game playable and testable without a window.

(require json "cards.rkt" "bidding.rkt" "play.rkt" "scoring.rkt" "engine.rkt")
(provide handle-command reset-session!)

;; ---------------------------------------------------------------------------
;; Session state (one rubber in progress)
;; ---------------------------------------------------------------------------

(struct session
  (game
   rubber
   last-trick         ; the last completed trick, as (cons player card) in play order
   rubber-tricks-ns   ; tricks won in finished deals of this rubber
   rubber-tricks-ew)
  #:transparent)

(define (vulnerability-of rs)
  (match* ((rubber-ns-vul? rs) (rubber-ew-vul? rs))
    [(#t #t) "Both"] [(#t #f) "NsOnly"] [(#f #t) "EwOnly"] [(#f #f) "None"]))

(define (deal-for rs)
  (run-ai-bidding (new-game (rubber-dealer rs) (vulnerability-of rs) 'South)))

(define (fresh-session)
  (define rs (new-rubber))
  (session (deal-for rs) rs '() 0 0))

(define current (fresh-session))

(define (reset-session!) (set! current (fresh-session)))

;; Start the next deal, banking this deal's trick counts
(define (next-deal s)
  (define g (session-game s))
  (session (deal-for (session-rubber s)) (session-rubber s) '()
           (+ (session-rubber-tricks-ns s) (game-tricks-ns g))
           (+ (session-rubber-tricks-ew s) (game-tricks-ew g))))

;; Play one card for the current actor, scoring the deal if it was the last
(define (play-and-score s c)
  (define g (session-game s))
  (define actor (current-actor g))
  (define trick (append (reverse (game-current-trick g)) (list (cons actor c))))
  (define g2 (apply-card-play c g))
  (define last-trick (if (= (length trick) 4) trick '()))
  (cond
    [(eq? (game-phase g2) 'Scoring)
     (match-define (suit-bid level strain) (game-contract g2))
     (define declarer (game-declarer g2))
     (define tricks-won (if (= (side declarer) 0) (game-tricks-ns g2) (game-tricks-ew g2)))
     (define-values (rs _score)
       (score-deal level strain tricks-won declarer (game-doubled g2) (session-rubber s)))
     (define rs2 (struct-copy rubber rs
                              [deals-played (add1 (rubber-deals-played rs))]
                              [dealer (next-player (rubber-dealer rs))]))
     (struct-copy session s [game g2] [rubber rs2] [last-trick last-trick])]
    [else (struct-copy session s [game g2] [last-trick last-trick])]))

;; ---------------------------------------------------------------------------
;; JSON marshalling (field names match the JavaScript in index.html)
;; ---------------------------------------------------------------------------

(define (sym->json x) (if x (symbol->string x) (json-null)))

(define (hands->json hands)
  (hasheq 'hlNorth (map card->string (hash-ref hands 'North))
          'hlEast (map card->string (hash-ref hands 'East))
          'hlSouth (map card->string (hash-ref hands 'South))
          'hlWest (map card->string (hash-ref hands 'West))))

(define (played->json pcs)
  (for/list ([pc pcs])
    (hasheq 'pcPlayer (symbol->string (car pc)) 'pcCard (card->string (cdr pc)))))

(define (rubber->json rs)
  (hasheq 'nsBelow (rubber-ns-below rs) 'ewBelow (rubber-ew-below rs)
          'nsAbove (rubber-ns-above rs) 'ewAbove (rubber-ew-above rs)
          'nsGames (rubber-ns-games rs) 'ewGames (rubber-ew-games rs)
          'nsVulnerable (rubber-ns-vul? rs) 'ewVulnerable (rubber-ew-vul? rs)
          'currentDealer (symbol->string (rubber-dealer rs))
          'dealsPlayed (rubber-deals-played rs)))

(define (state->json s)
  (define g (session-game s))
  (define rs (session-rubber s))
  (define actor (current-actor g))
  (define phase (game-phase g))
  (define human-turn? (and actor (eq? phase 'Playing) (human-controls? g actor)))
  (hasheq
   ;; The UI's "Done" phase means the rubber is over
   'phase (symbol->string (if (and (eq? phase 'Scoring) (rubber-complete? rs)) 'Done phase))
   'dealer (symbol->string (game-dealer g))
   'vulnerability (game-vulnerability g)
   'humanPlayer (symbol->string (game-human g))
   'activeActor (sym->json actor)
   'hands (hands->json (game-hands g))
   'originalHands (hands->json (game-original-hands g))
   'bidHistory (for/list ([e (reverse (game-bid-history g))])
                 (hasheq 'bePlayer (symbol->string (car e)) 'beBid (bid->string (cdr e))))
   'contract (if (game-contract g) (bid->string (game-contract g)) (json-null))
   'declarer (sym->json (game-declarer g))
   'doubled (game-doubled g)
   'dummy (sym->json (game-dummy g))
   ;; Dummy is shown after the opening lead, or when the human is about to play it
   'dummyVisible (and (eq? phase 'Playing)
                      (or (> (game-tricks-played g) 0)
                          (pair? (game-current-trick g))
                          human-turn?))
   'currentTrick (played->json (reverse (game-current-trick g)))
   'lastCompletedTrick (played->json (session-last-trick s))
   'trickLead (symbol->string (game-trick-lead g))
   'tricksNs (game-tricks-ns g)
   'tricksEw (game-tricks-ew g)
   'tricksPlayed (game-tricks-played g)
   'trumpSuit (if (game-trump g) (suit-name (game-trump g)) (json-null))
   'rubberState (rubber->json rs)
   'legalCards (if human-turn? (map card->string (legal-cards-for g actor)) '())
   ;; deals-played is bumped at scoring time, so don't count the finished deal twice
   'dealNum (+ (rubber-deals-played rs) (if (eq? phase 'Scoring) 0 1))
   'totalTricksNs (+ (session-rubber-tricks-ns s) (game-tricks-ns g))
   'totalTricksEw (+ (session-rubber-tricks-ew s) (game-tricks-ew g))))

(define (error-json fmt . args) (hasheq 'error (apply format fmt args)))

;; ---------------------------------------------------------------------------
;; Command handlers
;; ---------------------------------------------------------------------------

(define (do-bid payload)
  (define g (session-game current))
  (define text (and (hash? payload) (hash-ref payload 'bid #f)))
  (define b (and (string? text) (string->bid text)))
  (cond
    [(not (eq? (game-phase g) 'Bidding)) (error-json "The auction is over.")]
    [(not (eq? (current-actor g) 'South)) (error-json "It is not your turn to bid.")]
    [(not b) (error-json "Failed to parse bid: ~a" text)]
    [(not (legal-call? b 'South (game-bid-history g))) (error-json "Bid ~a is not legal." text)]
    [else
     (define g2 (run-ai-bidding (apply-bid b g)))
     (set! current
           (if (eq? (game-phase g2) 'Done)
               ;; Passed out: the deal moves to the next dealer
               (let ([rs (struct-copy rubber (session-rubber current)
                                      [dealer (next-player (rubber-dealer (session-rubber current)))])])
                 (struct-copy session current [game (deal-for rs)] [rubber rs] [last-trick '()]))
               (struct-copy session current [game g2] [last-trick '()])))
     (state->json current)]))

(define (do-play-card payload)
  (define g (session-game current))
  (define actor (current-actor g))
  (define text (and (hash? payload) (hash-ref payload 'card #f)))
  (define c (and (string? text) (string->card text)))
  (cond
    [(not (eq? (game-phase g) 'Playing)) (error-json "No card play is in progress.")]
    [(not (human-controls? g actor)) (error-json "It is ~a's turn, not yours." actor)]
    [(not (and c (member c (legal-cards-for g actor))))
     (error-json "Card ~a is not a legal play." text)]
    [else (set! current (play-and-score current c))
          (state->json current)]))

(define (do-ai-play-single)
  (define g (session-game current))
  (define actor (current-actor g))
  (cond
    [(not (eq? (game-phase g) 'Playing)) (error-json "No card play is in progress.")]
    [(human-controls? g actor) (error-json "It is your turn to play, not the computer's.")]
    [else (set! current (play-and-score current (ai-card g)))
          (state->json current)]))

(define (handle-command command payload)
  (match command
    ["get-state" (state->json current)]
    ["bid" (do-bid payload)]
    ["play-card" (do-play-card payload)]
    ["ai-play-single" (do-ai-play-single)]
    ["next-deal" (set! current (next-deal current)) (state->json current)]
    ["reset-game" (reset-session!) (state->json current)]
    [_ (error-json "Unknown command: ~a" command)]))
```

Two design choices pay off here:

- **Errors are data, not exceptions.** Invalid bids, out-of-turn plays, or unknown commands return `(hasheq 'error "...")` so the UI can show a message without crashing the event loop.
- **Passed-out deals advance automatically.** In `do-bid`, if four passes end the auction (`phase` becomes `'Done`), the handler rotates the dealer and deals a new hand immediately.

## The native macOS WebKit bridge: webkit.rkt, webkit_racket.h, and webkit_racket.m

To render the table in a native macOS window without running an HTTP server, the project compiles a small Objective-C shared library (`libwebkit_racket.dylib`) that embeds Apple's `WKWebView` inside an `NSWindow`.

### The C header: webkit_racket.h

The header defines a plain C API so Racket's `ffi/unsafe` can bind to it directly without dealing with Objective-C message dispatch.

```c
/*
 * webkit_racket.h — C API for webkit-racket
 *
 * A minimal C interface to macOS Cocoa + WKWebView, designed to be
 * called from Racket via FFI.
 *
 * Thread safety: All functions must be called from the main thread.
 */

#ifndef WEBKIT_HASKELL_H
#define WEBKIT_HASKELL_H

#ifdef __cplusplus
extern "C" {
#endif

/* Opaque handle to a webkit-racket application instance */
typedef void* wkr_app_t;

/*
 * Callback type for bridge invocations from JavaScript.
 *
 * When JS calls window.webkit_racket.invoke(command, payload),
 * this callback fires.
 *
 * The callback must return a malloc'd JSON string (the bridge will free it),
 * or NULL to indicate no response / error.
 */
typedef const char* (*wkr_bridge_callback_t)(const char* command,
                                               const char* payload,
                                               void* userdata);

/* ── Lifecycle ───────────────────────────────────────────────── */

wkr_app_t wkr_create(const char* title, int width, int height);
void wkr_run(wkr_app_t app);
void wkr_quit(wkr_app_t app);
void wkr_destroy(wkr_app_t app);

/* ── Content Loading ─────────────────────────────────────────── */

void wkr_load_html(wkr_app_t app, const char* html);
void wkr_load_url(wkr_app_t app, const char* url);
void wkr_load_file(wkr_app_t app, const char* path);

/* ── JavaScript ──────────────────────────────────────────────── */

void wkr_eval_js(wkr_app_t app, const char* js);

/* ── Bridge ──────────────────────────────────────────────────── */

void wkr_set_bridge_callback(wkr_app_t app,
                               wkr_bridge_callback_t callback,
                               void* userdata);

/* ── Window Management ───────────────────────────────────────── */

void wkr_set_title(wkr_app_t app, const char* title);
void wkr_set_size(wkr_app_t app, int width, int height);
void wkr_set_resizable(wkr_app_t app, int resizable);

#ifdef __cplusplus
}
#endif

#endif /* WEBKIT_HASKELL_H */
```

### The Objective-C implementation: webkit_racket.m

The implementation creates the Cocoa application and injects a small JavaScript helper (`window.webkit_racket.invoke`) into every page at document start. When JavaScript calls `invoke(command, payload)`, WebKit forwards the message to `WKRBridgeHandler`, which calls the registered C callback, frees the returned C string, and resolves the JavaScript `Promise` with the parsed JSON result.

```objectivec
/*
 * webkit_racket.m — Objective-C implementation of the webkit-racket C API
 *
 * Creates a macOS Cocoa application with a WKWebView, exposes a
 * JavaScript bridge (window.webkit_racket.invoke), and provides a
 * clean C API for Racket to call via FFI.
 */

#import <Cocoa/Cocoa.h>
#import <WebKit/WebKit.h>
#include <stdlib.h>
#include <string.h>
#include "webkit_racket.h"

/* ── Internal App Structure ──────────────────────────────────── */

typedef struct {
    NSWindow*             window;
    WKWebView*            webview;
    WKUserContentController* content_controller;
    wkr_bridge_callback_t bridge_callback;
    void*                 bridge_userdata;
    NSString*             pending_html;
    NSString*             pending_url;
    NSString*             pending_file;
    int                   width;
    int                   height;
    NSString*             title;
    BOOL                  running;
} wkr_app_internal;

/* ── Bridge Message Handler ──────────────────────────────────── */

@interface WKRBridgeHandler : NSObject <WKScriptMessageHandler>
@property (assign) wkr_app_internal* app;
@end

@implementation WKRBridgeHandler

- (void)userContentController:(WKUserContentController *)controller
      didReceiveScriptMessage:(WKScriptMessage *)message {
    if (![message.name isEqualToString:@"wkr_bridge"]) return;
    if (!self.app->bridge_callback) return;

    NSDictionary *body = message.body;
    if (![body isKindOfClass:[NSDictionary class]]) return;

    NSString *command = body[@"command"];
    NSString *payload = body[@"payload"];
    NSString *callbackId = body[@"callbackId"];

    if (!command) return;
    if (!payload) payload = @"{}";
    if (!callbackId) callbackId = @"0";

    const char *cmd_c = [command UTF8String];
    const char *payload_c = [payload UTF8String];

    const char *result = self.app->bridge_callback(cmd_c, payload_c,
                                                     self.app->bridge_userdata);

    /* Send the result back to JS */
    NSString *resultStr = result ? [NSString stringWithUTF8String:result]
                                : @"null";
    /* Free the malloc'd result from the callback */
    if (result) free((void*)result);

    NSString *js = [NSString stringWithFormat:
        @"window.webkit_racket._resolveCallback('%@', %@);",
        callbackId, resultStr];

    dispatch_async(dispatch_get_main_queue(), ^{
        [self.app->webview evaluateJavaScript:js completionHandler:nil];
    });
}

@end

/* ── Navigation Delegate ─────────────────────────────────────── */

@interface WKRNavigationDelegate : NSObject <WKNavigationDelegate>
@end

@implementation WKRNavigationDelegate

- (void)webView:(WKWebView *)webView
    didFinishNavigation:(WKNavigation *)navigation {
    /* Page loaded successfully */
}

- (void)webView:(WKWebView *)webView
    didFailNavigation:(WKNavigation *)navigation
            withError:(NSError *)error {
    NSLog(@"webkit-racket: navigation failed: %@", error.localizedDescription);
}

@end

/* ── App Delegate ────────────────────────────────────────────── */

@interface WKRAppDelegate : NSObject <NSApplicationDelegate>
@property (assign) wkr_app_internal* app;
@end

@implementation WKRAppDelegate

- (void)applicationDidFinishLaunching:(NSNotification *)notification {
    [self.app->window makeKeyAndOrderFront:nil];
    [NSApp activateIgnoringOtherApps:YES];

    /* Load any pending content */
    if (self.app->pending_html) {
        [self.app->webview loadHTMLString:self.app->pending_html
                                  baseURL:nil];
        self.app->pending_html = nil;
    } else if (self.app->pending_url) {
        NSURL *url = [NSURL URLWithString:self.app->pending_url];
        NSURLRequest *req = [NSURLRequest requestWithURL:url];
        [self.app->webview loadRequest:req];
        self.app->pending_url = nil;
    } else if (self.app->pending_file) {
        NSURL *fileURL = [NSURL fileURLWithPath:self.app->pending_file];
        [self.app->webview loadFileURL:fileURL
               allowingReadAccessToURL:[fileURL URLByDeletingLastPathComponent]];
        self.app->pending_file = nil;
    }
}

- (BOOL)applicationShouldTerminateAfterLastWindowClosed:(NSApplication *)sender {
    return YES;
}

@end

/* ── C API Implementation ────────────────────────────────────── */

/* Bridge JS injected into every page */
static NSString* bridge_js_source(void) {
    return @"\
window.webkit_racket = {\n\
    _callbackId: 0,\n\
    _callbacks: {},\n\
    invoke: function(command, payload) {\n\
        return new Promise(function(resolve, reject) {\n\
            var id = String(++window.webkit_racket._callbackId);\n\
            window.webkit_racket._callbacks[id] = { resolve: resolve, reject: reject };\n\
            var msg = {\n\
                command: command,\n\
                payload: JSON.stringify(payload || {}),\n\
                callbackId: id\n\
            };\n\
            window.webkit.messageHandlers.wkr_bridge.postMessage(msg);\n\
        });\n\
    },\n\
    _resolveCallback: function(id, result) {\n\
        var cb = window.webkit_racket._callbacks[id];\n\
        if (cb) {\n\
            cb.resolve(result);\n\
            delete window.webkit_racket._callbacks[id];\n\
        }\n\
    }\n\
};\n";
}

wkr_app_t wkr_create(const char* title, int width, int height) {
    wkr_app_internal *app = calloc(1, sizeof(wkr_app_internal));
    if (!app) return NULL;

    app->width = width;
    app->height = height;
    app->title = title ? [NSString stringWithUTF8String:title]
                       : @"webkit-racket";

    /* Set up the user content controller with bridge script */
    app->content_controller = [[WKUserContentController alloc] init];

    WKUserScript *bridgeScript = [[WKUserScript alloc]
        initWithSource:bridge_js_source()
         injectionTime:WKUserScriptInjectionTimeAtDocumentStart
      forMainFrameOnly:YES];
    [app->content_controller addUserScript:bridgeScript];

    /* Register the message handler */
    WKRBridgeHandler *handler = [[WKRBridgeHandler alloc] init];
    handler.app = app;
    [app->content_controller addScriptMessageHandler:handler
                                                name:@"wkr_bridge"];

    /* WebView configuration */
    WKWebViewConfiguration *config = [[WKWebViewConfiguration alloc] init];
    config.userContentController = app->content_controller;

    /* Allow developer extras (Web Inspector) in debug builds */
#ifdef DEBUG
    [config.preferences setValue:@YES forKey:@"developerExtrasEnabled"];
#endif

    /* Create the WebView */
    NSRect frame = NSMakeRect(0, 0, width, height);
    app->webview = [[WKWebView alloc] initWithFrame:frame
                                       configuration:config];
    app->webview.autoresizingMask = NSViewWidthSizable | NSViewHeightSizable;

    /* Navigation delegate */
    WKRNavigationDelegate *navDelegate = [[WKRNavigationDelegate alloc] init];
    app->webview.navigationDelegate = navDelegate;

    /* Create the window */
    NSUInteger styleMask = NSWindowStyleMaskTitled
                         | NSWindowStyleMaskClosable
                         | NSWindowStyleMaskMiniaturizable
                         | NSWindowStyleMaskResizable;

    app->window = [[NSWindow alloc]
        initWithContentRect:frame
                  styleMask:styleMask
                    backing:NSBackingStoreBuffered
                      defer:NO];
    [app->window setTitle:app->title];
    [app->window center];
    [app->window setContentView:app->webview];

    return (wkr_app_t)app;
}

void wkr_run(wkr_app_t handle) {
    if (!handle) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;

    @autoreleasepool {
        NSApplication *nsApp = [NSApplication sharedApplication];
        [nsApp setActivationPolicy:NSApplicationActivationPolicyRegular];

        /* Create a basic menu bar */
        NSMenu *menuBar = [[NSMenu alloc] init];
        NSMenuItem *appMenuItem = [[NSMenuItem alloc] init];
        [menuBar addItem:appMenuItem];

        NSMenu *appMenu = [[NSMenu alloc] init];
        NSMenuItem *quitItem = [[NSMenuItem alloc]
            initWithTitle:[NSString stringWithFormat:@"Quit %@", app->title]
                   action:@selector(terminate:)
            keyEquivalent:@"q"];
        [appMenu addItem:quitItem];
        [appMenuItem setSubmenu:appMenu];
        [nsApp setMainMenu:menuBar];

        /* Set the app delegate */
        WKRAppDelegate *delegate = [[WKRAppDelegate alloc] init];
        delegate.app = app;
        [nsApp setDelegate:delegate];

        app->running = YES;
        [nsApp run];
        app->running = NO;
    }
}

void wkr_quit(wkr_app_t handle) {
    if (!handle) return;
    dispatch_async(dispatch_get_main_queue(), ^{
        [NSApp terminate:nil];
    });
}

void wkr_destroy(wkr_app_t handle) {
    if (!handle) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    /* ARC handles Objective-C object cleanup */
    free(app);
}

void wkr_load_html(wkr_app_t handle, const char* html) {
    if (!handle || !html) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    NSString *htmlStr = [NSString stringWithUTF8String:html];

    if (app->running) {
        dispatch_async(dispatch_get_main_queue(), ^{
            [app->webview loadHTMLString:htmlStr baseURL:nil];
        });
    } else {
        app->pending_html = htmlStr;
    }
}

void wkr_load_url(wkr_app_t handle, const char* url) {
    if (!handle || !url) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    NSString *urlStr = [NSString stringWithUTF8String:url];

    if (app->running) {
        dispatch_async(dispatch_get_main_queue(), ^{
            NSURL *nsUrl = [NSURL URLWithString:urlStr];
            NSURLRequest *req = [NSURLRequest requestWithURL:nsUrl];
            [app->webview loadRequest:req];
        });
    } else {
        app->pending_url = urlStr;
    }
}

void wkr_load_file(wkr_app_t handle, const char* path) {
    if (!handle || !path) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    NSString *pathStr = [NSString stringWithUTF8String:path];

    /* Resolve relative paths */
    if (![pathStr isAbsolutePath]) {
        NSString *cwd = [[NSFileManager defaultManager] currentDirectoryPath];
        pathStr = [cwd stringByAppendingPathComponent:pathStr];
    }

    if (app->running) {
        dispatch_async(dispatch_get_main_queue(), ^{
            NSURL *fileURL = [NSURL fileURLWithPath:pathStr];
            [app->webview loadFileURL:fileURL
                  allowingReadAccessToURL:[fileURL URLByDeletingLastPathComponent]];
        });
    } else {
        app->pending_file = pathStr;
    }
}

void wkr_eval_js(wkr_app_t handle, const char* js) {
    if (!handle || !js) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    NSString *jsStr = [NSString stringWithUTF8String:js];

    dispatch_async(dispatch_get_main_queue(), ^{
        [app->webview evaluateJavaScript:jsStr completionHandler:nil];
    });
}

void wkr_set_bridge_callback(wkr_app_t handle,
                               wkr_bridge_callback_t callback,
                               void* userdata) {
    if (!handle) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    app->bridge_callback = callback;
    app->bridge_userdata = userdata;
}

void wkr_set_title(wkr_app_t handle, const char* title) {
    if (!handle || !title) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;
    NSString *titleStr = [NSString stringWithUTF8String:title];

    dispatch_async(dispatch_get_main_queue(), ^{
        [app->window setTitle:titleStr];
    });
}

void wkr_set_size(wkr_app_t handle, int width, int height) {
    if (!handle) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;

    dispatch_async(dispatch_get_main_queue(), ^{
        NSRect frame = [app->window frame];
        NSRect newFrame = NSMakeRect(frame.origin.x, frame.origin.y,
                                     width, height);
        [app->window setFrame:newFrame display:YES animate:YES];
    });
}

void wkr_set_resizable(wkr_app_t handle, int resizable) {
    if (!handle) return;
    wkr_app_internal *app = (wkr_app_internal*)handle;

    dispatch_async(dispatch_get_main_queue(), ^{
        NSUInteger mask = [app->window styleMask];
        if (resizable) {
            mask |= NSWindowStyleMaskResizable;
        } else {
            mask &= ~NSWindowStyleMaskResizable;
        }
        [app->window setStyleMask:mask];
    });
}
```

### The Racket FFI wrapper: webkit.rkt

`webkit.rkt` loads `libwebkit_racket.dylib` using `define-runtime-path` so it works regardless of the current working directory.

```racket
#lang racket/base
;; webkit.rkt -- a tiny Racket FFI binding to libwebkit_racket.dylib, which
;; opens a native macOS Cocoa window holding a WKWebView.
;;
;; JavaScript in the page calls
;;     window.webkit_racket.invoke(command, payload)  ;; returns a Promise
;; and the Racket handler registered with register-handler! answers with a
;; jsexpr, which is sent back to JavaScript as JSON.

(require ffi/unsafe ffi/unsafe/define racket/runtime-path json)
(provide make-webkit-app register-handler! load-html! eval-js! run-webkit-app!)

(define-runtime-path lib-path "libwebkit_racket")

(define-ffi-definer define-wk
  (ffi-lib lib-path
           #:fail (lambda ()
                    (error 'webkit "cannot load libwebkit_racket.dylib; run `make` first"))))

;; const char* callback(const char* command, const char* payload, void* userdata)
;; The C side frees the returned string, so it must come from malloc.
(define _bridge-callback (_fun _string/utf-8 _string/utf-8 _pointer -> _pointer))

(define-wk wkr_create (_fun _string/utf-8 _int _int -> _pointer))
(define-wk wkr_run (_fun _pointer -> _void))
(define-wk wkr_load_html (_fun _pointer _string/utf-8 -> _void))
(define-wk wkr_eval_js (_fun _pointer _string/utf-8 -> _void))
(define-wk wkr_set_bridge_callback (_fun _pointer _bridge-callback _pointer -> _void))

(struct webkit-app (handle handlers [callback #:mutable]))

;; Copy a Racket string into malloc'd memory for C to own and free
(define (string->c-string s)
  (define bs (string->bytes/utf-8 s))
  (define n (bytes-length bs))
  (define p (malloc (add1 n) 'raw))
  (memcpy p bs n)
  (ptr-set! p _byte n 0)
  p)

(define (make-webkit-app title width height)
  (define handle (wkr_create title width height))
  (unless handle (error 'webkit "failed to create the Cocoa/WebKit window"))
  (define app (webkit-app handle (make-hash) #f))
  ;; Exceptions must never unwind into Objective-C, so every error becomes JSON
  (define (dispatch command payload _userdata)
    (define result
      (with-handlers ([(lambda (e) #t)
                       (lambda (e)
                         (hasheq 'error (if (exn? e) (exn-message e) (format "~a" e))))])
        (define handler (hash-ref (webkit-app-handlers app) command #f))
        (if handler
            (handler (with-handlers ([exn:fail? (lambda (_) (json-null))])
                       (string->jsexpr payload)))
            (hasheq 'error (format "Unknown command: ~a" command)))))
    (string->c-string (jsexpr->string result)))
  ;; Keep the callback reachable so the GC never frees it while C holds it
  (set-webkit-app-callback! app dispatch)
  (wkr_set_bridge_callback handle dispatch #f)
  app)

(define (register-handler! app command handler)
  (hash-set! (webkit-app-handlers app) command handler))

(define (load-html! app html) (wkr_load_html (webkit-app-handle app) html))
(define (eval-js! app js) (wkr_eval_js (webkit-app-handle app) js))

;; Runs the Cocoa event loop; returns when the window is closed
(define (run-webkit-app! app) (wkr_run (webkit-app-handle app)))
```

Three FFI safety rules appear in `webkit.rkt`:

1. **Memory ownership (`string->c-string`).** The C callback frees the returned pointer with `free()`. Racket garbage-collected strings cannot be freed by C, so `string->c-string` allocates a raw `malloc` buffer, copies the UTF-8 bytes, and writes a null terminator.
2. **GC retention (`set-webkit-app-callback!`).** Passing a Racket closure to C via FFI does not keep it alive for the garbage collector. Storing `dispatch` inside the `webkit-app` struct guarantees it stays reachable as long as the app runs.
3. **Exception firewall (`with-handlers`).** Unwinding a Racket exception across an Objective-C stack frame crashes the process. `dispatch` catches every exception and turns it into `{"error": "..."}`.

### The front end hook in index.html

The complete user interface lives in **Racket-AI-book/source-code/Bridge_Game_webkit/index.html** (1,411 lines of self-contained HTML, CSS, and JavaScript). Every user action calls `invokeBackend`, which awaits the `Promise` returned by the injected bridge and re-renders the table from the returned state:

```html
  // Invoke backend command via JS Bridge
  async function invokeBackend(command, payload) {
    try {
      const response = await window.webkit_racket.invoke(command, payload);
      if (response && response.error) {
        console.error("Backend error:", response.error);
        alert(response.error);
        return null;
      }
      return response;
    } catch(e) {
      console.error("FFI call failed:", e);
      return null;
    }
  }

  // Set up the bidding panel rows and disabled states
```

When it is a computer player's turn during card play, the front end paces the table with a short timer so the human player can follow each trick:

```html
  async function triggerAiPlay() {
    aiTimeout = null;
    const state = await invokeBackend('ai-play-single', {});
    if (state) {
      renderUI(state);
    }
  }

  function checkAndTriggerAi() {
    if (aiTimeout) {
      clearTimeout(aiTimeout);
      aiTimeout = null;
    }
    if (isAiTurn(gameState)) {
      aiTimeout = setTimeout(triggerAiPlay, 2000);
    }
```

### The desktop entry point: main.rkt

With the bridge in place, `main.rkt` is 23 lines long. It creates the window, registers the six commands, loads `index.html`, and enters the Cocoa event loop.

```racket
#lang racket/base
;; main.rkt -- Rubber bridge in a native macOS WebKit window.
;;
;; You play South against three computer players. Run with:
;;     make            ; builds libwebkit_racket.dylib
;;     racket main.rkt

(require racket/file racket/runtime-path "webkit.rkt" "bridge-api.rkt")

(define-runtime-path index-html "index.html")

(module+ main
  (printf "Starting Racket rubber bridge...\n")
  (define app (make-webkit-app "Rubber Bridge — Racket WebKit" 1320 960))
  (for ([command '("get-state" "bid" "play-card" "ai-play-single" "next-deal" "reset-game")])
    (register-handler! app command
                       (lambda (payload)
                         (printf "[Racket] ~a ~a\n" command payload)
                         (flush-output)
                         (handle-command command payload))))
  (load-html! app (file->string index-html))
  (run-webkit-app! app)
  (printf "Bridge window closed.\n"))
```

## Running headlessly on any platform: demo.rkt

Because the game engine does not depend on WebKit, you can watch complete deals play out in a terminal on macOS, Linux, or Windows. `demo.rkt` deals a hand (optionally from a numeric random seed for repeatability), lets the AI bid and play all four seats, and prints the auction, every trick, and the rubber score.

```racket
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
```

## The test suite: tests.rkt

`tests.rkt` combines targeted unit tests for cards, bidding, trick taking, and rubber scoring with a headless simulation that plays 20 full rubbers from start to finish through `handle-command`. No window opens during the tests.

```racket
#lang racket
;; tests.rkt -- unit tests plus a headless simulation that plays complete
;; rubbers through the same commands the web UI sends. No window is opened.

(require rackunit "cards.rkt" "bidding.rkt" "play.rkt" "scoring.rkt" "engine.rkt"
         "bridge-api.rkt")

(define (cards . codes) (map string->card codes))

;; Cards
(check-equal? (card->string (card HEARTS 10)) "10H")
(check-equal? (string->card "as") (card SPADES ACE))
(check-false (string->card "1S"))
(check-equal? (hand-hcp (cards "AS" "KH" "QD" "JC" "2C")) 10)
(let ([hands (deal-hands (make-deck))])
  (check-equal? (for/sum ([(p h) hands]) (length h)) 52)
  (check-true (andmap (lambda (p) (= 13 (length (hash-ref hands p)))) players)))

;; Bids
(check-equal? (string->bid "3nt") (suit-bid 3 NT))
(check-equal? (string->bid "XX") 'redouble)
(check-true (bid-higher? (suit-bid 2 CLUBS) (suit-bid 1 NT)))
(check-equal? (bid->string (suit-bid 4 SPADES)) "4S")

;; Auction end and contract extraction (histories are newest first)
(let ([h (list (cons 'West 'pass) (cons 'South 'pass) (cons 'East 'pass)
               (cons 'North (suit-bid 1 HEARTS)))])
  (check-true (bidding-complete? h))
  (check-equal? (extract-contract h) (list (suit-bid 1 HEARTS) 'North 0)))
(let ([h (list (cons 'East 'pass) (cons 'North 'pass) (cons 'West 'pass)
               (cons 'South 'redouble) (cons 'East 'double) (cons 'North (suit-bid 1 HEARTS)))])
  (check-equal? (third (extract-contract h)) 2))
(check-true (legal-call? 'double 'East (list (cons 'North (suit-bid 1 HEARTS)))))
(check-false (legal-call? 'double 'South (list (cons 'North (suit-bid 1 HEARTS)))))

;; AI bidding
(check-equal? (ai-opening-bid (cards "AS" "KS" "QS" "AH" "KH" "QH" "AD" "KD" "QD"
                                     "AC" "2C" "3C" "4C"))
              (suit-bid 2 CLUBS))
(check-equal? (ai-opening-bid (cards "AS" "KS" "5S" "AH" "4H" "3H" "KD" "QD" "2D"
                                     "JC" "4C" "3C" "2C"))
              (suit-bid 1 NT))

;; Trick taking
(check-equal? (trick-winner (cards "2H" "AH" "3S" "KH") 'North SPADES) 'South)
(check-equal? (trick-winner (cards "2H" "AH" "3S" "KH") 'North #f) 'East)
(check-equal? (legal-plays (cards "AS" "2H" "3H") HEARTS) (cards "2H" "3H"))

;; Scoring: 4S made exactly, not vulnerable, wins a game
(let-values ([(rs score) (score-deal 4 SPADES 10 'South 0 (new-rubber))])
  (check-equal? score 120)
  (check-equal? (rubber-ns-games rs) 1)
  (check-true (rubber-ns-vul? rs)))
;; 3NT doubled, vulnerable, down two
(let-values ([(rs score) (score-deal 3 NT 7 'East 1
                                     (struct-copy rubber (new-rubber) [ew-vul? #t]))])
  (check-equal? score -500)
  (check-equal? (rubber-ns-above rs) 500))

;; ---------------------------------------------------------------------------
;; Simulation: South bids and plays randomly-but-legally via handle-command
;; ---------------------------------------------------------------------------

(define (human-bid state)
  (define highest
    (for/fold ([hi #f]) ([e (hash-ref state 'bidHistory)])
      (define b (string->bid (hash-ref e 'beBid)))
      (if (suit-bid? b) b hi)))
  (define options (cons "Pass" (for*/list ([l (in-range 1 8)] [s (in-range 5)]
                                           #:when (or (not highest)
                                                      (bid-higher? (suit-bid l s) highest)))
                                 (bid->string (suit-bid l s)))))
  ;; Mostly pass so auctions end, sometimes bid low
  (if (< (random) 0.7) "Pass" (list-ref options (min 3 (sub1 (length options))))))

(define (play-rubber)
  (reset-session!)
  (let loop ([state (handle-command "get-state" (hasheq))] [steps 0])
    (check-false (hash-ref state 'error #f) (format "~a" state))
    (when (> steps 5000) (error "simulation did not terminate"))
    (match (hash-ref state 'phase)
      ["Done" state]
      ["Scoring" (loop (handle-command "next-deal" (hasheq)) (add1 steps))]
      ["Bidding"
       (check-equal? (hash-ref state 'activeActor) "South")
       (loop (handle-command "bid" (hasheq 'bid (human-bid state))) (add1 steps))]
      ["Playing"
       (define legal (hash-ref state 'legalCards))
       (loop (if (null? legal)
                 (handle-command "ai-play-single" (hasheq))
                 (handle-command "play-card" (hasheq 'card (list-ref legal (random (length legal))))))
             (add1 steps))])))

(for ([i 20])
  (define final (play-rubber))
  (define rs (hash-ref final 'rubberState))
  (check-true (or (>= (hash-ref rs 'nsGames) 2) (>= (hash-ref rs 'ewGames) 2))))

;; Illegal requests are rejected with an error, not an exception
(reset-session!)
(check-true (hash-has-key? (handle-command "play-card" (hasheq 'card "AS")) 'error))
(check-true (hash-has-key? (handle-command "bid" (hasheq 'bid "9Z")) 'error))
(check-true (hash-has-key? (handle-command "nonsense" (hasheq)) 'error))
```

## Running the code

### Building and running the macOS desktop app

On macOS with the Xcode command line tools installed, compile the Objective-C library and launch the window:

```
$ cd Racket-AI-book/source-code/Bridge_Game_webkit
$ make
clang -dynamiclib -fobjc-arc -O2 -framework Cocoa -framework WebKit \
      -o libwebkit_racket.dylib webkit_racket.m
$ racket main.rkt
Starting Racket rubber bridge...
[Racket] get-state #hasheq()
[Racket] bid #hasheq((bid . "Pass"))
[Racket] ai-play-single #hasheq()
...
Bridge window closed.
```

### Running the headless terminal demo

On any operating system, run `demo.rkt` with a seed to inspect a complete AI-vs-AI deal:

```
$ racket demo.rkt 7
The deal:
  North (17 HCP): 7S 6S 5S 4S AH 9H 2H AD KD 3D AC QC 5C
  East  (7 HCP): JS 10S 9S QH 10H 8H 5H 3H 6D 2D KC JC 10C
  South (11 HCP): AS 3S 2S KH JH 4H QD JD 10D 7D 4D 6C 3C
  West  (5 HCP): KS QS 8S 7H 6H 9D 8D 5D 9C 8C 7C 4C 2C

The auction: North 1NT, East Pass, South 3NT, West Pass, North 4NT, East Pass, South Pass, West Pass
North won the contract, so the North and South hands are swapped.
Contract: 4NT by South, West leads

  Trick  1: W:4C N:6C E:10C S:QC  won by South
  Trick  2: S:4S W:8S N:AS E:9S  won by North
  Trick  3: N:QD E:2D S:KD W:5D  won by South
  Trick  4: S:7S W:QS N:2S E:10S  won by West
  Trick  5: W:2C N:3C E:JC S:AC  won by South
  Trick  6: S:6S W:KS N:3S E:JS  won by West
  Trick  7: W:7C N:4D E:KC S:5C  won by East
  Trick  8: E:5H S:9H W:6H N:4H  won by South
  Trick  9: S:5S W:8D N:7D E:3H  won by South
  Trick 10: S:AH W:7H N:JH E:8H  won by South
  Trick 11: S:2H W:8C N:KH E:10H  won by North
  Trick 12: N:JD E:6D S:AD W:9D  won by South
  Trick 13: S:3D W:9C N:10D E:QH  won by North

Declarer took 10 tricks and needed 10. Score for declarer: 130
Rubber so far: N-S 0 below / 130 above, E-W 0 below / 0 above
```

Running with seed 3 shows a Stayman auction and a defeated contract:

```
$ racket demo.rkt 3
The deal:
  North (15 HCP): AS KS 9S KH 6H 3H AD 4D 3D 2D JC 10C 6C
  East  (12 HCP): JS 7S 4H KD QD 9D 8D AC QC 5C 4C 3C 2C
  South (8 HCP): QS 10S 6S 5S 3S 2S AH JH JD 7D 6D 8C 7C
  West  (5 HCP): 8S 4S QH 10H 9H 8H 7H 5H 2H 10D 5D KC 9C

The auction: North 1NT, East Pass, South 2C, West Pass, North 2D, East Pass, South Pass, West Pass
North won the contract, so the North and South hands are swapped.
Contract: 2D by South, West leads

  Trick  1: W:8H N:JH E:4H S:3H  won by North
  Trick  2: N:5S E:7S S:9S W:4S  won by South
  Trick  3: S:AD W:5D N:6D E:8D  won by South
  Trick  4: S:AS W:8S N:2S E:JS  won by South
  Trick  5: S:KS W:10D N:3S E:2C  won by West
  Trick  6: W:7H N:AH E:9D S:6H  won by East
  Trick  7: E:4C S:6C W:9C N:7C  won by West
  Trick  8: W:5H N:7D E:QD S:KH  won by East
  Trick  9: E:3C S:10C W:KC N:8C  won by West
  Trick 10: W:2H N:JD E:KD S:JC  won by East
  Trick 11: E:AC S:2D W:9H N:6S  won by South
  Trick 12: S:4D W:10H N:10S E:5C  won by South
  Trick 13: S:3D W:QH N:QS E:QC  won by South

Declarer took 7 tricks and needed 8. Score for declarer: -50
Rubber so far: N-S 0 below / 0 above, E-W 0 below / 50 above
```

### Running the test suite

```
$ raco test tests.rkt
raco test: (file "tests.rkt")
18703 tests passed
```

## Interpreting the results

**Seed 7: bidding, hand swapping, and game scoring.** North holds 17 HCP with `4-3-3-3` balanced shape and opens `1NT`. South holds 11 HCP with no four-card major and bids `3NT`. Notice what happens next: in `ai-opener-rebid`, North sees `p-strain = NT` and `hcp = 17` and raises to `4NT`, pushing a combined 28 HCP to the four level. South passes, and because North won the contract, `engine.rkt` swaps the North and South hands so South becomes declarer. On trick 1, West leads `4C` (fourth highest of West's five-card club suit, `lead-fourth-best`). South wins `QC`, loses two spades and one club, and finishes with exactly 10 tricks. At notrump, 4NT scores `40 + 3 * 30 = 130` below the line. Because `130 >= 100`, North-South wins a game, becomes vulnerable, and all 130 points roll above the line, leaving `0 below / 130 above`.

**Seed 3: Stayman and undertrick penalties.** North opens `1NT` with 15 HCP (`3-3-4-3` balanced). South has 8 HCP and six Spades, so `ai-responding-bid` triggers Stayman (`2C`) to check for a four-card major. North denies one with `2D`. Because `ai-select-bid` checks `first-suit-bid-by` for both players, South's rebid sees its own `2C` and North's `2D` and passes, leaving the pair in `2D` instead of signing off in Spades. In play, East and West take six tricks (including two ruffs and three high trumps), holding declarer to 7 tricks against a contract of 8. Being non-vulnerable and undoubled, down one costs 50 points, which `score-deal` awards above the line to East-West.

**Why 18,703 tests pass.** The unit tests at the top of `tests.rkt` account for about two dozen assertions. The rest come from the 20 simulated rubbers in `play-rubber`: every call to `handle-command` checks that no `'error` key came back and that `'activeActor` is `"South"` during South's bidding turns. Completing 20 full rubbers exercises hundreds of deals, thousands of tricks, passed-out hands, vulnerability transitions, and rubber termination without a single illegal state.

**Limits of pure heuristics.** Both deals show where simple rules stop short. The bidder does not track partner's point range across multiple rounds (which caused North to push `3NT` to `4NT` on seed 7 and South to leave `2D` in on seed 3), and the card player looks only at its own hand and the current trick rather than counting played cards or planning a finesse against dummy. Those limits are exactly what makes the modular design useful: you can replace `ai-select-bid` or `ai-select-card` without touching the rules, the scoring, or the UI.

## Wrap up

This chapter built a complete rubber bridge game in Racket with a heuristic Standard American bidder, a rule-based card player, rubber scoring, and a native macOS `WKWebView` interface. Keeping the game rules in pure functional modules (`cards.rkt`, `bidding.rkt`, `play.rkt`, `scoring.rkt`, and `engine.rkt`) separated from session state (`bridge-api.rkt`) and the FFI window layer (`webkit.rkt` and `webkit_racket.m`) made the entire application testable through a headless simulation of 20 full rubbers.

The FFI pattern in `webkit.rkt` is reusable beyond bridge: any Racket program with a JSON command handler can present a rich HTML/CSS/JavaScript interface in a native macOS window without running a web server or installing third-party GUI packages.

## Optional practice problems

1. **Fix the Stayman follow-up.** On seed 3, South held six Spades and 8 HCP, bid `2C` Stayman over `1NT`, and then passed North's `2D` denial. Update `bidding.rkt` so that when responder holds a five-card or longer major and opener denies a major with `2D`, responder signs off in `2S` or `2H` (with 8-9 HCP) or bids game in the major (with 10+ HCP). Verify the change by running `racket demo.rkt 3` and adding a unit test in `tests.rkt`.

2. **Add competitive bidding and penalty doubles.** Currently `ai-select-bid` never calls `'double` or `'redouble`, and `ai-overcall` only bids at the one level. Add a takeout double heuristic when opponents open at the one level and the AI holds 13+ HCP with support for the unbid suits, plus a penalty double when the opponents bid a game and the AI holds 16+ HCP with four trumps. Add tests in `tests.rkt` for both calls.

3. **Card counting in play.rkt.** Pass the list of completed tricks into `ai-select-card` so the AI knows which high cards have already been played. Use that history to detect when the highest remaining card in a suit is in the AI's hand (a *master card*) and lead it instead of following the generic fourth-best rule.

4. **Monte Carlo card play (PIMC).** Implement Perfect Information Monte Carlo sampling for `ai-select-card` during the last five tricks of a deal: deal the unseen cards randomly to the other hands consistent with observed voids, evaluate each legal play by rolling out the remaining tricks with the existing heuristic player (or alpha-beta search), and pick the card with the highest average tricks won. Measure its win rate against the baseline heuristic over 50 deals using `demo.rkt` as a starting point.

5. **WebSocket fallback for Linux and Windows.** Write a small module `web-server.rkt` using Racket's built-in `web-server/servlet` that serves `index.html` over `http://localhost:8080` and exposes a `POST /api` endpoint calling `(handle-command cmd payload)`. Add a five-line fallback in `index.html` so `invokeBackend` uses `fetch('/api', ...)` when `window.webkit_racket` is undefined.
