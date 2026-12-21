#lang racket/base
;; MCP/mac: macOS data over iMCP — reminders, calendar events, mail — plus
;; ISO-8601 date helpers. Calls are synchronous (the server is local); call
;; them from a refresh thunk, not from a draw handler.

(require json racket/date racket/format racket/port racket/string "imcp.rkt")

(provide mac-json mac-reminders mac-events mac-mail mac-mail-body
         iso->seconds fmt-time fmt-day fmt-heading day-midnight)

(define (jget h k [d #f])
  (if (hash? h)
      (let ([v (hash-ref h k d)])
        (if (eq? v 'null) d v))
      d))

(define (jstr h k [d ""])
  (define v (jget h k d))
  (if (string? v) v d))

;; Call a tool on a fresh server; return the parsed JSON of its first text item.
(define (mac-json tool args)
  (define s (start-imcp))
  (dynamic-wind
    void
    (lambda ()
      (define res (imcp-call s tool args))
      (define content (jget res 'content '()))
      (define text (if (and (pair? content) (hash? (car content)))
                       (jstr (car content) 'text "")
                       ""))
      (when (jget res 'isError #f)
        (error 'mac-json "~a: ~a" tool (if (string=? text "") "tool error" text)))
      (if (string=? text "")
          (hash)
          (let ([v (with-input-from-string text read-json)])
            (if (eof-object? v) (hash) v))))
    (lambda () (stop-imcp s))))

;; ------------------------------------------------------------------- macOS data

;; Each reminder: hash id title list when notes done?
(define (mac-reminders)
  (define j (mac-json "reminders_fetch" (hash)))
  (for/list ([e (in-list (jget j '@graph '()))])
    (define o (jget e 'object #f))
    (hash 'id (jget e '@id)
          'title (jstr e 'name "")
          'list (if (hash? o) (jstr o 'name "") "")
          'when (jget e 'scheduledTime #f)
          'notes (jstr e 'description "")
          'done (equal? "CompletedAction" (jstr e 'actionStatus "")))))

;; Each event: hash id title calendar when all-day?
(define (mac-events [days-back 7] [days-ahead 7])
  (define now (current-seconds))
  (define j (mac-json "events_fetch"
                      (hash 'start (epoch->iso (- now (* days-back 86400)))
                            'end (epoch->iso (+ now (* days-ahead 86400))))))
  (for/list ([e (in-list (jget j '@graph '()))])
    (hash 'id (jget e '@id)
          'title (jstr e 'name "(no title)")
          'calendar (jstr e 'calendar "")
          'when (jget e 'startDate #f)
          'all-day (and (jget e 'isAllDay #f) #t))))

;; Each message: hash id from subject when unread?
(define (mac-mail [limit 50])
  (define j (mac-json "mail_messages_search" (hash 'limit limit)))
  (for/list ([m (in-list (jget j 'itemListElement '()))])
    (define s (jget m 'sender #f))
    (hash 'id (jget m '@id)
          'from (if (hash? s)
                    (let ([em (jstr s 'email "")])
                      (if (string=? em "") (jstr s 'name "") em))
                    "")
          'subject (jstr m 'subject "(no subject)")
          'when (jget m 'dateReceived #f)
          'unread (not (jget m 'isRead #f)))))

;; The local MIME content of a message, as a string.
(define (mac-mail-body id)
  (define s (start-imcp))
  (dynamic-wind
    void
    (lambda ()
      (define res (imcp-call s "mail_messages_read" (hash 'id id)))
      (define content (jget res 'content '()))
      (define raw (string-join (map (lambda (c) (jstr c 'text "")) content) "\n"))
      (when (jget res 'isError #f)
        (error 'mac-mail-body "~a" (if (string=? raw "") "tool error" raw)))
      (with-handlers ([exn:fail? (lambda (_) raw)])
        (define parsed (with-input-from-string raw read-json))
        (if (and (hash? parsed) (string? (jget parsed 'text #f)))
            (jget parsed 'text raw)
            raw)))
    (lambda () (stop-imcp s))))

;; ---------------------------------------------------------------------- dates

;; ISO-8601 ("2026-12-21T19:31:03Z" or "…-07:00") -> seconds since epoch, or #f.
(define (iso->seconds s)
  (define m (and (string? s)
              (regexp-match #px"^([0-9]{4})-([0-9]{2})-([0-9]{2})[T ]([0-9]{2}):([0-9]{2}):([0-9]{2})(?:\\.[0-9]+)?([Zz]|[+-][0-9]{2}:?[0-9]{2})?$"
                            s)))
  (and m
    (let ([f (map (lambda (i) (string->number (list-ref m i))) '(6 5 4 3 2 1))]) ; sec min hr day mo yr
      ;; find-seconds with #f treats the fields as UTC: epoch = naive - offset
      (- (apply find-seconds (append f (list #f))) (tz-offset (list-ref m 7))))))

;; "Z"/absent -> 0; "+05:30" -> +19800; "-07:00" -> -25200; "-0700" -> -25200.
(define (tz-offset tz)
  (if (or (not tz) (equal? tz "Z") (equal? tz "z"))
      0
      (let* ([sign (if (eq? #\- (string-ref tz 0)) -1 1)]
             [len (string-length tz)]
             [hr (string->number (substring tz 1 3))]
             [mn (cond [(= len 6) (string->number (substring tz 4 6))]
                       [(= len 5) (string->number (substring tz 3 5))]
                       [else 0])])
        (* sign (+ (* 3600 hr) (* 60 mn))))))

(define (epoch->iso e)
  (define d (seconds->date e))
  (define (p2 n) (~r n #:min-width 2 #:pad-string "0"))
  (format "~a-~a-~aT~a:~a:00" (date-year d) (p2 (date-month d)) (p2 (date-day d))
          (p2 (date-hour d)) (p2 (date-minute d))))

(define week-days '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(define months '("January" "February" "March" "April" "May" "June"
                 "July" "August" "September" "October" "November" "December"))

;; "3:31 PM"
(define (fmt-time e)
  (define d (seconds->date e))
  (define h (date-hour d))
  (format "~a:~a ~a"
          (let ([h12 (modulo h 12)]) (if (zero? h12) 12 h12))
          (~r (date-minute d) #:min-width 2 #:pad-string "0")
          (if (< h 12) "AM" "PM")))

;; "Monday, December 21"
(define (fmt-day e)
  (define d (seconds->date e))
  (format "~a, ~a ~a" (list-ref week-days (date-week-day d))
          (list-ref months (- (date-month d) 1)) (date-day d)))

;; "Today" / "Yesterday" / "Tomorrow" / fmt-day
(define (fmt-heading e)
  (define today (day-midnight (current-seconds)))
  (define m (day-midnight e))
  (cond [(= m today) "Today"]
        [(= m (- today 86400)) "Yesterday"]
        [(= m (+ today 86400)) "Tomorrow"]
        [else (fmt-day e)]))

;; Local midnight of the day containing e, as seconds since epoch.
(define (day-midnight e)
  (define d (seconds->date e))
  (find-seconds 0 0 0 (date-day d) (date-month d) (date-year d)))