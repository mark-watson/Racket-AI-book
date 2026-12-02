#lang racket/base
;; apps/flagstaff: local Flagstaff, AZ news reader (RSS feeds).

(require "common.rkt"
         racket/date racket/port
         net/url net/sendurl xml)
(provide flagstaff fetch-flagstaff-news parse-rss-items
         (struct-out news-item) flagstaff-feeds)

(struct news-item (id title source source-key date link summary) #:transparent)

(define flagstaff-feeds
  (list
   (list 'daily-sun "Daily Sun"
         "https://azdailysun.com/search/?f=rss&t=article&c=news/local&l=20&s=start_time&sd=desc")
   (list 'business "Business News"
         "https://www.flagstaffbusinessnews.com/feed/")
   (list 'google "Google News"
         "https://news.google.com/rss/search?q=Flagstaff+Arizona&hl=en-US&gl=US&ceid=US:en")))

;; ------------------------------------------------------------------ text utils

(define (decode-entities s)
  (define s1
    (regexp-replace*
     #rx"&#x([0-9a-fA-F]+);"
     (regexp-replace*
      #rx"&#([0-9]+);"
      s
      (lambda (_ d)
        (define n (string->number d))
        (if (and n (<= 32 n #x10ffff)) (string (integer->char n)) " ")))
     (lambda (_ h)
       (define n (string->number h 16))
       (if (and n (<= 32 n #x10ffff)) (string (integer->char n)) " "))))
  (for/fold ([out s1])
            ([pair (in-list '(("&amp;" . "&") ("&lt;" . "<") ("&gt;" . ">")
                              ("&quot;" . "\"") ("&apos;" . "'") ("&#39;" . "'")
                              ("&nbsp;" . " ") ("&mdash;" . "—") ("&ndash;" . "–")
                              ("&hellip;" . "…") ("&rsquo;" . "’") ("&lsquo;" . "‘")
                              ("&rdquo;" . "”") ("&ldquo;" . "“")))])
    (string-replace out (car pair) (cdr pair))))

(define (clean-ws s)
  (string-trim (regexp-replace* #rx"[ \t\r\n]+" s " ")))

(define (strip-html s)
  (define no-scripts
    (regexp-replace* #px"(?is:<(script|style)[^>]*>.*?</\\1>)" s " "))
  (define no-inline
    (regexp-replace* #px"(?i:</?(?:a|b|i|em|strong|span|code|small|sup|sub)\\b[^>]*>)" no-scripts ""))
  (define plain (regexp-replace* #px"<[^>]+>" no-inline " "))
  (clean-ws (decode-entities plain)))

(define (short-date pub-date)
  (define s (clean-ws pub-date))
  (cond
    [(regexp-match #px"^[A-Za-z]+,\\s+([0-9]{1,2})\\s+([A-Za-z]{3})\\s+[0-9]{4}\\s+([0-9]{2}:[0-9]{2})" s)
     => (lambda (m) (format "~a ~a, ~a" (caddr m) (cadr m) (cadddr m)))]
    [(regexp-match #px"^([0-9]{4}-[0-9]{2}-[0-9]{2})" s)
     => (lambda (m) (cadr m))]
    [else s]))

(define (format-time-now)
  (define d (current-date))
  (define (p n) (~r n #:min-width 2 #:pad-string "0"))
  (format "~a:~a:~a" (p (date-hour d)) (p (date-minute d)) (p (date-second d))))

;; ------------------------------------------------------------------ RSS parser

(define (xexpr-text x)
  (cond
    [(string? x) x]
    [(cdata? x)
     (define s (cdata-string x))
     (cond
       [(and (string-prefix? s "<![CDATA[") (string-suffix? s "]]>"))
        (substring s 9 (- (string-length s) 3))]
       [else s])]
    [(symbol? x)
     (case x
       [(amp) "&"] [(lt) "<"] [(gt) ">"] [(quot) "\""] [(apos) "'"] [(nbsp) " "]
       [else ""])]
    [(exact-nonnegative-integer? x)
     (if (<= 32 x #x10ffff) (string (integer->char x)) " ")]
    [(pair? x)
     (define body
       (if (and (pair? (cdr x)) (list? (cadr x))
                (or (null? (cadr x)) (and (pair? (caadr x)) (symbol? (caar (cadr x))))))
           (cddr x)
           (cdr x)))
     (apply string-append (map xexpr-text body))]
    [else ""]))

(define (find-elements tag x)
  (cond
    [(not (pair? x)) '()]
    [(eq? (car x) tag) (list x)]
    [else
     (define body
       (if (and (pair? (cdr x)) (list? (cadr x))
                (or (null? (cadr x)) (and (pair? (caadr x)) (symbol? (caar (cadr x))))))
           (cddr x)
           (cdr x)))
     (append-map (lambda (child) (find-elements tag child)) body)]))

(define (child-text item tag)
  (define matches (find-elements tag item))
  (if (null? matches) "" (xexpr-text (car matches))))

(define (parse-rss-items xml-str [source-name "Flagstaff"] [source-key 'daily-sun])
  (define trimmed (string-trim xml-str))
  (define doc
    (parameterize ([collapse-whitespace #f])
      (read-xml/document (open-input-string trimmed))))
  (define root (xml->xexpr (document-element doc)))
  (define items (find-elements 'item root))
  (for/list ([it (in-list items)] [idx (in-naturals 1)])
    (define title (strip-html (child-text it 'title)))
    (define link (clean-ws (child-text it 'link)))
    (define pub (short-date (or (let ([p (child-text it 'pubDate)])
                                  (and (> (string-length (clean-ws p)) 0) p))
                                (child-text it 'dc:date))))
    (define raw-desc (child-text it 'description))
    (define desc (strip-html raw-desc))
    (define summary
      (cond
        [(> (string-length desc) 0) desc]
        [else "Open the article in your browser to read the full story."]))
    (news-item (format "~a-~a" source-key idx)
               (if (> (string-length title) 0) title "(Untitled)")
               source-name
               source-key
               pub
               link
               summary)))

;; ------------------------------------------------------------------ fetching

(define (fetch-url-string url-str [timeout-sec 12])
  (define cust (make-custodian))
  (define ch (make-channel))
  (parameterize ([current-custodian cust])
    (thread
     (lambda ()
       (define res
         (with-handlers ([exn:fail? (lambda (e) (cons 'err e))])
           (define u (string->url url-str))
           (define p (get-pure-port u
                                    (list "User-Agent: RacketWorld/1.0"
                                          "Accept: application/rss+xml, application/xml, text/xml, */*")
                                    #:redirections 5))
           (define body
             (dynamic-wind void
                           (lambda () (port->string p))
                           (lambda () (close-input-port p))))
           (cons 'ok body)))
       (channel-put ch res))))
  (define out (sync/timeout timeout-sec ch))
  (custodian-shutdown-all cust)
  (cond
    [(not out) (error 'flagstaff "Request timed out after ~a seconds" timeout-sec)]
    [(eq? (car out) 'err) (raise (cdr out))]
    [else (cdr out)]))

(define (dedupe-items items)
  (define seen (make-hash))
  (for/list ([it (in-list items)]
             #:do [(define k (string-downcase (news-item-title it)))]
             #:when (not (hash-has-key? seen k)))
    (hash-set! seen k #t)
    it))

;; Fetches all configured Flagstaff feeds in parallel.
;; Returns (values items warnings).
(define (fetch-flagstaff-news [feeds flagstaff-feeds] [timeout-sec 12])
  (define ch (make-channel))
  (define cust (make-custodian))
  (parameterize ([current-custodian cust])
    (for ([f (in-list feeds)])
      (thread
       (lambda ()
         (define key (car f))
         (define name (cadr f))
         (define url (caddr f))
         (define res
           (with-handlers ([exn:fail? (lambda (e) (list 'err name (exn-message e)))])
             (define body (fetch-url-string url timeout-sec))
             (list 'ok name (parse-rss-items body name key))))
         (channel-put ch res)))))
  (define deadline (+ (current-inexact-milliseconds) (* (+ timeout-sec 2) 1000)))
  (define ok-lists '())
  (define errs '())
  (for ([_ (in-range (length feeds))])
    (define rem (max 0.05 (/ (- deadline (current-inexact-milliseconds)) 1000.0)))
    (define r (sync/timeout rem ch))
    (cond
      [(not r) (set! errs (cons "Feed request timed out" errs))]
      [(eq? (car r) 'ok) (set! ok-lists (cons (caddr r) ok-lists))]
      [else (set! errs (cons (format "~a: ~a" (cadr r) (caddr r)) errs))]))
  (custodian-shutdown-all cust)
  ;; Interleave sources so 'All' shows a balanced mix of local outlets
  (define (interleave lists)
    (define non-empty (filter pair? lists))
    (if (null? non-empty)
        '()
        (append (map car non-empty) (interleave (map cdr non-empty)))))
  (values (dedupe-items (interleave (reverse ok-lists)))
          (reverse errs)))

;; ------------------------------------------------------------------ icon & app

(define (flagstaff-icon x y s flags)
  ;; San Francisco Peaks silhouette + sun/pine accent
  (ui-icon-grid (x y s)
    (fill-box 2 2 20 20 (icon-ink flags 'bg-2) 3)
    (fill-circle 17.5 6.5 2.4 (icon-ink flags 'orange))
    (fill-polygon '((3 . 19) (9.5 . 7.5) (15 . 19)) (icon-ink flags 'accent))
    (fill-polygon '((10 . 19) (15.5 . 10) (21 . 19)) (icon-ink flags 'green))
    (stroke-box 2 2 20 20 (icon-ink flags 'window-border) 1.2 3)))

(define (start-fetch! win)
  (define prev (window-ref win 'worker #f))
  (when (and prev (not (proc-done? prev)))
    (kill! prev))
  (window-set! win 'loading? #t)
  (window-set! win 'error #f)
  (define p
    (spawn 'flagstaff-news-fetch
           (lambda ()
             (define res
               (with-handlers ([exn:fail? (lambda (e) (list 'err (exn-message e)))])
                 (define-values (items warns) (fetch-flagstaff-news))
                 (if (and (null? items) (pair? warns))
                     (list 'err (string-join warns "; "))
                     (list 'ok items warns (format-time-now)))))
             (run-in-world
              (lambda ()
                (when (window-open? win)
                  (window-set! win 'loading? #f)
                  (cond
                    [(eq? (car res) 'ok)
                     (define items (cadr res))
                     (define warns (caddr res))
                     (define ts (cadddr res))
                     (window-set! win 'items items)
                     (window-set! win 'warnings warns)
                     (window-set! win 'updated ts)
                     (window-set! win 'error #f)
                     (when (and (not (window-ref win 'selected #f)) (pair? items))
                       (window-set! win 'selected (news-item-id (car items))))]
                    [else
                     (window-set! win 'error (cadr res))])))))))
  (window-set! win 'worker p))

(define (filtered-items win)
  (define src (window-ref win 'source 'all))
  (define q (string-trim (window-ref win 'filter "")))
  (for/list ([it (in-list (window-ref win 'items '()))]
             #:when (and (or (eq? src 'all) (eq? (news-item-source-key it) src))
                         (or (string=? q "")
                             (string-contains-ci? (news-item-title it) q)
                             (string-contains-ci? (news-item-summary it) q)
                             (string-contains-ci? (news-item-source it) q))))
    it))

(define (find-selected items sel-id)
  (or (and sel-id (findf (lambda (it) (equal? (news-item-id it) sel-id)) items))
      (and (pair? items) (car items))))

(define (flagstaff-draw ui win w h)
  (ui-begin! ui)
  (define items (window-ref win 'items '()))
  (define loading? (window-ref win 'loading? #f))
  (define err (window-ref win 'error #f))
  (define visible (filtered-items win))
  (define selected (find-selected visible (window-ref win 'selected #f)))
  (define top 8)
  (define ch (ui-control-height))
  (define tools-end
    (ui-toolbar ui 'tools 10 top (- w 20)
      (list (list 'refresh (if loading? "Loading…" "Refresh")
                  (lambda () (start-fetch! win))
                  'primary 'disabled loading?)
            (list 'open "Open Story"
                  (lambda ()
                    (when (and selected (> (string-length (news-item-link selected)) 0))
                      (send-url (news-item-link selected))
                      (notify "Opened story in browser" 'green)))
                  'disabled (not (and selected (> (string-length (news-item-link selected)) 0))))
            (list 'copy "Copy Link"
                  (lambda ()
                    (when (and selected (> (string-length (news-item-link selected)) 0))
                      (clipboard-put! (news-item-link selected))
                      (notify "Link copied" 'green)))
                  'disabled (not (and selected (> (string-length (news-item-link selected)) 0)))))))
  ;; Status text on right of toolbar
  (define updated (window-ref win 'updated #f))
  (define status-txt
    (cond [loading? "Fetching Flagstaff feeds…"]
          [updated (format "~a stories · ~a" (length visible) updated)]
          [err "Offline"]
          [else ""]))
  (when (> (string-length status-txt) 0)
    (define sw (text-width status-txt 'ui-small))
    (when (> w (+ 360 sw))
      (draw-text (- w sw 14) (+ top (/ (- ch (font-line-height 'ui-small)) 2))
                 status-txt 'text-faint 'ui-small)))
  ;; Second row: Source segmented control + filter field
  (define row2 (+ tools-end 8))
  (define seg-choices
    (list (cons "All" 'all)
          (cons "Daily Sun" 'daily-sun)
          (cons "Business" 'business)
          (cons "Google" 'google)))
  (define seg-w (min (max 240 (ui-segmented-width seg-choices)) (- w 20)))
  (ui-segmented ui 'source 10 row2 seg-w ch seg-choices
                (window-ref win 'source 'all)
                (lambda (k) (window-set! win 'source k)))
  (define filter-x (+ 10 seg-w 10))
  (define filter-w (- w filter-x 10))
  (define y0
    (cond
      [(>= filter-w 140)
       (ui-text-field ui 'filter filter-x row2 filter-w ch
                      (window-ref win 'filter "")
                      (lambda (s) (window-set! win 'filter s))
                      'placeholder "Filter Flagstaff news…")
       (+ row2 ch 8)]
      [else
       (define fy (+ row2 ch 6))
       (ui-text-field ui 'filter 10 fy (- w 20) ch
                      (window-ref win 'filter "")
                      (lambda (s) (window-set! win 'filter s))
                      'placeholder "Filter Flagstaff news…")
       (+ fy ch 8)]))
  (ui-separator ui 0 y0 w)
  (define y1
    (if (and err (pair? items))
        (+ y0 1 (ui-banner ui 'err-banner 0 (+ y0 1) w
                           (format "Refresh failed: ~a" err)
                           "Retry" (lambda () (start-fetch! win))))
        (+ y0 1)))
  (cond
    [(and loading? (null? items))
     (ui-status-page ui 'loading 0 y1 w (- h y1)
                     "⛰" "Loading Flagstaff, AZ News…"
                     "Fetching Arizona Daily Sun, Flagstaff Business News, and Google News")]
    [(and err (null? items))
     (ui-status-page ui 'failed 0 y1 w (- h y1)
                     "!" "Could not load Flagstaff news"
                     (text-fit err (- w 48) 'ui)
                     'button (list "Retry" (lambda () (start-fetch! win))))]
    [(null? visible)
     (ui-status-page ui 'empty 0 y1 w (- h y1)
                     "∅" "No matching stories"
                     "Try clearing the filter or switching sources")]
    [else
     (define body-h (- h y1))
     (define lw (ui-split ui 'split 0 y1 w body-h (min 360 (floor->int (* w 0.48))) 'least 200))
     ;; Left pane: Headlines table
     (ui-table ui 'headlines 0 y1 (- lw 2) body-h
               '((source "Source" 95) (title "Headline" 0))
               visible
               selected
               (lambda (it) (window-set! win 'selected (news-item-id it)))
               (lambda (it key cx cy cw ch flags)
                 (case key
                   [(source) (news-item-source it)]
                   [else (news-item-title it)])))
     ;; Right pane: Story details
     (define rx (+ lw 14))
     (define rw (max 120 (- w rx 14 (ui-scrollbar-inset 'right))))
     (if (not selected)
         (ui-status-page ui 'none (+ lw 2) y1 (- w lw 2) body-h
                         "⛰" "Select a story" "Choose a headline on the left to read its summary")
         (ui-scroll ui 'detail (+ lw 2) y1 (- w lw 2) body-h
           (lambda (top-y)
             (define dy (+ top-y 14))
             (define meta
               (if (> (string-length (news-item-date selected)) 0)
                   (format "~a  ·  ~a" (news-item-source selected) (news-item-date selected))
                   (news-item-source selected)))
             (draw-text rx dy (text-fit meta rw 'ui-small-bold) 'accent 'ui-small-bold)
             (define dy1 (+ dy (font-line-height 'ui-small-bold) 8))
             (define dy2 (+ (ui-paragraph ui rx dy1 rw (news-item-title selected) 'text 'heading) 10))
             (ui-separator ui rx dy2 rw)
             (define dy3 (+ dy2 12))
             (define dy4 (+ (ui-paragraph ui rx dy3 rw (news-item-summary selected) 'text 'ui) 16))
             (define link (news-item-link selected))
             (define dy5
               (if (> (string-length link) 0)
                   (let ([y-btns
                          (ui-toolbar ui 'story-actions rx dy4 rw
                            (list (list 'read "Open in Browser"
                                        (lambda ()
                                          (send-url link)
                                          (notify "Opened story in browser" 'green))
                                        'primary)
                                  (list 'copy-url "Copy URL"
                                        (lambda ()
                                          (clipboard-put! link)
                                          (notify "Link copied" 'green)))))])
                     (define ly (+ y-btns 10))
                     (+ (ui-paragraph ui rx ly rw link 'text-faint 'ui-small) 12))
                   dy4))
             (+ dy5 16))))])
  (ui-end! ui w h))

(define-app (flagstaff) "Flagstaff" 'icon flagstaff-icon
  (define ui (make-ui))
  (apply open-window "Flagstaff" 'size '(840 . 520) 'min-size '(520 . 320)
    'items '() 'warnings '() 'source 'all 'filter "" 'selected #f
    'updated #f 'loading? #f 'error #f 'worker #f
    'open (lambda (win) (start-fetch! win))
    'close (lambda (win)
             (define p (window-ref win 'worker #f))
             (when (and p (not (proc-done? p))) (kill! p)))
    'draw (lambda (win w h) (flagstaff-draw ui win w h))
    (ui-handlers ui)))
