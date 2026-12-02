#lang racket/base
;; apps/mark-info: fetches https://markwatson.com and displays a concise summary.

(require "common.rkt"
         racket/date racket/port
         net/url net/sendurl json)
(provide mark-info fetch-mark-info parse-mark-info mark-info->text)

(define site-url "https://markwatson.com")

;; ------------------------------------------------------------------ HTML utils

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

(define (strip-tags html)
  (define no-scripts
    (regexp-replace* #px"(?is:<(script|style)[^>]*>.*?</\\1>)" html " "))
  (define with-breaks
    (regexp-replace* #px"(?i:<br\\s*/?>|</p>|</li>|</h[1-6]>)" no-scripts "\n"))
  (define no-inline
    (regexp-replace* #px"(?i:</?(?:a|b|i|em|strong|span|code|small|sup|sub)\\b[^>]*>)" with-breaks ""))
  (define plain (regexp-replace* #px"<[^>]+>" no-inline " "))
  (clean-ws (decode-entities plain)))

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
                                          "Accept: text/html,application/xhtml+xml,*/*")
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
    [(not out) (error 'mark-info "Request timed out after ~a seconds" timeout-sec)]
    [(eq? (car out) 'err) (raise (cdr out))]
    [else (cdr out)]))

;; ------------------------------------------------------------------ parsing

(define (first-match rx s [group 1])
  (define m (regexp-match rx s))
  (and m (list-ref m group)))

(define (extract-meta html attr value)
  (define rx1 (pregexp (format "(?is:<meta[^>]*~a=[\"']~a[\"'][^>]*content=[\"']([^\"']*)[\"'][^>]*>)"
                               attr (regexp-quote value))))
  (define rx2 (pregexp (format "(?is:<meta[^>]*content=[\"']([^\"']*)[\"'][^>]*~a=[\"']~a[\"'][^>]*>)"
                               attr (regexp-quote value))))
  (define raw (or (first-match rx1 html) (first-match rx2 html)))
  (and raw (clean-ws (decode-entities raw))))

(define (extract-json-ld html)
  (define raw (first-match #px"(?is:<script[^>]*type=[\"']application/ld\\+json[\"'][^>]*>(.*?)</script>)" html))
  (and raw
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (string->jsexpr raw))))

(define (extract-stats html)
  (for/list ([m (in-list (regexp-match*
                          #px"(?is:<span[^>]*class=[\"'][^\"']*stat-number[^\"']*[\"'][^>]*>(.*?)</span>\\s*<span[^>]*class=[\"'][^\"']*stat-label[^\"']*[\"'][^>]*>(.*?)</span>)"
                          html #:match-select cdr))])
    (cons (strip-tags (car m)) (strip-tags (cadr m)))))

(define (extract-sections html)
  (define raw-sections
    (regexp-match* #px"(?is:<section\\b[^>]*>(.*?)</section>)" html #:match-select cadr))
  (for/list ([sec (in-list raw-sections)]
             #:do [(define h2 (first-match #px"(?is:<h2[^>]*>(.*?)</h2>)" sec))]
             #:when h2)
    (define heading (strip-tags h2))
    (define h3s
      (for/list ([h (in-list (regexp-match* #px"(?is:<h3[^>]*>(.*?)</h3>)" sec #:match-select cadr))])
        (strip-tags h)))
    (define first-p
      (let ([p (first-match #px"(?is:<p[^>]*>(.*?)</p>)" sec)])
        (if p (strip-tags p) "")))
    (list heading (filter (lambda (x) (> (string-length x) 0)) h3s) first-p)))

(define (extract-links html ld)
  (define seen (make-hash))
  (define result '())
  (define (add! label url)
    (when (and (string? url) (not (string=? url "")) (not (hash-has-key? seen url)))
      (hash-set! seen url #t)
      (set! result (cons (cons label url) result))))
  (add! "Website" site-url)
  (when (hash? ld)
    (for ([u (in-list (hash-ref ld 'sameAs '()))])
      (when (string? u)
        (define label
          (cond [(string-contains-ci? u "github") "GitHub"]
                [(string-contains-ci? u "substack") "Substack"]
                [(string-contains-ci? u "leanpub") "Leanpub"]
                [(string-contains-ci? u "blogspot") "Blog"]
                [else u]))
        (add! label u))))
  (for ([m (in-list (regexp-match* #px"(?is:<a\\b[^>]*href=[\"'](https?://[^\"']+|/[^\"'#][^\"']*)[\"'][^>]*>(.*?)</a>)"
                                   html #:match-select cdr))])
    (define href (car m))
    (define label (strip-tags (cadr m)))
    (define full-url (if (string-prefix? href "/") (string-append site-url href) href))
    (when (and (> (string-length label) 1)
               (<= (string-length label) 40)
               (not (string-contains-ci? label "read free"))
               (not (string-contains-ci? label "purchase"))
               (not (string-contains-ci? full-url "googletagmanager"))
               (or (string-contains-ci? full-url "blogspot")
                   (string-contains-ci? full-url "substack")
                   (string-contains-ci? full-url "github.com/mark-watson")
                   (string-contains-ci? full-url "leanpub.com/u/")
                   (string-contains-ci? full-url "flagstaff")))
      (add! label full-url)))
  (reverse result))

(define (format-time-now)
  (define d (current-date))
  (define (p n) (~r n #:min-width 2 #:pad-string "0"))
  (format "~a:~a:~a" (p (date-hour d)) (p (date-minute d)) (p (date-second d))))

(define (parse-mark-info html)
  (define ld (extract-json-ld html))
  (define raw-title (first-match #px"(?is:<title[^>]*>(.*?)</title>)" html))
  (define title (or (and (hash? ld) (hash-ref ld 'name #f))
                    (and raw-title (strip-tags raw-title))
                    "Mark Watson"))
  (define subtitle (or (and (hash? ld) (hash-ref ld 'jobTitle #f))
                       (and raw-title (strip-tags raw-title))
                       ""))
  (define meta-desc (or (extract-meta html "name" "description")
                        (extract-meta html "property" "og:description")
                        (and (hash? ld) (hash-ref ld 'description #f))
                        ""))
  (define hero-p
    (let ([m (first-match #px"(?is:<p[^>]*class=[\"'][^\"']*hero-tagline[^\"']*[\"'][^>]*>(.*?)</p>)" html)])
      (and m (strip-tags m))))
  (define summary
    (cond
      [(> (string-length meta-desc) 40) meta-desc]
      [(and hero-p (> (string-length hero-p) 20)) hero-p]
      [else "Summary unavailable."]))
  (define email (and (hash? ld) (hash-ref ld 'email #f)))
  (hasheq 'title title
          'subtitle subtitle
          'summary summary
          'email (or email "")
          'stats (extract-stats html)
          'sections (extract-sections html)
          'links (extract-links html ld)
          'fetched-at (format-time-now)))

(define (fetch-mark-info)
  (parse-mark-info (fetch-url-string site-url)))

(define (mark-info->text info)
  (define stats-str
    (string-join
     (for/list ([s (in-list (hash-ref info 'stats '()))])
       (format "~a ~a" (car s) (cdr s)))
     " · "))
  (define sections-str
    (string-join
     (for/list ([sec (in-list (hash-ref info 'sections '()))])
       (define h (car sec))
       (define subs (cadr sec))
       (if (null? subs)
           (format "- ~a" h)
           (format "- ~a: ~a" h (string-join subs ", "))))
     "\n"))
  (define links-str
    (string-join
     (for/list ([lnk (in-list (hash-ref info 'links '()))])
       (format "- ~a: ~a" (car lnk) (cdr lnk)))
     "\n"))
  (string-join
   (filter (lambda (s) (> (string-length (string-trim s)) 0))
           (list (format "~a — ~a" (hash-ref info 'title "") (hash-ref info 'subtitle ""))
                 stats-str
                 (hash-ref info 'summary "")
                 (if (string=? sections-str "") "" (string-append "Highlights:\n" sections-str))
                 (if (string=? links-str "") "" (string-append "Links:\n" links-str))))
   "\n\n"))

;; ------------------------------------------------------------------ icon & app

(define (mark-info-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-box 3 2.5 18 19 (icon-ink flags 'bg-2) 3)
    (stroke-box 3 2.5 18 19 (icon-ink flags 'accent) 1.5 3)
    (fill-box 6 6 12 3 (icon-ink flags 'accent) 1)
    (fill-box 6 11.5 12 1.8 (icon-ink flags 'text) 0.9)
    (fill-box 6 15 9 1.8 (icon-ink flags 'text-dim) 0.9)
    (fill-box 6 18.2 6 1.6 (icon-ink flags 'text-faint) 0.8)))

(define (start-fetch! win)
  (define prev (window-ref win 'worker #f))
  (when (and prev (not (proc-done? prev)))
    (kill! prev))
  (window-set! win 'loading? #t)
  (window-set! win 'error #f)
  (define p
    (spawn 'mark-info-fetch
           (lambda ()
             (define res
               (with-handlers ([exn:fail? (lambda (e) (cons 'err (exn-message e)))])
                 (cons 'ok (fetch-mark-info))))
             (run-in-world
              (lambda ()
                (when (window-open? win)
                  (window-set! win 'loading? #f)
                  (if (eq? (car res) 'ok)
                      (begin
                        (window-set! win 'info (cdr res))
                        (window-set! win 'error #f))
                      (window-set! win 'error (cdr res)))))))))
  (window-set! win 'worker p))

(define (draw-stat-cards x y w stats)
  (cond
    [(null? stats) y]
    [else
     (define n (length stats))
     (define gap 10)
     (define cw (/ (- w (* gap (sub1 n))) n))
     (define ch 58)
     (for ([st (in-list stats)] [i (in-naturals)])
       (define sx (+ x (* i (+ cw gap))))
       (ui-card #f sx y cw ch)
       (text-draw-centered sx (+ y 6) cw 26 (car st) 'accent 'heading)
       (text-draw-centered sx (+ y 32) cw 20 (text-fit (cdr st) (- cw 8) 'ui-small) 'text-dim 'ui-small))
     (+ y ch 14)]))

(define (mark-info-draw ui win w h)
  (ui-begin! ui)
  (define info (window-ref win 'info #f))
  (define loading? (window-ref win 'loading? #f))
  (define err (window-ref win 'error #f))
  (define top 8)
  (define tools-end
    (ui-toolbar ui 'tools 12 top (- w 24)
      (list (list 'refresh (if loading? "Loading…" "Refresh")
                  (lambda () (start-fetch! win))
                  'primary 'disabled loading?)
            (list 'open "Open Site"
                  (lambda ()
                    (send-url site-url)
                    (notify "Opened markwatson.com" 'green)))
            (list 'copy "Copy Summary"
                  (lambda ()
                    (when info
                      (clipboard-put! (mark-info->text info))
                      (notify "Summary copied" 'green)))
                  'disabled (not info)))))
  ;; Right-aligned status text on toolbar line
  (define status-txt
    (cond [loading? "Fetching markwatson.com…"]
          [info (format "Updated ~a" (hash-ref info 'fetched-at ""))]
          [err "Offline"]
          [else ""]))
  (when (> (string-length status-txt) 0)
    (define sw (text-width status-txt 'ui-small))
    (when (> w (+ 320 sw))
      (draw-text (- w sw 14) (+ top (/ (- (ui-control-height) (font-line-height 'ui-small)) 2))
                 status-txt 'text-faint 'ui-small)))
  (define y0 (+ tools-end 8))
  (ui-separator ui 0 y0 w)
  (define y1
    (if (and err info)
        (+ y0 1 (ui-banner ui 'err-banner 0 (+ y0 1) w
                           (format "Refresh failed: ~a" err)
                           "Retry" (lambda () (start-fetch! win))))
        (+ y0 1)))
  (cond
    [(and loading? (not info))
     (ui-status-page ui 'loading 0 y1 w (- h y1)
                     "λ" "Fetching markwatson.com…"
                     "Collecting overview, stats, sections, and links")]
    [(and err (not info))
     (ui-status-page ui 'failed 0 y1 w (- h y1)
                     "!" "Could not load markwatson.com"
                     (text-fit err (- w 48) 'ui)
                     'button (list "Retry" (lambda () (start-fetch! win))))]
    [info
     (define pad 16)
     (define cw (- w (* 2 pad) (ui-scrollbar-inset 'right) (ui-scrollbar-inset 'left)))
     (define cx (+ pad (ui-scrollbar-inset 'left)))
     (ui-scroll ui 'body 0 y1 w (- h y1)
       (lambda (top-y)
         (define y (+ top-y 14))
         ;; Title & subtitle
         (draw-text cx y (text-fit (hash-ref info 'title "Mark Watson") cw 'title) 'text 'title)
         (define y2 (+ y (font-line-height 'title) 4))
         (define sub (hash-ref info 'subtitle ""))
         (define y3
           (if (> (string-length sub) 0)
               (+ (ui-paragraph ui cx y2 cw sub 'accent 'ui-bold) 10)
               (+ y2 6)))
         ;; Stats cards
         (define y4 (draw-stat-cards cx y3 cw (hash-ref info 'stats '())))
         ;; Overview section
         (define y5 (ui-section ui cx y4 cw "Overview"))
         (define y6 (+ (ui-paragraph ui cx y5 cw (hash-ref info 'summary "") 'text 'ui) 16))
         ;; Page Sections
         (define secs (hash-ref info 'sections '()))
         (define y7
           (if (null? secs)
               y6
               (let ([sy (ui-section ui cx y6 cw "Highlights from markwatson.com")])
                 (for/fold ([cy sy]) ([sec (in-list secs)])
                   (define heading (car sec))
                   (define subs (cadr sec))
                   (define excerpt (caddr sec))
                   (draw-text cx cy (text-fit heading cw 'ui-bold) 'text 'ui-bold)
                   (define cy1 (+ cy (font-line-height 'ui-bold) 3))
                   (define cy2
                     (if (null? subs)
                         cy1
                         (+ (ui-paragraph ui (+ cx 8) cy1 (- cw 8)
                                          (string-append "• " (string-join subs "  •  "))
                                          'accent 'ui-small)
                            3)))
                   (define cy3
                     (if (> (string-length excerpt) 0)
                         (+ (ui-paragraph ui (+ cx 8) cy2 (- cw 8)
                                          (if (> (string-length excerpt) 240)
                                              (string-append (substring excerpt 0 237) "…")
                                              excerpt)
                                          'text-dim 'ui-small)
                            10)
                         (+ cy2 8)))
                   cy3))))
         ;; Links
         (define links (hash-ref info 'links '()))
         (define y8
           (if (null? links)
               y7
               (let ([ly (+ y7 6)])
                 (ui-rows ui 'links cx ly cw
                   (for/list ([lnk (in-list links)])
                     (list (car lnk) (cdr lnk) 0 #f
                           'on-press (lambda ()
                                       (send-url (cdr lnk))
                                       (notify (format "Opened ~a" (car lnk)) 'green))))
                   'title "Links & Profiles"))))
         (+ y8 18)))]
    [else
     (ui-status-page ui 'empty 0 y1 w (- h y1)
                     "λ" "MarkInfo" "Click Refresh to fetch https://markwatson.com"
                     'button (list "Refresh" (lambda () (start-fetch! win))))])
  (ui-end! ui w h))

(define-app (mark-info) "MarkInfo" 'icon mark-info-icon
  (define ui (make-ui))
  (apply open-window "MarkInfo" 'size '(660 . 560) 'min-size '(420 . 320)
    'info #f 'loading? #f 'error #f 'worker #f
    'open (lambda (win) (start-fetch! win))
    'close (lambda (win)
             (define p (window-ref win 'worker #f))
             (when (and p (not (proc-done? p))) (kill! p)))
    'draw (lambda (win w h) (mark-info-draw ui win w h))
    (ui-handlers ui)))
