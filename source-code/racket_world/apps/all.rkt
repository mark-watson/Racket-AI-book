#lang racket/base
;; The built-in apps. What each one exports is the world's.
(require "repl.rkt" "clock.rkt" "settings.rkt" "monitor.rkt" "tasks.rkt" "envs.rkt"
         "reminders.rkt" "recent-calendar.rkt" "recent-email.rkt")
(provide (all-from-out "repl.rkt" "clock.rkt" "settings.rkt" "monitor.rkt" "tasks.rkt" "envs.rkt"
                       "reminders.rkt" "recent-calendar.rkt" "recent-email.rkt"))
