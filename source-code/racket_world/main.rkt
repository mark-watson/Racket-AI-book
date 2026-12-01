#lang racket/base
;; racket_world: what an app sees. (require racket_world) from a file in
;; ~/racket_world.d/apps, or write it in #lang racket_world.

(require "core/base.rkt" "core/theme.rkt" "core/draw.rkt" "core/windows.rkt"
         "core/world.rkt" "core/apps.rkt" "core/env.rkt" "core/loader.rkt"
         "kits/ui.rkt" "kits/pixmap.rkt" "kits/edit.rkt"
         "desktop-ui/menu.rkt" "desktop-ui/launcher.rkt"
         "desktop-ui/toasts.rkt" "desktop-ui/bars.rkt"
         "desktop-ui/actions.rkt")
(provide
 ;; small things
 now-ms sleep-ms clamp opt opt-flag? define-opts plist-ref plist-set
 world-home write-data-file read-data-file round->int floor->int ceil->int
 string-contains-ci?
 (all-from-out "core/draw.rkt")
 (except-out (all-from-out "core/theme.rkt")
             look-sources style-table set-world-value-proc! theme-data-load!
             (struct-out acolor))
 (except-out (all-from-out "core/windows.rkt")
             set-redraw-proc! set-cursor-proc! set-screen-size! render-world!
             handle-event! backing-scale debug-window-proc on-frame! frame-part
             mouse-captured? call-with-window-box surface-grab! surface-grabbed)
 (except-out (all-from-out "core/world.rkt")
             set-world-namespace! proc-changed-hook world-eventspace
             world-changed! value-in (struct-out proc) (struct-out err))
 proc? proc-name proc-id proc-state proc-result proc-started
 err? err-time err-who err-exn
 (all-from-out "core/apps.rkt")
 (all-from-out "core/env.rkt")
 reload! user-folders loaded-files load-app-file!
 loaded-path loaded-error loaded-apps
 (all-from-out "kits/ui.rkt") (all-from-out "kits/pixmap.rkt")
 clipboard-text clipboard-put!
 open-menu! close-menu! draw-menu draw-menu* open-window-menu!
 open-launcher! toggle-launcher! add-launcher-action!
 notify draw-toasts draw-toasts*
 draw-wallpaper draw-wallpaper* draw-topbar draw-topbar* draw-taskbar draw-taskbar*
 add-status-segment! remove-status-segment!
 screenshot! full-screen! quit-world!)
