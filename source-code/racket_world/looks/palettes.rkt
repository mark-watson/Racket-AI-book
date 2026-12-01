#lang racket/base
;; looks/palettes: Schevana's palettes (MIT, (c) 2026 Pavel Uvarov; see
;; CREDITS.md). A palette names about twenty colors, and the theme computes
;; the rest from them.

(require "../core/theme.rkt")

(define-palette tokyo-night "Tokyo Night"
  '())

(define-palette adwaita "Adwaita"
  '(bg-0 #xffffff bg-1 #xfafafb bg-2 #xffffff bg-3 #xe6e6e7
    text #x323237 text-dim #x8c8c8f text-faint #xaaaaad accent #x3584e4
    accent-2 #x9141ac red #xe01b24 orange #xe66100 yellow #xe5a50a
    green #x2ec27e cyan #x0f9ac8 teal #x2190a4 magenta #xc061cb
    desktop-top #x5789ca desktop-bottom #x023c88 watermark #xffffff panel #x000000
    panel-text #xffffff panel-dim #x8c8c8c panel-hover #x2b2b2b window-border #xdcdcde
    window-border-focus #xdbdbdb title-bg #xfafafb title-bg-focus #xfafafb title-text #x323237
    title-text-dim #x969699 selection #xc2daf7))

(define-palette adwaita-dark "Adwaita Dark"
  '(bg-0 #x1d1d20 bg-1 #x222226 bg-2 #x333337 bg-3 #x38383c
    text #xffffff text-dim #x9c9c9d text-faint #x7a7a7d accent #x3584e4
    accent-2 #xc061cb red #xf66151 orange #xffa348 yellow #xf8e45c
    green #x57e389 cyan #x7ad9f1 teal #x78e9ab magenta #xdc8add
    desktop-top #x2e4a7b desktop-bottom #x06194b watermark #xffffff panel #x000000
    panel-text #xffffff panel-dim #x8c8c8c panel-hover #x2b2b2b window-border #x434347
    window-border-focus #x2e2e32 title-bg #x222226 title-bg-focus #x222226 title-text #xffffff
    title-text-dim #x919193 selection #x243c5b))

(define-palette catppuccin "Catppuccin"
  '(bg-0 #x181825 bg-1 #x1e1e2e bg-2 #x252537 bg-3 #x313244
    text #xcdd6f4 text-dim #xbac2de text-faint #x6c7086 accent #x89b4fa
    accent-2 #xcba6f7 red #xf38ba8 orange #xfab387 yellow #xf9e2af
    green #xa6e3a1 cyan #x89dceb teal #x94e2d5 magenta #xf5c2e7
    desktop-top #x1e1e2e desktop-bottom #x302845 watermark #xffffff panel #x11111b))

(define-palette crayons "Crayons"
  '(bg-0 #xfffdf5 bg-1 #xfff8e7 bg-2 #xffefc9 bg-3 #xffe3a3
    text #x2b2118 text-dim #x5a4634 text-faint #x9c8569 accent #x1e6fe8
    accent-2 #x9b4dca red #xe4322b orange #xc26b11 yellow #xa27c00
    green #x24935e cyan #x0089b4 teal #x009185 magenta #xde4490
    desktop-top #x7ec8ff desktop-bottom #x9ae66e watermark #xffffff panel #x2f4f3a
    panel-text #xfff8e7 panel-dim #xb9c9bd panel-hover #x3f6b4e))

(define-palette forest "Forest"
  '(bg-0 #x0f1a14 bg-1 #x15241b bg-2 #x1c3024 bg-3 #x26402f
    text #xe3ecdf text-dim #xb5c7ad text-faint #x6f8a6c accent #xa3d977
    accent-2 #xe0a645 red #xe06c5c orange #xe59a3e yellow #xe6c75a
    green #x6fcf6a cyan #x6bc8c3 teal #x4fb39d magenta #xc58ad6
    desktop-top #x0b1410 desktop-bottom #x1f3b2a watermark #xc8e6c0 panel #x0b1410))

(define-palette genera "Genera"
  '(bg-0 #xffffff bg-1 #xffffff bg-2 #xf0f0f0 bg-3 #xd8d8d8
    text #x000000 text-dim #x222222 text-faint #x666666 accent #x000000
    accent-2 #x444444 red #x8b0000 orange #x6b4400 yellow #x5c5c00
    green #x1f5f1f cyan #x1f5566 teal #x1f5f55 magenta #x661f66
    desktop-top #xffffff desktop-bottom #xffffff watermark #x000000 panel #x000000
    panel-text #xffffff panel-dim #xb4b4b4 panel-hover #x383838))

(define-palette gruvbox "Gruvbox"
  '(bg-0 #x1d2021 bg-1 #x282828 bg-2 #x32302f bg-3 #x3c3836
    text #xebdbb2 text-dim #xd5c4a1 text-faint #x928374 accent #x83a598
    accent-2 #xd3869b red #xfb4934 orange #xfe8019 yellow #xfabd2f
    green #xb8bb26 cyan #x8ec07c teal #x8ec07c magenta #xd3869b
    desktop-top #x1d2021 desktop-bottom #x473c2e watermark #xfbf1c7 panel #x161819))

(define-palette interlisp "Interlisp"
  '(bg-0 #xffffff bg-1 #xffffff bg-2 #xf0f0f0 bg-3 #xd8d8d8
    text #x000000 text-dim #x2a2a2a text-faint #x6a6a6a accent #x000000
    accent-2 #x555555 red #x8b0000 orange #x6b4400 yellow #x5c5c00
    green #x1f5f1f cyan #x1f5566 teal #x1f5f55 magenta #x661f66
    desktop-top #xffffff desktop-bottom #x000000 watermark #x000000 panel #xffffff))

(define-palette neon "Neon"
  '(bg-0 #x07070f bg-1 #x0d0d1a bg-2 #x15152a bg-3 #x1f1f3a
    text #xe8e8ff text-dim #xb4b4d8 text-faint #x6a6a92 accent #xff2bd6
    accent-2 #x19e6ff red #xff3c5a orange #xff8a1f yellow #xf5ff3c
    green #x39ff8a cyan #x19e6ff teal #x2ad6c0 magenta #xc04bff
    desktop-top #x05050c desktop-bottom #x2b0d45 watermark #xff2bd6 panel #x05050c
    panel-text #xe8e8ff panel-dim #x7a7aa8 panel-hover #x1a1a33))

(define-palette nord "Nord"
  '(bg-0 #x242933 bg-1 #x2e3440 bg-2 #x353c4a bg-3 #x3b4252
    text #xeceff4 text-dim #xd8dee9 text-faint #x6d7a96 accent #x88c0d0
    accent-2 #xb48ead red #xbf616a orange #xd08770 yellow #xebcb8b
    green #xa3be8c cyan #x8fbcbb teal #x8fbcbb magenta #xb48ead
    desktop-top #x252a34 desktop-bottom #x3a4660 watermark #xffffff panel #x1f232b))

(define-palette open-look "OPEN LOOK"
  '(bg-0 #xffffff bg-1 #xcccccc bg-2 #xb7b7b7 bg-3 #xa5a5a5
    text #x000000 text-dim #x333333 text-faint #x666666 accent #x000000
    accent-2 #x666666 red #xb0202c orange #xa04e00 yellow #x7a5c00
    green #x2a6e27 cyan #x145f78 teal #x166459 magenta #x86266f
    desktop-top #x40a0c0 desktop-bottom #x40a0c0 watermark #xffffff panel #xcccccc
    panel-text #x000000 panel-dim #x666666 panel-hover #xb7b7b7 window-border #x000000
    window-border-focus #x000000))

(define-palette p4 "P4 white"
  '(bg-0 #xc6d4d9 bg-1 #xc6d4d9 bg-2 #xbbc8cd bg-3 #xb0bcc0
    text #x372f27 text-dim #x372f27 text-faint #x737778 accent #x372f27
    accent-2 #x372f27 accent-ink #xc6d4d9 red #x372f27 orange #x372f27
    yellow #x372f27 green #x372f27 cyan #x372f27 teal #x372f27
    magenta #x372f27 desktop-top #xc6d4d9 desktop-bottom #x372f27 watermark #x372f27
    panel #xc6d4d9))

(define-palette paper "Paper"
  '(bg-0 #xfbfaf7 bg-1 #xf4f2ee bg-2 #xe9e6df bg-3 #xdcd7ce
    text #x2b2a33 text-dim #x4f4d5a text-faint #x8b8794 accent #x3b6fd8
    accent-2 #x8a4fd0 red #xd43f4d orange #xc96a12 yellow #xa87b00
    green #x3d8a3a cyan #x1f88a8 teal #x238a7a magenta #xb0399a
    desktop-top #xe9e5dd desktop-bottom #xc9d3e6 watermark #x000000 panel #xece9e3))

(define-palette phosphor "Phosphor"
  '(bg-0 #x000000 bg-1 #x041006 bg-2 #x0a1c0c bg-3 #x112914
    text #x3dff6e text-dim #x2bb84f text-faint #x1a7a36 accent #x7dffa0
    accent-2 #xffb000 red #xff8f3f orange #xffb347 yellow #xd4ff5c
    green #x3dff6e cyan #x8cffe0 teal #x5fe3b3 magenta #xb6ff9e
    desktop-top #x000000 desktop-bottom #x06260f watermark #x3dff6e panel #x000000
    panel-text #x3dff6e panel-dim #x1f9a44 panel-hover #x0e3a18))

(define-palette sakura "Sakura"
  '(bg-0 #xfff7fa bg-1 #xfdeef3 bg-2 #xf9dde6 bg-3 #xf2c9d6
    text #x4a2b36 text-dim #x7a5362 text-faint #xa17e8a accent #xd03169
    accent-2 #x7c5cbf red #xd62839 orange #xbb6c2e yellow #xa07900
    green #x468d51 cyan #x2886a9 teal #x268b7f magenta #xc13f9e
    desktop-top #xf7c7d6 desktop-bottom #xdceefb watermark #x8c1d3f panel #xfbe4ec))

(define-palette sunset "Sunset"
  '(bg-0 #x1d1026 bg-1 #x26152f bg-2 #x35203f bg-3 #x4a2d52
    text #xffe9d6 text-dim #xe2b8a3 text-faint #xa07e85 accent #xff8c42
    accent-2 #xff5e8a red #xff5c5c orange #xffa347 yellow #xffd166
    green #x9ad67a cyan #x74d3f2 teal #x5ec8b0 magenta #xe07be0
    desktop-top #x2a1540 desktop-bottom #xff7b3d watermark #xffd9b0 panel #x150a1c))

(define-palette terracotta "Terracotta"
  '(bg-0 #xf6ead9 bg-1 #xf0dfc8 bg-2 #xe5cba8 bg-3 #xd6b48a
    text #x3b2416 text-dim #x6b4a33 text-faint #x997458 accent #xab4b26
    accent-2 #x2f6f73 red #xb8322a orange #xaf6124 yellow #x906e10
    green #x537f32 cyan #x257b8c teal #x2b7f6c magenta #xa64b86
    desktop-top #xe9c79a desktop-bottom #xb2632f watermark #x5a2e14 panel #x3b2416
    panel-text #xf6ead9 panel-dim #xcdb59c panel-hover #x553625))

