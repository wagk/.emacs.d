;; -*- lexical-binding: nil; -*-

;; A parallel `config-theme' carrying the eva02 palette instead of
;; solarized. Everything below the palette -- the `sol-*' variables, the
;; `sol-*' faces, `--set-default-face', `--set-background' -- is
;; identical to `config-theme', so `diff config-theme.el
;; config-theme-eva02.el' should show only this header, the palette
;; alist, and the `provide' forms at the bottom.
;;
;; Switch by editing the `require' in `config.el':
;;
;;   (require 'config-theme)        ; solarized
;;   (require 'config-theme-eva02)  ; eva02
;;
;; Only one may be loaded. This file also provides the `config-theme'
;; feature, so the `(require 'config-theme)' in `config-todo.el',
;; `config-todo-tests.el' and `jj/config-jj-blame-mode.el' is satisfied
;; without pulling the solarized palette back in on top of this one.

;; Ported from `eva02-theme.el', a ThemeCreator `deftheme' this
;; configuration cannot use directly: nothing here loads themes, every
;; face is built on the `sol-*' variables instead. So the port is a
;; re-mapping of eva02's 20 colours onto solarized's 16 slots.
;;
;; Solarized's base ramp runs from the darkest background (base03) to
;; the lightest (base3); in a dark frame base0 is body text and
;; base1/base2/base3 are progressively stronger emphasis. eva02's
;; brightest colour, fg1 #FF5701, is its *body text*, so anchoring base0
;; there leaves nothing in-palette above it. base1/base2/base3 are
;; therefore derived per-channel by lightening #FF5701 toward white,
;; c + (255 - c) * f, for f = 0.25, 0.50, 0.75.
;;
;; Contrast is the WCAG relative-luminance ratio against base03
;; #280000. Solarized's own dark-frame body text (base0 #839496 on
;; base03 #002b36) measures 4.75:1, for comparison.
;;
;; | SLOT    | HEX     | EVA02 SOURCE        | VS #280000 |
;; |---------|---------|---------------------|------------|
;; | base03  | #280000 | bg1                 |     1.00:1 |
;; | base02  | #391414 | bg2                 |     1.18:1 |
;; | base01  | #601000 | comment             |     1.44:1 |
;; | base00  | #c24201 | fg4                 |     3.74:1 |
;; | base0   | #FF5701 | fg1 (body text)     |     6.07:1 |
;; | base1   | #ff8140 | fg1 lightened 25%   |     7.77:1 |
;; | base2   | #ffab80 | fg1 lightened 50%   |    10.45:1 |
;; | base3   | #ffd5c0 | fg1 lightened 75%   |    14.25:1 |
;; | yellow  | #d09000 | keyword, type       |     7.04:1 |
;; | orange  | #ff8800 | warning2            |     8.05:1 |
;; | red     | #ff0000 | warning             |     4.82:1 |
;; | magenta | #eb5001 | fg2                 |     5.21:1 |
;; | violet  | #d64901 | fg3                 |     4.41:1 |
;; | blue    | #9abf10 | builtin, func       |     9.02:1 |
;; | cyan    | #B1D631 | str                 |    11.50:1 |
;; | green   | #00AA00 | const               |     6.19:1 |
;;
;; Consequences worth knowing about:
;;
;; - eva02 has no cool-hue accents, so magenta and violet land on two
;;   adjacent burnt oranges. Faces that need several accents to stay
;;   mutually distinct read flatter: `orderless-match-face-0' ..  `-3'
;;   in `config-completions.el', the rainbow-delimiter faces in
;;   `config-prelude.el', and the magit ref faces in `config-git.el'.
;; - eva02's bg3 #4a2929 and bg4 #5c3d3d have no slot and go unused.
;; - Light frames come out #c24201 on #ffd5c0, 3.81:1. eva02 is a
;;   dark-only theme; this is a usable inversion, not a designed light
;;   mode.
;; - eva02 ships no separate terminal palette, so each `sol-termcol-*'
;;   alias follows its GUI colour, exactly as in `config-theme'.

;; Declare the solarized color variables so the byte-compiler doesn't
;; treat them as free variables. The actual values are assigned by the
;; `dolist' below (and may be pre-set in `local.el', in which case
;; assignment is skipped).
(defvar sol-base03)         (defvar sol-base02)         (defvar sol-base01)         (defvar sol-base00)
(defvar sol-base0)          (defvar sol-base1)          (defvar sol-base2)          (defvar sol-base3)
(defvar sol-yellow)         (defvar sol-orange)         (defvar sol-red)            (defvar sol-magenta)
(defvar sol-violet)         (defvar sol-blue)           (defvar sol-cyan)           (defvar sol-green)
(defvar sol-termcol-base03) (defvar sol-termcol-base02) (defvar sol-termcol-base01) (defvar sol-termcol-base00)
(defvar sol-termcol-base0)  (defvar sol-termcol-base1)  (defvar sol-termcol-base2)  (defvar sol-termcol-base3)
(defvar sol-termcol-yellow) (defvar sol-termcol-orange) (defvar sol-termcol-red)    (defvar sol-termcol-magenta)
(defvar sol-termcol-violet) (defvar sol-termcol-blue)   (defvar sol-termcol-cyan)   (defvar sol-termcol-green)

(dolist (col '((sol-base03          . "#280000")
               (sol-base02          . "#391414")
               (sol-base01          . "#601000")
               (sol-base00          . "#c24201")
               (sol-base0           . "#FF5701")
               (sol-base1           . "#ff8140")
               (sol-base2           . "#ffab80")
               (sol-base3           . "#ffd5c0")
               (sol-yellow          . "#d09000")
               (sol-orange          . "#ff8800")
               (sol-red             . "#ff0000")
               (sol-magenta         . "#eb5001")
               (sol-violet          . "#d64901")
               (sol-blue            . "#9abf10")
               (sol-cyan            . "#B1D631")
               (sol-green           . "#00AA00")
               (sol-termcol-base03  . sol-base03)
               (sol-termcol-base02  . sol-base02)
               (sol-termcol-base01  . sol-base01)
               (sol-termcol-base00  . sol-base00)
               (sol-termcol-base0   . sol-base0)
               (sol-termcol-base1   . sol-base1)
               (sol-termcol-base2   . sol-base2)
               (sol-termcol-base3   . sol-base3)
               (sol-termcol-yellow  . sol-yellow)
               (sol-termcol-orange  . sol-orange)
               (sol-termcol-red     . sol-red)
               (sol-termcol-magenta . sol-magenta)
               (sol-termcol-violet  . sol-violet)
               (sol-termcol-blue    . sol-blue)
               (sol-termcol-cyan    . sol-cyan)
               (sol-termcol-green   . sol-green)))
  ;; Unconditional, unlike the `boundp' guard in `config-theme'.
  ;; Selecting this file is itself the override, and by the time anyone
  ;; evaluates this buffer the `sol-*' variables are all bound already,
  ;; so such a guard would make `eval-buffer' a silent no-op.
  (set (car col) (eval (cdr col))))

;; NOTE (pangt): Some of the themeing configs are at `early-init.el'

;; Loaded at runtime inside `with-eval-after-load' blocks below.
(declare-function evil-ex-define-cmd    "evil-ex")
(declare-function evil-set-cursor-color "evil-common")

(with-eval-after-load 'evil
  (evil-ex-define-cmd "faces" 'list-faces-display))

;; (use-package solarized-definitions
;;   :if (display-graphic-p)
;;   :ensure (:host github :repo "sellout/emacs-color-theme-solarized" :main nil))
;; :config
;; (load-theme 'solarized t))

;; `custom-declare-face' wraps its work in `(unless (get face
;; \'face-defface-spec) ...)', so `defface' silently does nothing for a
;; face that already exists -- which is why evaluating this buffer would
;; otherwise repaint nothing, `eval-defun' being the only thing that
;; special-cases `defface'. Clearing the property lets every `sol-*'
;; `defface' below re-apply against the palette above.
;;
;; This sweeps by prefix, which is only safe because every `sol-'-named
;; face is defined here and in `config-theme' and nowhere else. A
;; `sol-'-named face defined in some other file would have its spec
;; stripped without being redefined, losing its light/dark handling on
;; the next `frame-set-background-mode'. Keep `defface sol-' confined to
;; these two files.
(dolist (face (face-list))
  (when (string-prefix-p "sol-" (symbol-name face))
    (put face 'face-defface-spec nil)))

(defface sol-background
  `((((background light) (type tty)) . (:background ,sol-termcol-base3))
    (((background dark) (type tty)) . (:background ,sol-termcol-base03))
    (((background light)) . (:background ,sol-base3))
    (((background dark)) . (:background ,sol-base03)))
  "Default background coloring."
  :group 'personal)

(defface sol-background-i
  `((((background light) (type tty)) . (:background ,sol-termcol-base01))
    (((background dark) (type tty)) . (:background ,sol-termcol-base1))
    (((background light)) . (:background ,sol-base01))
    (((background dark)) . (:background ,sol-base1)))
  "Inverted default background coloring."
  :group 'personal)

(defface sol-foreground
  `((((background light) (type tty)) . (:foreground ,sol-termcol-base00))
    (((background dark) (type tty)) . (:foreground ,sol-termcol-base0))
    (((background light)) . (:foreground ,sol-base00))
    (((background dark)) . (:foreground ,sol-base0)))
  "Default foreground coloring."
  :group 'personal)

(defface sol-foreground-i
  `((default . (:inherit sol-background-i))
    (((background light) (type tty)) . (:foreground ,sol-termcol-base3))
    (((background dark) (type tty)) . (:foreground ,sol-termcol-base03))
    (((background light)) . (:foreground ,sol-base3))
    (((background dark)) . (:foreground ,sol-base03)))
  "Inverted default foreground coloring."
  :group 'personal)

(defface sol-foreground-box
  `((((background light) (type tty)) . (:box ,sol-termcol-base00))
    (((background dark) (type tty)) . (:box ,sol-termcol-base0))
    (((background light)) . (:box ,sol-base00))
    (((background dark)) . (:box ,sol-base0)))
  "Default foreground coloring. In a box."
  :group 'personal)

(defface sol-light-foreground
  `((((background light) (type tty)) . (:foreground ,sol-termcol-base1))
    (((background dark) (type tty)) . (:foreground ,sol-termcol-base01))
    (((background light)) . (:foreground ,sol-base1))
    (((background dark)) . (:foreground ,sol-base01)))
  "Somewhat light foreground coloring"
  :group 'personal)

(defface sol-strong-foreground
  `((((background light) (type tty)) . (:foreground ,sol-termcol-base02))
    (((background dark) (type tty)) . (:foreground ,sol-termcol-base2))
    (((background light)) . (:foreground ,sol-base02))
    (((background dark)) . (:foreground ,sol-base2)))
  "Darker foreground coloring"
  :group 'personal)

(defface sol-superstrong-foreground
  `((((background light) (type tty)) . (:foreground ,sol-termcol-base03))
    (((background dark) (type tty)) . (:foreground ,sol-termcol-base3))
    (((background light)) . (:foreground ,sol-base03))
    (((background dark)) . (:foreground ,sol-base3)))
  "Darkest foreground coloring"
  :group 'personal)

(defface sol-light-background
  `((((background light) (type tty)) . (:background ,sol-termcol-base1))
    (((background dark) (type tty)) . (:background ,sol-termcol-base01))
    (((background light)) . (:background ,sol-base1))
    (((background dark)) . (:background ,sol-base01)))
  "Somewhat light background coloring"
  :group 'personal)

(defface sol-light-background-i
  `((((background light) (type tty)) . (:background ,sol-termcol-base01))
    (((background dark) (type tty)) . (:background ,sol-termcol-base1))
    (((background light)) . (:background ,sol-base01))
    (((background dark)) . (:background ,sol-base1)))
  "Somewhat light background coloring"
  :group 'personal)

(defface sol-superlight-foreground
  `((((background light) (type tty)) . (:foreground ,sol-termcol-base2))
    (((background dark) (type tty)) . (:foreground ,sol-termcol-base02))
    (((background light)) . (:foreground ,sol-base2))
    (((background dark)) . (:foreground ,sol-base02)))
  "Very light foreground coloring"
  :group 'personal)

(defface sol-superlight-background
  `((((background light) (type tty)) . (:background ,sol-termcol-base2))
    (((background dark) (type tty)) . (:background ,sol-termcol-base02))
    (((background light)) . (:background ,sol-base2))
    (((background dark)) . (:background ,sol-base02)))
  "Very light background coloring"
  :group 'personal)

(defface sol-superlight-background-i
  `((((background light) (type tty)) . (:background ,sol-termcol-base02))
    (((background dark) (type tty)) . (:background ,sol-termcol-base2))
    (((background light)) . (:background ,sol-base02))
    (((background dark)) . (:background ,sol-base2)))
  "Very light background coloring"
  :group 'personal)

(defface sol-superlight-underline
  `((((background light) (type tty)) . (:underline ,sol-termcol-base2))
    (((background dark) (type nil)) . (:underline ,sol-termcol-base02))
    (((background light)) . (:underline ,sol-base2))
    (((background dark)) . (:underline ,sol-base02)))
  "Very light underline coloring"
  :group 'personal)

(defface sol-light-underline
  `((((background light) (type tty)) . (:underline ,sol-termcol-base1))
    (((background dark) (type tty)) . (:underline ,sol-termcol-base01))
    (((background light)) . (:underline ,sol-base1))
    (((background dark)) . (:underline ,sol-base01)))
  "Light underline coloring"
  :group 'personal)

(defface sol-superlight-overline
  `((((background light) (type tty)) . (:overline ,sol-termcol-base2))
    (((background dark) (type tty)) . (:overline ,sol-termcol-base02))
    (((background light)) . (:overline ,sol-base2))
    (((background dark)) . (:overline ,sol-base02)))
  "Very light overline coloring"
  :group 'personal)

(defface sol-superlight-box
  `((((background light) (type tty)) . (:box (:line-width (-1 . -1)
                                              :color ,sol-termcol-base2)))
    (((background dark) (type tty)) . (:box (:line-width (-1 . -1)
                                             :color ,sol-termcol-base02)))
    (((background light)) . (:box (:line-width (-1 . -1)
                                   :color ,sol-base2)))
    (((background dark)) . (:box (:line-width (-1 . -1)
                                  :color ,sol-base02))))
  "Very light box coloring"
  :group 'personal)

(defface sol-background-box
  `((((background light)
      (type tty)) . (:box (:line-width (-1 . -1)
                           :color ,sol-termcol-base3)))
    (((background dark)
      (type tty)) . (:box (:line-width (-1 . -1)
                           :color ,sol-termcol-base03)))
    (((background light)) . (:box (:line-width (-1 . -1)
                                   :color ,sol-base3)))
    (((background dark)) . (:box (:line-width (-1 . -1)
                                  :color ,sol-base03))))
  "Background box coloring"
  :group 'personal)

(defface sol-info
  `((default . (:italic nil
                :underline t
                :inherit sol-foreground)))
  "Global default for notes."
  :group 'personal)

(defface sol-warning
  `((default . (:italic nil
                :foreground ,sol-violet
                :inherit (sol-strong-foreground))))
  "Global default for warnings."
  :group 'personal)

(defface sol-error
  `((default . (:italic t
                :foreground ,sol-red
                :inherit (sol-strong-foreground))))
  "Global default for errors."
  :group 'personal)

(defun --set-default-face (&optional frame)
  "Set the default face colors for FRAME based on background mode.
TTY frames use `sol-termcol-*' so the palette stays swappable for
terminals; GUI frames use the full sRGB `sol-*' values."
  (let* ((frame (or frame (selected-frame)))
         (tty (not (display-graphic-p frame)))
         (light (eq (frame-parameter frame 'background-mode) 'light)))
    (set-face-attribute 'default frame
                        :foreground (if tty
                                        (if light sol-termcol-base00 sol-termcol-base0)
                                      (if light sol-base00 sol-base0))
                        :background (if tty
                                        (if light sol-termcol-base3 sol-termcol-base03)
                                      (if light sol-base3 sol-base03)))))

(--set-default-face)
(add-hook 'server-after-make-frame-hook #'--set-default-face)

(defun --set-background (mode)
  "Helper function to toggle between `light' and `dark'."
  (setq frame-background-mode mode)
  (dolist (frame (frame-list))
    (frame-set-background-mode frame)
    (--set-default-face frame)))

(with-eval-after-load 'evil
  (evil-set-cursor-color sol-blue))

;; Replaces the default arrows you see in the left and right fringe
;; with a nicer-looking bitmap. There's no really good place to put
;; this configuration (`fringe-indicator-alist' is a C variable), so
;; put it here.
(setf (alist-get 'continuation fringe-indicator-alist) 'empty-line)
(setf (alist-get 'truncation fringe-indicator-alist) 'empty-line)

(provide 'config-theme-eva02)
;; Satisfies the `(require 'config-theme)' in `config-todo.el',
;; `config-todo-tests.el' and `jj/config-jj-blame-mode.el' without
;; loading the solarized palette over this one.
(provide 'config-theme)
