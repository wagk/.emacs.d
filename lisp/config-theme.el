;; -*- lexical-binding: nil; -*-

;; Solarized 1.0.0beta2[a] Color Palette[8]
;; | Color   |    |     |     | sRGB    |     |     |     | xterm | Terminal  | Usage                          |
;; |---------+----+-----+-----+---------+-----+-----+-----+-------+-----------+--------------------------------|
;; | Name    | L* | a*  | b*  | Hex     |   R |   G |   B |  Code | Name      |                                |
;; |---------+----+-----+-----+---------+-----+-----+-----+-------+-----------+--------------------------------|
;; | Base03  | 15 | −12 | −12 | #002b36 |   0 |  43 |  54 |   234 | brblack   | background tones (dark theme)  |
;; | Base02  | 20 | −12 | −12 | #073642 |   7 |  54 |  66 |   235 | black     | background tones (dark theme)  |
;; | Base01  | 45 | −07 | −07 | #586e75 |  88 | 110 | 117 |   240 | brgreen   | content tones                  |
;; | Base00  | 50 | −07 | −07 | #657b83 | 101 | 123 | 131 |   241 | bryellow  | content tones                  |
;; | Base0   | 60 | −06 | −03 | #839496 | 131 | 148 | 150 |   244 | brblue    | content tones                  |
;; | Base1   | 65 | −05 | −02 | #93a1a1 | 147 | 161 | 161 |   245 | brcyan    | content tones                  |
;; | Base2   | 92 | −00 | 10  | #eee8d5 | 238 | 232 | 213 |   254 | white     | background tones (light theme) |
;; | Base3   | 97 | 00  | 10  | #fdf6e3 | 253 | 246 | 227 |   230 | brwhite   | background tones (light theme) |
;; | Yellow  | 60 | 10  | 65  | #b58900 | 181 | 137 |   0 |   136 | yellow    | accent tones                   |
;; | Orange  | 50 | 50  | 55  | #cb4b16 | 203 |  75 |  22 |   166 | brred     | accent tones                   |
;; | Red     | 50 | 65  | 45  | #dc322f | 220 |  50 |  47 |   160 | red       | accent tones                   |
;; | Magenta | 50 | 65  | −05 | #d33682 | 211 |  54 | 130 |   125 | magenta   | accent tones                   |
;; | Violet  | 50 | 15  | −45 | #6c71c4 | 108 | 113 | 196 |    61 | brmagenta | accent tones                   |
;; | Blue    | 55 | −10 | −45 | #268bd2 |  38 | 139 | 210 |    33 | blue      | accent tones                   |
;; | Cyan    | 60 | −35 | −05 | #2aa198 |  42 | 161 | 152 |    37 | cyan      | accent tones                   |
;; | Green   | 60 | −20 | 65  | #859900 | 133 | 153 |   0 |    64 | green     | accent tones                   |

;; | SOLARIZED | HEX     | 16/8 | TERMCOL   | XTERM/HEX   | L*A*B      | RGB         | HSB         |
;; |-----------|---------|------|-----------|-------------|------------|-------------|-------------|
;; | base03    | #002b36 | 8/4  | brblack   | 234 #1c1c1c | 15 -12 -12 |   0  43  54 | 193 100  21 |
;; | base02    | #073642 | 0/4  | black     | 235 #262626 | 20 -12 -12 |   7  54  66 | 192  90  26 |
;; | base01    | #586e75 | 10/7 | brgreen   | 240 #585858 | 45 -07 -07 |  88 110 117 | 194  25  46 |
;; | base00    | #657b83 | 11/7 | bryello   | 241 #626262 | 50 -07 -07 | 101 123 131 | 195  23  51 |
;; | base0     | #839496 | 12/6 | brblue    | 244 #808080 | 60 -06 -03 | 131 148 150 | 186  13  59 |
;; | base1     | #93a1a1 | 14/4 | brcyan    | 245 #8a8a8a | 65 -05 -02 | 147 161 161 | 180   9  63 |
;; | base2     | #eee8d5 | 7/7  | white     | 254 #e4e4e4 | 92 -00  10 | 238 232 213 |  44  11  93 |
;; | base3     | #fdf6e3 | 15/7 | brwhite   | 230 #ffffd7 | 97  00  10 | 253 246 227 |  44  10  99 |
;; | yellow    | #b58900 | 3/3  | yellow    | 136 #af8700 | 60  10  65 | 181 137   0 |  45 100  71 |
;; | orange    | #cb4b16 | 9/3  | brred     | 166 #d75f00 | 50  50  55 | 203  75  22 |  18  89  80 |
;; | red       | #dc322f | 1/1  | red       | 160 #d70000 | 50  65  45 | 220  50  47 |   1  79  86 |
;; | magenta   | #d33682 | 5/5  | magenta   | 125 #af005f | 50  65 -05 | 211  54 130 | 331  74  83 |
;; | violet    | #6c71c4 | 13/5 | brmagenta | 61  #5f5faf | 50  15 -45 | 108 113 196 | 237  45  77 |
;; | blue      | #268bd2 | 4/4  | blue      | 33  #0087ff | 55 -10 -45 |  38 139 210 | 205  82  82 |
;; | cyan      | #2aa198 | 6/6  | cyan      | 37  #00afaf | 60 -35 -05 |  42 161 152 | 175  74  63 |
;; | green     | #859900 | 2/2  | green     | 64  #5f8700 | 60 -20  65 | 133 153   0 |  68 100  60 |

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

(dolist (col '((sol-base03          . "#002b36")
               (sol-base02          . "#073642")
               (sol-base01          . "#586e75")
               (sol-base00          . "#657b83")
               (sol-base0           . "#839496")
               (sol-base1           . "#93a1a1")
               (sol-base2           . "#eee8d5")
               (sol-base3           . "#fdf6e3")
               (sol-yellow          . "#b58900")
               (sol-orange          . "#cb4b16")
               (sol-red             . "#dc322f")
               (sol-magenta         . "#d33682")
               (sol-violet          . "#6c71c4")
               (sol-blue            . "#268bd2")
               (sol-cyan            . "#2aa198")
               (sol-green           . "#859900")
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
  ;; TODO: set documentation string
  ;; configure faces like this if and only if it's not already defined
  ;; in `local.el'
  (if (boundp (car col))
      (message "color %s is already bound to %s" (car col) (cdr col))
    (set (car col) (eval (cdr col)))))

;; NOTE (pangt): Some of the themeing configs are at `early-init.el'

;; Loaded at runtime inside `with-eval-after-load' blocks below.
(declare-function evil-ex-define-cmd    "evil-ex")
(declare-function evil-set-cursor-color "evil-common")
(declare-function ghostel-sync-theme    "ghostel")

(with-eval-after-load 'evil
  (evil-ex-define-cmd "faces" 'list-faces-display))

;; (use-package solarized-definitions
;;   :if (display-graphic-p)
;;   :ensure (:host github :repo "sellout/emacs-color-theme-solarized" :main nil))
;; :config
;; (load-theme 'solarized t))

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
    (((background dark) (type tty)) . (:underline ,sol-termcol-base02))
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
    (--set-default-face frame))
  ;; ghostel only re-reads faces on `enable-theme-functions' /
  ;; `load-theme'; changing faces directly needs a manual sync.
  (when (featurep 'ghostel)
    (ghostel-sync-theme)))

(defun --toggle-background-mode ()
  (interactive)
  (--set-background (cond ((eq frame-background-mode 'dark) 'light)
                          ((eq frame-background-mode 'light) 'dark)
                          ((eq frame-background-mode nil) 'dark))))

(with-eval-after-load 'evil
  (evil-set-cursor-color sol-blue))

;; Replaces the default arrows you see in the left and right fringe
;; with a nicer-looking bitmap. There's no really good place to put
;; this configuration (`fringe-indicator-alist' is a C variable), so
;; put it here.
(setf (alist-get 'continuation fringe-indicator-alist) 'empty-line)
(setf (alist-get 'truncation fringe-indicator-alist) 'empty-line)

(provide 'config-theme)
