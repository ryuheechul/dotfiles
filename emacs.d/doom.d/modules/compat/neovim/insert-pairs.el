;;; compat/neovim/insert-pairs.el -*- lexical-binding: t; -*-

;; insert-state `]]' / `][' - a keybinding, but filed here instead of in
;; ../../my-custom/morevil/: it is only the trigger for the auto-pairing
;; behavior described below and is meaningless without it, so the two stay
;; together (morevil is for standalone muscle memory - see ./plan.org's
;; rule of thumb).

;; insert-state `]]' -> `(' and `][' -> `{' (nvim's keymaps.lua "no more
;; shift key for these!", following ../../../../../docs/philosophy.md's
;; anti-shift keybindings theme). only the opener is emitted: smartparens
;; (doom's +smartparens) already inserts the closer and leaves point in
;; between when it sees a typed `('/`{', so the expansion emits the opener
;; through `self-insert-command' with a faked `last-command-event'.
;;
;; gated on a short delay (2x `evil-escape-delay' so the two brackets
;; don't have to be typed as fast as `jk') so slower typing leaves the
;; literal `]]' / `][' -
;; no latency on the fast path or on a lone `]' (a shared-prefix chain
;; like `]]'/`]]]' would have to wait for lookahead, and a plain
;; `map! :i "]]"' breaks lone `]' because Emacs has no nvim-style
;; timeoutlen fallback for keymaps). both keys share one insert-map
;; command rather than a post-self-insert-hook: `[' is an opening
;; delimiter, and smartparens' own post-self-insert handler runs after
;; ours and would append a stray `]' (`{}]') if it saw the completing `['
(defvar +neovim/insert-bracket-pair-delay
  (* 2 (if (boundp 'evil-escape-delay) evil-escape-delay 0.1))
  "Max seconds between `]' and the next `]'/`[' to expand into a pair.
Twice `evil-escape-delay' so typing `]]'/`][' does not need to be as
fast as the `jk' escape; follows `jk' if that delay is customized.")

(defvar +neovim/insert-bracket-last-time nil
  "Time the last `]' was inserted by `+neovim/insert-square', or nil.")

(defun +neovim/insert-bracket-opener (char)
  "Insert opener CHAR as if typed, letting smartparens close the pair.
Point ends between the pair."
  (let ((last-command-event char))
    (self-insert-command 1)))

(defun +neovim/insert-square (arg)
  "Insert `]' or `[' in insert state, expanding fast pairs to openers.
`]]' -> `(' and `][' -> `{': smartparens adds the closing bracket and
leaves point between. Only reacts when the previous `]' was within
`+neovim/insert-bracket-pair-delay', so literal `]]' / `][' can still be
typed slower (with smartparens suppressed on the literal `][' so it
stays `][' rather than becoming `][]')."
  (interactive "p")
  (let ((fast (and +neovim/insert-bracket-last-time
                   (<= (- (float-time) +neovim/insert-bracket-last-time)
                       +neovim/insert-bracket-pair-delay))))
    (cond
     ;; fast ]] -> (
     ((and fast (eq last-command-event ?\]) (eq (char-before) ?\]))
      (delete-char -1)
      (setq +neovim/insert-bracket-last-time nil)
      (+neovim/insert-bracket-opener ?\( ))
     ;; fast ][ -> {
     ((and fast (eq last-command-event ?\[) (eq (char-before) ?\]))
      (delete-char -1)
      (setq +neovim/insert-bracket-last-time nil)
      (+neovim/insert-bracket-opener ?\{))
     ;; arm the delay on a typed `]' (re-arms after a slow pair too)
     ((eq last-command-event ?\])
      (setq +neovim/insert-bracket-last-time (float-time))
      (self-insert-command (or arg 1)))
     ;; slow ][ literal: suppress smartparens so `[` does not auto-close
     ((and (eq last-command-event ?\[) (eq (char-before) ?\]))
      (setq +neovim/insert-bracket-last-time nil)
      (let ((smartparens-mode nil))
        (self-insert-command (or arg 1))))
     ;; any other char disarms and inserts normally
     (t
      (setq +neovim/insert-bracket-last-time nil)
      (self-insert-command (or arg 1))))))

(define-key evil-insert-state-map (kbd "]") #'+neovim/insert-square)
(define-key evil-insert-state-map (kbd "[") #'+neovim/insert-square)
