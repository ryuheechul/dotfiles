;;; $DOOMDIR/modules/my-custom/term-enhance/ghostel.el -*- lexical-binding: t; -*-

;; everything specific to the ghostel terminal backend. shared environment
;; plumbing (`settermenv', `prep-env-for-term', ...) lives in ./environment.el; whether
;; any of this file's functions actually gets bound to a key is decided in
;; ./integration.el, not here.

;; declare as special before ghostel is loaded so let-binding it below stays
;; dynamic (otherwise ghostel's own defcustom errors with "Defining as dynamic
;; an already lexical var" when autoloaded inside that let)
(defvar ghostel-buffer-name)

;; let terminal apps set the clipboard via OSC 52
;; (parity with vterm-enable-manipulate-selection-data-by-osc52; note ghostel's
;; bundled terminfo doesn't advertise `Ms', so nvim/tmux won't auto-detect it)
(setq ghostel-enable-osc52 t)

;; macOS remotes have no `getent`, so ghostel-tramp-shells' login-shell
;; auto-detection (getent passwd) always fails there - fall back to a bare
;; "zsh" (no path) rather than vterm's old trick of copying the *local*
;; machine's shell path (see ./known-issues.org item 2). ghostel execs the
;; fallback via `/bin/sh -c "... exec zsh ..."` on the remote, so a bare name
;; is a $PATH lookup on that remote host - unlike a hardcoded path (e.g.
;; ~/.nix-profile/bin/zsh), this isn't tied to one user/host layout. Caveat:
;; only finds zsh if it's on $PATH for that non-interactive shell (governed
;; by `tramp-remote-path', not .zshrc/.profile).
(setq ghostel-tramp-shells '(("ssh" login-shell "zsh")))

;; push shell integration (OSC 7 cwd tracking, OSC 133 prompt marks, the
;; ghostel_cmd bridge) to remote zsh sessions: ghostel writes it to a remote
;; temp dir (cleaned on buffer kill) and loads it via a ZDOTDIR shim that
;; still sources the real ~/.zshenv first. zsh-only - the only login shell
;; on the remotes here; ../../../shell/source.zsh's tramp branch documents
;; this variable
;;
;; these remote temp paths pile up in $HOME (incl. the local one via
;; `/ssh:localhost:'): each remote spawn writes `ghostel-XXXXXX' /
;; `ghostel-tinfo-XXXXXX' temp paths into the remote $HOME and ghostel only
;; cleans them on `kill-buffer-hook', so a hard-killed Emacs or a failed
;; spawn/cleanup leaves them behind. ../../../../../bin/path/emacs/clean-ghostel-dirs
;; cleans them up (see its header). docs, Option 1 "Automatic injection":
;; https://dakra.github.io/ghostel/#orgd78d1b3
(setq ghostel-tramp-shell-integration '(zsh))

;; NOTE: zellij deadlocks the native PTY reader (upstream ghostel bug) - it is
;; masked shell-side via bin/path/emacs/zellij instead of giving up
;; `ghostel-use-native-pty' performance globally

;; ESC routing is handled by `evil-ghostel-escape' (default `auto': ESC goes to
;; the terminal while a TUI runs, to evil otherwise); set it to `terminal' if
;; exact vterm-era always-send-escape behavior is missed

;; emulate `akinsho/toggleterm.nvim`
(defun wrapped/ghostel/toggle ()
  (interactive)
  (prep-env-for-term)
  ;; NOTE: never pass a non-nil arg here; +ghostel/toggle's recreate branch
  ;; references a free variable and errors (bug in doom's term/ghostel module)
  (+ghostel/toggle nil))

;; basically bring toggle to `+ghostel/here'
(defun ghostel/full-w/toggle ()
  (interactive)
  (prep-env-for-term)
  ;; handle when ghostel is not loaded yet too
  ;; (+ghostel--buffer-name has no autoload cookie; +ghostel/here loads it)
  (if (fboundp '+ghostel--buffer-name)
      (let ((target-buffer (get-buffer (+ghostel--buffer-name))))
        (if (eq target-buffer nil)
            (+ghostel/here)
          (if (doom-buried-buffer-p target-buffer)
              (switch-to-buffer target-buffer)
            ;; since bury-buffer doesn't do much when there is no other real buffer
            ;; better to kill it instead
            (if (> (length (doom-real-buffer-list)) 1)
                ;; somehow `(bury-buffer target-buffer)` doesn't work
                (bury-buffer)
              ;; NOT `kill-this-buffer' - its own docstring says it "can be
              ;; reliably invoked only from the menu bar, otherwise it could
              ;; decide to silently do nothing", which is exactly what
              ;; happens when called from here (the ghostel_cmd bridge, not
              ;; a mouse event); the ./mux.el helper wraps the
              ;; `kill-current-buffer' it tells you to use instead, minus
              ;; the running-process prompt
              (term-enhance/kill-terminal-no-questions)))))
    ;; when '+ghostel--buffer-name is not bound
    (+ghostel/here)))

(after! evil-ghostel
  ;; C-hjkl = pane navigation with the same semantics as ../../../tmux.conf:
  ;; while a TUI runs in the terminal (alt-screen, mode 1049 - e.g. nvim)
  ;; send the key into the pty so `christoomey/vim-tmux-navigator' handles
  ;; it; at a plain shell prompt move between Emacs windows first, then
  ;; tmux panes via `+compat/window-move-or-tmux' (../../compat/neovim/integration.el).
  ;; C-l clear and C-k kill-line lose at the prompt, exactly as under tmux.
  ;;
  ;; ghostel-only: this depends on `ghostel--mode-enabled ... 1049' (is the
  ;; pty in alt-screen mode) to know which behavior to pick. vterm has no
  ;; equivalent - vterm-module.c calls vterm_screen_enable_altscreen but
  ;; never exposes a getter for that state to elisp - so there's no signal
  ;; to key this off of there. vterm's insert-state C-hjkl (./vterm.el) just
  ;; always forwards to the pty instead, which is the best available
  ;; fallback without patching the C module.
  (defun ghostel/mux--nav (key evil-window-fn tmux-dir)
    (if (and ghostel--term (ghostel--mode-enabled ghostel--term 1049))
        (ghostel-send-key key "ctrl")
      (+compat/window-move-or-tmux evil-window-fn tmux-dir)))
  (evil-define-key* 'insert evil-ghostel-mode-map
    (kbd "C-h") (lambda () (interactive) (ghostel/mux--nav "h" #'evil-window-left "L"))
    (kbd "C-j") (lambda () (interactive) (ghostel/mux--nav "j" #'evil-window-down "D"))
    (kbd "C-k") (lambda () (interactive) (ghostel/mux--nav "k" #'evil-window-up "U"))
    (kbd "C-l") (lambda () (interactive) (ghostel/mux--nav "l" #'evil-window-right "R"))))

;; a hack to let zsh to run command on start up - conjunction with ../../../shell/source.zsh
;; shown as a modal (see ./editor-bridge.el's term-enhance/open-in-modal, matching
;; nvim's toggleterm float for opening emacs the other direction) rather
;; than a plain in-place window swap
(defun ghostel-with-cmd (cmd)
  ;; this will be read by ../../../shell/source.zsh
  (settermenv "INSIDE_EMACS_RUN_CMD_ON_START_UP" cmd)
  ;; not "*ghostel-with-cmd*" - deliberately doesn't start with "*ghostel"
  ;; so ./editor-bridge.el's exit hook can pattern-match it uniformly with
  ;; vterm-with-cmd's "*quick-editor-vterm*"; +ghostel/here let-binds
  ;; `ghostel-buffer-name' internally so call `ghostel' directly instead
  (let ((ghostel-buffer-name (generate-new-buffer-name "*quick-editor-ghostel*")))
    (term-enhance/open-in-modal
     ghostel-buffer-name
     (lambda () (pop-to-buffer (save-window-excursion (ghostel))))))
  ;; clean up this because it should be set only momentarily
  (settermenv "INSIDE_EMACS_RUN_CMD_ON_START_UP" nil))

;; an option to fallback to neovim
(defun ghostel/open-in-neovim ()
  (interactive)
  (term-enhance/prep-env-for-quick-editor)
  (pcase-let ((`(,file-name . ,line-number) (term-enhance/current-file-and-line)))
    ;; no TERM override needed here (unlike the eterm-color days):
    ;; xterm-ghostty handles nvim cursor shapes fine
    (ghostel-with-cmd (term-enhance/nvim-open-cmd file-name line-number)))
  ;; canceling potential pollutions
  (term-enhance/undo-env-for-quick-editor))

;; this is more of an illusion of hiding than actual hiding (if there is such a thing)
;; so it's probably not perfect but quite usable to handle `+ghostel/here`,
;; `+ghostel/toggle` AND plain split panes (the mw/ mw- ones)
(defun ghostel/hide ()
  (when (derived-mode-p 'ghostel-mode)
    (cond
     ;; the full window one: hide instead of kill so the shell stays warm
     ;; and the next toggle feels prompt
     ((= (count-windows) 1)
      (if (and (fboundp '+ghostel--buffer-name)
               (string= (buffer-name) (+ghostel--buffer-name)))
          (ghostel/full-w/toggle)
        ;; some other terminal buffer as the sole window (e.g. the popup
        ;; one promoted to full frame) - shared body in ./mux.el
        (term-enhance/bury-or-kill-sole-terminal)))
     ;; doom's popup terminal: same warm-hide reasoning
     ((and (fboundp '+popup-window-p) (+popup-window-p)) (+ghostel/toggle nil))
     ;; a plain split pane (the mw/ mw- ones) - shared body in ./mux.el
     (t (term-enhance/mux-close-pane)))))

;; window cleanup on a plain `exit' - shared body in ./mux.el
;; (`term-enhance/mux-close-window-on-exit'); `ghostel-exit-functions' runs
;; this before `ghostel-kill-buffer-on-exit' kills the buffer (see
;; `ghostel--sentinel'), so the buffer's window is still discoverable here
(add-hook 'ghostel-exit-functions #'term-enhance/mux-close-window-on-exit)
;; restores the pre-modal window layout once a ghostel-with-cmd quick
;; editor terminal exits - shared body in ./editor-bridge.el
(add-hook 'ghostel-exit-functions #'term-enhance/close-quick-editor-wconf-on-exit)

;; the doom module hides the modeline via `mode-line-invisible-mode';
;; despite its name this should only kick in for the "full screen one"
(defun ghostel/full-w/turn-off-hide-mode-line ()
  (if (and (fboundp '+ghostel--buffer-name)
           (string= (buffer-name) (+ghostel--buffer-name)))
      (mode-line-invisible-mode -1)))

;; ghostel's half of the shared emacs-as-a-multiplexer commands
;; (./mux.el's `term-enhance/mux-new-shell'/`term-enhance/mux-zoom') for
;; the mw* aliases of ../../../../../zsh/integration/multiplexers: exposed
;; through ghostel_cmd (the tty-bound bridge) rather than emacsclient, which
;; would reach whichever instance owns the default server socket (e.g. a
;; bg-daemon that has no ghostel at all), not necessarily THIS emacs
(defun ghostel/mux-new-shell (&optional winop)
  (term-enhance/mux-new-shell
   (lambda ()
     ;; unique buffer per pane, same pattern as `ghostel-with-cmd' above
     (let ((ghostel-buffer-name (generate-new-buffer-name "*ghostel*")))
       (ghostel)))
   winop))

(after! ghostel
  ;; let these consumable from shell side (via ghostel_cmd)
  ;; find-file-other-window (whitelisted by default) avoids replacing
  ;; this terminal's own window, but doesn't guarantee reusing a
  ;; specific existing window either - see ./editor-bridge.el's
  ;; term-enhance/find-file-editor-window, what
  ;; ../../../shell/source.zsh's `find-file' shell function actually calls
  (add-to-list 'ghostel-eval-cmds '("find-file-editor-window" term-enhance/find-file-editor-window))
  ;; the no-arg `e' picker (../../../../../zsh/my_addons/aliases)
  (add-to-list 'ghostel-eval-cmds '("find-file-picker-editor-window" term-enhance/find-file-picker-editor-window))
  (add-to-list 'ghostel-eval-cmds '("ghostel/hide" ghostel/hide))
  (add-to-list 'ghostel-eval-cmds '("ghostel/unhide-mode-line" ghostel/full-w/turn-off-hide-mode-line))
  (add-to-list 'ghostel-eval-cmds '("mux/new-shell" ghostel/mux-new-shell))
  (add-to-list 'ghostel-eval-cmds '("mux/zoom" term-enhance/mux-zoom))
  ;; let `switch-theme` consumable from shell side
  (add-to-list 'ghostel-eval-cmds '("switch-theme" (lambda (theme) (switch-doom-theme theme)))))
