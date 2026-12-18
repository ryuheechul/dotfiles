;;; my-custom/morevil/config.el -*- lexical-binding: t; -*-

;; if it's beyond muscle memory or keybinding related, there is =../../compat/neovim/=

;; equivalent to =:lua vim.wo.wrap = false= in Neovim
(global-visual-line-mode t)

;; doom's own default (modules/editor/evil/config.el) sets this to nil,
;; C-g is the only escape it binds out of the box
(setq evil-escape-key-sequence "jk")

;; "jk" is unwanted in terminal buffers: the shell already has its own
;; j/k muscle memory, and it breaks TUI apps like lf where j/k are
;; up/down - see ../term-enhance/integration.el for the same
;; vterm-mode/ghostel-mode exclusion pattern used elsewhere
(setq evil-escape-excluded-major-modes '(vterm-mode ghostel-mode))

;; insert-state `]]' / `][' (no more shift key) lives in
;; ../../compat/neovim/insert-pairs.el, next to the smartparens behavior it
;; triggers - see plan.org's rule of thumb there

;; enables cil, cal, vil, val, dil, dal, yil, yal, etc
(use-package! evil-textobj-line :after evil)

;; nvim's vim-titlecase (christoomey/vim-titlecase,
;; ../../../../../nvim/lua/plugins/editing.lua): `gz' is a titlecase
;; operator. `capitalize-region' is emacs' stdlib title-caser - first letter
;; of each word up, the rest down - matching vim-titlecase's default, so no
;; package needed. composes with the `il'/`al' line text objects above, so
;; `gzil' titlecases the current line (the muscle memory noted in plan.org),
;; and `gziw'/`gz$'/visual `gz' all work for free.
(evil-define-operator +neovim/evil-titlecase (beg end)
  "Titlecase the text between BEG and END (nvim's `gz')."
  (capitalize-region beg end))
(map! :nv "gz" #'+neovim/evil-titlecase)

;; % jumps between matching language KEYWORDS too (if/end, function/end,
;; html tags, ...), not only brackets - the vim-matchup of
;; ../../../../../nvim/lua/plugins/editing.lua
(use-package! evil-matchit
  :after evil
  :config (global-evil-matchit-mode 1))

;; to algin with my neovim keybindings
(map! :textobj "e" #'+evil:whole-buffer-txtobj         #'+evil:whole-buffer-txtobj)
;; evil-markdown's own "ae" (markdown-element-textobj) shadows the global
;; e -> +evil:whole-buffer-txtobj above, but only in markdown buffers -
;; mode-local keymaps win over the global evil-outer-text-objects-map
;; lookup. Basic keybindings should behave the same regardless of mode,
;; so drop the "textobjects" key theme entirely (its only content is
;; that one binding, see evil-markdown.el's
;; evil-markdown--populate-textobjects-bindings) and let ae/ie fall
;; through to the global maps like everywhere else. Calling the setter
;; directly (not `setq') since `evil-markdown-key-theme's `:set'
;; function is what actually rebuilds the keymap - a plain setq wouldn't
;; trigger it
(after! evil-markdown
  (evil-markdown-set-key-theme
   (if (bound-and-true-p evil-disable-insert-state-bindings)
       '(navigation additional)
     '(navigation insert additional))))

;; close buffer and window - see ../../compat/neovim/smart-quit.el for
;; `close-window-or-buffer' itself and its evil-normal-state-map "q"
;; binding (follows my-smart-quit.lua's :q semantics, one entrypoint many
;; branches)

;; switching buffer and windows - `<tab>' (the symbol) only ever fires in a
;; GUI frame; a plain terminal has no way to tell the physical Tab key
;; apart from literal `TAB'/C-i (no extended keyboard protocol in play,
;; same reason C-h collides with Backspace - see
;; ../term-enhance/vterm.el's comment on that), so a TTY always sends
;; "TAB" instead - bind both so this works the same in both contexts
(define-key evil-normal-state-map (kbd "<tab>") #'other-window)
(define-key evil-normal-state-map (kbd "TAB") #'other-window)

;; same GUI-vs-TTY key-symbol split as above; also fully shadows doom's own
;; default "workspace" prefix-map on this key (both `<tab>' and `TAB', see
;; modules/config/default/+evil-bindings.el) - moved to `SPC u' below since
;; workspaces aren't used here, so `SPC TAB' can just mean "next buffer"
(map! :leader
      :g "<tab>" #'switch-to-next-buffer
      :g "TAB"   #'switch-to-next-buffer)

;; which-key ties `:desc' to the key sequence, not the command (same
;; surprise as ../term-enhance/integration.el's comment on this) - without
;; this, `SPC TAB' would still show doom's original "workspace" label here
;; even though it now switches buffers
(which-key-add-key-based-replacements "SPC TAB" "Next buffer")

;; doom's `:prefix-map' names the underlying keymap after its DESCRIPTION,
;; not its key (modules/doom/compat/+keybinds.el: `("doom-leader-%s-map"
;; desc)') - so the workspace keymap doom built for `SPC TAB' already
;; exists as `doom-leader-workspace-map', sub-bindings and all. no need to
;; redeclare any of that; just point a free top-level leader letter at the
;; same keymap. `u' turned out to already be doom's own "Universal
;; argument" (+evil-bindings.el - a plain single-key binding, not a
;; prefix-map, easy to miss when only grepping for `:prefix-map'); `k' is
;; confirmed free across every doom module and this repo's own, by both
;; :prefix-map and plain single-key leader bindings
(map! :leader
      (:when (modulep! :ui workspaces)
        :desc "workspace" "k" doom-leader-workspace-map))

;; emulate `dynamotn/Navigator.nvim' (used in
;; ../../../../../nvim/lua/plugins/system.lua in place of the older
;; `christoomey/vim-tmux-navigator', which is commented out there), whose
;; actual algorithm (Navigator.nvim/lua/Navigator/navigate.lua)
;; is: record the current window, try moving within the editor's own
;; splits, and if the window is unchanged afterward (i.e. hit the edge),
;; hand off to the terminal multiplexer instead - here, that means shelling
;; out to `tmux select-pane', mirroring Navigator.nvim's tmux backend
;; (Navigator.nvim/lua/Navigator/mux/tmux.lua) exactly: parse the socket
;; out of $TMUX and target the pane explicitly via $TMUX_PANE, rather than
;; relying on ambient tmux-client context (matters when more than one tmux
;; server is running). a no-op outside tmux ($TMUX unset).
;;
;; `evil-window-left' et al. signal a `user-error' ("No window left from
;; selected window") at the edge instead of silently doing nothing -
;; `ignore-errors' swallows that before checking whether the window moved
;; C-hjkl navigation must override EVERYTHING - this is the tmux/neovim
;; pane-switching muscle memory that should work in every buffer, in every
;; mode.  evil's keymap lookup order for a state is:
;;
;;   intercept > local > minor-mode > auxiliary > overriding > state
;;
;; `evil-normal-state-map' is tier-6 (state); auxiliary maps (tier-4, created
;; by `evil-define-key') and even overriding maps (tier-5) can shadow it.
;; Only an intercept map (tier-1) sits above everything.  Two pieces are
;; needed: `evil-make-intercept-map' stamps a [intercept-state] marker onto
;; the keymap, and a global minor mode keeps the keymap in
;; `current-active-maps' so evil's `evil-state-intercept-keymaps' scanner
;; finds it on every state normalization.  No-op outside tmux (the inner
;; `+compat/tmux-select-pane' is gated on $TMUX).
(defvar my/navigation-override-map (make-sparse-keymap))
(evil-make-intercept-map my/navigation-override-map 'normal)
(define-key my/navigation-override-map (kbd "C-h") (lambda () (interactive) (+compat/window-move-or-tmux #'evil-window-left "L")))
(define-key my/navigation-override-map (kbd "C-j") (lambda () (interactive) (+compat/window-move-or-tmux #'evil-window-down "D")))
(define-key my/navigation-override-map (kbd "C-k") (lambda () (interactive) (+compat/window-move-or-tmux #'evil-window-up "U")))
(define-key my/navigation-override-map (kbd "C-l") (lambda () (interactive) (+compat/window-move-or-tmux #'evil-window-right "R")))
;; global minor mode so the keymap appears in `current-active-maps';
;; without this, `evil-state-intercept-keymaps' never scans our map
(define-minor-mode my/navigation-override-mode
  "Global C-hjkl window/tmux navigation at intercept priority."
  :init-value t
  :lighter nil
  :keymap my/navigation-override-map)

;; split window
(map! :leader
      :prefix "w"
      :g
      "/"
      (lookup-key doom-leader-map (kbd "w v")))

(map! :leader
      :prefix "w"
      :g
      "-"
      (lookup-key doom-leader-map (kbd "w s")))

;; file tree
(setq treemacs-position 'right)

;; +treemacs/toggle, not the raw `treemacs' command: raw `treemacs' reopens
;; the last persisted session (doom's own docstring calls that "old
;; functionality"), so on a shared daemon it shows whatever directory some
;; other client left it at, not the one this buffer/emacsclient is in.
;; +treemacs/toggle roots at the CURRENT project exclusively (default-directory
;; is correct in a client frame - verified), and toggles. treemacs is
;; persp-scoped (treemacs-set-scope-type 'Perspectives), so each client's own
;; workspace keeps its own tree.
(map! :leader
      :prefix "f"
      :g
      "t"
      #'+treemacs/toggle)

(map! :leader
      :prefix "t"
      :g
      "f"
      #'+treemacs/toggle)

;; clear highlight by search (/)
(map! :leader
      :prefix "s"
      :g
      "c"
      #'evil-ex-nohighlight)

;; trim trailing whitespace on the buffer, same as nvim's SPC b t
;; (:%s/\s\+$//e in ../../../../../nvim/lua/plugins/keymaps.lua)
(map! :leader
      :prefix "b"
      :desc "Trim trailing whitespace"
      :g
      "t"
      #'delete-trailing-whitespace)

;; SPC t l toggles listchars (whitespace-mode, set up by
;; ../../compat/neovim/) like nvim's :set list! - doom's line-number
;; toggle moves from t l to the free, and frankly more mnemonic, t n
(map! :leader
      :prefix "t"
      :desc "Hidden chars (listchars)" :g "l" #'whitespace-mode
      :desc "Line numbers"             :g "n" #'doom/toggle-line-numbers)

;;;; to match with my muscle memory with ../../../../../nvim/lua/plugins/keymaps.lua
(map! :leader :prefix "f" :g "h" #'doom/help-search)
;; nvim's folke/noice.nvim message log, bound to <space>fm there
;; (../../../../../nvim/lua/plugins/extra.lua) - emacs' plain built-in
;; equivalent is the *Messages* buffer (view-echo-area-messages, normally
;; only reachable via C-h e); SPC f m was free at the top level, matching
;; nvim's f-prefix placement rather than SPC b m (already "Set bookmark")
(map! :leader :prefix "f" :desc "Messages" "m" #'view-echo-area-messages)
;; browse-url-xdg-open shells out to `xdg-open' unconditionally - Linux
;; only, breaks on macOS (no such binary). plain `browse-url' dispatches
;; via browse-url-browser-function, which auto-detects system-type (macOS:
;; `open', Linux: xdg-open, ...) - cross-platform for free
(map! :n "gx" #'browse-url)
;; jumplist navigation like nvim's C-O/C-I (bound go/gn there too, see
;; ../../../../../nvim/lua/plugins/keymaps.lua). better-jumper piggybacks
;; evil's jump list, so plain motions (gg, G, /search) are tracked - doom
;; was already remapping the previous xref-go-back binding here onto
;; better-jumper-jump-backward; bind both directions explicitly instead
(map! :n "go" #'better-jumper-jump-backward)
(map! :n "gn" #'better-jumper-jump-forward)
;; ,/;/:/gh/gk/leader bindings below follow the "anti-shift keybindings"
;; theme in ../../../../../docs/philosophy.md - that's the source of truth
;; for the cross-tool mapping/rationale, comments here are emacs-local
;; detail only
;;
;; repeats the last ex command (shadows evil's reverse f/t repeat, ; still
;; repeats forward)
(map! :n "," #'evil-ex-repeat)

;; enters the ex command-line without needing shift - plain evil-ex
;; already gives completion-at-point suggestions as you type (native
;; command names/file paths), plus M-p/M-n for `evil-ex-history'; no need
;; for a completing-read/evil-ex-execute detour
(map! :n ";" #'evil-ex)
;; on-demand searchable history
(map! :map evil-ex-completion-map "M-r" #'consult-history)
;; the ex prompt is a literal ":" hardcoded in evil-ex.el (not a
;; variable), so advise the primitive it's passed to rather than evil
;; itself - scoped to an exact ":" prompt, which nothing else in this
;; config uses, to avoid relabeling unrelated minibuffers
(advice-add #'read-from-minibuffer :filter-args
            (lambda (args)
              (if (equal (car args) ":")
                  (cons ";" (cdr args))
                args)))

;; swap SPC ; and SPC : (doom's stock ";" = pp-eval-expression, ":" = M-x) -
;; pp-eval-expression moves into the freed SPC : slot rather than being
;; dropped
(map! :leader
      :desc "M-x" ";" #'execute-extended-command
      :desc "Eval expression" ":" #'pp-eval-expression)
;; searchable box over documented symbols (helpful's completing-read
;; prompt, defaults to symbol at point but editable/searchable via
;; vertico) - gh already covers "describe the symbol at point" below, so
;; this is for browsing/searching by name instead
(map! :n ":" #'helpful-symbol)

;; frees K, which duplicated gh's job here (+lookup/documentation IS
;; doom's own multi-source aggregator). Both keys are free globally -
;; dired's own "gh" (dirvish-subtree-up) and magit's git-rebase-mode's
;; "gk" are mode-local overrides that still win in their own buffers
(defun +eldoc-help-at-point ()
  "Pure eldoc/LSP hover.
`eldoc-box-help-at-point' only re-displays whatever eldoc last computed
- force a fresh lookup first, or a first-ever call in the session has
nothing to show yet. Its floating box is a child frame, which needs a
graphical display (../../tools/lsp-support/config.el guards the
equivalent automatic hover-mode the same way) - fall back to the plain
doc buffer in a terminal frame (e.g. ghostel/vterm)."
  (interactive)
  (eldoc-print-current-symbol-info)
  (if (display-graphic-p)
      (eldoc-box-help-at-point)
    (eldoc-doc-buffer t)))
(map! :n "gh" #'+lookup/documentation
      :n "gk" #'+eldoc-help-at-point
      :n "K" nil)

;; git blame: override SPC g b (normally magit-branch-checkout) to be a
;; "Blame" prefix, matching nvim's SPC g b group
;; (../../../../../nvim/lua/plugins/keymaps.lua:214).  The displaced
;; magit-branch-checkout lives at SPC g B.
;;
;; Key    | nvim equivalent           | emacs command
;; -------+---------------------------+-------------------------
;; SPC g b b | SPC g b b (blame)      | magit-blame-addition
;; SPC g b t | SPC g b t (toggle)     | +neovim/toggle-blamer
;; SPC g B   | --                       | magit-branch-checkout (displaced)
;; +neovim/toggle-blamer is defined in ../../compat/neovim/visual-aid.el

(defvar doom-leader-blame-map (make-sparse-keymap))
(define-key doom-leader-blame-map (kbd "b") '("Blame" . magit-blame-addition))
(define-key doom-leader-blame-map (kbd "t") '("Toggle inline blame" . +neovim/toggle-blamer))
(define-key doom-leader-git-map (kbd "b") `("Blame" . ,doom-leader-blame-map))
(define-key doom-leader-git-map (kbd "B") '("Switch branch" . magit-branch-checkout))

;; magit's base keymap binds h -> magit-dispatch and l -> magit-log,
;; clobbering the h/l = expand/collapse section muscle memory from
;; neogit (../../../../../nvim/lua/plugins/config/git.lua: both mapped to
;; 'Toggle') and tig (../../../vim.tigrc: h = close/back, l = enter/open -
;; same collapse/expand spirit, different verbs). Neither loses real
;; functionality: `?' still opens the dispatch popup (same command, h was
;; a plain duplicate), and Log is still one more keystroke away (`L' for
;; magit-log-refresh, or M-x magit-log)
(map! :map magit-mode-map
      :n "h" #'magit-section-toggle
      :n "l" #'magit-section-toggle)

;; tig's `e' opens the line under cursor in $EDITOR (../../../../../vim.tigrc,
;; tig's own default binding, not overridden there) - magit already has
;; this via magit-visit-thing/magit-diff-visit-file, bound to RET; alias
;; e alongside it. Shadows magit-ediff-dwim (3-way diff compare, a
;; different feature) - E still gives full magit-ediff
(map! :map magit-mode-map :n "e" #'magit-visit-thing)

;; e/RET on a STAGED hunk defaults to visiting the read-only index blob
;; (git cat-file output, no real file behind it - see
;; ../../tools/lsp-support/config.el for the eglot fallout from that),
;; not the actual worktree file - magit-diff-visit-file's own docstring:
;; "In the past RET ... used to go to the file in the worktree, if
;; point is on an added or context line of a diff showing staged
;; changes." restore that: always land on the real, editable file
(setq magit-diff-visit-prefer-worktree t)

;; bug (2026-07-10): q sometimes silently fails to close magit - repro:
;; SPC g g -> e on a hunk -> q (closes the file, back to magit-status) ->
;; q again (does nothing). doom's own +magit/quit
;; (tools/magit/autoload.el) buries via magit-bury-buffer-function; once
;; quit-restore/prev-buffers are exhausted (see the smart-quit.el fix
;; above) that just re-buries the SAME still-displayed buffer, and
;; +magit/quit's own "is a magit window still visible?" check is fooled
;; into thinking nothing more needs doing. advising the function instead
;; of rebinding q sidesteps a keymap-precedence tangle (evil-collection
;; vs. doom vs. this config): detect the no-op and fall back to
;; close-window-or-buffer, which has a real last resort (offer to quit)
(after! magit
  (defadvice! +magit-quit-actually-quit-a (fn &optional kill-buffer)
    "See the q comment block above for the full bug writeup."
    :around #'+magit/quit
    (let ((buf (current-buffer))
          (win (selected-window)))
      (funcall fn kill-buffer)
      (when (and (eq (selected-window) win)
                 (eq (window-buffer win) buf)
                 (buffer-live-p buf))
        (call-interactively #'close-window-or-buffer)))))

;; the dispatch popup (bound to `?', see above) has ITS OWN separate key
;; table (magit-dispatch's transient suffixes) that still hardcodes h ->
;; "Help"/magit-info, l -> "Log"/magit-log, and e -> "Ediff
;; (dwim)"/magit-ediff-dwim - stale now that the outer h/l/e mean
;; something else. Relabel rather than remove, so `?' (a cheat sheet by
;; design) still tells the truth about what pressing h/l/e does: Help,
;; Log, and Ediff (dwim) move out of the popup entirely (M-x still
;; reaches all three; `L' also covers magit-log-refresh, `E' still covers
;; full magit-ediff)
(after! magit
  (transient-replace-suffix 'magit-dispatch "h"
    '("h" "Toggle section" magit-section-toggle))
  (transient-replace-suffix 'magit-dispatch "l"
    '("l" "Toggle section" magit-section-toggle))
  (transient-replace-suffix 'magit-dispatch "e"
    '("e" "Visit thing" magit-visit-thing)))

;; + / - increment/decrement the number at point, as remapped in nvim
;; (keymaps.lua: + = C-A, - = C-X, since the defaults never got used)
(map! :n "+" #'evil-numbers/inc-at-pt
      :n "-" #'evil-numbers/dec-at-pt)

;; help buffers scroll like less, as nvim arranges in boot/misc.lua
;; (d/u/f/b -> C-d/C-u/C-f/C-b there); help is read-only, so the shadowed
;; evil-delete/undo/snipe-f/backward-word lose nothing of value
(map! :map help-mode-map
      :n "d" #'evil-scroll-down
      :n "u" #'evil-scroll-up
      :n "f" #'evil-scroll-page-down
      :n "b" #'evil-scroll-page-up)

;; gl/gr complete the lookup muscle memory from
;; ../../../../../nvim/lua/plugins/config/lsp.lua (gd was already doom's
;; +lookup/definition; it only LOOKED broken in lua buffers - see
;; ../../ext-lang/lua/config.el): gl = follow the "link" like nvim's C-]
;; tag jump (first match, no picker - see +neovim/goto-link in
;; ../../compat/neovim/navigate.el), gr = references. shadows accepted
;; knowingly, mirroring nvim's own trades: gl was evil-lion's left-align
;; operator (gL right-align survives) and gr was doom's +eval:region
;; operator (gR still evals the buffer, and the SPC-level eval bindings
;; remain)
;; :nm - motion state too, so gl also works in doc-ish buffers (help,
;; Info, ...) that evil keeps out of normal state; that is where the
;; original C-] mattered most in vim
(map! :nm "gl" #'+neovim/goto-link)
(map! :n "gr" #'+lookup/references)
;; \s mimics neovim's :suspend (leader s in
;; ../../../../../nvim/lua/plugins/keymaps.lua): in a TTY frame the real
;; thing exists - `suspend-frame' sends SIGTSTP like vim's :suspend, back
;; with fg (also right for emacsclient -nw: it suspends just that client).
;; a GUI frame has no parent shell to drop into (launchd started it;
;; suspend-frame would merely iconify), so keep the illusion there: toggle
;; the full-window terminal instead - whose shell aliases fg to toggle
;; back (../../../shell/source.zsh), completing the
;; suspend/fg round trip. checked per keypress, so daemon frames of both
;; kinds each get the right behavior
(map! :desc "suspend to shell (GUI: toggle terminal)"
      :n "\\s" (cmd! (if (display-graphic-p)
                         (term-enhance/full-w-toggle)
                       (suspend-frame))))

(map! (:after info :map Info-mode-map
       :leader :prefix "m" :n "ee"     #'eval-last-sexp)
      (:after info :map Info-mode-map
       ;; even shorter way to eval in info mode
       :n "ge"      #'eval-last-sexp
       ;; swapping the defaults
       :n "gt"      #'Info-toc
       :n "gT"      #'Info-top-node
       ;; don't forget the history!
       :n "gh"      #'Info-history
       ;; easy scrolling
       ;; :n "u"       #'Info-scroll-down
       ;; :n "d"       #'Info-scroll-up
       :n "u"       #'evil-scroll-up
       :n "d"       #'evil-scroll-down
       :n "b"       #'Info-scroll-down
       :n "f"       #'Info-scroll-up))
