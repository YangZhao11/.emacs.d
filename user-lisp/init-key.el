; -*- coding: utf-8; lexical-binding: t -*-

;;; Code:
(eval-when-compile
  (require 'use-package)
  (require 'keymap-hint))

;; Add several custom shortcuts in the TeX input method.
(eval-after-load "quail/Latin-ltx"
  '(load "init-tex-input-method"))

;; TODO: look into term/xterm.el
(defun z-setup-terminal ()
  ;; Translate ESC-* to M-*. This is needed for `read-key' to
  ;; recognize M-z in one step (otherwise it'll read the ESC only).
  (cl-loop for c from ?! to ?~ do
           ;; M-[ and M-O are used in function keys
           (when (not (memq c '(?\[ ?O)))
             (keymap-set input-decode-map
               (concat "ESC " (char-to-string c))
               (concat "M-" (char-to-string c)))))
  (cl-loop for c from ?a to ?z do
    (keymap-set input-decode-map
      (concat "ESC C-" (char-to-string c))
      (concat "C-M-" (char-to-string c))))

  ;; CSI u style coding for C-. and C-M-. keys
  (cl-loop for c from ?! to ?~ do
           (let* ((s (format "%d" c))
                  (spaced (replace-regexp-in-string "\\([0-9]\\)" "\\1 " s)))
             (cl-loop for b in
                      '(("5" . "C-") ("7" . "C-M-")) do
                      (keymap-set input-decode-map
                        (concat "M-[ " spaced "; " (car b) " u")
                        (concat (cdr b) (char-to-string c)))))))
(add-hook 'tty-setup-hook #'z-setup-terminal)

(repeat-mode 1)

(use-package repeat-select-edit
  :bind ("C-." . repeat-select-edit)
  :config
  (put 'mortal-mode 'group-edit-start t)
  (put 'mortal-mode-exit 'group-edit-end t)
  )

(use-package kmacro
  :config
  (setcdr (assq 'defining-kbd-macro minor-mode-alist)
          '((" "
             (:propertize
              (:eval (if (eq defining-kbd-macro 'append) "⊕" "●"))
              face (:foreground "#D04020")
              help-echo "Recording keyboard macro")))))

(keymap-hint-set ctl-x-r-map "
Rectangle╶─────      ───────╮ Register╶  ┬╴save  ╶─────  ──────╮ Bookmark╶─  ─────╮
_c_lear     _N_umber-lines  │ _+_: inc   │ _␣_:point   _B_uffer│ _m_: set         │
_d_elete    _o_pen  s_t_ring│ _j_ump     │ _n_umber    _F_ile  │ _b_: jump        │
_k_ill      _y_ank          │ _i_nsert   │ _f_rameset          │ _l_ist           │
_M-w_:copy  _r_egister      │ _s_ave text│ _w_indow-cfg        │ _M_: no-overwrite│
" :load-map 't :bind "?")

(keymap-hint-set vc-prefix-map "
_+_:update   ch_a_nge log    print _l_og   _d_ir     _h_istory     _m_erge
_=_:diff     log _I_ncoming  root _L_og    _P_ush    reg_i_ster    _r_etrieve-tag
root-_D_iff  log _O_utgoing  _~_:revision  i_G_nore  _g_:annotate  _u_:revert
" :load-map 't :bind "?")

(defun z-kill-buffer (arg)
  "Kill this buffer, or with ARG, call `kill-buffer' instead."
  (interactive "P")
  (if arg (call-interactively 'kill-buffer)
    (kill-buffer)))
(define-key (current-global-map) [remap kill-buffer] 'z-kill-buffer)
(put 'z-kill-buffer 'command-semantic 'kill-buffer)

;; lisp is not a package
;; (use-package lisp)
(defun backward-down-list (arg)
  "Go down list backwards ARG times."
  (interactive "^p")
  (down-list (- (or arg 1))))

(bind-keys ("C-M-o" . up-list)
           ("C-M-j" . backward-down-list)
           ("C-M-l" . down-list)   ; was `reposition-window'
           ("M-r"   . raise-sexp)) ; was `move-to-window-line-top-bottom'

(defun region-multiline-p ()
  "Return non-nil of region is active and across multiple lines."
  (when (use-region-p)
    (let ((p (point))
          (m (mark)))
    (if (> p m)
        (< m (line-beginning-position))
      (> m (line-end-position))))))

(defvar-local last-narrow-region nil
  "Remember last narrowing region, used by `narrow-dwim'.")
(defun narrow-dwim ()
  "If region is multiline, narrow to region. Otherwise toggle narrowing."
  (interactive)
  (cond ((region-multiline-p)
         (narrow-to-region (region-beginning) (region-end))
         (deactivate-mark))
        ((buffer-narrowed-p)
         (setq last-narrow-region (cons (point-min-marker) (point-max-marker)))
         (widen))
        (last-narrow-region
         (narrow-to-region (car last-narrow-region) (cdr last-narrow-region))
         (setq last-narrow-region nil))
        ('t
         (message "No previous narrowing."))))
(bind-keys ("C-x n n" . narrow-dwim))

(use-package region-bindings-mode :demand
  :diminish 'region-bindings-mode
  :functions region-bindings-mode-enable
  :config
  (region-bindings-mode-enable))

(use-package easy-pair
  :commands (easy-pair-delete
             easy-pair-kill-inside)
  :bind (:map region-bindings-mode-map
              ("DEL" . easy-pair-delete)
              ("i" . easy-pair-kill-inside))
  :bind (("M-*" . easy-pair-backward-slurp)
         ("M-(" . easy-pair-backward-barf)
         ("M-)" . easy-pair-barf)
         ("M-_" . easy-pair-slurp)))

(use-package inc-num
  :bind ("M-+" . inc-num-at-point)
  :bind (:map region-bindings-mode-map
              ("M-+" . inc-num-in-region)))

(use-package z-misc
  :bind
  ("M-."   . z-search-forward-char)
  ("M-,"   . z-search-backward-char)
  ("M-|"   . z-shell-command-on-buffer)
  ("C-x ;" . z-align-char)
  ("C-x $" . z-toggle-selective-display)
  ("C-x /" . z-ediff-this-buffer)
  ("C-x _" . z-shrink-other-window-if-larger-than-buffer)
  ("C-M-\\" . indent-list-or-sexp))
(bind-keys :map region-bindings-mode-map
           ("M-|"    . shell-command-on-region)
           ("C-M-\\" . indent-region))

(use-package like-this
  :bind
  ("M-n" . like-this-next)
  ("M-p" . like-this-prev))

(defun z-kill-ring-save (arg)
  "Wrapper around `kill-ring-save'.

If ARG is non-nil and we are on terminal, then call
`clipetty-kill-ring-save'."
  (interactive "P")
  (if (and arg (frame-terminal))
      (call-interactively 'clipetty-kill-ring-save)
    (call-interactively 'kill-ring-save)))
(keymap-set region-bindings-mode-map
           "M-w" #'z-kill-ring-save)

(use-package clipetty
  :commands clipetty-kill-ring-save)

(use-package argatpt
  :commands (transpose-args forward-arg backward-arg))

(use-package transpose-dwim
  :bind (("C-M-t" . transpose-dwim))
  :bind (:map region-bindings-mode-map
              ("C-t" . transpose-dwim-regions)))

;; Maybe we want to expand on thing-at-point a bit to support
;; list-like things that can nest, by adding an "expand" function.
;; Also embark has similar logic, see `embark-target-finders'.
(use-package easy-kill :ensure
  :functions (easy-kill-mark-region easy-kill-exit)
  :bind ([remap kill-ring-save] . easy-kill)
  :init
  (eval-when-compile
    (defmacro easy-kill-defun-on-selection (name func)
    `(easy-kill-defun ,name ()
       ,(concat "Call `" (symbol-name (cadr func)) "' on easy-kill selection.")
    (interactive)
    (save-mark-and-excursion
     (easy-kill-mark-region)
     (call-interactively ,func)))))

  :config
  (easy-kill-defun-on-selection easy-kill-transpose #'transpose-dwim-regions)
  (easy-kill-defun-on-selection easy-kill-wrap-region #'self-insert-command)
  (easy-kill-defun-on-selection easy-kill-indent-region #'indent-region)
  (easy-kill-defun-on-selection easy-kill-comment-dwim #'comment-dwim)
  (easy-kill-defun-on-selection easy-kill-raise #'raise-sexp)

  (easy-kill-defun easy-kill-inside ()
    (interactive)
    (easy-pair-kill-inside (easy-kill-get start) (easy-kill-get end)))

  (defun easy-kill-delete-pairs ()
    (interactive)
    (easy-pair-delete (prefix-numeric-value current-prefix-arg)
                    (easy-kill-get start)
                    (easy-kill-get end))
    (when (eq (easy-kill-get start) (easy-kill-get end))
      (message "No selection, exit easy-kill")
      (easy-kill-exit)))

  (defun easy-kill--build-match ()
    "Build a match list for `like-this-next'."
    (let* ((s (easy-kill-get thing))
           (str (buffer-substring-no-properties
                 (easy-kill-get start)
                 (easy-kill-get end)))
           (poffset (- (point) (easy-kill-get start))))
      (list 'thing s str poffset)))

  (easy-kill-defun easy-kill-next-like-this (&optional arg)
    (interactive "p")
    (like-this-next arg (easy-kill--build-match))
    (setq this-command 'like-this-next))

  (easy-kill-defun easy-kill-prev-like-this (&optional arg)
    (interactive "p")
    (like-this-prev arg (easy-kill--build-match))
    (setq this-command 'like-this-prev))


  (setq easy-kill-unhighlight-key (kbd "SPC"))
  (setq easy-kill-try-things '(url email arg sexp line))

  (setq easy-kill-alist '((?w word       " ")
                          (?s sexp       "\n")
                          (?l list       "\n")
                          (?f filename   "\n")
                          (?a arg        "\n")
                          (?d defun      "\n\n")
                          (?D defun-name " ")
                          (?p paragraph  "\n")
                          (?n line       "\n") ;changed from ?e
                          (?. sentence   " ")
                          (?' string)
                          (?b buffer-file-name)))
  (bind-keys
   :map easy-kill-base-map
   ([remap like-this-next] . easy-kill-next-like-this)
   ([remap like-this-prev] . easy-kill-prev-like-this)
   ("<f1>" . easy-kill-help)
   ("C-h"  . easy-kill-help)
   ("DEL"  . easy-kill-delete-pairs)
   ("k"    . easy-kill-region)
   ("m"    . easy-kill-mark-region)
   ("i"    . easy-kill-inside)
   ("t"    . easy-kill-transpose)
   ("r"    . easy-kill-raise)
   (";"    . easy-kill-comment-dwim)
   ("("    . easy-kill-wrap-region)
   (")"    . easy-kill-wrap-region)
   ("["    . easy-kill-wrap-region)
   ("]"    . easy-kill-wrap-region)
   ("{"    . easy-kill-wrap-region)
   ("}"    . easy-kill-wrap-region)
   ("\""   . easy-kill-wrap-region)
   ("'"    . easy-kill-wrap-region)
   ("\\"   . easy-kill-indent-region)))

(use-package simple
  :diminish (auto-fill-function . " ¶")
  :diminish (visual-line-mode . " 󰖶 ");↵
  :diminish (next-error-follow-minor-mode . "  ");⇅
  :hook ((before-save . delete-trailing-whitespace)
         (text-mode . turn-on-auto-fill))
  :commands (cycle-spacing-0)
  :bind (("M-\\"        . cycle-spacing-0)
         ("M-c"         . capitalize-dwim)
         ("M-l"         . downcase-dwim)
         ("M-u"         . upcase-dwim)
         ("M-="         . z-toggle-activate-mark)
         ("C-?"         . undo-redo)
         ("<XF86Eject>" . keyboard-escape-quit)
         ("<f6>"        . scratch-buffer))
  :config
  (setq next-error-message-highlight 't)

  (defun cycle-spacing-0 ()
    "Remove adjacent spaces, but undo if the command is issued a second time."
    (interactive)
    (let ((cycle-spacing-actions '(delete-all-space restore)))
      (call-interactively #'cycle-spacing)))

  ;; Decouple exchange-point-and-mark and activating region.
  ;; TODO: in 31, just need exchange-point-and-mark-highlight-region
  (when (< emacs-major-version 31)
    (defun z-exchange-point-and-mark (&optional arg)
      "Like `exchange-point-and-mark', but ARG means toggle active region,
instead of inactivate region."
      (interactive "P")
      (let ((active (xor arg (use-region-p))))
        (if (and (bound-and-true-p rectangle-mark-mode)
                 (fboundp 'rectangle-exchange-point-and-mark))
            (rectangle-exchange-point-and-mark (not active))
          (exchange-point-and-mark (not active)))))
    (bind-key [remap exchange-point-and-mark] #'z-exchange-point-and-mark))
  ;; only in 31
  (setq exchange-point-and-mark-highlight-region nil)

  (defun z-toggle-activate-mark ()
    "Toggle active region, without moving the mark."
    (interactive)
    (if (region-active-p)
        (deactivate-mark)
      (activate-mark)))

  (bind-keys :map special-mode-map
             ("j" . scroll-up-command)
             ("k" . scroll-down-command)
             ("a" . move-beginning-of-line)
             ("e" . move-end-of-line)
             ("f" . forward-char)
             ("b" . backward-char)
             ("n" . next-line)
             ("p" . previous-line)
             ("{" . backward-paragraph)
             ("}" . forward-paragraph)
             ("[" . backward-page)
             ("]" . forward-page)
             ("c" . god-mode-self-insert)
             ("l" . god-mode-self-insert)
             ("x" . god-mode-self-insert))
  (put 'previous-error-no-select 'command-semantic 'previous-line)
  (put 'next-error-no-select 'command-semantic 'next-line))

(use-package string-inflection
  :bind (("M-U" . string-inflection-upcase)
         ("M-C" . string-inflection-camelcase-cycle)
         ("M-L" . string-inflection-underscore-cycle))
  :config
  (defun string-inflection-camelcase-cycle ()
  "fooBar => FooBar => fooBar"
  (interactive)
  (string-inflection-insert
   (string-inflection-camelcase-cycle-function
    (string-inflection-get-current-word))))

  (defun string-inflection-camelcase-cycle-function (str)
  "fooBar => FooBar => fooBar"
  (cond
   ((string-inflection-upper-camelcase-p str)
    (string-inflection-lower-camelcase-function str))
   (:else
    (string-inflection-upper-camelcase-function str))))

  (defun string-inflection-underscore-cycle ()
  "foo_bar => foo-bar => foo_bar"
  (interactive)
  (string-inflection-insert
   (string-inflection-underscore-cycle-function
    (string-inflection-get-current-word))))

  (defun string-inflection-underscore-cycle-function (str)
  "foo_bar => foo-bar => foo_bar"
  (cond
   ((string-inflection-underscore-p str)
    (string-inflection-kebab-case-function str))
   (:else
    (string-inflection-underscore-function str)))))

(use-package find-file
;; TODO: maybe use `find-sibling-file'.
  :bind ("C-x C-r" . ff-find-other-file))

(defun global-text-scale-toggle2 (frame)
  "Toggle default font between height 17 and 19 for FRAME."
  (interactive (list (selected-frame)))
  (let ((new (if (< 180 (face-attribute 'default :height frame))
                 170 190)))
      (set-face-attribute 'default frame :height new)))

(bind-keys ("C-x C-0")                  ; unbind `text-scale-adjust'
           ("C-x 5 ="   . global-text-scale-toggle2)
           ("<mouse-3>" . mode-line-previous-buffer)
           ("<mouse-4>" . mode-line-next-buffer)
           ("C-z"))

(use-package window-role
  :bind   (("<f5>" . window-role-repl-toggle)
           ("<f6>" . window-role-ref-toggle))
  :config
  (defvar-window-role window-role-repl
    "Window role for REPL buffers"
    :predicate (derived-mode comint-mode vterm-mode)
    :mode-line "∞ "
    :new-buffer-func new-default-r-buffer)

  (defun window-role-repl-toggle ()
    "Toggle repl windows"
    (interactive)
    (window-role-toggle-window 'window-role-repl))

  (defvar-window-role window-role-ref
    "Window role for reference type buffers"
    :predicate (or (derived-mode compilation-mode occur-mode xref--xref-buffer-mode)
                   "\\*scratch\\*")
    :mode-line "※ ")

  (defun window-role-ref-toggle ()
    "Toggle repl windows"
    (interactive)
    (window-role-toggle-window 'window-role-ref)))

(use-package window
  :bind (("<f11>"   . shrink-window)
         ("<f12>"   . enlarge-window)
         ;; We only have a frame parameter buffer-predicate. If we
         ;; have one at window level, we can implement something like
         ;; `purpose'.
         ("M-9"     . previous-buffer)
         ("M-0"     . next-buffer)
         ("C-x C-<left>")
         ("C-x C-<right>")
         ("M-8"     . bury-buffer)
         ("M-7"     . unbury-buffer)
         ("C-x 4 o" . display-buffer)
         ("C-x 9"   . delete-other-windows-vertically)
         ("M-j" . other-window)
         ("M-J" . window-swap-states))
  :config
  (setq recenter-positions '(middle top bottom))
  ;; Only in 31.
  (setq quit-window-kill-buffer
        '(man-common Custom-mode dired-mode))
  (defun buffer-edit-indirect-p (buffer-or-name &optional args)
    "Returns non-nil if BUFFER-OR-NAME is an edit-indirect buffer."
    (with-current-buffer buffer-or-name
      edit-indirect--overlay))

  (setq display-buffer-alist
        '((buffer-edit-indirect-p
           (display-buffer-same-window))
          ((category . window-role-repl)
           (display-buffer-at-bottom) ; maybe use display-buffer-in-side-window
           (side . bottom) (dedicated . nil))))

  ;; TODO: a version of delete-other-windows that keeps side windows.
  ;; If there is no side windows (see `window-toggle-side-windows'),
  ;; then call the real `delete-other-windows'.

  (keymap-hint-set resize-window-repeat-map "
_^_ large _v_ shrink  _{_ _}_ horizontal
" :load-map 't :bind "?")
  (bind-keys ("<f10>"   . resize-window-repeat-map-hint))
  (put 'bury-buffer 'command-semantic 'switch-to-buffer)
  (put 'unbury-buffer 'command-semantic 'switch-to-buffer)
  (put 'previous-buffer 'command-semantic 'switch-to-buffer)
  (put 'next-buffer 'command-semantic 'switch-to-buffer))

(use-package windmove
  :bind (("C-x <left>" . windmove-left)
         ("C-x <right>" . windmove-right)
         ("C-x <up>" . windmove-up)
         ("C-x <down>" . windmove-down))
  :config
  (defvar-keymap windmove-repeat-map
    :doc "Repeat map for windmove commands."
    :repeat t
    "<left>" #'windmove-left
    "<right>" #'windmove-right
    "<up>" #'windmove-up
    "<down>" #'windmove-down)
  )


(defun toggle-show-trailing-whitespace ()
   "Toggle `show-trailing-whitespace'."
   (interactive)
   (setq show-trailing-whitespace (not show-trailing-whitespace))
   (message "show-trailing-whitespace set to %s" show-trailing-whitespace))

;; Toggle commands

(defun mode-char (&rest syms)
  "Return a char for the first active minor mode in SYMS."
  (or (seq-some
       (lambda (sym)
         (if (and (boundp sym) (symbol-value sym))
           (if-let* ((m (car (alist-get sym minor-mode-alist)))
                     (str (format-mode-line m))
                     (s (and (stringp str) (string-trim str)))
                     (char (and (= (length s) 1) s)))
                 char "✔")))
       syms)
      "⁃"))

(defvar-keymap toggle-options-map
  :doc "Shortcut for toggle some options"
  "'"    #'electric-quote-mode
  "a"    #'abbrev-mode
  "c"    #'completion-preview-mode
  "d"    #'rainbow-delimiters-mode
  "e"    #'visual-line-mode
  "f"    #'auto-fill-mode
  "h"    #'highlight-changes-mode
  "i"    #'rainbow-identifiers-mode
  "m"    #'flymake-mode
  "p"    #'flyspell-prog-mode
  "n"    #'display-line-numbers-mode
  "o"    #'outline-minor-mode
  "r"    #'auto-revert-mode
  "R"    #'rainbow-mode
  "s"    #'whitespace-mode
  "t"    #'toggle-show-trailing-whitespace
  "u"    #'which-function-mode
  "w"    #'subword-mode
  "W"    #'superword-mode
  "x"    #'xterm-mouse-mode
  "y"    #'flyspell-mode)

(keymap-hint-set toggle-options-map
 (format
  "
Toggle:
%s rainbow-_d_elimiters     %s _a_bbrev       %s _o_utline-minor-mode    %s fly_m_ake
%s rainbow-_i_dentifiers    %s auto-_f_ill    %s _c_ompletion-preview    %s _x_term-mouse
%s _R_ainbow colors         %s visual-lin_e_  %s fl_y_spell/_p_rog       %s elec-_'_
%s _h_ighlight-changes      %s auto-_r_evert  %s sub_w_ord/super_W_ord
%s white_s_pace/_t_railing  %s line-_n_um     %s which-f_u_nc
"
  (mode-char 'rainbow-delimiters-mode)
  (mode-char 'abbrev-mode)
  (mode-char 'outline-minor-mode)
  (mode-char 'flymake-mode)
  (mode-char 'rainbow-identifiers-mode)
  (mode-char 'auto-fill-function)
  (mode-char 'completion-preview-mode)
  (mode-char 'xterm-mouse-mode)
  (mode-char 'rainbow-mode)
  (mode-char 'visual-line-mode)
  (mode-char 'flyspell-mode)
  (mode-char 'electric-quote-mode)
  (mode-char 'highlight-changes-mode)
  (mode-char 'auto-revert-mode)
  (mode-char 'subword-mode 'superword-mode)
  (mode-char 'whitespace-mode)
  (mode-char 'display-line-numbers-mode)
  (mode-char 'which-function-mode))
 :bind "SPC" :keep 'once :load-map 't)
(keymap-global-set "<f2>" #'toggle-options-map-hint)

(setq display-line-numbers-type 'relative)

(use-package hi-lock
  :bind ("M-s h SPC" . hi-lock-mode))

(use-package subword
  :bind (("M-F" . subword-forward)
         ("M-B" . subword-backward)
         ("M-D" . subword-kill)
         ("M-T" . subword-transpose)))

(use-package rainbow-mode :diminish rainbow-mode)

(use-package pulsar
  :init
  (setq pulsar-iterations 5)
  (pulsar-global-mode 1)
  :config
  ;; Author made weird choice to use separate variable
  ;; `pulsar-tty-color' and replace the background with it, instead of
  ;; supporting tty frames on that face.
  (setq pulsar-tty-color (face-background pulsar-face)))

(use-package flyspell :diminish "  ";⍹
  :commands (flyspell-mode flyspell-prog-mode)
  :hook (text-mode . turn-on-flyspell)
  :config
  (bind-keys :map flyspell-mode-map
            ("C-M-i")))

(use-package rainbow-delimiters :ensure
  :commands (rainbow-delimiters-mode)
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package autorevert
  :diminish (auto-revert-mode . " 󰑐")   ;↻
  :commands (auto-revert-mode))

(use-package whitespace :diminish " 󱁐 " ;␣
  :commands (whitespace-mode))

(use-package abbrev
  :diminish (abbrev-mode . " ∂")
  :hook (text-mode . abbrev-mode))

(use-package hideshow :diminish (hs-minor-mode . " ◌")
  :bind ("M-$" . hs-dwim)
  :functions hs-hide-level hs-show-all hs-hide-all hs-toggle-hiding
  :config
  (defun hs-dwim (arg)
    "Hide-show smartly based on ARG:
  Given positive number, call `hs-hide-level'.
  Given negative universal arg, call `hs-hide-all'.
  Given universal arg, call `hs-show-all'.
  Otherwise call `hs-toggle-hiding'."
    (interactive "P")
    (hs-minor-mode 1)
    (cond ((and (numberp arg) (> arg 0)) (hs-hide-level arg))
          ((eq '- arg) (hs-hide-all))
          ((and (listp arg) (numberp (car arg)))
           (hs-show-all) (hs-minor-mode -1))
          (:else (hs-toggle-hiding)))))

(use-package goto-chg :ensure
  :bind (("M-i" . goto-last-change)
         ("M-I" . goto-last-change-reverse)))

;; For use with avy
(defvar ctl-j-map (make-sparse-keymap)
  "Keymap behind C-j. Called by `z-goto-char'.")

;; (use-package flash
;;   :load-path "flash"
;;   :bind ("C-j" . flash-jump)
;;   :config
;;   (setq flash-mode-map ctl-j-map)
;;   (bind-keys :map ctl-j-map
;;              ("C-j" . flash-jump-continue)))

(use-package avy :ensure :defer 5
  :bind ("C-j" . z-goto-char)
  :bind (:map minibuffer-local-map
              ("C-j" . z-goto-char))
  :bind (:map ctl-j-map
              ("SPC" . avy-goto-line)
              ;;("C-k" . avy-kill-region)
              ("C-h" . ctl-j-help)
              ("TAB" . avy-yank-word-1))
  :config
  (defun ctl-j-help ()
    "Show help for ctl-j-map."
    (interactive)
    (describe-keymap ctl-j-map)
    (let ((inhibit-read-only t)
          (len (length "avy-action-"))
          (i 1))
      (with-current-buffer (help-buffer)
        (insert "Avy dispatch:\n")
        (mapc
         (lambda (x)
           (insert
            (format "%s: %s"
                    (propertize
                     (char-to-string (car x))
                     'face 'help-key-binding)
                    (substring (symbol-name (cdr x)) len)))
           (insert (if (eq (mod i 4) 0) "\n" " \t"))
           (setq i (1+ i)))
         avy-dispatch-alist)
        (unless (eq (mod i 4) 1)
          (insert "\n")))))

  (require 'subword)
  (setq avy-styles-alist '((avy-goto-char . de-bruijn))
        avy-keys
        '(?s ?d ?f ?g ?h ?j ?k ?l ?w ?e ?r ?u ?i ?o)
        avy-subword-extra-word-chars nil
        avy-orders-alist '((avy-goto-char . avy-order-closest)
                           (avy-goto-subword-1 . avy-order-closest)))

  (defun avy-action-on-word-1 (char &optional arg beg end symbol action)
    "Like `avy-goto-word-1', provide ACTION as argument."
    ;; Copy code of avy-goto-word-1. avy-with set avy-action to nil,
    ;; so we can not set a default action and just call avy-goto-word-1.
    (avy-with avy-goto-word-1
      (let* ((str (string char))
             (regex (cond ((string= str ".")
                           "\\.")
                          ((and avy-word-punc-regexp
                                (string-match avy-word-punc-regexp str))
                           (regexp-quote str))
                          ((<= char 26)
                           str)
                          (:else
                           (concat
                            (if symbol "\\_<" "\\b")
                            str)))))
        (avy-jump regex
                  :window-flip arg
                  :beg beg
                  :end end
                  :action action))))

  (defun avy-yank-word-1 (char &optional arg beg end symbol)
    "Like `avy-goto-word-1', but yank instead."
    (interactive (list (read-char "char: " t)
                       current-prefix-arg))
    (avy-action-on-word-1 char arg beg end symbol 'avy-action-yank))

  (defun avy-goto-nth-char (char &optional n)
    "Jump to the currently visible N-th character in a sequence of CHAR.
N=9 is interpreted as the last one in sequence. N=0 is interpreted as passing the
last CHAR in a sequence."
    (interactive (list (read-char "char: " t)
                       current-prefix-arg))
    (let* ((regexp-char
            (if (= 13 char)
                "\n"
              (regexp-quote (string char))))
           regexp
           capture-group)
      (cond
       ((eq n 0)
        (setq regexp
              (concat regexp-char
                      "\\($\\|[^" (string char) "]\\)")
              capture-group 1))
       ((eq n 9)
        (setq regexp
              (concat regexp-char
                      "\\(?:$\\|[^" (string char) "]\\)")
              capture-group 0))
       ((numberp n)
        (setq regexp
              (concat "\\(?:^\\|[^"
                      (string char)
                      "]\\)" regexp-char "\\{" (number-to-string (1- n))
                      "\\}\\(" regexp-char "\\)")
              capture-group 1))
       (:else
        (setq regexp regexp-char
              capture-group 0)))
      (avy-with avy-goto-char
        ;;(setq avy-action (or action avy-action))
        (avy-process
         (avy--regex-candidates regexp nil nil nil capture-group)))))

  (defun z-goto-char (char &optional arg)
    "Call `avy-goto-nth-char' or `avy-goto-subword-1', but respect bindings
in `ctl-j-map' first."
    (interactive (list (read-char "C-j ")
                       current-prefix-arg))
    (let ((act (lookup-key ctl-j-map (char-to-string char))))
      (cond (act (call-interactively act))
            ((string-match-p "[[:alpha:]]" (char-to-string char))
             (avy-goto-subword-1 char arg))
            (:else (avy-goto-nth-char char arg)))))
)


(use-package zap-to-char-dwim
  :bind (("M-z" . zap-to-char-dwim)
         ("M-Z" . zap-back-to-char-dwim)))

(use-package find-dired
  :bind ("C-x d" . find-name-dired))

(use-package recentf
  :init
  (recentf-mode 1)
  :config
  (setq recentf-max-saved-items 80)
  (setq recentf-exclude '("/elpa/")))

(use-package xref
  :if (not (featurep 'google))
  :bind (("C-x ." . xref-find-definitions) ; `set-fill-prefix' in 31
         ("C-x ?" . xref-find-references)
         ("C-x ," . xref-go-back)))

(use-package vertico :ensure
  :bind ("M-s M-s" . vertico-repeat)
  :init
  (vertico-mode)
  (add-hook 'minibuffer-setup-hook #'vertico-repeat-save)
  :config
  (setq vertico-resize t)
  (setq vertico-cycle t)
  (setq vertico-count-format nil))

(use-package orderless :ensure
  :init
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (setq orderless-style-dispatchers '(+orderless-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  (setq completion-styles '(orderless)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion))))
  (defun first-prefix-dispatch (pattern index _total)
    (if (= index 0) 'orderless-literal-prefix))
  (orderless-define-completion-style orderless-first-prefix
    (orderless-style-dispatchers '(first-prefix-dispatch
                                   orderless-affix-dispatch)))
  )

(use-package corfu
  :bind (:map corfu-map
              ([remap set-mark-command] . corfu-insert-separator))
  :custom
  (corfu-auto t)
  (corfu-auto-delay 1)                  ; 1 second before pop-up
  (corfu-auto-prefix 1)
  (corfu-cycle t)
  (corfu-quit-no-match t)
  :init
  (global-corfu-mode)
  :config
  (defvar-local z-corfu-auto-capf-list nil
    "Buffer-local list of Capf functions allowed to run during auto-completion.")

  ;; Restrict background auto-completion to only use our background hook list
  (defun z-corfu-auto-restrict-capf (orig-fun &rest args)
    "Run `corfu-auto' restricting backends to `z-corfu-auto-capf-list'."
    (let ((completion-at-point-functions z-corfu-auto-capf-list))
      (apply orig-fun args)))

  (advice-add #'corfu-auto--complete-deferred
              :around #'z-corfu-auto-restrict-capf))



(use-package marginalia :ensure
  :after vertico
  :init
  (marginalia-mode 1)
  :config
  (defun z-marginalia--buffer-status (buffer)
    "Return the status of BUFFER as a string."
    (format-mode-line '((:propertize
                         (:eval (z-buffer-status))
                         face marginalia-modified)
                        marginalia-separator
                        ;; InactiveMinibuffer has 18 letters, but there are longer names.
                        ;; For example Org-Agenda produces very long mode names.
                        ;; Therefore we have to truncate.
                        (20 (-20 (:propertize mode-name face marginalia-mode))))
                      nil nil buffer))
  (advice-add #'marginalia--buffer-status
              :override #'z-marginalia--buffer-status)

  ;; remove some less interesting info
  (defun z-marginalia--annotate-local-file (cand)
    "Annotate local file CAND."
    (when-let (attrs (file-attributes (substitute-in-file-name
                                       (marginalia--full-candidate cand))
                                      'integer))
      (marginalia--fields
       ((file-size-human-readable (file-attribute-size attrs))
        :face 'marginalia-size :width -7)
       ((marginalia--time (file-attribute-modification-time attrs))
        :face 'marginalia-date :width -12))))
  (advice-add #'marginalia--annotate-local-file
              :override #'z-marginalia--annotate-local-file)

  (add-to-list 'marginalia-command-categories
               '(consult-find . file)))

(use-package consult :ensure
  :bind (("M-o" . consult-buffer)
         ([remap switch-to-buffer] . consult-buffer)
         ([remap switch-to-buffer-other-window] . consult-buffer-other-window)
         ([remap switch-to-buffer-other-frame] . consult-buffer-other-frame)
         ([remap switch-to-buffer-other-tab] . consult-buffer-other-tab)
         ([remap project-switch-to-buffer] . consult-project-buffer)
         ;; C-c C-l in `comint-mode-map'
         ([remap comint-dynamic-list-input-ring] . consult-history)
         ("C-x f" . consult-find)
         ("M-s l" . consult-focus-lines) ; similar to loccur
         ("M-s M-l" . consult-keep-lines)
         ("M-s M-g" . consult-grep)
         ("M-s M-r" . consult-ripgrep)
         ("M-s e" . consult-isearch-history)  ; similar to isearch-edit-string
         ;("M-y" . consult-yank-pop)
         ("M-g l" . consult-line)
         ("M-g o" . consult-outline)
         ("M-g SPC" . consult-mark)
         ("M-g @" . consult-global-mark)
         ("M-g m" . consult-bookmark)
         ("M-g g" . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("C-x C-z" . consult-complex-command))
  :config
  (setq consult-goto-line-numbers nil)
  (put 'consult-buffer 'command-semantic 'switch-to-buffer)
  (put 'consult-project-buffer 'command-semantic 'switch-to-buffer)

  (keymap-set consult-narrow-map "C-h" #'consult-narrow-help))


;; (keymap-hint-set goto-map "
;; Loc╶  ──  ────────╮ _`_err╮ _r_egister╮ _i_menu/_M-i_
;; _l_ine  _g_ #:col │ _n_ext│ _␣_ mark  │ book_m_ark
;; _c_har  _⇥_ column│ _p_rev│ gl_@_bal  │ _o_utline
;; " :load-map 't :bind "?")

(use-package consult-imenu
  :bind (("M-g i" . consult-imenu)
         ("M-g M-i" . consult-imenu-multi)))

(use-package consult-compile
  :bind ("M-g `" . consult-compile-error))

(use-package consult-register
  :bind ("M-g r" . consult-register)
  :bind (:map ctl-j-map
              ("C-j" . consult-register-load)
              ("C-k" . consult-register-store))
  :init
  ;; Better preview of registers.
  (setq register-preview-function #'consult-register-format)
  (setq register-preview-delay 0.5)
  (advice-add #'register-preview :override #'consult-register-window)
  )

(use-package embark :ensure
  :after vertico
  :bind (("M-m" . embark-act)
         ("M-M" . embark-act-all))
  :bind (:map vertico-map          ; maybe use `minibuffer-local-map'.
              ("M-s o" . embark-export))
  :config
  ;; TODO: (setq prefix-help-command #'embark-prefix-help-command)
  (defun embark-target-easy-kill ()
    "Target from `easy-kill'."
    (when (and (bound-and-true-p easy-kill-candidate)
               (eq (current-buffer) (easy-kill-get buffer)))
      `(,(easy-kill-get thing)
        ,(easy-kill-candidate)
        .  ,(easy-kill-get bounds))))
  (add-to-list 'embark-target-finders 'embark-target-easy-kill)
  )


(use-package embark-consult :ensure
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

(provide 'init-key)
;;; init-key.el ends here
