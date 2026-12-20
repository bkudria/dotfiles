;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
(setq user-full-name "Benjamin Kudria"
      user-mail-address "ben@kudria.net")

;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-symbol-font' -- for symbols
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
(setq doom-font (font-spec :family "Iosevka Nerd Font" :size 28 :weight 'regular)
      doom-variable-pitch-font (font-spec :family "Iosevka Aile" :size 28))
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
;; (setq doom-theme 'doom-one)
;; Specify both a dark and light theme, like so and Doom will choose which one
;; to load based on your system light/dark setting:
;;
(setq doom-theme '(doom-gruvbox . doom-gruvbox-light) ; (DARK . LIGHT)
      doom-gruvbox-dark-variant "soft"
      doom-gruvbox-light-variant "hard")
;;
;; If you want more pro-active theme switching based on OS light/dark mode, look
;; up the `auto-dark' package.

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type 'relative)

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~")


;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `with-eval-after-load' block, otherwise Doom's defaults may override your
;; settings. E.g.
;;
;;   (with-eval-after-load 'PACKAGE
;;     (setq x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look them up).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;; Alternatively, use `C-h o' to look up a symbol (functions, variables, faces,
;; etc).
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.


;; Doom picks the half of `doom-theme' that matches the system appearance at
;; startup, but does not follow later changes. This Emacs build reports them
;; here. `load-theme' rather than `enable-theme', because doom-themes sets the
;; palette behind `doom-color' only when a theme's file is evaluated.
(add-hook! 'ns-system-appearance-change-functions
  (defun bk/match-system-appearance-h (appearance)
    (pcase doom-theme
      (`(,dark . ,light)
       (let ((theme (if (eq appearance 'dark) dark light)))
         (unless (custom-theme-enabled-p theme)
           (mapc #'disable-theme custom-enabled-themes)
           (load-theme theme t)))))))

;; Evil re-applies its stored cursor color on every `select-window', and Emacs
;; mirrors that into the frame's `cursor' face. Doom reads the face back when a
;; theme loads, but other theme hooks can select a window first, and face
;; customizations are applied later still. Recompute the face from its spec and
;; read it again once everything else has run.
(add-hook! 'doom-load-theme-hook :depth 100
  (defun bk/resync-evil-cursor-color-h ()
    (custom-theme-recalc-face 'cursor)
    (+evil-update-cursor-color-h)))

(load! "better-gruvbox")
(load! "markdown-evil-toggle.el")
(setq evil-respect-visual-line-mode t)
(setq confirm-kill-emacs 'nil)
(setq initial-frame-alist '((fullscreen . maximized)))
(setq server-client-instructions 'nil)
(setq-default fill-column 140)
(setq-default tab-width 2)
(setq-default standard-indent 2)

(setq scroll-preserve-screen-position t
      scroll-conservatively 0
      maximum-scroll-margin 0.5
      scroll-margin 200)

(global-subword-mode)

;; Doom's "…" is two cells wide in Iosevka Nerd Font, but Emacs counts it as
;; one, which throws off which-key's column padding. With no ellipsis, a label
;; over `which-key-max-description-length' is cut off without a mark.
(setq which-key-ellipsis "")

;; which-key lays a popup out as short and wide as fits on one page, so capping
;; the columns is what makes it taller. The height limit is raised so that long
;; keymaps still fit on one page.
(setq which-key-max-description-length 40
      which-key-max-display-columns 4
      which-key-side-window-max-height 0.45)

;; Doom abbreviates a command's prefix in which-key labels but keeps its
;; separator, showing `evil-goto-line' as the ellipsis plus "-goto-line". Drop
;; the separator too.
(defadvice! bk/which-key-abbreviate-whole-prefix-a (spec)
  "Replace the prefix of SPEC's description with `which-key-ellipsis'."
  :override #'doom-which-key-truncate-prefixes
  (save-match-data
    (if (string-match (string-join doom-which-key-trim-prefixes "\\|") (cdr spec))
        (cons (car spec)
              (concat which-key-ellipsis (substring (cdr spec) (match-end 0))))
      spec)))

(map!
 :leader
 :desc "directory" "-"     #'dirvish
 :desc "other"     "<tab>" #'evil-switch-to-windows-last-buffer

 :prefix "f"
 :desc "yank file path from project"     "y" #'+default/yank-buffer-path-relative-to-project
 :desc "yank file path"                  "Y" #'+default/yank-buffer-path
 )


(use-package! markdown-mode
  :defer t
  :config
  (add-hook 'markdown-mode-hook #'valign-mode)
  )

(use-package! claude-code
  :defer t
  :init
  ;; claude-code exports its keymap as a variable alone, which a key binding
  ;; can't autoload, so this command stands in for the keymap until `:config'
  ;; binds the real one over it.
  (defun bk/claude-code-load-and-replay-keys ()
    "Load claude-code, then replay the keys that ran this command."
    (interactive)
    (require 'claude-code)
    (let ((keys (this-command-keys-vector)))
      (unless (keymapp (key-binding keys))
        (user-error "Loading claude-code did not bind its keymap to %s"
                    (key-description keys)))
      (setq unread-command-events
            (mapcar (lambda (event) (cons t event))
                    (listify-key-sequence keys)))))

  (map! :leader
        :prefix "c"
        :desc "+claude" "c" #'bk/claude-code-load-and-replay-keys)

  :config
  ;; optional IDE integration with Monet
  (add-hook 'claude-code-process-environment-functions #'monet-start-server-function)

  (monet-mode 1)

  (setq claude-code-terminal-backend 'vterm)


  (claude-code-mode)

  (map! :leader
        :prefix "c"
        :desc "+claude" "c" claude-code-command-map)

  ;; Optionally define a repeat map so that "M" will cycle thru Claude auto-accept/plan/confirm modes after invoking claude-code-cycle-mode / C-c M.
  ;; :bind
  ;; (:repeat-map my-claude-code-map ("M" . claude-code-cycle-mode))
  )


(defun evil-join-reverse ()
  "Join current line with previous line, placing previous line after current."
  (interactive)
  (when (> (line-number-at-pos) 1)
    ;; Save the previous line content
    (let ((prev-line (save-excursion
                       (forward-line -1)
                       (string-trim (thing-at-point 'line t)))))
      ;; Delete the previous line
      (save-excursion
        (forward-line -1)
        (delete-region (line-beginning-position) (1+ (line-end-position))))
      ;; Append previous line content to current line
      (end-of-line)
      (insert " " prev-line))))

(map! :n "K" #'evil-join-reverse)

(move-text-default-bindings)


(use-package! dired
  :defer t
  :config
  (setq dired-kill-when-opening-new-dired-buffer 't)
  )


(use-package! rainbow-identifiers
  :custom  (rainbow-identifiers-choose-face-function 'rainbow-identifiers-cie-l*a*b*-choose-face)
  :hook prog-mode)

(use-package! dimmer
  :hook (doom-first-input . dimmer-mode))

(use-package evil-extra-operator
  :bind
  (:map evil-normal-state-map
   ("gl" . evil-operator-clone)
   :map evil-visual-state-map
   ("gl" . evil-operator-clone)
   ))

(use-package! evil-matchit
  :hook (doom-first-input . global-evil-matchit-mode))

(use-package evil-replace-with-register
  :bind
  (:map evil-normal-state-map
   ("gr" . evil-replace-with-register)
   :map evil-visual-state-map
   ("gr" . evil-replace-with-register)))

(use-package emacs-everywhere
  :defer t
  :bind
  (:map emacs-everywhere-mode-map
        ("C-c C-c" . (lambda ()(interactive) (setq emacs-everywhere--contents nil) (emacs-everywhere-finish))))
  :config
  (remove-hook 'emacs-everywhere-init-hooks #'emacs-everywhere-insert-selection)
  (remove-hook 'emacs-everywhere-init-hooks #'emacs-everywhere-set-frame-position)
  (setq emacs-everywhere-markdown-windows '(".*"))
  (setq emacs-everywhere-markdown-apps '(".*"))
  (setq emacs-everywhere-frame-parameters
        `((name . "emacs-everywhere")
          (undecorated-round . t)
          (user-position . t)
          (width . 100)
          (height . 15)
          (left . 0.25)
          (top . 0.4)
          )
        ))

(use-package! doom-modeline
  :defer t
  :config
  (setq doom-modeline-buffer-file-name-style 'truncate-with-project)
  (setq doom-modeline-buffer-encoding 'nondefault)
  (setq doom-modeline-height 36)
  (setq doom-modeline-hud t)
  (setq doom-modeline-percent-position nil)
  (setq doom-modeline-hud-min-height 1))

(use-package! lsp-mode
  :defer t
  :config
  (setq lsp-auto-guess-root 't)
  (setq lsp-disabled-clients '(semgrep-ls rubocop-ls))
  )

;; The CSS language server doesn't advertise formatting to lsp-mode, so the
;; format module's `lsp' formatter would silently do nothing on save. Setting
;; `+format-with' first keeps `+lsp' from switching to it. scss-mode and
;; less-css-mode run `css-mode-hook' too, hence the generic `prettier', which
;; picks its parser from the file name.
(setq-hook! '(css-mode-hook css-ts-mode-hook) +format-with 'prettier)

(use-package! evil-textobj-line
  :after-call doom-first-input-hook)

(use-package! dirvish
  :hook (doom-first-input . dirvish-peek-mode)
  :custom
  (dirvish-quick-access-entries
   '(
     ("d" "~/Downloads/"                "Downloads")
     ("c" "~/code/"                     "Code")
     ("t" "~/templates/"                "Templates")))
  :config
  (setq dirvish-default-layout
        (if (> (frame-pixel-width) (frame-pixel-height))
            '(1 0.08 0.618)   ; landscape
          '(3 0.15 0)))        ; portrait
  )

;; undo-tree writes its history with `prin1', and one record that `read'
;; rejects makes the whole file fail to load. Records hold such values in text
;; properties on deleted text (markdown-mode keeps the buffer in its match
;; data), in the old value of a property change, and in the arguments of an
;; `apply' record (yasnippet passes a live snippet). Doom strips properties
;; from deleted text only as records enter the tree, which misses the records
;; undo-tree takes straight from an undo or redo, and those that
;; `combine-change-calls' nests.
(after! undo-tree
  (defun bk/undo-tree-readable-record (record)
    "Return RECORD as `read' will accept it, or nil if it has no such form."
    (pcase record
      (`(,(and (pred stringp) text) . ,position)
       (cons (substring-no-properties text) position))
      (`(apply ,delta ,beg ,end undo--wrap-and-run-primitive-undo ,from ,to ,records)
       `(apply ,delta ,beg ,end undo--wrap-and-run-primitive-undo ,from ,to
         ,(delq nil (mapcar #'bk/undo-tree-readable-record records))))
      ((or `(nil . ,_) `(apply . ,_))
       (and (ignore-errors (read (prin1-to-string record)) t)
            record))
      (_ record)))
  (add-hook 'undo-tree-pre-save-element-functions #'bk/undo-tree-readable-record))

(after! magit
  (add-hook 'after-save-hook 'magit-after-save-refresh-status)
  (setq magit-revision-show-gravatars '("^Author:     " . "^Commit:     ")))

;; The summary names every variable an .envrc changes, which wraps across the
;; echo area when there are many.
(after! envrc
  (setq envrc-show-summary-in-minibuffer nil))

(after! gptel
  (setq gptel-magit-backend (gptel-make-anthropic "Claude"
                              :stream t
                              :key #'gptel-api-key-from-auth-source)
        gptel-magit-model 'claude-sonnet-5-5))

;; Apply vertico-posframe customizations after the package loads
(after! vertico-posframe
  (load! "vertico-posframe-custom.el")
  (my-vertico-posframe-setup))

(use-package! allium-mode
  :mode "\\.allium\\'")
