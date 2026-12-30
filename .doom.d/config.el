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
      doom-variable-pitch-font (font-spec :family "Iosevka Etoile" :size 28))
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
;; (load! "markdown-evil-toggle")
(setq confirm-kill-emacs nil)
(setq initial-frame-alist '((fullscreen . maximized)))
(setq server-client-instructions nil)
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
 :desc "yank file path"                  "Y" #'+default/yank-buffer-path)


;; `markdown-ts-mode' counts `markdown-mode' as a parent but does not run its
;; hook, so each mode needs its own entry.
(add-hook! '(markdown-mode-hook markdown-ts-mode-hook) #'valign-mode)

;; Doom remaps these modes to `markdown-ts-mode' in `major-mode-remap-defaults',
;; which this variable overrides.
(use-package! markdown-modern
  :defer t
  :init
  (dolist (mode '(markdown-mode gfm-mode))
    (setf (alist-get mode major-mode-remap-alist) 'markdown-modern-mode))
  ;; It indents wrapped lines itself, and the prefix that `adaptive-wrap' puts
  ;; on each line would hide that indentation.
  (add-to-list '+word-wrap-visual-modes 'markdown-modern-mode)
  :config
  (setq markdown-modern-join-paragraph-lines t)

  ;; Defines the faces that better-gruvbox.el makes this package's inherit from.
  (require 'markdown-mode)
  (require 'visual-fill-column)

  (defun bk/markdown-modern-center-h ()
    "Center the text column, leaving line numbers and indentation out of it."
    (when (derived-mode-p 'markdown-modern-mode)
      (setq-local visual-fill-column-center-text t
                  visual-fill-column-fringes-outside-margins nil
                  visual-fill-column-width markdown-modern-text-width
                  visual-fill-column-extra-text-width
                  (cons (+ markdown-modern-left-margin
                           (if display-line-numbers
                               (+ 2 (line-number-display-width))
                             0))
                        0))
      (if visual-fill-column-mode
          (visual-fill-column-adjust)
        (visual-fill-column-mode))))

  (add-hook 'markdown-modern-mode-hook #'bk/markdown-modern-center-h)
  ;; Runs after `+word-wrap-adapt-to-line-numbers-h', which makes room for the
  ;; line numbers on the right, pushing the text off center.
  (add-hook! '(visual-fill-column-mode-hook display-line-numbers-mode-hook)
             :depth 90 #'bk/markdown-modern-center-h))


(defun bk/evil-join-reverse ()
  "Join current line with previous line, placing previous line after current."
  (interactive)
  (when (> (line-number-at-pos) 1)
    (let ((prev-line (save-excursion
                       (forward-line -1)
                       (string-trim (thing-at-point 'line t)))))
      (save-excursion
        (forward-line -1)
        (delete-region (line-beginning-position) (1+ (line-end-position))))
      (end-of-line)
      (insert " " prev-line))))

(map! :n "K" #'bk/evil-join-reverse)

(map! "M-<up>"   #'move-text-up
      "M-<down>" #'move-text-down)


(after! dired
  (setq dired-kill-when-opening-new-dired-buffer t))

;; `diff-hl-dired-mode' marks only the rows of the listing, but asks git for every
;; untracked file at any depth, and processing that list blocks Emacs. The home
;; directory is a repo with tens of thousands of them.
(after! diff-hl-dired
  (defadvice! bk/diff-hl-dired-collapse-untracked-a (args)
    "Have git list a wholly untracked directory as one entry for diff-hl-dired."
    :filter-args #'vc-git-command
    (pcase args
      (`(,(and (pred bufferp)
               (app buffer-name (pred (string-prefix-p " *diff-hl-dired*"))))
         ,_ ,_ "ls-files" "-z" "-o" "--exclude-standard" "--")
       (append (butlast args) '("--directory" "--no-empty-directory" "--")))
      (_ args))))


(use-package! rainbow-identifiers
  :custom  (rainbow-identifiers-choose-face-function 'rainbow-identifiers-cie-l*a*b*-choose-face)
  :hook prog-mode)

(use-package! dimmer
  :hook (doom-first-input . dimmer-mode))

(use-package! evil-extra-operator
  :bind
  (:map evil-normal-state-map
   ("gl" . evil-operator-clone)
   :map evil-visual-state-map
   ("gl" . evil-operator-clone)))

(use-package! evil-matchit
  :hook (doom-first-input . global-evil-matchit-mode))

(use-package! evil-replace-with-register
  :bind
  (:map evil-normal-state-map
   ("gr" . evil-replace-with-register)
   :map evil-visual-state-map
   ("gr" . evil-replace-with-register)))

(after! emacs-everywhere
  ;; `emacs-everywhere-finish' aborts, without copying or pasting, when the
  ;; text is the same as when the buffer opened. Forgetting that text makes it
  ;; go through regardless.
  (defun bk/emacs-everywhere-finish-and-paste ()
    "Finish and paste the buffer's text, even if it was not edited."
    (interactive)
    (setq emacs-everywhere--contents nil)
    (emacs-everywhere-finish))

  (map! :map emacs-everywhere-mode-map
        "C-c C-c" #'bk/emacs-everywhere-finish-and-paste)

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
          (top . 0.4))))

(after! doom-modeline
  (setq doom-modeline-buffer-file-name-style 'truncate-with-project)
  (setq doom-modeline-height 36)
  (setq doom-modeline-hud t)
  (setq doom-modeline-percent-position nil)
  (setq doom-modeline-hud-min-height 1))

(after! lsp-mode
  (setq lsp-auto-guess-root t)
  (setq lsp-disabled-clients '(semgrep-ls rubocop-ls)))

;; The CSS language server doesn't advertise formatting to lsp-mode, so the
;; format module's `lsp' formatter would silently do nothing on save. Setting
;; `+format-with' first keeps `+lsp' from switching to it. scss-mode and
;; less-css-mode run `css-mode-hook' too, hence the generic `prettier', which
;; picks its parser from the file name.
(setq-hook! '(css-mode-hook css-ts-mode-hook) +format-with 'prettier)

;; The remark language server rewrites `-' bullets to `*' and, lacking GFM
;; support, escapes the brackets of task list checkboxes.
(setq-hook! '(markdown-mode-hook markdown-ts-mode-hook markdown-modern-mode-hook)
  +format-with 'prettier-markdown)

(use-package! evil-textobj-line
  :after-call doom-first-input-hook)

;; Enabling the global mode visits every buffer in turn, and by default waits for
;; direnv in the first one that has an environment. A buffer killed during that
;; wait makes the rest of the loop fail. Buffers visited without waiting get their
;; environment when direnv finishes.
(after! envrc
  (defadvice! bk/envrc-global-mode-without-waiting-a (fn &rest args)
    "Enable `envrc-global-mode' without blocking on direnv."
    :around #'envrc-global-mode
    (dlet ((envrc-async t))
      (apply fn args))))

(use-package! dirvish
  :hook (doom-first-input . dirvish-peek-mode)
  :custom
  (dirvish-quick-access-entries
   '(("d" "~/Downloads/"                "Downloads")
     ("c" "~/code/"                     "Code")
     ("t" "~/templates/"                "Templates")))
  ;; Longer than the pause before a held key repeats, so that scrolling through a
  ;; listing previews only the entry it stops on.
  (dirvish-input-debounce 0.3)
  :config
  (setq dirvish-default-layout
        (if (> (frame-pixel-width) (frame-pixel-height))
            '(1 0.08 0.618)   ; landscape
          '(3 0.15 0)))       ; portrait

  ;; Dirvish visits a directory with `find-alternate-file' when
  ;; `dired-kill-when-opening-new-dired-buffer' is set, then kills the listing it
  ;; came from without checking that it isn't the one just opened.
  (defadvice! bk/dirvish-keep-reopened-listing-a (args)
    "Keep the current listing when the entry to find is its own directory."
    :filter-args #'dirvish--find-entry
    (pcase-let ((`(,find-fn ,entry) args))
      (if (and (eq find-fn 'find-alternate-file)
               (derived-mode-p 'dired-mode)
               (equal (file-name-as-directory (expand-file-name entry))
                      (expand-file-name default-directory)))
          (list 'find-file entry)
        args))))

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
  (add-hook 'after-save-hook #'magit-after-save-refresh-status)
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

(after! vertico-posframe
  (load! "vertico-posframe-custom")
  (vertico-posframe-portrait-setup))
