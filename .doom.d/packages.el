;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here and run 'doom sync'
;; on the command line, then restart Emacs for the changes to take effect -- or
;; use 'M-x doom/reload'.


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
(package! rainbow-identifiers)
(package! kdl-mode)
(package! dimmer)
(package! evil-replace-with-register)
(package! evil-extra-operator)
(package! evil-surround)
(package! evil-matchit)
(package! evil-textobj-line)
;; (package! mini-frame)
(package! jsonnet-mode)
(package! jq-mode)
(package! protobuf-mode)
(package! mermaid-mode)
;; (package! topspace)
(package! flycheck-vale)
;; (package! magit-filenotify)
(package! move-text)
(package! valign)
(package! typst-ts-mode)

;; To install a package directly from a remote git repo, you must specify a
;; `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
;; (package! another-package
;;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
;; (package! this-package
;;  :recipe (:host github :repo "username/repo"
;;           :files ("some-file.el" "src/lisp/*.el")))

(package! golden
  :recipe (:type git :repo "https://git.sr.ht/~wklew/golden"))

(package! monet
  :recipe (:type git :repo "https://github.com/stevemolitor/monet"))

(package! claude-code
  :recipe (:type git :host github :repo "stevemolitor/claude-code.el" :branch "main" :depth 1
           :files ("*.el" (:exclude "images/*"))))

(package! yuescript
  :recipe (:type git :repo "https://github.com/bkudria/yuescript-mode"))

(package! auto-dark)

(package! allium-mode
  :recipe (:host github :repo "juxt/allium-mode"))

(package! gptel-magit
  :recipe (:host github :repo "ragnard/gptel-magit"))

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
;; (package! builtin-package :recipe (:nonrecursive t))
;; (package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
;; (package! builtin-package :recipe (:branch "develop"))

;; Use `:pin' to specify a particular commit to install.
;; (package! builtin-package :pin "1a2b3c4d5e")

;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
;; (unpin! pinned-package)
;; ...or multiple packages
;; (unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
;; (unpin! t)
