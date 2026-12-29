;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here and run 'doom sync'
;; on the command line, then restart Emacs for the changes to take effect -- or
;; use 'M-x doom/reload'.


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
;(package! some-package)

(package! blamer)

(package! code-review)

(package! copilot
  :recipe (:host github :repo "zerolfx/copilot.el" :files ("*.el" "dist")))

(package! focus)

(package! justl)
(package! just-mode)

(package! nickel-mode)

(package! org-jira)

;; Desktop notifications (also a slack dependency; explicit for use-package! config).
(package! alert)
(package! slack)

;; mkdir -p ~/.doom.d/lisp/ob-ledger/
;; wget -O ~/.doom.d/lisp/ob-ledger/ob-ledger.el https://raw.githubusercontent.com/overtone/emacs-live/master/packs/stable/org-pack/lib/org-mode/lisp/ob-ledger.el
;; c.f. https://github.com/doomemacs/doomemacs/issues/6457
;; (package! ob-ledger :recipe (:local-repo "lisp/ob-ledger"))

(package! plantuml-mode)

(package! restclient)

(package! scad-mode)

(package! writeroom-mode)

(package! gptel :recipe (:nonrecursive t))

;; To install a package directly from a remote git repo, you must specify a
;; `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
;(package! another-package
;  :recipe (:host github :repo "username/repo"))
(package! discover-my-major
 :recipe (:host github :repo "jguenther/discover-my-major"))

(package! zetteldeft
 :recipe (:host github :repo "EFLS/zetteldeft"))

;; code assistants which build on top of gptel
;; (package! elysium)
;; (package! evedel)
(package! gptel-aibo)
(package! gptel-agent)
(package! ragmacs
  :recipe (:host github :repo "positron-solutions/ragmacs"))

(package! pilish
  :recipe (:host github :repo "dnouri/pilish"))

(package! agent-shell)

(package! assistant-inbox
  :recipe (:host github :repo "rgoulter/assistant-inbox"
           :files ("assistant-inbox.el" "assistant-inbox-lint.el")))

;; agent-shell companions
(package! agent-shell-dashboard
  :recipe (:host github :repo "wandersoncferreira/agent-shell-dashboard"))
(package! agent-shell-manager
  :recipe (:host github :repo "jethrokuan/agent-shell-manager"))
(package! agent-shell-attention
  :recipe (:host github :repo "ultronozm/agent-shell-attention.el"))
(package! agent-shell-org-transcript
  :recipe (:host github :repo "lllShamanlll/agent-shell-org-transcript"))
(package! agent-shell-macext
  :recipe (:host github :repo "cxa/agent-shell-macext"))
(package! agent-shell-pet
  :recipe (:host github :repo "lgmoneda/agent-shell-pet"
           :files ("*.el" "pets" "renderers")))
;; Floating HUD (needs xwidget + a local wasm-pack build of the UI).
;; After doom sync, in the straight *repos* checkout:
;;   git submodule update --init --recursive
;;   (cd ui && wasm-pack build --target web --release)
;; Config adds repos/.../lisp to load-path so ../ui and ../emacs-egui resolve.
(package! workspace-hud
  :recipe (:host github
           :repo "nohzafk/emacs-workspace-hud"
           :files ("lisp/*.el" "emacs-egui/lisp/*.el" "ui")
           :pre-build ("git" "submodule" "update" "--init" "--recursive")))
(package! agent-shell-hud
  :recipe (:host github :repo "nohzafk/agent-shell-hud"))

(package! auto-dark)

(package! whisper
  :recipe (:host github :repo "natrys/whisper.el"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
;(package! this-package
;  :recipe (:host github :repo "username/repo"
;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, you can do so here
;; with the `:disable' property:
;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
;(package! builtin-package :recipe (:nonrecursive t))
;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
;(package! builtin-package :recipe (:branch "develop"))

;; Use `:pin' to specify a particular commit to install.
;(package! builtin-package :pin "1a2b3c4d5e")


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
;(unpin! pinned-package)
;; ...or multiple packages
;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
;(unpin! t)
