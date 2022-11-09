;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el
;; (package! evil-textobj-line
;;   :pin "9eaf9a5485c2b5c05e16552b34632ca520cd681d")
(package! mathpix.el
  :recipe (:host github :repo "jethrokuan/mathpix.el")
  :pin "1ce2d4aa7708271cf60ec929688c1ce420c3fc86")

(package! simple-httpd
  :pin "22ce66ea43e0eadb9ec1d691a35d9695fc29cee6")
(package! websocket
  :pin "82b370602fa0158670b1c6c769f223159affce9b")
(package! org-roam-ui
  :recipe (:host github :repo "org-roam/org-roam-ui" :files ("*.el" "out"))
  :pin "5ac74960231db0bf7783c2ba7a19a60f582e91ab")

(package! solaire-mode :disable t)

;; prefer builtin flymake with eglot
(if (modulep! :tools lsp +eglot)
    (package! flymake :built-in t))


;; existing packages that I don't want/need pinned
(if (modulep! :tools lsp +eglot)
    (unpin! eglot)
  (unpin! lsp-mode lsp-ui))


(unpin! doom-themes org-roam)
