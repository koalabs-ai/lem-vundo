;; Example for init.lisp
(in-package :lem-user)
(asdf:load-asd #p"/path/to/lem-vundo/lem-vundo.asd")
(asdf:load-system "lem-vundo")

(define-key *global-keymap* "C-x u" 'lem-vundo:vundo)
