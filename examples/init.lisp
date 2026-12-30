;; Example for init.lisp
(in-package :lem-user)
(asdf:load-asd #p"/path/to/lem-which-key/lem-which-key.asd")
(asdf:load-system "lem-which-key")

(lem-which-key:which-key-mode)
(setf lem-which-key:*delay* 0.5)      ; seconds before the list
(push '("C-x p" . "project") lem-which-key:*labels*) ; a name for a group
