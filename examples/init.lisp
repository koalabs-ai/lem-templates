;; Example for init.lisp
(in-package :lem-user)
(asdf:load-asd #p"/path/to/lem-templates/lem-templates.asd")
(asdf:load-system "lem-templates")

(lem-templates:templates-mode t)
(define-key *global-keymap* "M-+" 'lem-templates:template-insert)
