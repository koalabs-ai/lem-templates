(defpackage :lem-templates/tests
  (:use :cl :rove :lem-templates)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-templates/tests)

;; messages on screen start a timer, and the fake screen has no timer service
(defclass quiet-timers (lem/common/timer:timer-manager) ())
(defmethod lem/common/timer:send-timer-notification ((manager quiet-timers) continue)
  (declare (ignore continue)))

(defmacro with-text ((buffer text) &body body)
  "Run BODY in a new buffer with TEXT; a | in it is where the cursor goes."
  `(lem/common/timer:with-timer-manager (make-instance 'quiet-timers)
     (with-fake-interface ()
       (setf (lem:current-buffer) (lem:window-buffer (lem:current-window)))
       (let ((,buffer (lem:make-buffer (symbol-name (gensym "TEST")))) (text ,text))
         (declare (ignorable ,buffer))
         (lem:switch-to-buffer ,buffer)
         (lem:insert-string (lem:current-point) (remove #\| text :count 1))
         (lem:move-to-position (lem:current-point) (1+ (or (position #\| text) (length text))))
         ,@body))))

(defun content (buffer)
  (lem:points-to-string (lem:buffer-start-point buffer) (lem:buffer-end-point buffer)))

(defun key (name) (first (lem-core::parse-keyspec name)))

(defun typing (command &rest keys)
  "Run COMMAND as if KEYS were typed after it."
  (let ((lem-core::*unread-keys* (mapcar #'key keys)))
    (handler-case (funcall command) (lem:editor-abort () :cancelled))))

(defun command (name &rest arguments)
  "Run a command with the hooks of the editor."
  (declare (ignore arguments))
  (lem:call-command name nil))

(defun letters (string)
  (loop :for char :across string
        :do (let ((lem-core::*this-command-keys* (list (lem:make-key :sym (string char)))))
              (lem-core::set-last-read-key-sequence (list (lem:make-key :sym (string char))))
              (lem:call-command 'lem:self-insert 1))))

(deftest reading
  (ok (equal '("def " (1 "name") "(): " (0 nil)) (lem-templates::parse "def ${1:name}(): $0")))
  (ok (equal '("costs $5") (lem-templates::parse "costs \\$5")))
  (ok (equal '("{{unknown}} {x}") (lem-templates::parse "{{unknown}} {x}")))
  (ok (equal '("a b c") (lem-templates::parse "a {{selection}} c" :selection "b")))
  (ok (equal '("$" "x") (list (first (lem-templates::parse "$")) (first (lem-templates::parse "x")))))
  (ok (equal '((1 "")) (lem-templates::parse "${1:$$(upcase yas-text)}")))
  (let ((file (lem-templates::parse-file-text (format nil "# -*- mode: snippet -*-~%# name: A name~%# key: kk~%# --~%body $1~%"))))
    (ok (equal '("A name" "kk" "body $1") (list (getf file :name) (getf file :key) (getf file :body)))))
  (ok (equal "only text" (getf (lem-templates::parse-file-text "only text") :body))))

(deftest filling-in
  (with-text (buffer "  |")
    (insert-template (format nil "for ${1:item} in ${2:list}:~%  print($1)$0"))
    (ok (equal (format nil "  for item in list:~%    print(item)") (content buffer)))
    (letters "row")
    (testing "the first letter replaces the suggestion, and its copy follows"
      (ok (equal (format nil "  for row in list:~%    print(row)") (content buffer))))
    (command 'lem-templates::template-next-field)
    (letters "rows")
    (ok (equal (format nil "  for row in rows:~%    print(row)") (content buffer)))
    (command 'lem-templates::template-next-field)
    (testing "the last place ends it"
      (ok (null lem-templates::*filling*))
      (ok (= (1+ (length (content buffer))) (lem:position-at-point (lem:current-point)))))))

(deftest next-to-each-other
  (with-text (buffer "|")
    (insert-template "${1:a}${2:b}$0")
    (letters "xx") (command 'lem-templates::template-next-field) (letters "yy")
    (ok (equal "xxyy" (content buffer)))))

(deftest leaving
  (with-text (buffer "|")
    (insert-template "${1:one} ${2:two}")
    (lem:move-to-position (lem:current-point) 8)
    (lem-templates::after-command)
    (ok (null lem-templates::*filling*))
    (ok (equal "one two" (content buffer)))))

(deftest words-that-expand
  (with-text (buffer "x date|")
    (ok (equal "date" (lem-templates::template-key (lem-templates::key-before-point))))
    (ok (lem-templates::expand-before-point))
    (ok (= 12 (length (content buffer)))))
  (with-text (buffer "update|")
    (ok (null (lem-templates::key-before-point)))))

(deftest choosing-from-the-list
  ;; with a language: the prompt is another buffer and has only the templates for every file
  (with-text (buffer "|")
    (lem:change-buffer-mode buffer 'lem-python-mode:python-mode)
    (typing 'template-insert "c" "l" "a" "s" "s" "Return" "Return")
    (ok (search "class Name" (content buffer)))))

(deftest all-the-files-are-good
  (ok (< 20 (loop :for folder :in (uiop:subdirectories lem-templates::*here*)
                  :sum (loop :for file :in (lem-templates::files-in folder)
                             :for template := (lem-templates::read-template file "x")
                             :count (and (lem-templates::parse (lem-templates::template-body template))
                                         (string/= "" (lem-templates::template-key template))))))))
