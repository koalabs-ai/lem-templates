(in-package :lem-templates)

;;; $1  ${1:name}  $0  \$  and {{date}}.  The files of yasnippet use the same signs.

(defvar *variables*
  (list (cons "date" (lambda () (format-time "~4,'0D-~2,'0D-~2,'0D" :year :month :day)))
        (cons "time" (lambda () (format-time "~2,'0D:~2,'0D" :hour :minute)))
        (cons "year" (lambda () (format-time "~D" :year)))
        (cons "file" (lambda () (let ((file (buffer-filename))) (if file (file-namestring file) (buffer-name)))))
        (cons "name" (lambda () (let ((file (buffer-filename))) (if file (pathname-name file) (buffer-name)))))
        (cons "user" (lambda () (or (uiop:getenv "USER") "")))
        (cons "uuid" (lambda () (string-downcase (random-uuid)))))
  "What {{NAME}} stands for: (NAME . FUNCTION).  {{selection}} is the text that was selected.")

(defun format-time (control &rest parts)
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (declare (ignore second))
    (apply #'format nil control
           (mapcar (lambda (part) (ecase part (:minute minute) (:hour hour) (:day day) (:month month) (:year year))) parts))))

(defun random-uuid ()
  (let ((state (make-random-state t)))
    (format nil "~8,'0X-~4,'0X-4~3,'0X-~4,'0X-~12,'0X" (random (expt 16 8) state) (random (expt 16 4) state)
            (random (expt 16 3) state) (+ #x8000 (random #x4000 state)) (random (expt 16 12) state))))

(defun variable-text (name selection)
  (if (string= name "selection")
      selection
      (let ((found (assoc name *variables* :test #'string=))) (and found (funcall (cdr found))))))

(defun parse (text &key (selection ""))
  "TEXT as a list of strings and fields (NUMBER DEFAULT); DEFAULT is NIL for a plain $1."
  (let ((parts '()) (out (make-string-output-stream)) (i 0) (end (length text)))
    (labels ((flush () (let ((s (get-output-stream-string out))) (when (string/= "" s) (push s parts))))
             (at (k) (and (< k end) (char text k)))
             (digits (k) (or (position-if-not #'digit-char-p text :start k) end))
             (closing (k)               ; the } that closes the { before K
               (let ((depth 0))
                 (loop :for j :from k :below end
                       :do (case (char text j)
                             (#\\ (incf j))
                             (#\{ (incf depth))
                             (#\} (if (zerop depth) (return j) (decf depth))))))))
      (loop :while (< i end)
            :do (let ((c (char text i)))
                  (cond ((and (char= c #\\) (find (at (1+ i)) "$\\`{}"))
                         (write-char (at (1+ i)) out) (incf i 2))
                        ((and (char= c #\$) (at (1+ i)) (digit-char-p (at (1+ i))))
                         (let ((to (digits (1+ i))))
                           (flush) (push (list (parse-integer text :start (1+ i) :end to) nil) parts) (setf i to)))
                        ((and (char= c #\$) (eql #\{ (at (1+ i))) (at (+ 2 i)) (digit-char-p (at (+ 2 i))))
                         (let* ((to (digits (+ 2 i))) (close (closing to)))
                           (cond ((null close) (write-char c out) (incf i))
                                 (t (flush)
                                    (push (list (parse-integer text :start (+ 2 i) :end to)
                                                (if (eql #\: (at to))
                                                    (let ((default (subseq text (1+ to) close)))
                                                      ;; ${1:$$(...)} is Emacs Lisp: only an empty field here
                                                      (if (and (plusp (length default)) (char= #\$ (char default 0))) ""
                                                          (format nil "~{~A~}" (remove-if-not #'stringp (parse default :selection selection)))))
                                                    nil))
                                          parts)
                                    (setf i (1+ close))))))
                        ((and (char= c #\{) (eql #\{ (at (1+ i))))
                         (let* ((close (search "}}" text :start2 i))
                                (value (and close (variable-text (string-trim " " (subseq text (+ 2 i) close)) selection))))
                           (cond (value (write-string value out) (setf i (+ 2 close)))
                                 (t (write-char c out) (incf i)))))
                        (t (write-char c out) (incf i)))))
      (flush))
    (nreverse parts)))

(defun parse-file-text (text)
  "Header and body of a template file, as a plist :name :key :body."
  (let* ((marker (or (and (uiop:string-prefix-p (format nil "# --~%") text) 0)
                     (let ((at (search (format nil "~%# --") text))) (and at (1+ at)))))
         (header (if marker (subseq text 0 marker) ""))
         (body (if marker
                   (let ((line (position #\Newline text :start marker))) (if line (subseq text (1+ line)) ""))
                   text)))
    (flet ((field (name)
             (loop :for line :in (uiop:split-string header :separator '(#\Newline))
                   :for prefix := (format nil "# ~A:" name)
                   :when (uiop:string-prefix-p prefix line)
                     :return (string-trim " " (subseq line (length prefix))))))
      ;; editors end a file with a newline; it is not part of the template
      (list :name (field "name") :key (field "key") :body (string-right-trim '(#\Newline) body)))))
