(in-package :lem-templates)

(define-attribute field-attribute (t :underline t))

(defstruct field number start end)      ; two points that hold its text
(defstruct filling buffer fields order mirrors index overlays fresh)

(defvar *filling* nil "The template whose fields are being filled in.")

(define-minor-mode template-fields-mode
    (:name "Template" :keymap *template-fields-keymap* :hide-from-modeline t))

(defun field-text (field) (points-to-string (field-start field) (field-end field)))

(defun grow-only (field)
  "What is inserted from now on belongs to FIELD, also when another one touches it."
  (when *filling*
    (let ((after nil))
      (dolist (other (filling-fields *filling*))
        (flet ((kind (point moves) (setf (slot-value point 'lem/buffer/internal::kind) (if moves :left-inserting :right-inserting))))
          (cond ((eq other field) (kind (field-start field) nil) (kind (field-end field) t) (setf after t))
                (t (kind (field-start other) after) (kind (field-end other) after))))))))

(defun set-field-text (field text)
  (unless (string= text (field-text field))
    (grow-only field)
    (delete-between-points (field-start field) (field-end field))
    (insert-string (field-end field) text)
    (grow-only (current-field))))

(defun indent-lines (parts indentation)
  "PARTS with INDENTATION after each new line."
  (flet ((indent (string)
           (with-output-to-string (out)
             (loop :for char :across string
                   :do (write-char char out)
                       (when (char= char #\Newline) (write-string indentation out))))))
    (loop :for part :in parts
          :collect (if (stringp part) (indent part) (list (first part) (and (second part) (indent (second part))))))))

(defun line-indentation (point)
  (with-point ((start point) (end point))
    (line-start start)
    (move-point end start)
    (skip-whitespace-forward end t)
    (when (point< point end) (move-point end point))
    (points-to-string start end)))

(defun insert-template (body &key (selection ""))
  "Insert BODY at the cursor and go to its first field."
  (finish)
  (let* ((buffer (current-buffer)) (point (current-point))
         (parts (indent-lines (parse body :selection selection) (line-indentation point)))
         (defaults (make-hash-table)) (fields '()))
    (dolist (part parts)
      (when (and (consp part) (second part) (null (gethash (first part) defaults)))
        (setf (gethash (first part) defaults) (second part))))
    (dolist (part parts)
      (if (stringp part)
          (insert-string point part)
          (let ((start (copy-point point :right-inserting)))
            (insert-string point (or (gethash (first part) defaults) ""))
            (push (cons (make-field :number (first part) :start start :end (copy-point point :right-inserting))
                        (and (second part) t))
                  fields))))
    (setf fields (nreverse fields))
    (let ((order '()) (mirrors '()))
      (dolist (number (sort (remove-duplicates (mapcar (lambda (f) (field-number (car f))) fields))
                            #'< :key (lambda (n) (if (zerop n) most-positive-fixnum n))))
        (let* ((same (remove number fields :key (lambda (f) (field-number (car f))) :test-not #'=))
               (main (car (or (find-if #'cdr same) (first same)))))
          (push main order)
          (dolist (field same) (unless (eq (car field) main) (push (cons main (car field)) mirrors)))))
      (cond ((null order))
            ((and (null (rest order)) (string= "" (field-text (first order))) (null mirrors))
             (move-point point (field-start (first order)))
             (mapc (lambda (f) (forget-field (car f))) fields))
            (t (setf *filling* (make-filling :buffer buffer :index 0 :fields (mapcar #'car fields) :order (nreverse order) :mirrors mirrors))
               (enable-minor-mode 'template-fields-mode)
               (go-to-field 0))))))

(defun forget-field (field)
  (delete-point (field-start field)) (delete-point (field-end field)))

(defun current-field ()
  (nth (filling-index *filling*) (filling-order *filling*)))

(defun mark-field (field)
  (mapc #'delete-overlay (filling-overlays *filling*))
  (setf (filling-overlays *filling*)
        (unless (point= (field-start field) (field-end field))
          (list (make-overlay (field-start field) (field-end field) 'field-attribute)))))

(defun go-to-field (index)
  (let ((field (nth index (filling-order *filling*))))
    (setf (filling-index *filling*) index
          (filling-fresh *filling*) (string/= "" (field-text field)))
    (grow-only field)
    (move-point (current-point) (if (filling-fresh *filling*) (field-start field) (field-end field)))
    (mark-field field)
    (when (zerop (field-number field)) (finish))))

(defun finish ()
  "Stop filling in; the text stays."
  (when *filling*
    (let ((filling (shiftf *filling* nil)))
      (mapc #'delete-overlay (filling-overlays filling))
      (unless (deleted-buffer-p (filling-buffer filling))
        (mapc #'forget-field (filling-order filling))
        (loop :for (nil . field) :in (filling-mirrors filling) :do (forget-field field))
        (with-current-buffer (filling-buffer filling) (disable-minor-mode 'template-fields-mode))))))

(defun update-mirrors ()
  (loop :for (main . mirror) :in (filling-mirrors *filling*)
        :do (set-field-text mirror (field-text main))))

(define-command template-next-field () ()
  "Go to the next place to fill in."
  (when *filling*
    (update-mirrors)
    (let ((next (1+ (filling-index *filling*))))
      (if (< next (length (filling-order *filling*)))
          (go-to-field next)
          (progn (move-point (current-point) (field-end (current-field))) (finish))))))

(define-command template-previous-field () ()
  "Go back to the place before."
  (when (and *filling* (plusp (filling-index *filling*)))
    (update-mirrors)
    (go-to-field (1- (filling-index *filling*)))))

(define-command template-stop () ()
  "Leave the text as it is and stop filling in."
  (finish))

(define-key *template-fields-keymap* "Tab" 'template-next-field)
(define-key *template-fields-keymap* "Shift-Tab" 'template-previous-field)
(define-key *template-fields-keymap* "C-c C-c" 'template-stop)

(defun command-p (&rest names)
  (let ((command (this-command)))
    (and command (member (string-downcase (command-name command)) names :test #'string=))))

(defun before-command ()
  "The first letter replaces the text that the template suggested."
  (when (and *filling* (filling-fresh *filling*) (eq (current-buffer) (filling-buffer *filling*)))
    (unless (command-p "template-next-field" "template-previous-field")
      (setf (filling-fresh *filling*) nil)
      (when (command-p "self-insert" "delete-previous-char" "delete-next-char" "yank" "consult-yank-pop")
        (let ((field (current-field)))
          (cond ((command-p "delete-previous-char" "delete-next-char")
                 ;; leave one character for the command itself to delete
                 (let ((text (field-text field)))
                   (set-field-text field (subseq text 0 1))
                   (move-point (current-point)
                               (if (command-p "delete-previous-char") (field-end field) (field-start field)))))
                (t (set-field-text field "")
                   (move-point (current-point) (field-start field)))))))))

(defun after-command ()
  (when *filling*
    (cond ((deleted-buffer-p (filling-buffer *filling*)) (setf *filling* nil))
          ((not (eq (current-buffer) (filling-buffer *filling*))))
          ((let ((field (current-field)))
             (and (point<= (field-start field) (current-point)) (point<= (current-point) (field-end field))))
           (update-mirrors)
           (mark-field (current-field)))
          (t (update-mirrors) (finish)))))

(add-hook *pre-command-hook* 'before-command)
(add-hook *post-command-hook* 'after-command)
