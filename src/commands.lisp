(in-package :lem-templates)

(define-minor-mode templates-mode
    (:name "Templates" :keymap *templates-keymap* :global t :hide-from-modeline t))

(defun key-before-point ()
  "The template whose key is just before the cursor, and the length of the key."
  (with-point ((start (current-point)))
    (line-start start)
    (let* ((line (points-to-string start (current-point))) (best nil))
      (dolist (template (templates) best)
        (let* ((key (template-key template)) (from (- (length line) (length key))))
          (when (and (plusp (length key)) (>= from 0) (string= key line :start2 from)
                     (or (zerop from) (not (syntax-symbol-char-p (char line (1- from))))
                         (not (syntax-symbol-char-p (char key 0))))
                     (or (null best) (> (length key) (length (template-key best)))))
            (setf best template)))))))

(defun expand-before-point ()
  (unless (or (buffer-read-only-p (current-buffer)) (buffer-mark-p (current-buffer)))
    (let ((template (key-before-point)))
      (when template
        (delete-character (current-point) (- (length (template-key template))))
        (insert-template (template-body template))
        t))))

(defun call-usual-command (key)
  "Run what KEY does without this mode."
  (undefine-key *templates-keymap* key)
  (let ((command (unwind-protect (lem-core::lookup-keybind (lem-core::parse-keyspec key))
                   (define-key *templates-keymap* key 'template-tab))))
    (if (and command (symbolp command) (not (eq command 'template-tab)))
        (call-command command (universal-argument-of-this-command))
        (insert-character (current-point) #\Tab))))

(define-command template-tab () ()
  "Expand the word before the cursor if it is a template; if not, do what Tab does here."
  (or (expand-before-point) (call-usual-command "Tab")))

(define-key *templates-keymap* "Tab" 'template-tab)

(defun first-line (text) (subseq text 0 (position #\Newline text)))

(defun choose-template (prompt)
  (let ((templates (templates)))
    (unless templates (editor-error "No templates for this kind of file"))
    (let ((key (prompt-for-string
                prompt
                :completion-function
                (lambda (input)
                  (loop :for template :in (if (string= "" input) templates
                                              (completion input templates
                                                          :key (lambda (template) (format nil "~A ~A" (template-key template) (template-name template)))))
                        :collect (lem/completion-mode:make-completion-item
                                  :label (template-key template)
                                  :detail (if (string= (template-name template) (template-key template))
                                              (first-line (template-body template))
                                              (template-name template)))))
                ;; the prompt is another buffer, with templates of its own: ask the list of this one
                :test-function (lambda (key) (find key templates :key #'template-key :test #'string=))
                :history-symbol 'lem-templates)))
      (find key templates :key #'template-key :test #'string=))))

(define-command template-insert () ()
  "Choose a template from a list.  The selected text goes where it says {{selection}}."
  (let ((buffer (current-buffer)) (selection "") (template (choose-template "Template: ")))
    (when (buffer-mark-p buffer)
      (setf selection (points-to-string (region-beginning buffer) (region-end buffer)))
      (delete-between-points (region-beginning buffer) (region-end buffer)))
    (insert-template (template-body template) :selection selection)))

(define-command template-new (key) ((prompt-for-string "Word for the new template: "))
  "Make a template with the selected text and open its file."
  (let* ((buffer (current-buffer))
         (text (if (buffer-mark-p buffer) (points-to-string (region-beginning buffer) (region-end buffer)) "$0"))
         (key (string-trim " " key))
         (file (merge-pathnames (format nil "~(~A~)/~A" (buffer-major-mode buffer) key) (first (directories)))))
    (when (or (string= "" key) (find #\/ key)) (editor-error "The word cannot be empty or have a /"))
    (ensure-directories-exist file)
    (if (uiop:file-exists-p file)
        (message "There was already a template with this word")
        (with-open-file (out file :direction :output :external-format :utf-8)
          ;; a $ in the text is only a $
          (format out "# name: ~A~%# key: ~:*~A~%# --~%~A~%" key
                  (if (string= text "$0") text (ppcre:regex-replace-all "([$\\\\])" text "\\\\\\1")))))
    (find-file file)
    (message "Write ${1:text} where something changes, and $0 where the cursor ends")))

(define-command template-edit () ()
  "Open the file of a template."
  (find-file (template-file (choose-template "Edit template: "))))

(define-command template-reload () ()
  "Read all the files again."
  (setf *cache* nil)
  (message "~D templates for this file" (length (templates))))
