(in-package :lem-templates)

(defvar *here* (asdf:system-relative-pathname "lem-templates" "templates/"))

(defvar *directories* (list :user *here*)
  "Folders with templates; the first one wins and is where new ones go.
:user is templates/ inside the folder of init.lisp.  Each has a folder for a mode
(python-mode, or `all'), and each file there is one template.")

(defstruct template key name body file mode)

(defvar *cache* nil "Templates of each mode, with the date of its folders.")

(defun directories ()
  (loop :for directory :in *directories*
        :collect (uiop:ensure-directory-pathname
                  (if (eq directory :user) (merge-pathnames "templates/" (lem-home)) directory))))

(defun mode-folders (&optional (buffer (current-buffer)))
  "Names of the folders that apply to BUFFER."
  (let ((mode (string-downcase (buffer-major-mode buffer))))
    (remove-duplicates (list mode (if (uiop:string-suffix-p mode "-mode")
                                      (subseq mode 0 (- (length mode) 5))
                                      (concatenate 'string mode "-mode"))
                             ;; names of Emacs for the same thing
                             (cdr (assoc mode '(("posix-shell-mode" . "sh-mode") ("lisp-mode" . "common-lisp-mode"))
                                         :test #'string=))
                             "all" "fundamental-mode")
                       :test #'equal :from-end t)))

(defun files-in (folder)
  (when (uiop:directory-exists-p folder)
    (remove-if (lambda (file) (char= #\. (char (file-namestring file) 0))) (uiop:directory-files folder))))

(defun read-template (file mode)
  (destructuring-bind (&key name key body) (parse-file-text (uiop:read-file-string file :external-format :utf-8))
    (let ((base (string-right-trim "." (file-namestring file))))
      (make-template :key (or key base) :name (or name key base) :body body :file file :mode mode))))

(defun read-folder (folder mode)
  (let* ((stamp (ignore-errors (list (file-write-date folder)
                                     (reduce #'max (files-in folder) :key (lambda (f) (or (ignore-errors (file-write-date f)) 0))
                                                                     :initial-value 0))))
         (cached (assoc (namestring folder) *cache* :test #'string=)))
    (cond ((null stamp) '())
          ((and cached (equal stamp (second cached))) (third cached))
          (t (let ((templates (loop :for file :in (files-in folder)
                                    :for template := (ignore-errors (read-template file mode))
                                    :when template :collect template)))
               (setf *cache* (cons (list (namestring folder) stamp templates) (remove cached *cache*)))
               templates)))))

(defun templates (&optional (buffer (current-buffer)))
  "The templates for BUFFER; one of yours hides one of the package with the same key."
  (let ((found '()))
    (dolist (folder (remove nil (mode-folders buffer)))
      (dolist (directory (directories))
        (dolist (template (read-folder (merge-pathnames (concatenate 'string folder "/") directory) folder))
          (pushnew template found :key #'template-key :test #'string=))))
    (sort found #'string< :key #'template-key)))

(defun find-template (key &optional (buffer (current-buffer)))
  (find key (templates buffer) :key #'template-key :test #'string=))
