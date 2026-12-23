(in-package #:kons-9)

;;;; MOTHFORM: saving and opening scenes =======================================
;;;;
;;;; A scene is a small text file with one shape per line, for example
;;;;   (ring :thickness 1.05 :turn 40 :at (0 0 0))
;;;; Files are only read, never run as code, so opening one is always safe.

(defvar *scene-file* nil)      ;where the scene was last saved or opened
(defvar *saved-text* nil)      ;what the scene looked like then
(defvar *note* nil)            ;short message on the table: (text . time to hide it)
(defvar *ask* nil)             ;question on the table: (text (button-text function) ...)
(defvar *file-answer* nil)     ;function to call on the next frame, set by the file window
(defvar *choosing-file?* nil)

(defun note (text &rest args)
  (setf *note* (cons (apply #'format nil text args)
                     (+ (get-internal-real-time) (* 4 internal-time-units-per-second)))))

(defun ask (text &rest buttons) (setf *ask* (cons text buttons)))

;;;; scene <-> text ------------------------------------------------------------

(defun scene-text ()
  (format nil "~{~a~%~}"
          (loop for s in (children-as-list (shape-root (table-scene)))
                when (typep s 'specimen) collect (specimen-code s))))

(defun unsaved-changes? ()
  (let ((text (scene-text)))
    (and (string/= text (or *saved-text* ""))
         ;; an empty page that was never saved is nothing to lose
         (or *scene-file* (string/= text "")))))

(defun read-number (value what)
  (if (and (realp value) (< (abs value) 10000))
      value
      (error "~(~a~) should be a number, not ~s" what value)))

(defun form-specimen (form)
  "The specimen described by FORM, or an error that explains what is wrong with it."
  (let ((kind (and (consp form) (symbolp (first form))
                   (find (symbol-name (first form)) (mapcar #'first *kinds*) :test #'string=)))
        (settings '()) (at '(0 0 0)) (turn 0) (group nil) (color (first *swatches*)))
    (flet ((three-numbers (value key)
             (unless (and (consp value) (ignore-errors (= 3 (list-length value))))
               (error "~(~s~) needs three numbers" key))
             (mapcar (lambda (v) (read-number v key)) value)))
      (unless kind (error "there is no shape called ~s" (if (consp form) (first form) form)))
      (unless (and (ignore-errors (list-length form)) (oddp (length form)))
        (error "a ~(~a~) has a setting without a value" kind))
      (loop for (key value) on (rest form) by #'cddr
            for setting = (find key (kind-settings kind) :key #'first)
            do (cond ((eq key :at)
                      (setf at (three-numbers value :at)))
                     ((eq key :group)
                      (unless (typep value '(integer 1 1000000)) (error "strange group ~s" value))
                      (setf group value))
                     ((eq key :turn)      ;one number, or three
                      (setf turn (if (listp value) (three-numbers value :turn) (read-number value :turn))))
                     ((eq key :color)
                      (unless (typep value '(integer 0 #xffffff)) (error "strange color ~s" value))
                      (setf color value))
                     (setting
                      (read-number value key)
                      (setf (getf settings key)
                            (cond ((eq key :smoothness)
                                   (clamp (round value) (third setting) (fourth setting)))
                                  ;; sizes of zero or less cannot be drawn
                                  ((plusp (third setting)) (max value 0.01))
                                  (t value))))
                     (t (error "a ~(~a~) has no setting ~(~s~). It knows ~(~{~s~^ ~}~)" kind key
                               (append (mapcar #'first (kind-settings kind)) '(:at :turn :color))))))
      (let ((s (make-specimen kind settings color)))
        (setf (group s) group)
        (rotate-to s (turn-point turn))
        (translate-to s (apply #'p! at))))))

(defun read-scene-file (path)
  "All the specimens in a scene file."
  (with-open-file (in path :external-format :utf-8)
    (when (> (file-length in) 5000000) (error "the file is too big"))
    (let ((*read-eval* nil)
          (*read-default-float-format* 'single-float)
          (*package* (find-package :kons-9))
          (end (list nil)))
      (loop for form = (read in nil end)
            until (eq form end) collect (form-specimen form)))))

;;;; save and open -------------------------------------------------------------

(defun write-scene-file (path)
  "Returns true if the scene was saved."
  (handler-case
      (let ((text (scene-text))
            (others (count-if-not (lambda (s) (typep s 'specimen))
                                  (children-as-list (shape-root (table-scene)))))
            (draft (make-pathname :type "moth-part" :defaults path)))
        ;; write next to it first, so a failure never ruins the old file
        (with-open-file (out draft :direction :output :if-exists :supersede
                                   :external-format :utf-8)
          (format out ";;; MOTHFORM scene~%~a" text))
        (rename-file draft path)
        (setf *scene-file* path *saved-text* text)
        (if (plusp others)
            (note "Saved, but without ~d shape~:p from the old menus" others)
            (note "Saved ~a" (file-namestring path)))
        t)
    (error (e) (note "Could not save") (format t "~&Could not save ~a: ~a~%" path e) nil)))

(defun open-scene-file (path)
  "Returns true if the scene was opened. If not, the table stays as it was."
  (handler-case
      (let ((specimens (read-scene-file path)))
        (select-only nil)
        (clear-scene (table-scene))
        (dolist (s specimens) (add-shape (table-scene) s))
        (setf *undo* '() *redo* '()
              *scene-file* (pathname path) *saved-text* (scene-text))
        (note "Opened ~a" (file-namestring path))
        t)
    (error (e) (note "Could not open that file")
      (format t "~&Could not open ~a: ~a~%" path e) nil)))

(defun documents-folder ()
  "The user's documents folder, which has another name in other languages."
  (let* ((home (user-homedir-pathname))
         (start "XDG_DOCUMENTS_DIR=\"$HOME/")
         (line (ignore-errors
                (find-if (lambda (line) (uiop:string-prefix-p start line))
                         (uiop:read-file-lines (merge-pathnames ".config/user-dirs.dirs" home)))))
         (name (when line (string-trim "/" (subseq line (length start) (position #\" line :from-end t))))))
    (merge-pathnames (uiop:parse-native-namestring
                      (format nil "~a/" (if (member name '(nil "") :test #'equal) "Documents" name)))
                     home)))

(defun scenes-folder ()
  (ensure-directories-exist (merge-pathnames "MOTHFORM/" (documents-folder))))

(defun suggested-path (saving? type)
  (cond ((and *scene-file* (equal type "moth")) *scene-file*)
        (*scene-file* (make-pathname :type type :defaults *scene-file*))
        (saving? (merge-pathnames (make-pathname :name "my-scene" :type type) (scenes-folder)))
        (t (scenes-folder))))

(defun run-file-window (saving? type description)
  "Show the desktop's own file window. Returns the chosen path as text, or NIL."
  (let* ((start (uiop:native-namestring (suggested-path saving? type)))
         (title (cond ((not saving?) "Open scene") ((equal type "moth") "Save scene") (t "Export")))
         (command (if (probe-file "/usr/bin/kdialog")
                      (list "kdialog" "--title" title
                            (if saving? "--getsavefilename" "--getopenfilename")
                            start description)
                      (append (list "zenity" "--file-selection" "--title" title "--filename" start
                                    "--file-filter" (format nil "~a | *.~a" description type))
                              (when saving? (list "--save" "--confirm-overwrite")))))
         (answer (string-trim '(#\Newline #\Return)
                              (uiop:run-program command :ignore-error-status t :output :string))))
    (if (string= answer "") nil answer)))

(defun choose-file (saving? then &optional (type "moth") (description "MOTHFORM scenes (*.moth)"))
  "Ask for a file without freezing the table, then call THEN with its path."
  (unless *choosing-file?*
    (setf *choosing-file?* t)
    (sb-thread:make-thread
     (lambda ()
       (unwind-protect
            (handler-case
                (let ((answer (run-file-window saving? type description)))
                  (when answer
                    (setf *file-answer*
                          (lambda () (funcall then (uiop:parse-native-namestring answer))))))
              (error (e) (note "Could not show the file window")
                (format t "~&File window: ~a~%" e)))
         (setf *choosing-file?* nil)))
     :name "file window")))

(defun with-file-type (path type then)
  "Call THEN with PATH, adding the ending TYPE if it is missing."
  (if (equal (pathname-type path) type)
      (funcall then path)               ;the file window already asked about replacing
      (let ((path (uiop:parse-native-namestring
                   (concatenate 'string (uiop:native-namestring path) "." type))))
        (if (probe-file path)
            (ask (format nil "Replace ~a?" (file-namestring path))
                 (list "Replace" (lambda () (funcall then path)))
                 (list "Cancel" (constantly nil)))
            (funcall then path)))))

(defun save-as (&optional (then (constantly nil)))
  (choose-file t (lambda (path)
                   (with-file-type path "moth"
                     (lambda (path) (when (write-scene-file path) (funcall then)))))))

(defun save-scene (&optional (then (constantly nil)))
  (if *scene-file*
      (when (write-scene-file *scene-file*) (funcall then))
      (save-as then)))

(defun when-safe (then)
  "Call THEN, but first make sure that no work is lost."
  (cond ((not (unsaved-changes?)) (funcall then))
        ;; A page that never got a name: do not bother with questions, just keep it.
        ;; It is offered again as "Last time" on an empty page.
        ((and (null *scene-file*) (keep-page)) (funcall then))
        (t (ask "Save your changes first?"
                (list "Save" (lambda () (save-scene then)))
                (list "Don't save" then)
                (list "Cancel" (constantly nil))))))

(defun open-scene ()
  (when-safe (lambda () (choose-file nil #'open-scene-file))))

;;;; closing the window --------------------------------------------------------

(defun really-close? ()
  "Called when the window is asked to close. False keeps it open to ask about saving."
  (or *closing?*
      (not (unsaved-changes?))
      (progn
        (glfw:set-window-should-close glfw:*window* nil)
        (setf *table-on?* t)
        (when-safe (lambda ()
                     (setf *closing?* t)
                     (glfw:set-window-should-close)))
        nil)))
