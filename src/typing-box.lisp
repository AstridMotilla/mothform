(in-package #:kons-9)

;;;; MOTHFORM: the typing box ====================================================
;;;;
;;;; One line above the tray for writing Lisp while the program runs. It is hidden
;;;; until "Type code" or ENTER is pressed. What is typed here is run as a program,
;;;; unlike scene files, which are only read.

(defvar *typing?* nil)
(defvar *typed* "")
(defvar *cursor* 0)
(defvar *typed-before* '())    ;lines that worked, newest first
(defvar *looking-back* nil)    ;which of them UP has brought back
(defvar *answer-text* nil)     ;(text . failed?) shown above the line
(defparameter *longest-line* 2000)
(defparameter *patience* 4)    ;seconds before a line that never ends is stopped

(defun start-typing ()
  (setf *typing?* t *answer-text* nil))

(defun stop-typing () (setf *typing?* nil))

(defun set-typed (text)
  (setf *typed* text *cursor* (length text)))

(defun insert-typed (text)
  (let ((text (remove-if-not (lambda (c) (<= 32 (char-code c) 126)) ;what the font can show
                             (substitute-if #\Space (lambda (c) (find c '(#\Newline #\Tab))) text))))
    (when (<= (+ (length *typed*) (length text)) *longest-line*)
      (setf *typed* (concatenate 'string (subseq *typed* 0 *cursor*) text (subseq *typed* *cursor*)))
      (incf *cursor* (length text)))))

(defun erase-typed (from to)
  (when (<= 0 from to (length *typed*))
    (setf *typed* (concatenate 'string (subseq *typed* 0 from) (subseq *typed* to))
          *cursor* from)))

(defun look-back (step)
  (let ((i (+ (or *looking-back* -1) step)))
    (cond ((< i 0) (setf *looking-back* nil) (set-typed ""))
          ((< i (length *typed-before*))
           (setf *looking-back* i)
           (set-typed (elt *typed-before* i))))))

(defun typing-key (key)
  "Every key that is not a shortcut belongs to the line, so nothing on the paper gets deleted."
  (case key
    ((:enter :kp-enter) (run-typed))
    (:escape (stop-typing))
    (:backspace (erase-typed (1- *cursor*) *cursor*))
    (:delete (erase-typed *cursor* (1+ *cursor*)))
    (:left (setf *cursor* (max 0 (1- *cursor*))))
    (:right (setf *cursor* (min (length *typed*) (1+ *cursor*))))
    (:home (setf *cursor* 0))
    (:end (setf *cursor* (length *typed*)))
    (:up (look-back 1))
    (:down (look-back -1))))

(defun paste-typed ()
  (let ((text (ignore-errors (glfw:get-clipboard-string))))
    (when text (insert-typed text))))

;;;; running a line --------------------------------------------------------------

(defun quote-places (form)
  "Lets :at (0 1 0) be written without a quote, as in scene files."
  (if (or (atom form) (eq (first form) 'quote) (not (ignore-errors (list-length form))))
      form
      (loop for before = nil then item
            for item in form
            collect (if (and (member before '(:at :turn)) (consp item) (realp (first item)))
                        (list 'quote item)
                        (quote-places item)))))

(defun read-typed (text)
  "All the forms in TEXT."
  (with-input-from-string (in text)
    (loop with end = (list nil)
          for form = (read in nil end)
          until (eq form end) collect (quote-places form))))

(defun first-line (text)
  (string-trim " " (subseq text 0 (position #\Newline text))))

(defun explain (problem)
  "PROBLEM in words for somebody who does not know Lisp."
  (typecase problem
    (end-of-file "Something is not closed yet: a ) or a \" is missing")
    (reader-error (if (search "unmatched close" (princ-to-string problem))
                      "There is one ) too many"
                      "I could not read that line"))
    (sb-ext:timeout "That took too long, so I stopped it")
    (undefined-function (format nil "I don't know (~(~a~) ...). The shapes are ball, box, ring and cone"
                                (cell-error-name problem)))
    (unbound-variable (format nil "I don't know what ~(~a~) is" (cell-error-name problem)))
    (division-by-zero "That divides by zero")
    (storage-condition "That was too much at once, so I stopped it")
    (type-error (format nil "~a does not fit there" (short-print (type-error-datum problem))))
    (t (let ((text (first-line (or (ignore-errors (princ-to-string problem)) ""))))
         (if (string= text "") "That did not work" (string-upcase text :end 1))))))

(defun short-print (value)
  (let ((*print-length* 8) (*print-level* 3) (*print-circle* t) (*print-pretty* nil))
    (or (ignore-errors (format nil "~(~s~)" value)) "something")))

(defun answer-for (value printed shapes-before)
  (let* ((shapes (all-shapes))
         (new (count-if-not (lambda (s) (member s shapes-before)) shapes))
         (gone (count-if-not (lambda (s) (member s shapes)) shapes-before)))
    (cond ((string/= printed "") (first-line printed))
          ((plusp new) (format nil "Added ~d shape~:p" new))
          ((plusp gone) (format nil "Removed ~d shape~:p" gone))
          ((typep value 'specimen) "Done")
          (t (short-print value)))))

(defun run-forms (text)
  "Runs TEXT. Returns its last value and what it printed, or the problem as a third value."
  (let ((value nil) (out (make-string-output-stream)))
    (block running
      (let ((sb-ext:*invoke-debugger-hook* ;nothing typed here may close the program
              (lambda (problem hook)
                (declare (ignore hook))
                (return-from running (values nil "" problem)))))
        (handler-case
            (let ((*package* (find-package :kons-9))
                  (*read-default-float-format* 'single-float)
                  (*standard-output* out)
                  (*error-output* (make-broadcast-stream)))
              (sb-ext:with-timeout *patience*
                (handler-bind ((warning #'muffle-warning))
                  (dolist (form (read-typed text)) (setf value (eval form)))))
              (values value (string-trim '(#\Space #\Newline) (get-output-stream-string out)) nil))
          (serious-condition (problem) (values nil "" problem)))))))

(defun run-typed ()
  (let ((text (string-trim " " *typed*)))
    (unless (string= text "")
      (let ((before (table-snapshot)) (shapes (all-shapes)) (undo *undo*) (redo *redo*))
        (multiple-value-bind (value printed problem) (run-forms text)
          (cond (problem                ;the page stays as it was, and so does the line
                 (restore-snapshot before)
                 (setf *undo* undo *redo* redo
                       *answer-text* (cons (explain problem) t)))
                (t
                 (unless (equalp before (table-snapshot)) ;the whole line is one undo step
                   (setf *undo* undo)
                   (remember before))
                 (let ((new (remove-if (lambda (s) (member s shapes)) (all-shapes))))
                   (when (rest new) (select-these new)))
                 (setf *answer-text* (cons (answer-for value printed shapes) nil)
                       *looking-back* nil
                       *choosing-page?* nil)
                 (unless (equal text (first *typed-before*)) (push text *typed-before*))
                 (set-typed ""))))))))

;;;; drawing ---------------------------------------------------------------------

(defun typing-room () (if *typing?* 84 0))

(defun typing-hint ()
  (cond (*answer-text* (car *answer-text*))
        (*typed-before* "ENTER: run   UP: the line before   ESC: close")
        (t "Try  (ball :size 2)  and press ENTER")))

(defun cut-text (text size)
  (if (> (length text) size)
      (concatenate 'string (subseq text 0 (max 0 (- size 3))) "...")
      text))

(defun draw-typing-box (tray-y)
  (let* ((w (min 720 (- (first *window-size*) 40))) (h 74)
         (x (/ (- (first *window-size*) w) 2)) (y (- tray-y 84))
         (letter (ui-text-width "x"))
         (left (+ x 38)) (size (max 1 (1- (floor (- w 58) letter))))
         (from (max 0 (- *cursor* size)))   ;a long line slides, so the cursor is always seen
         (shown (subseq *typed* from (min (length *typed*) (+ from size)))))
    (draw-area (card-points x y w h 14) (theme-color :bar 0.96) (theme-color :ink))
    (hot x y w h :panel)
    (draw-label (+ x 16) (+ y 21) (cut-text (typing-hint) (floor (- w 32) letter))
                :color (if (cdr *answer-text*) :ink :title))
    (draw-area (card-points (+ x 10) (+ y 32) (- w 20) 32 8) (theme-color :paper)
               (if (cdr *answer-text*) (theme-color :selection) (theme-color :ink 0.5)))
    (draw-label (+ x 22) (+ y 53) ">" :color :title)
    (draw-label left (+ y 53) shown)
    (hot (+ x 10) (+ y 32) (- w 20) 32 :button
         (lambda ()
           (setf *cursor* (clamp (+ from (round (- *current-mouse-pos-x* left) letter))
                                 0 (length *typed*)))))
    (when (evenp (floor (get-internal-real-time) (* 0.55 internal-time-units-per-second)))
      (let ((cx (+ left (* letter (- *cursor* from)))))
        (draw-area (list (list cx (+ y 38)) (list (+ cx 2) (+ y 38)) (list (+ cx 2) (+ y 58)) (list cx (+ y 58)))
                   (theme-color :ink))))))
