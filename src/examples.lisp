(in-package #:kons-9)

;;;; MOTHFORM: examples ========================================================
;;;;
;;;; Ready-made scenes, offered on an empty page and by the New button. Every .moth
;;;; file in the examples folder is shown; a number in front sets the order.

(defvar *examples* :unread)    ;list of (name path width height triangles)

;; found while loading: the packaged program cannot ask ASDF later
(defparameter *program-folder* (asdf:system-source-directory "kons-9"))

(defun example-files ()
  (sort (directory (merge-pathnames "examples/*.moth" *program-folder*))
        #'string< :key #'pathname-name))

(defun example-name (path)
  (string-capitalize (substitute #\Space #\- (string-left-trim "0123456789-" (pathname-name path)))))

(defun small-drawing (specimens)
  "A flat drawing of SPECIMENS seen from slightly above: its width and height, and
its faces from back to front, each as (color (x y) ...)."
  (let ((view (matrix-multiply (make-axis-rotation-matrix (coerce (radians -22) 'single-float) +y-axis+)
                               (make-axis-rotation-matrix (coerce (radians 14) 'single-float) +x-axis+)))
        (light (p:normalize (p! -0.35 0.6 0.75)))
        (faces '()))
    (loop for s in specimens
          for nearer from 0 by 0.015     ;later shapes win where two touch
          do (when (getf (settings s) :smoothness) ;small, so it needs few faces
               (setf (getf (settings s) :smoothness) 16)
               (rebuild s))
             (let ((points (map 'vector (lambda (p) (transform-point p view))
                                (transform-points (points s) (transform-matrix (transform s))))))
               (loop for face across (faces s)
                     for corners = (mapcar (lambda (i) (aref points i)) face)
                     for across = (p:cross (p:- (third corners) (first corners))
                                           (p:- (fourth corners) (second corners)))
                     when (plusp (p:z across)) ;facing us
                       do (let ((shade (+ 0.62 (* 0.42 (max 0 (p:dot (p:normalize across) light)))))
                                (c (hex-color (hue s))))
                            (push (list (+ nearer (/ (reduce #'+ corners :key #'p:z) 4))
                                        (apply #'c! (append (map 'list (lambda (v) (min 1.0 (* v shade)))
                                                                 (subseq c 0 3))
                                                            '(1.0)))
                                        corners)
                                  faces)))))
    (multiple-value-bind (lo hi)
        (points-bounds (coerce (loop for f in faces append (third f)) 'vector))
      (values (- (p:x hi) (p:x lo)) (- (p:y hi) (p:y lo))
              (loop for (nil color corners) in (sort faces #'< :key #'first)
                    collect (cons color
                                  (mapcar (lambda (p) (list (- (p:x p) (/ (+ (p:x lo) (p:x hi)) 2))
                                                            (- (p:y hi) (p:y p))))
                                          corners)))))))

(defun page-card (name path)
  "What is needed to show a scene file as a card, or NIL if it cannot be read."
  (handler-case
      (let ((specimens (read-scene-file path)))
        (when specimens                 ;a hundred shapes are plenty for a small drawing
          (list* name path (multiple-value-list
                            (small-drawing (subseq specimens 0 (min 100 (length specimens))))))))
    (error (e) (format t "~&Skipped ~a: ~a~%" path e) nil)))

(defun examples ()
  (when (eq *examples* :unread)
    (setf *examples* (loop for path in (example-files)
                           for card = (page-card (example-name path) path)
                           when card collect card)))
  *examples*)

;;;; the last page without a name ----------------------------------------------

(defvar *last-page-path* nil)  ;somewhere else than usual, for testing

(defun last-page-path ()
  (or *last-page-path*
      (merge-pathnames ".local/share/mothform/last-page.moth" (user-homedir-pathname))))

(defvar *last-page* :unread)   ;its card

(defun keep-page ()
  "Keep the page for next time. Returns true if that worked."
  (handler-case
      (let ((text (scene-text)))
        (ensure-directories-exist (last-page-path))
        (with-open-file (out (last-page-path) :direction :output :if-exists :rename-and-delete
                                              :external-format :utf-8)
          (format out ";;; MOTHFORM: the last page that was not saved~%~a" text))
        (setf *last-page* :unread)
        t)
    (error (e) (format t "~&Could not keep the page: ~a~%" e) nil)))

(defun last-page ()
  (when (eq *last-page* :unread)
    (setf *last-page* (when (probe-file (last-page-path)) (page-card "Last time" (last-page-path)))))
  *last-page*)

;;;; starting a page -----------------------------------------------------------

(defun start-page (specimens)
  "Replace what is on the table. Undo brings it back."
  (when (all-shapes) (remember))
  (select-only nil)
  (set-children (shape-root (table-scene)) specimens)
  ;; a page of its own: saving asks for a name, and only if something was changed
  (setf *scene-file* nil *saved-text* (scene-text)))

(defun choose-page (path)
  "Start with the scene in PATH, or with an empty page if it is NIL."
  (setf *choosing-page?* nil)
  (handler-case
      ;; read it before anything else: keeping this page may replace that very file
      (let ((specimens (when path (read-scene-file path))))
        (when-safe (lambda ()
                     (let ((was-empty? (null (all-shapes))))
                       (start-page specimens)
                       (when (and was-empty? specimens) (remember '())))
                     (when specimens (note "Click to move it, double-click to change one part")))))
    (error (e) (note "Could not open that page")
      (format t "~&Could not open ~a: ~a~%" path e))))

(defun new-page () (when (all-shapes) (setf *choosing-page?* t)))

(defun pages-shown? ()
  (and (or *choosing-page?* (null (all-shapes)))
       (null *ask*) (not (eq (first *drag*) :new))))

(defun draw-pages (tray-y)
  (let* ((cards (append (when (all-shapes) (list (list "Empty page" nil)))
                        (when (last-page) (list (last-page)))
                        (examples)))
         (window-width (first *window-size*))
         (cell (min 150 (/ (- window-width 52) (max 1 (length cards)))))
         (h 190) (w (+ 32 (* cell (length cards))))
         (x (/ (- window-width w) 2)) (y (max 56 (- (/ (+ 60 tray-y) 2) (/ h 2)))))
    (when *choosing-page?*              ;in front of a scene: clicking beside it closes it
      (hot 0 0 window-width (second *window-size*) :button
           (lambda () (setf *choosing-page?* nil)))
      (draw-area (list '(0 0) (list window-width 0) *window-size* (list 0 (second *window-size*)))
                 (theme-color :paper 0.6)))
    (when cards
      (hot x y w h :panel)
      (draw-area (card-points x y w h 14) (theme-color :paper 0.96) (theme-color :ink))
      (draw-label (+ x (/ w 2)) (+ y 26)
                  (if *choosing-page?* "Start a new page" "Or start with one of these")
                  :align :center :color :title)
      (loop for card in cards
            for left from (+ x 22) by cell
            do (draw-page-card card left (+ y 40) (- cell 12) 138)))))

(defun draw-page-card (card left top cw ch)
  (destructuring-bind (name path &optional width height faces) card
    (let ((cx (+ left (/ cw 2))))
      (when (mouse-over? left top cw ch)
        (draw-area (card-points left top cw ch) (theme-color :field)))
      (if (null path)
          (draw-area (card-points (- cx 32) (+ top 18) 64 82 4) (theme-color :paper) (theme-color :ink))
          (let* ((scale (min (/ (- cw 24) width) (/ 96 height)))
                 (y0 (+ top 8 (- 96 (* scale height)))))
            (loop for (color . corners) in faces
                  do (draw-area (loop for (px py) in corners
                                      collect (list (+ cx (* scale px)) (+ y0 (* scale py))))
                                color))))
      (draw-label cx (+ top 126) name :align :center)
      (hot left top cw ch :button (lambda () (choose-page path))))))
