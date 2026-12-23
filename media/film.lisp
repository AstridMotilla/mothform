;;;; film.lisp -- uses MOTHFORM by itself and records it, for the manual and the video.
;;;;
;;;;   sbcl --load media/film.lisp
;;;;
;;;; Makes  pictures/*.png  for the manual and the README, and for the video
;;;; clips/*.mp4  with  clips/*.txt  (where the mouse was: x y pressed, one line per frame).
;;;; Keep your own mouse out of it: the window takes no real input while filming.

#-quicklisp (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(asdf:load-asd (merge-pathnames "../kons-9.asd" *load-truename*))
(ql:quickload "kons-9" :silent t)
(in-package :kons-9)

(defparameter *media* (make-pathname :name nil :type nil :defaults *load-truename*))
(setf *last-page-path* (merge-pathnames "clips/none.moth" *media*)) ;do not touch the real one

;;;; the camera ----------------------------------------------------------------

(defvar *shutter* nil)          ;function to call with the pixels of the next frame
(defvar *deaf?* nil)
(defvar *buttons* (make-hash-table :test 'equal)) ;text -> middle of the button

(defun ignore-real-input ()
  (dolist (name '("glfwSetCursorPosCallback" "glfwSetMouseButtonCallback"
                  "glfwSetScrollCallback" "glfwSetKeyCallback"))
    (cffi:foreign-funcall-pointer (cffi:foreign-symbol-pointer name) ()
                                  :pointer glfw:*window* :pointer (cffi:null-pointer) :pointer))
  (setf *deaf?* t))

(sb-int:encapsulate 'draw-button 'film
  (lambda (f x y w text &rest more)
    (setf (gethash text *buttons*) (list (+ x (/ w 2)) (+ y 15)))
    (apply f x y w text more)))

(sb-int:encapsulate 'draw-scene-view 'film
  (lambda (f &rest args)
    (unless *deaf?* (ignore-real-input))
    (multiple-value-prog1 (apply f args)
      (when *shutter*
        (destructuring-bind (w h) (glfw:get-framebuffer-size)
          (cffi:with-foreign-object (pixels :unsigned-char (* w h 3))
            (gl:pixel-store :pack-alignment 1)
            (%gl:read-pixels 0 0 w h :rgb :unsigned-byte pixels)
            (funcall *shutter* pixels (* w h 3) w h)
            (setf *shutter* nil)))))))

;; the engine alone, without the table
(defvar *bare?* nil)
(sb-int:encapsulate 'draw-table 'film (lambda (f) (unless *bare?* (funcall f))))

(defun on-table (function)
  "Call FUNCTION in the window's own thread, between two frames."
  (let ((done? nil))
    (setf *file-answer* (lambda () (funcall function) (setf done? t)))
    (loop until done? do (wait-frame))))

(defun wait-frame (&optional (shutter (lambda (&rest args) (declare (ignore args)))))
  (setf *shutter* shutter)
  (loop while *shutter* do (sleep 0.002)))

(defun start-ffmpeg (w h &rest output)
  (sb-ext:run-program "ffmpeg" (append (list "-loglevel" "error" "-y" "-f" "rawvideo" "-pix_fmt" "rgb24"
                                             "-s" (format nil "~dx~d" w h) "-r" "30" "-i" "-")
                                       output)
                      :search t :input :stream :error *error-output* :wait nil))

(defun send (pixels size ffmpeg)
  (let ((fd (sb-sys:fd-stream-fd (sb-ext:process-input ffmpeg))) (sent 0))
    (loop while (< sent size)
          do (incf sent (or (sb-unix:unix-write fd pixels sent (- size sent)) (error "ffmpeg stopped"))))))

(defun finish (ffmpeg)
  (close (sb-ext:process-input ffmpeg))
  (sb-ext:process-wait ffmpeg))

(defun picture (name)
  (wait-frame) (wait-frame)
  (let ((path (namestring (merge-pathnames (format nil "pictures/~a.png" name) *media*))))
    (wait-frame (lambda (pixels size w h)
                  (let ((ffmpeg (start-ffmpeg w h "-vf" "vflip" "-frames:v" "1" path)))
                    (send pixels size ffmpeg)
                    (finish ffmpeg))))))

(defvar *clip* nil)             ;ffmpeg while a clip is being filmed
(defvar *mouse-file* nil)
(defvar *pressed?* nil)

(defun frame ()
  "Show one frame, and film it if a clip is being made."
  (if (null *mouse-file*)
      (wait-frame)
      (wait-frame (lambda (pixels size w h)
                    (unless *clip*
                      (setf *clip* (start-ffmpeg w h "-vf" "vflip" "-c:v" "libx264" "-crf" "14" "-preset" "veryfast"
                                                 "-pix_fmt" "yuv420p"
                                                 (namestring (make-pathname :type "mp4" :defaults *mouse-file*)))))
                    (send pixels size *clip*)
                    (format *mouse-file* "~,4f ~,4f ~d~%"
                            (/ *current-mouse-pos-x* (first *window-size*))
                            (/ *current-mouse-pos-y* (second *window-size*)) (if *pressed?* 1 0))))))

(defun pause (frames) (dotimes (i frames) (frame)))

(defmacro clip (name &body body)
  `(with-open-file (mouse-file (merge-pathnames ,(format nil "clips/~a.txt" name) *media*)
                               :direction :output :if-exists :supersede)
     ;; set, not bound: the window lives in another thread and must see it too
     (setf *mouse-file* mouse-file *clip* nil)
     ,@body
     (setf *mouse-file* nil)
     (finish *clip*)
     (format t "~&clip ~a~%" ,name)))

;;;; the hand ------------------------------------------------------------------

(defun glide (to frames)
  "Move the mouse to a point, starting and stopping gently."
  (let ((x0 *current-mouse-pos-x*) (y0 *current-mouse-pos-y*))
    (loop for i from 1 to frames
          for a = (/ i frames) for b = (* a a (- 3 (* 2 a)))
          for x = (lerp b x0 (first to)) for y = (lerp b y0 (second to))
          do (let ((dx (- x *current-mouse-pos-x*)) (dy (- y *current-mouse-pos-y*)))
               (setf *current-mouse-pos-x* x *current-mouse-pos-y* y)
               (table-move x y dx dy)
               (frame)))))

(defun press (&optional key)
  (setf *pressed?* t)
  (table-press *current-mouse-pos-x* *current-mouse-pos-y* key)
  (pause 3))

(defun let-go ()
  (table-release *current-mouse-pos-x* *current-mouse-pos-y*)
  (setf *pressed?* nil)
  (pause 3))

(defun click (point &optional (frames 14) key) (glide point frames) (press key) (let-go))
(defun drag (from to &optional (frames 24)) (glide from 12) (press) (glide to frames) (let-go))

;;;; finding things in the window ----------------------------------------------

(defun at (x y) (list (* x (first *window-size*)) (* y (second *window-size*))))

(defun area-middle (test)
  (destructuring-bind (x y w h . action) (find-if (lambda (area) (funcall test (cddddr area))) *hits*)
    (declare (ignore action))
    (list (+ x (/ w 2)) (+ y (/ h 2)))))

(defun tray (kind) (area-middle (lambda (action) (equal action (list :new kind)))))
(defun button (text) (or (gethash text *buttons*) (error "no button ~a" text)))
(defun more-link ()
  (destructuring-bind (left top width) (panel) (list (+ left width -40) (+ top 20))))
(defun panel ()
  (subseq (find-if (lambda (area) (and (= 252 (third area)) (eq :panel (fifth area)))) *hits*) 0 3))

(defun slider (key amount)
  "The point on a slider's line where it is AMOUNT (0 to 1) of the way."
  (destructuring-bind (x y w h type name left width) (find-if (lambda (area) (and (eq :slider (fifth area)) (eq key (sixth area)))) *hits*)
    (declare (ignore x w type name))
    (list (+ left (* amount width)) (+ y (* h 0.6)))))

(defun slider-now (key)
  (let* ((s (table-shape)) (setting (find key (kind-settings (kind s)) :key #'first)))
    (slider key (/ (- (getf (settings s) key) (third setting)) (- (fourth setting) (third setting))))))

(defun swatch (number)
  (destructuring-bind (left top width) (panel)
    (let* ((s (table-shape)) (sliders (count-if (lambda (area) (eq :slider (fifth area))) *hits*)))
      (declare (ignore s))
      (list (+ left 27 (* number (/ (- width 54) 5))) (+ top 38 (* 40 sliders) 15)))))

(defun card (number)
  "The middle of the card with this number, on the empty page or after pressing New."
  (let ((cards (sort (remove-if-not (lambda (area) (and (= 138 (fourth area)) (eq :button (fifth area)))) *hits*)
                     #'< :key #'first)))
    (destructuring-bind (x y w h . action) (nth number cards)
      (declare (ignore action))
      (list (+ x (/ w 2)) (+ y (/ h 2))))))

(defun shape-spot (s)
  "A point in the window on shape S."
  (let ((spot nil))
    (setf *file-answer* (lambda () (setf spot (window-point (shape-center s)))))
    (loop until spot do (wait-frame))
    (list (p:x spot) (p:y spot))))

(defun fresh-page ()
  (start-page '())
  (setf *undo* '() *redo* '() *note* nil *show-more?* nil *mode* :move *choosing-page?* nil)
  (init-view-camera)
  (destructuring-bind (x y) (at 0.5 0.8) (setf *current-mouse-pos-x* x *current-mouse-pos-y* y))
  (wait-frame) (wait-frame))

;;;; the film ------------------------------------------------------------------

(defun film-clips ()
  (fresh-page)
  (clip "shapes"
    (pause 6)
    (drag (tray :ball) (at 0.30 0.62)) (drag (tray :box) (at 0.47 0.50))
    (drag (tray :ring) (at 0.42 0.72)) (drag (tray :cone) (at 0.62 0.66))
    (select-only nil) (pause 20))
  (fresh-page) (cone) (wait-frame) (wait-frame)
  (clip "change"
    (pause 6)
    (drag (slider-now :height) (slider :height 0.62)) (drag (slider-now :width) (slider :width 0.5))
    (click (swatch 1)) (pause 8) (click (swatch 5) 8) (pause 8) (click (swatch 3) 8) (pause 20))
  (clip "turn"
    (pause 4)
    (click (button "Turn")) (pause 6)
    (let* ((ring (third *rings*)) (from (car (elt ring 6))) (to (car (elt ring 13))))
      (drag (list (p:x from) (p:y from)) (list (p:x to) (p:y to)) 34))
    (let* ((ring (second *rings*)) (points (remove-if-not #'cdr ring)))
      (flet ((point (n) (let ((p (car (elt points n)))) (list (p:x p) (p:y p)))))
        (drag (point 6) (point 17) 34)))
    (pause 14))
  (fresh-page)
  (clip "robot"
    (pause 4)
    (click (card 1) 18) (pause 16)
    (setf *note* nil)
    ;; dragging the paper turns the view, one degree for each step of the mouse
    (let ((from (at 0.12 0.45)))
      (drag from (list (+ (first from) 385) (+ (second from) 2)) 90))
    (pause 14))
  (clip "export"
    (pause 4)
    (click (button "Export") 20) (pause 12)
    (glide (button "Picture") 14) (pause 12) (glide (button "3D file") 10) (pause 12)
    (glide (button "3D print") 10) (pause 20))
  (setf *ask* nil)
  (fresh-page) (cone) (wait-frame) (wait-frame)
  (clip "code"
    (pause 4)
    (click (more-link) 16) (pause 10)
    (drag (slider-now :tip) (slider :tip 0.6) 30) (pause 4)
    (drag (slider-now :height) (slider :height 0.6) 30) (pause 4)
    (click (swatch 2)) (pause 24))
  (fresh-page)
  ;; what is typed here is also written in story.py
  (clip "live"
    (pause 62)
    (on-table (lambda () (cone :height 3 :color #xc8452c) (select-only nil)))
    (pause 86)
    (on-table (lambda ()
                (dotimes (i 8) (ball :size 0.6 :at (list (- i 3.5) 0 2)))
                (select-only nil)))
    (pause 60)))

(defun film-engine ()
  "Things kons-9 can do that have no buttons in MOTHFORM yet."
  (setf *bare?* t *do-backface-cull?* nil *display-points?* nil
        *random-state* (sb-ext:seed-random-state 9))
  (fresh-page)
  (clip "formula"
    (dotimes (i 150)
      (on-table
       (lambda ()
         (let ((surface (make-heightfield
                         56 56 (p! -3.4 0 -3.4) (p! 3.4 0 3.4)
                         :height-fn (lambda (x z)
                                      (let ((r (sqrt (+ (* x x) (* z z)))))
                                        (+ 0.9 (/ (* 1.5 (cos (- (* 2.6 r) (* i 0.09)))) (+ 1 (* 0.6 r)))))))))
           (set-point-colors-by-xyz
            surface (lambda (p) (c-lerp (clamp (/ (p:y p) 2.0) 0.0 1.0) (hex-color #x5f8296) (hex-color #xe8b7c4))))
           (set-children (shape-root (table-scene)) (list surface)))))
      (frame)))
  (on-table (lambda () (clear-scene (table-scene))))
  (fresh-page)
  (setf *cam-up-dist* -1.7 *cam-fwd-dist* -12.5)
  (on-table
   (lambda ()
     (let* ((branches (make-particle-system-from-point
                       (p! 0 0 0) 7 (p! -.10 .16 -.10) (p! .10 .22 .10)
                       :particle-class 'particle :particle-initargs `(:life-span 9 :update-angle ,(range-float 10.0 7.0))))
            (tubes (make-sweep-mesh-group (make-circle 0.16 8) branches :taper 0.3 :twist 0.0)))
       (add-shape (table-scene) tubes)
       (add-motion (table-scene) branches))))
  (clip "growth"
    (dotimes (i 150)
      (when (and (zerop (mod i 6)) (< i 132)) (on-table (lambda () (update-scene (table-scene)))))
      (incf *cam-y-rot* 0.4)
      (frame)))
  (on-table (lambda () (clear-scene (table-scene))))
  (fresh-page)
  (on-table
   (lambda ()
     (setf (end-frame (table-scene)) 1000)
     (loop for shape in (list (make-cube 1.5) (make-icosahedron 1.1) (make-cube 1.0))
           for x in '(-2.2 0.2 2.3) for y in '(3.0 4.2 3.4)
           do (translate-to shape (p! x y 0)) (rotate-to shape (p! 30 45 (* 20 x))) (freeze-transform shape)
              (let ((color (hex-color (if (plusp x) (if (> x 1) #x8a9a4e #xc8452c) #x5f8296))))
                (set-point-colors-by-xyz shape (lambda (p) (declare (ignore p)) color)))
              (add-shape (table-scene) shape)
              (let ((spring (make-flex-animator shape)))
                (setf (force-fields spring) (list (make-instance 'constant-force-field :force-vector (p! 0 -.012 0))))
                (set-flex-spring-attr spring 'stiffness 0.12)
                (add-motion (table-scene) spring)))))
  (clip "soft"
    (dotimes (i 150)
      (when (evenp i) (on-table (lambda () (update-scene (table-scene))))) ;half as fast
      (frame)))
  (on-table (lambda () (clear-scene (table-scene))))
  (setf *bare?* nil *do-backface-cull?* t *display-points?* t))

(defun take-pictures ()
  (fresh-page) (picture "first-page")
  (cone :color #xc8452c) (picture "panel")
  (setf *mode* :turn) (picture "turn")
  (setf *mode* :move *show-more?* t) (picture "more")
  (fresh-page)
  (ball :at '(-1.6 0 0)) (box :at '(1 0 0)) (select-these (all-shapes)) (picture "several")
  (fresh-page)
  (choose-page (second (first (examples)))) (setf *note* nil) (picture "wizard")
  (new-page) (picture "new")
  (setf *choosing-page?* nil) (export-scene) (picture "export")
  (setf *ask* nil)
  ;; the wizard alone, without buttons, as the Export button makes it
  (setf *picture-path* (merge-pathnames "pictures/exported.png" *media*))
  (wait-frame) (wait-frame))

(sb-thread:make-thread
 (lambda ()
   (handler-case
       (progn (loop until *scene-view* do (sleep 0.1))
              (sleep 0.8)
              (take-pictures)
              (film-clips)
              (film-engine)
              (format t "~&Filmed.~%") (finish-output)
              (sb-ext:exit :code 0 :abort t))
     (error (e) (format t "~&Filming stopped: ~a~%" e) (sb-ext:exit :code 1 :abort t))))
 :name "film")
(run)
(sb-ext:exit :code 1 :abort t)          ;the window closed before the end
