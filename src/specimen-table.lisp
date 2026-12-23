(in-package #:kons-9)

;;;; MOTHFORM: the specimen table ==============================================
;;;;
;;;; The easy way to use the program: drag shapes from a tray onto the paper,
;;;; click one, move it with the mouse and change it with sliders.
;;;; TAB switches to the original kons-9 menus and back. There is no button for
;;;; it on purpose: those menus are for experts and confuse new people.

;;;; the shapes you can place --------------------------------------------------

;;; Each setting is: (key label lowest highest start-value [:whole] [:more] [:length])
;;; :whole = whole numbers only, :more = shown only after clicking "more...",
;;; :length = grows and shrinks when the shape is resized with the mouse
(defparameter *kinds*
  '((:ball "Ball"
     (:size "Size" 0.3 5 1.5 :length)
     (:squash "Squash" 0.2 2 1 :more) (:smoothness "Smoothness" 6 64 32 :whole :more))
    (:box "Box"
     (:width "Width" 0.2 5 1.5 :length) (:height "Height" 0.2 5 1.5 :length)
     (:depth "Depth" 0.2 5 1.5 :length)
     (:twist "Twist" -180 180 0 :whole :more))
    (:ring "Ring"
     (:size "Size" 0.5 5 2.2 :length) (:thickness "Thickness" 0.1 2 0.6 :length)
     (:smoothness "Smoothness" 6 64 40 :whole :more))
    (:cone "Cone"
     (:width "Width" 0.2 5 1.4 :length) (:height "Height" 0.2 5 2 :length)
     (:tip "Tip" 0 1 0 :more) (:smoothness "Smoothness" 3 64 40 :whole :more))))

(defparameter *swatches* '(#xf0c08a #xc8452c #x8a9a4e #x5f8296 #x6b4e3a #xe8b7c4))

(defun kind-label (kind) (second (assoc kind *kinds*)))
(defun kind-settings (kind) (cddr (assoc kind *kinds*)))
(defun setting-default (setting) (fifth setting))
(defun setting-more? (setting) (member :more setting))
(defun setting-whole? (setting) (member :whole setting))
(defun setting-length? (setting) (member :length setting))

(defun hex-color (hex &optional (alpha 1.0))
  (c! (/ (ldb (byte 8 16) hex) 255.0) (/ (ldb (byte 8 8) hex) 255.0)
      (/ (ldb (byte 8 0) hex) 255.0) alpha))

;;;; specimen: a shape that remembers its settings -----------------------------

(defclass specimen (polyhedron)
  ((kind :accessor kind :initarg :kind)
   (settings :accessor settings :initarg :settings) ;plist
   (hue :accessor hue :initarg :hue :initform (first *swatches*))
   (group :accessor group :initarg :group :initform nil))) ;shapes with the same number stick together

(defmethod initialize-instance :after ((s specimen) &rest initargs)
  (declare (ignore initargs))
  (rebuild s))

(defun make-specimen (kind settings &optional (hue (first *swatches*)))
  (make-instance 'specimen
                 :kind kind :hue hue
                 :settings (loop for setting in (kind-settings kind)
                                 for key = (first setting)
                                 append (list key (getf settings key (setting-default setting))))))

(defmethod get-bounds-world ((s specimen))
  ;; all points, so that it is also right for turned shapes
  (points-bounds (transform-points (points s) (transform-matrix (transform s)))))

(defmethod draw-selected ((s specimen)) nil) ;the table draws its own frame

(defmethod draw ((s specimen))
  (when (is-visible? s)
    (let ((*do-smooth-shading?* t)
          (c (hex-color (hue s))))
      (3d-setup-lighting)
      (gl:material :front-and-back :ambient (c-scale c 0.7)) ;soft shadows
      (3d-draw-filled-polygons (points s) (faces s) (face-normals s)
                               (point-normals s) (point-colors s))
      (gl:material :front-and-back :ambient (c! 0.2 0.2 0.2)))))

;;; geometry: every shape is made of patches, grids of points with normals

(defun build-patches (patches)
  "PATCHES is a list of (nu nv fn), FN takes u and v (0 to 1) and returns a point
and its normal. Returns points, normals and faces."
  (let ((points (make-array 0 :adjustable t :fill-pointer t))
        (normals (make-array 0 :adjustable t :fill-pointer t))
        (faces (make-array 0 :adjustable t :fill-pointer t)))
    (loop for (nu nv fn) in patches
          for start = (length points)
          do (dotimes (j (1+ nv))
               (dotimes (i (1+ nu))
                 (multiple-value-bind (p n) (funcall fn (/ i nu 1.0) (/ j nv 1.0))
                   (vector-push-extend p points)
                   (vector-push-extend (p:normalize n) normals))))
             (dotimes (j nv)
               (dotimes (i nu)
                 (let* ((a (+ start i (* j (1+ nu)))) (b (1+ a))
                        (d (+ a nu 1)) (c (1+ d))
                        (across (p:cross (p:- (aref points c) (aref points a))
                                         (p:- (aref points d) (aref points b))))
                        (outward (p:+ (aref normals a) (aref normals c))))
                   (when (> (p:length across) 1e-7)
                     (vector-push-extend (if (minusp (p:dot across outward))
                                             (list d c b a)
                                             (list a b c d))
                                         faces))))))
    (values points normals faces)))

(defun disc-patch (n radius y normal-y)
  (list n 1 (lambda (u v)
              (let ((a (* u 2 pi)))
                (values (p! (* v radius (cos a)) y (* v radius (sin a)))
                        (p! 0 normal-y 0))))))

;;; shapes stand on the paper: their lowest point is at y = 0

(defgeneric kind-patches (kind settings))

(defmethod kind-patches ((kind (eql :ball)) s)
  (let* ((r (/ (getf s :size) 2)) (h (* r (getf s :squash))) (n (getf s :smoothness)))
    (list (list n (ceiling n 2)
                (lambda (u v)
                  (let* ((a (* u 2 pi)) (b (* v pi))
                         (x (* (sin b) (cos a))) (y (- (cos b))) (z (* (sin b) (sin a))))
                    (values (p! (* r x) (+ h (* h y)) (* r z))
                            (p! (/ x r) (/ y h) (/ z r)))))))))

(defmethod kind-patches ((kind (eql :ring)) s)
  (let* ((tube (/ (getf s :thickness) 2))
         (radius (max tube (- (/ (getf s :size) 2) tube)))
         (n (getf s :smoothness)))
    (list (list n (max 6 (ceiling n 2))
                (lambda (u v)
                  (let* ((a (* u 2 pi)) (b (* v 2 pi))
                         (d (+ radius (* tube (cos b)))))
                    (values (p! (* d (cos a)) (+ radius tube (* d (sin a))) (* tube (sin b)))
                            (p! (* (cos b) (cos a)) (* (cos b) (sin a)) (sin b)))))))))

(defmethod kind-patches ((kind (eql :cone)) s)
  (let* ((r (/ (getf s :width) 2)) (h (getf s :height)) (top (* r (getf s :tip)))
         (n (getf s :smoothness)))
    (list* (list n 8 (lambda (u v)
                       (let ((a (* u 2 pi)) (d (lerp v r top)))
                         (values (p! (* d (cos a)) (* v h) (* d (sin a)))
                                 (p! (cos a) (/ (- r top) h) (sin a))))))
           (disc-patch n r 0 -1)
           (when (> top 0) (list (disc-patch n top h 1))))))

(defmethod kind-patches ((kind (eql :box)) s)
  (let* ((w (/ (getf s :width) 2)) (h (getf s :height)) (d (/ (getf s :depth) 2))
         (twist (radians (getf s :twist)))
         (steps (if (zerop twist) 1 24)))
    (labels ((twisted (x z v)
               (let ((a (* twist v)))
                 (values (- (* x (cos a)) (* z (sin a))) (+ (* x (sin a)) (* z (cos a))))))
             (side (x0 z0 x1 z1 nx nz)
               (list (if (zerop twist) 1 6) steps
                     (lambda (u v)
                       (multiple-value-bind (x z) (twisted (lerp u x0 x1) (lerp u z0 z1) v)
                         (multiple-value-bind (nx nz) (twisted nx nz v)
                           (values (p! x (* v h) z) (p! nx 0 nz)))))))
             (cap (level normal-y)
               (list (if (zerop twist) 1 6) (if (zerop twist) 1 6)
                     (lambda (u v)
                           (multiple-value-bind (x z) (twisted (lerp u (- w) w) (lerp v (- d) d) level)
                             (values (p! x (* level h) z) (p! 0 normal-y 0)))))))
      (list (side (- w) d w d 0 1) (side (- w) (- d) w (- d) 0 -1)
            (side w (- d) w d 1 0) (side (- w) (- d) (- w) d -1 0)
            (cap 0 -1) (cap 1 1)))))

(defun rebuild (s)
  "Make the geometry of specimen S again from its settings."
  (multiple-value-bind (points normals faces)
      (build-patches (kind-patches (kind s) (settings s)))
    (setf (points s) points
          (faces s) faces
          (point-normals s) normals
          (point-colors s) (make-array (length points) :initial-element (hex-color (hue s))))
    (compute-face-normals s)
    s))

;;;; turning and resizing ------------------------------------------------------

(defun turn-angles (s) (angles (rotate (transform s))))

(defun matrix-angles (m)
  "The x, y and z angles, in degrees, that give rotation matrix M."
  (let* ((cos-y (sqrt (+ (expt (aref m 0 0) 2) (expt (aref m 0 1) 2))))
         (y (atan (- (aref m 0 2)) cos-y)))
    (multiple-value-bind (x z)
        (if (> cos-y 0.0005)            ;not pointing straight up or down
            (values (atan (aref m 1 2) (aref m 2 2)) (atan (aref m 0 1) (aref m 0 0)))
            (values (atan (- (aref m 2 1)) (aref m 1 1)) 0.0))
      (p! (degrees x) (degrees y) (degrees z)))))

(defun angles-matrix (angles)
  (make-rotation-matrix (p! (radians (p:x angles)) (radians (p:y angles)) (radians (p:z angles))) :xyz))

(defun shape-center (s)
  "The middle of S, in the scene."
  (multiple-value-bind (lo hi) (get-bounds s)
    (transform-point (p-average lo hi) (transform-matrix (transform s)))))

(defun height-above-paper (s) (p:y (get-bounds-world s)))

(defun change-in-place (s change)
  "Call CHANGE, which alters the size or angle of S, without S wandering off: its
middle stays put, and if it was standing on the paper it still is."
  (let ((center (shape-center s))
        (standing? (< (abs (height-above-paper s)) 0.005)))
    (funcall change)
    (translate-by s (p:- center (shape-center s)))
    (when standing?
      (translate-by s (p! 0 (- (height-above-paper s)) 0)))
    s))

;;; Turning and resizing work on any number of shapes at once. They always start
;;; from how things were when the drag began, so nothing drifts.

(defun selection-center (shapes)
  (if (rest shapes)
      (multiple-value-bind (lo hi) (selection-bounds shapes) (p-average lo hi))
      (shape-center (first shapes))))

(defun selection-bounds (shapes)
  (let ((corners (loop for s in shapes
                       append (multiple-value-list (get-bounds-world s)))))
    (points-bounds (coerce corners 'vector))))

(defstruct pose pivot standing? parts) ;parts: (shape angles offset settings) ...

(defun take-pose (shapes)
  (make-pose :pivot (selection-center shapes)
             :standing? (< (abs (loop for s in shapes minimize (height-above-paper s))) 0.005)
             :parts (loop for s in shapes
                          collect (list s (turn-angles s) (offset (translate (transform s)))
                                        (when (typep s 'specimen) (copy-list (settings s)))))))

(defvar *drag-center* nil)     ;middle of the shapes while they are turned or resized

(defun settle (pose)
  "Put shapes that were standing on the paper back on it."
  (let* ((shapes (mapcar #'first (pose-parts pose)))
         (lift (if (pose-standing? pose)
                   (- (loop for s in shapes minimize (height-above-paper s)))
                   0)))
    (dolist (s shapes) (translate-by s (p! 0 lift 0)))
    (setf *drag-center* (p:+ (pose-pivot pose) (p! 0 lift 0)))))

(defun turn-from (pose axis angle)
  "Turn the shapes of POSE around one of the scene's axes by ANGLE degrees."
  (let ((turn (make-axis-rotation-matrix (coerce (radians angle) 'single-float)
                                         (elt (list +x-axis+ +y-axis+ +z-axis+) axis)))
        (pivot (pose-pivot pose)))
    (loop for (s angles place) in (pose-parts pose)
          do (rotate-to s (matrix-angles (matrix-multiply (angles-matrix angles) turn)))
             (translate-to s (p:+ pivot (transform-point (p:- place pivot) turn))))
    (settle pose)))

(defun length-keys (s)
  (loop for setting in (kind-settings (kind s))
        when (setting-length? setting) collect (first setting)))

(defun resize-from (pose factor)
  "Make the shapes of POSE FACTOR times as big."
  ;; everything changes together, so stop before any part gets too small or big
  (let* ((pivot (pose-pivot pose))
         (lengths (loop for (s nil nil start) in (pose-parts pose)
                        append (loop for key in (length-keys s) collect (getf start key))))
         (factor (coerce (clamp factor
                                (loop for l in lengths maximize (min 1.0 (/ 0.05 l)))
                                (loop for l in lengths minimize (max 1.0 (/ 20.0 l))))
                         'single-float)))
    (loop for (s nil place start) in (pose-parts pose)
          do (dolist (key (length-keys s))
               (setf (getf (settings s) key)
                     (max 0.05 (/ (round (* factor (getf start key)) 0.01) 100.0))))
             (rebuild s)
             (translate-to s (p:+ pivot (p:scale (p:- place pivot) factor))))
    (settle pose)))

;;;; table state ---------------------------------------------------------------

(defvar *hits* '())            ;clickable areas of the last frame: (x y w h . action)
(defvar *new-hits* '())        ;the same, while a frame is being drawn
(defvar *drag* nil)            ;what the mouse is dragging, a list like (:slider ...)
(defvar *before-drag* nil)     ;scene as it was before the drag, for undo
(defvar *choosing-page?* nil)  ;the New button was pressed, see examples.lisp
(defvar *pending-pick* nil)    ;(x y) to look for a shape under, in the next frame
(defvar *pending-drop* nil)    ;(kind x y) shape let go of over the paper
(defvar *show-more?* nil)
(defvar *frame* nil)           ;selected shape on screen: (left top right bottom)
(defvar *part-frames* '())     ;the same for each selected shape
(defvar *reach* nil)           ;the frame and the arrows or rings around it: the same four
(defvar *mode* :move)          ;what the handles on a shape do, :move or :turn
(defvar *rings* nil)           ;for :turn, three circles on screen: lists of (point . in-front?)
(defvar *arrows* nil)          ;its arrows on screen: (world-length center x y z)
(defvar *panel-place* nil)     ;kept while a slider moves, so the panel stays still
(defvar *undo* '())
;; used here, explained in scene-file.lisp
(defvar *scene-file* nil)
(defvar *note* nil)
(defvar *ask* nil)
(defvar *typing?* nil)         ;the typing box is open, see typing-box.lisp
(defvar *file-answer* nil)
(defvar *redo* '())

(defun table-scene () (scene *scene-view*))
(defun table-shape () (selected-shape (table-scene)))
(defun table-shapes () (selected-shapes (table-scene)))
(defun all-shapes () (children-as-list (shape-root (table-scene))))
(defun select-these (shapes)
  (clear-selection (table-scene))
  (dolist (s shapes) (add-to-selection (table-scene) s)))
(defun select-only (shape) (select-these (when shape (list shape))))

;;; groups

(defun members-of (shape)
  "SHAPE and everything grouped with it."
  (if (and (typep shape 'specimen) (group shape))
      (remove-if-not (lambda (s) (and (typep s 'specimen) (eql (group s) (group shape))))
                     (all-shapes))
      (list shape)))

(defun selected-group? ()
  "True when exactly one whole group is selected."
  (let ((shapes (table-shapes)))
    (and (rest shapes)
         (null (set-exclusive-or shapes (members-of (first shapes)))))))

(defun new-group-number ()
  (1+ (loop for s in (all-shapes)
            maximize (or (and (typep s 'specimen) (group s)) 0))))

(defun can-group? ()
  (and (rest (table-shapes)) (every (lambda (s) (typep s 'specimen)) (table-shapes))
       (not (selected-group?))))

(defun group-selected ()
  (when (can-group?)
    (remember)
    (let ((number (new-group-number)))
      (dolist (s (table-shapes)) (setf (group s) number)))
    (note "Grouped ~d shapes" (length (table-shapes)))))

(defun ungroup-selected ()
  (when (some (lambda (s) (and (typep s 'specimen) (group s))) (table-shapes))
    (remember)
    (dolist (s (table-shapes)) (when (typep s 'specimen) (setf (group s) nil)))
    (note "Ungrouped")))

;;; undo: remember every shape on the table with its place and settings

(defun table-snapshot ()
  (loop for s in (children-as-list (shape-root (table-scene)))
        for x = (transform s)
        collect (list s
                      (when (typep x 'euler-transform)
                        (list (offset (translate x)) (angles (rotate x)) (scaling (scale x))))
                      (when (typep s 'specimen) (list (copy-list (settings s)) (hue s) (group s))))))

(defun restore-snapshot (snapshot)
  (let ((selected (table-shapes)))
    (set-children (shape-root (table-scene)) (mapcar #'first snapshot))
    (loop for (s place look) in snapshot
          do (when look
               (destructuring-bind (settings hue group) look
                 (setf (group s) group)
                 (unless (and (equal settings (settings s)) (= hue (hue s)))
                   (setf (settings s) (copy-list settings) (hue s) hue)
                   (rebuild s))))
             (when place
               (translate-to s (first place))
               (rotate-to s (second place))
               (scale-to s (third place))))
    (select-these (remove-if-not (lambda (s) (find s snapshot :key #'first)) selected))))

(defun remember (&optional (snapshot (table-snapshot)))
  (push snapshot *undo*)
  (when (> (length *undo*) 200) (setf *undo* (subseq *undo* 0 200)))
  (setf *redo* '()))

(defun undo ()
  (when *undo*
    (push (table-snapshot) *redo*)
    (restore-snapshot (pop *undo*))))

(defun redo ()
  (when *redo*
    (push (table-snapshot) *undo*)
    (restore-snapshot (pop *redo*))))

(defun drag-changes-scene ()
  "Call before a drag changes something: the whole drag becomes one undo step."
  (when *before-drag*
    (remember (shiftf *before-drag* nil))))

;;; actions

(defun free-spot ()
  (let ((taken (map 'list (lambda (s) (offset (translate (transform s))))
                    (children (shape-root (table-scene))))))
    (or (loop for (x z) in '((0 0) (3 0) (-3 0) (0 -3) (3 -3) (-3 -3) (0 3) (3 3) (-3 3))
              for p = (p! x 0 z)
              when (every (lambda (q) (> (p-dist p q) 2)) taken) return p)
        (p! (- (random 8.0) 4) 0 (- (random 8.0) 4)))))

(defun place-specimen (s &optional (place (free-spot)))
  (remember)
  (translate-to s place)
  (add-shape (table-scene) s)
  (select-only s)
  s)

(defun delete-selected ()
  (when (selection (table-scene))
    (remember)
    (delete-selection (table-scene))))

(defun copy-selected ()
  (let ((shapes (remove-if-not (lambda (s) (typep s 'specimen)) (table-shapes)))
        (new-numbers '()) (next (new-group-number)))
    (when shapes
      (remember)
      (select-these
       (loop for s in shapes
             for copy = (make-specimen (kind s) (settings s) (hue s))
             do (rotate-to copy (turn-angles s))
                (translate-to copy (p:+ (offset (translate (transform s))) (p! 1 0 1)))
                ;; copies of a group become a group of their own
                (when (and (group s) (rest (intersection (members-of s) shapes)))
                  (unless (assoc (group s) new-numbers)
                    (push (cons (group s) next) new-numbers)
                    (incf next))
                  (setf (group copy) (cdr (assoc (group s) new-numbers))))
                (add-shape (table-scene) copy)
             collect copy)))))

(defun change-setting (s key value)
  (unless (eql value (getf (settings s) key))
    (drag-changes-scene)
    (change-in-place s (lambda ()
                         (setf (getf (settings s) key) value)
                         (rebuild s)))))

(defun move-slider (key x width mouse-x)
  (let* ((s (table-shape))
         (setting (find key (kind-settings (kind s)) :key #'first))
         (value (lerp (clamp (/ (- mouse-x x) width) 0.0 1.0) (third setting) (fourth setting))))
    (change-setting s key (if (setting-whole? setting)
                              (round value)
                              (/ (round value 0.05) 20.0)))))

;;;; the same shapes from the prompt -------------------------------------------

(defun turn-point (turn)
  "TURN is one number, to spin like a top, or three: around x, y and z."
  (if (listp turn) (apply #'p! turn) (p! 0 turn 0)))

(defun place-from-prompt (kind settings)
  (let ((s (form-specimen (cons kind settings))))
    (place-specimen s (if (getf settings :at) (offset (translate (transform s))) (free-spot)))))

(defun ball (&rest settings) "Example: (ball :size 2 :at '(0 0 0))" (place-from-prompt :ball settings))
(defun box (&rest settings) "Example: (box :height 3 :twist 90)" (place-from-prompt :box settings))
(defun ring (&rest settings) "Example: (ring :size 3 :thickness 0.4)" (place-from-prompt :ring settings))
(defun cone (&rest settings) "Example: (cone :width 1 :tip 0.5)" (place-from-prompt :cone settings))

(defun short-number (n)
  (if (= n (round n))
      (format nil "~d" (round n))
      (string-right-trim "0" (format nil "~,2f" n))))

(defun exact-number (n)
  "For code and files: precise enough that nothing visibly moves."
  (let ((thousandths (round n 0.001)))
    (if (zerop (mod thousandths 1000))
        (format nil "~d" (/ thousandths 1000))
        (string-right-trim "0" (format nil "~,3f" (/ thousandths 1000.0))))))

(defun specimen-code-lines (s &optional (quote "'"))
  "The Lisp that makes S, one setting per line. Settings left at their start value are omitted."
  (let* ((at (offset (translate (transform s))))
         (words (append
                 (loop for setting in (kind-settings (kind s))
                       for value = (getf (settings s) (first setting))
                       unless (= value (setting-default setting))
                         collect (format nil "~(~s~) ~a" (first setting) (exact-number value)))
                 (destructuring-bind (x y z) (mapcar #'exact-number (point->list (turn-angles s)))
                   (cond ((not (and (equal x "0") (equal z "0")))
                          (list (format nil ":turn ~a(~a ~a ~a)" quote x y z)))
                         ((not (equal y "0")) (list (format nil ":turn ~a" y)))))
                 (unless (= (hue s) (first *swatches*))
                   (list (format nil ":color #x~(~6,'0x~)" (hue s))))
                 (when (group s) (list (format nil ":group ~d" (group s))))
                 (list (format nil ":at ~a(~{~a~^ ~})" quote (mapcar #'exact-number (point->list at)))))))
    (append (list (format nil "(~(~a~)" (kind s)))
            (loop for (word . more) on words
                  collect (format nil "  ~a~a" word (if more "" ")"))))))

(defun specimen-code (s)
  "The same on one line, as written in scene files."
  (format nil "~{~a~^ ~}" (mapcar (lambda (line) (string-left-trim " " line))
                                  (specimen-code-lines s ""))))

;;;; mouse ---------------------------------------------------------------------

(defun hit-at (x y)
  (loop for (hx hy hw hh . action) in *hits*
        when (and (<= hx x (+ hx hw)) (<= hy y (+ hy hh))) return action))

(defun arrow-at (x y)
  (when (and *arrows* (eq *mode* :move))
    (destructuring-bind (length center . tips) *arrows*
      (declare (ignore length))
      (loop for tip in tips
            for i from 0
            when (and (> (p-dist tip center) 12)
                      (< (point-line-segment-dist (p! x y 0) (p:lerp center tip 0.35) tip) 9))
              return i))))

(defun ring-at (x y)
  (when (and *rings* (eq *mode* :turn))
    (let ((best nil) (nearest 9))
      (loop for ring in *rings*
            for axis from 0
            do (loop for ((p . front?) (q . nil)) on ring
                     while q
                     do (let ((d (+ (point-line-segment-dist (p! x y 0) p q) (if front? 0 3))))
                          (when (< d nearest) (setf nearest d best axis)))))
      best)))

(defun turn-shape (x y dx dy)
  "Turn the selected shape by following the ring being dragged."
  (progn
    (when *rings*
      (destructuring-bind (axis start turned) (rest *drag*)
        (let* ((ring (elt *rings* axis)) (mouse (p! x y 0)) (step (/ 360.0 (1- (length ring))))
               ;; which way and how fast the ring runs on screen, where the mouse is
               (i (loop with best = 0 with nearest = 1e9
                        for (p . nil) in (butlast ring) for i from 0
                        for d = (p-dist p mouse)
                        when (< d nearest) do (setf nearest d best i)
                        finally (return best)))
               (along (p:- (car (elt ring (1+ i))) (car (elt ring i))))
               (radius (loop for (p . nil) in ring maximize (p-dist p (second *arrows*))))
               (speed (max (p:length along) (* radius 0.35 (radians step))))
               (turned (+ turned (/ (* step (+ (* dx (p:x along)) (* dy (p:y along))))
                                    (* speed speed)))))
          (drag-changes-scene)
          (setf (fourth *drag*) turned)
          (turn-from start axis (turn-shown turned)))))))

(defun snapping? ()
  (or (eq :press (glfw:get-key :left-shift)) (eq :press (glfw:get-key :right-shift))))

(defun turn-shown (turned)
  (if (snapping?) (* 15 (round turned 15)) (round turned)))

(defun resize-shape (x y)
  (destructuring-bind (start center distance) (rest *drag*)
    (drag-changes-scene)
    (resize-from start (/ (p-dist (p! x y 0) center) distance))))

(defun table-press (x y navigating?)
  (let ((action (hit-at x y)))
    (setf *before-drag* nil)
    (case (first action)
      (:button (funcall (second action)))
      (:slider (setf *before-drag* (table-snapshot)
                     *drag* action)
       (move-slider (second action) (third action) (fourth action) x))
      (:new (setf *drag* action))
      (:corner (let ((center (destructuring-bind (left top right bottom) *frame*
                               (p! (/ (+ left right) 2) (/ (+ top bottom) 2) 0))))
                 (setf *before-drag* (table-snapshot)
                       *drag* (list :resize (take-pose (table-shapes)) center
                                    (max 5.0 (p-dist center (p! x y 0)))))))
      (:panel nil)
      (t (let ((arrow (and (not navigating?) (arrow-at x y)))
               (ring (ring-at x y)))    ;also with SHIFT, which snaps
           (cond (ring
                  (setf *before-drag* (table-snapshot)
                        *drag* (list :turn ring (take-pose (table-shapes)) 0.0)))
                 (arrow
                  (setf *before-drag* (table-snapshot)
                        *drag* (list :arrow arrow)))
                 ((and navigating? (not (eq navigating? :shift)))
                  (setf *drag* (list :pan)))
                 (t (setf *pending-pick* (list x y (eq navigating? :shift))
                          *drag* (list :picking)))))))))

(defvar *last-click* nil)      ;(shape . time), to notice double clicks

(defun double-click? (shape)
  (let ((now (get-internal-real-time)))
    (prog1 (and *last-click* (eq shape (car *last-click*))
                (< (- now (cdr *last-click*)) (* 0.4 internal-time-units-per-second)))
      (setf *last-click* (cons shape now)))))

(defun shape-clicked (shape adding?)
  "The mouse was pressed on SHAPE, or on the empty paper if it is NIL."
  (let ((holding? (eq (first *drag*) :picking)) ;false if already let go
        (members (when shape (members-of shape))))
    (cond ((and adding? shape)          ;SHIFT: add to the selection, or take away
           (select-these (if (is-selected? shape)
                             (set-difference (table-shapes) members)
                             (union (table-shapes) members)))
           (setf *drag* nil))
          (adding? (when holding? (setf *drag* (list :pan))))
          ((null shape)
           (if holding? (setf *drag* (list :paper nil)) (select-these '())))
          (t (let ((clicked (if (double-click? shape) (list shape) members)))
               ;; Pressing may start a drag of everything selected. Only a click
               ;; without movement picks just this shape, or this part of a group.
               (cond ((not holding?) (select-these clicked))
                     (t (unless (is-selected? shape) (select-these members))
                        (setf *before-drag* (table-snapshot)
                              *drag* (list :body nil clicked)))))))))

(defun move-shape (dx dy axis)
  "Move the selected shapes by a mouse movement: along one arrow, or along the paper."
  (let ((shapes (table-shapes)))
    (when (and shapes *arrows*)
      (destructuring-bind (length center tip-x tip-y tip-z) *arrows*
        (flet ((on-screen (tip) ;pixels per world unit
                 (values (/ (- (p:x tip) (p:x center)) length)
                         (/ (- (p:y tip) (p:y center)) length)))
               (move (x y z)
                 (let* ((by (p! x y z)) (size (p:length by)))
                   (when (> size 0)
                     (drag-changes-scene)
                     (dolist (s shapes)
                       (translate-by s (if (> size 1.5) (p:scale by (/ 1.5 size)) by)))))))
          (if axis
              (multiple-value-bind (a b) (on-screen (elt (list tip-x tip-y tip-z) axis))
                (let ((amount (/ (+ (* dx a) (* dy b)) (max 1.0 (+ (* a a) (* b b))))))
                  (move (if (= axis 0) amount 0) (if (= axis 1) amount 0) (if (= axis 2) amount 0))))
              (multiple-value-bind (a b) (on-screen tip-x)
                (multiple-value-bind (c d) (on-screen tip-z)
                  (let ((det (- (* a d) (* b c))))
                    (when (> (abs det) 20) ;paper not seen edge-on
                      (move (/ (- (* dx d) (* dy c)) det)
                            0
                            (/ (- (* dy a) (* dx b)) det))))))))))))

(defun table-move (x y dx dy)
  (case (first *drag*)
    (:slider (when (typep (table-shape) 'specimen)
               (destructuring-bind (key left width) (rest *drag*)
                 (move-slider key left width x))))
    (:arrow (move-shape dx dy (second *drag*)))
    (:body (setf (second *drag*) t)
     (move-shape dx dy nil))
    (:turn (turn-shape x y dx dy))
    (:resize (resize-shape x y))
    (:pan (pan-view dx dy))
    (:paper (setf (second *drag*) t)
     (do-3d-navigation x y dx dy))))

(defun table-release (x y)
  (case (first *drag*)
    (:new (if (hit-at x y)              ;clicked, or dropped back on the tray
              (place-specimen (make-specimen (second *drag*) '()))
              (setf *pending-drop* (list (second *drag*) x y))))
    (:body (when (and (third *drag*) (not (second *drag*)))
             (select-these (third *drag*))))
    (:paper (unless (second *drag*) (select-only nil))))
  (setf *drag* nil
        *before-drag* nil
        *drag-center* nil))

(defun pan-view (dx dy)
  "Slide the view by this many window units, so the paper follows the mouse."
  (let ((size (/ (* 2 (tan (radians 22.5)) (abs *cam-fwd-dist*)) (second *window-size*))))
    (flet ((slide (value by) (coerce (clamp (+ value (* size by)) -100.0 100.0) 'single-float)))
      (setf *cam-side-dist* (slide *cam-side-dist* dx)
            *cam-up-dist* (slide *cam-up-dist* (- dy))))))

(defun table-pan-button (pressed?)
  "The right or middle mouse button moves the view, wherever the mouse is."
  (cond ((not pressed?) (when (eq (first *drag*) :pan) (setf *drag* nil)))
        ((not (or *drag* *ask*)) (setf *drag* (list :pan)))))

(defun table-zoom (amount)
  (setf *cam-fwd-dist* (clamp (* *cam-fwd-dist* (expt 0.9 amount)) -80.0 -1.5)))

;;;; keyboard ------------------------------------------------------------------

(defmethod key-down :around ((self scene-view) key mod-keys)
  (cond (*table-on?*
         (let ((control? (or (member :control mod-keys) (member :super mod-keys))))
           (cond (*ask* (when (eq key :escape) (setf *ask* nil)))
                 ((and *typing?* control? (eq key :v)) (paste-typed))
                 ((and *typing?* (not control?)) (typing-key key))
                 ((and control? (eq key :s)) (if (member :shift mod-keys) (save-as) (save-scene)))
                 ((and control? (eq key :o)) (open-scene))
                 ((and control? (eq key :e)) (export-scene))
                 ((eq key :tab) (setf *table-on?* nil) (show-menu self))
                 ((and control? (or (eq key :y) (and (eq key :z) (member :shift mod-keys)))) (redo))
                 ((and control? (eq key :z)) (undo))
                 ((and control? (eq key :d)) (copy-selected))
                 ((and control? (eq key :g)) (if (member :shift mod-keys) (ungroup-selected) (group-selected)))
                 ((and control? (eq key :a)) (select-these (all-shapes)))
                 ((member key '(:delete :backspace)) (delete-selected))
                 ((eq key :escape) (if *choosing-page?* (setf *choosing-page?* nil) (select-only nil)))
                 ((and control? (eq key :n)) (new-page))
                 ((member key '(:enter :kp-enter)) (start-typing))
                 ((eq key :left) (pan-view 40 0))
                 ((eq key :right) (pan-view -40 0))
                 ((eq key :up) (pan-view 0 40))
                 ((eq key :down) (pan-view 0 -40))
                 ((eq key :space) (call-next-method)))))
        ((and (eq key :tab) (not *ui-keyboard-focus*)
              (menu self) (is-visible? (menu self))
              (= 1 (length (command-tables self))))
         (call-next-method)             ;hides the menu
         (setf *table-on?* t))
        (t (call-next-method))))

;;;; things that need the 3D view ----------------------------------------------

(defun window-point (point)
  "Where a 3D point is in the window, y going down."
  (let ((q (world-to-screen-coordinates point)))
    (p! (p:x q) (- (second *window-size*) (p:y q)) 0)))

(defun ray-under (x y)
  (gl-get-picking-ray-coords x (- (second *window-size*) y)))

(defun shape-under (x y)
  (multiple-value-bind (from to) (ray-under x y)
    (first (intersect-shapes (make-instance 'ray :from from :to to)
                             (make-instance 'selection-cone
                                            :from from :to to
                                            :angle *object-picking-selection-cone-angle*)
                             (children-as-list (shape-root (table-scene)))))))

(defun paper-under (x y)
  "The point of the paper (y = 0) under the mouse, or NIL if it is too far away."
  (multiple-value-bind (from to) (ray-under x y)
    (let ((fall (- (p:y from) (p:y to))))
      (when (/= fall 0)
        (let* ((f (/ (p:y from) fall))
               (p (p:lerp from to (coerce (clamp f 0 1) 'single-float))))
          (when (and (< 0 f 1) (< (p:length p) 20))
            (p! (p:x p) 0 (p:z p))))))))

(defun outline-points (shape lo hi)
  "Points in 3D that show how much of the screen SHAPE covers."
  (if (typep shape 'specimen)
      (let ((step (ceiling (length (points shape)) 300)) ;a sample is enough
            (matrix (transform-matrix (transform shape))))
        (loop for i below (length (points shape)) by step
              collect (transform-point (aref (points shape) i) matrix)))
      (loop for x in (list (p:x lo) (p:x hi))
            append (loop for y in (list (p:y lo) (p:y hi))
                         append (loop for z in (list (p:z lo) (p:z hi))
                                      collect (p! x y z))))))

(defun screen-frame (s)
  (multiple-value-bind (lo hi) (get-bounds-world s)
    (let ((points (mapcar #'window-point (outline-points s lo hi))))
      (list (reduce #'min points :key #'p:x) (reduce #'min points :key #'p:y)
            (reduce #'max points :key #'p:x) (reduce #'max points :key #'p:y)))))

(defun table-update-3d ()
  "Called on every frame while the 3D camera is active."
  (when *file-answer* (funcall (shiftf *file-answer* nil)))
  (when *pending-drop*
    (destructuring-bind (kind x y) (shiftf *pending-drop* nil)
      (place-specimen (make-specimen kind '()) (or (paper-under x y) (free-spot)))))
  (when *pending-pick*
    (destructuring-bind (x y adding?) (shiftf *pending-pick* nil)
      (shape-clicked (shape-under x y) adding?)))
  (let ((shapes (table-shapes)))
    (if (null shapes)
        (setf *frame* nil *arrows* nil *rings* nil *part-frames* '())
        (progn
          (setf *part-frames* (mapcar #'screen-frame shapes))
          (let* ((center (or *drag-center* (selection-center shapes)))
                 (eye (gl-get-camera-position))
                 (length (* 0.12 (p-dist center eye))))
            (setf *rings*
                  (when (and (eq *mode* :turn) (every (lambda (s) (typep (transform s) 'euler-transform)) shapes))
                    (loop for (side up) in (list (list +y-axis+ +z-axis+) (list +z-axis+ +x-axis+)
                                                 (list +x-axis+ +y-axis+))
                          collect (loop for i to 48
                                        for a = (coerce (* i (/ pi 24)) 'single-float)
                                        for p = (p:+ center
                                                     (p:+ (p:scale side (* 1.15 length (cos a)))
                                                          (p:scale up (* 1.15 length (sin a)))))
                                        collect (cons (window-point p)
                                                      (<= (p-dist p eye) (p-dist center eye)))))))
            (setf *frame* (list (reduce #'min *part-frames* :key #'first) (reduce #'min *part-frames* :key #'second)
                                (reduce #'max *part-frames* :key #'third) (reduce #'max *part-frames* :key #'fourth))
                  *arrows* (list* length (window-point center)
                                  (loop for axis in (list +x-axis+ +y-axis+ +z-axis+)
                                        collect (window-point (p:+ center (p:scale axis length))))))
            ;; room for arrows or rings, the same for both so that nothing jumps
            (let* ((middle (second *arrows*))
                   (r (* 1.2 (loop for tip in (cddr *arrows*) maximize (p-dist tip middle)))))
              (destructuring-bind (left top right bottom) *frame*
                (setf *reach* (list (min left (- (p:x middle) r)) (min top (- (p:y middle) r))
                                    (max right (+ (p:x middle) r)) (max bottom (+ (p:y middle) r)))))))))))

;;;; drawing -------------------------------------------------------------------

(defun hot (x y w h &rest action)
  (push (list* x y w h action) *new-hits*))

(defun mouse-over? (x y w h)
  (and (null *drag*)
       (<= x *current-mouse-pos-x* (+ x w)) (<= y *current-mouse-pos-y* (+ y h))))

(defun draw-outline (points color line-width)
  (gl-set-color color)
  (gl:line-width (* line-width (monitor-scale *drawing-settings*)))
  (gl:begin :line-loop)
  (loop for (x y) in points do (gl:vertex x y))
  (gl:end))

(defun draw-area (points fill &optional line (line-width 1))
  (when fill
    (gl-set-color fill)
    (gl:polygon-mode :front-and-back :fill)
    (gl:begin :polygon)
    (loop for (x y) in points do (gl:vertex x y))
    (gl:end))
  (when line (draw-outline points line line-width)))

(defun circle-points (x y r &optional (from 0) (to 360) (n 28))
  (loop for i to n
        for a = (radians (lerp (/ i n) from to))
        collect (list (+ x (* r (cos a))) (+ y (* r (sin a))))))

(defun card-points (x y w h &optional (r 9))
  (append (circle-points (+ x w (- r)) (+ y h (- r)) r 0 90 6)
          (circle-points (+ x r) (+ y h (- r)) r 90 180 6)
          (circle-points (+ x r) (+ y r) r 180 270 6)
          (circle-points (+ x w (- r)) (+ y r) r 270 360 6)))

(defun draw-label (x y text &key (color :ink) (align :left))
  (let ((w (ui-text-width text)))
    (render-text (ecase align (:left x) (:center (- x (/ w 2))) (:right (- x w))) y text
                 :color (theme-text-color color))))

(defun draw-button (x y w text fn &optional (enabled? t))
  (let ((h 30))
    (draw-area (card-points x y w h)
               (theme-color (if (and enabled? (mouse-over? x y w h)) :field :bar))
               (theme-color :ink (if enabled? 1.0 0.3)))
    (draw-label (+ x (/ w 2)) (+ y 20) text :align :center :color (if enabled? :ink :faint))
    (if enabled? (hot x y w h :button fn) (hot x y w h :panel))))

(defun draw-icon (kind x y)
  (let ((ink (theme-color :ink)) (wing (theme-color :wing)))
    (ecase kind
      (:ball (draw-area (circle-points x y 16) wing ink 2))
      (:ring (draw-area (circle-points x y 17) wing ink 2)
       (draw-area (circle-points x y 7) (theme-color :bar) ink 2))
      (:cone (draw-area (list* (list x (- y 18)) (circle-points x (- y 12) 29 61 119 8)) wing ink 2))
      (:box
       (flet ((at (&rest xys) (loop for (a b) on xys by #'cddr collect (list (+ x a) (+ y b)))))
         (draw-area (at -15 -8 0 -17 15 -8 15 9 0 18 -15 9) wing ink 2)
         (draw-area (at -15 -8 0 1 15 -8 0 1 0 18 0 1) nil ink 2))))))

(defun draw-arrows ()
  (destructuring-bind (length center . tips) *arrows*
    (declare (ignore length))
    (loop for tip in tips
          for name in '(:axis-x :axis-y :axis-z)
          for i from 0
          for dx = (- (p:x tip) (p:x center))
          for dy = (- (p:y tip) (p:y center))
          for size = (sqrt (+ (* dx dx) (* dy dy)))
          for held? = (or (equal *drag* (list :arrow i))
                          (and (null *drag*) (eql i (arrow-at *current-mouse-pos-x* *current-mouse-pos-y*))))
          when (> size 12)
            do (let* ((ux (/ dx size)) (uy (/ dy size)) (half (if held? 3.5 2.2))
                      (bx (- (p:x tip) (* 12 ux))) (by (- (p:y tip) (* 12 uy)))
                      (color (theme-color name)))
                 (flet ((off (x y k) (list (- x (* k uy)) (+ y (* k ux)))))
                   (draw-area (list (off (p:x center) (p:y center) half) (off bx by half)
                                    (off bx by (- half)) (off (p:x center) (p:y center) (- half)))
                              color)
                   (draw-area (list (off bx by 7) (list (p:x tip) (p:y tip)) (off bx by -7))
                              color color))))))

(defun draw-rings ()
  (let ((held (if (eq (first *drag*) :turn)
                  (second *drag*)
                  (and (null *drag*) (ring-at *current-mouse-pos-x* *current-mouse-pos-y*)))))
    (loop for front-now in '(nil t)     ;the far halves first
          do (loop for ring in *rings*
                   for name in '(:axis-x :axis-y :axis-z)
                   for axis from 0
                   do (gl-set-color (theme-color name (if front-now 1.0 0.3)))
                      (gl:line-width (* (if (eql axis held) 5 3) (monitor-scale *drawing-settings*)))
                      (gl:begin :lines)
                      (loop for ((p . front?) (q . nil)) on ring
                            while q
                            when (eq front? front-now)
                              do (gl:vertex (p:x p) (p:y p)) (gl:vertex (p:x q) (p:y q)))
                      (gl:end)))))

(defun draw-corners ()
  (destructuring-bind (left top right bottom) *frame*
    (loop for (x y) in (list (list (- left 6) (- top 6)) (list (+ right 6) (- top 6))
                             (list (- left 6) (+ bottom 6)) (list (+ right 6) (+ bottom 6)))
          do (draw-area (circle-points x y (if (mouse-over? (- x 9) (- y 9) 18 18) 7 5))
                        (theme-color :paper) (theme-color :selection) 2)
             (hot (- x 9) (- y 9) 18 18 :corner))))

(defun draw-mode-switch (lowest)
  (destructuring-bind (left top right bottom) *reach*
    (declare (ignore top))
    (let ((x (clamp (- (/ (+ left right) 2) 73) 10 (- (first *window-size*) 156)))
          (y (clamp (+ bottom 18) 56 (- lowest 30))))
      (loop for (mode label) in '((:move "Move") (:turn "Turn"))
            for bx from x by 76
            do (let ((mode mode))
                 (draw-button bx y 70 label (lambda () (setf *mode* mode)))
                 (when (eq mode *mode*)
                   (draw-area (card-points bx y 70 30) (theme-color :title) (theme-color :ink))
                   (draw-label (+ bx 35) (+ y 20) label :align :center :color :paper)))))))

(defun draw-drag-hint ()
  "A small label by the mouse while turning."
  (when (eq (first *drag*) :turn)
    (let* ((text (format nil "~d deg~:[ (SHIFT: steps)~;~]" (turn-shown (fourth *drag*)) (snapping?)))
           (w (+ 20 (ui-text-width text)))
           (x (- *current-mouse-pos-x* (/ w 2))) (y (- *current-mouse-pos-y* 48)))
      (draw-area (card-points x y w 26) (theme-color :title))
      (draw-label (+ x 10) (+ y 18) text :color :paper))))

(defun draw-slider (s setting x y w)
  (destructuring-bind (key label lo hi &rest more) setting
    (declare (ignore more))
    (let* ((value (getf (settings s) key))
           (knob (+ x (* w (clamp (/ (- value lo) (- hi lo) 1.0) 0.0 1.0))))
           (track (+ y 24)))
      (draw-label x (+ y 13) label)
      (draw-label (+ x w) (+ y 13) (short-number value) :align :right)
      (draw-area (card-points x (- track 2) w 5 2) (theme-color :grid))
      (when (> (- knob x) 4)
        (draw-area (card-points x (- track 2) (- knob x) 5 2) (theme-color :title 0.6)))
      (draw-area (circle-points knob track 7.5) (theme-color :title) (theme-color :title))
      (hot (- x 8) (- track 11) (+ w 16) 22 :slider key x w))))

(defun panel-corner (w h lowest)
  (let ((place (destructuring-bind (left top right bottom) *reach*
                 (declare (ignore bottom))
                 (list (cond ((< (+ right 20 w 10) (first *window-size*)) (+ right 20))
                             ((> (- left 20 w) 10) (- left 20 w))
                             (t (- (first *window-size*) w 10)))
                       top))))
    (unless (and *panel-place* (member (first *drag*) '(:slider :turn :resize)))
      (setf *panel-place* place))
    (list (max 10 (first *panel-place*))
          (max 56 (min (second *panel-place*) (- lowest h))))))

(defun wrap-line (line size)
  "LINE cut at spaces into lines of at most SIZE letters; the later ones are indented."
  (let ((cut (and (> (length line) size)
                  (position #\Space line :from-end t :end (1+ size)))))
    (if (and cut (find #\Space line :end cut :test #'char/=))
        (cons (subseq line 0 cut)
              (wrap-line (format nil "    ~a" (string-left-trim " " (subseq line cut))) size))
        (list line))))

(defun fit-code (lines width room)
  "LINES of code made to fit in WIDTH, and in as many lines as there is ROOM for."
  (let* ((size (floor width (ui-text-width "x")))
         (wrapped (loop for line in lines append (wrap-line line size)))
         (most (max 1 (floor room 18))))
    (if (<= (length wrapped) most)
        wrapped
        (append (subseq wrapped 0 (1- most)) (list "  ...")))))

(defun draw-panel (s lowest)
  (let* ((specimen? (typep s 'specimen))
         (sliders (when specimen?
                    (remove-if (lambda (setting) (and (setting-more? setting) (not *show-more?*)))
                               (kind-settings (kind s)))))
         (w 252) (inner (- w 32))
         (h (+ 38 (* 40 (length sliders)) (if specimen? 34 0) 42)) ;without the code
         (code (when (and specimen? *show-more?*)
                 (fit-code (specimen-code-lines s) (- inner 12) (- lowest 56 h 12))))
         (h (if code (+ h 12 (* 18 (length code))) h)))
    (destructuring-bind (x y) (panel-corner w h lowest)
      (hot x y w h :panel)
      (draw-area (card-points x y w h 12) (theme-color :paper 0.96) (theme-color :ink))
      (draw-label (+ x 16) (+ y 25) (if specimen? (kind-label (kind s)) (string (name s))))
      (when specimen?
        (let* ((text (if *show-more?* "less" "more...")) (tw (ui-text-width text)))
          (draw-label (+ x 16 inner) (+ y 25) text :align :right :color :title)
          (hot (+ x 8 inner (- tw)) (+ y 6) (+ tw 16) 28
               :button (lambda () (setf *show-more?* (not *show-more?*))))))
      (let ((left (+ x 16)) (row (+ y 38)))
        (dolist (setting sliders)
          (draw-slider s setting left row inner)
          (incf row 40))
        (when specimen?
          (draw-swatches (list s) left row inner)
          (incf row 34))
        (when code
          (draw-area (card-points left (+ row 2) inner (+ 8 (* 18 (length code))) 6) (theme-color :bar 0.7))
          (loop for line in code
                for ty from (+ row 18) by 18
                do (draw-label (+ left 6) ty line))
          (incf row (+ 12 (* 18 (length code)))))
        (let ((bw (/ (- inner 10) 2)))
          (when specimen? (draw-button left (+ row 4) bw "Copy" #'copy-selected))
          (draw-button (+ left bw 10) (+ row 4) bw "Delete" #'delete-selected))))))

(defun draw-swatches (shapes left row inner)
  (loop for hue in *swatches*
        for cx from (+ left 11) by (/ (- inner 22) (1- (length *swatches*)))
        do (let ((hue hue))
             (when (every (lambda (s) (= hue (hue s))) shapes) ;ring around the chosen one
               (draw-area (circle-points cx (+ row 15) 13) (theme-color :ink))
               (draw-area (circle-points cx (+ row 15) 11.5) (theme-color :paper)))
             (draw-area (circle-points cx (+ row 15) 9.5) (hex-color hue) (theme-color :ink))
             (hot (- cx 13) (+ row 2) 26 26
                  :button (lambda ()
                            (unless (every (lambda (s) (= hue (hue s))) shapes)
                              (remember)
                              (dolist (s shapes)
                                (setf (hue s) hue)
                                (rebuild s))))))))

(defun draw-several-panel (shapes lowest)
  "The panel for a group, or for several shapes picked with SHIFT."
  (let* ((w 252) (inner (- w 32)) (h 148) (group? (selected-group?))
         (specimens? (every (lambda (s) (typep s 'specimen)) shapes)))
    (destructuring-bind (x y) (panel-corner w h lowest)
      (let ((left (+ x 16)) (bw (/ (- inner 10) 2)))
        (hot x y w h :panel)
        (draw-area (card-points x y w h 12) (theme-color :paper 0.96) (theme-color :ink))
        (draw-label left (+ y 25) (format nil "~:[~d shapes~;Group of ~d~]" group? (length shapes)))
        (if group?
            (draw-button left (+ y 38) inner "Ungroup" #'ungroup-selected)
            (draw-button left (+ y 38) inner "Group" #'group-selected (can-group?)))
        (when specimens? (draw-swatches shapes left (+ y 72) inner))
        (draw-button left (+ y 108) bw "Copy" #'copy-selected specimens?)
        (draw-button (+ left bw 10) (+ y 108) bw "Delete" #'delete-selected)))))

(defun tray-hint ()
  (cond ((selected-group?) "Double-click a part to change only that part")
        ((and (table-shapes) (rest (all-shapes))) "SHIFT+click to pick several shapes")
        (t "Drag a shape onto the paper")))

(defun draw-tray (tray-y)
  (let* ((cell 104) (w (+ 32 (* cell (length *kinds*)))) (h 98)
         (x (/ (- (first *window-size*) w) 2)))
    (hot x tray-y w h :panel)
    (draw-area (card-points x tray-y w h 14) (theme-color :bar 0.96) (theme-color :ink))
    (draw-label (+ x (/ w 2)) (+ tray-y 20) (tray-hint) :align :center :color :title)
    (loop for (kind label) in *kinds*
          for cx from (+ x 16 (/ cell 2)) by cell
          do (when (mouse-over? (- cx 46) (+ tray-y 26) 92 68)
               (draw-area (card-points (- cx 46) (+ tray-y 26) 92 68) (theme-color :field)))
             (draw-icon kind cx (+ tray-y 51))
             (draw-label cx (+ tray-y 87) label :align :center)
             (hot (- cx 46) (+ tray-y 26) 92 68 :new kind))))

(defun draw-view-help ()
  (destructuring-bind (w h) *window-size*
    (when (> (- w 448) 520)             ;enough room beside the tray
      (loop for line in '("Drag paper: look around" "Right-drag, arrows: move" "Scroll: zoom")
            for y from (- h 98) by 19
            do (draw-label 20 y line :color :title))
      (draw-button 20 (- h 44) 120 "Center view" #'init-view-camera)
      (unless *typing?* (draw-button (- w 140) (- h 44) 120 "Type code" #'start-typing)))))

(defun draw-note ()
  (when (and *note* (> (get-internal-real-time) (cdr *note*))) (setf *note* nil))
  (when *note*
    (let* ((tw (ui-text-width (car *note*))) (x (/ (- (first *window-size*) tw) 2)))
      (draw-area (card-points (- x 16) 54 (+ tw 32) 30 15) (theme-color :title))
      (draw-label x 74 (car *note*) :color :paper))))

(defun draw-question ()
  (destructuring-bind (text . buttons) *ask*
    (let* ((w (max 400 (+ 22 (* 125 (length buttons))))) (h 116) (x (/ (- (first *window-size*) w) 2)) (y (- (/ (second *window-size*) 2) 130))
           (bw (/ (- w 32 (* 10 (1- (length buttons)))) (length buttons))))
      (hot 0 0 (first *window-size*) (second *window-size*) :panel) ;nothing else can be clicked
      (draw-area (list '(0 0) (list (first *window-size*) 0) *window-size* (list 0 (second *window-size*)))
                 (theme-color :paper 0.6))
      (draw-area (card-points x y w h 14) (theme-color :paper) (theme-color :ink) 2)
      (draw-label (+ x (/ w 2)) (+ y 40) text :align :center)
      (loop for (label fn) in buttons
            for bx from (+ x 16) by (+ bw 10)
            do (let ((fn fn))
                 (draw-button bx (+ y 68) bw label (lambda () (setf *ask* nil) (funcall fn))))))))

(defun draw-table ()
  (setf *new-hits* '())
  (destructuring-bind (w h) *window-size*
    (let* ((tray-y (- h 112)) (shapes (table-shapes))
           (floor (- tray-y (typing-room)))) ;where the space for everything else ends
      (when (and shapes *frame*)
        (when (and (rest shapes) (not (selected-group?))) ;show which ones are picked
          (loop for (left top right bottom) in *part-frames*
                do (draw-outline (card-points (- left 2) (- top 2) (+ 4 (- right left)) (+ 4 (- bottom top)) 4)
                                 (theme-color :selection 0.5) 1)))
        (destructuring-bind (left top right bottom) *frame*
          (draw-outline (card-points (- left 6) (- top 6) (+ 12 (- right left)) (+ 12 (- bottom top)) 6)
                        (theme-color :selection) 2))
        (if (eq *mode* :turn) (draw-rings) (draw-arrows))
        (when (every (lambda (s) (typep s 'specimen)) shapes) (draw-corners))
        (unless (or *ask* *drag* *choosing-page?*) (draw-mode-switch (- floor 10))))
      (draw-label 20 34 (if *scene-file*
                            (format nil "MOTHFORM - ~a" (pathname-name *scene-file*))
                            "MOTHFORM"))
      (draw-button (- w 540) 14 76 "New" #'new-page (all-shapes))
      (draw-button (- w 456) 14 76 "Open" #'open-scene)
      (draw-button (- w 372) 14 76 "Save" #'save-scene)
      (draw-button (- w 288) 14 76 "Export" #'export-scene)
      (draw-button (- w 180) 14 76 "Undo" #'undo *undo*)
      (draw-button (- w 96) 14 76 "Redo" #'redo *redo*)
      (draw-tray tray-y)
      (draw-view-help)
      (when *typing?* (draw-typing-box tray-y))
      (when (and shapes *frame* (not *ask*) (not (pages-shown?)))
        (if (rest shapes)
            (draw-several-panel shapes (- floor 10))
            (draw-panel (first shapes) (- floor 10))))
      (draw-drag-hint)
      (when (pages-shown?) (draw-pages floor))
      (draw-note)
      (when *ask* (draw-question))
      (when (eq (first *drag*) :new)
        (draw-icon (second *drag*) *current-mouse-pos-x* *current-mouse-pos-y*))))
  (setf *hits* *new-hits*))
