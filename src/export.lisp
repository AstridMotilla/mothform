(in-package #:kons-9)

;;;; MOTHFORM: export ==========================================================
;;;;
;;;; Picture   .png  what you see, without buttons and frames
;;;; 3D file   .obj  shapes with names and colors, for Blender and others
;;;; 3D print  .stl  one solid model, 1 unit on the paper = 1 cm

(defun solid-shapes ()
  (remove-if-not (lambda (s) (and (typep s 'polyhedron) (is-visible? s) (plusp (length (faces s)))))
                 (all-shapes)))

(defun report-export (path left-out)
  (if (plusp left-out)
      (note "Exported, but without ~d shape~:p from the old menus" left-out)
      (note "Exported ~a" (file-namestring path))))

;;;; picture -------------------------------------------------------------------

(defun take-picture ()
  "Called when a frame begins: draws the scene alone and saves it."
  (let ((path (shiftf *picture-path* nil))
        (selected (selection (table-scene))))
    (handler-case
        (destructuring-bind (w h) (glfw:get-framebuffer-size)
          (unwind-protect
               (progn
                 (clear-selection (table-scene)) ;no selection marks in the picture
                 (3d-setup-buffer)
                 (3d-setup-projection)
                 (3d-update-light-settings)
                 (draw (table-scene))
                 (3d-cleanup-render))
            (dolist (s (reverse selected)) (add-to-selection (table-scene) s)))
          (gl:pixel-store :pack-alignment 1)
          (let* ((pixels (gl:read-pixels 0 0 w h :rgb :unsigned-byte))
                 (row (* 3 w))
                 (data (make-array (* row h) :element-type '(unsigned-byte 8))))
            ;; OpenGL counts rows from the bottom, pictures from the top
            (dotimes (y h)
              (replace data pixels :start1 (* y row) :end1 (* (1+ y) row)
                                   :start2 (* (- h y 1) row)))
            (zpng:write-png (make-instance 'zpng:png :width w :height h :color-type :truecolor
                                                     :image-data data)
                            path :if-exists :supersede)
            (report-export path 0)))
      (error (e) (note "Could not save the picture")
        (format t "~&Could not save ~a: ~a~%" path e)))))

;;;; 3D files ------------------------------------------------------------------

(defun welded-mesh (s)
  "The points of S in the scene with doubles joined, its normals, and its faces as
lists of (point-number . normal-number). Without joining, seams would be cracks."
  (let* ((matrix (transform-matrix (transform s)))
         (spin (angles-matrix (turn-angles s)))
         (seen (make-hash-table :test 'equal))
         (points (make-array 0 :adjustable t :fill-pointer t))
         (numbers (map 'vector
                       (lambda (p)
                         (let ((key (mapcar (lambda (v) (round (+ v 0.0000317) 0.0001)) (point->list p))))
                           (or (gethash key seen)
                               (setf (gethash key seen)
                                     (vector-push-extend (transform-point p matrix) points)))))
                       (points s)))
         (faces (loop for face across (faces s)
                      for corners = (remove-duplicates
                                     (mapcar (lambda (i) (cons (aref numbers i) i)) face)
                                     :key #'car)
                      when (>= (length corners) 3) collect corners)))
    (values points
            (map 'vector (lambda (n) (transform-point n spin)) (point-normals s))
            faces)))

(defun shape-color (s)
  (if (plusp (length (point-colors s))) (aref (point-colors s) 0) (shading-color *drawing-settings*)))

(defun light-amount (v)
  "Screen color to amount of light, which is what 3D programs expect."
  (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4)))

(defun export-obj-file (path)
  (let* ((shapes (solid-shapes)) (materials '())
         (colors-path (make-pathname :type "mtl" :defaults path))
         (first-point 1) (first-normal 1))
    (flet ((material (s)
             (let* ((c (shape-color s))
                    (name (format nil "color_~(~{~2,'0x~}~)"
                                  (map 'list (lambda (v) (round (* 255 v))) (subseq c 0 3)))))
               (pushnew (list name c) materials :key #'first :test #'string=)
               name)))
      (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
        (format out "# Made with MOTHFORM~%mtllib ~a~%" (file-namestring colors-path))
        (loop for s in shapes
              for number from 1
              do (multiple-value-bind (points normals faces) (welded-mesh s)
                   (format out "o ~a_~d~%"
                           (if (typep s 'specimen) (kind-label (kind s)) "Shape") number)
                   (loop for p across points
                         do (format out "v ~,5f ~,5f ~,5f~%" (p:x p) (p:y p) (p:z p)))
                   (loop for n across normals
                         do (format out "vn ~,4f ~,4f ~,4f~%" (p:x n) (p:y n) (p:z n)))
                   (format out "usemtl ~a~%s 1~%" (material s))
                   (dolist (face faces)
                     (format out "f~:{ ~d//~d~}~%"
                             (loop for (p . n) in face
                                   collect (list (+ first-point p) (+ first-normal n)))))
                   (incf first-point (length points))
                   (incf first-normal (length normals))))))
    (with-open-file (out colors-path :direction :output :if-exists :supersede :external-format :utf-8)
      (loop for (name c) in (reverse materials)
            do (format out "newmtl ~a~%Kd ~{~,4f~^ ~}~%Ks 0 0 0~%d 1~%~%" name
                       (map 'list #'light-amount (subseq c 0 3)))))))

(defun export-stl-file (path)
  ;; printers call up "z" and measure in millimeters
  (let ((triangles '()))
    (dolist (s (solid-shapes))
      (multiple-value-bind (points normals faces) (welded-mesh s)
        (declare (ignore normals))
        (dolist (face faces)
          (loop with a = (car (first face))
                for (b c) on (mapcar #'car (rest face))
                while c do (push (mapcar (lambda (i)
                                           (let ((p (aref points i)))
                                             (p! (* 10 (p:x p)) (* -10 (p:z p)) (* 10 (p:y p)))))
                                         (list a b c))
                                 triangles)))))
    (setf triangles (nreverse triangles))
    (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (labels ((bytes (n count) (dotimes (i count) (write-byte (ldb (byte 8 (* 8 i)) n) out)))
               (point (p) (dolist (v (point->list p))
                            (bytes (ldb (byte 32 0) (sb-kernel:single-float-bits v)) 4))))
        (bytes 0 80)
        (bytes (length triangles) 4)
        (loop for (a b c) in triangles
              for n = (p:cross (p:- b a) (p:- c a))
              do (point (if (> (p:length n) 1e-12) (p:normalize n) n))
                 (point a) (point b) (point c)
                 (bytes 0 2))))))

;;;; choosing what to export ---------------------------------------------------

(defun export-with (type description writer)
  (choose-file t (lambda (path)
                   (with-file-type path type
                     (lambda (path)
                       (handler-case (funcall writer path)
                         (error (e) (note "Could not export")
                           (format t "~&Could not export ~a: ~a~%" path e))))))
               type description))

(defun export-3d (type description writer)
  (export-with type description
               (lambda (path)
                 (funcall writer path)
                 (report-export path (- (length (all-shapes)) (length (solid-shapes)))))))

(defun export-scene ()
  (if (null (all-shapes))
      (note "There is nothing to export yet")
      (ask "What do you want to make?"
           (list "Picture" (lambda () (export-with "png" "Pictures (*.png)"
                                                   (lambda (path) (setf *picture-path* path)))))
           (list "3D file" (lambda () (export-3d "obj" "3D files (*.obj)" #'export-obj-file)))
           (list "3D print" (lambda () (export-3d "stl" "3D print files (*.stl)" #'export-stl-file)))
           (list "Cancel" (constantly nil)))))
