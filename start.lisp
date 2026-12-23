;;;; MOTHFORM (a fork of kons-9) -- opens the 3D window AND keeps a live prompt in the terminal.
;;;; Run from this folder with:   sbcl --load start.lisp

#-quicklisp (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(asdf:load-asd (merge-pathnames "kons-9.asd" *load-truename*))
(ql:quickload "kons-9" :silent t)

(in-package :kons-9)

(defun live-prompt ()
  "Read, evaluate and print forms until end of input. Errors are shown, not fatal."
  (let ((*package* (find-package :kons-9))
        (eof (gensym)))
    ;; the window needs a moment to appear before the scene can be changed
    (loop until *scene-view* do (sleep 0.1))
    (sleep 0.5)
    (format t "~&Ready. Type Lisp here; close the window to quit.~%")
    (loop
      (format t "~&mothform> ")
      (finish-output)
      (handler-case
          (let ((form (read *standard-input* nil eof)))
            (when (eq form eof) (return))
            (format t "~&~S~%" (eval form)))
        (reader-error (e)
          (clear-input)                 ;drop the rest of a mistyped line
          (format t "~&Could not read that: ~A~%" e))
        (error (e)
          (format t "~&Error: ~A~%" e))))))

(sb-thread:make-thread #'live-prompt :name "live prompt")
(run)
(sb-ext:exit :abort t)
