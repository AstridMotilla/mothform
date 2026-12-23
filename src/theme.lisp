(in-package #:kons-9)

;;;; MOTHFORM theme: Moth Paper ================================================

;;; Every color of the program is here, as #xRRGGBB. Edit and restart, or try one
;;; live at the prompt:
;;;   (progn (setf (getf *theme* :paper) #xffffff) (set-theme-moth-paper))

(defparameter *theme*
  (list :paper     #xf4ecd8             ;background
        :ink       #x4a3728             ;lines, points and text
        :grid      #xdccfb4             ;ground plane
        :faint     #xb5a284             ;text of buttons that cannot be used now
        :wing      #xf0c08a             ;solid shapes (lighting darkens it)
        :axis-x    #xa8432f
        :axis-y    #x6b7a3a
        :axis-z    #x4a6a7c
        :selection #xc8452c             ;selected shapes and list rows
        :bar       #xe6d6b5             ;status bar and buttons
        :title     #x7a5a40             ;menu title bars
        :field     #xfbf6e9             ;text boxes
        :active    #xb9c48a))           ;status bar in interactive mode

(defparameter *theme-font-size* 14)

(defun theme-color (name &optional (alpha 1.0))
  (let ((hex (getf *theme* name)))
    (c! (/ (ldb (byte 8 16) hex) 255.0)
        (/ (ldb (byte 8 8) hex) 255.0)
        (/ (ldb (byte 8 0) hex) 255.0)
        alpha)))

(defun theme-text-color (name)
  "Text is drawn with colors packed as #xRRGGBBAA."
  (logior (ash (getf *theme* name) 8) #xff))
