;;;; Makes the MOTHFORM program inside the Flatpak build. See make-flatpak.sh.
;;;; It is loaded from where it will be installed, so it finds its font and examples there.

(load "lisp-libraries/bundle.lisp")
(asdf:load-asd #p"/app/share/mothform/kons-9.asd")
(asdf:load-system "kons-9")

(sb-ext:save-lisp-and-die "/app/bin/mothform"
                          :executable t
                          :save-runtime-options t ;the program gets all the arguments
                          :toplevel (lambda ()
                                      (sb-ext:disable-debugger)
                                      (kons-9::run)
                                      (sb-ext:exit :abort t)))
