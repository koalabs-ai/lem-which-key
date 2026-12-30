;; sbcl --non-interactive --load <lem>/.qlot/setup.lisp --load scripts/test.lisp
;; a folder of its own, so that the tests do not fill your list of recent files
(setf (uiop:getenv "LEM_HOME")
      (namestring (ensure-directories-exist
                   (merge-pathnames "lem-tests/" (uiop:temporary-directory)))))
(funcall (intern "QUICKLOAD" :ql) '(:lem :lem-fake-interface :rove) :silent t)
(asdf:load-asd (merge-pathnames "../lem-which-key.asd" *load-truename*))
(asdf:load-system :lem-which-key/tests)
(let ((passed (uiop:symbol-call :rove :run-suite :lem-which-key/tests)))
  (format t "~&RESULT ~:[FAILED~;PASSED~]~%" passed)
  (uiop:quit (if passed 0 1)))
