(defpackage :lem-which-key/tests
  (:use :cl :rove :lem-which-key)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-which-key/tests)

;; messages on screen start a timer, and the fake screen has no timer service
(defclass quiet-timers (lem/common/timer:timer-manager) ())
(defmethod lem/common/timer:send-timer-notification ((manager quiet-timers) continue)
  (declare (ignore continue)))

(defmacro with-text ((buffer text) &body body)
  "Run BODY in a new buffer with TEXT; a | in it is where the cursor goes."
  `(lem/common/timer:with-timer-manager (make-instance 'quiet-timers)
     (with-fake-interface ()
       (setf (lem:current-buffer) (lem:window-buffer (lem:current-window)))
       (let ((,buffer (lem:make-buffer (symbol-name (gensym "TEST")))) (text ,text))
         (declare (ignorable ,buffer))
         (lem:switch-to-buffer ,buffer)
         (lem:insert-string (lem:current-point) (remove #\| text :count 1))
         (lem:move-to-position (lem:current-point) (1+ (or (position #\| text) (length text))))
         ,@body))))

(defun content (buffer)
  (lem:points-to-string (lem:buffer-start-point buffer) (lem:buffer-end-point buffer)))

(defun key (name) (first (lem-core::parse-keyspec name)))

(defun typing (command &rest keys)
  "Run COMMAND as if KEYS were typed after it."
  (let ((lem-core::*unread-keys* (mapcar #'key keys)))
    (handler-case (funcall command) (lem:editor-abort () :cancelled))))

(defun row (text bindings) (find text bindings :key #'first :test #'string=))

(deftest what-follows-a-prefix
  (with-text (buffer "")
    (lem:define-key lem:*global-keymap* "C-c z a" 'lem:next-line)
    (lem:define-key lem:*global-keymap* "C-c z b c" 'lem:previous-line)
    (let ((bindings (lem-which-key::bindings (lem-core::parse-keyspec "C-c z"))))
      (ok (= 2 (length bindings)))
      (ok (equal '("a" "next-line" nil) (row "a" bindings)))
      (ok (equal '("b" "1 more" t) (row "b" bindings))))
    (let ((*labels* '(("C-c z b" . "a name"))))
      (ok (equal "a name" (second (row "b" (lem-which-key::bindings (lem-core::parse-keyspec "C-c z")))))))
    (testing "only the start of a longer key opens the list"
      (ok (lem-which-key::prefix-keys-p (lem-core::parse-keyspec "C-x")))
      (ok (not (lem-which-key::prefix-keys-p (lem-core::parse-keyspec "C-n"))))
      (ok (not (lem-which-key::prefix-keys-p nil))))
    (testing "C-x has the usual commands"
      (ok (equal "find-file" (second (row "C-f" (lem-which-key::bindings (lem-core::parse-keyspec "C-x")))))))))

(deftest pages
  (let ((items (loop :for i :from 1 :to 40 :collect (list (princ-to-string i) "some-command" nil))))
    (ok (= 1 (length (lem-which-key::layout items 200 10))))
    (ok (< 1 (length (lem-which-key::layout items 40 5))))
    (testing "every key is on some page, once"
      (ok (= 40 (loop :for page :in (lem-which-key::layout items 60 5)
                      :sum (loop :for column :in page :sum (length (cddr column)))))))))

(deftest keys-for-the-pages
  (flet ((step-of (name) (lem-which-key::page-step (first (lem-core::parse-keyspec name)))))
    (ok (equal '(1 -1 1 nil) (mapcar #'step-of '("PageDown" "PageUp" "C-h" "3")))))
  (with-text (buffer "text")
    (testing "only a free key changes the page"
      (ok (lem-which-key::free-key-p (lem-core::parse-keyspec "C-x PageDown")))
      (ng (lem-which-key::free-key-p (lem-core::parse-keyspec "C-x C-h"))))
    (testing "a list with pages says how to change them"
      (let ((lem-which-key::*max-height* 0.1))
        (ok (< 1 (lem-which-key::show (lem-core::parse-keyspec "C-x"))))
        (ok (search "PageDown" (lem:buffer-text (lem:window-buffer lem-which-key::*window*))))
        (lem-which-key::hide)))))

(deftest open-and-close
  (with-text (buffer "text")
    (ok (= 1 (min 1 (lem-which-key::show (lem-core::parse-keyspec "C-x")))))
    (ok lem-which-key::*window*)
    (lem:redraw-display)
    (lem-which-key::hide)
    (ok (null lem-which-key::*window*))))
