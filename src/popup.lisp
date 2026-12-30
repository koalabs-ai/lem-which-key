(in-package :lem-which-key)

(defvar *delay* 0.5 "Seconds to wait before the list appears.")
(defvar *max-height* 0.35 "The most of the screen that the list may take.")

(define-attribute key-attribute (t :foreground :base0D :bold t))
(define-attribute command-attribute)
(define-attribute prefix-attribute (t :foreground :base0E :bold t))
(define-attribute separator-attribute (t :foreground :base03))

(defvar *enabled* nil)
(defvar *window* nil)
(defvar *page* 0)


(defun cut (text width)
  (if (<= (length text) width) text
      (concatenate 'string (subseq text 0 (max 0 (1- width))) "…")))

(defun layout (bindings width height)
  "Columns that fill WIDTH and at most HEIGHT rows.
Returns the pages; a page is a list of columns, and a column (KEY-WIDTH LABEL-WIDTH BINDING...)."
  (let ((columns (loop :while bindings
                       :collect (loop :repeat height :while bindings :collect (pop bindings))))
        (pages '()) (page '()) (used 0))
    (dolist (column columns)
      (let* ((keys (reduce #'max column :key (lambda (b) (string-width (first b)))))
             (labels (min 34 (reduce #'max column :key (lambda (b) (string-width (second b))))))
             (size (+ keys labels 6)))
        (when (and page (> (+ used size) width))
          (push (nreverse page) pages)
          (setf page '() used 0))
        (push (list* keys labels column) page)
        (incf used size)))
    (when page (push (nreverse page) pages))
    (nreverse pages)))

(defun rows-needed (bindings width height)
  "The fewest rows that show BINDINGS on one page, or HEIGHT."
  (or (loop :for rows :from 1 :to height
            :when (= 1 (length (layout bindings width rows))) :return rows)
      height))

(defun write-page (buffer page rows)
  (erase-buffer buffer)
  (with-point ((point (buffer-start-point buffer) :left-inserting))
    (dotimes (row rows)
      (dolist (column page)
        (destructuring-bind (key-width label-width &rest items) column
          (let ((item (nth row items)))
            (if (null item)
                (insert-string point (make-string (+ key-width label-width 6) :initial-element #\Space))
                (destructuring-bind (key label more) item
                  (let ((label (cut label label-width)))
                    (insert-string point (format nil " ~V@A" key-width key) :attribute 'key-attribute)
                    (insert-string point " → " :attribute 'separator-attribute)
                    (insert-string point (if more (format nil "+~A" (cut label (1- label-width))) label)
                                   :attribute (if more 'prefix-attribute 'command-attribute))
                    (insert-string point (make-string (max 0 (- (+ label-width 2)
                                                                (string-width label) (if more 1 0)))
                                                      :initial-element #\Space))))))))
      (unless (= row (1- rows)) (insert-character point #\Newline))))
  (buffer-start (buffer-point buffer)))

(defun page-hint (pages)
  (format nil "page ~D of ~D   PageDown PageUp" (1+ (mod *page* pages)) pages))

(defun page-step (key)
  "How many pages KEY moves, or nil.  C-h is the key of Emacs, but after C-x it is a command of Lem."
  (cond ((or (match-key key :sym "PageDown") (match-key key :ctrl t :sym "h")) 1)
        ((match-key key :sym "PageUp") -1)))

(defun free-key-p (keys)
  "True when KEYS do nothing.  For them Lem answers with the command that writes a letter."
  (let ((found (lem-core::lookup-keybind keys)))
    (or (null found) (member (bound-command found) '(nil self-insert undefined-key) :test #'string-equal))))

(defun hide ()
  (when *window*
    (let ((window (shiftf *window* nil)))
      (unless (deleted-window-p window) (delete-window window)))))

(defun show (prefix)
  "Open the list of what can follow PREFIX.  Returns the number of pages."
  (hide)
  (let* ((bindings (bindings prefix))
         (width (- (display-width) 4))
         (height (max 1 (min (- (display-height) 6) (floor (* *max-height* (display-height)))))))
    (if (or (null bindings) (< width 20))
        0
        (let* ((rows (rows-needed bindings width height))
               (pages (layout bindings width rows))
               (page (nth (mod *page* (length pages)) pages))
               (buffer (make-buffer "*which-key*" :temporary t :enable-undo-p nil)))
          (setf (variable-value 'line-wrap :buffer buffer) nil)
          (write-page buffer page (reduce #'max page :key (lambda (c) (- (length c) 2))))
          (when (rest pages)
            (insert-string (buffer-end-point buffer) (format nil "~% ~A" (page-hint (length pages)))
                           :attribute 'separator-attribute))
          (let ((rows (+ (reduce #'max page :key (lambda (c) (- (length c) 2))) (if (rest pages) 1 0))))
            (setf *window* (make-floating-window :buffer buffer :x 2
                                                 :y (max 1 (- (display-height) rows 2))
                                                 :width width :height rows :use-border t)))
          (length pages)))))

(defun typed-prefix ()
  "The keys typed so far, when they are the start of a longer key."
  (let ((keys (reverse lem-core::*this-command-keys*)))
    (and (prefix-keys-p keys) keys)))

(defun read-key-with-list (next prefix)
  (let ((pages 0) (*page* 0) (shown nil) (timer nil))
    (flet ((show-page ()
             (setf pages (show prefix) shown t)))
      (unwind-protect
           (progn
             (setf timer (start-timer (make-timer (lambda () (show-page) (redraw-display)) :name "which-key")
                                      (round (* 1000 *delay*))))
             (loop
               (let ((key (funcall next)))
                 (cond ((and shown (> pages 1) (page-step key)
                             (free-key-p (append prefix (list key))))
                        (pop lem-core::*this-command-keys*)
                        (incf *page* (page-step key))
                        (show-page)
                        (redraw-display))
                       (t (return key))))))
        (when timer (stop-timer timer))
        (when *window* (hide) (redraw-display))))))

(defun read-key-hook (next)
  (let ((prefix (and *enabled* (null lem-core::*unread-keys*) (not (key-recording-p))
                     (ignore-errors (typed-prefix)))))
    (if prefix
        (read-key-with-list next prefix)
        (funcall next))))

(defun enable ()
  (setf *enabled* t)
  (sb-ext:without-package-locks
    (sb-int:encapsulate 'lem-core::read-key 'lem-which-key 'read-key-hook)))

(defun disable ()
  (setf *enabled* nil)
  (hide)
  (sb-ext:without-package-locks (sb-int:unencapsulate 'lem-core::read-key 'lem-which-key)))

(define-command which-key-mode () ()
  "Turn on or off the list of keys that appears after the start of a key."
  (if *enabled* (disable) (enable))
  (message "which-key is ~:[off~;on~]" *enabled*))

(define-command which-key-show () ()
  "Ask for the start of a key and list what can follow, without waiting."
  (message "Start of a key: ")
  (let ((*delay* 0) (keys (list (read-key))))
    (message nil)
    (if (prefix-keys-p keys)
        (lem-core::unread-key-sequence keys)
        (message "~A is a complete key: ~(~A~)" (keys-text keys) (bound-command (lem-core::lookup-keybind keys))))))
