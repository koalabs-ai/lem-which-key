(in-package :lem-which-key)

(defvar *labels* '(("C-x p" . "project") ("C-x r" . "rectangle and recent")
                   ("C-x 4" . "other window") ("C-x 5" . "frame") ("C-c k" . "KOA")
                   ("C-c n" . "notes") ("C-c t" . "tests") ("M-g" . "go to") ("M-s" . "search"))
  "Names for the keys that only start a longer one: (KEYS . NAME).")

(defvar *hidden-commands* '(nil-command)
  "Commands that are not worth a place in the list.")

(defun keys-text (keys) (format nil "~{~A~^ ~}" keys))

(defun prefix-keys-p (keys)
  "True when KEYS is the start of longer keys."
  (and keys (let ((command (lem-core::lookup-keybind keys)))
              (and command (lem-core::prefix-command-p command) t))))

(defun keymaps ()
  "The keymaps in use, with their parents."
  (let ((maps '()))
    (labels ((add (map)
               (unless (member map maps)
                 (push map maps)
                 ;; Lem 2.3.0: a keymap has one parent; later versions traverse the children
                 (let ((parent (and (find-symbol "KEYMAP-PARENT" :lem-core)
                                    (uiop:symbol-call :lem-core '#:keymap-parent map))))
                   (when parent (add parent))))))
      ;; the names are looked up when this runs: each version of Lem has only one of them
      (if (find-symbol "ALL-KEYMAPS" :lem-core)
          (mapc #'add (uiop:symbol-call :lem-core '#:all-keymaps))
          (add (symbol-value (find-symbol "*ROOT-KEYMAP*" :lem-core)))))
    maps))

(defun following-keys (prefix)
  "The keys that can come after PREFIX, each once."
  (let ((length (length prefix)) (found '()))
    (dolist (map (keymaps))
      (lem-core::traverse-keymap
       map
       (lambda (keys command)
         (declare (ignore command))
         (when (and (consp keys) (> (length keys) length)
                    (every #'eq prefix keys))
           (pushnew (nth length keys) found)))))
    found))

(defun bound-command (binding)
  "What BINDING runs.  Newer versions of Lem wrap it in an object."
  (let ((class (find-symbol "PREFIX" :lem-core)))
    (if (and class (find-class class nil) (typep binding class))
        (uiop:symbol-call :lem-core '#:prefix-suffix binding)
        binding)))

(defun command-label (command)
  (cond ((symbolp command) (string-downcase command))
        ((lem-core::prefix-command-p command) nil)
        (t (string-downcase (or (ignore-errors (lem:command-name command)) (type-of command))))))

(defun key< (a b)
  "Plain letters first, then the ones with Ctrl and Meta."
  (flet ((weight (text) (cond ((search "C-M-" text) 3) ((search "M-" text) 2) ((search "C-" text) 1) (t 0))))
    (let ((a (princ-to-string a)) (b (princ-to-string b)))
      (cond ((/= (weight a) (weight b)) (< (weight a) (weight b)))
            ((string-equal a b) (string> a b)) ; a before A
            (t (string-lessp a b))))))

(defun bindings (prefix)
  "What can follow PREFIX: a list of (KEY LABEL MORE-P), sorted."
  (loop :for key :in (sort (following-keys prefix) #'key<)
        :for keys := (append prefix (list key))
        :for binding := (lem-core::lookup-keybind keys)
        :for more := (and binding (lem-core::prefix-command-p binding) t)
        :for command := (bound-command binding)
        :when (and command (not (and (symbolp command) (member command *hidden-commands* :test #'string=))))
          :collect (list (princ-to-string key)
                         (cond ((cdr (assoc (keys-text keys) *labels* :test #'string=)))
                               (more (format nil "~D more" (length (following-keys keys))))
                               (t (command-label command)))
                         more)))
