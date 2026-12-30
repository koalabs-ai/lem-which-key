(uiop:define-package :lem-which-key
  (:use :cl :lem)
  (:documentation "Type the start of a key, wait, and see what can follow.")
  (:export #:*delay* #:*max-height* #:*labels* #:*hidden-commands*
           #:which-key-mode #:which-key-show
           #:key-attribute #:command-attribute #:prefix-attribute #:separator-attribute))
