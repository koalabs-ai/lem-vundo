(uiop:define-package :lem-vundo
  (:use :cl :lem)
  (:documentation "Every state of a buffer, as a tree that you can walk.")
  (:export #:*max-nodes* #:*window-height* #:vundo
           #:node-attribute #:current-attribute #:saved-attribute #:line-attribute))
