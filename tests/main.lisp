(defpackage :lem-vundo/tests
  (:use :cl :rove :lem-vundo)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-vundo/tests)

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

(defun change (text)
  "Type TEXT as one step of undo."
  (lem:insert-string (lem:current-point) text)
  (lem:buffer-undo-boundary)
  (lem-vundo::after-command))

(defun undo () (lem:buffer-undo (lem:current-point)) (lem:buffer-undo-boundary) (lem-vundo::after-command))
(defun redo () (lem:buffer-redo (lem:current-point)) (lem:buffer-undo-boundary) (lem-vundo::after-command))
(defun tree (buffer) (lem-vundo::buffer-tree buffer))
(defun states (buffer) (length (lem-vundo::all-nodes (lem-vundo::tree-root (tree buffer)))))

(deftest a-change-after-undo-keeps-the-old-branch
  (with-text (buffer "")
    (change "one ") (change "two ") (change "three ")
    (undo) (undo)
    (change "2 ")
    (ok (equal "one 2 " (content buffer)))
    (let* ((tree (tree buffer)) (nodes (lem-vundo::all-nodes (lem-vundo::tree-root tree)))
           (now (lem-vundo::tree-current tree)))
      (ok (= 5 (length nodes)))
      (testing "every state comes back exactly"
        (let ((seen (loop :for node :in nodes :do (lem-vundo::visit buffer node) :collect (content buffer))))
          (ok (equal '("" "one " "one two " "one two three " "one 2 ") seen))))
      (testing "and also in the opposite order"
        (ok (equal '("one 2 " "one two three " "one two " "one " "")
                   (loop :for node :in (reverse nodes) :do (lem-vundo::visit buffer node) :collect (content buffer)))))
      (lem-vundo::visit buffer now)
      (testing "the undo of Lem still works after moving"
        (undo) (ok (equal "one " (content buffer)))
        (redo) (ok (equal "one 2 " (content buffer)))
        (ok (= 5 (states buffer)))))))

(deftest deletions-and-edits-in-the-middle
  (with-text (buffer "")
    (change "hello world")
    (lem:move-to-position (lem:current-point) 6)
    (lem:delete-character (lem:current-point) 6) (lem:buffer-undo-boundary) (lem-vundo::after-command)
    (undo)
    (lem:move-to-position (lem:current-point) 1)
    (change ">> ")
    (let ((nodes (lem-vundo::all-nodes (lem-vundo::tree-root (tree buffer)))))
      (ok (equal '("" "hello world" "hello" ">> hello world")
                 (loop :for node :in nodes :do (lem-vundo::visit buffer node) :collect (content buffer)))))))

(deftest random-walks
  (with-text (buffer "")
    (let ((known (make-hash-table)) (random (sb-ext:seed-random-state 7)))
      (flet ((note () (let ((node (lem-vundo::tree-current (tree buffer))) (text (content buffer)))
                        (unless (equal text (setf (gethash node known) (gethash node known text)))
                          (error "state changed")))))
        (change "start") (note)
        (dotimes (i 300)
          (case (random 5 random)
            ((0 1) (lem:move-to-position (lem:current-point) (1+ (random (1+ (length (content buffer))) random)))
             (change (format nil "~36R" (random 9999 random))))
            (2 (undo))
            (3 (redo))
            (4 (let ((nodes (lem-vundo::all-nodes (lem-vundo::tree-root (tree buffer)))))
                 (lem-vundo::visit buffer (nth (random (length nodes) random) nodes)))))
          (note))
        (ok (< 60 (hash-table-count known)))
        (ok (loop :for node :being :the :hash-keys :of known :using (:hash-value text)
                  :do (lem-vundo::visit buffer node)
                  :always (equal text (content buffer))))))))

(deftest letters-of-one-word-are-one-state
  (with-text (buffer "")
    (dolist (letter '("w" "o" "r" "d"))
      (lem:insert-string (lem:current-point) letter)
      (lem-vundo::after-command))
    (ok (= 2 (states buffer)))))

(deftest limit
  (with-text (buffer "")
    (let ((*max-nodes* 20))
      (dotimes (i 60) (change "x") (undo))
      (change "end")
      (ok (<= (states buffer) 21))
      (ok (equal "end" (content buffer))))))

(deftest keys-of-the-window
  (with-text (buffer "")
    (change "a") (change "b") (undo) (change "c")
    (typing 'vundo "Up" "Return")
    (ok (equal "ab" (content buffer)))
    (typing 'vundo "Down" "q")
    (testing "q leaves everything as it was" (ok (equal "ab" (content buffer))))
    (typing 'vundo "a" "Return")
    (ok (equal "" (content buffer)))))
