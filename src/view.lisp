(in-package :lem-vundo)

(defvar *window-height* 10 "The most rows that the tree takes.")

(define-attribute node-attribute (t :foreground :base0D))
(define-attribute current-attribute (t :foreground :base08 :bold t))
(define-attribute saved-attribute (t :foreground :base0B :bold t))
(define-attribute line-attribute (t :foreground :base03))

;;; Each state is one column to the right of the one before it.  The first child stays
;;; in the row of its parent; the others go below, each in a row of its own.

(defun place (root)
  "Rows of the picture: a list of (ROW COLUMN NODE), and the number of rows."
  (let ((places '()) (row 0))
    (labels ((walk (node column)
               (push (list row column node) places)
               (loop :for (child . more) :on (node-children node)
                     :do (walk child (1+ column))
                         (when more (incf row)))))
      (walk root 0))
    (values (nreverse places) (1+ row))))

(defun picture (tree)
  "The tree as a matrix of cells (CHARACTER . ATTRIBUTE), three columns for each state,
and the row and column of the current state."
  (multiple-value-bind (places rows) (place (tree-root tree))
    (let* ((columns (* 3 (1+ (reduce #'max places :key #'second))))
           (cells (make-array (list rows columns) :initial-element '(#\Space)))
           (row-of (make-hash-table)) (current nil)
           (line (cons (tree-root tree) (path (tree-current tree)))))
      (loop :for (row nil node) :in places :do (setf (gethash node row-of) row))
      (loop :for (row column node) :in places
            :for x := (* 3 column)
            :do (setf (aref cells row x)
                      (cond ((eq node (tree-current tree)) '(#\● . current-attribute))
                            ((eq node (tree-saved tree)) '(#\◆ . saved-attribute))
                            ((member node line) '(#\○ . current-attribute))
                            (t '(#\○ . node-attribute))))
                (when (eq node (tree-current tree)) (setf current (cons row x)))
                (let* ((parent (node-parent node)) (from (and parent (gethash parent row-of))))
                  (when parent
                    (setf (aref cells row (- x 1)) '(#\─ . line-attribute))
                    (if (= from row)
                        (setf (aref cells row (- x 2))
                              (if (rest (node-children parent)) '(#\┬ . line-attribute) '(#\─ . line-attribute)))
                        (let ((lastp (eq node (first (last (node-children parent))))))
                          (setf (aref cells row (- x 2)) (if lastp '(#\└ . line-attribute) '(#\├ . line-attribute)))
                          (loop :for r :from (1+ from) :below row
                                :when (char= #\Space (car (aref cells r (- x 2))))
                                  :do (setf (aref cells r (- x 2)) '(#\│ . line-attribute))))))))
      (values cells (car current) (cdr current)))))

(defun age (time)
  (let ((seconds (- (get-universal-time) time)))
    (cond ((< seconds 60) (format nil "~D s ago" seconds))
          ((< seconds 3600) (format nil "~D min ago" (floor seconds 60)))
          (t (format nil "~D h ago" (floor seconds 3600))))))

(defun step-text (node)
  "A few words about what changed in NODE."
  (flet ((short (kind)
           (let ((text (format nil "~{~A~}"
                               (loop :for edit :across (node-step node)
                                     :when (eq kind (lem/buffer/internal::edit-kind edit))
                                       :collect (lem/buffer/internal::edit-string edit)))))
             (when (string/= "" text)
               (let ((line (substitute #\⏎ #\Newline text)))
                 (if (> (length line) 30) (concatenate 'string (subseq line 0 29) "…") line))))))
    (if (null (node-parent node))
        "the start"
        (format nil "~@[+ ~A~]  ~@[- ~A~]" (short :insert-string) (short :delete-string)))))

(defun draw (tree buffer width height)
  (multiple-value-bind (cells row column) (picture tree)
    (destructuring-bind (rows columns) (array-dimensions cells)
      (let ((top (max 0 (min (- row (floor height 2)) (- rows height))))
            (left (max 0 (min (- column (floor width 2)) (- columns width))))
            (node (tree-current tree)))
        (erase-buffer buffer)
        (with-point ((point (buffer-start-point buffer) :left-inserting))
          (loop :for r :from top :below (min rows (+ top height))
                :do (loop :for c :from left :below (min columns (+ left width))
                          :for (char . attribute) := (aref cells r c)
                          :do (if attribute
                                  (insert-string point (string char) :attribute attribute)
                                  (insert-character point char)))
                    (insert-character point #\Newline))
          (insert-string point (format nil "~A~:[~;  saved~]  ~A" (step-text node) (eq node (tree-saved tree))
                                       (age (node-time node)))
                         :attribute 'line-attribute)
          (insert-character point #\Newline)
          (insert-string point "←→ back, forward   ↑↓ branch   s saved   a e start, end   Return keep   q cancel"
                         :attribute 'line-attribute))
        (buffer-start (buffer-point buffer))))))

(defun branch-point (node)
  "The nearest state at or before NODE that has brothers."
  (loop :for n := node :then (node-parent n)
        :while (node-parent n)
        :when (rest (node-children (node-parent n))) :return n))

(defun sibling (node offset)
  "The state at the same distance in the next or previous branch."
  (let ((from (branch-point node)))
    (when from
      (let* ((brothers (node-children (node-parent from)))
             (next (+ offset (position from brothers))))
        (when (< -1 next (length brothers)) (nth next brothers))))))

(defun branch-end (node) (or (first (last (line-after node))) node))

(defun goal (key tree)
  "Where KEY leads, :keep, :cancel, or NIL when it does nothing."
  (let ((node (tree-current tree)))
    (flet ((typed-p (&rest names) (member (princ-to-string key) names :test #'string=)))
      (cond ((typed-p "Left" "b" "C-b") (node-parent node))
            ((typed-p "Right" "f" "C-f") (or (node-last node) (first (node-children node))))
            ((typed-p "Down" "n" "C-n") (sibling node 1))
            ((typed-p "Up" "p" "C-p") (sibling node -1))
            ((typed-p "a" "C-a" "Home") (tree-root tree))
            ((typed-p "e" "C-e" "End") (branch-end node))
            ((typed-p "s") (tree-saved tree))
            ((typed-p "Return" "C-m") :keep)
            ((typed-p "q" "Escape" "C-g") :cancel)))))

(define-command vundo () ()
  "Show every state of this buffer as a tree, and walk through it."
  (let ((buffer (current-buffer)))
    (unless (lem/buffer/internal:buffer-enable-undo-p buffer)
      (editor-error "This buffer keeps no undo history"))
    (let* ((tree (sync buffer)) (start (tree-current tree))
           (width (- (display-width) 4)) (rows (nth-value 1 (place (tree-root tree))))
           (height (max 1 (min rows *window-height* (- (display-height) 8))))
           (view (make-buffer "*vundo*" :temporary t :enable-undo-p nil))
           (window nil) (done nil))
      (setf (variable-value 'line-wrap :buffer view) nil)
      (draw tree view width height)
      (unwind-protect
           (progn
             (setf window (make-floating-window :buffer view :x 2 :y (max 1 (- (display-height) height 4))
                                                :width width :height (+ 2 height) :use-border t))
             (loop
               (redraw-display)
               (let ((goal (goal (read-key) tree)))
                 (case goal
                   ((nil))
                   (:keep (setf done t) (return))
                   (:cancel (return))
                   (t (visit buffer goal)
                      (window-see (current-window))
                      (draw tree view width height))))))
        (unless done (visit buffer start))
        (when (and window (not (deleted-window-p window))) (delete-window window))
        (redraw-display)))))

(add-hook *post-command-hook* 'after-command)
(add-hook (variable-value 'after-save-hook :global) 'after-save)
