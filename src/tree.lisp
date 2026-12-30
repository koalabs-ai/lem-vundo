(in-package :lem-vundo)

;;; Lem keeps one line of undo: a change made after an undo forgets what was undone.
;;; After each command the tree copies the last steps of that line, so nothing is lost.
;;; A step is what one undo takes back.  To go to a state, the tree gives Lem back the
;;; steps of that branch and lets Lem undo and redo them; both histories stay the same.

(defvar *max-nodes* 2000 "The most states that a buffer remembers; the oldest branches go first.")

(defstruct (node (:print-function (lambda (n s d) (declare (ignore d)) (format s "#<state ~D>" (node-id n)))))
  (id 0) parent
  (children '())                        ; oldest first
  (step #())                            ; the edits from the parent to here
  (time (get-universal-time))
  last)                                 ; the child visited last: where redo goes

(defstruct (tree (:copier nil)) root current saved (count 1))

(defun buffer-tree (buffer) (buffer-value buffer 'tree))

(defun history-steps (buffer)
  "The steps of BUFFER's history, oldest first.  Each is a vector of edits."
  (let ((steps '()) (step '()))
    (flet ((end () (when step (push (coerce (nreverse step) 'vector) steps) (setf step '()))))
      (loop :for edit :across (lem/buffer/internal::buffer-edit-history buffer)
            :do (if (eq edit :separator) (end) (push edit step)))
      (end))
    (nreverse steps)))

(defun last-steps (buffer count)
  "The last COUNT steps, oldest first, and how many edits the history has."
  (let* ((history (lem/buffer/internal::buffer-edit-history buffer)) (steps '()) (step '()))
    (loop :for i :from (1- (length history)) :downto 0
          :for edit := (aref history i)
          :while (< (length steps) count)
          :do (if (eq edit :separator)
                  (when step (push (coerce step 'vector) steps) (setf step '()))
                  (push edit step))
          :finally (when (and step (< (length steps) count)) (push (coerce step 'vector) steps)))
    steps))

(defun edit= (a b)
  (or (eq a b)
      (and (eq (lem/buffer/internal::edit-kind a) (lem/buffer/internal::edit-kind b))
           (= (lem/buffer/internal::edit-position a) (lem/buffer/internal::edit-position b))
           (string= (lem/buffer/internal::edit-string a) (lem/buffer/internal::edit-string b)))))

(defun step= (a b) (and (= (length a) (length b)) (every #'edit= a b)))
(defun step-prefix-p (a b) (and (< (length a) (length b)) (every #'edit= a b)))

(defun path (node)
  "The nodes from the first state (left out) to NODE."
  (let ((path '()))
    (loop :while (node-parent node) :do (push node path) (setf node (node-parent node)))
    path))

(defun depth (node) (loop :while (setf node (node-parent node)) :count t))

(defun add-child (tree parent step)
  (let ((node (make-node :id (tree-count tree) :parent parent :step step)))
    (incf (tree-count tree))
    (setf (node-children parent) (append (node-children parent) (list node))
          (node-last parent) node)
    node))

(defun start-tree (buffer)
  (let* ((root (make-node)) (tree (make-tree :root root :current root)))
    (dolist (step (history-steps buffer))
      (setf (tree-current tree) (add-child tree (tree-current tree) step)))
    (when (zerop (lem/buffer/internal::buffer-%modified-p buffer))
      (setf (tree-saved tree) (tree-current tree)))
    (setf (buffer-value buffer 'tree) tree
          (buffer-value buffer 'steps) (depth (tree-current tree)))
    tree))

(defun count-steps (buffer)
  (let ((count 0) (in nil))
    (loop :for edit :across (lem/buffer/internal::buffer-edit-history buffer)
          :do (cond ((eq edit :separator) (setf in nil))
                    ((not in) (setf in t) (incf count))))
    count))

(defun sync (buffer)
  "Bring the tree of BUFFER up to date with its history."
  (let ((tree (or (buffer-tree buffer) (return-from sync (start-tree buffer)))))
    (let* ((path (coerce (path (tree-current tree)) 'vector))
           (count (count-steps buffer))
           (same (min count (length path)))
           ;; the newest steps differ, if any: look back until they agree
           (steps (coerce (last-steps buffer (1+ (- count same))) 'vector)))
      (loop :while (and (plusp same)
                        (not (step= (aref steps (- (1- same) (- count (length steps))))
                                    (node-step (aref path (1- same))))))
            :do (decf same)
                (setf steps (coerce (last-steps buffer (1+ (- count same))) 'vector)))
      (let ((node (if (zerop same) (tree-root tree) (aref path (1- same)))))
        ;; a step that only grew (more letters of the same word) is the same state
        (when (and (= count (length path) (1+ same)))
          (let ((old (aref path same)) (step (aref steps (1- (length steps)))))
            (when (and (null (node-children old)) (not (eq old (tree-saved tree)))
                       (step-prefix-p (node-step old) step))
              (setf (node-step old) step (node-time old) (get-universal-time)
                    node old same count))))
        (loop :for i :from same :below count
              :for step := (aref steps (- i (- count (length steps))))
              :do (setf node (or (find step (node-children node) :key #'node-step :test #'step=)
                                 (add-child tree node step))))
        (when (node-parent node) (setf (node-last (node-parent node)) node))
        (setf (tree-current tree) node)
        (trim tree)))
    tree))

(defun leaves (node)
  (if (node-children node) (mapcan #'leaves (node-children node)) (list node)))

(defun count-nodes (node) (1+ (reduce #'+ (node-children node) :key #'count-nodes)))

(defun trim (tree)
  "Forget the oldest branches when there are too many states.  Never the current line."
  (when (> (tree-count tree) *max-nodes*)
    (let ((count (count-nodes (tree-root tree))) (keep (cons (tree-root tree) (path (tree-current tree)))))
      (loop :while (> count *max-nodes*)
            :for old := (let ((free (remove-if (lambda (n) (member n keep)) (leaves (tree-root tree)))))
                          (and free (reduce (lambda (a b) (if (<= (node-time a) (node-time b)) a b)) free)))
            :while old
            :do (let ((parent (node-parent old)))
                  (setf (node-children parent) (remove old (node-children parent)))
                  (when (eq old (node-last parent)) (setf (node-last parent) (first (last (node-children parent)))))
                  (decf count)))
      (setf (tree-count tree) (1+ (reduce #'max (all-nodes (tree-root tree)) :key #'node-id))))))

(defun all-nodes (node) (cons node (mapcan #'all-nodes (copy-list (node-children node)))))

(defun inverse (edit)
  (lem/buffer/internal::make-edit
   (ecase (lem/buffer/internal::edit-kind edit) (:insert-string :delete-string) (:delete-string :insert-string))
   (lem/buffer/internal::edit-position edit) (lem/buffer/internal::edit-string edit)))

(defun redo-stack (nodes)
  "What Lem needs in order to redo the steps of NODES, one after another."
  (loop :for node :in nodes
        :append (map 'list #'inverse (node-step node))
        :collect :separator))

(defun line-after (node)
  "The states that redo goes through after NODE."
  (loop :for next := (node-last node) :then (node-last next) :while next :collect next))

(defun visit (buffer node)
  "Put BUFFER in the state NODE."
  (let* ((tree (buffer-tree buffer)) (point (buffer-point buffer))
         (from (path (tree-current tree))) (to (path node))
         (common (or (mismatch from to) (length from))))
    (loop :repeat (- (length from) common) :do (buffer-undo point))
    (let ((down (nthcdr common to)))
      (setf (lem/buffer/internal::buffer-redo-stack buffer) (redo-stack down))
      (loop :repeat (length down) :do (buffer-redo point)))
    (lem:buffer-undo-boundary buffer)
    (loop :for n :in to :do (setf (node-last (node-parent n)) n))
    (setf (tree-current tree) node
          (lem/buffer/internal::buffer-redo-stack buffer) (redo-stack (line-after node)))
    ;; Lem counts changes to know if the file is saved, and two branches can give the same count
    (cond ((eq node (tree-saved tree))
           (setf (lem/buffer/internal::buffer-%modified-p buffer) 0))
          ((zerop (lem/buffer/internal::buffer-%modified-p buffer))
           (setf (lem/buffer/internal::buffer-%modified-p buffer) 1)))
    node))

;;; following the buffers

(defun worth-following-p (buffer)
  (and (lem/buffer/internal:buffer-enable-undo-p buffer) (not (buffer-temporary-p buffer))))

(defun after-command ()
  (let ((buffer (current-buffer)))
    (when (worth-following-p buffer)
      ;; most commands change nothing: then the newest edits are the same objects as before
      (let* ((history (lem/buffer/internal::buffer-edit-history buffer)) (length (length history))
             (now (list length (and (plusp length) (aref history (1- length))) (and (< 1 length) (aref history (- length 2)))
                        (first (lem/buffer/internal::buffer-redo-stack buffer))
                        (second (lem/buffer/internal::buffer-redo-stack buffer)))))
        (unless (equal now (buffer-value buffer 'seen))
          (sync buffer)
          (setf (buffer-value buffer 'seen) now))))))

(defun after-save (buffer)
  (when (worth-following-p buffer)
    (let ((tree (sync buffer))) (setf (tree-saved tree) (tree-current tree)))))
