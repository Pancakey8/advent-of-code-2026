(require 'uiop)

(defun pos (str)
  (mapcar #'parse-integer
          (uiop:split-string str
                             :separator '(#\,))))

(defun parse-input (input)
  (loop with vec = (make-array (length input) :initial-element nil)
        for line in input
        for i from 0 below (length input)
        for words = (uiop:split-string line)
        for name = (first words) do
          (setf (aref vec i)
                (cond
                  ((string= (third words) "at")
                   `(:at ,name ,@(pos (fourth words))))
                  ((string= (third words) "between")
                   `(:between ,name ,(fourth words) ,(sixth words)))
                  (t
                   `(:from ,name ,(fifth words) ,@(pos (third words))))))
        finally (return vec)))

(defvar *sample*
  #.(parse-input
     '("A is at 10606,13707"
       "B is +17,-161 from A"
       "C is -91,+60 from D"
       "E is at 10379,13888"
       "G is +0,-0 from H"
       "SHOVEL is between F and C"
       "F is at 9960,13817"
       "D is between E and B")))

(defvar *input* nil)

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day7.txt")
      (setf *input* (parse-input (uiop:read-file-lines "../inputs/day7.txt")))
      nil))

(defun build-dag (input)
  (let* ((n (length input))
         (ids (make-hash-table :test 'equal :size (* 2 n)))
         (defs (make-hash-table :test 'equal :size n))
         (next-id 0)
         (nodes (make-array (* 2 n) :initial-element nil))
         (adj1 (make-array (* 2 n) :element-type 'fixnum :initial-element -1))
         (adj2 (make-array (* 2 n) :element-type 'fixnum :initial-element -1)))
    (flet ((ensure-id (name)
             (or (gethash name ids)
                 (let ((id next-id))
                   (incf next-id)
                   (setf (gethash name ids) id)
                   id))))
      (loop for def across input
            for name = (second def)
            for id = (ensure-id name) do
              (setf (gethash name defs) def
                    (aref nodes id) def))
      (loop for def across input
            for kind = (first def)
            for name = (second def)
            for id = (gethash name ids) do
              (ecase kind
                (:at nil)
                (:from
                 (setf (aref adj1 id) (ensure-id (third def))))
                (:between
                 (setf (aref adj1 id) (ensure-id (third def))
                       (aref adj2 id) (ensure-id (fourth def))))))
      (values ids next-id
              (adjust-array nodes next-id)
              (adjust-array adj1 next-id)
              (adjust-array adj2 next-id)))))

(defun part1 (input)
  (multiple-value-bind (ids num-nodes nodes adj1 adj2) (build-dag input)
    (let ((xs (make-array num-nodes :initial-element nil))
          (ys (make-array num-nodes :initial-element nil))
          (shovel (gethash "SHOVEL" ids)))
      (labels
          ((eval-node (u)
             (when (aref xs u)
               (return-from eval-node (values (aref xs u) (aref ys u))))
             (let ((node (aref nodes u)))
               (ecase (first node)
                 (:at
                  (setf (aref xs u) (third node)
                        (aref ys u) (fourth node)))
                 (:from
                  (multiple-value-bind (x y) (eval-node (aref adj1 u))
                    (setf (aref xs u) (+ (fourth node) x)
                          (aref ys u) (+ (fifth node) y))))
                 (:between
                  (multiple-value-bind (x1 y1) (eval-node (aref adj1 u))
                    (multiple-value-bind (x2 y2) (eval-node (aref adj2 u))
                      (setf (aref xs u) (ash (+ x1 x2) -1)
                            (aref ys u) (ash (+ y1 y2) -1))))))
               (values (aref xs u) (aref ys u)))))
        (eval-node shovel)))))

(defun emit-constraints (stream input)
  (let ((declared (make-hash-table :test 'equal)))
    (labels
        ((var-y (name) (concatenate 'string name "-Y"))
         (var-x (name) (concatenate 'string name "-X"))
         (declare-point (name)
           (unless (gethash name declared)
             (setf (gethash name declared) t)
             (format stream "(declare-const ~A Real)~%" (var-x name))
             (format stream "(declare-const ~A Real)~%" (var-y name)))))
      (loop for item across input do
        (ecase (first item)
          (:at
           (declare-point (second item)))
          (:from
           (declare-point (second item))
           (declare-point (third item)))
          (:between
           (declare-point (second item))
           (declare-point (third item))
           (declare-point (fourth item)))))

      (loop for item across input do
        (ecase (first item)
          (:at
           (destructuring-bind (_at p x y) item
             (declare (ignore _at))
             (format stream "(assert (= ~A ~D))~%" (var-x p) x)
             (format stream "(assert (= ~A ~D))~%" (var-y p) y)))
          (:from
           (destructuring-bind (_from p q x y) item
             (declare (ignore _from))
             (format stream "(assert (= ~A (+ ~A ~D)))~%" (var-x p) (var-x q) x)
             (format stream "(assert (= ~A (+ ~A ~D)))~%" (var-y p) (var-y q) y)))
          (:between
           (destructuring-bind (_between p a b) item
             (declare (ignore _between))
             (format stream "(assert (= ~A (/ (+ ~A ~A) 2.0)))~%"
                     (var-x p) (var-x a) (var-x b))
             (format stream "(assert (= ~A (/ (+ ~A ~A) 2.0)))~%"
                     (var-y p) (var-y a) (var-y b))))))

      (format stream "(check-sat)~%(get-model)~%"))))

(defun run-constraints (input)
  (let ((proc (uiop:launch-program '("z3" "-in")
                                   :input :stream
                                   :output :stream)))
    (unwind-protect
         (let ((in (uiop:process-info-input proc))
               (out (uiop:process-info-output proc)))
           (emit-constraints in input)
           (close in)
           (prog1 (uiop:slurp-stream-string out)
             (uiop:wait-process proc)))
      (uiop:close-streams proc))))

(defun read-value (output name)
  (with-input-from-string (in output)
    (let ((status (read in))
          (model (read in)))
      (declare (ignore status))
      (let ((defn
              (find name model
                    :key (lambda (form)
                           (second form))
                    :test #'string=)))
        (when defn
          (truncate (fifth defn)))))))

(defun part2 (input)
  (let ((res (run-constraints input)))
    (values (read-value res "X-X")
            (read-value res "X-Y"))))

(defun main ()
  (format t "== Sample:~%")
  (multiple-value-bind (x y) (part1 *sample*)
    (format t "Part 1: ~A,~A~%" x y))
  (when (not (load-input))
    (format t "User input not found in inputs/~%")
    (return-from main))
  (multiple-value-bind (x y) (part1 *input*)
    (format t "Part 1: ~A,~A~%" x y))
  (multiple-value-bind (x y) (part2 *input*)
    (format t "Part 2: ~A,~A~%" x y)))
