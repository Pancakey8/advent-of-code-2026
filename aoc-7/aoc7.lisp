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
         (ids (make-hash-table :test 'equal :size (* 3 n)))
         (defs (make-hash-table :test 'equal :size n))
         (next-id 0)
         (nodes (make-array (* 3 n) :initial-element nil))
         (adj1 (make-array (* 3 n) :element-type 'fixnum :initial-element -1))
         (adj2 (make-array (* 3 n) :element-type 'fixnum :initial-element -1)))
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

(defun part2-z3 (input)
  (let ((res (run-constraints input)))
    (values (read-value res "X-X")
            (read-value res "X-Y"))))

(defun build-constraint-graph (input)
  (let* ((n (length input))
         (ids (make-hash-table :test #'equal :size (* 3 n)))
         (next-id 0)
         (rules (make-array n :initial-element nil))
         (degrees (make-array n :element-type 'fixnum :initial-element 0))
         (symbols (make-array (* 3 n) :initial-element nil)))
    (flet ((ensure-id (name)
             (or (gethash name ids)
                 (let ((id next-id))
                   (incf next-id)
                   (setf (gethash name ids) id)
                   id))))
      (loop for item across input
            for i from 0 below n do
              (ecase (first item)
                (:at
                 (destructuring-bind (_at p x y) item
                   (declare (ignore _at))
                   (let ((p-id (ensure-id p)))
                     (setf (aref rules i) `(:at ,p-id ,x ,y)
                         (aref degrees i) 1)
                     (push i (aref symbols p-id)))))
                (:from
                 (destructuring-bind (_from p q x y) item
                   (declare (ignore _from))
                   (let ((p-id (ensure-id p))
                         (q-id (ensure-id q)))
                     (setf (aref rules i) `(:from ,p-id ,q-id ,x ,y)
                           (aref degrees i) 2)
                     (push i (aref symbols p-id))
                     (push i (aref symbols q-id)))))
                (:between
                 (destructuring-bind (_between p a b) item
                   (declare (ignore _between))
                   (let ((p-id (ensure-id p))
                         (a-id (ensure-id a))
                         (b-id (ensure-id b)))
                     (setf (aref rules i) `(:between ,p-id ,a-id ,b-id)
                           (aref degrees i) 3)
                     (push i (aref symbols p-id))
                     (push i (aref symbols a-id))
                     (push i (aref symbols b-id)))))))
      (values ids next-id
              rules
              (adjust-array degrees n)
              (adjust-array symbols next-id)))))

(defun nonzero-p (x)
  (> (abs x) 1d-9))

(defun solve-residual (rules known xs ys num-symbs)
  (let* ((unknown (loop for s below num-symbs
                        when (zerop (sbit known s))
                          collect s))
         (n (length unknown))
         (col (make-hash-table))
         (rows '()))

    (loop for s in unknown
          for c from 0 do
            (setf (gethash s col) c))

    (when (zerop n)
      (return-from solve-residual))

    (loop for rule across rules do
      (let ((row (make-array (+ n 2) :element-type 'double-float
                                     :initial-element 0.0d0)))
        (flet ((term (sym coef)
                 (let ((c (gethash sym col)))
                   (if c
                       (incf (aref row c) coef)
                       (progn
                         (decf (aref row n) (* coef (aref xs sym)))
                         (decf (aref row (1+ n)) (* coef (aref ys sym))))))))
          (ecase (first rule)
            (:at nil)
            ;; p - q = v
            (:from (destructuring-bind (_from p q dx dy) rule
                     (declare (ignore _from))
                     (term p 1)
                     (term q -1)
                     (incf (aref row n) dx)
                     (incf (aref row (1+ n)) dy)))
            ;; 2p - a - b = 0
            (:between (destructuring-bind (_between p a b) rule
                        (declare (ignore _between))
                        (term p 2)
                        (term a -1)
                        (term b -1)))))
        (when (loop for c below n
                    thereis (/= 0 (aref row c)))
          (push row rows))))

    (let* ((a (coerce rows 'vector))
           (m (length a))
           (r 0)
           (pivots '()))
      (dotimes (c n)
        (let ((p (position-if #'nonzero-p a :start r
                                            :key (lambda (row) (aref row c)))))
          (when p
            (rotatef (aref a r) (aref a p))
            (let ((pv (aref (aref a r) c)))
              (dotimes (j (+ n 2))
                (setf (aref (aref a r) j)
                      (/ (aref (aref a r) j) pv))))
            (dotimes (i m)
              (unless (= i r)
                (let ((f (aref (aref a i) c)))
                  (when (nonzero-p f)
                    (dotimes (j (+ n 2))
                      (decf (aref (aref a i) j)
                            (* f (aref (aref a r) j))))))))
            (push (cons c r) pivots)
            (incf r))))

      ;; Doesn't matter for problem:
      (loop for i from r below m
            when (or (nonzero-p (aref (aref a i) n))
                     (nonzero-p (aref (aref a i) (1+ n))))
              do (error "Inconsistent constraints"))
      (when (< (length pivots) n)
        (warn "~D free variable(s)" (- n (length pivots))))

      (loop for (c . row) in pivots
            for sym = (nth c unknown) do
              (setf (aref xs sym) (float (aref (aref a row) n) 0.0d0)
                    (aref ys sym) (float (aref (aref a row) (1+ n)) 0.0d0)
                    (sbit known sym) 1)))))

(defun part12-kahns-gauss (input)
  (multiple-value-bind (ids num-symbs rules degrees symbols)
      (build-constraint-graph input)
    (let ((known (make-array num-symbs :element-type 'bit :initial-element 0))
          (xs (make-array num-symbs :element-type 'double-float :initial-element 0.0d0))
          (ys (make-array num-symbs :element-type 'double-float :initial-element 0.0d0))
          (queue (make-array num-symbs :element-type 'fixnum :initial-element -1))
          (head 0)
          (tail 0))
      (labels ((mark-known (sym x y)
                 (unless (plusp (sbit known sym))
                   (setf (sbit known sym) 1
                         (aref xs sym) (float x 0.0d0)
                         (aref ys sym) (float y 0.0d0)
                         (aref queue tail) sym)
                   (incf tail)))
               (solve-known (rule)
                 (ecase (first rule)
                   (:at
                    (destructuring-bind (_at p x y) rule
                      (declare (ignore _at))
                      (mark-known p x y)))
                   (:from
                    (destructuring-bind (_from p q x y) rule
                      (declare (ignore _from))
                      (if (plusp (sbit known q))
                          (mark-known p
                                      (+ (aref xs q) x)
                                      (+ (aref ys q) y))
                          (mark-known q
                                      (- (aref xs p) x)
                                      (- (aref ys p) y)))))
                   (:between
                    (destructuring-bind (_between p a b) rule
                      (declare (ignore _between))
                      (cond
                        ((zerop (sbit known p))
                         (mark-known p
                                     (/ (+ (aref xs a) (aref xs b)) 2.0d0)
                                     (/ (+ (aref ys a) (aref ys b)) 2.0d0)))
                        ((zerop (sbit known a))
                         (mark-known a
                                     (- (* 2.0d0 (aref xs p)) (aref xs b))
                                     (- (* 2.0d0 (aref ys p)) (aref ys b))))
                        (t
                         (mark-known b
                                     (- (* 2.0d0 (aref xs p)) (aref xs a))
                                     (- (* 2.0d0 (aref ys p)) (aref ys a))))))))))
        (dotimes (i (length rules))
          (when (= (aref degrees i) 1)
            (solve-known (aref rules i))))
        (loop while (< head tail) do
          (let ((sym (aref queue head)))
            (incf head)
            (dolist (rule (aref symbols sym))
              (when (= (decf (aref degrees rule)) 1)
                (solve-known (aref rules rule))))))
        (solve-residual rules known xs ys num-symbs)
        (let ((shovel-id (gethash "SHOVEL" ids))
              (x-id (gethash "X" ids)))
          (values 
           (truncate (aref xs shovel-id))
           (truncate (aref ys shovel-id))
           (truncate (aref xs x-id))
           (truncate (aref ys x-id))))))))

(defun main ()
  (format t "== Sample:~%")
  (multiple-value-bind (x y) (part1 *sample*)
    (format t "Part 1: ~A,~A~%" x y))
  (when (not (load-input))
    (format t "User input not found in inputs/~%")
    (return-from main))
  (format t "== User:~%")
  (multiple-value-bind (x y) (part1 *input*)
    (format t "Part 1: ~A,~A~%" x y))
  (multiple-value-bind (x y) (part2-z3 *input*)
    (format t "Part 2 (by Z3): ~A,~A~%" x y))
  (multiple-value-bind (x1 y1 x2 y2) (part12-kahns-gauss *input*)
    (format t "Parts 1, 2 (by Kahn's into gaussian elim.): ~A,~A / ~A,~A~%" x1 y1 x2 y2)))
