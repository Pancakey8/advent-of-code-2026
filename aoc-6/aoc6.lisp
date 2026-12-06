; Weird day '-'
(require 'uiop)

(defvar *sample*
  '("7-8"
    "6-9,8"
    "1-4,6"
    "5-7,6,2"
    "9-2,4"
    "3-1"
    "8-3"))

(defvar *input* nil)
(defvar *input-maxid* nil)

(defun parse-edges (input)
  (let ((edges '())
        (max-id 0))
    (dolist (line input)
      (let* ((dash-pos (position #\- line))
             (from (parse-integer (subseq line 0 dash-pos)))
             (targets (mapcar #'parse-integer
                              (uiop:split-string
                               (subseq line (1+ dash-pos))
                               :separator ","))))
        (setf max-id (max max-id from))
        (dolist (targ targets)
          (setf max-id (max max-id targ))
          (push (cons from targ) edges))))
    (values edges max-id)))

(defun add-edge (adj from to)
  (declare (type (simple-array fixnum (*)) adj)
           (type fixnum from to))
  (let ((free-slot nil)
        (base (* 4 (1- from))))
    (declare (type (or fixnum null) free-slot)
             (type fixnum base))
    (loop for i of-type fixnum from 0 below 4
          for idx of-type fixnum = (+ base i)
          when (= (aref adj idx) to)
            do (return-from add-edge nil)
          when (and (null free-slot)
                    (< (aref adj idx) 0))
            do (setf free-slot idx))
    (assert free-slot () "Edge ~A -> ~A found no free slot" from to)
    (setf (aref adj free-slot) to)))

(defun parse-adjacencies (input)
  (multiple-value-bind (edges max-id) (parse-edges input)
    (let ((adj (make-array (* 4 max-id) :element-type 'fixnum
                                        :initial-element -1)))
      (dolist (edge edges)
        (add-edge adj (car edge) (cdr edge))
        (add-edge adj (cdr edge) (car edge)))
      (values adj max-id))))

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day6.txt")
      (multiple-value-bind (adj max-id) (parse-adjacencies (uiop:read-file-lines "../inputs/day6.txt"))
        (setq *input* adj
              *input-maxid* max-id))
      nil))

(defun node-degree (adj u)
  (declare (type (simple-array fixnum (*)) adj)
           (type fixnum u))
  (loop with base of-type fixnum = (* 4 (1- u))
        for i of-type fixnum from 0 below 4
        count (>= (aref adj (+ base i)) 0)))

(defun find-corners (adj max-id)
  (declare (type (simple-array fixnum (*)) adj)
           (type fixnum max-id))
  (let ((corners '()))
    (loop for id of-type fixnum from 1 to max-id
          when (= (node-degree adj id) 2)
            do (push id corners))
    corners))

(defun bfs-from-corner (adj start dist queue)
  (declare (type (simple-array fixnum (*)) adj dist queue)
           (type fixnum start))
  (fill dist -1)
  (let ((head 0)
        (tail 1))
    (declare (type fixnum head tail))
    (setf (aref dist (1- start)) 0
          (aref queue 0) start)
    (loop while (< head tail) do
          (let* ((u (aref queue head))
                 (d (aref dist (1- u)))
                 (base (* 4 (1- u)))
                 (next-d (1+ d)))
            (declare (type fixnum u d base next-d))
            (incf head)
            (loop for i of-type fixnum from 0 below 4
                  for v of-type fixnum = (aref adj (+ base i))
                  when (and (>= v 0)
                            (< (aref dist (1- v)) 0)) do
                    (setf (aref dist (1- v)) next-d
                          (aref queue tail) v)
                    (incf tail))))))

(defun part1 (adj max-id)
  (declare (type (simple-array fixnum (*)) adj)
           (fixnum max-id))
  (let ((corners (find-corners adj max-id))
        (queue (make-array max-id :element-type 'fixnum :initial-element 0))
        (d0 (make-array max-id :element-type 'fixnum :initial-element -1))
        (d1 (make-array max-id :element-type 'fixnum :initial-element -1))
        (d2 (make-array max-id :element-type 'fixnum :initial-element -1))
        (d3 (make-array max-id :element-type 'fixnum :initial-element -1)))
    (bfs-from-corner adj (car corners) d0 queue)
    (bfs-from-corner adj (cadr corners) d1 queue)
    (bfs-from-corner adj (caddr corners) d2 queue)
    (bfs-from-corner adj (cadddr corners) d3 queue)
    (let ((best-id -1)
          (best-ecc most-positive-fixnum))
      (declare (type fixnum best-id best-ecc))
      (loop for idx of-type fixnum from 0 below max-id
            for a of-type fixnum = (aref d0 idx)
            for b of-type fixnum = (aref d1 idx)
            for c of-type fixnum = (aref d2 idx)
            for d of-type fixnum = (aref d3 idx)
            when (and (>= a 0) (>= b 0) (>= c 0) (>= d 0)) do
              (let ((ecc (max a b c d)))
                (declare (type fixnum ecc))
                (when (< ecc best-ecc)
                  (setf best-ecc ecc
                        best-id (1+ idx)))))
      best-id)))

; This uses the fact that d00 = r + c, d01 = r + (span - c)
; So we have coordinates d00 + d01 = 2r + span ==> (d00 + d01 - span) / 2 = r
; d00 - d01 = 2c - span ==> (d00 - d01 + span) / 2 = c
(defun grid-rc (d00 d01 n id)
  (declare (type (simple-array fixnum (*)) d00 d01)
           (type fixnum n id))
  (let* ((idx (1- id))
         (a (aref d00 idx))
         (b (aref d01 idx))
         (span (1- n))
         (r (truncate (+ a b (- span)) 2))
         (c (truncate (+ a (- b) span) 2)))
    (declare (type fixnum idx a b span r c))
    (values r c)))

(defun count-active-nodes (adj max-id)
  (declare (type (simple-array fixnum (*)) adj)
           (type fixnum max-id))
  (loop for id of-type fixnum from 1 to max-id
        count (> (node-degree adj id) 0)))

(defun part2 (adj max-id &key (target-id 2026)
                              (p1 '(47 . 30))
                              (p2 '(29 . 59))
                              (p3 '(56 . 35)))
  (declare (type (simple-array fixnum (*)) adj)
           (type fixnum max-id target-id))
  (let* ((active-count (count-active-nodes adj max-id))
         (n (isqrt active-count))
         (span (1- n))
         (corners (find-corners adj max-id))
         (queue (make-array max-id :element-type 'fixnum :initial-element 0))
         (d00 (make-array max-id :element-type 'fixnum :initial-element -1))
         (d01 (make-array max-id :element-type 'fixnum :initial-element -1))
         (c00 (car corners)))
    (declare (type fixnum active-count n span c00))

    (bfs-from-corner adj c00 d00 queue)

    (let ((c01 (find-if (lambda (c) (= (aref d00 (1- c)) span))
                        (cdr corners))))
      (bfs-from-corner adj c01 d01 queue))

    ; x = x0 + ux * r + vx * c
    ; y = y0 + uy * r + vy * c
    ; we try cardinal directions, solve x0/y0 from given p1, and see
    ; if p2/p3 fit.
    (multiple-value-bind (r1 c1) (grid-rc d00 d01 n 1)
      (multiple-value-bind (r2 c2) (grid-rc d00 d01 n 2)
        (multiple-value-bind (r3 c3) (grid-rc d00 d01 n 3)
          (multiple-value-bind (rt ct) (grid-rc d00 d01 n target-id)
            (let ((x1 (car p1)) (y1 (cdr p1))
                  (x2 (car p2)) (y2 (cdr p2))
                  (x3 (car p3)) (y3 (cdr p3))
                  (dirs '((1 . 0) (-1 . 0) (0 . 1) (0 . -1))))
              (declare (type fixnum
                             r1 c1 r2 c2 r3 c3 rt ct
                             x1 y1 x2 y2 x3 y3))
              (dolist (u dirs)
                (dolist (v dirs)
                  (let ((ux (car u)) (uy (cdr u))
                        (vx (car v)) (vy (cdr v)))
                    (declare (type fixnum ux uy vx vy))
                    (when (zerop (+ (* ux vx) (* uy vy)))
                      (let ((x0 (- x1 (+ (* ux r1) (* vx c1))))
                            (y0 (- y1 (+ (* uy r1) (* vy c1)))))
                        (declare (type fixnum x0 y0))
                        (when (and (= (+ x0 (* ux r2) (* vx c2)) x2)
                                   (= (+ y0 (* uy r2) (* vy c2)) y2)
                                   (= (+ x0 (* ux r3) (* vx c3)) x3)
                                   (= (+ y0 (* uy r3) (* vy c3)) y3))
                          (return-from part2
                            (values (+ x0 (* ux rt) (* vx ct))
                                    (+ y0 (* uy rt) (* vy ct))))))))))
              (error "No match?"))))))))

(defun main ()
  (format t "== Sample:~%")
  (multiple-value-bind (adj max-id) (parse-adjacencies *sample*)
    (format t "Part 1: ~A~%" (part1 adj max-id))
    (multiple-value-bind (x y) (part2 adj max-id :p1 '(11 . 20)
                                                 :p2 '(10 . 22)
                                                 :p3 '(12 . 20)
                                                 :target-id 7)
      (format t "Part 2: ~A,~A~%" x y)))
  (when (not (load-input))
    (format t "User input not found in inputs/~%")
    (return-from main))
  (format t "== User:~%")
  (format t "Part 1: ~A~%" (part1 *input* *input-maxid*))
  (multiple-value-bind (x y) (part2 *input* *input-maxid*)
    (format t "Part 2: ~A,~A~%" x y)))
