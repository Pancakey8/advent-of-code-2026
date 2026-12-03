(require 'uiop)

(defvar *samples-1*
  '(#("#.#.#" "....." "#.#.#" "....." "#.#.#")
    #("#..#" ".##." ".##." "#..#")
    #("#####" "#####" "#####" "#####" "#####")))

(defvar *samples-2*
  '(#("#..#..#" "......." "......." "#..#..#" "......." "......." "#..#..#")
    #("..#...." "....#.." ".#....#" "...#..." "#....#." "..#...." "....#..")
    #("#######" "#######" "#######" "#######" "#######" "#######" "#######")))

(defvar *input* nil)

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day3.txt")
      (setq *input* (coerce (uiop:read-file-lines "../inputs/day3.txt") 'simple-vector))
      nil))

(defun make-grid (input)
  (let* ((height (length input))
         (width (length (aref input 0)))
         (grid (make-array (* height width) :element-type 'bit
                                            :initial-element 0)))
    (dotimes (r height (values grid height width))
      (let ((row (aref input r))
            (offset (* r width)))
        (dotimes (c width)
          (when (char= (schar row c) #\#)
            (setf (sbit grid (+ offset c)) 1)))))))

(declaim (inline grid-at square-p diag-p))

(defun grid-at (grid height width row col)
  (declare (optimize (speed 3) (safety 0))
           (type (simple-array bit (*)) grid)
           (type fixnum height width row col))
  (if (and (<= 0 row) (< row height)
           (<= 0 col) (< col width))
      (sbit grid (+ (the fixnum (* row width)) col))
      0))

(defun square-p (grid h w i1 j1 i2 j2 i3 j3 i4 j4)
  (declare (optimize (speed 3) (safety 0))
           (type (simple-array bit (*)) grid)
           (type fixnum h w i1 j1 i2 j2 i3 j3 i4 j4))
  (= 1
     (logand (grid-at grid h w i1 j1)
             (grid-at grid h w i2 j2)
             (grid-at grid h w i3 j3)
             (grid-at grid h w i4 j4))))

(defun part1 (grid height width)
  (let* ((max-side (min width height))
         (total 0))
    (dotimes (side max-side total)
      (when (plusp side)
        (dotimes (i (- height side))
          (dotimes (j (- width side))
            (when (square-p grid height width
                            i j
                            (+ i side) j
                            i (+ j side)
                            (+ i side) (+ j side))
              (incf total))))))))

(defun diag-p (grid h w row1 col1 row2 col2)
  (declare (optimize (speed 3) (safety 0))
           (type (simple-array bit (*)) grid)
           (type fixnum h w row1 col1 row2 col2))
  (let ((dr (- row2 row1))
        (dc (- col2 col1)))
    (declare (type fixnum dr dc))
    (square-p grid h w
              row1 col1
              row2 col2
              (+ row1 dc) (- col1 dr)
              (+ row2 dc) (- col2 dr))))

(defun part2 (grid height width)
  (let ((total 0))
    (dotimes (i1 height total)
      (dotimes (j1 width)
        (when (= (grid-at grid height width i1 j1) 1)
          (loop for i2 from i1 below height do
            (loop for j2 from (1+ j1) below width
                  when (diag-p grid height width
                               i1 j1
                               i2 j2)
                    do (incf total))))))))

(defun main ()
  (format t "== Samples (part 1):~%")
  (loop for sample in *samples-1*
        do (multiple-value-bind (grid h w) (make-grid sample)
             (format t "~A~%~A~%" sample (part1 grid h w))))
  (format t "== Samples (part 2):~%")
  (loop for sample in *samples-2*
        do (multiple-value-bind (grid h w) (make-grid sample)
             (format t "~A~%~A~%" sample (part2 grid h w))))
  (if (load-input)
      (multiple-value-bind (grid h w) (make-grid *input*)
        (format t "== User:~%")
        (format t "Part 1: ~A~%" (part1 grid h w))
        (format t "Part 2: ~A~%" (part2 grid h w)))
      (format t "User input not found in inputs/~%")))

