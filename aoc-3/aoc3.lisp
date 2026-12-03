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

(defun grid-at (input row col)
  (when (and (<= 0 row (1- (length input)))
             (<= 0 col (1- (length (aref input 0)))))
    (schar (aref input row) col)))

(defun square-p (input i1 j1 i2 j2 i3 j3 i4 j4)
  (and (eq (grid-at input i1 j1) #\#)
       (eq (grid-at input i2 j2) #\#)
       (eq (grid-at input i3 j3) #\#)
       (eq (grid-at input i4 j4) #\#)))

(defun part1 (input)
  (let* ((height (length input))
         (width (length (aref input 0)))
         (max-side (min width height))
         (total 0))
    (dotimes (side max-side total)
      (when (plusp side)
        (dotimes (i (- height side))
          (dotimes (j (- width side))
            (when (square-p input i j
                            (+ i side) j
                            i (+ j side)
                            (+ i side) (+ j side))
              (incf total))))))))

(defun diag-p (input row1 col1 row2 col2)
  (let ((dr (- row2 row1))
        (dc (- col2 col1)))
    (square-p input row1 col1
              row2 col2
              (+ row1 dc) (- col1 dr)
              (+ row2 dc) (- col2 dr))))

(defun part2 (input)
  (let ((height (length input))
        (width (length (aref input 0)))
        (total 0))
    (dotimes (i1 height total)
      (dotimes (j1 width)
        (when (eq (grid-at input i1 j1) #\#)
          (loop for i2 from i1 below height do
            (loop for j2 from (1+ j1) below width
                  when (diag-p input i1 j1 i2 j2)
                    do (incf total))))))))

(defun main ()
  (format t "== Samples (part 1):~%")
  (loop for sample in *samples-1*
        do (format t "~A~%~A~%" sample (part1 sample)))
  (format t "== Samples (part 2):~%")
  (loop for sample in *samples-2*
        do (format t "~A~%~A~%" sample (part2 sample)))
  (if (load-input)
      (progn
        (format t "== User:~%")
        (format t "Part 1: ~A~%" (part1 *input*))
        (format t "Part 2: ~A~%" (part2 *input*)))
      (format t "User input not found in inputs/~%")))
