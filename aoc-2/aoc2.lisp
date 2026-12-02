(require 'uiop)

(defvar *samples*
  '("roygbv"
    "vbgyor"
    "vvvvvv"))

(defvar *samples-2*
  '("vrvbvg"
    "groovyyoyo"
    "roygbvroygbvroygbv"))

(defvar *input*
  nil)

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day2.txt")
      (setq *input* (uiop:read-file-string "../inputs/day2.txt"))
      nil))

(defun location (chr)
  (position chr "roygbv"))

(defun distance (x y)
  (1+ (mod (- y x 1) 6)))

(defun part1 (input)
  (loop with step = 0
        with pos = 0
        for chr across input
        for loc = (location chr)
        when loc
          do (setf step (distance pos loc)
                   pos (+ pos step))
          and sum step))

(defun part2 (input)
  (part1
   (sort input (lambda (x y)
                 (when (and (location x)
                            (location y))
                   (> (distance 0 (location x))
                      (distance 0 (location y))))))))

(defun main ()
  (format t "== Samples (part 1):~%")
  (loop for sample in *samples*
        do (format t "~A: ~A~%" sample (part1 sample)))
  (format t "== Samples (part 2):~%")
  (loop for sample in *samples-2*
        do (format t "~A: ~A~%" sample (part2 sample)))
  (if (load-input)
      (progn
        (format t "== User:~%")
        (format t "Part 1: ~A~%" (part1 *input*))
        (format t "Part 2: ~A~%" (part2 *input*)))
      (format t "User input not found in inputs/~%")))
