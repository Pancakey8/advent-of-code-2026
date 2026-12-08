(require 'uiop)

(defvar *sample*
  '(#.(coerce "abcde" 'simple-base-string)
    60
    8))

(defvar *input* nil)

(defun parse-input (input)
  (destructuring-bind (seed start len) input
    (list (coerce (subseq seed 6) 'simple-base-string)
          (parse-integer start :start 16)
          (parse-integer len :start 17))))

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day8.txt")
      (setq *input* (parse-input (uiop:read-file-lines "../inputs/day8.txt")))
      nil))

(defun make-password (seed start len)
  (declare (type simple-base-string seed))
  (let* ((gen-count (+ start len -1))
         (buf (make-string gen-count :element-type 'base-char)))
    (declare (type simple-base-string buf))
    (replace buf seed)
    (do ((from 0)
         (to (length seed))
         (width 1))
        ((>= to gen-count)
         (subseq buf (1- start) (+ start len -1)))
      (let ((n (min width (- gen-count to))))
        (loop for i from 0 below n
              do (setf (aref buf (+ to i))
                       (aref buf (+ from width -1 (- i))))))
      (incf from)
      (incf to width)
      (incf width))))

;; L0 = seed length
;; L1 = L0 + 1
;; L2 = L0 + 1 + 2
;; Ln = L0 + n(n + 1) / 2
;; n(n+1)/2 >= target - L0
;; d = (target - L0 - 1)
;; n^2 + n - 2d >= 0
;; n >= (-1 + sqrt(1 + 8d)) / 2
;; Block is from L(n-1) to Ln
;; off = target - L(n - 1) = d - n(n - 1) / 2 
;; copy source is at n, up to 2n - 1 (last index).
;; then position is at (2n - 1 - off), new target.
(defun buf-char (seed pos)
  (declare (type simple-base-string seed))
  (let ((l0 (length seed)))
    (loop while (> pos l0)
          for d = (- pos l0 1)
          for n = (ash (1+ (isqrt (1+ (* 8 d)))) -1)
          for start = (ash (* n (1- n)) -1)
          for off = (- d start)
          do (setf pos (- (* 2 n) 1 off))
          finally (return (char seed (1- pos))))))

(defun part2 (seed start len)
  (let ((base (+ start (expt 10 14)))
        (pass (make-string len :element-type 'base-char)))
    (dotimes (i len pass)
      (setf (aref pass i) (buf-char seed (+ base i))))))

(defun main ()
  (format t "== Sample:~%")
  (format t "Part 1: ~A~%" (apply #'make-password *sample*))
  (format t "Part 2: ~A~%" (apply #'part2 *sample*))
  (when (not (load-input))
    (format t "User input not found in inputs/~%")
    (return-from main))
  (format t "== User:~%")
  (format t "Part 1: ~A~%" (apply #'make-password *input*))
  (format t "Part 2: ~A~%" (apply #'part2 *input*)))
