(require 'uiop)

(defvar *samples*
  '("rgbrgbrgbr"
    "?rv"
    "o??v???y"
    "??bg?v??"
    "??b?????"
    "???"))

(defvar *input-1* nil)
(defvar *input-2* nil)

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day4.txt")
      (progn
        (setq *input-1* (uiop:read-file-lines "../inputs/day4.txt"))
        (setq *input-2* (remove #\Newline (uiop:read-file-string "../inputs/day4.txt"))))
      nil))

;; Good visualisation, but unused:
(defun slices (str n)
  (loop for i from 0 below (length str) by n
        collect (subseq str i (min (+ i n) (length str)))))

(defun placements (slices)
  (loop for slice in slices
        append (loop for ch across slice
                     for pos from 0
                     when (find ch "roygbv")
                       collect (cons ch pos))))

(defun repeat-to-n (str n)
  (let ((len (length str))
        (result (make-string n)))
    (loop for i below n do
      (setf (char result i) (char str (mod i len))))
    result))

;; Actual solution bits:
(defun periodic-p (str period)
  (let ((pattern (make-array period :initial-element nil)))
    (loop for ch across str
          for i from 0
          unless (char= ch #\?)
            do (let* ((slot (mod i period))
                      (prev (aref pattern slot)))
                 (when (and prev (char/= prev ch))
                   (return-from periodic-p nil))
                 (setf (aref pattern slot) ch)))
    t))

(defun shortest-period (str)
  (loop for period from 1 to (length str)
        when (periodic-p str period)
          return period))

(defun main ()
  (format t "== Samples:~%")
  (loop for sample in *samples*
        for shortest = (shortest-period sample)
        do (format t "~A: ~A~%" sample shortest)
        sum shortest into total
        finally (format t "* Total: ~A~%" total))
  (when (not (load-input))
    (format t "User input not found in inputs/~%")
    (return-from main))
  (format t "== User:~%")
  (format t "Part 1: ~A~%" (loop for line in *input-1* sum (shortest-period line)))
  (format t "Part 2: ~A~%" (shortest-period *input-2*)))
