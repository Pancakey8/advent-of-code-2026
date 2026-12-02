(require 'uiop)

(defvar *sample*
  '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))

(defvar *input*
  nil)

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day1.txt")
      (setq *input* (loop for line in (uiop:read-file-lines "../inputs/day1.txt")
                          collect (parse-integer line)))
      nil))

(defun freq-table (lst)
  (let ((freqs (make-hash-table)))
    (dolist (id lst)
      (incf (gethash id freqs 0)))
    freqs))

(defun table-alist (tbl)
  (let ((alist nil))
    (maphash (lambda (id freq)
               (push (cons id freq) alist))
             tbl)
    alist))

(defun top-n-by (input predicate &optional (n 3))
  (let* ((freqs (freq-table input))
         (alist (table-alist freqs))
         (sorted (sort alist predicate :key #'cdr)))
    (reduce #'* (subseq sorted 0 n) :key #'car)))

(defun part1 (input)
  (top-n-by input #'>))

(defun part2 (input)
  (top-n-by input #'<))

(defun main ()
  (format t "== Sample:~%")
  (format t "Part 1: ~A~%" (part1 *sample*))
  (format t "Part 2: ~A~%" (part2 *sample*))
  (if (load-input)
      (progn
        (format t "== User:~%")
        (format t "Part 1: ~A~%" (part1 *input*))
        (format t "Part 2: ~A~%" (part2 *input*)))
      (format t "User input not found in inputs/~%")))
