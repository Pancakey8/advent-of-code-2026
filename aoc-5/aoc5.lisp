(require 'uiop)

(defvar *sample*
  '((:DIGIT 9) (:MULT 9) (:DIV 2) (:REPLACE 1 9) :OCT :BKSP))

(defvar *input* nil)

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day5.txt")
      (setq *input* (parse-actions (uiop:read-file-line "../inputs/day5.txt")))
      nil))

(defun try-oct (str)
  (when (string= str "[oct]")
    :oct))

(defun try-bksp (str)
  (when (string= str "[bksp]")
    :bksp))

(defun try-mult (str)
  (let ((digit (and (= (length str) 4)
                    (char= (char str 0) #\[)
                    (char= (char str 1) #\*)
                    (char= (char str 3) #\])
                    (digit-char-p (char str 2)))))
    (when digit
      (list :mult digit))))

(defun try-div (str)
  (let ((digit (and (= (length str) 4)
                    (char= (char str 0) #\[)
                    (char= (char str 1) #\/)
                    (char= (char str 3) #\])
                    (digit-char-p (char str 2)))))
    (when digit
      (list :div digit))))

(defun try-replace (str)
  (when (= (length str) 6)
    (let ((from (digit-char-p (char str 1)))
          (to (digit-char-p (char str 4))))
      (when (and (char= (char str 0) #\[)
                 from
                 (char= (char str 2) #\-)
                 (char= (char str 3) #\>)
                 to
                 (char= (char str 5) #\]))
        (list :replace from to)))))

(defun try-digit (str)
  (let ((digit (and (= (length str) 3)
                    (char= (char str 0) #\[)
                    (char= (char str 2) #\])
                    (digit-char-p (char str 1)))))
    (when digit
      (list :digit digit))))

(defun parse-actions (str)
  (loop for word in (uiop:split-string str)
        collect (or (try-oct word)
                    (try-bksp word)
                    (try-mult word)
                    (try-div word)
                    (try-replace word)
                    (try-digit word))))

(defun in-oct (val)
  (do ((n val)
       (o 0)
       (i 1))
      ((<= n 0) o)
    (incf o (* (mod n 8) i))
    (setf n (truncate n 8))
    (setf i (* 10 i))))

(defun replace-digit (val a b)
  (when (= val 0)
    (return-from replace-digit
      (if (= a 0) b 0)))

  (do ((n val)
       (res 0)
       (i 1))
      ((<= n 0) res)
    (let ((digit (mod n 10)))
      (when (= digit a)
        (setf digit b))
      (incf res (* i digit))
      (setf n (truncate n 10))
      (setf i (* 10 i)))))

(defun apply-action (val action)
  (etypecase action
    (symbol
     (ecase action
       (:oct (in-oct val))
       (:bksp (values (truncate val 10)))))
    (cons
     (ecase (car action)
       (:digit (+ (* 10 val) (cadr action)))
       (:mult (* val (cadr action)))
       (:div (values (truncate val (cadr action))))
       (:replace (replace-digit val (cadr action) (caddr action)))))))

(defun part1 (input)
  (let ((seen (make-array 1000 :element-type 'bit :initial-element 0))
        (queue (make-array 1000 :element-type 'fixnum))
        (prev-end 0)
        (tail 1)
        (total 0))
    (setf (sbit seen 0) 1
          (aref queue 0) 0)
    (dotimes (step 3)
      (let ((end tail))
        (loop for i from prev-end below end
              for val = (aref queue i) do
              (dolist (act input)
                (let ((next-val (apply-action val act)))
                  (assert (<= 0 next-val 999))
                  (when (zerop (sbit seen next-val))
                    (setf (sbit seen next-val) 1
                          (aref queue tail) next-val)
                    (incf tail)
                    (incf total next-val)))))
        (setf prev-end end)))
    total))

(defun part2 (input)
  (let ((seen (make-array 10000 :element-type 'bit :initial-element 0))
        (queue (make-array 10000 :element-type 'fixnum))
        (head 0)
        (tail 1)
        (total 0))
    (setf (sbit seen 0) 1
          (aref queue 0) 0)
    (loop while (< head tail)
          for val = (aref queue head) do
          (incf head)
          (dolist (act input)
            (let ((next-val (apply-action val act)))
              (when (and (< next-val 10000)
                         (zerop (sbit seen next-val)))
                (setf (sbit seen next-val) 1
                      (aref queue tail) next-val)
                (incf tail)
                (incf total next-val)))))
    total))

(defun main ()
  (format t "== Sample:~%")
  (format t "Part 1: ~A~%" (part1 *sample*))
  (format t "Part 2: ~A~%" (part2 *sample*))
  (when (not (load-input))
    (format t "User input not found in inputs/~%")
    (return-from main))
  (format t "== User:~%")
  (format t "Part 1: ~A~%" (part1 *input*))
  (format t "Part 2: ~A~%" (part2 *input*)))
