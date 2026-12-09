(require 'uiop)

(defvar *sample*
  '(".........."
    ".|.F..|..."
    "..|....-.."
    "...L.F-..J"
    "L...#...-."
    ".....-...|"
    "..7#L..|.."
    "|........."
    "..||..-.-."
    ".........."))

(defvar *input* nil)

(defparameter *shapes*
  '(#\| #\- #\F #\7 #\L #\J))
(defparameter *costs* #(2 3 5 7 11 13))
;; N S W E
(defparameter *dr* #(-1 1 0 0))
(defparameter *dc* #(0 0 -1 1))
;; logbitp gives LSB to MSB
;; 3 2 1 0
;; E W S N
(defparameter *directions*
  #(#b0011
    #b1100
    #b1010
    #b0110
    #b1001
    #b0101))
;; S N E W
(defparameter *opposite* #(1 0 3 2))

(defun parse-grid (input)
  (let* ((rows (length input))
         (cols (length (first input)))
         (grid (make-array (list rows cols) :element-type 'base-char)))
    (loop for line in input
          for r from 0 do
            (dotimes (c cols)
              (setf (aref grid r c) (char line c))))
    grid))

(defun load-input ()
  (if (uiop:file-exists-p "../inputs/day9.txt")
      (setq *input* (parse-grid (uiop:read-file-lines "../inputs/day9.txt")))
      nil))

(defun char-mask (chr)
  (case chr
    (#\# 0)
    (#\. #b111111)
    (t (let ((pos (position chr *shapes*)))
         (if pos
             (ash 1 pos)
             (error "Invalid character: ~S" chr))))))

(defun shape-dir-p (shape dir)
  (logbitp dir (aref *directions* shape)))

;; A shape fits a position if for all neighbors:
;; a) The neighbor is a wall or out of bounds, then the shape must not have a leg there.
;; b) Check the neighbor's mask, it has a possible shape s.t. we have a leg <=> they have a leg.

(defun edge-fit-p (grid masks r c shape d)
  (let* ((rows (array-dimension grid 0))
         (cols (array-dimension grid 1))
         (dr (aref *dr* d))
         (dc (aref *dc* d))
         (nr (+ r dr))
         (nc (+ c dc))
         (want-leg (shape-dir-p shape d)))
    (if (or (< nr 0) (>= nr rows)
            (< nc 0) (>= nc cols)
            (char= (aref grid nr nc) #\#))
        (not want-leg)
        (let ((nmask (aref masks nr nc))
              (opp (aref *opposite* d)))
          (loop for nb-shape from 0 below 6
                  thereis (and (logbitp nb-shape nmask)
                               (eq (not (null (shape-dir-p nb-shape opp)))
                                   (not (null want-leg)))))))))

(defun valid-shape-p (grid masks r c shape)
  (loop for d from 0 below 4
        for dr across *dr*
        for dc across *dc*
        for nr = (+ r dr)
        for nc = (+ c dc)
        always (edge-fit-p grid masks r c shape d)))

(defun compute-mask (grid masks r c)
  (if (char= (aref grid r c) #\#)
      0
      (let ((next 0))
          (dotimes (shape 6 next)
            (when (and (logbitp shape (aref masks r c))
                       (valid-shape-p grid masks r c shape))
              (setf next (logior next (ash 1 shape))))))))

(defun mask-char (grid masks r c)
  (cond
    ((char= (aref grid r c) #\#) #\#)
    ((= (logcount (aref masks r c)) 1)
     (nth (1- (integer-length (aref masks r c))) *shapes*))
    (t #\.)))

(defun print-solved (grid masks)
  (let ((rows (array-dimension grid 0))
        (cols (array-dimension grid 1)))
    (dotimes (r rows)
      (dotimes (c cols)
        (write-char (mask-char grid masks r c)))
      (terpri))))

(defun part1 (grid)
  (let* ((rows (array-dimension grid 0))
         (cols (array-dimension grid 1))
         (masks (make-array (list rows cols)
                            :element-type '(unsigned-byte 6)
                            :initial-element 0))
         (queue '()))
    (dotimes (r rows)
      (dotimes (c cols)
        (setf (aref masks r c) (char-mask (aref grid r c)))
        (push (cons r c) queue)))

    (loop while queue do
          (let* ((cell (pop queue))
                 (r (car cell))
                 (c (cdr cell))
                 (old-mask (aref masks r c))
                 (new-mask (compute-mask grid masks r c)))
            (unless (= old-mask new-mask)
              (setf (aref masks r c) new-mask)
              (loop for dr across *dr*
                    for dc across *dc*
                    for nr = (+ r dr)
                    for nc = (+ c dc)
                    when (and (<= 0 nr (1- rows))
                              (<= 0 nc (1- cols))
                              (char/= (aref grid nr nc) #\#))
                      do (push (cons nr nc) queue)))))

    ;; (print-solved grid masks)

    (let ((total 0))
      (dotimes (r rows total)
        (dotimes (c cols)
          (let ((m (aref masks r c)))
            (when (= (logcount m) 1)
              (incf total (* (aref *costs* (1- (integer-length m)))
                             (+ 1 r (* 1000 c)))))))))))

