;;; AoC day 3 -- squares of trees.
;;; Part 1: axis-aligned squares.  Part 2: squares of any orientation.

(load "matrix-stuff.lisp")

(defconstant +tree+ #\#)

(defun tree-p (map row col)
  (and (in-bounds-p map row col)
       (char= +tree+ (aref map row col))))

(defun trees (map)
  (loop for row from 0 below (rows map)
        append (loop for col from 0 below (cols map)
                     when (tree-p map row col)
                       collect (cons row col))))

;;; p and q are the top and right corners of a square; the other two corners
;;; come from rotating the vector p->q by 90 degrees.
(defun square-p (map p q)
  (let* ((dr (- (car q) (car p)))
         (dc (- (cdr q) (cdr p)))
         (c3 (cons (+ (car q) dc) (- (cdr q) dr)))   ; bottom corner
         (c4 (cons (+ (car p) dc) (- (cdr p) dr))))  ; left corner
    (and (tree-p map (car c3) (cdr c3))
         (tree-p map (car c4) (cdr c4)))))

;;; part 2: every square, rotated or not
(defun part2 (map)
  (let ((trees (trees map)))
    (loop for p in trees
          summing (loop for q in trees
                   when (and (>= (car q) (car p))    ; q at or below p
                              (> (cdr q) (cdr p)))   ; q strictly right of p
                     counting (square-p map p q)))))

;;; part 1: the axis-aligned subset of part 2 (q on the same row as p)
(defun part1 (map)
  (let ((trees (trees map)))
    (loop for p in trees
          summing (loop for q in trees
                   when (and (= (car q) (car p))      ; same row
                              (> (cdr q) (cdr p)))     ; strictly right of p
                     counting (square-p map p q)))))

(let ((map (read-map "input")))
  (format t "part 1: ~a~%part 2: ~a~%" (part1 map) (part2 map)))
