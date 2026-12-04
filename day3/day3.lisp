(load "matrix-stuff.lisp")
(defconstant +empty+ #\.)
(defconstant +tree+ #\#)

;; part 1
(defun tree-p (map row col) (char= +tree+ (val map (make-pos row col))))

(defun square-p (map row col length)
  (and
   (tree-p map row col)
   (tree-p map row (+ col length))
   (tree-p map (+ row length) (+ col length))
   (tree-p map (+ row length) col)))

(loop
  with map = (read-map "input")
  for row from 0 below (1- (rows map))
  summing (loop for col from 0 below (1- (cols map))
	   summing (loop for k from 1 below
				 (min (- (cols map) col)
				      (- (rows map) row))
		    count (square-p map row col k))))

;; part 2
(defun square-p (map row1 col1 row2 col2)
  (let* ((deltax (- col2 col1))
	 (deltay (- row2 row1))
	 (col3 (- col2 deltay))
	 (row3 (+ row2 deltax))
	 (col4 (- col1 deltay))
	 (row4 (+ row1 deltax)))
    (when (and (within-bounds map (make-pos row3 col3))
	       (within-bounds map (make-pos row4 col4))
	       (tree-p map row3 col3)
	       (tree-p map row4 col4))
      t)))

(defun part2 (map)
  (loop
    for row from 0 below (rows map)
    summing (loop for col from 0 below (cols map)
	     when (tree-p map row col)
	       summing (loop for i from row below (rows map)
			summing (loop for j from (1+ col) below (cols map)
				 when (tree-p map i j)
				   counting (square-p map row col i j))))))


