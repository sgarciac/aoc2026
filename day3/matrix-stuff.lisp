;;; Grid helpers.  A map is a 2D character array indexed by (row, col).

(defun read-map (file)
  (let* ((lines (with-open-file (s file)
                  (loop for line = (read-line s nil) while line collect line)))
         (rows (length lines))
         (cols (length (first lines)))
         (m (make-array (list rows cols) :element-type 'character)))
    (loop for line in lines
          for row from 0 below rows
          do (loop for col from 0 below cols
                   do (setf (aref m row col) (char line col))))
    m))

(defun rows (m) (array-dimension m 0))
(defun cols (m) (array-dimension m 1))

(defun in-bounds-p (m row col)
  (and (<= 0 row) (< row (rows m))
       (<= 0 col) (< col (cols m))))
