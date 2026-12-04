;; pl = pattern length
;; l = label
;; p = pattern
;; pl = pattern length
;; lc =  label character
;; pc = pattern character
;; #\? = wildcard
(defun wildcardp (c) (char= c #\?))

(defun read-lines (file)
  (with-open-file (in file)
    (loop for line = (read-line in nil)
          while line collect line)))

(defun match-color (l p i)
  (let* ((pl (length p))
	 (j (mod i pl))
	 (lc (char l i))
	 (pc (char p j)))
    (cond ((wildcardp lc) p)
	  ((wildcardp pc)
	   (setf (aref p j) lc)
	   p)
	  ((char= pc lc) p)
	  (t nil))))

(defun matches (l pl)
  (let ((pattern (subseq l 0 pl)))
    (loop for i from 0 below (length l)
	  while (match-color l pattern i)
	  finally (return (= i (length l))))))

(defun min-pattern (l)
  (loop for i from 1 below (length l)
	while (not (matches l i))
	finally (return i)))

;; part 1
(let* ((lines (read-lines "input")))
  (loop for line in lines
	summing (min-pattern line)))

;; part 2
(let* ((lines (read-lines "input")))
  (min-pattern (apply #'concatenate 'string lines)))
