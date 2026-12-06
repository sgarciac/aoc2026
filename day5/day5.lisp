(defun bksp (n) (if (= 1 (length n)) "0" (subseq n 0 (1- (length n)))))
(defun oct (n) (format nil "~O" (parse-integer n)))

(defun nine (n) (if (string= n "0") "9" (format nil "~A~A" n 9)))
(defun mul9 (n) (princ-to-string (* (parse-integer n) 9)))
(defun div2 (n) (princ-to-string (floor (/ (parse-integer n) 2))))

(defun div3 (n) (princ-to-string (floor (/ (parse-integer n) 3))))
(defun mul5 (n) (princ-to-string (* (parse-integer n) 5)))
(defun mul7 (n) (princ-to-string (* (parse-integer n) 7)))
(defun one (n) (if (string= n "0") "1" (format nil "~A~A" n 1)))
(defun six (n) (if (string= n "0") "6" (format nil "~A~A" n 6)))
(defun zero-to-eight (n) (substitute #\8 #\0 n))
(defun one-to-nine (n) (substitute #\9 #\1 n))

(setf *input* (list #'div3 #'mul5 #'mul7 #'one #'six #'bksp #'oct #'zero-to-eight #'one-to-nine))
(setf *example* (list #'nine #'mul9 #'div2 #'oct #'bksp #'one-to-nine))

(defun cartesian-power (buttons n)
  (if (zerop n)
      (list nil)
      (loop for rest in (cartesian-power buttons (1- n))
            append
            (loop for x in buttons
                  collect (cons x rest)))))

(defun apply-buttons (buttons)
  (loop
    for s = "0" then (funcall button s)
    for button in buttons
    finally (return (parse-integer s))))

(defun apply-n-buttons (buttons n)
  (loop for fs in (cartesian-power buttons n)
		      collecting
		      (apply-buttons fs)))

(defun part1 (buttons limit)
  (apply #'+
	 (remove-duplicates
	  (loop for n from 1 upto limit
		appending (apply-n-buttons buttons n)
		))))

(part1 *example* 3)

;;; part2
(defun part2 (known unknown buttons)
  (if (not unknown)
      known
      (let ((successors
	      (remove-duplicates
	       (remove-if
		(lambda (c)
		  (or
		   (> (length c) 4)
		  (member c known :test #'string=)
		  (member c unknown :test #'string=)))
	       (mapcar 
		(lambda (button) (funcall button (car unknown))) buttons)
	       )
	       :test #'string=
	       )))
	(part2 (cons (car unknown) known)
	       (append (cdr unknown) successors)
	       buttons))))

;(time (loop for s in (part2 '() '("0") *input*) summing (parse-integer s)))
	       
			
