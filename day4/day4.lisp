(defconstant +wildcard+ #\?)

(defun wildcardp (c)
  (char= c +wildcard+))

(defun read-lines (file)
  (with-open-file (in file)
    (loop for line = (read-line in nil)
          while line collect line)))

(defun matches-p (label k)
  (let ((pattern (make-array k :initial-element +wildcard+)))
    (loop for i from 0 below (length label)
          for j = (mod i k)
          for c = (char label i)
          do (cond ((wildcardp c) nil)
                   ((wildcardp (aref pattern j))
                    (setf (aref pattern j) c))
                   ((char= (aref pattern j) c) nil)
                   (t (return-from matches-p nil)))
          finally (return t))))

(defun min-pattern (label)
  (loop for k from 1 to (length label)
        when (matches-p label k)
          return k
        finally (return (length label))))

(defun part1 (labels)
  (loop for label in labels
        summing (min-pattern label)))

(defun part2 (labels)
  (min-pattern (apply #'concatenate 'string labels)))

(let ((labels (read-lines "input")))
  (format t "part 1: ~a~%part 2: ~a~%" (part1 labels) (part2 labels)))
