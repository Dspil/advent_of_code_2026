(defvar input (uiop:read-file-lines "input.txt"))
(defvar rows (length input))
(defvar columns (length (car input)))
(defvar matrix (make-array (list rows columns)
                           :initial-contents
                           input))

(defun line-trees (r)
  (apply #'vector
         (loop for i from 0 below columns
               when (eq (aref matrix r i) #\#)
                 collect i)))

(defun check-square (r c1 c2)
  (let ((bot (+ r (- c2 c1))))
    (and (< bot rows)
         (eq (aref matrix bot c1) #\#)
         (eq (aref matrix bot c2) #\#))))

(defun check-rotated-square (r1 c1 r2 c2)
  (let* ((rd (- r2 r1))
         (cd (- c2 c1))
         (r3 (+ r2 cd))
         (c3 (- c2 rd))
         (r4 (- r3 rd))
         (c4 (- c3 cd)))
    (and
     (< r4 rows)
     (>= c4 0)
     (eq (aref matrix r3 c3) #\#)
     (eq (aref matrix r4 c4) #\#))))

(defvar all-line-trees
  (apply #'vector
         (loop for r from 0 below rows
               collect (line-trees r))))

(print
 (loop for r from 0 below rows
       for trees = (aref all-line-trees r)
       sum (loop for c1 from 0 below (- (length trees) 1)
                 sum (loop for c2 from (+ c1 1) below (length trees)
                           when (check-square r (aref trees c1) (aref trees c2))
                             sum 1))))

(print
 (loop for r1 from 0 below (- rows 1)
       for trees = (aref all-line-trees r1)
       sum
       (loop for c1ref from 0 below (length trees)
             sum
             (loop for r2 from r1 below (- rows 1)
                   for trees2 = (aref all-line-trees r2)
                   sum
                   (loop for c2ref from 0 below (length trees2)
                         for c1 = (aref trees c1ref)
                         for c2 = (aref trees2 c2ref)
                         while (< (+ r2 (- c2 c1)) rows)
                         when (and
                               (> c2 c1)
                               (check-rotated-square r1 c1 r2 c2))
                           sum 1)))))
