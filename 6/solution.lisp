(defun parse-line (l)
  (map 'list #'parse-integer
       (uiop:split-string l :separator '(#\- #\,))))

(defvar input (loop for l in (uiop:read-file-lines "input.txt")
                    collect (parse-line l)))

(defvar node-dict-size (apply #'max
                              (map 'list (lambda (l) (apply #'max l))
                                   input)))

(defvar nodes (make-array (list (+ node-dict-size 1)) :initial-element -1))

(defvar size 0)
(loop for l in input
      do (loop for n in l
               when (eq -1 (aref nodes n))
                 do (progn
                      (setf (aref nodes n) size)
                      (incf size))))

(defvar grid-side (floor (sqrt size)))

(defvar grid (make-array (list grid-side grid-side) :initial-element -1))
(defvar reverse-grid (make-array (list size) :initial-element '(-1 . -1)))

(defvar adj (make-array (list size) :initial-element '()))

(loop for l in input
      for n = (car l)
      for idn = (aref nodes n)
      for neighbors = (cdr l)
      do (loop for neigh in neighbors
               for idneigh = (aref nodes neigh)
               do (progn
                    (push idneigh (aref adj idn))
                    (push idn (aref adj idneigh)))))

(defun neighbors (n)
  (aref adj n))

(defun neighbors-excluding (n ns)
  (loop for neigh in (aref adj n)
        when (not (member neigh ns))
          collect neigh))

(defvar corner (loop for n from 0 below size
                     when (= (length (neighbors n)) 2)
                       return n))

(defun put-node (n r c)
  (setf (aref grid r c) n)
  (setf (aref reverse-grid n) (cons r c)))

(put-node corner 0 0)
(let ((n (neighbors corner)))
  (put-node (car n) 0 1)
  (put-node (cadr n) 1 0))

(loop for c from 1 below (- grid-side 1)
      for neigh = (neighbors-excluding (aref grid 0 c)
                                       (list (aref grid 0 (- c 1))))
      do (loop for n in neigh
               for nofn = (neighbors n)
               when (< (length nofn) 4)
                 return (progn (put-node n 0 (+ c 1)))))

(defun dup-neighbor (n1 n2)
  (loop for n in n1
        when (member n n2)
          return n))

(defun fill-row (r)
  (loop for c from 0 below (- grid-side 1)
        for neigh1 = (neighbors-excluding
                      (aref grid r c)
                      (list
                       (aref grid (- r 1) c)))
        for neigh2 = (neighbors (aref grid (- r 1) (+ c 1)))
        for dup = (dup-neighbor neigh1 neigh2)
        do (put-node dup r (+ c 1)))
  (when (< r (- grid-side 1))
    (let ((n (neighbors-excluding (aref grid r 0) (list (aref grid r 1)
                                                        (aref grid (- r 1) 0)))))
      (put-node (car n) (+ r 1) 0))))

(loop for r from 1 below grid-side
      do (fill-row r))

(defvar middle (aref grid (floor grid-side 2) (floor grid-side 2)))

(print
 (loop for n across nodes
       for id from 0
       when (eq n middle)
         return id))

;; figured out transform by eye
(defun transform (rc)
  (cons (- grid-side (car rc) 1) (- grid-side (cdr rc) 1)))

(defun diff (rc1 rc2)
  (cons (- (car rc1) (car rc2)) (- (cdr rc1) (cdr rc2))))

(defun coords (id)
  (aref reverse-grid (aref nodes id)))

(let ((v1->2026 (diff (transform (coords 2026))
                      (transform (coords 1)))))
  (print (cons
          (+ 47 (car v1->2026))
          (+ 30 (cdr v1->2026)))))


"   3
        1
2

        2
1
   3
        2
1
   3
"
