(ql:quickload "trivia")

(defvar where (make-hash-table :test #'equal))

(loop for l in (uiop:read-file-lines "input.txt")
      for s = (uiop:split-string l)
      do (trivia:match s
           ((list node "is" "between" node1 "and" node2)
            (setf (gethash node where) `(:between ,node1 ,node2)))
           ((list node "is" "at" coords)
            (let ((c (uiop:split-string coords :separator '(#\,))))
              (setf (gethash node where)
                    `(:at
                      ,(parse-integer (car c))
                      ,(parse-integer (cadr c))))))
           ((list node "is" offset "from" node1)
            (let ((c (uiop:split-string offset :separator '(#\,))))
              (setf (gethash node where)
                    `(:from
                      ,(parse-integer (car c))
                      ,(parse-integer (cadr c))
                      ,node1))))))

(defun find-node (n)
  (let ((spec (gethash n where)))
    (trivia:match spec
                  ((list :at x y)
                   (cons x y))
                  ((list :between n1 n2)
                   (let ((c1 (find-node n1))
                         (c2 (find-node n2)))
                     (when (and c1 c2)
                       (cons (floor (+ (car c1) (car c2)) 2)
                             (floor (+ (cdr c1) (cdr c2)) 2)))))
                  ((list :from x y n1)
                   (let ((c1 (find-node n1)))
                     (when c1
                       (cons (+ (car c1) x) (+ (cdr c1) y))))))))

(let ((c (find-node "SHOVEL")))
  (print (format nil "~a,~a" (car c) (cdr c))))


