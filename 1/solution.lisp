(ql:quickload 'heap)

(let ((mem (make-array '(1000))))
  (dolist (s (uiop:read-file-lines "input.txt"))
    (let ((n (read-from-string s)))
      (incf (aref mem n))))
  (print
   (let ((h (heap:make-heap
             (lambda (a b) (> (cdr a) (cdr b)))
             :initial-contents (loop for e across mem for i from 0
                                     collect (cons i e)))))
     (* (car (heap:heap-pop h))
        (car (heap:heap-pop h))
        (car (heap:heap-pop h)))))
  (print
   (let ((h (heap:make-heap
             (lambda (a b) (< (cdr a) (cdr b)))
             :initial-contents (loop for e across mem for i from 0
                                     when (> e 0)
                                       collect (cons i e)))))
     (* (car (heap:heap-pop h))
        (car (heap:heap-pop h))
        (car (heap:heap-pop h))))))
