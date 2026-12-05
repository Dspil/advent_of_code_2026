(defvar ops (list
             ;; [1->9]
             (lambda (n)
               (let ((r (read-from-string (substitute #\9 #\1 (format nil "~a" n)))))
                 r))
             ;; [0->1]
             (lambda (n)
               (let ((r (read-from-string (substitute #\1 #\0 (format nil "~a" n)))))
                 r))
             ;; [5]
             (lambda (n)
               (+ 5 (* n 10)))
             ;; [/3]
             (lambda (n)
               (let ((r (floor n 3))) r))
             ;; [9]
             (lambda (n)
               (+ 9 (* n 10)))
             ;; [*7]
             (lambda (n)
               (* 7 n))
             ;; [*9]
             (lambda (n)
               (* 9 n))
             ;; [bksp]
             (lambda (n)
               (let ((r (floor n 10))) r))
             ;; [oct]
             (lambda (n)
               (let ((ret 0))
                 (loop for d in (reverse
                                 (loop for num = n then (floor num 8)
                                       while (> num 0)
                                       collect (mod num 8)))
                       do (setq ret (+ (* 10 ret) d)))
                 ret))))

(defun combs (n depth mem)
  (if (eq depth 1)
      1
    (loop for f in ops
          for newn = (funcall f n)
          do (combs newn (- depth 1) (progn
                                         (setf (gethash newn mem) t)
                                         mem)))))

(let ((mem (make-hash-table)))
  (combs 0 4 mem)
  (print
   (loop for n being the hash-keys of mem
         sum n)))

(defun all-combs (n mem)
  (when (not (gethash n mem))
    (setf (gethash n mem) t)
    (loop for f in ops
          for newn = (funcall f n)
          when (< newn 10000)
            do (all-combs newn mem))))

(let ((mem (make-hash-table)))
  (all-combs 0 mem)
  (print
   (loop for n being the hash-keys of mem
         sum n)))
