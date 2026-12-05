; [1->9] [5] [/3] [0->1] [oct] [9] [*7] [bksp] [*9]
(defun f1->9 (n)
  (let ((r
          (read-from-string (substitute #\9 #\1 (format nil "~a" n)))))
    r))

(defun f0->1 (n)
  (let ((r
          (read-from-string (substitute #\1 #\0 (format nil "~a" n)))))
    r))

(defun f5 (n)
  (+ 5 (* n 10)))

(defun f/3 (n)
  (let ((r (floor n 3)))
    r))

(defun f9 (n)
  (+ 9 (* n 10)))

(defun f*7 (n)
  (* 7 n))

(defun f*9 (n)
  (* 9 n))

(defun fbksp (n)
  (let ((r (floor n 10)))
    r))

(defun foct (n)
  (let ((ret 0))
    (loop for d in (reverse
                    (loop for num = n then (floor num 8)
                          while (> num 0)
                          collect (mod num 8)))
          do (setq ret (+ (* 10 ret) d)))
    ret))

(defun combs (n depth mem)
  (if (eq depth 1)
      1
      (loop for f in (list
                      #'f5
                      #'f0->1
                      #'f/3
                      #'f9
                      #'f*7
                      #'f*9
                      #'fbksp
                      #'f1->9
                      #'foct)
            for newn = (funcall f n)
            do (combs newn (- depth 1) (progn
                                         (setf (gethash newn mem) t)
                                         mem)))))

(defun all-combs (n mem)
  (when (not (gethash n mem))
    (setf (gethash n mem) t)
    (loop for f in (list
                    #'f5
                    #'f0->1
                    #'f/3
                    #'f9
                    #'f*7
                    #'f*9
                    #'fbksp
                    #'f1->9
                    #'foct)
          for newn = (funcall f n)
          when (< newn 10000)
            do (combs newn mem))))

(let ((mem (make-hash-table)))
  (combs 0 4 mem)
  (print
   (loop for n being the hash-keys of mem
         sum n)))

(let ((mem (make-hash-table)))
  (all-combs 0 mem)
  (print
   (loop for n being the hash-keys of mem
         sum n)))
