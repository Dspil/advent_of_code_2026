(defun color-idx (c)
  (cond
    ((eq c #\r) 0)
    ((eq c #\o) 1)
    ((eq c #\y) 2)
    ((eq c #\g) 3)
    ((eq c #\b) 4)
    ((eq c #\v) 5)))

(defvar input
  (loop for i across (string-trim '(#\newline)
                                  (uiop:read-file-string "input.txt"))
        collect (color-idx i)))

(defvar transition
  (make-array '(6 6)
              :initial-contents
              (loop for i from 0 below 6
                    collect (loop for j from 0 below 6
                                  collect (if (eq i j)
                                              6
                                              (mod (- j i) 6))))))

(defun plen (moves)
  (print (let ((prev 0))
         (loop for m in moves
               sum (aref transition prev m)
               do (setq prev m)))))

(plen moves)

(let ((sorted (sort input
                    (lambda (a b)
                      (> (mod (- a 1) 6)
                         (mod (- b 1) 6))))))
  (plen sorted))

