;; (N * (N - 1)) / 2 < m - s <= (N * (N + 1)) / 2
;; s

;; m - s = (N * (N - 1)) / 2
;; 0 = N ** 2 - N - 2m + 2s

;; a = 1
;; b = -1
;; c = 2s - 2m

;; D = b ** 2 - 4 * a * c
;; sol = (b +- (sqrt D)) / 2a

(defconstant +seed+ "bvkfpthd")
(defconstant +pass-start+ 1392)
(defconstant +pass-length+ 16)
(defvar s (length +seed+))

(defun quad (a b c)
  (let* ((D (- (* b b) (* 4 a c)))
         (sol1 (/ (- b (sqrt D)) (* 2 a)))
         (sol2 (/ (+ b (sqrt D)) (* 2 a))))
    (if (> sol1 0) sol1 sol2)))

(defun findn (m)
  (ceiling (quad 1 -1 (* 2 (- s m)))))

(defun findchar (m)
  (if (<= m s)
      (aref +seed+ (- m 1))
      (let* ((n (findn m))
             (st (+ s (floor (* n (- n 1)) 2)))
             (d (- m st)))
        (findchar (- (* 2 n) d)))))

(defun prsol (offset)
  (print (map 'string
              #'identity
              (loop for m from (+ offset +pass-start+) below (+ +pass-start+ +pass-length+ offset)
                    collect (findchar m)))))

(prsol 0)
(prsol 100000000000000)
