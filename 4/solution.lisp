(defvar input (uiop:read-file-lines "input.txt"))

(defun not-possible-p (positions l)
  (let ((solution (make-array (list l) :initial-element #\?)))
    (loop for (i . c) in positions
          for pos = (mod i l)
          when (and
                (not (eq #\? (aref solution pos)))
                (not (eq c (aref solution pos))))
            return t
          do (setf (aref solution pos) c))))

(defun operations (barcode)
  (let ((positions (loop for c across barcode
                         for i from 0
                         when (not (eq c #\?))
                           collect (cons i c))))
    (loop for l from 1 upto (length barcode)
          unless (not-possible-p positions l)
            return l)))

(print (loop for barcode in input
             sum (operations barcode)))

(defvar long-input (apply #'concatenate (cons 'string input)))

(print (operations long-input))
