;list functions
(defun .LENGTH (L)
(if (eq L ()) 0 (+ (.LENGTH (cdr L)) 1)))

(defun .ELEMENT-AT (L I)
(if (< I 0) NIL
(if (eql I 0) (car L) (.ELEMENT-AT (cdr L) (- I 1)))))

(defun .LESSTHAN3 (X)
(< X 3))

(defun .LESSTHANY (Y)
(lambda (X)
(< X Y)))

(defun .FILTER (F L)
(if (eq L ()) NIL (if (funcall F (car L)) (cons (car L) 
(.FILTER F (cdr L))) 
(.FILTER F (cdr L)))))

(defun .SUM (L)
(if (eq L ()) 0 (+ (.SUM (cdr L)) (car L))))

;set functions
(defun .ELEMENT-OF (X S)
(if (equalp S ()) 
NIL 
(if (eql X (car S)) 
T 
(.ELEMENT-OF X (cdr S)))))

(defun .DIFFERENCE (S1 S2)
(if (eq S1 ()) NIL (if (not (.ELEMENT-OF (car S1) S2)) 
(cons (car S1) (.DIFFERENCE (cdr S1) S2)) 
(.DIFFERENCE (cdr S1) S2))))

(defun .SUBSETEQ (S1 S2)
(if (eq S1 ()) 
T 
(if (.ELEMENT-OF (car S1) S2) (.SUBSETEQ (cdr S1) S2) NIL)))

(defun .NTIMES (F X N)
(if (eql N 1) (funcall F X) (funcall F (.NTIMES F X (- N 1)))))

;math functions
(defun .COMPLEX= (C1 C2)
(equalp C1 C2))

(defun .DOT-PRODUCT (V1 V2)
(if (eq V1 ()) 0 (+ (* (car V1) (car V2)) (.DOT-PRODUCT (cdr V1) (cdr V2)))))

(defun .POW (X Y)
(if (eq Y 0) 1 (if (< Y 0) (/ 1 (.POW X (- Y))) (* X (.POW X (- Y 1))))))

(defun .MONTHLY-PAYMENT (P R N)
(/ (* P R) (- 1 (/ 1 (.POW (+ 1 R) N)))))