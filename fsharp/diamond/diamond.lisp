

(defpackage :fun
  (:use :cl))
(in-package :fun)

(declaim (optimize (debug 3)(safety 3)))

;;  (make-diamond #\a)
;; (defun make-diamond (ch)
;;   (let* ((c (sb-unicode::char-uppercase ch))
;;          (code (- (char-code c) (char-code #\A))))
;;     code))

(defparameter *hash* t)

(defmacro record-point (x y c)
  `(setq points (cons (list (list ,x ,y) ,c) points)))


;; lets use a hash table to keep track of points 
(defmacro record-hash-point (x y c)
  `(setf (gethash (list ,x ,y) *hash*) ,c))


;; also need to move the points onto a grid of some width , height
;; say A is 0 
(defun diamond (n) 
  (declare (optimize (debug 3)(safety 3)))
  (decf n)
  (let* ((points '())
         (x 0)
         (y 0)
         (chi (char-code #\A)))
    (format t "sanity check : ~a ~%" chi)
    (record-point x y (code-char chi)) ;; A
    ;; (break)
    (loop for i from 1 to n do 
      (decf y)
      (let* ((ch (code-char (+ i chi))))
        (record-point (- x i) y ch)
        (record-point (+ x i) y ch)
        (format t "format t generated two new points ~a ~a ~%" (car points) (car (cdr points)))       ))
    ;; 
    (format t "points = ~A ~%" points )
    (format t "y is now ~A ~%" y)    
    (labels ((foo (xs)
               (cond 
                 ((null xs) nil)
                 ((null (cdr xs)) nil) ;; last letter 'A
                 (t 
                  (decf y)
                  ;; change y value 
                  (format t "L46 y is now ~A ~%" y)    
                  (destructuring-bind ((x oldy) c) (car xs)
                    (format t "dst1 : created ~a ~a ~a ~%" x y c)    
                    (record-point x y c))
                  (destructuring-bind ((x oldy) c) (car (cdr xs))
                    (format t "dst2 : created ~a ~a ~a ~%" x y c)    
                    (record-point x y c))
                  (format t "L51 recursing ~%")    
                  (foo (cdr (cdr xs)))))))
      (foo (cdr (cdr points)))
      (decf y)
      ;; A
      (when (not (= n 0))
        (format t "n = ~a ~%" n)
        (record-point 0 y (code-char chi)))

      ;; find min x , max x , min y , max y 
      (let* ((minx (apply #'min (mapcar (lambda (pt) (destructuring-bind ((x y) c) pt x)) points)))
             (maxx (apply #'max (mapcar (lambda (pt) (destructuring-bind ((x y) c) pt x)) points)))
             (miny (apply #'min (mapcar (lambda (pt) (destructuring-bind ((x y) c) pt y)) points)))
             (maxy (apply #'max (mapcar (lambda (pt) (destructuring-bind ((x y) c) pt y)) points))))
        (format t "xrange  ~a ~a  : yrange ~a ~a ~%" minx maxx miny maxy)
        ;; need to add (abs min-x) to all points 
        (let ((points2 (mapcar (lambda (pt) 
                               (destructuring-bind ((x y) c) pt 
                                 (list (list (+ (abs minx) x) (abs y)) c))) 
                               points)))          
          (dolist (pt points2)
            (format t "point ~a ~%" pt))            
        (values points2 (abs minx) (abs miny)))))))

(defparameter *stream* nil)


(defun make-grid (n) 
  (multiple-value-bind (pts mx my) (diamond n) 
    (format t "pts ~%" pts)
    (format t "~%")
    (loop for y from 0 to my do      
      (loop for x from 0 to (* 2 mx) do 
        (labels ((is-in (p q xs)
                          (cond 
                            ((null xs) nil)
                            (t (destructuring-bind ((x y) c) (car xs)
                                 (cond
                                   ((and (= x p) (= y q))  c)
                                   (t (is-in p q (cdr xs)))))))))
          (let ((hot (is-in x y pts)))
            (cond 
              (hot (format *stream* "~a" hot)
                   (format t "~a" hot)
                   )
              (t (format *stream* " ")
                 (format t " "
                 ))))))
      (when (not (= y my))
        (format *stream* "~%")    
        (format t "~%"))  
      ;;(format *stream* "\\n")
          )))



(defun collect ()
  (with-open-file (*stream* "output.txt" :direction :output :if-exists :supersede)    
    (format *stream* "  (* common lisp generated code for diamond puzzle *) ~%")
    (format *stream* "let dict = Dictionary<char, string>()~%")
    
    
  (loop for i from 65 to 90 do 
    (let* ((ch (code-char i))
           (n (+ 1 (- i  (char-code #\A)))))
      (format *stream* "let _ = dict.Add( ~a~a~a , \"" #\' ch #\')
      (make-grid n)
      (format *stream* "~a)~%" #\") 
      (format t "CHAR ~a : n = ~a ~%" ch n)
      ))))

      
          

    

#|    


lets say we treat

A B C D E F G H I J K L M N O P Q R S T U V W X Y Z
1 2 3 4 5 6 7 8 91011121314151617181920212223242526






if we can make top triangle , we can make the diamond

lets say we are on a math grid X - Y axis at origin , put A there

each letter is placed on a grid A(0,0)

the left B at (-1,-1) 
the right B at (1,-1)

the left C at (-2,-2)
the right C at (2,-2)

the left D at (-3,-3)
the right D at (3,-3)

when we 'stop' lets say we stop at letter 'D' 

we need to pop that letter off and forget it

now we left with { C B A } on stack , C being first to be 

keep original x axis , 

keep increasing y axis 

C at (-2,-4)
C at (2,-4)

B at (-1,-5)
B at (1,-5)

A at (0,-6)

find minimum X value which is -3 
know A is placed on 1st row 


-3 ... +3

...A...  a
..B.B..  b
.C...C.  c
D.....D  d
.C...C.  c
..B.B..  b
...A...  a


lets say top A is (0,0)
to go south west direction (-1,-1)

theres B at (1,1)

the gap in middle goes 


```
 .A.
 B.B
C...C
```
|#
