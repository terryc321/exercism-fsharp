

;; two bucket in lisp

(defpackage :fun
  (:use :cl))

(in-package :fun)

(defstruct state
  alim ; bucket a limit
  blim ; bucket b limit
  a
  b
  depth
  path
  )

(defun same-state-p (s1 s2)
  (let ((a1 (state-a s1))
        (b1 (state-b s1))
        (a2 (state-a s2))
        (b2 (state-b s2)))
    (and (= a1 a2)(= b1 b2))))
        

;; (same-state-p (make-state :a 3 :b 5) (make-state :b 5 :a 3))
    
(defparameter *debug* nil)


(defun consistent (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         (a (state-a state))
         (b (state-b state)))
    (and (>= a 0)(<= a alim)(>= b 0)(<= b blim)(> alim 0)(> blim 0))))

(defun pour-a-into-b (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         (a (state-a state))
         (b (state-b state))
         (path (state-path state))
         (depth (state-depth state))
         (new-a 0)
         (new-b (+ a b)))
    (assert (consistent state))
    (cond
      ((<= new-b blim) 
       (let ((res (make-state :alim alim :blim blim :a new-a :b new-b :depth (+ 1 depth) :path (cons 'pour-a-into-b path))))
         (assert (consistent res))
         res))
      (t (let* ((over (- new-b blim))
                (new-a2 over)
                (new-b2 blim))
           (let ((res (make-state :alim alim :blim blim :a new-a2 :b new-b2 :depth (+ 1 depth) :path (cons 'pour-a-into-b path))))
             (assert (consistent res))
             res))))))

(defun check-pour-a-into-b ()
  (loop for i from 0 to 5 do 
    (let* ((start (make-state :alim 5 :blim 5 :a i :b 4))
           (next (pour-a-into-b start)))
      (format *debug* "~a -> ~a~%" start next))))
         
    
(defun pour-b-into-a (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         (a (state-a state))
         (b (state-b state))
         (path (state-path state))
         (depth (state-depth state))
         (new-a (+ a b))
         (new-b 0))
    (assert (consistent state))
    (cond
      ((<= new-a alim) 
       (let ((res (make-state :alim alim :blim blim :a new-a :b new-b :depth (+ 1 depth) :path (cons 'pour-b-into-a path))))
         (assert (consistent res))
         res))
      (t (let* ((over (- new-a alim))
                (new-a2 alim)
                (new-b2 over))
           (let ((res (make-state :alim alim :blim blim :a new-a2 :b new-b2 :depth (+ 1 depth) :path (cons 'pour-b-into-a path))))
             (assert (consistent res))
             res))))))
       
(defun check-pour-b-into-a ()
  (loop for i from 0 to 10 do 
    (let* ((start (make-state :alim 5 :blim 10 :a 3 :b i))
           (next (pour-b-into-a start)))
      (format *debug* "~a -> ~a~%" start next))))
  

;; empty bucket 1
(defun empty-a (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         ;;(a (state-a state))
         (b (state-b state))
         (path (state-path state))
         (depth (state-depth state))
         (new-a 0)
         (new-b b))
    (assert (consistent state))
    (let ((res (make-state :alim alim :blim blim :a new-a :b new-b :depth (+ 1 depth) :path (cons 'empty-a path))))
      (assert (consistent res))
      res)))

;; empty bucket 2
(defun empty-b (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         (a (state-a state))
         ;;(b (state-b state))
         (path (state-path state))
         (depth (state-depth state))
         (new-a a)
         (new-b 0))
    (assert (consistent state))
    (let ((res (make-state :alim alim :blim blim :a new-a :b new-b :depth (+ 1 depth) :path (cons 'empty-b path))))
      (assert (consistent res))
      res)))

;; fill bucket 1
(defun fill-a (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         ;;(a (state-a state))
         (b (state-b state))
         (path (state-path state))
         (depth (state-depth state))
         (new-a alim)
         (new-b b))
    (assert (consistent state))
    (let ((res (make-state :alim alim :blim blim :a new-a :b new-b :depth (+ 1 depth) :path (cons 'fill-a path))))
      (assert (consistent res))
      res)))

;; fill bucket 2
(defun fill-b (state)
  (let* ((alim (state-alim state))
         (blim (state-blim state))
         (a (state-a state))
         ;;(b (state-b state))
         (path (state-path state))
         (depth (state-depth state))
         (new-a a)
         (new-b blim))
    (assert (consistent state))
    (let ((res (make-state :alim alim :blim blim :a new-a :b new-b :depth (+ 1 depth) :path (cons 'fill-b path))))
      (assert (consistent res))
      res)))
       
(defun next-states (state)
  (let ((funs (list #'fill-a #'fill-b #'empty-a #'empty-b #'pour-a-into-b #'pour-b-into-a)))
    (mapcar (lambda (f) 
              (let ((s (funcall f state)))
                (assert (consistent s))
                s))
            funs)))

;; next state actions only take with bucket a 
(defun next-states-a (state)
  (let ((funs (list #'fill-a #'empty-a #'pour-a-into-b)))
    (mapcar (lambda (f) 
              (let ((s (funcall f state)))
                (assert (consistent s))
                s))
            funs)))

;; next state actions only take with bucket b
(defun next-states-b (state)
  (let ((funs (list #'fill-b #'empty-b #'pour-b-into-a)))
    (mapcar (lambda (f) 
              (let ((s (funcall f state)))
                (assert (consistent s))
                s))
            funs)))

;; bucketa= 3 bucketb=5 goal=1 start-bucket=a{1}
;; isb initial starting bucket 
;; cannot allow isb to be empty , other bucket full 
(defun remove-isb-rule (xs isb)
  (labels ((foo (ys acc)
                  (cond
                    ((null ys) acc)
                    (t (let ((state (car ys))
                             (yt (cdr ys)))
                         (let* ((a (state-a state))
                                (b (state-b state))
                                (alim (state-alim state))
                                (blim (state-blim state)))
                           (cond
                             ((and (= isb 1) (= a 0) (= b blim)) (foo yt acc))
                             ((and (= isb 2) (= a alim) (= b 0)) (foo yt acc))
                             (t (foo yt (cons state acc))))))))))
    (foo xs '())))
    
(defun ignore-previously-visited-state (states seen)
  (labels ((foo (ys acc)
                  (cond
                    ((null ys) acc)
                    (t (let ((state (car ys))
                             (yt (cdr ys)))
                         (cond
                           ((member state seen :test #'same-state-p) (foo yt acc))
                           (t (foo yt (cons state acc)))))))))
    (foo states '())))
  
;; (seen-before-stacked 8 `((1 2 3)(4 5 6)(7 8 9)))            
;;   
(defun seen-before-stacked (s stacks)
  (catch 'found
  (loop for xs in stacks do 
    (loop for s2 in xs do 
      (when (same-state-p s s2)
        (throw 'found t))))
  nil))

;; (already-in-todo 1 '(1 2 3)) => t
;; (already-in-todo 4 '(1 2 3)) => nil
(defun already-in-todo (s stack)
  (catch 'found
    (loop for s2 in stack do 
      (when (same-state-p s s2)
        (throw 'found t)))
  nil))

(defun fails-isb (state isb)
  (let* ((a (state-a state))
         (b (state-b state))
         (alim (state-alim state))
         (blim (state-blim state)))
    (cond
      ((and (= isb 1) (= a 0) (= b blim)) t)
      ((and (= isb 2) (= a alim) (= b 0)) t)
      (t nil))))

(defun brute-states (&key states depth isb seen goal)
  (let ((todo '()))
    (loop for s in states do 
      (let ((reach (next-states s)))
        (loop for r in reach do
        (cond 
          ((fails-isb r isb) nil)
          ((seen-before-stacked r seen) nil)          
          ((already-in-todo r todo) nil)
          (t 
           (format *debug* "new state ~a ~%" r)
           (let* ((a (state-a r))
                  (b (state-b r)))
             (when (or (= a goal)(= b goal))
               (throw 'solved (values r depth))))
           (setq todo (cons r todo)))))))
    (format *debug* "todo : ~a~%" todo)
    (format *debug* "depth : ~a~%" depth)
    (format *debug* "isb : ~a~%" isb)
    (format *debug* "seen : ~a~%" seen)
    (when (not (null todo))
      (brute-states :states todo :depth (+ 1 depth) :isb isb :seen (cons states seen)
                    :goal goal))))

   
(defun measure (&key alim blim goal start-bucket) 
  (let* ((depth 0)
         (path '())
         (is (make-state :alim alim :blim blim :a 0 :b 0 :depth depth :path path))         
         (seen (list (list is)))) ;; [ [(0,0)] ... ] 
    (catch 'solved
      (cond
        ((= start-bucket 1) (brute-states :states (next-states-a is) :depth depth :isb start-bucket :seen seen :goal goal))
        ((= start-bucket 2) (brute-states :states (next-states-b is) :depth depth :isb start-bucket :seen seen :goal goal))
        (t (error "expected sb start bucket either 1 or 2"))))))



  
(defun check-solution (&key alim blim goal start-bucket)
  (let ((result (measure :alim alim :blim blim :goal goal :start-bucket start-bucket))
        (initial-state (make-state :alim alim :blim blim :a 0 :b 0 :depth 0 :path '())))
    (format *debug* "*************************************~%")
    (let ((path (reverse (state-path result)))
          (state initial-state))      
      (format *debug* "initial-state ~a ~%" state)
      (loop for f in path do 
        (setq state (funcall f state))
        (format *debug* "next-state ~a ~%" state))
      (format *debug* "number moves ~a ~%" (state-depth state))
      (let* ((moves (state-depth state))
             (goal-bucket (if (= goal (state-a state)) 'one 'two))
             (other-bucket (if (eq goal-bucket 'one) (state-b state) (state-a state))))
        (format *debug* "goal bucket ~a ~%" goal-bucket)
        (format *debug* "other bucket ~a ~%" other-bucket)
        (list moves goal-bucket other-bucket)
        ))))
        
      
(assert (equalp (check-solution :alim 3 :blim 5 :goal 1 :start-bucket 1)      
                (list 4 'one 5)))

(assert (equalp 
         (check-solution :alim 3 :blim 5 :goal 1 :start-bucket 2)      
                (list 8 'two 3)))

(assert (equalp 
         (check-solution :alim 7 :blim 11 :goal 2 :start-bucket 1)      
         (list 14 'one 11)))

(assert (equalp
         (check-solution :alim 7 :blim 11 :goal 2 :start-bucket 2)      
         (list 18 'two 7)))



;; brute force from some initial state until find state such that can 
;; (defun brute (state)
;;   (let ((next-states (mapcar (lambda (s) (

;; b1 bucket 1
;; b2 bucket 2
;; gl goal 
;; sb start bucket 
;; 
;;(defun measure (&key b1 b2 gl sb) t)

  
