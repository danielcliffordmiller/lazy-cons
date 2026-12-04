(in-package :cl)

(defpackage com.danielcliffordmiller.lazy-cons
  (:nicknames :lc)
  (:use :cl :cl-user :alexandria)
  (:export #:head
	   #:tail
	   #:generate
	   #:take-n
	   #:filter-lc
	   #:cat-lc
	   #:map-lc
	   #:and-lc
	   #:flatten-lc
	   #:mapcan-lc))

(in-package :com.danielcliffordmiller.lazy-cons)

(defun head (lc)
  "Pull the first part off of a lazy-cons"
  (car lc))

(defun tail (lc)
  "Return the 'rest' of a lazy-cons"
  (if (functionp (cdr lc))
      (setf (cdr lc)
	    (funcall (cdr lc)))
      (cdr lc)))

(defun generate (seed next-fn)
  "Generate a lazy-cons from an initial seed value and a function to
calculate the next value from the previous"
  (cons seed #'(lambda ()
		 (generate (funcall next-fn seed) next-fn))))

(defun take-n (n lc)
  "Return the first n values from a lc"
  (and lc
       (let (r)
	 (dotimes (i n)
	   (setf r (cons (head lc) r))
	   (setf lc (tail lc))
	   (if (not lc)
	       (return)))
	 (nreverse r))))

(defun filter-lc (test lc)
  "Filter a lazy-cons based on a test"
  (and lc
       (let ((s lc))
	 (if (funcall test (head s))
	     (cons (head s) (curry #'filter-lc test (tail s)))
	     (filter-lc test (tail s))))))

(defun map-lc (fn lc)
  "Transform a lazy-cons using the supplied function"
  (and lc
       (cons (funcall fn (head lc))
	     (curry #'map-lc fn (tail lc)))))

(defun flatten-lc (lcs)
  "Take in a lazy-cons of lazy-conses and flatten it"
  (let ((head-lc (head lcs))
	(tail-lcs (tail lcs)))
    (if head-lc
	(cons (head head-lc)
	      #'(lambda ()
		  (flatten-lc
		   (cons (tail head-lc)
			 tail-lcs))))
	(and tail-lcs (flatten-lc tail-lcs)))))

(defun mapcan-lc (fn lc)
  (flatten-lc (map-lc fn lc)))

(defun cat-lc (lc &rest others)
  "Connect several lazy-cons end-to-end"
  (if lc
      (cons (head lc)
	    (apply #'cat-lc (tail lc) others))
      (and others (apply #'cat-lc others))))

(defun and-lc (lc-a lc-b &optional (merge-fn #'list))
  "Run every combination of the two lcs A and B"
  (let ((head-a (head lc-a))
	(head-b (head lc-b)))
    (cons
     (funcall merge-fn head-a head-b)
     (cat-lc
      (if-let (tail-b (tail lc-b))
	(map-lc (curry merge-fn head-a) tail-b))
      (if-let (tail-a (tail lc-a))
	(and-lc tail-a lc-b merge-fn))))))

