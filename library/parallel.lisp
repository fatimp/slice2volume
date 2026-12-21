(defpackage slice2volume/parallel
  (:use #:cl)
  (:export #:with-workers))
(in-package :slice2volume/parallel)

(setf lparallel:*debug-tasks-p* nil)

(defmacro with-workers (&body body)
  `(let ((lparallel:*kernel* (lparallel:make-kernel 8)))
     (unwind-protect (progn ,@body)
       (lparallel:end-kernel :wait t))))
