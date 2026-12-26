(defpackage slice2volume/grid
  (:use #:cl)
  (:export
   ;; Types
   #:index-vector
   #:continuous-index-vector
   #:unit-vector
   #:grid
   ;; Accessors
   #:resolution
   #:extent
   ;; Functions
   #:make
   #:from-array
   #:inside
   #:ijk->uvw
   #:uvw->ijk))
(in-package :slice2volume/grid)

(deftype index-vector () '(simple-array (unsigned-byte 32) (*)))
(deftype continuous-index-vector () '(simple-array single-float (*)))
(deftype unit-vector  () '(simple-array single-float (*)))

(defstruct (grid (:conc-name nil)
                 (:constructor make (&rest dimensions
                                     &aux (resolution (coerce dimensions 'index-vector))
                                          (extent     (map 'unit-vector (lambda (n) (/ n 2f0)) resolution)))))
  (resolution (error "No resolution") :type index-vector :read-only t)
  (extent     (error "No extent")     :type unit-vector  :read-only t))

;; [[..], ..] -> (Nx, Ny, ..)
(serapeum:-> from-array (array) (values grid &optional))
(defun from-array (array)
  (apply #'make (reverse (array-dimensions array))))

;; Z^n -> Maybe [0, N)^n
(serapeum:-> inside (grid sequence) (values (or null index-vector) &optional))
(defun inside (grid ijk)
  (let ((resolution (resolution grid)))
    (when (and (= (length ijk) (length resolution))
               (every (lambda (i n) (and (<= 0 i) (< i n))) ijk resolution))
      (coerce ijk 'index-vector))))

;; [0, N)^n -> (-1, 1)^n
(serapeum:-> ijk->uvw (grid sequence) (values unit-vector &optional))
(defun ijk->uvw (grid ijk)
  (flet ((centre (i n) (- (/ (+ (* 2 i) 1) (float n 1f0)) 1)))
    (map 'unit-vector #'centre ijk (resolution grid))))

;; (-1, 1)^n -> continuous [0, N)^n
(serapeum:-> uvw->ijk (grid sequence)
             (values continuous-index-vector &optional))
(defun uvw->ijk (grid uvw)
  (flet ((cell (u n) (/ (- (* n (+ u 1)) 1) 2)))
    (map 'continuous-index-vector #'cell uvw (resolution grid))))
