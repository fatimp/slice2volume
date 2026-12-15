(defpackage slice2volume/normalize
  (:use #:cl)
  (:export #:normalize-image
           #:clip-range
           #:brightness
           #:clamp))
(in-package :slice2volume/normalize)

(serapeum:-> scan-vector (vector)
             (values vector &optional))
(declaim (inline scan-vector))
(defun scan-vector (v)
  (let ((s (make-array (length v) :element-type (array-element-type v))))
    (setf (aref s 0) (aref v 0))
    (loop for i from 1 below (length v) do
      (setf (aref s i)
            (+ (aref s (1- i))
               (aref v i))))
    s))

(serapeum:-> image-cdf ((simple-array (unsigned-byte 8)))
             (values (simple-array (unsigned-byte 64) (256)) &optional))
(defun image-cdf (image)
  (declare (optimize (speed 3)))
  (let ((histogram (make-array 256
                               :element-type '(unsigned-byte 64)
                               :initial-element 0)))
    (loop for i below (array-total-size image) do
      (incf (aref histogram (row-major-aref image i))))
    (scan-vector histogram)))

(serapeum:-> clip-range ((simple-array (unsigned-byte 8)) single-float)
             (values (unsigned-byte 8) (unsigned-byte 8) &optional))
(defun clip-range (image clip-ratio)
  (declare (optimize (speed 3)
                     (space 2)))
  (let* ((cdf  (image-cdf image))
         (size (array-total-size image))
         (min  (ceiling (* size      clip-ratio)))
         (max  (floor   (* size (- 1 clip-ratio)))))
    (declare (type (unsigned-byte 64) min max))
    (values
     (or
      (position-if
       (lambda (v) (< v min))
       cdf :from-end t)
      0)
     (or
      (position-if
       (lambda (v) (> v max))
       cdf :from-end nil)
      255))))

(declaim (inline clamp))
(defun clamp (x min max)
  (min (max x min) max))

(serapeum:-> brightness ((unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8))
             (values single-float &optional))
(declaim (inline brightness))
(defun brightness (lo hi v)
  (/ (- (clamp v lo hi) lo)
     (float (- hi lo))))

(serapeum:-> normalize-image ((simple-array (unsigned-byte 8)) single-float)
             (values (simple-array single-float) &optional))
(defun normalize-image (image clip-ratio)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions image)
                            :element-type 'single-float)))
    (multiple-value-bind (min max)
        (clip-range image clip-ratio)
      (loop for i below (array-total-size image) do
        (setf (row-major-aref result i)
              (brightness min max (row-major-aref image i)))))
    result))
