(defpackage slice2volume/slicer
  (:use #:cl)
  (:local-nicknames (#:ff   #:float-features)
                    (#:grid #:slice2volume/grid)
                    (#:tran #:slice2volume/transforms)
                    (#:norm #:slice2volume/normalize))
  (:export #:slice))
(in-package :slice2volume/slicer)

(declaim (inline interp1d))
(defun interp1d (v0 v1 x)
  (+ v0 (* (- v1 v0) x)))

(declaim (inline safe-aref))
(defun safe-aref (a lo hi i j k b)
  (declare (optimize (sb-c:insert-array-bounds-checks 0)))
  (if (array-in-bounds-p a i j k)
      (norm:brightness lo hi (aref a i j k))
      b))

(serapeum:-> interpolate ((simple-array (unsigned-byte 8) 3)
                           grid:grid
                          (unsigned-byte 8) (unsigned-byte 8)
                          rtg-math.types:vec3 single-float)
             (values single-float &optional))
(defun interpolate (array volume-grid lo hi UVW background)
  "Interpolate F in the point (U, V, W)"
  (declare (optimize (speed 3)))
  (let ((IJK (grid:uvw->ijk volume-grid UVW)))
    (serapeum:mvlet ((qi ri (floor (aref IJK 2)))
                     (qj rj (floor (aref IJK 1)))
                     (qk rk (floor (aref IJK 0))))
      (declare (type fixnum qi qj qk))
      ;; For code formatting
      (flet ((id (x) x))
        (declare (inline id))
        (let* ((v000 (safe-aref array lo hi (id qi) (id qj) (id qk) background))
               (v001 (safe-aref array lo hi (id qi) (id qj) (1+ qk) background))
               (v010 (safe-aref array lo hi (id qi) (1+ qj) (id qk) background))
               (v011 (safe-aref array lo hi (id qi) (1+ qj) (1+ qk) background))
               (v100 (safe-aref array lo hi (1+ qi) (id qj) (id qk) background))
               (v101 (safe-aref array lo hi (1+ qi) (id qj) (1+ qk) background))
               (v110 (safe-aref array lo hi (1+ qi) (1+ qj) (id qk) background))
               (v111 (safe-aref array lo hi (1+ qi) (1+ qj) (1+ qk) background))

               (v00 (interp1d v000 v001 rk))
               (v01 (interp1d v010 v011 rk))
               (v10 (interp1d v100 v101 rk))
               (v11 (interp1d v110 v111 rk))

               (v0 (interp1d v00 v01 rj))
               (v1 (interp1d v10 v11 rj))

               (v (interp1d v0 v1 ri)))
          v)))))

(serapeum:-> slice ((simple-array (unsigned-byte 8) 3) (unsigned-byte 8) (unsigned-byte 8)
                    alexandria:positive-fixnum alexandria:positive-fixnum
                    tran:affine)
             (values (simple-array single-float 2) &optional))
(defun slice (volume lo hi height width uv->uvw)
  (declare (optimize (speed 3)))
  (let ((slice-grid  (grid:make width height 1))
        (volume-grid (grid:from-array volume))
        (result      (make-array (list height width)
                                 :element-type 'single-float)))
    (dotimes (j height)
      (dotimes (i width)
        (let ((UVW (tran:affine-apply
                    uv->uvw
                    (grid:ijk->uvw slice-grid (vector i j 0)))))
          (setf (aref result j i)
                (interpolate volume volume-grid lo hi UVW
                             ff:single-float-nan)))))
    result))
