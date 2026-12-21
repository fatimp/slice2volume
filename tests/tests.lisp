(in-package :slice2volume/tests)

(defun run-tests (&optional CIp)
  (let ((*num-trials* (if CIp 20 300)))
    (every #'identity
           (mapcar (lambda (suite)
                     (let ((status (run suite)))
                       (explain! status)
                       (results-status status)))
                   '(mi)))))

(def-suite mi :description "Mutual information function")

;; White noise
(serapeum:-> add-noise ((simple-array single-float (* *))
                        (single-float 0.0))
             (values (simple-array single-float (* *)) &optional))
(defun add-noise (array amount)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions array)
                            :element-type 'single-float)))
    (loop for i below (array-total-size result) do
      (setf (row-major-aref result i)
            (norm:clamp (+ (row-major-aref array i)
                           (random (* amount 2))
                           (- amount))
                        0.0 1.0)))
    result))

;; Low frequency noise
(serapeum:-> make-noise (alexandria:positive-fixnum single-float fixnum)
             (values (simple-array (unsigned-byte 8) (* *)) &optional))
(defun make-noise (n z seed)
  (declare (optimize (speed 3)))
  (let ((noise (make-array (list n n)
                           :element-type '(unsigned-byte 8))))
    (loop for i below n do
      (loop for j below n do
        (let ((v (noise:value-noise
                  (* 15.0 (/ i n))
                  (* 15.0 (/ j n))
                  (* 15.0 z)
                  :seed seed)))
          (setf (aref noise i j)
                (floor (* 255 v))))))
    noise))

(serapeum:-> gamma-correction ((simple-array single-float (* *))
                               single-float)
             (values (simple-array single-float (* *)) &optional))
(defun gamma-correction (array γ)
  (declare (optimize (speed 3)))
  (flet ((pow (x)
           (declare (type (single-float 0.0) x))
           (expt x γ)))
    (let ((result (make-array (array-dimensions array)
                              :element-type 'single-float)))
      (loop for i below (array-total-size result) do
        (setf (row-major-aref result i)
              (pow (row-major-aref array i))))
      result)))

(serapeum:-> invert-color ((simple-array single-float (* *)))
             (values (simple-array single-float (* *)) &optional))
(defun invert-color (array)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions array)
                            :element-type 'single-float)))
    (loop for i below (array-total-size result) do
      (setf (row-major-aref result i)
            (- 1 (row-major-aref array i))))
    result))

(serapeum:-> add-constant ((simple-array single-float (* *))
                           single-float)
             (values (simple-array single-float (* *)) &optional))
(defun add-constant (array c)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions array)
                            :element-type 'single-float)))
    (loop for i below (array-total-size result) do
      (setf (row-major-aref result i)
            (norm:clamp
             (+ (row-major-aref array i) c)
             0.0 1.0)))
    result))

(defun gen-single-float (&key min max)
  (assert (<= min max))
  (lambda ()
    (+ min (random (- max min)))))

(in-suite mi)
(test mi-noise
  (for-all ((seed  (gen-integer      :min 0   :max 1000000))
            (size  (gen-integer      :min 800 :max 2500)))
    (let* ((noise1 (norm:normalize-image
                    (make-noise size 0.0 seed)
                    0.02))
           (noise2 (add-noise noise1 0.05)))
      (is (approx:approxp
           (mi:mutual-information noise1 noise1 15)
           (mi:mutual-information noise1 noise2 15)
           :rtol 0.2)))))

(test mi-gamma-correction
  (for-all ((seed  (gen-integer      :min 0   :max 1000000))
            (size  (gen-integer      :min 800 :max 2500))
            (gamma (gen-single-float :min 0.7 :max 1.3)))
    (let* ((noise (norm:normalize-image
                   (make-noise size 0.0 seed)
                   0.02))
           (corrected (gamma-correction noise gamma)))
      (is (approx:approxp
           (mi:mutual-information noise noise     15)
           (mi:mutual-information noise corrected 15)
           :rtol 0.05)))))

(test mi-shift
  (for-all ((seed   (gen-integer      :min 0   :max 1000000))
            (size   (gen-integer      :min 800 :max 2500))
            (shift1 (gen-single-float :min 0.0 :max 0.05))
            (shift2 (gen-single-float :min 0.0 :max 0.05)))
    (let ((noise1 (norm:normalize-image
                   (make-noise size 0.0 seed)
                   0.02))
          (noise2 (norm:normalize-image
                   (make-noise size shift1 seed)
                   0.02))
          (noise3 (norm:normalize-image
                   (make-noise size (+ shift1 shift2) seed)
                   0.02)))
      (is (<= (mi:mutual-information noise1 noise3 15)
              (mi:mutual-information noise1 noise2 15))))))

(test mi-range
  (for-all ((seed1 (gen-integer :min 0   :max 1000000))
            (seed2 (gen-integer :min 0   :max 1000000)
                   (/= seed1 seed2))
            (size  (gen-integer :min 800 :max 2500)))
    (let* ((noise1 (norm:normalize-image
                    (make-noise size 0.0 seed1)
                    0.02))
           (noise2 (norm:normalize-image
                    (make-noise size 0.0 seed2)
                    0.02)))
      (is (< (mi:mutual-information noise1 noise2 15) 0.025)))))

(test mi-commutative
  (for-all ((seed1 (gen-integer :min 0   :max 1000000))
            (seed2 (gen-integer :min 0   :max 1000000))
            (size  (gen-integer :min 800 :max 2500)))
    (let* ((noise1 (norm:normalize-image
                    (make-noise size 0.0 seed1)
                    0.02))
           (noise2 (norm:normalize-image
                    (make-noise size 0.0 seed2)
                    0.02)))
      (is (approx:approxp
           (mi:mutual-information noise1 noise2 15)
           (mi:mutual-information noise2 noise1 15)
           :rtol 0.05)))))

(test mi-inv
  (for-all ((seed (gen-integer :min 0   :max 1000000))
            (size (gen-integer :min 800 :max 2500)))
    (let* ((noise (norm:normalize-image
                   (make-noise size 0.0 seed)
                   0.02))
           (invert (invert-color noise)))
      (is (approx:approxp
           (mi:mutual-information noise noise  15)
           (mi:mutual-information noise invert 15))))))

(test mi-add
  (for-all ((seed  (gen-integer      :min 0    :max 1000000))
            (size  (gen-integer      :min 800  :max 2500))
            (const (gen-single-float :min -0.1 :max +0.1)))
    (let* ((noise1 (norm:normalize-image
                    (make-noise size 0.0 seed)
                    0.02))
           (noise2 (add-constant noise1 const)))
      (is (approx:approxp
           (mi:mutual-information noise1 noise1 15)
           (mi:mutual-information noise1 noise2 15)
           :rtol 0.05)))))
