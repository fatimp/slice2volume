(defpackage slice2volume/transforms
  (:use #:cl)
  (:local-nicknames (#:grid #:slice2volume/grid))
  (:export
   ;; Types
   #:affine
   #:trans-param
   ;; Accessors
   #:affine-matrix
   #:affine-offset
   #:trans-param-s
   #:trans-param-α
   #:trans-param-Δu
   #:trans-param-Δv
   #:trans-param-d
   #:trans-param-ϕ
   #:trans-param-ψ
   ;; Functions
   #:affine-apply
   #:slice->volume
   #:trans-copy-into! ; Oh fuck
   #:diagonal3
   #:plane-world-transform
   #:store-trans-param
   #:load-trans-param))
(in-package :slice2volume/transforms)

(serapeum:-> diagonal3 (single-float single-float single-float)
             (values rtg-math.types:mat3 &optional))
(declaim (inline diagonal3))
(defun diagonal3 (a b c)
  (m3:make a 0.0 0.0 0.0 b 0.0 0.0 0.0 c))

(serapeum:-> plane-normal (single-float single-float)
             (values rtg-math.types:vec3 &optional))
(defun plane-normal (ϕ ψ)
  (declare (optimize (speed 3)))
  (let ((sinϕ (sin ϕ))
        (cosϕ (cos ϕ))
        (sinψ (sin ψ))
        (cosψ (cos ψ)))
    (v3:make (* cosψ sinϕ)
             sinψ
             (* cosψ cosϕ))))

;; (ϕ, ψ) -> ∂n/∂ψ
(serapeum:-> plane-tangent (single-float single-float)
             (values rtg-math.types:vec3 &optional))
(defun plane-tangent (ϕ ψ)
  (declare (optimize (speed 3)))
  (let ((sinϕ (sin ϕ))
        (cosϕ (cos ϕ))
        (sinψ (sin ψ))
        (cosψ (cos ψ)))
    (v3:make (- (* sinψ sinϕ))
             cosψ
             (- (* sinψ cosϕ)))))

(serapeum:-> choose-tangent-vector (rtg-math.types:vec3)
             (values rtg-math.types:vec3 &optional))
(defun choose-tangent-vector (normal)
  (declare (optimize (speed 3)))
  (let ((orts (list #a(3 single-float . (0.0 0.0 1.0))
                    #a(3 single-float . (0.0 1.0 0.0))
                    #a(3 single-float . (1.0 0.0 0.0)))))
    (labels ((%go (orts best-vector best-dot-product)
               (if (null orts)
                   (values best-vector best-dot-product)
                   (let* ((vector (car orts))
                          (dot-product (v3:dot normal vector)))
                     (if (< dot-product (- best-dot-product 1f-1))
                         (%go (cdr orts) vector dot-product)
                         (%go (cdr orts) best-vector best-dot-product))))))
      (multiple-value-bind (vector dot)
          (%go orts normal 1.0)
        (v3:normalize (v3:- vector (v3:*s normal dot)))))))

(serapeum:-> world-transform-matrix (rtg-math.types:vec3 rtg-math.types:vec3)
             (values rtg-math.types:mat3 &optional))
(defun world-transform-matrix (v n)
  ;; V and N are already normalized
  (let* ((v2 v)
         (v1 (v3:cross v2 n)))
    (m3:from-columns v1 v2 n)))

(serapeum:-> planar-transform-matrix (single-float single-float
                                      single-float single-float)
             (values rtg-math.types:mat3 &optional))
(defun planar-transform-matrix (s ϕ Δu Δv)
  (let ((cos (cos ϕ))
        (sin (sin ϕ)))
    (m3:*
     (diagonal3 s s 1.0)
     (m3:make cos (- sin) 0.0 (+ sin) cos 0.0 0.0 0.0 1.0)
     (m3:make 1.0 0.0 Δu 0.0 1.0 Δv 0.0 0.0 1.0))))

(serapeum:-> %plane-world-transform (single-float single-float
                                     single-float single-float
                                     single-float single-float
                                     single-float)
             (values rtg-math.types:mat3 &optional))
(defun %plane-world-transform (ϕ ψ d α Δu Δv s)
  (let ((normal (plane-normal ϕ ψ)))
    (m3:*
     (world-transform-matrix
      (choose-tangent-vector normal)
      normal)
     (diagonal3 1.0 1.0 d)
     (planar-transform-matrix s α Δu Δv))))

(defstruct (trans-param (:constructor trans-param (s Δu Δv d α ϕ ψ)))
  (s  0f0 :type single-float)
  (Δu 0f0 :type single-float)
  (Δv 0f0 :type single-float)
  ;; Distance to the cutting plane
  (d  0f0 :type single-float)
  ;; Plane rotation around plane normal
  (α  0f0 :type single-float)
  ;; Normal angles
  (ϕ  0f0 :type single-float)
  (ψ  0f0 :type single-float))

(serapeum:-> plane-world-transform (trans-param)
             (values rtg-math.types:mat3 &optional))
(defun plane-world-transform (param)
  (%plane-world-transform
   (trans-param-ϕ  param)
   (trans-param-ψ  param)
   (trans-param-d  param)
   (trans-param-α  param)
   (trans-param-Δu param)
   (trans-param-Δv param)
   (trans-param-s  param)))

(defmethod conspack:encode-object append
    ((param trans-param) &key &allow-other-keys)
  (list
   (cons :s  (trans-param-s  param))
   (cons :Δu (trans-param-Δu param))
   (cons :Δv (trans-param-Δv param))
   (cons :d  (trans-param-d  param))
   (cons :α  (trans-param-α  param))
   (cons :ϕ  (trans-param-ϕ  param))
   (cons :ψ  (trans-param-ψ  param))))

(defmethod conspack:decode-object-allocate
    ((class (eql 'trans-param)) alist &key &allow-other-keys)
  (trans-param
   (cdr (assoc :s  alist))
   (cdr (assoc :Δu alist))
   (cdr (assoc :Δv alist))
   (cdr (assoc :d  alist))
   (cdr (assoc :α  alist))
   (cdr (assoc :ϕ  alist))
   (cdr (assoc :ψ  alist))))

(defmethod conspack:decode-object-initialize progn
    ((object trans-param) class alist &key &allow-other-keys)
  (declare (ignore class alist))
  object)

(serapeum:-> store-trans-param (trans-param (or pathname string))
             (values &optional))
(defun store-trans-param (param name)
  (with-open-file (out name :direction         :output
                            :if-does-not-exist :create
                            :if-exists         :supersede
                            :element-type      '(unsigned-byte 8))
    (write-sequence
     (let ((stream (fast-io:make-output-buffer)))
       (conspack:encode-to-buffer param stream)
       (fast-io:finish-output-buffer stream))
     out))
  (values))

(serapeum:-> load-trans-param ((or pathname string))
             (values trans-param &optional))
(defun load-trans-param (name)
  (with-open-file (in name :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (unless (= (read-sequence octets in)
                 (length octets))
        (error "Cannot read transform parameters"))
      (let ((stream (fast-io:make-input-buffer :vector octets)))
        (conspack:decode-value stream)))))

(serapeum:-> trans-copy-into! (trans-param trans-param)
             (values &optional))
(defun trans-copy-into! (dst src)
  (setf (trans-param-α  dst)
        (trans-param-α  src)
        (trans-param-Δu dst)
        (trans-param-Δu src)
        (trans-param-Δv dst)
        (trans-param-Δv src)
        (trans-param-d  dst)
        (trans-param-d  src)
        (trans-param-ϕ  dst)
        (trans-param-ϕ  src)
        (trans-param-ψ  dst)
        (trans-param-ψ  src)
        (trans-param-s  dst)
        (trans-param-s  src))
  (values))

;;; Affine

(defstruct (affine (:constructor affine (matrix offset)))
  (matrix (m3:identity)         :type rtg-math.types:mat3 :read-only t)   ; A
  (offset (v3:make 0.0 0.0 0.0) :type rtg-math.types:vec3 :read-only t))  ; b

;; R^3 -> R^3
(serapeum:-> affine-apply (affine rtg-math.types:vec3) (values rtg-math.types:vec3 &optional))
(declaim (inline affine-apply))
(defun affine-apply (affine x)
  (v3:+ (m3:*v (affine-matrix affine) x) (affine-offset affine)))      ; A x + b

;; (L, a) -> Σ |a_i| L_i
(serapeum:-> half-width (grid:unit-vector rtg-math.types:vec3)
             (values single-float &optional))
(defun half-width (extent axis)
  (loop for l across extent
        for a across axis
        sum (abs (* l a))))

;; State -> Affine
(serapeum:-> slice->volume (grid:grid grid:grid trans-param) (values affine &optional))
(defun slice->volume (slice volume state)
  (let* ((slice-extent  (grid:extent slice))
         (volume-extent (grid:extent volume))
         (unit          (reduce #'max volume-extent))
         (pixel         (/ (* (trans-param-s state) unit) (reduce #'max slice-extent)))
         (world<-uv     (diagonal3 (* pixel (aref slice-extent 0))
                                   (* pixel (aref slice-extent 1))
                                   pixel))
         (normal        (plane-normal (trans-param-ϕ state) (trans-param-ψ state)))
         (tangent       (plane-tangent (trans-param-ϕ state) (trans-param-ψ state)))  ; v
         (across        (v3:cross tangent normal))                                    ; u = v × n
         (plane         (m3:from-columns across tangent normal))                      ; W = (u, v, n)
         (rotation      (m3:* plane (m3:rotation-z (trans-param-α state))))
         (uvw<-world    (diagonal3 (/ 1.0 (aref volume-extent 0))
                                   (/ 1.0 (aref volume-extent 1))
                                   (/ 1.0 (aref volume-extent 2))))
         (d             (m3:*v plane (v3:make (* (trans-param-Δu state) (half-width volume-extent across))
                                              (* (trans-param-Δv state) (half-width volume-extent tangent))
                                              (* (trans-param-d  state) (half-width volume-extent normal))))))
    (affine (m3:*  uvw<-world rotation world<-uv)                      ; A = V^-1 R S
            (m3:*v uvw<-world d))))                                    ; b = V^-1 d


