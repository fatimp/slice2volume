(in-package :slice2volume/ui)

(macrolet ((frob (type)
             `(varjo:define-vari-function texcoord ((space-coord ,type))
                (let ((res (/ (1+ space-coord) 2)))
                  ;; FIXME: Without this the image will be flipped
                  ;; around the Ox axis, but in sync with CPU code.
                  #+nil
                  (setf (vari:swizzle res :y)
                        (- 1 (vari:swizzle res :y)))
                  res))))
  (frob :vec2)
  (frob :vec3))

(declaim (type varjo.internals:vertex-stage *slice-vertex-shader*))
(defparameter *slice-vertex-shader*
  (varjo:make-stage
   :vertex
   '() ; No inputs
   '() ; No uniforms
   '(:330)
   `((let* ((square (vector
                     (vari:vec2 -1 -1)
                     (vari:vec2 +1 -1)
                     (vari:vec2 -1 +1)
                     (vari:vec2 +1 +1)))
            (vertex2 (aref square vari:gl-vertex-id))
            (vertex4 (vari:vec4 vertex2 0 1)))
         (values vertex4 vertex2)))))

(declaim (type varjo.internals:fragment-stage *slice-fragment-shader*))
(defparameter *slice-fragment-shader*
  (varjo:make-stage
   :fragment
   '((coord   :vec2))      ; Texture coordinate
   '((sampler :sampler-2d) ; Texture sampler
     (color   :vec4))      ; Draw color
   '(:330)
   `((let ((intensity (vari:swizzle (vari:texture sampler (texcoord coord)) :r)))
       (* color (vari:vec4 (vari:vec3 intensity) 1))))))

(defparameter *slice-program*
  (varjo:rolling-translate
   (list *slice-vertex-shader*
         *slice-fragment-shader*)))

(declaim (type varjo.internals:vertex-stage *volume-vertex-shader*))
(defparameter *volume-vertex-shader*
  (varjo:make-stage
   :vertex
   '()                  ; No inputs
   '((matrix :mat3)  ; A
     (offset :vec3)) ; b
   '(:330)
   `((let* ((square (vector
                     (vari:vec2 -1 -1)
                     (vari:vec2 +1 -1)
                     (vari:vec2 -1 +1)
                     (vari:vec2 +1 +1)))
            (v (aref square vari:gl-vertex-id)))
       (values (vari:vec4 v 0 1)
               (+ (* matrix (vari:vec3 v 0)) offset))))))

(declaim (type varjo.internals:fragment-stage *volume-fragment-shader*))
(defparameter *volume-fragment-shader*
  (varjo:make-stage
   :fragment
   '((coord   :vec3))      ; Texture coordinate
   '((sampler :sampler-3d) ; Texture sampler
     (color   :vec4))      ; Draw color
   '(:330)
   `((let* ((coord (texcoord coord))
            (clamped (vari:clamp coord (vari:vec3 0) (vari:vec3 1))))
       (if (= coord clamped)
           (let ((intensity (vari:swizzle (vari:texture sampler coord) :r)))
             (* color (vari:vec4 (vari:vec3 intensity) 1)))
           (vari:discard))))))

(defparameter *volume-program*
  (varjo:rolling-translate
   (list *volume-vertex-shader*
         *volume-fragment-shader*)))

(declaim (type varjo.internals:vertex-stage *cube-vertex-shader*))
(defparameter *cube-vertex-shader*
  (varjo:make-stage
   :vertex
   '((vertex     :vec3)) ; Cube vertex coordinate
   '((projection :mat4)) ; Projection to the screen
   '(:330)
   `((* projection (vari:vec4 vertex 1)))))

(declaim (type varjo.internals:fragment-stage *cube-fragment-shader*))
(defparameter *cube-fragment-shader*
  (varjo:make-stage
   :fragment
   '() ; No inputs
   '() ; No uniforms
   '(:330)
   `((vari:vec4 1.0 0.0 0.0 1.0))))

(defparameter *cube-program*
  (varjo:rolling-translate
   (list *cube-vertex-shader*
         *cube-fragment-shader*)))

(declaim (type varjo.internals:vertex-stage *plane-vertex-shader*))
(defparameter *plane-vertex-shader*
  (varjo:make-stage
   :vertex
   '()                   ; No inputs
   '((matrix     :mat3)  ; A
     (offset     :vec3)  ; b
     (projection :mat4)) ; Projection to the screen
   '(:330)
   `((let* ((square (vector
                     (vari:vec2 -3 -3)
                     (vari:vec2 +3 -3)
                     (vari:vec2 -3 +3)
                     (vari:vec2 +3 +3)))
            (v (aref square vari:gl-vertex-id))
            (world (+ (* matrix (vari:vec3 v 0)) offset)))
       (values (* projection (vari:vec4 world 1))
               world)))))

(declaim (type varjo.internals:fragment-stage *plane-fragment-shader*))
(defparameter *plane-fragment-shader*
  (varjo:make-stage
   :fragment
   '((coord :vec3)) ; Fragment coordinate
   '()
   '(:330)
   `((let ((clamped (vari:clamp coord (vari:vec3 -1) (vari:vec3 1))))
       (if (= coord clamped)
           (vari:vec4 0 0 1 1)
           (vari:discard))))))

(defparameter *plane-program*
  (varjo:rolling-translate
   (list *plane-vertex-shader*
         *plane-fragment-shader*)))
