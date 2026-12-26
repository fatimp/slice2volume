(in-package :slice2volume/ui)

(deftype slice-gpu-uploader  () '(function ((load:image 2)) (values &optional)))
(deftype volume-gpu-uploader () '(function ((load:image 3)) (values &optional)))

(defstruct context
  (slice-program  -1 :type fixnum)
  (slice-texture  -1 :type fixnum)
  (volume-program -1 :type fixnum)
  (volume-texture -1 :type fixnum)
  (empty-vao      -1 :type fixnum)
  (cube-program   -1 :type fixnum)
  (cube-vao       -1 :type fixnum)
  (cube-vbo       -1 :type fixnum)
  (cube-ebo       -1 :type fixnum)
  (plane-program  -1 :type fixnum)
  (slice-grid     nil :type (or null grid:grid))
  (volume-grid    nil :type (or null grid:grid))
  (texture-3d-size 0 :type (unsigned-byte 32)))

(defstruct (renderer-options (:constructor renderer-options (draw-overlapped-p)))
  (draw-overlapped-p nil :type boolean))

(serapeum:defconstructor renderer
  (area            gir::object-instance)
  (slice-uploader  slice-gpu-uploader)
  (volume-uploader volume-gpu-uploader))

(serapeum:-> volume-loaded-p (context)
             (values boolean &optional))
(defun volume-loaded-p (context)
  (/= (context-volume-texture context) -1))

(serapeum:-> slice-loaded-p (context)
             (values boolean &optional))
(defun slice-loaded-p (context)
  (/= (context-slice-texture context) -1))

(serapeum:-> default-slice-grid (grid:grid) (values grid:grid &optional))
(defun default-slice-grid (volume-grid)
  (let ((resolution (grid:resolution volume-grid)))
    (grid:make (aref resolution 0) (aref resolution 1))))

(defconstant +max-size-fallback+ 512)

(serapeum:-> maximal-texture-dimension-3d ()
             (values (unsigned-byte 32) &optional))
(defun maximal-texture-dimension-3d ()
  (flet ((texture-bad-p (n)
           (gl:tex-storage-3d :proxy-texture-3d 1 :r8 n n n)
           (let ((width  (gl:get-tex-level-parameter :proxy-texture-3d 0 :texture-width))
                 (height (gl:get-tex-level-parameter :proxy-texture-3d 0 :texture-height))
                 (depth  (gl:get-tex-level-parameter :proxy-texture-3d 0 :texture-depth)))
             (or (zerop width)
                 (zerop height)
                 (zerop depth)))))
    ;; We don't need bigger than 1000^3
    (let ((size (loop for n from 1000 downto 200 by 100
                      unless (texture-bad-p n) do (return n))))
      (if size size
          ;; Try it anyway. What else can we do?
          +max-size-fallback+))))

(serapeum:-> maybe-downsample-3d ((simple-array (unsigned-byte 8) (* * *))
                                  (unsigned-byte 32))
             (values (simple-array (unsigned-byte 8) (* * *)) &optional))
(defun maybe-downsample-3d (array max-size)
  (let ((max-dim (reduce #'max (array-dimensions array) :initial-value 0)))
    (if (> max-dim max-size)
        (down:downsample-3d array (ceiling (/ max-dim max-size)))
        array)))

(serapeum:-> make-slice-uploader (gir::object-instance context)
             (values slice-gpu-uploader &optional))
(defun make-slice-uploader (area context)
  (lambda (slice)
    (declare (type (load:image 2) slice))
    (setf (context-slice-grid context) (grid:from-array slice))
    (gtk4:gl-area-make-current area)
    ;; Delete an old texture if any
    (when (slice-loaded-p context)
      (gl:delete-texture (context-slice-texture context)))
    ;; Create and upload a new texture
    (let ((texture (gl:gen-texture)))
      (gl:bind-texture  :texture-2d texture)
      (gl:tex-parameter :texture-2d :texture-mag-filter :linear)
      (gl:tex-parameter :texture-2d :texture-min-filter :linear)
      (setf (context-slice-texture context) texture))
    (fast-upload-slice slice)
    (values)))

(serapeum:-> make-volume-uploader (gir::object-instance context)
             (values volume-gpu-uploader &optional))
(defun make-volume-uploader (area context)
  (lambda (volume)
    (declare (type (load:image 3) volume))
    (setf (context-volume-grid context) (grid:from-array volume))
    (let ((volume (maybe-downsample-3d volume (context-texture-3d-size context))))
      (gtk4:gl-area-make-current area)
      ;; Delete an old texture if any
      (when (volume-loaded-p context)
        (gl:delete-texture (context-volume-texture context)))
      ;; Create and upload a new texture
      (let ((texture (gl:gen-texture)))
        (gl:bind-texture :texture-3d texture)
        (gl:tex-parameter :texture-3d :texture-mag-filter :linear)
        (gl:tex-parameter :texture-3d :texture-min-filter :linear)
        (setf (context-volume-texture context) texture))
      (fast-upload-volume volume)
      (values))))

(serapeum:-> make-realize-handler (context)
             (values (function (gir::object-instance) (values &optional)) &optional))
(defun make-realize-handler (context)
  (lambda (area)
    (gtk4:gl-area-make-current area)
    (gl:clear-color 0.0 0.0 0.0 0.0)
    (gl:blend-func :src-alpha :one-minus-src-alpha)

    (let ((slice-program  (create-program *slice-program*))
          (volume-program (create-program *volume-program*))
          (cube-program   (create-program *cube-program*))
          (plane-program  (create-program *plane-program*))
          (empty-vao      (gl:gen-vertex-array))
          (cube-vao       (gl:gen-vertex-array))
          (cube-vbo       (gl:gen-buffer))
          (cube-ebo       (gl:gen-buffer)))

      (gl:bind-vertex-array cube-vao)
      (gl:enable-vertex-attrib-array 0)
      (gl:bind-buffer     :array-buffer         cube-vbo)
      (fast-upload-buffer :array-buffer         +cube-vertices+)
      (gl:bind-buffer     :element-array-buffer cube-ebo)
      (fast-upload-buffer :element-array-buffer +cube-indices+)
      (gl:vertex-attrib-pointer 0 3 :float nil 0 0)
      (gl:bind-vertex-array 0)

      (setf (context-empty-vao       context) empty-vao
            (context-cube-vao        context) cube-vao
            (context-slice-program   context) slice-program
            (context-volume-program  context) volume-program
            (context-cube-program    context) cube-program
            (context-cube-vbo        context) cube-vbo
            (context-cube-ebo        context) cube-ebo
            (context-plane-program   context) plane-program
            (context-texture-3d-size context)
            (maximal-texture-dimension-3d)))
    (values)))

(serapeum:-> make-unrealize-handler (context)
             (values (function (gir::object-instance) (values &optional)) &optional))
(defun make-unrealize-handler (context)
  (lambda (area)
    (gtk4:gl-area-make-current area)
    (gl:delete-vertex-arrays (list (context-empty-vao context)
                                   (context-cube-vao  context)))
    (gl:delete-buffers (list (context-cube-vbo context)
                             (context-cube-ebo context)))
    (gl:delete-program (context-slice-program  context))
    (gl:delete-program (context-volume-program context))
    (gl:delete-program (context-cube-program   context))
    (gl:delete-program (context-plane-program  context))
    (when (volume-loaded-p context)
      (gl:delete-texture (context-volume-texture context)))
    (when (slice-loaded-p context)
      (gl:delete-texture (context-slice-texture context)))
    (values)))

(serapeum:-> make-draw-handler (context tran:trans-param renderer-options)
             (values (function (gir::object-instance gir::object-instance)
                               (values boolean &optional))
                     &optional))
(defun make-draw-handler (context scene options)
  (lambda (area ctx)
    (declare (ignore ctx))
    (gl:clear :color-buffer-bit)
    (let* ((overlappedp (renderer-options-draw-overlapped-p options))
           (scale-factor (gtk4:widget-scale-factor area))
           (area-width  (* (gtk4:widget-width  area) scale-factor))
           (area-height (* (gtk4:widget-height area) scale-factor))
           (%area-width (floor area-width (if overlappedp 1 2)))
           (volume-grid (or (context-volume-grid context)
                            (grid:make 1 1 1)))
           (slice-grid (or (context-slice-grid context)
                           (default-slice-grid volume-grid)))
           (uv->uvw (tran:slice->volume slice-grid volume-grid scene)))
      (if overlappedp
          (gl:enable  :blend)
          (gl:disable :blend))
      (when (slice-loaded-p context)
        ;; Render slice
        (gl:bind-texture :texture-2d (context-slice-texture context))
        (multiple-value-bind (x y width height)
            (view:viewport-dimensions
             (gl:get-tex-level-parameter :texture-2d 0 :texture-width)
             (gl:get-tex-level-parameter :texture-2d 0 :texture-height)
             %area-width area-height)
          (gl:viewport x y width height))
        (let ((program (context-slice-program context)))
          (gl:use-program program)
          (set-int-uniform program "SAMPLER" 0)
          (set-vec-uniform program "COLOR"
                           (if overlappedp
                               (v4:make 1.0 0.0 0.0 1.0)
                               (v4:make 1.0 1.0 1.0 1.0))))
        (gl:active-texture :texture0)
        (gl:bind-vertex-array (context-empty-vao context))
        (gl:draw-arrays :triangle-strip 0 4))
      (when (volume-loaded-p context)
        ;; Render volume
        (gl:bind-texture :texture-3d (context-volume-texture context))
        (multiple-value-bind (x y width height)
            (view:viewport-dimensions
             (aref (grid:resolution slice-grid) 0)
             (aref (grid:resolution slice-grid) 1)
             %area-width area-height)
          (gl:viewport (+ (if overlappedp 0 %area-width) x) y width height))
        (let ((program (context-volume-program context)))
          (gl:use-program program)
          (set-int-uniform program "SAMPLER" 0)
          (set-vec-uniform program "COLOR"
                           (if overlappedp
                               (v4:make 0.0 1.0 0.0 0.5)
                               (v4:make 1.0 1.0 1.0 1.0)))
          (set-mat3-uniform program "MATRIX" (tran:affine-matrix uv->uvw))
          (set-vec-uniform  program "OFFSET" (tran:affine-offset uv->uvw)))
        (gl:active-texture :texture0)
        (gl:bind-vertex-array (context-empty-vao context))
        (gl:draw-arrays :triangle-strip 0 4))
      ;; Draw slice orientation
      ;; Firstly, draw a cube
      (let* ((width  (floor area-width  6))
             (height (floor area-height 6))
             (projection (m4:*
                          (proj:perspective
                           (float width)
                           (float height)
                           0.1 5.0 75.0)
                          (m4:look-at
                           (v3:make 0.0 1.0 0.0)
                           (v3:make -1.5 1.5 2.0)
                           (v3:make 0.0 0.0 0.0)))))
        (gl:viewport 0 0 width height)
        (let ((program (context-cube-program context)))
          (gl:use-program program)
          (set-mat4-uniform program "PROJECTION" projection))
        (gl:bind-vertex-array (context-cube-vao context))
        (%gl:draw-elements :lines 24 :unsigned-int 0)
        ;; Secondly, draw a plane
        (let ((program (context-plane-program context)))
          (gl:use-program program)
          (set-mat4-uniform program "PROJECTION" projection)
          (set-mat3-uniform program "MATRIX" (tran:affine-matrix uv->uvw))
          (set-vec-uniform  program "OFFSET" (tran:affine-offset uv->uvw)))
        (gl:bind-vertex-array (context-empty-vao context))
        (gl:draw-arrays :triangle-strip 0 4)))
    (values)))

(serapeum:-> make-drawing-area (tran:trans-param renderer-options)
             (values renderer &optional))
(defun make-drawing-area (scene options)
  (let ((area    (gtk4:make-gl-area))
        (context (make-context)))
    (setf (gtk4:gl-area-allowed-apis area) 1) ; OpenGL Only
    (gir:invoke (area "set_required_version") 4 2)
    (gtk4:connect area "realize"   (make-realize-handler   context))
    (gtk4:connect area "unrealize" (make-unrealize-handler context))
    (gtk4:connect area "render"    (make-draw-handler      context scene options))
    (renderer
     area
     (make-slice-uploader  area context)
     (make-volume-uploader area context))))
