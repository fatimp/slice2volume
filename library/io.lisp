(defpackage slice2volume/io
  (:use #:cl)
  (:local-nicknames (#:tiff #:cl-libtiff))
  (:export
   ;; Conditions
   #:io-error
   ;; Types
   #:image
   #:slice-writer
   #:slice-loader
   #:volume-loader
   ;; IO info structure
   #:io
   #:io-types
   #:io-description
   ;; Functions
   #:slice-loaders
   #:volume-loaders
   #:load-volume
   #:load-slice))
(in-package :slice2volume/io)

(define-condition io-error (error)
  ((slicep       :reader  io-error-slice-p
                 :initarg :slicep)
   (dimensions   :reader  io-error-dimensions
                 :initarg :dimensions)
   (element-type :reader  io-error-element-type
                 :initarg :element-type))
  (:documentation "Signalled when an image participating in IO
operation has wrong dimensions and/or element-type.")
  (:report
   (lambda (c s)
     (format s
             #.(concatenate
                'string
                "Wrong array with dimensions ~a and element type ~a.~%"
                "Should be a ~d-dimensional array of dtype='uint8'")
             (io-error-dimensions   c)
             (io-error-element-type c)
             (if (io-error-slice-p  c)
                 2 3)))))

(deftype image (n) `(simple-array (unsigned-byte 8) ,n))

(deftype slice-writer ()
  '(function ((image 2) pathname) (values &optional)))

(deftype slice-loader ()
  '(function (pathname) (values (image 2) &optional)))

(deftype volume-loader ()
  '(function (pathname) (values (image 3) &optional)))

;; Numpy format
(declaim (ftype slice-loader numpy-slice-loader))
(defun numpy-slice-loader (pathname)
  (declare (optimize (speed 3)))
  (let ((array (numpy-npy:load-array pathname)))
    (unless (and (= (array-rank array) 2)
                 (equalp (array-element-type array)
                         '(unsigned-byte 8)))
      (error 'io-error
             :slicep       t
             :dimensions   (array-dimensions array)
             :element-type (array-element-type array)))
    array))

(declaim (ftype volume-loader numpy-volume-loader))
(defun numpy-volume-loader (pathname)
  (declare (optimize (speed 3)))
  (let ((array (numpy-npy:load-array pathname)))
    (unless (and (= (array-rank array) 3)
                 (equalp (array-element-type array)
                         '(unsigned-byte 8)))
      (error 'io-error
             :slicep       nil
             :dimensions   (array-dimensions array)
             :element-type (array-element-type array)))
    array))

(declaim (ftype slice-writer numpy-slice-writer))
(defun numpy-slice-writer (image pathname)
  (numpy-npy:store-array image pathname)
  (values))

;; Imago images
(serapeum:-> imago-intensities ((simple-array imago:grayscale-pixel (* *)))
             (values (simple-array (unsigned-byte 8) (* *)) &optional))
(defun imago-intensities (xs)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions xs)
                            :element-type '(unsigned-byte 8))))
    (map-into
     (sb-ext:array-storage-vector result)
     #'imago:gray-intensity
     (sb-ext:array-storage-vector xs))
    result))

(serapeum:-> imago-pixels ((simple-array (unsigned-byte 8) (* *)))
             (values (simple-array imago:grayscale-pixel (* *)) &optional))
(defun imago-pixels (xs)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions xs)
                            :element-type 'imago:grayscale-pixel)))
    (map-into
     (sb-ext:array-storage-vector result)
     #'imago:make-gray
     (sb-ext:array-storage-vector xs))
    result))

(declaim (ftype slice-loader imago-slice-loader))
(defun imago-slice-loader (pathname)
  (let* ((image (imago:read-image pathname))
         (pixels (imago:image-pixels (imago:convert-to-grayscale image))))
    (imago-intensities pixels)))

(declaim (ftype slice-writer imago-slice-writer))
(defun imago-slice-writer (image pathname)
  (imago:write-image
   (imago:make-grayscale-image-from-pixels
    (imago-pixels image))
   pathname))

;; TIFF
(serapeum:defconstructor tiff-dimensions
  (width  (unsigned-byte 32))
  (height (unsigned-byte 32))
  (depth  (unsigned-byte 32)))

(serapeum:-> rgba-intensities ((simple-array (unsigned-byte 32) (* *)))
             (values (simple-array (unsigned-byte 8) (* *)) &optional))
(defun rgba-intensities (xs)
  (declare (optimize (speed 3)))
  (let ((result (make-array (array-dimensions xs)
                            :element-type '(unsigned-byte 8))))
    (map-into
     (sb-ext:array-storage-vector result)
     (lambda (color)
       (multiple-value-bind (r g b)
           (tiff:split-rgba color)
         (floor (+ r g b) 3)))
     (sb-ext:array-storage-vector xs))
    result))

(serapeum:-> image-dimensions (tiff:tiff-handle)
             (values (or tiff-dimensions null) &optional))
(defun image-dimensions (tiff)
  (let ((width  (tiff:width  tiff))
        (height (tiff:height tiff)))
    (labels ((%go (n)
               (declare (type fixnum n))
               (if (and (= (tiff:width  tiff) width)
                        (= (tiff:height tiff) height))
                   (let ((m (1+ n))
                         (nextp (tiff:read-directory tiff)))
                     (if nextp (%go m) m)))))
      (let ((depth (%go 0)))
        (if depth (tiff-dimensions width height depth))))))

(declaim (ftype volume-loader tiff-volume-loader))
(defun tiff-volume-loader (name)
  (declare (optimize (speed 3)))
  (tiff:with-open-tiff (tiff name :input)
    (let ((dimensions (image-dimensions tiff)))
      (unless dimensions
        (error "Image pages must have the same dimension"))
      (let* ((depth  (tiff-dimensions-depth  dimensions))
             (width  (tiff-dimensions-width  dimensions))
             (height (tiff-dimensions-height dimensions))
             (image (make-array (list depth height width)
                                :element-type '(unsigned-byte 8))))
        (tiff:set-directory tiff 0)
        (loop for i below depth
              for slice = (rgba-intensities
                           (tiff:read-rgba-image-oriented tiff width height :topleft))
              do (loop with idx = (array-row-major-index image i 0 0)
                       for j below (array-total-size slice) do
                         (setf (row-major-aref image (+ idx j))
                               (row-major-aref slice j)))
                   (tiff:read-directory tiff))
        image))))

;; General IO functions
(serapeum:defconstructor io
  (types       list)
  (desc        string)
  (write-slice (or slice-writer  null))
  (load-slice  (or slice-loader  null))
  (load-volume (or volume-loader null)))

(defparameter *ios*
  (list (io '("npy")
            "Numpy array format"
            #'numpy-slice-writer
            #'numpy-slice-loader
            #'numpy-volume-loader)
        (io '("png" "tif" "tiff")
            "Lossless image formats"
            #'imago-slice-writer
            #'imago-slice-loader
            nil)
        (io '("tif" "tiff")
            "TIFF multipage image"
            nil nil
            #'tiff-volume-loader)))

(serapeum:-> io-description (io)
             (values string &optional))
(defun io-description (io)
  (format nil "~a (~{*.~a~^, ~})"
          (io-desc  io)
          (io-types io)))

(serapeum:-> slice-loaders () (values list &optional))
(defun slice-loaders ()
  (remove-if
   (lambda (io)
     (null (io-load-slice io)))
   *ios*))

(serapeum:-> volume-loaders () (values list &optional))
(defun volume-loaders ()
  (remove-if
   (lambda (io)
     (null (io-load-volume io)))
   *ios*))

(serapeum:-> slice-writers () (values list &optional))
(defun slice-writers ()
  (remove-if
   (lambda (io)
     (null (io-write-slice io)))
   *ios*))

(serapeum:-> load-volume (pathname)
             (values (or (image 3) null) &optional))
(defun load-volume (pathname)
  (let ((loader (find (pathname-type pathname)
                      (volume-loaders)
                      :test (lambda (x y)
                              (member x y :test #'string=))
                      :key  #'io-types)))
    (when loader
      (funcall (io-load-volume loader) pathname))))

(serapeum:-> load-slice (pathname)
             (values (or (image 2) null) &optional))
(defun load-slice (pathname)
  (let ((loader (find (pathname-type pathname)
                      (slice-loaders)
                      :test (lambda (x y)
                              (member x y :test #'string=))
                      :key  #'io-types)))
    (when loader
      (funcall (io-load-slice loader) pathname))))

(serapeum:-> slice-writer (pathname)
             (values (or (function ((image 2)) (values &optional)) null) &optional))
(defun slice-writer (pathname)
  (let ((writer (find (pathname-type pathname)
                      (slice-writers)
                      :test (lambda (x y)
                              (member x y :test #'string=))
                      :key  #'io-types)))
    (when writer
      (lambda (image)
        (funcall (io-write-slice writer) image pathname)))))
