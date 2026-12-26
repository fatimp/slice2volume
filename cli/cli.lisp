(in-package :slice2volume/cli)

(defparameter *clip-ratio*     0.02)
(defparameter *max-iterations* 1000)
(defparameter *xstol*          1d-6)
(defparameter *ftol*           1d-6)
(defparameter *nbins*          15)

(defun parse-positive-integer (string)
  (let ((n (parse-integer string)))
    (unless (plusp n)
      (error "Must be positive integer"))
    n))

(declaim (inline float-parser))
(defun float-parser (type)
  (lambda (string)
    (let ((x (pf:parse-float string :type type)))
      (when (minusp x)
        (error "Must be non-negative float"))
      x)))

(defun parse-unsigned-octet (string)
  (let ((n (parse-integer string)))
    (unless (<= 0 n 255)
      (error "Must be an integer from 0 to 255"))
    n))

(defparameter *register-parser*
  (seq
   (optional
    (flag   :verbose
            :short       #\v
            :long        "verbose"
            :description "Be verbose")
    (option :Δscale      "Δs"
            :long        "delta-scale"
            :fn          (float-parser 'double-float)
            :description "Initial delta for scale parameter")
    (option :Δangle      "Δa"
            :long        "delta-angle"
            :fn          (float-parser 'double-float)
            :description "Initial delta for angle parameters")
    (option :Δshift      "Δx"
            :long        "delta-shift"
            :fn          (float-parser 'double-float)
            :description "Initial delta for shift parameters")
    (option :max-iter    "N"
            :long        "max-iterations"
            :short       #\i
            :fn          #'parse-positive-integer
            :description "Maximal number of iterations")
    (option :nbins       "M"
            :long        "nbins"
            :short       #\b
            :fn          #'parse-positive-integer
            :description "Number of histogram bins")
    (option :clip-ratio  "R"
            :long        "clip-ratio"
            :short       #\r
            :fn          (float-parser 'single-float)
            :description "Normalization clip ratio")
    (option :σ           "σ"
            :short       #\s
            :long        "blur-sigma"
            :fn          (float-parser 'single-float)
            :description "Gaussian blur parameter")
    (option :xstol       "XSTOL"
            :long        "xstol"
            :short       #\t
            :fn          (float-parser 'double-float)
            :description "Parameter variance tolerance")
    (option :ftol        "FTOL"
            :long        "ftol"
            :short       #\T
            :fn          (float-parser 'double-float)
            :description "Mutual information variance tolerance"))
   (argument :fixed   "fixed")
   (argument :moving  "moving")
   (argument :initial "initial-guess")
   (argument :output  "output")))

(defparameter *slice-parser*
  (seq
   (optional
    (option  :background  "B"
             :short       #\b
             :long        "background"
             :fn          #'parse-unsigned-octet
             :description "Background pixel intensity (0-255)"))
   (argument :fixed       "fixed")
   (argument :moving      "moving")
   (argument :transform   "transform")
   (argument :output      "output-slice")))

(defparameter *parser*
  (choice
   (seq
    (command :what "register" :register
             :description "Register a slice in a volume")
    *register-parser*)
   (seq
    (command :what "apply" :apply
             :description "Cut a slice from a volume")
    *slice-parser*)))

(defun parse-args ()
  (handler-case
      (parse-argv *parser*)
    (error (c)
      (princ c *error-output*)
      (terpri  *error-output*)
      (print-usage *parser*)
      (uiop:quit 1))))

(defun logger (trans mi)
  (log:debug "Mutual information: ~f" mi)
  (log:debug "Current parameters: ~a" trans))

(defun report-unknown-writer (name)
  (format *error-output*
          "Do not know how to save a slice to ~a"
          name)
  (uiop:quit 1))

(defun register (argv)
  (let* ((fixed      (%assoc :fixed      argv))
         (moving     (%assoc :moving     argv))
         (output     (%assoc :output     argv))
         (initial    (%assoc :initial    argv))
         (max-iter   (%assoc :max-iter   argv 1000))
         (nbins      (%assoc :nbins      argv 15))
         (clip-ratio (%assoc :clip-ratio argv 0.02))
         (xstol      (%assoc :xstol      argv 1d-6))
         (ftol       (%assoc :ftol       argv 1d-6))
         (Δshift     (%assoc :Δshift     argv 5d-2))
         (Δangle     (%assoc :Δangle     argv 5d-2))
         (Δscale     (%assoc :Δscale     argv 1d-1))
         (σ          (%assoc :σ          argv 1.6))
         (verbose    (%assoc :verbose    argv))

         (fixed  (norm:normalize-image
                  (io:load-slice  (pathname fixed))
                  clip-ratio))
         (moving (norm:normalize-image
                  (io:load-volume (pathname moving))
                  clip-ratio))
         (initial (tran:load-trans-param initial)))

    (log:config (if verbose :debug :info))
    (multiple-value-bind (transform initial-cost final-cost steps)
        (flet ((preprocess (image)
                 (blur:gaussian-blur image σ)))
          (opt:register-slice fixed moving initial
                              :nbins          nbins
                              :max-iterations max-iter
                              :ftol           ftol
                              :xstol          xstol
                              :Δshift         Δshift
                              :Δangle         Δangle
                              :Δscale         Δscale
                              :logger         #'logger
                              :preprocessor   #'preprocess))
      (log:info "Done in ~d steps. Initial cost: ~f. Final cost: ~f"
                steps initial-cost final-cost)
      (tran:store-trans-param transform output))))

(defun slice (argv)
  (let* ((background (%assoc :background argv 0))
         (fixed      (%assoc :fixed      argv))
         (moving     (%assoc :moving     argv))
         (output     (%assoc :output     argv))
         (transform  (%assoc :transform  argv))

         ;; KLUDGE: We need only dimensions of the fixed slice as a
         ;; reference, but decoding the whole slice data is cheap.
         (fixed  (io:load-slice  (pathname fixed)))
         (moving (io:load-volume (pathname moving)))
         (output (pathname output))
         (transform (tran:load-trans-param transform))
         (writer (io:slice-writer output))
         (slice-grid  (grid:from-array fixed))
         (volume-grid (grid:from-array moving)))
    (unless writer
      (report-unknown-writer output))
    (funcall
     writer
     (slice:slice/octet
      moving
      (array-dimension fixed 0)
      (array-dimension fixed 1)
      (tran:slice->volume slice-grid volume-grid transform)
      background))))

(defun slice2volume ()
  (unless lparallel:*kernel*
    (setq lparallel:*kernel* (lparallel:make-kernel 8)))
  (sb-ext:disable-debugger)
  (sb-int:set-floating-point-modes :traps nil)
  (let ((argv (parse-args)))
    (ecase (%assoc :what argv)
      (:register (register argv))
      (:apply    (slice    argv))))
  (uiop:quit 0))
