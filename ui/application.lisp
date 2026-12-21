(in-package :slice2volume/ui)

(serapeum:-> add-filters-to-file-chooser-dialog (gir::object-instance load:loader-type)
             (values &optional))
(defun add-filters-to-file-chooser-dialog (dialog type)
  (let ((loaders (load:loaders type)))
    (when (cdr loaders)
      (loop with filter = (gtk4:make-file-filter)
            for loader in loaders do
              (loop for type in (load:loader-types loader) do
                (gtk4:file-filter-add-suffix filter type))
            finally
               (setf (gtk4:file-filter-name filter) "All supported formats")
               (gtk4:file-chooser-add-filter dialog filter)))
    (loop for loader in loaders
          for filter = (gtk4:make-file-filter) do
            (loop for type in (load:loader-types loader) do
              (gtk4:file-filter-add-suffix filter type))
            (setf (gtk4:file-filter-name filter) (load:loader-description loader))
            (gtk4:file-chooser-add-filter dialog filter)))
  (values))

(deftype dialog-type () '(or (eql :trans) load:loader-type))

(serapeum:-> file-chooser-dialog/load
    (gir::object-instance dialog-type
     (function (pathname) (values &optional)))
    (values &optional))
(defun file-chooser-dialog/load (parent-window type callback)
  (let ((dialog (gtk4:make-file-chooser-native
                 :title (if (eq type :trans)
                            "Choose a transform"
                            "Choose a model")
                 :parent parent-window
                 :action gtk4:+file-chooser-action-open+
                 :accept-label "Open"
                 :cancel-label "Cancel")))
    (cond
      ((eq type :trans)
       (let ((filter (gtk4:make-file-filter)))
         (gtk4:file-filter-add-suffix filter "trans")
         (setf (gtk4:file-filter-name filter) "Transform parameters (*.trans)")
         (gtk4:file-chooser-add-filter dialog filter)))
      ((typep type 'load:loader-type)
       (add-filters-to-file-chooser-dialog dialog type)))
    (gtk4:connect
     dialog "response"
     (lambda (widget response)
       (declare (ignore widget))
       (when (= response gtk4:+response-type-accept+)
         (let ((file (gio:file-path
                      (gtk4:file-chooser-file dialog))))
           (funcall callback (pathname file))))))
    (gtk4:native-dialog-show dialog)
    (values)))

(serapeum:-> file-chooser-dialog/save
    (gir::object-instance (function (pathname) (values &optional)))
    (values &optional))
(defun file-chooser-dialog/save (parent-window callback)
  (let ((dialog (gtk4:make-file-chooser-native
                 :title "Save a transform"
                 :parent parent-window
                 :action gtk4:+file-chooser-action-save+
                 :accept-label "Save"
                 :cancel-label "Cancel")))
    (let ((filter (gtk4:make-file-filter)))
      (gtk4:file-filter-add-suffix filter "trans")
      (setf (gtk4:file-filter-name filter) "Transform parameters (*.trans)")
      (gtk4:file-chooser-add-filter dialog filter))
    (gtk4:connect
     dialog "response"
     (lambda (widget response)
       (declare (ignore widget))
       (when (= response gtk4:+response-type-accept+)
         (let ((file (gio:file-path
                      (gtk4:file-chooser-file dialog))))
           (funcall callback (pathname file))))))
    (gtk4:native-dialog-show dialog)
    (values)))

(serapeum:-> error-dialog (gir::object-instance condition)
             (values &optional))
(defun error-dialog (parent condition)
  (let ((dialog (gtk4:make-dialog)))
    (setf (gtk4:window-transient-for dialog) parent)
    (gtk4:dialog-add-button dialog "Close" gtk4:+response-type-close+)
    (let ((label (gtk4:make-label
                  :str (with-output-to-string (out)
                         (princ condition out)))))
      (gtk4:box-append (gtk4:dialog-content-area dialog) label))
    (gtk4:connect dialog "response"
                  (lambda (widget id)
                    (declare (ignore widget id))
                    (gtk4:window-destroy dialog)))
    (setf (gtk4:window-modal-p dialog) t
          (gtk4:window-resizable-p dialog) nil
          (gtk4:window-title dialog) "Error")
    (gtk4:widget-show dialog))
  (values))

(serapeum:-> expand-widget (gir::object-instance &key (:hp boolean) (:vp boolean))
             (values &optional))
(defun expand-widget (widget &key (hp t) (vp t))
  (when hp
    (setf (gtk4:widget-hexpand-p widget) t
          (gtk4:widget-halign    widget) gtk4:+align-fill+))
  (when vp
    (setf (gtk4:widget-vexpand-p widget) t
          (gtk4:widget-valign    widget) gtk4:+align-fill+))
  (values))

(serapeum:-> box-append-with-label (gir::object-instance gir::object-instance
                                    string (member :h :v))
             (values &optional))
(defun box-append-with-label (parent widget label orientation)
  (declare (optimize (speed 3)))
  (flet ((get-orientation (o)
           (the (not null)
                (case o
                  (:h gtk4:+orientation-horizontal+)
                  (:v gtk4:+orientation-vertical+)))))
    (declare (inline get-orientation))
    (let ((box   (gtk4:make-box   :orientation (get-orientation orientation)
                                  :spacing 5))
          (label (gtk4:make-label :str label)))
      (gtk4:box-append box widget)
      (gtk4:box-append box label)
      (gtk4:box-append parent box)))
  (values))

(serapeum:-> scale (real real real real)
             (values gir::object-instance &optional))
(defun scale (min max value step)
  (flet ((d (x) (float x 0d0)))
    (declare (inline d))
    (let ((scale (gtk4:make-scale :min (d min) :max (d max) :step (d step)
                                  :orientation gtk4:+orientation-horizontal+)))
      (setf (gtk4:widget-size-request scale) '(200 10)
            (gtk4:widget-margin-start scale) 15
            (gtk4:widget-margin-end   scale) 15
            (gtk4:range-value         scale) (d value)
            (gtk4:scale-digits scale) 3
            (gtk4:scale-draw-value-p scale) t)
      scale)))

(gtk4:define-application (:name slice2volume :id "org.fatimp.slice2volume")
  (gtk4:define-main-window (window (gtk4:make-application-window
                                    :application gtk4:*application*))
    (unless lparallel:*kernel*
      (setq lparallel:*kernel* (lparallel:make-kernel 8)))
    (setf (gtk4:window-title window) "Slice2Volume")
    ;; KLUDGE: this setter is broken in cl-gtk4, so use gir directly
    (gir:invoke (window "set_size_request") 1200 700)
    (let* ((scene (tran:trans-param 1.0 0.0 0.0 0.0 0.0 0.0 (float (/ pi 2) 0.0)))
           (options (renderer-options nil))
           (toplevel-box (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 2))
           (huge-box     (gtk4:make-box :orientation gtk4:+orientation-horizontal+
                                        :spacing 0))
           (big-box      (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 10))
           (load-box     (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 5))
           (cut-box      (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 5))
           (plane-box    (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 5))
           (trans-box    (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 5))
           (opts-box     (gtk4:make-box :orientation gtk4:+orientation-vertical+
                                        :spacing 5))
           (label-box    (gtk4:make-box :orientation gtk4:+orientation-horizontal+
                                        :spacing 0))
           (load-frame  (gtk4:make-frame :label "Data Loading"))
           (trans-frame (gtk4:make-frame :label "Result exporting"))
           (cut-frame   (gtk4:make-frame :label "Cutting Plane Control"))
           (plane-frame (gtk4:make-frame :label "Planar Space Control"))
           (opts-frame  (gtk4:make-frame :label "Rendering options"))

           (renderer (make-drawing-area scene options))
           (slice-label  (gtk4:make-label :str "No slice loaded"))
           (volume-label (gtk4:make-label :str "No volume loaded"))
           ;; Data loading
           (slice-button   (gtk4:make-button :label "Load Slice"))
           (volume-button  (gtk4:make-button :label "Load Volume"))
           ;; Transform IO
           (save-transform (gtk4:make-button :label "Save transform"))
           (load-transform (gtk4:make-button :label "Load transform"))
           ;; Rendering options
           (overlap-button (gtk4:make-toggle-button :label "Draw overlapped"))
           ;; Cutting plane
           (ϕ-scale (scale 0d0 (* 2 pi) (tran:trans-param-ϕ scene) 1d-1))
           (ψ-scale (scale (- (/ pi 2)) (+ (/ pi 2)) (tran:trans-param-ψ scene) 1d-1))
           (d-scale (scale -1f0 1f0 (tran:trans-param-d scene) 1f-2))
           ;; Planar space
           (s-scale  (scale 5f-1 2f0 (tran:trans-param-s scene) 1f-2))
           (α-scale  (scale (- pi) (+ pi) (tran:trans-param-α scene) 1f-2))
           (Δu-scale (scale -1f0 1f0 (tran:trans-param-Δu scene) 1f-2))
           (Δv-scale (scale -1f0 1f0 (tran:trans-param-Δv scene) 1f-2)))
      (setf (gtk4:window-child window)      toplevel-box
            (gtk4:frame-child  load-frame)  load-box
            (gtk4:frame-child  cut-frame)   cut-box
            (gtk4:frame-child  plane-frame) plane-box
            (gtk4:frame-child  trans-frame) trans-box
            (gtk4:frame-child  opts-frame)  opts-box)
      (expand-widget (renderer-area renderer))
      (gtk4:box-append toplevel-box huge-box)
      (gtk4:box-append toplevel-box label-box)
      (gtk4:box-append huge-box (renderer-area renderer))
      (gtk4:box-append huge-box big-box)
      (gtk4:box-append big-box  load-frame)
      (gtk4:box-append big-box  cut-frame)
      (gtk4:box-append big-box  plane-frame)
      (gtk4:box-append big-box  trans-frame)
      (gtk4:box-append big-box  opts-frame)
      (gtk4:box-append load-box slice-button)
      (gtk4:box-append load-box volume-button)
      (gtk4:box-append label-box slice-label)
      (gtk4:box-append label-box volume-label)
      (expand-widget slice-label  :vp nil)
      (expand-widget volume-label :vp nil)
      (box-append-with-label cut-box ϕ-scale "ϕ" :h)
      (box-append-with-label cut-box ψ-scale "ψ" :h)
      (box-append-with-label cut-box d-scale  "d"  :h)
      (box-append-with-label plane-box α-scale  "α"  :h)
      (box-append-with-label plane-box Δu-scale "Δu" :h)
      (box-append-with-label plane-box Δv-scale "Δv" :h)
      (box-append-with-label plane-box s-scale "s" :h)
      (gtk4:box-append trans-box save-transform)
      (gtk4:box-append trans-box load-transform)
      (gtk4:box-append opts-box overlap-button)
      (flet ((%connect (scale f)
               (gtk4:connect
                scale "value-changed"
                (lambda (widget)
                  (declare (ignore widget))
                  (let ((x (float (gtk4:range-value scale) 0f0)))
                    (funcall f x))
                  (gtk4:gl-area-queue-render (renderer-area renderer))))))
        (macrolet ((connect (scale place)
                     `(%connect ,scale (lambda (x) (setf ,place x)))))
          (connect  ϕ-scale (tran:trans-param-ϕ  scene))
          (connect  ψ-scale (tran:trans-param-ψ  scene))
          (connect  d-scale (tran:trans-param-d  scene))
          (connect  α-scale (tran:trans-param-α  scene))
          (connect  s-scale (tran:trans-param-s  scene))
          (connect Δu-scale (tran:trans-param-Δu scene))
          (connect Δv-scale (tran:trans-param-Δv scene))))
      (gtk4:connect
       volume-button "clicked"
       (lambda (widget)
         (declare (ignore widget))
         (file-chooser-dialog/load
          window :volume
          (lambda (pathname)
            (handler-case
                (let ((volume (load:load-volume pathname)))
                  (when volume
                    (setf (gtk4:label-text volume-label)
                          (format nil "Volume ~a.~a loaded"
                                  (pathname-name pathname)
                                  (pathname-type pathname)))
                    (funcall (renderer-volume-uploader renderer) volume)
                    (gtk4:gl-area-queue-render (renderer-area renderer))))
              (error (c) (error-dialog window c)))
            (values)))))
      (gtk4:connect
       slice-button "clicked"
       (lambda (widget)
         (declare (ignore widget))
         (file-chooser-dialog/load
          window :slice
          (lambda (pathname)
            (handler-case
                (let ((slice (load:load-slice pathname)))
                  (when slice
                    (setf (gtk4:label-text slice-label)
                          (format nil "Slice ~a.~a loaded"
                                  (pathname-name pathname)
                                  (pathname-type pathname)))
                    (funcall (renderer-slice-uploader renderer) slice)
                    (gtk4:gl-area-queue-render (renderer-area renderer))))
              (error (c) (error-dialog window c)))
            (values)))))
      (gtk4:connect
       save-transform "clicked"
       (lambda (widget)
         (declare (ignore widget))
         (file-chooser-dialog/save
          window
          (lambda (pathname)
            (handler-case
                (tran:store-trans-param scene pathname)
              (error (c) (error-dialog window c)))))))
      (gtk4:connect
       load-transform "clicked"
       (lambda (widget)
         (declare (ignore widget))
         (file-chooser-dialog/load
          window :trans
          (lambda (pathname)
            (handler-case
                (progn
                  (tran:trans-copy-into!
                   scene (tran:load-trans-param pathname))
                  (setf (gtk4:range-value ϕ-scale)
                        (float (tran:trans-param-ϕ scene) 0d0)
                        (gtk4:range-value ψ-scale)
                        (float (tran:trans-param-ψ scene) 0d0)
                        (gtk4:range-value d-scale)
                        (float (tran:trans-param-d scene) 0d0)
                        (gtk4:range-value α-scale)
                        (float (tran:trans-param-α scene) 0d0)
                        (gtk4:range-value Δu-scale)
                        (float (tran:trans-param-Δu scene) 0d0)
                        (gtk4:range-value Δv-scale)
                        (float (tran:trans-param-Δv scene) 0d0)
                        (gtk4:range-value s-scale)
                        (float (tran:trans-param-s scene) 0d0))
                  (gtk4:gl-area-queue-render (renderer-area renderer)))
              (error (c) (error-dialog window c)))
            (values)))))
      (gtk4:connect
       overlap-button "toggled"
       (lambda (widget)
         (declare (ignore widget))
         (setf (renderer-options-draw-overlapped-p options)
               (gtk4:toggle-button-active-p overlap-button))
         (gtk4:gl-area-queue-render (renderer-area renderer)))))
    (unless (gtk4:widget-visible-p window)
      (gtk4:window-present window))))
