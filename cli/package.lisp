(defpackage slice2volume/cli
  (:use #:cl #:command-line-parse)
  (:local-nicknames (#:pf   #:parse-float)
                    (#:io   #:slice2volume/io)
                    (#:tran #:slice2volume/transforms)
                    (#:opt  #:slice2volume/optimize)
                    (#:blur #:slice2volume/gaussian-blur)
                    (#:norm #:slice2volume/normalize))
  (:export #:slice2volume))
