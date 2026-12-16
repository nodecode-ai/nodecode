;;;; webp.lisp --- WebP decoding through Nodecode's bundled libwebp sidecar.
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.evolved)

(define-error webp-malformed (error) (reason)
  (:report "~a" reason)
  (:documentation
   "Bytes WEBP-DECODE cannot read as a WebP, REASON saying why."))

(defun %webp-fail (control &rest arguments)
  (error 'webp-malformed :reason (apply #'format nil control arguments)))

(defparameter *webp-max-pixels* (* 8000 8000)
  "The most pixels WEBP-DECODE builds a picture of. A larger canvas is
refused from its header, before a byte of it is allocated: the format
allows 16384 x 16384, whose planes alone would take a gigabyte of heap.")

(defvar *webp-library-loaded-p* nil)
(defvar *webp-library-lock* (sb-thread:make-mutex :name "WebP library"))

(defun reset-webp-library ()
  (setf *webp-library-loaded-p* nil))

(pushnew 'reset-webp-library sb-ext:*init-hooks*)

(defun %webp-library-path ()
  "The bundled WebP shared library: env override, beside the installed binary,
or in a source checkout."
  (let* ((env (uiop:getenv "NODECODE_WEBP_LIBRARY"))
         (runtime (ignore-errors (nlk:runtime-directory)))
         (candidates
           (case (nlk:platform)
             (:linux '("lib/libnodecode-webp.so"))
             (:darwin '("lib/libnodecode-webp.dylib"))
             (:windows '("nodecode-webp.dll" "lib/nodecode-webp.dll"))))
         (checkout-candidates
           (case (nlk:platform)
             (:linux '("build/webp/lib/libnodecode-webp.so"))
             (:darwin '("build/webp/lib/libnodecode-webp.dylib"))
             (:windows '("nodecode-webp.dll" "tools/build/webp/nodecode-webp-x64.dll")))))
    (or (and env (plusp (length env)) (probe-file env))
        (and runtime
             (loop for rel in candidates
                   thereis (probe-file (merge-pathnames rel runtime))))
        (loop for rel in checkout-candidates
              thereis (ignore-errors
                        (probe-file (asdf:system-relative-pathname "nodecode" rel)))))))

(defun ensure-webp-library ()
  (unless *webp-library-loaded-p*
    (sb-thread:with-mutex (*webp-library-lock*)
      (unless *webp-library-loaded-p*
        (let ((path (%webp-library-path)))
          (unless path (%webp-fail "the bundled WebP library is missing"))
          ;; A saved image reopens the sidecar from its own folder, never from
          ;; the build box's path.
          (sb-alien:load-shared-object path :dont-save t)
          (setf *webp-library-loaded-p* t))))))

(sb-alien:define-alien-routine ("nodecode_webp_open" %webp-open) sb-alien:system-area-pointer
  (bytes sb-alien:system-area-pointer) (size sb-alien:unsigned-long-long)
  (limit sb-alien:unsigned-long-long) (width (* sb-alien:int)) (height (* sb-alien:int))
  (channels (* sb-alien:int)) (status (* sb-alien:int)))

(sb-alien:define-alien-routine ("nodecode_webp_close" %webp-close) sb-alien:void
  (image sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("nodecode_webp_decode" %webp-decode-into) sb-alien:int
  (image sb-alien:system-area-pointer) (pixels sb-alien:system-area-pointer)
  (size sb-alien:unsigned-long-long))

(defun webp-decode (octets)
  "The picture in OCTETS, a WebP file's bytes: (values PIXELS WIDTH HEIGHT
CHANNELS), PIXELS row-major octets of CHANNELS samples a pixel -- 3, R G B,
or 4, R G B and straight alpha when the file says it has alpha. Of an
animation, its first frame on the canvas. Signals WEBP-MALFORMED for bytes
it cannot read and for a canvas past *WEBP-MAX-PIXELS*."
  (ensure-webp-library)
  (let ((data (coerce octets 'octets)))
    (sb-sys:with-pinned-objects (data)
      (sb-alien:with-alien ((width sb-alien:int) (height sb-alien:int)
                            (channels sb-alien:int) (status sb-alien:int))
        (let ((image (%webp-open (sb-sys:vector-sap data) (length data) (max 0 *webp-max-pixels*)
                                 (sb-alien:addr width) (sb-alien:addr height)
                                 (sb-alien:addr channels) (sb-alien:addr status))))
          (when (zerop (sb-sys:sap-int image))
            (case status
              (2 (%webp-fail "a WebP of ~:dx~:d, past the ~:d pixels one is decoded at"
                             width height *webp-max-pixels*))
              (3 (%webp-fail "the WebP decoder could not allocate its frame state"))
              (t (%webp-fail "bytes that open no readable WebP frame"))))
          (unwind-protect
               (let ((pixels (make-array (* width height channels)
                                         :element-type '(unsigned-byte 8) :initial-element 0)))
                 (sb-sys:with-pinned-objects (pixels)
                   (when (zerop (%webp-decode-into image (sb-sys:vector-sap pixels) (length pixels)))
                     (%webp-fail "the WebP frame did not decode")))
                 (values pixels width height channels))
            (%webp-close image)))))))

(defun webp-pixels (octets)
  "OCTETS, a WebP, decoded to PIXELS for FIT-IMAGE: *IMAGE-DECODERS*'s
image/webp. Signals IMAGE-UNFIT, saying why, for bytes it cannot read --
and for any other error inside the decoder, so a file no one foresaw costs
the picture, never the turn."
  (handler-case (multiple-value-bind (data width height channels) (webp-decode octets)
                  (%make-pixels width height channels data))
    (error (e)
      (error 'image-unfit :reason (format nil "the WebP does not decode here: ~a" e)))))
