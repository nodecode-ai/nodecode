;;;; webp-native.lisp --- the release-bundled libwebp adapter.
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.evolved)

(defvar *webp-library-loaded-p* nil)
(defvar *webp-library-lock* (sb-thread:make-mutex :name "WebP library"))

(defun reset-webp-library ()
  (setf *webp-library-loaded-p* nil))

(pushnew 'reset-webp-library sb-ext:*init-hooks*)

(defun ensure-webp-library ()
  (unless *webp-library-loaded-p*
    (sb-thread:with-mutex (*webp-library-lock*)
      (unless *webp-library-loaded-p*
        (let* ((name (case (nlk:platform)
                       (:linux "lib/libnodecode-webp.so")
                       (:darwin "lib/libnodecode-webp.dylib")
                       (:windows "lib/nodecode-webp.dll")))
               (runtime (ignore-errors (nlk::runtime-directory)))
               (path (and name
                          (or (and runtime (probe-file (merge-pathnames name runtime)))
                              (ignore-errors
                                (probe-file (asdf:system-relative-pathname
                                             "nodecode" (concatenate 'string "build/webp/" name))))))))
          (unless path (%webp-fail "the bundled WebP library is missing"))
          ;; A saved image reopens the sidecar from its own folder, not
          ;; from the absolute path of the process that last used WebP.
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

(defun %decode-webp-natively (octets)
  "OCTETS as (values PIXELS WIDTH HEIGHT CHANNELS), RGB or straight RGBA.
An animation contributes just its first frame on the canvas."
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

(setf *webp-decoder* '%decode-webp-natively)
