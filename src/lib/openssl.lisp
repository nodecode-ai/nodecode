;;;; openssl.lisp --- the OpenSSL a Mac build opens: the one its release carries.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Loaded before cl+ssl (nodecode/openssl, the first of nodecode's
;;;; dependencies), because cl+ssl chooses its libraries as it loads. Left to
;;;; itself on Apple Silicon it opens /opt/homebrew/opt/openssl/lib, the path
;;;; of Homebrew's unversioned `openssl', and that name is OpenSSL 4 now.
;;;; Builds through 0.1.12 opened it there, and since OpenSSL 4 removed
;;;; ASN1_STRING_data, which cl+ssl's certificate check calls, they started
;;;; and then failed their first TLS connection, sign-in included: `The alien
;;;; function "ASN1_STRING_data" is undefined'. bind-asn1-string-get0
;;;; (src/lib/os.lisp) now reads certificates through ASN1_STRING_get0_data,
;;;; the name OpenSSL 4 kept, so a 4.x library no longer breaks a build.
;;;;
;;;; A release opens the OpenSSL 3 it carries. Builds through 0.1.18 opened
;;;; Homebrew's openssl@3 by its keg path, so a Mac without Homebrew could not
;;;; start them, and a fresh Intel Mac cannot get Homebrew at all: its
;;;; installer refuses every Intel Mac since
;;;; https://github.com/Homebrew/install/pull/1140, and Homebrew ships no
;;;; Intel macOS bottle of openssl@3. So the release build is pointed at an
;;;; OpenSSL tools/build/openssl/build.sh built for the release's floor
;;;; (NODECODE_BUILD_MAC_OPENSSL, its prefix; mac-build.sh sets it and
;;;; pack.sh refuses a Mac build without it), pack.sh copies its libcrypto and
;;;; libssl into the tarball's lib/, and the image opens them there at every
;;;; start (CARRIED-LIBRARY, src/lib/os.lisp). A checkout loaded on a Mac
;;;; without that setting opens Homebrew's openssl@3, as a developer's has.
;;;;
;;;; A cl+ssl already loaded from anywhere else when this file loads is an
;;;; error: that image would carry the other path into its dump.
;;;;
;;;; Everywhere else this file is empty: Linux opens libssl.so.3 by soname,
;;;; and Windows ships OpenSSL 3's DLLs beside the executable.

(in-package #:cl-user)

#+darwin
(let* ((built (uiop:getenv "NODECODE_BUILD_MAC_OPENSSL"))
       (folder (if (plusp (length built))
                   (namestring (merge-pathnames "lib/" (uiop:ensure-directory-pathname built)))
                   #+arm64 "/opt/homebrew/opt/openssl@3/lib/"
                   #-arm64 "/usr/local/opt/openssl@3/lib/")))
  ;; Read as this file loads, never as it compiles: a fasl compiled without
  ;; the setting must not pin Homebrew's path into a release built with it.
  (flet ((pin (define library file &aux (path (concatenate 'string folder file)))
           (let ((loaded (find library (cffi:list-foreign-libraries :loaded-only t)
                               :key #'cffi:foreign-library-name)))
             (when (and loaded
                        (string/= (namestring (cffi:foreign-library-pathname loaded)) path))
               (error "cl+ssl opened ~a before nodecode/openssl could name ~a; ~
                       load nodecode into an image that has not loaded cl+ssl"
                      (cffi:foreign-library-pathname loaded) path))
             ;; The two macros take their path unevaluated (CFFI's way).
             (eval (list define path)))))
    (pin 'cl+ssl/config:define-libcrypto-path 'cl+ssl/config::libcrypto "libcrypto.3.dylib")
    (pin 'cl+ssl/config:define-libssl-path 'cl+ssl/config::libssl "libssl.3.dylib")))
