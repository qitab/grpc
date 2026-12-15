;;;; -*- Mode: LISP; Syntax: Ansi-Common-Lisp; Base: 10; -*-

#.(unless (or #+asdf3.1 (version<= "3.1" (asdf-version)))
    (error "You need ASDF >= 3.1 to load this system correctly."))

(defsystem :grpc
  :author "Jonathan Godbout <jgodbout@google.com>"
  :version (:read-file-form "version.sexp")
  :description "Lisp wrapper for gRPC"
  :license "MIT"
  :depends-on (:cl-protobufs :cffi :bordeaux-threads)
  :serial t
  :in-order-to ((test-op (test-op :grpc/tests)))
  :components ((:file "grpc")
               (:file "libraries")
               (:file "thread-pool")
               (:file "shared")
               (:file "client")
               (:file "server")
               (:file "protobuf-integration")))

(defsystem :grpc/tests
  :name "Protobufs Tests"
  :author "Jonathan Godbout"
  :version "0.1"
  :licence "MIT-style"
  :maintainer '("Jon Godbout" "Carl Gay" "Nick Groszewski")
  :description      "Test code for gRPC for Common Lisp"
  :long-description "Test code for gRPC for Common Lisp"
  :defsystem-depends-on (:cl-protobufs.asdf)
  :depends-on (:grpc :clunit2 :flexi-streams :bordeaux-threads)
  :serial t
  :pathname "tests/"
  :components
  ((:module "packages"
    :serial t
    :pathname ""
    :components ((:file "pkgdcl")))
   (:module "root-suite"
    :serial t
    :pathname ""
    :components ((:file "root-suite")))
   (:module "integration-test"
    :serial t
    :pathname ""
    :depends-on ("packages")
    :components ((:file "integration-test")))
   (:module "cl-protobuf-integration-test"
    :serial t
    :pathname ""
    :depends-on ("packages")
    :components ((:protobuf-source-file "test")
                 (:file "cl-protobuf-integration-test"))))
  :perform (test-op (o c)
                    (uiop:symbol-call '#:grpc.test '#:run-all)))

(defsystem :grpc/pure-lisp
  :author "Jonathan Godbout <jgodbout@google.com>"
  :version (:read-file-form "version.sexp")
  :description "Pure Common Lisp gRPC over HTTP/2 implementation (no gRPC C core)"
  :license "MIT"
  :depends-on (:cl-protobufs :bordeaux-threads #+sbcl :sb-bsd-sockets)
  :serial t
  :pathname "pure_lisp/"
  :in-order-to ((test-op (test-op :grpc/pure-lisp-tests)))
  :components ((:file "package")
               (:file "util")
               (:file "status-details")
               (:file "gzip")
               (:file "thread-pool")
               (:file "hpack")
               (:file "transport")
               (:file "transport-abcl" :if-feature :abcl)
               (:file "framing")
               (:file "http2")
               (:file "resolver")
               (:file "interceptors")
               (:file "client")
               (:file "server")
               (:file "protobuf-integration")
               (:file "health")
               (:file "reflection")))

(defsystem :grpc/pure-lisp-tests
  :author "Jonathan Godbout <jgodbout@google.com>"
  :version (:read-file-form "version.sexp")
  :description "Unit and integration tests for pure Common Lisp gRPC (grpc/pure-lisp)"
  :license "MIT"
  :defsystem-depends-on (:cl-protobufs.asdf)
  :depends-on (:grpc/pure-lisp :clunit2 :flexi-streams :bordeaux-threads)
  :serial t
  :pathname "pure_lisp/tests/"
  :components
  ((:file "pkgdcl")
   (:file "root-suite")
   (:file "hpack-test")
   (:file "http2-test")
   (:file "resolver-test")
   (:file "tls-hook-test")
   #+(or sbcl ccl abcl) (:file "integration-test")
   (:protobuf-source-file "test")
   (:file "unit-test")
   #+(or sbcl ccl abcl) (:file "cl-protobuf-integration-test")
   (:file "ecosystem-test"))
  :perform (test-op (o c)
                    (uiop:symbol-call '#:cl-grpc.test '#:run-all)))

(defsystem :grpc/pure-lisp-tls
  :author "Jonathan Godbout <jgodbout@google.com>"
  :version (:read-file-form "version.sexp")
  :description "Optional TLS 1.2+ (ALPN h2) backend for grpc/pure-lisp (OpenSSL/CFFI on SBCL/CCL, JVM SSLEngine on ABCL)"
  :license "MIT"
  :depends-on (:grpc/pure-lisp (:feature (:not :abcl) :cffi) :bordeaux-threads)
  :serial t
  :pathname "pure_lisp/"
  :in-order-to ((test-op (test-op :grpc/pure-lisp-tls-tests)))
  :components ((:file "tls" :if-feature (:not :abcl))
               (:file "tls-abcl" :if-feature :abcl)))

(defsystem :grpc/pure-lisp-tls-tests
  :author "Jonathan Godbout <jgodbout@google.com>"
  :version (:read-file-form "version.sexp")
  :description "End-to-end OpenSSL TLS + ALPN h2 tests for grpc/pure-lisp-tls"
  :license "MIT"
  :depends-on (:grpc/pure-lisp-tls :clunit2 :bordeaux-threads :uiop)
  :serial t
  :pathname "pure_lisp/tests/"
  :components ((:file "tls-test"))
  :perform (test-op (o c)
                    (uiop:symbol-call '#:cl-grpc.test.tls '#:run)))
