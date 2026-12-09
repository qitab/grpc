;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Package definition for cl-grpc (pure Common Lisp gRPC over HTTP/2).

(defpackage #:cl-grpc
  (:use #:common-lisp)
  (:local-nicknames
   (#:proto-impl #:cl-protobufs.implementation)
   (#:proto #:cl-protobufs))
  (:export
   ;; Lifecycle
   #:init-grpc
   #:shutdown-grpc

   ;; Channel & Transport
   #:channel
   #:channel-p
   #:make-channel
   #:make-ssl-channel
   #:close-channel
   #:channel-connectivity-state
   #:with-insecure-channel
   #:with-ssl-channel
   #:*ssl-transport-factory*
   #:transport
   #:tcp-transport
   #:make-tcp-transport
   #:make-unix-transport
   #:resolve-host-addresses
   #:transport-read-exact
   #:transport-write-all
   #:transport-close
   #:transport-open-p
   #:transport-peer-address
   #:transport-peer-identity
   #:transport-timeout
   #:tcp-listener
   #:make-tcp-listener
   #:make-unix-listener
   #:listener-accept
   #:listener-close
   #:listener-port

   ;; Name Resolution & Load Balancing
   #:register-resolver
   #:unregister-resolver
   #:find-resolver
   #:resolve-target
   #:subchannel
   #:subchannel-p
   #:subchannel-address
   #:subchannel-state
   #:*subchannel-initial-backoff*
   #:*subchannel-max-backoff*
   #:*subchannel-backoff-multiplier*
   #:*subchannel-backoff-jitter*

   ;; Compression (RFC 1952 gzip / RFC 1951 DEFLATE)
   #:*default-compression*
   #:gzip-compress
   #:gzip-decompress
   #:gzip-error
   #:gzip-size-limit-error

   ;; Client calls & streaming
   #:grpc-call
   #:grpc-async-call
   #:start-grpc-call
   #:async-call
   #:async-call-p
   #:async-call-ready-p
   #:async-call-wait
   #:check-server-status
   #:cancel-call
   #:call-cancelled-p
   #:with-client-stream
   #:stream-send
   #:stream-receive
   #:stream-close
   #:stream-cleanup
   #:do-stream-receive
   #:call-response-metadata
   #:call-trailing-metadata
   #:call-peer-identity

   ;; Context & Status
   #:context
   #:make-context
   #:context-p
   #:context-deadline
   #:context-metadata
   #:context-compression
   #:context-propagate
   #:*current-call*
   #:*propagate-context*
   #:call-context
   #:status-code-to-integer
   #:integer-to-status-code

   ;; Server & Method Details
   #:grpc-server
   #:grpc-server-p
   #:server-port
   #:stop-grpc-server
   #:run-grpc-server
   #:run-grpc-proto-server
   #:dispatch-requests
   #:send-initial-metadata
   #:server-send-status
   #:grpc-server-abort
   #:abort-status-code
   #:abort-status-message
   #:abort-server-stream
   #:grpc-insecure-server-credentials-create
   #:grpc-ssl-server-credentials-create
   #:*ssl-server-credentials-factory*
   #:server-credentials-valid-p
   #:server-credentials-handshake
   #:server-credentials-authorize-call
   #:method-details
   #:make-method-details
   #:method-details-p
   #:method-details-name
   #:method-details-serializer
   #:method-details-deserializer
   #:method-details-action
   #:method-details-server-stream
   #:method-details-client-stream
   #:method-details-input-streaming-p
   #:method-details-output-streaming-p

   ;; Thread Pool
   #:*default-thread-pool-size*
   #:thread-pool
   #:thread-pool-p
   #:make-thread-pool
   #:thread-pool-submit
   #:wait-for-thread-pool
   #:shutdown-thread-pool

   ;; cl-protobufs Integration
   #:install-cl-protobufs-hooks
   #:with-cl-protobufs-rpc
   #:start-call
   #:handle-client-stream-call
   #:handle-server-stream-call

   ;; Conditions
   #:grpc-call-error
   #:proto-call-error
   #:call-error
   #:call-error-status-message
   #:http2-error
   #:http2-protocol-error
   #:http2-stream-error

   ;; Configuration
   #:*max-receive-message-size*
   #:*max-send-message-size*
   #:*max-header-list-size*
   #:*max-concurrent-streams*
   #:*max-concurrent-connections*
   #:*handshake-timeout*
   #:*write-timeout*
   #:*on-handler-error*))
