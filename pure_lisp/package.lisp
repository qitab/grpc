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
   #:gzip-error-message
   #:gzip-size-limit-error
   #:gzip-error-limit

   ;; Client calls & streaming
   #:call
   #:call-p
   #:call-method-name
   #:grpc-call
   #:grpc-async-call
   #:start-grpc-call
   #:send-message
   #:receive-message
   #:client-close
   #:free-call-data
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
   #:context-call-credentials
   #:context-retry-policy
   #:context-with-metadata
   #:context-metadata-value
   #:context-metadata-values
   #:call-context
   #:status-code-to-integer
   #:integer-to-status-code

   ;; Rich Error Details (google.rpc.Status / grpc-status-details-bin)
   #:status-details
   #:make-status-details
   #:status-details-p
   #:status-details-code
   #:status-details-message
   #:status-details-details
   #:encode-status-details
   #:decode-status-details

   ;; Interceptors, Per-RPC Call Credentials & Retry Policy
   #:client-call-info
   #:make-client-call-info
   #:client-call-info-p
   #:client-call-info-channel
   #:client-call-info-method
   #:client-call-info-client-streaming-p
   #:client-call-info-server-streaming-p
   #:client-interceptor
   #:make-client-interceptor
   #:client-interceptor-p
   #:client-interceptor-unary
   #:client-interceptor-stream
   #:server-call-info
   #:make-server-call-info
   #:server-call-info-p
   #:server-call-info-method
   #:server-call-info-client-streaming-p
   #:server-call-info-server-streaming-p
   #:server-interceptor
   #:make-server-interceptor
   #:server-interceptor-p
   #:server-interceptor-unary
   #:server-interceptor-stream
   #:make-bearer-token-credentials
   #:compose-call-credentials
   #:retry-policy
   #:retry-policy-p
   #:make-retry-policy
   #:retry-policy-max-attempts
   #:retry-policy-initial-backoff
   #:retry-policy-max-backoff
   #:retry-policy-backoff-multiplier
   #:retry-policy-retryable-status-codes

   ;; Standard gRPC Health Checking (grpc.health.v1.Health)
   #:health-service
   #:health-service-p
   #:make-health-service
   #:health-set-status
   #:health-get-status
   #:health-clear-status
   #:health-shutdown
   #:health-service-methods
   #:encode-health-check-request
   #:decode-health-check-request
   #:encode-health-check-response
   #:decode-health-check-response
   #:decode-health-list-response
   #:health-check

   ;; Standard gRPC Server Reflection (grpc.reflection.v1.ServerReflection)
   #:reflection-service
   #:reflection-service-p
   #:make-reflection-service
   #:reflection-register-service
   #:reflection-service-methods
   #:encode-reflection-request
   #:decode-reflection-response
   #:reflection-list-services
   #:reflection-file-containing-symbol
   #:reflection-file-by-filename

   ;; Server & Method Details
   #:grpc-server
   #:grpc-server-p
   #:server-port
   #:start-grpc-server-instance
   #:stop-grpc-server
   #:run-grpc-server
   #:run-grpc-proto-server
   #:dispatch-requests
   #:send-initial-metadata
   #:server-send-status
   #:grpc-server-abort
   #:abort-status-code
   #:abort-status-message
   #:abort-status-details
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
   #:call-error-status-details
   #:http2-error
   #:http2-error-code
   #:http2-error-message
   #:http2-protocol-error
   #:http2-stream-error
   #:http2-stream-error-id

   ;; Configuration
   #:*max-receive-message-size*
   #:*max-send-message-size*
   #:*max-header-list-size*
   #:*max-concurrent-streams*
   #:*max-concurrent-connections*
   #:*handshake-timeout*
   #:*write-timeout*
   #:*on-handler-error*))
