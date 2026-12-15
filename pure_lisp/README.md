# cl-grpc — Pure Common Lisp gRPC over HTTP/2

A Common Lisp implementation of gRPC over HTTP/2 (ASDF system `:grpc/pure-lisp`, package `#:cl-grpc`) with **zero gRPC C-core or CFFI dependencies**.

## Loading & Testing (ASDF)

```lisp
(asdf:load-system :grpc/pure-lisp)
(asdf:test-system :grpc/pure-lisp)

;; Optional OpenSSL/CFFI TLS 1.2+ / ALPN h2 backend:
(asdf:load-system :grpc/pure-lisp-tls)
(asdf:test-system :grpc/pure-lisp-tls)
```

## Features

- **RFC 7541 HPACK**: Static table, dynamic table with eviction and size updates, prefix integers, and full RFC 7541 Appendix B Huffman encoder & decoder.
- **RFC 7540 HTTP/2**: Binary framing, multiplexed streams over a persistent connection, `HEADERS` + `CONTINUATION` reassembly, `DATA` frame splitting, `SETTINGS` (with client `SETTINGS_MAX_CONCURRENT_STREAMS` enforcement), `PING`/`PING ACK` keepalive (`:keepalive-time`, `:keepalive-timeout`, `:keepalive-permit-without-calls`) and `:idle-timeout`, asynchronous control-frame writing (preventing reader-thread write-lock deadlocks), `WINDOW_UPDATE` connection & stream flow control, `RST_STREAM`, and two-phase `GOAWAY` graceful shutdown (`stop-grpc-server :grace-period`).
- **Pure-Lisp gRPC `gzip` Compression**: Full RFC 1951 DEFLATE (stored, fixed
  Huffman, and dynamic Huffman inflate; LZ77 with per-block optimal selection
  among dynamic Huffman BTYPE=2 via Package-Merge + RLE, fixed Huffman BTYPE=1,
  and stored BTYPE=0 blocks) and RFC 1952 gzip codec with CRC-32/ISIZE
  validation and streaming `*max-receive-message-size*` zip-bomb protection.
  Advertises `grpc-accept-encoding: identity,gzip` and supports channel-level
  (`:compression :gzip`), server-level (`:compression :gzip`), global
  (`*default-compression*`), and per-call (`make-context :compression :gzip`)
  compression.

- **Optional TLS 1.2+ / ALPN `h2` (`:grpc/pure-lisp-tls`)**: Core
  `:grpc/pure-lisp` provides pluggable TLS hooks (`*ssl-transport-factory*`,
  `*ssl-server-credentials-factory*`, `make-ssl-channel`, `with-ssl-channel`,
  `grpc-ssl-server-credentials-create`, `server-credentials-authorize-call`)
  with zero CFFI/OpenSSL dependencies. Loading optional ASDF system
  `:grpc/pure-lisp-tls` installs an OpenSSL memory-BIO TLS 1.2+ backend on
  SBCL/CCL (or a native JVM `SSLEngine` backend with zero CFFI/OpenSSL
  dependencies on ABCL) with ALPN `h2` negotiation, in-memory PEM loading,
  hostname/IP verification, and mTLS client authentication.
- **Pluggable Name Resolution & Client-Side Load Balancing**: Extensible
  resolver registry (`register-resolver`, `unregister-resolver`,
  `find-resolver`, `resolve-target`) with built-in `dns:///host:port`
  (dual-stack IPv6 + IPv4 `getaddrinfo`), multi-endpoint `ipv4:h1:p1,h2:p2` and
  `ipv6:[::1]:p1,[::1]:p2`, `unix:/path`, and plain `host:port`. Channels
  manage a subchannel pool (`channel-connectivity-state` across `:idle`,
  `:connecting`, `:ready`, `:transient-failure`, `:shutdown`) with jittered
  exponential reconnect backoff and `:pick-first` / `:round-robin` load
  balancing (`:load-balancing-policy` on `make-channel`).
- **Pluggable Transport Layer**: Generic `transport` protocol
  (`transport-read-exact`, `transport-write-all`, `transport-close`,
  `transport-open-p`) with native dual-stack IPv6/IPv4 TCP and Unix domain
  socket (`unix:/path`, `unix:///path`, `make-unix-transport`,
  `make-unix-listener`) backends on SBCL (`sb-bsd-sockets`), Clozure CL
  (`ccl:make-socket`), and Armed Bear Common Lisp (Java NIO `SocketChannel` /
  `ServerSocketChannel` / `Selector` and Java 16+ `UnixDomainSocketAddress`),
  plus an in-memory `pipe-transport` for unit testing.
  Custom transports (such as TLS) can be plugged in via `make-channel
  :transport-factory ... :scheme "https"` on clients and by specializing
  `server-credentials-valid-p` / `server-credentials-handshake` /
  `server-credentials-authorize-call` on servers.
- **gRPC Wire Protocol & API Parity with `#:grpc`** (see [Differences from `#:grpc`](#differences-from-grpc) for what is not covered):
  - Unary, server-streaming, client-streaming, and bidirectional-streaming RPCs.
  - Synchronous and non-blocking asynchronous calls (`:callback`, `grpc-async-call`, `async-call-wait`, `async-call-ready-p`).
  - ASCII and binary (`-bin` Base64) request/response/trailing metadata.
  - Per-RPC deadlines (`grpc-timeout`), explicit cancellation (`cancel-call`, `call-cancelled-p`), automatic `*current-call*` remaining-deadline and cancellation propagation (`*propagate-context*`, `make-context :propagate`), percent-encoded `grpc-message` status details across all 17 gRPC status codes, and pure-Lisp `google.rpc.Status` rich error details (`grpc-status-details-bin`, `encode-status-details`, `decode-status-details`, `call-error-status-details`, integrated with `grpc-server-abort` and `grpc-call-error`).
  - Client and server unary & streaming interceptor chains (`:interceptors` on `make-channel`, `run-grpc-server`, `run-grpc-proto-server`; `make-client-interceptor`, `make-server-interceptor`, `context-with-metadata`, `context-metadata-value`).
  - Per-RPC credentials (`:call-credentials` on `make-channel` and `make-context`, `make-bearer-token-credentials`, `compose-call-credentials`). Fail closed on plaintext channels by default unless using a secure transport (`make-ssl-channel`, `:scheme "https"`, `:transport-secure-p t`) or opting in via `:allow-insecure-credentials t`.
  - Configurable service-config style unary client retry policy (`:retry-policy` / `make-retry-policy`) with jittered exponential backoff, deadline enforcement, `grpc-previous-rpc-attempts`, and `grpc-retry-pushback-ms` handling (capped at `max-backoff` with interruptible wait).
  - Pure-Lisp standard gRPC Health Checking (`grpc.health.v1.Health`: `Check`, `List`, and condvar-backed streaming `Watch` with configurable `:max-watchers` (default `8`, `NIL` for unlimited) via `make-health-service`, `health-set-status`, `health-get-status`, `health-clear-status`, `health-shutdown`, `health-service-methods`, `health-check`).
  - Pure-Lisp standard gRPC Server Reflection (`grpc.reflection.v1.ServerReflection` and `v1alpha`: bidi-streaming `ServerReflectionInfo` backed by `cl-protobufs` descriptors via `make-reflection-service`, `reflection-register-service`, `reflection-service-methods`, `reflection-list-services`, `reflection-file-containing-symbol`, `reflection-file-by-filename`). Exports no application services by default (`:services nil`); pass an explicit `:services (...)` list or `:services :all`.
  - Multi-threaded worker pool server (`run-grpc-server`, `run-grpc-proto-server`, `dispatch-requests`).
  - Coexists in the same image with the C-core `#:grpc` package via `#:cl-grpc` and `with-cl-protobufs-rpc` / `install-cl-protobufs-hooks`.

## Differences from `#:grpc`

The exported names, argument lists, conditions (`grpc-call-error`, `proto-call-error`, `grpc-server-abort`), metadata format and return values match package `grpc`, so code moves over by changing the package. What differs:

- **TLS/SSL (`with-ssl-channel`, `grpc-ssl-server-credentials-create`) is optional.** Core `:grpc/pure-lisp` has zero CFFI/OpenSSL dependencies; `with-ssl-channel` and `grpc-ssl-server-credentials-create` fail closed unless a TLS backend is installed via `:grpc/pure-lisp-tls` (OpenSSL + CFFI) or by binding `*ssl-transport-factory*` / `*ssl-server-credentials-factory*` (or passing `:transport-factory` to `make-channel` and specializing `server-credentials-valid-p` / `server-credentials-handshake` / `server-credentials-authorize-call` on servers).
- **Targets.** `host:port`, `[ipv6]:port`, `dns:///host:port`,
  `ipv4:h1:p1,h2:p2`, `ipv6:[::1]:p1,[::1]:p2`, `unix:/path`, `unix:///path`,
  and custom schemes registered with `register-resolver` are supported. Host
  names resolve both IPv6 and IPv4 addresses via `getaddrinfo` with automatic
  connect fallback. A host without a port is not accepted.
- **Both libraries in one image.** The C-core `#:grpc` package sets the `cl-protobufs` RPC hooks when it loads, so it owns the global hooks whenever it is present. Wrap client code that calls generated stubs on a `cl-grpc` channel in `with-cl-protobufs-rpc`. `cl-grpc` rebinds the hooks itself on the threads it creates (server handlers and asynchronous callbacks), so stubs called there reach `cl-grpc` without further wrapping.
- **Initial metadata is sent with the first response message** (or folded into a Trailers-Only response), not before the handler runs, so that a handler can still call `send-initial-metadata` with its own metadata.
- **Handler errors.** An error other than `grpc-server-abort` no longer escapes the handler thread: the client gets `INTERNAL` with a generic message and the condition is passed to `*on-handler-error*`. A `grpc-call-error` (for example from an oversized request, or from a nested call) is forwarded with its own status.
- **Cancellation is visible to streaming handlers.** `stream-receive` / `receive-message` on a server call signal `grpc-call-error` when the client cancels or disconnects, where `grpc` returns `NIL` as for a normal end of stream.
- **Local call failures cancel the call.** If a call is abandoned before the request was fully sent (an error in the body of `with-client-stream`, a message over `*max-send-message-size*`), the stream is reset rather than waited on.

## Configuration

Set these globally (`setf`): most are read on threads `cl-grpc` creates, which do not see `let` bindings made by the caller.

- `*max-receive-message-size*` (4 MiB) and `*max-send-message-size*` (`NIL`, unlimited), as in gRPC C-core.
- `*default-compression*` (`NIL` / `:identity` / `:gzip`): default outgoing gRPC compression for channels and servers.
- `*max-header-list-size*` (64 KiB): largest header block accepted, advertised as `SETTINGS_MAX_HEADER_LIST_SIZE`.
- `*max-concurrent-streams*` (1024): streams a server accepts per connection; further ones are refused with `REFUSED_STREAM`.
- `*max-concurrent-connections*` (1024): concurrent client connections (active plus pending handshake) a server accepts at once, or `NIL` for no limit.
- `*handshake-timeout*` (20 s): how long a server waits for transport and HTTP/2 handshakes on an accepted connection.
- `*write-timeout*` (`NIL`): default write timeout in seconds for HTTP/2 transport writes (`transport-write-all :timeout`).
- `*propagate-context*` (`T`): automatically propagates remaining deadline and cancellation from `*current-call*` to downstream client calls unless overridden via `(make-context :propagate nil)`.
- `*on-handler-error*`: function of `(condition method-name)` called for unhandled handler errors; by default writes a line to `*error-output*`.
- `*default-thread-pool-size*`: default size of server and client worker pools.
- `*subchannel-initial-backoff*` (1.0 s), `*subchannel-max-backoff*` (120.0 s), `*subchannel-backoff-multiplier*` (1.6), and `*subchannel-backoff-jitter*` (0.2): default reconnect backoff parameters for subchannels.

## Package Layout

- `package.lisp` — `#:cl-grpc` package exports
- `util.lisp` — octet vectors, big-endian I/O, UTF-8, Base64, percent-encoding, `grpc-timeout`, status codes, conditions
- `status-details.lisp` — pure-Lisp protobuf wire helpers and `google.rpc.Status` (`grpc-status-details-bin`) rich error details
- `gzip.lisp` — pure-Lisp RFC 1951 DEFLATE and RFC 1952 gzip codec
- `thread-pool.lisp` — `bordeaux-threads` worker pool
- `hpack.lisp` — RFC 7541 HPACK & Huffman codec
- `transport.lisp` — `transport` protocol, dual-stack SBCL & CCL `tcp-transport` / Unix domain sockets / `tcp-listener`, `pipe-transport`
- `transport-abcl.lisp` — ABCL Java NIO `tcp-transport` / Unix domain sockets / `tcp-listener` / DNS backend (`:if-feature :abcl`)
- `framing.lisp` — gRPC length-prefixed framing, compression headers, metadata & status mapping
- `http2.lisp` — RFC 7540 HTTP/2 framing, stream multiplexing, and flow control
- `resolver.lisp` — pluggable name resolver registry, subchannel connectivity states & jittered exponential backoff, `:pick-first` & `:round-robin` load balancing
- `interceptors.lisp` — client & server interceptor chains, per-RPC `CallCredentials`, and gRFC A6 retry policy
- `client.lisp` — `channel`, `call`, `async-call`, `grpc-call`, streaming client operations
- `server.lisp` — `grpc-server`, acceptor loop, `dispatch-requests`, `run-grpc-server`, generic server-credentials hooks
- `protobuf-integration.lisp` — `cl-protobufs` RPC stub integration
- `health.lisp` — standard `grpc.health.v1.Health` service (`Check`, `Watch`, `List`)
- `reflection.lisp` — standard `grpc.reflection.v1` / `v1alpha` Server Reflection service
- `tls.lisp` — optional OpenSSL/CFFI TLS 1.2+ / ALPN `h2` backend (`:grpc/pure-lisp-tls`, SBCL/CCL)
- `tls-abcl.lisp` — optional JVM `SSLEngine` TLS 1.2+/1.3 / ALPN `h2` backend (`:grpc/pure-lisp-tls`, ABCL, zero CFFI deps)


## Test Suite (`tests/`)

- `hpack-test` — RFC 7541 Appendix C.1/C.2/C.4 vectors, all-256-byte Huffman codec, EOS/padding rejection, dynamic table eviction & resize
- `http2-test` — UTF-8, Base64, percent-encoding, timeouts, incremental gRPC framing, `PING`, `HEADERS`+`CONTINUATION`, flow control and receive-side backpressure, invalid preface, `RST_STREAM`/`HTTP` status mapping, status after response headers, `PADDED`/`PRIORITY` frames, `GOAWAY` reconnect with calls in flight, oversized header lists, `SETTINGS_HEADER_TABLE_SIZE=0`, `WINDOW_UPDATE` overflow, mid-stream disconnect, size limits & compression errors, pure-Lisp `gzip` codec + end-to-end gRPC gzip + zip-bomb protection, and Unix domain socket gRPC
- `resolver-test` — pluggable target resolver registry, `dns:///` dual-stack resolution, multi-endpoint `ipv4:`/`ipv6:`, subchannel connectivity state machine, jittered backoff, and `:pick-first` / `:round-robin` load balancing
- `tls-hook-test` — pluggable TLS transport and server-credentials hooks (`*ssl-transport-factory*`, `*ssl-server-credentials-factory*`, `server-credentials-authorize-call`) with zero CFFI deps
- `tls-test` — end-to-end OpenSSL TLS 1.2+ / ALPN `h2`, hostname/IP SAN verification, mTLS client auth, and peer authorization (`:grpc/pure-lisp-tls-tests`)
- `unit-test` — `thread-pool` concurrency/drain/shutdown, `resolve-server-thread-pool`, `parse-host-port`, all 17 status codes, `get-qualified-method-name`, `:timeout nil`, and `proto-call-error` misuse guards
- `ecosystem-test` — client & server unary/streaming interceptors, per-RPC `CallCredentials` & bearer tokens, gRFC A6 retry policy (`grpc-previous-rpc-attempts`, `grpc-retry-pushback-ms`, deadline respect), `google.rpc.Status` rich error details (`grpc-status-details-bin`), `grpc.health.v1.Health` (`Check`/`List`/`Watch` condvar updates), and `grpc.reflection.v1`/`v1alpha` Server Reflection
- `integration-test` — pure-Lisp TCP client↔server across all 4 RPC modes, ASCII/`-bin` metadata, NUL bytes, 150 KiB flow control, Unicode aborts, `UNIMPLEMENTED`, and 12 concurrent multiplexed async calls
- `cl-protobuf-integration-test` — generated `cl-protobufs` stubs across all 4 RPC modes (one-shot & incremental, with and without `stream-close`), NUL bytes across all modes, `DEADLINE_EXCEEDED`, handler crash recovery, custom server initial/trailing metadata, `:num-acceptors 10`, and concurrent/chained async calls
- `core-interop-test` — standalone same-image coexistence and bidirectional wire interop between pure-Lisp `#:cl-grpc` and C-core `#:grpc` (requires both `:grpc` and `:grpc/pure-lisp`)
- `benchmark` — standalone benchmark comparing `#:cl-grpc` with C-core `#:grpc` in one image over loopback TCP

