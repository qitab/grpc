;;; Copyright 2026 Google LLC
;;;
;;; Use of this source code is governed by an MIT-style
;;; license that can be found in the LICENSE file or at
;;; https://opensource.org/licenses/MIT.

;;;; Pure-Lisp gRPC Server Reflection (grpc.reflection.v1 and v1alpha)
;;;; backed by cl-protobufs runtime descriptors (zero extra proto dependencies).

(in-package #:cl-grpc)

;;; Pure-Lisp FileDescriptorProto Encoder (google.protobuf.FileDescriptorProto)

(defun %ensure-leading-dot (name)
  "Ensures protobuf type reference NAME starts with '.' when non-empty."
  (cond
    ((or (null name) (zerop (length name))) "")
    ((char= (char name 0) #\.) name)
    (t (concatenate 'string "." name))))

(defun %strip-leading-dot (name)
  "Strips a leading '.' from symbol NAME if present."
  (if (and name (plusp (length name)) (char= (char name 0) #\.))
      (subseq name 1)
      (or name "")))

(defun %proto-label-to-int (label)
  "Maps a cl-protobufs field label keyword to FieldDescriptorProto.Label."
  (case label
    (:optional 1)
    (:required 2)
    (:repeated 3)
    (otherwise 1)))

(defun %proto-field-type-to-int (field)
  "Maps a cl-protobufs field-descriptor to FieldDescriptorProto.Type."
  (let ((kind (proto:proto-kind field))
        (ftype (proto:proto-type field)))
    (case kind
      (:message 11)
      (:group 10)
      (:enum 14)
      (:map 11)
      (otherwise
       (case ftype
         (double-float 1)
         ((float single-float) 2)
         (proto:int64 3)
         (proto:uint64 4)
         (proto:int32 5)
         (proto:fixed64 6)
         (proto:fixed32 7)
         (boolean 8)
         (string 9)
         (proto:byte-vector 12)
         (proto:uint32 13)
         (proto:sfixed32 15)
         (proto:sfixed64 16)
         (proto:sint32 17)
         (proto:sint64 18)
         (otherwise 9))))))

(defun %proto-field-type-name (field)
  "Returns the fully qualified type_name (with leading '.') for a message,
group, or enum field-descriptor, or NIL for scalar fields."
  (let ((kind (proto:proto-kind field))
        (ftype (proto:proto-type field)))
    (case kind
      ((:message :group)
       (let ((md (and (symbolp ftype) (proto:find-message-descriptor ftype))))
         (when md
           (%ensure-leading-dot
            (if (plusp (length (proto:proto-qualified-name md)))
                (proto:proto-qualified-name md)
                (proto:proto-name md))))))
      (:enum
       (let ((ed (and (symbolp ftype) (proto:find-enum-descriptor ftype))))
         (when ed
           (%ensure-leading-dot
            (if (plusp (length (proto:proto-qualified-name ed)))
                (proto:proto-qualified-name ed)
                (proto:enum-descriptor-name ed))))))
      (otherwise nil))))

(defun %encode-field-descriptor-proto (field &key oneof-index)
  "Encodes a cl-protobufs field-descriptor as a FieldDescriptorProto."
  (let ((buf (make-growable-octet-vector 48))
        (name (proto:proto-name field))
        (num (proto:proto-index field))
        (label (%proto-label-to-int (proto:proto-label field)))
        (ftype (%proto-field-type-to-int field))
        (type-name (%proto-field-type-name field))
        (json-name (proto-impl::proto-json-name field)))
    (when (and name (plusp (length name)))
      (%wire-write-string-field buf 1 name))
    (when (and num (plusp num))
      (%wire-write-varint-field buf 3 num))
    (%wire-write-varint-field buf 4 label)
    (%wire-write-varint-field buf 5 ftype)
    (when (and type-name (plusp (length type-name)))
      (%wire-write-string-field buf 6 type-name))
    (when oneof-index
      (%wire-write-varint-field buf 9 oneof-index))
    (when (and json-name (plusp (length json-name)))
      (%wire-write-string-field buf 10 json-name))
    (growable-to-octet-vector buf)))

(defun %encode-oneof-descriptor-proto (oneof)
  "Encodes a cl-protobufs oneof-descriptor as an OneofDescriptorProto."
  (let* ((buf (make-growable-octet-vector 24))
         (ext-name (proto-impl::oneof-descriptor-external-name oneof))
         (name (when ext-name
                 (substitute #\_ #\- (string-downcase (symbol-name ext-name))))))
    (when (and name (plusp (length name)))
      (%wire-write-string-field buf 1 name))
    (growable-to-octet-vector buf)))

(defun %encode-message-descriptor-proto (msg-desc)
  "Encodes a cl-protobufs message-descriptor as a DescriptorProto."
  (let ((buf (make-growable-octet-vector 96))
        (name (proto:proto-name msg-desc)))
    (when (and name (plusp (length name)))
      (%wire-write-string-field buf 1 name))
    (dolist (field (proto:proto-fields msg-desc))
      (%wire-write-bytes-field buf 2 (%encode-field-descriptor-proto field)))
    (let ((oneof-idx 0))
      (dolist (oneof (proto:proto-oneofs msg-desc))
        (let ((fields-vec (proto:oneof-descriptor-fields oneof)))
          (when fields-vec
            (dotimes (i (length fields-vec))
              (%wire-write-bytes-field
               buf 2 (%encode-field-descriptor-proto
                      (aref fields-vec i) :oneof-index oneof-idx)))))
        (%wire-write-bytes-field buf 8 (%encode-oneof-descriptor-proto oneof))
        (incf oneof-idx)))
    (growable-to-octet-vector buf)))

(defun %encode-enum-descriptor-proto (enum-desc)
  "Encodes a cl-protobufs enum-descriptor as an EnumDescriptorProto."
  (let ((buf (make-growable-octet-vector 48))
        (name (proto:enum-descriptor-name enum-desc)))
    (when (and name (plusp (length name)))
      (%wire-write-string-field buf 1 name))
    (dolist (ev (proto:enum-descriptor-values enum-desc))
      (let* ((vbuf (make-growable-octet-vector 24))
             (vname (or (proto:enum-value-descriptor-json-name ev)
                        (substitute #\_ #\-
                                    (string-upcase
                                     (symbol-name (proto:enum-value-descriptor-name ev))))))
             (vnum (proto:enum-value-descriptor-value ev)))
        (when (and vname (plusp (length vname)))
          (%wire-write-string-field vbuf 1 vname))
        (%wire-write-varint-field vbuf 2 vnum)
        (%wire-write-bytes-field buf 2 (growable-to-octet-vector vbuf))))
    (growable-to-octet-vector buf)))

(defun %encode-method-descriptor-proto (method-desc)
  "Encodes a cl-protobufs method-descriptor as a MethodDescriptorProto."
  (let ((buf (make-growable-octet-vector 64))
        (name (proto:proto-name method-desc))
        (in-name (%ensure-leading-dot (proto:proto-input-name method-desc)))
        (out-name (%ensure-leading-dot (proto:proto-output-name method-desc))))
    (when (and name (plusp (length name)))
      (%wire-write-string-field buf 1 name))
    (when (plusp (length in-name))
      (%wire-write-string-field buf 2 in-name))
    (when (plusp (length out-name))
      (%wire-write-string-field buf 3 out-name))
    (%wire-write-bool-field buf 5 (proto:proto-input-streaming-p method-desc))
    (%wire-write-bool-field buf 6 (proto:proto-output-streaming-p method-desc))
    (growable-to-octet-vector buf)))

(defun %encode-service-descriptor-proto (svc-desc)
  "Encodes a cl-protobufs service-descriptor as a ServiceDescriptorProto."
  (let ((buf (make-growable-octet-vector 96))
        (name (proto:proto-name svc-desc)))
    (when (and name (plusp (length name)))
      (%wire-write-string-field buf 1 name))
    (dolist (m (proto:proto-methods svc-desc))
      (%wire-write-bytes-field buf 2 (%encode-method-descriptor-proto m)))
    (growable-to-octet-vector buf)))

(defun %service-qualified-name (svc-desc)
  "Returns the full protobuf service name (e.g. \"pkg.Service\") for SVC-DESC."
  (let ((qname (proto:proto-qualified-name svc-desc)))
    (if (and qname (plusp (length qname)))
        qname
        (or (proto:proto-name svc-desc) ""))))

(defun %package-from-qualified-name (qname)
  (let ((dot (position #\. qname :from-end t)))
    (if (and dot (plusp dot))
        (subseq qname 0 dot)
        "")))

(defun %find-file-descriptor-for-service (svc-desc)
  "Attempts to locate the cl-protobufs file-descriptor containing SVC-DESC."
  (let ((src (proto:proto-source-location svc-desc)))
    (when src
      (let ((found (proto:find-file-descriptor src)))
        (when found
          (return-from %find-file-descriptor-for-service found)))))
  (let ((svc-class (proto:proto-class svc-desc))
        (pkg (%package-from-qualified-name (%service-qualified-name svc-desc)))
        (pkg-fallback nil))
    (maphash (lambda (k fdesc)
               (declare (ignore k))
               (when (typep fdesc 'proto:file-descriptor)
                 (when (and svc-class
                            (member svc-class (proto-impl::proto-exported-symbols fdesc)
                                    :test #'eq))
                   (return-from %find-file-descriptor-for-service fdesc))
                 (when (and (null pkg-fallback)
                            (plusp (length pkg))
                            (string= pkg (or (proto:proto-package-name fdesc) "")))
                   (setf pkg-fallback fdesc))))
             proto-impl::*file-descriptors*)
    pkg-fallback))

(defun %collect-reachable-descriptors-for-services (svc-descs file-desc)
  "Collects all message-descriptors and enum-descriptors referenced by SVC-DESCS
and FILE-DESC. Returns (VALUES messages enums)."
  (let ((visited-msgs (make-hash-table :test #'eq))
        (visited-enums (make-hash-table :test #'eq))
        (msgs nil)
        (enums nil))
    (labels ((visit-enum (sym)
               (when (and sym (symbolp sym) (not (gethash sym visited-enums)))
                 (let ((ed (proto:find-enum-descriptor sym)))
                   (when ed
                     (setf (gethash sym visited-enums) t)
                     (push ed enums)))))
             (visit-field (fd)
               (let ((kind (proto:proto-kind fd))
                     (ftype (proto:proto-type fd)))
                 (case kind
                   ((:message :group) (visit-message ftype))
                   (:enum (visit-enum ftype))
                   (:map
                    (let ((mapd (proto:find-map-descriptor (proto:proto-class fd))))
                      (when mapd
                        (case (proto:proto-value-kind mapd)
                          (:message (visit-message (proto:proto-value-type mapd)))
                          (:enum (visit-enum (proto:proto-value-type mapd))))))))))
             (visit-message (sym)
               (when (and sym (symbolp sym) (not (gethash sym visited-msgs)))
                 (let ((md (proto:find-message-descriptor sym)))
                   (when md
                     (setf (gethash sym visited-msgs) t)
                     (push md msgs)
                     (dolist (fd (proto:proto-fields md))
                       (visit-field fd))
                     (dolist (oneof (proto:proto-oneofs md))
                       (let ((fvec (proto:oneof-descriptor-fields oneof)))
                         (when fvec
                           (dotimes (i (length fvec))
                             (visit-field (aref fvec i)))))))))))
      (dolist (svc-desc svc-descs)
        (dolist (m (proto:proto-methods svc-desc))
          (visit-message (proto:proto-input-type m))
          (visit-message (proto:proto-output-type m))))
      (when file-desc
        (dolist (sym (proto-impl::proto-exported-symbols file-desc))
          (visit-message sym)
          (visit-enum sym))))
    (values (nreverse msgs) (nreverse enums))))

(defun %service-filename (svc-desc file-desc)
  "Determines the canonical .proto filename for SVC-DESC."
  (let ((qname (%service-qualified-name svc-desc))
        (src-loc (proto:proto-source-location svc-desc)))
    (cond
      (src-loc (namestring src-loc))
      ((and file-desc (proto:proto-name file-desc)
            (plusp (length (proto:proto-name file-desc))))
       (let ((fname (proto:proto-name file-desc)))
         (if (and (>= (length fname) 6)
                  (string-equal ".proto" fname :start2 (- (length fname) 6)))
             fname
             (concatenate 'string fname ".proto"))))
      (t (concatenate 'string (substitute #\/ #\. qname) ".proto")))))

(defun %build-file-descriptor-proto-for-services (filename svc-descs file-desc)
  "Constructs (VALUES bytes symbols) for a FileDescriptorProto named FILENAME
containing all services in SVC-DESCS and their reachable messages/enums."
  (let* ((first-qname (if svc-descs (%service-qualified-name (first svc-descs)) ""))
         (pkg (or (and file-desc (proto:proto-package-name file-desc))
                  (%package-from-qualified-name first-qname)))
         (syntax (if file-desc
                     (case (proto-impl::proto-syntax file-desc)
                       (:proto3 "proto3")
                       (:proto2 "proto2")
                       (otherwise "proto3"))
                     "proto3"))
         (buf (make-growable-octet-vector 256))
         (symbols nil))
    (multiple-value-bind (msgs enums)
        (%collect-reachable-descriptors-for-services svc-descs file-desc)
      (%wire-write-string-field buf 1 filename)
      (when (and pkg (plusp (length pkg)))
        (%wire-write-string-field buf 2 pkg))
      (when file-desc
        (dolist (dep (proto:proto-imports file-desc))
          (%wire-write-string-field buf 3 (if (pathnamep dep) (namestring dep) dep))))
      (dolist (md msgs)
        (%wire-write-bytes-field buf 4 (%encode-message-descriptor-proto md))
        (let ((mq (proto:proto-qualified-name md)))
          (when (plusp (length mq))
            (push mq symbols))))
      (dolist (ed enums)
        (%wire-write-bytes-field buf 5 (%encode-enum-descriptor-proto ed))
        (let ((eqname (proto:proto-qualified-name ed)))
          (when (plusp (length eqname))
            (push eqname symbols))))
      (dolist (svc-desc svc-descs)
        (%wire-write-bytes-field buf 6 (%encode-service-descriptor-proto svc-desc))
        (let ((qname (%service-qualified-name svc-desc)))
          (when (plusp (length qname))
            (push qname symbols))
          (dolist (m (proto:proto-methods svc-desc))
            (let ((mname (proto:proto-name m)))
              (when (and (plusp (length qname)) mname (plusp (length mname)))
                (push (concatenate 'string qname "." mname) symbols))))))
      (when (and syntax (plusp (length syntax)))
        (%wire-write-string-field buf 12 syntax))
      (values (growable-to-octet-vector buf) (nreverse symbols)))))

;;; ServerReflectionRequest / ServerReflectionResponse Wire Codec

(defun encode-reflection-request (&key host
                                       file-by-filename
                                       file-containing-symbol
                                       file-containing-extension
                                       all-extension-numbers-of-type
                                       list-services)
  "Encodes a grpc.reflection.v1.ServerReflectionRequest to an octet-vector.
Set one of FILE-BY-FILENAME (string), FILE-CONTAINING-SYMBOL (string),
FILE-CONTAINING-EXTENSION (cons (containing-type . extension-number)),
ALL-EXTENSION-NUMBERS-OF-TYPE (string), or LIST-SERVICES (string or T)."
  (let ((buf (make-growable-octet-vector 64)))
    (when (and host (plusp (length host)))
      (%wire-write-string-field buf 1 host))
    (cond
      (file-by-filename
       (%wire-write-string-field buf 3 file-by-filename))
      (file-containing-symbol
       (%wire-write-string-field buf 4 file-containing-symbol))
      (file-containing-extension
       (let ((ebuf (make-growable-octet-vector 32)))
         (%wire-write-string-field ebuf 1 (car file-containing-extension))
         (%wire-write-varint-field ebuf 2 (cdr file-containing-extension))
         (%wire-write-bytes-field buf 5 (growable-to-octet-vector ebuf))))
      (all-extension-numbers-of-type
       (%wire-write-string-field buf 6 all-extension-numbers-of-type))
      (list-services
       (%wire-write-string-field buf 7 (if (stringp list-services) list-services ""))))
    (growable-to-octet-vector buf)))

(defun %decode-reflection-request (octets)
  "Decodes a grpc.reflection.v1.ServerReflectionRequest into a plist."
  (let ((host "")
        (req-type nil)
        (req-value nil))
    (dolist (f (%wire-parse-fields octets))
      (let ((fnum (first f))
            (wtype (second f))
            (val (third f)))
        (cond
          ((and (= fnum 1) (= wtype 2))
           (setf host (utf8-to-string val)))
          ((and (= fnum 3) (= wtype 2))
           (setf req-type :file-by-filename
                 req-value (utf8-to-string val)))
          ((and (= fnum 4) (= wtype 2))
           (setf req-type :file-containing-symbol
                 req-value (utf8-to-string val)))
          ((and (= fnum 5) (= wtype 2))
           (let ((ctype "")
                 (ext-num 0))
             (dolist (ef (%wire-parse-fields val))
               (cond
                 ((and (= (first ef) 1) (= (second ef) 2))
                  (setf ctype (utf8-to-string (third ef))))
                 ((and (= (first ef) 2) (= (second ef) 0))
                  (setf ext-num (%wire-varint-to-int32 (third ef))))))
             (setf req-type :file-containing-extension
                   req-value (cons ctype ext-num))))
          ((and (= fnum 6) (= wtype 2))
           (setf req-type :all-extension-numbers-of-type
                 req-value (utf8-to-string val)))
          ((and (= fnum 7) (= wtype 2))
           (setf req-type :list-services
                 req-value (utf8-to-string val))))))
    (list :host host :type req-type :value req-value)))

(defun %encode-reflection-response (host raw-request &key file-descriptor-protos
                                                          list-services
                                                          extension-numbers
                                                          error-code
                                                          error-message)
  "Encodes a grpc.reflection.v1.ServerReflectionResponse to an octet-vector."
  (let ((buf (make-growable-octet-vector 128)))
    (when (and host (plusp (length host)))
      (%wire-write-string-field buf 1 host))
    (when (and raw-request (plusp (length raw-request)))
      (%wire-write-bytes-field buf 2 raw-request))
    (cond
      (error-code
       (let ((ebuf (make-growable-octet-vector 48)))
         (%wire-write-varint-field ebuf 1 (status-code-to-integer error-code))
         (when (and error-message (plusp (length error-message)))
           (%wire-write-string-field ebuf 2 error-message))
         (%wire-write-bytes-field buf 7 (growable-to-octet-vector ebuf))))
      (file-descriptor-protos
       (let ((fbuf (make-growable-octet-vector 128)))
         (dolist (fdp file-descriptor-protos)
           (%wire-write-bytes-field fbuf 1 fdp))
         (%wire-write-bytes-field buf 4 (growable-to-octet-vector fbuf))))
      (extension-numbers
       (let ((xbuf (make-growable-octet-vector 32)))
         (when (and (car extension-numbers) (plusp (length (car extension-numbers))))
           (%wire-write-string-field xbuf 1 (car extension-numbers)))
         (dolist (n (cdr extension-numbers))
           (%wire-write-varint-field xbuf 2 n))
         (%wire-write-bytes-field buf 5 (growable-to-octet-vector xbuf))))
      (t
       ;; ListServiceResponse (even if empty)
       (let ((lbuf (make-growable-octet-vector 64)))
         (dolist (svc-name list-services)
           (let ((sbuf (make-growable-octet-vector 32)))
             (%wire-write-string-field sbuf 1 svc-name)
             (%wire-write-bytes-field lbuf 1 (growable-to-octet-vector sbuf))))
         (%wire-write-bytes-field buf 6 (growable-to-octet-vector lbuf)))))
    (growable-to-octet-vector buf)))

(defun decode-reflection-response (octets)
  "Decodes a grpc.reflection.v1.ServerReflectionResponse octet-vector into a
plist with :VALID-HOST, :TYPE (one of :FILE-DESCRIPTOR-RESPONSE,
:LIST-SERVICES-RESPONSE, :ALL-EXTENSION-NUMBERS-RESPONSE, :ERROR-RESPONSE),
and payload keys (:FILE-DESCRIPTOR-PROTOS, :SERVICES, :BASE-TYPE-NAME,
:EXTENSION-NUMBERS, :ERROR-CODE, :ERROR-MESSAGE)."
  (let ((valid-host "")
        (resp-type nil)
        (fdps nil)
        (services nil)
        (base-type-name nil)
        (ext-nums nil)
        (err-code nil)
        (err-msg nil))
    (dolist (f (%wire-parse-fields octets))
      (let ((fnum (first f))
            (wtype (second f))
            (val (third f)))
        (cond
          ((and (= fnum 1) (= wtype 2))
           (setf valid-host (utf8-to-string val)))
          ((and (= fnum 4) (= wtype 2))
           (setf resp-type :file-descriptor-response)
           (dolist (ff (%wire-parse-fields val))
             (when (and (= (first ff) 1) (= (second ff) 2))
               (push (third ff) fdps))))
          ((and (= fnum 5) (= wtype 2))
           (setf resp-type :all-extension-numbers-response)
           (dolist (xf (%wire-parse-fields val))
             (cond
               ((and (= (first xf) 1) (= (second xf) 2))
                (setf base-type-name (utf8-to-string (third xf))))
               ((and (= (first xf) 2) (= (second xf) 0))
                (push (%wire-varint-to-int32 (third xf)) ext-nums))
               ((and (= (first xf) 2) (= (second xf) 2))
                (dolist (v (%wire-read-packed-varints (third xf)))
                  (push (%wire-varint-to-int32 v) ext-nums))))))
          ((and (= fnum 6) (= wtype 2))
           (setf resp-type :list-services-response)
           (dolist (lf (%wire-parse-fields val))
             (when (and (= (first lf) 1) (= (second lf) 2))
               (dolist (sf (%wire-parse-fields (third lf)))
                 (when (and (= (first sf) 1) (= (second sf) 2))
                   (push (utf8-to-string (third sf)) services))))))
          ((and (= fnum 7) (= wtype 2))
           (setf resp-type :error-response)
           (dolist (ef (%wire-parse-fields val))
             (cond
               ((and (= (first ef) 1) (= (second ef) 0))
                (setf err-code (integer-to-status-code (%wire-varint-to-int32 (third ef)))))
               ((and (= (first ef) 2) (= (second ef) 2))
                (setf err-msg (utf8-to-string (third ef))))))))))
    (list :valid-host valid-host
          :type resp-type
          :file-descriptor-protos (nreverse fdps)
          :services (nreverse services)
          :base-type-name base-type-name
          :extension-numbers (nreverse ext-nums)
          :error-code err-code
          :error-message err-msg)))

;;; Reflection Service State & Registration

(defstruct (reflection-service (:constructor %make-reflection-service))
  "Thread-safe registry backing grpc.reflection.v1.ServerReflection."
  (lock (bordeaux-threads:make-lock "cl-grpc-reflection-lock"))
  ;; Set of full service name strings (key -> T)
  (services (make-hash-table :test #'equal) :type hash-table)
  ;; Map filename -> list of cl-protobufs service-descriptors sharing that file
  (file-services (make-hash-table :test #'equal) :type hash-table)
  ;; Map filename -> serialized FileDescriptorProto octet-vector
  (files-by-name (make-hash-table :test #'equal) :type hash-table)
  ;; Map basename -> serialized FileDescriptorProto octet-vector (fallback lookup)
  (files-by-basename (make-hash-table :test #'equal) :type hash-table)
  ;; Map qualified symbol name -> filename
  (symbol-to-file (make-hash-table :test #'equal) :type hash-table))

(defun %file-basename (filename)
  (let ((slash (position #\/ filename :from-end t)))
    (if slash (subseq filename (1+ slash)) filename)))

(defun reflection-register-service (reflection-service service)
  "Registers SERVICE on REFLECTION-SERVICE. SERVICE may be a cl-protobufs
SERVICE-DESCRIPTOR, a symbol naming a registered cl-protobufs service, or a
service full-name string (e.g. \"grpc.health.v1.Health\")."
  (declare (type reflection-service reflection-service))
  (cond
    ((stringp service)
     (bordeaux-threads:with-lock-held ((reflection-service-lock reflection-service))
       (setf (gethash service (reflection-service-services reflection-service)) t))
     service)
    (t
     (let ((svc-desc (if (typep service 'proto:service-descriptor)
                         service
                         (proto:find-service-descriptor service))))
       (unless svc-desc
         (error "Unknown cl-protobufs service descriptor: ~S" service))
       (let* ((qname (%service-qualified-name svc-desc))
              (file-desc (%find-file-descriptor-for-service svc-desc))
              (filename (%service-filename svc-desc file-desc)))
         (bordeaux-threads:with-lock-held ((reflection-service-lock reflection-service))
           (let* ((existing (gethash filename (reflection-service-file-services reflection-service)))
                  (all-svcs (if (find qname existing
                                      :key #'%service-qualified-name
                                      :test #'string=)
                                existing
                                (append existing (list svc-desc)))))
             (setf (gethash filename (reflection-service-file-services reflection-service))
                   all-svcs)
             (multiple-value-bind (fdp-bytes symbols)
                 (%build-file-descriptor-proto-for-services filename all-svcs file-desc)
               (setf (gethash qname (reflection-service-services reflection-service)) t)
               (setf (gethash filename (reflection-service-files-by-name reflection-service))
                     fdp-bytes)
               (setf (gethash (%file-basename filename)
                              (reflection-service-files-by-basename reflection-service))
                     fdp-bytes)
               (dolist (sym symbols)
                 (setf (gethash sym (reflection-service-symbol-to-file reflection-service))
                       filename)))))
         qname)))))

(defun make-reflection-service (&key (services nil)
                                     (include-reflection-service t))
  "Creates a REFLECTION-SERVICE.
When SERVICES is a list of cl-protobufs service symbols, SERVICE-DESCRIPTORs,
or service name strings, registers those services. Pass :SERVICES :ALL to
explicitly export all cl-protobufs services currently loaded in the image;
omitting :SERVICES registers no application services by default. When
INCLUDE-REFLECTION-SERVICE is true (default), also lists
grpc.reflection.v1.ServerReflection."
  (let ((refl (%make-reflection-service)))
    (when include-reflection-service
      (reflection-register-service refl "grpc.reflection.v1.ServerReflection"))
    (cond
      ((eq services :all)
       (maphash (lambda (sym svc-desc)
                  (declare (ignore sym))
                  (when (typep svc-desc 'proto:service-descriptor)
                    (reflection-register-service refl svc-desc)))
                proto-impl::*service-descriptors*))
      (t
       (dolist (svc services)
         (reflection-register-service refl svc))))
    refl))

;;; Reflection Bidi-Streaming Handler

(defun %handle-single-reflection-request (reflection-service raw-bytes)
  (let* ((req (handler-case (%decode-reflection-request raw-bytes)
                (error (e)
                  (return-from %handle-single-reflection-request
                    (%encode-reflection-response
                     "" raw-bytes
                     :error-code :grpc-status-invalid-argument
                     :error-message (format nil "Malformed ServerReflectionRequest: ~A" e))))))
         (host (getf req :host))
         (req-type (getf req :type))
         (req-val (getf req :value)))
    (case req-type
      (:list-services
       (let ((names nil))
         (bordeaux-threads:with-lock-held ((reflection-service-lock reflection-service))
           (maphash (lambda (k v)
                      (declare (ignore v))
                      (push k names))
                    (reflection-service-services reflection-service)))
         (%encode-reflection-response host raw-bytes
                                      :list-services (sort names #'string<))))
      (:file-by-filename
       (let ((fdp (bordeaux-threads:with-lock-held
                      ((reflection-service-lock reflection-service))
                    (or (gethash req-val (reflection-service-files-by-name reflection-service))
                        (gethash (%file-basename req-val)
                                 (reflection-service-files-by-basename reflection-service))))))
         (if fdp
             (%encode-reflection-response host raw-bytes
                                          :file-descriptor-protos (list fdp))
             (%encode-reflection-response host raw-bytes
                                          :error-code :grpc-status-not-found
                                          :error-message (format nil "File not found: ~A" req-val)))))
      (:file-containing-symbol
       (let* ((sym (%strip-leading-dot req-val))
              (fdp (bordeaux-threads:with-lock-held
                       ((reflection-service-lock reflection-service))
                     (let ((fname (gethash sym (reflection-service-symbol-to-file
                                                reflection-service))))
                       (when fname
                         (gethash fname (reflection-service-files-by-name
                                         reflection-service)))))))
         (if fdp
             (%encode-reflection-response host raw-bytes
                                          :file-descriptor-protos (list fdp))
             (%encode-reflection-response host raw-bytes
                                          :error-code :grpc-status-not-found
                                          :error-message (format nil "Symbol not found: ~A" req-val)))))
      (:all-extension-numbers-of-type
       (let* ((sym (%strip-leading-dot req-val))
              (registered-p (bordeaux-threads:with-lock-held
                                ((reflection-service-lock reflection-service))
                              (not (null (gethash sym (reflection-service-symbol-to-file
                                                       reflection-service))))))
              (msg-sym (when registered-p
                         (proto-impl::find-message-by-qualified-name sym)))
              (md (when msg-sym (proto:find-message-descriptor msg-sym))))
         (if md
             (let ((nums (mapcar #'proto:proto-index (proto-impl::proto-extended-fields md))))
               (%encode-reflection-response host raw-bytes
                                            :extension-numbers (cons sym nums)))
             (%encode-reflection-response host raw-bytes
                                          :error-code :grpc-status-not-found
                                          :error-message (format nil "Type not found: ~A" req-val)))))
      (:file-containing-extension
       (%encode-reflection-response host raw-bytes
                                    :error-code :grpc-status-unimplemented
                                    :error-message "file_containing_extension is not implemented"))
      (otherwise
       (%encode-reflection-response host raw-bytes
                                    :error-code :grpc-status-invalid-argument
                                    :error-message "Empty or unrecognized ServerReflectionRequest")))))

(defun %reflection-stream-handler (reflection-service call)
  (loop for raw = (receive-message call)
        while raw
        do (let* ((req-bytes (concatenate-byte-vectors raw))
                  (resp-bytes (%handle-single-reflection-request
                               reflection-service req-bytes)))
             (send-message call resp-bytes)))
  nil)

(defun reflection-service-methods (reflection-service)
  "Returns METHOD-DETAILS for grpc.reflection.v1.ServerReflection and
grpc.reflection.v1alpha.ServerReflection backed by REFLECTION-SERVICE."
  (declare (type reflection-service reflection-service))
  (let ((handler (lambda (call)
                   (%reflection-stream-handler reflection-service call))))
    (list
     (make-method-details
      :name "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo"
      :input-streaming-p t
      :output-streaming-p t
      :client-stream t
      :server-stream t
      :action handler)
     (make-method-details
      :name "/grpc.reflection.v1alpha.ServerReflection/ServerReflectionInfo"
      :input-streaming-p t
      :output-streaming-p t
      :client-stream t
      :server-stream t
      :action handler))))

;;; Convenience Client Helpers

(defun %reflection-method-path (version)
  (ecase version
    (:v1 "/grpc.reflection.v1.ServerReflection/ServerReflectionInfo")
    (:v1alpha "/grpc.reflection.v1alpha.ServerReflection/ServerReflectionInfo")))

(defun %reflection-round-trip (channel request-bytes &key context (version :v1))
  (let ((responses (grpc-call channel
                              (%reflection-method-path version)
                              (list request-bytes)
                              context t t)))
    (unless responses
      (error 'grpc-call-error
             :call-error :grpc-status-internal
             :status-message "Reflection server returned no response"))
    (decode-reflection-response (concatenate-byte-vectors (first responses)))))

(defun reflection-list-services (channel &key context (version :v1))
  "Queries Server Reflection on CHANNEL and returns the list of registered service names."
  (let ((resp (%reflection-round-trip
               channel
               (encode-reflection-request :list-services "")
               :context context
               :version version)))
    (when (eq (getf resp :type) :error-response)
      (error 'grpc-call-error
             :call-error (getf resp :error-code)
             :status-message (getf resp :error-message)))
    (getf resp :services)))

(defun reflection-file-containing-symbol (channel symbol &key context (version :v1))
  "Queries Server Reflection on CHANNEL for the FileDescriptorProto(s) declaring SYMBOL."
  (let ((resp (%reflection-round-trip
               channel
               (encode-reflection-request :file-containing-symbol symbol)
               :context context
               :version version)))
    (when (eq (getf resp :type) :error-response)
      (error 'grpc-call-error
             :call-error (getf resp :error-code)
             :status-message (getf resp :error-message)))
    (getf resp :file-descriptor-protos)))

(defun reflection-file-by-filename (channel filename &key context (version :v1))
  "Queries Server Reflection on CHANNEL for the FileDescriptorProto(s) matching FILENAME."
  (let ((resp (%reflection-round-trip
               channel
               (encode-reflection-request :file-by-filename filename)
               :context context
               :version version)))
    (when (eq (getf resp :type) :error-response)
      (error 'grpc-call-error
             :call-error (getf resp :error-code)
             :status-message (getf resp :error-message)))
    (getf resp :file-descriptor-protos)))
