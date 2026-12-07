;;;; sfdnsres.lisp - sfdnsres: the resolver behind the SDK's getaddrinfo and gethostbyname, on the network state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/dns.c ([SCARLETNX]), a port of Eden's
;;;; src/core/hle/service/sockets/sfdnsres.cpp:
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project, GPL-3.0-or-later
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project, GPL-2.0-or-later
;;;;
;;;; The interface is dns.swipc's (a copy of ScarletNX's, here;
;;;; src/sys/horizon/ipc/gen/ifaces.lisp).
;;;;
;;;;   * The names: the network state's (src/lib/netdns.lisp). A number and
;;;;     `localhost' on each mode, another name from the host's resolver on
;;;;     `--net host', EAI_AGAIN on the other modes and for a blocked domain.
;;;;     IPv4 alone, as the console.
;;;;   * The hostent and the addrinfo list that the request's buffer gets are
;;;;     libnx's resolver.c layout, which Eden checked on the console: fields
;;;;     big-endian, but the address and the port, which the console passes
;;;;     through htonl once more. A field that does not fit is left out, and
;;;;     the size is the buffer's.
;;;;   * getaddrinfo's list: one entry for each address with the hints' socket
;;;;     type (its protocol, or TCP for a stream and UDP for a datagram). With
;;;;     no type, a stream entry for each address, then a datagram entry for
;;;;     each (UDP last, as ScarletNX orders them for cURL's DNS cache). The
;;;;     first entry has the name asked for as its canonical name when the
;;;;     hints ask for one.
;;;;   * A service is a port number. A service name ("http") is EAI_SERVICE,
;;;;     said once: the kit has no services database.
;;;;   * The errors: netdb's error is 0 for success and EAI_SERVICE, 2
;;;;     (TRY_AGAIN) for EAI_AGAIN, 1 (HOST_NOT_FOUND) for another; bsd's errno
;;;;     is EINVAL for EAI_SERVICE (Eden's mappings).
;;;;
;;;; Not ported: the Tracy zones and plots, the log of each name.

(in-package :sys.horizon.service)

(defconstant dns-addrinfo-magic #xBEEFCAFE)
(defconstant dns-netdb-host-not-found 1)
(defconstant dns-netdb-try-again 2)

(declaim (type (unsigned-byte 64) *dns-ea* *dns-cap* *dns-n*))
(defparameter *dns-ea* 0)    ; the reply's buffer, its size, and the bytes put so far
(defparameter *dns-cap* 0)
(defparameter *dns-n* 0)

;; the texts of netdb's errors (0 to 4), then of getaddrinfo's (0 to 14: bionic's, Eden's sockets_translate.cpp,
;; ScarletNX's abi/gai.inc), then the two unknown ones
(defconstant dns-text-gai 5)
(defconstant dns-text-unknown 20)
(define-net-bytes *dns-text*
  "Resolver Error 0 (no error)" "Unknown host" "Host name lookup failure" "Unknown server error"
  "No address associated with name"
  "Success" "Address family for hostname not supported" "Temporary failure in name resolution"
  "Invalid value for ai_flags" "Non-recoverable failure in name resolution" "ai_family not supported"
  "Memory allocation failure" "No address associated with hostname"
  "hostname nor servname provided, or not known" "servname not supported for ai_socktype"
  "ai_socktype not supported" "System error returned in errno" "Invalid value for hints"
  "Resolved protocol is unknown" "Argument buffer overflow"
  "Unknown resolver error" "Unknown error")

(defun dns-start (ea cap)
  (declare (type (unsigned-byte 64) ea cap))
  (setq *dns-ea* ea *dns-cap* (if (= ea 0) 0 cap) *dns-n* 0)
  nil)

(defun dns-put (n v)
  "the N bytes of V, big-endian, when they all fit"
  (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) v))
  (when (<= (+ *dns-n* n) *dns-cap*)
    (dotimes (i n) (ww8 (+ *dns-ea* *dns-n* i) (ldb (byte 8 (* 8 (- n 1 i))) v))))
  (setq *dns-n* (+ *dns-n* n))
  nil)

(defun dns-put-le (n v)
  "the N bytes of V, little-endian: a big-endian field passed through htonl once more"
  (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) v))
  (when (<= (+ *dns-n* n) *dns-cap*)
    (dotimes (i n) (ww8 (+ *dns-ea* *dns-n* i) (ldb (byte 8 (* 8 i)) v))))
  (setq *dns-n* (+ *dns-n* n))
  nil)

(defun dns-put-name ()
  "the name of the network state and its end"
  (when (<= (+ *dns-n* *net-name-len* 1) *dns-cap*)
    (dotimes (i *net-name-len*) (ww8 (+ *dns-ea* *dns-n* i) (aref *net-name* i)))
    (ww8 (+ *dns-ea* *dns-n* *net-name-len*) 0))
  (setq *dns-n* (+ *dns-n* *net-name-len* 1))
  nil)

(defun dns-size ()
  (min *dns-n* *dns-cap*))

(defun dns-read-name (ea size)
  "the text of the buffer at EA (SIZE bytes, up to its end) as the network state's name -> its length"
  (declare (type (unsigned-byte 64) ea size))
  (setq *net-name-len* 0)
  (unless (= ea 0)
    (dotimes (i (min size (- +net-name-max+ 1)))
      (let ((c (wr8 (+ ea i))))
        (declare (type (unsigned-byte 8) c))
        (when (= c 0) (return))
        (setf (aref *net-name* i) c)
        (setq *net-name-len* (+ i 1)))))
  *net-name-len*)

(defun dns-port (ea size)
  "the service at EA (SIZE bytes) -> its port, #x10000 for none, #x10001 for a name"
  (declare (type (unsigned-byte 64) ea size))
  (let ((port 0) (n 0) (bad nil))
    (declare (type (unsigned-byte 32) port n))
    (unless (= ea 0)
      (dotimes (i (min size 64))
        (let ((c (wr8 (+ ea i))))
          (declare (type (unsigned-byte 8) c))
          (when (= c 0) (return))
          (if (and (>= c 48) (<= c 57))
              (setq port (min #x10000 (+ (* port 10) (- c 48))))
              (setq bad t))
          (setq n (+ n 1)))))
    (cond ((= n 0) #x10000)
          ((or bad (> port #xFFFF)) #x10001)
          (t port))))

(defun dns-be32 (ea)
  "the big-endian u32 at EA"
  (declare (type (unsigned-byte 64) ea))
  (logior (ash (wr8 ea) 24) (ash (wr8 (+ ea 1)) 16) (ash (wr8 (+ ea 2)) 8) (wr8 (+ ea 3))))

(defun dns-netdb (gai)
  (declare (type (unsigned-byte 32) gai))
  (cond ((or (= gai 0) (= gai +eai-service+)) 0)
        ((= gai +eai-again+) dns-netdb-try-again)
        (t dns-netdb-host-not-found)))

(defun dns-errno (gai)
  (declare (type (unsigned-byte 32) gai))
  (if (= gai +eai-service+) 22 0))

(defun dns-host-by-name (name name-size hostent hostent-size)
  "GetHostByNameRequest's hostent in its buffer -> the getaddrinfo error; the size in *DNS-N*"
  (declare (type (unsigned-byte 64) name name-size hostent hostent-size))
  (dns-read-name name name-size)
  (dns-start hostent hostent-size)
  (let ((gai (net-resolve 0 0)))
    (declare (type (unsigned-byte 32) gai))
    (when (= gai 0)
      (dns-put-name)                       ; h_name: the name asked for
      (dns-put 4 0)                        ; no aliases
      (dns-put 2 2)                        ; h_addrtype AF_INET
      (dns-put 2 4)                        ; h_length
      (dns-put 4 *net-naddr*)
      (dotimes (k *net-naddr*) (dns-put-le 4 (aref *net-addrs* k))))
    (when (/= gai 0) (setq *dns-n* 0))
    gai))

(defun dns-entry (socktype protocol port head flags)
  "one addrinfo entry of each address (HEAD 1: the list's first, which may have the canonical name)"
  (declare (type (unsigned-byte 32) socktype protocol port head flags))
  (dotimes (k *net-naddr*)
    (dns-put 4 dns-addrinfo-magic)
    (dns-put 4 0)                          ; ai_flags
    (dns-put 4 2)                          ; AF_INET
    (dns-put 4 socktype)
    (dns-put 4 protocol)
    (dns-put 4 16)                         ; ai_addrlen
    (dns-put 2 2)                          ; sin_family
    (dns-put-le 2 port)
    (dns-put-le 4 (aref *net-addrs* k))
    (dns-put 8 0)
    (if (and (= k 0) (= head 1) (logbitp 1 flags)) (dns-put-name) (dns-put 1 0)))
  nil)

(defun dns-addr-info (host host-size service service-size hints hints-size response response-size)
  "GetAddrInfoRequest's list in its buffer -> the getaddrinfo error; the size in *DNS-N*"
  (declare (type (unsigned-byte 64) host host-size service service-size hints hints-size response response-size))
  (let ((flags 0) (socktype 0) (protocol 0) (port (dns-port service service-size)))
    (declare (type (unsigned-byte 32) flags socktype protocol port))
    (when (and (/= hints 0) (>= hints-size 24)
               (= (dns-be32 hints) dns-addrinfo-magic))
      (setq flags (dns-be32 (+ hints 4)) socktype (dns-be32 (+ hints 12)) protocol (dns-be32 (+ hints 16))))
    (dns-read-name host host-size)
    (dns-start response response-size)
    (if (= port #x10001)
        (progn (when (ipc-say-once #x444E0001)
                 (ipc-say 1 "sfdnsres: a service name: EAI_SERVICE (the kit has no services database)"))
               (setq *dns-n* 0)
               +eai-service+)
        (let ((gai (net-resolve flags (if (= port #x10000) 0 1))) (p (if (= port #x10000) 0 port)))
          (declare (type (unsigned-byte 32) gai p))
          (if (/= gai 0)
              (progn (setq *dns-n* 0) gai)
              (progn
                (if (= socktype 0)
                    (progn (dns-entry 1 6 p 1 flags)
                           (dns-entry 2 17 p 0 flags))
                    (dns-entry socktype (if (/= protocol 0) protocol (case socktype (1 6) (2 17) (t 0))) p 1 flags))
                (dns-put 4 0)                ; the list's end
                0))))))

(defun dns-host-by-addr (addr addr-size hostent hostent-size)
  "GetHostByAddrRequest's hostent (the name of an in_addr) in its buffer -> netdb's error; the size in *DNS-N*"
  (declare (type (unsigned-byte 64) addr addr-size hostent hostent-size))
  (dns-start hostent hostent-size)
  (if (or (= addr 0) (< addr-size 4))
      dns-netdb-host-not-found
      (let ((a4 (dns-be32 addr)))
        (declare (type (unsigned-byte 32) a4))
        (if (/= (net-rname a4) 0)
            dns-netdb-host-not-found
            (progn (dns-put-name)
                   (dns-put 4 0)
                   (dns-put 2 2)
                   (dns-put 2 4)
                   (dns-put 4 1)
                   (dns-put-le 4 a4)
                   0)))))

(defun dns-text (k text text-size)
  "text K of *DNS-TEXT* into the buffer, cut to it"
  (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) text text-size))
  (let ((start 0))
    (declare (type (unsigned-byte 32) start))
    (dotimes (i k)
      (loop (if (= (aref *dns-text* start) 0) (return) (setq start (+ start 1))))
      (setq start (+ start 1)))
    (when (and (/= text 0) (> text-size 0))
      (let ((n 0))
        (declare (type (unsigned-byte 64) n))
        (loop (when (or (= (aref *dns-text* (+ start n)) 0) (>= (+ n 1) text-size)) (return))
              (ww8 (+ text n) (aref *dns-text* (+ start n)))
              (setq n (+ n 1)))
        (ww8 (+ text n) 0))))
  rc-ok)

(defservice dns "nn::socket::resolver::IResolver"
  (get-host-by-name-request
   (let ((gai (dns-host-by-name name name-size hostent hostent-size)))
     (declare (type (unsigned-byte 32) gai))
     (setq size (dns-size) netdb-error (dns-netdb gai) bsd-errno (dns-errno gai))
     rc-ok))
  (get-host-by-name-request-with-options
   (let ((gai (dns-host-by-name name name-size hostent hostent-size)))
     (declare (type (unsigned-byte 32) gai))
     (setq size (dns-size) netdb-error (dns-netdb gai) bsd-errno (dns-errno gai))
     rc-ok))
  (get-host-by-addr-request
   (progn (setq netdb-error (dns-host-by-addr addr addr-size hostent hostent-size) size (dns-size)) rc-ok))
  (get-host-by-addr-request-with-options
   (progn (setq netdb-error (dns-host-by-addr addr addr-size hostent hostent-size) size (dns-size)) rc-ok))
  (get-host-string-error-request
   (dns-text (if (and (>= error 0) (<= error 4)) error dns-text-unknown) text text-size))
  (get-gai-string-error-request
   (dns-text (if (and (>= error 0) (<= error 14)) (+ dns-text-gai error) (+ dns-text-unknown 1)) text text-size))
  (get-addr-info-request
   (let ((gai (dns-addr-info host host-size service service-size hints hints-size response response-size)))
     (declare (type (unsigned-byte 32) gai))
     (setq size (dns-size) gai-error gai bsd-errno (dns-errno gai))
     rc-ok))
  (get-addr-info-request-with-options
   (let ((gai (dns-addr-info host host-size service service-size hints hints-size response response-size)))
     (declare (type (unsigned-byte 32) gai))
     (setq size (dns-size) gai-error gai bsd-errno (dns-errno gai) netdb-error (dns-netdb gai))
     rc-ok))
  ;; requests finish before a cancel could come
  (get-cancel-handle-request (setq cancel-handle 1) rc-ok))
