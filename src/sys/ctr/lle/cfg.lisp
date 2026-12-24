;;;; src/sys/ctr/lle/cfg.lisp

(in-package :sys.ctr.lle)

;; --- Globals ---

(declaim (type u8 *cfg9-sysprot9* *cfg9-sysprot11* *cfg9-twlunitinfo*
                  *cfg11-wificnt* *cfg11-spi-cnt* *pdn-vram-cnt* *pdn-lcd-cnt*
                  *pdn-i2s-cnt* *pdn-camera-cnt* *pdn-dsp-cnt*))
(defparameter *cfg9-sysprot9* 0)
(defparameter *cfg9-sysprot11* 0)
(defparameter *cfg9-twlunitinfo* 0)
(defparameter *cfg11-wificnt* 0)
(defparameter *cfg11-spi-cnt* 0)
(defparameter *pdn-vram-cnt* 1)
(defparameter *pdn-lcd-cnt* 1)
(defparameter *pdn-i2s-cnt* 0)
(defparameter *pdn-camera-cnt* 0)
(defparameter *pdn-dsp-cnt* 0)

(declaim (type u16 *cfg9-cardpower* *cfg11-socinfo* *pdn-sleep-cnt* *pdn-fcram-cnt*))
(defparameter *cfg9-cardpower* 0)
(defparameter *cfg11-socinfo* 7)
(defparameter *pdn-sleep-cnt* 0)
(defparameter *pdn-fcram-cnt* 3)

(declaim (type u32 *cfg9-extmemcnt9* *cfg9-bootenv* *cfg9-unitinfo*
                   *cfg11-cdma-periph* *pdn-wake-enable* *pdn-wake-reason*
                   *cfg11-mp-clkcnt* *cfg11-mp-cnt* *cfg11-gpu-cnt*
                   *cfg11-br-ovl-cnt* *cfg11-br-ovl-val* *prng-state*))
(defparameter *cfg9-extmemcnt9* 0)
(defparameter *cfg9-bootenv* 0)
(defparameter *cfg9-unitinfo* 0)
(defparameter *cfg11-cdma-periph* 0)
(defparameter *pdn-wake-enable* 0)
(defparameter *pdn-wake-reason* 0)
(defparameter *cfg11-mp-clkcnt* 0)
(defparameter *cfg11-mp-cnt* 0)
(defparameter *cfg11-gpu-cnt* 0)
(defparameter *cfg11-br-ovl-cnt* 0)
(defparameter *cfg11-br-ovl-val* 0)
(defparameter *prng-state* #x12345678)

(declaim (type (simple-array u8 (4)) *cfg11-mp-bootcnt*))
(defparameter *cfg11-mp-bootcnt* (make-array 4 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u8 (8)) *cfg11-wram-code* *cfg11-wram-data*))
(defparameter *cfg11-wram-code* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *cfg11-wram-data* (make-array 8 :element-type 'u8 :initial-element 0))

;; --- Functions ---

(defun cfg-reset ()
  "Reset all CFG registers to defaults."
  (setf *cfg9-sysprot9* 0)
  (setf *cfg9-sysprot11* 0)
  (setf *cfg9-twlunitinfo* 0)
  (setf *cfg11-wificnt* 0)
  (setf *cfg11-spi-cnt* 0)
  (setf *pdn-vram-cnt* 1)
  (setf *pdn-lcd-cnt* 1)
  (setf *pdn-i2s-cnt* 0)
  (setf *pdn-camera-cnt* 0)
  (setf *pdn-dsp-cnt* 0)
  (setf *cfg9-cardpower* 0)
  (setf *cfg11-socinfo* 7)
  (setf *pdn-sleep-cnt* 0)
  (setf *pdn-fcram-cnt* 3)
  (setf *cfg9-extmemcnt9* 0)
  (setf *cfg9-bootenv* 0)
  (setf *cfg9-unitinfo* 0)
  (setf *cfg11-cdma-periph* 0)
  (setf *pdn-wake-enable* 0)
  (setf *pdn-wake-reason* 0)
  (setf *cfg11-mp-clkcnt* 0)
  (setf *cfg11-mp-cnt* 0)
  (setf *cfg11-gpu-cnt* 0)
  (setf *cfg11-br-ovl-cnt* 0)
  (setf *cfg11-br-ovl-val* 0)
  (setf *prng-state* #x12345678)
  ;; WRAM code banks: slot N = bank N
  (dotimes (i 8)
    (setf (aref *cfg11-wram-code* i) (logand i 7)))
  ;; WRAM data banks: slot N = bank N
  (dotimes (i 8)
    (setf (aref *cfg11-wram-data* i) (logand i 7)))
  ;; MP boot count (PDN_LGR_CPU_CNT<0-3>: cores 0..1 ready = #x30, cores 2..3 off = 0)
  (setf (aref *cfg11-mp-bootcnt* 0) #x30
        (aref *cfg11-mp-bootcnt* 1) #x30
        (aref *cfg11-mp-bootcnt* 2) 0
        (aref *cfg11-mp-bootcnt* 3) 0)
  nil)

(defun prng-next ()
  "Xorshift32 PRNG, returns u32."
  (let ((x *prng-state*))
    (declare (type u32 x))
    (setf x (logand (logxor x (ash x 13)) #xFFFFFFFF))
    (setf x (logand (logxor x (ash x -17)) #xFFFFFFFF))
    (setf x (logand (logxor x (ash x 5)) #xFFFFFFFF))
    (setf *prng-state* x)
    x))

(defun cfg11-wram-byte-read (idx)
  (declare (type u32 idx))
  (cond
    ((< idx 8) (aref *cfg11-wram-code* idx))
    ((< idx 16) (aref *cfg11-wram-data* (- idx 8)))
    (t 0)))

(defun cfg11-wram-byte-write (idx b)
  (declare (type u32 idx) (type u8 b))
  (cond
    ((< idx 8) (setf (aref *cfg11-wram-code* idx) b))
    ((< idx 16) (setf (aref *cfg11-wram-data* (- idx 8)) b)))
  nil)

;; The registers that a word, or less, at their own address reaches. Each CPU sees its own set (an offset is the
;; address). CFG-READ and CFG-WRITE keep by hand those that an access reaches by its width or byte by byte.
(defdevice cfg9 :size #x100000000)
(defdevreg cfg9 cardpower #x10000010 :place *cfg9-cardpower* :keep #xFFFF)
(defdevreg cfg9 extmemcnt9 #x10000200 :place *cfg9-extmemcnt9* :keep #xFF)
(defdevreg cfg9 bootenv #x10010000 :place *cfg9-bootenv*)
(defdevreg cfg9 unitinfo #x10010010 :place *cfg9-unitinfo*)
(defdevreg cfg9 twlunitinfo #x10010014 :place *cfg9-twlunitinfo* :keep #xFF)
;; each read draws the next number
(defdevreg cfg9 prng (#x10011000 :count 4 :stride 4) :access :ro :read (prng-next) :read-acts t)
(defdevreg cfg9 dsp-cnt #x10141230 :place *pdn-dsp-cnt* :keep #xFF)
(define-device-access cfg9 :read cfg9-register-read :write cfg9-register-write)

(defdevice cfg11 :size #x100000000)
(defdevreg cfg11 socinfo #x10000FFC :place *cfg11-socinfo* :keep #xFF)
(defdevreg cfg11 wificnt #x10140180 :place *cfg11-wificnt* :keep #xFF)
(defdevreg cfg11 spi-cnt #x101401C0 :place *cfg11-spi-cnt* :access :ro :read (logand *cfg11-spi-cnt* #x07)
  :write ((setq *cfg11-spi-cnt* (logand v #x07))))
(defdevreg cfg11 cdma-periph #x10140200 :place *cfg11-cdma-periph*)
(defdevreg cfg11 br-ovl-cnt #x10140420 :place *cfg11-br-ovl-cnt* :keep #xFF)
(defdevreg cfg11 br-ovl-val #x10140424 :place *cfg11-br-ovl-val*)
(defdevreg cfg11 socinfo-mirror #x10140FFC :place *cfg11-socinfo* :keep #xFF)
(defdevreg cfg11 sleep-cnt #x10141000 :place *pdn-sleep-cnt* :keep #xFFFF)
(defdevreg cfg11 wake-enable #x10141008 :place *pdn-wake-enable*)
(defdevreg cfg11 wake-reason #x1014100C :place *pdn-wake-reason*)
(defdevreg cfg11 gpu-cnt #x10141200 :place *cfg11-gpu-cnt*)
(defdevreg cfg11 vram-cnt #x10141204 :place *pdn-vram-cnt* :keep #xFF)
(defdevreg cfg11 lcd-cnt #x10141208 :place *pdn-lcd-cnt* :keep #xFF)
(defdevreg cfg11 fcram-cnt #x10141210 :place *pdn-fcram-cnt* :access :ro
  :write ((setq *pdn-fcram-cnt* (if (logbitp 0 v) 3 0))))
(defdevreg cfg11 i2s-cnt #x10141220 :place *pdn-i2s-cnt* :keep #xFF)
(defdevreg cfg11 camera-cnt #x10141224 :place *pdn-camera-cnt* :keep #xFF)
(defdevreg cfg11 dsp-cnt #x10141230 :place *pdn-dsp-cnt* :keep #xFF)
(defdevreg cfg11 mp-clkcnt #x10141300 :place *cfg11-mp-clkcnt*)
(defdevreg cfg11 mp-cnt #x10141304 :place *cfg11-mp-cnt*)
(define-device-access cfg11 :read cfg11-register-read :write cfg11-register-write)

;; an address with its low bits set is no register, but one of the PRNG's
(defmacro cfg-register-p (addr)
  `(or (= (logand ,addr 3) 0) (= (logand ,addr #xFFFFFFF0) #x10011000)))

;;; BY HAND (#4131): registers reached by the access's width or byte by byte, at any address (SYSPROT, the shared
;;; WRAM's banks, the MP boot counts). Wanted: DEFDEVICE.
(defun cfg-read (arm9-p addr width)
  "Read a CFG register. Returns u32."
  (declare (type u8 arm9-p)
           (type u32 addr)
           (type u8 width))
  (let ((val 0))
    (declare (type u32 val))
    (cond
      ((and (= arm9-p 1) (= addr #x10000000))
       (setf val (logior (logand *cfg9-sysprot9* #xFF)
                         (if (>= width 2)
                             (ash (logand *cfg9-sysprot11* #xFF) 8)
                             0))))
      ((and (= arm9-p 1) (= addr #x10000001))
       (setf val (logand *cfg9-sysprot11* #xFF)))
      ;; Shared WRAM 32K bank cfg: #x10140000 .. #x10140007 (code), #x10140008 .. #x1014000F (data)
      ((and (= arm9-p 0) (>= addr #x10140000) (< addr #x10140010))
       (let ((base (- addr #x10140000))
             (n (if (= width 4) 4 (if (= width 2) 2 1)))
             (acc 0))
         (declare (type u32 base n acc))
         (dotimes (i n)
           (setf acc (logior acc (ash (cfg11-wram-byte-read (+ base i)) (* i 8)))))
         (setf val acc)))
      ;; MP BOOTCNT (PDN_LGR_CPU_CNT<0-3>): #x10141310 .. #x10141313
      ((and (= arm9-p 0) (>= addr #x10141310) (< addr #x10141314))
       (if (logbitp 2 *cfg11-socinfo*)
           (let ((base (- addr #x10141310))
                 (n (if (= width 4) 4 (if (= width 2) 2 1)))
                 (acc 0))
             (declare (type u32 base n acc))
             (dotimes (i n)
               (when (< (+ base i) 4)
                 (setf acc (logior acc (ash (aref *cfg11-mp-bootcnt* (+ base i)) (* i 8))))))
             (setf val acc))
           (setf val 0)))
      ((cfg-register-p addr)
       (setf val (if (= arm9-p 1) (cfg9-register-read addr) (cfg11-register-read addr))))
      (t
       (setf val 0)))
    ;; Mask to requested width
    (case width
      (1 (logand val #xFF))
      (2 (logand val #xFFFF))
      (4 val)
      (otherwise val))))

(defun cfg-write (arm9-p addr val width)
  "Write a CFG register. Returns nil."
  (declare (type u8 arm9-p width)
           (type u32 addr val)
           (ignorable width))
  (cond
    ;; ARM9 writes
    ((and (= arm9-p 1) (= addr #x10000000))
     (setf *cfg9-sysprot9* (logand (logior *cfg9-sysprot9* val) #xFF))
     (when (>= width 2)
       (setf *cfg9-sysprot11* (logand (logior *cfg9-sysprot11* (ldb (byte 8 8) val)) #xFF))))
    ((and (= arm9-p 1) (= addr #x10000001))
     (setf *cfg9-sysprot11* (logand (logior *cfg9-sysprot11* val) #xFF)))
    ;; Shared WRAM 32K bank cfg: #x10140000 .. #x10140007 (code), #x10140008 .. #x1014000F (data)
    ((and (= arm9-p 0) (>= addr #x10140000) (< addr #x10140010))
     (let ((base (- addr #x10140000))
           (n (if (= width 4) 4 (if (= width 2) 2 1))))
       (declare (type u32 base n))
       (dotimes (i n)
         (cfg11-wram-byte-write (+ base i)
                                (logand (ash val (- (* i 8))) #xFF)))))
    ;; MP BOOTCNT (PDN_LGR_CPU_CNT<0-3>): #x10141310 .. #x10141313
    ((and (= arm9-p 0) (>= addr #x10141310) (< addr #x10141314))
     (when (logbitp 2 *cfg11-socinfo*)
       (let ((base (- addr #x10141310))
             (n (if (= width 4) 4 (if (= width 2) 2 1))))
         (declare (type u32 base n))
         (dotimes (i n)
           (let ((idx (+ base i))
                 (b (logand (ash val (- (* i 8))) #xFF)))
             (declare (type u32 idx) (type u8 b))
             (when (and (>= idx 2) (< idx 4))
               (setf (aref *cfg11-mp-bootcnt* idx)
                     (logior (logand b #x0F) (if (logbitp 0 b) #x30 0)))))))))
    ((cfg-register-p addr)
     (if (= arm9-p 1) (cfg9-register-write addr val) (cfg11-register-write addr val))))
  nil)
