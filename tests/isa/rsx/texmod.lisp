;;;; texmod.lisp - what the RSX makes of a texel: which formats take modifiers, how each field is read, and the numbers
;;;; that a console gave for every code (SHADE-TEXEL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rsx)

(defun tm-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

(defvar *tm-rsx* (new-rsx))

(defun tm-set (fmt &key (gamma #xF) (unsigned-remap 1) (signed-remap 0) (signed #xF) (remap #xAAE4))
  (rsx-reset *tm-rsx*)
  (rsx-method *tm-rsx* #x1A00 #x1000)
  (rsx-method *tm-rsx* #x1A04 (logior 1 8 (ash 2 4) (ash fmt 8) (ash 1 16)))
  (rsx-method *tm-rsx* #x1A08 (logior #x00030303 (ash unsigned-remap 12) (ash gamma 20) (ash signed-remap 24)))
  (rsx-method *tm-rsx* #x1A0C (ash 1 31))
  (rsx-method *tm-rsx* #x1A10 remap)
  (rsx-method *tm-rsx* #x1A14 (logior (ash signed 28) (ash 1 16) (ash 1 24)))
  (rsx-method *tm-rsx* #x1A18 (logior (ash 16 16) 16))
  (rsx-gfx *tm-rsx*))

;; 1. Float (#x9A, #x9B, #x9C, #x9F) and depth (#x90..#x93) formats mask signed, gamma, and bx2 to 0
(dolist (f '(#x90 #x91 #x92 #x93 #x9A #x9B #x9C #x9F))
  (let* ((g (tm-set f))
         (ctl (gfx-ref g texture 0 control))
         (srgb (gfx-ref g texture 0 srgb)))
    (tm-check (format nil "fmt #x~2,'0X masks signed/gamma/bx2" f)
              (list srgb (ldb (byte 8 0) ctl) (gfx-ref g texture 0 texel))
              '(0 0 0))))

;; a depth format compares whatever its compare function is, NEVER (0 in every channel) and ALWAYS (1) too, as a console
;; gave them back; the function is the other way round from the canonical one. With the alpha kill it is read plainly
(dolist (f '(#x90 #x91 #x92 #x93))
  (flet ((unit (zfunc kill)
           (tm-set f)
           (rsx-method *tm-rsx* #x1A08 (logior #x00030303 (ash zfunc 28)))
           (rsx-method *tm-rsx* #x1A0C (logior (ash 1 31) (ash kill 2)))
           (let ((g (rsx-gfx *tm-rsx*)))
             (list (gfx-ref g texture 0 kind) (gfx-ref g sampler 0 compare-enable) (gfx-ref g sampler 0 compare)))))
    (tm-check (format nil "fmt #x~2,'0X compares with every function" f)
              (loop for z below 8 collect (unit z 0))
              (loop for c in (list (gfx-code compare-op never) (gfx-code compare-op greater) (gfx-code compare-op equal)
                                   (gfx-code compare-op greater-or-equal) (gfx-code compare-op less)
                                   (gfx-code compare-op not-equal) (gfx-code compare-op less-or-equal)
                                   (gfx-code compare-op always))
                    collect (list (gfx-code texture-kind d2-shadow) 1 c)))
    (tm-check (format nil "fmt #x~2,'0X with the alpha kill is read plainly" f)
              (butlast (unit 7 1)) (list (gfx-code texture-kind d2) 0))))

;; a vertex unit with no function in its address word reads the depth itself
(rsx-reset *tm-rsx*)
(rsx-method *tm-rsx* #x0900 #x1000)
(rsx-method *tm-rsx* #x0904 (logior 1 8 (ash 2 4) (ash #x92 8) (ash 1 16)))
(rsx-method *tm-rsx* #x090C (ash 1 31))
(rsx-method *tm-rsx* #x0918 (logior (ash 16 16) 16))
(let ((g (rsx-gfx *tm-rsx*)))
  (tm-check "a vertex unit's depth format without a function is read plainly"
            (list (gfx-ref g texture 16 enable) (gfx-ref g texture 16 kind)) (list 1 (gfx-code texture-kind d2))))

;; 2. 16-bit integer formats (#x94, #x95) mask gamma to 0 while keeping signed and bx2
(let* ((g (tm-set #x94 :signed #x0 :gamma #xF :unsigned-remap 1))
       (ctl (gfx-ref g texture 0 control))
       (srgb (gfx-ref g texture 0 srgb)))
  (tm-check "X16 masks gamma, keeps bx2" (list srgb (ldb (byte 4 0) ctl)) '(0 #xF)))

(let* ((g (tm-set #x95 :signed #xF :gamma #xF :unsigned-remap 1 :signed-remap 0))
       (ctl (gfx-ref g texture 0 control))
       (srgb (gfx-ref g texture 0 srgb)))
  (tm-check "Y16_X16 masks gamma, keeps signed, reads 16 bits whole"
            (list srgb (ldb (byte 4 4) ctl) (gfx-ref g texture 0 texel))
            (list 0 #xF (logior 6 (ash 6 3) (ash 6 6) (ash 6 9)))))

;; the order of two fields, as a console gave them back (amberlith's cellcost, "RSX texel Y16_X16", the same in the order
;; XXXY, Y16_X16_FLOAT, HILO8): the field that R, G, B and A read, Y and H the upper one
(defun tm-fields (fmt remap)
  (let* ((g (tm-set fmt :remap remap)) (x (find (gfx-ref g texture 0 format) *texfmts* :key #'tf-code)))
    (mapcar (lambda (s) (symbol-name (nth (- s (gfx-code component-swizzle r)) (tf-channels x))))
            (list (gfx-ref g texture 0 swizzle-r) (gfx-ref g texture 0 swizzle-g) (gfx-ref g texture 0 swizzle-b)
                  (gfx-ref g texture 0 swizzle-a)))))
(dolist (row '((#x95 #xAAE4 "Y" "X" "Y" "X") (#x95 #x1AAE4 "Y" "Y" "Y" "X") (#x98 #xAAE4 "H" "L" "H" "L")))
  (tm-check (format nil "fmt #x~2,'0X, remap #x~5,'0X: the fields" (first row) (second row))
            (tm-fields (first row) (second row)) (cddr row)))
(let ((got (tm-fields #x9F #xAAE4)))
  (tm-check "fmt #x9F, remap #x0AAE4: the fields of R and A" (list (first got) (fourth got)) '("X" "Y")))

;; 3. R5G6B5 (#x84): fields of 5, 6 and 5 bits, its alpha a constant, and signed-remap CLAMPED (3)
(let* ((g (tm-set #x84 :signed #xE :gamma 0 :unsigned-remap 0 :signed-remap 3))
       (ctl (gfx-ref g texture 0 control)))
  (tm-check "R5G6B5 reads 5/6/5 bits + CLAMPED"
            (list (ldb (byte 4 4) ctl) (gfx-ref g texture 0 texel))
            (list #x7 (logior 2 (ash 3 3) (ash 2 6) (ash 1 12)))))
(dolist (f '((#x81 #x049) (#x82 #x292) (#x83 #x249) (#x85 #x249) (#x86 #x249) (#x88 #x249) (#x8B #x249) (#x8F #x093) (#x94 #xC30)
             (#x97 #x292) (#x98 #xB6D) (#x99 0) (#x9D #x092) (#x9E #x049)))
  (tm-check (format nil "fmt #x~2,'0X reads its fields" (first f)) (gfx-ref (tm-set (first f)) texture 0 texel) (second f)))

;; 4. FP-SIGNED-TEX-LANE-N, the signed channels that stay whole: every byte, and the corners of 16 bits
(defun tm-check-wide (label read bits clamped samples)
  (let ((maxu (float (1- (ash 1 bits)) 1.0)) (posmax (float (1- (ash 1 (1- bits))) 1.0)) (miss 0))
    (dolist (u samples)
      (let ((got (fp-signed-tex-lane-n (f32-bits (/ (float u 1.0) maxu)) read clamped))
            (s (if (logbitp (1- bits) u) (- u (ash 1 bits)) u)))
        (unless (= got (f32-bits (max (/ (float s 1.0) posmax) (if (= clamped 1) -1.0 -2.0)))) (incf miss))))
    (tm-check label miss 0)))

(dotimes (clamped 2)
  (tm-check-wide (format nil "signed byte kept whole, clamped ~D (all 256)" clamped) 5 8 clamped (loop for u below 256 collect u))
  (tm-check-wide (format nil "signed 16 bits kept whole, clamped ~D (corners)" clamped) 6 16 clamped
                 '(0 1 127 16384 32766 32767 32768 32769 49152 65534 65535)))

;; 5. SHADE-TEXEL against a console's RSX (2026-12-29, one console; amberlith's cellcost, "RSX texture byte" and "RSX
;; texel": the texel read into a whole register and written to a target of floats). Each table holds the 16 bits of the
;; half that came back for code 0, 1, 2...; every number was exactly a half.
(defun tm-console (label read how codes most &rest rows)
  (let ((table (apply #'concatenate 'string rows)) (miss 0) (half-miss 0))
    (dotimes (n codes)
      (let* ((want (fcvt :f32 :f16 :rne (parse-integer table :start (* 4 n) :end (* 4 (1+ n)) :radix 16)))
             (x (f32-bits (/ (float n 1.0) most))) (got (shade-texel x read how 0)))
        (declare (type u32 want x got))
        (unless (= got want) (incf miss))
        ;; kept in a half register it is the same number: SEQ with the half of a program's constant finds it
        (unless (= (fp-half got) got) (incf half-miss))))
    (tm-check label (list (length table) miss half-miss) (list (* 4 codes) 0 0))))

(tm-console "console: a byte (all 256)" 1 0 256 255.0
            "00001C0420042206240425052606270728042885290529862A062A872B072B882C042C442C852CC52D052D452D862DC62E06"
            "2E462E872EC72F072F472F882FC83004302430443064308530A530C530E53105312531453165318631A631C631E632063226"
            "32463266328732A732C732E73307332733473367338833A833C833E8340434143424343434443454346434743485349534A5"
            "34B534C534D534E534F5350535153525353535453555356535753586359635A635B635C635D635E635F63606361636263636"
            "36463656366636763687369736A736B736C736D736E736F7370737173727373737473757376737773788379837A837B837C8"
            "37D837E837F83804380C3814381C3824382C3834383C3844384C3854385C3864386C3874387C3885388D3895389D38A538AD"
            "38B538BD38C538CD38D538DD38E538ED38F538FD3905390D3915391D3925392D3935393D3945394D3955395D3965396D3975"
            "397D3986398E3996399E39A639AE39B639BE39C639CE39D639DE39E639EE39F639FE3A063A0E3A163A1E3A263A2E3A363A3E"
            "3A463A4E3A563A5E3A663A6E3A763A7E3A873A8F3A973A9F3AA73AAF3AB73ABF3AC73ACF3AD73ADF3AE73AEF3AF73AFF3B07"
            "3B0F3B173B1F3B273B2F3B373B3F3B473B4F3B573B5F3B673B6F3B773B7F3B883B903B983BA03BA83BB03BB83BC03BC83BD0"
            "3BD83BE03BE83BF03BF83C00")
(tm-console "console: a signed byte, -128 below -1 (all 256)" 1 1 256 255.0
            "000020082408260C2808290A2A0C2B0E2C082C892D0A2D8B2E0C2E8D2F0E2F8F30083049308930CA310A314B318B31CC320C"
            "324D328D32CE330E334F338F33D03408342834493469348934A934CA34EA350A352A354B356B358B35AB35CC35EC360C362C"
            "364D366D368D36AD36CE36EE370E372E374F376F378F37AF37D037F0380838183828383838493859386938793889389938A9"
            "38B938CA38DA38EA38FA390A391A392A393A394B395B396B397B398B399B39AB39BB39CC39DC39EC39FC3A0C3A1C3A2C3A3C"
            "3A4D3A5D3A6D3A7D3A8D3A9D3AAD3ABD3ACE3ADE3AEE3AFE3B0E3B1E3B2E3B3E3B4F3B5F3B6F3B7F3B8F3B9F3BAF3BBF3BD0"
            "3BE03BF03C00BC08BC00BBF0BBE0BBD0BBBFBBAFBB9FBB8FBB7FBB6FBB5FBB4FBB3EBB2EBB1EBB0EBAFEBAEEBADEBACEBABD"
            "BAADBA9DBA8DBA7DBA6DBA5DBA4DBA3CBA2CBA1CBA0CB9FCB9ECB9DCB9CCB9BBB9ABB99BB98BB97BB96BB95BB94BB93AB92A"
            "B91AB90AB8FAB8EAB8DAB8CAB8B9B8A9B899B889B879B869B859B849B838B828B818B808B7F0B7D0B7AFB78FB76FB74FB72E"
            "B70EB6EEB6CEB6ADB68DB66DB64DB62CB60CB5ECB5CCB5ABB58BB56BB54BB52AB50AB4EAB4CAB4A9B489B469B449B428B408"
            "B3D0B38FB34FB30EB2CEB28DB24DB20CB1CCB18BB14BB10AB0CAB089B049B008AF8FAF0EAE8DAE0CAD8BAD0AAC89AC08AB0E"
            "AA0CA90AA808A60CA408A008")
(tm-console "console: a biased byte, 128 is 0 (all 256)" 1 3 256 255.0
            "BC08BC00BBF0BBE0BBD0BBBFBBAFBB9FBB8FBB7FBB6FBB5FBB4FBB3EBB2EBB1EBB0EBAFEBAEEBADEBACEBABDBAADBA9DBA8D"
            "BA7DBA6DBA5DBA4DBA3CBA2CBA1CBA0CB9FCB9ECB9DCB9CCB9BBB9ABB99BB98BB97BB96BB95BB94BB93AB92AB91AB90AB8FA"
            "B8EAB8DAB8CAB8B9B8A9B899B889B879B869B859B849B838B828B818B808B7F0B7D0B7AFB78FB76FB74FB72EB70EB6EEB6CE"
            "B6ADB68DB66DB64DB62CB60CB5ECB5CCB5ABB58BB56BB54BB52AB50AB4EAB4CAB4A9B489B469B449B428B408B3D0B38FB34F"
            "B30EB2CEB28DB24DB20CB1CCB18BB14BB10AB0CAB089B049B008AF8FAF0EAE8DAE0CAD8BAD0AAC89AC08AB0EAA0CA90AA808"
            "A60CA408A008000020082408260C2808290A2A0C2B0E2C082C892D0A2D8B2E0C2E8D2F0E2F8F30083049308930CA310A314B"
            "318B31CC320C324D328D32CE330E334F338F33D03408342834493469348934A934CA34EA350A352A354B356B358B35AB35CC"
            "35EC360C362C364D366D368D36AD36CE36EE370E372E374F376F378F37AF37D037F038083818382838383849385938693879"
            "3889389938A938B938CA38DA38EA38FA390A391A392A393A394B395B396B397B398B399B39AB39BB39CC39DC39EC39FC3A0C"
            "3A1C3A2C3A3C3A4D3A5D3A6D3A7D3A8D3A9D3AAD3ABD3ACE3ADE3AEE3AFE3B0E3B1E3B2E3B3E3B4F3B5F3B6F3B7F3B8F3B9F"
            "3BAF3BBF3BD03BE03BF03C00")
(tm-console "console: 5 bits of R5G6B5 (all 32)" 2 0 32 31.0
            "000028042C042E063024312532263327342434A5352535A6363636B7373737B83824386438A538E5392D396D39AE39EE3A36"
            "3A763AB73AF73B3F3B7F3BC03C00")
(tm-console "console: 6 bits of R5G6B5 (all 64)" 3 0 64 63.0
            "0000240428042A062C042D052E062F073004308531053186320632873307338834143454349534D535153555359635D63616"
            "3656369736D737173757379837D83814383438543874389538B538D538F53915393539553975399639B639D639F63A1E3A3E"
            "3A5E3A7E3A9F3ABF3ADF3AFF3B1F3B3F3B5F3B7F3BA03BC03BE03C00")

;; what a console gave for two texels of A8R8G8B8 blended (240 columns, "two blended" of the same probe): column X of R
;; has the codes 37 I and 37 J (I = K, J = K + 1, no less than 0) and J's weight W, an odd number of sixteenths, where
;; K + W = (2 X + 1) / 16 - 1 / 2. A signed view blends signed numbers, any other codes; the rule makes codes of both
(defun tm-blended (label view read how &rest rows)
  (let ((all (apply #'concatenate 'string rows)) (off 0) (held 0))
    (dotimes (x 240)
      (let* ((n (- (* 2 x) 7)) (k (floor n 16)) (w (/ (float (- n (* 16 k)) 1.0) 16.0))
             (a (logand (* 37 (max k 0)) 255)) (b (logand (* 37 (+ k 1)) 255))
             (got (shade-texel (f32-bits (+ (* (funcall view a) (- 1.0 w)) (* (funcall view b) w))) read how 0))
             (want (fcvt :f32 :f16 :rne (parse-integer all :start (* 4 x) :end (* 4 (+ x 1)) :radix 16))))
        (unless (= got want)
          (if (and (= read 7) (or (= a 128) (= b 128))) (incf held) (incf off)))))
    (tm-check label (list off held) '(0 0))))
(tm-blended "console: two signed bytes blended (all 240)"
            (lambda (n) (max -1.0 (/ (float (if (> n 127) (- n 256) n) 1.0) 127.0))) 7 1
                "000000000000000024082B0E2E0C3008314B324D338F346934EA358B362C36AD374F37D03838388938CA391A396B39AB39FC"
                "3A3C3A8D3ADE3A1C3869356B2F8FAE0CB50AB838B9ECBAADBA5DBA0CB9CCB97BB93AB8EAB899B859B808B76FB6EEB64DB5CC"
                "B52AB489B408B2CEB18BB089AE8DAC89A8082008290A2D0A2F8F30CA320C330E342834CA354B35EC368D370E37AF38183869"
                "38B938FA394B399B39DC3A2C3A6D3ABD3B0E3A4D389935CC3089AC89B4A9B808B9BBBA7DBA2CB9DCB99BB94BB90AB8B9B869"
                "B828B7AFB70EB68DB5ECB56BB4CAB428B34FB20CB0CAAF8FAD0AAA0CA00828082C082E8D3089318B32CE33D03489352A35AB"
                "364D36EE376F38083849389938EA392A397B39CC3A0C3A5D3A9D3AEE3B3E3A7D38CA362C314BAA0CB449B7AFB98BBA4DB9FC"
                "B9ABB96BB91AB8DAB889B838B7F0B74FB6ADB62CB58BB50AB469B38FB28DB14BB008AE0CAB0EA60C24082B0E2D8B3008314B"
                "324D338F344934EA358B360C36AD374F37D03838387938CA391A395B39AB39FC3A3C3A8D3ACE3B1E3B6F3AAD38FA368D320C"
                "A60CB3D0B74FB95BBA1CB9CCB97BB93AB8EAB8A9B859B808B78FB6EEB64DB5CCB52AB4A9B408B2CEB1CCB089AE8DAC89A808"
                "0000290A2D0A2F0E30CA320C330E342834A9354B35EC366D370E37AF3818")
(tm-blended "console: two sRGB bytes blended, then decoded (all 240)" (lambda (n) (/ (float n 1.0) 255.0)) 1 4
                "000000000000000010F9185A1B881D4E1FAE20FA22A6244D2532267327DD288F296A2A2A2B2F2C262CA02D442DF52E8B2F53"
                "2FFC306E30E5314931CC325732CB336233E13443349934E1353F35A035F1365936B03720379437F33838387738AC38F03928"
                "397039BA390C3765352C32AD2FFC2C0826731DBD16371A371CE41EAB20AD21F223C924F625ED27472865291029F92AC42BD7"
                "2C812D012DAD2E652F012FD1304030B4312F3197321E32AD332533C13422347634CF3519357835DC362F369A36F2376537DB"
                "381F385E389F38D5391A3953399C39E7393637AB3565330630402C6227471F2A18F91C1F1E32201C219D2304248425AD26B8"
                "281528E429992A902B662C442CE02D662E1A2ED92F7C302A308530FD317C31E73273330633813411345434AB3506355235B4"
                "361A366F36DC373637AB38123844388538C738FE3944397E39C93A16396137F335A0336230852CC0281520631ADB1D4E1FAE"
                "20FA22A62418253226732791288F296A2A2A2B2F2C082CA02D442DD02E8B2F532FFC306E30CC314931CC323A32CB336233E1"
                "3443348834E1353F358C35F1365936B03720377C37F33838386B38AC38F03928397039AB39F73A45398D381F35DC33C130CC"
                "2D22288F214A1C7F1EAB20AD21F223C924BC25ED2747283D291029F92AC4")

;; by count alone: all 256 sRGB bytes, and all 256 doubled by the instruction, came back as the half nearest to the exact
;; value; here that value in double precision
(defun tm-nearest (d) (fcvt :f32 :f16 :rne (fcvt :f16 :f64 :rne (f64-bits d))))
(let ((srgb 0) (twice 0) (held 0) (blend 0) (few 0))
  (dotimes (n 256)
    (let* ((x (f32-bits (/ (float n 1.0) 255.0))) (v (/ (float n 1d0) 255d0))
           (l (if (<= v 0.04045d0) (/ v 12.92d0) (expt (/ (+ v 0.055d0) 1.055d0) 2.4d0))))
      (unless (= (shade-texel x 1 4 0) (tm-nearest l)) (incf srgb))
      (unless (= (shade-texel x 1 0 1) (tm-nearest (- (* 2 v) 1d0))) (incf twice))
      (unless (= (shade-texel x 1 2 0) (if (= n 128) (f32-bits -1.0) (shade-texel x 1 1 0))) (incf held))
      ;; a blend of N and N + 1 at a sixteenth is one of the two bytes, the nearer (a tie goes up on the console: the
      ;; host's own rounding of the blend decides it here)
      (dotimes (q 16)
        (unless (or (= n 255) (= q 8) (= (shade-texel (f32-bits (/ (+ (float n 1.0) (/ q 16.0)) 255.0)) 1 0 0)
                                         (tm-nearest (/ (float (if (> q 8) (+ n 1) n) 1d0) 255d0))))
          (incf blend)))))
  ;; a field of 5 or 6 bits is the byte that it fills when it is signed or biased too
  (dolist (w '((2 5) (3 6)))
    (dotimes (n (ash 1 (second w)))
      (let ((byte (logior (ash n (- 8 (second w))) (ash n (- 8 (* 2 (second w)))))))
        (dolist (how '(1 2 3))
          (unless (= (shade-texel (f32-bits (/ (float n 1.0) (1- (ash 1 (second w))))) (first w) how 0)
                     (shade-texel (f32-bits (/ (float byte 1.0) 255.0)) 1 how 0))
            (incf few))))))
  (tm-check "sRGB, doubled, held at -1, blended (all 256), 5 and 6 bits signed and biased" (list srgb twice held blend few)
            '(0 0 0 0 0)))
