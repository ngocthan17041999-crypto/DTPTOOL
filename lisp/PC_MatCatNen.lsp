;;; ====================================================================
;;; PC_MatCatNen.lsp - MODULE TUY CHON: ve NEN KIEN TRUC cho mat cat nha xuong / kho
;;;   Khong co file nay thi bo tool PC van chay binh thuong.
;;;   Lenh rieng: PCNEN. Tool goi (pcnen:hook ...) sau khi ve mat cat.
;;;   Don vi: mm. Ve du moi cau kien nhu ban mau, chi bo bulong.
;;;   Block: xgm, xg1, AXIS, COS-ELE & SEC (ban ve chua co thi nap tu PC_ThuVien.dwg).
;;; ====================================================================
(vl-load-com)

;; ---------------- thong so them (registry Nen*, mac dinh theo ban mau) ----------------
(setq pcnen:*def*
  '(("NenWallH" . 2200.0)    ; cao tuong xay (ke ca giang)
    ("NenCapH" . 200.0)      ; cao giang dinh tuong
    ("NenWallT" . 180.0)     ; day tuong
    ("NenColBase" . 221.5)   ; tiet dien cot bien o chan
    ("NenColTop" . 520.0)    ; tiet dien cot bien tu cao do mo rong / cot giua
    ("NenColH" . 4000.0)     ; cao do cot mo du tiet dien
    ("NenRafD" . 514.0)      ; cao tiet dien keo tai cot
    ("NenRafM" . 335.0)      ; cao tiet dien keo giua nhip
    ("NenPurlin" . 1290.0)   ; buoc xa go mai (theo phuong ngang)
    ("NenGirt" . 1500.0)     ; buoc xa go vach toi da
    ("NenLevel" . 3000.0)    ; cao do phu cua chuoi kich thuoc ben trai
    ("NenVentW" . 2992.0)))  ; be rong noc gio khi khong do duoc

(defun pcnen:regr (k / v)
  (setq v (vl-catch-all-apply 'vl-registry-read (list "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k)))
  (if (and (not (vl-catch-all-error-p v)) (= (type v) 'STR) (/= v "")) v))

(defun pcnen:num (k / s v)
  (setq s (pcnen:regr k))
  (if s (setq v (distof (vl-string-translate "," "." s) 2)))
  (if (and v (> v 0.0)) v (cdr (assoc k pcnen:*def*))))

;; ---------------- layer: kich thuoc -> DTP_DIM100, tat ca phan con lai -> 250 ----------------
(defun pcnen:ly (key / n col)
  (if (eq key 'DIM) (setq n "DTP_DIM100" col 9) (setq n "250" col 250))
  (if (null (tblsearch "LAYER" n))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 n) '(70 . 0) (cons 62 col))))
  n)

;; ---------------- ham ve co ban (toa do cuc bo: x tu mep trai, y tu cos san) ----------------
(defun pcnen:w (x y) (trans (list (+ (car pcnen:*pt*) x) (+ (cadr pcnen:*pt*) y) (caddr pcnen:*pt*)) 1 0))

(defun pcnen:line (ly x1 y1 x2 y2)
  (entmake (list '(0 . "LINE") (cons 8 (pcnen:ly ly)) (cons 10 (pcnen:w x1 y1)) (cons 11 (pcnen:w x2 y2)))))

(defun pcnen:pl (ly closed pts)
  (entmakex
    (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 (pcnen:ly ly)) '(100 . "AcDbPolyline")
                  (cons 90 (length pts)) (cons 70 (if closed 1 0)) (cons 38 (caddr (pcnen:w 0.0 0.0))))
            (mapcar '(lambda (p / q) (setq q (pcnen:w (car p) (cadr p))) (list 10 (car q) (cadr q))) pts))))

(defun pcnen:rect (ly x1 y1 x2 y2)
  (pcnen:pl ly T (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2))))

(defun pcnen:ms () (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))

(defun pcnen:hatch (ly pat scl col x1 y1 x2 y2 / b h arr)
  (setq b (pcnen:rect ly x1 y1 x2 y2)
        h (vla-AddHatch (pcnen:ms) acHatchPatternTypePreDefined pat :vlax-false)
        arr (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element arr 0 (vlax-ename->vla-object b))
  (vla-AppendOuterLoop h arr)
  (if (/= pat "SOLID") (vla-put-PatternScale h scl))
  (vla-Evaluate h)
  (vla-put-Layer h (pcnen:ly ly))
  (if col (vla-put-Color h col))
  (entdel b))

;; chen block: center = T thi dua TAM hop bao ve (x y) (xgm / xg1 co diem goc nam xa hinh)
(defun pcnen:ins (blk ly x y sx sy rot center / p o mn mx c)
  (setq p (pcnen:w x y)
        o (vla-InsertBlock (pcnen:ms) (vlax-3d-point p) blk sx sy (abs sx) rot))
  (vla-put-Layer o (pcnen:ly ly))
  (if (= (vla-get-HasAttributes o) :vlax-true)     ; chu attribute cung ve layer cua block
    (foreach a (vlax-invoke o 'GetAttributes) (vla-put-Layer a (pcnen:ly ly))))
  (if center
    (progn
      (vla-GetBoundingBox o 'mn 'mx)
      (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx)
            c (mapcar '(lambda (a b) (/ (+ a b) 2.0)) mn mx))
      (vla-Move o (vlax-3d-point (list (car c) (cadr c) (caddr p))) (vlax-3d-point p))))
  o)

(defun pcnen:att (o tag val)
  (if (= (vla-get-HasAttributes o) :vlax-true)
    (foreach a (vlax-invoke o 'GetAttributes)
      (if (= (strcase (vla-get-TagString a)) (strcase tag)) (vla-put-TextString a val)))))

(defun pcnen:dim (x1 y1 x2 y2 xl yl ang / o)
  (setq o (vla-AddDimRotated (pcnen:ms) (vlax-3d-point (pcnen:w x1 y1)) (vlax-3d-point (pcnen:w x2 y2))
                             (vlax-3d-point (pcnen:w xl yl)) ang))
  (vla-put-Layer o (pcnen:ly 'DIM))
  (if (tblsearch "DIMSTYLE" "DTP_DIM100") (vla-put-StyleName o "DTP_DIM100")))

;; block chen voi ti le X am lam chu attribute bi lat guong -> lat lai rieng chu, giu nguyen vi tri
(defun pcnen:unmirror (o / ent e d n)
  (setq ent (vlax-vla-object->ename o) e (entnext ent))
  (while (and e (= (cdr (assoc 0 (setq d (entget e)))) "ATTRIB"))
    (setq n (cdr (assoc 210 d)))
    (if (and n (< (caddr n) 0.0))
      (progn
        (foreach k '(10 11)
          (if (assoc k d) (setq d (subst (cons k (trans (cdr (assoc k d)) n 0)) (assoc k d) d))))
        (entmod (subst '(210 0.0 0.0 1.0) (assoc 210 d) d))))
    (setq e (entnext e)))
  (entupd ent))

;; chu cao do: luon du 3 so le (+11.000), khong phu thuoc DIMZIN cua ban ve
(defun pcnen:elev (y / z s)
  (setq z (getvar "DIMZIN"))
  (setvar "DIMZIN" 0)
  (setq s (rtos (/ y 1000.0) 2 3))
  (setvar "DIMZIN" z)
  (if (= y 0.0) "%%P0.000" (strcat "+" s)))

;; ---------------- nua khung (trai / phai dung chung, pcnen:*mir* = T la ben phai) ----------------
(defun pcnen:x (x) (if pcnen:*mir* (- pcnen:*wd* x) x))
(defun pcnen:hl (ly x1 y1 x2 y2) (pcnen:line ly (pcnen:x x1) y1 (pcnen:x x2) y2))
(defun pcnen:mx (pts) (mapcar '(lambda (p) (list (pcnen:x (car p)) (cadr p))) pts))
(defun pcnen:st (x) (+ pcnen:*h1* (* x pcnen:*s*) -201.5))      ; mat tren keo thep
(defun pcnen:nn () (sqrt (+ 1.0 (* pcnen:*s* pcnen:*s*))))

;; tiet dien I 150 x 250 (thanh chong)
(defun pcnen:isec (x y)
  (pcnen:rect 'THEP (- x 75.0) (- y 125.0) (+ x 75.0) (+ y 125.0))
  (foreach d '(-4.0 4.0) (pcnen:line 'THEP (+ x d) (- y 115.0) (+ x d) (+ y 115.0)))
  (foreach d '(-115.0 115.0)
    (pcnen:line 'THEP (- x 75.0) (+ y d) (- x 4.0) (+ y d))
    (pcnen:line 'THEP (+ x 4.0) (+ y d) (+ x 75.0) (+ y d))))

;; diem theo he truc cuc bo cua keo (u doc mai, v vuong goc)
(defun pcnen:rot (cx cy u v / c s)
  (setq c (/ 1.0 (pcnen:nn)) s (* c pcnen:*s*))
  (list (pcnen:x (+ cx (* u c) (* v (- s)))) (+ cy (* u s) (* v c))))

;; mat bich noi keo + suon
(defun pcnen:splice (x / y)
  (setq y (- (pcnen:st x) 177.0))
  (foreach u '((-10.0 0.0) (0.0 10.0))
    (pcnen:pl 'THEP T (list (pcnen:rot x y (car u) -255.0) (pcnen:rot x y (cadr u) -255.0)
                            (pcnen:rot x y (cadr u) 255.0) (pcnen:rot x y (car u) 255.0))))
  (foreach k '(1.0 -1.0)
    (pcnen:pl 'THEP nil (list (pcnen:rot x y -110.0 (* k 175.0)) (pcnen:rot x y -10.0 (* k 255.0))
                              (pcnen:rot x y 10.0 (* k 255.0)) (pcnen:rot x y 110.0 (* k 175.0))))))

;; chieu cao tiet dien keo tai x (noi suy giua cac diem)
(defun pcnen:depth (x tbl / a b)
  (while (and (cdr tbl) (> x (car (cadr tbl)))) (setq tbl (cdr tbl)))
  (setq a (car tbl) b (if (cdr tbl) (cadr tbl) (car tbl)))
  (if (equal (car a) (car b) 1e-6) (cadr a)
    (+ (cadr a) (* (/ (- x (car a)) (- (car b) (car a))) (- (cadr b) (cadr a))))))

(defun pcnen:half (bigh mir vent mid / h1 s xa xi xf cb ct ch wh wc wt xe x1 x2 xc tbl rd rm y yt x n d g nn pr ang zb zt i)
  (setq pcnen:*mir* mir h1 pcnen:*h1*
        s pcnen:*s* nn (pcnen:nn)
        wt (pcnen:num "NenWallT") wh (pcnen:num "NenWallH") wc (pcnen:num "NenCapH")
        cb (pcnen:num "NenColBase") ct (pcnen:num "NenColTop") ch (pcnen:num "NenColH")
        rd (pcnen:num "NenRafD") rm (pcnen:num "NenRafM")
        xa wt xi (+ wt cb) xf (+ wt ct)
        ch (min ch (- h1 1500.0))
        xe (if vent (- bigh 889.0) bigh)
        x1 (* bigh 0.351) x2 (* bigh 0.6736)
        xc (if mid (- bigh (/ ct 2.0)) bigh)
        tbl (list (list xf rd) (list x1 (+ rm 8.0)) (list x2 (- rm 8.0)) (list xc rd)))
  ;; ton mai 2 net
  (foreach d '(0.0 -50.0) (pcnen:hl 'BAOMAI 0.0 (+ h1 d) xe (+ h1 d (* xe s))))
  (pcnen:hl 'BAOMAI 0.0 (- h1 50.0) 0.0 h1)
  ;; mang xoi, diem, ong thoat
  (pcnen:pl 'THAY nil (pcnen:mx (list (list 186.2 (- h1 27.0)) (list 0.0 (- h1 50.0)) (list 0.0 (- h1 150.0))
                                      (list -130.0 (- h1 150.0)) (list -130.0 (- h1 100.0)) (list -150.0 (- h1 80.0))
                                      (list -150.0 h1) (list -100.0 h1))))
  (pcnen:hl 'THAY -130.0 (- h1 150.0) -130.0 (- h1 100.0))
  (foreach d '(-90.0 -40.0) (pcnen:hl 'THAY d (- h1 150.0) d 0.0))
  ;; tuong xay + giang + hatch, vach ton
  (pcnen:hl 'TUONG 0.0 0.0 0.0 wh)
  (pcnen:hl 'TUONG 0.0 wh wt wh)
  (pcnen:hl 'TUONG 0.0 (- wh wc) wt (- wh wc))
  (pcnen:hatch 'TUONG "SOLID" 1.0 nil (pcnen:x 0.0) (- wh wc) (pcnen:x wt) wh)
  (pcnen:hatch 'GACH "ANSI31" 20.0 nil (pcnen:x 0.0) 0.0 (pcnen:x wt) (- wh wc))
  (pcnen:hl 'CLAD 0.0 (- wh 50.0) 0.0 (- h1 50.0))
  ;; canh ngoai cot + canh tren keo
  (setq yt (pcnen:st xa))
  (pcnen:pl 'THEP nil (pcnen:mx (list (list xa 0.0) (list xa yt) (list x1 (pcnen:st x1)))))
  (pcnen:pl 'THEP nil (pcnen:mx (list (list (+ xa 10.0) 0.0) (list (+ xa 10.0) (- yt 10.0)) (list x1 (- (pcnen:st x1) 10.0)))))
  (foreach d '(0.0 -10.0) (pcnen:hl 'THEP x1 (+ (pcnen:st x1) d) xc (+ (pcnen:st xc) d)))
  ;; canh trong cot, ban de
  (setq y (- (pcnen:st xf) rd))
  (foreach d '(0.0 -10.0)
    (pcnen:hl 'THEP (+ xi d) 20.0 (+ xf d) ch)
    (pcnen:hl 'THEP (+ xf d) ch (+ xf d) y))
  (pcnen:hl 'THEP xa 20.0 xi 20.0)
  (pcnen:hl 'THEP xa 0.0 xa 20.0)
  (pcnen:hl 'THEP xi 0.0 xi 20.0)
  ;; suon cot
  (foreach d '(-20.0 -10.0 0.0) (pcnen:hl 'THEP xa (+ y d) xf (+ y d)))
  (foreach d (list 1000.0 2500.0 4000.0 4800.0 4810.0 5200.0 5210.0)
    (if (< d (- y 300.0))
      (pcnen:hl 'THEP xa d (if (< d ch) (+ xi (* (/ (- d 20.0) (- ch 20.0)) (- xf xi) )) (- xf 10.0)) d)))
  ;; mat bich dinh cot
  (foreach d '(0.0 -10.0)
    (pcnen:hl 'THEP (+ xf d) y (+ xf d (* -500.0 (/ s nn))) (+ y (/ 500.0 nn))))
  ;; thanh chong tren cot + ban ma
  (setq d (- h1 973.0))
  (pcnen:isec (pcnen:x (+ xa 260.0)) d)
  (foreach g (list (list (+ d 225.0) (+ d 325.0)) (list (+ d 345.0) (+ d 445.0)))
    (pcnen:rect 'THEP (pcnen:x (+ xa 260.0)) (car g) (pcnen:x (+ xa 270.0)) (cadr g)))
  ;; canh duoi keo
  (setq g (list (list xf (- (pcnen:st xf) rd))
                (list x1 (- (pcnen:st x1) (+ rm 8.0)))
                (list x2 (- (pcnen:st x2) (- rm 8.0)))
                (list xc (- (pcnen:st xc) rd))))
  (foreach d '(0.0 10.0)
    (pcnen:pl 'THEP nil (pcnen:mx (mapcar '(lambda (p) (list (car p) (+ (cadr p) d))) g))))
  (pcnen:splice x1)
  (pcnen:splice x2)
  ;; suon bung keo (buoc 1540)
  (foreach g (list (list x1 -1540.0 1500.0) (list x1 1540.0 (- x2 500.0)) (list x2 1540.0 (- xc 800.0)))
    (setq x (+ (car g) (cadr g)))
    (while (if (< (cadr g) 0.0) (> x (caddr g)) (< x (caddr g)))
      (setq d (- (pcnen:depth x tbl) 10.0) y (- (pcnen:st x) 10.0))
      (pcnen:hl 'THEP x y (+ x (* d (/ s nn))) (- y (/ d nn)))
      (setq x (+ x (cadr g)))))
  ;; xa go mai (block xgm)
  (setq d 1115.0 g (- bigh (if vent 955.0 200.0))
        n (1+ (fix (+ 0.999 (/ (- g d) (+ 0.5 (pcnen:num "NenPurlin")))))) i 0
        ang (atan s))
  (while (< i n)
    (setq x (if (> n 1) (+ d (* i (/ (- g d) (1- n)))) d))
    (pcnen:ins "xgm" 'PURLIN (pcnen:x x) (+ h1 (* x s) -126.0)
               (if mir -0.75 0.75) 0.75 (if mir (- ang) ang) T)
    (setq i (1+ i)))
  ;; xa go vach (block xg1)
  (setq zb (+ wh 93.0) zt (- h1 272.0))
  (if (> zt zb)
    (progn
      (setq n (1+ (fix (+ 0.999 (/ (- zt zb) (pcnen:num "NenGirt"))))) i 0)
      (while (< i n)
        (pcnen:ins "xg1" 'GIRT (pcnen:x (/ wt 2.0))
                   (if (> n 1) (+ zb (* i (/ (- zt zb) (1- n)))) zb)
                   (if mir 0.666667 -0.666667) 0.666667 pi T)
        (setq i (1+ i)))))
  ;; leader ghi chu tren mai
  (setq x (* bigh 0.421) y (+ h1 (* x s) 311.0))
  (entmake (list '(0 . "LEADER") '(100 . "AcDbEntity") (cons 8 (pcnen:ly 'GHICHU)) '(100 . "AcDbLeader")
                 (cons 3 (if (tblsearch "DIMSTYLE" "T - DIM 50") "T - DIM 50" (getvar "DIMSTYLE")))
                 '(71 . 1) '(72 . 0) '(73 . 3) '(76 . 2)
                 (cons 10 (pcnen:w (pcnen:x x) y)) (cons 10 (pcnen:w (pcnen:x (+ x 2399.0)) (+ y 300.0))))))

;; ---------------- cot giua ----------------
(defun pcnen:midcol (x top atapex / hw y s nn)
  (setq hw (/ (pcnen:num "NenColTop") 2.0) s pcnen:*s* nn (sqrt (+ 1.0 (* s s))))
  (foreach d (list (- hw) (- 10.0 hw) (- hw 10.0) hw) (pcnen:line 'THEP (+ x d) 20.0 (+ x d) top))
  (pcnen:line 'THEP (- x hw 20.0) 20.0 (+ x hw 20.0) 20.0)
  (foreach d (list (- (+ hw 20.0)) (+ hw 20.0)) (pcnen:line 'THEP (+ x d) 0.0 (+ x d) 20.0))
  (pcnen:rect 'THEP (- x 5.0) 20.0 (+ x 5.0) 220.0)
  (foreach d '(1000.0 2500.0 4000.0 6700.0 8200.0)
    (if (< d (- top 300.0)) (pcnen:line 'THEP (- x (- hw 10.0)) d (+ x (- hw 10.0)) d)))
  (foreach d '(0.0 10.0)
    (pcnen:line 'THEP (- x hw) (+ top d) x (+ top d))
    (pcnen:line 'THEP x (+ top d) (+ x hw) (+ top d)))
  (if atapex
    (progn
      (foreach k '(1.0 -1.0)
        (pcnen:line 'THEP (+ x (* k hw)) (+ top 10.0)
                    (+ x (* k (+ hw (* 500.0 (/ s nn))))) (+ top 10.0 (/ 500.0 nn)))
        (pcnen:rect 'THEP (+ x (* k 10.0)) (+ top 263.0) (+ x (* k 160.0)) (+ top 273.0)))
      (pcnen:rect 'THEP (- x 10.0) (- top 20.0) (+ x 10.0) (+ top 577.0))
      (pcnen:line 'THEP x (- top 20.0) x (+ top 577.0))))
  (if (> top 1600.0) (pcnen:isec x (- top 325.0))))

;; ---------------- noc gio ----------------
(defun pcnen:vent (cx w vt h1 sl sr / k p q side rst)
  (setq k (/ w 2992.0))
  ;; diem (dx dy) so voi (cx, dinh noc gio); side = -1 trai, 1 phai
  (defun p (dx dy) (list (+ cx (* side k dx)) (+ vt dy)))
  (defun rst (x) (+ h1 (if (< x cx) (* x sl) (* (- pcnen:*wd* x) sr)) -201.5))
  (setq side -1.0)
  (pcnen:pl 'NETMAI T
    (append (mapcar '(lambda (a) (p (car a) (cadr a)))
              '((1407.9 -944.4) (1496.1 -503.2) (1339.2 -267.8) (0.0 0.0)))
            (progn (setq side 1.0) nil)
            (mapcar '(lambda (a) (p (car a) (cadr a)))
              '((1339.2 -267.8) (1496.1 -503.2) (1407.9 -944.4) (1358.8 -934.6) (1447.1 -493.4) (1329.4 -316.9) (0.0 -51.0)))
            (progn (setq side -1.0) nil)
            (mapcar '(lambda (a) (p (car a) (cadr a)))
              '((1329.4 -316.9) (1447.1 -493.4) (1358.8 -934.6)))))
  (foreach side '(-1.0 1.0)
    (pcnen:pl 'THEP nil (mapcar '(lambda (a) (p (car a) (cadr a)))
                          '((10.0 -155.0) (1358.8 -424.7) (1260.8 -915.0) (1162.7 -895.4) (1241.2 -503.2) (10.0 -257.0))))
    (foreach a '((760.4 929.5 -451.0) (860.0 1027.6 -470.7))
      (setq q (p (car a) 0.0))
      (pcnen:line 'THEP (car q) (rst (car q)) (car (p (cadr a) 0.0)) (+ vt (caddr a))))
    (pcnen:line 'THEP (car (p 919.9 0.0)) (- vt 449.1) (car (p 1037.6 0.0)) (- vt 472.6))
    (foreach a '((919.9 -449.1) (1037.6 -472.6))
      (pcnen:line 'THEP (car (p (car a) 0.0)) (+ vt (cadr a)) (car (p (- (car a) 2.0) 0.0)) (+ vt (cadr a) -10.0)))
    ;; xa go noc gio: 3 cai tren mai + 1 cai vach
    (foreach a '((185.0 -139.0) (722.0 -246.0) (1259.0 -354.0))
      (pcnen:ins "xgm" 'PURLIN (car (p (car a) 0.0)) (+ vt (cadr a))
                 (* side -0.5) 0.5 (* side -0.197396) T))
    (pcnen:ins "xgm" 'PURLIN (car (p 1330.0 0.0)) (- vt 825.0)
               (* side -0.5) 0.5 (if (> side 0) 4.51499 1.76819) T))
  (pcnen:rect 'THEP (- cx 10.0) (- vt 265.0) (+ cx 10.0) (- vt 143.0))
  (pcnen:line 'THEP cx (- vt 265.0) cx (- vt 143.0)))

;; ---------------- truc, cao do, kich thuoc ----------------
(defun pcnen:frame (wd h1 h2 vt grids / wh wt top y0 lv pts a b o)
  (setq wh (pcnen:num "NenWallH") wt (pcnen:num "NenWallT")
        top (if vt vt h2))
  (pcnen:line 'TUONG -1000.0 0.0 (+ wd 1000.0) 0.0)
  (pcnen:pl 'TUONG nil (list (list -1000.0 -100.0) (list (+ wd 1000.0) -100.0)))
  (setq lv (append (list 0.0 wh h1 h2) (if vt (list vt))))
  (foreach y lv (pcnen:line 'TRUC -1000.0 y (+ wd 1000.0) y))
  (foreach g grids
    (pcnen:line 'TRUC (cdr g) -1100.0 (cdr g) (+ top 1000.0))
    (setq o (pcnen:ins "AXIS" 'KYHIEU (cdr g) -6034.0 150.0 150.0 0.0 nil))
    (pcnen:att o "GRID NAME" (car g)))
  (foreach x (list wt (- wd wt)) (pcnen:line 'TRUC x -1100.0 x (+ top 1000.0)))
  (foreach y lv
    (setq o (pcnen:ins "COS-ELE & SEC" 'KYHIEU (+ wd 7394.0) y -130.68 130.68 0.0 nil))
    (pcnen:att o "COS-VEF" (pcnen:elev y))
    (pcnen:unmirror o))
  ;; chuoi kich thuoc duoi
  (setq pts (list wt 0.0 wd (- wd wt)))
  (foreach g grids (if (and (> (cdr g) (+ wt 1.0)) (< (cdr g) (- wd wt 1.0))) (setq pts (cons (cdr g) pts))))
  (setq pts (vl-sort pts '<) a (car pts))
  (foreach b (cdr pts) (pcnen:dim a -1100.0 b -1100.0 a -2650.0 0.0) (setq a b))
  (pcnen:dim 0.0 -1100.0 wd -1100.0 0.0 -4350.0 0.0)
  ;; chuoi cao do 2 ben
  (foreach side (list (list -1000.0 -1.0 0.0 (pcnen:num "NenLevel")) (list (+ wd 1000.0) 1.0 wd wh))
    (foreach c (list (list (if (= (cadr side) -1.0) 2264.0 2140.0)
                           (append (list 0.0 (cadddr side) h1 h2) (if vt (list vt))))
                     (list (if (= (cadr side) -1.0) 3764.0 3640.0) (list 0.0 h1 top))
                     (list (if (= (cadr side) -1.0) 5264.0 5140.0) (list 0.0 top)))
      (setq pts (vl-sort (cadr c) '<) a (car pts))
      (foreach b (cdr pts)
        (pcnen:dim (car side) a (car side) b (+ (caddr side) (* (cadr side) (car c))) a (/ pi 2.0))
        (setq a b)))))

;; ---------------- doc mat bang: cot (layer Col), truc (block AXIS), noc gio (Ridge) ----------------
;; geo = (B xp t1 m u): x tren mat cat = (p - m).u - t1
(defun pcnen:proj (p geo / m u)
  (setq m (nth 3 geo) u (nth 4 geo))
  (- (+ (* (- (car p) (car m)) (car u)) (* (- (cadr p) (cadr m)) (cadr u))) (caddr geo)))

(defun pcnen:inwin (p w pad)
  (or (null w)
      (and (>= (car p) (- (car w) pad)) (<= (car p) (+ (caddr w) pad))
           (>= (cadr p) (- (cadr w) pad)) (<= (cadr p) (+ (cadddr w) pad)))))

(defun pcnen:uniq (lst tol / out)
  (foreach x (vl-sort lst '<) (if (or (null out) (> (- x (car out)) tol)) (setq out (cons x out))))
  (reverse out))

(defun pcnen:cols (geo w wd / lay ss i mn mx c x out)
  (if (and geo (setq lay (pcnen:regr "Col"))
           (setq ss (ssget "_X" (list (cons 8 (vl-string-translate "|" "," lay)) (cons 410 (getvar "CTAB"))))))
    (repeat (setq i (sslength ss))
      (setq i (1- i))
      (if (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-GetBoundingBox (list (vlax-ename->vla-object (ssname ss i)) 'mn 'mx))))
        (progn
          (setq c (mapcar '(lambda (a b) (/ (+ a b) 2.0)) (vlax-safearray->list mn) (vlax-safearray->list mx))
                x (pcnen:proj c geo))
          (if (and (pcnen:inwin c w 0.0) (> x 1500.0) (< x (- wd 1500.0))) (setq out (cons x out)))))))
  (pcnen:uniq out 1500.0))

(defun pcnen:axes (geo w wd / ss i en o name p x out)
  (if (and geo (setq ss (ssget "_X" (list '(0 . "INSERT") '(2 . "AXIS") (cons 410 (getvar "CTAB"))))))
    (repeat (setq i (sslength ss))
      (setq i (1- i) en (ssname ss i) o (vlax-ename->vla-object en)
            p (cdr (assoc 10 (entget en))) x (pcnen:proj p geo) name nil)
      (if (= (vla-get-HasAttributes o) :vlax-true)
        (foreach a (vlax-invoke o 'GetAttributes)
          (if (= (strcase (vla-get-TagString a)) "GRID NAME") (setq name (vla-get-TextString a)))))
      (if (and name (pcnen:inwin p w 15000.0) (> x -500.0) (< x (+ wd 500.0))
               (not (assoc name out))
               (not (vl-some '(lambda (g) (< (abs (- (cdr g) x)) 500.0)) out)))
        (setq out (cons (cons name x) out)))))
  (vl-sort out '(lambda (a b) (< (cdr a) (cdr b)))))

(defun pcnen:ventw (geo w wd vseg / lay ss i en d pts a b m u sa sb ts x)
  (cond
    (vseg (list (/ (+ (car vseg) (cadr vseg)) 2.0) (- (cadr vseg) (car vseg)) "hinh mat cat cua tool"))
    (T
     (if (and geo (setq lay (pcnen:regr "Ridge"))
              (setq ss (ssget "_X" (list '(0 . "LINE,LWPOLYLINE") (cons 8 (vl-string-translate "|" "," lay))
                                         (cons 410 (getvar "CTAB"))))))
       (progn
         (setq m (nth 3 geo) u (nth 4 geo))
         (repeat (setq i (sslength ss))
           (setq i (1- i) d (entget (ssname ss i)) pts nil)
           (if (= (cdr (assoc 0 d)) "LINE")
             (setq pts (list (cdr (assoc 10 d)) (cdr (assoc 11 d))))
             (progn
               (foreach g d (if (= (car g) 10) (setq pts (append pts (list (cdr g))))))
               (if (= 1 (logand 1 (cdr (assoc 70 d)))) (setq pts (append pts (list (car pts)))))))
           (setq a (car pts))
           (foreach b (cdr pts)
             (setq sa (- (* (car u) (- (cadr a) (cadr m))) (* (cadr u) (- (car a) (car m))))
                   sb (- (* (car u) (- (cadr b) (cadr m))) (* (cadr u) (- (car b) (car m)))))
             (if (and (<= (* sa sb) 0.0) (> (abs (- sa sb)) 1e-9))
               (progn
                 (setq x (pcnen:proj (mapcar '(lambda (p q) (+ p (* (/ sa (- sa sb)) (- q p))))
                                             (list (car a) (cadr a)) (list (car b) (cadr b))) geo))
                 (if (and (> x 1.0) (< x (- wd 1.0)) (pcnen:inwin a w 0.0)) (setq ts (cons x ts)))))
             (setq a b)))))
     (if (and ts (> (- (apply 'max ts) (apply 'min ts)) 100.0))
       (list (/ (+ (apply 'max ts) (apply 'min ts)) 2.0) (- (apply 'max ts) (apply 'min ts)) "layer NOC GIO")
       (list nil (pcnen:num "NenVentW") "mac dinh - khong do duoc tren mat bang")))))

;; ---------------- diem vao ----------------
;; pt = goc trai-duoi (UCS), geo = (B xp t1 m u) hoac nil, vseg = (xl xr ...) noc gio cua tool hoac nil
(defun pcnen:hook (pt wd xp h1 h2 geo vseg / w miss vt v cx vw cols grids n i names mid mark r doc e)
  (setq w (if (boundp '*xsec:win*) *xsec:win*))
  ;; block ban ve chua co thi nap tu thu vien cua tool (PC_ThuVien.dwg); tra ve ten VAN THIEU
  (setq miss '("xgm" "xg1" "AXIS" "COS-ELE & SEC"))
  (if (boundp 'xlib:load)
    (progn (xlib:reset) (setq miss (xlib:load miss)))
    (setq miss (vl-remove-if '(lambda (b) (tblsearch "BLOCK" b)) miss)))
  (cond
    ((= (pcnen:regr "NenOn") "0") nil)
    ((and *rb:un* (/= *rb:un* "mm")) (princ "\n[PCNEN] Chi ho tro ban ve don vi mm - bo qua nen.") nil)
    (miss (princ "\n[PCNEN] Ban ve va thu vien deu thieu block: ")
          (foreach b miss (princ (strcat "\"" b "\" ")))
          (princ "- khong ve nen.") nil)
    (T
     (setq pcnen:*pt* pt pcnen:*wd* wd pcnen:*h1* h1)
     ;; noc gio
     (setq v (pcnen:regr "XSpkVentTop") vt (if v (distof (vl-string-translate "," "." v) 2)))
     (if (or (null vt) (<= vt h2) (= (pcnen:regr "XSpkRoofMode") "GABLE")) (setq vt nil))
     (if vt
       (progn
         (setq v (pcnen:ventw geo w wd vseg) cx (cond ((car v)) (T xp)) vw (cadr v))
         (princ (strcat "\n[PCNEN] Noc gio: rong " (rtos vw 2 0) " (nguon: " (caddr v) "), dinh " (rtos vt 2 0) "."))))
     ;; cot giua + truc
     (setq cols (pcnen:cols geo w wd) grids (pcnen:axes geo w wd))
     (if cols
       (princ (strcat "\n[PCNEN] Cot giua: " (itoa (length cols)) " (nguon: layer TRU)."))
       (progn
         (initget 6)
         (setq n (getint "\n[PCNEN] Khong doc duoc cot tu layer TRU. So nhip cua khung <2>: "))
         (if (null n) (setq n 2))
         (setq i 1)
         (while (< i n) (setq cols (append cols (list (* i (/ wd n)))) i (1+ i)))))
     (if (< (length grids) 2)
       (progn
         (setq grids nil i 65 names (append (list 0.0) cols (list wd)))
         (foreach x names (setq grids (append grids (list (cons (chr i) x))) i (1+ i)))
         (princ "\n[PCNEN] Truc: khong doc duoc block AXIS -> dat ten A, B, C... theo cot."))
       (princ (strcat "\n[PCNEN] Truc: " (itoa (length grids)) " (nguon: block AXIS).")))
     ;; ve: loi giua chung thi xoa het phan nen vua ve
     (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) mark (entlast))
     (vla-StartUndoMark doc)
     (setq r (vl-catch-all-apply
               '(lambda ()
                  (setq mid (vl-some '(lambda (c) (< (abs (- c xp)) 500.0)) cols))
                  (setq pcnen:*s* (/ (- h2 h1) xp))
                  (pcnen:half xp nil vt mid)
                  (setq pcnen:*s* (/ (- h2 h1) (- wd xp)))
                  (pcnen:half (- wd xp) T vt mid)
                  (foreach c cols
                    (setq pcnen:*s* (/ (- h2 h1) (if (<= c xp) xp (- wd xp))))
                    (pcnen:midcol c (- (+ h1 (* pcnen:*s* (- (if (<= c xp) c (- wd c)) (/ (pcnen:num "NenColTop") 2.0))))
                                       201.5 (pcnen:num "NenRafD"))
                                  (< (abs (- c xp)) 500.0)))
                  (if vt (pcnen:vent cx vw vt h1 (/ (- h2 h1) xp) (/ (- h2 h1) (- wd xp))))
                  (pcnen:frame wd h1 h2 vt grids))))
     (if (vl-catch-all-error-p r)
       (progn
         (setq e (if mark (entnext mark) (entnext)))
         (while e
           (if (not (member (cdr (assoc 0 (entget e))) '("ATTRIB" "SEQEND" "VERTEX"))) (entdel e))
           (setq e (entnext e)))
         (princ (strcat "\n[PCNEN] Loi: " (vl-catch-all-error-message r) " - da xoa phan nen ve do.")))
       (princ "\n[PCNEN] Da ve nen kien truc."))
     (vla-EndUndoMark doc)
     (not (vl-catch-all-error-p r))))
)

;; lenh chay rieng: chi ve nen (dung chung chieu cao da nhap trong tool)
(defun c:PCNEN ( / h1 h2 g pt old r)
  (cond
    ((and *pc:kind* (/= *pc:kind* "XUONG")) (princ "\nPCNEN chi dung cho NHA XUONG / KHO."))
    ((null xsec:geom) (princ "\nHay nap PC_Shared.lsp truoc."))
    ((rb:need "PCNEN - Nen mat cat" '(("Wall" "L" "Layer TUONG BAO") ("Apex" "L" "Layer DINH MAI")))
     (kb:load)
     (if (null *rb:un*) (setq *rb:un* "mm"))     ; chay PCNEN rieng: don vi chua duoc khoi tao
     (setq h1 (pcnen:regr "UI_xsec_secH1") h2 (pcnen:regr "UI_xsec_secH2")
           h1 (if h1 (distof h1 2)) h2 (if h2 (distof h2 2)))
     (if (null h1) (setq h1 (getdist "\nChieu cao den diem mai (mm): ")))
     (if (null h2) (setq h2 (getdist "\nChieu cao den dinh mai (mm): ")))
     (cond
       ((not (and h1 h2 (> h2 h1 0.0))) (princ "\n[PCNEN] Chieu cao khong hop le."))
       (T
        (if (null *xsec:win*) (setq *xsec:win* (rb:pickwin)))
        (if (and *xsec:win*
                 (progn (setq g (vl-catch-all-apply 'xsec:geom
                                  (list *xsec:win*
                                        (vl-remove "" (dr:split *rb:lw* "|"))
                                        (vl-remove "" (dr:split *rb:la* "|")))))
                        (if (vl-catch-all-error-p g)
                          (princ (strcat "\n[PCNEN] Loi nhan dien mat bang: " (vl-catch-all-error-message g))))
                        (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
                        (and g (not (vl-catch-all-error-p g))))
                 (setq pt (getpoint "\nDiem dat goc TRAI-DUOI (cos san): ")))
          (progn
            (setq old (pcnen:regr "NenOn"))
            (if (= old "0") (princ "\n[PCNEN] O \"Ve nen kien truc\" dang tat - lenh PCNEN van ve."))
            (vl-registry-write "HKEY_CURRENT_USER\\Software\\RAIBLOCK" "NenOn" "1")
            (setq r (vl-catch-all-apply 'pcnen:hook (list pt (car g) (cadr g) h1 h2 g nil)))
            (if (vl-catch-all-error-p r)
              (princ (strcat "\n[PCNEN] Loi khi ve nen: " (vl-catch-all-error-message r))))
            (if old (vl-registry-write "HKEY_CURRENT_USER\\Software\\RAIBLOCK" "NenOn" old))))))))
  (princ))

(princ "\n[PCNEN] Da nap module nen mat cat. Lenh: PCNEN")
(princ)
