;;; ====================================================================
;;; PC_CongCong.lsp - BO PC cho NHA CONG CONG (tach tu PC_All.lsp, hanh vi nhu ban goc voi *wr:pub* = "1")
;;;   [SUA] Quy tac khu vuc: polyline KHEP KIN layer TUONG HANH LANG / TUONG PHONG = 1 gian phong doc lap; layer TUONG BAO bo qua.
;;;   Module (thu tu nap): PC_Core -> PC_Rai -> PCCC -> PCBC -> PCEX -> PCDIM
;;;   Phu thuoc: PC_Shared.lsp (khai bao, registry, rb:need, rb:req).
;;;   Nap cung PC_Xuong.lsp / PC_CongCong.lsp (cung ten ham / ten lenh): file nay chi "chup" bo ham cua no (pc:snap);
;;;   loai nao dang chay do pc:use quyet dinh (PCXUONG | PCCONGCONG | PCLOAI | giao dien DTPTOOL).
;;;   Nap file nay KHONG doi loai dang chay.
;;;   Sua 1 phan: tim dong ';;;@@@ BEGIN MODULE <ten>' roi sua BEN TRONG khoi do. Sua xong nap lai (PCLOAD).
;;;   Neu nap loi, go !*pc:loading* tren command line de biet module dang nap khi loi.
;;; ====================================================================
(vl-load-com)
(setq *pc:loading* "PC_CongCong.lsp")
;; chua co PC_Shared thi nap (PC_Shared khong nap lai file loai trong luc nay, tranh de quy)
(if (null *pc:shared*)
  (progn
    (setq *pc:noauto* T)
    (vl-catch-all-apply 'load (list (if *rb:dir* (strcat *rb:dir* "PC_Shared.lsp") (cond ((findfile "PC_Shared.lsp")) (T "PC_Shared.lsp")))))
    (setq *pc:noauto* nil)))
(if (null *pc:shared*) (princ "\n[PC] CANH BAO: chua nap PC_Shared.lsp - hay nap PC_Shared.lsp (se tu nap ca 3 file)"))

;;;@@@ BEGIN MODULE PC_Core @@@



(setq *pc:loading* "PC_Core")



;; ---------------- undo an toan (khong dung command) ----------------
(vl-load-com)


(defun rb:ubegin ()
  (vl-catch-all-apply
    '(lambda () (vla-StartUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))))
)

(defun rb:uend ()
  (vl-catch-all-apply
    '(lambda () (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))))
)


;; ---------------- ham toan hoc ----------------
(defun rb:dot (a b)
  (+ (* (car a) (car b)) (* (cadr a) (cadr b)))
)


;; Lam tron LEN boi so cua stp
(defun rb:ceil (x stp / q c)
  (setq q (/ x stp) c (fix q))
  (if (< c (- q 1e-6)) (setq c (1+ c)))
  (* c stp)
)


;; Lam tron XUONG boi so cua stp
(defun rb:floor (x stp / q c)
  (setq q (/ x stp) c (fix q))
  (if (<= (+ c 1) (+ q 1e-6)) (setq c (1+ c)))
  (* c stp)
)


;; Khong nhon: n dau phun, khoang cach s = boi so cua stp, s <= mx.
;; Dau phun doi xung, phan le dua ra cach tuong: w = (len-(n-1)*s)/2 <= s/2
(defun rb:even0 (len mx stp / n s w i lst ok)
  (setq n (fix (/ len mx)))
  (if (< (* n mx) (- len 1e-6)) (setq n (1+ n)))
  (if (< n 1) (setq n 1))
  (if (= n 1)
    (list (/ len 2.0))
    (progn
      (while (not ok)
        (setq s (rb:ceil (/ len n) stp))
        (cond
          ((> s (+ mx 1e-6)) (setq n (1+ n)))
          ((> (* (1- n) s) (+ len 1e-6))
           (setq s (rb:floor (/ len (1- n)) stp) ok T))
          (T (setq ok T))
        )
      )
      (setq w (/ (- len (* (1- n) s)) 2.0) i 0)
      (repeat n
        (setq lst (cons (+ w (* i s)) lst))
        (setq i (1+ i))
      )
      (reverse lst)
    )
  )
)


;; Tu 1 hang/dau phun o mep, rai ra tuong quang duong r:
;; chon so hang k nho nhat va khoang cach s (boi so stp, <= mx) sao cho
;; cach tuong w = r - k*s <= s/2.  Tra ve (k . s)
(defun rb:ext0 (r mx stp / k s ok res)
  (setq k 0)
  (while (not ok)
    (setq s (rb:ceil (/ r (+ k 0.5)) stp))
    (cond
      ((and (<= s (+ mx 1e-6)) (<= (* k s) (+ r 1e-6)))
       (setq res (cons k s) ok T))
      ((> k 500)
       (setq res (cons k (rb:floor (/ r (+ k 0.5)) stp)) ok T))
      (T (setq k (1+ k)))
    )
  )
  res
)


;; ---------------- DAU BAO CHAY: ham bo tri bo sung ----------------
;; *rb:wmax* (nil = quy tac cach tuong <= 1/2 khoang cach) ; co gia tri = mai doc:
;; khoang cach toi tuong toi da la wmax (khong can <= 1/2 khoang cach)
(defun rb:evenw (len mx wmax stp / n s smin smax w i lst)
  (setq n 1)
  (while (and (< n 2000)
              (if (= n 1)
                (> (/ len 2.0) (+ wmax 1e-6))
                (> (/ (- len (* 2.0 wmax)) (1- n)) (+ mx 1e-6))))
    (setq n (1+ n)))
  (if (= n 1)
    (list (/ len 2.0))
    (progn
      (setq smin (max 0.0 (/ (- len (* 2.0 wmax)) (1- n)))
            smax (min mx (/ len (1- n)))
            s (rb:ceil (/ len n) stp))
      (if (< s smin) (setq s (rb:ceil smin stp)))
      (if (> s (+ smax 1e-6)) (setq s (rb:floor smax stp)))
      (if (< s smin) (setq s smax))
      (setq w (/ (- len (* (1- n) s)) 2.0) i 0 lst nil)
      (repeat n
        (setq lst (cons (+ w (* i s)) lst) i (1+ i)))
      (reverse lst)
    )
  )
)


(defun rb:extw (r mx wmax stp / k s smin smax)
  (if (<= r (+ wmax 1e-6))
    (cons 0 mx)
    (progn
      (setq k (fix (/ (- r wmax) mx)))
      (if (< (* k mx) (- (- r wmax) 1e-6)) (setq k (1+ k)))
      (if (< k 1) (setq k 1))
      (setq smin (/ (- r wmax) k)
            smax (min mx (/ r k))
            s (rb:ceil (/ r (+ k 0.5)) stp))
      (if (< s smin) (setq s (rb:ceil smin stp)))
      (if (> s (+ smax 1e-6)) (setq s (rb:floor smax stp)))
      (if (< s smin) (setq s smax))
      (cons k s)
    )
  )
)


(defun rb:even (len mx stp)
  (if *rb:wmax* (rb:evenw len mx *rb:wmax* stp) (rb:even0 len mx stp))
)

(defun rb:ext (r mx stp)
  (if *rb:wmax* (rb:extw r mx *rb:wmax* stp) (rb:ext0 r mx stp))
)


;; khoang cach "hieu dung" lon nhat giua cac dau (tinh ca 2 lan khoang cach toi tuong)
(defun rb:effmax (lst len / m prev x)
  (if (null lst)
    len
    (progn
      (setq m (* 2.0 (car lst)) prev (car lst))
      (foreach x (cdr lst)
        (setq m (max m (- x prev)) prev x))
      (max m (* 2.0 (- len prev)))
    )
  )
)


;; che do ve: nil/"SPK" = dau phun, "FLAT" = dau bao khoi mai phang, "SLOPE" = mai doc
(defun rb:det () (if (member *rb:mode* '("FLAT" "SLOPE")) T nil))

(defun rb:dget (k) (cdr (assoc (strcat *rb:mode* "-" k) *rb:dp*)))

(defun rb:dset (k v / key)
  (setq key (strcat *rb:mode* "-" k))
  (setq *rb:dp* (if (assoc key *rb:dp*)
                  (subst (cons key v) (assoc key *rb:dp*) *rb:dp*)
                  (cons (cons key v) *rb:dp*)))
)


;; Bo tri 1 phuong, do dai len (0..len).
;; iv = nil          : khong nhon, chia deu doi xung
;; iv = (lo . hi)    : khoang cua polyline nhon (toa do tu 0..len)
;;   - be rong <= mx : nhon nho, 1 dau phun o TAM nhon
;;   - be rong >  mx : rai trong nhon (boi so stp, <= mx), doi xung quanh tam
;;   - sau do rai ra 2 ben toi tuong
(defun rb:lay (len mx stp iv / lo hi wn c n sn i inner edge ksl ksr k s j lft rgt)
  (if (null iv)
    (rb:even len mx stp)
    (progn
      (setq lo (car iv) hi (cdr iv) wn (- hi lo) c (/ (+ lo hi) 2.0))
      (if (>= wn (- len 1e-6))
        (rb:even len mx stp)
        (progn
          (cond
            ;; dau bao: nhon hep (< be rong toi thieu) -> 2 dau o 2 BEN BIEN duoi nhon
            ((and *rb:detm* *rb:ridgew* (< wn *rb:ridgew*))
             (setq inner (if (< wn (* 0.01 mx)) (list c) (list lo hi))
                   edge (/ wn 2.0)))
            ((<= wn mx)
             (setq inner (list c) edge 0.0))
            (T
            (progn
              (setq n (fix (/ wn mx)))
              (if (< (* n mx) (- wn 1e-6)) (setq n (1+ n)))
              (setq sn (rb:floor (/ wn n) stp) i 0 inner nil)
              (repeat (1+ n)
                (setq inner (cons (+ c (* (- i (/ n 2.0)) sn)) inner))
                (setq i (1+ i)))
              (setq inner (reverse inner)
                    edge  (/ (* n sn) 2.0))
            )
            )
          )
          (setq ksl (rb:ext (- c edge) mx stp)
                ksr (rb:ext (- len (+ c edge)) mx stp))
          (setq k (car ksl) s (cdr ksl) j 1 lft nil)
          (repeat k
            (setq lft (cons (- (- c edge) (* j s)) lft))
            (setq j (1+ j)))
          (setq k (car ksr) s (cdr ksr) j 1 rgt nil)
          (repeat k
            (setq rgt (cons (+ (+ c edge) (* j s)) rgt))
            (setq j (1+ j)))
          (append lft inner (reverse rgt))
        )
      )
    )
  )
)


;; Chuoi cac khoang cach khac nhau giua cac phan tu cua lst
(defun rb:gaps (lst / out s)
  (while (cdr lst)
    (setq s (rtos (- (cadr lst) (car lst)) 2 0))
    (if (not (member s out)) (setq out (append out (list s))))
    (setq lst (cdr lst))
  )
  (if out
    (apply 'strcat (mapcar '(lambda (x) (strcat x "  ")) out))
    "-"
  )
)


;; ---------------- hinh hoc polyline ----------------
;; Cac dinh (WCS) cua LWPOLYLINE / POLYLINE
(defun rb:polypts (en / ed typ el x pts e2 ed2)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LWPOLYLINE")
     (setq el (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0))
     (foreach x ed
       (if (= (car x) 10)
         (setq pts (cons (trans (list (cadr x) (caddr x) el) en 0) pts))))
     (reverse pts))
    ((= typ "POLYLINE")
     (setq e2 (entnext en))
     (while (and e2 (= (cdr (assoc 0 (setq ed2 (entget e2)))) "VERTEX"))
       (if (zerop (logand 16 (cdr (assoc 70 ed2))))
         (setq pts (cons (trans (cdr (assoc 10 ed2)) en 0) pts)))
       (setq e2 (entnext e2)))
     (reverse pts))
  )
)


;; ---- POLYLINE CO CUNG (bulge): chia cung thanh cac doan ~10 do ----
;; rb:polypts bo qua bulge nen vung tuong cong bi thay bang day cung. rb:wpts dung rieng cho vung TUONG
;; (rai dau phun / dau bao); polyline khong co cung tra ve dung nhu rb:polypts.
(defun rb:arcpts (p q bg / dx dy d k cx cy th a0 r n i out)
  (setq dx (- (car q) (car p)) dy (- (cadr q) (cadr p)) d (sqrt (+ (* dx dx) (* dy dy))))
  (if (or (< d 1e-9) (< (abs bg) 1e-6))
    nil
    (progn
      (setq k  (* (/ d 2.0) (/ (- 1.0 (* bg bg)) (* 2.0 bg)))
            cx (+ (/ (+ (car p) (car q)) 2.0) (* (/ (- dy) d) k))
            cy (+ (/ (+ (cadr p) (cadr q)) 2.0) (* (/ dx d) k))
            th (* 4.0 (atan bg))
            a0 (atan (- (cadr p) cy) (- (car p) cx))
            r  (distance (list cx cy) (list (car p) (cadr p)))
            n  (max 1 (fix (+ 0.999 (/ (abs th) (/ pi 18.0)))))
            i 1 out nil)
      (while (< i n)
        (setq out (cons (list (+ cx (* r (cos (+ a0 (* th (/ (float i) n))))))
                              (+ cy (* r (sin (+ a0 (* th (/ (float i) n)))))))
                        out)
              i (1+ i)))
      (reverse out)))
)

(defun rb:expbulge (vs cl / out n i v nx a)
  (setq out nil n (length vs) i 0)
  (foreach v vs
    (setq out (cons (list (car v) (cadr v)) out))
    (setq nx (cond ((< (1+ i) n) (nth (1+ i) vs)) (cl (car vs)) (T nil)))
    (if (and nx (> (abs (caddr v)) 1e-6))
      (foreach a (rb:arcpts v nx (caddr v)) (setq out (cons a out))))
    (setq i (1+ i)))
  (reverse out)
)

(defun rb:wpts (en / ed typ el vs cl e2 ed2 hasb x)
  (setq ed (entget en) typ (cdr (assoc 0 ed)) vs nil hasb nil)
  (cond
    ((= typ "LWPOLYLINE")
     (setq el (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
           cl (and (assoc 70 ed) (= 1 (logand 1 (cdr (assoc 70 ed))))))
     (foreach x ed
       (cond
         ((= (car x) 10) (setq vs (cons (list (cadr x) (caddr x) 0.0) vs)))
         ((and (= (car x) 42) vs)
          (if (> (abs (cdr x)) 1e-6) (setq hasb T))
          (setq vs (cons (list (car (car vs)) (cadr (car vs)) (cdr x)) (cdr vs))))))
     (if hasb
       (mapcar '(lambda (q) (trans (list (car q) (cadr q) el) en 0)) (rb:expbulge (reverse vs) cl))
       (rb:polypts en)))
    ((= typ "POLYLINE")
     (setq cl (and (assoc 70 ed) (= 1 (logand 1 (cdr (assoc 70 ed))))) el 0.0)
     (setq e2 (entnext en))
     (while (and e2 (= (cdr (assoc 0 (setq ed2 (entget e2)))) "VERTEX"))
       (if (zerop (logand 16 (cdr (assoc 70 ed2))))
         (progn
           (if (null vs) (setq el (if (caddr (cdr (assoc 10 ed2))) (caddr (cdr (assoc 10 ed2))) 0.0)))
           (setq vs (cons (list (cadr (assoc 10 ed2)) (caddr (assoc 10 ed2))
                                (if (assoc 42 ed2) (cdr (assoc 42 ed2)) 0.0))
                          vs))
           (if (and (assoc 42 ed2) (> (abs (cdr (assoc 42 ed2))) 1e-6)) (setq hasb T))))
       (setq e2 (entnext e2)))
     (if hasb
       (mapcar '(lambda (q) (trans (list (car q) (cadr q) el) en 0)) (rb:expbulge (reverse vs) cl))
       (rb:polypts en)))
  )
)


;; Khoang cach tu diem p den doan a-b (2D)
(defun rb:dseg (p a b / dx dy l2 tt)
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a))
        l2 (+ (* dx dx) (* dy dy)))
  (if (< l2 1e-12)
    (distance (list (car p) (cadr p)) (list (car a) (cadr a)))
    (progn
      (setq tt (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2))
      (setq tt (max 0.0 (min 1.0 tt)))
      (distance (list (car p) (cadr p))
                (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy))))
    )
  )
)


;; Diem p co nam TRONG (hoac tren canh) da giac pts khong (2D)
(defun rb:inpoly (p pts tol / a b ins xi on)
  (setq a (last pts) ins nil on nil)
  (foreach b pts
    (if (< (rb:dseg p a b) tol) (setq on T))
    (if (not (eq (> (cadr a) (cadr p)) (> (cadr b) (cadr p))))
      (progn
        (setq xi (+ (car a)
                    (/ (* (- (cadr p) (cadr a)) (- (car b) (car a)))
                       (- (cadr b) (cadr a)))))
        (if (< (car p) xi) (setq ins (not ins)))
      )
    )
    (setq a b)
  )
  (or on ins)
)


;; He truc (u v) theo canh dai nhat cua da giac, quy ve gan phuong ngang
(defun rb:frame (pts / a b l bl best ang)
  (setq a (last pts) bl -1.0 best (list 1.0 0.0))
  (foreach b pts
    (setq l (distance a b))
    (if (> l (+ bl 1e-9))
      (setq bl l best (list (- (car b) (car a)) (- (cadr b) (cadr a)))))
    (setq a b)
  )
  (setq ang (atan (cadr best) (car best)))
  (while (>= ang (/ pi 4.0)) (setq ang (- ang (/ pi 2.0))))
  (while (< ang (- (/ pi 4.0))) (setq ang (+ ang (/ pi 2.0))))
  (if (< (abs ang) 1e-9) (setq ang 0.0))
  (list (list (cos ang) (sin ang))
        (list (- (sin ang)) (cos ang)))
)
   ; mac dinh BAT: loi se in call stack
(defun pc:bt ()
  (if *pc:debug* (vl-catch-all-apply 'vl-bt nil))
)


;; (nth i lst) an toan: mot so CAD bao loi "consp nil" khi lst = nil, nen tra ve nil neu lst rong
(defun rb:nth (i lst) (if (and lst (listp lst)) (nth i lst) nil))


;; ---------------- LOAI DAU PHUN: HUONG LEN / HUONG XUONG ----------------
;; Khai bao 2 block rieng: BlkUp (dau phun huong len), BlkDn (dau phun huong xuong).
;; Nguyen tac rai / noi ong nhu nhau, chi khac block duoc copy. Loai dang chon luu registry SpkType ("UP" | "DN").
(defun rb:spkkey (ty) (if (= ty "UP") "BlkUp" "BlkDn"))

(defun rb:spkname (ty) (rb:regr (rb:spkkey ty)))

(defun rb:spktype ( / s o)
  (setq s (rb:regr "SpkType"))
  (if (not (member s '("UP" "DN"))) (setq s "UP"))
  (setq o (if (= s "UP") "DN" "UP"))
  ;; loai dang chon chua khai bao nhung loai kia da khai bao -> dung loai kia
  (if (and (null (rb:spkname s)) (rb:spkname o)) o s)
)

(defun rb:dsc () *rb:dscv*)


;; |ti le X| hien tai cua 1 INSERT
(defun rb:blkxs (en / x)
  (setq x (cdr (assoc 41 (entget en))))
  (if (and x (> (abs x) 1e-12)) (abs x) 1.0)
)


;; He so can nhan de block en dat ti le = mau so ti le ban ve (1.0 neu giu nguyen)
(defun rb:sratio (en)
  (if *rb:dscv* (/ *rb:dscv* (rb:blkxs en)) 1.0)
)


;; Dua block en ve scale = ti le ban ve, co dinh quanh DIEM CHEN. Tra ve en
(defun rb:applysc (en / r ip)
  (if en
    (progn
      (setq r (rb:sratio en))
      (if (> (abs (- r 1.0)) 1e-9)
        (progn
          (setq ip (trans (cdr (assoc 10 (entget en))) en 0))
          (vl-catch-all-apply 'vla-scaleentity
            (list (vlax-ename->vla-object en) (vlax-3d-point ip) r))))))
  en
)


;; ============================================================
;; QUY TAC KHU VUC (nha cong cong) - theo nguyen tac cua nguoi dung:
;;   1. Polyline KHEP KIN tren layer TUONG HANH LANG (HallWall) = 1 GIAN PHONG DOC LAP (1 khu vuc).
;;   2. Polyline KHEP KIN tren layer TUONG PHONG (RoomWall)     = 1 GIAN PHONG DOC LAP (1 khu vuc).
;;   3. Layer TUONG BAO (Wall) BO QUA: khong tao khu vuc nao, khong gop vao tuong hanh lang.
;;   Polyline HO (khong khep kin) tren layer hanh lang / phong khong tao khu vuc.
;;   Moi ham lay khu vuc (rb:layerpolys / bm:layerpolys) deu di qua pc:wallset + pc:needclosed nen quy tac
;;   ap dung dong nhat cho dau phun, dau bao, beam, chuong den nut an, den bao phong, exit/su co, day, dim.
;; ============================================================
(defun pc:hall ( / h w)
  (setq h (rb:regr "HallWall") w (rb:regr "Wall"))
  (if (and h (/= h "") (or (null w) (/= (strcase h) (strcase w)))) h nil)
)

;; Polyline co KHEP KIN khong? (co co dong 70 bit 1, hoac dinh dau trung dinh cuoi)
(defun pc:closedp (en / ed pts a b)
  (setq ed (entget en))
  (cond
    ((null ed) nil)
    ((= 1 (logand 1 (if (assoc 70 ed) (cdr (assoc 70 ed)) 0))) T)
    (T
      (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) ed)))
      (if (>= (length pts) 3)
        (progn
          (setq a (car pts) b (last pts))
          (< (distance (list (car a) (cadr a)) (list (car b) (cadr b))) 1e-6))
        nil))
  )
)

;; Layer lay co phai layer KHU VUC can khep kin (TUONG HANH LANG / TUONG PHONG)?
(defun pc:needclosed (lay / h r)
  (setq h (pc:hall) r (rb:regr "RoomWall"))
  (and lay
       (or (and h (= (strcase lay) (strcase h)))
           (and r (= (strcase lay) (strcase r)))))
)

;; Tuong bao khong tao khu vuc: *pc:pubhall* khong con tac dung (quy tac tren luon ap dung)
(defun pc:pubzone (ens) ens)

;; Ten layer dung de ssget cho khu vuc "lay". lay = layer TUONG BAO -> CHI layer TUONG HANH LANG
;; (neu chua khai bao layer hanh lang -> nil: tuong bao bi bo qua, khong co khu vuc tuong bao).
(defun pc:wallset (lay / h)
  (if (and lay (rb:regr "Wall") (= (strcase lay) (strcase (rb:regr "Wall"))))
    (pc:hall)
    lay)
)


;; ============================================================
;; KHE TUONG <= NGUONG = 1 BUOC TUONG  (tien to pc:g)
;;  Khai bao o PCKHAIBAO (o tich "Coi la 1 buoc tuong" + nguong mm, registry GapOn / GapMm, mac dinh BAT, 200 mm).
;;  Ap dung cho polyline tren layer TUONG BAO, TUONG HANH LANG, TUONG PHONG:
;;   - Polyline la THANH TUONG manh (hinh chu nhat, be rong <= nguong, dai >= 2 lan be rong) KHONG phai la khu vuc:
;;     no la 1 buoc tuong. Neu thanh tuong cat ngang qua 1 polyline khac (2 dau cham / cach bien <= nguong)
;;     thi polyline do duoc TACH thanh 2 khu rieng (ben nay / ben kia tuong), moi khu la 1 polyline tam.
;;   - Polyline tuong rieng le cach nhau <= nguong da la cac khu rieng (moi polyline = 1 khu), giu nguyen.
;;  Cac chuc nang (rai, dim, day, ong, exit / su co) deu lay vung qua rb:layerpolys / bm:layerpolys nen tu dung khu moi.
;;  Polyline tam co xdata PC_NEST -> tu xoa khi ket thuc lenh (pc:nestclean / pc:rxend trong PCBC).
;; ============================================================
(setq *pc:gapdone* nil *pc:gapdrop* nil)


(defun pc:gapon () (/= (rb:regr "GapOn") "0"))


(defun pc:gapmm ( / v)
  (setq v (rb:regr "GapMm"))
  (setq v (if v (distof (vl-string-translate "," "." (vl-string-trim " " v)) 2)))
  (if (and v (> v 0.0)) v 200.0)
)


;; nguong (mm) -> don vi ban ve, theo don vi dang chon (mm / cm / m)
(defun pc:gapt ( / un fac)
  (setq un  (cond (*rb:un*) (*wr:un*) (T "mm"))
        fac (cond ((= un "mm") 1000.0) ((= un "cm") 100.0) (T 1.0)))
  (* (pc:gapmm) (/ fac 1000.0))
)


(defun pc:gpoly2d (pts) (mapcar '(lambda (p) (list (car p) (cadr p))) pts))


(defun pc:garea (pts / a q p)
  (setq a 0.0 q (last pts))
  (foreach p pts
    (setq a (+ a (- (* (car q) (cadr p)) (* (car p) (cadr q))))
          q p))
  (abs (/ a 2.0))
)


;; khoang cach tu diem p den bien da giac pl
(defun pc:gbd (p pl / a b m d)
  (setq a (last pl) m 1e99)
  (foreach b pl
    (setq d (rb:dseg p a b))
    (if (< d m) (setq m d))
    (setq a b))
  m
)


;; Polyline la THANH TUONG? (hinh chu nhat manh). Tra ve (dl dn v0 v1 u0 u1):
;;  dl = huong dai, dn = huong ngan (vector don vi), [v0,v1] = khoang theo dn, [u0,u1] = khoang theo dl; nil neu khong phai
(defun pc:gstrip (pts t0 / a b l bl d n ps pn pu0 pu1 pv0 pv1 lu lv ar)
  (setq a (last pts) bl -1.0 d nil)
  (foreach b pts
    (setq l (distance a b))
    (if (> l bl)
      (setq bl l d (list (- (car b) (car a)) (- (cadr b) (cadr a)))))
    (setq a b))
  (if (and d (> bl 1e-9))
    (progn
      (setq d  (list (/ (car d) bl) (/ (cadr d) bl))
            n  (list (- (cadr d)) (car d))
            ps (mapcar '(lambda (p) (+ (* (car p) (car d)) (* (cadr p) (cadr d)))) pts)
            pn (mapcar '(lambda (p) (+ (* (car p) (car n)) (* (cadr p) (cadr n)))) pts)
            pu0 (apply 'min ps) pu1 (apply 'max ps)
            pv0 (apply 'min pn) pv1 (apply 'max pn)
            lu (- pu1 pu0) lv (- pv1 pv0)
            ar (pc:garea pts))
      (if (and (> lu 1e-9) (> lv 1e-9)
               (>= ar (* 0.85 lu lv))
               (<= (min lu lv) (* t0 1.000001))
               (>= (max lu lv) (* 2.0 (min lu lv))))
        (if (>= lu lv)
          (list d n pv0 pv1 pu0 pu1)      ; dai theo d, ngan theo n
          (list n d pu0 pu1 pv0 pv1))     ; dai theo n, ngan theo d
        nil))
    nil)
)


;; Cat da giac pts giu phia d = sg * (n.x - c) >= 0 (Sutherland-Hodgman)
(defun pc:gclip (pts n c sg / out a b da db k)
  (setq a (last pts))
  (foreach b pts
    (setq da (* sg (- (+ (* (car n) (car a)) (* (cadr n) (cadr a))) c))
          db (* sg (- (+ (* (car n) (car b)) (* (cadr n) (cadr b))) c)))
    (cond
      ((>= db 0.0)
       (if (< da 0.0)
         (setq k (/ da (- da db))
               out (cons (list (+ (car a) (* k (- (car b) (car a))))
                               (+ (cadr a) (* k (- (cadr b) (cadr a))))) out)))
       (setq out (cons b out)))
      ((>= da 0.0)
       (setq k (/ da (- da db))
             out (cons (list (+ (car a) (* k (- (car b) (car a))))
                             (+ (cadr a) (* k (- (cadr b) (cadr a))))) out))))
    (setq a b))
  (reverse out)
)


;; bo diem trung lien tiep
(defun pc:gdedup (pts / out p)
  (foreach p pts
    (if (or (null out) (> (distance p (car out)) 1e-6))
      (setq out (cons p out))))
  (if (and (> (length out) 1) (< (distance (car out) (last out)) 1e-6))
    (setq out (cdr out)))
  (reverse out)
)


;; Thanh tuong st co cat NGANG HAN khu q khong? (diem giua nam trong q, khong sat bien; 2 dau cham bien hoac cach bien <= nguong)
(defun pc:gcross (q st t0 / dl dn v0 v1 u0 u1 vm pa pb pm e1 e2 w)
  (setq dl (car st) dn (cadr st)
        v0 (nth 2 st) v1 (nth 3 st) u0 (nth 4 st) u1 (nth 5 st)
        vm (/ (+ v0 v1) 2.0) w (- v1 v0)
        pa (list (+ (* u0 (car dl)) (* vm (car dn))) (+ (* u0 (cadr dl)) (* vm (cadr dn))))
        pb (list (+ (* u1 (car dl)) (* vm (car dn))) (+ (* u1 (cadr dl)) (* vm (cadr dn))))
        pm (list (/ (+ (car pa) (car pb)) 2.0) (/ (+ (cadr pa) (cadr pb)) 2.0))
        e1 (list (- (car pa) (* t0 1.001 (car dl))) (- (cadr pa) (* t0 1.001 (cadr dl))))
        e2 (list (+ (car pb) (* t0 1.001 (car dl))) (+ (cadr pb) (* t0 1.001 (cadr dl)))))
  (and (rb:inpoly pm q 1e-6)
       (> (pc:gbd pm q) (* 0.6 w))
       (not (rb:inpoly e1 q 1e-6))
       (not (rb:inpoly e2 q 1e-6)))
)


;; Tach khu q boi thanh tuong st -> (ben-1 ben-2) hoac nil neu 1 ben rong / qua nho
(defun pc:gsplit (q st t0 / dn v0 v1 pl pr)
  (setq dn (cadr st) v0 (nth 2 st) v1 (nth 3 st)
        pl (pc:gdedup (pc:gclip q dn v0 -1.0))
        pr (pc:gdedup (pc:gclip q dn v1 1.0)))
  (if (and (> (length pl) 2) (> (length pr) 2)
           (> (pc:garea pl) (* t0 t0)) (> (pc:garea pr) (* t0 t0)))
    (list pl pr)
    nil)
)


;; Tao polyline tam (dong, co xdata PC_NEST de tu xoa)
(defun pc:gmake (pts lay z / dat q)
  (if (null (tblsearch "APPID" "PC_NEST")) (regapp "PC_NEST"))
  (if (null *pc:nesttime*) (setq *pc:nesttime* (getvar "DATE")))
  (setq dat (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                  '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 1)
                  (cons 38 (if z z 0.0))))
  (foreach q pts
    (setq dat (append dat (list (list 10 (car q) (cadr q))))))
  (entmake (append dat (list (list -3 (list "PC_NEST" (cons 1040 (getvar "DATE")))))))
)


;; Cac layer tuong da khai bao (TUONG BAO, HANH LANG, PHONG), khong trung
(defun pc:gaplays ( / out l k)
  (foreach k '("Wall" "HallWall" "RoomWall")
    (setq l (rb:regr k))
    (if (and l (not (member (strcase l) (mapcar 'strcase out))))
      (setq out (append out (list l)))))
  out
)


;; Chay 1 LAN moi lenh (co *pc:gapdone*): tim thanh tuong manh, tach khu vuc bi cat ngang
;; *pc:gapdrop* = danh sach ename bi loai khoi danh sach khu (thanh tuong + khu goc da tach)
(defun pc:gapprep (w / lays ls l ss i en p3 pts info t0 strips e s pcs tmp q np nsplit)
  (if (and (pc:gapon) (null *pc:gapdone*))
    (progn
      (setq lays (pc:gaplays) t0 (pc:gapt) nsplit 0)
      ;; polyline nam trong block (neu co module PCBC)
      (if (boundp 'pc:nestmake)
        (foreach l lays (vl-catch-all-apply 'pc:nestmake (list l w))))
      (setq *pc:gapdone* T *pc:gapdrop* nil ls "")
      (foreach l lays
        (setq ls (strcat ls (if (= ls "") "" ",") (if (boundp 'kb:lesc) (kb:lesc l) l))))
      (if (and lays
               (setq ss (ssget "X" (list '(0 . "LWPOLYLINE,POLYLINE") (cons 8 ls)
                                         (cons 410 (getvar "CTAB"))))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) i (1+ i)
                  p3 (rb:polypts en)
                  pts (pc:gpoly2d p3))
            (if (>= (length pts) 3)
              (setq info (cons (list en pts (cdr (assoc 8 (entget en))) (caddr (car p3))) info))))
          (setq info (reverse info))
          ;; thanh tuong manh
          (foreach e info
            (if (setq s (pc:gstrip (cadr e) t0))
              (setq strips (cons (list (car e) s) strips))))
          (if strips
            (progn
              (setq *pc:gapdrop* (mapcar 'car strips))
              (foreach e info
                (if (not (assoc (car e) strips))
                  (progn
                    (setq pcs (list (cadr e)))
                    (foreach s strips
                      (setq tmp nil)
                      (foreach q pcs
                        (if (and (pc:gcross q (cadr s) t0)
                                 (setq np (pc:gsplit q (cadr s) t0)))
                          (setq tmp (append tmp np))
                          (setq tmp (append tmp (list q)))))
                      (setq pcs tmp))
                    (if (> (length pcs) 1)
                      (progn
                        (setq *pc:gapdrop* (cons (car e) *pc:gapdrop*)
                              nsplit (1+ nsplit))
                        (foreach q pcs (pc:gmake q (caddr e) (cadddr e))))))))
              (princ (strcat "\nKhe tuong <= " (rtos (pc:gapmm) 2 0) " mm: nhan " (itoa (length strips))
                             " thanh tuong manh (khong rai trong thanh tuong), tach " (itoa nsplit)
                             " khu vuc thanh cac khu rieng 2 ben tuong.")))))))
  )
  T
)


;; Danh sach ename polyline (>= nmin dinh) tren layer lay
;; (khe tuong <= nguong: thanh tuong manh bi loai, khu bi cat ngang duoc thay bang 2 khu tam - xem pc:gapprep)
(defun rb:layerpolys0 (lay nmin / ss i en lst)
  (if lay (vl-catch-all-apply 'pc:gapprep (list *rb:win*)))
  (if (and lay
           (pc:wallset lay)
           (setq ss (ssget "X" (list '(0 . "LWPOLYLINE,POLYLINE") (cons 8 (pc:wallset lay))
                                     (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (and (>= (length (rb:polypts en)) nmin) (not (member en *pc:gapdrop*))
                 (or (not (pc:needclosed (pc:wallset lay))) (pc:closedp en)))
          (setq lst (cons en lst))))
      (reverse lst)
    )
  )
)


;; ============================================================
;; POLYLINE CHUA VUNG VE  (tien to pc:)  - bien *pc:bnd*
;;  Ngoai "quet chon vung ve" (khung chu nhat) co the CHON 1 POLYLINE chua vung ve:
;;   - Chi xu ly khu vuc / thiet bi nam TRONG polyline nay.
;;   - Moi thu VE va NOI (dau phun, dau bao, chuong den nut an, den bao phong, ong noi,
;;     day noi dau bao, day nut an) KHONG duoc nam NGOAI polyline:
;;       + vi tri thiet bi nam ngoai  -> bo qua (co bao cao)
;;       + doan DAY di ra ngoai       -> tu dan lai ben trong polyline (vong qua cac goc lom)
;;       + doan ONG nam ngoai         -> cat bo phan nam ngoai
;;   - NGOAI LE: doan day KEO DAI THEM tai HOP KY THUAT (duoc phep nam ngoai).
;;   - DIM (PCDIM) KHONG bi gioi han, duoc phep nam ngoai polyline.
;;  *pc:bnd* = danh sach diem (x y) cua polyline (WCS); nil = khong dung.
;; ============================================================
(setq *pc:bnd* nil *pc:btol* 1e-6 *pc:boff* 1.0 *pc:nodes* nil)

(if (null *pc:cnt*)   (setq *pc:cnt* 0))

(if (null *pc:nfix*)  (setq *pc:nfix* 0))

(if (null *pc:nbad*)  (setq *pc:nbad* 0))

(if (null *pc:nclip*) (setq *pc:nclip* 0))


(defun pc:bbox (pts)
  (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts))
        (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts)))
)


(defun pc:lerp (a b tt)
  (list (+ (car a) (* tt (- (car b) (car a))))
        (+ (cadr a) (* tt (- (cadr b) (cadr a)))))
)


(defun pc:unit (v / l)
  (setq l (sqrt (+ (* (car v) (car v)) (* (cadr v) (cadr v)))))
  (if (> l 1e-12) (list (/ (car v) l) (/ (cadr v) l)) nil)
)


(defun pc:nthset (lst k v / out i e)
  (setq i 0 out nil)
  (foreach e lst
    (setq out (cons (if (= i k) v e) out) i (1+ i)))
  (reverse out)
)


;; Diem p (x y [z]) nam trong polyline chua vung ve (hoac khong dung polyline)
(defun pc:in (p)
  (or (null *pc:bnd*)
      (rb:inpoly (list (car p) (cadr p)) *pc:bnd* *pc:btol*))
)


;; Nhu pc:in nhung DEM so diem bi loai (de bao cao)
(defun pc:ok (p)
  (if (pc:in p) T (progn (setq *pc:cnt* (1+ *pc:cnt*)) nil))
)


;; Loc danh sach diem, giu cac diem nam trong polyline
(defun pc:filtpts (lst)
  (if *pc:bnd* (vl-remove-if-not 'pc:ok lst) lst)
)


;; Tham so t (0..1, khong tinh 2 dau mut) cua giao diem doan a-b voi doan c-d; nil neu khong cat
(defun pc:segt (a b c d / rx ry sx sy den qx qy tt uu)
  (setq rx (- (car b) (car a)) ry (- (cadr b) (cadr a))
        sx (- (car d) (car c)) sy (- (cadr d) (cadr c))
        den (- (* rx sy) (* ry sx)))
  (if (< (abs den) (* 1e-9 (+ 1e-12 (distance a b) (distance c d))
                      (+ 1e-12 (distance a b) (distance c d))))
    nil
    (progn
      (setq qx (- (car c) (car a)) qy (- (cadr c) (cadr a))
            tt (/ (- (* qx sy) (* qy sx)) den)
            uu (/ (- (* qx ry) (* qy rx)) den))
      (if (and (> tt 1e-9) (< tt (- 1.0 1e-9)) (>= uu -1e-9) (<= uu (+ 1.0 1e-9)))
        tt
        nil)))
)


;; Cac doan con cua doan a-b NAM TRONG polyline: ((p q) (p q) ...)
(defun pc:clipseg (a b / ts n k p q tt out cur prev m)
  (setq ts (list 0.0 1.0) n (length *pc:bnd*) k 0)
  (while (< k n)
    (setq p (nth k *pc:bnd*) q (nth (rem (1+ k) n) *pc:bnd*))
    (if (setq tt (pc:segt a b p q)) (setq ts (cons tt ts)))
    (setq k (1+ k)))
  (setq ts (vl-sort ts '<) out nil cur nil prev (car ts))
  (foreach tt (cdr ts)
    (if (> (- tt prev) 1e-9)
      (progn
        (setq m (pc:lerp a b (/ (+ prev tt) 2.0)))
        (if (pc:in m)
          (setq cur (if cur (list (car cur) tt) (list prev tt)))
          (if cur (setq out (cons cur out) cur nil)))
        (setq prev tt))))
  (if cur (setq out (cons cur out)))
  (mapcar '(lambda (r) (list (pc:lerp a b (car r)) (pc:lerp a b (cadr r)))) (reverse out))
)


;; Doan a-b nam tron ven trong polyline
(defun pc:vis (a b / parts l e)
  (setq l (distance (list (car a) (cadr a)) (list (car b) (cadr b))))
  (if (< l 1e-9)
    T
    (progn
      (setq parts (pc:clipseg a b) e (+ 1e-6 (* 1e-6 l)))
      (and parts
           (null (cdr parts))
           (< (distance (car (car parts)) (list (car a) (cadr a))) e)
           (< (distance (cadr (car parts)) (list (car b) (cadr b))) e))))
)


;; Cac dinh LOM cua polyline, day vao trong 1 doan *pc:boff* (cac diem de vong day)
(defun pc:mknodes ( / n k v p nx u1 u2 bx by l c1 c2 out)
  (setq n (length *pc:bnd*) k 0 out nil)
  (while (< k n)
    (setq v  (nth k *pc:bnd*)
          p  (nth (rem (+ k n -1) n) *pc:bnd*)
          nx (nth (rem (1+ k) n) *pc:bnd*)
          u1 (pc:unit (list (- (car p) (car v)) (- (cadr p) (cadr v))))
          u2 (pc:unit (list (- (car nx) (car v)) (- (cadr nx) (cadr v)))))
    (if (and u1 u2)
      (progn
        (setq bx (+ (car u1) (car u2)) by (+ (cadr u1) (cadr u2))
              l  (sqrt (+ (* bx bx) (* by by))))
        (if (> l 1e-6)
          (progn
            (setq bx (/ bx l) by (/ by l)
                  c1 (list (+ (car v) (* *pc:boff* bx)) (+ (cadr v) (* *pc:boff* by)))
                  c2 (list (- (car v) (* *pc:boff* bx)) (- (cadr v) (* *pc:boff* by))))
            (if (and (not (rb:inpoly c1 *pc:bnd* 0.0)) (rb:inpoly c2 *pc:bnd* 0.0))
              (setq out (cons c2 out)))))))
    (setq k (1+ k)))
  (reverse out)
)


;; Duong ngan nhat tu a toi b NAM TRONG polyline (qua cac dinh lom). Tra ve danh sach diem
;; trung gian (co the rong) hoac 'fail neu khong tim duoc
(defun pc:route (a b / pts n dist prv vis i j bi bd d p q done out)
  (setq pts (append (list a b) *pc:nodes*) n (length pts))
  (if (> n 160)
    'fail
    (progn
      (setq dist (mapcar '(lambda (x) 1e99) pts)
            prv  (mapcar '(lambda (x) -1) pts)
            vis  (mapcar '(lambda (x) nil) pts)
            dist (pc:nthset dist 0 0.0)
            done nil)
      (while (not done)
        (setq bi -1 bd 1e98 i 0)
        (while (< i n)
          (if (and (not (nth i vis)) (< (nth i dist) bd))
            (setq bd (nth i dist) bi i))
          (setq i (1+ i)))
        (if (< bi 0)
          (setq done T)
          (progn
            (setq vis (pc:nthset vis bi T))
            (if (= bi 1)
              (setq done T)
              (progn
                (setq p (nth bi pts) j 0)
                (while (< j n)
                  (if (and (/= j bi) (not (nth j vis)))
                    (progn
                      (setq q (nth j pts) d (+ bd (distance p q)))
                      (if (and (< d (nth j dist)) (pc:vis p q))
                        (setq dist (pc:nthset dist j d)
                              prv  (pc:nthset prv j bi)))))
                  (setq j (1+ j))))))))
      (if (< (nth 1 dist) 1e98)
        (progn
          (setq out nil i (nth 1 prv))
          (while (> i 1)
            (setq out (cons (nth i pts) out) i (nth i prv)))
          out)
        'fail)))
)


;; Dan lai duong gap khuc pts (danh sach diem) de moi doan nam TRONG polyline.
;; Doan di ra ngoai duoc thay bang duong ngan nhat di vong qua cac goc lom cua polyline.
(defun pc:fitpath (pts / out a b rt k)
  (if (or (null *pc:bnd*) (< (length pts) 2))
    pts
    (progn
      (setq out (list (car pts)) k 0)
      (while (< k (1- (length pts)))
        (setq a (nth k pts) b (nth (1+ k) pts))
        (if (not (pc:vis a b))
          (progn
            (setq rt (pc:route a b))
            (if (eq rt 'fail)
              (setq *pc:nbad* (1+ *pc:nbad*))
              (progn
                (setq *pc:nfix* (1+ *pc:nfix*))
                (foreach q rt (setq out (cons q out)))))))
        (setq out (cons b out) k (1+ k)))
      (reverse out)))
)


;; Polyline (dinh pts) duoc chon theo polyline chua vung ve:
;;   mode "c": it nhat 1/2 so dinh nam trong polyline;  mode khac: cat / cham polyline
(defun pc:polyin (pts / n k p)
  (setq n 0 k 0)
  (foreach p pts
    (setq k (1+ k))
    (if (pc:in p) (setq n (1+ n))))
  (and (> k 0) (>= (* 2 n) k))
)


(defun pc:touch (pts / ok k)
  (setq ok (vl-some 'pc:in pts) k 0)
  (while (and (not ok) (< k (1- (length pts))))
    (if (pc:clipseg (nth k pts) (nth (1+ k) pts)) (setq ok T))
    (setq k (1+ k)))
  ok
)


(defun pc:polysel (pts mode / p2)
  (cond
    ((null *pc:bnd*) T)
    ((= mode "c") (pc:polyin pts))
    (T
     (setq p2 (mapcar '(lambda (r) (list (car r) (cadr r))) pts))
     (or (pc:touch p2)
         (vl-some '(lambda (q) (rb:inpoly q p2 0.0)) *pc:bnd*)))
  )
)


;; Dat polyline chua vung ve tu danh sach diem; tra ve khung bao (xmin ymin xmax ymax)
(defun pc:setbnd (pts / bb dg)
  (setq pts (mapcar '(lambda (p) (list (car p) (cadr p))) pts))
  (if (and (> (length pts) 3) (< (distance (car pts) (last pts)) 1e-9))
    (setq pts (reverse (cdr (reverse pts)))))
  (setq bb (pc:bbox pts)
        dg (distance (list (car bb) (cadr bb)) (list (caddr bb) (cadddr bb)))
        *pc:bnd*   pts
        *pc:btol*  (max 1e-6 (* 2e-5 dg))
        *pc:boff*  (max 1e-3 (* 0.002 dg))
        *pc:nodes* (pc:mknodes))
  bb
)


;; Chon 1 POLYLINE chua vung ve. Tra ve khung bao (de dung nhu vung quet chon) hoac nil
(defun pc:pickbnd ( / r en ed typ pts)
  (setq r (rb:entsel "\nChon POLYLINE chua vung ve (polyline bao quanh khu vuc can ve): "))
  (cond
    ((null r) (princ "\nKhong chon duoc doi tuong.") nil)
    (T
     (setq en (car r) ed (entget en) typ (cdr (assoc 0 ed)))
     (cond
       ((not (member typ '("LWPOLYLINE" "POLYLINE")))
        (princ "\nDoi tuong chon khong phai POLYLINE.") nil)
       ((< (length (setq pts (rb:polypts en))) 3)
        (princ "\nPolyline phai co it nhat 3 dinh.") nil)
       (T
        (if (and (= typ "LWPOLYLINE") (/= 1 (logand 1 (cdr (assoc 70 ed)))))
          (princ "\nPolyline ho: tu dong coi dinh cuoi noi voi dinh dau."))
        (pc:setbnd pts)
        (princ (strcat "\nDa chon polyline chua vung ve (" (itoa (length *pc:bnd*))
                       " dinh): ve / noi day / noi ong chi nam TRONG polyline (tru day keo dai tai hop ky thuat; dim khong gioi han)."))
        (pc:bbox *pc:bnd*)))))
)


(defun pc:desc ()
  (if *pc:bnd*
    (strcat "Polyline chua vung ve (" (itoa (length *pc:bnd*)) " dinh)")
    "(khong dung polyline)")
)


(defun pc:report ()
  (if (> *pc:cnt* 0)
    (princ (strcat "\n[Polyline chua vung ve] Bo qua " (itoa *pc:cnt*)
                   " vi tri / thiet bi nam NGOAI polyline.")))
  (if (> *pc:nfix* 0)
    (princ (strcat "\n[Polyline chua vung ve] Da dan lai " (itoa *pc:nfix*)
                   " doan day de khong ra ngoai polyline.")))
  (if (> *pc:nclip* 0)
    (princ (strcat "\n[Polyline chua vung ve] Da cat bo phan ong nam ngoai polyline o " (itoa *pc:nclip*)
                   " doan.")))
  (if (> *pc:nbad* 0)
    (princ (strcat "\n[Polyline chua vung ve] CANH BAO: " (itoa *pc:nbad*)
                   " doan day khong dan lai duoc trong polyline - kiem tra lai.")))
  (setq *pc:cnt* 0 *pc:nfix* 0 *pc:nbad* 0 *pc:nclip* 0)
  T
)


;; Vung ve da quet chon: *rb:win* = (xmin ymin xmax ymax) WCS, nil = ca ban ve
;; Neu da chon POLYLINE chua vung ve (*pc:bnd*): *rb:win* = khung bao cua polyline, va chi giu
;; polyline nam trong polyline do.
;; mode "c": giu polyline co TAM nam trong vung; "o": giu polyline giao/nam trong vung
(defun rb:winfilter (lst mode / w)
  (setq w *rb:win*)
  (if (and (null w) (null *pc:bnd*))
    lst
    (vl-remove-if-not
      '(lambda (e / pts x0 x1 y0 y1)
         (setq pts (rb:polypts e)
               x0 (apply 'min (mapcar 'car pts))
               x1 (apply 'max (mapcar 'car pts))
               y0 (apply 'min (mapcar 'cadr pts))
               y1 (apply 'max (mapcar 'cadr pts)))
         (and
           (or (null w)
               (if (= mode "c")
                 (and (<= (nth 0 w) (/ (+ x0 x1) 2.0) (nth 2 w))
                      (<= (nth 1 w) (/ (+ y0 y1) 2.0) (nth 3 w)))
                 (and (<= x0 (nth 2 w)) (>= x1 (nth 0 w))
                      (<= y0 (nth 3 w)) (>= y1 (nth 1 w)))))
           (pc:polysel pts mode)))
      lst)
  )
)


;; Quet chon vung ve bang 2 goc, HOAC go P de chon POLYLINE chua vung ve
(defun rb:pickwin ( / p1 p2)
  (initget "Polyline")
  (setq p1 (getpoint "\nQuet chon vung ve - goc thu nhat, hoac [chon Polyline chua vung ve]: "))
  (cond
    ((= p1 "Polyline") (pc:pickbnd))
    ((and p1 (listp p1))
     (setq p2 (getcorner p1 "\nGoc doi dien: "))
     (if p2
       (progn
         (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
         (setq *pc:bnd* nil)
         (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2))
               (max (car p1) (car p2)) (max (cadr p1) (cadr p2))))
       nil))
    (T nil))
)


(defun rb:desc-win2 (w)
  (cond
    (*pc:bnd* (strcat "Polyline chua vung ve (" (itoa (length *pc:bnd*)) " dinh)"))
    (w (strcat "Da quet chon " (rtos (- (nth 2 w) (nth 0 w)) 2 0) " x "
               (rtos (- (nth 3 w) (nth 1 w)) 2 0)))
    (T "Toan bo ban ve"))
)


(defun rb:desc-win ()
  (rb:desc-win2 *rb:win*)
)


(defun rb:desc-lay (lay nmin mode)
  (if (and lay (= (type lay) 'STR))
    (strcat lay " (" (itoa (length (rb:winfilter (rb:layerpolys lay nmin) mode))) " polyline)")
    nil
  )
)


(defun rb:desc-wall ( / a r)
  (setq a (rb:desc-lay *rb:lw* 3 "c")
        r (rb:desc-lay (rb:regr "RoomWall") 3 "c"))
  (cond ((and a r) (strcat a " + phong: " r))
        (a a)
        (r (strcat "tuong phong: " r))
        (T "(CHUA KHAI BAO)"))
)


(defun rb:desc-ridge ()
  (cond ((rb:desc-lay *rb:lr* 2 "c")) (T "(khong chon = khong co nhon)"))
)


(defun rb:desc-beam ()
  (cond ((rb:desc-lay *rb:lb* 3 "o")) (T "(khong chon = khong co dam)"))
)


(defun rb:num (s)
  (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2)
)


;; ---------------- tinh toan va rai block ----------------
;; Dau phun co gan diem q (x y) hon d chua
(defun rb:near (all q d / c r)
  (foreach c all
    (if (and (null r) (< (distance (list (car c) (cadr c)) (list (car q) (cadr q))) d))
      (setq r T)))
  r
)


;; Cac doan (start . end) cua 0..len con lai sau khi tru cac khoang cat (c0 . c1)
(defun rb:segs (len cuts / srt cur out c)
  (setq srt (np:sortkey cuts 'car) cur 0.0 out nil)
  (foreach c srt
    (if (> (- (car c) cur) 1e-6) (setq out (cons (cons cur (car c)) out)))
    (if (> (cdr c) cur) (setq cur (cdr c))))
  (if (> (- len cur) 1e-6) (setq out (cons (cons cur len) out)))
  (reverse out)
)


;; Vi tri dau phun tren 1 truc dai len, bi dam (cuts) chia thanh cac khoang;
;; MOI khoang giua 2 dam duoc bo tri nhu 1 khu vuc rieng: dam = tuong
;; (khoang cach toi da, boi so, cach dam <= 1/2 khoang cach). iv = nhon.
;; DAU PHUN: dam KHONG phai tuong -> 2 dau 2 ben dam van phai cach nhau <= khoang cach toi da. Neu moi ben chi
;; kiem tra "cach mep dam <= 1/2 khoang cach" thi qua dam be rong b se cach nhau mx + b (vd 1950 + 200 + 1950 = 4100 > 4000).
;; Cach xu ly: keo dai moi khoang them b/2 ve phia dam (toi da 0.25 mx) roi rai nhu thuong, tuc la do "cach dam <= 1/2
;; khoang cach" tinh den TIM dam -> 2 dau 2 ben dam cach nhau <= mx. Dau lo vao phan keo dai (nam tren dam) duoc keo ve mep.
(defun rb:lay2 (len mx stp iv cuts / segs seg nxt prev out l lo hi ivs el er)
  (setq segs (rb:segs len cuts) out nil prev nil)
  (while segs
    (setq seg (car segs) nxt (cadr segs) el 0.0 er 0.0)
    (if (not (rb:det))
      (progn
        (if (and prev (> (- (car seg) (cdr prev)) 1e-6))
          (setq el (min (/ (- (car seg) (cdr prev)) 2.0) (* 0.25 mx))))
        (if (and nxt (> (- (car nxt) (cdr seg)) 1e-6))
          (setq er (min (/ (- (car nxt) (cdr seg)) 2.0) (* 0.25 mx))))))
    (setq l (+ (- (cdr seg) (car seg)) el er) ivs nil)
    (if iv
      (progn
        (setq lo (max (car iv) (car seg)) hi (min (cdr iv) (cdr seg)))
        ;; nhon cham/sat dam hoac tuong (<= 0.2*khoang cach toi da) => bo qua nhon
        ;; cua khoang nay, rai deu nhu khoang thuong (tranh dau phun de len dam)
        (if (and (< lo hi)
                 (> (- lo (car seg)) (* 0.2 mx))
                 (> (- (cdr seg) hi) (* 0.2 mx)))
          (setq ivs (cons (+ (- lo (car seg)) el) (+ (- hi (car seg)) el))))))
    (setq out (append out
                (mapcar '(lambda (x) (max (car seg) (min (cdr seg) (+ x (- (car seg) el)))))
                        (rb:lay l mx stp ivs))))
    (setq prev seg segs (cdr segs))
  )
  out
)


;; Dam -> cac khoang cat. Tra ve (ca cp so-dam):
;;  ca = khoang cat tren truc "along" (dam cat ngang cac hang)
;;  cp = khoang cat tren truc "perp"  (dam chay doc theo hang -> chia hang)
;; Toa do tinh tu goc (amin0, pmin0). Dam duoc tinh neu TAM dam nam trong da giac
;; goc (*rb:origpoly* neu dang xet o chu nhat con cua vung L/U/T, nguoc lai la wp),
;; va chieu dai phan nam trong vung >= 0.6 be rong vung  => dam xuyen qua nhieu
;; o chu nhat con van chia khoang dung o tat ca cac o.
(defun rb:beamcuts (wp beams ru rv amin0 pmin0 lr lp tol / ca cp nbm bm bpts bc a0 a1 p0 p1 x q)
  (setq ca nil cp nil nbm 0)
  (foreach bm beams
    (setq bpts (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts bm)))
    (setq bc (list (/ (+ (apply 'min (mapcar 'car bpts)) (apply 'max (mapcar 'car bpts))) 2.0)
                   (/ (+ (apply 'min (mapcar 'cadr bpts)) (apply 'max (mapcar 'cadr bpts))) 2.0)))
    (if (rb:inpoly bc (if *rb:origpoly* *rb:origpoly* wp) tol)
      (progn
        (setq a0 1e99 a1 -1e99 p0 1e99 p1 -1e99)
        (foreach q bpts
          (setq x (- (rb:dot q ru) amin0))
          (if (< x a0) (setq a0 x))
          (if (> x a1) (setq a1 x))
          (setq x (- (rb:dot q rv) pmin0))
          (if (< x p0) (setq p0 x))
          (if (> x p1) (setq p1 x)))
        (cond
          ;; dam chay doc theo phuong hang -> chia cac hang (truc perp)
          ((and (< p0 (- lp tol)) (> p1 tol)
                (>= (- (min a1 lr) (max a0 0.0)) (* 0.6 lr))
                (< (- p1 p0) (* 0.5 lp)))
           (setq cp (cons (cons (max 0.0 p0) (min lp p1)) cp) nbm (1+ nbm)))
          ;; dam cat ngang cac hang -> chia truc along
          ((and (< a0 (- lr tol)) (> a1 tol)
                (>= (- (min p1 lp) (max p0 0.0)) (* 0.6 lp))
                (< (- a1 a0) (* 0.5 lr)))
           (setq ca (cons (cons (max 0.0 a0) (min lr a1)) ca) nbm (1+ nbm)))
        )
      )
    )
  )
  (list ca cp nbm)
)


;; ---------------- DAU BAO MAI DOC: bo tri theo DINH MAI ----------------
;; Layer DINH MAI: LINE / polyline chay doc dinh mai (nhin tren mat bang).
;; Hang dau bao chay song song dinh mai, cach dinh mai d (dmin..dmax, theo phuong
;; vuong goc dinh mai tren mat bang); tu chon d (buoc 0,1 m) va ben (trai/phai)
;; sao cho TONG SO DAU BAO IT NHAT, van thoa k/c giua cac dau <= toi da va
;; k/c toi tuong <= gioi han mai doc. Ben "trai" = ben trai theo huong dinh mai
;; chay (dinh mai ngang: phia tren; dinh mai doc: phia trai man hinh).

;; Cac duong dinh mai (moi duong = danh sach diem 2D), loc theo vung quet chon
;; [FIX] Cat duong dinh mai theo da giac vung wp: tra ve cac doan dinh mai NAM TRONG vung (danh sach polyline).
;; Duong dinh mai dai hon nha / xuyen nhieu vung van dung duoc (truoc day chi xet TAM duong co trong vung hay khong).
(defun rb:apexclip (ap wp tol / res cur a b ts e1 e2 dx dy ex ey den tt uu t0 t1 mid pa pb)
  (setq res nil cur nil a (car ap))
  (foreach b (cdr ap)
    (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) ts (list 0.0 1.0) e1 (last wp))
    (foreach e2 wp
      (setq ex (- (car e2) (car e1)) ey (- (cadr e2) (cadr e1)) den (- (* dx ey) (* dy ex)))
      (if (> (abs den) 1e-12)
        (progn
          (setq tt (/ (- (* (- (car e1) (car a)) ey) (* (- (cadr e1) (cadr a)) ex)) den)
                uu (/ (- (* (- (car e1) (car a)) dy) (* (- (cadr e1) (cadr a)) dx)) den))
          (if (and (> tt 1e-9) (< tt (- 1.0 1e-9)) (>= uu -1e-9) (<= uu (+ 1.0 1e-9)))
            (setq ts (cons tt ts)))))
      (setq e1 e2))
    (setq ts (vl-sort ts '<))
    (while (cdr ts)
      (setq t0 (car ts) t1 (cadr ts) ts (cdr ts))
      (if (> (- t1 t0) 1e-9)
        (progn
          (setq mid (list (+ (car a) (* dx (/ (+ t0 t1) 2.0))) (+ (cadr a) (* dy (/ (+ t0 t1) 2.0)))))
          (if (rb:inpoly mid wp tol)
            (progn
              (setq pa (list (+ (car a) (* dx t0)) (+ (cadr a) (* dy t0)))
                    pb (list (+ (car a) (* dx t1)) (+ (cadr a) (* dy t1))))
              (if (and cur (< (distance (last cur) pa) 1e-6))
                (setq cur (append cur (list pb)))
                (progn (if cur (setq res (cons cur res))) (setq cur (list pa pb)))))))))
    (setq a b))
  (if cur (setq res (cons cur res)))
  (reverse res)
)


(defun rb:apexlist ( / ss i en ed typ pts lst c w lay0 nall nwin ntyp oth bbs)
  (setq *rb:apexdiag* nil)
  (if *rb:la*
    (progn
      (setq lay0 (strcase *rb:la*) w *rb:win* nall 0 nwin 0 ntyp 0 oth nil)
      ;; [FIX] thu loc theo layer; neu khong ra thi quet het ban ve va so ten layer (tranh loi ma hoa chu Viet / ky tu dac biet)
      (setq ss (ssget "X" (list (cons 8 (kb:lesc *rb:la*)) (cons 410 (getvar "CTAB")))))
      (if (null ss)
        (if (setq ss (ssget "X" (list (cons 410 (getvar "CTAB")))))
          (progn
            (setq i 0 c (ssadd))
            (repeat (sslength ss)
              (setq en (ssname ss i) i (1+ i))
              (if (= (strcase (cdr (assoc 8 (entget en)))) lay0) (ssadd en c)))
            (setq ss (if (> (sslength c) 0) c nil)))))
      (if ss
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) i (1+ i) ed (entget en) typ (cdr (assoc 0 ed)) nall (1+ nall))
            (cond
              ((member typ '("LINE" "LWPOLYLINE" "POLYLINE"))
               (setq pts (if (= typ "LINE")
                           (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))
                           (rb:polypts en)))
               (if (and pts (>= (length pts) 2))
                 (progn
                   (setq pts (mapcar '(lambda (q) (list (car q) (cadr q))) pts))
                   (setq c (rb:ptsmid pts))
                   (if (or (null w)
                           (and (<= (apply (quote min) (mapcar (quote car) pts)) (nth 2 w))
                                (>= (apply (quote max) (mapcar (quote car) pts)) (nth 0 w))
                                (<= (apply (quote min) (mapcar (quote cadr) pts)) (nth 3 w))
                                (>= (apply (quote max) (mapcar (quote cadr) pts)) (nth 1 w))))
                     (setq lst (cons pts lst))
                     (setq nwin (1+ nwin) bbs (strcat "x " (rtos (apply (quote min) (mapcar (quote car) pts)) 2 0) " .. " (rtos (apply (quote max) (mapcar (quote car) pts)) 2 0) ", y " (rtos (apply (quote min) (mapcar (quote cadr) pts)) 2 0) " .. " (rtos (apply (quote max) (mapcar (quote cadr) pts)) 2 0)))))
                 (setq ntyp (1+ ntyp))))
              (T (if (not (member typ oth)) (setq oth (cons typ oth))))))))
      (if (null lst)
        (setq *rb:apexdiag*
              (cond
                ((= nall 0) "khong co doi tuong nao tren layer nay trong tab hien hanh (kiem tra ten layer / dang o Model hay Layout).")
                ((> nwin 0) (strcat "[PC_All_fix v4] " (itoa nwin) " duong dinh mai KHONG giao khung quet. Khung quet: x " (rtos (nth 0 w) 2 0) " .. " (rtos (nth 2 w) 2 0) ", y " (rtos (nth 1 w) 2 0) " .. " (rtos (nth 3 w) 2 0) ". Duong dinh mai: " bbs " - chon lai khung quet / layer dinh mai cho dung nha."))
                (oth (strcat "layer co " (itoa nall) " doi tuong nhung loai " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) oth)) "khong ho tro - hay doi dinh mai thanh LINE hoac POLYLINE (lenh PLINE/EXPLODE)."))
                (T (strcat "layer co " (itoa nall) " doi tuong nhung khong lay duoc diem.")))))))
  (if lst (reverse lst))
)


;; Tam hop bao cua danh sach diem
(defun rb:ptsmid (pts)
  (list (/ (+ (apply 'min (mapcar 'car pts)) (apply 'max (mapcar 'car pts))) 2.0)
        (/ (+ (apply 'min (mapcar 'cadr pts)) (apply 'max (mapcar 'cadr pts))) 2.0))
)


;; Huong cua doan dinh mai dai nhat
(defun rb:apexdir (lst / best bl a b l ap)
  (setq bl -1.0)
  (foreach ap lst
    (setq a (car ap))
    (foreach b (cdr ap)
      (setq l (distance a b))
      (if (> l bl)
        (setq bl l best (list (- (car b) (car a)) (- (cadr b) (cadr a)))))
      (setq a b)))
  best
)


(defun rb:desc-apex ()
  (if *rb:la*
    (strcat *rb:la* " (" (itoa (length (rb:apexlist))) " duong)")
    "(khong chon = rai theo quy tac thuong)")
)


;; Cac hang theo truc perp (0..lp): rows = vi tri hang canh dinh mai.
;; Moi khoang giua 2 dam doc (cp) duoc xu ly rieng. Tra ve nil neu co hang
;; roi vao dam / ngoai vung.
(defun rb:perprows (rows lp cp mx stp / segs seg out ok r inr r0 r1 ks k s j g m i a b prs)
  (setq segs (rb:segs lp cp) out nil ok T)
  (foreach r rows
    (if (not (vl-some '(lambda (sg) (and (>= r (- (car sg) 1e-6)) (<= r (+ (cdr sg) 1e-6)))) segs))
      (setq ok nil)))
  (if (not ok)
    nil
    (progn
      (foreach seg segs
        (setq inr (vl-remove-if-not
                    '(lambda (r) (and (>= r (- (car seg) 1e-6)) (<= r (+ (cdr seg) 1e-6))))
                    rows))
        (if (null inr)
          ;; khoang khong co dinh mai: rai nhu khu vuc rieng
          (foreach r (rb:lay (- (cdr seg) (car seg)) mx stp nil)
            (setq out (cons (+ r (car seg)) out)))
          (progn
            (setq r0 (car inr) r1 (last inr))
            ;; tu hang dau ra toi tuong / dam
            (setq ks (rb:ext (- r0 (car seg)) mx stp) k (car ks) s (cdr ks) j 1)
            (repeat k (setq out (cons (- r0 (* j s)) out) j (1+ j)))
            ;; tu hang cuoi ra toi tuong / dam
            (setq ks (rb:ext (- (cdr seg) r1) mx stp) k (car ks) s (cdr ks) j 1)
            (repeat k (setq out (cons (+ r1 (* j s)) out) j (1+ j)))
            ;; giua cac hang dinh mai: them hang neu cach nhau > khoang cach toi da
            (setq a (car inr) prs (cdr inr))
            (foreach r inr (setq out (cons r out)))
            (foreach b prs
              (setq g (- b a))
              (if (> g (+ mx 1e-6))
                (progn
                  (setq m (fix (/ g mx)))
                  (if (< (* m mx) (- g 1e-6)) (setq m (1+ m)))
                  (setq i 1)
                  (repeat (1- m)
                    (setq out (cons (+ a (* i (/ g m))) out) i (1+ i)))))
              (setq a b))
          )
        )
      )
      (vl-sort out '<)
    )
  )
)


;; Chon (ben, d) it dau bao nhat. pas = toa do perp cua cac dinh mai (da sap tang).
;; sgn = dau cua "ben trai" tren truc perp. Tra ve (cac-hang ben . d) hoac nil
(defun rb:apexpick (pas lp cp mx stp sgn / sides side dd sg rows cand n best bn bsd bdd mid step)
  (setq step (* 0.1 *rb:fac*)
        mid (* 0.5 (+ *rb:dmin* *rb:dmax*))
        sides (cond ((= *rb:aside* "L") (list "L")) ((= *rb:aside* "R") (list "R")) (T (list "L" "R"))))
  (foreach side sides
    (setq dd *rb:dmin* sg (if (= side "L") sgn (- sgn)))
    (while (<= dd (+ *rb:dmax* 1e-6))
      (setq rows (mapcar '(lambda (p) (+ p (* sg dd))) pas))
      (setq cand (rb:perprows rows lp cp mx stp))
      (if cand
        (progn
          (setq n (length cand))
          (if (or (null best) (< n bn)
                  (and (= n bn) (< (abs (- dd mid)) (abs (- bdd mid)))))
            (setq best cand bn n bsd side bdd dd))))
      (setq dd (+ dd step))))
  (if best (cons best (cons bsd bdd)) nil)
)


;; Dau bao canh dinh mai nam trong NHON: tai cot along = a, hang dinh mai bb
;; (da tinh o rb:apexpick) khong dat lech dinh mai ma dat GIUA nhon:
;;   nhon rong >= be rong toi thieu : 1 dau o giua nhon (nhon qua rong: rai deu toi da mx)
;;   nhon hep                        : 2 dau o 2 ben bien nhon
;; Chi ap dung cho nhon CHUA dinh mai (be rong perp bao dinh mai, along bao cot a).
;; Dung *rb:apxpa* = ((hang . toa-do-dinh-mai) ...), *rb:bands* = ((a0 a1 p0 p1) ...).
;; Tra ve danh sach toa do perp (tuong doi) dung de dat dau bao tai cot nay.
(defun rb:apexfix (a bb tol / pr pa bd w c n sn i lst)
  (setq pr nil)
  (foreach q *rb:apxpa*
    (if (< (abs (- (car q) bb)) 1e-6) (setq pr q)))
  (if (null pr)
    (list bb)
    (progn
      (setq pa (cdr pr) bd nil)
      (foreach q *rb:bands*
        (if (and (null bd)
                 (<= (- (nth 0 q) tol) a (+ (nth 1 q) tol))
                 (<= (- (nth 2 q) tol) pa (+ (nth 3 q) tol)))
          (setq bd q)))
      (if (null bd)
        (list bb)
        (progn
          (setq w (- (nth 3 bd) (nth 2 bd)) c (/ (+ (nth 2 bd) (nth 3 bd)) 2.0))
          (cond
            ((and *rb:ridgew* (< w *rb:ridgew*))
             (if (< w (* 0.01 *rb:mxcur*)) (list c) (list (nth 2 bd) (nth 3 bd))))
            ((<= w *rb:mxcur*) (list c))
            (T
             (setq n (fix (/ w *rb:mxcur*)))
             (if (< (* n *rb:mxcur*) (- w 1e-6)) (setq n (1+ n)))
             (setq sn (/ w n) i 0 lst nil)
             (repeat (1+ n)
               (setq lst (cons (+ (nth 2 bd) (* i sn)) lst) i (1+ i)))
             (reverse lst))
          )
        )
      )
    )
  )
)


;; Dau bao: cac hang "cua nhon" chi dat trong PHAM VI CHIEU DAI nhon.
;; a = toa do along, bb = toa do perp (deu tuong doi). Neu hang bb nam trong be rong
;; (perp) cua 1 nhon thi chi giu diem khi a nam trong chieu dai (along) cua nhon do.
(defun rb:nhonkeep (a bb tol / rowb ok q)
  (setq rowb nil ok nil)
  (foreach q *rb:bands*
    (if (<= (- (nth 2 q) tol) bb (+ (nth 3 q) tol))
      (progn
        (setq rowb T)
        (if (<= (- (nth 0 q) tol) a (+ (nth 1 q) tol)) (setq ok T)))))
  (if rowb ok T)
)


;; Kiem tra phu (lay mau bien + ben trong vung): diem mau nao cach dau gan nhat
;; > ban kinh toi da thi bo sung 1 dau (keo vao trong vung). Tra ve (ds . so-bo-sung)
(defun rb:covfix (lst wp ru rv amin0 pmin0 lr lp mx tol /
                  smp stepv a b len n i aa rr pt best dd x p rmax nq cc f added)
  (setq stepv (/ mx 4.0) smp nil a (last wp)
        rmax (if *rb:rmax* *rb:rmax* (* 0.7072 mx)))
  (foreach b wp
    (setq len (distance a b)
          n (max 1 (fix (+ 0.999 (/ len stepv)))) i 0)
    (repeat n
      (setq smp (cons (list (+ (car a) (* (/ (float i) n) (- (car b) (car a))))
                            (+ (cadr a) (* (/ (float i) n) (- (cadr b) (cadr a)))))
                      smp))
      (setq i (1+ i)))
    (setq a b))
  (setq aa (+ amin0 (/ stepv 2.0)))
  (while (< aa (+ amin0 lr))
    (setq rr (+ pmin0 (/ stepv 2.0)))
    (while (< rr (+ pmin0 lp))
      (setq pt (list (+ (* aa (car ru)) (* rr (car rv)))
                     (+ (* aa (cadr ru)) (* rr (cadr rv)))))
      (if (rb:inpoly pt wp tol) (setq smp (cons pt smp)))
      (setq rr (+ rr stepv)))
    (setq aa (+ aa stepv)))
  (setq added 0)
  (foreach pt (reverse smp)
    (setq best nil dd 1e99)
    (foreach p lst
      (setq x (distance pt p))
      (if (< x dd) (setq dd x best p)))
    (if (or (null best) (> dd (+ rmax 1e-6)))
      (progn
        (setq nq nil)
        (if (null best)
          (setq nq pt)
          (foreach f '(0.25 0.4 0.55 0.7)
            (if (null nq)
              (progn
                (setq cc (list (+ (car pt) (* (/ (* f mx) dd) (- (car best) (car pt))))
                               (+ (cadr pt) (* (/ (* f mx) dd) (- (cadr best) (cadr pt))))))
                (if (rb:inpoly cc wp tol) (setq nq cc))))))
        (if nq
          (setq lst (cons nq lst) added (1+ added))))))
  (cons lst added)
)


;; Tinh cac vi tri dau phun cho 1 vung (polyline wen).
;; rens: cac polyline nhon (chi dung cac nhon co tam nam trong vung)
;; beams: cac polyline dam; dam dai cat ngang vung thi CHIA vung thanh cac khoang
;; (moi khoang bo tri rieng, dam xu ly nhu tuong).
;; Tra ve (ds-diem skp along perp lr lp co-nhon so-dam)
(defun rb:zone1 (wen rens beams mx stp tol dirv / dropped sg sgv bqs bq apx pas pm psum ap q bres ca cp nbm bm bpts a0 a1 p0 p1 bc wp fr u v umin umax vmin vmax d ru rv lr lp
                amin0 pmin0 o rp lo hi ia ip along perp lst tp a b bb x p r rpts rc)
  (setq wp (if (= (type wen) 'ENAME)
             (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen))
             wen))
  (setq fr (rb:frame wp) u (car fr) v (cadr fr))
  (setq umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
  (foreach p wp
    (setq x (rb:dot p u))
    (if (< x umin) (setq umin x))
    (if (> x umax) (setq umax x))
    (setq x (rb:dot p v))
    (if (< x vmin) (setq vmin x))
    (if (> x vmax) (setq vmax x))
  )
  (setq d (cond
            (dirv (if (>= (abs (rb:dot dirv u)) (abs (rb:dot dirv v))) "Ngang" "Doc"))
            ((= *rb:d* "Doc") "Doc")
            (T "Ngang")))
  (if (= d "Ngang")
    (setq ru u rv v lr (- umax umin) lp (- vmax vmin) amin0 umin pmin0 vmin)
    (setq ru v rv u lr (- vmax vmin) lp (- umax umin) amin0 vmin pmin0 umin)
  )
  (setq o (list (+ (* umin (car u)) (* vmin (car v)))
                (+ (* umin (cadr u)) (* vmin (cadr v)))))
  ;; nhon: cac polyline nhon co tam nam trong vung
  (setq rp nil)
  (foreach r rens
    (setq rpts (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts r)))
    (setq rc (list (/ (+ (apply 'min (mapcar 'car rpts)) (apply 'max (mapcar 'car rpts))) 2.0)
                   (/ (+ (apply 'min (mapcar 'cadr rpts)) (apply 'max (mapcar 'cadr rpts))) 2.0)))
    (if (rb:inpoly rc wp tol) (setq rp (append rp rpts)))
  )
  (setq ia nil ip nil)
  (if rp
    (progn
      (setq lo 1e99 hi -1e99)
      (foreach p rp
        (setq x (rb:dot p ru))
        (if (< x lo) (setq lo x))
        (if (> x hi) (setq hi x)))
      (setq ia (cons (max 0.0 (- lo amin0)) (min lr (- hi amin0))))
      (setq lo 1e99 hi -1e99)
      (foreach p rp
        (setq x (rb:dot p rv))
        (if (< x lo) (setq lo x))
        (if (> x hi) (setq hi x)))
      (setq ip (cons (max 0.0 (- lo pmin0)) (min lp (- hi pmin0))))
      (if (or (< (cdr ia) (car ia)) (< (cdr ip) (car ip)))
        (setq ia nil ip nil))
    )
  )
  ;; dam: thanh dai cat ngang vung -> khoang cat tren truc "along" / "perp"
  (setq bres (rb:beamcuts wp beams ru rv amin0 pmin0 lr lp tol)
        ca (car bres) cp (cadr bres) nbm (caddr bres))
  ;; dinh mai (mai doc): hang dau bao canh dinh mai, thay cho nhon
  (setq apx nil)
  (if (and *rb:apexz* *rb:wmax*)
    (progn
      (setq pas nil)
      (foreach ap *rb:apexz*
        (setq a0 1e99 a1 -1e99 psum 0.0)
        (foreach q ap
          (setq x (- (rb:dot q ru) amin0))
          (if (< x a0) (setq a0 x))
          (if (> x a1) (setq a1 x))
          (setq psum (+ psum (- (rb:dot q rv) pmin0))))
        (setq pm (/ psum (length ap)))
        (if (and (> pm tol) (< pm (- lp tol)) (> a1 tol) (< a0 (- lr tol)))
          (setq pas (cons pm pas))))
      (if pas
        (setq apx (rb:apexpick (vl-sort pas '<) lp cp mx stp (if (= d "Ngang") 1.0 -1.0))))))
  (setq along (rb:lay2 lr mx stp (if apx nil ia) ca)
        perp  (if apx (car apx) (rb:lay2 lp mx stp ip cp)))
  (if apx (setq *rb:ainfo* (list (cadr apx) (cddr apx) d)))
  ;; nhon (dau bao): vung bao cua tung nhon (a0 a1 p0 p1). Hang dinh mai trong nhon
  ;; dat giua nhon (rb:apexfix); hang cua nhon chi giu trong chieu dai nhon (rb:nhonkeep)
  (setq *rb:apxpa* nil *rb:bands* nil *rb:mxcur* mx)
  (if apx
    (progn
      (setq sgv (if (= d "Ngang") 1.0 -1.0)
            sg (if (= (cadr apx) "L") sgv (- sgv)))
      (setq *rb:apxpa* (mapcar '(lambda (pp) (cons (+ pp (* sg (cddr apx))) pp)) pas))))
  (if *rb:detm*
    (foreach r rens
      (setq rpts (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts r))
            rc (rb:ptsmid rpts))
      (if (rb:inpoly rc (if *rb:origpoly* *rb:origpoly* wp) tol)
        (progn
          (setq a0 1e99 a1 -1e99 p0 1e99 p1 -1e99)
          (foreach q rpts
            (setq x (- (rb:dot q ru) amin0))
            (if (< x a0) (setq a0 x))
            (if (> x a1) (setq a1 x))
            (setq x (- (rb:dot q rv) pmin0))
            (if (< x p0) (setq p0 x))
            (if (> x p1) (setq p1 x)))
          (setq *rb:bands* (cons (list a0 a1 p0 p1) *rb:bands*))))))
  (setq lst nil b 0 dropped 0)
  (foreach bb perp
    (foreach a along
      (setq bqs (rb:apexfix a bb tol))
      (foreach bq bqs
        (setq tp (list (+ (car o) (* a (car ru)) (* bq (car rv)))
                       (+ (cadr o) (* a (cadr ru)) (* bq (cadr rv)))))
        (cond
          ((and (null apx) *rb:detm* *rb:bands* (not (rb:nhonkeep a bq tol)))
           (setq dropped (1+ dropped)))
          ((rb:inpoly tp wp tol)
           (setq lst (cons tp lst)))
          (T (setq b (1+ b))))
      )
    )
  )
  ;; da bo bot diem (hang nhon ngoai chieu dai nhon) -> bu cho thieu
  (if (> dropped 0)
    (setq lst (car (rb:covfix lst wp ru rv amin0 pmin0 lr lp mx tol))))
  (list (reverse lst) b along perp lr lp (if ia T nil) nbm 1)
)


;; ---------------- vung KHONG phai hinh chu nhat ----------------
;; Diem (a,b) trong he truc (u v) -> toa do WCS
(defun rb:uvpt (u v a b)
  (list (+ (* a (car u)) (* b (car v))) (+ (* a (cadr u)) (* b (cadr v))))
)


;; Cac toa do khac nhau (sap tang dan, gop cac gia tri cach nhau <= tol)
(defun rb:bps (vals tol / lst x)
  (setq lst nil)
  (foreach x (vl-sort vals '<)
    (if (or (null lst) (> (- x (car lst)) tol)) (setq lst (cons x lst))))
  (reverse lst)
)


;; ---------------- vung co CANH XIEN ----------------
;; Vung la da giac co canh khong song song / vuong goc voi he truc (tam giac,
;; hinh thang vat, nha mai xien...). Cach bo tri:
;;  1. Cac HANG (truc perp) lay tu rb:zone1 (giu dam chia hang, nhon theo phuong perp)
;;  2. Moi hang cat voi da giac -> cac doan [x0,x1]; moi doan duoc rai rieng
;;     (rb:lay) nen dau phun dau/cuoi hang cach canh xien <= 1/2 khoang cach
;;  3. Kiem tra phu: lay mau doc theo moi canh tuong va ben trong vung; diem nao
;;     cach dau phun gan nhat > 0.7072*khoang cach toi da thi bo sung 1 dau phun
;;     keo vao phia trong (de khong sot goc nhon / cho thu hep)
;; Tra ve nhu rb:zone1: (ds-diem 0 along perp lr lp co-nhon so-dam 1 so-diem-bo-sung)
(defun rb:zoneobl (wp rens beams mx stp tol dirv /
                   q fr u v d ru rv umin umax vmin vmax x p amin0 pmin0 lr lp
                   perp lst bb pb xs a b r1 r2 tt srt x0 x1 pos xa pt
                   smp stepv len n i added best dd f nq aa cc rr bres ca cuts c bqs bq)
  (setq q (rb:zone1 wp rens beams mx stp tol dirv)
        perp (nth 3 q))
  (setq fr (rb:frame wp) u (car fr) v (cadr fr))
  (setq umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
  (foreach p wp
    (setq x (rb:dot p u))
    (if (< x umin) (setq umin x))
    (if (> x umax) (setq umax x))
    (setq x (rb:dot p v))
    (if (< x vmin) (setq vmin x))
    (if (> x vmax) (setq vmax x)))
  (setq d (cond
            (dirv (if (>= (abs (rb:dot dirv u)) (abs (rb:dot dirv v))) "Ngang" "Doc"))
            ((= *rb:d* "Doc") "Doc")
            (T "Ngang")))
  (if (= d "Ngang")
    (setq ru u rv v amin0 umin pmin0 vmin lr (- umax umin) lp (- vmax vmin))
    (setq ru v rv u amin0 vmin pmin0 umin lr (- vmax vmin) lp (- umax umin)))
  ;; dam cat ngang cac hang (chia truc along); dam chay doc da chia hang trong rb:zone1
  (setq *rb:origpoly* nil)
  (setq bres (rb:beamcuts wp beams ru rv amin0 pmin0 lr lp tol)
        ca (car bres))
  ;; (2) cat tung hang voi da giac, rai trong tung doan
  (setq lst nil)
  (foreach bb perp
    (setq pb (+ pmin0 bb) xs nil a (last wp))
    (foreach b wp
      (setq r1 (rb:dot a rv) r2 (rb:dot b rv))
      (if (not (eq (> r1 pb) (> r2 pb)))
        (setq tt (/ (- pb r1) (- r2 r1))
              xs (cons (+ (rb:dot a ru)
                          (* tt (- (rb:dot b ru) (rb:dot a ru))))
                       xs)))
      (setq a b))
    (setq srt (vl-sort xs '<))
    (while (cdr srt)
      (setq x0 (car srt) x1 (cadr srt) srt (cddr srt))
      (if (> (- x1 x0) 1e-6)
        (foreach pos (progn
                       (setq len (- x1 x0) cuts nil)
                       (foreach c ca
                         (if (> (min len (- (+ (cdr c) amin0) x0)) (max 0.0 (- (+ (car c) amin0) x0)))
                           (setq cuts (cons (cons (max 0.0 (- (+ (car c) amin0) x0))
                                                  (min len (- (+ (cdr c) amin0) x0)))
                                            cuts))))
                       (rb:lay2 len mx stp nil cuts))
          (setq xa (+ x0 pos) bqs (rb:apexfix (- xa amin0) bb tol))
          (foreach bq bqs
            (setq pt (list (+ (* xa (car ru)) (* (+ pmin0 bq) (car rv)))
                           (+ (* xa (cadr ru)) (* (+ pmin0 bq) (cadr rv)))))
            (if (and (not (rb:near lst pt (if (cdr bqs) 1e-6 (* 0.25 mx))))
                     (or (null *rb:detm*) *rb:apxpa* (null *rb:bands*)
                         (rb:nhonkeep (- xa amin0) bq tol)))
              (setq lst (cons pt lst))))))))
  ;; (3) lay mau: canh tuong + ben trong vung
  (setq stepv (/ mx 4.0) smp nil a (last wp))
  (foreach b wp
    (setq len (distance a b)
          n (max 1 (fix (+ 0.999 (/ len stepv)))) i 0)
    (repeat n
      (setq smp (cons (list (+ (car a) (* (/ (float i) n) (- (car b) (car a))))
                            (+ (cadr a) (* (/ (float i) n) (- (cadr b) (cadr a)))))
                      smp))
      (setq i (1+ i)))
    (setq a b))
  (setq aa (+ amin0 (/ stepv 2.0)))
  (while (< aa (+ amin0 lr))
    (setq rr (+ pmin0 (/ stepv 2.0)))
    (while (< rr (+ pmin0 lp))
      (setq pt (list (+ (* aa (car ru)) (* rr (car rv)))
                     (+ (* aa (cadr ru)) (* rr (cadr rv)))))
      (if (rb:inpoly pt wp tol) (setq smp (cons pt smp)))
      (setq rr (+ rr stepv)))
    (setq aa (+ aa stepv)))
  ;; bo sung cho cac diem mau chua duoc phu
  (setq added 0)
  (if (null lst) (setq lst (car q)))
  (foreach pt (reverse smp)
    (setq best nil dd 1e99)
    (foreach p lst
      (setq x (distance pt p))
      (if (< x dd) (setq dd x best p)))
    (if (and best (> dd (+ (if *rb:rmax* *rb:rmax* (* 0.7072 mx)) 1e-6)))
      (progn
        (setq nq nil)
        (foreach f '(0.25 0.4 0.55 0.7)
          (if (null nq)
            (progn
              (setq cc (list (+ (car pt) (* (/ (* f mx) dd) (- (car best) (car pt))))
                             (+ (cadr pt) (* (/ (* f mx) dd) (- (cadr best) (cadr pt))))))
              (if (rb:inpoly cc wp tol) (setq nq cc)))))
        (if nq
          (setq lst (cons nq lst) added (1+ added))))))
  (list lst 0 (nth 2 q) perp lr lp (nth 6 q) (nth 7 q) 1 added)
)


;; Tinh vi tri dau phun cho 1 vung. Neu vung la da giac truc giao KHONG phai
;; chu nhat (chu L, U, T...) thi cat luoi theo TOA DO MOI DINH (tren ca 2 truc),
;; moi o luoi nam trong vung duoc bo tri nhu 1 hinh chu nhat. Cac o cung dai
;; dung chung hang / cot nen dau phun THANG HANG tren ca vung, dong thoi moi canh
;; tuong (ke ca canh lom) deu co khoang cach den dau phun <= 1/2 khoang cach.
;; Dinh dang tra ve nhu rb:zone1, them phan tu thu 9 = so o luoi.
;; ---- GOP O LUOI THANH IT HINH CHU NHAT LON (vung truc giao L / U / T / ...) ----
;; Cat luoi theo moi toa do dinh sinh ra nhieu o nho, moi o tu chia deu rieng nen khoang cach khong can doi
;; (vd dai ngang 20 m bi cat o chan canh tay hep thanh 3 o -> 6 dau le thay vi 5 dau cach deu 4 m).
;; Cach lam: cells = ((p0 p1 q0 q1) ...). Gop cac o lien tiep cung dai (q0,q1) thanh 1 hinh chu nhat, roi gop
;; cac hinh chu nhat chong ke nhau co cung (p0,p1). Moi hinh chu nhat sau do duoc chia DEU theo CA 2 PHUONG.
(defun rb:slabs (cells / srt runs cur c out r m)
  (setq srt (vl-sort cells '(lambda (x y) (or (< (nth 2 x) (- (nth 2 y) 1e-6))
                                              (and (equal (nth 2 x) (nth 2 y) 1e-6) (< (nth 0 x) (nth 0 y)))))))
  (setq runs nil cur nil)
  (foreach c srt
    (if (and cur (equal (nth 2 cur) (nth 2 c) 1e-6) (equal (nth 1 cur) (nth 0 c) 1e-6))
      (setq cur (list (nth 0 cur) (nth 1 c) (nth 2 cur) (nth 3 cur)))
      (progn (if cur (setq runs (cons cur runs))) (setq cur c))))
  (if cur (setq runs (cons cur runs)))
  (setq runs (reverse runs) out nil)
  (foreach r runs
    (setq m (vl-some '(lambda (k) (if (and (equal (nth 0 k) (nth 0 r) 1e-6)
                                           (equal (nth 1 k) (nth 1 r) 1e-6)
                                           (equal (nth 3 k) (nth 2 r) 1e-6))
                                    k))
                     out))
    (if m
      (setq out (subst (list (nth 0 m) (nth 1 m) (nth 2 m) (nth 3 r)) m out))
      (setq out (append out (list r)))))
  out
)

;; So dau phun uoc tinh cua cac hinh chu nhat (moi chieu chia theo khoang cach toi da mx)
(defun rb:estn (rs mx / n r)
  (setq n 0)
  (foreach r rs
    (setq n (+ n (* (max 1 (fix (+ 0.999999 (/ (- (nth 1 r) (nth 0 r)) mx))))
                    (max 1 (fix (+ 0.999999 (/ (- (nth 3 r) (nth 2 r)) mx))))))))
  n
)

;; Chon cach chia it dau phun nhat: gop theo dai ngang, gop theo dai doc, hoac giu nguyen cac o luoi
(defun rb:mergerects (cells mx carve / h v best c)
  (setq h (rb:slabs cells)
        v (mapcar '(lambda (r) (list (nth 2 r) (nth 3 r) (nth 0 r) (nth 1 r)))
                  (rb:slabs (mapcar '(lambda (c) (list (nth 2 c) (nth 3 c) (nth 0 c) (nth 1 c))) cells))))
  (setq best cells)
  (foreach c (list h v)
    (if (if carve
          ;; vung hanh lang se bi khoet phong: it hinh hon truoc (dai hanh lang hep duoi phong phai co hang dau rieng)
          (or (< (length c) (length best))
              (and (= (length c) (length best)) (< (rb:estn c mx) (rb:estn best mx))))
          (or (< (rb:estn c mx) (rb:estn best mx))
              (and (= (rb:estn c mx) (rb:estn best mx)) (< (length c) (length best)))))
      (setq best c)))
  best
)


;; Cac toa do khac nhau, gop cac gia tri cach nhau <= tol; toa do CUOI = gia tri lon nhat (de o luoi cuoi phu het vung)
(defun rb:bps2 (vals tol / lst mx0)
  (setq lst (rb:bps vals tol) mx0 (apply 'max vals))
  (if (and (cdr lst) (> (- mx0 (last lst)) 1e-9))
    (setq lst (append (reverse (cdr (reverse lst))) (list mx0))))
  lst
)


;; Khoang cach tu p theo huong don vi d toi canh gan nhat cua cac da giac pls (2D); khong cat -> 1e99
(defun rb:ray (p d pls / best pl a b ex ey den t1 t2 px py)
  (setq best 1e99 px (car p) py (cadr p))
  (foreach pl pls
    (setq a (last pl))
    (foreach b pl
      (setq ex (- (car b) (car a)) ey (- (cadr b) (cadr a))
            den (- (* (car d) ey) (* (cadr d) ex)))
      (if (> (abs den) 1e-12)
        (progn
          (setq t1 (/ (- (* (- (car a) px) ey) (* (- (cadr a) py) ex)) den)
                t2 (/ (- (* (- (car a) px) (cadr d)) (* (- (cadr a) py) (car d))) den))
          (if (and (> t1 1e-6) (>= t2 -1e-9) (<= t2 (+ 1.0 1e-9)) (< t1 best)) (setq best t1))))
      (setq a b)))
  best
)


;; ---- CAN DOI: dau phun SAT tuong / SAT phong nam trong dai hep ----
;; Hang/cot cua luoi co the roi dung mep phong hoac mep tuong (vd dai hanh lang hep tren cac phong) -> dau phun de len
;; duong bien. Dau nao cach canh gan nhat < 0.15 * khoang cach toi da va dai trong (tuong/phong 2 ben) rong <= khoang
;; cach toi da thi duoc dua ve GIUA dai. Cac dau cung hang/cot (cung toa do) dich chuyen cung doan neu van nam trong
;; vung va khong sat tuong, de hang khong bi lech.
(defun rb:centerfix (cur wp ru rv mx tol / pls axs mv p dl ax d1 d2 mvd0 mvd1 res nsh q tent k dk key ok m mm)
  (setq pls (cons wp *rb:rooms*) axs (list ru rv) mv nil)
  (foreach p cur
    (setq dl nil)
    (foreach ax axs
      (setq d1 (rb:ray p ax pls)
            d2 (rb:ray p (list (- (car ax)) (- (cadr ax))) pls))
      (setq dl (cons (if (and (< (min d1 d2) (* 0.15 mx)) (<= (+ d1 d2) (+ mx 1e-6)) (< (+ d1 d2) 1e90))
                       (/ (- d1 d2) 2.0)
                       0.0)
                     dl)))
    (setq mv (cons (cons p (reverse dl)) mv)))
  (setq mv (reverse mv) mvd0 nil mvd1 nil)
  (foreach m mv
    (if (> (abs (nth 1 m)) 1e-9) (setq mvd0 (cons (cons (rb:dot (car m) ru) (nth 1 m)) mvd0)))
    (if (> (abs (nth 2 m)) 1e-9) (setq mvd1 (cons (cons (rb:dot (car m) rv) (nth 2 m)) mvd1))))
  (setq res nil nsh 0)
  (foreach m mv
    (setq q (car m) tent nil k 0)
    (foreach ax axs
      (setq dk (nth (1+ k) m))
      (if (< (abs dk) 1e-9)
        (progn
          (setq key (rb:dot (car m) ax))
          (foreach mm (if (= k 0) mvd0 mvd1)
            (if (and (< (abs dk) 1e-9) (< (abs (- (car mm) key)) (* 0.02 mx)))
              (setq dk (cdr mm) tent T)))))
      (setq q (list (+ (car q) (* (car ax) dk)) (+ (cadr q) (* (cadr ax) dk))))
      (setq k (1+ k)))
    (if tent
      (progn
        (setq ok (and (rb:inpoly q wp tol)
                      (not (rb:onbeam q *rb:rooms* (* 0.05 mx) tol))
                      (>= (rb:bdist q wp) (* 0.05 mx))))
        (if (not ok) (setq q (car m)))))
    (if (> (distance q (car m)) 1e-9) (setq nsh (1+ nsh)))
    (setq res (cons q res)))
  (if (> nsh 0)
    (princ (strcat "\n  Can doi: dua " (itoa nsh) " dau sat tuong/phong ve giua dai hep.")))
  (reverse res)
)


;; ---- LOAI DAU TRUNG GIUA CAC VUNG ----
;; Moi vung (phong / hanh lang) duoc rai rieng nen 2 vung ke nhau (vd phong nho + tui hanh lang giua cac phong) co the cho
;; 2 dau cach nhau < 0.5 * khoang cach toi da. Voi moi cap khac vung nhu vay: thu bo 1 dau (uu tien dau cua hanh lang,
;; dau cua phong chi bo neu phong NHO: canh dai nhat <= 0.6 * khoang cach toi da) neu moi diem cua cac vung quanh dau do
;; (o vuong +-mx/2) van nam trong ban kinh 0.7072 * mx cua mot dau con lai (cung tieu chi voi buoc bu phu).
(defun rb:crossdedup (all zl rwalls mx tol / own zpl cur h g o dm rmax st nrm pair done c rest ok i j p ez pl xs ys)
  (setq own nil zpl nil)
  (foreach zr zl
    (setq pl (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts (caddr zr))))
    (setq zpl (cons (cons (caddr zr) pl) zpl))
    (foreach q (cadr zr) (setq own (cons (cons q (caddr zr)) own))))
  (setq cur all dm (* 0.5 mx) rmax (* 0.7072 mx) st (/ mx 8.0) nrm 0)
  (foreach h all
    (if (member h cur)
      (progn
        (setq g nil)
        (foreach o cur
          (if (and (not (equal o h 1e-9))
                   (< (distance h o) dm)
                   (not (equal (cdr (assoc h own)) (cdr (assoc o own))))
                   (or (null g) (< (distance h o) (distance h g))))
            (setq g o)))
        (if g
          (progn
            (setq pair (if (member (cdr (assoc h own)) rwalls) (list g h) (list h g)) done nil)
            (foreach c pair
              (if (not done)
                (progn
                  (setq ez (cdr (assoc c own)) ok T)
                  ;; phong chi duoc bo dau neu la phong nho
                  (if (member ez rwalls)
                    (progn
                      (setq pl (cdr (assoc ez zpl))
                            xs (mapcar 'car pl) ys (mapcar 'cadr pl))
                      (if (> (max (- (apply 'max xs) (apply 'min xs)) (- (apply 'max ys) (apply 'min ys)))
                             (* 0.6 mx))
                        (setq ok nil))))
                  (setq rest (vl-remove c cur) i 0)
                  (while (and ok (<= i 8))
                    (setq j 0)
                    (while (and ok (<= j 8))
                      (setq p (list (+ (- (car c) (* 0.5 mx)) (* i st)) (+ (- (cadr c) (* 0.5 mx)) (* j st))))
                      (if (and (vl-some '(lambda (z2) (rb:inpoly p (cdr z2) tol)) zpl)
                               (not (vl-some '(lambda (s) (<= (distance p s) (+ rmax 1e-6))) rest)))
                        (setq ok nil))
                      (setq j (1+ j)))
                    (setq i (1+ i)))
                  (if ok (setq cur rest nrm (1+ nrm) done T))))))))))
  (if (> nrm 0)
    (princ (strcat "\nBo " (itoa nrm) " dau trung giua cac vung (cach nhau < 1/2 khoang cach toi da, vung van duoc phu).")))
  cur
)


;; ---- VUNG GO GHE (da giac truc giao co nhieu buoc nho: cot nhu, tuong lech, ham tuong...) ----
;; Cat luoi theo TOAN BO toa do dinh sinh ra nhieu o hep (vai tram mm); moi o hep tu rai dau phun rieng nen
;; dau phun dom thanh cum doc tuong va "chiem cho" dau phun dung. Cach xu ly (chi cho DAU PHUN):
;;  1. gop cac toa do dinh cach nhau <= 0.15 * khoang cach toi da (buoc nho coi nhu nhieu), rai theo o lon;
;;  2. bo dau phun roi vao cho lom (ngoai da giac that);
;;  3. bo dau phun DU: gan dau khac < 0.6 * khoang cach toi da va vung quanh no van duoc cac dau con lai phu (rb:covok);
;;  4. lay mau canh tuong + ben trong, cho nao cach dau phun gan nhat > 0.7072 * khoang cach toi da thi bo sung 1 dau.
(defun rb:jagfix (lst wp ru rv amin0 pmin0 lr lp mx stp tol beams /
                  bp cur rest ord dm rmax stepv smp a b len n i aa rr pt best dd x nq f cc be p n0 nin nrm nadd)
  (setq bp nil n0 (length lst))
  (foreach be beams
    (setq rest (mapcar '(lambda (v) (list (car v) (cadr v))) (rb:polypts be)))
    (if (>= (length rest) 3) (setq bp (cons rest bp))))
  ;; nha cong cong: cac phong se bi khoet khoi hanh lang -> coi nhu dam (khong yeu cau phu, dau trong phong khong tinh)
  (foreach be *rb:rooms* (if (>= (length be) 3) (setq bp (cons be bp))))
  ;; (2) loc theo da giac that
  (setq cur (vl-remove-if-not '(lambda (p) (rb:inpoly p wp tol)) lst))
  (if *rb:rooms* (setq cur (vl-remove-if '(lambda (p) (rb:onbeam p *rb:rooms* 0.0 tol)) cur)))
  (setq nin (length cur))
  ;; (2b) can doi dau sat tuong / sat phong trong dai hep
  (if (> (length cur) 0) (setq cur (rb:centerfix cur wp ru rv mx tol)))
  ;; (3) bo dau phun du (uu tien dau sat tuong truoc)
  (setq dm (* 0.6 mx)
        ord (np:sortkey cur '(lambda (p) (rb:bdist p wp))))
  (foreach b ord
    (if (and (cdr cur)
             (vl-some '(lambda (s) (and (not (equal s b 1e-9)) (< (distance b s) dm))) cur))
      (progn
        (setq rest (vl-remove b cur))
        (if (rb:covok b rest bp wp mx tol) (setq cur rest)))))
  (setq nrm (- nin (length cur)))
  ;; (4) bu phu
  (setq rmax (if *rb:rmax* *rb:rmax* (* 0.7072 mx)) stepv (/ mx 4.0) smp nil a (last wp))
  (foreach b wp
    (setq len (distance a b) n (max 1 (fix (+ 0.999 (/ len stepv)))) i 0)
    (repeat n
      (setq smp (cons (list (+ (car a) (* (/ (float i) n) (- (car b) (car a))))
                            (+ (cadr a) (* (/ (float i) n) (- (cadr b) (cadr a)))))
                      smp))
      (setq i (1+ i)))
    (setq a b))
  (setq aa (+ amin0 (/ stepv 2.0)))
  (while (< aa (+ amin0 lr))
    (setq rr (+ pmin0 (/ stepv 2.0)))
    (while (< rr (+ pmin0 lp))
      (setq pt (list (+ (* aa (car ru)) (* rr (car rv)))
                     (+ (* aa (cadr ru)) (* rr (cadr rv)))))
      (if (rb:inpoly pt wp tol) (setq smp (cons pt smp)))
      (setq rr (+ rr stepv)))
    (setq aa (+ aa stepv)))
  (setq nadd 0)
  (foreach pt (reverse smp)
    (if (not (rb:onbeam pt bp 0.0 tol))
      (progn
        (setq best nil dd 1e99)
        (foreach p cur
          (setq x (distance pt p))
          (if (< x dd) (setq dd x best p)))
        (if (and best (> dd (+ rmax 1e-6)))
          (progn
            (setq nq nil)
            (foreach f '(0.25 0.4 0.55 0.7)
              (if (null nq)
                (progn
                  (setq cc (list (+ (car pt) (* (/ (* f mx) dd) (- (car best) (car pt))))
                                 (+ (cadr pt) (* (/ (* f mx) dd) (- (cadr best) (cadr pt))))))
                  (if (and (rb:inpoly cc wp tol) (not (rb:onbeam cc bp 0.0 tol))) (setq nq cc)))))
            (if nq (setq cur (cons nq cur) nadd (1+ nadd))))))))
  (if (null cur) (setq cur lst))
  (if (or (> (- n0 nin) 0) (> nrm 0) (> nadd 0))
    (princ (strcat "\n  Vung go ghe: bo " (itoa (- n0 nin)) " dau ngoai vung, " (itoa nrm) " dau du, bo sung " (itoa nadd) " dau.")))
  cur
)


;; DAU BAO mai phang: phong nho (ke ca hinh L) ma 1 dau bao da phu het thi chi dat 1 dau.
;; wz = da giac phong; mx = k/c toi da; rfar = ban kinh phu toi da. Tra ve (x y) hoac nil.
(defun rb:det1 (wz mx rfar / x0 x1 y0 y1 i j p d bd best n)
  (setq x0 (apply 'min (mapcar 'car wz))  x1 (apply 'max (mapcar 'car wz))
        y0 (apply 'min (mapcar 'cadr wz)) y1 (apply 'max (mapcar 'cadr wz))
        n 24 bd 1e99 best nil)
  (if (and (<= (- x1 x0) (+ mx 1e-6)) (<= (- y1 y0) (+ mx 1e-6)))
    (progn
      (setq i 0)
      (repeat n
        (setq j 0)
        (repeat n
          (setq p (list (+ x0 (* (/ (+ i 0.5) n) (- x1 x0)))
                        (+ y0 (* (/ (+ j 0.5) n) (- y1 y0)))))
          (if (rb:inpoly p wz 0.0)
            (progn
              (setq d (apply 'max (mapcar '(lambda (q) (distance p q)) wz)))
              (if (< d bd) (setq bd d best p))))
          (setq j (1+ j)))
        (setq i (1+ i)))
      (if (and best (<= bd (+ rfar 1e-6))) best)))
)


;; ============================================================
;; DAU BAO mai phang - HANH LANG / VUNG KHONG CHU NHAT  (tien to rz:)
;;  1. rz:wallfix : dau bao KHONG dat len tuong. Tuong = (a) trong/sat canh polyline phong <= 100 mm,
;;     (b) khe giua 2 polyline phong <= nguong "khe tuong" (PCKHAIBAO, mac dinh toi thieu 100 mm) -> coi la 1 buoc tuong,
;;     (c) sat canh polyline vung <= 100 mm. Dau roi vao do duoc dich ra cho trong gan nhat (<= 800 mm);
;;     khong dich duoc ma nam tren tuong phong -> bo.
;;  2. rb:detprune: vung hanh lang chu T / chu L duoc chia thanh nhieu hinh chu nhat -> bo dau du
;;     (dau nao ma moi diem no phu deu da nam trong pham vi phu cua dau khac thi bo).
;; ============================================================
(defun rz:safe (fn args dflt / r)
  (setq r (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p r)
    (progn (princ (strcat "\n[!] " (vl-princ-to-string fn) ": " (vl-catch-all-error-message r))) dflt)
    r)
)


;; khe tuong (don vi ban ve): >= 100 mm, hoac theo nguong khe tuong da khai bao
(defun rz:gapw (fac)
  (max (* fac 0.1) (if (pc:gapon) (* fac (/ (pc:gapmm) 1000.0)) 0.0))
)


;; Diem p co nam tren tuong khong?  wz = da giac vung (hoac nil), rooms = cac polyline phong (hoac nil)
(defun rz:inwall (p wz rooms m g / d1 d2 d in w pl)
  (setq d1 1e99 d2 1e99 in nil)
  (foreach pl rooms
    (if (rb:inpoly p pl 0.0) (setq in T))
    (setq d (rb:bdist p pl))
    (cond ((< d d1) (setq d2 d1 d1 d))
          ((< d d2) (setq d2 d))))
  (setq w (if wz (rb:bdist p wz) 1e99))
  (or in (<= d1 m) (<= w m)
      (and (< d2 1e90) (<= d1 g) (<= d2 g) (<= (+ d1 d2) (+ g 1e-6)))
      ;; khe giua bien polyline vung (tuong bao / hanh lang) va polyline phong <= nguong -> cung la tuong
      (and (< d1 1e90) (<= d1 g) (<= w g) (<= (+ d1 w) (+ g 1e-6))))
)


;; Dich p ra cho trong gan nhat (vong tron tang dan, cach tuong >= 2m); nil neu khong co
(defun rz:nudge (p wz rooms m g / k a c r found)
  (setq k 1 found nil)
  (while (and (null found) (<= k 16))
    (setq r (* k 0.5 m) a 0)
    (while (and (null found) (< a 16))
      (setq c (list (+ (car p) (* r (cos (* a (/ pi 8.0)))))
                    (+ (cadr p) (* r (sin (* a (/ pi 8.0)))))))
      (if (and (rb:inpoly c wz 0.0) (not (rz:inwall c wz rooms (* 2.0 m) g)))
        (setq found c))
      (setq a (1+ a)))
    (setq k (1+ k)))
  found
)


(defun rz:wallfix (lst wz rooms m g / out p q nmv ndl)
  (setq out nil nmv 0 ndl 0)
  (foreach p lst
    (if (rz:inwall p wz rooms m g)
      (cond
        ((setq q (rz:nudge p wz rooms m g)) (setq out (cons q out) nmv (1+ nmv)))
        ((rz:inwall p nil rooms m g) (setq ndl (1+ ndl)))      ; nam tren tuong phong / khe tuong, khong dich duoc -> bo
        (T (setq out (cons p out))))                            ; chi sat bien vung, khong co cho -> giu
      (setq out (cons p out))))
  (if (> (+ nmv ndl) 0)
    (princ (strcat "\n  Dau bao sat tuong / nam trong khe tuong: dich ra " (itoa nmv) ", bo " (itoa ndl) ".")))
  (reverse out)
)


;; Khoang cach nho nhat tu diem pt den bien vung wz va cac phong rl
;; Doan a-b co nam tron trong phan hanh lang tu do (trong vung, ngoai phong) khong?
(defun rz:segfree (a b wz rl s / dd n k p ok rm)
  (setq dd (distance a b) n (1+ (fix (/ dd (max 1.0 (* 0.5 s))))) k 1 ok T)
  (while (and ok (< k n))
    (setq p (list (+ (car a) (* (/ (float k) n) (- (car b) (car a))))
                  (+ (cadr a) (* (/ (float k) n) (- (cadr b) (cadr a))))))
    (if (not (rb:inpoly p wz 0.0)) (setq ok nil))
    (foreach rm rl (if (and ok (rb:inpoly p rm 0.0)) (setq ok nil)))
    (setq k (1+ k)))
  ok
)


;; Hai dau LIEN KE (nhin thay nhau trong hanh lang, khong co dau thu 3 nam giua) ma cach nhau > mx thi them dau o giua.
;; (Dau o khu vuc khac - vd sanh/hanh lang ngang - khong tinh la nam giua: no cach doan noi > 0,2 mx.)
(defun rz:fillgaps (lst wz rl mx s g m / out changed it i j a b dd c ok mid nadd)
  (setq out lst changed T it 0 nadd 0)
  (while (and changed (< it 30))
    (setq changed nil it (1+ it) i 0)
    (foreach a out
      (setq j 0)
      (foreach b out
        (if (and (not changed) (< i j))
          (progn
            (setq dd (distance a b))
            (if (> dd (+ mx 1e-6))
              (progn
                (setq ok T)
                (foreach c out
                  (if (and ok (> (distance c a) 1e-6) (> (distance c b) 1e-6)
                           (< (distance c a) dd) (< (distance c b) dd)
                           (< (rb:dseg c a b) (* 0.2 mx)))
                    (setq ok nil)))
                (if (and ok (rz:segfree a b wz rl s))
                  (progn
                    (setq mid (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0)))
                    (if (rz:inwall mid wz rl (* 2.0 m) g)
                      (setq mid (rz:nudge mid wz rl m g)))
                    (if mid
                      (setq out (append out (list mid)) changed T nadd (1+ nadd)))))))))
        (setq j (1+ j)))
      (setq i (1+ i))))
  (if (> nadd 0)
    (princ (strcat "\n  Hanh lang: them " (itoa nadd) " dau o giua cac dau cach nhau > khoang cach toi da.")))
  out
)


(defun rz:clearance (pt wz rl / cl rm)
  (setq cl (rb:bdist pt wz))
  (foreach rm rl (setq cl (min cl (rb:bdist pt rm))))
  cl
)


;; DAU BAO mai phang - HANH LANG co phong (moi dang vung: chu nhat, chu L/T, canh xien):
;;  lay mau phan TU DO (trong vung, ngoai phong, ngoai khe tuong) tren luoi ~ mx/20, roi chon dau theo kieu
;;  "phu tham": moi lan chon diem phu duoc nhieu mau chua phu nhat (|dx|,|dy| <= 0,95*mx/2 va khoang cach <= 0,97*rfar),
;;  uu tien xa tuong (toi 1 m), roi uu tien phia dau vung. Sau do dich tung dau ve noi xa tuong nhat ma van phu du mau cua no.
;;  Tra ve ket qua dang rb:zone (chi (car res) la dung), hoac nil neu khong lam duoc.
(defun rz:corrres (wen rooms mx rfar fac / wz m g hm rf rl rm fr u v umin umax vmin vmax x p q s ar a b pt cl smp ns ia ib c ci i cands unc left best bs sc cov pick lst cnt k d e uk bp bcl cx cy dx dy np ncl ok nmv it out)
  (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen))
        m (* fac 0.1) g (rz:gapw fac) hm (* 0.95 (/ mx 2.0)) rf (* 0.97 rfar) rl nil)
  (foreach rm rooms
    (if (rb:inpoly (rb:ptsmid rm) wz 0.0) (setq rl (cons rm rl))))
  (setq fr (rb:frame wz) u (car fr) v (cadr fr)
        umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
  (foreach p wz
    (setq x (rb:dot p u))
    (if (< x umin) (setq umin x))
    (if (> x umax) (setq umax x))
    (setq x (rb:dot p v))
    (if (< x vmin) (setq vmin x))
    (if (> x vmax) (setq vmax x)))
  (setq s (max (/ mx 20.0) (* fac 0.25)) ar (* (- umax umin) (- vmax vmin)))
  (if (> (/ ar (* s s)) 2500.0) (setq s (sqrt (/ ar 2500.0))))
  ;; mau tu do: (a b pt clearance(<=1 m) la-ung-vien)
  (setq smp nil a (+ umin (/ s 2.0)) ia 0)
  (while (< a umax)
    (setq b (+ vmin (/ s 2.0)) ib 0)
    (while (< b vmax)
      (setq pt (rb:uvpt u v a b))
      (if (and (rb:inpoly pt wz 0.0) (not (rz:inwall pt wz rl m g)))
        (progn
          (setq cl (rz:clearance pt wz rl))
          (setq smp (cons (list a b pt (min cl fac) (and (= (rem ia 2) 0) (= (rem ib 2) 0))) smp))))
      (setq b (+ b s) ib (1+ ib)))
    (setq a (+ a s) ia (1+ ia)))
  (setq smp (reverse smp) ns (length smp))
  (if (< ns 1)
    nil
    (progn
      ;; danh sach chi so mau ma moi ung vien phu
      (setq cands nil)
      (foreach c smp
        (if (or (nth 4 c) (< ns 400))
          (progn
            (setq ci nil i 0)
            (foreach q smp
              (if (and (<= (abs (- (car q) (car c))) hm) (<= (abs (- (cadr q) (cadr c))) hm)
                       (<= (distance (list (car q) (cadr q)) (list (car c) (cadr c))) rf))
                (setq ci (cons i ci)))
              (setq i (1+ i)))
            (setq cands (cons (list ci (nth 3 c) (car c) (nth 2 c) (cadr c)) cands)))))
      (setq cands (reverse cands))
      ;; phu tham
      (setq unc (vlax-make-safearray vlax-vbInteger (cons 0 (1- ns))) i 0)
      (repeat ns (vlax-safearray-put-element unc i 1) (setq i (1+ i)))
      (setq left ns lst nil it 0)
      (while (and (> left 0) (< (length lst) 200))
        (setq best nil bs -1.0)
        (foreach c cands
          (setq cov 0)
          (foreach i (car c)
            (if (= (vlax-safearray-get-element unc i) 1) (setq cov (1+ cov))))
          (if (> cov 0)
            (progn
              (setq sc (+ cov (* 0.4 (/ (cadr c) fac)) (* 0.02 (- 1.0 (/ (- (nth 2 c) umin) (max 1e-9 (- umax umin)))))))
              (if (> sc bs) (setq bs sc best c)))))
        (if (null best)
          (setq left 0)
          (progn
            (setq lst (cons best lst))
            (foreach i (car best)
              (if (= (vlax-safearray-get-element unc i) 1)
                (progn (vlax-safearray-put-element unc i 0) (setq left (1- left))))))))
      (setq lst (reverse lst))
      ;; moi mau: so dau dang phu
      (setq cnt (vlax-make-safearray vlax-vbInteger (cons 0 (1- ns))) i 0)
      (repeat ns (vlax-safearray-put-element cnt i 0) (setq i (1+ i)))
      (foreach c lst
        (foreach i (car c)
          (vlax-safearray-put-element cnt i (1+ (vlax-safearray-get-element cnt i)))))
      ;; dich tung dau ve noi xa tuong nhat nhung van phu du cac mau chi minh no phu
      (setq out nil nmv 0)
      (foreach c lst
        (setq uk nil)
        (foreach i (car c)
          (if (= (vlax-safearray-get-element cnt i) 1) (setq uk (cons (nth i smp) uk))))
        (setq bp (nth 3 c) bcl (min (rz:clearance (nth 3 c) wz rl) fac) cx (nth 2 c) cy (nth 4 c))
        (setq d -2)
        (while (<= d 2)
          (setq e -2)
          (while (<= e 2)
            (if (not (and (= d 0) (= e 0)))
              (progn
                (setq dx (+ (nth 2 c) (* d (/ s 4.0))) dy (+ (nth 4 c) (* e (/ s 4.0))))
                (setq np (rb:uvpt u v dx dy))
                (if (and (rb:inpoly np wz 0.0) (not (rz:inwall np wz rl (* 3.0 m) g)))
                  (progn
                    (setq ncl (min (rz:clearance np wz rl) fac) ok T)
                    (foreach q uk
                      (if (and ok
                               (not (and (<= (abs (- (car q) dx)) hm) (<= (abs (- (cadr q) dy)) hm)
                                         (<= (distance (list (car q) (cadr q)) (list dx dy)) rf))))
                        (setq ok nil)))
                    (if (and ok (> ncl (+ bcl (* 0.02 fac))))
                      (setq bp np bcl ncl cx dx cy dy nmv (1+ nmv)))))))
            (setq e (1+ e)))
          (setq d (1+ d)))
        (setq out (cons bp out)))
      (setq out (reverse out))
      (if out (setq out (rz:fillgaps out wz rl mx s g m)))
      (princ (strcat "\n  Hanh lang co phong: rai theo vung tu do (" (itoa ns) " diem mau) -> " (itoa (length out)) " dau."))
      (if out (list out 0 nil nil 0 0 nil 0 1 nil) nil)))
)


;; ============================================================
;;  HANH LANG NHA CONG CONG - DAU BAO (khoi / nhiet mai phang) bo tri theo TRUC TAM hanh lang
;;   1. Dau bao luon dat tren duong truc tam cua hanh lang.
;;   2. Tai giao diem cac duong truc tam luon co 1 dau bao.
;;   3. K/c giua cac dau <= khoang cach toi da da khai bao, moi khoang dam (giua 2 dam) co dau rieng,
;;      dau khong dat tren dam. Dau cuoi hanh lang cach tuong <= 1/2 khoang cach.
;;  Cach lam: lay phan TU DO cua vung (trong vung, ngoai phong, ngoai khe tuong) tren luoi toa do dinh,
;;  chia thanh cac DAI (chu nhat) theo phuong dai; moi dai co 1 truc tam, dau truc keo toi truc cua dai cat
;;  no. Vung khong phai da giac truc giao, hoac co dai rong hon *rz:cwmax* (m), hoac khong lam duoc -> tra nil
;;  (quay ve cach rai cu).
;; ============================================================
(if (null *rz:cwmax*) (setq *rz:cwmax* 4.5))
   ; be rong toi da cua hanh lang (m); rong hon -> khong coi la hanh lang
(if (null *rz:cwmin*) (setq *rz:cwmin* 0.6))
   ; be rong toi thieu (m); hep hon (khe giua 2 phong, ho ky thuat) -> khong coi la hanh lang

;; o luoi (i j) cua luoi fl (danh sach cot) -> gia tri, nil neu ngoai luoi
(defun pzb:gcell (fl i j)
  (and (>= i 0) (>= j 0) (< i (length fl)) (< j (length (car fl))) (nth j (nth i fl)))
)


(defun rz:ceil (x / n)
  (setq n (fix x))
  (if (> (- x n) 1e-6) (1+ n) n)
)


;; chieu dai doan lien tuc cac o tu do chua o (i j), theo phuong "H" (doc u) hoac "V" (doc v)
(defun pzb:runlen (fl ua va i j dir / lo hi)
  (if (= dir "H")
    (progn
      (setq lo i hi i)
      (while (pzb:gcell fl (1- lo) j) (setq lo (1- lo)))
      (while (pzb:gcell fl (1+ hi) j) (setq hi (1+ hi)))
      (- (nth (1+ hi) ua) (nth lo ua)))
    (progn
      (setq lo j hi j)
      (while (pzb:gcell fl i (1- lo)) (setq lo (1- lo)))
      (while (pzb:gcell fl i (1+ hi)) (setq hi (1+ hi)))
      (- (nth (1+ hi) va) (nth lo va))))
)


;; vai tro tung o: "H" neu doan lien tuc doc u dai hon doc v (o thuoc hanh lang nam ngang), nguoc lai "V"
(defun pzb:roles (fl ua va / out col i j rh rv)
  (setq out nil i 0)
  (repeat (length fl)
    (setq col nil j 0)
    (repeat (length (car fl))
      (if (nth j (nth i fl))
        (progn
          (setq rh (pzb:runlen fl ua va i j "H") rv (pzb:runlen fl ua va i j "V"))
          (setq col (cons (if (>= rh rv) "H" "V") col)))
        (setq col (cons nil col)))
      (setq j (1+ j)))
    (setq out (cons (reverse col) out) i (1+ i)))
  (reverse out)
)


(defun pzb:rl (rl dir a b)
  (if (= dir "H") (pzb:gcell rl a b) (pzb:gcell rl b a))
)


;; Cac DAI (chu nhat) cung vai tro: (o x0 x1 y0 y1). Gop cac o lien tiep cung vai tro thanh doan, roi gop cac doan
;; giong het nhau o hang/cot ke tiep.
(defun pzb:bands (rl ua va dir / na nb a b a0 found out bd)
  (setq na (if (= dir "H") (length rl) (length (car rl)))
        nb (if (= dir "H") (length (car rl)) (length rl))
        out nil b 0)
  (while (< b nb)
    (setq a 0)
    (while (< a na)
      (if (equal (pzb:rl rl dir a b) dir)
        (progn
          (setq a0 a)
          (while (equal (pzb:rl rl dir (1+ a) b) dir) (setq a (1+ a)))
          (setq found nil)
          (foreach bd out
            (if (and (null found) (= (car bd) a0) (= (cadr bd) a) (= (cadddr bd) (1- b)))
              (setq found bd)))
          (if found
            (setq out (subst (list a0 a (caddr found) b) found out))
            (setq out (cons (list a0 a b b) out)))))
      (setq a (1+ a)))
    (setq b (1+ b)))
  (mapcar '(lambda (bd)
             (if (= dir "H")
               (list "H" (nth (car bd) ua) (nth (1+ (cadr bd)) ua) (nth (caddr bd) va) (nth (1+ (cadddr bd)) va))
               (list "V" (nth (caddr bd) ua) (nth (1+ (cadddr bd)) ua) (nth (car bd) va) (nth (1+ (cadr bd)) va))))
          (reverse out))
)


(defun rz:bw (bd) (if (= (car bd) "H") (- (nth 4 bd) (nth 3 bd)) (- (nth 2 bd) (nth 1 bd))))

(defun rz:bl (bd) (if (= (car bd) "H") (- (nth 2 bd) (nth 1 bd)) (- (nth 4 bd) (nth 3 bd))))


;; Hai dau cua dai bd co cham dai khac phuong (nam trong bands) khong?  Tra ve (dai-o-dau-thap dai-o-dau-cao)
(defun rz:touch (bd bands tol / o lo hi c y)
  (setq o (car bd) lo nil hi nil)
  (foreach y bands
    (if (/= (car y) o)
      (if (= o "H")
        (progn
          (setq c (/ (+ (nth 3 bd) (nth 4 bd)) 2.0))
          (if (and (>= c (- (nth 3 y) tol)) (<= c (+ (nth 4 y) tol)))
            (progn
              (if (and (null lo) (< (abs (- (nth 2 y) (nth 1 bd))) tol)) (setq lo y))
              (if (and (null hi) (< (abs (- (nth 1 y) (nth 2 bd))) tol)) (setq hi y)))))
        (progn
          (setq c (/ (+ (nth 1 bd) (nth 2 bd)) 2.0))
          (if (and (>= c (- (nth 1 y) tol)) (<= c (+ (nth 2 y) tol)))
            (progn
              (if (and (null lo) (< (abs (- (nth 4 y) (nth 3 bd))) tol)) (setq lo y))
              (if (and (null hi) (< (abs (- (nth 3 y) (nth 4 bd))) tol)) (setq hi y))))))))
  (list lo hi)
)


;; Dai bd la phan mo rong 1 ben (ke canh dai, chong >= 50% chieu dai) cua 1 dai cung phuong lon hon?
(defun rz:sidebay (bd bands tol / o y adj ov found)
  (setq o (car bd) found nil)
  (foreach y bands
    (if (and (null found) (equal (car y) o) (not (equal y bd)))
      (progn
        (if (= o "H")
          (setq adj (or (< (abs (- (nth 4 y) (nth 3 bd))) tol) (< (abs (- (nth 3 y) (nth 4 bd))) tol))
                ov (- (min (nth 2 y) (nth 2 bd)) (max (nth 1 y) (nth 1 bd))))
          (setq adj (or (< (abs (- (nth 2 y) (nth 1 bd))) tol) (< (abs (- (nth 1 y) (nth 2 bd))) tol))
                ov (- (min (nth 4 y) (nth 4 bd)) (max (nth 3 y) (nth 3 bd)))))
        (if (and adj (>= ov (* 0.5 (rz:bl bd))) (> (* (rz:bw y) (rz:bl y)) (* (rz:bw bd) (rz:bl bd))))
          (setq found T)))))
  found
)


;; Truc tam cua dai: (o c t0 t1 w).  Dau truc cham dai khac phuong thi keo toi truc cua dai do.
(defun rz:mkaxis (bd tl / lo hi)
  (setq lo (car tl) hi (cadr tl))
  (if (= (car bd) "H")
    (list "H" (/ (+ (nth 3 bd) (nth 4 bd)) 2.0)
          (if lo (/ (+ (nth 1 lo) (nth 2 lo)) 2.0) (nth 1 bd))
          (if hi (/ (+ (nth 1 hi) (nth 2 hi)) 2.0) (nth 2 bd))
          (rz:bw bd))
    (list "V" (/ (+ (nth 1 bd) (nth 2 bd)) 2.0)
          (if lo (/ (+ (nth 3 lo) (nth 4 lo)) 2.0) (nth 3 bd))
          (if hi (/ (+ (nth 3 hi) (nth 4 hi)) 2.0) (nth 4 bd))
          (rz:bw bd)))
)


;; Gop cac truc cung phuong, cung toa do, noi tiep / chong nhau
(defun rz:mergeax (axs tol / out ax o2 found)
  (setq out nil)
  (foreach ax axs
    (setq found nil)
    (foreach o2 out
      (if (and (null found) (= (car o2) (car ax)) (< (abs (- (cadr o2) (cadr ax))) tol)
               (<= (nth 2 ax) (+ (nth 3 o2) tol)) (>= (nth 3 ax) (- (nth 2 o2) tol)))
        (setq found o2)))
    (if found
      (setq out (subst (list (car found) (cadr found)
                             (min (nth 2 found) (nth 2 ax)) (max (nth 3 found) (nth 3 ax))
                             (max (nth 4 found) (nth 4 ax)))
                       found out))
      (setq out (append out (list ax)))))
  out
)


;; Cac khoang dam cat ngang truc ax: ((t0 . t1) ...) theo toa do doc truc.  Dam cat ngang khi no phu >= 60% be rong
;; hanh lang va ngan (doc truc) hon dai (ngang truc).
(defun rz:acuts (ax beams u v tol / out bm pts a0 a1 b0 b1 x hw ov o q)
  (setq out nil o (car ax) hw (/ (nth 4 ax) 2.0))
  (foreach bm beams
    (setq pts (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts bm))
          a0 1e99 a1 -1e99 b0 1e99 b1 -1e99)
    (if (>= (length pts) 3)
      (progn
        (foreach q pts
          (setq x (rb:dot q (if (= o "H") u v)))
          (if (< x a0) (setq a0 x))
          (if (> x a1) (setq a1 x))
          (setq x (rb:dot q (if (= o "H") v u)))
          (if (< x b0) (setq b0 x))
          (if (> x b1) (setq b1 x)))
        (setq ov (- (min b1 (+ (cadr ax) hw)) (max b0 (- (cadr ax) hw))))
        (if (and (>= ov (* 0.6 2.0 hw)) (< (- a1 a0) (- b1 b0))
                 (> a1 (+ (nth 2 ax) tol)) (< a0 (- (nth 3 ax) tol)))
          (setq out (cons (cons (max a0 (nth 2 ax)) (min a1 (nth 3 ax))) out))))))
  out
)


;; Cac vi tri dau tren khoang [p q]; ea / eb = "H" (da co dau co dinh o dau do: nut giao) hoac "W" (tuong / dam).
;;   H-H: chia deu, khoang <= sl.   H-W: chia deu tu dau H, dau cuoi cach tuong = 1/2 khoang.
;;   W-W: chia deu, 2 dau ngoai cach tuong = 1/2 khoang.
(defun rz:fill (p q ea eb sl g / ln n m s out k)
  (setq ln (- q p) out nil)
  (cond
    ((< ln g) nil)
    ((and (= ea "H") (= eb "H"))
     (setq n (rz:ceil (/ ln sl)) k 1)
     (while (< k n) (setq out (cons (+ p (* k (/ ln n))) out) k (1+ k))))
    ((= ea "H")
     (setq m (max 0 (rz:ceil (- (/ ln sl) 0.5))) s (/ ln (+ m 0.5)) k 1)
     (while (<= k m) (setq out (cons (+ p (* k s)) out) k (1+ k))))
    ((= eb "H")
     (setq m (max 0 (rz:ceil (- (/ ln sl) 0.5))) s (/ ln (+ m 0.5)) k 1)
     (while (<= k m) (setq out (cons (- q (* k s)) out) k (1+ k))))
    (T
     (setq n (max 1 (rz:ceil (/ ln sl))) s (/ ln n) k 0)
     (while (< k n) (setq out (cons (+ p (* (+ k 0.5) s)) out) k (1+ k)))))
  (reverse out)
)


;; Cac vi tri dau (toa do doc truc) tren truc ax.  fx = vi tri cac nut giao (da co dau), cuts = khoang dam.
(defun rz:place (ax fx cuts sl g tol / t0 t1 segs sg bs be inner pts hs he i np out f p q)
  (setq t0 (nth 2 ax) t1 (nth 3 ax) out nil)
  (setq segs (rb:segs (- t1 t0) (mapcar '(lambda (c) (cons (- (car c) t0) (- (cdr c) t0))) cuts)))
  (foreach sg segs
    (setq bs (+ t0 (car sg)) be (+ t0 (cdr sg)) inner nil hs nil he nil)
    (foreach f fx
      (cond ((< (abs (- f bs)) tol) (setq hs T))
            ((< (abs (- f be)) tol) (setq he T))
            ((and (> f bs) (< f be)) (setq inner (cons f inner)))))
    (setq pts (append (list bs) (vl-sort inner '<) (list be)) np (length pts) i 0)
    (while (< i (1- np))
      (setq p (nth i pts) q (nth (1+ i) pts))
      (setq out (append out
                        (rz:fill p q
                                 (if (and (= i 0) (not hs)) "W" "H")
                                 (if (and (= i (- np 2)) (not he)) "W" "H")
                                 sl g)))
      (setq i (1+ i))))
  out
)


;; Nut giao nam duoi dam -> dich dau ra mep khoang dam gan nhat (van tren truc tam cua truc ngang / doc do), cach mep clr
(defun rz:nodeshift (nd axs beams u v tol clr / out ax c k done)
  (setq out nd done nil)
  (foreach ax axs
    (if (and (not done)
             (< (abs (- (if (= (car ax) "H") (cadr nd) (car nd)) (cadr ax))) tol))
      (progn
        (setq k (if (= (car ax) "H") (car nd) (cadr nd)))
        (foreach c (rz:acuts ax beams u v tol)
          (if (and (not done) (> k (- (car c) 1e-6)) (< k (+ (cdr c) 1e-6)))
            (progn
              (setq k (if (< (- k (car c)) (- (cdr c) k)) (- (car c) clr) (+ (cdr c) clr)) done T)
              (setq out (if (= (car ax) "H") (list k (cadr nd)) (list (car nd) k)))))))))
  out
)


(defun rz:covers (h pt u v hx rfar / d)
  (setq d (list (- (car pt) (car h)) (- (cadr pt) (cadr h))))
  (and (<= (abs (rb:dot d u)) hx) (<= (abs (rb:dot d v)) hx) (<= (distance pt h) (* 1.001 rfar)))
)


;; Cac diem mau tu do (trong vung, ngoai phong, ngoai tuong) chua duoc dau nao phu
(defun rz:uncov (hs wz rl u v mx rfar fac / m g hx s ar umin umax vmin vmax x p a b pt out h cv)
  (setq m (* fac 0.1) g (rz:gapw fac) hx (* 0.51 mx) umin 1e99 umax -1e99 vmin 1e99 vmax -1e99 out nil)
  (foreach p wz
    (setq x (rb:dot p u))
    (if (< x umin) (setq umin x))
    (if (> x umax) (setq umax x))
    (setq x (rb:dot p v))
    (if (< x vmin) (setq vmin x))
    (if (> x vmax) (setq vmax x)))
  (setq s (max (/ mx 20.0) (* fac 0.25)) ar (* (- umax umin) (- vmax vmin)))
  (if (> (/ ar (* s s)) 2500.0) (setq s (sqrt (/ ar 2500.0))))
  (setq a (+ umin (/ s 2.0)))
  (while (< a umax)
    (setq b (+ vmin (/ s 2.0)))
    (while (< b vmax)
      (setq pt (rb:uvpt u v a b))
      (if (and (rb:inpoly pt wz 0.0) (not (rz:inwall pt wz rl m g)))
        (progn
          (setq cv nil)
          (foreach h hs (if (and (not cv) (rz:covers h pt u v hx rfar)) (setq cv T)))
          (if (not cv) (setq out (cons pt out)))))
      (setq b (+ b s)))
    (setq a (+ a s)))
  (reverse out)
)


;; Lo cho khu hanh lang wen: cac phong (rooms) + cac khu HANH LANG khac nam tron ben trong wen (khung hanh lang long nhau).
;;  Hanh lang vong = vung giua 2 khung long nhau -> khung trong la lo, nen vong chi con dai rong ~3 m -> rai duoc theo truc tam.
(defun rz:nestholes (wen hallz rooms / wz zp ze out)
  (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen)) out rooms)
  (foreach ze hallz
    (if (not (equal ze wen))
      (progn
        (setq zp (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts ze)))
        (if (and (>= (length zp) 3)
                 (< (rb:parea zp) (rb:parea wz))
                 (vl-every '(lambda (q) (rb:inpoly q wz 0.0)) zp))
          (setq out (cons zp out))))))
  out
)


;; BUOC KIEM TRA PHU CUOI cho khu HANH LANG nha cong cong (moi nhanh rai: truc tam / vung tu do / rb:zone):
;;  cho nao trong khu (ngoai phong, ngoai khu hanh lang long ben trong, ngoai tuong) chua duoc dau nao phu
;;  (|dx|,|dy| <= 0,51*mx va khoang cach <= rfar) thi them dau (toi da 40), roi dich khoi tuong.
;;  Dung cho HANH LANG VONG: vung giua 2 khung tuong hanh lang long nhau.
(defun rz:patch (lst wen zlist rooms mx rfar fac / wz rl ze zp fr u v hx uc rest q p nadd add m g)
  (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen))
        m (* fac 0.1) g (rz:gapw fac) rl nil)
  (foreach q rooms
    (if (rb:inpoly (rb:ptsmid q) wz 0.0) (setq rl (cons q rl))))
  ;; khu hanh lang long ben trong (nam tron trong wz) -> xem nhu lo, khu do tu ban dau bao rieng
  (foreach ze zlist
    (if (not (equal ze wen))
      (progn
        (setq zp (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts ze)))
        (if (and (>= (length zp) 3)
                 (< (rb:parea zp) (rb:parea wz))
                 (vl-every '(lambda (q) (rb:inpoly q wz 0.0)) zp))
          (setq rl (cons zp rl))))))
  (setq fr (rb:frame wz) u (car fr) v (cadr fr) hx (* 0.51 mx)
        uc (rz:uncov lst wz rl u v mx rfar fac) add nil nadd 0)
  (while (and uc (< nadd 40))
    (setq q (car uc) add (cons q add) nadd (1+ nadd) rest nil)
    (foreach p (cdr uc)
      (if (not (rz:covers q p u v hx rfar)) (setq rest (cons p rest))))
    (setq uc (reverse rest)))
  (if add
    (progn
      (setq add (rz:safe 'rz:wallfix (list (reverse add) wz rl m g) (reverse add)))
      (princ (strcat "\n  Hanh lang: kiem tra phu -> them " (itoa (length add)) " dau cho cho chua phu."))
      (append lst add))
    lst)
)


;; ============================================================
;; VE TRUC HANH LANG (duong mau do, net dut) THAY CHO DAU BAO trong hanh lang
;;   *rz:axdraw* = "1" (mac dinh): hanh lang co truc tam -> KHONG rai dau bao, ve truc tam len layer *rz:axlay*
;;   *rz:axdraw* = "0": rai dau bao theo truc tam nhu cu   (go (setq *rz:axdraw* "0") truoc khi chay lenh)
;; ============================================================
(if (null *rz:axdraw*) (setq *rz:axdraw* "1"))

(if (null *rz:axlay*) (setq *rz:axlay* "PC-TRUC-HANH-LANG"))

(setq *rz:axpend* nil *rz:axdone* nil *rz:axheads* nil)


;; them 1 doan truc (p0 p1: toa do WCS) vao danh sach cho ve; bo doan trung (2 dau cach nhau < tol)
(defun rz:axpush (p0 p1 tol / dup s)
  (setq dup nil)
  (foreach s *rz:axpend*
    (if (or (and (< (distance p0 (car s)) tol) (< (distance p1 (cadr s)) tol))
            (and (< (distance p0 (cadr s)) tol) (< (distance p1 (car s)) tol)))
      (setq dup T)))
  (if (not dup) (setq *rz:axpend* (cons (list p0 p1) *rz:axpend*)))
  T
)


;; ve cac truc da gom: LWPOLYLINE mau do, net dut. Tra ve so doan da ve.
(defun rz:axflush ( / lt sc n s ls)
  (setq n 0)
  (if *rz:axpend*
    (progn
      (if (not (tblsearch "LTYPE" "DASHED"))
        (vl-catch-all-apply 'entmake
          (list (list '(0 . "LTYPE") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLinetypeTableRecord")
                      '(2 . "DASHED") '(70 . 0) '(3 . "Dashed __ __ __ __") '(72 . 65) '(73 . 2) '(40 . 19.05)
                      '(49 . 12.7) '(74 . 0) '(49 . -6.35) '(74 . 0)))))
      (setq lt (if (tblsearch "LTYPE" "DASHED") "DASHED" "Continuous"))
      (if (not (tblsearch "LAYER" *rz:axlay*))
        (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                       (cons 2 *rz:axlay*) '(70 . 0) '(62 . 1) (cons 6 lt))))
      ;; do dai net dut ~ 1,27 m ngoai thuc te: ti le ban ve * he so don vi / LTSCALE hien tai
      (setq ls (getvar "LTSCALE")
            sc (/ (* (if *rb:dscv* *rb:dscv* 100.0) (/ (if *rb:fac* *rb:fac* 1000.0) 1000.0))
                  (if (and ls (> ls 1e-9)) ls 1.0)))
      (foreach s (reverse *rz:axpend*)
        (if (entmakex (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 *rz:axlay*)
                            '(62 . 1) (cons 6 lt) (cons 48 sc)
                            '(100 . "AcDbPolyline") '(90 . 2) '(70 . 0)
                            (cons 10 (list (car (car s)) (cadr (car s))))
                            (cons 10 (list (car (cadr s)) (cadr (cadr s))))))
          (setq n (1+ n))))
      (princ (strcat "\nDa ve " (itoa n) " doan truc hanh lang (mau do, net dut) tren layer " *rz:axlay* "."))))
  (setq *rz:axpend* nil)
  n
)


;; hanh lang co truc: che do ve truc -> gom cac truc vao danh sach cho ve, danh dau *rz:axdone*, tra nil (khong rai dau);
;; che do cu ("0") tra T (rai dau theo truc nhu truoc)
(defun rz:axnodraw (axs u v tol / ax p0 p1 n)
  (if (= *rz:axdraw* "1")
    (progn
      (setq n 0)
      (foreach ax axs
        (if (= (car ax) "H")
          (setq p0 (rb:uvpt u v (nth 2 ax) (cadr ax)) p1 (rb:uvpt u v (nth 3 ax) (cadr ax)))
          (setq p0 (rb:uvpt u v (cadr ax) (nth 2 ax)) p1 (rb:uvpt u v (cadr ax) (nth 3 ax))))
        (if (> (distance p0 p1) tol)
          (progn (rz:axpush p0 p1 tol) (setq n (1+ n)))))
      (setq *rz:axdone* T)
      (princ (strcat "\n  Hanh lang: " (itoa n) " truc tam -> ve duong truc, khong rai dau bao."))
      nil)
    T)
)


;; DAU BAO mai phang - HANH LANG nha cong cong, theo truc tam. Tra ve dang rb:zone (them phan tu thu 11 = T), hoac nil.
(defun rz:axisres0 (wen rooms mx rfar fac beams tol /
                   wz m g ct nt ttol cap fr u v rl rm ok2 a b ev ur vr ua va fl col i j a0 a1 b0 b1 mid ok
                   rls bands b2 kept bd tl axs ax bx nodes nd fx hs q p pp sl hwd cuts tt hx uc rest nadd nax out nwide nfree wmin wmax)
  (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen))
        m (* fac 0.1) g (rz:gapw fac) ttol (* 2.0 tol) ct (max ttol (* 0.1 fac)) nt (+ (max ttol (* 0.1 fac)) (* 0.6 fac))
        cap (min (* fac *rz:cwmax*) (* 2.0 (min (* 0.5 mx) (* 0.97 rfar))))
        rl nil out nil)
  (foreach rm rooms
    (if (rb:inpoly (rb:ptsmid rm) wz 0.0) (setq rl (cons rm rl))))
  (setq fr (rb:frame wz) u (car fr) v (cadr fr))
  ;; phai la da giac truc giao
  (setq ok2 T a (last wz))
  (foreach b wz
    (setq ev (list (- (car b) (car a)) (- (cadr b) (cadr a))))
    (if (and (> (abs (rb:dot ev u)) ct) (> (abs (rb:dot ev v)) ct)) (setq ok2 nil))
    (setq a b))
  (if ok2
    (progn
      ;; luoi toa do dinh vung + dinh phong
      (setq ur (mapcar '(lambda (q) (rb:dot q u)) wz) vr (mapcar '(lambda (q) (rb:dot q v)) wz))
      (foreach rm rl
        (foreach q rm (setq ur (cons (rb:dot q u) ur) vr (cons (rb:dot q v) vr))))
      (setq ua (rb:bps2 ur ct) va (rb:bps2 vr ct))
      (princ (strcat "\n  [chan doan v3] truc tam: luoi " (itoa (length ua)) " x " (itoa (length va))
                     (if (> (* (length ua) (length va)) 4000) " > 4000 o -> BO QUA truc tam" "")
                     ", " (itoa (length rl)) " lo (phong + khung long)."))
      (if (and (> (length ua) 1) (> (length va) 1) (<= (* (length ua) (length va)) 4000))
        (progn
          ;; o tu do: trong vung, ngoai phong, khong manh (be rong > khe tuong)
          (setq fl nil i 0)
          (while (< i (1- (length ua)))
            (setq col nil j 0)
            (while (< j (1- (length va)))
              (setq a0 (nth i ua) a1 (nth (1+ i) ua) b0 (nth j va) b1 (nth (1+ j) va) ok nil)
              (if (and (> (- a1 a0) g) (> (- b1 b0) g))
                (progn
                  (setq mid (rb:uvpt u v (/ (+ a0 a1) 2.0) (/ (+ b0 b1) 2.0)))
                  (if (rb:inpoly mid wz 0.0)
                    (progn
                      (setq ok T)
                      (foreach rm rl (if (and ok (rb:inpoly mid rm 0.0)) (setq ok nil)))))))
              (setq col (cons ok col) j (1+ j)))
            (setq fl (cons (reverse col) fl) i (1+ i)))
          (setq fl (reverse fl))
          (setq rls (pzb:roles fl ua va)
                bands (append (pzb:bands rls ua va "H") (pzb:bands rls ua va "V")))
          ;; dai rong qua lon (> cap) khong phai hanh lang -> chi BO DAI DO (khong bo ca khu); phan do duoc phu
          ;; bang buoc kiem tra phu o cuoi. Con dai hanh lang hep (vd. hanh lang vong 3 m) van rai theo truc tam.
          (setq nfree 0 wmin 1e99 wmax 0.0)
          (princ (strcat "\n  [chan doan v3] vai tro: H=" (itoa (length (pzb:bands rls ua va "H")))
                         " dai, V=" (itoa (length (pzb:bands rls ua va "V"))) " dai; o dau: " (vl-princ-to-string (car rls))))
          (foreach col fl (foreach a col (if a (setq nfree (1+ nfree)))))
          (foreach bd bands (setq wmin (min wmin (rz:bw bd)) wmax (max wmax (rz:bw bd))))
          (princ (strcat "\n  [chan doan v3] " (itoa nfree) " o tu do, " (itoa (length bands)) " dai"
                         (if bands (strcat ", rong " (rtos (/ wmin (/ fac 1000.0)) 2 0) " - " (rtos (/ wmax (/ fac 1000.0)) 2 0) " mm") "")
                         ", cap " (rtos (/ cap (/ fac 1000.0)) 2 0) " mm."))
          (setq nwide 0 b2 nil)
          (foreach bd bands
            (if (> (rz:bw bd) (+ cap 1e-6)) (setq nwide (1+ nwide)) (setq b2 (cons bd b2))))
          (setq bands (reverse b2) ok (and bands T))
          (if (and ok (> nwide 0))
            (princ (strcat "\n  Bo " (itoa nwide) " dai rong > " (rtos (/ cap (/ fac 1000.0)) 2 0) " mm (khong phai hanh lang); phan do phu bang kiem tra phu.")))
          (if (not ok)
            (princ (strcat "\n  Vung co dai rong > " (rtos (/ cap (/ fac 1000.0)) 2 0) " mm hoac khong co dai -> khong rai theo truc tam hanh lang.")))
          (if ok
            (progn
              ;; bo dai qua hep, dai la phan mo rong cua dai lon hon ben canh
              (setq b2 nil)
              (foreach bd bands
                (if (and (>= (rz:bw bd) (* fac *rz:cwmin*)) (not (rz:sidebay bd bands ct)))
                  (setq b2 (cons bd b2))))
              (setq bands (reverse b2))
              ;; bo cac dai ngan (ngach / be nho) khong noi 2 dai khac
              (setq kept nil)
              (foreach bd bands
                (setq tl (rz:touch bd bands ct))
                (if (or (and (car tl) (cadr tl))
                        (and (>= (rz:bl bd) (* 0.25 mx)) (>= (rz:bl bd) (rz:bw bd))))
                  (setq kept (cons bd kept))))
              (setq kept (reverse kept) axs nil)
              (foreach bd kept
                (setq axs (cons (rz:mkaxis bd (rz:touch bd kept ct)) axs)))
              (setq axs (rz:mergeax (rz:mergeax (reverse axs) ct) ct))
              ;; nut giao (khong co truc nao -> khong lam, tra nil)
              (if (and axs (rz:axnodraw axs u v ct)) (progn
              (setq nodes nil)
              (foreach ax axs
                (if (= (car ax) "H")
                  (foreach bx axs
                    (if (and (= (car bx) "V")
                             (>= (cadr bx) (- (nth 2 ax) ct)) (<= (cadr bx) (+ (nth 3 ax) ct))
                             (>= (cadr ax) (- (nth 2 bx) ct)) (<= (cadr ax) (+ (nth 3 bx) ct))
                             (not (vl-some '(lambda (q) (< (distance q (list (cadr bx) (cadr ax))) ct)) nodes)))
                      (setq nodes (cons (list (cadr bx) (cadr ax)) nodes))))))
              (setq nodes (mapcar '(lambda (nd) (rz:nodeshift nd axs beams u v ct (* 0.2 fac))) (reverse nodes)) hs nodes)
              ;; cac dau tren tung truc
              (foreach ax axs
                (setq hwd (/ (nth 4 ax) 2.0)
                      sl (min mx (* 2.0 (sqrt (max 0.0 (- (* 0.97 rfar 0.97 rfar) (* hwd hwd))))))
                      fx nil)
                (foreach nd nodes
                  (if (= (car ax) "H")
                    (if (and (< (abs (- (cadr nd) (cadr ax))) nt)
                             (>= (car nd) (- (nth 2 ax) nt)) (<= (car nd) (+ (nth 3 ax) nt)))
                      (setq fx (cons (car nd) fx)))
                    (if (and (< (abs (- (car nd) (cadr ax))) nt)
                             (>= (cadr nd) (- (nth 2 ax) nt)) (<= (cadr nd) (+ (nth 3 ax) nt)))
                      (setq fx (cons (cadr nd) fx)))))
                (setq fx (vl-sort fx '<))
                (setq cuts (rz:acuts ax beams u v tol))
                (foreach tt (rz:place ax fx cuts sl g ct)
                  (setq hs (cons (if (= (car ax) "H") (list tt (cadr ax)) (list (cadr ax) tt)) hs))))
              ;; ve toa do WCS, bo dau nam ngoai vung
              (setq out nil)
              (foreach pp (reverse hs)
                (setq pp (rb:uvpt u v (car pp) (cadr pp)))
                (if (rb:inpoly pp wz 0.0) (setq out (cons pp out))))
              (setq out (reverse out) nax (length axs))
              ;; kiem tra phu: cho nao con thieu (be nho, ngach...) them dau
              (setq hx (* 0.51 mx) uc (rz:uncov out wz rl u v mx rfar fac) nadd 0)
              (while (and uc (< nadd 40))
                (setq q (car uc) out (append out (list q)) nadd (1+ nadd) rest nil)
                (foreach p (cdr uc)
                  (if (not (rz:covers q p u v hx rfar)) (setq rest (cons p rest))))
                (setq uc (reverse rest)))
              (princ (strcat "\n  Hanh lang nha cong cong: rai theo truc tam (" (itoa nax) " truc, "
                             (itoa (length nodes)) " nut giao) -> " (itoa (length out)) " dau"
                             (if (> nadd 0) (strcat ", trong do " (itoa nadd) " dau bo sung cho cho chua phu") "") "."))
              ))))))))
  (cond (out (list out 0 nil nil 0 0 nil 0 1 nil T))
        (*rz:axdone* (list nil 0 nil nil 0 0 nil 0 1 nil T))
        (T nil))
)


;; ---- TRUC HANH LANG theo CANH NGOAI: moi canh ngoai cua vung offset vao GIUA khe toi vat can doi dien
;; (phong / khung long / canh doi dien cua vung), doan nao khong co khe hanh lang thi bo, roi noi cac goc.
;; Be rong khe hop le: tu *rz:cwmin* den *rz:axcap* (m).
(if (null *rz:axcap*) (setq *rz:axcap* 8.0))


(defun rz:polyedges (pts / n i out)
  (setq n (length pts) i 0 out nil)
  (repeat n
    (if (> (distance (nth i pts) (nth (rem (1+ i) n) pts)) 1e-9)
      (setq out (cons (list (nth i pts) (nth (rem (1+ i) n) pts)) out)))
    (setq i (1+ i)))
  out
)


;; tia p + s*n (s > 0) cat doan a-b -> s, nguoc lai nil
(defun rz:rayhit (p n a b / rx ry sx sy den qx qy tt uu)
  (setq rx (car n) ry (cadr n) sx (- (car b) (car a)) sy (- (cadr b) (cadr a))
        den (- (* rx sy) (* ry sx)))
  (if (< (abs den) (* 1e-9 (distance a b)))
    nil
    (progn
      (setq qx (- (car a) (car p)) qy (- (cadr a) (cadr p))
            tt (/ (- (* qx sy) (* qy sx)) den)
            uu (/ (- (* qx ry) (* qy rx)) den))
      (if (and (> tt 1e-9) (>= uu -1e-9) (<= uu (+ 1.0 1e-9))) tt nil)))
)


(defun rz:minhit (p n edges eps / best e h)
  (setq best nil)
  (foreach e edges
    (setq h (rz:rayhit p n (car e) (cadr e)))
    (if (and h (> h eps) (or (null best) (< h best))) (setq best h)))
  best
)


;; 2 doan (p0 p1) cung duong thang, chong / cham nhau -> doan gop, nguoc lai nil
(defun rz:segjoin (s o tol / a b c d ln ux uy t3 t4 lo hi)
  (setq a (car s) b (cadr s) c (car o) d (cadr o) ln (distance a b))
  (if (< ln 1e-9)
    nil
    (progn
      (setq ux (/ (- (car b) (car a)) ln) uy (/ (- (cadr b) (cadr a)) ln))
      (if (and (< (abs (- (* (- (car c) (car a)) uy) (* (- (cadr c) (cadr a)) ux))) tol)
               (< (abs (- (* (- (car d) (car a)) uy) (* (- (cadr d) (cadr a)) ux))) tol))
        (progn
          (setq t3 (+ (* (- (car c) (car a)) ux) (* (- (cadr c) (cadr a)) uy))
                t4 (+ (* (- (car d) (car a)) ux) (* (- (cadr d) (cadr a)) uy)))
          (if (and (<= (min t3 t4) (+ ln tol)) (>= (max t3 t4) (- tol)))
            (progn
              (setq lo (min 0.0 ln t3 t4) hi (max 0.0 ln t3 t4))
              (list (list (+ (car a) (* ux lo)) (+ (cadr a) (* uy lo)))
                    (list (+ (car a) (* ux hi)) (+ (cadr a) (* uy hi)))
                    (max (if (caddr s) (caddr s) 0.0) (if (caddr o) (caddr o) 0.0))))
            nil))
        nil)))
)


(defun rz:segmerge (segs tol / out changed s o m rest)
  (setq changed T)
  (while changed
    (setq changed nil out nil)
    (while segs
      (setq s (car segs) segs (cdr segs) rest nil)
      (foreach o segs
        (if (setq m (rz:segjoin s o tol))
          (setq s m changed T)
          (setq rest (cons o rest))))
      (setq out (cons s out) segs (reverse rest)))
    (setq segs (reverse out)))
  segs
)


;; keo dau p (huong ux uy) toi giao diem voi duong cua doan khac (goc hanh lang), toi da lim; khong qua phong
(defun rz:endext (p ux uy segs self lim rl td / best o c d lo sx sy den qx qy tt uu off x m)
  (setq best nil)
  (foreach o segs
    (if (not (equal o self))
      (progn
        (setq c (car o) d (cadr o) lo (distance c d)
              sx (- (car d) (car c)) sy (- (cadr d) (cadr c))
              den (- (* ux sy) (* uy sx)))
        (if (> (abs den) (* 1e-9 lo))
          (progn
            (setq qx (- (car c) (car p)) qy (- (cadr c) (cadr p))
                  tt (/ (- (* qx sy) (* qy sx)) den)
                  uu (/ (- (* qx uy) (* qy ux)) den)
                  off (max 0.0 (- (* uu lo)) (* (- uu 1.0) lo)))
            (if (and (>= tt (- td)) (<= tt lim) (<= off lim) (or (null best) (< tt best)))
              (setq best tt)))))))
  (if (or (null best) (<= best td))
    p
    (progn
      (setq x (list (+ (car p) (* ux best)) (+ (cadr p) (* uy best)))
            m (list (/ (+ (car p) (car x)) 2.0) (/ (+ (cadr p) (cadr x)) 2.0)))
      (if (vl-some '(lambda (rm) (rb:inpoly m rm 0.0)) rl) p x)))
)


(defun rz:segext (segs lim rl td / out s a b ln ux uy nb na)
  (setq out nil)
  (foreach s segs
    (setq a (car s) b (cadr s) ln (distance a b)
          ux (/ (- (car b) (car a)) ln) uy (/ (- (cadr b) (cadr a)) ln)
          nb (rz:endext b ux uy segs s lim rl td)
          na (rz:endext a (- ux) (- uy) segs s lim rl td)
          out (cons (list na nb (caddr s)) out)))
  (reverse out)
)


;; giao diem 2 doan (nut giao: goc / nga ba / nga tu), nguoc lai nil
(defun rz:segx (s o td / a b c d rx ry sx sy den qx qy tt uu la lo)
  (setq a (car s) b (cadr s) c (car o) d (cadr o)
        rx (- (car b) (car a)) ry (- (cadr b) (cadr a)) sx (- (car d) (car c)) sy (- (cadr d) (cadr c))
        la (distance a b) lo (distance c d)
        den (- (* rx sy) (* ry sx)))
  (if (< (abs den) (* 1e-6 la lo))
    nil
    (progn
      (setq qx (- (car c) (car a)) qy (- (cadr c) (cadr a))
            tt (/ (- (* qx sy) (* qy sx)) den)
            uu (/ (- (* qx ry) (* qy rx)) den))
      (if (and (>= (* tt la) (- td)) (<= (* tt la) (+ la td)) (>= (* uu lo) (- td)) (<= (* uu lo) (+ lo td)))
        (list (+ (car a) (* tt rx)) (+ (cadr a) (* tt ry)))
        nil)))
)


;; Dau bao tren cac truc: NUT GIAO (goc / nga ba) BAT BUOC co dau; con lai rai deu theo khoang cach toi da
;; (rz:place: nut -> nut chia deu, dau truc cach tuong 1/2 khoang). Khoang cach: min(mx, 2*sqrt((0,97*rfar)^2 - (be rong/2)^2))
(defun rz:axheads (segs wz mx rfar fac td / nodes i j n x s a b ln ux uy fx tt pp hwd sl ts out k)
  (setq nodes nil i 0 n (length segs))
  (while (< i n)
    (setq j (1+ i))
    (while (< j n)
      (setq x (rz:segx (nth i segs) (nth j segs) td))
      (if (and x (not (vl-some '(lambda (q) (< (distance q x) td)) nodes)))
        (setq nodes (cons x nodes)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (setq nodes (reverse nodes) out nil)
  (foreach x nodes
    (if (rb:inpoly x wz 0.0) (setq out (cons x out))))
  (foreach s segs
    (setq a (car s) b (cadr s) ln (distance a b)
          ux (/ (- (car b) (car a)) ln) uy (/ (- (cadr b) (cadr a)) ln) fx nil)
    (foreach x nodes
      (setq tt (+ (* (- (car x) (car a)) ux) (* (- (cadr x) (cadr a)) uy)))
      (if (and (< (abs (- (* (- (car x) (car a)) uy) (* (- (cadr x) (cadr a)) ux))) (* 2.0 td))
               (>= tt (- td)) (<= tt (+ ln td)))
        (setq fx (cons (max 0.0 (min ln tt)) fx))))
    (setq hwd (if (caddr s) (* 0.5 (caddr s)) 0.0)
          sl (if rfar
               (min mx (* 2.0 (sqrt (max 0.0 (- (* 0.97 rfar 0.97 rfar) (* hwd hwd))))))
               mx))
    (if (< sl (* 0.1 mx)) (setq sl mx))
    (setq ts (rz:place (list "H" 0.0 0.0 ln (* 2.0 hwd)) (vl-sort fx '<) nil sl (rz:gapw fac) td))
    (foreach tt ts
      (setq pp (list (+ (car a) (* ux tt)) (+ (cadr a) (* uy tt))))
      (if (and (rb:inpoly pp wz 0.0)
               (not (vl-some '(lambda (q) (< (distance q pp) td)) out)))
        (setq out (cons pp out)))))
  (reverse out)
)


;; vung wen nam LOT trong 1 vung hanh lang khac (khung hanh lang long ben trong) -> T
(defun rz:innested (wen / wz ze zp res)
  (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen)) res nil)
  (foreach ze *rz:hallz*
    (if (and (not res) (not (equal ze wen)))
      (progn
        (setq zp (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts ze)))
        (if (and (>= (length zp) 3) (>= (length wz) 3)
                 (> (rb:parea zp) (rb:parea wz))
                 (vl-every '(lambda (q) (rb:inpoly q zp 0.0)) wz))
          (setq res T)))))
  res
)


;; Tra ve T neu da gom duoc truc (rz:axpush) cho vung wen
(defun rz:axedges (wen rooms mx rfar fac tol / wz rl rm edges vts cap wmin td eps n i a b ln ex ey nv pm pt k q ts t0 t1 tm tp lst grp segs it hit d ns s)
  (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen))
        cap (* fac *rz:axcap*) wmin (* fac *rz:cwmin*)
        td (max (* 2.0 tol) (* 0.01 fac)) eps (max (* 0.5 tol) (* 0.002 fac))
        rl nil segs nil ns 0)
  (if (and (>= (length wz) 3) (rz:innested wen))
    (progn
      (princ "\n  Hanh lang: vung nam trong khung hanh lang khac -> chi lay phan giua cac layer hanh lang, khong ve truc trong khung.")
      (setq *rz:axdone* T ns 1)))
  (if (and (>= (length wz) 3) (not *rz:axdone*))
    (progn
      (foreach rm rooms
        (if (rb:inpoly (rb:ptsmid rm) wz 0.0) (setq rl (cons rm rl))))
      (setq edges (rz:polyedges wz) vts wz)
      (foreach rm rl
        (setq edges (append (rz:polyedges rm) edges) vts (append rm vts)))
      (setq n (length wz) i 0)
      (while (< i n)
        (setq a (nth i wz) b (nth (rem (1+ i) n) wz) ln (distance a b))
        (if (> ln (max wmin td))
          (progn
            (setq ex (/ (- (car b) (car a)) ln) ey (/ (- (cadr b) (cadr a)) ln) nv nil)
            ;; phap tuyen HUONG VAO (diem lech vao nam trong vung, ngoai phong)
            (foreach k '(0.5 0.25 0.75)
              (if (null nv)
                (progn
                  (setq pm (list (+ (car a) (* k ln ex)) (+ (cadr a) (* k ln ey))))
                  (foreach q (list (list (- ey) ex) (list ey (- ex)))
                    (if (null nv)
                      (progn
                        (setq pt (list (+ (car pm) (* 3.0 eps (car q))) (+ (cadr pm) (* 3.0 eps (cadr q)))))
                        (if (and (rb:inpoly pt wz 0.0)
                                 (not (vl-some '(lambda (rm) (rb:inpoly pt rm 0.0)) rl)))
                          (setq nv q))))))))
            (if nv
              (progn
                ;; cac diem gay khuc doc canh -> chia canh thanh cac khoang co khe khong doi
                (setq ts (list 0.0 ln))
                (foreach q vts
                  (setq tp (+ (* (- (car q) (car a)) ex) (* (- (cadr q) (cadr a)) ey)))
                  (if (and (> tp td) (< tp (- ln td))) (setq ts (cons tp ts))))
                (setq ts (rb:bps2 ts td) lst nil k 0)
                (while (< k (1- (length ts)))
                  (setq t0 (nth k ts) t1 (nth (1+ k) ts))
                  (if (> (- t1 t0) td)
                    (progn
                      (setq tm (* 0.5 (+ t0 t1))
                            pm (list (+ (car a) (* tm ex)) (+ (cadr a) (* tm ey)))
                            hit (rz:minhit pm nv edges eps))
                      (setq lst (cons (list t0 t1 (if (and hit (>= hit wmin) (<= hit cap)) hit nil)) lst))))
                  (setq k (1+ k)))
                (setq lst (reverse lst) grp nil)
                ;; gop cac khoang lien tiep cung be rong khe -> 1 doan truc nam GIUA khe
                (foreach it (append lst (list (list 0.0 0.0 nil)))
                  (cond
                    ((and (caddr it) grp (< (abs (- (caddr it) (caddr grp))) td))
                     (setq grp (list (car grp) (cadr it) (caddr grp))))
                    (T
                     (if grp
                       (progn
                         (setq d (* 0.5 (caddr grp)))
                         (setq segs (cons (list (list (+ (car a) (* ex (car grp)) (* (car nv) d))
                                                      (+ (cadr a) (* ey (car grp)) (* (cadr nv) d)))
                                                (list (+ (car a) (* ex (cadr grp)) (* (car nv) d))
                                                      (+ (cadr a) (* ey (cadr grp)) (* (cadr nv) d)))
                                                (caddr grp))
                                          segs))))
                     (setq grp (if (caddr it) it nil)))))))))
        (setq i (1+ i)))
      ;; bo doan ngan, gop doan trung (2 canh doi dien cho cung 1 truc), noi goc
      (setq segs (vl-remove-if '(lambda (s) (< (distance (car s) (cadr s)) wmin)) segs))
      (if segs
        (progn
          (setq segs (rz:segmerge segs td))
          (setq segs (rz:segext segs (* 0.5 cap) rl td))
          (setq segs (rz:segmerge segs td))
          (foreach s segs
            (rz:axpush (car s) (cadr s) td)
            (setq ns (1+ ns)))
          (setq *rz:axheads* (rz:axheads segs wz mx rfar fac td))
          (princ (strcat "\n  Hanh lang: " (itoa ns) " truc tam (offset canh ngoai vao giua khe) -> ve duong truc, "
                         (itoa (length *rz:axheads*)) " dau bao (nut giao bat buoc co dau, con lai theo khoang cach)."))))))
  (if (> ns 0) (progn (setq *rz:axdone* T) T) nil)
)


;; Hanh lang: uu tien truc theo canh ngoai (rz:axedges); khong ra -> cach tim dai cu (rz:axisres0)
(defun rz:axisres (wen rooms mx rfar fac beams tol)
  (setq *rz:axheads* nil)
  (if (and (= *rz:axdraw* "1") (rz:safe 'rz:axedges (list wen rooms mx rfar fac tol) nil) *rz:axdone*)
    (list *rz:axheads* 0 nil nil 0 0 nil 0 1 nil T)
    (rz:axisres0 wen rooms mx rfar fac beams tol))
)


;; Bo polyline MANH (be rong nho nhat <= g) khoi danh sach vung: do la 1 buoc tuong / doan tuong ngan, khong phai khu vuc
(defun rz:dropthin (ens g / out e pts fr u v umin umax vmin vmax x p thin nd)
  (setq out nil nd 0)
  (foreach e ens
    (setq pts (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts e)) thin nil)
    (if (< (length pts) 3)
      (setq thin T)
      (progn
        (setq fr (rb:frame pts) u (car fr) v (cadr fr)
              umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
        (foreach p pts
          (setq x (rb:dot p u))
          (if (< x umin) (setq umin x))
          (if (> x umax) (setq umax x))
          (setq x (rb:dot p v))
          (if (< x vmin) (setq vmin x))
          (if (> x vmax) (setq vmax x)))
        (if (<= (min (- umax umin) (- vmax vmin)) g) (setq thin T))))
    (if thin (setq nd (1+ nd)) (setq out (cons e out))))
  (if (> nd 0)
    (princ (strcat "\nBo " (itoa nd) " polyline manh / doan tuong ngan (be rong <= " (rtos (/ g (if *rb:fac* (/ *rb:fac* 1000.0) 1.0)) 2 0) " mm), khong rai dau bao.")))
  (reverse out)
)


;; Cac o tu do (ngoai cac phong) cua vung hanh lang wp: luoi chia theo dinh vung + dinh cac phong nam trong vung.
;; Tra ve danh sach (a0 a1 b0 b1) trong he truc (u v). O co be rong <= khe tuong bi bo (la tuong / khe giua 2 phong).
(defun rz:freecells (wp u v ub vb tol ttol / rl rm xs ys x0 y0 x1 y1 ur vr ub2 vb2 ct g i j a0 a1 b0 b1 mid ok cells q)
  (setq g (rz:gapw *rb:fac*) ct (max ttol (* 0.1 *rb:fac*)) rl nil ur nil vr nil)
  (foreach rm *rb:rooms*
    (if (rb:inpoly (rb:ptsmid rm) wp tol)
      (progn
        (setq xs (mapcar 'car rm) ys (mapcar 'cadr rm))
        (setq rl (cons (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys) rm) rl))
        (foreach q rm
          (setq ur (cons (rb:dot q u) ur) vr (cons (rb:dot q v) vr))))))
  (setq ub2 (rb:bps2 (append ub ur) ct)
        vb2 (rb:bps2 (append vb vr) ct)
        cells nil i 0)
  (while (< i (1- (length ub2)))
    (setq a0 (nth i ub2) a1 (nth (1+ i) ub2) j 0)
    (if (> (- a1 a0) g)
      (while (< j (1- (length vb2)))
        (setq b0 (nth j vb2) b1 (nth (1+ j) vb2))
        (if (> (- b1 b0) g)
          (progn
            (setq mid (rb:uvpt u v (/ (+ a0 a1) 2.0) (/ (+ b0 b1) 2.0)))
            (if (rb:inpoly mid wp tol)
              (progn
                (setq ok T)
                (foreach rm rl
                  (if (and ok
                           (>= (car mid) (car rm)) (<= (car mid) (nth 2 rm))
                           (>= (cadr mid) (cadr rm)) (<= (cadr mid) (nth 3 rm))
                           (rb:inpoly mid (nth 4 rm) 0.0))
                    (setq ok nil)))
                (if ok (setq cells (cons (list a0 a1 b0 b1) cells)))))))
        (setq j (1+ j))))
    (setq i (1+ i)))
  (reverse cells)
)


;; Bo dau bao du. lst = cac dau (x y), wz = da giac vung, mx = k/c toi da, rfar = ban kinh phu toi da
(defun rb:detprune (lst wz mx rfar rooms / rm in fr u v umin umax vmin vmax x p q s ar a b smp ns hm dl da db dx dy ci i cc keep d ok n0)
  (setq fr (rb:frame wz) u (car fr) v (cadr fr)
        umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
  (foreach p wz
    (setq x (rb:dot p u))
    (if (< x umin) (setq umin x))
    (if (> x umax) (setq umax x))
    (setq x (rb:dot p v))
    (if (< x vmin) (setq vmin x))
    (if (> x vmax) (setq vmax x)))
  (setq s (/ mx 16.0) ar (* (- umax umin) (- vmax vmin)))
  (if (> (/ ar (* s s)) 1200.0) (setq s (sqrt (/ ar 1200.0))))
  (setq smp nil a (+ umin (/ s 2.0)))
  (while (< a umax)
    (setq b (+ vmin (/ s 2.0)))
    (while (< b vmax)
      (if (rb:inpoly (rb:uvpt u v a b) wz 0.0)
        (progn
          (setq in nil)
          (foreach rm rooms (if (and (not in) (rb:inpoly (rb:uvpt u v a b) rm 0.0)) (setq in T)))
          (if (not in) (setq smp (cons (cons a b) smp)))))
      (setq b (+ b s)))
    (setq a (+ a s)))
  (setq smp (reverse smp) ns (length smp) hm (+ (/ mx 2.0) 1e-6) n0 (length lst))
  (if (or (< ns 1) (< n0 2))
    lst
    (progn
      ;; moi dau -> danh sach chi so cac diem mau no phu (|dx|,|dy| <= mx/2 va khoang cach <= rfar)
      (setq dl nil cc (vlax-make-safearray vlax-vbInteger (cons 0 (1- ns))))
      (foreach p lst
        (setq da (rb:dot p u) db (rb:dot p v) ci nil i 0)
        (foreach q smp
          (setq dx (- (car q) da) dy (- (cdr q) db))
          (if (and (<= (abs dx) hm) (<= (abs dy) hm) (<= (sqrt (+ (* dx dx) (* dy dy))) (+ rfar 1e-6)))
            (progn (setq ci (cons i ci))
                   (vlax-safearray-put-element cc i (1+ (vlax-safearray-get-element cc i)))))
          (setq i (1+ i)))
        (setq dl (cons (list p ci) dl)))
      (setq dl (reverse dl) keep nil)
      (foreach d dl
        (setq ok (if (cadr d) T nil))
        (foreach i (cadr d)
          (if (< (vlax-safearray-get-element cc i) 2) (setq ok nil)))
        (if ok
          (foreach i (cadr d)
            (vlax-safearray-put-element cc i (1- (vlax-safearray-get-element cc i))))
          (setq keep (cons (car d) keep))))
      (setq keep (reverse keep))
      (if (< (length keep) n0)
        (princ (strcat "\n  Vung chia nhieu hinh chu nhat: bo " (itoa (- n0 (length keep))) " dau bao du (da duoc dau khac phu).")))
      keep))
)


(defun rb:zone (wen rens beams mx stp tol dirv / wp fr u v umin umax vmin vmax x p
                ar a b ok2 ttol ub vb i j a0 a1 b0 b1 rcs cr cn res q allp bsum nbs rf nrc obl ub0 vb0 mtol jag fin otol rel shl ev carve)
  (setq *rb:origpoly* nil)
  (setq wp (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts wen)))
  (setq fr (rb:frame wp) u (car fr) v (cadr fr))
  (setq umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
  (foreach p wp
    (setq x (rb:dot p u))
    (if (< x umin) (setq umin x))
    (if (> x umax) (setq umax x))
    (setq x (rb:dot p v))
    (if (< x vmin) (setq vmin x))
    (if (> x vmax) (setq vmax x)))
  ;; dien tich da giac (shoelace)
  (setq ar 0.0 a (last wp))
  (foreach b wp
    (setq ar (+ ar (- (* (car a) (cadr b)) (* (car b) (cadr a)))) a b))
  (setq ar (abs (/ ar 2.0)) rcs nil ttol (* 2.0 tol))
  ;; DAU BAO mai phang, vung hanh lang co cac phong: chia o theo ca dinh phong, chi rai trong phan hanh lang tu do
  (setq carve (and (rb:det) (= *rb:mode* "FLAT") *rb:rooms* *rb:fac* T))
  ;; khong phai chu nhat?  (dien tich < dien tich bounding box)
  (if (or carve
          (> (- (* (- umax umin) (- vmax vmin)) ar)
             (* 1e-3 (- umax umin) (- vmax vmin))))
    (progn
      ;; co phai da giac truc giao (moi canh // u hoac // v) khong
      ;; DAU PHUN: ban ve thuc te canh thuong lech vai chuc mm so voi truc -> coi la truc giao neu lech <= 5% khoang cach
      ;; toi da (hoac <= 0.4% chieu dai canh), canh ngan <= 10% khoang cach toi da (vat goc nho) coi la nhieu.
      (setq ok2 T a (last wp)
            otol (if (rb:det) ttol (max ttol (* 0.05 mx)))
            rel  (if (rb:det) 0.0 0.004)
            shl  (if (rb:det) 0.0 (* 0.1 mx)))
      (foreach b wp
        (setq ev (list (- (car b) (car a)) (- (cadr b) (cadr a))))
        (if (and (> (abs (rb:dot ev u)) (max otol (* rel (distance a b))))
                 (> (abs (rb:dot ev v)) (max otol (* rel (distance a b))))
                 (> (distance a b) shl))
          (setq ok2 nil))
        (setq a b))
      (if ok2
        (progn
          (setq ub0 (rb:bps (mapcar '(lambda (q) (rb:dot q u)) wp) ttol)
                vb0 (rb:bps (mapcar '(lambda (q) (rb:dot q v)) wp) ttol)
                ub ub0 vb vb0 jag nil)
          ;; DAU PHUN, vung go ghe: gop cac buoc nho <= 0.15 * khoang cach toi da (xem rb:jagfix)
          (if (not (rb:det))
            (progn
              (setq mtol (max ttol (* 0.15 mx))
                    ub (rb:bps2 (mapcar '(lambda (q) (rb:dot q u)) wp) mtol)
                    vb (rb:bps2 (mapcar '(lambda (q) (rb:dot q v)) wp) mtol))
              (if (or (< (length ub) (length ub0)) (< (length vb) (length vb0)))
                (setq jag T)
                (setq ub ub0 vb vb0))))
          (setq i 0)
          (while (< i (1- (length ub)))
            (setq j 0)
            (while (< j (1- (length vb)))
              (setq a0 (nth i ub) a1 (nth (1+ i) ub)
                    b0 (nth j vb) b1 (nth (1+ j) vb))
              (if (rb:inpoly (rb:uvpt u v (/ (+ a0 a1) 2.0) (/ (+ b0 b1) 2.0)) wp tol)
                (setq rcs (cons (list a0 a1 b0 b1) rcs)))
              (setq j (1+ j)))
            (setq i (1+ i)))
          (setq rcs (reverse rcs))
          (if carve (setq rcs (rz:freecells wp u v ub vb tol ttol)))
          ;; DAU PHUN: gop thanh it hinh chu nhat lon, chia deu theo ca 2 phuong trong tung hinh
          (if (and rcs (or (not (rb:det)) (= *rb:mode* "FLAT"))) (setq rcs (rb:mergerects rcs mx (if *rb:rooms* T nil))))
        )
        (setq obl T)
      )
    )
  )
  (if obl
    (rb:zoneobl wp rens beams mx stp tol dirv)
  (if (and rcs (or jag carve (> (length rcs) 1)))
    (progn
      (setq allp nil bsum 0 nbs 0 rf nil res nil nrc 0)
      (setq *rb:origpoly* wp)
      (foreach cr rcs
        (setq cn (list (rb:uvpt u v (nth 0 cr) (nth 2 cr))
                       (rb:uvpt u v (nth 1 cr) (nth 2 cr))
                       (rb:uvpt u v (nth 1 cr) (nth 3 cr))
                       (rb:uvpt u v (nth 0 cr) (nth 3 cr))))
        (setq q (rb:zone1 cn rens beams mx stp tol dirv))
        (if (null res) (setq res q))
        (foreach p (car q)
          (if (not (rb:near allp p (* 0.5 stp))) (setq allp (cons p allp))))
        (setq bsum (+ bsum (cadr q)) nbs (+ nbs (nth 7 q)) nrc (1+ nrc))
        (if (nth 6 q) (setq rf T))
      )
      (setq *rb:origpoly* nil)
      (setq fin (reverse allp))
      (if (not (rb:det)) (setq fin (rb:jagfix fin wp u v umin vmin (- umax umin) (- vmax vmin) mx stp tol beams)))
      (list fin bsum (nth 2 res) (nth 3 res) (nth 4 res) (nth 5 res) rf nbs nrc)
    )
    (rb:zone1 wen rens beams mx stp tol dirv)
  ))
)


;; Da co block CUNG TEN trong ban ve (khac block mau) cach q < d ? (chong ket qua chay lan truoc)
(defun dm:exist (q ent d / nm ss i e ip r)
  (if (and ent (entget ent))
    (progn
      (setq nm (strcase (rb:blkname ent)) r nil)
      (if (setq ss (ssget "_C" (trans (list (- (car q) d) (- (cadr q) d) 0.0) 0 1)
                              (trans (list (+ (car q) d) (+ (cadr q) d) 0.0) 0 1)
                              (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
        (progn
          (setq i 0)
          (while (and (null r) (< i (sslength ss)))
            (setq e (ssname ss i) i (1+ i))
            (if (and (not (equal e ent))
                     (= (strcase (rb:blkname e)) nm))
              (progn
                (setq ip (trans (cdr (assoc 10 (entget e))) e 0))
                (if (< (distance (list (car ip) (cadr ip)) (list (car q) (cadr q))) d)
                  (setq r T)))))))
      r))
)


;; Danh sach chieu dai cong don cua cac dinh
(defun np:cum (pts / lst s a b)
  (setq s 0.0 lst (list 0.0) a (car pts))
  (foreach b (cdr pts)
    (setq s (+ s (distance a b)) lst (append lst (list s)) a b)
  )
  lst
)


;; Diem tren da tuyen tai khoang cach d tinh tu dinh dau
(defun np:ptat (pts cum d / k n a b l tt)
  (setq n (length pts) k 0)
  (while (and (< k (- n 2)) (> d (nth (1+ k) cum))) (setq k (1+ k)))
  (setq a (nth k pts) b (nth (1+ k) pts)
        l (- (nth (1+ k) cum) (nth k cum)))
  (setq tt (if (< l 1e-12) 0.0 (/ (- d (nth k cum)) l)))
  (setq tt (max 0.0 (min 1.0 tt)))
  (list (+ (car a) (* tt (- (car b) (car a))))
        (+ (cadr a) (* tt (- (cadr b) (cadr a)))))
)


;; Diem gan nhat tren da tuyen: tra ve (diem khoang-cach-doc-tuyen khoang-cach)
(defun np:closest (p pts cum / best bd k a b dx dy l2 tt q d)
  (setq bd 1e99 k 0)
  (while (< k (1- (length pts)))
    (setq a (nth k pts) b (nth (1+ k) pts)
          dx (- (car b) (car a)) dy (- (cadr b) (cadr a))
          l2 (+ (* dx dx) (* dy dy)))
    (setq tt (if (< l2 1e-12)
               0.0
               (max 0.0 (min 1.0 (/ (+ (* (- (car p) (car a)) dx)
                                       (* (- (cadr p) (cadr a)) dy)) l2)))))
    (setq q (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy))))
    (setq d (distance p q))
    (if (< d bd) (setq bd d best (list q (+ (nth k cum) (* tt (sqrt l2))) d)))
    (setq k (1+ k))
  )
  best
)


;; Sap xep an toan: KHONG xoa phan tu trung nhau (vl-sort se xoa!)
;; kf = ham lay khoa so tu phan tu (vd 'car)
(defun np:sortkey (lst kf / i tmp e)
  (setq i 0 tmp nil)
  (foreach e lst
    (setq tmp (cons (list (apply kf (list e)) i e) tmp)
          i   (1+ i)))
  (setq tmp (vl-sort tmp
              '(lambda (a b)
                 (or (< (car a) (car b))
                     (and (= (car a) (car b)) (< (cadr a) (cadr b)))))))
  (mapcar 'caddr tmp)
)


;; Khoang cach tu diem c den bien (chu vi) polyline dong pts
(defun dr:perdist (pts c / cl)
  (setq cl (append pts (list (car pts))))
  (nth 2 (np:closest c cl (np:cum cl)))
)


;; ---------------- dung bang chon don gian (PCCC / PCBC) ----------------
;; lines = cac dong DCL (dialog ten name); keys = danh sach khoa nut theo thu tu -> tra ve 1..n, 0 = Thoat





(rb:modreg "CORE")

;;;@@@ END MODULE PC_Core @@@

;;;@@@ BEGIN MODULE PC_Rai @@@


(setq *pc:loading* "PC_Rai")

;;; ============================================================
;;; PC_Rai.lsp - BO MAY RAI BLOCK THEO KHU VUC (dung chung PCCC va PCBC)
;;;   Thuat toan rai block theo polyline tuong/nhon/dam (rb:run).
;;;   Dung cho rai dau phun (PCCC) va dau bao khoi mai phang / mai doc (PCBC).
;;;   KHONG con dim tu dong: dung lenh PCDIM.
;;;   Phu thuoc: PC_Core.lsp, PCKHAIBAO.lsp
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----

(rb:req "CORE")



(defun rb:title ()
  (cond
    ((= *rb:mode* "FLAT")  "RAIBLOCK - Ve dau bao chay khoi (mai phang)")
    ((= *rb:mode* "SLOPE") "RAIBLOCK - Ve dau bao chay khoi (mai doc > 1/8)")
    (T "RAIBLOCK - Rai dau phun theo khu vuc"))
)


(defun rb:defaults ()
  (if (null *rb:loaded*)
    (setq *rb:blkname* (rb:spkname (rb:spktype))
          *rb:lw* (rb:regr "Wall")
          *rb:lr* (rb:regr "Ridge")
          *rb:lb* (rb:regr "Beam")
          *rb:la* (rb:regr "Apex")
          *rb:loaded* T))
  (if (null *rb:un*)   (setq *rb:un* "mm"))
     ; loai cong trinh: "0" nha xuong/kho, "1" nha cong cong (dung chung voi PCBC)
  (if (null *rb:z*)    (setq *rb:z* "Xuong"))
  (if (null *rb:d*)    (setq *rb:d* "Ngang"))
  (if (null *rb:mxs*)  (setq *rb:mxs* "4"))
  (foreach kv (list '("FLAT-mx" . "10.2") '("FLAT-wall" . "5.1") '("FLAT-far" . "7.2") '("FLAT-rw" . "2.5")
                    '("SLOPE-mx" . "10.2") '("SLOPE-wall" . "10.2") '("SLOPE-rw" . "2.5")
                    '("SLOPE-dmin" . "0.5") '("SLOPE-dmax" . "1.5") '("SLOPE-side" . "A"))
    (if (not (assoc (car kv) *rb:dp*)) (setq *rb:dp* (cons kv *rb:dp*))))
  (if (null *rb:stps*) (setq *rb:stps* "50"))
  (if (null *rb:del*)  (setq *rb:del* "0"))
)


;; Chon LOAI DAU PHUN (huong len / huong xuong) - chi khi rai dau phun

;; Doi loai dau phun -> doi block (tim block tuong ung trong ban ve), nho lua chon


;; Hang chon layer DINH MAI (chi mai doc) va khung tuy chon canh dinh mai



;; Khung "Khu vuc bo tri" (dau phun) hoac "Thong so dau bao" (dau bao chay)


;; Ghi file DCL tam, tra ve duong dan








;; doi loai cong trinh: nha cong cong -> khu vuc "Cong cong" (4 m); nha xuong/kho -> xuong hoac kho



;; doi khu vuc -> doi khoang cach toi da mac dinh





;; ---- DAU PHUN NAM TREN DAM: day ra ngoai dam ----
;; Luoi rai chi cat theo cac dam DAI (>= 60% chieu vung); dam ngan / cuc bo / vung lon (nha cong cong) khong duoc xet
;; nen dau phun co the roi vao dam. Sau khi rai, dau phun nam TRONG dam (hoac cach bien dam < *rb:bclr* mm)
;; duoc day ra ngoai theo 4 huong truc, ca buoc nho nhat (<= 20% khoang cach toi da), van phai nam trong vung tuong.
(if (null *rb:bclr*) (setq *rb:bclr* 100.0))
   ; khoang cach toi thieu tu dau phun toi bien dam (mm)
(defun rb:bdist (p pl / a b m d)
  (setq a (last pl) m 1e99)
  (foreach b pl
    (setq d (rb:dseg p a b))
    (if (< d m) (setq m d))
    (setq a b))
  m
)

(defun rb:onbeam (q bpls clr tol)
  (vl-some '(lambda (pl) (or (rb:inpoly q pl tol) (and (> clr 0.0) (< (rb:bdist q pl) clr)))) bpls)
)

;; Vung quanh dau phun q (o vuong canh = khoang cach toi da, bo phan nam ngoai vung / tren dam) con duoc phu
;; boi cac dau phun con lai khong? (phu = lech <= 1/2 khoang cach toi da theo ca 2 truc, nhu luoi vuong toi da)
(defun rb:covok (q rest bpls wp mx tol / hw st i j p ok)
  (setq hw (+ (* 0.5 mx) tol) st (/ mx 8.0) ok T i 0)
  (while (and ok (<= i 8))
    (setq j 0)
    (while (and ok (<= j 8))
      (setq p (list (+ (- (car q) (* 0.5 mx)) (* i st)) (+ (- (cadr q) (* 0.5 mx)) (* j st))))
      (if (and (rb:inpoly p wp tol) (not (rb:onbeam p bpls 0.0 tol)))
        (if (not (vl-some '(lambda (s) (and (<= (abs (- (car p) (car s))) hw) (<= (abs (- (cadr p) (cadr s))) hw))) rest))
          (setq ok nil)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  ok
)

;; Dau phun nam tren dam: (1) BO neu vung quanh no van duoc cac dau phun khac phu (toi uu so hang, khong dua them hang thua
;; vao khoang dam); (2) neu bo se thieu phu thi DAY ra ngoai dam (<= 20% khoang cach toi da). Tra ve (ds nDay nKhongDay nBo)
(defun rb:beamfix (lst bpls wp mx stp tol clr / cur q rest best bk k dr c lim nmv nfail nrm ok)
  (setq cur lst lim (max stp (* 0.2 mx)) nmv 0 nfail 0 nrm 0)
  (foreach q lst
    (if (rb:onbeam q bpls clr tol)
      (progn
        (setq rest (vl-remove q cur))
        (if (rb:covok q rest bpls wp mx tol)
          (setq cur rest nrm (1+ nrm))
          (progn
            (setq best nil bk nil)
            (foreach dr '((1.0 0.0) (-1.0 0.0) (0.0 1.0) (0.0 -1.0))
              (setq k 1 ok nil)
              (while (and (not ok) (<= (* k stp) lim))
                (setq c (list (+ (car q) (* k stp (car dr))) (+ (cadr q) (* k stp (cadr dr)))))
                (if (and (rb:inpoly c wp tol) (not (rb:onbeam c bpls clr tol)))
                  (setq ok T)
                  (setq k (1+ k))))
              (if (and ok (or (null bk) (< k bk))) (setq bk k best c)))
            (if best
              (setq cur (subst best q cur) nmv (1+ nmv))
              (setq nfail (1+ nfail))))))))
  (list cur nmv nfail nrm)
)


;; ---- LOAI POLYLINE VUNG TRUNG / LONG NHAU ----
;; Ban ve thuong co nhieu polyline tuong chong len nhau (ban sao, tuong trong / ngoai lech vai tram mm).
;; Moi polyline = 1 vung -> sinh nhieu luoi dau phun lech nhau, xen ke thanh khoang cach sai.
;; Vung p bi bo neu co vung q LON HON (hoac bang va dung truoc) ma: moi dinh cua p nam trong q (hoac cach bien q < 1 m)
;; va dien tich p >= *rb:dupr* (mac dinh 0.6) dien tich q. Vung nho long ben trong (phong, van phong...) khong bi bo.
(if (null *rb:dupr*) (setq *rb:dupr* 0.6))

(defun rb:parea (pts / a p q)
  (setq a 0.0 q (last pts))
  (foreach p pts
    (setq a (+ a (- (* (car q) (cadr p)) (* (car p) (cadr q)))) q p))
  (abs (/ a 2.0))
)

(defun rb:dedupzones (ens fac tol / info e pts out i j p q dup)
  (foreach e ens
    (setq pts (mapcar '(lambda (v) (list (car v) (cadr v))) (rb:wpts e)))
    (setq info (cons (list e (if (>= (length pts) 3) (rb:parea pts) 0.0) pts) info)))
  (setq info (reverse info) i 0)
  (foreach p info
    (setq dup nil j 0)
    (foreach q info
      (if (and (not dup) (/= i j) (> (cadr p) 0.0)
               (or (> (cadr q) (+ (cadr p) (* 1e-6 (cadr q))))
                   (and (< (abs (- (cadr q) (cadr p))) (* 1e-6 (cadr q))) (< j i)))
               (>= (cadr p) (* *rb:dupr* (cadr q)))
               (vl-every '(lambda (v) (or (rb:inpoly v (caddr q) tol) (< (rb:bdist v (caddr q)) fac))) (caddr p)))
        (setq dup T))
      (setq j (1+ j)))
    (if (not dup) (setq out (cons (car p) out)))
    (setq i (1+ i)))
  (reverse out)
)


(defun rz:drop (lst isroom rpolys tol)
  (if (or isroom (null rpolys))
    lst
    (vl-remove-if '(lambda (q) (vl-some '(lambda (pl) (rb:inpoly (list (car q) (cadr q)) pl tol)) rpolys)) lst))
)


;; [FIX] DAU HOI / DOAN DINH MAI KHONG CO DAU BAO: sau khi rai xong 1 vung mai doc, doc theo tung duong dinh mai
;; kiem tra cac dau bao nam gan dinh mai (<= dmax) - neu khoang cach giua 2 dau > mx, hoac dau gan tuong nhat
;; cach tuong > wmax thi bo sung dau bao tai CACH DINH MAI dd (dd cua vung, hoac giua dmin..dmax), uu tien dat
;; thang cot voi cac hang khac. Tra ve danh sach dau moi (da gom dau cu).
(defun rb:apexends (lst wp mx tol / ap pa pb l ux uy nx ny dd wl lim0 t0 t1 k tt pt ts cols sgn p s mk prs ga gb wa wb lim n kk st i ti prev c best bd rem limL limR cc q out added aa)
  (setq dd (if (and *rb:ainfo* (cadr *rb:ainfo*) (> (cadr *rb:ainfo*) 1e-9))
             (cadr *rb:ainfo*)
             (* 0.5 (+ *rb:dmin* *rb:dmax*)))
        lim0 (+ (if *rb:dmax* *rb:dmax* dd) tol)
        wl (if *rb:wmax* *rb:wmax* mx)
        out lst added 0)
  (foreach ap *rb:apexz*
    (setq pa (car ap) pb (last ap) l (distance pa pb))
    (if (> l (* 10.0 tol))
      (progn
        (setq ux (/ (- (car pb) (car pa)) l) uy (/ (- (cadr pb) (cadr pa)) l)
              nx (- uy) ny ux t0 nil t1 nil k 0)
        (repeat 401
          (setq tt (* l (/ k 400.0)) k (1+ k)
                pt (list (+ (car pa) (* tt ux)) (+ (cadr pa) (* tt uy))))
          (if (rb:inpoly pt wp tol)
            (progn (if (null t0) (setq t0 tt)) (setq t1 tt))))
        (if (and t0 t1 (> (- t1 t0) (* 10.0 tol)))
          (progn
            (setq ts nil cols nil sgn 0.0)
            (foreach p out
              (setq tt (+ (* (- (car p) (car pa)) ux) (* (- (cadr p) (cadr pa)) uy))
                    s  (+ (* (- (car p) (car pa)) nx) (* (- (cadr p) (cadr pa)) ny)))
              (if (and (>= tt (- t0 tol)) (<= tt (+ t1 tol)))
                (progn
                  (setq cols (cons tt cols))
                  (if (<= (abs s) lim0)
                    (progn
                      (setq ts (cons tt ts))
                      (if (> (abs s) (* 0.2 dd)) (setq sgn (if (> s 0.0) 1.0 -1.0))))))))
            (if (= sgn 0.0) (setq sgn 1.0))
            (setq ts (vl-sort ts '<) cols (vl-sort cols '<))
            (setq mk (append (list (cons t0 T))
                             (mapcar '(lambda (x) (cons x nil)) ts)
                             (list (cons t1 T))))
            (setq prs mk)
            (while (cdr prs)
              (setq wa (cdr (car prs)) wb (cdr (cadr prs))
                    ga (car (car prs)) gb (car (cadr prs))
                    lim (if (or wa wb) wl mx))
              (if (> (- gb ga) (+ lim 1e-6))
                (progn
                  (setq n (fix (/ (- gb ga) lim)))
                  (if (< (* n lim) (- (- gb ga) 1e-6)) (setq n (1+ n)))
                  (setq kk (1- n) st (/ (- gb ga) n) i 1 prev ga)
                  (repeat kk
                    (setq ti (+ ga (* i st))
                          limL (if (and (= i 1) wa) wl mx)
                          limR (if wb wl mx)
                          rem (- kk i)
                          best ti bd 1e99)
                    (foreach c cols
                      (if (and (> c (+ prev (* 0.5 dd)))
                               (<= (- c prev) (+ limL 1e-6))
                               (<= (- gb c) (+ (* rem mx) limR 1e-6))
                               (< (abs (- c ti)) bd)
                               (< (abs (- c ti)) (* 0.45 st)))
                        (setq best c bd (abs (- c ti)))))
                    (setq cc nil)
                    (foreach aa (list sgn (- sgn))
                      (if (null cc)
                        (progn
                          (setq q (list (+ (car pa) (* best ux) (* aa dd nx))
                                        (+ (cadr pa) (* best uy) (* aa dd ny))))
                          (if (rb:inpoly q wp tol) (setq cc q)))))
                    (if cc (setq out (cons cc out) added (1+ added)))
                    (setq prev best i (1+ i)))))
              (setq prs (cdr prs)))))))) ; end foreach apex
  (if (> added 0)
    (princ (strcat "\n  + Bo sung " (itoa added) " dau bao doc dinh mai (dau hoi / doan thieu), cach dinh mai "
                   (rtos (/ dd *rb:fac*) 2 2) " m.")))
  out
)


(defun rb:run ( / fac mx stp tol walls beams rens bpl zones z res lst all skp cnt n zi zl zp dd
                  p1 p2 dirv bpt zz base tp hden q nw nb dtm rfar ga gb mx2 apx wz dz ap rwalls rpolys bpls bfx wzp nmv nfl nrm e2 q2 ndup nb2 hallz hl)
  (setq fac (cond ((= *rb:un* "mm") 1000.0) ((= *rb:un* "cm") 100.0) (T 1.0)))
  (rb:dscmsg)
  (setq mx  (* fac *rb:mx*)
        stp (* (/ fac 1000.0) *rb:stp*)
        tol (* stp 0.02))
  ;; ban kinh loai block trung nhau (cac vung chong len nhau / chay lai lan truoc)
  (setq dd (max stp (* 0.5 fac)))

  ;; ---- thong so rieng cho DAU BAO CHAY ----
  (setq dtm (rb:det) rfar nil)
  (setq *rb:wmax* nil *rb:rmax* nil *rb:ridgew* nil *rb:detm* dtm)
  (if dtm
    (progn
      (setq *rb:ridgew* (* fac *rb:rwm*))
      (cond
        ;; mai phang: k/c giua cac dau <= mx, cach tuong <= 1/2 k/c va <= wall,
        ;; k/c toi diem xa nhat (nua duong cheo o luoi) <= far
        ((= *rb:mode* "FLAT")
         (setq mx (rb:floor (min mx (* 2.0 fac *rb:wallm*)) stp)
               rfar (* fac *rb:farm*)
               *rb:rmax* rfar))
        ;; mai doc: k/c giua cac dau <= mx, cach tuong <= wall (khong gioi han 1/2 k/c)
        ((= *rb:mode* "SLOPE")
         (setq *rb:wmax* (* fac *rb:wallm*)
               *rb:rmax* (* 1.4143 *rb:wmax*)))
      )
    )
  )

  ;; ---- dinh mai (mai doc) ----
  (setq *rb:fac* fac apx nil *rb:apexz* nil *rb:ainfo* nil)
  (if (and (= *rb:mode* "SLOPE") *rb:la*)
    (progn
      ;; [FIX v4] dinh mai nam trong BLOCK: tao ban sao tam (giong dau bao nhiet / beam) truoc khi doc
      (vl-catch-all-apply (quote pc:nestmake) (list *rb:la* *rb:win*))
      (setq apx (rb:apexlist)
            *rb:dmin* (* fac *rb:dminm*)
            *rb:dmax* (* fac *rb:dmaxm*)
            *rb:aside* (rb:dget "side"))
      (princ (strcat "\n[fix v4] Dinh mai: " (itoa (length apx)) " duong tren layer " *rb:la*))
      (if *rb:apexdiag* (princ (strcat "\n[!] Dinh mai = 0: " *rb:apexdiag*)))))

  ;; cac vung: moi polyline KHEP KIN tren layer TUONG HANH LANG / TUONG PHONG = 1 gian phong doc lap; TUONG BAO bo qua; DAM = moi polyline tren layer dam
  (setq walls (rb:winfilter (rb:layerpolys *rb:lw* 3) "c")
        walls (if dtm (pc:pubzone walls) walls)   ; tuong bao da bi bo qua o pc:wallset
        beams (if *rb:lb* (rb:winfilter (rb:layerpolys *rb:lb* 3) "o"))
        rens  (if *rb:lr* (rb:winfilter (rb:layerpolys *rb:lr* 2) "c")))
  (setq nw (length walls) nb (length beams))
  ;; TUONG PHONG chi dung cho NHA CONG CONG; nha xuong / kho bo qua layer nay (neu khong se rai them 1 luoi chong len luoi tuong bao)
  (setq rwalls (if (rb:regr "RoomWall") (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c"))
        nb2    (+ (length rwalls) (length walls)))
  ;; bo polyline trung / long nhau (cung loai) de khong rai nhieu luoi chong nhau
  (setq rwalls (rb:dedupzones rwalls fac tol)
        walls  (rb:dedupzones walls fac tol)
        ndup   (- nb2 (+ (length rwalls) (length walls))))
  (if (> ndup 0)
    (princ (strcat "\nBo " (itoa ndup) " polyline vung trung / long nhau (giu polyline lon nhat).")))
  (if dtm
    (setq rwalls (rz:dropthin rwalls (* 1.5 (rz:gapw fac)))
          walls  (rz:dropthin walls (* 1.5 (rz:gapw fac)))))
  (setq rpolys (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:wpts e2))) rwalls)
        walls  (append rwalls walls)
        nw     (length walls))

  ;; phuong bo tri "Chon 2 diem" (hoi 1 lan, ap dung cho moi vung)
  (setq dirv nil)
  (if (= *rb:d* "Chon")
    (progn
      (setq p1 (getpoint "\nDiem dau cua phuong mai: "))
      (setq p2 (if p1 (getpoint p1 "\nDiem cuoi cua phuong mai: ")))
      (if (and p1 p2)
        (progn
          (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
          (setq dirv (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1)))))
      )
    )
  )

  ;; da giac cac dam (de day dau phun ra khoi dam) - chi cho DAU PHUN
  (setq nmv 0 nfl 0 nrm 0 bpls nil)
  (if (and beams (not dtm))
    (foreach e2 beams
      (setq wzp (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
      (if (>= (length wzp) 3) (setq bpls (cons wzp bpls)))))
  (setq zones nil)
  (foreach z walls (setq zones (cons (cons z (if (member z rwalls) T nil)) zones)))
  (setq zones (reverse zones))

  (setq hallz (vl-remove-if '(lambda (e) (member e rwalls)) walls))
  (setq all nil skp 0 zi 0 *rz:axpend* nil *rz:axdone* nil *rz:hallz* hallz)
  (foreach z zones
    (setq zi (1+ zi) *rz:axdone* nil)
    (setq *rb:step* (strcat "tinh vung " (itoa zi)))
    ;; dinh mai thuoc vung nay -> phuong hang song song dinh mai
    (setq *rb:apexz* nil *rb:ainfo* nil dz dirv)
    (if apx
      (progn
        (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts (car z))))
        (foreach ap apx
          (foreach cp (rb:apexclip ap wz tol) (setq *rb:apexz* (cons cp *rb:apexz*))))
        (if *rb:apexz* (setq dz (rb:apexdir *rb:apexz*)))))
    ;; lo cua khu: phong (+ khung hanh lang long ben trong, nha cong cong) -> hanh lang vong chi con dai ~3 m
    (setq hl (if (cdr z) nil (if dtm (rz:nestholes (car z) hallz rpolys) rpolys)))
    (setq *rb:rooms* hl)
    ;; hanh lang nha cong cong: dau bao theo TRUC TAM (rz:axisres); khong lam duoc -> rai theo vung tu do (rz:corrres) -> rb:zone
    (setq res (if (and dtm (= *rb:mode* "FLAT") rfar (null (cdr z)))
                (rz:safe 'rz:axisres (list (car z) hl mx rfar fac beams tol) nil)))
    (if (and (null res) dtm (= *rb:mode* "FLAT") rfar (null (cdr z)) hl)
      (setq res (rz:safe 'rz:corrres (list (car z) hl mx rfar fac) nil)))
    (if (null res) (setq res (rb:zone (car z) rens beams mx stp tol dz)))
    ;; mai phang: kiem tra khoang cach toi diem xa nhat; vuot thi giam khoang cach toi da
    (if (and rfar (= *rb:mode* "FLAT"))
      (progn
        (setq ga (rb:effmax (nth 2 res) (nth 4 res))
              gb (rb:effmax (nth 3 res) (nth 5 res)))
        (if (> (/ (sqrt (+ (* ga ga) (* gb gb))) 2.0) (+ rfar 1e-6))
          (progn
            (setq mx2 (rb:floor (/ (* 2.0 rfar) (sqrt 2.0)) stp))
            (if (< mx2 (- mx 1e-6))
              (setq res (rb:zone (car z) rens beams mx2 stp tol dz)))))))
    (if bpls
      (progn
        (setq wzp (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:wpts (car z)))
              bfx (rb:beamfix (car res) bpls wzp mx stp tol (* *rb:bclr* (/ fac 1000.0)))
              res (cons (car bfx) (cdr res))
              nmv (+ nmv (cadr bfx)) nfl (+ nfl (caddr bfx)) nrm (+ nrm (cadddr bfx)))))
    (setq lst (pc:filtpts (rz:drop (car res) (cdr z) hl tol)))
    ;; [FIX] mai doc: bo sung dau bao doc dinh mai o dau hoi / doan thieu
    (if (and *rb:apexz* (= *rb:mode* "SLOPE") lst (null (cdr z)))
      (setq lst (rz:safe (quote rb:apexends) (list lst (mapcar (quote (lambda (q2) (list (car q2) (cadr q2)))) (rb:wpts (car z))) mx tol) lst)))
    (setq *rb:rooms* nil)
    ;; dau bao mai phang: phong nho 1 dau da phu het -> chi 1 dau (khong chia hinh chu nhat)
    (if (and dtm rfar (= *rb:mode* "FLAT") (cdr z) (> (length lst) 1))
      (progn
        (setq wzp (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:wpts (car z))))
        (if (setq q (rb:det1 wzp mx rfar))
          (setq lst (list q)))))
    ;; dau bao mai phang: bo dau du giua cac hinh chu nhat; dich dau ra khoi tuong / khe tuong
    (if (and dtm (= *rb:mode* "FLAT") lst (not (nth 10 res)))
      (progn
        (setq wzp (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:wpts (car z))))
        (if (and rfar (> (length lst) 1) (> (if (nth 8 res) (nth 8 res) 1) 1))
          (setq lst (rz:safe 'rb:detprune (list lst wzp mx rfar hl) lst)))
        (setq lst (rz:safe 'rz:wallfix (list lst wzp hl (* fac 0.1) (rz:gapw fac)) lst))))
    ;; nha cong cong: kiem tra phu hanh lang (hanh lang vong...) - them dau cho chua phu
    (if (and dtm rfar (= *rb:mode* "FLAT") (not (cdr z)) (not *rz:axdone*))
      (setq lst (rz:safe 'rz:patch (list lst (car z) walls rpolys mx rfar fac) lst)))
    (setq n 0 zp nil)
    (foreach q lst
      (if (not (or (rb:near all q dd) (dm:exist q *rb:blk* dd)))
        (setq all (cons q all) n (1+ n) zp (cons q zp))))
    (setq zl (cons (list (if (and dz (> (distance '(0.0 0.0) (list (car dz) (cadr dz))) 1e-9)) dz nil) zp (car z)) zl))
    (setq skp (+ skp (cadr res)))
    (princ (strcat "\n[" (itoa zi) "/" (itoa (length zones)) " "
                   (if (cdr z) "PHONG] " "TUONG] ") (itoa n) " dau phun | "
                   (itoa (length (nth 3 res))) " hang x " (itoa (length (nth 2 res)))
                   " | k/c trong hang: " (rb:gaps (nth 2 res))
                   "| k/c giua hang: " (rb:gaps (nth 3 res))
                   (if (nth 6 res) "| co nhon" "")
                   (if (> (nth 7 res) 0)
                     (strcat "| chia boi " (itoa (nth 7 res)) " dam") "")
                   (if (and (nth 8 res) (> (nth 8 res) 1))
                     (strcat "| vung khong chu nhat -> chia " (itoa (nth 8 res)) " hinh chu nhat, can doi deu 2 phuong") "")
                   (if *rb:ainfo*
                     (strcat "| dinh mai: ben "
                             (cond ((= (car *rb:ainfo*) "L") (if (= (nth 2 *rb:ainfo*) "Ngang") "tren" "trai"))
                                   (T (if (= (nth 2 *rb:ainfo*) "Ngang") "duoi" "phai")))
                             ", cach " (rtos (/ (cadr *rb:ainfo*) *rb:fac*) 2 2) " m")
                     "")
                   (if (nth 9 res)
                     (strcat "| vung co canh xien -> rai theo giao tuyen hang voi tuong, bo sung " (itoa (nth 9 res)) " dau phun") "")))
  )

  ;; DAU PHUN: loai dau trung giua cac vung (phong nho + tui hanh lang ...)
  (if (and all (not (rb:det)) (cdr zones))
    (setq all (rb:crossdedup all zl rwalls mx tol)))

  ;; dau bao (rb:det): KHONG ve duong truc hanh lang (do, net dut); dau phun (PCCC) giu nguyen
  (if (rb:det) (setq *rz:axpend* nil) (rz:axflush))
  (if (null all)
    (princ "\nKhong co vi tri dau phun nao.")
    (progn
      ;; [FIX] block mau co the bi mat (da xoa / doi tab) -> tim lai, khong thay thi bao ro rang
      (setq *rb:step* "kiem tra block mau")
      (if (or (null *rb:blk*) (vl-catch-all-error-p (vl-catch-all-apply 'entget (list *rb:blk*))))
        (setq *rb:blk* (rb:findblk *rb:blkname*)))
      (if (null *rb:blk*)
        (progn (princ (strcat "\nLOI: khong thay block mau [" (if *rb:blkname* *rb:blkname* "?") "] trong tab hien hanh - hay chen 1 block mau roi chay lai.")) (exit)))
      ;; rai block (toa do doi sang UCS cho lenh COPY)
      (setq bpt (trans (cdr (assoc 10 (entget *rb:blk*))) *rb:blk* 0)
            zz  (caddr bpt))
      (setq lst (mapcar '(lambda (q) (list (car q) (cadr q) zz)) (reverse all)))
      (setq *rb:step* "rai block")
      (setq oldos (getvar "OSMODE") oldcm (getvar "CMDECHO"))
      (setq oldcpm (vl-catch-all-apply 'getvar (list "COPYMODE")))
      (if (vl-catch-all-error-p oldcpm)
        (setq oldcpm nil)
        (setvar "COPYMODE" 1)
      )
      (setvar "CMDECHO" 0)
      (setvar "OSMODE" 0)
      (rb:ubegin)
      (setq undo T cnt 0 hden nil)
      (setq base (trans bpt 0 1))
      (foreach tp lst
        (command "_.copy" *rb:blk* "" "_non" base "_non" (trans tp 0 1))
        (rb:applysc (entlast))
        (setq hden (cons (list (car tp) (cadr tp) (entlast)) hden))
        (setq cnt (1+ cnt))
      )
      (if (= *rb:del* "1") (entdel *rb:blk*))
      (rb:uend)
      (setq undo nil)
      (setvar "OSMODE" oldos)
      (setvar "CMDECHO" oldcm)
      (if oldcpm (setvar "COPYMODE" oldcpm))
      (setq oldos nil oldcm nil oldcpm nil)
      ;; (dim khoang cach: da tach ra lenh PCDIM)

      (princ (strcat "\nDa rai " (itoa cnt) " block trong " (itoa nw) " vung tuong"
                     (if (> nb 0) (strcat " (co " (itoa nb) " dam chia khoang, dam xu ly nhu tuong)") "") "."))
      (if (> skp 0)
        (princ (strcat "\nBo qua " (itoa skp) " vi tri nam ngoai vung.")))
      (if (> nrm 0)
        (princ (strcat "\nDa bo " (itoa nrm) " dau phun nam tren dam (vung quanh van duoc cac dau phun khac phu).")))
      (if (> nmv 0)
        (princ (strcat "\nDa day " (itoa nmv) " dau phun ra khoi dam (cach bien dam >= " (rtos *rb:bclr* 2 0) " mm) vi bo di se thieu phu.")))
      (if (> nfl 0)
        (princ (strcat "\nCANH BAO: " (itoa nfl) " dau phun nam tren dam khong day ra duoc (khong du cho trong gioi han 20% khoang cach toi da) - kiem tra thu cong.")))
      (princ (strcat "\n- Khoang cach toi da cho phep : " (rtos mx 2 0)))
      (pc:report)

      ;; che do ket hop: ve ong noi cac dau phun vua rai toi ong chinh
      (if (and *rb:combo* (not (rb:det)) *np:ml* (null *np:main*))
        (progn
          (setq *np:main* (or (and *rb:win* (np:layermains *np:ml* *rb:win*)) (np:mainsauto lst)))
          (princ (strcat "\nTu dong chon " (itoa (length *np:main*)) " ong chinh tren " (itoa (length *np:ml*)) " layer: " (np:mldesc)))))
      (if (and *rb:combo* (not (rb:det)) *np:main*)
        (progn
          (princ "\nDang ve ong noi...")
          (setq *rb:step* "ve ong noi")
          (setq *np:hden* hden)
          (np:draw lst)
          (pc:report)
        )
      )
    )
  )
  (princ)
)


;; ---------------- lenh chinh ----------------

(rb:modreg "RAI")

;;;@@@ END MODULE PC_Rai @@@

;;;@@@ BEGIN MODULE PCCC @@@


(setq *pc:loading* "PCCC")

;;; ============================================================
;;; PCCC.lsp - VE HE THONG CHUA CHAY (lenh PCCC)
;;;   1. Rai dau phun + ve ong noi (tu dong)  2. Rai block dau phun theo khu vuc  3. Ve ong noi dau phun toi ong chinh
;;;   Truoc khi chay: kiem tra khai bao Block DAU PHUN + Layer TUONG (rb:need). Dim: dung PCDIM.
;;;   Phu thuoc: PC_Core.lsp, PCKHAIBAO.lsp, PC_Rai.lsp
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----

(rb:req "CORE")

(rb:req "KHAIBAO")

(rb:req "RAI")




(defun np:cross (a b)
  (- (* (car a) (cadr b)) (* (cadr a) (car b)))
)


(defun np:sub (a b)
  (list (- (car a) (car b)) (- (cadr a) (cadr b)))
)


(defun np:unit2 (v / l)
  (setq l (distance '(0.0 0.0) v))
  (list (/ (car v) l) (/ (cadr v) l))
)


;; Cac dinh cua da tuyen tu khoang cach a den b (a <= b)
(defun np:subpts (pts cum a b tol / out k)
  (setq out (list (np:ptat pts cum a)) k 1)
  (while (< k (1- (length pts)))
    (if (and (> (nth k cum) (+ a tol)) (< (nth k cum) (- b tol)))
      (setq out (append out (list (nth k pts)))))
    (setq k (1+ k))
  )
  (append out (list (np:ptat pts cum b)))
)


;; Giao diem duong thang (p0 + t*dir) voi doan a-b: tra ve (t . s); s trong 0..1 la tren doan
(defun np:isect (p0 dir a b / e den w)
  (setq e (np:sub b a) den (np:cross dir e))
  (if (< (abs den) (* 1e-6 (distance '(0.0 0.0) e)))
    nil
    (progn
      (setq w (np:sub a p0))
      (cons (/ (np:cross w e) den) (/ (np:cross w dir) den))
    )
  )
)


;; Gom cac gia tri thanh nhom: tra ve chi so nhom cua tung gia tri (theo thu tu vao)
(defun np:cluster (vals tol / lst k v e cid prev out)
  (setq k 0 lst nil)
  (foreach v vals
    (setq lst (cons (cons v k) lst) k (1+ k)))
  (setq lst (np:sortkey lst 'car))
  (setq cid 0 prev nil out nil)
  (foreach e lst
    (if (and prev (> (- (car e) prev) tol)) (setq cid (1+ cid)))
    (setq out (cons (cons (cdr e) cid) out) prev (car e)))
  (mapcar 'cdr (vl-sort out '(lambda (a b) (< (car a) (car b)))))
)


;; Phuong luoi dau phun (goc, mod 90 do) va khoang cach lang gieng trung vi
;; Tra ve (goc . trung-vi)
(defun np:nn (hd / n step k s4 c4 ds h g bd nb d a)
  (setq n (length hd) step (max 1 (/ n 200)) k 0 s4 0.0 c4 0.0 ds nil)
  (foreach h hd
    (if (= 0 (rem k step))
      (progn
        (setq bd 1e99 nb nil)
        (foreach g hd
          (setq d (distance (list (car h) (cadr h)) (list (car g) (cadr g))))
          (if (and (> d 1e-9) (< d bd)) (setq bd d nb g))
        )
        (if nb
          (progn
            (setq a (atan (- (cadr nb) (cadr h)) (- (car nb) (car h))))
            (setq s4 (+ s4 (sin (* 4.0 a))) c4 (+ c4 (cos (* 4.0 a))))
            (setq ds (cons bd ds))
          )
        )
      )
    )
    (setq k (1+ k))
  )
  (if ds
    (cons (if (< (+ (abs s4) (abs c4)) 1e-9) 0.0 (/ (atan s4 c4) 4.0))
          (nth (/ (length ds) 2) (np:sortkey ds '(lambda (x) x))))
    nil
  )
)


;; Cac dinh 2D cua ong chinh (LINE / LWPOLYLINE / POLYLINE)
(defun np:mainpts (en / ed typ pts)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LINE")
     (setq pts (list (trans (cdr (assoc 10 ed)) en 0)
                     (trans (cdr (assoc 11 ed)) en 0))))
    (T
     (setq pts (rb:polypts en))
     (if (and pts (= 1 (logand 1 (cdr (assoc 70 ed)))))
       (setq pts (append pts (list (car pts)))))
    )
  )
  (mapcar '(lambda (q) (list (car q) (cadr q))) pts)
)


;; ---------------- layer / duong kinh ----------------
;; Duong kinh DN theo so dau phun (bang TCVN 7336)
(defun np:dn (n / tb r e)
  (setq tb '((2 . 25) (3 . 32) (5 . 40) (10 . 50)
             (20 . 65) (36 . 80) (75 . 100) (140 . 125)))
  (setq r 150)
  (foreach e (reverse tb)
    (if (<= n (car e)) (setq r (cdr e))))
  r
)


;; Tim layer co ten dang DTP_*DNxx (khong phu thuoc dau tieng Viet)
(defun np:findlayer (dn / rec nm found pat)
  (setq pat (strcat "DTP_*DN" (itoa dn))
        rec (tblnext "LAYER" T))
  (while (and rec (not found))
    (setq nm (cdr (assoc 2 rec)))
    (if (wcmatch (strcase nm) pat) (setq found nm))
    (setq rec (tblnext "LAYER"))
  )
  found
)


;; Lay layer DNxx, chua co thi tao (mau theo bang layer)
(defun np:mklayer (dn / nm col)
  (cond
    ((np:findlayer dn))
    (T
      (progn
        (setq nm  (strcat "DTP_\U+1ED0NG DN" (itoa dn))
              col (cond ((cdr (assoc dn '((20 . 41) (25 . 41) (32 . 211) (40 . 161)
                                          (50 . 131) (65 . 90) (80 . 51)))))
                        (T 20)))
        (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                       '(100 . "AcDbLayerTableRecord")
                       (cons 2 nm) '(70 . 0) (cons 62 col)
                       '(6 . "Continuous") '(370 . 20)))
        (if (tblsearch "LAYER" nm) nm "0")
      )
    )
  )
)


;; Layer theo so dau phun n (dung bien lcache, has20 cua np:pipes)
(defun np:getlay (n / dn nm)
  (setq dn (np:dn n))
  ;; tuy chon bo qua DN25: dung DN32 thay the
  (if (and (= dn 25) (= *np:skip25* "1")) (setq dn 32))
  (if (and (= dn 20) (null has20)) (setq dn 25))
  (if (setq nm (cdr (assoc dn lcache)))
    nm
    (progn
      (setq nm (np:mklayer dn))
      (setq lcache (cons (cons dn nm) lcache))
      nm
    )
  )
)


;; Ve doan ong p1-p2 mang n dau phun (dung bien zz, ptol, nline, stat cua np:pipes)
(defun np:line0 (p1 p2 n / lay)
  (if (> (distance p1 p2) ptol)
    (progn
      (setq lay (np:getlay n))
      (cond
        ;; nhanh mau: ve that, ghi lai de gom vao block sau
        ((and curkey *np:fk* (= (fix curkey) *np:fk*))
         (entmake (list '(0 . "LINE") (cons 8 lay)
                        (list 10 (car p1) (cadr p1) zz)
                        (list 11 (car p2) (cadr p2) zz)))
         (setq *np:fdata* (cons (entlast) *np:fdata*)))
        ;; nhanh se duoc rai lai tu block: khong ve
        ((and curkey (member (fix curkey) *np:sk*)) nil)
        (T
         (entmake (list '(0 . "LINE") (cons 8 lay)
                        (list 10 (car p1) (cadr p1) zz)
                        (list 11 (car p2) (cadr p2) zz))))
      )
      (setq nline (1+ nline))
      (if (assoc lay stat)
        (setq stat (subst (cons lay (1+ (cdr (assoc lay stat)))) (assoc lay stat) stat))
        (setq stat (cons (cons lay 1) stat)))
    )
  )
)


;; Ve doan ong p1-p2: neu da chon POLYLINE chua vung ve thi CHI ve phan nam trong polyline
(defun np:line (p1 p2 n / pr)
  (if (or (null *pc:bnd*) (pc:vis p1 p2))
    (np:line0 p1 p2 n)
    (progn
      (setq *pc:nclip* (1+ *pc:nclip*))
      (foreach pr (pc:clipseg p1 p2)
        (np:line0 (car pr) (cadr pr) n))))
)


;; ---------------- NHA CONG CONG: NHANH RIENG CHO TUNG PHONG ----------------
;; *np:rpolys* : cac da giac TUONG PHONG (2D) - hang dau phun ngoai phong khong duoc noi xuyen phong
;; *np:myrooms*: cac phong noi vao ong chinh dang ve (np:pipes)
(defun np:segx (a b c d / d1 d2 d3 d4)
  (setq d1 (np:cross (np:sub b a) (np:sub c a))
        d2 (np:cross (np:sub b a) (np:sub d a))
        d3 (np:cross (np:sub d c) (np:sub a c))
        d4 (np:cross (np:sub d c) (np:sub b c)))
  (and (< (* d1 d2) 0.0) (< (* d3 d4) 0.0))
)


(defun np:crossrooms (a b / hit pl n k)
  (setq hit nil)
  (foreach pl *np:rpolys*
    (if (not hit)
      (progn
        (setq n (length pl) k 0)
        (while (and (not hit) (< k n))
          (if (np:segx a b (nth k pl) (nth (rem (1+ k) n) pl)) (setq hit T))
          (setq k (1+ k))))))
  hit
)


;; Tach 1 hang dau phun thanh cac nhanh tai cac cho trong lon hon gthr
;; (nha cong cong: tach them o cho doan noi cat tuong phong)
(defun np:splitgap (grp bd gthr / srt out cur prev h t0 ph)
  (setq srt (np:sortkey grp '(lambda (h) (rb:dot (list (car h) (cadr h)) bd)))
        cur nil out nil prev nil ph nil)
  (foreach h srt
    (setq t0 (rb:dot (list (car h) (cadr h)) bd))
    (if (and prev
             (or (> (- t0 prev) gthr)
                 (and *np:rpolys* (np:crossrooms ph (list (car h) (cadr h))))))
      (setq out (cons (reverse cur) out) cur nil))
    (setq cur (cons h cur) prev t0 ph (list (car h) (cadr h))))
  (if cur (setq out (cons (reverse cur) out)))
  (reverse out)
)


(defun np:parea (pts / s a b)
  (setq s 0.0 a (last pts))
  (foreach b pts
    (setq s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a)))) a b))
  (abs (/ s 2.0))
)


(defun np:dseg (p a b / dx dy l2 tt)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) l2 (+ (* dx dx) (* dy dy)))
  (setq tt (if (< l2 1e-12) 0.0
             (max 0.0 (min 1.0 (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2)))))
  (distance (list (car p) (cadr p)) (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy))))
)


(defun np:dpoly (p pl / n k best d)
  (setq n (length pl) k 0 best 1e99)
  (while (< k n)
    (setq d (np:dseg p (nth k pl) (nth (rem (1+ k) n) pl)))
    (if (< d best) (setq best d))
    (setq k (1+ k)))
  best
)


;; Huong (don vi) cua doan ong chinh chua diem o khoang cach d doc tuyen
(defun np:segdirat (mp cum d / k n)
  (setq k 0 n (length mp))
  (while (and (< k (- n 2)) (> d (nth (1+ k) cum))) (setq k (1+ k)))
  (np:unit2 (np:sub (nth (1+ k) mp) (nth k mp)))
)


;; Vector don vi cua canh da giac gan diem p nhat
(defun np:wallvec (p pl / n k best d bk a b)
  (setq n (length pl) k 0 best 1e99 bk 0)
  (while (< k n)
    (setq d (np:dseg p (nth k pl) (nth (rem (1+ k) n) pl)))
    (if (and (< d best) (> (distance (nth k pl) (nth (rem (1+ k) n) pl)) 1e-9)) (setq best d bk k))
    (setq k (1+ k)))
  (setq a (nth bk pl) b (nth (rem (1+ bk) n) pl))
  (np:unit2 (np:sub b a))
)


;; Diem tren truc nhanh: P0 + fd*f
(defun np:fp (p0 fd f)
  (list (+ (car p0) (* f (car fd))) (+ (cadr p0) (* f (cadr fd))))
)


;; Cac da giac TUONG PHONG (2D)
(defun np:roomsget ( / lay)
  (setq lay (rb:regr "RoomWall"))
  (if lay
    (mapcar '(lambda (e) (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts e)))
            (rb:layerpolys lay 3)))
)


;; Du lieu 1 phong: rh = dau phun trong phong, rest = dau phun ngoai phong (de nhat dau phun nam tren nhanh vao phong)
;; Tra ve (mi P0 fd sv sfeed tm da qfb cols onf fmax hasdoor)
;;   P0 = diem tren truc nhanh vao phong (di qua tam cua phong), fd = huong tu ong chinh vao phong,
;;   cols = cac COT dau phun (song song ong chinh): (f srel x y z ...) ; onf = (f . dau phun) nam tren nhanh vao
(defun np:roomrec (rh pl rest mps cums bd nnmed ptol /
                   n cen mi i mp cum cp bestd bestcp sg fd sv sfeed hasdoor best dp dc dr dw sc
                   p0 vals ids fmin fmax cols k c r tm da qfb bsc sc2 tolS onf h s f fcol dcb wv cand mj mpj cumj mi0)
  (setq n (float (length rh))
        cen (list (/ (apply '+ (mapcar 'car rh)) n) (/ (apply '+ (mapcar 'cadr rh)) n)))
  ;; ong chinh gan phong nhat
  (setq mi 0 i 0 bestd 1e99 bestcp nil)
  (foreach mp mps
    (setq cp (np:closest cen mp (nth i cums)))
    (if (< (nth 2 cp) bestd) (setq bestd (nth 2 cp) mi i bestcp cp))
    (setq i (1+ i)))
  (setq mp (nth mi mps) cum (nth mi cums))
  (if pl
    (setq sg (if (>= (rb:dot (np:sub cen (car bestcp)) bd) 0.0) 1.0 -1.0)
          fd (list (* sg (car bd)) (* sg (cadr bd))))
    ;; che do NHOM (nhanh ngoai phong): vuong goc voi ong chinh GAN NHAT, huong tu ong chinh vao nhom
    (progn
      (setq fd (np:segdirat mp cum (cadr bestcp))
            fd (list (- (cadr fd)) (car fd)))
      (if (< (rb:dot (np:sub cen (car bestcp)) fd) 0.0) (setq fd (list (- (car fd)) (- (cadr fd)))))))
  (setq sv (list (- (cadr fd)) (car fd)))
  ;; cua phong: cua nam tren tuong phong, gan ong chinh nhat -> nhanh vao di qua giua cua
  (setq sfeed nil hasdoor nil best 1e99)
  (if (and pl (rb:regr "RoomDoor"))
    (foreach de (rb:layerpolys (rb:regr "RoomDoor") 3)
      (setq dp (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts de)))
      (if dp
        (progn
          (setq dc (list (/ (apply '+ (mapcar 'car dp)) (length dp))
                         (/ (apply '+ (mapcar 'cadr dp)) (length dp))))
          (setq dr (/ (distance (list (apply 'min (mapcar 'car dp)) (apply 'min (mapcar 'cadr dp)))
                                (list (apply 'max (mapcar 'car dp)) (apply 'max (mapcar 'cadr dp))))
                      2.0))
          (setq dw (np:dpoly dc pl))
          (setq sc (distance dc (car bestcp)))
          (if (and (<= dw (+ dr ptol)) (< sc best))
            (setq best sc sfeed (rb:dot dc sv) hasdoor T dcb dc))))))
  ;; co cua: nhanh vao VUONG GOC voi tuong co cua, huong tu cua vao phong (khong phu thuoc phuong ong chinh)
  (if hasdoor
    (progn
      (setq wv (np:wallvec dcb pl)
            fd (list (- (cadr wv)) (car wv)))
      (if (< (rb:dot (np:sub cen dcb) fd) 0.0) (setq fd (list (- (car fd)) (- (cadr fd)))))
      (setq sv (list (- (cadr fd)) (car fd))
            sfeed (rb:dot dcb sv))))
  (if (null sfeed)
    (setq sfeed (if pl
                  (rb:dot cen sv)
                  (/ (+ (apply 'min (mapcar '(lambda (h) (rb:dot (list (car h) (cadr h)) sv)) rh))
                        (apply 'max (mapcar '(lambda (h) (rb:dot (list (car h) (cadr h)) sv)) rh))) 2.0))))
  (setq p0 (list (+ (car cen) (* (car sv) (- sfeed (rb:dot cen sv))))
                 (+ (cadr cen) (* (cadr sv) (- sfeed (rb:dot cen sv))))))
  ;; chia dau phun trong phong thanh cac COT (cung toa do f)
  (setq vals (mapcar '(lambda (h) (rb:dot (np:sub (list (car h) (cadr h)) p0) fd)) rh)
        ids  (np:cluster vals (* 0.25 nnmed))
        fmin (apply 'min vals) fmax (apply 'max vals))
  (setq cols nil k 0)
  (while (<= k (apply 'max ids))
    (setq c nil i 0)
    (foreach h rh
      (if (= (nth i ids) k)
        (setq c (cons (cons (rb:dot (np:sub (list (car h) (cadr h)) p0) sv) h) c)))
      (setq i (1+ i)))
    (if c
      (progn
        (setq c (np:sortkey c 'car))
        (setq fcol (/ (apply '+ (mapcar '(lambda (e) (rb:dot (np:sub (list (cadr e) (caddr e)) p0) fd)) c))
                      (float (length c))))
        (setq cols (cons (cons fcol c) cols))))
    (setq k (1+ k)))
  (setq cols (np:sortkey cols 'car))
  ;; giao truc nhanh voi ong chinh: lay giao diem gan phong nhat o phia ong chinh
  ;; co cua: tim tren TAT CA ong chinh giao diem cua truc nhanh o phia ngoai cua; khong cua: ong chinh gan nhat
  (setq tm nil da nil qfb nil bsc 1e99 mi0 mi)
  (setq cand (if hasdoor (progn (setq i -1) (mapcar '(lambda (m) (setq i (1+ i))) mps)) (list mi)))
  (foreach mj cand
    (setq mpj (nth mj mps) cumj (nth mj cums) k 0)
    (while (< k (1- (length mpj)))
      (setq r (np:isect p0 fd (nth k mpj) (nth (1+ k) mpj)))
      (if (and r (>= (cdr r) -1e-6) (<= (cdr r) (+ 1.0 1e-6)))
        (progn
          (setq sc2 (if (<= (car r) (+ fmin ptol)) (- fmin (car r)) (+ 1e9 (abs (- (car r) fmin)))))
          (if (< sc2 bsc)
            (setq bsc sc2 tm (car r) mi mj mp mpj cum cumj
                  da (+ (nth k cumj) (* (max 0.0 (min 1.0 (cdr r))) (- (nth (1+ k) cumj) (nth k cumj))))))))
      (setq k (1+ k))))
  (if (and tm (>= bsc 1e9)) (setq tm nil))   ; chi nhan ong chinh o phia ngoai (truoc cot dau tien)
  (if (null tm)
    (progn
      ;; truc nhanh khong cat ong chinh: noi tu diem gan nhat cua ong chinh
      (setq mi mi0 qfb (car bestcp) da (cadr bestcp)
            tm (rb:dot (np:sub qfb p0) fd))))
  ;; dau phun NGOAI phong nam tren nhanh di vao phong (giua ong chinh va cot xa nhat)
  (setq tolS (* 0.02 nnmed) onf nil)
  (foreach h rest
    (setq s (rb:dot (np:sub (list (car h) (cadr h)) p0) sv)
          f (rb:dot (np:sub (list (car h) (cadr h)) p0) fd))
    (if (and (<= (abs s) tolS) (>= f (- tm ptol)) (<= f (+ fmax ptol)))
      (setq onf (cons (cons f h) onf))))
  (list mi p0 fd sv sfeed tm da qfb cols onf fmax hasdoor (null pl))
)


;; Tong chieu dai ong cua 1 nhanh (nhanh vao + cac cot) de so sanh voi noi rieng tung dau phun
(defun np:reccost (rec / tm qfb cols fmax p0 fd tot c mn mx e)
  (setq p0 (nth 1 rec) fd (nth 2 rec) tm (nth 5 rec) qfb (nth 7 rec) cols (nth 8 rec) fmax (nth 10 rec))
  (setq tot (abs (- (max fmax tm) tm)))
  (if qfb (setq tot (+ tot (distance qfb (np:fp p0 fd tm)))))
  (foreach c cols
    (setq mn 0.0 mx 0.0)
    (foreach e (cdr c)
      (setq mn (min mn (car e)) mx (max mx (car e))))
    (setq tot (+ tot (- mx mn))))
  tot
)


;; Tach dau phun trong phong ra khoi hd. Tra ve (hd-con-lai ds-phong-theo-ong-chinh ds-da-giac-phong)
(defun np:rooms (hd mps cums bd nnmed ptol /
                 polys ord asg rest k done h pl rh rec roomsby o pv keys ukeys kk grp g ind i bd2 cp mp)
  (setq polys (np:roomsget))
  (if (null polys)
    (progn
      (princ "\nNha cong cong: chua khai bao / khong co polyline TUONG PHONG -> noi ong nhu nha xuong.")
      (list hd nil nil))
    (progn
      (setq ord  (np:sortkey polys 'np:parea)              ; phong nho -> lon (phong long nhau: gan vao phong nho nhat)
            asg  (mapcar '(lambda (p) nil) ord)
            rest nil)
      (foreach h hd
        (setq k 0 done nil)
        (foreach pl ord
          (if (and (not done) (rb:inpoly (list (car h) (cadr h)) pl ptol))
            (setq asg (np:nthset asg k (cons h (nth k asg))) done T))
          (setq k (1+ k)))
        (if (not done) (setq rest (cons h rest))))
      (setq rest (reverse rest)
            roomsby (mapcar '(lambda (m) nil) mps)
            k 0)
      (foreach pl ord
        (setq rh (reverse (nth k asg)))
        (if rh
          (progn
            (setq rec (np:roomrec rh pl rest mps cums bd nnmed ptol))
            (foreach o (nth 9 rec) (setq rest (vl-remove (cdr o) rest)))
            (setq roomsby (np:nthset roomsby (car rec) (append (nth (car rec) roomsby) (list rec))))))
        (setq k (1+ k)))
      ;; dau phun ngoai phong con lai: moi hang (khong cat tuong phong) = 1 nhanh rieng,
      ;; noi VUONG GOC vao ONG CHINH GAN NHAT tai giua nhanh
      (setq *np:rpolys* ord)
      (if rest
        (progn
          (setq pv (list (- (cadr bd)) (car bd))
                keys (np:cluster (mapcar '(lambda (h) (rb:dot (list (car h) (cadr h)) pv)) rest) (* 0.25 nnmed))
                ukeys nil)
          (foreach kk keys (if (not (member kk ukeys)) (setq ukeys (cons kk ukeys))))
          (setq ukeys (reverse ukeys) k 0)
          (foreach kk ukeys
            (setq grp nil k 0)
            (foreach h rest
              (if (= (nth k keys) kk) (setq grp (cons h grp)))
              (setq k (1+ k)))
            (foreach g (np:splitgap (reverse grp) bd (* 400.0 ptol))
              (setq rec (np:roomrec g nil nil mps cums bd nnmed ptol))
              ;; so sanh: 1 nhanh chung (nhanh vao + cot) hay moi dau phun noi rieng vuong goc vao ong chinh -> chon cach it ong hon
              (if (> (length g) 1)
                (progn
                  (setq ind 0.0)
                  (foreach h g
                    (setq i 0 bd2 1e99)
                    (foreach mp mps
                      (setq cp (np:closest (list (car h) (cadr h)) mp (nth i cums)))
                      (if (< (nth 2 cp) bd2) (setq bd2 (nth 2 cp)))
                      (setq i (1+ i)))
                    (setq ind (+ ind bd2)))
                  (if (<= ind (np:reccost rec))
                    (setq rec nil))))
              (if rec
                (setq roomsby (np:nthset roomsby (car rec) (append (nth (car rec) roomsby) (list rec))))
                (foreach h g
                  (setq rec (np:roomrec (list h) nil nil mps cums bd nnmed ptol))
                  (setq roomsby (np:nthset roomsby (car rec) (append (nth (car rec) roomsby) (list rec))))))))
          (setq rest nil)))
      (list rest roomsby ord)
    )
  )
)


;; Ve nhanh rieng cua 1 phong (goi trong np:pipes - dung bien np:pipes). Tra ve (da . so-dau-phun)
;;   - nhanh vao: tu ong chinh (vuong goc) di qua cua phong toi cac cot dau phun; DN theo TONG so dau phun
;;     trong phong (+ dau phun nam tren nhanh), giam dan sau moi cot
;;   - moi cot dau phun (song song ong chinh) noi vao nhanh vao tai giao diem, chia 2 phia
(defun np:roomdraw (rec / p0 fd tm da qfb cols onf nodes nn remn prev c f tap hl hr nx ch2 prevp restn upn e pt nd)
  (setq p0 (nth 1 rec) fd (nth 2 rec) tm (nth 5 rec) da (nth 6 rec) qfb (nth 7 rec)
        cols (nth 8 rec) onf (mapcar 'car (nth 9 rec)))
  (setq nodes nil nn 0)
  (foreach c cols
    (setq nodes (cons (cons (car c) (length (cdr c))) nodes) nn (+ nn (length (cdr c)))))
  (foreach f onf
    (setq nodes (cons (cons f 1) nodes) nn (1+ nn)))
  (setq nodes (np:sortkey nodes 'car))
  ;; nhanh vao phong
  (if qfb (np:line qfb (np:fp p0 fd tm) nn))
  (setq prev tm remn nn)
  (foreach nd nodes
    (np:line (np:fp p0 fd prev) (np:fp p0 fd (car nd)) remn)
    (setq remn (- remn (cdr nd)) prev (car nd)))
  ;; cac cot dau phun
  (foreach c cols
    (setq f (car c) tap (np:fp p0 fd f) hl nil hr nil nx 0)
    (foreach e (cdr c)                      ; e = (srel x y z)
      (cond ((< (abs (car e)) ptol) (setq nx (1+ nx)))
            ((> (car e) 0) (setq hr (cons e hr)))
            (T (setq hl (cons e hl)))))
    (setq hl (np:sortkey hl '(lambda (e) (- (car e))))
          hr (np:sortkey hr 'car))
    (foreach ch2 (list hl hr)
      (setq prevp tap restn (length ch2) upn (if (> nx 0) 1 0))
      (foreach e ch2
        (setq pt (list (cadr e) (caddr e)))
        (np:line prevp pt (+ restn upn))
        (setq prevp pt restn (1- restn) upn 1))))
  (if (or (> nn 1) (not (nth 12 rec)))
  (princ (strcat (if (nth 12 rec) "\n  Nhanh ngoai phong: " "\n  Phong: ") (itoa nn) " dau phun, " (itoa (length cols)) " cot, nhanh vao DN" (itoa (np:dn nn))
                 (if (or (nth 11 rec) (nth 12 rec)) "" " (khong thay cua phong: nhanh vao di qua tam phong)"))))
  (cons da nn)
)


;; ---------------- NOI TAT CA DAU PHUN THANH 1 CUM ROI MOI VE ONG CHINH ----------------
(defun np:cluon ()
  (and (= *np:clu* "1") (null *rb:combo*))
)


;; 1 doan ong tu dau phun a toi dau phun b; neu 2 dau khac cot va lech ca 2 phuong
;; thi di them 1 khuyu: tu a di theo phuong nhanh bd roi theo phuong ong chinh.
;; Phan tu dau phun: (x y a c cot)
(defun np:cluseg (a b n bd / pa pb da2 el)
  (setq pa (list (car a) (cadr a)) pb (list (car b) (cadr b)))
  (setq da2 (- (nth 2 b) (nth 2 a)))
  (if (and (> (abs da2) ptol)
           (> (abs (- (nth 3 b) (nth 3 a))) ptol))
    (progn
      (setq el (list (+ (car pa) (* da2 (car bd))) (+ (cadr pa) (* da2 (cadr bd)))))
      (np:line pa el n)
      (np:line el pb n))
    (np:line pa pb n)
  )
)


;; Noi tat ca dau phun trong hd thanh 1 chuoi (di tung cot song song ong chinh,
;; cot xa ong chinh truoc, cac cot noi nhau o cung 1 dau), roi 1 ong noi vuong goc
;; (phuong bd) tu dau phun giua cot gan ong chinh nhat toi ong chinh.
;; DN tinh theo so dau phun NOI VOI tung doan. Tra ve ((khoang-cach-doc-ong-chinh . so-dau) ...)
(defun np:clu (hd mp cum bd / cd pts ids idp cols col i k p cl asc endc ci path m nlast hc
               h p0 best bdist nseg r tx da q cp side prev restn e el)
  (setq cd (list (- (cadr bd)) (car bd)))
  (setq pts (mapcar '(lambda (h) (list (car h) (cadr h)
                                       (rb:dot (list (car h) (cadr h)) bd)
                                       (rb:dot (list (car h) (cadr h)) cd)))
                    hd))
  ;; gom thanh cot (cung toa do theo phuong bd)
  (setq ids (np:cluster (mapcar 'caddr pts) (* 50.0 ptol)))
  (setq idp nil k 0)
  (foreach p pts
    (setq idp (cons (cons (nth k ids) p) idp) k (1+ k)))
  (setq idp (reverse idp) cols nil i 0)
  (repeat (1+ (apply 'max ids))
    (setq col (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) i)) idp)))
    (if col (setq cols (cons col cols)))
    (setq i (1+ i)))
  ;; sap cot: xa ong chinh nhat truoc, gan ong chinh nhat sau cung
  (setq cl (mapcar '(lambda (c)
                      (cons (- (apply 'min
                                      (mapcar '(lambda (p2)
                                                 (nth 2 (np:closest (list (car p2) (cadr p2)) mp cum)))
                                              c)))
                            c))
                   cols))
  (setq cl (mapcar 'cdr (np:sortkey cl 'car)))
  ;; duong di: moi cot sap theo phuong ong chinh, chon chieu sao cho dau vao
  ;; gan dau ra cua cot truoc
  (setq path nil endc nil ci 0)
  (foreach col cl
    (setq asc (np:sortkey col '(lambda (p2) (nth 3 p2))))
    (if (and endc
             (> (abs (- endc (nth 3 (car asc)))) (abs (- endc (nth 3 (last asc))))))
      (setq asc (reverse asc)))
    (foreach p asc (setq path (cons (append p (list ci)) path)))
    (setq endc (nth 3 (last asc)) ci (1+ ci)))
  (setq path (reverse path) m (length path))
  ;; dau phun noi ong chinh: o GIUA cot gan ong chinh nhat
  (setq nlast (length (vl-remove-if-not '(lambda (p2) (= (nth 4 p2) (1- ci))) path)))
  (setq hc (+ (- m nlast) (/ nlast 2)))
  (setq h (nth hc path) p0 (list (car h) (cadr h)))
  ;; diem noi tren ong chinh: giao cua phuong bd tu dau phun do voi ong chinh
  (setq best nil bdist 1e99 k 0 nseg (1- (length mp)))
  (while (< k nseg)
    (setq r (np:isect p0 bd (nth k mp) (nth (1+ k) mp)))
    (if (and r (>= (cdr r) -1e-6) (<= (cdr r) (+ 1.0 1e-6)) (< (abs (car r)) bdist))
      (setq bdist (abs (car r))
            best (list (car r)
                       (+ (nth k cum)
                          (* (max 0.0 (min 1.0 (cdr r)))
                             (- (nth (1+ k) cum) (nth k cum)))))))
    (setq k (1+ k)))
  (if best
    (setq tx (car best) da (cadr best)
          q (list (+ (car p0) (* tx (car bd))) (+ (cadr p0) (* tx (cadr bd)))))
    (progn
      (setq nfb (1+ nfb))
      (setq cp (np:closest p0 mp cum) q (car cp) da (cadr cp))
      ;; khuyu vuong goc: tu diem gan nhat di theo phuong ong chinh roi theo bd
      (setq tx (rb:dot (np:sub q p0) bd))
      (setq el (list (+ (car p0) (* tx (car bd))) (+ (cadr p0) (* tx (cadr bd)))))
    )
  )
  ;; ve: ong chinh -> dau phun noi (mang ca m dau), roi 2 phia
  (if (and (null best) el)
    (progn (np:line q el m) (np:line el p0 m))
    (np:line q p0 m))
  (foreach side (list -1 1)
    (setq prev h k hc
          restn (if (= side -1) hc (- m hc 1)))
    (repeat restn
      (setq k (+ k side) e (nth k path))
      (np:cluseg prev e (1+ restn) bd)
      (setq prev e restn (1- restn))))
  (princ (strcat "\nNoi " (itoa m) " dau phun thanh 1 cum (" (itoa ci) " cot), 1 diem noi ong chinh."))
  (list (cons da m))
)


;; ---------------- ve ong ----------------
;; hd  : danh sach dau phun (x y z khoa-hang)
;; mp  : cac dinh 2D cua ong chinh
;; bd  : phuong ong nhanh (vector don vi 2D)
;; drawmain: T = ve ca ong chinh theo DN, sp = diem cap nuoc (2D)
(defun np:pipes (hd mp bd drawmain sp ptol
                 / lcache has20 stat nline cum total nseg keys kk grp
                   p0 tl tmin tmax best bdist k r tx dd q da xp hl hr ch2 nx h e ti
                   prev pt cnt nb loads nfb zz rev a b pos cur remn restn upn groups gthr sd st0 x pts c0 p2 l bestd cp curkey)
  (setq zz (if hd (nth 2 (car hd)) *np:zz*) lcache nil stat nil nline 0 nfb 0 loads nil)
  (setq has20 (np:findlayer 20))
  (setq cum (np:cum mp) total (last cum) nseg (1- (length mp)))

  ;; nhom dau phun theo hang
  (setq keys nil)
  (foreach h hd
    (setq kk (nth 3 h))
    (if (not (member kk keys)) (setq keys (cons kk keys)))
  )
  ;; moi hang = 1 hoac nhieu nhanh; hang bi dut quang (khoang trong lon)
  ;; thi tach thanh cac nhanh rieng, KHONG noi ong qua cho trong
  (setq groups nil gthr (* 400.0 ptol))
  (foreach kk (reverse keys)
    (setq groups
      (append groups
        (np:splitgap (vl-remove-if-not '(lambda (h) (= (nth 3 h) kk)) hd) bd gthr))))
  (if (np:cluon) (setq loads (np:clu hd mp cum bd)))
  (foreach grp (if (np:cluon) nil groups)
    (setq curkey (nth 3 (car grp)))
    (setq p0 (list (car (car grp)) (cadr (car grp))))
    (setq tl (mapcar '(lambda (h) (rb:dot (np:sub (list (car h) (cadr h)) p0) bd)) grp))
    (setq tmin (apply 'min tl) tmax (apply 'max tl))

    ;; giao diem truc nhanh voi ong chinh
    (setq best nil bdist 1e99 k 0)
    (while (< k nseg)
      (setq r (np:isect p0 bd (nth k mp) (nth (1+ k) mp)))
      (if (and r (>= (cdr r) -1e-6) (<= (cdr r) (+ 1.0 1e-6)))
        (progn
          (setq tx (car r))
          (setq dd (cond ((< tx tmin) (- tmin tx)) ((> tx tmax) (- tx tmax)) (T 0.0)))
          (if (< dd bdist)
            (setq bdist dd
                  best (list tx (+ (nth k cum)
                                   (* (max 0.0 (min 1.0 (cdr r)))
                                      (- (nth (1+ k) cum) (nth k cum)))))))
        )
      )
      (setq k (1+ k))
    )
    (if best
      (setq tx (car best) da (cadr best) q nil)
      (progn
        ;; truc nhanh khong cat ong chinh: noi dau phun gan ong chinh nhat
        (setq nfb (1+ nfb) bestd 1e99)
        (foreach h grp
          (setq cp (np:closest (list (car h) (cadr h)) mp cum))
          (if (< (nth 2 cp) bestd)
            (setq bestd (nth 2 cp) q (car cp) da (cadr cp)
                  tx (rb:dot (np:sub (list (car h) (cadr h)) p0) bd)))
        )
      )
    )
    (setq xp (list (+ (car p0) (* tx (car bd))) (+ (cadr p0) (* tx (cadr bd)))))
    (if (null q) (setq q xp))

    ;; chia dau phun ve 2 phia cua diem noi
    (setq hl nil hr nil nx 0)
    (foreach h grp
      (setq ti (- (rb:dot (np:sub (list (car h) (cadr h)) p0) bd) tx))
      (cond
        ((< (abs ti) ptol) (setq nx (1+ nx)))
        ((> ti 0) (setq hr (cons (cons ti h) hr)))
        (T (setq hl (cons (cons (- ti) h) hl)))
      )
    )
    (setq hl (np:sortkey hl 'car)
          hr (np:sortkey hr 'car))
    (setq nb (+ nx (length hl) (length hr)))

    ;; doan tu ong chinh den truc nhanh (neu co), mang ca nhanh
    (np:line q xp nb)
    ;; chia cap ong: so dau phun cua 1 doan = so dau phun NOI VOI doan do
    ;; (gom dau phun o 2 dau doan + cac dau phia sau).
    ;; vd 4 dau: ong chinh->d1 (4: DN40), d1->d2 (4: DN40),
    ;;           d2->d3 (3: DN32), d3->d4 (2: DN25 / DN32 neu bo qua DN25)
    (foreach ch2 (list hl hr)
      (setq prev xp restn (length ch2) upn (if (> nx 0) 1 0))
      (foreach e ch2
        (setq pt (list (cadr e) (caddr e)))
        (np:line prev pt (+ restn upn))
        (setq prev pt restn (1- restn) upn 1)
      )
    )
    (setq loads (cons (cons da nb) loads))
  )
  (setq curkey nil)
  ;; nha cong cong: moi phong = 1 nhanh rieng noi vao ong chinh
  (foreach rr *np:myrooms*
    (setq loads (cons (np:roomdraw rr) loads)))

  ;; ve ca ong chinh: tu dau cap nuoc, doan nao mang so dau phun con lai phia sau
  (if (and drawmain sp loads)
    (progn
      (setq rev (< (distance sp (last mp)) (distance sp (car mp))))
      (setq loads (mapcar '(lambda (l) (cons (if rev (- total (car l)) (car l)) (cdr l))) loads))
      (setq loads (np:sortkey loads 'car))
      (setq remn 0)
      (foreach l loads (setq remn (+ remn (cdr l))))
      (setq cur 0.0)
      (foreach l loads
        (setq pos (car l))
        (if (> pos (+ cur ptol))
          (progn
            (if rev
              (setq a (- total pos) b (- total cur))
              (setq a cur b pos))
            (setq pts (np:subpts mp cum a b ptol))
            (setq c0 (car pts))
            (foreach p2 (cdr pts)
              (np:line c0 p2 remn)
              (setq c0 p2))
            (setq cur pos)
          )
        )
        (setq remn (- remn (cdr l)))
      )
    )
  )

  (princ (strcat "\nDa ve " (itoa nline) " doan ong, " (itoa (if (np:cluon) 1 (length groups))) (if (np:cluon) " cum" " nhanh")
                 (if *np:myrooms* (strcat " + " (itoa (length *np:myrooms*)) " phong") "") ":"))
  (foreach e (reverse stat)
    (princ (strcat "\n  " (car e) " : " (itoa (cdr e)) " doan")))
  (if (> nfb 0)
    (princ (strcat "\nCo " (itoa nfb)
                   " nhanh khong cat ong chinh: noi bang doan thang toi diem gan nhat.")))
)


;; ---------------- hop thoai ----------------
(defun np:defaults ()
  (if (null *np:dir*)   (setq *np:dir* "Auto"))
  (if (null *np:mainp*) (setq *np:mainp* "0"))
  (if (null *np:skip25*) (setq *np:skip25* "0"))
  (if (null *np:blkmode*) (setq *np:blkmode* "1"))
  (if (null *np:clu*) (setq *np:clu* "0"))
  (setq *np:ml* (kb:mainlist) *np:mlloaded* T)   ; doc lai moi lan: cap nhat khi vua khai bao them loai ong
)


;; Mo ta cac layer ong chinh (nhieu loai): "A, B, C"
(defun np:mldesc ( / l)
  (setq l *np:ml*)
  (cond ((null l) "")
        ((listp l) (apply 'strcat (cons (car l) (mapcar '(lambda (x) (strcat ", " x)) (cdr l)))))
        (T l))
)


;; Ghi file DCL tam, tra ve duong dan








(defun np:pickhd ( / ss i lst)
  (princ "\nChon cac block dau phun (window/crossing), Enter de ket thuc: ")
  (setq ss (vl-catch-all-apply 'ssget (list '((0 . "INSERT")))))
  (if (or (vl-catch-all-error-p ss) (null ss))
    nil
    (progn
      (setq i 0 lst nil)
      (repeat (sslength ss)
        (setq lst (cons (ssname ss i) lst) i (1+ i)))
      (reverse lst)
    )
  )
)


;; Vung (xmin ymin xmax ymax) bao cac diem pts, no ra 8%
(defun np:autowin (pts / x0 x1 y0 y1 m)
  (setq x0 (apply 'min (mapcar 'car pts)) x1 (apply 'max (mapcar 'car pts))
        y0 (apply 'min (mapcar 'cadr pts)) y1 (apply 'max (mapcar 'cadr pts))
        m  (* 0.08 (max (- x1 x0) (- y1 y0) 1.0)))
  (list (- x0 m) (- y0 m) (+ x1 m) (+ y1 m))
)


;; Tu dong chon ong chinh quanh cac diem hd: thu vung (no 8%), neu 0 ong thi lay TOAN BO ong tren layer
;; (ong chinh thuong chay ngoai khung bao cua dau phun; khong dung polyline vung ve cu *pc:bnd*)
(defun np:mainsauto (hd / oldb r)
  (setq oldb *pc:bnd* *pc:bnd* nil)
  (setq r (np:layermains *np:ml* (np:autowin hd)))
  (if (null r)
    (progn
      (setq r (np:layermains *np:ml* nil))
      (if r
        (princ "\nKhong co ong chinh gan dau phun -> lay toan bo ong tren cac layer ong chinh.")
        (princ (strcat "\nKhong co doi tuong LINE/POLYLINE nao tren layer: " (np:mldesc)
                       " (tab hien tai). Kiem tra ten layer / tab Model-Layout.")))))
  (setq *pc:bnd* oldb)
  r
)


;; TU DONG chon tat ca LINE / POLYLINE tren layer lay (giao voi vung win neu co)
(defun np:layermains (lay win / ss i en pts lst x0 x1 y0 y1)
  (if (and lay (kb:lfilter lay)
           (setq ss (ssget "X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE") (cons 8 (kb:lfilter lay))
                                     (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0 lst nil)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i)
              pts (np:mainpts en))
        (if (and (>= (length pts) 2) (> (last (np:cum pts)) 1e-6))
          (if win
            (progn
              (setq x0 (apply 'min (mapcar 'car pts)) x1 (apply 'max (mapcar 'car pts))
                    y0 (apply 'min (mapcar 'cadr pts)) y1 (apply 'max (mapcar 'cadr pts)))
              (if (and (<= x0 (nth 2 win)) (>= x1 (nth 0 win))
                       (<= y0 (nth 3 win)) (>= y1 (nth 1 win))
                       (pc:touch pts))
                (setq lst (cons en lst))))
            (setq lst (cons en lst))))
      )
      (reverse lst)
    )
  )
)


;; Ong chinh hop le: da chon tay, hoac co layer ong chinh co doi tuong
(defun np:mainsok ()
  (cond (*np:main* T)
        ((and *np:ml* (np:layermains *np:ml* nil)) T)
        (T nil))
)


;; Mo ta ong chinh da chon
(defun np:descmain ()
  (cond
    (*np:main* (strcat "Da chon " (itoa (length *np:main*)) " ong chinh"))
    (*np:ml*
     (strcat (itoa (length *np:ml*)) " loai ong (" (np:mldesc) "): "
             (itoa (length (np:layermains *np:ml* nil))) " ong (tu dong chon theo vung ve)"))
    (T "(CHUA KHAI BAO)")
  )
)


;; Chon NHIEU ong chinh (LINE / POLYLINE) -> danh sach ename
(defun np:pickmain ( / ss i en lst bad pts)
  (princ "\nChon cac ong chinh (LINE / POLYLINE), Enter de ket thuc: ")
  (setq ss (vl-catch-all-apply 'ssget (list '((0 . "LINE,LWPOLYLINE,POLYLINE")))))
  (if (or (vl-catch-all-error-p ss) (null ss))
    nil
    (progn
      (setq i 0 lst nil bad 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i)
              pts (np:mainpts en))
        (if (and (>= (length pts) 2) (> (last (np:cum pts)) 1e-6))
          (setq lst (cons en lst))
          (setq bad (1+ bad))))
      (if (> bad 0)
        (princ (strcat "\nBo qua " (itoa bad) " doi tuong khong hop le.")))
      (reverse lst)
    )
  )
)


;; ---------------- thuc hien ----------------
;; (dung chung bien oldcm / undo cua c:NOIONG)
;; ---------------- NOI TUNG DAU PHUN (nha cong cong) ----------------
;; Chon lan luot dau phun 1, 2, 3... roi chon 1 ONG (LINE/POLYLINE) -> tu ve ong noi cac dau phun
;; theo thu tu chon, doan cuoi noi vuong goc vao ong da chon. DN theo so dau phun phia sau.
;; Khong chon ong (Enter) -> chi noi cac dau phun voi nhau.
(defun np:chaindn (n / dn)
  (setq dn (np:dn n))
  (if (and (= dn 25) (= *np:skip25* "1")) (setq dn 32))
  (np:mklayer dn)
)

(defun np:chainmk (p1 p2 n / z)
  (setq z (if (caddr p1) (caddr p1) 0.0))
  (if (> (distance (list (car p1) (cadr p1)) (list (car p2) (cadr p2))) 1e-6)
    (progn
      (entmake (list '(0 . "LINE") (cons 8 (np:chaindn n))
                     (list 10 (car p1) (cadr p1) z)
                     (list 11 (car p2) (cadr p2) z)))
      T)
    nil)
)

;; Chon 1 doi tuong: ("HEAD" en) / ("PIPE" en) / ("BAD" en) / nil (Enter, Esc hoac bam trung)
(defun np:chainpick (k / r en typ)
  (setq r (vl-catch-all-apply 'entsel
            (list (strcat "\nChon dau phun thu " (itoa k)
                          (if (> k 1) " (hoac chon ONG de noi, Enter de ket thuc): " " (Enter de thoat): ")))))
  (if (or (vl-catch-all-error-p r) (null r))
    nil
    (progn
      (setq en (car r) typ (cdr (assoc 0 (entget en))))
      (cond ((= typ "INSERT") (list "HEAD" en))
            ((member typ '("LINE" "LWPOLYLINE" "POLYLINE")) (list "PIPE" en))
            (T (list "BAD" en)))))
)

;; heads = ((x y z en) ...) theo thu tu chon;  pipe = ename ong dich hoac nil
(defun np:chaindraw (heads pipe / pts n pp cum c1 c2 cl k nseg lays lay)
  (setq pts (mapcar '(lambda (h) (list (car h) (cadr h) (caddr h))) heads)
        n (length pts) nseg 0 lays nil)
  (if pipe
    (progn
      (setq pp (np:mainpts pipe) cum (np:cum pp)
            c1 (np:closest (car pts) pp cum)
            c2 (np:closest (last pts) pp cum))
      ;; dau gan ong nhat la dau ra ong
      (if (and c1 c2 (< (caddr c1) (caddr c2)))
        (setq pts (reverse pts) cl c1)
        (setq cl c2))))
  (setq k 0)
  (while (< k (1- n))
    (if (np:chainmk (nth k pts) (nth (1+ k) pts) (1+ k))
      (progn (setq nseg (1+ nseg) lay (np:chaindn (1+ k)))
             (if (not (member lay lays)) (setq lays (cons lay lays)))))
    (setq k (1+ k)))
  (if (and pipe cl)
    (if (np:chainmk (last pts) (list (car (car cl)) (cadr (car cl)) (caddr (last pts))) n)
      (progn (setq nseg (1+ nseg) lay (np:chaindn n))
             (if (not (member lay lays)) (setq lays (cons lay lays))))))
  (princ (strcat "\nDa noi " (itoa n) " dau phun: ve " (itoa nseg) " doan ong"
                 (if pipe ", doan cuoi noi vao ong da chon" " (chua noi vao ong)")
                 ". Layer: " (if lays (apply 'strcat (cons (car lays) (mapcar '(lambda (x) (strcat ", " x)) (cdr lays)))) "-")))
)

(defun np:chain ( / loop heads pipe grp item k p ed en)
  (rb:ubegin)
  (setq loop T)
  (while loop
    (setq heads nil pipe nil grp T k 1)
    (while grp
      (setq item (np:chainpick k))
      (cond
        ((null item)
         (setq grp nil)
         (if (null heads) (setq loop nil)))
        ((= (car item) "HEAD")
         (setq en (cadr item) ed (entget en))
         (if (member en (mapcar 'cadddr heads))
           (princ "\nDau phun nay da chon.")
           (progn
             (setq p (trans (cdr (assoc 10 ed)) en 0))
             (setq heads (append heads (list (list (car p) (cadr p) (caddr p) en))))
             (vl-catch-all-apply 'redraw (list en 3))
             (setq k (1+ k)))))
        ((= (car item) "PIPE")
         (if heads
           (setq pipe (cadr item) grp nil)
           (princ "\nHay chon it nhat 1 dau phun truoc khi chon ong.")))
        (T (princ "\nDoi tuong khong phai block dau phun / ong."))))
    (if heads
      (progn
        (np:chaindraw heads pipe)
        (foreach h heads (vl-catch-all-apply 'redraw (list (cadddr h) 4)))))
    (if (and heads (null pipe)) (setq loop nil)))
  (rb:uend)
  (princ)
)

(defun c:PCNOIDAU () (np:defaults) (np:chain) (princ))


;; Lay vi tri dau phun tu danh sach block roi ve ong
(defun np:run ( / hd en ed p)
  (setq hd nil *np:hden* nil *pc:cnt* 0 *pc:nfix* 0 *pc:nbad* 0 *pc:nclip* 0)
  (foreach en *np:hd*
    (setq ed (vl-catch-all-apply 'entget (list en)))
    (if (and ed (not (vl-catch-all-error-p ed)))
      (progn
        (setq p (trans (cdr (assoc 10 ed)) en 0))
        (if (pc:ok p)
          (progn
            (setq hd (cons (list (car p) (cadr p) (caddr p)) hd))
            (setq *np:hden* (cons (list (car p) (cadr p) en) *np:hden*))))
      )
    )
  )
  (setq hd (reverse hd))
  (if (and *np:ml* (null *np:main*) hd)
    (progn
      (setq *np:main* (np:mainsauto hd))
      (princ (strcat "\nTu dong chon " (itoa (length *np:main*)) " ong chinh tren " (itoa (length *np:ml*)) " layer: " (np:mldesc)))))
  (if *np:main*
    (np:draw hd)
    (princ "\nKhong tim thay ong chinh."))
  (pc:report)
)


;; Thay phan tu thu k cua danh sach bang v
(defun np:nthset (lst k v / out i e)
  (setq i 0 out nil)
  (foreach e lst
    (setq out (cons (if (= i k) v e) out) i (1+ i)))
  (reverse out)
)


;; Sinh cac bo so dau phun (moi ong chinh trong khoang lo..hi) co tong = n
(defun np:cgen (lo hi i k n / res c cs)
  (cond
    ((= i (1- k))
     (if (and (>= n (nth i lo)) (<= n (nth i hi))) (list (list n)) nil))
    (T
     (setq res nil c (nth i lo))
     (while (<= c (nth i hi))
       (if (>= n c)
         (foreach cs (np:cgen lo hi (1+ i) k (- n c))
           (setq res (cons (cons c cs) res))))
       (setq c (1+ c)))
     res)
  )
)


;; Chia 1 hang dau phun cho cac ong chinh theo SO NHANH:
;;  - ong chinh o 2 dau hang: 1 nhanh (1 phia)
;;  - ong chinh o GIUA: che ra 2 phia = 2 nhanh
;; => ong chinh o GIUA luon UU TIEN 2 nhanh DEU CHIEU DAI 2 ben:
;;    chieu dai nhanh trai = chieu dai nhanh phai (do tu truc ong chinh den
;;    dau phun xa nhat moi ben). Neu co dau phun nam ngay tren truc ong thi
;;    so dau phun co the le (doi xung qua truc); neu khong thi chan.
;; Thu tu uu tien khi chon cach chia:
;;   (1) tong lech chieu dai 2 nhanh cua cac ong GIUA la nho nhat
;;   (2) sat muc chia deu so dau phun giua cac ong chinh
;;   (3) tong khoang cach tu dau phun toi ong ngan nhat
;; srt   : ((t . dau-phun) ...) tang dan theo t
;; cands : ((tx . chi-so-ong) ...) tang dan theo tx
;; ctol  : dung sai chieu dai coi la "bang nhau"
;; Tra ve ((chi-so-ong ds-dau-phun tx) ...)  (tx = vi tri giao ong chinh tren truc hang)
(defun np:balance (srt cands ctol / n k j w wsum ideal lo hi opts counts dev imb
                                    cost pos c tj tf tl tt i wd mid ev best dmin lim
                                    cand out hs base r)
  (setq n (length srt) k (length cands))
  (if (= k 1)
    (list (list (cdr (car cands)) (mapcar 'cdr srt) (car (car cands))))
    (progn
      (setq wsum (+ (* 2.0 (max 0 (- k 2))) (min k 2)))
      ;; cua so tim kiem rong hon khi it ong chinh (de uu tien can bang chieu dai)
      (setq wd (if (<= k 5) 2 1))
      (setq lo nil hi nil j 0)
      (repeat k
        (setq w (if (and (> j 0) (< j (1- k))) 2.0 1.0))
        (setq ideal (/ (* n w) wsum))
        (setq lo (append lo (list (max 0 (- (fix ideal) wd))))
              hi (append hi (list (+ (fix ideal) 2))))
        (setq j (1+ j)))
      (setq opts (np:cgen lo hi 0 k n))
      ;; du phong: chia deu theo so ong
      (if (null opts)
        (progn
          (setq base (/ n k) r (rem n k) counts nil j 0)
          (repeat k
            (setq counts (cons (+ base (if (< j r) 1 0)) counts) j (1+ j)))
          (setq opts (list (reverse counts)))
        )
      )
      (setq ev nil)
      (foreach counts opts
        (setq dev 0.0 imb 0.0 cost 0.0 pos 0 j 0)
        (foreach c counts
          (setq mid (and (> j 0) (< j (1- k))))
          (setq w (if mid 2.0 1.0))
          (setq ideal (/ (* n w) wsum))
          (setq dev (+ dev (/ (* (- c ideal) (- c ideal)) w)))
          (setq tj (car (nth j cands)))
          (if (> c 0)
            (progn
              (setq tf (car (nth pos srt))
                    tl (car (nth (+ pos c -1) srt)))
              ;; lech chieu dai nhanh trai / nhanh phai cua ong GIUA
              (if mid
                (setq imb (+ imb (abs (- (max 0.0 (- tj tf))
                                         (max 0.0 (- tl tj)))))))
              (setq i 0)
              (repeat c
                (setq tt (car (nth (+ pos i) srt)))
                (setq cost (+ cost (abs (- tt tj))) i (1+ i)))
            )
            ;; ong giua khong co dau phun nao: phat nang
            (if mid (setq imb (+ imb (* 20.0 ctol))))
          )
          (setq pos (+ pos c) j (1+ j)))
        (setq ev (cons (list counts dev imb cost) ev))
      )
      ;; loai cac cach chia qua lech muc deu (chi de chan cuc doan)
      (setq dmin (apply 'min (mapcar 'cadr ev)) lim (+ dmin 3.0) best nil)
      (foreach cand ev
        (if (<= (nth 1 cand) lim)
          (if (or (null best)
                  ;; (1) can bang chieu dai 2 nhanh ong giua
                  (< (nth 2 cand) (- (nth 2 best) ctol))
                  (and (<= (abs (- (nth 2 cand) (nth 2 best))) ctol)
                       (or
                         ;; (2) sat muc chia deu
                         (< (nth 1 cand) (- (nth 1 best) 1e-9))
                         ;; (3) ong ngan nhat
                         (and (< (abs (- (nth 1 cand) (nth 1 best))) 1e-9)
                              (< (nth 3 cand) (nth 3 best))))))
            (setq best cand))))
      (setq out nil pos 0 j 0)
      (foreach c (car best)
        (setq hs nil)
        (repeat c
          (setq hs (cons (cdr (nth pos srt)) hs) pos (1+ pos)))
        (if hs (setq out (cons (list (cdr (nth j cands)) (reverse hs) (car (nth j cands))) out)))
        (setq j (1+ j)))
      (reverse out)
    )
  )
)


;; So sanh 2 chu ky hang: cung ong, cung so dau phun, vi tri lech <= tol
(defun np:sigeq (a b tol / ok)
  (if (/= (length a) (length b))
    nil
    (progn
      (setq ok T)
      (mapcar '(lambda (x y)
                 (if (and ok (= (car x) (car y)) (= (length x) (length y)))
                   (mapcar '(lambda (p q) (if (> (abs (- p q)) tol) (setq ok nil)))
                           (cdr x) (cdr y))
                   (setq ok nil)))
              a b)
      ok
    )
  )
)


;; Tim ename dau phun gan diem pt = (x y) nhat (trong *np:hden*), cach <= 0.3*sp
(defun np:enat (pt sp / best bd c d)
  (setq bd (* 0.3 sp))
  (foreach c *np:hden*
    (setq d (distance pt (list (car c) (cadr c))))
    (if (< d bd) (setq bd d best (caddr c))))
  best
)


;; Tao BLOCK tu cac doan ong cua nhanh mau + cac DAU PHUN tren nhanh do
;;   ents = ename cac doan ong nhanh mau   sps = ename dau phun nhanh mau
;;   dels = ename dau phun cua cac hang se duoc rai lai (bi xoa de khoi trung)
;; Diem goc (tam) cua block = DAU DOAN ONG DAU TIEN cua nhanh (diem noi ong chinh), chen tai cho cu va tai cac
;; vi tri tinh tien cua cac hang con lai.
(defun np:mkblock (ents offs sps dels base / nm i e ss o oos ocm)
  (setq i 1)
  (while (tblsearch "BLOCK" (setq nm (strcat "NHANH_MAU_" (itoa i))))
    (setq i (1+ i)))
  (foreach e dels (if (entget e) (entdel e)))
  (setq ss (ssadd))
  (foreach e (append ents sps) (ssadd e ss))
  (setq oos (getvar "OSMODE") ocm (getvar "CMDECHO"))
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)
  (command "_.-block" nm (trans base 0 1) ss "")
  (setvar "OSMODE" oos)
  (setvar "CMDECHO" ocm)
  (if (tblsearch "BLOCK" nm)
    (progn
      (entmake (list '(0 . "INSERT") (cons 2 nm) (list 10 (car base) (cadr base) (caddr base))))
      (foreach o offs
        (entmake (list '(0 . "INSERT") (cons 2 nm)
                       (list 10 (+ (car base) (car o)) (+ (cadr base) (cadr o)) (caddr base)))))
      (princ (strcat "\nDa tao block " nm " (ong + "
                     (itoa (length sps)) " dau phun) tu nhanh dau va rai lai "
                     (itoa (length offs)) " nhanh."))
    )
    (princ "\nKhong tao duoc block nhanh mau.")
  )
)


;; Ve ong noi tu danh sach vi tri dau phun hd = ((x y z) ...) toi cac ong
;; chinh *np:main* (danh sach ename).
;; - Dau phun gom thanh hang (nhanh) vuong goc ong chinh
;; - Moi hang duoc chia deu theo SO NHANH cho cac ong chinh cat hang do
;;   (ong chinh o giua che 2 phia = 2 nhanh)
;; - Cac nhanh doc lap, khong co ong noi giua cac nhanh
;; (dung chung bien undo cua ham goi)
(defun np:draw (hd / n st th nnmed ptol mps cums buckets i l mp ch md bd pv keys hk
                     sp sps u v lens bestlen bi ukeys kk grp p0 srt cands k r dd tx
                     bdd lo hi cp a rows sig bal tabs fbk pp m mbest tmpl offs r2 el ee pt bpt txs usedm hs2 bestlen2 rr roomsby)
  (setq n (length hd))
  (if (< n 2)
    (princ "\nKhong du dau phun hop le.")
    (progn
      (setq *rb:step* "ve ong noi > nhan dien luoi")
      (setq st (np:nn hd))
      (if (null st)
        (princ "\nCac dau phun trung nhau, khong the nhom hang.")
        (progn
          (setq th (car st) nnmed (cdr st) ptol (* 0.005 nnmed))
          (setq mps  (mapcar 'np:mainpts *np:main*)
                cums (mapcar 'np:cum mps))

          ;; huong nhanh: theo ong chinh DAI NHAT
          (setq bi 0 i 0 bestlen -1.0)
          (foreach l (mapcar 'last cums)
            (if (> l bestlen) (setq bestlen l bi i))
            (setq i (1+ i)))
          (setq mp (rb:nth bi mps))
          ;; phuong ong chinh = doan thang DAI NHAT cua polyline (ong chinh la polyline
          ;; gap khuc thi khong dung dau-cuoi)
          (setq ch nil bestlen2 -1.0 k 0)
          (while (< k (1- (length mp)))
            (setq l (distance (list (car (nth k mp)) (cadr (nth k mp)))
                              (list (car (nth (1+ k) mp)) (cadr (nth (1+ k) mp)))))
            (if (> l bestlen2)
              (setq bestlen2 l ch (np:sub (nth (1+ k) mp) (nth k mp))))
            (setq k (1+ k)))
          (if (or (null ch) (< (distance '(0.0 0.0) ch) ptol))
            (setq ch (np:sub (cadr mp) (car mp))))
          (setq md (np:unit2 ch))
          (cond
            ((= *np:dir* "Ngang")
             (setq bd (np:unit2 (trans '(1.0 0.0 0.0) 1 0 T))))
            ((= *np:dir* "Doc")
             (setq bd (np:unit2 (trans '(0.0 1.0 0.0) 1 0 T))))
            ;; che do cum: vuong goc chinh xac voi ong chinh (bam truc UCS neu lech < 5 do)
            ((np:cluon)
             (setq u (list (- (cadr md)) (car md)) bd u)
             (foreach v (list (np:unit2 (trans '(1.0 0.0 0.0) 1 0 T))
                              (np:unit2 (trans '(0.0 1.0 0.0) 1 0 T)))
               (if (> (abs (rb:dot u v)) 0.9962) (setq bd v))))
            (T
             (setq u (list (cos th) (sin th))
                   v (list (- (sin th)) (cos th)))
             (setq bd (if (<= (abs (rb:dot u md)) (abs (rb:dot v md))) u v))
            )
          )

          (setq *rb:step* "ve ong noi > nha cong cong / tuong phong")
          ;; NHA CONG CONG: dau phun trong moi phong (TUONG PHONG) -> 1 nhanh rieng, tach khoi cac hang
          (setq *np:rpolys* nil *np:myrooms* nil roomsby nil *np:zz* (nth 2 (car hd)))
          (if (not (np:cluon))
            (progn
              (setq rr (np:rooms hd mps cums bd nnmed ptol))
              (setq hd (car rr) roomsby (cadr rr) *np:rpolys* (caddr rr))
              (if roomsby
                (princ (strcat "\nNha cong cong: " (itoa (apply '+ (mapcar 'length roomsby)))
                               " nhanh rieng (moi phong 1 nhanh; dau phun ngoai phong noi rieng vao ong chinh gan nhat).")))))

          (setq *rb:step* "ve ong noi > gom hang")
          ;; gom dau phun thanh hang
          (setq pv (list (- (cadr bd)) (car bd)))
          (setq keys (np:cluster
                       (mapcar '(lambda (h) (rb:dot (list (car h) (cadr h)) pv)) hd)
                       (* 0.25 nnmed)))
          (setq hk (mapcar '(lambda (h k) (list (car h) (cadr h) (caddr h) k)) hd keys))
          (setq ukeys nil)
          (foreach kk keys
            (if (not (member kk ukeys)) (setq ukeys (cons kk ukeys))))
          (setq ukeys (reverse ukeys))

          (setq *rb:step* "ve ong noi > chia hang cho ong chinh")
          ;; chia deu tung hang cho cac ong chinh
          (setq buckets (mapcar '(lambda (x) nil) mps) rows nil)
          (foreach kk (if (np:cluon) nil ukeys)
            (setq grp (vl-remove-if-not '(lambda (h) (= (nth 3 h) kk)) hk))
            (setq p0 (list (car (car grp)) (cadr (car grp))))
            (setq srt (np:sortkey
                        (mapcar '(lambda (h)
                                   (cons (rb:dot (np:sub (list (car h) (cadr h)) p0) bd) h))
                                grp)
                        'car))
            (setq lo (car (car srt)) hi (car (last srt)))

            ;; cac ong chinh cat truc nhanh gan hang nay
            (setq cands nil i 0)
            (foreach mp mps
              ;; MOI diem giao cua truc hang voi polyline ong chinh la 1 diem noi rieng
              ;; (ong chinh ve bang polyline gap khuc cat 1 hang o nhieu cho)
              (setq txs nil k 0)
              (while (< k (1- (length mp)))
                (setq r (np:isect p0 bd (nth k mp) (nth (1+ k) mp)))
                (if (and r (>= (cdr r) -1e-6) (<= (cdr r) (+ 1.0 1e-6)))
                  (progn
                    (setq dd (cond ((< (car r) lo) (- lo (car r)))
                                   ((> (car r) hi) (- (car r) hi))
                                   (T 0.0)))
                    (if (and (<= dd (* 2.0 nnmed))
                             (not (vl-some
                                    '(lambda (x) (< (abs (- x (car r))) (* 0.01 nnmed)))
                                    txs)))
                      (setq txs (cons (car r) txs)))
                  )
                )
                (setq k (1+ k))
              )
              (foreach tx txs (setq cands (cons (cons tx i) cands)))
              (setq i (1+ i))
            )
            ;; khong ong nao cat: lay ong gan nhat
            (setq fbk (null cands))
            (if (null cands)
              (progn
                (setq bdd 1e99 i 0 bi 0)
                (foreach mp mps
                  (setq cp (np:closest p0 mp (rb:nth i cums)))
                  (if (< (nth 2 cp) bdd) (setq bdd (nth 2 cp) bi i))
                  (setq i (1+ i)))
                (setq cands (list (cons 0.0 bi)))
              )
            )
            (setq cands (np:sortkey cands 'car))
            (setq bal (np:balance srt cands (* 0.05 nnmed)) sig nil)
            (setq usedm nil)
            (foreach a bal
              (setq hs2 (cadr a))
              ;; cung 1 ong chinh noi o nhieu diem giao khac nhau tren 1 hang:
              ;; moi khoi la 1 nhanh rieng (khoa hang le them 0.001*n)
              (if (member (car a) usedm)
                (setq hs2 (mapcar
                            '(lambda (h)
                               (list (car h) (cadr h) (caddr h)
                                     (+ kk (* 0.001
                                              (1+ (length (vl-remove-if-not
                                                            '(lambda (u) (= u (car a)))
                                                            usedm)))))))
                            hs2)))
              (setq usedm (cons (car a) usedm))
              (setq buckets
                (np:nthset buckets (car a)
                           (append (nth (car a) buckets) hs2)))
              ;; chu ky cua hang: (ong tabs t1 t2 ...) de so sanh cac hang
              (setq tabs (+ (rb:dot p0 bd) (caddr a)))
              (setq sig (cons (cons (car a)
                                    (cons tabs
                                          (mapcar '(lambda (h)
                                                     (rb:dot (list (car h) (cadr h)) bd))
                                                  (cadr a))))
                              sig)))
            (setq sig (vl-sort sig '(lambda (x y)
                                      (or (< (car x) (car y))
                                          (and (= (car x) (car y))
                                               (< (cadr x) (cadr y)))))))
            (setq pp (/ (apply '+ (mapcar '(lambda (h)
                                             (rb:dot (list (car h) (cadr h)) pv))
                                          grp))
                        (float (length grp))))
            (setq rows (cons (list kk pp sig fbk (mapcar '(lambda (h) (list (car h) (cadr h))) grp)) rows))
          )

          (setq *rb:step* "ve ong noi > che do cum / tinh nhanh")
          ;; CHE DO CUM: tat ca dau phun -> 1 cum, gan cho ong chinh gan tam cum nhat
          (if (np:cluon)
            (progn
              (setq p0 (list (/ (apply '+ (mapcar 'car hd)) n)
                             (/ (apply '+ (mapcar 'cadr hd)) n)))
              (setq bdd 1e99 i 0 bi 0)
              (foreach mp mps
                (setq cp (np:closest p0 mp (rb:nth i cums)))
                (if (< (nth 2 cp) bdd) (setq bdd (nth 2 cp) bi i))
                (setq i (1+ i)))
              (setq buckets (np:nthset buckets bi hk))
            )
          )

          ;; NHANH DAU -> BLOCK -> rai lai cac nhanh giong nhanh dau
          (setq *np:fk* nil *np:sk* nil *np:fdata* nil offs nil)
          (if (and (= *np:blkmode* "1") rows)
            (progn
              (setq rows (np:sortkey (vl-remove-if '(lambda (r) (nth 3 r)) rows) 'cadr))
              (setq tmpl nil mbest 0 i 0)
              (foreach r rows
                (setq m 0)
                (foreach r2 rows
                  (if (and (/= (car r) (car r2))
                           (np:sigeq (nth 2 r) (nth 2 r2) (* 2.0 ptol)))
                    (setq m (1+ m))))
                (cond
                  ((and (= i 0) (> m 0)) (setq tmpl r mbest 999999))
                  ((> m mbest) (setq tmpl r mbest m)))
                (setq i (1+ i)))
              (if tmpl
                (progn
                  (foreach r rows
                    (if (and (/= (car r) (car tmpl))
                             (np:sigeq (nth 2 tmpl) (nth 2 r) (* 2.0 ptol)))
                      (setq *np:sk* (cons (car r) *np:sk*)
                            offs (cons (list (* (car pv) (- (cadr r) (cadr tmpl)))
                                             (* (cadr pv) (- (cadr r) (cadr tmpl))))
                                       offs))))
                  (setq *np:fk* (car tmpl) *np:fsp* nil *np:dsp* nil)
                  ;; tam block = diem dau nhanh = dau phun dau tien cua hang (theo huong nhanh)
                  (setq bpt nil)
                  (foreach pt (nth 4 tmpl)
                    (if (or (null bpt) (< (rb:dot pt bd) (rb:dot bpt bd))) (setq bpt pt)))
                  ;; dau phun cua nhanh mau -> vao block; dau phun cac hang rai lai -> xoa
                  (foreach pt (nth 4 tmpl)
                    (if (setq ee (np:enat pt nnmed)) (setq *np:fsp* (cons ee *np:fsp*))))
                  (foreach r rows
                    (if (member (car r) *np:sk*)
                      (foreach pt (nth 4 r)
                        (if (setq ee (np:enat pt nnmed)) (setq *np:dsp* (cons ee *np:dsp*))))))
                )
              )
            )
          )

          ;; dau cap nuoc cho tung ong chinh (neu ve ca ong chinh)
          (setq sps nil i 0)
          (foreach mp mps
            (setq sp nil)
            (if (and (= *np:mainp* "1") (or (rb:nth i buckets) (rb:nth i roomsby)))
              (progn
                (redraw (rb:nth i *np:main*) 3)
                (setq sp (getpoint (strcat "\nChon dau cap nuoc cho ong chinh " (itoa (1+ i))
                                           "/" (itoa (length mps))
                                           " (bam gan 1 dau cua ong): ")))
                (redraw (rb:nth i *np:main*) 4)
                (if sp (setq sp (trans sp 1 0) sp (list (car sp) (cadr sp))))
              )
            )
            (setq sps (append sps (list sp)) i (1+ i))
          )

          (rb:ubegin)
          (setq undo T)
          (setq i 0)
          (foreach mp mps
            (setq hk (rb:nth i buckets))
            (if (or hk (rb:nth i roomsby))
              (progn
                (princ (strcat "\n== Ong chinh " (itoa (1+ i)) "/" (itoa (length mps))
                               ": " (itoa (+ (length hk)
                                             (apply '+ (cons 0 (mapcar '(lambda (r)
                                                                          (apply '+ (cons 0 (mapcar '(lambda (c) (length (cdr c))) (nth 8 r)))))
                                                                       (rb:nth i roomsby))))))
                               " dau phun =="))
                (setq sp (rb:nth i sps))
                (setq *np:myrooms* (rb:nth i roomsby))
                (setq *rb:step* "ve ong noi > ve nhanh ong (np:pipes)")
                (np:pipes hk mp bd (and (= *np:mainp* "1") sp) sp ptol)
              )
            )
            (setq i (1+ i))
          )
          (setq *rb:step* "ve ong noi > nhanh mau -> block")
          (if (and *np:fk* *np:fdata* offs) (np:mkblock (reverse *np:fdata*) offs *np:fsp* *np:dsp*
                                                        (cdr (assoc 10 (entget (last *np:fdata*))))))
          (setq *np:fk* nil *np:sk* nil *np:fdata* nil *np:fsp* nil *np:dsp* nil *np:hden* nil)
          (setq *np:rpolys* nil *np:myrooms* nil)
          (rb:uend)
          (setq undo nil)
        )
      )
    )
  )
)


;; ---------------- lenh chinh ----------------


;; Diem vao chung. what: "RAI" = chi rai dau phun | "ONG" = chi ve ong noi | "ALL" = rai + noi ong
(defun rbp:go (what / r)
  ;; Chuyen giao dien rai dau phun/noi ong sang DLL (PCLPAR).
  (setq r (vl-catch-all-apply '(lambda () (command "PCLPAR"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien PCCC. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)


;; ---------------- lenh PCCC : bang chon he thong chua chay ----------------
(defun c:PCCC ( / r)
  ;; Giao dien PCCC duoc cung cap boi DLL (PCLPAR); khong tao hop thoai DCL tai day.
  ;; Giu lenh PCCC cu de tuong thich voi menu/ma LISP dang goi lenh nay.
  (setq r (vl-catch-all-apply '(lambda () (command "PCLPAR"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien PCCC. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)


;; ---------------- DOI LOAI DAU PHUN (huong len <-> huong xuong) ----------------
;; from = "UP": doi cac block BlkUp trong vung thanh BlkDn; from = "DN": nguoc lai.
;; Chi doi ten block tham chieu (entmod nhom 2): giu nguyen vi tri, goc xoay, ti le, layer.
;; Vung = *rb:win* / *pc:bnd* neu da chon, khong thi toan ban ve.
;; Dau phun LONG trong block khac (vd NHANH_MAU_n): doi ngay trong DINH NGHIA khoi do (tat ca ban sao cua khoi cung doi).
;; Co vung chon: chi xet khoi co it nhat 1 ban sao trong vung (va cac khoi con long ben trong).

;; Ten (hoa) cac INSERT truc tiep trong dinh nghia block bname
(defun spk:kids (bname / bd e r)
  (if (setq bd (tblsearch "BLOCK" bname))
    (progn
      (setq e (cdr (assoc -2 bd)))
      (while e
        (if (= (cdr (assoc 0 (entget e))) "INSERT")
          (setq r (cons (strcase (rb:blkname e)) r)))
        (setq e (entnext e)))))
  r
)


;; Bao dong: names + moi khoi con long ben trong (de quy)
(defun spk:closure (names / seen todo b k)
  (setq todo names)
  (while todo
    (setq b (car todo) todo (cdr todo))
    (if (not (member b seen))
      (progn
        (setq seen (cons b seen))
        (foreach k (spk:kids b)
          (if (not (member k seen)) (setq todo (cons k todo)))))))
  seen
)


;; Doi trong dinh nghia cac khoi. Tra ve (so khoi da doi . so dau phun da doi . so khoi dung chung voi ban sao NGOAI vung)
(defun spk:swapdefs (nf nt / ss i e p inn outn allow outc d nm flg bd en ed ndef nins cnt shared)
  (setq ndef 0 nins 0 shared 0)
  (if (or *rb:win* *pc:bnd*)
    (progn
      ;; co vung chon: khoi can xet = bao dong cua cac block tren cung nam TRONG vung
      (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq e (ssname ss i) i (1+ i))
            (setq p (trans (cdr (assoc 10 (entget e))) e 0))
            (if (and (or (null *rb:win*)
                         (and (<= (nth 0 *rb:win*) (car p) (nth 2 *rb:win*))
                              (<= (nth 1 *rb:win*) (cadr p) (nth 3 *rb:win*))))
                     (pc:in p))
              (setq inn (cons (strcase (rb:blkname e)) inn))
              (setq outn (cons (strcase (rb:blkname e)) outn))))))
      (setq allow (spk:closure inn)
            outc (spk:closure outn)))
    (progn
      ;; khong co vung: moi dinh nghia block (bo qua *, xref)
      (setq d (tblnext "BLOCK" T))
      (while d
        (setq nm (cdr (assoc 2 d)) flg (cdr (assoc 70 d)))
        (if (and (/= (substr nm 1 1) "*") (zerop (logand 28 flg)))
          (setq allow (cons (strcase nm) allow)))
        (setq d (tblnext "BLOCK")))))
  (foreach nm allow
    (if (and (/= (substr nm 1 1) "*")
             (setq bd (tblsearch "BLOCK" nm))
             (zerop (logand 28 (cdr (assoc 70 bd)))))
      (progn
        (setq en (cdr (assoc -2 bd)) cnt 0)
        (while en
          (setq ed (entget en))
          (if (and (= (cdr (assoc 0 ed)) "INSERT")
                   (= (strcase (rb:blkname en)) (strcase nf)))
            (if (entmod (subst (cons 2 nt) (assoc 2 ed) ed))
              (progn (entupd en) (setq cnt (1+ cnt)))))
          (setq en (entnext en)))
        (if (> cnt 0)
          (progn
            (setq ndef (1+ ndef) nins (+ nins cnt))
            (if (member nm outc) (setq shared (1+ shared))))))))
  (if (> nins 0)
    (vl-catch-all-apply '(lambda () (vla-regen (vla-get-activedocument (vlax-get-acad-object)) 1))))
  (cons ndef (cons nins shared))
)


(defun spk:swap (from / to nf nt ss i e ed p n r nd)
  (setq to (if (= from "UP") "DN" "UP")
        nf (rb:spkname from)
        nt (rb:spkname to)
        n 0
        nd '(0 0 . 0))
  (cond
    ((null nf)
     (princ (strcat "\nChua khai bao block dau phun " (if (= from "UP") "HUONG LEN" "HUONG XUONG") " (PCKHAIBAO).")))
    ((null nt)
     (princ (strcat "\nChua khai bao block dau phun " (if (= to "UP") "HUONG LEN" "HUONG XUONG") " (PCKHAIBAO).")))
    ((not (xlib:need nt))
     (princ (strcat "\nBlock " nt ": " (xlib:why) " - hay chen 1 block mau (hoac bo sung vao thu vien) roi chay lai.")))
    (T
     (setq r (vl-catch-all-apply
               '(lambda ()
                  (rb:ubegin)
                  ;; 1) dau phun nam truc tiep tren ban ve
                  (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
                    (progn
                      (setq i 0)
                      (repeat (sslength ss)
                        (setq e (ssname ss i) i (1+ i))
                        (if (= (strcase (rb:blkname e)) (strcase nf))
                          (progn
                            (setq ed (entget e)
                                  p (trans (cdr (assoc 10 ed)) e 0))
                            (if (and (or (null *rb:win*)
                                         (and (<= (nth 0 *rb:win*) (car p) (nth 2 *rb:win*))
                                              (<= (nth 1 *rb:win*) (cadr p) (nth 3 *rb:win*))))
                                     (pc:in p))
                              (if (entmod (subst (cons 2 nt) (assoc 2 ed) ed))
                                (progn (entupd e) (setq n (1+ n))))))))))
                  ;; 2) dau phun long trong block khac
                  (setq nd (spk:swapdefs nf nt))
                  (rb:uend))))
     (if (vl-catch-all-error-p r)
       (progn
         (rb:uend)
         (princ (strcat "\nDoi loai dau phun gap loi: " (vl-catch-all-error-message r))))
       (progn
         (princ (strcat "\nDa doi " (itoa (+ n (cadr nd))) " dau phun "
                        (if (= from "UP") "HUONG LEN -> HUONG XUONG" "HUONG XUONG -> HUONG LEN")
                        " (" nf " -> " nt "): " (itoa n) " tren ban ve, "
                        (itoa (cadr nd)) " long trong " (itoa (car nd)) " khoi."))
         (if (> (cddr nd) 0)
           (princ (strcat "\nLuu y: " (itoa (cddr nd)) " khoi con dung chung voi ban sao NGOAI vung chon nen cac ban sao do cung bi doi.")))
         (if (= (+ n (cadr nd)) 0)
           (princ "\nKhong co dau phun nao thuoc loai nay trong vung chon."))))))
  (princ)
)


(defun c:PCSPKSWAP ( / k)
  (initget "Xuong Len")
  (setq k (getkword "\nDoi dau phun [thanh huong Xuong/thanh huong Len] <Xuong>: "))
  (spk:swap (if (= k "Len") "DN" "UP"))
  (princ)
)


(rb:modreg "CC")

;;;@@@ END MODULE PCCC @@@

;;;@@@ BEGIN MODULE PCBC @@@


(setq *pc:loading* "PCBC")

;;; ============================================================
;;; PCBC.lsp - VE HE THONG BAO CHAY (lenh PCBC)
;;;   1. Dau bao khoi (mai phang / mai doc)  2. Dau bao tia chieu (beam)  3. Dau bao nhiet (mai phang / mai doc)
;;;   4. Chuong, den, nut an gan cua  5. Day noi dau bao + nut an. Lenh phu: RAIBEAM, RAIBEAMTEST
;;;   6. VE NHANH: chon loai dau bao + chuong den nut an + day, quet khu vuc 1 lan, ve lien tiep ca 3 buoc.
;;;   Day noi (muc 5) co them: HOP KY THUAT (canh tuong chon, rai deu theo so kenh) + day keo dai 5 m + block GHI CHU
;;;   (att m2 + vung bao chay, danh so tiep) + DIEN TRO CUOI KENH tai dau bao cuoi cung. Khai bao o PCKHAIBAO muc 3.
;;;   Truoc khi chay: kiem tra khai bao tung chuc nang (rb:need). Dim: dung PCDIM.
;;;   Phu thuoc: PC_Core.lsp, PCKHAIBAO.lsp, PC_Rai.lsp
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----

(rb:req "CORE")

(rb:req "KHAIBAO")

(rb:req "RAI")


;; ============================================================
;; NHAN DIEN POLYLINE CUA LAYER DA KHAI BAO NGAY CA KHI NAM TRONG BLOCK (tien to pc:)
;;  - Quet cac INSERT (de quy block long block), lay LWPOLYLINE/POLYLINE tren layer khai bao
;;    (ke ca doi tuong layer 0 trong block ma INSERT nam tren layer khai bao), doi sang toa do ban ve
;;  - Tao ban sao tam (layer khai bao, co xdata PC_NEST) de moi chuc nang hien co (tuong, cua, mai...)
;;    dung nhu polyline thuong; ban sao tu xoa khi ket thuc lenh (hoac sau ~20 giay)
;;  - Bao boc rb:layerpolys va bm:layerpolys, khong can sua cac chuc nang khac
;; ============================================================
(setq *pc:nestdone* nil *pc:nesttime* nil *pc:memo* nil *pc:nestwin* nil)


(defun pc:nestclean ( / ss i en)
  (if (setq ss (ssget "X" '((-3 ("PC_NEST")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (vl-catch-all-error-p (vl-catch-all-apply 'entdel (list en)))
          (vl-catch-all-apply 'vla-delete (list (vlax-ename->vla-object en)))))))
  (setq *pc:nestdone* nil *pc:nesttime* nil *pc:memo* nil *pc:gapdone* nil *pc:gapdrop* nil)
  T
)


(defun pc:nestgc ()
  (if (and *pc:nesttime* (> (- (getvar "DATE") *pc:nesttime*) (/ 20.0 86400.0)))
    (pc:nestclean))
)


;; poly = (layer closed pts bulges), pts = list (x y z) he toa do cua khong gian chua no
(defun pc:polyof (en ed / typ el nrm pts bl g e2 ed2 fl)
  (setq typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LWPOLYLINE")
     (setq el  (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
           nrm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
     (foreach g ed
       (cond
         ((= (car g) 10)
          (setq pts (cons (trans (list (cadr g) (caddr g) el) nrm 0) pts)
                bl  (cons 0.0 bl)))
         ((and (= (car g) 42) bl)
          (setq bl (cons (cdr g) (cdr bl))))))
     (if (> (length pts) 1)
       (list (cdr (assoc 8 ed)) (= 1 (logand 1 (cdr (assoc 70 ed)))) (reverse pts) (reverse bl))))
    ((= typ "POLYLINE")
     (setq fl  (cdr (assoc 70 ed))
           nrm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
           e2  (entnext en))
     (while (and e2 (= (cdr (assoc 0 (setq ed2 (entget e2)))) "VERTEX"))
       (if (zerop (logand 16 (cdr (assoc 70 ed2))))
         (setq pts (cons (if (zerop (logand 8 fl))
                           (trans (cdr (assoc 10 ed2)) nrm 0)
                           (cdr (assoc 10 ed2)))
                         pts)
               bl  (cons (if (assoc 42 ed2) (cdr (assoc 42 ed2)) 0.0) bl)))
       (setq e2 (entnext e2)))
     (if (> (length pts) 1)
       (list (cdr (assoc 8 ed)) (= 1 (logand 1 fl)) (reverse pts) (reverse bl))))
  )
)


;; So khop ten layer khai bao: trung ten, hoac layer cua xref/block bind (XREF|TEN, XREF$0$TEN)
(defun pc:laymatch (nm lu / u n k)
  (setq u (strcase nm) n (strlen lu) k (strlen u))
  (or (= u lu)
      (and (> k n) (= (substr u (1+ (- k n))) lu)
           (member (substr u (- k n) 1) '("|" "$"))))
)


;; Danh sach spec cua 1 INSERT; MINSERT (mang hang x cot) duoc khai trien thanh nhieu spec
(defun pc:specs (ed / sp nc nr dc dr rot i j out ox oy ins)
  (setq sp  (pc:inspec ed)
        nc  (if (assoc 70 ed) (cdr (assoc 70 ed)) 1)
        nr  (if (assoc 71 ed) (cdr (assoc 71 ed)) 1)
        dc  (if (assoc 44 ed) (cdr (assoc 44 ed)) 0.0)
        dr  (if (assoc 45 ed) (cdr (assoc 45 ed)) 0.0)
        rot (nth 1 sp) ins (nth 0 sp))
  (if (and (<= nc 1) (<= nr 1))
    (list sp)
    (progn
      (setq j 0)
      (while (< j nr)
        (setq i 0)
        (while (< i nc)
          (setq ox (- (* i dc (cos rot)) (* j dr (sin rot)))
                oy (+ (* i dc (sin rot)) (* j dr (cos rot)))
                out (cons (list (list (+ (car ins) ox) (+ (cadr ins) oy) (if (caddr ins) (caddr ins) 0.0))
                                (nth 1 sp) (nth 2 sp) (nth 3 sp) (nth 4 sp) (nth 5 sp) (nth 6 sp))
                          out)
                i (1+ i)))
        (setq j (1+ j)))
      (reverse out)))
)


;; spec = (ins rot sx sy sz base layer_insert) cua 1 INSERT
(defun pc:inspec (ed / nm rec base nrm)
  (setq nm   (cdr (assoc 2 ed))
        rec  (tblobjname "BLOCK" nm)
        base (if rec (cdr (assoc 10 (entget rec))) '(0.0 0.0 0.0))
        nrm  (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
  (list (trans (cdr (assoc 10 ed)) nrm 0)
        (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)
        (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)
        (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)
        (if (assoc 43 ed) (cdr (assoc 43 ed)) 1.0)
        base
        (cdr (assoc 8 ed)))
)


(defun pc:xfpt (p spec / ins b x y z c s)
  (setq ins (nth 0 spec) b (nth 5 spec)
        x (* (nth 2 spec) (- (car p) (car b)))
        y (* (nth 3 spec) (- (cadr p) (cadr b)))
        z (* (nth 4 spec) (- (if (caddr p) (caddr p) 0.0) (if (caddr b) (caddr b) 0.0)))
        c (cos (nth 1 spec))
        s (sin (nth 1 spec)))
  (list (+ (car ins) (- (* x c) (* y s)))
        (+ (cadr ins) (+ (* x s) (* y c)))
        (+ (if (caddr ins) (caddr ins) 0.0) z))
)


(defun pc:xfpoly (p spec / lay0)
  (setq lay0 (car p))
  (list (if (= lay0 "0") (nth 6 spec) lay0)
        (cadr p)
        (mapcar '(lambda (q) (pc:xfpt q spec)) (caddr p))
        (if (< (* (nth 2 spec) (nth 3 spec)) 0.0)
          (mapcar '- (cadddr p))
          (cadddr p))
        (nth 4 p))
)


;; cac polyline (layer lay hoac layer 0) ben trong dinh nghia block bname, tinh ca block long nhau
;; [FIX] block la XREF (flag 4 / 8 cua BLOCK record) -> khong quet
(defun pc:isxref (bname / rec)
  (and bname (setq rec (tblobjname "BLOCK" bname))
       (/= 0 (logand 12 (cdr (assoc 70 (entget rec))))))
)
(defun pc:blk (bname lay depth / hit rec en ed typ out sub spec p lu)
  (cond
    ((setq hit (assoc (strcat (strcase lay) "\n" bname) *pc:memo*)) (cdr hit))
    ((> depth 6) nil)
    (T
     (setq lu (strcase lay) out nil)
     (if (setq rec (tblobjname "BLOCK" bname))
       (progn
         (setq en (entnext rec))
         (while en
           (setq ed (entget en) typ (cdr (assoc 0 ed)))
           (cond
             ((= typ "ENDBLK") (setq en nil))
             ((or (= typ "LWPOLYLINE") (= typ "POLYLINE"))
              (if (or (= (cdr (assoc 8 ed)) "0") (pc:laymatch (cdr (assoc 8 ed)) lu))
                (if (setq p (pc:polyof en ed)) (setq out (cons p out)))))
             ((= typ "LINE")
              (if (and *rb:la* (= lu (strcase *rb:la*))
                       (or (= (cdr (assoc 8 ed)) "0") (pc:laymatch (cdr (assoc 8 ed)) lu)))
                (setq out (cons (list (cdr (assoc 8 ed)) nil
                                      (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))
                                      (list 0.0 0.0) "LINE")
                                out))))
             ((and (= typ "INSERT") (not (pc:isxref (cdr (assoc 2 ed)))))
              (foreach spec (pc:specs ed)
                (foreach p (pc:blk (cdr (assoc 2 ed)) lay (1+ depth))
                  (setq out (cons (pc:xfpoly p spec) out))))))
           (if en (setq en (entnext en))))))
     (setq *pc:memo* (cons (cons (strcat lu "\n" bname) out) *pc:memo*))
     out)
  )
)


(defun pc:mkpoly (p lay / pts bl dat q b)
  (if (= (nth 4 p) "LINE")
    (entmake (list '(0 . "LINE") (cons 8 lay)
                   (cons 10 (car (caddr p))) (cons 11 (cadr (caddr p)))
                   (list -3 (list "PC_NEST" (cons 1040 (getvar "DATE"))))))
    (pc:mkpoly1 p lay))
)

(defun pc:mkpoly1 (p lay / pts bl dat q b)
  (setq pts (caddr p) bl (cadddr p)
        dat (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                  '(100 . "AcDbPolyline") (cons 90 (length pts))
                  (cons 70 (if (cadr p) 1 0))
                  (cons 38 (if (caddr (car pts)) (caddr (car pts)) 0.0))))
  (foreach q pts
    (setq b (car bl) bl (cdr bl)
          dat (append dat (list (list 10 (car q) (cadr q))))
          dat (if (and b (/= b 0.0)) (append dat (list (cons 42 b))) dat)))
  (entmake (append dat (list (list -3 (list "PC_NEST" (cons 1040 (getvar "DATE")))))))
)


;; Chon INSERT trong vung quet w = (xmin ymin xmax ymax) he WCS (cat/cham vung); w = nil -> ca ban ve
(defun pc:selins (w / pts)
  (if w
    (progn
      (setq pts (mapcar '(lambda (q) (trans q 0 1))
                        (list (list (nth 0 w) (nth 1 w) 0.0) (list (nth 2 w) (nth 1 w) 0.0)
                              (list (nth 2 w) (nth 3 w) 0.0) (list (nth 0 w) (nth 3 w) 0.0))))
      (ssget "_CP" pts (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
    (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))
  )
)


;; Chi xet cac block (INSERT) nam trong vung quet; ket qua theo block duoc nho lai
(defun pc:nestscan (lay w / lu ss i en ed insl h2 spec hits)
  (setq lu (strcase lay))
  (if (setq ss (pc:selins w))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en   (ssname ss i) i (1+ i)
              ed   (entget en)
              insl (cdr (assoc 8 ed))
              hits (if (not (pc:isxref (cdr (assoc 2 ed)))) (pc:blk (cdr (assoc 2 ed)) lay 0)))
        (if hits
          (progn
            (setq h2 (vl-remove-if-not
                       '(lambda (q) (pc:laymatch (if (= (car q) "0") insl (car q)) lu))
                       hits))
            (if h2
              (foreach spec (pc:specs ed)
                (foreach q h2 (pc:mkpoly (pc:xfpoly q spec) lay)))))))))
  T
)


;; w = vung quet cua chuc nang goi (*rb:win* / *bm:win*); doi vung -> xoa ban sao cu, quet lai
(defun pc:nestmake (lay w / key)
  (if (and lay (/= lay ""))
    (progn
      (pc:nestgc)
      (if (and *pc:nestdone* (not (equal w *pc:nestwin*))) (pc:nestclean))
      (setq *pc:nestwin* w
            key (strcase lay))
      (if (not (member key *pc:nestdone*))
        (progn
          (if (null (tblsearch "APPID" "PC_NEST")) (regapp "PC_NEST"))
          (if (null *pc:nesttime*) (setq *pc:nesttime* (getvar "DATE")))
          (setq *pc:nestdone* (cons key *pc:nestdone*))
          (pc:nestscan lay w)))
      ;; [FIX] lam moi dong ho sau MOI lan quet: pc:nestgc (xoa het ban sao sau 20 s) khong xoa mat ban sao
      ;; cua layer quet truoc (cua / tuong trong block) khi cac layer sau quet lau -> toa do cua ve (0,0)
      (if *pc:nesttime* (setq *pc:nesttime* (getvar "DATE")))))
  T
)


;; bao boc rb:layerpolys (PC_Core): tao ban sao tam cua polyline trong block truoc khi goi ham goc
(defun rb:layerpolys (lay nmin)
  (if lay (vl-catch-all-apply 'pc:nestmake (list lay *rb:win*)))
  (if (and lay (pc:hall) (/= (pc:wallset lay) lay))
    (vl-catch-all-apply 'pc:nestmake (list (pc:hall) *rb:win*)))
  (rb:layerpolys0 lay nmin)
)


;; xoa ban sao tam khi ket thuc lenh (chi khi khong con lenh nao dang chay)
(defun pc:rxend (r c)
  (if (= (getvar "CMDNAMES") "")
    (setq *pc:gapdone* nil *pc:gapdrop* nil))
  ;; *pc:hold* = T khi dang chay dim tu dong tu giao dien: khong xoa ban sao tuong tam giua cac nhom dim
  ;; KHONG tu y de lai ban sao polyline (layer trong block / khu tach): khi khong con lenh nao chay thi DON HET,
  ;; ke ca khi *pc:hold* bi ket (do loi giua chung) - TRU khi *pc:hold* = T: pcd:runs tu don o cuoi lenh (neu don o day thi nhom dim sau mat tuong, 0 khu vuc)
  (if (and (or *pc:nesttime* *pc:hold* *pc:nestdone*) (= (getvar "CMDNAMES") "") (not *pc:hold*))
    (progn (setq *pc:hold* nil)
           (vl-catch-all-apply 'pc:nestclean nil)))
)

(if (null *pc:nestrx*)
  (setq *pc:nestrx* (vlr-command-reactor nil '((:vlr-commandEnded . pc:rxend)
                                              (:vlr-commandCancelled . pc:rxend)
                                              (:vlr-commandFailed . pc:rxend)))))

(defun c:PCNESTCLEAN () (pc:nestclean) (princ "\nDa xoa ban sao tam (polyline trong block).") (princ))




;; ============================================================
;; [B2] VE DAY NOI DAU BAO CHAY  (tien to wr:)
;;  - Chon cac block dau bao (window/crossing), tu nhan huong hang
;;  - Gom dau bao thanh HANG (dung sai theo k/c dau bao), moi hang di day xuyen
;;    qua tam cac dau bao; 2 hang ke nhau noi o dau hang -> day dang chu U
;;    (dung nhu hinh mau). Hang bi lech (nhay cap) duoc noi bang doan gap khuc.
;;  - Moi VONG day: so dau bao <= toi da (40) va dien tich bao ve <= toi da (2000 m2).
;;    Cac hang lien tiep = 1 duong day ran, cat thanh SO VONG IT NHAT (can bang dien tich,
;;    co the cat giua hang).
;;  - Dien tich bao ve moi dau = (k/c trung binh toi 2 dau ke trong hang) x
;;    (k/c trung binh toi 2 hang ke), hang ngoai cung lay theo k/c 1 ben.
;;  - Moi vong = 1 LWPOLYLINE tren layer DTP_ DAY 2X1.00 MM2 (+ ghi chu so dau/dien tich)
;; ============================================================
(defun wr:defaults ()
  (if (null *wr:un*)   (setq *wr:un* "mm"))
  (if (null *wr:area*) (setq *wr:area* "2000"))
  (if (null *wr:cnt*)  (setq *wr:cnt* "40"))
  (if (null *wr:tol*)  (setq *wr:tol* "35"))
  (if (null *wr:turn*) (setq *wr:turn* "L"))
  (if (null *wr:ord*)  (setq *wr:ord* "D"))
  (if (null *wr:lbl*)  (setq *wr:lbl* "1"))
  (if (null *wr:zone*) (setq *wr:zone* "1"))
  (if (null *wr:prad*) (setq *wr:prad* "0"))
  ;; hop ky thuat / dien tro cuoi kenh / ghi chu
  (if (null *wr:tech*) (setq *wr:tech* "1"))
  (if (null *wr:side*) (setq *wr:side* "D"))
  (if (null *wr:ext*)  (setq *wr:ext* "5"))
  (if (null *wr:eol*)  (setq *wr:eol* "1"))
     ; nha cong cong: tuong bao 1 zone / tuong phong 1 zone
  (setq *wr:blkname* (rb:regr "DBlk"))
)


;; Danh sach TEN block dau bao da khai bao (khoi DBlk + nhiet HBlk), viet hoa
(defun wr:detnames ( / lst k nm)
  (foreach k '("DBlk" "HBlk" "BmBlk")   ; [FIX] them block dau BEAM de day noi nhan dien duoc
    (if (and (setq nm (rb:regr k)) (/= nm ""))
      (setq lst (cons (strcase nm) lst))))
  (reverse lst)
)


;; TU NHAN DIEN: moi block trong ban ve (layout hien hanh) co ten = block dau bao da khai bao
(defun wr:autodet ( / names ss i lst en)
  (setq names (wr:detnames))
  (if (and names (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (member (strcase (rb:blkname en)) names) (setq lst (cons en lst))))
      (reverse lst)
    )
  )
)


;; ---------------- toan hoc / hinh hoc ----------------
(defun wr:median (lst / s)
  (if lst
    (progn (setq s (vl-sort lst '<)) (nth (/ (length s) 2) s))
    0.0)
)


;; Goc huong hang (do, trong [-45,45)) va khoang cach lang gieng gan nhat trung vi.
;; pts = list (x y). Tra ve (goc_do kc_trung_vi)
(defun wr:frame (pts / n step i p q d bd bx by a angs nns best bc c cnt sum)
  (setq n (length pts) step (max 1 (/ n 300)) i 0)
  (while (< i n)
    (setq p (nth i pts) bd nil)
    (foreach q pts
      (setq d (distance p q))
      (if (and (> d 1e-9) (or (null bd) (< d bd)))
        (setq bd d bx (- (car q) (car p)) by (- (cadr q) (cadr p)))))
    (if bd
      (progn
        (setq nns (cons bd nns))
        (setq a (* (/ 180.0 pi) (atan by bx)))
        (while (< a 0.0) (setq a (+ a 90.0)))
        (while (>= a 90.0) (setq a (- a 90.0)))
        (if (>= a 45.0) (setq a (- a 90.0)))
        (setq angs (cons a angs))))
    (setq i (+ i step))
  )
  (setq best 0 bc 0.0)
  (foreach c angs
    (setq cnt 0)
    (foreach a angs (if (< (abs (- a c)) 2.0) (setq cnt (1+ cnt))))
    (if (> cnt best) (setq best cnt bc c)))
  ;; [FIX] it dau bao (vd chi 4 dau beam): 1 dau lech tam keo goc huong ra ~43 do -> day ve cheo.
  ;; Neu so dau bao gan truc (+-6 do) >= cum tot nhat thi uu tien goc 0 (khong xoay).
  (setq cnt 0)
  (foreach a angs (if (< (abs a) 6.0) (setq cnt (1+ cnt))))
  (if (and (/= bc 0.0) (>= cnt best)) (setq bc 0.0 best cnt))
  (setq sum 0.0 cnt 0)
  (foreach a angs
    (if (< (abs (- a bc)) 2.0) (setq sum (+ sum a) cnt (1+ cnt))))
  (setq a (if (> cnt 0) (/ sum cnt) 0.0))
  (if (< (abs a) 0.25) (setq a 0.0))
  (list a (wr:median nns))
)


;; hang: (dets vmean umin umax); dets = (u v x y z en) sap theo u tang
(defun wr:mkrow (dets / s)
  (setq s (vl-sort dets '(lambda (a b) (< (car a) (car b)))))
  (list s
        (/ (apply '+ (mapcar 'cadr s)) (length s))
        (car (car s))
        (car (last s)))
)


;; Gom thanh cac hang theo toa do v (don lien ket), tra ve cac hang sap theo v tang
(defun wr:rows (dets tolv / srt rows cur pv)
  (setq srt (vl-sort dets '(lambda (a b) (< (cadr a) (cadr b)))))
  (foreach d srt
    (if (and cur (> (- (cadr d) pv) tolv))
      (setq rows (cons cur rows) cur nil))
    (setq cur (cons d cur) pv (cadr d)))
  (if cur (setq rows (cons cur rows)))
  (vl-sort (mapcar 'wr:mkrow rows)
           '(lambda (a b) (< (cadr a) (cadr b))))
)


;; Dien tich bao ve (m2) cua tung dau bao trong hang
(defun wr:ars (dets dn dc dv fm / n i u gl gr du out)
  (setq n (length dets) i 0)
  (while (< i n)
    (setq u  (car (nth i dets))
          gl (if (> i 0) (min dc (- u (car (nth (1- i) dets)))))
          gr (if (< i (1- n)) (min dc (- (car (nth (1+ i) dets)) u)))
          du (cond ((and gl gr) (/ (+ gl gr) 2.0)) (gl gl) (gr gr) (T dn)))
    (setq out (cons (* du dv fm fm) out) i (1+ i))
  )
  (reverse out)
)


;; Hai hang co the di day lien tiep khong (chong lan theo u, khoang v hop ly)
(defun wr:linkok (ra rb vcap)
  (and (> (- (min (nth 3 ra) (nth 3 rb)) (max (nth 2 ra) (nth 2 rb))) 0.0)
       (<= (abs (- (nth 1 rb) (nth 1 ra))) vcap))
)


;; rows: (dets vmean umin umax ars) theo thu tu di day.
;; Tra ve list vong: (segs so_dau dien_tich), segs = list cac doan hang (dets theo u tang)
;; ---- Chia day: coi cac hang lien tiep la 1 duong day lien tuc (ran), cat thanh
;; so vong IT NHAT, can bang dien tich, duoc phep cat giua hang ----
(defun wr:wt (a maxa maxc)
  (max (/ a maxa) (/ 1.0 maxc))
)


;; items = list (dien_tich desc chi_so_hang det) theo thu tu di day.
;; Cat thanh nl nhom lien tiep; nhom cuoi lay het phan con lai.
(defun wr:try (items nl maxa maxc / rs remw l groups g it cc ca cw tw)
  (setq rs items remw 0.0)
  (foreach it items (setq remw (+ remw (wr:wt (car it) maxa maxc))))
  (setq l 0 groups nil)
  (while (and rs (< l nl))
    (setq g nil cc 0 ca 0.0 cw 0.0 tw (/ remw (- nl l)))
    (if (= l (1- nl))
      (while rs
        (setq g (cons (car rs) g) rs (cdr rs)))
      (while (and rs
                  (or (= cc 0)
                      (and (< cc maxc)
                           (<= (+ ca (car (car rs))) (+ maxa 1e-6))
                           (<= (+ cw (/ (wr:wt (car (car rs)) maxa maxc) 2.0)) (+ tw 1e-9)))))
        (setq it (car rs)
              g  (cons it g)
              cc (1+ cc)
              ca (+ ca (car it))
              cw (+ cw (wr:wt (car it) maxa maxc))
              rs (cdr rs))))
    (setq remw (- remw cw))
    (setq groups (cons (reverse g) groups) l (1+ l))
  )
  (reverse groups)
)


(defun wr:valid (groups maxa maxc / ok g)
  (setq ok T)
  (foreach g groups
    (if (or (> (length g) maxc)
            (> (apply '+ (mapcar 'car g)) (+ maxa 1e-6)))
      (setq ok nil)))
  ok
)


(defun wr:cut (items maxa maxc / n suma nl res grp)
  (setq n (length items)
        suma (apply '+ (mapcar 'car items))
        nl (max 1 (fix (rb:ceil (/ suma maxa) 1.0)) (fix (rb:ceil (/ n (float maxc)) 1.0)))
        res nil)
  (while (null res)
    (setq grp (wr:try items nl maxa maxc))
    (if (or (wr:valid grp maxa maxc) (>= nl n))
      (setq res grp)
      (setq nl (1+ nl))))
  res
)


;; Danh sach (dien_tich desc chi_so_hang det) theo thu tu di day (ran)
(defun wr:items (rows turnL / out r desc pairs pr rw)
  (setq out nil r 0)
  (foreach rw rows
    (setq desc  (if (= (rem r 2) 0) turnL (not turnL))
          pairs (mapcar 'list (nth 4 rw) (car rw)))
    (if desc (setq pairs (reverse pairs)))
    (foreach pr pairs
      (setq out (cons (list (car pr) desc r (cadr pr)) out)))
    (setq r (1+ r)))
  (reverse out)
)


;; doan hang: (desc . dets theo u tang); cur la dets theo THU TU NGUOC cua duong di
(defun wr:seg (cd cur)
  (cons cd (if cd cur (reverse cur)))
)


(defun wr:group2loop (g / segs cur cd cr cnt ar it)
  (setq segs nil cur nil cr nil cd nil cnt 0 ar 0.0)
  (foreach it g
    (if (and cur (/= (nth 2 it) cr))
      (setq segs (cons (wr:seg cd cur) segs) cur nil))
    (setq cur (cons (nth 3 it) cur)
          cd  (nth 1 it)
          cr  (nth 2 it)
          cnt (1+ cnt)
          ar  (+ ar (car it))))
  (if cur (setq segs (cons (wr:seg cd cur) segs)))
  (list (reverse segs) cnt ar)
)


;; rows: (dets vmean umin umax ars). Tra ve list vong: (segs so_dau dien_tich)
(defun wr:build (rows maxa maxc turnL vcap / out i j k n chain g)
  (setq i 0 n (length rows))
  (while (< i n)
    (setq j (1+ i))
    (while (and (< j n) (wr:linkok (nth (1- j) rows) (nth j rows) vcap))
      (setq j (1+ j)))
    (setq chain nil k (1- j))
    (while (>= k i)
      (setq chain (cons (nth k rows) chain) k (1- k)))
    (foreach g (wr:cut (wr:items chain turnL) maxa maxc)
      (setq out (cons (wr:group2loop g) out)))
    (setq i j)
  )
  (reverse out)
)


;; ============================================================
;; CHIA ZONE THEO DIEN TICH TUONG + DAY DOC LAP (hop ky thuat canh tuong trai/phai)
;;  - Dien tich dau bao duoc quy ve dien tich da giac layer tuong (wr:scalewall)
;;  - Moi zone bat dau tu dau bao SAT TUONG cua hang dau; cac hang di ran (zigzag)
;;  - Hang bi chia giua 2 zone: zone tren lay phan XA tuong, zone duoi lay phan GAN tuong
;;  - Chuyen hang khong cung dau -> day di theo KENH giua 2 hang (khong de len day zone khac)
;; ============================================================
(defun wr:polyarea (pts / n i a b s)
  (setq n (length pts) i 0 s 0.0)
  (while (< i n)
    (setq a (nth i pts) b (nth (rem (1+ i) n) pts)
          s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a))))
          i (1+ i)))
  (/ (abs s) 2.0)
)


;; rows: (dets vmean umin umax ars). Quy dien tich cac dau bao thuoc cung 1 tuong ve dien tich tuong (m2)
;; Dien tich da giac tuong pl (don vi ban ve^2). Neu *wr:holes* (cac polyline tuong phong) co dinh dau
;; nam trong pl thi TRU dien tich phong do (zone tuong bao khong tinh phan trong phong)
(setq *wr:holes* nil *wr:wtag* "")

(defun wr:wallarea (pl / a h)
  (setq a (wr:polyarea pl))
  (foreach h *wr:holes*
    (if (and (/= h pl) (rb:inpoly (list (car (car h)) (cadr (car h))) pl 0.0))
      (setq a (- a (wr:polyarea h)))))
  (max a 0.0)
)

(defun wr:scalewall (rows wl fm / tot rw d i wi a e out ars fac)
  (setq tot nil)
  (foreach rw rows
    (setq i 0)
    (foreach d (car rw)
      (setq wi (wr:wallof (list (nth 2 d) (nth 3 d)) wl)
            a  (nth i (nth 4 rw))
            e  (assoc wi tot))
      (if e
        (setq tot (subst (cons wi (+ (cdr e) a)) e tot))
        (setq tot (cons (cons wi a) tot)))
      (setq i (1+ i))))
  (setq out nil)
  (foreach rw rows
    (setq ars nil i 0)
    (foreach d (car rw)
      (setq wi  (wr:wallof (list (nth 2 d) (nth 3 d)) wl)
            e   (assoc wi tot)
            fac (if (and (>= wi 0) e (> (cdr e) 0.0))
                  (/ (* (wr:wallarea (nth wi wl)) fm fm) (cdr e))
                  1.0)
            ars (cons (* (nth i (nth 4 rw)) fac) ars)
            i   (1+ i)))
    (setq out (cons (list (car rw) (cadr rw) (nth 2 rw) (nth 3 rw) (reverse ars)) out)))
  (foreach e tot
    (if (>= (car e) 0)
      (princ (strcat "\nDien tich tuong " *wr:wtag* (itoa (1+ (car e))) ": "
                     (rtos (* (wr:wallarea (nth (car e) wl)) fm fm) 2 0) " m2"))))
  (reverse out)
)


(defun wr:take (lst n / out)
  (while (and lst (> n 0))
    (setq out (cons (car lst) out) lst (cdr lst) n (1- n)))
  (reverse out)
)


;; dets cua 1 hang -> list (dien_tich . det) tu GAN tuong den XA tuong
(defun wr:nfrow (rw nearL / pr)
  (setq pr (mapcar 'cons (nth 4 rw) (car rw)))
  (if nearL pr (reverse pr))
)


;; nf = list cac hang (moi hang = list (dien_tich . det) gan->xa). Tra ve list zone;
;; zone = list cac "phan hang" (tren -> duoi), moi phan = list (dien_tich . det) gan->xa
(defun wr:part (nf nz S maxa maxc / zones zp za zc k cum bnd items r m far acc c done nrem it)
  (setq zones nil zp nil za 0.0 zc 0 k 1 cum 0.0)
  (foreach items nf
    (setq r 0.0 m (length items))
    (foreach it items (setq r (+ r (car it))))
    (setq bnd (* k (/ S nz)))
    (cond
      ((or (= k nz)
           (and (<= (+ cum r) (+ bnd 1e-6))
                (<= (+ za r) (+ maxa 1e-6))
                (<= (+ zc m) maxc)))
       (setq zp (append zp (list items)) za (+ za r) zc (+ zc m) cum (+ cum r)))
      (T
       (setq far nil acc 0.0 c 0 done nil)
       (foreach it (reverse items)
         (if (and (not done)
                  (<= (+ cum acc (/ (car it) 2.0)) bnd)
                  (<= (+ za acc (car it)) (+ maxa 1e-6))
                  (< (+ zc c) maxc))
           (setq far (cons it far) acc (+ acc (car it)) c (1+ c))
           (setq done T)))
       (if far
         (setq zp (append zp (list far)) za (+ za acc) zc (+ zc c)))
       (if zp (setq zones (append zones (list zp))))
       (setq k (1+ k) cum (+ cum acc) zp nil za 0.0 zc 0)
       (if (< c m)
         (progn
           (setq nrem (wr:take items (- m c)))
           (setq zp (list nrem) za (- r acc) zc (- m c) cum (+ cum (- r acc))))))))
  (if zp (setq zones (append zones (list zp))))
  zones
)


(defun wr:zvalid (zones maxa maxc / ok z n a p it)
  (setq ok T)
  (foreach z zones
    (setq n 0 a 0.0)
    (foreach p z
      (setq n (+ n (length p)))
      (foreach it p (setq a (+ a (car it)))))
    (if (or (> n maxc) (> a (+ maxa 1e-6))) (setq ok nil)))
  ok
)


;; Chia zone theo NGUYEN HANG (khong cat giua hang): nz nhom hang lien tiep, can bang dien tich.
(defun wr:rowpart (nf nz maxa maxc / rn ar ct i k rema tgt zp za zc zones a c go)
  (setq rn (length nf)
        ar (mapcar '(lambda (r) (apply '+ (mapcar 'car r))) nf)
        ct (mapcar 'length nf)
        rema (apply '+ ar)
        i 0 k 1 zones nil)
  (while (and (<= k nz) (< i rn))
    (setq zp nil za 0.0 zc 0)
    (if (= k nz)
      (while (< i rn)
        (setq zp (append zp (list (nth i nf))) za (+ za (nth i ar)) zc (+ zc (nth i ct)) i (1+ i)))
      (progn
        (setq tgt (/ rema (- nz (1- k)))
              zp  (list (nth i nf)) za (nth i ar) zc (nth i ct) i (1+ i) go T)
        (while (and go (< i rn) (> (- rn i) (- nz k)))
          (setq a (nth i ar) c (nth i ct))
          (if (and (<= (+ za a) (+ maxa 1e-6))
                   (<= (+ zc c) maxc)
                   (< (abs (- (+ za a) tgt)) (abs (- za tgt))))
            (setq zp (append zp (list (nth i nf))) za (+ za a) zc (+ zc c) i (1+ i))
            (setq go nil)))))
    (setq zones (append zones (list zp)) rema (- rema za) k (1+ k)))
  zones
)


;; 1 zone -> (segs so_dau dien_tich). rev = T: di tu hang duoi len (zone cuoi cua chuoi)
(defun wr:zone2loop (z nearL rev / parts segs i nf w desc cnt ar p it)
  (setq parts (if rev (reverse z) z) segs nil i 0 cnt 0 ar 0.0)
  (foreach p parts
    (setq nf   (= (rem i 2) 0)
          w    (mapcar 'cdr (if nf p (reverse p)))
          desc (if nf (not nearL) nearL)
          segs (cons (cons desc (if desc (reverse w) w)) segs)
          cnt  (+ cnt (length p))
          i    (1+ i))
    (foreach it p (setq ar (+ ar (car it)))))
  (list (reverse segs) cnt ar)
)


(defun wr:zones (chain maxa maxc nearL / nf S N nz nz0 rn res zs k out it rw z whole)
  (setq nf  (mapcar '(lambda (rw) (wr:nfrow rw nearL)) chain)
        S   0.0
        N   0)
  (foreach rw nf
    (foreach it rw (setq S (+ S (car it)) N (1+ N))))
  (setq nz0 (max 1 (fix (rb:ceil (/ S maxa) 1.0)) (fix (rb:ceil (/ N (float maxc)) 1.0)))
        rn  (length nf)
        nz  nz0
        res nil whole T)
  ;; uu tien: moi zone gom nguyen cac hang
  (while (and (null res) (<= nz rn))
    (setq zs (wr:rowpart nf nz maxa maxc))
    (if (wr:zvalid zs maxa maxc) (setq res zs) (setq nz (1+ nz))))
  ;; 1 hang don le da vuot gioi han -> moi phai cat giua hang
  (if (null res)
    (progn
      (setq whole nil nz nz0)
      (while (null res)
        (setq zs (wr:part nf nz S maxa maxc))
        (if (or (wr:zvalid zs maxa maxc) (>= nz N))
          (setq res zs)
          (setq nz (1+ nz))))))
  (setq k 0 out nil)
  (foreach z res
    (setq k (1+ k))
    (setq out (cons (wr:zone2loop z nearL
                                  (and (> (length res) 1)
                                       (if whole (> k 1) (= k (length res)))))
                    out)))
  (reverse out)
)


(defun wr:build2 (rows maxa maxc nearL vcap / out i j k n chain z)
  (setq i 0 n (length rows))
  (while (< i n)
    (setq j (1+ i))
    (while (and (< j n) (wr:linkok (nth (1- j) rows) (nth j rows) vcap))
      (setq j (1+ j)))
    (setq chain nil k (1- j))
    (while (>= k i)
      (setq chain (cons (nth k rows) chain) k (1- k)))
    (foreach z (wr:zones chain maxa maxc nearL)
      (setq out (cons z out)))
    (setq i j))
  (reverse out)
)


;; Duong day cho zone tao boi wr:zone2loop. tolu: dung sai coi 2 dau hang thang nhau.
(defun wr:path2 (segs eps tolu / pts pp prevdesc seg desc pd d frow ou vc)
  (foreach seg segs
    (setq desc (car seg)
          pd   (if desc (reverse (cdr seg)) (cdr seg))
          frow T)
    (foreach d pd
      (cond
        ((null pp) nil)
        (frow
         (if (<= (abs (- (car pp) (car d))) tolu)
           (progn
             (setq ou (if prevdesc (min (car pp) (car d)) (max (car pp) (car d))))
             (setq pts (wr:add pts (list ou (cadr pp)) eps))
             (setq pts (wr:add pts (list ou (cadr d)) eps)))
           (progn
             ;; hai dau khong thang nhau: di theo kenh giua 2 hang
             (setq vc (/ (+ (cadr pp) (cadr d)) 2.0))
             (setq pts (wr:add pts (list (car pp) vc) eps))
             (setq pts (wr:add pts (list (car d) vc) eps)))))
        ((> (abs (- (cadr pp) (cadr d))) eps)
         (setq pts (wr:add pts (list (car d) (cadr pp)) eps))))
      (setq pts (wr:add pts (list (car d) (cadr d)) eps)
            pp d
            frow nil))
    (setq prevdesc desc))
  (reverse pts)
)


;; ---------------- duong day ----------------
(defun wr:add (pts p eps)
  (if (and pts (< (distance (car pts) p) eps)) pts (cons p pts))
)


;; Duong day cua 1 vong (toa do u v). turnL = T: hang dau di ve phia u nho roi quay dau
(defun wr:path (segs turnL eps / pts pp m j desc pd anc au frow d ou prevdesc seg)
  (setq m (length segs) j 0)
  (foreach seg segs
    (setq desc (car seg)
          pd   (if desc (reverse (cdr seg)) (cdr seg))
          anc  (if (and (= j 0) (> m 1)) (last pd) (car pd))
          au   (car anc)
          frow T)
    (foreach d pd
      (cond
        ((null pp) nil)
        ;; chuyen sang hang ke tiep (day di vuong goc, ra phia ngoai cung)
        (frow
         (setq ou (if prevdesc (min (car pp) (car d)) (max (car pp) (car d))))
         (setq pts (wr:add pts (list ou (cadr pp)) eps))
         (setq pts (wr:add pts (list ou (cadr d)) eps)))
        ;; hai dau ke nhau trong hang bi lech: gap khuc tai dau xa dau hang hon
        ((> (abs (- (cadr pp) (cadr d))) eps)
         (if (> (abs (- (car pp) au)) (abs (- (car d) au)))
           (setq pts (wr:add pts (list (car pp) (cadr d)) eps))
           (setq pts (wr:add pts (list (car d) (cadr pp)) eps))))
      )
      (setq pts (wr:add pts (list (car d) (cadr d)) eps)
            pp d
            frow nil)
    )
    (setq prevdesc desc j (1+ j))
  )
  (reverse pts)
)


(defun wr:xy (p ca sa)
  (list (- (* (car p) ca) (* (cadr p) sa))
        (+ (* (car p) sa) (* (cadr p) ca)))
)


;; Layer day bao chay mac dinh (khi chua khai bao WLay) = DTP_DAY 2X1.00 MM2: uu tien layer CO SAN trong
;; ban ve dang DTP_*2X1*MM2* (khong phu thuoc dau tieng Viet / khoang trang); chua co thi tao DTP_DAY 2X1.00 MM2
(defun wr:deflay ( / r nm res)
  (setq r (tblnext "LAYER" T))
  (while (and r (null res))
    (setq nm (cdr (assoc 2 r)))
    (if (and (not (vl-string-search "|" nm))
             (wcmatch (strcase nm) "DTP_*2X1*MM2*"))
      (setq res nm))
    (setq r (tblnext "LAYER")))
  (if res res "DTP_D\U+00C2Y 2X1.00 MM2")
)

(defun wr:layer ( / nm)
  (setq nm (cond ((rb:regr "WLay")) (T (wr:deflay))))
  (if (not (tblsearch "LAYER" nm))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 nm) '(70 . 0) '(62 . 2)
                   '(6 . "Continuous"))))
  (if (tblsearch "LAYER" nm) nm "0")
)


(defun wr:mkpl (pts lay z / dat p)
  (setq dat (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                  '(100 . "AcDbPolyline") (cons 90 (length pts))
                  '(70 . 0) (cons 38 z)))
  (foreach p pts
    (setq dat (append dat (list (list 10 (car p) (cadr p))))))
  (entmake dat)
)


(defun wr:mktext (p h str rot lay z)
  (entmake (list '(0 . "TEXT") (cons 8 lay)
                 (list 10 (car p) (cadr p) z)
                 (cons 40 h) (cons 1 str) (cons 50 rot)))
)


;; ============================================================
;; HOP KY THUAT / DIEN TRO CUOI KENH / BLOCK GHI CHU
;;  - Hop ky thuat = block dau tien noi day cua moi kenh (vong): dat o canh tuong chon
;;    (duoi / tren / trai / phai). Nhieu kenh -> nhieu hop, rai deu doc 1 canh cua tuong.
;;  - Tu hop ky thuat keo day dai them 1 doan (mac dinh 5 m) ra ngoai; block ghi chu chen o
;;    diem dau cua doan day keo dai; att dien tich (m2) + att vung bao chay duoc ghi tu dong.
;;    Vung bao chay danh so tiep tu so lon nhat cua cac block ghi chu da co (chua xoa) + 1.
;;  - Dien tro cuoi kenh = block dat tai dau bao cuoi cung cua kenh.
;;  Toa do "frame" (u v) la he toa do xoay theo huong hang dau bao (xem wr:xy).
;; ============================================================
;; world -> frame
(defun wr:uv (p ca sa)
  (list (+ (* (car p) ca) (* (cadr p) sa))
        (+ (* (- (car p)) sa) (* (cadr p) ca)))
)

(defun wr:xyz (p ca sa z)
  (append (wr:xy p ca sa) (list z))
)

(defun wr:polyf (pts ca sa)
  (mapcar '(lambda (q) (wr:uv q ca sa)) pts)
)

(defun wr:bboxarea (pts)
  (* (- (apply 'max (mapcar 'car pts)) (apply 'min (mapcar 'car pts)))
     (- (apply 'max (mapcar 'cadr pts)) (apply 'min (mapcar 'cadr pts))))
)


;; Chi so polyline tuong (trong wl = danh sach cac list diem world 2D) chua diem p; -1 neu khong co.
;; Nhieu tuong long nhau -> lay tuong co bbox nho nhat.
(defun wr:wallof (p wl / k best ba pts ar)
  (setq k 0 best -1 ba nil)
  (foreach pts wl
    (if (rb:inpoly p pts 1e-3)
      (progn
        (setq ar (wr:bboxarea pts))
        (if (or (null ba) (< ar ba)) (setq ba ar best k))))
    (setq k (1+ k)))
  best
)


;; Khoang t tu q theo huong d (don vi) toi canh gan nhat cua da giac pf (frame); nil neu khong cat
(defun wr:raypoly (q d pf / a b ex ey den tt ss best)
  (setq a (last pf))
  (foreach b pf
    (setq ex (- (car b) (car a)) ey (- (cadr b) (cadr a))
          den (- (* (car d) ey) (* (cadr d) ex)))
    (if (> (abs den) 1e-12)
      (progn
        (setq tt (/ (- (* (- (car a) (car q)) ey) (* (- (cadr a) (cadr q)) ex)) den)
              ss (/ (- (* (- (car a) (car q)) (cadr d)) (* (- (cadr a) (cadr q)) (car d))) den))
        (if (and (> tt 1e-9) (>= ss -1e-9) (<= ss 1.000000001) (or (null best) (< tt best)))
          (setq best tt))))
    (setq a b))
  best
)


;; Thay phan tu thu k cua danh sach bang v
(defun wr:nthset (lst k v / out i e)
  (setq i 0 out nil)
  (foreach e lst
    (setq out (cons (if (= i k) v e) out) i (1+ i)))
  (reverse out)
)


;; Quy hoach hop ky thuat cho tung kenh. paths = cac duong day (frame) cua tung vong.
;; Tra ve danh sach cung thu tu: moi phan tu = (pre W E) hoac nil
;;   W = diem dat hop ky thuat (tren tuong), E = diem dau doan day keo dai (dat block ghi chu),
;;   pre = cac diem (frame) them vao DAU duong day: (E W) hoac (E W C) khi phai chay doc tuong
(defun wr:techplan (paths wl ca sa dn side ext near
                    / nx ny tx ty n i pth wi groups g idxs pf smax tmin tmax pt tt K j ix
                      p0 s0 t0 tb q0 d sw w e c res xs ys)
  (cond ((= side "U") (setq nx 0.0 ny 1.0))
        ((= side "L") (setq nx -1.0 ny 0.0))
        ((= side "R") (setq nx 1.0 ny 0.0))
        (T (setq nx 0.0 ny -1.0)))
  (setq tx (- ny) ty nx n (length paths) i 0 groups nil)
  ;; gom cac kenh theo tuong chua diem dau cua kenh
  (foreach pth paths
    (setq wi (wr:wallof (wr:xy (car pth) ca sa) wl)
          g  (assoc wi groups))
    (if g
      (setq groups (subst (append g (list i)) g groups))
      (setq groups (append groups (list (list wi i)))))
    (setq i (1+ i)))
  (setq res (mapcar '(lambda (x) nil) paths))
  (foreach g groups
    (setq wi (car g) idxs (cdr g))
    ;; da giac tuong (frame); khong co tuong -> khung bao cac duong day cua nhom
    (if (>= wi 0)
      (setq pf (wr:polyf (nth wi wl) ca sa))
      (progn
        (setq xs nil ys nil)
        (foreach ix idxs
          (foreach pt (nth ix paths)
            (setq xs (cons (car pt) xs) ys (cons (cadr pt) ys))))
        (setq pf (list (list (- (apply 'min xs) (* 0.5 dn)) (- (apply 'min ys) (* 0.5 dn)))
                       (list (+ (apply 'max xs) (* 0.5 dn)) (- (apply 'min ys) (* 0.5 dn)))
                       (list (+ (apply 'max xs) (* 0.5 dn)) (+ (apply 'max ys) (* 0.5 dn)))
                       (list (- (apply 'min xs) (* 0.5 dn)) (+ (apply 'max ys) (* 0.5 dn)))))))
    (setq smax -1e99 tmin 1e99 tmax -1e99)
    (foreach pt pf
      (setq tt (+ (* (car pt) nx) (* (cadr pt) ny)))
      (if (> tt smax) (setq smax tt))
      (setq tt (+ (* (car pt) tx) (* (cadr pt) ty)))
      (if (< tt tmin) (setq tmin tt))
      (if (> tt tmax) (setq tmax tt)))
    ;; sap cac kenh doc canh tuong theo vi tri diem dau -> hop ky thuat rai deu, khong cheo nhau
    (setq idxs (np:sortkey idxs
                 '(lambda (ix / p)
                    (setq p (car (nth ix paths)))
                    (+ (* (car p) tx) (* (cadr p) ty)))))
    (setq K (length idxs) j 0)
    (foreach ix idxs
      (setq p0 (car (nth ix paths))
            s0 (+ (* (car p0) nx) (* (cadr p0) ny))
            t0 (+ (* (car p0) tx) (* (cadr p0) ty))
            tb (cond (near t0)
                     ((= K 1) t0)
                     (T (+ tmin (* (/ (+ j 0.5) K) (- tmax tmin))))))
      ;; diem tren tuong tai toa do doc canh tb: ban tia tu ngoai vao
      (setq q0 (list (+ (* (+ smax 1.0) nx) (* tb tx)) (+ (* (+ smax 1.0) ny) (* tb ty)))
            d  (wr:raypoly q0 (list (- nx) (- ny)) pf)
            sw (if d (- (+ smax 1.0) d) smax)
            w  (list (+ (* sw nx) (* tb tx)) (+ (* sw ny) (* tb ty)))
            e  (list (+ (car w) (* ext nx)) (+ (cadr w) (* ext ny))))
      (if (< (abs (- tb t0)) (* 1e-6 (max dn 1.0)))
        (setq res (wr:nthset res ix (list (list e w) w e)))
        (progn
          ;; day di tu dau bao toi tuong theo phuong vuong goc, roi chay doc tuong toi hop
          (setq c (list (+ (* sw nx) (* t0 tx)) (+ (* sw ny) (* t0 ty))))
          (setq res (wr:nthset res ix (list (list e w c) w e)))))
      (setq j (1+ j)))
  )
  res
)


;; Chen block (theo ten) tai p (world 3D), goc quay rot (rad); layer + scale lay theo block mau ref.
;; Scale: co ti le ban ve -> bang mau so ti le; khong -> giu scale block mau. Tra ve vla-object / nil
(defun wr:blkins (name ref p rot / doc sp sc obj lay)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        sp  (vla-get-Block (vla-get-ActiveLayout doc))
        sc  (if *rb:dscv* *rb:dscv* (rb:blkxs ref))
        lay (cdr (assoc 8 (entget ref))))
  (setq obj (vl-catch-all-apply 'vla-InsertBlock
              (list sp (vlax-3d-point p) name sc sc sc rot)))
  (if (vl-catch-all-error-p obj)
    nil
    (progn
      (if lay (vl-catch-all-apply 'vla-put-Layer (list obj lay)))
      obj))
)


;; Ten cac ATTDEF (viet hoa) cua dinh nghia block bn
(defun wr:attdefs (bn / bd e ed out)
  (if (setq bd (tblsearch "BLOCK" bn))
    (progn
      (setq e (cdr (assoc -2 bd)))
      (while e
        (setq ed (entget e))
        (if (= (cdr (assoc 0 ed)) "ATTDEF")
          (setq out (cons (strcase (cdr (assoc 2 ed))) out)))
        (setq e (entnext e)))))
  (reverse out)
)


;; Chon tag: uu tien ten khai bao ov (neu co trong tags), neu khong thi tag dau tien khop mau pats
(defun wr:pickatt (tags ov pats / r tg)
  (cond
    ((and ov (/= ov "") (member (strcase ov) tags)) (strcase ov))
    (T
     (foreach tg tags
       (if (and (null r) (wcmatch tg pats)) (setq r tg)))
     r))
)


;; (tag-dien-tich tag-vung) cua block ghi chu; nil o vi tri khong nhan duoc
(defun wr:noteatts (bn / tags m2 zn)
  (setq tags (wr:attdefs bn)
        m2 (wr:pickatt tags (rb:regr "NoteM2") "*M2*,*M\U+00B2*,*AREA*,*DIEN*TICH*,*DT*")
        zn (wr:pickatt (vl-remove m2 tags) (rb:regr "NoteZn") "*ZONE*,*VUNG*,*ZN*,*KENH*,*CHANNEL*,*LOOP*"))
  ;; block chi co 2 att, nhan duoc 1 -> att con lai la cai kia
  (if (= (length tags) 2)
    (cond ((and m2 (null zn)) (setq zn (car (vl-remove m2 tags))))
          ((and zn (null m2)) (setq m2 (car (vl-remove zn tags))))))
  (list m2 zn)
)


;; So nguyen dau tien trong chuoi s (nil neu khong co)
(defun wr:firstint (s / i n c out started)
  (setq i 1 n (strlen s) out "" started nil)
  (while (and (<= i n) (or (not started) (wcmatch (substr s i 1) "#")))
    (setq c (substr s i 1))
    (if (wcmatch c "#") (setq out (strcat out c) started T))
    (setq i (1+ i)))
  (if (/= out "") (atoi out))
)


;; So vung bao chay lon nhat trong cac block ghi chu da co (tru block mau ref)
(defun wr:maxzone (bn zntag ref / ss i e atts a mx v)
  (setq mx 0)
  (if (and zntag (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (if (and (not (eq e ref)) (= (strcase (rb:blkname e)) (strcase bn)))
          (progn
            (setq atts (vl-catch-all-apply 'vlax-invoke (list (vlax-ename->vla-object e) 'GetAttributes)))
            (if (and atts (not (vl-catch-all-error-p atts)))
              (foreach a atts
                (if (= (strcase (vla-get-TagString a)) zntag)
                  (progn
                    (setq v (wr:firstint (vla-get-TextString a)))
                    (if (and v (> v mx)) (setq mx v))))))))))
  )
  mx
)


;; Ghi gia tri vao cac attribute cua block obj; pairs = ((TAG . "gia tri") ...)
(defun wr:setatts (obj pairs / atts a pr)
  (setq atts (vl-catch-all-apply 'vlax-invoke (list obj 'GetAttributes)))
  (if (and atts (not (vl-catch-all-error-p atts)))
    (foreach a atts
      (if (setq pr (assoc (strcase (vla-get-TagString a)) pairs))
        (vl-catch-all-apply 'vla-put-TextString (list a (cdr pr))))))
)


;; ---------------- ve ----------------
;; ============================================================
;; VUNG DIEN TICH PHAN ZONE (layer Defpoints - khong in)
;;  Moi vong (zone) -> 1 duong bao kin (LWPOLYLINE) tren layer Defpoints: hop cua cac o bao ve
;;  cua cac dau bao trong vong (rong = khoang cach trung binh toi 2 dau ke, cao = khoang cach
;;  trung binh toi 2 hang ke - cung cach tinh dien tich m2). Moi zone mot mau de de phan biet.
;; ============================================================
(defun wr:zlayer ()
  (if (not (tblsearch "LAYER" "Defpoints"))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 "Defpoints") '(70 . 0) '(62 . 7)
                   '(6 . "Continuous"))))
  "Defpoints"
)


;; LWPOLYLINE kin voi mau col
(defun wr:mkplc (pts lay z col / dat p)
  (setq dat (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay) (cons 62 col)
                  '(100 . "AcDbPolyline") (cons 90 (length pts))
                  '(70 . 1) (cons 38 z)))
  (foreach p pts
    (setq dat (append dat (list (list 10 (car p) (cadr p))))))
  (entmake dat)
)


;; bo diem trung va diem thang hang tren da giac kin
(defun wr:cleanpts (pts / n k out p a b cr)
  (setq n (length pts) k 0 out nil)
  (while (< k n)
    (setq a  (nth (rem (+ k n -1) n) pts)
          p  (nth k pts)
          b  (nth (rem (1+ k) n) pts)
          cr (- (* (- (car p) (car a)) (- (cadr b) (cadr p)))
                (* (- (cadr p) (cadr a)) (- (car b) (car p)))))
    (if (and (> (distance p a) 1e-6) (> (abs cr) 1e-4))
      (setq out (cons p out)))
    (setq k (1+ k)))
  (reverse out)
)


;; Khoang u (trai phai) cua doan dets (tap con cua hang rowdets, theo u tang)
(defun wr:segiv (dets rowdets dn dc / n i1 i2 u gl gr l r)
  (setq n  (length rowdets)
        i1 (vl-position (car dets) rowdets)
        i2 (vl-position (last dets) rowdets))
  (if (and i1 i2)
    (progn
      (setq u  (car (nth i1 rowdets))
            gl (if (> i1 0) (min dc (- u (car (nth (1- i1) rowdets)))))
            gr (if (< i1 (1- n)) (min dc (- (car (nth (1+ i1) rowdets)) u)))
            l  (- u (cond (gl (/ gl 2.0)) (gr (/ gr 2.0)) (T (/ dn 2.0)))))
      (setq u  (car (nth i2 rowdets))
            gl (if (> i2 0) (min dc (- u (car (nth (1- i2) rowdets)))))
            gr (if (< i2 (1- n)) (min dc (- (car (nth (1+ i2) rowdets)) u)))
            r  (+ u (cond (gr (/ gr 2.0)) (gl (/ gl 2.0)) (T (/ dn 2.0)))))
      (list l r))
    nil)
)


;; segs = cac doan hang cua 1 vong; vb = list (vmean vlo vhi dets) cua moi hang.
;; Tra ve list cac da giac (frame). Cac hang lien ke chong u -> 1 duong bao chung; neu khong -> hinh chu nhat rieng.
(defun wr:zonepts (segs vb dn dc / ivs sg e iv m i a lo hi lf rt ok pg out)
  (foreach sg segs
    (setq e  (vl-some '(lambda (x) (if (member (cadr sg) (nth 3 x)) x)) vb)
          iv (if e (wr:segiv (cdr sg) (nth 3 e) dn dc)))
    (if (and e iv)
      (setq ivs (cons (list (nth 1 e) (nth 2 e) (car iv) (cadr iv)) ivs))))
  (setq ivs (vl-sort ivs '(lambda (a b) (< (car a) (car b))))
        m   (length ivs)
        ok  T i 0)
  (while (and ok (< i (1- m)))
    (setq a (nth i ivs))
    (if (<= (- (min (nth 3 a) (nth 3 (nth (1+ i) ivs)))
               (max (nth 2 a) (nth 2 (nth (1+ i) ivs)))) 0.0)
      (setq ok nil))
    (setq i (1+ i)))
  (cond
    ((= m 0) nil)
    (ok
     (setq i 0 lf nil rt nil)
     (while (< i m)
       (setq a  (nth i ivs)
             lo (if (> i 0) (/ (+ (cadr (nth (1- i) ivs)) (car a)) 2.0) (car a))
             hi (if (< i (1- m)) (/ (+ (cadr a) (car (nth (1+ i) ivs))) 2.0) (cadr a)))
       (setq lf (append lf (list (list (nth 2 a) lo) (list (nth 2 a) hi)))
             rt (append (list (list (nth 3 a) hi) (list (nth 3 a) lo)) rt)
             i  (1+ i)))
     (setq pg (wr:cleanpts (append lf rt)))
     (if (> (length pg) 2) (list pg) nil))
    (T
     (foreach a ivs
       (setq out (cons (list (list (nth 2 a) (car a)) (list (nth 3 a) (car a))
                             (list (nth 3 a) (cadr a)) (list (nth 2 a) (cadr a)))
                       out)))
     (reverse out)))
)


;; Day chuyen xuong duoi cung (draw order: Back) bang SortentsTable (khong dung lenh COMMAND,
;; chay duoc ca khi goi trong VE NHANH). Lay cac LWPOLYLINE tao ra sau e0 tren layer lay.
(defun wr:wireback1 (e0 lay / en ed objs doc spc dict st arr)
  (setq en (if e0 (entnext e0) (entnext)))
  (while en
    (setq ed (entget en))
    (if (and (= (cdr (assoc 0 ed)) "LWPOLYLINE")
             (= (cdr (assoc 8 ed)) lay))
      (setq objs (cons (vlax-ename->vla-object en) objs)))
    (setq en (entnext en)))
  (if objs
    (progn
      (setq doc  (vla-get-ActiveDocument (vlax-get-acad-object))
            spc  (vla-get-Block (vla-get-ActiveLayout doc))
            dict (vla-GetExtensionDictionary spc)
            st   (vl-catch-all-apply 'vla-Item (list dict "ACAD_SORTENTS")))
      (if (vl-catch-all-error-p st)
        (setq st (vla-AddObject dict "ACAD_SORTENTS" "AcDbSortentsTable")))
      (setq arr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objs)))))
      (vlax-safearray-fill arr (reverse objs))
      (vla-MoveToBottom st arr)))
  T
)


(defun wr:wireback (e0 lay)
  (vl-catch-all-apply 'wr:wireback1 (list e0 lay))
)


(defun wr:inrooms (p rpolys tol)
  (vl-some '(lambda (pl) (rb:inpoly (list (car p) (cadr p)) pl tol)) rpolys)
)


;; ============================================================
;; NHA CONG CONG: 1 NHOM DAU BAO = 1 DUONG DAY LIEN TUC (khong phu thuoc hang/chuoi lien ke)
;;  - Thu tu di day: lan can gan nhat (Manhattan) + toi uu 2-opt, bat dau o dau bao goc tren-trai
;;  - Cat thanh cac vong theo dien tich / so dau toi da (can bang)
;;  - Day noi 2 dau bao lien tiep bang duong gap khuc vuong goc (di theo hang truoc)
;; ============================================================
(defun wr:md (a b) (+ (abs (- (car a) (car b))) (abs (- (cadr a) (cadr b)))))

(defun wr:sub (lst i j / out k)
  (setq k 0)
  (foreach e lst (if (and (>= k i) (<= k j)) (setq out (cons e out))) (setq k (1+ k)))
  (reverse out)
)

(defun wr:drop (lst n)
  (while (and lst (> n 0)) (setq lst (cdr lst) n (1- n)))
  lst
)


;; Dau bao xuat phat: o hang tren cung (ord D) hoac duoi cung (ord U), lay dau bao trai nhat
(defun wr:pubstart (dets dn / vx tl)
  (setq vx (apply (if (= *wr:ord* "D") 'max 'min) (mapcar 'cadr dets))
        tl (* 0.3 dn))
  (car (vl-sort (vl-remove-if-not '(lambda (d) (<= (abs (- (cadr d) vx)) tl)) dets)
                '(lambda (a b) (< (car a) (car b)))))
)


;; Lan can gan nhat tu dau bao st
(defun wr:nnorder (dets st / rest cur out best bd d)
  (setq cur st out (list st) rest (vl-remove st dets))
  (while rest
    (setq best nil bd 1e99)
    (foreach d rest
      (if (< (wr:md cur d) bd) (setq bd (wr:md cur d) best d)))
    (setq out (cons best out) cur best rest (vl-remove best rest)))
  (reverse out)
)


;; 2-opt tren duong ho (giu nguyen dau bao dau tien)
(defun wr:2opt (lst / n imp k i j a b c d old new)
  (setq n (length lst) imp T k 0)
  (while (and imp (< k 8))
    (setq imp nil k (1+ k) i 1)
    (while (< i n)
      (setq j (1+ i))
      (while (< j n)
        (setq a (nth (1- i) lst) b (nth i lst) c (nth j lst)
              d (if (< (1+ j) n) (nth (1+ j) lst))
              old (+ (wr:md a b) (if d (wr:md c d) 0.0))
              new (+ (wr:md a c) (if d (wr:md b d) 0.0)))
        (if (< new (- old 1e-6))
          (setq lst (append (wr:take lst i) (reverse (wr:sub lst i j)) (wr:drop lst (1+ j))) imp T))
        (setq j (1+ j)))
      (setq i (1+ i))))
  lst
)


;; ---- TOI UU DAY + KHONG CHONG DAY (nha cong cong) ----
;; Moi doan day (u1 v1 u2 v2) song song truc u/v duoc ghi vao *wr:pused* (dung chung cho MOI zone).
;; Khi noi 2 dau bao lien tiep, thu lan luot cac kieu gap khuc (chu L, chu Z, lech lan) va chon kieu
;; dau tien KHONG chong len day da ve va KHONG di xuyen qua dau bao khac (*wr:pall*).
;; Do dai chong len nhau cua 2 doan cung phuong, cung duong thang
(defun wr:ovl (sg tt eps / lo hi)
  (cond
    ((and (< (abs (- (nth 1 sg) (nth 3 sg))) eps) (< (abs (- (nth 1 tt) (nth 3 tt))) eps)
          (< (abs (- (nth 1 sg) (nth 1 tt))) eps))
     (setq lo (max (min (car sg) (nth 2 sg)) (min (car tt) (nth 2 tt)))
           hi (min (max (car sg) (nth 2 sg)) (max (car tt) (nth 2 tt))))
     (max 0.0 (- hi lo)))
    ((and (< (abs (- (car sg) (nth 2 sg))) eps) (< (abs (- (car tt) (nth 2 tt))) eps)
          (< (abs (- (car sg) (car tt))) eps))
     (setq lo (max (min (nth 1 sg) (nth 3 sg)) (min (nth 1 tt) (nth 3 tt)))
           hi (min (max (nth 1 sg) (nth 3 sg)) (max (nth 1 tt) (nth 3 tt))))
     (max 0.0 (- hi lo)))
    (T 0.0))
)


;; Diem h nam tren doan sg ?
(defun wr:onseg (h sg eps)
  (if (< (abs (- (nth 1 sg) (nth 3 sg))) eps)
    (and (< (abs (- (cadr h) (nth 1 sg))) eps)
         (>= (car h) (- (min (car sg) (nth 2 sg)) eps))
         (<= (car h) (+ (max (car sg) (nth 2 sg)) eps)))
    (and (< (abs (- (car h) (car sg))) eps)
         (>= (cadr h) (- (min (nth 1 sg) (nth 3 sg)) eps))
         (<= (cadr h) (+ (max (nth 1 sg) (nth 3 sg)) eps))))
)


;; Cac phuong an di day tu p den q (uu tien: thang/L theo hang -> L con lai -> Z -> lech lan)
(defun wr:pcands (p q dn / du dv eps out lane k o f m)
  (setq du (abs (- (car q) (car p))) dv (abs (- (cadr q) (cadr p))) eps (* 1e-4 dn) out nil)
  (cond
    ((or (<= du eps) (<= dv eps))
     (setq out (list (list p q)) lane (* 0.12 dn))
     (foreach k '(1 -1 2 -2 3 -3)
       (setq o (* k lane))
       (setq out (cons (if (<= dv eps)
                         (list p (list (car p) (+ (cadr p) o)) (list (car q) (+ (cadr q) o)) q)
                         (list p (list (+ (car p) o) (cadr p)) (list (+ (car q) o) (cadr q)) q))
                       out)))
     (reverse out))
    (T
     (setq out (if (>= du dv)
                 (list (list p (list (car q) (cadr p)) q) (list p (list (car p) (cadr q)) q))
                 (list (list p (list (car p) (cadr q)) q) (list p (list (car q) (cadr p)) q))))
     (foreach f '(0.5 0.25 0.75)
       (setq m (+ (car p) (* f (- (car q) (car p)))))
       (setq out (append out (list (list p (list m (cadr p)) (list m (cadr q)) q))))
       (setq m (+ (cadr p) (* f (- (cadr q) (cadr p)))))
       (setq out (append out (list (list p (list (car p) m) (list (car q) m) q)))))
     out))
)


;; Chi phi 1 phuong an c: (chi_phi do_dai_chong)
(defun wr:pcost (c p q dn / eps ln ov k a b sg u h)
  (setq eps (* 1e-3 dn) ln 0.0 ov 0.0 k 0)
  (while (< k (1- (length c)))
    (setq a (nth k c) b (nth (1+ k) c) k (1+ k)
          sg (list (car a) (cadr a) (car b) (cadr b)))
    (if (> (wr:md a b) eps)
      (progn
        (setq ln (+ ln (wr:md a b)))
        (foreach u *wr:pused* (setq ov (+ ov (wr:ovl sg u eps))))
        (foreach h *wr:pall*
          (if (and (> (wr:md h p) eps) (> (wr:md h q) eps) (wr:onseg h sg eps))
            (setq ov (+ ov (* 2.0 dn))))))))
  (list (+ ln (* 10.0 ov)) ov)
)


;; Chon phuong an: phuong an DAU TIEN khong chong; neu khong co thi lay phuong an it chong nhat
(defun wr:pbest (p q dn / cs best bc bo done c r)
  (setq cs (wr:pcands p q dn) best nil bc 1e99 bo 0.0 done nil)
  (while (and cs (not done))
    (setq c (car cs) cs (cdr cs) r (wr:pcost c p q dn))
    (cond
      ((<= (cadr r) (* 1e-3 dn)) (setq best c bo 0.0 done T))
      ((< (car r) bc) (setq bc (car r) best c bo (cadr r)))))
  (list best bo)
)


;; Or-opt: dich chuyen doan 1-3 dau bao sang vi tri khac (co the dao chieu) neu duong day ngan di.
;; Dau bao dau tien giu nguyen.
(defun wr:oropt (lst / n imp k s i seg rest a nx gain tl x y c bc bp brev rev sf sl p)
  (setq n (length lst) imp T k 0)
  (while (and imp (< k 6))
    (setq imp nil k (1+ k))
    (foreach s '(1 2 3)
      (setq i 1)
      (while (<= (+ i s) n)
        (setq seg  (wr:sub lst i (+ i s -1))
              rest (append (wr:take lst i) (wr:drop lst (+ i s)))
              a    (nth (1- i) lst)
              nx   (nth (+ i s) lst)
              gain (+ (wr:md a (car seg)) (if nx (- (wr:md (last seg) nx) (wr:md a nx)) 0.0))
              bc   1e-6 bp nil brev nil tl rest p 1)
        (while tl
          (setq x (car tl) y (cadr tl))
          (foreach rev '(nil T)
            (setq sf (if rev (last seg) (car seg))
                  sl (if rev (car seg) (last seg))
                  c  (- gain (+ (wr:md x sf) (if y (- (wr:md sl y) (wr:md x y)) 0.0))))
            (if (> c bc) (setq bc c bp p brev rev)))
          (setq tl (cdr tl) p (1+ p)))
        (if bp
          (setq lst (append (wr:take rest bp) (if brev (reverse seg) seg) (wr:drop rest bp))
                imp T)
          (setq i (1+ i))))))
  lst
)


;; Duong day (toa do u v) qua cac dau bao theo thu tu ds; ket thuc DUNG tai dau bao cuoi.
;; Moi doan duoc ghi vao *wr:pused* de cac doan sau (va cac zone sau) tranh chong len.
(defun wr:pubpath (ds dn / eps pts pp d r c k a b)
  (setq eps (* 1e-4 dn))
  (foreach d ds
    (if pp
      (progn
        (setq r (wr:pbest (list (car pp) (cadr pp)) (list (car d) (cadr d)) dn)
              c (car r))
        (if (> (cadr r) (* 1e-3 dn)) (setq *wr:pbad* (1+ *wr:pbad*)))
        (setq k 0)
        (while (< k (1- (length c)))
          (setq a (nth k c) b (nth (1+ k) c) k (1+ k))
          (if (> (wr:md a b) eps)
            (setq *wr:pused* (cons (list (car a) (cadr a) (car b) (cadr b)) *wr:pused*)))
          (setq pts (wr:add pts b eps)))))
    (if (null pp) (setq pts (wr:add pts (list (car d) (cadr d)) eps)))
    (setq pp d))
  (reverse pts)
)


;; Cat danh sach thu tu ds (dets, dien tich theo amap) thanh nhom lien tiep: moi nhom <= maxa m2 va <= maxc dau
(defun wr:pubcut (ds amap maxa maxc / tot n w nl tgt cum grp out cur ca ok a)
  (setq tot 0.0 n (length ds))
  (foreach d ds (setq tot (+ tot (max (/ (cdr (assoc (nth 5 d) amap)) maxa) (/ 1.0 maxc)))))
  (setq nl (max 1 (fix (+ tot 0.999999))) tgt (/ tot nl) cum 0.0 out nil grp 0 cur nil)
  ;; chia can bang theo trong so tich luy
  (foreach d ds
    (setq w (max (/ (cdr (assoc (nth 5 d) amap)) maxa) (/ 1.0 maxc))
          grp (min (1- nl) (fix (/ (+ cum (* 0.5 w)) tgt)))
          cum (+ cum w))
    (if (and out (= (car (car out)) grp))
      (setq out (cons (cons grp (cons d (cdr (car out)))) (cdr out)))
      (setq out (cons (list grp d) out))))
  (setq out (reverse (mapcar '(lambda (g) (reverse (cdr g))) out)))
  ;; kiem tra gioi han cung; vi pham -> chia tham lam
  (setq ok T)
  (foreach g out
    (setq a 0.0)
    (foreach d g (setq a (+ a (cdr (assoc (nth 5 d) amap)))))
    (if (or (> (length g) maxc) (and (> (length g) 1) (> a (+ maxa 1e-6)))) (setq ok nil)))
  (if ok
    out
    (progn
      (setq out nil cur nil ca 0.0)
      (foreach d ds
        (setq a (cdr (assoc (nth 5 d) amap)))
        (if (and cur (or (>= (length cur) maxc) (> (+ ca a) (+ maxa 1e-6))))
          (setq out (cons (reverse cur) out) cur nil ca 0.0))
        (setq cur (cons d cur) ca (+ ca a)))
      (if cur (setq out (cons (reverse cur) out)))
      (reverse out)))
)


;; rows (da quy dien tich tuong) -> vong day: (segs cnt ar path) ; path = duong day san (toa do u v)
(defun wr:publoops (rows dn maxa maxc / dets amap st ord grp lps ar)
  (foreach rw rows
    (setq amap (append amap (mapcar '(lambda (d a) (cons (nth 5 d) a)) (car rw) (nth 4 rw)))
          dets (append dets (car rw))))
  (if dets
    (progn
      (setq st  (wr:pubstart dets dn)
            ord (wr:nnorder dets st)
            ord (if (<= (length ord) 150) (wr:2opt (wr:oropt (wr:2opt ord))) ord))
      (foreach grp (wr:pubcut ord amap maxa maxc)
        (setq ar 0.0)
        (foreach d grp (setq ar (+ ar (cdr (assoc (nth 5 d) amap)))))
        (setq lps (cons (list (list (cons T grp)) (length grp) ar (wr:pubpath grp dn)) lps)))))
  (reverse lps)
)


;; Tu 1 tap dau bao dets (u v x y z en) -> cac VONG day. Tra ve (loops so-hang).
;;  wl = polyline tuong dung quy dien tich ; holes = polyline phong tru khoi dien tich tuong (hoac nil)
(defun wr:mkloops (dets dn tolp fm wl holes maxa maxc nm nearL tag pubp / rows nr gaps j r gd gu dv dvmed cv vcap dc lps)
  (setq rows (wr:rows dets (* dn (/ tolp 100.0))))
  (setq nr (length rows) gaps nil j 1)
  (while (< j nr)
    (setq gaps (cons (- (nth 1 (nth j rows)) (nth 1 (nth (1- j) rows))) gaps)
          j (1+ j)))
  (setq dvmed (if gaps (wr:median gaps) dn)
        cv    (* 1.5 dvmed)
        vcap  (* 2.5 dvmed)
        dc    (* 1.5 dn))
  (setq j 0 r nil)
  (foreach rw rows
    (setq gd (if (> j 0) (min cv (- (nth 1 rw) (nth 1 (nth (1- j) rows)))))
          gu (if (< j (1- nr)) (min cv (- (nth 1 (nth (1+ j) rows)) (nth 1 rw))))
          dv (cond ((and gd gu) (/ (+ gd gu) 2.0)) (gd gd) (gu gu) (T dn)))
    (setq r (cons (list (car rw) (nth 1 rw) (nth 2 rw) (nth 3 rw)
                        (wr:ars (car rw) dn dc dv fm))
                  r)
          j (1+ j)))
  (setq rows (reverse r))
  (setq *wr:holes* holes *wr:wtag* (if tag tag ""))
  (if wl (setq rows (wr:scalewall rows wl fm)))
  (setq *wr:holes* nil *wr:wtag* "")
  (if (= *wr:ord* "D") (setq rows (reverse rows)))
  (setq lps (cond
              (pubp (wr:publoops rows dn maxa maxc))
              (nm   (wr:build2 rows maxa maxc nearL vcap))
              (T    (wr:build rows maxa maxc (= *wr:turn* "L") vcap))))
  (list lps nr)
)


(defun wr:draw (hd / e0 fm maxa maxc tolp raw p ed fr ang dn ca sa dets rows nr j r gd gu dv
                     gaps dvmed cv dc vcap eps loops lay k lp segs cnt ar path pts z
                     st0 txt tp nbad wires btns bp rt nb rad e
                     paths wl tplan tname ename nname tref eref nref natt zn0 ext rot
                     tpl ob nt ne nn fullp vtxt lastp vb zlay zcol pg nm nearL brot rpolys nskb
                     rpl pub dsR dsO resO resR nrT bw nbo allb)
  (setq maxa (rb:num *wr:area*)
        maxc (fix (rb:num *wr:cnt*))
        tolp (rb:num *wr:tol*)
        fm   (cond ((= *wr:un* "mm") 0.001) ((= *wr:un* "cm") 0.01) (T 1.0)))
  ;; toa do cac dau bao
  (foreach en hd
    (setq ed (entget en)
          p  (cdr (assoc 10 ed)))
    (if (pc:ok p)
      (setq raw (cons (list (car p) (cadr p) (if (caddr p) (caddr p) 0.0) en) raw))))
  (setq raw (reverse raw))
  (setq fr  (if (< (length raw) 2)
              (list 0.0 0.0)
              (wr:frame (mapcar '(lambda (d) (list (car d) (cadr d))) raw)))
        ang (car fr)
        dn  (cadr fr))
  (if (<= dn 0.0)
    (progn
      (princ "\nKhong xac dinh duoc khoang cach giua cac dau bao (can it nhat 2 dau bao nam trong vung / polyline chua vung ve).")
      (pc:report))
    (progn
      (setq ca (cos (* ang (/ pi 180.0)))
            sa (sin (* ang (/ pi 180.0)))
            eps (* 1e-4 dn))
      ;; (u v x y z en)
      (setq dets nil)
      (foreach d raw
        (setq dets (cons (list (+ (* (car d) ca) (* (cadr d) sa))
                               (+ (* (- (car d)) sa) (* (cadr d) ca))
                               (car d) (cadr d) (caddr d) (cadddr d))
                         dets)))
      ;; hop ky thuat o tuong trai/phai: moi zone bat dau tu dau bao sat tuong, day doc lap
      (setq nm    (and (= *wr:tech* "1") (or (= *wr:side* "L") (= *wr:side* "R")))
            nearL (= *wr:side* "L"))
      ;; polyline tuong bao (wl) va tuong phong (rpl)
      (setq wl  (if (rb:regr "Wall")
                  (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
                          (rb:layerpolys (rb:regr "Wall") 3)))
            rpl (if (rb:regr "RoomWall")
                  (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
                          (rb:layerpolys (rb:regr "RoomWall") 3)))
            pub (and rpl T))
      (if (null rpl)
        (princ "\nNha cong cong: chua khai bao / khong co polyline TUONG PHONG -> noi day nhu thuong (1 tap dau bao)."))
      ;; bo nho cac doan day da ve (nha cong cong: tranh chong day giua moi zone) + vi tri moi dau bao
      (setq *wr:pused* nil *wr:pbad* 0
            *wr:pall* (mapcar '(lambda (d) (list (car d) (cadr d))) dets))
      (cond
        ;; NHA CONG CONG: dau bao trong tuong phong = 1 tap zone rieng; con lai (tuong hanh lang) = 1 tap zone rieng
        (pub
         (foreach d dets
           (if (wr:inrooms (list (nth 2 d) (nth 3 d)) rpl 1e-3)
             (setq dsR (cons d dsR))
             (setq dsO (cons d dsO))))
         (setq resO (if dsO (wr:mkloops (reverse dsO) dn tolp fm wl rpl maxa maxc nm nearL "bao " T)
                      (list nil 0))
               resR (if dsR (wr:mkloops (reverse dsR) dn tolp fm rpl nil maxa maxc nm nearL "phong " T)
                      (list nil 0))
               loops (append (car resO) (car resR))
               nr    (+ (cadr resO) (cadr resR)))
         (princ (strcat "\nNHA CONG CONG | tuong hanh lang: " (itoa (length dsO)) " dau bao -> " (itoa (length (car resO)))
                        " vong | tuong phong: " (itoa (length dsR)) " dau bao -> " (itoa (length (car resR))) " vong"))
         (princ (if (> *wr:pbad* 0)
                  (strcat "\nCanh bao: con " (itoa *wr:pbad*) " doan day khong tranh duoc chong day (mat do dau bao qua day) - kiem tra lai.")
                  "\nDay noi: khong chong day, khong xuyen qua dau bao khac.")))
        (T
         (setq resO (wr:mkloops dets dn tolp fm wl nil maxa maxc nm nearL "" nil)
               loops (car resO)
               nr    (cadr resO))))
      (princ (strcat "\nGoc huong hang: " (rtos ang 2 2) " do | so hang: " (itoa nr)
                     " | so dau bao: " (itoa (length dets))))

      (rb:ubegin)
      (rb:dscload)
      (setq e0 (entlast))
      (setq *pc:nfix* 0 *pc:nbad* 0)
      (setq lay (wr:layer) k 1 nbad 0 nt 0 ne 0 nn 0
            rot (* ang (/ pi 180.0)))
      ;; duong day (frame) cua tung vong
      (setq paths (mapcar '(lambda (lp2)
                             (cond
                               ((cadddr lp2) (cadddr lp2))          ; nha cong cong: duong day lien tuc san
                               (nm (wr:path2 (car lp2) eps (* 0.3 dn)))
                               (T  (wr:path (car lp2) (= *wr:turn* "L") eps))))
                          loops))
      ;; goc quay hop ky thuat theo phuong tuong (mat sau ap vao tuong); chinh them bang *wr:boxoff* (do)
      (setq brot (+ rot (* (/ pi 180.0)
                           (+ (cond ((= *wr:side* "L") 270.0) ((= *wr:side* "R") 90.0)
                                    ((= *wr:side* "U") 180.0) (T 0.0))
                              (if (numberp *wr:boxoff*) *wr:boxoff* 0.0)))))
      ;; ---- hop ky thuat / dien tro cuoi kenh / ghi chu: kiem tra khai bao ----
      (setq tname (rb:regr "TechBlk") ename (rb:regr "EolBlk") nname (rb:regr "NoteBlk")
            tref  (if (and (= *wr:tech* "1") tname) (rb:findblk tname))
            eref  (if (and (= *wr:eol* "1") ename) (rb:findblk ename))
            nref  (if (and tref nname) (rb:findblk nname)))
      (if (and (= *wr:tech* "1") (null tref))
        (princ "\nBo qua hop ky thuat: chua khai bao block HOP KY THUAT (PCKHAIBAO) hoac khong thay block mau trong ban ve."))
      (if (and (= *wr:eol* "1") (null eref))
        (princ "\nBo qua dien tro cuoi kenh: chua khai bao block DIEN TRO CUOI KENH (PCKHAIBAO) hoac khong thay block mau trong ban ve."))
      (if (and tref nname (null nref))
        (princ "\nKhong chen block ghi chu: khong thay block mau GHI CHU trong ban ve."))
      (if tref
        (setq ext   (/ (rb:num *wr:ext*) fm)
              wl    (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
                            (if (rb:regr "Wall") (rb:layerpolys (rb:regr "Wall") 3)))
              tplan (wr:techplan paths wl ca sa dn *wr:side* ext nm)))
      ;; khu vuc TUONG PHONG: khong ve hop ky thuat + ghi chu (diem dat hop hoac dau bao dau kenh nam trong phong)
      (setq nskb 0
            rpolys (if (rb:regr "RoomWall")
                     (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
                             (rb:layerpolys (rb:regr "RoomWall") 3))))
      (if (and tplan rpolys)
        (setq tplan (mapcar '(lambda (tp2 pth2)
                               (if (and tp2
                                        (or (wr:inrooms (wr:xy (cadr tp2) ca sa) rpolys (* 0.1 dn))
                                            (wr:inrooms (wr:xy (car pth2) ca sa) rpolys 0.0)))
                                 (progn (setq nskb (1+ nskb)) nil)
                                 tp2))
                            tplan paths)))
      (if (> nskb 0)
        (princ (strcat "\nKhong ve hop ky thuat / ghi chu cho " (itoa nskb)
                       " vong day bat dau trong khu vuc tuong phong (day van noi voi cac khu vuc khac)")))
      (if nref
        (progn
          (setq natt (wr:noteatts nname)
                zn0  (1+ (wr:maxzone nname (cadr natt) nref)))
          (if (or (null (car natt)) (null (cadr natt)))
            (princ "\nCanh bao: khong nhan duoc att DIEN TICH / VUNG trong block ghi chu - nhap ten att trong PCKHAIBAO."))))
      (foreach lp loops
        (setq segs  (car lp) cnt (cadr lp) ar (caddr lp)
              z     (nth 4 (car (cdr (car segs))))
              path  (nth (1- k) paths)
              tpl   (if tplan (nth (1- k) tplan))
              fullp (if tpl (append (car tpl) path) path)
              pts   nil)
        ;; doan keo dai tai hop ky thuat (car tpl) duoc phep ra ngoai polyline; phan day noi dau bao
        ;; (path) phai nam TRONG polyline chua vung ve (neu da chon)
        (setq pts (append (mapcar '(lambda (q) (wr:xy q ca sa)) (if tpl (car tpl)))
                          (pc:fitpath (mapcar '(lambda (q) (wr:xy q ca sa)) path))))
        (if (> (length pts) 1) (progn (wr:mkpl pts lay z) (setq wires (cons pts wires))))
        ;; hop ky thuat tai tuong + block ghi chu o diem dau doan day keo dai
        (if tpl
          (progn
            (if (wr:blkins tname tref (wr:xyz (cadr tpl) ca sa z) brot) (setq nt (1+ nt)))
            (if nref
              (progn
                (setq ob (wr:blkins nname nref (wr:xyz (caddr tpl) ca sa z) rot))
                (if ob
                  (progn
                    (setq nn (1+ nn)
                          vtxt (strcat (rtos ar 2 0) " m2"))
                    (wr:setatts ob
                      (vl-remove nil
                        (list (if (car natt)  (cons (car natt) vtxt))
                              (if (cadr natt) (cons (cadr natt) (itoa (+ zn0 nn -1)))))))))))))
        ;; dien tro cuoi kenh tai dau bao cuoi cung cua kenh
        (if (and eref path)
          (if (wr:blkins ename eref (wr:xyz (last path) ca sa z) rot) (setq ne (1+ ne))))
        (if (or (> cnt maxc) (> ar (+ maxa 1e-6))) (setq nbad (1+ nbad)))
        (princ (strcat "\n  Vong " (itoa k) ": "
                       (if (cadddr lp) "" (strcat (itoa (length segs)) " hang, "))
                       (itoa cnt) " dau bao, " (rtos ar 2 0) " m2"))
        (setq k (1+ k))
      )
      ;; ---- nut an: noi vao day gan nhat vua ve (uu tien day dau bao) ----
      ;; VUNG QUET de noi nut an: cua so quet chon (*wr:bwin*, tu VE NHANH) hoac, neu khong co,
      ;; khung bao cac dau bao dang noi mo rong 0,6 * khoang cach dau bao. Nut an NGOAI vung -> KHONG noi.
      (setq bw (if *wr:bwin*
                 *wr:bwin*
                 (list (- (apply 'min (mapcar 'car raw)) (* 0.6 dn))
                       (- (apply 'min (mapcar 'cadr raw)) (* 0.6 dn))
                       (+ (apply 'max (mapcar 'car raw)) (* 0.6 dn))
                       (+ (apply 'max (mapcar 'cadr raw)) (* 0.6 dn)))))
      (setq allb (vl-remove-if '(lambda (x) (or (member x hd) (not (dr:alive x))))
                               *wr:pbt*)
            btns (vl-remove-if-not '(lambda (x) (wr:inbox (cdr (assoc 10 (entget x))) bw)) allb)
            nbo  (- (length allb) (length btns))
            rad  (rb:num *wr:prad*)
            nb   0)
      (if (null rad) (setq rad 0.0))
      (foreach e btns
        (setq bp (cdr (assoc 10 (entget e)))
              rt (wr:btnroute (list (car bp) (cadr bp)) wires ca sa))
        (if (and rt (> (length rt) 1))
          (progn (wr:pbmk (pc:fitpath rt) rad lay (if (caddr bp) (caddr bp) 0.0))
                 (setq nb (1+ nb)))))
      (wr:wireback e0 lay)
      (rb:uend)
      (pc:report)
      (princ (strcat "\nDa ve " (itoa (length loops)) " vong day"
                     " (toi da " (itoa maxc) " dau, " (rtos maxa 2 0) " m2)."
                     (if (> nbad 0) (strcat " CANH BAO: " (itoa nbad) " vong vuot gioi han.") "")
                     (if btns (strcat " Noi " (itoa nb) "/" (itoa (length btns)) " nut an vao day gan nhat.") "")
                     (if (> nbo 0) (strcat " Bo qua " (itoa nbo) " nut an nam NGOAI vung quet.") "")))
      (if (or (> nt 0) (> ne 0))
        (princ (strcat "\nHop ky thuat: " (itoa nt)
                       " | Block ghi chu: " (itoa nn)
                       (if (and nref (> nn 0)) (strcat " (vung " (itoa zn0) " -> " (itoa (+ zn0 nn -1)) ")") "")
                       " | Dien tro cuoi kenh: " (itoa ne))))
    )
  )
)


;; ---------------- hop thoai ----------------















(defun wr:pickhd ( / ss i lst en nm)
  (princ "\nChon cac block dau bao (window/crossing), Enter de ket thuc: ")
  (setq ss (vl-catch-all-apply 'ssget (list '((0 . "INSERT")))))
  (if (or (vl-catch-all-error-p ss) (null ss))
    nil
    (progn
      (setq i 0 lst nil)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (or (null (wr:detnames))
                (member (strcase (rb:blkname en)) (wr:detnames)))
          (setq lst (cons en lst))))
      (if (null lst) (princ "\nKhong co block nao khop ten block dau bao da khai bao."))
      (reverse lst)
    )
  )
)





;; ---------------- NUT AN: noi vao day bao chay gan nhat ----------------
;; Danh sach dinh (x y bulge) cua duong gap khuc pts co bo goc ban kinh rad (rad = 0: khong bo)
(defun wr:pbvtx (pts rad / n i out p v nx d1 d2 l1 l2 cr dt th tn lim1 lim2 r tt)
  (setq n (length pts)
        out (list (list (car (car pts)) (cadr (car pts)) 0.0))
        i 1)
  (while (< i (1- n))
    (setq p (nth (1- i) pts) v (nth i pts) nx (nth (1+ i) pts)
          l1 (distance p v) l2 (distance v nx))
    (if (or (< l1 1e-9) (< l2 1e-9) (<= rad 0.0))
      (setq out (cons (list (car v) (cadr v) 0.0) out))
      (progn
        (setq d1 (list (/ (- (car v) (car p)) l1) (/ (- (cadr v) (cadr p)) l1))
              d2 (list (/ (- (car nx) (car v)) l2) (/ (- (cadr nx) (cadr v)) l2))
              cr (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2)))
              dt (+ (* (car d1) (car d2)) (* (cadr d1) (cadr d2))))
        (if (< (abs cr) 1e-6)
          (setq out (cons (list (car v) (cadr v) 0.0) out))
          (progn
            (setq th   (atan (abs cr) dt)
                  tn   (/ (sin (/ th 2.0)) (cos (/ th 2.0)))
                  lim1 (if (= i 1) l1 (/ l1 2.0))
                  lim2 (if (= i (- n 2)) l2 (/ l2 2.0))
                  r    (min rad (/ lim1 tn) (/ lim2 tn))
                  tt   (* r tn))
            (setq out (cons (list (- (car v) (* tt (car d1))) (- (cadr v) (* tt (cadr d1)))
                                  (* (if (> cr 0.0) 1.0 -1.0) (/ (sin (/ th 4.0)) (cos (/ th 4.0)))))
                            out))
            (setq out (cons (list (+ (car v) (* tt (car d2))) (+ (cadr v) (* tt (cadr d2))) 0.0)
                            out))
          )
        )
      )
    )
    (setq i (1+ i))
  )
  (reverse (cons (list (car (last pts)) (cadr (last pts)) 0.0) out))
)


(defun wr:pbmk (pts rad lay z / vs dat v)
  (setq vs  (wr:pbvtx pts rad)
        dat (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                  '(100 . "AcDbPolyline") (cons 90 (length vs)) '(70 . 0) (cons 38 z)))
  (foreach v vs
    (setq dat (append dat (list (list 10 (car v) (cadr v)) (cons 42 (caddr v))))))
  (entmake dat)
)


;; Tat ca block nut an trong ban ve theo TEN BLOCK DA KHAI BAO (registry PbBlks)
(defun wr:pbfromreg ( / s names ss i en lst)
  (if (setq s (rb:regr "PbBlks"))
    (progn
      (setq names (mapcar 'strcase (vl-remove "" (dr:split s "|"))))
      (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) i (1+ i))
            (if (member (strcase (rb:blkname en)) names)
              (setq lst (cons en lst))))))
      (reverse lst)
    )
  )
)


;; Diem p (x y) nam trong khung w = (xmin ymin xmax ymax); w = nil -> luon dung
(defun wr:inbox (p w)
  (or (null w)
      (and (<= (nth 0 w) (car p) (nth 2 w))
           (<= (nth 1 w) (cadr p) (nth 3 w))))
)


;; Duong noi tu nut an p toi day gan nhat trong wires (cac polyline day vua ve, toa do WCS).
;; Day di theo 2 phuong ca/sa (huong hang) nen duong noi luon vuong goc:
;;  - chan duong vuong goc ha tu p xuong 1 doan nam trong doan -> duong thang (ngan nhat)
;;  - neu khong co thi toi dau mut gan nhat bang duong gap khuc vuong goc
;; Tra ve danh sach diem (p ... q) hoac nil
(defun wr:btnroute (p wires ca sa / best bl w k a b l s tt q d dxv dyv cu cv ux uy cn len)
  (setq best nil bl 1e99 ux (list ca sa) uy (list (- sa) ca))
  (foreach w wires
    (setq k 0)
    (while (< k (1- (length w)))
      (setq a (nth k w) b (nth (1+ k) w) l (distance a b))
      (if (> l 1e-9)
        (progn
          (setq s  (list (/ (- (car b) (car a)) l) (/ (- (cadr b) (cadr a)) l))
                tt (+ (* (- (car p) (car a)) (car s)) (* (- (cadr p) (cadr a)) (cadr s))))
          (if (and (>= tt -1e-6) (<= tt (+ l 1e-6)))
            (progn
              (setq q (list (+ (car a) (* tt (car s))) (+ (cadr a) (* tt (cadr s))))
                    d (distance p q))
              (if (< d bl) (setq bl d best (list p q))))
            (progn
              (setq q   (if (< tt 0.0) a b)
                    dxv (- (car q) (car p))
                    dyv (- (cadr q) (cadr p))
                    cu  (+ (* dxv ca) (* dyv sa))
                    cv  (+ (* (- dxv) sa) (* dyv ca))
                    len (+ (abs cu) (abs cv)))
              (if (< len bl)
                (progn
                  ;; doan cuoi vuong goc voi doan day tai q
                  (setq cn (if (> (abs (+ (* (car s) ca) (* (cadr s) sa))) 0.7)
                             (list (+ (car p) (* cu (car ux))) (+ (cadr p) (* cu (cadr ux))))
                             (list (+ (car p) (* cv (car uy))) (+ (cadr p) (* cv (cadr uy))))))
                  (setq bl len best (list p cn q))))))))
      (setq k (1+ k))
    )
  )
  best
)


;; ============================================================
;; [B3] VE DAU BAO CHAY NHIET  (tien to hd:; dung chung bo may tinh rai voi dau bao khoi)
;;  1. MAI PHANG
;;     1.1 Dam <= 0,3 m (hoac khong dam): toi tuong <= 3,6 m ; giua cac dau <= 7,2 m ;
;;         toi diem xa nhat cua tuong <= 5,1 m
;;     1.2 Dam > 0,3 m: BO QUA dam (khong chia khoang), nhung cac k/c tren GIAM 30%
;;         (toi tuong 2,52 / giua cac dau 5,04 / diem xa nhat 3,57 m)
;;  2. MAI DOC
;;     2.1 Dam <= 0,3 m: k/c nhu 1.1; bo tri trong NOC GIO (nhon) va canh DINH MAI
;;         tuong tu dau bao khoi, nhung k/c giua cac dau va toi tuong lay nhu 1.1
;;     2.2 Dam > 0,3 m: nhu 2.1, k/c giam 30%
;;  Dam: KHONG ve / khong chia khoang. Chi can tich "Co dam > 0,3 m" trong hop thoai.
;;  Block dau bao nhiet + layer tuong/nhon/dinh mai: KHAI BAO o muc 0 (registry HBlk).
;; ============================================================
(defun hd:defaults ()
  (foreach kv (list '("mode" . "FLAT") '("un" . "mm") '("dir" . "Ngang")
                    '("mx" . "7.2") '("wall" . "3.6") '("far" . "5.1") '("rw" . "2.5")
                    '("deep" . "0") '("red" . "30")
                    '("dmin" . "0.5") '("dmax" . "1.5") '("side" . "A")
                    '("stp" . "50") '("del" . "0"))
    (if (not (assoc (car kv) *hd:p*)) (setq *hd:p* (cons kv *hd:p*))))
)


(defun hd:g (k) (cdr (assoc k *hd:p*)))


(defun hd:s (k v)
  (setq *hd:p* (if (assoc k *hd:p*)
                 (subst (cons k v) (assoc k *hd:p*) *hd:p*)
                 (cons (cons k v) *hd:p*)))
)


(defun hd:load ()
  (setq *hd:blkname* (rb:regr "HBlk")
        *hd:blk*     (rb:findblk *hd:blkname*))
)























(defun hd:setpar (kf fac stp / mx)
  (setq *rb:detm* T
        *rb:ridgew* (* fac *hd:rwm*)
        *rb:rmax* (* fac *hd:farm* kf))
  (if (= (hd:g "mode") "FLAT")
    ;; mai phang: cach tuong <= 1/2 k/c va <= wall; toi diem xa nhat <= far
    (setq mx (rb:floor (min (* fac *hd:mxm* kf) (* 2.0 fac *hd:wallm* kf)) stp)
          *rb:wmax* nil)
    ;; mai doc: cach tuong <= wall (khong gioi han 1/2 k/c)
    (setq mx (rb:floor (* fac *hd:mxm* kf) stp)
          *rb:wmax* (* fac *hd:wallm* kf))
  )
  mx
)


(defun hd:zonecalc (z mx stp tol dz rens beams / res ga gb mx2 rfar)
  ;; hanh lang nha cong cong: dau bao theo TRUC TAM (rz:axisres); khong lam duoc -> rai theo vung tu do (rz:corrres) -> rb:zone
  (setq res (if (and (= (hd:g "mode") "FLAT") (null (cdr z)) *rb:rmax* *rb:fac*)
              (rz:safe 'rz:axisres (list (car z) *rb:rooms* mx *rb:rmax* *rb:fac* beams tol) nil)))
  (if (and (null res) (= (hd:g "mode") "FLAT") *rb:rooms* (null (cdr z)) *rb:rmax* *rb:fac*)
    (setq res (rz:safe 'rz:corrres (list (car z) *rb:rooms* mx *rb:rmax* *rb:fac*) nil)))
  (if (null res) (setq res (rb:zone (car z) rens beams mx stp tol dz)))
  (if (= (hd:g "mode") "FLAT")
    (progn
      (setq rfar *rb:rmax*
            ga (rb:effmax (nth 2 res) (nth 4 res))
            gb (rb:effmax (nth 3 res) (nth 5 res)))
      (if (> (/ (sqrt (+ (* ga ga) (* gb gb))) 2.0) (+ rfar 1e-6))
        (progn
          (setq mx2 (rb:floor (/ (* 2.0 rfar) (sqrt 2.0)) stp))
          (if (< mx2 (- mx 1e-6))
            (setq res (rb:zone (car z) rens beams mx2 stp tol dz)))))))
  res
)


;; Dam bao cac bien *hd:...m* luon la so (doc lai tu *hd:p* / mac dinh neu nil)
(defun hd:ensure ( / d)
  (hd:defaults)
  (foreach kv (list (list "mx" '*hd:mxm* 7.2) (list "wall" '*hd:wallm* 3.6)
                    (list "far" '*hd:farm* 5.1) (list "rw" '*hd:rwm* 2.5)
                    (list "red" '*hd:redm* 30.0) (list "dmin" '*hd:dminm* 0.5)
                    (list "dmax" '*hd:dmaxm* 1.5) (list "stp" '*hd:stpm* 50.0))
    (if (not (numberp (eval (cadr kv))))
      (set (cadr kv)
           (cond ((and (hd:g (car kv)) (rb:num (hd:g (car kv)))))
                 (T (caddr kv))))))
  T
)


(defun hd:run ( / fac mx stp tol walls beams rens zones z res lst all skp cnt n zi
                  p1 p2 dirv bpt zz base tp nw apx wz dz ap kf nred slope hb zl zp dd rwalls rpolys q hallz hl)
  (setq fac (cond ((= (hd:g "un") "mm") 1000.0) ((= (hd:g "un") "cm") 100.0) (T 1.0)))
  (rb:dscmsg)
  (setq *rb:step* "doc thong so dau nhiet")
  (hd:ensure)
  (setq *rb:rooms* nil)
  (setq stp (* (/ fac 1000.0) *hd:stpm*)
        tol (* stp 0.02)
        dd  (max (* (/ fac 1000.0) *hd:stpm*) (* 0.5 fac))
        slope (= (hd:g "mode") "SLOPE")
        *rb:mode* (hd:g "mode")
        *rb:d* (hd:g "dir")
        hb (= (hd:g "deep") "1")
        kf (- 1.0 (/ *hd:redm* 100.0)))
  (setq mx (hd:setpar 1.0 fac stp))

  ;; dinh mai (mai doc)
  (setq *rb:fac* fac apx nil *rb:apexz* nil *rb:ainfo* nil)
  (princ (strcat "\n== DAU BAO NHIET: " (if slope "MAI DOC" "MAI PHANG (khong dung layer dinh mai/noc gio kieu mai doc)") " =="))
  (if (and slope (null *rb:la*))
    (princ "\n[!] Mai doc nhung CHUA khai bao layer DINH MAI (muc 0. Khai bao) -> rai theo quy tac thuong."))
  (if (and slope *rb:la*)
    (progn
      (vl-catch-all-apply 'pc:nestmake (list *rb:la* *rb:win*))
      (setq apx (rb:apexlist)
            *rb:dmin* (* fac *hd:dminm*)
            *rb:dmax* (* fac *hd:dmaxm*)
            *rb:aside* (hd:g "side"))
      (princ (strcat "\n[fix v4] Dinh mai: " (itoa (length apx)) " duong tren layer " *rb:la*))))

  (setq walls (pc:pubzone (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))   ; tuong bao da bi bo qua o pc:wallset
        rens  (if *rb:lr* (rb:winfilter (rb:layerpolys *rb:lr* 2) "c")))
  (setq nw (length walls) nred 0)
  (setq rwalls (if (rb:regr "RoomWall") (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c"))
        rwalls (rb:dedupzones rwalls fac tol)      ; bo polyline trung / long nhau (giu polyline lon nhat)
        walls  (rb:dedupzones walls fac tol)
        rwalls (rz:dropthin rwalls (* 1.5 (rz:gapw fac)))
        walls  (rz:dropthin walls (* 1.5 (rz:gapw fac)))
        rpolys (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2))) rwalls)
        walls  (append rwalls walls)
        nw     (length walls))
  (if hb (princ (strcat "\nCo dam > 0,3 m: giam " (rtos *hd:redm* 2 0) "% khoang cach (bo qua dam).")))

  ;; phuong bo tri "Chon 2 diem"
  (setq dirv nil)
  (if (= *rb:d* "Chon")
    (progn
      (setq p1 (getpoint "\nDiem dau cua phuong mai: "))
      (setq p2 (if p1 (getpoint p1 "\nDiem cuoi cua phuong mai: ")))
      (if (and p1 p2)
        (progn
          (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
          (setq dirv (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1))))))))

  (setq zones nil)
  (foreach z walls (setq zones (cons (cons z (if (member z rwalls) T nil)) zones)))
  (setq zones (reverse zones))

  (setq hallz (vl-remove-if '(lambda (e) (member e rwalls)) walls))
  (setq all nil skp 0 zi 0 *rz:axpend* nil *rz:axdone* nil *rz:hallz* hallz)
  (foreach z zones
    (setq zi (1+ zi) *rz:axdone* nil)
    (setq *rb:step* (strcat "tinh vung " (itoa zi)))
    (setq *rb:apexz* nil *rb:ainfo* nil dz dirv)
    (if apx
      (progn
        (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts (car z))))
        (foreach ap apx
          (foreach cp (rb:apexclip ap wz tol) (setq *rb:apexz* (cons cp *rb:apexz*))))
        (if *rb:apexz* (setq dz (rb:apexdir *rb:apexz*)))))
    ;; tinh voi k/c chuan
    (setq mx (hd:setpar 1.0 fac stp))
    (if hb
      (progn
        (setq mx (hd:setpar kf fac stp))
        (setq nred (1+ nred))))
    ;; lo cua khu: phong (+ khung hanh lang long ben trong, nha cong cong) -> hanh lang vong chi con dai ~3 m
    (setq hl (if (cdr z) nil (if (not slope) (rz:nestholes (car z) hallz rpolys) rpolys)))
    (setq *rb:rooms* hl)
    (setq res (hd:zonecalc z mx stp tol dz rens nil))
    (setq *rb:rooms* nil)
    (if (and slope apx (null *rb:apexz*))
      (princ (strcat "\n[!] Vung " (itoa zi) ": khong co duong dinh mai nam trong vung nay.")))
    (if (and slope *rb:apexz* (null *rb:ainfo*))
      (princ (strcat "\n[!] Vung " (itoa zi) ": co dinh mai nhung KHONG chon duoc hang dau bao cach dinh "
                     (rtos *hd:dminm* 2 2) "-" (rtos *hd:dmaxm* 2 2) " m -> rai theo quy tac thuong.")))
    (setq lst (pc:filtpts (rz:drop (car res) (cdr z) hl tol)))
    (if (and (not slope) (cdr z) (> (length lst) 1))
      (progn
        (setq wz (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:wpts (car z))))
        (if (setq q (rb:det1 wz mx *rb:rmax*))
          (setq lst (list q)))))
    (if (and (not slope) lst (not (nth 10 res)))
      (progn
        (setq wz (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:wpts (car z))))
        (if (and *rb:rmax* (> (length lst) 1) (> (if (nth 8 res) (nth 8 res) 1) 1))
          (setq lst (rz:safe 'rb:detprune (list lst wz mx *rb:rmax* hl) lst)))
        (setq lst (rz:safe 'rz:wallfix (list lst wz hl (* fac 0.1) (rz:gapw fac)) lst))))
    ;; nha cong cong: kiem tra phu hanh lang (hanh lang vong...) - them dau cho chua phu
    (if (and (not slope) *rb:rmax* (not (cdr z)) (not *rz:axdone*))
      (setq lst (rz:safe 'rz:patch (list lst (car z) walls rpolys mx *rb:rmax* fac) lst)))
    (setq n 0 zp nil)
    (foreach q lst
      (if (not (or (rb:near all q dd) (dm:exist q *hd:blk* dd)))
        (setq all (cons q all) n (1+ n) zp (cons q zp))))
    (setq zl (cons (list (if (and dz (> (distance '(0.0 0.0) (list (car dz) (cadr dz))) 1e-9)) dz nil) zp (car z)) zl))
    (setq skp (+ skp (cadr res)))
    (princ (strcat "\n[" (itoa zi) "/" (itoa (length zones)) " VUNG] " (itoa n) " dau bao nhiet | "
                   (itoa (length (nth 3 res))) " hang x " (itoa (length (nth 2 res)))
                   " | k/c trong hang: " (rb:gaps (nth 2 res))
                   "| k/c giua hang: " (rb:gaps (nth 3 res))
                   (if (nth 6 res) "| co noc gio" "")
                   (if hb
                     (strcat "| dam > 0,3 m: GIAM "
                             (rtos *hd:redm* 2 0) "% k/c (toi da " (rtos (/ mx fac) 2 2)
                             " m, toi tuong " (rtos (* *hd:wallm* kf) 2 2) " m, xa nhat "
                             (rtos (* *hd:farm* kf) 2 2) " m)")
                     "")
                   (if *rb:ainfo*
                     (strcat "| dinh mai: ben "
                             (cond ((= (car *rb:ainfo*) "L") (if (= (nth 2 *rb:ainfo*) "Ngang") "tren" "trai"))
                                   (T (if (= (nth 2 *rb:ainfo*) "Ngang") "duoi" "phai")))
                             ", cach " (rtos (/ (cadr *rb:ainfo*) *rb:fac*) 2 2) " m")
                     "")
                   (if (and (nth 8 res) (> (nth 8 res) 1))
                     (strcat "| vung khong chu nhat -> cat luoi " (itoa (nth 8 res)) " o") "")
                   (if (nth 9 res)
                     (strcat "| vung co canh xien, bo sung " (itoa (nth 9 res)) " dau") ""))))

  (setq *rz:axpend* nil) ;; PCBC: KHONG ve duong truc hanh lang (do, net dut) - bo danh sach truc cho ve
  (if (null all)
    (princ "\nKhong co vi tri dau bao nao.")
    (progn
      (setq bpt (trans (cdr (assoc 10 (entget *hd:blk*))) *hd:blk* 0)
            zz  (caddr bpt))
      (setq lst (mapcar '(lambda (q) (list (car q) (cadr q) zz)) (reverse all)))
      (setq *rb:step* "rai block")
      (setq oldos (getvar "OSMODE") oldcm (getvar "CMDECHO"))
      (setq oldcpm (vl-catch-all-apply 'getvar (list "COPYMODE")))
      (if (vl-catch-all-error-p oldcpm)
        (setq oldcpm nil)
        (setvar "COPYMODE" 1))
      (setvar "CMDECHO" 0)
      (setvar "OSMODE" 0)
      (rb:ubegin)
      (setq undo T cnt 0)
      (setq base (trans bpt 0 1))
      (foreach tp lst
        (command "_.copy" *hd:blk* "" "_non" base "_non" (trans tp 0 1))
        (rb:applysc (entlast))
        (setq cnt (1+ cnt)))
      (if (= (hd:g "del") "1") (entdel *hd:blk*))
      (rb:uend)
      (setq undo nil)
      (setvar "OSMODE" oldos)
      (setvar "CMDECHO" oldcm)
      (if oldcpm (setvar "COPYMODE" oldcpm))
      (setq oldos nil oldcm nil oldcpm nil)
      ;; (dim khoang cach: da tach ra lenh PCDIM)
      (princ (strcat "\nDa rai " (itoa cnt) " dau bao nhiet trong " (itoa nw) " vung tuong ("
                     (if slope "mai doc" "mai phang") ")"
                     
                     (if (> nred 0) (strcat ", " (itoa nred) " vung giam " (rtos *hd:redm* 2 0) "% k/c") "")
                     "."))
      (if (> skp 0) (princ (strcat "\nBo qua " (itoa skp) " vi tri nam ngoai vung.")))
      (pc:report)
    ))
  (princ)
)





;; ============================================================
;; [D] VE CHUONG / DEN / NUT AN GAN CUA  (tien to dr:)
;;  - Chon cac block chuong, den, nut an (theo THU TU bo tri) + layer CUA THOAT NAN (polyline cua)
;;  - Moi cua: dat 1 CUM block o 1 GOC cua (duoi-phai / duoi-trai / tren-phai /
;;    tren-trai), cum xep thanh luoi N cot, lan luot theo thu tu da chon,
;;    cum nam NGOAI cua, bat dau tu goc cua (nhu hinh mau: ben phai, phia duoi cua)
;;  - Che do TU DONG: thu lan luot 4 goc, chon goc dau tien co tam cum nam TRONG
;;    khu vuc tuong (layer tuong da khai bao) va khong de len cua khac
;;  - Bo qua cua da co block mau o gan (chinh la cua mau ban da dat tay)
;;  - BO SUNG DOC BIEN TUONG: moi cua la 1 diem moc tren bien (chu vi) polyline tuong; neu
;;    k/c do doc bien tuong giua 2 moc ke nhau > k/c toi da thi chen them chuong / den
;;    (chia deu, nam trong tuong, cach tuong 1 khoang). Block bo sung chon rieng, khong chon
;;    thi dung chinh cac block cua cum.
;;  - XOAY THEO PHUONG CUA / TUONG: cua (hoac tuong) dung -> block tu xoay 90 do (doc theo
;;    chieu doc, nhu chu CUA); cua ngang giu nguyen. Co the tat bang tuy chon.
;;  - SAT TUONG: trong cum, block duoc can sat ve phia goc cua (cham tuong); block bo sung
;;    cham sat tuong (cach tuong = 0 mac dinh) theo kich thuoc tung block.
;;  - Copy bang vla-copy nen giu thuoc tinh / dynamic block
;; ============================================================
(defun dr:defaults ()
  (if (null *rb:un*)     (setq *rb:un* "mm"))
  (if (null *dr:cols*)   (setq *dr:cols* "2"))
  (if (null *dr:off*)    (setq *dr:off* "0"))
  (if (null *dr:gap*)    (setq *dr:gap* "0"))
  (if (null *dr:corner*) (setq *dr:corner* "BR"))
  (if (null *dr:skip*)   (setq *dr:skip* "1"))
  (if (null *dr:del*)    (setq *dr:del* "0"))
  (if (null *dr:sup*)    (setq *dr:sup* "1"))
  (if (null *dr:max*)    (setq *dr:max* "45"))
  (if (null *dr:sin*)    (setq *dr:sin* "0"))
  (if (null *dr:rot*)    (setq *dr:rot* "1"))
)


;; ename con song (chua bi xoa)?
(defun dr:alive (en / r)
  (and en (= (type en) 'ENAME)
       (not (vl-catch-all-error-p (setq r (vl-catch-all-apply 'entget (list en)))))
       r
       (not (vl-catch-all-error-p
              (setq r (vl-catch-all-apply 'vlax-erased-p (list (vlax-ename->vla-object en))))))
       (not r))
)

(defun dr:loadblks (key / s lst nm en)
  (if (setq s (rb:regr key))
    (foreach nm (dr:split s "|")
      (if (and (/= nm "") (setq en (rb:findblk nm)))
        (setq lst (cons en lst)))))
  (reverse lst)
)







;; Hop bao (x0 y0 x1 y1) cua block (nil neu khong lay duoc)
(defun dr:bbox (en / obj mn mx r)
  (setq obj (vlax-ename->vla-object en))
  (setq r (vl-catch-all-apply
            '(lambda () (vla-getboundingbox obj 'mn 'mx))))
  (if (vl-catch-all-error-p r)
    nil
    (progn
      (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
      (list (car mn) (cadr mn) (car mx) (cadr mx))))
)


;; Hop bao (x0 y0 x1 y1) cua polyline cua
(defun dr:doorbox (en / pts)
  (setq pts (rb:polypts en))
  (list (apply 'min (mapcar 'car pts))  (apply 'min (mapcar 'cadr pts))
        (apply 'max (mapcar 'car pts))  (apply 'max (mapcar 'cadr pts)))
)


;; Goc cua: (cx cy sx sy), sx/sy = huong cum di ra phia ngoai goc
(defun dr:corner (bx code)
  (cond
    ((= code "BR") (list (nth 2 bx) (nth 1 bx)  1.0 -1.0))
    ((= code "BL") (list (nth 0 bx) (nth 1 bx) -1.0 -1.0))
    ((= code "TR") (list (nth 2 bx) (nth 3 bx)  1.0  1.0))
    (T             (list (nth 0 bx) (nth 3 bx) -1.0  1.0)))
)


;; Cum block tai goc (cx cy), huong (sx sy), cach goc off; ws/hs = kich thuoc tung block
;; (da xoay); o luoi = max; moi block CAN SAT ve phia goc cua (cham tuong).
;; *dr:tr* = T (cua DUNG, nam doc theo phuong Y): cac block xep thanh COT doc theo
;; phuong cua / tuong (truc Y), cac hang di ra theo truc X; nil (cua ngang): nguoc lai.
;; Tra ve (hop-bao-cum . danh-sach-tam-tung-block)
(defun dr:cluster (cx cy sx sy off ws hs gap ncol nrow n / pw ph i c r cs ax bx ay by)
  (setq pw (apply 'max ws) ph (apply 'max hs) cs nil i 0)
  (repeat n
    (setq c (rem i ncol) r (/ i ncol))
    (if *dr:tr*
      (setq cs (cons (list (+ cx (* sx (+ off (* r (+ pw gap)) (/ (nth i ws) 2.0))))
                           (+ cy (* sy (+ off (* c (+ ph gap)) (/ (nth i hs) 2.0)))))
                     cs))
      (setq cs (cons (list (+ cx (* sx (+ off (* c (+ pw gap)) (/ (nth i ws) 2.0))))
                           (+ cy (* sy (+ off (* r (+ ph gap)) (/ (nth i hs) 2.0)))))
                     cs)))
    (setq i (1+ i)))
  (setq ax (+ cx (* sx off))
        ay (+ cy (* sy off)))
  (if *dr:tr*
    (setq bx (+ cx (* sx (+ off (* nrow pw) (* (1- nrow) gap))))
          by (+ cy (* sy (+ off (* ncol ph) (* (1- ncol) gap)))))
    (setq bx (+ cx (* sx (+ off (* ncol pw) (* (1- ncol) gap))))
          by (+ cy (* sy (+ off (* nrow ph) (* (1- nrow) gap))))))
  (cons (list (min ax bx) (min ay by) (max ax bx) (max ay by)) (reverse cs))
)


;; Chon goc dat cum block cho 1 cua. Cum phai nam TRON TRONG tuong cua cua: 4 goc + tam
;; hop bao cum deu trong da giac tuong (da giac ma cua nam tren bien cua no); cum nam ngoai
;; tuong la sai. code = "AUTO" (thu BR BL TR TL) hoac 1 goc co dinh (uu tien goc do, chi doi
;; sang goc khac khi goc do dat cum ra ngoai tuong). AUTO con tranh cum de len cua khac.
(defun dr:pickcorner (bx ws hs off gap ncol nrow n tol dbs polys fac2 code
                      / dw dh thr c cps cands best bv cand cl cb ok1 sc val pts)
  (setq dw  (- (nth 2 bx) (nth 0 bx))
        dh  (- (nth 3 bx) (nth 1 bx))
        thr (max (min dw dh) (* 300.0 fac2))
        c   (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (/ (+ (nth 1 bx) (nth 3 bx)) 2.0))
        cps (vl-remove-if-not '(lambda (pl) (<= (dr:perdist pl c) thr)) polys))
  (if (null cps) (setq cps polys))
  (setq cands (if (= code "AUTO")
                '("BR" "BL" "TR" "TL")
                (cons code (vl-remove code '("BR" "BL" "TR" "TL"))))
        best nil bv -1.0)
  (foreach cand cands
    (setq cl  (dr:corner bx cand)
          cb  (car (dr:cluster (nth 0 cl) (nth 1 cl) (nth 2 cl) (nth 3 cl)
                               off ws hs gap ncol nrow n))
          ok1 (not (vl-some '(lambda (d) (dr:boxhit cb d tol)) dbs))
          pts (list (list (car cb) (cadr cb)) (list (nth 2 cb) (cadr cb))
                    (list (nth 2 cb) (nth 3 cb)) (list (car cb) (nth 3 cb))
                    (list (/ (+ (car cb) (nth 2 cb)) 2.0) (/ (+ (cadr cb) (nth 3 cb)) 2.0)))
          sc  (if cps
                (apply 'max
                       (mapcar '(lambda (pl)
                                  (length (vl-remove-if-not
                                            '(lambda (p) (rb:inpoly p pl fac2)) pts)))
                               cps))
                5)
          val (+ (if (and ok1 (= code "AUTO")) 20000.0 0.0)
                 (if (= sc 5) 10000.0 0.0)
                 (* 10.0 sc)))
    (if (> val bv) (setq bv val best cand)))
  best
)


;; Goc phia NGOAI cua (doi xung qua tuong) cua goc `code` dang dung cho cum trong nha:
;; cua nam ngang (rong >= cao) -> doi B<->T ; cua dung -> doi R<->L. Giu nguyen phia doc theo tuong.
(defun dr:outcode (bx code / horiz r1 r2)
  (setq horiz (>= (- (nth 2 bx) (nth 0 bx)) (- (nth 3 bx) (nth 1 bx)))
        r1 (substr code 1 1)
        r2 (substr code 2 1))
  (if horiz
    (setq r1 (if (= r1 "B") "T" "B"))
    (setq r2 (if (= r2 "R") "L" "R")))
  (strcat r1 r2)
)


;; 2 hop bao co chong len nhau khong (tru dung sai tol)
(defun dr:boxhit (a b tol)
  (and (< (+ (car a) tol) (nth 2 b))  (> (- (nth 2 a) tol) (car b))
       (< (+ (cadr a) tol) (nth 3 b)) (> (- (nth 3 a) tol) (cadr b)))
)


;; Kich thuoc + tam hop bao tung block: ((w h cx cy) ...)
(defun dr:measure (bks fac2 / lst e b x r)
  (foreach e bks
    (setq r (rb:sratio e))
    (setq b (dr:bbox e))
    (if (null b)
      (setq x (cdr (assoc 10 (entget e)))
            b (list (- (car x) (* 150.0 fac2)) (- (cadr x) (* 150.0 fac2))
                    (+ (car x) (* 150.0 fac2)) (+ (cadr x) (* 150.0 fac2)))))
    ;; kich thuoc sau khi scale theo ti le ban ve (tam hop bao giu nguyen)
    (setq lst (cons (list (* r (- (nth 2 b) (car b))) (* r (- (nth 3 b) (cadr b)))
                          (/ (+ (car b) (nth 2 b)) 2.0) (/ (+ (cadr b) (nth 3 b)) 2.0))
                    lst)))
  (reverse lst)
)


;; Goc (rad) quy ve (-90, 90] do; goc gan 0 / 90 thi lam tron chinh xac
(defun dr:norm (ang)
  (while (> ang (+ (/ pi 2.0) 1e-6)) (setq ang (- ang pi)))
  (while (<= ang (+ (/ pi -2.0) 1e-6)) (setq ang (+ ang pi)))
  (cond ((< (abs ang) 1e-3) 0.0)
        ((< (abs (- ang (/ pi 2.0))) 1e-3) (/ pi 2.0))
        (T ang))
)


;; Goc phuong cua = canh dai nhat cua polyline cua
(defun dr:doorang (en / pts a b l bl best)
  (setq pts (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts en))
        a (last pts) bl -1.0 best (list 1.0 0.0))
  (foreach b pts
    (setq l (distance a b))
    (if (> l bl) (setq bl l best (list (- (car b) (car a)) (- (cadr b) (cadr a)))))
    (setq a b))
  (dr:norm (atan (cadr best) (car best)))
)


;; Kich thuoc hop bao cua block w x h sau khi xoay goc a
(defun dr:rdim (w h a)
  (list (+ (* w (abs (cos a))) (* h (abs (sin a))))
        (+ (* w (abs (sin a))) (* h (abs (cos a)))))
)


;; Copy block e: tam hop bao p1 -> p2, roi xoay them goc ang (rad) quanh p2. T neu thanh cong
(defun dr:copyto (e p1 p2 ang / nobj r zz)
  (setq nobj (vl-catch-all-apply 'vla-copy (list (vlax-ename->vla-object e))))
  (and (not (vl-catch-all-error-p nobj))
       (not (vl-catch-all-error-p
              (vl-catch-all-apply 'vla-move
                (list nobj
                      (vlax-3d-point (list (car p1) (cadr p1) 0.0))
                      (vlax-3d-point (list (car p2) (cadr p2) 0.0))))))
       ;; scale theo ti le ban ve, quanh TAM hop bao (p2) de cum van can dung
       (progn
         (setq r (rb:sratio e))
         (or (< (abs (- r 1.0)) 1e-9)
             (progn
               (setq zz (caddr (cdr (assoc 10 (entget (vlax-vla-object->ename nobj))))))
               (not (vl-catch-all-error-p
                      (vl-catch-all-apply 'vla-scaleentity
                        (list nobj (vlax-3d-point (list (car p2) (cadr p2) (if zz zz 0.0))) r)))))))
       (or (< (abs ang) 1e-6)
           (not (vl-catch-all-error-p
                  (vl-catch-all-apply 'vla-rotate
                    (list nobj (vlax-3d-point (list (car p2) (cadr p2) 0.0)) ang))))))
)


;; Diem tai khoang cach s doc chu vi cl (da dong) + vector tiep tuyen don vi: (diem tiep-tuyen)
(defun dr:edgeat (cl cum s / k n a b l)
  (setq n (length cl) k 0)
  (while (and (< k (- n 2)) (> s (nth (1+ k) cum))) (setq k (1+ k)))
  (setq a (nth k cl) b (nth (1+ k) cl) l (distance a b))
  (list (np:ptat cl cum s)
        (if (< l 1e-9)
          (list 1.0 0.0)
          (list (/ (- (car b) (car a)) l) (/ (- (cadr b) (cadr a)) l))))
)


;; Cac diem BO SUNG doc bien tuong: dcs = cac diem moc (tam cua) nam tren tuong nay,
;; mx = k/c toi da doc bien. Hai moc ke nhau (tinh vong quanh chu vi) cach nhau g > mx
;; thi chen them (ceil(g/mx)-1) diem chia deu. Tra ve ((diem tiep-tuyen) ...)
(defun dr:supp (pts dcs mx / cl cum tot ss c a b g n i k s out)
  (setq cl (append pts (list (car pts)))
        cum (np:cum cl) tot (last cum) ss nil out nil)
  (foreach c dcs
    (setq ss (cons (cadr (np:closest c cl cum)) ss)))
  (setq ss (vl-sort ss '<))
  (if ss
    (progn
      (setq k 0)
      (while (< k (length ss))
        (setq a (nth k ss)
              b (if (< (1+ k) (length ss)) (nth (1+ k) ss) (+ (car ss) tot))
              g (- b a))
        (if (> g (+ mx 1e-6))
          (progn
            (setq n (1- (fix (rb:ceil (/ g mx) 1.0))) i 1)
            (repeat n
              (setq s (+ a (* i (/ g (1+ n)))))
              (if (>= s tot) (setq s (- s tot)))
              (setq out (cons (dr:edgeat cl cum s) out))
              (setq i (1+ i)))))
        (setq k (1+ k)))))
  (reverse out)
)


;; ---------------- hop thoai ----------------












;; ---------------- thuc hien ----------------

;; Bo cac cua trung nhau (cung 1 cua ve 2 lan / nhieu polyline): giu cua dau, bo cua co tam cach < d
(defun dr:undup (doors d / keep cs bx c)
  (foreach e doors
    (setq bx (dr:doorbox e)
          c  (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (/ (+ (nth 1 bx) (nth 3 bx)) 2.0)))
    (if (not (rb:near cs c d))
      (setq keep (cons e keep) cs (cons c cs))))
  (reverse keep)
)


;; [FIX] Goc tham chieu cua block mau = GOC XOAY THAT cua INSERT mau (nhom 50), quy ve (-90,90].
;; Copy quay = goc cua dich - goc tham chieu  => block mau dat tay o tu the nao cung ra dung huong
;; (cua ngang -> block thang; cua dung -> block xoay 90). (doors giu lai de tuong thich)
(defun dr:refang (e doors / r)
  (setq r (cdr (assoc 50 (entget e))))
  (if (numberp r) (dr:norm r) 0.0)
)


(defun dr:run ( / fac fac2 off gap ncol nrow n bks bm cbs x m tol doors dbs walls polys ex
                  dn bx a code cand cl res cb cs ok1 ok2 first1 found i ti e c d ws hs pw ph rd
                  sbks sm scb sn mx sinw dcs thr dw dh pl sp pt tn ta ra u v q k cnt nerr nskip nd nsup
                  dm total acc w h obks nob ncolo nrowo om ocbs ows ohs ocode ocl ores ocs nout
                  ndup dd0 placed skipd bsk bdk ddx ddy ddk bx2 dn2 amax ex0 rr0 c0 d0 r0 ndn ba sa0 oa k0)
  (rb:dscmsg)
  (setq fac  (cond ((= *rb:un* "mm") 1000.0) ((= *rb:un* "cm") 100.0) (T 1.0))
        fac2 (/ fac 1000.0)
        off  (* fac2 (rb:num *dr:off*))
        gap  (* fac2 (rb:num *dr:gap*))
        bks  (vl-remove-if-not 'dr:alive *dr:blks*)
        n    (length bks)
        ncol (min (max 1 (fix (rb:num *dr:cols*))) n)
        nrow (/ (+ n ncol -1) ncol))
  (setq bm  (dr:measure bks fac2)
        cbs (mapcar '(lambda (x) (list (nth 2 x) (nth 3 x))) bm))
  ;; block bo sung (khong chon = dung chinh cac block cua cum)
  (setq sbks (vl-remove-if-not 'dr:alive *dr:sblks*))
  (if (null sbks) (setq sbks bks))
  (setq sm  (dr:measure sbks fac2)
        scb (mapcar '(lambda (x) (list (nth 2 x) (nth 3 x))) sm)
        sn  (length sbks))
  ;; block dat NGOAI cua (khong chon = khong dat)
  (setq obks (vl-remove-if-not 'dr:alive *dr:oblks*)
        nob  (length obks)
        ncolo (if (> nob 0) (min ncol nob) 1)
        nrowo (if (> nob 0) (/ (+ nob ncolo -1) ncolo) 1)
        om   (dr:measure obks fac2)
        ocbs (mapcar '(lambda (x) (list (nth 2 x) (nth 3 x))) om)
        nout 0)
  ;; cua + tuong
  (setq doors (dr:undup (rb:winfilter (rb:layerpolys *rb:ld* 3) "c") (* 0.3 fac))
        dbs   (mapcar 'dr:doorbox doors)
        walls (append (if *rb:lw* (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))
                      (if (rb:regr "RoomWall") (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c")))
        polys (mapcar '(lambda (e)
                         (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts e)))
                      walls))
  (princ (strcat "\nCua: " (itoa (length dbs)) " | block: " (itoa n)
                 " | " (itoa ncol) " cot x " (itoa nrow) " hang"))
  ;; [DEBUG] in du lieu that cua dau + cua cuoi (de tim loi toa do (0,0) khi layer nam trong block)
  (if doors
    (foreach dn (list (car doors) (last doors))
      (princ (vl-catch-all-apply 'strcat
        (list (strcat "\n  [DEBUG cua] layer=" (vl-princ-to-string (cdr (assoc 8 (entget dn))))
                      " | loai=" (vl-princ-to-string (cdr (assoc 0 (entget dn))))
                      " | song=" (vl-princ-to-string (dr:alive dn))
                      " | ban-sao-tam=" (if (assoc -3 (entget dn '("PC_NEST"))) "CO" "KHONG")
                      " | pts=" (vl-princ-to-string (rb:polypts dn))))))))
  (princ (strcat "\n  [DEBUG] nestdone=" (vl-princ-to-string *pc:nestdone*)
                 " | win=" (vl-princ-to-string *rb:win*)
                 " | layer cua=" (vl-princ-to-string *rb:ld*)))
  (setq cnt 0 nerr 0 nskip 0 nd 0 nsup 0 ndup 0 placed nil
        dd0 (* 0.3 fac))
  (setq *rb:step* "ve chuong den nut an")
  (rb:ubegin)
  (setq undo T)
  (setq ba  (mapcar '(lambda (e) (if (= *dr:rot* "1") (dr:refang e doors) 0.0)) bks)
        sa0 (mapcar '(lambda (e) (if (= *dr:rot* "1") (dr:refang e doors) 0.0)) sbks)
        oa  (mapcar '(lambda (e) (if (= *dr:rot* "1") (dr:refang e doors) 0.0)) obks))
  ;; ---- [FIX] CUA MAU: moi block mau CHI loai tru 1 cua gan no nhat (khong loai ca nhom cua) ----
  ;; Ban cu dung ban kinh `ex` tinh theo kich thuoc DA NHAN ti le ban ve (vd x100) -> block mau
  ;; scale 1 bi coi la khong lo => MOI cua deu nam trong `ex` => bo qua het (ve 0 block).
  ;; Nay: ban kinh tinh theo kich thuoc THAT cua block mau (chia lai he so ti le), va moi mau chi
  ;; gan voi cua gan nhat.
  (setq skipd nil)
  (if (and (= *dr:skip* "1") doors cbs)
    (progn
      (setq amax 0.0 rr0 bks)
      (foreach m bm
        (setq amax (max amax (/ (max (car m) (cadr m)) (max 1e-9 (rb:sratio (car rr0)))))
              rr0 (cdr rr0)))
      (setq ex0 (+ off (* (+ ncol nrow) (+ amax gap)) (* 0.5 amax)))
      (foreach c cbs
        (setq bsk nil bdk 1e99)
        (foreach dn2 doors
          (setq bx2 (dr:doorbox dn2)
                ddx (max 0.0 (- (nth 0 bx2) (car c))  (- (car c)  (nth 2 bx2)))
                ddy (max 0.0 (- (nth 1 bx2) (cadr c)) (- (cadr c) (nth 3 bx2)))
                ddk (sqrt (+ (* ddx ddx) (* ddy ddy))))
          (if (< ddk bdk) (setq bdk ddk bsk dn2)))
        (if (and bsk (<= bdk ex0) (not (member bsk skipd)))
          (setq skipd (cons bsk skipd))))))
  ;; ---- (1) cum block tai tung cua ----
  (setq ndn 0)
  (foreach dn doors
    (setq bx (dr:doorbox dn)
          a  (if (= *dr:rot* "1") (dr:doorang dn) 0.0)
          ws nil hs nil)
    (setq k0 0)
    (foreach m bm
      (setq rd (dr:rdim (car m) (cadr m) (- a (nth k0 ba)))
            ws (cons (car rd) ws) hs (cons (cadr rd) hs)
            k0 (1+ k0)))
    (setq ws (reverse ws) hs (reverse hs)
          pw (apply 'max ws) ph (apply 'max hs)
          tol (* 0.02 (min pw ph))
          ;; cua dung (cao > rong): cum rai doc theo tuong (truc Y)
          *dr:tr* (< (- (nth 2 bx) (nth 0 bx)) (- (nth 3 bx) (nth 1 bx)))
          ex (+ off
                (max (+ (* ncol pw) (* (1- ncol) gap)) (+ (* nrow ph) (* (1- nrow) gap))
                     (+ (* nrow pw) (* (1- nrow) gap)) (+ (* ncol ph) (* (1- ncol) gap)))
                (* 0.5 (max pw ph))))
    ;; cua nam trong khoang ex quanh 1 block mau => coi la cua mau, bo qua
    (if (member dn skipd)
      (progn (setq ndn (1+ ndn) nskip (1+ nskip))
             (princ (strcat "\n  Cua " (itoa ndn) " (" (rtos (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) 2 0) "," (rtos (/ (+ (nth 1 bx) (nth 3 bx)) 2.0) 2 0) "): BO QUA - cua mau")))
      (progn
        (setq ndn (1+ ndn) c0 cnt d0 ndup r0 *pc:cnt*)
        (setq code (dr:pickcorner bx ws hs off gap ncol nrow n tol dbs polys fac2 *dr:corner*))
        (setq cl  (dr:corner bx code)
              res (dr:cluster (nth 0 cl) (nth 1 cl) (nth 2 cl) (nth 3 cl)
                              off ws hs gap ncol nrow n)
              cs  (cdr res)
              i   0)
        (foreach e bks
          (if (dm:exist (nth i cs) e dd0)
            (setq ndup (1+ ndup))
            (if (not (pc:ok (nth i cs)))
              nil
              (if (dr:copyto e (nth i cbs) (nth i cs) (- a (nth i ba)))
                (setq cnt (1+ cnt))
                (setq nerr (1+ nerr)))))
          (setq i (1+ i)))
        ;; block ngoai cua: cung phia doc tuong voi cum, nhung o phia ben kia tuong
        (if (> nob 0)
          (progn
            (setq ows nil ohs nil)
            (setq k0 0)
            (foreach m om
              (setq rd (dr:rdim (car m) (cadr m) (- a (nth k0 oa)))
                    ows (cons (car rd) ows) ohs (cons (cadr rd) ohs)
                    k0 (1+ k0)))
            (setq ows (reverse ows) ohs (reverse ohs)
                  ocode (dr:outcode bx code)
                  ocl  (dr:corner bx ocode)
                  ores (dr:cluster (nth 0 ocl) (nth 1 ocl) (nth 2 ocl) (nth 3 ocl)
                                   off ows ohs gap ncolo nrowo nob)
                  ocs  (cdr ores)
                  i    0)
            (foreach e obks
              (if (dm:exist (nth i ocs) e dd0)
                (setq ndup (1+ ndup))
                (if (not (pc:ok (nth i ocs)))
                  nil
                  (if (dr:copyto e (nth i ocbs) (nth i ocs) (- a (nth i oa)))
                    (setq nout (1+ nout))
                    (setq nerr (1+ nerr)))))
              (setq i (1+ i)))))
        (princ (strcat "\n  Cua " (itoa ndn) " (" (rtos (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) 2 0) "," (rtos (/ (+ (nth 1 bx) (nth 3 bx)) 2.0) 2 0) "): goc " code
                       " | ve " (itoa (- cnt c0)) " | trung " (itoa (- ndup d0)) " | ngoai vung ve " (itoa (- *pc:cnt* r0))
                       " | goc cua " (rtos (* a (/ 180.0 pi)) 2 0)
                       " | xoay mau trong " (rtos (* (if ba (car ba) 0.0) (/ 180.0 pi)) 2 0)
                       " | xoay mau ngoai " (rtos (* (if oa (car oa) 0.0) (/ 180.0 pi)) 2 0)))
        (setq nd (1+ nd)))))
  ;; ---- (2) bo sung doc bien tuong khi k/c vuot muc toi da ----
  (if (and (= *dr:sup* "1") polys dbs)
    (progn
      (setq mx   (* fac (rb:num *dr:max*))
            sinw (* fac2 (rb:num *dr:sin*)))
      (foreach pl polys
        ;; cac cua nam tren tuong nay (tam cua cach bien <= be day cua / 300 mm)
        (setq dcs nil)
        (foreach bx dbs
          (setq dw (- (nth 2 bx) (nth 0 bx)) dh (- (nth 3 bx) (nth 1 bx))
                thr (max (min dw dh) (* 300.0 fac2))
                c (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (/ (+ (nth 1 bx) (nth 3 bx)) 2.0)))
          (if (<= (dr:perdist pl c) thr) (setq dcs (cons c dcs))))
        (if dcs
          (foreach sp (dr:supp pl dcs mx)
            (setq pt (car sp) tn (cadr sp)
                  ta (dr:norm (atan (cadr tn) (car tn)))
                  ra (if (= *dr:rot* "1") ta 0.0)
                  u  (list (cos ta) (sin ta))
                  v  (list (- (sin ta)) (cos ta)))
            ;; phap tuyen huong VAO TRONG khu vuc
            (setq q v)
            (if (not (rb:inpoly (list (+ (car pt) (* 50.0 fac2 (car q))) (+ (cadr pt) (* 50.0 fac2 (cadr q)))) pl 0.0))
              (setq q (list (- (car q)) (- (cadr q)))))
            ;; kich thuoc tung block theo phuong tuong: doc tuong (w) x vuong goc tuong (h)
            (setq dm (mapcar '(lambda (x r0)
                                (if (= *dr:rot* "1") (dr:rdim (car x) (cadr x) r0) (dr:rdim (car x) (cadr x) ta)))
                             sm sa0)
                  total (+ (apply '+ (mapcar 'car dm)) (* gap (1- sn)))
                  acc (- (/ total 2.0))
                  k 0)
            (if (or (rb:near placed pt (* 0.5 fac)) (dm:exist pt (car sbks) (* 0.5 fac)))
              (setq ndup (1+ ndup))
              (progn
            (setq placed (cons pt placed))
            (foreach e sbks
              (setq w (car (nth k dm)) h (cadr (nth k dm))
                    ti (list (+ (car pt) (* (car u) (+ acc (/ w 2.0))) (* (car q) (+ sinw (/ h 2.0))))
                             (+ (cadr pt) (* (cadr u) (+ acc (/ w 2.0))) (* (cadr q) (+ sinw (/ h 2.0))))))
              (setq acc (+ acc w gap))
              (if (not (pc:ok ti))
                nil
                (if (dr:copyto e (nth k scb) ti (if (= *dr:rot* "1") (- ra (nth k sa0)) ra))
                  (setq nsup (1+ nsup))
                  (setq nerr (1+ nerr))))
              (setq k (1+ k)))))))))
  )
  (setq *dr:tr* nil)
  (rb:uend)
  (setq undo nil)
  ;; dim khoang cach nut an doc 1 tuong dien hinh
  ;; (dim nut an: da tach ra lenh PCDIM)
  (if (= *dr:del* "1")
    (progn
      (foreach e (append bks (if (equal sbks bks) nil sbks) obks) (entdel e))
      (setq *dr:blks* nil *dr:sblks* nil *dr:oblks* nil)
      (rb:regw "DrOut" "")
      (rb:regw "DrBlks" "")
      (rb:regw "DrSup" "")))
  (princ (strcat "\nDa ve " (itoa cnt) " block gan " (itoa nd) " cua"
                 (if (> nskip 0) (strcat " (bo qua " (itoa nskip) " cua da co block mau)") "")
                 (if (> nob 0) (strcat " | ngoai cua: " (itoa nout) " block") "")
                 (if (= *dr:sup* "1") (strcat " | bo sung doc tuong: " (itoa nsup) " block") "")
                 (if (> ndup 0) (strcat " | bo qua " (itoa ndup) " vi tri da co block / trung") "")
                 (if (> nerr 0) (strcat " | LOI " (itoa nerr) " block (layer bi khoa?)") "")
                 "."))
  (pc:report)
  (princ)
)


;; ---------------- lenh chinh ----------------



;; ============================================================
;; B.2  VE DAU BAO CHAY TIA CHIEU (BEAM) - MAI DOC   (tien to bm:)
;;   Gop tu RAIBEAM.lsp. Phan xu ly beam duoc nap va chay tu giao dien DLL,
;;   hoac go truc tiep lenh RAIBEAM / RAIBEAMTEST.
;;   Dung chung registry HKCU\Software\RAIBLOCK: Wall, Ridge (layer tuong / nhon);
;;   rieng BmBlk (block BEAM dynamic) + BmProp (ten thong so khoang cach) khai bao trong hop thoai RAIBEAM.
;;   - Moi tia = 1 dynamic block (Linear + Stretch), dau phat gan tuong, dau thu keo toi tuong kia.
;;   - Tia nam trong vung NHON: dau phat gan voi bien NHON (khong gan tuong).
;;   - Tia > 100 m: dau phat o 2 tuong, dau thu keo vao giua (nhieu doan: doan dau/cuoi dau phat tren tuong).
;; ============================================================
;; ---------------- tien ich ----------------
(defun bm:ubegin ()
  (vl-catch-all-apply
    '(lambda () (vla-StartUndoMark (vla-get-ActiveDocument (vlax-get-acad-object))))))

(defun bm:uend ()
  (vl-catch-all-apply
    '(lambda () (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object))))))


(defun bm:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))


(defun bm:unit (v / l)
  (setq l (sqrt (+ (* (car v) (car v)) (* (cadr v) (cadr v)))))
  (if (< l 1e-12) (list 1.0 0.0) (list (/ (car v) l) (/ (cadr v) l)))
)


(defun bm:num (s)
  (if (and s (= (type s) 'STR))
    (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2)
    nil)
)


(defun bm:regw (k v)
  (vl-catch-all-apply 'vl-registry-write
    (list "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k (if v v ""))))

(defun bm:regr (k / v)
  (setq v (vl-catch-all-apply 'vl-registry-read
            (list "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k)))
  (if (and v (not (vl-catch-all-error-p v)) (= (type v) 'STR) (/= v "")) v nil)
)


(defun bm:entsel (msg / r)
  (setq r (vl-catch-all-apply 'entsel (list msg)))
  (if (vl-catch-all-error-p r) nil r)
)


(defun bm:blkname (en / nm r)
  (setq nm (cdr (assoc 2 (entget en))))
  (setq r (vl-catch-all-apply 'vla-get-effectivename
            (list (vlax-ename->vla-object en))))
  (if (and (not (vl-catch-all-error-p r)) (= (type r) 'STR) (/= r "")) r nm)
)


(defun bm:findblk (nm / ss i en res)
  (if nm
    (progn
      (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 (kb:lesc nm)) (cons 410 (getvar "CTAB")))))
      (if ss
        (setq res (ssname ss 0))
        (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
          (progn
            (setq i 0)
            (while (and (null res) (< i (sslength ss)))
              (setq en (ssname ss i) i (1+ i))
              (if (= (strcase (bm:blkname en)) (strcase nm)) (setq res en))))))
      res
    )
  )
)


;; ---------------- hinh hoc ----------------
(defun bm:polypts (en / ed typ el x pts e2 ed2)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LWPOLYLINE")
     (setq el (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0))
     (foreach x ed
       (if (= (car x) 10)
         (setq pts (cons (trans (list (cadr x) (caddr x) el) en 0) pts))))
     (reverse pts))
    ((= typ "POLYLINE")
     (setq e2 (entnext en))
     (while (and e2 (= (cdr (assoc 0 (setq ed2 (entget e2)))) "VERTEX"))
       (if (zerop (logand 16 (cdr (assoc 70 ed2))))
         (setq pts (cons (trans (cdr (assoc 10 ed2)) en 0) pts)))
       (setq e2 (entnext e2)))
     (reverse pts))
  )
)


(defun bm:ptsxy (en)
  (mapcar '(lambda (q) (list (car q) (cadr q))) (bm:polypts en))
)


(defun bm:mid (pts)
  (list (/ (+ (apply 'min (mapcar 'car pts)) (apply 'max (mapcar 'car pts))) 2.0)
        (/ (+ (apply 'min (mapcar 'cadr pts)) (apply 'max (mapcar 'cadr pts))) 2.0))
)


(defun bm:dseg (p a b / dx dy l2 tt)
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a))
        l2 (+ (* dx dx) (* dy dy)))
  (if (< l2 1e-12)
    (distance (list (car p) (cadr p)) (list (car a) (cadr a)))
    (progn
      (setq tt (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2))
      (setq tt (max 0.0 (min 1.0 tt)))
      (distance (list (car p) (cadr p))
                (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy))))
    )
  )
)


(defun bm:inpoly (p pts tol / a b ins xi on)
  (setq a (last pts) ins nil on nil)
  (foreach b pts
    (if (< (bm:dseg p a b) tol) (setq on T))
    (if (not (eq (> (cadr a) (cadr p)) (> (cadr b) (cadr p))))
      (progn
        (setq xi (+ (car a)
                    (/ (* (- (cadr p) (cadr a)) (- (car b) (car a)))
                       (- (cadr b) (cadr a)))))
        (if (< (car p) xi) (setq ins (not ins)))
      )
    )
    (setq a b)
  )
  (or on ins)
)


;; Huong canh dai nhat cua da giac dong (vector don vi, goc trong (-90, 90])
(defun bm:longdir (pts / a b l bl best u)
  (setq a (last pts) bl -1.0 best (list 1.0 0.0))
  (foreach b pts
    (setq l (distance a b))
    (if (> l bl)
      (setq bl l best (list (- (car b) (car a)) (- (cadr b) (cadr a)))))
    (setq a b))
  (setq u (bm:unit best))
  (if (or (< (car u) -1e-9) (and (< (abs (car u)) 1e-9) (< (cadr u) 0.0)))
    (setq u (list (- (car u)) (- (cadr u)))))
  u
)


;; Bo cac gia tri (da sap tang) cach nhau <= tol
(defun bm:uniq (lst tol / out x)
  (foreach x lst
    (if (or (null out) (> (- x (car out)) tol)) (setq out (cons x out))))
  (reverse out)
)


;; ---------------- quy tac bo tri hang tia ----------------
;; Khong co nhon: n tia tren be rong len, k/c <= mx, tia ngoai cung cach tuong <= wmax
(defun bm:even (len mx wmax / n s smin smax w i lst)
  (setq n 1)
  (while (and (< n 2000)
              (if (= n 1)
                (> (/ len 2.0) (+ wmax 1e-6))
                (> (/ (- len (* 2.0 wmax)) (1- n)) (+ mx 1e-6))))
    (setq n (1+ n)))
  (if (= n 1)
    (list (/ len 2.0))
    (progn
      (setq smin (max 0.0 (/ (- len (* 2.0 wmax)) (1- n)))
            smax (min mx (/ len (1- n)))
            s (/ len n))
      (if (< s smin) (setq s smin))
      (if (> s smax) (setq s smax))
      (setq w (/ (- len (* (1- n) s)) 2.0) i 0 lst nil)
      (repeat n
        (setq lst (cons (+ w (* i s)) lst) i (1+ i)))
      (reverse lst)
    )
  )
)


;; Tu 1 tia (hoac nhon) ra toi tuong quang duong r: tra ve (k . s)
;; = so tia them k, k/c s (<= mx) sao cho tia cuoi cach tuong <= wmax
(defun bm:ext (r mx wmax / k smin smax s)
  (if (<= r (+ wmax 1e-6))
    (cons 0 mx)
    (progn
      (setq k (fix (/ (- r wmax) mx)))
      (if (< (* k mx) (- (- r wmax) 1e-6)) (setq k (1+ k)))
      (if (< k 1) (setq k 1))
      (setq smin (/ (- r wmax) k)
            smax (min mx (/ r k))
            s (/ r (+ k 0.5)))
      (if (< s smin) (setq s smin))
      (if (> s smax) (setq s smax))
      (cons k s)
    )
  )
)


;; 1 tia: goc (dau phat) o toa do doc ia, dau thu keo toi ib, tren hang pp
(defun bm:ray (ia ib pp ru rv)
  (list (list (+ (* ia (car ru)) (* pp (car rv))) (+ (* ia (cadr ru)) (* pp (cadr rv))))
        (list (+ (* ib (car ru)) (* pp (car rv))) (+ (* ib (cadr ru)) (* pp (cadr rv)))))
)


;; Giao cua duong (toa do vuong goc pp) voi da giac poly: cac toa do doc tia, sap tang
(defun bm:xsect (poly pp ru rv / a b r1 r2 tt xs)
  (setq a (last poly))
  (foreach b poly
    (setq r1 (bm:dot a rv) r2 (bm:dot b rv))
    (if (not (eq (> r1 pp) (> r2 pp)))
      (setq tt (/ (- pp r1) (- r2 r1))
            xs (cons (+ (bm:dot a ru) (* tt (- (bm:dot b ru) (bm:dot a ru)))) xs)))
    (setq a b))
  (vl-sort xs '<)
)


;; Dai toa do vuong goc tia (lo hi) cua da giac
(defun bm:band (poly rv / lo hi p x)
  (setq lo 1e99 hi -1e99)
  (foreach p poly
    (setq x (bm:dot p rv))
    (if (< x lo) (setq lo x))
    (if (> x hi) (setq hi x)))
  (list lo hi)
)


;; Cac tia cho 1 doan [x0 x1] tren hang pp: <= toi da 1 block (phat o x0, thu keo toi x1);
;; dai hon thi them block o giua / chia nhieu doan lien tiep
(defun bm:segrays (x0 x1 off maxl mx gap pp ru rv / s0 s1 ll nn ia ib i rays)
  (setq s0 (+ x0 off) s1 (- x1 off) ll (- s1 s0))
  (if (> ll (* 0.001 mx))
    (progn
      (setq nn (fix (/ ll maxl)))
      (if (< (* nn maxl) (- ll 1e-6)) (setq nn (1+ nn)))
      (if (< nn 1) (setq nn 1))
      (cond
        ((= nn 1)
         (setq rays (list (bm:ray s0 s1 pp ru rv))))
        ;; > toi da: DAU PHAT gan tren TUONG o 2 dau, dau thu keo vao giua
        ((= nn 2)
         (setq ia (/ (+ s0 s1) 2.0))
         (setq rays (list (bm:ray s0 ia pp ru rv) (bm:ray s1 ia pp ru rv))))
        ;; rat dai: doan dau & doan cuoi co dau phat tren tuong (doan cuoi dao huong),
        ;; cac doan o giua phat tai diem dau doan
        (T
         (setq i 0)
         (repeat nn
           (setq ia (+ s0 (* i (/ ll nn)))
                 ib (+ s0 (* (1+ i) (/ ll nn))))
           (if (> i 0) (setq ia (+ ia (/ gap 2.0))))
           (if (< i (1- nn)) (setq ib (- ib (/ gap 2.0))))
           (setq rays (cons (if (= i (1- nn))
                              (bm:ray ib ia pp ru rv)
                              (bm:ray ia ib pp ru rv))
                            rays))
           (setq i (1+ i))))
      )))
  rays
)


;; Tinh cac tia cho 1 khu vuc (da giac tuong wp).
;; rens = cac polyline nhon; dirv = phuong tia (nil = tu dong: theo nhon / canh dai)
;; Tra ve (ds-tia ds-vi-tri-hang ru); tia = ((x y) (x y))
(defun bm:zone (wp rens mx wm rw maxl off gap tol dirv /
                ru rv ridges r rpts rc pmin pmax lp x p lo hi w c n sn i fixed rp eps
                rows a0 b g m ks k s j rays pp srt segs bd dd ppi sg)
  ;; nhon co tam nam trong khu vuc
  (setq ridges nil)
  (foreach r rens
    (setq rpts (bm:ptsxy r) rc (bm:mid rpts))
    (if (bm:inpoly rc wp tol) (setq ridges (cons rpts ridges))))
  (setq ridges (reverse ridges))
  ;; phuong tia: song song nhon / doc nha
  (setq ru (cond (dirv (bm:unit dirv))
                 (ridges (bm:longdir (car ridges)))
                 (T (bm:longdir wp))))
  (setq rv (list (- (cadr ru)) (car ru)))
  (setq pmin 1e99 pmax -1e99)
  (foreach p wp
    (setq x (bm:dot p rv))
    (if (< x pmin) (setq pmin x))
    (if (> x pmax) (setq pmax x)))
  (setq lp (- pmax pmin) eps (* 10.0 tol))
  ;; hang co dinh theo nhon (toa do vuong goc tia, tinh tu pmin)
  (setq fixed nil)
  (foreach rp ridges
    (setq lo 1e99 hi -1e99)
    (foreach p rp
      (setq x (- (bm:dot p rv) pmin))
      (if (< x lo) (setq lo x))
      (if (> x hi) (setq hi x)))
    (setq w (- hi lo) c (/ (+ lo hi) 2.0))
    (cond
      ;; nhon hep: 2 tia o 2 ben bien nhon
      ((< w rw)
       (setq fixed (append fixed (if (< w (* 0.01 mx)) (list c) (list lo hi)))))
      ;; nhon rong vua: 1 tia giua nhon
      ((<= w mx)
       (setq fixed (append fixed (list c))))
      ;; nhon rat rong: chia deu trong nhon
      (T
       (setq n (fix (/ w mx)))
       (if (< (* n mx) (- w 1e-6)) (setq n (1+ n)))
       (setq i 0 sn (/ w n))
       (repeat (1+ n)
         (setq fixed (append fixed (list (+ lo (* i sn)))) i (1+ i))))
    )
  )
  (setq fixed (bm:uniq (vl-sort (mapcar '(lambda (x) (max eps (min (- lp eps) x))) fixed) '<)
                       (* 0.05 mx)))
  (if (null fixed)
    (setq rows (bm:even lp mx wm))
    (progn
      (setq rows fixed a0 (car fixed))
      ;; giua cac hang co dinh: them tia neu cach nhau > mx
      (foreach b (cdr fixed)
        (setq g (- b a0))
        (if (> g (+ mx 1e-6))
          (progn
            (setq m (fix (/ g mx)))
            (if (< (* m mx) (- g 1e-6)) (setq m (1+ m)))
            (setq i 1)
            (repeat (1- m)
              (setq rows (cons (+ a0 (* i (/ g m))) rows) i (1+ i)))))
        (setq a0 b))
      ;; tu hang dau / hang cuoi ra toi tuong
      (setq ks (bm:ext (car fixed) mx wm) k (car ks) s (cdr ks) j 1)
      (repeat k
        (setq rows (cons (- (car fixed) (* j s)) rows) j (1+ j)))
      (setq ks (bm:ext (- lp (last fixed)) mx wm) k (car ks) s (cdr ks) j 1)
      (repeat k
        (setq rows (cons (+ (last fixed) (* j s)) rows) j (1+ j)))
    )
  )
  (setq rows (bm:uniq (vl-sort (mapcar '(lambda (x) (max eps (min (- lp eps) x))) rows) '<)
                      eps))
  ;; moi hang: neu hang nam TRONG vung NHON thi tia gan voi NHON (dau phat o bien nhon,
  ;; dau thu keo toi bien nhon doi dien), khong gan voi tuong; con lai gan voi tuong.
  (setq rays nil)
  (foreach p rows
    (setq pp (+ pmin p) segs nil)
    (foreach rp ridges
      (setq bd (bm:band rp rv) lo (car bd) hi (cadr bd))
      (if (and (>= pp (- lo tol)) (<= pp (+ hi tol)))
        (progn
          (setq dd (min tol (/ (- hi lo) 4.0))
                ppi (max (+ lo dd) (min (- hi dd) pp)))
          (setq srt (bm:xsect rp ppi ru rv))
          (while (cdr srt)
            (setq segs (append segs (list (list (car srt) (cadr srt)))) srt (cddr srt))))))
    (if (null segs)
      (progn
        (setq srt (bm:xsect wp pp ru rv))
        (while (cdr srt)
          (setq segs (append segs (list (list (car srt) (cadr srt)))) srt (cddr srt)))))
    (foreach sg segs
      (setq rays (append (bm:segrays (car sg) (cadr sg) off maxl mx gap pp ru rv) rays))))
  (list (reverse rays) rows ru)
)


;; Chuoi cac khoang cach khac nhau giua cac hang (don vi m)
(defun bm:gaps (lst fac / out s)
  (while (cdr lst)
    (setq s (rtos (/ (- (cadr lst) (car lst)) fac) 2 2))
    (if (not (member s out)) (setq out (append out (list s))))
    (setq lst (cdr lst)))
  (if out (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) out)) "-")
)


;; ---------------- ve ----------------
;; Cac thong so dong (dynamic) cua block: danh sach doi tuong VLA, nil neu khong phai dynamic block
(defun bm:props (obj / r)
  (setq r (vl-catch-all-apply 'vla-getdynamicblockproperties (list obj)))
  (if (vl-catch-all-error-p r)
    nil
    (vl-catch-all-apply
      '(lambda () (vlax-safearray->list (vlax-variant-value r)))))
)


;; Thong so so thuc, khong chi doc
(defun bm:propnum (p / v)
  (and (equal (vla-get-readonly p) :vlax-false)
       (progn
         (setq v (vl-catch-all-apply '(lambda () (vlax-variant-value (vla-get-value p)))))
         (and (not (vl-catch-all-error-p v)) (numberp v))))
)


;; Tim thong so khoang cach (Linear) cua block: theo ten khai bao pname, hoac tu nhan
(defun bm:findprop (obj pname / lst p nm best)
  (setq lst (bm:props obj))
  (if (and (listp lst) lst)
    (foreach p lst
      (if (and (null best) (bm:propnum p))
        (progn
          (setq nm (strcase (vla-get-propertyname p)))
          (if pname
            (if (= nm (strcase pname)) (setq best p))
            (if (and (wcmatch nm "*DIST*,*KHOANG*,*LENGTH*,*CHIEU*,*DAI*")
                     (not (wcmatch nm "*ANGLE*,*ROTAT*,*FLIP*,*LOOKUP*")))
              (setq best p)))))))
  ;; khong khop ten: lay thong so so dau tien khong phai goc / lat
  (if (and (null best) (null pname) (listp lst) lst)
    (foreach p lst
      (if (and (null best) (bm:propnum p)
               (not (wcmatch (strcase (vla-get-propertyname p)) "*ANGLE*,*ROTAT*,*FLIP*,*LOOKUP*")))
        (setq best p))))
  best
)


;; Ten cac thong so (de bao loi)
(defun bm:propnames (obj / lst s p)
  (setq lst (bm:props obj) s "")
  (if (and (listp lst) lst)
    (foreach p lst (setq s (strcat s (vla-get-propertyname p) "  ")))
    (setq s "(block khong phai dynamic block)"))
  s
)


;; Chen 1 block beam: dau phat tai p1 (tuong), dau thu keo toi p2 (tuong doi dien).
;; Copy block mau e -> p1, xoay theo phuong tia, gan thong so khoang cach = chieu dai / ty le chen.
;; Tra ve T neu thanh cong
(defun bm:place (e p1 p2 pname cal / nobj ang dist sc pr ins ofs phi v ok bb cx tt rb act)
  (setq ang  (atan (- (cadr p2) (cadr p1)) (- (car p2) (car p1)))
        dist (distance p1 p2)
        phi  (cadr cal)
        ofs  (nth 3 cal)
        v    (- dist (nth 2 cal)))
  (if (<= v 0.0)
    (progn (bm:warn "short" "co tia ngan hon phan co dinh cua block, bo qua.") nil)
    (progn
      (setq nobj (vl-catch-all-apply 'vla-copy (list (vlax-ename->vla-object e))))
      (if (vl-catch-all-error-p nobj)
        nil
        (progn
          (setq ok (and (not (vl-catch-all-error-p
                               (vl-catch-all-apply 'vla-put-rotation (list nobj 0.0))))
                        (progn (rb:applysc (vlax-vla-object->ename nobj)) T)
                        (setq sc (bm:xscale nobj))
                        (setq pr (bm:findprop nobj pname))
                        (bm:setv nobj pr (/ v sc))))
          (setq *bm:placeerr* *bm:err*)
          (if ok
            (progn
              (setq rb (bm:getv nobj pname))
              (if (and (numberp rb) (> (abs (- rb (/ v sc))) (max 1e-6 (* 1e-6 (abs (/ v sc))))))
                (bm:warn "clamp"
                  (strcat "yeu cau Distance = " (rtos (/ v sc) 2 3) " nhung block chi nhan " (rtos rb 2 3)
                          " -> thong so bi gioi han (Min/Max, Increment hoac Value set). Sua trong Block Editor.")))
              (setq bb (bm:bbox nobj))
              (if bb
                (progn
                  (setq act (if (wcmatch (car cal) "?X")
                              (- (nth 2 bb) (nth 0 bb))
                              (- (nth 3 bb) (nth 1 bb))))
                  (if (> (abs (- act dist)) (max 1e-6 (* 1e-3 dist)))
                    (bm:warn "span"
                      (strcat "sau khi gan Distance, chieu dai block = " (rtos act 2 2)
                              " nhung khoang cach 2 tuong = " (rtos dist 2 2)
                              ". Kiem tra action Stretch co gan vao thong so Distance va chon du doi tuong khong.")))))))
          (if ok
            (progn
              (setq ins (bm:inspt nobj))
              ;; dau CO DINH cua block ve dung diem p1 (tuong), roi xoay cho phuong keo dai theo tia
              (setq ok (and (not (vl-catch-all-error-p
                                   (vl-catch-all-apply 'vla-move
                                     (list nobj
                                           (vlax-3d-point ins)
                                           (vlax-3d-point (list (- (car p1) (car ofs))
                                                                (- (cadr p1) (cadr ofs))
                                                                (caddr ins)))))))
                            (or (< (abs (- ang phi)) 1e-9)
                                (not (vl-catch-all-error-p
                                       (vl-catch-all-apply 'vla-rotate
                                         (list nobj
                                               (vlax-3d-point (list (car p1) (cadr p1) (caddr ins)))
                                               (- ang phi))))))))))
          ;; kiem tra huong: tam hop bao phai nam o PHIA p2 so voi p1; nguoc thi quay 180 do quanh p1
          (if ok
            (progn
              (setq bb (bm:bbox nobj))
              (if bb
                (progn
                  (setq cx (list (/ (+ (nth 0 bb) (nth 2 bb)) 2.0) (/ (+ (nth 1 bb) (nth 3 bb)) 2.0))
                        tt (+ (* (- (car cx) (car p1)) (cos ang))
                              (* (- (cadr cx) (cadr p1)) (sin ang))))
                  (if (< tt 0.0)
                    (vl-catch-all-apply 'vla-rotate
                      (list nobj (vlax-3d-point (list (car p1) (cadr p1) 0.0)) pi)))))))
          (if (not ok)
            (progn
              (bm:warn "fail" (strcat "khong dat duoc block: " (if *bm:placeerr* *bm:placeerr* "loi khi di chuyen/xoay")))
              (vl-catch-all-apply 'vla-delete (list nobj))))
          ok
        )
      )
    )
  )
)


;; Ti le doi giua gia tri thong so Linear va don vi ban ve.
;; Gia tri thong so dong (Distance) ma AutoCAD tra ve / nhan DA TINH THEO don vi ban ve
;; (da gom ti le chen cua block), nen luon dung 1.0 - KHONG chia cho ti le chen.
;; (Da kiem chung: block chen ti le X = 100, doi Distance 793 -> 1190 thi hop bao dai them dung 397.)
(defun bm:xscale (obj)
  1.0
)


;; Diem chen (x y z) cua block
(defun bm:inspt (obj / r)
  (setq r (vl-catch-all-apply
            '(lambda () (vlax-safearray->list (vlax-variant-value (vla-get-insertionpoint obj))))))
  (if (vl-catch-all-error-p r) (list 0.0 0.0 0.0) r)
)


;; Gan gia tri thong so Linear (don vi block); T neu thanh cong. Loi ghi vao *bm:err*
(defun bm:setv (obj pr val / r)
  (setq *bm:err* nil)
  (cond
    ((null pr) (setq *bm:err* "khong tim thay thong so Linear") nil)
    (T
     (setq r (vl-catch-all-apply 'vla-put-value
               (list pr (vlax-make-variant val vlax-vbdouble))))
     (if (vl-catch-all-error-p r)
       (progn (setq *bm:err* (vl-catch-all-error-message r)) nil)
       (progn (vl-catch-all-apply 'vla-update (list obj)) T)))
  )
)


;; Doc lai gia tri thong so tu block (tim lai thong so de tranh doi tuong cu)
(defun bm:getv (obj pname / p v)
  (setq p (bm:findprop obj pname))
  (if p
    (progn
      (setq v (vl-catch-all-apply '(lambda () (vlax-variant-value (vla-get-value p)))))
      (if (numberp v) v nil))
    nil)
)


;; In canh bao 1 lan cho moi khoa
(defun bm:warn (key msg)
  (if (not (member key *bm:warned*))
    (progn (setq *bm:warned* (cons key *bm:warned*))
           (princ (strcat "\nCANH BAO: " msg))))
)


;; Hop bao (xmin ymin xmax ymax) cua block, nil neu loi
(defun bm:bbox (obj / mn mx r)
  (setq r (vl-catch-all-apply '(lambda () (vla-getboundingbox obj 'mn 'mx))))
  (if (vl-catch-all-error-p r)
    nil
    (progn
      (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
      (list (car mn) (cadr mn) (car mx) (cadr mx))))
)


;; HIEU CHUAN block: dung gia tri HIEN TAI cua thong so Linear +/- mot doan nho (luon hop le)
;; va do hop bao de biet: huong keo (+X -X +Y -Y), phan co dinh c0 (chieu dai block - Distance),
;; va vi tri DAU CO DINH (dau beam) so voi diem chen.
;; Tra ve (ma phi c0 (dx dy)) hoac nil neu khong do duoc.
(defun bm:calib (e pname / nobj sc pr cur base dl v2 b1 b2 d thr ch mxc ma phi span fx fy ins res)
  (setq nobj (vl-catch-all-apply 'vla-copy (list (vlax-ename->vla-object e))))
  (if (vl-catch-all-error-p nobj)
    nil
    (progn
      (vl-catch-all-apply 'vla-put-rotation (list nobj 0.0))
      ;; do chuan tren ban sao DA scale theo ti le ban ve (giong luc chen that)
      (rb:applysc (vlax-vla-object->ename nobj))
      (setq *bm:why* "khong tim thay thong so Linear")
      (setq sc (bm:xscale nobj)
            pr (bm:findprop nobj pname))
      (if pr
        (progn
          (setq *bm:why* "khong doc duoc gia tri/hop bao cua block")
          (setq cur (vl-catch-all-apply '(lambda () (vlax-variant-value (vla-get-value pr)))))
          (if (and (numberp cur) (setq b1 (bm:bbox nobj)))
            (progn
              (setq base (if (> (abs cur) 1e-9) (abs cur) 1.0))
              (foreach dl '(0.25 -0.25 1.0 -0.5 0.05 -0.05)
                (if (null ma)
                  (progn
                    (setq v2 (+ cur (* dl base)))
                    (setq *bm:why* "khong gan duoc Distance de thu (Min/Max, Increment, Value set?)")
                    (if (and (> v2 0.0) (bm:setv nobj pr v2) (setq b2 (bm:bbox nobj)))
                      (progn
                        (setq *bm:why* "hop bao cua block KHONG doi khi doi Distance (Stretch chua gan vao thong so?)")
                        (setq d   (* (- v2 cur) sc)
                              thr (* 0.3 (abs d))
                              ;; do doi cua 4 canh hop bao: xmax xmin ymax ymin
                              ch  (list (- (nth 2 b2) (nth 2 b1)) (- (nth 0 b2) (nth 0 b1))
                                        (- (nth 3 b2) (nth 3 b1)) (- (nth 1 b2) (nth 1 b1)))
                              mxc (apply 'max (mapcar 'abs ch)))
                        (if (> mxc thr)
                          (cond
                            ((and (equal (abs (nth 0 ch)) mxc 1e-9) (> (* (nth 0 ch) d) 0.0))
                             (setq ma "+X" phi 0.0))
                            ((and (equal (abs (nth 1 ch)) mxc 1e-9) (< (* (nth 1 ch) d) 0.0))
                             (setq ma "-X" phi pi))
                            ((and (equal (abs (nth 2 ch)) mxc 1e-9) (> (* (nth 2 ch) d) 0.0))
                             (setq ma "+Y" phi (/ pi 2.0)))
                            ((and (equal (abs (nth 3 ch)) mxc 1e-9) (< (* (nth 3 ch) d) 0.0))
                             (setq ma "-Y" phi (/ pi -2.0)))))
                        (bm:setv nobj pr cur))))))
              (if ma
                (progn
                  (setq ins (bm:inspt nobj))
                  (cond
                    ((= ma "+X") (setq span (- (nth 2 b1) (nth 0 b1))
                                       fx (nth 0 b1) fy (/ (+ (nth 1 b1) (nth 3 b1)) 2.0)))
                    ((= ma "-X") (setq span (- (nth 2 b1) (nth 0 b1))
                                       fx (nth 2 b1) fy (/ (+ (nth 1 b1) (nth 3 b1)) 2.0)))
                    ((= ma "+Y") (setq span (- (nth 3 b1) (nth 1 b1))
                                       fx (/ (+ (nth 0 b1) (nth 2 b1)) 2.0) fy (nth 1 b1)))
                    (T           (setq span (- (nth 3 b1) (nth 1 b1))
                                       fx (/ (+ (nth 0 b1) (nth 2 b1)) 2.0) fy (nth 3 b1))))
                  (setq res (list ma phi (- span (* cur sc))
                                  (list (- fx (car ins)) (- fy (cadr ins)))))))))))
      (vl-catch-all-apply 'vla-delete (list nobj))
      res
    )
  )
)


;; Luon tra ve cal: do duoc thi dung, khong do duoc thi mac dinh keo ve +X (dung quy uoc block)
(defun bm:getcal (e pname / cal)
  (setq cal (bm:calib e pname))
  (if cal
    (princ (strcat "\nBlock keo ve huong " (car cal)
                   " | phan co dinh " (rtos (nth 2 cal) 2 2)
                   " | dau beam lech diem chen (" (rtos (car (nth 3 cal)) 2 2) ", "
                   (rtos (cadr (nth 3 cal)) 2 2) ")"))
    (progn
      (princ (strcat "\nKHONG do duoc huong keo cua block. Ly do: " (if *bm:why* *bm:why* "?")
                     (if *bm:err* (strcat " | loi AutoCAD: " *bm:err*) "") " -> mac dinh +X."))
      (setq cal (list "+X" 0.0 0.0 (list 0.0 0.0)))))
  cal
)


;; ---------------- thong so ----------------
(defun bm:defaults ()
  (foreach kv '(("un" . "mm") ("dir" . "Auto") ("case" . "1")
                ("mx" . "14.4") ("wall" . "7.2") ("rw" . "2.5") ("maxl" . "100")
                ("h" . "8") ("pct" . "25") ("pctw" . "12.5")
                ("gap" . "300") ("off" . "0")
                ("del" . "0"))
    (if (not (assoc (car kv) *bm:p*)) (setq *bm:p* (cons kv *bm:p*))))
)

(defun bm:g (k) (cdr (assoc k *bm:p*)))

(defun bm:s (k v)
  (setq *bm:p* (if (assoc k *bm:p*)
                 (subst (cons k v) (assoc k *bm:p*) *bm:p*)
                 (cons (cons k v) *bm:p*)))
)


;; ---------------- mo ta khai bao ----------------
(defun bm:layerpolys (lay nmin / ss i en lst)
  (if lay (vl-catch-all-apply 'pc:nestmake (list lay *bm:win*)))
  (if (and lay (pc:hall) (/= (pc:wallset lay) lay))
    (vl-catch-all-apply 'pc:nestmake (list (pc:hall) *bm:win*)))
  (if lay (vl-catch-all-apply 'pc:gapprep (list *bm:win*)))
  (if (and lay
           (pc:wallset lay)
           (setq ss (ssget "X" (list '(0 . "LWPOLYLINE,POLYLINE") (cons 8 (pc:wallset lay))
                                     (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (and (>= (length (bm:polypts en)) nmin) (not (member en *pc:gapdrop*))
                 (or (not (pc:needclosed (pc:wallset lay))) (pc:closedp en)))
          (setq lst (cons en lst))))
      (reverse lst)
    )
  )
)


;; Vung quet chon *bm:win* = (xmin ymin xmax ymax); nil = ca ban ve. Giu polyline co TAM trong vung
;; (va nam trong POLYLINE chua vung ve *pc:bnd* neu da chon)
(defun bm:winfilter (lst / w)
  (setq w *bm:win*)
  (if (and (null w) (null *pc:bnd*))
    lst
    (vl-remove-if-not
      '(lambda (e / pts x0 x1 y0 y1)
         (setq pts (bm:polypts e)
               x0 (apply 'min (mapcar 'car pts)) x1 (apply 'max (mapcar 'car pts))
               y0 (apply 'min (mapcar 'cadr pts)) y1 (apply 'max (mapcar 'cadr pts)))
         (and (or (null w)
                  (and (<= (nth 0 w) (/ (+ x0 x1) 2.0) (nth 2 w))
                       (<= (nth 1 w) (/ (+ y0 y1) 2.0) (nth 3 w))))
              (pc:polysel pts "c")))
      lst)
  )
)


;; Quet chon 2 goc, hoac go P de chon POLYLINE chua vung ve (dung chung voi rb:pickwin)
(defun bm:pickwin ()
  (rb:pickwin)
)


(defun bm:descwin ()
  (rb:desc-win2 *bm:win*)
)


(defun bm:dblk (k opt / nm)
  (setq nm (bm:regr k))
  (cond
    ((null nm) (if opt "(khong khai bao)" "(CHUA KHAI BAO)"))
    ((bm:findblk nm) (strcat nm " (OK)"))
    (T (strcat nm " (khong thay trong ban ve)")))
)


(defun bm:dlay (k nmin opt / lay)
  (setq lay (bm:regr k))
  (cond
    (lay (strcat lay " ("
                 (itoa (length (bm:winfilter (bm:layerpolys lay nmin))))
                 " polyline)"))
    (opt "(khong khai bao = khong co nhon)")
    (T "(CHUA KHAI BAO)"))
)


(defun bm:st (k v)
  (set_tile k (if (= (type v) 'STR) v ""))
)


(defun bm:refresh ()
  (bm:st "t_b1" (bm:dblk "BmBlk" nil))
  (bm:st "t_w"  (bm:dlay "Wall" 3 nil))
  (bm:st "t_r"  (bm:dlay "Ridge" 2 T))
)


;; ---------------- hop thoai ----------------








;; ---------------- khai bao ----------------
(defun bm:pickblk (k / r)
  (setq r (bm:entsel "\nChon 1 block mau: "))
  (if (and r (= (cdr (assoc 0 (entget (car r)))) "INSERT"))
    (bm:regw k (bm:blkname (car r)))
    (princ "\nDoi tuong chon khong phai BLOCK."))
)

(defun bm:picklay (k msg / r)
  (if (setq r (bm:entsel msg))
    (bm:regw k (cdr (assoc 8 (entget (car r))))))
)


;; ---------------- thuc hien ----------------
(defun bm:run ( / fac fac2 mx wm rw maxl gap off tol b1 pname walls rens dirv dm p1 p2
                  z zi res rays rows rr nray nerr allrays cal zl rwalls rpolys)
  (setq fac  (cond ((= (bm:g "un") "mm") 1000.0) ((= (bm:g "un") "cm") 100.0) (T 1.0))
        fac2 (/ fac 1000.0)
        mx   (* fac *bm:mx*)
        wm   (* fac *bm:wl*)
        rw   (* fac (bm:num (bm:g "rw")))
        maxl (* fac (bm:num (bm:g "maxl")))
        gap  (* fac2 (bm:num (bm:g "gap")))
        off  (* fac2 (bm:num (bm:g "off")))
        tol  fac2)
  (setq *bm:warned* nil)
  (rb:dscmsg)
  (setq b1 (bm:findblk (bm:regr "BmBlk"))
        pname (bm:regr "BmProp"))
  (setq rwalls (if (bm:regr "RoomWall") (bm:winfilter (bm:layerpolys (bm:regr "RoomWall") 3))))
  (setq walls (pc:pubzone (bm:winfilter (bm:layerpolys (bm:regr "Wall") 3)))   ; tuong bao da bi bo qua o pc:wallset
        rens  (if (bm:regr "Ridge") (bm:winfilter (bm:layerpolys (bm:regr "Ridge") 2))))
  ;; bo polyline trung / long nhau (giu polyline lon nhat) va polyline manh (1 buoc tuong)
  (setq *rb:fac* fac
        rwalls (rz:dropthin (rb:dedupzones rwalls fac tol) (* 1.5 (rz:gapw fac)))
        walls  (rz:dropthin (rb:dedupzones walls fac tol) (* 1.5 (rz:gapw fac)))
        rpolys (mapcar 'bm:ptsxy rwalls))
  (setq walls (append rwalls walls))
  ;; phuong tia
  (setq dm (bm:g "dir") dirv nil)
  (cond
    ((= dm "Ngang") (setq dirv (trans '(1.0 0.0 0.0) 1 0 T)))
    ((= dm "Doc")   (setq dirv (trans '(0.0 1.0 0.0) 1 0 T)))
    ((= dm "Chon")
     (setq p1 (getpoint "\nDiem dau cua phuong tia: "))
     (setq p2 (if p1 (getpoint p1 "\nDiem cuoi cua phuong tia: ")))
     (if (and p1 p2)
       (progn
         (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
         (setq dirv (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1))))))))
  (princ (strcat "\nQuy tac "
                 (if (= (bm:g "case") "2")
                   (strcat "1.2 (tran > 600 mm, H = " (bm:g "h") " m): k/c giua tia "
                           (rtos *bm:mx* 2 2) " m, toi tuong " (rtos *bm:wl* 2 2) " m")
                   (strcat "1.1 (tran <= 600 mm): k/c giua tia < " (rtos *bm:mx* 2 2)
                           " m, toi tuong < " (rtos *bm:wl* 2 2) " m"))))
  ;; tinh cac tia
  (setq allrays nil zi 0)
  (foreach z walls
    (setq zi (1+ zi))
    (setq res (bm:zone (bm:ptsxy z) rens mx wm rw maxl off gap tol dirv)
          rays (car res) rows (cadr res))
    ;; tia cua vung tuong bao nam trong tuong phong -> de tuong phong tu bo tri
    (if (and rpolys (not (member z rwalls)))
      (setq rays (vl-remove-if
                   '(lambda (rr2)
                      (vl-some '(lambda (pl)
                                  (bm:inpoly (list (/ (+ (car (car rr2)) (car (cadr rr2))) 2.0)
                                                   (/ (+ (cadr (car rr2)) (cadr (cadr rr2))) 2.0)) pl 0.0))
                               rpolys))
                   rays)))
    ;; tia co dau phat / dau thu nam ngoai polyline chua vung ve -> bo
    (if *pc:bnd*
      (setq rays (vl-remove-if-not '(lambda (rr2) (and (pc:ok (car rr2)) (pc:in (cadr rr2)))) rays)))
    (setq allrays (append allrays rays))
    (if rays (setq zl (cons (list (caddr res) (mapcar 'car rays) z) zl)))
    (princ (strcat "\n[" (itoa zi) "/" (itoa (length walls)) " TUONG] "
                   (itoa (length rays)) " tia beam | " (itoa (length rows))
                   " hang | k/c giua hang (m): " (bm:gaps rows fac)
                   (if (> (length rens) 0) "| co nhon" ""))))
  (if (null allrays)
    (princ "\nKhong co tia beam nao.")
    (progn
      (setq nray 0 nerr 0)
      ;; do huong keo dai cua block (mac dinh +X)
      (setq cal (bm:getcal b1 pname))
      (if (null cal)
        (princ (strcat "\nLOI: khong hieu chuan duoc block (khong tim thay thong so Linear keo dai). Thong so hien co: "
                       (bm:propnames (vlax-ename->vla-object b1))))
        (progn
      (bm:ubegin)
      (setq undo T)
      ;; moi tia = 1 block dynamic: goc (dau phat) o tuong, dau thu keo toi tuong kia / diem cuoi doan
      (foreach rr allrays
        (if (bm:place b1 (car rr) (cadr rr) pname cal)
          (setq nray (1+ nray))
          (setq nerr (1+ nerr))))
      (if (= (bm:g "del") "1") (entdel b1))
      (bm:uend)
      (setq undo nil)
      ;; (dim khoang cach: da tach ra lenh PCDIM)
      (princ (strcat "\nDa ve " (itoa nray) " block beam trong "
                     (itoa (length walls)) " vung tuong."
                     (if (> nerr 0)
                       (strcat " LOI " (itoa nerr) " block (kiem tra thong so Linear: gia tri toi da, layer bi khoa).")
                       "")))
      (princ "\nLuu y: tia beam bo qua dam; tia > toi da (100 m) da them block o giua.")
      (pc:report)
        ))
    )
  )
  (princ)
)


;; ---------------- lenh chinh ----------------


;; Lenh thu: chon 1 block BEAM, in cac thong so dong va thu doi Distance tren 1 ban sao
(defun c:RAIBEAMTEST ( / r obj lst p cur pr nobj b1 b2 nv pn)
  (setq r (bm:entsel "\nChon block BEAM can thu: "))
  (if (and r (= (cdr (assoc 0 (entget (car r)))) "INSERT"))
    (progn
      (setq obj (vlax-ename->vla-object (car r)) pn (bm:regr "BmProp"))
      (princ (strcat "\nBlock: " (bm:blkname (car r)) " | ti le X = " (rtos (bm:xscale obj) 2 4)
                     " | BmProp khai bao: " (if pn pn "(trong)")))
      (setq lst (bm:props obj))
      (if (and (listp lst) lst)
        (foreach p lst
          (princ (strcat "\n  - " (vla-get-propertyname p)
                         " | readonly=" (if (equal (vla-get-readonly p) :vlax-true) "co" "khong")
                         " | gia tri=" (vl-princ-to-string
                                        (vl-catch-all-apply '(lambda () (vlax-variant-value (vla-get-value p)))))
                         " | cho phep="
                         (vl-princ-to-string
                           (vl-catch-all-apply '(lambda () (vlax-safearray->list
                                                              (vlax-variant-value (vla-get-allowedvalues p))))))))))
      (setq nobj (vl-catch-all-apply 'vla-copy (list obj)))
      (if (vl-catch-all-error-p nobj)
        (princ "\nKhong copy duoc block.")
        (progn
          (vl-catch-all-apply 'vla-put-rotation (list nobj 0.0))
          (setq pr (bm:findprop nobj pn))
          (if (null pr)
            (princ "\nKHONG tim thay thong so Linear de thu.")
            (progn
              (setq cur (bm:getv nobj pn)
                    nv  (if (and cur (> (abs cur) 1e-9)) (* cur 1.5) 1000.0)
                    b1  (bm:bbox nobj))
              (princ (strcat "\nThu: Distance " (if cur (rtos cur 2 3) "?") " -> " (rtos nv 2 3)))
              (princ (strcat "\n  hop bao truoc: " (vl-princ-to-string b1)))
              (if (bm:setv nobj pr nv)
                (progn
                  (princ (strcat "\n  gan OK, doc lai Distance = " (vl-princ-to-string (bm:getv nobj pn))))
                  (setq b2 (bm:bbox nobj))
                  (princ (strcat "\n  hop bao sau  : " (vl-princ-to-string b2)))
                  (vl-catch-all-apply 'vla-regen
                    (list (vla-get-activedocument (vlax-get-acad-object)) 1))
                  (princ (strcat "\n  sau REGEN    : " (vl-princ-to-string (bm:bbox nobj)))))
                (princ (strcat "\n  GAN LOI: " (if *bm:err* *bm:err* "?"))))))
          (vl-catch-all-apply 'vla-delete (list nobj)))))
    (princ "\nDoi tuong chon khong phai BLOCK."))
  (princ)
)


;; ============================================================
;; [R] VE DEN BAO PHONG + DAY ARC NOI DAU BAO  (tien to rl:)
;;  - Layer CUA PHONG (khai bao PCKHAIBAO) + block DEN BAO PHONG (khai bao PCKHAIBAO)
;;  - Moi cua phong: dat 1 den bao phong NGOAI phong, sat tuong, chinh giua cua (nhu hinh mau);
;;    cua nam ngang -> den nam duoi/tren cua, cua dung -> den nam trai/phai cua. Block tu xoay theo cua.
;;  - Day noi: moi phong (polyline tuong nho nhat chua dau bao) co 1 hoac nhieu dau bao:
;;      1 dau bao  : 1 cung (ARC) tu dau bao toi den bao phong
;;      nhieu dau  : cac dau bao noi voi nhau bang cac ARC (bat dau tu dau xa den nhat,
;;                   di sang dau gan nhat tiep theo), dau cuoi noi toi den bao phong
;;  - Day ve tren layer DAY BAO CHAY (cung layer voi day noi dau bao)
;;  - Chay lai khong tao trung den bao phong (bo qua cua da co den o cho do)
;; ============================================================
(defun rl:defaults ()
  (if (null *rb:un*)   (setq *rb:un* "mm"))
  (if (null *rl:off*)  (setq *rl:off* "0"))
  (if (null *rl:sag*)  (setq *rl:sag* "0.2"))
  (if (null *rl:rot*)  (setq *rl:rot* "1"))
  (if (null *rl:wire*) (setq *rl:wire* "1"))
  (if (null *rl:del*)  (setq *rl:del* "0"))
)


(defun rl:mod2pi (a)
  (while (< a 0.0) (setq a (+ a (* 2.0 pi))))
  (while (>= a (* 2.0 pi)) (setq a (- a (* 2.0 pi))))
  a
)


;; 1 cung (ARC) tu p1 toi p2, do vong = k * chieu dai day cung (k < 0: vong sang phia ben kia). Tra ve T
(defun rl:arc (p1 p2 k lay z / dx dy l nx ny s r m c ap a1 a2 aa d12 d1a)
  (setq dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1))
        l (sqrt (+ (* dx dx) (* dy dy))))
  (cond
    ((< l 1e-6) nil)
    ((< (* (abs k) l) (* 1e-4 l))
     (entmake (list '(0 . "LINE") (cons 8 lay)
                    (list 10 (car p1) (cadr p1) z) (list 11 (car p2) (cadr p2) z)))
     T)
    (T
     (setq nx (/ (- dy) l) ny (/ dx l)
           s (* (abs k) l)
           m (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0)))
     (if (< k 0.0) (setq nx (- nx) ny (- ny)))
     (setq r  (+ (/ (* l l) (* 8.0 s)) (/ s 2.0))
           c  (list (- (car m) (* nx (- r s))) (- (cadr m) (* ny (- r s))))
           ap (list (+ (car m) (* nx s)) (+ (cadr m) (* ny s)))
           a1 (rl:mod2pi (atan (- (cadr p1) (cadr c)) (- (car p1) (car c))))
           a2 (rl:mod2pi (atan (- (cadr p2) (cadr c)) (- (car p2) (car c))))
           aa (rl:mod2pi (atan (- (cadr ap) (cadr c)) (- (car ap) (car c))))
           d12 (rl:mod2pi (- a2 a1))
           d1a (rl:mod2pi (- aa a1)))
     (if (< d1a d12)
       (entmake (list '(0 . "ARC") (cons 8 lay) (list 10 (car c) (cadr c) z)
                      (cons 40 r) (cons 50 a1) (cons 51 a2)))
       (entmake (list '(0 . "ARC") (cons 8 lay) (list 10 (car c) (cadr c) z)
                      (cons 40 r) (cons 50 a2) (cons 51 a1))))
     T)
  )
)


;; Thu tu noi: bat dau tu dau bao XA den bao phong nhat, di sang dau bao gan nhat chua noi,
;; cuoi cung toi den bao phong. dets = cac diem (x y), lamp = (x y)
;; Ve cung noi p1-p2; neu da chon polyline chua vung ve va cung (hoac duong thang) ra ngoai
;; thi thay bang duong thang dan lai trong polyline
(defun rl:arc2 (p1 p2 k lay z / dx dy l nx ny s ap pts i ok)
  (if (null *pc:bnd*)
    (rl:arc p1 p2 k lay z)
    (progn
      (setq dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1))
            l  (sqrt (+ (* dx dx) (* dy dy))))
      (if (< l 1e-6)
        nil
        (progn
          (setq nx (/ (- dy) l) ny (/ dx l) s (* (abs k) l))
          (if (< k 0.0) (setq nx (- nx) ny (- ny)))
          (setq ap (list (+ (/ (+ (car p1) (car p2)) 2.0) (* nx s))
                         (+ (/ (+ (cadr p1) (cadr p2)) 2.0) (* ny s))))
          (if (and (pc:in ap) (pc:vis p1 p2))
            (rl:arc p1 p2 k lay z)
            (progn
              (setq pts (pc:fitpath (list p1 p2)) i 0 ok nil)
              (while (< i (1- (length pts)))
                (if (rl:arc (nth i pts) (nth (1+ i) pts) 0.0 lay z) (setq ok T))
                (setq i (1+ i)))
              ok))))))
)


(defun rl:chain (dets lamp / cur bd d out rest best p)
  (setq bd -1.0)
  (foreach p dets
    (setq d (distance p lamp))
    (if (> d bd) (setq bd d cur p)))
  (setq out (list cur) rest (vl-remove cur dets))
  (while rest
    (setq best nil bd 1e99)
    (foreach p rest
      (setq d (distance p cur))
      (if (< d bd) (setq bd d best p)))
    (setq out (append out (list best)) cur best rest (vl-remove best rest)))
  (append out (list lamp))
)


(defun rl:valid ( / o k)
  (setq o (rb:num *rl:off*) k (rb:num *rl:sag*))
  (cond
    ((null (rb:regr "RoomLamp")) "Chua khai bao block den bao phong (menu Khai bao).")
    ((null (rb:findblk (rb:regr "RoomLamp"))) "Khong thay block den bao phong trong ban ve.")
    ((null (rb:regr "RoomDoor")) "Chua khai bao layer cua phong (menu Khai bao).")
    ((null (rb:regr "RoomWall")) "Chua khai bao layer tuong phong (menu Khai bao).")
    ((null (rb:winfilter (rb:layerpolys (rb:regr "RoomDoor") 3) "c"))
     "Khong co polyline cua phong nao tren layer da khai bao (trong vung chon).")
    ((null (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c"))
     "Khong co polyline tuong phong nao (trong vung chon).")
    ((or (null o) (< o 0.0)) "Khoang cach tu tuong khong hop le (>= 0).")
    ((or (null k) (> (abs k) 1.0)) "He so do vong cung khong hop le (-1 den 1, 0 = duong thang).")
    (T nil))
)


;; Thuc hien (khong hop thoai). Tra ve T
(defun rl:exec ( / fac fac2 off k rot tol dd0 lb bm cb doors walls polys areas dpts lamps
                   nl nerr nskip nr nd e q bi bd i pl cl cum dn bx dw dh c thr horiz d n1 a rd ws hs
                   ctr wired lay idx pts chain j lp cand done cd nmulti)
  (rb:dscmsg)
  (setq fac  (cond ((= *rb:un* "mm") 1000.0) ((= *rb:un* "cm") 100.0) (T 1.0))
        fac2 (/ fac 1000.0)
        off  (* fac2 (rb:num *rl:off*))
        k    (rb:num *rl:sag*)
        rot  (= *rl:rot* "1")
        tol  (* 0.02 fac)
        dd0  (* 0.3 fac)
        lb   (rb:findblk (rb:regr "RoomLamp"))
        nl 0 nerr 0 nskip 0 nr 0 nd 0 nmulti 0)
  (setq bm (car (dr:measure (list lb) fac2))
        cb (list (nth 2 bm) (nth 3 bm)))
  (setq doors (dr:undup (rb:winfilter (rb:layerpolys (rb:regr "RoomDoor") 3) "c") dd0)
        walls (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c")
        polys (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2))) walls)
        areas (mapcar 'wr:polyarea polys))
  (princ (strcat "\nCua phong: " (itoa (length doors)) " | phong (tuong): " (itoa (length polys))))
  ;; dau bao (khoi + nhiet) nam trong vung, gan vao phong NHO NHAT chua no
  (setq dpts nil)
  (if (= *rl:wire* "1")
    (foreach e (qd:inwin (wr:autodet))
      (setq q (trans (cdr (assoc 10 (entget e))) e 0)
            bi nil bd nil i 0)
      (foreach pl polys
        (if (rb:inpoly (list (car q) (cadr q)) pl tol)
          (if (or (null bd) (< (nth i areas) bd)) (setq bd (nth i areas) bi i)))
        (setq i (1+ i)))
      (if bi (setq dpts (cons (cons bi (list (car q) (cadr q))) dpts)))))
  (setq *rb:step* "ve den bao phong")
  (rb:ubegin)
  (setq lamps nil cand nil)
  ;; (1) vi tri den du kien cho TUNG cua (ra ngoai phong, sat tuong, giua cua)
  (foreach dn doors
    (setq bx (dr:doorbox dn)
          dw (- (nth 2 bx) (nth 0 bx)) dh (- (nth 3 bx) (nth 1 bx))
          c  (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (/ (+ (nth 1 bx) (nth 3 bx)) 2.0))
          thr (max (min dw dh) (* 300.0 fac2))
          horiz (>= dw dh)
          bi nil bd nil i 0)
    ;; phong cua cua nay = polyline tuong phong gan nhat (cua nam sat tuong)
    (foreach pl polys
      (setq d (dr:perdist pl c))
      (if (and (<= d thr)
               (or (null bd) (< d (- bd 1e-6))
                   (and (< (abs (- d bd)) 1e-6) (< (nth i areas) (nth bi areas)))))
        (setq bd d bi i))
      (setq i (1+ i)))
    (if (null bi)
      (setq nskip (1+ nskip))
      (progn
        (setq pl  (nth bi polys)
              cl  (append pl (list (car pl)))
              cum (np:cum cl)
              q   (car (np:closest c cl cum))
              n1  (if horiz (list 0.0 1.0) (list 1.0 0.0)))
        ;; huong RA NGOAI phong
        (if (rb:inpoly (list (+ (car q) (* 50.0 fac2 (car n1))) (+ (cadr q) (* 50.0 fac2 (cadr n1)))) pl 0.0)
          (setq n1 (list (- (car n1)) (- (cadr n1)))))
        (setq a  (if rot (dr:doorang dn) 0.0)
              rd (dr:rdim (car bm) (cadr bm) a)
              ws (car rd) hs (cadr rd)
              ctr (if horiz
                    (list (car c) (+ (cadr q) (* (cadr n1) (+ off (/ hs 2.0)))))
                    (list (+ (car q) (* (car n1) (+ off (/ ws 2.0)))) (cadr c))))
        (if (pc:ok ctr) (setq cand (cons (list bi ctr a) cand))))))
  (setq cand (reverse cand) done nil)
  ;; (2) MOI PHONG CHI 1 DEN: dat tai cua dau tien cua phong; phong da co den (o bat ky cua nao) -> bo qua
  (foreach cd cand
    (if (member (car cd) done)
      (setq nmulti (1+ nmulti))
      (progn
        (setq done (cons (car cd) done))
        (if (vl-some '(lambda (x) (and (= (car x) (car cd)) (dm:exist (cadr x) lb dd0))) cand)
          (setq nskip (1+ nskip))
          (if (dr:copyto lb cb (cadr cd) (caddr cd))
            (setq nl (1+ nl) lamps (cons (list (car cd) (cadr cd)) lamps))
            (setq nerr (1+ nerr)))))))
  ;; day arc: moi phong 1 lan
  (if (and (= *rl:wire* "1") lamps)
    (progn
      (setq lay (wr:layer) wired nil)
      (foreach lp (reverse lamps)
        (setq idx (car lp))
        (if (not (member idx wired))
          (progn
            (setq wired (cons idx wired)
                  pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) idx)) dpts)))
            (if pts
              (progn
                (setq chain (rl:chain pts (cadr lp)) j 0)
                (while (< j (1- (length chain)))
                  (if (rl:arc2 (nth j chain) (nth (1+ j) chain) k lay 0.0) (setq nr (1+ nr)))
                  (setq j (1+ j)))))
            (if (null pts) (setq nd (1+ nd))))))))
  (if (= *rl:del* "1") (entdel lb))
  (rb:uend)
  (princ (strcat "\nDa dat " (itoa nl) " den bao phong"
                 (if (= *rl:wire* "1") (strcat " | " (itoa nr) " cung noi dau bao") "")
                 (if (> nd 0) (strcat " | " (itoa nd) " phong khong co dau bao") "")
                 (if (> nmulti 0) (strcat " | " (itoa nmulti) " cua phu cua phong nhieu cua (chi 1 den / phong)") "")
                 (if (> nskip 0) (strcat " | bo qua " (itoa nskip) " phong/cua (da co den / ngoai tuong)") "")
                 (if (> nerr 0) (strcat " | LOI " (itoa nerr) " block (layer bi khoa?)") "")
                 "."))
  (pc:report)
  T
)


;; ---------------- hop thoai ----------------















;; Buoc cua VE NHANH (khong hop thoai)
(defun qd:room ( / err)
  (rl:defaults)
  (if (setq err (rl:valid))
    (progn (princ (strcat "\n[Ve nhanh - den bao phong] " err)) nil)
    (progn (setq *rb:mode* "ROOM") (rl:exec) T))
)


;; Diem vao chung. what: "FLAT" "SLOPE" (dau bao khoi) | "BEAM" | "HFLAT" "HSLOPE" (nhiet) | "DOOR" | "WIRE"


(defun c:RAIBEAM ( / r)
  (setq r (vl-catch-all-apply '(lambda () (command "PCLBEAM"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien RAIBEAM. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)


;; ============================================================
;; [Q] VE NHANH  (tien to qd:)
;;  Mot hop thoai duy nhat: chon (1) LOAI DAU BAO ve trong khu vuc (khoi phang / khoi doc /
;;  nhiet phang / nhiet doc / beam), (2) CHUONG-DEN-NUT AN gan cua, (3) DAY NOI;
;;  quet chon khu vuc 1 lan -> chay LIEN TIEP ca 3 buoc theo thu tu
;;  dau bao -> chuong den nut an -> day, KHONG hien lai hop thoai tung chuc nang.
;;  Thong so tung buoc lay theo cai dat gan nhat cua chuc nang do (menu PCBC 1-5);
;;  chua tung mo thi dung gia tri mac dinh. Day noi tu nhan dien cac dau bao NAM TRONG
;;  khu vuc quet (gom ca dau bao vua ve), nut an noi vao day nhu muc 5 (CHI nut an trong khu vuc quet).
;;  Ti le ban ve 1:N chon ngay trong hop thoai -> moi block ve ra co scale N (registry DScale, giong PCTYLE).
;;  Cua dung (nam doc theo Y): cum chuong/den/nut an xep doc theo phuong tuong.
;; ============================================================
(defun qd:defaults ()
  (foreach kv '(("kdet" . "1") ("det" . "SFLAT") ("kdoor" . "1") ("kwire" . "1") ("kroom" . "0"))
    (if (not (assoc (car kv) *qd:p*)) (setq *qd:p* (cons kv *qd:p*))))
)

(defun qd:g (k) (cdr (assoc k *qd:p*)))

(defun qd:s (k v)
  (setq *qd:p* (if (assoc k *qd:p*)
                 (subst (cons k v) (assoc k *qd:p*) *qd:p*)
                 (cons (cons k v) *qd:p*)))
)








;; so -> chuoi gon (100.0 -> "100", 37.5 -> "37.5")
(defun qd:fmt (v / s)
  (setq s (rtos v 2 4))
  (if (vl-string-search "." s)
    (setq s (vl-string-right-trim "." (vl-string-right-trim "0" s))))
  s
)


;; Kiem tra va chot hop thoai



;; Ghi ti le ban ve vao registry (rb:dscmsg o dau moi buoc ve se doc lai)
(defun qd:applyscale ( / s v)
  (setq s (vl-string-trim " " (qd:g "scale")))
  (setq v (if (and s (/= s "")) (distof (vl-string-translate "," "." s) 2)))
  (if (and v (> v 1e-9))
    (progn (rb:regw "DScale" (rtos v 2 4)) (setq *rb:dscv* v))
    (progn (rb:regw "DScale" "") (setq *rb:dscv* nil)))
)




;; Loc cac INSERT nam trong khu vuc quet (*rb:win*)
(defun qd:inwin (lst)
  (if (and (null *rb:win*) (null *pc:bnd*))
    lst
    (vl-remove-if-not
      '(lambda (e / p)
         (setq p (cdr (assoc 10 (entget e))))
         (and (or (null *rb:win*)
                  (and (<= (nth 0 *rb:win*) (car p) (nth 2 *rb:win*))
                       (<= (nth 1 *rb:win*) (cadr p) (nth 3 *rb:win*))))
              (pc:in p)))
      lst))
)


;; ---- cac buoc chay im lang (khong hop thoai). Tra ve T neu da ve, nil neu bo qua ----
;; Dau bao KHOI (mai phang / mai doc)
(defun qd:smoke (mode / mx st wa fa rw dn dx flat err)
  (setq *rb:mode* mode *rb:combo* nil flat (= mode "FLAT"))
  (rb:defaults)
  (setq *rb:blkname* (rb:regr "DBlk")
        *rb:blk* (rb:findblk *rb:blkname*))
  (setq mx (rb:num (rb:dget "mx")) st (rb:num *rb:stps*)
        wa (rb:num (rb:dget "wall")) rw (rb:num (rb:dget "rw"))
        fa (if flat (rb:num (rb:dget "far")) 1.0))
  (if (not flat) (setq dn (rb:num (rb:dget "dmin")) dx (rb:num (rb:dget "dmax"))))
  (setq err
    (cond
      ((null *rb:blk*) "Chua khai bao block dau bao khoi (hoac khong thay block trong ban ve).")
      ((null *rb:lw*) "Chua khai bao layer tuong bao.")
      ((null (rb:winfilter (rb:layerpolys *rb:lw* 3) "c")) "Khong co polyline tuong bao nao trong khu vuc.")
      ((or (null mx) (<= mx 0.0) (null wa) (<= wa 0.0) (null fa) (<= fa 0.0) (null rw) (< rw 0.0)
           (null st) (<= st 0.0) (< (* mx 1000.0) st))
       "Thong so dau bao khoi khong hop le (mo menu 1 de dat lai).")
      ((and (not flat) (or (null dn) (null dx) (< dn 0.0) (< dx dn)))
       "Khoang cach tu dinh mai khong hop le.")
      (T nil)))
  (if err
    (progn (princ (strcat "\n[Ve nhanh - dau bao khoi] " err)) nil)
    (progn
      (setq *rb:mx* mx *rb:stp* st *rb:wallm* wa *rb:farm* fa *rb:rwm* rw)
      (if (not flat) (setq *rb:dminm* dn *rb:dmaxm* dx))
      (setq *rb:step* "tinh toan va rai")
      (rb:run)
      (setq *rb:step* nil)
      T))
)


;; Dau bao NHIET
(defun qd:heat (mode / mx wa fa rw rd dn dx st err)
  (hd:defaults)
  (hd:s "mode" mode)
  (hd:load)
  (setq mx (rb:num (hd:g "mx")) wa (rb:num (hd:g "wall")) fa (rb:num (hd:g "far"))
        rw (rb:num (hd:g "rw")) rd (rb:num (hd:g "red"))
        dn (rb:num (hd:g "dmin")) dx (rb:num (hd:g "dmax")) st (rb:num (hd:g "stp")))
  (setq err
    (cond
      ((null *hd:blk*) "Chua khai bao block dau bao nhiet (hoac khong thay block trong ban ve).")
      ((null *rb:lw*) "Chua khai bao layer tuong bao.")
      ((null (rb:winfilter (rb:layerpolys *rb:lw* 3) "c")) "Khong co polyline tuong bao nao trong khu vuc.")
      ((or (null mx) (<= mx 0.0) (null wa) (<= wa 0.0) (null fa) (<= fa 0.0) (null rw) (< rw 0.0)
           (null rd) (< rd 0.0) (>= rd 100.0) (null dn) (null dx) (< dn 0.0) (< dx dn)
           (null st) (<= st 0.0) (< (* mx 1000.0) st))
       "Thong so dau bao nhiet khong hop le (mo menu 3 de dat lai).")
      (T nil)))
  (if err
    (progn (princ (strcat "\n[Ve nhanh - dau bao nhiet] " err)) nil)
    (progn
      (setq *hd:mxm* mx *hd:wallm* wa *hd:farm* fa *hd:rwm* rw *hd:redm* rd
            *hd:dminm* dn *hd:dmaxm* dx *hd:stpm* st)
      (setq *rb:step* "tinh toan va rai")
      (hd:run)
      (setq *rb:step* nil)
      T))
)


;; Dau bao TIA CHIEU (beam)
(defun qd:beam ( / c2 mx wl rw ml g of h pc pw b err)
  (bm:defaults)
  (setq *bm:win* *rb:win*)
  (setq c2 (= (bm:g "case") "2")
        rw (bm:num (bm:g "rw")) ml (bm:num (bm:g "maxl"))
        g (bm:num (bm:g "gap")) of (bm:num (bm:g "off")))
  (if c2
    (setq h (bm:num (bm:g "h")) pc (bm:num (bm:g "pct")) pw (bm:num (bm:g "pctw"))
          mx (if (and h pc) (* h (/ pc 100.0)))
          wl (if (and h pw) (* h (/ pw 100.0))))
    (setq mx (bm:num (bm:g "mx")) wl (bm:num (bm:g "wall"))))
  (setq b (bm:findblk (bm:regr "BmBlk")))
  (setq err
    (cond
      ((null b) "Chua khai bao block DAU BEAM (hoac khong thay block trong ban ve).")
      ((null (bm:findprop (vlax-ename->vla-object b) (bm:regr "BmProp")))
       "Block beam khong co thong so khoang cach (Linear).")
      ((null (bm:regr "Wall")) "Chua khai bao layer tuong bao.")
      ((null (bm:winfilter (bm:layerpolys (bm:regr "Wall") 3))) "Khong co polyline tuong bao nao trong khu vuc.")
      ((or (null mx) (<= mx 0.0) (null wl) (<= wl 0.0) (null rw) (< rw 0.0) (null ml) (<= ml 0.0)
           (null g) (< g 0.0) (null of) (< of 0.0))
       "Thong so dau beam khong hop le (mo menu 2 de dat lai).")
      (T nil)))
  (if err
    (progn (princ (strcat "\n[Ve nhanh - beam] " err)) nil)
    (progn
      (setq *bm:mx* mx *bm:wl* wl *rb:mode* "BEAM")
      (bm:run)
      T))
)


;; Chuong / den / nut an gan cua
(defun qd:door ( / c o g m si err)
  (dr:defaults)
  ;; [FIX] VE NHANH: k/c toi da doc tuong (m) lay tu o "qdmax" (mac dinh 45), khong dung gia tri cu cua menu 4
  (setq *dr:max* (if (and (qd:g "dmax") (> (atof (qd:g "dmax")) 0.0)) (qd:g "dmax") "45"))
  (setq *dr:blks*  (dr:loadblks "DrBlks")
        *dr:sblks* (dr:loadblks "DrSup")
        *dr:oblks* (dr:loadblks "DrOut"))
  (setq c (rb:num *dr:cols*) o (rb:num *dr:off*) g (rb:num *dr:gap*)
        m (rb:num *dr:max*) si (rb:num *dr:sin*))
  (setq err
    (cond
      ((null (vl-remove-if-not 'dr:alive *dr:blks*)) "Chua khai bao block chuong/den/nut an (hoac khong thay trong ban ve).")
      ((null *rb:ld*) "Chua khai bao layer cua thoat nan.")
      ((null (rb:winfilter (rb:layerpolys *rb:ld* 3) "c")) "Khong co polyline cua thoat nan nao trong khu vuc.")
      ((or (null c) (< c 1.0) (null o) (null g) (< g 0.0)) "Thong so cum chuong/den/nut an khong hop le (mo menu 4 de dat lai).")
      ((and (= *dr:sup* "1") (or (null m) (<= m 0.0) (null si) (< si 0.0) (and (null *rb:lw*) (null (rb:regr "RoomWall")))))
       "Thong so bo sung doc tuong khong hop le (can layer tuong bao hoac tuong phong).")
      (T nil)))
  (if err
    (progn (princ (strcat "\n[Ve nhanh - chuong den nut an] " err)) nil)
    (progn
      (setq *rb:mode* "DOOR")
      (dr:run)
      T))
)


;; Day noi dau bao + nut an (dau bao trong khu vuc, tinh ca dau bao vua ve)
(defun qd:wire ( / a c tl err ew mg fc)
  (wr:defaults)
  ;; [FIX] Nut an dat NGOAI cua (DrOut) nam ngoai cua so quet => bi loc mat, chi noi duoc 1 nut.
  ;; Nut an: nong cua so quet them 6 m moi phia va KHONG loc theo vung ve; dau bao giu nguyen cua so.
  (setq fc (cond ((= *rb:un* "mm") 1000.0) ((= *rb:un* "cm") 100.0) (T 1.0))
        mg (* 6.0 fc)
        ew (if *rb:win*
             (list (- (nth 0 *rb:win*) mg) (- (nth 1 *rb:win*) mg)
                   (+ (nth 2 *rb:win*) mg) (+ (nth 3 *rb:win*) mg))))
  (setq *wr:hd* (qd:inwin (wr:autodet))
        *wr:pbt* (vl-remove-if-not
                   '(lambda (e / p)
                      (setq p (cdr (assoc 10 (entget e))))
                      (or (null ew)
                          (and (<= (nth 0 ew) (car p) (nth 2 ew))
                               (<= (nth 1 ew) (cadr p) (nth 3 ew)))))
                   (wr:pbfromreg)))
  (setq a (rb:num *wr:area*) c (rb:num *wr:cnt*) tl (rb:num *wr:tol*))
  (setq err
    (cond
      ((or (null *wr:hd*) (< (length *wr:hd*) 2))
       "Can it nhat 2 dau bao trong khu vuc (kiem tra ten block da khai bao).")
      ((or (null a) (<= a 0.0) (null c) (< c 1.0) (null tl) (< tl 1.0) (> tl 100.0)
           (null (rb:num *wr:prad*)) (< (rb:num *wr:prad*) 0.0))
       "Thong so day khong hop le (mo menu 5 de dat lai).")
      (T nil)))
  (if err
    (progn (princ (strcat "\n[Ve nhanh - day] " err)) nil)
    (progn
      (setq *rb:mode* "WIRE")
      (setq *wr:bwin* ew)
      (wr:draw *wr:hd*)
      (setq *wr:bwin* nil)
      T))
)


;; Chay lien tiep cac buoc da chon; loi 1 buoc chi bao loi, khong dung ca chuoi
(defun qd:step (title fn / r)
  (princ (strcat "\n>>> " title " ..."))
  (setq r (vl-catch-all-apply fn nil))
  (cond
    ((vl-catch-all-error-p r)
     (if (not (wcmatch (strcase (vl-catch-all-error-message r)) "*BREAK*,*CANCEL*,*EXIT*"))
       (princ (strcat "\n[Ve nhanh - " title "] Loi: " (vl-catch-all-error-message r) (if *rb:step* (strcat "  [buoc: " *rb:step* "]") "")))
       (princ (strcat "\n[Ve nhanh - " title "] Da huy.")))
     nil)
    (T r))
)


(defun qd:restore ()
  (if oldos  (setvar "OSMODE" oldos))
  (if oldcm  (setvar "CMDECHO" oldcm))
  (if (and oldcpm (not (vl-catch-all-error-p oldcpm))) (vl-catch-all-apply 'setvar (list "COPYMODE" oldcpm)))
  (if undo (rb:uend))
  (setq oldos nil oldcm nil oldcpm nil undo nil)
)


;; Chay 1 buoc: dat lai bien tam, chay, roi khoi phuc OSMODE/CMDECHO/COPYMODE/undo du loi hay Esc
(defun qd:guard (title fn / r)
  (setq oldos nil oldcm nil oldcpm nil undo nil)
  (setq r (qd:step title fn))
  (qd:restore)
  r
)


(defun qd:run ( / det spec steps n k oldos oldcm oldcpm undo)
  (setq det (qd:g "det"))
  (qd:applyscale)
  ;; yeu cau khai bao (giong tung chuc nang)
  (setq spec nil)
  (if (= (qd:g "kdet") "1")
    (setq spec
      (append spec
        (cond
          ((member det '("SFLAT" "SSLOPE")) '(("DBlk" "B" "Block DAU BAO KHOI") ("Wall|RoomWall" "LANY" "Layer TUONG BAO hoac TUONG PHONG")))
          ((member det '("HFLAT" "HSLOPE")) '(("HBlk" "B" "Block DAU BAO NHIET") ("Wall|RoomWall" "LANY" "Layer TUONG BAO hoac TUONG PHONG")))
          (T '(("BmBlk" "B" "Block DAU BEAM (dynamic)") ("Wall|RoomWall" "LANY" "Layer TUONG BAO hoac TUONG PHONG")))))))
  (if (= (qd:g "kdoor") "1")
    (setq spec (append spec '(("Door" "L" "Layer CUA THOAT NAN") ("DrBlks" "BL" "Cum chuong/den/nut an")))))
  (if (= (qd:g "kwire") "1")
    (setq spec (append spec '(("DBlk|HBlk" "BANY" "Block DAU BAO (khoi hoac nhiet)")))))
  (if (or (= (qd:g "kdet") "1") (= (qd:g "kwire") "1"))
    (setq spec (append spec '(("RoomWall" "L" "Layer TUONG PHONG (nha cong cong)")))))
  (if (= (qd:g "kroom") "1")
    (setq spec (append spec '(("RoomDoor" "L" "Layer CUA PHONG") ("RoomLamp" "B" "Block DEN BAO PHONG") ("RoomWall" "L" "Layer TUONG PHONG")))))
  ;; bo khoa trung
  (setq steps nil)
  (foreach it spec
    (if (not (assoc (car it) steps)) (setq steps (append steps (list it)))))
  (cond
    ((null steps) (princ "\nChua chon muc nao de ve."))
    ((rb:need "Ve nhanh" steps)
     (kb:load)
     (princ "\nLoai hinh cong trinh: NHA CONG CONG")
     (setq *rb:combo* nil n 0 k 0)
     (if (= (qd:g "kdet") "1")
       (progn
         (setq k (1+ k))
         (if (qd:guard
               (cond ((= det "SFLAT") "Dau bao khoi - mai phang") ((= det "SSLOPE") "Dau bao khoi - mai doc")
                     ((= det "HFLAT") "Dau bao nhiet - mai phang") ((= det "HSLOPE") "Dau bao nhiet - mai doc")
                     (T "Dau bao tia chieu (beam)"))
               (cond
                 ((= det "SFLAT")  '(lambda () (qd:smoke "FLAT")))
                 ((= det "SSLOPE") '(lambda () (qd:smoke "SLOPE")))
                 ((= det "HFLAT")  '(lambda () (qd:heat "FLAT")))
                 ((= det "HSLOPE") '(lambda () (qd:heat "SLOPE")))
                 (T '(lambda () (qd:beam)))))
           (setq n (1+ n)))))
     (if (= (qd:g "kdoor") "1")
       (progn
         (setq k (1+ k))
         (if (qd:guard "Chuong / den / nut an" '(lambda () (qd:door))) (setq n (1+ n)))))
     (if (= (qd:g "kwire") "1")
       (progn
         (setq k (1+ k))
         (if (qd:guard "Day noi dau bao + nut an" '(lambda () (qd:wire))) (setq n (1+ n)))))
     (if (= (qd:g "kroom") "1")
       (progn
         (setq k (1+ k))
         (if (qd:guard "Den bao phong + day arc" '(lambda () (qd:room))) (setq n (1+ n)))))
     (princ (strcat "\n== VE NHANH xong: " (itoa n) "/" (itoa k) " buoc. =="))
    )
  )
  (setq *rb:mode* nil *rb:step* nil)
)





;; ---------------- lenh PCBC : bang chon he thong bao chay ----------------
(defun c:PCBC ( / r)
  ;; Giao dien he bao chay chuyen sang DLL (PCLPARBC); giu lenh cu lam diem vao tuong thich.
  (setq r (vl-catch-all-apply '(lambda () (command "PCLPARBC"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien PCBC. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)


(rb:modreg "BC")

;;;@@@ END MODULE PCBC @@@

;;;@@@ BEGIN MODULE PCEX @@@


(setq *pc:loading* "PCEX")

;;; ============================================================
;;; PCEX.lsp - VE DEN EXIT / DEN SU CO (lenh PCEX, co hop thoai)
;;;   Loai hinh cong trinh (*wr:pub*): 0 = nha xuong, kho (F5) | 1 = nha cong cong (dung them TUONG PHONG / CUA PHONG)
;;;   DEN EXIT (3 loai block: loi thoat / mui ten / 2 mui ten):
;;;     1. Moi cua tren layer CUA THOAT NAN (Door) dat 1 den exit LOI THOAT (ex:planexit)
;;;     2. Cua hep hon "cua toi thieu" (700 mm) bi bo qua. Huong cua = canh dai cua hop bao cua
;;;     3. 2 diem ung vien moi cua (moi ben 1 diem), cach tam cua = 1/2 be day cua + lui (200 mm).
;;;        Chon diem nam TRONG khu vuc; ca 2 ben deu trong khu vuc nao do thi chon khu vuc NHO hon.
;;;        Diem ngoai moi khu vuc -> khong ve, cua duoc dem "khong nam sat khu vuc nao"
;;;     4. Nha cong cong: trong pham vi TUONG PHONG, phong co >= 2 cua phong (layer CUA PHONG) -> dat den
;;;        exit loi thoat o moi cua (phia trong phong); phong chi co 1 cua -> bo qua (ex:planroomexit)
;;;     5. Den exit MUI TEN: UU TIEN dat tai GIAO DIEM cua cac duong thoat nan, sau do bo tri doc tuyen sao cho
;;;        khoang cach giua cac den exit (DO THEO DUONG DI CHUYEN THOAT NAN, khong phai duong thang) < toi da (25 m);
;;;        diem dat cach cua thoat nan > 50 m -> dung exit 2 MUI TEN
;;;        (ex:planarrow). Mui ten 1 chieu la dynamic block co LAT (Flip): KHONG xoay / mirror, chi doi trang thai lat (ex:setflip)
;;;     6. Da co den exit cung ten gan do -> bo qua (chay lai khong trung). Xoay theo cua (tat duoc bang tham so)
;;;   DEN SU CO (ex:planemg / ex:planroom):
;;;     1. Moi vi tri den exit (ca 3 loai) co 1 den su co ke ben
;;;     2. Moi tu vach tuong (don / doi) co 1 den su co ke ben
;;;     3. Moi nut an bao chay (PbBlks) co 1 den su co; neu co tu vach tuong cach < 10 m thi chi dat o tu vach tuong
;;;     4. Den dat TIEP GIAP (sat canh) cac block tren, xoay theo block nguon, KHONG nam ngoai layer tuong bao / tuong phong
;;;     5. Nha cong cong: moi phong (TUONG PHONG) 1 den su co nam trong phong, huong vao trong phong
;;;     6. Ban kinh 1/4 khoang cach toi da chi tinh TRONG CUNG KHU VUC (den o khu vuc khac khong duoc che); khu vuc khac khong bi bo
;;;   DAY NOI (tuy chon, mac dinh tat): chi noi cac den CUNG khu vuc (>= 2 den); den su co -> layer DAY SU CO,
;;;     exit + mui ten + 2 mui ten -> layer DAY EXIT; bat dau tu den co x nho nhat, di lan den den gan nhat con lai;
;;;     polyline truc giao (cung hang / cot thi thang, nguoc lai 1 khuc vuong); dan lai trong polyline vung ve.
;;;     Layer day lay tu khai bao; chua khai bao thi hoi (chon 1 doi tuong tren layer).
;;;   Ton trong VUNG VE: quet chon (rb:pickwin) hoac POLYLINE chua vung ve (*pc:bnd*).
;;;   Dim den exit / su co: dung PCDIM (muc C).
;;;   Phu thuoc: PC_Core.lsp, PCKHAIBAO.lsp, PC_Rai (rb:winfilter, pc:*), PCBC (wr:blkins, wr:mkpl, wr:polyarea,
;;;              dr:doorbox, bm:props), Core (dm:exist, np:cum, np:ptat, np:sortkey)
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----

(rb:req "CORE")

(rb:req "KHAIBAO")


;; ---- tham so (chuoi, de UI truyen thang). Khoang cach: m ; lui / cua: mm ; dien tich: m2 ----
(defun ex:defaults ()
  (if (null *rb:un*)    (setq *rb:un* "mm"))
       ; loai cong trinh (dung chung voi PCCC / PCBC)
  (if (null *ex:what*)  (setq *ex:what* "BOTH")) ; EXIT | EMG | BOTH
  (if (null *ex:sp*)    (setq *ex:sp* "25"))     ; khoang cach toi da giua cac den exit (m)
  (if (null *ex:far*)   (setq *ex:far* "50"))    ; cach cua thoat nan > (m) thi dung exit 2 mui ten
  (if (null *ex:eoff*)  (setq *ex:eoff* "200"))  ; den exit lui khoi mep cua (mm)
  (if (null *ex:moff*)  (setq *ex:moff* "0"))    ; khe ho giua den su co va block ke ben (mm), 0 = sat nhau
  (if (null *ex:minw*)  (setq *ex:minw* "700"))  ; cua hep hon (mm) bi bo qua
  (if (null *ex:cabd*)  (setq *ex:cabd* "10"))   ; tu vach tuong - nut an gan hon (m): chi 1 den su co o tu
  (if (null *ex:mina*)  (setq *ex:mina* "2"))    ; khu vuc nho hon (m2) bi bo qua
  (if (null *ex:skip*)  (setq *ex:skip* "1"))    ; bo qua cho da co den
  (if (null *ex:rot*)   (setq *ex:rot* "1"))     ; xoay den exit theo phuong cua
  (if (null *ex:wire*)  (setq *ex:wire* "0"))    ; ve day noi
  (if (null *ex:del*)   (setq *ex:del* "0"))     ; xoa block mau sau khi ve
  (if (null *ex:arrleft*) (setq *ex:arrleft* "0")) ; "1" = block mui ten mau chi ve -X o trang thai mac dinh
  (if (null *ex:fname*) (setq *ex:fname* ""))      ; ten thong so LAT cua block mui ten ("" = tu nhan)
  (if (null *ex:jn*)    (setq *ex:jn* "1"))        ; "0" = tat uu tien dat den mui ten tai giao cat / nga ba
  (if (null *ex:bm*)    (setq *ex:bm* "1"))        ; "0" = tat uu tien dat den tai giao cat voi dam
  (setq *ex:nout* 0 *ex:nskip* 0 *ex:nnarrow* 0)
)


(defun ex:val (s / v)
  (setq v (if (and s (= (type s) 'STR)) (rb:num s)))
  (if v v 0.0)
)

(defun ex:fac () (cond ((= *rb:un* "mm") 1000.0) ((= *rb:un* "cm") 100.0) (T 1.0)))

(defun ex:m  (s) (* (ex:fac) (ex:val s)))
                 ; m  -> don vi ban ve
(defun ex:mm (s) (* (/ (ex:fac) 1000.0) (ex:val s)))
      ; mm -> don vi ban ve

;; So block ten nm trong ban ve hien hanh
(defun ex:cnt (nm / ss)
  (if (and nm (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 (kb:lesc nm)) (cons 410 (getvar "CTAB"))))))
    (sslength ss) 0)
)


;; Khoang cach nho nhat tu p den bien da giac
(defun ex:edist (p pts / a b m d)
  (setq a (last pts) m 1e99)
  (foreach b pts
    (setq d (rb:dseg p a b))
    (if (< d m) (setq m d))
    (setq a b))
  m
)


(defun ex:near (q lst d)
  (vl-some '(lambda (x) (< (distance q x) d)) lst)
)

(defun ex:nearin (q lst d pts)   ; co diem trong lst NAM TRONG da giac pts va cach q < d ?
  (vl-some '(lambda (x) (and (< (distance q x) d) (rb:inpoly x pts 1e-6))) lst)
)

(defun ex:dupl (q items d)
  (vl-some '(lambda (it) (< (distance q (cadr it)) d)) items)
)

(defun ex:covered (p lights sp)
  (vl-some '(lambda (q) (<= (distance p q) sp)) lights)
)

(defun ex:nearest (p lst / best bd q)
  (setq bd 1e99)
  (foreach q lst
    (if (< (distance p q) bd) (setq bd (distance p q) best q)))
  best
)

(defun ex:remove1 (x lst / done)
  (vl-remove-if '(lambda (e) (and (not done) (equal e x 1e-9) (setq done T))) lst)
)

;; Lam tron goc ve boi so cua 90 do (0 .. 3pi/2)
(defun ex:snap90 (ang / hp k)
  (setq hp (/ pi 2.0))
  (while (< ang 0.0) (setq ang (+ ang (* 2.0 pi))))
  (while (>= ang (* 2.0 pi)) (setq ang (- ang (* 2.0 pi))))
  (setq k (rem (fix (+ 0.5 (/ ang hp))) 4))
  (* k hp)
)

;; Nua kich thuoc lon nhat cua hop bao INSERT (don vi ban ve)
(defun ex:half (en / o mn mx r)
  (setq o (vlax-ename->vla-object en)
        r (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx)))
  (if (vl-catch-all-error-p r)
    0.0
    (progn
      (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
      (/ (max (- (car mx) (car mn)) (- (cadr mx) (cadr mn))) 2.0)))
)

;; Vi tri nam trong vung ve (khung quet + polyline), KHONG dem thong ke
(defun ex:inarea (p / w)
  (setq w *rb:win*)
  (and (or (null w)
           (and (<= (nth 0 w) (car p) (nth 2 w)) (<= (nth 1 w) (cadr p) (nth 3 w))))
       (pc:in p))
)

;; Danh sach ten block luu dang "A|B|C" trong registry
(defun ex:names (key / s)
  (if (setq s (rb:regr key)) (vl-remove "" (dr:split s "|")))
)

;; Cac INSERT co ten trong names (tru cac block trong excl): ((diem ename) ...)
(defun ex:blkpts (names excl / ss i en up flt out ip)
  (setq names (vl-remove nil names))
  (if names
    (progn
      (setq up (mapcar 'strcase names)
            flt (apply 'strcat (cons "`*U*" (mapcar '(lambda (n) (strcat "," (kb:lesc n))) names))))
      (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 flt) (cons 410 (getvar "CTAB")))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) i (1+ i))
            (if (and (not (member en excl)) (member (strcase (rb:blkname en)) up))
              (progn
                (setq ip (trans (cdr (assoc 10 (entget en))) en 0)
                      ip (list (car ip) (cadr ip)))
                (if (ex:inarea ip) (setq out (cons (list ip en) out))))))))))
  (reverse out)
)


;; Diem trong da giac xa bien nhat (lay mau luoi 24 x 24)
(defun ex:bestin (pts / bb i j p d best bd x0 y0 dx dy)
  (setq bb (pc:bbox pts) bd -1.0
        x0 (car bb) y0 (cadr bb) dx (/ (- (caddr bb) x0) 24.0) dy (/ (- (cadddr bb) y0) 24.0) i 0)
  (while (<= i 24)
    (setq j 0)
    (while (<= j 24)
      (setq p (list (+ x0 (* i dx)) (+ y0 (* j dy))))
      (if (rb:inpoly p pts 0.0)
        (progn (setq d (ex:edist p pts))
               (if (> d bd) (setq bd d best p))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  best
)


;; ---------------- KHU VUC ----------------
;; Moi khu vuc: (dien-tich pts loai chi-so), sap tang dan theo dien tich (np:sortkey, KHONG vl-sort).
;; loai "W" = tuong hanh lang (tuong bao bo qua) ; "R" = tuong phong (chi khi nha cong cong). Khu vuc < *ex:mina* m2 bi bo qua.
(defun ex:zones ( / fac mina en pts ar out rw i res z)
  (setq fac (ex:fac) mina (* (ex:val *ex:mina*) fac fac))
  (foreach en (rb:winfilter (rb:layerpolys *rb:lw* 3) "c")
    (setq pts (rb:polypts en))
    (if (and pts (>= (length pts) 3))
      (progn
        (setq ar (wr:polyarea pts))
        (if (>= ar mina) (setq out (cons (list ar pts "W") out))))))
  (if (setq rw (rb:regr "RoomWall"))
    (foreach en (rb:winfilter (rb:layerpolys rw 3) "c")
      (setq pts (rb:polypts en))
      (if (and pts (>= (length pts) 3))
        (progn
          (setq ar (wr:polyarea pts))
          (if (>= ar mina) (setq out (cons (list ar pts "R") out)))))))
  (setq out (np:sortkey (reverse out) 'car) i 0)
  (foreach z out
    (setq res (cons (list (car z) (cadr z) (caddr z) i) res) i (1+ i)))
  (reverse res)
)

;; Khu vuc NHO NHAT chua diem p (nil neu o ngoai moi khu vuc)
(defun ex:zoneof (p zones / res z)
  (foreach z zones
    (if (and (null res) (rb:inpoly p (cadr z) 1e-6)) (setq res z)))
  res
)

(defun ex:zidx (z) (if z (cadddr z) -1))


;; ---------------- CUA ----------------
;; (cx cy nam-ngang chieu-dai be-day) cua hop bao cua
(defun ex:dgeom (en / bx w h)
  (setq bx (dr:doorbox en)
        w (- (nth 2 bx) (nth 0 bx))
        h (- (nth 3 bx) (nth 1 bx)))
  (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (/ (+ (nth 1 bx) (nth 3 bx)) 2.0)
        (>= w h) (max w h) (min w h))
)

;; 2 diem ung vien (moi ben cua 1 diem), cach tam cua = be day / 2 + off
(defun ex:sides (g off / cx cy dd)
  (setq cx (car g) cy (cadr g) dd (+ (/ (nth 4 g) 2.0) off))
  (if (nth 2 g)
    (list (list cx (+ cy dd)) (list cx (- cy dd)))
    (list (list (+ cx dd) cy) (list (- cx dd) cy)))
)

(defun ex:rotdoor (g)
  (if (and (= *ex:rot* "1") (not (nth 2 g))) (/ pi 2.0) 0.0)
)

;; Goc xoay block theo HUONG VAO PHONG: huong tu tam cua (dx dy) -> den. Block mau quy uoc "dinh" (+Y)
;; huong vao phong khi cua nam ngang va phong o phia tren (goc 0). Phong o duoi -> 180, ben phai -> 270, ben trai -> 90.
(defun ex:rotdir (dx dy)
  (if (and (= *ex:rot* "1") (or (> (abs dx) 1e-9) (> (abs dy) 1e-9)))
    (ex:snap90 (- (atan dy dx) (/ pi 2.0)))
    0.0)
)

(defun ex:rotside (g q)
  (ex:rotdir (- (car q) (car g)) (- (cadr q) (cadr g)))
)


;; ---------------- LAP KE HOACH: EXIT ----------------
;; Moi phan tu: (chi-so-khu-vuc diem goc-xoay)
;; Den exit LOI THOAT tai cac cua tren layer CUA THOAT NAN
(defun ex:planexit (doors zones ref / out en g len eoff minw qs z1 z2 z q)
  (setq eoff (ex:mm *ex:eoff*) minw (ex:mm *ex:minw*))
  (foreach en doors
    (setq g (ex:dgeom en) len (nth 3 g))
    (if (< len minw)
      (setq *ex:nnarrow* (1+ *ex:nnarrow*))
      (progn
        (setq qs (ex:sides g eoff)
              z1 (ex:zoneof (car qs) zones)
              z2 (ex:zoneof (cadr qs) zones)
              z nil q nil)
        (cond
          ((and z1 z2) (if (<= (car z1) (car z2)) (setq z z1 q (car qs)) (setq z z2 q (cadr qs))))
          (z1 (setq z z1 q (car qs)))
          (z2 (setq z z2 q (cadr qs))))
        (cond
          ((null q) (setq *ex:nout* (1+ *ex:nout*)))
          ((not (pc:ok q)) nil)
          ((ex:dupl q out (ex:mm "300")) nil)
          ((and (= *ex:skip* "1")
                (dm:exist q ref (+ (/ len 2.0) (/ (nth 4 g) 2.0) eoff)))
           (setq *ex:nskip* (1+ *ex:nskip*)))
          (T (setq out (cons (list (ex:zidx z) q (ex:rotside g q)) out)))))))
  (reverse out)
)


;; Nha cong cong: moi TUONG PHONG co >= 2 cua phong -> den exit loi thoat o moi cua (phia TRONG phong)
(defun ex:planroomexit (zones rdoors ref planned / out z pts ds en g tol qs q p eoff minw)
  (setq eoff (ex:mm *ex:eoff*) minw (ex:mm *ex:minw*))
  (foreach z zones
    (if (= (caddr z) "R")
      (progn
        (setq pts (cadr z) ds nil)
        (foreach en rdoors
          (setq g (ex:dgeom en) tol (+ (/ (nth 3 g) 2.0) (nth 4 g)))
          (if (and (>= (nth 3 g) minw)
                   (<= (ex:edist (list (car g) (cadr g)) pts) tol))
            (setq ds (cons g ds))))
        (if (>= (length ds) 2)
          (foreach g (reverse ds)
            (setq qs (ex:sides g eoff) q nil)
            (foreach p qs
              (if (and (null q) (rb:inpoly p pts 1e-6)) (setq q p)))
            (cond
              ((null q) nil)
              ((not (pc:ok q)) nil)
              ((ex:dupl q (append planned out) (ex:mm "300")) nil)
              ((and (= *ex:skip* "1")
                    (dm:exist q ref (+ (/ (nth 3 g) 2.0) (/ (nth 4 g) 2.0) eoff)))
               (setq *ex:nskip* (1+ *ex:nskip*)))
              (T (setq out (cons (list (ex:zidx z) q (ex:rotside g q)) out)))))))))
  (reverse out)
)


;; Cac tuyen tren layer DUONG THOAT NAN: danh sach da tuyen ((x y) ...) (LINE / LWPOLYLINE / POLYLINE)
(defun ex:routes (lay / ss i en ed typ pts out p bb w)
  (if (and lay (setq ss (ssget "X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE") (cons 8 lay) (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0 w *rb:win*)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i) ed (entget en) typ (cdr (assoc 0 ed)))
        (setq pts (if (= typ "LINE")
                    (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))
                    (rb:polypts en)))
        (if (and pts (>= (length pts) 2))
          (progn
            (if (and (= typ "LWPOLYLINE") (= 1 (logand 1 (cdr (assoc 70 ed)))))
              (setq pts (append pts (list (car pts)))))
            (setq pts (mapcar '(lambda (p) (list (car p) (cadr p))) pts)
                  bb (pc:bbox pts))
            (if (or (null w)
                    (and (<= (nth 0 bb) (nth 2 w)) (>= (nth 2 bb) (nth 0 w))
                         (<= (nth 1 bb) (nth 3 w)) (>= (nth 3 bb) (nth 1 w))))
              (setq out (cons pts out))))))))
  (reverse out)
)


;; ---- Tien ich cho den exit MUI TEN: giao nhau duong thoat nan, giao voi DAM ----
;; Cac giao diem giua 2 da tuyen r1, r2 (bo diem trung cach nhau < tol): ((x y) ...)
;;  (1) cat nhau (X) hoac cham nhau (T) - dung inters
;;  (2) NGA BA HO: dau mut cua tuyen nay cach tuyen kia <= snap va nam o GIUA tuyen kia (khong phai dau mut)
;;      (ban ve thuong ve nhanh ngan hon tuyen chinh mot doan nho nen inters khong thay)
(defun ex:routeints (r1 r2 tol snap / k1 k2 a b c d p out c1 c2 e cl pt)
  (setq k1 0)
  (while (< k1 (1- (length r1)))
    (setq a (nth k1 r1) b (nth (1+ k1) r1) k2 0)
    (while (< k2 (1- (length r2)))
      (setq c (nth k2 r2) d (nth (1+ k2) r2))
      (if (setq p (inters a b c d T))
        (if (not (vl-some '(lambda (q) (< (distance p q) tol)) out))
          (setq out (cons (list (car p) (cadr p)) out))))
      (setq k2 (1+ k2)))
    (setq k1 (1+ k1)))
  (setq c1 (np:cum r1) c2 (np:cum r2))
  (foreach e (list (car r1) (last r1))
    (setq cl (np:closest e r2 c2))
    (if (and cl (<= (caddr cl) snap) (> (cadr cl) snap) (< (cadr cl) (- (last c2) snap)))
      (progn
        (setq pt (car cl))
        (if (not (vl-some '(lambda (q) (< (distance pt q) tol)) out))
          (setq out (cons (list (car pt) (cadr pt)) out))))))
  (foreach e (list (car r2) (last r2))
    (setq cl (np:closest e r1 c1))
    (if (and cl (<= (caddr cl) snap) (> (cadr cl) snap) (< (cadr cl) (- (last c1) snap)))
      (progn
        (setq pt (car cl))
        (if (not (vl-some '(lambda (q) (< (distance pt q) tol)) out))
          (setq out (cons (list (car pt) (cadr pt)) out))))))
  (reverse out)
)

;; Huong thoat nan tai diem pp (cach d doc tuyen r): (goc-xoay loai ux uy)
;; loai "A1" (1 mui ten, huong ve cua thoat nan gan nhat) | "A2" (2 mui ten, khi xa cua > *ex:far*)
;; (ux uy) = vector don vi HUONG THOAT NAN cua mui ten 1 chieu.
;; A1: block mui ten la dynamic block co thong so LAT (Flip) -> KHONG XOAY, KHONG mirror / scale am; goc-xoay luon 0,
;;     huong mui ten dat bang cach doi trang thai lat theo (ux uy) (ex:setflip).
;; A2: block 2 mui ten doi xung, chi xoay 0 / 90 do theo truc tuyen.
(defun ex:arrowat (r cum d pp dcs dl far / tot a b tx ty c0 fwd dmin kind rot l)
  (setq tot (last cum)
        a (np:ptat r cum (max 0.0 (- d dl)))
        b (np:ptat r cum (min tot (+ d dl)))
        tx (- (car b) (car a)) ty (- (cadr b) (cadr a))
        dmin (if dcs (distance pp (ex:nearest pp dcs)))
        kind (if (and dmin (> dmin far)) "A2" "A1"))
  (if (and (< (abs tx) 1e-9) (< (abs ty) 1e-9)) (setq tx 1.0 ty 0.0))
  (if (= kind "A2")
    (setq rot (if (>= (abs tx) (abs ty)) 0.0 (/ pi 2.0)))
    (progn
      (if dcs
        (progn
          (setq c0 (ex:nearest pp dcs)
                fwd (<= (distance b c0) (distance a c0)))
          (if (not fwd) (setq tx (- tx) ty (- ty)))))
      (setq rot 0.0)))
  (setq l (sqrt (+ (* tx tx) (* ty ty))))
  (list rot kind (/ tx l) (/ ty l))
)

;; Cac vi tri (khoang cach doc tuyen r, tang dan) noi tuyen CAT VUONG GOC qua 1 dam (polyline kin tren layer DAM):
;; vi tri = giua doan tuyen nam trong dam. Chi nhan khi ca 2 canh dam bi cat deu vuong goc tuyen (lech <= 15 do).
(defun ex:beamcross (r cum beams / out bp n j k a b c d p hits s1 s2 cr pf lst h1 h2 m dm)
  (foreach bp beams
    (setq hits nil n (length bp) j 0)
    (while (< j n)
      (setq c (nth j bp) d (nth (rem (1+ j) n) bp) k 0)
      (while (< k (1- (length r)))
        (setq a (nth k r) b (nth (1+ k) r))
        (if (setq p (inters a b c d T))
          (progn
            (setq s1 (distance a b) s2 (distance c d))
            (if (and (> s1 1e-9) (> s2 1e-9))
              (progn
                (setq cr (abs (- (* (- (car b) (car a)) (- (cadr d) (cadr c)))
                                 (* (- (cadr b) (cadr a)) (- (car d) (car c)))))
                      pf (>= (/ cr (* s1 s2)) 0.9659))      ; sin(75 do)
                (setq hits (cons (list (+ (nth k cum) (distance a p)) (list (car p) (cadr p)) pf) hits))))))
        (setq k (1+ k)))
      (setq j (1+ j)))
    (if hits
      (progn
        ;; sap tang theo khoang cach, bo diem trung (di qua dinh dam)
        (setq lst nil)
        (foreach h (np:sortkey hits 'car)
          (if (or (null lst) (> (- (car h) (car (car lst))) 1e-6))
            (setq lst (cons h lst))))
        (setq lst (reverse lst))
        ;; ghep cap lien tiep (vao dam - ra dam)
        (while (>= (length lst) 2)
          (setq h1 (car lst) h2 (cadr lst) lst (cddr lst))
          (if (and (caddr h1) (caddr h2))
            (progn
              (setq dm (/ (+ (car h1) (car h2)) 2.0)
                    m (np:ptat r cum dm))
              (if (rb:inpoly m bp 1e-6) (setq out (cons dm out)))))))))
  (if out (vl-sort out '<))     ; chi la danh sach so, trung nhau khong anh huong
)


;; KHOANG CACH THEO DUONG DI CHUYEN THOAT NAN (khong phai duong thang / cheo):
;; mau o vi tri d (do dai doc tuyen tinh tu dau tuyen, tong dai tot) co duoc phu boi 1 trong cac den rl khong.
;; rl = ((s perp) ...): s = vi tri hinh chieu cua den len tuyen (do dai doc tuyen), perp = khoang cach tu den toi tuyen.
;; Quang duong = |s - d| + perp (di doc tuyen toi cho den, roi re vao den). Tuyen kin (dau = cuoi): lay chieu ngan hon.
(defun ex:pcovered (d rl tot closed sp)
  (vl-some '(lambda (e / dd)
              (setq dd (abs (- (car e) d)))
              (if (and closed (> dd (/ tot 2.0))) (setq dd (- tot dd)))
              (<= (+ dd (cadr e)) sp))
           rl)
)


;; Den exit MUI TEN / 2 MUI TEN doc duong thoat nan. Moi phan tu: (chi-so diem goc-xoay loai ux uy), loai "A1" | "A2"
;; dcs = tam cac cua thoat nan ; lights = vi tri cac den exit da co / se ve ; beams = cac polyline DAM (da loc vung) ; gap = khoang
;; dich den khoi tam giao nhau
;;  1) UU TIEN: tai moi GIAO DIEM (X, T, ke ca nga ba ho <= 300 mm) cua cac duong thoat nan: moi tuyen di qua co 1 den,
;;     dich them gap theo huong thoat nan cua tuyen do. Cac den nay dat TRUOC, la diem co dinh cua buoc 2
;;  2) Doc tuyen: bo tri tiep sao cho khoang cach giua cac den exit < *ex:sp* (dung 98% de bao dam nho hon han).
;;     Khoang cach do THEO DUONG DI CHUYEN THOAT NAN (do dai doc tuyen), KHONG phai duong thang / cheo (ex:pcovered).
;;     Chi tinh cac den nam gan tuyen (<= 2 m) la phu cho tuyen do (den cua tuyen song song khac KHONG che tuyen nay).
;;     Den dat xa nhat con trong tam phu cua den truoc; NEU trong 30% *ex:sp* phia sau co vi tri tuyen cat VUONG GOC dam
;;     thi UU TIEN dat tai giao diem tuyen / dam do
(defun ex:planarrow (routes dcs lights zones beams gap / out sp spm far ds r cum tot n i d p prev pp dd dmin kind rot dl ar
                     tol snp rt rl nr ia ib jp x cl bl db bw rr cc mx c1 closed)
  (setq sp (ex:m *ex:sp*) spm (* 0.98 sp) far (ex:m *ex:far*) ds (/ sp 50.0) dl (* 2.0 ds) bw (* 0.3 sp)
        tol (ex:mm "50") snp (ex:mm "300") rt (ex:m "2")
        nr (length routes) *ex:njct* 0 *ex:nbeam* 0)
  ;; 1) giao nhau giua cac duong thoat nan (*ex:jn* = "0": bo qua buoc nay)
  (setq ia (if (= *ex:jn* "0") nr 0))
  (while (< ia nr)
    (setq ib (1+ ia))
    (while (< ib nr)
      (foreach x (ex:routeints (nth ia routes) (nth ib routes) tol snp)
        (if (not (vl-some '(lambda (q) (< (distance x q) tol)) jp))
          (setq jp (cons x jp))))
      (setq ib (1+ ib)))
    (setq ia (1+ ia)))
  (foreach x (reverse jp)
    (foreach r routes
      (setq cum (np:cum r) cl (np:closest x r cum))
      (if (and cl (< (caddr cl) snp) (> (last cum) 1e-6))
        (progn
          (setq ar (ex:arrowat r cum (cadr cl) x dcs dl far)
                pp (list (+ (car x) (* gap (nth 2 ar))) (+ (cadr x) (* gap (nth 3 ar)))))
          (cond
            ((not (pc:ok pp)) nil)
            ((ex:covered pp lights (* 0.5 gap)) nil)
            (T (setq out (cons (list (ex:zidx (ex:zoneof pp zones)) pp (car ar) (cadr ar) (nth 2 ar) (nth 3 ar)) out)
                     lights (cons pp lights)
                     *ex:njct* (1+ *ex:njct*))))))))
  ;; 2) doc tuyen
  (foreach r routes
    (setq cum (np:cum r) tot (last cum))
    (if (> tot 1e-6)
      (progn
        (setq n (max 1 (fix (+ 0.999999 (/ tot ds)))) i 0 prev nil
              bl (if (and beams (/= *ex:bm* "0")) (ex:beamcross r cum beams))
              closed (equal (car r) (last r) 1e-6)
              rl nil)
        ;; chi cac den nam gan tuyen nay moi tinh la phu cho tuyen nay; luu (vi-tri-doc-tuyen, khoang-cach-toi-tuyen)
        (foreach q lights
          (setq c1 (np:closest q r cum))
          (if (and c1 (< (caddr c1) rt))
            (setq rl (cons (list (cadr c1) (caddr c1)) rl))))
        (while (<= i n)
          (setq d (* i (/ tot n)) p (np:ptat r cum d))
          (if (not (ex:pcovered d rl tot closed spm))
            (progn
              ;; dat tai mau truoc do (xa nhat con trong tam phu cua den truoc); mau dau tien thi dat tai chinh no
              (if prev (setq pp (car prev) dd (cadr prev)) (setq pp p dd d))
              ;; uu tien giao diem tuyen / dam (vuong goc) trong khoang [dd - bw, dd]
              (if (and prev bl)
                (progn
                  (setq db nil)
                  (foreach x bl
                    (if (and (<= x dd) (>= x (- dd bw)) (or (null db) (> x db))) (setq db x)))
                  (if db
                    (setq dd db pp (np:ptat r cum db) *ex:nbeam* (1+ *ex:nbeam*)))))
              (if (pc:ok pp)
                (progn
                  (setq ar (ex:arrowat r cum dd pp dcs dl far))
                  (setq out (cons (list (ex:zidx (ex:zoneof pp zones)) pp (car ar) (cadr ar) (nth 2 ar) (nth 3 ar)) out))))
              ;; vi tri ngoai polyline vung ve van tinh la da phu (tranh bao cao lap)
              (setq lights (cons pp lights) rl (cons (list dd 0.0) rl))))
          (setq prev (list p d) i (1+ i))))))
  (reverse out)
)


;; ---------------- LAP KE HOACH: SU CO ----------------
;; Diem ke ben diem p (cach dist), nam TRONG khu vuc z, xa bien nhat (thu 8 huong)
(defun ex:adjacent (p z dist / k a c best bd d)
  (setq k 0 bd -1.0)
  (while (< k 8)
    (setq a (* k (/ pi 4.0))
          c (list (+ (car p) (* dist (cos a))) (+ (cadr p) (* dist (sin a)))))
    (if (rb:inpoly c (cadr z) 1e-6)
      (progn
        (setq d (ex:edist c (cadr z)))
        (if (> d bd) (setq bd d best c))))
    (setq k (1+ k)))
  best
)


;; Hop bao (x0 y0 x1 y1) theo truc the gioi cua 1 INSERT (nil neu loi)
(defun ex:bbox (en / o r mn mx)
  (setq o (vlax-ename->vla-object en)
        r (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx)))
  (if (vl-catch-all-error-p r)
    nil
    (progn
      (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
      (list (car mn) (cadr mn) (car mx) (cadr mx))))
)

;; Mau block den su co: (rong cao lech-tam-x lech-tam-y goc-xoay-mau); lech tam = tam hop bao - diem chen
(defun ex:tpl (ref / b ip ed)
  (setq b (ex:bbox ref) ed (entget ref))
  (if b
    (progn
      (setq ip (trans (cdr (assoc 10 ed)) ref 0))
      (list (- (caddr b) (car b)) (- (cadddr b) (cadr b))
            (- (/ (+ (car b) (caddr b)) 2.0) (car ip))
            (- (/ (+ (cadr b) (cadddr b)) 2.0) (cadr ip))
            (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0)))
    (list 0.0 0.0 0.0 0.0 0.0))
)

;; Khi chen block mau voi goc xoay rot, ti le k: (nua-rong nua-cao lech-tam-x lech-tam-y) theo truc the gioi
(defun ex:emgeom (tpl rot k / th c s sw w h vx vy)
  (setq th (- rot (nth 4 tpl)) c (cos th) s (sin th)
        c (if (< (abs c) 1e-6) 0.0 c)
        s (if (< (abs s) 1e-6) 0.0 s)
        sw (> (abs s) 0.5)
        w (nth 0 tpl) h (nth 1 tpl) vx (nth 2 tpl) vy (nth 3 tpl))
  (list (* k (/ (if sw h w) 2.0)) (* k (/ (if sw w h) 2.0))
        (* k (- (* vx c) (* vy s))) (* k (+ (* vx s) (* vy c))))
)


;; srcs: ((diem ename loai) ...) loai "E" exit | "C" tu vach tuong | "B" nut an bao chay
;; Den su co: XOAY THEO block nguon (lam tron 90 do), TIEP GIAP canh cua block nguon (khe ho *ex:moff*, mac dinh 0),
;; can giua theo canh tiep giap, nam hoan toan trong khu vuc chua nguon. Chon 1 trong 4 huong, uu tien huong xa bien nhat.
(defun ex:planemg (zones srcs ref existing / out cabs cabd gap tpl k s p ent kind z sb scx scy shx shy rot g hx hy ox oy
                                              best bd d dr ds tx ty pts ok md q ed)
  (setq gap (ex:mm *ex:moff*) cabd (ex:m *ex:cabd*)
        tpl (ex:tpl ref) k (rb:sratio ref)
        cabs (mapcar 'car (vl-remove-if-not '(lambda (x) (= (caddr x) "C")) srcs)))
  (foreach s srcs
    (setq p (car s) ent (cadr s) kind (caddr s))
    (cond
      ((and (= kind "B") (ex:near p cabs cabd)) nil)          ; nut an gan tu vach tuong: chi 1 den o tu
      ((null (setq z (ex:zoneof p zones))) nil)               ; ngoai moi khu vuc tuong bao
      ((null (setq sb (ex:bbox ent))) nil)
      (T
       (setq ed (entget ent) pts (cadr z)
             scx (/ (+ (car sb) (caddr sb)) 2.0) scy (/ (+ (cadr sb) (cadddr sb)) 2.0)
             shx (/ (- (caddr sb) (car sb)) 2.0) shy (/ (- (cadddr sb) (cadr sb)) 2.0)
             rot (ex:snap90 (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
             g (ex:emgeom tpl rot k)
             hx (car g) hy (cadr g) ox (caddr g) oy (cadddr g)
             best nil bd -1.0)
       (foreach md '(0 1)                                      ; 0: ca 4 goc den trong khu vuc ; 1: chi tam
         (if (null best)
           (foreach dr '((1.0 0.0) (-1.0 0.0) (0.0 1.0) (0.0 -1.0))
             (setq ds (if (/= (car dr) 0.0) (+ shx hx gap) (+ shy hy gap))
                   tx (+ scx (* ds (car dr))) ty (+ scy (* ds (cadr dr)))
                   ok (and (rb:inpoly (list tx ty) pts 1e-6)
                           (or (= md 1)
                               (and (rb:inpoly (list (- tx hx) (- ty hy)) pts 1e-6)
                                    (rb:inpoly (list (+ tx hx) (- ty hy)) pts 1e-6)
                                    (rb:inpoly (list (+ tx hx) (+ ty hy)) pts 1e-6)
                                    (rb:inpoly (list (- tx hx) (+ ty hy)) pts 1e-6)))))
             (if ok
               (progn
                 (setq d (ex:edist (list tx ty) pts))
                 (if (> d bd) (setq bd d best (list tx ty ds))))))))
       (cond
         ((null best) nil)
         (T
          ;; diem chen = tam den - lech tam (de hop bao den cham dung canh block nguon)
          (setq q (list (- (car best) ox) (- (cadr best) oy)))
          (cond
            ((not (pc:ok q)) nil)
            ((ex:nearin q (append existing (mapcar 'cadr out)) (* 0.5 (max (caddr best) 1e-6)) pts)
             (setq *ex:nskip* (1+ *ex:nskip*)))
            (T (setq out (cons (list (ex:zidx z) q rot) out)))))))))
  (reverse out)
)


;; Nha cong cong: moi polyline TUONG PHONG = 1 khu vuc, dat den su co TRONG khu vuc do.
;; Den xoay theo phuong CUA PHONG (cua ngang -> 0, cua dung -> 90, giong den exit; tat bang *ex:rot*),
;; dat ngay trong cua, tiep giap phia trong. Phong khong cua -> diem xa bien nhat.
;; Quy tac 1/4: chi bo qua khi CUNG KHU VUC da co den su co cach < 1/4 khoang cach toi da. Den cua khu vuc khac KHONG duoc tinh.
(defun ex:planroom (zones rdoors ref existing / out z pts g en tol ds q p rot sp4 moff tpl k geo hx hy ox oy n tx ty h pr ok nm)
  (setq sp4 (/ (ex:m *ex:sp*) 4.0) moff (ex:mm *ex:moff*)
        tpl (ex:tpl ref) k (rb:sratio ref))
  (foreach z zones
    (if (= (caddr z) "R")
      (progn
        (setq pts (cadr z) ds nil q nil rot 0.0)
        (foreach en rdoors
          (setq g (ex:dgeom en) tol (+ (/ (nth 3 g) 2.0) (nth 4 g)))
          (if (and (null ds) (<= (ex:edist (list (car g) (cadr g)) pts) tol))
            (setq ds g)))
        (if ds
          (progn
            (setq nm nil)
            ;; phap tuyen vao phong: thu 2 phia cua, nhan phia co diem nam trong phong; xoay HUONG VAO PHONG
            (foreach n (if (nth 2 ds) '((0.0 1.0) (0.0 -1.0)) '((1.0 0.0) (-1.0 0.0)))
              (if (null nm)
                (progn
                  (setq rot (ex:rotdir (car n) (cadr n))
                        geo (ex:emgeom tpl rot k)
                        hx (car geo) hy (cadr geo) ox (caddr geo) oy (cadddr geo)
                        h (if (/= (car n) 0.0) hx hy)
                        tx (+ (car ds) (* (car n) (+ (/ (nth 4 ds) 2.0) h moff)))
                        ty (+ (cadr ds) (* (cadr n) (+ (/ (nth 4 ds) 2.0) h moff))))
                  (if (rb:inpoly (list tx ty) pts 1e-6)
                    (setq nm n q (list (- tx ox) (- ty oy)))))))
            (if (null nm) (setq rot 0.0))))
        (if (null q) (progn (setq p (ex:bestin pts)) (if p (setq q p rot 0.0))))
        (cond
          ((null q) nil)
          ((not (pc:ok q)) nil)
          ((ex:nearin q (append existing (mapcar 'cadr out)) sp4 pts)
           (setq *ex:nskip* (1+ *ex:nskip*)))
          (T (setq out (cons (list (ex:zidx z) q rot) out)))))))
  (reverse out)
)


;; ---------------- VE ----------------
(defun ex:insert (nm ref items / it n)
  (setq n 0)
  (foreach it items
    (if (wr:blkins nm ref (list (car (cadr it)) (cadr (cadr it)) 0.0) (caddr it))
      (setq n (1+ n))))
  n
)

;; ---- Thong so LAT (Flip) cua dynamic block mui ten ----
;; Gia tri thong so -> chuoi de in
(defun ex:vstr (v)
  (cond ((= (type v) 'STR) v) ((numberp v) (rtos v 2 2)) (T "?"))
)

(defun ex:propval (p / v)
  (setq v (vl-catch-all-apply '(lambda () (vlax-variant-value (vla-get-value p)))))
  (if (vl-catch-all-error-p v) nil v)
)

;; Cac gia tri cho phep cua thong so (nil neu khong co)
(defun ex:propallowed (p / r)
  (setq r (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value (vla-get-allowedvalues p))))))
  (if (and r (not (vl-catch-all-error-p r)))
    (mapcar '(lambda (x) (if (= (type x) 'VARIANT) (vlax-variant-value x) x)) r))
)

;; Thong so LAT cua block: ten = *ex:fname* neu co, khong thi thong so ghi duoc dau tien co ten *FLIP*,*LAT*,*MIRROR*,*HUONG*,*DIR*
(defun ex:flipprop (obj / lst p out nm)
  (setq lst (bm:props obj))
  (if (listp lst)
    (foreach p lst
      (if (and (null out)
               (equal (vla-get-readonly p) :vlax-false)
               (progn
                 (setq nm (strcase (vla-get-propertyname p)))
                 (if (and *ex:fname* (/= *ex:fname* ""))
                   (= nm (strcase *ex:fname*))
                   (wcmatch nm "*FLIP*,*LAT*,*MIRROR*,*HUONG*,*DIR*"))))
        (setq out p))))
  out
)

;; want = nil: giu trang thai mac dinh cua block ; T: doi sang trang thai lat nguoc lai. Tra ve T neu thanh cong
(defun ex:flipto (obj want / p cv cur ty alt r v)
  (setq p (ex:flipprop obj))
  (cond
    ((null p) nil)
    ((null want) T)
    (T
     (setq cv (vl-catch-all-apply 'vla-get-value (list p)))
     (if (vl-catch-all-error-p cv)
       nil
       (progn
         (setq cur (vlax-variant-value cv) ty (vlax-variant-type cv))
         (cond
           ((numberp cur) (setq alt (if (zerop (fix cur)) 1 0)))
           ((= (type cur) 'STR)
            (foreach v (ex:propallowed p)
              (if (and (null alt) (= (type v) 'STR) (/= (strcase v) (strcase cur))) (setq alt v)))))
         (if alt
           (progn
             (setq r (vl-catch-all-apply 'vla-put-value
                       (list p (vlax-make-variant (if (= ty vlax-vbDouble) (float alt) alt) ty))))
             (not (vl-catch-all-error-p r)))))))))

;; Dat huong mui ten cua block obj theo vector huong thoat nan (ux uy), CHI doi trang thai lat.
;; Quy uoc: trang thai mac dinh cua block mau chi ve +X (phai / len tren khi truc chinh la Y);
;; *ex:arrleft* = "1" neu block mau chi ve -X.
(defun ex:setflip (obj ux uy / key)
  (setq key (if (>= (abs ux) (abs uy)) ux uy))
  (ex:flipto obj (if (= *ex:arrleft* "1") (> key 0.0) (< key 0.0)))
)


;; Nhu ex:insert nhung loai "A2" dung block n2 / ref r2, con lai block n1 / ref r1.
;; Loai "A1" (mui ten 1 chieu): chen goc 0, KHONG xoay / mirror, chi dat thong so lat. Loai "A2": xoay 0 / 90 nhu truoc
(defun ex:insertk (items n1 n2 r1 r2 / it n a2 obj warned)
  (setq n 0)
  (foreach it items
    (setq a2 (= (nth 3 it) "A2")
          obj (wr:blkins (if a2 n2 n1) (if a2 r2 r1)
                         (list (car (cadr it)) (cadr (cadr it)) 0.0)
                         (if a2 (caddr it) 0.0)))
    (if obj
      (progn
        (setq n (1+ n))
        (if (not a2)
          (progn
            (if (and (not warned) (null (ex:flipprop obj)))
              (progn
                (setq warned T)
                (princ "\n  CANH BAO: block den exit mui ten khong co thong so LAT (Flip) ghi duoc - khong doi duoc huong mui ten.")
                (princ "\n            Go PCEXFLIP de xem thong so; neu ten khac, dat (setq *ex:fname* \"<ten thong so>\").")))
            (ex:setflip obj (nth 4 it) (nth 5 it)))))))
  n
)


;; Layer day: lay tu khai bao; chua khai bao -> HOI (chon 1 doi tuong tren layer), huy -> layer mac dinh dflt
(defun ex:layer (key dflt msg / nm)
  (setq nm (rb:regr key))
  (if (or (null nm) (not (tblsearch "LAYER" nm)))
    (progn
      (princ (strcat "\nChua khai bao layer day (" key ")."))
      (setq nm (rb:picklayer msg))
      (if nm (rb:regw key nm))))
  (if (null nm) (setq nm dflt))
  (if (not (tblsearch "LAYER" nm))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 nm) '(70 . 0) '(62 . 1) '(6 . "Continuous"))))
  (if (tblsearch "LAYER" nm) nm "0")
)


;; Noi cac den CUNG khu vuc (>= 2 den): bat dau tu den x nho nhat, di lan den den gan nhat con lai,
;; polyline truc giao (thang neu cung hang / cot, nguoc lai 1 khuc vuong, chon goc nam trong khu vuc), dan lai trong polyline vung ve
(defun ex:wire (items zones lay / keys it k grp cur nxt pts n z tol bd c1 c2 q)
  (setq tol (ex:mm "0.5") n 0)
  (foreach it items
    (if (and (>= (car it) 0) (not (member (car it) keys))) (setq keys (cons (car it) keys))))
  (foreach k (reverse keys)
    (setq grp (mapcar 'cadr (vl-remove-if-not '(lambda (x) (= (car x) k)) items)))
    (if (> (length grp) 1)
      (progn
        (setq z (nth k zones)
              cur (car (np:sortkey grp 'car))
              grp (ex:remove1 cur grp)
              pts (list cur))
        (while grp
          (setq nxt (car grp) bd (distance nxt cur))
          (foreach q grp
            (if (< (distance q cur) bd) (setq bd (distance q cur) nxt q)))
          (if (and (> (abs (- (car nxt) (car cur))) tol) (> (abs (- (cadr nxt) (cadr cur))) tol))
            (progn
              (setq c1 (list (car nxt) (cadr cur)) c2 (list (car cur) (cadr nxt)))
              (setq pts (append pts
                                (list (cond ((and z (rb:inpoly c1 (cadr z) 1e-6)) c1)
                                            ((and z (rb:inpoly c2 (cadr z) 1e-6)) c2)
                                            (T c1)))))))
          (setq pts (append pts (list nxt)) cur nxt grp (ex:remove1 nxt grp)))
        (setq pts (pc:fitpath pts))
        (if (> (length pts) 1) (progn (wr:mkpl pts lay 0.0) (setq n (1+ n)))))))
  n
)


;; ---------------- CHAY ----------------
(defun ex:doexit (zones pub exn arn a2n exref arref a2ref / doors rdoors pe pr pa ne na routes dcs lights lay tpl gap beams)
  (setq *ex:nskip* 0 *ex:nout* 0 *ex:nnarrow* 0
        doors (rb:winfilter (rb:layerpolys *rb:ld* 3) "c")
        pe (ex:planexit doors zones exref))
  (if (and pub *rb:lrd*)
    (setq rdoors (rb:winfilter (rb:layerpolys *rb:lrd* 3) "c")
          pr (ex:planroomexit zones rdoors exref pe)))
  (setq pe (append pe pr)
        ne (ex:insert exn exref pe))
  (princ (strcat "\n  Den exit loi thoat: " (itoa ne) " den / " (itoa (length doors)) " cua thoat nan"
                 (if pr (strcat " + " (itoa (length pr)) " den o cua phong") "")
                 (if (> *ex:nskip* 0) (strcat ", da co san " (itoa *ex:nskip*)) "")
                 (if (> *ex:nnarrow* 0) (strcat ", " (itoa *ex:nnarrow*) " cua hep bo qua") "")
                 (if (> *ex:nout* 0) (strcat ", " (itoa *ex:nout*) " cua khong nam sat khu vuc nao") "")
                 "."))
  ;; mui ten doc duong thoat nan (chi khi da khai bao layer DUONG THOAT NAN + 2 block mui ten)
  (if (and *rb:lpath* arn a2n arref a2ref)
    (progn
      (setq routes (ex:routes *rb:lpath*)
            dcs (mapcar '(lambda (en / g) (setq g (ex:dgeom en)) (list (car g) (cadr g))) doors)
            lights (mapcar 'cadr pe))
      (if (= *ex:skip* "1")
        (setq lights (append lights (mapcar 'car (ex:blkpts (list exn arn a2n) (list exref arref a2ref))))))
      (setq tpl (if arref (ex:tpl arref))
            gap (if tpl (* (rb:sratio arref) (max (nth 0 tpl) (nth 1 tpl))) 0.0)
            gap (if (> gap 1e-6) gap (ex:mm "500"))
            beams (if *rb:lb*
                    (mapcar '(lambda (e) (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts e)))
                            (rb:winfilter (rb:layerpolys *rb:lb* 3) "o")))
            pa (ex:planarrow routes dcs lights zones beams gap)
            na (ex:insertk pa arn a2n arref a2ref))
      (princ (strcat "\n  Den exit mui ten / 2 mui ten: " (itoa na) " den tren " (itoa (length routes)) " tuyen duong thoat nan"
                     " (" (itoa *ex:njct*) " den o giao nhau duong thoat nan, " (itoa *ex:nbeam*) " den dat tai giao diem vuong goc voi dam)."))
      (setq pe (append pe (mapcar '(lambda (x) (list (car x) (cadr x) (caddr x))) pa))))
    (princ "\n  (Chua khai bao layer DUONG THOAT NAN / block exit mui ten: bo qua mui ten.)"))
  (if (= *ex:wire* "1")
    (progn
      (setq lay (ex:layer "ExWire" "DTP_DAY_EXIT" "\nChon 1 doi tuong tren layer DAY EXIT de noi: "))
      (princ (strcat "\n  Day exit: " (itoa (ex:wire pe zones lay)) " doan.")))))


(defun ex:doemg (zones pub emn emref exn arn a2n exref arref a2ref / srcs it existing pm pr ne rdoors lay)
  (setq *ex:nskip* 0
        existing (if (= *ex:skip* "1") (mapcar 'car (ex:blkpts (list emn) (list emref)))))
  (foreach it (ex:blkpts (list exn arn a2n) (list exref arref a2ref))
    (setq srcs (cons (list (car it) (cadr it) "E") srcs)))
  (foreach it (ex:blkpts (vl-remove nil (list (rb:regr "CabS") (rb:regr "CabD"))) nil)
    (setq srcs (cons (list (car it) (cadr it) "C") srcs)))
  (foreach it (ex:blkpts (ex:names "PbBlks") nil)
    (setq srcs (cons (list (car it) (cadr it) "B") srcs)))
  (setq srcs (reverse srcs)
        pm (ex:planemg zones srcs emref existing))
  (if (and pub (rb:regr "RoomWall"))
    (progn
      (if *rb:lrd* (setq rdoors (rb:winfilter (rb:layerpolys *rb:lrd* 3) "c")))
      (setq pr (ex:planroom zones rdoors emref (append existing (mapcar 'cadr pm))))))
  (setq ne (ex:insert emn emref (append pm pr)))
  (princ (strcat "\n  Den su co: " (itoa ne) " den (" (itoa (length pm)) " ke ben exit / tu vach tuong / nut an"
                 (if pr (strcat ", " (itoa (length pr)) " trong phong") "") ")"
                 (if (> *ex:nskip* 0) (strcat ", bo qua " (itoa *ex:nskip*) " cho da co den") "") "."))
  (if (= *ex:wire* "1")
    (progn
      (setq lay (ex:layer "EmWire" "DTP_DAY_SU_CO" "\nChon 1 doi tuong tren layer DAY SU CO de noi: "))
      (princ (strcat "\n  Day su co: " (itoa (ex:wire (append pm pr) zones lay)) " doan.")))))


(defun ex:run1 (what / pub zones exn arn a2n emn exref arref a2ref emref)
  (setq pub T
        zones (ex:zones))
  (if (null zones)
    (princ "\nKhong co khu vuc (polyline tuong) nao trong vung ve / dien tich qua nho.")
    (progn
      (princ (strcat "\nPCEX [" (if pub "NHA CONG CONG" "NHA XUONG, KHO (F5)") "]: " (itoa (length zones)) " khu vuc."))
      (setq exn (rb:regr "ExBlk") arn (rb:regr "ExArr") a2n (rb:regr "Ex2Arr") emn (rb:regr "EmBlk")
            exref (rb:findblk exn) arref (rb:findblk arn) a2ref (rb:findblk a2n) emref (rb:findblk emn))
      (if (member what '("EXIT" "BOTH"))
        (ex:doexit zones pub exn arn a2n exref arref a2ref))
      (if (member what '("EMG" "BOTH"))
        (ex:doemg zones pub emn emref exn arn a2n exref arref a2ref))
      (if (= *ex:del* "1")
        (foreach r (list exref arref a2ref emref)
          (if (and r (entget r)) (entdel r))))))
  T
)


;; Diem vao: what = "EXIT" | "EMG" | "BOTH"
(defun ex:run (what / spec r ex em)
  (ex:defaults)
  (kb:load)
  (rb:dscmsg)
  (setq ex (member what '("EXIT" "BOTH"))
        em (member what '("EMG" "BOTH"))
        spec (append
               '(("Wall|RoomWall" "LANY" "Layer TUONG BAO hoac TUONG PHONG"))
               (if ex '(("ExBlk" "B" "Block DEN EXIT LOI THOAT") ("Door" "L" "Layer CUA THOAT NAN")))
               (if (and ex (rb:regr "ExitPath"))
                 '(("ExitPath" "L" "Layer DUONG THOAT NAN") ("ExArr" "B" "Block DEN EXIT MUI TEN") ("Ex2Arr" "B" "Block DEN EXIT 2 MUI TEN")))
               (if (and ex (rb:regr "RoomDoor")) '(("RoomDoor" "L" "Layer CUA PHONG")))
               (if em '(("EmBlk" "B" "Block DEN SU CO")))))
  (if (rb:need "PCEX - Den exit / den su co" spec)
    (progn
      (kb:load)
      (rb:ubegin)
      (setq r (vl-catch-all-apply 'ex:run1 (list what)))
      (rb:uend)
      (if (vl-catch-all-error-p r)
        (princ (strcat "\nLoi PCEX: " (vl-catch-all-error-message r))))
      (pc:report)
      T))
)


;; Trang thai: khai bao + so luong da co trong ban ve
(defun pcex:status ( / ex em)
  (ex:defaults)
  (kb:load)
  (setq ex (rb:regr "ExBlk") em (rb:regr "EmBlk"))
  (princ (strcat "\nPCEX [" "NHA CONG CONG" "] - Den exit: " (cond (ex) (T "(chua khai bao)"))
                 (if ex (strcat " [" (itoa (ex:cnt ex)) " trong ban ve]") "")
                 " | Mui ten: " (cond ((rb:regr "ExArr")) (T "(chua khai bao)"))
                 " | 2 mui ten: " (cond ((rb:regr "Ex2Arr")) (T "(chua khai bao)"))
                 " | Den su co: " (cond (em) (T "(chua khai bao)"))
                 (if em (strcat " [" (itoa (ex:cnt em)) " trong ban ve]") "")))
  (princ (strcat "\n  Day exit: " (cond ((rb:regr "ExWire")) (T "(se hoi)"))
                 " | Day su co: " (cond ((rb:regr "EmWire")) (T "(se hoi)"))
                 " | Layer cua: " (cond ((rb:regr "Door")) (T "(chua khai bao)"))
                 " | Duong thoat nan: " (cond ((rb:regr "ExitPath")) (T "(chua khai bao)"))))
  (princ (strcat "\n  Khoang cach exit toi da " *ex:sp* " m, exit 2 mui ten khi xa cua > " *ex:far* " m, exit lui " *ex:eoff*
                 " mm, khe ho den su co " *ex:moff* " mm, cua toi thieu " *ex:minw* " mm. Vung ve: " (rb:desc-win)
                 (if *pc:bnd* (strcat " / " (pc:desc)) "")))
  (princ)
)

(defun pcex:go (what) (ex:run (if (member what '("EXIT" "EMG" "BOTH")) what "BOTH")) (princ))


;; Chan doan thong so dynamic cua block mui ten / 2 mui ten (xem thong so LAT)
(defun c:PCEXFLIP ( / key nm ref obj lst p av)
  (ex:defaults)
  (kb:load)
  (foreach key '("ExArr" "Ex2Arr")
    (setq nm (rb:regr key))
    (princ (strcat "\n[" key "] " (cond (nm) (T "(chua khai bao)"))))
    (if (and nm (setq ref (rb:findblk nm)))
      (progn
        (setq obj (vlax-ename->vla-object ref)
              lst (bm:props obj))
        (if (and (listp lst) lst)
          (foreach p lst
            (princ (strcat "\n   - " (vla-get-propertyname p) " = " (ex:vstr (ex:propval p))
                           (if (equal (vla-get-readonly p) :vlax-true) "  (chi doc)" "")
                           (if (setq av (ex:propallowed p))
                             (strcat "  | cho phep: " (apply 'strcat (mapcar '(lambda (v) (strcat (ex:vstr v) " ")) av)))
                             ""))))
          (princ "\n   (khong phai dynamic block)"))
        (princ (strcat "\n   -> thong so LAT se dung: "
                       (cond ((setq p (ex:flipprop obj)) (vla-get-propertyname p))
                             (T "(KHONG TIM THAY - dat *ex:fname* = ten thong so)")))))
      (if nm (princ "\n   (khong thay block mau trong ban ve)"))))
  (princ)
)


(defun c:PCEX ( / r)
  ;; Giao dien PCEX chuyen sang DLL (PCLPAREX); giu nguyen cac ham nghiep vu Lisp.
  (setq r (vl-catch-all-apply '(lambda () (command "PCLPAREX"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien PCEX. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)


(rb:modreg "EX")

;;;@@@ END MODULE PCEX @@@

;;;@@@ BEGIN MODULE PCDIM @@@


(setq *pc:loading* "PCDIM")

;;; ============================================================
;;; PCDIM.lsp - DIM TU DONG khoang cach (lenh PCDIM)
;;;   Tach ra tu cac lisp ve. Dim theo cac block DA CO tren ban ve:
;;;     A. Dau phun  (+ tuy chon: 1 day dim giua cac nhanh dau phun toi layer DAM)
;;;     B. Dau bao chay: dau bao khoi / nhiet / beam ; nut an bao chay
;;;        + Dim dau bao (khoi/nhiet) toi layer DINH MAI (khoang cach vuong goc toi duong dinh mai)
;;;        + Chuong / den / nut an (block khai bao PbBlks): dim DAT RA NGOAI TUONG ; o GOC CHU L dim theo goc tuong (qua dinh goc)
;;;     C. He thong den exit, su co: den exit ; den su co
;;;   Dim chuoi (dau phun/exit/su co/chuong den nut an) dat RA NGOAI layer TUONG, cach tuong 1 khoang NHAP TRONG HOP THOAI.
;;   RIENG dau bao (khoi/nhiet/beam) mac dinh dat TRONG tuong ; chuong/den/nut an dat NGOAI tuong => khong chong len nhau.
;;   (Van doi duoc tung nhom bang o "Ngoai tuong / Trong tuong" trong hop thoai.)
;;;   [SUA] Moi gian phong (polyline khep kin layer TUONG HANH LANG / TUONG PHONG) dim DAY DU theo 2 phuong (ngang + doc):
;;;         moi hang / moi cot thiet bi dim toi TUONG GAN NHAT trong TAT CA polyline tuong hanh lang + tuong phong (dm:wh).
;;;
;;;   Dung khai bao tu PCKHAIBAO (block, layer tuong, kieu dim). Chay lai khong dim trung.
;;;   Phu thuoc: PC_Core.lsp, PCKHAIBAO.lsp ; beam: goi them PCBC.lsp (bm:getcal) luc chay
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----

(rb:req "CORE")

(rb:req "KHAIBAO")


;; (Dim luon bat khi chay PCDIM)
(defun dm:on () T)

(setq *dm:mode* nil *dm:lvl* nil *dm:inside* nil *dm:all* nil *dm:wmode* nil *dm:allwp* nil)

(setq *dm:cutwp* nil)
   ; *dm:wmode* = "NOWALL" (chi dim giua cac block) | "WALLONLY" (chi dim tu block dau/cuoi toi tuong) | nil (ca hai)   ; *dm:mode* = "BEAM" khi dim day nhanh -> dam ; *dm:lvl* = hau to khoa dedupe cua day dim thu 2

;; In vet tung buoc (de dinh vi loi). Tat bang: (setq *dm:trace* nil)
(if (null (boundp '*dm:trace*)) (setq *dm:trace* nil))

(defun dm:tr (s) (if *dm:trace* (princ (strcat "\n    . " s))) (princ))


;; Sap xep on dinh theo key (fn ap len tung phan tu); giu nguyen phan tu trung key.
;; Thay np:sortkey cua PC_Core de PCDIM khong phu thuoc ham ngoai.
(defun dm:sortkey (lst fn / out x k pre post)
  (foreach x lst
    (setq k (apply fn (list x)) pre nil post out)
    (while (and post (<= (car (car post)) k))
      (setq pre (cons (car post) pre) post (cdr post)))
    (setq out (append (reverse pre) (list (cons k x)) post)))
  (mapcar 'cdr out)
)


;; Goi ham co bat loi: loi chi in ra (kem nhan buoc), khong lam dung ca lenh
(defun dm:try (tag fn args / r)
  (setq r (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p r)
    (progn (princ (strcat "\n  [dm:" tag "] " (vl-catch-all-error-message r))) nil)
    r)
)


;; Kieu dim theo ty le ban ve (NHAP TAY): 1/100 -> DTP_DIM100 ; 1/50 -> DTP_DIM50 ; 1/200 -> DTP_DIM200 ... (lay trong ban ve)
(if (null *pcd:scale*) (setq *pcd:scale* "100"))

(defun dm:dstyle ()
  (strcat "DTP_DIM" (if (and *pcd:scale* (/= *pcd:scale* "")) *pcd:scale* "100"))
)


(defun dm:layer ( / nm ld fl ce)
  (setq nm "DTP_DIM")   ; layer dim co dinh; tu tao neu chua co
  (if (not (tblsearch "LAYER" nm))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 nm) '(70 . 0) '(62 . 3) '(6 . "Continuous"))))
  ;; layer dang tat / dong bang thi bat + mo de dat dim duoc
  (if (setq ld (tblsearch "LAYER" nm))
    (progn
      (setq fl (cdr (assoc 70 ld)))
      (if (or (= 1 (logand 1 fl)) (< (cdr (assoc 62 ld)) 0))
        (progn
          (setq ce (getvar "CMDECHO"))
          (setvar "CMDECHO" 0)
          (vl-catch-all-apply
            '(lambda () (command "_.-layer" "_T" nm "_ON" nm "")))
          (setvar "CMDECHO" ce)))))
  (if (tblsearch "LAYER" nm) nm nil)
)


;; Danh sach layer trong ban ve (cho hop thoai chon layer dim); luon co layer mac dinh
(defun pcd:laylist ( / r out nm def)
  (setq def "DTP_DIM" r (tblnext "LAYER" T))
  (while r
    (setq nm (cdr (assoc 2 r)))
    (if (not (vl-string-search "|" nm)) (setq out (cons nm out)))
    (setq r (tblnext "LAYER")))
  (if (not (member (strcase def) (mapcar 'strcase out))) (setq out (cons def out)))
  (vl-sort out '(lambda (a b) (< (strcase a) (strcase b))))
)



;; Khoang dat dim cho 1 day cl (cac diem (key x y [z])) theo huong away, tinh theo tuong wp:
;;  - NGOAI tuong (*dm:inside* = nil): khoang tu day toi tuong (tuong xa nhat trong cac diem) + *dm:woff*
;;  - TRONG tuong (*dm:inside* = T)  : khoang tu day toi tuong - *dm:woff* (dim nam trong tuong, cach tuong *dm:woff*;
;;                                      toi thieu 0.2 m ke tu day de khong de len block)
;; Khong co tuong / chua dat *dm:woff* -> off0 (cach dat cu).
(defun dm:chofs (cl away wp off0 / m mi h p fc)
  (if (and wp *dm:woff*)
    (progn
      (setq fc (cond (*dm:fac* *dm:fac*) (T 1000.0)))
      (foreach p cl
        (setq h (dm:wallhit (list (cadr p) (caddr p)) away wp))
        (if h
          (progn
            (if (or (null m) (> h m)) (setq m h))
            (if (or (null mi) (< h mi)) (setq mi h)))))
      (cond
        ((null m) off0)
        ;; TRONG tuong: lay tuong GAN nhat de duong dim luon nam trong tuong
        (*dm:inside* (max (- mi *dm:woff*) (* 0.2 fc)))
        (T (+ m *dm:woff*))))
    off0)
)

;; Gan nhan day dim (xdata PCDIM) de nhan ra day dim thu 2 khi chay lai (chong dim trung)
(defun dm:tag (lv / en ed)
  (setq en (entlast))
  (if (and en (setq ed (entget en)) (= (cdr (assoc 0 ed)) "DIMENSION"))
    (progn
      (if (null (tblsearch "APPID" "PCDIM")) (regapp "PCDIM"))
      (vl-catch-all-apply 'entmod
        (list (append ed (list (list -3 (list "PCDIM" (cons 1000 lv)))))))))
  (princ)
)


;; Gom cac diem (key . pt) da sap theo key thanh cac cum co key cach nhau <= tol
(defun dm:clus (items tol / out cur pk x)
  ;; np:sortkey (khong xoa phan tu trung khoa). vl-sort se XOA cac diem co key bang nhau
  ;; => ca hang/cot dau phun thang hang tuyet doi bi mat diem, khong dim duoc.
  (setq items (dm:sortkey items 'car))
  (foreach x items
    (if (and cur (<= (- (car x) pk) tol))
      (setq cur (cons x cur))
      (progn (if cur (setq out (cons (reverse cur) out)))
             (setq cur (list x))))
    (setq pk (car x)))
  (if cur (setq out (cons (reverse cur) out)))
  (reverse out)
)


;; Cum dien hinh: nhieu diem nhat, bang nhau -> cum dau tien (key nho nhat = sat mep)
(defun dm:best (cls / b x)
  (foreach x cls
    (if (or (null b) (> (length x) (length b))) (setq b x)))
  b
)


;; Dim cac khoang lien tiep trong 1 cum; axis = vector don vi cua phuong hang,
;; away = vector don vi huong dat dim (ra ngoai luoi); off = khoang dat dim; mn = khoang nho nhat dim
(defun dm:key (a b / k1 k2)
  (setq k1 (strcat (rtos (car a) 2 0) "," (rtos (cadr a) 2 0))
        k2 (strcat (rtos (car b) 2 0) "," (rtos (cadr b) 2 0)))
  (if (< k1 k2) (strcat k1 "|" k2) (strcat k2 "|" k1))
)


;; Khoang tu p theo huong d (don vi) toi canh gan nhat cua da giac wp; nil neu khong cat
(defun dm:wallhit (p d wp / a b ex ey den t1 s1 best)
  (setq a (last wp))
  (foreach b wp
    (setq ex (- (car b) (car a)) ey (- (cadr b) (cadr a))
          den (- (* (car d) ey) (* (cadr d) ex)))
    (if (> (abs den) 1e-12)
      (progn
        (setq t1 (/ (- (* (- (car a) (car p)) ey) (* (- (cadr a) (cadr p)) ex)) den)
              s1 (/ (- (* (- (car a) (car p)) (cadr d)) (* (- (cadr a) (cadr p)) (car d))) den))
        (if (and (> t1 1e-6) (>= s1 -1e-9) (<= s1 1.000000001)
                 (or (null best) (< t1 best)))
          (setq best t1))))
    (setq a b))
  best
)


;; Khoang tu p theo huong d toi TUONG GAN NHAT trong TAT CA cac polyline tuong da khai bao
;; (khu vuc dang dim wp + moi polyline TUONG HANH LANG + TUONG PHONG *dm:allwp*).
;; Nhu vay thiet bi trong 1 gian phong luon dim toi tuong ngay truoc mat theo ca 2 phuong (ngang / doc),
;; ke ca tuong phong nam trong hanh lang hoac tuong hanh lang long ben trong.
(defun dm:wh (p d wp / best h w)
  (setq best (dm:wallhit p d wp))
  (foreach w *dm:allwp*
    (if (> (length w) 2)
      (progn
        (setq h (dm:wallhit p d w))
        (if (and h (or (null best) (< h best))) (setq best h)))))
  best
)

;; 1 dim aligned a-b, dat doi ve phia away mot khoang off (bo qua dim da co)
(defun dm:wkey (a b mid / q dx dy l ux uy pa pb)
  (setq q (* 0.02 (cond (*dm:fac* *dm:fac*) (T 1000.0))))   ; o luoi ~20 mm
  ;; NHA CONG CONG: khoa co ca vi tri duong dim (W...) de cac phong / hang giong het nhau (cung khoang) van duoc dim day du
  (strcat "W" (itoa (fix (+ 0.5 (/ (car mid) q)))) ","
              (itoa (fix (+ 0.5 (/ (cadr mid) q)))) ","
              (itoa (fix (+ 0.5 (/ (distance (list (car a) (cadr a)) (list (car b) (cadr b))) q)))))
)

;; Gan DIMEXO (khoang cach chan dim cach diem goc) cho dim e = v (don vi da chia DIMSCALE)
;; bang xdata DSTYLE cua dim => chan dim bat dau tu tuong bao, khong chay xuyen vao ben trong
(defun dm:exo (e v / ed)
  (if (and e (setq ed (entget e '("ACAD"))) (= (cdr (assoc 0 ed)) "DIMENSION") (not (assoc -3 ed)))
    (vl-catch-all-apply 'entmod
      (list (append ed (list (list -3 (list "ACAD" '(1000 . "DSTYLE") '(1002 . "{")
                                            (cons 1070 42) (cons 1040 v) '(1002 . "}"))))))))
  (princ)
)

;; Cat chan dim tai tuong bao (*dm:cutwp* = polyline tuong cua khu vuc dang dim; chi khi dim NGOAI tuong):
;; khoang tu 2 diem toi tuong theo huong away gan bang nhau va nho hon khoang toi duong dim
(defun dm:cutext (a b away off / fc ta tb ds)
  (if (and *dm:cutwp* (not *dm:inside*))
    (progn
      (setq fc (cond (*dm:fac* *dm:fac*) (T 1000.0))
            ta (dm:wallhit (list (car a) (cadr a)) away *dm:cutwp*)
            tb (dm:wallhit (list (car b) (cadr b)) away *dm:cutwp*))
      (if (and ta tb
               (> ta (* 0.02 fc)) (> tb (* 0.02 fc))
               (< (abs (- ta tb)) (* 0.01 fc))
               (< (/ (+ ta tb) 2.0) (- off (* 0.02 fc))))
        (progn
          (setq ds (getvar "DIMSCALE"))
          (if (or (null ds) (<= ds 1e-9)) (setq ds 1.0))
          (dm:exo (entlast) (/ (/ (+ ta tb) 2.0) ds))))))
  (princ)
)

(defun dm:one (a b away off mn / mid k k2)
  (if (> (distance (list (car a) (cadr a)) (list (car b) (cadr b))) mn)
    (progn
      (setq k (if *dm:lvl* (strcat (dm:key a b) "#" *dm:lvl*) (dm:key a b)))
      (setq mid (list (+ (/ (+ (car a) (car b)) 2.0) (* off (car away)))
                      (+ (/ (+ (cadr a) (cadr b)) 2.0) (* off (cadr away)))
                      0.0))
      ;; che do TAT CA: cac hang/cot cung vi tri duong dim + cung chieu dai chi dim 1 lan
      (setq k2 (if *dm:all* (dm:wkey a b mid)))
      (if (or (member k *dm:done*) (and k2 (member k2 *dm:done*)))
        0
        (progn
          (setq *dm:done* (cons k *dm:done*))
          (if k2 (setq *dm:done* (cons k2 *dm:done*)))
          (dm:tr "one: command dimaligned")
          (command "_.dimaligned"
                   "_non" (trans (list (car a) (cadr a) 0.0) 0 1)
                   "_non" (trans (list (car b) (cadr b) 0.0) 0 1)
                   "_non" (trans mid 0 1))
          (dm:cutext a b away off)
          (if *dm:lvl* (dm:tag *dm:lvl*))
          1)))
    0)
)


;; Dim cac khoang lien tiep trong 1 cum + khoang tu 2 block dau/cuoi toi TUONG (wp);
;; axis = vector don vi phuong hang, away = huong dat dim (ra ngoai luoi)
(defun dm:chain (cl axis away off mn wp / pts a b n f l hf hl)
  ;; p = (key x y [z]) ; sap theo hinh chieu len axis, dung np:sortkey de khong mat diem trung
  (setq pts (mapcar 'cdr (dm:sortkey cl '(lambda (p) (+ (* (cadr p) (car axis)) (* (caddr p) (cadr axis)))))))
  (dm:tr "chain: da sap xep")
  (setq n 0 f (car pts) l (last pts))
  ;; khoang tu tuong toi block dau va tu block cuoi toi tuong
  (if (and wp f (/= *dm:wmode* "NOWALL"))
    (progn
      (setq hf (dm:wh f (list (- (car axis)) (- (cadr axis))) wp)
            hl (dm:wh l axis wp))
      ;; nha cong cong + che do TAT CA: thiet bi dung 1 minh trong hang/cot van dim DU: tuong -> thiet bi -> tuong (ca 2 phia)
      (if (and *dm:all* (null (cdr pts)) (null hf) (null hl))
        (princ (strcat "\n  [khong dim duoc theo phuong nay] thiet bi tai (" (rtos (car f) 2 1) "," (rtos (cadr f) 2 1)
                       ") khong tim thay tuong")))
      (if hf (setq n (+ n (dm:one (list (- (car f) (* hf (car axis))) (- (cadr f) (* hf (cadr axis)))) f away off mn))))
      (if hl (setq n (+ n (dm:one l (list (+ (car l) (* hl (car axis))) (+ (cadr l) (* hl (cadr axis)))) away off mn))))))
  (while (and (cdr pts) (/= *dm:wmode* "WALLONLY"))
    (setq a (car pts) b (cadr pts) pts (cdr pts))
    (setq n (+ n (dm:one a b away off mn))))
  n
)



;; Moi giao diem (khoang cach t > 0 doc huong d don vi) cua tia tu p voi cac doan segs
(defun dm:rayall (p d segs / out sg a b ex ey den t1 s1)
  (foreach sg segs
    (setq a (car sg) b (cadr sg)
          ex (- (car b) (car a)) ey (- (cadr b) (cadr a))
          den (- (* (car d) ey) (* (cadr d) ex)))
    (if (> (abs den) 1e-12)
      (progn
        (setq t1 (/ (- (* (- (car a) (car p)) ey) (* (- (cadr a) (cadr p)) ex)) den)
              s1 (/ (- (* (- (car a) (car p)) (cadr d)) (* (- (cadr a) (cadr p)) (car d))) den))
        (if (and (> t1 1e-6) (>= s1 -1e-9) (<= s1 1.000000001))
          (setq out (cons t1 out))))))
  (vl-sort out '<)
)


;; Danh sach diem cua day dim thu 2 doc theo axis: ((pt . co-phai-giao-diem-dam) ...) theo thu tu.
;;  dam -> dau phun 1 -> ... -> dau phun n -> dam ; chi them dam khi tia cat qua dam that su:
;;  - truoc dau phun dau / sau dau phun cuoi: dam gan nhat, neu gan hon tuong
;;  - giua 2 dau phun ke nhau: moi giao diem voi dam (mep dam)
(defun dm:bmentries (cl axis wp segs / pts f l nd hf hl tb ts a b dd tl lst fc)
  (setq fc (cond (*dm:fac* *dm:fac*) (T 1000.0)) tl (* 0.002 fc))
  (setq pts (mapcar 'cdr (dm:sortkey cl '(lambda (p) (+ (* (cadr p) (car axis)) (* (caddr p) (cadr axis)))))))
  (setq f (car pts) l (last pts) nd (list (- (car axis)) (- (cadr axis))))
  (setq hf (if wp (dm:wallhit f nd wp)) tb (dm:rayall f nd segs))
  (if (and tb (or (null hf) (< (car tb) hf)))
    (setq lst (list (cons (list (- (car f) (* (car tb) (car axis))) (- (cadr f) (* (car tb) (cadr axis))) 0.0) T))))
  (setq a nil)
  (foreach b pts
    (if a
      (progn
        (setq dd (distance (list (car a) (cadr a)) (list (car b) (cadr b))) ts nil)
        (foreach tb (dm:rayall a axis segs)
          (if (and (< tb (- dd 1e-6)) (or (null ts) (> (- tb (car ts)) tl)))
            (setq ts (cons tb ts))))
        (foreach tb (reverse ts)
          (setq lst (cons (cons (list (+ (car a) (* tb (car axis))) (+ (cadr a) (* tb (cadr axis))) 0.0) T) lst)))))
    (setq lst (cons (cons b nil) lst) a b))
  (setq hl (if wp (dm:wallhit l axis wp)) tb (dm:rayall l axis segs))
  (if (and tb (or (null hl) (< (car tb) hl)))
    (setq lst (cons (cons (list (+ (car l) (* (car tb) (car axis))) (+ (cadr l) (* (car tb) (cadr axis))) 0.0) T) lst)))
  (reverse lst)
)

;; So giao diem dam cua 1 day (de biet phuong nao co dam)
(defun dm:bmscore (cl axis wp segs / n e)
  (setq n 0)
  (foreach e (dm:bmentries cl axis wp segs) (if (cdr e) (setq n (1+ n))))
  n
)


;; Day dim thu 2: dam -> nhanh 1 -> nhanh 2 -> ... -> dam, doc theo axis.
;; Doan nam trong be rong dam (<= 0.75 m giua 2 mep dam) bi bo qua.
(defun dm:chainbm (cl axis away off mn wp segs / lst e1 e2 p q n fc)
  (setq fc (cond (*dm:fac* *dm:fac*) (T 1000.0)) n 0)
  (setq lst (dm:bmentries cl axis wp segs))
  (while (cdr lst)
    (setq e1 (car lst) e2 (cadr lst) lst (cdr lst))
    (setq p (car e1) q (car e2))
    (if (not (and (cdr e1) (cdr e2)
                  (<= (distance (list (car p) (cadr p)) (list (car q) (cadr q))) (* 0.75 fc))))
      (setq n (+ n (dm:one p q away off mn)))))
  n
)


;; Chon day tot nhat theo 1 phuong: moi cum (cac dau phun thang hang theo phuong vuong goc axis),
;; lay cum co nhieu giao diem dam nhat, bang nhau -> cum nhieu dau phun hon. -> (score len cum)
(defun dm:bmpick (cls axis wp segs / best c sc)
  (foreach c cls
    (setq sc (dm:bmscore c axis wp segs))
    (if (or (null best)
            (> sc (car best))
            (and (= sc (car best)) (> (length c) (cadr best))))
      (setq best (list sc (length c) c))))
  best
)


;; Dim 1 khu vuc, che do DAM: chi dim theo PHUONG CO DAM (tia tu dau phun cat qua dam).
;; Hai phuong deu co dam -> phuong it dau phun hon (day giua cac nhanh); khong phuong nao co dam -> khong dim.
;; Dat o khoang cach 1.2 m (day thu 2, ngoai day dim thuong).
(defun dm:zonebm (u pts fac wp / v tol off mn itu itv br bc ch ax aw segs)
  (setq v (list (- (cadr u)) (car u))
        tol (* 0.02 fac) off (* 1.2 fac) mn (* 0.05 fac) segs *dm:beamsegs*)
  (if (> (length pts) 0)
    (progn
      ;; phuong u (day chay doc u, cac dau phun cung toa do v)
      (setq itv (mapcar '(lambda (p) (cons (+ (* (car p) (car v)) (* (cadr p) (cadr v))) p)) pts))
      (setq br (dm:bmpick (dm:clus itv tol) u wp segs))
      ;; phuong v (day chay doc v, cac dau phun cung toa do u)
      (setq itu (mapcar '(lambda (p) (cons (+ (* (car p) (car u)) (* (cadr p) (cadr u))) p)) pts))
      (setq bc (dm:bmpick (dm:clus itu tol) v wp segs))
      (cond
        ((and br bc (> (car br) 0) (> (car bc) 0))
         (if (< (cadr br) (cadr bc))
           (setq ch (caddr br) ax u aw (list (- (car v)) (- (cadr v))))
           (setq ch (caddr bc) ax v aw (list (- (car u)) (- (cadr u))))))
        ((and br (> (car br) 0))
         (setq ch (caddr br) ax u aw (list (- (car v)) (- (cadr v)))))
        ((and bc (> (car bc) 0))
         (setq ch (caddr bc) ax v aw (list (- (car u)) (- (cadr u))))))))
  ;; Nha xuong / kho (*pcd:beamtop* = T): dim nhanh -> dam dat phia TREN (dim khoang cach nhanh o phia duoi)
  (if (and ch (eq ax u) *pcd:beamtop*)
    (progn
      (setq aw (if (>= (cadr v) 0.0) v (list (- (car v)) (- (cadr v)))))
      (princ "\n  dim nhanh -> dam dat phia TREN (nha xuong / kho).")))
  (cond
    (ch
     (setq *dm:lvl* "2")
     (dm:chainbm ch ax aw
                 (cond ((not (and wp *dm:woff*)) off)
                       (*dm:inside* (max (- (dm:chofs ch aw wp 0.0) (* 0.6 fac)) (* 0.2 fac)))
                       (T (+ (dm:chofs ch aw wp 0.0) (* 0.6 fac))))
                 mn wp segs))
    (T (princ "\n  khu vuc nay: khong co dam cat qua theo phuong nao tu dau phun -> khong dim.") 0))
)


;; TRONG tuong: duong dim dat SAT day block (khong tinh theo tuong), chon vi tri it de len thong tin nhat.
;; Thu cac khoang 0.5/0.8/1.1/1.5 m phia away roi phia doi dien; dem doi tuong cat doan dim (ssget fence),
;; lay vi tri co it doi tuong nhat (bang nhau -> uu tien phia away, khoang nho).
(defun dm:insofs (cl away axis / fc pts f l best bc sgn m c n p1 p2 ss done)
  (setq fc (cond (*dm:fac* *dm:fac*) (T 1000.0)))
  (setq pts (mapcar 'cdr (dm:sortkey cl '(lambda (p) (+ (* (cadr p) (car axis)) (* (caddr p) (cadr axis)))))))
  (setq f (car pts) l (last pts))
  (if (or (null (cdr pts))
          (< (distance (list (car f) (cadr f)) (list (car l) (cadr l))) 1e-6))
    (* 0.6 fc)
    (progn
      (foreach sgn '(1.0 -1.0)
        (foreach m '(0.5 0.8 1.1 1.5)
          (if (not done)
            (progn
              (setq c (* sgn m fc))
              (setq p1 (list (+ (car f) (* c (car away))) (+ (cadr f) (* c (cadr away))))
                    p2 (list (+ (car l) (* c (car away))) (+ (cadr l) (* c (cadr away)))))
              (setq ss (vl-catch-all-apply 'ssget (list "_F" (list p1 p2))))
              (setq n (if (and ss (not (vl-catch-all-error-p ss))) (sslength ss) 0))
              (if (or (null bc) (< n bc)) (setq bc n best c))
              (if (= n 0) (setq done T))))))
      best))
)

(defun dm:zofs (cl away axis wp off0)
  (if *dm:inside* (dm:insofs cl away axis) (dm:chofs cl away wp off0))
)


;; Cac diem "le" (khong nam trong hang/cot >= 2 diem nao) -> dim ngang + doc toi DAU BAO GAN NHAT
;; (uu tien diem da duoc dim trong hang/cot; chi dung diem le khac khi khong co diem nao khac).
;; Hai dim tao tam giac vuong: p -> goc c doc u ; c -> nn doc v ; dat ve phia tuong gan nhat.
(defun dm:orphans (u v pts crs ccs wp off mn / cov orp done n p q x cl nn dmin d du c au av dn)
  (setq n 0)
  (foreach cl (append crs ccs)
    (if (> (length cl) 1) (foreach x cl (setq cov (cons (cdr x) cov)))))
  (foreach p pts (if (not (member p cov)) (setq orp (cons p orp))))
  (setq orp (reverse orp)
        au (list (- (car v)) (- (cadr v)))
        av (list (- (car u)) (- (cadr u))))
  (foreach p orp
    (setq nn nil dmin nil)
    (foreach q (if cov cov pts)
      (if (> (distance (list (car p) (cadr p)) (list (car q) (cadr q))) 1e-6)
        (progn
          (setq d (distance (list (car p) (cadr p)) (list (car q) (cadr q))))
          (if (or (null dmin) (< d dmin)) (setq nn q dmin d)))))
    (if (and nn
             (not (and (null cov) (setq dn (assoc nn done)) (equal (cdr dn) p 1e-9))))
      (progn
        (setq done (cons (cons p nn) done))
        (setq du (+ (* (- (car nn) (car p)) (car u)) (* (- (cadr nn) (cadr p)) (cadr u)))
              c  (list (+ (car p) (* du (car u))) (+ (cadr p) (* du (cadr u)))))
        (setq n (+ n (dm:one p c au (dm:zofs (list (list 0 (car p) (cadr p))) au u wp off) mn)))
        (setq n (+ n (dm:one c nn av (dm:zofs (list (list 0 (car c) (cadr c))) av v wp off) mn))))))
  n
)


;; Dim 1 khu vuc: u = vector phuong hang, pts = cac diem block cua khu vuc
(defun dm:zone (u pts fac wp / v tol off mn itu itv cr cc crs ccs nr nc pw lone res)
  ;; nha cong cong + TAT CA + nhom chi dim giua cac thiet bi (NOWALL): khu vuc chi co 1 thiet bi (khong co thiet bi ben canh)
  ;; -> tam thoi dim ca toi tuong de thiet bi do van co dim
  (setq lone (and *dm:all* pts (null (cdr pts)) (equal *dm:wmode* "NOWALL")))
  (if lone (setq *dm:wmode* nil))
  (setq v   (list (- (cadr u)) (car u))
        tol (* 0.02 fac) off (* 0.6 fac) mn (* 0.05 fac)
        nr 0 nc 0
        ;; nha cong cong + che do TAT CA + co dim toi tuong: thiet bi dung 1 minh trong hang/cot cung duoc dim (tuong -> thiet bi -> tuong)
        pw (and *dm:all* (/= *dm:wmode* "NOWALL")))
  (if (or (> (length pts) 1) (and *dm:all* pts))
    (progn
      ;; HANG: cac diem cung toa do v; chay doc u; dat dim phia -v
      (setq itv (mapcar '(lambda (p) (cons (+ (* (car p) (car v)) (* (cadr p) (cadr v))) p)) pts))
      (dm:tr "zone: clus hang")
      ;; *dm:all* = T : dim TAT CA cac hang (cum >= 2 diem) ; nil : chi hang dien hinh
      (setq crs (if *dm:all*
                  (vl-remove-if '(lambda (c) (< (length c) (if (and (> (length pts) 1) (not pw)) 2 1))) (dm:clus itv tol))
                  (list (dm:best (dm:clus itv tol)))))
      (foreach cr crs
        (if (and cr (or *dm:all* (> (length cr) 1)))
          (setq nr (+ nr (dm:chain cr u (list (- (car v)) (- (cadr v)))
                                   (dm:zofs cr (list (- (car v)) (- (cadr v))) u wp off) mn
                                   wp)))))
      ;; COT: cac diem cung toa do u; chay doc v; dat dim phia -u
      (setq itu (mapcar '(lambda (p) (cons (+ (* (car p) (car u)) (* (cadr p) (cadr u))) p)) pts))
      (dm:tr "zone: clus cot")
      (setq ccs (if *dm:all*
                  (vl-remove-if '(lambda (c) (< (length c) (if (and (> (length pts) 1) (not pw)) 2 1))) (dm:clus itu tol))
                  (list (dm:best (dm:clus itu tol)))))
      (foreach cc ccs
        (if (and cc (or *dm:all* (> (length cc) 1)))
          (setq nc (+ nc (dm:chain cc v (list (- (car u)) (- (cadr u)))
                                   (dm:zofs cc (list (- (car u)) (- (cadr u))) v wp off) mn
                                   wp)))))))
  (setq res (+ nr nc (if (and *dm:all* (> (length pts) 1) (/= *dm:wmode* "WALLONLY") (not pw)) (dm:orphans u v pts crs ccs wp off mn) 0)))
  (if lone (setq *dm:wmode* "NOWALL"))
  res
)



;; ---- hinh hoc dung cho nut an (goc chu L) va dinh mai ----
;; Cum chieu dai chu vi cua danh sach diem dong cl (diem cuoi = diem dau); phan tu dau = 0.0
(defun dm:cum (cl / out s a b)
  (setq s 0.0 a (car cl) out (list 0.0))
  (foreach b (cdr cl)
    (setq s (+ s (distance a b)) out (cons s out) a b))
  (reverse out)
)

;; Diem gan nhat c tren chu vi cl -> (tham-so-chu-vi diem chi-so-canh) ; canh i = dinh i -> dinh i+1
(defun dm:cpt (c cl cum / i best a b dx dy l2 u q d)
  (setq i 0)
  (while (< i (1- (length cl)))
    (setq a (nth i cl) b (nth (1+ i) cl)
          dx (- (car b) (car a)) dy (- (cadr b) (cadr a))
          l2 (+ (* dx dx) (* dy dy)))
    (if (> l2 1e-12)
      (progn
        (setq u (/ (+ (* (- (car c) (car a)) dx) (* (- (cadr c) (cadr a)) dy)) l2)
              u (max 0.0 (min 1.0 u))
              q (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy)))
              d (distance (list (car c) (cadr c)) q))
        (if (or (null best) (< d (car best)))
          (setq best (list d q i (+ (nth i cum) (* u (sqrt l2))))))))
    (setq i (1+ i)))
  (if best (list (cadddr best) (cadr best) (caddr best)))
)

;; Chan duong vuong goc tu p xuong doan s=((x y)(x y)); nil neu chan nam ngoai doan
;; -> (khoang-cach diem-chan)
(defun dm:segfoot (p s / a b dx dy l2 u q)
  (setq a (car s) b (cadr s)
        dx (- (car b) (car a)) dy (- (cadr b) (cadr a))
        l2 (+ (* dx dx) (* dy dy)))
  (if (> l2 1e-12)
    (progn
      (setq u (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2))
      (if (and (>= u -1e-9) (<= u 1.000000001))
        (progn
          (setq q (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy))))
          (list (distance (list (car p) (cadr p)) q) q)))))
)

;; Cac doan thang tren layer lay (LINE / LWPOLYLINE / POLYLINE) trong layout hien hanh
(defun dm:apxsegs (lay / ss i e ed typ pts out g cl v)
  (if (and lay (setq ss (ssget "X" (list '(0 . "LINE,LWPOLYLINE,POLYLINE") (cons 8 lay) (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i) ed (entget e) typ (cdr (assoc 0 ed)) pts nil cl nil)
        (cond
          ((= typ "LINE")
           (setq pts (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))))
          ((= typ "LWPOLYLINE")
           (foreach g ed (if (= (car g) 10) (setq pts (cons (cdr g) pts))))
           (setq pts (reverse pts)
                 cl (= 1 (logand 1 (cond ((cdr (assoc 70 ed))) (T 0))))))
          (T
           (setq cl (= 1 (logand 1 (cond ((cdr (assoc 70 ed))) (T 0)))))
           (setq v (entnext e))
           (while (and v (/= (cdr (assoc 0 (entget v))) "SEQEND"))
             (if (= (cdr (assoc 0 (entget v))) "VERTEX")
               (setq pts (cons (cdr (assoc 10 (entget v))) pts)))
             (setq v (entnext v)))
           (setq pts (reverse pts))))
        (if (and cl (cdr pts)) (setq pts (append pts (list (car pts)))))
        (while (cdr pts)
          (setq out (cons (list (list (car (car pts)) (cadr (car pts)))
                                (list (car (cadr pts)) (cadr (cadr pts))))
                          out)
                pts (cdr pts))))))
  (reverse out)
)


;; zl = danh sach (u pts) moi khu vuc (u = vector don vi phuong hang, nil = tu tinh tu poly tuong wallpts)
;; Hang: (list u pts wallent)
;; Bat dau phien dim: luu bien he thong, dat layer + kieu dim khai bao (key = khoa registry)
(defun dm:sbegin (key lay / nm old)
  (setq *dm:lvl* nil)
  (setq old (list (getvar "OSMODE") (getvar "CMDECHO") (getvar "CLAYER") (getvar "DIMSTYLE")))
  (dm:tr "sbegin: doc bien he thong")
  (setvar "CMDECHO" 0)
  ;; KHONG tat OSMODE: moi diem trong dm:one da dung "_non" nen khong can tat bat diem
  (dm:tr "sbegin: loadexist")
  (setq *dm:done* (dm:try "loadexist" 'dm:loadexist (list lay)))
  (dm:tr "sbegin: set CLAYER")
  (vl-catch-all-apply 'setvar (list "CLAYER" lay))
  (dm:tr "sbegin: rb:regr")
  (setq nm (dm:dstyle))
  (dm:tr (strcat "sbegin: dimstyle = " (if nm (vl-princ-to-string nm) "nil")))
  (if (and nm (tblsearch "DIMSTYLE" nm))
    (vl-catch-all-apply '(lambda () (command "_.-dimstyle" "_R" nm))))
  (dm:tr "sbegin: rb:ubegin")
  (dm:try "ubegin" 'rb:ubegin nil)
  (dm:tr "sbegin: xong")
  old
)

(defun dm:send (old)
  (setq *dm:lvl* nil)
  (dm:try "uend" 'rb:uend nil)
  (if (nth 3 old) (vl-catch-all-apply '(lambda () (command "_.-dimstyle" "_R" (nth 3 old)))))
  (vl-catch-all-apply 'setvar (list "CLAYER" (nth 2 old)))
  (if (/= (getvar "OSMODE") (nth 0 old)) (setvar "OSMODE" (nth 0 old)))
  (setvar "CMDECHO" (nth 1 old))
)


(defun dm:run (zl fac / old lay n e uu wp z)
  (dm:tr "run: dm:layer")
  (if (and zl (dm:on) (setq lay (dm:layer)))
    (progn
      (dm:tr "run: dm:sbegin")
      (setq old (dm:sbegin "DimAuto" lay) n 0)
      (dm:tr "run: bat dau dim")
      (setq e
        (vl-catch-all-apply
          '(lambda ()
             (foreach z zl
               (dm:tr "zone: polypts")
               (setq uu (car z))
               (setq wp (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts (caddr z))))
               (setq *dm:cutwp* (if (> (length wp) 2) wp nil))
               (if (null uu)
                 (setq uu (if (> (length wp) 2) (car (rb:frame wp)) (list 1.0 0.0))))
               (if (> (distance '(0.0 0.0) uu) 1e-9)
                 (setq uu (list (/ (car uu) (distance '(0.0 0.0) uu)) (/ (cadr uu) (distance '(0.0 0.0) uu)))))
               (dm:tr "zone: dm:zone")
               (setq n (+ n (if (= *dm:mode* "BEAM") (dm:zonebm uu (cadr z) fac wp) (dm:zone uu (cadr z) fac wp))))
               (dm:tr "zone: xong")))))
      (setq *dm:cutwp* nil)
      (dm:tr "run: dm:send")
      (dm:send old)
      (dm:tr "run: xong")
      (if (vl-catch-all-error-p e)
        (princ (strcat "\nDim tu dong gap loi: " (vl-catch-all-error-message e)))
        (princ (strcat "\nDa dim " (itoa n)
                       (if (= *dm:mode* "BEAM")
                         " khoang (1 day giua cac nhanh toi dam, day thu 2), layer "
                         (if *dm:all*
                           " khoang (TAT CA hang + cot trong moi khu vuc tuong), layer "
                           " khoang (1 hang + 1 cot dien hinh moi khu vuc), layer "))
                       lay ".")))))
)



;; Dim 1 cap nut an ke nhau (a,b) = (tham-so diem chi-so-canh). Neu 2 nut nam tren 2 canh khac nhau
;; (goc chu L) thi dim theo duong tuong: nut a -> dinh goc -> nut b (moi doan nam tren 1 canh thang).
;; Dim dat RA NGOAI tuong (phia ben ngoai polyline tuong pl).
(defun dm:btnpair (a b pl nv tot wrap fac fac2 off / ia ib ib2 cnt pts j p0 p1 mid dx dy len v away n)
  (setq ia (caddr a) ib (caddr b) n 0)
  (setq ib2 (if wrap (+ ib nv) ib))
  (setq cnt (- ib2 ia))
  (if (or (< cnt 0) (> cnt 2)) (setq cnt -1))          ; toi da 2 goc giua 2 nut
  (if (and wrap (> (+ (- tot (car a)) (car b)) (* 0.5 tot))) (setq cnt -1))
  (if (>= cnt 0)
    (progn
      (setq pts (list (cadr a)) j (1+ ia))
      (while (<= j ib2)
        (setq pts (append pts (list (nth (rem j nv) pl))) j (1+ j)))
      (setq pts (append pts (list (cadr b))))
      (if (> cnt 0) (setq *dm:ncor* (1+ *dm:ncor*)))
      (while (cdr pts)
        (setq p0 (car pts) p1 (cadr pts) pts (cdr pts))
        (setq dx (- (car p1) (car p0)) dy (- (cadr p1) (cadr p0))
              len (sqrt (+ (* dx dx) (* dy dy))))
        (if (> len (* 0.05 fac))
          (progn
            (setq v (list (/ (- dy) len) (/ dx len))
                  mid (list (/ (+ (car p0) (car p1)) 2.0) (/ (+ (cadr p0) (cadr p1)) 2.0))
                  away v)
            ;; phap tuyen huong RA NGOAI khu vuc
            (if (rb:inpoly (list (+ (car mid) (* 50.0 fac2 (car v)))
                                 (+ (cadr mid) (* 50.0 fac2 (cadr v)))) pl 0.0)
              (setq away (list (- (car v)) (- (cadr v)))))
            ;; che do TRONG tuong: dat dim vao phia trong khu vuc
            (if *dm:inside* (setq away (list (- (car away)) (- (cadr away)))))
            (setq n (+ n (dm:one p0 p1 away off (* 0.05 fac)))))))))
  n
)


;; Dim khoang cach cac moc NUT AN doc 1 TUONG DIEN HINH (tuong co nhieu moc nhat):
;; moc = tam nut an chieu xuong chu vi tuong ; dim cac cap ke nhau, dat RA NGOAI tuong ;
;; cap nam o 2 canh khac nhau (goc chu L) dim theo goc tuong. Dung kieu dim khai bao rieng (DimBtn).
(defun dm:btn (polys dbs mx supon fac fac2 / lay old e best bcnt pl pl2 cl cum dcs bx dw dh thr c ss q k m n tot nv a)
  (setq *dm:ncor* 0)
  (if (and polys dbs (dm:on) (setq lay (dm:layer)))
    (progn
      ;; chon tuong dien hinh (nhieu nut an nhat)
      (foreach pl polys
        (setq pl2 pl)
        (if (and (> (length pl2) 2) (< (distance (car pl2) (last pl2)) 1e-6))
          (setq pl2 (reverse (cdr (reverse pl2)))))
        (setq cl (append pl2 (list (car pl2))) cum (dm:cum cl) dcs nil ss nil)
        (foreach bx dbs
          (setq dw (- (nth 2 bx) (nth 0 bx)) dh (- (nth 3 bx) (nth 1 bx))
                thr (max (min dw dh) (* 300.0 fac2))
                c (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (/ (+ (nth 1 bx) (nth 3 bx)) 2.0)))
          (if (<= (dr:perdist pl2 c) thr) (setq dcs (cons c dcs))))
        (if dcs
          (progn
            (foreach c dcs
              (if (setq q (dm:cpt c cl cum)) (setq ss (cons q ss))))
            (setq ss (dm:sortkey ss 'car))
            (if (and ss (or (null best) (> (length ss) bcnt)))
              (setq best (list pl2 ss (last cum)) bcnt (length ss))))))
      (if (and best (> bcnt 1))
        (progn
          (setq old (dm:sbegin "DimBtn" lay) n 0
                pl (car best) ss (cadr best) tot (caddr best)
                m (length ss) nv (length pl))
          (setq e
            (vl-catch-all-apply
              '(lambda ()
                 (setq k 0)
                 (while (< k m)
                   (setq a (nth k ss))
                   (if (< k (1- m))
                     (setq n (+ n (dm:btnpair a (nth (1+ k) ss) pl nv tot nil fac fac2 mx)))
                     ;; cap cuoi -> dau (di qua dinh dau tien cua polyline), chi khi co >= 3 nut
                     (if (>= m 3)
                       (setq n (+ n (dm:btnpair a (car ss) pl nv tot T fac fac2 mx)))))
                   (setq k (1+ k))))))
          (dm:send old)
          (if (vl-catch-all-error-p e)
            (princ (strcat "\nDim nut an gap loi: " (vl-catch-all-error-message e)))
            (princ (strcat "\nDa dim " (itoa n) (if *dm:inside*
                             " khoang nut an tren 1 tuong dien hinh, dat TRONG tuong, cach tuong "
                             " khoang nut an tren 1 tuong dien hinh, dat ra NGOAI tuong, cach tuong ")
                           (rtos (/ mx fac2) 2 0) " mm"
                           (if (> *dm:ncor* 0)
                             (strcat " (" (itoa *dm:ncor*) " cap di qua goc chu L)")
                             "")
                           " (kieu dim: " (dm:dstyle) ")."))))
        (princ "\nKhong du moc (>= 2) tren cung 1 tuong de dim nut an."))))
)


;; ============================================================
;; PCDIM - DIM TU DONG theo cac block DA CO tren ban ve
;; ============================================================
;; Dim khoang cach 1 hang + 1 cot dien hinh moi khu vuc (polyline tuong) + khoang toi tuong.
;; Layer dim DTP_DIM (tu tao neu chua co; tat/dong bang thi bat lai); kieu dim lay tu khai bao (DimAuto / DimBtn).
;; Chay lai khong tao dim trung (nap san cac dim da co).

;; Nap san khoa cac dim aligned da co tren layer dim (chong trung)
(defun dm:linedist (c a b / dx dy l)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) l (sqrt (+ (* dx dx) (* dy dy))))
  (if (< l 1e-9) 0.0 (/ (abs (- (* (- (car c) (car a)) dy) (* (- (cadr c) (cadr a)) dx))) l))
)

;; Nap khoa cac dim da co (chong trung): khoa thuong a|b ; dim thuoc day thu 2 (xdata PCDIM) -> a|b#2
(defun dm:loadexist (lay / ss i e ed g lv a b k out)
  (if (setq ss (ssget "X" (list '(0 . "DIMENSION") (cons 8 lay) (cons 410 (getvar "CTAB")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i) ed (entget e '("PCDIM"))
              a (cdr (assoc 13 ed)) b (cdr (assoc 14 ed)) lv nil)
        (if (setq g (cdr (assoc "PCDIM" (cdr (assoc -3 ed)))))
          (setq lv (cdr (car g))))
        (if (and a b)
          (progn
            (setq k (dm:key a b))
            (setq out (cons (if lv (strcat k "#" lv) k) out)))))))
  out
)


;; ---- cac nhom can dim: (id nhan khoa-khai-bao loai-khai-bao) ----
(setq *pcd:pos* nil)
 ; ((id . "in"|"out") ...) lua chon cua nguoi dung (reset moi lan nap file de ap dung mac dinh moi)
;; MAC DINH bo tri dim (khi nguoi dung chua chon): dau bao (khoi/nhiet/beam) -> TRONG tuong ;
;; chuong / den / nut an -> NGOAI tuong ; cac nhom khac -> NGOAI tuong.  => 2 loai dim khong chong len nhau.
(setq *pcd:defpos* '(("smoke" . "in") ("heat" . "in") ("beam" . "in") ("btn" . "out")))

(defun pcd:getpos (id / v)
  (cond ((setq v (cdr (assoc id *pcd:pos*))) v)
        ((setq v (cdr (assoc id *pcd:defpos*))) v)
        (T "out"))
)

(if (null *pcd:btnoff*) (setq *pcd:btnoff* 600.0))
 ; khoang cach tu dim toi layer TUONG BAO (mm), ap dung moi nhom dim
(if (null *pcd:allz*) (setq *pcd:allz* "1"))
 ; "1" = vung quet co nhieu khu vuc tuong -> dim TAT CA hang/cot moi khu vuc
(if (null *pcd:bmmax*) (setq *pcd:bmmax* 2.0))
 ; khoang cach toi da tu dau khoi toi dam (met)
(if (null *pcd:apmax*) (setq *pcd:apmax* 2.0))
 ; khoang cach toi da toi dinh mai (met)
(setq *pcd:items*
  '(("spk"   "Dim khoang cach giua cac dau phun" "BlkUp|BlkDn" "BANY")
    ("spkw"  "Dim tu dau phun toi tuong"  "BlkUp|BlkDn" "BANY")
    ("spkbm" "Dim day nhanh dau phun -> dam" "Beam"   "L")
    ("smoke" "Dim dau bao khoi"             "DBlk"   "B")
    ("heat"  "Dim dau bao nhiet"            "HBlk"   "B")
    ("beam"  "Dim dau bao tia chieu (beam)" "BmBlk"  "B")
    ("apx"   "Dim dau bao toi dinh mai"     "Apex"   "L")
    ("smbm"  "Dim dau bao khoi toi dam"     "DBlk"   "B")
    ("btn"   "Dim chuong den nut an bao chay" "PbBlks" "BL")
    ("exit"  "Dim den exit"                 "ExBlk"  "B")
    ("emg"   "Dim den su co"                "EmBlk"  "B")))


;; Ten block (viet hoa) cua 1 khoa khai bao
(defun pcd:names (key kind / v)
  (setq v (rb:regr key))
  (cond ((= kind "BANY")   ; nhieu khoa block (vd BlkUp|BlkDn): gop ten cac block da khai bao
         (apply 'append (mapcar '(lambda (k) (pcd:names k "B")) (dr:split key "|"))))
        ((null v) nil)
        ((= kind "BL") (mapcar 'strcase (vl-remove "" (dr:split v "|"))))
        (T (list (strcase v))))
)

;; Cac INSERT trong layout hien hanh co ten thuoc names
(defun pcd:ins (names / ss i e r)
  (if (and names (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (if (member (strcase (rb:blkname e)) names) (setq r (cons e r))))))
  (reverse r)
)

(defun pcd:pt (e) (trans (cdr (assoc 10 (entget e))) e 0))


;; Diem (toa do trong he cua block bname, chua tru base) cua cac INSERT co ten thuoc names
;; nam trong DINH NGHIA block bname, de quy qua block long nhau.
;; Ten that cua INSERT (dynamic block trong dinh nghia block co ten *U## -> lay EffectiveName)
(defun pcd:effname (e ed / r)
  (setq r (vl-catch-all-apply '(lambda () (vla-get-effectivename (vlax-ename->vla-object e)))))
  (if (and (not (vl-catch-all-error-p r)) (= (type r) 'STR) (/= r ""))
    r
    (cdr (assoc 2 ed)))
)

(defun pcd:blkraw (bname names depth / bd e ed nm p out rot sx sy c s cb q dx dy)
  (if (and (< depth 5) (setq bd (tblsearch "BLOCK" bname)))
    (progn
      (setq e (cdr (assoc -2 bd)))
      (while e
        (setq ed (entget e))
        (if (= (cdr (assoc 0 ed)) "INSERT")
          (progn
            (setq nm (cdr (assoc 2 ed)) p (cdr (assoc 10 ed)))
            (if (or (member (strcase nm) names) (member (strcase (pcd:effname e ed)) names))
              (setq out (cons (list (car p) (cadr p) 0.0) out))
              (if (setq cb (tblsearch "BLOCK" nm))
                (progn
                  (setq cb  (cdr (assoc 10 cb))
                        rot (cond ((cdr (assoc 50 ed))) (T 0.0))
                        sx  (cond ((cdr (assoc 41 ed))) (T 1.0))
                        sy  (cond ((cdr (assoc 42 ed))) (T 1.0))
                        c (cos rot) s (sin rot))
                  (foreach q (pcd:blkraw nm names (1+ depth))
                    (setq dx (* sx (- (car q) (car cb)))
                          dy (* sy (- (cadr q) (cadr cb))))
                    (setq out (cons (list (+ (car p) (- (* dx c) (* dy s)))
                                          (+ (cadr p) (+ (* dx s) (* dy c)))
                                          0.0)
                                    out)))))))
        )
        (setq e (entnext e)))))
  out
)


;; Diem WCS cua cac block ten thuoc names nam LONG TRONG block khac (vd dau phun trong
;; block NHANH_MAU_n do PCCC tao ra). ssget "X" chi thay INSERT cap tren cung nen can ham nay.
(defun pcd:nestpts (names / ss i e ed nm bd base ip rot sx sy c s out cache raw q dx dy)
  (if (and names (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i) ed (entget e) nm (cdr (assoc 2 ed)))
        (if (and (not (member (strcase (rb:blkname e)) names))
                 (setq bd (tblsearch "BLOCK" nm)))
          (progn
            (if (setq raw (assoc nm cache))
              (setq raw (cdr raw))
              (setq raw (pcd:blkraw nm names 0) cache (cons (cons nm raw) cache)))
            (if raw
              (progn
                (setq base (cdr (assoc 10 bd))
                      ip   (trans (cdr (assoc 10 ed)) e 0)
                      rot  (cond ((cdr (assoc 50 ed))) (T 0.0))
                      sx   (cond ((cdr (assoc 41 ed))) (T 1.0))
                      sy   (cond ((cdr (assoc 42 ed))) (T 1.0))
                      c (cos rot) s (sin rot))
                (foreach q raw
                  (setq dx (* sx (- (car q) (car base)))
                        dy (* sy (- (cadr q) (cadr base))))
                  (setq out (cons (list (+ (car ip) (- (* dx c) (* dy s)))
                                        (+ (cadr ip) (+ (* dx s) (* dy c)))
                                        (caddr ip))
                                  out))))))))))
  (reverse out)
)

(defun pcd:inwin (p)
  (and (or (null *rb:win*)
           (and (<= (nth 0 *rb:win*) (car p) (nth 2 *rb:win*))
                (<= (nth 1 *rb:win*) (cadr p) (nth 3 *rb:win*))))
       (pc:in p))
)


;; Dien tich da giac wp (shoelace)
(defun pcd:area (wp / a b s)
  (setq s 0.0 a (last wp))
  (foreach b wp
    (setq s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a)))) a b))
  (abs (/ s 2.0))
)

;; pts = ((x y) . u) ; chia theo polyline tuong -> zl cho dm:run: (u pts wall)
;; Che do TAT CA (*pcd:allz* = "1"): xet tuong tu NHO den LON de khu vuc long nhau (phong trong toa nha)
;; moi khu vuc nhan dung diem cua minh.
(defun pcd:zones (pts walls / used zl wp sel z tol zs e)
  (setq tol 1e-3)
  (setq zs (mapcar '(lambda (z / w)
                      (setq w (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts z)))
                      (list w z))
                   walls))
  ;; xet tuong tu NHO den LON: tuong phong (long trong tuong bao) nhan dung diem cua minh
  (setq zs (dm:sortkey zs '(lambda (e) (pcd:area (car e)))))
  (foreach e zs
    (setq wp (car e) z (cadr e) sel nil)
    (foreach p pts
      (if (and (not (member p used)) (rb:inpoly (car p) wp tol))
        (setq sel (cons p sel) used (cons p used))))
    (if (> (length sel) (if *dm:all* 0 1))
      (setq zl (cons (list (cdr (last sel)) (mapcar 'car (reverse sel)) z) zl))))
  (reverse zl)
)


;; Diem DAU PHAT (sat tuong) cua tung beam: p1 = diem chen + R(goc xoay) * ofs ; huong = goc xoay + phi
(defun pcd:beampts (ents / pname cal ofs phi rot ins out e ang)
  (rb:req "BC")
  (setq pname (rb:regr "BmProp")
        cal (bm:getcal (car ents) pname)
        phi (cadr cal) ofs (nth 3 cal))
  (foreach e ents
    (setq rot (vla-get-rotation (vlax-ename->vla-object e))
          ins (pcd:pt e)
          ang (+ rot phi))
    (setq out (cons (cons (list (+ (car ins) (- (* (cos rot) (car ofs)) (* (sin rot) (cadr ofs))))
                                (+ (cadr ins) (+ (* (sin rot) (car ofs)) (* (cos rot) (cadr ofs)))))
                          (list (cos ang) (sin ang)))
                    out)))
  (reverse out)
)


;; Dim tu dau bao (khoi / nhiet) toi duong tren layer DINH MAI: khoang cach vuong goc toi duong gan nhat
;; (chi lay chan vuong goc nam tren doan dinh mai), khong qua *pcd:apmax* (met).
;; Doan dam tren layer DAM; dam nam trong block: tao ban sao tam (pc:nestmake) truoc de ssget thay duoc
;; Xoa cac dim nhanh -> dam cu (xdata PCDIM = "2") trong vung dang chay, de ve lai dung vi tri moi
;; (neu khong, dim cu cung cap diem se bi coi la "da dim" va bi bo qua)
(defun pcd:delbmdims ( / ss i e ed g lv a n)
  (setq n 0)
  (if (setq ss (ssget "X" (list '(0 . "DIMENSION") (cons 410 (getvar "CTAB")) '(-3 ("PCDIM")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i) ed (entget e '("PCDIM")) lv nil
              a (cdr (assoc 13 ed)))
        (if (setq g (cdr (assoc "PCDIM" (cdr (assoc -3 ed)))))
          (setq lv (cdr (car g))))
        (if (and (equal lv "2") a (pcd:inwin a))
          (if (not (vl-catch-all-error-p (vl-catch-all-apply 'entdel (list e))))
            (setq n (1+ n)))))))
  (if (> n 0)
    (princ (strcat "\n  Da xoa " (itoa n) " dim nhanh -> dam cu de ve lai.")))
  n
)

(defun pcd:beamsegs ( / lay)
  (setq lay (rb:regr "Beam"))
  (if (and lay (boundp 'pc:nestmake))
    (vl-catch-all-apply 'pc:nestmake (list lay *rb:win*)))
  (dm:apxsegs lay)
)

(defun pcd:apx (fac gid / names ents npts pts segs maxd mn off best p s hit d q v prs lay old e n r ttl dst)
  (if (= gid "smbm")
    (setq ttl "Dim dau khoi -> dam" dst "dam"
          names (pcd:names "DBlk" "B")
          segs  (pcd:beamsegs)
          maxd  (* *pcd:bmmax* fac))
    (setq ttl "Dim dau bao -> dinh mai" dst "dinh mai"
          names (append (pcd:names "DBlk" "B") (pcd:names "HBlk" "B"))
          segs  (dm:apxsegs (rb:regr "Apex"))
          maxd  (* *pcd:apmax* fac)))
  (setq ents  (vl-remove-if-not '(lambda (x) (pcd:inwin (pcd:pt x))) (pcd:ins names))
        npts  (vl-remove-if-not 'pcd:inwin (pcd:nestpts names))
        pts   (append (mapcar 'pcd:pt ents) npts)
        mn    (* 0.05 fac)
        off   (* 0.3 fac))
  (cond
    ((null names) (princ (strcat "\n[" ttl "] chua khai bao block dau bao (PCKHAIBAO).")))
    ((null pts)   (princ (strcat "\n[" ttl "] khong co dau bao nao tren ban ve (hoac ngoai vung chon).")))
    ((null segs)  (princ (strcat "\n[" ttl "] khong co duong nao tren layer " (strcase dst) ".")))
    (T
     (foreach p pts
       (setq best nil)
       (foreach s segs
         (if (and (setq hit (dm:segfoot p s)) (or (null best) (< (car hit) (car best))))
           (setq best hit)))
       (if (and best (> (car best) mn) (<= (car best) maxd))
         (progn
           (setq d (car best) q (cadr best)
                 v (list (/ (- (- (cadr q) (cadr p))) d) (/ (- (car q) (car p)) d)))
           (setq prs (cons (list (list (car p) (cadr p) 0.0) (list (car q) (cadr q) 0.0) v) prs)))))
     (setq prs (reverse prs))
     (princ (strcat "\n[" ttl "] " (itoa (length pts)) " dau bao, "
                    (itoa (length segs)) " doan " dst ", " (itoa (length prs))
                    " dau bao trong tam " (rtos (/ maxd fac) 2 2) " m"))
     (if (and prs (dm:on) (setq lay (dm:layer)))
       (progn
         (setq old (dm:sbegin "DimAuto" lay) n 0)
         (setq e
           (vl-catch-all-apply
             '(lambda ()
                (foreach r prs
                  (setq n (+ n (dm:one (car r) (cadr r) (caddr r) off mn)))))))
         (dm:send old)
         (if (vl-catch-all-error-p e)
           (princ (strcat "\n" ttl " gap loi: " (vl-catch-all-error-message e)))
           (princ (strcat "\nDa dim " (itoa n) " khoang tu dau bao toi " dst ", layer " lay ".")))))))
)


;; Dim 1 nhom theo id. Tra ve chuoi bao cao
(defun pcd:do (gid walls fac / it nm ents npts pts zl h polys dbs lost z p)
  (setq *dm:mode* nil *dm:beamsegs* nil *dm:fac* fac *dm:all* nil
        *dm:wmode* (cond ((= gid "spk") "NOWALL") ((= gid "spkw") "WALLONLY") (T nil))
        *dm:woff* (* *pcd:btnoff* (/ fac 1000.0))
        *dm:inside* (equal (pcd:getpos gid) "in"))
  (setq it (assoc gid *pcd:items*)
        nm (cond ((member gid '("apx" "smbm")) nil)
                 ((= gid "spkbm") (pcd:names "BlkUp|BlkDn" "BANY"))
                 (T (pcd:names (caddr it) (cadddr it))))
        ents (vl-remove-if-not '(lambda (e) (pcd:inwin (pcd:pt e))) (pcd:ins nm))
        ;; block long trong block khac (vd dau phun trong NHANH_MAU_n); beam / nut an khong can
        npts (if (member gid '("beam" "btn"))
               nil
               (vl-remove-if-not 'pcd:inwin (pcd:nestpts nm))))
  (cond
    ((member gid '("apx" "smbm")) (pcd:apx fac gid))
    ((and (null ents) (null npts))
     (princ (strcat "\n[" (cadr it) "] khong co block nao tren ban ve (hoac ngoai vung chon)."))
     nil)
    ((= gid "btn")
     (setq h (* 500.0 (/ fac 1000.0))
           polys (mapcar '(lambda (e) (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:polypts e))) walls)
           dbs (mapcar '(lambda (e / p) (setq p (pcd:pt e))
                          (list (- (car p) h) (- (cadr p) h) (+ (car p) h) (+ (cadr p) h)))
                       ents))
     (princ (strcat "\n[" (cadr it) "] " (itoa (length ents)) " nut an"))
     (dm:btn polys dbs (* *pcd:btnoff* (/ fac 1000.0)) nil fac (/ fac 1000.0)))
    (T
     (setq pts (if (= gid "beam")
                 (pcd:beampts ents)
                 (mapcar '(lambda (e) (cons (pcd:pt e) nil)) ents)))
     (if npts (setq pts (append pts (mapcar '(lambda (p) (cons p nil)) npts))))
     ;; vung quet co >= 2 khu vuc TUONG -> dim TAT CA (ke ca khu vuc chi co 1 thiet bi); CHI ap dung cho dau phun (bao chay / day dam: dim dien hinh)
     ;; NHA CONG CONG (ban CONG CONG): dim TAT CA cho ca dau phun va dau bao (khoi / nhiet / beam), khong phu thuoc so khu vuc tuong
     (setq *dm:all* (and (member gid '("spk" "spkw" "smoke" "heat" "beam" "exit" "emg")) T))
     ;; moi polyline TUONG HANH LANG + TUONG PHONG (khu vuc) -> dim toi tuong gan nhat theo ca 2 phuong
     (setq *dm:allwp* (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2))) walls))
     (setq zl (pcd:zones pts walls))
     (princ (strcat "\n[" (cadr it) "] " (if *dm:inside* "(dim TRONG tuong) " "(dim NGOAI tuong) ") (itoa (length ents)) " block"
                    (if npts (strcat " + " (itoa (length npts)) " block long trong block khac") "")
                    ", " (itoa (length zl)) " khu vuc"))
     ;; nha cong cong: liet ke thiet bi KHONG duoc dim (nam ngoai moi khu vuc tuong)
     (if *dm:all*
       (progn
         (foreach p pts
           (if (not (vl-some '(lambda (z) (member (car p) (cadr z))) zl))
             (setq lost (cons (list (car p) "nam ngoai moi khu vuc tuong") lost))))
         (if lost
           (progn
             (princ (strcat "\n  CANH BAO: " (itoa (length lost)) " thiet bi KHONG duoc dim:"))
             (foreach p (reverse lost)
               (princ (strcat "\n    - (" (rtos (car (car p)) 2 1) "," (rtos (cadr (car p)) 2 1) ") " (cadr p))))))))
     (if zl
       (progn
         (if (= gid "spkbm") (setq *dm:all* nil *dm:allwp* nil))
         (dm:tr "pcd:do: goi dm:run")
         (if (= gid "spkbm")
           (progn
             (pcd:delbmdims)
             (setq *dm:beamsegs* (pcd:beamsegs))
             (if *dm:beamsegs*
               (progn (setq *dm:mode* "BEAM") (dm:run zl fac) (setq *dm:mode* nil))
               (princ "\n  khong co duong nao tren layer DAM."))
         )
           (progn
             (if *dm:all* (princ (strcat "\n  vung quet co " (itoa (length walls)) " khu vuc tuong -> dim TAT CA hang/cot trong " (itoa (length zl)) " khu vuc co thiet bi")))
             (dm:run zl fac)
             (setq *dm:all* nil *dm:wmode* nil *dm:allwp* nil))))
       (princ "\n  khong co khu vuc nao co >= 2 block trong cung polyline tuong.")))
  )
)


;; ---- hop thoai: MENU 3 o (chua chay / bao chay / exit su co) -> bam vao chon chi tiet ----
(if (null *pcd:scale*) (setq *pcd:scale* "100"))

(setq *pcd:grps*
  '(("1" "A. HE THONG CHUA CHAY"
     (("spk"   "Dim khoang cach giua cac dau phun" T)
      ("spkw"  "Dim tu dau phun toi tuong" T)
      ("spkbm" "Dim day nhanh dau phun toi dam" T)))
    ("2" "B. HE THONG BAO CHAY"
     (("smoke" "Dim dau bao khoi" T)
      ("heat"  "Dim dau bao nhiet" T)
      ("beam"  "Dim dau bao tia chieu (beam)" T)
      ("apx"   "Dim dau bao (khoi/nhiet) toi dinh mai" nil)
      ("smbm"  "Dim dau bao khoi toi dam" nil)
      ("btn"   "Dim chuong den nut an bao chay" T)))
    ("3" "C. HE THONG DEN EXIT, SU CO"
     (("exit"  "Dim den exit" T)
      ("emg"   "Dim den su co" T)))))


;; Giao dien PCDIM da chuyen sang PC_All_UI.dll (PCLDIM).

(defun pcd:restore (os ce cl ds)
  (if os (vl-catch-all-apply 'setvar (list "OSMODE" os)))
  (if ce (vl-catch-all-apply 'setvar (list "CMDECHO" ce)))
  (if (and cl (tblsearch "LAYER" cl)) (vl-catch-all-apply 'setvar (list "CLAYER" cl)))
  (if (and ds (tblsearch "DIMSTYLE" ds))
    (vl-catch-all-apply '(lambda () (command "_.-dimstyle" "_R" ds))))
  (princ)
)


;; Chay NHIEU nhom dim (ids = cac id da tich) - chi quet chon vung 1 lan
(defun pcd:runs (ids / spec walls fac p1 p2 ds gr gid it needwall uw pcerr)
  ;; *pcd:usewin* = T (do giao dien dat): dung chung vung *rb:win* / *pc:bnd* da chon, khong hoi lai
  (setq uw *pcd:usewin* *pcd:usewin* nil)
  (princ (strcat "\n[Dim tu dong] Loai cong trinh: "
                 "NHA CONG CONG (dim day du moi thiet bi)"
                 " (doi loai bang PCLOAD hoac giao dien)"))
  (setq ds (dm:dstyle))
  (if (null (tblsearch "DIMSTYLE" ds))
    (progn
      (alert (strcat "Khong thay kieu dim " ds " trong ban ve.\nHay co kieu dim nay trong ban ve roi chay lai."))
      (princ (strcat "\nKhong thay kieu dim " ds " trong ban ve.")))
    (progn
      (setq needwall (vl-some '(lambda (g) (not (member g '("apx" "smbm")))) ids))
      ;; kiem tra khai bao cho cac nhom da tich (+ layer tuong)
      (setq spec (if needwall (list '("Wall|RoomWall" "LANY" "Layer TUONG BAO hoac TUONG PHONG")) nil))
      (foreach gid ids
        (setq it (assoc gid *pcd:items*))
        (setq spec (append spec (list (list (caddr it) (cadddr it) (cadr it)))))
        (if (= gid "spkbm") (setq spec (append spec (list (list "BlkUp|BlkDn" "BANY" "Block DAU PHUN")))))
        (if (= gid "smbm")  (setq spec (append spec (list (list "Beam" "L" "Layer DAM"))))))
      (if (rb:need "Dim tu dong" spec)
        (progn
          (kb:load)
          (setq pcerr
            (vl-catch-all-apply
              '(lambda ()
          (setq *pc:hold* T)
          (if (not uw) (setq *rb:win* nil *pc:bnd* nil))
          ;; polyline chi dung de LOC thiet bi / khu vuc can dim; duong dim van duoc phep nam ngoai polyline
          (if (not uw) (initget "Polyline"))
          (setq p1 (if uw nil (getpoint "\nQuet chon vung dim - goc thu nhat, hoac [chon Polyline chua vung] <Enter = ca ban ve>: ")))
          (if uw (princ (strcat "\n[Dim tu dong] Dung chung vung: " (rb:desc-win2 *rb:win*))))
          (cond
            ((= p1 "Polyline")
             (if (setq p2 (pc:pickbnd)) (setq *rb:win* p2)))
            ((and p1 (listp p1))
             (setq p2 (getcorner p1 "\nGoc doi dien: "))
             (if p2
               (progn
                 (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
                 (setq *rb:win* (list (min (car p1) (car p2)) (min (cadr p1) (cadr p2))
                                      (max (car p1) (car p2)) (max (cadr p1) (cadr p2))))))))
          (setq fac (cond ((= *rb:un* "mm") 1000.0) ((= *rb:un* "cm") 100.0) (T 1.0)))
          (setq walls (if needwall
                        (append (if (rb:regr "RoomWall") (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c"))
                                (rb:winfilter (rb:layerpolys (rb:regr "Wall") 3) "c"))
                        nil))
          (foreach gid ids
            (if (and (null walls) (not (member gid '("apx" "smbm"))))
              (princ (strcat "\n[" gid "] Khong co polyline tuong bao nao (trong vung chon)."))
              (progn
                (setq gr (vl-catch-all-apply 'pcd:do (list gid walls fac)))
                (if (vl-catch-all-error-p gr)
                  (princ (strcat "\n[" gid "] LOI THAT: " (vl-catch-all-error-message gr)))))))
          ))) ; het vl-catch-all-apply
          ;; luon tat co giu + don ban sao tam, ke ca khi loi / Esc giua chung
          (setq *pc:hold* nil)
          (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
          ;; co loi (Esc, loi thuc thi...) -> nem lai de *error* cua lenh goi xu ly nhu truoc
          (if (vl-catch-all-error-p pcerr) (error (vl-catch-all-error-message pcerr)))
          (if (not uw) (setq *rb:win* nil *pc:bnd* nil))))))
)


(defun c:PCDIM ( / r)
  ;; Giao dien PCDIM chuyen sang DLL (PCLDIM); giu nguyen cac ham xu ly dimension trong Lisp.
  (setq r (vl-catch-all-apply '(lambda () (command "PCLDIM"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien PCDIM. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)

(rb:modreg "DIM")

;;;@@@ END MODULE PCDIM @@@

;;; ===== KET THUC PC_CongCong.lsp =====
(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil)) ;; don ban sao tam (PC_NEST) con sot tu phien truoc
;; chup bo ham cua loai nay (ten ham = moi ham dinh nghia trong file nay)
(pc:snap "CONGCONG" '(
  rb:layerpolys0 bm:band bm:bbox bm:blkname bm:calib bm:dblk bm:defaults bm:descwin bm:dlay bm:dot
  bm:dseg bm:entsel bm:even bm:ext bm:findblk bm:findprop bm:g bm:gaps bm:getcal bm:getv
  bm:inpoly bm:inspt bm:layerpolys bm:longdir bm:mid bm:num bm:pickblk
  bm:picklay bm:pickwin bm:place bm:polypts bm:propnames bm:propnum bm:props bm:ptsxy bm:ray
  bm:refresh bm:regr bm:regw bm:run bm:s bm:segrays bm:setv bm:st bm:ubegin bm:uend
  bm:uniq bm:unit bm:warn bm:winfilter bm:xscale bm:xsect bm:zone c:PCBC c:PCCC c:PCDIM
  c:PCEX c:PCNOIDAU c:PCEXFLIP c:PCNESTCLEAN c:PCSPKSWAP c:RAIBEAM c:RAIBEAMTEST dm:apxsegs dm:best
  dm:bmentries dm:bmpick dm:bmscore dm:btn dm:btnpair dm:chain dm:chainbm dm:chofs dm:clus
  dm:cpt dm:cum dm:cutext dm:dstyle dm:exist dm:exo dm:insofs dm:key dm:layer dm:linedist
  dm:loadexist dm:on dm:one dm:orphans dm:rayall dm:run dm:sbegin dm:segfoot dm:send
  dm:sortkey dm:tag dm:tr dm:try dm:wallhit dm:wh dm:wkey dm:zofs dm:zone dm:zonebm dr:alive
  dr:bbox dr:boxhit dr:cluster  dr:copyto dr:corner dr:defaults 
   dr:doorang dr:doorbox dr:edgeat  dr:loadblks dr:measure 
  dr:norm  dr:outcode dr:perdist dr:pickcorner dr:rdim dr:run  dr:supp dr:undup
  ex:adjacent ex:arrowat ex:bbox ex:beamcross ex:bestin ex:blkpts ex:cnt ex:covered
  ex:defaults ex:dgeom ex:doemg ex:doexit ex:dupl ex:edist ex:emgeom ex:fac ex:flipprop
  ex:flipto ex:half ex:inarea ex:insert ex:insertk ex:layer ex:m ex:mm
  ex:names ex:near ex:nearest ex:nearin ex:pcovered ex:planarrow ex:planemg
  ex:planexit ex:planroom ex:planroomexit ex:propallowed ex:propval ex:remove1
  ex:rotdir ex:rotdoor ex:rotside ex:routeints ex:routes ex:run ex:run1 ex:setflip
  ex:sides ex:snap90 ex:tpl ex:val ex:vstr ex:wire ex:zidx ex:zoneof ex:zones
  hd:defaults  hd:ensure hd:g  hd:load    
   hd:run hd:s  hd:setpar hd:zonecalc np:autowin np:balance np:cgen
  np:chain np:chaindn np:chaindraw np:chainmk np:chainpick np:closest np:clu np:cluon np:cluseg np:cluster np:cross np:crossrooms np:cum np:defaults
  np:descmain np:dn np:dpoly np:draw np:dseg np:enat np:findlayer np:fp np:getlay 
  np:isect np:layermains np:line np:line0 np:mainpts np:mainsok np:mkblock 
  np:mklayer np:mldesc np:nn np:nthset   np:parea np:pickhd np:pickmain np:pipes
  np:ptat np:reccost np:roomdraw np:roomrec np:rooms np:roomsget np:run  np:segdirat
  np:segx np:sigeq np:sortkey np:splitgap np:sub np:subpts np:unit2 np:wallvec pc:bbox pc:blk
  pc:bt pc:clipseg pc:desc pc:filtpts pc:fitpath pc:gaplays pc:gapmm pc:gapon pc:gapprep
  pc:gapt pc:garea pc:gbd pc:gclip pc:gcross pc:gdedup pc:gmake pc:gpoly2d pc:gsplit
  pc:gstrip pc:hall pc:in pc:inspec pc:laymatch pc:lerp pc:mknodes pc:mkpoly pc:mkpoly1
  pc:nestclean pc:nestgc pc:nestmake pc:nestscan pc:nthset pc:ok pc:pickbnd pc:polyin
  pc:polyof pc:polysel pc:closedp pc:needclosed pc:pubzone pc:report pc:route pc:rxend pc:segt pc:selins pc:setbnd
  pc:specs pc:touch pc:unit pc:vis pc:wallset pc:xfpoly pc:xfpt pcd:apx pcd:area pcd:beampts
  pcd:beamsegs pcd:blkraw pcd:delbmdims pcd:do pcd:effname
  pcd:getpos pcd:ins pcd:inwin pcd:laylist pcd:names pcd:nestpts
  pcd:pt pcd:restore pcd:runs pcd:zones pcex:go
  pcex:status pzb:bands pzb:gcell pzb:rl pzb:roles pzb:runlen qd:applyscale qd:beam 
  qd:defaults qd:door qd:fmt qd:g qd:guard qd:heat  qd:inwin   qd:restore
  qd:room qd:run qd:s  qd:smoke qd:step qd:wire rb:apexclip rb:apexdir rb:apexends
  rb:apexfix rb:apexlist  rb:apexpick  rb:applysc rb:arcpts rb:bdist
  rb:beamcuts rb:beamfix   rb:blkxs rb:bps rb:bps2 rb:ceil rb:centerfix
  rb:covfix rb:covok rb:crossdedup  rb:dedupzones rb:defaults rb:desc-apex
  rb:desc-beam  rb:desc-lay rb:desc-ridge rb:desc-wall rb:desc-win rb:desc-win2
  rb:det rb:det1 rb:detprune rb:dget  rb:dot rb:dsc rb:dseg rb:dset rb:effmax
  rb:estn rb:even rb:even0 rb:evenw rb:expbulge rb:ext rb:ext0 rb:extw rb:floor rb:frame
  rb:gaps  rb:inpoly rb:jagfix rb:lay rb:lay2 rb:layerpolys rb:mergerects 
  rb:near rb:nhonkeep rb:nth rb:num rb:onbeam rb:parea rb:perprows rb:pickwin
  rb:polypts rb:ptsmid rb:ray rb:run rb:segs rb:slabs  rb:spkkey
  rb:spkname  rb:spktype rb:sratio rb:title rb:ubegin rb:uend rb:uvpt rb:winfilter
  rb:wpts rb:zone rb:zone1   rb:zoneobl rbp:go rl:arc rl:arc2
  rl:chain  rl:defaults rl:exec   rl:mod2pi   rl:valid
  rz:acuts rz:axedges rz:axflush rz:axheads rz:axisres rz:axisres0 rz:axnodraw rz:axpush
  rz:bl rz:bw rz:ceil rz:clearance rz:corrres rz:covers rz:drop rz:dropthin rz:endext rz:fill
  rz:fillgaps rz:freecells rz:gapw rz:innested rz:inwall rz:mergeax rz:minhit rz:mkaxis
  rz:nestholes rz:nodeshift rz:nudge rz:patch rz:place rz:polyedges rz:rayhit rz:safe
  rz:segext rz:segfree rz:segjoin rz:segmerge rz:segx rz:sidebay rz:touch rz:uncov rz:wallfix
  spk:closure spk:kids spk:swap spk:swapdefs wr:2opt wr:add wr:ars wr:attdefs wr:autodet
  wr:bboxarea wr:blkins wr:btnroute wr:build wr:build2 wr:cleanpts wr:cut wr:defaults
  wr:deflay  wr:detnames wr:draw wr:drop wr:firstint wr:frame wr:group2loop
  wr:inbox  wr:inrooms wr:items wr:layer wr:linkok wr:maxzone wr:md wr:median 
  wr:mkloops wr:mkpl wr:mkplc wr:mkrow wr:mktext wr:nfrow wr:nnorder wr:noteatts wr:nthset
   wr:onseg wr:oropt wr:ovl wr:part wr:path wr:path2 wr:pbest wr:pbfromreg wr:pbmk
  wr:pbvtx wr:pcands wr:pcost wr:pickatt wr:pickhd wr:polyarea wr:polyf wr:pubcut wr:publoops
  wr:pubpath wr:pubstart wr:raypoly wr:rowpart wr:rows   wr:scalewall wr:seg
  wr:segiv wr:setatts wr:sub wr:take wr:techplan wr:try wr:uv wr:valid wr:wallarea wr:wallof
  wr:wireback wr:wireback1 wr:wt wr:xy wr:xyz wr:zlayer wr:zone2loop wr:zonepts wr:zones
  wr:zvalid
  ))
(setq *pc:loading* nil)
(setq *pc:missing* nil)
(foreach m '("KHAIBAO" "CORE" "RAI" "CC" "BC" "EX" "DIM") (if (not (member m *rb:mods*)) (setq *pc:missing* (cons m *pc:missing*))))
(if *pc:missing*
  (princ (strcat "\n[PC] CANH BAO: thieu module " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) *pc:missing*))))
  (princ (strcat "\n[PC] Da nap PC_CongCong.lsp (CONG CONG), " (itoa (length *rb:mods*)) " module. Lenh: PCKHAIBAO | PCCC | PCBC | PCEX | PCDIM | PCKTRA | PCTYLE | RAIBEAM | PCNESTCLEAN | PCLOAD | PCLOAI | PCXUONG | PCCONGCONG")))
;; nap file nay co the ghi de ten ham cua loai dang chay -> khoi phuc loai dang chay (chua co loai nao thi dung loai nay)
(if (null *pc:noauto*)
  (pc:use (cond (*pc:kind*) (T "CONGCONG"))))
(princ)
