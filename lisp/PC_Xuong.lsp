;;; ====================================================================
;;; PC_Xuong.lsp - BO PC cho NHA XUONG + NHA KHO (tach tu PC_All.lsp, hanh vi nhu ban goc voi *wr:pub* = "0")
;;;   Module (thu tu nap): PC_Core -> PC_Rai -> PCCC -> PCBC -> PCEX -> PCDIM -> PCXSEC -> SPISO (SPISO / SPISOSET: so do ISO sprinkler, chi loai XUONG) -> PCTK (PCTHONGKE: thong ke khoi luong)
;;;   Phu thuoc: PC_Shared.lsp (khai bao, registry, rb:need, rb:req, thu vien block xlib:).
;;;   [THU VIEN] Block co dinh cua mat cat (MCONGCHINH, MCDAUPHUN, MCTYTREO, TE_DN*, CO90_DN*, CT_DN*) va block A ISO
;;;              KHONG can co san trong ban ve: thieu thi tu nap tu PC_ThuVien.dwg (xlib:need / xlib:load trong PC_Shared).
;;;   Nap cung PC_Xuong.lsp / PC_CongCong.lsp (cung ten ham / ten lenh): file nay chi "chup" bo ham cua no (pc:snap);
;;;   loai nao dang chay do pc:use quyet dinh (PCXUONG | PCCONGCONG | PCLOAI | giao dien DTPTOOL).
;;;   Nap file nay KHONG doi loai dang chay.
;;;   Sua 1 phan: tim dong ';;;@@@ BEGIN MODULE <ten>' roi sua BEN TRONG khoi do. Sua xong nap lai (PCLOAD).
;;;   Neu nap loi, go !*pc:loading* tren command line de biet module dang nap khi loi.
;;; ====================================================================
(vl-load-com)
(setq *pc:loading* "PC_Xuong.lsp")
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
      (if (or (>= wn (- len 1e-6))
              ;; [FIX] dau phun: nhon qua hep (~ duong dinh mai, < 1% khoang cach toi da) khong phai nhon that -> rai deu, khong ep dau o tam
              (and (not *rb:detm*) (< wn (* 0.01 mx))))
        (rb:even len mx stp)
        (progn
          (cond
            ;; dau bao: nhon hep (< be rong toi thieu) -> 2 dau o 2 BEN BIEN duoi nhon
            ((and *rb:detm* *rb:ridgew* (< wn *rb:ridgew*))
             (setq inner (if (< wn (* 0.01 mx)) (list c) (list lo hi))
                   edge (/ wn 2.0)))
            ;; [FIX] dau phun: cho sai so 1% (nhon ve rong 3001 so voi 3000 van la nhon nho -> 1 dau o TAM nhon)
            ((<= wn (+ mx (if *rb:detm* 0.0 (* 0.01 mx))))
             (setq inner (list c) edge 0.0))
            (T
            (progn
              (setq n (fix (/ wn mx)))
              ;; [FIX] dau phun: cho sai so 1% khoang cach toi da (nhon ve rong 3001 so voi 3000 van tinh la 1 khoang, khong them dau o giua)
              (if (< (* n mx) (- wn (if *rb:detm* 1e-6 (* 0.01 mx)))) (setq n (1+ n)))
              (if (< n 1) (setq n 1))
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

;; diem 3D (x y z) cho vlax-3d-point (thieu z -> 0)
(defun rb:p3w (p) (list (float (car p)) (float (cadr p)) (if (caddr p) (float (caddr p)) 0.0)))

;; COPY MOT LAN toi nhieu diem (thay cho moi diem 1 lenh COPY -> nhanh hon nhieu khi co hang nghin block).
;;  ent  = ename block mau ; base = diem goc (WCS) ; lst = danh sach diem dich (WCS, (x y z))
;;  Tra ve danh sach (x y ename) THEO THU TU lst (moi block da duoc rb:applysc). Block khong tao duoc -> bo qua.
;;  Khong dung COPYMODE cua lenh goi: tu dat 0 (copy nhieu lan) roi tra lai gia tri cu.
;;  [SUA] Khong dung lenh COPY nua (COPY ket thuc som -> cac "_non" con lai roi ra dong lenh: Unknown command "NON").
;;  Copy bang ActiveX: vla-copy + vla-move (WCS), khong phu thuoc prompt / OSNAP / COPYMODE / lenh COPY bi dinh nghia lai.
(defun rb:copyplace (ent base lst / obj bp nw en res nerr msg)
  (setq nerr 0)
  (cond
    ((or (null ent) (null (entget ent)))
     (princ "\nCANH BAO: block mau khong con trong ban ve (da bi xoa / undo) - chon lai block mau."))
    (T
     (vl-load-com)
     (setq obj (vlax-ename->vla-object ent)
           bp  (vlax-3d-point (rb:p3w base)))
     (foreach tp lst
       (setq nw (vl-catch-all-apply 'vla-copy (list obj)))
       (if (vl-catch-all-error-p nw)
         (progn (setq nerr (1+ nerr))
                (if (null msg) (setq msg (vl-catch-all-error-message nw))))
         (progn
           (vl-catch-all-apply 'vla-move (list nw bp (vlax-3d-point (rb:p3w tp))))
           (setq en (vlax-vla-object->ename nw))
           (rb:applysc en)
           (setq res (cons (list (car tp) (cadr tp) en) res)))))
     (if (> nerr 0)
       (princ (strcat "\nCANH BAO: copy duoc " (itoa (length res)) " block / " (itoa (length lst)) " vi tri"
                      (if msg (strcat " (" msg ")") "")
                      ". Kiem tra layer block mau co bi khoa khong.")))))
  (reverse res)
)


;; Layer TUONG HANH LANG (HallWall) co tinh nang GIONG layer TUONG BAO: khi lay = layer TUONG BAO thi
;; polyline tren layer hanh lang cung duoc tinh la tuong bao. Tra ve ten layer (hoac "A,B" cho ssget)
(defun pc:hall ( / h w)
  (setq h (rb:regr "HallWall") w (rb:regr "Wall"))
  (if (and h (/= h "") (or (null w) (/= (strcase h) (strcase w)))) h nil)
)

;; NHA CONG CONG - khu rai dau bao: giu nguyen nhu dau phun (tuong bao + tuong hanh lang gop, tru cac phong)
;;  de HANH LANG VONG (vung giua tuong bao va cac khoi phong / tuong hanh lang ben trong) van duoc rai dau.
;;  Neu dat *pc:pubhall* = T thi chi giu polyline layer TUONG HANH LANG lam khu (tuong bao khong tao khu);
;;  chi nen bat khi layer HANH LANG ve bao tron toan bo hanh lang.
;; ban XUONG / KHO: khong tach tuong hanh lang -> tra nguyen danh sach tuong
(defun pc:pubzone (ens)
  ens
)

(defun pc:wallset (lay / h)
  (if (and lay (rb:regr "Wall") (= (strcase lay) (strcase (rb:regr "Wall"))) (setq h (pc:hall)))
    (strcat lay "," h)
    lay)
)

;; ============================================================
;; TUONG PHONG (RoomWall) CHO NHA XUONG / KHO - co tinh nang GIONG TUONG BAO
;;   - Moi polyline tren layer TUONG PHONG = 1 khu vuc rai dau phun / dau bao / beam nhu tuong bao.
;;   - Khu tuong bao (lon) khong rai dau trong phong (rz:drop).
;;   - Tuong phong GAN TIEP GIAP tuong bao (khe giua 2 tuong <= khe tuong da khai bao, mac dinh 200 mm):
;;     BO QUA VI TRI TUONG BAO do (khong rai dau vao khe giua tuong phong va tuong bao) - xem pc:xadjdrop.
;;   - Layer tuong phong trung layer tuong bao -> khong tach phong (nil).
;; ============================================================
(defun pc:xroomlay ( / r w)
  (setq r (rb:regr "RoomWall") w (rb:regr "Wall"))
  (if (and r (/= r "") (or (null w) (/= (strcase r) (strcase w)))) r nil)
)

(defun pc:xrooms ( / lay)
  (if (setq lay (pc:xroomlay))
    (rb:winfilter (rb:layerpolys lay 3) "c"))
)

;; Khu tuong bao (en): bo cac vi tri (dau phun / dau bao) nam trong phong hoac trong khe <= khe tuong
;; giua bien tuong bao va bien tuong phong (tuong phong sat tuong bao). rpolys = cac da giac tuong phong (2D)
(defun pc:xadjdrop (lst en rpolys fac / wz g out n)
  (setq wz  (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts en))
        g   (rz:gapw fac)
        out nil n 0)
  (foreach q lst
    (if (rz:inwall (list (car q) (cadr q)) wz rpolys -1.0 g)
      (setq n (1+ n))
      (setq out (cons q out))))
  (if (> n 0)
    (princ (strcat "\n  Tuong phong sat tuong bao: bo qua " (itoa n) " vi tri tuong bao.")))
  (reverse out)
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
  (foreach k (append '("Wall" "HallWall" "RoomWall") (if (or *pz:run* (pz:autop)) '("XuongWall" "KhoWall")))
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
        (foreach l lays (pc:nesttouch) (vl-catch-all-apply 'pc:nestmake (list l w))))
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
                (if (and (not (assoc (car e) strips))   ; nhan dien xuong/kho: khong tach (va tu dong kin) polyline ho
                         (or (not *pz:run*) (pz:closedp (car e) (* 0.005 t0))))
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
(defun rb:layerpolys (lay nmin / ss i en lst)
  (if lay (vl-catch-all-apply 'pc:gapprep (list *rb:win*)))
  (if (and lay
           (setq ss (ssget "X" (list '(0 . "LWPOLYLINE,POLYLINE") (cons 8 (pc:wallset lay))
                                     (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (and (>= (length (rb:polypts en)) nmin) (not (member en *pc:gapdrop*)))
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
      ;; [CHAN DOAN] cho biet nhon nao dang duoc dung (layer, so polyline, khoang theo 2 phuong)
      (if (and ia (not *rb:detm*))
        (princ (strcat "\n  [nhon] layer " (if *rb:lr* *rb:lr* "?") ": " (itoa (length rens)) " polyline | phuong along "
                       (rtos (car ia) 2 0) ".." (rtos (cdr ia) 2 0) " (rong " (rtos (- (cdr ia) (car ia)) 2 0)
                       ") | phuong perp " (rtos (car ip) 2 0) ".." (rtos (cdr ip) 2 0) " (rong " (rtos (- (cdr ip) (car ip)) 2 0) ")")))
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


;; ============================================================
;; VE TRUC HANH LANG (duong mau do, net dut) THAY CHO DAU BAO trong hanh lang
;;   *rz:axdraw* = "1" (mac dinh): hanh lang co truc tam -> KHONG rai dau bao, ve truc tam len layer *rz:axlay*
;;   *rz:axdraw* = "0": rai dau bao theo truc tam nhu cu   (go (setq *rz:axdraw* "0") truoc khi chay lenh)
;; ============================================================
(if (null *rz:axdraw*) (setq *rz:axdraw* "1"))

(if (null *rz:axlay*) (setq *rz:axlay* "PC-TRUC-HANH-LANG"))

(setq *rz:axpend* nil *rz:axdone* nil *rz:axheads* nil)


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


;; ---- TRUC HANH LANG theo CANH NGOAI: moi canh ngoai cua vung offset vao GIUA khe toi vat can doi dien
;; (phong / khung long / canh doi dien cua vung), doan nao khong co khe hanh lang thi bo, roi noi cac goc.
;; Be rong khe hop le: tu *rz:cwmin* den *rz:axcap* (m).
(if (null *rz:axcap*) (setq *rz:axcap* 8.0))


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


;; ============================================================
;; NHAN DIEN NHOM NHA XUONG / KHO THEO LAYER TUONG  (tien to pz:) - CHI loai NHA XUONG / KHO, CHI rai dau phun
;;   Registry: XuongWall, KhoWall = ten layer ; XKAuto = "1" bat (mac dinh tat).
;;   Moi polyline KHEP KIN tren 1 trong 2 layer = 1 khu vuc; buoc rai toi da: xuong 4 m, kho 3 m.
;;   Ranh gioi ho / tu cat, hoac khu 2 loai chong lan nhau -> BAO LOI va BO QUA, khong gan sang nhom khac.
;;   TUONG PHONG (RoomWall) an theo nhom cua khu bao quanh no.
;; ============================================================
(setq *pz:run* nil)

(defun pz:autop () (and (= (rb:regr "XKAuto") "1") (/= *wr:pub* "1")))
(defun pz:mx (g) (if (= g "K") 3.0 4.0))
(defun pz:gname (g) (if (= g "K") "KHO" "XUONG"))

;; (loi . canh-bao) cua cau hinh 2 layer
(defun pz:cfg ( / x k errs warns it v o)
  (setq x (rb:regr "XuongWall") k (rb:regr "KhoWall"))
  (if (and (null x) (null k))
    (setq errs (list "Chua khai bao layer TUONG XUONG / TUONG KHO.")))
  (if (and x k (= (strcase x) (strcase k)))
    (setq errs (cons "TUONG XUONG va TUONG KHO dang dung CHUNG 1 layer." errs)))
  (foreach it (list (cons "TUONG XUONG" x) (cons "TUONG KHO" k))
    (if (setq v (cdr it))
      (progn
        (if (not (tblsearch "LAYER" v))
          (setq errs (cons (strcat (car it) ": layer '" v "' khong co trong ban ve.") errs)))
        (foreach o '(("Wall" . "TUONG BAO") ("HallWall" . "TUONG HANH LANG") ("RoomWall" . "TUONG PHONG")
                     ("Beam" . "DAM") ("Ridge" . "NHON") ("Apex" . "DINH MAI"))
          (if (and (rb:regr (car o)) (= (strcase (rb:regr (car o))) (strcase v)))
            (setq errs (cons (strcat (car it) " trung layer '" v "' voi khai bao " (cdr o)
                                     " - hay khai bao layer rieng hoac tat nhan dien tu dong.") errs)))))
      (setq warns (cons (strcat "Chua khai bao layer " (car it) " - khong co khu loai nay.") warns))))
  (cons (reverse errs) (reverse warns))
)

(defun pz:pts2d (en) (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts en)))

;; polyline khep kin: co co dong, hoac dinh dau trung dinh cuoi (sai so tol)
(defun pz:closedp (en tol / ed pts)
  (setq ed (entget en) pts (pz:pts2d en))
  (or (= 1 (logand 1 (cond ((cdr (assoc 70 ed))) (T 0))))
      (and (> (length pts) 2) (<= (distance (car pts) (last pts)) tol)))
)

;; 2 doan cat nhau THUC SU (khong tinh cham dau mut) -> diem cat, khong thi nil
(defun pz:segx (a b c d / rx ry sx sy den qx qy tt uu)
  (setq rx (- (car b) (car a)) ry (- (cadr b) (cadr a))
        sx (- (car d) (car c)) sy (- (cadr d) (cadr c))
        den (- (* rx sy) (* ry sx)))
  (if (> (abs den) 1e-9)
    (progn
      (setq qx (- (car c) (car a)) qy (- (cadr c) (cadr a))
            tt (/ (- (* qx sy) (* qy sx)) den)
            uu (/ (- (* qx ry) (* qy rx)) den))
      (if (and (> tt 1e-7) (< tt 0.9999999) (> uu 1e-7) (< uu 0.9999999))
        (list (+ (car a) (* tt rx)) (+ (cadr a) (* tt ry))))))
)

(defun pz:edges (pts / a b out)
  (setq a (last pts))
  (foreach b pts
    (if (> (distance a b) 1e-6) (setq out (cons (list a b) out)))
    (setq a b))
  (reverse out)
)

(defun pz:selfx (pts / es e1 bad)
  (setq es (pz:edges pts))
  (while (and es (not bad))
    (setq e1 (car es) es (cdr es))
    (if (vl-some '(lambda (e2) (pz:segx (car e1) (cadr e1) (car e2) (cadr e2))) es)
      (setq bad T)))
  bad
)

;; p nam HAN trong da giac (sau hon tol)
(defun pz:deep (p pl tol) (and (rb:inpoly p pl 1e-9) (> (rb:bdist p pl) tol)))

;; dinh cua a + trung diem tung doan cua a (da cat tai cac giao diem voi b)
(defun pz:samples (a b / out e f xs p prev)
  (foreach e (pz:edges a)
    (setq xs nil)
    (foreach f (pz:edges b)
      (if (setq p (pz:segx (car e) (cadr e) (car f) (cadr f))) (setq xs (cons p xs))))
    (setq xs (vl-sort xs '(lambda (u v) (< (distance (car e) u) (distance (car e) v))))
          prev (car e)
          out (cons prev out))
    (foreach p (append xs (list (cadr e)))
      (setq out (cons (list (* 0.5 (+ (car prev) (car p))) (* 0.5 (+ (cadr prev) (cadr p)))) out)
            prev p)))
  out
)

;; 1 diem luoi 15x15 nam han trong CA HAI da giac (bat truong hop 2 khu ve trung khit)
(defun pz:common (a b tol / xs ys x0 y0 dx dy i j p hit)
  (setq xs (mapcar 'car a) ys (mapcar 'cadr a)
        x0 (apply 'min xs) y0 (apply 'min ys)
        dx (/ (- (apply 'max xs) x0) 16.0) dy (/ (- (apply 'max ys) y0) 16.0)
        i 1)
  (while (and (not hit) (< i 16))
    (setq j 1)
    (while (and (not hit) (< j 16))
      (setq p (list (+ x0 (* i dx)) (+ y0 (* j dy))))
      (if (and (pz:deep p a tol) (pz:deep p b tol)) (setq hit T))
      (setq j (1+ j)))
    (setq i (1+ i)))
  hit
)

;; 2 khu chong lan (long nhau / cat nhau / trung nhau). Chung canh tuong (lech <= tol) KHONG tinh
(defun pz:overlap (a b tol)
  (or (vl-some '(lambda (p) (pz:deep p b tol)) (pz:samples a b))
      (vl-some '(lambda (p) (pz:deep p a tol)) (pz:samples b a))
      (pz:common a b tol))
)

(defun pz:tag (en / pts n c)
  (setq pts (rb:polypts en) n (float (length pts)))
  (if (> n 0.0)
    (setq c (trans (list (/ (apply '+ (mapcar 'car pts)) n) (/ (apply '+ (mapcar 'cadr pts)) n) 0.0) 0 1)))
  (strcat "layer '" (cdr (assoc 8 (entget en))) "', handle " (cdr (assoc 5 (entget en)))
          (if c (strcat ", tam (" (rtos (car c) 2 0) ", " (rtos (cadr c) 2 0) ")") ""))
)

;; phan loai polyline tren 1 layer: tra ve (hop-le . loi), moi muc (en g pts)
(defun pz:load (lay g ctol / en pts why good bad)
  (foreach en (if lay (rb:layerpolys lay 2))
    (if (= (strcase (cdr (assoc 8 (entget en)))) (strcase lay))
      (progn
        (setq pts (pz:pts2d en)
              why (cond ((< (length pts) 3) "it hon 3 dinh")
                        ((not (pz:closedp en ctol)) "polyline HO (chua khep kin)")
                        ((pz:selfx pts) "ranh gioi TU CAT")
                        ((<= (rb:parea pts) (* ctol ctol)) "dien tich bang 0")))
        (if why
          (progn
            (princ (strcat "\n  LOI ranh gioi (" why "), bo qua: " (pz:tag en)))
            (setq bad (cons (list en g pts) bad)))
          (setq good (cons (list en g pts) good))))))
  (cons (reverse good) (reverse bad))
)

;; doi tuong khong phai polyline tren layer tuong xuong / kho: bao ra, tra ve cac muc (nil g diem)
(defun pz:others (lay g / ss i en ed pts a b out n)
  (setq n 0)
  (if (and lay
           (setq ss (ssget "X" (list '(0 . "LINE,ARC,CIRCLE,SPLINE,ELLIPSE") (cons 8 (kb:lesc lay))
                                     (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0 n (sslength ss))
      (repeat n
        (setq en (ssname ss i) i (1+ i) ed (entget en)
              a (cdr (assoc 10 ed)) b (cdr (assoc 11 ed)) pts nil)
        (if a (setq pts (list (list (car a) (cadr a)))))
        (if (and b (= (cdr (assoc 0 ed)) "LINE"))
          (setq pts (append pts (list (list (car b) (cadr b))
                                      (list (* 0.5 (+ (car a) (car b))) (* 0.5 (+ (cadr a) (cadr b))))))))
        (setq out (cons (list nil g pts) out)))
      (princ (strcat "\n  CANH BAO: layer '" lay "' co " (itoa n)
                     " LINE/ARC/CIRCLE/SPLINE/ELLIPSE - khong tao duoc vung (can polyline khep kin)."))))
  out
)

;; Tra ve (tuong phong nhom) : tuong = ds ename khu, phong = ds ename phong, nhom = ((ename . "X"|"K") ...)
(defun pz:collect0 (fac / cfg tol ctol x k lx lk zones bads blocked a b z r pts hit walls rooms grp n)
  (setq cfg (pz:cfg))
  (foreach a (cdr cfg) (princ (strcat "\n  LUU Y: " a)))
  (if (car cfg)
    (progn
      (princ "\nKHONG RAI - cau hinh nhan dien xuong / kho chua dung:")
      (foreach a (car cfg) (princ (strcat "\n  - " a))))
    (progn
      (setq tol  (if (pc:gapon) (pc:gapt) (* 10.0 (/ fac 1000.0)))
            ctol (/ fac 1000.0)
            x (rb:regr "XuongWall") k (rb:regr "KhoWall")
            lx (pz:load x "X" ctol) lk (pz:load k "K" ctol)
            zones (append (car lx) (car lk))
            bads (append (cdr lx) (cdr lk) (pz:others x "X") (pz:others k "K")))
      ;; 2 loai chong lan -> loai ca hai
      (foreach a (car lx)
        (foreach b (car lk)
          (if (pz:overlap (caddr a) (caddr b) tol)
            (progn
              (princ (strcat "\n  LOI chong lan XUONG / KHO, bo qua CA HAI: " (pz:tag (car a)) "  <->  " (pz:tag (car b))))
              (setq blocked (cons (car a) (cons (car b) blocked)))))))
      ;; ranh gioi loi cua loai KIA nam trong khu -> khong chac cong nang -> bo khu
      (foreach z zones
        (if (and (not (member (car z) blocked))
                 (vl-some '(lambda (bd)
                             (and (/= (cadr bd) (cadr z))
                                  (vl-some '(lambda (p) (pz:deep p (caddr z) tol))
                                           (if (car bd) (pz:samples (caddr bd) (caddr z)) (caddr bd)))))
                          bads))
          (progn
            (princ (strcat "\n  LOI: trong khu co ranh gioi loi cua nhom khac, bo qua khu: " (pz:tag (car z))))
            (setq blocked (cons (car z) blocked)))))
      (setq zones (vl-remove-if '(lambda (z) (member (car z) blocked)) zones))
      (foreach z zones (setq grp (cons (cons (car z) (cadr z)) grp)))
      (setq walls (rb:winfilter (mapcar 'car zones) "c"))
      ;; phong: an theo nhom cua khu bao quanh
      (foreach r (pc:xrooms)
        (setq pts (pz:pts2d r)
              hit (vl-some '(lambda (z)
                              (if (vl-every '(lambda (p) (or (rb:inpoly p (caddr z) tol) (<= (rb:bdist p (caddr z)) tol))) pts)
                                z))
                           zones))
        (if hit
          (setq rooms (cons r rooms) grp (cons (cons r (cadr hit)) grp))
          (princ (strcat "\n  BO QUA phong khong nam gon trong khu xuong / kho hop le: " (pz:tag r)))))
      ;; polyline TUONG BAO cu nam ngoai moi khu: chi bao, khong tu gan nhom
      (if (rb:regr "Wall")
        (progn
          (setq n 0)
          (foreach r (rb:winfilter (rb:layerpolys (rb:regr "Wall") 3) "c")
            (setq pts (pz:pts2d r))
            (if (not (vl-some '(lambda (z) (pz:overlap pts (caddr z) tol)) (append (car lx) (car lk))))
              (setq n (1+ n))))
          (if (> n 0)
            (princ (strcat "\n  LUU Y: " (itoa n) " polyline TUONG BAO nam ngoai khu xuong / kho - KHONG rai (khong tu gan nhom).")))))
      (list walls (reverse rooms) grp)))
)

(defun pz:collect (fac / r)
  (pc:nestclean)               ; don vung tam cu de tach khe tuong lai voi ca 2 layer moi
  (setq *pz:run* T)
  (setq r (vl-catch-all-apply 'pz:collect0 (list fac)))
  (setq *pz:run* nil)
  (if (vl-catch-all-error-p r)
    (progn (princ (strcat "\nLOI nhan dien xuong / kho: " (vl-catch-all-error-message r))) nil)
    r)
)

;; polyline khu xuong / kho (chua loc) - dung de kiem tra truoc khi ve bao chay
(defun pz:raw ( / out l k)
  (foreach k '("XuongWall" "KhoWall")
    (if (setq l (rb:regr k))
      (setq out (append out (rb:winfilter (rb:layerpolys l 3) "c")))))
  out
)

;; yeu cau khai bao layer tuong theo che do dang chon
(defun pz:spec ()
  (if (pz:autop)
    '("XuongWall|KhoWall" "LANY" "Layer TUONG XUONG hoac TUONG KHO")
    '("Wall" "L" "Layer TUONG BAO"))
)

;; dong bao cao cho PCKTRA
(defun pz:ktra ( / cfg a)
  (princ (strcat "\n  Nhan dien tu dong xuong / kho (PCCC, bao chay, exit): " (if (= (rb:regr "XKAuto") "1") "BAT" "TAT")))
  (princ (strcat "\n  Layer TUONG XUONG: " (kb:dlay "XuongWall" nil)))
  (princ (strcat "\n  Layer TUONG KHO: " (kb:dlay "KhoWall" nil)))
  (if (= (rb:regr "XKAuto") "1")
    (progn
      (setq cfg (pz:cfg))
      (foreach a (car cfg) (princ (strcat "\n    LOI: " a)))))
)


(defun rb:run ( / spka auto pzr pzm g zlg ag kept fac mx stp tol walls beams rens bpl zones z res lst all skp cnt n zi zl zp dd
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

  ;; cac vung: TUONG = moi polyline tren layer tuong; DAM = moi polyline tren layer dam
  ;; nhan dien xuong / kho: CHI dau phun (rb:run con dung cho dau bao)
  (setq auto (and (member *rb:mode* '("SPK" "FLAT" "SLOPE")) (pz:autop))
        spka (and auto (= *rb:mode* "SPK")))      ; gioi han 4 m / 3 m CHI cho dau phun
  (if auto
    (setq pzr (pz:collect fac)
          pzm (caddr pzr)))
  (setq walls (if auto (car pzr) (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))
        walls (if dtm (pc:pubzone walls) walls)   ; nha cong cong: bo tuong bao, chi giu tuong hanh lang
        beams (if *rb:lb* (rb:winfilter (rb:layerpolys *rb:lb* 3) "o"))
        rens  (if *rb:lr* (rb:winfilter (rb:layerpolys *rb:lr* (if dtm 2 3)) "c")))   ; [FIX] dau phun: nhon phai la vung (>=3 dinh), duong 2 dinh khong ep dau o tam
  (setq nw (length walls) nb (length beams))
  ;; TUONG PHONG (nha xuong / kho): co tinh nang nhu tuong bao - moi polyline = 1 khu rieng; khu tuong bao bo cac vi tri trong phong / sat tuong phong
  (setq rwalls (if auto (cadr pzr) (pc:xrooms))
        nb2    (+ (length rwalls) (length walls)))
  ;; bo polyline trung / long nhau (cung loai) de khong rai nhieu luoi chong nhau
  (setq rwalls (rb:dedupzones rwalls fac tol)
        walls  (if auto      ; loc trung RIENG tung nhom, khong de khu nhom nay nuot khu nhom kia
                 (apply 'append
                        (mapcar '(lambda (gg)
                                   (rb:dedupzones (vl-remove-if-not '(lambda (e) (= (cdr (assoc e pzm)) gg)) walls) fac tol))
                                '("X" "K")))
                 (rb:dedupzones walls fac tol))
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
    (if spka (setq g (cdr (assoc (car z) pzm)) mx (* fac (pz:mx g))))
    ;; dinh mai thuoc vung nay -> phuong hang song song dinh mai
    (setq *rb:apexz* nil *rb:ainfo* nil dz dirv)
    (if apx
      (progn
        (setq wz (mapcar '(lambda (q) (list (car q) (cadr q))) (rb:wpts (car z))))
        (foreach ap apx
          (foreach cp (rb:apexclip ap wz tol) (setq *rb:apexz* (cons cp *rb:apexz*))))
        (if *rb:apexz* (setq dz (rb:apexdir *rb:apexz*)))))
    ;; lo cua khu: phong (+ khung hanh lang long ben trong, nha cong cong) -> hanh lang vong chi con dai ~3 m
    (setq hl (if (cdr z) nil rpolys))
    (setq *rb:rooms* hl)
    ;; hanh lang nha cong cong: dau bao theo TRUC TAM (rz:axisres); khong lam duoc -> rai theo vung tu do (rz:corrres) -> rb:zone
    (setq res nil)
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
    ;; tuong phong gan tiep giap tuong bao -> bo vi tri tuong bao
    (if (and hl (null (cdr z)))
      (setq lst (rz:safe 'pc:xadjdrop (list lst (car z) hl fac) lst)))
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
    (setq n 0 zp nil)
    (foreach q lst
      (if (not (or (rb:near all q dd) (dm:exist q *rb:blk* dd)))
        (setq all (cons q all) n (1+ n) zp (cons q zp))))
    (setq zl (cons (list (if (and dz (> (distance '(0.0 0.0) (list (car dz) (cadr dz))) 1e-9)) dz nil) zp (car z)) zl))
    (setq skp (+ skp (cadr res)))
    (princ (strcat "\n[" (itoa zi) "/" (itoa (length zones)) " "
                   (if (cdr z) "PHONG] " "TUONG] ")
                   (if spka (strcat (pz:gname g) " (toi da " (rtos (pz:mx g) 2 0) " m): ") "")
                   (itoa n) " dau phun | "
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
    (if auto
      (progn                 ; khu trung dau: xet rieng tung nhom voi buoc rai cua nhom do
        (setq kept nil)
        (foreach g '("X" "K")
          (setq zlg (vl-remove-if-not '(lambda (zr) (= (cdr (assoc (caddr zr) pzm)) g)) zl)
                ag  (vl-remove-if-not '(lambda (h) (vl-some '(lambda (zr) (member h (cadr zr))) zlg)) all))
          (if ag (setq kept (append kept (rb:crossdedup ag zlg rwalls (* fac (pz:mx g)) tol)))))
        (setq all kept))
      (setq all (rb:crossdedup all zl rwalls mx tol))))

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
      (setq base bpt)
      ;; [TOC DO] copy 1 lan toi tat ca vi tri (truoc: 1 lenh COPY / dau phun); hden giu thu tu nguoc nhu cu
      (setq hden (reverse (rb:copyplace *rb:blk* base lst))
            cnt  (length hden))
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
      (princ (strcat "\n- Khoang cach toi da cho phep : "
                     (if spka "XUONG 4 m, KHO 3 m (theo layer tuong)" (rtos mx 2 0))))
      (pc:report)

      ;; che do ket hop: ve ong noi cac dau phun vua rai toi ong chinh
      (if (and *rb:combo* (not (rb:det)) *np:ml* (null *np:main*))
        (progn
          (setq *np:main* (np:layermains *np:ml* (if *rb:win* *rb:win* (np:autowin lst))))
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


;; Diem tren truc nhanh: P0 + fd*f
(defun np:fp (p0 fd f)
  (list (+ (car p0) (* f (car fd))) (+ (cadr p0) (* f (cadr fd))))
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


;; ---------------- tham so mat cat ----------------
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
      (setq *np:main* (np:layermains *np:ml* (np:autowin hd)))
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
  ;; Giao dien PCCC chuyen sang DLL (PCLPAR); giu nguyen cac ham nghiep vu Lisp.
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


(defun pc:nestclean0 ( / ss i en)
  (if (setq ss (ssget "X" '((-3 ("PC_NEST")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (vl-catch-all-error-p (vl-catch-all-apply 'entdel (list en)))
          (vl-catch-all-apply 'vla-delete (list (vlax-ename->vla-object en)))))))
  (setq *pc:nestdone* nil *pc:nesttime* nil *pc:memo* nil *pc:lidx* nil *pc:gapdone* nil *pc:gapdrop* nil)
  T
)


;; [MOI] pc:nestclean = don ban sao tam polyline/line (pc:nestclean0) + ban sao tam DAU PHUN nam trong block (xsh:headclean, appid PC_NESTH).
;; pc:nestgc / pc:nestmake chi goi pc:nestclean0 de khong xoa ban sao dau phun giua chung khi dang chay lenh.
(defun pc:nestclean ()
  (pc:nestclean0)
  (if (boundp 'xsh:headclean) (vl-catch-all-apply 'xsh:headclean nil))
  T
)

(defun pc:nestgc ()
  (if (and *pc:nesttime* (> (- (getvar "DATE") *pc:nesttime*) (/ 20.0 86400.0)))
    (pc:nestclean0))
)

;; [MOI] Lam moi dong ho pc:nestgc: goi truoc moi pc:nestmake trong VONG LAP nhieu layer, de pc:nestgc (xoa het ban sao sau 20 s)
;; khong xoa mat ban sao cua layer vua quet o vong truoc (layer quet dau tien bi mat khi lenh chay lau: loi ong DN40).
(defun pc:nesttouch ()
  (if *pc:nesttime* (setq *pc:nesttime* (getvar "DATE")))
  T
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
;; [TOI UU] Chi muc: danh sach layer (IN HOA) cua LINE / POLYLINE nam trong block bname (de quy). Duyet 1 LAN / block (khong lap theo tung layer).
;; pc:blkrel: block co the cho ra doi tuong tren layer lu hay khong (layer \"0\" ke thua layer cua INSERT ngoai cung insl).
;; Block khong lien quan thi bo qua han, khong duyet cay block (XREF kien truc co hang tram block con).
(setq *pc:lidx* nil)
;; [FIX] block la XREF (flag 4 / 8 cua BLOCK record) -> khong quet
(defun pc:isxref (bname / rec)
  (and bname (setq rec (tblobjname "BLOCK" bname))
       (/= 0 (logand 12 (cdr (assoc 70 (entget rec))))))
)
(defun pc:blkidx (bname depth / hit rec en ed typ out ly)
  (cond
    ((setq hit (assoc bname *pc:lidx*)) (cdr hit))
    ((> depth 6) nil)
    (T
     (setq out nil)
     (if (setq rec (tblobjname "BLOCK" bname))
       (progn
         (setq en (entnext rec))
         (while en
           (setq ed (entget en) typ (cdr (assoc 0 ed)))
           (cond
             ((= typ "ENDBLK") (setq en nil))
             ((member typ '("LWPOLYLINE" "POLYLINE" "LINE"))
              (setq ly (strcase (cdr (assoc 8 ed))))
              (if (not (member ly out)) (setq out (cons ly out))))
             ((and (= typ "INSERT") (not (pc:isxref (cdr (assoc 2 ed)))))
              (foreach ly (pc:blkidx (cdr (assoc 2 ed)) (1+ depth))
                (if (not (member ly out)) (setq out (cons ly out))))))
           (if en (setq en (entnext en))))))
     (setq *pc:lidx* (cons (cons bname out) *pc:lidx*))
     out))
)
(defun pc:blkrel (bname lu insl / idx)
  (setq idx (pc:blkidx bname 0))
  (and idx
       (or (vl-some '(lambda (ly) (pc:laymatch ly lu)) idx)
           (and (member "0" idx) (pc:laymatch insl lu))))
)
(defun pc:nestscan (lay w / lu ss i en ed insl h2 spec hits)
  (setq lu (strcase lay))
  (if (setq ss (pc:selins w))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en   (ssname ss i) i (1+ i)
              ed   (entget en)
              insl (cdr (assoc 8 ed))
              hits (if (and (not (pc:isxref (cdr (assoc 2 ed)))) (pc:blkrel (cdr (assoc 2 ed)) lu insl)) (pc:blk (cdr (assoc 2 ed)) lay 0)))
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
      (if (and *pc:nestdone* (not (equal w *pc:nestwin*))) (pc:nestclean0))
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
(if (and (null *pc:lp0*) (boundp 'rb:layerpolys) rb:layerpolys)
  (setq *pc:lp0* rb:layerpolys))

(if *pc:lp0*
  (defun rb:layerpolys (lay nmin)
    (if lay (vl-catch-all-apply 'pc:nestmake (list lay *rb:win*)))
    (if (and lay (/= (pc:wallset lay) lay))
      (vl-catch-all-apply 'pc:nestmake (list (pc:hall) *rb:win*)))
    (eval (list *pc:lp0* (list 'quote lay) (list 'quote nmin)))
  )
)


;; xoa ban sao tam khi ket thuc lenh (chi khi khong con lenh nao dang chay)
(defun pc:rxend (r c)
  (if (= (getvar "CMDNAMES") "")
    (setq *pc:gapdone* nil *pc:gapdrop* nil))
  ;; *pc:hold* = T khi dang chay dim tu dong tu giao dien: khong xoa ban sao tuong tam giua cac nhom dim
  ;; KHONG tu y de lai ban sao polyline (layer trong block / khu tach): khi khong con lenh nao chay thi DON HET,
  ;; ke ca khi *pc:hold* bi ket (do loi giua chung) - TRU khi *pc:hold* = T: pcd:runs tu don o cuoi lenh (neu don o day thi nhom dim sau mat tuong, 0 khu vuc)
  (if (and (or *pc:nesttime* *pc:hold* *pc:nestdone* *xsh:hn*) (= (getvar "CMDNAMES") "") (not *pc:hold*))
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
(defun wr:linkok (ra rb vcap / ov)
  (setq ov (- (min (nth 3 ra) (nth 3 rb)) (max (nth 2 ra) (nth 2 rb))))
  (and (or (> ov 0.0)
           ;; TU DONG: hang chi co 1 dau (khu hep, 1 cot) co bo rong = 0 -> van noi tiep neu o gan
           (and (pz:autop)
                (or (= (length (car ra)) 1) (= (length (car rb)) 1))
                (>= ov (- vcap))))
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
                     rpl pub pzw zp zd zres dsR dsO resO resR nrT bw nbo allb)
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
      (setq pzw (if (pz:autop) (car (pz:collect (/ 1.0 fm)))))
      (setq wl  (if (rb:regr "Wall")
                  (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
                          (rb:layerpolys (rb:regr "Wall") 3)))
            rpl (if (rb:regr "RoomWall")
                  (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2)))
                          (rb:layerpolys (rb:regr "RoomWall") 3)))
            pub nil)
      ;; bo nho cac doan day da ve (nha cong cong: tranh chong day giua moi zone) + vi tri moi dau bao
      (setq *wr:pused* nil *wr:pbad* 0
            *wr:pall* (mapcar '(lambda (d) (list (car d) (cadr d))) dets))
      (if (pz:autop)
        (progn                  ; TU DONG: moi khu xuong / kho di vong day rieng
          (setq wl (mapcar '(lambda (e2) (mapcar '(lambda (q2) (list (car q2) (cadr q2))) (rb:polypts e2))) pzw)
                loops nil nr 0 zd dets)
          (foreach zp wl
            (setq zres (vl-remove-if-not '(lambda (d) (rb:inpoly (list (nth 2 d) (nth 3 d)) zp 1e-6)) zd)
                  zd   (vl-remove-if '(lambda (d) (member d zres)) zd))
            (if (> (length zres) 1)
              (setq resO (wr:mkloops zres dn tolp fm (list zp) nil maxa maxc nm nearL "" nil)
                    loops (append loops (car resO))
                    nr (+ nr (cadr resO)))
              (if zres (princ "\nCANH BAO: 1 khu chi co 1 dau bao - khong noi day, kiem tra thu cong."))))
          (if zd (princ (strcat "\nCANH BAO: " (itoa (length zd)) " dau bao nam ngoai khu xuong / kho - khong noi day."))))
        (setq resO (wr:mkloops dets dn tolp fm wl nil maxa maxc nm nearL "" nil)
              loops (car resO)
              nr    (cadr resO)))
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
                            (if (pz:autop) pzw (if (rb:regr "Wall") (rb:layerpolys (rb:regr "Wall") 3))))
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


;; ---------------- tham so mat cat ----------------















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
  (setq res nil)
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


(defun hd:run ( / pzr fac mx stp tol walls beams rens zones z res lst all skp cnt n zi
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

  (setq pzr (if (pz:autop) (pz:collect fac)))
  (setq walls (if (pz:autop) (car pzr) (pc:pubzone (rb:winfilter (rb:layerpolys *rb:lw* 3) "c")))   ; nha cong cong: bo tuong bao, chi giu tuong hanh lang
        rens  (if *rb:lr* (rb:winfilter (rb:layerpolys *rb:lr* 2) "c")))
  (setq nw (length walls) nred 0)
  (setq rwalls (if (pz:autop) (cadr pzr) (pc:xrooms))   ; nha xuong / kho: tuong phong co tinh nang nhu tuong bao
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
    (setq hl (if (cdr z) nil rpolys))
    (setq *rb:rooms* hl)
    (setq res (hd:zonecalc z mx stp tol dz rens nil))
    (setq *rb:rooms* nil)
    (if (and slope apx (null *rb:apexz*))
      (princ (strcat "\n[!] Vung " (itoa zi) ": khong co duong dinh mai nam trong vung nay.")))
    (if (and slope *rb:apexz* (null *rb:ainfo*))
      (princ (strcat "\n[!] Vung " (itoa zi) ": co dinh mai nhung KHONG chon duoc hang dau bao cach dinh "
                     (rtos *hd:dminm* 2 2) "-" (rtos *hd:dmaxm* 2 2) " m -> rai theo quy tac thuong.")))
    (setq lst (pc:filtpts (rz:drop (car res) (cdr z) hl tol)))
    ;; tuong phong gan tiep giap tuong bao -> bo vi tri tuong bao
    (if (and hl (null (cdr z)))
      (setq lst (rz:safe 'pc:xadjdrop (list lst (car z) hl fac) lst)))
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
      (setq base bpt)
      ;; [TOC DO] copy 1 lan toi tat ca vi tri (truoc: 1 lenh COPY / dau bao)
      (setq cnt (length (rb:copyplace *hd:blk* base lst)))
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


;; ---------------- tham so mat cat ----------------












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


(defun dr:run ( / pzr fac fac2 off gap ncol nrow n bks bm cbs x m tol doors dbs walls polys ex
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
  ;; [FIX] pz:collect bat dau bang (pc:nestclean) -> XOA het ban sao tam (cua trong block) neu quet cua truoc.
  ;; Lay TUONG truoc, roi moi quet CUA => ban sao tam cua con song den het lenh (truoc day cua = nil -> toa do (0,0)).
  (setq walls (if (pz:autop)
                (progn (setq pzr (pz:collect fac)) (append (car pzr) (cadr pzr)))
                (append (if *rb:lw* (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))
                        (if (rb:regr "RoomWall") (rb:winfilter (rb:layerpolys (rb:regr "RoomWall") 3) "c"))))
        doors (dr:undup (rb:winfilter (rb:layerpolys *rb:ld* 3) "c") (* 0.3 fac))
        dbs   (mapcar 'dr:doorbox doors)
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
  (if (and lay (/= (pc:wallset lay) lay))
    (vl-catch-all-apply 'pc:nestmake (list (pc:hall) *bm:win*)))
  (if lay (vl-catch-all-apply 'pc:gapprep (list *bm:win*)))
  (if (and lay
           (setq ss (ssget "X" (list '(0 . "LWPOLYLINE,POLYLINE") (cons 8 (pc:wallset lay))
                                     (cons 410 (getvar "CTAB"))))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (and (>= (length (bm:polypts en)) nmin) (not (member en *pc:gapdrop*)))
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


;; ---------------- tham so mat cat ----------------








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
(defun bm:run ( / pzr fac fac2 mx wm rw maxl gap off tol b1 pname walls rens dirv dm p1 p2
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
  (setq pzr (if (pz:autop) (pz:collect fac)))
  (setq rwalls (if (pz:autop) (cadr pzr) (if (pc:xroomlay) (bm:winfilter (bm:layerpolys (pc:xroomlay) 3)))))   ; nha xuong / kho: tuong phong co tinh nang nhu tuong bao
  (setq walls (if (pz:autop) (car pzr) (pc:pubzone (bm:winfilter (bm:layerpolys (bm:regr "Wall") 3))))   ; nha cong cong: bo tuong bao, chi giu tuong hanh lang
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
    ;; tia cua vung tuong bao nam trong tuong phong (hoac trong khe giua tuong phong va tuong bao <= khe tuong) -> bo
    (if (and rpolys (not (member z rwalls)))
      (setq rays (vl-remove-if
                   '(lambda (rr2 / mp2)
                      (setq mp2 (list (/ (+ (car (car rr2)) (car (cadr rr2))) 2.0)
                                      (/ (+ (cadr (car rr2)) (cadr (cadr rr2))) 2.0)))
                      (or (vl-some '(lambda (pl) (bm:inpoly mp2 pl 0.0)) rpolys)
                          (rz:inwall mp2 (bm:ptsxy z) rpolys -1.0 (rz:gapw fac))))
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


;; ---------------- tham so mat cat ----------------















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
      ((and (not (pz:autop)) (null *rb:lw*)) "Chua khai bao layer tuong bao.")
      ((and (not (pz:autop)) (null (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))) "Khong co polyline tuong bao nao trong khu vuc.")
      ((and (pz:autop) (null (pz:raw))) "Khong co polyline tuong xuong / kho nao trong khu vuc.")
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
      ((and (not (pz:autop)) (null *rb:lw*)) "Chua khai bao layer tuong bao.")
      ((and (not (pz:autop)) (null (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))) "Khong co polyline tuong bao nao trong khu vuc.")
      ((and (pz:autop) (null (pz:raw))) "Khong co polyline tuong xuong / kho nao trong khu vuc.")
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
      ((and (not (pz:autop)) (null (bm:regr "Wall"))) "Chua khai bao layer tuong bao.")
      ((and (not (pz:autop)) (null (bm:winfilter (bm:layerpolys (bm:regr "Wall") 3)))) "Khong co polyline tuong bao nao trong khu vuc.")
      ((and (pz:autop) (null (pz:raw))) "Khong co polyline tuong xuong / kho nao trong khu vuc.")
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
      ((and (= *dr:sup* "1") (or (null m) (<= m 0.0) (null si) (< si 0.0) (and (not (pz:autop)) (null *rb:lw*) (null (rb:regr "RoomWall")))))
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
          ((member det '("SFLAT" "SSLOPE")) (list '("DBlk" "B" "Block DAU BAO KHOI") (pz:spec)))
          ((member det '("HFLAT" "HSLOPE")) (list '("HBlk" "B" "Block DAU BAO NHIET") (pz:spec)))
          (T (list '("BmBlk" "B" "Block DAU BEAM (dynamic)") (pz:spec)))))))
  (if (= (qd:g "kdoor") "1")
    (setq spec (append spec '(("Door" "L" "Layer CUA THOAT NAN") ("DrBlks" "BL" "Cum chuong/den/nut an")))))
  (if (= (qd:g "kwire") "1")
    (setq spec (append spec '(("DBlk|HBlk" "BANY" "Block DAU BAO (khoi hoac nhiet)")))))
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
     (princ "\nLoai hinh cong trinh: NHA XUONG, NHA KHO (F5)")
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
  ;; Giao dien PCBC chuyen sang DLL (PCLPARBC); giu nguyen cac ham nghiep vu Lisp.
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
;; loai "W" = tuong bao (+ hanh lang) ; "R" = tuong phong (chi khi nha cong cong). Khu vuc < *ex:mina* m2 bi bo qua.
(defun ex:zones ( / fac mina en pts ar out rw i res z)
  (setq fac (ex:fac) mina (* (ex:val *ex:mina*) fac fac))
  (foreach en (if (pz:autop) (car (pz:collect fac)) (rb:winfilter (rb:layerpolys *rb:lw* 3) "c"))
    (setq pts (rb:polypts en))
    (if (and pts (>= (length pts) 3))
      (progn
        (setq ar (wr:polyarea pts))
        (if (>= ar mina) (setq out (cons (list ar pts "W") out))))))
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
;; Cua ma CA 2 diem canh deu nam NGOAI moi khu vuc (vd. cua ve lech ra ngoai tuong bao): thu doi dan 2 diem canh ra xa
;; tam cua (moi buoc = be day cua, toi thieu 100 mm, toi da 6 buoc), lay diem dau tien nam trong mot khu vuc.
;; Tra ve (khu-vuc diem) hoac nil. Chi duoc goi khi cach tinh thuong that bai nen khong doi ket qua cac cua da dat duoc.
(defun ex:probe (g eoff zones / step j q z res)
  (setq step (max (nth 4 g) (ex:mm "100")) j 1)
  (while (and (null res) (<= j 6))
    (foreach q (ex:sides g (+ eoff (* j step)))
      (if (and (null res) (setq z (ex:zoneof q zones)))
        (setq res (list z q))))
    (setq j (1+ j)))
  res
)
;; Den exit khong bao gio de NGUOC chu: goc 180 do -> 0 (cac goc 90 / 270 giu nguyen)
(defun ex:upright (rot)
  (if (equal rot pi 1e-6) 0.0 rot)
)

;; TAM GIAO CAT giua cua (ename en, hop bao g = ex:dgeom) va tung tuyen duong thoat nan (polyline tren layer DUONG THOAT NAN).
;; Moi tuyen cat cua cho 1 toa do doc theo truc dai cua cua (x neu cua nam ngang, y neu cua dung) = trung diem giua
;; diem xa nhat va gan nhat cua tuyen nam tren / trong hop bao cua (dinh tuyen + giao diem voi 4 canh hop bao, noi 50 mm).
;; Tra ve danh sach toa do (rong neu khong tuyen nao cat cua).
(defun ex:crosspts (en routes g / bx tol x0 y0 x1 y1 c1 c2 c3 c4 out r pts a b p e lo hi h)
  (setq bx (dr:doorbox en) tol (ex:mm "50")
        x0 (- (nth 0 bx) tol) y0 (- (nth 1 bx) tol)
        x1 (+ (nth 2 bx) tol) y1 (+ (nth 3 bx) tol)
        c1 (list x0 y0) c2 (list x1 y0) c3 (list x1 y1) c4 (list x0 y1)
        h (nth 2 g))
  (foreach r routes
    (setq pts nil a nil)
    (foreach b r
      (if (and (<= x0 (car b) x1) (<= y0 (cadr b) y1)) (setq pts (cons b pts)))
      (if a
        (foreach e (list (list c1 c2) (list c2 c3) (list c3 c4) (list c4 c1))
          (if (setq p (inters a b (car e) (cadr e) T)) (setq pts (cons p pts)))))
      (setq a b))
    (if pts
      (progn
        (setq lo (apply 'min (mapcar (if h 'car 'cadr) pts))
              hi (apply 'max (mapcar (if h 'car 'cadr) pts))
              out (cons (/ (+ lo hi) 2.0) out)))))
  (reverse out)
)

;; Den exit LOI THOAT tai cac cua tren layer CUA THOAT NAN.
;; Vi tri doc theo cua: UU TIEN tam giao cat cua cua voi duong thoat nan (neu co; nhieu tuyen cat cua -> moi tuyen 1 den),
;; khong co tuyen thi o giua cua. Phia: canh cua nam trong khu vuc. Goc xoay theo huong vao phong nhung khong bao gio nguoc chu.
(defun ex:planexit (doors zones ref / out en g len eoff minw qs z1 z2 z q q0 pr zz routes cl cc cands cd rot)
  (setq eoff (ex:mm *ex:eoff*) minw (ex:mm *ex:minw*)
        routes (if *rb:lpath* (ex:routes *rb:lpath*)))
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
        (if (and (null q) (setq pr (ex:probe g eoff zones)))
          (setq z (car pr) q (cadr pr)))
        (if (null q)
          (progn
            (setq *ex:nout* (1+ *ex:nout*))
            (princ (strcat "\n  [PCEX] Cua khong nam sat khu vuc nao: tam (" (rtos (car g) 2 1) " " (rtos (cadr g) 2 1)
                           ") dai " (rtos (nth 3 g) 2 1) " day " (rtos (nth 4 g) 2 1)
                           " - 2 diem canh (" (rtos (car (car qs)) 2 1) " " (rtos (cadr (car qs)) 2 1) ") va ("
                           (rtos (car (cadr qs)) 2 1) " " (rtos (cadr (cadr qs)) 2 1) ") deu ngoai tuong bao.")))
          (progn
            ;; goc xoay tinh theo canh cua (huong vao phong), TRUOC khi doi diem doc theo cua
            (setq rot (ex:upright (ex:rotside g q))
                  cands (list (list z q))
                  cl (if routes (ex:crosspts en routes g)))
            (if cl
              (progn
                (setq cands nil)
                (foreach cc cl
                  (setq q0 (if (nth 2 g) (list cc (cadr q)) (list (car q) cc)))
                  (if (setq zz (ex:zoneof q0 zones)) (setq cands (cons (list zz q0) cands))))
                (setq cands (if cands (reverse cands) (list (list z q))))))
            (foreach cd cands
              (setq z (car cd) q (cadr cd))
              (cond
                ((not (pc:ok q)) nil)
                ((ex:dupl q out (ex:mm "300")) nil)
                ((and (= *ex:skip* "1")
                      (dm:exist q ref (+ (/ len 2.0) (/ (nth 4 g) 2.0) eoff)))
                 (setq *ex:nskip* (1+ *ex:nskip*)))
                (T (setq out (cons (list (ex:zidx z) q rot) out))))))))))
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
      ;; tuyen nam ngang -> goc 0 ; tuyen thang dung -> xoay 90 do (mui ten mac dinh +X thanh +Y); chieu +/- do thong so LAT
      (setq rot (if (> (abs ty) (abs tx)) (/ pi 2.0) 0.0))))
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
;; Quy uoc: trang thai mac dinh cua block mau chi ve +X; khi truc chinh la Y block da duoc xoay 90 do nen +X thanh len tren;
;; *ex:arrleft* = "1" neu block mau chi ve -X.
(defun ex:setflip (obj ux uy / key)
  (setq key (if (>= (abs ux) (abs uy)) ux uy))
  (ex:flipto obj (if (= *ex:arrleft* "1") (> key 0.0) (< key 0.0)))
)


;; Nhu ex:insert nhung loai "A2" dung block n2 / ref r2, con lai block n1 / ref r1.
;; Loai "A1" (mui ten 1 chieu): chen voi goc 0 (tuyen ngang) hoac 90 do (tuyen thang dung), KHONG mirror; chieu +/- chi dat thong so lat.
;; Loai "A2": xoay 0 / 90 nhu truoc
(defun ex:insertk (items n1 n2 r1 r2 / it n a2 obj warned)
  (setq n 0)
  (foreach it items
    (setq a2 (= (nth 3 it) "A2")
          obj (wr:blkins (if a2 n2 n1) (if a2 r2 r1)
                         (list (car (cadr it)) (cadr (cadr it)) 0.0)
                         (caddr it)))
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
            dcs (mapcar '(lambda (en / g cl)
                           (setq g (ex:dgeom en) cl (ex:crosspts en routes g))
                           (cond ((null cl) (list (car g) (cadr g)))
                                 ((nth 2 g) (list (car cl) (cadr g)))
                                 (T (list (car g) (car cl)))))
                        doors)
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
  (setq pub nil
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
               (list (pz:spec))
               (if ex '(("ExBlk" "B" "Block DEN EXIT LOI THOAT") ("Door" "L" "Layer CUA THOAT NAN")))
               (if (and ex (rb:regr "ExitPath"))
                 '(("ExitPath" "L" "Layer DUONG THOAT NAN") ("ExArr" "B" "Block DEN EXIT MUI TEN") ("Ex2Arr" "B" "Block DEN EXIT 2 MUI TEN")))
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
  (princ (strcat "\nPCEX [" "NHA XUONG, KHO (F5)" "] - Den exit: " (cond (ex) (T "(chua khai bao)"))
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
;;;   Dung khai bao tu PCKHAIBAO (block, layer tuong, kieu dim). Chay lai khong dim trung.
;;;   Phu thuoc: PC_Core.lsp, PCKHAIBAO.lsp ; beam: goi them PCBC.lsp (bm:getcal) luc chay
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----

(rb:req "CORE")

(rb:req "KHAIBAO")


;; (Dim luon bat khi chay PCDIM)
(defun dm:on () T)

(setq *dm:mode* nil *dm:lvl* nil *dm:inside* nil *dm:all* nil *dm:wmode* nil)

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


;; 1 dim aligned a-b, dat doi ve phia away mot khoang off (bo qua dim da co)
(defun dm:wkey (a b mid / q dx dy l ux uy pa pb)
  (setq q (* 0.02 (cond (*dm:fac* *dm:fac*) (T 1000.0))))   ; o luoi ~20 mm
  ;; NHA CONG CONG: khoa co ca vi tri duong dim (W...) de cac phong / hang giong het nhau (cung khoang) van duoc dim day du
  (if *dm:inside*
    ;; TRONG tuong: cung khoang (cung phuong, cung vi tri doc phuong dim, cung chieu dai) chi dim 1 lan,
    ;; bat ke hang nao -> uu tien hang xu ly truoc (hang gan nhat)
    (progn
      (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) l (sqrt (+ (* dx dx) (* dy dy))))
      (setq ux (/ dx l) uy (/ dy l))
      (if (or (< ux -1e-9) (and (< (abs ux) 1e-9) (< uy 0.0))) (setq ux (- ux) uy (- uy)))
      (setq pa (+ (* (car a) ux) (* (cadr a) uy)) pb (+ (* (car b) ux) (* (cadr b) uy)))
      (strcat "I" (itoa (fix (+ 0.5 (/ (min pa pb) q)))) ","
                  (itoa (fix (+ 0.5 (/ l q)))) ","
                  (itoa (fix (+ 0.5 (* 100.0 ux)))) "," (itoa (fix (+ 0.5 (* 100.0 uy))))))
  (strcat "W" (itoa (fix (+ 0.5 (/ (car mid) q)))) ","
              (itoa (fix (+ 0.5 (/ (cadr mid) q)))) ","
              (itoa (fix (+ 0.5 (/ (distance (list (car a) (cadr a)) (list (car b) (cadr b))) q))))))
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
      (setq hf (dm:wallhit f (list (- (car axis)) (- (cadr axis))) wp)
            hl (dm:wallhit l axis wp))
      ;; nha cong cong + che do TAT CA: thiet bi dung 1 minh trong hang/cot van dim DU: tuong -> thiet bi -> tuong (ca 2 phia)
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
  (if (and ch (eq ax u))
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
  (setq v   (list (- (cadr u)) (car u))
        tol (* 0.02 fac) off (* 0.6 fac) mn (* 0.05 fac)
        nr 0 nc 0
        ;; nha cong cong + che do TAT CA + co dim toi tuong: thiet bi dung 1 minh trong hang/cot cung duoc dim (tuong -> thiet bi -> tuong)
        pw nil)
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
     (setq *dm:all* (and (member gid '("spk" "spkw")) (equal *pcd:allz* "1") (> (length walls) 1)))
     (setq zl (pcd:zones pts walls))
     (princ (strcat "\n[" (cadr it) "] " (if *dm:inside* "(dim TRONG tuong) " "(dim NGOAI tuong) ") (itoa (length ents)) " block"
                    (if npts (strcat " + " (itoa (length npts)) " block long trong block khac") "")
                    ", " (itoa (length zl)) " khu vuc"))
     ;; nha cong cong: liet ke thiet bi KHONG duoc dim (nam ngoai moi khu vuc tuong)
     (if zl
       (progn
         (if (= gid "spkbm") (setq *dm:all* nil))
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
             (setq *dm:all* nil *dm:wmode* nil))))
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
                 "NHA XUONG / KHO"
                 " (doi loai bang PCLOAD hoac giao dien)"))
  (setq ds (dm:dstyle))
  (if (null (tblsearch "DIMSTYLE" ds))
    (progn
      (alert (strcat "Khong thay kieu dim " ds " trong ban ve.\nHay co kieu dim nay trong ban ve roi chay lai."))
      (princ (strcat "\nKhong thay kieu dim " ds " trong ban ve.")))
    (progn
      (setq needwall (vl-some '(lambda (g) (not (member g '("apx" "smbm")))) ids))
      ;; kiem tra khai bao cho cac nhom da tich (+ layer tuong)
      (setq spec (if needwall (list '("Wall" "L" "Layer TUONG BAO")) nil))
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

;;;@@@ BEGIN MODULE PCXSEC @@@
(setq *pc:loading* "PCXSEC")

;;; ============================================================
;;; PCXSEC - VE MAT CAT SO BO NHA XUONG / KHO  (lenh PCXSEC, tien to xsec:)
;;;   CHI co trong bo PC_Xuong.lsp (khong co trong PC_CongCong.lsp): khi chuyen sang nha cong cong,
;;;   pc:use dat c:PCXSEC va cac ham xsec: ve nil.
;;;   Khai bao dung lai: layer TUONG BAO (registry "Wall") va layer DINH MAI (registry "Apex").
;;;   Layer TUONG BAO / DINH MAI nam TRONG BLOCK (ke ca block long block) duoc nhan dien: xsec:nest tao ban sao tam
;;;   (pc:nestmake, xdata PC_NEST, LINE + POLYLINE) roi xoa het o cuoi xsec:run; chon duong dinh mai bang cach bam vao block.
;;;   Layer 0 KHONG can khai bao. Don vi ban ve dung chung *rb:un* (mm / cm / m).
;;;   Quy trinh: hop thoai (2 chieu cao + quet chon mat bang) -> phan tich hinh hoc -> chon diem dat -> ve 5 doan LINE:
;;;     San (layer 0) | 2 tuong dung (layer TUONG BAO) | 2 mai doc (layer DINH MAI); mau / linetype = ByLayer.
;;;   Phan tich: (1) duong dinh mai (layer DINH MAI) trong vung quet -> phuong cat VUONG GOC duong dinh mai, di qua
;;;   trung diem duong dinh mai; (2) giao phuong cat voi layer TUONG BAO -> dung 2 chan tuong (B = khoang cach);
;;;   (3) vi tri dinh = giao diem cua duong dinh mai voi phuong cat. Khong ro rang -> hoi lai (chon 1 duong dinh mai
;;;   hoac chi phuong cat bang 2 diem); khong du du lieu -> dung, KHONG ve (khong dung bounding box / ti le 50%).
;;;   Khong doi bien he thong nao (nen khong can khoi phuc); undo gom 1 nhom; loi giua chung -> xoa cac doan da ve.
;;; ============================================================

(if (null *xsec:h1*) (setq *xsec:h1* ""))   ; chieu cao den diem mai (chuoi, theo don vi nhap)
(if (null *xsec:h2*) (setq *xsec:h2* ""))   ; chieu cao dinh cong trinh (chuoi)
(if (null *xsec:iu*) (setq *xsec:iu* "m"))  ; don vi nhap chieu cao: mm | cm | m
(if (null *xsec:win*) (setq *xsec:win* nil)) ; vung quet (xmin ymin xmax ymax) WCS
(setq *xsec:u* nil)                         ; T khi dang trong nhom undo
(setq *xsec:cw* nil *xsec:nn* 0)            ; vung quet dang xu ly / so doi tuong layer trong block da nhan dien

;; ---------------- don vi / dung sai ----------------
(defun xsec:fac ()                          ; don vi ban ve tren 1 m
  (cond ((= *rb:un* "cm") 100.0) ((= *rb:un* "m") 1.0) (T 1000.0))
)
(defun xsec:in2m (iu) (cond ((= iu "mm") 0.001) ((= iu "cm") 0.01) (T 1.0)))
(defun xsec:tolg () (/ (xsec:fac) 1000.0))  ; 1 mm: dung sai thang hang
(defun xsec:tolp () (/ (xsec:fac) 10000.0)) ; 0.1 mm: gop giao diem trung

(defun xsec:try (f args / r)                ; goi ham nhap lieu, ESC -> nil (khong huy ca lenh)
  (setq r (vl-catch-all-apply f args))
  (if (vl-catch-all-error-p r) nil r)
)

;; ---------------- vec 2D ----------------
(defun xsec:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun xsec:dt (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun xsec:cr (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun xsec:uv (v / l)
  (setq l (sqrt (xsec:dt v v)))
  (if (> l 1e-12) (list (/ (car v) l) (/ (cadr v) l)))
)
;; huong cat quy ve "trai -> phai" (x tang; x ~ 0 thi y tang)
(defun xsec:orient (u)
  (if (or (< (car u) -1e-9) (and (<= (abs (car u)) 1e-9) (< (cadr u) 0.0)))
    (list (- (car u)) (- (cadr u)))
    u)
)

;; ---------------- doc hinh hoc layer ----------------
;; Layer nam TRONG BLOCK (INSERT, de quy block long block): dung pc:nestmake (PC_Xuong) tao ban sao tam
;; (LINE / LWPOLYLINE, toa do ban ve, xdata PC_NEST) tren dung layer do -> ssget "X" thay duoc nhu doi tuong thuong.
;; *rb:la* tam doi thanh tung layer de pc:nestscan lay ca LINE (mac dinh chi lay LINE khi trung *rb:la*).
;; Ban sao tam duoc xoa o cuoi xsec:run (pc:nestclean). *xsec:nn* = so ban sao da tao (cong don trong 1 lan quet).
(defun xsec:nestcount (lays / ss)
  (if (setq ss (ssget "X" (list '(-3 ("PC_NEST")) (cons 8 (kb:lfilter lays)))))
    (sslength ss)
    0)
)
(defun xsec:nest (lays w / la0 l n0 r dbgs)
  (if (and w lays (boundp 'pc:nestmake))
    (progn
      (setq la0 *rb:la* n0 (xsec:nestcount lays) dbgs nil)
      (foreach l lays
        (setq *rb:la* l)
        (pc:nesttouch)
        (setq r (vl-catch-all-apply 'pc:nestmake (list l w)))
        (if (vl-catch-all-error-p r)
          (princ (strcat "\n[PCXSEC] (chan doan) LOI khi quet layer " l ": " (vl-catch-all-error-message r))))
        (if *xsh:dbgon* (setq dbgs (cons (strcat l "=" (itoa (xsec:nestcount (list l)))) dbgs))))
      (if *xsh:dbgon*
        (princ (strcat "\n[PCXSEC] (chan doan) ban sao tam trong block theo layer: "
                       (apply 'strcat (mapcar '(lambda (x) (strcat x "   ")) (reverse dbgs))))))
      (setq *rb:la* la0)
      (setq *xsec:nn* (+ (if *xsec:nn* *xsec:nn* 0) (max 0 (- (xsec:nestcount lays) n0))))))
  T
)

;; ename LINE / LWPOLYLINE / POLYLINE tren cac layer lays (loc ssget; khong ra thi so ten layer - tranh loi ma hoa)
;; Co them ban sao tam cua doi tuong nam trong block (xsec:nest) - vung quet lay tu *xsec:cw*
(defun xsec:layents (lays / ss ss0 c i en typ res up)
  (setq up (mapcar 'strcase lays) *xsec:oth* nil *xsec:tot* 0)
  (xsec:nest lays *xsec:cw*)
  (setq ss (ssget "X" (list (cons 8 (kb:lfilter lays)) (cons 410 (getvar "CTAB")))))
  (if (null ss)
    (if (setq ss0 (ssget "X" (list (cons 410 (getvar "CTAB")))))
      (progn
        (setq c (ssadd) i 0)
        (repeat (sslength ss0)
          (setq en (ssname ss0 i) i (1+ i))
          (if (member (strcase (cdr (assoc 8 (entget en)))) up) (ssadd en c)))
        (if (> (sslength c) 0) (setq ss c)))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i)
              typ (cdr (assoc 0 (entget en)))
              *xsec:tot* (1+ *xsec:tot*))
        (if (member typ '("LINE" "LWPOLYLINE" "POLYLINE"))
          (setq res (cons en res))
          (if (not (member typ *xsec:oth*)) (setq *xsec:oth* (cons typ *xsec:oth*)))))))
  (reverse res)
)

;; (pts segs) cua 1 entity, pts 2D WCS; seg = (a b ename); nil neu khong lay duoc hinh hoc
(defun xsec:enseg (en / ed typ pts cl out a b)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (if (= typ "LINE")
    (setq pts (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))) cl nil)
    (progn
      (setq pts (vl-catch-all-apply 'rb:wpts (list en)))
      (if (vl-catch-all-error-p pts) (setq pts nil))
      (setq cl (and (assoc 70 ed) (= 1 (logand 1 (cdr (assoc 70 ed))))))))
  (if (and pts (>= (length pts) 2))
    (progn
      (setq pts (mapcar '(lambda (p) (list (car p) (cadr p))) pts)
            a (car pts))
      (foreach b (cdr pts)
        (if (> (distance a b) 1e-9) (setq out (cons (list a b en) out)))
        (setq a b))
      (if (and cl (> (length pts) 2) (> (distance a (car pts)) 1e-9))
        (setq out (cons (list a (car pts) en) out)))
      (if out (list pts (reverse out))))))

;; mode "c": tam hop bao nam trong vung (tuong) | "o": hop bao giao vung (dinh mai)
(defun xsec:inwin (pts mode w / x0 x1 y0 y1)
  (setq x0 (apply 'min (mapcar 'car pts)) x1 (apply 'max (mapcar 'car pts))
        y0 (apply 'min (mapcar 'cadr pts)) y1 (apply 'max (mapcar 'cadr pts)))
  (if (= mode "c")
    (and (<= (nth 0 w) (/ (+ x0 x1) 2.0) (nth 2 w)) (<= (nth 1 w) (/ (+ y0 y1) 2.0) (nth 3 w)))
    (and (<= x0 (nth 2 w)) (>= x1 (nth 0 w)) (<= y0 (nth 3 w)) (>= y1 (nth 1 w))))
)

;; Tat ca doan (a b ename) cua cac entity tren layer lays nam trong vung w. Entity loi bo qua (dem *xsec:nbad*)
;; [CHAN DOAN] *xsec:dbg* = T: thong ke theo layer so entity dung / bi loai (do dai 0 hoac loi) / ngoai vung
(setq *xsec:dbg* nil *xsec:dst* nil)
;; Bat/tat dong chan doan [(chan doan)] cua PCXSECSPK: (setq *xsh:dbgon* T) de bat, nil de tat (mac dinh tat)
(if (not (boundp '*xsh:dbgon*)) (setq *xsh:dbgon* nil))
(defun xsec:dbgcnt (k idx / s)       ; tang bo dem idx (1 dung, 2 loai, 3 ngoai vung) cua layer k, tra ve gia tri moi
  (setq s (assoc k *xsec:dst*))
  (if (null s) (setq s (list k 0 0 0)))
  (setq s (list (car s) (+ (nth 1 s) (if (= idx 1) 1 0)) (+ (nth 2 s) (if (= idx 2) 1 0)) (+ (nth 3 s) (if (= idx 3) 1 0))))
  (setq *xsec:dst* (cons s (vl-remove (assoc k *xsec:dst*) *xsec:dst*)))
  (nth idx s)
)
(defun xsec:collect (lays mode w / en r segs k ed)
  (setq segs nil *xsec:nbad* 0 *xsec:cw* w)
  (if *xsec:dbg* (setq *xsec:dst* nil))
  (foreach en (xsec:layents lays)
    (setq r (vl-catch-all-apply 'xsec:enseg (list en)))
    (if *xsec:dbg* (setq ed (entget en) k (cdr (assoc 8 ed))))
    (cond
      ((or (vl-catch-all-error-p r) (null r))
       (setq *xsec:nbad* (1+ *xsec:nbad*))
       (if (and *xsec:dbg* (= 1 (xsec:dbgcnt k 2)))
         (princ (strcat "\n[PCXSEC] (chan doan) bo qua 1 doan tren layer " k " (do dai 0 tren mat bang hoac loi doc): loai "
                        (cdr (assoc 0 ed)) ", diem 10 = " (vl-prin1-to-string (cdr (assoc 10 ed)))
                        (if (assoc 11 ed) (strcat ", diem 11 = " (vl-prin1-to-string (cdr (assoc 11 ed)))) "")))))
      ((xsec:inwin (car r) mode w) (setq segs (append (cadr r) segs)) (if *xsec:dbg* (xsec:dbgcnt k 1)))
      (T
       (if *xsec:dbg*
         (progn
           (xsec:dbgcnt k 3)
           (if (assoc -3 (entget en '("PC_NEST")))       ; chi in ban sao tam lay tu block (toi da 3 / layer)
             (if (<= (xsec:dbgcnt (strcat k " #ban sao") 3) 3)
               (princ (strcat "\n[PCXSEC] (chan doan) BAN SAO TAM tren layer " k " nam NGOAI vung quet: hop bao = "
                              (vl-prin1-to-string (list (apply 'min (mapcar 'car (car r))) (apply 'min (mapcar 'cadr (car r)))
                                                        (apply 'max (mapcar 'car (car r))) (apply 'max (mapcar 'cadr (car r)))))
                              "  vung quet = " (vl-prin1-to-string w))))))))))
  (if *xsec:dbg*
    (princ (strcat "\n[PCXSEC] (chan doan) doc ong theo layer (dung / loai do dai 0 / ngoai vung): "
                   (apply 'strcat (mapcar '(lambda (x) (strcat (car x) "=" (itoa (nth 1 x)) "/" (itoa (nth 2 x)) "/" (itoa (nth 3 x)) "   "))
                                          (reverse *xsec:dst*))))))
  segs
)

;; ---------------- nhom doan thang hang (duong dinh mai) ----------------
(defun xsec:colin (s1 s2 tol / a d)
  (setq a (car s1) d (xsec:uv (xsec:sub (cadr s1) a)))
  (and d
       (< (abs (xsec:cr d (xsec:uv (xsec:sub (cadr s2) (car s2))))) 1e-4)
       (< (abs (xsec:cr d (xsec:sub (car s2) a))) tol)
       (< (abs (xsec:cr d (xsec:sub (cadr s2) a))) tol))
)

(defun xsec:groups (segs tol / out hit s)
  (foreach s segs
    (setq hit nil)
    (setq out (mapcar '(lambda (g) (if (and (not hit) (xsec:colin (car g) s tol)) (progn (setq hit T) (cons s g)) g)) out))
    (if (not hit) (setq out (append out (list (list s))))))
  out
)

;; (trung-diem huong) cua nhom: trung diem khoang bao cua cac dau mut chieu len huong nhom
(defun xsec:gmid (g / a d tmin tmax s p tp)
  (setq a (car (car g)) d (xsec:uv (xsec:sub (cadr (car g)) a)) tmin 1e99 tmax -1e99)
  (foreach s g
    (foreach p (list (car s) (cadr s))
      (setq tp (xsec:dt d (xsec:sub p a)))
      (if (< tp tmin) (setq tmin tp))
      (if (> tp tmax) (setq tmax tp))))
  (setq tp (/ (+ tmin tmax) 2.0))
  (list (list (+ (car a) (* tp (car d))) (+ (cadr a) (* tp (cadr d)))) d)
)

;; ---------------- giao phuong cat (diem m, huong don vi u) voi cac doan ----------------
;; (danh-sach-t-tang-dan-da-gop  co-doan-trung-phuong-cat)   t = khoang cach co dau doc huong u tu m
(defun xsec:cuts (segs m u eps tolp / ts out degen sg a b sa sb tt k)
  (setq ts nil degen nil)
  (foreach sg segs
    (setq a (xsec:sub (car sg) m) b (xsec:sub (cadr sg) m)
          sa (xsec:cr u a) sb (xsec:cr u b))
    (cond
      ((and (< (abs sa) eps) (< (abs sb) eps)) (setq degen T))
      ((or (and (> sa eps) (> sb eps)) (and (< sa (- eps)) (< sb (- eps)))) nil)
      (T
       (setq tt (cond ((< (abs sa) eps) (xsec:dt u a))
                      ((< (abs sb) eps) (xsec:dt u b))
                      (T (setq k (/ sa (- sa sb)))
                         (xsec:dt u (list (+ (car a) (* k (- (car b) (car a))))
                                          (+ (cadr a) (* k (- (cadr b) (cadr a)))))))))
       (setq ts (cons tt ts)))))
  (setq ts (vl-sort ts '<) out nil)
  (foreach tt ts
    (if (or (null out) (> (- tt (car out)) tolp)) (setq out (cons tt out))))
  (list (reverse out) degen)
)

;; Cac gia tri t nam HAN TRONG giua 2 chan tuong ts = (t1 t2)
(defun xsec:inside (lst ts / tp)
  (setq tp (xsec:tolp))
  (vl-remove-if-not '(lambda (x) (and (> x (+ (car ts) tp)) (< x (- (cadr ts) tp)))) lst)
)

;; Dung 2 chan tuong tren duong cat (m u): (t1 t2) hoac nil (da in ly do)
(defun xsec:wallcuts (wsegs m u / r ts tp neg pos how)
  (setq r (xsec:cuts wsegs m u 1e-6 (xsec:tolp)) ts (car r))
  (cond
    ((cadr r)
     (princ "\n[PCXSEC] Duong cat trung voi 1 canh tuong - khong xac dinh duoc chan tuong.") nil)
    ((< (length ts) 2)
     (princ (strcat "\n[PCXSEC] Duong cat chi cat layer TUONG BAO tai " (itoa (length ts))
                    " diem (can dung 2 chan tuong).")) nil)
    ;; [MOI] 2 MAI GHEP chung vach giua (cat dung 3 chan tuong, 2 mai deu rong): chi cho PCXSECSPK (*xsp:dualok*).
    ;; bay 1 = (t1 t2) mai trai; bay 2 = (t2 t3) mai phai (*xsp:bay* = 2). *xsp:need2* bao xsp:run ve tiep mai 2.
    ((and *xsp:dualok* (= (length ts) 3)
          (> (min (- (cadr ts) (car ts)) (- (caddr ts) (cadr ts))) (* 0.2 (- (caddr ts) (car ts)))))
     (setq *xsp:need2* T)
     (if (eq *xsp:bay* 2) (list (cadr ts) (caddr ts)) (list (car ts) (cadr ts))))
    ((> (length ts) 2)
     ;; [FIX] cat >2 diem (2 mai ghep chung vach giua / tuong 2 lop): neu biet diem trong mai (*xsec:encl*, t=0 tai dinh mai)
     ;; lay 2 chan tuong GAN NHAT 2 ben diem do (= mai dang xet); khong thi lay 2 chan ngoai cung. Bao vi tri de kiem tra.
     (setq tp (xsec:tolp)
           neg (vl-remove-if-not '(lambda (x) (< x (- tp))) ts)
           pos (vl-remove-if-not '(lambda (x) (> x tp)) ts))
     (if (and *xsec:encl* neg pos)
       (setq ts (list (last neg) (car pos)) how "gan dinh mai nhat (1 mai)")
       (setq ts (list (car ts) (last ts)) how "ngoai cung"))
     (princ (strcat "\n[PCXSEC] Duong cat cat layer TUONG BAO tai nhieu diem -> lay 2 chan tuong " how ": "
                    (rtos (car ts) 2 0) " va " (rtos (cadr ts) 2 0)
                    " (t tinh tu diem dinh mai doc phuong cat). Mat bang 2 mai: chay lai cho tung mai (chon duong dinh mai khac)."))
     ts)
    (T ts))
)

;; ---------------- hoi nguoi dung ----------------
;; Chon 1 duong dinh mai (entsel); "Hai" = chi phuong cat bang 2 diem (neu two). Tra ve ("G" nhom) | ("2") | nil
(defun xsec:askridge (asegs two / r en ss best bd d done res p s)
  (setq done nil res nil)
  (while (not done)
    (if two (initget "Hai"))
    (setq r (rb:entsel (strcat "\nChon 1 duong dinh mai can dung (layer DINH MAI)"
                               (if two ", hoac [Hai diem chi phuong cat]" "") " <huy>: ")))
    (cond
      ((null r) (setq done T))
      ((= (type r) 'STR) (setq done T res (list "2")))
      ((listp r)
       (setq en (car r)
             p (trans (cadr r) 1 0)
             ss (vl-remove-if-not '(lambda (s) (equal (caddr s) en)) asegs))
       ;; chon vao BLOCK (INSERT): duong dinh mai nam trong block -> lay doan dinh mai gan diem chon nhat (<= ~12 pixel)
       (if (and (null ss) (= (cdr (assoc 0 (entget en))) "INSERT"))
         (progn
           (setq bd 1e99)
           (foreach s asegs
             (setq d (rb:dseg p (car s) (cadr s)))
             (if (< d bd) (setq bd d)))
           (if (<= bd (* 12.0 (/ (getvar "VIEWSIZE") (cadr (getvar "SCREENSIZE")))))
             (setq ss asegs))))
       (if (null ss)
         (princ "\nDoi tuong do khong nam tren layer DINH MAI trong vung quet - chon lai.")
         (progn
           (setq bd 1e99)
           (foreach s ss
             (setq d (rb:dseg p (car s) (cadr s)))
             (if (< d bd) (setq bd d best s)))
           (setq res (list "G" (vl-remove-if-not '(lambda (s) (xsec:colin best s (xsec:tolg))) asegs))
                 done T))))))
  res
)

;; Chi phuong cat bang 2 diem: (diem huong-don-vi) hoac nil. Huong p1 -> p2 = chieu TRAI -> PHAI cua mat cat
(defun xsec:twopt ( / p1 p2 u)
  (setq p1 (xsec:try 'getpoint (list "\nChi phuong cat - diem 1 (chan TRAI cua mat cat): ")))
  (if (and p1 (listp p1))
    (progn
      (setq p2 (xsec:try 'getpoint (list p1 "\nDiem 2 (phia PHAI cua mat cat): ")))
      (if (and p2 (listp p2))
        (progn
          (setq p1 (trans p1 1 0) p2 (trans p2 1 0)
                p1 (list (car p1) (cadr p1)) p2 (list (car p2) (cadr p2))
                u (xsec:uv (xsec:sub p2 p1)))
          (if u (list p1 u) (progn (princ "\n[PCXSEC] 2 diem trung nhau.") nil))))))
)

;; ---------------- xac dinh hinh hoc: (t1 t2 tp) hoac nil ----------------
;; Tu dong: phuong cat vuong goc duong dinh mai, qua trung diem duong dinh mai
(defun xsec:auto (g wsegs / gm m r u ts)
  (setq gm (xsec:gmid g) m (car gm) r (cadr gm)
        u (xsec:orient (list (- (cadr r)) (car r)))
        ts (progn (setq *xsec:encl* T)
                  (setq *xsec:tmp* (xsec:wallcuts wsegs m u))
                  (setq *xsec:encl* nil)
                  *xsec:tmp*))
  (cond
    ((null ts) nil)
    ((not (and (< (car ts) (- (xsec:tolp))) (> (cadr ts) (xsec:tolp))))
     (princ "\n[PCXSEC] Trung diem duong dinh mai khong nam giua 2 chan tuong.") nil)
    (T (list (car ts) (cadr ts) 0.0 m u)))
)

;; Thu cong: 2 diem chi phuong cat; dinh = giao cua duong dinh mai voi phuong cat nam giua 2 chan tuong
(defun xsec:manual (wsegs asegs / cu m u ts cs sel)
  (setq cu (xsec:twopt))
  (cond
    ((null cu) (princ "\n[PCXSEC] Chua chi duoc phuong cat - da huy.") nil)
    (T
     (setq m (car cu) u (cadr cu) ts (xsec:wallcuts wsegs m u))
     (if ts
       (progn
         (setq cs (xsec:inside (car (xsec:cuts asegs m u 1e-6 (xsec:tolp))) ts))
         (cond
           ((= (length cs) 1) (list (car ts) (cadr ts) (car cs) m u))
           ((null cs)
            (princ "\n[PCXSEC] Duong cat khong cat duong dinh mai nao nam giua 2 chan tuong.") nil)
           (T
            (princ (strcat "\n[PCXSEC] Duong cat cat " (itoa (length cs)) " duong dinh mai khac nhau - phai chon 1 duong."))
            (setq sel (xsec:askridge asegs nil))
            (if (and sel (= (car sel) "G"))
              (progn
                (setq cs (xsec:inside (car (xsec:cuts (cadr sel) m u 1e-6 (xsec:tolp))) ts))
                (if (= (length cs) 1)
                  (list (car ts) (cadr ts) (car cs) m u)
                  (progn (princ "\n[PCXSEC] Duong dinh mai da chon khong cat phuong cat giua 2 chan tuong.") nil)))
              (progn (princ "\n[PCXSEC] Chua chon duong dinh mai - da huy.") nil)))))))
  )
)

;; (t1 t2 tp) -> (B xp) sau khi kiem tra 0 < xp < B
(defun xsec:fin (r / wd xp)
  (if r
    (progn
      (setq wd (- (cadr r) (car r)) xp (- (caddr r) (car r)))
      (cond
        ((<= wd (xsec:tolp)) (princ "\n[PCXSEC] Be rong giua 2 chan tuong bang 0.") nil)
        ((not (and (> xp (xsec:tolp)) (< xp (- wd (xsec:tolp)))))
         (princ "\n[PCXSEC] Dinh mai nam ngoai be rong 2 chan tuong (khong thoa 0 < vi tri dinh < B) - chon lai duong dinh mai / vung quet.") nil)
        (T (list wd xp (car r) (nth 3 r) (nth 4 r))))))   ; (B xp t1 m u): them t1, diem m, huong u cua phuong cat cho PCXSECSPK
)

(defun xsec:nodata (what lays)
  (princ (strcat "\n[PCXSEC] Khong thay hinh hoc layer " what " (" (car lays) ") trong vung quet"
                 " (tong tren layer: " (itoa *xsec:tot*) " doi tuong"
                 (if *xsec:oth*
                   (strcat "; loai khong ho tro: " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) *xsec:oth*)))
                   "")
                 (if (> *xsec:nbad* 0) (strcat "; " (itoa *xsec:nbad*) " doi tuong loi bi bo qua") "")
                 "). Quet lai vung chon sao cho bao tron cong trinh (LINE / POLYLINE)."))
  nil
)

;; ---------------- [MOI] tu nhan dien duong dinh mai khi layer DINH MAI co NHIEU duong khac nhau ----------------
;; (tmin tmax) cua nhom doan thang g, do doc huong nhom, goc tai dau doan thu nhat
(defun xsec:glen (g / a d tmin tmax s p tp)
  (setq a (car (car g)) d (xsec:uv (xsec:sub (cadr (car g)) a)) tmin 1e99 tmax -1e99)
  (foreach s g
    (foreach p (list (car s) (cadr s))
      (setq tp (xsec:dt d (xsec:sub p a)))
      (if (< tp tmin) (setq tmin tp))
      (if (> tp tmax) (setq tmax tp))))
  (list tmin tmax)
)

;; Khong hoi nguoi dung. Quy tac (theo thu tu), tra ("G" nhom) hoac nil (nil -> hoi nhu cu):
;;  1) TAT CA cac duong song song nhau (vd noc gio: 2 mep noc gio + duong giua...) va khoang cach giua duong ngoai cung
;;     nho (<= 40% be rong 2 chan tuong) -> lay duong GIUA (trung binh 2 duong ngoai cung) lam dinh mai.
;;  2) Cac duong khong song song: lay duong DAI NHAT neu dai gap >= 2 lan duong dai thu nhi.
(defun xsec:autoridge (grps wsegs / gms d0 m0 n ss smin smax tmin tmax s p tp cc g1 r par ln srt g)
  (setq gms (mapcar 'xsec:gmid grps)
        m0 (car (car gms)) d0 (cadr (car gms))
        n (list (- (cadr d0)) (car d0))
        par T)
  (foreach g gms
    (if (> (abs (xsec:cr d0 (cadr g))) 1e-3) (setq par nil)))
  (cond
    (par
     (setq ss (mapcar '(lambda (g) (xsec:dt n (xsec:sub (car g) m0))) gms)
           smin (apply 'min ss) smax (apply 'max ss)
           cc (/ (+ smin smax) 2.0)
           tmin 1e99 tmax -1e99)
     (foreach g grps
       (foreach s g
         (foreach p (list (car s) (cadr s))
           (setq tp (xsec:dt d0 (xsec:sub p m0)))
           (if (< tp tmin) (setq tmin tp))
           (if (> tp tmax) (setq tmax tp)))))
     (setq g1 (list (list (list (+ (car m0) (* cc (car n)) (* tmin (car d0)))
                                (+ (cadr m0) (* cc (cadr n)) (* tmin (cadr d0))))
                          (list (+ (car m0) (* cc (car n)) (* tmax (car d0)))
                                (+ (cadr m0) (* cc (cadr n)) (* tmax (cadr d0))))
                          nil))
           r (xsec:auto g1 wsegs))
     (cond
       ((null r) nil)
       ((> (- smax smin) (* 0.4 (- (cadr r) (car r))))
        (princ (strcat "\n[PCXSEC] Cac duong DINH MAI song song nhung cach nhau " (rtos (- smax smin) 2 1)
                       " (> 40% be rong mat cat) - khong tu chon duoc."))
        nil)
       (T
        (princ (strcat "\n[PCXSEC] Layer DINH MAI co " (itoa (length grps)) " duong song song (cach nhau toi da "
                       (rtos (- smax smin) 2 1) " " *rb:un* ") -> tu lay duong GIUA lam dinh mai."))
        (list "G" g1))))
    (T
     (setq ln (mapcar '(lambda (g / e) (setq e (xsec:glen g)) (- (cadr e) (car e))) grps)
           srt (vl-sort ln '>))
     (if (>= (car srt) (* 2.0 (cadr srt)))
       (progn
         (princ (strcat "\n[PCXSEC] Layer DINH MAI co " (itoa (length grps))
                        " duong khong song song -> tu lay duong DAI NHAT (dai " (rtos (car srt) 2 1) " " *rb:un*
                        ", gap >= 2 lan duong dai nhi) lam dinh mai."))
         (list "G" (nth (vl-position (car srt) ln) grps))))))
)

(defun xsec:geom (w lwl lal / wsegs asegs grps sel r)
  (setq *xsec:nn* 0)
  (setq wsegs (xsec:collect lwl "c" w))
  (cond
    ((null wsegs) (xsec:nodata "TUONG BAO" lwl))
    ((null (setq asegs (xsec:collect lal "o" w))) (xsec:nodata "DINH MAI" lal))
    (T
     (if (> *xsec:nn* 0)
       (princ (strcat "\n[PCXSEC] Nhan dien " (itoa *xsec:nn*) " doi tuong layer TUONG BAO / DINH MAI nam trong block (da quy doi ve toa do ban ve).")))
     (setq grps (xsec:groups asegs (xsec:tolg)))
     (if (= (length grps) 1)
       (setq sel (list "G" (car grps)))
       (progn
         (setq sel (xsec:autoridge grps wsegs))          ; [MOI] tu nhan dien, khong hoi
         (if (null sel)
           (progn
             (princ (strcat "\n[PCXSEC] Layer DINH MAI co " (itoa (length grps))
                            " duong thang khac nhau trong vung quet - khong tu chon duoc."))
             (setq sel (xsec:askridge asegs T))))))
     (cond
       ((null sel) (princ "\n[PCXSEC] Chua co duong dinh mai / phuong cat - da huy, khong ve gi.") nil)
       ((= (car sel) "G")
        (setq r (xsec:auto (cadr sel) wsegs))
        (if (null r)
          (progn
            (princ "\n[PCXSEC] Khong dung duoc phuong cat tu dong - hay chi phuong cat bang 2 diem.")
            (setq r (xsec:manual wsegs asegs))))
        (xsec:fin r))
       (T (xsec:fin (xsec:manual wsegs asegs))))))
)

;; ---------------- ve ----------------
(defun xsec:mkline (a b lay / r)
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "LINE") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER") '(370 . -1)
                        (cons 10 a) (cons 11 b)))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)

;; ---------------- [MOI] ONG MAT CAT = POLYLINE KHEP KIN + WIPEOUT ----------------
;; Cac doan ong ve bang 2 duong song song (ong nhanh, cum te / co, ong dung) duoc gom lai o cuoi moi lan ve:
;; moi cap -> 1 polyline KHEP KIN (cung layer) + 1 WIPEOUT nam DUOI polyline (che nen phia sau ong).
;; Doan khong ghep duoc cap (vd 1 net don) giu nguyen la LINE.
(setq *xsh:pl* nil)
(defun xsh:pladd (e)
  (if e (setq *xsh:pl* (cons e *xsh:pl*)))
  e
)

;; (e lay p1w p2w p1l p2l xdata) | nil neu khong con la LINE song
(defun xsh:pgeom (e / r)
  (if (and e (not (vl-catch-all-error-p (vl-catch-all-apply 'vlax-erased-p (list (vlax-ename->vla-object e)))))
           (not (vlax-erased-p (vlax-ename->vla-object e))))
    (progn
      (setq r (vl-catch-all-apply 'entget (list e '("PCXSR"))))
      (if (and r (not (vl-catch-all-error-p r)) (= (cdr (assoc 0 r)) "LINE"))
        (list e (cdr (assoc 8 r))
              (cdr (assoc 10 r)) (cdr (assoc 11 r))
              (trans (cdr (assoc 10 r)) 0 1) (trans (cdr (assoc 11 r)) 0 1)
              (assoc -3 r)))))
)

;; 2 LINE song song, cach nhau smin..smax, chong len nhau >= 1/2 -> (khoang-cach . 4 dinh WCS theo chu vi) | nil
(defun xsh:ppair (a b smin smax / p1 p2 q1 q2 w1 w2 v1 v2 dx dy l ux uy lb nx ny s1 s2 s t1 t2 lo hi)
  (if (equal (cadr a) (cadr b))
    (progn
      (setq p1 (nth 4 a) p2 (nth 5 a) q1 (nth 4 b) q2 (nth 5 b) w1 (nth 2 a) w2 (nth 3 a) v1 (nth 2 b) v2 (nth 3 b)
            dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1)) l (sqrt (+ (* dx dx) (* dy dy)))
            lb (sqrt (+ (expt (- (car q2) (car q1)) 2) (expt (- (cadr q2) (cadr q1)) 2))))
      (if (and (> l 1e-9) (> lb 1e-9))
        (progn
          (setq ux (/ dx l) uy (/ dy l) nx (- uy) ny ux
                s1 (+ (* nx (- (car q1) (car p1))) (* ny (- (cadr q1) (cadr p1))))
                s2 (+ (* nx (- (car q2) (car p1))) (* ny (- (cadr q2) (cadr p1)))))
          (if (and (< (abs (- s1 s2)) (* 1e-3 (max l lb)))
                   (> (* s1 s2) 0.0))
            (progn
              (setq s (abs (/ (+ s1 s2) 2.0))
                    t1 (+ (* ux (- (car q1) (car p1))) (* uy (- (cadr q1) (cadr p1))))
                    t2 (+ (* ux (- (car q2) (car p1))) (* uy (- (cadr q2) (cadr p1))))
                    lo (max 0.0 (min t1 t2)) hi (min l (max t1 t2)))
              (if (and (>= s smin) (<= s smax) (>= (- hi lo) (* 0.5 (min l lb))))
                (progn
                  (if (< (- t2 t1) 0.0) (setq v1 (nth 3 b) v2 (nth 2 b)))   ; cung chieu voi a
                  (cons s (list w1 w2 v2 v1))))))))))
)

;; WIPEOUT bao polygon pts (WCS, dong, 4+ dinh) - tao bang entmakex (khong dung lenh WIPEOUT, nen khong phu thuoc UCS / lenh dang chay).
;; Khung anh 1x1 pixel: goc 10 = goc duoi-trai hop bao (theo truc UCS), 11 / 12 = chieu rong / cao, dinh bien chuan hoa -0.5..0.5 (Y dao chieu: y = 0.5 - ty). Tra ename | nil
(defun xsh:pwipe (lay pts nz / lp xs ys x0 x1 y0 y1 w h o uu vv vs r)
  (setq lp (mapcar '(lambda (p) (trans p 0 1)) pts)
        xs (mapcar 'car lp) ys (mapcar 'cadr lp)
        x0 (apply 'min xs) x1 (apply 'max xs) y0 (apply 'min ys) y1 (apply 'max ys)
        w (max (- x1 x0) 1e-6) h (max (- y1 y0) 1e-6)
        o (trans (list x0 y0 (caddr (car lp))) 1 0)
        uu (trans (list w 0.0 0.0) 1 0 T) vv (trans (list 0.0 h 0.0) 1 0 T)
        vs (mapcar '(lambda (p) (list 14 (- (/ (- (car p) x0) w) 0.5) (- 0.5 (/ (- (cadr p) y0) h)) 0.0))   ; truc Y cua khung anh di XUONG -> dao chieu
                   (append lp (list (car lp)))))
  (setq r (vl-catch-all-apply 'entmakex
            (list (append (list '(0 . "WIPEOUT") '(100 . "AcDbEntity") (cons 8 lay) '(62 . 256) '(100 . "AcDbWipeout") '(90 . 0)
                                (cons 10 o) (cons 11 uu) (cons 12 vv) (list 13 1.0 1.0 0.0)
                                '(70 . 7) '(280 . 1) '(281 . 50) '(282 . 50) '(283 . 0) '(71 . 2) (cons 91 (length vs)))
                          vs))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)

(defun xsh:pipefin ( / items n i j a b best bj s used pairs nz smin smax cnt nw p w lay pts ocs xd pl)
  (setq items nil)
  (foreach e (reverse *xsh:pl*)
    (if (setq a (xsh:pgeom e)) (setq items (cons a items))))
  (setq items (reverse items) *xsh:pl* nil n (length items)
        smin (xsp:mm2du 15.0) smax (xsp:mm2du 260.0)
        nz (trans '(0.0 0.0 1.0) 1 0 T) used nil pairs nil cnt 0 nw 0 i 0)
  (while (< i n)
    (if (not (member i used))
      (progn
        (setq a (nth i items) best nil bj nil j (1+ i))
        (while (< j n)
          (if (not (member j used))
            (if (setq s (xsh:ppair a (nth j items) smin smax))
              (if (or (null best) (< (car s) (car best))) (setq best s bj j))))
          (setq j (1+ j)))
        (if best
          (setq used (cons i (cons bj used))
                pairs (cons (list a (nth bj items) (cdr best)) pairs)))))
    (setq i (1+ i)))
  (foreach pr (reverse pairs)
    (setq a (car pr) b (cadr pr) pts (caddr pr) lay (cadr a)
          xd (if (nth 6 a) (nth 6 a) (nth 6 b))
          ocs (mapcar '(lambda (p) (trans p 0 nz)) pts))
    ;; 1) WIPEOUT truoc (nam duoi)  2) polyline khep kin sau (nam tren)
    (setq w (xsh:pwipe lay pts nz))
    (if (and w xd)
      (vl-catch-all-apply 'entmod (list (append (entget w) (list xd)))))
    (setq pl (vl-catch-all-apply 'entmakex
          (list (append
                  (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER") '(370 . -1)
                        '(100 . "AcDbPolyline") (cons 90 (length ocs)) '(70 . 1) (cons 38 (caddr (car ocs))))
                  (mapcar '(lambda (p) (list 10 (car p) (cadr p))) ocs)
                  (list (cons 210 nz))
                  (if xd (list xd))))))
    (if (and pl (not (vl-catch-all-error-p pl)))
      (progn
        (vl-catch-all-apply 'entdel (list (car a)))
        (vl-catch-all-apply 'entdel (list (car b)))
        (setq cnt (1+ cnt))
        (if w (setq nw (1+ nw))))
      nil))
  (if (> cnt 0)
    (princ (strcat "\n[PCXSEC] Ong mat cat: " (itoa cnt) " doan ve dang polyline khep kin, " (itoa nw) " wipeout nam duoi.")))
  cnt
)

;; ---------------- [MOI] LAYER VE DOI TUONG MAT CAT (ong, dau phun, ty treo, ...) ----------------
;;   Registry XSecLay: chua dat -> mac dinh "DTP_BLOCK 2" ; "-" = kieu cu (moi doi tuong ve tren layer theo mat bang).
;;   Chi ap cho ONG CHINH, DAU PHUN, ONG NHANH, TY TREO, ong tron...; SAN / TUONG / MAI giu nguyen layer 0 / TUONG BAO / DINH MAI.
(setq *xsec:secw* nil)
(defun xsec:seclay ( / s)
  (setq s (rb:regr "XSecLay"))
  (cond ((or (null s) (= s "")) "DTP_BLOCK 2") ((= s "-") nil) (T s))
)
(defun xsec:secwarned (ln)
  (if (not (equal *xsec:secw* ln))
    (progn (setq *xsec:secw* ln)
           (princ (strcat "\n[PCXSEC] CANH BAO: khong thay layer \"" ln "\" trong ban ve - ong / dau phun / ty treo ve theo layer cu cua mat bang. Tao layer nay hoac chon layer khac."))))
)
;; layer thuc te de ve doi tuong mat cat: layer chon neu co trong ban ve, nguoc lai dflt (layer cu)
(defun xsec:flay (dflt / ln)
  (cond
    ((null (setq ln (xsec:seclay))) dflt)
    ((tblsearch "LAYER" ln) ln)
    (T (xsec:secwarned ln) dflt))
)
(defun xsec:fon ( / ln) (and (setq ln (xsec:seclay)) (tblsearch "LAYER" ln) T))

(defun xsec:u2w (pt x y)                     ; (x y) cuc bo (mat cat) -> WCS, theo truc UCS hien hanh
  (trans (list (+ (car pt) x) (+ (cadr pt) y) (caddr pt)) 1 0)
)

(defun xsec:draw (pt wd xp h1 h2 lwn lan / sp made ok e s)
  (setq sp (list (list 0.0 0.0 wd 0.0 "0")       ; san / cot 0 : layer 0
                 (list 0.0 0.0 0.0 h1 lwn)       ; tuong trai
                 (list wd 0.0 wd h1 lwn)         ; tuong phai
                 (list 0.0 h1 xp h2 lan)         ; mai trai
                 (list xp h2 wd h1 lan))         ; mai phai
        made nil ok T)
  (rb:ubegin) (setq *xsec:u* T)
  (foreach s sp
    (if ok
      (if (setq e (xsec:mkline (xsec:u2w pt (nth 0 s) (nth 1 s)) (xsec:u2w pt (nth 2 s) (nth 3 s)) (nth 4 s)))
        (setq made (cons e made))
        (setq ok nil))))
  (if (not ok)
    (foreach e made (vl-catch-all-apply 'entdel (list e))))   ; khong de lai mat cat thieu doan
  (rb:uend) (setq *xsec:u* nil)
  ok
)

(defun xsec:laywarn (ln / r)
  (if (setq r (tblsearch "LAYER" ln))
    (if (or (= 1 (logand 1 (cdr (assoc 70 r)))) (< (cdr (assoc 62 r)) 0))
      (princ (strcat "\n[PCXSEC] CANH BAO: layer " ln " dang TAT / DONG BANG - mat cat khong hien cho den khi bat layer."))))
)

(defun xsec:place (wd xp h1 h2 lwn lan / done pt r lt nflip)
  (setq done nil pt nil)
  (while (not done)
    (initget "Lat")
    (setq r (xsec:try 'getpoint (list "\nChon diem dat goc TRAI-DUOI cua mat cat [Lat trai/phai] <huy>: ")))
    (cond
      ((null r) (setq done T))
      ((= (type r) 'STR)
       (setq xp (- wd xp) nflip (not nflip))
       (princ (strcat "\nDa lat trai/phai: dinh cach chan trai " (rtos xp 2 2) ".")))
      ((listp r) (setq pt r done T))))
  (cond
    ((null pt) (princ "\n[PCXSEC] Da huy - khong ve gi.") nil)
    ((xsec:draw pt wd xp h1 h2 lwn lan)
     (princ (strcat "\n[PCXSEC] Da ve mat cat: B = " (rtos wd 2 1) ", dinh cach chan trai " (rtos xp 2 1)
                    ", cao den diem mai " (rtos h1 2 1) ", cao dinh " (rtos h2 2 1)
                    " (don vi ban ve: " *rb:un* "). " "San: layer 0; tuong: " lwn "; mai: " lan (if (xsec:fon) (strcat "; ong / dau phun / ty treo: " (xsec:seclay)) "") "."))
     (setq lt (cdr (assoc 6 (tblsearch "LAYER" lan))))
     (if (and lt (= (strcase lt) "CONTINUOUS"))
       (princ (strcat "\n[PCXSEC] Luu y: layer " lan " dang dung linetype Continuous nen mai ve net lien; "
                      "net dut / mau chi theo thiet lap layer (lenh khong doi thuoc tinh layer).")))
     (pcnen:call pt wd xp h1 h2 g nflip nil 'AUTO)     ; g: hinh hoc mat bang cua xsec:run0
     T)
    (T (princ "\n[PCXSEC] LOI khi tao doi tuong - da xoa cac doan vua ve, khong de lai mat cat thieu.") nil))
)

;; Phan tich + ve. w = vung quet WCS ; h1 h2 = don vi ban ve
(defun xsec:run0 (w h1 h2 / lwl lal lwn lan g)
  (setq lwl (if *rb:lw* (vl-remove "" (dr:split *rb:lw* "|")))
        lal (if *rb:la* (vl-remove "" (dr:split *rb:la* "|")))
        lwn (vl-some '(lambda (x) (if (tblsearch "LAYER" x) x)) lwl)
        lan (vl-some '(lambda (x) (if (tblsearch "LAYER" x) x)) lal))
  (cond
    ((or (null lwn) (null lan)) (princ "\n[PCXSEC] Layer TUONG BAO / DINH MAI khong con trong ban ve - hay khai bao lai.") nil)
    ((null w) (princ "\n[PCXSEC] Chua quet chon mat bang.") nil)
    (T
     (xsec:laywarn lwn) (xsec:laywarn lan)
     (if (setq g (xsec:geom w lwl lal))
       (progn
         (princ (strcat "\n[PCXSEC] Be rong giua 2 chan tuong B = " (rtos (car g) 2 1)
                        "; dinh cach chan trai " (rtos (cadr g) 2 1) " (don vi ban ve)."))
         (xsec:place (car g) (cadr g) h1 h2 lwn lan)))))
)

;; Bao boc: chay xsec:run0 roi LUON xoa ban sao tam (layer trong block), ke ca khi loi / huy
(defun xsec:run (w h1 h2 / r)
  (setq r (vl-catch-all-apply 'xsec:run0 (list w h1 h2)))
  (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
  (setq *xsec:cw* nil)
  (cond
    ((vl-catch-all-error-p r)
     (if *xsec:u* (progn (vl-catch-all-apply 'rb:uend nil) (setq *xsec:u* nil)))
     (if (not (wcmatch (strcase (vl-catch-all-error-message r)) "*BREAK*,*CANCEL*,*EXIT*"))
       (princ (strcat "\nLoi: " (vl-catch-all-error-message r))))
     nil)
    (T r))
)

;; ---------------- tham so mat cat ----------------
(defun xsec:defaults ()
  (if (null *rb:un*)   (setq *rb:un* "mm"))
  (if (null *xsec:h1*) (setq *xsec:h1* ""))
  (if (null *xsec:h2*) (setq *xsec:h2* ""))
  (if (null *xsec:iu*) (setq *xsec:iu* "m"))
)

;; Giao dien PCXSEC chuyen sang PC_All_UI.dll (PCLXSEC); giu lai xu ly mat cat trong Lisp.

(defun xsec:exec ( / f h1 h2)
  (if (rb:need "PCXSEC - Ve mat cat so bo"
               '(("Wall" "L" "Layer TUONG BAO") ("Apex" "L" "Layer DINH MAI")))
    (progn
      (kb:load)
      (setq f  (* (xsec:in2m *xsec:iu*) (xsec:fac))
            h1 (* f (rb:num *xsec:h1*))
            h2 (* f (rb:num *xsec:h2*)))
      (xsec:run *xsec:win* h1 h2)))
)

(defun c:PCXSEC ( / r)
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nPCXSEC chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (progn
      (setq r (vl-catch-all-apply '(lambda () (command "PCLXSEC"))))
      (if (vl-catch-all-error-p r)
        (princ "\nKhong mo duoc giao dien PCXSEC. Hay NETLOAD PC_All_UI.dll truoc."))))
  (princ)
)
;;; ============================================================
;;; PCXSECSPK - MAT CAT BO TRI ONG CHINH (nha xuong / kho)   (lenh PCXSECSPK, tien to xsp:)
;;;   CHI co trong PC_Xuong.lsp (nam trong snapshot XUONG; PC_CongCong khong co -> chuyen loai la ham ve nil).
;;;   Mo rong PCXSEC (tai dung xsec: phan tich tuong / dinh mai / phuong cat) them:
;;;     - ong chinh = block DONG MCONGCHINH tai giao diem tuyen ong (tat ca layer khai bao "Main") voi phuong cat
;;;     - [DOI] vi tri tam block = DINH MAI tai hoanh do ong tru KHOANG CACH khai bao (do theo PHUONG DUNG) = registry MainRoofD + MainRoofDU
;;;       (mm|cm|m, do PC_Shared khai bao; khoa cu MainElev - cao do tu san - khong con duoc doc)
;;;     - visibility state lay tu hau to DN o CUOI ten layer ong: DN100 | DN125 | DN150
;;;   Tam hinh hoc block = tam hop bao cua cac thuc the DANG HIEN theo visibility state (do bang
;;;   vla-getboundingbox o 1 ban chen thu, scale 1, goc 0, roi xoa) -> diem chen hieu chinh = tam dich - (tam so voi diem chen)
;;;   quay theo UCS. Ban chen that: scale 1 (ong ve dung kich thuoc thuc).
;;;   DAU PHUN: ve bang block MCDAUPHUN (xem module ben duoi: xsh:). [FIX] Mai ve bang 1 polyline lien nhip; MCDAUPHUN chen theo ti le ban ve.
;;;   Khong du lieu / khong hop le -> bao ro va khong ve phan do; khong thay bang gia tri mac dinh.
;;;   [MOI] Layer DINH MAI co nhieu duong (vd noc gio): tu nhan dien (xsec:autoridge), khong bat chon.
;;;   [MOI] Dim mat cat: lenh rieng PCXSECDIM (cuoi file nay), giong cach tach PCDIM khoi lenh ve.
;;; ============================================================
(setq *xsp:blk* "MCONGCHINH")
(setq *xsp:u* nil)
(setq *xsp:dnmiss* nil)
(setq *xsp:bcache* nil *xsp:binfo* nil *xsp:nflip* 0)   ; cache trang thai Flip / thong tin do / so block da doi Flip (xsp:draw)
(if (null *xsp:fname*) (setq *xsp:fname* ""))
(if (null *xsp:defdir*) (setq *xsp:defdir* -1))       ; phia doan xanh o trang thai Flip mac dinh khi khong nhan dien duoc theo mau (-1 trai / 1 phai)
; *xsp:segcol* (tuy chon) = so mau ACI cua doan xanh trong block, neu khac mau layer tuong bao        ; ten thong so Flip cua MCONGCHINH (de trong = tu tim *FLIP*,*LAT*,*MIRROR*)

;; hau to DN o CUOI ten layer: "DTP_ONG DN100" -> "DN100"; chi nhan DN100 / DN125 / DN150; khac -> nil
(defun xsp:dnof (lay / s i digs)
  (setq s (strcase (vl-string-trim " " lay)) i (strlen s) digs "")
  (while (and (> i 0) (<= 48 (ascii (substr s i 1)) 57))
    (setq digs (strcat (substr s i 1) digs) i (1- i)))
  (if (and (/= digs "") (>= i 2) (= (substr s (1- i) 2) "DN")
           (member digs '("100" "125" "150")))
    (strcat "DN" digs))
)

;; ---------------- dynamic block: visibility ----------------
(defun xsp:visprop (obj / lst p best cand)
  (setq lst (bm:props obj))
  (if (and (listp lst) lst)
    (progn
      (foreach p lst                       ; 1) thong so ghi duoc co ten chua VISIBILITY
        (if (and (null best) (equal (vla-get-readonly p) :vlax-false)
                 (wcmatch (strcase (vla-get-propertyname p)) "*VISIBILITY*"))
          (setq best p)))
      (if (null best)                      ; 2) thong so ghi duoc co gia tri cho phep dang DN###
        (foreach p lst
          (if (and (null best) (equal (vla-get-readonly p) :vlax-false)
                   (vl-some '(lambda (v) (and (= (type v) 'STR) (wcmatch (strcase v) "DN###"))) (ex:propallowed p)))
            (setq best p))))
      (if (null best)                      ; 3) thong so ghi duoc DUY NHAT co >= 2 gia tri chuoi cho phep
        (progn
          (setq cand nil)
          (foreach p lst
            (if (and (equal (vla-get-readonly p) :vlax-false)
                     (>= (length (vl-remove-if-not '(lambda (v) (= (type v) 'STR)) (ex:propallowed p))) 2))
              (setq cand (cons p cand))))
          (if (= (length cand) 1) (setq best (car cand)))))))
  best
)

(defun xsp:allowfor (p dn)       ; gia tri cho phep (dung chu hoa/thuong cua block) khop dn, nil neu khong co
  (vl-some '(lambda (v) (if (and (= (type v) 'STR) (= (strcase v) dn)) v)) (ex:propallowed p))
)

(defun xsp:allowtxt (p / s v)
  (setq s "")
  (foreach v (ex:propallowed p) (if (= (type v) 'STR) (setq s (strcat s v " "))))
  s
)

(defun xsp:vget (obj / p v)
  (if (setq p (xsp:visprop obj))
    (progn (setq v (ex:propval p)) (if (= (type v) 'STR) v)))
)

;; [DOI] MCONGCHINH nay co Visibility = SAT TUONG | TREO MAI (khong con DN100/125/150).
;; Khoa trang thai dn cho MCONGCHINH: "@WALL|DN100" / "@ROOF|DN150" ("@WALL" = SAT TUONG, "@ROOF" = TREO MAI; phan sau "|" la DN).
;; Ten state tieng Viet co dau KHONG viet vao ma nguon: tim trong cac gia tri cho phep cua block bang mau wcmatch.
;; DN: neu block co 1 thong so ghi duoc khac (khong phai Visibility) co gia tri cho phep = DNxxx thi dat; khong co -> giu nguyen (ghi *xsp:dnmiss*).
;; Khoa khong co "@" (vi du "DN100") = cach cu: dat thang visibility state ten do.
(defun xsp:allowkind (p kd / pat)
  (setq pat (if (= kd "@WALL") "S*T T*NG,s*t t*ng,S*t t*ng" "TREO*,treo*,Treo*"))
  (vl-some '(lambda (v) (if (and (= (type v) 'STR) (wcmatch v pat)) v)) (ex:propallowed p))
)
(defun xsp:setdn (obj dd / lst p v ok)
  (setq lst (bm:props obj))
  (if (listp lst)
    (foreach p lst
      (if (and (null ok) (equal (vla-get-readonly p) :vlax-false)
               (not (wcmatch (strcase (vla-get-propertyname p)) "*VISIBILITY*")))
        (foreach v (ex:propallowed p)
          (if (and (null ok) (= (type v) 'STR) (= (strcase v) dd))
            (progn
              (vl-catch-all-apply 'vla-put-value (list p (vlax-make-variant v vlax-vbString)))
              (vl-catch-all-apply 'vla-update (list obj))
              (setq ok T)))))))
  (if (null ok) (setq *xsp:dnmiss* T))
  ok
)
(defun xsp:setvis (obj dn / bar kd dd p val r)
  (setq bar (vl-string-search "|" dn))
  (if bar
    (setq kd (substr dn 1 bar) dd (substr dn (+ bar 2)))
    (setq kd dn dd nil))
  (cond
    ((null (setq p (xsp:visprop obj))) "block khong co thong so Visibility ghi duoc")
    ((null (setq val (if (= (substr kd 1 1) "@") (xsp:allowkind p kd) (xsp:allowfor p kd))))
     (strcat "visibility state '" kd "' khong co trong block (co: " (xsp:allowtxt p) ")"))
    (T
     (setq r (vl-catch-all-apply 'vla-put-value (list p (vlax-make-variant val vlax-vbString))))
     (if (vl-catch-all-error-p r)
       (strcat "khong dat duoc visibility: " (vl-catch-all-error-message r))
       (progn
         (vl-catch-all-apply 'vla-update (list obj))
         (if (= (strcase (cond ((xsp:vget obj)) (T ""))) (strcase val))
           (progn (if dd (xsp:setdn obj dd)) nil)
           (strcat "da dat visibility '" val "' nhung doc lai khong khop")))))
  )
)

;; chen 1 block MCONGCHINH (scale 1). pt = diem chen WCS, ux = truc X cua block (WCS), nz = phap tuyen (WCS)
(defun xsp:ins (pt ux nz lay) (xsp:insn *xsp:blk* pt ux nz lay))
(defun xsp:insn (bn pt ux nz lay) (xsp:insns bn pt ux nz lay 1.0))
;; [FIX] xsp:insns: nhu xsp:insn nhung co ti le sc (deu 3 truc). sc = 1.0 -> y het ban cu
(defun xsp:insns (bn pt ux nz lay sc / r v)
  (xlib:need bn)                                   ; ban ve chua co -> nap tu thu vien PC_ThuVien.dwg
  (setq v (trans ux 0 nz T))
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "INSERT") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER")
                        (cons 2 bn) (cons 10 (trans pt 0 nz))
                        (cons 41 sc) (cons 42 sc) (cons 43 sc)
                        (cons 50 (atan (cadr v) (car v)))
                        (cons 210 nz)))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)

;; Kiem tra block (toan cuc): nil = dung duoc, nguoc lai chuoi loi
(defun xsp:blkcheck () (xsp:blkchk *xsp:blk*))
(defun xsp:blkchk (bn / en obj lst err)
  (cond
    ((not (xlib:need bn)) (strcat "khong co block '" bn "' (" (xlib:why) ")"))
    ((null (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0")))
     (strcat "khong chen duoc block '" bn "'"))
    (T
     (setq obj (vlax-ename->vla-object en) lst (bm:props obj))
     (setq err
       (cond
         ((not (and (listp lst) lst)) (strcat "block '" bn "' KHONG phai dynamic block"))
         ((null (xsp:visprop obj))
          (strcat "block '" bn "' khong co thong so Visibility phu hop (thong so: " (bm:propnames obj) ")"))))
     (vl-catch-all-apply 'entdel (list en))
     err))
)

;; hop bao (WCS) cua 1 INSERT: (min max) hoac nil
(defun xsp:bbox (en / obj r mn mx)
  (setq obj (vlax-ename->vla-object en))
  (setq r (vl-catch-all-apply 'vla-getboundingbox (list obj 'mn 'mx)))
  (if (or (vl-catch-all-error-p r) (null mn) (null mx))
    nil
    (list (vlax-safearray->list mn) (vlax-safearray->list mx)))
)

;; Do TAM HINH HOC block ung voi visibility dn: chen thu (scale 1, goc 0, phap tuyen Z) tai goc toa do,
;; dat visibility, lay hop bao, xoa. Tra (off . nil) voi off = (cx cy cz) = tam - diem chen ; hoac (nil . loi)
(defun xsp:probe (dn) (xsp:probeb *xsp:blk* dn))
(defun xsp:probeb (bn dn / en obj err bb res)
  (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
  (if (null en)
    (cons nil "khong chen duoc block thu")
    (progn
      (setq obj (vlax-ename->vla-object en))
      (cond
        ((setq err (xsp:setvis obj dn)) (setq res (cons nil err)))
        ((null (setq bb (xsp:bbox en))) (setq res (cons nil "khong doc duoc hinh hoc (hop bao) cua block")))
        (T (setq res (cons (mapcar '(lambda (a b) (/ (+ a b) 2.0)) (car bb) (cadr bb)) nil))))
      (vl-catch-all-apply 'entdel (list en))
      res))
)

;; ---------------- ong chinh -> mat cat ----------------
(defun xsp:addskip (why lst / g)
  (if (setq g (assoc why lst))
    (subst (cons why (1+ (cdr g))) g lst)
    (cons (cons why 1) lst))
)

;; Cac vi tri ong chinh tren mat cat. mls = layer ong chinh (co trong ban ve), w = vung quet,
;; m u = diem + huong don vi cua phuong cat, t1 t2 = chan tuong (t tu m doc u)
;; Tra (hop-le bo-qua khong-cat): hop-le = ((x dn layer ename) ...) x = khoang cach tu chan tuong TRAI
(defun xsp:pipes (mls w m u t1 t2 / segs byen sg g en lay r cs dn ok skip nocross tolp)
  (setq segs (xsec:collect mls "o" w) tolp (xsec:tolp) byen nil ok nil skip nil nocross 0)
  (foreach sg segs
    (if (setq g (assoc (caddr sg) byen))
      (setq byen (subst (cons (car g) (cons sg (cdr g))) g byen))
      (setq byen (cons (list (caddr sg) sg) byen))))
  (foreach g byen
    (setq en (car g) lay (cdr (assoc 8 (entget en))))
    (setq r (xsec:cuts (cdr g) m u 1e-6 tolp))
    (cond
      ((cadr r)
       (setq skip (xsp:addskip (strcat "layer " lay ": tuyen ong nam doc theo phuong cat (khong xac dinh duoc giao diem)") skip)))
      ((null (car r)) (setq nocross (1+ nocross)))
      (T
       (setq cs (xsec:inside (car r) (list t1 t2)))
       (if (< (length cs) (length (car r)))
         (setq skip (xsp:addskip (strcat "layer " lay ": giao phuong cat nam NGOAI 2 chan tuong") skip)))
       (if cs
         (if (setq dn (xsp:dnof lay))
           (foreach r cs (setq ok (cons (list (- r t1) dn lay en) ok)))
           (setq skip (xsp:addskip (strcat "layer " lay ": khong co hau to DN100 / DN125 / DN150 o cuoi ten layer") skip))))))
  )
  (list (vl-sort ok '(lambda (a b) (< (car a) (car b)))) (reverse skip) nocross)
)

;; diem chen WCS sao cho tam hinh hoc = pw: pw - (cx*ux + cy*uy + cz*nz)
(defun xsp:insat (pw off ux uy nz / f)
  (setq f (lambda (i) (- (nth i pw) (+ (* (car off) (nth i ux)) (* (cadr off) (nth i uy)) (* (caddr off) (nth i nz))))))
  (list (f 0) (f 1) (f 2))
)

;; Ve san + 2 tuong + 2 mai + cac block ong. Loi giua chung -> xoa het (khong de lai mat cat do dang)
;; pipes = ((x dn layer ename) ...), rd = khoang cach tam ong -> dinh mai theo phuong dung (don vi ban ve), offs = ((dn . (cx cy cz)) ...)


;; nhu xsec:place; "Lat" dao ca dinh mai lan vi tri ong


;; so sanh cao do tam ong voi duong mai tai x (chi canh bao)
;; [DOI] cao do tam ong chinh tai hoanh do x = cao do mai tai x - khoang cach rd (PHUONG DUNG), tinh tu san (don vi ban ve)
(defun xsp:mainy (x wd xp h1 h2 rd) (- (xsp:roofy0 x wd xp h1 h2) rd))   ; ong chinh: theo mai doc 2 canh (khong tinh noc gio)
(defun xsp:roofy (x wd xp h1 h2)                                          ; mai that (co noc gio khi dang ve mai co noc gio)
  (if *xsp:rf* (xsp:rfy x wd xp h1 h2) (xsp:roofy0 x wd xp h1 h2))
)

;; Phan tich + ve. w = vung quet WCS ; h1 h2 = don vi ban ve




;; ================= [MOI] MAT CAT TU DONG THEO BLOCK KY HIEU (att)   tien to xsm: =================
;; Quet cac block ky hieu mat cat VTCAT (block cua thu vien PC_ThuVien.dwg; chua co trong ban ve thi tu nap de chen).
;; Vi tri cat = duong thang DAI NHAT trong block. Huong nhin = tu chu att huong sang duong cat. Ten = att dau tien co chu.
;; Khong tim thay ky hieu nao -> chon duong cat nhu cu.
(setq *xsm:on* nil *xsm:queue* nil *xsm:cur* nil)
(defun xsm:label () (if (vl-string-search "-" *xsm:cur*) *xsm:cur* (strcat *xsm:cur* "-" *xsm:cur*)))

(defun xsm:bname (en / r)
  (setq r (vl-catch-all-apply 'vla-get-EffectiveName (list (vlax-ename->vla-object en))))
  (if (vl-catch-all-error-p r) (cdr (assoc 2 (entget en))) r))

;; att dau tien co chu: (chu diem-WCS) | nil
(defun xsm:att (en / e ed r)
  (setq e (entnext en))
  (while (and e (null r) (= (cdr (assoc 0 (setq ed (entget e)))) "ATTRIB"))
    (if (/= (vl-string-trim " " (cdr (assoc 1 ed))) "")
      (setq r (list (vl-string-trim " " (cdr (assoc 1 ed))) (trans (cdr (assoc 10 ed)) e 0))))
    (setq e (entnext e)))
  r)

;; no tam 1 doi tuong block, gom cac doan LINE / POLYLINE roi xoa sach ban no
(defun xsm:segs (obj / r o typ g out)
  (setq r (vl-catch-all-apply '(lambda () (vlax-invoke obj 'Explode))))
  (if (not (vl-catch-all-error-p r))
    (foreach o r
      (setq typ (vla-get-ObjectName o))
      (cond
        ((= typ "AcDbBlockReference") (setq out (append (xsm:segs o) out)))
        ((member typ '("AcDbLine" "AcDbPolyline"))
         (if (setq g (xsec:enseg (vlax-vla-object->ename o)))
           (setq out (append (cadr g) out)))))
      (vl-catch-all-apply 'vla-delete (list o))))
  out)

;; 1 block -> (ten m u p1 p2) | nil
(defun xsm:one (en / a segs best bl e l m b d n side u)
  (if (and (setq a (xsm:att en))
           (setq segs (xsm:segs (vlax-ename->vla-object en))))
    (progn
      (setq bl 0.0)
      (foreach g (xsec:groups segs (xsec:tolg))
        (setq e (xsec:glen g) l (- (cadr e) (car e)))
        (if (> l bl) (setq bl l best g)))
      (if best
        (progn
          (setq m (car (car best)) b (cadr (car best))
                d (xsec:uv (xsec:sub b m))
                n (list (- (cadr d)) (car d))
                side (xsec:dt n (xsec:sub (list (car (cadr a)) (cadr (cadr a))) m))
                u (cond
                    ((< (abs side) (xsec:tolg)) (xsec:orient d))
                    ((> side 0.0) (list (- (car d)) (- (cadr d))))   ; nhin ve -n -> phai = (-d)
                    (T d)))
          (list (car a) m u m b))))))

;; duong cat (vo han) co di qua vung quet va ky hieu co nam gan vung quet (<= 50% canh lon)
(defun xsm:near (mk w / m u s mg)
  (setq m (cadr mk) u (caddr mk)
        mg (* 0.5 (max (- (caddr w) (car w)) (- (cadddr w) (cadr w))))
        s (mapcar '(lambda (p) (xsec:cr u (xsec:sub p m)))
                  (list (list (car w) (cadr w)) (list (caddr w) (cadr w))
                        (list (caddr w) (cadddr w)) (list (car w) (cadddr w)))))
  (and (< (apply 'min s) 0.0) (> (apply 'max s) 0.0)
       (<= (- (car w) mg) (car m) (+ (caddr w) mg))
       (<= (- (cadr w) mg) (cadr m) (+ (cadddr w) mg))))

(defun xsm:scan (w / bn ss i en mk out)
  (setq bn "VTCAT")
  (if (and w (setq ss (ssget "X" '((0 . "INSERT") (66 . 1) (410 . "Model")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (and (= (strcase (xsm:bname en)) (strcase bn))
                 (setq mk (xsm:one en))
                 (xsm:near mk w)
                 ;; 2 ky hieu o 2 dau cung 1 duong cat -> chi ve 1 lan
                 (not (vl-some '(lambda (o)
                                  (and (= (car o) (car mk))
                                       (< (abs (xsec:cr (caddr o) (caddr mk))) 1e-3)
                                       (< (abs (xsec:cr (caddr o) (xsec:sub (cadr mk) (cadr o)))) (* 0.1 (xsec:fac)))))
                               out)))
          (setq out (cons mk out))))))
  (vl-sort out '(lambda (a b) (if (= (atoi (car a)) (atoi (car b)))
                                (< (car a) (car b))
                                (< (atoi (car a)) (atoi (car b)))))))

;; lay ky hieu ke tiep lam duong cat. nil = het
(defun xsm:next ( / mk)
  (if (setq mk (car *xsm:queue*))
    (progn
      (setq *xsm:queue* (cdr *xsm:queue*) *xsm:cur* (car mk)
            *xsp:cut* (list "CUT" (cadr mk) (caddr mk) (cadddr mk) (nth 4 mk) (xsp:dwgtag)))
      (princ (strcat "\n[PCXSECSPK] --- Ve mat cat " (car mk) " ---"))
      T)))

;; ghi ten mat cat duoi hinh
(defun xsm:title ( / x0 x1 txt pt)
  (if *xsp:p1*
    (progn
      (setq x0 0.0 x1 *xsp:wd1*)
      (if *xsp:need2*
        (if *xsp:flip1* (setq x0 (- *xsp:wd1*)) (setq x1 (* 2.0 *xsp:wd1*))))
      (setq txt (xsm:label)
            pt (xsec:u2w *xsp:p1* (/ (+ x0 x1) 2.0) (* -1.5 (xsec:fac))))
      (entmake (list '(0 . "TEXT") '(8 . "0") (cons 10 pt) (cons 11 pt)
                     (cons 40 (* 0.5 (xsec:fac)))
                     (cons 1 (strcat "M\\U+1EB6T C\\U+1EAET " txt))
                     (cons 50 (angle '(0.0 0.0 0.0) (trans '(1.0 0.0 0.0) 1 0 T)))
                     '(72 . 1) '(73 . 2))))))

;; [CHAN DOAN] kiem tra 1 layer trong vung w, in so lieu. T = co doi tuong dung duoc
(defun xsm:diag1 (what str mode w / lays en g n in k)
  (setq lays (if str (vl-remove "" (dr:split str "|"))) n 0 in 0 k 0 *xsec:cw* w)
  (princ (strcat "\n  " what " layer: " (if str str "(chua khai bao)")))
  (if lays
    (foreach en (xsec:layents lays)
      (setq n (1+ n) g (xsec:enseg en))
      (if g
        (progn
          (if (xsec:inwin (car g) mode w) (setq in (1+ in)))
          (if (< k 4)
            (progn
              (setq k (1+ k))
              (princ (strcat "\n    doi tuong " (itoa k) ": X " (rtos (apply 'min (mapcar 'car (car g))) 2 0) " .. " (rtos (apply 'max (mapcar 'car (car g))) 2 0)
                             " | Y " (rtos (apply 'min (mapcar 'cadr (car g))) 2 0) " .. " (rtos (apply 'max (mapcar 'cadr (car g))) 2 0))))))
        (princ "\n    1 doi tuong khong doc duoc hinh hoc"))))
  (princ (strcat "\n    tong " (itoa n) ", trong vung quet " (itoa in)))
  (> in 0))

(defun xsm:check (w / r)
  (setq r (vl-catch-all-apply
            '(lambda ( / a b)
               (princ (strcat "\n[PCXSECSPK] Vung quet: X " (rtos (nth 0 w) 2 0) " .. " (rtos (nth 2 w) 2 0)
                              " | Y " (rtos (nth 1 w) 2 0) " .. " (rtos (nth 3 w) 2 0)))
               (setq a (xsm:diag1 "TUONG BAO" *rb:lw* "c" w)
                     b (xsm:diag1 "DINH MAI" *rb:la* "o" w))
               (and a b))))
  (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
  (setq *xsec:cw* nil)
  (cond
    ((vl-catch-all-error-p r)
     (princ (strcat "\n[PCXSECSPK] LOI khi kiem tra vung quet: " (vl-catch-all-error-message r))) nil)
    (r)
    (T (princ "\n[PCXSECSPK] Dung: vung quet khong co TUONG BAO / DINH MAI. Gui cac dong tren de kiem tra.") nil)))

(defun xsm:run (w h1 h2 / marks r)
  (if (null (tblsearch "BLOCK" "VTCAT")) (xlib:need "VTCAT"))     ; lay dinh nghia block tu thu vien
  (if (not (xsm:check w)) (setq w nil))
  (setq marks (if w (xsm:scan w)))
  (if marks
    (progn
      (princ (strcat "\n[PCXSECSPK] Tim thay " (itoa (length marks)) " ky hieu mat cat."))
      (setq *xsm:on* T *xsm:queue* marks)
      (xsm:next))
    (if w (princ "\n[PCXSECSPK] Khong tim thay ky hieu mat cat trong vung quet VTCAT (chen block VTCAT tai vi tri can cat) - chon duong cat nhu cu.")))
  (setq r (if w (vl-catch-all-apply 'xsp:run (list w h1 h2))))
  (setq *xsm:on* nil *xsm:queue* nil *xsp:cut* nil)
  (if (vl-catch-all-error-p r)
    (progn (princ (strcat "\nLoi: " (vl-catch-all-error-message r))) nil)
    r))

;; Bao boc nhu xsec:run: luon xoa ban sao tam (layer trong block), ke ca khi loi / huy
(setq *xsp:bay* nil *xsp:need2* nil *xsp:dualok* nil *xsp:p1* nil *xsp:lastcu* nil)
(defun xsp:run (w h1 h2 / r r2 n more any)
  (xlib:reset)                                     ; doc lai thu vien moi lan chay (vua bo sung block thi co ngay)
  (setq n 0 more T any nil *xsp:ncut* 0)
  ;; [MOI] 1 hang muc co the co NHIEU vi tri cat: ve xong 1 mat cat -> hoi tiep duong cat khac (Enter / ESC = ket thuc)
  (while more
    (setq *xsp:bay* nil *xsp:need2* nil *xsp:dualok* nil *xsp:p1* nil *xsh:vrec* nil *xsh:pl* nil)
    (setq r (vl-catch-all-apply 'xsp:run0 (list w h1 h2)))
    (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
    (setq *xsec:cw* nil *xsp:rf* nil *xsp:vseg* nil)
    ;; [MOI] hang muc 2 MAI ghep chung vach giua: ve xong mai 1 thi ve tiep mai 2 sat vach giua (cung duong cat)
    (if (and r (not (vl-catch-all-error-p r)) *xsp:need2* *xsp:p1*)
      (progn
        (princ "\n[PCXSECSPK] Phat hien 2 MAI ghep chung vach giua (duong cat cat 3 chan tuong) -> ve tiep MAI 2 sat vach giua.")
        (setq *xsp:bay* 2)
        (setq r2 (vl-catch-all-apply 'xsp:run0 (list w h1 h2)))
        (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
        (setq *xsec:cw* nil *xsp:rf* nil *xsp:vseg* nil *xsp:bay* nil)
        (cond
          ((vl-catch-all-error-p r2)
           (if *xsp:u* (progn (vl-catch-all-apply 'rb:uend nil) (setq *xsp:u* nil)))
           (princ (strcat "\n[PCXSECSPK] Mai 2 loi: " (vl-catch-all-error-message r2) " - mai 1 van duoc giu.")))
          ((null r2) (princ "\n[PCXSECSPK] Khong ve duoc mai 2 (xem ly do o tren) - mai 1 van duoc giu."))
          (T (setq n (1+ n) *xsp:ncut* n)))))
    ;; [MOI] ong mat cat -> polyline khep kin + wipeout (sau khi xong ca mai 1 va mai 2 de noi vach giua con sua duoc mep)
    (vl-catch-all-apply 'xsh:pipefin nil)
    (cond
      ((vl-catch-all-error-p r)
       (if *xsp:u* (progn (vl-catch-all-apply 'rb:uend nil) (setq *xsp:u* nil)))
       (if (not (wcmatch (strcase (vl-catch-all-error-message r)) "*BREAK*,*CANCEL*,*EXIT*"))
         (princ (strcat "\nLoi: " (vl-catch-all-error-message r))))
       (setq more nil))
      ((null r) (setq more (and *xsm:on* (xsm:next))))            ; that bai / huy -> dung (tu dong: sang ky hieu ke tiep)
      (T
       (setq any T n (1+ n) *xsp:ncut* n)
       (if *xsm:on* (xsm:title))
       (setq more (if *xsm:on* (xsm:next) (xsp:pickcut))))))       ; duong cat tiep theo (*xsp:cut*) hoac ket thuc
  (setq *xsp:ncut* 0)
  (if any (progn (princ (strcat "\n[PCXSECSPK] Xong: da ve " (itoa n) " mat cat.")) T) nil)
)

;; ---------------- hop thoai (dung lai tile + ham xsec:) ----------------
;; Giao dien PCXSECSPK chuyen sang PC_All_UI.dll (PCLXSECSPK); giu lai xu ly mat cat trong Lisp.
;; ============================================================
;; KIEU MAI cua PCXSECSPK
;;   GABLE = mai doc 2 canh gap nhau tai dinh mai
;;   VENT  = mai doc co NOC GIO o dinh mai: 2 canh mai doc dung o chan noc gio (x = xp -/+ be-rong/2), 2 tuong noc gio
;;           thang dung (cao tuong, tinh tu mat mai len), mai noc gio 2 doc gap nhau tai x = xp (cao mai, tinh tu mep mai len)
;;           Duong mai ve la 1 polyline: (0,h1) (xl,yl) (xl,yl+ct) (xp,dinh) (xr,yr+ct) (xr,yr) (wd,h1)
;;           h2 = chieu cao DINH MAI ANG (giao 2 canh mai doc keo dai tai xp), khong phai dinh noc gio.
;;   Dau phun nam trong pham vi noc gio [xl, xr]: dua len theo MAI NOC GIO, khoang cach vuong goc toi mai noc gio = min(d, 300 mm).
;;   Registry: XSpkRoofType (GABLE|VENT) ; XSpkVentW/WU be rong ; XSpkVentH/HU cao tuong ; XSpkVentP/PU cao mai noc gio
;;   [MOI] XSpkVentTop/TopU = chieu cao DINH noc gio (tu san) -> che do TU DONG (be rong tu layer NOC GIO, mep mai thap hon dinh 500 mm)
;;   Cac bien tam khi ve: *xsp:vent* (W CT CM theo don vi ban ve), *xsp:rf* (cac dinh duong mai), *xsp:vseg* (xl xr canh-trai canh-phai)
;;
;; [MOI] TU NHAN DIEN KIEU MAI THEO VI TRI MAT CAT (xsp:pickcut -> xsp:geomroof -> xsp:rtdetect)
;;   Registry (C# va LISP dung chung):
;;     XSpkRoofMode = AUTO (mac dinh) | GABLE | VENT   <- che do nguoi dung chon; GABLE / VENT la GHI DE thu cong
;;     KET QUA lan ve (LISP ghi, KHONG quyet dinh kieu mai lan sau): XSpkRoofType (GABLE|VENT|rong khi that bai),
;;       XSpkRoofSrc (AUTO|MANUAL|FAIL), XSpkRoofWhy (NOLAYER BADDATA ONEPT DEGEN BADW AMBIG OFFAPEX GEOM CANCEL NOPARAM), XSpkRoofWid
;;   Vi tri cat: (xsp:pickcut) chon 2 diem (chan TRAI -> chan PHAI) hoac go T = cat tu dong vuong goc duong dinh mai.
;;     Luu o *xsp:cut* cho LAN VE KE TIEP (het hieu luc khi doi ban ve); chua chon thi xsp:geomroof hoi tren dong lenh.
;;   Thuat toan (xsp:rtdetect): voi duong cat (m u) va 2 chan tuong (t1, t1+B), lay cac giao diem cua duong cat voi layer
;;     NOC GIO (Ridge) NAM GIUA 2 chan tuong (xsec:collect + xsec:cuts + xsec:inside - cung ham voi xsp:ventwidth):
;;       0 giao diem            -> GABLE (chi khi layer doc duoc, khong co doi tuong loi)
;;       1 giao diem            -> that bai ONEPT (chi cham 1 mep)         ; trung canh -> DEGEN
;;       2 giao diem, rong > 1 mm, 2 mep bao quanh dinh mai -> VENT, be rong = khoang cach 2 giao diem
;;       >= 3 giao diem         -> that bai AMBIG (nhieu cau hinh chong lan)
;;     Thieu layer / layer rong / doi tuong loi KHONG duoc coi la mai khong noc gio -> that bai, hoi: [Chon lai/Gable/Vent].
;; ============================================================
(setq *xsp:vent-ready* T *xsp:vent* nil *xsp:rf* nil *xsp:vseg* nil)
(if (null *xsp:rtype*) (setq *xsp:rtype* "GABLE"))
(setq *xsp:rmode* nil *xsp:vent0* nil *xsp:cut* nil *xsp:ncut* 0)   ; *xsp:rmode*/*xsp:vent0*: chi xsp:runvent dat; *xsp:cut*: vi tri cat da chon truoc

;; chieu dai luu o registry (so + don vi) -> don vi ban ve, hoac nil
(defun xsp:vlen (k ku / s u v)
  (setq s (rb:regr k) u (strcase (if (rb:regr ku) (rb:regr ku) "mm") T))
  (if (and s (member u '("mm" "cm" "m")) (setq v (kb:elevnum s)) (> v 0.0))
    (* v (xsec:in2m u) (xsec:fac)))
)
;; [MOI] Che do kieu mai nguoi dung chon: AUTO (mac dinh) | GABLE | VENT. KHONG doc XSpkRoofType (chi la ket qua lan ve truoc).
(defun xsp:rmget ( / s)
  (cond
    (*xsp:rmode*)
    ((and (setq s (rb:regr "XSpkRoofMode")) (member (strcase s) '("GABLE" "VENT"))) (strcase s))
    (T "AUTO"))
)
;; (be-rong cao-tuong cao-mai) noc gio theo don vi ban ve, hoac nil neu thieu / khong hop le
;; [MOI] Neu registry co XSpkVentTop (chieu cao den DINH noc gio, tinh tu san) -> che do TU DONG: tra (AUTO nil nil top):
;;   be rong noc gio do tu layer NOC GIO (Ridge) tren mat bang (xsp:ventfix), mep mai noc gio thap hon dinh 500 mm, tuong noc gio tu ve.
;; Khong co XSpkVentTop -> cach cu (W, H, P nhap tay).
(defun xsp:ventget ( / w h p tp)
  (setq tp (xsp:vlen "XSpkVentTop" "XSpkVentTopU"))
  (if tp
    (list 'AUTO nil nil tp)
    (progn
      (setq w (xsp:vlen "XSpkVentW" "XSpkVentWU") h (xsp:vlen "XSpkVentH" "XSpkVentHU") p (xsp:vlen "XSpkVentP" "XSpkVentPU"))
      (if (and w h p) (list w h p))))
)

;; [MOI] Be rong noc gio (don vi ban ve) = khoang cach giua cac giao diem ngoai cung cua duong cat (m u)
;; voi layer NOC GIO (Ridge) nam giua 2 chan tuong (t1 .. t1+wd). nil neu khong do duoc.
(defun xsp:ventwidth (w m u t1 wd / lrl segs r ts)
  (setq lrl (if *rb:lr* (vl-remove "" (dr:split *rb:lr* "|"))))
  (if (and lrl (setq lrl (vl-remove-if-not '(lambda (x) (tblsearch "LAYER" x)) lrl)))
    (progn
      (setq segs (xsec:collect lrl "o" w))
      (if segs
        (progn
          (setq r (xsec:cuts segs m u 1e-6 (xsec:tolp))
                ts (xsec:inside (car r) (list t1 (+ t1 wd))))
          (if (>= (length ts) 2)
            (- (apply 'max ts) (apply 'min ts)))))))
)

;; [MOI] Che do TU DONG: dat be rong noc gio vao *xsp:vent*. T = tiep tuc ve, nil = dung (da in ly do)
(defun xsp:ventfix (w m u t1 wd / vw)
  (cond
    ((not (and *xsp:vent* (eq (car *xsp:vent*) 'AUTO))) T)
    ((setq vw (xsp:ventwidth w m u t1 wd))
     (setq *xsp:vent* (list vw (cadr *xsp:vent*) (caddr *xsp:vent*) (cadddr *xsp:vent*)))
     (princ (strcat "\n[PCXSECSPK] Be rong noc gio (do tu layer NOC GIO tren mat bang) = " (rtos vw 2 1) " " *rb:un* "."))
     T)
    (T
     (princ "\n[PCXSECSPK] Khong do duoc be rong noc gio: can layer NOC GIO (khai bao 'Nhon') co duong cat qua 2 mep noc gio nam giua 2 chan tuong, trong vung quet.")
     nil))
)
;; ---------------- [MOI] vi tri mat cat + tu nhan dien kieu mai ----------------
(defun xsp:dwgtag () (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
(defun xsp:wtxt (v) (strcat (rtos v 2 1) " " *rb:un*))
;; vi tri cat da chon truoc: nil | AUTO (cat tu dong) | (m u p1 p2); chi hieu luc trong ban ve da chon
(defun xsp:cutget ()
  (cond
    ((null *xsp:cut*) nil)
    ((/= (nth 5 *xsp:cut*) (xsp:dwgtag)) (setq *xsp:cut* nil) nil)
    ((= (car *xsp:cut*) "AUTO") 'AUTO)
    (T (list (nth 1 *xsp:cut*) (nth 2 *xsp:cut*) (nth 3 *xsp:cut*) (nth 4 *xsp:cut*))))
)
;; Chon vi tri cat tren mat bang: 2 diem (chan TRAI -> chan PHAI) hoac T = cat tu dong. T khi da chon, nil khi huy (giu lua chon cu)
(defun xsp:pickcut2 ( / p1 p2 u)
  (initget "Tu")
  (setq p1 (xsec:try 'getpoint (list "\n[PCXSECSPK] Chi vi tri mat cat bang 2 diem - diem 1 (chan TRAI) hoac [Tu dong vuong goc duong dinh mai]: ")))
  (cond
    ((null p1) (princ "\n[PCXSECSPK] Da huy chon vi tri mat cat.") nil)
    ((= (type p1) 'STR)
     (setq *xsp:cut* (list "AUTO" nil nil nil nil (xsp:dwgtag)))
     (princ "\n[PCXSECSPK] Da chon: cat TU DONG vuong goc duong dinh mai (qua trung diem duong dinh mai).")
     T)
    (T
     (setq p2 (xsec:try 'getpoint (list p1 "\nDiem 2 (phia PHAI cua mat cat): ")))
     (cond
       ((or (null p2) (/= (type p2) 'LIST)) (princ "\n[PCXSECSPK] Da huy chon vi tri mat cat.") nil)
       (T
        (setq p1 (trans p1 1 0) p2 (trans p2 1 0)
              p1 (list (car p1) (cadr p1)) p2 (list (car p2) (cadr p2))
              u  (xsec:uv (xsec:sub p2 p1)))
        (cond
          ((null u) (princ "\n[PCXSECSPK] 2 diem trung nhau - chua chon duoc vi tri cat.") nil)
          (T
           (setq *xsp:cut* (list "CUT" p1 u p1 p2 (xsp:dwgtag)))
           (princ "\n[PCXSECSPK] Da chon vi tri mat cat (chan TRAI -> chan PHAI); se dung cho lan VE ke tiep.")
           T))))))
)
;; [MOI] Lay duong cat tu 1 doi tuong LINE / POLYLINE da bam chon (r = (ename diem)): doan gan diem bam nhat.
;; Tra (m u p1 p2): m = dau doan, u = huong don vi quy ve "trai -> phai" (xsec:orient), nil neu khong doc duoc
(defun xsp:cutfroment (r / en p res bd sg d best a b u)
  (setq en (car r) p (trans (cadr r) 1 0)
        res (vl-catch-all-apply 'xsec:enseg (list en)))
  (if (and res (not (vl-catch-all-error-p res)))
    (progn
      (setq bd 1e99)
      (foreach sg (cadr res)
        (setq d (rb:dseg p (car sg) (cadr sg)))
        (if (< d bd) (setq bd d best sg)))
      (if best
        (progn
          (setq a (car best) b (cadr best) u (xsec:uv (xsec:sub b a)))
          (if u (list a (xsec:orient u) a b))))))
)
;; Chon vi tri cat: BAM VAO DUONG CAT (duong mat cat ve san tren mat bang, vd duong mau trang) | [Hai diem] | [Tu dong].
;; T khi da chon, nil khi huy (giu lua chon cu). Duong cat la duong vo han qua doan da chon -> nhan dien kieu mai tai dung duong do.
(defun xsp:pickcut1 (msg / r c)
  (initget "Hai Tu")
  (setq r (xsec:try 'entsel (list msg)))
  (cond
    ((null r) (princ "\n[PCXSECSPK] Chua chon duoc duong mat cat - da huy.") nil)
    ((= (type r) 'STR)
     (if (= r "Tu")
       (progn
         (setq *xsp:cut* (list "AUTO" nil nil nil nil (xsp:dwgtag)))
         (princ "\n[PCXSECSPK] Da chon: cat TU DONG vuong goc duong dinh mai (qua trung diem duong dinh mai).")
         T)
       (xsp:pickcut2)))
    ((setq c (xsp:cutfroment r))
     (setq *xsp:cut* (list "CUT" (car c) (cadr c) (caddr c) (cadddr c) (xsp:dwgtag)))
     (princ "\n[PCXSECSPK] Da chon duong mat cat theo doi tuong vua bam; se nhan dien kieu mai tai duong nay trong lan VE ke tiep.")
     T)
    (T
     (princ "\n[PCXSECSPK] Doi tuong vua bam khong phai LINE / POLYLINE (hoac nam trong block) - bam lai, hoac chon [Hai diem].")
     'BAD))
)
;; [MOI] Hoi vi tri cat: THONG BAO ngan hien ngay canh con tro (dong nhac / dynamic input) + thanh trang thai, khong dung hop thoai.
;; Doi tuong khong hop le -> hoi lai. T / nil nhu xsp:pickcut1
(defun xsp:pickcut ( / res n msg st)
  (setq n   (if *xsp:ncut* *xsp:ncut* 0)
        msg (if (> n 0)
              (strcat "\nDa ve " (itoa n) " mat cat - bam DUONG CAT tiep theo [Hai diem/Tu dong], Enter = xong: ")
              "\nBam vao DUONG MAT CAT (mau trang) [Hai diem/Tu dong]: ")
        st  (if (> n 0)
              (strcat "PCXSECSPK: da ve " (itoa n) " mat cat - bam duong cat tiep theo, Enter = ket thuc")
              "PCXSECSPK: bam vao duong mat cat (mau trang) de tu nhan dien kieu mai"))
  (vl-catch-all-apply 'grtext (list -1 st))
  (while (eq (setq res (xsp:pickcut1 msg)) 'BAD))
  (vl-catch-all-apply 'grtext nil)
  res
)

;; Hoi vi tri cat tren dong lenh khi chua chon: tra AUTO | (m u p1 p2) | CANCEL
(defun xsp:askcut ()
  (princ "\n[PCXSECSPK] Chua chon vi tri mat cat - bam vao duong mat cat tren mat bang de tu nhan dien kieu mai.")
  (if (xsp:pickcut) (xsp:cutget) 'CANCEL)
)
(defun xsp:whytext (c)
  (cond
    ((= c "NOLAYER") "chua khai bao layer NOC GIO (muc Nhon), layer khong con trong ban ve hoac layer khong co doi tuong")
    ((= c "BADDATA") "layer NOC GIO co doi tuong loi / khong ho tro (ARC, SPLINE...)")
    ((= c "ONEPT")   "duong cat chi cat layer NOC GIO tai 1 diem (chi cham 1 mep)")
    ((= c "DEGEN")   "duong cat trung / nam doc theo 1 canh noc gio")
    ((= c "BADW")    "be rong noc gio do duoc bang 0 hoac qua nho")
    ((= c "AMBIG")   "nhieu cau hinh noc gio chong lan, khong phan biet duoc")
    ((= c "OFFAPEX") "2 mep noc gio khong bao quanh dinh mai tren duong cat")
    ((= c "GEOM")    "khong dung duoc mat cat tai vi tri da chon")
    ((= c "CANCEL")  "da huy chon vi tri cat")
    ((= c "NOPARAM") "chua khai bao chieu cao DINH noc gio (hoac be rong + cao tuong + cao mai)")
    (T c))
)
;; Ghi ket qua lan ve hien tai (ty = GABLE | VENT | nil khi that bai). Chi la KET QUA, khong quyet dinh kieu mai lan sau
(defun xsp:rtrec (ty src why wid)
  (setq *xsp:rtype* ty)
  (rb:regw "XSpkRoofType" (if ty ty ""))
  (rb:regw "XSpkRoofSrc" src)
  (rb:regw "XSpkRoofWhy" (if why why ""))
  (rb:regw "XSpkRoofWid" (if wid wid ""))
)

;; Nhan dien tai duong cat (m u): w = vung quet, t1 = toa do chan tuong trai tren duong cat, wd = B, xp = dinh mai cach chan trai.
;; Tra (TYPE BE-RONG WHY CHI-TIET), TYPE = "VENT" | "GABLE" | "FAIL". Dung lai xsec:collect / xsec:cuts / xsec:inside nhu xsp:ventwidth.
(defun xsp:rtdetect (w m u t1 wd xp / lrl segs r ins n tp lo hi vw bad)
  (setq tp  (xsec:tolp)
        lrl (if *rb:lr* (vl-remove "" (dr:split *rb:lr* "|"))))
  (cond
    ((null lrl) (list "FAIL" nil "NOLAYER" "Chua khai bao layer NOC GIO (muc Nhon)."))
    ((null (setq lrl (vl-remove-if-not '(lambda (x) (tblsearch "LAYER" x)) lrl)))
     (list "FAIL" nil "NOLAYER" "Layer NOC GIO da khai bao khong con trong ban ve."))
    (T
     (setq segs (xsec:collect lrl "o" w)
           bad  (or (> *xsec:nbad* 0) (and *xsec:oth* T)))
     (cond
       ((null segs)
        (cond
          (bad (list "FAIL" nil "BADDATA" "Layer NOC GIO co doi tuong loi / khong ho tro, khong doc duoc hinh hoc."))
          ((= *xsec:tot* 0) (list "FAIL" nil "NOLAYER" "Layer NOC GIO khong co doi tuong nao."))
          (T (list "GABLE" nil nil ""))))
       (T
        (setq r   (xsec:cuts segs m u 1e-6 tp)
              ins (xsec:inside (car r) (list t1 (+ t1 wd)))
              n   (length ins))
        (cond
          ((cadr r) (list "FAIL" nil "DEGEN" "Duong cat trung / nam doc theo 1 canh noc gio - doi vi tri cat."))
          ((= n 0)
           (if bad
             (list "FAIL" nil "BADDATA" "Layer NOC GIO co doi tuong loi / khong ho tro nen khong ket luan duoc mai khong noc gio.")
             (list "GABLE" nil nil "")))
          ((= n 1) (list "FAIL" nil "ONEPT" "Duong cat chi cat layer NOC GIO tai 1 diem (chi cham 1 mep) - chon lai vi tri cat."))
          ((> n 2)
           (list "FAIL" nil "AMBIG"
                 (strcat "Duong cat cat layer NOC GIO tai " (itoa n)
                         " diem giua 2 chan tuong (nhieu cau hinh chong lan / nhieu noc gio) - khong phan biet duoc.")))
          (T
           (setq lo (car ins) hi (cadr ins) vw (- hi lo))
           (cond
             ((<= vw (xsec:tolg)) (list "FAIL" nil "BADW" "Be rong noc gio do duoc bang 0 hoac qua nho."))
             ((not (and (< lo (+ t1 xp)) (> hi (+ t1 xp))))
              (list "FAIL" nil "OFFAPEX" "2 mep noc gio khong bao quanh vi tri dinh mai (layer DINH MAI) tren duong cat."))
             (T (list "VENT" vw nil "" (/ (+ lo hi) 2.0))))))))))
)

;; Xac dinh kieu mai cho hinh hoc g = (B xp t1 m u) theo mode (AUTO | GABLE | VENT = ghi de).
;; Tra (TYPE VENT WHY WID): TYPE GABLE | VENT | FAIL ; VENT = danh sach (vw ct cm tp) cho *xsp:vent*
(defun xsp:roofresolve (w g mode / wd xp t1 m u det vent tp h p vw why)
  (setq wd (car g) xp (cadr g) t1 (nth 2 g) m (nth 3 g) u (nth 4 g) *xsp:vent* nil)
  (cond
    ((= mode "GABLE")
     (princ "\n[PCXSECSPK] Kieu mai (GHI DE thu cong): mai doc 2 canh, khong noc gio.")
     (list "GABLE" nil nil nil))
    ((= mode "VENT")
     (setq vent (if *xsp:vent0* *xsp:vent0* (xsp:ventget)))
     (cond
       ((null vent)
        (princ "\n[PCXSECSPK] Chua khai bao du thong so NOC GIO (Cao DINH noc gio, hoac be rong + cao tuong + cao mai deu phai la so > 0).")
        (list "FAIL" nil "NOPARAM" nil))
       (T
        (setq *xsp:vent* vent)
        (cond
          ((xsp:ventfix w m u t1 wd)
           (princ (strcat "\n[PCXSECSPK] Kieu mai (GHI DE thu cong): mai co noc gio; be rong " (xsp:wtxt (car *xsp:vent*)) "."))
           (list "VENT" *xsp:vent* nil (xsp:wtxt (car *xsp:vent*))))
          (T
           (setq *xsp:vent* nil
                 det (xsp:rtdetect w m u t1 wd xp)
                 why (if (= (car det) "FAIL") (caddr det) "OFFAPEX"))
           (list "FAIL" nil why nil))))))
    (T
     (setq det (xsp:rtdetect w m u t1 wd xp))
     (cond
       ((= (car det) "GABLE")
        (princ "\n[PCXSECSPK] Khong thay noc gio tai vi tri cat; dung mai doc hai canh.")
        (list "GABLE" nil nil nil))
       ((= (car det) "VENT")
        (setq vw (cadr det)
              tp (xsp:vlen "XSpkVentTop" "XSpkVentTopU")
              h  (xsp:vlen "XSpkVentH" "XSpkVentHU")
              p  (xsp:vlen "XSpkVentP" "XSpkVentPU")
              vent (cond (tp (list vw nil nil tp)) ((and h p) (list vw h p nil))))
        (cond
          ((null vent)
           (princ (strcat "\n[PCXSECSPK] Nhan dien duoc mat cat co noc gio (be rong " (xsp:wtxt vw)
                          ") nhung chua khai bao chieu cao DINH noc gio (hoac cao tuong + cao mai) - khong dung duoc noc gio."))
           (list "FAIL" nil "NOPARAM" nil))
          (T
           (princ (strcat "\n[PCXSECSPK] Da nhan dien mai co noc gio; be rong do duoc: " (xsp:wtxt vw) "."))
           (if (> (abs (- (nth 4 det) (+ t1 xp))) (+ (* 0.05 vw) (xsec:tolg)))
             (princ "\n[PCXSECSPK] Luu y: noc gio LECH TAM so voi dinh mai tren duong cat; van ve doi xung quanh dinh mai theo quy tac hien co."))
           (list "VENT" vent nil (xsp:wtxt vw)))))
       (T
        (if (and (cadddr det) (/= (cadddr det) "")) (princ (strcat "\n[PCXSECSPK] " (cadddr det))))
        (list "FAIL" nil (caddr det) nil)))))
)
;; Hoi cach xu ly khi that bai: Chon (lai vi tri) | Gable | Vent | nil (huy)
(defun xsp:askfail ()
  (princ "\n  Chon lai = chon lai vi tri cat; Gable = ep mai doc 2 canh (khong noc gio); Vent = ep mai co noc gio.")
  (initget "Chon Gable Vent")
  (xsec:try 'getkword (list "\n[PCXSECSPK] Cach xu ly [Chon lai/Gable/Vent] <huy>: "))
)

;; [MOI] Duong cat khong gap doan nao cua layer DINH MAI (vd duong dinh bi ngat tai noc gio): tim DINH MAI AO giua 2 chan tuong
;;   1) giao cua duong cat voi cac duong dinh mai KEO DAI vo han (dinh mai ao = giao 2 canh mai keo dai)
;;   2) neu van khong co: tam 2 mep NOC GIO (layer Ridge) tren duong cat (vent doi xung quanh dinh mai)
;; Tra danh sach toa do t (giong xsec:inside) hoac nil
(defun xsp:apexext (asegs m u ts w / out sg a d k tt lst last lrl segs r ins)
  (foreach sg asegs
    (setq a (xsec:sub (car sg) m) d (xsec:uv (xsec:sub (cadr sg) (car sg))))
    (if (and d (> (abs (xsec:cr u d)) 1e-3))
      (progn
        (setq k  (- (/ (xsec:cr u a) (xsec:cr u d)))
              tt (xsec:dt u (list (+ (car a) (* k (car d))) (+ (cadr a) (* k (cadr d))))))
        (setq out (cons tt out)))))
  (setq lst nil last nil)
  (foreach tt (vl-sort out '<)
    (if (or (null last) (> (- tt last) (xsec:tolp))) (setq lst (cons tt lst)))
    (setq last tt))
  (setq out (xsec:inside (reverse lst) ts))
  (cond
    (out
     (princ (strcat "\n[PCXSECSPK] Duong cat khong gap doan dinh mai nao: dung DINH MAI AO (duong dinh mai keo dai) - "
                    (itoa (length out)) " vi tri."))
     out)
    (T
     (setq lrl (if *rb:lr* (vl-remove "" (dr:split *rb:lr* "|"))))
     (if (and lrl (setq lrl (vl-remove-if-not '(lambda (x) (tblsearch "LAYER" x)) lrl))
              (setq segs (xsec:collect lrl "o" w)))
       (progn
         (setq r (xsec:cuts segs m u 1e-6 (xsec:tolp)) ins (xsec:inside (car r) ts))
         (if (= (length ins) 2)
           (progn
             (princ "\n[PCXSECSPK] Layer DINH MAI khong co duong tai day: lay TAM noc gio lam dinh mai.")
             (list (/ (+ (car ins) (cadr ins)) 2.0))))))))
)

;; Chan doan khi duong cat (m u) khong cat duong dinh mai giua 2 chan tuong ts: in so lieu de nguoi dung biet chon lai the nao
(defun xsp:cutdiag (asegs m u ts / all inw minsin mind sg a b d sa sb dd sn)
  (setq all (car (xsec:cuts asegs m u 1e-6 (xsec:tolp)))
        inw (xsec:inside all ts)
        minsin 1.0 mind 1e99)
  (foreach sg asegs
    (setq a (xsec:sub (car sg) m) b (xsec:sub (cadr sg) m)
          d (xsec:uv (xsec:sub (cadr sg) (car sg))))
    (if d (setq minsin (min minsin (abs (xsec:cr u d)))))
    (setq mind (min mind (abs (xsec:cr u a)) (abs (xsec:cr u b)))))
  (princ (strcat "\n  [Chan doan] Layer DINH MAI: " (itoa (length asegs)) " doan; 2 chan tuong cach nhau "
                 (rtos (- (cadr ts) (car ts)) 2 1) " " *rb:un* " tren duong cat."))
  (cond
    ((< minsin 0.1)
     (princ "\n  -> Duong cat gan SONG SONG voi duong dinh mai: hay chon 2 diem cat NGANG qua noc (vuong goc duong dinh mai), tu chan TRAI sang chan PHAI."))
    (all
     (princ (strcat "\n  -> Duong cat cat duong dinh mai tai " (itoa (length all))
                    " diem nhung deu nam NGOAI 2 chan tuong: kiem tra layer DINH MAI co ve lan ra ngoai tuong / hai diem chon co nam trong nha khong.")))
    (T
     (princ (strcat "\n  -> Duong dinh mai nam lech khoi duong cat (gan nhat " (rtos mind 2 1) " " *rb:un*
                    "): duong cat phai di qua phan CO ve duong dinh mai, hoac layer DINH MAI chua phu het chieu dai noc."))))
)

;; [FIX] Giao diem t cua cac doan dinh mai KEO DAI vo han voi duong cat (m u), da gop trung - dung cho DINH MAI AO
(defun xsp:extts (sgs m u / out sg a d k tt lst last)
  (foreach sg sgs
    (setq a (xsec:sub (car sg) m) d (xsec:uv (xsec:sub (cadr sg) (car sg))))
    (if (and d (> (abs (xsec:cr u d)) 1e-3))
      (progn
        (setq k  (- (/ (xsec:cr u a) (xsec:cr u d)))
              tt (xsec:dt u (list (+ (car a) (* k (car d))) (+ (cadr a) (* k (cadr d))))))
        (setq out (cons tt out)))))
  (foreach tt (vl-sort out '<)
    (if (or (null last) (> (- tt last) (xsec:tolp))) (setq lst (cons tt lst)))
    (setq last tt))
  (reverse lst)
)

;; Hinh hoc cho DUONG CAT da chon (m u): cung quy tac xsec:manual nhung khong hoi lai 2 diem. Tra (B xp t1 m u) hoac nil
(defun xsp:geomcut (w lwl lal cu / wsegs asegs m u ts cs grps sel r virt)
  (setq m (car cu) u (cadr cu) *xsec:nn* 0 r nil)
  (setq wsegs (xsec:collect lwl "c" w))
  (cond
    ((null wsegs) (xsec:nodata "TUONG BAO" lwl))
    ((null (setq asegs (xsec:collect lal "o" w))) (xsec:nodata "DINH MAI" lal))
    (T
     (if (> *xsec:nn* 0)
       (princ (strcat "\n[PCXSEC] Nhan dien " (itoa *xsec:nn*) " doi tuong layer TUONG BAO / DINH MAI nam trong block (da quy doi ve toa do ban ve).")))
     (if (setq ts (progn (setq *xsp:dualok* T)
                         (setq *xsp:tmp2* (xsec:wallcuts wsegs m u))
                         (setq *xsp:dualok* nil)
                         *xsp:tmp2*))
       (progn
         (setq cs (xsec:inside (car (xsec:cuts asegs m u 1e-6 (xsec:tolp))) ts))
         (setq virt nil)
         (if (null cs) (progn (setq cs (xsp:apexext asegs m u ts w)) (if cs (setq virt T))))   ; [MOI] dinh mai ao: keo dai / tam noc gio
         (cond
           ((= (length cs) 1) (setq r (list (car ts) (cadr ts) (car cs) m u)))
           ((null cs)
            (princ "\n[PCXSECSPK] Duong cat khong cat duong dinh mai nao nam giua 2 chan tuong - chon lai vi tri cat.")
            (xsp:cutdiag asegs m u ts))
           (T
            ;; [FIX] chi xet cac duong dinh mai MA DUONG CAT DI QUA trong 2 chan tuong dang ve (vd 2 mep + duong giua noc gio);
            ;; truoc day xet ca dinh mai cua mai khac -> cach nhau > 40% be rong -> khong tu chon duoc va hoi nguoi dung
            (setq grps (xsec:groups
                         (vl-remove-if-not
                           '(lambda (sg) (xsec:inside (if virt (xsp:extts (list sg) m u) (car (xsec:cuts (list sg) m u 1e-6 (xsec:tolp)))) ts))
                           asegs)
                         (xsec:tolg))
                  sel  (cond ((= (length grps) 1) (list "G" (car grps)))
                             ((> (length grps) 1) (xsec:autoridge grps wsegs))))
            (princ (strcat "\n[PCXSECSPK] (chan doan) trong 2 chan tuong dang ve, duong cat cat " (itoa (length cs))
                           " diem dinh mai thuoc " (itoa (length grps)) " nhom duong; tu chon duong dinh mai: "
                           (if sel "DUOC" "KHONG DUOC")))
            (setq cs (if (and sel (= (car sel) "G"))
                       (xsec:inside (if virt (xsp:extts (cadr sel) m u) (car (xsec:cuts (cadr sel) m u 1e-6 (xsec:tolp)))) ts)))
            (if (/= (length cs) 1)
              (progn
                (princ (strcat "\n[PCXSECSPK] Duong cat cat " (itoa (length cs)) " duong dinh mai khac nhau - phai chon 1 duong."))
                (setq sel (xsec:askridge asegs nil))
                (setq cs (if (and sel (= (car sel) "G"))
                           (xsec:inside (if virt (xsp:extts (cadr sel) m u) (car (xsec:cuts (cadr sel) m u 1e-6 (xsec:tolp)))) ts)))))
            (if (= (length cs) 1)
              (setq r (list (car ts) (cadr ts) (car cs) m u))
              (princ "\n[PCXSECSPK] Chua xac dinh duoc 1 duong dinh mai tren duong cat."))))))
     (xsec:fin r)))
)

;; DIEM VAO: dung hinh hoc mat cat + XAC DINH KIEU MAI. Dat *xsp:vent* (nil = mai 2 canh). Tra (B xp t1 m u) hoac nil.
;; AUTO: lay vi tri cat da chon truoc (xsp:pickcut) hoac hoi tren dong lenh; GABLE/VENT (ghi de): giu cach cu (xsec:geom) tru khi da chon vi tri cat.
;; That bai (thieu du lieu / mo ho) -> bao ly do + hoi [Chon lai/Gable/Vent]; khong tu ket luan mai khong noc gio.
(defun xsp:geomroof (w lwl lal / mode0 mode g cu rs ans done res force src)
  (setq mode0 (xsp:rmget) mode mode0 g nil cu nil done nil res nil force nil *xsp:vent* nil)
  (while (not done)
    (if (null g)
      (progn
        (setq cu (xsp:cutget))
        (if cu (setq *xsp:cut* nil))                                  ; vi tri cat chi dung 1 lan
        (if (and (null cu) (eq *xsp:bay* 2) *xsp:lastcu*) (setq cu *xsp:lastcu*))   ; [MOI] mai 2: dung lai duong cat cua mai 1
        (if (and (null cu) (or force (= mode0 "AUTO")))
          (setq cu (xsp:askcut)))
        (if (and cu (listp cu) (not (eq *xsp:bay* 2))) (setq *xsp:lastcu* cu))
        (setq force nil)
        (cond
          ((eq cu 'CANCEL)
           (xsp:rtrec nil "FAIL" "CANCEL" nil)
           (princ "\n[PCXSECSPK] Da huy chon vi tri cat - khong ve gi.")
           (setq done T))
          (T
           (setq g (if (and cu (listp cu)) (xsp:geomcut w lwl lal cu) (xsec:geom w lwl lal)))
           (if (null g)
             (progn
               (xsp:rtrec nil "FAIL" "GEOM" nil)
               (princ "\n[PCXSECSPK] Khong dung duoc mat cat tai vi tri da chon (xem ly do o tren).")
(if *xsm:on*
                 (setq done T)    ; tu dong: bo qua ky hieu nay, khong hoi chon tay
                 (progn
               (initget "Chon")
               (if (= (xsec:try 'getkword (list "\nChon lai vi tri cat? [Chon lai] <huy>: ")) "Chon")
                 (setq force T)
                 (setq done T))))))))))
    (if (and g (not done))
      (progn
        (setq rs  (xsp:roofresolve w g mode)
              src (if (= mode0 "AUTO") (if (= mode "AUTO") "AUTO" "MANUAL") "MANUAL"))
        (cond
          ((/= (car rs) "FAIL")
           (setq *xsp:vent* (cadr rs))
           (xsp:rtrec (car rs) src nil (cadddr rs))
           (setq res g done T))
          (T
           (setq *xsp:vent* nil)
           (xsp:rtrec nil "FAIL" (caddr rs) nil)
           (princ (strcat "\n[PCXSECSPK] Khong du du lieu de nhan dien (" (xsp:whytext (caddr rs))
                          "); can chon lai hoac chon thu cong."))
           (setq ans (xsp:askfail))
           (cond
             ((= ans "Chon")  (setq g nil force T mode mode0))
             ((= ans "Gable") (setq mode "GABLE"))
             ((= ans "Vent")  (setq mode "VENT"))
             (T (princ "\n[PCXSECSPK] Da huy - khong ve gi.") (setq done T)))))))
  )
  res
)

;; ---- hinh hoc mai ----
;; chieu cao mai 2 canh (khong noc gio) tai x
(defun xsp:roofy0 (x wd xp h1 h2)
  (if (<= x xp) (+ h1 (* (- h2 h1) (/ x xp))) (+ h1 (* (- h2 h1) (/ (- wd x) (- wd xp)))))
)
;; chieu cao mai that tai x (co noc gio neu *xsp:rf*): noi suy tren cac doan khong thang dung
(defun xsp:rfy (x wd xp h1 h2 / ps a b res)
  (setq ps *xsp:rf*)
  (while (and (cdr ps) (null res))
    (setq a (car ps) b (cadr ps))
    (if (and (> (abs (- (car b) (car a))) 1e-6) (<= (min (car a) (car b)) x) (<= x (max (car a) (car b))))
      (setq res (+ (cadr a) (* (- (cadr b) (cadr a)) (/ (- x (car a)) (- (car b) (car a)))))))
    (setq ps (cdr ps)))
  (if res res (xsp:roofy0 x wd xp h1 h2))
)
;; Dat *xsp:rf* / *xsp:vseg* theo *xsp:vent*. Tra chuoi loi hoac nil
(defun xsp:rfset (wd xp h1 h2 / vw ct cm tp xl xr yl yr el er pk)
  (setq *xsp:rf* nil *xsp:vseg* nil)
  (if *xsp:vent*
    (progn
      (setq vw (car *xsp:vent*) ct (cadr *xsp:vent*) cm (caddr *xsp:vent*) tp (cadddr *xsp:vent*)
            xl (- xp (/ vw 2.0)) xr (+ xp (/ vw 2.0)))
      (cond
        ((<= xl 0.0) "Noc gio rong qua: mep trai vuot ra ngoai chan tuong ben trai")
        ((>= xr wd)  "Noc gio rong qua: mep phai vuot ra ngoai chan tuong ben phai")
        (T
         (setq yl (xsp:roofy0 xl wd xp h1 h2) yr (xsp:roofy0 xr wd xp h1 h2))
         ;; [MOI] che do TU DONG (tp = chieu cao dinh noc gio tu san): mep mai noc gio = dinh - 500 mm
         (if tp
           (setq cm (/ (xsec:fac) 2.0) pk tp el (- tp cm) er (- tp cm))
           (setq el (+ yl ct) er (+ yr ct) pk (+ (/ (+ el er) 2.0) cm)))
         (if (or (<= el yl) (<= er yr))
           "Dinh noc gio qua thap: mep mai noc gio (dinh - 500 mm) khong cao hon mai doc"
           (progn
             (setq *xsp:rf*   (list (list 0.0 h1) (list xl yl) (list xl el) (list xp pk) (list xr er) (list xr yr) (list wd h1))
                   *xsp:vseg* (list xl xr (list (list xl el) (list xp pk)) (list (list xp pk) (list xr er))))
             nil))))))
)
;; duong mai nhieu dinh: 1 LWPOLYLINE lien net (plinegen). pw = cac dinh WCS. Tra ename hoac nil
(defun xsp:mkroofn (pw lay nz / o r)
  (setq o (mapcar '(lambda (q) (trans q 0 nz)) pw))
  (setq r (vl-catch-all-apply 'entmakex
            (list (append
                    (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER") '(370 . -1)
                          '(100 . "AcDbPolyline") (cons 90 (length o)) '(70 . 128) (cons 38 (caddr (car o))))
                    (mapcar '(lambda (q) (cons 10 (list (car q) (cadr q)))) o)
                    (list (cons 210 nz))))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)
;; DIEM VAO (giu cho tuong thich): ve mat cat mai doc co noc gio, GHI DE kieu mai = VENT. vent = (be-rong cao-tuong cao-mai) | (AUTO nil nil dinh)
(defun xsp:runvent (w h1 h2 vent / r)
  (cond
    ((null vent)
     (princ "\n[PCXSECSPK] Chua khai bao du thong so NOC GIO (be rong, cao tuong, cao mai deu phai la so > 0) - khong ve.")
     nil)
    (T
     (setq *xsp:rmode* "VENT" *xsp:vent0* vent)
     (setq r (xsp:run w h1 h2))
     (setq *xsp:rmode* nil *xsp:vent0* nil *xsp:vent* nil *xsp:rf* nil *xsp:vseg* nil)
     r))
)

;; [MAC DINH mm] Moi lan mo PCXSECSPK, "Don vi NHAP chieu cao" luon la mm.
;; Gia tri h1 / h2 da nho tu lan truoc (kem don vi cu) duoc doi sang mm de khong bi hieu sai don vi.
(defun xsp:exec ( / f h1 h2)
  (if (rb:need "PCXSECSPK - Mat cat bo tri ong chinh"
               '(("Wall" "L" "Layer TUONG BAO") ("Apex" "L" "Layer DINH MAI")
                 ("Main" "LM" "Layer ONG CHINH") ("MainRoofD" "ROOFD" "K/c tam ONG CHINH den DINH MAI")))
    (progn
      (kb:load)
      (setq f  (* (xsec:in2m *xsec:iu*) (xsec:fac))
            h1 (* f (rb:num *xsec:h1*))
            h2 (* f (rb:num *xsec:h2*)))
      ;; [MOI] Kieu mai do xsp:geomroof quyet dinh theo vi tri cat (AUTO) hoac ghi de (GABLE / VENT) - dung chung cho DCL, C# va lenh truc tiep
      (setq *xsp:vent* nil)
      (xsm:run *xsec:win* h1 h2)))
)

(defun c:PCXSECSPK ( / r)
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nPCXSECSPK chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (progn
      (setq r (vl-catch-all-apply '(lambda () (command "PCLXSECSPK"))))
      (if (vl-catch-all-error-p r)
        (princ "\nKhong mo duoc giao dien PCXSECSPK. Hay NETLOAD PC_All_UI.dll truoc."))))
  (princ)
)
;;; ============================================================
;;; DAU PHUN TREN MAT CAT (block dong MCDAUPHUN)   tien to xsh: (xu ly; giao dien PCXSETSPK trong DLL)
;;;   Khoa registry RIENG (khong dung khoa rai sprinkler):
;;;     XSpkDist (so > 0, mac dinh 300) + XSpkDistU (mm|cm|m, mac dinh mm) : khoang cach TAM dau phun den mai (do vuong goc doan mai)
;;;     XSpkVisUp / XSpkVisDn : ten visibility state cua MCDAUPHUN cho dau phun HUONG LEN / XUONG (chon tu danh sach doc tu block)
;;;     XSpkRefAng            : (tuy chon) goc truc chuan cua block (do); trong = do tu hinh hoc block
;;;   Huong dau phun nguon tren mat bang = TEN BLOCK dau phun da khai bao (BlkUp / BlkDn, rb:spkname) - quy uoc cua du an.
;;;   Vi tri: chieu truc giao len phuong cat -> x ; tam tren duong thang dung qua x, cach mai d do VUONG GOC doan mai
;;;     => cy = y_mai(x) - d / cos(goc mai).   Xoay = goc doan mai - goc truc chuan cua block (quy ve (-90, 90]).
;;; ============================================================
(setq *xsh:blk* "MCDAUPHUN")
(setq *xsh:hangblk* "MCTYTREO")
(setq *xsh:sel* nil *xsh:skip* nil *xsh:cnt* nil *xsh:coll* 0 *xsh:on* nil)
(setq *xsh:hanginfo* nil *xsh:hmiss* nil *xsh:nhang* 0 *xsh:hskip* nil *xsh:hplaced* nil *xsh:mboxes* nil *xsh:sboxes* nil)

;; (gia-tri don-vi): da khai bao hop le, hoac MAC DINH 300 mm neu chua khai bao gi; nil neu khai bao sai
(defun xsh:distget ( / s u v)
  (setq s (rb:regr "XSpkDist") u (rb:regr "XSpkDistU"))
  (cond
    ((and (null s) (null u)) (list 300.0 "mm"))
    ((and s (member (strcase (if u u "mm") T) '("mm" "cm" "m")) (setq v (kb:elevnum s)) (> v 0.0))
     (list v (strcase (if u u "mm") T))))
)
(defun xsh:distdu ( / e)           ; khoang cach d theo don vi ban ve
  (if (setq e (xsh:distget)) (* (car e) (xsec:in2m (cadr e)) (xsec:fac)))
)
;; khoang cach ty treo doc truc ong nhanh (mac dinh 200 mm)
(defun xsh:hangget ( / s u v)
  (setq s (rb:regr "XSpkHangD") u (rb:regr "XSpkHangDU"))
  (cond
    ((and (null s) (null u)) (list 200.0 "mm"))
    ((and s (member (strcase (if u u "mm") T) '("mm" "cm" "m")) (setq v (kb:elevnum s)) (> v 0.0))
     (list v (strcase (if u u "mm") T))))
)
(defun xsh:hangdu ( / e)
  (if (setq e (xsh:hangget)) (* (car e) (xsec:in2m (cadr e)) (xsec:fac)))
)
;; goc truc chuan khai bao (rad) | nil (tu do) | BAD (khai bao sai)
(defun xsh:refget ( / s v)
  (setq s (rb:regr "XSpkRefAng"))
  (cond ((null s) nil)
        ((setq v (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2)) (* v (/ pi 180.0)))
        (T 'BAD))
)
(defun xsh:norm (a)                ; quy ve (-pi/2, pi/2]
  (while (> a (/ pi 2.0)) (setq a (- a pi)))
  (while (<= a (- (/ pi 2.0))) (setq a (+ a pi)))
  a
)
(defun xsh:lbl (d) (if (= d "UP") "LEN" "XUONG"))

;; Huong dau phun nguon theo TEN BLOCK: "UP" | "DN" | "?" (BlkUp = BlkDn, khong phan biet) | nil (khong phai block dau phun khai bao)
(defun xsh:dir (en / nm up dn)
  (setq nm (strcase (xsh:effname en)) up (rb:spkname "UP") dn (rb:spkname "DN"))
  (cond
    ((and up dn (= (strcase up) (strcase dn)) (pc:laymatch nm (strcase up))) "?")
    ((and up (pc:laymatch nm (strcase up))) "UP")
    ((and dn (pc:laymatch nm (strcase dn))) "DN"))
)

;; ---------------- lay dau phun tu vung quet mat bang ----------------
;; Khong chon tay: lay moi block dau phun da khai bao (BlkUp / BlkDn) co diem chen nam trong vung quet w
;; [MOI] Gom ca dau phun nam TRONG block khac (long nhieu cap): moi dau phun trong block duoc tao 1 INSERT ban sao tam o
;;   toa do ban ve (da nhan phep chen / xoay / ti le cua block cha), xdata PC_NESTH -> cac ham phia sau dung nhu dau phun thuong.
;;   Ban sao tu xoa khi ket thuc lenh (pc:nestclean -> xsh:headclean).
(setq *xsh:hn* nil *xsh:hmemo* nil)

;; nm = TEN HIEU LUC (rb:blkname) - block dong an danh (*U68..) phai doi ve ten block dong goc truoc khi so khop
;; ten hieu luc cua INSERT: chi goi rb:blkname (ActiveX, cham) cho tham chieu an danh *U.. va nho theo ten an danh
(setq *xsh:emem* nil *xsh:xref* nil)
(defun xsh:effname (en / raw hit nm)
  (setq raw (cdr (assoc 2 (entget en))))
  (cond
    ((null raw) nil)
    ((/= (substr raw 1 1) "*") raw)
    ((setq hit (assoc raw *xsh:emem*)) (cdr hit))
    (T (setq nm (rb:blkname en) *xsh:emem* (cons (cons raw nm) *xsh:emem*)) nm))
)
;; block la XREF / phu thuoc XREF? (mac dinh KHONG duyet XREF khi tim dau phun: nhanh hon nhieu; bat bang (setq *xsh:xref* T))
(defun xsh:isxref (bn / r)
  (setq r (tblsearch "BLOCK" bn))
  (and r (/= 0 (logand 28 (if (assoc 70 r) (cdr (assoc 70 r)) 0))))
)
(defun xsh:isspkname (nm / u up dn)
  (setq u (strcase nm) up (rb:spkname "UP") dn (rb:spkname "DN"))
  (or (and up (pc:laymatch u (strcase up)))      ; khop ten, ke ca block trong xref (XREF|TEN, XREF$0$TEN)
      (and dn (pc:laymatch u (strcase dn))))
)

;; dinh nghia block bn co chua (truc tiep / long nhieu cap) block dau phun?
(defun xsh:spkin (bn depth / key rec en ed typ nm res)
  (setq key (strcase bn))
  (cond
    ((> depth 6) nil)
    ((assoc key *xsh:hmemo*) (cdr (assoc key *xsh:hmemo*)))
    ((and (null *xsh:xref*) (xsh:isxref bn)) nil)
    (T
     (setq *xsh:hmemo* (cons (cons key nil) *xsh:hmemo*))
     (if (setq rec (tblobjname "BLOCK" bn))
       (progn
         (setq en (entnext rec))
         (while en
           (setq ed (entget en) typ (cdr (assoc 0 ed)))
           (cond
             ((= typ "ENDBLK") (setq en nil))
             ((= typ "INSERT")
              (setq nm (cdr (assoc 2 ed)))
              (if (or (xsh:isspkname (xsh:effname en)) (xsh:spkin nm (1+ depth))) (setq res T))))
           (if (and en (not res)) (setq en (entnext en)) (setq en nil)))))
     (setq *xsh:hmemo* (cons (cons key res) *xsh:hmemo*))
     res))
)

;; spec con (ins rot sx sy sz base lay) -> spec the gioi, qua spec cua block cha ps
(defun xsh:compose (cs ps)
  (list (pc:xfpt (nth 0 cs) ps)
        (if (< (* (nth 2 ps) (nth 3 ps)) 0.0) (- (nth 1 ps) (nth 1 cs)) (+ (nth 1 ps) (nth 1 cs)))   ; cha lat guong: goc con doi dau
        (* (nth 2 ps) (nth 2 cs)) (* (nth 3 ps) (nth 3 cs)) (* (nth 4 ps) (nth 4 cs))
        (nth 5 cs)
        (if (= (nth 6 cs) "0") (nth 6 ps) (nth 6 cs)))
)

;; tao ban sao tam 1 dau phun trong block tai the gioi (cp = spec the gioi); chi giu neu nam trong vung w va dung la block dau phun
(defun xsh:mkhead (nm cp w / p lay r)
  (setq p (nth 0 cp) lay (nth 6 cp))
  (if (and (<= (nth 0 w) (car p) (nth 2 w)) (<= (nth 1 w) (cadr p) (nth 3 w)))
    (progn
      (if (not (tblsearch "LAYER" lay)) (setq lay "0"))
      (setq r (vl-catch-all-apply 'entmakex
                (list (list '(0 . "INSERT") (cons 8 lay) (cons 2 nm) (cons 10 p)
                            (cons 41 (nth 2 cp)) (cons 42 (nth 3 cp)) (cons 43 (nth 4 cp))
                            (cons 50 (nth 1 cp))
                            (list -3 (list "PC_NESTH" (cons 1040 (getvar "DATE"))))))))
      (if (and r (not (vl-catch-all-error-p r)))
        (if (xsh:dir r)
          (setq *xsh:hn* (cons r *xsh:hn*))
          (vl-catch-all-apply 'entdel (list r))))))
)

;; duyet dinh nghia block bn (da nhan spec the gioi ps), de quy block long
(defun xsh:nestwalk (bn ps depth w / rec en ed typ nm eff cs)
  (if (and (<= depth 6) (setq rec (tblobjname "BLOCK" bn)))
    (progn
      (setq en (entnext rec))
      (while en
        (setq ed (entget en) typ (cdr (assoc 0 ed)))
        (cond
          ((= typ "ENDBLK") (setq en nil))
          ((= typ "INSERT")
           (setq nm (cdr (assoc 2 ed)) eff (xsh:effname en))   ; eff = ten block dong goc neu la tham chieu an danh *U..
           (foreach cs (pc:specs ed)
             (if (xsh:isspkname eff)
               (xsh:mkhead eff (xsh:compose cs ps) w)      ; ban sao dung TEN HIEU LUC (ten khai bao) -> xsh:dir nhan dien duoc
               (if (xsh:spkin nm (1+ depth))
                 (xsh:nestwalk nm (xsh:compose cs ps) (1+ depth) w))))))
        (if en (setq en (entnext en))))))
  T
)

(defun xsh:headclean ( / ss i en)
  (if (setq ss (ssget "X" '((0 . "INSERT") (-3 ("PC_NESTH")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i))
        (if (vl-catch-all-error-p (vl-catch-all-apply 'entdel (list en)))
          (vl-catch-all-apply 'vla-delete (list (vlax-ename->vla-object en)))))))
  (setq *xsh:hn* nil)
  T
)

(defun xsh:nestheads (w / ss i en ed bn ps)
  (setq *xsh:hmemo* nil *xsh:emem* nil)
  (if (and (boundp 'pc:selins) (setq ss (pc:selins w)))
    (progn
      (if (null (tblsearch "APPID" "PC_NESTH")) (regapp "PC_NESTH"))
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i) ed (entget en) bn (cdr (assoc 2 ed)))
        (if (and bn (not (xsh:dir en)) (xsh:spkin bn 0))
          (foreach ps (pc:specs ed)
            (xsh:nestwalk bn ps 0 w))))))
  (if *xsh:hn*
    (princ (strcat "\n[PCXSECSPK] Dau phun nam TRONG block: " (itoa (length *xsh:hn*))
                   " (ban sao tam, tu xoa khi ket thuc lenh).")))
  T
)

(defun xsh:winheads (w / ss i en p res t0)
  (if w
    (progn
      (setq t0 (getvar "MILLISECS"))
      (xsh:headclean)
      (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 410 (getvar "CTAB")))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) i (1+ i)
                  p (trans (cdr (assoc 10 (entget en))) en 0))
            (if (and (<= (nth 0 w) (car p) (nth 2 w)) (<= (nth 1 w) (cadr p) (nth 3 w)) (xsh:dir en))
              (setq res (cons en res))))))
      (setq p (vl-catch-all-apply 'xsh:nestheads (list w)))
      (if (vl-catch-all-error-p p)
        (princ (strcat "\n[PCXSECSPK] LOI khi quet dau phun trong block: " (vl-catch-all-error-message p))))
      (if *xsh:dbgon* (princ (strcat "\n[PCXSECSPK] (chan doan) quet dau phun mat " (itoa (- (getvar "MILLISECS") t0)) " ms")))
      (append (reverse res) (reverse *xsh:hn*))))
)
(defun xsh:seldesc () "tu lay trong vung quet mat bang - chi ve nhanh gap dau tien tai vi tri cat")

;; CHI VE NHANH DIEN HINH (khong ve chong cac hang len nhau). hds = ((x dir ename)...) ; m u = diem + huong phuong cat.
;; Hang = cac dau phun co cung vi tri VUONG GOC phuong cat (lech <= 0.3 m). Lay hang NHIEU dau phun nhat (bang nhau: hang
;; gan giua nhat); them hang khac chi khi khoang x cua no KHONG chong len cac hang da lay (vd nhanh mai ben kia so le).
(defun xsh:rowrange (row / xs)
  (setq xs (mapcar 'car (cadr row)))
  (list (apply 'min xs) (apply 'max xs))
)
(defun xsh:typical (hds m u / tol items it v rows cur v0 best rest r rg used out free n)
  (setq tol (* 0.3 (xsec:fac)))
  (foreach it hds
    (setq v (xsh:headoff (caddr it) m u))
    (setq items (cons (cons v it) items)))
  (setq items (vl-sort items '(lambda (a b) (< (car a) (car b)))))
  (foreach it items
    (if (and cur (<= (- (car it) v0) tol))
      (setq cur (cons (cdr it) cur))
      (progn
        (if cur (setq rows (cons (list v0 cur) rows)))
        (setq v0 (car it) cur (list (cdr it))))))
  (if cur (setq rows (cons (list v0 cur) rows)))
  (if (null rows)
    nil
    (progn
;; [DOI] nhanh GAP DAU TIEN tinh tu vi tri cat theo huong nhin (v = khoang cach, v > 0 la phia nhin toi);
      ;; hang o xa hon chi duoc lay cho phan be rong ma cac hang gan hon chua co nhanh. Hang sau lung mat cat: bo.
      (setq rows (vl-remove-if '(lambda (r) (< (car r) (- tol))) rows)
            rows (vl-sort rows '(lambda (a b) (< (car a) (car b)))))
      (if (null rows)
        (princ "\n[PCXSECSPK] Khong co nhanh nao o phia huong nhin cua vi tri cat."))
      (setq n 0)
      (foreach r rows
        (setq rg (xsh:rowrange r) free T)
        (foreach it used
          (if (and (<= (car rg) (+ (cadr it) tol)) (>= (cadr rg) (- (car it) tol))) (setq free nil)))
        (if free
          (setq used (cons rg used) out (append out (cadr r)) n (1+ n))))
      (princ (strcat "\n[PCXSECSPK] Nhanh gap dau tien tai vi tri cat: ve " (itoa (length out)) " / " (itoa (length hds)) " dau phun ("
                     (itoa n) " / " (itoa (length rows)) " hang, khong ve chong)."))
      (vl-sort out '(lambda (a b) (< (car a) (car b))))))
)
;; khoang cach co dau tu duong cat (m u) toi dau phun, do vuong goc phuong cat
(defun xsh:headoff (en m u / p)
  (setq p (trans (cdr (assoc 10 (entget en))) en 0))
  (xsec:cr u (xsec:sub (list (car p) (cadr p)) m))
)

;; ---------------- thu thap + chieu len mat cat ----------------
;; Tra (hop-le bo-qua): hop-le = ((x dir ename) ...)
(defun xsh:collect (ens m u t1 t2 / ok skip en ed d p tt tolp)
  (setq tolp (xsec:tolp) ok nil skip nil)
  (foreach en ens
    (setq ed (entget en))
    (cond
      ((/= (cdr (assoc 0 ed)) "INSERT") (setq skip (xsp:addskip "doi tuong khong phai block (INSERT)" skip)))
      ((null (setq d (xsh:dir en)))
       (setq skip (xsp:addskip (strcat "block '" (rb:blkname en) "': khong phai block dau phun da khai bao (BlkUp / BlkDn)") skip)))
      ((= d "?")
       (setq skip (xsp:addskip (strcat "block '" (rb:blkname en) "': BlkUp va BlkDn cung ten block - khong xac dinh duoc huong LEN / XUONG") skip)))
      (T
       (setq p (trans (cdr (assoc 10 ed)) en 0)
             tt (xsec:dt u (xsec:sub (list (car p) (cadr p)) m)))
       (if (and (> tt (+ t1 tolp)) (< tt (- t2 tolp)))
         (setq ok (cons (list (- tt t1) d en) ok))
         (setq skip (xsp:addskip (strcat "block '" (rb:blkname en) "': vi tri chieu nam NGOAI 2 chan tuong") skip))))))
  (list (reverse ok) (reverse skip))
)

(defun xsh:dropdir (hds d why)
  (foreach h hds
    (if (= (cadr h) d)
      (setq *xsh:skip* (xsp:addskip (strcat "dau phun huong " (xsh:lbl d) " (block '" (rb:blkname (caddr h)) "'): " why) *xsh:skip*))))
  (vl-remove-if '(lambda (h) (= (cadr h) d)) hds)
)

;; ---------------- doc tu block MCDAUPHUN ----------------

;; Goc TRUC CHUAN cua block (rad, trong he toa do block) ung voi state st: huong cua doan thang DAI NHAT trong phan dang hien
;; (explode ban chen thu -> chi con thuc the dang hien). Nhieu doan dai nhat khac huong -> khong xac dinh (nil . loi)
(defun xsh:axis (st / en obj r objs sg segs bl l best amb o es res ang)
  (setq en (xsp:insn *xsh:blk* '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
  (if (null en)
    (cons nil "khong chen duoc block thu")
    (progn
      (setq obj (vlax-ename->vla-object en))
      (cond
        ((setq r (xsp:setvis obj (strcase st))) (setq res (cons nil r)))
        (T
         (setq r (vl-catch-all-apply 'vla-explode (list obj)))
         (setq objs (if (vl-catch-all-error-p r)
                      nil
                      (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value r))))))
         (if (vl-catch-all-error-p objs) (setq objs nil))
         (setq segs nil)
         (foreach o objs
           (setq es (vl-catch-all-apply 'vlax-vla-object->ename (list o)))
           (if (and es (not (vl-catch-all-error-p es)))
             (progn
               (setq r (vl-catch-all-apply 'xsec:enseg (list es)))
               (if (and r (not (vl-catch-all-error-p r)))
                 (foreach sg (cadr r) (setq segs (cons sg segs)))))))
         (foreach o objs (vl-catch-all-apply 'vla-delete (list o)))
         (setq bl 0.0 best nil)
         (foreach sg segs
           (setq l (distance (car sg) (cadr sg)))
           (if (> l bl) (setq bl l best sg)))
         (cond
           ((null objs) (setq res (cons nil "khong phan ra (explode) duoc block de do truc chuan - khai bao goc trong PCXSETSPK")))
           ((null best) (setq res (cons nil "block khong co doan thang nao de do truc chuan - khai bao goc trong PCXSETSPK")))
           (T
            (setq ang (xsh:norm (atan (- (cadr (cadr best)) (cadr (car best))) (- (car (cadr best)) (car (car best)))))
                  amb nil)
            (foreach sg segs
              (if (>= (distance (car sg) (cadr sg)) (* bl (- 1.0 1e-6)))
                (if (> (abs (xsh:norm (- (atan (- (cadr (cadr sg)) (cadr (car sg))) (- (car (cadr sg)) (car (car sg)))) ang))) 1e-4)
                  (setq amb T))))
            (setq res (if amb
                        (cons nil "truc chuan khong xac dinh duy nhat (nhieu doan dai nhat khac huong) - khai bao goc trong PCXSETSPK")
                        (cons ang nil)))))))
      (vl-catch-all-apply 'entdel (list en))
      res))
)

;; (( off alpha ) . nil) hoac (nil . loi): off = tam hinh hoc so voi diem chen, alpha = goc truc chuan (rad)
(defun xsh:probe (st ref / r pa)
  (setq r (xsp:probeb *xsh:blk* (strcase st)))
  (cond
    ((cdr r) (cons nil (cdr r)))
    (ref (cons (list (car r) ref) nil))
    (T (setq pa (xsh:axis st))
       (if (car pa) (cons (list (car r) (car pa)) nil) (cons nil (cdr pa)))))
)

;; ============================================================
;; [NEW] CUM ONG NHANH + NHANH DN25 + TE tren mat cat (cho moi dau phun MCDAUPHUN)
;;   Ong nhanh = layer DTP_*DN<n> (cung quy uoc np:findlayer o mat bang) voi n trong bang *xsp:odtab* (25..65).
;;   Ong chinh DN100-150 (layer khai bao "Main") van dung block MCONGCHINH nhu cu.
;;   Moi dau phun gan voi doan ong nhanh GAN NHAT tren mat bang (<= 0.1 m; nhieu doan thi lay DN lon nhat).
;;   Chuoi lap rap (theo truc nhanh u = huong tu te toi dau phun): te -- nhanh DN25 (cao brh) -- dau phun.
;;   Ong nhanh chay doc mat cat: 2 duong NGHIENG THEO MAI (goc mai tai dau phun), di qua diem noi te.
;;   Dau phun HUONG LEN: te nam duoi dau phun (u = phap tuyen mai huong len); HUONG XUONG: te nam tren (phia mai).
;;   Te = block TE_DN<DN ong nhanh>: diem chen = giao diem truc ong / truc nhanh; dat theo TAM DIEM TIEP GIAP voi nhanh
;;   (tam canh tren hop bao block khi xoay 0, nhanh huong +Y), khong dat theo tam block.
;;   CO CUOI NHANH = block CO90_DN<DN>: dau phun nam o dau mut tuyen nhanh (ong doc mat cat chi con 1 phia).
;;     2 mieng co nam theo truc X va Y cua block; mieng va giao diem 2 truc do tu hinh hoc block (explode),
;;     khong do duoc thi coi diem chen = giao diem 2 truc.
;;   NOI LEN TU ONG CHINH: tuyen nhanh KET THUC tai ong chinh (<= 0.3 m) -> co CO90_DN o dau nhanh + doan ong DUNG
;;     cung DN / layer xuong den dinh ong chinh. Ong dung THANG DUNG; co 90 do xoay theo ong dung nen mieng phia mai
;;     lech bang goc mai (nguoi dung da chon phuong an nay).
;;   CON THU = block CT_DN<lon>x<nho> tai cho tuyen doi cap ong; dau lon / dau nho tu do tu hinh hoc block.
;;   Ong doc mat cat ve theo CA TUYEN thang hang tren mat bang (ke ca doan khong co dau phun nao gan vao),
;;   va bi CAT tai mat noi cua te / co / con thu.
;; ============================================================
;; bang DN -> duong kinh ngoai (mm). Them DN khac: them cap (DN . OD) vao danh sach.
(setq *xsp:odtab* '((25 . 32.0) (32 . 42.0) (40 . 49.0) (50 . 60.0) (65 . 76.0)))
(setq *xsh:att* nil *xsh:tee* nil *xsh:flip* nil *xsh:seen* nil *xsh:nasm* 0)
(setq *xsh:elb* nil *xsh:red* nil *xsh:mainx* nil *xsh:nred* 0 *xsh:nco* 0 *xsh:rnote* nil)
(setq *xsh:mt* nil *xsh:ey* 0.0 *xsh:nris* 0 *xsh:rdone* nil)
(setq *xsh:nmid* 0 *xsh:ntee* 0 *xsh:grps* nil *xsh:elbk* nil)   ; dem cum noi giua doan / te 2 nhanh doi dien ; cac nhom tuyen ; cache be dai lung co
(defun xsp:odof (dn) (cdr (assoc dn *xsp:odtab*)))
(defun xsp:mm2du (mm) (* mm (/ (xsec:fac) 1000.0)))

;; DN (so) o cuoi ten layer dang DTP_*DN<n>; khac -> nil
(defun xsp:bdnof (lay / s i digs)
  (setq s (strcase lay) i (strlen s) digs "")
  (while (and (> i 0) (<= 48 (ascii (substr s i 1)) 57))
    (setq digs (strcat (substr s i 1) digs) i (1- i)))
  (if (and (/= digs "") (>= i 2) (= (substr s (1- i) 2) "DN") (wcmatch s "DTP_*"))
    (atoi digs))
)
;; (layer-ong-nhanh-trong-bang  layer-DN-ngoai-bang) ; bo qua cac layer ong chinh da khai bao (mls)
(defun xsp:blayers (mls / rec nm dn ok unk up)
  (setq up (mapcar 'strcase mls) rec (tblnext "LAYER" T))
  (while rec
    (setq nm (cdr (assoc 2 rec)))
    (if (and (not (member (strcase nm) up)) (setq dn (xsp:bdnof nm)))
      (if (xsp:odof dn) (setq ok (cons nm ok)) (setq unk (cons nm unk))))
    (setq rec (tblnext "LAYER")))
  (list (reverse ok) (reverse unk))
)
(defun xsp:lay25 (dflt / rec nm found)
  (setq rec (tblnext "LAYER" T))
  (while (and rec (not found))
    (setq nm (cdr (assoc 2 rec)))
    (if (equal (xsp:bdnof nm) 25) (setq found nm))
    (setq rec (tblnext "LAYER")))
  (if found found dflt)
)

;; chieu cao nhanh DN25: registry XSpkBrH (so > 0) + XSpkBrHU (mm|cm|m), mac dinh 25 mm
(defun xsh:brget ( / s u v)
  (setq s (rb:regr "XSpkBrH") u (rb:regr "XSpkBrHU"))
  (cond
    ((and (null s) (null u)) (list 25.0 "mm"))
    ((and s (member (strcase (if u u "mm") T) '("mm" "cm" "m")) (setq v (kb:elevnum s)) (> v 0.0))
     (list v (strcase (if u u "mm") T))))
)
(defun xsh:brdu ( / e) (if (setq e (xsh:brget)) (* (car e) (xsec:in2m (cadr e)) (xsec:fac))))

;; (W H) cua MCDAUPHUN o state st, ti le 1
(defun xsh:wh (st / en obj bb res)
  (if (setq en (xsp:insn *xsh:blk* '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq obj (vlax-ename->vla-object en))
      (if (null (xsp:setvis obj (strcase st)))
        (if (setq bb (xsp:bbox en))
          (setq res (list (abs (- (car (cadr bb)) (car (car bb)))) (abs (- (cadr (cadr bb)) (cadr (car bb))))))))
      (vl-catch-all-apply 'entdel (list en))))
  res
)

;; ---------------- tuyen ong nhanh chay doc mat cat ----------------
;; doan q = (a b dn lay) thang hang voi duong qua a0, huong don vi d (lech <= tol, goc <= ~0.6 do)
(defun xsh:online (q a0 d tol / v)
  (and (setq v (xsec:uv (xsec:sub (cadr q) (car q))))
       (< (abs (xsec:cr d v)) 0.01)
       (<= (abs (xsec:cr d (xsec:sub (car q) a0))) tol)
       (<= (abs (xsec:cr d (xsec:sub (cadr q) a0))) tol))
)
;; ivs = ((lo hi dn lay)...) da sap theo lo -> cum lien tuc (khe <= gap) chua vi tri x (dung sai tol)
(defun xsh:chain (ivs x gap tol / cur hi res iv take)
  (setq cur nil hi nil res nil
        take (function (lambda ( / lo)
               (if cur
                 (progn
                   (setq lo (apply 'min (mapcar 'car cur)))
                   (if (and (null res) (>= x (- lo tol)) (<= x (+ hi tol))) (setq res (reverse cur))))))))
  (foreach iv ivs
    (if (and cur (<= (car iv) (+ hi gap)))
      (setq cur (cons iv cur) hi (max hi (cadr iv)))
      (progn (apply take nil) (setq cur (list iv) hi (cadr iv)))))
  (apply take nil)
  res
)
;; Cac doan chong / noi nhau -> day khuc LIEN TUC ((lo hi dn lay)...): cho chong lay DN lon nhat, khe nho chia doi,
;; 2 khuc lien nhau cung DN gop lam 1
(defun xsh:pieces (ivs tol / bs b a mid best iv raw out p prev)
  (foreach iv ivs (setq bs (cons (car iv) (cons (cadr iv) bs))))
  (setq bs (vl-sort bs '<) a (car bs))
  (foreach b (cdr bs)
    (if (> (- b a) tol)
      (progn
        (setq mid (/ (+ a b) 2.0) best nil)
        (foreach iv ivs
          (if (and (<= (car iv) mid) (>= (cadr iv) mid) (or (null best) (> (caddr iv) (caddr best))))
            (setq best iv)))
        (if best (setq raw (cons (list a b (caddr best) (cadddr best)) raw)))
        (setq a b))))
  (foreach p (reverse raw)
    (cond
      ((null prev) (setq prev p))
      (T
       (if (> (- (car p) (cadr prev)) tol)
         (progn
           (setq mid (/ (+ (cadr prev) (car p)) 2.0))
           (setq prev (list (car prev) mid (caddr prev) (cadddr prev))
                 p (list mid (cadr p) (caddr p) (cadddr p)))))
       (if (= (caddr p) (caddr prev))
         (setq prev (list (car prev) (cadr p) (caddr prev) (cadddr prev)))
         (setq out (cons prev out)
               prev (list (cadr prev) (cadr p) (caddr p) (cadddr p)))))))
  (if prev (setq out (cons prev out)))
  (reverse out)
)
;; Tuyen (day khuc, toa do x tren mat cat) chua doan best; x = vi tri chieu cua dau phun
(defun xsh:mkrun (lst best x m u t1 / a0 d q ta tb ivs ch)
  (setq a0 (car best) d (xsec:uv (xsec:sub (cadr best) a0)))
  (foreach q lst
    (if (xsh:online q a0 d (* 0.05 (xsec:fac)))
      (progn
        (setq ta (- (xsec:dt u (xsec:sub (car q) m)) t1) tb (- (xsec:dt u (xsec:sub (cadr q) m)) t1))
        (setq ivs (cons (list (min ta tb) (max ta tb) (caddr q) (cadddr q)) ivs)))))
  (setq ivs (vl-sort ivs '(lambda (p r) (< (car p) (car r)))))
  (setq ch (xsh:chain ivs x (* 0.3 (xsec:fac)) (* 0.1 (xsec:fac))))
  (if (null ch)
    (progn
      (setq ta (- (xsec:dt u (xsec:sub (car best) m)) t1) tb (- (xsec:dt u (xsec:sub (cadr best) m)) t1))
      (setq ch (list (list (min ta tb) (max ta tb) (caddr best) (cadddr best))))))
  (xsh:pieces ch (xsec:tolg))
)
;; mirror tuyen khi "Lat"
(defun xsh:mirror (run wd)
  (reverse (mapcar '(lambda (p) (list (- wd (cadr p)) (- wd (car p)) (caddr p) (cadddr p))) run))
)
;; dau phun tai x co o dau mut tuyen? "L" = khong con ong ben trai | "R" = khong con ong ben phai | nil = giua tuyen
(defun xsh:endside (run x / tol l r)
  (setq tol (* 0.1 (xsec:fac))
        l (<= (- x (car (car run))) tol)
        r (<= (- (cadr (last run)) x) tol))
  (cond ((and l (not r)) "L") ((and r (not l)) "R"))
)
(defun xsh:nearmain (x mains)
  (vl-some '(lambda (v) (<= (abs (- v x)) (* 0.15 (xsec:fac)))) mains)
)
(defun xsh:ctname (a b) (strcat "CT_DN" (itoa (max a b)) "x" (itoa (min a b))))

;; ---------------- doc hinh hoc co / con thu ----------------
;; (cx ymax rong cao xmin xmax ymin) cua block o xoay 0, ti le 1, hoac nil
(defun xsh:blkbox (bn / en bb)
  (if (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq bb (xsp:bbox en))
      (vl-catch-all-apply 'entdel (list en))
      bb))
)
;; dau mut cac doan thang cua block bn (xoay 0, ti le 1)
(defun xsh:blkpts (bn / en pts)
  (if (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq pts (vl-catch-all-apply 'xsh:objpts (list (vlax-ename->vla-object en) 0)))
      (vl-catch-all-apply 'entdel (list en))
      (if (not (vl-catch-all-error-p pts)) pts)))
)
;; tim 2 mieng co tu dau mut doan thang: thu 4 goc phan tu, chon goc co "lung co" cach truc dung nua be rong mieng.
;; Tra (sx sy lx ly ax ay): (ax ay) = giao diem 2 truc trong toa do block ; hoac nil neu khong khop.
;; 2 lung co doi xung co the cung khop: uu tien goc co giao diem truc trung diem chen, roi den goc co mieng rong hon.
(defun xsh:elbfaces (pts / x0 x1 y0 y1 sx sy fx fy ax ay lx ly sc cand best bw amb dim)
  (if (>= (length pts) 4)
    (progn
      (setq x0 (apply 'min (mapcar 'car pts)) x1 (apply 'max (mapcar 'car pts))
            y0 (apply 'min (mapcar 'cadr pts)) y1 (apply 'max (mapcar 'cadr pts))
            dim (max (- x1 x0) (- y1 y0)) cand nil)
      (foreach sx '(1.0 -1.0)
        (foreach sy '(1.0 -1.0)
          (setq fx (xsh:endface pts 0 (> sx 0.0)) fy (xsh:endface pts 1 (> sy 0.0))
                ay (caddr fx) ax (caddr fy)
                lx (* sx (- (car fx) ax)) ly (* sy (- (car fy) ay))
                sc (+ (abs (- (* sx (- ax (if (> sx 0.0) x0 x1))) (/ (cadr fy) 2.0)))
                      (abs (- (* sy (- ay (if (> sy 0.0) y0 y1))) (/ (cadr fx) 2.0)))))
          (if (and (> (cadr fx) (* 0.2 dim)) (> (cadr fy) (* 0.2 dim)) (> lx (* 0.2 dim)) (> ly (* 0.2 dim)) (< sc (* 0.08 dim)))
            (setq cand (cons (list (+ (cadr fx) (cadr fy)) (list sx sy lx ly ax ay)) cand)))))
      (foreach c cand                                      ; 1) giao diem truc trung diem chen
        (if (and (<= (abs (nth 4 (cadr c))) (* 0.03 dim)) (<= (abs (nth 5 (cadr c))) (* 0.03 dim)))
          (setq best (cadr c))))
      (if (null best)                                      ; 2) mieng rong hon han
        (progn
          (setq bw 0.0)
          (foreach c cand (if (> (car c) bw) (setq bw (car c) best (cadr c))))
          (foreach c cand
            (if (and (not (equal (cadr c) best)) (> (car c) (* 0.97 bw))) (setq amb T)))
          (if amb (setq best nil))))
      best))
)
;; co: (sx sy lx ly ax ay) ; uu tien do tu hinh hoc, khong duoc thi theo hop bao voi diem chen = giao diem 2 truc
(defun xsh:elbinfo (bn / bb x0 x1 y0 y1 w h r)
  (cond
    ((setq r (xsh:elbfaces (xsh:blkpts bn))) r)
    ((setq bb (xsh:blkbox bn))
     (setq x0 (car (car bb)) y0 (cadr (car bb)) x1 (car (cadr bb)) y1 (cadr (cadr bb))
           w (- x1 x0) h (- y1 y0))
     (if (and (> w (xsec:tolp)) (> h (xsec:tolp))
              (> (abs (+ x0 x1)) (* 0.02 w)) (> (abs (+ y0 y1)) (* 0.02 h))
              (< x0 (* -0.02 w)) (> x1 (* 0.02 w)) (< y0 (* -0.02 h)) (> y1 (* 0.02 h)))   ; diem chen khong duoc nam o mep
       (progn
         (princ (strcat "\n[PCXSECSPK] CANH BAO: block " bn ": khong do duoc 2 mieng co tu hinh hoc - coi diem chen la giao diem 2 truc, hay kiem tra."))
         (list (if (> (+ x0 x1) 0.0) 1.0 -1.0)
               (if (> (+ y0 y1) 0.0) 1.0 -1.0)
               (if (> (+ x0 x1) 0.0) x1 (- x0))
               (if (> (+ y0 y1) 0.0) y1 (- y0))
               0.0 0.0)))))
)
;; diem chen block co sao cho giao diem 2 truc trung (jx jy), voi xoay rt va ti le kx ky
(defun xsh:elbins (jx jy rt kx ky info / px py)
  (setq px (* kx (nth 4 info)) py (* ky (nth 5 info)))
  (list (- jx (- (* px (cos rt)) (* py (sin rt))))
        (- jy (+ (* px (sin rt)) (* py (cos rt)))))
)

;; ---------------- noi tu ong chinh len dau nhanh ----------------
;; tuyen run ket thuc tai ong chinh x = mx? +1 = nhanh di sang phai tu ong chinh ; -1 = sang trai ; nil
(defun xsh:mainend (run mx / tol lo hi)
  (setq tol (* 0.3 (xsec:fac)) lo (car (car run)) hi (cadr (last run)))
  (cond
    ((and (<= (abs (- lo mx)) tol) (> hi (+ mx tol))) 1.0)
    ((and (<= (abs (- hi mx)) tol) (< lo (- mx tol))) -1.0))
)
;; cac hinh tron / cung (cx cy r) trong block (de quy block long, bo thuc the an)
(defun xsh:circles (obj depth / r objs o es ed res c)
  (setq r (vl-catch-all-apply 'vla-explode (list obj)))
  (if (not (vl-catch-all-error-p r))
    (progn
      (setq objs (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value r)))))
      (if (vl-catch-all-error-p objs) (setq objs nil))
      (foreach o objs
        (setq es (vl-catch-all-apply 'vlax-vla-object->ename (list o)))
        (if (and es (not (vl-catch-all-error-p es)))
          (progn
            (setq ed (entget es))
            (cond
              ((equal (cdr (assoc 60 ed)) 1))
              ((= (cdr (assoc 0 ed)) "INSERT")
               (if (< depth 4) (setq res (append (xsh:circles o (1+ depth)) res))))
              ((member (cdr (assoc 0 ed)) '("CIRCLE" "ARC"))
               (setq c (trans (cdr (assoc 10 ed)) es 0)
                     res (cons (list (car c) (cadr c) (cdr (assoc 40 ed))) res)))))))
      (foreach o objs (vl-catch-all-apply 'vla-delete (list o)))))
  res
)
;; mat tren ong chinh so voi TAM HOP BAO block MCONGCHINH o state dn:
;;   ("C" dx dy R) = tam + ban kinh hinh tron lon nhat ; ("B" 0 dytop) = khong co hinh tron, dung mep tren hop bao ; nil
(defun xsh:maintop (dn / en obj bb cs best c mx my res)
  (if (setq en (xsp:insn *xsp:blk* '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq obj (vlax-ename->vla-object en))
      (if (and (null (xsp:setvis obj dn)) (setq bb (xsp:bbox en)))
        (progn
          (setq mx (/ (+ (car (car bb)) (car (cadr bb))) 2.0) my (/ (+ (cadr (car bb)) (cadr (cadr bb))) 2.0)
                cs (vl-catch-all-apply 'xsh:circles (list obj 0)))
          (if (vl-catch-all-error-p cs) (setq cs nil))
          (foreach c cs (if (or (null best) (> (caddr c) (caddr best))) (setq best c)))
          (setq res (if best
                      (list "C" (- (car best) mx) (- (cadr best) my) (caddr best))
                      (list "B" 0.0 (- (cadr (cadr bb)) my))))))
      (vl-catch-all-apply 'entdel (list en))))
  res
)
(defun xsh:rnote (txt)
  (if (not (member txt *xsh:rnote*)) (setq *xsh:rnote* (cons txt *xsh:rnote*)))
  nil
)
;; Noi dau nhanh cua 1 tuyen voi ong chinh. mt = ((x top)...) ; allruns = moi tuyen tren mat cat
;; occ = khoang x da bi phu kien dau phun chiem. Tra (T fit . enames) | (T nil) = khong noi | nil = loi ve (da xoa)
(defun xsh:riser (pt run xa xb left xp jx jy tp fits mt allruns ux uy nz / m mx s opp r p dn lay bn info top cx jyy lx ly kx ky fa fb od r2 ybot ytop yb made hit f)
  (foreach m mt
    (setq mx (car m))
    (if (and (null hit) (eq left (<= mx xp)) (setq s (xsh:mainend run mx)))
      (setq hit m)))
  (cond
    ((null hit) (list T nil))
    (T
     (setq mx (car hit) top (cadr hit) s (xsh:mainend run mx))
     (foreach r allruns (if (equal (xsh:mainend r mx) (- s)) (setq opp T)))
     (setq p (if (> s 0.0) (car run) (last run)) dn (caddr p) lay (cadddr p)
           bn (strcat "CO90_DN" (itoa dn)) info (cdr (assoc dn *xsh:elb*)))
     (cond
       (opp (xsh:teejoin pt run s hit left jx jy tp fits dn lay ux uy nz))   ; 2 nhanh doi dien cung ket thuc tai ong chinh -> te (hoac ghi ly do, khong tu chen co thay te)
       ((or (null info) (null top)) (xsh:rnote (strcat bn ": thieu du lieu co / ong chinh - chua noi")) (list T nil))
       (T
        (setq cx (+ mx (cadr top)) lx (nth 2 info) ly (nth 3 info)
              ;; truc nhanh di qua tam mieng ngang cua co
              jyy (+ jy (* (- (+ cx (* s lx)) jx) tp))
              kx (* s (nth 0 info)) ky (- (nth 1 info))        ; mieng X -> ve phia nhanh, mieng Y -> xuong
              od (xsp:mm2du (xsp:odof dn)) r2 (/ od 2.0)
              ytop (- jyy ly)
              ybot (+ (nth 2 hit) (caddr top))   ; [DOI] cao do tam ong chinh nay (dinh mai - khoang cach) + do cao dau tren cua block
              yb (if (and (= (car top) "C") (> (nth 3 top) r2))
                   (+ ybot (sqrt (- (* (nth 3 top) (nth 3 top)) (* r2 r2))))   ; dau ong nam tren vong ong chinh
                   ybot))
        (if (> s 0.0) (setq fa -1e30 fb (+ cx (* s lx))) (setq fa (+ cx (* s lx)) fb 1e30))
        (foreach f fits
          (if (and (< (max fa -1e29) (nth 16 f)) (> (min fb 1e29) (nth 15 f))) (setq opp T)))
        (cond
          (opp (xsh:rnote (strcat bn ": phu kien dau phun chiem cho dau nhanh sat ong chinh - chua noi")) (list T nil))
          ((<= (- ytop yb) (xsec:tolg)) (xsh:rnote (strcat bn ": dau nhanh khong cao hon ong chinh du de dat co + ong dung - chua noi")) (list T nil))
          (T
           (if (= (car top) "B") (xsh:rnote "block MCONGCHINH khong co hinh tron: ong dung ket thuc tai mep tren hop bao block - hay kiem tra"))
           (setq f (list (list cx jyy) nil nil nil nil nil lay "L" run dn nil nil bn kx ky fa fb "CO" left))
           (if (vl-some '(lambda (q) (equal q (list cx jyy dn) (* 10.0 (xsec:tolg)))) *xsh:rdone*)
             (list T f)                                        ; co nay da ve roi
             (progn
               (setq made (xsh:rdraw pt bn lay (xsh:elbins cx jyy 0.0 kx ky info) 0.0 kx ky cx ytop yb r2 ux uy nz 0.0))
               (if made
                 (progn (setq *xsh:rdone* (cons (list cx jyy dn) *xsh:rdone*) *xsh:nris* (1+ *xsh:nris*))
                        (cons T (cons f made)))
                 (progn (princ (strcat "\n[PCXSECSPK] LOI: khong chen duoc " bn " / ong dung tai ong chinh."))
                        nil))))))))))
)
;; ---------------- noi ong chinh vao GIUA doan nhanh / te cho 2 nhanh doi dien ----------------
;; Ve 1 cum noi: block bn chen o ins (xoay rt, ti le kx ky) + 2 net ong dung cx +/- r2 tu yb (dinh ong chinh) len ytop. Tra list ename | nil (loi, da xoa)
(defun xsh:rdraw (pt bn lay ins rt kx ky cx ytop yb r2 ux uy nz ph / made ok e sg)
  (setq made nil ok T)
  (if (setq e (xsh:put bn pt (car ins) (cadr ins) rt ux uy nz lay kx ky))
    (setq made (cons e made))
    (setq ok nil))
  (foreach sg (list 1.0 -1.0)
    (if ok
      (if (setq e (xsh:pladd (xsec:mkline (xsec:u2w pt (+ cx (* sg r2 (cos ph))) yb) (xsec:u2w pt (+ cx (* sg r2 (cos ph))) (+ ytop (* sg r2 (sin ph)))) (xsec:flay lay))))   ; mep thang dung cham dung 2 mep mieng nhanh (mieng nghieng goc ph): khong ho, khong du
        (setq made (cons e made))
        (setq ok nil))))
  (if ok
    made
    (progn (foreach e made (vl-catch-all-apply 'entdel (list e))) nil))
)
;; thong tin co CO90_DN<dn>: lay tu *xsh:elb* (da doc o buoc kiem tra), chua co thi doc them (DN chi xuat hien o giua doan nhanh).
;; Thieu block / khong doc duoc hinh hoc -> nil + ghi ly do (khong bao gio tu dat kich thuoc)
(defun xsh:elbget (dn / bn info)
  (setq bn (strcat "CO90_DN" (itoa dn)))
  (cond
    ((cdr (assoc dn *xsh:elb*)))
    ((not (xlib:need bn)) (xsh:rnote (strcat bn ": thieu block co (" (xlib:why) ") - chua noi ong chinh vao giua doan nhanh")) nil)
    ((setq info (xsh:elbinfo bn)) (setq *xsh:elb* (cons (cons dn info) *xsh:elb*)) info)
    (T (xsh:rnote (strcat bn ": khong xac dinh duoc 2 mieng co tu hinh hoc block - chua noi")) nil))
)
;; be dai tu giao diem 2 truc cua co den mep SAU (phia doi dien mieng ngang) theo hop bao block, nil neu khong doc duoc
(defun xsh:elbback (dn info / pr bb b)
  (if (setq pr (assoc dn *xsh:elbk*))
    (cdr pr)
    (progn
      (if (setq bb (xsh:blkbox (strcat "CO90_DN" (itoa dn))))
        (progn
          (setq b (if (> (nth 0 info) 0.0)
                    (- (nth 4 info) (car (car bb)))
                    (- (car (cadr bb)) (nth 4 info))))
          (if (<= b (xsec:tolp)) (setq b nil))))
      (setq *xsh:elbk* (cons (cons dn b) *xsh:elbk*))
      b))
)
;; thong tin te TE_DN<dn> (tcx dy rong cao): tu *xsh:tee* hoac doc them; nil + ly do neu thieu / khong doc duoc
(defun xsh:teeget (dn / bn info)
  (setq bn (strcat "TE_DN" (itoa dn)))
  (cond
    ((cdr (assoc dn *xsh:tee*)))
    ((not (xlib:need bn)) (xsh:rnote (strcat bn ": thieu block te (" (xlib:why) ") - chua noi 2 nhanh doi dien vao ong chinh")) nil)
    ((and (setq info (xsh:teeinfo bn)) (> (cadr info) (xsec:tolp)))
     (setq *xsh:tee* (cons (cons dn info) *xsh:tee*))
     info)
    (T (xsh:rnote (strcat bn ": khong doc duoc hinh hoc block te (canh tren hop bao phai nam phia +Y cua diem chen) - chua noi")) nil))
)
;; khuc cua tuyen chua hoanh do mx khi mx nam TRONG tuyen (cach 2 dau mut > 0.3 m: sat dau mut la viec cua xsh:riser), nil neu khong
(defun xsh:midpiece (run mx / tol res p)
  (setq tol (* 0.3 (xsec:fac)))
  (if (and (> mx (+ (car (car run)) tol)) (< mx (- (cadr (last run)) tol)))
    (foreach p run
      (if (and (null res) (>= mx (car p)) (<= mx (cadr p))) (setq res p))))
  res
)
;; 1 vi tri ong chinh nam giua khuc p. m = (x top mainy). Tra nil (loi ve, da xoa) | (nil) bo qua (da ghi ly do) | (fit enames)
;; Ong nhanh chay tiep 2 phia -> TE TE_DN<DN> (nhanh huong xuong, xoay 180 do) dat tai giao diem truc nhanh x ong chinh + ong dung.
;; Ong nhanh bi cat theo khoang chiem thuc cua block te [cx - rong/2, cx + rong/2], 2 doan noi khit vao 2 mat te.
(defun xsh:midone (pt run xa xb left jx jy tp fits m p ux uy nz / ph cxr tol mx top dn lay bn tee tcx dyt tw od r2 cx jyy ybot ytop yb lo hi f made)
  (setq tol (xsec:tolg) mx (car m) top (cadr m) dn (caddr p) lay (cadddr p) bn (strcat "TE_DN" (itoa dn)))
  (cond
    ((null (xsp:odof dn))
     (xsh:rnote (strcat "ong chinh giao giua doan nhanh: khong xac dinh duoc DN (layer " lay ")")) (list nil))
    ((null top)
     (xsh:rnote (strcat bn ": khong doc duoc hinh hoc block MCONGCHINH - chua noi ong chinh vao giua doan nhanh")) (list nil))
    ((null (setq tee (xsh:teeget dn))) (list nil))          ; da ghi ten block te thieu / khong doc duoc
    (T
     (setq tcx (car tee) dyt (cadr tee) tw (nth 2 tee) cx (+ mx (cadr top))
           ph (atan tp) cxr (+ cx (* dyt (sin ph)))
           jyy (+ jy (* (- cx jx) tp))                      ; giao diem truc nhanh x ong chinh
           od (xsp:mm2du (xsp:odof dn)) r2 (/ od 2.0)
           ybot (+ (nth 2 m) (caddr top))
           yb (if (and (= (car top) "C") (> (nth 3 top) r2))
                (+ ybot (sqrt (- (* (nth 3 top) (nth 3 top)) (* r2 r2))))
                ybot)
           ytop (- jyy (* dyt (cos ph)))
           lo (- cx (* (/ tw 2.0) (cos ph))) hi (+ cx (* (/ tw 2.0) (cos ph))))
     (cond
       ((or (< lo (- (max (car p) xa) tol)) (> hi (+ (min (cadr p) xb) tol))
            (vl-some '(lambda (q) (and (< lo (nth 16 q)) (> hi (nth 15 q)))) fits))
        (xsh:rnote (strcat bn ": khong du khoang trong tren doan nhanh de dat te + ong dung tai ong chinh giua doan (sat dau nhanh / doi cap ong / phu kien dau phun / tuong) - chua noi"))
        (list nil))
       ((<= (- ytop yb) tol)
        (xsh:rnote (strcat bn ": ong nhanh khong cao hon ong chinh du de dat te + ong dung (giao giua doan) - chua noi"))
        (list nil))
       (T
        (setq f (list (list cx jyy) nil nil nil nil nil lay "L" run dn nil nil bn 1.0 1.0 lo hi "TEM" left))
        (if (vl-some '(lambda (q) (equal q (list cx jyy dn) (* 10.0 tol))) *xsh:rdone*)
          (list f nil)                                      ; cum nay da ve (cung giao diem thuc)
          (progn
            (setq made (xsh:rdraw pt bn lay (list (+ cx (* tcx (cos ph))) (+ jyy (* tcx (sin ph)))) (+ ph pi) 1.0 1.0 cxr ytop yb r2 ux uy nz ph))
            (if made
              (progn (setq *xsh:rdone* (cons (list cx jyy dn) *xsh:rdone*) *xsh:nmid* (1+ *xsh:nmid*))
                     (list f made))
              (progn (princ (strcat "\n[PCXSECSPK] LOI: khong chen duoc " bn " / ong dung tai ong chinh giua doan nhanh."))
                     nil))))))))
)
;; Tat ca ong chinh nam giua 1 tuyen (cung phia dinh mai). Tra (T fits-moi . enames) | nil (loi, da xoa)
(defun xsh:midriser (pt run xa xb left xp jx jy tp fits mt ux uy nz / m mx p r newf made ok seen sm tol)
  (setq ok T tol (* 10.0 (xsec:tolg)))
  (foreach m mt
    (setq mx (car m))
    (if (and ok (eq left (<= mx xp)) (setq p (xsh:midpiece run mx)))
      (if (setq sm (vl-some '(lambda (q) (if (<= (abs (- (car q) mx)) tol) q)) seen))
        (if (> (abs (- (cdr sm) (nth 2 m))) tol)
          (xsh:rnote "nhieu ong chinh trung hoanh do nhung khac cao do tren mat cat - chi noi 1 cum tai giao diem do, hay kiem tra"))
        (progn
          (setq seen (cons (cons mx (nth 2 m)) seen)
                r (xsh:midone pt run xa xb left jx jy tp (append fits newf) m p ux uy nz))
          (cond
            ((null r) (setq ok nil))
            ((car r) (setq newf (cons (car r) newf) made (append (cadr r) made))))))))
  (if ok
    (cons T (cons (reverse newf) made))
    (progn (foreach r made (vl-catch-all-apply 'entdel (list r))) nil))
)
;; 2 nhanh doi dien cung ket thuc tai 1 ong chinh -> te TE_DN<dn> (nhanh xuong, xoay 180 do) + ong dung. s = huong nhanh nay tu ong chinh.
;; Chi ve khi: cung phia dinh mai, cung DN, cung truc, co block te doc duoc hinh hoc, du cao do, khong vuong phu kien. Con lai: ghi ly do, bo qua
;; (khong chen co thay te). Tra giong xsh:riser: nil (loi ve) | (T nil) bo qua | (T fit) da ve boi nhanh doi dien | (T fit . enames)
(defun xsh:teejoin (pt run s hit left jx jy tp fits dn lay ux uy nz / ph cxr tol og gg p2 tee bn tcx dyt tw mx top cx a0b tpb ya yb2 jyy od r2 ybot ytop yb lo hi f made fa fb)
  (setq tol (xsec:tolg) mx (car hit) top (cadr hit) bn (strcat "TE_DN" (itoa dn)))
  (foreach gg *xsh:grps*
    (if (and (null og) (equal (xsh:mainend (car gg) mx) (- s))) (setq og gg)))
  (cond
    ((null og)
     (xsh:rnote "2 nhanh doi dien tai ong chinh: khong xac dinh duoc nhanh con lai - chua noi") (list T nil))
    ((not (eq (cadr og) left))
     (xsh:rnote "2 nhanh doi dien tai ong chinh nam 2 phia dinh mai khac nhau - can te, chua noi") (list T nil))
    (T
     (setq p2 (if (> s 0.0) (last (car og)) (car (car og))))
     (cond
       ((/= (caddr p2) dn)
        (xsh:rnote (strcat "2 nhanh doi dien tai ong chinh khac DN (DN" (itoa dn) " / DN" (itoa (caddr p2)) ") - can te giam, chua co cau hinh nay - chua noi"))
        (list T nil))
       ((null (xsp:odof dn))
        (xsh:rnote (strcat "2 nhanh doi dien tai ong chinh: khong xac dinh duoc DN (layer " lay ")")) (list T nil))
       ((null top)
        (xsh:rnote (strcat bn ": khong doc duoc hinh hoc block MCONGCHINH - chua noi 2 nhanh doi dien")) (list T nil))
       ((null (setq tee (xsh:teeget dn))) (list T nil))        ; da ghi ten block thieu
       (T
        (setq tcx (car tee) dyt (cadr tee) tw (nth 2 tee) cx (+ mx (cadr top))
           ph (atan tp) cxr (+ cx (* dyt (sin ph)))
              a0b (car (cadddr og)) tpb (/ (sin (nth 11 a0b)) (cos (nth 11 a0b)))
              ya (+ jy (* (- cx jx) tp))
              yb2 (+ (cadr (car a0b)) (* (- cx (car (car a0b))) tpb))
              od (xsp:mm2du (xsp:odof dn)) r2 (/ od 2.0))
        (cond
          ((> (abs (- ya yb2)) (max (* 10.0 tol) (* 0.25 od)))
           (xsh:rnote (strcat bn ": 2 nhanh doi dien khong cung truc (lech " (rtos (abs (- ya yb2)) 2 1) " " *rb:un* ") - chua noi"))
           (list T nil))
          (T
           (setq jyy (/ (+ ya yb2) 2.0)
                 ybot (+ (nth 2 hit) (caddr top))
                 yb (if (and (= (car top) "C") (> (nth 3 top) r2))
                      (+ ybot (sqrt (- (* (nth 3 top) (nth 3 top)) (* r2 r2))))
                      ybot)
                 ytop (- jyy (* dyt (cos ph)))
                 lo (- cx (* (/ tw 2.0) (cos ph))) hi (+ cx (* (/ tw 2.0) (cos ph))))
           (if (> s 0.0) (setq fa -1e30 fb hi) (setq fa lo fb 1e30))
           (setq f (list (list cx jyy) nil nil nil nil nil lay "L" run dn nil nil bn 1.0 1.0 fa fb "TEJ" left))
           (cond
             ((<= (- ytop yb) tol)
              (xsh:rnote (strcat bn ": dau nhanh khong cao hon ong chinh du de dat te + ong dung - chua noi")) (list T nil))
             ((vl-some '(lambda (q) (and (< lo (nth 16 q)) (> hi (nth 15 q)))) (append fits (cadddr og)))
              (xsh:rnote (strcat bn ": phu kien dau phun chiem cho dau nhanh sat ong chinh - chua noi te")) (list T nil))
             ((vl-some '(lambda (q) (equal q (list cx jyy dn) (* 10.0 tol))) *xsh:rdone*)
              (list T f))                                    ; te nay da ve (boi nhanh doi dien)
             (T
              ;; te xoay theo goc doc ong nhanh (+ 180 do): truc te trung truc ong, nhanh (+Y) vuong goc mai huong xuong; ong dung ve thang dung tu tam mieng nhanh
              (setq made (xsh:rdraw pt bn lay (list (+ cx (* tcx (cos ph))) (+ jyy (* tcx (sin ph)))) (+ ph pi) 1.0 1.0 cxr ytop yb r2 ux uy nz ph))
              (if made
                (progn (setq *xsh:rdone* (cons (list cx jyy dn) *xsh:rdone*) *xsh:ntee* (1+ *xsh:ntee*))
                       (cons T (cons f made)))
                (progn (princ (strcat "\n[PCXSECSPK] LOI: khong chen duoc " bn " / ong dung tai ong chinh."))
                       nil))))))))))
)
;; dau mut cac doan thang trong block (explode ban chen thu; de quy block long, bo thuc the an)
(defun xsh:objpts (obj depth / r objs o es ed sg pts)
  (setq r (vl-catch-all-apply 'vla-explode (list obj)))
  (if (not (vl-catch-all-error-p r))
    (progn
      (setq objs (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value r)))))
      (if (vl-catch-all-error-p objs) (setq objs nil))
      (foreach o objs
        (setq es (vl-catch-all-apply 'vlax-vla-object->ename (list o)))
        (if (and es (not (vl-catch-all-error-p es)))
          (progn
            (setq ed (entget es))
            (cond
              ((equal (cdr (assoc 60 ed)) 1))
              ((= (cdr (assoc 0 ed)) "INSERT")
               (if (< depth 4) (setq pts (append (xsh:objpts o (1+ depth)) pts))))
              (T
               (setq r (vl-catch-all-apply 'xsec:enseg (list es)))
               (if (and r (not (vl-catch-all-error-p r)))
                 (foreach sg (cadr r) (setq pts (cons (car sg) (cons (cadr sg) pts))))))))))
      (foreach o objs (vl-catch-all-apply 'vla-delete (list o)))))
  pts
)
;; mat dau theo truc ax (0 = X, 1 = Y), phia nho nhat (hi = nil) / lon nhat (hi = T): (vi-tri be-rong tam-ngang)
(defun xsh:endface (pts ax hi / vals e tol sel oth mn mx)
  (setq vals (mapcar '(lambda (p) (nth ax p)) pts)
        e (apply (if hi 'max 'min) vals)
        tol (max (xsec:tolg) (* 0.03 (- (apply 'max vals) (apply 'min vals)))))
  (setq sel (vl-remove-if-not '(lambda (p) (<= (abs (- (nth ax p) e)) tol)) pts)
        oth (mapcar '(lambda (p) (nth (- 1 ax) p)) sel)
        mn (apply 'min oth) mx (apply 'max oth))
  (list e (- mx mn) (/ (+ mn mx) 2.0))
)
;; con thu: (pbig psmall) = tam mat dau LON / dau NHO trong toa do block (xoay 0); hoac nil neu khong phan biet duoc
(defun xsh:redpts (pts / fx0 fx1 fy0 fy1 dx dy ax f0 f1 big sm mk)
  (if (>= (length pts) 4)
    (progn
      (setq fx0 (xsh:endface pts 0 nil) fx1 (xsh:endface pts 0 T)
            fy0 (xsh:endface pts 1 nil) fy1 (xsh:endface pts 1 T)
            dx (/ (abs (- (cadr fx0) (cadr fx1))) (max (cadr fx0) (cadr fx1) 1e-9))
            dy (/ (abs (- (cadr fy0) (cadr fy1))) (max (cadr fy0) (cadr fy1) 1e-9)))
      (if (> (max dx dy) 0.05)
        (progn
          (if (>= dx dy) (setq ax 0 f0 fx0 f1 fx1) (setq ax 1 f0 fy0 f1 fy1))
          (if (> (cadr f0) (cadr f1)) (setq big f0 sm f1) (setq big f1 sm f0))
          (setq mk (function (lambda (f) (if (= ax 0) (list (car f) (caddr f)) (list (caddr f) (car f))))))
          (list (apply mk (list big)) (apply mk (list sm)))))))
)
(defun xsh:redinfo (bn / en pts)
  (if (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq pts (vl-catch-all-apply 'xsh:objpts (list (vlax-ename->vla-object en) 0)))
      (vl-catch-all-apply 'entdel (list en))
      (if (and pts (not (vl-catch-all-error-p pts))) (xsh:redpts pts))))
)

;; nhu xsp:insn nhung ti le X / Y rieng (kx, ky = +1 / -1 de lat block co)
(defun xsp:insxy (bn pt ux nz lay kx ky / r v)
  (xlib:need bn)
  (setq v (trans ux 0 nz T))
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "INSERT") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER")
                        (cons 2 bn) (cons 10 (trans pt 0 nz))
                        (cons 41 kx) (cons 42 ky) (cons 43 1.0)
                        (cons 50 (atan (cadr v) (car v)))
                        (cons 210 nz)))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)
;; chen block tai (x y) cuc bo cua mat cat, xoay rt (rad)
(defun xsh:put (bn pt x y rt ux uy nz lay kx ky / ca sa ux2)
  (setq ca (cos rt) sa (sin rt)
        ux2 (list (+ (* ca (car ux)) (* sa (car uy))) (+ (* ca (cadr ux)) (* sa (cadr uy))) (+ (* ca (caddr ux)) (* sa (caddr uy)))))
  (xsp:insxy bn (xsec:u2w pt x y) ux2 nz (xsec:flay lay) kx ky)
)

;; Gan moi dau phun voi ong nhanh gan nhat. Tra hds da loc; ghi *xsh:att* = ((ename dn od lay kind ext) ...)
;;   kind "C" = ong vuong goc mat cat (hinh tron) | "L" = ong chay doc mat cat (ext = tuyen ((lo hi dn lay)...) chua cat)
;;   phan tu thu 7 cua att = T neu tai dau phun con ong nhanh khac phuong (re nhanh) -> khong dat co
(defun xsh:attach (hds m u t1 mls / lr bl segs lst sg en2 dn p h ed best bd bdn d pd dp tol res a b run turn dbgf dm dbgl k)
  (setq lr (xsp:blayers mls) bl (car lr) tol (* 0.1 (xsec:fac)) *xsh:att* nil dbgf nil)
  (if (cadr lr)
    (princ (strcat "\n[PCXSECSPK] Layer ong co DN chua co trong bang quy doi (bo qua, khong doan duong kinh): "
                   (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) (cadr lr))))))
  (if (and bl *xsec:cw*)
    (progn
      (setq *xsec:dbg* *xsh:dbgon*)
      (setq segs (xsec:collect bl "o" *xsec:cw*))
      (setq *xsec:dbg* nil)
      (foreach sg segs
        (setq en2 (caddr sg) dn (xsp:bdnof (cdr (assoc 8 (entget en2)))))
        (if (and dn (xsp:odof dn))
          (setq lst (cons (list (car sg) (cadr sg) dn (cdr (assoc 8 (entget en2)))) lst))))))
  ;; [CHAN DOAN] so doan ong nhanh doc duoc theo tung layer (ke ca ong nam trong block)
  (setq dbgl nil)
  (foreach sg lst
    (setq k (cadddr sg))
    (if (assoc k dbgl)
      (setq dbgl (subst (cons k (1+ (cdr (assoc k dbgl)))) (assoc k dbgl) dbgl))
      (setq dbgl (cons (cons k 1) dbgl))))
  (if *xsh:dbgon*
    (progn
      (princ (strcat "\n[PCXSECSPK] (chan doan) layer ong nhanh quet: " (if bl (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) bl)) "(khong co)")))
      (princ (strcat "\n[PCXSECSPK] (chan doan) doan ong nhanh doc duoc: "
                     (if dbgl (apply 'strcat (mapcar '(lambda (x) (strcat (car x) "=" (itoa (cdr x)) "  ")) (reverse dbgl))) "0")))))
  (foreach h hds
    (setq ed (entget (caddr h)) p (trans (cdr (assoc 10 ed)) (caddr h) 0) p (list (car p) (cadr p))
          best nil bd 1e99 bdn 0)
    (foreach sg lst
      (setq d (rb:dseg p (car sg) (cadr sg)))
      (if (and (<= d tol) (or (> (caddr sg) bdn) (and (= (caddr sg) bdn) (< d bd))))
        (setq best sg bd d bdn (caddr sg))))
    (cond
      ((null best)
       (if (and *xsh:dbgon* (not dbgf))
         (progn
           (setq dbgf T dm 1e99)
           (foreach sg lst (setq d (rb:dseg p (car sg) (cadr sg))) (if (< d dm) (setq dm d)))
           (princ (strcat "\n[PCXSECSPK] (chan doan) dau phun bo qua dau tien tai (" (rtos (car p) 2 1) ", " (rtos (cadr p) 2 1)
                          ") - doan ong nhanh gan nhat cach " (if (< dm 1e98) (rtos dm 2 1) "?")
                          " (don vi ban ve), tong " (itoa (length lst)) " doan ong nhanh trong vung."))))
       (setq *xsh:skip* (xsp:addskip (strcat "block '" (rb:blkname (caddr h)) "': khong nam tren ong nhanh nao (layer DTP_*DN25..DN65) trong ban kinh 0.1 m") *xsh:skip*)))
      (T
       (setq a (car best) b (cadr best) pd (xsec:uv (xsec:sub b a)) dp (abs (xsec:dt u pd)))
       (cond
         ((<= dp 0.17)
          (setq *xsh:att* (cons (list (caddr h) (caddr best) (xsp:odof (caddr best)) (cadddr best) "C" nil nil) *xsh:att*)
                res (cons h res)))
         ((>= dp 0.985)
          (setq run (xsh:mkrun lst best (car h) m u t1) turn nil)
          (foreach sg lst
            (if (and (<= (rb:dseg p (car sg) (cadr sg)) tol)
                     (not (xsh:online sg a pd (* 0.05 (xsec:fac))))
                     (> (distance (car sg) (cadr sg)) tol))
              (setq turn T)))
          (setq *xsh:att* (cons (list (caddr h) (caddr best) (xsp:odof (caddr best)) (cadddr best) "L" run turn) *xsh:att*)
                res (cons h res)))
         (T
          (setq *xsh:skip* (xsp:addskip (strcat "block '" (rb:blkname (caddr h)) "': ong nhanh xien so voi phuong cat (khong vuong goc cung khong song song)") *xsh:skip*)))))))
  (reverse res)
)

;; (x-giua-hop-bao y-tren rong cao) cua block te o xoay 0, ti le 1, hoac nil
(defun xsh:teeinfo (bn / en bb)
  (if (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq bb (xsp:bbox en))
      (vl-catch-all-apply 'entdel (list en))
      (if bb
        (list (/ (+ (car (car bb)) (car (cadr bb))) 2.0) (cadr (cadr bb))
              (- (car (cadr bb)) (car (car bb))) (- (cadr (cadr bb)) (cadr (car bb)))))))
)
;; T = loi (da in, khong ve gi); nguoc lai nil va dat
;;   *xsh:tee* = ((dn x y rong cao)...)  *xsh:elb* = ((dn sx sy lx ly)...)  *xsh:red* = ((ten pbig psmall)...)
;;   hds = ((x dir ename)...) ; wd = be rong mat cat ; *xsh:mainx* = vi tri ong chinh (khong dat con thu tai do)
(defun xsh:fitcheck (hds wd / tees elbs reds h att dn run p prev nm bn miss info err mx s)
  (setq *xsh:tee* nil *xsh:elb* nil *xsh:red* nil *xsh:elbk* nil)
  (cond
    ((null hds) nil)
    ((null (xsh:brdu))
     (princ "\n[PCXSECSPK] Chieu cao ong nhanh DN25 khai bao KHONG hop le (phai la so > 0 + mm / cm / m) - chay PCXSETSPK. Khong ve gi.") T)
    (T
     (foreach h hds
       (setq att (cdr (assoc (caddr h) *xsh:att*)))
       (if att
         (progn
           (setq dn (car att) run (nth 4 att))
           (if (and (= (nth 3 att) "L") (not (nth 5 att)) (xsh:endside run (car h)))
             (if (not (member dn elbs)) (setq elbs (cons dn elbs)))
             (if (not (member dn tees)) (setq tees (cons dn tees))))
           (if (= (nth 3 att) "L")
             (progn
               (foreach mx *xsh:mainx*
                 (if (setq s (xsh:mainend run mx))
                   (progn
                     (setq dn (caddr (if (> s 0.0) (car run) (last run))))
                     (if (not (member dn elbs)) (setq elbs (cons dn elbs))))))
               (setq prev nil)
               (foreach p run
                 (if (and prev (< 0.0 (car p) wd) (not (xsh:nearmain (car p) *xsh:mainx*)))
                   (progn
                     (setq nm (xsh:ctname (caddr prev) (caddr p)))
                     (if (not (member nm reds)) (setq reds (cons nm reds)))))
                 (setq prev p)))))))
     ;; nap 1 lan tu thu vien moi phu kien ban ve chua co (te / co / con thu)
     (xlib:load (append (mapcar '(lambda (d) (strcat "TE_DN" (itoa d))) tees)
                        (mapcar '(lambda (d) (strcat "CO90_DN" (itoa d))) elbs)
                        reds))
     (foreach dn (vl-sort tees '<)
       (setq bn (strcat "TE_DN" (itoa dn)))
       (cond
         ((not (xlib:need bn)) (setq miss (cons bn miss)))
         ((null (setq info (xsh:teeinfo bn))) (setq err (cons (strcat bn ": khong doc duoc hop bao block") err)))
         ((<= (cadr info) (xsec:tolp)) (setq err (cons (strcat bn ": canh tren hop bao khong nam phia +Y cua diem chen (nhanh phai huong +Y khi xoay 0)") err)))
         (T
          (setq *xsh:tee* (cons (cons dn info) *xsh:tee*))
          (princ (strcat "\n[PCXSECSPK] Block " bn ": rong " (rtos (nth 2 info) 2 1) ", cao " (rtos (nth 3 info) 2 1) " " *rb:un*
                         "; tam tiep giap nhanh cach diem chen: dx = " (rtos (car info) 2 2) ", dy = " (rtos (cadr info) 2 2)
                         " (ve theo diem tiep giap, khong theo tam block).")))))
     (foreach dn (vl-sort elbs '<)
       (setq bn (strcat "CO90_DN" (itoa dn)))
       (cond
         ((not (xlib:need bn)) (setq miss (cons bn miss)))
         ((null (setq info (xsh:elbinfo bn)))
          (setq err (cons (strcat bn ": khong xac dinh duoc 2 mieng co (diem chen phai la giao diem 2 truc, 2 mieng theo truc X va Y)") err)))
         (T
          (setq *xsh:elb* (cons (cons dn info) *xsh:elb*))
          (princ (strcat "\n[PCXSECSPK] Block " bn ": giao diem truc so voi diem chen = (" (rtos (nth 4 info) 2 2) " , " (rtos (nth 5 info) 2 2) "); den mieng X = " (rtos (nth 2 info) 2 2)
                         ", den mieng Y = " (rtos (nth 3 info) 2 2) " " *rb:un* ".")))))
     (foreach bn (reverse reds)
       (cond
         ((not (xlib:need bn)) (setq miss (cons bn miss)))
         ((null (setq info (xsh:redinfo bn)))
          (setq err (cons (strcat bn ": khong phan biet duoc dau lon / dau nho tu hinh hoc block") err)))
         (T
          (setq *xsh:red* (cons (cons bn info) *xsh:red*))
          (princ (strcat "\n[PCXSECSPK] Block " bn ": dai " (rtos (distance (car info) (cadr info)) 2 2) " " *rb:un* ".")))))
     (cond
       (miss
        (princ (strcat "\n[PCXSECSPK] Thieu block (" (xlib:why) "): " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) (reverse miss)))
                       "- khong ve gi, khong tu tao block thay the. Bo sung vao thu vien bang PCTVXUAT."))
        T)
       (err (foreach x (reverse err) (princ (strcat "\n[PCXSECSPK] Block " x ". Khong ve gi."))) T)
       (T nil))))
)

;; Tinh cum cho 1 dau phun tren mat cat (toa do cuc bo mat cat). Tra (asm . nil) | (nil . ly-do)
;;   asm = (J rt Psb C sod od lay kind run dn slay phi block kx ky fa fb "TE"|"CO" ben-trai-dinh)
;;   J = diem chen block te / co ; [fa fb] = khoang x bi phu kien chiem tren truc ong
(defun xsh:asm (x cy phi dir en ho1 wd xp h1 h2 / att dn odmm lay kind run turn endl tee elb sc alpha wh brh od sod n u hlx psb c rt tcx tw ins jx jy dy dmax p e w sx sy lx ly kx ky bn fa fb)
  (setq att (cdr (assoc en *xsh:att*)) dn (nth 0 att) odmm (nth 1 att) lay (nth 2 att) kind (nth 3 att) run (nth 4 att) turn (nth 5 att))
  (if (and (= kind "L") run *xsh:flip*) (setq run (xsh:mirror run wd)))
  (if (and (= kind "L") run (not turn)) (setq endl (xsh:endside run x)))
  (setq tee (cdr (assoc dn *xsh:tee*)) elb (cdr (assoc dn *xsh:elb*))
        sc (xsh:scale en) alpha (caddr ho1) wh (nth 4 ho1) brh (xsh:brdu)
        od (if odmm (xsp:mm2du odmm)) sod (xsp:mm2du (xsp:odof 25)))
  (cond
    ((or (null att) (null (if endl elb tee)) (null wh) (null brh)) (cons nil "thieu du lieu cum ong nhanh / te / co / kich thuoc dau phun"))
    (T
     (setq n (list (cos (+ phi (/ pi 2.0))) (sin (+ phi (/ pi 2.0))))
           u (if (= dir "UP") n (list (- (car n)) (- (cadr n))))
           hlx (* sc (+ (* (abs (cos alpha)) (/ (car wh) 2.0)) (* (abs (sin alpha)) (/ (cadr wh) 2.0))))
           psb (list (- x (* hlx (car u))) (- cy (* hlx (cadr u))))
           dy (if endl (nth 3 elb) (cadr tee))
           dmax dy)
     ;; 1 tuyen thang: truc ong cach dau phun nhu nhau du phu kien cao thap khac nhau (bu vao doan DN25)
     (if (= kind "L")
       (foreach p run
         (if (setq e (cdr (assoc (caddr p) *xsh:tee*))) (setq dmax (max dmax (cadr e))))
         (if (setq e (cdr (assoc (caddr p) *xsh:elb*))) (setq dmax (max dmax (nth 3 e))))))
     (setq ins (list (- (car psb) (* (+ brh dmax) (car u))) (- (cadr psb) (* (+ brh dmax) (cadr u))))
           c (list (+ (car ins) (* dy (car u))) (+ (cadr ins) (* dy (cadr u))))
           rt (- (atan (cadr u) (car u)) (/ pi 2.0))
           e (list (cos rt) (sin rt)))
     (if endl
       (progn
         ;; co: 1 mieng huong len dau phun (u), mieng kia huong ve phia con ong (w, doc mai)
         (setq w (if (= endl "L") (list (cos phi) (sin phi)) (list (- (cos phi)) (- (sin phi))))
               sx (nth 0 elb) sy (nth 1 elb) lx (nth 2 elb)
               kx (* sx (if (> (xsec:dt w e) 0.0) 1.0 -1.0))
               ky sy
               bn (strcat "CO90_DN" (itoa dn)))
         (if (= endl "L")
           (setq fa -1e30 fb (+ (car ins) (* lx (car w))))
           (setq fa (+ (car ins) (* lx (car w))) fb 1e30)))
       (progn
         ;; te: tcx = lech tam hop bao theo phuong ong so voi diem chen
         (setq tcx (car tee) tw (nth 2 tee) kx 1.0 ky 1.0 bn (strcat "TE_DN" (itoa dn))
               ins (list (- (car ins) (* tcx (car e))) (- (cadr ins) (* tcx (cadr e))))
               fa (+ (car ins) (* (- tcx (/ tw 2.0)) (car e)))
               fb (+ (car ins) (* (+ tcx (/ tw 2.0)) (car e))))
         (if (> fa fb) (setq w fa fa fb fb w))))
     (setq jx (car ins) jy (cadr ins))
     (cond
       ((not (< 0.0 jx wd)) (cons nil "diem noi te / co nam ngoai be rong mat cat"))
       ((<= (- jy (/ od 2.0)) 0.0) (cons nil "ong nhanh / te cham hoac thap hon san (mai qua thap so voi cum dau phun)"))
       ((>= (+ jy (/ od 2.0)) (xsp:roofy jx wd xp h1 h2)) (cons nil "ong nhanh / te cham hoac vuot len tren mai (khoang cach d qua nho so voi cum dau phun)"))
       (T
        (cons (list ins rt psb c sod od lay kind run dn (xsp:lay25 lay) phi bn kx ky fa fb (if endl "CO" "TE") (xsh:isleft x xp wd en)) nil)))))
)

;; [NOC GIO] Cum cho dau phun nam trong pham vi noc gio (dau phun HUONG LEN):
;;   - dau phun dat theo mai noc gio (cach <= 300 mm), THANG DUNG (khong nghieng theo mai noc gio)
;;   - ong nhanh van chay song song mai doc NGOAI noc gio (cung tuyen voi cac dau phun khac); cut / te nam tren tuyen do
;;     tai x cua dau phun; tu mieng cut/te co 1 ong dung DN25 thang dung len day dau phun
;;   Tinh bang cach dung cum "ao" nhu dau phun cach mai doc ngoai d, roi doi: tru te/cut ve vi tri x tren cung tuyen,
;;   mieng len thanh thang dung, Psb = day dau phun that.   Tra (asm . nil) | (nil . ly-do)
(defun xsh:ventasm (x cy dir en ho1 wd xp h1 h2 sl sr d / lm cs a b phim yrm cyv rv dn ty dy nv ov sx tp ins c psb sc alpha wh hlx fa fb)
  (cond
    ((/= dir "UP")
     (cons nil "dau phun HUONG XUONG trong pham vi noc gio: chua ho tro (can quy dinh bo tri rieng)"))
    (T
     (setq lm (xsh:isleft x xp wd en) cs (if lm sl sr) a (car cs) b (cadr cs)
           phim (atan (- (cadr b) (cadr a)) (- (car b) (car a)))
           yrm (+ (cadr a) (* (- (cadr b) (cadr a)) (/ (- x (car a)) (- (car b) (car a)))))
           cyv (- yrm (/ d (cos phim)))
           rv (xsh:asm x cyv phim dir en ho1 wd xp h1 h2))
     (if (null (car rv))
       rv
       (progn
         (setq rv (car rv) dn (nth 9 rv) ty (nth 17 rv)
               dy (if (= ty "CO") (nth 3 (cdr (assoc dn *xsh:elb*))) (cadr (cdr (assoc dn *xsh:tee*))))
               nv (list (cos (+ phim (/ pi 2.0))) (sin (+ phim (/ pi 2.0))))
               ov (list (- (car (nth 3 rv)) (* dy (car nv))) (- (cadr (nth 3 rv)) (* dy (cadr nv))))
               sx (- x (car ov)) tp (/ (sin phim) (cos phim))
               ins (list (+ (car (nth 0 rv)) sx) (+ (cadr (nth 0 rv)) (* sx tp)))
               c (list x (+ (cadr ov) (* sx tp) dy))
               sc (xsh:scale en) alpha (caddr ho1) wh (nth 4 ho1)
               hlx (* sc (+ (* (abs (cos alpha)) (/ (car wh) 2.0)) (* (abs (sin alpha)) (/ (cadr wh) 2.0))))
               psb (list x (- cy hlx))
               fa (+ (nth 15 rv) sx) fb (+ (nth 16 rv) sx))
         (cond
           ((<= (- (cadr psb) (cadr c)) (xsec:tolp))
            (cons nil "dau phun trong noc gio khong cao hon mieng cut / te (mai noc gio qua thap)"))
           ((not (< 0.0 (car ins) wd))
            (cons nil "diem noi te / cut (noc gio) nam ngoai be rong mat cat"))
           (T
            (cons (list ins 0.0 psb c (nth 4 rv) (nth 5 rv) (nth 6 rv) (nth 7 rv) (nth 8 rv) dn (nth 10 rv) phim
                        (nth 12 rv) (nth 13 rv) (nth 14 rv) fa fb ty (nth 18 rv))
                  nil)))))))
)

;; Ve cum: nhanh DN25 (2 duong) + te / co (block) + ong tron (neu vuong goc). Loi -> xoa phan da ve, tra nil; ok -> list ename
(defun xsp:drawasm (pt a ux uy nz / j rt psb c sod od lay kind dn slay dv v r made ok e key jx jy sg bn kx ky ip einf ph dlt)
  (setq j (nth 0 a) rt (nth 1 a) psb (nth 2 a) c (nth 3 a) sod (nth 4 a) od (nth 5 a)
        lay (nth 6 a) kind (nth 7 a) dn (nth 9 a) slay (nth 10 a) bn (nth 12 a) kx (nth 13 a) ky (nth 14 a)
        jx (car j) jy (cadr j)
        dlt 0.0)
  ;; [FIX] CO dat THANG (rt = 0, vd. cum dau phun trong noc gio) nhung ong nhanh chay NGHIENG theo mai: mieng ngang cua co nam ngang,
  ;; cach giao diem 2 truc lx -> lech truc ong lx*tan(goc mai). Nang / ha khoi co sao cho TAM MIENG NGANG nam tren truc ong; ong dung dich theo.
  (if (and (= (nth 17 a) "CO") (< (abs rt) 1e-6) (nth 11 a) (> (abs (nth 11 a)) 1e-4)
           (setq einf (cdr (assoc dn *xsh:elb*))))
    (setq ph  (nth 11 a)
          dlt (* (if (> (* kx (nth 0 einf)) 0.0) 1.0 -1.0) (nth 2 einf) (/ (sin ph) (cos ph)))
          c   (list (car c) (+ (cadr c) dlt))))
  (setq dv (xsec:uv (xsec:sub psb c)) v (list (- (cadr dv)) (car dv)) r (/ sod 2.0)
        made nil ok T)
  (foreach sg (list 1.0 -1.0)
    (if ok
      (if (setq e (xsh:pladd (xsec:mkline (xsec:u2w pt (+ (car c) (* sg r (car v))) (+ (cadr c) (* sg r (cadr v))))
                               (xsec:u2w pt (+ (car psb) (* sg r (car v))) (+ (cadr psb) (* sg r (cadr v)))) (xsec:flay slay))))
        (setq made (cons e made))
        (setq ok nil))))
  (if ok
    (if (progn
          (setq ip (if (= (nth 17 a) "CO") (xsh:elbins jx (+ jy dlt) rt kx ky (cdr (assoc dn *xsh:elb*))) (list jx jy)))
          (setq e (xsh:put bn pt (car ip) (cadr ip) rt ux uy nz lay kx ky)))
      (setq made (cons e made))
      (setq ok nil)))
  ;; ong vuong goc mat cat: hinh tron ; ong doc mat cat ve theo tuyen trong xsh:drawruns
  (if (and ok (= kind "C"))
    (progn
      (setq key (strcat (itoa dn) ":" kind ":" (rtos jx 2 4) ":" (rtos jy 2 4)))
      (if (not (member key *xsh:seen*))
        (progn
          (setq *xsh:seen* (cons key *xsh:seen*))
          (setq e (vl-catch-all-apply 'entmakex
                    (list (list '(0 . "CIRCLE") (cons 8 (xsec:flay lay)) '(62 . 256) '(6 . "BYLAYER")
                                (cons 10 (trans (xsec:u2w pt jx jy) 0 nz)) (cons 40 (/ od 2.0)) (cons 210 nz)))))
          (if (or (vl-catch-all-error-p e) (null e)) (setq ok nil) (setq made (cons e made)))))))
  (if ok
    made
    (progn (foreach e made (vl-catch-all-apply 'entdel (list e))) nil))
)

;; ---------------- ong doc mat cat: ve theo tuyen, dat con thu, cat tai phu kien ----------------
;; [a b] tru cac khoang occ ((lo hi)...) -> ((a b)...)
(defun xsh:cutiv (a b occ tol / res o nxt s)
  (setq res (list (list a b)))
  (foreach o occ
    (setq nxt nil)
    (foreach s res
      (cond
        ((or (<= (cadr o) (car s)) (>= (car o) (cadr s))) (setq nxt (cons s nxt)))
        (T
         (if (> (- (car o) (car s)) tol) (setq nxt (cons (list (car s) (car o)) nxt)))
         (if (> (- (cadr s) (cadr o)) tol) (setq nxt (cons (list (cadr o) (cadr s)) nxt))))))
    (setq res (reverse nxt)))
  res
)
;; gom cac cum cung 1 tuyen + cung phia dinh mai + cung truc ong
(defun xsh:groupruns (asms / out a g hit tol b)
  (setq tol (* 10.0 (xsec:tolg)))
  (foreach a asms
    (if (= (nth 7 a) "L")
      (progn
        (setq b (- (cadr (car a)) (* (car (car a)) (/ (sin (nth 11 a)) (cos (nth 11 a))))) hit nil)
        (setq out
          (mapcar '(lambda (g)
                     (if (and (not hit) (equal (car g) (nth 8 a) tol) (eq (cadr g) (nth 18 a)) (equal (caddr g) b tol))
                       (progn (setq hit T) (list (car g) (cadr g) (caddr g) (cons a (cadddr g))))
                       g))
                  out))
        (if (not hit) (setq out (append out (list (list (nth 8 a) (nth 18 a) b (list a)))))))))
  out
)
;; vi tri con thu giua 2 khuc tai x = bx. fits = cac cum cua tuyen ; s = +1 neu dau NHO o ben phai ; len = chieu dai theo x
;; tra x cua mat dau LON
(defun xsh:redpos (bx s big lenx fits / f snap big-x lo hi)
  (setq snap (* 0.15 (xsec:fac)))
  (foreach f fits
    (if (and (null big-x) (= (nth 9 f) big) (= (nth 17 f) "TE") (<= (abs (- (car (car f)) bx)) snap))
      (setq big-x (if (> s 0) (nth 16 f) (nth 15 f)))))          ; sat mat te, ve phia ong nho
  (if (null big-x)
    (progn
      (setq big-x (- bx (* s lenx 0.5)))
      (foreach f fits                                            ; de len phu kien -> day ra ngoai
        (setq lo (min big-x (+ big-x (* s lenx))) hi (max big-x (+ big-x (* s lenx))))
        (if (and (< lo (nth 16 f)) (> hi (nth 15 f)))
          (if (< (* s (- (car (car f)) bx)) 0.0)
            (setq big-x (if (> s 0) (nth 16 f) (nth 15 f)))
            (setq big-x (- (if (> s 0) (nth 15 f) (nth 16 f)) (* s lenx))))))))
  big-x
)
;; Ve ong + con thu cho moi tuyen. mains = vi tri ong chinh. Tra (T . enames) | nil (loi, da xoa)
;; [MOI] NOI TAI DINH MAI: 2 nhanh cung DN / layer / truc, 2 phia dinh mai, gap nhau tai xp.
;; Goc lon (goc kep giua 2 ong >= *xsh:miterdeg*, mac dinh 120 do) -> VAT GOC (2 mep ong gap nhau tai diem vat).
;; Goc nho hon -> can TE: chua ve, chi ghi chu (xem xsh:rnote). Tra (phi-trai phi-phai) neu vat goc, nil neu khong.
(setq *xsh:miterdeg* 120.0)
(defun xsh:apexj (g grps xp / left g2 a0 a1 p q od tol phl phr ya yb turn inc ok why dn pg pg2 h)
  (setq left (cadr g) tol (* 10.0 (xsec:tolg)) a0 (car (cadddr g)))
  (if (null a0) (setq why "khong co cum dau phun"))
  ;; doi tac: nhom o phia KIA dinh mai, cung truc (y tai xp trung nhau)
  (if (null why)
    (progn
      (setq ya (+ (cadr (car a0)) (* (- xp (car (car a0))) (/ (sin (nth 11 a0)) (cos (nth 11 a0))))))
      (foreach h grps
        (if (and (null g2) (not (eq h g)) (not (eq (cadr h) left)) (cadddr h) (car (cadddr h)))
          (progn
            (setq a1 (car (cadddr h))
                  yb (+ (cadr (car a1)) (* (- xp (car (car a1))) (/ (sin (nth 11 a1)) (cos (nth 11 a1))))))
            (if (< (abs (- ya yb)) (max (* 3.0 tol) (* 0.5 (if (and (cadr (car (car h))) (xsp:odof (caddr (car (car h))))) (xsp:mm2du (xsp:odof (caddr (car (car h))))) 0.0))))
              (setq g2 h)))))
      (if (null g2) (setq why "khong thay nhanh doi dien cung truc o phia kia dinh mai"))))
  (if (null why)
    (progn
      ;; doan ong ngay TRAI dinh / ngay PHAI dinh (tim trong run cua ca 2 nhom)
      (foreach gg (list g g2)
        (foreach pc (car gg)
          (if (and (<= (car pc) (- xp tol)) (>= (cadr pc) (- xp tol))) (setq p pc))
          (if (and (<= (car pc) (+ xp tol)) (>= (cadr pc) (+ xp tol))) (setq q pc))))
      (cond
        ((or (null p) (null q)) (setq why "ong khong lien tuc 2 ben dinh mai (khong co doan ong sat dinh o 1 phia)"))
        ((/= (caddr p) (caddr q)) (setq why "2 ben dinh khac DN"))
        ((not (equal (cadddr p) (cadddr q))) (setq why "2 ben dinh khac layer")))))
  (cond
    (why nil)
    (T
     (setq phl (if left (nth 11 a0) (nth 11 a1)) phr (if left (nth 11 a1) (nth 11 a0))
           od (if (xsp:odof (caddr p)) (xsp:mm2du (xsp:odof (caddr p))) 0.0)
           turn (abs (- phl phr)) inc (- 180.0 (* turn (/ 180.0 pi))) ok T)
     ;; phu kien (co / te / con thu) chiem cho sat dinh -> khong noi
     (foreach f (append (cadddr g) (cadddr g2))
       (if (and (numberp (nth 15 f)) (numberp (nth 16 f)) (< (abs (nth 15 f)) 1e29) (< (abs (nth 16 f)) 1e29)
                (< (nth 15 f) (+ xp od)) (> (nth 16 f) (- xp od)))
         (setq ok nil)))
     (cond
       ((not ok) (setq why "co phu kien (co / te / con thu) chiem cho sat dinh"))
       ((< turn (/ pi 360.0)) (setq why "gan nhu thang, khong can noi"))
       ((>= inc *xsh:miterdeg*) (setq why nil))
       (T (xsh:rnote (strcat "noi tai dinh mai: goc kep " (rtos inc 2 0) " do < " (rtos *xsh:miterdeg* 2 0)
                             " do - can TE, chua ve (dang de 2 nhanh roi nhau tai dinh)"))
          (setq why "goc nho - can TE"))))
    )
  (cond
    (why
     (if left (princ (strcat "\n[PCXSECSPK] (noi dinh) khong vat goc: " why ".")))
     nil)
    (T
     (if left (princ (strcat "\n[PCXSECSPK] Noi tai dinh mai: VAT GOC (goc kep " (rtos inc 2 1) " do).")))
     (list phl phr ya)))
)
;; diem vat goc cua mep sg (+1 tren / -1 duoi) quanh dinh (xp ya), ban kinh r2
(defun xsh:mpt (xp ya phl phr r2 sg / nlx nly nrx nry k)
  (setq nlx (- (sin phl)) nly (cos phl) nrx (- (sin phr)) nry (cos phr)
        k (/ (* sg r2) (+ 1.0 (+ (* nlx nrx) (* nly nry)))))
  (list (+ xp (* k (+ nlx nrx))) (+ ya (* k (+ nly nry))))
)


;; [MOI] NOI TAI VACH GIUA 2 MAI (rang mai): mai 1 va mai 2 ve 2 lan rieng -> luc ve mai 1 ghi lai dau mep ong (*xsh:vrec*),
;; luc ve mai 2 neu gap dau ong cung truc / DN / layer tai cung vi tri -> dua CA HAI mep ve 1 diem vat goc.
;; Goc kep >= *xsh:miterdeg* -> vat goc ; nho hon -> can TE (chua ve, chi ghi chu).
(setq *xsh:vrec* nil)
(defun xsh:vrecord (e sg pt seg ya yb ph r2 lay)
  (if e
    (progn
      (setq *xsh:vrec* (cons (list e sg 10 (+ (car pt) (car seg))  (+ (cadr pt) ya) ph r2 lay) *xsh:vrec*))
      (setq *xsh:vrec* (cons (list e sg 11 (+ (car pt) (cadr seg)) (+ (cadr pt) yb) ph r2 lay) *xsh:vrec*))))
)
;; Tra (pa pb2) moi (toa do cuc bo) ; da sua mep cua mai 1 bang entmod neu vat goc
(defun xsh:valley (pt seg ya yb ph r2 lay sg pa pb2 / r tol k X Y rec phl turn inc m ed code res)
  (setq tol (* 10.0 (xsec:tolg)) res (list pa pb2))
  (foreach k (list (list 0 (car seg) ya) (list 1 (cadr seg) yb))
    (setq X (+ (car pt) (cadr k)) Y (+ (cadr pt) (caddr k)) rec nil)
    (foreach r *xsh:vrec*
      (if (and (null rec) (equal sg (nth 1 r)) (equal lay (nth 7 r)) (equal r2 (nth 6 r) (* 0.01 r2))
               (< (abs (- X (nth 3 r))) tol) (< (abs (- Y (nth 4 r))) (max tol r2)))
        (setq rec r)))
    (if rec
      (progn
        (setq phl (nth 5 rec) turn (abs (- phl ph)) inc (- 180.0 (* turn (/ 180.0 pi))))
        (cond
          ((< turn (/ pi 360.0)) nil)
          ((>= inc *xsh:miterdeg*)
           (setq m (xsh:mpt X (- Y 0.0) phl ph r2 sg))
           (setq code (nth 2 rec) ed (entget (car rec)))
           (if (and ed (assoc code ed))
             (progn
               (entmod (subst (cons code (trans (list (car m) (cadr m) (caddr pt)) 1 0)) (assoc code ed) ed))
               (setq m (list (- (car m) (car pt)) (- (cadr m) (cadr pt))))
               (if (= (car k) 0) (setq res (list m (cadr res))) (setq res (list (car res) m)))
               (xsh:rnote (strcat "noi tai vach giua 2 mai: VAT GOC (goc kep " (rtos inc 2 0) " do)")))))
          (T (xsh:rnote (strcat "noi tai vach giua 2 mai: goc kep " (rtos inc 2 0) " do < " (rtos *xsh:miterdeg* 2 0)
                                " do - can TE, chua ve (dang de 2 nhanh roi nhau tai vach giua)")))))))
  res
)

(defun xsh:drawruns (pt asms wd xp h1 h2 ux uy nz mains / mj pa pb2 vv grps ms allruns rs g run left fits f a0 ph tp jx jy xa xb ps p q occ made ok i n s big sml nm info pb pm ax len lenx bx bigx smx rt w e lay seg r2 nx ny ya yb sg tol)
  (setq made nil ok T tol (xsec:tolg) *xsh:rdone* nil
        grps (xsh:groupruns asms) *xsh:grps* grps
        allruns (mapcar 'car grps))
  (foreach g grps
    (setq run (car g) left (cadr g) fits (cadddr g) a0 (car fits)
          ph (nth 11 a0) tp (/ (sin ph) (cos ph)) jx (car (car a0)) jy (cadr (car a0))
          xa (max (if left 0.0 xp) (car (car run)))
          xb (min (if left xp wd) (cadr (last run)))
          rs (if ok (xsh:riser pt run (car (car run)) (cadr (last run)) left xp jx jy tp fits *xsh:mt* allruns ux uy nz)))
    (cond
      ((null rs) (setq ok nil))
      ((cadr rs) (setq fits (append fits (list (cadr rs))) made (append (cddr rs) made))))
    ;; ong chinh giao GIUA doan nhanh (khong trung dau mut): co + ong dung, khoang chiem them vao fits de cat ong nhanh
    (if ok
      (if (setq ms (xsh:midriser pt run xa xb left xp jx jy tp fits *xsh:mt* ux uy nz))
        (setq fits (append fits (cadr ms)) made (append (cddr ms) made))
        (setq ok nil)))
    (setq occ (mapcar '(lambda (f) (list (nth 15 f) (nth 16 f))) fits))
    (setq mj (xsh:apexj g grps xp))        ; [MOI] vat goc tai dinh mai (nil = khong)
    ;; ong hut mat co (dau tuyen, hoac co nam qua dinh theo ong nhanh) -> keo toi mat co
    (foreach f fits
      (if (member (nth 17 f) '("CO" "TEJ"))
        (if (< (nth 15 f) -1e29)
          (if (< 0.0 (- xa (nth 16 f)) (* 0.6 (xsec:fac))) (setq xa (nth 16 f)))
          (if (< 0.0 (- (nth 15 f) xb) (* 0.6 (xsec:fac))) (setq xb (nth 15 f))))))
    ;; cac khuc trong pham vi phia nay
    (setq ps nil)
    (foreach p run
      (if (> (- (min xb (cadr p)) (max xa (car p))) tol)
        (setq ps (cons (list (max xa (car p)) (min xb (cadr p)) (caddr p) (cadddr p)) ps))))
    (setq ps (reverse ps))
    (if ps
      (setq ps (cons (cons xa (cdr (car ps))) (cdr ps))
            ps (reverse ps)
            ps (cons (list (car (car ps)) xb (caddr (car ps)) (cadddr (car ps))) (cdr ps))
            ps (reverse ps)))
    ;; con thu tai moi cho doi cap ong
    (setq i 0 n (length ps))
    (while (and ok (< i (1- n)))
      (setq p (nth i ps) q (nth (1+ i) ps) bx (cadr p)
            s (if (> (caddr p) (caddr q)) 1.0 -1.0)
            big (max (caddr p) (caddr q)) sml (min (caddr p) (caddr q))
            nm (xsh:ctname big sml)
            info (cdr (assoc nm *xsh:red*)))
      (cond
        ((xsh:nearmain bx mains) (setq *xsh:rnote* (cons (strcat nm ": doi cap ong ngay tai ong chinh - khong dat con thu") *xsh:rnote*)))
        ((null info) (setq *xsh:rnote* (cons (strcat nm ": thieu du lieu block - khong dat con thu") *xsh:rnote*)))
        (T
         (setq pb (car info) pm (cadr info)
               ax (xsec:sub pm pb) len (sqrt (xsec:dt ax ax)) lenx (* len (cos ph))
               bigx (xsh:redpos bx s big lenx fits) smx (+ bigx (* s lenx)))
         (if (or (< (min bigx smx) (- xa tol)) (> (max bigx smx) (+ xb tol)))
           (setq *xsh:rnote* (cons (strcat nm ": khong du cho de dat con thu (sat tuong / dinh / dau tuyen)") *xsh:rnote*))
           (progn
             (setq w (if (> s 0) ph (+ ph pi))                  ; huong tu dau lon sang dau nho
                   rt (- w (atan (cadr ax) (car ax)))
                   ya (+ jy (* (- bigx jx) tp))
                   e (xsh:put nm pt
                              (- bigx (- (* (car pb) (cos rt)) (* (cadr pb) (sin rt))))
                              (- ya (+ (* (car pb) (sin rt)) (* (cadr pb) (cos rt))))
                              rt ux uy nz (cadddr (if (> s 0) p q)) 1.0 1.0))
             (if e
               (progn
                 (setq made (cons e made) occ (cons (list (min bigx smx) (max bigx smx)) occ) *xsh:nred* (1+ *xsh:nred*))
                 ;; ranh gioi 2 khuc doi ve 2 mat con thu
                 (setq p (list (car p) (min bigx smx) (caddr p) (cadddr p))
                       q (list (max bigx smx) (cadr q) (caddr q) (cadddr q))
                       ps (xsh:setnth (xsh:setnth ps i p) (1+ i) q)))
               (setq ok nil))))))
      (setq i (1+ i)))
    ;; 2 duong song song moi khuc, da tru phan phu kien chiem
    (foreach p ps
      (setq r2 (/ (xsp:mm2du (xsp:odof (caddr p))) 2.0) nx (- (sin ph)) ny (cos ph) lay (cadddr p))
      (foreach seg (xsh:cutiv (car p) (cadr p) occ tol)
        (setq ya (+ jy (* (- (car seg) jx) tp)) yb (+ jy (* (- (cadr seg) jx) tp)))
        (foreach sg (list 1.0 -1.0)
          (setq pa (list (+ (car seg) (* sg r2 nx)) (+ ya (* sg r2 ny)))
                pb2 (list (+ (cadr seg) (* sg r2 nx)) (+ yb (* sg r2 ny))))
          (if (eq *xsp:bay* 2)   ; [MOI] mai 2: noi voi dau ong cua mai 1 tai vach giua (rang mai)
            (setq vv (xsh:valley pt seg ya yb ph r2 lay sg pa pb2) pa (car vv) pb2 (cadr vv)))
          (if mj   ; dau doan nam tai dinh mai -> thay bang diem vat goc
            (cond
              ((and left (equal (cadr seg) xp (* 10.0 tol)))
               (setq pb2 (xsh:mpt xp (caddr mj) (car mj) (cadr mj) r2 sg)))
              ((and (not left) (equal (car seg) xp (* 10.0 tol)))
               (setq pa (xsh:mpt xp (caddr mj) (car mj) (cadr mj) r2 sg)))))
          (if ok
            (if (setq e (xsh:pladd (xsec:mkline (xsec:u2w pt (car pa) (cadr pa))
                                     (xsec:u2w pt (car pb2) (cadr pb2)) (xsec:flay lay))))
              (setq made (cons e made))
              (setq ok nil)))
          (if (and e *xsp:need2* (not (eq *xsp:bay* 2)))      ; [MOI] mai 1 cua hang muc 2 mai: ghi dau mep de noi voi mai 2
            (xsh:vrecord e sg pt seg ya yb ph r2 lay)))))
    (if (and ok *xsh:hanginfo*)
      (setq made (append (xsh:hangrun pt fits ps occ ph ux uy nz wd xp h1 h2) made))))
  (if ok
    (foreach a asms
      (if (and *xsh:hanginfo* (= (nth 7 a) "C"))
        (setq *xsh:hskip* (xsp:addskip "ong nhanh vuong goc mat cat - khong co truc ong doc mat cat de dat ty treo" *xsh:hskip*)))))
  (if ok
    (cons T made)
    (progn (foreach e made (vl-catch-all-apply 'entdel (list e))) nil))
)
(defun xsh:setnth (lst n v / i)
  (setq i -1)
  (mapcar '(lambda (x) (setq i (1+ i)) (if (= i n) v x)) lst)
)

;; ---------------- ty treo ong nhanh (block MCTYTREO) ----------------
;; Kiem tra block MCTYTREO (khong bao gio chan ve phan con lai neu thieu block).
;; Dat *xsh:hanginfo* = (x0 y0 x1 y1) hop bao o xoay 0, ti le 1; hoac nil + *xsh:hmiss* neu thieu / loi.
(defun xsh:hangchk ( / bb x0 y0 x1 y1)
  (setq *xsh:hanginfo* nil *xsh:hmiss* nil)
  (cond
    ((not (xlib:need *xsh:hangblk*))
     (setq *xsh:hmiss* *xsh:hangblk*)
     (princ (strcat "\n[PCXSECSPK] CANH BAO: thieu block '" *xsh:hangblk* "' (" (xlib:why) ") - bo qua ve ty treo (khong tu tao block thay the)."))
     nil)
    ((or (null (setq bb (xsh:blkbox *xsh:hangblk*)))
         (<= (- (car (cadr bb)) (car (car bb))) (xsec:tolp))
         (<= (- (cadr (cadr bb)) (cadr (car bb))) (xsec:tolp)))
     (setq *xsh:hmiss* (strcat *xsh:hangblk* " (khong doc duoc hop bao block)"))
     (princ (strcat "\n[PCXSECSPK] CANH BAO: khong doc duoc hop bao block '" *xsh:hangblk* "' - bo qua ve ty treo."))
     nil)
    (T
     (setq x0 (car (car bb)) y0 (cadr (car bb)) x1 (car (cadr bb)) y1 (cadr (cadr bb))
           *xsh:hanginfo* (list x0 y0 x1 y1))
     (princ (strcat "\n[PCXSECSPK] Block " *xsh:hangblk* ": rong " (rtos (- x1 x0) 2 1) ", cao " (rtos (- y1 y0) 2 1)
                    " " *rb:un* " (ymin = " (rtos y0 2 2) ")."))
     *xsh:hanginfo*))
)
;; Hop bao cuc bo (xmin ymin xmax ymax) cua 1 INSERT da ve tren mat cat (pt = goc mat cat UCS)
(defun xsh:locbox (e pt / bb a b)
  (if (setq bb (xsp:bbox e))
    (progn
      (setq a (trans (car bb) 0 1) b (trans (cadr bb) 0 1))
      (list (- (min (car a) (car b)) (car pt))
            (- (min (cadr a) (cadr b)) (cadr pt))
            (- (max (car a) (car b)) (car pt))
            (- (max (cadr a) (cadr b)) (cadr pt)))))
)
(defun xsh:boxovl (b1 b2)
  (and (< (nth 0 b1) (nth 2 b2)) (> (nth 2 b1) (nth 0 b2))
       (< (nth 1 b1) (nth 3 b2)) (> (nth 3 b1) (nth 1 b2)))
)
;; Hop bao cuc bo cua block MCTYTREO (x0 y0 x1 y1) dat tai (ix iy), khong xoay (goc 0)
(defun xsh:hangbox (ix iy x0 y0 x1 y1)
  (list (+ ix x0) (+ iy y0) (+ ix x1) (+ iy y1))
)
;; Thu dat 1 ty treo cach (sx sy) khoang hd doc truc ong nhanh ve phia sg (+1/-1).
;; Khong xoay block ty treo (goc 0); tam ngang di qua (hx, hy) va om lay ong nhanh.
;; Tra (T ename (hx hy)) | ("DUP") | ("ERR" . ly-do)
(defun xsh:hangtry (pt sx sy sg hd ps occ ph ux uy nz wd xp h1 h2 / info x0 y0 x1 y1 w h cph sph cxoff hx hy ha hb tol p hit segs od r2 lay ix iy hbox duptol e)
  (setq info *xsh:hanginfo* x0 (nth 0 info) y0 (nth 1 info) x1 (nth 2 info) y1 (nth 3 info)
        w (- x1 x0) h (- y1 y0) cxoff (/ (+ x0 x1) 2.0)
        cph (cos ph) sph (sin ph)
        tol (xsec:tolg)
        hx (+ sx (* sg hd cph)) hy (+ sy (* sg hd sph))
        ix (- hx cxoff)
        ha (+ ix x0) hb (+ ix x1)
        duptol (max w (* 0.05 (xsec:fac))))
  (foreach p ps
    (if (and (null hit) (>= hx (- (car p) tol)) (<= hx (+ (cadr p) tol)))
      (setq hit p)))
  (cond
    ((vl-some '(lambda (q) (< (distance (list hx hy) q) duptol)) *xsh:hplaced*)
     (list "DUP"))
    ((null hit)
     (cons "ERR" "vi tri ty treo nam ngoai pham vi ong nhanh"))
    ((progn
       (setq segs (xsh:cutiv (car hit) (cadr hit) occ tol))
       (not (vl-some '(lambda (s) (and (>= ha (- (car s) tol)) (<= hb (+ (cadr s) tol)))) segs)))
     (cons "ERR" "khong du khoang trong (vuong te / co / con thu / dau tuyen)"))
    (T
     (setq od (xsp:mm2du (xsp:odof (caddr hit))) r2 (/ od 2.0) lay (cadddr hit)
           iy (if (>= y0 (* -0.05 h)) (- hy (* 0.65 od)) hy)
           hbox (xsh:hangbox ix iy x0 y0 x1 y1))
     (cond
       ((or (<= (- hy r2) 0.0) (>= (+ hy r2) (xsp:roofy hx wd xp h1 h2)))
        (cons "ERR" "vi tri ty treo vuot ra ngoai gioi han san / mai"))
       ((vl-some '(lambda (b) (xsh:boxovl hbox b)) *xsh:mboxes*)
        (cons "ERR" "trung block ong chinh MCONGCHINH"))
       ((vl-some '(lambda (b) (xsh:boxovl hbox b)) *xsh:sboxes*)
        (cons "ERR" "trung block dau phun MCDAUPHUN"))
       ((setq e (xsh:put *xsh:hangblk* pt ix iy 0.0 ux uy nz lay 1.0 1.0))
        (list T e (list hx hy)))
       (T (cons "ERR" (strcat "khong chen duoc block " *xsh:hangblk*))))))
)
;; Ve ty treo cho cac dau phun tren 1 tuyen ong nhanh doc mat cat
(defun xsh:hangrun (pt fits ps occ ph ux uy nz wd xp h1 h2 / hd made f sx sy dirs res done why)
  (setq hd (xsh:hangdu))
  (if (and hd (> hd 0.0))
    (foreach f fits
      (if (and (nth 1 f) (member (nth 17 f) '("TE" "CO")))
        (progn
          (setq sx (car (car f)) sy (cadr (car f))
                dirs (cond
                       ((= (nth 17 f) "CO")
                        (if (< (nth 15 f) -1e29) '(1.0) '(-1.0)))
                       (T '(1.0 -1.0)))
                done nil why nil)
          (foreach sg dirs
            (if (not done)
              (progn
                (setq res (xsh:hangtry pt sx sy sg hd ps occ ph ux uy nz wd xp h1 h2))
                (cond
                  ((eq (car res) T)
                   (setq made (cons (cadr res) made)
                         *xsh:hplaced* (cons (caddr res) *xsh:hplaced*)
                         *xsh:nhang* (1+ *xsh:nhang*)
                         done T))
                  ((= (car res) "DUP")
                   (setq *xsh:hskip* (xsp:addskip "trung vi tri ty treo da dat (nhieu dau phun gan nhau)" *xsh:hskip*)
                         done T))
                  (T (setq why (cdr res)))))))
          (if (and (not done) why)
            (setq *xsh:hskip* (xsp:addskip why *xsh:hskip*)))))))
  made
)

;; Chuan bi (truoc khi chon diem dat): nil = khong chon dau phun ; ERR = loi toan cuc (khong ve gi) ; (hds ho dd)
;;  hds = ((x dir ename)...)  ho = ((dir off alpha state)...)  dd = khoang cach d (don vi ban ve)
(defun xsh:prep (m u t1 t2 mls / ens dd ref err hc hds dirs d st r ho sz)
  (setq *xsh:skip* nil *xsh:cnt* nil *xsh:coll* 0 *xsh:on* nil ens (xsh:winheads *xsec:cw*))
  (cond
    ((null ens) nil)
    (T
     (setq *xsh:on* T)
     (cond
       ((null (setq dd (xsh:distget)))
        (princ "\n[PCXSECSPK] Khoang cach dau phun - mai khai bao KHONG hop le (phai la so > 0 + mm / cm / m) - chay PCXSETSPK. Khong ve gi.") 'ERR)
       ((eq (setq ref (xsh:refget)) 'BAD)
        (princ "\n[PCXSECSPK] Goc truc chuan MCDAUPHUN khai bao khong phai so - chay PCXSETSPK. Khong ve gi.") 'ERR)
       ((setq err (xsp:blkchk *xsh:blk*))
        (princ (strcat "\n[PCXSECSPK] LOI block MCDAUPHUN: " err ". Khong ve gi.")) 'ERR)
       (T
        (setq dd (xsh:distdu)
              hc (xsh:collect ens m u t1 t2) hds (car hc) *xsh:skip* (cadr hc) dirs nil ho nil)
        (foreach r hds (if (not (member (cadr r) dirs)) (setq dirs (cons (cadr r) dirs))))
        (foreach d (reverse dirs)
          (setq st (rb:regr (if (= d "UP") "XSpkVisUp" "XSpkVisDn")))
          (cond
            ((null st)
             (setq hds (xsh:dropdir hds d (strcat "chua khai bao visibility state huong " (xsh:lbl d) " cua MCDAUPHUN (PCXSETSPK)"))))
            (T
             (setq r (xsh:probe st ref))
             (cond
               ((null (car r))
                (setq hds (xsh:dropdir hds d (strcat "MCDAUPHUN state '" st "': " (cdr r)))))
               ((null (xsh:wh st))
                (setq hds (xsh:dropdir hds d (strcat "MCDAUPHUN state '" st "': khong do duoc kich thuoc (hop bao) de dat nhanh / te"))))
               (T (setq ho (cons (list d (car (car r)) (cadr (car r)) st (xsh:wh st)) ho)))))))
        ;; ong nhanh + nhanh DN25 + te: gan dau phun voi ong nhanh, kiem tra block te
        (setq *xsh:flip* nil *xsh:att* nil *xsh:tee* nil *xsh:elb* nil *xsh:red* nil *xsh:nasm* 0)
        (setq hds (xsh:attach hds m u t1 mls))
        (setq hds (xsh:typical hds m u))
        (xsh:unitnote)
        (foreach r ho
          (setq sz (xsh:size (cadddr r)))
          (if sz
            (progn
              (setq sz (* sz (if hds (xsh:scale (caddr (car hds))) 1.0)))
              (princ (strcat "\n[PCXSECSPK] MCDAUPHUN (" (xsh:lbl (car r)) "): kich thuoc sau he so " (rtos (xsh:scale nil) 2 2) " = "
                             (rtos sz 2 1) " " *rb:un* ", be rong mat cat = " (rtos (- t2 t1) 2 1) " " *rb:un*
                             " (" (rtos (* 100.0 (/ sz (- t2 t1))) 2 2) "%)."))
              (if (> sz (* 0.25 (- t2 t1)))
                (princ "\n  CANH BAO: dau phun lon bat thuong so voi mat cat - giam he so bang PCXSPKSCALE."))
              (if (< sz (* 0.01 (- t2 t1)))
                (princ "\n  Luu y: dau phun kich thuoc that rat nho so voi mat cat; muon de nhin hon dung PCXSPKSCALE (vi du 5 hoac 10).")))))
        (if (xsh:fitcheck hds (- t2 t1))
          (quote ERR)
          (progn
            (if hds (xsh:hangchk))
            (list hds ho dd)))))))
)

;; Phia mai ma cum dau phun xoay theo: T = mai trai. Binh thuong theo vi tri dau phun so voi dinh;
;; rieng dau phun CUOI tuyen nam sat dinh (<= 0.5 m) ma ong nhanh cua no nam o mai ben kia -> xoay theo mai cua ONG NHANH.
(defun xsh:isleft (x xp wd en / att run es lim)
  (setq att (cdr (assoc en *xsh:att*)) lim (* 0.5 (xsec:fac)))
  (if (and att (= (nth 3 att) "L") (setq run (nth 4 att)))
    (progn
      (if *xsh:flip* (setq run (xsh:mirror run wd)))
      (setq es (xsh:endside run x))))
  (cond
    ((and (= es "R") (> x xp) (<= (- x xp) lim) (< (car (car run)) (- xp (xsec:tolg)))) T)      ; ong den tu mai trai
    ((and (= es "L") (<= x xp) (<= (- xp x) lim) (> (cadr (last run)) (+ xp (xsec:tolg)))) nil)  ; ong den tu mai phai
    (T (<= x xp)))
)

;; Tinh vi tri + goc xoay tung dau phun tren mat cat DA CHOT (sau Lat). Tra ((x dir en cx cy theta) ...)
(defun xsh:layout (hds wd xp h1 h2 d ho / out h x left moved sl sr cs os a b phi yr cy dc dto th tol nm lst res inv dh)
  (setq tol (* 5.0 (xsec:tolp)) out nil
        sl (list (list 0.0 h1) (list xp h2))
        sr (list (list xp h2) (list wd h1)))
  (foreach h hds
    (setq x (car h) nm (rb:blkname (caddr h))
          ;; [NOC GIO] dau phun trong pham vi noc gio: dung mai noc gio, cach mai <= 300 mm
          inv  (and *xsp:vseg* (<= (- (car *xsp:vseg*) tol) x) (<= x (+ (cadr *xsp:vseg*) tol)))
          left (if inv (<= x xp) (xsh:isleft x xp wd (caddr h)))
          moved (if inv nil (not (eq left (<= x xp))))         ; dau phun cuoi theo ong nhanh qua dinh
          cs (if inv (if left (nth 2 *xsp:vseg*) (nth 3 *xsp:vseg*)) (if left sl sr))
          os (if inv (if left (nth 3 *xsp:vseg*) (nth 2 *xsp:vseg*)) (if left sr sl))
          dh (if inv (min d (* 0.3 (xsec:fac))) d)
          a (car cs) b (cadr cs)
          phi (atan (- (cadr b) (cadr a)) (- (car b) (car a)))
          yr (+ (cadr a) (* (- (cadr b) (cadr a)) (/ (- x (car a)) (- (car b) (car a)))))
          cy (- yr (/ dh (cos phi)))
          dc (rb:dseg (list x cy) a b)
          dto (rb:dseg (list x cy) (car os) (cadr os)))
    (cond
      ((and (not moved) (> (abs (- dc dh)) tol))
       (setq *xsh:skip* (xsp:addskip (strcat "block '" nm "': chan duong vuong goc ha tu tam xuong mai nam ngoai doan mai chua vi tri (sat chan mai / dinh) - khong xac dinh duoc khoang cach d") *xsh:skip*)))
      ((and (not moved) (< dto (- dh tol)))
       (setq *xsh:skip* (xsp:addskip (strcat "block '" nm "': tam gan doan mai kia hon khoang cach d (sat dinh mai)") *xsh:skip*)))
      ((<= cy 0.0)
       (setq *xsh:skip* (xsp:addskip (strcat "block '" nm "': tam dau phun thap hon / bang san (mai qua thap so voi khoang cach d)") *xsh:skip*)))
      (T
       ;; [FIX] goc xoay = (goc mai - goc truc chuan) - 270 do, KHONG quy ve (-90,90] (xsh:norm). Truoc day norm la modulo 180:
       ;; khi (phi - alpha) vuot -90 (vd truc chuan ~90 do, mai doc ben phai phi < 0) no nhay 180 do -> dau phun ben do bi nguoc.
       ;; Khong norm -> goc lien tuc theo phi, 2 mai dung dau phun cung huong, chi nghieng theo do doc mai.
       (if inv
         ;; [NOC GIO] dau phun thang dung (goc mai = 0) tren ong dung tu tuyen ong nhanh
         (setq th  (- (- 0.0 (cadr (cdr (assoc (cadr h) ho)))) (* 1.5 pi))
               res (xsh:ventasm x cy (cadr h) (caddr h) (assoc (cadr h) ho) wd xp h1 h2 sl sr d))
         (setq th  (- (- phi (cadr (cdr (assoc (cadr h) ho)))) (* 1.5 pi))
               res (xsh:asm x cy phi (cadr h) (caddr h) (assoc (cadr h) ho) wd xp h1 h2)))
       (if (car res)
         (setq out (cons (list x (cadr h) (caddr h) x cy th (if inv (nth 11 (car res)) phi) (car res)) out))
         (setq *xsh:skip* (xsp:addskip (strcat "block '" nm "': " (cdr res)) *xsh:skip*))))))
  (setq out (vl-sort out '(lambda (p q) (< (car p) (car q)))) *xsh:coll* 0 lst out)
  (while (cdr lst)
    (if (< (- (car (cadr lst)) (car (car lst))) (xsec:tolp)) (setq *xsh:coll* (1+ *xsh:coll*)))
    (setq lst (cdr lst)))
  out
)

;; [FIX] TI LE chen MCDAUPHUN. Do tu ban ve that: block MCDAUPHUN co don vi = INSUNITS (mm) va tren mat cat
;; (don vi ban ve) duoc ve KICH THUOC THAT -> mac dinh scale 1.0. KHONG nhan ti le ban ve *rb:dscv*: nhan se
;; lam block lon hon ca mat cat (da gap: 34743 mm tren mat cat rong 26600 mm).
;; Muon hien to hon: dat he so hien thi bang lenh PCXSPKSCALE (registry XSpkScale, > 0); khong khai bao -> 1.0.
(defun xsh:scale (en / s v)
  (setq s (rb:regr "XSpkScale"))
  (if (and s (setq v (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2)) (> v 1e-9)) v 1.0)
)
(defun c:PCXSPKSCALE ( / cur v)
  (setq cur (xsh:scale nil))
  (setq v (getreal (strcat "\nHe so hien thi block MCDAUPHUN tren mat cat (1 = kich thuoc that) <" (rtos cur 2 2) ">: ")))
  (cond ((null v) (princ (strcat "\nGiu nguyen: " (rtos cur 2 2))))
        ((<= v 0.0) (princ "\nHe so phai > 0."))
        (T (rb:regw "XSpkScale" (rtos v 2 4)) (princ (strcat "\nDa dat he so MCDAUPHUN = " (rtos v 2 4) " (ap dung cho lan ve PCXSECSPK sau)."))))
  (princ)
)

;; Kich thuoc lon nhat (ti le 1) cua phan dang hien theo state st cua MCDAUPHUN: so sanh voi be rong mat cat (chi canh bao)
(defun xsh:size (st / en obj r bb res)
  (if (setq en (xsp:insn *xsh:blk* '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
    (progn
      (setq obj (vlax-ename->vla-object en))
      (if (null (xsp:setvis obj (strcase st)))
        (if (setq bb (xsp:bbox en))
          (setq res (max (abs (- (car (cadr bb)) (car (car bb)))) (abs (- (cadr (cadr bb)) (cadr (car bb))))))))
      (vl-catch-all-apply 'entdel (list en))))
  res
)

;; Chan doan don vi block (chi in ra): don vi dinh nghia block (BlockUnits) so voi INSUNITS cua ban ve
(defun xsh:unitnote ( / r)
  (setq r (vl-catch-all-apply '(lambda ()
            (vla-get-units (vla-item (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object))) *xsh:blk*)))))
  (if (not (vl-catch-all-error-p r))
    (princ (strcat "\n[PCXSECSPK] Don vi block " *xsh:blk* " (ma don vi AutoCAD): " (itoa r)
                   " | INSUNITS ban ve: " (itoa (getvar "INSUNITS")) " (cung don vi -> chen scale 1 la kich thuoc that)")))
)

;; [FIX] Mai = 1 LWPOLYLINE 3 dinh (chan trai - DINH - chan phai), bat sinh duong (plinegen, nhom 70 = 128).
;; Truoc day 2 LINE roi nhau: moi LINE bat dau lai mau net dut cua linetype layer nen tai dinh / tai chan tuong
;; hien khe ho. Dinh la 1 diem duy nhat (tinh 1 lan) nen 2 canh gap nhau chinh xac. a apex b: WCS. Tra ename hoac nil.
(defun xsp:mkroof (a apex b lay nz / oa oc ob r)
  (setq oa (trans a 0 nz) oc (trans apex 0 nz) ob (trans b 0 nz))
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER") '(370 . -1)
                        '(100 . "AcDbPolyline") '(90 . 3) '(70 . 128) (cons 38 (caddr oa))
                        (cons 10 (list (car oa) (cadr oa)))
                        (cons 10 (list (car oc) (cadr oc)))
                        (cons 10 (list (car ob) (cadr ob)))
                        (cons 210 nz)))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)

;; ---------------- ve (thay xsp:draw / xsp:place / xsp:run0 / xsp:report cu) ----------------
;; ---------------- [FIX] MCONGCHINH: doan MAU XANH huong ve tuong bao GAN NHAT (bang thong so FLIP cua dynamic block) ----------------
;; Block MCONGCHINH la dynamic block co Visibility + Flip -> KHONG mirror bang scale am; doi trang thai Flip (thong so ghi duoc
;; co ten *FLIP*/*LAT*/*MIRROR*; neu ten khac: go (setq *xsp:fname* "TEN THONG SO") truoc khi chay).
;; "Mau xanh" = mau layer TUONG BAO; khong thay thuc the mau do thi thu ACI 5. Moi trang thai (mac dinh / lat) duoc do rieng:
;; chen thu o scale 1, goc 0, layer ong that, visibility DN that (+ Flip), do TAM (hop bao) va NO ban thu de lay doan xanh dang hien.
;; Diem chen luc lat dung TAM cua trang thai lat -> tam block van nam dung vi tri ong chinh.
(defun xsp:laycol (ln / d)
  (if (and ln (setq d (tblsearch "LAYER" ln)) (assoc 62 d)) (abs (cdr (assoc 62 d))))
)
(defun xsp:effcol (o ilay / c ly)
  (setq c (vl-catch-all-apply 'vla-get-color (list o)))
  (if (vl-catch-all-error-p c)
    nil
    (cond
      ((= c 256)
       (setq ly (vl-catch-all-apply 'vla-get-layer (list o)))
       (if (vl-catch-all-error-p ly) nil (xsp:laycol ly)))
      ((= c 0) (xsp:laycol ilay))
      (T c)))
)
(defun xsp:objx (o / mn mx r)               ; (xmin xmax) WCS cua 1 doi tuong VLA, nil neu khong doc duoc
  (setq r (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx)))
  (if (or (vl-catch-all-error-p r) (null mn) (null mx))
    nil
    (list (car (vlax-safearray->list mn)) (car (vlax-safearray->list mx))))
)
;; thong so LAT (Flip) ghi duoc cua dynamic block (khong phai Visibility); nil neu khong co
(defun xsp:flipprop (obj / lst p nm out)
  (setq lst (bm:props obj))
  (if (listp lst)
    (foreach p lst
      (if (and (null out) (equal (vla-get-readonly p) :vlax-false))
        (progn
          (setq nm (strcase (vla-get-propertyname p)))
          (if (and (not (wcmatch nm "*VISIBILITY*"))
                   (if (and *xsp:fname* (/= *xsp:fname* ""))
                     (= nm (strcase *xsp:fname*))
                     (wcmatch nm "*FLIP*,*LAT*,*MIRROR*")))
            (setq out p))))))
  out
)
;; gia tri Flip NGUOC voi trang thai hien tai: (gia-tri . kieu-variant) hoac nil
(defun xsp:flipalt (p / cv cur ty alt v)
  (setq cv (vl-catch-all-apply 'vla-get-value (list p)))
  (if (not (vl-catch-all-error-p cv))
    (progn
      (setq cur (vlax-variant-value cv) ty (vlax-variant-type cv))
      (cond
        ((numberp cur) (setq alt (if (zerop (fix cur)) 1 0)))
        ((= (type cur) 'STR)
         (foreach v (ex:propallowed p)
           (if (and (null alt) (= (type v) 'STR) (/= (strcase v) (strcase cur))) (setq alt v)))))
      (if alt (cons alt ty))))
)
;; dat Flip = fv (gia-tri . kieu); nil = OK, nguoc lai chuoi loi
(defun xsp:flipset (obj fv / p r)
  (cond
    ((null (setq p (xsp:flipprop obj))) "block khong co thong so Flip ghi duoc")
    (T
     (setq r (vl-catch-all-apply 'vla-put-value
               (list p (vlax-make-variant (if (= (cdr fv) vlax-vbDouble) (float (car fv)) (car fv)) (cdr fv)))))
     (if (vl-catch-all-error-p r)
       (strcat "khong dat duoc Flip: " (vl-catch-all-error-message r))
       (progn (vl-catch-all-apply 'vla-update (list obj)) nil))))
)
;; Do 1 trang thai (visibility dn, Flip = fv hoac mac dinh neu nil): (tam-lech doan-xanh mau-dung mau-thay) hoac nil
;;   tam-lech = (cx cy cz) = tam hop bao - diem chen ; doan-xanh = -1 (phia -X cua tam) | 1 (phia +X) | nil
(defun xsp:state (dn lay wcols fv / en obj bb off arr lst o bx rows nb bmin bmax d bd used seen r col)
  (if (setq en (xsp:insn *xsp:blk* '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) lay))
    (progn
      (setq obj (vlax-ename->vla-object en))
      (if (and (null (xsp:setvis obj dn))
               (or (null fv) (null (xsp:flipset obj fv)))
               (setq bb (xsp:bbox en)))
        (progn
          (setq off (mapcar '(lambda (a b) (/ (+ a b) 2.0)) (car bb) (cadr bb)))
          (setq arr (vl-catch-all-apply 'vla-explode (list obj)))
          (if (not (vl-catch-all-error-p arr))
            (progn
              (setq lst (vl-catch-all-apply 'vlax-safearray->list (list (vlax-variant-value arr))))
              (if (vl-catch-all-error-p lst) (setq lst nil))
              (foreach o lst
                (if (setq bx (xsp:objx o))
                  (setq rows (cons (list (xsp:effcol o lay) (car bx) (cadr bx)) rows))))
              (foreach o lst (vl-catch-all-apply 'vla-delete (list o)))))))
      (vl-catch-all-apply 'entdel (list en))))
  (if off
    (progn
      (foreach r rows (if (and (car r) (not (member (car r) seen))) (setq seen (cons (car r) seen))))
      (foreach col wcols
        (if (null used)
          (progn
            (setq nb 0 bmin nil bmax nil)
            (foreach r rows
              (if (and (car r) (= (car r) col))
                (setq nb (1+ nb)
                      bmin (if bmin (min bmin (cadr r)) (cadr r))
                      bmax (if bmax (max bmax (caddr r)) (caddr r)))))
            (if (> nb 0) (setq used col)))))
      (if used
        (progn
          (setq d (- (/ (+ bmin bmax) 2.0) (car off)))
          (cond ((> d (xsec:tolg)) (setq bd 1)) ((< d (- (xsec:tolg))) (setq bd -1)))))
      (list off bd used seen)))
)
(defun xsp:sidetxt (s)
  (cond
    ((null s) "khong do duoc")
    ((equal (cadr s) 1) "doan xanh ben PHAI (+X)")
    ((equal (cadr s) -1) "doan xanh ben TRAI (-X)")
    ((caddr s) "doan xanh doi xung quanh tam (khong xac dinh)")
    (T (strcat "khong thay doan mau layer tuong / ACI 5; mau thay duoc: "
               (if (cadddr s) (apply 'strcat (mapcar '(lambda (x) (strcat (itoa x) " ")) (cadddr s))) "khong co"))))
)
;; thong tin 2 trang thai (mac dinh / lat) cua block cho (dn, layer ong, layer tuong): (s0 s1 fv) ; co nho
(defun xsp:flipinfo (dn lay wlay / key g wcol wcols en obj p fv s0 s1 names res assumed)
  (setq wcol (xsp:laycol wlay) key (list dn lay wcol))
  (cond
    ((setq g (assoc key *xsp:bcache*)) (cdr g))
    (T
     (setq wcols (cond ((numberp *xsp:segcol*) (list (fix *xsp:segcol*)))
                       ((and wcol (/= wcol 5)) (list wcol 5))
                       (T '(5))))
     (if (setq en (xsp:insn *xsp:blk* '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) lay))
       (progn
         (setq obj (vlax-ename->vla-object en))
         (if (null (xsp:setvis obj dn))
           (progn
             (if (setq p (xsp:flipprop obj)) (setq fv (xsp:flipalt p)))
             (setq names (bm:propnames obj))))
         (vl-catch-all-apply 'entdel (list en))))
     (setq s0 (xsp:state dn lay wcols nil)
           s1 (if fv (xsp:state dn lay wcols fv))
           assumed nil)
     ;; khong nhan dien duoc doan xanh theo mau o ca 2 trang thai -> dung quy uoc *xsp:defdir*: trang thai Flip MAC DINH
     ;; cua block quay doan xanh ve phia defdir (-1 = trai, 1 = phai); trang thai lat thi nguoc lai
     (if (and s0 s1 fv (null (cadr s0)) (null (cadr s1)) (member *xsp:defdir* '(-1 1)))
       (setq assumed T
             s0 (list (car s0) *xsp:defdir* (caddr s0) (cadddr s0))
             s1 (list (car s1) (- *xsp:defdir*) (caddr s1) (cadddr s1))))
     (setq res (list s0 s1 fv))
     (setq *xsp:binfo*
           (cons (strcat dn " (layer " lay "): mac dinh " (xsp:sidetxt s0)
                         (if assumed
                           (strcat " [GIA DINH: khong nhan dien duoc doan xanh theo mau, coi trang thai mac dinh quay ve tuong "
                                   (if (= *xsp:defdir* -1) "TRAI" "PHAI") "; doi bang (setq *xsp:defdir* 1) hoac dat mau bang (setq *xsp:segcol* ACI)]")
                           "")
                         (if fv (strcat "; lat " (xsp:sidetxt s1))
                                (strcat "; KHONG tim thay thong so Flip (cac thong so: " (if names names "?")
                                        ") - dat ten bang (setq *xsp:fname* \"TEN\")")))
                 *xsp:binfo*))
     (setq *xsp:bcache* (cons (cons key res) *xsp:bcache*))
     res)
  )
)
;; Chon trang thai Flip de doan xanh quay ve phia want (-1 trai / 1 phai): nil = giu trang thai mac dinh,
;; (tam-lech-trang-thai-lat (gia-tri . kieu)) = can doi Flip
(defun xsp:pickflip (dn lay wlay want / info s0 s1 fv)
  (setq info (xsp:flipinfo dn lay wlay) s0 (car info) s1 (cadr info) fv (caddr info))
  (cond
    ((null s0) nil)
    ((equal (cadr s0) want) nil)
    ((and s1 fv (equal (cadr s1) want)) (list (car s1) fv))
    (T nil))
)

;; phia tuong gan nhat voi vi tri x (khoang cach tu chan tuong trai) tren mat cat rong wd: -1 = tuong trai, 1 = tuong phai, nil = cach deu
(defun xsp:wantdir (x wd / tol h)
  (setq tol (xsec:tolg) h (/ wd 2.0))
  (cond ((< x (- h tol)) -1) ((> x (+ h tol)) 1))
)

(defun xsp:draw (pt wd xp h1 h2 lwn lan pipes rd offs hds ho dd / sp made ok e s p ux uy nz pw lay why hl ang ca sa ux2 uy2 h ho1 cnt g sc rl rr rap off bd want fl)
  (setq sp (list (list 0.0 0.0 wd 0.0 "0")
                 (list 0.0 0.0 0.0 h1 lwn)
                 (list wd 0.0 wd h1 lwn))
        ux (trans '(1.0 0.0 0.0) 1 0 T) uy (trans '(0.0 1.0 0.0) 1 0 T) nz (trans '(0.0 0.0 1.0) 1 0 T)
        made nil ok T why nil
        hl (if hds (xsh:layout hds wd xp h1 h2 dd ho)))
  (rb:ubegin) (setq *xsp:u* T)
  (foreach s sp
    (if ok
      (if (setq e (xsec:mkline (xsec:u2w pt (nth 0 s) (nth 1 s)) (xsec:u2w pt (nth 2 s) (nth 3 s)) (nth 4 s)))
        (setq made (cons e made))
        (setq ok nil why "khong tao duoc doan san / tuong / mai"))))
  ;; mai: 1 polyline lien net, dinh tinh 1 lan (dung chung cho 2 canh)
  (if ok
    (progn
      (setq rl  (xsec:u2w pt 0.0 h1)
            rap (xsec:u2w pt xp h2)
            rr  (xsec:u2w pt wd h1))
      (if (setq e (if *xsp:rf*
                    (xsp:mkroofn (mapcar '(lambda (q) (xsec:u2w pt (car q) (cadr q))) *xsp:rf*) lan nz)
                    (xsp:mkroof rl rap rr lan nz)))
        (setq made (cons e made))
        (setq ok nil why "khong tao duoc duong mai"))))
  (setq *xsh:bcache* nil *xsh:binfo* nil *xsh:nflip* 0 *xsh:mboxes* nil *xsh:sboxes* nil)
  (foreach p pipes
    (if ok
      (progn
        ;; [FIX] doan xanh cua MCONGCHINH huong ve tuong bao GAN NHAT: doi trang thai Flip (dynamic block) khi dang quay ra xa tuong
        (setq pw   (xsec:u2w pt (car p) (xsp:mainy (car p) wd xp h1 h2 rd))
              lay  (if (tblsearch "LAYER" (caddr p)) (caddr p) "0")
              off  (cdr (assoc (nth 4 p) offs))
              want (xsp:wantdir (car p) wd)
              fl   (if want (xsp:pickflip (nth 4 p) lay lwn want))
              e    (xsp:ins (xsp:insat pw (if fl (car fl) off) ux uy nz) ux nz (xsec:flay lay)))
        (if e
          (progn
            (setq made (cons e made))
            (cond
              ((setq s (xsp:setvis (vlax-ename->vla-object e) (nth 4 p)))
               (setq ok nil why (strcat "layer " (caddr p) ": " s)))
              ((and fl (setq s (xsp:flipset (vlax-ename->vla-object e) (cadr fl))))
               (setq ok nil why (strcat "layer " (caddr p) ": " s)))
              (fl (setq *xsp:nflip* (1+ *xsp:nflip*))))
            (if (and ok (setq s (xsh:locbox e pt)))
              (setq *xsh:mboxes* (cons s *xsh:mboxes*))))
          (setq ok nil why (strcat "khong chen duoc block cho layer " (caddr p)))))))
  (foreach w (reverse *xsp:binfo*) (princ (strcat "\n[PCXSECSPK] MCONGCHINH " w ".")))
  (if (and ok (> *xsp:nflip* 0))
    (princ (strcat "\n[PCXSECSPK] Da doi Flip " (itoa *xsp:nflip*) " block MCONGCHINH de doan xanh quay ve tuong gan nhat.")))
  ;; dau phun MCDAUPHUN: tam tai (cx cy) cua mat cat, xoay theo mai, visibility theo huong nguon
  (foreach h hl
    (if ok
      (progn
        (setq ang (nth 5 h) ca (cos ang) sa (sin ang)
              ux2 (list (+ (* ca (car ux))  (* sa (car uy)))  (+ (* ca (cadr ux))  (* sa (cadr uy)))  (+ (* ca (caddr ux))  (* sa (caddr uy))))
              uy2 (list (+ (* (- sa) (car ux)) (* ca (car uy))) (+ (* (- sa) (cadr ux)) (* ca (cadr uy))) (+ (* (- sa) (caddr ux)) (* ca (caddr uy))))
              ho1 (assoc (cadr h) ho)
              pw  (xsec:u2w pt (nth 3 h) (nth 4 h))
              lay (cdr (assoc 8 (entget (nth 2 h))))
              lay (if (and lay (tblsearch "LAYER" lay)) lay "0")
              sc  (xsh:scale (nth 2 h))
              ;; tam hinh hoc do o ti le 1 -> nhan sc: diem chen = tam tinh toan - sc * (tam so voi diem chen)
              e   (xsp:insns *xsh:blk* (xsp:insat pw (mapcar '(lambda (v) (* sc v)) (cadr ho1)) ux2 uy2 nz) ux2 nz (xsec:flay lay) sc))
        (if e
          (progn
            (setq made (cons e made))
            (if (setq s (xsp:setvis (vlax-ename->vla-object e) (strcase (cadddr ho1))))
              (setq ok nil why (strcat "MCDAUPHUN state '" (cadddr ho1) "': " s))
              (if (setq s (xsh:locbox e pt))
                (setq *xsh:sboxes* (cons s *xsh:sboxes*)))))
          (setq ok nil why "khong chen duoc block MCDAUPHUN")))))
  ;; cum te / co + nhanh DN25 cho tung dau phun da dat
  (setq *xsh:seen* nil *xsh:nasm* 0 *xsh:nco* 0 *xsh:nred* 0 *xsh:rnote* nil *xsh:nris* 0 *xsh:nmid* 0 *xsh:ntee* 0 *xsh:grps* nil
        *xsh:nhang* 0 *xsh:hskip* nil *xsh:hplaced* nil
        *xsh:ey* 0.0   ; [DOI] khong con dung: cao do tung ong chinh nam trong *xsh:mt* (phan tu thu 3)
        *xsh:mt* (if hl (mapcar '(lambda (p) (list (car p) (xsh:maintop (nth 4 p)) (xsp:mainy (car p) wd xp h1 h2 rd))) pipes)))
  (foreach h hl
    (if (and ok (nth 7 h))
      (if (setq e (xsp:drawasm pt (nth 7 h) ux uy nz))
        (setq made (append e made) *xsh:nasm* (1+ *xsh:nasm*)
              *xsh:nco* (+ *xsh:nco* (if (= (nth 17 (nth 7 h)) "CO") 1 0)))
        (setq ok nil why "khong ve duoc cum te / co / nhanh DN25"))))
  ;; ong nhanh chay doc mat cat (ca tuyen) + con thu + ty treo
  (if ok
    (if (setq e (xsh:drawruns pt (vl-remove nil (mapcar '(lambda (h) (nth 7 h)) hl)) wd xp h1 h2 ux uy nz (mapcar 'car pipes)))
      (setq made (append (cdr e) made))
      (setq ok nil why "khong ve duoc ong nhanh / con thu")))
  (if (not ok)
    (foreach e made (vl-catch-all-apply 'entdel (list e))))
  (rb:uend) (setq *xsp:u* nil)
  (if ok
    (progn
      (setq *xsh:cnt* nil)
      (foreach h hl
        (if (setq g (assoc (cadr h) *xsh:cnt*))
          (setq *xsh:cnt* (subst (cons (car g) (1+ (cdr g))) g *xsh:cnt*))
          (setq *xsh:cnt* (cons (cons (cadr h) 1) *xsh:cnt*))))
      T)
    (progn (princ (strcat "\n[PCXSECSPK] LOI: " why " - da xoa cac doi tuong vua ve.")) nil))
)

;; "Lat" dao ca dinh mai, vi tri ong va vi tri dau phun
(defun xsp:place (wd xp h1 h2 lwn lan pipes rd offs hds ho dd / done pt r)
  (setq done nil pt nil)
  ;; [MOI] mai 2 (2 mai ghep): khong hoi diem, dat goc TRAI-DUOI sat vach giua cua mai 1; lat giong mai 1
  (if (and (eq *xsp:bay* 2) *xsp:p1*)
    (progn
      (if *xsp:flip1*
        (progn
          (setq xp (- wd xp)
                pipes (mapcar '(lambda (p) (cons (- wd (car p)) (cdr p))) pipes)
                hds   (mapcar '(lambda (p) (cons (- wd (car p)) (cdr p))) hds))
          (setq *xsh:flip* (not *xsh:flip*))))
      (setq pt (list (if *xsp:flip1* (- (car *xsp:p1*) wd) (+ (car *xsp:p1*) *xsp:wd1*))
                     (cadr *xsp:p1*) (caddr *xsp:p1*))
            done T)))
  (while (not done)
    (initget (if *xsm:on* "Lat Dung" "Lat"))
    (setq r (xsec:try 'getpoint
              (list (if *xsm:on*
                      (strcat "\nVi tri xuat mat cat " (xsm:label) " (goc TRAI-DUOI) [Lat trai/phai/Dung tat ca] <bo qua>: ")
                      "\nChon diem dat goc TRAI-DUOI cua mat cat [Lat trai/phai] <huy>: "))))
    (cond
      ((null r) (setq done T))
      ((= r "Dung") (setq *xsm:queue* nil done T))
      ((= (type r) 'STR)
       (setq xp (- wd xp)
             pipes (mapcar '(lambda (p) (cons (- wd (car p)) (cdr p))) pipes)
             hds   (mapcar '(lambda (p) (cons (- wd (car p)) (cdr p))) hds))
       (setq *xsh:flip* (not *xsh:flip*))
       (princ (strcat "\nDa lat trai/phai: dinh cach chan trai " (rtos xp 2 2) ".")))
      ((listp r) (setq pt r done T))))
  (cond
    ((null pt) (princ "\n[PCXSECSPK] Da huy - khong ve gi.") nil)
    ((progn (setq r (xsp:rfset wd xp h1 h2)) (= (type r) 'STR))
     (princ (strcat "\n[PCXSECSPK] " r " - khong ve gi.")) nil)
    ((xsp:draw pt wd xp h1 h2 lwn lan pipes rd offs hds ho dd)
     (princ (strcat "\n[PCXSECSPK] Da ve mat cat: B = " (rtos wd 2 1) ", dinh cach chan trai " (rtos xp 2 1)
                    ", cao den diem mai " (rtos h1 2 1) ", cao dinh " (rtos h2 2 1)
                    (if *xsp:rf* " [mai co NOC GIO]" " [mai doc 2 canh]") " (don vi ban ve: " *rb:un* "). " "San: layer 0; tuong: " lwn "; mai: " lan (if (xsec:fon) (strcat "; ong / dau phun / ty treo: " (xsec:seclay)) "") "."))
     (if (not (eq *xsp:bay* 2))
       (setq *xsp:p1* pt *xsp:wd1* wd *xsp:flip1* *xsh:flip*))   ; [MOI] nho de ghep mai 2
     ;; nen kien truc: co / khong noc gio theo dung ket qua nhan dien tai vi tri cat nay (g: cua xsp:run0)
     (pcnen:call pt wd xp h1 h2 g *xsh:flip* (if *xsp:rf* *xsp:vseg*) (if *xsp:rf* (cadr (nth 3 *xsp:rf*))))
     T)
    (T nil))
)

;; Phan tich + ve. w = vung quet WCS ; h1 h2 = don vi ban ve
(defun xsp:run0 (w h1 h2 / lwl lal lwn lan ml mls e rd g wd xp t1 m u pr ok skip nocross dns dn offs bad r n p hp hds ho dd)
  (setq lwl (if *rb:lw* (vl-remove "" (dr:split *rb:lw* "|")))
        lal (if *rb:la* (vl-remove "" (dr:split *rb:la* "|")))
        lwn (vl-some '(lambda (x) (if (tblsearch "LAYER" x) x)) lwl)
        lan (vl-some '(lambda (x) (if (tblsearch "LAYER" x) x)) lal)
        ml  (kb:mainlist)
        mls (vl-remove-if-not '(lambda (x) (tblsearch "LAYER" x)) ml)
        e   (kb:rdget)
        *xsh:skip* nil *xsh:cnt* nil *xsh:coll* 0 *xsh:on* nil
        *xsh:hanginfo* nil *xsh:hmiss* nil *xsh:nhang* 0 *xsh:hskip* nil *xsh:hplaced* nil)
  (cond
    ((or (null lwn) (null lan)) (princ "\n[PCXSECSPK] Layer TUONG BAO / DINH MAI khong con trong ban ve - hay khai bao lai.") nil)
    ((null w) (princ "\n[PCXSECSPK] Chua quet chon mat bang.") nil)
    ((null mls) (princ "\n[PCXSECSPK] Chua khai bao layer ONG CHINH (hoac layer khong con trong ban ve) - khong ve.") nil)
    ((null e) (princ "\n[PCXSECSPK] Chua khai bao KHOANG CACH tu tam ONG CHINH den DINH MAI hop le (so >= 0 + don vi mm / cm / m; chay PCXSETSPK / PCKHAIBAO) - khong ve.") nil)
    ((<= (car e) 0.0) (princ "\n[PCXSECSPK] KHOANG CACH tu tam ONG CHINH den DINH MAI phai > 0 - khong ve.") nil)
    ((setq r (xsp:blkcheck)) (princ (strcat "\n[PCXSECSPK] LOI block MCONGCHINH: " r ". Khong ve gi.")) nil)
    (T
     (if (< (length mls) (length ml))
       (princ (strcat "\n[PCXSECSPK] Bo qua layer ong chinh khong con trong ban ve: "
                      (apply 'strcat (mapcar '(lambda (x) (if (tblsearch "LAYER" x) "" (strcat x " "))) ml)))))
     (xsec:laywarn lwn) (xsec:laywarn lan)
     (setq rd (* (car e) (xsec:in2m (cadr e)) (xsec:fac)))   ; khoang cach tam ong -> dinh mai, don vi ban ve
     (if (setq g (xsp:geomroof w lwl lal))                 ; [MOI] hinh hoc mat cat + tu nhan dien kieu mai (dat *xsp:vent*)
       (progn
         (setq wd (car g) xp (cadr g) t1 (nth 2 g) m (nth 3 g) u (nth 4 g))
         (princ (strcat "\n[PCXSECSPK] Be rong giua 2 chan tuong B = " (rtos wd 2 1)
                        "; dinh cach chan trai " (rtos xp 2 1) " (don vi ban ve)."))
         (setq pr (xsp:pipes mls w m u t1 (+ t1 wd (if (and *xsp:need2* (not (eq *xsp:bay* 2))) (* 2.0 (xsec:tolp)) 0.0)))
               ok (car pr) skip (cadr pr) nocross (caddr pr))
         ;; [MOI] 2 mai: ong chinh nam dung tren vach giua chi ve o mai 1 (x = B); mai 2 bo qua (cua so xsec:inside loai tru)
         (if (and *xsp:need2* (not (eq *xsp:bay* 2)))
           (setq ok (mapcar '(lambda (q) (if (> (car q) wd) (cons wd (cdr q)) q)) ok)))
         (setq *xsp:dnmiss* nil)
         (setq r (xsp:classify ok wd skip) ok (car r) skip (cadr r))
         (setq dns nil offs nil)
         (foreach r ok (if (not (member (nth 4 r) dns)) (setq dns (cons (nth 4 r) dns))))
         (foreach dn (reverse dns)
           (setq r (xsp:probe dn))
           (if (car r)
             (setq offs (cons (cons dn (car r)) offs))
             (progn
               (setq bad (vl-remove-if-not '(lambda (p) (= (nth 4 p) dn)) ok))
               (foreach p bad
                 (setq skip (xsp:addskip (strcat "layer " (caddr p) " (" dn "): " (cdr r)) skip)))
               (setq ok (vl-remove-if '(lambda (p) (= (nth 4 p) dn)) ok)))))
         (cond
           ((null ok)
            (princ "\n[PCXSECSPK] Khong co tuyen ong chinh hop le giao mat cat - khong ve gi.")
            (xsp:report nil skip nocross) nil)
           ((eq (progn (setq *xsh:mainx* (mapcar 'car ok)) (setq hp (xsh:prep m u t1 (+ t1 wd) mls))) 'ERR) nil)
           (T
            (setq hds (car hp) ho (cadr hp) dd (caddr hp))
            (setq n 0)
            (foreach p ok (if (< (xsp:mainy (car p) wd xp h1 h2 rd) 0.0) (setq n (1+ n))))
            (if (> n 0)
              (princ (strcat "\n[PCXSECSPK] CANH BAO: " (itoa n) " ong co tam THAP HON SAN (khoang cach tam ong den dinh mai "
                             (rtos rd 2 1) " " *rb:un* ") - kiem tra lai khai bao khoang cach / chieu cao mai.")))
            (if (xsp:place wd xp h1 h2 lwn lan ok rd offs hds ho dd)
              (progn (xsp:report ok skip nocross) T)
              nil))))))
  )
)

;; [MOI] Phan loai tung ong chinh: khoang cach den tuong GAN NHAT (doc theo phuong cat cua mat cat) < 2 m -> SAT TUONG,
;; > 2 m -> TREO MAI; dung 2 m (sai lech <= 1 mm) -> HOI nguoi dung, khong doan. 2 m quy doi theo don vi ban ve (xsec:fac = don vi / m).
;; Tra (ok-moi skip-moi): moi phan tu them phan tu thu 5 = khoa trang thai "@WALL|DNxxx" / "@ROOF|DNxxx"
(defun xsp:classify (ok wd skip / out p x dist two tol kd r nw nr)
  (setq two (* 2.0 (xsec:fac)) tol (xsec:tolg) nw 0 nr 0)
  (foreach p ok
    (setq x (car p) dist (min x (- wd x)) kd nil)
    (cond
      ((< dist (- two tol)) (setq kd "@WALL"))
      ((> dist (+ two tol)) (setq kd "@ROOF"))
      (T
       (initget "Sat Treo")
       (setq r (xsec:try 'getkword
                 (list (strcat "\nONG CHINH (layer " (caddr p) ") cach tuong DUNG 2 m (" (rtos (/ dist (xsec:fac)) 2 3)
                               " m). Xep vao [Sat tuong/Treo mai]: "))))
       (cond ((= r "Sat") (setq kd "@WALL"))
             ((= r "Treo") (setq kd "@ROOF"))
             (T (setq skip (xsp:addskip (strcat "layer " (caddr p) ": cach tuong dung 2 m, chua chon SAT TUONG / TREO MAI - khong ve") skip))))))
    (if kd
      (progn
        (if (= kd "@WALL") (setq nw (1+ nw)) (setq nr (1+ nr)))
        (setq out (cons (append p (list (strcat kd "|" (cadr p)))) out)))))
  (princ (strcat "\n[PCXSECSPK] Phan loai ong chinh: SAT TUONG (< 2 m) " (itoa nw) ", TREO MAI (> 2 m) " (itoa nr) "."))
  (list (reverse out) skip)
)

(defun xsp:report (ok skip nocross / dns d g n hg)
  (princ "\n[PCXSECSPK] --- KET QUA ---")
  (if *xsp:dnmiss*
    (princ "\n  LUU Y: block MCONGCHINH khong co thong so ghi duoc nhan gia tri DN100 / DN125 / DN150 - kich thuoc block KHONG doi theo DN (chi dat SAT TUONG / TREO MAI + Flip)."))
  (princ (strcat "\n  ONG CHINH: nhan dien " (itoa (length ok)) " vi tri tren mat cat."))
  (setq dns nil)
  (foreach g ok
    (if (setq d (assoc (cadr g) dns))
      (setq dns (subst (cons (car d) (1+ (cdr d))) d dns))
      (setq dns (cons (cons (cadr g) 1) dns))))
  (foreach d (vl-sort dns '(lambda (a b) (< (car a) (car b))))
    (princ (strcat "\n    " (car d) " -> visibility " (car d) " : " (itoa (cdr d)) " ong")))
  (if (> nocross 0)
    (princ (strcat "\n  " (itoa nocross) " tuyen ong khong cat mat cat (bo qua).")))
  (foreach g skip
    (princ (strcat "\n  BO QUA (ong): " (car g) " (" (itoa (cdr g)) " doi tuong)")))
  (cond
    ((not *xsh:on*)
     (princ "\n  DAU PHUN: khong co block dau phun da khai bao (BlkUp / BlkDn) trong vung quet -> khong ve dau phun."))
    (T
     (setq n 0)
     (foreach g *xsh:cnt* (setq n (+ n (cdr g))))
     (princ (strcat "\n  DAU PHUN MCDAUPHUN: ve " (itoa n) " block"
                    (apply 'strcat (mapcar '(lambda (g) (strcat (if (= (car g) "UP") " | LEN " " | XUONG ") (itoa (cdr g)))) *xsh:cnt*))
                    "."))
     (princ (strcat "\n  CUM ONG NHANH: ve " (itoa *xsh:nasm*) " cum (te TE_DN<DN>: " (itoa (- *xsh:nasm* *xsh:nco*))
                    " | co CO90_DN<DN>: " (itoa *xsh:nco*) ") + con thu CT_DN: " (itoa *xsh:nred*) "."))
     (princ (strcat "\n  NOI ONG CHINH - NHANH: ve " (itoa (+ *xsh:nris* *xsh:nmid* *xsh:ntee*)) " cum = "
                    (itoa *xsh:nris*) " tai DAU nhanh (co CO90_DN + ong dung) | "
                    (itoa *xsh:nmid*) " tai GIUA doan nhanh (TE TE_DN + ong dung, ong nhanh cat theo kich thuoc te) | "
                    (itoa *xsh:ntee*) " te TE_DN cho 2 nhanh doi dien (te + ong dung)."))
     (foreach g (reverse *xsh:rnote*) (princ (strcat "\n  LUU Y: " g)))
     (foreach g *xsh:skip*
       (princ (strcat "\n  BO QUA (dau phun): " (car g) " (" (itoa (cdr g)) " doi tuong)")))
     (cond
       (*xsh:hmiss*
        (princ (strcat "\n  TY TREO ONG: thieu block '" *xsh:hmiss* "' trong ban ve - bo qua ve ty treo (khong anh huong cac phan khac cua mat cat).")))
       (*xsh:hanginfo*
        (setq hg (xsh:hangget))
        (princ (strcat "\n  TY TREO ONG (" *xsh:hangblk* ", k/c "
                       (if hg (strcat (rtos (car hg) 2 1) " " (cadr hg)) "200 mm")
                       "): ve " (itoa *xsh:nhang*) " ty treo."))
        (foreach g *xsh:hskip*
          (princ (strcat "\n  BO QUA (ty treo): " (car g) " (" (itoa (cdr g)) " vi tri)")))))
     (if (> *xsh:coll* 0)
       (princ (strcat "\n  CANH BAO: " (itoa *xsh:coll*) " cap dau phun chieu trung vi tri tren mat cat (giu nguyen, khong gop).")))))
)

;; Giao dien PCXSETSPK chuyen sang PC_All_UI.dll (PCLXSETSPK).

(defun c:PCXSETSPK ( / r)
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nPCXSETSPK chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (progn
      (setq r (vl-catch-all-apply '(lambda () (command "PCLXSETSPK"))))
      (if (vl-catch-all-error-p r)
        (princ "\nKhong mo duoc giao dien PCXSETSPK. Hay NETLOAD PC_All_UI.dll truoc."))))
  (princ)
)
(rb:modreg "XSEC")

;;;@@@ END MODULE PCXSEC @@@

;;;@@@ BEGIN MODULE PCNEN @@@
;;; NEN KIEN TRUC cho mat cat nha xuong / kho. Lenh rieng: PCNEN.
;;; PCXSEC / PCXSECSPK goi (pcnen:call ...) sau khi ve. Tat: registry NenOn = 0. Don vi: mm.
(setq *pc:loading* "PCNEN")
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

;; ---------------- gom phan nen vua ve thanh 1 block, dua xuong duoi ----------------
(defun pcnen:mkblock (mark / e lst doc n name base bdef o echo)
  (setq e (if mark (entnext mark) (entnext)))
  (while e
    (if (not (member (cdr (assoc 0 (entget e))) '("ATTRIB" "SEQEND" "VERTEX")))
      (setq lst (cons (vlax-ename->vla-object e) lst)))
    (setq e (entnext e)))
  (setq lst (reverse lst) n 1)
  (while (tblsearch "BLOCK" (setq name (strcat "PC_NEN_" (itoa n)))) (setq n (1+ n)))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        base (vlax-3d-point (pcnen:w 0.0 0.0))
        bdef (vla-Add (vla-get-Blocks doc) base name))
  (vlax-invoke doc 'CopyObjects lst bdef)
  (setq o (vla-InsertBlock (pcnen:ms) base name 1.0 1.0 1.0 0.0))
  (vla-put-Layer o (pcnen:ly 'BLK))
  (foreach x lst (vla-Delete x))
  (setq echo (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (command "_.DRAWORDER" (vlax-vla-object->ename o) "" "_Back")
  (setvar "CMDECHO" echo)
  name)

;; goi tu PCXSEC / PCXSECSPK: geo = (B xp t1 m u) cua mat bang; flip = mat cat da lat trai/phai
(defun pcnen:call (pt wd xp h1 h2 geo flip vseg vtop / u r)
  (if (and geo flip)
    (setq u (nth 4 geo)
          geo (list (car geo) xp (- (+ (nth 2 geo) (car geo))) (nth 3 geo) (list (- (car u)) (- (cadr u))))))
  (setq r (vl-catch-all-apply 'pcnen:hook (list pt wd xp h1 h2 geo vseg vtop)))
  (if (vl-catch-all-error-p r)
    (princ (strcat "\n[PCNEN] Loi khi ve nen: " (vl-catch-all-error-message r)))))

;; ---------------- diem vao ----------------
;; pt = goc trai-duoi (UCS), geo = (B xp t1 m u) hoac nil, vseg = (xl xr ...) noc gio cua tool hoac nil
(defun pcnen:hook (pt wd xp h1 h2 geo vseg vtop / mode w miss vt v cx vw cols grids n i names mid mark r doc e)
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
     ;; noc gio: vtop = cao dinh (lenh goi da nhan dien) | nil (khong co) | AUTO (tu do tai vi tri cat)
     (setq mode (pcnen:regr "XSpkRoofMode"))
     (if (eq vtop 'AUTO)
       (progn
         (setq v (pcnen:regr "XSpkVentTop") vt (if v (distof (vl-string-translate "," "." v) 2)))
         (if (or (null vt) (<= vt h2) (= mode "GABLE")) (setq vt nil)))
       (setq vt vtop))
     (if vt
       (progn
         (setq v (pcnen:ventw geo w wd vseg))
         (if (and (eq vtop 'AUTO) (null (car v)) (/= mode "VENT"))
           (setq vt nil)
           (setq cx (cond ((car v)) (T xp)) vw (cadr v)))))
     (if vt
       (princ (strcat "\n[PCNEN] Vi tri cat CO noc gio: rong " (rtos vw 2 0) " (nguon: " (caddr v) "), dinh " (rtos vt 2 0) "."))
       (princ "\n[PCNEN] Vi tri cat KHONG co noc gio."))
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
       (progn
         (setq e (vl-catch-all-apply 'pcnen:mkblock (list mark)))
         (if (vl-catch-all-error-p e)
           (princ (strcat "\n[PCNEN] Da ve nen nhung khong gom duoc block: " (vl-catch-all-error-message e)))
           (princ (strcat "\n[PCNEN] Da ve nen kien truc, block " e ".")))))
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
            (setq r (vl-catch-all-apply 'pcnen:hook (list pt (car g) (cadr g) h1 h2 g nil 'AUTO)))
            (if (vl-catch-all-error-p r)
              (princ (strcat "\n[PCNEN] Loi khi ve nen: " (vl-catch-all-error-message r))))
            (if old (vl-registry-write "HKEY_CURRENT_USER\\Software\\RAIBLOCK" "NenOn" old))))))))
  (princ))

(rb:modreg "NEN")

;;;@@@ END MODULE PCNEN @@@

;;; ============================================================
;;; PCXSECDIM - DIM RIENG cho MAT CAT da ve bang PCXSECSPK (lenh PCXSECDIM, tien to xsd:)
;;;   Tach rieng nhu PCDIM: ve mat cat truoc, dim sau. Quet chon mat cat -> tu nhan dien:
;;;     san / chan tuong (layer TUONG BAO), duong mai (layer DINH MAI), block MCDAUPHUN, block MCONGCHINH.
;;;   Noi dung dim (tich chon):
;;;     1. Chuoi ngang: chan tuong trai -> cac diem (dau phun / ong chinh) -> chan tuong phai
;;;     2. Chieu cao dau phun CAO NHAT -> san
;;;     3. Khoang cach dau phun -> mai: DIEN HINH 2 dau (1 dau moi ben mai, gan 1/4 be rong)
;;;   [v2] DIM TUNG KHU VUC: PHAN MAI dim rieng (dau phun / ong chinh khong co xdata PCXSR; chuoi ngang dat ngay duoi dau phun mai,
;;;        khong keo xuong san); moi GIAN PHONG (doan tran PCXSR) dim rieng ben trong: chuoi ngang dau phun, cao tran, tran -> dau phun.
;;;   Giong PCDIM: layer DTP_DIM (dm:layer), kieu dim DTP_DIM + ty le (dm:dstyle, ty le = *pcd:scale* dung chung voi PCDIM).
;;;   Chay lai tren cung mat cat: dim cu (xdata PCXSD) trong vung quet duoc xoa va ve lai, khong dim trung.
;;;   Yeu cau: UCS luc dim giong luc ve mat cat; vung quet chi chua 1 mat cat.
;;;   Registry: XSdCh XSdH XSdR (1/0), XSdW (0 dau phun | 1 ong chinh | 2 ca hai)
;;; ============================================================
(if (null *pcd:scale*) (setq *pcd:scale* "100"))

;; Giao dien PCXSECDIM chuyen sang PC_All_UI.dll (PCLXSECDIM); giu lai bo xu ly DIM trong Lisp.

(defun xsd:u2 (p / q)
  (setq q (trans (list (car p) (cadr p) 0.0) 0 1))
  (list (car q) (cadr q))
)
;; tam hop bao (x y) theo UCS cua 1 entity, nil neu khong doc duoc
(defun xsd:c (en / bb a b)
  (if (setq bb (xsp:bbox en))
    (progn
      (setq a (trans (car bb) 0 1) b (trans (cadr bb) 0 1))
      (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0))))
)
;; cac INSERT co ten block bn (ten hieu dung cua dynamic block) trong cua so (p1 p2 theo UCS)
(defun xsd:blks (p1 p2 bn / ss i en out)
  (if (setq ss (ssget "_W" p1 p2 '((0 . "INSERT"))))
    (repeat (setq i (sslength ss))
      (setq en (ssname ss (setq i (1- i))))
      (if (= (strcase (cond ((rb:blkname en)) (T ""))) (strcase bn))
        (setq out (cons en out)))))
  out
)
;; cao do (UCS) thap nhat cua cac doi tuong trong cua so, bo dim / layer tuong, mai / doan san (LINE layer 0)
(defun xsd:ylow (p1 p2 skip / ss i en ed ty ly lo bb a b y)
  (if (setq ss (ssget "_W" p1 p2))
    (repeat (setq i (sslength ss))
      (setq en (ssname ss (setq i (1- i))) ed (entget en)
            ty (cdr (assoc 0 ed)) ly (strcase (cdr (assoc 8 ed))))
      (if (and (/= ty "DIMENSION") (not (member ly skip)) (not (and (= ty "LINE") (= ly "0")))
               (setq bb (xsp:bbox en)))
        (progn
          (setq a (trans (car bb) 0 1) b (trans (cadr bb) 0 1) y (min (cadr a) (cadr b)))
          (if (or (null lo) (< y lo)) (setq lo y))))))
  lo
)
(defun xsd:tag ( / en ed)
  (setq en (entlast))
  (if (and en (setq ed (entget en)) (= (cdr (assoc 0 ed)) "DIMENSION"))
    (progn
      (if (null (tblsearch "APPID" "PCXSD")) (regapp "PCXSD"))
      (vl-catch-all-apply 'entmod
        (list (append ed (list (list -3 (list "PCXSD" (cons 1000 "1")))))))))
  (princ)
)
;; Chon dau phun dien hinh 1 ben: gan nhat hoanh do target trong tap hs ((x y) ...) ; nil neu rong
(defun xsd:near (hs target / best h)
  (foreach h hs
    (if (or (null best) (< (abs (- (car h) target)) (abs (- (car best) target)))) (setq best h)))
  best
)
;; Khoang cach tu dau phun p den mai (rs = doan mai UCS ((a b) ...)): (khoang-cach chan huong-doan) hoac nil
(defun xsd:roofd (p rs / best r s)
  (foreach s rs
    (if (setq r (dm:segfoot p s))
      (if (or (null best) (< (car r) (car best)))
        (setq best (list (car r) (cadr r) (xsec:uv (xsec:sub (cadr s) (car s))))))))
  best
)

;; ---------------- [MOI v2] DIM THEO TUNG KHU VUC: MAI rieng, tung GIAN PHONG rieng ----------------
;; Dau phun / ong chinh / doan tran co xdata PCXSR (do PCXSECROOM ve) = thuoc GIAN PHONG; con lai = thuoc phan MAI.
(defun xsd:isr (en)
  (if (assoc -3 (entget en '("PCXSR"))) T nil)
)
;; cao do (UCS) thap nhat cua hop bao cac entity trong danh sach; nil neu rong
(defun xsd:bbmin (ens / y bb a b v en)
  (foreach en ens
    (if (setq bb (xsp:bbox en))
      (progn
        (setq a (trans (car bb) 0 1) b (trans (cadr bb) 0 1) v (min (cadr a) (cadr b)))
        (if (or (null y) (< v y)) (setq y v)))))
  y
)
;; Cac doan TRAN gian phong (LINE nam ngang, layer TUONG PHONG, co xdata PCXSR) -> ((x0 x1 y) ...) theo UCS, sap tang dan x0
(defun xsd:rooms (p1 p2 tolg / ss i en ed lays a b out)
  (setq lays (if (rb:regr "RoomWall") (mapcar 'strcase (vl-remove "" (dr:split (rb:regr "RoomWall") "|")))))
  (if (and lays (setq ss (ssget "_C" p1 p2 '((0 . "LINE") (-3 ("PCXSR"))))))
    (repeat (setq i (sslength ss))
      (setq en (ssname ss (setq i (1- i))) ed (entget en))
      (if (member (strcase (cdr (assoc 8 ed))) lays)
        (progn
          (setq a (xsd:u2 (cdr (assoc 10 ed))) b (xsd:u2 (cdr (assoc 11 ed))))
          (if (and (< (abs (- (cadr a) (cadr b))) tolg) (> (abs (- (car a) (car b))) tolg))
            (setq out (cons (list (min (car a) (car b)) (max (car a) (car b)) (/ (+ (cadr a) (cadr b)) 2.0)) out)))))))
  (vl-sort out '(lambda (a b) (< (car a) (car b))))
)
;; sap xep + loc diem trung hoanh do (tolg) trong tap pts ((x y) ...) nam TRONG (lo, hi)
(defun xsd:uniqx (pts lo hi tolg / tl p)
  (setq pts (vl-sort (vl-remove-if-not '(lambda (p) (and p (> (car p) lo) (< (car p) hi))) pts)
                     '(lambda (a b) (< (car a) (car b)))))
  (foreach p pts
    (if (or (null tl) (> (- (car p) (car (car tl))) tolg)) (setq tl (cons p tl))))
  (reverse tl)
)
;; chuoi diem -> cac job "H" lien tiep tai cao do yd (diem dau/cuoi cung nam tren yd)
(defun xsd:chain (pts yd zz / out i a b)
  (setq i 0)
  (while (< i (1- (length pts)))
    (setq a (nth i pts) b (nth (1+ i) pts))
    (if (> (- (car b) (car a)) (* 0.5 (xsec:tolg)))
      (setq out (cons (list "H" (list (car a) (cadr a) zz) (list (car b) (cadr b) zz)
                            (list (/ (+ (car a) (car b)) 2.0) yd zz)) out)))
    (setq i (1+ i)))
  out
)

;; Phan tich + dim. p1 p2 = 2 goc vung quet (UCS)
(defun xsd:run (p1 p2 / zz fac tolg tolp w lwl lal ws rs vs xl xr yf wd hens mens hrens hs ms top split
                        opt pts yd jobs n ss i old ds lay off k hl hr bestL bestR r d dir
                        nch nh nr nrc nrh nrr e skip a b p
                        rooms rm x0 x1 yc rhs rhe rpts yr xv dd lowr gap bh)
  (setq zz (caddr p1) fac (xsec:fac) tolg (xsec:tolg) tolp (xsec:tolp)
        w (list (min (car (trans p1 1 0)) (car (trans p2 1 0))) (min (cadr (trans p1 1 0)) (cadr (trans p2 1 0)))
                (max (car (trans p1 1 0)) (car (trans p2 1 0))) (max (cadr (trans p1 1 0)) (cadr (trans p2 1 0))))
        lwl (if *rb:lw* (vl-remove "" (dr:split *rb:lw* "|")))
        lal (if *rb:la* (vl-remove "" (dr:split *rb:la* "|")))
        skip (mapcar 'strcase (append lwl lal))
        jobs nil nch 0 nh 0 nr 0 nrc 0 nrh 0 nrr 0 gap fac)
  (setq ws (mapcar '(lambda (s) (list (xsd:u2 (car s)) (xsd:u2 (cadr s)))) (xsec:collect lwl "c" w))
        rs (mapcar '(lambda (s) (list (xsd:u2 (car s)) (xsd:u2 (cadr s)))) (xsec:collect lal "o" w)))
  (setq *xsec:cw* nil)
  (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
  (setq vs (vl-remove-if-not '(lambda (s) (< (abs (- (car (car s)) (car (cadr s)))) tolg)) ws))
  (cond
    ((null vs)
     (princ "\n[PCXSECDIM] Khong thay doan TUONG BAO thang dung trong vung quet - quet lai de bao tron mat cat."))
    (T
     (setq xl (apply 'min (mapcar '(lambda (s) (car (car s))) vs))
           xr (apply 'max (mapcar '(lambda (s) (car (car s))) vs))
           yf (apply 'min (apply 'append (mapcar '(lambda (s) (list (cadr (car s)) (cadr (cadr s)))) vs)))
           wd (- xr xl))
     (if (<= wd (* 10.0 tolg))
       (princ "\n[PCXSECDIM] 2 chan tuong trung nhau - khong dim duoc.")
       (progn
         ;; ---- phan loai: MAI (khong co PCXSR) / GIAN PHONG (co PCXSR) ----
         (setq hens (xsd:blks p1 p2 *xsh:blk*) mens (xsd:blks p1 p2 *xsp:blk*)
               hrens (vl-remove-if-not 'xsd:isr hens)
               hens  (vl-remove-if 'xsd:isr hens)
               mens  (vl-remove-if 'xsd:isr mens)
               rooms (xsd:rooms p1 p2 tolg)
               hs (vl-remove-if-not '(lambda (p) (and p (<= (- xl tolg) (car p) (+ xr tolg))))
                                    (mapcar 'xsd:c hens))
               ms (vl-remove-if-not '(lambda (p) (and p (<= (- xl tolg) (car p) (+ xr tolg))))
                                    (mapcar 'xsd:c mens)))
         (princ (strcat "\n[PCXSECDIM] Nhan dien: be rong " (rtos wd 2 1) " " *rb:un* ", PHAN MAI: " (itoa (length hs))
                        " dau phun, " (itoa (length ms)) " ong chinh, " (itoa (length rs)) " doan mai | GIAN PHONG: "
                        (itoa (length rooms)) " gian, " (itoa (length hrens)) " dau phun."))
         ;; ================= A. PHAN MAI =================
         ;; ---- A1. chuoi ngang (chi dau phun / ong chinh PHAN MAI) ----
         (if (= (rb:regr "XSdCh") "0")
           nil
           (progn
             (setq opt (cond ((equal (rb:regr "XSdW") "1") "1") ((equal (rb:regr "XSdW") "2") "2") (T "0")))
             (if (and (member opt '("0" "2")) (null hs))
               (princ "\n[PCXSECDIM] Khong co dau phun phan mai -> chuoi ngang mai dim theo ONG CHINH."))
             (setq pts nil)
             (if (member opt '("0" "2")) (foreach p hs (setq pts (cons p pts))))
             (if (or (member opt '("1" "2")) (null hs)) (foreach p ms (setq pts (cons p pts))))
             (setq pts (xsd:uniqx pts (+ xl tolg) (- xr tolg) tolg))
             ;; cao do dat chuoi: ngay DUOI dau phun / ong chinh phan mai thap nhat (KHONG keo xuong san),
             ;; neu co gian phong thi phai nam TREN dinh tran gian phong.
             (setq lowr (xsd:bbmin (append hens mens))
                   yc (if rooms (apply 'max (mapcar 'caddr rooms))))
             (setq yd (cond
                        ((null lowr) (if yc (+ yc gap) (+ yf (* 1.5 fac))))
                        (T (- lowr gap))))
             (if (and yc lowr (< yd (+ yc (* 0.5 fac))) (> lowr (+ yc (* 0.2 fac))))
               (setq yd (/ (+ lowr yc) 2.0)))
             (setq pts (append (list (list xl yd)) pts (list (list xr yd))))
             (setq jobs (append (xsd:chain pts yd zz) jobs))
             (setq nch (length (xsd:chain pts yd zz)))))
         ;; ---- A2. chieu cao dau phun mai CAO NHAT -> san ----
         (if (and (/= (rb:regr "XSdH") "0") hs)
           (progn
             (setq top (car hs))
             (foreach p hs (if (> (cadr p) (cadr top)) (setq top p)))
             (setq off (* 1.2 fac))
             (if (> (- (cadr top) yf) tolg)
               (setq jobs (cons (list "V" (list (car top) yf zz) (list (car top) (cadr top) zz)
                                      (list (- (car top) off) (/ (+ yf (cadr top)) 2.0) zz)) jobs)
                     nh 1)))
           (if (and (/= (rb:regr "XSdH") "0") (null hs))
             (princ "\n[PCXSECDIM] Khong co dau phun phan mai -> bo qua dim chieu cao dau phun mai.")))
         ;; ---- A3. dau phun mai -> mai: dien hinh 2 dau 2 ben ----
         (if (/= (rb:regr "XSdR") "0")
           (cond
             ((null hs) (princ "\n[PCXSECDIM] Khong co dau phun phan mai -> bo qua dim khoang cach dau phun - mai."))
             ((null rs) (princ "\n[PCXSECDIM] Khong thay doan mai (layer DINH MAI) trong vung quet -> bo qua dim dau phun - mai."))
             (T
              (setq split nil)
              (foreach s rs
                (foreach q s (if (or (null split) (> (cadr q) (cadr split))) (setq split q))))
              (setq split (car split) off (* 0.5 fac)
                    hl (vl-remove-if-not '(lambda (p) (< (car p) (- split tolg))) hs)
                    hr (vl-remove-if-not '(lambda (p) (> (car p) (+ split tolg))) hs)
                    bestL (xsd:near hl (/ (+ xl split) 2.0))
                    bestR (xsd:near hr (/ (+ split xr) 2.0)))
              (foreach k (list (cons bestL -1.0) (cons bestR 1.0))
                (if (car k)
                  (if (setq r (xsd:roofd (car k) rs))
                    (progn
                      (setq d (nth 2 r)
                            dir (if (> (abs (car d)) 0.2)
                                  (if (> (* (car d) (cdr k)) 0.0) d (list (- (car d)) (- (cadr d))))
                                  (list (cdr k) 0.0)))
                      (setq jobs (cons (list "A" (list (car (cadr r)) (cadr (cadr r)) zz)
                                             (list (car (car k)) (cadr (car k)) zz)
                                             (list (+ (/ (+ (car (cadr r)) (car (car k))) 2.0) (* off (car dir)))
                                                   (+ (/ (+ (cadr (cadr r)) (cadr (car k))) 2.0) (* off (cadr dir)))
                                                   zz)) jobs)
                            nr (1+ nr)))
                    (princ "\n[PCXSECDIM] Mot dau phun dien hinh khong ha duoc duong vuong goc xuong mai - bo qua.")))))))
         ;; ================= B. TUNG GIAN PHONG (dim rieng, nam TRONG gian phong) =================
         (setq dd (xsr:rmget "XSpkRoomDist" "XSpkRoomDistU" 300.0))
         (foreach rm rooms
           (setq x0 (car rm) x1 (cadr rm) yc (caddr rm) rhs nil rhe nil)
           (foreach e hrens
             (if (and (setq p (xsd:c e)) (> (car p) (- x0 tolg)) (< (car p) (+ x1 tolg)) (< (cadr p) (+ yc tolg)))
               (setq rhs (cons p rhs) rhe (cons e rhe))))
           ;; B1. chuoi ngang trong gian phong: vach / tuong trai -> dau phun -> vach / tuong phai
           (if (/= (rb:regr "XSdCh") "0")
             (progn
               (setq rpts (xsd:uniqx rhs (+ x0 tolg) (- x1 tolg) tolg)
                     yr (if rhe (- (xsd:bbmin rhe) (* 0.8 gap)) (- yc (* 1.5 gap)))
                     yr (max yr (+ yf (* 0.3 fac))))
               (setq rpts (append (list (list x0 yr)) rpts (list (list x1 yr))))
               (setq bh (xsd:chain rpts yr zz))
               (setq jobs (append bh jobs) nrc (+ nrc (length bh)))))
           ;; B2. chieu cao tran: san -> tran (nam trong gian phong, sat vach trai / tuong)
           (if (and (/= (rb:regr "XSdH") "0") (> (- yc yf) tolg))
             (progn
               (setq off (* 1.2 fac)
                     xv (if (> x0 (+ xl (* 10.0 tolg))) (- x0 off) (+ x0 off)))
               (setq jobs (cons (list "V" (list x0 yf zz) (list x0 yc zz) (list xv (/ (+ yf yc) 2.0) zz)) jobs)
                     nrh (1+ nrh))))
           ;; B3. khoang cach tran -> dau phun (dau phun dien hinh: gan giua gian phong)
           (if (and (/= (rb:regr "XSdR") "0") rhs dd (> dd tolg))
             (progn
               (setq p (xsd:near rhs (/ (+ x0 x1) 2.0)))
               (setq jobs (cons (list "V" (list (car p) yc zz) (list (car p) (- yc dd) zz)
                                      (list (+ (car p) (* 0.8 fac)) (- yc (/ dd 2.0)) zz)) jobs)
                     nrr (1+ nrr)))))
         ;; ---- thuc hien dim ----
         (cond
           ((null jobs) (princ "\n[PCXSECDIM] Khong co gi de dim."))
           ((not (tblsearch "DIMSTYLE" (setq ds (dm:dstyle))))
            (princ (strcat "\n[PCXSECDIM] Khong thay kieu dim " ds " trong ban ve - hay tao kieu dim nay hoac doi ty le.")))
           ((null (setq lay (dm:layer)))
            (princ "\n[PCXSECDIM] Khong tao duoc layer DTP_DIM."))
           (T
            (setq old (list (getvar "OSMODE") (getvar "CMDECHO") (getvar "CLAYER") (getvar "DIMSTYLE")))
            (setvar "CMDECHO" 0)
            (vl-catch-all-apply 'setvar (list "CLAYER" lay))
            (vl-catch-all-apply '(lambda () (command "_.-dimstyle" "_R" ds)))
            (dm:try "ubegin" 'rb:ubegin nil)
            ;; xoa dim cu cua lenh nay trong vung quet (chay lai khong bi trung)
            (if (setq ss (ssget "_C" p1 p2 '((0 . "DIMENSION") (-3 ("PCXSD")))))
              (repeat (setq i (sslength ss)) (entdel (ssname ss (setq i (1- i))))))
            (setq e (vl-catch-all-apply
                      '(lambda ( / j)
                         (foreach j (reverse jobs)
                           (cond
                             ((= (car j) "H") (command "_.dimlinear" "_non" (nth 1 j) "_non" (nth 2 j) "_H" "_non" (nth 3 j)))
                             ((= (car j) "V") (command "_.dimlinear" "_non" (nth 1 j) "_non" (nth 2 j) "_V" "_non" (nth 3 j)))
                             (T (command "_.dimaligned" "_non" (nth 1 j) "_non" (nth 2 j) "_non" (nth 3 j))))
                           (xsd:tag)))))
            (dm:send old)
            (if (vl-catch-all-error-p e)
              (princ (strcat "\n[PCXSECDIM] Dim gap loi: " (vl-catch-all-error-message e)))
              (princ (strcat "\n[PCXSECDIM] Da dim | MAI: chuoi ngang " (itoa nch) " khoang, chieu cao dau phun cao nhat " (itoa nh)
                             ", dau phun - mai " (itoa nr)
                             " | GIAN PHONG: chuoi ngang " (itoa nrc) " khoang, cao tran " (itoa nrh)
                             ", tran - dau phun " (itoa nrr) " (layer " lay ", kieu " ds ").")))))))))
  (princ)
)

(defun c:PCXSECDIM ( / r)
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nPCXSECDIM chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (progn
      (setq r (vl-catch-all-apply '(lambda () (command "PCLXSECDIM"))))
      (if (vl-catch-all-error-p r)
        (princ "\nKhong mo duoc giao dien PCXSECDIM. Hay NETLOAD PC_All_UI.dll truoc."))))
  (princ)
)
;;; ============================================================
;;; PCXSECROOM - VE BO SUNG GIAN PHONG CO TRAN VAO MAT CAT DA VE   (tien to xsr:)
;;;   KHONG ve khung moi: quet chon MAT CAT DA VE (khung 2 tuong, giong PCXSECDIM) -> chon duong cat tren mat bang
;;;   (bam duong mat cat, giong PCXSECSPK; dung lai xsp:pickcut / xsp:geomcut / xsec:geom).
;;;   Be rong gian phong = doan duong cat nam TRONG polyline layer TUONG PHONG (registry RoomWall) quet tren mat bang.
;;;   Khai bao (registry): XSpkCeil = "1" (co gian phong co tran) ; XSpkCeilH + XSpkCeilHU = cao den tran tinh tu san (mm | cm | m).
;;;   Ve: doan TRAN nam ngang moi gian phong + vach dung san -> tran (bo vach trung chan tuong bao); layer TUONG PHONG,
;;;   ByLayer, xdata PCXSR (chay lai tren cung mat cat thi xoa ban cu). Huong trai/phai suy ra tu vi tri dinh mai da ve
;;;   (mat cat da bi Lat thi gian phong cung duoc lat theo).
;;;   Xoa he thong vua ve: dung chung nut cua giao dien (TrackedRun). Chua ve dim trong gian phong.
;;;   [MOI] Dau phun HUONG XUONG duoi tran: lay block dau phun (BlkDn) nam trong polyline TUONG PHONG tren mat bang, chieu len mat cat,
;;;   chen MCDAUPHUN (XSpkVisDn) cach tran XSpkRoomDist + 2 duong ong nhanh DN25 dai XSpkRoomBrH tren dau phun (khong ty treo).
;;; ============================================================
(setq *xsr:u* nil)

(defun xsr:ceilon () (= (rb:regr "XSpkCeil") "1"))
(defun xsr:ceilh ( / s u v)
  (setq s (rb:regr "XSpkCeilH") u (rb:regr "XSpkCeilHU"))
  (if (or (null u) (= u "")) (setq u "mm"))
  (setq u (strcase u T))
  (if (and s (/= s "") (member u '("mm" "cm" "m")) (setq v (kb:elevnum s)) (> v 0.0))
    (* v (xsec:in2m u) (xsec:fac)))
)

;; Cac doan (x0 x1) cua duong cat (m u) nam trong tung polyline tuong phong; x = t - t1, cat vao [0, wd], sap tang dan.
;; Doi tuong da co xdata PCXSR (do chinh lenh nay ve tren mat cat) bi bo qua.
(defun xsr:roomivs (w m u t1 wd / lrl segs groups loose s en g gl r ts k lst nskip tolp tolg x0 x1 out)
  (setq tolp (xsec:tolp) tolg (xsec:tolg) nskip 0 lst nil groups nil loose nil
        lrl (if (rb:regr "RoomWall") (vl-remove "" (dr:split (rb:regr "RoomWall") "|")))
        segs (if lrl (xsec:collect lrl "c" w)))
  (foreach s segs
    (setq en (caddr s))
    (if (not (assoc -3 (entget en '("PCXSR"))))
      (if (= (cdr (assoc 0 (entget en))) "LINE")
        (setq loose (cons s loose))
        (if (setq g (assoc en groups))
          (setq groups (subst (cons en (cons s (cdr g))) g groups))
          (setq groups (cons (list en s) groups))))))
  (foreach gl (append (mapcar 'cdr groups) (if loose (list loose)))
    (setq r (xsec:cuts gl m u 1e-6 tolp) ts (car r))
    (cond
      ((cadr r) (setq nskip (1+ nskip)))                       ; canh tuong phong nam doc duong cat
      ((and ts (= (rem (length ts) 2) 0))
       (setq k 0)
       (while (< (1+ k) (length ts))
         (setq lst (cons (list (nth k ts) (nth (1+ k) ts)) lst) k (+ k 2))))
      (ts (setq nskip (1+ nskip)))))                            ; so giao le (cat qua dinh / ho): bo, khong doan
  (foreach r lst
    (setq x0 (max 0.0 (- (car r) t1)) x1 (min wd (- (cadr r) t1)))
    (if (> (- x1 x0) tolg) (setq out (cons (list x0 x1) out))))
  (if (> nskip 0)
    (princ (strcat "\n[PCXSECROOM] Bo qua " (itoa nskip) " polyline tuong phong khong xac dinh duoc doan cat (duong cat di doc canh / qua dinh).")))
  (vl-sort out '(lambda (a b) (< (car a) (car b))))
)

(defun xsr:mk (a b lay / r)
  (if (null (tblsearch "APPID" "PCXSR")) (regapp "PCXSR"))
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "LINE") (cons 8 lay) '(62 . 256) '(6 . "BYLAYER") '(370 . -1)
                        (cons 10 a) (cons 11 b)
                        (list -3 (list "PCXSR" (cons 1000 "1")))))))
  (if (or (vl-catch-all-error-p r) (null r)) nil r)
)

;; ---------- [MOI] DAU PHUN HUONG XUONG DUOI TRAN GIAN PHONG (khai bao rieng: XSpkRoomDist / XSpkRoomBrH; KHONG ty treo) ----------
;; Doi tuong ve them (block MCDAUPHUN + 2 duong ong nhanh DN25) deu gan xdata PCXSR -> chay lai thi xoa ban cu.
(defun xsr:rmget (k ku dflt / s u v)          ; gia tri theo don vi ban ve; chua khai bao -> dflt (mm); khai bao sai -> nil
  (setq s (rb:regr k) u (rb:regr ku))
  (if (or (null u) (= u "")) (setq u "mm"))
  (setq u (strcase u T))
  (cond
    ((or (null s) (= s "")) (* dflt (xsec:in2m "mm") (xsec:fac)))
    ((and (member u '("mm" "cm" "m")) (setq v (kb:elevnum s)) (> v 0.0)) (* v (xsec:in2m u) (xsec:fac))))
)

(defun xsr:tag (e)
  (if (null (tblsearch "APPID" "PCXSR")) (regapp "PCXSR"))
  (vl-catch-all-apply 'entmod (list (append (entget e) (list (list -3 (list "PCXSR" (cons 1000 "1")))))))
  e
)

(defun xsr:inpoly (p pts / n i j c a b)
  (setq c nil n (length pts) i 0 j (1- n))
  (while (< i n)
    (setq a (nth i pts) b (nth j pts))
    (if (and (/= (> (cadr a) (cadr p)) (> (cadr b) (cadr p)))
             (< (car p) (+ (car a) (* (- (car b) (car a)) (/ (- (cadr p) (cadr a)) (- (cadr b) (cadr a)))))))
      (setq c (not c)))
    (setq j i i (1+ i)))
  c
)

;; cac polyline (LWPOLYLINE) layer TUONG PHONG -> danh sach cac danh sach dinh (x y)
(defun xsr:roompolys ( / lrl ss i ed pts res lays)
  (setq lrl (if (rb:regr "RoomWall") (vl-remove "" (dr:split (rb:regr "RoomWall") "|"))))
  (if lrl
    (progn
      (if *xsec:cw* (vl-catch-all-apply 'xsec:nest (list lrl *xsec:cw*)))   ; [MOI] layer tuong phong nam trong block
      (setq lays (substr (apply 'strcat (mapcar '(lambda (x) (strcat "," x)) lrl)) 2))
      (if (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") (cons 8 lays) (cons 410 (getvar "CTAB")))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq ed (entget (ssname ss i)) i (1+ i) pts nil)
            (foreach d ed (if (= (car d) 10) (setq pts (cons (list (cadr d) (caddr d)) pts))))
            (if (> (length pts) 2) (setq res (cons (reverse pts) res))))))))
  res
)

;; Chuan bi dau phun: tra (hds ho1 dd brh attens flip) ; hds = ((x dir ename) ..) x toa do cuc bo CHUA lat ; nil neu khong ve (da in ly do)
;; attens = ename cac dau phun co ong nhanh DN25..65 tren mat bang (ve duoc te / co + nhanh DN25 + ong nhanh nhu dau phun duoi mai)
(defun xsr:prepspk (w m u t1 wd rooms flip / ens hc hds st ref r tol plys p dd brh err mls att wh ho1)
  (setq tol (xsec:tolp) *xsec:cw* w)
  (cond
    ((null (setq dd (xsr:rmget "XSpkRoomDist" "XSpkRoomDistU" 300.0)))
     (princ "\n[PCXSECROOM] K/c dau phun - tran (XSpkRoomDist) khai bao KHONG hop le - khong ve dau phun.") nil)
    ((null (setq brh (xsr:rmget "XSpkRoomBrH" "XSpkRoomBrHU" 25.0)))
     (princ "\n[PCXSECROOM] Chieu dai ong nhanh DN25 (XSpkRoomBrH) khai bao KHONG hop le - khong ve dau phun.") nil)
    ((null (setq st (rb:regr "XSpkVisDn")))
     (princ "\n[PCXSECROOM] Chua khai bao visibility state dau phun HUONG XUONG (PCXSETSPK) - khong ve dau phun.") nil)
    ((setq err (xsp:blkchk *xsh:blk*))
     (princ (strcat "\n[PCXSECROOM] LOI block MCDAUPHUN: " err " - khong ve dau phun.")) nil)
    ((eq (setq ref (xsh:refget)) 'BAD)
     (princ "\n[PCXSECROOM] Goc truc chuan MCDAUPHUN khong hop le (PCXSETSPK) - khong ve dau phun.") nil)
    ((null (setq ens (xsh:winheads w)))
     (princ "\n[PCXSECROOM] Khong thay block dau phun nao tren mat bang trong vung quet - khong ve dau phun.") nil)
    (T
     (setq r (xsh:probe st ref))
     (if (null (car r))
       (progn (princ (strcat "\n[PCXSECROOM] MCDAUPHUN state '" st "': " (cdr r) " - khong ve dau phun.")) nil)
       (progn
         (setq hc (xsh:collect ens m u t1 (+ t1 wd))
               hds (vl-remove-if-not '(lambda (h) (= (cadr h) "DN")) (car hc)))
         ;; 1. nam trong khoang x cua mot gian phong giao duong cat
         (setq hds (vl-remove-if-not
                     '(lambda (h) (vl-some '(lambda (r) (and (>= (car h) (- (car r) tol)) (<= (car h) (+ (cadr r) tol)))) rooms))
                     hds))
         ;; 2. dau phun phai nam TRONG polyline tuong phong tren mat bang (loai dau phun duoi mai o ngoai phong)
         (setq plys (xsr:roompolys))
         (if plys
           (setq hds (vl-remove-if-not
                       '(lambda (h / q)
                          (setq q (trans (cdr (assoc 10 (entget (caddr h)))) (caddr h) 0))
                          (vl-some '(lambda (pl) (xsr:inpoly (list (car q) (cadr q)) pl)) plys))
                       hds))
           (princ "\n[PCXSECROOM] Luu y: tuong phong khong phai LWPOLYLINE - khong loc duoc dau phun theo trong/ngoai phong, chi loc theo vi tri x."))
         (cond
           ((null hds)
            (princ "\n[PCXSECROOM] Khong co dau phun HUONG XUONG nam trong gian phong giao duong cat - khong ve dau phun.") nil)
           (T
            ;; 3. gan dau phun voi ong nhanh tren mat bang (layer DTP_*DN..) + kiem tra block te / co
            (setq *xsr:teecy* nil *xsec:cw* w *xsh:skip* nil *xsh:flip* nil *xsh:att* nil *xsh:tee* nil *xsh:elb* nil *xsh:red* nil
                  *xsh:mainx* nil *xsp:rf* nil *xsp:vseg* nil
                  mls (vl-remove-if-not '(lambda (x) (tblsearch "LAYER" x)) (kb:mainlist)))
            (setq att (xsh:attach hds m u t1 mls))
            (setq hds (xsh:typical hds m u))
            (setq att (vl-remove-if-not '(lambda (h) (assoc (caddr h) *xsh:att*)) hds))
            (setq wh (xsh:wh st))
            (cond
              ((null att)
               (princ "\n[PCXSECROOM] Dau phun trong phong khong nam tren ong nhanh (layer DTP_*DN25..65) tren mat bang - chi ve dau phun + doan DN25, khong ve te / co / ong nhanh."))
              ((null wh)
               (princ "\n[PCXSECROOM] Khong do duoc kich thuoc MCDAUPHUN - khong ve te / co / ong nhanh.") (setq att nil))
              ((xsh:fitcheck att wd)
               (princ "\n[PCXSECROOM] Thieu / loi block te, co (xem tren) - chi ve dau phun + doan DN25, khong ve te / co / ong nhanh.") (setq att nil)))
            (if (null att) (setq *xsh:att* nil))
            (if (and hds (< (length hds) (length (car hc))))
              (princ (strcat "\n[PCXSECROOM] Dau phun hop le duoi tran: " (itoa (length hds)) ".")))
            (list hds (list "DN" (car (car r)) (cadr (car r)) st wh) dd brh (mapcar 'caddr att) flip)))))))
)

;; Tim THAN te (truc ong chay) theo toa do cuc bo block (so voi diem chen), do tu 2 MAT DAU THANG DUNG o 2 dau thang ngang
;; cua block (cho ong vao / ra), khong dung tam hop bao (hop bao con chua co, dau noi nhanh). nil neu khong do duoc.
(setq *xsr:teecy* nil)
(defun xsr:teecy (bn / en r objs o mn mx bbs xmin xmax tol sel ylo yhi w h x0 x1)
  (if (assoc bn *xsr:teecy*)
    (cdr (assoc bn *xsr:teecy*))
    (progn
      (if (setq en (xsp:insn bn '(0.0 0.0 0.0) '(1.0 0.0 0.0) '(0.0 0.0 1.0) "0"))
        (progn
          (setq r (vl-catch-all-apply 'vla-explode (list (vlax-ename->vla-object en))))
          (vl-catch-all-apply 'entdel (list en))
          (if (not (vl-catch-all-error-p r))
            (progn
              (setq objs (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value r)))))
              (if (vl-catch-all-error-p objs) (setq objs nil))
              (foreach o objs
                (setq mn nil mx nil)
                (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx))))
                  (if (and mn mx)
                    (setq bbs (cons (list (vlax-safearray->list mn) (vlax-safearray->list mx)) bbs)))))
              (foreach o objs (vl-catch-all-apply 'vla-delete (list o)))
              (if bbs
                (progn
                  (setq xmin (apply 'min (mapcar '(lambda (b) (car (car b))) bbs))
                        xmax (apply 'max (mapcar '(lambda (b) (car (cadr b))) bbs))
                        tol (+ (* 0.02 (- xmax xmin)) 1e-6))
                  (foreach b bbs
                    (setq x0 (car (car b)) x1 (car (cadr b)) w (- x1 x0) h (- (cadr (cadr b)) (cadr (car b))))
                    (if (and (> h 1e-6) (< w (* 0.25 h))
                             (or (<= (abs (- x0 xmin)) tol) (<= (abs (- x1 xmax)) tol)))
                      (setq sel (cons b sel))))
                  (if sel
                    (setq ylo (apply 'min (mapcar '(lambda (b) (cadr (car b))) sel))
                          yhi (apply 'max (mapcar '(lambda (b) (cadr (cadr b))) sel))
                          r (/ (+ ylo yhi) 2.0))
                    (setq r nil))))))))
      (setq *xsr:teecy* (cons (cons bn (if (numberp r) r nil)) *xsr:teecy*))
      (if (numberp r) r nil)))
)

;; Dat 1 cum (xsp:drawasm): te giua tuyen / co dau tuyen. TE: tu dong NANG te len cho tim than te trung truc ong nhanh
;; (diem chen block te khong nam tren tim te) - doan DN25 duoc keo dai tuong ung. Tra asm dung cho tuyen ong nhanh | nil
(defun xsr:putasm (pt a ux uy nz / made a2 info rt cxl yc dyw)
  (setq a2 a)
  (if (and (= (nth 17 a) "TE") (setq info (cdr (assoc (nth 9 a) *xsh:tee*))))
    (progn
      (setq rt (nth 1 a) cxl (car info)
            yc (if (setq yc (xsr:teecy (nth 12 a))) yc (- (cadr info) (/ (nth 3 info) 2.0)))
            dyw (- (+ (* cxl (sin rt)) (* yc (cos rt)))))
      (if (> (abs dyw) (xsec:tolg))
        (setq a2 (xsh:setnth (xsh:setnth a2 0 (list (car (nth 0 a)) (+ (cadr (nth 0 a)) dyw)))
                             3 (list (car (nth 3 a)) (+ (cadr (nth 3 a)) dyw)))))))
  (if (setq made (xsp:drawasm pt a2 ux uy nz))
    (progn
      (foreach m made (xsr:tag m))
      a))
)

;; Cac ong chinh (block MCONGCHINH da ve boi PCXSECSPK) nam TREN tran: ((x-tam y-tam ban-kinh y-day-hop-bao) ...) toa do cuc bo mat cat.
;; Tam + ban kinh = hinh tron lon nhat trong block (nhu xsh:maintop); khong co hinh tron -> ban kinh nil, x = giua hop bao
(defun xsr:mainblks (pt hc p1 p2 / ss i e bx nm res cs best q)
  (if (setq ss (ssget "_C" p1 p2 '((0 . "INSERT"))))
    (repeat (setq i (sslength ss))
      (setq e (ssname ss (setq i (1- i))) nm (rb:blkname e))
      (if (and nm (= (strcase nm) (strcase *xsp:blk*))
               (null (assoc -3 (entget e '("PCXSR"))))
               (setq bx (xsh:locbox e pt))
               (> (nth 1 bx) hc))
        (progn
          (setq best nil
                cs (vl-catch-all-apply 'xsh:circles (list (vlax-ename->vla-object e) 0)))
          (if (vl-catch-all-error-p cs) (setq cs nil))
          (foreach c cs (if (or (null best) (> (caddr c) (caddr best))) (setq best c)))
          (if best
            (progn
              (setq q (trans (list (car best) (cadr best) 0.0) 0 1))
              (setq res (cons (list (- (car q) (car pt)) (- (cadr q) (cadr pt)) (caddr best) (nth 1 bx)) res)))
            (setq res (cons (list (/ (+ (nth 0 bx) (nth 2 bx)) 2.0) (nth 1 bx) nil (nth 1 bx)) res)))))))
  res
)

;; Dau tuyen ong nhanh nam duoi 1 ong chinh (cung x, trong 0.6 m): CO90 quay LEN + ong dung (2 duong) toi day ong chinh.
;; Rut ngan tuyen o dau do mot doan = mieng co. Tra (asms-moi . so-cum-da-ve)
(defun xsr:risers (pt asms cands ux uy nz / runs run a0 jy newrun k piece xe d dn lay best bd info bn od r2 ins kx ky ytop yb made lx tol n out rr)
  (setq tol (* 0.6 (xsec:fac)) n 0)
  (foreach a asms
    (if (and (= (nth 7 a) "L") (nth 8 a) (not (member (nth 8 a) runs))) (setq runs (cons (nth 8 a) runs))))
  (foreach run runs
    (setq a0 (vl-some '(lambda (a) (if (and (= (nth 7 a) "L") (equal (nth 8 a) run)) a)) asms)
          jy (cadr (car a0)) newrun run)
    (foreach k '(L R)
      (setq piece (if (= k 'L) (car newrun) (last newrun))
            xe (if (= k 'L) (car piece) (cadr piece))
            d  (if (= k 'L) 1.0 -1.0)
            dn (caddr piece) lay (cadddr piece) best nil bd 1e99)
      (foreach c cands
        (if (and (<= (abs (- (car c) xe)) tol) (< (abs (- (car c) xe)) bd) (> (cadr c) (+ jy (xsec:tolg))))
          (setq best c bd (abs (- (car c) xe)))))
      (if (and best (xsp:odof dn) (setq info (xsh:elbget dn)))
        (progn
          (setq xe (car best)                                   ; truc ong dung = tim ong chinh
                bn (strcat "CO90_DN" (itoa dn)) od (xsp:mm2du (xsp:odof dn)) r2 (/ od 2.0)
                lx (nth 2 info)
                kx (* d (nth 0 info)) ky (nth 1 info)
                ins (xsh:elbins xe jy 0.0 kx ky info)
                yb (+ jy (nth 3 info))
                ;; cat ong theo duong tron ong chinh: dau ong nam tren cung tron o x = tam +/- r2
                ytop (cond ((and (nth 2 best) (> (nth 2 best) r2)) (- (cadr best) (sqrt (- (* (nth 2 best) (nth 2 best)) (* r2 r2)))))
                           ((nth 2 best) (- (cadr best) (nth 2 best)))
                           (T (cadddr best))))
          (cond
            ((<= (- ytop yb) (xsec:tolg))
             (princ "\n[PCXSECROOM] Dau ong nhanh khong thap hon ong chinh du de dat co + ong dung - chua noi."))
            ((>= (if (= k 'L) (+ xe lx) 0.0) (if (= k 'L) (cadr piece) 1e30)))   ; doan qua ngan
            ((and (= k 'R) (<= (- xe lx) (car piece))))
            ((setq made (xsh:rdraw pt bn lay ins 0.0 kx ky xe ytop yb r2 ux uy nz 0.0))
             (foreach m made (xsr:tag m))
             (setq n (1+ n))
             (setq newrun
               (if (= k 'L)
                 (cons (list (+ xe lx) (cadr piece) (caddr piece) (cadddr piece)) (cdr newrun))
                 (append (reverse (cdr (reverse newrun)))
                         (list (list (car piece) (- xe lx) (caddr piece) (cadddr piece)))))))))))
    (setq out (cons (cons run newrun) out)))
  (cons (mapcar '(lambda (a)
                   (if (and (= (nth 7 a) "L") (setq rr (assoc (nth 8 a) out)))
                     (xsh:setnth a 8 (cdr rr))
                     a))
                asms)
        n)
)

;; ve dau phun (MCDAUPHUN huong xuong) duoi tran + te / co + nhanh DN25 + ong nhanh + ong dung len ong chinh
;; spk = (hds ho1 dd brh attens flip p1 p2) voi x DA lat. Dau phun khong dung duoc cum -> chi ve doan DN25 (2 duong) tren dau phun.
;; Mai gia lap: xp = wd, h1 = h2 = 1e9 (khong gioi han cao do); khong ty treo.
(defun xsr:spkdraw (pt wd hc spk / hds ho1 dd brh attens flip p1 p2 ux uy nz ang ca sa ux2 uy2 sc od lay25 n h e pw cy bx top lay res asms made r nasm nstub a2 cands rs nris)
  (setq hds (car spk) ho1 (cadr spk) dd (caddr spk) brh (cadddr spk) attens (nth 4 spk) flip (nth 5 spk)
        p1 (nth 6 spk) p2 (nth 7 spk)
        ux (trans '(1.0 0.0 0.0) 1 0 T) uy (trans '(0.0 1.0 0.0) 1 0 T) nz (trans '(0.0 0.0 1.0) 1 0 T)
        ang (- (- 0.0 (caddr ho1)) (* 1.5 pi)) ca (cos ang) sa (sin ang)
        ux2 (list (+ (* ca (car ux)) (* sa (car uy))) (+ (* ca (cadr ux)) (* sa (cadr uy))) (+ (* ca (caddr ux)) (* sa (caddr uy))))
        uy2 (list (+ (* (- sa) (car ux)) (* ca (car uy))) (+ (* (- sa) (cadr ux)) (* ca (cadr uy))) (+ (* (- sa) (caddr ux)) (* ca (caddr uy))))
        od  (xsp:mm2du (if (xsp:odof 25) (xsp:odof 25) 33.7))
        lay25 (xsp:lay25 "0")
        cy (- hc dd) n 0 nasm 0 nstub 0 nris 0 asms nil
        *xsh:flip* flip *xsh:seen* nil *xsh:nasm* 0 *xsh:nco* 0 *xsh:nred* 0 *xsh:rnote* nil *xsh:nris* 0 *xsh:nmid* 0 *xsh:ntee* 0
        *xsh:grps* nil *xsh:nhang* 0 *xsh:hskip* nil *xsh:hplaced* nil *xsh:hanginfo* nil *xsh:mt* nil *xsh:rdone* nil)
  (foreach h hds
    (setq pw (xsec:u2w pt (car h) cy)
          lay (cdr (assoc 8 (entget (caddr h))))
          lay (if (and lay (tblsearch "LAYER" lay)) lay "0")
          sc  (xsh:scale (caddr h))
          e   (xsp:insns *xsh:blk* (xsp:insat pw (mapcar '(lambda (v) (* sc v)) (cadr ho1)) ux2 uy2 nz) ux2 nz (xsec:flay lay) sc))
    (if e
      (if (xsp:setvis (vlax-ename->vla-object e) (strcase (cadddr ho1)))
        (vl-catch-all-apply 'entdel (list e))
        (progn
          (xsr:tag e)
          (setq n (1+ n) res nil)
          ;; cum te (giua tuyen) / doan DN25 (dau tuyen, bo co) - chi dau phun nam tren ong nhanh tren mat bang
          (if (member (caddr h) attens)
            (progn
              (setq res (xsh:asm (car h) cy 0.0 "DN" (caddr h) ho1 wd wd 1.0e9 1.0e9))
              (if (car res)
                (if (setq a2 (xsr:putasm pt (car res) ux uy nz))
                  (setq asms (cons a2 asms) nasm (1+ nasm))
                  (setq res (cons nil "khong ve duoc te / DN25")))
                (princ (strcat "\n[PCXSECROOM] Dau phun x=" (rtos (car h) 2 1) ": " (cdr res) " - chi ve doan DN25.")))))
          ;; khong dung duoc cum -> doan DN25 don gian (2 duong) tren dau phun
          (if (or (null (car res)) (null (member (caddr h) attens)))
            (if (and (> brh 0.0) (setq bx (xsh:locbox e pt)))
              (progn
                (setq top (nth 3 bx) nstub (1+ nstub))
                (xsh:pladd (xsr:mk (xsec:u2w pt (- (car h) (/ od 2.0)) top) (xsec:u2w pt (- (car h) (/ od 2.0)) (+ top brh)) (xsec:flay lay25)))
                (xsh:pladd (xsr:mk (xsec:u2w pt (+ (car h) (/ od 2.0)) top) (xsec:u2w pt (+ (car h) (/ od 2.0)) (+ top brh)) (xsec:flay lay25))))))))))
  (if asms
    (progn
      (setq asms (reverse asms))
      ;; dau tuyen ong nhanh duoi ong chinh: co quay len + ong dung toi day ong chinh
      (if (and p1 p2 (setq cands (xsr:mainblks pt hc p1 p2)))
        (progn
          (setq rs (xsr:risers pt asms cands ux uy nz) asms (car rs) nris (cdr rs)))
        (princ "\n[PCXSECROOM] Khong thay ong chinh (MCONGCHINH) tren mat cat phia tren tran - khong noi ong chinh."))
      ;; ong nhanh chay doc mat cat qua cac te
      (setq r (xsh:drawruns pt asms wd wd 1.0e9 1.0e9 ux uy nz nil))
      (if r
        (foreach m (cdr r) (xsr:tag m))
        (princ "\n[PCXSECROOM] Khong ve duoc ong nhanh doc mat cat (da xoa) - chi con te + DN25."))
      (if *xsh:rnote* (foreach nt (reverse *xsh:rnote*) (princ (strcat "\n[PCXSECROOM] " nt))))))
  (vl-catch-all-apply 'xsh:pipefin nil)   ; [MOI] ong -> polyline khep kin + wipeout
  (list n nasm nstub nris)
)

;; pt = goc trai-duoi mat cat (UCS); rooms = ((x0 x1) ..) toa do cuc bo; hc = cao tran. Tra so doan ve, nil neu loi (da xoa)
(defun xsr:draw (pt wd hc rooms lay / made ok e xs tg x)
  (setq made nil ok T xs nil tg (xsec:tolg))
  (foreach r rooms
    (if ok
      (if (setq e (xsr:mk (xsec:u2w pt (car r) hc) (xsec:u2w pt (cadr r) hc) lay))
        (setq made (cons e made))
        (setq ok nil))))
  (foreach r rooms
    (foreach x (list (car r) (cadr r))
      (if (and ok (> x tg) (< x (- wd tg)) (not (vl-some '(lambda (y) (< (abs (- x y)) tg)) xs)))
        (progn
          (setq xs (cons x xs))
          (if (setq e (xsr:mk (xsec:u2w pt x 0.0) (xsec:u2w pt x hc) lay))
            (setq made (cons e made))
            (setq ok nil))))))
  (if (not ok) (foreach e made (vl-catch-all-apply 'entdel (list e))))
  (if ok (length made))
)

(defun xsr:go (pt wd hc rooms rln p1 p2 spk / ss i n k r)
  (rb:ubegin) (setq *xsr:u* T)
  (if (setq ss (ssget "_C" p1 p2 '((0 . "LINE,INSERT") (-3 ("PCXSR")))))     ; ban cu cua lenh nay tren mat cat -> xoa, ve lai
    (repeat (setq i (sslength ss)) (entdel (ssname ss (setq i (1- i))))))
  (setq n (xsr:draw pt wd hc rooms rln))
  (if (and n spk)
    (progn
      (setq r (vl-catch-all-apply 'xsr:spkdraw (list pt wd hc (append spk (list p1 p2)))))
      (if (vl-catch-all-error-p r)
        (princ (strcat "\n[PCXSECROOM] Loi khi ve dau phun: " (vl-catch-all-error-message r)))
        (princ (strcat "\n[PCXSECROOM] Da ve " (itoa (car r)) " / " (itoa (length (car spk))) " dau phun HUONG XUONG duoi tran (cach tran "
                       (rtos (caddr spk) 2 1) " " *rb:un* "; DN25 dai " (rtos (cadddr spk) 2 1) " " *rb:un* "): "
                       (itoa (cadr r)) " dau phun co te / DN25 + ong nhanh, " (itoa (caddr r)) " dau phun chi co doan DN25, "
                       (itoa (cadddr r)) " co + ong dung noi ong chinh (khong ty treo).")))))
  (rb:uend) (setq *xsr:u* nil)
  n
)

;; p1 p2 = 2 goc quet chon mat cat da ve (UCS) ; w = vung mat bang (WCS)
(defun xsr:run0 (p1 p2 w / zz tolg q1 q2 sw lwl lal lwn rln hc ws rs vs xl xr yf yt wd cu g split xp flip rooms n spk)
  (setq zz (caddr p1) tolg (xsec:tolg)
        q1 (trans p1 1 0) q2 (trans p2 1 0)
        sw (list (min (car q1) (car q2)) (min (cadr q1) (cadr q2)) (max (car q1) (car q2)) (max (cadr q1) (cadr q2)))
        lwl (if *rb:lw* (vl-remove "" (dr:split *rb:lw* "|")))
        lal (if *rb:la* (vl-remove "" (dr:split *rb:la* "|")))
        rln (if (rb:regr "RoomWall")
              (vl-some '(lambda (x) (if (tblsearch "LAYER" x) x)) (vl-remove "" (dr:split (rb:regr "RoomWall") "|"))))
        hc  (xsr:ceilh))
  (cond
    ((null w) (princ "\n[PCXSECROOM] Chua quet chon mat bang.") nil)
    ((null lwl) (princ "\n[PCXSECROOM] Chua khai bao layer TUONG BAO.") nil)
    ((null rln) (princ "\n[PCXSECROOM] Chua khai bao layer TUONG PHONG (hoac layer khong con trong ban ve).") nil)
    ((null hc) (princ "\n[PCXSECROOM] Chieu cao den tran chua hop le (so > 0 + don vi mm / cm / m).") nil)
    (T
     ;; 1. nhan dien mat cat da ve: 2 tuong dung (layer TUONG BAO) -> trai / phai / san / dinh tuong
     (setq ws (mapcar '(lambda (s) (list (xsd:u2 (car s)) (xsd:u2 (cadr s)))) (xsec:collect lwl "c" sw))
           rs (mapcar '(lambda (s) (list (xsd:u2 (car s)) (xsd:u2 (cadr s)))) (xsec:collect lal "o" sw)))
     (setq *xsec:cw* nil)
     (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
     (setq vs (vl-remove-if-not '(lambda (s) (< (abs (- (car (car s)) (car (cadr s)))) tolg)) ws))
     (cond
       ((null vs) (princ "\n[PCXSECROOM] Khong thay doan TUONG BAO thang dung trong vung quet - quet lai de bao tron mat cat da ve.") nil)
       (T
        (setq xl (apply 'min (mapcar '(lambda (s) (car (car s))) vs))
              xr (apply 'max (mapcar '(lambda (s) (car (car s))) vs))
              yf (apply 'min (apply 'append (mapcar '(lambda (s) (list (cadr (car s)) (cadr (cadr s)))) vs)))
              yt (apply 'max (apply 'append (mapcar '(lambda (s) (list (cadr (car s)) (cadr (cadr s)))) vs)))
              wd (- xr xl))
        (cond
          ((<= wd (* 10.0 tolg)) (princ "\n[PCXSECROOM] 2 chan tuong trung nhau - khong ve duoc.") nil)
          (T
           ;; 2. vi tri cat tren mat bang (nhu PCXSECSPK)
           (setq cu (xsp:cutget))
           (if (null cu) (setq cu (xsp:askcut)))
           (setq *xsp:cut* nil)
           (cond
             ((or (null cu) (eq cu 'CANCEL)) (princ "\n[PCXSECROOM] Da huy chon vi tri cat - khong ve gi.") nil)
             (T
              (setq g (if (listp cu) (xsp:geomcut w lwl lal cu) (xsec:geom w lwl lal)))   ; g = (B xp t1 m u)
              (cond
                ((null g) (princ "\n[PCXSECROOM] Khong dung duoc mat cat tai vi tri cat da chon (xem ly do o tren) - khong ve gi.") nil)
                ((> (abs (- (car g) wd)) (+ (* 0.02 wd) (* 2.0 tolg)))
                 (princ (strcat "\n[PCXSECROOM] Be rong mat cat da ve (" (rtos wd 2 1) ") khac be rong tai duong cat tren mat bang ("
                                (rtos (car g) 2 1) ") - hay chon dung duong cat / dung mat cat. Khong ve gi."))
                 nil)
                (T
                 ;; 3. mat cat da ve co bi Lat trai/phai khong: so vi tri dinh mai ve (diem cao nhat cua layer DINH MAI) voi mat bang
                 (setq split nil xp (cadr g))
                 (foreach s rs (foreach q s (if (or (null split) (> (cadr q) (cadr split))) (setq split q))))
                 (if split
                   (setq flip (< (abs (- (- (car split) xl) (- (car g) xp))) (abs (- (- (car split) xl) xp))))
                   (progn (setq flip nil)
                          (princ "\n[PCXSECROOM] Khong thay duong mai trong vung quet - gia dinh mat cat KHONG bi lat trai/phai.")))
                 ;; 4. gian phong giao duong cat
                 (setq rooms (xsr:roomivs w (nth 3 g) (nth 4 g) (nth 2 g) (car g)))
                 (cond
                   ((null rooms)
                    (princ "\n[PCXSECROOM] Khong co polyline TUONG PHONG nao giao duong cat trong vung mat bang - khong ve gi.") nil)
                   (T
                    (setq spk (xsr:prepspk w (nth 3 g) (nth 4 g) (nth 2 g) (car g) rooms flip))
                    (if (and flip spk)
                      (setq spk (cons (mapcar '(lambda (h) (cons (- (car g) (car h)) (cdr h))) (car spk)) (cdr spk))))
                    (if flip
                      (setq rooms (reverse (mapcar '(lambda (r) (list (- (car g) (cadr r)) (- (car g) (car r)))) rooms))))
                    (if (> hc (+ (- yt yf) tolg))
                      (princ "\n[PCXSECROOM] Luu y: cao tran LON HON chieu cao tuong bao cua mat cat - kiem tra lai khai bao."))
                    (setq n (xsr:go (list xl yf zz) wd hc rooms rln p1 p2 spk))
                    (cond
                      (n (princ (strcat "\n[PCXSECROOM] Da ve " (itoa (length rooms)) " gian phong co tran (be rong: "
                                        (apply 'strcat (mapcar '(lambda (r) (strcat (rtos (- (cadr r) (car r)) 2 1) " ")) rooms))
                                        *rb:un* "; cao tran " (rtos hc 2 1) " " *rb:un* "; "
                                        (if flip "mat cat dang LAT trai/phai" "mat cat khong lat") ") - layer " rln "."))
                         T)
                      (T (princ "\n[PCXSECROOM] LOI khi tao doi tuong - da xoa phan vua ve.") nil))))))))))))))
)

(defun xsr:run (p1 p2 w / r)
  (setq r (vl-catch-all-apply 'xsr:run0 (list p1 p2 w)))
  (if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil))
  (setq *xsec:cw* nil)
  (cond
    ((vl-catch-all-error-p r)
     (if *xsr:u* (progn (vl-catch-all-apply 'rb:uend nil) (setq *xsr:u* nil)))
     (if (not (wcmatch (strcase (vl-catch-all-error-message r)) "*BREAK*,*CANCEL*,*EXIT*"))
       (princ (strcat "\nLoi: " (vl-catch-all-error-message r))))
     nil)
    (T r))
)

;; DIEM VAO (giao dien C# goi): w = vung mat bang (WCS)
(defun xsr:exec (w / p1 p2)
  (xlib:reset)
  (cond
    ((not (xsr:ceilon))
     (princ "\n[PCXSECROOM] Chua tich 'Co gian phong co tran trong nha' - mo trang Gian phong co tran, tich chon va khai bao chieu cao."))
    ((rb:need "PCXSECROOM - Gian phong co tran tren mat cat"
              '(("Wall" "L" "Layer TUONG BAO") ("Apex" "L" "Layer DINH MAI") ("RoomWall" "L" "Layer TUONG PHONG")))
     (kb:load)
     (setq p1 (getpoint "\nQuet chon MAT CAT DA VE - goc thu nhat: "))
     (if p1 (setq p2 (getcorner p1 "\nGoc doi dien: ")))
     (if (and p1 p2) (xsr:run p1 p2 w) (princ "\nDa huy - khong ve gi."))))
  (princ)
)

(defun c:PCXSECROOM ( / h)
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nPCXSECROOM chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (progn
      (if (null *rb:un*) (setq *rb:un* "mm"))
      (if (not (and (xsr:ceilon) (xsr:ceilh)))
        (if (and (setq h (getreal "\nCao den TRAN gian phong, tinh tu san (mm): ")) (> h 0.0))
          (progn (rb:regw "XSpkCeil" "1") (rb:regw "XSpkCeilH" (rtos h 2 4)) (rb:regw "XSpkCeilHU" "mm"))))
      (if (and (xsr:ceilon) (xsr:ceilh))
        (xsr:exec (list (car (getvar "EXTMIN")) (cadr (getvar "EXTMIN")) (car (getvar "EXTMAX")) (cadr (getvar "EXTMAX")))))))
  (princ)
)

;;;@@@ BEGIN MODULE SPISO @@@
(setq *pc:loading* "SPISO")

;;; ============================================================
;;; SPISO - CHUYEN MAT BANG SPRINKLER SANG HINH ISO (lenh SPISO, SPISOSET; tien to spi:, bien *spi:...*)
;;;   CHI co trong bo PC_Xuong.lsp (nha xuong / kho): khi chuyen sang nha cong cong,
;;;   pc:use dat c:SPISO, c:SPISOSET va cac ham spi: ve nil (lenh con guard kieu loai nhu PCXSEC).
;;;   (Lenh SPGEN - ve so do ISO tu thong so - DA BO.)
;;;
;;;   SPISO    : quet chon ONG + DAU PHUN tren mat bang -> chuyen sang hinh chieu ISO (2D isometric phang / 3D).
;;;   SPISOSET : bang DCL khai bao thong so 1 lan (kieu ve, don vi, cao do ong, chieu dai ong toi dau phun, doc mai).
;;;
;;;   LAYER ONG: KHONG can khai bao - doan ong ISO giu layer cua doi tuong ong (LINE / LWPOLYLINE) duoc QUET CHON.
;;;     Ong xuong / len dau phun lay layer cua ong nguon gan nhat (trong dung sai noi); khong co ong -> khong ve ong, bao ro.
;;;     Loai doi tuong ong chua ho tro (ARC, SPLINE, POLYLINE...) -> bao ro va bo qua.
;;;   DAU PHUN ISO: LUON la block A (khoa IsoBlkA, dynamic block co Visibility; state LEN / XUONG tu doc tu block).
;;;     Diem chen block A = DAU ong xuong / len dau phun. Ty le block A = ty le block dau phun nguon tren mat bang.
;;;   Huong dau phun nguon: ten block = BlkUp -> LEN; = BlkDn -> XUONG; neu BlkUp va BlkDn la CUNG 1 block thi
;;;     dung Visibility nguon (IsoSrcUp / IsoSrcDn, tuy chon); khong phan biet duoc -> HOI nguoi dung (khong tu doan).
;;;   MAI DOC: do doc (IsoSlope, % hoac do) > 0 -> dinh mai lay theo layer DINH MAI da khai bao (PCKHAIBAO, khoa Apex;
;;;     khong co -> chon 2 diem). Cao do ong IsoZ = cao do tai dinh, giam theo khoang cach NHO NHAT toi cac doan dinh;
;;;     doan ong cat qua dinh duoc be gay tai dinh.
;;;   Khoa registry (HKCU\Software\RAIBLOCK): IsoBlkA IsoSrcUp IsoSrcDn (PCKHAIBAO muc 6) |
;;;     bang SPISOSET: IsoMode IsoUn IsoZ IsoD IsoSlope IsoSlopeU IsoSet. So khai bao tinh bang mm, tu quy doi sang *rb:un*.
;;;   LWPOLYLINE co bulge: cung duoc xap xi bang cac doan thang (<= 10 do, rb:wpts); lenh bao so polyline co cung.
;;;   An toan: 1 nhom undo; huy / loi giua chung -> xoa het doi tuong ISO da tao do dang. Khong doi bien he thong.
;;; ============================================================

(setq *spi:c30* (cos (/ pi 6.0)) *spi:s30* 0.5)
(setq *spi:base* '(0.0 0.0 0.0) *spi:f* 1.0 *spi:mode* "2D" *spi:made* nil *spi:u* nil)
(setq *spi:segs* nil *spi:heads* nil *spi:skip* nil *spi:nbulge* 0 *spi:nolink* 0)
(setq *spi:blk* nil *spi:stup* nil *spi:stdn* nil *spi:nup* 0 *spi:ndn* 0 *spi:nl* 0)
(setq *spi:k* 0.0 *spi:rdg* nil *spi:flat* nil)   ; mai doc: k = tan(goc doc), *spi:rdg* = cac doan dinh mai ((a b) ...) WCS, XY
(setq *spi:tol* 150.0)
;; lenh SPGEN da bo: xoa dinh nghia cu neu con sot tu ban nap truoc trong phien AutoCAD
(setq c:SPGEN nil spi:branch nil spi:roles nil spi:pickpipe nil spi:txtlay nil spi:txt nil spi:readang nil
      spi:label nil spi:valve nil spi:dn nil spi:geti nil spi:askdir nil)

;;; ---------------- don vi (mm -> don vi ban ve) ----------------
(defun spi:unit ()
  (if (null *rb:un*) (setq *rb:un* "mm"))
  (setq *spi:f* (cond ((= *rb:un* "cm") 0.1) ((= *rb:un* "m") 0.001) (T 1.0)))
)

(defun spi:u (mm) (* mm *spi:f*))

(defun spi:askunit ( / k)
  (initget "mm cm m")
  (if (setq k (getkword (strcat "\nDon vi ban ve [mm/cm/m] <" *rb:un* ">: ")))
    (setq *rb:un* k))
  (spi:unit)
)

;;; ---------------- THONG SO ISO (giao dien PC_All_UI.dll) ----------------
(defun spi:loadset ()
  (if (member (rb:regr "IsoUn") '("mm" "cm" "m")) (setq *rb:un* (rb:regr "IsoUn")))
  (spi:unit)
  T
)

;; Giao dien khai bao SPISOSET da chuyen sang PC_All_UI.dll.

(defun spi:ensureset ( / r)
  (cond
    ((rb:regr "IsoSet") (spi:loadset))
    (T
     (princ "\nChua khai bao thong so SPISO. Bang SPISOSET da duoc mo; hay luu thong so roi chay SPISO lai.")
     (setq r (vl-catch-all-apply '(lambda () (command "PCLISOSET"))))
     (if (vl-catch-all-error-p r)
       (princ "\nKhong mo duoc SPISOSET. Hay NETLOAD PC_All_UI.dll truoc."))
     nil))
)
(defun c:SPISOSET ( / r)
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nSPISOSET chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (progn
      (setq r (vl-catch-all-apply '(lambda () (command "PCLISOSET"))))
      (if (vl-catch-all-error-p r)
        (princ "\nKhong mo duoc SPISOSET. Hay NETLOAD PC_All_UI.dll truoc."))))
  (princ)
)
;;; ---------------- nhap lieu + mac dinh registry ----------------
(defun spi:rnum (key def / s v)
  (setq s (rb:regr key))
  (if (and s (setq v (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2))) v def)
)

(defun spi:fmt (v) (rtos v 2 (if (equal v (fix v) 1e-9) 0 2)))

(defun spi:getr (key msg def)        ; doc tu bang khai bao (SPISOSET), KHONG hoi lai
  (spi:rnum key def)
)

(defun spi:askmode ()                ; kieu ve + don vi: doc tu bang khai bao (SPISOSET), KHONG hoi lai
  (spi:loadset)
  (setq *spi:mode* (if (member (rb:regr "IsoMode") '("2D" "3D")) (rb:regr "IsoMode") "2D"))
  (princ (strcat "\nThong so ISO (khai bao SPISOSET): kieu ve " *spi:mode* ", don vi ban ve " *rb:un* " (cac so khai bao tinh bang mm, tu quy doi)."))
  *spi:mode*
)

(defun spi:p3 (p) (list (car p) (cadr p) (if (caddr p) (caddr p) 0.0)))

(defun spi:iso (p / x y z)
  (setq p (spi:p3 p) x (car p) y (cadr p) z (caddr p))
  (if (= *spi:mode* "3D")
    (mapcar '+ *spi:base* (list x y z))
    (mapcar '+ *spi:base*
            (list (* (- x y) *spi:c30*)
                  (+ (* (+ x y) *spi:s30*) z)
                  0.0)))
)

(defun spi:fixz (p h)
  (setq p (spi:p3 p))
  (if (equal (caddr p) 0.0 1e-6) (list (car p) (cadr p) h) p)
)

;;; ---------------- MAI DOC ----------------
;; Goc doc (radian) tu gia tri khai bao: u = "PCT" (%) | "DEG" (do)
(defun spi:slpang (v u)
  (if (= u "DEG") (* (abs v) (/ pi 180.0)) (atan (/ (abs v) 100.0)))
)

;; Nap doc mai da khai bao -> *spi:k* = tan(goc doc); tra ve k (0 = mai bang)
(defun spi:loadslope ( / a)
  (setq a (spi:slpang (spi:rnum "IsoSlope" 0.0) (if (= (rb:regr "IsoSlopeU") "DEG") "DEG" "PCT"))
        *spi:k* (if (> a 1e-9) (/ (sin a) (cos a)) 0.0)
        *spi:rdg* nil)
  *spi:k*
)

;; Chuoi mo ta doc mai cho dong lenh
(defun spi:slpstr ( / a)
  (setq a (atan *spi:k*))
  (strcat "doc mai i = " (rtos (* 100.0 *spi:k*) 2 1) "% (" (rtos (* a (/ 180.0 pi)) 2 1) " do)")
)

;; Khoang cach CO DAU tu diem p (XY) toi duong thang chua doan dinh mai sg = (a b)
(defun spi:rsd (p sg / a b dx dy)
  (setq a (car sg) b (cadr sg) dx (- (car b) (car a)) dy (- (cadr b) (cadr a)))
  (/ (- (* dx (- (cadr p) (cadr a))) (* dy (- (car p) (car a)))) (sqrt (+ (* dx dx) (* dy dy))))
)

;; Doan dinh mai gan diem p nhat (khoang cach toi DOAN thang)
(defun spi:rnear (p / best bs dd sg)
  (setq best 1e99 bs nil)
  (foreach sg *spi:rdg*
    (setq dd (rb:dseg (list (car p) (cadr p)) (car sg) (cadr sg)))
    (if (< dd best) (setq best dd bs sg)))
  bs
)

;; Khoang cach tu p toi dinh mai = khoang cach NHO NHAT toi cac DOAN dinh mai (lien tuc, khong nhay cap
;; khi dinh mai la polyline co doan gay / nhieu duong dinh)
(defun spi:rdist (p / best dd sg)
  (setq best 1e99)
  (foreach sg *spi:rdg*
    (setq dd (rb:dseg (list (car p) (cadr p)) (car sg) (cadr sg)))
    (if (< dd best) (setq best dd)))
  best
)

;; [FIX v4] NGUYEN TAC DOC (theo mat cat nha xuong):
;;  - ONG CHINH (layer khai bao "Main"): NGANG tai cao do IsoZ = MAT PHANG CHUAN
;;  - ONG NHANH: xuat phat tu cho noi ong chinh, DOC LEN theo chieu dai ong nhanh (do doc IsoSlope so voi mat phang ong chinh):
;;        z(p) = IsoZ + k * (k/c tren mat bang tu p toi cho noi j cua cum nhanh)
;;    Moi CUM nhanh (cac doan noi nhau, khong phai ong chinh) co 1 diem noi j = diem cua cum gan ong chinh nhat.
;;  - DAU PHUN: di theo cao do ong nhanh; ong len / xuong ngan = IsoD.
;;    DAU CUOI cua nhanh (xa cho noi nhat): ngoai noc gio -> ong ngan IsoD; TRONG pham vi noc gio (layer NOC GIO = khoa "Ridge",
;;    da giac kin) -> ong NOI DAI THEM (chieu dai lay tu bang chon / registry IsoVentL, khong hoi lai).
;;  - Khong co ong chinh trong vung quet -> cach cu: z = IsoZ - k * k/c toi dinh mai (IsoZ = cao do tai dinh)
(setq *spi:mains* nil *spi:mainl* nil *spi:fz* nil *spi:curj* nil *spi:bcomp* nil *spi:jtab* nil
      *spi:hinfo* nil *spi:maxd* nil *spi:vents* nil *spi:extl* 0.0)

;; [FIX v7] ONG CHINH O GIUA NHA (gan DINH MAI / NOC GIO hon TUONG BAO), nhanh o 2 phia:
;;   cao do ong nhanh theo KHOANG CACH TOI DINH MAI: z = IsoZ + k*(kc dinh tai cho noi - kc dinh tai diem) -> gan dinh cao, xa dinh thap.
;;   Ong chinh SAT TUONG (gan tuong hon dinh, hoac khong co du lieu tuong / dinh) -> GIU NGUYEN cach cu (doc len theo chieu dai nhanh).
(setq *spi:rdg2* nil *spi:rm* nil *spi:stab* nil)

(defun spi:ismain (lay) (and lay *spi:mainl* (member (strcase lay) *spi:mainl*)))

(defun spi:hasmain ( / ml)
  (setq ml (mapcar 'strcase (kb:mainlist)))
  (vl-some '(lambda (sg) (and (member (strcase (caddr sg)) ml) (not (spi:isflat (caddr sg))))) *spi:segs*)
)

;; Diem gan p nhat tren doan ab (XY)
(defun spi:cpt (p a b / dx dy l2 tt)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) l2 (+ (* dx dx) (* dy dy)))
  (if (< l2 1e-12)
    (list (car a) (cadr a))
    (progn
      (setq tt (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l2)
            tt (max 0.0 (min 1.0 tt)))
      (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy)))))
)

(defun spi:d2 (p q) (distance (list (car p) (cadr p)) (list (car q) (cadr q))))

;; Cao do tai p: Z khac 0 giu nguyen; ong chinh ngang (*spi:fz*); ong nhanh doc len tu cho noi (*spi:curj*); khong co ong chinh -> theo dinh mai
(defun spi:zat (p h / z)
  (setq p (spi:p3 p))
  (cond
    ((not (equal (caddr p) 0.0 1e-6)) p)
    (*spi:fz* (list (car p) (cadr p) *spi:fz*))
    ((and (> *spi:k* 1e-9) *spi:curj*)
     (setq z (if *spi:rm*
                    (+ h (* *spi:k* (- (spi:rdist2 *spi:curj*) (spi:rdist2 p))))   ; [FIX v7] theo khoang cach toi dinh
                    (+ h (* *spi:k* (spi:d2 p *spi:curj*)))))
     (setq *spi:zmin* (if *spi:zmin* (min *spi:zmin* z) z)
           *spi:zmax* (if *spi:zmax* (max *spi:zmax* z) z))
     (list (car p) (cadr p) z))
    ((and (> *spi:k* 1e-9) *spi:rdg* (null *spi:mains*))
     (setq z (- h (* *spi:k* (spi:rdist p)))
           *spi:zmin* (if *spi:zmin* (min *spi:zmin* z) z)
           *spi:zmax* (if *spi:zmax* (max *spi:zmax* z) z))
     (list (car p) (cadr p) z))
    (T (list (car p) (cadr p) h)))
)

;; Gom cac doan ong nhanh thanh cum (chung dau mut); moi cum co diem noi j = diem cua cum gan ong chinh nhat
;; *spi:bcomp* = ((seg . lab) ...), *spi:jtab* = ((lab . j) ...)
(defun spi:buildcomp ( / bs n labs i j ch li lj m tl a b best bj dd lab q pt s2 done sg mg)
  (setq tl (spi:u 5.0) bs nil *spi:bcomp* nil *spi:jtab* nil)
  (foreach sg *spi:segs*
    (if (not (or (spi:isflat (caddr sg)) (spi:ismain (caddr sg)))) (setq bs (cons sg bs))))
  (setq bs (reverse bs) n (length bs) labs nil i 0)
  (repeat n (setq labs (cons (cons i i) labs) i (1+ i)))
  (setq labs (reverse labs) ch T)
  (while ch
    (setq ch nil i 0)
    (while (< i n)
      (setq j (1+ i) a (nth i bs))
      (while (< j n)
        (setq li (cdr (assoc i labs)) lj (cdr (assoc j labs)) b (nth j bs))
        (if (and (/= li lj)
                 (or (< (spi:d2 (car a) (car b)) tl) (< (spi:d2 (car a) (cadr b)) tl)
                     (< (spi:d2 (cadr a) (car b)) tl) (< (spi:d2 (cadr a) (cadr b)) tl)))
          (setq m (min li lj)
                labs (mapcar '(lambda (x) (if (or (= (cdr x) li) (= (cdr x) lj)) (cons (car x) m) x)) labs)
                ch T))
        (setq j (1+ j)))
      (setq i (1+ i))))
  (setq i 0)
  (foreach sg bs
    (setq *spi:bcomp* (cons (cons sg (cdr (assoc i labs))) *spi:bcomp*) i (1+ i)))
  ;; diem noi j cho tung cum
  (setq done nil i 0)
  (foreach sg bs
    (setq lab (cdr (assoc i labs)) i (1+ i))
    (if (not (member lab done))
      (progn
        (setq done (cons lab done) best 1e99 bj nil j 0)
        (foreach s2 bs
          (if (= (cdr (assoc j labs)) lab)
            (foreach pt (list (car s2) (cadr s2))
              (foreach mg *spi:mains*
                (setq dd (rb:dseg (list (car pt) (cadr pt)) (car mg) (cadr mg)))
                (if (< dd best) (setq best dd bj pt)))))
          (setq j (1+ j)))
        (if bj (setq *spi:jtab* (cons (cons lab bj) *spi:jtab*))))))
  T
)

;; ---- [FIX v7] ong chinh gan dinh mai hon tuong bao ----
(defun spi:rdist2 (p / best dd sg)
  (setq best 1e99)
  (if (and *spi:vents* (spi:invent p))
    0.0
    (progn
      (foreach sg *spi:rdg2*
        (setq dd (rb:dseg (list (car p) (cadr p)) (car sg) (cadr sg)))
        (if (< dd best) (setq best dd)))
      best))
)

;; Doan tuong bao (layer khoa "Wall") -> *spi:wsegs*. Doc ttu cac doan da quet chon + TOAN BO layer do tren tab hien hanh
;; (khong bat buoc phai quet chon tuong). LINE / LWPOLYLINE.
(setq *spi:wsegs* nil)
(defun spi:loadwalls ( / wl ss i en ed typ pts s)
  (setq *spi:wsegs* nil wl (rb:regr "Wall"))
  (if wl
    (progn
      (foreach s *spi:segs*
        (if (= (strcase (caddr s)) (strcase wl)) (setq *spi:wsegs* (cons (list (car s) (cadr s)) *spi:wsegs*))))
      (setq ss (vl-catch-all-apply 'ssget (list "_X" (list (cons 0 "LINE,LWPOLYLINE") (cons 8 wl) (cons 410 (getvar "CTAB"))))))
      (if (and ss (not (vl-catch-all-error-p ss)))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq en (ssname ss i) ed (entget en) typ (cdr (assoc 0 ed)) i (1+ i))
            (cond
              ((= typ "LINE")
               (setq *spi:wsegs* (cons (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))) *spi:wsegs*)))
              (T
               (setq pts (vl-catch-all-apply 'rb:wpts (list en)))
               (if (and pts (not (vl-catch-all-error-p pts)) (>= (length pts) 2))
                 (progn
                   (if (and (assoc 70 ed) (= 1 (logand 1 (cdr (assoc 70 ed)))))
                     (setq pts (append pts (list (car pts)))))
                   (while (cdr pts)
                     (setq *spi:wsegs* (cons (list (car pts) (cadr pts)) *spi:wsegs*)
                           pts (cdr pts))))))))))))
  *spi:wsegs*
)

;; Khoang cach tu p toi layer TUONG BAO; nil neu khong co
(defun spi:wdist (p / best dd s)
  (setq best nil)
  (foreach s *spi:wsegs*
    (setq dd (rb:dseg (list (car p) (cadr p)) (car s) (cadr s)))
    (if (or (null best) (< dd best)) (setq best dd)))
  best
)

;; T neu diem p (tren ong chinh) nam GAN DINH MAI HON TUONG BAO (can co ca du lieu dinh mai va tuong)
(defun spi:ridgemain (p / dw)
  (and *spi:rdg2* (setq dw (spi:wdist p)) (< (spi:rdist2 p) dw))
)

;; Nap MOC DINH de tinh cao do = cac doan layer DINH MAI (Apex) + canh cac da giac NOC GIO (Ridge).
;; Hai loai CONG LAI: o cac gian co noc gio thi dinh mai la mep noc gio (duong dinh Apex thuong chi con o cac gian khong co noc gio).
;; Diem nam TRONG da giac noc gio coi la tai dinh (khoang cach 0).
(defun spi:loadrdg2 ( / r0 pl a b na nv)
  (setq *spi:rdg2* nil na 0 nv 0)
  (if (and (> *spi:k* 1e-9) (rb:regr "Apex"))
    (progn
      (setq r0 *spi:rdg*)
      (vl-catch-all-apply 'spi:ridgelay nil)
      (setq *spi:rdg2* *spi:rdg* *spi:rdg* r0 na (length *spi:rdg2*))))
  (if (> *spi:k* 1e-9)
    (progn
      (spi:loadvents)
      (foreach pl *spi:vents*
        (setq a (last pl))
        (foreach b pl
          (if (> (distance (list (car a) (cadr a)) (list (car b) (cadr b))) 1e-6)
            (setq *spi:rdg2* (cons (list (list (car a) (cadr a)) (list (car b) (cadr b))) *spi:rdg2*)
                  nv (1+ nv)))
          (setq a b)))
      (princ (strcat "\n  Moc dinh de tinh cao do: " (itoa na) " doan DINH MAI + " (itoa nv) " canh NOC GIO (" (itoa (length *spi:vents*)) " vung)."))))
  *spi:rdg2*
)

;; Cat doan nhanh sg tai cho cat ong chinh mg, CHI khi cho cat o ong chinh gan dinh mai hon tuong (ong chinh nam giua nhanh)
(defun spi:cut1 (sg mg / a b x tl q1 q2 src)
  (setq tl (spi:u 5.0)
        a (list (car (car sg)) (cadr (car sg)))
        b (list (car (cadr sg)) (cadr (cadr sg)))
        x (inters a b (list (car (car mg)) (cadr (car mg))) (list (car (cadr mg)) (cadr (cadr mg))) T))
  (if (and x (> (spi:d2 x a) tl) (> (spi:d2 x b) tl))
    (progn
      (setq x  (list (car x) (cadr x) 0.0)
            q1 (list (car sg) x (caddr sg))
            q2 (list x (cadr sg) (caddr sg)))
      (if (setq src (spi:srcget sg))
        (setq *spi:srcof* (cons (cons q1 src) (cons (cons q2 src) *spi:srcof*))))
      (list q1 q2))
    (list sg))
)

(defun spi:splitmain ( / out sg pcs np mg p n0)
  (setq out nil n0 (length *spi:segs*))
  (if *spi:rdg2*
    (progn
      (foreach sg *spi:segs*
        (setq pcs (list sg))
        (if (and (not (spi:isflat (caddr sg))) (not (spi:ismain (caddr sg)))
                 (equal (if (caddr (car sg)) (caddr (car sg)) 0.0) 0.0 1e-6)
                 (equal (if (caddr (cadr sg)) (caddr (cadr sg)) 0.0) 0.0 1e-6))
          (foreach mg *spi:mains*
            (setq np nil)
            (foreach p pcs (setq np (append np (spi:cut1 p mg))))
            (setq pcs np)))
        (setq out (append (reverse pcs) out)))
      (setq *spi:segs* (reverse out))
      (if (> (length *spi:segs*) n0)
        (princ (strcat "\n  Ong chinh nam GIUA ong nhanh: da tach " (itoa (- (length *spi:segs*) n0))
                       " doan ong nhanh tai cho cat ong chinh.")))))
  T
)

;; Cac diem dau mut cua cum nhanh lab (*spi:bcomp* = ((seg . lab) ...))
(defun spi:clpts (lab / pts e)
  (foreach e *spi:bcomp*
    (if (= (cdr e) lab)
      (setq pts (cons (car (car e)) (cons (cadr (car e)) pts)))))
  pts
)

;; Moi cum nhanh: *spi:stab* = ((lab . T|nil) ...).
;; T = cum co diem nam XA DINH MAI HON cho noi ong chinh (nhanh di XUONG DOC tu ong chinh: ong chinh nam giua mai doc / tai dinh)
;;     -> cao do theo khoang cach toi dinh (gan dinh cao, xa dinh thap).
;; nil = moi diem deu gan dinh hon cho noi (ong chinh sat tuong, nhanh chi di LEN) -> GIU cach cu (doc len theo chieu dai nhanh).
(defun spi:buildmode ( / e lab j rj tl n p dn)
  (setq *spi:stab* nil n 0 tl (spi:u 50.0))
  (foreach e *spi:jtab*
    (setq lab (car e) j (cdr e) dn nil)
    (if *spi:rdg2*
      (progn
        (setq rj (spi:rdist2 j))
        (foreach p (spi:clpts lab)
          (if (> (spi:rdist2 p) (+ rj tl)) (setq dn T)))))
    (if dn (setq n (1+ n)))
    (setq *spi:stab* (cons (cons lab dn) *spi:stab*)))
  (princ (if *spi:rdg2*
           (strcat "\n  Nhanh di XUONG doc tu ong chinh (ong chinh nam giua mai / tai dinh): " (itoa n) "/" (itoa (length *spi:jtab*))
                   " cum - cao do theo khoang cach toi dinh mai (gan dinh cao, xa dinh thap); cum con lai (chi di len) giu cach cu.")
           "\n  Khong co layer DINH MAI / NOC GIO - giu cach doc cu cho moi nhanh."))
  T
)

;; Cum nhanh gan p nhat: (lab . j) hoac nil
(defun spi:headcomp (p / best bs dd sg)
  (setq best 1e99 bs nil)
  (foreach sg *spi:bcomp*
    (setq dd (rb:dseg (list (car p) (cadr p)) (car (car sg)) (cadr (car sg))))
    (if (< dd best) (setq best dd bs sg)))
  (if (and bs (<= best (* 3.0 *spi:tol*)))
    (assoc (cdr bs) *spi:jtab*))
)

;; Tinh cum + khoang cach toi j cua tung dau phun; dau CUOI = xa j nhat trong cum -> *spi:hinfo* = ((en lab d) ...), *spi:maxd* = ((lab . dmax) ...)
(defun spi:headinfo ( / h p c d cur)
  (setq *spi:hinfo* nil *spi:maxd* nil)
  (foreach h *spi:heads*
    (setq p (trans (cdr (assoc 10 (entget (car h)))) (car h) 0)
          c (spi:headcomp p))
    (if c
      (progn
        (setq d (spi:d2 p (cdr c)) cur (assoc (car c) *spi:maxd*))
        (setq *spi:hinfo* (cons (list (car h) (car c) d) *spi:hinfo*))
        (if cur
          (if (> d (cdr cur)) (setq *spi:maxd* (subst (cons (car c) d) cur *spi:maxd*)))
          (setq *spi:maxd* (cons (cons (car c) d) *spi:maxd*))))))
  T
)

;; Cac da giac NOC GIO (layer khoa "Ridge") trong khung quet
(defun spi:loadvents ( / lay la0 w0 lst e pts)
  (setq *spi:vents* nil lay (rb:regr "Ridge"))
  (if lay
    (progn
      (setq w0 *rb:win*)
      (setq *rb:win* (spi:selbox))
      (setq lst (vl-catch-all-apply 'rb:layerpolys (list lay 3)))
      (setq *rb:win* w0)
      (if (not (vl-catch-all-error-p lst))
        (foreach e lst
          (setq pts (vl-catch-all-apply 'rb:polypts (list e)))
          (if (and (not (vl-catch-all-error-p pts)) pts (>= (length pts) 3))
            (setq *spi:vents* (cons pts *spi:vents*)))))))
  *spi:vents*
)

(defun spi:invent (p) (vl-some '(lambda (pl) (rb:inpoly (list (car p) (cadr p)) pl (spi:u 1.0))) *spi:vents*))

;; Ve 1 doan ong theo doc mai. Cao do doc doan ong la gay khuc (be gay tai dinh / noi 2 mat mai):
;;  - cat qua 1 doan dinh: be gay dung tai dinh
;;  - cao do giua doan lech so voi noi suy thang > 1 mm: chia doi va xet tiep (toi da 8 cap); nguoc lai ve thang
(defun spi:sline (p1 p2 h lay lw)
  (if (and *spi:curj* (> *spi:k* 1e-9))
    (spi:sbr (spi:p3 p1) (spi:p3 p2) h lay lw 0)
    (spi:sline0 (spi:p3 p1) (spi:p3 p2) h lay lw 0))
)
;; ong nhanh: doc len theo k/c toi cho noi (phi tuyen khi doan khong di qua j) -> chia doi khi lech > 1 mm
(defun spi:sbr (p1 p2 h lay lw dep / pm z1 z2)
  (setq pm (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0) 0.0)
        z1 (caddr (spi:zat p1 h)) z2 (caddr (spi:zat p2 h)))
  (if (and (< dep 8) (equal (caddr p1) 0.0 1e-6) (equal (caddr p2) 0.0 1e-6)
           (> (abs (- (caddr (spi:zat pm h)) (/ (+ z1 z2) 2.0))) (spi:u 1.0)))
    (progn (spi:sbr p1 pm h lay lw (1+ dep)) (spi:sbr pm p2 h lay lw (1+ dep)))
    (spi:line (spi:zat p1 h) (spi:zat p2 h) lay lw))
)
(defun spi:sline0 (p1 p2 h lay lw dep / s1 d1 d2 tt pm z1 z2)
  (cond
    ((not (and (> *spi:k* 1e-9) *spi:rdg*
               (equal (caddr p1) 0.0 1e-6) (equal (caddr p2) 0.0 1e-6)))
     (spi:line (spi:zat p1 h) (spi:zat p2 h) lay lw))
    ;; cat qua doan dinh gan nhat (giao diem nam tren doan) -> be gay tai dinh
    ((and (setq s1 (spi:rnear p1))
          (< (* (setq d1 (spi:rsd p1 s1)) (setq d2 (spi:rsd p2 s1))) 0.0)
          (setq tt (/ d1 (- d1 d2))
                pm (list (+ (car p1) (* tt (- (car p2) (car p1))))
                         (+ (cadr p1) (* tt (- (cadr p2) (cadr p1)))) 0.0))
          (< (rb:dseg (list (car pm) (cadr pm)) (car s1) (cadr s1)) (spi:u 1.0)))
     (spi:line (spi:zat p1 h) (spi:zat pm h) lay lw)
     (spi:line (spi:zat pm h) (spi:zat p2 h) lay lw))
    (T
     (setq pm (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0) 0.0)
           z1 (caddr (spi:zat p1 h)) z2 (caddr (spi:zat p2 h)))
     (if (and (< dep 8) (> (abs (- (caddr (spi:zat pm h)) (/ (+ z1 z2) 2.0))) (spi:u 1.0)))
       (progn (spi:sline0 p1 pm h lay lw (1+ dep))
              (spi:sline0 pm p2 h lay lw (1+ dep)))
       (spi:line (spi:zat p1 h) (spi:zat p2 h) lay lw))))
)

;; Khung bao (xmin ymin xmax ymax) cua ong + dau phun da quet chon
(defun spi:selbox ( / pts p)
  (foreach sg *spi:segs* (setq pts (cons (car sg) (cons (cadr sg) pts))))
  (foreach h *spi:heads* (setq pts (cons (cdr (assoc 10 (entget (car h)))) pts)))
  (if pts
    (list (apply 'min (mapcar 'car pts)) (apply 'min (mapcar 'cadr pts))
          (apply 'max (mapcar 'car pts)) (apply 'max (mapcar 'cadr pts))))
)

;; Doc dinh mai tu layer DINH MAI da khai bao (PCKHAIBAO, khoa "Apex") -> *spi:rdg*. T neu doc duoc
;; Uu tien cac duong dinh mai giao khung bao vung quet chon; khong co thi lay het tren tab hien hanh.
(defun spi:ridgelay ( / lay la0 w0 lst r n ap a)
  (setq lay (rb:regr "Apex") *spi:rdg* nil)
  (if lay
    (progn
      (setq la0 *rb:la* w0 *rb:win* *rb:la* lay *rb:win* (spi:selbox))
      (setq r (vl-catch-all-apply 'rb:apexlist nil))
      (if (and (not (vl-catch-all-error-p r)) (null r) *rb:win*)
        (progn (setq *rb:win* nil) (setq r (vl-catch-all-apply 'rb:apexlist nil))))
      (setq *rb:la* la0 *rb:win* w0)
      (if (and r (not (vl-catch-all-error-p r)))
        (foreach ap r
          (setq a (car ap))
          (foreach b (cdr ap)
            (if (> (distance a b) 1e-6) (setq *spi:rdg* (cons (list a b) *spi:rdg*)))
            (setq a b))))
      (if *spi:rdg*
        (princ (strcat "\nDinh mai: " (itoa (length *spi:rdg*)) " doan tren layer DINH MAI '" lay "' (PCKHAIBAO)."))
        (princ (strcat "\nKhong doc duoc dinh mai tren layer '" lay "'"
                       (if (and (boundp '*rb:apexdiag*) *rb:apexdiag*) (strcat ": " *rb:apexdiag*) ".")))))
    (princ "\nChua khai bao layer DINH MAI (PCKHAIBAO)."))
  (if *spi:rdg* T)
)

;; SPISO: lay dinh mai theo layer DINH MAI; khong co -> chon 2 diem tren mat bang (mai 1 doc: mep CAO). nil neu bo qua
(defun spi:pickridge ( / a b)
  (princ (strcat "\nMai doc: " (spi:slpstr) ". Cao do ong khai bao = cao do tai dinh mai."))
  (cond
    ((spi:ridgelay) T)
    (T
     (princ "\nChon tay duong dinh mai (Enter = huy):")
     (setq a (getpoint "\nDiem 1 cua DUONG DINH mai tren mat bang (mai 1 doc: mep cao): "))
     (setq b (if a (getpoint a "\nDiem 2 cua duong dinh mai: ")))
     (cond
       ((null b) nil)
       ((< (distance (trans a 1 0) (trans b 1 0)) 1e-6)
        (princ "\nHai diem trung nhau - khong xac dinh duoc duong dinh mai.") nil)
       (T (setq a (trans a 1 0) b (trans b 1 0)
                *spi:rdg* (list (list (list (car a) (cadr a)) (list (car b) (cadr b)))))
          T))))
)

;; Diem goc mat bang = GOC DUOI TRAI cua khung bao ong + dau phun da quet chon (WCS), khong hoi pick
(defun spi:blpoint ( / bx)
  (setq bx (spi:selbox))
  (if bx (list (car bx) (cadr bx) 0.0))
)

(defun spi:ptstr (p) (strcat (rtos (car p) 2 2) "," (rtos (cadr p) 2 2)))

;;; ---------------- undo / loi: xoa doi tuong ISO tao do dang ----------------
(defun spi:begin ()
  (setq *spi:made* nil *spi:u* T *spi:nup* 0 *spi:ndn* 0 *spi:nl* 0)
  (rb:ubegin)
)

(defun spi:finish ()
  (if *spi:u* (progn (rb:uend) (setq *spi:u* nil)))
  (setq *spi:made* nil)
)

(defun spi:abort (msg / n e)
  (if (boundp 'spi:tmpclean) (vl-catch-all-apply 'spi:tmpclean nil))   ; [MOI] xoa ban explode tam
  (setq n (length *spi:made*))
  (foreach e *spi:made* (vl-catch-all-apply 'entdel (list e)))
  (setq *spi:made* nil)
  (if *spi:u* (progn (rb:uend) (setq *spi:u* nil)))
  (vl-catch-all-apply 'redraw nil)
  (cond
    ((and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*,*QUIT*")))
     (princ (strcat "\nLoi: " msg))
     (if (boundp 'pc:bt) (vl-catch-all-apply 'pc:bt nil))
     (princ (strcat "\nDung lenh - da xoa " (itoa n) " doi tuong ISO tao do dang, khong de lai hinh ve.")))
    (T (princ (strcat "\nDa huy - da xoa " (itoa n) " doi tuong ISO tao do dang."))))
  (princ)
)

;;; ---------------- ve co ban (moi doi tuong deu ghi vao *spi:made*) ----------------
(defun spi:make (ed / r)
  (setq r (vl-catch-all-apply 'entmakex (list ed)))
  (if (or (vl-catch-all-error-p r) (null r))
    (error (strcat "khong tao duoc doi tuong ISO (" (cdr (assoc 0 ed)) ", layer '" (cond ((cdr (assoc 8 ed))) (T "?")) "') - kiem tra layer"))
    (progn (setq *spi:made* (cons r *spi:made*)) r))
)

;; lw: lineweight (1/100 mm), -1 = ByLayer
(defun spi:line (p1 p2 lay lw / a b)
  (setq a (spi:iso p1) b (spi:iso p2))
  (if (> (distance a b) 1e-9)
    (progn
      (spi:make (list '(0 . "LINE") (cons 8 lay) (cons 370 lw) (cons 10 a) (cons 11 b)))
      (setq *spi:nl* (1+ *spi:nl*))))
)

;;; ---------------- block A (dau phun ISO) ----------------
;; Dat Visibility state cho 1 INSERT block A; tra ve nil = dung, nguoc lai chuoi loi
(defun spi:setvis (en state / obj p r)
  (setq obj (vlax-ename->vla-object en)
        p   (kb:isovisprop obj))
  (cond
    ((null p) "block khong co thong so Visibility ghi duoc")
    (T
     (setq r (vl-catch-all-apply 'vla-put-value (list p (vlax-make-variant state vlax-vbString))))
     (if (vl-catch-all-error-p r)
       (strcat "khong dat duoc Visibility '" state "': " (vl-catch-all-error-message r))
       (progn
         (vl-catch-all-apply 'vla-update (list obj))
         (if (= (strcase (cond ((kb:isoval (kb:isovisprop obj))) (T ""))) (strcase state))
           nil
           (strcat "da dat Visibility '" state "' nhung doc lai khong khop")))))
  )
)

;; Chen block A tai diem 3D p (truoc phep chieu), dir = "UP" | "DN", lay = layer dat block
;; Ty le block A = ty le cua block dau phun NGUON tren mat bang (*spi:hs*, dat trong spi:drawhead); khong doc duoc -> 1.0
(setq *spi:hs* nil *spi:hsc* 0.0)   ; *spi:hsc* = ty le scale dau phun ISO nhap tay (0 = theo block dau phun nguon)
(defun spi:headA (p dir lay / en r sc)
  (setq sc (cond ((and *spi:hsc* (> *spi:hsc* 1e-9)) *spi:hsc*) (*spi:hs* *spi:hs*) (T 1.0)))
  (setq en (spi:make (list '(0 . "INSERT") (cons 8 lay) (cons 2 *spi:blk*)
                           (cons 10 (spi:iso p))
                           (cons 41 sc) (cons 42 sc) (cons 43 sc)
                           (cons 50 0.0))))
  (if (setq r (spi:setvis en (if (= dir "UP") (car (spi:visof)) (cadr (spi:visof)))))
    (error (strcat "block A '" *spi:blk*  "': " r)))
  (if (= dir "UP") (setq *spi:nup* (1+ *spi:nup*)) (setq *spi:ndn* (1+ *spi:ndn*)))
  en
)

;; Chuan bi dung chung: don vi, block A (doc Visibility tu block), layer chu. T neu san sang
;; [MOI] Block A co the co 4 state (2D / 3D x HUONG LEN / XUONG): doc ca 2 cap, chon cap theo kieu ve luc chen (spi:visof).
(setq *spi:vis2* nil *spi:vis3* nil)
(defun spi:prep ( / bn r al u2 u3 tg)
  (spi:unit)
  (setq bn (rb:regr "IsoBlkA")
        r  (kb:isoblkvis bn)
        al (caddr r)
        tg (and al (kb:isohastag al))
        u2 (if al (kb:isoupdnm al "2D"))
        u3 (if al (kb:isoupdnm al "3D")))
  (cond
    ((or (null bn) (/= (car r) "OK"))
     (princ "\nKhong doc duoc Visibility cua block A - kiem tra block A la dynamic block co Visibility (PCKHAIBAO muc 6, PCKTRA).")
     nil)
    ((and (or (null (car u2)) (null (cadr u2)) (= (car u2) (cadr u2)))
          (or (null (car u3)) (null (cadr u3)) (= (car u3) (cadr u3))))
     (princ (strcat "\nKhong nhan ra state HUONG LEN / HUONG XUONG cua block A '" bn "' (block co: " (kb:isojoin al) ")."))
     nil)
    (T
     (setq *spi:blk* bn *spi:nolink* 0
           *spi:vis2* (if (and (car u2) (cadr u2) (/= (car u2) (cadr u2))) u2)
           *spi:vis3* (if (and (car u3) (cadr u3) (/= (car u3) (cadr u3))) u3)
           *spi:stup* (car (cond (*spi:vis2*) (*spi:vis3*)))
           *spi:stdn* (cadr (cond (*spi:vis2*) (*spi:vis3*))))
     (princ (strcat "\nBlock dau phun ISO: " bn
                    (if tg
                      (strcat "  [2D: " (if *spi:vis2* (strcat "LEN = '" (car *spi:vis2*) "', XUONG = '" (cadr *spi:vis2*) "'") "THIEU")
                              " | 3D: " (if *spi:vis3* (strcat "LEN = '" (car *spi:vis3*) "', XUONG = '" (cadr *spi:vis3*) "'") "THIEU") "]")
                      (strcat "  (LEN = '" *spi:stup* "', XUONG = '" *spi:stdn* "')"))
                    "; ty le theo tung dau phun tren mat bang."))
     T))
)

;; [MOI] Cap state (up dn) theo kieu ve hien tai *spi:mode*; nil neu block A thieu state cho kieu ve nay
(defun spi:visof ()
  (if (= *spi:mode* "3D") *spi:vis3* *spi:vis2*)
)

;;;=====================================================================
;;; LENH SPISO - CHUYEN MAT BANG SANG ISO
;;;=====================================================================
(defun spi:skip (lbl / c)
  (if (setq c (assoc lbl *spi:skip*))
    (setq *spi:skip* (subst (cons lbl (1+ (cdr c))) c *spi:skip*))
    (setq *spi:skip* (append *spi:skip* (list (cons lbl 1)))))
)

;; Huong dau phun nguon: nil = KHONG phai block dau phun nguon da khai bao; "UP" | "DN"; "?" = la dau phun nguon nhung khong phan biet duoc huong
(defun spi:headdir (en / nm nu nd obj v su sd)
  (setq nm (strcase (rb:blkname en))
        nu (rb:regr "BlkUp") nd (rb:regr "BlkDn")
        nu (if nu (strcase nu)) nd (if nd (strcase nd)))
  (cond
    ((and nu nd (= nu nd))                    ; cung 1 block cho ca 2 huong -> phan biet bang Visibility nguon
     (if (= nm nu)
       (progn
         (setq obj (vlax-ename->vla-object en)
               v   (kb:isoval (kb:isovisprop obj))
               su  (rb:regr "IsoSrcUp") sd (rb:regr "IsoSrcDn"))
         (cond ((and v su (= (strcase v) (strcase su))) "UP")
               ((and v sd (= (strcase v) (strcase sd))) "DN")
               (T "?")))))
    ((and nu (= nm nu)) "UP")
    ((and nd (= nm nd)) "DN")
    (T nil))
)

;; Doan ong tu LWPOLYLINE: cung (bulge) duoc xap xi bang doan thang (rb:wpts), dong kin thi noi them doan cuoi
(defun spi:lwseg (en ed lay / pts hb x)
  (foreach x ed (if (and (= (car x) 42) (> (abs (cdr x)) 1e-6)) (setq hb T)))
  (setq pts (rb:wpts en))
  (if (or (null pts) (< (length pts) 2))
    (spi:skip (strcat "LWPOLYLINE tren layer '" lay "' (khong doc duoc dinh)"))
    (progn
      (if (and (assoc 70 ed) (= 1 (logand 1 (cdr (assoc 70 ed)))))
        (setq pts (append pts (list (car pts)))))
      (if hb (setq *spi:nbulge* (1+ *spi:nbulge*)))
      (while (cdr pts)
        (setq *spi:segs* (cons (list (car pts) (cadr pts) lay) *spi:segs*)
              pts (cdr pts)))))
)

;; ---------------- [MOI] block LONG NHAU (vd NHANH_MAU_n cua lenh ve nhanh: ong + dau phun) ----------------
;; Block (khong phai dau phun nguon) ma dinh nghia CO CHUA dau phun nguon (truc tiep / long nhieu cap) -> explode TAM
;; (vla-explode tao ban sao, block goc giu nguyen), doc ong + dau phun ben trong, xoa ban tam khi xong / loi.
(setq *spi:tmp* nil *spi:hhc* nil *spi:nexp* 0 *spi:src* nil *spi:srcof* nil *spi:grp* nil)

;; ten block dau phun nguon (chu hoa) da khai bao
(defun spi:srcnames ( / l)
  (foreach k '("BlkUp" "BlkDn") (if (rb:regr k) (setq l (cons (strcase (rb:regr k)) l))))
  l
)

;; T neu dinh nghia block bn chua dau phun nguon (de quy, co nho ket qua; dk = do sau)
(defun spi:blkhashead (bn dk / key c d e ed nm r src)
  (setq key (strcase bn))
  (cond
    ((setq c (assoc key *spi:hhc*)) (cdr c))
    ((> dk 8) nil)
    (T
     (setq src (spi:srcnames) r nil)
     (if (setq d (tblobjname "BLOCK" bn))
       (progn
         (setq e (entnext d))
         (while (and e (not r))
           (setq ed (entget e))
           (if (= (cdr (assoc 0 ed)) "INSERT")
             (progn
               (setq nm (rb:blkname e))
               (if (or (member (strcase nm) src) (spi:blkhashead nm (1+ dk))) (setq r T))))
           (setq e (entnext e)))))
     (setq *spi:hhc* (cons (cons key r) *spi:hhc*))
     r))
)

;; explode TAM 1 INSERT -> danh sach ename moi (da ghi vao *spi:tmp*), nil neu khong explode duoc
(defun spi:xplode (en / r l)
  (setq r (vl-catch-all-apply 'vla-explode (list (vlax-ename->vla-object en))))
  (if (not (vl-catch-all-error-p r))
    (progn
      (foreach o (vlax-safearray->list (vlax-variant-value r))
        (setq l (cons (vlax-vla-object->ename o) l)))
      (setq *spi:tmp* (append l *spi:tmp*))
      (reverse l)))
)

;; xoa cac doi tuong tam do explode
(defun spi:tmpclean ()
  (foreach e *spi:tmp* (vl-catch-all-apply 'entdel (list e)))
  (setq *spi:tmp* nil)
)

;; Phan loai 1 doi tuong (dk = do sau long block)
(defun spi:class1 (en dk / ed typ lay hd sub nm n0s n0h)
  (setq ed  (entget en)
        typ (cdr (assoc 0 ed))
        lay (cdr (assoc 8 ed))
        n0s (length *spi:segs*) n0h (length *spi:heads*))
  (spi:class1a en dk ed typ lay)
  ;; [MOI] gan nguon nhanh (block NHANH_MAU_n cap tren cung) cho ong / dau phun vua them
  (if (and *spi:src* (> dk 0))
    (progn
      (spi:tagnew *spi:segs* (- (length *spi:segs*) n0s))
      (spi:tagnew *spi:heads* (- (length *spi:heads*) n0h))))
)

;; gan *spi:src* cho k phan tu dau cua lst (phan tu moi them)
(defun spi:tagnew (lst k)
  (while (and lst (> k 0))
    (setq *spi:srcof* (cons (cons (car lst) *spi:src*) *spi:srcof*)
          lst (cdr lst) k (1- k)))
)

;; nguon nhanh cua 1 phan tu (seg / head) - so sanh eq
(defun spi:srcget (x / l r)
  (setq l *spi:srcof*)
  (while (and l (null r))
    (if (or (eq (caar l) x)
            ;; dau phun duoc tao lai sau khi chon huong (spi:resolve): so theo ename
            (and (listp x) (= (type (car x)) 'ENAME) (listp (caar l)) (eq (car (caar l)) (car x))))
      (setq r (cdar l)))
    (setq l (cdr l)))
  r
)

(defun spi:class1a (en dk ed typ lay / hd sub nm)
  (cond
    ((= typ "INSERT")
     (setq hd (spi:headdir en) nm (rb:blkname en))
     (cond
       (hd (setq *spi:heads* (cons (list en hd lay) *spi:heads*)))
       ((and (< dk 8) (spi:blkhashead nm 0))
        (if (setq sub (spi:xplode en))
          (progn
            (if (= dk 0)
              (setq *spi:nexp* (1+ *spi:nexp*)
                    ;; nguon nhanh: (ten-block diem-chen-WCS ename layer)
                    *spi:src* (list nm (trans (cdr (assoc 10 ed)) en 0) en lay)))
            (foreach s sub (spi:class1 s (1+ dk)))
            (if (= dk 0) (setq *spi:src* nil)))
          (spi:skip (strcat "block '" nm "' (chua dau phun nhung KHONG explode duoc - ti le X/Y/Z khong deu?)"))))
       ((> dk 0) nil)   ; doi tuong khac ben trong block long: bo qua im lang
       (T (spi:skip (strcat "block '" nm "' (khong phai block dau phun nguon BlkUp / BlkDn da khai bao)")))))
    ((= typ "LINE")
     (setq *spi:segs* (cons (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)) lay) *spi:segs*)))
    ((= typ "LWPOLYLINE")
     (spi:lwseg en ed lay))
    ((> dk 0) nil)
    (T
     (spi:skip (strcat typ " tren layer ong '" lay "' (loai doi tuong CHUA ho tro - chi LINE / LWPOLYLINE)"))))
)

;; Phan loai tap chon: ong (LINE / LWPOLYLINE trong tap quet chon, layer lay theo chinh doi tuong) / dau phun nguon (block BlkUp, BlkDn)
;; / [MOI] block long chua dau phun (vd NHANH_MAU_n) -> doc ong + dau phun ben trong / bo qua (bao ro)
(defun spi:classify (ss / i)
  (spi:tmpclean)
  (setq *spi:segs* nil *spi:heads* nil *spi:skip* nil *spi:nbulge* 0 *spi:hhc* nil *spi:nexp* 0 i 0
        *spi:src* nil *spi:srcof* nil *spi:grp* nil)
  (repeat (sslength ss)
    (spi:class1 (ssname ss i) 0)
    (setq i (1+ i)))
  (setq *spi:segs* (reverse *spi:segs*) *spi:heads* (reverse *spi:heads*))
  (if (> *spi:nexp* 0)
    (princ (strcat "\nDoc ong + dau phun ben trong " (itoa *spi:nexp*) " block nhanh (vd NHANH_MAU_n); block goc giu nguyen.")))
  T
)

(defun spi:report ( / nu nd na h s)
  (setq nu 0 nd 0 na 0)
  (foreach h *spi:heads*
    (cond ((= (cadr h) "UP") (setq nu (1+ nu)))
          ((= (cadr h) "DN") (setq nd (1+ nd)))
          (T (setq na (1+ na)))))
  (princ (strcat "\nNhan dien: " (itoa (length *spi:segs*)) " doan ong (layer theo doi tuong quet chon), "
                 (itoa (length *spi:heads*)) " dau phun nguon (" (itoa nu) " huong len, " (itoa nd) " huong xuong, "
                 (itoa na) " chua xac dinh huong)."))
  (foreach s *spi:skip*
    (princ (strcat "\n  BO QUA " (itoa (cdr s)) " x " (car s))))
  (if (> *spi:nbulge* 0)
    (princ (strcat "\n  LUU Y: " (itoa *spi:nbulge*) " LWPOLYLINE co cung (bulge) - cung duoc xap xi bang cac doan thang (<= 10 do), KHONG phai cung / elip chinh xac.")))
)

;; Dau phun chua xac dinh huong -> hoi nguoi dung (Len / Xuong / Bo qua), co the ap dung cho tat ca; khong tu doan
(defun spi:resolve ( / out h dir ed k pol)
  (setq out nil pol nil)
  (foreach h *spi:heads*
    (if (= (cadr h) "?")
      (progn
        (setq dir pol)
        (if (null dir)
          (progn
            (setq ed (entget (car h)))
            (redraw (car h) 3)
            (princ (strcat "\nDau phun block '" (rb:blkname (car h)) "' tai " (spi:ptstr (cdr (assoc 10 ed)))
                           ", layer '" (caddr h) "': KHONG phan biet duoc huong (khong tu doan)."))
            (initget "Len Xuong Bo")
            (setq k (getkword "\nChon huong cho dau phun nay [Len/Xuong/Bo qua] <Bo>: "))
            (redraw (car h) 4)
            (setq dir (cond ((= k "Len") "UP") ((= k "Xuong") "DN") (T "SKIP")))
            (initget "Co Khong")
            (if (= (getkword "\nAp dung lua chon nay cho TAT CA dau phun con lai khong xac dinh huong? [Co/Khong] <Khong>: ") "Co")
              (setq pol dir))))
        (if (= dir "SKIP")
          (spi:skip "dau phun nguon khong xac dinh duoc huong (da bo qua theo lua chon)")
          (setq out (cons (list (car h) dir (caddr h)) out))))
      (setq out (cons h out))))
  (setq *spi:heads* (reverse out))
  T
)

;; Layer VE PHANG (khong ap doc mai, khong coi la ong khi noi dau phun): layer TUONG BAO ("Wall")
;; va layer DINH MAI ("Apex") da khai bao trong PCKHAIBAO. Tra ve danh sach ten layer (chu hoa)
(defun spi:flatlays ( / l out)
  (foreach k '("Wall" "Apex")
    (if (setq l (rb:regr k)) (setq out (cons (strcase l) out))))
  out
)
(defun spi:isflat (lay) (and lay (member (strcase lay) *spi:flat*)))

;; Layer ong nguon gan nhat (khoang cach tren mat bang <= *spi:tol*); nil neu khong co.
;; Bo qua doan tren layer ve phang (tuong / dinh mai) - khong phai ong
(defun spi:nearlay (x y / best bl dd s)
  (setq best 1e99 bl nil)
  (foreach s *spi:segs*
    (if (not (spi:isflat (caddr s)))
      (progn
        (setq dd (rb:dseg (list x y) (car s) (cadr s)))
        (if (< dd best) (setq best dd bl (caddr s))))))
  (if (<= best *spi:tol*) bl)
)

;; Ve 1 dau phun: ong xuong / len (layer ong nguon gan nhat) + block A dung huong. hz = cao do ong (don vi ban ve), du = chieu dai ong (>= 0)
(defun spi:drawhead (h hz du / en ed p ll pe dir lay c hi islast dd ex)
  (setq en (car h) dir (cadr h) lay (caddr h)
        ed (entget en)
        p  (trans (cdr (assoc 10 ed)) en 0)
        c  (if *spi:mains* (spi:headcomp p))
        hi (assoc en *spi:hinfo*)
        *spi:curj* (if c (cdr c))
        *spi:rm*   (if c (cdr (assoc (car c) *spi:stab*)))
        *spi:fz*   (if (and *spi:mains* (null c)) hz)
        islast (and hi (setq dd (assoc (cadr hi) *spi:maxd*)) (equal (caddr hi) (cdr dd) (spi:u 1.0)))
        ex   (if (and islast (spi:invent p)) *spi:extl* 0.0)
        *spi:hs* (if (and (assoc 41 ed) (> (abs (cdr (assoc 41 ed))) 1e-9)) (abs (cdr (assoc 41 ed))))
        p   (spi:zat p hz)
        ll  (spi:nearlay (car p) (cadr p))
        pe  (list (car p) (cadr p) (if (= dir "UP") (+ (caddr p) du ex) (- (caddr p) du ex))))
  (if (> ex 1e-9) (setq *spi:nvext* (1+ *spi:nvext*)))
  (if (> (+ du ex) 1e-9)
    (if ll
      (spi:line p pe ll -1)
      (setq *spi:nolink* (1+ *spi:nolink*))))
  (spi:headA pe dir lay)
  (setq *spi:hs* nil *spi:curj* nil *spi:fz* nil *spi:rm* nil)
)
(setq *spi:nvext* 0)

;;; ---------------- [MOI] BLOCK NHANH ISO: NHANH_MAU_n_2D / NHANH_MAU_n_3D ----------------
;; Moi INSERT NHANH_MAU_n tren mat bang (lenh ve nhanh) -> phan ISO cua nhanh do (ong nhanh, ong len / xuong, noi dai
;; noc gio, block A) duoc gom thanh 1 block. Cac nhanh co ISO GIONG HET nhau (sau tinh tien) dung chung 1 block;
;; khac nhau (vd dau cuoi trong noc gio, doc mai khac) -> block moi NHANH_MAU_n_2D-2, -3...
;; Ong chinh va ong / dau phun nam roi (khong thuoc block nhanh) giu nguyen doi tuong roi.
(setq *spi:m0* nil)

;; doi tuong ISO vua tao (tu *spi:m0* toi dau *spi:made*) -> nhom cua nguon nhanh cua x
(defun spi:grpadd (x / src new l g)
  (if (setq src (spi:srcget x))
    (progn
      (setq l *spi:made*)
      (while (and l (not (eq l *spi:m0*)))
        (setq new (cons (car l) new) l (cdr l)))
      (if new
        (if (setq g (assoc (caddr src) *spi:grp*))
          (setq *spi:grp* (subst (list (car g) (cadr g) (append (caddr g) new)) g *spi:grp*))
          (setq *spi:grp* (cons (list (caddr src) src new) *spi:grp*))))))
)

(defun spi:rnd (v) (rtos v 2 1))
(defun spi:rpt (p b) (strcat (spi:rnd (- (car p) (car b))) "," (spi:rnd (- (cadr p) (cadr b))) ","
                             (spi:rnd (- (if (caddr p) (caddr p) 0.0) (if (caddr b) (caddr b) 0.0)))))

;; chu ky hinh hoc 1 doi tuong: (chuoi-cau-truc . danh-sach-toa-do-tuong-doi-diem-goc-b)
;; [FIX v8] toa do so sanh CO DUNG SAI (spi:sigdiff) thay vi lam tron chuoi 0.1 mm: nhanh giong nhau chi lech vai phan mm
;; (do cao do theo khoang cach toi dinh mai) van dung chung 1 block
(defun spi:esig (e b / ed typ r x nums)
  (setq ed (entget e) typ (cdr (assoc 0 ed)) nums nil)
  (setq r (strcat typ "|" (cdr (assoc 8 ed))))
  (cond
    ((= typ "INSERT")
     (setq x (cdr (assoc 10 ed)))
     (setq r (strcat r "|" (rb:blkname e)
                     "|" (rtos (cdr (assoc 41 ed)) 2 4) "|" (rtos (cdr (assoc 50 ed)) 2 4)
                     "|" (cond ((kb:isoval (kb:isovisprop (vlax-ename->vla-object e)))) (T "")))
           nums (list (- (car x) (car b)) (- (cadr x) (cadr b))
                      (- (if (caddr x) (caddr x) 0.0) (if (caddr b) (caddr b) 0.0)))))
    (T
     (foreach x ed
       (cond ((member (car x) '(10 11))
              (setq nums (append nums (list (- (cadr x) (car b)) (- (caddr x) (cadr b))
                                            (- (if (cadddr x) (cadddr x) 0.0) (if (caddr b) (caddr b) 0.0))))))
             ((= (car x) 38)
              (setq nums (append nums (list (- (cdr x) (if (caddr b) (caddr b) 0.0))))))))))
  (cons r nums)
)

;; Do lech toa do LON NHAT giua 2 chu ky; 1e9 neu khac cau truc (so doi tuong, loai, layer, block, state)
(defun spi:sigdiff (a b / mx ok x y)
  (setq mx 0.0 ok T)
  (if (/= (length a) (length b))
    (setq ok nil)
    (while (and ok a)
      (setq x (car a) y (car b) a (cdr a) b (cdr b))
      (if (and (= (car x) (car y)) (= (length (cdr x)) (length (cdr y))))
        (mapcar '(lambda (u v) (if (> (abs (- u v)) mx) (setq mx (abs (- u v))))) (cdr x) (cdr y))
        (setq ok nil))))
  (if ok mx 1e9)
)

;; ten block con trong: base, base-2, base-3 ...
(defun spi:freename (bn / i nm)
  (setq nm bn i 1)
  (while (tblsearch "BLOCK" nm) (setq i (1+ i) nm (strcat bn "-" (itoa i))))
  nm
)

(defun spi:mkbranchblocks ( / defs g src ents bp sig d bn ss oos ocm nb nnew ins dmin df ndiff x n)
  (setq nb 0 nnew 0 defs nil ndiff nil)
  (foreach g (reverse *spi:grp*)
    (setq src (cadr g) ents (vl-remove-if-not 'entget (caddr g)))
    (if ents
      (progn
        (setq bp  (spi:iso (list (car (cadr src)) (cadr (cadr src)) 0.0))
              sig (mapcar '(lambda (e) (spi:esig e bp)) ents)
              d   nil)
        (setq dmin 1e9 d nil)
        (foreach x defs
          (if (= (car x) (car src))
            (progn
              (setq df (spi:sigdiff (cadr x) sig))
              (if (< df dmin) (setq dmin df))
              (if (and (null d) (<= df (spi:u 20.0))) (setq d x)))))
        ;; cung ten nhanh nhung hinh ISO lech > 20 mm so voi moi block da co -> phai tach block moi
        (if (and (null d) (< dmin 1e8)) (setq ndiff (cons (cons (car src) (/ dmin *spi:f*)) ndiff)))
        (if d
          ;; nhanh giong het nhanh da tao block -> xoa doi tuong roi, chen block cu
          (progn
            (foreach e ents (entdel e))
            (setq bn (caddr d)))
          ;; nhanh moi -> tao block tu chinh cac doi tuong ISO
          (progn
            (setq bn (spi:freename (strcat (car src) "_" *spi:mode*))
                  ss (ssadd))
            (foreach e ents (ssadd e ss))
            (setq oos (getvar "OSMODE") ocm (getvar "CMDECHO"))
            (setvar "OSMODE" 0) (setvar "CMDECHO" 0)
            (command "_.-block" bn "_non" (trans bp 0 1) ss "")
            (if (> (getvar "CMDACTIVE") 0) (command))
            (setvar "OSMODE" oos) (setvar "CMDECHO" ocm)
            (if (tblsearch "BLOCK" bn)
              (setq defs (cons (list (car src) sig bn) defs) nnew (1+ nnew))
              (setq bn nil))))
        (if bn
          (progn
            (setq ins (spi:make (list '(0 . "INSERT") (cons 8 (cadddr src)) (cons 2 bn) (cons 10 bp))))
            (setq nb (1+ nb)))))))
  ;; bo cac ename da vao block / da xoa khoi danh sach tao moi (entdel lan nua se KHOI PHUC chung)
  (setq *spi:made* (vl-remove-if-not 'entget *spi:made*) *spi:grp* nil)
  (if (> nb 0)
    (progn
      (princ (strcat "\nGom " (itoa nb) " nhanh ISO thanh block (" (itoa nnew) " block moi dang NHANH_MAU_n_" *spi:mode* ")."))
      (if ndiff
        (progn
          (princ (strcat "\n  " (itoa (length ndiff)) " nhanh phai tach block rieng vi hinh ISO lech > 20 mm so voi block cung ten (do lech nho nhat, mm; toi da 8 muc):"))
          (setq n 0)
          (foreach x (reverse ndiff)
            (if (< n 8) (princ (strcat " " (car x) "=" (rtos (cdr x) 2 0))))
            (setq n (1+ n)))))))
  nb
)

(defun c:SPISO ( / *error* ss i seg h hm dm hz du ref ins n nf nmain nlast nvin vdef vl hi)
  (defun *error* (msg) (spi:abort msg))
  (if (and *pc:kind* (/= *pc:kind* "XUONG"))
    (princ "\nSPISO chi dung cho NHA XUONG / KHO - hay chon loai Xuong (PCXUONG / PCLOAI).")
    (if (and (rb:need "SPISO - Chuyen mat bang sang ISO sprinkler"
                      '(
                        ("BlkUp|BlkDn" "BANY"   "Block DAU PHUN nguon (it nhat 1 loai: huong len / huong xuong)")
                        ("IsoBlkA"     "BDEF"   "Block DAU PHUN ISO (A)")
                        ("IsoVis"      "ISOVIS" "Visibility block A (state HUONG LEN / HUONG XUONG)")
                        ("IsoSrc"      "ISOSRC" "Visibility block dau phun NGUON")))
             (spi:ensureset)
             (spi:prep))
      (progn
        (prompt "\nQuet chon ONG (layer lay theo doi tuong quet chon) va DAU PHUN (block nguon da khai bao) tren mat bang:")
        (if (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,SPLINE,INSERT"))))
          (progn
            (spi:classify ss)
            (spi:report)
            (if (progn (spi:resolve) (and (null *spi:segs*) (null *spi:heads*)))
              (princ "\nKhong co doi tuong ong / dau phun hop le trong tap chon - khong ve gi.")
              (progn
                (spi:askmode)
                (if (null (spi:visof))
                  (error (strcat "block A '" *spi:blk* "' khong co du state " *spi:mode* " HUONG LEN / " *spi:mode* " HUONG XUONG cho kieu ve " *spi:mode* " - bo sung state vao block hoac doi kieu ve.")))
                (princ (strcat "\nKieu ve " *spi:mode* ": dau phun ISO dung state LEN = '" (car (spi:visof)) "', XUONG = '" (cadr (spi:visof)) "'."))
                (setq hm (spi:getr "IsoZ" "\nCao do ong cho doi tuong co Z = 0 (mm)" 3500.0)
                      dm (spi:getr "IsoD" "\nChieu dai ong toi dau phun (mm; huong len / xuong theo block nguon)" 300.0))
                (if (< dm 0.0)
                  (progn (princ "\nLuu y: huong da theo tung dau phun nguon - dung gia tri tuyet doi cua chieu dai ong.")
                         (setq dm (abs dm))))
                (setq *spi:hsc* (abs (spi:rnum "IsoHeadScale" 0.0)))   ; ty le scale dau phun ISO tu bang SPISOSET (0 = theo block nguon)
                (spi:loadslope)
                (setq ref (if (or (<= *spi:k* 1e-9) (spi:hasmain) (spi:pickridge)) (spi:blpoint)))
                (setq ins (if ref (getpoint "\nDiem dat hinh iso: ")))
                (if (and ref ins)
                  (progn
                    (setq ins (trans ins 1 0)
                          hz (spi:u hm) du (spi:u dm)
                          *spi:tol* (spi:u 150.0)
                          *spi:flat* (spi:flatlays))
                    (spi:begin)
                    (setq *spi:zmin* nil *spi:zmax* nil)
                    (setq *spi:base* '(0.0 0.0 0.0))
                    (setq *spi:base* (mapcar '- (spi:p3 ins)
                                             (spi:iso (list (car ref) (cadr ref) 0.0))))
                    ;; ---- ong: giu dung layer nguon; layer tuong / dinh mai ve PHANG tai cao do khai bao ----
                    (setq nf 0)
                    ;; [FIX v4] ong chinh NGANG tai IsoZ; ong nhanh doc LEN theo chieu dai nhanh tu cho noi ong chinh
                    (setq *spi:mainl* (mapcar 'strcase (kb:mainlist)) *spi:mains* nil *spi:fz* nil *spi:curj* nil
                          *spi:bcomp* nil *spi:jtab* nil *spi:hinfo* nil *spi:maxd* nil *spi:vents* nil
                          *spi:extl* 0.0 *spi:nvext* 0 nmain 0 nlast 0 nvin 0)
                    (if (> *spi:k* 1e-9)
                      (foreach seg *spi:segs*
                        (if (and (spi:ismain (caddr seg)) (not (spi:isflat (caddr seg))))
                          (setq *spi:mains* (cons (list (car seg) (cadr seg)) *spi:mains*)
                                nmain (1+ nmain)))))
                    (if *spi:mains*
                      (progn
                        (spi:loadrdg2)
                        (spi:splitmain)
                        (spi:buildcomp)
                        (spi:buildmode)
                        (spi:headinfo)
                        (spi:loadvents)
                        ;; dau cuoi (xa cho noi nhat) nam trong noc gio -> hoi chieu dai ong noi dai
                        (foreach hi *spi:hinfo*
                          (if (equal (caddr hi) (cdr (assoc (cadr hi) *spi:maxd*)) (spi:u 1.0))
                            (progn (setq nlast (1+ nlast))
                                   (if (spi:invent (trans (cdr (assoc 10 (entget (car hi)))) (car hi) 0))
                                     (setq nvin (1+ nvin))))))
                        (if (> nvin 0)
                          (progn
                            ;; [MOI] lay chieu dai ong noi dai tu bang chon (registry IsoVentL), KHONG hoi lai
                            (setq vl (if (rb:regr "IsoVentL") (atof (rb:regr "IsoVentL")) 1000.0))
                            (princ (strcat "\nCo " (itoa nvin) " dau CUOI nhanh nam trong NOC GIO - ong NOI DAI them = " (rtos vl 2 0) " mm (theo bang chon)."))
                            (setq *spi:extl* (spi:u (abs vl)))))))
                    (foreach seg *spi:segs*
                     (setq *spi:m0* *spi:made*)
                     (cond
                        ((spi:isflat (caddr seg))
                         (setq nf (1+ nf))
                         (spi:line (spi:fixz (car seg) hz) (spi:fixz (cadr seg) hz) (caddr seg) -1))
                        ((and *spi:mains* (spi:ismain (caddr seg)))
                         (setq *spi:fz* hz)
                         (spi:line (spi:zat (car seg) hz) (spi:zat (cadr seg) hz) (caddr seg) -1)
                         (setq *spi:fz* nil))
                        (T (setq *spi:curj* (if *spi:mains* (cdr (assoc (cdr (assoc seg *spi:bcomp*)) *spi:jtab*)))
                                 *spi:rm*   (if *spi:mains* (cdr (assoc (cdr (assoc seg *spi:bcomp*)) *spi:stab*))))
                           (if (and *spi:mains* (null *spi:curj*)) (setq *spi:fz* hz))
                           (spi:sline (car seg) (cadr seg) hz (caddr seg) -1)
                           (setq *spi:curj* nil *spi:fz* nil *spi:rm* nil)))
                     (spi:grpadd seg))
                    ;; ---- dau phun: ong xuong / len + block A ----
                    (foreach h *spi:heads*
                      (setq *spi:m0* *spi:made*)
                      (spi:drawhead h hz du)
                      (spi:grpadd h))
                    ;; [MOI] gom ISO cua moi nhanh nguon NHANH_MAU_n thanh block NHANH_MAU_n_2D / _3D
                    (spi:mkbranchblocks)
                    (setq n (length *spi:made*))
                    (spi:finish)
                    (princ (strcat "\nDa chuyen sang ISO: " (itoa (length *spi:segs*)) " doan ong, "
                                   (itoa (+ *spi:nup* *spi:ndn*)) " dau phun = block A (" (itoa *spi:nup*) " huong len, "
                                   (itoa *spi:ndn*) " huong xuong); " (itoa n) " doi tuong ISO. Don vi ban ve: " *rb:un* "."))
                    (if (> *spi:k* 1e-9)
                      (progn
                        (princ (strcat "\n  Doc ong nhanh: " (spi:slpstr) " - " (if (> nmain 0) (strcat "ONG CHINH (" (itoa nmain) " doan) NGANG tai IsoZ; ong nhanh (" (itoa (length *spi:jtab*)) " cum) doc LEN theo chieu dai tu cho noi ong chinh; " (itoa nlast) " dau cuoi nhanh, " (itoa *spi:nvext*) " dau trong noc gio noi dai (" (itoa (length *spi:vents*)) " vung noc gio)") "KHONG co ong chinh (layer 'Main') trong vung quet -> ve theo dinh mai (IsoZ = cao do tai dinh); hay quet chon ca ong chinh") " (doi tuong co Z khac 0 giu nguyen Z)."))
                        (if *spi:zmin*
                          (princ (strcat "\n  Cao do ong theo doc (mm): cao nhat " (rtos (/ *spi:zmax* *spi:f*) 2 0)
                                         ", thap nhat " (rtos (/ *spi:zmin* *spi:f*) 2 0)
                                         ", chenh " (rtos (/ (- *spi:zmax* *spi:zmin*) *spi:f*) 2 0) "."))
                          (princ "\n  CANH BAO: khong co doi tuong nao Z = 0 - doc mai KHONG duoc ap dung (cac doi tuong deu co cao do rieng)."))
                        (princ (if (> nf 0)
                                 (strcat "\n  Ve PHANG (khong ap doc) " (itoa nf) " doan tren layer tuong / dinh mai tai cao do khai bao "
                                         (rtos hm 2 0) " mm - lam moc de thay ong doc.")
                                 "\n  Khong co doan nao tren layer TUONG BAO / DINH MAI trong vung quet - duong vien nha (neu co) van ap doc nhu ong; khai bao layer TUONG BAO trong PCKHAIBAO de ve phang."))))
                    (if (> *spi:nolink* 0)
                      (princ (strcat "\n  LUU Y: " (itoa *spi:nolink*) " dau phun KHONG co ong nguon trong ban kinh " (rtos *spi:tol* 2 1) " " *rb:un*
                                     " - khong ve ong xuong / len cho cac dau phun nay (khong tu gan layer), van chen block A.")))
                    (if (= *spi:mode* "3D")
                      (princ " Dung -VIEW > SEISO de xem 3D.")))
                  (princ "\nChua chon diem - khong ve gi.")))))
          (princ "\nKhong chon doi tuong nao.")))))
  (spi:tmpclean)   ; [MOI] xoa ban explode tam cua block nhanh
  (princ)
)

(rb:modreg "SPISO")

;;;@@@ END MODULE SPISO @@@

;;; ===== KET THUC PC_Xuong.lsp =====
(if (boundp 'pc:nestclean) (vl-catch-all-apply 'pc:nestclean nil)) ;; don ban sao tam (PC_NEST) con sot tu phien truoc
;; chup bo ham cua loai nay (ten ham = moi ham dinh nghia trong file nay)
;;;@@@ BEGIN MODULE PCTK @@@
(setq *pc:loading* "PCTK")
;;; PCTK - Thong ke khoi luong da ve (lenh PCTHONGKE, tien to tk:). Dung chung cho moi loai cong trinh.
;;;   Block: dem theo ten (+ visibility). Ong / day: cong chieu dai tren mat bang theo layer.
;;;   Layer ong / day = ten co "DN<so>" + layer day da khai bao + layer bam chon them (registry TKLay).

(defun tk:regr (k) (vl-registry-read "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k))
(defun tk:regw (k v) (vl-registry-write "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k v))

(defun tk:split (s / p out)
  (if s
    (progn
      (while (setq p (vl-string-search "|" s))
        (setq out (cons (substr s 1 p) out) s (substr s (+ p 2))))
      (vl-remove "" (reverse (cons s out))))))

(defun tk:visible (lay / r)
  (and (setq r (tblsearch "LAYER" lay))
       (>= (cdr (assoc 62 r)) 0)
       (= 0 (logand 1 (cdr (assoc 70 r))))))

(defun tk:bname (obj / r)
  (setq r (vl-catch-all-apply 'vla-get-EffectiveName (list obj)))
  (if (vl-catch-all-error-p r) (vla-get-Name obj) r))

(defun tk:vis (obj / r p out)
  (setq out "")
  (setq r (vl-catch-all-apply 'vlax-invoke (list obj 'GetDynamicBlockProperties)))
  (if (not (vl-catch-all-error-p r))
    (foreach p r
      (if (wcmatch (strcase (vla-get-PropertyName p)) "*VISIB*")
        (setq out (vl-princ-to-string (vlax-get p 'Value))))))
  out)

(defun tk:add (key val lst / a)
  (if (setq a (assoc key lst))
    (subst (cons key (+ (cdr a) val)) a lst)
    (cons (cons key val) lst)))

(defun tk:picklayers (lays / r lay)
  (while (setq r (entsel "\nBam 1 doi tuong de THEM layer ong / day can tinh <xong>: "))
    (setq lay (cdr (assoc 8 (entget (car r)))))
    (if (not (member lay lays))
      (progn (setq lays (cons lay lays)) (princ (strcat " -> them layer " lay)))))
  lays)

(defun tk:sort (lst)
  (vl-sort lst '(lambda (a b) (< (car a) (car b)))))

(defun tk:csv (s / q)
  (setq q (chr 34))
  (while (vl-string-search q s) (setq s (vl-string-subst "'" q s)))
  (strcat q s q))

(defun tk:num (v dec / s d)
  (setq s (rtos v 2 dec)
        d (vl-registry-read "HKEY_CURRENT_USER\\Control Panel\\International" "sDecimal"))
  (if (= d ",") (vl-string-subst "," "." s) s))

(defun c:PCTHONGKE ( / p1 p2 ss i en ed typ lay obj name blocks lens lays extra keys k fac pct len r fn f sep n)
  ;; layer day da khai bao trong bo PC + layer da bam chon lan truoc
  (foreach k '("WLay" "ExWire" "EmWire" "Main" "TKLay")
    (foreach lay (tk:split (tk:regr k))
      (if (and (tblsearch "LAYER" lay) (not (member lay lays))) (setq lays (cons lay lays)))))
  (setq extra (tk:picklayers lays))
  (if extra
    (tk:regw "TKLay" (apply 'strcat (mapcar '(lambda (x) (strcat x "|")) extra))))
  (setq lays extra
        fac (cond ((= (getvar "INSUNITS") 6) 1.0) ((= (getvar "INSUNITS") 5) 100.0) (T 1000.0)))
  (initget 4)
  (setq pct (cond ((getreal "\nHao hut ong / day (%) <0>: ")) (0.0)))
  (setq p1 (getpoint "\nQuet vung hang muc - goc thu nhat <toan bo model>: "))
  (if p1 (setq p2 (getcorner p1 "\nGoc doi dien: ")))
  (setq ss (if (and p1 p2)
             (ssget "_C" p1 p2)
             (ssget "_X" '((410 . "Model")))))
  (if (and p1 (not p2)) (setq ss nil))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq en (ssname ss i) i (1+ i)
              ed (entget en) typ (cdr (assoc 0 ed)) lay (cdr (assoc 8 ed)))
        (if (tk:visible lay)
          (cond
            ((= typ "INSERT")
             (setq obj (vlax-ename->vla-object en) name (tk:bname obj))
             (if (not (or (wcmatch name "`**") (= (strcase name) "VTCAT")
                          (assoc 1 (tblsearch "BLOCK" name))))   ; bo block an danh, ky hieu cat, xref
               (setq blocks (tk:add (strcat name "\t" (tk:vis obj)) 1 blocks))))
            ((and (member typ '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "SPLINE"))
                  (or (member lay lays) (wcmatch (strcase lay) "*DN#*,*DN #*")))
             (setq r (vl-catch-all-apply
                       '(lambda () (vlax-curve-getDistAtParam en (vlax-curve-getEndParam en)))))
             (if (not (vl-catch-all-error-p r))
               (setq lens (tk:add lay r lens))))))))) 
  (cond
    ((not (or blocks lens)) (princ "\n[PCTHONGKE] Khong co gi de thong ke."))
    ((setq fn (getfiled "Luu bang thong ke" (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_thongke.csv") "csv" 1))
     (if (null (setq f (open fn "w" "utf8-bom")))
       (princ "\n[PCTHONGKE] Khong ghi duoc file (dang mo trong Excel?).")
       (progn
         (setq sep (cond ((vl-registry-read "HKEY_CURRENT_USER\\Control Panel\\International" "sList")) (",")) n 0)
         (write-line (strcat "STT" sep "Vat tu" sep "Quy cach" sep "Don vi" sep "Khoi luong" sep "Gom hao hut") f)
         (foreach r (tk:sort lens)
           (setq n (1+ n) len (/ (cdr r) fac))
           (write-line (strcat (itoa n) sep (tk:csv (car r)) sep (tk:csv "") sep "m" sep (tk:num len 2) sep
                               (tk:num (* len (+ 1.0 (/ pct 100.0))) 2)) f))
         (foreach r (tk:sort blocks)
           (setq n (1+ n) k (vl-string-search "\t" (car r)))
           (write-line (strcat (itoa n) sep (tk:csv (substr (car r) 1 k)) sep (tk:csv (substr (car r) (+ k 2))) sep "cai" sep
                               (itoa (cdr r)) sep (itoa (cdr r))) f))
         (close f)
         (princ (strcat "\n[PCTHONGKE] Da ghi " (itoa n) " dong vao " fn))))))
  (princ))
(rb:modreg "TK")

;;;@@@ END MODULE PCTK @@@

(pc:snap "XUONG" '(
  pz:autop pz:mx pz:gname pz:cfg pz:pts2d pz:closedp pz:segx pz:edges pz:selfx pz:deep pz:samples
  pz:common pz:overlap pz:tag pz:load pz:others pz:collect0 pz:collect pz:raw pz:spec pz:ktra
  bm:band bm:bbox bm:blkname bm:calib bm:dblk bm:defaults bm:descwin bm:dlay bm:dot
  bm:dseg bm:entsel bm:even bm:ext bm:findblk bm:findprop bm:g bm:gaps bm:getcal bm:getv
  bm:inpoly bm:inspt bm:layerpolys bm:longdir bm:mid bm:num bm:pickblk
  bm:picklay bm:pickwin bm:place bm:polypts bm:propnames bm:propnum bm:props bm:ptsxy bm:ray
  bm:refresh bm:regr bm:regw bm:run bm:s bm:segrays bm:setv bm:st bm:ubegin bm:uend
  bm:uniq bm:unit bm:warn bm:winfilter bm:xscale bm:xsect bm:zone c:PCBC c:PCCC c:PCDIM
  c:PCEX c:PCEXFLIP c:PCNESTCLEAN c:PCSPKSWAP c:RAIBEAM c:RAIBEAMTEST dm:apxsegs dm:best
  dm:bmentries dm:bmpick dm:bmscore dm:btn dm:btnpair dm:chain dm:chainbm dm:chofs dm:clus
  dm:cpt dm:cum dm:cutext dm:dstyle dm:exist dm:exo dm:insofs dm:key dm:layer dm:linedist
  dm:loadexist dm:on dm:one dm:orphans dm:rayall dm:run dm:sbegin dm:segfoot dm:send
  dm:sortkey dm:tag dm:tr dm:try dm:wallhit dm:wkey dm:zofs dm:zone dm:zonebm dr:alive
  dr:bbox dr:boxhit dr:cluster  dr:copyto dr:corner dr:defaults 
   dr:doorang dr:doorbox dr:edgeat  dr:loadblks dr:measure 
  dr:norm  dr:outcode dr:perdist dr:pickcorner dr:rdim dr:run  dr:supp dr:undup
  ex:adjacent ex:arrowat ex:bbox ex:beamcross ex:bestin ex:blkpts ex:cnt ex:covered
  ex:defaults ex:dgeom ex:doemg ex:doexit ex:dupl ex:edist ex:emgeom ex:fac ex:flipprop
  ex:flipto ex:half ex:inarea ex:insert ex:insertk ex:layer ex:m ex:mm
  ex:names ex:near ex:nearest ex:nearin ex:pcovered ex:planarrow ex:planemg
  ex:planexit ex:planroom ex:planroomexit ex:probe ex:crosspts ex:upright ex:propallowed ex:propval ex:remove1
  ex:rotdir ex:rotdoor ex:rotside ex:routeints ex:routes ex:run ex:run1 ex:setflip
  ex:sides ex:snap90 ex:tpl ex:val ex:vstr ex:wire ex:zidx ex:zoneof ex:zones
  hd:defaults  hd:ensure hd:g  hd:load    
   hd:run hd:s  hd:setpar hd:zonecalc np:autowin np:balance np:cgen
  np:closest np:clu np:cluon np:cluseg np:cluster np:cross np:crossrooms np:cum np:defaults
  np:descmain np:dn np:draw np:enat np:findlayer np:fp np:getlay np:isect
  np:layermains np:line np:line0 np:mainpts np:mainsok np:mkblock np:mklayer
  np:mldesc np:nn np:nthset np:pickhd np:pickmain np:pipes np:ptat np:roomdraw
  np:run np:segx np:sigeq np:sortkey np:splitgap np:sub np:subpts np:unit2 pc:bbox
  pc:blk pc:bt pc:clipseg pc:desc pc:filtpts pc:fitpath pc:gaplays pc:gapmm pc:gapon
  pc:gapprep pc:gapt pc:garea pc:gbd pc:gclip pc:gcross pc:gdedup pc:gmake pc:gpoly2d
  pc:gsplit pc:gstrip pc:hall pc:in pc:inspec pc:laymatch pc:lerp pc:mknodes pc:mkpoly
  pc:mkpoly1 pc:nestclean0 pc:nestclean pc:nestgc pc:nesttouch pc:blkidx pc:blkrel pc:nestmake pc:nestscan pc:nthset pc:ok pc:pickbnd
  pc:polyin pc:polyof pc:polysel pc:pubzone pc:report pc:route pc:rxend pc:segt pc:selins
  pc:setbnd pc:specs pc:touch pc:unit pc:vis pc:wallset pc:xroomlay pc:xrooms pc:xadjdrop pc:xfpoly pc:xfpt pcd:apx pcd:area
  pcd:beampts pcd:beamsegs pcd:blkraw pcd:delbmdims pcd:do
  pcd:effname pcd:getpos pcd:ins pcd:inwin pcd:laylist pcd:names
  pcd:nestpts pcd:pt pcd:restore pcd:runs
  pcd:zones pcex:go pcex:status qd:applyscale qd:beam  qd:defaults qd:door qd:fmt qd:g
  qd:guard qd:heat  qd:inwin   qd:restore qd:room qd:run qd:s 
  qd:smoke qd:step qd:wire rb:apexclip rb:apexdir rb:apexends rb:apexfix rb:apexlist
   rb:apexpick  rb:applysc rb:arcpts rb:bdist rb:beamcuts rb:beamfix
    rb:blkxs rb:bps rb:bps2 rb:ceil rb:centerfix rb:copyplace rb:covfix rb:covok
  rb:crossdedup  rb:dedupzones rb:defaults rb:desc-apex rb:desc-beam 
  rb:desc-lay rb:desc-ridge rb:desc-wall rb:desc-win rb:desc-win2 rb:det rb:det1 rb:detprune
  rb:dget  rb:dot rb:dsc rb:dseg rb:dset rb:effmax rb:estn rb:even rb:even0 rb:evenw
  rb:expbulge rb:ext rb:ext0 rb:extw rb:floor rb:frame rb:gaps rb:inpoly rb:jagfix
  rb:lay rb:lay2 rb:layerpolys rb:mergerects rb:near rb:nhonkeep rb:nth rb:num 
  rb:onbeam rb:parea rb:perprows rb:pickwin rb:polypts rb:ptsmid rb:ray rb:run 
  rb:segs rb:slabs rb:spkkey rb:spkname rb:spktype rb:sratio rb:title
  rb:ubegin rb:uend rb:uvpt rb:winfilter rb:wpts rb:zone rb:zone1 
  rb:zoneobl rbp:go rl:arc rl:arc2 rl:chain  rl:defaults rl:exec 
   rl:mod2pi   rl:valid rz:axflush rz:drop rz:dropthin rz:freecells
  rz:gapw rz:inwall rz:nudge rz:safe rz:wallfix spk:closure spk:kids spk:swap spk:swapdefs
  wr:2opt wr:add wr:ars wr:attdefs wr:autodet wr:bboxarea wr:blkins wr:btnroute wr:build
  wr:build2 wr:cleanpts wr:cut wr:defaults wr:deflay  wr:detnames wr:draw wr:drop
  wr:firstint wr:frame wr:group2loop wr:inbox  wr:inrooms wr:items wr:layer wr:linkok
  wr:maxzone wr:md wr:median  wr:mkloops wr:mkpl wr:mkplc wr:mkrow wr:mktext wr:nfrow
  wr:nnorder wr:noteatts wr:nthset  wr:onseg wr:oropt wr:ovl wr:part wr:path wr:path2
  wr:pbest wr:pbfromreg wr:pbmk wr:pbvtx wr:pcands wr:pcost wr:pickatt wr:pickhd wr:polyarea
  wr:polyf wr:pubcut wr:publoops wr:pubpath wr:pubstart wr:raypoly wr:rowpart wr:rows 
   wr:scalewall wr:seg wr:segiv wr:setatts wr:sub wr:take wr:techplan wr:try wr:uv
  wr:valid wr:wallarea wr:wallof wr:wireback wr:wireback1 wr:wt wr:xy wr:xyz wr:zlayer
  wr:zone2loop wr:zonepts wr:zones wr:zvalid
  xsec:seclay xsec:flay xsec:fon xsec:secwarned xsec:fac xsec:in2m xsec:tolg xsec:tolp xsec:try xsec:sub xsec:dt xsec:cr xsec:uv xsec:orient xsec:nestcount xsec:nest xsec:run0 xsec:layents xsec:enseg xsec:inwin xsec:collect xsec:dbgcnt xsec:colin xsec:groups xsec:gmid xsec:cuts xsec:inside xsec:wallcuts xsec:askridge xsec:twopt xsec:auto xsec:manual xsec:fin xsec:nodata xsec:geom xsec:mkline xsh:pladd xsh:pgeom xsh:ppair xsh:pwipe xsh:pipefin xsec:u2w xsec:draw xsec:laywarn xsec:place xsec:run xsec:defaults xsec:exec c:PCXSEC
  xsp:dnof xsp:visprop xsp:allowfor xsp:allowtxt xsp:vget xsp:setvis xsp:ins xsp:blkcheck xsp:bbox xsp:probe
  xsp:addskip xsp:classify xsp:allowkind xsp:setdn xsp:pipes xsp:insat xsp:insns xsp:mkroof xsp:draw xsp:place xsp:mainy xsp:roofy xsp:run0 xsp:report xsp:run xsp:exec c:PCXSECSPK
  xsm:label xsm:bname xsm:att xsm:segs xsm:one xsm:near xsm:scan xsm:next xsm:title xsm:diag1 xsm:check xsm:run
  xsh:ventasm xsp:roofy0 xsp:rfy xsp:rfset xsp:mkroofn xsp:vlen xsp:ventget xsp:runvent xsp:ventwidth xsp:ventfix
  xsp:rmget xsp:dwgtag xsp:wtxt xsp:cutget xsp:pickcut xsp:pickcut1 xsp:pickcut2 xsp:cutfroment xsp:askcut xsp:whytext xsp:rtrec xsp:rtdetect xsp:roofresolve xsp:askfail xsp:geomcut xsp:geomroof xsp:cutdiag xsp:apexext
  xsp:insn xsp:blkchk xsp:probeb xsh:distget xsh:distdu xsh:hangget xsh:hangdu xsh:refget xsh:norm xsh:lbl xsh:dir xsh:effname xsh:isxref xsh:isspkname xsh:spkin xsh:compose xsh:mkhead xsh:nestwalk xsh:headclean xsh:nestheads xsh:winheads xsh:seldesc xsh:rowrange xsh:typical xsh:headoff
  xsp:odof xsp:mm2du xsp:bdnof xsp:blayers xsp:lay25 xsp:drawasm xsh:brget xsh:brdu xsh:wh xsh:attach xsh:teeinfo xsh:fitcheck xsh:asm
  xsh:online xsh:chain xsh:pieces xsh:mkrun xsh:mirror xsh:endside xsh:nearmain xsh:ctname xsh:blkbox xsh:elbinfo
  xsh:objpts xsh:endface xsh:redpts xsh:redinfo xsp:insxy xsh:put xsh:cutiv xsh:groupruns xsh:redpos xsh:drawruns xsh:setnth xsh:isleft
  xsp:laycol xsp:effcol xsp:objx xsp:flipprop xsp:flipalt xsp:flipset xsp:state xsp:sidetxt xsp:flipinfo xsp:pickflip xsp:wantdir xsh:blkpts xsh:elbfaces xsh:elbins xsh:mainend xsh:circles xsh:maintop xsh:rnote xsh:riser
  xsh:rdraw xsh:elbget xsh:elbback xsh:teeget xsh:midpiece xsh:midone xsh:midriser xsh:teejoin
  xsh:scale c:PCXSPKSCALE xsh:size xsh:unitnote xsh:collect xsh:dropdir xsh:axis xsh:probe xsh:prep xsh:layout c:PCXSETSPK xsh:hangchk xsh:locbox xsh:boxovl xsh:hangbox xsh:hangtry xsh:hangrun
  xsec:glen xsec:autoridge xsd:u2 xsd:c xsd:blks xsd:ylow xsd:tag xsd:near xsd:roofd xsd:isr xsd:bbmin xsd:rooms xsd:uniqx xsd:chain xsd:run c:PCXSECDIM
  xsr:ceilon xsr:ceilh xsr:roomivs xsr:mk xsr:rmget xsr:tag xsr:inpoly xsr:roompolys xsr:prepspk xsr:teecy xsr:putasm xsr:mainblks xsr:risers xsr:spkdraw xsr:draw xsr:go xsr:run0 xsr:run xsr:exec c:PCXSECROOM

  ;; module SPISO (SPISO / SPISOSET)
  spi:unit spi:u spi:askunit spi:rnum spi:fmt spi:getr spi:askmode
  spi:loadset spi:ensureset c:SPISOSET
  spi:p3 spi:iso spi:fixz spi:slpang spi:loadslope spi:slpstr spi:rsd spi:rnear spi:rdist spi:zat spi:sline spi:sline0 spi:selbox spi:ridgelay spi:pickridge spi:ptstr spi:begin spi:finish spi:abort
  spi:make spi:line spi:setvis
  spi:headA spi:prep spi:skip spi:flatlays spi:isflat
  spi:blpoint spi:ismain spi:hasmain spi:cpt spi:d2 spi:buildcomp spi:headcomp spi:headinfo spi:loadvents spi:invent spi:sbr spi:headdir spi:lwseg spi:classify spi:tagnew spi:srcget spi:class1a spi:grpadd spi:rnd spi:rpt spi:esig spi:sigdiff spi:freename spi:mkbranchblocks spi:visof spi:srcnames spi:blkhashead spi:xplode spi:tmpclean spi:class1 spi:report spi:resolve spi:nearlay spi:drawhead spi:rdist2 spi:loadwalls spi:wdist spi:ridgemain spi:loadrdg2 spi:cut1 spi:splitmain spi:clpts spi:buildmode c:SPISO
  ))
(setq *pc:loading* nil)
(setq *pc:missing* nil)
(foreach m '("KHAIBAO" "CORE" "RAI" "CC" "BC" "EX" "DIM" "XSEC" "NEN" "SPISO" "TK") (if (not (member m *rb:mods*)) (setq *pc:missing* (cons m *pc:missing*))))
(if *pc:missing*
  (princ (strcat "\n[PC] CANH BAO: thieu module " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) *pc:missing*))))
  (princ (strcat "\n[PC] Da nap PC_Xuong.lsp (XUONG/KHO), " (itoa (length *rb:mods*)) " module. Lenh: PCKHAIBAO | PCCC | PCBC | PCEX | PCDIM | PCXSEC | PCXSECSPK | PCXSECDIM | PCXSECROOM | PCXSETSPK | SPISO | SPISOSET | PCTHONGKE | PCKTRA | PCTYLE | RAIBEAM | PCNESTCLEAN | PCLOAD | PCLOAI | PCXUONG | PCCONGCONG")))
;; nap file nay co the ghi de ten ham cua loai dang chay -> khoi phuc loai dang chay (chua co loai nao thi dung loai nay)
(if (null *pc:noauto*)
  (pc:use (cond (*pc:kind*) (T "XUONG"))))
(princ)
