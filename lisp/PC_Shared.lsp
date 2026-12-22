;;; ====================================================================
;;; PC_Shared.lsp - LOI + KHAI BAO DUNG CHUNG (tach tu PC_All.lsp, KHONG doi logic)
;;;   Gom: PCKHAIBAO (hop thoai khai bao layer / block) + PCKTRA + PCTYLE + PCDEBUG,
;;;        registry (rb:regr / rb:regw), kiem tra khai bao (rb:need / rb:chkall),
;;;        quan ly module (rb:modreg / rb:req), nap 3 file + chon loai (PCLOAD / PCLOAI / PCXUONG / PCCONGCONG).
;;;   Khai bao luu registry HKCU\Software\RAIBLOCK - DUNG CHUNG cho ca hai loai cong trinh.
;;;   [THU VIEN] Block khong khai bao (MCONGCHINH, MCDAUPHUN, MCTYTREO, TE_DN*, CO90_DN*, CT_DN*, block A ISO) tu nap
;;;         tu file PC_ThuVien.dwg (cung thu muc) khi ban ve chua co - lenh PCTHUVIEN / PCTVKTRA / PCTVNAP / PCTVXUAT.
;;;   [ISO] Nhom khai bao SPRINKLER ISO (khoa Iso*: IsoBlkA / IsoSrcUp / IsoSrcDn + bang SPISOSET)
;;;         dung cho lenh SPISO (module SPISO trong PC_Xuong.lsp, chi loai NHA XUONG / KHO).
;;;   NAP MOT LAN: nap PC_Shared.lsp se tu nap tiep PC_Xuong.lsp va PC_CongCong.lsp (cung thu muc).
;;;   Hai file loai co CUNG ten ham / ten lenh. Moi file loai nap xong tu "chup" bo ham cua minh;
;;;   chon loai (pc:use) chi hoan doi bo ham -> tuc thi, khong nap lai file.
;;;     PC_Xuong.lsp    = nha xuong + nha kho   (*pc:kind* = "XUONG",    *wr:pub* = "0")
;;;     PC_CongCong.lsp = nha cong cong         (*pc:kind* = "CONGCONG", *wr:pub* = "1")
;;;   Neu nap loi, go !*pc:loading* tren command line de biet module dang nap khi loi.
;;; ====================================================================
(vl-load-com)
(setq *pc:loading* nil)

;;;@@@ BEGIN MODULE PC_Shared @@@
(setq *pc:loading* "PC_Shared")

;;; ============================================================
;;; PC_Core.lsp - LOI DUNG CHUNG cua bo PC (PCKHAIBAO / PCCC / PCBC / PCEX / PCDIM)
;;;   Registry khai bao (HKCU\Software\RAIBLOCK - giu nguyen de khong mat khai bao cu), undo, hinh hoc,
;;;   ti le ban ve (scale block), bo tri luoi (rb:zone...), KIEM TRA KHAI BAO (rb:need), nap module (rb:req).
;;;   Phai nap DAU TIEN.
;;;   Phu thuoc: (khong)
;;; ============================================================

;; ---- MO TA CHI TIET CAC CHUC NANG (tu ban goc) ----
;;; ============================================================
;;; RAIBLOCK.lsp - Dau phun (rai block + noi ong) va Bao chay (dau bao khoi)
;;; Lenh duy nhat: RAIBLOCK
;;;   Hien bang chon muc ve (0. KHAI BAO layer/block 1 lan; cac muc ve chi doc khai bao):
;;;     A. HE THONG CHUA CHAY
;;;        1. Ket hop (rai dau phun + noi ong, tu dong)
;;;        2. Rai block dau phun theo khu vuc
;;;        3. Ve ong noi dau phun toi ong chinh
;;;     B. VE BAO CHAY
;;;        1. Ve dau bao chay khoi
;;;           - Mai phang : k/c giua cac dau < 10,2 m; toi tuong < 5,1 m;
;;;                         toi diem xa nhat cua tuong < 7,2 m
;;;           - Mai doc (> 1/8): k/c giua cac dau < 10,2 m; toi tuong < 10,2 m
;;;           - Mai doc co the chon layer DINH MAI: dau bao cach dinh mai 0,5-1,5 m,
;;;             tu chon khoang cach + ben (trai/phai/tu dong) de it dau bao nhat
;;;           - Nhon rong > 2,5 m: dat dau bao TRONG nhon; nhon hep: 2 dau o 2 ben
;;;             bien duoi nhon; dam chia khoang nhu dau phun (dam = tuong)
;;;        2. Ve dau bao chay TIA CHIEU (beam) - mai doc: moi tia = 1 dynamic block (Linear+Stretch),
;;;           dau phat gan tuong (hoac bien NHON), dau thu keo toi tuong doi dien;
;;;           k/c giua tia < 14,4 m, toi tuong < 7,2 m (tran <= 600 mm) hoac theo % chieu cao lap dat;
;;;           tia > 100 m: dau phat o 2 tuong, thu keo vao giua. (lenh phu: RAIBEAM, RAIBEAMTEST)
;;;        3. Ve dau bao chay NHIET (mai phang / mai doc; dam > 0,3 m: giam 30% khoang cach;
;;;           quy tac chi tiet o muc [B3] ben duoi; block dau bao nhiet khai bao o muc 0)
;;;        4. Ve chuong, den, nut an
;;;        (Block dau phun / dau bao / chuong-den-nut an / block bo sung / block ngoai cua /
;;;         block nut an noi day bao: deu KHAI BAO o muc 0, cac muc ve chi doc khai bao)
;;;           Layer CUA THOAT NAN + cac block chuong/den/nut an (da khai bao) -> moi cua dat 1 cum block
;;;           o goc cua (duoi-phai / duoi-trai / tren-phai / tren-trai / tu dong), xep luoi N cot;
;;;           bo sung chuong/den doc bien tuong khi k/c giua cac moc vuot muc toi da
;;;        5. Ve day noi dau bao chay: TU NHAN DIEN cac block dau bao (khoi + nhiet) da khai bao,
;;;           noi thanh cac VONG day (chu U theo hang), moi vong <= 40 dau bao va <= 2000 m2;
;;;           chia so vong it nhat, can bang; nut an noi vao day gan nhat
;;;   TI LE BAN VE: o dau bang chon (1:20, 1:50, 1:100, ... hoac go so bat ky; de trong = giu
;;;     nguyen). Block ve ra (dau phun, dau bao khoi/nhiet, chuong/den/nut an, beam) tu dong
;;;     scale = mau so ti le (block mau la block kich thuoc giay 1:1). Ti le duoc nho (registry
;;;     "DScale"); cum chuong/den/nut an va beam tinh kich thuoc theo block da scale.
;;;   Sau do moi vao hop thoai chi tiet cua tung chuc nang.
;;;
;;; [1] RAI BLOCK
;;;  - Nha xuong / cong cong: khoang cach toi da 4 m; nha kho: 3 m
;;;  - Khoang cach giua cac dau phun la BOI SO CUA 50 mm (<= toi da);
;;;    phan le dua ra cach tuong; cach tuong <= 1/2 khoang cach
;;;  - QUET CHON VUNG VE (tuy chon): chi xu ly polyline nam trong vung quet chon,
;;;    khong chon = ca ban ve. (tuong/nhon: tam trong vung; dam: giao vung)
;;;  - CHON POLYLINE CHUA VUNG VE (tuy chon, thay cho quet chon): bam nut "Quet / chon polyline
;;;    vung ve", go P roi chon polyline bao quanh khu vuc can ve. Chi xu ly khu vuc nam trong
;;;    polyline; moi thu VE va NOI DAY / NOI ONG khong duoc nam ngoai polyline (day di ra ngoai
;;;    duoc dan lai ben trong, ong bi cat phan ngoai, thiet bi ngoai polyline bi bo qua).
;;;    NGOAI LE: doan day keo dai them tai HOP KY THUAT. DIM (PCDIM) co the nam ngoai polyline.
;;;  - Chon LAYER TUONG: moi polyline tren layer do = 1 khu vuc; dau phun chi nam TRONG
;;;  - Chon LAYER NHON (tuy chon): moi polyline tren layer do la nhon cua vung chua no
;;;  - Chon LAYER DAM (tuy chon): dam (polyline dai/hep) cat ngang vung tuong thi
;;;    CHIA vung thanh cac khoang; moi khoang giua 2 dam duoc rai nhu 1 khu vuc
;;;    rieng (dam = tuong: khoang cach <= toi da, cach dam <= 1/2 khoang cach)
;;;  - Block mau + cac layer duoc NHO (registry HKCU\Software\RAIBLOCK), khong hoi lai
;;;
;;;  - VUNG CANH XIEN (tam giac, hinh thang vat...): cat tung hang voi da giac, rai
;;;    rieng tung doan (cach canh xien <= 1/2 khoang cach) + kiem tra phu va bo sung
;;;    dau phun o cho thu hep / goc nhon. (nhon/dam chi ap dung theo phuong hang)
;;;
;;; [3] KET HOP: chon block mau + polyline tuong (+ nhon) + cac ong chinh,
;;;     tu dong rai dau phun roi ve ong noi toi ong chinh gan nhat.
;;;     Co the chon NHIEU ong chinh; cac nhanh doc lap, khong noi voi nhau.
;;;
;;; [2] VE ONG NOI
;;;  - LOAI CONG TRINH (hop thoai PCCC): 1. Nha xuong, nha kho | 2. Nha cong cong (giong PCBC, dung chung bien *wr:pub*)
;;;    Nha cong cong: dau phun trong moi phong (layer TUONG PHONG) noi thanh 1 NHANH RIENG, nhanh vao di tu ong chinh
;;;    (vuong goc) qua giua CUA PHONG (layer CUA PHONG) toi cac cot dau phun; DN nhanh vao theo TONG so dau phun
;;;    trong phong. Dau phun trong khu vuc tuong bao ma khong nam tren nhanh vao phong thi noi rieng ve ong chinh.
;;;  - Tuy chon "Nhanh dau -> block -> rai cac nhanh con lai": ve nhanh dau
;;;    (hang co vi tri thap nhat theo phuong doc), tao BLOCK NHANH_MAU_n, roi
;;;    chen block tai cac hang giong het (cung vi tri dau phun + diem noi ong
;;;    chinh); block gom ca ong VA dau phun cua nhanh mau. Hang khac biet van duoc ve rieng nhu binh thuong.
;;;  - Chon cac block dau phun co san + ONG CHINH (LINE/POLYLINE)
;;;  - Dau phun thang hang gom thanh nhanh vuong goc ong chinh; DN chia cap
;;;    theo so dau phun NOI VOI tung doan (gom 2 dau doan) (TCVN 7336):
;;;      (ap suat den 0,5 MPa) <=2:DN25 <=3:DN32 <=5:DN40 <=10:DN50
;;;      <=20:DN65 <=36:DN80 <=75:DN100 <=140:DN125 >140:DN150
;;;  - Tuy chon "Noi tat ca dau phun thanh 1 cum roi moi ve ong chinh": noi moi dau phun
;;    da chon thanh 1 chuoi (theo cot song song ong chinh), roi chi 1 ong noi
;;    vuong goc toi ong chinh (chi dung trong chuc nang 2)
;;  - Layer DTP_ONG DNxx (neu chua co thi tu tao)
;;; ============================================================


;;; ============================================================
;;; PC_Core.lsp - LOI DUNG CHUNG cua RAIBLOCK
;;;   Registry khai bao (HKCU\Software\RAIBLOCK), undo, hinh hoc, bo tri luoi (rb:zone...),
;;;   ti le ban ve (scale block), dim tu dong, KIEM TRA KHAI BAO (rb:need), nap module (rb:req).
;;;   Phai nap DAU TIEN. Cac module khac deu dung file nay.
;;;   Phu thuoc: (khong)
;;; ============================================================

;; ============================================================
;; QUAN LY MODULE
;; ============================================================
(setq *rb:ver* "2.0")

(if (null *rb:mods*) (setq *rb:mods* nil))

(if (null *rb:dir*)  (setq *rb:dir* nil))
   ; thu muc chua cac file RB_*.lsp (do RB_Load.lsp dat)
(setq *rb:modfiles* '(("KHAIBAO" . "PC_Shared.lsp")))   ; module loai cong trinh: file PC_Xuong.lsp / PC_CongCong.lsp tu khai bao lai danh sach nay

(defun rb:modreg (m) (if (not (member m *rb:mods*)) (setq *rb:mods* (cons m *rb:mods*))))


;; Dam bao module m da nap; chua thi tu nap tu *rb:dir* (hoac support path). T neu co
(defun rb:req (m / f)
  (if (not (member m *rb:mods*))
    (progn
      (setq f (cdr (assoc m *rb:modfiles*)))
      (if f
        (vl-catch-all-apply 'load (list (if *rb:dir* (strcat *rb:dir* f) f))))))
  (if (member m *rb:mods*)
    T
    (progn (princ (strcat "\n[RAIBLOCK] Chua nap duoc module " m " (" (cdr (assoc m *rb:modfiles*)) "). Hay chay PCLOAD.")) nil))
)


;; ============================================================
;; KIEM TRA KHAI BAO  (cac lenh ve chi chay khi khai bao DUNG)
;; Moi muc: (khoa-registry loai nhan)
;;   loai "L"    : layer, phai co trong ban ve va co doi tuong
;;   loai "LM"   : nhieu layer cach nhau | (ong chinh): can it nhat 1 layer co trong ban ve va co doi tuong
;;   loai "B"    : 1 block, phai thay trong ban ve
;;   loai "BL"   : danh sach block (ten cach nhau |), moi block phai thay trong ban ve
;;   loai "BANY" : khoa dang "K1|K2": it nhat 1 khoa khai bao va block thay trong ban ve
;; ============================================================
(defun rb:cntlay (lay / ss)
  (if (setq ss (ssget "X" (list (cons 8 (kb:lesc lay)) (cons 410 (getvar "CTAB"))))) (sslength ss) 0)
)

(defun rb:chkitem (it / k kind lbl v miss nm ok ks x)
  (setq k (car it) kind (cadr it) lbl (caddr it))
  (cond
    ((= kind "L")
     (setq v (rb:regr k))
     (cond ((null v) (strcat lbl ": CHUA KHAI BAO"))
           ((not (tblsearch "LAYER" v)) (strcat lbl ": layer '" v "' khong con trong ban ve"))
           ((= (rb:cntlay v) 0) (strcat lbl ": layer '" v "' khong co doi tuong nao trong ban ve hien hanh"))))
    ;; loai "LM" : NHIEU layer (ong chinh), luu "A|B|C". Chi bao loi neu KHONG layer nao dung duoc
    ;;             (co trong ban ve va co doi tuong); layer thieu thi bo qua, khong chan ca bo.
    ((or (= kind "LM") (and (= kind "L") (setq v (rb:regr k)) (vl-string-search "|" v)))
     (setq v (rb:regr k))
     (if (or (null v) (= v ""))
       (strcat lbl ": CHUA KHAI BAO")
       (progn
         (setq ok nil miss "")
         (foreach nm (vl-remove "" (dr:split v "|"))
           (cond ((not (tblsearch "LAYER" nm)) (setq miss (strcat miss " " nm "(khong co trong ban ve)")))
                 ((= (kb:cnt nm) 0)            (setq miss (strcat miss " " nm "(khong co doi tuong)")))
                 (T (setq ok T))))
         (cond ((not ok) (strcat lbl ": khong layer nao dung duoc:" miss))
               ((/= miss "") (princ (strcat "\n[PC] " lbl ": bo qua layer:" miss)) nil)))))
    ((= kind "B")
     (setq v (rb:regr k))
     (cond ((null v) (strcat lbl ": CHUA KHAI BAO"))
           ((rb:blkwhy v) (strcat lbl ": block '" v "' " (rb:blkwhy v)))))
    ((= kind "BL")
     (setq v (rb:regr k))
     (if (null v)
       (strcat lbl ": CHUA KHAI BAO")
       (progn
         (setq miss "")
         (foreach nm (dr:split v "|")
           (if (and (/= nm "") (rb:blkwhy nm)) (setq miss (strcat miss " " nm (if (tblsearch "BLOCK" nm) "(chua chen)" "")))))
         (if (/= miss "") (strcat lbl ": block khong thay trong ban ve:" miss)))))
    ;; loai "ROOFD": KHOANG CACH tu tam ong chinh den DINH MAI, do theo PHUONG DUNG (khoa MainRoofD + MainRoofDU): so >= 0 va don vi mm|cm|m
    ((= kind "ROOFD")
     (cond ((null (rb:regr "MainRoofD")) (strcat lbl ": CHUA KHAI BAO"))
           ((null (kb:rdget)) (strcat lbl ": gia tri khong hop le (phai la so >= 0) hoac thieu don vi mm / cm / m"))))
    ((= kind "LANY")
     (setq ok nil ks (dr:split k "|"))
     (foreach x ks
       (if (and (setq v (rb:regr x)) (tblsearch "LAYER" v) (> (rb:cntlay v) 0)) (setq ok T)))
     (if (not ok) (strcat lbl ": CHUA KHAI BAO hoac layer khong co doi tuong trong ban ve hien hanh")))
    ((= kind "BANY")
     (setq ok nil ks (dr:split k "|"))
     (foreach x ks
       (if (and (setq v (rb:regr x)) (rb:findblk v)) (setq ok T)))
     (if (not ok) (strcat lbl ": CHUA KHAI BAO hoac block khong thay trong ban ve")))
    ;; loai "LT": NHIEU layer (A|B|C) chi can TON TAI trong ban ve (KHONG can co doi tuong) - dung cho layer DAU RA
    ((= kind "LT")
     (setq v (rb:regr k))
     (if (or (null v) (= v ""))
       (strcat lbl ": CHUA KHAI BAO")
       (progn
         (setq miss "")
         (foreach nm (vl-remove "" (dr:split v "|"))
           (if (not (tblsearch "LAYER" nm)) (setq miss (strcat miss " " nm))))
         (if (/= miss "") (strcat lbl ": layer khong co trong ban ve:" miss)))))
    ;; loai "BDEF": 1 block, chi can co DINH NGHIA trong ban ve (khong can da chen ra tab hien hanh) - dung cho block A (ISO)
    ((= kind "BDEF")
     (setq v (rb:regr k))
     (cond ((null v) (strcat lbl ": CHUA KHAI BAO"))
           ((not (xlib:need v)) (strcat lbl ": block '" v "' " (xlib:why)))))
    ;; loai "ISOVIS": Visibility state HUONG LEN / XUONG cua block A (khoa IsoBlkA; state tu nhan tu block, khong khai bao)
    ((= kind "ISOVIS") (kb:isochk lbl))
    ;; loai "ISOSRC": (tuy chon) Visibility state cua block NGUON khi BlkUp va BlkDn la CUNG 1 block
    ((= kind "ISOSRC") (kb:isosrcchk lbl))
    (T nil))
)

;; Tra ve danh sach loi (rong = khai bao dung)
(defun rb:chkall (spec) (vl-remove nil (mapcar 'rb:chkitem spec)))


;; Kiem tra khai bao cho chuc nang title. Thieu/sai -> bao ro, MO BANG KHAI BAO, kiem tra lai.
;; Tra ve T neu duoc phep chay
(defun rb:need (title spec / errs msg e)
  (setq errs (rb:chkall spec))
  (if errs
    (progn
      (setq msg (strcat "Khai bao CHUA DU / SAI cho chuc nang: " title "\n"))
      (foreach e errs (setq msg (strcat msg "\n - " e)))
      (setq msg (strcat msg "\n\nBam OK de mo bang KHAI BAO va sua lai."))
      (alert msg)
      (if (rb:req "KHAIBAO") (kb:run))
      (setq errs (rb:chkall spec))
      (if errs
        (progn
          (princ (strcat "\nKhong chay duoc " title ": khai bao van chua dung:"))
          (foreach e errs (princ (strcat "\n  - " e)))
          nil)
        T))
    T)
)


;; entsel an toan (ESC khong huy ca lenh)
(defun rb:entsel (msg / r)
  (setq r (vl-catch-all-apply 'entsel (list msg)))
  (if (vl-catch-all-error-p r) nil r)
)


;; ---------------- hop thoai ----------------
(defun rb:regw (k v)
  (vl-catch-all-apply 'vl-registry-write
    (list "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k (if v v "")))
)

(defun rb:regr (k / v)
  (setq v (vl-catch-all-apply 'vl-registry-read
            (list "HKEY_CURRENT_USER\\Software\\RAIBLOCK" k)))
  (if (and v (not (vl-catch-all-error-p v)) (= (type v) 'STR) (/= v "")) v nil)
)


;; Ten block (ten hieu dung neu la dynamic block)
(defun rb:blkname (en / nm r)
  (setq nm (cdr (assoc 2 (entget en))))
  (setq r (vl-catch-all-apply 'vla-get-effectivename
            (list (vlax-ename->vla-object en))))
  (if (and (not (vl-catch-all-error-p r)) (= (type r) 'STR) (/= r "")) r nm)
)


;; Tim 1 block trong ban ve theo ten da nho.
;; Dynamic block co ten that dang "*Un": chi quet cac INSERT ten "*U..." (khong quet het moi INSERT -> nhanh hon nhieu
;; khi ban ve co hang nghin dau phun / dau bao)
(defun rb:findblk (nm / ss i en res)
  (if nm
    (progn
      (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 (kb:lesc nm)) (cons 410 (getvar "CTAB")))))
      (if ss
        (setq res (ssname ss 0))
        (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 "`*U*") (cons 410 (getvar "CTAB")))))
          (progn
            (setq i 0)
            (while (and (null res) (< i (sslength ss)))
              (setq en (ssname ss i) i (1+ i))
              (if (= (strcase (rb:blkname en)) (strcase nm)) (setq res en))))))
      res
    )
  )
)


;; Ly do khong dung duoc block da khai bao: nil = dung duoc (co INSERT o tab hien hanh)
;; Block MOI tao / moi nap vao ban ve nhung chua chen ra tab hien hanh -> co dinh nghia, thieu ban chen
(defun rb:blkwhy (nm)
  (cond ((rb:findblk nm) nil)
        ((tblsearch "BLOCK" nm) "co dinh nghia trong ban ve nhung CHUA co ban chen nao o tab hien hanh (hay chen 1 block mau roi chay lai)")
        (T "khong thay trong ban ve"))
)


;; ============================================================
;; THU VIEN BLOCK  (PC_ThuVien.dwg)                      tien to xlib:
;;   Cac block KHONG khai bao (ten co dinh trong lisp) khong can co san trong ban ve dang ve:
;;     MCONGCHINH, MCDAUPHUN, MCTYTREO (mat cat), TE_DN<n>, CO90_DN<n>, CT_DN<a>x<b> (phu kien mat cat),
;;     + block A ISO (IsoBlkA, chi can dinh nghia) + block dau phun dich cua PCSPKSWAP.
;;   Khi lenh can 1 block ma ban ve chua co dinh nghia -> doc file thu vien o che do nen (ObjectDBX,
;;   khong mo file) va chep DINH NGHIA block sang ban ve (kem block long, layer, dynamic). Block da co
;;   trong ban ve: giu nguyen, khong ghi de (muon cap nhat: PCTVNAP > Capnhat).
;;   Vi tri file thu vien: registry BlkLib (lenh PCTHUVIEN / giao dien) ; de trong = PC_ThuVien.dwg
;;   cung thu muc voi PC_Shared.lsp ; khong co thi tim theo support path.
;;   Lenh: PCTHUVIEN (chon file) | PCTVKTRA (kiem tra) | PCTVNAP (nap / cap nhat) | PCTVXUAT (tao / bo sung file thu vien)
;; ============================================================
(setq *xlib:miss* nil *xlib:warned* nil)
(setq *xlib:dns* '(25 32 40 50 65))
(setq *xlib:pat* "MCONGCHINH,MCDAUPHUN,MCTYTREO,TE_DN*,CO90_DN*,CT_DN*")

;; danh sach block chuan cua bo mat cat
(defun xlib:std ( / out a b)
  (setq out (list "MCONGCHINH" "MCDAUPHUN" "MCTYTREO"))
  (foreach a *xlib:dns* (setq out (cons (strcat "TE_DN" (itoa a)) out)))
  (foreach a *xlib:dns* (setq out (cons (strcat "CO90_DN" (itoa a)) out)))
  (foreach a *xlib:dns*
    (foreach b *xlib:dns*
      (if (> a b) (setq out (cons (strcat "CT_DN" (itoa a) "x" (itoa b)) out)))))
  (reverse out)
)

(defun xlib:norm (s) (strcase (vl-string-translate "/" "\\" s)))
(defun xlib:uniq (l / out x)
  (foreach x l
    (if (and x (/= x "") (not (member (strcase x) (mapcar 'strcase out)))) (setq out (cons x out))))
  (reverse out)
)

;; duong dan mac dinh: PC_ThuVien.dwg canh PC_Shared.lsp
(defun xlib:defpath ( / d)
  (if (and (boundp 'pc:loaddir) pc:loaddir (setq d (pc:loaddir)))
    (strcat (vl-string-translate "/" "\\" (vl-string-right-trim "\\/" d)) "\\PC_ThuVien.dwg")))

;; mac dinh cho hop thoai chon file: chi THU MUC (ket thuc bang \), dau \ - getfiled voi ten file chua ton tai / dau / de crash
(defun xlib:dlgdef ( / f d)
  (setq f (cond ((xlib:path)) ((xlib:defpath)) (T "")))
  (setq d (vl-filename-directory (vl-string-translate "/" "\\" f)))
  (if (and d (/= d "") (vl-file-directory-p d)) (strcat d "\\") ""))

;; file thu vien dang dung (duong dan day du) hoac nil
(defun xlib:path ( / p d r)
  (cond ((and (setq p (rb:regr "BlkLib")) (setq r (findfile p))) r)
        ((and (setq d (xlib:defpath)) (setq r (findfile d))) r)
        ((findfile "PC_ThuVien.dwg")))
)

;; thu vien dang mo trong AutoCAD -> dung document do (ObjectDBX khong mo duoc file dang mo)
(defun xlib:opendoc (fn / res f)
  (vlax-for d (vla-get-documents (vlax-get-acad-object))
    (setq f (vl-catch-all-apply 'vla-get-fullname (list d)))
    (if (and (null res) (= (type f) 'STR) (/= f "") (= (xlib:norm f) (xlib:norm fn))) (setq res d)))
  res
)

(defun xlib:dbx ( / v o)
  (setq v (substr (getvar "ACADVER") 1 2))
  (setq o (vl-catch-all-apply 'vla-getinterfaceobject
            (list (vlax-get-acad-object)
                  (if (< (atoi v) 16) "ObjectDBX.AxDbDocument" (strcat "ObjectDBX.AxDbDocument." v)))))
  (if (vl-catch-all-error-p o) nil o)
)

;; mo nguon: (doc . T neu tu mo bang ObjectDBX, can giai phong) hoac nil
(defun xlib:opensrc (fn / d)
  (cond
    ((setq d (xlib:opendoc fn)) (cons d nil))
    ((setq d (xlib:dbx))
     (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list d fn)))
       (progn (vl-catch-all-apply 'vlax-release-object (list d)) nil)
       (cons d T))))
)
(defun xlib:close (src) (if (and src (cdr src)) (vl-catch-all-apply 'vlax-release-object (list (car src)))))

;; ten cac block "that" trong 1 document (bo block an danh *, layout, xref)
(defun xlib:names (doc / out nm)
  (vlax-for b (vla-get-blocks doc)
    (setq nm (vla-get-name b))
    (if (and (not (wcmatch nm "`**"))
             (= (vla-get-islayout b) :vlax-false)
             (= (vla-get-isxref b) :vlax-false))
      (setq out (cons nm out))))
  (vl-sort out '<)
)

;; chep cac block names tu doc sang ban ve hien hanh; tra ve danh sach ten da co trong ban ve sau khi chep
(defun xlib:copyfrom (doc names / blks objs it arr r)
  (setq blks (vla-get-blocks doc))
  (foreach bn names
    (setq it (vl-catch-all-apply 'vla-item (list blks bn)))
    (if (not (vl-catch-all-error-p it)) (setq objs (cons it objs))))
  (if objs
    (progn
      (setq arr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objs)))))
      (vlax-safearray-fill arr (reverse objs))
      (setq r (vl-catch-all-apply 'vla-copyobjects
                (list doc arr (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object))))))
      (if (vl-catch-all-error-p r)
        (princ (strcat "\n[PC] Loi chep block tu thu vien: " (vl-catch-all-error-message r))))))
  (vl-remove-if-not '(lambda (bn) (tblsearch "BLOCK" bn)) names)
)

;; nho cac block KHONG co trong thu vien trong 20 giay (tranh mo file lien tuc trong 1 lan chay)
(defun xlib:missp (bn / p)
  (and (setq p (assoc (strcase bn) *xlib:miss*))
       (< (abs (- (getvar "MILLISECS") (cdr p))) 20000))
)
(defun xlib:addmiss (bn)
  (setq *xlib:miss* (cons (cons (strcase bn) (getvar "MILLISECS"))
                          (vl-remove-if '(lambda (p) (= (car p) (strcase bn))) *xlib:miss*)))
)
(defun xlib:reset () (setq *xlib:miss* nil *xlib:warned* nil))

;; Nap (1 lan mo file) cac block trong names ma ban ve chua co. Tra ve danh sach ten VAN THIEU.
(defun xlib:load (names / need fn src got)
  (setq names (xlib:uniq names)
        need  (vl-remove-if '(lambda (bn) (or (tblsearch "BLOCK" bn) (xlib:missp bn))) names))
  (cond
    ((null need) nil)
    ((null (setq fn (xlib:path)))
     (if (not *xlib:warned*)
       (progn (setq *xlib:warned* T)
              (princ "\n[PC] Khong tim thay file thu vien block PC_ThuVien.dwg (cung thu muc file lisp) - go PCTHUVIEN de chon file.")))
     (foreach bn need (xlib:addmiss bn)))
    ((null (setq src (xlib:opensrc fn)))
     (if (not *xlib:warned*)
       (progn (setq *xlib:warned* T) (princ (strcat "\n[PC] Khong mo duoc file thu vien " fn))))
     (foreach bn need (xlib:addmiss bn)))
    (T
     (setq got (vl-catch-all-apply 'xlib:copyfrom (list (car src) need)))
     (xlib:close src)
     (if (vl-catch-all-error-p got) (setq got nil))
     (foreach bn need
       (if (member bn got)
         (princ (strcat "\n[PC] Nap block '" bn "' tu thu vien " (vl-filename-base fn) ".dwg"))
         (progn (xlib:addmiss bn)
                (princ (strcat "\n[PC] Thu vien " (vl-filename-base fn) ".dwg khong co block '" bn "'.")))))))
  (vl-remove-if '(lambda (bn) (tblsearch "BLOCK" bn)) names)
)

;; T neu block bn co dinh nghia trong ban ve (san co hoac vua nap tu thu vien)
(defun xlib:need (bn)
  (and bn (/= bn "")
       (or (tblsearch "BLOCK" bn) (null (xlib:load (list bn))) (tblsearch "BLOCK" bn))
       T)
)

;; chuoi ghi chu dung cho thong bao thieu block
(defun xlib:why ( / p)
  (if (setq p (xlib:path))
    (strcat "ban ve va thu vien " (vl-filename-base p) ".dwg deu khong co")
    "ban ve khong co, chua co file thu vien PC_ThuVien.dwg (PCTHUVIEN)")
)

;; bao cao thu vien (lenh PCTVKTRA, PCTHUVIEN > Kiemtra)
(defun xlib:report ( / fn src lib std st miss other k)
  (setq fn (xlib:path) std (xlib:std))
  (princ "\n--- THU VIEN BLOCK ---")
  (princ (strcat "\n  File: " (cond (fn) (T (strcat "(KHONG TIM THAY) - mac dinh: " (cond ((xlib:defpath)) (T "PC_ThuVien.dwg")))))))
  (if (and fn (setq src (xlib:opensrc fn)))
    (progn (setq lib (vl-catch-all-apply 'xlib:names (list (car src)))) (xlib:close src)
           (if (vl-catch-all-error-p lib) (setq lib nil))
           (princ (strcat "\n  So block trong thu vien: " (itoa (length lib)))))
    (if fn (princ "\n  KHONG MO DUOC file thu vien.")))
  (setq lib (mapcar 'strcase lib))
  (foreach k std
    (setq st (cond ((tblsearch "BLOCK" k) "ban ve")
                   ((member (strcase k) lib) "thu vien")
                   (T nil)))
    (if st
      (princ (strcat "\n  " k ": co (" st ")"))
      (setq miss (cons k miss))))
  (if miss
    (princ (strcat "\n  CHUA CO o ca ban ve va thu vien: "
                   (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) (reverse miss)))
                   "\n  (phu kien chi can co cac DN thuc te dung; MCONGCHINH / MCDAUPHUN bat buoc cho PCXSECSPK)")))
  (setq other (vl-remove-if '(lambda (x) (member x (mapcar 'strcase std))) lib))
  (if other
    (princ (strcat "\n  Block khac trong thu vien: " (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) other)))))
  (princ)
)

;; dong tom tat cho PCKTRA
(defun xlib:line ( / fn)
  (setq fn (xlib:path))
  (strcat "\n  Thu vien block: " (if fn fn "(khong tim thay PC_ThuVien.dwg - PCTHUVIEN)"))
)

;; ---------------- LENH ----------------
(defun c:PCTHUVIEN ( / cur k f d)
  (setq cur (xlib:path))
  (princ (strcat "\nThu vien block hien tai: " (cond (cur) (T "(chua co)"))))
  (initget "Chon Macdinh Kiemtra")
  (setq k (getkword "\nThu vien block [Chon file/Macdinh (PC_ThuVien.dwg canh file lisp)/Kiemtra] <Chon>: "))
  (cond
    ((= k "Macdinh")
     (rb:regw "BlkLib" "") (xlib:reset)
     (setq d (xlib:defpath))
     (princ (strcat "\nDung thu vien mac dinh: " (cond (d) (T "PC_ThuVien.dwg"))
                    (if (and d (findfile d)) "" "  (CHUA CO FILE - tao bang PCTVXUAT)"))))
    ((= k "Kiemtra") (xlib:report))
    (T
     (setq f (getfiled "Chon file thu vien block (PC_ThuVien.dwg)" (xlib:dlgdef) "dwg" 0))
     (if f
       (progn (rb:regw "BlkLib" f) (xlib:reset)
              (princ (strcat "\nThu vien block: " f))))))
  (princ)
)

(defun c:PCTVKTRA () (xlib:report) (princ))

;; PCTVNAP: nap block tu thu vien vao ban ve hien hanh
;;   Chuan  : nap cac block chuan (mat cat) con thieu
;;   Tatca  : nap moi block cua thu vien con thieu
;;   Capnhat: dinh nghia lai block da co tu ban trong thu vien - chi block CHUA DUNG (PURGE duoc);
;;            block dang co ban chen thi giu nguyen va bao lai
(defun c:PCTVNAP ( / *error* k fn src lib names still upd busy ce)
  (defun *error* (m) (if ce (setvar "CMDECHO" ce)) (if (not (wcmatch (strcase m) "*BREAK*,*CANCEL*,*EXIT*")) (princ (strcat "\nLoi: " m))) (princ))
  (xlib:reset)
  (cond
    ((null (setq fn (xlib:path))) (princ "\n[PC] Khong tim thay file thu vien - go PCTHUVIEN de chon, hoac PCTVXUAT de tao."))
    ((null (setq src (xlib:opensrc fn))) (princ (strcat "\n[PC] Khong mo duoc file thu vien " fn)))
    (T
     (setq lib (vl-catch-all-apply 'xlib:names (list (car src))))
     (if (vl-catch-all-error-p lib) (setq lib nil))
     (initget "Chuan Tatca Capnhat")
     (setq k (cond ((getkword (strcat "\nThu vien co " (itoa (length lib)) " block. Nap [Chuan (block mat cat)/Tatca/Capnhat (dinh nghia lai block chua dung)] <Chuan>: ")))
                   (T "Chuan")))
     (setq names
       (cond ((= k "Chuan") (vl-remove-if-not '(lambda (x) (member (strcase x) (mapcar 'strcase lib))) (xlib:std)))
             (T lib)))
     (if (= k "Capnhat")
       (progn
         (setq ce (getvar "CMDECHO")) (setvar "CMDECHO" 0)
         (foreach bn names
           (if (tblsearch "BLOCK" bn)
             (progn
               (vl-catch-all-apply 'vl-cmdf (list "_.-PURGE" "_B" bn "_N"))
               (while (> (getvar "CMDACTIVE") 0) (command ""))
               (if (tblsearch "BLOCK" bn) (setq busy (cons bn busy)) (setq upd (cons bn upd))))))
         (setvar "CMDECHO" ce) (setq ce nil)
         (setq names (append (reverse upd) (vl-remove-if '(lambda (x) (tblsearch "BLOCK" x)) names)))))
     (setq names (vl-remove-if '(lambda (x) (tblsearch "BLOCK" x)) names))
     (setq still (if names (vl-catch-all-apply 'xlib:copyfrom (list (car src) names))))
     (xlib:close src)
     (if (vl-catch-all-error-p still) (setq still nil))
     (princ (strcat "\n[PC] Da nap " (itoa (length still)) " block tu " (vl-filename-base fn) ".dwg"
                    (if upd (strcat " (dinh nghia lai " (itoa (length upd)) ")") "") "."))
     (if busy
       (princ (strcat "\n[PC] Block dang duoc dung trong ban ve - KHONG cap nhat (xoa ban chen roi chay lai): "
                      (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) (reverse busy))))))))
  (princ)
)

;; ---- BANG TRA CUU trong file thu vien: moi block chen 1 ban + ten, layer PC_THUVIEN (mo file la thay) ----
;; Xoa bang cu (moi doi tuong layer PC_THUVIEN trong Model cua file thu vien)
(defun xlib:catclear (dbx / del)
  (vlax-for o (vla-get-modelspace dbx)
    (if (= (strcase (vla-get-layer o)) "PC_THUVIEN") (setq del (cons o del))))
  (foreach o del (vl-catch-all-apply 'vla-delete (list o)))
)
;; Ve lai bang: luoi 8 cot, theo nhom (mat cat / te / co / con thu / khac), ten block ghi duoi moi block
(defun xlib:catalog (dbx / ms nm names col x y rowh ins r mn mx w h a b gap th t1 grp k cur)
  (xlib:catclear dbx)
  (vl-catch-all-apply 'vla-add (list (vla-get-layers dbx) "PC_THUVIEN"))
  (setq ms (vla-get-modelspace dbx) names (xlib:names dbx)
        x 0.0 y 0.0 col 0 rowh 0.0 cur nil)
  (setq grp (lambda (n) (cond ((wcmatch (strcase n) "MC*") 0) ((wcmatch (strcase n) "TE_*") 1)
                              ((wcmatch (strcase n) "CO90_*") 2) ((wcmatch (strcase n) "CT_*") 3) (T 4))))
  (setq names (vl-sort names '(lambda (a b) (if (= (grp a) (grp b)) (< a b) (< (grp a) (grp b))))))
  (foreach nm names
    (setq k (grp nm))
    (if (or (= col 8) (and cur (/= k cur) (> col 0)))          ; xuong hang: du 8 cot hoac sang nhom moi
      (setq x 0.0 y (- y rowh) col 0 rowh 0.0))
    (setq cur k)
    (setq ins (vl-catch-all-apply 'vla-insertblock (list ms (vlax-3d-point x y 0.0) nm 1.0 1.0 1.0 0.0)))
    (if (not (vl-catch-all-error-p ins))
      (progn
        (vl-catch-all-apply 'vla-put-layer (list ins "PC_THUVIEN"))
        (setq r (vl-catch-all-apply 'vla-getboundingbox (list ins 'mn 'mx)))
        (if (or (vl-catch-all-error-p r) (null mn))
          (setq w 1000.0 h 1000.0 a (list x y) b nil)
          (setq a (vlax-safearray->list mn) b (vlax-safearray->list mx)
                w (max 1.0 (- (car b) (car a))) h (max 1.0 (- (cadr b) (cadr a)))))
        ;; dua goc duoi-trai hop bao ve dung o (x y)
        (if b (vl-catch-all-apply 'vla-move (list ins (vlax-3d-point (car a) (cadr a) 0.0) (vlax-3d-point x y 0.0))))
        (setq th (max 20.0 (* 0.12 (max w h))) gap (max 300.0 (* 0.6 (max w h))))
        (setq t1 (vl-catch-all-apply 'vla-addtext (list ms nm (vlax-3d-point x (- y (* 1.6 th)) 0.0) th)))
        (if (not (vl-catch-all-error-p t1)) (vl-catch-all-apply 'vla-put-layer (list t1 "PC_THUVIEN")))
        (setq x (+ x w gap) col (1+ col)
              rowh (max rowh (+ h (* 3.0 th) gap))))))
  (length names)
)

;; PCTVXUAT: tao / bo sung file thu vien tu cac block trong ban ve dang mo
;;   lay: block chuan co trong ban ve (MCONGCHINH, MCDAUPHUN, MCTYTREO, TE_DN*, CO90_DN*, CT_DN*) + block A ISO (neu co)
;;        + block chon them tren man hinh. File da co: them block moi; block trung ten hoi ghi de.
(defun c:PCTVXUAT ( / *error* d nm names ss i e fn dbx new lib ow dup arr objs it r n blks del)
  (defun *error* (m)
    (if (and dbx (= (type dbx) 'VLA-OBJECT)) (vl-catch-all-apply 'vlax-release-object (list dbx)))
    (if (not (wcmatch (strcase m) "*BREAK*,*CANCEL*,*EXIT*")) (princ (strcat "\nLoi: " m))) (princ))
  ;; 1) block can xuat
  (setq d (tblnext "BLOCK" T))
  (while d
    (setq nm (cdr (assoc 2 d)))
    (if (and (wcmatch (strcase nm) *xlib:pat*) (zerop (logand 29 (cdr (assoc 70 d)))))
      (setq names (cons nm names)))
    (setq d (tblnext "BLOCK")))
  (if (and (setq nm (rb:regr "IsoBlkA")) (tblsearch "BLOCK" nm)) (setq names (cons nm names)))
  (princ (strcat "\nBlock chuan tim thay trong ban ve: " (itoa (length names))))
  (princ "\nChon them block khac de dua vao thu vien (Enter = bo qua): ")
  (if (setq ss (ssget '((0 . "INSERT"))))
    (progn (setq i 0)
           (while (< i (sslength ss))
             (setq e (ssname ss i) i (1+ i) nm (rb:blkname e))
             (if (not (wcmatch nm "`**")) (setq names (cons nm names))))))
  (setq names (vl-sort (xlib:uniq names) '<))
  (cond
    ((null names) (princ "\n[PC] Ban ve khong co block nao de xuat."))
    ((null (setq fn (getfiled "Luu file thu vien block" (strcat (xlib:dlgdef) "PC_ThuVien.dwg") "dwg" 1))))
    ((xlib:opendoc fn) (princ "\n[PC] File thu vien dang mo trong AutoCAD - dong file do roi chay lai."))
    ((= (xlib:norm fn) (xlib:norm (vla-get-fullname (vla-get-activedocument (vlax-get-acad-object)))))
     (princ "\n[PC] Khong the xuat vao chinh ban ve dang mo."))
    ((null (setq dbx (xlib:dbx))) (princ "\n[PC] Khong tao duoc ObjectDBX."))
    (T
     (setq new (not (findfile fn)))
     (if (not new)
       (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbx fn)))
         (progn (princ (strcat "\n[PC] Khong mo duoc " fn " (file hong / dang bi khoa?).")) (setq names nil))))
     (if names
       (progn
         (setq lib (if new nil (mapcar 'strcase (xlib:names dbx)))
               dup (vl-remove-if-not '(lambda (x) (member (strcase x) lib)) names))
         (if dup
           (progn
             (initget "Co Khong")
             (setq ow (= "Co" (getkword (strcat "\nThu vien da co " (itoa (length dup)) " block trung ten. Ghi de bang ban trong ban ve nay? [Co/Khong] <Khong>: "))))))
         (setq blks (vla-get-blocks dbx))
         (xlib:catclear dbx)                         ; bo bang tra cuu cu (de xoa / ghi de duoc block trung ten)
         (if ow
           (foreach x dup
             (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-delete (list (vla-item blks x))))
               (princ (strcat "\n  " x ": dang duoc dung trong file thu vien - giu ban cu."))
               (setq del (cons (strcase x) del)))))
         ;; chi chep block chua co (hoac vua xoa de ghi de)
         (setq names (vl-remove-if '(lambda (x) (and (member (strcase x) lib) (not (member (strcase x) del)))) names))
         (foreach x names
           (setq it (vl-catch-all-apply 'vla-item (list (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object))) x)))
           (if (not (vl-catch-all-error-p it)) (setq objs (cons it objs))))
         (setq n 0)
         (if objs
           (progn
             (setq arr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objs)))))
             (vlax-safearray-fill arr (reverse objs))
             (setq r (vl-catch-all-apply 'vla-copyobjects
                       (list (vla-get-activedocument (vlax-get-acad-object)) arr blks)))
             (if (vl-catch-all-error-p r)
               (princ (strcat "\n[PC] Loi chep block: " (vl-catch-all-error-message r)))
               (setq n (length objs)))))
         (vl-catch-all-apply 'xlib:catalog (list dbx))   ; ve lai bang tra cuu: mo file thu vien la thay block
         (setq r (vl-catch-all-apply 'vla-saveas (list dbx fn)))
         (if (vl-catch-all-error-p r)
           (princ (strcat "\n[PC] KHONG luu duoc " fn ": " (vl-catch-all-error-message r)))
           (progn
             (princ (strcat "\n[PC] " (if new "Da tao" "Da cap nhat") " thu vien " fn ": them / ghi de " (itoa n) " block"
                            (if (and dup (not ow)) (strcat ", giu nguyen " (itoa (length dup)) " block trung ten") "") "."))
             (if (and (xlib:defpath) (= (xlib:norm fn) (xlib:norm (xlib:defpath))))
               (rb:regw "BlkLib" "")
               (rb:regw "BlkLib" fn))
             (xlib:reset)))))
     (vl-catch-all-apply 'vlax-release-object (list dbx)) (setq dbx nil)))
  (princ)
)


;; ---------------- CHE DO GO LOI (lenh PCDEBUG) ----------------
;; Mac dinh BAT: khi lenh ve gap loi se in them "call stack" (vl-bt) de biet loi o ham nao. Lenh PCDEBUG bat/tat.
(if (null (boundp '*pc:debug*)) (setq *pc:debug* T))

(defun c:PCDEBUG ()
  (setq *pc:debug* (not *pc:debug*))
  (princ (strcat "\nIN CALL STACK KHI LOI: " (if *pc:debug* "BAT" "TAT")))
  (princ)
)


;; ---------------- TI LE BAN VE / SCALE BLOCK ----------------
;; Ti le ban ve luu registry "DScale" = MAU SO ti le (vd "100" = 1:100).
;; Rong / 0 = GIU NGUYEN scale cua block mau.
;; Khi co ti le: moi block ve ra (dau phun, dau bao, chuong/den/nut an, beam) co
;; scale (X=Y=Z) = mau so ti le (block mau vien duoc vao ve o kich thuoc giay 1:1).
;; *rb:dscv* la bien cache, nap bang (rb:dscload) o dau moi lenh ve.
(defun rb:dscload ( / s v)
  (setq *rb:dscv* nil)
  (if (setq s (rb:regr "DScale"))
    (progn
      (setq v (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2))
      (if (and v (> v 1e-9)) (setq *rb:dscv* v))))
  *rb:dscv*
)


;; In ti le dang dung (goi dau moi lenh ve)
(defun rb:dscmsg ()
  (setq *pc:cnt* 0 *pc:nfix* 0 *pc:nbad* 0 *pc:nclip* 0)
  (rb:dscload)
  (if *rb:dscv*
    (princ (strcat "\nTi le ban ve 1:" (rtos *rb:dscv* 2 2)
                   " -> scale block = " (rtos *rb:dscv* 2 2)))
    (princ "\nTi le ban ve: giu nguyen scale block mau."))
)


;; Chon 1 doi tuong, lay ten layer
(defun rb:picklayer (msg / r)
  (setq r (rb:entsel msg))
  (if r (cdr (assoc 8 (entget (car r)))) nil)
)


(defun rb:st (k v)
  (cond
    ((= (type v) 'STR) (set_tile k v))
    (T
     (princ (strcat "\n[canh bao] gia tri cua o '" k "' khong phai chuoi: "
                    (vl-prin1-to-string v)))
     (set_tile k (if v "1" "0")))
  )
)


(defun dr:split (s sep / out p)
  (while (setq p (vl-string-search sep s))
    (setq out (cons (substr s 1 p) out)
          s   (substr s (+ p 1 (strlen sep)))))
  (reverse (cons s out))
)


;; Nho / nap lai danh sach block da chon (theo ten block, luu registry khoa key)
(defun dr:saveblks (lst key / s en)
  (setq s "")
  (foreach en lst
    (setq s (strcat s (if (= s "") "" "|") (rb:blkname en))))
  (rb:regw key s)
)


;; Chon tung block theo thu tu (Enter ket thuc)
(defun dr:pickblks ( / lst r go)
  (princ "\nChon tung block theo THU TU bo tri (trai -> phai, tren -> duoi). Enter de ket thuc.")
  (setq go T)
  (while go
    (setq r (rb:entsel (strcat "\nChon block thu " (itoa (1+ (length lst))) " <Enter = xong>: ")))
    (cond
      ((null r) (setq go nil))
      ((= (cdr (assoc 0 (entget (car r)))) "INSERT")
       (setq lst (append lst (list (car r)))))
      (T (princ "\nPhai chon mot BLOCK."))))
  lst
)


;; Lenh nhanh dat ti le ban ve (con co o hop thoai PCKHAIBAO)
(defun c:PCTYLE ( / s v)
  (rb:dscload)
  (setq s (getstring (strcat "\nTi le ban ve 1:<" (if *rb:dscv* (rtos *rb:dscv* 2 4) "giu nguyen")
                             "> (0 = giu nguyen scale block mau): ")))
  (if (/= s "")
    (progn
      (setq v (distof (vl-string-translate "," "." (vl-string-trim " " s)) 2))
      (if (and v (> v 1e-9))
        (progn (rb:regw "DScale" (rtos v 2 4)) (setq *rb:dscv* v))
        (progn (rb:regw "DScale" "") (setq *rb:dscv* nil)))))
  (rb:dscmsg)
  (princ)
)


(setq *pc:loading* "PCKHAIBAO")

;;; ============================================================
;;; PCKHAIBAO.lsp - KHAI BAO layer / block (lenh PCKHAIBAO)
;;;   Luon NHO layer / block da chon (registry). Gom: layer kien truc, he thong chua chay,
;;;   he thong bao chay, he thong DEN EXIT - SU CO, TU VACH TUONG (don / doi) (layer day exit/su co, block den exit/su co),
;;;   kieu dim, ti le ban ve. Cac lenh PCCC / PCBC / PCEX / PCDIM kiem tra khai bao truoc khi chay.
;;;   Muc 3 (bao chay) co them: block HOP KY THUAT, DIEN TRO CUOI KENH, GHI CHU (att m2 + vung bao chay)
;;   Lenh phu: PCKTRA (bao cao khai bao), PCTYLE (dat nhanh ti le ban ve)
;;;   Phu thuoc: PC_Core.lsp
;;; ============================================================
;; ---- kiem tra module nen (tu nap neu thieu) ----




;; --- o chon ti le ban ve trong bang chon RAIBLOCK ---
;; (da bo o chon nhanh: scale block = mau so ti le nhap vao o "Ti le 1 :")
(defun rb:scinit ( / s)
  (setq s (if *rb:dscv* (rtos *rb:dscv* 2 4) ""))
  (set_tile "sc_val" s)
)

(defun rb:scsave ( / s v)
  (setq s (vl-string-trim " " (get_tile "sc_val")))
  (setq v (if (/= s "") (distof (vl-string-translate "," "." s) 2)))
  (if (and v (> v 1e-9))
    (progn (rb:regw "DScale" (rtos v 2 4)) (setq *rb:dscv* v))
    (progn (rb:regw "DScale" "") (setq *rb:dscv* nil)))
)



;; ============================================================
;; [C] KHAI BAO LAYER / BLOCK  (tien to kb:)
;;  - Khai bao 1 lan, luu vao registry HKCU\Software\RAIBLOCK, cac lenh ve chi doc ra dung
;;  - Block dau phun mau (Blk), block dau bao khoi mau (DBlk), block dau bao nhiet mau (HBlk)
;;  - Layer TUONG (Wall), NHON (Ridge), DAM (Beam), DINH MAI (Apex), ONG CHINH (Main)
;;  - Layer de ve DAY BAO CHAY (WLay, mac dinh DTP_ DAY 2X1.00 MM2 co san trong ban ve)
;; ============================================================
(defun kb:load ()
  (setq *rb:lw* (rb:regr "Wall")
        *rb:lr* (rb:regr "Ridge")
        *rb:lb* (rb:regr "Beam")
        *rb:la* (rb:regr "Apex")
        *rb:ld* (rb:regr "Door")
        *rb:lrd* (rb:regr "RoomDoor")
        *tv:lcol* (rb:regr "Col")
        *rb:lpath* (rb:regr "ExitPath")        ; layer DUONG THOAT NAN (PCEX: den exit mui ten)
        *np:mls* (kb:mainlist)                 ; DANH SACH layer ong chinh (nhieu loai)
        *np:ml* (kb:mainlist)                  ; TAT CA layer ong chinh (list) - cac lenh ve dung het
        *rb:loaded* T
        *np:mlloaded* T)
)


;; ---- KHOANG CACH TAM ONG CHINH -> DINH MAI (tam block MCONGCHINH den layer DINH MAI, do theo PHUONG DUNG) ----
;;  [DOI] truoc day khai bao CAO DO tu san (khoa MainElev / MainElevU) - khoa cu KHONG con duoc doc; phai khai bao lai bang khoa moi.
;;  Registry HKCU\Software\RAIBLOCK:  MainRoofD = so (dau cham thap phan, >= 0)   MainRoofDU = mm | cm | m
;;  C# (PC_All_UI.cs) doc / ghi cung 2 khoa nay voi cung dinh dang.
(defun kb:elevnum (s / v)
  (setq s (vl-string-trim " " s))
  (if (and (/= s "") (setq v (distof (vl-string-translate "," "." s) 2)) (>= v 0.0)) v)
)

;; (gia-tri don-vi) neu khai bao hop le, nguoc lai nil
(defun kb:rdget ( / s u v)
  (setq s (rb:regr "MainRoofD") u (rb:regr "MainRoofDU"))
  (if (and s u (member (strcase u T) '("mm" "cm" "m")) (setq v (kb:elevnum s)))
    (list v (strcase u T)))
)

(defun kb:rdstr ( / e)
  (if (setq e (kb:rdget))
    (strcat (vl-string-trim " " (rb:regr "MainRoofD")) " " (cadr e))
    "(CHUA KHAI BAO / KHONG HOP LE)")
)

;; ---- ONG CHINH: cho phep khai bao NHIEU layer (luu "A|B|C" trong registry key "Main") ----
(defun kb:mainlist ( / s)
  (setq s (rb:regr "Main"))
  (if (and s (/= s "")) (vl-remove "" (dr:split s "|")))
)

;; Chuoi layer dung cho bo loc ssget: "A,B,C"
(defun kb:mainfilter ()
  (kb:lfilter (kb:mainlist))
)

;; Escape ky tu wildcard trong ten layer (de ssget khop dung ten, vd "ONG#1")
(defun kb:lesc (s / out i c)
  (setq out "" i 1)
  (while (<= i (strlen s))
    (setq c (substr s i 1)
          out (strcat out (if (vl-string-search c "`*?#@~[],") (strcat "`" c) c))
          i (1+ i)))
  out
)

;; Bo loc ssget (group 8) cho 1 hoac NHIEU layer: lay = list ten layer | chuoi "A" | chuoi "A|B|C" -> "A,B,C"
(defun kb:lfilter (lay / lst)
  (setq lst (cond ((null lay) nil)
                  ((listp lay) lay)
                  (T (vl-remove "" (dr:split lay "|")))))
  (if lst
    (apply 'strcat (cons (kb:lesc (car lst)) (mapcar '(lambda (x) (strcat "," (kb:lesc x))) (cdr lst)))))
)

(defun kb:mainsave (lst)
  (rb:regw "Main"
    (if lst (apply 'strcat (cons (car lst) (mapcar '(lambda (x) (strcat "|" x)) (cdr lst)))) ""))
)

;; Chon nhieu doi tuong -> them cac layer cua chung vao danh sach ong chinh (khong trung)
(defun kb:pickmain ( / ss i lay lst n0 added)
  (setq lst (kb:mainlist) n0 (length lst))
  (princ "\nChon cac doi tuong tren cac layer ONG CHINH (co the chon NHIEU loai ong, Enter de xong): ")
  (if (setq ss (ssget))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq lay (cdr (assoc 8 (entget (ssname ss i)))))
        (if (and lay (not (member (strcase lay) (mapcar 'strcase lst))))
          (setq lst (append lst (list lay))))
        (setq i (1+ i)))
      (kb:mainsave lst)
      (princ (strcat "\nDa them " (itoa (- (length lst) n0)) " layer. Tong: "
                     (itoa (length lst)) " layer ong chinh."))
    )
    (princ "\nKhong chon doi tuong nao."))
)

;; Mo ta cac layer ong chinh da khai bao (kem so doi tuong)
(defun kb:dlaym ( / lst n f)
  (if (setq lst (kb:mainlist))
    (progn
      (setq f (kb:mainfilter)
            n (if (setq f (ssget "X" (list (cons 8 f) (cons 410 (getvar "CTAB")))))
                (sslength f) 0))
      (strcat (itoa (length lst)) " layer (" (itoa n) " doi tuong): "
              (apply 'strcat (cons (car lst) (mapcar '(lambda (x) (strcat ", " x)) (cdr lst))))))
    "(khong khai bao)")
)


(defun kb:cnt (lay / ss)
  (if (setq ss (ssget "X" (list (cons 8 (kb:lesc lay)) (cons 410 (getvar "CTAB")))))
    (sslength ss)
    0)
)


(defun kb:dlay (k opt / lay)
  (setq lay (rb:regr k))
  (cond
    (lay (strcat lay " (" (itoa (kb:cnt lay)) " doi tuong)"))
    (opt "(khong khai bao)")
    (T "(CHUA KHAI BAO)"))
)


(defun kb:dblk-opt (k)
  (if (rb:regr k) (kb:dblk k) "(khong khai bao)")
)


(defun kb:dblk (k / nm)
  (setq nm (rb:regr k))
  (cond
    ((null nm) "(CHUA KHAI BAO)")
    ((null (rb:blkwhy nm)) (strcat nm " (OK)"))
    ((tblsearch "BLOCK" nm) (strcat nm " (co dinh nghia, CHUA chen o tab hien hanh)"))
    (T (strcat nm " (khong thay trong ban ve)")))
)


(defun kb:dnames (k opt / s lst n)
  (setq s (rb:regr k))
  (cond
    ((null s) (if opt "(khong khai bao)" "(CHUA KHAI BAO)"))
    (T
     (setq lst (vl-remove "" (dr:split s "|")) n 0)
     (foreach x lst (if (rb:findblk x) (setq n (1+ n))))
     (strcat (itoa (length lst)) " block (" (itoa n) " thay trong ban ve): "
             (apply 'strcat (mapcar '(lambda (x) (strcat x " ")) lst))))
  )
)


;; Khai bao danh sach block: chon lan luot theo THU TU, luu ten vao registry
(defun kb:pickblklist (k / r)
  (if (setq r (dr:pickblks))
    (dr:saveblks r k))
)


(defun kb:isomatch (s lst)           ; phan tu cua lst bang s (khong phan biet hoa thuong), tra ve dung chu hoa/thuong cua block
  (if (and s lst)
    (vl-some '(lambda (v) (if (and (= (type v) 'STR) (= (strcase v) (strcase s))) v)) lst))
)

(defun kb:isojoin (lst / out s)
  (setq out "")
  (foreach s lst (setq out (strcat out (if (= out "") "" ", ") s)))
  (if (= out "") "(khong co)" out)
)

(defun kb:isolist (key / s)          ; danh sach layer "A|B|C" -> list
  (setq s (rb:regr key))
  (if (and s (/= s "")) (vl-remove "" (dr:split s "|")))
)

(defun kb:isosave (key lst)
  (rb:regw key
    (if lst (apply 'strcat (cons (car lst) (mapcar '(lambda (x) (strcat "|" x)) (cdr lst)))) ""))
)

(defun kb:isodlay (key / lst n f)    ; mo ta layer ong ISO (kem so doi tuong)
  (if (setq lst (kb:isolist key))
    (progn
      (setq f (kb:lfilter lst)
            n (if (setq f (ssget "X" (list (cons 8 f) (cons 410 (getvar "CTAB")))))
                (sslength f) 0))
      (strcat (itoa (length lst)) " layer (" (itoa n) " doi tuong): "
              (apply 'strcat (cons (car lst) (mapcar '(lambda (x) (strcat ", " x)) (cdr lst))))))
    "(CHUA KHAI BAO)")
)

(defun kb:isodblk (k / nm)           ; mo ta block A: chi can co dinh nghia
  (setq nm (rb:regr k))
  (cond ((null nm) "(CHUA KHAI BAO)")
        ((tblsearch "BLOCK" nm) (strcat nm " (OK, co dinh nghia)"))
        ((xlib:path) (strcat nm " (chua co trong ban ve - se nap tu thu vien khi chay)"))
        (T (strcat nm " (khong co dinh nghia trong ban ve, chua co thu vien PC_ThuVien.dwg)")))
)

(defun kb:isodstr (k opt / v)        ; mo ta 1 chuoi khai bao
  (cond ((setq v (rb:regr k)) v)
        (opt "(khong khai bao)")
        (T "(CHUA KHAI BAO)"))
)

;; --- dynamic block: doc Visibility truc tiep tu block ---
(defun kb:isoallowed (p / r)         ; cac gia tri chuoi cho phep cua 1 thong so dynamic
  (setq r (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value (vla-get-allowedvalues p))))))
  (if (and r (not (vl-catch-all-error-p r)))
    (vl-remove-if-not '(lambda (x) (= (type x) 'STR))
      (mapcar '(lambda (x) (if (= (type x) 'VARIANT) (vlax-variant-value x) x)) r)))
)

(defun kb:isoprops (obj / r)
  (setq r (vl-catch-all-apply 'vla-getdynamicblockproperties (list obj)))
  (if (vl-catch-all-error-p r)
    nil
    (progn
      (setq r (vl-catch-all-apply '(lambda () (vlax-safearray->list (vlax-variant-value r)))))
      (if (vl-catch-all-error-p r) nil r)))
)

(defun kb:isowr (p)
  (equal (vl-catch-all-apply 'vla-get-readonly (list p)) :vlax-false)
)

(defun kb:isoval (p / v)             ; gia tri hien tai (chuoi) cua thong so
  (if p
    (progn
      (setq v (vl-catch-all-apply '(lambda () (vlax-variant-value (vla-get-value p)))))
      (if (and (not (vl-catch-all-error-p v)) (= (type v) 'STR)) v)))
)

;; Thong so Visibility cua 1 INSERT: (1) thong so ghi duoc co ten chua VISIBILITY; (2) neu khong, thong so ghi duoc
;; DUY NHAT co >= 2 gia tri chuoi cho phep. Khong xac dinh duoc -> nil (khong doan).
(defun kb:isovisprop (obj / lst p best cand)
  (setq lst (kb:isoprops obj))
  (foreach p lst
    (if (and (null best) (kb:isowr p)
             (wcmatch (strcase (vla-get-propertyname p)) "*VISIBILITY*"))
      (setq best p)))
  (if (null best)
    (progn
      (setq cand nil)
      (foreach p lst
        (if (and (kb:isowr p) (>= (length (kb:isoallowed p)) 2)) (setq cand (cons p cand))))
      (if (= (length cand) 1) (setq best (car cand)))))
  best
)

;; Doc Visibility tu DINH NGHIA block bn: chen tam 1 INSERT o goc, doc, xoa ngay.
;; Tra ve (trang-thai ten-thong-so danh-sach-state), trang-thai = "OK" | "NOVIS" | "NOINS"
(defun kb:isoblkvis (bn / r en obj p out)
  (xlib:need bn)
  (setq r (vl-catch-all-apply 'entmakex
            (list (list '(0 . "INSERT") '(8 . "0") (cons 2 bn) (list 10 0.0 0.0 0.0)))))
  (if (or (vl-catch-all-error-p r) (null r))
    (list "NOINS" nil nil)
    (progn
      (setq en r obj (vlax-ename->vla-object en))
      (setq out (vl-catch-all-apply
                  '(lambda ()
                     (if (setq p (kb:isovisprop obj))
                       (list "OK" (vla-get-propertyname p) (kb:isoallowed p))
                       (list "NOVIS" nil nil)))))
      (if (vl-catch-all-error-p out) (setq out (list "NOVIS" nil nil)))
      (vl-catch-all-apply 'entdel (list en))
      out))
)

;; Tu nhan state HUONG LEN / HUONG XUONG tu danh sach state cua block A (KHONG can khai bao).
;; So sanh chi dung chu A-Z (bo dau tieng Viet / khoang trang): "HUONG XUONG" co chu X; "HUONG LEN" co L, N va khong co X.
;; Tra ve (up dn) - phan tu co the nil neu khong xac dinh duoc (khong doan).
(defun kb:isoasc (s)
  (vl-list->string (vl-remove-if-not '(lambda (c) (and (>= c 65) (<= c 90))) (vl-string->list (strcase s))))
)
(defun kb:isoupdn (al / dn up)
  (foreach s al
    (if (and (null dn) (vl-string-search "X" (kb:isoasc s))) (setq dn s)))
  (foreach s al
    (if (and (null up) (/= s dn)
             (not (vl-string-search "X" (kb:isoasc s)))
             (vl-string-search "L" (kb:isoasc s))
             (vl-string-search "N" (kb:isoasc s)))
      (setq up s)))
  (if (and dn (null up) (= (length al) 2))
    (setq up (car (vl-remove dn al))))
  (list up dn)
)

;; [MOI] Block A co the co 4 state: "2D HUONG LEN / 2D HUONG XUONG / 3D HUONG LEN / 3D HUONG XUONG".
;; Nhan the 2D / 3D cua 1 state: "2D" | "3D" | nil (khong gan the - dung chung cho ca 2 kieu ve)
(defun kb:isotag (s / u)
  (setq u (vl-string-translate " _-" "   " (strcase s)))
  (setq u (vl-list->string (vl-remove 32 (vl-string->list u))))
  (cond ((vl-string-search "3D" u) "3D")
        ((vl-string-search "2D" u) "2D")
        (T nil))
)
;; Chon cap (up dn) theo kieu ve md ("2D" | "3D"): uu tien state gan the md; thieu -> state khong gan the;
;; block khong co state nao gan the -> nhu cu (kb:isoupdn tren toan bo). KHONG lay state cua kieu ve kia.
(defun kb:isoupdnm (al md / own com ud1 ud2 tagged)
  (foreach s al
    (cond ((= (kb:isotag s) md) (setq own (cons s own)))
          ((null (kb:isotag s)) (setq com (cons s com)))
          (T (setq tagged T))))
  (if own (setq tagged T))
  (setq own (reverse own) com (reverse com)
        ud1 (if own (kb:isoupdn own) '(nil nil))
        ud2 (if com (kb:isoupdn com) '(nil nil)))
  (if (not tagged)
    (kb:isoupdn al)
    (list (cond ((car ud1)) ((car ud2)))
          (cond ((cadr ud1)) ((cadr ud2)))))
)
;; T neu block co it nhat 1 state gan the 2D / 3D
(defun kb:isohastag (al) (vl-some 'kb:isotag al))

;; kind "ISOVIS": nil = dung, nguoc lai chuoi loi. Thieu block A thi khong bao o day (muc block A da bao).
(defun kb:isochk (lbl / bn up dn r al msg ud)
  (setq bn (rb:regr "IsoBlkA"))
  (if (or (null bn) (not (xlib:need bn)))
    nil
    (progn
      (setq r (kb:isoblkvis bn) al (caddr r))
      (cond
        ((= (car r) "NOINS") (strcat lbl ": khong chen duoc block '" bn "' de doc Visibility"))
        ((= (car r) "NOVIS") (strcat lbl ": block '" bn "' khong co thong so Visibility (phai la dynamic block co Visibility)"))
        ((kb:isohastag al)
         ;; [MOI] block 4 state: kiem tra du cap LEN / XUONG cho CA 2D va 3D
         (setq msg "")
         (foreach md '("2D" "3D")
           (setq ud (kb:isoupdnm al md))
           (if (null (car ud))  (setq msg (strcat msg " khong nhan ra state " md " HUONG LEN;")))
           (if (null (cadr ud)) (setq msg (strcat msg " khong nhan ra state " md " HUONG XUONG;"))))
         (if (/= msg "") (strcat lbl ":" msg " (block co: " (kb:isojoin al) ")")))
        (T
         (setq msg "" ud (kb:isoupdn al) up (car ud) dn (cadr ud))
         (if (null up) (setq msg " khong nhan ra state HUONG LEN trong block;"))
         (if (null dn) (setq msg (strcat msg " khong nhan ra state HUONG XUONG trong block;")))
         (if (/= msg "") (strcat lbl ":" msg " (block co: " (kb:isojoin al) ")"))))))
)

;; kind "ISOSRC" (tuy chon): chi kiem tra khi BlkUp = BlkDn (cung 1 block) VA da khai bao state nguon
(defun kb:isosrcchk (lbl / bu bd su sd r al msg)
  (setq bu (rb:regr "BlkUp") bd (rb:regr "BlkDn") su (rb:regr "IsoSrcUp") sd (rb:regr "IsoSrcDn"))
  (if (and bu bd (= (strcase bu) (strcase bd)) (or su sd) (tblsearch "BLOCK" bu))
    (progn
      (setq r (kb:isoblkvis bu) al (caddr r))
      (if (/= (car r) "OK")
        (strcat lbl ": khong doc duoc Visibility cua block nguon '" bu "'")
        (progn
          (setq msg "")
          (if (and su (null (kb:isomatch su al))) (setq msg (strcat msg " state nguon LEN '" su "' khong co trong block;")))
          (if (and sd (null (kb:isomatch sd al))) (setq msg (strcat msg " state nguon XUONG '" sd "' khong co trong block;")))
          (if (/= msg "") (strcat lbl ":" msg " (block co: " (kb:isojoin al) ")"))))))
)

;; Chon Visibility state tu danh sach doc tu block (dong lenh, danh so). blkkey = khoa block ("IsoBlkA" hoac "BlkUp|BlkDn" = khoa dau tien da khai bao)
(defun kb:isopickvis (key blkkey lbl / bn r al i n cur s)
  (setq bn (vl-some 'rb:regr (dr:split blkkey "|")))
  (cond
    ((null bn) (princ "\nHay khai bao BLOCK tuong ung truoc (block A hoac block dau phun nguon)."))
    ((not (xlib:need bn)) (princ (strcat "\nBlock '" bn "': " (xlib:why) ".")))
    (T
     (setq r (kb:isoblkvis bn) al (caddr r) cur (rb:regr key))
     (cond
       ((/= (car r) "OK") (princ (strcat "\nKhong doc duoc Visibility cua block '" bn "' (khong chen duoc hoac khong phai dynamic block co Visibility).")))
       ((null al) (princ (strcat "\nBlock '" bn "' khong co state Visibility nao.")))
       (T
        (princ (strcat "\nVisibility cua block '" bn "' - chon state " lbl ":"))
        (setq i 0)
        (foreach s al (setq i (1+ i)) (princ (strcat "\n  " (itoa i) ". " s)))
        (setq n (getint (strcat "\nSo thu tu state " lbl (if cur (strcat " <" cur ">") "") ": ")))
        (cond ((null n) nil)
              ((and (>= n 1) (<= n (length al))) (rb:regw key (nth (1- n) al)))
              (T (princ "\nSo thu tu khong hop le - giu nguyen.")))))))
)


(defun kb:pickblk (k / r)
  (setq r (rb:entsel "\nChon 1 block mau: "))
  (if (and r (= (cdr (assoc 0 (entget (car r)))) "INSERT"))
    (rb:regw k (rb:blkname (car r)))
    (princ "\nDoi tuong chon khong phai BLOCK."))
)


;; Khai bao block TU VACH TUONG (don / doi): chon block mau, canh bao neu 2 loai dung chung 1 block
(defun kb:pickcab (k other / nm o)
  (kb:pickblk k)
  (setq nm (rb:regr k) o (rb:regr other))
  (if (and nm o (/= nm "") (= (strcase nm) (strcase o)))
    (princ "\nCANH BAO: tu don va tu doi dang dung CHUNG 1 block - hay chon block khac nhau."))
)


(defun kb:picklay (k msg / r)
  (if (setq r (rb:picklayer msg))
    (rb:regw k r))
)


(defun kb:run ( / r)
  (setq r (vl-catch-all-apply '(lambda () (command "PCLSETUP"))))
  (if (vl-catch-all-error-p r)
    (princ "\nKhong mo duoc giao dien khai bao. Hay NETLOAD PC_All_UI.dll truoc."))
  (princ)
)

(defun c:PCKHAIBAO ()
  (kb:run)
  (princ)
)


;; Bao cao nhanh tinh trang khai bao (lenh PCKTRA): liet ke muc nao dang thieu / sai
(defun c:PCKTRA ( / spec)
  (setq spec
    '(("Wall"   "L"    "Layer TUONG BAO")
      ("BlkUp|BlkDn" "BANY" "Block DAU PHUN (it nhat 1 loai: huong len / huong xuong)")
      ("DBlk"   "B"    "Block DAU BAO KHOI")
      ("HBlk"   "B"    "Block DAU BAO NHIET")
      ("BmBlk"  "B"    "Block DAU BEAM")
      ("Door"   "L"    "Layer CUA THOAT NAN")
      ("DrBlks" "BL"   "Cum chuong/den/nut an")
      ("PbBlks" "BL"   "Block NUT AN (noi day)")
      ("ExBlk"  "B"    "Block DEN EXIT")
      ("EmBlk"  "B"    "Block DEN SU CO")
      ("ExWire" "L"    "Layer DAY EXIT")
      ("EmWire" "L"    "Layer DAY SU CO")))
  (princ "\n--- KIEM TRA KHAI BAO (PCKHAIBAO) ---")
  (foreach it spec
    (princ (strcat "\n  " (caddr it) ": " (cond ((rb:chkitem it)) (T "OK")))))
  (if (and (= *pc:kind* "XUONG") pz:ktra) (pz:ktra))
  (princ (xlib:line))
  (princ (strcat "\n  Block HOP KY THUAT (tuy chon): " (if (rb:regr "TechBlk") (kb:dblk "TechBlk") "(khong khai bao)")))
  (princ (strcat "\n  Block DIEN TRO CUOI KENH (tuy chon): " (if (rb:regr "EolBlk") (kb:dblk "EolBlk") "(khong khai bao)")))
  (princ (strcat "\n  Block GHI CHU (tuy chon): " (if (rb:regr "NoteBlk") (kb:dblk "NoteBlk") "(khong khai bao)")))
  (princ (strcat "\n  Layer CUA PHONG (tuy chon, cho den bao phong): " (kb:dlay "RoomDoor" T)))
  (princ (strcat "\n  Block DEN BAO PHONG (tuy chon): " (kb:dblk-opt "RoomLamp")))
  (princ (strcat "\n  Layer TUONG PHONG (tuy chon, cho den bao phong / khong ve hop ky thuat): " (kb:dlay "RoomWall" T)))
  (princ (strcat "\n  Layer TUONG HANH LANG (tuy chon, tinh nang nhu TUONG BAO): " (kb:dlay "HallWall" T)))
  (princ (strcat "\n  Block DAU PHUN HUONG LEN: " (kb:dblk-opt "BlkUp")))
  (princ (strcat "\n  Block DAU PHUN HUONG XUONG: " (kb:dblk-opt "BlkDn")))
  (princ (strcat "\n  Block TU VACH TUONG DON (cho den su co PCEX): " (kb:dblk-opt "CabS")))
  (princ (strcat "\n  Block TU VACH TUONG DOI (cho den su co PCEX): " (kb:dblk-opt "CabD")))
  (princ (strcat "\n  Block BINH CHUA CHAY (cho PCBINH): " (kb:dblk "ExtBlk")))
  (princ (strcat "\n  Layer TRU (tuy chon): " (kb:dlay "Col" T)))
  (princ (strcat "\n  Layer DUONG THOAT NAN (tuy chon, cho den exit mui ten): " (kb:dlay "ExitPath" T)))
  (princ (strcat "\n  Block DEN EXIT MUI TEN (can khi co layer DUONG THOAT NAN): " (kb:dblk-opt "ExArr")))
  (princ (strcat "\n  Block DEN EXIT 2 MUI TEN (can khi co layer DUONG THOAT NAN): " (kb:dblk-opt "Ex2Arr")))
  (princ "\n(Layer NHON / DAM / DINH MAI / ONG CHINH / DAY BAO / TU VACH TUONG la tuy chon.)")
  ;; ---- SPRINKLER ISO (SPISO): khoa Registry rieng IsoBlkA (+ tuy chon IsoSrcUp / IsoSrcDn)
  (princ "\n--- SPRINKLER ISO (SPISO - chi co khi dang dung loai NHA XUONG / KHO) ---")
  (foreach it '(("IsoBlkA" "BDEF"  "Block DAU PHUN ISO (A)")
                ("IsoVis"  "ISOVIS" "Visibility block A (state HUONG LEN / HUONG XUONG)")
                ("IsoSrc"  "ISOSRC" "Visibility block dau phun NGUON (tuy chon)"))
    (princ (strcat "\n  " (caddr it) ": " (cond ((rb:chkitem it)) (T "OK")))))
  (princ (strcat "\n  Block DAU PHUN nguon HUONG LEN / XUONG (SPISO): xem 2 muc BlkUp / BlkDn o tren (can it nhat 1 loai)"))
  (princ (strcat "\n  Block ISO (A) hien khai bao: " (kb:isodblk "IsoBlkA")))
  (princ "\n  State A HUONG LEN / HUONG XUONG: tu doc tu block A (khong can khai bao)")
  (princ (strcat "\n  Thong so ve ISO (lenh SPISOSET): " (if (rb:regr "IsoSet") "da khai bao" "CHUA KHAI BAO - se tu mo bang khi chay SPISO lan dau")))
  (princ (strcat "\n  State nguon LEN / XUONG (tuy chon): " (kb:isodstr "IsoSrcUp" T) " / " (kb:isodstr "IsoSrcDn" T)))
  (princ)
)


(rb:modreg "KHAIBAO")

;; ================== NAP CA 3 FILE / CHON LOAI CONG TRINH ==================
;; Nap MOT LAN ca 3 file (PC_Shared + PC_Xuong + PC_CongCong). Moi file loai khi nap xong tu "chup" bo ham
;; cua minh (pc:snap). pc:use chi HOAN DOI bo ham da chup -> tuc thi, khong doc lai file.
;;   *pc:fn*   = ((kind . ((ham . gia-tri) ...)) ...)     *pc:kind* = loai DANG DUNG ("XUONG" | "CONGCONG" | nil)
(if (null *pc:fn*) (setq *pc:fn* nil))
(if (null *pc:fnall*) (setq *pc:fnall* nil))
(if (null *pc:kind*) (setq *pc:kind* nil))

;; lenh gom ten voi file loai: chua nap loai nao thi chi bao "Chay PCLOAD truoc"
(defun pc:needkind ()
  (princ "\nChay PCLOAD truoc (chua nap file loai cong trinh).")
  (princ)
)
(if (null *pc:kind*)   ; da co loai dang dung thi KHONG de khung rong len lenh that
  (progn
    (defun c:PCCC () (pc:needkind))
    (defun c:PCBC () (pc:needkind))
    (defun c:PCEX () (pc:needkind))
    (defun c:PCDIM () (pc:needkind))
    (defun c:RAIBEAM () (pc:needkind))
    (defun c:RAIBEAMTEST () (pc:needkind))
    (defun c:PCEXFLIP () (pc:needkind))
    (defun c:PCSPKSWAP () (pc:needkind))
    (defun c:PCNESTCLEAN () (pc:needkind))
  )
)
;; file loai goi o cuoi file cua no: luu bo ham vua dinh nghia (names = danh sach ten ham cua file)
(defun pc:snap (kind names / s)
  (setq *pc:fn* (cons (cons kind (mapcar '(lambda (s) (cons s (eval s))) names))
                      (vl-remove-if '(lambda (p) (= (car p) kind)) *pc:fn*)))
  (foreach s names (if (not (member s *pc:fnall*)) (setq *pc:fnall* (cons s *pc:fnall*))))
  T
)
(defun pc:kindfile (kind) (if (= kind "CONGCONG") "PC_CongCong.lsp" "PC_Xuong.lsp"))
(defun pc:loaddir ( / f)
  (cond (*rb:dir* *rb:dir*)
        ((setq f (findfile "PC_Shared.lsp")) (strcat (vl-filename-directory f) "/"))
        (T nil)))
;; nap cac file loai chua nap (force = T: nap lai ca hai). Loai dang dung duoc khoi phuc sau khi nap.
(defun pc:loadall (force / dir k r)
  (setq dir (pc:loaddir))
  (setq *pc:noauto* T)
  (foreach k '("XUONG" "CONGCONG")
    (if (or force (null (assoc k *pc:fn*)))
      (progn
        (setq r (vl-catch-all-apply 'load (list (if dir (strcat dir (pc:kindfile k)) (pc:kindfile k)))))
        (if (vl-catch-all-error-p r)
          (princ (strcat "\n[PC] LOI nap " (pc:kindfile k) " (module: " (cond (*pc:loading*) (T "?")) "): "
                         (vl-catch-all-error-message r)))))))
  (setq *pc:noauto* nil)
  (setq *pc:loading* nil)
  (if *pc:kind* (pc:use *pc:kind*))      ; khoi phuc loai dang dung (nap file khac ghi de ten ham)
  (and (assoc "XUONG" *pc:fn*) (assoc "CONGCONG" *pc:fn*) T)
)
;; CHON LOAI: hoan doi toan bo ham sang bo cua loai `kind`; ham RIENG cua loai kia bi go (nil)
(defun pc:use (kind / tbl chg s)
  (if (null (assoc kind *pc:fn*)) (pc:loadall nil))   ; chua nap file loai nay thi nap
  (setq tbl (cdr (assoc kind *pc:fn*)))
  (if (null tbl)
    (progn (princ (strcat "\n[PC] Chua nap duoc file loai " kind " - kiem tra " (pc:kindfile kind) " roi chay PCLOAD.")) nil)
    (progn
      (setq chg (/= *pc:kind* kind))
      (foreach s *pc:fnall* (set s (cdr (assoc s tbl))))
      (setq *pc:kind* kind
            *wr:pub* (if (= kind "CONGCONG") "1" "0"))
      (if chg   ; doi loai: don trang thai con sot cua loai truoc
        (setq *rb:rooms* nil *rz:hallz* nil *rz:axpend* nil *rz:axdone* nil *rz:axheads* nil
              *pcd:beamtop* nil *pcd:usewin* nil *pc:pubhall* nil
              *wr:pused* nil *wr:pall* nil *wr:pbad* 0))
      T)))
(defun c:PCLOAD ()            ; nap lai ca 3 file (giu loai dang dung, mac dinh Xuong)
  (pc:loadall T)
  (pc:use (cond (*pc:kind*) (T "XUONG")))
  (princ (strcat "\n[PC] Dang dung loai: " (cond (*pc:kind*) (T "(chua)"))))
  (princ)
)
(defun c:PCLOAI ( / k d)      ; chon loai cong trinh de chay
  (setq d (if (= *pc:kind* "CONGCONG") "Congcong" "Xuong"))
  (initget "Xuong Congcong")
  (setq k (getkword (strcat "\nLoai cong trinh [Xuong/Congcong] <" d ">: ")))
  (if (null k) (setq k d))
  (if (pc:use (if (= k "Congcong") "CONGCONG" "XUONG"))
    (princ (strcat "\n[PC] Dang dung loai: " (if (= *pc:kind* "CONGCONG") "NHA CONG CONG" "NHA XUONG / KHO"))))
  (princ)
)
(defun c:PCXUONG ()    (if (pc:use "XUONG")    (princ "\n[PC] Dang dung loai: NHA XUONG / KHO")) (princ))
(defun c:PCCONGCONG () (if (pc:use "CONGCONG") (princ "\n[PC] Dang dung loai: NHA CONG CONG")) (princ))
(setq *pc:shared* T)
(setq *pc:loading* nil)
(princ "\n[PC] Da nap PC_Shared. Lenh: PCKHAIBAO | PCKTRA | PCTYLE | PCLOAD | PCLOAI | PCXUONG | PCCONGCONG | PCTHUVIEN | PCTVKTRA | PCTVNAP | PCTVXUAT")
;; nap luon 2 file loai (tru khi PC_Shared dang duoc nap tu chinh file loai de lay Shared)
(if (null *pc:noauto*)
  (progn (pc:loadall nil) (if (null *pc:kind*) (pc:use "XUONG"))))
(princ)
;;;@@@ END MODULE PC_Shared @@@
