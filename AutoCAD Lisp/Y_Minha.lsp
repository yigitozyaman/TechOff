;;; ============================================================================
;;; Y_MINHA - AutoCAD LT 2024+ / AutoCAD Minha & Dograma Metraj Sistemi (v1)
;;; Y_MAHALLISTE ile SINIR_ID Uzerinden Tam Entegre
;;; ============================================================================
;;; Tek Komut: Y_MINHA
;;;   - Minha Katalogu       : Kod, Tanim, En (m), Boy (m) tanimlama & DWG'ye
;;;                            kalici kayit (katalog guncellenince tum bloklar
;;;                            otomatik senkronize olur)
;;;   - + Minha Yerlestir    : Tanimli minhalardan secip cizimde tikla; yalnizca
;;;                            minha kodu (K1, CK02, P1...) iz birakir ve hedef
;;;                            layerdaki en yakin kapali polylinenin SINIR_ID'si
;;;                            ile otomatik eslesir
;;;   - Kopyalama            : Secilen minha bloklarini canli onizlemeyle yeni
;;;                            kata kopyalar ve yeni sinirlara oto-baglar
;;;   - Duzenle              : Secilen minha bloklarinin kodunu veya olcegini
;;;                            topluca degistirir (on secim destekli)
;;;   - Sinir Bagla          : Secilen minha bloklarini en yakin sinira oto-baglar
;;;                            (tek blokta elle sinir secme secenegiyle)
;;;   - Kontrol / Guncelle   : Katalog olculerini tum bloklara isler, silinmis
;;;                            sinirlari kirmizi renkle tespit eder
;;;   - Ozet Rapor           : Cizimdeki toplam minha adet ve m2 ozetini gosterir
;;;   - CSV Aktar (Excel)    : Dogrudan DWG klasorune SINIR_ID bazli gruplu
;;;                            (ADET toplamli) CSV kaydeder:
;;;                            SINIR_ID;MINHA_KODU;MINHA_TANIMI;ADET;EN_M;BOY_M;TOPLAM_ALAN_M2
;;; ============================================================================

(vl-load-com)

;; --- Oturum Hafizasi ---
(if (not *mn_catalog*)  (setq *mn_catalog*  '())) ; ((kod tanim en boy) ...)
(if (not *mn_cur_kod*)  (setq *mn_cur_kod*  ""))
(if (not *mn_olcek*)    (setq *mn_olcek*    1.0))
(if (not *mn_src_lay*)
  (setq *mn_src_lay*
    (if (and (boundp '*ml_src_lay*) *ml_src_lay* (/= *ml_src_lay* ""))
      *ml_src_lay*
      "_MAHAL_SINIR"
    )
  )
)
(if (not *mn_undo_stack*) (setq *mn_undo_stack* '()))

;; --- Sabitler ---
(setq *mn_lay_tag*    "_MAHAL_MINHA")
(setq *mn_blk_name*   "MINHA_TAG_V1")
(setq *mn_mahal_blk*  "MAHAL_TAG_V3")
(setq *mn_dict_key*   "Y_MINHA_KATALOG_V1")
(setq *mn_max_dist*   150.0) ; Dis tiklamada uyari esigi (cm)

;; --- Aktif DCL & Katalog Durumu ---
(setq *mn_active_dcl_id*   nil)
(setq *mn_active_dcl_path* nil)
(setq *mn_cat_dirty*       nil)
(setq *mn_dlg_sel_idx*     0)

(defun mn:cleanup-dcl ()
  (if (and *mn_active_dcl_id* (>= *mn_active_dcl_id* 0))
    (progn
      (unload_dialog *mn_active_dcl_id*)
      (setq *mn_active_dcl_id* nil)
    )
  )
  (if (and *mn_active_dcl_path* (findfile *mn_active_dcl_path*))
    (progn
      (vl-file-delete *mn_active_dcl_path*)
      (setq *mn_active_dcl_path* nil)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; METIN, SAYI VE SIRALAMA YARDIMCILARI
;;; ----------------------------------------------------------------------------

(defun mn:trim (str)
  (if (null str) "" (vl-string-trim " \t\r\n" str))
)

(defun mn:replace-char (str oldc newc / out i ch)
  (setq out "" i 1)
  (while (<= i (strlen str))
    (setq ch (substr str i 1))
    (if (= ch oldc)
      (setq out (strcat out newc))
      (setq out (strcat out ch))
    )
    (setq i (1+ i))
  )
  out
)

(defun mn:digit-p (ch)
  (and ch (= (strlen ch) 1) (>= (ascii ch) 48) (<= (ascii ch) 57))
)

(defun mn:fmt-num (val)
  (mn:replace-char (rtos (float val) 2 2) "." ",")
)

(defun mn:str->num-strict (str / clean i ch ok dotSeen hasDigit)
  (setq clean (mn:trim (mn:replace-char (if str str "") "," ".")))
  (if (= clean "")
    nil
    (progn
      (setq i 1 ok T dotSeen nil hasDigit nil)
      (while (and ok (<= i (strlen clean)))
        (setq ch (substr clean i 1))
        (cond
          ((mn:digit-p ch) (setq hasDigit T))
          ((and (= ch ".") (not dotSeen)) (setq dotSeen T))
          (T (setq ok nil))
        )
        (setq i (1+ i))
      )
      (if (and ok hasDigit) (atof clean) nil)
    )
  )
)

(defun mn:str->num (str / n)
  (setq n (mn:str->num-strict str))
  (if n n 0.0)
)

(defun mn:split-trailing-num (str / s len i)
  (setq s (mn:trim (if str str "")))
  (setq len (strlen s) i len)
  (while (and (> i 0) (mn:digit-p (substr s i 1)))
    (setq i (1- i))
  )
  (cons (substr s 1 i) (substr s (1+ i)))
)

(defun mn:nat-less-p (a b / sa sb pa pb na nb)
  (setq sa (strcase (if a a ""))
        sb (strcase (if b b "")))
  (setq pa (mn:split-trailing-num sa)
        pb (mn:split-trailing-num sb))
  (cond
    ((/= (car pa) (car pb)) (< (car pa) (car pb)))
    ((and (/= (cdr pa) "") (/= (cdr pb) ""))
      (setq na (atoi (cdr pa))
            nb (atoi (cdr pb)))
      (if (/= na nb) (< na nb) (< sa sb))
    )
    (T (< sa sb))
  )
)

(defun mn:split-char (str delim / pos res cur)
  (setq res '() cur (if str str ""))
  (while (setq pos (vl-string-position (ascii delim) cur))
    (setq res (cons (substr cur 1 pos) res))
    (setq cur (substr cur (+ pos 2)))
  )
  (reverse (cons cur res))
)

(defun mn:csv-clean (str / s)
  (if (null str)
    ""
    (progn
      (setq s (mn:replace-char str ";" ","))
      (setq s (mn:replace-char s "|" "/"))
      (setq s (mn:replace-char s "\r" " "))
      (mn:replace-char s "\n" " ")
    )
  )
)

(defun mn:pad-right (str len / s)
  (setq s (if str str ""))
  (while (< (strlen s) len)
    (setq s (strcat s " "))
  )
  s
)

;;; ----------------------------------------------------------------------------
;;; KATALOG YONETIMI & DWG ICI KALICI KAYIT (NAMEDOBJDICT XRECORD)
;;; ----------------------------------------------------------------------------

(defun mn:cat-find (kod / k found item)
  (setq k (strcase (mn:trim (if kod kod ""))) found nil)
  (foreach item *mn_catalog*
    (if (and (not found) (= (strcase (nth 0 item)) k))
      (setq found item)
    )
  )
  found
)

(defun mn:cat-index (kod / k idx found item)
  (setq k (strcase (mn:trim (if kod kod ""))) idx 0 found nil)
  (foreach item *mn_catalog*
    (if (and (not found) (= (strcase (nth 0 item)) k))
      (setq found idx)
    )
    (setq idx (1+ idx))
  )
  found
)

(defun mn:cat-sort (lst)
  (vl-sort lst '(lambda (a b) (mn:nat-less-p (nth 0 a) (nth 0 b))))
)

(defun mn:cat-upsert (kod tanim en boy / k tClean newItem oldItem)
  (setq k      (strcase (mn:trim kod))
        tClean (mn:replace-char (mn:trim tanim) "|" "/"))
  (setq newItem (list k tClean (float en) (float boy)))
  (setq oldItem (mn:cat-find k))
  (if oldItem
    (setq *mn_catalog* (subst newItem oldItem *mn_catalog*))
    (setq *mn_catalog* (cons newItem *mn_catalog*))
  )
  (setq *mn_catalog* (mn:cat-sort *mn_catalog*))
  (setq *mn_cur_kod* k)
  (setq *mn_cat_dirty* T)
  newItem
)

(defun mn:cat-remove (kod / k)
  (setq k (strcase (mn:trim kod)))
  (setq *mn_catalog*
    (vl-remove-if '(lambda (it) (= (strcase (nth 0 it)) k)) *mn_catalog*)
  )
  (if (= (strcase *mn_cur_kod*) k)
    (setq *mn_cur_kod* (if *mn_catalog* (nth 0 (car *mn_catalog*)) ""))
  )
  (setq *mn_cat_dirty* T)
)

(defun mn:format-cat-row (item / kod tanim en boy alan)
  (setq kod   (nth 0 item)
        tanim (nth 1 item)
        en    (nth 2 item)
        boy   (nth 3 item)
        alan  (* en boy))
  (strcat
    (mn:pad-right kod 8) " | "
    (mn:fmt-num en) "x" (mn:fmt-num boy) " (" (mn:fmt-num alan) " m2)"
    (if (/= tanim "") (strcat " - " tanim) "")
  )
)

(defun mn:load-catalog-from-dwg (/ xrec ed item parts kod tanim en boy loaded ss i ent atts)
  ;; 1. DWG Named Object Dictionary XRECORD icinden oku
  (setq loaded '())
  (setq xrec (vl-catch-all-apply 'dictsearch (list (namedobjdict) *mn_dict_key*)))
  (if (and xrec (not (vl-catch-all-error-p xrec)))
    (progn
      (foreach item xrec
        (if (= (car item) 1)
          (progn
            (setq parts (mn:split-char (cdr item) "|"))
            (if (>= (length parts) 4)
              (progn
                (setq kod   (strcase (mn:trim (nth 0 parts)))
                      tanim (mn:trim (nth 1 parts))
                      en    (atof (mn:replace-char (nth 2 parts) "," "."))
                      boy   (atof (mn:replace-char (nth 3 parts) "," ".")))
                (if (and (/= kod "") (> en 0.0) (> boy 0.0))
                  (setq loaded (cons (list kod tanim en boy) loaded))
                )
              )
            )
          )
        )
      )
    )
  )
  (if loaded
    (setq *mn_catalog* (mn:cat-sort loaded))
  )

  ;; 2. Cizimdeki mevcut MINHA_TAG_V1 bloklarindan katalogda eksik kod varsa kurtar
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent  (ssname ss i))
        (setq atts (mn:get-atts ent))
        (setq kod   (strcase (mn:trim (if (cdr (assoc "MINHA_KODU" atts)) (cdr (assoc "MINHA_KODU" atts)) ""))))
        (setq tanim (mn:trim (if (cdr (assoc "MINHA_TANIM" atts)) (cdr (assoc "MINHA_TANIM" atts)) "")))
        (setq en    (mn:str->num (cdr (assoc "EN" atts))))
        (setq boy   (mn:str->num (cdr (assoc "BOY" atts))))
        (if (and (/= kod "") (> en 0.0) (> boy 0.0) (not (mn:cat-find kod)))
          (setq *mn_catalog* (mn:cat-sort (cons (list kod tanim en boy) *mn_catalog*)))
        )
        (setq i (1+ i))
      )
    )
  )

  (if (and (or (= *mn_cur_kod* "") (not (mn:cat-find *mn_cur_kod*))) *mn_catalog*)
    (setq *mn_cur_kod* (nth 0 (car *mn_catalog*)))
  )
  (setq *mn_cat_dirty* nil)
)

(defun mn:save-catalog-to-dwg (/ xdata item xent)
  ;; Katalogu DWG icindeki Named Object Dictionary'ye kalici olarak yazar
  (vl-catch-all-apply 'dictremove (list (namedobjdict) *mn_dict_key*))
  (setq xdata (list '(0 . "XRECORD") '(100 . "AcDbXrecord")))
  (foreach item *mn_catalog*
    (setq xdata
      (append xdata
        (list
          (cons 1
            (strcat
              (nth 0 item) "|"
              (mn:replace-char (nth 1 item) "|" "/") "|"
              (rtos (float (nth 2 item)) 2 4) "|"
              (rtos (float (nth 3 item)) 2 4)
            )
          )
        )
      )
    )
  )
  (setq xent (vl-catch-all-apply 'entmakex (list xdata)))
  (if (and xent (not (vl-catch-all-error-p xent)))
    (vl-catch-all-apply 'dictadd (list (namedobjdict) *mn_dict_key* xent))
  )
  (setq *mn_cat_dirty* nil)
)

(defun mn:sync-blocks-with-catalog (/ ss i ent kod catItem updCnt)
  ;; Cizimdeki tum MINHA_TAG_V1 bloklarini guncel katalog tanim/en/boy degerleriyle esitler
  (setq updCnt 0)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq kod (mn:get-att ent "MINHA_KODU"))
        (if (and kod (setq catItem (mn:cat-find kod)))
          (if (mn:set-atts ent
                (list
                  (cons "MINHA_KODU"  (nth 0 catItem))
                  (cons "MINHA_TANIM" (nth 1 catItem))
                  (cons "EN"          (mn:fmt-num (nth 2 catItem)))
                  (cons "BOY"         (mn:fmt-num (nth 3 catItem)))
                )
              )
            (setq updCnt (1+ updCnt))
          )
        )
        (setq i (1+ i))
      )
    )
  )
  updCnt
)

(defun mn:commit-catalog-if-dirty ()
  (if *mn_cat_dirty*
    (progn
      (mn:save-catalog-to-dwg)
      (mn:sync-blocks-with-catalog)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; KATMAN, MINHA_TAG_V1 BLOK TANIMI VE HIZLI ATTRIBUTE ISLEMLERI
;;; ----------------------------------------------------------------------------

(defun mn:ensure-layer (name col)
  (if (not (tblsearch "LAYER" name))
    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 name)
        '(70 . 0)
        (cons 62 col)
        '(6 . "Continuous")
      )
    )
  )
)

(defun mn:make-attdef (tag promptStr defVal pt hgt flags col)
  (entmake
    (list
      '(0 . "ATTDEF")
      '(100 . "AcDbEntity")
      '(8 . "0")
      (cons 62 col)
      '(100 . "AcDbText")
      (cons 10 pt)
      (cons 40 hgt)
      (cons 1 defVal)
      '(72 . 1)
      (cons 11 pt)
      '(100 . "AcDbAttributeDefinition")
      (cons 3 promptStr)
      (cons 2 tag)
      (cons 70 flags)
      '(74 . 2)
    )
  )
)

(defun mn:ensure-block ()
  (mn:ensure-layer *mn_lay_tag* 3) ; Yesil (Cyan mahal etiketi ve Magenta sinirdan net ayrilir)
  (if (not (tblsearch "BLOCK" *mn_blk_name*))
    (progn
      (entmake
        (list
          '(0 . "BLOCK")
          '(100 . "AcDbEntity")
          '(8 . "0")
          '(100 . "AcDbBlockBegin")
          (cons 2 *mn_blk_name*)
          '(70 . 2)
          '(10 0.0 0.0 0.0)
        )
      )
      ;; Ekranda YALNIZCA Minha Kodu (orn: K1, CK02, P1) gorunur!
      (mn:make-attdef "MINHA_KODU"  "Minha Kodu:"   "K1"   '(0.0 0.0 0.0) 14.0 0 256)

      ;; Arka planda gizli alanlar
      (mn:make-attdef "MINHA_TANIM" "Minha Tanimi:" ""     '(0.0 0.0 0.0) 5.0 1 256)
      (mn:make-attdef "EN"          "En (m):"       "0,90" '(0.0 0.0 0.0) 5.0 1 256)
      (mn:make-attdef "BOY"         "Boy (m):"      "2,10" '(0.0 0.0 0.0) 5.0 1 256)
      (mn:make-attdef "SINIR_ID"    "Sinir ID:"     ""     '(0.0 0.0 0.0) 5.0 1 256)
      (mn:make-attdef "SERIAL_ID"   "Serial ID:"    "1"    '(0.0 0.0 0.0) 5.0 1 256)

      (entmake '((0 . "ENDBLK") (100 . "AcDbBlockEnd")))
    )
  )
)

(defun mn:make-attrib-ent (tag val basePt hgt scl flags col)
  (entmake
    (list
      '(0 . "ATTRIB")
      '(100 . "AcDbEntity")
      (cons 8 *mn_lay_tag*)
      (cons 62 col)
      '(100 . "AcDbText")
      (cons 10 basePt)
      (cons 40 (* hgt scl))
      (cons 1 val)
      '(72 . 1)
      (cons 11 basePt)
      '(100 . "AcDbAttribute")
      (cons 2 tag)
      (cons 70 flags)
      '(74 . 2)
    )
  )
)

(defun mn:insert-tag (ptWcs scl kod tanim enStr boyStr sinirId serialStr / p blk)
  (setq p (list (car ptWcs) (cadr ptWcs) 0.0))
  (entmake
    (list
      '(0 . "INSERT")
      '(100 . "AcDbEntity")
      (cons 8 *mn_lay_tag*)
      '(100 . "AcDbBlockReference")
      '(66 . 1)
      (cons 2 *mn_blk_name*)
      (cons 10 p)
      (cons 41 scl)
      (cons 42 scl)
      (cons 43 scl)
      '(50 . 0.0)
    )
  )
  ;; Gorunur tek iz: Minha Kodu (ByBlock renk -> blok rengi kirmizi yapilirsa yazi da kirmizi yanar!)
  (mn:make-attrib-ent "MINHA_KODU"  kod       p 14.0 scl 0 0)
  ;; Gizli veriler
  (mn:make-attrib-ent "MINHA_TANIM" tanim     p  5.0 scl 1 256)
  (mn:make-attrib-ent "EN"          enStr     p  5.0 scl 1 256)
  (mn:make-attrib-ent "BOY"         boyStr    p  5.0 scl 1 256)
  (mn:make-attrib-ent "SINIR_ID"    sinirId   p  5.0 scl 1 256)
  (mn:make-attrib-ent "SERIAL_ID"   serialStr p  5.0 scl 1 256)

  (entmake '((0 . "SEQEND")))
  (setq blk (entlast))
  (if blk (entupd blk))
  blk
)

(defun mn:get-att (blkEnt tag / e ed found)
  (setq tag (strcase tag) e (entnext blkEnt) found nil)
  (while (and e (not found) (setq ed (entget e)) (/= (cdr (assoc 0 ed)) "SEQEND"))
    (if (and (= (cdr (assoc 0 ed)) "ATTRIB") (= (strcase (cdr (assoc 2 ed))) tag))
      (setq found (cdr (assoc 1 ed)))
    )
    (setq e (entnext e))
  )
  found
)

(defun mn:get-atts (blkEnt / e ed res)
  (setq res '() e (entnext blkEnt))
  (while (and e (setq ed (entget e)) (/= (cdr (assoc 0 ed)) "SEQEND"))
    (if (= (cdr (assoc 0 ed)) "ATTRIB")
      (setq res (cons (cons (strcase (cdr (assoc 2 ed))) (cdr (assoc 1 ed))) res))
    )
    (setq e (entnext e))
  )
  res
)

(defun mn:set-atts (blkEnt pairs / e ed tag pair changed)
  (setq e (entnext blkEnt) changed nil)
  (while (and e (setq ed (entget e)) (/= (cdr (assoc 0 ed)) "SEQEND"))
    (if (= (cdr (assoc 0 ed)) "ATTRIB")
      (progn
        (setq tag  (strcase (cdr (assoc 2 ed))))
        (setq pair (assoc tag pairs))
        (if (and pair (/= (cdr (assoc 1 ed)) (cdr pair)))
          (progn
            (entmod (subst (cons 1 (cdr pair)) (assoc 1 ed) ed))
            (setq changed T)
          )
        )
      )
    )
    (setq e (entnext e))
  )
  (if changed (entupd blkEnt))
  changed
)

(defun mn:rescale-blk (blkEnt newScl / ed oldScl ratio basePt e attEd p10 p11 new10 new11 newH)
  (setq ed (entget blkEnt))
  (setq oldScl (abs (cdr (assoc 41 ed))))
  (if (and (> oldScl 0.0001) (> newScl 0.0001) (> (abs (- newScl oldScl)) 0.0001))
    (progn
      (setq ratio  (/ newScl oldScl))
      (setq basePt (cdr (assoc 10 ed)))
      (setq ed (subst (cons 41 newScl) (assoc 41 ed) ed))
      (setq ed (subst (cons 42 newScl) (assoc 42 ed) ed))
      (setq ed (subst (cons 43 newScl) (assoc 43 ed) ed))
      (entmod ed)

      (setq e (entnext blkEnt))
      (while (and e (setq attEd (entget e)) (/= (cdr (assoc 0 attEd)) "SEQEND"))
        (if (= (cdr (assoc 0 attEd)) "ATTRIB")
          (progn
            (setq p10 (cdr (assoc 10 attEd)))
            (setq new10 (list (+ (car basePt)   (* (- (car p10)   (car basePt))   ratio))
                              (+ (cadr basePt)  (* (- (cadr p10)  (cadr basePt))  ratio))
                              (+ (caddr basePt) (* (- (caddr p10) (caddr basePt)) ratio))))
            (setq attEd (subst (cons 10 new10) (assoc 10 attEd) attEd))
            (if (assoc 11 attEd)
              (progn
                (setq p11 (cdr (assoc 11 attEd)))
                (setq new11 (list (+ (car basePt)   (* (- (car p11)   (car basePt))   ratio))
                                  (+ (cadr basePt)  (* (- (cadr p11)  (cadr basePt))  ratio))
                                  (+ (caddr basePt) (* (- (caddr p11) (caddr basePt)) ratio))))
                (setq attEd (subst (cons 11 new11) (assoc 11 attEd) attEd))
              )
            )
            (setq newH (* (cdr (assoc 40 attEd)) ratio))
            (setq attEd (subst (cons 40 newH) (assoc 40 attEd) attEd))
            (entmod attEd)
          )
        )
        (setq e (entnext e))
      )
      (entupd blkEnt)
    )
  )
)

(defun mn:set-blk-color (blkEnt col / ed curCol)
  (setq ed (entget blkEnt))
  (setq curCol (cdr (assoc 62 ed)))
  (cond
    ((and (= col 256) (or (null curCol) (= curCol 256))) nil)
    ((and curCol (= curCol col)) nil)
    (T
      (if (assoc 62 ed)
        (entmod (subst (cons 62 col) (assoc 62 ed) ed))
        (entmod (append ed (list (cons 62 col))))
      )
      (entupd blkEnt)
      T
    )
  )
)

(defun mn:is-minha-blk (ent / ed)
  (and ent
       (setq ed (entget ent))
       (= (cdr (assoc 0 ed)) "INSERT")
       (= (strcase (cdr (assoc 2 ed))) *mn_blk_name*)
  )
)

(defun mn:pick-layer-from-dwg (/ ent)
  (setvar "ERRNO" 0)
  (setq ent (car (entsel "\nMahal sinir Polyline layerindan bir cizgi secin (Iptal: ENTER): ")))
  (if ent
    (progn
      (setq *mn_src_lay* (cdr (assoc 8 (entget ent))))
      (princ (strcat "\nHedef sinir layeri ayarlandi: " *mn_src_lay*))
    )
    (princ "\nLayer degistirilmedi.")
  )
)

;;; ----------------------------------------------------------------------------
;;; HIZLI GEOMETRI: ICINDEKI VEYA EN YAKIN KAPALI MAHAL SINIRINI BULMA
;;; ----------------------------------------------------------------------------

(defun mn:poly-closed-fast-p (ed / f70 firstPt lastPt cnt item)
  (if (and ed (= (cdr (assoc 0 ed)) "LWPOLYLINE"))
    (progn
      (setq f70 (cdr (assoc 70 ed)))
      (if (and f70 (= 1 (logand 1 f70)))
        T
        (progn
          (setq firstPt nil lastPt nil cnt 0)
          (foreach item ed
            (if (= (car item) 10)
              (progn
                (if (null firstPt) (setq firstPt (cdr item)))
                (setq lastPt (cdr item) cnt (1+ cnt))
              )
            )
          )
          (and (> cnt 2) firstPt lastPt (< (distance firstPt lastPt) 0.05))
        )
      )
    )
    nil
  )
)

(defun mn:pt-in-poly-raw (pt2d pts / px py inside n i j xi yi xj yj)
  (setq px (car pt2d) py (cadr pt2d) inside nil n (length pts))
  (if (>= n 3)
    (progn
      (setq i 0 j (1- n))
      (while (< i n)
        (setq xi (car (nth i pts)) yi (cadr (nth i pts)))
        (setq xj (car (nth j pts)) yj (cadr (nth j pts)))
        (if (and (/= (> yi py) (> yj py))
                 (< px (+ xj (/ (* (- xi xj) (- py yj)) (- yi yj)))))
          (setq inside (not inside))
        )
        (setq j i i (1+ i))
      )
    )
  )
  inside
)

(defun mn:pt-to-bbox-dist (px py minX maxX minY maxY / dx dy)
  (setq dx (cond ((< px minX) (- minX px)) ((> px maxX) (- px maxX)) (T 0.0)))
  (setq dy (cond ((< py minY) (- minY py)) ((> py maxY) (- py maxY)) (T 0.0)))
  (sqrt (+ (* dx dx) (* dy dy)))
)

(defun mn:pt-to-seg-dist (px py x1 y1 x2 y2 / dx dy len2 tval cx cy)
  (setq dx (- x2 x1) dy (- y2 y1))
  (setq len2 (+ (* dx dx) (* dy dy)))
  (if (< len2 1e-12)
    (sqrt (+ (* (- px x1) (- px x1)) (* (- py y1) (- py y1))))
    (progn
      (setq tval (/ (+ (* (- px x1) dx) (* (- py y1) dy)) len2))
      (cond ((< tval 0.0) (setq tval 0.0)) ((> tval 1.0) (setq tval 1.0)))
      (setq cx (+ x1 (* tval dx))
            cy (+ y1 (* tval dy)))
      (sqrt (+ (* (- px cx) (- px cx)) (* (- py cy) (- py cy))))
    )
  )
)

(defun mn:pt-to-poly-dist-fallback (px py pts / n i j p1 p2 d bestD)
  (setq n (length pts) bestD 1e20 i 0 j (1- n))
  (while (< i n)
    (setq p1 (nth j pts) p2 (nth i pts))
    (setq d (mn:pt-to-seg-dist px py (car p1) (cadr p1) (car p2) (cadr p2)))
    (if (< d bestD) (setq bestD d))
    (setq j i i (1+ i))
  )
  bestD
)

(defun mn:pt-to-poly-dist (ptWcs px py ent pts / cp d)
  ;; Oncelikli: vlax-curve-getClosestPointTo (yay/arc destekli tam mesafe)
  (setq d nil)
  (if (boundp 'vlax-curve-getClosestPointTo)
    (progn
      (setq cp (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list ent ptWcs)))
      (if (and cp (not (vl-catch-all-error-p cp)) (listp cp))
        (setq d (distance (list (car ptWcs) (cadr ptWcs)) (list (car cp) (cadr cp))))
      )
    )
  )
  (if (null d)
    (setq d (mn:pt-to-poly-dist-fallback px py pts))
  )
  d
)

(defun mn:get-poly-area (ent / aCm2)
  (if (and (boundp 'vlax-curve-getArea)
           (numberp (setq aCm2 (vl-catch-all-apply 'vlax-curve-getArea (list ent)))))
    (/ (abs aCm2) 10000.0)
    0.0
  )
)

(defun mn:build-poly-cache (layName / ss i ent ed f70 closedFlag pts ptCnt item
                                      x y minX maxX minY maxY firstPt lastPt
                                      hnd extr stdExtr bboxArea cache)
  ;; Saf DXF entget ile tek geciste onbellek kurar (VLAX cagrisi YAPMAZ -> cok hizli)
  ;; Kayit: (ent hnd pts minX maxX minY maxY stdExtr bboxArea)
  (setq cache '())
  (if (and layName (/= layName ""))
    (progn
      (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") (cons 8 layName))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i))
            (setq ed  (entget ent))
            (setq f70 (cdr (assoc 70 ed)))
            (setq closedFlag (and f70 (= 1 (logand 1 f70))))
            (setq pts '() ptCnt 0 firstPt nil lastPt nil
                  minX nil maxX nil minY nil maxY nil)
            (foreach item ed
              (if (= (car item) 10)
                (progn
                  (setq x (cadr item) y (caddr item))
                  (if (null minX)
                    (setq minX x maxX x minY y maxY y firstPt (list x y))
                    (progn
                      (if (< x minX) (setq minX x))
                      (if (> x maxX) (setq maxX x))
                      (if (< y minY) (setq minY y))
                      (if (> y maxY) (setq maxY y))
                    )
                  )
                  (setq lastPt (list x y))
                  (setq pts (cons lastPt pts))
                  (setq ptCnt (1+ ptCnt))
                )
              )
            )
            (if (and (>= ptCnt 3)
                     (or closedFlag (< (distance firstPt lastPt) 0.05))
                     (> (- maxX minX) 0.1)
                     (> (- maxY minY) 0.1))
              (progn
                (setq hnd      (cdr (assoc 5 ed)))
                (setq extr     (cdr (assoc 210 ed)))
                (setq stdExtr  (or (null extr) (equal extr '(0.0 0.0 1.0) 1e-6)))
                (setq bboxArea (* (- maxX minX) (- maxY minY)))
                (setq cache
                  (cons
                    (list ent hnd (reverse pts) minX maxX minY maxY stdExtr bboxArea)
                    cache
                  )
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  cache
)

(defun mn:find-nearest-poly (ptWcs cache / item ent ptOcs px py
                                           inEnt inHnd inArea aVal
                                           nearEnt nearHnd nearDist dBbox dExact)
  ;; 1. Asama: Nokta bir kapali polylinenin ICINDEYSE en kucuk kapsayan mahali secer (dist=0)
  ;; 2. Asama: Disindaysa (duvar/kapi ustu tiklama) bbox elemesiyle EN YAKIN polylineni secer!
  ;; Dondurur: (ent hnd distCm insideFlag) veya nil
  (setq inEnt nil inHnd nil inArea nil
        nearEnt nil nearHnd nil nearDist 1e20)

  (foreach item cache
    (setq ent (nth 0 item))
    (if (nth 7 item)
      (setq px (car ptWcs) py (cadr ptWcs))
      (progn
        (setq ptOcs (trans ptWcs 0 ent))
        (setq px (car ptOcs) py (cadr ptOcs))
      )
    )
    ;; Icinde mi?
    (if (and (>= px (nth 3 item)) (<= px (nth 4 item))
             (>= py (nth 5 item)) (<= py (nth 6 item)))
      (if (mn:pt-in-poly-raw (list px py) (nth 2 item))
        (progn
          (setq aVal (mn:get-poly-area ent))
          (if (<= aVal 0.0) (setq aVal (nth 8 item)))
          (if (or (null inArea) (< aVal inArea))
            (setq inEnt ent inHnd (nth 1 item) inArea aVal)
          )
        )
      )
    )
    ;; Disardaysa (henuz icinde bulunmadiysa) bbox alt siniri ile en yakin siniri ara
    (if (null inEnt)
      (progn
        (setq dBbox (mn:pt-to-bbox-dist px py (nth 3 item) (nth 4 item) (nth 5 item) (nth 6 item)))
        (if (< dBbox nearDist)
          (progn
            (setq dExact (mn:pt-to-poly-dist ptWcs px py ent (nth 2 item)))
            (if (< dExact nearDist)
              (setq nearEnt ent nearHnd (nth 1 item) nearDist dExact)
            )
          )
        )
      )
    )
  )

  (cond
    (inEnt   (list inEnt   inHnd   0.0      T))
    (nearEnt (list nearEnt nearHnd nearDist nil))
    (T       nil)
  )
)

;;; ----------------------------------------------------------------------------
;;; MAHAL BILGISI OKUMA (Y_MAHALLISTE ENTEGRASYON BILGI HARITASI)
;;; ----------------------------------------------------------------------------

(defun mn:build-mahal-info-map (/ ss i ent atts hnd etk ad kat infoMap)
  ;; Cizimde MAHAL_TAG_V3 bloklari varsa SINIR_ID -> "KAT / ETIKET / MAHAL_AD" haritasi cikarir
  (setq infoMap '())
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_mahal_blk*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent  (ssname ss i))
        (setq atts (mn:get-atts ent))
        (setq hnd  (if (cdr (assoc "SINIR_ID" atts))    (cdr (assoc "SINIR_ID" atts))    ""))
        (if (/= hnd "")
          (progn
            (setq kat (if (cdr (assoc "KAT" atts))         (cdr (assoc "KAT" atts))         ""))
            (setq etk (if (cdr (assoc "GORUNEN_KOD" atts)) (cdr (assoc "GORUNEN_KOD" atts)) ""))
            (setq ad  (if (cdr (assoc "MAHAL_AD" atts))    (cdr (assoc "MAHAL_AD" atts))    ""))
            (setq infoMap
              (cons
                (cons (strcase hnd)
                      (strcat (if (/= kat "") (strcat kat " / ") "")
                              etk
                              (if (/= ad "") (strcat " / " ad) "")))
                infoMap
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  infoMap
)

(defun mn:count-minha-blks (/ ss)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if ss (sslength ss) 0)
)

(defun mn:count-closed-polys (layName / ss i cnt)
  (setq cnt 0)
  (if (and layName (/= layName ""))
    (progn
      (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") (cons 8 layName))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (if (mn:poly-closed-fast-p (entget (ssname ss i)))
              (setq cnt (1+ cnt))
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  cnt
)

(defun mn:next-serial (/ ss i n maxNo)
  (setq maxNo 0)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq n (atoi (if (mn:get-att (ssname ss i) "SERIAL_ID") (mn:get-att (ssname ss i) "SERIAL_ID") "0")))
        (if (> n maxNo) (setq maxNo n))
        (setq i (1+ i))
      )
    )
  )
  (1+ maxNo)
)

;;; ----------------------------------------------------------------------------
;;; DCL PENCERELERI (Ana Minha Katalog & Kontrol Paneli + Duzenle Penceresi)
;;; ----------------------------------------------------------------------------

(defun mn:write-dcl (/ path f)
  (setq path (strcat (getvar "TEMPPREFIX") "y_minha_v1.dcl"))
  (setq f (open path "w"))
  (if (not f)
    nil
    (progn
      ;; 1. ANA PANEL
      (write-line "minha_ana : dialog {" f)
      (write-line "  label = \"Y_MINHA - Minha & Dograma Metraj Kontrol Paneli\";" f)
      (write-line "  : boxed_row { label = \"Durum Ozeti\";" f)
      (write-line "    : text { key = \"stat_lbl\"; value = \"\"; width = 72; }" f)
      (write-line "  }" f)
      (write-line "  : row {" f)
      ;; Sol: Tanimli Minha Listesi
      (write-line "    : boxed_column { label = \"Tanimli Minha Katalogu (Secmek icin tiklayin)\"; width = 38; fixed_width = true;" f)
      (write-line "      : list_box { key = \"cat_list\"; width = 36; height = 9; fixed_width = true; }" f)
      (write-line "    }" f)
      ;; Sag: Yeni Minha Tanimla / Guncelle
      (write-line "    : boxed_column { label = \"Minha Tanimla / Duzenle\"; width = 34; fixed_width = true;" f)
      (write-line "      : edit_box { key = \"k_kod\";   label = \"Minha Kodu:\";    edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"k_tanim\"; label = \"Minha Tanimi:\";  edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"k_en\";    label = \"En (m):\";        edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"k_boy\";   label = \"Boy (m):\";       edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"olcek\";   label = \"Etiket Olcegi:\"; edit_width = 16; }" f)
      (write-line "      : text     { key = \"alan_lbl\"; value = \"Birim Alan: -\"; width = 32; }" f)
      (write-line "      : row {" f)
      (write-line "        : button { key = \"btn_cat_save\"; label = \"Kaydet / Guncelle\"; width = 18; fixed_width = true; }" f)
      (write-line "        : spacer { width = 1; }" f)
      (write-line "        : button { key = \"btn_cat_del\";  label = \"Sil\"; width = 11; fixed_width = true; }" f)
      (write-line "      }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      ;; Hedef Mahal Sinir Layeri
      (write-line "  : boxed_column { label = \"Mahal Sinir Layeri (Y_MAHALLISTE ile ayni)\";" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : edit_box { key = \"srclay\"; label = \"Hedef Layer:\"; edit_width = 34; }" f)
      (write-line "      : button   { key = \"picklay\"; label = \"Cizimden Sec >\"; width = 22; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      ;; Islem Butonlari (3x2 Simetrik Izgara)
      (write-line "  : boxed_column { label = \"Islemler\";" f)
      (write-line "    : row {" f)
      (write-line "      : button { key = \"btn_ekle\";    label = \"+ Minha Yerlestir\"; is_default = true; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_kopyala\"; label = \"Kopyalama\"; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_duzenle\"; label = \"Duzenle (Kod/Olcek)\"; width = 22; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row {" f)
      (write-line "      : button { key = \"btn_bagla\";   label = \"Sinir Bagla\"; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_kontrol\"; label = \"Kontrol / Guncelle\"; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_ozet\";    label = \"Ozet Rapor\"; width = 22; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      ;; Alt Cubuk: Sol Altta Kapat, Sag Altta CSV Aktar
      (write-line "  : row {" f)
      (write-line "    : button { key = \"cancel\";  label = \"Kapat\"; is_cancel = true; width = 22; fixed_width = true; }" f)
      (write-line "    : spacer { width = 1; }" f)
      (write-line "    : button { key = \"btn_csv\"; label = \"CSV Aktar (Excel)\"; width = 22; fixed_width = true; }" f)
      (write-line "  }" f)
      (write-line "}" f)
      (write-line "" f)

      ;; 2. MINHA DUZENLEME PENCERESI (Tekli & Toplu)
      (write-line "minha_duzenle : dialog {" f)
      (write-line "  label = \"Minha Bloklarini Duzenle\";" f)
      (write-line "  : text { key = \"d_info\"; value = \"\"; width = 56; }" f)
      (write-line "  : boxed_column { label = \"Degistirilecek Ozellikler (Yalnizca isaretliler uygulanir)\";" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle     { key = \"chk_kod\"; label = \"Minha Kodu\"; width = 18; fixed_width = true; }" f)
      (write-line "      : popup_list { key = \"pop_kod\"; width = 34; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_olc\"; label = \"Etiket Olcegi\"; width = 18; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"d_olc\"; edit_width = 18; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(orn: 1,00)\"; width = 14; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      (write-line "  : row {" f)
      (write-line "    : button { key = \"cancel\"; label = \"Vazgec\"; is_cancel = true; width = 16; fixed_width = true; }" f)
      (write-line "    : spacer { width = 1; }" f)
      (write-line "    : button { key = \"accept\"; label = \"Uygula\"; is_default = true; width = 16; fixed_width = true; }" f)
      (write-line "  }" f)
      (write-line "}" f)

      (close f)
      path
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; ANA PANEL CANLI LISTE & FORM YARDIMCILARI
;;; ----------------------------------------------------------------------------

(defun mn:dlg-update-alan (/ nEn nBoy)
  (setq nEn  (mn:str->num-strict (get_tile "k_en")))
  (setq nBoy (mn:str->num-strict (get_tile "k_boy")))
  (if (and nEn nBoy (> nEn 0.0) (> nBoy 0.0))
    (set_tile "alan_lbl" (strcat "Birim Alan: " (mn:fmt-num (* nEn nBoy)) " m2"))
    (set_tile "alan_lbl" "Birim Alan: -")
  )
)

(defun mn:dlg-fill-fields-from-item (item)
  (if item
    (progn
      (set_tile "k_kod"   (nth 0 item))
      (set_tile "k_tanim" (nth 1 item))
      (set_tile "k_en"    (mn:fmt-num (nth 2 item)))
      (set_tile "k_boy"   (mn:fmt-num (nth 3 item)))
      (mn:dlg-update-alan)
    )
    (progn
      (set_tile "k_kod"   "")
      (set_tile "k_tanim" "")
      (set_tile "k_en"    "")
      (set_tile "k_boy"   "")
      (set_tile "alan_lbl" "Birim Alan: -")
    )
  )
)

(defun mn:dlg-refresh-list (selKod / idx item)
  (start_list "cat_list")
  (foreach item *mn_catalog*
    (add_list (mn:format-cat-row item))
  )
  (end_list)
  (if *mn_catalog*
    (progn
      (setq idx (if (and selKod (/= selKod "")) (mn:cat-index selKod) nil))
      (if (null idx) (setq idx 0))
      (setq *mn_dlg_sel_idx* idx)
      (set_tile "cat_list" (itoa idx))
      (mn:dlg-fill-fields-from-item (nth idx *mn_catalog*))
    )
    (progn
      (setq *mn_dlg_sel_idx* -1)
      (mn:dlg-fill-fields-from-item nil)
    )
  )
)

(defun mn:dlg-on-list-click (valStr / idx item)
  (setq idx (atoi valStr))
  (if (and (>= idx 0) (< idx (length *mn_catalog*)))
    (progn
      (setq *mn_dlg_sel_idx* idx)
      (setq item (nth idx *mn_catalog*))
      (setq *mn_cur_kod* (nth 0 item))
      (mn:dlg-fill-fields-from-item item)
    )
  )
)

(defun mn:dlg-save-item (/ kod tanim sEn sBoy nEn nBoy)
  (setq kod   (strcase (mn:trim (get_tile "k_kod")))
        tanim (mn:trim (get_tile "k_tanim"))
        sEn   (get_tile "k_en")
        sBoy  (get_tile "k_boy"))
  (setq nEn  (mn:str->num-strict sEn))
  (setq nBoy (mn:str->num-strict sBoy))
  (cond
    ((= kod "")
      (alert "Minha Kodu bos birakilamaz (orn: K1, CK02, P1).")
      nil
    )
    ((or (null nEn) (<= nEn 0.0))
      (alert "En degeri 0'dan buyuk gecerli bir sayi olmalidir (orn: 0,90).")
      nil
    )
    ((or (null nBoy) (<= nBoy 0.0))
      (alert "Boy degeri 0'dan buyuk gecerli bir sayi olmalidir (orn: 2,10).")
      nil
    )
    (T
      (mn:cat-upsert kod tanim nEn nBoy)
      (mn:dlg-refresh-list kod)
      T
    )
  )
)

(defun mn:dlg-del-item (/ item kod)
  (if (and (>= *mn_dlg_sel_idx* 0) (< *mn_dlg_sel_idx* (length *mn_catalog*)))
    (progn
      (setq item (nth *mn_dlg_sel_idx* *mn_catalog*))
      (setq kod  (nth 0 item))
      (mn:cat-remove kod)
      (mn:dlg-refresh-list *mn_cur_kod*)
    )
    (alert "Silmek icin listeden bir minha secin.")
  )
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 1: MINHA YERLESTIR (En Yakin Mahal Sinirina Otomatik Eslesme)
;;; ----------------------------------------------------------------------------

(defun mn:pick-code-cli (/ i item inp idx found)
  (if (null *mn_catalog*)
    (princ "\nKatalog bos! Once panelden minha tanimlayin.")
    (progn
      (princ "\n--- Tanimli Minhalar ---")
      (setq i 1)
      (foreach item *mn_catalog*
        (princ (strcat "\n  [" (itoa i) "] " (mn:format-cat-row item)))
        (setq i (1+ i))
      )
      (setq inp (mn:trim (getstring T (strcat "\nSira no veya Minha Kodu girin <" *mn_cur_kod* ">: "))))
      (if (/= inp "")
        (progn
          (setq found (mn:cat-find inp))
          (if (not found)
            (progn
              (setq idx (1- (atoi inp)))
              (if (and (> (atoi inp) 0) (>= idx 0) (< idx (length *mn_catalog*)))
                (setq found (nth idx *mn_catalog*))
              )
            )
          )
          (if found
            (setq *mn_cur_kod* (nth 0 found))
            (princ (strcat "\n[UYARI] '" inp "' katalogda bulunamadi."))
          )
        )
      )
    )
  )
)

(defun mn:run-ekle (/ *error* oldEcho oldLay polyCache mahalMap nextSer loop
                      curItem kod tanim en boy res ptWcs match hnd distCm
                      insideF ans roomInfo newBlk undoItem)
  (setq oldEcho (getvar "CMDECHO"))
  (setq oldLay  (getvar "CLAYER"))
  (defun *error* (msg)
    (if oldLay  (setvar "CLAYER"  oldLay))
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (mn:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (if (null *mn_catalog*)
    (alert "Once en az bir minha tanimlayin (orn: K1, En: 0,90, Boy: 2,10).")
    (progn
      (setq polyCache (mn:build-poly-cache *mn_src_lay*))
      (setq mahalMap  (mn:build-mahal-info-map))
      (setq nextSer   (mn:next-serial))

      (if (null polyCache)
        (princ (strcat "\n[UYARI] '" *mn_src_lay* "' layerinda kapali Polyline gorunmuyor! [L] ile dogru layeri secin."))
      )

      (setq loop T)
      (while loop
        (setq curItem (mn:cat-find *mn_cur_kod*))
        (if (null curItem)
          (setq curItem (car *mn_catalog*) *mn_cur_kod* (nth 0 curItem))
        )
        (setq kod   (nth 0 curItem)
              tanim (nth 1 curItem)
              en    (nth 2 curItem)
              boy   (nth 3 curItem))

        (princ
          (strcat
            "\n[MINHA] Kod:" kod
            " (" (mn:fmt-num en) "x" (mn:fmt-num boy) " = " (mn:fmt-num (* en boy)) " m2)"
            (if (/= tanim "") (strcat " | " tanim) "")
            " | Layer:" *mn_src_lay*
          )
        )
        (initget "KodSec GeriAl Layer Panel")
        (setq res (getpoint "\nMinha izi birakilacak noktayi tikla veya [KodSec/GeriAl/Layer/Panel]: "))

        (cond
          ((or (null res) (= res "Panel"))
            (setq loop nil)
          )
          ((= res "KodSec")
            (mn:pick-code-cli)
          )
          ((= res "Layer")
            (mn:pick-layer-from-dwg)
            (setq polyCache (mn:build-poly-cache *mn_src_lay*))
          )
          ((= res "GeriAl")
            (if (null *mn_undo_stack*)
              (princ "\nGeri alinacak son islem yok.")
              (progn
                (setq undoItem (car *mn_undo_stack*))
                (setq *mn_undo_stack* (cdr *mn_undo_stack*))
                (if (and undoItem (entget undoItem))
                  (entdel undoItem)
                )
                (setq nextSer (mn:next-serial))
                (princ "\n<- Son minha izi geri alindi.")
              )
            )
          )
          ;; --- MINHA IZI YERLESTIR & EN YAKIN SINIR_ID ESLESTIR ---
          (T
            (if (null polyCache)
              (princ (strcat "\n[UYARI] '" *mn_src_lay* "' layerinda kapali sinir yok! [L] ile layer secin."))
              (progn
                (setq ptWcs (trans res 1 0))
                (setq match (mn:find-nearest-poly ptWcs polyCache))
                (if (not match)
                  (princ (strcat "\n[UYARI] '" *mn_src_lay* "' layerinda eslesecek sinir bulunamadi."))
                  (progn
                    (setq hnd     (nth 1 match)
                          distCm  (nth 2 match)
                          insideF (nth 3 match)
                          ans     "Evet")

                    ;; Cok uzak bosluga tiklandiysa kullaniciyi uyar
                    (if (and (not insideF) (> distCm *mn_max_dist*))
                      (progn
                        (princ (strcat "\n[UYARI] En yakin mahal siniri " (mn:fmt-num distCm) " cm uzakta (Sinir: " hnd ")."))
                        (initget "Evet Hayir")
                        (setq ans (getkword "\nYine de bu sinira baglansin mi? [Evet/Hayir] <Hayir>: "))
                      )
                    )

                    (if (= ans "Evet")
                      (progn
                        (setq newBlk
                          (mn:insert-tag
                            ptWcs *mn_olcek* kod tanim
                            (mn:fmt-num en) (mn:fmt-num boy)
                            hnd (itoa nextSer)
                          )
                        )
                        (setq *mn_undo_stack* (cons newBlk *mn_undo_stack*))
                        (setq nextSer (1+ nextSer))
                        (setq roomInfo (cdr (assoc (strcase hnd) mahalMap)))
                        (princ
                          (strcat
                            "\n+ [" kod "] -> Sinir: " hnd
                            (if roomInfo (strcat " (" roomInfo ")") "")
                            (if insideF " [Icinde]" (strcat " [Mesafe: " (mn:fmt-num distCm) " cm]"))
                            " | " (mn:fmt-num en) "x" (mn:fmt-num boy) " = " (mn:fmt-num (* en boy)) " m2"
                          )
                        )
                      )
                      (princ "\nIslem iptal edildi.")
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (setvar "CLAYER" oldLay)
  (setvar "CMDECHO" oldEcho)
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 2: AKILLI SINIR BAGLA & ORTAK OTO-BAGLAMA MOTORU
;;; ----------------------------------------------------------------------------

(defun mn:autobind-ss (ss forceNewSerials / polyCache maxSer totalCnt i blkEnt ed
                                            insPtWcs match hnd distCm insideF
                                            updPairs okCnt farCnt missCnt)
  ;; Secilen MINHA_TAG_V1 bloklarini hedef layerdaki en yakin kapali sinira baglar
  ;; Dondurur: (totalCnt okCnt farCnt missCnt) veya nil
  (setq polyCache (mn:build-poly-cache *mn_src_lay*))
  (if (null polyCache)
    (progn
      (alert
        (strcat
          "'" *mn_src_lay* "' layerinda kapali Polyline bulunamadi!\n\n"
          "Ana paneldeki 'Cizimden Sec >' butonuyla dogru sinir layerini secip tekrar deneyin."
        )
      )
      nil
    )
    (progn
      (setq maxSer (if forceNewSerials (1- (mn:next-serial)) 0))
      (setq totalCnt (sslength ss) i 0 okCnt 0 farCnt 0 missCnt 0)
      (while (< i totalCnt)
        (setq blkEnt   (ssname ss i))
        (setq ed       (entget blkEnt))
        (setq insPtWcs (trans (cdr (assoc 10 ed)) blkEnt 0))
        (setq match    (mn:find-nearest-poly insPtWcs polyCache))
        (setq updPairs '())

        (if forceNewSerials
          (progn
            (setq maxSer (1+ maxSer))
            (setq updPairs (cons (cons "SERIAL_ID" (itoa maxSer)) updPairs))
          )
        )

        (if match
          (progn
            (setq hnd     (nth 1 match)
                  distCm  (nth 2 match)
                  insideF (nth 3 match))
            (if (or insideF (<= distCm *mn_max_dist*))
              (progn
                (setq updPairs (cons (cons "SINIR_ID" hnd) updPairs))
                (mn:set-atts blkEnt updPairs)
                (mn:set-blk-color blkEnt 256)
                (setq okCnt (1+ okCnt))
              )
              (progn
                ;; 150 cm'den uzakta sinir var -> yine de baglama, kirmizi isaretle ki yanlis odaya gitmesin
                (setq updPairs (cons (cons "SINIR_ID" "") updPairs))
                (mn:set-atts blkEnt updPairs)
                (mn:set-blk-color blkEnt 1)
                (setq farCnt (1+ farCnt))
              )
            )
          )
          (progn
            (if updPairs (mn:set-atts blkEnt updPairs))
            (mn:set-blk-color blkEnt 1)
            (setq missCnt (1+ missCnt))
          )
        )
        (setq i (1+ i))
      )
      (list totalCnt okCnt farCnt missCnt)
    )
  )
)

(defun mn:pick-boundary-for-one (blkEnt promptStr / loop bndSel bndEnt layActual hnd mahalMap roomInfo)
  (setq mahalMap (mn:build-mahal-info-map))
  (setq loop T)
  (while loop
    (setvar "ERRNO" 0)
    (setq bndSel (entsel promptStr))
    (cond
      ((null bndSel)
        (if (= (getvar "ERRNO") 52)
          (setq loop nil)
          (princ "\nPolyline yakalanamadi, cizgi ustune tekrar tiklayin (Iptal: ENTER).")
        )
      )
      (T
        (setq bndEnt (car bndSel))
        (setq layActual (cdr (assoc 8 (entget bndEnt))))
        (if (and (/= (strcase layActual) (strcase *mn_src_lay*)) (/= *mn_src_lay* "*"))
          (princ (strcat "\n[REDDEDILDI] Secilen obje '" layActual "' layerinda! Hedef: '" *mn_src_lay* "'"))
          (if (mn:poly-closed-fast-p (entget bndEnt))
            (progn
              (setq hnd (cdr (assoc 5 (entget bndEnt))))
              (mn:set-atts blkEnt (list (cons "SINIR_ID" hnd)))
              (mn:set-blk-color blkEnt 256)
              (setq roomInfo (cdr (assoc (strcase hnd) mahalMap)))
              (princ (strcat "\n+ Elle baglandi -> Sinir: " hnd (if roomInfo (strcat " (" roomInfo ")") "")))
              (setq loop nil)
            )
            (princ "\nSecilen polyline kapali degil (Closed: Yes olmali).")
          )
        )
      )
    )
  )
)

(defun mn:run-bagla (preSS / *error* oldEcho ss res blkEnt oldHnd insPtWcs polyCache match)
  (setq oldEcho (getvar "CMDECHO"))
  (defun *error* (msg)
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (mn:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )
  (setvar "CMDECHO" 0)

  (if (and preSS (> (sslength preSS) 0))
    (setq ss preSS)
    (progn
      (princ "\nSinira baglanacak minha bloklarini secin (1 veya birden fazla):")
      (setq ss (ssget (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
    )
  )

  (cond
    ((not ss)
      (princ "\nHicbir minha blogu secilmedi.")
    )
    ((= (sslength ss) 1)
      (setq blkEnt    (ssname ss 0))
      (setq oldHnd    (if (mn:get-att blkEnt "SINIR_ID") (mn:get-att blkEnt "SINIR_ID") ""))
      (setq insPtWcs  (trans (cdr (assoc 10 (entget blkEnt))) blkEnt 0))
      (setq polyCache (mn:build-poly-cache *mn_src_lay*))
      (setq match     (mn:find-nearest-poly insPtWcs polyCache))
      (if (and match
               (or (nth 3 match) (<= (nth 2 match) *mn_max_dist*))
               (or (= oldHnd "") (/= (strcase (nth 1 match)) (strcase oldHnd))))
        (progn
          (mn:set-atts blkEnt (list (cons "SINIR_ID" (nth 1 match))))
          (mn:set-blk-color blkEnt 256)
          (princ (strcat "\n+ Oto-baglandi -> Sinir: " (nth 1 match)))
        )
        (mn:pick-boundary-for-one
          blkEnt
          (if (and match (or (nth 3 match) (<= (nth 2 match) *mn_max_dist*)))
            (strcat "\nBlok zaten en yakin sinira bagli (" oldHnd "). Farkli sinir sec (Iptal ENTER): ")
            (strcat "\nYakinda sinir bulunamadi. '" *mn_src_lay* "' layerindan sinir sec (Iptal ENTER): ")
          )
        )
      )
    )
    (T
      (setq res (mn:autobind-ss ss nil))
      (if res
        (alert
          (strcat
            "Minha Sinir Baglama Tamamlandi:\n\n"
            "- Secilen minha blogu: " (itoa (nth 0 res)) "\n"
            "- En yakin sinira baglanan: " (itoa (nth 1 res)) "\n"
            "- Sinirdan uzak / eslesmeyen (KIRMIZI): " (itoa (+ (nth 2 res) (nth 3 res)))
          )
        )
      )
    )
  )

  (setvar "CMDECHO" oldEcho)
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 3: KOPYALAMA (Katlar Arasi Kopyala + Yeni Sinirlara Oto-Bagla)
;;; ----------------------------------------------------------------------------

(defun mn:run-kopyala (preSS / *error* oldEcho oldCopyMode ss p1 lastBefore e ssNew res)
  (setq oldEcho     (getvar "CMDECHO"))
  (setq oldCopyMode (getvar "COPYMODE"))
  (defun *error* (msg)
    (if (numberp oldCopyMode) (setvar "COPYMODE" oldCopyMode))
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (mn:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )

  (if (and preSS (> (sslength preSS) 0))
    (setq ss preSS)
    (progn
      (princ "\nKopyalanip yeni sinirlara baglanacak minha bloklarini secin:")
      (setq ss (ssget (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
    )
  )

  (if (not ss)
    (princ "\nHicbir minha blogu secilmedi.")
    (progn
      (setq p1 (getpoint "\nKopyalama baslangic (referans) noktasi (orn: aks/kolon kesisimi): "))
      (if (not p1)
        (princ "\nKopyalama iptal edildi.")
        (progn
          (setq lastBefore (entlast))
          (setvar "CMDECHO" 0)
          (if (numberp oldCopyMode) (setvar "COPYMODE" 1))
          (princ "\nYapistirilacak hedef noktayi tiklayin (canli onizleme): ")
          (command "_.COPY" ss "" "_non" p1 pause)
          (if (numberp oldCopyMode) (setvar "COPYMODE" oldCopyMode))

          (setq ssNew (ssadd))
          (setq e (if lastBefore (entnext lastBefore) (entnext)))
          (while e
            (if (mn:is-minha-blk e)
              (ssadd e ssNew)
            )
            (setq e (entnext e))
          )

          (if (= (sslength ssNew) 0)
            (princ "\nKopyalama tamamlanmadi.")
            (progn
              (princ (strcat "\n+ " (itoa (sslength ssNew)) " adet minha blogu kopyalandi, sinirlar oto-baglaniyor..."))
              (setq res (mn:autobind-ss ssNew T))
              (if res
                (alert
                  (strcat
                    "Kopyalama & Oto-Baglama Tamamlandi:\n\n"
                    "- Kopyalanan minha blogu: " (itoa (nth 0 res)) "\n"
                    "- Yeni sinira baglanan: " (itoa (nth 1 res)) "\n"
                    "- Sinira uzak / eslesmeyen (KIRMIZI): " (itoa (+ (nth 2 res) (nth 3 res)))
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (if (numberp oldCopyMode) (setvar "COPYMODE" oldCopyMode))
  (setvar "CMDECHO" oldEcho)
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 4: DUZENLE (Secilen Minha Bloklarinin Kodu / Olcegi)
;;; ----------------------------------------------------------------------------

(defun mn:run-duzenle (dclId preSS / ss cnt loopDlg ret cKod cOlc vKodIdx vOlc
                                     nOlc errMsg item i ent updCnt)
  (if (and preSS (> (sslength preSS) 0))
    (setq ss preSS)
    (progn
      (princ "\nDuzenlenecek minha bloklarini secin (1 veya birden fazla):")
      (setq ss (ssget (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
    )
  )
  (if (not ss)
    (princ "\nHicbir minha blogu secilmedi.")
    (progn
      (setq cnt (sslength ss))
      (setq cKod "0" cOlc "0" vKodIdx "0" vOlc (mn:fmt-num *mn_olcek*))
      (setq loopDlg T)
      (while loopDlg
        (if (not (new_dialog "minha_duzenle" dclId))
          (setq loopDlg nil)
          (progn
            (set_tile "d_info" (strcat (itoa cnt) " adet minha blogu secildi."))
            (start_list "pop_kod")
            (if *mn_catalog*
              (foreach item *mn_catalog* (add_list (mn:format-cat-row item)))
              (add_list "(Katalog bos)")
            )
            (end_list)

            (set_tile "chk_kod" cKod)
            (set_tile "pop_kod" vKodIdx)
            (set_tile "chk_olc" cOlc)
            (set_tile "d_olc"   vOlc)

            (mode_tile "chk_kod" (if *mn_catalog* 0 1))
            (mode_tile "pop_kod" (if (and *mn_catalog* (= cKod "1")) 0 1))
            (mode_tile "d_olc"   (if (= cOlc "1") 0 1))

            (action_tile "chk_kod" "(mode_tile \"pop_kod\" (if (= $value \"1\") 0 1))")
            (action_tile "chk_olc" "(mode_tile \"d_olc\"   (if (= $value \"1\") 0 1))")
            (action_tile "accept"
              "(setq cKod (get_tile \"chk_kod\") vKodIdx (get_tile \"pop_kod\")
                     cOlc (get_tile \"chk_olc\") vOlc    (get_tile \"d_olc\"))
               (done_dialog 1)"
            )
            (action_tile "cancel" "(done_dialog 0)")

            (setq ret (start_dialog))
            (if (= ret 1)
              (progn
                (setq errMsg nil nOlc nil)
                (cond
                  ((and (= cKod "0") (= cOlc "0"))
                    (setq errMsg "Degistirmek icin en az bir alani isaretleyin.")
                  )
                  ((and (= cKod "1") (null *mn_catalog*))
                    (setq errMsg "Katalog bos oldugu icin kod degistirilemez.")
                  )
                  ((= cOlc "1")
                    (setq nOlc (mn:str->num-strict vOlc))
                    (if (or (null nOlc) (<= nOlc 0.0))
                      (setq errMsg "Etiket Olcegi 0'dan buyuk gecerli bir sayi olmalidir (orn: 1,00).")
                    )
                  )
                )
                (if errMsg
                  (alert errMsg)
                  (progn
                    (setq item (if (= cKod "1") (nth (atoi vKodIdx) *mn_catalog*) nil))
                    (setq i 0 updCnt 0)
                    (while (< i cnt)
                      (setq ent (ssname ss i))
                      (if item
                        (mn:set-atts ent
                          (list
                            (cons "MINHA_KODU"  (nth 0 item))
                            (cons "MINHA_TANIM" (nth 1 item))
                            (cons "EN"          (mn:fmt-num (nth 2 item)))
                            (cons "BOY"         (mn:fmt-num (nth 3 item)))
                          )
                        )
                      )
                      (if (= cOlc "1")
                        (mn:rescale-blk ent nOlc)
                      )
                      (setq updCnt (1+ updCnt) i (1+ i))
                    )
                    (princ (strcat "\n~ " (itoa updCnt) " adet minha blogu guncellendi."))
                    (setq loopDlg nil)
                  )
                )
              )
              (setq loopDlg nil)
            )
          )
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 5: KONTROL / GUNCELLE (Katalog Senkronizasyonu + Sinir Saglik Testi)
;;; ----------------------------------------------------------------------------

(defun mn:run-kontrol (/ ss i ent kod hnd bndEnt catItem okCnt errCnt syncCnt)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if (not ss)
    (alert "Cizimde henuz minha blogu bulunamadi.")
    (progn
      (setq i 0 okCnt 0 errCnt 0 syncCnt 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq kod (mn:get-att ent "MINHA_KODU"))
        (setq hnd (mn:get-att ent "SINIR_ID"))

        ;; Katalog ile en/boy/tanim senkronizasyonu
        (if (and kod (setq catItem (mn:cat-find kod)))
          (if (mn:set-atts ent
                (list
                  (cons "MINHA_KODU"  (nth 0 catItem))
                  (cons "MINHA_TANIM" (nth 1 catItem))
                  (cons "EN"          (mn:fmt-num (nth 2 catItem)))
                  (cons "BOY"         (mn:fmt-num (nth 3 catItem)))
                )
              )
            (setq syncCnt (1+ syncCnt))
          )
        )

        ;; Sinir baglanti kontrolu
        (if (and hnd (/= hnd "") (setq bndEnt (handent hnd)) (mn:poly-closed-fast-p (entget bndEnt)))
          (progn
            (mn:set-blk-color ent 256)
            (setq okCnt (1+ okCnt))
          )
          (progn
            (mn:set-blk-color ent 1)
            (setq errCnt (1+ errCnt))
          )
        )
        (setq i (1+ i))
      )
      (alert
        (strcat
          "Minha Kontrol & Guncelleme Sonucu:\n\n"
          "- Gecerli sinira bagli minha: " (itoa okCnt) "\n"
          "- Katalogdan olcusu yenilenen: " (itoa syncCnt) "\n"
          "- Siniri eksik/silinmis (KIRMIZI): " (itoa errCnt)
          (if (> errCnt 0)
            "\n\nKirmizi bloklari secip 'Sinir Bagla' ile yeni sinirina baglayabilirsiniz."
            ""
          )
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 6: OZET RAPOR (Cizimdeki Toplam Minha Adet & m2 Dagilimi)
;;; ----------------------------------------------------------------------------

(defun mn:run-ozet (/ ss i ent atts kod tanim en boy hnd catItem
                      summary entry totAdet totAlan badCnt msg item)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if (not ss)
    (alert "Cizimde henuz minha blogu bulunamadi.")
    (progn
      ;; summary ogesi: (kod tanim en boy adet)
      (setq summary '() totAdet 0 totAlan 0.0 badCnt 0 i 0)
      (while (< i (sslength ss))
        (setq ent  (ssname ss i))
        (setq atts (mn:get-atts ent))
        (setq hnd  (if (cdr (assoc "SINIR_ID" atts)) (cdr (assoc "SINIR_ID" atts)) ""))
        (setq kod  (strcase (mn:trim (if (cdr (assoc "MINHA_KODU" atts)) (cdr (assoc "MINHA_KODU" atts)) ""))))
        (setq catItem (mn:cat-find kod))
        (if catItem
          (setq tanim (nth 1 catItem) en (nth 2 catItem) boy (nth 3 catItem))
          (setq tanim (mn:trim (if (cdr (assoc "MINHA_TANIM" atts)) (cdr (assoc "MINHA_TANIM" atts)) ""))
                en    (mn:str->num (cdr (assoc "EN" atts)))
                boy   (mn:str->num (cdr (assoc "BOY" atts))))
        )

        (if (or (= hnd "") (not (handent hnd)))
          (setq badCnt (1+ badCnt))
        )

        (setq entry (assoc kod summary))
        (if entry
          (setq summary
            (subst (list kod tanim en boy (1+ (nth 4 entry))) entry summary)
          )
          (setq summary
            (cons (list kod tanim en boy 1) summary)
          )
        )
        (setq totAdet (1+ totAdet))
        (setq totAlan (+ totAlan (* en boy)))
        (setq i (1+ i))
      )

      (setq summary (vl-sort summary '(lambda (a b) (mn:nat-less-p (nth 0 a) (nth 0 b)))))
      (setq msg "Minha Ozet Raporu:\n\n")
      (foreach item summary
        (setq msg
          (strcat msg
            "- " (nth 0 item)
            (if (/= (nth 1 item) "") (strcat " (" (nth 1 item) ")") "")
            ": " (itoa (nth 4 item)) " ad x "
            (mn:fmt-num (nth 2 item)) "x" (mn:fmt-num (nth 3 item))
            " = " (mn:fmt-num (* (nth 4 item) (nth 2 item) (nth 3 item))) " m2\n"
          )
        )
      )
      (setq msg
        (strcat msg
          "\nTOPLAM: " (itoa totAdet) " adet | " (mn:fmt-num totAlan) " m2"
          (if (> badCnt 0)
            (strcat "\nUYARI: " (itoa badCnt) " adet minhanin siniri eksik/silinmis (KIRMIZI)!")
            ""
          )
        )
      )
      (alert msg)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 7: CSV DISA AKTAR (SINIR_ID + MINHA_KODU Gruplu, Direkt DWG Klasorune)
;;; ----------------------------------------------------------------------------

(defun mn:run-csv (/ ss i ent atts hnd bndEnt kod tanim en boy catItem
                     grpKey grouped entry rows row defPath fPath f
                     totAdet totAlan skippedCnt)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if (not ss)
    (alert "Cizimde disa aktarilacak minha blogu bulunamadi.")
    (progn
      ;; grouped ogesi: (grpKey sinirId kod tanim adet en boy)
      (setq grouped '() skippedCnt 0 totAdet 0 totAlan 0.0 i 0)
      (while (< i (sslength ss))
        (setq ent  (ssname ss i))
        (setq atts (mn:get-atts ent))
        (setq hnd  (mn:trim (if (cdr (assoc "SINIR_ID" atts)) (cdr (assoc "SINIR_ID" atts)) "")))
        (setq kod  (strcase (mn:trim (if (cdr (assoc "MINHA_KODU" atts)) (cdr (assoc "MINHA_KODU" atts)) ""))))

        ;; Yalnizca gecerli bir mahal sinirina (SINIR_ID) eslesen kayitlari grupla
        (if (and (/= hnd "") (/= kod "") (setq bndEnt (handent hnd)) (mn:poly-closed-fast-p (entget bndEnt)))
          (progn
            (setq catItem (mn:cat-find kod))
            (if catItem
              (setq tanim (nth 1 catItem) en (nth 2 catItem) boy (nth 3 catItem))
              (setq tanim (mn:trim (if (cdr (assoc "MINHA_TANIM" atts)) (cdr (assoc "MINHA_TANIM" atts)) ""))
                    en    (mn:str->num (cdr (assoc "EN" atts)))
                    boy   (mn:str->num (cdr (assoc "BOY" atts))))
            )
            (setq grpKey (strcat (strcase hnd) "|" kod))
            (setq entry  (assoc grpKey grouped))
            (if entry
              (setq grouped
                (subst
                  (list grpKey (nth 1 entry) kod tanim (1+ (nth 4 entry)) en boy)
                  entry
                  grouped
                )
              )
              (setq grouped
                (cons (list grpKey (strcase hnd) kod tanim 1 en boy) grouped)
              )
            )
            (setq totAdet (1+ totAdet))
            (setq totAlan (+ totAlan (* en boy)))
          )
          (progn
            (mn:set-blk-color ent 1)
            (setq skippedCnt (1+ skippedCnt))
          )
        )
        (setq i (1+ i))
      )

      (if (null grouped)
        (alert
          (strcat
            "Gecerli bir mahal sinirina eslesen minha bulunamadi!"
            (if (> skippedCnt 0)
              (strcat "\n(" (itoa skippedCnt) " adet blok sinirsiz/kirmizi - once 'Sinir Bagla' calistirin.)")
              ""
            )
          )
        )
        (progn
          ;; Dogal siralama: Once SINIR_ID, sonra MINHA_KODU (K1, K2, ..., K10, P1)
          (setq rows
            (vl-sort grouped
              '(lambda (a b)
                 (if (= (nth 1 a) (nth 1 b))
                   (mn:nat-less-p (nth 2 a) (nth 2 b))
                   (< (nth 1 a) (nth 1 b))
                 )
               )
            )
          )

          (setq defPath (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_MinhaListesi.csv"))
          (if (= (getvar "DWGTITLED") 1)
            (setq fPath defPath)
            (setq fPath (getfiled "Cizim henuz kaydedilmemis - Minha CSV Konumu Secin" defPath "csv" 1))
          )

          (if fPath
            (progn
              (setq f (open fPath "w"))
              (if (not f)
                (alert
                  (strcat
                    "CSV dosyasi yazilamadi!\n\n"
                    fPath
                    "\n\nDosya Excel'de aciksa kapatip tekrar deneyin."
                  )
                )
                (progn
                  (write-line
                    "SINIR_ID;MINHA_KODU;MINHA_TANIMI;ADET;EN_M;BOY_M;TOPLAM_ALAN_M2"
                    f
                  )
                  (foreach row rows
                    (write-line
                      (strcat
                        (mn:csv-clean (nth 1 row)) ";" ; SINIR_ID
                        (mn:csv-clean (nth 2 row)) ";" ; MINHA_KODU
                        (mn:csv-clean (nth 3 row)) ";" ; MINHA_TANIMI
                        (itoa         (nth 4 row)) ";" ; ADET
                        (mn:fmt-num   (nth 5 row)) ";" ; EN_M
                        (mn:fmt-num   (nth 6 row)) ";" ; BOY_M
                        (mn:fmt-num   (* (nth 4 row) (nth 5 row) (nth 6 row))) ; TOPLAM_ALAN_M2
                      )
                      f
                    )
                  )
                  (close f)
                  (princ
                    (strcat "\n+ Basarili! " (itoa (length rows)) " satir ("
                            (itoa totAdet) " adet minha, " (mn:fmt-num totAlan)
                            " m2) kaydedildi: " fPath)
                  )
                  (alert
                    (strcat
                      (itoa (length rows)) " satir (" (itoa totAdet) " adet minha | "
                      (mn:fmt-num totAlan) " m2) DWG klasorune kaydedildi:\n\n"
                      fPath
                      (if (> skippedCnt 0)
                        (strcat "\n\nUYARI: " (itoa skippedCnt) " adet siniri eksik/silinmis blok (KIRMIZI) aktarilmadi.")
                        ""
                      )
                    )
                  )
                )
              )
            )
            (princ "\nCSV aktarimi iptal edildi.")
          )
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; ANA KOMUT: Y_MINHA (Sistemdeki TEK Komut!)
;;; ----------------------------------------------------------------------------

(defun mn:capture-main (retCode)
  (strcat
    "(setq *tmp_mn_kod* (get_tile \"k_kod\") "
    "*tmp_mn_tanim* (get_tile \"k_tanim\") "
    "*tmp_mn_en* (get_tile \"k_en\") "
    "*tmp_mn_boy* (get_tile \"k_boy\") "
    "*tmp_mn_olc* (get_tile \"olcek\") "
    "*tmp_mn_lay* (get_tile \"srclay\")) "
    "(done_dialog " (itoa retCode) ")"
  )
)

(defun mn:validate-and-save-main (ensureActiveItem / nOlc kod nEn nBoy)
  (setq nOlc (mn:str->num-strict *tmp_mn_olc*))
  (if (or (null nOlc) (<= nOlc 0.0))
    (progn
      (alert "Etiket Olcegi 0'dan buyuk gecerli bir sayi olmalidir (orn: 1,00).")
      nil
    )
    (progn
      (setq *mn_olcek* nOlc)
      (if (/= (mn:trim *tmp_mn_lay*) "")
        (setq *mn_src_lay* (mn:trim *tmp_mn_lay*))
      )
      ;; Kullanici kutulara yeni/guncel bir minha yazip direkt + Minha Yerlestir'e bastiysa onu da kaydet
      (setq kod (strcase (mn:trim *tmp_mn_kod*)))
      (if (and ensureActiveItem (/= kod ""))
        (progn
          (setq nEn  (mn:str->num-strict *tmp_mn_en*))
          (setq nBoy (mn:str->num-strict *tmp_mn_boy*))
          (if (and nEn nBoy (> nEn 0.0) (> nBoy 0.0))
            (mn:cat-upsert kod *tmp_mn_tanim* nEn nBoy)
            (if (not (mn:cat-find kod))
              (progn
                (alert "Minha yerlestirmek icin gecerli En ve Boy (m) girin (orn: 0,90 ve 2,10).")
                (setq kod nil)
              )
            )
          )
        )
      )
      (if (and ensureActiveItem (null kod))
        nil
        (progn
          (mn:commit-catalog-if-dirty)
          T
        )
      )
    )
  )
)

(defun c:Y_MINHA (/ *error* preSS dclPath dclId loopMain ret blkCnt plCnt selCnt saveOk
                    *tmp_mn_kod* *tmp_mn_tanim* *tmp_mn_en* *tmp_mn_boy*
                    *tmp_mn_olc* *tmp_mn_lay*)
  (defun *error* (msg)
    (mn:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )

  ;; Komuttan once secilmis minha bloklarini yakala
  (setq preSS (ssget "_I" (list '(0 . "INSERT") (cons 2 *mn_blk_name*))))
  (if preSS (sssetfirst nil nil))

  ;; Y_MAHALLISTE ile hedef layeri otomatik esitle (ilk kullanimda varsayilandaysa)
  (if (and (boundp '*ml_src_lay*) *ml_src_lay* (/= *ml_src_lay* "")
           (= *mn_src_lay* "_MAHAL_SINIR"))
    (setq *mn_src_lay* *ml_src_lay*)
  )

  (mn:ensure-block)
  (mn:load-catalog-from-dwg)

  (setq dclPath (mn:write-dcl))
  (setq *mn_active_dcl_path* dclPath)

  (if (not dclPath)
    (princ "\n[HATA] Gecici DCL dosyasi olusturulamadi.")
    (progn
      (setq dclId (load_dialog dclPath))
      (setq *mn_active_dcl_id* dclId)
      (if (< dclId 0)
        (princ "\n[HATA] Y_MINHA ana paneli yuklenemedi.")
        (progn
          (setq loopMain T)
          (while loopMain
            (if (not (new_dialog "minha_ana" dclId))
              (setq loopMain nil)
              (progn
                (setq blkCnt (mn:count-minha-blks))
                (setq plCnt  (mn:count-closed-polys *mn_src_lay*))
                (setq selCnt (if preSS (sslength preSS) 0))

                (set_tile "stat_lbl"
                  (if (> selCnt 0)
                    (strcat
                      "Kayitli Minha: " (itoa blkCnt)
                      "   |   Secili: " (itoa selCnt)
                      "   |   Tanimli Tip: " (itoa (length *mn_catalog*))
                      "   |   Layer PL: " (itoa plCnt)
                    )
                    (strcat
                      "Kayitli Minha: " (itoa blkCnt)
                      "   |   Tanimli Tip: " (itoa (length *mn_catalog*))
                      "   |   Layerda Kapali PL: " (itoa plCnt)
                    )
                  )
                )

                (set_tile "olcek"  (mn:fmt-num *mn_olcek*))
                (set_tile "srclay" *mn_src_lay*)
                (mn:dlg-refresh-list *mn_cur_kod*)

                ;; Canli katalog islemleri
                (action_tile "cat_list"     "(mn:dlg-on-list-click $value)")
                (action_tile "k_en"         "(mn:dlg-update-alan)")
                (action_tile "k_boy"        "(mn:dlg-update-alan)")
                (action_tile "btn_cat_save" "(mn:dlg-save-item)")
                (action_tile "btn_cat_del"  "(mn:dlg-del-item)")

                ;; Panel aksiyon butonlari
                (action_tile "picklay"     (mn:capture-main 10))
                (action_tile "btn_ekle"    (mn:capture-main 1))
                (action_tile "btn_kopyala" (mn:capture-main 2))
                (action_tile "btn_duzenle" (mn:capture-main 3))
                (action_tile "btn_bagla"   (mn:capture-main 4))
                (action_tile "btn_kontrol" (mn:capture-main 5))
                (action_tile "btn_ozet"    (mn:capture-main 6))
                (action_tile "btn_csv"     (mn:capture-main 7))
                (action_tile "cancel"      "(done_dialog 0)")

                (setq ret (start_dialog))
                (cond
                  ((= ret 0)
                    (mn:commit-catalog-if-dirty)
                    (setq loopMain nil)
                  )
                  (T
                    (setq saveOk (mn:validate-and-save-main (= ret 1)))
                    (if saveOk
                      (cond
                        ((= ret 10) (mn:pick-layer-from-dwg))
                        ((= ret 1)  (setq preSS nil) (mn:run-ekle))
                        ((= ret 2)  (mn:run-kopyala preSS) (setq preSS nil))
                        ((= ret 3)  (mn:run-duzenle dclId preSS) (setq preSS nil))
                        ((= ret 4)  (mn:run-bagla preSS) (setq preSS nil))
                        ((= ret 5)  (setq preSS nil) (mn:run-kontrol))
                        ((= ret 6)  (setq preSS nil) (mn:run-ozet))
                        ((= ret 7)  (mn:run-csv))
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
      (mn:cleanup-dcl)
    )
  )
  (princ)
)

(princ "\n[Y_MINHA] Yuklendi (v1). Baslatmak icin komut satirina Y_MINHA yazin.")
(princ)
