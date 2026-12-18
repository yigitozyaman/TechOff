;;; ============================================================================
;;; Y_MAHALLISTE - AutoCAD LT 2024+ / AutoCAD Mahal Listesi & Metraj Sistemi
;;; Surum: v9 (Duvar/Zemin/Tavan Imalatlari + Dinamik CSV + Hizali Arayuz)
;;; ============================================================================
;;; Tek Komut: Y_MAHALLISTE
;;;   - Mahal Ekle           : Onbellekli seri mahal etiketleme (cok hizli)
;;;   - Kopyalama            : Secilen bloklari canli onizlemeyle kopyala, yeni
;;;                            sinirlarina oto-bagla ve Duzenle penceresini ac
;;;   - Duzenle (Tekli/Toplu): On secim destekli tekli veya onay kutulu toplu
;;;   - Sirala (No Ver)      : Baslangic kodu + tiklama sirasi (GeriAl destekli)
;;;   - Sinir Bagla          : On secim destekli akilli baglama (oto/elle)
;;;   - Alan/Cevre Guncelle  : Tek geciste sinir yenileme + eksik/cift tespiti
;;;   - CSV Aktar (Excel)    : Dogrudan DWG konumuna temiz CSV (doluysa Duvar,
;;;                            Zemin, Tavan imalat sutunlarini otomatik ekler)
;;; ============================================================================

(vl-load-com)

;; --- Oturum Hafizasi ---
(if (not *ml_blok*)       (setq *ml_blok*       ""))
(if (not *ml_kat*)        (setq *ml_kat*        "Z"))
(if (or (not *ml_birim*) (= *ml_birim* "")) (setq *ml_birim* "D1"))
(if (not *ml_ad*)         (setq *ml_ad*         "ODA"))
(if (or (not *ml_tipi*) (= *ml_tipi* ""))
  (setq *ml_tipi* "Kuru")
  (cond
    ((= *ml_tipi* "KURU")   (setq *ml_tipi* "Kuru"))
    ((= *ml_tipi* "ISLAK")  (setq *ml_tipi* "Islak"))
    ((= *ml_tipi* "ORTAK")  (setq *ml_tipi* "Ortak"))
    ((= *ml_tipi* "DIS")    (setq *ml_tipi* "Dis"))
    ((= *ml_tipi* "TEKNIK") (setq *ml_tipi* "Teknik"))
  )
)
(if (not *ml_duvar*)      (setq *ml_duvar*      ""))
(if (not *ml_zemin*)      (setq *ml_zemin*      ""))
(if (not *ml_tavan*)      (setq *ml_tavan*      ""))
(if (or (not *ml_yuk*) (equal *ml_yuk* 2.80 1e-6)) (setq *ml_yuk* 2.90))
(if (not *ml_olcek*)      (setq *ml_olcek*      1.0))
(if (not *ml_src_lay*)    (setq *ml_src_lay*    "_MAHAL_SINIR"))
(if (not *ml_auto_birim*) (setq *ml_auto_birim* "1"))
(if (not *ml_undo_stack*) (setq *ml_undo_stack* '()))

;; --- Sabitler ve Hazir Listeler ---
(setq *ml_lay_tag*     "_MAHAL_ETIKET")
(setq *ml_lay_bnd*     "_MAHAL_SINIR")
(setq *ml_blk_name*    "MAHAL_TAG_V3")
(setq *ml_xdata_app*   "Y_MAHALLISTE")
(setq *ml_tip_presets* '("Hazir Sec..." "Kuru" "Islak" "Ortak" "Dis" "Teknik"))
(setq *ml_ad_presets*  '("Hazir Sec..." "ODA" "SALON" "MUTFAK" "BANYO" "WC"
                         "HOL" "KORIDOR" "BALKON" "TERAS" "DEPO" "ORTAK ALAN"))

;; --- Aktif DCL ve Onizleme Onbellegi ---
(setq *ml_active_dcl_id*   nil)
(setq *ml_active_dcl_path* nil)
(setq *ml_cached_next_ser* 1)

(defun ml:cleanup-dcl ()
  (if (and *ml_active_dcl_id* (>= *ml_active_dcl_id* 0))
    (progn
      (unload_dialog *ml_active_dcl_id*)
      (setq *ml_active_dcl_id* nil)
    )
  )
  (if (and *ml_active_dcl_path* (findfile *ml_active_dcl_path*))
    (progn
      (vl-file-delete *ml_active_dcl_path*)
      (setq *ml_active_dcl_path* nil)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; METIN, SAYI VE O(N log N) SIRALAMA / TEKIL SAYIM YARDIMCILARI
;;; ----------------------------------------------------------------------------

(defun ml:trim (str)
  (if (null str) "" (vl-string-trim " \t\r\n" str))
)

(defun ml:replace-char (str oldc newc / out i ch)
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

(defun ml:digit-p (ch)
  (and ch (= (strlen ch) 1) (>= (ascii ch) 48) (<= (ascii ch) 57))
)

(defun ml:fmt-num (val)
  (ml:replace-char (rtos (float val) 2 2) "." ",")
)

(defun ml:str->num-strict (str / clean i ch ok dotSeen hasDigit)
  (setq clean (ml:trim (ml:replace-char (if str str "") "," ".")))
  (if (= clean "")
    nil
    (progn
      (setq i 1 ok T dotSeen nil hasDigit nil)
      (while (and ok (<= i (strlen clean)))
        (setq ch (substr clean i 1))
        (cond
          ((ml:digit-p ch) (setq hasDigit T))
          ((and (= ch ".") (not dotSeen)) (setq dotSeen T))
          (T (setq ok nil))
        )
        (setq i (1+ i))
      )
      (if (and ok hasDigit) (atof clean) nil)
    )
  )
)

(defun ml:str->num (str / s i len ch buf dotSeen started)
  ;; "24,50 m2" -> 24.5 | "20,40 mt" -> 20.4 | "2,90" -> 2.9
  (if (or (null str) (= (ml:trim str) ""))
    0.0
    (progn
      (setq s (ml:trim (ml:replace-char str "," ".")))
      (setq len (strlen s) i 1 buf "" dotSeen nil started nil)
      (while (<= i len)
        (setq ch (substr s i 1))
        (cond
          ((ml:digit-p ch)
            (setq buf (strcat buf ch) started T)
          )
          ((and (= ch ".") (not dotSeen))
            (setq buf (strcat buf ".") dotSeen T started T)
          )
          ((and (= ch "-") (not started))
            (setq buf "-" started T)
          )
          (started
            (setq i len)
          )
        )
        (setq i (1+ i))
      )
      (if (or (= buf "") (= buf ".") (= buf "-"))
        0.0
        (atof buf)
      )
    )
  )
)

(defun ml:split-trailing-num (str / s len i)
  (setq s (ml:trim (if str str "")))
  (setq len (strlen s) i len)
  (while (and (> i 0) (ml:digit-p (substr s i 1)))
    (setq i (1- i))
  )
  (cons (substr s 1 i) (substr s (1+ i)))
)

(defun ml:nat-less-p (a b / sa sb pa pb na nb)
  (setq sa (strcase (if a a ""))
        sb (strcase (if b b "")))
  (setq pa (ml:split-trailing-num sa)
        pb (ml:split-trailing-num sb))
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

(defun ml:inc-birim (str / parts pref numStr numLen nextVal nextStr)
  (setq parts (ml:split-trailing-num str))
  (setq pref (car parts) numStr (cdr parts))
  (if (= numStr "")
    (ml:trim (if str str ""))
    (progn
      (setq numLen  (strlen numStr))
      (setq nextVal (1+ (atoi numStr)))
      (setq nextStr (itoa nextVal))
      (while (< (strlen nextStr) numLen)
        (setq nextStr (strcat "0" nextStr))
      )
      (strcat pref nextStr)
    )
  )
)

(defun ml:join-dash (lst / res item)
  (setq res "")
  (foreach item lst
    (if (and item (/= item ""))
      (if (= res "")
        (setq res item)
        (setq res (strcat res "-" item))
      )
    )
  )
  res
)

(defun ml:make-gorunen-kod (blok kat birim serialStr)
  (cond
    ((and birim (/= birim "")) birim)
    ((and kat   (/= kat ""))   kat)
    ((and blok  (/= blok ""))  blok)
    (T serialStr)
  )
)

(defun ml:extract-etiket-grubu (str / s parts pref)
  (setq s (ml:trim (if str str "")))
  (if (= s "")
    ""
    (progn
      (setq parts (ml:split-trailing-num s))
      (setq pref  (vl-string-right-trim " \t-_./" (car parts)))
      (if (= pref "")
        "BIRIM"
        (strcase pref)
      )
    )
  )
)

(defun ml:make-etiket-id (blok kat birim gorunenKod / baseBirim)
  (setq baseBirim (if (and birim (/= birim "")) birim gorunenKod))
  (ml:join-dash (list blok kat baseBirim))
)

(defun ml:extract-serial-num (kod / s i lastDash tail)
  ;; Hem yeni ("42" -> 42) hem eski ("REZIDANS-K1-DAIRE 01-066" -> 66) formati okur
  (setq s (ml:trim (if kod kod "")))
  (if (= s "")
    0
    (progn
      (setq i 1 lastDash 0)
      (while (<= i (strlen s))
        (if (= (substr s i 1) "-")
          (setq lastDash i)
        )
        (setq i (1+ i))
      )
      (setq tail (if (> lastDash 0) (substr s (1+ lastDash)) s))
      (max 0 (atoi tail))
    )
  )
)

(defun ml:csv-clean (str / s)
  (if (null str)
    ""
    (progn
      (setq s (ml:replace-char str ";" ","))
      (setq s (ml:replace-char s "\r" " "))
      (ml:replace-char s "\n" " ")
    )
  )
)

(defun ml:find-dups-sorted (lst / sorted prev dups item)
  (setq dups '())
  (if (> (length lst) 1)
    (progn
      (setq sorted (vl-sort lst '<))
      (setq prev (car sorted))
      (foreach item (cdr sorted)
        (if (= item prev)
          (if (or (null dups) (/= item (car dups)))
            (setq dups (cons item dups))
          )
          (setq prev item)
        )
      )
    )
  )
  dups
)

(defun ml:count-unique-sorted (lst / sorted prev cnt item)
  (if (null lst)
    0
    (progn
      (setq sorted (vl-sort lst '<))
      (setq prev (car sorted) cnt 1)
      (foreach item (cdr sorted)
        (if (/= item prev)
          (setq cnt (1+ cnt) prev item)
        )
      )
      cnt
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; KATMAN, BLOK TANIMI, HIZLI ATTRIBUTE & GERIYE UYUMLU XDATA ISLEMLERI
;;; ----------------------------------------------------------------------------

(defun ml:ensure-layer (name col)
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

(defun ml:make-attdef (tag promptStr defVal pt hgt flags col)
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

(defun ml:ensure-block ()
  (ml:ensure-layer *ml_lay_tag* 4) ; Cyan
  (ml:ensure-layer *ml_lay_bnd* 6) ; Magenta
  (if (not (tblsearch "BLOCK" *ml_blk_name*))
    (progn
      (entmake
        (list
          '(0 . "BLOCK")
          '(100 . "AcDbEntity")
          '(8 . "0")
          '(100 . "AcDbBlockBegin")
          (cons 2 *ml_blk_name*)
          '(70 . 2)
          '(10 0.0 0.0 0.0)
        )
      )
      (entmake
        (list
          '(0 . "LINE")
          '(100 . "AcDbEntity")
          '(8 . "0")
          '(62 . 256)
          '(100 . "AcDbLine")
          '(10 -50.0 10.0 0.0)
          '(11  50.0 10.0 0.0)
        )
      )
      ;; Gorunur 4 alan
      (ml:make-attdef "GORUNEN_KOD" "Etiket:"    "D1"      '(0.0  22.0 0.0) 16.0 0 2)
      (ml:make-attdef "MAHAL_AD"    "Mahal Adi:" "ODA"     '(0.0  -2.0 0.0) 13.0 0 7)
      (ml:make-attdef "ALAN"        "Alan:"      "0,00 m2" '(0.0 -19.0 0.0) 10.5 0 256)
      (ml:make-attdef "CEVRE"       "Cevre:"     "0,00 mt" '(0.0 -33.5 0.0) 10.5 0 256)

      ;; Gizli alanlar (MAHAL_TAG_V3 blok uyumlulugu + yeni imalat alanlari)
      (ml:make-attdef "OZEL_KOD"      "Serial ID:"     "1"    '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "BLOK"          "Blok:"          ""     '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "KAT"           "Kat:"           "Z"    '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "BIRIM"         "Etiket:"        "D1"   '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "TIPI"          "Tipi:"          "Kuru" '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "DUVAR_IMALAT"  "Duvar Imalati:" ""     '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "ZEMIN_KAPLAMA" "Zemin Kaplama:" ""     '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "TAVAN_IMALAT"  "Tavan Imalati:" ""     '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "YUKSEKLIK"     "Yukseklik:"     "2,90" '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "BENZER"        "Benzer:"        "1"    '(0.0 0.0 0.0) 5.0 1 256)
      (ml:make-attdef "SINIR_ID"      "Sinir ID:"      ""     '(0.0 0.0 0.0) 5.0 1 256)

      (entmake '((0 . "ENDBLK") (100 . "AcDbBlockEnd")))
    )
  )
)

(defun ml:make-attrib-ent (tag val basePt offPt hgt scl flags col / p)
  (setq p (list (+ (car basePt) (* (car offPt) scl))
                (+ (cadr basePt) (* (cadr offPt) scl))
                (if (caddr basePt) (caddr basePt) 0.0)))
  (entmake
    (list
      '(0 . "ATTRIB")
      '(100 . "AcDbEntity")
      (cons 8 *ml_lay_tag*)
      (cons 62 col)
      '(100 . "AcDbText")
      (cons 10 p)
      (cons 40 (* hgt scl))
      (cons 1 val)
      '(72 . 1)
      (cons 11 p)
      '(100 . "AcDbAttribute")
      (cons 2 tag)
      (cons 70 flags)
      '(74 . 2)
    )
  )
)

(defun ml:insert-tag (ptWcs scl gorunenKod serialStr ad alanStr cevreStr
                      blok kat birim tipi duvarStr zeminStr tavanStr yukStr sinirId / p blk)
  (setq p (list (car ptWcs) (cadr ptWcs) 0.0))
  (entmake
    (list
      '(0 . "INSERT")
      '(100 . "AcDbEntity")
      (cons 8 *ml_lay_tag*)
      '(100 . "AcDbBlockReference")
      '(66 . 1)
      (cons 2 *ml_blk_name*)
      (cons 10 p)
      (cons 41 scl)
      (cons 42 scl)
      (cons 43 scl)
      '(50 . 0.0)
    )
  )
  (ml:make-attrib-ent "GORUNEN_KOD"   gorunenKod p '(0.0  22.0 0.0) 16.0 scl 0 2)
  (ml:make-attrib-ent "MAHAL_AD"      ad         p '(0.0  -2.0 0.0) 13.0 scl 0 7)
  (ml:make-attrib-ent "ALAN"          alanStr    p '(0.0 -19.0 0.0) 10.5 scl 0 256)
  (ml:make-attrib-ent "CEVRE"         cevreStr   p '(0.0 -33.5 0.0) 10.5 scl 0 256)

  (ml:make-attrib-ent "OZEL_KOD"      serialStr  p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "BLOK"          blok       p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "KAT"           kat        p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "BIRIM"         birim      p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "TIPI"          tipi       p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "DUVAR_IMALAT"  duvarStr   p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "ZEMIN_KAPLAMA" zeminStr   p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "TAVAN_IMALAT"  tavanStr   p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "YUKSEKLIK"     yukStr     p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "BENZER"        "1"        p '(0.0 0.0 0.0) 5.0 scl 1 256)
  (ml:make-attrib-ent "SINIR_ID"      sinirId    p '(0.0 0.0 0.0) 5.0 scl 1 256)

  (entmake '((0 . "SEQEND")))
  (setq blk (entlast))
  (if blk (entupd blk))
  blk
)

(defun ml:get-xdata-alist (blkEnt / ed xd appData res item eqPos k v)
  ;; Eski surumlerde olusturulan bloklara sonradan eklenen imalat alanlarini XDATA'dan okur
  (setq res '())
  (setq ed (entget blkEnt (list *ml_xdata_app*)))
  (setq xd (assoc -3 ed))
  (if xd
    (progn
      (setq appData (assoc *ml_xdata_app* (cdr xd)))
      (if appData
        (foreach item (cdr appData)
          (if (= (car item) 1000)
            (progn
              (setq eqPos (vl-string-position 61 (cdr item)))
              (if eqPos
                (progn
                  (setq k (strcase (substr (cdr item) 1 eqPos)))
                  (setq v (substr (cdr item) (+ eqPos 2)))
                  (setq res (cons (cons k v) res))
                )
              )
            )
          )
        )
      )
    )
  )
  res
)

(defun ml:set-xdata-pairs (blkEnt newPairs / curList merged pair oldP ed xdList item)
  (regapp *ml_xdata_app*)
  (setq curList (ml:get-xdata-alist blkEnt))
  (setq merged curList)
  (foreach pair newPairs
    (setq oldP (assoc (car pair) merged))
    (if oldP
      (setq merged (subst pair oldP merged))
      (setq merged (cons pair merged))
    )
  )
  (setq xdList '())
  (foreach item merged
    (setq xdList (cons (cons 1000 (strcat (car item) "=" (cdr item))) xdList))
  )
  (setq ed (entget blkEnt (list *ml_xdata_app*)))
  (setq ed (vl-remove-if '(lambda (x) (= (car x) -3)) ed))
  (entmod (append ed (list (list -3 (cons *ml_xdata_app* xdList)))))
)

(defun ml:get-att (blkEnt tag / e ed found)
  ;; Tek bir attribute okur ve bulunca hemen durur
  (setq tag (strcase tag) e (entnext blkEnt) found nil)
  (while (and e (not found) (setq ed (entget e)) (/= (cdr (assoc 0 ed)) "SEQEND"))
    (if (and (= (cdr (assoc 0 ed)) "ATTRIB") (= (strcase (cdr (assoc 2 ed))) tag))
      (setq found (cdr (assoc 1 ed)))
    )
    (setq e (entnext e))
  )
  found
)

(defun ml:get-atts (blkEnt / e ed res xdList xpair)
  (setq res '() e (entnext blkEnt))
  (while (and e (setq ed (entget e)) (/= (cdr (assoc 0 ed)) "SEQEND"))
    (if (= (cdr (assoc 0 ed)) "ATTRIB")
      (setq res (cons (cons (strcase (cdr (assoc 2 ed))) (cdr (assoc 1 ed))) res))
    )
    (setq e (entnext e))
  )
  ;; Eski bloklarda ATTRIB olmayan yeni alanlar varsa XDATA'dan tamamla
  (setq xdList (ml:get-xdata-alist blkEnt))
  (foreach xpair xdList
    (if (not (assoc (car xpair) res))
      (setq res (cons xpair res))
    )
  )
  res
)

(defun ml:set-atts (blkEnt pairs / e ed tag pair changed foundTags missingPairs)
  ;; Tek geciste birden fazla attribute gunceller; eski blokta bulunmayan alanlari XDATA'ya yazar
  (setq e (entnext blkEnt) changed nil foundTags '())
  (while (and e (setq ed (entget e)) (/= (cdr (assoc 0 ed)) "SEQEND"))
    (if (= (cdr (assoc 0 ed)) "ATTRIB")
      (progn
        (setq tag  (strcase (cdr (assoc 2 ed))))
        (setq pair (assoc tag pairs))
        (if pair
          (progn
            (setq foundTags (cons tag foundTags))
            (if (/= (cdr (assoc 1 ed)) (cdr pair))
              (progn
                (entmod (subst (cons 1 (cdr pair)) (assoc 1 ed) ed))
                (setq changed T)
              )
            )
          )
        )
      )
    )
    (setq e (entnext e))
  )
  ;; Eski blokta olmayan alanlari (orn: DUVAR_IMALAT/ZEMIN_KAPLAMA/TAVAN_IMALAT) XDATA'ya kaydet
  (setq missingPairs '())
  (foreach pair pairs
    (if (not (member (strcase (car pair)) foundTags))
      (setq missingPairs (cons (cons (strcase (car pair)) (cdr pair)) missingPairs))
    )
  )
  (if missingPairs
    (progn
      (ml:set-xdata-pairs blkEnt missingPairs)
      (setq changed T)
    )
  )
  (if changed (entupd blkEnt))
  changed
)

(defun ml:rescale-blk (blkEnt newScl / ed oldScl ratio basePt e attEd p10 p11 new10 new11 newH)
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

(defun ml:set-blk-color (blkEnt col / ed curCol)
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

(defun ml:is-mahal-blk (ent / ed)
  (and ent
       (setq ed (entget ent))
       (= (cdr (assoc 0 ed)) "INSERT")
       (= (strcase (cdr (assoc 2 ed))) *ml_blk_name*)
  )
)

(defun ml:pick-layer-from-dwg (/ ent)
  (setvar "ERRNO" 0)
  (setq ent (car (entsel "\nMahal sinir Polyline layerindan bir cizgi secin (Iptal: ENTER): ")))
  (if ent
    (progn
      (setq *ml_src_lay* (cdr (assoc 8 (entget ent))))
      (princ (strcat "\nHedef layer ayarlandi: " *ml_src_lay*))
    )
    (princ "\nLayer degistirilmedi.")
  )
)

;;; ----------------------------------------------------------------------------
;;; HIZLI GEOMETRI & ONBELLEKLI POLYLINE ARAMA (LAZY VLAX + SINGLE ENTGET)
;;; ----------------------------------------------------------------------------

(defun ml:poly-closed-fast-p (ed / f70 firstPt lastPt cnt item)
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

(defun ml:pt-in-poly-raw (pt2d pts / px py inside n i j xi yi xj yj)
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

(defun ml:get-geom (ent / ed aCm2 pCm endP oldEcho res)
  (setq res nil)
  (if (and ent (setq ed (entget ent)) (= (cdr (assoc 0 ed)) "LWPOLYLINE"))
    (progn
      (if (boundp 'vlax-curve-getArea)
        (progn
          (setq aCm2 (vl-catch-all-apply 'vlax-curve-getArea (list ent)))
          (setq endP (vl-catch-all-apply 'vlax-curve-getEndParam (list ent)))
          (setq pCm  (if (numberp endP)
                       (vl-catch-all-apply 'vlax-curve-getDistAtParam (list ent endP))
                       nil))
          (if (and (numberp aCm2) (numberp pCm))
            (setq res (cons (/ (abs aCm2) 10000.0) (/ (abs pCm) 100.0)))
          )
        )
      )
      (if (null res)
        (progn
          (setq oldEcho (getvar "CMDECHO"))
          (setvar "CMDECHO" 0)
          (vl-catch-all-apply 'vl-cmdf (list "_.AREA" "_O" ent))
          (setvar "CMDECHO" oldEcho)
          (if (and (numberp (getvar "AREA")) (> (getvar "AREA") 0.0))
            (setq res (cons (/ (getvar "AREA") 10000.0) (/ (getvar "PERIMETER") 100.0)))
          )
        )
      )
    )
  )
  res
)

(defun ml:build-poly-cache (layName / ss i ent ed f70 closedFlag pts ptCnt item
                                      x y minX maxX minY maxY firstPt lastPt
                                      hnd extr stdExtr cache)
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
                (setq hnd     (cdr (assoc 5 ed)))
                (setq extr    (cdr (assoc 210 ed)))
                (setq stdExtr (or (null extr) (equal extr '(0.0 0.0 1.0) 1e-6)))
                (setq cache
                  (cons
                    (list ent hnd (reverse pts) minX maxX minY maxY stdExtr)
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

(defun ml:find-poly-in-cache (ptWcs cache / item ent ptOcs px py geom bestRes bestArea)
  (setq bestRes nil bestArea nil)
  (foreach item cache
    (setq ent (nth 0 item))
    (if (nth 7 item)
      (setq px (car ptWcs) py (cadr ptWcs))
      (progn
        (setq ptOcs (trans ptWcs 0 ent))
        (setq px (car ptOcs) py (cadr ptOcs))
      )
    )
    (if (and (>= px (nth 3 item)) (<= px (nth 4 item))
             (>= py (nth 5 item)) (<= py (nth 6 item)))
      (if (ml:pt-in-poly-raw (list px py) (nth 2 item))
        (progn
          (setq geom (ml:get-geom ent))
          (if (and geom (> (car geom) 0.001)
                   (or (null bestArea) (< (car geom) bestArea)))
            (setq bestRes  (list ent (nth 1 item) (car geom) (cdr geom))
                  bestArea (car geom))
          )
        )
      )
    )
  )
  bestRes
)

(defun ml:find-poly-at-pt (ptWcs layName / cache)
  (setq cache (ml:build-poly-cache layName))
  (ml:find-poly-in-cache ptWcs cache)
)

;;; ----------------------------------------------------------------------------
;;; CIZIMDEN HIZLI SAYAC, ISTATISTIK VE KONTROL FONKSIYONLARI
;;; ----------------------------------------------------------------------------

(defun ml:count-blks (/ ss)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if ss (sslength ss) 0)
)

(defun ml:count-closed-polys (layName / ss i cnt)
  (setq cnt 0)
  (if (and layName (/= layName ""))
    (progn
      (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") (cons 8 layName))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (if (ml:poly-closed-fast-p (entget (ssname ss i)))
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

(defun ml:next-kayit-no (/ ss i ent n maxNo)
  (setq maxNo 0)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq n   (ml:extract-serial-num (ml:get-att ent "OZEL_KOD")))
        (if (> n maxNo) (setq maxNo n))
        (setq i (1+ i))
      )
    )
  )
  (1+ maxNo)
)

(defun ml:build-sinir-map (/ ss i ent hnd smap)
  (setq smap '())
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq hnd (ml:get-att ent "SINIR_ID"))
        (if (and hnd (/= hnd ""))
          (setq smap (cons (cons (strcase hnd) ent) smap))
        )
        (setq i (1+ i))
      )
    )
  )
  smap
)

(defun ml:get-dup-handles (/ ss i hnd allHnds)
  (setq allHnds '())
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq hnd (ml:get-att (ssname ss i) "SINIR_ID"))
        (if (and hnd (/= hnd ""))
          (setq allHnds (cons (strcase hnd) allHnds))
        )
        (setq i (1+ i))
      )
    )
  )
  (ml:find-dups-sorted allHnds)
)

(defun ml:refresh-orange-blks (dupList / ssAll j entAll edAll hndAll)
  (setq ssAll (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if ssAll
    (progn
      (setq j 0)
      (while (< j (sslength ssAll))
        (setq entAll (ssname ssAll j))
        (setq edAll  (entget entAll))
        (if (= (cdr (assoc 62 edAll)) 30)
          (progn
            (setq hndAll (ml:get-att entAll "SINIR_ID"))
            (if (and hndAll (/= hndAll "") (handent hndAll)
                     (not (member (strcase hndAll) dupList)))
              (ml:set-blk-color entAll 256)
            )
          )
        )
        (setq j (1+ j))
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; DCL PENCERELERI (Sola Hizali Yerel Basliklar, Yakin Hazir Listeler, Esit Butonlar)
;;; ----------------------------------------------------------------------------

(defun ml:write-dcl (/ path f)
  (setq path (strcat (getvar "TEMPPREFIX") "y_mahalliste_v9.dcl"))
  (setq f (open path "w"))
  (if (not f)
    nil
    (progn
      ;; 1. ANA PANEL
      (write-line "mahal_ana : dialog {" f)
      (write-line "  label = \"Y_MAHALLISTE - Mahal Listesi & Metraj Kontrol Paneli\";" f)
      (write-line "  : boxed_row { label = \"Durum Ozeti\";" f)
      (write-line "    : text { key = \"stat_lbl\"; value = \"\"; width = 70; }" f)
      (write-line "  }" f)
      (write-line "  : row {" f)
      ;; Sol Sutun: Konum ve Ayarlar (Native sola hizali label + tam dikey hiza)
      (write-line "    : boxed_column { label = \"Konum ve Ayarlar\"; width = 35; fixed_width = true;" f)
      (write-line "      : edit_box { key = \"blok\";  label = \"Blok Adi:\";      edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"kat\";   label = \"Kat Kodu:\";      edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"birim\"; label = \"Etiket:\";        edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"yuk\";   label = \"Yukseklik (m):\"; edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"olcek\"; label = \"Etiket Olcegi:\"; edit_width = 16; }" f)
      (write-line "      : toggle   { key = \"autobirim\"; label = \"Her tikta Etiket +1 artsin\"; }" f)
      (write-line "      : text     { value = \"  (Orn: D1 -> D2 -> D3 | 101 -> 102)\"; }" f)
      (write-line "      : text     { key = \"preview\"; value = \"\"; width = 33; }" f)
      (write-line "    }" f)
      ;; Sag Sutun: Mahal ve Imalat (Hazir Ad / Hazir Tip kutusuna yakin, digerleri sola hizali)
      (write-line "    : boxed_column { label = \"Mahal ve Imalat\"; width = 35; fixed_width = true;" f)
      (write-line "      : edit_box { key = \"ad\"; label = \"Mahal Adi:\"; edit_width = 16; }" f)
      (write-line "      : row {" f)
      (write-line "        : spacer { width = 1; }" f)
      (write-line "        : popup_list { key = \"ad_preset\"; label = \"Hazir Ad:\"; edit_width = 16; fixed_width = true; }" f)
      (write-line "      }" f)
      (write-line "      : edit_box { key = \"tipi\"; label = \"Mahal Tipi:\"; edit_width = 16; }" f)
      (write-line "      : row {" f)
      (write-line "        : spacer { width = 1; }" f)
      (write-line "        : popup_list { key = \"tipi_preset\"; label = \"Hazir Tip:\"; edit_width = 16; fixed_width = true; }" f)
      (write-line "      }" f)
      (write-line "      : edit_box { key = \"duvar\"; label = \"Duvar Imalati:\"; edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"zemin\"; label = \"Zemin Kaplama:\"; edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"tavan\"; label = \"Tavan Imalati:\"; edit_width = 16; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      ;; Hedef Layer Bandi
      (write-line "  : boxed_column { label = \"Mahal Sinir Layeri\";" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : edit_box { key = \"srclay\"; label = \"Hedef Layer:\"; edit_width = 32; }" f)
      (write-line "      : button   { key = \"picklay\"; label = \"Cizimden Sec >\"; width = 22; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      ;; Islem Butonlari (3x2 Tam Esit ve Hizali Izgara)
      (write-line "  : boxed_column { label = \"Islemler\";" f)
      (write-line "    : row {" f)
      (write-line "      : button { key = \"btn_ekle\";    label = \"+ Mahal Ekle\"; is_default = true; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_kopyala\"; label = \"Kopyalama\"; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_duzenle\"; label = \"Duzenle (Tekli/Toplu)\"; width = 22; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row {" f)
      (write-line "      : button { key = \"btn_sirala\";   label = \"Sirala (No Ver)\"; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_bagla\";    label = \"Sinir Bagla\"; width = 22; fixed_width = true; }" f)
      (write-line "      : spacer { width = 1; }" f)
      (write-line "      : button { key = \"btn_guncelle\"; label = \"Alan/Cevre Guncelle\"; width = 22; fixed_width = true; }" f)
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

      ;; 2. TEKLI DUZENLEME PENCERESI
      (write-line "mahal_duzenle_tek : dialog {" f)
      (write-line "  label = \"Mahal Duzenle - Tekli Kayit\";" f)
      (write-line "  : boxed_column { label = \"Mevcut Kayit Ozeti (Salt Okunur)\";" f)
      (write-line "    : text { key = \"ozet1\"; value = \"\"; width = 70; }" f)
      (write-line "    : text { key = \"ozet2\"; value = \"\"; width = 70; }" f)
      (write-line "  }" f)
      (write-line "  : row {" f)
      (write-line "    : boxed_column { label = \"Konum ve Ayarlar\"; width = 35; fixed_width = true;" f)
      (write-line "      : edit_box { key = \"blok\";  label = \"Blok Adi:\";      edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"kat\";   label = \"Kat Kodu:\";      edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"birim\"; label = \"Etiket:\";        edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"yuk\";   label = \"Yukseklik (m):\"; edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"olcek\"; label = \"Etiket Olcegi:\"; edit_width = 16; }" f)
      (write-line "      : spacer   { height = 1; }" f)
      (write-line "    }" f)
      (write-line "    : boxed_column { label = \"Mahal ve Imalat\"; width = 35; fixed_width = true;" f)
      (write-line "      : edit_box { key = \"ad\"; label = \"Mahal Adi:\"; edit_width = 16; }" f)
      (write-line "      : row {" f)
      (write-line "        : spacer { width = 1; }" f)
      (write-line "        : popup_list { key = \"ad_preset\"; label = \"Hazir Ad:\"; edit_width = 16; fixed_width = true; }" f)
      (write-line "      }" f)
      (write-line "      : edit_box { key = \"tipi\"; label = \"Mahal Tipi:\"; edit_width = 16; }" f)
      (write-line "      : row {" f)
      (write-line "        : spacer { width = 1; }" f)
      (write-line "        : popup_list { key = \"tipi_preset\"; label = \"Hazir Tip:\"; edit_width = 16; fixed_width = true; }" f)
      (write-line "      }" f)
      (write-line "      : edit_box { key = \"duvar\"; label = \"Duvar Imalati:\"; edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"zemin\"; label = \"Zemin Kaplama:\"; edit_width = 16; }" f)
      (write-line "      : edit_box { key = \"tavan\"; label = \"Tavan Imalati:\"; edit_width = 16; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      (write-line "  : row {" f)
      (write-line "    : button { key = \"cancel\"; label = \"Vazgec\"; is_cancel = true; width = 18; fixed_width = true; }" f)
      (write-line "    : spacer { width = 1; }" f)
      (write-line "    : button { key = \"accept\"; label = \"Kaydet\"; is_default = true; width = 18; fixed_width = true; }" f)
      (write-line "  }" f)
      (write-line "}" f)
      (write-line "" f)

      ;; 3. TOPLU DUZENLEME PENCERESI
      (write-line "mahal_duzenle_toplu : dialog {" f)
      (write-line "  label = \"Toplu Mahal Duzenle\";" f)
      (write-line "  : text { key = \"info\"; value = \"\"; width = 66; }" f)
      (write-line "  : boxed_column { label = \"Konum ve Adlandirma (Yalnizca isaretli alanlar guncellenir)\";" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_blok\"; label = \"Blok Adi\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"blok\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(bos = temizler)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_kat\"; label = \"Kat Kodu\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"kat\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(B1, Z, K1, CT, T)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_birim\"; label = \"Etiket\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"birim\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(tumune ayni ad)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : text { value = \"  Not: Sirali numaralandirma icin ana paneldeki 'Sirala (No Ver)' aracini kullanin.\"; }" f)
      (write-line "  }" f)
      (write-line "  : boxed_column { label = \"Mahal ve Imalat Ozellikleri (Yalnizca isaretli alanlar guncellenir)\";" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle     { key = \"chk_ad\"; label = \"Mahal Adi\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box   { key = \"ad\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : popup_list { key = \"ad_preset\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle     { key = \"chk_tipi\"; label = \"Mahal Tipi\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box   { key = \"tipi\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : popup_list { key = \"tipi_preset\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_duvar\"; label = \"Duvar Imalati\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"duvar\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(bos = temizler)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_zemin\"; label = \"Zemin Kaplama\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"zemin\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(bos = temizler)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_tavan\"; label = \"Tavan Imalati\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"tavan\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(bos = temizler)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_yuk\"; label = \"Yukseklik (m)\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"yuk\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(orn: 2,90)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "    : row { children_alignment = centered;" f)
      (write-line "      : toggle   { key = \"chk_olcek\"; label = \"Etiket Olcegi\"; width = 20; fixed_width = true; }" f)
      (write-line "      : edit_box { key = \"olcek\"; edit_width = 22; fixed_width = true; }" f)
      (write-line "      : text     { value = \"(orn: 1,00)\"; width = 18; fixed_width = true; }" f)
      (write-line "    }" f)
      (write-line "  }" f)
      (write-line "  : row {" f)
      (write-line "    : button { key = \"cancel\"; label = \"Vazgec\"; is_cancel = true; width = 18; fixed_width = true; }" f)
      (write-line "    : spacer { width = 1; }" f)
      (write-line "    : button { key = \"accept\"; label = \"Uygula\"; is_default = true; width = 18; fixed_width = true; }" f)
      (write-line "  }" f)
      (write-line "}" f)

      (close f)
      path
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 1: MAHAL EKLE (Onbellekli - Buyuk Dosyalarda Anlik Tepki)
;;; ----------------------------------------------------------------------------

(defun ml:run-ekle (/ *error* oldEcho oldLay polyCache sinirMap nextNo loop res ptWcs match
                      hnd hndKey existPair existBlk existAtts ans aM2 pMt
                      curSer serialStr gorunenKod alanStr cevreStr
                      newBlk prevBirim nextBirim undoItem tmpStr)
  (setq oldEcho (getvar "CMDECHO"))
  (setq oldLay  (getvar "CLAYER"))
  (defun *error* (msg)
    (if oldLay  (setvar "CLAYER"  oldLay))
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (ml:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (setq polyCache (ml:build-poly-cache *ml_src_lay*))
  (setq sinirMap  (ml:build-sinir-map))
  (setq nextNo    (ml:next-kayit-no))

  (if (null polyCache)
    (princ (strcat "\n[UYARI] '" *ml_src_lay* "' layerinda kapali Polyline gorunmuyor! [L] ile dogru layeri secebilirsiniz."))
  )

  (setq loop T)
  (while loop
    (setq serialStr  (itoa nextNo))
    (setq gorunenKod (ml:make-gorunen-kod *ml_blok* *ml_kat* *ml_birim* serialStr))

    (princ
      (strcat
        "\n[EKLE] Etiket:" gorunenKod
        " | Ad:" *ml_ad*
        " | Tip:" *ml_tipi*
        " | Artis:" (if (= *ml_auto_birim* "1") "ACIK" "SABIT")
        " | Serial:" serialStr
        " | Layer:" *ml_src_lay*
      )
    )
    (initget "Ad Tip Etiket Kat Blok OtoArtir GeriAl Layer Panel")
    (setq res (getpoint "\nMahal ici tikla veya [Ad/Tip/Etiket/Kat/Blok/OtoArtir/GeriAl/Layer/Panel]: "))

    (cond
      ((or (null res) (= res "Panel"))
        (setq loop nil)
      )
      ((= res "Ad")
        (setq tmpStr (ml:trim (getstring T (strcat "\nMahal Adi (ODA/SALON/BANYO/WC) <" *ml_ad* ">: "))))
        (if (/= tmpStr "") (setq *ml_ad* (strcase tmpStr)))
      )
      ((= res "Tip")
        (setq tmpStr (ml:trim (getstring T (strcat "\nMahal Tipi (Kuru/Islak/Ortak veya ozel) <" *ml_tipi* ">: "))))
        (if (/= tmpStr "") (setq *ml_tipi* tmpStr))
      )
      ((= res "Etiket")
        (setq tmpStr (ml:trim (getstring T (strcat "\nEtiket (orn: D1, DAIRE 01, 101 - bos icin '-') <" *ml_birim* ">: "))))
        (cond ((= tmpStr "-") (setq *ml_birim* "")) ((/= tmpStr "") (setq *ml_birim* (strcase tmpStr))))
      )
      ((= res "Kat")
        (setq tmpStr (ml:trim (getstring T (strcat "\nKat Kodu (B1, Z, K1, CT, T) <" *ml_kat* ">: "))))
        (if (/= tmpStr "") (setq *ml_kat* (strcase tmpStr)))
      )
      ((= res "Blok")
        (setq tmpStr (ml:trim (getstring T (strcat "\nBlok Adi (bos icin '-') <" *ml_blok* ">: "))))
        (cond ((= tmpStr "-") (setq *ml_blok* "")) ((/= tmpStr "") (setq *ml_blok* (strcase tmpStr))))
      )
      ((= res "OtoArtir")
        (if (= *ml_auto_birim* "1")
          (progn (setq *ml_auto_birim* "0") (princ "\nEtiket artisi: SABIT (Ayni daire ici coklu mahal)"))
          (progn (setq *ml_auto_birim* "1") (princ "\nEtiket artisi: ACIK (Her tikta D1 -> D2 -> D3)"))
        )
      )
      ((= res "Layer")
        (ml:pick-layer-from-dwg)
        (setq polyCache (ml:build-poly-cache *ml_src_lay*))
      )
      ((= res "GeriAl")
        (if (null *ml_undo_stack*)
          (princ "\nGeri alinacak son islem yok.")
          (progn
            (setq undoItem (car *ml_undo_stack*))
            (setq *ml_undo_stack* (cdr *ml_undo_stack*))
            (if (and (nth 0 undoItem) (entget (nth 0 undoItem)))
              (entdel (nth 0 undoItem))
            )
            (setq *ml_birim* (nth 1 undoItem))
            (if (nth 2 undoItem)
              (setq sinirMap (vl-remove-if '(lambda (p) (equal (cdr p) (nth 0 undoItem))) sinirMap))
            )
            (setq nextNo (ml:next-kayit-no))
            (princ (strcat "\n<- Geri alindi! Etiket: " *ml_birim* " | Sonraki Serial: " (itoa nextNo)))
          )
        )
      )
      ;; --- ETIKET YERLESTIRME ---
      (T
        (setq ptWcs (trans res 1 0))
        (setq match (ml:find-poly-in-cache ptWcs polyCache))
        (if (not match)
          (princ (strcat "\n[UYARI] '" *ml_src_lay* "' layerinda bu noktayi kapsayan kapali Polyline bulunamadi! ([L] ile layer sec)"))
          (progn
            (setq hnd    (nth 1 match)
                  aM2    (nth 2 match)
                  pMt    (nth 3 match)
                  hndKey (strcase hnd))
            (setq alanStr  (strcat (ml:fmt-num aM2) " m2"))
            (setq cevreStr (strcat (ml:fmt-num pMt) " mt"))

            (setq existPair (assoc hndKey sinirMap))
            (setq existBlk  (if (and existPair (entget (cdr existPair))) (cdr existPair) nil))

            (if existBlk
              (progn
                (setq existAtts (ml:get-atts existBlk))
                (setq curSer    (ml:extract-serial-num (cdr (assoc "OZEL_KOD" existAtts))))
                (princ (strcat "\n[UYARI] Bu mahalde zaten etiket var: ["
                               (cdr (assoc "GORUNEN_KOD" existAtts)) "] "
                               (cdr (assoc "MAHAL_AD" existAtts))
                               " (Serial: " (itoa curSer) ")"))
                (initget "Evet Hayir")
                (setq ans (getkword "\nMevcut etiketin uzerine yazilsin mi? [Evet/Hayir] <Hayir>: "))
                (if (= ans "Evet")
                  (progn
                    (setq serialStr  (itoa (if (> curSer 0) curSer nextNo)))
                    (if (<= curSer 0) (setq nextNo (1+ nextNo)))
                    (setq gorunenKod (ml:make-gorunen-kod *ml_blok* *ml_kat* *ml_birim* serialStr))
                    (ml:set-atts existBlk
                      (list
                        (cons "GORUNEN_KOD"   gorunenKod)
                        (cons "OZEL_KOD"      serialStr)
                        (cons "BLOK"          *ml_blok*)
                        (cons "KAT"           *ml_kat*)
                        (cons "BIRIM"         *ml_birim*)
                        (cons "MAHAL_AD"      *ml_ad*)
                        (cons "TIPI"          *ml_tipi*)
                        (cons "DUVAR_IMALAT"  *ml_duvar*)
                        (cons "ZEMIN_KAPLAMA" *ml_zemin*)
                        (cons "TAVAN_IMALAT"  *ml_tavan*)
                        (cons "YUKSEKLIK"     (ml:fmt-num *ml_yuk*))
                        (cons "ALAN"          alanStr)
                        (cons "CEVRE"         cevreStr)
                      )
                    )
                    (ml:set-blk-color existBlk 256)
                    (princ (strcat "\n~ Guncellendi: [" gorunenKod "] " *ml_ad* " (Serial: " serialStr ")"))
                  )
                  (princ "\nIslem iptal edildi, sayaclar degismedi.")
                )
              )
              (progn
                (setq prevBirim  *ml_birim*)
                (setq serialStr  (itoa nextNo))
                (setq gorunenKod (ml:make-gorunen-kod *ml_blok* *ml_kat* *ml_birim* serialStr))

                (setq newBlk
                  (ml:insert-tag
                    ptWcs *ml_olcek* gorunenKod serialStr *ml_ad* alanStr cevreStr
                    *ml_blok* *ml_kat* *ml_birim* *ml_tipi*
                    *ml_duvar* *ml_zemin* *ml_tavan*
                    (ml:fmt-num *ml_yuk*) hnd
                  )
                )
                (setq sinirMap (cons (cons hndKey newBlk) sinirMap))
                (setq *ml_undo_stack* (cons (list newBlk prevBirim hndKey) *ml_undo_stack*))
                (setq nextNo (1+ nextNo))

                (princ (strcat "\n+ Eklendi: [" gorunenKod "] " *ml_ad* " (Serial: " serialStr ") -> "
                               (ml:fmt-num aM2) " m2 | " (ml:fmt-num pMt) " mt"))

                (if (= *ml_auto_birim* "1")
                  (progn
                    (setq nextBirim (ml:inc-birim *ml_birim*))
                    (if (= nextBirim *ml_birim*)
                      (princ (strcat "\n[BILGI] '" *ml_birim* "' sonunda rakam olmadigi icin artmadi (orn: D1 yazin)."))
                      (setq *ml_birim* nextBirim)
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
;;; ISLEM 2: DUZENLE (Tekli & Toplu - On Secim ve Kopyalama Sonrasi Destekli)
;;; ----------------------------------------------------------------------------

(defun ml:run-duzenle-tek (dclId ent / atts curBlok curKat curBirim curGor curAd curTip
                                       curDuvar curZemin curTavan curYuk
                                       curSer curSerStr curEtiketId curAlan curCevre curHnd curScl
                                       loopDlg ret vBlok vKat vBirim vAd vTip
                                       vDuvar vZemin vTavan vYuk vOlc
                                       nYuk nOlc errMsg newGorunen)
  (setq atts        (ml:get-atts ent))
  (setq curBlok     (if (cdr (assoc "BLOK" atts))          (cdr (assoc "BLOK" atts))          ""))
  (setq curKat      (if (cdr (assoc "KAT" atts))           (cdr (assoc "KAT" atts))           ""))
  (setq curBirim    (if (cdr (assoc "BIRIM" atts))         (cdr (assoc "BIRIM" atts))         ""))
  (setq curGor      (if (cdr (assoc "GORUNEN_KOD" atts))   (cdr (assoc "GORUNEN_KOD" atts))   ""))
  (setq curAd       (if (cdr (assoc "MAHAL_AD" atts))      (cdr (assoc "MAHAL_AD" atts))      ""))
  (setq curTip      (if (cdr (assoc "TIPI" atts))          (cdr (assoc "TIPI" atts))          "Kuru"))
  (setq curDuvar    (if (cdr (assoc "DUVAR_IMALAT" atts))  (cdr (assoc "DUVAR_IMALAT" atts))  ""))
  (setq curZemin    (if (cdr (assoc "ZEMIN_KAPLAMA" atts)) (cdr (assoc "ZEMIN_KAPLAMA" atts)) ""))
  (setq curTavan    (if (cdr (assoc "TAVAN_IMALAT" atts))  (cdr (assoc "TAVAN_IMALAT" atts))  ""))
  (setq curYuk      (if (cdr (assoc "YUKSEKLIK" atts))     (cdr (assoc "YUKSEKLIK" atts))     "2,90"))
  (setq curSer      (ml:extract-serial-num (cdr (assoc "OZEL_KOD" atts))))
  (setq curSerStr   (if (> curSer 0) (itoa curSer) (itoa (ml:next-kayit-no))))
  (setq curEtiketId (ml:make-etiket-id curBlok curKat curBirim curGor))
  (setq curAlan     (if (cdr (assoc "ALAN" atts))  (ml:fmt-num (ml:str->num (cdr (assoc "ALAN" atts))))  "0,00"))
  (setq curCevre    (if (cdr (assoc "CEVRE" atts)) (ml:fmt-num (ml:str->num (cdr (assoc "CEVRE" atts)))) "0,00"))
  (setq curHnd      (if (cdr (assoc "SINIR_ID" atts))      (cdr (assoc "SINIR_ID" atts))      ""))
  (setq curScl      (abs (cdr (assoc 41 (entget ent)))))
  (if (<= curScl 0.0) (setq curScl 1.0))

  (setq vBlok curBlok vKat curKat vBirim curBirim vAd curAd vTip curTip
        vDuvar curDuvar vZemin curZemin vTavan curTavan vYuk curYuk vOlc (ml:fmt-num curScl))

  (setq loopDlg T)
  (while loopDlg
    (if (not (new_dialog "mahal_duzenle_tek" dclId))
      (setq loopDlg nil)
      (progn
        (set_tile "ozet1" (strcat "Serial ID: " curSerStr "   |   Alan: " curAlan " m2   |   Cevre: " curCevre " mt"))
        (set_tile "ozet2"
          (if (and curHnd (/= curHnd "") (handent curHnd))
            (strcat "Etiket ID: " curEtiketId "   |   Sinir: Bagli (" curHnd ")")
            (strcat "Etiket ID: " curEtiketId "   |   Sinir: EKSIK/SILINMIS!")
          )
        )
        (start_list "ad_preset")   (mapcar 'add_list *ml_ad_presets*)  (end_list)
        (start_list "tipi_preset") (mapcar 'add_list *ml_tip_presets*) (end_list)

        (set_tile "blok"        vBlok)
        (set_tile "kat"         vKat)
        (set_tile "birim"       vBirim)
        (set_tile "yuk"         vYuk)
        (set_tile "olcek"       vOlc)
        (set_tile "ad"          vAd)
        (set_tile "ad_preset"   "0")
        (set_tile "tipi"        vTip)
        (set_tile "tipi_preset" "0")
        (set_tile "duvar"       vDuvar)
        (set_tile "zemin"       vZemin)
        (set_tile "tavan"       vTavan)

        (action_tile "ad_preset"
          "(if (> (atoi $value) 0) (set_tile \"ad\" (nth (atoi $value) *ml_ad_presets*)))"
        )
        (action_tile "tipi_preset"
          "(if (> (atoi $value) 0) (set_tile \"tipi\" (nth (atoi $value) *ml_tip_presets*)))"
        )
        (action_tile "accept"
          "(setq vBlok (get_tile \"blok\") vKat (get_tile \"kat\") vBirim (get_tile \"birim\")
                 vYuk (get_tile \"yuk\") vOlc (get_tile \"olcek\")
                 vAd (get_tile \"ad\") vTip (get_tile \"tipi\")
                 vDuvar (get_tile \"duvar\") vZemin (get_tile \"zemin\") vTavan (get_tile \"tavan\"))
           (done_dialog 1)"
        )
        (action_tile "cancel" "(done_dialog 0)")

        (setq ret (start_dialog))
        (if (= ret 1)
          (progn
            (setq nYuk (ml:str->num-strict vYuk))
            (setq nOlc (ml:str->num-strict vOlc))
            (setq errMsg nil)
            (cond
              ((= (ml:trim vAd) "")           (setq errMsg "Mahal Adi bos birakilamaz."))
              ((or (null nYuk) (<= nYuk 0.0)) (setq errMsg "Tavan Yuksekligi 0'dan buyuk gecerli bir sayi olmalidir (orn: 2,90)."))
              ((or (null nOlc) (<= nOlc 0.0)) (setq errMsg "Etiket Olcegi 0'dan buyuk gecerli bir sayi olmalidir (orn: 1,00)."))
            )
            (if errMsg
              (alert errMsg)
              (progn
                (setq vBlok  (strcase (ml:trim vBlok))
                      vKat   (strcase (ml:trim vKat))
                      vBirim (strcase (ml:trim vBirim))
                      vAd    (strcase (ml:trim vAd))
                      vTip   (ml:trim vTip)
                      vDuvar (ml:trim vDuvar)
                      vZemin (ml:trim vZemin)
                      vTavan (ml:trim vTavan))
                (setq newGorunen (ml:make-gorunen-kod vBlok vKat vBirim curSerStr))

                (ml:set-atts ent
                  (list
                    (cons "BLOK"          vBlok)
                    (cons "KAT"           vKat)
                    (cons "BIRIM"         vBirim)
                    (cons "MAHAL_AD"      vAd)
                    (cons "TIPI"          vTip)
                    (cons "DUVAR_IMALAT"  vDuvar)
                    (cons "ZEMIN_KAPLAMA" vZemin)
                    (cons "TAVAN_IMALAT"  vTavan)
                    (cons "YUKSEKLIK"     (ml:fmt-num nYuk))
                    (cons "OZEL_KOD"      curSerStr)
                    (cons "GORUNEN_KOD"   newGorunen)
                  )
                )
                (ml:rescale-blk ent nOlc)

                (princ (strcat "\n~ Guncellendi: [" newGorunen "] " vAd " (" vTip ") | Serial: " curSerStr))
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

(defun ml:run-duzenle-toplu (dclId ss headerInfo / cnt loopDlg ret i ent atts errMsg
                                                   cBlok cKat cBirim cAd cTip cDuvar cZemin cTavan cYuk cOlc
                                                   vBlok vKat vBirim vAd vTip vDuvar vZemin vTavan vYuk vOlc
                                                   nYuk nOlc curBlok curKat curBirim curSer curSerStr
                                                   newGorunen updPairs updCnt nextSer)
  (setq cnt (sslength ss))
  (setq cBlok "0" cKat "0" cBirim "0" cAd "0" cTip "0"
        cDuvar "0" cZemin "0" cTavan "0" cYuk "0" cOlc "0")
  (setq vBlok "" vKat "" vBirim "" vAd "" vTip ""
        vDuvar "" vZemin "" vTavan "" vYuk "" vOlc "")

  (setq loopDlg T)
  (while loopDlg
    (if (not (new_dialog "mahal_duzenle_toplu" dclId))
      (setq loopDlg nil)
      (progn
        (set_tile "info"
          (if (and headerInfo (/= headerInfo ""))
            headerInfo
            (strcat (itoa cnt) " adet mahal blogu secildi. Yalnizca isaretli alanlar degistirilir.")
          )
        )
        (start_list "ad_preset")   (mapcar 'add_list *ml_ad_presets*)  (end_list)
        (start_list "tipi_preset") (mapcar 'add_list *ml_tip_presets*) (end_list)

        (set_tile "chk_blok"    cBlok)   (set_tile "blok"   vBlok)
        (set_tile "chk_kat"     cKat)    (set_tile "kat"    vKat)
        (set_tile "chk_birim"   cBirim)  (set_tile "birim"  vBirim)
        (set_tile "chk_ad"      cAd)     (set_tile "ad"     vAd)
        (set_tile "ad_preset"   "0")
        (set_tile "chk_tipi"    cTip)    (set_tile "tipi"   vTip)
        (set_tile "tipi_preset" "0")
        (set_tile "chk_duvar"   cDuvar)  (set_tile "duvar"  vDuvar)
        (set_tile "chk_zemin"   cZemin)  (set_tile "zemin"  vZemin)
        (set_tile "chk_tavan"   cTavan)  (set_tile "tavan"  vTavan)
        (set_tile "chk_yuk"     cYuk)    (set_tile "yuk"    vYuk)
        (set_tile "chk_olcek"   cOlc)    (set_tile "olcek"  vOlc)

        (mode_tile "blok"        (if (= cBlok  "1") 0 1))
        (mode_tile "kat"         (if (= cKat   "1") 0 1))
        (mode_tile "birim"       (if (= cBirim "1") 0 1))
        (mode_tile "ad"          (if (= cAd    "1") 0 1))
        (mode_tile "ad_preset"   (if (= cAd    "1") 0 1))
        (mode_tile "tipi"        (if (= cTip   "1") 0 1))
        (mode_tile "tipi_preset" (if (= cTip   "1") 0 1))
        (mode_tile "duvar"       (if (= cDuvar "1") 0 1))
        (mode_tile "zemin"       (if (= cZemin "1") 0 1))
        (mode_tile "tavan"       (if (= cTavan "1") 0 1))
        (mode_tile "yuk"         (if (= cYuk   "1") 0 1))
        (mode_tile "olcek"       (if (= cOlc   "1") 0 1))

        (action_tile "chk_blok"    "(mode_tile \"blok\"   (if (= $value \"1\") 0 1))")
        (action_tile "chk_kat"     "(mode_tile \"kat\"    (if (= $value \"1\") 0 1))")
        (action_tile "chk_birim"   "(mode_tile \"birim\"  (if (= $value \"1\") 0 1))")
        (action_tile "chk_ad"      "(mode_tile \"ad\" (if (= $value \"1\") 0 1)) (mode_tile \"ad_preset\" (if (= $value \"1\") 0 1))")
        (action_tile "ad_preset"   "(if (> (atoi $value) 0) (set_tile \"ad\" (nth (atoi $value) *ml_ad_presets*)))")
        (action_tile "chk_tipi"    "(mode_tile \"tipi\" (if (= $value \"1\") 0 1)) (mode_tile \"tipi_preset\" (if (= $value \"1\") 0 1))")
        (action_tile "tipi_preset" "(if (> (atoi $value) 0) (set_tile \"tipi\" (nth (atoi $value) *ml_tip_presets*)))")
        (action_tile "chk_duvar"   "(mode_tile \"duvar\"  (if (= $value \"1\") 0 1))")
        (action_tile "chk_zemin"   "(mode_tile \"zemin\"  (if (= $value \"1\") 0 1))")
        (action_tile "chk_tavan"   "(mode_tile \"tavan\"  (if (= $value \"1\") 0 1))")
        (action_tile "chk_yuk"     "(mode_tile \"yuk\"    (if (= $value \"1\") 0 1))")
        (action_tile "chk_olcek"   "(mode_tile \"olcek\"  (if (= $value \"1\") 0 1))")

        (action_tile "accept"
          "(setq cBlok (get_tile \"chk_blok\")   vBlok (get_tile \"blok\")
                 cKat  (get_tile \"chk_kat\")    vKat  (get_tile \"kat\")
                 cBirim (get_tile \"chk_birim\") vBirim (get_tile \"birim\")
                 cAd   (get_tile \"chk_ad\")     vAd   (get_tile \"ad\")
                 cTip  (get_tile \"chk_tipi\")   vTip  (get_tile \"tipi\")
                 cDuvar (get_tile \"chk_duvar\") vDuvar (get_tile \"duvar\")
                 cZemin (get_tile \"chk_zemin\") vZemin (get_tile \"zemin\")
                 cTavan (get_tile \"chk_tavan\") vTavan (get_tile \"tavan\")
                 cYuk  (get_tile \"chk_yuk\")    vYuk  (get_tile \"yuk\")
                 cOlc  (get_tile \"chk_olcek\")  vOlc  (get_tile \"olcek\"))
           (done_dialog 1)"
        )
        (action_tile "cancel" "(done_dialog 0)")

        (setq ret (start_dialog))
        (if (= ret 1)
          (progn
            (setq errMsg nil nYuk nil nOlc nil)
            (cond
              ((and (= cBlok "0") (= cKat "0") (= cBirim "0") (= cAd "0") (= cTip "0")
                    (= cDuvar "0") (= cZemin "0") (= cTavan "0") (= cYuk "0") (= cOlc "0"))
                (setq errMsg "Degistirmek icin en az bir alani isaretleyin.")
              )
              ((and (= cKat "1") (= (ml:trim vKat) ""))
                (setq errMsg "Kat Kodu isaretlendi ancak bos birakildi (orn: B1, Z, K1).")
              )
              ((and (= cAd "1") (= (ml:trim vAd) ""))
                (setq errMsg "Mahal Adi isaretlendi ancak bos birakildi.")
              )
              ((and (= cTip "1") (= (ml:trim vTip) ""))
                (setq errMsg "Mahal Tipi isaretlendi ancak bos birakildi (orn: Kuru, Islak).")
              )
            )
            (if (and (null errMsg) (= cYuk "1"))
              (progn
                (setq nYuk (ml:str->num-strict vYuk))
                (if (or (null nYuk) (<= nYuk 0.0))
                  (setq errMsg "Tavan Yuksekligi 0'dan buyuk gecerli bir sayi olmalidir (orn: 2,90).")
                )
              )
            )
            (if (and (null errMsg) (= cOlc "1"))
              (progn
                (setq nOlc (ml:str->num-strict vOlc))
                (if (or (null nOlc) (<= nOlc 0.0))
                  (setq errMsg "Etiket Olcegi 0'dan buyuk gecerli bir sayi olmalidir (orn: 1,00).")
                )
              )
            )

            (if errMsg
              (alert errMsg)
              (progn
                (setq nextSer (ml:next-kayit-no))
                (setq i 0 updCnt 0)
                (while (< i cnt)
                  (setq ent      (ssname ss i))
                  (setq updPairs '())

                  (if (or (= cBlok "1") (= cKat "1") (= cBirim "1"))
                    (progn
                      (setq atts     (ml:get-atts ent))
                      (setq curBlok  (if (cdr (assoc "BLOK" atts))  (cdr (assoc "BLOK" atts))  ""))
                      (setq curKat   (if (cdr (assoc "KAT" atts))   (cdr (assoc "KAT" atts))   ""))
                      (setq curBirim (if (cdr (assoc "BIRIM" atts)) (cdr (assoc "BIRIM" atts)) ""))
                      (setq curSer   (ml:extract-serial-num (cdr (assoc "OZEL_KOD" atts))))
                      (if (> curSer 0)
                        (setq curSerStr (itoa curSer))
                        (progn (setq curSerStr (itoa nextSer)) (setq nextSer (1+ nextSer)))
                      )
                      (if (= cBlok  "1") (progn (setq curBlok  (strcase (ml:trim vBlok)))  (setq updPairs (cons (cons "BLOK"  curBlok)  updPairs))))
                      (if (= cKat   "1") (progn (setq curKat   (strcase (ml:trim vKat)))   (setq updPairs (cons (cons "KAT"   curKat)   updPairs))))
                      (if (= cBirim "1") (progn (setq curBirim (strcase (ml:trim vBirim))) (setq updPairs (cons (cons "BIRIM" curBirim) updPairs))))
                      (setq newGorunen (ml:make-gorunen-kod curBlok curKat curBirim curSerStr))
                      (setq updPairs (cons (cons "OZEL_KOD"    curSerStr)  updPairs))
                      (setq updPairs (cons (cons "GORUNEN_KOD" newGorunen) updPairs))
                    )
                  )
                  (if (= cAd    "1") (setq updPairs (cons (cons "MAHAL_AD"      (strcase (ml:trim vAd))) updPairs)))
                  (if (= cTip   "1") (setq updPairs (cons (cons "TIPI"          (ml:trim vTip))          updPairs)))
                  (if (= cDuvar "1") (setq updPairs (cons (cons "DUVAR_IMALAT"  (ml:trim vDuvar))        updPairs)))
                  (if (= cZemin "1") (setq updPairs (cons (cons "ZEMIN_KAPLAMA" (ml:trim vZemin))        updPairs)))
                  (if (= cTavan "1") (setq updPairs (cons (cons "TAVAN_IMALAT"  (ml:trim vTavan))        updPairs)))
                  (if (= cYuk   "1") (setq updPairs (cons (cons "YUKSEKLIK"     (ml:fmt-num nYuk))       updPairs)))

                  (if updPairs (ml:set-atts ent updPairs))
                  (if (= cOlc "1") (ml:rescale-blk ent nOlc))
                  (setq updCnt (1+ updCnt) i (1+ i))
                )
                (princ (strcat "\n~ " (itoa updCnt) " adet mahal blogu guvenle guncellendi."))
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

(defun ml:run-duzenle (dclId preSS headerInfo / ss)
  (if (and preSS (> (sslength preSS) 0))
    (setq ss preSS)
    (progn
      (princ "\nDuzenlenecek mahal bloklarini secin (1 veya birden fazla):")
      (setq ss (ssget (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
    )
  )
  (cond
    ((not ss) (princ "\nHicbir mahal blogu secilmedi."))
    ((= (sslength ss) 1) (ml:run-duzenle-tek dclId (ssname ss 0)))
    (T (ml:run-duzenle-toplu dclId ss headerInfo))
  )
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 3: SIRALA (ERRNO Korumali + GeriAl Destekli Tiklama Sirasi)
;;; ----------------------------------------------------------------------------

(defun ml:run-sirala (/ startStr curVal loop sel ent errNo atts blok kat
                        oldBirim oldGor oldOzel curSer curSerStr newGorunen hist cnt prev nextSer)
  (setq startStr
    (ml:trim
      (getstring T (strcat "\nBaslangic Etiket Kodu (orn: D1, DAIRE 01, 101, 1) <" *ml_birim* ">: "))
    )
  )
  (if (= startStr "")
    (setq curVal *ml_birim*)
    (setq curVal (strcase startStr))
  )
  (if (= (ml:inc-birim curVal) curVal)
    (princ (strcat "\n[UYARI] '" curVal "' sonunda rakam olmadigi icin artmayacaktir (orn: D1 veya 1 girin)."))
  )

  (setq nextSer (ml:next-kayit-no))
  (setq loop T cnt 0 hist '())
  (while loop
    (setvar "ERRNO" 0)
    (initget "GeriAl")
    (setq sel (entsel (strcat "\n[" curVal "] verilecek mahal blogunu tikla veya [GeriAl] (Cikis ENTER): ")))
    (cond
      ((= sel "GeriAl")
        (if (null hist)
          (princ "\nGeri alinacak adim yok.")
          (progn
            (setq prev (car hist) hist (cdr hist))
            (ml:set-atts (nth 0 prev)
              (list
                (cons "BIRIM"       (nth 1 prev))
                (cons "GORUNEN_KOD" (nth 2 prev))
                (cons "OZEL_KOD"    (nth 3 prev))
              )
            )
            (setq curVal (nth 4 prev))
            (setq cnt (max 0 (1- cnt)))
            (princ (strcat "\n<- Geri alindi. Tekrar siradaki kod: [" curVal "]"))
          )
        )
      )
      ((null sel)
        (setq errNo (getvar "ERRNO"))
        (if (= errNo 52)
          (setq loop nil)
          (princ "\nBlok yakalanamadi, metnin ustune tekrar tiklayin (cikmak icin ENTER).")
        )
      )
      (T
        (setq ent (car sel))
        (if (ml:is-mahal-blk ent)
          (progn
            (setq atts     (ml:get-atts ent))
            (setq blok     (if (cdr (assoc "BLOK" atts))        (cdr (assoc "BLOK" atts))        ""))
            (setq kat      (if (cdr (assoc "KAT" atts))         (cdr (assoc "KAT" atts))         ""))
            (setq oldBirim (if (cdr (assoc "BIRIM" atts))       (cdr (assoc "BIRIM" atts))       ""))
            (setq oldGor   (if (cdr (assoc "GORUNEN_KOD" atts)) (cdr (assoc "GORUNEN_KOD" atts)) ""))
            (setq oldOzel  (if (cdr (assoc "OZEL_KOD" atts))    (cdr (assoc "OZEL_KOD" atts))    ""))
            (setq curSer   (ml:extract-serial-num oldOzel))
            (if (> curSer 0)
              (setq curSerStr (itoa curSer))
              (progn (setq curSerStr (itoa nextSer)) (setq nextSer (1+ nextSer)))
            )

            (setq hist (cons (list ent oldBirim oldGor oldOzel curVal) hist))
            (setq newGorunen (ml:make-gorunen-kod blok kat curVal curSerStr))

            (ml:set-atts ent
              (list
                (cons "BIRIM"       curVal)
                (cons "GORUNEN_KOD" newGorunen)
                (cons "OZEL_KOD"    curSerStr)
              )
            )
            (princ (strcat "\n-> [" newGorunen "] "
                           (if (cdr (assoc "MAHAL_AD" atts)) (cdr (assoc "MAHAL_AD" atts)) "")
                           " (Serial: " curSerStr ")"))
            (setq curVal (ml:inc-birim curVal))
            (setq cnt (1+ cnt))
          )
          (princ "\nSecilen obje mahal blogu degil. Lutfen MAHAL etiketine tiklayin.")
        )
      )
    )
  )
  (princ (strcat "\nSiralama tamamlandi. Toplam " (itoa cnt) " mahal numaralandirildi."))
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 4: ALAN / CEVRE GUNCELLE (O(N log N) Cift Sinir + Tek Gecis Guncelleme)
;;; ----------------------------------------------------------------------------

(defun ml:run-guncelle (/ *error* oldEcho ss i ent hnd allHnds dupList
                          bndEnt geom okCnt errCnt dupCnt)
  (setq oldEcho (getvar "CMDECHO"))
  (defun *error* (msg)
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (ml:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )
  (setvar "CMDECHO" 0)

  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if (not ss)
    (alert "Cizimde henuz mahal blogu bulunamadi.")
    (progn
      (setq i 0 allHnds '())
      (while (< i (sslength ss))
        (setq hnd (ml:get-att (ssname ss i) "SINIR_ID"))
        (if (and hnd (/= hnd ""))
          (setq allHnds (cons (strcase hnd) allHnds))
        )
        (setq i (1+ i))
      )
      (setq dupList (ml:find-dups-sorted allHnds))

      (setq i 0 okCnt 0 errCnt 0 dupCnt 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq hnd (ml:get-att ent "SINIR_ID"))
        (cond
          ((and hnd (/= hnd "") (setq bndEnt (handent hnd)) (setq geom (ml:get-geom bndEnt)))
            (ml:set-atts ent
              (list
                (cons "ALAN"  (strcat (ml:fmt-num (car geom)) " m2"))
                (cons "CEVRE" (strcat (ml:fmt-num (cdr geom)) " mt"))
              )
            )
            (if (member (strcase hnd) dupList)
              (progn
                (ml:set-blk-color ent 30)
                (setq dupCnt (1+ dupCnt))
              )
              (ml:set-blk-color ent 256)
            )
            (setq okCnt (1+ okCnt))
          )
          (T
            (ml:set-blk-color ent 1)
            (setq errCnt (1+ errCnt))
          )
        )
        (setq i (1+ i))
      )
      (alert
        (strcat
          "Alan ve Cevre Guncelleme Sonucu:\n\n"
          "- Guncellenen mahal: " (itoa okCnt) "\n"
          "- Siniri eksik/silinmis (KIRMIZI): " (itoa errCnt) "\n"
          "- Kopya/cift sinira bagli (TURUNCU): " (itoa dupCnt)
          (if (or (> errCnt 0) (> dupCnt 0))
            "\n\nKirmizi veya turuncu bloklari secip 'Sinir Bagla' ile yeni sinirina baglayabilirsiniz."
            ""
          )
        )
      )
    )
  )
  (setvar "CMDECHO" oldEcho)
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 5: AKILLI SINIR BAGLA & ORTAK OTO-BAGLAMA MOTORU
;;; ----------------------------------------------------------------------------

(defun ml:autobind-ss (ss forceNewSerials / polyCache ssAll j entAll serAll
                                            allSerials dupSerials maxSer
                                            totalCnt i blkEnt ed insPtWcs match
                                            curSer updPairs hnd aM2 pMt
                                            linkedList okCnt missCnt dupCnt newSerCnt
                                            dupList pair)
  (setq polyCache (ml:build-poly-cache *ml_src_lay*))
  (if (null polyCache)
    (progn
      (alert
        (strcat
          "'" *ml_src_lay* "' layerinda kapali Polyline bulunamadi!\n\n"
          "Ana paneldeki 'Cizimden Sec >' butonuyla dogru sinir layerini secip tekrar deneyin."
        )
      )
      nil
    )
    (progn
      (setq maxSer 0 allSerials '())
      (setq ssAll (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
      (if ssAll
        (progn
          (setq j 0)
          (while (< j (sslength ssAll))
            (setq entAll (ssname ssAll j))
            (setq serAll (ml:extract-serial-num (ml:get-att entAll "OZEL_KOD")))
            (if (> serAll maxSer) (setq maxSer serAll))
            (if (and (not forceNewSerials) (> serAll 0))
              (setq allSerials (cons serAll allSerials))
            )
            (setq j (1+ j))
          )
        )
      )
      (setq dupSerials (if forceNewSerials '() (ml:find-dups-sorted allSerials)))

      (setq totalCnt (sslength ss) i 0 okCnt 0 missCnt 0 dupCnt 0 newSerCnt 0 linkedList '())
      (while (< i totalCnt)
        (setq blkEnt   (ssname ss i))
        (setq ed       (entget blkEnt))
        (setq insPtWcs (trans (cdr (assoc 10 ed)) blkEnt 0))
        (setq match    (ml:find-poly-in-cache insPtWcs polyCache))
        (setq updPairs '())

        (if forceNewSerials
          (progn
            (setq maxSer (1+ maxSer))
            (setq updPairs (cons (cons "OZEL_KOD" (itoa maxSer)) updPairs))
            (setq newSerCnt (1+ newSerCnt))
          )
          (progn
            (setq curSer (ml:extract-serial-num (ml:get-att blkEnt "OZEL_KOD")))
            (if (or (<= curSer 0) (member curSer dupSerials))
              (progn
                (setq maxSer (1+ maxSer))
                (setq updPairs (cons (cons "OZEL_KOD" (itoa maxSer)) updPairs))
                (setq newSerCnt (1+ newSerCnt))
              )
              (setq updPairs (cons (cons "OZEL_KOD" (itoa curSer)) updPairs))
            )
          )
        )

        (if match
          (progn
            (setq hnd (nth 1 match)
                  aM2 (nth 2 match)
                  pMt (nth 3 match))
            (setq updPairs
              (append
                (list
                  (cons "SINIR_ID" hnd)
                  (cons "ALAN"     (strcat (ml:fmt-num aM2) " m2"))
                  (cons "CEVRE"    (strcat (ml:fmt-num pMt) " mt"))
                )
                updPairs
              )
            )
            (ml:set-atts blkEnt updPairs)
            (setq linkedList (cons (cons blkEnt (strcase hnd)) linkedList))
            (setq okCnt (1+ okCnt))
          )
          (progn
            (if updPairs (ml:set-atts blkEnt updPairs))
            (ml:set-blk-color blkEnt 1)
            (setq missCnt (1+ missCnt))
          )
        )
        (setq i (1+ i))
      )

      (setq dupList (ml:get-dup-handles))
      (foreach pair linkedList
        (if (member (cdr pair) dupList)
          (progn
            (ml:set-blk-color (car pair) 30)
            (setq dupCnt (1+ dupCnt))
          )
          (ml:set-blk-color (car pair) 256)
        )
      )
      (ml:refresh-orange-blks dupList)

      (list totalCnt okCnt missCnt dupCnt newSerCnt)
    )
  )
)

(defun ml:pick-boundary-for-one (blkEnt promptStr / loop bndSel bndEnt layActual geom hnd dupList)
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
        (if (and (/= (strcase layActual) (strcase *ml_src_lay*)) (/= *ml_src_lay* "*"))
          (princ (strcat "\n[REDDEDILDI] Secilen obje '" layActual "' layerinda! Hedef: '" *ml_src_lay* "'"))
          (if (setq geom (ml:get-geom bndEnt))
            (progn
              (setq hnd (cdr (assoc 5 (entget bndEnt))))
              (ml:set-atts blkEnt
                (list
                  (cons "SINIR_ID" hnd)
                  (cons "ALAN"     (strcat (ml:fmt-num (car geom)) " m2"))
                  (cons "CEVRE"    (strcat (ml:fmt-num (cdr geom)) " mt"))
                )
              )
              (setq dupList (ml:get-dup-handles))
              (if (member (strcase hnd) dupList)
                (ml:set-blk-color blkEnt 30)
                (ml:set-blk-color blkEnt 256)
              )
              (ml:refresh-orange-blks dupList)
              (princ (strcat "\n+ Elle baglandi -> " (ml:fmt-num (car geom)) " m2 | " (ml:fmt-num (cdr geom)) " mt"))
              (setq loop nil)
            )
            (princ "\nGecerli kapali sinir okunamadi.")
          )
        )
      )
    )
  )
)

(defun ml:run-bagla (preSS / *error* oldEcho ss res blkEnt oldHnd insPtWcs match)
  (setq oldEcho (getvar "CMDECHO"))
  (defun *error* (msg)
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (ml:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )
  (setvar "CMDECHO" 0)

  (if (and preSS (> (sslength preSS) 0))
    (setq ss preSS)
    (progn
      (princ "\nSinira baglanacak mahal bloklarini secin (1 veya birden fazla):")
      (setq ss (ssget (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
    )
  )

  (cond
    ((not ss)
      (princ "\nHicbir mahal blogu secilmedi.")
    )
    ((= (sslength ss) 1)
      (setq blkEnt   (ssname ss 0))
      (setq oldHnd   (if (ml:get-att blkEnt "SINIR_ID") (ml:get-att blkEnt "SINIR_ID") ""))
      (setq insPtWcs (trans (cdr (assoc 10 (entget blkEnt))) blkEnt 0))
      (setq match    (ml:find-poly-at-pt insPtWcs *ml_src_lay*))
      (if (and match (or (= oldHnd "") (/= (strcase (nth 1 match)) (strcase oldHnd))))
        (progn
          (setq res (ml:autobind-ss ss nil))
          (if res
            (princ (strcat "\n+ Oto-baglandi -> " (ml:fmt-num (nth 2 match)) " m2 | " (ml:fmt-num (nth 3 match)) " mt"))
          )
        )
        (ml:pick-boundary-for-one
          blkEnt
          (if match
            (strcat "\nBlok zaten altindaki sinira bagli. Farkli sinir sec ('" *ml_src_lay* "' - Iptal ENTER): ")
            (strcat "\nAltinda kapali sinir bulunamadi. '" *ml_src_lay* "' layerindan sinir sec (Iptal ENTER): ")
          )
        )
      )
    )
    (T
      (setq res (ml:autobind-ss ss nil))
      (if res
        (progn
          (princ
            (strcat
              "\n+ Toplu Oto-Baglama -> Secilen: " (itoa (nth 0 res))
              " | Baglanan: " (itoa (nth 1 res))
              " | Yeni Serial: " (itoa (nth 4 res))
              " | Eksik: " (itoa (nth 2 res))
              " | Cift: " (itoa (nth 3 res))
            )
          )
          (alert
            (strcat
              "Sinir Baglama Tamamlandi:\n\n"
              "- Secilen mahal blogu: " (itoa (nth 0 res)) "\n"
              "- Sinira baglanan ve guncellenen: " (itoa (nth 1 res)) "\n"
              "- Cakisan/kopya Serial ID yenilenen: " (itoa (nth 4 res)) "\n"
              "- Altinda sinir bulunamayan (KIRMIZI): " (itoa (nth 2 res)) "\n"
              "- Ayni sinira birden fazla dusen (TURUNCU): " (itoa (nth 3 res))
              (if (or (> (nth 2 res) 0) (> (nth 3 res) 0))
                "\n\nKirmizi bloklari odaya tasiyip tekrar 'Sinir Bagla' calistirabilir veya tek secip elle sinir gosterebilirsiniz."
                ""
              )
            )
          )
        )
      )
    )
  )

  (setvar "CMDECHO" oldEcho)
)

;;; ----------------------------------------------------------------------------
;;; ISLEM 6: KOPYALAMA (Kopyala + Oto-Bagla + Otomatik Duzenle)
;;; ----------------------------------------------------------------------------

(defun ml:run-kopyala (dclId preSS / *error* oldEcho oldCopyMode ss p1 lastBefore
                                     e ssNew res infoMsg)
  (setq oldEcho     (getvar "CMDECHO"))
  (setq oldCopyMode (getvar "COPYMODE"))
  (defun *error* (msg)
    (if (numberp oldCopyMode) (setvar "COPYMODE" oldCopyMode))
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (ml:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )

  (if (and preSS (> (sslength preSS) 0))
    (setq ss preSS)
    (progn
      (princ "\nKopyalanip yeni sinira baglanacak mahal bloklarini secin:")
      (setq ss (ssget (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
    )
  )

  (if (not ss)
    (princ "\nHicbir mahal blogu secilmedi.")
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
            (if (ml:is-mahal-blk e)
              (ssadd e ssNew)
            )
            (setq e (entnext e))
          )

          (if (= (sslength ssNew) 0)
            (princ "\nKopyalama tamamlanmadi.")
            (progn
              (princ (strcat "\n+ " (itoa (sslength ssNew)) " adet mahal blogu kopyalandi, sinirlar oto-baglaniyor..."))
              (setq res (ml:autobind-ss ssNew T))
              (if res
                (progn
                  (setq infoMsg
                    (strcat
                      (itoa (nth 0 res)) " kopyalandi -> Baglanan: " (itoa (nth 1 res))
                      " | Eksik(Kirmizi): " (itoa (nth 2 res))
                      " | Cift(Turuncu): " (itoa (nth 3 res))
                    )
                  )
                  (princ (strcat "\n" infoMsg))
                  (ml:run-duzenle dclId ssNew infoMsg)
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
;;; ISLEM 7: CSV DISA AKTAR (Dinamik Imalat Sutunlari, Direkt DWG Konumuna)
;;; ----------------------------------------------------------------------------

(defun ml:run-csv (/ ss i ent atts rows allKeys defPath fPath f row
                     serNum hnd etiketId etiketGrubu etiket
                     blok kat birim ad tipi duvar zemin tavan
                     alan cevre yuk totDuvar uniqueUnitCnt
                     hasDuvar hasZemin hasTavan hdrStr)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if (not ss)
    (alert "Cizimde disa aktarilacak mahal blogu bulunamadi.")
    (progn
      (setq rows '() allKeys '() i 0
            hasDuvar nil hasZemin nil hasTavan nil)
      (while (< i (sslength ss))
        (setq ent  (ssname ss i))
        (setq atts (ml:get-atts ent))
        (setq serNum (ml:extract-serial-num (cdr (assoc "OZEL_KOD" atts))))
        (setq hnd    (if (cdr (assoc "SINIR_ID" atts))      (cdr (assoc "SINIR_ID" atts))      ""))
        (setq etiket (if (cdr (assoc "GORUNEN_KOD" atts))   (cdr (assoc "GORUNEN_KOD" atts))   ""))
        (setq blok   (if (cdr (assoc "BLOK" atts))          (cdr (assoc "BLOK" atts))          ""))
        (setq kat    (if (cdr (assoc "KAT" atts))           (cdr (assoc "KAT" atts))           ""))
        (setq birim  (if (cdr (assoc "BIRIM" atts))         (cdr (assoc "BIRIM" atts))         ""))
        (setq ad     (if (cdr (assoc "MAHAL_AD" atts))      (cdr (assoc "MAHAL_AD" atts))      ""))
        (setq tipi   (if (cdr (assoc "TIPI" atts))          (cdr (assoc "TIPI" atts))          ""))
        (setq duvar  (ml:trim (if (cdr (assoc "DUVAR_IMALAT" atts))  (cdr (assoc "DUVAR_IMALAT" atts))  "")))
        (setq zemin  (ml:trim (if (cdr (assoc "ZEMIN_KAPLAMA" atts)) (cdr (assoc "ZEMIN_KAPLAMA" atts)) "")))
        (setq tavan  (ml:trim (if (cdr (assoc "TAVAN_IMALAT" atts))  (cdr (assoc "TAVAN_IMALAT" atts))  "")))
        (setq alan   (ml:str->num (cdr (assoc "ALAN" atts))))
        (setq cevre  (ml:str->num (cdr (assoc "CEVRE" atts))))
        (setq yuk    (ml:str->num (cdr (assoc "YUKSEKLIK" atts))))

        (if (/= duvar "") (setq hasDuvar T))
        (if (/= zemin "") (setq hasZemin T))
        (if (/= tavan "") (setq hasTavan T))

        (setq etiketGrubu (ml:extract-etiket-grubu (if (/= birim "") birim etiket)))
        (setq etiketId    (ml:make-etiket-id blok kat birim etiket))
        (setq allKeys     (cons (strcase etiketId) allKeys))

        (setq totDuvar (* cevre yuk))

        ;; Satir indeksleri (0..15):
        ;; 0:SERIAL_ID 1:SINIR_ID 2:ETIKET_ID 3:ETIKET_GRUBU 4:ETIKET 5:BLOK 6:KAT
        ;; 7:MAHAL_ADI 8:MAHAL_TIPI 9:DUVAR_IMALATI 10:ZEMIN_KAPLAMA 11:TAVAN_IMALATI
        ;; 12:ALAN_M2 13:CEVRE_MT 14:YUKSEKLIK_M 15:TOPLAM_DUVAR_M2
        (setq rows
          (cons
            (list serNum hnd etiketId etiketGrubu etiket blok kat ad tipi
                  duvar zemin tavan alan cevre yuk totDuvar)
            rows
          )
        )
        (setq i (1+ i))
      )

      ;; Dogal siralama: Once ETIKET, sonra ETIKET_ID, sonra SERIAL_ID
      (setq rows
        (vl-sort rows
          '(lambda (a b)
             (cond
               ((/= (strcase (nth 4 a)) (strcase (nth 4 b)))
                 (ml:nat-less-p (nth 4 a) (nth 4 b))
               )
               ((/= (strcase (nth 2 a)) (strcase (nth 2 b)))
                 (ml:nat-less-p (nth 2 a) (nth 2 b))
               )
               (T (< (nth 0 a) (nth 0 b)))
             )
           )
        )
      )

      (setq uniqueUnitCnt (ml:count-unique-sorted allKeys))
      (setq defPath (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_MahalListesi.csv"))

      (if (= (getvar "DWGTITLED") 1)
        (setq fPath defPath)
        (setq fPath (getfiled "Cizim henuz kaydedilmemis - CSV Konumu Secin" defPath "csv" 1))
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
              ;; Yalnizca dolu olan imalat sutunlarini MAHAL_TIPI sonrasina ekle
              (setq hdrStr
                (strcat
                  "SERIAL_ID;SINIR_ID;ETIKET_ID;ETIKET_GRUBU;ETIKET;BLOK;KAT;MAHAL_ADI;MAHAL_TIPI"
                  (if hasDuvar ";DUVAR_IMALATI" "")
                  (if hasZemin ";ZEMIN_KAPLAMA" "")
                  (if hasTavan ";TAVAN_IMALATI" "")
                  ";ALAN_M2;CEVRE_MT;YUKSEKLIK_M;TOPLAM_DUVAR_M2"
                )
              )
              (write-line hdrStr f)

              (foreach row rows
                (write-line
                  (strcat
                    (itoa         (nth 0 row))  ";" ; SERIAL_ID
                    (ml:csv-clean (nth 1 row))  ";" ; SINIR_ID
                    (ml:csv-clean (nth 2 row))  ";" ; ETIKET_ID
                    (ml:csv-clean (nth 3 row))  ";" ; ETIKET_GRUBU
                    (ml:csv-clean (nth 4 row))  ";" ; ETIKET
                    (ml:csv-clean (nth 5 row))  ";" ; BLOK
                    (ml:csv-clean (nth 6 row))  ";" ; KAT
                    (ml:csv-clean (nth 7 row))  ";" ; MAHAL_ADI
                    (ml:csv-clean (nth 8 row))      ; MAHAL_TIPI
                    (if hasDuvar (strcat ";" (ml:csv-clean (nth 9 row)))  "")
                    (if hasZemin (strcat ";" (ml:csv-clean (nth 10 row))) "")
                    (if hasTavan (strcat ";" (ml:csv-clean (nth 11 row))) "")
                    ";"
                    (ml:fmt-num   (nth 12 row)) ";" ; ALAN_M2
                    (ml:fmt-num   (nth 13 row)) ";" ; CEVRE_MT
                    (ml:fmt-num   (nth 14 row)) ";" ; YUKSEKLIK_M
                    (ml:fmt-num   (nth 15 row))     ; TOPLAM_DUVAR_M2
                  )
                  f
                )
              )
              (close f)
              (princ
                (strcat "\n+ Basarili! " (itoa (length rows)) " mahal ("
                        (itoa uniqueUnitCnt) " benzersiz etiket) kaydedildi: " fPath)
              )
              (alert
                (strcat
                  (itoa (length rows)) " adet mahal ("
                  (itoa uniqueUnitCnt) " benzersiz etiket) DWG klasorune kaydedildi:\n\n"
                  fPath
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

;;; ----------------------------------------------------------------------------
;;; ANA KOMUT: Y_MAHALLISTE (Sistemdeki TEK Komut!)
;;; ----------------------------------------------------------------------------

(defun ml:update-preview (/ b k u a s g)
  (setq b (strcase (ml:trim (get_tile "blok")))
        k (strcase (ml:trim (get_tile "kat")))
        u (strcase (ml:trim (get_tile "birim")))
        a (strcase (ml:trim (get_tile "ad"))))
  (if (= k "") (setq k *ml_kat*))
  (if (= a "") (setq a *ml_ad*))
  (setq s (itoa *ml_cached_next_ser*))
  (setq g (ml:make-gorunen-kod b k u s))
  (set_tile "preview" (strcat "Onizleme: [" g "] " a "  (Serial: " s ")"))
)

(defun ml:capture-main (retCode)
  (strcat
    "(setq *tmp_blok* (get_tile \"blok\") "
    "*tmp_kat* (get_tile \"kat\") "
    "*tmp_birim* (get_tile \"birim\") "
    "*tmp_ad* (get_tile \"ad\") "
    "*tmp_tip* (get_tile \"tipi\") "
    "*tmp_duvar* (get_tile \"duvar\") "
    "*tmp_zemin* (get_tile \"zemin\") "
    "*tmp_tavan* (get_tile \"tavan\") "
    "*tmp_yuk* (get_tile \"yuk\") "
    "*tmp_olc* (get_tile \"olcek\") "
    "*tmp_autoB* (get_tile \"autobirim\") "
    "*tmp_lay* (get_tile \"srclay\")) "
    "(done_dialog " (itoa retCode) ")"
  )
)

(defun ml:validate-and-save-main (/ nYuk nOlc errMsg)
  (setq nYuk (ml:str->num-strict *tmp_yuk*))
  (setq nOlc (ml:str->num-strict *tmp_olc*))
  (setq errMsg nil)
  (cond
    ((or (null nYuk) (<= nYuk 0.0)) (setq errMsg "Yukseklik 0'dan buyuk gecerli bir sayi olmalidir (orn: 2,90)."))
    ((or (null nOlc) (<= nOlc 0.0)) (setq errMsg "Etiket Olcegi 0'dan buyuk gecerli bir sayi olmalidir (orn: 1,00)."))
  )
  (if errMsg
    (progn (alert errMsg) nil)
    (progn
      (setq *ml_blok*       (strcase (ml:trim *tmp_blok*))
            *ml_kat*        (if (/= (ml:trim *tmp_kat*) "") (strcase (ml:trim *tmp_kat*)) *ml_kat*)
            *ml_birim*      (strcase (ml:trim *tmp_birim*))
            *ml_ad*         (if (/= (ml:trim *tmp_ad*) "") (strcase (ml:trim *tmp_ad*)) *ml_ad*)
            *ml_tipi*       (if (/= (ml:trim *tmp_tip*) "") (ml:trim *tmp_tip*) *ml_tipi*)
            *ml_duvar*      (ml:trim *tmp_duvar*)
            *ml_zemin*      (ml:trim *tmp_zemin*)
            *ml_tavan*      (ml:trim *tmp_tavan*)
            *ml_yuk*        nYuk
            *ml_olcek*      nOlc
            *ml_auto_birim* *tmp_autoB*
            *ml_src_lay*    (if (/= (ml:trim *tmp_lay*) "") (ml:trim *tmp_lay*) *ml_src_lay*))
      T
    )
  )
)

(defun c:Y_MAHALLISTE (/ *error* preSS dclPath dclId loopMain ret blkCnt plCnt selCnt saveOk
                         *tmp_blok* *tmp_kat* *tmp_birim* *tmp_ad* *tmp_tip*
                         *tmp_duvar* *tmp_zemin* *tmp_tavan*
                         *tmp_yuk* *tmp_olc* *tmp_autoB* *tmp_lay*)
  (defun *error* (msg)
    (ml:cleanup-dcl)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[HATA] " msg))
    )
    (princ)
  )

  ;; Komuttan once secilmis mahal bloklarini yakala ve pickfirst'i temizle
  (setq preSS (ssget "_I" (list '(0 . "INSERT") (cons 2 *ml_blk_name*))))
  (if preSS (sssetfirst nil nil))

  (ml:ensure-block)
  (setq dclPath (ml:write-dcl))
  (setq *ml_active_dcl_path* dclPath)

  (if (not dclPath)
    (princ "\n[HATA] Gecici DCL dosyasi olusturulamadi.")
    (progn
      (setq dclId (load_dialog dclPath))
      (setq *ml_active_dcl_id* dclId)
      (if (< dclId 0)
        (princ "\n[HATA] Y_MAHALLISTE ana paneli yuklenemedi.")
        (progn
          (setq loopMain T)
          (while loopMain
            (if (not (new_dialog "mahal_ana" dclId))
              (setq loopMain nil)
              (progn
                (setq blkCnt (ml:count-blks))
                (setq plCnt  (ml:count-closed-polys *ml_src_lay*))
                (setq selCnt (if preSS (sslength preSS) 0))
                (setq *ml_cached_next_ser* (ml:next-kayit-no))

                (set_tile "stat_lbl"
                  (if (> selCnt 0)
                    (strcat
                      "Kayitli: " (itoa blkCnt)
                      "   |   Secili: " (itoa selCnt)
                      "   |   Layer PL: " (itoa plCnt)
                      "   |   Serial: " (itoa *ml_cached_next_ser*)
                    )
                    (strcat
                      "Kayitli Mahal: " (itoa blkCnt)
                      "   |   Layerda Kapali PL: " (itoa plCnt)
                      "   |   Siradaki Serial: " (itoa *ml_cached_next_ser*)
                    )
                  )
                )
                (start_list "ad_preset")   (mapcar 'add_list *ml_ad_presets*)  (end_list)
                (start_list "tipi_preset") (mapcar 'add_list *ml_tip_presets*) (end_list)

                (set_tile "blok"        *ml_blok*)
                (set_tile "kat"         *ml_kat*)
                (set_tile "birim"       *ml_birim*)
                (set_tile "yuk"         (ml:fmt-num *ml_yuk*))
                (set_tile "olcek"       (ml:fmt-num *ml_olcek*))
                (set_tile "ad"          *ml_ad*)
                (set_tile "ad_preset"   "0")
                (set_tile "tipi"        *ml_tipi*)
                (set_tile "tipi_preset" "0")
                (set_tile "duvar"       *ml_duvar*)
                (set_tile "zemin"       *ml_zemin*)
                (set_tile "tavan"       *ml_tavan*)
                (set_tile "autobirim"   *ml_auto_birim*)
                (set_tile "srclay"      *ml_src_lay*)
                (ml:update-preview)

                ;; Canli onizleme ve hazir liste baglantilari
                (action_tile "blok"  "(ml:update-preview)")
                (action_tile "kat"   "(ml:update-preview)")
                (action_tile "birim" "(ml:update-preview)")
                (action_tile "ad"    "(ml:update-preview)")
                (action_tile "ad_preset"
                  "(if (> (atoi $value) 0) (progn (set_tile \"ad\" (nth (atoi $value) *ml_ad_presets*)) (ml:update-preview)))"
                )
                (action_tile "tipi_preset"
                  "(if (> (atoi $value) 0) (set_tile \"tipi\" (nth (atoi $value) *ml_tip_presets*)))"
                )

                ;; Butonlar
                (action_tile "picklay"      (ml:capture-main 10))
                (action_tile "btn_ekle"     (ml:capture-main 1))
                (action_tile "btn_kopyala"  (ml:capture-main 7))
                (action_tile "btn_duzenle"  (ml:capture-main 2))
                (action_tile "btn_sirala"   (ml:capture-main 3))
                (action_tile "btn_bagla"    (ml:capture-main 5))
                (action_tile "btn_guncelle" (ml:capture-main 4))
                (action_tile "btn_csv"      (ml:capture-main 6))
                (action_tile "cancel"       "(done_dialog 0)")

                (setq ret (start_dialog))
                (cond
                  ((= ret 0) (setq loopMain nil))
                  (T
                    (setq saveOk (ml:validate-and-save-main))
                    (if saveOk
                      (cond
                        ((= ret 10) (ml:pick-layer-from-dwg))
                        ((= ret 1)  (setq preSS nil) (ml:run-ekle))
                        ((= ret 7)  (ml:run-kopyala dclId preSS) (setq preSS nil))
                        ((= ret 2)  (ml:run-duzenle dclId preSS nil) (setq preSS nil))
                        ((= ret 3)  (setq preSS nil) (ml:run-sirala))
                        ((= ret 5)  (ml:run-bagla preSS) (setq preSS nil))
                        ((= ret 4)  (setq preSS nil) (ml:run-guncelle))
                        ((= ret 6)  (ml:run-csv))
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
      (ml:cleanup-dcl)
    )
  )
  (princ)
)

(princ "\n[Y_MAHALLISTE] Yuklendi (v9). Baslatmak icin komut satirina Y_MAHALLISTE yazin.")
(princ)
