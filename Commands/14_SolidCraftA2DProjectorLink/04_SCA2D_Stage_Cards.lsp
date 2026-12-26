;;; ============================================================================
;;; 04_SCA2D_Stage_Cards.lsp - Unified 5-Card MText Creation, Parsing & 3-Way Sync
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 3 - Hardened Schema-Driven MText Card Engine
;;; Commands : SC2D-CARDS-DEMO, SC2D-CARDS-VALIDATE
;;; Hardening:
;;;   - Safe REMOVED_IN_SC check (vl-string-search, NEVER unescaped wcmatch [...])
;;;   - Preserves leading indentation on Card 5 NODE_TREE during parse/validate
;;;   - Preserves positional TAB cells (empty cells never shift subsequent cols)
;;;   - In-place position-preserving updates via sca2d:card-upsert / update-cluster
;;;   - Preserves Card 1 SC_LINK: banner across SC2D-CARDS-VALIDATE & S2D edits
;;;   - Key-safe 3-way merge (never corrupts lookup key on repeated S2SYNC!)
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-LAST-BOX-CHARS*)) (setq *SCA2D-LAST-BOX-CHARS* 120))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: LOW-LEVEL STRING, COLOR & MTEXT FORMATTING PRIMITIVES
;;; ----------------------------------------------------------------------------

(defun sca2d:str-repeat (ch n / out)
  (setq out "" n (max 0 (fix n)))
  (while (> n 0)
    (setq out (strcat out ch) n (1- n))
  )
  out
)

(defun sca2d:str-join (sep lst / out item)
  (setq out "")
  (foreach item lst
    (if (= out "")
      (setq out (if (= (type item) 'STR) item (vl-princ-to-string item)))
      (setq out (strcat out sep (if (= (type item) 'STR) item (vl-princ-to-string item))))
    )
  )
  out
)

(defun sca2d:str-split (str delim / pos out dlen)
  (setq out nil dlen (strlen delim))
  (if (and str (= (type str) 'STR))
    (progn
      (while (setq pos (vl-string-search delim str))
        (setq out (cons (substr str 1 pos) out)
              str (substr str (+ pos dlen 1)))
      )
      (setq out (cons str out))
    )
  )
  (reverse out)
)

(defun sca2d:str-split-lines (txt / norm)
  (if (and txt (= (type txt) 'STR))
    (progn
      (setq norm (vl-string-subst "\n" "\r\n" txt))
      (while (vl-string-search "\r\n" norm)
        (setq norm (vl-string-subst "\n" "\r\n" norm))
      )
      (sca2d:str-split norm "\n")
    )
    nil
  )
)

(defun sca2d:list-set-nth (lst idx val / i out item)
  (setq i 0 out nil)
  (foreach item lst
    (setq out (cons (if (= i idx) val item) out)
          i   (1+ i))
  )
  (reverse out)
)

;; Deterministic lightweight 24-bit string hash for 3-way row sync & DAG fingerprinting
(defun sca2d:str-hash (s / i len h ch)
  (setq h 5381 i 1 len (if (and s (= (type s) 'STR)) (strlen s) 0))
  (while (<= i len)
    (setq ch (ascii (substr s i 1))
          h  (rem (+ (* h 33) ch) 16777213)
          i  (1+ i))
  )
  (itoa (abs h))
)

;; AutoCAD MText inline \c uses BGR (R + G*256 + B*65536), NOT DXF 420 RGB order!
(defun sca2d:mt-rgb (r g b)
  (strcat "\\c" (itoa (+ (min 255 (max 0 (fix r)))
                         (* (min 255 (max 0 (fix g))) 256)
                         (* (min 255 (max 0 (fix b))) 65536))) ";")
)

(defun sca2d:mt-escape (s / i len ch out)
  (if (not (and s (= (type s) 'STR)))
    ""
    (progn
      (setq i 1 len (strlen s) out "")
      (while (<= i len)
        (setq ch (substr s i 1))
        (if (member ch '("\\" "{" "}"))
          (setq out (strcat out "\\" ch))
          (setq out (strcat out ch))
        )
        (setq i (1+ i))
      )
      out
    )
  )
)

;; Decodes AutoCAD MText formatting codes while strictly preserving TAB (chr 9) & \P -> \n
(defun sca2d:mt-strip (rawTxt / i len ch nxt semiPos out)
  (if (not (and rawTxt (= (type rawTxt) 'STR)))
    ""
    (progn
      (setq i 1 len (strlen rawTxt) out "")
      (while (<= i len)
        (setq ch (substr rawTxt i 1))
        (cond
          ((and (= ch "\\") (< i len))
           (setq nxt (substr rawTxt (1+ i) 1))
           (cond
             ((= nxt "P")
              (setq out (strcat out "\n") i (+ i 2)))
             ((member nxt '("\\" "{" "}"))
              (setq out (strcat out nxt) i (+ i 2)))
             ((= nxt "~")
              (setq out (strcat out " ") i (+ i 2)))
             ((member nxt '("O" "o" "L" "l" "K" "k" "N"))
              (setq i (+ i 2)))
             ((and (<= (+ i 6) len) (= (strcase (substr rawTxt i 7)) "\\U+0009"))
              (setq out (strcat out (chr 9)) i (+ i 7)))
             ((and (<= (+ i 6) len) (= (strcase (substr rawTxt i 7)) "\\U+2500"))
              (setq out (strcat out "-") i (+ i 7)))
             ((and (<= (+ i 6) len) (= (strcase (substr rawTxt i 7)) "\\U+2501"))
              (setq out (strcat out "=") i (+ i 7)))
             ((member nxt '("p" "f" "F" "C" "c" "H" "W" "Q" "T" "A"))
              (setq semiPos (vl-string-search ";" rawTxt i))
              (if semiPos (setq i (+ semiPos 2)) (setq i (+ i 2)))
             )
             ((= nxt "S")
              (setq semiPos (vl-string-search ";" rawTxt i))
              (if semiPos
                (setq out (strcat out (substr rawTxt (+ i 2) (- semiPos i 1)))
                      i   (+ semiPos 2))
                (setq i (+ i 2))
              )
             )
             (T
              (setq out (strcat out nxt) i (+ i 2)))
           )
          )
          ((or (= ch "{") (= ch "}"))
           (setq i (1+ i)))
          (T
           (setq out (strcat out ch) i (1+ i)))
        )
      )
      out
    )
  )
)

(defun sca2d:mt-read-raw (mtObj / en ed chunks pair txt)
  (setq en (if (= (type mtObj) 'VLA-OBJECT)
             (vl-catch-all-apply 'vlax-vla-object->ename (list mtObj))
             mtObj))
  (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
    (progn
      (setq chunks nil)
      (foreach pair ed
        (if (or (= (car pair) 3) (= (car pair) 1))
          (setq chunks (cons (cdr pair) chunks))
        )
      )
      (if chunks
        (progn
          (setq txt (apply 'strcat (reverse chunks)))
          (if txt txt "")
        )
        ""
      )
    )
    ""
  )
)

;; Extract existing SC_LINK: banner line from Card 1 MText so validation/edits preserve it!
(defun sca2d:card-extract-link-banner (mtObj / plain lines ln tr found)
  (setq plain (sca2d:mt-strip (sca2d:mt-read-raw mtObj))
        lines (sca2d:str-split-lines plain)
        found nil)
  (foreach ln lines
    (if (null found)
      (progn
        (setq tr (vl-string-trim " \t" ln))
        (if (and (>= (strlen tr) 8) (= (strcase (substr tr 1 8)) "SC_LINK:"))
          (setq found tr)
        )
      )
    )
  )
  found
)

(defun sca2d:style-width-factor ( / stRec wf)
  (setq stRec (tblsearch "STYLE" (getvar "TEXTSTYLE"))
        wf    (if stRec (cdr (assoc 41 stRec)) nil))
  (if (and (numberp wf) (> wf 0.05) (< wf 10.0)) (float wf) 1.0)
)

;; Calibrated Consolas \pxt...; tab ruler (AutoCAD 2027 verified: 0.88 * widthFactor)
(defun sca2d:mt-build-ruler (colWidths gutters / charUnits curPos totalChars stops i len g)
  (setq charUnits  (* 0.88 (sca2d:style-width-factor))
        curPos     0.0
        totalChars 0
        stops      nil
        i          0)
  (foreach len colWidths
    (setq g (cond
              ((listp gutters) (if (< i (length gutters)) (float (nth i gutters)) 4.0))
              ((numberp gutters) (float gutters))
              (T 4.0)))
    (setq curPos     (+ curPos (* (+ (float len) g) charUnits))
          totalChars (+ totalChars (+ (fix len) (fix g)))
          stops      (cons (rtos curPos 2 2) stops)
          i          (1+ i))
  )
  (list (strcat "\\pxt" (sca2d:str-join "," (reverse stops)) ";")
        totalChars
        curPos)
)

;; Sets exact non-zero MText box width so AutoCAD honors \pxt tab stops & hugs bg mask
(defun sca2d:mt-fit-width (mtObj txtH boxChars / safeH chars finalW)
  (if (and mtObj (not (vl-catch-all-error-p mtObj)))
    (progn
      (setq safeH  (max 0.1 (if (and (numberp txtH) (> txtH 0.0)) (float txtH) 10.0))
            chars  (max 24.0 (if (numberp boxChars) (float boxChars) (float *SCA2D-LAST-BOX-CHARS*)))
            finalW (* (+ chars 1.5) 0.86 (sca2d:style-width-factor) safeH))
      (vl-catch-all-apply 'vla-put-Width (list mtObj finalW))
    )
  )
)

;; Sleek dark slate HUD backdrop RGB(24,28,36) (DXF 421 = 1580068, border = 1.55)
(defun sca2d:mt-apply-bg-mask (mtObj / en ed cleaned)
  (if (and mtObj (not (vl-catch-all-error-p mtObj)))
    (progn
      (vl-catch-all-apply 'vla-put-BackgroundFill (list mtObj :vlax-true))
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list mtObj)))
      (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
        (progn
          (setq cleaned (vl-remove-if '(lambda (p) (member (car p) '(90 63 421 431 45 441))) ed))
          (setq cleaned (append cleaned (list '(90 . 1) '(63 . 250) '(421 . 1580068) '(45 . 1.55) '(441 . 0))))
          (vl-catch-all-apply 'entmod (list cleaned))
          (vl-catch-all-apply 'entupd (list en))
        )
      )
    )
  )
)

(defun sca2d:mt-section-rule (title ruleChars fontReg fontBold colSubRule colCat / rightCount)
  (setq rightCount (max 3 (- (fix ruleChars) (+ 5 (strlen title)))))
  (strcat "{" fontReg colSubRule (sca2d:str-repeat "\\U+2500" 3) " }"
          "{" fontBold colCat (sca2d:mt-escape title) "}"
          "{" fontReg colSubRule " " (sca2d:str-repeat "\\U+2500" rightCount) "}")
)

(defun sca2d:obj-bbox (vlaObj / minSa maxSa res)
  (setq res (vl-catch-all-apply 'vla-GetBoundingBox (list vlaObj 'minSa 'maxSa)))
  (if (vl-catch-all-error-p res)
    nil
    (list (vlax-safearray->list minSa) (vlax-safearray->list maxSa))
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: STRICT SCHEMA TYPE PARSERS & SEMANTIC COLORIZERS
;;; ----------------------------------------------------------------------------

(defun sca2d:parse-int (s / i len ch ok startIdx)
  (setq s (vl-string-trim " \t" (if s (vl-princ-to-string s) "")))
  (if (> (setq len (strlen s)) 0)
    (progn
      (setq startIdx (if (and (> len 1) (= (substr s 1 1) "-")) 2 1)
            i startIdx ok T)
      (while (and ok (<= i len))
        (setq ch (ascii (substr s i 1)))
        (if (or (< ch 48) (> ch 57)) (setq ok nil))
        (setq i (1+ i))
      )
      (if ok (atoi s) nil)
    )
    nil
  )
)

(defun sca2d:parse-real (s / i len ch ok dotSeen digitSeen startIdx)
  (setq s (vl-string-trim " \t" (if s (vl-princ-to-string s) "")))
  (if (> (setq len (strlen s)) 0)
    (progn
      (setq startIdx (if (and (> len 1) (member (substr s 1 1) '("+" "-"))) 2 1)
            i startIdx ok T dotSeen nil digitSeen nil)
      (while (and ok (<= i len))
        (setq ch (ascii (substr s i 1)))
        (cond
          ((and (>= ch 48) (<= ch 57)) (setq digitSeen T))
          ((and (= ch 46) (not dotSeen)) (setq dotSeen T))
          (T (setq ok nil))
        )
        (setq i (1+ i))
      )
      (if (and ok digitSeen) (atof s) nil)
    )
    nil
  )
)

(defun sca2d:parse-bool (s / u)
  (setq u (strcase (vl-string-trim " \t" (if s (vl-princ-to-string s) ""))))
  (cond
    ((member u '("T" "Y" "YES" "TRUE" "1" "ON"))    (list T T))
    ((member u '("NIL" "N" "NO" "FALSE" "0" "OFF")) (list T nil))
    (T nil)
  )
)

(defun sca2d:parse-rgb (s / parts vals r g b)
  (setq parts (sca2d:str-split (vl-string-trim " \t" (if s s "")) ","))
  (if (= (length parts) 3)
    (progn
      (setq vals (mapcar 'sca2d:parse-int parts))
      (if (and (vl-every 'numberp vals)
               (vl-every '(lambda (x) (and (>= x 0) (<= x 255))) vals))
        (progn
          (setq r (nth 0 vals) g (nth 1 vals) b (nth 2 vals))
          (list r g b (strcat (itoa r) "," (itoa g) "," (itoa b)))
        )
        nil
      )
    )
    nil
  )
)

;; Validate rawValStr against (typ constraint) -> (list 'OK parsedVal) or (list 'INVALID)
;; Note: preserves leading spaces when preserveIndentP is non-nil (for Card 5 NODE_TREE!)
(defun sca2d:validate-typed-ex (typ lim rawValStr preserveIndentP / v u bRes a b parts rgbP)
  (setq v (if preserveIndentP
            (vl-string-right-trim " \t" (if rawValStr (vl-princ-to-string rawValStr) ""))
            (vl-string-trim " \t" (if rawValStr (vl-princ-to-string rawValStr) ""))))
  (cond
    ((eq typ 'BOOL)
     (if (setq bRes (sca2d:parse-bool v))
       (list 'OK (if (cadr bRes) 1 0))
       (list 'INVALID)
     )
    )
    ((eq typ 'ENUM)
     (setq u (strcase v))
     (if (member u lim) (list 'OK u) (list 'INVALID))
    )
    ((eq typ 'INT)
     (if (and (setq a (sca2d:parse-int v))
              (or (null lim) (and (>= a (nth 0 lim)) (<= a (nth 1 lim)))))
       (list 'OK a)
       (list 'INVALID)
     )
    )
    ((eq typ 'REAL)
     (if (and (setq a (sca2d:parse-real v))
              (or (null lim) (and (>= a (nth 0 lim)) (<= a (nth 1 lim)))))
       (list 'OK (float a))
       (list 'INVALID)
     )
    )
    ((eq typ 'PAPER)
     (setq u (strcase v))
     (if (and (boundp '*SCA2D-PAPERS*) (assoc u *SCA2D-PAPERS*))
       (list 'OK u)
       (list 'INVALID)
     )
    )
    ((eq typ 'SCALE)
     (setq parts (sca2d:str-split v ":"))
     (cond
       ((and (= (length parts) 2)
             (setq a (sca2d:parse-real (nth 0 parts)))
             (setq b (sca2d:parse-real (nth 1 parts)))
             (> a 0.0) (> b 0.0))
        (list 'OK (strcat (vl-string-trim " \t" (nth 0 parts)) ":" (vl-string-trim " \t" (nth 1 parts)))))
       ((and (= (length parts) 1) (setq a (sca2d:parse-real v)) (> a 0.0))
        (list 'OK v))
       (T (list 'INVALID))
     )
    )
    ((eq typ 'TRANSP)
     (setq u (strcase (vl-string-trim " \t%" v)))
     (cond
       ((member u '("BYLAYER" "BYBLOCK")) (list 'OK u))
       ((and (setq a (sca2d:parse-int u)) (>= a 0) (<= a 90)) (list 'OK (itoa a)))
       (T (list 'INVALID))
     )
    )
    ((eq typ 'HCOLOR)
     (setq u (strcase v))
     (cond
       ((member u '("BYLAYER" "BYBLOCK")) (list 'OK u))
       ((and (setq a (sca2d:parse-int u)) (>= a 1) (<= a 255)) (list 'OK (itoa a)))
       ((setq rgbP (sca2d:parse-rgb u)) (list 'OK (nth 3 rgbP)))
       (T (list 'INVALID))
     )
    )
    ((eq typ 'RGB)
     (if (setq rgbP (sca2d:parse-rgb v))
       (list 'OK (nth 3 rgbP))
       (list 'INVALID)
     )
    )
    ((eq typ 'RGB_LIST)
     (if (and (fboundp 'sca2d:parse-rgb-list) (setq rgbP (sca2d:parse-rgb-list v)))
       (list 'OK (sca2d:format-rgb-list rgbP))
       (if (setq rgbP (sca2d:parse-rgb v))
         (list 'OK (nth 3 rgbP))
         (list 'INVALID)
       )
     )
    )
    ((eq typ 'STR)
     (if (> (strlen (vl-string-trim " \t" v)) 0) (list 'OK v) (list 'OK "-"))
    )
    (T (list 'INVALID))
  )
)

(defun sca2d:validate-typed (typ lim rawValStr)
  (sca2d:validate-typed-ex typ lim rawValStr nil)
)

;; Format value + semantic True-Color code for any typed cell
(defun sca2d:format-val-color (typ val / disp col u rgbP)
  (cond
    ((eq typ 'BOOL)
     (setq disp (if (or (eq val T) (and (numberp val) (/= val 0)) (= (strcase (vl-princ-to-string val)) "T")) "T" "nil")
           col  (if (= disp "T") (sca2d:mt-rgb 90 230 140) (sca2d:mt-rgb 255 105 110)))
    )
    ((eq typ 'ENUM)
     (setq disp (strcase (if val (vl-princ-to-string val) "-"))
           col  (cond
                  ((member disp '("ON" "NORMAL" "SYNC" "ACTIVE" "SC_DRAWING" "MAT_COMP" "OCCLUDED" "SOLID_COLOR" "FIRST" "SC_RAW" "A2B_CANONICAL" "ACI"))
                   (sca2d:mt-rgb 90 230 140))
                  ((member disp '("OFF" "DISABLE" "SKIP"))
                   (sca2d:mt-rgb 145 150 160))
                  ((member disp '("REF" "LOCKED" "HYBRID" "AUTOKDE" "R2L_STUDIO" "BYBLOCK"))
                   (sca2d:mt-rgb 235 120 255))
                  ((vl-string-search "REMOVED_IN_SC" disp)
                   (sca2d:mt-rgb 255 85 85))
                  (T (sca2d:mt-rgb 255 195 90))))
    )
    ((or (eq typ 'PAPER) (eq typ 'SCALE))
     (setq disp (strcase (if val (vl-princ-to-string val) "-"))
           col  (sca2d:mt-rgb 255 215 95))
    )
    ((eq typ 'INT)
     (setq disp (if (numberp val) (itoa (fix val)) (if val (vl-princ-to-string val) "0"))
           col  (sca2d:mt-rgb 85 235 235))
    )
    ((eq typ 'REAL)
     (setq disp (if (numberp val) (rtos (float val) 2 2) (if val (vl-princ-to-string val) "0.0"))
           col  (sca2d:mt-rgb 175 210 245))
    )
    ((or (eq typ 'RGB) (eq typ 'RGB_LIST))
     (setq disp (if (and val (= (type val) 'STR) (> (strlen val) 0))
                  (if (fboundp 'sca2d:format-rgb-list)
                    (if (> (strlen (sca2d:format-rgb-list val)) 0) (sca2d:format-rgb-list val) val)
                    val)
                  "200,200,200")
           rgbP (if (fboundp 'sca2d:parse-rgb-list) (car (sca2d:parse-rgb-list disp)) (sca2d:parse-rgb disp))
           col  (if rgbP
                  (sca2d:mt-rgb (max 85 (nth 0 rgbP)) (max 85 (nth 1 rgbP)) (max 85 (nth 2 rgbP)))
                  (sca2d:mt-rgb 210 215 225)))
    )
    (T
     (setq disp (if (and val (/= (vl-princ-to-string val) "")) (vl-princ-to-string val) "-")
           u    (strcase disp)
           col  (cond
                  ;; Safe substring match — NEVER unescaped wcmatch "[...]" character class!
                  ((vl-string-search "REMOVED_IN_SC" u) (sca2d:mt-rgb 255 85 85))
                  ((= disp "-")                         (sca2d:mt-rgb 125 135 150))
                  (T                                    (sca2d:mt-rgb 220 230 245))))
    )
  )
  (list disp col)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: 5-CARD THEME REGISTRY & UNIFIED MULTI-BLOCK FORMATTER
;;; ----------------------------------------------------------------------------

(defun sca2d:card-theme (cardId / u)
  (setq u (strcase cardId))
  (cond
    ((= u "CARD1")
     (list (cons 'title-rgb '(255 205 75))   (cons 'rule-rgb '(165 125 55))
           (cons 'cat-rgb   '(95 235 195))   (cons 'key-rgb  '(140 210 255))
           (cons 'banner    "SCA2D  |  CARD 1: DRAWING & SHEETS / TITLEBLOCK")
           (cons 'subtitle  "SolidCraft drawing settings & sheet table  |  Double-click to edit  ->  Run S2B")))
    ((= u "CARD2")
     (list (cons 'title-rgb '(80 225 255))   (cons 'rule-rgb '(50 135 165))
           (cons 'cat-rgb   '(120 245 205))  (cons 'key-rgb  '(165 225 255))
           (cons 'banner    "SCA2D  |  CARD 2: VIEWS, SECTIONS & DETAILS MANIFEST")
           (cons 'subtitle  "2-way synced with 3D spatial gizmos  |  Edit Scale/Style/Active or move gizmos  ->  Run S2B")))
    ((= u "CARD3")
     (list (cons 'title-rgb '(95 235 175))   (cons 'rule-rgb '(55 145 105))
           (cons 'cat-rgb   '(150 245 195))  (cons 'key-rgb  '(140 225 205))
           (cons 'banner    "SCA2D  |  CARD 3: MATERIAL / RGB -> LAYER & HATCH")
           (cons 'subtitle  "Multi-RGB (comma-sep) -> single layer | Run S2M for Mapper/Slider/Pick or edit & run S2B")))
    ((= u "CARD4")
     (list (cons 'title-rgb '(205 155 255))  (cons 'rule-rgb '(125 85 165))
           (cons 'cat-rgb   '(145 225 255))  (cons 'key-rgb  '(185 190 255))
           (cons 'banner    "SCA2D  |  CARD 4: ENGINE, MATH & ANNOTATION SETTINGS")
           (cons 'subtitle  "Native ACIS/B-Rep engine, math algorithms & opt-in sheets  |  Edit & run S2B")))
    (T ;; CARD5
     (list (cons 'title-rgb '(255 165 95))   (cons 'rule-rgb '(175 105 55))
           (cons 'cat-rgb   '(255 215 130))  (cons 'key-rgb  '(255 200 155))
           (cons 'banner    "SCA2D  |  CARD 5: COMPONENT BROWSER / TREE OUTLINER")
           (cons 'subtitle  "Grouped [xN] hierarchy (VIS/MODE/OPAC inherit to children)  |  Run S2TREE for live 3D preview")))
  )
)

;; Unified Multi-Block MText Card Formatter
(defun sca2d:card-format (cardId rawName linkBanner kvSchema kvAlist tblTitle tblSchema tblRows /
                          tab fontReg fontBold theme tr rr cr kr
                          colTitle colHint colLink colRule colSubRule colCat colKey colHdr
                          maxKey maxVal maxHint item sKey sHint fv dispStr
                          kvRuler kvStop kvChars colWidths colGutters colIdx colDef
                          row val fv2 tblRuler tblStop tblChars
                          titleStr ruleChars heavyRule thinRule lines prevKind
                          hdrCells styledCells _StyleCell _StyleRgbListCell _ReadableAciCode)
  (setq tab        (chr 9)
        fontReg    "\\fConsolas|b0|i0|c0|p49;"
        fontBold   "\\fConsolas|b1|i0|c0|p49;"
        theme      (sca2d:card-theme cardId)
        tr         (cdr (assoc 'title-rgb theme))
        rr         (cdr (assoc 'rule-rgb  theme))
        cr         (cdr (assoc 'cat-rgb   theme))
        kr         (cdr (assoc 'key-rgb   theme))
        colTitle   (sca2d:mt-rgb (nth 0 tr) (nth 1 tr) (nth 2 tr))
        colRule    (sca2d:mt-rgb (nth 0 rr) (nth 1 rr) (nth 2 rr))
        colCat     (sca2d:mt-rgb (nth 0 cr) (nth 1 cr) (nth 2 cr))
        colKey     (sca2d:mt-rgb (nth 0 kr) (nth 1 kr) (nth 2 kr))
        colHint    (sca2d:mt-rgb 155 170 190)
        colLink    (sca2d:mt-rgb 110 235 255)
        colSubRule (sca2d:mt-rgb 85 95 115)
        colHdr     (sca2d:mt-rgb 255 225 130)
        kvChars    0
        tblChars   0)

  (defun _StyleCell (boldP colorCode txt)
    (strcat "{" (if boldP fontBold fontReg) colorCode (sca2d:mt-escape txt) "}")
  )

  ;; Render multi-RGB comma-separated list with each triplet in its own dark-canvas swatch color!
  (defun _StyleRgbListCell (rawDisp / items parts it r g b lum swCol)
    (setq items (if (fboundp 'sca2d:parse-rgb-list) (sca2d:parse-rgb-list rawDisp) nil))
    (if (and items (> (length items) 0))
      (progn
        (setq parts nil)
        (foreach it items
          (setq r   (nth 0 it) g (nth 1 it) b (nth 2 it)
                lum (+ (* 0.299 r) (* 0.587 g) (* 0.114 b)))
          (if (< lum 65.0)
            (setq r (min 255 (+ r 90)) g (min 255 (+ g 90)) b (min 255 (+ b 90)))
          )
          (setq swCol (sca2d:mt-rgb r g b)
                parts (cons (_StyleCell T swCol (nth 4 it)) parts))
        )
        (sca2d:str-join (strcat "{" fontReg colHint ", }") (reverse parts))
      )
      (_StyleCell T (sca2d:mt-rgb 210 215 225) rawDisp)
    )
  )

  (defun _ReadableAciCode (aciVal / a)
    (setq a (if (numberp aciVal) (min 255 (max 1 (fix aciVal))) 7))
    (cond ((= a 250) "\\C252;") ((= a 251) "\\C253;") (T (strcat "\\C" (itoa a) ";")))
  )

  ;; 1. Measure KV block widths if present
  (if kvSchema
    (progn
      (setq maxKey 16 maxVal 14 maxHint 28)
      (foreach item kvSchema
        (if (eq (car item) 'KEY)
          (progn
            (setq sKey    (nth 1 item)
                  sHint   (if (nth 5 item) (nth 5 item) "")
                  fv      (sca2d:format-val-color (nth 3 item)
                            (if (assoc (nth 2 item) kvAlist)
                              (cdr (assoc (nth 2 item) kvAlist))
                              (sca2d:cfg (nth 2 item))))
                  dispStr (nth 0 fv))
            (if (> (strlen sKey) maxKey)    (setq maxKey (strlen sKey)))
            (if (> (strlen dispStr) maxVal) (setq maxVal (strlen dispStr)))
            (if (> (strlen sHint) maxHint)  (setq maxHint (strlen sHint)))
          )
        )
      )
      (setq kvRuler (sca2d:mt-build-ruler (list maxKey maxVal) '(5.0 5.0))
            kvStop  (nth 0 kvRuler)
            kvChars (fix (+ (nth 1 kvRuler) maxHint 2)))
    )
  )

  ;; 2. Measure Table / Tree block widths if present
  (if tblSchema
    (progn
      (setq colWidths nil colGutters nil)
      (foreach colDef tblSchema
        (setq colWidths  (cons (max (strlen (nth 1 colDef)) (nth 5 colDef)) colWidths)
              colGutters (cons (float (nth 6 colDef)) colGutters))
      )
      (setq colWidths  (reverse colWidths)
            colGutters (reverse colGutters))
      (foreach row tblRows
        (setq colIdx 0)
        (foreach colDef tblSchema
          (setq val     (cdr (assoc (nth 2 colDef) row))
                fv2     (sca2d:format-val-color (nth 3 colDef) val)
                dispStr (nth 0 fv2))
          (if (> (strlen dispStr) (nth colIdx colWidths))
            (setq colWidths (sca2d:list-set-nth colWidths colIdx (strlen dispStr)))
          )
          (setq colIdx (1+ colIdx))
        )
      )
      (if (> (length colWidths) 1)
        (progn
          (setq tblRuler (sca2d:mt-build-ruler
                           (reverse (cdr (reverse colWidths)))
                           (reverse (cdr (reverse colGutters))))
                tblStop  (nth 0 tblRuler)
                tblChars (fix (+ (nth 1 tblRuler) (last colWidths) 2)))
        )
        (setq tblStop "" tblChars (+ (car colWidths) 4))
      )
    )
  )

  (setq titleStr  (strcat (cdr (assoc 'banner theme))
                          (if (and rawName (= (type rawName) 'STR) (> (strlen rawName) 0))
                            (strcat "  [ " rawName " ]")
                            ""))
        ruleChars (max 68
                       (fix (+ (* 1.22 (strlen titleStr)) 2))
                       (if (and linkBanner (= (type linkBanner) 'STR)) (+ 10 (strlen linkBanner)) 0)
                       kvChars
                       tblChars)
        *SCA2D-LAST-BOX-CHARS* ruleChars
        heavyRule (sca2d:str-repeat "\\U+2501" ruleChars)
        thinRule  (sca2d:str-repeat "\\U+2500" ruleChars))

  ;; 3. Build banner & optional link line
  (setq lines
    (list
      (strcat "\\pxqc;" fontReg "{" fontBold "\\H1.20x;" colTitle (sca2d:mt-escape titleStr) "}")
      (strcat "{" fontReg "\\H0.85x;" colHint (sca2d:mt-escape (cdr (assoc 'subtitle theme))) "}")
    )
  )
  (if (and linkBanner (= (type linkBanner) 'STR) (> (strlen linkBanner) 0))
    (setq lines (append lines (list (strcat "{" fontBold "\\H0.88x;" colLink (sca2d:mt-escape linkBanner) "}"))))
  )
  (setq lines    (reverse (append lines (list (strcat "\\pxql;" fontReg "{" fontReg colRule heavyRule "}"))))
        prevKind 'HEADER)

  ;; 4. Emit KV Block
  (if kvSchema
    (foreach item kvSchema
      (if (eq (car item) 'HEADING)
        (setq lines
          (cons (strcat (if (eq prevKind 'HEADER) kvStop "")
                        (sca2d:mt-section-rule (nth 1 item) ruleChars fontReg fontBold colSubRule colCat))
                lines)
              prevKind 'KV_HEAD)
        (progn
          (setq sKey (nth 1 item)
                fv   (sca2d:format-val-color (nth 3 item)
                       (if (assoc (nth 2 item) kvAlist)
                         (cdr (assoc (nth 2 item) kvAlist))
                         (sca2d:cfg (nth 2 item)))))
          (setq lines
            (cons (strcat (if (eq prevKind 'HEADER) kvStop "")
                          (_StyleCell T colKey sKey) tab
                          (_StyleCell T (nth 1 fv) (nth 0 fv)) tab
                          (_StyleCell nil colHint (if (nth 5 item) (nth 5 item) "")))
                  lines)
                prevKind 'KV_ROW)
        )
      )
    )
  )

  ;; 5. Emit Table / Tree Block (independent tab ruler!)
  (if tblSchema
    (progn
      (if (and tblTitle (> (strlen tblTitle) 0))
        (setq lines
          (cons (sca2d:mt-section-rule tblTitle ruleChars fontReg fontBold colSubRule colCat) lines))
      )
      (setq hdrCells nil)
      (foreach colDef tblSchema
        (setq hdrCells (cons (_StyleCell T colHdr (nth 1 colDef)) hdrCells))
      )
      (setq lines (cons (strcat tblStop (sca2d:str-join tab (reverse hdrCells))) lines)
            lines (cons (strcat "{" fontReg colSubRule thinRule "}") lines))
      (if tblRows
        (foreach row tblRows
          (setq styledCells nil)
          (foreach colDef tblSchema
            (setq val (cdr (assoc (nth 2 colDef) row))
                  fv2 (sca2d:format-val-color (nth 3 colDef) val))
            (setq styledCells
              (cons
                (cond
                  ;; Colorize each RGB triplet in its own live swatch on Card 3!
                  ((eq (nth 3 colDef) 'RGB_LIST)
                   (_StyleRgbListCell (nth 0 fv2)))
                  ;; Colorize Card 3 LAYER_NAME & ACI in the layer's readable AutoCAD ACI (legacy R2L style!)
                  ((and (= (strcase cardId) "CARD3")
                        (member (nth 2 colDef) '(layer aci))
                        (numberp (cdr (assoc 'aci row))))
                   (_StyleCell (eq (nth 2 colDef) 'layer)
                               (_ReadableAciCode (cdr (assoc 'aci row)))
                               (nth 0 fv2)))
                  ;; Colorize Card 3 HATCH pattern cleanly (orchid patterned, gold SOLID, slate NONE)
                  ((and (= (strcase cardId) "CARD3") (eq (nth 2 colDef) 'hatch-pat))
                   (_StyleCell (not (member (strcase (nth 0 fv2)) '("NONE" "-")))
                               (cond ((member (strcase (nth 0 fv2)) '("NONE" "-")) (sca2d:mt-rgb 125 135 150))
                                     ((= (strcase (nth 0 fv2)) "SOLID")           (sca2d:mt-rgb 240 200 120))
                                     (T                                           (sca2d:mt-rgb 215 165 255)))
                               (nth 0 fv2)))
                  (T
                   (_StyleCell (or (eq (nth 2 colDef) 'code)
                                   (eq (nth 2 colDef) 'sheet-id)
                                   (eq (nth 2 colDef) 'path)
                                   (eq (nth 3 colDef) 'ENUM)
                                   (eq (nth 3 colDef) 'BOOL))
                               (nth 1 fv2)
                               (nth 0 fv2)))
                )
                styledCells))
          )
          (setq lines (cons (sca2d:str-join tab (reverse styledCells)) lines))
        )
        (setq lines (cons (_StyleCell nil colHint "(No rows staged yet)") lines))
      )
    )
  )

  (setq lines (cons (strcat "{" fontReg colRule heavyRule "}") lines))
  (list (sca2d:str-join "\\P" (reverse lines)) ruleChars)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: STRICT UNIFIED CARD PARSER & VALIDATOR
;;; ----------------------------------------------------------------------------

(defun sca2d:kv-schema-find (kvSchema keyStr / k found item)
  (setq k (strcase (vl-string-trim " \t" (if keyStr keyStr ""))) found nil)
  (foreach item kvSchema
    (if (and (null found) (eq (car item) 'KEY) (= (strcase (nth 1 item)) k))
      (setq found item)
    )
  )
  found
)

(defun sca2d:is-rule-line-p (trimmed / len)
  (setq len (strlen trimmed))
  (or (= len 0)
      (= (substr trimmed 1 1) ";")
      (and (>= len 3) (= (substr trimmed 1 3) "==="))
      (and (>= len 3) (= (substr trimmed 1 3) "---")))
)

;; Parse any of the 5 MText cards -> (list kvAlist tableRows invalidCount invalidMsgs)
;; - Preserves positional TAB cells (empty cells become "-" instead of dropping & shifting!)
;; - Preserves leading indentation on Card 5 NODE_TREE column!
(defun sca2d:card-parse (mtObj kvSchema tblSchema /
                         plain lines ln trimmed rawParts firstTok
                         firstHdr activeTblSch legacyCard3P inTable kvOut rowsOut invCnt invMsgs
                         keyTok valTok sItem vRes rowAlist colIdx colDef rawCell preserveInd vCol rowOk pre)
  (setq plain        (sca2d:mt-strip (sca2d:mt-read-raw mtObj))
        lines        (sca2d:str-split-lines plain)
        activeTblSch tblSchema
        legacyCard3P nil
        firstHdr     (if tblSchema (strcase (nth 1 (car tblSchema))) nil)
        inTable      (and (null kvSchema) (not (null tblSchema)))
        kvOut        nil
        rowsOut      nil
        invCnt       0
        invMsgs      nil)

  (foreach ln lines
    (setq trimmed (vl-string-trim " \t" ln))
    (if (and (not (sca2d:is-rule-line-p trimmed))
             (vl-string-search (chr 9) ln))
      (progn
        ;; Split raw line on TAB preserving exact column slots & leading spaces inside cells
        (setq rawParts (sca2d:str-split ln (chr 9))
              firstTok (vl-string-trim " \t" (if rawParts (nth 0 rawParts) "")))
        (cond
          ;; Detect table header row (including backward-compatible legacy 9-col Card 3 header!)
          ((and firstHdr (>= (length rawParts) 2) (= (strcase firstTok) firstHdr))
           (setq inTable T)
          )
          ((and firstHdr (= firstHdr "LAYER_NAME") (>= (length rawParts) 8)
                (= (strcase firstTok) "SC_MATERIAL")
                (boundp '*SCA2D-CARD3-LEGACY9-SCHEMA*) *SCA2D-CARD3-LEGACY9-SCHEMA*)
           (setq inTable T activeTblSch *SCA2D-CARD3-LEGACY9-SCHEMA* legacyCard3P T)
          )
          ;; Parse Table / Tree row (positional cells!)
          ((and inTable activeTblSch)
           (if (< (length rawParts) (length activeTblSch))
             (setq invCnt  (1+ invCnt)
                   invMsgs (cons (strcat "Short row (" (itoa (length rawParts)) "/" (itoa (length activeTblSch)) "): " firstTok) invMsgs))
             (progn
               (setq rowAlist nil colIdx 0 rowOk T)
               (foreach colDef activeTblSch
                 (setq rawCell     (nth colIdx rawParts)
                       preserveInd (eq (nth 2 colDef) 'node-tree)
                       vCol        (sca2d:validate-typed-ex (nth 3 colDef) (nth 4 colDef) rawCell preserveInd))
                 (if (eq (car vCol) 'OK)
                   (setq rowAlist (cons (cons (nth 2 colDef) (cadr vCol)) rowAlist))
                   (setq rowOk   nil
                         invCnt  (1+ invCnt)
                         invMsgs (cons (strcat (nth 1 colDef) "=" (vl-string-trim " \t" rawCell)) invMsgs))
                 )
                 (setq colIdx (1+ colIdx))
               )
               (if rowOk
                 (progn
                   (setq rowAlist (reverse rowAlist))
                   ;; Normalize legacy 9-col Card 3 rows cleanly into Compact 8-col shape
                   (if legacyCard3P
                     (progn
                       (setq pre (if (fboundp 'scmat:find-preset-by-name)
                                   (scmat:find-preset-by-name (cdr (assoc 'layer rowAlist)))
                                   nil))
                       (if (not (assoc 'l-transp rowAlist))
                         (setq rowAlist (append rowAlist (list (cons 'l-transp (if pre (fix (nth 9 pre)) 0)))))
                       )
                     )
                   )
                   (setq rowsOut (cons rowAlist rowsOut))
                 )
               )
             )
           )
          )
          ;; Parse KV row
          ((and kvSchema (>= (length rawParts) 2))
           (setq keyTok (strcase firstTok)
                 valTok (vl-string-trim " \t" (nth 1 rawParts))
                 sItem  (sca2d:kv-schema-find kvSchema keyTok))
           (if sItem
             (progn
               (setq vRes (sca2d:validate-typed (nth 3 sItem) (nth 4 sItem) valTok))
               (if (eq (car vRes) 'OK)
                 (setq kvOut (cons (cons (nth 2 sItem) (cadr vRes)) kvOut))
                 (setq invCnt  (1+ invCnt)
                       invMsgs (cons (strcat keyTok "=" valTok) invMsgs))
               )
             )
           )
          )
        )
      )
    )
  )
  (list (reverse kvOut) (reverse rowsOut) invCnt (reverse invMsgs))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: PER-ROW HASHING & KEY-SAFE 3-WAY USER-EDITS-WIN MERGE (S2SYNC)
;;; ----------------------------------------------------------------------------

(defun sca2d:row-fingerprint (rowAlist / parts pair)
  (setq parts nil)
  (foreach pair rowAlist
    ;; Only hash visible schema-level string/scalar fields (skip transient lists)
    (if (not (listp (cdr pair)))
      (setq parts (cons (strcat (vl-princ-to-string (car pair)) "=" (vl-princ-to-string (cdr pair))) parts))
    )
  )
  (sca2d:str-hash (sca2d:str-join "|" (reverse parts)))
)

;; 3-Way User-Edits-Win Merge for Table/Tree rows:
;;   keyField    : symbol identifying unique row key (e.g. 'sheet-id, 'code, 'sc-mat, 'path)
;;   baseHashes  : alist ((keyStr . hashStr) ...) from last S2S/S2SYNC
;;   curRows     : rows parsed from live AutoCAD MText card
;;   newScRows   : fresh rows from updated SolidCraft .sc file
;;   flagField   : NON-KEY display symbol to append " [REMOVED_IN_SC]" when deleted in .sc (or nil)
;; Returns: (list mergedRows updatedBaseHashes)
(defun sca2d:card-merge-3way-rows (keyField baseHashes curRows newScRows flagField /
                                   curMap newMap outRows outHashes seenKeys
                                   row k baseH curH newRow flagVal safeFlagField)
  (setq curMap nil newMap nil outRows nil outHashes nil seenKeys nil
        ;; Never corrupt keyField itself so repeated S2SYNC calls keep matching keys!
        safeFlagField (if (and flagField (not (eq flagField keyField))) flagField nil))
  (foreach row curRows
    (setq k (strcase (vl-princ-to-string (cdr (assoc keyField row)))))
    (setq curMap (cons (cons k row) curMap))
  )
  (foreach row newScRows
    (setq k (strcase (vl-princ-to-string (cdr (assoc keyField row)))))
    (setq newMap (cons (cons k row) newMap))
  )

  ;; 1. Walk current rows: preserve user edits, update untouched rows from SC, flag removed SC rows
  (foreach row curRows
    (setq k        (strcase (vl-princ-to-string (cdr (assoc keyField row))))
          seenKeys (cons k seenKeys)
          baseH    (cdr (assoc k baseHashes))
          curH     (sca2d:row-fingerprint row)
          newRow   (cdr (assoc k newMap)))
    (cond
      ;; Row still exists in SolidCraft
      (newRow
       (if (and baseH (= curH baseH))
         ;; Untouched by user -> accept fresh SolidCraft update
         (setq outRows   (cons newRow outRows)
               outHashes (cons (cons k (sca2d:row-fingerprint newRow)) outHashes))
         ;; User edited -> user edit wins! Keep updated base hash of newRow
         (setq outRows   (cons row outRows)
               outHashes (cons (cons k (sca2d:row-fingerprint newRow)) outHashes))
       )
      )
      ;; Row was originally from SolidCraft (in baseHashes) but removed in updated .sc -> flag, never delete
      (baseH
       (if (and safeFlagField (assoc safeFlagField row)
                (not (vl-string-search "REMOVED_IN_SC" (strcase (vl-princ-to-string (cdr (assoc safeFlagField row)))))))
         (progn
           (setq flagVal (strcat (vl-princ-to-string (cdr (assoc safeFlagField row))) " [REMOVED_IN_SC]"))
           (setq row (subst (cons safeFlagField flagVal) (assoc safeFlagField row) row))
         )
       )
       (setq outRows   (cons row outRows)
             outHashes (cons (cons k baseH) outHashes))
      )
      ;; Row was added manually by user in CAD -> preserve verbatim!
      (T
       (setq outRows (cons row outRows))
      )
    )
  )

  ;; 2. Append newly created SolidCraft rows not yet in current card
  (foreach row newScRows
    (setq k (strcase (vl-princ-to-string (cdr (assoc keyField row)))))
    (if (not (member k seenKeys))
      (setq outRows   (cons row outRows)
            outHashes (cons (cons k (sca2d:row-fingerprint row)) outHashes))
    )
  )

  (list (reverse outRows) (reverse outHashes))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6: SELF-CONTAINED XRECORD METADATA (SCA2D_CARD_META) & UPSERT SPAWNER
;;; ----------------------------------------------------------------------------

(defun sca2d:card-write-xrec (vlaObj ownerHandle cardId rawName sigStr /
                              extDict xrec tvTypes tvData)
  (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list vlaObj)))
  (if (and extDict (not (vl-catch-all-error-p extDict)))
    (progn
      (vl-catch-all-apply 'vla-Remove (list extDict "SCA2D_CARD_META"))
      (setq xrec (vl-catch-all-apply 'vla-AddXRecord (list extDict "SCA2D_CARD_META")))
      (if (and xrec (not (vl-catch-all-error-p xrec)))
        (progn
          (setq tvTypes (vlax-make-safearray vlax-vbInteger '(0 . 3))
                tvData  (vlax-make-safearray vlax-vbVariant '(0 . 3)))
          (vlax-safearray-fill tvTypes '(300 301 302 303))
          (vlax-safearray-fill tvData  (list (if ownerHandle ownerHandle "")
                                             (if cardId cardId "")
                                             (if rawName rawName "")
                                             (if sigStr sigStr "")))
          (vl-catch-all-apply 'vla-SetXRecordData (list xrec tvTypes tvData))
          T
        )
        nil
      )
    )
    nil
  )
)

(defun sca2d:card-read-xrec (vlaObj / hasDict extDict xrec tvTypes tvData types vals i code out)
  (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list vlaObj)))
  (if (and (not (vl-catch-all-error-p hasDict)) (= hasDict :vlax-true))
    (progn
      (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list vlaObj))
            xrec    (if (and extDict (not (vl-catch-all-error-p extDict)))
                      (vl-catch-all-apply 'vla-Item (list extDict "SCA2D_CARD_META"))
                      nil))
      (if (and xrec (not (vl-catch-all-error-p xrec)))
        (progn
          (vl-catch-all-apply 'vla-GetXRecordData (list xrec 'tvTypes 'tvData))
          (if (and tvTypes tvData)
            (progn
              (setq types (vlax-safearray->list tvTypes)
                    vals  (mapcar 'vlax-variant-value (vlax-safearray->list tvData))
                    i     0
                    out   nil)
              (while (< i (length types))
                (setq code (nth i types))
                (cond
                  ((or (= code 300) (= code 1)) (setq out (cons (cons 'owner    (nth i vals)) out)))
                  ((or (= code 301) (= code 2)) (setq out (cons (cons 'card-id  (nth i vals)) out)))
                  ((or (= code 302) (= code 3)) (setq out (cons (cons 'raw-name (nth i vals)) out)))
                  ((or (= code 303) (= code 4)) (setq out (cons (cons 'sig      (nth i vals)) out)))
                )
                (setq i (1+ i))
              )
              (reverse out)
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

(defun sca2d:cards-collect (ownerFilterOrNil cardIdFilterOrNil /
                            stageLay ss i ent vlaObj meta res)
  (setq stageLay (sca2d:layer-name "STAGE")
        ss       (ssget "_X" (list '(0 . "MTEXT") '(410 . "Model") (cons 8 stageLay)))
        res      nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p vlaObj)
          (progn
            (setq meta (sca2d:card-read-xrec vlaObj))
            (if (and meta
                     (or (null ownerFilterOrNil) (= (cdr (assoc 'owner meta)) ownerFilterOrNil))
                     (or (null cardIdFilterOrNil) (= (strcase (cdr (assoc 'card-id meta))) (strcase cardIdFilterOrNil))))
              (setq res (cons (list (cons 'obj vlaObj)
                                    (cons 'handle (vla-get-Handle vlaObj))
                                    (cons 'meta meta))
                              res))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

(defun sca2d:cards-clear (ownerFilterOrNil cardIdFilterOrNil / items it cnt)
  (setq items (sca2d:cards-collect ownerFilterOrNil cardIdFilterOrNil) cnt 0)
  (foreach it items
    (if (sca2d:safe-delete (cdr (assoc 'obj it)))
      (setq cnt (1+ cnt))
    )
  )
  cnt
)

;; Compute combined Model Space bounding box (minP maxP) of all MText cards for ownerHandle
(defun sca2d:cards-get-bbox (ownerHandle / items it bb p1 p2 mnX mnY mnZ mxX mxY mxZ)
  (setq items (sca2d:cards-collect ownerHandle nil)
        mnX   nil)
  (foreach it items
    (if (setq bb (sca2d:obj-bbox (cdr (assoc 'obj it))))
      (progn
        (setq p1 (car bb) p2 (cadr bb))
        (if (null mnX)
          (setq mnX (car p1) mnY (cadr p1) mnZ (caddr p1)
                mxX (car p2) mxY (cadr p2) mxZ (caddr p2))
          (setq mnX (min mnX (car p1)) mnY (min mnY (cadr p1)) mnZ (min mnZ (caddr p1))
                mxX (max mxX (car p2)) mxY (max mxY (cadr p2)) mxZ (max mxZ (caddr p2)))
        )
      )
    )
  )
  (if mnX (list (list mnX mnY mnZ) (list mxX mxY mxZ)) nil)
)

;; Upsert a single MText card:
;;   - When preservePosP is T and an existing card for (ownerHandle, cardId) exists,
;;     updates its TextString, width, HUD mask & XRecord IN PLACE (preserving manual position & height)!
;;   - Otherwise replaces / spawns fresh at insPt.
(defun sca2d:card-upsert (doc mspace ownerHandle cardId rawName linkBanner
                          kvSchema kvAlist tblTitle tblSchema tblRows
                          insPt txtH preservePosP /
                          stageLay existing existObj curH fmtRes bodyStr boxChars mtObj)
  (setq stageLay (sca2d:ensure-layer doc "STAGE" 6 nil)
        existing (if preservePosP (car (sca2d:cards-collect ownerHandle cardId)) nil)
        existObj (if existing (cdr (assoc 'obj existing)) nil)
        fmtRes   (sca2d:card-format cardId rawName linkBanner kvSchema kvAlist tblTitle tblSchema tblRows)
        bodyStr  (nth 0 fmtRes)
        boxChars (nth 1 fmtRes))

  (if (and preservePosP (sca2d:live-vla-p existObj))
    (progn
      (setq curH (vl-catch-all-apply 'vla-get-Height (list existObj)))
      (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0)) (setq curH (float txtH)))
      (vl-catch-all-apply 'vla-put-TextString (list existObj bodyStr))
      (sca2d:mt-fit-width existObj curH boxChars)
      (sca2d:mt-apply-bg-mask existObj)
      (sca2d:card-write-xrec existObj ownerHandle cardId rawName (sca2d:str-hash bodyStr))
      existObj
    )
    (progn
      (sca2d:cards-clear ownerHandle cardId)
      (setq mtObj (vla-AddMText mspace
                    (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))
                    0.0
                    bodyStr))
      (vl-catch-all-apply 'vla-put-Layer             (list mtObj stageLay))
      (vl-catch-all-apply 'vla-put-AttachmentPoint   (list mtObj 1))
      (vl-catch-all-apply 'vla-put-InsertionPoint    (list mtObj (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))))
      (vl-catch-all-apply 'vla-put-Height            (list mtObj (float txtH)))
      (sca2d:mt-fit-width mtObj txtH boxChars)
      (vl-catch-all-apply 'vla-put-LineSpacingStyle  (list mtObj 1))
      (vl-catch-all-apply 'vla-put-LineSpacingFactor (list mtObj 1.22))
      (sca2d:mt-apply-bg-mask mtObj)
      (sca2d:card-write-xrec mtObj ownerHandle cardId rawName (sca2d:str-hash bodyStr))
      mtObj
    )
  )
)

(defun sca2d:card-spawn (doc mspace ownerHandle cardId rawName linkBanner
                         kvSchema kvAlist tblTitle tblSchema tblRows
                         insPt txtH)
  (sca2d:card-upsert doc mspace ownerHandle cardId rawName linkBanner
                     kvSchema kvAlist tblTitle tblSchema tblRows
                     insPt txtH nil)
)

;; Spawn or update the complete 5-Card 2-Column Spatial Cluster:
;;   Column 1 (stacked top-to-bottom): CARD1 -> CARD2 -> CARD3 -> CARD4
;;   Column 2 (tall browser panel)   : CARD5 (Component Browser / Tree Outliner)
(defun sca2d:cards-spawn-cluster-ex (doc mspace ownerHandle rawName linkBanner
                                     originPt txtH cardDataAlist preservePosP /
                                     gapX gapY curY maxCol1X c1 c2 c3 c4 c5
                                     _NextY _TrackMaxX)
  (setq gapX     (* txtH 14.0)
        gapY     (* txtH 5.0)
        curY     (float (cadr originPt))
        maxCol1X (float (car originPt)))

  (defun _NextY (obj fallbackH / b)
    (setq b (sca2d:obj-bbox obj))
    (if (and b (listp (car b)))
      (- (float (cadr (car b))) gapY)
      (- curY fallbackH gapY)
    )
  )

  (defun _TrackMaxX (obj / b)
    (setq b (sca2d:obj-bbox obj))
    (if (and b (listp (cadr b)) (> (float (car (cadr b))) maxCol1X))
      (setq maxCol1X (float (car (cadr b))))
    )
  )

  ;; CARD 1: Drawing & Sheets
  (setq c1 (sca2d:card-upsert doc mspace ownerHandle "CARD1" rawName linkBanner
             *SCA2D-CARD1-KV-SCHEMA* (cdr (assoc 'card1-kv cardDataAlist))
             "SHEETS & TITLEBLOCK OVERRIDES" *SCA2D-CARD1-TABLE-SCHEMA* (cdr (assoc 'card1-rows cardDataAlist))
             (list (car originPt) curY (caddr originPt)) txtH preservePosP))
  (_TrackMaxX c1)
  (setq curY (_NextY c1 (* txtH 28.0)))

  ;; CARD 2: Views, Sections & Details Manifest
  (setq c2 (sca2d:card-upsert doc mspace ownerHandle "CARD2" rawName nil
             nil nil
             "VIEWS, SECTIONS & DETAILS (2-WAY GIZMO SYNC)" *SCA2D-CARD2-TABLE-SCHEMA* (cdr (assoc 'card2-rows cardDataAlist))
             (list (car originPt) curY (caddr originPt)) txtH preservePosP))
  (_TrackMaxX c2)
  (setq curY (_NextY c2 (* txtH 22.0)))

  ;; CARD 3: Material / Appearance -> Layer & Hatch
  (setq c3 (sca2d:card-upsert doc mspace ownerHandle "CARD3" rawName nil
             *SCA2D-CARD3-KV-SCHEMA* (cdr (assoc 'card3-kv cardDataAlist))
             "MATERIALS -> LAYERS & HATCHES (SC_RAW / R2L_STUDIO)" *SCA2D-CARD3-TABLE-SCHEMA* (cdr (assoc 'card3-rows cardDataAlist))
             (list (car originPt) curY (caddr originPt)) txtH preservePosP))
  (_TrackMaxX c3)
  (setq curY (_NextY c3 (* txtH 28.0)))

  ;; CARD 4: Engine, Math & Annotation Settings
  (setq c4 (sca2d:card-upsert doc mspace ownerHandle "CARD4" rawName nil
             *SCA2D-CARD4-KV-SCHEMA* (cdr (assoc 'card4-kv cardDataAlist))
             nil nil nil
             (list (car originPt) curY (caddr originPt)) txtH preservePosP))
  (_TrackMaxX c4)

  ;; CARD 5: Component Browser / Tree Outliner (Column 2, aligned to top of Column 1!)
  (setq c5 (sca2d:card-upsert doc mspace ownerHandle "CARD5" rawName nil
             nil nil
             "COMPONENT HIERARCHY (GROUPED [xN] | INHERITED VIS/MODE/OPAC)"
             *SCA2D-CARD5-TABLE-SCHEMA* (cdr (assoc 'card5-rows cardDataAlist))
             (list (+ maxCol1X gapX) (float (cadr originPt)) (caddr originPt)) txtH preservePosP))

  (list c1 c2 c3 c4 c5)
)

(defun sca2d:cards-spawn-cluster (doc mspace ownerHandle rawName linkBanner originPt txtH cardDataAlist)
  (sca2d:cards-spawn-cluster-ex doc mspace ownerHandle rawName linkBanner originPt txtH cardDataAlist nil)
)

(defun sca2d:cards-update-cluster (doc mspace ownerHandle rawName linkBanner originPt txtH cardDataAlist)
  (sca2d:cards-spawn-cluster-ex doc mspace ownerHandle rawName linkBanner originPt txtH cardDataAlist T)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 7: INTERACTIVE TEST & VALIDATION COMMANDS
;;; ----------------------------------------------------------------------------

(defun c:SC2D-CARDS-DEMO ( / *error* doc mspace oldCmd oldOs pt txtH sampleData)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE"))

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-CARDS-DEMO Error]: " msg))
    )
    (princ)
  )

  (setq pt (getpoint "\n[SC2D-CARDS-DEMO] Pick top-left insertion point for 5-card staging cluster <0,0,0>: "))
  (if (null pt) (setq pt '(0.0 0.0 0.0)) (setq pt (trans pt 1 0)))
  (setq txtH 18.0)

  (setq sampleData
    (list
      (cons 'card1-kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD1-KV-SCHEMA*))
      (cons 'card1-rows
        '(((sheet-id . "SHT_01") (name . "A3-01 Reflected Ceiling Plan") (paper . "ISO_A3_L") (orient . "LANDSCAPE") (scale . "1:60") (create-ps . 0) (tb-dwg-no . "H31-CF04-A3-01") (tb-rev . "0") (tb-title . "CF04 REFLECTED CEILING PLAN"))
          ((sheet-id . "SHT_02") (name . "A3-02 Suspension Framing & BOM") (paper . "ISO_A3_L") (orient . "LANDSCAPE") (scale . "1:60") (create-ps . 0) (tb-dwg-no . "H31-CF04-A3-02") (tb-rev . "0") (tb-title . "SUSPENSION FRAMING PLAN"))
          ((sheet-id . "SHT_03") (name . "A3-03 Sections & Details") (paper . "ISO_A3_L") (orient . "LANDSCAPE") (scale . "1:80") (create-ps . 0) (tb-dwg-no . "H31-CF04-A3-03") (tb-rev . "0") (tb-title . "SECTIONS & ENLARGED DETAILS"))
          ((sheet-id . "SHT_04") (name . "A3-04 3D Isometric & Schedule") (paper . "ISO_A3_L") (orient . "LANDSCAPE") (scale . "1:60") (create-ps . 0) (tb-dwg-no . "H31-CF04-A3-04") (tb-rev . "0") (tb-title . "3D MASTER ASSEMBLY"))))
      (cons 'card2-rows
        '(((code . "V01") (kind . "BASE")       (parent . "-")   (sheet . "SHT_01") (scale . "1:60")  (style . "VISIBLE")        (hidden . 0) (elev-fill . 1) (active . 1) (label . "REFLECTED CEILING PLAN (CF04)"))
          ((code . "V02") (kind . "BASE")       (parent . "-")   (sheet . "SHT_02") (scale . "1:60")  (style . "VISIBLE")        (hidden . 0) (elev-fill . 0) (active . 1) (label . "SUSPENSION FRAMING PLAN"))
          ((code . "V03") (kind . "BASE")       (parent . "-")   (sheet . "SHT_03") (scale . "1:100") (style . "VISIBLE")        (hidden . 0) (elev-fill . 0) (active . 1) (label . "KEY PLAN"))
          ((code . "S01") (kind . "SEC_PLANAR") (parent . "V03") (sheet . "SHT_03") (scale . "1:80")  (style . "VISIBLE")        (hidden . 0) (elev-fill . 0) (active . 1) (label . "SECTION A-A"))
          ((code . "D01") (kind . "DET_CIR")    (parent . "S01") (sheet . "SHT_03") (scale . "1:5")   (style . "VISIBLE")        (hidden . 0) (elev-fill . 0) (active . 1) (label . "DETAIL B - 12 MM COVE"))
          ((code . "D02") (kind . "DET_CIR")    (parent . "S01") (sheet . "SHT_03") (scale . "1:5")   (style . "VISIBLE")        (hidden . 0) (elev-fill . 0) (active . 1) (label . "DETAIL C - 15 MM SHADOW GAP"))
          ((code . "V04") (kind . "ISO")        (parent . "-")   (sheet . "SHT_04") (scale . "1:60")  (style . "SHADED_VISIBLE") (hidden . 0) (elev-fill . 1) (active . 1) (label . "3D MASTER ASSEMBLY (ISO)"))))
      (cons 'card3-kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD3-KV-SCHEMA*))
      (cons 'card3-rows
        '(((layer . "6mm Antique Mirror") (aci . 142) (rgb . "145,128,106")           (hatch-pat . "AR-RROOF") (h-scale . 2.0) (h-angle . 45.0) (l-transp . 0) (action . "SYNC"))
          ((layer . "R-MAT-WOOD-SOLID")   (aci . 30)  (rgb . "88,54,32, 124,74,40")   (hatch-pat . "ANSI38")   (h-scale . 6.0) (h-angle . 0.0)  (l-transp . 0) (action . "SYNC"))
          ((layer . "4.75mm MR MDF")      (aci . 32)  (rgb . "165,120,80")            (hatch-pat . "ANSI31")   (h-scale . 5.0) (h-angle . 0.0)  (l-transp . 0) (action . "SYNC"))
          ((layer . "12mm Gypsum")        (aci . 104) (rgb . "240,238,234, 215,215,210") (hatch-pat . "ANSI32") (h-scale . 2.0) (h-angle . 0.0) (l-transp . 0) (action . "SYNC"))
          ((layer . "Black Anodized Trim")(aci . 90)  (rgb . "45,48,54")              (hatch-pat . "ANSI34")   (h-scale . 3.0) (h-angle . 0.0)  (l-transp . 0) (action . "LOCKED"))))
      (cons 'card4-kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD4-KV-SCHEMA*))
      (cons 'card5-rows
        '(((path . "0")     (node-tree . "H31-CF04_Master_Assembly")     (vis . "ON")  (mode . "NORMAL")  (opac . 100) (views-hide . "-")   (mat-ovr . "-"))
          ((path . "0.1")   (node-tree . "|- Mirror_Panels [x12]")       (vis . "ON")  (mode . "NORMAL")  (opac . 100) (views-hide . "V02") (mat-ovr . "6mm Antique Mirror"))
          ((path . "0.2")   (node-tree . "|- Suspension_Frame")          (vis . "ON")  (mode . "NORMAL")  (opac . 100) (views-hide . "-")   (mat-ovr . "-"))
          ((path . "0.2.1") (node-tree . "|  |- Hanging_Wire [x80]")     (vis . "ON")  (mode . "NORMAL")  (opac . 100) (views-hide . "V01") (mat-ovr . "-"))
          ((path . "0.2.2") (node-tree . "|  `- Channel_Track [x16]")    (vis . "ON")  (mode . "NORMAL")  (opac . 100) (views-hide . "-")   (mat-ovr . "Black Anodized Trim"))
          ((path . "0.3")   (node-tree . "`- Context_Architecture")       (vis . "ON")  (mode . "REF")     (opac . 35)  (views-hide . "V02") (mat-ovr . "-"))
          ((path . "0.3.1") (node-tree . "   |- Context_CF05_Bulkhead")  (vis . "ON")  (mode . "REF")     (opac . 35)  (views-hide . "-")   (mat-ovr . "12mm Gypsum"))
          ((path . "0.3.2") (node-tree . "   `- Context_Slab_Soffit")    (vis . "OFF") (mode . "DISABLE") (opac . 0)   (views-hide . "ALL") (mat-ovr . "-"))))
    )
  )

  (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (setvar "CMDECHO" 0)
  (setvar "OSMODE"  0)
  (sca2d:cards-spawn-cluster doc mspace "DEMO_OWNER" "H31-CF04_Master_Assembly"
    "SC_LINK: H31-CF04_Master_Assembly.sc  (4 sheets | 7 views | 15 dims | 26 notes)"
    pt txtH sampleData)
  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
  (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
  (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (princ "\n[SC2D-CARDS-DEMO OK] Spawned 5 live editable MText cards (2-column HUD cluster). Edit any card and run SC2D-CARDS-VALIDATE.")
  (princ)
)

;; SC2D-CARDS-VALIDATE - Parses, validates & re-beautifies all staged SCA2D MText cards (preserving SC_LINK!)
(defun c:SC2D-CARDS-VALIDATE ( / *error* cards it obj meta own cid rawName linkBan kvSch tblSch tblTitle
                                 parsed kvOut rowsOut invCnt invMsgs curH fmtRes okCnt badCnt)
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-CARDS-VALIDATE Error]: " msg))
    )
    (princ)
  )

  (setq cards (sca2d:cards-collect nil nil) okCnt 0 badCnt 0)
  (if (null cards)
    (princ "\n[SC2D-CARDS-VALIDATE] No SCA2D MText cards found in Model Space.")
    (progn
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (foreach it cards
        (setq obj     (cdr (assoc 'obj it))
              meta    (cdr (assoc 'meta it))
              own     (cdr (assoc 'owner meta))
              cid     (strcase (cdr (assoc 'card-id meta)))
              rawName (cdr (assoc 'raw-name meta))
              linkBan (if (= cid "CARD1") (sca2d:card-extract-link-banner obj) nil)
              kvSch   (cond ((= cid "CARD1") *SCA2D-CARD1-KV-SCHEMA*)
                            ((= cid "CARD3") *SCA2D-CARD3-KV-SCHEMA*)
                            ((= cid "CARD4") *SCA2D-CARD4-KV-SCHEMA*)
                            (T nil))
              tblSch  (cond ((= cid "CARD1") *SCA2D-CARD1-TABLE-SCHEMA*)
                            ((= cid "CARD2") *SCA2D-CARD2-TABLE-SCHEMA*)
                            ((= cid "CARD3") *SCA2D-CARD3-TABLE-SCHEMA*)
                            ((= cid "CARD5") *SCA2D-CARD5-TABLE-SCHEMA*)
                            (T nil))
              tblTitle (cond ((= cid "CARD1") "SHEETS & TITLEBLOCK OVERRIDES")
                             ((= cid "CARD2") "VIEWS, SECTIONS & DETAILS (2-WAY GIZMO SYNC)")
                             ((= cid "CARD3") "MATERIALS -> LAYERS & HATCHES (SC_RAW / R2L_STUDIO)")
                             ((= cid "CARD5") "COMPONENT HIERARCHY (GROUPED [xN] | INHERITED VIS/MODE/OPAC)")
                             (T nil))
              parsed  (sca2d:card-parse obj kvSch tblSch)
              kvOut   (nth 0 parsed)
              rowsOut (nth 1 parsed)
              invCnt  (nth 2 parsed)
              invMsgs (nth 3 parsed))
        (if (= invCnt 0)
          (progn
            (setq curH (vl-catch-all-apply 'vla-get-Height (list obj)))
            (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0)) (setq curH 18.0))
            (setq fmtRes (sca2d:card-format cid rawName linkBan kvSch kvOut tblTitle tblSch rowsOut))
            (vl-catch-all-apply 'vla-put-TextString (list obj (nth 0 fmtRes)))
            (sca2d:mt-fit-width obj curH (nth 1 fmtRes))
            (sca2d:mt-apply-bg-mask obj)
            (sca2d:card-write-xrec obj own cid rawName (sca2d:str-hash (nth 0 fmtRes)))
            (setq okCnt (1+ okCnt))
            (princ (strcat "\n  [OK] " cid " (" (itoa (length kvOut)) " KV, " (itoa (length rowsOut)) " rows) -> re-beautified."))
          )
          (progn
            (setq badCnt (1+ badCnt))
            (princ (strcat "\n  [WARN] " cid " has " (itoa invCnt) " invalid token(s): "
                           (sca2d:str-join ", " invMsgs) " — left unformatted so your edits stay intact."))
          )
        )
      )
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ (strcat "\n[SC2D-CARDS-VALIDATE] Validated " (itoa (+ okCnt badCnt)) " card(s): "
                 (itoa okCnt) " OK, " (itoa badCnt) " warning(s)."))
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/04_SCA2D_Stage_Cards.lsp] Hardened 5-Card MText Engine loaded.")
)
(princ)
