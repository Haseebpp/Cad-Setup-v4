;;; ============================================================================
;;; 03_SCA2D_Material_Engine.lsp - CIE Lab Matcher, Multi-RGB Engine & User Lib
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 2 - Full Legacy-Parity Material Intelligence + Custom
;;;            User Library + Comma-Separated Multi-RGB Clustering & .PAT Engine
;;; Note     : Zero runtime dependency on 10_Auto2DProjector or 13_SolidCraftLink.
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-USER-MAT-PRESETS*)) (setq *SCA2D-USER-MAT-PRESETS* nil))
(if (not (boundp '*SCA2D-USER-MAT-RULES*))   (setq *SCA2D-USER-MAT-RULES*   nil))
(if (not (boundp '*SCA2D-ACI-RGB-CACHE*))    (setq *SCA2D-ACI-RGB-CACHE*    nil))
(if (not (boundp '*SCA2D-REALISTIC-CACHE*))  (setq *SCA2D-REALISTIC-CACHE*  nil))
(if (not (boundp '*SCA2D-PAT-TYPE-CACHE*))   (setq *SCA2D-PAT-TYPE-CACHE*   nil))
(if (not (boundp '*SCA2D-TEMP-FILES*))       (setq *SCA2D-TEMP-FILES*       nil))

(setq *SCA2D-VALID-LINEWEIGHTS*
  '(0 5 9 13 15 18 20 25 30 35 40 50 53 60 70 80 90 100 106 120 140 158 200 211))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: MULTI-RGB PARSER, FORMATTER & COLOR MATH (CIE LAB + HSV)
;;; ----------------------------------------------------------------------------

(defun scmat:parse-nonneg-int (s / i len ch ok)
  (setq s (vl-string-trim " \t" (if (and s (= (type s) 'STR)) s (if s (vl-princ-to-string s) ""))))
  (if (> (setq len (strlen s)) 0)
    (progn
      (setq i 1 ok T)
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

(defun sca2d:rgb->int (r g b)
  (+ (* (min 255 (max 0 (fix r))) 65536)
     (* (min 255 (max 0 (fix g))) 256)
     (min 255 (max 0 (fix b))))
)

(defun sca2d:rgb-int->comps (rgbInt / c)
  (setq c (logand (fix rgbInt) 16777215))
  (list (lsh (logand c 16711680) -16)
        (lsh (logand c 65280) -8)
        (logand c 255))
)

(defun sca2d:rgb-int->str (rgbInt / comps)
  (setq comps (sca2d:rgb-int->comps rgbInt))
  (strcat (itoa (nth 0 comps)) "," (itoa (nth 1 comps)) "," (itoa (nth 2 comps)))
)

;; Parse 1 or more RGB triplets from a string:
;;   Accepts:
;;     - Single RGB                  : "88,54,32"
;;     - Comma-separated triplets    : "88,54,32, 124,74,40, 154,94,46"
;;     - Semicolon / pipe / slash    : "88,54,32; 124,74,40" or "88,54,32 | 124,74,40"
;;   Returns deduplicated list of (list r g b rgbInt "R,G,B") or nil if invalid!
(defun sca2d:parse-rgb-list (rawStr / norm pos tok toks vals n i r g b rgbInt seen out)
  (if (not (and rawStr (= (type rawStr) 'STR)))
    nil
    (progn
      (setq norm (vl-string-trim " \t" (vl-string-translate ",;|/\t" "     " rawStr))
            toks nil)
      (while (> (strlen norm) 0)
        (if (setq pos (vl-string-search " " norm))
          (progn
            (setq tok  (substr norm 1 pos)
                  norm (vl-string-left-trim " " (substr norm (+ pos 2))))
            (if (> (strlen tok) 0) (setq toks (cons tok toks)))
          )
          (setq toks (cons norm toks) norm "")
        )
      )
      (setq toks (reverse toks)
            n    (length toks))
      (if (and (>= n 3) (= (rem n 3) 0))
        (progn
          (setq vals (mapcar 'scmat:parse-nonneg-int toks))
          (if (and (vl-every 'numberp vals)
                   (vl-every '(lambda (x) (and (>= x 0) (<= x 255))) vals))
            (progn
              (setq i 0 seen nil out nil)
              (while (< i n)
                (setq r      (nth i vals)
                      g      (nth (+ i 1) vals)
                      b      (nth (+ i 2) vals)
                      rgbInt (sca2d:rgb->int r g b))
                (if (not (member rgbInt seen))
                  (setq seen (cons rgbInt seen)
                        out  (cons (list r g b rgbInt (strcat (itoa r) "," (itoa g) "," (itoa b))) out))
                )
                (setq i (+ i 3))
              )
              (reverse out)
            )
            nil
          )
        )
        nil
      )
    )
  )
)

;; Format a parsed rgbList or raw string canonically as comma-separated triplets:
;;   "88,54,32" or "88,54,32, 124,74,40, 154,94,46"
(defun sca2d:format-rgb-list (parsedOrStr / items parts it)
  (setq items (cond
                ((= (type parsedOrStr) 'STR) (sca2d:parse-rgb-list parsedOrStr))
                ((listp parsedOrStr) parsedOrStr)
                (T nil))
        parts nil)
  (foreach it items
    (cond
      ((and (listp it) (>= (length it) 5))
       (setq parts (cons (nth 4 it) parts)))
      ((and (listp it) (>= (length it) 3))
       (setq parts (cons (strcat (itoa (fix (nth 0 it))) "," (itoa (fix (nth 1 it))) "," (itoa (fix (nth 2 it)))) parts)))
      ((numberp it)
       (setq parts (cons (sca2d:rgb-int->str it) parts)))
      ((= (type it) 'STR)
       (setq parts (cons it parts)))
    )
  )
  (if parts
    (sca2d:str-join ", " (reverse parts))
    ""
  )
)

;; Combine two multi-RGB strings with deduplication -> canonical comma-separated string
(defun sca2d:merge-rgb-strings (s1 s2 / l1 l2 seen out it)
  (setq l1   (if (and s1 (= (type s1) 'STR)) (sca2d:parse-rgb-list s1) nil)
        l2   (if (and s2 (= (type s2) 'STR)) (sca2d:parse-rgb-list s2) nil)
        seen nil
        out  nil)
  (foreach it (append l1 l2)
    (if (not (member (nth 3 it) seen))
      (setq seen (cons (nth 3 it) seen)
            out  (cons it out))
    )
  )
  (sca2d:format-rgb-list (reverse out))
)

;; Extract list of 24-bit integer RGBs from a row's 'rgb field
(defun scmat:row-rgb-ints (row / raw parsed)
  (setq raw    (cdr (assoc 'rgb row))
        parsed (if (and raw (= (type raw) 'STR)) (sca2d:parse-rgb-list raw) nil))
  (if parsed (mapcar '(lambda (x) (nth 3 x)) parsed) nil)
)

(defun scmat:srgb-linear (c / v)
  (setq v (/ (float c) 255.0))
  (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4))
)

(defun scmat:lab-f (tVal)
  (if (> tVal 0.008856) (expt tVal (/ 1.0 3.0)) (+ (* 7.787 tVal) (/ 16.0 116.0)))
)

;; Convert (r g b) [0..255] -> (list L a b C) in CIE D65 Lab space
(defun scmat:rgb->lab (r g b / rl gl bl x y z fx fy fz lVal aVal bVal cVal)
  (setq rl   (scmat:srgb-linear r)
        gl   (scmat:srgb-linear g)
        bl   (scmat:srgb-linear b)
        x    (/ (+ (* rl 0.4124564) (* gl 0.3575761) (* bl 0.1804375)) 0.95047)
        y    (/ (+ (* rl 0.2126729) (* gl 0.7151522) (* bl 0.0721750)) 1.00000)
        z    (/ (+ (* rl 0.0193339) (* gl 0.1191920) (* bl 0.9503041)) 1.08883)
        fx   (scmat:lab-f x)
        fy   (scmat:lab-f y)
        fz   (scmat:lab-f z)
        lVal (- (* 116.0 fy) 16.0)
        aVal (* 500.0 (- fx fy))
        bVal (* 200.0 (- fy fz))
        cVal (sqrt (+ (* aVal aVal) (* bVal bVal))))
  (list lVal aVal bVal cVal)
)

;; Convert (r g b) [0..255] -> (list H S V)
(defun scmat:rgb->hsv (r g b / rf gf bf cmax cmin delta h s v)
  (setq rf    (/ (float r) 255.0)
        gf    (/ (float g) 255.0)
        bf    (/ (float b) 255.0)
        cmax  (max rf gf bf)
        cmin  (min rf gf bf)
        delta (- cmax cmin)
        v     cmax
        s     (if (> cmax 1e-6) (/ delta cmax) 0.0)
        h     (cond
                ((<= delta 1e-6) 0.0)
                ((= cmax rf) (* 60.0 (rem (+ (/ (- gf bf) delta) 6.0) 6.0)))
                ((= cmax gf) (* 60.0 (+ (/ (- bf rf) delta) 2.0)))
                (T           (* 60.0 (+ (/ (- rf gf) delta) 4.0)))))
  (list h s v)
)

;; Weighted CIE Lab + achromatic/chromatic barrier + hue separation distance
;; (100% parity with legacy 13c_R2L_Realistic_Matcher.lsp)
(defun scmat:perceptual-dist (lab1 hsv1 lab2 hsv2 / dl da db de c1 c2 hDiff chromaPen huePen)
  (setq dl        (- (nth 0 lab1) (nth 0 lab2))
        da        (- (nth 1 lab1) (nth 1 lab2))
        db        (- (nth 2 lab1) (nth 2 lab2))
        de        (sqrt (+ (* dl dl) (* da da) (* db db)))
        c1        (nth 3 lab1)
        c2        (nth 3 lab2)
        chromaPen 0.0
        huePen    0.0)
  (if (or (and (> c1 14.0) (< c2 5.0))
          (and (> c2 14.0) (< c1 5.0)))
    (setq chromaPen 14.0)
  )
  (if (and (> c1 10.0) (> c2 10.0))
    (progn
      (setq hDiff (abs (- (nth 0 hsv1) (nth 0 hsv2))))
      (if (> hDiff 180.0) (setq hDiff (- 360.0 hDiff)))
      (setq huePen (* 0.14 hDiff))
    )
  )
  (+ de chromaPen huePen)
)

(defun scmat:rgb-int-dist (rgbInt1 rgbInt2 / c1 c2)
  (if (= rgbInt1 rgbInt2)
    0.0
    (progn
      (setq c1 (sca2d:rgb-int->comps rgbInt1)
            c2 (sca2d:rgb-int->comps rgbInt2))
      (scmat:perceptual-dist
        (scmat:rgb->lab (nth 0 c1) (nth 1 c1) (nth 2 c1))
        (scmat:rgb->hsv (nth 0 c1) (nth 1 c1) (nth 2 c1))
        (scmat:rgb->lab (nth 0 c2) (nth 1 c2) (nth 2 c2))
        (scmat:rgb->hsv (nth 0 c2) (nth 1 c2) (nth 2 c2)))
    )
  )
)

(defun scmat:snap-lineweight (lw / target best bestDiff v d)
  (if (numberp lw)
    (progn
      (setq target (fix lw))
      (if (or (= target -3) (member target *SCA2D-VALID-LINEWEIGHTS*))
        target
        (progn
          (setq best     (car *SCA2D-VALID-LINEWEIGHTS*)
                bestDiff (abs (- target best)))
          (foreach v (cdr *SCA2D-VALID-LINEWEIGHTS*)
            (setq d (abs (- target v)))
            (if (< d bestDiff) (setq best v bestDiff d))
          )
          best
        )
      )
    )
    25
  )
)

;; Strip trailing numeric collision suffix (-02, -03, ...) to get base material family key
(defun scmat:base-material-key (layName / s len i dashPos suffix allDigits j ch)
  (setq s       (vl-string-trim " \t" (if (and layName (= (type layName) 'STR)) layName ""))
        len     (strlen s)
        dashPos nil
        i       len)
  (while (and (> i 1) (null dashPos))
    (if (= (substr s i 1) "-") (setq dashPos i))
    (setq i (1- i))
  )
  (if (and dashPos (> dashPos 1) (>= (- len dashPos) 2))
    (progn
      (setq suffix    (substr s (1+ dashPos))
            allDigits T
            j         1)
      (while (and allDigits (<= j (strlen suffix)))
        (setq ch (ascii (substr suffix j 1)))
        (if (or (< ch 48) (> ch 57)) (setq allDigits nil))
        (setq j (1+ j))
      )
      (if allDigits (substr s 1 (1- dashPos)) s)
    )
    s
  )
)

(defun scmat:allocate-unique-layer (baseName usedNamesU / baseU idx cand)
  (setq baseU (strcase baseName))
  (if (not (member baseU usedNamesU))
    baseName
    (progn
      (setq idx 2 cand nil)
      (while (null cand)
        (setq cand (strcat baseName "-" (if (< idx 10) (strcat "0" (itoa idx)) (itoa idx))))
        (if (member (strcase cand) usedNamesU) (setq cand nil idx (1+ idx)))
      )
      cand
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: REALISTIC DB, STUDIO PRESETS & PERSISTENT USER LIBRARY
;;; ----------------------------------------------------------------------------

(defun scmat:fallback-realistic-rows ()
  '(
    ("R-MAT-WALL"         104 "255,255,255" "CONTINUOUS" 25 T "ANSI32"   2.0  0.0  0  nil "Architectural Walls - White drywall / plaster")
    ("R-MAT-WALL"         104 "240,238,234" "CONTINUOUS" 25 T "ANSI32"   2.0  0.0  0  nil "Architectural Walls - Off-white plaster wall")
    ("R-MAT-WOOD-SOLID"   30  "92,56,34"    "CONTINUOUS" 25 T "ANSI38"   6.0  0.0  0  nil "Solid Wood - Dark walnut timber")
    ("R-MAT-WOOD-SOLID"   30  "154,94,46"   "CONTINUOUS" 25 T "ANSI38"   6.0  0.0  0  nil "Solid Wood - Warm hardwood timber")
    ("R-MAT-WOOD-PANEL"   32  "168,124,78"  "CONTINUOUS" 25 T "ANSI31"   5.0  0.0  0  nil "Wood Panel - MDF / plywood substrate")
    ("R-MAT-WOOD-VENEER"  40  "186,144,96"  "CONTINUOUS" 15 T "TRANS"    5.0  0.0  0  nil "Wood Veneer - Natural oak veneer")
    ("R-MAT-LAMI-MELM"    42  "214,200,178" "CONTINUOUS" 18 T "ANSI31"   3.0  0.0  0  nil "Laminate / Melamine - Beige / cashmere HPL")
    ("R-MAT-METAL"        90  "28,28,30"    "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Metal Structure - Matte black steel")
    ("R-MAT-METAL"        90  "96,100,106"  "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Metal Structure - Dark grey steel")
    ("R-MAT-METAL"        90  "165,170,176" "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Metal Structure - Brushed stainless steel")
    ("R-MAT-METAL"        90  "200,170,96"  "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Metal Structure - Brushed brass trim")
    ("R-MAT-GLASS"        140 "180,218,230" "CONTINUOUS" 18 T "NONE"     1.0  0.0  20 nil "Glass - Clear / tempered glass")
    ("R-MAT-MIRROR"       142 "208,224,234" "CONTINUOUS" 18 T "AR-RROOF" 2.0 45.0  0  nil "Mirror - Silvered glass mirror")
    ("R-MAT-CORIAN"       51  "245,242,235" "CONTINUOUS" 25 T "AR-SAND"  0.5  0.0  0  nil "Corian / Solid Surface")
    ("R-MAT-STONE-MARBLE" 152 "226,225,222" "CONTINUOUS" 25 T "MARBLE2"  1.0  0.0  0  nil "Marble - Veined marble")
    ("R-MAT-STONE-QUARTZ" 162 "196,195,192" "CONTINUOUS" 25 T "NET"      4.0  0.0  0  nil "Quartz - Composite stone")
    ("R-MAT-STONE-SOLID"  150 "116,114,112" "CONTINUOUS" 25 T "AR-CONC"  1.0  0.0  0  nil "Solid Stone - Granite / basalt")
    ("R-MAT-FABRIC"       211 "168,158,146" "CONTINUOUS" 15 T "ANSI37"   3.0  0.0  0  nil "Fabric - Acoustic textile panel")
    ("R-MAT-UPHL"         213 "142,88,58"   "CONTINUOUS" 18 T "HOUND"    4.0  0.0  0  nil "Upholstery & Leather")
    ("R-MAT-PNT-COAT"     11  "196,82,64"   "CONTINUOUS" 13 T "DOTS"     8.0  0.0  0  nil "Paint / Coating - PU lacquer")
    ("R-MAT-PLNT"         72  "70,128,56"   "CONTINUOUS" 18 T "NONE"     1.0  0.0  0  nil "Plants & Biophilia")
    ("R-MAT-LIGHTING"     5   "255,240,180" "CONTINUOUS" 25 T "NONE"     1.0  0.0  0  nil "Lighting - LED profile / diffuser")
  )
)

(defun scmat:fallback-hints ()
  '(
    ("R-MAT-WALL"         0.0 ("WALL" "DRYWALL" "GYPSUM" "PLASTER" "PARTITION"))
    ("R-MAT-WOOD-SOLID"   0.0 ("WALNUT" "OAK" "TEAK" "TIMBER" "WOOD" "HARDWOOD"))
    ("R-MAT-WOOD-PANEL"   1.0 ("MDF" "PLYWOOD" "PLY" "BOARD" "CARCASS"))
    ("R-MAT-WOOD-VENEER"  1.5 ("VENEER" "SLAT"))
    ("R-MAT-LAMI-MELM"    2.0 ("LAMINATE" "MELAMINE" "HPL" "MFC"))
    ("R-MAT-METAL"        0.0 ("METAL" "STEEL" "ALUM" "BRASS" "BRONZE" "IRON" "CHROME" "STAINLESS" "FRAME"))
    ("R-MAT-GLASS"        0.0 ("GLASS" "GLAZING" "VITRINE"))
    ("R-MAT-MIRROR"       4.0 ("MIRROR"))
    ("R-MAT-CORIAN"       5.0 ("CORIAN" "SOLID-SURFACE" "COUNTERTOP"))
    ("R-MAT-STONE-MARBLE" 2.5 ("MARBLE" "CALACATTA" "CARRARA" "TRAVERTINE"))
    ("R-MAT-STONE-QUARTZ" 3.0 ("QUARTZ" "SILESTONE" "DEKTON" "PORCELAIN"))
    ("R-MAT-STONE-SOLID"  3.0 ("STONE" "GRANITE" "BASALT" "SLATE" "CONCRETE"))
    ("R-MAT-FABRIC"       2.0 ("FABRIC" "TEXTILE" "LINEN" "FELT" "ACOUSTIC"))
    ("R-MAT-UPHL"         3.5 ("LEATHER" "UPHOLSTERY" "VELVET" "CUSHION"))
    ("R-MAT-PNT-COAT"     2.5 ("PAINT" "LACQUER" "COAT" "ENAMEL"))
    ("R-MAT-PLNT"         0.0 ("PLANT" "FOLIAGE" "MOSS" "GREEN" "TREE"))
    ("R-MAT-LIGHTING"     1.5 ("LIGHT" "LED" "LAMP" "DIFFUSER"))
  )
)

(defun scmat:realistic-db ( / cand baseDir)
  (if (not (and (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*))
    (progn
      (setq cand (findfile "Db_RealisticLayers.lsp"))
      (if (and (null cand) (fboundp 'CadSetup:GetDir) (setq baseDir (CadSetup:GetDir)))
        (setq cand (findfile (strcat baseDir "\\Database\\Db_RealisticLayers.lsp")))
      )
      (if cand (vl-catch-all-apply 'load (list cand)))
    )
  )
  (if (and (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*)
    *CadSetup-Realistic-Layers-Data*
    (scmat:fallback-realistic-rows)
  )
)

(defun scmat:realistic-hints ()
  (scmat:realistic-db)
  (if (and (boundp '*CadSetup-Realistic-Material-Hints*) *CadSetup-Realistic-Material-Hints*)
    *CadSetup-Realistic-Material-Hints*
    (scmat:fallback-hints)
  )
)

;; Return unified unique studio + user presets list (12-col Db_Layers format):
;;   User presets take precedence over built-in Db_Layers / Db_RealisticLayers presets.
(defun scmat:all-presets ( / seen out rec nm key)
  (setq seen nil out nil)
  ;; 1. Persistent user presets first (highest priority)
  (foreach rec *SCA2D-USER-MAT-PRESETS*
    (if (and (listp rec) (>= (length rec) 10) (= (type (nth 0 rec)) 'STR))
      (progn
        (setq key (strcase (nth 0 rec)))
        (if (not (member key seen))
          (setq seen (cons key seen) out (cons rec out))
        )
      )
    )
  )
  ;; 2. Built-in Db_Layers R-MAT-* rows (exact studio spec)
  (if (and (boundp '*CadSetup-Layers-Data*) *CadSetup-Layers-Data*)
    (foreach rec *CadSetup-Layers-Data*
      (setq nm (nth 0 rec))
      (if (and (= (type nm) 'STR) (wcmatch (strcase nm) "R-MAT-*"))
        (progn
          (setq key (strcase nm))
          (if (not (member key seen))
            (setq seen (cons key seen) out (cons rec out))
          )
        )
      )
    )
  )
  ;; 3. Any additional unique families from Db_RealisticLayers / fallback
  (foreach rec (scmat:realistic-db)
    (if (and (listp rec) (>= (length rec) 10) (= (type (nth 0 rec)) 'STR))
      (progn
        (setq key (strcase (nth 0 rec)))
        (if (not (member key seen))
          (setq seen (cons key seen) out (cons rec out))
        )
      )
    )
  )
  (vl-sort out '(lambda (a b) (< (strcase (nth 0 a)) (strcase (nth 0 b)))))
)

;; Look up 12-col preset by exact layer name OR base family name (stripping -02, -03)
(defun scmat:find-preset-by-name (layName / u baseU presets rec hit baseHit)
  (if (not (and layName (= (type layName) 'STR) (> (strlen layName) 0)))
    nil
    (progn
      (setq u       (strcase (vl-string-trim " \t" layName))
            baseU   (strcase (scmat:base-material-key u))
            presets (scmat:all-presets)
            hit     nil
            baseHit nil)
      (foreach rec presets
        (cond
          ((= (strcase (nth 0 rec)) u)     (setq hit rec))
          ((= (strcase (nth 0 rec)) baseU) (if (null baseHit) (setq baseHit rec)))
        )
      )
      (if hit hit baseHit)
    )
  )
)

;; Look up persistent user rule by Material Name first, then by any RGB in rgbStr
(defun scmat:find-user-rule (matNameOrNil rgbStrOrNil / uName rgbList rgbStrs rule mk mkey found)
  (setq uName   (if (and matNameOrNil (= (type matNameOrNil) 'STR))
                  (strcase (vl-string-trim " \t" matNameOrNil))
                  "")
        rgbList (if (and rgbStrOrNil (= (type rgbStrOrNil) 'STR)) (sca2d:parse-rgb-list rgbStrOrNil) nil)
        rgbStrs (mapcar '(lambda (x) (nth 4 x)) rgbList)
        found   nil)
  ;; Priority 1: Exact Material Name match
  (if (> (strlen uName) 0)
    (foreach rule *SCA2D-USER-MAT-RULES*
      (if (and (null found) (listp rule) (>= (length rule) 10)
               (= (strcase (vl-princ-to-string (nth 0 rule))) "NAME")
               (= (strcase (vl-princ-to-string (nth 1 rule))) uName))
        (setq found rule)
      )
    )
  )
  ;; Priority 2: Exact RGB match
  (if (and (null found) rgbStrs)
    (foreach rule *SCA2D-USER-MAT-RULES*
      (if (and (null found) (listp rule) (>= (length rule) 10)
               (= (strcase (vl-princ-to-string (nth 0 rule))) "RGB"))
        (progn
          (setq mkey (sca2d:format-rgb-list (vl-princ-to-string (nth 1 rule))))
          (if (member mkey rgbStrs) (setq found rule))
        )
      )
    )
  )
  found
)

(defun scmat:escape-lisp-str (s / i len ch out)
  (if (not (and s (= (type s) 'STR)))
    ""
    (progn
      (setq i 1 len (strlen s) out "")
      (while (<= i len)
        (setq ch (substr s i 1))
        (cond ((= ch "\\") (setq out (strcat out "\\\\")))
              ((= ch "\"") (setq out (strcat out "\\\"")))
              (T           (setq out (strcat out ch))))
        (setq i (1+ i))
      )
      out
    )
  )
)

;; Save *SCA2D-USER-MAT-PRESETS* & *SCA2D-USER-MAT-RULES* to Config/SCA2D_UserMaterials.lsp
(defun scmat:persist-user-library ( / cfgPath fh p r)
  (setq cfgPath (sca2d:config-path "SCA2D_UserMaterials.lsp"))
  (if (and cfgPath (setq fh (open cfgPath "w")))
    (progn
      (write-line ";;; ============================================================================" fh)
      (write-line ";;; SCA2D_UserMaterials.lsp - Persistent User Material Presets & Mapping Rules" fh)
      (write-line ";;; Auto-managed by SC2D-MAT (S2M). Safe to edit manually as pure AutoLISP data." fh)
      (write-line ";;; ============================================================================" fh)
      (write-line "" fh)
      (write-line "(setq *SCA2D-USER-MAT-PRESETS* '(" fh)
      (foreach p *SCA2D-USER-MAT-PRESETS*
        (write-line
          (strcat "  (\"" (scmat:escape-lisp-str (nth 0 p)) "\" "
                  (itoa (fix (nth 1 p))) " "
                  "\"" (scmat:escape-lisp-str (nth 2 p)) "\" "
                  "\"" (scmat:escape-lisp-str (nth 3 p)) "\" "
                  (itoa (fix (nth 4 p))) " "
                  (if (nth 5 p) "T" "nil") " "
                  "\"" (scmat:escape-lisp-str (nth 6 p)) "\" "
                  (rtos (float (nth 7 p)) 2 2) " "
                  (rtos (float (nth 8 p)) 2 1) " "
                  (itoa (fix (nth 9 p))) " "
                  (if (nth 10 p) "T" "nil") " "
                  "\"" (scmat:escape-lisp-str (if (nth 11 p) (nth 11 p) "")) "\")")
          fh)
      )
      (write-line "))" fh)
      (write-line "" fh)
      (write-line "(setq *SCA2D-USER-MAT-RULES* '(" fh)
      (foreach r *SCA2D-USER-MAT-RULES*
        (write-line
          (strcat "  (\"" (scmat:escape-lisp-str (nth 0 r)) "\" "
                  "\"" (scmat:escape-lisp-str (nth 1 r)) "\" "
                  "\"" (scmat:escape-lisp-str (nth 2 r)) "\" "
                  (if (nth 3 r) "T" "nil") " "
                  "\"" (scmat:escape-lisp-str (if (nth 4 r) (nth 4 r) "")) "\" "
                  (itoa (fix (nth 5 r))) " "
                  "\"" (scmat:escape-lisp-str (nth 6 r)) "\" "
                  (rtos (float (nth 7 r)) 2 2) " "
                  (rtos (float (nth 8 r)) 2 1) " "
                  (itoa (fix (nth 9 r))) " "
                  "\"" (scmat:escape-lisp-str (if (nth 10 r) (nth 10 r) "CONTINUOUS")) "\" "
                  (itoa (if (numberp (nth 11 r)) (fix (nth 11 r)) 25)) " "
                  (if (nth 12 r) "T" "nil") " "
                  (if (nth 13 r) "T" "nil") " "
                  "\"" (scmat:escape-lisp-str (if (nth 14 r) (nth 14 r) "")) "\")")
          fh)
      )
      (write-line "))" fh)
      (write-line "(princ)" fh)
      (close fh)
      (setq *SCA2D-REALISTIC-CACHE* nil)
      T
    )
    nil
  )
)

;; Upsert a user preset & mapping rule(s) from an edited Card 3 row and persist to disk!
(defun scmat:save-row-to-user-library (row keepNameP / lay aci rgbList firstRgb hPat hSc hAng lTr
                                                       ltype lwt plotP lockP desc scMat presetNm
                                                       newPreset newRules it rStr rule)
  (setq lay      (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
        aci      (if (numberp (cdr (assoc 'aci row))) (fix (cdr (assoc 'aci row))) 7)
        rgbList  (sca2d:parse-rgb-list (vl-princ-to-string (cdr (assoc 'rgb row))))
        firstRgb (if rgbList (nth 4 (car rgbList)) "180,180,180")
        hPat     (if (cdr (assoc 'hatch-pat row)) (strcase (vl-princ-to-string (cdr (assoc 'hatch-pat row)))) "ANSI31")
        hSc      (if (numberp (cdr (assoc 'h-scale row))) (float (cdr (assoc 'h-scale row))) 1.0)
        hAng     (if (numberp (cdr (assoc 'h-angle row))) (float (cdr (assoc 'h-angle row))) 0.0)
        lTr      (if (numberp (cdr (assoc 'l-transp row))) (fix (cdr (assoc 'l-transp row))) 0)
        ltype    (if (and (assoc 'ltype row) (cdr (assoc 'ltype row))) (cdr (assoc 'ltype row)) "CONTINUOUS")
        lwt      (if (and (assoc 'lwt row) (numberp (cdr (assoc 'lwt row)))) (fix (cdr (assoc 'lwt row))) 25)
        plotP    (if (assoc 'plot row) (not (null (cdr (assoc 'plot row)))) T)
        lockP    (if (assoc 'locked row) (not (null (cdr (assoc 'locked row)))) nil)
        desc     (if (and (assoc 'desc row) (= (type (cdr (assoc 'desc row))) 'STR)) (cdr (assoc 'desc row)) "")
        scMat    (if (and (assoc 'sc-mat row) (= (type (cdr (assoc 'sc-mat row))) 'STR)) (cdr (assoc 'sc-mat row)) lay)
        presetNm (if (and (assoc 'preset row) (= (type (cdr (assoc 'preset row))) 'STR)) (cdr (assoc 'preset row)) lay))

  ;; 1. Upsert into *SCA2D-USER-MAT-PRESETS*
  (setq newPreset (list lay aci firstRgb ltype lwt plotP hPat hSc hAng lTr lockP desc)
        *SCA2D-USER-MAT-PRESETS*
          (append (vl-remove-if '(lambda (p) (= (strcase (nth 0 p)) (strcase lay))) *SCA2D-USER-MAT-PRESETS*)
                  (list newPreset)))

  ;; 2. Upsert mapping rule by material name (if distinct/meaningful) AND by every RGB in row
  (setq newRules *SCA2D-USER-MAT-RULES*)
  (if (and scMat (> (strlen scMat) 0) (not (wcmatch (strcase scMat) "CAD_*,STEP_RGB_*,RGB_*")))
    (progn
      (setq newRules (vl-remove-if
                       '(lambda (r)
                          (and (= (strcase (nth 0 r)) "NAME")
                               (= (strcase (nth 1 r)) (strcase scMat))))
                       newRules)
            rule     (list "NAME" scMat lay keepNameP presetNm aci hPat hSc hAng lTr ltype lwt plotP lockP desc)
            newRules (append newRules (list rule)))
    )
  )
  (foreach it rgbList
    (setq rStr     (nth 4 it)
          newRules (vl-remove-if
                     '(lambda (r)
                        (and (= (strcase (nth 0 r)) "RGB")
                             (= (sca2d:format-rgb-list (nth 1 r)) rStr)))
                     newRules)
          rule     (list "RGB" rStr lay keepNameP presetNm aci hPat hSc hAng lTr ltype lwt plotP lockP desc)
          newRules (append newRules (list rule)))
  )
  (setq *SCA2D-USER-MAT-RULES* newRules)
  (scmat:persist-user-library)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: HYBRID CIE LAB + KEYWORD + USER-RULE MATERIAL MATCHER
;;; ----------------------------------------------------------------------------

(defun scmat:get-swatches ( / rawRows userP swatches item rgbP lab hsv)
  (setq rawRows (scmat:realistic-db)
        userP   *SCA2D-USER-MAT-PRESETS*)
  (if (and *SCA2D-REALISTIC-CACHE*
           (eq (nth 0 *SCA2D-REALISTIC-CACHE*) rawRows)
           (eq (nth 1 *SCA2D-REALISTIC-CACHE*) userP))
    (nth 2 *SCA2D-REALISTIC-CACHE*)
    (progn
      (setq swatches nil)
      (foreach item (append userP rawRows)
        (if (and (listp item) (>= (length item) 10)
                 (setq rgbP (car (sca2d:parse-rgb-list (nth 2 item)))))
          (progn
            (setq lab      (scmat:rgb->lab (nth 0 rgbP) (nth 1 rgbP) (nth 2 rgbP))
                  hsv      (scmat:rgb->hsv (nth 0 rgbP) (nth 1 rgbP) (nth 2 rgbP))
                  swatches (cons (list item lab hsv (strcase (nth 0 item))) swatches))
          )
        )
      )
      (setq swatches (reverse swatches)
            *SCA2D-REALISTIC-CACHE* (list rawRows userP swatches))
      swatches
    )
  )
)

(defun scmat:tokenize-hints (s / norm pos tok toks)
  (if (and s (= (type s) 'STR) (> (strlen s) 0))
    (progn
      (setq norm (vl-string-trim " \t" (strcase (vl-string-translate "_-./\\()[],:;|" "             " s)))
            toks nil)
      (while (> (strlen norm) 0)
        (if (setq pos (vl-string-search " " norm))
          (progn
            (setq tok  (substr norm 1 pos)
                  norm (vl-string-left-trim " \t" (substr norm (+ pos 2))))
            (if (> (strlen tok) 0) (setq toks (cons tok toks)))
          )
          (setq toks (cons norm toks) norm "")
        )
      )
      (reverse toks)
    )
    nil
  )
)

(defun scmat:score-name-list (names keywords weight / bestSc bestKw nm nmU nmNorm toks kw kwU kwNorm sc)
  (setq bestSc 0.0 bestKw nil)
  (foreach nm names
    (if (and nm (= (type nm) 'STR) (> (strlen nm) 0))
      (progn
        (setq nmU    (strcase nm)
              nmNorm (vl-string-translate "_-" "  " nmU)
              toks   (scmat:tokenize-hints nmU))
        (foreach kw keywords
          (setq kwU    (strcase kw)
                kwNorm (vl-string-translate "_-" "  " kwU)
                sc     0.0)
          (cond
            ((vl-string-search " " kwNorm)
             (if (or (vl-string-search kwNorm nmNorm) (vl-string-search kwU nmU))
               (setq sc (* 110.0 weight))))
            ((member kwU toks)
             (setq sc (* 100.0 weight)))
            ((and (>= (strlen kwU) 4) (vl-string-search kwU nmU))
             (setq sc (* 70.0 weight)))
          )
          (if (> sc bestSc) (setq bestSc sc bestKw kwU))
        )
      )
    )
  )
  (list bestSc bestKw)
)

;; Hybrid adaptive matcher:
;;   1. User Library Rules (*SCA2D-USER-MAT-RULES* by Name then RGB)
;;   2. CIE Lab + HSV + Keyword Hints (SC Mat Name 1.50 > Render Mat 1.45 > Root Blk 1.35 > Sub Blk 1.00 > Layer 0.85)
;; Returns 12-col preset + score + tag:
;;   (list presetRow12 bestScore colorDist matchTag userRuleOrNil)
(defun scmat:match-material (rgbStr scMatNames renderMats rootBlks subBlks layNames /
                             rgbP rgbInt uRule swatches hints lab hsv
                             hintCache hRow hKey hPen hKws s0 s1 s2 s3 s4 bSc bKw bSrc
                             sw swRow swLab swHsv swNameU hEntry pen cDist boost effScore
                             bestRow bestScore bestCDist bestTag confPct allNames ruleRow12)
  (setq rgbP   (car (sca2d:parse-rgb-list (if (and rgbStr (= (type rgbStr) 'STR)) rgbStr "180,180,180")))
        rgbInt (if rgbP (nth 3 rgbP) (sca2d:rgb->int 180 180 180))
        uRule  (scmat:find-user-rule (if scMatNames (car scMatNames) nil) (if rgbP (nth 4 rgbP) rgbStr)))
  (if uRule
    (progn
      (setq ruleRow12
        (list (nth 2 uRule)   ;; TargetLayer
              (nth 5 uRule)   ;; ACI
              (if rgbP (nth 4 rgbP) "180,180,180")
              (if (nth 10 uRule) (nth 10 uRule) "CONTINUOUS")
              (if (numberp (nth 11 uRule)) (fix (nth 11 uRule)) 25)
              (if (nth 12 uRule) T nil)
              (nth 6 uRule)   ;; Hatch
              (nth 7 uRule)   ;; HScale
              (nth 8 uRule)   ;; HRot
              (nth 9 uRule)   ;; LTransp
              (if (nth 13 uRule) T nil)
              (if (nth 14 uRule) (nth 14 uRule) "")))
      (list ruleRow12 -100.0 0.0 (strcat "[UserRule: " (nth 0 uRule) "]") uRule)
    )
    (progn
      (setq swatches  (scmat:get-swatches)
            hints     (scmat:realistic-hints)
            lab       (scmat:rgb->lab (nth 0 rgbP) (nth 1 rgbP) (nth 2 rgbP))
            hsv       (scmat:rgb->hsv (nth 0 rgbP) (nth 1 rgbP) (nth 2 rgbP))
            hintCache nil
            bestRow   nil
            bestScore 1e9
            bestCDist 1e9
            bestTag   "[Auto: RGB]")

      (foreach hRow hints
        (setq hKey (strcase (nth 0 hRow))
              hPen (float (nth 1 hRow))
              hKws (nth 2 hRow)
              s0   (scmat:score-name-list scMatNames hKws 1.50)
              s1   (scmat:score-name-list renderMats hKws 1.45)
              s2   (scmat:score-name-list rootBlks   hKws 1.35)
              s3   (scmat:score-name-list subBlks    hKws 1.00)
              s4   (scmat:score-name-list layNames   hKws 0.85)
              bSc  0.0 bKw nil bSrc nil)
        (if (> (nth 0 s0) bSc) (setq bSc (nth 0 s0) bKw (nth 1 s0) bSrc "SCMat"))
        (if (> (nth 0 s1) bSc) (setq bSc (nth 0 s1) bKw (nth 1 s1) bSrc "Mat"))
        (if (> (nth 0 s2) bSc) (setq bSc (nth 0 s2) bKw (nth 1 s2) bSrc "Comp"))
        (if (> (nth 0 s3) bSc) (setq bSc (nth 0 s3) bKw (nth 1 s3) bSrc "Block"))
        (if (> (nth 0 s4) bSc) (setq bSc (nth 0 s4) bKw (nth 1 s4) bSrc "Layer"))
        (setq hintCache (cons (list hKey hPen bSc bKw bSrc) hintCache))
      )

      (setq allNames (append scMatNames layNames))
      (foreach sw swatches
        (setq swRow   (nth 0 sw)
              swLab   (nth 1 sw)
              swHsv   (nth 2 sw)
              swNameU (nth 3 sw)
              cDist   (scmat:perceptual-dist lab hsv swLab swHsv)
              hEntry  (assoc swNameU hintCache)
              pen     (if hEntry (nth 1 hEntry) 3.0)
              boost   (if (and hEntry (> (nth 2 hEntry) 0.0))
                        (if (and (< (nth 3 lab) 5.0) (> (nth 0 lab) 92.0))
                          (min 85.0 (* 0.65 (nth 2 hEntry)))
                          (min 38.0 (* 0.30 (nth 2 hEntry)))
                        )
                        0.0))
        (if (vl-some '(lambda (ln) (and (= (type ln) 'STR) (wcmatch (strcase ln) (strcat swNameU "*")))) allNames)
          (setq boost (max boost 90.0))
        )
        (setq effScore (if (> boost 0.0) (- cDist boost) (+ cDist pen)))
        (if (< effScore bestScore)
          (progn
            (setq bestScore effScore
                  bestCDist cDist
                  bestRow   swRow)
            (if (> boost 0.0)
              (setq bestTag
                (if (and hEntry (> (nth 2 hEntry) 0.0))
                  (strcat "[Auto: " (nth 4 hEntry) " '" (nth 3 hEntry) "' + RGB]")
                  (strcat "[Auto: Layer '" swNameU "' + RGB]")))
              (progn
                (setq confPct (min 99 (max 15 (fix (- 100.0 (* 1.1 cDist)))))
                      bestTag (strcat "[Auto: RGB ~" (itoa confPct) "%]"))
              )
            )
          )
        )
      )
      (if (null bestRow)
        (setq bestRow '("R-MAT-WOOD-PANEL" 32 "168,124,78" "CONTINUOUS" 25 T "ANSI31" 5.0 0.0 0 nil "Generic Material"))
      )
      (list bestRow bestScore bestCDist bestTag nil)
    )
  )
)

;; Build a clean Compact Card 3 row alist from a matched 12-col preset + source metadata.
;; Preserves "NONE" hatch cleanly (matching legacy R2L where NONE -> SOLID on sections).
(defun scmat:make-card3-row (scMatName rgbStr layerNamingMode matchRes /
                             swRow uRule keepNameP studioName layNm rawHatch)
  (setq swRow      (nth 0 matchRes)
        uRule      (nth 4 matchRes)
        studioName (nth 0 swRow)
        keepNameP  (cond
                     (uRule (not (null (nth 3 uRule))))
                     ((= (strcase (if layerNamingMode layerNamingMode "SC_RAW")) "R2L_STUDIO") nil)
                     (T T))
        layNm      (cond
                     ((and uRule (not keepNameP)) (sca2d:sanitize-layer-name (nth 2 uRule)))
                     ((and keepNameP scMatName (= (type scMatName) 'STR) (> (strlen (vl-string-trim " \t" scMatName)) 0))
                      (sca2d:sanitize-layer-name scMatName))
                     (T (sca2d:sanitize-layer-name studioName)))
        rawHatch   (if (and (= (type (nth 6 swRow)) 'STR) (> (strlen (vl-string-trim " \t" (nth 6 swRow))) 0))
                     (strcase (vl-string-trim " \t" (nth 6 swRow)))
                     "NONE"))
  (list
    (cons 'layer     layNm)
    (cons 'aci       (if (numberp (nth 1 swRow)) (fix (nth 1 swRow)) 7))
    (cons 'rgb       (sca2d:format-rgb-list rgbStr))
    (cons 'hatch-pat rawHatch)
    (cons 'h-scale   (if (numberp (nth 7 swRow)) (float (nth 7 swRow)) 1.0))
    (cons 'h-angle   (if (numberp (nth 8 swRow)) (float (nth 8 swRow)) 0.0))
    (cons 'l-transp  (if (numberp (nth 9 swRow)) (fix (nth 9 swRow)) 0))
    (cons 'action    "SYNC")
    ;; Non-column inherited metadata (persisted in SCA2D_CARD3_PROPS XRecord & preset lookup)
    (cons 'sc-mat    (if (and scMatName (= (type scMatName) 'STR)) scMatName layNm))
    (cons 'preset    studioName)
    (cons 'ltype     (if (= (type (nth 3 swRow)) 'STR) (nth 3 swRow) "CONTINUOUS"))
    (cons 'lwt       (if (numberp (nth 4 swRow)) (scmat:snap-lineweight (nth 4 swRow)) 25))
    (cons 'plot      (if (nth 5 swRow) T nil))
    (cons 'locked    (if (nth 10 swRow) T nil))
    (cons 'desc      (if (= (type (nth 11 swRow)) 'STR) (nth 11 swRow) "")))
)

;; Resolve full layer properties (ltype, lwt, plot, l-transp, locked, desc) for ANY Card 3 row
;; by merging explicit row values -> saved props -> preset lookup by layer/preset name -> safe defaults.
(defun scmat:resolve-row-layer-props (row savedPropsMap / lay key saved pre ltype lwt plotP lTr lockP desc)
  (setq lay   (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
        key   (strcase lay)
        saved (if savedPropsMap (cdr (assoc key savedPropsMap)) nil)
        pre   (or (scmat:find-preset-by-name lay)
                  (if (and (assoc 'preset row) (cdr (assoc 'preset row)))
                    (scmat:find-preset-by-name (cdr (assoc 'preset row)))
                    nil)
                  (if (and saved (assoc 'preset saved))
                    (scmat:find-preset-by-name (cdr (assoc 'preset saved)))
                    nil))
        ltype (cond ((and (assoc 'ltype row) (= (type (cdr (assoc 'ltype row))) 'STR) (/= (cdr (assoc 'ltype row)) "")) (cdr (assoc 'ltype row)))
                    ((and saved (assoc 'ltype saved) (/= (cdr (assoc 'ltype saved)) "")) (cdr (assoc 'ltype saved)))
                    (pre (nth 3 pre))
                    (T "CONTINUOUS"))
        lwt   (cond ((and (assoc 'lwt row) (numberp (cdr (assoc 'lwt row)))) (scmat:snap-lineweight (cdr (assoc 'lwt row))))
                    ((and saved (assoc 'lwt saved) (numberp (cdr (assoc 'lwt saved)))) (scmat:snap-lineweight (cdr (assoc 'lwt saved))))
                    (pre (scmat:snap-lineweight (nth 4 pre)))
                    (T 25))
        plotP (cond ((assoc 'plot row) (not (null (cdr (assoc 'plot row)))))
                    ((and saved (assoc 'plot saved)) (not (null (cdr (assoc 'plot saved)))))
                    (pre (not (null (nth 5 pre))))
                    (T T))
        lTr   (cond ((and (assoc 'l-transp row) (numberp (cdr (assoc 'l-transp row)))) (fix (cdr (assoc 'l-transp row))))
                    ((and saved (assoc 'l-transp saved) (numberp (cdr (assoc 'l-transp saved)))) (fix (cdr (assoc 'l-transp saved))))
                    (pre (fix (nth 9 pre)))
                    (T 0))
        lockP (cond ((assoc 'locked row) (not (null (cdr (assoc 'locked row)))))
                    ((and saved (assoc 'locked saved)) (not (null (cdr (assoc 'locked saved)))))
                    (pre (not (null (nth 10 pre))))
                    (T nil))
        desc  (cond ((and (assoc 'desc row) (= (type (cdr (assoc 'desc row))) 'STR) (> (strlen (cdr (assoc 'desc row))) 0)) (cdr (assoc 'desc row)))
                    ((and saved (assoc 'desc saved) (> (strlen (cdr (assoc 'desc saved))) 0)) (cdr (assoc 'desc saved)))
                    (pre (if (= (type (nth 11 pre)) 'STR) (nth 11 pre) ""))
                    (T "")))
  (list (cons 'ltype ltype) (cons 'lwt lwt) (cons 'plot plotP)
        (cons 'l-transp lTr) (cons 'locked lockP) (cons 'desc desc))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: PERSISTING HIDDEN CARD 3 PROVENANCE IN XRECORD (SCA2D_CARD3_PROPS)
;;;   Stores per-layer non-column props (sc-mat, preset, ltype, lwt, plot, locked, desc)
;;;   so Compact Card 3 stays clean while Keep-Name <-> R2L_STUDIO switching is 100% lossless!
;;; ----------------------------------------------------------------------------

(defun scmat:save-card3-props (ownerHandle card3Rows / entries row lay scMat pre lt lw pl lk ds)
  (if (and ownerHandle card3Rows (fboundp 'CadSetup:ScA2dWriteXrec))
    (progn
      (setq entries nil)
      (foreach row card3Rows
        (setq lay   (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
              scMat (if (and (assoc 'sc-mat row) (cdr (assoc 'sc-mat row))) (vl-princ-to-string (cdr (assoc 'sc-mat row))) lay)
              pre   (if (and (assoc 'preset row) (cdr (assoc 'preset row))) (vl-princ-to-string (cdr (assoc 'preset row))) "")
              lt    (if (and (assoc 'ltype row) (cdr (assoc 'ltype row))) (vl-princ-to-string (cdr (assoc 'ltype row))) "CONTINUOUS")
              lw    (if (and (assoc 'lwt row) (numberp (cdr (assoc 'lwt row)))) (itoa (fix (cdr (assoc 'lwt row)))) "25")
              pl    (if (assoc 'plot row) (if (cdr (assoc 'plot row)) "1" "0") "1")
              lk    (if (and (assoc 'locked row) (cdr (assoc 'locked row))) "1" "0")
              ds    (if (and (assoc 'desc row) (= (type (cdr (assoc 'desc row))) 'STR))
                      (vl-string-translate "|" "/" (cdr (assoc 'desc row)))
                      ""))
        (setq entries
          (cons (strcat lay "|" scMat "|" pre "|" lt "|" lw "|" pl "|" lk "|" ds) entries))
      )
      (if entries
        (CadSetup:ScA2dWriteXrec ownerHandle "SCA2D_CARD3_PROPS" (reverse entries))
      )
    )
  )
)

(defun scmat:read-card3-props (ownerHandle / xr ln parts key out)
  (setq out nil)
  (if (and ownerHandle (fboundp 'CadSetup:ScA2dReadXrec)
           (setq xr (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_CARD3_PROPS")))
    (foreach ln xr
      (setq parts (sca2d:str-split ln "|"))
      (if (>= (length parts) 7)
        (progn
          (setq key (strcase (nth 0 parts))
                out (cons (cons key
                            (list (cons 'sc-mat (nth 1 parts))
                                  (cons 'preset (nth 2 parts))
                                  (cons 'ltype  (nth 3 parts))
                                  (cons 'lwt    (atoi (nth 4 parts)))
                                  (cons 'plot   (= (nth 5 parts) "1"))
                                  (cons 'locked (= (nth 6 parts) "1"))
                                  (cons 'desc   (if (>= (length parts) 8) (nth 7 parts) ""))))
                          out))
        )
      )
    )
  )
  (reverse out)
)

;; Attach saved provenance (sc-mat, preset, ltype, lwt, plot, locked, desc) onto parsed Card 3 rows
(defun scmat:enrich-card3-rows (card3Rows savedPropsMap / out row key saved props p)
  (setq out nil)
  (foreach row card3Rows
    (setq key   (strcase (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
          saved (if savedPropsMap (cdr (assoc key savedPropsMap)) nil)
          props (scmat:resolve-row-layer-props row savedPropsMap))
    (if (and saved (assoc 'sc-mat saved) (not (assoc 'sc-mat row)))
      (setq row (append row (list (assoc 'sc-mat saved))))
    )
    (if (and saved (assoc 'preset saved) (not (assoc 'preset row)))
      (setq row (append row (list (assoc 'preset saved))))
    )
    (foreach p props
      (if (not (assoc (car p) row))
        (setq row (append row (list p)))
      )
    )
    (setq out (cons row out))
  )
  (reverse out)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: MULTI-RGB LOOKUP, TOLERANCE CLUSTERING & SC <-> STEP CORRELATION
;;; ----------------------------------------------------------------------------

;; Build fast multi-RGB lookup tables from Card 3 rows:
;;   - exactMap : ((rgbInt . row) ...) for ALL comma-separated RGBs across all non-SKIP rows
;;   - skipSet  : (rgbInt ...) for RGBs explicitly marked ACTION=SKIP
;;   - labList  : ((rgbInt row lab hsv) ...) for CIE Lab perceptual snap when rgbTol > 0
;;   - uniqueRows: deduplicated layers (if two rows share exact same LAYER_NAME, their RGBs merge!)
(defun scmat:build-lookup (card3Rows / byLay order row lay key act cur mergedRgb
                                      uniqueRows exactMap skipSet labList rgbList it rgbInt comps)
  (setq byLay nil order nil)
  (foreach row card3Rows
    (setq lay (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
          key (strcase lay))
    (if (setq cur (assoc key byLay))
      (progn
        ;; Merge RGBs cleanly when two rows share identical target LAYER_NAME
        (setq mergedRgb (sca2d:merge-rgb-strings (cdr (assoc 'rgb (cdr cur))) (cdr (assoc 'rgb row)))
              byLay     (subst (cons key (subst (cons 'rgb mergedRgb) (assoc 'rgb (cdr cur)) (cdr cur))) cur byLay))
      )
      (setq byLay (cons (cons key (subst (cons 'layer lay) (assoc 'layer row) row)) byLay)
            order (cons key order))
    )
  )
  (setq uniqueRows nil exactMap nil skipSet nil labList nil)
  (foreach key (reverse order)
    (setq row        (cdr (assoc key byLay))
          uniqueRows (cons row uniqueRows)
          act        (strcase (vl-princ-to-string (cdr (assoc 'action row))))
          rgbList    (sca2d:parse-rgb-list (vl-princ-to-string (cdr (assoc 'rgb row)))))
    (foreach it rgbList
      (setq rgbInt (nth 3 it))
      (if (= act "SKIP")
        (if (not (member rgbInt skipSet)) (setq skipSet (cons rgbInt skipSet)))
        (if (not (assoc rgbInt exactMap))
          (progn
            (setq exactMap (cons (cons rgbInt row) exactMap)
                  comps    (list (nth 0 it) (nth 1 it) (nth 2 it))
                  labList  (cons (list rgbInt row
                                       (scmat:rgb->lab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                                       (scmat:rgb->hsv (nth 0 comps) (nth 1 comps) (nth 2 comps)))
                                 labList))
          )
        )
      )
    )
  )
  (list (reverse uniqueRows) (reverse exactMap) (reverse skipSet) (reverse labList))
)

;; Lookup an entity's rgbInt against built lookup bundle:
;;   Returns: matched row alist, 'SKIPPED if explicitly skipped, or nil if unmatched
(defun scmat:lookup-row (rgbInt lookupBundle rgbTol / exactMap skipSet labList hit comps lab hsv bestRow bestDist entry d)
  (if (or (null rgbInt) (null lookupBundle))
    nil
    (progn
      (setq exactMap (nth 1 lookupBundle)
            skipSet  (nth 2 lookupBundle)
            labList  (nth 3 lookupBundle))
      (cond
        ((setq hit (assoc rgbInt exactMap)) (cdr hit))
        ((member rgbInt skipSet) 'SKIPPED)
        ((and (numberp rgbTol) (> rgbTol 0) labList)
         (setq comps    (sca2d:rgb-int->comps rgbInt)
               lab      (scmat:rgb->lab (nth 0 comps) (nth 1 comps) (nth 2 comps))
               hsv      (scmat:rgb->hsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
               bestRow  nil
               bestDist (+ (float rgbTol) 1e-6))
         (foreach entry labList
           (setq d (scmat:perceptual-dist lab hsv (nth 2 entry) (nth 3 entry)))
           (if (< d bestDist) (setq bestDist d bestRow (nth 1 entry)))
         )
         bestRow
        )
        (T nil)
      )
    )
  )
)

;; Lossless Tolerance Clustering (Slider 0..60):
;;   Merges close RGB rows within the same material family (CIE Lab <= rgbTol)
;;   into a SINGLE target layer row while PRESERVING EVERY RGB comma-separated!
;;   LOCKED and SKIP rows are never absorbed.
;; Returns: (list mergedRows mergedCount)
(defun scmat:cluster-rows-by-tolerance (rows rgbTol layerNamingMode /
                                        tolF famClusters keptOrder mergedCount nextId
                                        row act lay baseFam famKey rgbList firstIt lab hsv
                                        famHit reps bestIdx bestDist idx rep d updatedReps
                                        newRep usedNamesU outRows item repRow mCnt mergedRgbs
                                        newName newRow)
  (if (or (null rows) (null rgbTol) (not (numberp rgbTol)) (<= rgbTol 0))
    (list rows 0)
    (progn
      (setq tolF        (float rgbTol)
            famClusters nil
            keptOrder   nil
            mergedCount 0
            nextId      0)
      (foreach row rows
        (setq act     (strcase (vl-princ-to-string (cdr (assoc 'action row))))
              rgbList (sca2d:parse-rgb-list (vl-princ-to-string (cdr (assoc 'rgb row)))))
        (if (or (= act "LOCKED") (= act "SKIP") (null rgbList))
          (setq keptOrder (cons (cons 'PASS row) keptOrder))
          (progn
            (setq lay     (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
                  baseFam (if (and (assoc 'preset row) (cdr (assoc 'preset row)) (/= (cdr (assoc 'preset row)) ""))
                            (scmat:base-material-key (cdr (assoc 'preset row)))
                            (scmat:base-material-key lay))
                  famKey  (strcase baseFam)
                  firstIt (car rgbList)
                  lab     (scmat:rgb->lab (nth 0 firstIt) (nth 1 firstIt) (nth 2 firstIt))
                  hsv     (scmat:rgb->hsv (nth 0 firstIt) (nth 1 firstIt) (nth 2 firstIt))
                  famHit  (assoc famKey famClusters)
                  reps    (if famHit (cdr famHit) nil)
                  bestIdx nil
                  bestDist (+ tolF 1e-6)
                  idx     0)
            (foreach rep reps
              (setq d (scmat:perceptual-dist lab hsv (nth 2 rep) (nth 3 rep)))
              (if (< d bestDist) (setq bestDist d bestIdx idx))
              (setq idx (1+ idx))
            )
            (if bestIdx
              (progn
                (setq mergedCount (1+ mergedCount)
                      idx         0
                      updatedReps nil)
                (foreach rep reps
                  (if (= idx bestIdx)
                    (setq mergedRgbs  (sca2d:merge-rgb-strings (cdr (assoc 'rgb (nth 1 rep))) (cdr (assoc 'rgb row)))
                          newRow      (subst (cons 'rgb mergedRgbs) (assoc 'rgb (nth 1 rep)) (nth 1 rep))
                          updatedReps (cons (list (nth 0 rep) newRow (nth 2 rep) (nth 3 rep) (1+ (nth 4 rep)) (nth 5 rep)) updatedReps))
                    (setq updatedReps (cons rep updatedReps))
                  )
                  (setq idx (1+ idx))
                )
                (setq famClusters (subst (cons famKey (reverse updatedReps)) famHit famClusters))
              )
              (progn
                (setq nextId (1+ nextId)
                      newRep (list nextId row lab hsv 0 baseFam))
                (if famHit
                  (setq famClusters (subst (cons famKey (append reps (list newRep))) famHit famClusters))
                  (setq famClusters (cons (cons famKey (list newRep)) famClusters))
                )
                (setq keptOrder (cons (cons 'REP (cons famKey nextId)) keptOrder))
              )
            )
          )
        )
      )

      (setq usedNamesU nil outRows nil)
      (foreach item (reverse keptOrder)
        (if (eq (car item) 'PASS)
          (progn
            (setq row        (cdr item)
                  usedNamesU (cons (strcase (cdr (assoc 'layer row))) usedNamesU)
                  outRows    (cons row outRows))
          )
          (progn
            (setq famKey (car (cdr item))
                  nextId (cdr (cdr item))
                  famHit (assoc famKey famClusters)
                  rep    (if famHit (assoc nextId (cdr famHit)) nil))
            (if rep
              (progn
                (setq repRow (nth 1 rep)
                      lay    (cdr (assoc 'layer repRow)))
                (if (= (strcase (if layerNamingMode layerNamingMode "SC_RAW")) "R2L_STUDIO")
                  (setq newName (scmat:allocate-unique-layer (nth 5 rep) usedNamesU))
                  (setq newName (scmat:allocate-unique-layer lay usedNamesU))
                )
                (setq usedNamesU (cons (strcase newName) usedNamesU)
                      newRow     (subst (cons 'layer newName) (assoc 'layer repRow) repRow)
                      outRows    (cons newRow outRows))
              )
            )
          )
        )
      )
      (list (reverse outRows) mergedCount)
    )
  )
)

;; Correlate SolidCraft JSON material rows with REAL imported STEP 3D block RGBs:
;;   - Ensures any STEP sRGB/linear rounding drift (CIE Lab <= 8) attaches the real STEP RGB
;;     onto the owning SolidCraft material's comma-separated RGB list automatically!
;;   - Appends any extra real STEP RGBs (e.g. default-colored bodies) matched via Hybrid DB!
(defun scmat:correlate-sc-and-step-rows (scRows cadItems layerNamingMode /
                                         out usedNamesU r item cName cRgb cHints
                                         cRgbP cInt exactHit bestIdx bestDist idx row
                                         rInts rI d mergedRgbs matchRes newRow allocNm)
  (setq out        (if scRows scRows nil)
        usedNamesU (mapcar '(lambda (x) (strcase (cdr (assoc 'layer x)))) out))
  (foreach item cadItems
    ;; item = (name rgbStr count [hintsStr])
    (setq cName  (nth 0 item)
          cRgb   (nth 1 item)
          cHints (if (> (length item) 3) (nth 3 item) "")
          cRgbP  (car (sca2d:parse-rgb-list cRgb))
          cInt   (if cRgbP (nth 3 cRgbP) nil))
    (if cInt
      (progn
        ;; Check exact presence across existing rows
        (setq exactHit nil bestIdx nil bestDist 8.5 idx 0)
        (foreach row out
          (setq rInts (scmat:row-rgb-ints row))
          (if (member cInt rInts)
            (setq exactHit T)
            (foreach rI rInts
              (setq d (scmat:rgb-int-dist cInt rI))
              (if (< d bestDist) (setq bestDist d bestIdx idx))
            )
          )
          (setq idx (1+ idx))
        )
        (cond
          (exactHit nil)
          ;; Close STEP rounding drift (Lab <= 8.5) -> attach real STEP RGB onto matching SC row!
          (bestIdx
           (setq row       (nth bestIdx out)
                 mergedRgbs (sca2d:merge-rgb-strings (cdr (assoc 'rgb row)) cRgb)
                 out       (sca2d:list-set-nth out bestIdx
                             (subst (cons 'rgb mergedRgbs) (assoc 'rgb row) row)))
          )
          ;; Unmatched real STEP solid RGB -> auto-match via Hybrid CIE Lab + component hints
          (T
           (setq matchRes (scmat:match-material cRgb
                            (list cName)
                            (if (and cHints (> (strlen cHints) 0)) (list cHints) nil)
                            (list cName) nil nil)
                 newRow   (scmat:make-card3-row cName cRgb layerNamingMode matchRes)
                 allocNm  (scmat:allocate-unique-layer (cdr (assoc 'layer newRow)) usedNamesU)
                 usedNamesU (cons (strcase allocNm) usedNamesU)
                 newRow   (subst (cons 'layer allocNm) (assoc 'layer newRow) newRow)
                 out      (append out (list newRow)))
          )
        )
      )
    )
  )
  out
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6: 8-LEVEL ENTITY COLOR RESOLVER, 3D/2D DUAL SCAN & MANUAL PICK
;;; ----------------------------------------------------------------------------

;; Resolve AutoCAD ACI (1..255) -> exact 24-bit RGB integer via AcCmColor (cached)
(defun scmat:aci->rgb-int (doc aci / hit lay0 tc r g b rgbInt)
  (setq aci (if (numberp aci) (min 255 (max 1 (fix (abs aci)))) nil))
  (cond
    ((null aci) nil)
    ((setq hit (assoc aci *SCA2D-ACI-RGB-CACHE*)) (cdr hit))
    (T
     (setq rgbInt nil)
     (if (and doc (not (vl-catch-all-error-p doc)) (= (type doc) 'VLA-OBJECT))
       (progn
         (setq lay0 (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) "0")))
         (if (sca2d:live-vla-p lay0)
           (progn
             (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list lay0)))
             (if (and tc (not (vl-catch-all-error-p tc)))
               (progn
                 (vl-catch-all-apply 'vla-put-ColorIndex (list tc aci))
                 (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                       g (vl-catch-all-apply 'vla-get-Green (list tc))
                       b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                 (vl-catch-all-apply 'vlax-release-object (list tc))
                 (if (and (numberp r) (numberp g) (numberp b))
                   (setq rgbInt (sca2d:rgb->int r g b))
                 )
               )
             )
           )
         )
       )
     )
     (if (null rgbInt)
       (setq rgbInt
         (cond
           ((= aci 1)   16711680) ((= aci 2)   16776960) ((= aci 3)   65280)
           ((= aci 4)   65535)    ((= aci 5)   255)      ((= aci 6)   16711935)
           ((= aci 7)   16777215) ((= aci 8)   8421504)  ((= aci 9)   12632256)
           ((= aci 250) 3355443)  ((= aci 251) 5987163)  ((= aci 252) 8684676)
           ((= aci 253) 11382189) ((= aci 254) 14079702) ((= aci 255) 16777215)
           (T           11842740)))
     )
     (setq *SCA2D-ACI-RGB-CACHE* (cons (cons aci rgbInt) *SCA2D-ACI-RGB-CACHE*))
     rgbInt
    )
  )
)

(defun scmat:get-layer-color (doc layName layCache / key hit layEnt layEd c420 c62 layObj tc r g b aci rgbInt res)
  (setq key (strcase (if (and layName (= (type layName) 'STR) (> (strlen layName) 0)) layName "0")))
  (if (and layCache (setq hit (assoc key layCache)))
    (list (cdr hit) layCache)
    (progn
      (setq res    nil
            layEnt (tblobjname "LAYER" (if (and layName (= (type layName) 'STR)) layName "0"))
            layEd  (if layEnt (entget layEnt) nil))
      (if layEd
        (cond
          ((setq c420 (assoc 420 layEd))
           (setq res (list 'RGB (logand (cdr c420) 16777215) nil)))
          ((assoc 430 layEd)
           (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
           (if (sca2d:live-vla-p layObj)
             (progn
               (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
               (if (and tc (not (vl-catch-all-error-p tc)))
                 (progn
                   (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                         g (vl-catch-all-apply 'vla-get-Green (list tc))
                         b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                   (vl-catch-all-apply 'vlax-release-object (list tc))
                   (if (and (numberp r) (numberp g) (numberp b))
                     (setq res (list 'RGB (sca2d:rgb->int r g b) nil))
                   )
                 )
               )
             )
           ))
        )
      )
      (if (and (null res) layEd (setq c62 (assoc 62 layEd)))
        (progn
          (setq aci    (abs (cdr c62))
                rgbInt (scmat:aci->rgb-int doc aci))
          (if rgbInt (setq res (list 'ACI rgbInt aci)))
        )
      )
      (if (null res)
        (setq res (list 'ACI (scmat:aci->rgb-int doc 7) 7))
      )
      (list res (cons (cons key res) layCache))
    )
  )
)

;; Full 8-level entity color resolver (100% parity with legacy 13c):
;;   XData ORIG_RGB -> DXF 420 -> ColorBook DXF 430 -> ByBlock parent ->
;;   Explicit ACI -> Layer "0" parent -> Layer color -> ACI 7 fallback (never nil).
;; Returns (list (list kind rgbInt aciOrNil inheritedP) newLayCache)
(defun scmat:resolve-entity-rgb (doc ent parentCol parentLayCol layCache origRgbXdApp /
                                 ed xd appData pair xdRgb c420 c430 c62 curLay aci rgbInt layRes colSpec
                                 obj tc r g b)
  (setq colSpec nil)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent (if origRgbXdApp (list origRgbXdApp) nil))))
    (progn
      (setq xdRgb  (if (and origRgbXdApp (setq xd (assoc -3 ed)) (setq appData (assoc origRgbXdApp (cdr xd)))
                            (setq pair (assoc 1071 (cdr appData))) (numberp (cdr pair)))
                     (logand (cdr pair) 16777215)
                     nil)
            c420   (assoc 420 ed)
            c430   (assoc 430 ed)
            c62    (cdr (assoc 62 ed))
            curLay (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
      (cond
        (xdRgb (setq colSpec (list 'XDATA_RGB xdRgb nil nil)))
        (c420  (setq colSpec (list 'RGB (logand (cdr c420) 16777215) nil nil)))
        (c430
         (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
         (if (sca2d:live-vla-p obj)
           (progn
             (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
             (if (and tc (not (vl-catch-all-error-p tc)))
               (progn
                 (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                       g (vl-catch-all-apply 'vla-get-Green (list tc))
                       b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                 (vl-catch-all-apply 'vlax-release-object (list tc))
                 (if (and (numberp r) (numberp g) (numberp b))
                   (setq colSpec (list 'RGB (sca2d:rgb->int r g b) nil nil))
                 )
               )
             )
           )
         ))
        ((and (numberp c62) (= c62 0))
         (if parentCol
           (setq colSpec (list (nth 0 parentCol) (nth 1 parentCol) (nth 2 parentCol) T))
           (progn
             (setq layRes (scmat:get-layer-color doc curLay layCache) colSpec (nth 0 layRes) layCache (nth 1 layRes))
             (if colSpec (setq colSpec (list (nth 0 colSpec) (nth 1 colSpec) (nth 2 colSpec) T)))
           )
         ))
        ((and (numberp c62) (>= c62 1) (<= c62 255))
         (setq aci (fix c62) rgbInt (scmat:aci->rgb-int doc aci))
         (if rgbInt (setq colSpec (list 'ACI rgbInt aci nil)))
        )
        (T
         (if (and (= (strcase curLay) "0") parentLayCol)
           (setq colSpec (list (nth 0 parentLayCol) (nth 1 parentLayCol) (nth 2 parentLayCol) T))
           (progn
             (setq layRes (scmat:get-layer-color doc curLay layCache) colSpec (nth 0 layRes) layCache (nth 1 layRes))
             (if colSpec (setq colSpec (list (nth 0 colSpec) (nth 1 colSpec) (nth 2 colSpec) nil)))
           )
         ))
      )
      (if (null colSpec)
        (setq colSpec (list 'ACI (scmat:aci->rgb-int doc 7) 7 nil))
      )
    )
  )
  (list colSpec layCache)
)

(defun scmat:is-ignored-layer-p (layName skipViewsP / u)
  (setq u (strcase (vl-string-trim " \t" (if layName layName ""))))
  (or (= u "")
      (wcmatch u "R-ANNO-*,01-HELP-LINE,02-VIEW-PORT,03-GRID-LINE,DEFPOINTS")
      (if skipViewsP
        (wcmatch u "SCA2D-*,_SCA2D_*")
        (wcmatch u "SCA2D-STAGE,SCA2D-ZONE,SCA2D-GRID,SCA2D-VPFRAME,SCA2D-DIM,SCA2D-LEDR,SCA2D-ANNO,SCA2D-CUTLINE,SCA2D-DETAIL,SCA2D-BORDER,SCA2D-TITLE,_SCA2D_*")
      )
  )
)

;; Interactive Manual Pick from Drawing (supports picking inside nested blocks/STEP solids via nentsel!)
;; Returns: (list rgbStr rgbInt entLayer compName entType) or nil
(defun scmat:pick-entity-color-and-layer (doc promptStr / nres ent ed nestList layCache parentCol parentLayCol
                                                          insEnt insEd insLay insColRes insLayRes
                                                          colRes colSpec rgbInt rgbStr entLay compNm entType)
  (setq nres (nentsel (if promptStr promptStr "\n[S2M] Pick any 3D solid, 2D curve, region, or hatch to sample RGB/layer: ")))
  (if (and nres (= (type (car nres)) 'ENAME))
    (progn
      (setq ent      (car nres)
            ed       (entget ent)
            nestList (if (>= (length nres) 4) (nth 3 nres) nil)
            layCache nil
            parentCol nil
            parentLayCol nil
            compNm   "")
      ;; Walk enclosing parent INSERTs outer -> inner to resolve ByBlock & Layer-"0" inheritance accurately!
      (if (listp nestList)
        (foreach insEnt (reverse nestList)
          (if (and (= (type insEnt) 'ENAME) (setq insEd (entget insEnt)))
            (progn
              (setq insLay    (if (cdr (assoc 8 insEd)) (cdr (assoc 8 insEd)) "0")
                    compNm    (if (cdr (assoc 2 insEd)) (cdr (assoc 2 insEd)) compNm)
                    insColRes (scmat:resolve-entity-rgb doc insEnt parentCol parentLayCol layCache *SCA2D-R2L-XD-ORIG-RGB*)
                    parentCol (nth 0 insColRes)
                    layCache  (nth 1 insColRes)
                    insLayRes (scmat:get-layer-color doc insLay layCache)
                    layCache  (nth 1 insLayRes))
              (if (/= (strcase insLay) "0") (setq parentLayCol (nth 0 insLayRes)))
            )
          )
        )
      )
      (setq colRes  (scmat:resolve-entity-rgb doc ent parentCol parentLayCol layCache *SCA2D-R2L-XD-ORIG-RGB*)
            colSpec (nth 0 colRes)
            rgbInt  (if colSpec (nth 1 colSpec) (sca2d:rgb->int 180 180 180))
            rgbStr  (sca2d:rgb-int->str rgbInt)
            entLay  (if (and ed (cdr (assoc 8 ed))) (cdr (assoc 8 ed)) "0")
            entType (if (and ed (cdr (assoc 0 ed))) (cdr (assoc 0 ed)) ""))
      (list rgbStr rgbInt entLay compNm entType)
    )
    nil
  )
)

;; Dual 3D + 2D Auto-Fill Missing RGB Scanner:
;;   Scans 3D source block(s) AND/OR 2D view blocks for any RGB not covered by current Card 3 rows.
;;   Returns (list generatedRows scannedCount)
(defun scmat:scan-missing-rgbs (doc entList existingRows rgbTol layerNamingMode /
                                lookupBundle usedNamesU layCache visited unmappedMap scannedCnt
                                _AddHint _Record _WalkEnt _WalkBlk item en rec rgbInt info
                                cRgbStr matRes newRow allocNm out)
  (setq lookupBundle (scmat:build-lookup existingRows)
        usedNamesU   (mapcar '(lambda (r) (strcase (cdr (assoc 'layer r)))) existingRows)
        layCache     nil
        visited      nil
        unmappedMap  nil
        scannedCnt   0)

  (defun _AddHint (s lst / tr u)
    (if (and s (= (type s) 'STR) (> (strlen (setq tr (vl-string-trim " \t" s))) 0))
      (progn
        (setq u (strcase tr))
        (if (or (= u "0") (= u "DEFPOINTS") (wcmatch u "`*U*,`*D*,`*X*,SCA2D-*,_SCA2D_*")
                (vl-some '(lambda (x) (= (strcase x) u)) lst))
          lst
          (cons tr lst)
        )
      )
      lst
    )
  )

  (defun _Record (rgbInt blkNm layNm / hit prev cnt bL lL)
    (if (and rgbInt (null (scmat:lookup-row rgbInt lookupBundle rgbTol)))
      (if (setq hit (assoc rgbInt unmappedMap))
        (setq prev        (cdr hit)
              cnt         (1+ (nth 0 prev))
              bL          (_AddHint blkNm (nth 1 prev))
              lL          (_AddHint layNm (nth 2 prev))
              unmappedMap (subst (cons rgbInt (list cnt bL lL)) hit unmappedMap))
        (setq unmappedMap (cons (cons rgbInt (list 1 (_AddHint blkNm nil) (_AddHint layNm nil))) unmappedMap))
      )
    )
  )

  (defun _WalkEnt (e curBlk parentCol parentLayCol blkStack /
                   ed tp layNm bNm colRes colSpec insLayRes insLay vObj effNm)
    (if (and e (= (type e) 'ENAME) (setq ed (entget e)))
      (progn
        (setq tp    (cdr (assoc 0 ed))
              layNm (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
        (cond
          ((= tp "INSERT")
           (setq colRes    (scmat:resolve-entity-rgb doc e parentCol parentLayCol layCache *SCA2D-R2L-XD-ORIG-RGB*)
                 colSpec   (nth 0 colRes)
                 layCache  (nth 1 colRes)
                 insLayRes (scmat:get-layer-color doc layNm layCache)
                 insLay    (nth 0 insLayRes)
                 layCache  (nth 1 insLayRes)
                 bNm       (cdr (assoc 2 ed))
                 vObj      (vl-catch-all-apply 'vlax-ename->vla-object (list e))
                 effNm     (if (and (sca2d:live-vla-p vObj) (vlax-property-available-p vObj 'EffectiveName))
                             (vl-catch-all-apply 'vla-get-EffectiveName (list vObj))
                             nil))
           (if (or (null effNm) (vl-catch-all-error-p effNm) (= effNm "")) (setq effNm bNm))
           (if effNm (_WalkBlk effNm colSpec (if (= (strcase layNm) "0") parentLayCol insLay) blkStack))
           (if (and bNm effNm (/= (strcase bNm) (strcase effNm)))
             (_WalkBlk bNm colSpec (if (= (strcase layNm) "0") parentLayCol insLay) blkStack)
           )
          )
          ((and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB" "HATCH" "TEXT" "MTEXT")))
                (not (scmat:is-ignored-layer-p layNm nil)))
           (setq scannedCnt (1+ scannedCnt)
                 colRes     (scmat:resolve-entity-rgb doc e parentCol parentLayCol layCache *SCA2D-R2L-XD-ORIG-RGB*)
                 colSpec    (nth 0 colRes)
                 layCache   (nth 1 colRes))
           (if (and colSpec (nth 1 colSpec))
             (_Record (nth 1 colSpec) curBlk layNm)
           )
          )
        )
      )
    )
  )

  (defun _WalkBlk (bName parentCol parentLayCol blkStack / bU key bEnt subEnt)
    (if (and bName (= (type bName) 'STR) (> (strlen bName) 0))
      (progn
        (setq bU (strcase bName))
        (if (not (member bU blkStack))
          (progn
            (setq key (strcat bU "|" (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-")))
            (if (not (member key visited))
              (progn
                (setq visited (cons key visited)
                      bEnt    (tblobjname "BLOCK" bName))
                (if bEnt
                  (progn
                    (setq subEnt (entnext bEnt))
                    (while subEnt
                      (_WalkEnt subEnt bName parentCol parentLayCol (cons bU blkStack))
                      (setq subEnt (entnext subEnt))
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

  (foreach item entList
    (cond
      ((= (type item) 'ENAME) (_WalkEnt item nil nil nil nil))
      ((sca2d:live-vla-p item)
       (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list item)))
       (if (and en (not (vl-catch-all-error-p en))) (_WalkEnt en nil nil nil nil)))
    )
  )

  (setq out nil)
  (foreach rec (vl-sort unmappedMap '(lambda (a b) (> (nth 0 (cdr a)) (nth 0 (cdr b)))))
    (setq rgbInt  (car rec)
          info    (cdr rec)
          cRgbStr (sca2d:rgb-int->str rgbInt)
          matRes  (scmat:match-material cRgbStr nil nil (nth 1 info) nil (nth 2 info))
          newRow  (scmat:make-card3-row
                    (cond ((nth 2 info) (car (nth 2 info)))
                          ((nth 1 info) (car (nth 1 info)))
                          (T (strcat "RGB_" (vl-string-translate "," "_" cRgbStr))))
                    cRgbStr layerNamingMode matRes)
          allocNm (scmat:allocate-unique-layer (cdr (assoc 'layer newRow)) usedNamesU)
          usedNamesU (cons (strcase allocNm) usedNamesU)
          newRow  (subst (cons 'layer allocNm) (assoc 'layer newRow) newRow)
          out     (cons newRow out))
  )
  (list (reverse out) scannedCnt)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 7: .PAT PRE-VALIDATION (STANDARD + CUSTOM Database\patterns\*.pat)
;;; ----------------------------------------------------------------------------

(defun scmat:pat-file-contains-p (patFile patUpper / resolved fh line trimmed commaPos hdr found)
  (setq found nil)
  (if (and patFile (= (type patFile) 'STR) (setq resolved (findfile patFile)) (setq fh (open resolved "r")))
    (progn
      (while (and (not found) (setq line (read-line fh)))
        (setq trimmed (vl-string-left-trim " \t" line))
        (if (and (> (strlen trimmed) 1) (= (substr trimmed 1 1) "*"))
          (progn
            (setq commaPos (vl-string-search "," trimmed)
                  hdr      (strcase (vl-string-trim " \t\r"
                             (if commaPos (substr trimmed 2 (- commaPos 1)) (substr trimmed 2)))))
            (if (= hdr patUpper) (setq found T))
          )
        )
      )
      (close fh)
    )
  )
  found
)

;; Ensure Database\patterns is on AutoCAD's SupportPath so CustomDefined .pat files
;; (MARBLE2.pat, ENDGRAIN.pat, etc.) resolve reliably in both GUI and headless sessions!
(defun scmat:ensure-patterns-support-path ( / patDir filesObj curPath)
  (if (and (fboundp 'CadSetup:GetDir)
           (setq patDir (strcat (CadSetup:GetDir) "\\Database\\patterns"))
           (vl-file-directory-p patDir))
    (progn
      (setq filesObj (vl-catch-all-apply
                       '(lambda () (vla-get-Files (vla-get-Preferences (vlax-get-acad-object))))))
      (if (and filesObj (not (vl-catch-all-error-p filesObj)))
        (progn
          (setq curPath (vl-catch-all-apply 'vla-get-SupportPath (list filesObj)))
          (if (and (= (type curPath) 'STR)
                   (not (vl-string-search (strcase patDir) (strcase curPath))))
            (vl-catch-all-apply 'vla-put-SupportPath (list filesObj (strcat curPath ";" patDir)))
          )
        )
      )
    )
  )
)

;; Resolve AutoCAD HatchPatternType:
;;   1 = PreDefined (acadiso.pat / acad.pat / SOLID)
;;   2 = CustomDefined (<pat>.pat found in support path or Database\patterns)
;;   nil = Missing (caller cleanly falls back to SOLID with warning)
(defun scmat:resolve-pattern-type (patName / patU hit primary fallback res patDir)
  (setq patU (strcase (vl-string-trim " \t" (if (and patName (= (type patName) 'STR)) patName ""))))
  (cond
    ((or (= patU "") (= patU "SOLID")) 1)
    ((setq hit (assoc patU *SCA2D-PAT-TYPE-CACHE*)) (cdr hit))
    (T
     (setq primary  (if (= (getvar "MEASUREMENT") 1) "acadiso.pat" "acad.pat")
           fallback (if (= (getvar "MEASUREMENT") 1) "acad.pat" "acadiso.pat")
           res      nil)
     (cond
       ((or (scmat:pat-file-contains-p primary patU)
            (scmat:pat-file-contains-p fallback patU))
        (setq res 1))
       ((findfile (strcat patU ".pat"))
        (setq res 2))
       ((and (fboundp 'CadSetup:GetDir)
             (setq patDir (strcat (CadSetup:GetDir) "\\Database\\patterns\\" patU ".pat"))
             (findfile patDir))
        (scmat:ensure-patterns-support-path)
        (setq res (if (findfile (strcat patU ".pat")) 2 nil)))
       (T (setq res nil))
     )
     (setq *SCA2D-PAT-TYPE-CACHE* (cons (cons patU res) *SCA2D-PAT-TYPE-CACHE*))
     res
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 8: CLIPBOARD & NOTEPAD IMPORT / EXPORT (12-COL LEGACY + 8-COL COMPACT)
;;; ----------------------------------------------------------------------------

(defun scmat:get-clipboard-text ( / netRes tmpClip wsh cmd rc fh ln lines out)
  (cond
    ((fboundp 'CadSetup:NetGetClipboardText)
     (setq netRes (vl-catch-all-apply 'CadSetup:NetGetClipboardText nil))
     (if (and (not (vl-catch-all-error-p netRes)) (= (type netRes) 'STR)) netRes nil)
    )
    (T
     (setq tmpClip (vl-filename-mktemp "scmat_clip_" nil ".txt")
           wsh     (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell"))
           out     nil)
     (if (and tmpClip wsh (not (vl-catch-all-error-p wsh)))
       (progn
         (setq cmd (strcat "powershell.exe -NoProfile -NonInteractive -STA -Command "
                           "\"$t = Get-Clipboard -Raw -ErrorAction SilentlyContinue; "
                           "if ($null -ne $t) { [System.IO.File]::WriteAllText('"
                           (vl-string-subst "''" "'" tmpClip) "', $t) }\"")
               rc  (vl-catch-all-apply 'vlax-invoke-method (list wsh 'Run cmd 0 :vlax-true)))
         (vl-catch-all-apply 'vlax-release-object (list wsh))
         (if (and (not (vl-catch-all-error-p rc)) (= rc 0) (findfile tmpClip) (setq fh (open tmpClip "r")))
           (progn
             (setq lines nil)
             (while (setq ln (read-line fh)) (setq lines (cons ln lines)))
             (close fh)
             (setq out (sca2d:str-join "\n" (reverse lines)))
           )
         )
         (if (findfile tmpClip) (vl-catch-all-apply 'vl-file-delete (list tmpClip)))
       )
     )
     out
    )
  )
)

(defun scmat:edit-text-dialog (titleStr initialText / netRes tmpFile fh ln lines wsh rc out)
  (if (fboundp 'CadSetup:NetEditTextDialog)
    (progn
      (setq netRes (vl-catch-all-apply 'CadSetup:NetEditTextDialog (list titleStr (if initialText initialText ""))))
      (if (and (not (vl-catch-all-error-p netRes)) (= (type netRes) 'STR)) netRes nil)
    )
    (progn
      (setq tmpFile (vl-filename-mktemp "scmat_edit_" nil ".txt") out nil)
      (if (and tmpFile (setq fh (open tmpFile "w")))
        (progn
          (foreach ln (sca2d:str-split-lines (if initialText initialText "")) (write-line ln fh))
          (close fh)
          (setq wsh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
          (if (and wsh (not (vl-catch-all-error-p wsh)))
            (progn
              (setq rc (vl-catch-all-apply 'vlax-invoke-method (list wsh 'Run (strcat "notepad.exe \"" tmpFile "\"") 1 :vlax-true)))
              (vl-catch-all-apply 'vlax-release-object (list wsh))
              (if (and (not (vl-catch-all-error-p rc)) (setq fh (open tmpFile "r")))
                (progn
                  (setq lines nil)
                  (while (setq ln (read-line fh)) (setq lines (cons ln lines)))
                  (close fh)
                  (setq out (sca2d:str-join "\n" (reverse lines)))
                )
              )
            )
          )
          (if (findfile tmpFile) (vl-catch-all-apply 'vl-file-delete (list tmpFile)))
        )
      )
      out
    )
  )
)

;; Serialize Card 3 rows to editable tab-spaced text (for Notepad/Clipboard)
(defun scmat:rows-to-text (rows / tab lines r)
  (setq tab   (chr 9)
        lines (list ";; SCA2D Material Mapping Table (Edit and click Apply; supports multiple comma-separated RGBs per layer)"
                    (strcat "LAYER_NAME" tab "ACI" tab "RGB" tab "HATCH" tab "H_SCALE" tab "H_ANGLE" tab "TRANSP" tab "ACTION")))
  (foreach r rows
    (setq lines
      (cons (strcat (vl-princ-to-string (cdr (assoc 'layer r))) tab
                    (itoa (if (numberp (cdr (assoc 'aci r))) (fix (cdr (assoc 'aci r))) 7)) tab
                    (sca2d:format-rgb-list (vl-princ-to-string (cdr (assoc 'rgb r)))) tab
                    (vl-princ-to-string (if (cdr (assoc 'hatch-pat r)) (cdr (assoc 'hatch-pat r)) "NONE")) tab
                    (rtos (if (numberp (cdr (assoc 'h-scale r))) (float (cdr (assoc 'h-scale r))) 1.0) 2 2) tab
                    (rtos (if (numberp (cdr (assoc 'h-angle r))) (float (cdr (assoc 'h-angle r))) 0.0) 2 1) tab
                    (itoa (if (numberp (cdr (assoc 'l-transp r))) (fix (cdr (assoc 'l-transp r))) 0)) tab
                    (strcase (vl-princ-to-string (if (cdr (assoc 'action r)) (cdr (assoc 'action r)) "SYNC"))))
            lines))
  )
  (sca2d:str-join "\n" (reverse lines))
)

;; Universal forgiving parser for Clipboard / Notepad text:
;;   Accepts:
;;     1) Legacy 12-col LISP rows: ("R-MAT-WOOD-SOLID" 30 "88,54,32, 124,74,40" "CONTINUOUS" 25 T "ANSI38" 6.0 0.0 0 nil "Desc")
;;     2) Legacy 12-col TAB rows : Layer<TAB>ACI<TAB>RGB<TAB>Ltype<TAB>Lwt<TAB>Plot<TAB>Hatch<TAB>HScale<TAB>HRot<TAB>Transp<TAB>Lock<TAB>Desc
;;     3) Compact 8-col TAB rows : Layer<TAB>ACI<TAB>RGB(s)<TAB>Hatch<TAB>HScale<TAB>HRot<TAB>Transp<TAB>Action
;;     4) Minimal 3-col TAB rows : Layer<TAB>ACI<TAB>RGB(s)
(defun scmat:parse-text-to-rows (rawText / lines ln tr cand parsed toks rawParts p u0 n
                                           lay aci rgbP rgbStr hPat hSc hAng lTr act lt lw pl lk ds out pre)
  (setq out nil)
  (if (and rawText (= (type rawText) 'STR) (> (strlen rawText) 0))
    (foreach ln (sca2d:str-split-lines rawText)
      (setq tr (vl-string-trim " \t" ln))
      (cond
        ((or (= (strlen tr) 0) (= (substr tr 1 1) ";")) nil)
        ;; LISP row: ("Layer" ACI "R,G,B[, ...]" ...)
        ((or (= (substr tr 1 1) "(") (and (>= (strlen tr) 2) (= (substr tr 1 2) "'(")))
         (setq cand   (if (= (substr tr 1 2) "'(") (substr tr 2) tr)
               parsed (vl-catch-all-apply 'read (list cand)))
         (if (and (not (vl-catch-all-error-p parsed)) (listp parsed) (>= (length parsed) 3)
                  (= (type (nth 0 parsed)) 'STR) (numberp (nth 1 parsed)) (= (type (nth 2 parsed)) 'STR)
                  (setq rgbP (sca2d:parse-rgb-list (nth 2 parsed))))
           (progn
             (setq lay    (sca2d:sanitize-layer-name (nth 0 parsed))
                   aci    (min 255 (max 1 (fix (nth 1 parsed))))
                   rgbStr (sca2d:format-rgb-list rgbP)
                   lt     (if (and (> (length parsed) 3) (= (type (nth 3 parsed)) 'STR)) (nth 3 parsed) "CONTINUOUS")
                   lw     (if (and (> (length parsed) 4) (numberp (nth 4 parsed))) (scmat:snap-lineweight (nth 4 parsed)) 25)
                   pl     (if (> (length parsed) 5) (not (null (nth 5 parsed))) T)
                   hPat   (if (and (> (length parsed) 6) (= (type (nth 6 parsed)) 'STR)) (strcase (nth 6 parsed)) "NONE")
                   hSc    (if (and (> (length parsed) 7) (numberp (nth 7 parsed))) (float (nth 7 parsed)) 1.0)
                   hAng   (if (and (> (length parsed) 8) (numberp (nth 8 parsed))) (float (nth 8 parsed)) 0.0)
                   lTr    (if (and (> (length parsed) 9) (numberp (nth 9 parsed))) (min 90 (max 0 (fix (nth 9 parsed)))) 0)
                   lk     (if (> (length parsed) 10) (not (null (nth 10 parsed))) nil)
                   ds     (if (and (> (length parsed) 11) (= (type (nth 11 parsed)) 'STR)) (nth 11 parsed) "")
                   out    (cons (list (cons 'layer lay) (cons 'aci aci) (cons 'rgb rgbStr)
                                      (cons 'hatch-pat hPat) (cons 'h-scale hSc) (cons 'h-angle hAng)
                                      (cons 'l-transp lTr) (cons 'action "SYNC")
                                      (cons 'sc-mat lay) (cons 'preset lay)
                                      (cons 'ltype lt) (cons 'lwt lw) (cons 'plot pl) (cons 'locked lk) (cons 'desc ds))
                                out))
           )
         )
        )
        ;; TAB-separated row (8-col Compact OR 12-col Legacy OR 3+ col minimal)
        ((vl-string-search (chr 9) tr)
         (setq rawParts (sca2d:str-split tr (chr 9)) toks nil)
         (foreach p rawParts
           (setq p (vl-string-trim " \t\"" p))
           (if (> (strlen p) 0) (setq toks (cons p toks)))
         )
         (setq toks (reverse toks) n (length toks) u0 (if toks (strcase (nth 0 toks)) ""))
         (if (and (>= n 3)
                  (not (member u0 '("LAYER" "LAYER_NAME" "LAYER NAME" "SC_MATERIAL")))
                  (setq aci (scmat:parse-nonneg-int (nth 1 toks)))
                  (>= aci 1) (<= aci 255)
                  (setq rgbP (sca2d:parse-rgb-list (nth 2 toks))))
           (progn
             (setq lay    (sca2d:sanitize-layer-name (nth 0 toks))
                   rgbStr (sca2d:format-rgb-list rgbP)
                   pre    (scmat:find-preset-by-name lay))
             (if (and (>= n 10) (scmat:parse-nonneg-int (nth 4 toks)))
               ;; 12-col Legacy R2L Tab format: Layer ACI RGB Ltype Lwt Plot Hatch HScale HRot Transp Lock Desc
               (setq lt   (nth 3 toks)
                     lw   (scmat:snap-lineweight (atoi (nth 4 toks)))
                     pl   (member (strcase (nth 5 toks)) '("T" "Y" "YES" "TRUE" "1"))
                     hPat (strcase (nth 6 toks))
                     hSc  (max 0.01 (atof (nth 7 toks)))
                     hAng (atof (nth 8 toks))
                     lTr  (min 90 (max 0 (atoi (nth 9 toks))))
                     lk   (and (> n 10) (member (strcase (nth 10 toks)) '("T" "Y" "YES" "TRUE" "1")))
                     ds   (if (> n 11) (nth 11 toks) "")
                     act  "SYNC")
               ;; 8-col Compact format (or 3..7 col shorthand)
               (setq hPat (if (> n 3) (strcase (nth 3 toks)) (if pre (nth 6 pre) "NONE"))
                     hSc  (if (> n 4) (max 0.01 (atof (nth 4 toks))) (if pre (float (nth 7 pre)) 1.0))
                     hAng (if (> n 5) (atof (nth 5 toks)) (if pre (float (nth 8 pre)) 0.0))
                     lTr  (if (> n 6) (min 90 (max 0 (atoi (nth 6 toks)))) (if pre (fix (nth 9 pre)) 0))
                     act  (if (and (> n 7) (member (strcase (nth 7 toks)) '("SYNC" "SKIP" "LOCKED")))
                            (strcase (nth 7 toks))
                            "SYNC")
                     lt   (if pre (nth 3 pre) "CONTINUOUS")
                     lw   (if pre (scmat:snap-lineweight (nth 4 pre)) 25)
                     pl   (if pre (not (null (nth 5 pre))) T)
                     lk   (if pre (not (null (nth 10 pre))) nil)
                     ds   (if pre (nth 11 pre) ""))
             )
             (setq out (cons (list (cons 'layer lay) (cons 'aci aci) (cons 'rgb rgbStr)
                                   (cons 'hatch-pat hPat) (cons 'h-scale hSc) (cons 'h-angle hAng)
                                   (cons 'l-transp lTr) (cons 'action act)
                                   (cons 'sc-mat lay) (cons 'preset (if pre (nth 0 pre) lay))
                                   (cons 'ltype lt) (cons 'lwt lw) (cons 'plot pl) (cons 'locked lk) (cons 'desc ds))
                             out))
           )
         )
        )
      )
    )
  )
  (reverse out)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/03_SCA2D_Material_Engine.lsp] CIE Lab Matcher, Multi-RGB & User Library Engine loaded.")
)
(princ)
