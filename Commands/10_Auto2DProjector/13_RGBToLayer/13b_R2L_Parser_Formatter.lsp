;;; ============================================================================
;;; 13b_R2L_Parser_Formatter.lsp - RGB/MText Parser, Formatter, .PAT & XData
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Requires : 13a_R2L_State_IO.lsp
;;; ============================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 2. RGB, LIVE R2L SETTINGS, LISP ROW & TAB-SPACED MTEXT PARSER
;;; --------------------------------------------------------------------------

;; _R2L:ParseIntStrict - Parses an integer string strictly (optional leading minus), or returns nil
(defun _R2L:ParseIntStrict (s / i len ch ok startIdx)
  (setq s (vl-string-trim " \t" (if s s "")))
  (if (> (setq len (strlen s)) 0)
    (progn
      (setq startIdx (if (and (> len 1) (= (substr s 1 1) "-")) 2 1)
            i        startIdx
            ok       T)
      (while (and ok (<= i len))
        (setq ch (ascii (substr s i 1)))
        (if (or (< ch 48) (> ch 57))
          (setq ok nil)
        )
        (setq i (1+ i))
      )
      (if ok (atoi s) nil)
    )
    nil
  )
)

;; _R2L:ParseNonNegIntStrict - Parses a non-negative integer string strictly, or returns nil
(defun _R2L:ParseNonNegIntStrict (s / v)
  (if (and (setq v (_R2L:ParseIntStrict s)) (>= v 0)) v nil)
)

;; _R2L:ParseRealStrict - Parses a numeric real string strictly (digits, optional sign & one dot), or nil
(defun _R2L:ParseRealStrict (s / i len ch ok dotSeen digitSeen startIdx)
  (setq s (vl-string-trim " \t" (if s s "")))
  (if (> (setq len (strlen s)) 0)
    (progn
      (setq startIdx  (if (and (> len 1) (member (substr s 1 1) '("+" "-"))) 2 1)
            i         startIdx
            ok        T
            dotSeen   nil
            digitSeen nil)
      (while (and ok (<= i len))
        (setq ch (ascii (substr s i 1)))
        (cond
          ((and (>= ch 48) (<= ch 57))
           (setq digitSeen T))
          ((and (= ch 46) (not dotSeen))
           (setq dotSeen T))
          (T (setq ok nil))
        )
        (setq i (1+ i))
      )
      (if (and ok digitSeen) (atof s) nil)
    )
    nil
  )
)

;; _R2L:ParseBoolToken - Parses flexible boolean text tokens with a fallback default
(defun _R2L:ParseBoolToken (tok defaultVal / u)
  (setq u (strcase (vl-string-trim " \t" (if tok tok ""))))
  (cond
    ((member u '("T" "Y" "YES" "TRUE" "1" "ON")) T)
    ((member u '("NIL" "N" "NO" "FALSE" "0" "OFF")) nil)
    (T defaultVal)
  )
)

;; _R2L:ParseBoolStrict - Returns (list T boolVal) if valid boolean token, or nil
(defun _R2L:ParseBoolStrict (tok / u)
  (setq u (strcase (vl-string-trim " \t" (if tok tok ""))))
  (cond
    ((member u '("T" "Y" "YES" "TRUE" "1" "ON"))     (list T T))
    ((member u '("NIL" "N" "NO" "FALSE" "0" "OFF"))  (list T nil))
    (T nil)
  )
)

;; _R2L:ParseRgbString - Parses "R,G,B" (or ";" / "/" / space separated) -> (r g b rgbInt) or nil
(defun _R2L:ParseRgbString (rgbStr / norm pos tok toks vals r g b)
  (if (and rgbStr (= (type rgbStr) 'STR))
    (progn
      (setq norm (vl-string-trim " \t" (vl-string-translate ",;/" "   " rgbStr))
            toks nil)
      (while (> (strlen norm) 0)
        (if (setq pos (vl-string-search " " norm))
          (progn
            (setq tok  (substr norm 1 pos)
                  norm (vl-string-left-trim " \t" (substr norm (+ pos 2))))
            (if (> (strlen tok) 0) (setq toks (cons tok toks)))
          )
          (progn
            (setq toks (cons norm toks)
                  norm "")
          )
        )
      )
      (setq toks (reverse toks))
      (if (= (length toks) 3)
        (progn
          (setq vals (mapcar '_R2L:ParseNonNegIntStrict toks))
          (if (and (vl-every 'numberp vals)
                   (vl-every '(lambda (x) (and (>= x 0) (<= x 255))) vals))
            (progn
              (setq r (nth 0 vals)
                    g (nth 1 vals)
                    b (nth 2 vals))
              (list r g b (+ (* r 65536) (* g 256) b))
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

;; _R2L:RgbIntToString - Converts 24-bit integer to "R,G,B"
(defun _R2L:RgbIntToString (rgbInt / c r g b)
  (setq c (logand rgbInt 16777215)
        r (lsh (logand c 16711680) -16)
        g (lsh (logand c 65280) -8)
        b (logand c 255))
  (strcat (itoa r) "," (itoa g) "," (itoa b))
)

;; _R2L:RgbIntToComponents - Converts 24-bit integer to (list r g b)
(defun _R2L:RgbIntToComponents (rgbInt / c)
  (setq c (logand rgbInt 16777215))
  (list (lsh (logand c 16711680) -16)
        (lsh (logand c 65280) -8)
        (logand c 255))
)

;; _R2L:SnapLineweight - Returns nearest valid AutoCAD lineweight enum integer
(defun _R2L:SnapLineweight (lw / target best bestDiff d)
  (if (numberp lw)
    (progn
      (setq target (fix lw))
      (if (or (= target -3) (member target *R2L-ValidLineweights*))
        target
        (progn
          (setq best (car *R2L-ValidLineweights*)
                bestDiff (abs (- target best)))
          (foreach v (cdr *R2L-ValidLineweights*)
            (setq d (abs (- target v)))
            (if (< d bestDiff)
              (setq best v bestDiff d)
            )
          )
          best
        )
      )
    )
    25
  )
)

;;; --- Extensible Live R2L Settings Normalizers & Helpers -------------------

;; _R2L:ParseHatchScaleMult - Validates positive real multiplier (> 0.0), or returns nil
(defun _R2L:ParseHatchScaleMult (rawVal / v)
  (cond
    ((and (numberp rawVal) (> (float rawVal) 0.0)) (float rawVal))
    ((and (= (type rawVal) 'STR)
          (setq v (_R2L:ParseRealStrict rawVal))
          (> v 0.0))
     (float v))
    (T nil)
  )
)

;; _R2L:ParseHatchTransp - Validates "0".."90", "BYLAYER", or "BYBLOCK", or returns nil
(defun _R2L:ParseHatchTransp (rawVal / u n)
  (cond
    ((and (numberp rawVal) (>= (fix rawVal) 0) (<= (fix rawVal) 90))
     (itoa (fix rawVal)))
    ((= (type rawVal) 'STR)
     (setq u (strcase (vl-string-trim " \t%" rawVal)))
     (cond
       ((= u "BYLAYER") "BYLAYER")
       ((= u "BYBLOCK") "BYBLOCK")
       ((and (setq n (_R2L:ParseNonNegIntStrict u)) (<= n 90)) (itoa n))
       (T nil)
     )
    )
    (T nil)
  )
)

;; _R2L:ParseHatchColorSpec - Validates ACI 1..255, "R,G,B", "BYLAYER", or "BYBLOCK".
;; Returns (list kind val canonicalStr) or nil:
;;   ('BYLAYER nil "BYLAYER") | ('BYBLOCK nil "BYBLOCK") | ('ACI aci "8") | ('RGB rgbInt "R,G,B")
(defun _R2L:ParseHatchColorSpec (rawVal / u n rgbP)
  (cond
    ((and (numberp rawVal) (>= (fix rawVal) 1) (<= (fix rawVal) 255))
     (list 'ACI (fix rawVal) (itoa (fix rawVal))))
    ((= (type rawVal) 'STR)
     (setq u (strcase (vl-string-trim " \t" rawVal)))
     (cond
       ((or (= u "BYLAYER") (= u "256")) (list 'BYLAYER nil "BYLAYER"))
       ((or (= u "BYBLOCK") (= u "0"))   (list 'BYBLOCK nil "BYBLOCK"))
       ((and (setq n (_R2L:ParseNonNegIntStrict u)) (>= n 1) (<= n 255))
        (list 'ACI n (itoa n)))
       ((setq rgbP (_R2L:ParseRgbString u))
        (list 'RGB (nth 3 rgbP)
              (strcat (itoa (nth 0 rgbP)) "," (itoa (nth 1 rgbP)) "," (itoa (nth 2 rgbP)))))
       (T nil)
     )
    )
    (T nil)
  )
)

;; _R2L:ParseEntityProps - Validates "BYBLOCK" or "BYLAYER", or returns nil
(defun _R2L:ParseEntityProps (rawVal / u)
  (if (= (type rawVal) 'STR)
    (progn
      (setq u (strcase (vl-string-trim " \t" rawVal)))
      (if (member u '("BYBLOCK" "BYLAYER")) u nil)
    )
    nil
  )
)

;; _R2L:ParseRgbTolerance - Validates integer tolerance 0..60 (CIE Lab delta-E), or returns nil
(defun _R2L:ParseRgbTolerance (rawVal / n)
  (cond
    ((and (numberp rawVal) (>= (fix rawVal) 0) (<= (fix rawVal) 60))
     (fix rawVal))
    ((and (= (type rawVal) 'STR)
          (setq n (_R2L:ParseNonNegIntStrict rawVal))
          (<= n 60))
     n)
    (T nil)
  )
)

;; _R2L:DefaultSettings - Returns fresh settings alist seeded from session defaults
(defun _R2L:DefaultSettings ()
  (list
    (cons "HATCH_SCALE_MULT"  (if (and (numberp *R2L-HatchScaleMult*) (> *R2L-HatchScaleMult* 0.0)) (float *R2L-HatchScaleMult*) 0.2))
    (cons "HATCH_TRANSP"      (if (_R2L:ParseHatchTransp *R2L-HatchTransp*) (_R2L:ParseHatchTransp *R2L-HatchTransp*) "50"))
    (cons "HATCH_COLOR"       (if (_R2L:ParseHatchColorSpec *R2L-HatchColor*) (nth 2 (_R2L:ParseHatchColorSpec *R2L-HatchColor*)) "8"))
    (cons "CREATE_HATCHES"    (not (null *R2L-CreateHatches*)))
    (cons "AUTO_ALIGN_ANSI31" (not (null *R2L-AutoAlignAnsi31*)))
    (cons "OVERWRITE_LAYERS"  (not (null *R2L-OverwriteLayers*)))
    (cons "ENTITY_PROPS"      (if (_R2L:ParseEntityProps *R2L-EntityProps*) (_R2L:ParseEntityProps *R2L-EntityProps*) "BYBLOCK"))
    (cons "AUTO_FILL_MISSING" (not (null *R2L-AutoFillMissing*)))
    (cons "RGB_TOLERANCE"     (if (_R2L:ParseRgbTolerance *R2L-RgbTolerance*) (_R2L:ParseRgbTolerance *R2L-RgbTolerance*) 0))
  )
)

;; _R2L:SettingGet - Reads setting value from alist with default fallback
(defun _R2L:SettingGet (settings key defVal / pair)
  (if (and settings (setq pair (assoc (strcase key) settings)))
    (cdr pair)
    defVal
  )
)

;; _R2L:SettingSet - Returns updated settings alist with (KEY . val)
(defun _R2L:SettingSet (settings key val / k pair)
  (setq k (strcase key))
  (if (setq pair (assoc k settings))
    (subst (cons k val) pair settings)
    (append settings (list (cons k val)))
  )
)

;; _R2L:MergeSettings - Overlays overridePairs onto baseSettings
(defun _R2L:MergeSettings (baseSettings overridePairs / res pair)
  (setq res baseSettings)
  (foreach pair overridePairs
    (setq res (_R2L:SettingSet res (car pair) (cdr pair)))
  )
  res
)

;; _R2L:SaveSettingsToSession - Persists settings alist into session globals
(defun _R2L:SaveSettingsToSession (settings)
  (setq *R2L-HatchScaleMult*  (_R2L:SettingGet settings "HATCH_SCALE_MULT"  0.2)
        *R2L-HatchTransp*     (_R2L:SettingGet settings "HATCH_TRANSP"      "50")
        *R2L-HatchColor*      (_R2L:SettingGet settings "HATCH_COLOR"       "8")
        *R2L-CreateHatches*   (_R2L:SettingGet settings "CREATE_HATCHES"    T)
        *R2L-AutoAlignAnsi31* (_R2L:SettingGet settings "AUTO_ALIGN_ANSI31" T)
        *R2L-OverwriteLayers* (_R2L:SettingGet settings "OVERWRITE_LAYERS"  nil)
        *R2L-EntityProps*     (_R2L:SettingGet settings "ENTITY_PROPS"      "BYBLOCK")
        *R2L-AutoFillMissing* (_R2L:SettingGet settings "AUTO_FILL_MISSING" nil)
        *R2L-RgbTolerance*    (_R2L:SettingGet settings "RGB_TOLERANCE"     0))
)

;; _R2L:NormalizeSettingPair - Validates (keyStr, rawValStr) against *R2L-SETTINGS-SCHEMA*.
;; Returns:
;;   ('OK . (KEY . normalizedVal))  if known key & valid value
;;   ('INVALID . KEY)               if known key & invalid value
;;   nil                            if not a known R2L setting key
(defun _R2L:NormalizeSettingPair (keyStr rawValStr / k v spec bRes)
  (setq k (strcase (vl-string-trim " \t" (if keyStr keyStr ""))))
  (cond
    ((= k "HATCH_SCALE_MULT")
     (if (setq v (_R2L:ParseHatchScaleMult rawValStr))
       (cons 'OK (cons k v))
       (cons 'INVALID k)))
    ((= k "HATCH_TRANSP")
     (if (setq v (_R2L:ParseHatchTransp rawValStr))
       (cons 'OK (cons k v))
       (cons 'INVALID k)))
    ((= k "HATCH_COLOR")
     (if (setq spec (_R2L:ParseHatchColorSpec rawValStr))
       (cons 'OK (cons k (nth 2 spec)))
       (cons 'INVALID k)))
    ((= k "CREATE_HATCHES")
     (if (setq bRes (_R2L:ParseBoolStrict rawValStr))
       (cons 'OK (cons k (cadr bRes)))
       (cons 'INVALID k)))
    ((= k "AUTO_ALIGN_ANSI31")
     (if (setq bRes (_R2L:ParseBoolStrict rawValStr))
       (cons 'OK (cons k (cadr bRes)))
       (cons 'INVALID k)))
    ((= k "OVERWRITE_LAYERS")
     (if (setq bRes (_R2L:ParseBoolStrict rawValStr))
       (cons 'OK (cons k (cadr bRes)))
       (cons 'INVALID k)))
    ((= k "ENTITY_PROPS")
     (if (setq v (_R2L:ParseEntityProps rawValStr))
       (cons 'OK (cons k v))
       (cons 'INVALID k)))
    ((= k "AUTO_FILL_MISSING")
     (if (setq bRes (_R2L:ParseBoolStrict rawValStr))
       (cons 'OK (cons k (cadr bRes)))
       (cons 'INVALID k)))
    ((= k "RGB_TOLERANCE")
     (if (setq v (_R2L:ParseRgbTolerance rawValStr))
       (cons 'OK (cons k v))
       (cons 'INVALID k)))
    (T nil)
  )
)

;; _R2L:IsUpperKeyTokenP - Returns T if token looks like an UPPER_SNAKE setting key (forward-compat)
(defun _R2L:IsUpperKeyTokenP (s / i len ch ok hasUnder)
  (setq s (vl-string-trim " \t" (if s s "")))
  (if (>= (setq len (strlen s)) 3)
    (progn
      (setq i 1 ok T hasUnder nil)
      (while (and ok (<= i len))
        (setq ch (ascii (substr s i 1)))
        (cond
          ((and (>= ch 65) (<= ch 90)) nil)
          ((and (>= ch 48) (<= ch 57)) nil)
          ((= ch 95) (setq hasUnder T))
          (T (setq ok nil))
        )
        (setq i (1+ i))
      )
      (and ok hasUnder)
    )
    nil
  )
)

;; _R2L:ParseSettingLine - Parses one tab-separated KEY<TAB>VALUE[<TAB>; hint] setting line.
;; Returns:
;;   ('SETTING . (KEY . normVal))  for a valid known setting
;;   ('INVALID)                    for a known setting with an invalid value
;;   ('UNKNOWN_SETTING)            for an unrecognized UPPER_SNAKE setting key (forward-compat skip)
;;   nil                           if line is not a setting row
(defun _R2L:ParseSettingLine (ln / stripped rawParts toks p tr keyTok valTok res)
  (if (and ln (= (type ln) 'STR) (vl-string-search (chr 9) ln))
    (progn
      ;; Strip trailing ; hint comments first
      (setq stripped (_R2L:StripLineComment ln)
            rawParts (_R2L:SplitByTab stripped)
            toks     nil)
      (foreach p rawParts
        (setq tr (vl-string-trim " \t" p))
        (if (> (strlen tr) 0)
          (setq toks (cons tr toks))
        )
      )
      (setq toks (reverse toks))
      (if (>= (length toks) 2)
        (progn
          (setq keyTok (strcase (nth 0 toks))
                valTok (nth 1 toks)
                res    (_R2L:NormalizeSettingPair keyTok valTok))
          (cond
            ((and res (eq (car res) 'OK))      (cons 'SETTING (cdr res)))
            ((and res (eq (car res) 'INVALID)) (list 'INVALID))
            ;; If exactly 2 tokens (after comment strip) and key is UPPER_SNAKE, skip gracefully for future settings
            ((and (= (length toks) 2) (_R2L:IsUpperKeyTokenP keyTok))
             (list 'UNKNOWN_SETTING))
            (T nil)
          )
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:NormalizeLayerRow - Validates a raw LISP row and returns a normalized spec list:
;;   (lName lAci rgbStr rgbInt lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc)
(defun _R2L:NormalizeLayerRow (item / lName lAci rgbStr rgbParsed lType lWt lPlot
                                      lHatch lHScale lHRot lTrans lLocked lDesc)
  (if (and (listp item)
           (>= (length item) 3)
           (= (type (nth 0 item)) 'STR)
           (> (strlen (setq lName (vl-string-trim " \t" (nth 0 item)))) 0)
           (snvalid lName)
           (numberp (nth 1 item))
           (= (type (nth 2 item)) 'STR)
           (setq rgbParsed (_R2L:ParseRgbString (nth 2 item))))
    (progn
      (setq lAci    (min 255 (max 1 (fix (nth 1 item))))
            rgbStr  (strcat (itoa (nth 0 rgbParsed)) ","
                            (itoa (nth 1 rgbParsed)) ","
                            (itoa (nth 2 rgbParsed)))
            lType   (if (and (> (length item) 3) (= (type (nth 3 item)) 'STR)
                             (> (strlen (vl-string-trim " \t" (nth 3 item))) 0))
                      (vl-string-trim " \t" (nth 3 item))
                      "CONTINUOUS")
            lWt     (if (and (> (length item) 4) (numberp (nth 4 item)))
                      (_R2L:SnapLineweight (nth 4 item))
                      25)
            lPlot   (if (> (length item) 5) (not (null (nth 5 item))) T)
            lHatch  (if (and (> (length item) 6) (= (type (nth 6 item)) 'STR)
                             (> (strlen (vl-string-trim " \t" (nth 6 item))) 0))
                      (vl-string-trim " \t" (nth 6 item))
                      "NONE")
            lHScale (if (and (> (length item) 7) (numberp (nth 7 item))) (float (nth 7 item)) 1.0)
            lHRot   (if (and (> (length item) 8) (numberp (nth 8 item))) (float (nth 8 item)) 0.0)
            lTrans  (if (and (> (length item) 9) (numberp (nth 9 item)))
                      (min 90 (max 0 (fix (nth 9 item))))
                      0)
            lLocked (if (> (length item) 10) (not (null (nth 10 item))) nil)
            lDesc   (if (and (> (length item) 11) (= (type (nth 11 item)) 'STR)) (nth 11 item) ""))
      (list lName lAci rgbStr (nth 3 rgbParsed) lType lWt lPlot
            lHatch lHScale lHRot lTrans lLocked lDesc)
    )
    nil
  )
)

;; _R2L:StripLineComment - Removes semicolon comments outside string literals
(defun _R2L:StripLineComment (ln / i len ch inStr esc out done)
  (setq i 1 len (strlen ln) inStr nil esc nil out "" done nil)
  (while (and (<= i len) (not done))
    (setq ch (substr ln i 1))
    (cond
      (esc
       (setq out (strcat out ch) esc nil))
      ((and inStr (= ch "\\"))
       (setq out (strcat out ch) esc T))
      ((= ch "\"")
       (setq inStr (not inStr) out (strcat out ch)))
      ((and (not inStr) (= ch ";"))
       (setq done T))
      (T
       (setq out (strcat out ch)))
    )
    (setq i (1+ i))
  )
  out
)

;; _R2L:StripMTextFormatting - Decodes AutoCAD MText formatting codes into plain text
;; while strictly preserving literal TAB (chr 9) characters and \P -> \n line breaks.
(defun _R2L:StripMTextFormatting (rawTxt / i len ch nxt semiPos out)
  (if (not (and rawTxt (= (type rawTxt) 'STR)))
    ""
    (progn
      (setq i   1
            len (strlen rawTxt)
            out "")
      (while (<= i len)
        (setq ch (substr rawTxt i 1))
        (cond
          ((and (= ch "\\") (< i len))
           (setq nxt (substr rawTxt (1+ i) 1))
           (cond
             ((= nxt "P")
              (setq out (strcat out "\n")
                    i   (+ i 2)))
             ((member nxt '("\\" "{" "}"))
              (setq out (strcat out nxt)
                    i   (+ i 2)))
             ((= nxt "~")
              (setq out (strcat out " ")
                    i   (+ i 2)))
             ((member nxt '("O" "o" "L" "l" "K" "k" "N"))
              (setq i (+ i 2)))
             ((and (<= (+ i 6) len) (= (strcase (substr rawTxt i 7)) "\\U+0009"))
              (setq out (strcat out (chr 9))
                    i   (+ i 7)))
             ((member nxt '("p" "f" "F" "C" "c" "H" "W" "Q" "T" "A"))
              (setq semiPos (vl-string-search ";" rawTxt i))
              (if semiPos
                (setq i (+ semiPos 2))
                (setq i (+ i 2))
              )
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
              (setq out (strcat out nxt)
                    i   (+ i 2)))
           )
          )
          ((or (= ch "{") (= ch "}"))
           (setq i (1+ i)))
          (T
           (setq out (strcat out ch)
                 i   (1+ i)))
        )
      )
      out
    )
  )
)

;; _R2L:EscapeMTextLiteral - Escapes \, {, } in plain strings before writing into MText
(defun _R2L:EscapeMTextLiteral (s / i len ch out)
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

;; _R2L:IsTabHeaderRowP - Returns T if a tab-split token list is a table column header row
(defun _R2L:IsTabHeaderRowP (toks / c0 c1 c2)
  (if (>= (length toks) 3)
    (progn
      (setq c0 (strcase (nth 0 toks))
            c1 (strcase (nth 1 toks))
            c2 (strcase (nth 2 toks)))
      (and (member c0 '("LAYER" "LAYER NAME" "LAYERNAME" "NAME"))
           (member c1 '("ACI" "COLOR" "COL" "INDEX"))
           (member c2 '("RGB" "PLOT RGB" "PLOTRGB" "TRUECOLOR")))
    )
    nil
  )
)

;; _R2L:UnquoteToken - Strips matching outer double quotes from a token if present
(defun _R2L:UnquoteToken (s / len)
  (setq s   (vl-string-trim " \t" (if s s ""))
        len (strlen s))
  (if (and (>= len 2) (= (substr s 1 1) "\"") (= (substr s len 1) "\""))
    (substr s 2 (- len 2))
    s
  )
)

;; _R2L:ParseTabLine - Parses one tab-separated layer row line.
;; Consecutive tabs between columns are safely collapsed so hand-aligned MText always parses.
(defun _R2L:ParseTabLine (ln / rawParts toks p trimmed lName lAci rgbStr
                             lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc
                             n idx extraDesc norm)
  (if (and ln (= (type ln) 'STR) (vl-string-search (chr 9) ln))
    (progn
      (setq rawParts (_R2L:SplitByTab ln)
            toks     nil)
      (foreach p rawParts
        (setq trimmed (_R2L:UnquoteToken p))
        (if (> (strlen trimmed) 0)
          (setq toks (cons trimmed toks))
        )
      )
      (setq toks (reverse toks)
            n    (length toks))
      (cond
        ((= n 0) nil)
        ((_R2L:IsTabHeaderRowP toks) (list 'HEADER))
        ((< n 3) (list 'INVALID))
        (T
         (setq lName   (nth 0 toks)
               lAci    (_R2L:ParseNonNegIntStrict (nth 1 toks))
               rgbStr  (nth 2 toks)
               lType   (if (> n 3) (nth 3 toks) "CONTINUOUS")
               lWt     (if (> n 4)
                         (if (setq lWt (_R2L:ParseIntStrict (nth 4 toks))) lWt 25)
                         25)
               lPlot   (if (> n 5) (_R2L:ParseBoolToken (nth 5 toks) T) T)
               lHatch  (if (> n 6) (nth 6 toks) "NONE")
               lHScale (if (> n 7)
                         (if (setq lHScale (_R2L:ParseRealStrict (nth 7 toks))) lHScale 1.0)
                         1.0)
               lHRot   (if (> n 8)
                         (if (setq lHRot (_R2L:ParseRealStrict (nth 8 toks))) lHRot 0.0)
                         0.0)
               lTrans  (if (> n 9)
                         (if (setq lTrans (_R2L:ParseNonNegIntStrict (nth 9 toks))) lTrans 0)
                         0)
               lLocked (if (> n 10) (_R2L:ParseBoolToken (nth 10 toks) nil) nil))
         (if (> n 11)
           (progn
             (setq extraDesc nil idx 11)
             (while (< idx n)
               (setq extraDesc (cons (nth idx toks) extraDesc)
                     idx       (1+ idx))
             )
             (setq lDesc (_R2L:JoinStrings " " (reverse extraDesc)))
           )
           (setq lDesc "")
         )
         (if (and lAci
                  (setq norm (_R2L:NormalizeLayerRow
                               (list lName lAci rgbStr lType lWt lPlot
                                     lHatch lHScale lHRot lTrans lLocked lDesc))))
           (cons 'ROW norm)
           (list 'INVALID)
         )
        )
      )
    )
    nil
  )
)

;; _R2L:CollectRowsRecursive - Extracts all valid layer rows from an arbitrary nested LISP form
(defun _R2L:CollectRowsRecursive (expr acc / norm)
  (cond
    ((not (listp expr)) acc)
    ((setq norm (_R2L:NormalizeLayerRow expr))
     (cons norm acc))
    (T
     (foreach sub expr
       (setq acc (_R2L:CollectRowsRecursive sub acc))
     )
     acc)
  )
)

;; _R2L:StripRuleTokens - Strips Unicode/ASCII box-rule tokens (\U+2500, U+2500, ─, ━, -, =)
(defun _R2L:StripRuleTokens (s / out pos tok)
  (setq out (if (and s (= (type s) 'STR)) s ""))
  (foreach tok (list "\\U+2500" "\\U+2501" "\\u+2500" "\\u+2501"
                     "U+2500" "U+2501" "u+2500" "u+2501"
                     (strcat (chr 226) (chr 148) (chr 128))
                     (strcat (chr 226) (chr 148) (chr 129)))
    (while (setq pos (vl-string-search tok out))
      (setq out (strcat (substr out 1 pos) " " (substr out (+ pos (strlen tok) 1))))
    )
  )
  (vl-string-trim " \t=-[]" out)
)

;; _R2L:IsSectionRuleLineP - Returns T if a trimmed non-tabbed line starts with a rule/dash prefix
(defun _R2L:IsSectionRuleLineP (trimmed / u)
  (if (and (= (type trimmed) 'STR)
           (not (vl-string-search (chr 9) trimmed)))
    (progn
      (setq u (strcase trimmed))
      (or (= (vl-string-search "\\U+2500" u) 0)
          (= (vl-string-search "U+2500" u) 0)
          (= (vl-string-search (strcat (chr 226) (chr 148) (chr 128)) trimmed) 0)
          (= (vl-string-search "---" trimmed) 0))
    )
    nil
  )
)

;; _R2L:ExtractCategoryHeading - Extracts a clean category heading from a full-line
;; semicolon comment, bracketed heading, or full-width dash section line, skipping generated
;; banners, R2L SETTINGS header, separator rules, table column headers, and LISP forms.
(defun _R2L:ExtractCategoryHeading (ln / body bodyU stripped cleaned rawParts toks p tr)
  (if (and ln (= (type ln) 'STR))
    (progn
      (setq body  (_R2L:StripRuleTokens (vl-string-left-trim "; \t" ln))
            bodyU (strcase body))
      (cond
        ((= (strlen body) 0) nil)
        ;; Skip generated MText table title/hint/settings-section banner lines
        ((or (wcmatch bodyU "AUTO2DPROJECTOR*")
             (wcmatch bodyU "TAB-SPACED EDITABLE TABLE*")
             (wcmatch bodyU "DOUBLE-CLICK TO EDIT*")
             (wcmatch bodyU "*R2L SETTINGS*")
             (wcmatch bodyU "*LAYER MAPPING*"))
         nil)
        ;; Skip commented-out layer rows or LISP expressions: ; (...) or ; '(...)
        ((or (= (substr body 1 1) "(")
             (and (>= (strlen body) 2) (= (substr body 1 2) "'(")))
         nil)
        ;; Skip tab-delimited table header comments (e.g. ; Layer<TAB>ACI<TAB>RGB...)
        ((vl-string-search (chr 9) body)
         (setq rawParts (_R2L:SplitByTab body)
               toks     nil)
         (foreach p rawParts
           (setq tr (vl-string-trim " \t" p))
           (if (> (strlen tr) 0) (setq toks (cons tr toks)))
         )
         (if (_R2L:IsTabHeaderRowP (reverse toks))
           nil
           (progn
             (setq cleaned (vl-string-trim " \t=-" body))
             (if (> (strlen cleaned) 0) cleaned nil)
           )
         )
        )
        ;; Skip decorative separator-only lines (e.g. ;; ====== or ;; ------)
        ((= (strlen (setq stripped (vl-string-trim " \t=-_*~+#:;/\\[]" body))) 0)
         nil)
        (T
         (setq cleaned (vl-string-trim " \t=-[]" body))
         (if (> (strlen cleaned) 0) cleaned nil)
        )
      )
    )
    nil
  )
)

;; _R2L:IsRowLikeLineP - Returns T if a failed '(' line looks like a malformed layer row
(defun _R2L:IsRowLikeLineP (rowCandidate parsed / afterParen headSym)
  (setq afterParen (if (> (strlen rowCandidate) 1)
                     (vl-string-left-trim " \t" (substr rowCandidate 2))
                     ""))
  (cond
    ((and (> (strlen afterParen) 0) (= (substr afterParen 1 1) "\""))
     T)
    ((and (not (vl-catch-all-error-p parsed))
          (listp parsed)
          (>= (length parsed) 3))
     (setq headSym (strcase (vl-princ-to-string (car parsed))))
     (not (member headSym '("SETQ" "DEFUN" "LIST" "QUOTE" "PROGN")))
    )
    (T nil)
  )
)

;; _R2L:ParseLayerTextEx - Fault-tolerant parser returning:
;;   (list rows entries invalidCount parsedSettings)
;; Handles LISP rows, 12-col tab-spaced layer rows, top [ R2L SETTINGS ] key-value lines,
;; semicolon category headings, malformed lines, or wrapped (setq ...) lists.
(defun _R2L:ParseLayerTextEx (rawText / lines trimmed heading rowCandidate parsed norm
                                        setRes tabRes rows entries parsedSettings
                                        invalidCount cleaned buf form)
  (setq rows nil entries nil parsedSettings nil invalidCount 0)
  (if (and rawText (= (type rawText) 'STR) (> (strlen rawText) 0))
    (progn
      (setq lines (_R2L:SplitLines rawText))
      ;; Pass A: line-by-line parsing preserving category headings & top R2L settings
      (foreach ln lines
        (setq trimmed (vl-string-trim " \t" ln))
        (cond
          ((= (strlen trimmed) 0) nil)
          ;; Full-line semicolon comment -> category heading (never passed to `read`)
          ((= (substr trimmed 1 1) ";")
           (if (setq heading (_R2L:ExtractCategoryHeading trimmed))
             (setq entries (cons (cons 'HEADING heading) entries))
           )
          )
          ;; Bracketed or full-width dash section heading (clean HUD style without '; ')
          ((or (and (>= (strlen trimmed) 3)
                    (= (substr trimmed 1 1) "[")
                    (= (substr trimmed (strlen trimmed) 1) "]")
                    (not (vl-string-search (chr 9) trimmed)))
               (_R2L:IsSectionRuleLineP trimmed))
           (if (setq heading (_R2L:ExtractCategoryHeading trimmed))
             (setq entries (cons (cons 'HEADING heading) entries))
           )
          )
          ;; LISP row candidate starting with '(' or "'("
          ((or (= (substr trimmed 1 1) "(")
               (and (>= (strlen trimmed) 2) (= (substr trimmed 1 2) "'(")))
           (setq rowCandidate (if (and (>= (strlen trimmed) 2) (= (substr trimmed 1 2) "'("))
                                (substr trimmed 2)
                                trimmed)
                 parsed       (vl-catch-all-apply 'read (list rowCandidate)))
           (if (and (not (vl-catch-all-error-p parsed))
                    (setq norm (_R2L:NormalizeLayerRow parsed)))
             (setq rows    (cons norm rows)
                   entries (cons (cons 'ROW norm) entries))
             (if (_R2L:IsRowLikeLineP rowCandidate parsed)
               (setq invalidCount (1+ invalidCount))
             )
           )
          )
          ;; Tab-spaced setting row OR tab-spaced layer row
          ((vl-string-search (chr 9) trimmed)
           (setq setRes (_R2L:ParseSettingLine trimmed))
           (cond
             ((and setRes (eq (car setRes) 'SETTING))
              (setq parsedSettings (_R2L:SettingSet parsedSettings (car (cdr setRes)) (cdr (cdr setRes)))))
             ((and setRes (eq (car setRes) 'INVALID))
              (setq invalidCount (1+ invalidCount)))
             ((and setRes (eq (car setRes) 'UNKNOWN_SETTING))
              nil)
             (T
              (setq tabRes (_R2L:ParseTabLine trimmed))
              (cond
                ((and tabRes (eq (car tabRes) 'ROW))
                 (setq rows    (cons (cdr tabRes) rows)
                       entries (cons (cons 'ROW (cdr tabRes)) entries)))
                ((and tabRes (eq (car tabRes) 'INVALID))
                 (setq invalidCount (1+ invalidCount)))
                (T nil)
              )
             )
           )
          )
          (T nil)
        )
      )
      (setq rows    (reverse rows)
            entries (reverse entries))

      ;; Pass B: fallback for multi-line LISP rows or single-line wrapped forms
      (if (null rows)
        (progn
          (setq buf "(")
          (foreach ln lines
            (setq cleaned (vl-string-trim " \t" (_R2L:StripLineComment ln)))
            (if (and (> (strlen cleaned) 0)
                     (not (wcmatch cleaned "'''*,\"\"\"*,```*")))
              (setq buf (strcat buf " " cleaned))
            )
          )
          (setq buf  (strcat buf ")")
                form (vl-catch-all-apply 'read (list buf)))
          (if (and (not (vl-catch-all-error-p form)) (listp form))
            (progn
              (setq rows (reverse (_R2L:CollectRowsRecursive form nil)))
              (if rows
                (progn
                  (setq invalidCount 0)
                  (foreach r rows
                    (setq entries (append entries (list (cons 'ROW r))))
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  (list rows entries invalidCount parsedSettings)
)

;; _R2L:ParseLayerText - Compatibility wrapper returning just the list of normalized layer specs.
(defun _R2L:ParseLayerText (rawText)
  (nth 0 (_R2L:ParseLayerTextEx rawText))
)

;; _R2L:BuildTables - Builds deduplicated layer list + exact RGB lookup table from parsed entries.
(defun _R2L:BuildTables (entries / seenNames uniqueRows lookup dupRgb dupName annotated
                                   item row lKey rgbInt tag)
  (setq seenNames  nil
        uniqueRows nil
        lookup     nil
        dupRgb     0
        dupName    0
        annotated  nil)
  (foreach item entries
    (if (eq (car item) 'HEADING)
      (setq annotated (cons (list 'HEADING (cdr item)) annotated))
      (progn
        (setq row    (if (eq (car item) 'ROW) (cdr item) item)
              lKey   (strcase (nth 0 row))
              rgbInt (nth 3 row)
              tag    nil)
        (cond
          ((member lKey seenNames)
           (setq dupName (1+ dupName)
                 tag     'DUP_NAME)
          )
          (T
           (setq seenNames  (cons lKey seenNames)
                 uniqueRows (cons row uniqueRows))
           (if (assoc rgbInt lookup)
             (setq dupRgb (1+ dupRgb)
                   tag    'DUP_RGB)
             (setq lookup (cons (cons rgbInt row) lookup))
           )
          )
        )
        (setq annotated (cons (list 'ROW row tag) annotated))
      )
    )
  )
  (list (reverse uniqueRows) (reverse lookup) dupRgb dupName (reverse annotated))
)

;;; --------------------------------------------------------------------------
;;; 2b. BEAUTIFIED MULTI-COLOR MTEXT FORMATTER & CARD BACKDROP
;;; --------------------------------------------------------------------------

;; _R2L:FormatNumCompact - Clean decimal formatting without trailing noise
(defun _R2L:FormatNumCompact (val dec)
  (rtos (float val) 2 dec)
)

;; _R2L:RepeatChar - Repeats single character ch n times
(defun _R2L:RepeatChar (ch n / out)
  (setq out "" n (max 0 (fix n)))
  (while (> n 0)
    (setq out (strcat out ch)
          n   (1- n))
  )
  out
)

;; _R2L:RgbToMTextCode - Converts R,G,B (0..255) to AutoCAD MText TrueColor code \c<BGR>;
;; NOTE: AutoCAD MText inline \c uses BGR (R + G*256 + B*65536), NOT DXF 420 RGB order!
(defun _R2L:RgbToMTextCode (r g b)
  (strcat "\\c" (itoa (+ (min 255 (max 0 (fix r)))
                         (* (min 255 (max 0 (fix g))) 256)
                         (* (min 255 (max 0 (fix b))) 65536))) ";")
)

;; _R2L:ReadableRgbMTextCode - Converts 24-bit DXF RGB int to a legible \c<BGR>; on dark canvas
(defun _R2L:ReadableRgbMTextCode (rgbInt / comps r g b lum)
  (setq comps (_R2L:RgbIntToComponents rgbInt)
        r     (nth 0 comps)
        g     (nth 1 comps)
        b     (nth 2 comps)
        lum   (+ (* 0.299 r) (* 0.587 g) (* 0.114 b)))
  (if (< lum 65.0)
    (setq r (min 255 (+ r 90))
          g (min 255 (+ g 90))
          b (min 255 (+ b 90)))
  )
  (_R2L:RgbToMTextCode r g b)
)

;; _R2L:ReadableAciMTextCode - Converts ACI (1..255) to legible \C<aci>; on dark canvas
(defun _R2L:ReadableAciMTextCode (aci)
  (cond
    ((= aci 250) "\\C252;")
    ((= aci 251) "\\C253;")
    (T (strcat "\\C" (itoa (min 255 (max 1 (fix aci)))) ";"))
  )
)

;; _R2L:HatchColorPreviewCode - Returns MText color code matching a parsed HATCH_COLOR spec
(defun _R2L:HatchColorPreviewCode (rawColorStr / spec kind)
  (setq spec (_R2L:ParseHatchColorSpec rawColorStr))
  (if (null spec)
    (_R2L:RgbToMTextCode 255 120 120)
    (progn
      (setq kind (nth 0 spec))
      (cond
        ((eq kind 'ACI)     (_R2L:ReadableAciMTextCode (nth 1 spec)))
        ((eq kind 'RGB)     (_R2L:ReadableRgbMTextCode (nth 1 spec)))
        ((eq kind 'BYLAYER) (_R2L:RgbToMTextCode 90 230 255))
        ((eq kind 'BYBLOCK) (_R2L:RgbToMTextCode 255 200 100))
        (T                  (_R2L:RgbToMTextCode 220 230 245))
      )
    )
  )
)

;; _R2L:ApplyMTextBackgroundMask - Adds a sleek dark slate HUD card backdrop behind the MText
(defun _R2L:ApplyMTextBackgroundMask (mtObj / en ed cleaned)
  (if (and mtObj (not (vl-catch-all-error-p mtObj)))
    (progn
      (vl-catch-all-apply 'vla-put-BackgroundFill (list mtObj :vlax-true))
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list mtObj)))
      (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
        (progn
          (setq cleaned (vl-remove-if '(lambda (p) (member (car p) '(90 63 421 431 45 441))) ed))
          ;; 90=1 (explicit fill), 63=250 (ACI fallback), 421=RGB(24,28,36), 45=1.55 (comfortable border padding)
          (setq cleaned (append cleaned (list '(90 . 1) '(63 . 250) '(421 . 1580068) '(45 . 1.55) '(441 . 0))))
          (vl-catch-all-apply 'entmod (list cleaned))
          (vl-catch-all-apply 'entupd (list en))
        )
      )
    )
  )
)

;; _R2L:FormatMTextTable - Formats [ R2L SETTINGS ] + ordered layer entries into a rich
;; multi-colored, Consolas monospace, tab-spaced AutoCAD MText card with independent
;; calibrated \pxt...; tab rulers for the top settings block and the 12-column layer table.
;; _R2L:ActiveStyleWidthFactor - Returns active TEXTSTYLE width factor (DXF 41), defaulting to 1.0
(defun _R2L:ActiveStyleWidthFactor ( / stRec wf)
  (setq stRec (tblsearch "STYLE" (getvar "TEXTSTYLE"))
        wf    (if stRec (cdr (assoc 41 stRec)) nil))
  (if (and (numberp wf) (> wf 0.05) (< wf 10.0)) (float wf) 1.0)
)

;; _R2L:BuildTabRuler - Computes AutoCAD MText \pxt...; tab ruler in multiples of txtH.
;; Measured on AutoCAD 2027: bold Consolas advance is 0.858 * txtH (0.88 safety margin)
;; and \pxt values are multiples of txtH (active only when MText Width > 0).
;; Args:
;;   colWidths : list of max character lengths (integers) for each column before a tab
;;   gutters   : list of character gutters (reals) matching colWidths (or single number)
;; Returns: (list stopStr totalChars totalStopUnits)
(defun _R2L:BuildTabRuler (colWidths gutters / charUnits curPos totalChars stops i len g)
  (setq charUnits  (* 0.88 (_R2L:ActiveStyleWidthFactor))
        curPos     0.0
        totalChars 0
        stops      nil
        i          0)
  (foreach len colWidths
    (setq g (cond
              ((listp gutters)
               (if (< i (length gutters)) (float (nth i gutters)) 6.0))
              ((numberp gutters) (float gutters))
              (T 6.0)))
    (setq curPos     (+ curPos (* (+ (float len) g) charUnits))
          totalChars (+ totalChars (+ (fix len) (fix g)))
          stops      (cons (rtos curPos 2 2) stops)
          i          (1+ i))
  )
  (list (strcat "\\pxt" (_R2L:JoinStrings "," (reverse stops)) ";")
        totalChars
        curPos)
)

;; _R2L:FitMTextTabBoxWidth - Sets an exact, tight non-zero MText box width from the
;; formatter's measured character span (*R2L-LastTabBoxChars*) so AutoCAD always honors
;; \pxt tab stops (Width=0.0 disables \pxt!), never word-wraps rows, and hugs the bg mask.
(defun _R2L:FitMTextTabBoxWidth (mtObj txtH / safeH chars finalW)
  (if (and mtObj (not (vl-catch-all-error-p mtObj)))
    (progn
      (setq safeH  (max 0.1 (if (and (numberp txtH) (> txtH 0.0)) (float txtH) 10.0))
            chars  (if (and (boundp '*R2L-LastTabBoxChars*)
                            (numberp *R2L-LastTabBoxChars*)
                            (> *R2L-LastTabBoxChars* 20))
                     (float *R2L-LastTabBoxChars*)
                     160.0)
            finalW (* (+ chars 1.0) 0.86 (_R2L:ActiveStyleWidthFactor) safeH))
      (vl-catch-all-apply 'vla-put-Width (list mtObj finalW))
    )
  )
)

;; _R2L:FormatSectionRule - Formats a full-width nested section heading:
;;   ─── TITLE ───────────────────────────────────────────────────────
(defun _R2L:FormatSectionRule (title ruleChars fontReg fontBold colSubRule colCat / rightCount)
  (setq rightCount (max 3 (- (fix ruleChars) (+ 5 (strlen title)))))
  (strcat "{" fontReg colSubRule (_R2L:RepeatChar "\\U+2500" 3) " }"
          "{" fontBold colCat (_R2L:EscapeMTextLiteral title) "}"
          "{" fontReg colSubRule " " (_R2L:RepeatChar "\\U+2500" rightCount) "}")
)

(defun _R2L:FormatMTextTable (entries txtH rawNameOrNil r2lSettings /
                              tab hdrCols maxLens item row cols i cLen rowCount maxDescLen
                              tblGutters setGutters tblRuler setRuler stopStrTable stopStrSet
                              setMaxKey setMaxVal setMaxHint setRuleChars
                              ruleChars heavyRule thinRule topTableHeading bodyEntries
                              fontReg fontBold colTitle colHint colRule colHdr colSubRule colCat
                              colKey colValNum colValTr colValEp
                              colLtCont colLtSpec colLwHi colLwMid colLwLo
                              colPlotY colPlotN colHatchOn colHatchOff colHatchSol
                              colNumOn colNumOff colTrOn colLockOn colDesc
                              settings effMult effTr effCol effConv effAlign effOver effEp effAutoFill effRgbTol
                              titleStr lines prevKind hTxt sSpec sKey sHint sValStr sValCode
                              aciCode rgbCode ltU ltCode lwVal lwCode plotCode
                              hatchU hatchCode numCode trCode lockCode styledCols rowStr
                              _RowCells _StyleCell)
  (setq tab        (chr 9)
        settings   (_R2L:MergeSettings (_R2L:DefaultSettings) r2lSettings)
        effMult    (_R2L:SettingGet settings "HATCH_SCALE_MULT"  0.2)
        effTr      (_R2L:SettingGet settings "HATCH_TRANSP"      "50")
        effCol     (_R2L:SettingGet settings "HATCH_COLOR"       "8")
        effConv    (_R2L:SettingGet settings "CREATE_HATCHES"    T)
        effAlign   (_R2L:SettingGet settings "AUTO_ALIGN_ANSI31" T)
        effOver    (_R2L:SettingGet settings "OVERWRITE_LAYERS"  nil)
        effEp      (_R2L:SettingGet settings "ENTITY_PROPS"      "BYBLOCK")
        effAutoFill (_R2L:SettingGet settings "AUTO_FILL_MISSING" nil)
        effRgbTol  (_R2L:SettingGet settings "RGB_TOLERANCE"     0)
        hdrCols    '("Layer" "ACI" "RGB" "Ltype" "Lwt" "Plot" "Hatch" "HScale" "HRot" "Transp" "Lock" "Description")
        maxLens    (list 14 4 11 10 4 5 8 6 5 6 5)
        rowCount   0
        maxDescLen 24
        fontReg    "\\fConsolas|b0|i0|c0|p49;"
        fontBold   "\\fConsolas|b1|i0|c0|p49;"
        ;; Multi-color dark-canvas palette (MText \c uses BGR!)
        colTitle    (_R2L:RgbToMTextCode 70 230 255)   ;; Bright electric cyan
        colHint     (_R2L:RgbToMTextCode 155 170 190)  ;; Soft cool silver
        colRule     (_R2L:RgbToMTextCode 60 125 160)   ;; Steel cyan rule
        colHdr      (_R2L:RgbToMTextCode 255 210 80)   ;; Warm gold headers
        colSubRule  (_R2L:RgbToMTextCode 75 95 120)    ;; Slate blue sub-rule
        colCat      (_R2L:RgbToMTextCode 95 235 195)   ;; Soft mint-teal section heading
        colKey      (_R2L:RgbToMTextCode 140 210 255)  ;; Crisp sky-blue setting key
        colValNum   (_R2L:RgbToMTextCode 255 220 110)  ;; Bright gold multiplier value
        colValTr    (_R2L:RgbToMTextCode 85 235 235)   ;; Bright aqua transparency value
        colValEp    (_R2L:RgbToMTextCode 215 165 255)  ;; Orchid entity props value
        colLtCont   (_R2L:RgbToMTextCode 145 200 255)  ;; Soft sky blue (CONTINUOUS)
        colLtSpec   (_R2L:RgbToMTextCode 255 190 90)   ;; Warm amber (HIDDEN / CENTER / etc.)
        colLwHi     (_R2L:RgbToMTextCode 255 150 120)  ;; Warm coral (heavy >= 30)
        colLwMid    (_R2L:RgbToMTextCode 210 220 235)  ;; Crisp silver (medium 18..29)
        colLwLo     (_R2L:RgbToMTextCode 150 165 185)  ;; Muted mist (thin < 18)
        colPlotY    (_R2L:RgbToMTextCode 90 230 140)   ;; Emerald green (T)
        colPlotN    (_R2L:RgbToMTextCode 255 105 110)  ;; Soft crimson (nil)
        colHatchOn  (_R2L:RgbToMTextCode 215 165 255)  ;; Vibrant orchid (patterned hatch)
        colHatchSol (_R2L:RgbToMTextCode 240 200 120)  ;; Soft gold (SOLID hatch)
        colHatchOff (_R2L:RgbToMTextCode 115 128 148)  ;; Muted slate (NONE)
        colNumOn    (_R2L:RgbToMTextCode 175 205 240)  ;; Periwinkle (active hatch numbers)
        colNumOff   (_R2L:RgbToMTextCode 115 128 148)  ;; Muted slate (inactive hatch numbers)
        colTrOn     (_R2L:RgbToMTextCode 85 235 235)   ;; Bright aqua (Transp > 0)
        colLockOn   (_R2L:RgbToMTextCode 255 120 95)   ;; Coral-red (Locked = T)
        colDesc     (_R2L:RgbToMTextCode 190 198 212)) ;; Readable light silver

  (defun _RowCells (r)
    (list (nth 0 r)
          (itoa (nth 1 r))
          (nth 2 r)
          (nth 4 r)
          (itoa (nth 5 r))
          (if (nth 6 r) "T" "nil")
          (nth 7 r)
          (_R2L:FormatNumCompact (nth 8 r) 2)
          (_R2L:FormatNumCompact (nth 9 r) 1)
          (itoa (nth 10 r))
          (if (nth 11 r) "T" "nil")
          (nth 12 r))
  )

  (defun _StyleCell (boldP colorCode txt)
    (strcat "{" (if boldP fontBold fontReg) colorCode (_R2L:EscapeMTextLiteral txt) "}")
  )

  ;; Measure max column widths across both headers and all data rows
  (setq i 0)
  (while (< i 11)
    (setq cLen (strlen (nth i hdrCols)))
    (if (> cLen (nth i maxLens))
      (setq maxLens
        (mapcar '(lambda (idx val) (if (= idx i) cLen val))
                '(0 1 2 3 4 5 6 7 8 9 10)
                maxLens))
    )
    (setq i (1+ i))
  )
  (foreach item entries
    (if (eq (car item) 'ROW)
      (progn
        (setq rowCount (1+ rowCount)
              cols     (_RowCells (cdr item))
              i        0)
        (while (< i 11)
          (setq cLen (strlen (nth i cols)))
          (if (> cLen (nth i maxLens))
            (setq maxLens
              (mapcar '(lambda (idx val) (if (= idx i) cLen val))
                      '(0 1 2 3 4 5 6 7 8 9 10)
                      maxLens))
          )
          (setq i (1+ i))
        )
        (setq cLen (strlen (nth 11 cols)))
        (if (> cLen maxDescLen) (setq maxDescLen cLen))
      )
    )
  )

  ;; Measure max [ R2L SETTINGS ] key, value & hint widths dynamically
  (setq setMaxKey  18
        setMaxVal  10
        setMaxHint 32)
  (foreach sSpec *R2L-SETTINGS-SCHEMA*
    (setq sKey  (nth 0 sSpec)
          sHint (if (nth 2 sSpec) (nth 2 sSpec) ""))
    (cond
      ((= sKey "HATCH_SCALE_MULT")  (setq sValStr (_R2L:FormatNumCompact effMult 2)))
      ((= sKey "HATCH_TRANSP")      (setq sValStr (vl-princ-to-string effTr)))
      ((= sKey "HATCH_COLOR")       (setq sValStr (vl-princ-to-string effCol)))
      ((= sKey "CREATE_HATCHES")    (setq sValStr (if effConv "T" "nil")))
      ((= sKey "AUTO_ALIGN_ANSI31") (setq sValStr (if effAlign "T" "nil")))
      ((= sKey "OVERWRITE_LAYERS")  (setq sValStr (if effOver "T" "nil")))
      ((= sKey "ENTITY_PROPS")      (setq sValStr (vl-princ-to-string effEp)))
      ((= sKey "AUTO_FILL_MISSING") (setq sValStr (if effAutoFill "T" "nil")))
      ((= sKey "RGB_TOLERANCE")     (setq sValStr (itoa (if (numberp effRgbTol) (fix effRgbTol) 0))))
      (T                            (setq sValStr ""))
    )
    (if (> (strlen sKey) setMaxKey)    (setq setMaxKey (strlen sKey)))
    (if (> (strlen sValStr) setMaxVal) (setq setMaxVal (strlen sValStr)))
    (if (> (strlen sHint) setMaxHint)  (setq setMaxHint (strlen sHint)))
  )

  ;; Smart dynamic tab rulers (in \pxt txtH-multiples):
  ;;   12-col table: +6 chars on Layer, +5 on Ltype/Hatch, +3 on short fixed columns
  ;;   Settings block: +6 chars headroom on Key & Value
  (setq tblGutters   '(6.0 3.0 3.0 5.0 3.0 3.0 5.0 3.0 3.0 3.0 3.0)
        setGutters   '(6.0 6.0)
        tblRuler     (_R2L:BuildTabRuler maxLens tblGutters)
        setRuler     (_R2L:BuildTabRuler (list setMaxKey setMaxVal) setGutters)
        stopStrTable (nth 0 tblRuler)
        stopStrSet   (nth 0 setRuler)
        titleStr     (strcat "AUTO2DPROJECTOR  |  RGB-TO-LAYER TABLE"
                             (if (and rawNameOrNil (= (type rawNameOrNil) 'STR) (> (strlen rawNameOrNil) 0))
                               (strcat "  [ " rawNameOrNil " ]")
                               "")
                             "  (" (itoa rowCount) " Layers)")
        setRuleChars (fix (+ (nth 1 setRuler) setMaxHint 1))
        ruleChars    (max (fix (+ (* 1.25 (strlen titleStr)) 1))
                          setRuleChars
                          (fix (+ (nth 1 tblRuler) maxDescLen 1)))
        *R2L-LastTabBoxChars* ruleChars
        heavyRule    (_R2L:RepeatChar "\\U+2501" ruleChars)
        thinRule     (_R2L:RepeatChar "\\U+2500" ruleChars))

  ;; 1. Centered Header Block + Left-Aligned Top [ R2L SETTINGS ] Section
  (setq lines
    (list
      (strcat "\\pxqc;" fontReg "{" fontBold "\\H1.25x;" colTitle (_R2L:EscapeMTextLiteral titleStr) "}")
      (strcat "{" fontReg "\\H0.85x;" colHint "Tab-spaced editable table  |  Edit settings or layers  ->  Run A2B to sync}")
      (strcat "\\pxql;" fontReg "{" fontReg colRule heavyRule "}")
      (strcat stopStrSet (_R2L:FormatSectionRule "R2L SETTINGS" ruleChars fontReg fontBold colSubRule colCat))
    )
  )
  (setq lines (reverse lines))

  (foreach sSpec *R2L-SETTINGS-SCHEMA*
    (setq sKey  (nth 0 sSpec)
          sHint (nth 2 sSpec))
    (cond
      ((= sKey "HATCH_SCALE_MULT")
       (setq sValStr  (_R2L:FormatNumCompact effMult 2)
             sValCode colValNum))
      ((= sKey "HATCH_TRANSP")
       (setq sValStr  effTr
             sValCode colValTr))
      ((= sKey "HATCH_COLOR")
       (setq sValStr  effCol
             sValCode (_R2L:HatchColorPreviewCode effCol)))
      ((= sKey "CREATE_HATCHES")
       (setq sValStr  (if effConv "T" "nil")
             sValCode (if effConv colPlotY colPlotN)))
      ((= sKey "AUTO_ALIGN_ANSI31")
       (setq sValStr  (if effAlign "T" "nil")
             sValCode (if effAlign colPlotY colPlotN)))
      ((= sKey "OVERWRITE_LAYERS")
       (setq sValStr  (if effOver "T" "nil")
             sValCode (if effOver colPlotY colPlotN)))
      ((= sKey "ENTITY_PROPS")
       (setq sValStr  effEp
             sValCode (if (= effEp "BYBLOCK") colValEp colLtSpec)))
      ((= sKey "AUTO_FILL_MISSING")
       (setq sValStr  (if effAutoFill "T" "nil")
             sValCode (if effAutoFill colPlotY colPlotN)))
      ((= sKey "RGB_TOLERANCE")
       (setq sValStr  (itoa (if (numberp effRgbTol) (fix effRgbTol) 0))
             sValCode (if (and (numberp effRgbTol) (> effRgbTol 0)) colValNum colNumOff)))
      (T
       (setq sValStr  ""
             sValCode colDesc))
    )
    (setq lines
      (cons (strcat (_StyleCell T colKey sKey) tab
                    (_StyleCell T sValCode sValStr) tab
                    (_StyleCell nil colHint sHint))
            lines))
  )

  ;; 2. Promote first category heading above the 12-column table header for a clean nested look
  (if (and entries (eq (car (car entries)) 'HEADING))
    (setq topTableHeading (cdr (car entries))
          bodyEntries     (cdr entries))
    (setq topTableHeading "LAYER MAPPING"
          bodyEntries     entries)
  )
  (setq lines (cons (_R2L:FormatSectionRule topTableHeading ruleChars fontReg fontBold colSubRule colCat) lines)
        lines (cons (strcat stopStrTable (_R2L:JoinStrings tab (mapcar '(lambda (h) (_StyleCell T colHdr h)) hdrCols))) lines)
        lines (cons (strcat "{" fontReg colSubRule thinRule "}") lines)
        prevKind 'HEADER)

  ;; 3. Emit any subsequent category headings & multi-colored 12-column tab-separated data rows
  (foreach item bodyEntries
    (if (eq (car item) 'HEADING)
      (progn
        (setq hTxt (cdr item))
        (setq lines    (cons (_R2L:FormatSectionRule hTxt ruleChars fontReg fontBold colSubRule colCat) lines)
              prevKind 'HEADING)
      )
      (progn
        (setq row       (cdr item)
              cols      (_RowCells row)
              aciCode   (_R2L:ReadableAciMTextCode (nth 1 row))
              rgbCode   (_R2L:ReadableRgbMTextCode (nth 3 row))
              ltU       (strcase (nth 4 row))
              ltCode    (if (= ltU "CONTINUOUS") colLtCont colLtSpec)
              lwVal     (nth 5 row)
              lwCode    (cond ((>= lwVal 30) colLwHi) ((>= lwVal 18) colLwMid) (T colLwLo))
              plotCode  (if (nth 6 row) colPlotY colPlotN)
              hatchU    (strcase (nth 7 row))
              hatchCode (cond
                          ((or (= hatchU "") (= hatchU "NONE")) colHatchOff)
                          ((= hatchU "SOLID") colHatchSol)
                          (T colHatchOn))
              numCode   (if (or (= hatchU "") (= hatchU "NONE") (= hatchU "SOLID")) colNumOff colNumOn)
              trCode    (if (> (nth 10 row) 0) colTrOn colNumOff)
              lockCode  (if (nth 11 row) colLockOn colNumOff)
              styledCols
                (list
                  (_StyleCell T   aciCode   (nth 0 cols))
                  (_StyleCell nil aciCode   (nth 1 cols))
                  (_StyleCell T   rgbCode   (nth 2 cols))
                  (_StyleCell nil ltCode    (nth 3 cols))
                  (_StyleCell nil lwCode    (nth 4 cols))
                  (_StyleCell T   plotCode  (nth 5 cols))
                  (_StyleCell (not (= hatchCode colHatchOff)) hatchCode (nth 6 cols))
                  (_StyleCell nil numCode   (nth 7 cols))
                  (_StyleCell nil numCode   (nth 8 cols))
                  (_StyleCell (> (nth 10 row) 0) trCode (nth 9 cols))
                  (_StyleCell (not (null (nth 11 row))) lockCode (nth 10 cols))
                  (_StyleCell nil aciCode   (nth 11 cols))
                )
              rowStr    (_R2L:JoinStrings tab styledCols)
              lines     (cons rowStr lines)
              prevKind  'ROW)
      )
    )
  )

  ;; Bottom closing frame divider
  (setq lines (cons (strcat "{" fontReg colRule heavyRule "}") lines))

  (_R2L:JoinStrings "\\P" (reverse lines))
)

;;; --------------------------------------------------------------------------
;;; 2c. .PAT PRE-VALIDATION HELPERS (SELF-CONTAINED)
;;; --------------------------------------------------------------------------

;; _R2L:PatFileContainsP - Pure read-only scan of a .pat file for *patUpper header
(defun _R2L:PatFileContainsP (patFile patUpper / resolved fh line trimmed commaPos hdr found)
  (setq found nil)
  (if (and patFile (= (type patFile) 'STR)
           (setq resolved (findfile patFile))
           (setq fh (open resolved "r")))
    (progn
      (while (and (not found) (setq line (read-line fh)))
        (setq trimmed (vl-string-left-trim " \t" line))
        (if (and (> (strlen trimmed) 1) (= (substr trimmed 1 1) "*"))
          (progn
            (setq commaPos (vl-string-search "," trimmed)
                  hdr      (if commaPos
                             (substr trimmed 2 (- commaPos 1))
                             (substr trimmed 2))
                  hdr      (strcase (vl-string-trim " \t\r" hdr)))
            (if (= hdr patUpper)
              (setq found T)
            )
          )
        )
      )
      (close fh)
    )
  )
  found
)

;; _R2L:ResolvePatternType - Checks .pat files BEFORE COM calls (cached per run).
;; Returns (list patType updatedCache) where patType is 1 (PreDefined), 2 (Custom), or nil (missing).
(defun _R2L:ResolvePatternType (patName cache / patUpper hit primary fallback res)
  (setq patUpper (strcase (vl-string-trim " \t" (if patName patName ""))))
  (cond
    ((or (= patUpper "") (= patUpper "SOLID"))
     (list 1 cache))
    ((setq hit (assoc patUpper cache))
     (list (cdr hit) cache))
    (T
     (setq primary  (if (= (getvar "MEASUREMENT") 1) "acadiso.pat" "acad.pat")
           fallback (if (= (getvar "MEASUREMENT") 1) "acad.pat" "acadiso.pat")
           res      nil)
     (cond
       ((or (_R2L:PatFileContainsP primary patUpper)
            (_R2L:PatFileContainsP fallback patUpper))
        (setq res 1)) ;; acHatchPatternTypePreDefined
       ((findfile (strcat patUpper ".pat"))
        (setq res 2)) ;; acHatchPatternTypeCustomDefined
       (T
        (setq res nil))
     )
     (list res (cons (cons patUpper res) cache))
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 2d. PURE-ACTIVEX XDATA HELPERS (ORIG RGB, REGION ROLE & GENERATED HATCH)
;;; --------------------------------------------------------------------------

(defun _R2L:EnsureXDataApps ()
  (if (not *R2L-XDataAppsReady*)
    (progn
      (if (null (tblsearch "APPID" *R2L-XD-ORIG-RGB*))
        (vl-catch-all-apply 'regapp (list *R2L-XD-ORIG-RGB*))
      )
      (if (null (tblsearch "APPID" *R2L-XD-REG-ROLE*))
        (vl-catch-all-apply 'regapp (list *R2L-XD-REG-ROLE*))
      )
      (if (null (tblsearch "APPID" *R2L-XD-GEN-HATCH*))
        (vl-catch-all-apply 'regapp (list *R2L-XD-GEN-HATCH*))
      )
      (if (null (tblsearch "APPID" *R2L-XD-SYNC-SIG*))
        (vl-catch-all-apply 'regapp (list *R2L-XD-SYNC-SIG*))
      )
      (setq *R2L-XDataAppsReady* T)
    )
  )
)

(defun _R2L:GetOrigRgbXData (ent / ed xd appData pair)
  (if (and ent (= (type ent) 'ENAME)
           (setq ed (entget ent (list *R2L-XD-ORIG-RGB*)))
           (setq xd (assoc -3 ed))
           (setq appData (assoc *R2L-XD-ORIG-RGB* (cdr xd)))
           (setq pair (assoc 1071 (cdr appData)))
           (numberp (cdr pair)))
    (logand (cdr pair) 16777215)
    nil
  )
)

(defun _R2L:SetOrigRgbXData (ent rgbInt / obj saType saVal)
  (if (and ent (= (type ent) 'ENAME) (numberp rgbInt))
    (progn
      (_R2L:EnsureXDataApps)
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (setq saType (vlax-make-safearray vlax-vbInteger '(0 . 1))
                saVal  (vlax-make-safearray vlax-vbVariant '(0 . 1)))
          (vlax-safearray-fill saType '(1001 1071))
          (vlax-safearray-fill saVal
            (list (vlax-make-variant *R2L-XD-ORIG-RGB* vlax-vbString)
                  (vlax-make-variant (logand (fix rgbInt) 16777215) vlax-vbLong)))
          (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-SetXData (list obj saType saVal))))
        )
        nil
      )
    )
    nil
  )
)

(defun _R2L:GetStrXData (ent appId / ed xd appData pair)
  (if (and ent (= (type ent) 'ENAME) (= (type appId) 'STR)
           (setq ed (entget ent (list appId)))
           (setq xd (assoc -3 ed))
           (setq appData (assoc appId (cdr xd)))
           (setq pair (assoc 1000 (cdr appData)))
           (= (type (cdr pair)) 'STR))
    (strcase (cdr pair))
    nil
  )
)

(defun _R2L:SetStrXData (entOrObj appId strVal / obj saType saVal)
  (if (and entOrObj (= (type appId) 'STR) (= (type strVal) 'STR))
    (progn
      (_R2L:EnsureXDataApps)
      (setq obj (if (= (type entOrObj) 'ENAME)
                  (vl-catch-all-apply 'vlax-ename->vla-object (list entOrObj))
                  entOrObj))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (setq saType (vlax-make-safearray vlax-vbInteger '(0 . 1))
                saVal  (vlax-make-safearray vlax-vbVariant '(0 . 1)))
          (vlax-safearray-fill saType '(1001 1000))
          (vlax-safearray-fill saVal
            (list (vlax-make-variant appId vlax-vbString)
                  (vlax-make-variant (strcase strVal) vlax-vbString)))
          (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-SetXData (list obj saType saVal))))
        )
        nil
      )
    )
    nil
  )
)

(defun _R2L:GetRegRoleXData (ent)
  (_R2L:GetStrXData ent *R2L-XD-REG-ROLE*)
)

(defun _R2L:SetRegRoleXData (entOrObj roleStr)
  (_R2L:SetStrXData entOrObj *R2L-XD-REG-ROLE* roleStr)
)

(defun _R2L:GetGenHatchXData (ent)
  (_R2L:GetStrXData ent *R2L-XD-GEN-HATCH*)
)

(defun _R2L:SetGenHatchXData (entOrObj tagStr)
  (_R2L:SetStrXData entOrObj *R2L-XD-GEN-HATCH* tagStr)
)

(defun _R2L:GetSyncSigXData (entOrObj / ent)
  (setq ent (if (= (type entOrObj) 'VLA-OBJECT)
              (vl-catch-all-apply 'vlax-vla-object->ename (list entOrObj))
              entOrObj))
  (if (and ent (not (vl-catch-all-error-p ent)) (= (type ent) 'ENAME))
    (_R2L:GetStrXData ent *R2L-XD-SYNC-SIG*)
    nil
  )
)

(defun _R2L:SetSyncSigXData (entOrObj sigStr)
  (_R2L:SetStrXData entOrObj *R2L-XD-SYNC-SIG* sigStr)
)

;; _R2L:HashString - 32-bit overflow-safe dual prime rolling hash for R2L cache signatures.
;; Max intermediate values: 16777212*31+255 = 520M and 16777198*65+255 = 1.09B (< INT32_MAX).
(defun _R2L:HashString (s / i len ch h1 h2)
  (setq h1  5381
        h2  216613
        i   1
        len (if (and s (= (type s) 'STR)) (strlen s) 0))
  (while (<= i len)
    (setq ch (ascii (substr s i 1))
          h1 (rem (+ (* h1 31) ch) 16777213)
          h2 (rem (+ (* h2 65) ch) 16777199)
          i  (1+ i))
  )
  (strcat (itoa len) ":" (itoa h1) ":" (itoa h2))
)

;; _R2L:ComputeR2LSig - Produces a compact deterministic signature covering all R2L settings
;; and every field of every unique layer row (fits easily in a single DXF 1000 XData string).
(defun _R2L:ComputeR2LSig (r2lSettings uniqueRows / parts r)
  (setq parts
    (list
      "R2L_SIG_V2"
      (rtos (float (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT" 0.2)) 2 4)
      (strcase (vl-princ-to-string (_R2L:SettingGet r2lSettings "HATCH_TRANSP" "50")))
      (strcase (vl-princ-to-string (_R2L:SettingGet r2lSettings "HATCH_COLOR" "8")))
      (if (_R2L:SettingGet r2lSettings "CREATE_HATCHES" T) "1" "0")
      (if (_R2L:SettingGet r2lSettings "AUTO_ALIGN_ANSI31" T) "1" "0")
      (if (_R2L:SettingGet r2lSettings "OVERWRITE_LAYERS" nil) "1" "0")
      (strcase (vl-princ-to-string (_R2L:SettingGet r2lSettings "ENTITY_PROPS" "BYBLOCK")))
      (if (_R2L:SettingGet r2lSettings "AUTO_FILL_MISSING" nil) "1" "0")
      (itoa (if (numberp (_R2L:SettingGet r2lSettings "RGB_TOLERANCE" 0))
              (fix (_R2L:SettingGet r2lSettings "RGB_TOLERANCE" 0))
              0))
      (itoa (length uniqueRows))
    )
  )
  (foreach r uniqueRows
    (setq parts
      (cons
        (strcat (strcase (nth 0 r)) "|"
                (itoa (nth 1 r)) "|"
                (nth 2 r) "|"
                (strcase (nth 4 r)) "|"
                (itoa (nth 5 r)) "|"
                (if (nth 6 r) "1" "0") "|"
                (strcase (nth 7 r)) "|"
                (rtos (float (nth 8 r)) 2 4) "|"
                (rtos (float (nth 9 r)) 2 2) "|"
                (itoa (nth 10 r)) "|"
                (if (nth 11 r) "1" "0") "|"
                (if (nth 12 r) (nth 12 r) ""))
        parts))
  )
  (strcat "V1|" (itoa (length uniqueRows)) "|"
          (_R2L:HashString (_R2L:JoinStrings "\n" (reverse parts))))
)

(princ)
