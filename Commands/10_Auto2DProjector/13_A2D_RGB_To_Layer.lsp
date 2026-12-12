;;; ============================================================================
;;; 13_A2D_RGB_To_Layer.lsp - RGB-to-Layer Sync, Live Settings MText & A2B Hook
;;; ============================================================================
;;; Suite      : Auto2DProjector Modular Drafting Software (Level 6 Extension)
;;; Commands   :
;;;   RGB2LAYER (Alias: R2L)   - Standalone RGB-to-Layer Sync & Reassignment Tool
;;;   A2D-R2L   (Alias: A2R2L) - Add or Replace a Staged Assembly's Editable R2L MText
;;; Integration:
;;;   A2S (A2D-STAGE) - Prompts R2L input once (with Skip) and draws a rich
;;;                     multi-colored 12-column tab-spaced editable MText on
;;;                     A2D-STAGE (with a top [ R2L SETTINGS ] block) below the
;;;                     Assembly Drawing Settings card.
;;;   A2B (A2D-BUILD) - Zero-prompt: reads each assembly's R2L MText ([ R2L SETTINGS ]
;;;                     + layer rows), syncs all layers upfront, stamps original RGB
;;;                     & region-role XData on projected 2D view block entities (pure
;;;                     ActiveX, zero entmod on AcDbHatch), relayers entities & creates
;;;                     fresh non-associative hatches from matched Section & Elevation
;;;                     AcDbRegions using HATCH_SCALE_MULT / HATCH_TRANSP / HATCH_COLOR,
;;;                     cleans up stale R2L-generated hatches for instant in-place
;;;                     re-mapping / revert on cached views (zero SOLPROF), and
;;;                     auto-refreshes MText colors/tabs when valid.
;;;
;;; Portability: Standalone RGB2LAYER / R2L works with zero dependencies via
;;;              APPLOAD; A2S/A2B/A2R2L integration auto-loads via Autorun.lsp
;;;              and A2D-RELOAD inside Commands/10_Auto2DProjector/.
;;; ============================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 0. SESSION STATE DEFAULTS & CONSTANTS
;;; --------------------------------------------------------------------------

(if (not (boundp '*R2L-LastRawText*))     (setq *R2L-LastRawText*     nil))
(if (not (boundp '*R2L-IncludeBlocks*))   (setq *R2L-IncludeBlocks*   T))
(if (not (boundp '*R2L-CreateHatches*))   (setq *R2L-CreateHatches*   T))
(if (not (boundp '*R2L-AutoAlignAnsi31*)) (setq *R2L-AutoAlignAnsi31* T))
(if (not (boundp '*R2L-OverwriteLayers*)) (setq *R2L-OverwriteLayers* nil))
(if (not (boundp '*R2L-HatchScaleMult*))  (setq *R2L-HatchScaleMult*  0.2))
(if (not (boundp '*R2L-HatchTransp*))     (setq *R2L-HatchTransp*     "50"))
(if (not (boundp '*R2L-HatchColor*))      (setq *R2L-HatchColor*      "8"))
(if (not (boundp '*R2L-EntityProps*))       (setq *R2L-EntityProps*       "BYBLOCK"))
(if (not (boundp '*R2L-AutoFillMissing*))   (setq *R2L-AutoFillMissing*   nil))
(if (not (boundp '*R2L-RgbTolerance*))      (setq *R2L-RgbTolerance*      0))
(if (not (boundp '*R2L-ActiveTempFiles*))   (setq *R2L-ActiveTempFiles*   nil))
(if (not (boundp '*R2L-LayersAllUnlocked*)) (setq *R2L-LayersAllUnlocked* nil))
(if (not (boundp '*R2L-XDataAppsReady*))    (setq *R2L-XDataAppsReady*    nil))
(if (not (boundp '*R2L-AciRgbCache*))       (setq *R2L-AciRgbCache*       nil))
(if (not (boundp '*R2L-RealisticCache*))    (setq *R2L-RealisticCache*    nil))

;; Standard AutoCAD AcLineWeight enum values (in 0.01 mm)
(setq *R2L-ValidLineweights*
  '(0 5 9 13 15 18 20 25 30 35 40 50 53 60 70 80 90 100 106 120 140 158 200 211))

;; XData AppIDs for lossless in-place re-mapping, region-to-hatch regeneration & cache sync
(setq *R2L-XD-ORIG-RGB*  "A2D_R2L_ORIG_RGB")
(setq *R2L-XD-REG-ROLE*  "A2D_R2L_REG_ROLE")
(setq *R2L-XD-GEN-HATCH* "A2D_R2L_GEN_HATCH")
(setq *R2L-XD-SYNC-SIG*  "A2D_R2L_SYNC_SIG")

;; Extensible R2L settings schema: (KEY LABEL HINT)
;; Add future R2L settings here and wire their normalizer in _R2L:NormalizeSettingPair.
(setq *R2L-SETTINGS-SCHEMA*
  '(("HATCH_SCALE_MULT"  "Hatch Scale Mult"  "Section hatch scale multiplier (e.g. 1.0, 10.0, 20.0)")
    ("HATCH_TRANSP"      "Hatch Transp"      "Created hatch transparency (0..90 | BYLAYER | BYBLOCK)")
    ("HATCH_COLOR"       "Hatch Color"       "Section hatch color (ACI 1..255 | R,G,B | BYLAYER | BYBLOCK)")
    ("CREATE_HATCHES"    "Create Hatches"    "Create hatches from Section & Elevation regions (T | nil)")
    ("AUTO_ALIGN_ANSI31" "Auto-Align ANSI31" "ANSI31: tall=V(+45), wide=H(-45), square=ANSI37 (T | nil)")
    ("OVERWRITE_LAYERS"  "Overwrite Layers"  "Overwrite existing layer properties (T | nil)")
    ("ENTITY_PROPS"      "Entity Props"      "Relayered entity Ltype/Lwt/Transp (BYBLOCK | BYLAYER)")
    ("AUTO_FILL_MISSING" "Auto-Fill Missing" "Auto-create missing RGBs from Realistic DB (T | nil)")
    ("RGB_TOLERANCE"     "RGB Tolerance"     "Perceptual Lab merge & snap tolerance (0=exact .. 60)"))
)

;;; --------------------------------------------------------------------------
;;; 1. TEMP-FILE, STRING, CLIPBOARD & NOTEPAD UTILITIES
;;; --------------------------------------------------------------------------

;; _R2L:TrackTempFile - Registers a temp file path for guaranteed cleanup
(defun _R2L:TrackTempFile (path)
  (if (and path (= (type path) 'STR) (not (member path *R2L-ActiveTempFiles*)))
    (setq *R2L-ActiveTempFiles* (cons path *R2L-ActiveTempFiles*))
  )
  path
)

;; _R2L:DeleteTempFile - Deletes a specific temp file and removes it from tracking
(defun _R2L:DeleteTempFile (path)
  (if (and path (= (type path) 'STR))
    (progn
      (if (findfile path)
        (vl-catch-all-apply 'vl-file-delete (list path))
      )
      (setq *R2L-ActiveTempFiles*
        (vl-remove-if '(lambda (p) (= (strcase p) (strcase path))) *R2L-ActiveTempFiles*))
    )
  )
)

;; _R2L:CleanupAllTempFiles - Cleans up any tracked temp files (called on exit/*error*)
(defun _R2L:CleanupAllTempFiles ( / p)
  (foreach p *R2L-ActiveTempFiles*
    (if (and p (= (type p) 'STR) (findfile p))
      (vl-catch-all-apply 'vl-file-delete (list p))
    )
  )
  (setq *R2L-ActiveTempFiles* nil)
)

;; _R2L:PadRight - Pads or truncates string s to width w with spaces
(defun _R2L:PadRight (s w / len)
  (setq s (if s (vl-princ-to-string s) ""))
  (setq len (strlen s))
  (cond
    ((> len w) (substr s 1 w))
    ((< len w)
     (while (< (strlen s) w) (setq s (strcat s " ")))
     s)
    (T s)
  )
)

;; _R2L:PadLeft - Right-aligns string s to width w with leading spaces
(defun _R2L:PadLeft (s w)
  (setq s (if s (vl-princ-to-string s) ""))
  (while (< (strlen s) w) (setq s (strcat " " s)))
  s
)

;; _R2L:SplitLines - Splits text into a list of lines handling CRLF / LF / CR
(defun _R2L:SplitLines (txt / pos lines line)
  (if (and txt (= (type txt) 'STR))
    (progn
      (while (vl-string-search "\r\n" txt)
        (setq txt (vl-string-subst "\n" "\r\n" txt))
      )
      (setq txt (vl-string-translate "\r" "\n" txt))
      (setq lines nil)
      (while (setq pos (vl-string-search "\n" txt))
        (setq line  (substr txt 1 pos)
              lines (cons line lines)
              txt   (substr txt (+ pos 2)))
      )
      (reverse (cons txt lines))
    )
    nil
  )
)

;; _R2L:SplitByTab - Splits a string on ASCII 9 (tab) characters
(defun _R2L:SplitByTab (s / tab pos parts)
  (if (and s (= (type s) 'STR))
    (progn
      (setq tab   (chr 9)
            parts nil)
      (while (setq pos (vl-string-search tab s))
        (setq parts (cons (substr s 1 pos) parts)
              s     (substr s (+ pos 2)))
      )
      (reverse (cons s parts))
    )
    nil
  )
)

;; _R2L:JoinStrings - Joins a list of strings with separator sep
(defun _R2L:JoinStrings (sep lst / out item)
  (setq out "")
  (foreach item lst
    (if (= out "")
      (setq out (if item (vl-princ-to-string item) ""))
      (setq out (strcat out sep (if item (vl-princ-to-string item) "")))
    )
  )
  out
)

;; _R2L:ReadFileText - Reads entire text file into a single string
(defun _R2L:ReadFileText (path / fh line lines out)
  (if (and path (findfile path) (setq fh (open path "r")))
    (progn
      (setq lines nil)
      (while (setq line (read-line fh))
        (setq lines (cons line lines))
      )
      (close fh)
      (setq lines (reverse lines)
            out   "")
      (foreach ln lines
        (setq out (if (= out "") ln (strcat out "\n" ln)))
      )
      out
    )
    nil
  )
)

;; _R2L:WriteFileText - Writes string text to path (returns T on success)
(defun _R2L:WriteFileText (path txt / fh)
  (if (and path (setq fh (open path "w")))
    (progn
      (foreach ln (_R2L:SplitLines (if txt txt ""))
        (write-line ln fh)
      )
      (close fh)
      T
    )
    nil
  )
)

;; _R2L:GetClipboardText - Reads plain text from Windows Clipboard.
;; Primary: instant htmlfile COM object. Fallback: PowerShell Get-Clipboard if COM blocked.
(defun _R2L:GetClipboardText ( / html parentWin clipData res htmlOk tmpClip wsh cmd rc )
  (setq res nil htmlOk nil)
  (setq html (vl-catch-all-apply 'vlax-create-object (list "htmlfile")))
  (if (and html (not (vl-catch-all-error-p html)))
    (progn
      (setq parentWin (vl-catch-all-apply 'vlax-get-property (list html 'ParentWindow)))
      (if (and parentWin (not (vl-catch-all-error-p parentWin)))
        (progn
          (setq clipData (vl-catch-all-apply 'vlax-get-property (list parentWin 'ClipboardData)))
          (if (and clipData (not (vl-catch-all-error-p clipData)))
            (progn
              (setq htmlOk T)
              (setq res (vl-catch-all-apply 'vlax-invoke-method (list clipData 'GetData "text")))
              (if (vl-catch-all-error-p res) (setq res nil))
              (vl-catch-all-apply 'vlax-release-object (list clipData))
            )
          )
          (vl-catch-all-apply 'vlax-release-object (list parentWin))
        )
      )
      (vl-catch-all-apply 'vlax-release-object (list html))
    )
  )

  ;; Fallback ONLY if htmlfile COM is unavailable on this workstation
  (if (not htmlOk)
    (progn
      (setq tmpClip (_R2L:TrackTempFile (vl-filename-mktemp "r2l_clip_" nil ".txt"))
            wsh     (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
      (if (and tmpClip wsh (not (vl-catch-all-error-p wsh)))
        (progn
          (setq cmd (strcat "powershell.exe -NoProfile -NonInteractive -STA -Command "
                            "\"$t = Get-Clipboard -Raw -ErrorAction SilentlyContinue; "
                            "if ($null -ne $t) { [System.IO.File]::WriteAllText('"
                            (vl-string-subst "''" "'" tmpClip)
                            "', $t) }\""))
          (setq rc (vl-catch-all-apply 'vlax-invoke-method (list wsh 'Run cmd 0 :vlax-true)))
          (vl-catch-all-apply 'vlax-release-object (list wsh))
          (if (and (not (vl-catch-all-error-p rc)) (= rc 0) (findfile tmpClip))
            (setq res (_R2L:ReadFileText tmpClip))
          )
        )
      )
      (_R2L:DeleteTempFile tmpClip)
    )
  )

  (if (and res (= (type res) 'STR)) res nil)
)

;; _R2L:EditInNotepad - Opens text in Notepad synchronously, returns edited text
(defun _R2L:EditInNotepad (initialText / tmpFile seedText wsh res newText)
  (setq tmpFile (_R2L:TrackTempFile (vl-filename-mktemp "r2l_layers_" nil ".txt"))
        newText nil)
  (setq seedText
    (if (and initialText (= (type initialText) 'STR) (> (strlen (vl-string-trim " \t\r\n" initialText)) 0))
      initialText
      (strcat
        ";; Paste your layer definitions below, save (Ctrl+S), and close Notepad.\n"
        ";; Accepted formats:\n"
        ";;   1) LISP rows: (\"LAYER-NAME\" ACI \"R,G,B\" \"LINETYPE\" LINEWEIGHT PLOT \"HATCH\" HSCALE HROT TRANSP LOCKED \"DESCRIPTION\")\n"
        ";;   2) Tab-spaced: LAYER-NAME<TAB>ACI<TAB>R,G,B<TAB>LINETYPE<TAB>LINEWEIGHT<TAB>PLOT<TAB>HATCH<TAB>HSCALE<TAB>HROT<TAB>TRANSP<TAB>LOCKED<TAB>DESCRIPTION\n\n"
      )
    )
  )
  (if (and tmpFile (_R2L:WriteFileText tmpFile seedText))
    (progn
      (setq wsh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
      (if (and wsh (not (vl-catch-all-error-p wsh)))
        (progn
          (setq res (vl-catch-all-apply
                      'vlax-invoke-method
                      (list wsh 'Run (strcat "notepad.exe \"" tmpFile "\"") 1 :vlax-true)))
          (vl-catch-all-apply 'vlax-release-object (list wsh))
          (if (not (vl-catch-all-error-p res))
            (setq newText (_R2L:ReadFileText tmpFile))
          )
        )
        (princ "\n[R2L] Error: Could not launch Notepad via WScript.Shell.")
      )
      (_R2L:DeleteTempFile tmpFile)
    )
  )
  newText
)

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

;; _R2L:ExtractCategoryHeading - Extracts a clean category heading from a full-line
;; semicolon comment, skipping generated banners, [ R2L SETTINGS ] header, separator rules,
;; table column headers, and commented-out LISP forms.
(defun _R2L:ExtractCategoryHeading (ln / body bodyU stripped cleaned rawParts toks p tr)
  (if (and ln (= (type ln) 'STR))
    (progn
      (setq body  (vl-string-trim " \t" (vl-string-left-trim "; \t" ln))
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
        ((= (strlen (setq stripped (vl-string-trim " \t=-_*~+#:;/\\" body))) 0)
         nil)
        (T
         (setq cleaned (vl-string-trim " \t=-" body))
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
          ;; 90=1 (explicit fill), 63=250 (ACI fallback), 421=RGB(24,28,36), 45=1.45 (border padding)
          (setq cleaned (append cleaned (list '(90 . 1) '(63 . 250) '(421 . 1580068) '(45 . 1.45) '(441 . 0))))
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
(defun _R2L:FormatMTextTable (entries txtH rawNameOrNil r2lSettings /
                              tab hdrCols maxLens item row cols i cLen rowCount maxDescLen
                              charW curPos stops stopStrTable stopStrSet setTab1 setTab2
                              ruleChars heavyRule thinRule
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
        hdrCols    '("; Layer" "ACI" "RGB" "Ltype" "Lwt" "Plot" "Hatch" "HScale" "HRot" "Transp" "Lock" "Description")
        maxLens    (list 18 4 11 10 4 5 10 6 5 6 5)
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

  ;; Exact Consolas advance width in AutoCAD: adv/capHeight = 1126/1307 = 0.8615 -> 0.88 + 3.5 gutter
  (setq charW     (* (max 0.1 (float txtH)) 0.88)
        curPos    0.0
        stops     nil
        ruleChars 0)
  (foreach cLen maxLens
    (setq curPos    (+ curPos (* (+ cLen 3.5) charW))
          ruleChars (+ ruleChars (+ cLen 4))
          stops     (cons (rtos curPos 2 2) stops))
  )
  ;; Dedicated 2-stop ruler for [ R2L SETTINGS ] block: KEY (22 chars) | VALUE (16 chars) | ; hint
  (setq setTab1      (* 22.0 charW)
        setTab2      (+ setTab1 (* 16.0 charW))
        stopStrSet   (strcat "\\pxt" (rtos setTab1 2 2) "," (rtos setTab2 2 2) ";")
        stopStrTable (strcat "\\pxt" (_R2L:JoinStrings "," (reverse stops)) ";")
        ruleChars    (min 155 (+ ruleChars (min 42 maxDescLen)))
        heavyRule    (strcat "; " (_R2L:RepeatChar "=" ruleChars))
        thinRule     (strcat "; " (_R2L:RepeatChar "-" ruleChars))
        titleStr     (strcat "; AUTO2DPROJECTOR  |  RGB-TO-LAYER TABLE"
                             (if (and rawNameOrNil (= (type rawNameOrNil) 'STR) (> (strlen rawNameOrNil) 0))
                               (strcat "  [ " rawNameOrNil " ]")
                               "")
                             "  (" (itoa rowCount) " Layers)"))

  ;; 1. Banner + Top [ R2L SETTINGS ] Section (uses stopStrSet ruler)
  (setq lines
    (list
      (strcat stopStrSet fontReg "{" fontBold "\\H1.25x;" colTitle (_R2L:EscapeMTextLiteral titleStr) "}")
      (strcat "{" fontReg "\\H0.85x;" colHint "; Tab-spaced editable table  |  Edit settings or layers  ->  Run A2B to sync}")
      (strcat "{" fontReg colRule heavyRule "}")
      (_StyleCell T colCat "; --- R2L SETTINGS ---")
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
                    (_StyleCell nil colHint (strcat "; " sHint)))
            lines))
  )

  ;; 2. Switch paragraph tab ruler to 12-column stopStrTable for Header + Layer Rows!
  (setq lines (cons (strcat "{" fontReg colSubRule thinRule "}") lines)
        lines (cons (strcat stopStrTable (_R2L:JoinStrings tab (mapcar '(lambda (h) (_StyleCell T colHdr h)) hdrCols))) lines)
        lines (cons (strcat "{" fontReg colSubRule thinRule "}") lines)
        prevKind 'HEADER)

  ;; 3. Emit category headings & multi-colored 12-column tab-separated data rows
  (foreach item entries
    (if (eq (car item) 'HEADING)
      (progn
        (setq hTxt (cdr item))
        (if (eq prevKind 'ROW)
          (setq lines (cons "" lines))
        )
        (setq lines    (cons (_StyleCell T colCat (strcat "; --- " hTxt " ---")) lines)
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
                  (_StyleCell nil colDesc   (nth 11 cols))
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

;;; --------------------------------------------------------------------------
;;; 2e. REALISTIC MATERIAL DB, EFFECTIVE RGB/ACI RESOLVER & ADAPTIVE MATCHER
;;; --------------------------------------------------------------------------

;; _R2L:FallbackRealisticRows - Compact standalone fallback if Db_RealisticLayers.lsp
;; is not loaded via Autorun.lsp (mirrors Db_Layers.lsp ACI/hatch specs with realistic RGBs).
(defun _R2L:FallbackRealisticRows ()
  '(
    ("R-MAT-WALL"         104 "255,255,255" "CONTINUOUS" 25 T "ANSI32"   2.0  0.0  0  nil "Color 104 (Green): Architectural Walls - White drywall / plaster")
    ("R-MAT-WALL"         104 "240,238,234" "CONTINUOUS" 25 T "ANSI32"   2.0  0.0  0  nil "Color 104 (Green): Architectural Walls - Off-white plaster wall")
    ("R-MAT-WOOD-SOLID"   30  "92,56,34"    "CONTINUOUS" 25 T "ANSI38"   6.0  0.0  0  nil "Color 30 (Orange): Solid Wood - Dark walnut timber")
    ("R-MAT-WOOD-SOLID"   30  "154,94,46"   "CONTINUOUS" 25 T "ANSI38"   6.0  0.0  0  nil "Color 30 (Orange): Solid Wood - Warm hardwood timber")
    ("R-MAT-WOOD-PANEL"   32  "168,124,78"  "CONTINUOUS" 25 T "ANSI31"   5.0  0.0  0  nil "Color 32 (Brown): Wood Panel - MDF / plywood substrate")
    ("R-MAT-WOOD-VENEER"  40  "186,144,96"  "CONTINUOUS" 15 T "TRANS"    5.0  0.0  0  nil "Color 40 (Light Brown): Wood Veneer - Natural oak veneer")
    ("R-MAT-LAMI-MELM"    42  "214,200,178" "CONTINUOUS" 18 T "ANSI31"   3.0  0.0  0  nil "Color 42 (Ochre): Laminate / Melamine - Beige / cashmere HPL")
    ("R-MAT-METAL"        90  "28,28,30"    "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Matte black steel")
    ("R-MAT-METAL"        90  "96,100,106"  "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Dark grey steel")
    ("R-MAT-METAL"        90  "165,170,176" "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Brushed stainless steel")
    ("R-MAT-METAL"        90  "200,170,96"  "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Brushed brass trim")
    ("R-MAT-GLASS"        140 "180,218,230" "CONTINUOUS" 18 T "NONE"     1.0  0.0  20 nil "Color 140 (Light Cyan): Glass - Clear / tempered glass")
    ("R-MAT-MIRROR"       142 "208,224,234" "CONTINUOUS" 18 T "AR-RROOF" 2.0 45.0  0  nil "Color 142 (Ice Blue): Mirror - Silvered glass mirror")
    ("R-MAT-CORIAN"       51  "245,242,235" "CONTINUOUS" 25 T "AR-SAND"  0.5  0.0  0  nil "Color 51 (Ivory/Alabaster): Corian / Solid Surface")
    ("R-MAT-STONE-MARBLE" 152 "226,225,222" "CONTINUOUS" 25 T "MARBLE2"  1.0  0.0  0  nil "Color 152 (Cool Slate Gray): Marble - Veined marble")
    ("R-MAT-STONE-QUARTZ" 162 "196,195,192" "CONTINUOUS" 25 T "NET"      4.0  0.0  0  nil "Color 162 (Medium Slate): Quartz - Composite stone")
    ("R-MAT-STONE-SOLID"  150 "116,114,112" "CONTINUOUS" 25 T "AR-CONC"  1.0  0.0  0  nil "Color 150 (Slate Gray): Solid Stone - Granite / basalt")
    ("R-MAT-FABRIC"       211 "168,158,146" "CONTINUOUS" 15 T "ANSI37"   3.0  0.0  0  nil "Color 211 (Pink): Fabric - Acoustic textile panel")
    ("R-MAT-UPHL"         213 "142,88,58"   "CONTINUOUS" 18 T "HOUND"    4.0  0.0  0  nil "Color 213 (Plum): Upholstery & Leather")
    ("R-MAT-PNT-COAT"     11  "196,82,64"   "CONTINUOUS" 13 T "DOTS"     8.0  0.0  0  nil "Color 11 (Salmon): Paint / Coating - PU lacquer")
    ("R-MAT-PLNT"         72  "70,128,56"   "CONTINUOUS" 18 T "NONE"     1.0  0.0  0  nil "Color 72 (Green): Plants & Biophilia")
    ("R-MAT-LIGHTING"     5   "255,240,180" "CONTINUOUS" 25 T "NONE"     1.0  0.0  0  nil "Color 5 (Blue): Lighting - LED profile / diffuser")
  )
)

;; _R2L:FallbackRealisticHints - Minimal fallback keyword table when standalone
(defun _R2L:FallbackRealisticHints ()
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

;; _R2L:EnsureRealisticDbLoaded - Returns *CadSetup-Realistic-Layers-Data* (auto-loading
;; Database\Db_RealisticLayers.lsp if available) or standalone fallback.
(defun _R2L:EnsureRealisticDbLoaded ( / baseDir cand)
  (if (not (and (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*))
    (progn
      (setq cand (findfile "Db_RealisticLayers.lsp"))
      (if (and (null cand) (fboundp 'CadSetup:GetDir) (setq baseDir (CadSetup:GetDir)))
        (setq cand (findfile (strcat baseDir "\\Database\\Db_RealisticLayers.lsp")))
      )
      (if cand
        (vl-catch-all-apply 'load (list cand))
      )
    )
  )
  (if (and (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*)
    *CadSetup-Realistic-Layers-Data*
    (_R2L:FallbackRealisticRows)
  )
)

;; _R2L:GetRealisticHints - Returns material keyword hints & default priority penalties
(defun _R2L:GetRealisticHints ()
  (_R2L:EnsureRealisticDbLoaded)
  (if (and (boundp '*CadSetup-Realistic-Material-Hints*) *CadSetup-Realistic-Material-Hints*)
    *CadSetup-Realistic-Material-Hints*
    (_R2L:FallbackRealisticHints)
  )
)

;; _R2L:SrgbLinear - sRGB [0..255] -> linear [0..1]
(defun _R2L:SrgbLinear (c / v)
  (setq v (/ (float c) 255.0))
  (if (<= v 0.04045)
    (/ v 12.92)
    (expt (/ (+ v 0.055) 1.055) 2.4)
  )
)

;; _R2L:LabF - CIE Lab transfer function
(defun _R2L:LabF (tVal)
  (if (> tVal 0.008856)
    (expt tVal (/ 1.0 3.0))
    (+ (* 7.787 tVal) (/ 16.0 116.0))
  )
)

;; _R2L:RgbToLab - Converts (r g b) [0..255] to CIE Lab + Chroma: (list L a b C)
(defun _R2L:RgbToLab (r g b / rl gl bl x y z fx fy fz lVal aVal bVal cVal)
  (setq rl (_R2L:SrgbLinear r)
        gl (_R2L:SrgbLinear g)
        bl (_R2L:SrgbLinear b)
        x  (/ (+ (* rl 0.4124564) (* gl 0.3575761) (* bl 0.1804375)) 0.95047)
        y  (/ (+ (* rl 0.2126729) (* gl 0.7151522) (* bl 0.0721750)) 1.00000)
        z  (/ (+ (* rl 0.0193339) (* gl 0.1191920) (* bl 0.9503041)) 1.08883)
        fx (_R2L:LabF x)
        fy (_R2L:LabF y)
        fz (_R2L:LabF z)
        lVal (- (* 116.0 fy) 16.0)
        aVal (* 500.0 (- fx fy))
        bVal (* 200.0 (- fy fz))
        cVal (sqrt (+ (* aVal aVal) (* bVal bVal))))
  (list lVal aVal bVal cVal)
)

;; _R2L:RgbToHsv - Converts (r g b) [0..255] to (list H S V) where H in [0..360), S,V in [0..1]
(defun _R2L:RgbToHsv (r g b / rf gf bf cmax cmin delta h s v)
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

;; _R2L:PerceptualColorDist - Weighted CIE Lab + chroma/hue distance so warm wood browns
;; stay cleanly separated from neutral greys/blacks, whites, cool glass, and greens.
(defun _R2L:PerceptualColorDist (lab1 hsv1 lab2 hsv2 / dl da db de c1 c2 hDiff chromaPen huePen)
  (setq dl    (- (nth 0 lab1) (nth 0 lab2))
        da    (- (nth 1 lab1) (nth 1 lab2))
        db    (- (nth 2 lab1) (nth 2 lab2))
        de    (sqrt (+ (* dl dl) (* da da) (* db db)))
        c1    (nth 3 lab1)
        c2    (nth 3 lab2)
        chromaPen 0.0
        huePen    0.0)
  ;; Penalize crossing the achromatic <-> chromatic boundary (e.g. dark brown vs dark grey metal)
  (if (or (and (> c1 14.0) (< c2 5.0))
          (and (> c2 14.0) (< c1 5.0)))
    (setq chromaPen 14.0)
  )
  ;; Gentle hue separation when both colors are clearly chromatic
  (if (and (> c1 10.0) (> c2 10.0))
    (progn
      (setq hDiff (abs (- (nth 0 hsv1) (nth 0 hsv2))))
      (if (> hDiff 180.0) (setq hDiff (- 360.0 hDiff)))
      (setq huePen (* 0.14 hDiff))
    )
  )
  (+ de chromaPen huePen)
)

;; _R2L:GetRealisticSwatches - Returns cached list of precomputed swatches:
;;   (list (list normRow lab hsv baseNameU) ...)
(defun _R2L:GetRealisticSwatches ( / rawRows swatches item norm comps lab hsv)
  (setq rawRows (_R2L:EnsureRealisticDbLoaded))
  (if (and *R2L-RealisticCache* (eq (car *R2L-RealisticCache*) rawRows))
    (cdr *R2L-RealisticCache*)
    (progn
      (setq swatches nil)
      (foreach item rawRows
        (if (setq norm (_R2L:NormalizeLayerRow item))
          (progn
            (setq comps    (_R2L:RgbIntToComponents (nth 3 norm))
                  lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  swatches (cons (list norm lab hsv (strcase (nth 0 norm))) swatches))
          )
        )
      )
      (setq swatches (reverse swatches)
            *R2L-RealisticCache* (cons rawRows swatches))
      swatches
    )
  )
)

;; _R2L:AciToRgbComponents - Converts AutoCAD ACI (1..255) to exact AutoCAD (r g b rgbInt)
;; using AutoCAD's own AcCmColor palette (cached per session, never mutates any layer).
(defun _R2L:AciToRgbComponents (doc aci / hit lay0 tc r g b rgbInt res fromCom)
  (setq aci (if (numberp aci) (min 255 (max 1 (fix (abs aci)))) nil))
  (if (null aci)
    nil
    (if (setq hit (assoc aci *R2L-AciRgbCache*))
      (cdr hit)
      (progn
        (setq res nil fromCom nil)
        (if (and doc (not (vl-catch-all-error-p doc)))
          (progn
            (setq lay0 (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) "0")))
            (if (and lay0 (not (vl-catch-all-error-p lay0)))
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
                      (progn
                        (setq r       (min 255 (max 0 (fix r)))
                              g       (min 255 (max 0 (fix g)))
                              b       (min 255 (max 0 (fix b)))
                              rgbInt  (+ (* r 65536) (* g 256) b)
                              res     (list r g b rgbInt)
                              fromCom T)
                      )
                    )
                  )
                )
              )
            )
          )
        )
        ;; Safe fallback for core standard ACI indices if COM unavailable
        (if (null res)
          (setq res
            (cond
              ((= aci 1)   (list 255 0   0   16711680))
              ((= aci 2)   (list 255 255 0   16776960))
              ((= aci 3)   (list 0   255 0   65280))
              ((= aci 4)   (list 0   255 255 65535))
              ((= aci 5)   (list 0   0   255 255))
              ((= aci 6)   (list 255 0   255 16711935))
              ((= aci 7)   (list 255 255 255 16777215))
              ((= aci 8)   (list 128 128 128 8421504))
              ((= aci 9)   (list 192 192 192 12632256))
              ((= aci 250) (list 51  51  51  3355443))
              ((= aci 251) (list 91  91  91  5987163))
              ((= aci 252) (list 132 132 132 8684676))
              ((= aci 253) (list 173 173 173 11382189))
              ((= aci 254) (list 214 214 214 14079702))
              ((= aci 255) (list 255 255 255 16777215))
              (T           (list 180 180 180 11842740))))
        )
        ;; Cache exact COM lookups and hardcoded standard ACI indices only (never poison cache with generic fallback)
        (if (or fromCom (member aci '(1 2 3 4 5 6 7 8 9 250 251 252 253 254 255)))
          (setq *R2L-AciRgbCache* (cons (cons aci res) *R2L-AciRgbCache*))
        )
        res
      )
    )
  )
)

;; _R2L:AciToRgbInt - Returns 24-bit RGB integer for AutoCAD ACI (1..255)
(defun _R2L:AciToRgbInt (doc aci / comps)
  (if (setq comps (_R2L:AciToRgbComponents doc aci))
    (nth 3 comps)
    nil
  )
)

;; _R2L:IsIgnoredDraftingLayerP - Returns T if layName is a drafting/annotation/staging layer
;; that should never be treated as a 3D/material entity source during auto-fill.
(defun _R2L:IsIgnoredDraftingLayerP (layName skipA2dViewsP / u)
  (setq u (strcase (vl-string-trim " \t" (if layName layName ""))))
  (or (= u "")
      (wcmatch u "R-ANNO-*,01-HELP-LINE,02-VIEW-PORT,03-GRID-LINE,DEFPOINTS")
      (if skipA2dViewsP
        (wcmatch u "A2D-*")
        (wcmatch u "A2D-STAGE,A2D-DIMS,A2D-TEXT,A2D-HATCH,A2D-HIDDEN,A2D-CENTER,A2D-TITLE,A2D-VPORT,A2D-BREAK")
      )
  )
)

;; _R2L:GetLayerEffectiveColor - Resolves a layer's concrete color:
;;   Checks DXF 420 -> ActiveX TrueColor/ColorBook (194/197) -> DXF 62 ACI -> ACI 7 fallback.
;;   Returns (list colSpec newLayCache) where colSpec = (list kind rgbInt aciOrNil).
(defun _R2L:GetLayerEffectiveColor (doc layName layCache / key hit layEnt layEd c420 c62
                                                          layObj tc cm r g b aci rgbInt res)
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
          ;; ColorBook (DXF 430) or ActiveX TrueColor fallback on Layer
          ((assoc 430 layEd)
           (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
           (if (and layObj (not (vl-catch-all-error-p layObj)))
             (progn
               (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
               (if (and tc (not (vl-catch-all-error-p tc)))
                 (progn
                   (setq cm (vl-catch-all-apply 'vla-get-ColorMethod (list tc))
                         r  (vl-catch-all-apply 'vla-get-Red   (list tc))
                         g  (vl-catch-all-apply 'vla-get-Green (list tc))
                         b  (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                   (vl-catch-all-apply 'vlax-release-object (list tc))
                   (if (and (numberp r) (numberp g) (numberp b))
                     (setq res (list 'RGB (+ (* (fix r) 65536) (* (fix g) 256) (fix b)) nil))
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
                rgbInt (_R2L:AciToRgbInt doc aci))
          (if rgbInt
            (setq res (list 'ACI rgbInt aci))
          )
        )
      )
      ;; Never-nil fallback (ACI 7 white) so no drawable entity can ever be left uncolored
      (if (null res)
        (setq res (list 'ACI (if (_R2L:AciToRgbInt doc 7) (_R2L:AciToRgbInt doc 7) 16777215) 7))
      )
      (list res (cons (cons key res) layCache))
    )
  )
)

;; _R2L:CleanMaterialHint - Returns nil for generic AutoCAD material names (ByLayer/ByBlock/Global)
(defun _R2L:CleanMaterialHint (matStr / tr u)
  (if (and matStr (= (type matStr) 'STR))
    (progn
      (setq tr (vl-string-trim " \t" matStr)
            u  (strcase tr))
      (if (or (= u "") (member u '("BYLAYER" "BYBLOCK" "GLOBAL" "STANDARD" "DEFAULT")))
        nil
        tr
      )
    )
    nil
  )
)

;; _R2L:GetEntityMaterialHint - Reads AutoCAD Render Material name from an entity (or its layer)
;; for extra keyword classification on uncolored solids / STEP / Revit / SketchUp imports.
(defun _R2L:GetEntityMaterialHint (ent layName matLayCache / obj rawMat cleanMat layKey hit layEnt layObj)
  (setq cleanMat nil)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (vlax-property-available-p obj 'Material))
        (progn
          (setq rawMat (vl-catch-all-apply 'vla-get-Material (list obj)))
          (if (not (vl-catch-all-error-p rawMat))
            (setq cleanMat (_R2L:CleanMaterialHint rawMat))
          )
        )
      )
    )
  )
  ;; Fallback to layer material (cached per layer name)
  (if (and (null cleanMat) layName (= (type layName) 'STR) (> (strlen layName) 0))
    (progn
      (setq layKey (strcase layName))
      (if (and matLayCache (setq hit (assoc layKey matLayCache)))
        (setq cleanMat (cdr hit))
        (progn
          (setq layEnt (tblobjname "LAYER" layName))
          (if layEnt
            (progn
              (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
              (if (and layObj (not (vl-catch-all-error-p layObj)) (vlax-property-available-p layObj 'Material))
                (progn
                  (setq rawMat (vl-catch-all-apply 'vla-get-Material (list layObj)))
                  (if (not (vl-catch-all-error-p rawMat))
                    (setq cleanMat (_R2L:CleanMaterialHint rawMat))
                  )
                )
              )
            )
          )
          (setq matLayCache (cons (cons layKey cleanMat) matLayCache))
        )
      )
    )
  )
  (list cleanMat matLayCache)
)

;; _R2L:ResolveEntityEffectiveColor - Full effective color resolver for an entity:
;;   Priority: XData ORIG_RGB -> DXF 420 -> ColorBook (DXF 430) -> ByBlock parent ->
;;             Explicit ACI -> Layer-"0" parent -> Layer color -> ACI 7 fallback (never nil).
;;   Returns (list colSpec newLayCache) where colSpec = (list kind rgbInt aciOrNil inheritedP).
;;   kind is one of: 'XDATA_RGB | 'RGB | 'ACI
(defun _R2L:ResolveEntityEffectiveColor (doc ent parentColSpec parentLayColSpec layCache /
                                         ed xdRgb c420 c430 c62 curLay aci rgbInt layRes colSpec
                                         obj tc r g b)
  (setq colSpec nil)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
    (progn
      (setq xdRgb  (_R2L:GetOrigRgbXData ent)
            c420   (assoc 420 ed)
            c430   (assoc 430 ed)
            c62    (cdr (assoc 62 ed))
            curLay (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
      (cond
        (xdRgb
         (setq colSpec (list 'XDATA_RGB xdRgb nil nil)))
        (c420
         (setq colSpec (list 'RGB (logand (cdr c420) 16777215) nil nil)))
        (c430
         (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
         (if (and obj (not (vl-catch-all-error-p obj)))
           (progn
             (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
             (if (and tc (not (vl-catch-all-error-p tc)))
               (progn
                 (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                       g (vl-catch-all-apply 'vla-get-Green (list tc))
                       b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                 (vl-catch-all-apply 'vlax-release-object (list tc))
                 (if (and (numberp r) (numberp g) (numberp b))
                   (setq colSpec (list 'RGB (+ (* (fix r) 65536) (* (fix g) 256) (fix b)) nil nil))
                 )
               )
             )
           )
         ))
        ((and (numberp c62) (= c62 0)) ;; ByBlock
         (if parentColSpec
           (setq colSpec (list (nth 0 parentColSpec) (nth 1 parentColSpec) (nth 2 parentColSpec) T))
           (progn
             (setq layRes   (_R2L:GetLayerEffectiveColor doc curLay layCache)
                   colSpec  (nth 0 layRes)
                   layCache (nth 1 layRes))
             (if colSpec
               (setq colSpec (list (nth 0 colSpec) (nth 1 colSpec) (nth 2 colSpec) T))
             )
           )
         ))
        ((and (numberp c62) (>= c62 1) (<= c62 255)) ;; Explicit ACI
         (setq aci    (fix c62)
               rgbInt (_R2L:AciToRgbInt doc aci))
         (if rgbInt
           (setq colSpec (list 'ACI rgbInt aci nil))
         ))
        (T ;; ByLayer (c62 nil or 256)
         (if (and (= (strcase curLay) "0") parentLayColSpec)
           (setq colSpec (list (nth 0 parentLayColSpec) (nth 1 parentLayColSpec) (nth 2 parentLayColSpec) T))
           (progn
             (setq layRes   (_R2L:GetLayerEffectiveColor doc curLay layCache)
                   colSpec  (nth 0 layRes)
                   layCache (nth 1 layRes))
             (if colSpec
               (setq colSpec (list (nth 0 colSpec) (nth 1 colSpec) (nth 2 colSpec) nil))
             )
           )
         ))
      )
      ;; Never-nil fallback (ACI 7 white) for any drawable entity
      (if (null colSpec)
        (setq colSpec (list 'ACI (if (_R2L:AciToRgbInt doc 7) (_R2L:AciToRgbInt doc 7) 16777215) 7 nil))
      )
    )
  )
  (list colSpec layCache)
)

;; _R2L:TokenizeHintString - Uppercases s and splits on separators into word tokens
(defun _R2L:TokenizeHintString (s / norm pos tok toks)
  (if (and s (= (type s) 'STR) (> (strlen s) 0))
    (progn
      (setq norm (strcase (vl-string-translate "_-./\\()[],:;|" "             " s))
            norm (vl-string-trim " \t" norm)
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
      (reverse toks)
    )
    nil
  )
)

;; _R2L:ScoreHintNameList - Scores a list of context strings against a material's keyword list.
;; Returns (list bestScore bestKeyword) where exact whole-word match = 100, substring (len>=4) = 70.
(defun _R2L:ScoreHintNameList (names keywords weight / bestSc bestKw nm nmU nmNorm toks kw kwU kwNorm sc)
  (setq bestSc 0.0 bestKw nil)
  (foreach nm names
    (if (and nm (= (type nm) 'STR) (> (strlen nm) 0))
      (progn
        (setq nmU    (strcase nm)
              nmNorm (vl-string-translate "_-" "  " nmU)
              toks   (_R2L:TokenizeHintString nmU))
        (foreach kw keywords
          (setq kwU    (strcase kw)
                kwNorm (vl-string-translate "_-" "  " kwU)
                sc     0.0)
          (cond
            ;; Multi-word or hyphenated compound keyword
            ((vl-string-search " " kwNorm)
             (if (or (vl-string-search kwNorm nmNorm) (vl-string-search kwU nmU))
               (setq sc (* 110.0 weight))
             ))
            ;; Exact token match (required for short <= 3 char tokens like MDF, PLY, OAK, ASH, LED)
            ((member kwU toks)
             (setq sc (* 100.0 weight)))
            ;; Substring match only for descriptive keywords (>= 4 chars)
            ((and (>= (strlen kwU) 4) (vl-string-search kwU nmU))
             (setq sc (* 70.0 weight)))
          )
          (if (> sc bestSc)
            (setq bestSc sc bestKw kwU)
          )
        )
      )
    )
  )
  (list bestSc bestKw)
)

;; _R2L:ScoreMaterialHints - Evaluates render materials (highest priority), root block names,
;; nested block names, and entity layer names for a given R-MAT-* target layer.
;; Returns (list totalBoost matchedKw sourceKind)
(defun _R2L:ScoreMaterialHints (keywords matNames rootBlks subBlks layNames /
                                mRes rRes sRes lRes bestSc bestKw srcKind)
  (setq mRes    (_R2L:ScoreHintNameList matNames keywords 1.45)
        rRes    (_R2L:ScoreHintNameList rootBlks keywords 1.35)
        sRes    (_R2L:ScoreHintNameList subBlks  keywords 1.00)
        lRes    (_R2L:ScoreHintNameList layNames keywords 0.85)
        bestSc  0.0
        bestKw  nil
        srcKind nil)
  (if (> (nth 0 mRes) bestSc)
    (setq bestSc (nth 0 mRes) bestKw (nth 1 mRes) srcKind "Mat")
  )
  (if (> (nth 0 rRes) bestSc)
    (setq bestSc (nth 0 rRes) bestKw (nth 1 rRes) srcKind "Block")
  )
  (if (> (nth 0 sRes) bestSc)
    (setq bestSc (nth 0 sRes) bestKw (nth 1 sRes) srcKind "Block")
  )
  (if (> (nth 0 lRes) bestSc)
    (setq bestSc (nth 0 lRes) bestKw (nth 1 lRes) srcKind "Layer")
  )
  (list bestSc bestKw srcKind)
)

;; _R2L:MatchRgbToRealisticDb - Hybrid adaptive matcher comparing rgbInt + render materials +
;; root/nested block and layer hints against Db_RealisticLayers.lsp ONLY.
;; Returns (list matchedSwatchNormRow effectiveScore colorDist matchTag)
(defun _R2L:MatchRgbToRealisticDb (rgbInt rootBlks subBlks layNames matNames /
                                   swatches hints comps lab hsv
                                   bestRow bestScore bestColorDist bestTag
                                   hintCache hRow hKey hPen hKws hEval
                                   sw swRow swLab swHsv swNameU hEntry pen
                                   cDist boost effScore confPct tag)
  (setq swatches (_R2L:GetRealisticSwatches)
        hints    (_R2L:GetRealisticHints)
        comps    (_R2L:RgbIntToComponents rgbInt)
        lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
        hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
        hintCache nil
        bestRow   nil
        bestScore 1e9
        bestColorDist 1e9
        bestTag   "[Auto: RGB]")

  ;; Pre-evaluate hint scores once per material family
  (foreach hRow hints
    (setq hKey  (strcase (nth 0 hRow))
          hPen  (float (nth 1 hRow))
          hKws  (nth 2 hRow)
          hEval (_R2L:ScoreMaterialHints hKws matNames rootBlks subBlks layNames)
          hintCache (cons (list hKey hPen (nth 0 hEval) (nth 1 hEval) (nth 2 hEval)) hintCache))
  )

  (foreach sw swatches
    (setq swRow   (nth 0 sw)
          swLab   (nth 1 sw)
          swHsv   (nth 2 sw)
          swNameU (nth 3 sw)
          cDist   (_R2L:PerceptualColorDist lab hsv swLab swHsv)
          hEntry  (assoc swNameU hintCache)
          pen     (if hEntry (nth 1 hEntry) 3.0)
          boost   (if (and hEntry (> (nth 2 hEntry) 0.0))
                    (if (and (< (nth 3 lab) 5.0) (> (nth 0 lab) 92.0))
                      ;; Uncolored default white (e.g. ACI 7): let explicit material block name guide it strongly
                      (min 85.0 (* 0.65 (nth 2 hEntry)))
                      ;; Colored entity: break material ties cleanly without overriding incompatible colors in multi-material assemblies
                      (min 30.0 (* 0.25 (nth 2 hEntry)))
                    )
                    0.0))
    ;; Exact existing R-MAT-* layer name lock-in (prevents ACI Db_Layers layers from drifting by color)
    (if (vl-some '(lambda (ln) (wcmatch (strcase ln) (strcat swNameU "*"))) layNames)
      (setq boost (max boost 90.0))
    )
    ;; When block/layer explicitly names the material, remove niche tie-break penalty and apply boost
    (setq effScore (if (> boost 0.0) (- cDist boost) (+ cDist pen)))
    (if (< effScore bestScore)
      (progn
        (setq bestScore     effScore
              bestColorDist cDist
              bestRow       swRow)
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
  (list bestRow bestScore bestColorDist bestTag)
)

;; _R2L:AllocateAdaptiveLayerName - Returns exact Db_Layers.lsp baseName if unused,
;; else baseName-02, baseName-03, ... (guaranteed unique against usedNamesU).
(defun _R2L:AllocateAdaptiveLayerName (baseName usedNamesU / baseU idx cand)
  (setq baseU (strcase baseName))
  (if (not (member baseU usedNamesU))
    baseName
    (progn
      (setq idx 2 cand nil)
      (while (null cand)
        (setq cand (strcat baseName "-" (if (< idx 10) (strcat "0" (itoa idx)) (itoa idx))))
        (if (member (strcase cand) usedNamesU)
          (setq cand nil idx (1+ idx))
        )
      )
      cand
    )
  )
)

;; _R2L:EscapeLispString - Escapes backslashes and quotes for clean LISP row text output
(defun _R2L:EscapeLispString (s / i len ch out)
  (if (not (and s (= (type s) 'STR)))
    ""
    (progn
      (setq i 1 len (strlen s) out "")
      (while (<= i len)
        (setq ch (substr s i 1))
        (cond
          ((= ch "\\") (setq out (strcat out "\\\\")))
          ((= ch "\"") (setq out (strcat out "\\\"")))
          (T           (setq out (strcat out ch)))
        )
        (setq i (1+ i))
      )
      out
    )
  )
)

;; _R2L:RowToLispLine - Formats a normalized 13-element row spec into a clean 12-col LISP row
(defun _R2L:RowToLispLine (row / lName lAci rgbStr lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc)
  (setq lName   (nth 0 row)
        lAci    (nth 1 row)
        rgbStr  (nth 2 row)
        lType   (nth 4 row)
        lWt     (nth 5 row)
        lPlot   (nth 6 row)
        lHatch  (nth 7 row)
        lHScale (nth 8 row)
        lHRot   (nth 9 row)
        lTrans  (nth 10 row)
        lLocked (nth 11 row)
        lDesc   (if (nth 12 row) (nth 12 row) ""))
  (strcat "  ("
          (_R2L:PadRight (strcat "\"" (_R2L:EscapeLispString lName) "\"") 24) " "
          (_R2L:PadRight (itoa lAci) 3) " "
          (_R2L:PadRight (strcat "\"" rgbStr "\"") 14) " "
          (_R2L:PadRight (strcat "\"" (_R2L:EscapeLispString lType) "\"") 13) " "
          (_R2L:PadRight (itoa lWt) 3) " "
          (_R2L:PadRight (if lPlot "T" "nil") 4) " "
          (_R2L:PadRight (strcat "\"" (_R2L:EscapeLispString lHatch) "\"") 11) " "
          (_R2L:PadRight (_R2L:FormatNumCompact lHScale 2) 4) " "
          (_R2L:PadRight (_R2L:FormatNumCompact lHRot 1) 4) " "
          (_R2L:PadRight (itoa lTrans) 3) " "
          (_R2L:PadRight (if lLocked "T" "nil") 4) " "
          "\"" (_R2L:EscapeLispString lDesc) "\")")
)

;; _R2L:AppendRowsToRawText - Appends generated rows cleanly to rawText under
;; ";; Auto-Matched Realistic Materials", preserving all existing lines & settings.
(defun _R2L:AppendRowsToRawText (rawText genRows / baseTrim hasHdr outLines r)
  (if (null genRows)
    (if rawText rawText "")
    (progn
      (setq baseTrim (vl-string-right-trim " \t\r\n" (if (and rawText (= (type rawText) 'STR)) rawText ""))
            hasHdr   (and (> (strlen baseTrim) 0)
                          (vl-string-search "AUTO-MATCHED REALISTIC MATERIALS" (strcase baseTrim)))
            outLines nil)
      (if (not hasHdr)
        (setq outLines (cons ";; Auto-Matched Realistic Materials" outLines))
      )
      (foreach r genRows
        (setq outLines (cons (_R2L:RowToLispLine r) outLines))
      )
      (setq outLines (reverse outLines))
      (if (> (strlen baseTrim) 0)
        (strcat baseTrim "\n\n" (_R2L:JoinStrings "\n" outLines))
        (_R2L:JoinStrings "\n" outLines)
      )
    )
  )
)

;; _R2L:AppendRowsToEntries - Appends generated rows to an existing parsed entries list
;; under a single "Auto-Matched Realistic Materials" heading.
(defun _R2L:AppendRowsToEntries (entries genRows / hasHdr res r)
  (if (null genRows)
    entries
    (progn
      (setq hasHdr nil)
      (foreach item entries
        (if (and (eq (car item) 'HEADING)
                 (= (strcase (cdr item)) "AUTO-MATCHED REALISTIC MATERIALS"))
          (setq hasHdr T)
        )
      )
      (setq res (if entries entries nil))
      (if (not hasHdr)
        (setq res (append res (list (cons 'HEADING "Auto-Matched Realistic Materials"))))
      )
      (foreach r genRows
        (setq res (append res (list (cons 'ROW r))))
      )
      res
    )
  )
)

;; _R2L:AddUniqueStr - Prepends s to lst (case-insensitive dedup, skips generic names)
(defun _R2L:AddUniqueHintStr (s lst / tr u)
  (if (and s (= (type s) 'STR) (> (strlen (setq tr (vl-string-trim " \t" s))) 0))
    (progn
      (setq u (strcase tr))
      (if (or (= u "0") (= u "DEFPOINTS") (wcmatch u "`*U*,`*D*,`*X*,A2D_V_*,A2D-*")
              (vl-some '(lambda (x) (= (strcase x) u)) lst))
        lst
        (cons tr lst)
      )
    )
    lst
  )
)

;; _R2L:BaseMaterialKey - Strips trailing numeric collision suffix (-02, -03, -12, ...)
;; so R-MAT-WOOD-SOLID-02 and R-MAT-WOOD-SOLID share the same base material family.
(defun _R2L:BaseMaterialKey (layName / s len i dashPos suffix allDigits j ch)
  (setq s (vl-string-trim " \t" (if (and layName (= (type layName) 'STR)) layName "")))
  (setq len (strlen s) dashPos nil i len)
  (while (and (> i 1) (null dashPos))
    (if (= (substr s i 1) "-")
      (setq dashPos i)
    )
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

;; _R2L:PrecomputeLookupLabs - Builds precomputed CIE Lab/HSV table for fast fuzzy lookup:
;;   (list (list rgbInt row lab hsv) ...)
(defun _R2L:PrecomputeLookupLabs (uniqueRows / out r rgbInt comps lab hsv)
  (setq out nil)
  (foreach r uniqueRows
    (setq rgbInt (nth 3 r)
          comps  (_R2L:RgbIntToComponents rgbInt)
          lab    (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
          hsv    (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
          out    (cons (list rgbInt r lab hsv) out))
  )
  (reverse out)
)

;; _R2L:LookupRowWithTolerance - Fast exact RGB match first, then perceptual CIE Lab snap
;; within rgbTol (0 = exact only). Returns matched normalized row spec or nil.
(defun _R2L:LookupRowWithTolerance (origRgb exactLookup labLookup rgbTol /
                                    hit comps lab hsv bestRow bestDist entry d)
  (if (null origRgb)
    nil
    (if (setq hit (assoc origRgb exactLookup))
      (cdr hit)
      (if (and (numberp rgbTol) (> rgbTol 0) labLookup)
        (progn
          (setq comps    (_R2L:RgbIntToComponents origRgb)
                lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
                bestRow  nil
                bestDist (+ (float rgbTol) 1e-6))
          (foreach entry labLookup
            (setq d (_R2L:PerceptualColorDist lab hsv (nth 2 entry) (nth 3 entry)))
            (if (< d bestDist)
              (setq bestDist d bestRow (nth 1 entry))
            )
          )
          bestRow
        )
        nil
      )
    )
  )
)

;; _R2L:StripMergedSuffix - Removes any prior "(+N merged)" tag from a description string
(defun _R2L:StripMergedSuffix (desc / pos)
  (if (and desc (= (type desc) 'STR))
    (progn
      (setq pos (vl-string-search " (+" desc))
      (if (and pos (vl-string-search " merged)" desc pos))
        (vl-string-right-trim " \t" (substr desc 1 pos))
        desc
      )
    )
    ""
  )
)

;; _R2L:MergeEntriesByTolerance - Material-safe perceptual RGB merger for R2L/A2R2L/A2B.
;; Merges closest RGB rows ONLY within the same base material family (_R2L:BaseMaterialKey)
;; when CIE Lab perceptual distance <= rgbTol, re-numbers surviving collision suffixes cleanly
;; (-02, -03, ...), and drops emptied category headings.
;; Returns (list mergedEntries mergedCount)
(defun _R2L:MergeEntriesByTolerance (entries rgbTol /
                                     tolF familyClusters keptOrder mergedCount nextRepId repId
                                     item row lName baseName baseKey rgbInt comps lab hsv
                                     famHit reps bestIdx bestDist idx rep d
                                     updatedReps newRep
                                     usedNamesU finalEntries outItems
                                     repRow mCnt newName baseDesc newDesc newRow
                                     pendingHdr)
  (if (or (null entries) (null rgbTol) (not (numberp rgbTol)) (<= rgbTol 0))
    (list entries 0)
    (progn
      (setq tolF           (float rgbTol)
            familyClusters nil   ;; alist: (baseKey . ((repId row lab hsv mergedCnt baseName) ...))
            keptOrder      nil   ;; ordered stream of ('HEADING . str) or ('REP . (baseKey . repId))
            mergedCount    0
            nextRepId      0)

      ;; Pass 1: greedy representative clustering within each base material family
      (foreach item entries
        (if (eq (car item) 'HEADING)
          (setq keptOrder (cons item keptOrder))
          (progn
            (setq row      (if (eq (car item) 'ROW) (cdr item) item)
                  lName    (nth 0 row)
                  baseName (_R2L:BaseMaterialKey lName)
                  baseKey  (strcase baseName)
                  rgbInt   (nth 3 row)
                  comps    (_R2L:RgbIntToComponents rgbInt)
                  lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  famHit   (assoc baseKey familyClusters)
                  reps     (if famHit (cdr famHit) nil)
                  bestIdx  nil
                  bestDist (+ tolF 1e-6)
                  idx      0)
            (foreach rep reps
              (setq d (_R2L:PerceptualColorDist lab hsv (nth 2 rep) (nth 3 rep)))
              (if (< d bestDist)
                (setq bestDist d bestIdx idx)
              )
              (setq idx (1+ idx))
            )
            (if bestIdx
              (progn
                ;; Absorb into closest representative in this material family
                (setq mergedCount (1+ mergedCount)
                      idx         0
                      updatedReps nil)
                (foreach rep reps
                  (if (= idx bestIdx)
                    (setq updatedReps
                      (cons (list (nth 0 rep) (nth 1 rep) (nth 2 rep) (nth 3 rep)
                                  (1+ (nth 4 rep)) (nth 5 rep))
                            updatedReps))
                    (setq updatedReps (cons rep updatedReps))
                  )
                  (setq idx (1+ idx))
                )
                (setq familyClusters
                  (subst (cons baseKey (reverse updatedReps)) famHit familyClusters))
              )
              (progn
                ;; Start a new representative cluster in this material family
                (setq nextRepId (1+ nextRepId)
                      newRep    (list nextRepId row lab hsv 0 baseName))
                (if famHit
                  (setq familyClusters
                    (subst (cons baseKey (append reps (list newRep))) famHit familyClusters))
                  (setq familyClusters
                    (cons (cons baseKey (list newRep)) familyClusters))
                )
                (setq keptOrder (cons (cons 'REP (cons baseKey nextRepId)) keptOrder))
              )
            )
          )
        )
      )

      ;; Pass 2: rebuild entries with clean sequential re-numbering & "(+N merged)" tags
      (setq keptOrder  (reverse keptOrder)
            usedNamesU nil
            outItems   nil)
      (foreach item keptOrder
        (if (eq (car item) 'HEADING)
          (setq outItems (cons item outItems))
          (progn
            (setq baseKey (car (cdr item))
                  repId   (cdr (cdr item))
                  famHit  (assoc baseKey familyClusters)
                  rep     (if famHit (assoc repId (cdr famHit)) nil))
            (if rep
              (progn
                (setq repRow   (nth 1 rep)
                      mCnt     (nth 4 rep)
                      baseName (nth 5 rep)
                      newName  (if (= (strcase (nth 0 repRow)) (strcase baseName))
                                 (if (not (member (strcase baseName) usedNamesU))
                                   baseName
                                   (_R2L:AllocateAdaptiveLayerName baseName usedNamesU))
                                 (_R2L:AllocateAdaptiveLayerName baseName usedNamesU))
                      usedNamesU (cons (strcase newName) usedNamesU)
                      baseDesc (_R2L:StripMergedSuffix (nth 12 repRow))
                      newDesc  (if (> mCnt 0)
                                 (strcat baseDesc (if (> (strlen baseDesc) 0) " " "")
                                         "(+" (itoa mCnt) " merged)")
                                 baseDesc)
                      newRow   (list newName
                                     (nth 1 repRow) (nth 2 repRow) (nth 3 repRow)
                                     (nth 4 repRow) (nth 5 repRow) (nth 6 repRow)
                                     (nth 7 repRow) (nth 8 repRow) (nth 9 repRow)
                                     (nth 10 repRow) (nth 11 repRow) newDesc)
                      outItems (cons (cons 'ROW newRow) outItems))
              )
            )
          )
        )
      )
      (setq outItems (reverse outItems))

      ;; Pass 3: drop any heading that has no rows immediately following it
      (setq finalEntries nil pendingHdr nil)
      (foreach item outItems
        (if (eq (car item) 'HEADING)
          (setq pendingHdr item)
          (progn
            (if pendingHdr
              (setq finalEntries (cons pendingHdr finalEntries)
                    pendingHdr   nil)
            )
            (setq finalEntries (cons item finalEntries))
          )
        )
      )
      (list (reverse finalEntries) mergedCount)
    )
  )
)

;; _R2L:EntriesToRawText - Serializes ordered entries (headings + rows) into clean LISP text
(defun _R2L:EntriesToRawText (entries / lines prevKind item)
  (setq lines nil prevKind nil)
  (foreach item entries
    (if (eq (car item) 'HEADING)
      (progn
        (if (eq prevKind 'ROW) (setq lines (cons "" lines)))
        (setq lines    (cons (strcat ";; " (cdr item)) lines)
              prevKind 'HEADING)
      )
      (setq lines    (cons (_R2L:RowToLispLine (if (eq (car item) 'ROW) (cdr item) item)) lines)
            prevKind 'ROW)
    )
  )
  (_R2L:JoinStrings "\n" (reverse lines))
)

;; _R2L:Collect3DHintMap - Lightweight read-only walk of 3D assembly entities returning:
;;   ((rgbInt . (list rootBlks subBlks layNames matNames)) ...)
;; Handles reused sub-blocks with distinct parent ByBlock / Layer-"0" colors + Render Materials!
(defun _R2L:Collect3DHintMap (doc entList / layCache matLayCache visited hintMap
                                            _RecordHint _WalkEnt _WalkBlk item en)
  (setq layCache nil matLayCache nil visited nil hintMap nil)

  (defun _RecordHint (rgbInt rootBlk subBlks layName matName / hit prev rL sL lL mL)
    (if (and rgbInt (numberp rgbInt))
      (progn
        (setq hit (assoc rgbInt hintMap))
        (if hit
          (progn
            (setq prev (cdr hit)
                  rL   (if rootBlk (_R2L:AddUniqueHintStr rootBlk (nth 0 prev)) (nth 0 prev))
                  sL   (nth 1 prev)
                  lL   (_R2L:AddUniqueHintStr layName (nth 2 prev))
                  mL   (if matName (_R2L:AddUniqueHintStr matName (nth 3 prev)) (nth 3 prev)))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq hintMap (subst (cons rgbInt (list rL sL lL mL)) hit hintMap))
          )
          (progn
            (setq rL (if rootBlk (_R2L:AddUniqueHintStr rootBlk nil) nil)
                  sL nil
                  lL (_R2L:AddUniqueHintStr layName nil)
                  mL (if matName (_R2L:AddUniqueHintStr matName nil) nil))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq hintMap (cons (cons rgbInt (list rL sL lL mL)) hintMap))
          )
        )
      )
    )
  )

  (defun _WalkEnt (e rootBlk subBlks parentCol parentLayCol parentMat blkStack /
                   ed tp layName bNm vObj effNm useNm insColRes insCol insLayRes insLay
                   matRes entMat effMat colRes colSpec)
    (if (and e (= (type e) 'ENAME) (setq ed (entget e)))
      (progn
        (setq tp      (cdr (assoc 0 ed))
              layName (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
        (cond
          ((= tp "INSERT")
           (setq insColRes   (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                 insCol      (nth 0 insColRes)
                 layCache    (nth 1 insColRes)
                 insLayRes   (_R2L:GetLayerEffectiveColor doc layName layCache)
                 insLay      (nth 0 insLayRes)
                 layCache    (nth 1 insLayRes)
                 matRes      (_R2L:GetEntityMaterialHint e layName matLayCache)
                 entMat      (nth 0 matRes)
                 matLayCache (nth 1 matRes)
                 effMat      (if entMat entMat parentMat)
                 bNm         (cdr (assoc 2 ed))
                 effNm       nil
                 vObj        (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
           (if (and vObj (not (vl-catch-all-error-p vObj))
                    (vlax-property-available-p vObj 'EffectiveName))
             (progn
               (setq effNm (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
               (if (vl-catch-all-error-p effNm) (setq effNm nil))
             )
           )
           (setq useNm (if (and effNm (> (strlen effNm) 0)) effNm bNm))
           (if useNm
             (_WalkBlk useNm
                       (if rootBlk rootBlk useNm)
                       (if rootBlk (cons useNm subBlks) subBlks)
                       insCol
                       (if (= (strcase layName) "0") parentLayCol insLay)
                       effMat
                       blkStack)
           )
           (if (and bNm useNm (/= (strcase bNm) (strcase useNm)))
             (_WalkBlk bNm
                       (if rootBlk rootBlk useNm)
                       (if rootBlk (cons bNm subBlks) subBlks)
                       insCol
                       (if (= (strcase layName) "0") parentLayCol insLay)
                       effMat
                       blkStack)
           ))
          ((and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB")))
                (not (_R2L:IsIgnoredDraftingLayerP layName T)))
           (setq colRes      (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                 colSpec     (nth 0 colRes)
                 layCache    (nth 1 colRes)
                 matRes      (_R2L:GetEntityMaterialHint e layName matLayCache)
                 entMat      (nth 0 matRes)
                 matLayCache (nth 1 matRes)
                 effMat      (if entMat entMat parentMat))
           (if (and colSpec (nth 1 colSpec))
             (_RecordHint (nth 1 colSpec) rootBlk subBlks layName effMat)
           ))
        )
      )
    )
  )

  (defun _WalkBlk (bName rootBlk subBlks parentCol parentLayCol parentMat blkStack /
                   bU key bEnt subEnt)
    (if (and bName (= (type bName) 'STR) (> (strlen bName) 0))
      (progn
        (setq bU (strcase bName))
        (if (not (member bU blkStack))
          (progn
            (setq key (strcat bU "|" (strcase (if rootBlk rootBlk "")) "|"
                              (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-") "|"
                              (if (and parentLayCol (nth 1 parentLayCol)) (itoa (nth 1 parentLayCol)) "-") "|"
                              (strcase (if parentMat parentMat ""))))
            (if (not (member key visited))
              (progn
                (setq visited (cons key visited)
                      bEnt    (tblobjname "BLOCK" bName))
                (if bEnt
                  (progn
                    (setq subEnt (entnext bEnt))
                    (while subEnt
                      (_WalkEnt subEnt rootBlk subBlks parentCol parentLayCol parentMat (cons bU blkStack))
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
      ((= (type item) 'ENAME)
       (_WalkEnt item nil nil nil nil nil nil))
      ((and (= (type item) 'VLA-OBJECT) (not (vl-catch-all-error-p item)))
       (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list item)))
       (if (and en (not (vl-catch-all-error-p en)))
         (_WalkEnt en nil nil nil nil nil nil)
       ))
    )
  )
  hintMap
)

;; _R2L:ScanEntitiesForMissingRgbs - Scans selection set OR list of ENAMEs/VLA-OBJECTs
;; for ANY effective RGB (including ByBlock, ByLayer TrueColor, ColorBook, and ACI->RGB)
;; not yet matched by existingLookup (optionally within rgbTol), adaptively matches each
;; against Db_RealisticLayers.lsp using CIE Lab/HSV + Render Material + root/nested block
;; & layer name hints, safely stamps ACI solids/INSERTs with their resolved TrueColor RGB,
;; and returns: (list generatedRows aciStampedCount scannedCount)
(defun _R2L:ScanEntitiesForMissingRgbs (doc entsOrSS existingLookup existingNamesU
                                        includeBlocksP stampAciSolidsP skipA2dViewsP extraHintMap /
                                        blocks layCache matLayCache visited unmappedMap aciStampQueue
                                        scannedCount aciStampedCount entList idx item en
                                        usedNamesU candidates generatedRows rec rgbInt
                                        rBlks sBlks lNms mNms exH matchRes swRow tag baseName
                                        allocName newDesc rgbStr newRow
                                        stampLocked qPair qEnt qRgb qEd qLay qObj
                                        _RecordUnmapped _WalkEnt _WalkBlk)
  (setq blocks          (if (and doc (not (vl-catch-all-error-p doc)))
                          (vl-catch-all-apply 'vla-get-Blocks (list doc)))
        layCache        nil
        matLayCache     nil
        visited         nil
        unmappedMap     nil
        aciStampQueue   nil
        scannedCount    0
        aciStampedCount 0
        entList         nil)

  ;; Normalize selection set or list into entList of ENAMEs
  (cond
    ((= (type entsOrSS) 'PICKSET)
     (setq idx 0)
     (while (< idx (sslength entsOrSS))
       (setq entList (cons (ssname entsOrSS idx) entList)
             idx     (1+ idx))
     )
     (setq entList (reverse entList)))
    ((listp entsOrSS)
     (foreach item entsOrSS
       (cond
         ((= (type item) 'ENAME)
          (setq entList (cons item entList)))
         ((and (= (type item) 'VLA-OBJECT) (not (vl-catch-all-error-p item)))
          (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list item)))
          (if (and en (not (vl-catch-all-error-p en)))
            (setq entList (cons en entList))
          ))
       )
     )
     (setq entList (reverse entList)))
  )

  (defun _RecordUnmapped (rgbInt rootBlk subBlks layName matName / hit prev cnt rL sL lL mL)
    (if (and rgbInt (numberp rgbInt) (not (assoc rgbInt existingLookup)))
      (progn
        (setq hit (assoc rgbInt unmappedMap))
        (if hit
          (progn
            (setq prev (cdr hit)
                  cnt  (1+ (nth 0 prev))
                  rL   (if rootBlk (_R2L:AddUniqueHintStr rootBlk (nth 1 prev)) (nth 1 prev))
                  sL   (nth 2 prev)
                  lL   (_R2L:AddUniqueHintStr layName (nth 3 prev))
                  mL   (if matName (_R2L:AddUniqueHintStr matName (nth 4 prev)) (nth 4 prev)))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq unmappedMap (subst (cons rgbInt (list cnt rL sL lL mL)) hit unmappedMap))
          )
          (progn
            (setq rL (if rootBlk (_R2L:AddUniqueHintStr rootBlk nil) nil)
                  sL nil
                  lL (_R2L:AddUniqueHintStr layName nil)
                  mL (if matName (_R2L:AddUniqueHintStr matName nil) nil))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq unmappedMap (cons (cons rgbInt (list 1 rL sL lL mL)) unmappedMap))
          )
        )
      )
    )
  )

  (defun _WalkEnt (e rootBlk subBlks parentCol parentLayCol parentMat parentInsEnt
                   inEditableBlkP blkStack /
                   ed tp layName bNm vObj effNm useNm insColRes insCol insLayRes insLay
                   matRes entMat effMat colRes colSpec colKind rgbInt inheritedP stampTarget)
    (if (and e (= (type e) 'ENAME) (setq ed (entget e)))
      (progn
        (setq tp      (cdr (assoc 0 ed))
              layName (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
        (cond
          ((= tp "INSERT")
           (if includeBlocksP
             (progn
               (setq insColRes   (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                     insCol      (nth 0 insColRes)
                     layCache    (nth 1 insColRes)
                     insLayRes   (_R2L:GetLayerEffectiveColor doc layName layCache)
                     insLay      (nth 0 insLayRes)
                     layCache    (nth 1 insLayRes)
                     matRes      (_R2L:GetEntityMaterialHint e layName matLayCache)
                     entMat      (nth 0 matRes)
                     matLayCache (nth 1 matRes)
                     effMat      (if entMat entMat parentMat)
                     bNm         (cdr (assoc 2 ed))
                     effNm       nil
                     vObj        (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
               (if (and vObj (not (vl-catch-all-error-p vObj))
                        (vlax-property-available-p vObj 'EffectiveName))
                 (progn
                   (setq effNm (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                   (if (vl-catch-all-error-p effNm) (setq effNm nil))
                 )
               )
               (setq useNm (if (and effNm (> (strlen effNm) 0)) effNm bNm))
               (if useNm
                 (_WalkBlk useNm
                           (if rootBlk rootBlk useNm)
                           (if rootBlk (cons useNm subBlks) subBlks)
                           insCol
                           (if (= (strcase layName) "0") parentLayCol insLay)
                           effMat
                           e
                           blkStack)
               )
               (if (and bNm useNm (/= (strcase bNm) (strcase useNm)))
                 (_WalkBlk bNm
                           (if rootBlk rootBlk useNm)
                           (if rootBlk (cons bNm subBlks) subBlks)
                           insCol
                           (if (= (strcase layName) "0") parentLayCol insLay)
                           effMat
                           e
                           blkStack)
               )
             )
           ))
          ((and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB")))
                (not (and (= tp "HATCH") (_R2L:GetGenHatchXData e)))
                (not (_R2L:IsIgnoredDraftingLayerP layName skipA2dViewsP)))
           (setq scannedCount (1+ scannedCount)
                 colRes       (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                 colSpec      (nth 0 colRes)
                 layCache     (nth 1 colRes)
                 matRes       (_R2L:GetEntityMaterialHint e layName matLayCache)
                 entMat       (nth 0 matRes)
                 matLayCache  (nth 1 matRes)
                 effMat       (if entMat entMat parentMat))
           (if colSpec
             (progn
               (setq colKind    (nth 0 colSpec)
                     rgbInt     (nth 1 colSpec)
                     inheritedP (nth 3 colSpec))
               (if (and stampAciSolidsP (eq colKind 'ACI) rgbInt)
                 (progn
                   ;; If inherited via ByBlock / Layer-0 from a parent INSERT, stamp the parent INSERT
                   ;; so shared block definitions keep their multi-instance color independence!
                   (setq stampTarget (if (and inheritedP parentInsEnt) parentInsEnt (if inEditableBlkP e nil)))
                   (if (and stampTarget (not (assoc stampTarget aciStampQueue)))
                     (setq aciStampQueue (cons (cons stampTarget rgbInt) aciStampQueue))
                   )
                 )
               )
               (_RecordUnmapped rgbInt rootBlk subBlks layName effMat)
             )
           ))
        )
      )
    )
  )

  (defun _WalkBlk (bName rootBlk subBlks parentCol parentLayCol parentMat parentInsEnt blkStack /
                   bU key blkDef bEnt subEnt editableP)
    (if (and bName (= (type bName) 'STR) (> (strlen bName) 0))
      (progn
        (setq bU (strcase bName))
        (if (not (member bU blkStack))
          (progn
            (setq key (strcat bU "|" (strcase (if rootBlk rootBlk "")) "|"
                              (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-") "|"
                              (if (and parentLayCol (nth 1 parentLayCol)) (itoa (nth 1 parentLayCol)) "-") "|"
                              (strcase (if parentMat parentMat ""))))
            (if (not (member key visited))
              (progn
                (setq visited   (cons key visited)
                      blkDef    (if (and blocks (not (vl-catch-all-error-p blocks)))
                                  (vl-catch-all-apply 'vla-Item (list blocks bName)))
                      editableP (_R2L:IsEditableBlockDefP blkDef)
                      bEnt      (tblobjname "BLOCK" bName))
                (if bEnt
                  (progn
                    (setq subEnt (entnext bEnt))
                    (while subEnt
                      (_WalkEnt subEnt rootBlk subBlks parentCol parentLayCol parentMat
                                parentInsEnt editableP (cons bU blkStack))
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

  (foreach en entList
    (_WalkEnt en nil nil nil nil nil nil T nil)
  )

  ;; Stamp ACI entities/solids (or parent INSERTs for ByBlock) with their resolved AutoCAD TrueColor RGB
  (if (and stampAciSolidsP aciStampQueue doc (not (vl-catch-all-error-p doc)))
    (progn
      (setq stampLocked nil)
      (if (fboundp 'a2d:undo-start)
        (a2d:undo-start doc)
        (vl-catch-all-apply 'vla-StartUndoMark (list doc))
      )
      (foreach qPair (reverse aciStampQueue)
        (setq qEnt (car qPair)
              qRgb (cdr qPair)
              qEd  (if qEnt (entget qEnt) nil)
              qLay (if qEd (cdr (assoc 8 qEd)) nil))
        (if (and qEd (null (assoc 420 qEd)))
          (progn
            (if (and qLay (_R2L:EnsureLayerUnlocked doc qLay)
                     (not (member (strcase qLay) (mapcar 'strcase stampLocked))))
              (setq stampLocked (cons qLay stampLocked))
            )
            (setq qObj (vl-catch-all-apply 'vlax-ename->vla-object (list qEnt)))
            (if (and qObj (not (vl-catch-all-error-p qObj))
                     (_R2L:SetEntityColorRgb qObj qRgb))
              (setq aciStampedCount (1+ aciStampedCount))
            )
          )
        )
      )
      (if stampLocked
        (_R2L:SetLayersLocked doc stampLocked)
      )
      (if (fboundp 'a2d:undo-end)
        (a2d:undo-end doc)
        (vl-catch-all-apply 'vla-EndUndoMark (list doc))
      )
    )
  )

  ;; Match every unmapped RGB against Db_RealisticLayers.lsp
  (setq candidates nil)
  (foreach rec unmappedMap
    (setq rgbInt (car rec)
          rBlks  (nth 1 (cdr rec))
          sBlks  (nth 2 (cdr rec))
          lNms   (nth 3 (cdr rec))
          mNms   (nth 4 (cdr rec)))
    ;; Merge any 3D assembly source hints (used by A2B on flattened 2D views)
    (if (and extraHintMap (setq exH (assoc rgbInt extraHintMap)))
      (progn
        (foreach x (nth 0 (cdr exH)) (setq rBlks (_R2L:AddUniqueHintStr x rBlks)))
        (foreach x (nth 1 (cdr exH)) (setq sBlks (_R2L:AddUniqueHintStr x sBlks)))
        (foreach x (nth 2 (cdr exH)) (setq lNms  (_R2L:AddUniqueHintStr x lNms)))
        (foreach x (nth 3 (cdr exH)) (setq mNms  (_R2L:AddUniqueHintStr x mNms)))
      )
    )
    (setq matchRes (_R2L:MatchRgbToRealisticDb rgbInt rBlks sBlks lNms mNms)
          swRow    (nth 0 matchRes)
          tag      (nth 3 matchRes))
    (if swRow
      (setq candidates
        (cons (list (nth 0 swRow) rgbInt swRow tag (nth 0 (cdr rec))) candidates))
    )
  )

  ;; Sort deterministically by matched base Db_Layers name, then highest entity count, then RGB
  (setq candidates
    (vl-sort candidates
      '(lambda (a b)
         (cond
           ((/= (strcase (nth 0 a)) (strcase (nth 0 b)))
            (< (strcase (nth 0 a)) (strcase (nth 0 b))))
           ((/= (nth 4 a) (nth 4 b))
            (> (nth 4 a) (nth 4 b)))
           (T (< (nth 1 a) (nth 1 b)))))))

  ;; Allocate collision-free R-MAT-* / R-MAT-*-02 names and construct normalized 13-elem rows
  (setq usedNamesU    (mapcar 'strcase existingNamesU)
        generatedRows nil)
  (foreach rec candidates
    (setq baseName  (nth 0 rec)
          rgbInt    (nth 1 rec)
          swRow     (nth 2 rec)
          tag       (nth 3 rec)
          allocName (_R2L:AllocateAdaptiveLayerName baseName usedNamesU)
          usedNamesU (cons (strcase allocName) usedNamesU)
          rgbStr    (_R2L:RgbIntToString rgbInt)
          newDesc   (strcat (if (and (nth 12 swRow) (> (strlen (nth 12 swRow)) 0))
                              (strcat (nth 12 swRow) " ")
                              "")
                            tag)
          newRow    (list allocName
                          (nth 1 swRow)   ;; AutoCAD ACI from Db_RealisticLayers / Db_Layers
                          rgbStr          ;; Exact scanned entity RGB
                          rgbInt          ;; Exact 24-bit RGB integer
                          (nth 4 swRow)   ;; Linetype
                          (nth 5 swRow)   ;; Lineweight
                          (nth 6 swRow)   ;; Plot
                          (nth 7 swRow)   ;; Hatch pattern
                          (nth 8 swRow)   ;; Hatch scale
                          (nth 9 swRow)   ;; Hatch rotation
                          (nth 10 swRow)  ;; Transparency
                          (nth 11 swRow)  ;; Locked
                          newDesc))
    (setq generatedRows (cons newRow generatedRows))
  )

  (list (reverse generatedRows) aciStampedCount scannedCount)
)

;; _R2L:FilterRowsBeyondTol - Drops generated rows whose RGB is already snapped within rgbTol
;; of an existing table row (avoids creating duplicate rows when RGB_TOLERANCE > 0).
(defun _R2L:FilterRowsBeyondTol (genRows existingLookup existingRows rgbTol / labLookup out r)
  (if (or (null genRows) (null rgbTol) (<= rgbTol 0) (null existingRows))
    genRows
    (progn
      (setq labLookup (_R2L:PrecomputeLookupLabs existingRows)
            out       nil)
      (foreach r genRows
        (if (null (_R2L:LookupRowWithTolerance (nth 3 r) existingLookup labLookup rgbTol))
          (setq out (cons r out))
        )
      )
      (reverse out)
    )
  )
)

;; _R2L:RunAutoFillScan - Unified Auto-Fill helper supporting PICKSET, flat entity list, or
;; ('DUAL ents3d ents2d) (used by A2R2L so BOTH 3D source + existing 2D views are scanned!).
;; Returns (list genRows aciStampedCount scannedCount)
(defun _R2L:RunAutoFillScan (doc scanTarget existingLookup existingRows existingNamesU
                             includeBlocksP stampAciSolidsP isStageP rgbTol /
                             ents3d ents2d res1 gen1 aci1 cnt1
                             combLookup combNamesU hint3d res2 gen2 cnt2 allGen)
  (cond
    ((and (listp scanTarget) (eq (car scanTarget) 'DUAL))
     (setq ents3d (nth 1 scanTarget)
           ents2d (nth 2 scanTarget)
           res1   (if ents3d
                    (_R2L:ScanEntitiesForMissingRgbs
                      doc ents3d existingLookup existingNamesU T stampAciSolidsP T nil)
                    (list nil 0 0))
           gen1   (nth 0 res1)
           aci1   (nth 1 res1)
           cnt1   (nth 2 res1)
           allGen gen1)
     (if ents2d
       (progn
         (setq combLookup existingLookup
               combNamesU existingNamesU)
         (foreach r gen1
           (setq combLookup (cons (cons (nth 3 r) r) combLookup)
                 combNamesU (cons (strcase (nth 0 r)) combNamesU))
         )
         (setq hint3d (if ents3d (_R2L:Collect3DHintMap doc ents3d) nil)
               res2   (_R2L:ScanEntitiesForMissingRgbs
                        doc ents2d combLookup combNamesU T nil nil hint3d)
               gen2   (nth 0 res2)
               cnt2   (nth 2 res2))
         (if gen2
           (setq allGen (append allGen gen2))
         )
         (setq cnt1 (+ cnt1 cnt2))
       )
     )
     (if (and rgbTol (> rgbTol 0))
       (setq allGen (_R2L:FilterRowsBeyondTol allGen existingLookup existingRows rgbTol))
     )
     (list allGen aci1 cnt1))
    (T
     (setq res1   (_R2L:ScanEntitiesForMissingRgbs
                    doc scanTarget existingLookup existingNamesU
                    includeBlocksP stampAciSolidsP isStageP nil)
           allGen (nth 0 res1))
     (if (and rgbTol (> rgbTol 0))
       (setq allGen (_R2L:FilterRowsBeyondTol allGen existingLookup existingRows rgbTol))
     )
     (list allGen (nth 1 res1) (nth 2 res1)))
  )
)

;;; --------------------------------------------------------------------------
;;; 3. DCL PREVIEW, PASTE & HATCH SETTINGS DIALOG (SELF-CONTAINED TEMP DCL)
;;; --------------------------------------------------------------------------

;; _R2L:WriteTempDcl - Writes temporary DCL dialog file for STANDALONE or STAGE mode
(defun _R2L:WriteTempDcl (mode / isStage dclPath fh titleLbl okLbl stepDesc btnRow)
  (setq isStage  (eq mode 'STAGE)
        dclPath  (_R2L:TrackTempFile (vl-filename-mktemp "r2l_ui_" nil ".dcl"))
        titleLbl (if isStage
                   "Auto2DProjector - RGB to Layer Staging Table (A2S / A2R2L)"
                   "RGB to Layer Sync & Reassignment (RGB2LAYER / R2L)")
        okLbl    (if isStage "Apply" "Run")
        stepDesc (if isStage
                   "Places an editable MText ([ R2L SETTINGS ] + 12-col table) on A2D-STAGE; A2B reads & applies it automatically."
                   "Step 1: Sync ALL layers | Step 2: Relayer ALL elements | Step 3: Create HATCHes from Section & Elevation REGIONs."))
  (setq btnRow
    (if isStage
      (list
        "    : button {"
        "      key = \"accept\";"
        (strcat "      label = \"" okLbl "\";")
        "      is_default = true;"
        "      width = 16;"
        "    }"
        "    : button {"
        "      key = \"btn_skip\";"
        "      label = \"Skip\";"
        "      width = 16;"
        "    }"
        "    : button {"
        "      key = \"cancel\";"
        "      label = \"Cancel\";"
        "      is_cancel = true;"
        "      width = 16;"
        "    }"
      )
      (list
        "    : button {"
        "      key = \"accept\";"
        (strcat "      label = \"" okLbl "\";")
        "      is_default = true;"
        "      width = 16;"
        "    }"
        "    : button {"
        "      key = \"cancel\";"
        "      label = \"Cancel\";"
        "      is_cancel = true;"
        "      width = 16;"
        "    }"
      )
    )
  )
  (if (and dclPath (setq fh (open dclPath "w")))
    (progn
      (foreach ln
        (append
          (list
            "r2l_dialog : dialog {"
            (strcat "  label = \"" titleLbl "\";")
            "  : text {"
            "    key = \"lbl_status\";"
            "    width = 106;"
            "  }"
            "  : boxed_column {"
            "    label = \"Parsed Layer Specifications (LISP rows or Tab-Spaced rows)\";"
            "    : text {"
            "      key = \"lbl_header\";"
            "      fixed_width_font = true;"
            "      value = \"Layer Name                 | ACI | RGB             | Hatch Spec           | Step 1 Action\";"
            "    }"
            "    : list_box {"
            "      key = \"lst_layers\";"
            "      fixed_width_font = true;"
            "      width = 106;"
            "      height = 14;"
            "      allow_accept = false;"
            "    }"
            "    : row {"
            "      : button {"
            "        key = \"btn_paste\";"
            "        label = \"Paste from Clipboard\";"
            "        width = 22;"
            "      }"
            "      : button {"
            "        key = \"btn_notepad\";"
            "        label = \"Edit in Notepad...\";"
            "        width = 20;"
            "      }"
            "      : button {"
            "        key = \"btn_autofill\";"
            "        label = \"Auto-Fill Missing\";"
            "        width = 22;"
            "      }"
            "      : button {"
            "        key = \"btn_clear\";"
            "        label = \"Clear\";"
            "        width = 12;"
            "      }"
            "      spacer_1;"
            "    }"
            "  }"
            "  : boxed_column {"
            "    label = \"R2L Settings & Hatch Controllers\";"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_blocks\";"
            "        label = \"Include entities inside selected blocks (1 level)\";"
            "      }"
            "      : toggle {"
            "        key = \"chk_hatches\";"
            "        label = \"Create hatches from Section & Elevation regions\";"
            "      }"
            "      : popup_list {"
            "        key = \"pop_eprops\";"
            "        label = \"Entity Props:\";"
            "        edit_width = 12;"
            "      }"
            "    }"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_overwrite\";"
            "        label = \"Overwrite existing layer properties (unchecked = create missing layers only)\";"
            "      }"
            "    }"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_autofill\";"
            "        label = \"Auto-fill missing RGBs from Realistic DB on Run/Apply/A2B (works even on empty list)\";"
            "      }"
            "    }"
            "    : row {"
            "      : text {"
            "        label = \"RGB Merge Tolerance (0=Exact .. 60):\";"
            "        width = 36;"
            "        fixed_width = true;"
            "      }"
            "      : edit_box {"
            "        key = \"edt_rtol\";"
            "        edit_width = 4;"
            "        fixed_width = true;"
            "      }"
            "      : slider {"
            "        key = \"sld_rtol\";"
            "        min_value = 0;"
            "        max_value = 60;"
            "        small_increment = 1;"
            "        big_increment = 5;"
            "        width = 28;"
            "        fixed_width = true;"
            "      }"
            "      : text {"
            "        key = \"lbl_rtol_info\";"
            "        width = 32;"
            "      }"
            "    }"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_ansi31\";"
            "        label = \"Auto-align ANSI31 hatches (tall = V / +45 deg, wide = H / -45 deg, square = ANSI37)\";"
            "      }"
            "    }"
            "    : row {"
            "      : edit_box {"
            "        key = \"edt_hscale\";"
            "        label = \"Hatch Scale Mult:\";"
            "        edit_width = 8;"
            "      }"
            "      : edit_box {"
            "        key = \"edt_htransp\";"
            "        label = \"Hatch Transp:\";"
            "        edit_width = 10;"
            "      }"
            "      : edit_box {"
            "        key = \"edt_hcolor\";"
            "        label = \"Hatch Color:\";"
            "        edit_width = 13;"
            "      }"
            "      : button {"
            "        key = \"btn_hcolor\";"
            "        label = \"Color...\";"
            "        width = 10;"
            "      }"
            "    }"
            "    : text {"
            "      key = \"lbl_hatch_info\";"
            "      width = 106;"
            "    }"
            "    : text {"
            (strcat "      value = \"" stepDesc "\";")
            "    }"
            "  }"
            "  spacer_1;"
            "  : row {"
            "    fixed_width = true;"
            "    alignment = centered;"
          )
          btnRow
          (list
            "  }"
            "}"
          )
        )
        (write-line ln fh)
      )
      (close fh)
      dclPath
    )
    nil
  )
)

;; _R2L:FormatPreviewHeading - Formats a semicolon comment category heading for the DCL list_box
(defun _R2L:FormatPreviewHeading (headingText / txt)
  (setq txt (if headingText (vl-princ-to-string headingText) ""))
  (if (> (strlen txt) 92)
    (setq txt (strcat (substr txt 1 89) "..."))
  )
  (strcat "=== " txt " ===")
)

;; _R2L:FormatPreviewRow - Formats one layer row for the fixed-width DCL list_box
(defun _R2L:FormatPreviewRow (row tag overwriteP / lName lAci rgbStr lHatch lHScale lHRot hatchDisp baseAction status)
  (setq lName      (nth 0 row)
        lAci       (nth 1 row)
        rgbStr     (nth 2 row)
        lHatch     (strcase (vl-string-trim " \t" (nth 7 row)))
        lHScale    (nth 8 row)
        lHRot      (nth 9 row)
        hatchDisp  (cond
                     ((or (= lHatch "") (= lHatch "NONE")) "NONE (-> SOLID)")
                     ((= lHatch "SOLID") "SOLID")
                     (T (strcat lHatch " S:" (rtos lHScale 2 1)
                                (if (/= lHRot 0.0) (strcat " R:" (rtos lHRot 2 0)) ""))))
        baseAction (if (tblsearch "LAYER" lName)
                     (if overwriteP "OVERWRITE existing" "KEEP existing")
                     "CREATE new")
        status     (cond
                     ((eq tag 'DUP_NAME) "DUP NAME (skipped)")
                     ((eq tag 'DUP_RGB)  (strcat baseAction " [DUP RGB]"))
                     (T                  baseAction)))
  (strcat (_R2L:PadRight lName 26) " | "
          (_R2L:PadLeft (itoa lAci) 3) " | "
          (_R2L:PadRight rgbStr 15) " | "
          (_R2L:PadRight hatchDisp 20) " | "
          status)
)

;; _R2L:ShowDialogCore - Displays the interactive preview/paste/settings DCL dialog.
;;   mode             : 'STANDALONE or 'STAGE
;;   initialTextOrNil : optional existing plain text (e.g., from existing MText)
;;   preferInitialP   : if T, prefer initialTextOrNil over Clipboard on open (used by A2R2L)
;;   scanTargetOrNil  : optional PICKSET or ENAME/VLA list for instant Auto-Fill Missing scanning
;; Returns:
;;   On Run/Apply : (list uniqueRows lookup includeBlocks createHatches rawText entries r2lSettings scanTarget)
;;   On Skip      : 'SKIP (only in 'STAGE mode)
;;   On Cancel    : nil
(defun _R2L:ShowDialogCore (mode initialTextOrNil preferInitialP scanTargetOrNil /
                            isStage dclPath dclId rawText sourceTag rows entries rawEntries built
                            uniqueRows lookup dupRgb dupName annotated mergedCount unmergedCount
                            includeBlocks createHatches autoAlignAnsi31 overwriteLayers autoFillMissing
                            rgbTolInt rgbTolStr hScaleStr hTranspStr hColorStr ePropsStr
                            loopDone dlgRc result edited clipTxt curSpec defAci pickedAci
                            scanTarget activeDoc scanRes genRows aciStamped scannedCnt existingNamesU
                            finalSettings outRawText _SyncSettingsFromParsed _UpdateHatchInfo _RefreshUi)
  (setq isStage         (eq mode 'STAGE)
        includeBlocks   (if isStage T *R2L-IncludeBlocks*)
        createHatches   *R2L-CreateHatches*
        autoAlignAnsi31 *R2L-AutoAlignAnsi31*
        overwriteLayers *R2L-OverwriteLayers*
        autoFillMissing *R2L-AutoFillMissing*
        rgbTolInt       (if (_R2L:ParseRgbTolerance *R2L-RgbTolerance*) (_R2L:ParseRgbTolerance *R2L-RgbTolerance*) 0)
        rgbTolStr       (itoa rgbTolInt)
        scanTarget      scanTargetOrNil
        mergedCount     0
        unmergedCount   0
        hScaleStr      (_R2L:FormatNumCompact
                         (if (and (numberp *R2L-HatchScaleMult*) (> *R2L-HatchScaleMult* 0.0))
                           *R2L-HatchScaleMult* 0.2)
                         2)
        hTranspStr     (if (_R2L:ParseHatchTransp *R2L-HatchTransp*) (_R2L:ParseHatchTransp *R2L-HatchTransp*) "50")
        hColorStr      (if (_R2L:ParseHatchColorSpec *R2L-HatchColor*) (nth 2 (_R2L:ParseHatchColorSpec *R2L-HatchColor*)) "8")
        ePropsStr      (if (_R2L:ParseEntityProps *R2L-EntityProps*) (_R2L:ParseEntityProps *R2L-EntityProps*) "BYBLOCK")
        loopDone       nil
        result         nil
        dclId          -1
        entries        nil
        rawEntries     nil)

  ;; Initial load priority:
  ;;   preferInitialP=T (A2R2L): Existing MText -> Clipboard -> Last session
  ;;   preferInitialP=nil (R2L / A2S): Clipboard -> Existing MText -> Last session
  (setq clipTxt (_R2L:GetClipboardText))
  (cond
    ((and preferInitialP initialTextOrNil (setq rows (_R2L:ParseLayerText initialTextOrNil)))
     (setq rawText   initialTextOrNil
           sourceTag "Existing MText"))
    ((and clipTxt (setq rows (_R2L:ParseLayerText clipTxt)))
     (setq rawText   clipTxt
           sourceTag "Clipboard"))
    ((and initialTextOrNil (setq rows (_R2L:ParseLayerText initialTextOrNil)))
     (setq rawText   initialTextOrNil
           sourceTag "Existing MText"))
    ((and *R2L-LastRawText* (setq rows (_R2L:ParseLayerText *R2L-LastRawText*)))
     (setq rawText   *R2L-LastRawText*
           sourceTag "Last session list"))
    (T
     (setq rawText   (if clipTxt clipTxt "")
           rows      nil
           sourceTag "Empty"))
  )

  ;; Sync dialog fields whenever pasted/existing text contains [ R2L SETTINGS ] lines
  (defun _SyncSettingsFromParsed (pSet / pair)
    (if pSet
      (progn
        (if (setq pair (assoc "HATCH_SCALE_MULT" pSet))
          (setq hScaleStr (_R2L:FormatNumCompact (cdr pair) 2))
        )
        (if (setq pair (assoc "HATCH_TRANSP" pSet))
          (setq hTranspStr (cdr pair))
        )
        (if (setq pair (assoc "HATCH_COLOR" pSet))
          (setq hColorStr (cdr pair))
        )
        (if (setq pair (assoc "CREATE_HATCHES" pSet))
          (setq createHatches (not (null (cdr pair))))
        )
        (if (setq pair (assoc "AUTO_ALIGN_ANSI31" pSet))
          (setq autoAlignAnsi31 (not (null (cdr pair))))
        )
        (if (setq pair (assoc "OVERWRITE_LAYERS" pSet))
          (setq overwriteLayers (not (null (cdr pair))))
        )
        (if (setq pair (assoc "ENTITY_PROPS" pSet))
          (setq ePropsStr (cdr pair))
        )
        (if (setq pair (assoc "AUTO_FILL_MISSING" pSet))
          (setq autoFillMissing (not (null (cdr pair))))
        )
        (if (setq pair (assoc "RGB_TOLERANCE" pSet))
          (setq rgbTolInt (if (_R2L:ParseRgbTolerance (cdr pair)) (_R2L:ParseRgbTolerance (cdr pair)) 0)
                rgbTolStr (itoa rgbTolInt))
        )
      )
    )
  )

  ;; Validate live hatch & tolerance control inputs & update summary banner + Run/Apply button state
  (defun _UpdateHatchInfo ( / vSc vTr vCol vTol errs colDisp trDisp canAccept)
    (setq vSc  (_R2L:ParseHatchScaleMult hScaleStr)
          vTr  (_R2L:ParseHatchTransp    hTranspStr)
          vCol (_R2L:ParseHatchColorSpec hColorStr)
          vTol (_R2L:ParseRgbTolerance   rgbTolStr)
          errs nil)
    (mode_tile "edt_hscale"  (if createHatches 0 1))
    (mode_tile "edt_htransp" (if createHatches 0 1))
    (mode_tile "edt_hcolor"  (if createHatches 0 1))
    (mode_tile "btn_hcolor"  (if createHatches 0 1))
    (if (null vTol) (setq errs (cons "RGB Tolerance must be 0..60" errs)))
    (if createHatches
      (progn
        (if (null vSc)  (setq errs (cons "Scale Mult must be > 0" errs)))
        (if (null vTr)  (setq errs (cons "Transp must be 0..90 / BYLAYER / BYBLOCK" errs)))
        (if (null vCol) (setq errs (cons "Color must be ACI 1..255 / R,G,B / BYLAYER / BYBLOCK" errs)))
      )
    )
    (if errs
      (set_tile "lbl_hatch_info" (strcat "Invalid setting: " (_R2L:JoinStrings " | " (reverse errs))))
      (if createHatches
        (progn
          (setq colDisp (cond
                          ((eq (nth 0 vCol) 'ACI) (strcat "ACI " (nth 2 vCol)))
                          ((eq (nth 0 vCol) 'RGB) (strcat "RGB " (nth 2 vCol)))
                          (T (nth 2 vCol)))
                trDisp  (if (_R2L:ParseNonNegIntStrict vTr) (strcat vTr "%") vTr))
          (set_tile "lbl_hatch_info"
            (strcat "Created Hatches: Sec = HScale x " (_R2L:FormatNumCompact vSc 2)
                    ", Col=" colDisp ", Tr=" trDisp
                    (if autoAlignAnsi31 ", ANSI31=Auto(V/H/37)" "")
                    " | Elev = SOLID (ByLayer, Tr=" trDisp ") | Props=" ePropsStr))
        )
        (set_tile "lbl_hatch_info"
          (strcat "Hatch creation OFF"
                  (if autoAlignAnsi31 " (matched ANSI31 Auto-Align ON)" "")
                  " | Relayered entity props = " ePropsStr " (Color ByLayer)"))
      )
    )
    (setq canAccept (and (or (> (length uniqueRows) 0) autoFillMissing) (null errs)))
    (mode_tile "accept" (if canAccept 0 1))
  )

  ;; Repopulate list_box, status banner, and sync parsed settings if applyParsedSettingsP=T
  (defun _RefreshUi (srcLabel applyParsedSettingsP / parsedEx invalidCount pSet mergeRes effTol
                                                     layerCount rgbCount warnStr prevKind item)
    (setq parsedEx     (_R2L:ParseLayerTextEx rawText)
          rows         (nth 0 parsedEx)
          rawEntries   (nth 1 parsedEx)
          invalidCount (nth 2 parsedEx)
          pSet         (nth 3 parsedEx))
    (if (and applyParsedSettingsP pSet)
      (progn
        (_SyncSettingsFromParsed pSet)
        (set_tile "chk_hatches"   (if createHatches   "1" "0"))
        (set_tile "chk_ansi31"    (if autoAlignAnsi31 "1" "0"))
        (set_tile "chk_overwrite" (if overwriteLayers "1" "0"))
        (set_tile "chk_autofill"  (if autoFillMissing "1" "0"))
        (set_tile "edt_rtol"      rgbTolStr)
        (set_tile "sld_rtol"      (itoa rgbTolInt))
        (set_tile "edt_hscale"    hScaleStr)
        (set_tile "edt_htransp"   hTranspStr)
        (set_tile "edt_hcolor"    hColorStr)
        (set_tile "pop_eprops"    (if (= ePropsStr "BYLAYER") "1" "0"))
      )
    )
    (setq effTol        (if (_R2L:ParseRgbTolerance rgbTolStr) (_R2L:ParseRgbTolerance rgbTolStr) 0)
          unmergedCount (length (nth 0 (_R2L:BuildTables rawEntries)))
          mergeRes      (_R2L:MergeEntriesByTolerance rawEntries effTol)
          entries       (nth 0 mergeRes)
          mergedCount   (nth 1 mergeRes)
          built         (_R2L:BuildTables entries)
          uniqueRows    (nth 0 built)
          lookup        (nth 1 built)
          dupRgb        (nth 2 built)
          dupName       (nth 3 built)
          annotated     (nth 4 built)
          layerCount    (length uniqueRows)
          rgbCount      (length lookup)
          warnStr       "")
    (set_tile "lbl_rtol_info"
      (cond
        ((<= effTol 0) "Exact RGB match (no merge)")
        ((> mergedCount 0)
         (strcat (itoa unmergedCount) " -> " (itoa layerCount) " layers (" (itoa mergedCount) " merged)"))
        (T (strcat "Tol " (itoa effTol) " (0 merged)"))))
    (if (> invalidCount 0)
      (setq warnStr (strcat warnStr " [" (itoa invalidCount) " invalid line(s) skipped]"))
    )
    (if (> dupName 0)
      (setq warnStr (strcat warnStr " [" (itoa dupName) " dup name skipped]"))
    )
    (if (> dupRgb 0)
      (setq warnStr (strcat warnStr " [" (itoa dupRgb) " dup RGB: first wins]"))
    )
    (if (> mergedCount 0)
      (setq warnStr (strcat warnStr " [" (itoa mergedCount) " close RGB(s) merged @ tol " (itoa effTol) "]"))
    )
    (start_list "lst_layers")
    (if annotated
      (progn
        (setq prevKind nil)
        (foreach item annotated
          (if (eq (car item) 'HEADING)
            (progn
              (if (eq prevKind 'ROW)
                (add_list "")
              )
              (add_list (_R2L:FormatPreviewHeading (cadr item)))
              (setq prevKind 'HEADING)
            )
            (progn
              (add_list (_R2L:FormatPreviewRow (cadr item) (caddr item) overwriteLayers))
              (setq prevKind 'ROW)
            )
          )
        )
        (if (= layerCount 0)
          (progn
            (add_list "")
            (add_list "(No valid layer rows parsed. Paste rows, click 'Auto-Fill Missing', or enable Auto-fill toggle.)")
          )
        )
      )
      (add_list "(No valid layer rows parsed. Paste rows, click 'Auto-Fill Missing', or enable Auto-fill toggle.)")
    )
    (end_list)
    (if (> layerCount 0)
      (set_tile "lbl_status"
        (strcat "Source: " srcLabel " | Ready: " (itoa layerCount) " layer(s), "
                (itoa rgbCount) " unique RGB(s)" warnStr))
      (set_tile "lbl_status"
        (strcat "Source: " srcLabel " | No layer rows yet." warnStr
                (if autoFillMissing
                  " Auto-Fill ON: click Run/Apply or Auto-Fill Missing to build from Realistic DB."
                  " Paste rows, click Auto-Fill Missing, or enable Auto-fill toggle.")))
    )
    (_UpdateHatchInfo)
  )

  ;; Pre-sync initial settings if rawText already contains [ R2L SETTINGS ]
  (_SyncSettingsFromParsed (nth 3 (_R2L:ParseLayerTextEx rawText)))

  (setq dclPath (_R2L:WriteTempDcl mode))
  (if (null dclPath)
    (progn
      (princ "\n[R2L] Error: Failed to create temporary DCL file.")
      nil
    )
    (progn
      (while (not loopDone)
        (setq dclId (load_dialog dclPath))
        (if (or (null dclId) (< dclId 0) (not (new_dialog "r2l_dialog" dclId)))
          (progn
            (if (and dclId (>= dclId 0)) (vl-catch-all-apply 'unload_dialog (list dclId)))
            (princ "\n[R2L] Error: Failed to load DCL dialog.")
            (setq loopDone T result nil)
          )
          (progn
            (start_list "pop_eprops")
            (add_list "ByBlock")
            (add_list "ByLayer")
            (end_list)
            (set_tile "pop_eprops"    (if (= ePropsStr "BYLAYER") "1" "0"))
            (set_tile "chk_blocks"    (if includeBlocks  "1" "0"))
            (if isStage (mode_tile "chk_blocks" 1))
            (set_tile "chk_hatches"   (if createHatches   "1" "0"))
            (set_tile "chk_ansi31"    (if autoAlignAnsi31 "1" "0"))
            (set_tile "chk_overwrite" (if overwriteLayers "1" "0"))
            (set_tile "chk_autofill"  (if autoFillMissing "1" "0"))
            (set_tile "edt_rtol"      rgbTolStr)
            (set_tile "sld_rtol"      (itoa rgbTolInt))
            (set_tile "edt_hscale"    hScaleStr)
            (set_tile "edt_htransp"   hTranspStr)
            (set_tile "edt_hcolor"    hColorStr)
            (_RefreshUi sourceTag nil)

            (action_tile "chk_blocks"    "(setq includeBlocks  (= $value \"1\"))")
            (action_tile "chk_hatches"   "(progn (setq createHatches (= $value \"1\")) (_UpdateHatchInfo))")
            (action_tile "chk_ansi31"    "(progn (setq autoAlignAnsi31 (= $value \"1\")) (_UpdateHatchInfo))")
            (action_tile "chk_overwrite" "(progn (setq overwriteLayers (= $value \"1\")) (_RefreshUi sourceTag nil))")
            (action_tile "chk_autofill"  "(progn (setq autoFillMissing (= $value \"1\")) (_RefreshUi sourceTag nil))")
            (action_tile "sld_rtol"
              "(progn
                 (setq rgbTolInt (min 60 (max 0 (atoi $value)))
                       rgbTolStr (itoa rgbTolInt))
                 (set_tile \"edt_rtol\" rgbTolStr)
                 (_RefreshUi sourceTag nil)
               )")
            (action_tile "edt_rtol"
              "(progn
                 (setq rgbTolStr $value)
                 (if (_R2L:ParseRgbTolerance rgbTolStr)
                   (progn
                     (setq rgbTolInt (_R2L:ParseRgbTolerance rgbTolStr))
                     (set_tile \"sld_rtol\" (itoa rgbTolInt))
                     (_RefreshUi sourceTag nil)
                   )
                   (_UpdateHatchInfo)
                 )
               )")
            (action_tile "pop_eprops"    "(progn (setq ePropsStr (if (= $value \"1\") \"BYLAYER\" \"BYBLOCK\")) (_UpdateHatchInfo))")
            (action_tile "edt_hscale"  "(progn (setq hScaleStr  $value) (_UpdateHatchInfo))")
            (action_tile "edt_htransp" "(progn (setq hTranspStr $value) (_UpdateHatchInfo))")
            (action_tile "edt_hcolor"  "(progn (setq hColorStr  $value) (_UpdateHatchInfo))")
            (action_tile "btn_hcolor"  "(done_dialog 4)")
            (action_tile "btn_paste"
              "(progn
                 (setq clipTxt (_R2L:GetClipboardText))
                 (if clipTxt
                   (progn (setq rawText clipTxt sourceTag \"Clipboard\") (_RefreshUi sourceTag T))
                   (set_tile \"lbl_status\" \"Clipboard is empty or contains no text.\")
                 )
               )")
            (action_tile "btn_clear"
              "(progn (setq rawText \"\" sourceTag \"Cleared\") (_RefreshUi sourceTag nil))")
            (action_tile "btn_autofill" "(done_dialog 5)")
            (action_tile "btn_notepad" "(done_dialog 2)")
            (if isStage
              (action_tile "btn_skip" "(done_dialog 3)")
            )
            (action_tile "accept"      "(done_dialog 1)")
            (action_tile "cancel"      "(done_dialog 0)")

            (setq dlgRc (start_dialog))
            (vl-catch-all-apply 'unload_dialog (list dclId))
            (setq dclId -1)

            (cond
              ;; 1 = Run / Apply
              ((= dlgRc 1)
               (setq finalSettings
                 (list
                   (cons "HATCH_SCALE_MULT"  (if (_R2L:ParseHatchScaleMult hScaleStr) (_R2L:ParseHatchScaleMult hScaleStr) 0.2))
                   (cons "HATCH_TRANSP"      (if (_R2L:ParseHatchTransp    hTranspStr) (_R2L:ParseHatchTransp hTranspStr) "50"))
                   (cons "HATCH_COLOR"       (if (_R2L:ParseHatchColorSpec hColorStr) (nth 2 (_R2L:ParseHatchColorSpec hColorStr)) "8"))
                   (cons "CREATE_HATCHES"    createHatches)
                   (cons "AUTO_ALIGN_ANSI31" autoAlignAnsi31)
                   (cons "OVERWRITE_LAYERS"  overwriteLayers)
                   (cons "ENTITY_PROPS"      ePropsStr)
                   (cons "AUTO_FILL_MISSING" autoFillMissing)
                   (cons "RGB_TOLERANCE"     (if (_R2L:ParseRgbTolerance rgbTolStr) (_R2L:ParseRgbTolerance rgbTolStr) 0))))
               (if (not isStage) (setq *R2L-IncludeBlocks* includeBlocks))
               (_R2L:SaveSettingsToSession finalSettings)
               (if (or (> (length uniqueRows) 0) autoFillMissing)
                 (progn
                   (setq outRawText (if (> mergedCount 0) (_R2L:EntriesToRawText entries) rawText))
                   (if (> (length uniqueRows) 0) (setq *R2L-LastRawText* outRawText))
                   (setq result (list uniqueRows lookup includeBlocks createHatches outRawText entries finalSettings scanTarget))
                 )
               )
               (setq loopDone T)
              )
              ;; 2 = Edit in Notepad, then reopen dialog
              ((= dlgRc 2)
               (setq edited (_R2L:EditInNotepad rawText))
               (if edited
                 (progn
                   (setq rawText edited sourceTag "Notepad")
                   (_SyncSettingsFromParsed (nth 3 (_R2L:ParseLayerTextEx rawText)))
                 )
               )
              )
              ;; 3 = Skip (STAGE mode only)
              ((= dlgRc 3)
               (setq result 'SKIP loopDone T)
              )
              ;; 4 = Native AutoCAD ACI color swatch picker (acad_colordlg), then reopen dialog
              ((= dlgRc 4)
               (setq curSpec (_R2L:ParseHatchColorSpec hColorStr)
                     defAci  (cond
                               ((and curSpec (eq (nth 0 curSpec) 'ACI))     (nth 1 curSpec))
                               ((and curSpec (eq (nth 0 curSpec) 'BYLAYER)) 256)
                               ((and curSpec (eq (nth 0 curSpec) 'BYBLOCK)) 0)
                               (T 8))
                     pickedAci (vl-catch-all-apply 'acad_colordlg (list defAci T)))
               (if (and (not (vl-catch-all-error-p pickedAci)) (numberp pickedAci))
                 (setq hColorStr
                   (cond
                     ((= pickedAci 256) "BYLAYER")
                     ((= pickedAci 0)   "BYBLOCK")
                     (T (itoa pickedAci))))
               )
              )
              ;; 5 = Auto-Fill Missing RGBs from Realistic DB, then reopen dialog
              ((= dlgRc 5)
               (setq activeDoc (vl-catch-all-apply 'vla-get-ActiveDocument (list (vlax-get-acad-object))))
               (if (and (not isStage) (null scanTarget))
                 (progn
                   (princ "\n[R2L] Select objects to scan & auto-fill missing RGBs: ")
                   (setq scanTarget (ssget))
                 )
               )
               (cond
                 ((null scanTarget)
                  (setq sourceTag "Auto-Fill cancelled (no objects selected)"))
                 ((or (null activeDoc) (vl-catch-all-error-p activeDoc))
                  (setq sourceTag "Auto-Fill error (no active document)"))
                 (T
                  ;; Scan against unmerged rawEntries so dragging tolerance slider 0..60 remains 100% lossless!
                  (setq built          (_R2L:BuildTables rawEntries)
                        existingNamesU (mapcar '(lambda (r) (strcase (nth 0 r))) (nth 0 built))
                        scanRes        (_R2L:RunAutoFillScan
                                         activeDoc scanTarget (nth 1 built) (nth 0 built) existingNamesU
                                         includeBlocks T isStage 0)
                        genRows        (nth 0 scanRes)
                        aciStamped     (nth 1 scanRes)
                        scannedCnt     (nth 2 scanRes))
                  (if genRows
                    (setq rawText   (_R2L:AppendRowsToRawText rawText genRows)
                          sourceTag (strcat "Auto-Filled +" (itoa (length genRows)) " layer(s)"
                                            (if (> aciStamped 0)
                                              (strcat " (" (itoa aciStamped) " ACI->RGB)")
                                              "")))
                    (setq sourceTag (strcat "Auto-Fill: 0 missing (" (itoa scannedCnt) " scanned"
                                            (if (> aciStamped 0)
                                              (strcat ", " (itoa aciStamped) " ACI->RGB")
                                              "")
                                            ")"))
                  )
                 )
               )
              )
              ;; 0 = Cancel
              (T
               (setq result nil loopDone T)
              )
            )
          )
        )
      )
      (_R2L:DeleteTempFile dclPath)
      result
    )
  )
)

;; _R2L:ShowDialogForEnts - Dialog launcher accepting an optional scan target (PICKSET or ENAME/VLA list)
(defun _R2L:ShowDialogForEnts (mode initialTextOrNil preferInitialP scanTargetOrNil)
  (_R2L:ShowDialogCore mode initialTextOrNil preferInitialP scanTargetOrNil)
)

;; _R2L:ShowDialogEx - Backward-compatible 3-arg wrapper
(defun _R2L:ShowDialogEx (mode initialTextOrNil preferInitialP)
  (_R2L:ShowDialogCore mode initialTextOrNil preferInitialP nil)
)

;; _R2L:ShowDialog - Backward-compatible wrapper for standalone RGB2LAYER / R2L
(defun _R2L:ShowDialog ()
  (_R2L:ShowDialogCore 'STANDALONE nil nil nil)
)

;;; --------------------------------------------------------------------------
;;; 4. STEP 1 — UPFRONT LAYER CREATION & OVERWRITE ENGINE
;;; --------------------------------------------------------------------------

(defun _R2L:LoadLinetype (doc ltName / lts primary fallback)
  (cond
    ((or (null ltName) (/= (type ltName) 'STR) (= (strlen ltName) 0))
     nil)
    ((= (strcase ltName) "CONTINUOUS")
     T)
    ((tblsearch "LTYPE" ltName)
     T)
    ((and doc (setq lts (vl-catch-all-apply 'vla-get-Linetypes (list doc)))
          (not (vl-catch-all-error-p lts)))
     (setq primary  (if (= (getvar "MEASUREMENT") 1) "acadiso.lin" "acad.lin")
           fallback (if (= (getvar "MEASUREMENT") 1) "acad.lin" "acadiso.lin"))
     (vl-catch-all-apply 'vla-Load (list lts ltName primary))
     (if (not (tblsearch "LTYPE" ltName))
       (vl-catch-all-apply 'vla-Load (list lts ltName fallback))
     )
     (not (null (tblsearch "LTYPE" ltName)))
    )
    (T nil)
  )
)

(defun _R2L:LayerHasTransparencyXdata (layName / layEname ed xd)
  (if (and layName
           (setq layEname (tblobjname "LAYER" layName))
           (setq ed (entget layEname '("AcCmTransparency")))
           (setq xd (assoc -3 ed)))
    T
    nil
  )
)

(defun _R2L:SetLayerTransparencySafe (lName lTrans / strTr)
  (setq strTr (itoa (min 90 (max 0 (fix lTrans)))))
  (vl-catch-all-apply
    '(lambda ()
       (if (fboundp 'command-s)
         (command-s "._-LAYER" "_TR" strTr lName "")
         (command   "._-LAYER" "_TR" strTr lName "")
       )
     )
  )
)

(defun _R2L:EnsureAndSyncLayer (doc rowSpec overwriteP / existed lName lAci lType lWt lPlot lTrans lDesc
                                                         layers layObj tcObj ltReady warns res)
  (setq lName   (nth 0 rowSpec)
        lAci    (nth 1 rowSpec)
        lType   (nth 4 rowSpec)
        lWt     (nth 5 rowSpec)
        lPlot   (nth 6 rowSpec)
        lTrans  (nth 10 rowSpec)
        lDesc   (nth 12 rowSpec)
        existed (not (null (tblsearch "LAYER" lName)))
        warns   nil)

  (cond
    ((not (and doc lName (snvalid lName)))
     (list "FAILED" "Invalid layer name or inactive document"))
    ((and existed (not overwriteP))
     (list "KEPT" nil))
    (T
     (progn
      (setq ltReady (_R2L:LoadLinetype doc lType))
      (if (and (not ltReady) (/= (strcase lType) "CONTINUOUS"))
        (setq warns (cons (strcat "linetype '" lType "' not found") warns))
      )
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (or (vl-catch-all-error-p layers) (null layers))
        (list "FAILED" "Unable to access Layers collection")
        (progn
          (setq layObj (vl-catch-all-apply 'vla-Add (list layers lName)))
          (if (or (vl-catch-all-error-p layObj) (null layObj))
            (list "FAILED" (if (vl-catch-all-error-p layObj)
                             (vl-catch-all-error-message layObj)
                             "vla-Add failed"))
            (progn
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))

              (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
              (if (and tcObj (not (vl-catch-all-error-p tcObj)))
                (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 195)))
                        (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tcObj lAci)))
                        (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list layObj tcObj))))
                  (vl-catch-all-apply 'vla-put-Color (list layObj lAci))
                )
                (vl-catch-all-apply 'vla-put-Color (list layObj lAci))
              )

              (if (and ltReady lType (tblsearch "LTYPE" lType))
                (vl-catch-all-apply 'vla-put-Linetype (list layObj lType))
              )
              (if (numberp lWt)
                (vl-catch-all-apply 'vla-put-Lineweight (list layObj (fix lWt)))
              )
              (vl-catch-all-apply 'vla-put-Plottable (list layObj (if lPlot :vlax-true :vlax-false)))
              (if (= (type lDesc) 'STR)
                (vl-catch-all-apply 'vla-put-Description (list layObj lDesc))
              )
              (if (or (> lTrans 0) (_R2L:LayerHasTransparencyXdata lName))
                (progn
                  (setq res (_R2L:SetLayerTransparencySafe lName lTrans))
                  (if (vl-catch-all-error-p res)
                    (setq warns (cons "transparency update skipped" warns))
                  )
                )
              )

              (list (if existed "OVERWROTE" "NEW")
                    (if warns (car (reverse warns)) nil))
            )
          )
        )
      )
     )
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 5. LAYER LOCK STATE HELPERS
;;; --------------------------------------------------------------------------

(defun _R2L:UnlockAllLayers (doc / layers locked layObj)
  (setq locked nil)
  (if doc
    (progn
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (and layers (not (vl-catch-all-error-p layers)))
        (progn
          (vlax-for layObj layers
            (if (= (vla-get-Lock layObj) :vlax-true)
              (progn
                (setq locked (cons (vla-get-Name layObj) locked))
                (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
              )
            )
          )
          (setq *R2L-LayersAllUnlocked* T)
        )
      )
    )
  )
  locked
)

;; Fast O(1) short-circuit when batch UnlockAllLayers is active; otherwise checks DXF 70 lock bit
;; BEFORE invoking COM vla-get-Layers / vla-Item so unlocked layers incur zero COM overhead.
;; Returns T if this call actually unlocked a previously locked layer, nil otherwise.
(defun _R2L:EnsureLayerUnlocked (doc layName / layRec flags layers layObj putRes unlockedP)
  (setq unlockedP nil)
  (if (and (not *R2L-LayersAllUnlocked*)
           doc layName (= (type layName) 'STR)
           (setq layRec (tblsearch "LAYER" layName)))
    (progn
      (setq flags (cdr (assoc 70 layRec)))
      (if (and (numberp flags) (/= (logand flags 4) 0))
        (progn
          (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
          (if (and layers (not (vl-catch-all-error-p layers)))
            (progn
              (setq layObj (vl-catch-all-apply 'vla-Item (list layers layName)))
              (if (and layObj (not (vl-catch-all-error-p layObj))
                       (= (vla-get-Lock layObj) :vlax-true))
                (progn
                  (setq putRes (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false)))
                  (if (not (vl-catch-all-error-p putRes))
                    (setq unlockedP T)
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  unlockedP
)

(defun _R2L:SetLayersLocked (doc layerNames / layers layObj)
  (setq *R2L-LayersAllUnlocked* nil
        *R2L-XDataAppsReady*    nil)
  (if (and doc layerNames)
    (progn
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (and layers (not (vl-catch-all-error-p layers)))
        (foreach lName layerNames
          (if (and lName (= (type lName) 'STR) (tblsearch "LAYER" lName))
            (progn
              (setq layObj (vl-catch-all-apply 'vla-Item (list layers lName)))
              (if (and layObj (not (vl-catch-all-error-p layObj)))
                (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
              )
            )
          )
        )
      )
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 6. STEP 2 & STEP 3 — ENTITY RELAYERING, REVERT & CRASH-PROOF HATCH ENGINE
;;; --------------------------------------------------------------------------

(defun _R2L:GetEntityRgbInt (ent / ed c420)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)) (setq c420 (assoc 420 ed)))
    (logand (cdr c420) 16777215)
    nil
  )
)

;; _R2L:SetEntityTransparencyValue - Pure ActiveX transparency setter ("ByBlock", "ByLayer", or "0".."90")
(defun _R2L:SetEntityTransparencyValue (obj strVal / normStr res)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT) (= (type strVal) 'STR))
    (progn
      (setq normStr (cond
                      ((= (strcase strVal) "BYLAYER") "ByLayer")
                      ((= (strcase strVal) "BYBLOCK") "ByBlock")
                      (T strVal)))
      (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'EntityTransparency normStr)))
      (if (vl-catch-all-error-p res)
        (vl-catch-all-apply 'vlax-put-property (list obj 'Transparency normStr))
      )
    )
  )
)

;; _R2L:SetEntityInheritProps - Pure ActiveX setter for Linetype, Lineweight & Transparency
;;   propsMode: "BYBLOCK" (default) or "BYLAYER"
(defun _R2L:SetEntityInheritProps (obj propsMode / isByLayer ltVal lwVal trVal)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq isByLayer (= (strcase (if propsMode propsMode "BYBLOCK")) "BYLAYER")
            ltVal     (if isByLayer "ByLayer" "ByBlock")
            lwVal     (if isByLayer -1 -2)
            trVal     (if isByLayer "ByLayer" "ByBlock"))
      (if (vlax-property-available-p obj 'Linetype)
        (vl-catch-all-apply 'vla-put-Linetype (list obj ltVal))
      )
      (if (vlax-property-available-p obj 'Lineweight)
        (vl-catch-all-apply 'vla-put-Lineweight (list obj lwVal))
      )
      (_R2L:SetEntityTransparencyValue obj trVal)
    )
  )
)

;; _R2L:SetEntityColorByLayer - Pure ActiveX Color = ByLayer (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorByLayer (obj / tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 192))) ;; acColorMethodByLayer = 192
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj 256))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj 256))
      )
    )
  )
)

;; _R2L:SetEntityColorByBlock - Pure ActiveX Color = ByBlock (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorByBlock (obj / tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 193))) ;; acColorMethodByBlock = 193
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj 0))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj 0))
      )
    )
  )
)

;; _R2L:SetEntityColorAci - Pure ActiveX Color = ACI integer (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorAci (obj aciCol / tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 195)))
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tcObj aciCol)))
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj aciCol))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj aciCol))
      )
    )
  )
)

;; _R2L:SetEntityColorRgb - Pure ActiveX Color = 24-bit RGB TrueColor (ZERO entmod on HATCH)
;; Returns T on success, nil on failure.
(defun _R2L:SetEntityColorRgb (obj rgbInt / comps tcObj r1 r2 r3 ok)
  (setq ok nil)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT) (numberp rgbInt))
    (progn
      (setq comps (_R2L:RgbIntToComponents rgbInt)
            tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (progn
          (setq r1 (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 194)) ;; acColorMethodByRGB = 194
                r2 (vl-catch-all-apply 'vla-SetRGB (list tcObj (nth 0 comps) (nth 1 comps) (nth 2 comps)))
                r3 (vl-catch-all-apply 'vla-put-TrueColor (list obj tcObj)))
          (vl-catch-all-apply 'vlax-release-object (list tcObj))
          (if (and (not (vl-catch-all-error-p r1))
                   (not (vl-catch-all-error-p r2))
                   (not (vl-catch-all-error-p r3)))
            (setq ok T)
          )
        )
      )
    )
  )
  ok
)

;; _R2L:ApplyHatchColorSpec - Applies parsed HATCH_COLOR spec via Pure ActiveX (ZERO entmod on HATCH)
(defun _R2L:ApplyHatchColorSpec (hObj colorSpec / kind)
  (if (and hObj colorSpec)
    (progn
      (setq kind (nth 0 colorSpec))
      (cond
        ((eq kind 'BYLAYER) (_R2L:SetEntityColorByLayer hObj))
        ((eq kind 'BYBLOCK) (_R2L:SetEntityColorByBlock hObj))
        ((eq kind 'ACI)     (_R2L:SetEntityColorAci     hObj (nth 1 colorSpec)))
        ((eq kind 'RGB)     (_R2L:SetEntityColorRgb     hObj (nth 1 colorSpec)))
        (T                  (_R2L:SetEntityColorAci     hObj 8))
      )
    )
  )
)

;; _R2L:AssignLayerAndColorByLayer - Assigns targetLay, sets Color to ByLayer,
;; and sets Linetype, Lineweight, and Transparency to propsMode ("BYBLOCK" or "BYLAYER").
;; Never calls entmod on HATCH entities (prevents AcDbHatch DXF corruption/crashes).
(defun _R2L:AssignLayerAndColorByLayer (doc ent targetLay propsMode /
                                        ed isHatch isByLayer curLay obj cleaned modRes needFix)
  (if (and ent (= (type ent) 'ENAME) targetLay (tblsearch "LAYER" targetLay) (setq ed (entget ent)))
    (progn
      (setq isHatch   (= (cdr (assoc 0 ed)) "HATCH")
            isByLayer (= (strcase (if propsMode propsMode "BYBLOCK")) "BYLAYER")
            curLay    (cdr (assoc 8 ed))
            needFix   nil)
      (if (not *R2L-LayersAllUnlocked*)
        (progn
          (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
          (_R2L:EnsureLayerUnlocked doc targetLay)
        )
      )

      ;; Method 1: ActiveX Layer + Color = ByLayer + Linetype/Lineweight/Transparency = propsMode
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj targetLay))
          (_R2L:SetEntityColorByLayer obj)
          (_R2L:SetEntityInheritProps obj (if isByLayer "BYLAYER" "BYBLOCK"))
        )
      )

      ;; Method 2: Defensive DXF verification & fallback for NON-HATCH entities ONLY
      (if (not isHatch)
        (progn
          (setq ed (entget ent))
          (if ed
            (progn
              (setq needFix
                (or (/= (strcase (cdr (assoc 8 ed))) (strcase targetLay))
                    (assoc 420 ed)
                    (assoc 430 ed)
                    (and (assoc 62 ed) (/= (cdr (assoc 62 ed)) 256))
                    (if isByLayer
                      (or (and (assoc 6 ed) (/= (strcase (cdr (assoc 6 ed))) "BYLAYER"))
                          (and (assoc 370 ed) (/= (cdr (assoc 370 ed)) -1))
                          (assoc 440 ed))
                      (or (not (and (assoc 6 ed) (= (strcase (cdr (assoc 6 ed))) "BYBLOCK")))
                          (not (and (assoc 370 ed) (= (cdr (assoc 370 ed)) -2)))
                          (not (and (assoc 440 ed) (= (cdr (assoc 440 ed)) 16777216)))))))
              (if needFix
                (progn
                  (setq cleaned
                    (vl-remove-if '(lambda (pair) (member (car pair) '(6 62 370 420 430 440))) ed))
                  (setq cleaned (subst (cons 8 targetLay) (assoc 8 cleaned) cleaned))
                  (if (not isByLayer)
                    (setq cleaned (append cleaned (list '(6 . "ByBlock") '(370 . -2) '(440 . 16777216))))
                  )
                  (setq modRes (vl-catch-all-apply 'entmod (list cleaned)))
                  (if (not (vl-catch-all-error-p modRes))
                    (vl-catch-all-apply 'entupd (list ent))
                  )
                )
              )
            )
          )
        )
      )

      ;; Final verification (skip redundant 3rd entget when non-hatch Method 1 already verified clean!)
      (if (and (not isHatch) (not needFix) ed)
        T
        (progn
          (setq ed (entget ent))
          (if (and ed
                   (= (strcase (cdr (assoc 8 ed))) (strcase targetLay))
                   (not (assoc 420 ed))
                   (not (assoc 430 ed))
                   (or (not (assoc 62 ed)) (= (cdr (assoc 62 ed)) 256)))
            T
            nil
          )
        )
      )
    )
    nil
  )
)

;; _R2L:RevertEntityToOrigRgb - Restores an entity whose RGB row was removed from the MText
;; back to Layer "0" + its original 24-bit RGB TrueColor + ByLayer props.
;; Pure ActiveX ONLY (zero entmod on AcDbHatch).
(defun _R2L:RevertEntityToOrigRgb (doc ent origRgbInt / ed curLay obj)
  (if (and ent (= (type ent) 'ENAME) (numberp origRgbInt) (setq ed (entget ent)))
    (progn
      (setq curLay (cdr (assoc 8 ed)))
      (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
      (_R2L:EnsureLayerUnlocked doc "0")

      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj "0"))
          (_R2L:SetEntityInheritProps obj "BYLAYER")
          (_R2L:SetEntityColorRgb obj origRgbInt)
          T
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:DetectRegionRole - Determines whether an AcDbRegion belongs to a Section cut
;; ("SECTION") or an Elevation fill ("ELEVATION"), or returns nil for non-hatchable block regions.
;; Priority:
;;   1) Cached XData (*R2L-XD-REG-ROLE*) for idempotent repeat runs after relayering
;;   2) Block/entity layer (*SECTION* / *ELEVATION*) before block name (prevents
;;      "*_ELEVATION_*_A2D-SECTION" blocks from being misclassified as ELEVATION SOLID)
;;   3) Explicit A2D block suffixes (*_A2D-SECTION / *_A2D-ELEVATION) then generic block name
;;   4) Standalone loose REGION fallback (blkName = nil): defaults to "SECTION"
(defun _R2L:DetectRegionRole (ent blkName blkLayU / stored bLayU bNameU entLayU ed role)
  (setq stored (_R2L:GetRegRoleXData ent))
  (cond
    ((member stored '("SECTION" "ELEVATION")) stored)
    (T
     (setq bLayU   (if (and blkLayU (= (type blkLayU) 'STR)) (strcase blkLayU) "")
           bNameU  (if (and blkName (= (type blkName) 'STR)) (strcase blkName) "")
           entLayU (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
                     (strcase (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) ""))
                     "")
           role    (cond
                     ;; 1. Explicit layer match takes highest priority
                     ((or (wcmatch bLayU "*SECTION*")
                          (wcmatch entLayU "*SECTION*"))
                      "SECTION")
                     ((or (wcmatch bLayU "*ELEVATION*")
                          (wcmatch entLayU "*ELEVATION*"))
                      "ELEVATION")
                     ;; 2. Explicit A2D block suffix takes priority over view title in block name
                     ((or (wcmatch bNameU "*_A2D-SECTION")
                          (wcmatch bNameU "*-SECTION"))
                      "SECTION")
                     ((or (wcmatch bNameU "*_A2D-ELEVATION")
                          (wcmatch bNameU "*-ELEVATION"))
                      "ELEVATION")
                     ;; 3. Generic block name fallback
                     ((wcmatch bNameU "*SECTION*")
                      "SECTION")
                     ((wcmatch bNameU "*ELEVATION*")
                      "ELEVATION")
                     ;; 4. Loose top-level REGION in standalone R2L defaults to SECTION
                     ((null blkName)
                      "SECTION")
                     (T nil)))
     (if role
       (_R2L:SetRegRoleXData ent role)
     )
     role
    )
  )
)

;; _R2L:DeleteEntitySafe - Safely deletes an ENAME or VLA-OBJECT via ActiveX
(defun _R2L:DeleteEntitySafe (entOrObj / obj)
  (if entOrObj
    (progn
      (setq obj (if (= (type entOrObj) 'ENAME)
                  (vl-catch-all-apply 'vlax-ename->vla-object (list entOrObj))
                  entOrObj))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)))
        (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Delete (list obj))))
        nil
      )
    )
    nil
  )
)

;; _R2L:DeleteLooseGenHatchesForRegs - Removes previously R2L-generated top-level hatches
;; whose XData tag matches any handle in regHandles (prevents duplicates on repeat loose R2L).
(defun _R2L:DeleteLooseGenHatchesForRegs (regHandles / targetTags h ss i ent tag cnt)
  (setq cnt 0)
  (if regHandles
    (progn
      (setq targetTags nil)
      (foreach h regHandles
        (if (and h (= (type h) 'STR) (> (strlen h) 0))
          (setq targetTags (cons (strcat "SEC:"  (strcase h))
                                 (cons (strcat "ELEV:" (strcase h)) targetTags)))
        )
      )
      (if (and targetTags
               (setq ss (ssget "_X" (list '(0 . "HATCH") (list -3 (list *R2L-XD-GEN-HATCH*))))))
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  tag (_R2L:GetGenHatchXData ent))
            (if (and tag (member tag targetTags))
              (if (_R2L:DeleteEntitySafe ent)
                (setq cnt (1+ cnt))
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  cnt
)

;; _R2L:ResolveAnsi31Orientation - Inspects a VLA object's 2D bounding box and returns
;; the auto-aligned pattern & angle for ANSI31 hatches:
;;   Square (|dx - dy| <= max(1e-3, 0.01 * max(dx, dy))) -> ("ANSI37" 0.0   'SQUARE)
;;   Tall   (dy > dx)                                   -> ("ANSI31" 45.0  'VERTICAL)
;;   Wide   (dx > dy)                                   -> ("ANSI31" 315.0 'HORIZONTAL)
;; Note: ANSI31 is natively slanted at 45 deg, so +45 deg = vertical lines (90 deg)
;; and 315 deg (-45 deg normalized to [0, 360)) = horizontal lines (0 deg).
;; Returns nil if bounding box cannot be read or is degenerate.
(defun _R2L:ResolveAnsi31Orientation (vlaObj / bbRes minPt maxPt minL maxL dx dy maxDim tol)
  (if (and vlaObj (not (vl-catch-all-error-p vlaObj)) (= (type vlaObj) 'VLA-OBJECT)
           (not (vlax-erased-p vlaObj)))
    (progn
      (setq bbRes (vl-catch-all-apply 'vla-GetBoundingBox (list vlaObj 'minPt 'maxPt)))
      (if (and (not (vl-catch-all-error-p bbRes)) minPt maxPt)
        (progn
          (setq minL   (vl-catch-all-apply 'vlax-safearray->list (list minPt))
                maxL   (vl-catch-all-apply 'vlax-safearray->list (list maxPt)))
          (if (and (listp minL) (listp maxL) (>= (length minL) 2) (>= (length maxL) 2))
            (progn
              (setq dx     (abs (- (float (car maxL))  (float (car minL))))
                    dy     (abs (- (float (cadr maxL)) (float (cadr minL))))
                    maxDim (max dx dy))
              (if (> maxDim 1e-6)
                (progn
                  (setq tol (max 1e-3 (* 0.01 maxDim)))
                  (cond
                    ((<= (abs (- dx dy)) tol) (list "ANSI37" 0.0   'SQUARE))
                    ((> dy dx)                (list "ANSI31" 45.0  'VERTICAL))
                    (T                        (list "ANSI31" 315.0 'HORIZONTAL))
                  )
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
    nil
  )
)

;; _R2L:AutoAlignExistingAnsi31Hatch - Applies ANSI31 auto-alignment to a pre-existing
;; non-R2L AcDbHatch via pure ActiveX (zero entmod). Only modifies hatches whose current
;; PatternName is ANSI31. Preserves PatternScale when switching square hatches to ANSI37.
;; Returns 'VERTICAL, 'HORIZONTAL, 'SQUARE on success, or nil if skipped/failed.
(defun _R2L:AutoAlignExistingAnsi31Hatch (hEnt / hObj oName patName alignSpec
                                                 targetPat targetDeg targetTag
                                                 oldScale r1 r2 r3 r4)
  (if (and hEnt (= (type hEnt) 'ENAME))
    (progn
      (setq hObj (vl-catch-all-apply 'vlax-ename->vla-object (list hEnt)))
      (if (and hObj (not (vl-catch-all-error-p hObj)) (= (type hObj) 'VLA-OBJECT)
               (not (vlax-erased-p hObj)) (vlax-write-enabled-p hObj)
               (not (vl-catch-all-error-p (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list hObj)))))
               (= oName "AcDbHatch")
               (not (vl-catch-all-error-p (setq patName (vl-catch-all-apply 'vla-get-PatternName (list hObj)))))
               (= (type patName) 'STR)
               (= (strcase (vl-string-trim " \t" patName)) "ANSI31")
               (setq alignSpec (_R2L:ResolveAnsi31Orientation hObj)))
        (progn
          (setq targetPat (nth 0 alignSpec)
                targetDeg (nth 1 alignSpec)
                targetTag (nth 2 alignSpec)
                r1        nil
                r2        nil
                r3        nil)
          (if (= targetPat "ANSI37")
            (progn
              (setq oldScale (vl-catch-all-apply 'vla-get-PatternScale (list hObj))
                    r1       (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "ANSI37")))
              (if (and (not (vl-catch-all-error-p r1))
                       (numberp oldScale) (> (float oldScale) 0.0))
                (setq r2 (vl-catch-all-apply 'vla-put-PatternScale (list hObj (float oldScale))))
              )
              (if (not (vl-catch-all-error-p r1))
                (setq r3 (vl-catch-all-apply 'vla-put-PatternAngle (list hObj 0.0)))
              )
            )
            (setq r3 (vl-catch-all-apply 'vla-put-PatternAngle (list hObj (* targetDeg (/ pi 180.0)))))
          )
          (if (and (not (vl-catch-all-error-p r1))
                   (not (vl-catch-all-error-p r2))
                   (not (vl-catch-all-error-p r3)))
            (progn
              (setq r4 (vl-catch-all-apply 'vla-Evaluate (list hObj)))
              (if (not (vl-catch-all-error-p r4)) targetTag nil)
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

;; _R2L:GetRegionPlaneInfo - Extracts (list normVariant elevReal) from an AcDbRegion
;; so a newly created AcDbHatch can be aligned to the region's exact WCS plane
;; regardless of the user's active UCS, flipped (0,0,-1) normals, or Z elevation.
(defun _R2L:GetRegionPlaneInfo (regVla / nVar nVal nList bbRes minPt maxPt minL maxL
                                         px py pz elev)
  (setq nVar (vl-catch-all-apply 'vla-get-Normal (list regVla)))
  (if (and nVar (not (vl-catch-all-error-p nVar)))
    (progn
      (setq nVal  (vl-catch-all-apply 'vlax-variant-value (list nVar))
            nList (if (and nVal (not (vl-catch-all-error-p nVal)))
                    (vl-catch-all-apply 'vlax-safearray->list (list nVal))
                    nil))
      (if (and (listp nList) (= (length nList) 3))
        (progn
          (setq elev  0.0
                bbRes (vl-catch-all-apply 'vla-GetBoundingBox (list regVla 'minPt 'maxPt)))
          (if (and (not (vl-catch-all-error-p bbRes)) minPt maxPt)
            (progn
              (setq minL (vl-catch-all-apply 'vlax-safearray->list (list minPt))
                    maxL (vl-catch-all-apply 'vlax-safearray->list (list maxPt)))
              (if (and (listp minL) (listp maxL) (>= (length minL) 3) (>= (length maxL) 3))
                (setq px   (* 0.5 (+ (float (nth 0 minL)) (float (nth 0 maxL))))
                      py   (* 0.5 (+ (float (nth 1 minL)) (float (nth 1 maxL))))
                      pz   (* 0.5 (+ (float (nth 2 minL)) (float (nth 2 maxL))))
                      elev (+ (* px (float (nth 0 nList)))
                              (* py (float (nth 1 nList)))
                              (* pz (float (nth 2 nList)))))
              )
            )
          )
          (list nVar elev)
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:SplitDisjointRegion - Attempts to split a multi-island (disjoint) AcDbRegion into
;; individual single-body AcDbRegion temp copies via vla-Copy + vla-Explode.
;; Returns a list of temporary AcDbRegion VLA-OBJECTs (caller MUST delete them all),
;; or nil if srcReg is already a single connected region (all temp entities cleaned up).
(defun _R2L:SplitDisjointRegion (srcReg / tmpCopy expRes expVal expList subRegs oName item)
  (setq subRegs nil
        tmpCopy (vl-catch-all-apply 'vla-Copy (list srcReg)))
  (if (and tmpCopy (not (vl-catch-all-error-p tmpCopy)) (= (type tmpCopy) 'VLA-OBJECT))
    (progn
      (setq expRes (vl-catch-all-apply 'vla-Explode (list tmpCopy)))
      (_R2L:DeleteEntitySafe tmpCopy)
      (if (and expRes (not (vl-catch-all-error-p expRes)))
        (progn
          (setq expVal  (vl-catch-all-apply 'vlax-variant-value (list expRes))
                expList (if (and expVal (not (vl-catch-all-error-p expVal)))
                          (vl-catch-all-apply 'vlax-safearray->list (list expVal))
                          nil))
          (if (and (listp expList) (> (length expList) 0))
            (progn
              (foreach item expList
                (if (and item (= (type item) 'VLA-OBJECT) (not (vlax-erased-p item)))
                  (progn
                    (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list item)))
                    (if (and (not (vl-catch-all-error-p oName)) (= oName "AcDbRegion"))
                      (setq subRegs (cons item subRegs))
                      (_R2L:DeleteEntitySafe item)
                    )
                  )
                )
              )
              (setq subRegs (reverse subRegs))
            )
          )
        )
      )
    )
  )
  subRegs
)

;; _R2L:CreateHatchFromRegion - Creates fresh non-associative (:vlax-false) AcDbHatch(es)
;; directly inside ownerObj from a matched AcDbRegion (Step 3).
;; Pure ActiveX ONLY (zero entmod on AcDbHatch, zero CANNOSCALE lookup).
;; Automatically aligns hatch Normal & Elevation to the region's WCS plane (UCS-safe),
;; splits disjoint multi-island AcDbRegions via temporary copy+explode when needed,
;; and reports exact ActiveX failure reasons in warnMsg.
;;   regionRole:
;;     "ELEVATION" -> SOLID hatch on targetLay, Color=ByLayer, ENTITY_PROPS, HATCH_TRANSP
;;     "SECTION"   -> Row pattern (NONE/blank -> SOLID) with HScale * HATCH_SCALE_MULT,
;;                    HRot (or ANSI31 auto-align H/V/ANSI37 when enabled), targetLay,
;;                    ENTITY_PROPS, HATCH_COLOR, HATCH_TRANSP
;; Returns (list okFlag outcomeTag warnMsg)
(defun _R2L:CreateHatchFromRegion (doc ownerObj regEnt rowSpec r2lSettings patType regionRole /
                                       targetLay rawPat baseScale rotDeg scaleMult transpStr
                                       colorSpec propsMode autoAlign regObj oName regHandle
                                       outcome warnMsg ok
                                       directRes subRegs subR subRes subOk subOut subWarn
                                       anyOk anyFallback firstWarn
                                       _MakeHatchForReg _FinishHatchObj _HatchSingleReg)
  (setq targetLay (nth 0 rowSpec)
        rawPat    (strcase (vl-string-trim " \t" (if (nth 7 rowSpec) (nth 7 rowSpec) "")))
        baseScale (if (and (numberp (nth 8 rowSpec)) (> (nth 8 rowSpec) 0.0)) (float (nth 8 rowSpec)) 1.0)
        rotDeg    (if (numberp (nth 9 rowSpec)) (float (nth 9 rowSpec)) 0.0)
        scaleMult (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT"  0.2)
        transpStr (_R2L:SettingGet r2lSettings "HATCH_TRANSP"      "50")
        colorSpec (if (setq colorSpec (_R2L:ParseHatchColorSpec (_R2L:SettingGet r2lSettings "HATCH_COLOR" "8")))
                    colorSpec
                    (list 'ACI 8 "8"))
        propsMode (_R2L:SettingGet r2lSettings "ENTITY_PROPS"      "BYBLOCK")
        autoAlign (_R2L:SettingGet r2lSettings "AUTO_ALIGN_ANSI31" T)
        outcome   'CREATED
        warnMsg   nil
        ok        nil)

  (if (or (not (numberp scaleMult)) (<= scaleMult 0.0)) (setq scaleMult 1.0))

  ;; Helper 1: build & evaluate a single non-associative AcDbHatch aligned to targetReg's plane.
  ;; Returns (list hObj errDetailStr). Deletes newH on any error.
  (defun _MakeHatchForReg (targetReg pType pName scVal angVal /
                           newH planeInfo loopArr r1 r2 r3 r4 errStr)
    (setq newH (vl-catch-all-apply 'vla-AddHatch (list ownerObj pType pName :vlax-false)))
    (if (or (null newH) (vl-catch-all-error-p newH) (/= (type newH) 'VLA-OBJECT))
      (list nil (strcat "AddHatch: " (if (vl-catch-all-error-p newH) (vl-catch-all-error-message newH) "null")))
      (progn
        ;; Align hatch OCS Normal & Elevation to targetReg's WCS plane (immune to active UCS & flipped normals)
        (setq planeInfo (_R2L:GetRegionPlaneInfo targetReg))
        (if planeInfo
          (progn
            (vl-catch-all-apply 'vla-put-Normal    (list newH (nth 0 planeInfo)))
            (vl-catch-all-apply 'vla-put-Elevation (list newH (nth 1 planeInfo)))
          )
        )
        (setq loopArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
        (vlax-safearray-put-element loopArr 0 targetReg)
        (setq r1 (vl-catch-all-apply 'vla-AppendOuterLoop (list newH loopArr)))
        (if (vl-catch-all-error-p r1)
          (progn
            (setq errStr (strcat "AppendOuterLoop: " (vl-catch-all-error-message r1)))
            (_R2L:DeleteEntitySafe newH)
            (list nil errStr)
          )
          (progn
            (setq r2 nil r3 nil)
            (if (/= (strcase pName) "SOLID")
              (progn
                (setq r2 (vl-catch-all-apply 'vla-put-PatternScale (list newH (max 1e-4 (float scVal))))
                      r3 (vl-catch-all-apply 'vla-put-PatternAngle (list newH (float angVal))))
              )
            )
            (cond
              ((vl-catch-all-error-p r2)
               (setq errStr (strcat "PatternScale: " (vl-catch-all-error-message r2)))
               (_R2L:DeleteEntitySafe newH)
               (list nil errStr))
              ((vl-catch-all-error-p r3)
               (setq errStr (strcat "PatternAngle: " (vl-catch-all-error-message r3)))
               (_R2L:DeleteEntitySafe newH)
               (list nil errStr))
              (T
               (setq r4 (vl-catch-all-apply 'vla-Evaluate (list newH)))
               (if (vl-catch-all-error-p r4)
                 (progn
                   (setq errStr (strcat "Evaluate: " (vl-catch-all-error-message r4)))
                   (_R2L:DeleteEntitySafe newH)
                   (list nil errStr)
                 )
                 (list newH nil)
               )
              )
            )
          )
        )
      )
    )
  )

  ;; Helper 2: apply layer, props, color, transparency & R2L XData tag to a newly created hatch
  (defun _FinishHatchObj (hObj isElev)
    (vl-catch-all-apply 'vla-put-Layer (list hObj targetLay))
    (_R2L:SetEntityInheritProps hObj propsMode)
    (if isElev
      (_R2L:SetEntityColorByLayer hObj)
      (_R2L:ApplyHatchColorSpec hObj colorSpec)
    )
    (_R2L:SetEntityTransparencyValue hObj transpStr)
    (_R2L:SetGenHatchXData hObj (strcat (if isElev "ELEV:" "SEC:") regHandle))
  )

  ;; Helper 3: hatch one AcDbRegion object (ELEVATION or SECTION); returns (list okFlag outcomeTag warnMsg)
  (defun _HatchSingleReg (targetReg / res1 res2 hObj err1 err2
                                      effPat effPatType effRotDeg alignSpec effScale angRad
                                      sOk sOut sWarn)
    (setq sOk nil sOut 'FAILED sWarn nil)
    (if (= regionRole "ELEVATION")
      (progn
        (setq res1 (_MakeHatchForReg targetReg 1 "SOLID" 1.0 0.0)
              hObj (nth 0 res1)
              err1 (nth 1 res1))
        (if hObj
          (progn
            (_FinishHatchObj hObj T)
            (setq sOk T sOut 'ELEV_SOLID)
          )
          (setq sOut 'FAILED
                sWarn (strcat "elevation SOLID failed" (if err1 (strcat " (" err1 ")") "")))
        )
      )
      (progn
        ;; SECTION region hatch creation
        (cond
          ((or (= rawPat "") (= rawPat "NONE"))
           (setq res1 (_MakeHatchForReg targetReg 1 "SOLID" 1.0 0.0)
                 hObj (nth 0 res1)
                 err1 (nth 1 res1))
           (if hObj
             (setq sOut 'NONE_TO_SOLID)
             (setq sOut 'FAILED
                   sWarn (strcat "section SOLID failed" (if err1 (strcat " (" err1 ")") "")))
           )
          )
          ((= rawPat "SOLID")
           (setq res1 (_MakeHatchForReg targetReg 1 "SOLID" 1.0 0.0)
                 hObj (nth 0 res1)
                 err1 (nth 1 res1))
           (if hObj
             (setq sOut 'CREATED)
             (setq sOut 'FAILED
                   sWarn (strcat "section SOLID failed" (if err1 (strcat " (" err1 ")") "")))
           )
          )
          ((null patType)
           (setq res1 (_MakeHatchForReg targetReg 1 "SOLID" 1.0 0.0)
                 hObj (nth 0 res1)
                 err1 (nth 1 res1))
           (if hObj
             (setq sOut 'FALLBACK_SOLID
                   sWarn (strcat "pattern '" rawPat "' not found -> SOLID"))
             (setq sOut 'FAILED
                   sWarn (strcat "pattern '" rawPat "' not found and SOLID fallback failed"
                                 (if err1 (strcat " (" err1 ")") "")))
           )
          )
          (T
           (setq effPat     rawPat
                 effPatType patType
                 effRotDeg  rotDeg)
           (if (and autoAlign (= rawPat "ANSI31")
                    (setq alignSpec (_R2L:ResolveAnsi31Orientation targetReg)))
             (setq effPat     (nth 0 alignSpec)
                   effRotDeg  (nth 1 alignSpec)
                   effPatType (if (= effPat "ANSI37") 1 patType))
           )
           (setq effScale (max 1e-4 (* baseScale (float scaleMult)))
                 angRad   (* effRotDeg (/ pi 180.0))
                 res1     (_MakeHatchForReg targetReg effPatType effPat effScale angRad)
                 hObj     (nth 0 res1)
                 err1     (nth 1 res1))
           (if hObj
             (setq sOut 'CREATED)
             (progn
               (setq res2 (_MakeHatchForReg targetReg 1 "SOLID" 1.0 0.0)
                     hObj (nth 0 res2)
                     err2 (nth 1 res2))
               (if hObj
                 (setq sOut 'FALLBACK_SOLID
                       sWarn (strcat "pattern '" effPat "' failed -> SOLID"
                                     (if err1 (strcat " (" err1 ")") "")))
                 (setq sOut 'FAILED
                       sWarn (strcat "pattern '" effPat "' and SOLID fallback failed"
                                     (if err2 (strcat " (" err2 ")")
                                       (if err1 (strcat " (" err1 ")") ""))))
               )
             )
           )
          )
        )
        (if hObj
          (progn
            (_FinishHatchObj hObj nil)
            (setq sOk T)
          )
        )
      )
    )
    (list sOk sOut sWarn)
  )

  (if (and ownerObj (not (vl-catch-all-error-p ownerObj)) (= (type ownerObj) 'VLA-OBJECT)
           regEnt (= (type regEnt) 'ENAME) targetLay (tblsearch "LAYER" targetLay)
           (member regionRole '("SECTION" "ELEVATION")))
    (progn
      (_R2L:EnsureLayerUnlocked doc targetLay)
      (setq regObj (vl-catch-all-apply 'vlax-ename->vla-object (list regEnt)))
      (if (and regObj
               (not (vl-catch-all-error-p regObj))
               (= (type regObj) 'VLA-OBJECT)
               (not (vlax-erased-p regObj))
               (vlax-read-enabled-p regObj)
               (not (vl-catch-all-error-p (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list regObj)))))
               (= oName "AcDbRegion"))
        (progn
          (setq regHandle (vl-catch-all-apply 'vla-get-Handle (list regObj)))
          (if (or (vl-catch-all-error-p regHandle) (/= (type regHandle) 'STR))
            (setq regHandle "")
          )

          ;; Attempt 1: direct hatch on regObj (with UCS/Normal/Elevation alignment)
          (setq directRes (_HatchSingleReg regObj)
                ok        (nth 0 directRes)
                outcome   (nth 1 directRes)
                warnMsg   (nth 2 directRes))

          ;; Attempt 2: if direct hatch failed, check if regObj is a disjoint multi-island AcDbRegion
          ;; and hatch each split sub-region individually (cleaning up all temporary copies)
          (if (not ok)
            (progn
              (setq subRegs (_R2L:SplitDisjointRegion regObj))
              (if subRegs
                (progn
                  (setq anyOk nil anyFallback nil firstWarn nil)
                  (foreach subR subRegs
                    (setq subRes  (_HatchSingleReg subR)
                          subOk   (nth 0 subRes)
                          subOut  (nth 1 subRes)
                          subWarn (nth 2 subRes))
                    (if subOk (setq anyOk T))
                    (if (eq subOut 'FALLBACK_SOLID) (setq anyFallback T))
                    (if (and subWarn (null firstWarn)) (setq firstWarn subWarn))
                    (_R2L:DeleteEntitySafe subR)
                  )
                  (if anyOk
                    (setq ok      T
                          outcome (cond
                                    ((= regionRole "ELEVATION") 'ELEV_SOLID)
                                    (anyFallback                'FALLBACK_SOLID)
                                    (T                          'CREATED))
                          warnMsg firstWarn)
                  )
                )
              )
            )
          )
        )
        (setq outcome 'FAILED warnMsg "invalid or erased AcDbRegion")
      )
    )
    (setq outcome 'FAILED warnMsg "invalid owner, layer, or region role")
  )
  (list ok outcome warnMsg)
)

(defun _R2L:IncrementAssocCount (key alist / pair)
  (if (setq pair (assoc key alist))
    (subst (cons key (1+ (cdr pair))) pair alist)
    (append alist (list (cons key 1)))
  )
)

(defun _R2L:IsEditableBlockDefP (blkDef)
  (and blkDef
       (not (vl-catch-all-error-p blkDef))
       (= (type blkDef) 'VLA-OBJECT)
       (not (and (vlax-property-available-p blkDef 'IsLayout)
                 (= (vla-get-IsLayout blkDef) :vlax-true)))
       (not (and (vlax-property-available-p blkDef 'IsXref)
                 (= (vla-get-IsXref blkDef) :vlax-true)))
       (not (and (vlax-property-available-p blkDef 'IsFromExternalReference)
                 (= (vlax-get-property blkDef 'IsFromExternalReference) :vlax-true)))
       (not (and (vlax-property-available-p blkDef 'IsFromOverlayReference)
                 (= (vlax-get-property blkDef 'IsFromOverlayReference) :vlax-true))))
)

;;; --------------------------------------------------------------------------
;;; 7. AUTO2DPROJECTOR STAGING MTEXT & A2B INTEGRATION API
;;; --------------------------------------------------------------------------

(defun a2d:r2l-stage-layer-name ()
  (if (fboundp 'a2d:layer-name)
    (a2d:layer-name "STAGE")
    "A2D-STAGE"
  )
)

(defun a2d:r2l-read-mtext-raw (mtObj / txt en ed pair)
  (setq txt (vl-catch-all-apply 'vla-get-TextString (list mtObj)))
  (if (and (not (vl-catch-all-error-p txt)) (= (type txt) 'STR))
    txt
    (progn
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list mtObj)))
      (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
        (progn
          (setq txt "")
          (foreach pair ed
            (if (or (= (car pair) 3) (= (car pair) 1))
              (setq txt (strcat txt (cdr pair)))
            )
          )
          txt
        )
        ""
      )
    )
  )
)

(defun a2d:r2l-collect-mtexts (ownerFilterOrNil / stageLay ss i ent vlaObj meta h res)
  (setq stageLay (a2d:r2l-stage-layer-name)
        ss       (ssget "_X" (list '(0 . "MTEXT") '(410 . "Model") (cons 8 stageLay)))
        res      nil)
  (if (and ss (fboundp 'stage:read-meta))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (and vlaObj (not (vl-catch-all-error-p vlaObj))
                 (if (fboundp 'util:live-vla-p) (util:live-vla-p vlaObj) (not (vlax-erased-p vlaObj))))
          (progn
            (setq meta (stage:read-meta vlaObj))
            (if (and meta
                     (= (strcase (vl-princ-to-string (cdr (assoc 'kind meta)))) "R2L")
                     (or (null ownerFilterOrNil)
                         (= (cdr (assoc 'owner meta)) ownerFilterOrNil)))
              (progn
                (setq h (vla-get-Handle vlaObj))
                (setq res (cons (list (cons 'obj vlaObj)
                                      (cons 'handle h)
                                      (cons 'meta meta))
                                res))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

(defun a2d:r2l-find-owner-mtext (ownerHandle)
  (car (a2d:r2l-collect-mtexts ownerHandle))
)

(defun a2d:r2l-clear-owner-mtexts (ownerHandleOrNil / items it cnt obj)
  (setq items (a2d:r2l-collect-mtexts ownerHandleOrNil)
        cnt   0)
  (foreach it items
    (setq obj (cdr (assoc 'obj it)))
    (if (fboundp 'util:safe-delete)
      (util:safe-delete obj)
      (vl-catch-all-apply 'vla-Delete (list obj))
    )
    (setq cnt (1+ cnt))
  )
  cnt
)

(defun a2d:r2l-read-mtext-plain (mtObj)
  (_R2L:StripMTextFormatting (a2d:r2l-read-mtext-raw mtObj))
)

;; a2d:r2l-read-mtext - Reads and parses an R2L MText entity ([ R2L SETTINGS ] + layer rows).
;; Returns (list uniqueRows lookup r2lSettings plainText invalidCount dupRgb dupName entries)
(defun a2d:r2l-read-mtext (mtObj / meta legacyCreate plain parsedEx entries invalidCount
                                   parsedSettings baseSettings effSettings built)
  (setq meta           (if (fboundp 'stage:read-meta) (stage:read-meta mtObj) nil)
        legacyCreate   (if (and meta (= (strcase (vl-princ-to-string (cdr (assoc 'view-key meta)))) "0"))
                         nil
                         T)
        plain          (a2d:r2l-read-mtext-plain mtObj)
        parsedEx       (_R2L:ParseLayerTextEx plain)
        entries        (nth 1 parsedEx)
        invalidCount   (nth 2 parsedEx)
        parsedSettings (nth 3 parsedEx)
        baseSettings   (_R2L:SettingSet (_R2L:DefaultSettings) "CREATE_HATCHES" legacyCreate)
        effSettings    (_R2L:MergeSettings baseSettings parsedSettings)
        built          (_R2L:BuildTables entries))
  (list (nth 0 built)  ;; uniqueRows
        (nth 1 built)  ;; lookup
        effSettings    ;; r2lSettings alist
        plain          ;; plainText
        invalidCount   ;; invalidCount
        (nth 2 built)  ;; dupRgb
        (nth 3 built)  ;; dupName
        entries)       ;; ordered entries
)

;; a2d:r2l-spawn-mtext - Creates (or replaces at insPtOverrideOrNil) an editable multi-color
;; R2L MText card ([ R2L SETTINGS ] + 12-column layer table) on layer A2D-STAGE.
;; Shares the stage Y-span cleanly below CFG (~50% remaining share) and clamps via bbox calibration
;; so the combined CFG + R2L stack always stays alongside the stage's side!
(defun a2d:r2l-spawn-mtext (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                            entries r2lSettings insPtOverrideOrNil txtHOverrideOrNil /
                            stageBB stageMinP stageMaxP stageW stageH gapX cfgRec cfgH
                            insPt remH txtH effSettings createFlag bodyStr mtObj bb curMtH
                            meta stageLay)
  (setq stageBB     (if (fboundp 'stage:get-stage-bbox)
                      (stage:get-stage-bbox ownerHandle minP maxP)
                      (list minP maxP))
        stageMinP   (car stageBB)
        stageMaxP   (cadr stageBB)
        stageW      (max 10.0 (- (car stageMaxP)  (car stageMinP)))
        stageH      (max 10.0 (- (cadr stageMaxP) (cadr stageMinP)))
        gapX        (max 2.0 (* 0.08 (min stageW stageH)))
        cfgRec      (if (fboundp 'a2d:cfg-find-owner-mtext)
                      (a2d:cfg-find-owner-mtext ownerHandle)
                      nil)
        cfgH        (if cfgRec
                      (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj cfgRec))))
                      nil))
  (if (or (vl-catch-all-error-p cfgH) (not (numberp cfgH)) (<= cfgH 0.0))
    (setq cfgH nil)
  )
  (setq insPt       (cond
                      (insPtOverrideOrNil insPtOverrideOrNil)
                      ((fboundp 'a2d:cfg-next-stack-point)
                       (a2d:cfg-next-stack-point ownerHandle minP maxP))
                      (T (list (+ (car stageMaxP) gapX)
                               (cadr stageMaxP)
                               (caddr stageMinP))))
        remH        (max (* 0.25 stageH) (- (float (cadr insPt)) (float (cadr stageMinP))))
        txtH        (cond
                      ((and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0))
                       (float txtHOverrideOrNil))
                      (cfgH (float cfgH))
                      (T (max 0.25 (/ (* 0.50 stageH) 36.0))))
        effSettings (_R2L:MergeSettings (_R2L:DefaultSettings) r2lSettings)
        createFlag  (_R2L:SettingGet effSettings "CREATE_HATCHES" T)
        stageLay    (a2d:r2l-stage-layer-name)
        bodyStr     (_R2L:FormatMTextTable entries txtH rawName effSettings))

  (a2d:r2l-clear-owner-mtexts ownerHandle)

  (setq mtObj (vla-AddMText mspace
                (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))
                0.0
                bodyStr))
  (vl-catch-all-apply 'vla-put-Layer             (list mtObj stageLay))
  (vl-catch-all-apply 'vla-put-AttachmentPoint   (list mtObj 1))
  (vl-catch-all-apply 'vla-put-InsertionPoint    (list mtObj (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))))
  (vl-catch-all-apply 'vla-put-Height            (list mtObj txtH))
  (vl-catch-all-apply 'vla-put-Width             (list mtObj 0.0))
  (vl-catch-all-apply 'vla-put-LineSpacingStyle  (list mtObj 1))
  (vl-catch-all-apply 'vla-put-LineSpacingFactor (list mtObj 1.35))
  (_R2L:SetEntityColorRgb mtObj (+ (* 220 65536) (* 232 256) 248))
  (_R2L:ApplyMTextBackgroundMask mtObj)

  ;; 1-pass Y-height fit so R2L never overflows past stageMinY (always stays alongside stage's side!)
  (if (not (and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0)))
    (progn
      (setq bb (if (fboundp 'geom:get-bbox) (geom:get-bbox mtObj) nil))
      (if (and bb (listp (car bb)) (listp (cadr bb)))
        (progn
          (setq curMtH (- (float (cadr (cadr bb))) (float (cadr (car bb)))))
          (if (and (> curMtH 1e-4)
                   (or (> curMtH (* 1.01 remH))
                       (and (null cfgH) (> (abs (- curMtH (* 0.50 stageH))) (* 0.02 stageH)))))
            (progn
              (setq txtH    (max 0.25 (* txtH (/ (if cfgH remH (* 0.50 stageH)) curMtH)))
                    bodyStr (_R2L:FormatMTextTable entries txtH rawName effSettings))
              (vl-catch-all-apply 'vla-put-Height     (list mtObj txtH))
              (vl-catch-all-apply 'vla-put-TextString (list mtObj bodyStr))
              (vl-catch-all-apply 'vla-put-Width      (list mtObj 0.0))
              (_R2L:ApplyMTextBackgroundMask mtObj)
            )
          )
        )
      )
    )
  )

  (if (fboundp 'stage:set-meta)
    (progn
      (setq meta (list
                   (cons 'owner         ownerHandle)
                   (cons 'kind          "R2L")
                   (cons 'code          "R2L")
                   (cons 'view-key      (if createFlag "1" "0"))
                   (cons 'parent-handle "")
                   (cons 'raw-name      rawName)
                   (cons 'members-csv   membersCsv)
                   (cons 'base-hw       txtH)
                   (cons 'base-hh       txtH)
                   (cons 'mag           1.0)
                   (cons 'color-idx     0)
                   (cons 'anchor-3d     center3d)
                   (cons 'aux-vec       '(0.0 0.0 1.0))))
      (stage:set-meta mtObj meta)
    )
  )
  mtObj
)

;; _R2L:ResolveRegionOwner - Resolves the VLA AcadBlock container owning regEnt (64-bit safe)
(defun _R2L:ResolveRegionOwner (doc blocks inBlkName regEnt / ownerObj ed tabName layObj)
  (if (and inBlkName (= (type inBlkName) 'STR) (> (strlen inBlkName) 0))
    (progn
      (setq ownerObj (vl-catch-all-apply 'vla-Item (list blocks inBlkName)))
      (if (and ownerObj (not (vl-catch-all-error-p ownerObj))) ownerObj nil)
    )
    (progn
      (setq ed      (if (and regEnt (= (type regEnt) 'ENAME)) (entget regEnt) nil)
            tabName (if ed (cdr (assoc 410 ed)) "Model"))
      (if (or (null tabName) (= (strcase tabName) "MODEL"))
        (vl-catch-all-apply 'vla-get-ModelSpace (list doc))
        (progn
          (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layouts doc) tabName)))
          (if (and layObj (not (vl-catch-all-error-p layObj)))
            (vl-catch-all-apply 'vla-get-Block (list layObj))
            (vl-catch-all-apply 'vla-get-ModelSpace (list doc))
          )
        )
      )
    )
  )
)

;; a2d:r2l-apply-to-assembly-ex - Runs RGB-to-Layer on 2D projected geometry blocks owned by
;; one staged assembly, reading its editable R2L MText directly (zero prompts).
;; Uses *R2L-XD-SYNC-SIG* signature caching on the R2L MText and per-view INSERTs:
;;   - When R2L MText is unchanged and no views were rebuilt (and forceFullP=nil): skips completely!
;;   - When R2L MText is unchanged and only some views were rebuilt: syncs ONLY rebuilt views!
;;   - When R2L MText changed or forceFullP=T (A2BR): syncs layers + all views & re-beautifies MText.
(defun a2d:r2l-apply-to-assembly-ex (doc ownerHandle viewCodes targetScale forceFullP /
                                     mtRec mtObj mtMeta mtRawName mtCurH parsed
                                     uniqueRows lookup labLookup r2lSettings createHatches overwriteLayers propsMode autoFillMissing rgbTol
                                     scaleMult transpStr colorStr
                                     invalidCount dupRgb dupName entries blocks
                                     r2lSig prevMtSig mtChangedP missingLayerP needLayerSync
                                     vc viewEnts allViewObjs vObj vEnt vEd vSig vcDirty dirtyViewObjs
                                     syncedViewCount cachedViewCount
                                     autoFilledCount src3dEnts hintMap3D afScanObjs afNamesU afRes afGenRows afMergeRes builtAf
                                     previouslyLocked syncedLayerKeys
                                     newLayerCount overwroteLayerCount keptLayerCount failedLayerCount layerWarnings
                                     rowSpec layName syncRes statusTag warnMsg
                                     scannedCount totalRelayered totalReverted failedEntityCount
                                     staleGenHatches staleDeleted regionQueue patCache
                                     secHatchesCreated elevHatchesCreated
                                     hatchesFallbackSolid hatchesFailed hatchWarnings
                                     unmatchedCounts processedBlocks modifiedBlockNames
                                     layColorCache blkLayU blkName effName vColRes vCol vLayRes vLay
                                     stItem rItem rEnt rRow rBlk rRole ownerObj patLookup patType
                                     hRes hOk hOutcome hWarn warnKey
                                     finalLockList lName newBody prevNomutt
                                     _ProcessViewSubEntity _ProcessViewBlockDef)
  (setq mtRec (a2d:r2l-find-owner-mtext ownerHandle))
  (if (null mtRec)
    nil
    (progn
      (setq mtObj           (cdr (assoc 'obj mtRec))
            mtMeta          (cdr (assoc 'meta mtRec))
            mtRawName       (if mtMeta (cdr (assoc 'raw-name mtMeta)) "")
            parsed          (a2d:r2l-read-mtext mtObj)
            uniqueRows      (nth 0 parsed)
            lookup          (nth 1 parsed)
            r2lSettings     (nth 2 parsed)
            invalidCount    (nth 4 parsed)
            dupRgb          (nth 5 parsed)
            dupName         (nth 6 parsed)
            entries         (nth 7 parsed)
            createHatches   (_R2L:SettingGet r2lSettings "CREATE_HATCHES"    T)
            overwriteLayers (_R2L:SettingGet r2lSettings "OVERWRITE_LAYERS"  nil)
            propsMode       (_R2L:SettingGet r2lSettings "ENTITY_PROPS"      "BYBLOCK")
            autoFillMissing (_R2L:SettingGet r2lSettings "AUTO_FILL_MISSING" nil)
            rgbTol          (_R2L:SettingGet r2lSettings "RGB_TOLERANCE"     0)
            scaleMult       (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT"  0.2)
            transpStr       (_R2L:SettingGet r2lSettings "HATCH_TRANSP"      "50")
            colorStr        (_R2L:SettingGet r2lSettings "HATCH_COLOR"       "8")
            autoFilledCount 0)
      (if (and (null uniqueRows) (not autoFillMissing))
        (progn
          (princ (strcat "\n[A2D-R2L WARN] Editable R2L MText has no valid layer rows"
                         (if (> invalidCount 0) (strcat " (" (itoa invalidCount) " invalid line(s))") "")
                         ". Skipping RGB-to-Layer."))
          nil
        )
        (progn
          ;; Compute R2L signature & partition view entities into dirty vs cached (pure read-only check!)
          (setq r2lSig          (_R2L:ComputeR2LSig r2lSettings uniqueRows)
                prevMtSig       (_R2L:GetSyncSigXData mtObj)
                mtChangedP      (or forceFullP (null prevMtSig) (/= prevMtSig r2lSig))
                missingLayerP   (not (vl-every '(lambda (r) (tblsearch "LAYER" (nth 0 r))) uniqueRows))
                needLayerSync   (or mtChangedP missingLayerP)
                allViewObjs     nil
                dirtyViewObjs   nil
                syncedViewCount 0
                cachedViewCount 0)

          (foreach vc viewCodes
            (setq viewEnts (ms2d:collect-entities-by-view-tag ownerHandle vc T)
                  vcDirty  nil)
            (foreach vObj viewEnts
              (if (util:live-vla-p vObj)
                (progn
                  (setq allViewObjs (cons vObj allViewObjs)
                        vSig        (if mtChangedP nil (_R2L:GetSyncSigXData vObj)))
                  (if (or mtChangedP (null vSig) (/= vSig r2lSig) (and autoFillMissing (null uniqueRows)))
                    (setq dirtyViewObjs (cons vObj dirtyViewObjs)
                          vcDirty       T)
                  )
                )
              )
            )
            (if viewEnts
              (if vcDirty
                (setq syncedViewCount (1+ syncedViewCount))
                (setq cachedViewCount (1+ cachedViewCount))
              )
            )
          )
          (setq allViewObjs   (reverse allViewObjs)
                dirtyViewObjs (reverse dirtyViewObjs))

          ;; When AUTO_FILL_MISSING = T and views are dirty (or table empty), scan for unmapped RGBs
          ;; using 3D source root-block hints + Db_RealisticLayers.lsp and update the R2L table & MText!
          (if (and autoFillMissing (or dirtyViewObjs (null uniqueRows)))
            (progn
              (setq afScanObjs (if dirtyViewObjs dirtyViewObjs allViewObjs)
                    hintMap3D  nil)
              (if (and mtMeta (fboundp 'stage:resolve-assembly-ents))
                (progn
                  (setq src3dEnts (stage:resolve-assembly-ents ownerHandle (cdr (assoc 'members-csv mtMeta))))
                  (if src3dEnts
                    (setq hintMap3D (_R2L:Collect3DHintMap doc src3dEnts))
                  )
                )
              )
              (if afScanObjs
                (progn
                  (setq afNamesU  (mapcar '(lambda (r) (strcase (nth 0 r))) uniqueRows)
                        afRes     (_R2L:ScanEntitiesForMissingRgbs
                                    doc afScanObjs lookup afNamesU T nil nil hintMap3D)
                        afGenRows (_R2L:FilterRowsBeyondTol (nth 0 afRes) lookup uniqueRows rgbTol))
                  (if afGenRows
                    (progn
                      (setq entries    (_R2L:AppendRowsToEntries entries afGenRows)
                            afMergeRes (if (> rgbTol 0)
                                         (_R2L:MergeEntriesByTolerance entries rgbTol)
                                         (list entries 0))
                            entries    (nth 0 afMergeRes)
                            builtAf    (_R2L:BuildTables entries)
                            uniqueRows (nth 0 builtAf)
                            lookup     (nth 1 builtAf)
                            dupRgb     (nth 2 builtAf)
                            dupName    (nth 3 builtAf)
                            autoFilledCount (length afGenRows)
                            r2lSig     (_R2L:ComputeR2LSig r2lSettings uniqueRows)
                            mtChangedP T
                            needLayerSync T
                            dirtyViewObjs allViewObjs
                            syncedViewCount (length viewCodes)
                            cachedViewCount 0)
                    )
                  )
                )
              )
            )
          )

          ;; If still no valid rows after optional Auto-Fill, skip cleanly
          (if (null uniqueRows)
            (progn
              (princ "\n  [A2D-R2L] Auto-Fill found 0 mappable RGBs in views — skipping.")
              nil
            )
            (progn
          ;; FAST PATH: 100% Cache Hit — zero layer unlock, zero scan, zero hatch recreate, zero Regen!
          (if (and (not needLayerSync) (null dirtyViewObjs))
            (progn
              (setq prevNomutt (getvar "NOMUTT"))
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [A2D-R2L] Cache hit — R2L table unchanged & all "
                             (itoa cachedViewCount) " view(s) already synced (skipped)."))
              (if (> invalidCount 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa invalidCount) " malformed line(s) skipped in MText (left unformatted so edits stay intact)."))
              )
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 1)))
              T
            )
            (progn
              (setq blocks (vla-get-Blocks doc)
                    *R2L-XDataAppsReady* nil)
              (_R2L:EnsureXDataApps)

              ;; Auto-rebeautify MText colors & tab stops in-place ONLY when MText changed & parsed cleanly
              (if (and mtChangedP (= invalidCount 0))
                (progn
                  (setq mtCurH (vl-catch-all-apply 'vla-get-Height (list mtObj)))
                  (if (or (vl-catch-all-error-p mtCurH) (not (numberp mtCurH)) (<= mtCurH 0.0))
                    (setq mtCurH 15.0)
                  )
                  (setq newBody (_R2L:FormatMTextTable entries mtCurH mtRawName r2lSettings))
                  (vl-catch-all-apply 'vla-put-TextString (list mtObj newBody))
                  (vl-catch-all-apply 'vla-put-Width      (list mtObj 0.0))
                  (_R2L:ApplyMTextBackgroundMask mtObj)
                  (if (and mtMeta (fboundp 'stage:set-meta) (fboundp 'stage:meta-set))
                    (stage:set-meta mtObj (stage:meta-set mtMeta 'view-key (if createHatches "1" "0")))
                  )
                )
              )

              (setq previouslyLocked (_R2L:UnlockAllLayers doc))

              ;; --------------------------------------------------------------
              ;; STEP 1: SYNC LAYERS UPFRONT (SKIPPED WHEN MTEXT UNCHANGED & ALL EXIST)
              ;; --------------------------------------------------------------
              (setq syncedLayerKeys     nil
                    newLayerCount       0
                    overwroteLayerCount 0
                    keptLayerCount      0
                    failedLayerCount    0
                    layerWarnings       nil)
              (if needLayerSync
                (foreach rowSpec uniqueRows
                  (setq layName   (nth 0 rowSpec)
                        syncRes   (_R2L:EnsureAndSyncLayer doc rowSpec (and mtChangedP overwriteLayers))
                        statusTag (nth 0 syncRes)
                        warnMsg   (nth 1 syncRes))
                  (cond
                    ((= statusTag "NEW")
                     (setq newLayerCount   (1+ newLayerCount)
                           syncedLayerKeys (cons (strcase layName) syncedLayerKeys)))
                    ((= statusTag "OVERWROTE")
                     (setq overwroteLayerCount (1+ overwroteLayerCount)
                           syncedLayerKeys     (cons (strcase layName) syncedLayerKeys)))
                    ((= statusTag "KEPT")
                     (setq keptLayerCount (1+ keptLayerCount)))
                    (T
                     (setq failedLayerCount (1+ failedLayerCount)))
                  )
                  (if warnMsg
                    (setq layerWarnings (append layerWarnings (list (cons layName warnMsg))))
                  )
                )
              )

              ;; --------------------------------------------------------------
              ;; STEP 2: SCAN & RELAYER / REVERT DIRTY 2D VIEW BLOCK ENTITIES ONLY
              ;; --------------------------------------------------------------
              (setq scannedCount         0
                    totalRelayered       0
                    totalReverted        0
                    failedEntityCount    0
                    staleGenHatches      nil
                    staleDeleted         0
                    regionQueue          nil
                    patCache             nil
                    secHatchesCreated    0
                    elevHatchesCreated   0
                    hatchesFallbackSolid 0
                    hatchesFailed        0
                    hatchWarnings        nil
                    unmatchedCounts      nil
                    processedBlocks      nil
                    modifiedBlockNames   nil
                    layColorCache        nil
                    labLookup            (if (> rgbTol 0) (_R2L:PrecomputeLookupLabs uniqueRows) nil))

              (defun _ProcessViewSubEntity (e inBlkName blkLayU parentCol parentLayCol /
                                            eEd eType curLay liveRgb xdRgb colRes colSpec origRgb
                                            row targetLay regRole ok)
                (if (and e (= (type e) 'ENAME) (setq eEd (entget e)))
                  (progn
                    (setq eType (cdr (assoc 0 eEd)))
                    (if (and (= eType "HATCH") (_R2L:GetGenHatchXData e))
                      ;; Previously R2L-generated hatch -> queue for cleanup before fresh Step 3 generation
                      (setq staleGenHatches (cons (cons e inBlkName) staleGenHatches))
                      (progn
                        (setq scannedCount (1+ scannedCount)
                              curLay       (strcase (cdr (assoc 8 eEd)))
                              xdRgb        (_R2L:GetOrigRgbXData e)
                              liveRgb      (_R2L:GetEntityRgbInt e)
                              origRgb      (if xdRgb xdRgb liveRgb))
                        (if (and (null origRgb) (not (_R2L:IsIgnoredDraftingLayerP curLay nil)))
                          (progn
                            (setq colRes        (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layColorCache)
                                  colSpec       (nth 0 colRes)
                                  layColorCache (nth 1 colRes)
                                  origRgb       (if colSpec (nth 1 colSpec) nil))
                          )
                        )
                        (if origRgb
                          (progn
                            (if (null xdRgb)
                              (_R2L:SetOrigRgbXData e origRgb)
                            )
                            (if (setq row (_R2L:LookupRowWithTolerance origRgb lookup labLookup rgbTol))
                              (progn
                                (setq regRole   (if (= eType "REGION")
                                                  (_R2L:DetectRegionRole e inBlkName blkLayU)
                                                  nil)
                                      targetLay (nth 0 row)
                                      ok        (vl-catch-all-apply
                                                  '_R2L:AssignLayerAndColorByLayer
                                                  (list doc e targetLay propsMode)))
                                (if (and ok (not (vl-catch-all-error-p ok)))
                                  (progn
                                    (setq totalRelayered (1+ totalRelayered))
                                    (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                                      (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                                    )
                                    (if (and createHatches (= eType "REGION") regRole)
                                      (setq regionQueue (cons (list e row inBlkName regRole) regionQueue))
                                    )
                                  )
                                  (setq failedEntityCount (1+ failedEntityCount))
                                )
                              )
                              (progn
                                (if (and xdRgb (or (/= curLay "0") (/= liveRgb origRgb)))
                                  (progn
                                    (setq ok (vl-catch-all-apply
                                               '_R2L:RevertEntityToOrigRgb
                                               (list doc e origRgb)))
                                    (if (and ok (not (vl-catch-all-error-p ok)))
                                      (progn
                                        (setq totalReverted (1+ totalReverted))
                                        (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                                          (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                                        )
                                      )
                                      (setq failedEntityCount (1+ failedEntityCount))
                                    )
                                  )
                                )
                                (setq unmatchedCounts (_R2L:IncrementAssocCount origRgb unmatchedCounts))
                              )
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )

              (defun _ProcessViewBlockDef (bName blkLayU parentCol parentLayCol /
                                           key blkDef blkEnt subEnt subEd subType subLay
                                           subColRes subCol subLayRes subLayCol
                                           subObj subName effName)
                (if (and bName (= (type bName) 'STR) (> (strlen bName) 0)
                         blocks (not (vl-catch-all-error-p blocks)))
                  (progn
                    (setq key (strcase bName))
                    (if (not (member key processedBlocks))
                      (progn
                        (setq processedBlocks (cons key processedBlocks))
                        (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks bName)))
                        (if (_R2L:IsEditableBlockDefP blkDef)
                          (progn
                            (setq blkEnt (tblobjname "BLOCK" bName))
                            (if blkEnt
                              (progn
                                (setq subEnt (entnext blkEnt))
                                (while subEnt
                                  (setq subEd   (entget subEnt)
                                        subType (if subEd (cdr (assoc 0 subEd)) ""))
                                  (if (and subEd (not (member subType '("VERTEX" "SEQEND" "ENDBLK"))))
                                    (progn
                                      (if (= subType "INSERT")
                                        (progn
                                          (setq subLay    (if (cdr (assoc 8 subEd)) (cdr (assoc 8 subEd)) "0")
                                                subColRes (_R2L:ResolveEntityEffectiveColor doc subEnt parentCol parentLayCol layColorCache)
                                                subCol    (nth 0 subColRes)
                                                layColorCache (nth 1 subColRes)
                                                subLayRes (_R2L:GetLayerEffectiveColor doc subLay layColorCache)
                                                subLayCol (nth 0 subLayRes)
                                                layColorCache (nth 1 subLayRes)
                                                subObj    (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
                                          (if (and subObj (not (vl-catch-all-error-p subObj)))
                                            (progn
                                              (if (vlax-property-available-p subObj 'EffectiveName)
                                                (progn
                                                  (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list subObj)))
                                                  (if (and effName (not (vl-catch-all-error-p effName)))
                                                    (_ProcessViewBlockDef effName blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                                  )
                                                )
                                              )
                                              (setq subName (vl-catch-all-apply 'vla-get-Name (list subObj)))
                                              (if (and subName (not (vl-catch-all-error-p subName)))
                                                (_ProcessViewBlockDef subName blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                              )
                                            )
                                          )
                                        )
                                        (_ProcessViewSubEntity subEnt bName blkLayU parentCol parentLayCol)
                                      )
                                    )
                                  )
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

              (foreach vObj dirtyViewObjs
                (if (util:live-vla-p vObj)
                  (progn
                    (setq vEnt    (vlax-vla-object->ename vObj)
                          vEd     (if vEnt (entget vEnt) nil)
                          blkLayU (strcase (vla-get-Layer vObj)))
                    (if vEd
                      (if (= (cdr (assoc 0 vEd)) "INSERT")
                        (progn
                          (setq vColRes       (_R2L:ResolveEntityEffectiveColor doc vEnt nil nil layColorCache)
                                vCol          (nth 0 vColRes)
                                layColorCache (nth 1 vColRes)
                                vLayRes       (_R2L:GetLayerEffectiveColor doc (vla-get-Layer vObj) layColorCache)
                                vLay          (nth 0 vLayRes)
                                layColorCache (nth 1 vLayRes)
                                blkName       (cdr (assoc 2 vEd)))
                          (_ProcessViewBlockDef blkName blkLayU vCol vLay)
                          (if (vlax-property-available-p vObj 'EffectiveName)
                            (progn
                              (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                              (if (and effName (not (vl-catch-all-error-p effName)))
                                (_ProcessViewBlockDef effName blkLayU vCol vLay)
                              )
                            )
                          )
                        )
                        (_ProcessViewSubEntity vEnt nil blkLayU nil nil)
                      )
                    )
                  )
                )
              )

              ;; Delete previously R2L-generated hatches cleanly before recreating (or when CREATE_HATCHES = nil)
              (foreach stItem staleGenHatches
                (if (_R2L:DeleteEntitySafe (car stItem))
                  (progn
                    (setq staleDeleted (1+ staleDeleted))
                    (if (and (cdr stItem) (not (member (strcase (cdr stItem)) modifiedBlockNames)))
                      (setq modifiedBlockNames (cons (strcase (cdr stItem)) modifiedBlockNames))
                    )
                  )
                )
              )

              ;; --------------------------------------------------------------
              ;; STEP 3: CREATE NON-ASSOC HATCHES FROM MATCHED SECTION & ELEVATION REGIONS
              ;; --------------------------------------------------------------
              (if (and createHatches regionQueue)
                (progn
                  (setq regionQueue (reverse regionQueue))
                  (foreach rItem regionQueue
                    (setq rEnt     (nth 0 rItem)
                          rRow     (nth 1 rItem)
                          rBlk     (nth 2 rItem)
                          rRole    (nth 3 rItem)
                          ownerObj (_R2L:ResolveRegionOwner doc blocks rBlk rEnt))
                    (if (= rRole "ELEVATION")
                      (setq patType 1)
                      (progn
                        (setq patLookup (_R2L:ResolvePatternType (nth 7 rRow) patCache)
                              patType   (nth 0 patLookup)
                              patCache  (nth 1 patLookup))
                      )
                    )
                    (setq hRes (vl-catch-all-apply
                                 '_R2L:CreateHatchFromRegion
                                 (list doc ownerObj rEnt rRow r2lSettings patType rRole)))
                    (if (or (vl-catch-all-error-p hRes) (not (listp hRes)))
                      (progn
                        (setq hatchesFailed (1+ hatchesFailed))
                        (setq warnKey (strcat (nth 0 rRow) " : hatch creation error ("
                                              (if (vl-catch-all-error-p hRes)
                                                (vl-catch-all-error-message hRes)
                                                "unknown")
                                              ")"))
                        (if (not (member warnKey hatchWarnings))
                          (setq hatchWarnings (append hatchWarnings (list warnKey)))
                        )
                      )
                      (progn
                        (setq hOk      (nth 0 hRes)
                              hOutcome (nth 1 hRes)
                              hWarn    (nth 2 hRes))
                        (if hOk
                          (progn
                            (if (eq hOutcome 'ELEV_SOLID)
                              (setq elevHatchesCreated (1+ elevHatchesCreated))
                              (setq secHatchesCreated  (1+ secHatchesCreated))
                            )
                            (if (eq hOutcome 'FALLBACK_SOLID)
                              (setq hatchesFallbackSolid (1+ hatchesFallbackSolid))
                            )
                            (if (and rBlk (not (member (strcase rBlk) modifiedBlockNames)))
                              (setq modifiedBlockNames (cons (strcase rBlk) modifiedBlockNames))
                            )
                          )
                          (setq hatchesFailed (1+ hatchesFailed))
                        )
                        (if hWarn
                          (progn
                            (setq warnKey (strcat (nth 0 rRow) " : " hWarn))
                            (if (not (member warnKey hatchWarnings))
                              (setq hatchWarnings (append hatchWarnings (list warnKey)))
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )

              ;; Stamp sync signature on R2L MText and synced view INSERTs when run completed cleanly
              (if (and (= failedLayerCount 0) (= failedEntityCount 0) (= hatchesFailed 0))
                (progn
                  (_R2L:SetSyncSigXData mtObj r2lSig)
                  (foreach vObj dirtyViewObjs
                    (if (util:live-vla-p vObj)
                      (_R2L:SetSyncSigXData vObj r2lSig)
                    )
                  )
                )
              )

              ;; --------------------------------------------------------------
              ;; STEP 4: RESTORE LAYER LOCKS, REGEN & REPORT SUMMARY
              ;; --------------------------------------------------------------
              (setq finalLockList nil)
              (foreach lName previouslyLocked
                (if (not (member (strcase lName) syncedLayerKeys))
                  (setq finalLockList (cons lName finalLockList))
                )
              )
              (foreach rowSpec uniqueRows
                (if (and (nth 11 rowSpec)
                         (member (strcase (nth 0 rowSpec)) syncedLayerKeys))
                  (setq finalLockList (cons (nth 0 rowSpec) finalLockList))
                )
              )
              (_R2L:SetLayersLocked doc finalLockList)

              (if (or (> (length modifiedBlockNames) 0)
                      (> secHatchesCreated 0)
                      (> elevHatchesCreated 0)
                      (> staleDeleted 0)
                      (> totalReverted 0))
                (vl-catch-all-apply 'vla-Regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
              )

              (setq prevNomutt (getvar "NOMUTT"))
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [A2D-R2L] "
                             (if (> autoFilledCount 0)
                               (strcat "Auto-Fill: +" (itoa autoFilledCount) " realistic layer(s) (MText updated) | ")
                               "")
                             (if (> rgbTol 0)
                               (strcat "Tol=" (itoa rgbTol) " | ")
                               "")
                             (if needLayerSync
                               (strcat "Layers: " (itoa newLayerCount) " new, "
                                       (itoa overwroteLayerCount) " overwritten"
                                       (if (> keptLayerCount 0) (strcat ", " (itoa keptLayerCount) " kept") "")
                                       (if (> failedLayerCount 0) (strcat ", " (itoa failedLayerCount) " failed") ""))
                               "Layers: cached")
                             " | Views: " (itoa syncedViewCount) " synced"
                             (if (> cachedViewCount 0) (strcat ", " (itoa cachedViewCount) " cached") "")
                             " | Entities: " (itoa totalRelayered) " relayered"
                             (if (> totalReverted 0) (strcat ", " (itoa totalReverted) " reverted") "")
                             " (" propsMode ", " (itoa (length modifiedBlockNames)) " blk(s))"
                             (if createHatches
                               (strcat " | Hatches: " (itoa secHatchesCreated) " sec, "
                                       (itoa elevHatchesCreated) " elev SOLID"
                                       (if (> staleDeleted 0) (strcat " (replaced " (itoa staleDeleted) ")") "")
                                       " (x" (_R2L:FormatNumCompact scaleMult 2)
                                       ", Col=" colorStr ", Tr=" transpStr ")")
                               (strcat " | Hatches: OFF"
                                       (if (> staleDeleted 0) (strcat " (removed " (itoa staleDeleted) ")") "")))))
              (if (> invalidCount 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa invalidCount) " malformed line(s) skipped in MText (left unformatted so edits stay intact)."))
              )
              (if (> dupName 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa dupName) " duplicate layer name(s) skipped in MText."))
              )
              (if (> dupRgb 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa dupRgb) " duplicate RGB(s) in MText (first row wins)."))
              )
              (foreach w layerWarnings
                (princ (strcat "\n  [A2D-R2L Layer WARN] " (car w) " : " (cdr w)))
              )
              (foreach w hatchWarnings
                (princ (strcat "\n  [A2D-R2L Hatch WARN] " w))
              )
              (if unmatchedCounts
                (progn
                  (princ (strcat "\n  [A2D-R2L] Unmatched RGB(s) (" (itoa (length unmatchedCounts)) " unique):"))
                  (foreach pair unmatchedCounts
                    (princ (strcat "\n    ! RGB " (_R2L:PadRight (_R2L:RgbIntToString (car pair)) 13)
                                   " : " (itoa (cdr pair)) " object(s)"))
                  )
                )
              )
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 1)))
              T
            )
          )
            )
          )
        )
      )
    )
  )
)

;; Backward-compatible 4-arg wrapper
(defun a2d:r2l-apply-to-assembly (doc ownerHandle viewCodes targetScale)
  (a2d:r2l-apply-to-assembly-ex doc ownerHandle viewCodes targetScale nil)
)

;; a2d:r2l-update-owner-name - Updates an assembly's R2L MText header & XRECORD raw-name
;; in-place when its linked STEP file is renamed, preserving all user rows/settings/height.
(defun a2d:r2l-update-owner-name (ownerHandle newRawName /
                                  mtRec mtObj meta parsed entries r2lSettings invalidCount
                                  curH bodyStr)
  (setq mtRec (a2d:r2l-find-owner-mtext ownerHandle))
  (if (and mtRec newRawName (= (type newRawName) 'STR) (> (strlen newRawName) 0))
    (progn
      (setq mtObj (cdr (assoc 'obj mtRec))
            meta  (cdr (assoc 'meta mtRec)))
      (if (and meta (fboundp 'stage:set-meta) (fboundp 'stage:meta-set))
        (stage:set-meta mtObj (stage:meta-set meta 'raw-name newRawName))
      )
      (setq parsed       (a2d:r2l-read-mtext mtObj)
            r2lSettings  (nth 2 parsed)
            invalidCount (nth 4 parsed)
            entries      (nth 7 parsed))
      (if (and (= invalidCount 0) entries)
        (progn
          (setq curH (vl-catch-all-apply 'vla-get-Height (list mtObj)))
          (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0))
            (setq curH 15.0)
          )
          (setq bodyStr (_R2L:FormatMTextTable entries curH newRawName r2lSettings))
          (vl-catch-all-apply 'vla-put-TextString (list mtObj bodyStr))
          (vl-catch-all-apply 'vla-put-Width      (list mtObj 0.0))
          (_R2L:ApplyMTextBackgroundMask mtObj)
          T
        )
        nil
      )
    )
    nil
  )
)

;; a2d:r2l-scan-unmapped-rgbs - Scans a 3D assembly (traversing nested block definitions)
;; and returns a list of unique "R,G,B" strings for any true-color RGBs not yet mapped
;; in the assembly's existing R2L MText card. Returns nil if no R2L card exists or all match.
(defun a2d:r2l-scan-unmapped-rgbs (doc ownerHandle entVlaList /
                                   mtRec mtObj parsed uniqueRows lookup r2lSettings rgbTol labLookup
                                   layCache visited unmapped
                                   obj en _WalkEnt _WalkBlk)
  (setq mtRec (a2d:r2l-find-owner-mtext ownerHandle))
  (if (null mtRec)
    nil
    (progn
      (setq mtObj       (cdr (assoc 'obj mtRec))
            parsed      (a2d:r2l-read-mtext mtObj)
            uniqueRows  (nth 0 parsed)
            lookup      (nth 1 parsed)
            r2lSettings (nth 2 parsed)
            rgbTol      (_R2L:SettingGet r2lSettings "RGB_TOLERANCE" 0)
            labLookup   (if (> rgbTol 0) (_R2L:PrecomputeLookupLabs uniqueRows) nil)
            layCache    nil
            visited     nil
            unmapped    nil)

      (defun _WalkEnt (e parentCol parentLayCol blkStack /
                       d tp layNm colRes colSpec rgb rgbStr bNm vObj effNm insColRes insCol insLayRes insLay)
        (if (and e (setq d (entget e)))
          (progn
            (setq tp    (cdr (assoc 0 d))
                  layNm (if (cdr (assoc 8 d)) (cdr (assoc 8 d)) "0"))
            (if (= tp "INSERT")
              (progn
                (setq insColRes (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                      insCol    (nth 0 insColRes)
                      layCache  (nth 1 insColRes)
                      insLayRes (_R2L:GetLayerEffectiveColor doc layNm layCache)
                      insLay    (nth 0 insLayRes)
                      layCache  (nth 1 insLayRes)
                      bNm       (cdr (assoc 2 d)))
                (if bNm (_WalkBlk bNm insCol (if (= (strcase layNm) "0") parentLayCol insLay) blkStack))
                (setq vObj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
                (if (and vObj (not (vl-catch-all-error-p vObj))
                         (vlax-property-available-p vObj 'EffectiveName))
                  (progn
                    (setq effNm (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                    (if (and effNm (not (vl-catch-all-error-p effNm))
                             (/= (strcase effNm) (strcase (if bNm bNm ""))))
                      (_WalkBlk effNm insCol (if (= (strcase layNm) "0") parentLayCol insLay) blkStack)
                    )
                  )
                )
              )
              (if (and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB")))
                       (not (_R2L:IsIgnoredDraftingLayerP layNm T)))
                (progn
                  (setq colRes   (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                        colSpec  (nth 0 colRes)
                        layCache (nth 1 colRes)
                        rgb      (if colSpec (nth 1 colSpec) nil))
                  (if (and rgb (null (_R2L:LookupRowWithTolerance rgb lookup labLookup rgbTol)))
                    (progn
                      (setq rgbStr (_R2L:RgbIntToString rgb))
                      (if (not (member rgbStr unmapped))
                        (setq unmapped (cons rgbStr unmapped))
                      )
                    )
                  )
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
                (setq key (strcat bU "|"
                                  (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-") "|"
                                  (if (and parentLayCol (nth 1 parentLayCol)) (itoa (nth 1 parentLayCol)) "-")))
                (if (not (member key visited))
                  (progn
                    (setq visited (cons key visited)
                          bEnt    (tblobjname "BLOCK" bName))
                    (if bEnt
                      (progn
                        (setq subEnt (entnext bEnt))
                        (while subEnt
                          (_WalkEnt subEnt parentCol parentLayCol (cons bU blkStack))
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

      (foreach obj entVlaList
        (if (util:live-vla-p obj)
          (progn
            (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list obj)))
            (if (and en (not (vl-catch-all-error-p en)))
              (_WalkEnt en nil nil nil)
            )
          )
        )
      )
      (reverse unmapped)
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 8. HELPER COMMAND: A2D-R2L (ALIAS: A2R2L)
;;;    Add or replace the editable R2L MText for any staged assembly anytime.
;;; --------------------------------------------------------------------------

(defun c:A2D-R2L ( / *error* doc mspace oldCmd oldOs oldLay
                     allGizmos ownerMap g meta own
                     selOwner selMeta rawName membersCsv es vlaObj
                     existRec existPlain existPos existH dlgRes
                     ents view2dEnts ownGizmos gz gMeta gCode vEnts ve scanPair
                     asmBB minP maxP center3d cfgBottomPt
                     finRows finLookup finEntries finSettings finTol
                     afRes afGenRows afMergeRes afBuilt afAdded afAci)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (_R2L:CleanupAllTempFiles)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if (fboundp 'a2d:undo-reset) (a2d:undo-reset doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-R2L Error]: " msg))
    )
    (princ)
  )

  (if (not (fboundp 'stage:collect-gizmos))
    (princ "\n[A2D-R2L] Auto2DProjector Stage Engine (12_A2D_Stage_Engine.lsp) is not loaded.")
    (progn
      (setq allGizmos (stage:collect-gizmos nil nil)
            ownerMap  nil)
      (foreach g allGizmos
        (setq meta (cdr (assoc 'meta g))
              own  (cdr (assoc 'owner meta)))
        (if (not (assoc own ownerMap))
          (setq ownerMap (cons (cons own meta) ownerMap))
        )
      )
      (setq ownerMap (reverse ownerMap))

      (cond
        ((null ownerMap)
         (princ "\n[A2D-R2L] No staged assemblies found. Run A2D-STAGE (A2S) first."))
        (T
         (if (= (length ownerMap) 1)
           (setq selOwner (car (car ownerMap))
                 selMeta  (cdr (car ownerMap)))
           (progn
             (setq es (entsel "\n[A2D-R2L] Select any staging gizmo or MText card of the target assembly: "))
             (if (and es
                      (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
                      (setq meta   (stage:read-meta vlaObj)))
               (setq selOwner (cdr (assoc 'owner meta))
                     selMeta  meta)
               (princ "\n[A2D-R2L] Cancelled or invalid staging object.")
             )
           )
         )
         (if selOwner
           (progn
             (setq rawName    (cdr (assoc 'raw-name selMeta))
                   membersCsv (cdr (assoc 'members-csv selMeta))
                   existRec   (a2d:r2l-find-owner-mtext selOwner)
                   existPlain (if existRec (a2d:r2l-read-mtext-plain (cdr (assoc 'obj existRec))) nil)
                   existPos   (if existRec
                                (util:variant-safearray->list
                                  (vl-catch-all-apply 'vla-get-InsertionPoint (list (cdr (assoc 'obj existRec)))))
                                nil)
                   existH     (if existRec
                                (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj existRec))))
                                nil))
             (if (vl-catch-all-error-p existH) (setq existH nil))

             (setq ents       (stage:resolve-assembly-ents selOwner membersCsv)
                   view2dEnts nil)
             ;; Collect any already-projected 2D view blocks owned by selOwner for dual 3D+2D scanning
             (if (and (fboundp 'stage:collect-gizmos) (fboundp 'ms2d:collect-entities-by-view-tag))
               (progn
                 (setq ownGizmos (stage:collect-gizmos selOwner nil))
                 (foreach gz ownGizmos
                   (setq gMeta (cdr (assoc 'meta gz))
                         gCode (if gMeta (cdr (assoc 'code gMeta)) nil))
                   (if (and gCode (/= (strcase gCode) "CFG") (/= (strcase gCode) "R2L"))
                     (progn
                       (setq vEnts (ms2d:collect-entities-by-view-tag selOwner gCode T))
                       (foreach ve vEnts
                         (if (util:live-vla-p ve)
                           (setq view2dEnts (cons ve view2dEnts))
                         )
                       )
                     )
                   )
                 )
                 (setq view2dEnts (reverse view2dEnts))
               )
             )
             (setq scanPair (if view2dEnts (list 'DUAL ents view2dEnts) ents)
                   dlgRes   (_R2L:ShowDialogForEnts 'STAGE existPlain (not (null existPlain)) scanPair))
             (cond
               ((or (null dlgRes) (eq dlgRes 'SKIP))
                (princ "\n[A2D-R2L] Unchanged."))
               (T
                (setq asmBB       (geom:group-bbox ents)
                      finRows     (nth 0 dlgRes)
                      finLookup   (nth 1 dlgRes)
                      finEntries  (nth 5 dlgRes)
                      finSettings (nth 6 dlgRes)
                      finTol      (_R2L:SettingGet finSettings "RGB_TOLERANCE" 0)
                      afAdded     0
                      afAci       0)
                (if (null asmBB)
                  (princ "\n[A2D-R2L] Could not resolve source 3D assembly bounds.")
                  (progn
                    (if (and (_R2L:SettingGet finSettings "AUTO_FILL_MISSING" nil) scanPair)
                      (progn
                        (setq afRes     (_R2L:RunAutoFillScan
                                          doc scanPair finLookup finRows
                                          (mapcar '(lambda (r) (strcase (nth 0 r))) finRows)
                                          T T T finTol)
                              afGenRows (nth 0 afRes)
                              afAci     (nth 1 afRes))
                        (if afGenRows
                          (progn
                            (setq finEntries (_R2L:AppendRowsToEntries finEntries afGenRows)
                                  afMergeRes (if (> finTol 0)
                                               (_R2L:MergeEntriesByTolerance finEntries finTol)
                                               (list finEntries 0))
                                  finEntries (nth 0 afMergeRes)
                                  afBuilt    (_R2L:BuildTables finEntries)
                                  finRows    (nth 0 afBuilt)
                                  afAdded    (length afGenRows))
                          )
                        )
                      )
                    )
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5))
                    ;; Always stack cleanly below CFG and fit within the stage's side
                    (setq existPos (if (fboundp 'a2d:cfg-next-stack-point)
                                     (a2d:cfg-next-stack-point selOwner minP maxP)
                                     nil))
                    (if (fboundp 'a2d:undo-start) (a2d:undo-start doc))
                    (setvar "CMDECHO" 0)
                    (setvar "OSMODE"  0)
                    (setvar "CTAB"    "Model")
                    (if (fboundp 'draft:ensure-layers) (draft:ensure-layers doc))
                    (a2d:r2l-spawn-mtext doc mspace selOwner rawName membersCsv
                      minP maxP center3d finEntries finSettings existPos nil)
                    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
                    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
                    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
                    (if (fboundp 'a2d:undo-end) (a2d:undo-end doc))
                    (princ (strcat "\n[A2D-R2L OK] Placed editable RGB-to-Layer MText ("
                                   (itoa (length finRows)) " layer(s)"
                                   (if (> afAdded 0) (strcat ", +" (itoa afAdded) " auto-filled") "")
                                   (if (> afAci 0) (strcat ", " (itoa afAci) " ACI->RGB") "")
                                   ") for [" rawName "]. Run A2B to apply."))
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
  (princ)
)
(defun c:A2R2L () (c:A2D-R2L))

;;; --------------------------------------------------------------------------
;;; 9. STANDALONE COMMAND: RGB2LAYER (ALIAS: R2L)
;;; --------------------------------------------------------------------------

(defun c:RGB2LAYER ( / *error* acadApp doc blocks preSS dlgRes uniqueRows lookup labLookup rawText entries dlgScanSS
                       includeBlocks createHatches autoAlignAnsi31 overwriteLayers autoFillMissing rgbTol
                       r2lSettings scaleMult transpStr colorStr propsMode
                       afRes afGenRows afAci afMergeRes afBuilt autoFilledCount
                       ss oldCmd oldRegenMode oldHighlight undoStarted previouslyLocked
                       layerStatusMap syncedLayerKeys newLayerCount overwroteLayerCount keptLayerCount
                       failedLayerCount layerWarnings
                       scannedCount totalRelayered failedEntityCount
                       staleGenHatches staleDeleted looseRegionHandles
                       regionQueue existingAnsi31Queue existingAnsi31Aligned
                       patCache secHatchesCreated elevHatchesCreated hatchesFallbackSolid
                       hatchesFailed hatchWarnings
                       stItem rItem rEnt rRow rBlk rRole ownerObj patLookup patType hRes hOk hOutcome hWarn warnKey
                       exItem alignTag
                       unmatchedCounts processedBlocks modifiedBlockNames layColorCache
                       i ent ed blkLayU blkName vlaIns effName insColRes insCol insLayRes insLay
                       syncRes statusTag warnMsg rowSpec layName finalLockList
                       _ProcessSingleEntity _ProcessInsertAttribs _ProcessBlockDef)

  (setq acadApp          (vl-catch-all-apply 'vlax-get-acad-object nil)
        doc              (if (and acadApp (not (vl-catch-all-error-p acadApp)))
                           (vl-catch-all-apply 'vla-get-ActiveDocument (list acadApp)))
        blocks           (if (and doc (not (vl-catch-all-error-p doc)))
                           (vl-catch-all-apply 'vla-get-Blocks (list doc)))
        oldCmd           (getvar "CMDECHO")
        oldRegenMode     (getvar "REGENMODE")
        oldHighlight     (getvar "HIGHLIGHT")
        undoStarted      nil
        previouslyLocked nil)

  (defun *error* (msg / guard)
    (setq guard 0)
    (while (and (> (getvar "CMDACTIVE") 0) (< guard 5))
      (setq guard (1+ guard))
      (if (fboundp 'command-s)
        (vl-catch-all-apply 'command-s (list ""))
        (vl-catch-all-apply 'vl-cmdf   (list))
      )
    )
    (_R2L:CleanupAllTempFiles)
    (setq *R2L-LayersAllUnlocked* nil
          *R2L-XDataAppsReady*    nil)
    (if (and doc (not (vl-catch-all-error-p doc)) previouslyLocked)
      (vl-catch-all-apply '_R2L:SetLayersLocked (list doc previouslyLocked))
    )
    (if (and doc (not (vl-catch-all-error-p doc)) undoStarted)
      (vl-catch-all-apply 'vla-EndUndoMark (list doc))
    )
    (if (numberp oldHighlight) (vl-catch-all-apply 'setvar (list "HIGHLIGHT" oldHighlight)))
    (if (numberp oldRegenMode) (vl-catch-all-apply 'setvar (list "REGENMODE" oldRegenMode)))
    (if oldCmd (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd)))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*,*break*")))
      (princ (strcat "\n[R2L] Error: " msg))
    )
    (princ)
  )

  (if (or (null doc) (vl-catch-all-error-p doc))
    (progn
      (princ "\n[R2L] Error: No active AutoCAD document available.")
      (princ)
    )
    (progn
      (setq preSS (ssget "_I"))

      (setq dlgRes (_R2L:ShowDialogForEnts 'STANDALONE nil nil preSS))
      (if (null dlgRes)
        (princ "\n[R2L] Cancelled.")
        (progn
          (setq uniqueRows      (nth 0 dlgRes)
                lookup          (nth 1 dlgRes)
                includeBlocks   (nth 2 dlgRes)
                createHatches   (nth 3 dlgRes)
                rawText         (nth 4 dlgRes)
                entries         (nth 5 dlgRes)
                r2lSettings     (nth 6 dlgRes)
                dlgScanSS       (nth 7 dlgRes)
                autoAlignAnsi31 (_R2L:SettingGet r2lSettings "AUTO_ALIGN_ANSI31" T)
                overwriteLayers (_R2L:SettingGet r2lSettings "OVERWRITE_LAYERS"  nil)
                autoFillMissing (_R2L:SettingGet r2lSettings "AUTO_FILL_MISSING" nil)
                rgbTol          (_R2L:SettingGet r2lSettings "RGB_TOLERANCE"     0)
                scaleMult       (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT"  0.2)
                transpStr       (_R2L:SettingGet r2lSettings "HATCH_TRANSP"      "50")
                colorStr        (_R2L:SettingGet r2lSettings "HATCH_COLOR"       "8")
                propsMode       (_R2L:SettingGet r2lSettings "ENTITY_PROPS"      "BYBLOCK")
                autoFilledCount 0
                afAci           0)

          (cond
            ((and preSS (= (type preSS) 'PICKSET) (> (sslength preSS) 0))
             (setq ss preSS))
            ((and dlgScanSS (= (type dlgScanSS) 'PICKSET) (> (sslength dlgScanSS) 0))
             (setq ss dlgScanSS))
            (T
             (princ "\n[R2L] Select objects to check & relayer [Enter to sync layers only]: ")
             (setq ss (ssget))
             (if (null ss)
               (princ "\n[R2L] No objects selected — syncing layers only (Step 1).")
             ))
          )

          ;; Optional Auto-Fill Missing RGBs from Realistic DB before Step 1 (works even on empty table!)
          (if (and autoFillMissing ss (> (sslength ss) 0))
            (progn
              (setq afRes     (_R2L:RunAutoFillScan
                                doc ss lookup uniqueRows
                                (mapcar '(lambda (r) (strcase (nth 0 r))) uniqueRows)
                                includeBlocks T nil rgbTol)
                    afGenRows (nth 0 afRes)
                    afAci     (nth 1 afRes))
              (if afGenRows
                (progn
                  (setq entries         (_R2L:AppendRowsToEntries entries afGenRows)
                        afMergeRes      (if (> rgbTol 0)
                                          (_R2L:MergeEntriesByTolerance entries rgbTol)
                                          (list entries 0))
                        entries         (nth 0 afMergeRes)
                        rawText         (_R2L:EntriesToRawText entries)
                        afBuilt         (_R2L:BuildTables entries)
                        uniqueRows      (nth 0 afBuilt)
                        lookup          (nth 1 afBuilt)
                        autoFilledCount (length afGenRows)
                        *R2L-LastRawText* rawText)
                  (princ (strcat "\n[R2L] Auto-Fill: generated " (itoa autoFilledCount)
                                 " realistic layer(s) from Db_RealisticLayers.lsp"
                                 (if (> rgbTol 0) (strcat " (merged @ tol " (itoa rgbTol) ")") "")
                                 (if (> afAci 0) (strcat " (" (itoa afAci) " ACI->RGB)") "")
                                 "."))
                )
              )
            )
          )

          (setvar "CMDECHO" 0)
          (vl-catch-all-apply 'setvar (list "REGENMODE" 0))
          (vl-catch-all-apply 'setvar (list "HIGHLIGHT" 0))
          (vl-catch-all-apply 'vla-StartUndoMark (list doc))
          (setq undoStarted T
                *R2L-XDataAppsReady* nil)
          (_R2L:EnsureXDataApps)

          (setq previouslyLocked (_R2L:UnlockAllLayers doc))

          ;; STEP 1: CREATE MISSING LAYERS UPFRONT (AND OVERWRITE EXISTING IF ENABLED)
          (setq layerStatusMap      nil
                syncedLayerKeys     nil
                newLayerCount       0
                overwroteLayerCount 0
                keptLayerCount      0
                failedLayerCount    0
                layerWarnings       nil)

          (princ (strcat "\n[R2L] Step 1/3: "
                         (if overwriteLayers "Creating & overwriting " "Creating missing ")
                         (itoa (length uniqueRows)) " layer(s) upfront..."))

          (foreach rowSpec uniqueRows
            (setq layName   (nth 0 rowSpec)
                  syncRes   (_R2L:EnsureAndSyncLayer doc rowSpec overwriteLayers)
                  statusTag (nth 0 syncRes)
                  warnMsg   (nth 1 syncRes))
            (cond
              ((= statusTag "NEW")
               (setq newLayerCount   (1+ newLayerCount)
                     syncedLayerKeys (cons (strcase layName) syncedLayerKeys)))
              ((= statusTag "OVERWROTE")
               (setq overwroteLayerCount (1+ overwroteLayerCount)
                     syncedLayerKeys     (cons (strcase layName) syncedLayerKeys)))
              ((= statusTag "KEPT")
               (setq keptLayerCount (1+ keptLayerCount)))
              (T
               (setq failedLayerCount (1+ failedLayerCount)))
            )
            (if warnMsg
              (setq layerWarnings (append layerWarnings (list (cons layName warnMsg))))
            )
            (setq layerStatusMap
              (append layerStatusMap (list (list layName statusTag 0))))
          )

          ;; STEP 2: CHECK ALL OBJECTS & RELAYER ALL ELEMENTS FIRST
          (setq scannedCount         0
                totalRelayered       0
                failedEntityCount    0
                staleGenHatches      nil
                staleDeleted         0
                looseRegionHandles    nil
                regionQueue           nil
                existingAnsi31Queue   nil
                existingAnsi31Aligned 0
                patCache              nil
                secHatchesCreated    0
                elevHatchesCreated   0
                hatchesFallbackSolid 0
                hatchesFailed        0
                hatchWarnings        nil
                unmatchedCounts      nil
                processedBlocks      nil
                modifiedBlockNames   nil
                layColorCache        nil
                labLookup            (if (> rgbTol 0) (_R2L:PrecomputeLookupLabs uniqueRows) nil))

          (defun _ProcessSingleEntity (e inBlkName blkLayU parentCol parentLayCol /
                                       eEd eType curLay xdRgb liveRgb colRes colSpec origRgb
                                       row targetLay regRole regH ok)
            (if (and e (= (type e) 'ENAME) (setq eEd (entget e)))
              (progn
                (setq eType (cdr (assoc 0 eEd)))
                (if (and (= eType "HATCH") (_R2L:GetGenHatchXData e))
                  ;; Previously R2L-generated hatch -> queue for cleanup before fresh Step 3 generation
                  (setq staleGenHatches (cons (cons e inBlkName) staleGenHatches))
                  (progn
                    (setq scannedCount (1+ scannedCount)
                          curLay       (if (cdr (assoc 8 eEd)) (cdr (assoc 8 eEd)) "0")
                          xdRgb        (_R2L:GetOrigRgbXData e)
                          liveRgb      (_R2L:GetEntityRgbInt e)
                          origRgb      (if xdRgb xdRgb liveRgb))
                    (if (and (null origRgb) (not (_R2L:IsIgnoredDraftingLayerP curLay nil)))
                      (progn
                        (setq colRes        (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layColorCache)
                              colSpec       (nth 0 colRes)
                              layColorCache (nth 1 colRes)
                              origRgb       (if colSpec (nth 1 colSpec) nil))
                      )
                    )
                    (if origRgb
                      (if (setq row (_R2L:LookupRowWithTolerance origRgb lookup labLookup rgbTol))
                        (progn
                          (if (and (null xdRgb) (or inBlkName (= eType "REGION")))
                            (_R2L:SetOrigRgbXData e origRgb)
                          )
                          (setq regRole   (if (= eType "REGION")
                                            (_R2L:DetectRegionRole e inBlkName blkLayU)
                                            nil)
                                targetLay (nth 0 row)
                                ok        (vl-catch-all-apply
                                            '_R2L:AssignLayerAndColorByLayer
                                            (list doc e targetLay propsMode)))
                          (if (and ok (not (vl-catch-all-error-p ok)))
                            (progn
                              (setq totalRelayered (1+ totalRelayered))
                              (setq layerStatusMap
                                (mapcar
                                  '(lambda (entry)
                                     (if (= (strcase (car entry)) (strcase targetLay))
                                       (list (nth 0 entry) (nth 1 entry) (1+ (nth 2 entry)))
                                       entry))
                                  layerStatusMap))
                              (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                                (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                              )
                              (if (and (= eType "REGION") regRole)
                                (progn
                                  (if (null inBlkName)
                                    (progn
                                      (setq regH (cdr (assoc 5 eEd)))
                                      (if (and regH (not (member regH looseRegionHandles)))
                                        (setq looseRegionHandles (cons regH looseRegionHandles))
                                      )
                                    )
                                  )
                                  (if createHatches
                                    (setq regionQueue (cons (list e row inBlkName regRole) regionQueue))
                                  )
                                )
                              )
                              (if (and (= eType "HATCH") autoAlignAnsi31)
                                (setq existingAnsi31Queue (cons (cons e inBlkName) existingAnsi31Queue))
                              )
                            )
                            (setq failedEntityCount (1+ failedEntityCount))
                          )
                        )
                        (setq unmatchedCounts (_R2L:IncrementAssocCount origRgb unmatchedCounts))
                      )
                    )
                  )
                )
              )
            )
          )

          (defun _ProcessInsertAttribs (insEnt parentCol parentLayCol / insEd subEnt subEd subType)
            (setq insEd (entget insEnt))
            (if (and insEd (= (cdr (assoc 66 insEd)) 1))
              (progn
                (setq subEnt (entnext insEnt))
                (while (and subEnt
                            (setq subEd (entget subEnt))
                            (setq subType (cdr (assoc 0 subEd)))
                            (/= subType "SEQEND"))
                  (if (= subType "ATTRIB")
                    (_ProcessSingleEntity subEnt nil nil parentCol parentLayCol)
                  )
                  (setq subEnt (entnext subEnt))
                )
              )
            )
          )

          (defun _ProcessBlockDef (bName blkLayU parentCol parentLayCol /
                                   key blkDef blkEnt subEnt subEd subType subLay
                                   subColRes subCol subLayRes subLayCol subInsObj subNm subEff)
            (if (and bName (= (type bName) 'STR) (> (strlen bName) 0)
                     blocks (not (vl-catch-all-error-p blocks)))
              (progn
                (setq key (strcase bName))
                (if (not (member key processedBlocks))
                  (progn
                    (setq processedBlocks (cons key processedBlocks))
                    (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks bName)))
                    (if (_R2L:IsEditableBlockDefP blkDef)
                      (progn
                        (setq blkEnt (tblobjname "BLOCK" bName))
                        (if blkEnt
                          (progn
                            (setq subEnt (entnext blkEnt))
                            (while subEnt
                              (setq subEd   (entget subEnt)
                                    subType (if subEd (cdr (assoc 0 subEd)) ""))
                              (if (and subEd (not (member subType '("VERTEX" "SEQEND" "ENDBLK"))))
                                (if (= subType "INSERT")
                                  (progn
                                    (setq subLay    (if (cdr (assoc 8 subEd)) (cdr (assoc 8 subEd)) "0")
                                          subColRes (_R2L:ResolveEntityEffectiveColor doc subEnt parentCol parentLayCol layColorCache)
                                          subCol    (nth 0 subColRes)
                                          layColorCache (nth 1 subColRes)
                                          subLayRes (_R2L:GetLayerEffectiveColor doc subLay layColorCache)
                                          subLayCol (nth 0 subLayRes)
                                          layColorCache (nth 1 subLayRes)
                                          subNm     (cdr (assoc 2 subEd)))
                                    (_ProcessBlockDef subNm blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                    (setq subInsObj (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
                                    (if (and subInsObj (not (vl-catch-all-error-p subInsObj))
                                             (vlax-property-available-p subInsObj 'EffectiveName))
                                      (progn
                                        (setq subEff (vl-catch-all-apply 'vla-get-EffectiveName (list subInsObj)))
                                        (if (and subEff (not (vl-catch-all-error-p subEff)))
                                          (_ProcessBlockDef subEff blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                        )
                                      )
                                    )
                                  )
                                  (_ProcessSingleEntity subEnt bName blkLayU parentCol parentLayCol)
                                )
                              )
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

          (if (and ss (> (sslength ss) 0))
            (progn
              (princ (strcat "\n[R2L] Step 2/3: Checking & relayering "
                             (itoa (sslength ss)) " selected object(s) one by one (" propsMode ")..."))
              (setq i 0)
              (while (< i (sslength ss))
                (setq ent (ssname ss i)
                      ed  (if ent (entget ent) nil))
                (if ed
                  (progn
                    (setq blkLayU (strcase (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "")))
                    (if (and includeBlocks (= (cdr (assoc 0 ed)) "INSERT"))
                      (progn
                        (setq insColRes     (_R2L:ResolveEntityEffectiveColor doc ent nil nil layColorCache)
                              insCol        (nth 0 insColRes)
                              layColorCache (nth 1 insColRes)
                              insLayRes     (_R2L:GetLayerEffectiveColor doc (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0") layColorCache)
                              insLay        (nth 0 insLayRes)
                              layColorCache (nth 1 insLayRes))
                        ;; If this INSERT carries an A2B R2L cache signature, invalidate it so next A2B re-syncs cleanly
                        (if (_R2L:GetSyncSigXData ent)
                          (_R2L:SetSyncSigXData ent "MANUAL_R2L")
                        )
                        (_ProcessInsertAttribs ent insCol insLay)
                        (setq blkName (cdr (assoc 2 ed)))
                        (_ProcessBlockDef blkName blkLayU insCol insLay)
                        (setq vlaIns (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                        (if (and vlaIns (not (vl-catch-all-error-p vlaIns))
                                 (vlax-property-available-p vlaIns 'EffectiveName))
                          (progn
                            (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list vlaIns)))
                            (if (and effName (not (vl-catch-all-error-p effName)))
                              (_ProcessBlockDef effName blkLayU insCol insLay)
                            )
                          )
                        )
                      )
                      (_ProcessSingleEntity ent nil blkLayU nil nil)
                    )
                  )
                )
                (setq i (1+ i))
              )
              (princ (strcat "\n[R2L] Step 2/3 complete: " (itoa totalRelayered)
                             " object(s) relayered."))
            )
            (princ "\n[R2L] Step 2/3: No objects to scan (Step 1 layers were still created/overwritten).")
          )

          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoStarted nil)

          ;; STEP 3: CLEAN UP STALE R2L HATCHES & CREATE NEW NON-ASSOC HATCHES FROM MATCHED REGIONS
          (vl-catch-all-apply 'vla-StartUndoMark (list doc))
          (setq undoStarted T)

          (foreach stItem staleGenHatches
            (if (_R2L:DeleteEntitySafe (car stItem))
              (progn
                (setq staleDeleted (1+ staleDeleted))
                (if (and (cdr stItem) (not (member (strcase (cdr stItem)) modifiedBlockNames)))
                  (setq modifiedBlockNames (cons (strcase (cdr stItem)) modifiedBlockNames))
                )
              )
            )
          )
          (if looseRegionHandles
            (setq staleDeleted (+ staleDeleted (_R2L:DeleteLooseGenHatchesForRegs looseRegionHandles)))
          )

          (if (and createHatches regionQueue)
            (progn
              (setq regionQueue (reverse regionQueue))
              (princ (strcat "\n[R2L] Step 3/3: Creating hatches from " (itoa (length regionQueue))
                             " matched Section/Elevation region(s) (Mult=" (_R2L:FormatNumCompact scaleMult 2)
                             "x, Color=" colorStr ", Transp=" transpStr ")..."))
              (foreach rItem regionQueue
                (setq rEnt     (nth 0 rItem)
                      rRow     (nth 1 rItem)
                      rBlk     (nth 2 rItem)
                      rRole    (nth 3 rItem)
                      ownerObj (_R2L:ResolveRegionOwner doc blocks rBlk rEnt))
                (if (= rRole "ELEVATION")
                  (setq patType 1)
                  (progn
                    (setq patLookup (_R2L:ResolvePatternType (nth 7 rRow) patCache)
                          patType   (nth 0 patLookup)
                          patCache  (nth 1 patLookup))
                  )
                )
                (setq hRes (vl-catch-all-apply
                             '_R2L:CreateHatchFromRegion
                             (list doc ownerObj rEnt rRow r2lSettings patType rRole)))
                (if (or (vl-catch-all-error-p hRes) (not (listp hRes)))
                  (progn
                    (setq hatchesFailed (1+ hatchesFailed))
                    (setq warnKey (strcat (nth 0 rRow) " : hatch creation error ("
                                          (if (vl-catch-all-error-p hRes)
                                            (vl-catch-all-error-message hRes)
                                            "unknown")
                                          ")"))
                    (if (not (member warnKey hatchWarnings))
                      (setq hatchWarnings (append hatchWarnings (list warnKey)))
                    )
                  )
                  (progn
                    (setq hOk      (nth 0 hRes)
                          hOutcome (nth 1 hRes)
                          hWarn    (nth 2 hRes))
                    (if hOk
                      (progn
                        (if (eq hOutcome 'ELEV_SOLID)
                          (setq elevHatchesCreated (1+ elevHatchesCreated))
                          (setq secHatchesCreated  (1+ secHatchesCreated))
                        )
                        (if (eq hOutcome 'FALLBACK_SOLID)
                          (setq hatchesFallbackSolid (1+ hatchesFallbackSolid))
                        )
                        (if (and rBlk (not (member (strcase rBlk) modifiedBlockNames)))
                          (setq modifiedBlockNames (cons (strcase rBlk) modifiedBlockNames))
                        )
                      )
                      (setq hatchesFailed (1+ hatchesFailed))
                    )
                    (if hWarn
                      (progn
                        (setq warnKey (strcat (nth 0 rRow) " : " hWarn))
                        (if (not (member warnKey hatchWarnings))
                          (setq hatchWarnings (append hatchWarnings (list warnKey)))
                        )
                      )
                    )
                  )
                )
              )
            )
            (if createHatches
              (princ "\n[R2L] Step 3/3: No matched Section/Elevation REGION entities to hatch.")
              (if (> staleDeleted 0)
                (princ (strcat "\n[R2L] Step 3/3: Hatch creation OFF — removed " (itoa staleDeleted) " previous R2L hatch(es)."))
              )
            )
          )

          (if (and autoAlignAnsi31 existingAnsi31Queue)
            (progn
              (foreach exItem (reverse existingAnsi31Queue)
                (setq alignTag (_R2L:AutoAlignExistingAnsi31Hatch (car exItem)))
                (if alignTag
                  (progn
                    (setq existingAnsi31Aligned (1+ existingAnsi31Aligned))
                    (if (and (cdr exItem) (not (member (strcase (cdr exItem)) modifiedBlockNames)))
                      (setq modifiedBlockNames (cons (strcase (cdr exItem)) modifiedBlockNames))
                    )
                  )
                )
              )
            )
          )

          ;; STEP 4: RESTORE LOCK STATES, REGEN & CLOSE UNDO
          (setq finalLockList nil)
          (foreach lName previouslyLocked
            (if (not (member (strcase lName) syncedLayerKeys))
              (setq finalLockList (cons lName finalLockList))
            )
          )
          (foreach rowSpec uniqueRows
            (if (and (nth 11 rowSpec)
                     (member (strcase (nth 0 rowSpec)) syncedLayerKeys))
              (setq finalLockList (cons (nth 0 rowSpec) finalLockList))
            )
          )
          (_R2L:SetLayersLocked doc finalLockList)
          (setq previouslyLocked nil)

          (if (or (> (length modifiedBlockNames) 0)
                  (> secHatchesCreated 0)
                  (> elevHatchesCreated 0)
                  (> staleDeleted 0)
                  (> existingAnsi31Aligned 0))
            (vl-catch-all-apply 'vla-Regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
          )

          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoStarted nil)
          (if (numberp oldHighlight) (vl-catch-all-apply 'setvar (list "HIGHLIGHT" oldHighlight)))
          (if (numberp oldRegenMode) (vl-catch-all-apply 'setvar (list "REGENMODE" oldRegenMode)))
          (setvar "CMDECHO" oldCmd)
          (_R2L:CleanupAllTempFiles)

          ;; SUMMARY REPORT
          (princ "\n================================================================")
          (princ (strcat "\n[R2L] Step 1 — Layers synced upfront: "
                         (itoa newLayerCount) " created, "
                         (itoa overwroteLayerCount) " overwritten"
                         (if (> keptLayerCount 0)
                           (strcat ", " (itoa keptLayerCount) " kept existing")
                           "")
                         (if (> failedLayerCount 0)
                           (strcat ", " (itoa failedLayerCount) " FAILED")
                           "")
                         "."))
          (princ (strcat "\n[R2L] Step 2 — Entities relayered   : "
                         (itoa totalRelayered) " of " (itoa scannedCount) " scanned (" propsMode
                         (if (> rgbTol 0) (strcat ", Tol=" (itoa rgbTol)) "") ")"
                         (if (> (length modifiedBlockNames) 0)
                           (strcat " (" (itoa (length modifiedBlockNames)) " block definition(s) updated)")
                           "")
                         (if (> failedEntityCount 0)
                           (strcat " [" (itoa failedEntityCount) " entity(ies) could not be modified]")
                           "")
                         "."))
          (if createHatches
            (princ (strcat "\n[R2L] Step 3 — Hatches created      : "
                           (itoa secHatchesCreated) " section, "
                           (itoa elevHatchesCreated) " elevation SOLID"
                           " of " (itoa (length regionQueue)) " region(s)"
                           (if (> staleDeleted 0)
                             (strcat " (replaced " (itoa staleDeleted) ")")
                             "")
                           " (Mult=" (_R2L:FormatNumCompact scaleMult 2) "x, Color=" colorStr ", Transp=" transpStr
                           (if (> hatchesFallbackSolid 0)
                             (strcat ", " (itoa hatchesFallbackSolid) " fell back to SOLID")
                             "")
                           (if (> hatchesFailed 0)
                             (strcat ", " (itoa hatchesFailed) " failed/skipped")
                             "")
                           ")."))
            (if (> staleDeleted 0)
              (princ (strcat "\n[R2L] Step 3 — Hatches OFF          : removed " (itoa staleDeleted) " previous R2L hatch(es)."))
            )
          )
          (if (> existingAnsi31Aligned 0)
            (princ (strcat "\n[R2L] Step 3 — Existing ANSI31      : " (itoa existingAnsi31Aligned)
                           " matched hatch(es) auto-aligned (V/H/ANSI37)."))
          )
          (foreach entry layerStatusMap
            (princ (strcat "\n  - " (_R2L:PadRight (nth 0 entry) 24)
                           " [" (_R2L:PadRight (nth 1 entry) 9) "] : "
                           (itoa (nth 2 entry)) " object(s)"))
          )
          (if layerWarnings
            (progn
              (princ "\n[R2L] Layer warnings:")
              (foreach w layerWarnings
                (princ (strcat "\n  ! " (car w) " : " (cdr w)))
              )
            )
          )
          (if hatchWarnings
            (progn
              (princ "\n[R2L] Hatch pattern warnings:")
              (foreach w hatchWarnings
                (princ (strcat "\n  ! " w))
              )
            )
          )
          (if unmatchedCounts
            (progn
              (princ (strcat "\n[R2L] Unmatched RGB color(s) left untouched ("
                             (itoa (length unmatchedCounts)) " unique):"))
              (foreach pair unmatchedCounts
                (princ (strcat "\n  ! RGB " (_R2L:PadRight (_R2L:RgbIntToString (car pair)) 13)
                               " : " (itoa (cdr pair)) " object(s)"))
              )
            )
          )
          (princ "\n================================================================")
        )
      )
    )
  )
  (princ)
)

;; Short alias
(defun c:R2L () (c:RGB2LAYER))

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[13_A2D_RGB_To_Layer.lsp] Auto2DProjector RGB-to-Layer module loaded (RGB2LAYER / R2L / A2D-R2L / A2R2L).")
)
(princ)
