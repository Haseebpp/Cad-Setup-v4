;;; ==========================================================================
;;; 11_RGB-To-Layer.lsp - Standalone RGB-to-Layer Sync & Reassignment Tool
;;; ==========================================================================
;;; Layer      : Commands (Priority 11) — 100% Self-Contained / Zero Dependencies
;;; Commands   : RGB2LAYER (Alias: R2L)
;;; Workflow   :
;;;   Step 1 — Create ALL pasted layers upfront; overwrite existing layers
;;;            with their full pasted specification (ACI color for dark CAD UI,
;;;            linetype, lineweight, plot, transparency, description, lock).
;;;   Step 2 — Check ALL selected (or active-space) entities (and optionally
;;;            nested block entities/attributes) one by one; relayer EVERY
;;;            exact RGB match (DXF 420) to its target layer with Color ByLayer
;;;            and Linetype / Lineweight / Transparency set to ByBlock FIRST,
;;;            queuing any matched HATCH entities for Step 3.
;;;   Step 3 — Convert all queued HATCH entities one by one (with full error
;;;            isolation & .pat pre-validation): existing SOLID hatches are
;;;            left untouched (keep SOLID, Color ByLayer & ByBlock props from
;;;            Step 2); non-SOLID / gradient hatches convert to layer pattern/
;;;            scale (x CANNOSCALE)/rotation ("NONE" or missing .pat -> SOLID)
;;;            with Color ACI 8, Transparency 50%, Linetype/Lineweight ByBlock,
;;;            and cleared background fill (NO draw order changes, ZERO entmod
;;;            on AcDbHatch).
;;;
;;; Portability: Works standalone via APPLOAD on any AutoCAD workstation and
;;;              also auto-loads cleanly via Cad-Setup-v4 Autorun.lsp.
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 0. SESSION STATE DEFAULTS
;;; --------------------------------------------------------------------------

(if (not (boundp '*R2L-LastRawText*))     (setq *R2L-LastRawText*     nil))
(if (not (boundp '*R2L-IncludeBlocks*))   (setq *R2L-IncludeBlocks*   T))
(if (not (boundp '*R2L-ConvertHatches*))  (setq *R2L-ConvertHatches*  T))
(if (not (boundp '*R2L-ActiveTempFiles*)) (setq *R2L-ActiveTempFiles* nil))

;; Standard AutoCAD AcLineWeight enum values (in 0.01 mm)
(setq *R2L-ValidLineweights*
  '(0 5 9 13 15 18 20 25 30 35 40 50 53 60 70 80 90 100 106 120 140 158 200 211))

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
        ";; Expected format:\n"
        ";; (\"LAYER-NAME\" ACI \"R,G,B\" \"LINETYPE\" LINEWEIGHT PLOT \"HATCH\" HSCALE HROT TRANSP LOCKED \"DESCRIPTION\")\n\n"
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
;;; 2. RGB & LAYER ROW PARSER
;;; --------------------------------------------------------------------------

;; _R2L:ParseIntStrict - Parses a non-negative integer string strictly, or returns nil
(defun _R2L:ParseIntStrict (s / i len ch ok)
  (setq s (vl-string-trim " \t" (if s s "")))
  (if (> (setq len (strlen s)) 0)
    (progn
      (setq i 1 ok T)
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

;; _R2L:ParseRgbString - Parses "R,G,B" (or ";" / space separated) -> (r g b rgbInt) or nil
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
          (setq vals (mapcar '_R2L:ParseIntStrict toks))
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

;; _R2L:NormalizeLayerRow - Validates a raw LISP row and returns a normalized spec list:
;;   (lName lAci rgbStr rgbInt lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc)
;; Returns nil if item is not a valid layer row or has an invalid AutoCAD layer name.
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
            lHatch  (if (and (> (length item) 6) (= (type (nth 6 item)) 'STR)) (nth 6 item) "NONE")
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

;; _R2L:ParseLayerText - Parses pasted text into a list of normalized layer specs.
;; Handles raw row lines, comments, markdown quotes/fences, or wrapped (setq ...) lists.
(defun _R2L:ParseLayerText (rawText / lines trimmed parsed norm rows cleaned buf form)
  (setq rows nil)
  (if (and rawText (= (type rawText) 'STR) (> (strlen rawText) 0))
    (progn
      (setq lines (_R2L:SplitLines rawText))
      ;; Pass A: fast line-by-line parsing (immune to stray fences / surrounding wrappers)
      (foreach ln lines
        (setq trimmed (vl-string-trim " \t" ln))
        (if (and (>= (strlen trimmed) 2) (= (substr trimmed 1 2) "'("))
          (setq trimmed (substr trimmed 2))
        )
        (if (and (> (strlen trimmed) 0)
                 (= (substr trimmed 1 1) "("))
          (progn
            (setq parsed (vl-catch-all-apply 'read (list trimmed)))
            (if (and (not (vl-catch-all-error-p parsed))
                     (setq norm (_R2L:NormalizeLayerRow parsed)))
              (setq rows (cons norm rows))
            )
          )
        )
      )
      (setq rows (reverse rows))

      ;; Pass B: fallback for multi-line rows or single-line wrapped forms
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
            (setq rows (reverse (_R2L:CollectRowsRecursive form nil)))
          )
        )
      )
    )
  )
  rows
)

;; _R2L:BuildTables - Builds deduplicated layer list + exact RGB lookup table.
;; Returns (list uniqueRows lookupAlist dupRgbCount dupNameCount annotatedRows)
;;   uniqueRows    : list of unique-by-name rowSpecs (created/overwritten upfront in Step 1)
;;   lookupAlist   : ((rgbInt . rowSpec) ...) — first row wins for RGB matching in Step 2
;;   dupRgbCount   : count of rows sharing an RGB with an earlier row
;;   dupNameCount  : count of rows sharing a layer name with an earlier row
;;   annotatedRows : ((rowSpec . tag) ...) where tag is nil, 'DUP_NAME, or 'DUP_RGB
(defun _R2L:BuildTables (rows / seenNames uniqueRows lookup dupRgb dupName annotated
                                lKey rgbInt tag)
  (setq seenNames  nil
        uniqueRows nil
        lookup     nil
        dupRgb     0
        dupName    0
        annotated  nil)
  (foreach row rows
    (setq lKey   (strcase (nth 0 row))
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
    (setq annotated (cons (cons row tag) annotated))
  )
  (list (reverse uniqueRows) (reverse lookup) dupRgb dupName (reverse annotated))
)

;;; --------------------------------------------------------------------------
;;; 2b. ANNOTATIVE SCALE HELPERS (SELF-CONTAINED)
;;; --------------------------------------------------------------------------

;; _R2L:GetAnnoScaleRatio - Computes modelspace scale multiplier from CANNOSCALEVALUE
;; (drawing units per paper unit, e.g. 1:20 -> 20.0), falling back to DIMSCALE or 1.0.
(defun _R2L:GetAnnoScaleRatio ( / cVal dimSc )
  (setq cVal (vl-catch-all-apply 'getvar (list "CANNOSCALEVALUE")))
  (if (vl-catch-all-error-p cVal) (setq cVal nil))
  (cond
    ((and (numberp cVal) (> cVal 0.0))
     (/ 1.0 (float cVal)))
    ((and (not (vl-catch-all-error-p (setq dimSc (vl-catch-all-apply 'getvar (list "DIMSCALE")))))
          (numberp dimSc) (> dimSc 0.0))
     (float dimSc))
    (T 1.0)
  )
)

;; _R2L:GetAnnoScaleName - Returns active CANNOSCALE name string (e.g. "1:20")
(defun _R2L:GetAnnoScaleName ( / scName )
  (setq scName (vl-catch-all-apply 'getvar (list "CANNOSCALE")))
  (if (and (not (vl-catch-all-error-p scName)) (= (type scName) 'STR) (> (strlen scName) 0))
    scName
    "1:1"
  )
)

;; _R2L:IsEntityAnnotativeP - Pure read-only XDATA check (100% safe on block sub-entities)
(defun _R2L:IsEntityAnnotativeP (ent / ed xd appData)
  (if (and ent (= (type ent) 'ENAME)
           (setq ed (entget ent '("AcadAnnotative")))
           (setq xd (assoc -3 ed))
           (setq appData (assoc "AcadAnnotative" (cdr xd))))
    (not (null (member '(1070 . 1) (cdr appData))))
    nil
  )
)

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
;;; 3. DCL PREVIEW & PASTE DIALOG (SELF-CONTAINED TEMP DCL)
;;; --------------------------------------------------------------------------

;; _R2L:WriteTempDcl - Writes temporary DCL dialog file and returns its path
(defun _R2L:WriteTempDcl ( / dclPath fh)
  (setq dclPath (_R2L:TrackTempFile (vl-filename-mktemp "r2l_ui_" nil ".dcl")))
  (if (and dclPath (setq fh (open dclPath "w")))
    (progn
      (foreach ln
        '(
          "r2l_dialog : dialog {"
          "  label = \"RGB to Layer Sync & Reassignment (RGB2LAYER / R2L)\";"
          "  : text {"
          "    key = \"lbl_status\";"
          "    width = 104;"
          "  }"
          "  : boxed_column {"
          "    label = \"Parsed Layer Specifications (All Layers Created/Overwritten Upfront)\";"
          "    : text {"
          "      key = \"lbl_header\";"
          "      fixed_width_font = true;"
          "      value = \"Layer Name                 | ACI | RGB             | Hatch Spec           | Step 1 Action\";"
          "    }"
          "    : list_box {"
          "      key = \"lst_layers\";"
          "      fixed_width_font = true;"
          "      width = 104;"
          "      height = 15;"
          "      allow_accept = false;"
          "    }"
          "    : row {"
          "      : button {"
          "        key = \"btn_paste\";"
          "        label = \"Paste from Clipboard\";"
          "        width = 24;"
          "      }"
          "      : button {"
          "        key = \"btn_notepad\";"
          "        label = \"Edit in Notepad...\";"
          "        width = 24;"
          "      }"
          "      : button {"
          "        key = \"btn_clear\";"
          "        label = \"Clear\";"
          "        width = 14;"
          "      }"
          "      spacer_1;"
          "    }"
          "  }"
          "  : boxed_column {"
          "    label = \"Options & Execution Steps\";"
          "    : toggle {"
          "      key = \"chk_blocks\";"
          "      label = \"Include nested entities inside selected blocks (non-Xref)\";"
          "    }"
          "    : toggle {"
          "      key = \"chk_hatches\";"
          "      label = \"Convert matching HATCH entities to layer hatch pattern, scale & rotation\";"
          "    }"
          "    : text {"
          "      key = \"lbl_hatch_info\";"
          "      width = 104;"
          "    }"
          "    : text {"
          "      value = \"Step 1: Sync ALL layers | Step 2: Relayer ALL elements | Step 3: Convert matched HATCHes one by one.\";"
          "    }"
          "  }"
          "  spacer_1;"
          "  : row {"
          "    fixed_width = true;"
          "    alignment = centered;"
          "    : button {"
          "      key = \"accept\";"
          "      label = \"Run\";"
          "      is_default = true;"
          "      width = 16;"
          "    }"
          "    : button {"
          "      key = \"cancel\";"
          "      label = \"Cancel\";"
          "      is_cancel = true;"
          "      width = 16;"
          "    }"
          "  }"
          "}"
         )
        (write-line ln fh)
      )
      (close fh)
      dclPath
    )
    nil
  )
)

;; _R2L:FormatPreviewRow - Formats one layer row for the fixed-width DCL list_box
(defun _R2L:FormatPreviewRow (row tag / lName lAci rgbStr lHatch lHScale lHRot hatchDisp baseAction status)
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
        baseAction (if (tblsearch "LAYER" lName) "OVERWRITE existing" "CREATE new")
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

;; _R2L:ShowDialog - Displays the interactive preview/paste DCL dialog.
;; Returns (list uniqueRows lookup includeBlocks convertHatches) on Run, or nil on Cancel.
(defun _R2L:ShowDialog ( / dclPath dclId rawText sourceTag rows built uniqueRows lookup
                           dupRgb dupName annotated includeBlocks convertHatches
                           annoName annoRatio loopDone dlgRc result edited clipTxt _RefreshUi)
  (setq includeBlocks  *R2L-IncludeBlocks*
        convertHatches *R2L-ConvertHatches*
        annoName       (_R2L:GetAnnoScaleName)
        annoRatio      (_R2L:GetAnnoScaleRatio)
        loopDone       nil
        result         nil
        dclId          -1)

  ;; Initial load: try Clipboard first; fall back to session cache if clipboard has no valid rows
  (setq clipTxt (_R2L:GetClipboardText))
  (if (and clipTxt (setq rows (_R2L:ParseLayerText clipTxt)))
    (setq rawText   clipTxt
          sourceTag "Clipboard")
    (if (and *R2L-LastRawText* (setq rows (_R2L:ParseLayerText *R2L-LastRawText*)))
      (setq rawText   *R2L-LastRawText*
            sourceTag "Last session list")
      (setq rawText   (if clipTxt clipTxt "")
            rows      nil
            sourceTag "Empty")
    )
  )

  ;; Helper: repopulate list_box, status banner, and Run button state
  (defun _RefreshUi (srcLabel / layerCount rgbCount warnStr)
    (setq rows       (_R2L:ParseLayerText rawText)
          built      (_R2L:BuildTables rows)
          uniqueRows (nth 0 built)
          lookup     (nth 1 built)
          dupRgb     (nth 2 built)
          dupName    (nth 3 built)
          annotated  (nth 4 built)
          layerCount (length uniqueRows)
          rgbCount   (length lookup)
          warnStr    "")
    (if (> dupName 0)
      (setq warnStr (strcat warnStr " [" (itoa dupName) " dup name skipped]"))
    )
    (if (> dupRgb 0)
      (setq warnStr (strcat warnStr " [" (itoa dupRgb) " dup RGB: first wins]"))
    )
    (start_list "lst_layers")
    (if annotated
      (foreach pair annotated
        (add_list (_R2L:FormatPreviewRow (car pair) (cdr pair)))
      )
      (add_list "(No valid layer rows parsed. Copy your layer rows and click 'Paste from Clipboard' or 'Edit in Notepad...'.)")
    )
    (end_list)
    (if (> layerCount 0)
      (progn
        (set_tile "lbl_status"
          (strcat "Source: " srcLabel " | Ready: " (itoa layerCount) " layer(s), "
                  (itoa rgbCount) " unique RGB(s)" warnStr))
        (mode_tile "accept" 0)
      )
      (progn
        (set_tile "lbl_status"
          (strcat "Source: " srcLabel " | No valid layer rows found. Paste rows or use Edit in Notepad."))
        (mode_tile "accept" 1)
      )
    )
  )

  (setq dclPath (_R2L:WriteTempDcl))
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
            (set_tile "chk_blocks"  (if includeBlocks  "1" "0"))
            (set_tile "chk_hatches" (if convertHatches "1" "0"))
            (set_tile "lbl_hatch_info"
              (strcat "Non-SOLID Hatches: Scale x CANNOSCALE (" annoName " = " (rtos annoRatio 2 2)
                      "x), ACI 8, Transp 50% | SOLID Hatches: untouched (ByLayer)"))
            (_RefreshUi sourceTag)

            (action_tile "chk_blocks"  "(setq includeBlocks  (= $value \"1\"))")
            (action_tile "chk_hatches" "(setq convertHatches (= $value \"1\"))")
            (action_tile "btn_paste"
              "(progn
                 (setq clipTxt (_R2L:GetClipboardText))
                 (if clipTxt
                   (progn (setq rawText clipTxt sourceTag \"Clipboard\") (_RefreshUi sourceTag))
                   (set_tile \"lbl_status\" \"Clipboard is empty or contains no text.\")
                 )
               )")
            (action_tile "btn_clear"
              "(progn (setq rawText \"\" sourceTag \"Cleared\") (_RefreshUi sourceTag))")
            (action_tile "btn_notepad" "(done_dialog 2)")
            (action_tile "accept"      "(done_dialog 1)")
            (action_tile "cancel"      "(done_dialog 0)")

            (setq dlgRc (start_dialog))
            (vl-catch-all-apply 'unload_dialog (list dclId))
            (setq dclId -1)

            (cond
              ;; 1 = Run
              ((= dlgRc 1)
               (setq *R2L-IncludeBlocks*  includeBlocks
                     *R2L-ConvertHatches* convertHatches)
               (if (> (length uniqueRows) 0)
                 (setq *R2L-LastRawText* rawText
                       result            (list uniqueRows lookup includeBlocks convertHatches))
               )
               (setq loopDone T)
              )
              ;; 2 = Edit in Notepad, then reopen dialog
              ((= dlgRc 2)
               (setq edited (_R2L:EditInNotepad rawText))
               (if edited
                 (setq rawText edited sourceTag "Notepad")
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

;;; --------------------------------------------------------------------------
;;; 4. STEP 1 — UPFRONT LAYER CREATION & OVERWRITE ENGINE
;;; --------------------------------------------------------------------------

;; _R2L:LoadLinetype - Loads linetype from acadiso.lin / acad.lin if missing.
;; Returns T if linetype is ready in drawing, nil if unavailable.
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

;; _R2L:LayerHasTransparencyXdata - Returns T if layer currently stores custom transparency
(defun _R2L:LayerHasTransparencyXdata (layName / layEname ed xd)
  (if (and layName
           (setq layEname (tblobjname "LAYER" layName))
           (setq ed (entget layEname '("AcCmTransparency")))
           (setq xd (assoc -3 ed)))
    T
    nil
  )
)

;; _R2L:SetLayerTransparencySafe - Sets layer transparency (0..90) using command-s when available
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

;; _R2L:EnsureAndSyncLayer - Creates missing layer OR overwrites existing layer with full spec.
;; Leaves layer unlocked so Step 2 can freely relayer entities; caller applies final lock state.
;; Returns (list statusTag warnMsg) where statusTag is "NEW", "OVERWROTE", or "FAILED".
(defun _R2L:EnsureAndSyncLayer (doc rowSpec / existed lName lAci lType lWt lPlot lTrans lDesc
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

  (if (not (and doc lName (snvalid lName)))
    (list "FAILED" "Invalid layer name or inactive document")
    (progn
      ;; 1. Ensure linetype is loaded (warn gracefully if .lin lacks it)
      (setq ltReady (_R2L:LoadLinetype doc lType))
      (if (and (not ltReady) (/= (strcase lType) "CONTINUOUS"))
        (setq warns (cons (strcat "linetype '" lType "' not found") warns))
      )

      ;; 2. Create or fetch layer object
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
              ;; Keep unlocked for Step 2 entity reassignment
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))

              ;; Color -> ACI (Column 2) for AutoCAD dark interface; clears any prior TrueColor
              (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
              (if (and tcObj (not (vl-catch-all-error-p tcObj)))
                (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 195))) ;; acColorMethodByACI = 195
                        (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tcObj lAci)))
                        (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list layObj tcObj))))
                  (vl-catch-all-apply 'vla-put-Color (list layObj lAci))
                )
                (vl-catch-all-apply 'vla-put-Color (list layObj lAci))
              )

              ;; Linetype
              (if (and ltReady lType (tblsearch "LTYPE" lType))
                (vl-catch-all-apply 'vla-put-Linetype (list layObj lType))
              )

              ;; Lineweight (already snapped to valid AcLineWeight enum)
              (if (numberp lWt)
                (vl-catch-all-apply 'vla-put-Lineweight (list layObj (fix lWt)))
              )

              ;; Plottable (Defpoints ignores plottable=T safely via catch)
              (vl-catch-all-apply 'vla-put-Plottable (list layObj (if lPlot :vlax-true :vlax-false)))

              ;; Description
              (if (= (type lDesc) 'STR)
                (vl-catch-all-apply 'vla-put-Description (list layObj lDesc))
              )

              ;; Transparency (apply if > 0, OR reset to 0 if existing layer had transparency)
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

;;; --------------------------------------------------------------------------
;;; 5. LAYER LOCK STATE HELPERS
;;; --------------------------------------------------------------------------

;; _R2L:UnlockAllLayers - Unlocks all locked layers and returns list of their names
(defun _R2L:UnlockAllLayers (doc / layers locked layObj)
  (setq locked nil)
  (if doc
    (progn
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (and layers (not (vl-catch-all-error-p layers)))
        (vlax-for layObj layers
          (if (= (vla-get-Lock layObj) :vlax-true)
            (progn
              (setq locked (cons (vla-get-Name layObj) locked))
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
            )
          )
        )
      )
    )
  )
  locked
)

;; _R2L:EnsureLayerUnlocked - Defensive single-layer unlock check
(defun _R2L:EnsureLayerUnlocked (doc layName / layers layObj)
  (if (and doc layName (= (type layName) 'STR) (tblsearch "LAYER" layName))
    (progn
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (and layers (not (vl-catch-all-error-p layers)))
        (progn
          (setq layObj (vl-catch-all-apply 'vla-Item (list layers layName)))
          (if (and layObj (not (vl-catch-all-error-p layObj))
                   (= (vla-get-Lock layObj) :vlax-true))
            (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
          )
        )
      )
    )
  )
)

;; _R2L:SetLayersLocked - Locks every existing layer in layerNames
(defun _R2L:SetLayersLocked (doc layerNames / layers layObj)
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
;;; 6. STEP 2 — ENTITY CHECK & ONE-BY-ONE RELAYERING ENGINE
;;; --------------------------------------------------------------------------

;; _R2L:GetEntityRgbInt - Returns 24-bit TrueColor integer if entity has explicit DXF 420, else nil
(defun _R2L:GetEntityRgbInt (ent / ed c420)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)) (setq c420 (assoc 420 ed)))
    (logand (cdr c420) 16777215)
    nil
  )
)

;; _R2L:SetEntityTransparencyByBlock - Pure ActiveX transparency = ByBlock (ZERO entmod on HATCH)
(defun _R2L:SetEntityTransparencyByBlock (obj / res)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'EntityTransparency "ByBlock")))
      (if (vl-catch-all-error-p res)
        (vl-catch-all-apply 'vlax-put-property (list obj 'Transparency "ByBlock"))
      )
    )
  )
)

;; _R2L:SetBlockInheritProps - Pure ActiveX setter for Linetype, Lineweight & Transparency -> ByBlock
(defun _R2L:SetBlockInheritProps (obj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      ;; Linetype = "ByBlock"
      (if (vlax-property-available-p obj 'Linetype)
        (vl-catch-all-apply 'vla-put-Linetype (list obj "ByBlock"))
      )
      ;; Lineweight = -2 (acLnWtByBlock)
      (if (vlax-property-available-p obj 'Lineweight)
        (vl-catch-all-apply 'vla-put-Lineweight (list obj -2))
      )
      ;; Transparency = "ByBlock"
      (_R2L:SetEntityTransparencyByBlock obj)
    )
  )
)

;; _R2L:AssignLayerAndColorByLayer - Assigns targetLay, sets Color to ByLayer,
;; and sets Linetype, Lineweight, and Transparency to ByBlock (for block inheritance).
;; Never calls entmod on HATCH entities (prevents AcDbHatch DXF corruption/crashes).
;; Returns T if entity now sits on targetLay with no RGB/ColorBook/ACI override, nil otherwise.
(defun _R2L:AssignLayerAndColorByLayer (doc ent targetLay / ed isHatch curLay obj tcObj cleaned modRes)
  (if (and ent (= (type ent) 'ENAME) targetLay (tblsearch "LAYER" targetLay) (setq ed (entget ent)))
    (progn
      (setq isHatch (= (cdr (assoc 0 ed)) "HATCH")
            curLay  (cdr (assoc 8 ed)))
      ;; Defensive: ensure source & target layers are unlocked
      (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
      (_R2L:EnsureLayerUnlocked doc targetLay)

      ;; Method 1: ActiveX Layer + Color = ByLayer + Linetype/Lineweight/Transparency = ByBlock
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj targetLay))
          (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
          (if (and tcObj (not (vl-catch-all-error-p tcObj)))
            (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 192))) ;; acColorMethodByLayer = 192
                    (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
              (vl-catch-all-apply 'vla-put-Color (list obj 256))
            )
            (vl-catch-all-apply 'vla-put-Color (list obj 256))
          )
          (_R2L:SetBlockInheritProps obj)
        )
      )

      ;; Method 2: Defensive DXF verification & fallback for NON-HATCH entities ONLY
      (if (not isHatch)
        (progn
          (setq ed (entget ent))
          (if (and ed
                   (or (/= (strcase (cdr (assoc 8 ed))) (strcase targetLay))
                       (assoc 420 ed)
                       (assoc 430 ed)
                       (and (assoc 62 ed) (/= (cdr (assoc 62 ed)) 256))
                       (not (and (assoc 6 ed) (= (strcase (cdr (assoc 6 ed))) "BYBLOCK")))
                       (not (and (assoc 370 ed) (= (cdr (assoc 370 ed)) -2)))
                       (not (and (assoc 440 ed) (= (cdr (assoc 440 ed)) 16777216)))))
            (progn
              (setq cleaned
                (vl-remove-if '(lambda (pair) (member (car pair) '(6 62 370 420 430 440))) ed))
              (setq cleaned (subst (cons 8 targetLay) (assoc 8 cleaned) cleaned)
                    cleaned (append cleaned (list '(6 . "ByBlock") '(370 . -2) '(440 . 16777216))))
              (setq modRes (vl-catch-all-apply 'entmod (list cleaned)))
              (if (not (vl-catch-all-error-p modRes))
                (vl-catch-all-apply 'entupd (list ent))
              )
            )
          )
        )
      )

      ;; Final verification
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
    nil
  )
)

;; _R2L:ClearHatchBackgroundColor - Pure ActiveX background fill removal (ZERO entmod on HATCH)
(defun _R2L:ClearHatchBackgroundColor (hObj / bgCol curMeth noneMethod)
  (if (and hObj (not (vl-catch-all-error-p hObj)) (= (type hObj) 'VLA-OBJECT)
           (vlax-property-available-p hObj 'BackgroundColor))
    (progn
      (setq bgCol (vl-catch-all-apply 'vla-get-BackgroundColor (list hObj)))
      (if (and bgCol (not (vl-catch-all-error-p bgCol)))
        (progn
          (setq noneMethod (if (boundp 'acColorMethodNone) acColorMethodNone 198)
                curMeth    (vl-catch-all-apply 'vla-get-ColorMethod (list bgCol)))
          ;; Only mutate BackgroundColor if a background fill is actually set
          (if (and (not (vl-catch-all-error-p curMeth))
                   (numberp curMeth)
                   (/= curMeth noneMethod)
                   (/= curMeth 0))
            (progn
              (vl-catch-all-apply 'vla-put-ColorMethod (list bgCol noneMethod))
              (vl-catch-all-apply 'vla-put-BackgroundColor (list hObj bgCol))
            )
          )
        )
      )
    )
  )
)

;; _R2L:SetEntityTransparencyValue - Pure ActiveX transparency setter ("ByBlock", "ByLayer", or "0".."90")
(defun _R2L:SetEntityTransparencyValue (obj strVal / res)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT) (= (type strVal) 'STR))
    (progn
      (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'EntityTransparency strVal)))
      (if (vl-catch-all-error-p res)
        (vl-catch-all-apply 'vlax-put-property (list obj 'Transparency strVal))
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
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 195))) ;; acColorMethodByACI = 195
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tcObj aciCol)))
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj aciCol))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj aciCol))
      )
    )
  )
)

;; _R2L:ConvertHatchFromRow - Crash-proof hatch pattern & style converter (Step 3).
;; Assumes Step 2 already assigned the entity to its target layer (Color ByLayer, ByBlock props).
;;   - Pure ActiveX ONLY (ZERO entmod on AcDbHatch)
;;   - Validates write-enabled, non-erased, NumberOfLoops > 0 BEFORE touching pattern
;;   - Existing SOLID hatches (non-gradient): untouched in Step 3 (keep SOLID, Color ByLayer, ByBlock)
;;   - Non-SOLID / Gradient hatches:
;;       * Uses pre-validated patType (1=PreDefined, 2=Custom, nil=missing -> SOLID)
;;       * Pattern: Col 7 ("NONE" or empty -> "SOLID"; missing/failed -> "SOLID" + warning)
;;       * Scale: Col 8 * annoRatio (literal Col 8 if hatch is already annotative)
;;       * Rotation: Col 9 degrees -> radians
;;       * Clears background fill & converts Gradient (HatchObjectType 1 -> 0)
;;       * Style: Color = ACI 8 (Dark Gray), Transparency = 50%, Linetype/Lineweight = ByBlock
;;         (NO draw order change)
;; Returns (list okFlag outcomeTag warnMsg)
;;   outcomeTag: 'CONVERTED | 'KEPT_SOLID | 'NONE_TO_SOLID | 'FALLBACK_SOLID | 'SKIPPED_DEGENERATE | 'FAILED
(defun _R2L:ConvertHatchFromRow (doc ent rowSpec annoRatio patType /
                                     targetLay rawPat baseScale rotDeg curLay ed hObj
                                     oName numLoops curPat isGrad setRes evalRes effScale angRad
                                     outcome warnMsg ok)
  (setq targetLay (nth 0 rowSpec)
        rawPat    (strcase (vl-string-trim " \t" (if (nth 7 rowSpec) (nth 7 rowSpec) "")))
        baseScale (if (and (numberp (nth 8 rowSpec)) (> (nth 8 rowSpec) 0.0)) (float (nth 8 rowSpec)) 1.0)
        rotDeg    (if (numberp (nth 9 rowSpec)) (float (nth 9 rowSpec)) 0.0)
        outcome   'CONVERTED
        warnMsg   nil
        ok        nil)

  (if (and ent (= (type ent) 'ENAME) targetLay (tblsearch "LAYER" targetLay) (setq ed (entget ent)))
    (progn
      ;; Defensive unlock of source & target layers
      (setq curLay (cdr (assoc 8 ed)))
      (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
      (_R2L:EnsureLayerUnlocked doc targetLay)

      (setq hObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and hObj
               (not (vl-catch-all-error-p hObj))
               (= (type hObj) 'VLA-OBJECT)
               (not (vlax-erased-p hObj))
               (vlax-read-enabled-p hObj)
               (vlax-write-enabled-p hObj)
               (not (vl-catch-all-error-p (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list hObj)))))
               (= oName "AcDbHatch"))
        (progn
          ;; Detect current pattern & gradient state first
          (setq curPat (vl-catch-all-apply 'vla-get-PatternName (list hObj)))
          (if (or (vl-catch-all-error-p curPat) (/= (type curPat) 'STR))
            (setq curPat "")
            (setq curPat (strcase curPat))
          )
          (setq isGrad nil)
          (if (vlax-property-available-p hObj 'HatchObjectType)
            (progn
              (setq setRes (vl-catch-all-apply 'vla-get-HatchObjectType (list hObj)))
              (if (and (not (vl-catch-all-error-p setRes)) (= setRes 1))
                (setq isGrad T)
              )
            )
          )

          ;; Existing SOLID hatch (non-gradient): do NOT touch in Step 3!
          ;; (Keeps SOLID pattern, Color ByLayer, and ByBlock properties from Step 2.)
          (if (and (not isGrad) (= curPat "SOLID"))
            (setq ok      T
                  outcome 'KEPT_SOLID)
            (progn
              ;; Ensure target layer is set
              (vl-catch-all-apply 'vla-put-Layer (list hObj targetLay))

              ;; Check loop integrity BEFORE touching pattern/evaluate (0-loop hatches can crash AutoCAD)
              (setq numLoops (vl-catch-all-apply 'vla-get-NumberOfLoops (list hObj)))
              (if (or (vl-catch-all-error-p numLoops) (not (numberp numLoops)) (<= numLoops 0))
                (progn
                  ;; Degenerate 0-loop non-SOLID hatch: apply safe styling ONLY, skip pattern evaluation
                  (_R2L:SetEntityColorAci hObj 8)
                  (_R2L:SetBlockInheritProps hObj)
                  (_R2L:SetEntityTransparencyValue hObj "50")
                  (setq ok      T
                        outcome 'SKIPPED_DEGENERATE
                        warnMsg "degenerate hatch (0 loops) — styled only, pattern skipped")
                )
                (progn
                  ;; Convert gradient to regular hatch before pattern conversion
                  (if isGrad
                    (vl-catch-all-apply 'vla-put-HatchObjectType (list hObj 0))
                  )

                  ;; Clear solid background fill color ONLY if one is set
                  (_R2L:ClearHatchBackgroundColor hObj)

                  ;; Apply Pattern, Scale (x CANNOSCALE), Rotation & Evaluate
                  (cond
                    ;; Layer specifies "NONE" or empty -> convert to SOLID fill
                    ((or (= rawPat "") (= rawPat "NONE"))
                     (setq outcome 'NONE_TO_SOLID)
                     (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                     (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                    )
                    ;; Layer explicitly specifies "SOLID"
                    ((= rawPat "SOLID")
                     (setq outcome 'CONVERTED)
                     (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                     (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                    )
                    ;; Pattern not found in .pat files -> safe SOLID fallback (zero failed COM calls)
                    ((null patType)
                     (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                     (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                     (setq outcome 'FALLBACK_SOLID
                           warnMsg (strcat "pattern '" rawPat "' not found -> SOLID"))
                    )
                    ;; Valid PreDefined (1) or Custom (2) hatch pattern
                    (T
                     (setq effScale (if (_R2L:IsEntityAnnotativeP ent)
                                      baseScale
                                      (* baseScale (if (and (numberp annoRatio) (> annoRatio 0.0)) annoRatio 1.0)))
                           angRad   (* rotDeg (/ pi 180.0)))
                     (setq setRes (vl-catch-all-apply 'vla-SetPattern (list hObj patType rawPat)))
                     (if (not (vl-catch-all-error-p setRes))
                       (progn
                         (vl-catch-all-apply 'vla-put-PatternScale (list hObj effScale))
                         (vl-catch-all-apply 'vla-put-PatternAngle (list hObj angRad))
                         (setq evalRes (vl-catch-all-apply 'vla-Evaluate (list hObj)))
                         (if (vl-catch-all-error-p evalRes)
                           (progn
                             ;; Fallback to SOLID if pattern evaluation failed (e.g. dense scale overflow)
                             (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                             (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                             (setq outcome 'FALLBACK_SOLID
                                   warnMsg (strcat "pattern '" rawPat "' failed evaluate -> SOLID"))
                           )
                         )
                       )
                       (progn
                         ;; Fallback to SOLID if COM rejected pattern
                         (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                         (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                         (setq outcome 'FALLBACK_SOLID
                               warnMsg (strcat "pattern '" rawPat "' rejected -> SOLID"))
                       )
                     )
                    )
                  )

                  ;; Apply styling for converted non-SOLID hatches (NO draw order change):
                  ;; Color = ACI 8 (Dark Gray), Linetype/Lineweight = ByBlock, Transparency = 50%
                  (_R2L:SetEntityColorAci hObj 8)
                  (_R2L:SetBlockInheritProps hObj)
                  (_R2L:SetEntityTransparencyValue hObj "50")
                  (vl-catch-all-apply 'vla-Update (list hObj))

                  (setq ok T)
                )
              )
            )
          )
        )
        (setq outcome 'FAILED)
      )
    )
    (setq outcome 'FAILED)
  )
  (list ok outcome warnMsg)
)

;; _R2L:IncrementAssocCount - Increments integer counter in an alist ((key . count) ...)
(defun _R2L:IncrementAssocCount (key alist / pair)
  (if (setq pair (assoc key alist))
    (subst (cons key (1+ (cdr pair))) pair alist)
    (append alist (list (cons key 1)))
  )
)

;; _R2L:IsEditableBlockDefP - Returns T if block definition is safe to scan/modify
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
;;; 7. MAIN COMMAND: RGB2LAYER (ALIAS: R2L)
;;; --------------------------------------------------------------------------

(defun c:RGB2LAYER ( / *error* acadApp doc blocks preSS dlgRes uniqueRows lookup
                       includeBlocks convertHatches annoRatio annoName
                       ss targetTab oldCmd undoStarted previouslyLocked
                       layerStatusMap syncedLayerKeys newLayerCount overwroteLayerCount
                       failedLayerCount layerWarnings
                       scannedCount totalRelayered failedEntityCount
                       hatchQueue patCache hatchesConverted hatchesKeptSolid hatchesFallbackSolid
                       hatchesFailed hatchWarnings
                       hItem hEnt hRow hBlk patLookup patType hRes hOk hOutcome hWarn warnKey
                       unmatchedCounts processedBlocks modifiedBlockNames
                       i ent ed blkName vlaIns effName
                       syncRes statusTag warnMsg rowSpec layName finalLockList
                       _ProcessSingleEntity _ProcessInsertAttribs _ProcessBlockDef)

  (setq acadApp          (vl-catch-all-apply 'vlax-get-acad-object nil)
        doc              (if (and acadApp (not (vl-catch-all-error-p acadApp)))
                           (vl-catch-all-apply 'vla-get-ActiveDocument (list acadApp)))
        blocks           (if (and doc (not (vl-catch-all-error-p doc)))
                           (vl-catch-all-apply 'vla-get-Blocks (list doc)))
        oldCmd           (getvar "CMDECHO")
        undoStarted      nil
        previouslyLocked nil)

  (defun *error* (msg / guard)
    ;; Flush any stray active command safely (bounded loop, never hangs)
    (setq guard 0)
    (while (and (> (getvar "CMDACTIVE") 0) (< guard 5))
      (setq guard (1+ guard))
      (if (fboundp 'command-s)
        (vl-catch-all-apply 'command-s (list ""))
        (vl-catch-all-apply 'command   (list ""))
      )
    )
    ;; Clean up any temp DCL/TXT files
    (_R2L:CleanupAllTempFiles)
    ;; Restore previously locked layers
    (if (and doc (not (vl-catch-all-error-p doc)) previouslyLocked)
      (vl-catch-all-apply '_R2L:SetLayersLocked (list doc previouslyLocked))
    )
    ;; Close open undo mark cleanly
    (if (and doc (not (vl-catch-all-error-p doc)) undoStarted)
      (vl-catch-all-apply 'vla-EndUndoMark (list doc))
    )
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
      ;; 1. Capture Pickfirst pre-selection BEFORE opening DCL dialog
      (setq preSS (ssget "_I"))

      ;; 2. Open DCL paste/preview dialog
      (setq dlgRes (_R2L:ShowDialog))
      (if (null dlgRes)
        (princ "\n[R2L] Cancelled.")
        (progn
          (setq uniqueRows     (nth 0 dlgRes)
                lookup         (nth 1 dlgRes)
                includeBlocks  (nth 2 dlgRes)
                convertHatches (nth 3 dlgRes)
                annoRatio      (_R2L:GetAnnoScaleRatio)
                annoName       (_R2L:GetAnnoScaleName))

          ;; 3. Acquire selection BEFORE mutating drawing (so Esc cancels cleanly)
          (if (and preSS (> (sslength preSS) 0))
            (setq ss preSS)
            (progn
              (princ "\n[R2L] Select objects to check & relayer [Enter for All in active space]: ")
              (setq ss (ssget))
              (if (null ss)
                (progn
                  (setq targetTab
                    (if (or (= (getvar "TILEMODE") 1) (> (getvar "CVPORT") 1))
                      "Model"
                      (getvar "CTAB")))
                  (setq ss (ssget "_X" (list (cons 410 targetTab))))
                  (princ (strcat "\n[R2L] Target: All "
                                 (if ss (itoa (sslength ss)) "0")
                                 " object(s) in active space (" targetTab ")."))
                )
              )
            )
          )

          ;; ----------------------------------------------------------------
          ;; BEGIN ATOMIC TRANSACTION (STEP 1 + STEP 2 IN ONE UNDO STEP)
          ;; ----------------------------------------------------------------
          (setvar "CMDECHO" 0)
          (vl-catch-all-apply 'vla-StartUndoMark (list doc))
          (setq undoStarted T)

          ;; Temporarily unlock all locked layers so Step 1 & Step 2 succeed smoothly
          (setq previouslyLocked (_R2L:UnlockAllLayers doc))

          ;; ----------------------------------------------------------------
          ;; STEP 1: CREATE ALL LAYERS UPFRONT & OVERWRITE EXISTING ONES
          ;; ----------------------------------------------------------------
          (setq layerStatusMap      nil
                syncedLayerKeys     nil
                newLayerCount       0
                overwroteLayerCount 0
                failedLayerCount    0
                layerWarnings       nil)

          (princ (strcat "\n[R2L] Step 1/3: Creating & overwriting "
                         (itoa (length uniqueRows)) " layer(s) upfront..."))

          (foreach rowSpec uniqueRows
            (setq layName   (nth 0 rowSpec)
                  syncRes   (_R2L:EnsureAndSyncLayer doc rowSpec)
                  statusTag (nth 0 syncRes)
                  warnMsg   (nth 1 syncRes))
            (cond
              ((= statusTag "NEW")
               (setq newLayerCount   (1+ newLayerCount)
                     syncedLayerKeys (cons (strcase layName) syncedLayerKeys)))
              ((= statusTag "OVERWROTE")
               (setq overwroteLayerCount (1+ overwroteLayerCount)
                     syncedLayerKeys     (cons (strcase layName) syncedLayerKeys)))
              (T
               (setq failedLayerCount (1+ failedLayerCount)))
            )
            (if warnMsg
              (setq layerWarnings (append layerWarnings (list (cons layName warnMsg))))
            )
            (setq layerStatusMap
              (append layerStatusMap (list (list layName statusTag 0))))
          )

          ;; ----------------------------------------------------------------
          ;; STEP 2: CHECK ALL OBJECTS & RELAYER ALL ELEMENTS FIRST
          ;;         (Queues matched HATCH entities for Step 3)
          ;; ----------------------------------------------------------------
          (setq scannedCount         0
                totalRelayered       0
                failedEntityCount    0
                hatchQueue           nil
                patCache             nil
                hatchesConverted     0
                hatchesKeptSolid     0
                hatchesFallbackSolid 0
                hatchesFailed        0
                hatchWarnings        nil
                unmatchedCounts      nil
                processedBlocks      nil
                modifiedBlockNames   nil)

          ;; Check one entity, relayer to target layer + Color ByLayer first,
          ;; and queue any matched HATCH for Step 3 conversion.
          (defun _ProcessSingleEntity (e inBlkName / eEd eType rgbInt hit row targetLay ok)
            (if (and e (= (type e) 'ENAME) (setq eEd (entget e)))
              (progn
                (setq scannedCount (1+ scannedCount))
                (if (setq rgbInt (_R2L:GetEntityRgbInt e))
                  (if (setq hit (assoc rgbInt lookup))
                    (progn
                      (setq row       (cdr hit)
                            targetLay (nth 0 row)
                            eType     (cdr (assoc 0 eEd))
                            ok        (vl-catch-all-apply
                                        '_R2L:AssignLayerAndColorByLayer
                                        (list doc e targetLay)))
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
                          ;; Queue matched HATCH for Step 3 AFTER all layers are assigned
                          (if (and convertHatches (= eType "HATCH"))
                            (setq hatchQueue (cons (list e row inBlkName) hatchQueue))
                          )
                        )
                        (setq failedEntityCount (1+ failedEntityCount))
                      )
                    )
                    (setq unmatchedCounts (_R2L:IncrementAssocCount rgbInt unmatchedCounts))
                  )
                )
              )
            )
          )

          ;; Check & relayer ATTRIB sub-entities attached to a top-level INSERT
          (defun _ProcessInsertAttribs (insEnt / insEd subEnt subEd subType)
            (setq insEd (entget insEnt))
            (if (and insEd (= (cdr (assoc 66 insEd)) 1))
              (progn
                (setq subEnt (entnext insEnt))
                (while (and subEnt
                            (setq subEd (entget subEnt))
                            (setq subType (cdr (assoc 0 subEd)))
                            (/= subType "SEQEND"))
                  (if (= subType "ATTRIB")
                    (_ProcessSingleEntity subEnt nil)
                  )
                  (setq subEnt (entnext subEnt))
                )
              )
            )
          )

          ;; Recursively check & relayer entities inside an editable block definition
          (defun _ProcessBlockDef (bName / key blkDef blkEnt subEnt subEd subType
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
                                  (_ProcessSingleEntity subEnt bName)
                                  ;; Note: any ATTRIBs on nested INSERTs are visited naturally by (entnext)
                                  (if (= subType "INSERT")
                                    (progn
                                      (setq subObj (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
                                      (if (and subObj (not (vl-catch-all-error-p subObj)))
                                        (progn
                                          (if (vlax-property-available-p subObj 'EffectiveName)
                                            (progn
                                              (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list subObj)))
                                              (if (and effName (not (vl-catch-all-error-p effName)))
                                                (_ProcessBlockDef effName)
                                              )
                                            )
                                          )
                                          (setq subName (vl-catch-all-apply 'vla-get-Name (list subObj)))
                                          (if (and subName (not (vl-catch-all-error-p subName)))
                                            (_ProcessBlockDef subName)
                                          )
                                        )
                                      )
                                    )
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

          (if (and ss (> (sslength ss) 0))
            (progn
              (princ (strcat "\n[R2L] Step 2/3: Checking & relayering "
                             (itoa (sslength ss)) " selected object(s) one by one..."))
              (setq i 0)
              (while (< i (sslength ss))
                (setq ent (ssname ss i)
                      ed  (if ent (entget ent) nil))
                (if ed
                  (progn
                    (_ProcessSingleEntity ent nil)
                    (if (and includeBlocks (= (cdr (assoc 0 ed)) "INSERT"))
                      (progn
                        (_ProcessInsertAttribs ent)
                        (setq blkName (cdr (assoc 2 ed)))
                        (_ProcessBlockDef blkName)
                        ;; Also check EffectiveName for dynamic blocks if different
                        (setq vlaIns (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                        (if (and vlaIns (not (vl-catch-all-error-p vlaIns))
                                 (vlax-property-available-p vlaIns 'EffectiveName))
                          (progn
                            (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list vlaIns)))
                            (if (and effName (not (vl-catch-all-error-p effName)))
                              (_ProcessBlockDef effName)
                            )
                          )
                        )
                      )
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

          ;; Commit Step 1 + Step 2 transaction cleanly BEFORE Step 3 touches any hatch
          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoStarted nil)

          ;; ----------------------------------------------------------------
          ;; STEP 3: CONVERT QUEUED HATCHES ONE BY ONE (ISOLATED ERROR GUARD)
          ;; ----------------------------------------------------------------
          (vl-catch-all-apply 'vla-StartUndoMark (list doc))
          (setq undoStarted T)

          (if (and convertHatches hatchQueue)
            (progn
              (setq hatchQueue (reverse hatchQueue))
              (princ (strcat "\n[R2L] Step 3/3: Converting " (itoa (length hatchQueue))
                             " matched hatch(es) one by one (scale "
                             annoName " = " (rtos annoRatio 2 2) "x)..."))
              (foreach hItem hatchQueue
                (setq hEnt      (nth 0 hItem)
                      hRow      (nth 1 hItem)
                      hBlk      (nth 2 hItem)
                      patLookup (_R2L:ResolvePatternType (nth 7 hRow) patCache)
                      patType   (nth 0 patLookup)
                      patCache  (nth 1 patLookup)
                      hRes      (vl-catch-all-apply
                                  '_R2L:ConvertHatchFromRow
                                  (list doc hEnt hRow annoRatio patType)))
                (if (or (vl-catch-all-error-p hRes) (not (listp hRes)))
                  (progn
                    (setq hatchesFailed (1+ hatchesFailed))
                    (setq warnKey (strcat (nth 0 hRow) " : hatch conversion error ("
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
                        (if (eq hOutcome 'KEPT_SOLID)
                          (setq hatchesKeptSolid (1+ hatchesKeptSolid))
                          (setq hatchesConverted (1+ hatchesConverted))
                        )
                        (if (eq hOutcome 'FALLBACK_SOLID)
                          (setq hatchesFallbackSolid (1+ hatchesFallbackSolid))
                        )
                        (if (and hBlk (not (member (strcase hBlk) modifiedBlockNames)))
                          (setq modifiedBlockNames (cons (strcase hBlk) modifiedBlockNames))
                        )
                      )
                      (setq hatchesFailed (1+ hatchesFailed))
                    )
                    (if hWarn
                      (progn
                        (setq warnKey (strcat (nth 0 hRow) " : " hWarn))
                        (if (not (member warnKey hatchWarnings))
                          (setq hatchWarnings (append hatchWarnings (list warnKey)))
                        )
                      )
                    )
                  )
                )
              )
            )
            (if convertHatches
              (princ "\n[R2L] Step 3/3: No matched HATCH entities to convert.")
            )
          )

          ;; ----------------------------------------------------------------
          ;; STEP 4: RESTORE LOCK STATES, REGEN & CLOSE UNDO
          ;; ----------------------------------------------------------------
          ;; - Restore previously locked layers that were NOT in the pasted list
          ;; - Apply Locked=T for any pasted layer whose spec requests locking
          (setq finalLockList nil)
          (foreach lName previouslyLocked
            (if (not (member (strcase lName) syncedLayerKeys))
              (setq finalLockList (cons lName finalLockList))
            )
          )
          (foreach rowSpec uniqueRows
            (if (nth 11 rowSpec)
              (setq finalLockList (cons (nth 0 rowSpec) finalLockList))
            )
          )
          (_R2L:SetLayersLocked doc finalLockList)
          (setq previouslyLocked nil)

          ;; Regenerate viewports if any block definitions were modified
          (if (> (length modifiedBlockNames) 0)
            (vl-catch-all-apply 'vla-Regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
          )

          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoStarted nil)
          (setvar "CMDECHO" oldCmd)
          (_R2L:CleanupAllTempFiles)

          ;; ----------------------------------------------------------------
          ;; SUMMARY REPORT
          ;; ----------------------------------------------------------------
          (princ "\n================================================================")
          (princ (strcat "\n[R2L] Step 1 — Layers synced upfront: "
                         (itoa newLayerCount) " created, "
                         (itoa overwroteLayerCount) " overwritten"
                         (if (> failedLayerCount 0)
                           (strcat ", " (itoa failedLayerCount) " FAILED")
                           "")
                         "."))
          (princ (strcat "\n[R2L] Step 2 — Entities relayered   : "
                         (itoa totalRelayered) " of " (itoa scannedCount) " scanned"
                         (if (> (length modifiedBlockNames) 0)
                           (strcat " (" (itoa (length modifiedBlockNames)) " block definition(s) updated)")
                           "")
                         (if (> failedEntityCount 0)
                           (strcat " [" (itoa failedEntityCount) " entity(ies) could not be modified]")
                           "")
                         "."))
          (if convertHatches
            (princ (strcat "\n[R2L] Step 3 — Hatches processed    : "
                           (itoa hatchesConverted) " converted"
                           (if (> hatchesKeptSolid 0)
                             (strcat ", " (itoa hatchesKeptSolid) " kept SOLID")
                             "")
                           " of " (itoa (length hatchQueue))
                           " (scale " annoName " = " (rtos annoRatio 2 2) "x"
                           (if (> hatchesFallbackSolid 0)
                             (strcat ", " (itoa hatchesFallbackSolid) " fell back to SOLID")
                             "")
                           (if (> hatchesFailed 0)
                             (strcat ", " (itoa hatchesFailed) " failed/skipped")
                             "")
                           ")."))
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
  (princ "\n[11_RGB-To-Layer.lsp] Standalone RGB-to-Layer tool loaded (RGB2LAYER / R2L).")
)
(princ)
