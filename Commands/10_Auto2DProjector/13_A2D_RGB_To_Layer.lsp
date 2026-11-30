;;; ============================================================================
;;; 13_A2D_RGB_To_Layer.lsp - RGB-to-Layer Sync, Editable Staging MText & A2B Hook
;;; ============================================================================
;;; Suite      : Auto2DProjector Modular Drafting Software (Level 6 Extension)
;;; Commands   :
;;;   RGB2LAYER (Alias: R2L)   - Standalone RGB-to-Layer Sync & Reassignment Tool
;;;   A2D-R2L   (Alias: A2R2L) - Add or Replace a Staged Assembly's Editable R2L MText
;;; Integration:
;;;   A2S (A2D-STAGE) - Prompts R2L input once (with Skip) and draws a 12-column
;;;                     tab-spaced editable MText on A2D-STAGE beside each staged
;;;                     3D assembly's staging preview.
;;;   A2B (A2D-BUILD) - Zero-prompt: reads each assembly's R2L MText, syncs all
;;;                     layers upfront, stamps original RGB & hatch-role XData on
;;;                     projected 2D view block entities (pure ActiveX, zero
;;;                     entmod on AcDbHatch), relayers & converts section hatches
;;;                     (scaled by CANNOSCALE), and supports instant in-place
;;;                     re-mapping / revert on cached views with zero SOLPROF.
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
(if (not (boundp '*R2L-ConvertHatches*))  (setq *R2L-ConvertHatches*  T))
(if (not (boundp '*R2L-ActiveTempFiles*)) (setq *R2L-ActiveTempFiles* nil))

;; Standard AutoCAD AcLineWeight enum values (in 0.01 mm)
(setq *R2L-ValidLineweights*
  '(0 5 9 13 15 18 20 25 30 35 40 50 53 60 70 80 90 100 106 120 140 158 200 211))

;; XData AppIDs for lossless in-place re-mapping of cached 2D view blocks
(setq *R2L-XD-ORIG-RGB*   "A2D_R2L_ORIG_RGB")
(setq *R2L-XD-HATCH-ROLE* "A2D_R2L_HATCH_ROLE")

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
;;; 2. RGB, LISP ROW & TAB-SPACED MTEXT PARSER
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
          ;; Escape sequence starting with backslash
          ((and (= ch "\\") (< i len))
           (setq nxt (substr rawTxt (1+ i) 1))
           (cond
             ;; Paragraph break -> newline
             ((= nxt "P")
              (setq out (strcat out "\n")
                    i   (+ i 2)))
             ;; Escaped literal backslash or braces
             ((member nxt '("\\" "{" "}"))
              (setq out (strcat out nxt)
                    i   (+ i 2)))
             ;; Non-breaking space
             ((= nxt "~")
              (setq out (strcat out " ")
                    i   (+ i 2)))
             ;; Simple toggle codes: \O \o \L \l \K \k \N
             ((member nxt '("O" "o" "L" "l" "K" "k" "N"))
              (setq i (+ i 2)))
             ;; Unicode tab escape \U+0009
             ((and (<= (+ i 6) len) (= (strcase (substr rawTxt i 7)) "\\U+0009"))
              (setq out (strcat out (chr 9))
                    i   (+ i 7)))
             ;; Semicolon-terminated formatting codes: \p...; \f...; \F...; \C...; \c...;
             ;; \H...; \W...; \Q...; \T...; \A...;
             ((member nxt '("p" "f" "F" "C" "c" "H" "W" "Q" "T" "A"))
              (setq semiPos (vl-string-search ";" rawTxt i))
              (if semiPos
                (setq i (+ semiPos 2))
                (setq i (+ i 2))
              )
             )
             ;; Stacked fraction \S...; -> keep inner text minus \S and ;
             ((= nxt "S")
              (setq semiPos (vl-string-search ";" rawTxt i))
              (if semiPos
                (setq out (strcat out (substr rawTxt (+ i 2) (- semiPos i 1)))
                      i   (+ semiPos 2))
                (setq i (+ i 2))
              )
             )
             ;; Unknown backslash sequence -> skip backslash and emit next char
             (T
              (setq out (strcat out nxt)
                    i   (+ i 2)))
           )
          )
          ;; Grouping braces (non-escaped) -> strip
          ((or (= ch "{") (= ch "}"))
           (setq i (1+ i)))
          ;; Plain character (including literal TAB chr 9, newlines, etc.)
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
;; Consecutive tabs between columns are safely collapsed so hand-aligned MText always parses!
;; Returns:
;;   ('HEADER)         if this line is a column header row (skip silently)
;;   ('ROW . rowSpec)  if valid layer row
;;   ('INVALID)        if line contains tabs and looks like a malformed layer row
;;   nil               if not a tab-separated row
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
;; semicolon comment, or returns nil for empty comments, separator-only lines,
;; table banner/header comment lines, or commented-out LISP rows.
(defun _R2L:ExtractCategoryHeading (ln / body bodyU stripped cleaned rawParts toks p tr)
  (if (and ln (= (type ln) 'STR))
    (progn
      (setq body  (vl-string-trim " \t" (vl-string-left-trim "; \t" ln))
            bodyU (strcase body))
      (cond
        ((= (strlen body) 0) nil)
        ;; Skip generated MText table title/hint banner lines
        ((or (wcmatch bodyU "AUTO2DPROJECTOR*")
             (wcmatch bodyU "TAB-SPACED EDITABLE TABLE*")
             (wcmatch bodyU "DOUBLE-CLICK TO EDIT*"))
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
;; rather than a benign outer LISP wrapper (e.g. (setq *layers* '()).
(defun _R2L:IsRowLikeLineP (rowCandidate parsed / afterParen headSym)
  (setq afterParen (if (> (strlen rowCandidate) 1)
                     (vl-string-left-trim " \t" (substr rowCandidate 2))
                     ""))
  (cond
    ;; Starts with ("... -> clearly intended as a layer row even if syntax is broken
    ((and (> (strlen afterParen) 0) (= (substr afterParen 1 1) "\""))
     T)
    ;; Parsed as a 3+ element list that isn't a standard LISP wrapper form
    ((and (not (vl-catch-all-error-p parsed))
          (listp parsed)
          (>= (length parsed) 3))
     (setq headSym (strcase (vl-princ-to-string (car parsed))))
     (not (member headSym '("SETQ" "DEFUN" "LIST" "QUOTE" "PROGN")))
    )
    (T nil)
  )
)

;; _R2L:ParseLayerTextEx - Fault-tolerant parser returning (list rows entries invalidCount).
;;   rows         : list of valid normalized layer specs
;;   entries      : ordered preview items: ('HEADING . titleStr) or ('ROW . rowSpec)
;;   invalidCount : count of malformed row-like lines skipped
;; Handles BOTH LISP row lines AND tab-spaced rows, semicolon category headings,
;; malformed comments/rows, markdown quotes/fences, or wrapped (setq ...) lists.
(defun _R2L:ParseLayerTextEx (rawText / lines trimmed heading rowCandidate parsed norm
                                        tabRes rows entries invalidCount cleaned buf form)
  (setq rows nil entries nil invalidCount 0)
  (if (and rawText (= (type rawText) 'STR) (> (strlen rawText) 0))
    (progn
      (setq lines (_R2L:SplitLines rawText))
      ;; Pass A: fault-tolerant line-by-line parsing preserving category headings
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
          ;; Tab-spaced editable row candidate
          ((vl-string-search (chr 9) trimmed)
           (setq tabRes (_R2L:ParseTabLine trimmed))
           (cond
             ((and tabRes (eq (car tabRes) 'ROW))
              (setq rows    (cons (cdr tabRes) rows)
                    entries (cons (cons 'ROW (cdr tabRes)) entries)))
             ((and tabRes (eq (car tabRes) 'INVALID))
              (setq invalidCount (1+ invalidCount)))
             (T nil) ;; 'HEADER or nil -> ignore silently
           )
          )
          ;; Any other non-row text -> ignore safely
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
  (list rows entries invalidCount)
)

;; _R2L:ParseLayerText - Compatibility wrapper returning just the list of normalized layer specs.
(defun _R2L:ParseLayerText (rawText)
  (nth 0 (_R2L:ParseLayerTextEx rawText))
)

;; _R2L:BuildTables - Builds deduplicated layer list + exact RGB lookup table from parsed entries.
;; Accepts entries of ('HEADING . titleStr) and ('ROW . rowSpec).
;; Returns (list uniqueRows lookupAlist dupRgbCount dupNameCount annotatedItems)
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
;; (gently lifts very dark colors like 0,0,0 so the RGB label remains clearly visible)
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

;; _R2L:ApplyMTextBackgroundMask - Adds a sleek dark slate HUD card backdrop behind the MText
(defun _R2L:ApplyMTextBackgroundMask (mtObj / en ed cleaned)
  (if (and mtObj (not (vl-catch-all-error-p mtObj)))
    (progn
      (vl-catch-all-apply 'vla-put-BackgroundFill (list mtObj :vlax-true))
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list mtObj)))
      (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
        (progn
          (setq cleaned (vl-remove-if '(lambda (p) (member (car p) '(90 63 421 431 45 441))) ed))
          ;; 90=1 (use explicit fill color), 63=250 (ACI fallback), 421=RGB(24,28,36), 45=1.45 (border padding)
          (setq cleaned (append cleaned (list '(90 . 1) '(63 . 250) '(421 . 1580068) '(45 . 1.45) '(441 . 0))))
          (vl-catch-all-apply 'entmod (list cleaned))
          (vl-catch-all-apply 'entupd (list en))
        )
      )
    )
  )
)

;; _R2L:FormatMTextTable - Formats ordered entries (('HEADING . str) | ('ROW . rowSpec))
;; into a rich multi-colored, Consolas monospace, 12-column tab-spaced AutoCAD MText table
;; with calibrated \pxt...; tab stops (exact Consolas adv/capHeight = 0.8615 -> 0.88 + gutter)
;; while keeping tabs cleanly outside formatting braces for effortless in-place TEXTEDIT editing.
(defun _R2L:FormatMTextTable (entries txtH rawNameOrNil /
                              tab hdrCols maxLens item row cols i cLen rowCount maxDescLen
                              charW curPos stops stopStr ruleChars heavyRule thinRule
                              fontReg fontBold colTitle colHint colRule colHdr colSubRule colCat
                              colLtCont colLtSpec colLwHi colLwMid colLwLo
                              colPlotY colPlotN colHatchOn colHatchOff colHatchSol
                              colNumOn colNumOff colTrOn colLockOn colDesc
                              titleStr lines prevKind hTxt
                              aciCode rgbCode ltU ltCode lwVal lwCode plotCode
                              hatchU hatchCode numCode trCode lockCode styledCols rowStr
                              _RowCells _StyleCell)
  (setq tab        (chr 9)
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
        colCat      (_R2L:RgbToMTextCode 95 235 195)   ;; Soft mint-teal category heading
        colLtCont   (_R2L:RgbToMTextCode 145 200 255)  ;; Soft sky blue (CONTINUOUS)
        colLtSpec   (_R2L:RgbToMTextCode 255 190 90)   ;; Warm amber (HIDDEN / CENTER / etc.)
        colLwHi     (_R2L:RgbToMTextCode 255 150 120)  ;; Warm coral (heavy >= 30)
        colLwMid    (_R2L:RgbToMTextCode 210 220 235)  ;; Crisp silver (medium 18..29)
        colLwLo     (_R2L:RgbToMTextCode 150 165 185)  ;; Muted mist (thin < 18)
        colPlotY    (_R2L:RgbToMTextCode 90 230 140)   ;; Emerald green (Plot = T)
        colPlotN    (_R2L:RgbToMTextCode 255 105 110)  ;; Soft crimson (Plot = nil)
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

  ;; Exact Consolas advance width in AutoCAD: adv/capHeight = 1126/1307 = 0.8615 -> use 0.88 + 3.5 char gutter
  (setq charW     (* (max 1.0 (float txtH)) 0.88)
        curPos    0.0
        stops     nil
        ruleChars 0)
  (foreach cLen maxLens
    (setq curPos    (+ curPos (* (+ cLen 3.5) charW))
          ruleChars (+ ruleChars (+ cLen 4))
          stops     (cons (rtos curPos 2 1) stops))
  )
  (setq ruleChars (min 155 (+ ruleChars (min 42 maxDescLen)))
        stopStr   (strcat "\\pxt" (_R2L:JoinStrings "," (reverse stops)) ";")
        heavyRule (strcat "; " (_R2L:RepeatChar "=" ruleChars))
        thinRule  (strcat "; " (_R2L:RepeatChar "-" ruleChars))
        titleStr  (strcat "; AUTO2DPROJECTOR  |  RGB-TO-LAYER TABLE"
                          (if (and rawNameOrNil (= (type rawNameOrNil) 'STR) (> (strlen rawNameOrNil) 0))
                            (strcat "  [ " rawNameOrNil " ]")
                            "")
                          "  (" (itoa rowCount) " Layers)"))

  ;; Top Title Banner + Hint + Header Row (all tabs placed strictly outside {...} groups!)
  ;; Putting stopStr + fontReg at the start ensures every line (and any newly typed user line)
  ;; inherits Consolas monospace and the exact calibrated tab ruler.
  (setq lines
    (list
      (strcat stopStr fontReg "{" fontBold "\\H1.25x;" colTitle (_R2L:EscapeMTextLiteral titleStr) "}")
      (strcat "{" fontReg  "\\H0.85x;" colHint  "; Tab-spaced editable table  |  Double-click to edit any column  ->  Run A2B to sync}")
      (strcat "{" fontReg  colRule heavyRule "}")
      (_R2L:JoinStrings tab (mapcar '(lambda (h) (_StyleCell T colHdr h)) hdrCols))
      (strcat "{" fontReg  colSubRule thinRule "}")
    )
  )
  (setq lines    (reverse lines)
        prevKind 'HEADER)

  ;; Emit category headings & multi-colored 12-column tab-separated data rows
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
                  (_StyleCell T   aciCode   (nth 0 cols))  ;; Layer Name in its own ACI color (bold)
                  (_StyleCell nil aciCode   (nth 1 cols))  ;; ACI index in its own ACI color
                  (_StyleCell T   rgbCode   (nth 2 cols))  ;; RGB value in its exact TrueColor RGB (bold)
                  (_StyleCell nil ltCode    (nth 3 cols))  ;; Linetype (sky blue vs amber)
                  (_StyleCell nil lwCode    (nth 4 cols))  ;; Lineweight (thin/med/heavy tier color)
                  (_StyleCell T   plotCode  (nth 5 cols))  ;; Plot (emerald T / crimson nil)
                  (_StyleCell (not (= hatchCode colHatchOff)) hatchCode (nth 6 cols)) ;; Hatch pattern
                  (_StyleCell nil numCode   (nth 7 cols))  ;; HScale
                  (_StyleCell nil numCode   (nth 8 cols))  ;; HRot
                  (_StyleCell (> (nth 10 row) 0) trCode (nth 9 cols))   ;; Transp
                  (_StyleCell (not (null (nth 11 row))) lockCode (nth 10 cols)) ;; Lock
                  (_StyleCell nil colDesc   (nth 11 cols)) ;; Description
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
;;; 2b. ANNOTATIVE SCALE & .PAT PRE-VALIDATION HELPERS (SELF-CONTAINED)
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
;;; 2c. PURE-ACTIVEX XDATA HELPERS (ORIGINAL RGB & HATCH ROLE - ZERO ENTMOD)
;;; --------------------------------------------------------------------------

;; _R2L:EnsureXDataApps - Registers custom XData AppIDs safely
(defun _R2L:EnsureXDataApps ()
  (if (null (tblsearch "APPID" *R2L-XD-ORIG-RGB*))
    (vl-catch-all-apply 'regapp (list *R2L-XD-ORIG-RGB*))
  )
  (if (null (tblsearch "APPID" *R2L-XD-HATCH-ROLE*))
    (vl-catch-all-apply 'regapp (list *R2L-XD-HATCH-ROLE*))
  )
)

;; _R2L:GetOrigRgbXData - Pure read-only entget for stored original 24-bit RGB integer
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

;; _R2L:SetOrigRgbXData - Pure ActiveX vla-SetXData (100% safe on AcDbHatch, zero entmod)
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

;; _R2L:GetHatchRoleXData - Pure read-only entget for stored hatch role ("ELEV_SOLID" | "SECTION_HATCH")
(defun _R2L:GetHatchRoleXData (ent / ed xd appData pair)
  (if (and ent (= (type ent) 'ENAME)
           (setq ed (entget ent (list *R2L-XD-HATCH-ROLE*)))
           (setq xd (assoc -3 ed))
           (setq appData (assoc *R2L-XD-HATCH-ROLE* (cdr xd)))
           (setq pair (assoc 1000 (cdr appData)))
           (= (type (cdr pair)) 'STR))
    (strcase (cdr pair))
    nil
  )
)

;; _R2L:SetHatchRoleXData - Pure ActiveX vla-SetXData for hatch role (zero entmod on AcDbHatch)
(defun _R2L:SetHatchRoleXData (ent roleStr / obj saType saVal)
  (if (and ent (= (type ent) 'ENAME) (= (type roleStr) 'STR))
    (progn
      (_R2L:EnsureXDataApps)
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (setq saType (vlax-make-safearray vlax-vbInteger '(0 . 1))
                saVal  (vlax-make-safearray vlax-vbVariant '(0 . 1)))
          (vlax-safearray-fill saType '(1001 1000))
          (vlax-safearray-fill saVal
            (list (vlax-make-variant *R2L-XD-HATCH-ROLE* vlax-vbString)
                  (vlax-make-variant (strcase roleStr) vlax-vbString)))
          (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-SetXData (list obj saType saVal))))
        )
        nil
      )
    )
    nil
  )
)

;;; --------------------------------------------------------------------------
;;; 3. DCL PREVIEW & PASTE DIALOG (SELF-CONTAINED TEMP DCL)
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
                   "Places an editable 12-column tab-spaced MText on A2D-STAGE; A2B reads and applies it automatically."
                   "Step 1: Sync ALL layers | Step 2: Relayer ALL elements | Step 3: Convert matched HATCHes one by one."))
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
            "    width = 104;"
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

;; _R2L:ShowDialogEx - Displays the interactive preview/paste DCL dialog.
;;   mode             : 'STANDALONE or 'STAGE
;;   initialTextOrNil : optional existing plain text (e.g., from existing MText)
;;   preferInitialP   : if T, prefer initialTextOrNil over Clipboard on open (used by A2R2L)
;; Returns:
;;   On Run/Apply : (list uniqueRows lookup includeBlocks convertHatches rawText entries)
;;   On Skip      : 'SKIP (only in 'STAGE mode)
;;   On Cancel    : nil
(defun _R2L:ShowDialogEx (mode initialTextOrNil preferInitialP /
                          isStage dclPath dclId rawText sourceTag rows entries built
                          uniqueRows lookup dupRgb dupName annotated
                          includeBlocks convertHatches annoName annoRatio
                          loopDone dlgRc result edited clipTxt _RefreshUi)
  (setq isStage        (eq mode 'STAGE)
        includeBlocks  (if isStage T *R2L-IncludeBlocks*)
        convertHatches *R2L-ConvertHatches*
        annoName       (_R2L:GetAnnoScaleName)
        annoRatio      (_R2L:GetAnnoScaleRatio)
        loopDone       nil
        result         nil
        dclId          -1
        entries        nil)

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

  ;; Helper: repopulate list_box, status banner, and Run/Apply button state
  (defun _RefreshUi (srcLabel / parsedEx invalidCount layerCount rgbCount
                                warnStr prevKind item)
    (setq parsedEx     (_R2L:ParseLayerTextEx rawText)
          rows         (nth 0 parsedEx)
          entries      (nth 1 parsedEx)
          invalidCount (nth 2 parsedEx)
          built        (_R2L:BuildTables entries)
          uniqueRows   (nth 0 built)
          lookup       (nth 1 built)
          dupRgb       (nth 2 built)
          dupName      (nth 3 built)
          annotated    (nth 4 built)
          layerCount   (length uniqueRows)
          rgbCount     (length lookup)
          warnStr      "")
    (if (> invalidCount 0)
      (setq warnStr (strcat warnStr " [" (itoa invalidCount) " invalid line(s) skipped]"))
    )
    (if (> dupName 0)
      (setq warnStr (strcat warnStr " [" (itoa dupName) " dup name skipped]"))
    )
    (if (> dupRgb 0)
      (setq warnStr (strcat warnStr " [" (itoa dupRgb) " dup RGB: first wins]"))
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
              (add_list (_R2L:FormatPreviewRow (cadr item) (caddr item)))
              (setq prevKind 'ROW)
            )
          )
        )
        (if (= layerCount 0)
          (progn
            (add_list "")
            (add_list "(No valid layer rows parsed. Copy your layer rows and click 'Paste from Clipboard' or 'Edit in Notepad...'.)")
          )
        )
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
          (strcat "Source: " srcLabel " | No valid layer rows found." warnStr
                  " Paste rows or use Edit in Notepad."))
        (mode_tile "accept" 1)
      )
    )
  )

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
            (set_tile "chk_blocks"  (if includeBlocks  "1" "0"))
            (if isStage (mode_tile "chk_blocks" 1))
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
               (if (not isStage) (setq *R2L-IncludeBlocks* includeBlocks))
               (setq *R2L-ConvertHatches* convertHatches)
               (if (> (length uniqueRows) 0)
                 (setq *R2L-LastRawText* rawText
                       result            (list uniqueRows lookup includeBlocks convertHatches rawText entries))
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
              ;; 3 = Skip (STAGE mode only)
              ((= dlgRc 3)
               (setq result 'SKIP loopDone T)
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

;; _R2L:ShowDialog - Backward-compatible wrapper for standalone RGB2LAYER / R2L
(defun _R2L:ShowDialog ()
  (_R2L:ShowDialogEx 'STANDALONE nil nil)
)

;;; --------------------------------------------------------------------------
;;; 4. STEP 1 — UPFRONT LAYER CREATION & OVERWRITE ENGINE
;;; --------------------------------------------------------------------------

;; _R2L:LoadLinetype - Loads linetype from acadiso.lin / acad.lin if missing.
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
;;; 6. STEP 2 & STEP 3 — ENTITY RELAYERING, REVERT & CRASH-PROOF HATCH ENGINE
;;; --------------------------------------------------------------------------

;; _R2L:GetEntityRgbInt - Returns 24-bit TrueColor integer if entity has explicit DXF 420, else nil
(defun _R2L:GetEntityRgbInt (ent / ed c420)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)) (setq c420 (assoc 420 ed)))
    (logand (cdr c420) 16777215)
    nil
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

;; _R2L:SetEntityTransparencyByBlock - Pure ActiveX transparency = ByBlock (ZERO entmod on HATCH)
(defun _R2L:SetEntityTransparencyByBlock (obj)
  (_R2L:SetEntityTransparencyValue obj "ByBlock")
)

;; _R2L:SetBlockInheritProps - Pure ActiveX setter for Linetype, Lineweight & Transparency -> ByBlock
(defun _R2L:SetBlockInheritProps (obj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (if (vlax-property-available-p obj 'Linetype)
        (vl-catch-all-apply 'vla-put-Linetype (list obj "ByBlock"))
      )
      (if (vlax-property-available-p obj 'Lineweight)
        (vl-catch-all-apply 'vla-put-Lineweight (list obj -2))
      )
      (_R2L:SetEntityTransparencyByBlock obj)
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

;; _R2L:SetEntityColorRgb - Pure ActiveX Color = 24-bit RGB TrueColor (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorRgb (obj rgbInt / comps tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT) (numberp rgbInt))
    (progn
      (setq comps (_R2L:RgbIntToComponents rgbInt)
            tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (progn
          (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 194)) ;; acColorMethodByRGB = 194
          (vl-catch-all-apply 'vla-SetRGB (list tcObj (nth 0 comps) (nth 1 comps) (nth 2 comps)))
          (vl-catch-all-apply 'vla-put-TrueColor (list obj tcObj))
        )
      )
    )
  )
)

;; _R2L:AssignLayerAndColorByLayer - Assigns targetLay, sets Color to ByLayer,
;; and sets Linetype, Lineweight, and Transparency to ByBlock (for block inheritance).
;; Never calls entmod on HATCH entities (prevents AcDbHatch DXF corruption/crashes).
(defun _R2L:AssignLayerAndColorByLayer (doc ent targetLay / ed isHatch curLay obj tcObj cleaned modRes)
  (if (and ent (= (type ent) 'ENAME) targetLay (tblsearch "LAYER" targetLay) (setq ed (entget ent)))
    (progn
      (setq isHatch (= (cdr (assoc 0 ed)) "HATCH")
            curLay  (cdr (assoc 8 ed)))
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

;; _R2L:RevertEntityToOrigRgb - Restores an entity whose RGB row was removed from the MText
;; back to Layer "0" + its original 24-bit RGB TrueColor + ByLayer props.
;; Pure ActiveX ONLY (zero entmod on AcDbHatch).
(defun _R2L:RevertEntityToOrigRgb (doc ent origRgbInt hatchRole targetScale /
                                       ed isHatch curLay obj defPat defSc patSc numLoops)
  (if (and ent (= (type ent) 'ENAME) (numberp origRgbInt) (setq ed (entget ent)))
    (progn
      (setq isHatch (= (cdr (assoc 0 ed)) "HATCH")
            curLay  (cdr (assoc 8 ed)))
      (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
      (_R2L:EnsureLayerUnlocked doc "0")

      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj "0"))
          (if (vlax-property-available-p obj 'Linetype)
            (vl-catch-all-apply 'vla-put-Linetype (list obj "ByLayer"))
          )
          (if (vlax-property-available-p obj 'Lineweight)
            (vl-catch-all-apply 'vla-put-Lineweight (list obj -1))
          )
          (_R2L:SetEntityTransparencyValue obj "ByLayer")
          (_R2L:SetEntityColorRgb obj origRgbInt)

          ;; Restore default section hatch pattern if this was a section hatch
          (if (and isHatch (= hatchRole "SECTION_HATCH"))
            (progn
              (setq numLoops (vl-catch-all-apply 'vla-get-NumberOfLoops (list obj)))
              (if (and (not (vl-catch-all-error-p numLoops)) (numberp numLoops) (> numLoops 0))
                (progn
                  (setq defPat (if (fboundp 'a2d:cfg) (a2d:cfg 'hatch-pattern) "ANSI31")
                        defSc  (if (fboundp 'a2d:cfg) (a2d:cfg 'hatch-scale-mm) 1.8)
                        patSc  (/ (if (numberp defSc) (float defSc) 1.8)
                                  (max 1e-6 (if (and (numberp targetScale) (> targetScale 0.0))
                                              (float targetScale) 0.1))))
                  (if (or (null defPat) (= defPat "")) (setq defPat "ANSI31"))
                  (if (not (vl-catch-all-error-p
                             (vl-catch-all-apply 'vla-SetPattern (list obj 1 defPat))))
                    (progn
                      (vl-catch-all-apply 'vla-put-PatternScale (list obj patSc))
                      (vl-catch-all-apply 'vla-put-PatternAngle (list obj 0.0))
                      (vl-catch-all-apply 'vla-Evaluate (list obj))
                    )
                  )
                  ;; Re-apply original RGB & ByLayer after Evaluate
                  (_R2L:SetEntityColorRgb obj origRgbInt)
                  (_R2L:SetEntityTransparencyValue obj "ByLayer")
                )
              )
            )
          )
          (vl-catch-all-apply 'vla-Update (list obj))
          T
        )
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

;; _R2L:ConvertHatchFromRow - Crash-proof hatch pattern & style converter (Step 3).
;;   hatchRoleOrNil:
;;     "ELEV_SOLID"    -> Always kept SOLID (ByLayer, ByBlock props from Step 2)
;;     "SECTION_HATCH" -> Always converted from rowSpec (even if previously converted to SOLID!)
;;     nil             -> Standalone R2L behavior (existing non-gradient SOLID kept untouched)
;; Returns (list okFlag outcomeTag warnMsg)
(defun _R2L:ConvertHatchFromRow (doc ent rowSpec annoRatio patType hatchRoleOrNil /
                                     targetLay rawPat baseScale rotDeg curLay ed hObj
                                     oName numLoops curPat isGrad keepSolidP setRes evalRes
                                     effScale angRad outcome warnMsg ok)
  (setq targetLay (nth 0 rowSpec)
        rawPat    (strcase (vl-string-trim " \t" (if (nth 7 rowSpec) (nth 7 rowSpec) "")))
        baseScale (if (and (numberp (nth 8 rowSpec)) (> (nth 8 rowSpec) 0.0)) (float (nth 8 rowSpec)) 1.0)
        rotDeg    (if (numberp (nth 9 rowSpec)) (float (nth 9 rowSpec)) 0.0)
        outcome   'CONVERTED
        warnMsg   nil
        ok        nil)

  (if (and ent (= (type ent) 'ENAME) targetLay (tblsearch "LAYER" targetLay) (setq ed (entget ent)))
    (progn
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

          (setq keepSolidP
            (cond
              ((= hatchRoleOrNil "ELEV_SOLID")    T)
              ((= hatchRoleOrNil "SECTION_HATCH") nil)
              (T (and (not isGrad) (= curPat "SOLID")))
            )
          )

          (if keepSolidP
            (setq ok      T
                  outcome 'KEPT_SOLID)
            (progn
              (vl-catch-all-apply 'vla-put-Layer (list hObj targetLay))

              ;; Check loop integrity BEFORE touching pattern/evaluate (0-loop hatches can crash AutoCAD)
              (setq numLoops (vl-catch-all-apply 'vla-get-NumberOfLoops (list hObj)))
              (if (or (vl-catch-all-error-p numLoops) (not (numberp numLoops)) (<= numLoops 0))
                (progn
                  (_R2L:SetEntityColorAci hObj 8)
                  (_R2L:SetBlockInheritProps hObj)
                  (_R2L:SetEntityTransparencyValue hObj "50")
                  (setq ok      T
                        outcome 'SKIPPED_DEGENERATE
                        warnMsg "degenerate hatch (0 loops) — styled only, pattern skipped")
                )
                (progn
                  (if isGrad
                    (vl-catch-all-apply 'vla-put-HatchObjectType (list hObj 0))
                  )
                  (_R2L:ClearHatchBackgroundColor hObj)

                  ;; Apply Pattern, Scale (x CANNOSCALE), Rotation & Evaluate
                  (cond
                    ((or (= rawPat "") (= rawPat "NONE"))
                     (setq outcome 'NONE_TO_SOLID)
                     (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                     (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                    )
                    ((= rawPat "SOLID")
                     (setq outcome 'CONVERTED)
                     (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                     (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                    )
                    ((null patType)
                     (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                     (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                     (setq outcome 'FALLBACK_SOLID
                           warnMsg (strcat "pattern '" rawPat "' not found -> SOLID"))
                    )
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
                             (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "SOLID"))
                             (vl-catch-all-apply 'vla-Evaluate   (list hObj))
                             (setq outcome 'FALLBACK_SOLID
                                   warnMsg (strcat "pattern '" rawPat "' failed evaluate -> SOLID"))
                           )
                         )
                       )
                       (progn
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
;;; 7. AUTO2DPROJECTOR STAGING MTEXT & A2B INTEGRATION API
;;; --------------------------------------------------------------------------

;; a2d:r2l-stage-layer-name - Resolves A2D-STAGE layer safely
(defun a2d:r2l-stage-layer-name ()
  (if (fboundp 'a2d:layer-name)
    (a2d:layer-name "STAGE")
    "A2D-STAGE"
  )
)

;; a2d:r2l-read-mtext-raw - Reads full MText text string safely (vla-get-TextString + DXF 3/1 fallback)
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

;; a2d:r2l-collect-mtexts - Finds all live R2L MText entities on A2D-STAGE (optionally for one owner)
;; Each item: (list (cons 'obj vlaObj) (cons 'handle h) (cons 'meta meta))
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

;; a2d:r2l-find-owner-mtext - Returns first live R2L MText record for ownerHandle, or nil
(defun a2d:r2l-find-owner-mtext (ownerHandle)
  (car (a2d:r2l-collect-mtexts ownerHandle))
)

;; a2d:r2l-clear-owner-mtexts - Deletes R2L MText(s) for ownerHandle (or all if nil). Returns count.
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

;; a2d:r2l-read-mtext-plain - Reads an R2L MText and returns clean stripped plain text
(defun a2d:r2l-read-mtext-plain (mtObj)
  (_R2L:StripMTextFormatting (a2d:r2l-read-mtext-raw mtObj))
)

;; a2d:r2l-read-mtext - Reads and parses an R2L MText entity + its metadata toggle.
;; Returns (list uniqueRows lookup convertHatches plainText invalidCount dupRgb dupName entries)
(defun a2d:r2l-read-mtext (mtObj / meta convFlag plain parsedEx entries invalidCount built)
  (setq meta     (if (fboundp 'stage:read-meta) (stage:read-meta mtObj) nil)
        convFlag (if (and meta (= (strcase (vl-princ-to-string (cdr (assoc 'view-key meta)))) "0"))
                   nil
                   T)
        plain    (a2d:r2l-read-mtext-plain mtObj)
        parsedEx (_R2L:ParseLayerTextEx plain)
        entries  (nth 1 parsedEx)
        invalidCount (nth 2 parsedEx)
        built    (_R2L:BuildTables entries))
  (list (nth 0 built)  ;; uniqueRows
        (nth 1 built)  ;; lookup
        convFlag       ;; convertHatches
        plain          ;; plainText
        invalidCount   ;; invalidCount
        (nth 2 built)  ;; dupRgb
        (nth 3 built)  ;; dupName
        entries)       ;; ordered entries
)

;; a2d:r2l-spawn-mtext - Creates (or replaces at insPtOverrideOrNil) an editable 12-column
;; tab-spaced MText on layer A2D-STAGE to the right of the 3D staging preview.
(defun a2d:r2l-spawn-mtext (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                            entries convertHatches insPtOverrideOrNil txtHOverrideOrNil /
                            spanX spanY spanZ maxSpan arrowLen gapOff insPt txtH
                            bodyStr mtObj meta stageLay)
  (setq spanX    (max 10.0 (- (car maxP)   (car minP)))
        spanY    (max 10.0 (- (cadr maxP)  (cadr minP)))
        spanZ    (max 10.0 (- (caddr maxP) (caddr minP)))
        maxSpan  (max spanX spanY spanZ)
        arrowLen (max 35.0 (* 0.22 maxSpan))
        gapOff   (max 20.0 (* 0.14 maxSpan))
        txtH     (if (and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0))
                   (float txtHOverrideOrNil)
                   (max 10.0 (* 0.030 maxSpan)))
        insPt    (if insPtOverrideOrNil
                   insPtOverrideOrNil
                   (list (+ (car maxP) gapOff arrowLen (* 0.25 maxSpan))
                         (cadr maxP)
                         (caddr minP)))
        stageLay (a2d:r2l-stage-layer-name)
        bodyStr  (_R2L:FormatMTextTable entries txtH rawName))

  ;; Remove any existing R2L MText for this owner before placing fresh one
  (a2d:r2l-clear-owner-mtexts ownerHandle)

  ;; Width = 0.0 -> no word wrapping so every tab-spaced row stays on one crisp line
  (setq mtObj (vla-AddMText mspace
                (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))
                0.0
                bodyStr))
  (vl-catch-all-apply 'vla-put-Layer             (list mtObj stageLay))
  (vl-catch-all-apply 'vla-put-AttachmentPoint   (list mtObj 1)) ;; acAttachmentPointTopLeft
  (vl-catch-all-apply 'vla-put-InsertionPoint    (list mtObj (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))))
  (vl-catch-all-apply 'vla-put-Height            (list mtObj txtH))
  (vl-catch-all-apply 'vla-put-Width             (list mtObj 0.0))
  (vl-catch-all-apply 'vla-put-LineSpacingStyle  (list mtObj 1))    ;; acLineSpacingStyleAtLeast
  (vl-catch-all-apply 'vla-put-LineSpacingFactor (list mtObj 1.35)) ;; airy breathing room between rows
  ;; Default base text color (for any newly typed unformatted text the user adds later)
  (_R2L:SetEntityColorRgb mtObj (+ (* 220 65536) (* 232 256) 248))
  ;; Sleek dark charcoal-slate card backdrop with generous border padding
  (_R2L:ApplyMTextBackgroundMask mtObj)

  (if (fboundp 'stage:set-meta)
    (progn
      (setq meta (list
                   (cons 'owner         ownerHandle)
                   (cons 'kind          "R2L")
                   (cons 'code          "R2L")
                   (cons 'view-key      (if convertHatches "1" "0"))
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

;; a2d:r2l-detect-block-hatch-role - Determines whether a hatch inside a named A2D view block
;; belongs to A2D-ELEVATION (keep SOLID) or A2D-SECTION (convert/revert pattern).
(defun a2d:r2l-detect-block-hatch-role (ent blkLayU / stored hObj curPat isGrad res)
  (if (setq stored (_R2L:GetHatchRoleXData ent))
    stored
    (progn
      (setq stored
        (cond
          ((and blkLayU (wcmatch blkLayU "*ELEVATION*")) "ELEV_SOLID")
          ((and blkLayU (wcmatch blkLayU "*SECTION*"))   "SECTION_HATCH")
          (T
           (setq hObj   (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
                 curPat ""
                 isGrad nil)
           (if (and hObj (not (vl-catch-all-error-p hObj)))
             (progn
               (setq res (vl-catch-all-apply 'vla-get-PatternName (list hObj)))
               (if (and (not (vl-catch-all-error-p res)) (= (type res) 'STR))
                 (setq curPat (strcase res))
               )
               (if (vlax-property-available-p hObj 'HatchObjectType)
                 (progn
                   (setq res (vl-catch-all-apply 'vla-get-HatchObjectType (list hObj)))
                   (if (and (not (vl-catch-all-error-p res)) (= res 1))
                     (setq isGrad T)
                   )
                 )
               )
             )
           )
           (if (and (not isGrad) (= curPat "SOLID"))
             "ELEV_SOLID"
             "SECTION_HATCH"
           )
          )
        )
      )
      (_R2L:SetHatchRoleXData ent stored)
      stored
    )
  )
)

;; a2d:r2l-apply-to-assembly - Runs RGB-to-Layer on all 2D projected geometry blocks owned by
;; one staged assembly, reading its editable R2L MText directly (zero prompts).
;; Supports fast in-place re-mapping & revert on cached views via A2D_R2L_ORIG_RGB XData.
;; Returns T if applied, nil if assembly has no R2L MText or no valid rows.
(defun a2d:r2l-apply-to-assembly (doc ownerHandle viewCodes targetScale /
                                  mtRec mtObj parsed uniqueRows lookup convertHatches
                                  invalidCount dupRgb dupName blocks annoRatio annoName
                                  previouslyLocked syncedLayerKeys
                                  newLayerCount overwroteLayerCount failedLayerCount layerWarnings
                                  rowSpec layName syncRes statusTag warnMsg
                                  scannedCount totalRelayered totalReverted failedEntityCount
                                  hatchQueue patCache hatchesConverted hatchesKeptSolid
                                  hatchesFallbackSolid hatchesFailed hatchWarnings
                                  unmatchedCounts processedBlocks modifiedBlockNames
                                  vc viewEnts vObj vEnt vEd blkLayU blkName effName
                                  hItem hEnt hRow hBlk hRole patLookup patType hRes hOk hOutcome hWarn warnKey
                                  finalLockList lName
                                  _ProcessViewSubEntity _ProcessViewBlockDef)
  (setq mtRec (a2d:r2l-find-owner-mtext ownerHandle))
  (if (null mtRec)
    nil
    (progn
      (setq mtObj          (cdr (assoc 'obj mtRec))
            parsed         (a2d:r2l-read-mtext mtObj)
            uniqueRows     (nth 0 parsed)
            lookup         (nth 1 parsed)
            convertHatches (nth 2 parsed)
            invalidCount   (nth 4 parsed)
            dupRgb         (nth 5 parsed)
            dupName        (nth 6 parsed))
      (if (null uniqueRows)
        (progn
          (princ (strcat "\n[A2D-R2L WARN] Editable R2L MText has no valid layer rows"
                         (if (> invalidCount 0) (strcat " (" (itoa invalidCount) " invalid line(s))") "")
                         ". Skipping RGB-to-Layer."))
          nil
        )
        (progn
          (setq blocks    (vla-get-Blocks doc)
                annoRatio (_R2L:GetAnnoScaleRatio)
                annoName  (_R2L:GetAnnoScaleName))
          (_R2L:EnsureXDataApps)

          ;; Unlock all locked layers during Step 1-3 (restored cleanly in Step 4)
          (setq previouslyLocked (_R2L:UnlockAllLayers doc))

          ;; --------------------------------------------------------------
          ;; STEP 1: SYNC ALL LAYERS UPFRONT FROM MTEXT
          ;; --------------------------------------------------------------
          (setq syncedLayerKeys     nil
                newLayerCount       0
                overwroteLayerCount 0
                failedLayerCount    0
                layerWarnings       nil)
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
          )

          ;; --------------------------------------------------------------
          ;; STEP 2: SCAN & RELAYER / REVERT 2D VIEW BLOCK ENTITIES
          ;; --------------------------------------------------------------
          (setq scannedCount         0
                totalRelayered       0
                totalReverted        0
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

          (defun _ProcessViewSubEntity (e inBlkName blkLayU /
                                        eEd eType curLay liveRgb xdRgb origRgb
                                        hit row targetLay hRole ok)
            (if (and e (= (type e) 'ENAME) (setq eEd (entget e)))
              (progn
                (setq scannedCount (1+ scannedCount)
                      eType        (cdr (assoc 0 eEd))
                      curLay       (strcase (cdr (assoc 8 eEd)))
                      xdRgb        (_R2L:GetOrigRgbXData e)
                      liveRgb      (_R2L:GetEntityRgbInt e)
                      origRgb      (if xdRgb xdRgb liveRgb))
                (if origRgb
                  (progn
                    ;; Stamp original RGB once via pure ActiveX XData so future cached runs can re-map/revert
                    (if (null xdRgb)
                      (_R2L:SetOrigRgbXData e origRgb)
                    )
                    ;; Detect & stamp hatch role before any conversion alters the pattern
                    (setq hRole (if (= eType "HATCH")
                                  (a2d:r2l-detect-block-hatch-role e blkLayU)
                                  nil))
                    (if (setq hit (assoc origRgb lookup))
                      ;; MATCHED RGB -> Assign target layer + ByLayer color + ByBlock props
                      (progn
                        (setq row       (cdr hit)
                              targetLay (nth 0 row)
                              ok        (vl-catch-all-apply
                                          '_R2L:AssignLayerAndColorByLayer
                                          (list doc e targetLay)))
                        (if (and ok (not (vl-catch-all-error-p ok)))
                          (progn
                            (setq totalRelayered (1+ totalRelayered))
                            (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                              (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                            )
                            (if (and convertHatches (= eType "HATCH"))
                              (setq hatchQueue (cons (list e row inBlkName hRole) hatchQueue))
                            )
                          )
                          (setq failedEntityCount (1+ failedEntityCount))
                        )
                      )
                      ;; UNMATCHED RGB -> If previously relayered (not on Layer 0 with origRgb), revert cleanly!
                      (progn
                        (if (and xdRgb (or (/= curLay "0") (/= liveRgb origRgb)))
                          (progn
                            (setq ok (vl-catch-all-apply
                                       '_R2L:RevertEntityToOrigRgb
                                       (list doc e origRgb hRole targetScale)))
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

          (defun _ProcessViewBlockDef (bName blkLayU / key blkDef blkEnt subEnt subEd subType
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
                                      (setq subObj (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
                                      (if (and subObj (not (vl-catch-all-error-p subObj)))
                                        (progn
                                          (if (vlax-property-available-p subObj 'EffectiveName)
                                            (progn
                                              (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list subObj)))
                                              (if (and effName (not (vl-catch-all-error-p effName)))
                                                (_ProcessViewBlockDef effName blkLayU)
                                              )
                                            )
                                          )
                                          (setq subName (vl-catch-all-apply 'vla-get-Name (list subObj)))
                                          (if (and subName (not (vl-catch-all-error-p subName)))
                                            (_ProcessViewBlockDef subName blkLayU)
                                          )
                                        )
                                      )
                                    )
                                    (_ProcessViewSubEntity subEnt bName blkLayU)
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

          ;; Collect ONLY 2D projected geometry entities across all live views/sections/details
          ;; Outer INSERT containers stay on A2D-VISIBLE / A2D-HIDDEN / A2D-ELEVATION / A2D-SECTION
          ;; so view-tag collection & ByBlock inheritance remain intact on every future A2B run!
          (foreach vc viewCodes
            (setq viewEnts (ms2d:collect-entities-by-view-tag ownerHandle vc T))
            (foreach vObj viewEnts
              (if (util:live-vla-p vObj)
                (progn
                  (setq vEnt    (vlax-vla-object->ename vObj)
                        vEd     (if vEnt (entget vEnt) nil)
                        blkLayU (strcase (vla-get-Layer vObj)))
                  (if vEd
                    (if (= (cdr (assoc 0 vEd)) "INSERT")
                      (progn
                        (setq blkName (cdr (assoc 2 vEd)))
                        (_ProcessViewBlockDef blkName blkLayU)
                        (if (vlax-property-available-p vObj 'EffectiveName)
                          (progn
                            (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                            (if (and effName (not (vl-catch-all-error-p effName)))
                              (_ProcessViewBlockDef effName blkLayU)
                            )
                          )
                        )
                      )
                      ;; Fallback non-block projected curve/hatch (only if ever present)
                      (_ProcessViewSubEntity vEnt nil blkLayU)
                    )
                  )
                )
              )
            )
          )

          ;; --------------------------------------------------------------
          ;; STEP 3: CONVERT QUEUED SECTION HATCHES (CANNOSCALE, ZERO ENTMOD)
          ;; --------------------------------------------------------------
          (if (and convertHatches hatchQueue)
            (progn
              (setq hatchQueue (reverse hatchQueue))
              (foreach hItem hatchQueue
                (setq hEnt      (nth 0 hItem)
                      hRow      (nth 1 hItem)
                      hBlk      (nth 2 hItem)
                      hRole     (nth 3 hItem)
                      patLookup (_R2L:ResolvePatternType (nth 7 hRow) patCache)
                      patType   (nth 0 patLookup)
                      patCache  (nth 1 patLookup)
                      hRes      (vl-catch-all-apply
                                  '_R2L:ConvertHatchFromRow
                                  (list doc hEnt hRow annoRatio patType hRole)))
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
            (if (nth 11 rowSpec)
              (setq finalLockList (cons (nth 0 rowSpec) finalLockList))
            )
          )
          (_R2L:SetLayersLocked doc finalLockList)

          (if (> (length modifiedBlockNames) 0)
            (vl-catch-all-apply 'vla-Regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
          )

          (princ (strcat "\n  [A2D-R2L] Layers: " (itoa newLayerCount) " new, "
                         (itoa overwroteLayerCount) " synced"
                         (if (> failedLayerCount 0) (strcat ", " (itoa failedLayerCount) " failed") "")
                         " | Entities: " (itoa totalRelayered) " relayered"
                         (if (> totalReverted 0) (strcat ", " (itoa totalReverted) " reverted") "")
                         " (" (itoa (length modifiedBlockNames)) " blk(s))"
                         (if convertHatches
                           (strcat " | Hatches: " (itoa hatchesConverted) " conv"
                                   (if (> hatchesKeptSolid 0) (strcat ", " (itoa hatchesKeptSolid) " kept SOLID") "")
                                   " (CANNOSCALE " annoName ")")
                           "")))
          (if (> invalidCount 0)
            (princ (strcat "\n  [A2D-R2L WARN] " (itoa invalidCount) " malformed line(s) skipped in MText."))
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
          T
        )
      )
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 8. HELPER COMMAND: A2D-R2L (ALIAS: A2R2L)
;;;    Add or replace the editable R2L MText for any staged assembly anytime.
;;; --------------------------------------------------------------------------

(defun c:A2D-R2L ( / *error* doc mspace oldCmd oldOs oldLay
                     allGizmos ownerMap g meta own pair
                     selOwner selMeta rawName membersCsv es ent vlaObj
                     existRec existPlain existPos existH dlgRes
                     ents asmBB minP maxP center3d)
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
             (setq es (entsel "\n[A2D-R2L] Select any staging gizmo or R2L MText of the target assembly: "))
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

             (setq dlgRes (_R2L:ShowDialogEx 'STAGE existPlain (not (null existPlain))))
             (cond
               ((or (null dlgRes) (eq dlgRes 'SKIP))
                (princ "\n[A2D-R2L] Unchanged."))
               (T
                (setq ents  (stage:resolve-assembly-ents selOwner membersCsv)
                      asmBB (geom:group-bbox ents))
                (if (null asmBB)
                  (princ "\n[A2D-R2L] Could not resolve source 3D assembly bounds.")
                  (progn
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5))
                    (if (fboundp 'a2d:undo-start) (a2d:undo-start doc))
                    (setvar "CMDECHO" 0)
                    (setvar "OSMODE"  0)
                    (setvar "CTAB"    "Model")
                    (if (fboundp 'draft:ensure-layers) (draft:ensure-layers doc))
                    (a2d:r2l-spawn-mtext doc mspace selOwner rawName membersCsv
                      minP maxP center3d (nth 5 dlgRes) (nth 3 dlgRes) existPos existH)
                    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
                    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
                    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
                    (if (fboundp 'a2d:undo-end) (a2d:undo-end doc))
                    (princ (strcat "\n[A2D-R2L OK] Placed editable RGB-to-Layer MText ("
                                   (itoa (length (nth 0 dlgRes))) " layer(s)) for [" rawName "]. Run A2B to apply."))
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
    (setq guard 0)
    (while (and (> (getvar "CMDACTIVE") 0) (< guard 5))
      (setq guard (1+ guard))
      (if (fboundp 'command-s)
        (vl-catch-all-apply 'command-s (list ""))
        (vl-catch-all-apply 'command   (list ""))
      )
    )
    (_R2L:CleanupAllTempFiles)
    (if (and doc (not (vl-catch-all-error-p doc)) previouslyLocked)
      (vl-catch-all-apply '_R2L:SetLayersLocked (list doc previouslyLocked))
    )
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
                                  (list doc hEnt hRow annoRatio patType nil)))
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
  (princ "\n[13_A2D_RGB_To_Layer.lsp] Auto2DProjector RGB-to-Layer module loaded (RGB2LAYER / R2L / A2D-R2L / A2R2L).")
)
(princ)
