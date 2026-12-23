;;; ============================================================================
;;; 13_A2D_RGB_To_Layer.lsp - RGB-to-Layer Sync, Live Settings MText & A2B Hook
;;; ============================================================================
;;; Suite      : Auto2DProjector Modular Drafting Software (Level 6 Extension)
;;; Commands   :
;;;   RGB2LAYER (Alias: R2L)   - Standalone RGB-to-Layer Sync & Reassignment Tool
;;;   A2D-STAGE-R2L (Alias: A2S-R2L) - Add or Replace a Staged Assembly's Editable R2L MText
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
;;;              APPLOAD; A2S/A2B/A2S-R2L integration auto-loads via Autorun.lsp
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

;; Schema loaded from Schemas/A2D_R2L_Schema.lsp (fallback defined only if absent)
(if (and (not (boundp '*R2L-SETTINGS-SCHEMA*))
         (fboundp 'a2d:safe-load-config-lsp)
         (fboundp 'a2d:schema-path))
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_R2L_Schema.lsp"))
)
(if (not (boundp '*R2L-SETTINGS-SCHEMA*))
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
;; Primary: native .NET Clipboard via DotNet_UiHelpers.cs (instant, zero COM).
;; Fallback: PowerShell Get-Clipboard when running on LISP-only workstations.
(defun _R2L:GetClipboardText ( / netRes res tmpClip wsh cmd rc )
  (setq res nil)
  (if (fboundp 'CadSetup:NetGetClipboardText)
    (progn
      (setq netRes (vl-catch-all-apply 'CadSetup:NetGetClipboardText nil))
      (if (and (not (vl-catch-all-error-p netRes)) (= (type netRes) 'STR))
        (setq res netRes)
      )
    )
    ;; LISP-only fallback when DotNet_UiHelpers is not loaded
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

;; _R2L:EditInNotepad - Opens editable layer text in native .NET editor dialog (or Notepad fallback).
(defun _R2L:EditInNotepad (initialText / seedText netRes tmpFile wsh res newText)
  (setq newText nil)
  (setq seedText
    (if (and initialText (= (type initialText) 'STR) (> (strlen (vl-string-trim " \t\r\n" initialText)) 0))
      initialText
      (strcat
        ";; Paste your layer definitions below and click Apply (Ctrl+Enter).\n"
        ";; Accepted formats:\n"
        ";;   1) LISP rows: (\"LAYER-NAME\" ACI \"R,G,B\" \"LINETYPE\" LINEWEIGHT PLOT \"HATCH\" HSCALE HROT TRANSP LOCKED \"DESCRIPTION\")\n"
        ";;   2) Tab-spaced: LAYER-NAME<TAB>ACI<TAB>R,G,B<TAB>LINETYPE<TAB>LINEWEIGHT<TAB>PLOT<TAB>HATCH<TAB>HSCALE<TAB>HROT<TAB>TRANSP<TAB>LOCKED<TAB>DESCRIPTION\n\n"
      )
    )
  )
  (if (fboundp 'CadSetup:NetEditTextDialog)
    (progn
      (setq netRes (vl-catch-all-apply 'CadSetup:NetEditTextDialog
                     (list "R2L - Edit Layer Mapping Table" seedText)))
      (if (and (not (vl-catch-all-error-p netRes)) (= (type netRes) 'STR))
        (setq newText netRes)
      )
    )
    ;; LISP-only fallback when DotNet_UiHelpers is not loaded
    (progn
      (setq tmpFile (_R2L:TrackTempFile (vl-filename-mktemp "r2l_layers_" nil ".txt")))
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
    )
  )
  newText
)

(princ)
