;;; ============================================================================
;;; 01_SC_Commands.lsp - SolidCraft Live-Link Commands for AutoCAD
;;; Suite    : Cad-Setup-v4 / Commands\13_SolidCraftLink
;;; Commands :
;;;   SC-IMPORT (Alias: SCI)   - Import .sc / .solidcraft (Stage via A2S or BlockOnly)
;;;   SC-SYNC   (Alias: SCS)   - Re-export & sync all SolidCraft-linked assemblies in-place
;;;   SC-INFO   (Alias: SCINF) - Inspect extracted SolidCraft materials, appearances, BOM & params
;;;   SC-EXPORT (Alias: SCEXP) - Headless export .sc / .solidcraft -> .step + .sc.json only
;;; ============================================================================

(vl-load-com)

;; ============================================================================
;; COMMAND 1: SC-IMPORT - Direct SolidCraft (.sc / .solidcraft) Import
;; ============================================================================
(defun c:SC-IMPORT ( / *error* doc mspace oldCmd oldOs oldLay pickedFile modeKw
                       insPtUcs insPtWcs res blkName fileName syncedStr nestedCnt)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC-IMPORT Error]: " msg))
    )
    (princ)
  )

  (sc:sync-cli-setting)
  (if (not (fboundp 'CadSetup:StepImportOrReplace))
    (princ "\n[SC-IMPORT ERR] DotNet_StepLink is not loaded. Run DNB (DOTNET-BUILD) or RCS.")
    (progn
      (setq pickedFile (sc:pick-sc-file "SC-IMPORT - Select SolidCraft File (.sc / .solidcraft)" nil))
      (if (null pickedFile)
        (princ "\n[SC-IMPORT] Cancelled.")
        (progn
          (initget "Stage BlockOnly")
          (setq modeKw (getkword "\n[SC-IMPORT] Import mode [Stage (A2S)/BlockOnly] <Stage>: "))
          (if (or (null modeKw) (= modeKw "Stage"))
            (if (fboundp 'stage:import-and-stage-new-step)
              (progn
                (if (fboundp 'stage:recover-session) (stage:recover-session doc T))
                (if (fboundp 'a2d:begin-auto-cfg) (a2d:begin-auto-cfg))
                (stage:import-and-stage-new-step doc mspace pickedFile)
                (if (fboundp 'a2d:end-auto-cfg) (a2d:end-auto-cfg))
              )
              (princ "\n[SC-IMPORT ERR] Auto2DProjector Stage Engine is not loaded. Use BlockOnly mode.")
            )
            (progn
              (setvar "CTAB" "Model")
              (setq insPtUcs (getpoint "\n[SC-IMPORT] Specify insertion point <0,0,0>: ")
                    insPtWcs (if insPtUcs (trans insPtUcs 1 0) '(0.0 0.0 0.0)))
              (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
              (setq res (vl-catch-all-apply 'CadSetup:StepImportOrReplace (list pickedFile nil insPtWcs)))
              (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
              (if (or (vl-catch-all-error-p res) (not (listp res)) (/= (car res) "OK"))
                (princ (strcat "\n[SC-IMPORT ERR] "
                               (cond
                                 ((vl-catch-all-error-p res) (vl-catch-all-error-message res))
                                 ((and (listp res) (cadr res)) (vl-princ-to-string (cadr res)))
                                 (T "Failed to import SolidCraft file."))))
                (progn
                  (setq blkName   (nth 2 res)
                        fileName  (nth 3 res)
                        syncedStr (nth 4 res)
                        nestedCnt (nth 6 res))
                  (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
                  (princ (strcat "\n[SC-IMPORT OK] Imported \"" fileName "\" as block [" blkName
                                 "] (Synced: " syncedStr
                                 (if (> nestedCnt 0) (strcat ", " (itoa nestedCnt) " shared nested block(s) updated") "")
                                 "). Run SC-INFO to inspect materials/BOM or SC-SYNC to reload."))
                )
              )
            )
          )
        )
      )
    )
  )

  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
  (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
  (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
  (princ)
)

;; ============================================================================
;; COMMAND 2: SC-SYNC - Re-Export & Reload All SolidCraft-Linked Assemblies
;; ============================================================================
(defun c:SC-SYNC ( / *error* doc linked syncedCnt missCnt failCnt
                     item h blkName srcPath stagedP res)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))

  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC-SYNC Error]: " msg))
    )
    (princ)
  )

  (sc:sync-cli-setting)
  (setq linked (sc:collect-linked-blocks))
  (cond
    ((not (fboundp 'CadSetup:StepImportOrReplace))
      (princ "\n[SC-SYNC ERR] DotNet_StepLink is not loaded. Run DNB (DOTNET-BUILD) or RCS.")
    )
    ((null linked)
      (princ "\n[SC-SYNC] No SolidCraft-linked assemblies found in Model Space. Run A2S or SC-IMPORT first.")
    )
    (T
      (setq syncedCnt 0 missCnt 0 failCnt 0)
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (foreach item linked
        (setq h       (cdr (assoc 'handle item))
              blkName (cdr (assoc 'name item))
              srcPath (cdr (assoc 'source item))
              stagedP (cdr (assoc 'staged item)))
        (if (and srcPath
                 (if (fboundp 'CadSetup:StepFileExists)
                   (CadSetup:StepFileExists srcPath)
                   (findfile srcPath)))
          (if (and stagedP (fboundp 'stage:replace-staged-step))
            (if (stage:replace-staged-step doc h blkName srcPath nil)
              (setq syncedCnt (1+ syncedCnt))
              (setq failCnt   (1+ failCnt))
            )
            (progn
              (setq res (vl-catch-all-apply 'CadSetup:StepImportOrReplace (list srcPath h nil)))
              (if (and (not (vl-catch-all-error-p res)) (listp res) (= (car res) "OK"))
                (progn
                  (setq syncedCnt (1+ syncedCnt))
                  (princ (strcat "\n[SC-SYNC OK] Updated [" blkName "] from \"" (nth 3 res) "\"."))
                )
                (progn
                  (setq failCnt (1+ failCnt))
                  (princ (strcat "\n[SC-SYNC ERR] Failed updating [" blkName "]: "
                                 (cond
                                   ((vl-catch-all-error-p res) (vl-catch-all-error-message res))
                                   ((and (listp res) (cadr res)) (vl-princ-to-string (cadr res)))
                                   (T "Unknown error."))))
                )
              )
            )
          )
          (progn
            (setq missCnt (1+ missCnt))
            (princ (strcat "\n[SC-SYNC WARN] Missing SolidCraft file for [" blkName "]: "
                           (if srcPath srcPath "<empty>")))
          )
        )
      )
      (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (princ (strcat "\n[SC-SYNC DONE] Synced " (itoa syncedCnt) "/" (itoa (length linked))
                     " SolidCraft assembly(s)"
                     (if (> missCnt 0) (strcat ", " (itoa missCnt) " missing") "")
                     (if (> failCnt 0) (strcat ", " (itoa failCnt) " failed") "")
                     (if (> syncedCnt 0) " -> Run A2B to refresh 2D views & sheets." ".")))
    )
  )
  (princ)
)

;; ============================================================================
;; COMMAND 3: SC-INFO - Inspect SolidCraft Metadata (Materials, Appearances, BOM, Params)
;; ============================================================================
(defun c:SC-INFO ( / *error* target jsonPath srcPath blkName report kw wsh)
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC-INFO Error]: " msg))
    )
    (princ)
  )

  (setq target (sc:pick-linked-block "\n[SC-INFO] Select SolidCraft-linked block (or A2D gizmo): "))
  (cond
    ((null target)
      (princ "\n[SC-INFO] No SolidCraft-linked block selected or found. Run A2S or SC-IMPORT first.")
    )
    (T
      (setq blkName  (cdr (assoc 'name target))
            srcPath  (cdr (assoc 'source target))
            jsonPath (cdr (assoc 'json target)))
      (cond
        ((not (and jsonPath
                   (if (fboundp 'CadSetup:StepFileExists)
                     (CadSetup:StepFileExists jsonPath)
                     (findfile jsonPath))))
          (princ (strcat "\n[SC-INFO WARN] Metadata JSON not found for [" blkName "]: "
                         (if jsonPath jsonPath "<none>")
                         "\n  Run SC-SYNC or A2S-SYNC to re-export fresh metadata."))
        )
        ((fboundp 'CadSetup:ScFormatInfo)
          (setq report (vl-catch-all-apply 'CadSetup:ScFormatInfo (list jsonPath)))
          (if (and (not (vl-catch-all-error-p report)) (stringp report))
            (progn
              (princ "\n")
              (princ report)
              (textscr)
              (initget "OpenJson Done")
              (setq kw (getkword "\n[SC-INFO] Action [OpenJson/Done] <Done>: "))
              (if (= kw "OpenJson")
                (progn
                  (setq wsh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
                  (if (and wsh (not (vl-catch-all-error-p wsh)))
                    (progn
                      (vl-catch-all-apply 'vlax-invoke-method (list wsh 'Run (strcat "notepad.exe \"" jsonPath "\"") 1 :vlax-false))
                      (vl-catch-all-apply 'vlax-release-object (list wsh))
                    )
                  )
                )
              )
            )
            (princ (strcat "\n[SC-INFO ERR] Could not parse metadata JSON: " jsonPath))
          )
        )
        (T
          (princ (strcat "\n[SC-INFO] DotNet_SolidCraftLink is not loaded (run DNB). JSON path: " jsonPath))
        )
      )
    )
  )
  (princ)
)

;; ============================================================================
;; COMMAND 4: SC-EXPORT - Headless Export .sc/.solidcraft -> .step + .sc.json Only
;; ============================================================================
(defun c:SC-EXPORT ( / *error* pickedFile res stepPath jsonPath hashStr matCnt appCnt bomCnt warnCnt)
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC-EXPORT Error]: " msg))
    )
    (princ)
  )

  (sc:sync-cli-setting)
  (if (not (fboundp 'CadSetup:ScExport))
    (princ "\n[SC-EXPORT ERR] DotNet_SolidCraftLink is not loaded. Run DNB (DOTNET-BUILD) or RCS.")
    (progn
      (setq pickedFile (sc:pick-sc-file "SC-EXPORT - Select SolidCraft File to Export" nil))
      (if (null pickedFile)
        (princ "\n[SC-EXPORT] Cancelled.")
        (progn
          (setq res (vl-catch-all-apply 'CadSetup:ScExport (list pickedFile)))
          (if (or (vl-catch-all-error-p res) (not (listp res)) (/= (car res) "OK"))
            (princ (strcat "\n[SC-EXPORT ERR] "
                           (cond
                             ((vl-catch-all-error-p res) (vl-catch-all-error-message res))
                             ((and (listp res) (cadr res)) (vl-princ-to-string (cadr res)))
                             (T "Export failed."))))
            (progn
              (setq stepPath (nth 1 res)
                    jsonPath (nth 2 res)
                    hashStr  (nth 3 res)
                    matCnt   (nth 5 res)
                    appCnt   (nth 6 res)
                    bomCnt   (nth 7 res)
                    warnCnt  (nth 8 res))
              (princ (strcat "\n[SC-EXPORT OK] Exported successfully:"
                             "\n  STEP : " stepPath
                             "\n  JSON : " jsonPath
                             (if (and (stringp hashStr) (> (strlen hashStr) 0))
                               (strcat "\n  Hash : " (substr hashStr 1 (min 12 (strlen hashStr))))
                               "")
                             "\n  Data : " (itoa matCnt) " material(s), "
                             (itoa appCnt) " appearance(s), "
                             (itoa bomCnt) " BOM row(s)"
                             (if (> warnCnt 0) (strcat " (" (itoa warnCnt) " warning(s))") "")))
            )
          )
        )
      )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[13_SolidCraftLink/01_SC_Commands.lsp] SolidCraft Live-Link commands loaded (SC-IMPORT, SC-SYNC, SC-INFO, SC-EXPORT).")
)
(princ)
