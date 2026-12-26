;;; ============================================================================
;;; 12c_A2D_Stage_Commands.lsp - Crash Recovery & Interactive Staging Commands
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Commands : A2D-RECOVER (A2REC), A2D-STAGE (A2S), A2D-STAGE-NEW (A2S-NEW),
;;;            A2D-STAGE-SYNC (A2S-SYNC), A2D-STAGE-ADD-SEC (A2S-ADD-SEC),
;;;            A2D-STAGE-ADD-DET (A2S-ADD-DET), A2D-STAGE-FLIP-SEC (A2S-FLIP-SEC),
;;;            A2D-STAGE-ADD-VIEW (A2S-ADD-VIEW), A2D-STAGE-CLEAR (A2S-CLEAR)
;;; Requires : 12a_A2D_Stage_Core_Step.lsp, 12b_A2D_Stage_Gizmos.lsp
;;; ============================================================================

(vl-load-com)

;; ============================================================================
;; CRASH RECOVERY & BLACKBOARD SYSVAR GUARD (A2D-RECOVER / A2REC)
;; Persists true pre-build sysvars on AutoCAD blackboard so even an uncatchable
;; C++ 0xC0000005 exception cannot leave SYSVARMONITOR corrupted or temp solids
;; stacked on top of your 3D model!
;; ============================================================================
(defun stage:sysvar-snapshot-save ( / cur)
  ;; Only snapshot if not already holding an unrecovered pre-crash snapshot!
  (if (null (vl-bb-ref '*A2D-BB-SYSVARS*))
    (progn
      (setq cur (list
                  (cons "CMDECHO"        (getvar "CMDECHO"))
                  (cons "OSMODE"         (getvar "OSMODE"))
                  (cons "NOMUTT"         (getvar "NOMUTT"))
                  (cons "XCLIPFRAME"     (getvar "XCLIPFRAME"))
                  (cons "PSLTSCALE"      (getvar "PSLTSCALE"))
                  (cons "LAYOUTREGENCTL" (getvar "LAYOUTREGENCTL"))
                  (cons "CLAYER"         (getvar "CLAYER"))))
      (vl-bb-set '*A2D-BB-SYSVARS* cur)
    )
  )
  (vl-bb-ref '*A2D-BB-SYSVARS*)
)

(defun stage:sysvar-snapshot-restore ( / saved pair k v restored)
  (setq saved    (vl-bb-ref '*A2D-BB-SYSVARS*)
        restored 0)
  (if (listp saved)
    (foreach pair saved
      (setq k (car pair) v (cdr pair))
      (cond
        ((= k "CLAYER")
          (if (and (= (type v) 'STR) (/= v "") (tblsearch "LAYER" v))
            (progn (vl-catch-all-apply 'setvar (list k v)) (setq restored (1+ restored)))
          )
        )
        ((numberp v)
          (vl-catch-all-apply 'setvar (list k v))
          (setq restored (1+ restored))
        )
      )
    )
  )
  (vl-bb-set '*A2D-BB-SYSVARS* nil)
  restored
)

;; Sweep all leaked temp debris (_A2D_TEMP_WORK, A2D_TEMP_DEBRIS, PV-*/PH-*, _A2D_SCRATCH_*)
;; and restore sysvars, locked layers, and config stack. Silent when nothing was leaked.
(defun stage:recover-session (doc silentP / swept netRes ss i ent vlaObj layRec lName toDel layEnt
                                            sLay sysRestored lockRestored cfgPopped hadDebris)
  (setq swept        0
        sysRestored  0
        lockRestored 0
        cfgPopped    0)

  ;; 1. Restore blackboard sysvars if a prior crash left a dangling snapshot
  (if (vl-bb-ref '*A2D-BB-SYSVARS*)
    (setq sysRestored (stage:sysvar-snapshot-restore))
  )

  ;; 2. Flush any stuck *A2D-STAGE-CFG-STACK* entries
  (while (and (boundp '*A2D-STAGE-CFG-STACK*) *A2D-STAGE-CFG-STACK* (fboundp 'a2d:cfg-restore-scoped))
    (a2d:cfg-restore-scoped)
    (setq cfgPopped (1+ cfgPopped))
  )

  ;; 3. Restore any layers left unlocked by an aborted build
  (if (and (boundp '*A2D-BUILD-LOCKED-LAYERS*) *A2D-BUILD-LOCKED-LAYERS*)
    (progn
      (setq lockRestored (length *A2D-BUILD-LOCKED-LAYERS*))
      (stage:restore-layer-locks doc *A2D-BUILD-LOCKED-LAYERS*)
      (setq *A2D-BUILD-LOCKED-LAYERS* nil)
    )
  )

  ;; 4. Delete tracked in-memory temp lists first
  (foreach vlaObj *A2D-SOLPROF-TMP*
    (if (util:live-vla-p vlaObj) (progn (util:safe-delete vlaObj) (setq swept (1+ swept))))
  )
  (setq *A2D-SOLPROF-TMP* nil)
  (foreach vlaObj *A2D-TEMP-ENTS*
    (if (util:live-vla-p vlaObj) (progn (util:safe-delete vlaObj) (setq swept (1+ swept))))
  )
  (setq *A2D-TEMP-ENTS* nil)

  ;; 5. Fast .NET sweep of _A2D_TEMP_WORK, A2D_TEMP_DEBRIS XRecord, PV-*/PH-*, and _A2D_SCRATCH_* layouts
  (if (fboundp 'CadSetup:A2dSweepTempDebris)
    (progn
      (setq netRes (vl-catch-all-apply 'CadSetup:A2dSweepTempDebris nil))
      (if (and (not (vl-catch-all-error-p netRes)) (numberp netRes))
        (setq swept (+ swept netRes))
      )
    )
    ;; Pure-LISP fallback sweep if .NET is not loaded
    (progn
      (setq ss (ssget "_X" '((410 . "Model") (8 . "_A2D_TEMP_WORK,PV-*,PH-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn (util:safe-delete vlaObj) (setq swept (1+ swept)))
            )
            (setq i (1+ i))
          )
        )
      )
      (setq sLay (if (fboundp 'sheet:find-layout) (sheet:find-layout "_A2D_SCRATCH_STAGE") nil))
      (if (util:live-vla-p sLay)
        (progn
          (vl-catch-all-apply 'setvar (list "CTAB" "Model"))
          (util:safe-delete sLay)
          (setq swept (1+ swept))
        )
      )
    )
  )

  ;; 6. Purge empty _A2D_TEMP_WORK / PV-* / PH-* layers
  (setq layRec (tblnext "LAYER" T) toDel nil)
  (while layRec
    (setq lName (cdr (assoc 2 layRec)))
    (if (and lName (wcmatch (strcase lName) "_A2D_TEMP_WORK,PV-*,PH-*"))
      (setq toDel (cons lName toDel))
    )
    (setq layRec (tblnext "LAYER"))
  )
  (foreach lName toDel
    (if (setq layEnt (tblobjname "LAYER" lName))
      (util:safe-delete (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
    )
  )

  ;; 7. Ensure CTAB is never stranded on a scratch tab
  (if (wcmatch (strcase (getvar "CTAB")) "_A2D_SCRATCH*")
    (vl-catch-all-apply 'setvar (list "CTAB" "Model"))
  )

  (setq hadDebris (or (> swept 0) (> sysRestored 0) (> lockRestored 0) (> cfgPopped 0)))
  (if (or (not silentP) hadDebris)
    (princ (strcat "\n[A2D-RECOVER] "
                   (if hadDebris
                     (strcat "Cleaned " (itoa swept) " temp item(s)"
                             (if (> sysRestored 0) (strcat ", restored " (itoa sysRestored) " sysvar(s)") "")
                             (if (> lockRestored 0) (strcat ", restored " (itoa lockRestored) " layer lock(s)") "")
                             (if (> cfgPopped 0) (strcat ", flushed " (itoa cfgPopped) " cfg frame(s)") "")
                             ".")
                     "Session is clean (no leaked temp debris or corrupted sysvars).")))
  )
  hadDebris
)

(defun c:A2D-RECOVER ( / doc)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (stage:recover-session doc nil)
  (princ)
)
(defun c:A2REC () (c:A2D-RECOVER))

;; ============================================================================
;; COMMAND 1: A2D-STAGE (Alias: A2S)
;; - Fresh drawing (no staged assemblies): Opens STEP file picker immediately
;;   (Cancel falls back to selecting existing 3D blocks/solids in Model Space).
;; - 1 staged assembly: Opens STEP file picker pre-filled with linked STEP file
;;   to replace the block in-place (Cancel aborts).
;; - Multiple staged assemblies: Pick assembly/gizmo to replace or choose New.
;; ============================================================================
(defun c:A2D-STAGE ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                       stagedOwners targetRec ownerHandle rawName linkInfo defaultPath
                       pickedFile selFilter ss i allSelected obj)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (if (fboundp '_R2L:CleanupAllTempFiles) (_R2L:CleanupAllTempFiles))
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq stagedOwners (stage:collect-staged-owners))

  (cond
    ;; Case 1: Fresh drawing (no staged assemblies yet) -> STEP file picker first, Cancel falls back to Model Space
    ((null stagedOwners)
      (setq pickedFile (stage:pick-step-file "A2S - Select STEP / 3D CAD File to Import" nil))
      (if pickedFile
        (stage:import-and-stage-new-step doc mspace pickedFile)
        (progn
          (setq selFilter '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
          (setq ss (ssget "_I" selFilter))
          (if (null ss)
            (progn
              (princ "\n[A2D-STAGE] STEP dialog cancelled -> Select 3D Block(s) and/or Solid(s) [Enter for all in Model Space]: ")
              (setq ss (ssget selFilter))
              (if (null ss) (setq ss (ssget "_X" selFilter)))
            )
          )
          (if (or (null ss) (= (sslength ss) 0))
            (princ "\n[A2D-STAGE] No 3D Blocks or Solids found in Model Space.")
            (progn
              (setq allSelected nil i 0)
              (while (< i (sslength ss))
                (setq allSelected (cons (vlax-ename->vla-object (ssname ss i)) allSelected)
                      i (1+ i))
              )
              (stage:stage-vla-selection doc mspace (reverse allSelected))
            )
          )
        )
      )
    )

    ;; Case 2: Single staged assembly -> Immediately open STEP picker pre-filled with linked STEP file
    ((= (length stagedOwners) 1)
      (setq targetRec   (car stagedOwners)
            ownerHandle (nth 0 targetRec)
            rawName     (nth 1 targetRec)
            linkInfo    (stage:read-step-link ownerHandle)
            defaultPath (if linkInfo (cdr (assoc 'path linkInfo)) nil)
            pickedFile  (stage:pick-step-file (strcat "A2S - Replace [" rawName "] with STEP / 3D File") defaultPath))
      (if pickedFile
        (stage:replace-staged-step doc ownerHandle rawName pickedFile T)
        (princ "\n[A2D-STAGE] Cancelled.")
      )
    )

    ;; Case 3: Multiple staged assemblies -> Pick which assembly to replace or choose New
    (T
      (setq targetRec (stage:pick-staged-assembly-or-new stagedOwners))
      (cond
        ((null targetRec)
          (princ "\n[A2D-STAGE] Cancelled.")
        )
        ((eq targetRec 'NEW)
          (setq pickedFile (stage:pick-step-file "A2S - Select Additional STEP / 3D CAD File to Import" nil))
          (if pickedFile
            (stage:import-and-stage-new-step doc mspace pickedFile)
            (princ "\n[A2D-STAGE] Cancelled.")
          )
        )
        (T
          (setq ownerHandle (nth 0 targetRec)
                rawName     (nth 1 targetRec)
                linkInfo    (stage:read-step-link ownerHandle)
                defaultPath (if linkInfo (cdr (assoc 'path linkInfo)) nil)
                pickedFile  (stage:pick-step-file (strcat "A2S - Replace [" rawName "] with STEP / 3D File") defaultPath))
          (if pickedFile
            (stage:replace-staged-step doc ownerHandle rawName pickedFile T)
            (princ "\n[A2D-STAGE] Cancelled.")
          )
        )
      )
    )
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S () (c:A2D-STAGE))

;; ============================================================================
;; COMMAND 1B: A2D-STAGE-NEW (Alias: A2S-NEW)
;; Always imports and stages an additional live-linked STEP / 3D CAD assembly.
;; ============================================================================
(defun c:A2D-STAGE-NEW ( / *error* doc mspace oldCmd oldOs oldLay autoActive pickedFile obj)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (if (fboundp '_R2L:CleanupAllTempFiles) (_R2L:CleanupAllTempFiles))
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2S-NEW Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq pickedFile (stage:pick-step-file "A2S-NEW - Select STEP / 3D CAD File to Import" nil))
  (if pickedFile
    (stage:import-and-stage-new-step doc mspace pickedFile)
    (princ "\n[A2S-NEW] Cancelled.")
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S-NEW () (c:A2D-STAGE-NEW))

;; ============================================================================
;; COMMAND 1C: A2D-STAGE-SYNC (Alias: A2S-SYNC)
;; Zero-dialog 1-click reload of all live-linked STEP assemblies from disk.
;; ============================================================================
(defun c:A2D-STAGE-SYNC ( / *error* doc autoActive stagedOwners linkedList
                           rec ownerHandle rawName linkInfo fPath syncedCnt missCnt failCnt)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        autoActive nil)

  (defun *error* (msg)
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2S-SYNC Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq stagedOwners (stage:collect-staged-owners)
        linkedList   nil)
  (foreach rec stagedOwners
    (if (setq linkInfo (stage:read-step-link (nth 0 rec)))
      (setq linkedList (cons (list (nth 0 rec) (nth 1 rec) linkInfo) linkedList))
    )
  )
  (setq linkedList (reverse linkedList))

  (cond
    ((null stagedOwners)
      (princ "\n[A2S-SYNC] No staged assemblies found. Run A2S to import & stage a STEP file.")
    )
    ((null linkedList)
      (princ "\n[A2S-SYNC] None of the staged assemblies have a saved STEP link. Run A2S to link one.")
    )
    (T
      (setq syncedCnt 0 missCnt 0 failCnt 0)
      (a2d:undo-start doc)
      (foreach rec linkedList
        (setq ownerHandle (nth 0 rec)
              rawName     (nth 1 rec)
              linkInfo    (nth 2 rec)
              fPath       (cdr (assoc 'path linkInfo)))
        (if (and fPath
                 (if (fboundp 'CadSetup:StepFileExists)
                   (CadSetup:StepFileExists fPath)
                   (findfile fPath)))
          (if (stage:replace-staged-step doc ownerHandle rawName fPath nil)
            (setq syncedCnt (1+ syncedCnt))
            (setq failCnt   (1+ failCnt))
          )
          (progn
            (setq missCnt (1+ missCnt))
            (princ (strcat "\n[A2S-SYNC WARN] Missing linked file for [" rawName "]: " (if fPath fPath "<empty>")
                           "  -> Run A2S to browse and re-link."))
          )
        )
      )
      (a2d:undo-end doc)
      (princ (strcat "\n[A2S-SYNC DONE] Synced " (itoa syncedCnt) "/" (itoa (length linkedList))
                     " linked assembly(s)"
                     (if (> missCnt 0) (strcat ", " (itoa missCnt) " missing") "")
                     (if (> failCnt 0) (strcat ", " (itoa failCnt) " failed") "")
                     (if (> syncedCnt 0) " -> Run A2B when ready to update 2D views & sheets." ".")))
    )
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S-SYNC () (c:A2D-STAGE-SYNC))

;; ============================================================================
;; COMMAND 2: A2D-STAGE-ADD-SEC (Alias: A2S-ADD-SEC)
;; Fast 1-click loop to drop new colored section planes (X / Y / Z / 2Point / KDE).
;; ============================================================================
(defun c:A2D-STAGE-ADD-SEC ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                         curAxis done ptA ptB ownerPair ownerHandle meta rawName membersCsv
                         ents asmBB minP maxP center3d nextN secSpec secObj obj
                         decomp allTemp featData features kdeSecs s)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil
        curAxis    "X"
        done       nil)

  (defun *error* (msg)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-ADD-SEC Error]: " msg))
    )
    (princ)
  )

  (if (null (stage:collect-gizmos nil nil))
    (princ "\n[A2D-STAGE-ADD-SEC] No staged assemblies found. Run A2D-STAGE (A2S) first.")
    (progn
      (a2d:begin-auto-cfg)
      (setq autoActive T)
      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "CTAB" "Model")
      (draft:ensure-layers doc)
      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))

      (while (not done)
        (initget "X Y Z 2Point KDE Done")
        (setq ptA (getpoint (strcat "\n[A2D-STAGE-ADD-SEC] Click point for " curAxis
                                    "-Section [X/Y/Z/2Point/KDE/Done] <Done>: ")))
        (cond
          ((or (null ptA) (= ptA "Done")) (setq done T))
          ((member ptA '("X" "Y" "Z"))
            (setq curAxis ptA)
            (princ (strcat "\n  -> Active section axis set to " curAxis ". Click a point to place."))
          )
          ((= ptA "2Point")
            (setq ptA (getpoint "\n  Pick 1st point of angled cut plane: "))
            (if ptA (setq ptB (getpoint ptA "\n  Pick 2nd point of angled cut plane: ")))
            (if (and ptA ptB)
              (progn
                (setq ptA (trans ptA 1 0)
                      ptB (trans ptB 1 0)
                      ownerPair (stage:pick-staged-owner-near (v* (v+ ptA ptB) 0.5)))
                (if ownerPair
                  (progn
                    (setq ownerHandle (car ownerPair)
                          meta        (cdr ownerPair)
                          rawName     (cdr (assoc 'raw-name meta))
                          membersCsv  (cdr (assoc 'members-csv meta))
                          ents        (stage:resolve-assembly-ents ownerHandle membersCsv)
                          asmBB       (geom:group-bbox ents))
                    (if asmBB
                      (progn
                        (setq minP     (car asmBB)
                              maxP     (cadr asmBB)
                              center3d (v* (v+ minP maxP) 0.5)
                              nextN    (stage:next-code-num ownerHandle "SECTION")
                              secSpec  (list (cons 'axis 'CUSTOM) (cons 'coord 0.0)
                                             (cons 'p1 ptA) (cons 'p2 ptB) (cons 'flip nil)))
                        (setvar "OSMODE" 0)
                        (setq secObj (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                                       minP maxP center3d (stage:fmt-code "S" nextN) secSpec (1- nextN)))
                        (setvar "OSMODE" oldOs)
                        (princ (strcat "\n  [+] Added angled Section " (stage:fmt-code "S" nextN) " on [" rawName "]."))
                      )
                    )
                  )
                )
              )
            )
          )
          ((= ptA "KDE")
            (setq ownerPair (stage:pick-staged-owner-near nil))
            (if ownerPair
              (progn
                (setq ownerHandle (car ownerPair)
                      meta        (cdr ownerPair)
                      rawName     (cdr (assoc 'raw-name meta))
                      membersCsv  (cdr (assoc 'members-csv meta))
                      ents        (stage:resolve-assembly-ents ownerHandle membersCsv))
                (setq decomp   (geom:clone-and-explode-input doc ents (a2d:cfg 'max-explode-depth))
                      allTemp  (car decomp)
                      *A2D-TEMP-ENTS* allTemp
                      featData (geom:extract-step-features allTemp)
                      features (car featData)
                      asmBB    (geom:group-bbox allTemp))
                (foreach obj allTemp (util:safe-delete obj))
                (setq *A2D-TEMP-ENTS* nil)
                (if asmBB
                  (progn
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5)
                          kdeSecs  (algo:detect-sections features minP maxP))
                    (setvar "OSMODE" 0)
                    (foreach s kdeSecs
                      (setq nextN (stage:next-code-num ownerHandle "SECTION"))
                      (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                        minP maxP center3d (stage:fmt-code "S" nextN) s (1- nextN))
                    )
                    (setvar "OSMODE" oldOs)
                    (princ (strcat "\n  [+] Added " (itoa (length kdeSecs)) " KDE section plane(s) on [" rawName "]."))
                  )
                )
              )
            )
          )
          ((vl-consp ptA)
            (setq ptA       (trans ptA 1 0)
                  ownerPair (stage:pick-staged-owner-near ptA))
            (if ownerPair
              (progn
                (setq ownerHandle (car ownerPair)
                      meta        (cdr ownerPair)
                      rawName     (cdr (assoc 'raw-name meta))
                      membersCsv  (cdr (assoc 'members-csv meta))
                      ents        (stage:resolve-assembly-ents ownerHandle membersCsv)
                      asmBB       (geom:group-bbox ents))
                (if asmBB
                  (progn
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5)
                          nextN    (stage:next-code-num ownerHandle "SECTION")
                          secSpec  (cond
                                     ((= curAxis "X") (list (cons 'axis 'X) (cons 'coord (car ptA))   (cons 'flip nil)))
                                     ((= curAxis "Y") (list (cons 'axis 'Y) (cons 'coord (cadr ptA))  (cons 'flip nil)))
                                     (T               (list (cons 'axis 'Z) (cons 'coord (caddr ptA)) (cons 'flip nil)))))
                    (setvar "OSMODE" 0)
                    (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                      minP maxP center3d (stage:fmt-code "S" nextN) secSpec (1- nextN))
                    (setvar "OSMODE" oldOs)
                    (princ (strcat "\n  [+] Added " curAxis "-Section " (stage:fmt-code "S" nextN) " on [" rawName "]."))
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
      (a2d:undo-end doc)
      (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    )
  )
  (princ)
)
(defun c:A2S-ADD-SEC () (c:A2D-STAGE-ADD-SEC))

;; ============================================================================
;; COMMAND 3: A2D-STAGE-ADD-DET (Alias: A2S-ADD-DET)
;; Fast 1-click loop: click directly on ANY colored 3D Section Plane to drop an
;; embedded Detail Frame (D01, D02...) flat on its surface following its direction!
;; ============================================================================
(defun c:A2D-STAGE-ADD-DET ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                         curShape curMag sizeFrac done es ent pickUcs vlaObj meta
                         secXf secP0 secZ secHW secHH hitPt3d hw hh nextN code newVal)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-ADD-DET Error]: " msg))
    )
    (princ)
  )

  (if (null (stage:collect-gizmos nil "SECTION"))
    (princ "\n[A2D-STAGE-ADD-DET] No staged Section Planes found. Run A2D-STAGE (A2S) or A2S-ADD-SEC first.")
    (progn
      (a2d:begin-auto-cfg)
      (setq autoActive T
            curShape   (if (= (strcase (vl-princ-to-string (a2d:cfg-or 'detail-shape "BOX"))) "CIRCLE") 'CIRCLE 'BOX)
            curMag     (a2d:cfg-or 'detail-default-mag 3.0)
            sizeFrac   0.22
            done       nil)

      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "CTAB" "Model")
      (draft:ensure-layers doc)
      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))

      (while (not done)
        (initget "Box Circle Mag Size Done")
        (setq es (entsel (strcat "\n[A2D-STAGE-ADD-DET] Click Section Plane to embed "
                                 (if (= curShape 'CIRCLE) "CIRCLE" "BOX")
                                 " Detail (" (rtos curMag 2 1) "x) [Box/Circle/Mag/Size/Done] <Done>: ")))
        (cond
          ((or (null es) (= es "Done")) (setq done T))
          ((= es "Box")    (setq curShape 'BOX)    (princ "\n  -> Shape: BOX"))
          ((= es "Circle") (setq curShape 'CIRCLE) (princ "\n  -> Shape: CIRCLE"))
          ((= es "Mag")
            (setq newVal (getreal (strcat "\n  Detail magnification <" (rtos curMag 2 1) ">: ")))
            (if (and newVal (> newVal 0.5) (<= newVal 20.0)) (setq curMag newVal))
          )
          ((= es "Size")
            (setq newVal (getreal (strcat "\n  Frame size fraction of section (0.05..0.50) <" (rtos sizeFrac 2 2) ">: ")))
            (if (and newVal (>= newVal 0.05) (<= newVal 0.50)) (setq sizeFrac newVal))
          )
          ((vl-consp es)
            (setq ent     (car es)
                  pickUcs (cadr es)
                  vlaObj  (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
                  meta    (if (util:live-vla-p vlaObj) (stage:read-meta vlaObj) nil))
            (if (and meta (= (strcase (cdr (assoc 'kind meta))) "SECTION"))
              (progn
                (setq secXf   (stage:read-blk-transform vlaObj)
                      secP0   (cdr (assoc 'p0 secXf))
                      secZ    (cdr (assoc 'z-ax secXf))
                      secHW   (* (cdr (assoc 'base-hw meta)) (cdr (assoc 'sx secXf)))
                      secHH   (* (cdr (assoc 'base-hh meta)) (cdr (assoc 'sy secXf)))
                      hitPt3d (stage:ray-hit-plane pickUcs secP0 secZ)
                      hw      (max 10.0 (* sizeFrac (min secHW secHH)))
                      hh      hw
                      nextN   (stage:next-code-num (cdr (assoc 'owner meta)) "DETAIL")
                      code    (stage:fmt-code "D" nextN))
                (setvar "OSMODE" 0)
                (stage:spawn-embedded-detail doc mspace vlaObj hitPt3d code hw hh curShape curMag)
                (setvar "OSMODE" oldOs)
                (princ (strcat "\n  [+] Embedded Detail " code " on Section "
                               (cdr (assoc 'code meta)) " (" (rtos curMag 2 1) "x). MOVE/SCALE freely on plane."))
              )
              (princ "\n  [!] Please click directly on a colored 3D Section Plane gizmo.")
            )
          )
        )
      )

      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
      (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    )
  )
  (princ)
)
(defun c:A2S-ADD-DET () (c:A2D-STAGE-ADD-DET))

;; ============================================================================
;; COMMAND 4: A2D-STAGE-FLIP-SEC (Alias: A2S-FLIP-SEC)
;; Click any Section Plane to flip its viewing direction 180 deg (and sync embedded details!)
;; ============================================================================
(defun c:A2D-STAGE-FLIP-SEC ( / *error* doc oldCmd oldOs done es ent vlaObj meta secH
                                secXf secP0 secX secY secZ secHW secHH childDets d dMeta dXf)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        done   nil)

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-FLIP-SEC Error]: " msg))
    )
    (princ)
  )

  (a2d:undo-start doc)
  (setvar "CMDECHO" 0)
  (while (not done)
    (initget "Done")
    (setq es (entsel "\n[A2D-STAGE-FLIP-SEC] Click a Section Plane to flip viewing direction [Done] <Done>: "))
    (cond
      ((or (null es) (= es "Done")) (setq done T))
      ((vl-consp es)
        (setq ent    (car es)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
              meta   (if (util:live-vla-p vlaObj) (stage:read-meta vlaObj) nil))
        (if (and meta (= (strcase (cdr (assoc 'kind meta))) "SECTION"))
          (progn
            (setvar "OSMODE" 0)
            (stage:flip-section-obj vlaObj)
            (setq secH  (vla-get-Handle vlaObj)
                  secXf (stage:read-blk-transform vlaObj)
                  secP0 (cdr (assoc 'p0 secXf))
                  secX  (cdr (assoc 'x-ax secXf))
                  secY  (cdr (assoc 'y-ax secXf))
                  secZ  (cdr (assoc 'z-ax secXf))
                  secHW (* (cdr (assoc 'base-hw meta)) (cdr (assoc 'sx secXf)))
                  secHH (* (cdr (assoc 'base-hh meta)) (cdr (assoc 'sy secXf))))
            ;; Immediately re-align all embedded Detail Frames on this Section Plane!
            (setq childDets (stage:collect-gizmos (cdr (assoc 'owner meta)) "DETAIL"))
            (foreach d childDets
              (setq dMeta (cdr (assoc 'meta d))
                    dXf   (cdr (assoc 'xform d)))
              (if (= (cdr (assoc 'parent-handle dMeta)) secH)
                (stage:snap-detail-to-section (cdr (assoc 'obj d)) dMeta dXf
                  secP0 secX secY secZ secHW secHH)
              )
            )
            (setvar "OSMODE" oldOs)
            (princ (strcat "\n  [OK] Flipped Section " (cdr (assoc 'code meta)) " viewing direction 180 deg."))
          )
          (princ "\n  [!] Not a Section Plane gizmo.")
        )
      )
    )
  )
  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
  (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
  (a2d:undo-end doc)
  (princ)
)
(defun c:A2S-FLIP-SEC () (c:A2D-STAGE-FLIP-SEC))

;; ============================================================================
;; COMMAND 5: A2D-STAGE-ADD-VIEW (Alias: A2S-ADD-VIEW)
;; Restore any deleted Elevation Arrow (FRONT..ISO) or place a Custom angled elevation.
;; ============================================================================
(defun c:A2D-STAGE-ADD-VIEW ( / *error* doc mspace oldCmd oldOs oldLay
                                ownerPair ownerHandle meta rawName membersCsv ents asmBB minP maxP center3d
                                existKeys g vKw ptEye ptTgt vdir nextN code)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-ADD-VIEW Error]: " msg))
    )
    (princ)
  )

  (setq ownerPair (stage:pick-staged-owner-near nil))
  (if (null ownerPair)
    (princ "\n[A2D-STAGE-ADD-VIEW] No staged assemblies found. Run A2D-STAGE (A2S) first.")
    (progn
      (setq ownerHandle (car ownerPair)
            meta        (cdr ownerPair)
            rawName     (cdr (assoc 'raw-name meta))
            membersCsv  (cdr (assoc 'members-csv meta))
            ents        (stage:resolve-assembly-ents ownerHandle membersCsv)
            asmBB       (geom:group-bbox ents))
      (if (null asmBB)
        (princ "\n[A2D-STAGE-ADD-VIEW] Could not resolve source 3D assembly.")
        (progn
          (setq minP      (car asmBB)
                maxP      (cadr asmBB)
                center3d  (v* (v+ minP maxP) 0.5)
                existKeys (mapcar (function (lambda (g) (strcase (cdr (assoc 'view-key (cdr (assoc 'meta g)))))))
                                  (stage:collect-gizmos ownerHandle "VIEW")))
          (princ (strcat "\n[A2D-STAGE-ADD-VIEW] Active views on [" rawName "]: " (a2d:pipe-join existKeys)))
          (initget "Front Top Right Left Back Bottom Iso Custom")
          (setq vKw (getkword "\nAdd elevation arrow [Front/Top/Right/Left/Back/Bottom/Iso/Custom]: "))
          (if vKw
            (progn
              (setq vdir nil)
              (if (= vKw "Custom")
                (progn
                  (setq ptEye (getpoint "\nPick camera/arrow position point: "))
                  (if ptEye (setq ptTgt (getpoint ptEye "\nPick target point on model (Enter for center): ")))
                  (if ptEye
                    (setq vdir (vnorm (v- (trans ptEye 1 0) (if ptTgt (trans ptTgt 1 0) center3d))))
                  )
                )
              )
              (if (or (/= vKw "Custom") vdir)
                (progn
                  (a2d:undo-start doc)
                  (setvar "CMDECHO" 0)
                  (setvar "OSMODE"  0)
                  (setvar "CTAB"    "Model")
                  (draft:ensure-layers doc)
                  (setq nextN (stage:next-code-num ownerHandle "VIEW")
                        code  (stage:fmt-code "E" nextN))
                  (stage:spawn-view-arrow doc mspace ownerHandle rawName membersCsv
                    minP maxP center3d code (strcase vKw) vdir)
                  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
                  (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
                  (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
                  (a2d:undo-end doc)
                  (princ (strcat "\n  [+] Added Elevation Arrow " code " (" (strcase vKw) ")."))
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
(defun c:A2S-ADD-VIEW () (c:A2D-STAGE-ADD-VIEW))

;; ============================================================================
;; COMMAND 6: A2D-STAGE-CLEAR (Alias: A2S-CLEAR)
;; Cleanly removes 3D staging gizmos, CFG & R2L MTexts on A2D-STAGE (leaves all 2D/3D sheets intact!)
;; ============================================================================
(defun c:A2D-STAGE-CLEAR ( / *error* doc kw es ent obj meta own nDel nMt nCfg nComp nBay kwBay liveComps lc)
  (defun *error* (msg)
    (if doc (vl-catch-all-apply 'a2d:undo-end (list doc)))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[A2D-STAGE-CLEAR ERR] " msg))
    )
    (princ)
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (initget "All Select")
  (setq kw (getkword "\n[A2D-STAGE-CLEAR] Remove 3D staging gizmos & MText cards [All/Select] <All>: "))
  (if (or (null kw) (= kw "")) (setq kw "All"))
  (a2d:undo-start doc)
  (setq nComp 0 nBay 0)
  (if (= kw "Select")
    (progn
      (setq es (entsel "\nPick any gizmo or CFG/R2L/COMPONENTS MText card of the assembly to clear: "))
      (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
               (setq meta (stage:read-meta obj)))
        (progn
          (setq own   (cdr (assoc 'owner meta))
                nDel  (stage:clear-owner-gizmos own)
                nMt   (if (fboundp 'a2d:r2l-clear-owner-mtexts) (a2d:r2l-clear-owner-mtexts own) 0)
                nCfg  (if (fboundp 'a2d:cfg-clear-owner-mtexts) (a2d:cfg-clear-owner-mtexts own) 0)
                nComp (if (fboundp 'dism:clear-comp-cards)      (dism:clear-comp-cards own)      0))
          (stage:clear-owner-zone-boxes own)
          (if (and (fboundp 'dism:collect-live-components)
                   (setq liveComps (dism:collect-live-components own)))
            (progn
              (initget "Yes No")
              (setq kwBay (getkword (strcat "\n[A2D-STAGE-CLEAR] Also delete " (itoa (length liveComps))
                                            " segregated 3D component bay block(s)? [Yes/No] <No>: ")))
              (if (= kwBay "Yes")
                (foreach lc liveComps
                  (stage:clear-owner-gizmos (cdr (assoc 'handle lc)))
                  (stage:clear-owner-zone-boxes (cdr (assoc 'handle lc)))
                  (util:safe-delete (cdr (assoc 'obj lc)))
                  (setq nBay (1+ nBay))
                )
              )
            )
          )
          (princ (strcat "\n[A2D-STAGE-CLEAR] Removed " (itoa nDel) " gizmo(s)"
                         (if (> (+ nMt nCfg nComp) 0) (strcat " & " (itoa (+ nMt nCfg nComp)) " MText card(s)") "")
                         (if (> nBay 0) (strcat " & " (itoa nBay) " segregated bay block(s)") "")
                         " for [" (cdr (assoc 'raw-name meta)) "]."))
        )
        (princ "\n[A2D-STAGE-CLEAR] No valid staging gizmo or MText card selected.")
      )
    )
    (progn
      (setq nDel  (stage:clear-owner-gizmos nil)
            nMt   (if (fboundp 'a2d:r2l-clear-owner-mtexts) (a2d:r2l-clear-owner-mtexts nil) 0)
            nCfg  (if (fboundp 'a2d:cfg-clear-owner-mtexts) (a2d:cfg-clear-owner-mtexts nil) 0)
            nComp (if (fboundp 'dism:clear-comp-cards)      (dism:clear-comp-cards nil)      0))
      (stage:clear-owner-zone-boxes nil)
      (if (and (fboundp 'dism:collect-live-components)
               (setq liveComps (dism:collect-live-components nil)))
        (progn
          (initget "Yes No")
          (setq kwBay (getkword (strcat "\n[A2D-STAGE-CLEAR] Also delete " (itoa (length liveComps))
                                        " segregated 3D component bay block(s)? [Yes/No] <No>: ")))
          (if (= kwBay "Yes")
            (foreach lc liveComps
              (util:safe-delete (cdr (assoc 'obj lc)))
              (setq nBay (1+ nBay))
            )
          )
        )
      )
      (princ (strcat "\n[A2D-STAGE-CLEAR] Removed " (itoa nDel) " staging gizmo(s)"
                     (if (> (+ nMt nCfg nComp) 0) (strcat " & " (itoa (+ nMt nCfg nComp)) " MText card(s)") "")
                     (if (> nBay 0) (strcat " & " (itoa nBay) " segregated bay block(s)") "")
                     " from Model Space."))
    )
  )
  (a2d:undo-end doc)
  (princ)
)
(defun c:A2S-CLEAR () (c:A2D-STAGE-CLEAR))

(princ)
