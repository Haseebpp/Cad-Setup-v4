;;; ==========================================================================
;;; 04_Block-Transforms-Palette.lsp - Fast Transforms, Explode & Joinery Palette
;;; Layer    : Commands (Priority 03 - Blocks Suite)
;;; Commands : RB, RBH, RBV, EXPLODE-BLOCKS, BLOCK-PALETTE
;;; Requires : Helpers\Help_Geometry.lsp, Database\Db_Blocks.lsp, UI\BLOCK-PALETTE-CTRL.lsp
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 2. FAST IN-PLACE BLOCK TRANSFORMS (RB, RBH, RBV)
;;; --------------------------------------------------------------------------

;; Helper: Extract Bounding Box Center using Geometry Helpers
(defun _FastMidPt (obj / bbox insPt)
  (setq bbox (CadSetup:GetBoundingBox obj))
  (if bbox
    (CadSetup:MidPoint (car bbox) (cadr bbox))
    (progn
      (setq insPt (vl-catch-all-apply 'vla-get-InsertionPoint (list obj)))
      (if (and (not (vl-catch-all-error-p insPt)) insPt)
        (vlax-safearray->list (vlax-variant-value insPt))
        nil
      )
    )
  )
)

;; Master Transform Engine
(defun _ExecTransform (mode / *error* echo ss i ent obj mid rot vecH vecV pt2 new-obj res)
  (defun *error* (msg)
    (if echo (setvar 'CMDECHO echo))
    (CadSetup:UndoReset)
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (setq echo (getvar 'CMDECHO))
  (setvar 'CMDECHO 0)

  (CadSetup:UndoStart)

  ;; Check pre-selection first, fallback to prompt with locked-layer filter
  (setq ss (ssget "_I" '((0 . "INSERT"))))
  (if (not ss)
    (setq ss (ssget "_:L" '((0 . "INSERT"))))
  )

  (if ss
    (repeat (setq i (sslength ss))
      (setq ent (ssname ss (setq i (1- i)))
            obj (vlax-ename->vla-object ent))
      
      (if (setq mid (_FastMidPt obj))
        (cond
          ;; 90-Degree Clockwise Rotation around center
          ((eq mode 'ROTATE)
           (setq res (vl-catch-all-apply 'vla-rotate (list obj (vlax-3d-point mid) (- (/ pi 2.0)))))
           (if (not (vl-catch-all-error-p res))
             (vla-update obj)
           )
          )

          ;; Flip Horizontal: Mirror across block's local vertical axis (flips along original horizontal)
          ((eq mode 'FLIP_H)
           (setq rot (vl-catch-all-apply 'vla-get-Rotation (list obj)))
           (if (or (vl-catch-all-error-p rot) (null rot))
             (setq rot (cdr (assoc 50 (entget ent))))
           )
           (if (null rot) (setq rot 0.0))

           ;; Vector along block's local vertical axis in WCS
           (setq vecV (vl-catch-all-apply 'trans (list (list (- (sin rot)) (cos rot) 0.0) ent 0 1)))
           (if (or (vl-catch-all-error-p vecV) (null vecV))
             (setq vecV (list (- (sin rot)) (cos rot) 0.0))
           )

           (setq pt2 (mapcar '+ mid (mapcar '(lambda (x) (* x 100.0)) vecV)))
           (setq new-obj (vl-catch-all-apply 'vla-mirror (list obj (vlax-3d-point mid) (vlax-3d-point pt2))))
           (if (not (vl-catch-all-error-p new-obj))
             (progn
               (vla-delete obj)
               (vla-update new-obj)
             )
           )
          )

          ;; Flip Vertical: Mirror across block's local horizontal axis (flips along original vertical)
          ((eq mode 'FLIP_V)
           (setq rot (vl-catch-all-apply 'vla-get-Rotation (list obj)))
           (if (or (vl-catch-all-error-p rot) (null rot))
             (setq rot (cdr (assoc 50 (entget ent))))
           )
           (if (null rot) (setq rot 0.0))

           ;; Vector along block's local horizontal axis in WCS
           (setq vecH (vl-catch-all-apply 'trans (list (list (cos rot) (sin rot) 0.0) ent 0 1)))
           (if (or (vl-catch-all-error-p vecH) (null vecH))
             (setq vecH (list (cos rot) (sin rot) 0.0))
           )

           (setq pt2 (mapcar '+ mid (mapcar '(lambda (x) (* x 100.0)) vecH)))
           (setq new-obj (vl-catch-all-apply 'vla-mirror (list obj (vlax-3d-point mid) (vlax-3d-point pt2))))
           (if (not (vl-catch-all-error-p new-obj))
             (progn
               (vla-delete obj)
               (vla-update new-obj)
             )
           )
          )
        )
      )
    )
  )

  (CadSetup:UndoEnd)
  (setvar 'CMDECHO echo)
  (princ)
)

;; Command Shortcuts (short aliases RH, RV consolidated in 99_Aliases.lsp)
(defun c:RB  () (_ExecTransform 'ROTATE))
(defun c:RBH () (_ExecTransform 'FLIP_H))
(defun c:RBV () (_ExecTransform 'FLIP_V))


;;; --------------------------------------------------------------------------
;;; 2b. RECURSIVE BLOCK EXPLODE (EXPLODE-BLOCKS, XX)
;;; --------------------------------------------------------------------------

;; CadSetup:ExplodeSingleInsert - Attempts to explode one INSERT entity in place.
;; Returns (status children) where status is 'OK or a skip reason symbol.
(defun CadSetup:ExplodeSingleInsert (ent blocks / d obj blkName blkRec layRec cols rows blkDef res sa expEnts lastBefore e)
  (setq d (if ent (entget ent) nil))
  (cond
    ((or (null d) (/= (cdr (assoc 0 d)) "INSERT"))
     (list 'FAILED nil)
    )
    (T
     (setq obj     (vlax-ename->vla-object ent)
           blkName (cdr (assoc 2 d))
           blkRec  (if blkName (tblsearch "BLOCK" blkName) nil)
           layRec  (tblsearch "LAYER" (cdr (assoc 8 d)))
           cols    (cdr (assoc 70 d))
           rows    (cdr (assoc 71 d)))
     (cond
       ((or (and blkRec (= (logand (cdr (assoc 70 blkRec)) 4) 4))
            (and (vlax-property-available-p obj 'IsXref)
                 (= (vla-get-IsXref obj) :vlax-true)))
        (list 'XREF nil)
       )
       ((and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
        (list 'LOCKED nil)
       )
       ((or (and cols (> cols 1)) (and rows (> rows 1)))
        (list 'MINSERT nil)
       )
       ((and blocks blkName
             (not (vl-catch-all-error-p (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks blkName)))))
             (vlax-property-available-p blkDef 'Explodable)
             (= (vla-get-Explodable blkDef) :vlax-false))
        (list 'UNEXPLODABLE nil)
       )
       (T
        (setq res (vl-catch-all-apply 'vla-Explode (list obj)))
        (if (not (vl-catch-all-error-p res))
          (progn
            (setq sa (vlax-variant-value res))
            (if (and (= (type sa) 'SAFEARRAY)
                     (>= (vlax-safearray-get-u-bound sa 1) (vlax-safearray-get-l-bound sa 1)))
              (setq expEnts (mapcar 'vlax-vla-object->ename (vlax-safearray->list sa)))
              (setq expEnts nil)
            )
            (vl-catch-all-apply 'vla-Delete (list obj))
            (if (or (null (entget ent)) (vlax-erased-p obj))
              (list 'OK expEnts)
              (list 'FAILED nil)
            )
          )
          ;; Fallback for blocks ActiveX cannot explode directly (e.g. non-uniform scale)
          (progn
            (setq lastBefore (entlast))
            (vl-cmdf "_.EXPLODE" ent)
            (if (> (getvar 'cmdactive) 0) (vl-cmdf ""))
            (if (or (null (entget ent)) (vlax-erased-p obj))
              (progn
                (setq expEnts nil
                      e (if lastBefore (entnext lastBefore) (entnext)))
                (while e
                  (setq expEnts (cons e expEnts)
                        e (entnext e))
                )
                (list 'OK (reverse expEnts))
              )
              (list 'FAILED nil)
            )
          )
        )
       )
     )
    )
  )
)

;; EXPLODE-BLOCKS (XX) : Recursively explode blocks in selection until no blocks remain
(defun c:EXPLODE-BLOCKS ( / *error* oldCmd oldExpl ss i ent queue nextQueue doc blocks
                            explodedCount levels passExploded res status children child cd
                            skipXref skipLocked skipMinsert skipUnexplodable skipOther
                            skipParts skipStr )
  (defun *error* (msg)
    (if oldExpl (setvar 'explmode oldExpl))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[XX] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd  (getvar 'cmdecho)
        oldExpl (getvar 'explmode))
  (setvar 'cmdecho 0)
  (if oldExpl (setvar 'explmode 1))

  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ "\nSelect blocks to explode until no blocks remain [XX]: ")
      (setq ss (ssget))
    )
  )

  (if ss
    (progn
      (sssetfirst nil nil)
      (setq i 0 queue nil)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (if (= (cdr (assoc 0 (entget ent))) "INSERT")
          (setq queue (cons ent queue))
        )
        (setq i (1+ i))
      )
      (setq queue (reverse queue))

      (if queue
        (progn
          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (setq doc    (vla-get-activedocument (vlax-get-acad-object))
                blocks (vla-get-blocks doc)
                explodedCount 0
                levels 0
                skipXref 0
                skipLocked 0
                skipMinsert 0
                skipUnexplodable 0
                skipOther 0)

          (while queue
            (setq nextQueue nil
                  passExploded 0)
            (foreach ent queue
              (setq res    (CadSetup:ExplodeSingleInsert ent blocks)
                    status (car res))
              (cond
                ((eq status 'OK)
                 (setq explodedCount (1+ explodedCount)
                       passExploded  (1+ passExploded)
                       children      (cadr res))
                 (foreach child children
                   (if (and child (setq cd (entget child)) (= (cdr (assoc 0 cd)) "INSERT"))
                     (setq nextQueue (cons child nextQueue))
                   )
                 )
                )
                ((eq status 'XREF)         (setq skipXref (1+ skipXref)))
                ((eq status 'LOCKED)       (setq skipLocked (1+ skipLocked)))
                ((eq status 'MINSERT)      (setq skipMinsert (1+ skipMinsert)))
                ((eq status 'UNEXPLODABLE) (setq skipUnexplodable (1+ skipUnexplodable)))
                (T                         (setq skipOther (1+ skipOther)))
              )
            )
            (if (> passExploded 0) (setq levels (1+ levels)))
            (setq queue (reverse nextQueue))
          )

          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          (setq skipParts nil)
          (if (> skipXref 0)         (setq skipParts (cons (strcat (itoa skipXref) " Xref") skipParts)))
          (if (> skipLocked 0)       (setq skipParts (cons (strcat (itoa skipLocked) " locked-layer") skipParts)))
          (if (> skipMinsert 0)      (setq skipParts (cons (strcat (itoa skipMinsert) " MINSERT") skipParts)))
          (if (> skipUnexplodable 0) (setq skipParts (cons (strcat (itoa skipUnexplodable) " non-explodable") skipParts)))
          (if (> skipOther 0)        (setq skipParts (cons (strcat (itoa skipOther) " unexplodable") skipParts)))
          (setq skipParts (reverse skipParts)
                skipStr   "")
          (if skipParts
            (progn
              (setq skipStr (car skipParts))
              (foreach part (cdr skipParts)
                (setq skipStr (strcat skipStr ", " part))
              )
              (setq skipStr (strcat " (Skipped: " skipStr ")"))
            )
          )

          (princ (strcat "\n[XX] Exploded " (itoa explodedCount) " block(s) across "
                         (itoa levels) " level(s)." skipStr))
        )
        (princ "\n[XX] No block(s) found in selection.")
      )
    )
    (princ "\n[XX] No objects selected.")
  )

  (if oldExpl (setvar 'explmode oldExpl))
  (setvar 'cmdecho oldCmd)
  (princ)
)

(defun c:EXPLODEBLOCKS () (c:EXPLODE-BLOCKS))


;;; --------------------------------------------------------------------------
;;; 3. STANDARD JOINERY BLOCK PROCEDURAL ENGINE & PALETTE BRIDGE
;;; --------------------------------------------------------------------------

;; CadSetup:EnsureStandardBlock - Generates standard block on layer "0" with BYBLOCK properties
(defun CadSetup:EnsureStandardBlock (blkName / acadApp doc blocks blkObj bData geom entStr p1 p2 r pList closed ptArr polyObj lObj cObj dbPath)
  ;; Ensure Database/Db_Blocks.lsp is loaded in memory
  (if (or (not (boundp 'CadSetup:GetBlockData)) (null *CadSetup-Standard-Blocks-Data*))
    (if (setq dbPath (if (fboundp 'CadSetup:ResolveRepoFile)
                       (CadSetup:ResolveRepoFile "Database" "Db_Blocks.lsp")
                       (findfile "Db_Blocks.lsp")))
      (load dbPath)
    )
  )

  (setq acadApp (vlax-get-acad-object)
        doc     (vla-get-ActiveDocument acadApp)
        blocks  (vla-get-Blocks doc))

  ;; Check if block exists in drawing
  (setq blkObj (vl-catch-all-apply 'vla-Item (list blocks blkName)))
  (if (or (vl-catch-all-error-p blkObj) (null blkObj))
    ;; Block doesn't exist: create it in drawing database
    (setq blkObj (vl-catch-all-apply 'vla-Add (list blocks (vlax-3d-point '(0.0 0.0 0.0)) blkName)))
  )

  (if (and (not (vl-catch-all-error-p blkObj)) blkObj)
    (progn
      ;; Standard block data lookup
      (setq bData (if (boundp 'CadSetup:GetBlockData) (CadSetup:GetBlockData blkName) nil))
      (if (and bData (setq geom (nth 6 bData)))
        (progn
          ;; Self-healing: If block has 0 entities or fewer than defined, clear and re-populate!
          (if (< (vla-get-Count blkObj) (length geom))
            (progn
              ;; Clear any stale or corrupt entities from earlier runs
              (vlax-for ent blkObj
                (vl-catch-all-apply 'vla-Delete (list ent))
              )

              (foreach elem geom
                (setq entStr (strcase (vl-princ-to-string (car elem))))
                (cond
                  ;; Line primitive
                  ((wcmatch entStr "*LINE*")
                   (setq p1 (cadr elem)
                         p2 (caddr elem))
                   (setq lObj (vl-catch-all-apply 'vla-AddLine
                                (list blkObj
                                      (vlax-3d-point (list (float (car p1)) (float (cadr p1)) 0.0))
                                      (vlax-3d-point (list (float (car p2)) (float (cadr p2)) 0.0)))))
                   (if (and (not (vl-catch-all-error-p lObj)) lObj)
                     (progn
                       (vla-put-Layer lObj "0")
                       (vla-put-Color lObj 0) ; BYBLOCK
                     )
                   )
                  )

                  ;; Circle primitive
                  ((wcmatch entStr "*CIRC*")
                   (setq p1 (cadr elem)
                         r  (caddr elem))
                   (setq cObj (vl-catch-all-apply 'vla-AddCircle
                                (list blkObj
                                      (vlax-3d-point (list (float (car p1)) (float (cadr p1)) 0.0))
                                      (float r))))
                   (if (and (not (vl-catch-all-error-p cObj)) cObj)
                     (progn
                       (vla-put-Layer cObj "0")
                       (vla-put-Color cObj 0) ; BYBLOCK
                     )
                   )
                  )

                  ;; Rectangle primitive
                  ((wcmatch entStr "*RECT*")
                   (setq p1 (cadr elem)
                         p2 (caddr elem))
                   (setq ptArr (vlax-make-safearray vlax-vbDouble '(0 . 7)))
                   (vlax-safearray-fill ptArr
                     (list (float (car p1)) (float (cadr p1))
                           (float (car p2)) (float (cadr p1))
                           (float (car p2)) (float (cadr p2))
                           (float (car p1)) (float (cadr p2))))
                   (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline (list blkObj ptArr)))
                   (if (vl-catch-all-error-p polyObj)
                     (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline
                                     (list blkObj (vlax-make-variant ptArr (logior vlax-vbarray vlax-vbDouble))))))
                   (if (and (not (vl-catch-all-error-p polyObj)) polyObj)
                     (progn
                       (vla-put-Closed polyObj :vlax-true)
                       (vla-put-Layer polyObj "0")
                       (vla-put-Color polyObj 0) ; BYBLOCK
                     )
                   )
                  )

                  ;; Closed or open polygon primitive
                  ((wcmatch entStr "*POLY*")
                   (setq pList  (cadr elem)
                         closed (caddr elem))
                   (setq ptArr (vlax-make-safearray vlax-vbDouble (cons 0 (1- (* (length pList) 2)))))
                   (vlax-safearray-fill ptArr (mapcar 'float (apply 'append pList)))
                   (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline (list blkObj ptArr)))
                   (if (vl-catch-all-error-p polyObj)
                     (setq polyObj (vl-catch-all-apply 'vla-AddLightWeightPolyline
                                     (list blkObj (vlax-make-variant ptArr (logior vlax-vbarray vlax-vbDouble))))))
                   (if (and (not (vl-catch-all-error-p polyObj)) polyObj)
                     (progn
                       (if closed (vla-put-Closed polyObj :vlax-true))
                       (vla-put-Layer polyObj "0")
                       (vla-put-Color polyObj 0) ; BYBLOCK
                     )
                   )
                  )
                )
              )
              (if *CadSetup-Debug*
                (princ (strcat "\n[BL Debug] Populated " (itoa (vla-get-Count blkObj)) " entities in \"" blkName "\"."))
              )
            )
          )
        )
      )
      T
    )
    nil
  )
)

;; CadSetup:InsertBlockInteractive - Interactive placement loop with auto-layer & undo wrapping
(defun CadSetup:InsertBlockInteractive (blkName targetLayer scaleVal rotVal continuousMode smartLayerMode /
                                        *error* oldEcho oldLayer pt loop acadApp acadDoc ms insPt blkRef)
  (defun *error* (msg)
    (if oldEcho  (setvar "CMDECHO" oldEcho))
    (if oldLayer (setvar "CLAYER" oldLayer))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[BL] Error: " msg))
    )
    (princ)
  )

  (setq oldEcho  (getvar "CMDECHO")
        oldLayer (getvar "CLAYER"))
  (setvar "CMDECHO" 0)

  ;; 1. Ensure standard block exists and has geometry in the drawing database (with self-healing)
  (if (boundp 'CadSetup:EnsureStandardBlock)
    (CadSetup:EnsureStandardBlock blkName)
  )

  ;; 2. Ensure target layer exists in drawing if smartLayerMode is active
  (if (and smartLayerMode targetLayer (/= targetLayer "") (/= targetLayer "0"))
    (progn
      (if (boundp 'CadSetup:EnsureLayerFromDb)
        (CadSetup:EnsureLayerFromDb targetLayer)
      )
      (CadSetup:SetCurrentLayerSafe targetLayer)
      (princ (strcat "\n[BL] Target layer: " targetLayer))
    )
  )

  (princ (strcat "\n[BL] Inserting \"" blkName "\" (Scale: " (rtos scaleVal 2 2) ", Rot: " (rtos rotVal 2 1) " deg)..."))
  (if continuousMode
    (princ "\n[BL] Continuous mode active: Click points to place components, press Enter or Esc to finish.")
  )

  (setq acadApp (vlax-get-acad-object)
        acadDoc (vla-get-ActiveDocument acadApp)
        ms      (vla-get-ModelSpace acadDoc))

  (setq loop T)
  (while loop
    (setq pt (getpoint (if continuousMode "\nSpecify insertion point [or Enter to finish]: " "\nSpecify insertion point: ")))
    (if pt
      (progn
        (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
        
        ;; Insert using ActiveX for rock-solid reliability across all UCS, units, and OSNAP
        (setq insPt (vlax-3d-point (trans pt 1 0))) ; Transform picked point from Current UCS to WCS
        (setq blkRef (vl-catch-all-apply 'vla-InsertBlock
                       (list ms insPt blkName (float scaleVal) (float scaleVal) (float scaleVal)
                             (* (float rotVal) (/ pi 180.0)))))
        
        (if (and (not (vl-catch-all-error-p blkRef)) blkRef)
          (progn
            (if (and smartLayerMode targetLayer (/= targetLayer "") (/= targetLayer "0"))
              (vla-put-Layer blkRef targetLayer)
            )
            (vla-Update blkRef)
            ;; Highlight placed entity for immediate visual confirmation
            (vl-catch-all-apply 'redraw (list (vlax-vla-object->ename blkRef) 3))
            (princ (strcat "\n[BL] Placed \"" blkName "\" on layer [" (vla-get-Layer blkRef) "]."))
          )
          ;; Fallback to native command if COM had any issue
          (progn
            (setvar "CMDECHO" 1)
            (command "._-insert" blkName "_non" pt scaleVal scaleVal rotVal)
            (setvar "CMDECHO" 0)
            (princ (strcat "\n[BL] Placed \"" blkName "\" via command."))
          )
        )

        (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
        (if (not continuousMode)
          (setq loop nil)
        )
      )
      (setq loop nil)
    )
  )

  ;; Restore original layer & echo
  (setvar "CLAYER" oldLayer)
  (setvar "CMDECHO" oldEcho)
  (princ (strcat "\n[BL] Finished insertion. Restored active layer to " oldLayer "."))
  (princ)
)


;; CadSetup:OpenBlockPalette - Invokes UI/BLOCK-PALETTE-CTRL.lsp and inserts chosen block
(defun CadSetup:OpenBlockPalette ( / res )
  (if (fboundp 'CadSetup:ShowBlockPaletteDialog)
    (if (setq res (CadSetup:ShowBlockPaletteDialog))
      (CadSetup:InsertBlockInteractive
        (nth 0 res)
        (nth 1 res)
        (nth 2 res)
        (nth 3 res)
        (nth 4 res)
        (nth 5 res)
      )
    )
    (princ "\n[BL] Block Palette UI controller not loaded.")
  )
  (princ)
)

(defun c:BLOCK-PALETTE () (CadSetup:OpenBlockPalette))

(if *CadSetup-Debug*
  (princ "\n[03_Blocks.lsp] BlockInPlace engine (BIP, DB, GB, DSL), UB, GIS/GUN, IB, transforms (RB, RBH, RBV), EXPLODE-BLOCKS & Joinery Palette bridge loaded.")
)
(princ)
