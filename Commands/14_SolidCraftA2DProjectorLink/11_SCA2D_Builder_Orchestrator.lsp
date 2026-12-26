;;; ============================================================================
;;; 11_SCA2D_Builder_Orchestrator.lsp - Incremental S2B & Clean S2BR Builder
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 5 - 10_Auto2DProjector-Parity + View DAG Selective Builder
;;; Commands : SC2D-BUILD (Alias: S2B), SC2D-REBUILD (Alias: S2BR)
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-BUILD-LOCKED-LAYERS*)) (setq *SCA2D-BUILD-LOCKED-LAYERS* nil))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: LOCKED-LAYER GUARD (10_Auto2DProjector/12d PARITY)
;;; ----------------------------------------------------------------------------

(defun scbuild:unlock-all-layers (docOrNil / locked layObj layRec lName lEnt ed flg)
  (setq locked nil)
  (if (and docOrNil (= (type docOrNil) 'VLA-OBJECT))
    (vl-catch-all-apply
      (function (lambda ()
        (vlax-for layObj (vla-get-Layers docOrNil)
          (if (= (vla-get-Lock layObj) :vlax-true)
            (progn
              (setq locked (cons (vla-get-Name layObj) locked))
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
            )
          )
        )
      )))
    (progn
      (setq layRec (tblnext "LAYER" T))
      (while layRec
        (setq lName (cdr (assoc 2 layRec))
              flg   (cdr (assoc 70 layRec)))
        (if (and lName (numberp flg) (= (logand flg 4) 4)
                 (setq lEnt (tblobjname "LAYER" lName))
                 (setq ed (entget lEnt)))
          (progn
            (setq locked (cons lName locked))
            (entmod (subst (cons 70 (- flg 4)) (assoc 70 ed) ed))
          )
        )
        (setq layRec (tblnext "LAYER"))
      )
    )
  )
  (reverse locked)
)

(defun scbuild:restore-layer-locks (docOrNil lockedNames / lName layObj lEnt ed flg)
  (if lockedNames
    (if (and docOrNil (= (type docOrNil) 'VLA-OBJECT))
      (foreach lName lockedNames
        (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers docOrNil) lName)))
        (if (and layObj (not (vl-catch-all-error-p layObj)))
          (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
        )
      )
      (foreach lName lockedNames
        (if (and (setq lEnt (tblobjname "LAYER" lName))
                 (setq ed (entget lEnt))
                 (numberp (setq flg (cdr (assoc 70 ed))))
                 (= (logand flg 4) 0))
          (entmod (subst (cons 70 (+ flg 4)) (assoc 70 ed) ed))
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: LIVE-CENTER PRESERVATION & PER-VIEW DAG FINGERPRINTING
;;; ----------------------------------------------------------------------------

;; Read live Model Space center of a previously built view frame (preserves manual MOVEs!)
(defun scbuild:read-view-live-center (ownerHandle viewCode fallbackPt /
                                      vpLay ss i ent obj xr bb p1 p2 found)
  (setq vpLay (sca2d:layer-name "VPFRAME")
        ss    (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 vpLay)))
        found nil)
  (if (and ss (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (and (< i (sslength ss)) (null found))
        (setq ent (ssname ss i)
              obj (vlax-ename->vla-object ent)
              xr  (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_META"))
        (if (and (listp xr) (>= (length xr) 2)
                 (= (strcase (nth 0 xr)) (strcase ownerHandle))
                 (= (strcase (nth 1 xr)) (strcase viewCode)))
          (progn
            (setq bb (sca2d:obj-bbox obj))
            (if (and bb (listp (car bb)) (listp (cadr bb)))
              (setq p1 (car bb) p2 (cadr bb)
                    found (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))) 0.0))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (if found found fallbackPt)
)

;; Compute per-view deterministic fingerprint combining:
;;   designHash + Card2 row + Card3 hash + Card4 hash + Card5 effective rules for this view
(defun scbuild:view-fingerprint (designHash viewRow card3Hash card4Hash effTreeRows /
                                 vCode treeSig r hList)
  (setq vCode   (strcase (vl-princ-to-string (cdr (assoc 'code viewRow))))
        treeSig "")
  (foreach r effTreeRows
    (setq hList (cdr (assoc 'eff-hide-list r)))
    (if (or (= (cdr (assoc 'eff-vis r)) "OFF")
            (/= (cdr (assoc 'eff-mode r)) "NORMAL")
            (< (cdr (assoc 'eff-opac r)) 100)
            (member vCode hList)
            (member "ALL" hList))
      (setq treeSig (strcat treeSig "|" (cdr (assoc 'path r)) ":"
                            (cdr (assoc 'eff-vis r)) ":" (cdr (assoc 'eff-mode r)) ":"
                            (itoa (cdr (assoc 'eff-opac r)))))
    )
  )
  (sca2d:str-hash
    (strcat (if designHash designHash "") "|"
            (sca2d:row-fingerprint viewRow) "|"
            card3Hash "|" card4Hash "|" treeSig))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: CORE BUILD PIPELINE (INCREMENTAL S2B & FULL CLEAN S2BR)
;;; ----------------------------------------------------------------------------

(defun scbuild:resolve-view-dir (vwRow / lbl kind)
  (setq lbl  (strcase (vl-princ-to-string (cdr (assoc 'label vwRow))))
        kind (strcase (vl-princ-to-string (cdr (assoc 'kind vwRow)))))
  (cond
    ((wcmatch lbl "*TOP*,*PLAN*,*CEILING*") '(0.0 0.0 1.0))
    ((wcmatch lbl "*BOTTOM*")               '(0.0 0.0 -1.0))
    ((wcmatch lbl "*RIGHT*")                '(1.0 0.0 0.0))
    ((wcmatch lbl "*LEFT*")                 '(-1.0 0.0 0.0))
    ((wcmatch lbl "*BACK*")                 '(0.0 1.0 0.0))
    ((or (= kind "ISO") (wcmatch lbl "*ISO*,*3D*")) '(1.0 -1.0 0.8))
    (T '(0.0 -1.0 0.0))
  )
)

(defun scbuild:build-assembly (doc mspace ownerHandle forceRebuildP /
                               ir c1Kv c3Kv c4Kv effTree blkEn blkObj bb minP maxP
                               origin3d spanX spanY spanZ gridOriginXr gridOrigin
                               gridMode posMap orderedViews linkRec bundlePath drawId designHash
                               c3Hash c4Hash prevFpXr prevFpMap dirtySeed dirtySet
                               newFpPairs vw code kind active curFp prevFp msPt
                               colRes normS refS vDir projRes builtBlocks parentBlocks
                               secGizmos gMatch secSpec dockPt builtCnt skippedCnt)
  (setq ir      (sca2d:ui-read-live-cards ownerHandle)
        c1Kv    (cdr (assoc 'card1-kv ir))
        c3Kv    (cdr (assoc 'card3-kv ir))
        c4Kv    (cdr (assoc 'card4-kv ir))
        effTree (sca2d:tree-resolve-effective (cdr (assoc 'card5-rows ir)))
        blkEn   (handent ownerHandle)
        blkObj  (if blkEn (vlax-ename->vla-object blkEn) nil)
        builtCnt 0 skippedCnt 0)

  (if (null blkObj)
    (progn
      (princ (strcat "\n[SC2D-BUILD WARN] Source 3D block handle [" ownerHandle "] not found — skipping."))
      (list 0 0)
    )
    (progn
      ;; Push scoped settings from Cards 1, 3, and 4
      (sca2d:cfg-push (sca2d:merge-cfg (sca2d:merge-cfg c1Kv c3Kv) c4Kv))
      (scproj:ensure-role-layers doc)
      (scproj:sync-card3-layers doc (cdr (assoc 'card3-rows ir)) (= (sca2d:cfg 'overwrite-layers) 1))
      (sca2d:tree-apply-3d-preview doc ownerHandle)

      (setq bb       (sca2d:obj-bbox blkObj)
            minP     (if bb (car bb) '(0.0 0.0 0.0))
            maxP     (if bb (cadr bb) '(1000.0 1000.0 1000.0))
            origin3d (scmath:v* (scmath:v+ minP maxP) 0.5)
            spanX    (max 100.0 (- (car maxP) (car minP)))
            spanY    (max 100.0 (- (cadr maxP) (cadr minP)))
            spanZ    (max 100.0 (- (caddr maxP) (caddr minP)))
            gridOriginXr (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_GRID_ORIGIN") nil)
            gridOrigin   (if (and (listp gridOriginXr) (>= (length gridOriginXr) 2))
                           (list (atof (nth 0 gridOriginXr)) (atof (nth 1 gridOriginXr)) 0.0)
                           (list (car minP) (- (cadr minP) (* (sca2d:cfg 'ms-grid-gap) (max spanX spanY))) 0.0))
            gridMode (strcase (vl-princ-to-string (sca2d:cfg 'grid-mode)))
            posMap   (if (= gridMode "ORTHO_ALIGNED")
                       (sclayout:compute-ortho-elev-grid gridOrigin spanX spanY spanZ
                         (cdr (assoc 'card2-rows ir)) (sca2d:cfg 'ms-grid-gap))
                       (sclayout:compute-sheet-row-grid gridOrigin spanX spanY spanZ
                         (cdr (assoc 'card1-rows ir)) (cdr (assoc 'card2-rows ir)) (sca2d:cfg 'ms-grid-gap)))
            ;; Topological DAG order: BASE -> PROJ/SEC -> DET
            orderedViews (scmath:dag-toposort (cdr (assoc 'card2-rows ir)))
            linkRec    (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_LINK") nil)
            bundlePath (if (and (listp linkRec) (nth 2 linkRec)) (nth 2 linkRec) "")
            drawId     (if (and (listp linkRec) (nth 3 linkRec)) (nth 3 linkRec) "AUTO")
            designHash (if (and (listp linkRec) (nth 4 linkRec)) (nth 4 linkRec) "CAD")
            c3Hash     (sca2d:pack-row-hashes 'sc-mat (cdr (assoc 'card3-rows ir)))
            c4Hash     (sca2d:row-fingerprint c4Kv)
            prevFpXr   (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_VIEW_FP") nil)
            prevFpMap  (sca2d:unpack-row-hashes (if (and (listp prevFpXr) (car prevFpXr)) (car prevFpXr) ""))
            dirtySeed  nil
            newFpPairs nil)

      ;; 1. Compute fingerprints & propagate dirty flags through View DAG
      (foreach vw orderedViews
        (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              curFp  (scbuild:view-fingerprint designHash vw c3Hash c4Hash effTree)
              prevFp (cdr (assoc code prevFpMap))
              newFpPairs (cons (strcat code "=" curFp) newFpPairs))
        (if (or forceRebuildP (null prevFp) (/= curFp prevFp))
          (setq dirtySeed (cons code dirtySeed))
        )
      )
      (setq dirtySet (if forceRebuildP
                       (mapcar '(lambda (v) (strcase (vl-princ-to-string (cdr (assoc 'code v))))) orderedViews)
                       (scmath:dag-dirty-propagate orderedViews dirtySeed))
            secGizmos   (sca2d:gizmos-collect ownerHandle "SEC")
            builtBlocks nil)

      ;; 2. Build each dirty active view in DAG topological order
      (foreach vw orderedViews
        (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind   (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              active (cdr (assoc 'active vw)))
        (if (= active 1)
          (if (not (member code dirtySet))
            (setq skippedCnt (1+ skippedCnt))
            (progn
              (setq msPt (scbuild:read-view-live-center ownerHandle code
                           (if (cdr (assoc code posMap)) (cdr (assoc code posMap)) gridOrigin)))
              (cond
                ;; Section View (Planar ACIS slice + background SOLPROF)
                ((wcmatch kind "SEC_*")
                 (setq gMatch  (car (vl-remove-if-not '(lambda (g) (= (strcase (cdr (assoc 'code (cdr (assoc 'meta g))))) code)) secGizmos))
                       secSpec (if gMatch
                                 (list (cons 'axis 'GIZMO) (cons 'gizmo-obj (cdr (assoc 'obj gMatch))) (cons 'flip nil))
                                 (list (cons 'axis 'X) (cons 'coord (car origin3d)) (cons 'flip nil)))
                       colRes  (scproj:collect-solids-for-view doc mspace blkObj effTree code)
                       normS   (nth 0 colRes)
                       projRes (scproj:build-section-view doc mspace normS secSpec origin3d msPt
                                 (= (cdr (assoc 'hidden vw)) 1) "ANSI31" 1.8))
                 (if (and (listp (nth 1 projRes)) (car (nth 1 projRes)))
                   (setq builtBlocks (cons (cons code (list (car (nth 1 projRes)))) builtBlocks))
                 )
                 (scproj:write-view-frame doc mspace ownerHandle code kind
                   (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) origin3d msPt (* 0.55 spanX) (* 0.55 spanZ))
                 (setq builtCnt (1+ builtCnt))
                )
                ;; Detail View (XCLIP clone of parent view)
                ((wcmatch kind "DET_*")
                 (setq parentBlocks (cdr (assoc (strcase (vl-princ-to-string (cdr (assoc 'parent vw)))) builtBlocks)))
                 (if parentBlocks
                   (scproj:build-detail-view doc mspace parentBlocks
                     (if (cdr (assoc (strcase (vl-princ-to-string (cdr (assoc 'parent vw)))) posMap))
                       (cdr (assoc (strcase (vl-princ-to-string (cdr (assoc 'parent vw)))) posMap))
                       msPt)
                     msPt (= kind "DET_CIR") (* 0.20 spanX) (* 0.20 spanY) (cdr (assoc 'label vw)))
                 )
                 (scproj:write-view-frame doc mspace ownerHandle code kind
                   (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) origin3d msPt (* 0.22 spanX) (* 0.22 spanY))
                 (setq builtCnt (1+ builtCnt))
                )
                ;; Base / Ortho / Iso View (Native SOLPROF + REF + ElevFill)
                (T
                 (setq vDir    (scbuild:resolve-view-dir vw)
                       colRes  (scproj:collect-solids-for-view doc mspace blkObj effTree code)
                       normS   (nth 0 colRes)
                       refS    (nth 1 colRes)
                       projRes (scproj:run-solprof-view doc mspace normS vDir origin3d msPt
                                 (= (cdr (assoc 'hidden vw)) 1)
                                 (sca2d:layer-name "VISIBLE")
                                 (sca2d:layer-name "HIDDEN")))
                 (if refS
                   (scproj:run-solprof-view doc mspace refS vDir origin3d msPt nil
                     (sca2d:layer-name "REF") (sca2d:layer-name "HIDDEN"))
                 )
                 (if (= (cdr (assoc 'elev-fill vw)) 1)
                   (scproj:build-elev-fills mspace normS vDir origin3d msPt
                     (sca2d:cfg 'elev-fill-mode) (sca2d:layer-name "ELEVATION"))
                 )
                 (if (car projRes)
                   (setq builtBlocks (cons (cons code (list (car projRes))) builtBlocks))
                 )
                 (scproj:write-view-frame doc mspace ownerHandle code kind
                   (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) origin3d msPt (* 0.55 spanX) (* 0.55 spanZ))
                 (setq builtCnt (1+ builtCnt))
                )
              )
            )
          )
        )
      )

      ;; 3. Place Card 5-filtered native BOM & Revision AcDbTables at primary sheet dock
      (setq dockPt (if (cdr (assoc "DOCK_SHT_01" posMap)) (cdr (assoc "DOCK_SHT_01" posMap)) (list (+ (car gridOrigin) spanX) (cadr gridOrigin) 0.0)))
      (if (= (sca2d:cfg 'enable-bom-table) 1)
        (scanno:build-bom-table doc dockPt 35.0 effTree)
      )
      (if (= (sca2d:cfg 'enable-rev-table) 1)
        (scanno:build-rev-table doc (list (car dockPt) (- (cadr dockPt) (* 0.7 spanY)) 0.0) 35.0 (cdr (assoc 'card1-rows ir)))
      )

      ;; 4. Opt-In Paper Space Layouts (only when CREATE_2D_SHEETS = T in Card 4!)
      (if (= (sca2d:cfg 'create-2d-sheets) 1)
        (sclayout:build-paper-sheets doc (cdr (assoc 'card1-rows ir)) (cdr (assoc 'card2-rows ir)) posMap)
      )

      ;; Save updated view fingerprints for next incremental S2B
      (if (fboundp 'CadSetup:ScA2dWriteXrec)
        (CadSetup:ScA2dWriteXrec ownerHandle "SCA2D_VIEW_FP" (list (sca2d:str-join ";" (reverse newFpPairs))))
      )
      (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
      (sca2d:cfg-pop)
      (list builtCnt skippedCnt)
    )
  )
)

(defun scbuild:run-all (forceRebuildP / *error* doc mspace cards it own res totBuilt totSkip)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        totBuilt 0 totSkip 0)
  (defun *error* (msg)
    (scbuild:restore-layer-locks doc *SCA2D-BUILD-LOCKED-LAYERS*)
    (setq *SCA2D-BUILD-LOCKED-LAYERS* nil)
    (sca2d:recover-session T)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-BUILD Error]: " msg))
    )
    (princ)
  )

  (sca2d:recover-session T)
  (setq cards (sca2d:cards-collect nil "CARD1"))
  (if (null cards)
    (princ "\n[SC2D-BUILD] No staged SCA2D assemblies found. Run S2S first.")
    (progn
      (sca2d:sysvar-snapshot-save)
      (setq *SCA2D-BUILD-LOCKED-LAYERS* (scbuild:unlock-all-layers doc))
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setvar "CMDECHO" 0) (setvar "OSMODE" 0) (setvar "CTAB" "Model")
      (foreach it cards
        (setq own      (cdr (assoc 'owner (cdr (assoc 'meta it))))
              res      (scbuild:build-assembly doc mspace own forceRebuildP)
              totBuilt (+ totBuilt (nth 0 res))
              totSkip  (+ totSkip  (nth 1 res)))
      )
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (scbuild:restore-layer-locks doc *SCA2D-BUILD-LOCKED-LAYERS*)
      (setq *SCA2D-BUILD-LOCKED-LAYERS* nil)
      (sca2d:sysvar-snapshot-restore)
      (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
      (princ (strcat "\n[" (if forceRebuildP "SC2D-REBUILD" "SC2D-BUILD") " DONE] Built "
                     (itoa totBuilt) " view(s), skipped " (itoa totSkip) " unchanged view(s) across "
                     (itoa (length cards)) " assembly(s)."))
    )
  )
  (princ)
)

(defun c:SC2D-BUILD   () (scbuild:run-all nil))
(defun c:SC2D-REBUILD () (scbuild:run-all T))

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/11_SCA2D_Builder_Orchestrator.lsp] Incremental S2B/S2BR Builder loaded.")
)
(princ)
