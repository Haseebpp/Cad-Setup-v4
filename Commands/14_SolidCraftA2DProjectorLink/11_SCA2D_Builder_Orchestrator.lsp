;;; ============================================================================
;;; 11_SCA2D_Builder_Orchestrator.lsp - Incremental S2B & Clean S2BR Builder
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 5 - Industrial DAG Selective Builder, Zone Cleaner & Telemetry
;;; Commands : SC2D-BUILD (Alias: S2B), SC2D-REBUILD (Alias: S2BR)
;;; Fixes    :
;;;   - Merged Card 1 + Card 3 + Card 4 KV push (zero cross-card clobber!)
;;;   - 3D Origin Guard + 2-way Gizmo -> Card 2 sync before DAG evaluation
;;;   - Complete DAG fingerprint including 3D gizmo transform + Cards 1/3/4/5 + rev
;;;   - Zone-scoped clean-before-rebuild (protects user copies dragged outside GRID_2D!)
;;;   - Named view block packaging + Phase D2 Card 3 R2L + .NET Region-to-Hatch!
;;;   - Wired AUTOKDE/HYBRID math (PCA, Symmetry, Material KDE, DBSCAN)
;;;   - Wired drawing.scene annotations, styled auto-dims, Titles, Cutlines, Real BOM
;;;   - LAYOUTREGENCTL=2, NOMUTT=1, per-assembly vl-catch-all-apply & CSV telemetry
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-BUILD-LOCKED-LAYERS*)) (setq *SCA2D-BUILD-LOCKED-LAYERS* nil))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: LOCKED-LAYER GUARD & ZONE-SCOPED CLEAN-BEFORE-REBUILD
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
        (if (sca2d:live-vla-p layObj)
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

;; Delete ONLY owned 2D entities belonging to dirty/obsolete viewCodes INSIDE GRID_2D!
;; Copies the user manually dragged outside GRID_2D are 100% untouched!
(defun scbuild:clean-dirty-entities-in-zone (ownerHandle dirtyCodes activeCodes zoneBox /
                                             ss i ent obj xr own vc role bb ctr
                                             dirtyU activeU delCnt)
  (setq ss      (ssget "_X" '((410 . "Model")))
        dirtyU  (mapcar 'strcase dirtyCodes)
        activeU (mapcar 'strcase activeCodes)
        delCnt  0)
  (if (and ss (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_TAG"))
            (if (and (listp xr) (>= (length xr) 3))
              (progn
                (setq own  (nth 0 xr)
                      vc   (strcase (nth 1 xr))
                      role (strcase (nth 2 xr)))
                (if (and (= own ownerHandle)
                         (or (member vc dirtyU)
                             (= vc "BOM")
                             (= vc "REV")
                             (= vc "DOCK")
                             (= role "GRID_GUIDE")
                             (not (member vc activeU))))
                  (progn
                    ;; Check zone fence: if zoneBox exists, ONLY delete entities inside GRID_2D!
                    (setq bb  (sca2d:obj-bbox obj)
                          ctr (if bb (scmath:v* (scmath:v+ (car bb) (cadr bb)) 0.5) nil))
                    (if (or (null zoneBox) (null ctr) (sca2d:point-in-zone-p ctr zoneBox 80.0))
                      (if (sca2d:safe-delete obj) (setq delCnt (1+ delCnt)))
                    )
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  delCnt
)

;; Collect existing live named blocks for unchanged (cached) views so Details can still clone them!
(defun scbuild:collect-existing-view-blocks (ownerHandle zoneBox / ss i ent obj xr vc role bb ctr out pair)
  (setq ss  (ssget "_X" '((0 . "INSERT") (410 . "Model")))
        out nil)
  (if (and ss (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_TAG"))
            (if (and (listp xr) (>= (length xr) 3) (= (nth 0 xr) ownerHandle))
              (progn
                (setq vc   (strcase (nth 1 xr))
                      role (strcase (nth 2 xr))
                      bb   (sca2d:obj-bbox obj)
                      ctr  (if bb (scmath:v* (scmath:v+ (car bb) (cadr bb)) 0.5) nil))
                (if (and (member role '("VISIBLE" "HIDDEN" "SECTION" "ELEVATION" "REF"))
                         (or (null zoneBox) (null ctr) (sca2d:point-in-zone-p ctr zoneBox 80.0)))
                  (if (setq pair (assoc vc out))
                    (setq out (subst (cons vc (cons obj (cdr pair))) pair out))
                    (setq out (cons (cons vc (list obj)) out))
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  out
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: LIVE-CENTER PRESERVATION & COMPLETE DAG FINGERPRINTING
;;; ----------------------------------------------------------------------------

(defun scbuild:read-view-live-center (ownerHandle viewCode zoneBox fallbackPt /
                                      vpLay ss i ent obj xr bb p1 p2 ctr found)
  (setq vpLay (sca2d:layer-name "VPFRAME")
        ss    (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 vpLay)))
        found nil)
  (if (and ss (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (and (< i (sslength ss)) (null found))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_META"))
            (if (and (listp xr) (>= (length xr) 2)
                     (= (strcase (nth 0 xr)) (strcase ownerHandle))
                     (= (strcase (nth 1 xr)) (strcase viewCode)))
              (progn
                (setq bb (sca2d:obj-bbox obj))
                (if (and bb (listp (car bb)) (listp (cadr bb)))
                  (progn
                    (setq p1  (car bb) p2 (cadr bb)
                          ctr (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))) 0.0))
                    (if (or (null zoneBox) (sca2d:point-in-zone-p ctr zoneBox 80.0))
                      (setq found ctr)
                    )
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (if found found fallbackPt)
)

;; Complete deterministic per-view GEOMETRY fingerprint:
;;   designHash + card1Hash + viewRow + gizmoTransformSig + card4Hash + Card 5 rules
;;   NOTE: Card 3 (Materials/Hatches) is intentionally DECOUPLED from geometry projection
;;   so editing layers/hatches in Card 3 or S2M updates ALL cached views IN-PLACE (<0.5s)
;;   with ZERO SOLPROF re-projection (100% legacy A2S->A2B speed parity!).
(defun scbuild:view-fingerprint (designHash card1Hash viewRow gizmoSig card3Hash card4Hash effTreeRows /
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
            (if card1Hash card1Hash "") "|"
            (sca2d:row-fingerprint viewRow) "|"
            (if gizmoSig gizmoSig "NO_GIZMO") "|"
            (if card4Hash card4Hash "") "|" treeSig))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: CORE BUILD PIPELINE (INCREMENTAL S2B & CLEAN S2BR)
;;; ----------------------------------------------------------------------------

(defun scbuild:resolve-view-dir-live (vwRow gizmoObjOrNil pcaHeroOrNil / xf zAx kind)
  (setq kind (strcase (vl-princ-to-string (cdr (assoc 'kind vwRow)))))
  (cond
    ;; Prefer live 3D view gizmo orientation if present & not default-flat!
    ((and (sca2d:live-vla-p gizmoObjOrNil)
          (setq xf (sca2d:read-blk-transform gizmoObjOrNil))
          (setq zAx (cdr (assoc 'z-ax xf))))
     (scmath:vnorm zAx)
    )
    ((and (= kind "ISO") pcaHeroOrNil)
     pcaHeroOrNil
    )
    (T (sca2d:resolve-view-vdir vwRow))
  )
)

;; Translation-invariant gizmo transform signature (relP0 = p0 - origin3d)
;; so S2O origin shifting produces 100% cache hits on subsequent S2B!
(defun scbuild:gizmo-rel-sig (gizmoObj origin3d / xf p0 rel xAx zAx sx sy)
  (if (and (sca2d:live-vla-p gizmoObj) (setq xf (sca2d:read-blk-transform gizmoObj)))
    (progn
      (setq p0  (cdr (assoc 'p0 xf))
            rel (if (and p0 origin3d) (scmath:v- p0 origin3d) '(0.0 0.0 0.0))
            xAx (cdr (assoc 'x-ax xf))
            zAx (cdr (assoc 'z-ax xf))
            sx  (cdr (assoc 'sx xf))
            sy  (cdr (assoc 'sy xf)))
      (strcat (rtos (car rel) 2 1) "," (rtos (cadr rel) 2 1) "," (rtos (caddr rel) 2 1) "|"
              (rtos (car zAx) 2 3) "," (rtos (cadr zAx) 2 3) "," (rtos (caddr zAx) 2 3) "|"
              (rtos (car xAx) 2 3) "," (rtos (cadr xAx) 2 3) "," (rtos (caddr xAx) 2 3) "|"
              (rtos sx 2 2) "x" (rtos sy 2 2))
    )
    "NO_GIZMO"
  )
)

;; Merge hidden SCA2D_SC_VIEWMAP metadata (sc-id, sc-sheet-id, place-x/y, extra-spec, hide-bodies)
;; into live Card 2 rows so S2B maps every view, dim & detail 1-to-1 with SolidCraft!
(defun scbuild:enrich-views-with-scmap (card2Rows scViewMap / out row code vm)
  (setq out nil)
  (foreach row card2Rows
    (setq code (strcase (vl-princ-to-string (cdr (assoc 'code row))))
          vm   (if scViewMap (cdr (assoc code scViewMap)) nil))
    (if vm
      (setq row (append row
                  (vl-remove-if '(lambda (p) (assoc (car p) row)) vm)))
    )
    (setq out (cons row out))
  )
  (reverse out)
)

;; Read cached view sizes from live SCA2D_VIEW_META frames inside GRID_2D -> ((code . (w h)) ...)
(defun scbuild:read-cached-view-sizes (ownerHandle zoneBox / vpLay ss i ent obj xr vc bb ctr out)
  (setq vpLay (sca2d:layer-name "VPFRAME")
        ss    (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 vpLay)))
        out   nil)
  (if (and ss ownerHandle (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_META"))
            (if (and (listp xr) (>= (length xr) 11)
                     (= (strcase (nth 0 xr)) (strcase ownerHandle)))
              (progn
                (setq vc  (strcase (nth 1 xr))
                      ctr (list (atof (nth 7 xr)) (atof (nth 8 xr)) 0.0))
                (if (or (null zoneBox) (sca2d:point-in-zone-p ctr zoneBox 120.0))
                  (setq out (cons (cons vc (list (/ (atof (nth 9 xr)) 1.1) (/ (atof (nth 10 xr)) 1.1))) out))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  out
)

;; Read cached parent view metadata (origin3d/msPt/w/h) for unchanged parent views when child Detail rebuilds
(defun scbuild:read-cached-view-meta (ownerHandle zoneBox / vpLay ss i ent obj xr vc ctr w h o3 out)
  (setq vpLay (sca2d:layer-name "VPFRAME")
        ss    (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 vpLay)))
        out   nil)
  (if (and ss ownerHandle (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_META"))
            (if (and (listp xr) (>= (length xr) 11)
                     (= (strcase (nth 0 xr)) (strcase ownerHandle)))
              (progn
                (setq vc  (strcase (nth 1 xr))
                      o3  (list (atof (nth 4 xr)) (atof (nth 5 xr)) (atof (nth 6 xr)))
                      ctr (list (atof (nth 7 xr)) (atof (nth 8 xr)) 0.0)
                      w   (/ (atof (nth 9 xr)) 1.1)
                      h   (/ (atof (nth 10 xr)) 1.1))
                (if (or (null zoneBox) (sca2d:point-in-zone-p ctr zoneBox 120.0))
                  (setq out (cons (list vc ctr o3 (scmath:view-basis '(1.0 0.0 0.0)) 0.0 0.0 w h) out))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  out
)

(defun scbuild:build-assembly (doc mspace ownerHandle forceRebuildP /
                               t0 elapsedMs ir mergedCfg c1Kv c3Kv c4Kv rawName effTree
                               blkEn blkObj bb minP maxP origin3d spanX spanY spanZ
                               stageBB cardsBB globalMinY gapMet middleGap
                               prevZoneBox gridOriginXr gridOrigin gridMode primaryScale
                               card2Rows scViewMap scPath freshTr
                               allGizmos gizmoByCode g gMeta gCode
                               posMap orderedViews activeCodes linkRec bundlePath drawId designHash
                               c1Hash c3Hash c4Hash prevFpXr prevFpMap dirtySeed dirtySet newFpPairs
                               liveDetCallouts detCallRec detSig
                               vw code kind active curFp prevFp gSig msPt
                               cachedBlocks builtBlocks viewMetaMap allNewBlocks sizeMap stagedPkgs pkgItem
                               colRes normS refS otherEnts solidMeta feats pcaRes pcaHero symRes
                               vDir vBasis pkgRes vwW vwH shX shY secSpec parentCode pBlocks pInfo pRow pScale
                               detGizmo cropRes cropCtr cropHw cropHh detIdx specParsed specRad
                               scAnnoRes fixedObs dimSrc noteSrc shCode scSheetId viewScId
                               r2lRes r2lCallRes allLiveBlks blkPair relayedCnt hatchCnt secH elevH revH afH unmRgbs
                               dockPt dockBox
                               gridMinX gridMinY gridMaxX gridMaxY slotBoxes
                               builtCnt skippedCnt cleanedCnt bObj)
  (setq t0         (* 86400000.0 (getvar "TDUSRTIMER"))
        builtCnt   0
        skippedCnt 0
        relayedCnt 0
        hatchCnt   0
        cleanedCnt 0)

  ;; 1. Enforce 3D Origin Lock & Sync 3D Gizmos <-> Card 2 BEFORE reading cards!
  (setq blkEn  (handent ownerHandle)
        blkObj (if blkEn (vl-catch-all-apply 'vlax-ename->vla-object (list blkEn)) nil))

  (if (not (sca2d:live-vla-p blkObj))
    (progn
      (princ (strcat "\n[SC2D-BUILD WARN] Source 3D block handle [" ownerHandle "] not found — skipping."))
      (list 0 0 0 0)
    )
    (progn
      (setq ir      (sca2d:ui-read-live-cards ownerHandle)
            rawName (cdr (assoc 'drawing-name ir)))
      (sca2d:origin-enforce ownerHandle rawName)
      (sca2d:gizmos-sync-to-card2 doc mspace ownerHandle)

      ;; Re-read live cards after gizmo sync so Card 2 is 100% up to date!
      (setq ir        (sca2d:ui-read-live-cards ownerHandle)
            mergedCfg (cdr (assoc 'merged-cfg ir))
            c1Kv      (cdr (assoc 'card1-kv ir))
            c3Kv      (cdr (assoc 'card3-kv ir))
            c4Kv      (cdr (assoc 'card4-kv ir))
            effTree   (sca2d:tree-resolve-effective (cdr (assoc 'card5-rows ir))))

      ;; Push properly merged Card 1 + Card 3 + Card 4 config (ZERO cross-card clobber!)
      (sca2d:cfg-push mergedCfg)
      (scproj:ensure-role-layers doc)
      (scproj:sync-card3-layers doc (cdr (assoc 'card3-rows ir)) (= (sca2d:cfg 'overwrite-layers) 1))
      (sca2d:tree-apply-3d-preview doc ownerHandle)

      (setq linkRec    (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_LINK") nil)
            scPath     (if (and (listp linkRec) (nth 0 linkRec)) (nth 0 linkRec) "")
            bundlePath (if (and (listp linkRec) (nth 2 linkRec)) (nth 2 linkRec) "")
            drawId     (if (and (listp linkRec) (nth 3 linkRec)) (nth 3 linkRec) "AUTO")
            designHash (if (and (listp linkRec) (nth 4 linkRec)) (nth 4 linkRec) "CAD")
            scViewMap  (if (fboundp 'sca2d:read-sc-viewmap) (sca2d:read-sc-viewmap ownerHandle) nil))

      ;; Fallback: populate SCA2D_SC_VIEWMAP on the fly for drawings staged before this upgrade!
      (if (and (null scViewMap) (/= scPath "") (findfile scPath) (sca2d:is-sc-file-p scPath)
               (fboundp 'sca2d:translate-sc-drawing))
        (progn
          (setq freshTr (sca2d:translate-sc-drawing scPath drawId))
          (if (and (listp freshTr) (= (car freshTr) "OK") (listp (cadr freshTr)))
            (progn
              (sca2d:save-sc-viewmap ownerHandle (cdr (assoc 'card2-rows (cadr freshTr))))
              (setq scViewMap (sca2d:read-sc-viewmap ownerHandle))
            )
          )
        )
      )

      (setq card2Rows (scbuild:enrich-views-with-scmap (cdr (assoc 'card2-rows ir)) scViewMap)
            primaryScale
              (if (and (cdr (assoc 'card1-rows ir)) (cdr (assoc 'scale (car (cdr (assoc 'card1-rows ir))))))
                (scmath:parse-scale-ratio (cdr (assoc 'scale (car (cdr (assoc 'card1-rows ir))))))
                0.02))

      (setq bb           (sca2d:obj-bbox blkObj)
            minP         (if bb (car bb) '(0.0 0.0 0.0))
            maxP         (if bb (cadr bb) '(1000.0 1000.0 1000.0))
            origin3d     (scmath:v* (scmath:v+ minP maxP) 0.5)
            spanX        (max 100.0 (- (car maxP) (car minP)))
            spanY        (max 100.0 (- (cadr maxP) (cadr minP)))
            spanZ        (max 100.0 (- (caddr maxP) (caddr minP)))
            stageBB      (sca2d:stage-get-bbox ownerHandle minP maxP)
            cardsBB      (if (fboundp 'sca2d:cards-get-bbox) (sca2d:cards-get-bbox ownerHandle) nil)
            ;; Guarantee 2D Canonical Grid starts strictly BELOW both 3D Stage AND all 5 MText Cards!
            globalMinY   (if cardsBB
                           (min (float (cadr (car stageBB))) (float (cadr (car cardsBB))))
                           (float (cadr (car stageBB))))
            gapMet       (sclayout:compute-gap-metrics spanX spanY spanZ (sca2d:cfg 'ms-grid-gap) primaryScale)
            middleGap    (cdr (assoc 'middle-gap gapMet))
            prevZoneBox  (sca2d:zones-read-2d-box ownerHandle)
            gridOriginXr (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_GRID_ORIGIN") nil)
            gridOrigin   (if (and (listp gridOriginXr) (>= (length gridOriginXr) 2))
                           (list (atof (nth 0 gridOriginXr)) (atof (nth 1 gridOriginXr)) 0.0)
                           (list (float (car minP)) (- globalMinY middleGap) 0.0))
            gridMode     (strcase (vl-princ-to-string (if (sca2d:cfg 'grid-mode) (sca2d:cfg 'grid-mode) "A2B_CANONICAL"))))

      ;; Build lookup map of live 3D gizmos by view code
      (setq allGizmos   (sca2d:gizmos-collect ownerHandle nil)
            gizmoByCode nil)
      (foreach g allGizmos
        (setq gMeta (cdr (assoc 'meta g))
              gCode (strcase (vl-princ-to-string (cdr (assoc 'code gMeta)))))
        (if (not (assoc gCode gizmoByCode))
          (setq gizmoByCode (cons (cons gCode (cdr (assoc 'obj g))) gizmoByCode))
        )
      )

      ;; Snapshot live 2D DETAIL_CALLOUT circles BEFORE dirty cleanup (moving a 2D circle re-crops that detail!)
      (setq liveDetCallouts (scproj:snapshot-live-detail-callouts ownerHandle prevZoneBox)
            orderedViews    (scmath:dag-toposort card2Rows)
            activeCodes     nil
            c1Hash          (sca2d:row-fingerprint c1Kv)
            c3Hash          (strcat (sca2d:row-fingerprint c3Kv) "|" (sca2d:pack-row-hashes 'layer (cdr (assoc 'card3-rows ir))))
            c4Hash          (sca2d:row-fingerprint c4Kv)
            prevFpXr        (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_VIEW_FP") nil)
            prevFpMap       (sca2d:unpack-row-hashes (if (and (listp prevFpXr) (car prevFpXr)) (car prevFpXr) ""))
            dirtySeed       nil
            newFpPairs      nil)

      (foreach vw orderedViews
        (setq code       (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              detCallRec (cdr (assoc code liveDetCallouts)))
        (if (= (cdr (assoc 'active vw)) 1) (setq activeCodes (cons code activeCodes)))
        (setq gSig   (scbuild:gizmo-rel-sig (cdr (assoc code gizmoByCode)) origin3d)
              detSig (if detCallRec
                       (strcat "|DC:" (rtos (nth 1 detCallRec) 2 1) "x" (rtos (nth 2 detCallRec) 2 1)
                               "@" (rtos (- (car (nth 0 detCallRec)) (car gridOrigin)) 2 1)
                               "," (rtos (- (cadr (nth 0 detCallRec)) (cadr gridOrigin)) 2 1))
                       "")
              curFp  (scbuild:view-fingerprint designHash c1Hash vw (strcat gSig detSig) c3Hash c4Hash effTree)
              prevFp (cdr (assoc code prevFpMap))
              newFpPairs (cons (strcat code "=" curFp) newFpPairs))
        (if (or forceRebuildP (null prevFp) (/= curFp prevFp))
          (setq dirtySeed (cons code dirtySeed))
        )
      )

      (setq dirtySet (if forceRebuildP
                       (mapcar '(lambda (v) (strcase (vl-princ-to-string (cdr (assoc 'code v))))) orderedViews)
                       (scmath:dag-dirty-propagate orderedViews dirtySeed)))

      ;; 2. Zone-scoped clean-before-rebuild (deletes ONLY dirty/obsolete entities INSIDE GRID_2D!)
      (if dirtySet
        (setq cleanedCnt (scbuild:clean-dirty-entities-in-zone ownerHandle dirtySet activeCodes prevZoneBox))
      )

      ;; Collect cached live blocks, cached view sizes & cached parent metadata for unchanged views
      (setq cachedBlocks (scbuild:collect-existing-view-blocks ownerHandle prevZoneBox)
            builtBlocks  cachedBlocks
            sizeMap      (scbuild:read-cached-view-sizes ownerHandle prevZoneBox)
            viewMetaMap  (scbuild:read-cached-view-meta  ownerHandle prevZoneBox)
            allNewBlocks nil
            stagedPkgs   nil
            pcaHero      nil
            gridMinX     nil
            slotBoxes    nil
            dimSrc       (strcase (vl-princ-to-string (sca2d:cfg 'dim-source)))
            noteSrc      (strcase (vl-princ-to-string (sca2d:cfg 'note-source))))

      ;; Optional AUTOKDE / HYBRID algorithmic enrichment (PCA hero ISO + Symmetry report)
      (if (and dirtySet (member (strcase (vl-princ-to-string (sca2d:cfg 'source-mode))) '("AUTOKDE" "HYBRID"))
               (= (sca2d:cfg 'enable-pca) 1))
        (progn
          (setq colRes    (scproj:collect-solids-for-view doc mspace blkObj effTree "PCA_PROBE")
                solidMeta (nth 3 colRes)
                feats     (scalgo:build-solid-features solidMeta))
          (if feats
            (progn
              (setq pcaRes  (scalgo:pca-analyze feats)
                    pcaHero (scalgo:pca-hero-vdir pcaRes))
              (if (= (sca2d:cfg 'enable-symmetry) 1)
                (setq symRes (scalgo:detect-symmetry feats minP maxP))
              )
            )
          )
          (foreach g (append (nth 0 colRes) (nth 1 colRes) (nth 4 colRes)) (sca2d:safe-delete g))
        )
      )

      ;; =======================================================================
      ;; PASS 1: Project all dirty NON-DETAIL views at scratch (0,0,0) to measure
      ;;         EXACT projected (vw, vh) before computing the canonical grid!
      ;; =======================================================================
      (foreach vw orderedViews
        (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind   (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              active (cdr (assoc 'active vw)))
        (if (= active 1)
          (cond
            ;; Unchanged cached view -> keep cached sizeMap entry
            ((not (member code dirtySet))
             (setq skippedCnt (1+ skippedCnt))
            )

            ;; Detail views: pre-register exact diameter (2*rad) in sizeMap; built in Pass 2 after parents!
            ((wcmatch kind "DET_*")
             (setq detCallRec (cdr (assoc code liveDetCallouts))
                   specParsed (scproj:parse-extra-spec (cdr (assoc 'extra-spec vw)))
                   specRad    (cond
                                (detCallRec (max (nth 1 detCallRec) (nth 2 detCallRec)))
                                ((numberp (cdr (assoc 'radius specParsed))) (max 80.0 (float (cdr (assoc 'radius specParsed)))))
                                (T (max 140.0 (* 0.14 (min spanX spanY)))))
                   sizeMap    (cons (cons code (list (* 2.0 specRad) (* 2.0 specRad))) sizeMap))
            )

            ;; Planar ACIS Section view (built at scratch 0,0,0 -> moved to exact canonical slot in Pass 2!)
            ((wcmatch kind "SEC_*")
             (setq g       (cdr (assoc code gizmoByCode))
                   secSpec (if (sca2d:live-vla-p g)
                             (list (cons 'axis 'GIZMO) (cons 'gizmo-obj g) (cons 'flip nil))
                             (list (cons 'axis 'X) (cons 'coord (car origin3d)) (cons 'flip nil)))
                   colRes  (scproj:collect-solids-for-view doc mspace blkObj effTree code)
                   normS   (nth 0 colRes)
                   refS    (nth 1 colRes)
                   pkgRes  (scproj:build-section-and-package doc mspace normS refS secSpec origin3d '(0.0 0.0 0.0)
                             (or (= (cdr (assoc 'hidden vw)) 1) (= (sca2d:cfg 'show-hidden) 1))
                             (or (= (cdr (assoc 'elev-fill vw)) 1) (= (sca2d:cfg 'enable-elev-fill) 1))
                             (sca2d:cfg 'elev-fill-mode)
                             rawName code (cdr (assoc 'label vw))
                             (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) ownerHandle)
                   vwW     (cdr (assoc 'width pkgRes))
                   vwH     (cdr (assoc 'height pkgRes))
                   shX     (cdr (assoc 'shift-x pkgRes))
                   shY     (cdr (assoc 'shift-y pkgRes))
                   vDir    (if (cdr (assoc 'vdir pkgRes)) (cdr (assoc 'vdir pkgRes)) '(1.0 0.0 0.0))
                   vBasis  (scmath:view-basis vDir))
             (foreach g (append normS refS (nth 4 colRes)) (sca2d:safe-delete g))
             (setq sizeMap    (cons (cons code (list vwW vwH)) sizeMap)
                   stagedPkgs (cons (list code kind vw (cdr (assoc 'blocks pkgRes))
                                          vwW vwH shX shY vDir vBasis (cdr (assoc 'p0 pkgRes))) stagedPkgs))
            )

            ;; BASE / ORTHO / PROJ / ISO view (built at scratch 0,0,0 -> moved to exact canonical slot in Pass 2!)
            (T
             (setq vDir      (scbuild:resolve-view-dir-live vw (cdr (assoc 'gizmo-obj (list (cons 'gizmo-obj (cdr (assoc code gizmoByCode)))))) pcaHero)
                   vBasis    (scmath:view-basis vDir)
                   colRes    (scproj:collect-solids-for-view doc mspace blkObj effTree code)
                   normS     (nth 0 colRes)
                   refS      (nth 1 colRes)
                   otherEnts (nth 4 colRes)
                   pkgRes    (scproj:project-and-package-view doc mspace normS refS otherEnts vDir origin3d '(0.0 0.0 0.0)
                               (or (= (cdr (assoc 'hidden vw)) 1) (= (sca2d:cfg 'show-hidden) 1))
                               (or (= (cdr (assoc 'elev-fill vw)) 1) (= (sca2d:cfg 'enable-elev-fill) 1))
                               (sca2d:cfg 'elev-fill-mode)
                               rawName code (cdr (assoc 'label vw))
                               (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) ownerHandle)
                   vwW       (cdr (assoc 'width pkgRes))
                   vwH       (cdr (assoc 'height pkgRes))
                   shX       (cdr (assoc 'shift-x pkgRes))
                   shY       (cdr (assoc 'shift-y pkgRes)))
             (foreach g (append normS refS otherEnts) (sca2d:safe-delete g))
             (setq sizeMap    (cons (cons code (list vwW vwH)) sizeMap)
                   stagedPkgs (cons (list code kind vw (cdr (assoc 'blocks pkgRes))
                                          vwW vwH shX shY vDir vBasis nil) stagedPkgs))
            )
          )
        )
      )
      (setq stagedPkgs (reverse stagedPkgs))

      ;; =======================================================================
      ;; PASS 2: Compute EXACT Adaptive Canonical Grid using real (vw, vh) sizes
      ;;         for all 4 modes (A2B_CANONICAL | SHEET_ROW | ORTHO_ALIGNED | COMPACT_PACK)
      ;; =======================================================================
      (setq posMap (sclayout:compute-canonical-grid gridMode gridOrigin spanX spanY spanZ
                     (cdr (assoc 'card1-rows ir)) card2Rows (sca2d:cfg 'ms-grid-gap) primaryScale sizeMap))

      ;; Track cached (unchanged) view slots in slotBoxes
      (foreach vw orderedViews
        (setq code (strcase (vl-princ-to-string (cdr (assoc 'code vw)))))
        (if (and (= (cdr (assoc 'active vw)) 1) (not (member code dirtySet)))
          (progn
            (setq msPt (scbuild:read-view-live-center ownerHandle code prevZoneBox
                         (if (cdr (assoc code posMap)) (cdr (assoc code posMap)) gridOrigin))
                  vwW  (nth 0 (sclayout:view-size code (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap))
                  vwH  (nth 1 (sclayout:view-size code (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap))
                  slotBoxes (cons (list code (- (car msPt) (* 0.56 vwW)) (- (cadr msPt) (* 0.65 vwH))
                                             (+ (car msPt) (* 0.56 vwW)) (+ (cadr msPt) (* 0.56 vwH))) slotBoxes))
          )
        )
      )

      ;; Place & annotate every newly built non-detail view at its exact canonical slot
      (foreach pkgItem stagedPkgs
        (setq code   (nth 0 pkgItem)
              kind   (nth 1 pkgItem)
              vw     (nth 2 pkgItem)
              pBlocks (nth 3 pkgItem)
              vwW    (nth 4 pkgItem)
              vwH    (nth 5 pkgItem)
              shX    (nth 6 pkgItem)
              shY    (nth 7 pkgItem)
              vDir   (nth 8 pkgItem)
              vBasis (nth 9 pkgItem)
              msPt   (if (cdr (assoc code posMap)) (cdr (assoc code posMap)) gridOrigin))

        ;; Move view blocks from scratch (0,0,0) -> final canonical msPt
        (foreach bObj pBlocks
          (if (sca2d:live-vla-p bObj)
            (vl-catch-all-apply 'vla-Move
              (list bObj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point (car msPt) (cadr msPt) 0.0)))
          )
        )

        (setq builtBlocks  (cons (cons code pBlocks) builtBlocks)
              allNewBlocks (append allNewBlocks pBlocks)
              viewMetaMap  (cons (list code msPt origin3d vBasis shX shY vwW vwH) viewMetaMap))

        ;; Place exact per-view SolidCraft drawing.scene dimensions & pointed callouts
        ;; (Skip ISO views for dimensions; sheet-level General Notes go to Right-Hand Dock!)
        (setq fixedObs nil)
        (if (and (/= bundlePath "") (findfile bundlePath)
                 (or (and (/= kind "ISO") (member dimSrc '("SC+AUTO" "SC_ONLY")))
                     (member noteSrc '("SC+AUTO" "SC_ONLY"))))
          (progn
            (setq scSheetId (cdr (assoc 'sc-sheet-id vw))
                  viewScId  (cdr (assoc 'sc-id vw))
                  scAnnoRes (scanno:place-scene-annotations-ex doc mspace bundlePath drawId
                              (if scSheetId scSheetId "") (cdr (assoc 'scale vw))
                              (list (if (numberp (cdr (assoc 'place-x vw))) (cdr (assoc 'place-x vw)) 0.0)
                                    (if (numberp (cdr (assoc 'place-y vw))) (cdr (assoc 'place-y vw)) 0.0))
                              msPt
                              (if (= kind "ISO") "OFF" dimSrc)
                              noteSrc viewScId ownerHandle code vwW vwH)
                  fixedObs  (nth 2 scAnnoRes))
          )
        )

        ;; Place styled anti-collision auto overall dims (skip ISO unless AUTO_ONLY)
        (if (and (/= kind "ISO") (member dimSrc '("SC+AUTO" "AUTO_ONLY")))
          (scanno:place-auto-overall-dims-ex doc mspace
            (list (- (car msPt) (* 0.5 vwW)) (- (cadr msPt) (* 0.5 vwH)) 0.0)
            (list (+ (car msPt) (* 0.5 vwW)) (+ (cadr msPt) (* 0.5 vwH)) 0.0)
            (cdr (assoc 'scale vw)) fixedObs ownerHandle code)
        )

        (scproj:write-view-frame doc mspace ownerHandle code kind
          (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) origin3d msPt (* 0.55 vwW) (* 0.55 vwH))
        (scanno:place-view-title doc mspace msPt vwW vwH code (cdr (assoc 'label vw)) (cdr (assoc 'scale vw)) ownerHandle)
        (setq slotBoxes (cons (list code
                                    (- (car msPt) (* 0.56 vwW))
                                    (- (cadr msPt) (* 0.56 vwH) (* 44.0 (/ 1.0 (max 1e-4 (scmath:parse-scale-ratio (cdr (assoc 'scale vw)))))))
                                    (+ (car msPt) (* 0.56 vwW))
                                    (+ (cadr msPt) (* 0.56 vwH)))
                              slotBoxes)
              builtCnt  (1+ builtCnt))
      )

      ;; Draw Section Cutlines on parent views (now that ALL parent & section views sit at final msPt!)
      (foreach pkgItem stagedPkgs
        (if (and (wcmatch (nth 1 pkgItem) "SEC_*") (nth 10 pkgItem))
          (progn
            (setq code       (nth 0 pkgItem)
                  vw         (nth 2 pkgItem)
                  vDir       (nth 8 pkgItem)
                  parentCode (strcase (vl-princ-to-string (cdr (assoc 'parent vw))))
                  pInfo      (cdr (assoc parentCode viewMetaMap)))
            (if pInfo
              (scanno:place-section-cutline doc mspace
                (nth 0 pInfo) (nth 1 pInfo) (nth 2 pInfo) (nth 3 pInfo) (nth 4 pInfo)
                (nth 5 pInfo) (nth 6 pInfo)
                (nth 10 pkgItem) vDir code (cdr (assoc 'scale vw)) ownerHandle)
            )
          )
        )
      )

      ;; Build all dirty DETAIL views (D01, D02...) using exact SolidCraft center/radius OR user-moved 2D callout circle!
      (setq detIdx 0)
      (foreach vw orderedViews
        (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind   (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              active (cdr (assoc 'active vw)))
        (if (and (= active 1) (wcmatch kind "DET_*") (member code dirtySet))
          (progn
            (setq parentCode (strcase (vl-princ-to-string (cdr (assoc 'parent vw))))
                  pBlocks    (cdr (assoc parentCode builtBlocks))
                  pInfo      (cdr (assoc parentCode viewMetaMap))
                  pRow       (car (vl-remove-if-not '(lambda (r) (= (strcase (vl-princ-to-string (cdr (assoc 'code r)))) parentCode)) card2Rows))
                  pScale     (if (and pRow (cdr (assoc 'scale pRow))) (cdr (assoc 'scale pRow)) "1:50")
                  detGizmo   (cdr (assoc code gizmoByCode))
                  detCallRec (cdr (assoc code liveDetCallouts))
                  msPt       (if (cdr (assoc code posMap)) (cdr (assoc code posMap)) gridOrigin)
                  cropRes    (scproj:resolve-detail-crop code (cdr (assoc 'extra-spec vw)) detGizmo detCallRec pInfo detIdx)
                  cropCtr    (nth 0 cropRes)
                  cropHw     (nth 1 cropRes)
                  cropHh     (nth 2 cropRes))
            (if pBlocks
              (progn
                (scproj:build-detail-view-tagged doc mspace pBlocks cropCtr msPt
                  (= kind "DET_CIR") cropHw cropHh (cdr (assoc 'label vw)) ownerHandle code)
                (scanno:place-detail-callout doc mspace cropCtr cropHw cropHh
                  (= kind "DET_CIR") code pScale ownerHandle)
              )
            )
            ;; Place exact per-view SolidCraft detail dimensions & pointed callouts (e.g. 12/60/100 on Detail B!)
            (if (and (/= bundlePath "") (findfile bundlePath)
                     (or (member dimSrc '("SC+AUTO" "SC_ONLY")) (member noteSrc '("SC+AUTO" "SC_ONLY"))))
              (scanno:place-scene-annotations-ex doc mspace bundlePath drawId
                (if (cdr (assoc 'sc-sheet-id vw)) (cdr (assoc 'sc-sheet-id vw)) "")
                (cdr (assoc 'scale vw))
                (list (if (numberp (cdr (assoc 'place-x vw))) (cdr (assoc 'place-x vw)) 0.0)
                      (if (numberp (cdr (assoc 'place-y vw))) (cdr (assoc 'place-y vw)) 0.0))
                msPt dimSrc noteSrc (cdr (assoc 'sc-id vw)) ownerHandle code (* 2.0 cropHw) (* 2.0 cropHh))
            )
            (scproj:write-view-frame doc mspace ownerHandle code kind
              (scmath:parse-scale-ratio (cdr (assoc 'scale vw))) origin3d msPt (* 1.12 cropHw) (* 1.12 cropHh))
            (scanno:place-view-title doc mspace msPt (* 2.0 cropHw) (* 2.0 cropHh)
              code (cdr (assoc 'label vw)) (cdr (assoc 'scale vw)) ownerHandle)
            (setq slotBoxes (cons (list code
                                        (- (car msPt) (* 1.20 cropHw))
                                        (- (cadr msPt) (* 1.20 cropHh) (* 44.0 (/ 1.0 (max 1e-4 (scmath:parse-scale-ratio (cdr (assoc 'scale vw)))))))
                                        (+ (car msPt) (* 1.20 cropHw))
                                        (+ (cadr msPt) (* 1.20 cropHh)))
                                  slotBoxes)
                  builtCnt  (1+ builtCnt)
                  detIdx    (1+ detIdx))
          )
        )
      )

      ;; 4. PHASE D2: Card 3 Dual-Mode R2L Relayering & Native .NET Region-to-Hatch Post-Pass!
      ;;    Runs across ALL live view blocks (NEW + CACHED) with SCA2D_R2L_SYNC_SIG caching
      ;;    so Card 3 / S2M edits re-layer & re-hatch instantly with ZERO SOLPROF!
      (setq allLiveBlks nil)
      (foreach blkPair builtBlocks
        (foreach bObj (cdr blkPair)
          (if (and (sca2d:live-vla-p bObj) (not (member bObj allLiveBlks)))
            (setq allLiveBlks (cons bObj allLiveBlks))
          )
        )
      )
      (setq allLiveBlks (reverse allLiveBlks)
            secH 0 elevH 0 revH 0 afH 0 unmRgbs nil)
      (if allLiveBlks
        (progn
          (setq r2lCallRes
            (vl-catch-all-apply 'scproj:apply-card3-r2l-on-blocks-ex
              (list doc allLiveBlks c3Kv (cdr (assoc 'card3-rows ir)) ownerHandle forceRebuildP)))
          (if (vl-catch-all-error-p r2lCallRes)
            (progn
              (if (= (getvar "NOMUTT") 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [SCA2D-R2L WARN] Material/Hatch sync error: "
                             (vl-catch-all-error-message r2lCallRes)))
              (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
            )
            (if (listp r2lCallRes)
              (setq relayedCnt (nth 0 r2lCallRes)
                    secH       (nth 1 r2lCallRes)
                    elevH      (nth 2 r2lCallRes)
                    hatchCnt   (+ secH elevH)
                    revH       (nth 3 r2lCallRes)
                    afH        (nth 4 r2lCallRes)
                    unmRgbs    (nth 5 r2lCallRes))
            )
          )
          (if (or (> relayedCnt 0) (> hatchCnt 0) (> revH 0) (> afH 0) unmRgbs)
            (progn
              (if (= (getvar "NOMUTT") 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [SCA2D-R2L] Relayered: " (itoa relayedCnt)
                             " | Hatches: " (itoa secH) " sec, " (itoa elevH) " elev SOLID"
                             (if (> revH 0) (strcat " | Reverted: " (itoa revH)) "")
                             (if (> afH 0)  (strcat " | Auto-Filled: +" (itoa afH) " layer(s)") "")
                             (if unmRgbs    (strcat " | Unmatched RGBs: " (itoa (length unmRgbs)) " (run S2M to map)") "")))
              (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
            )
          )
        )
      )

      ;; 5. Dedicated Right-Hand Schedule & Notes Dock (General Notes + BOM Table + Revision Table)
      ;;    Auto-scaled to primary drawing scale, strictly to the RIGHT of 2D grid & BELOW all 5 Cards!
      (setq dockPt (if (cdr (assoc "DOCK_RIGHT" posMap))
                     (cdr (assoc "DOCK_RIGHT" posMap))
                     (list (+ (car gridOrigin) (* 2.2 spanX)) (cadr gridOrigin) 0.0)))
      (if dirtySet
        (setq dockBox (scanno:place-schedule-and-notes-dock doc mspace dockPt primaryScale
                        scPath drawId bundlePath effTree (cdr (assoc 'card1-rows ir)) noteSrc ownerHandle))
        (setq dockBox nil)
      )
      (if dockBox
        (setq slotBoxes (cons (list "DOCK" (nth 0 dockBox) (nth 1 dockBox) (nth 2 dockBox) (nth 3 dockBox)) slotBoxes))
      )

      ;; 6. Update 3-Level SCA2D-ZONE Boxes (hidden & non-plotting by default; toggle with S2Z!)
      (foreach g slotBoxes
        (if (null gridMinX)
          (setq gridMinX (nth 1 g) gridMinY (nth 2 g) gridMaxX (nth 3 g) gridMaxY (nth 4 g))
          (setq gridMinX (min gridMinX (nth 1 g)) gridMinY (min gridMinY (nth 2 g))
                gridMaxX (max gridMaxX (nth 3 g)) gridMaxY (max gridMaxY (nth 4 g)))
        )
      )
      (if gridMinX
        (sca2d:zones-draw-3level doc mspace ownerHandle rawName
          (car stageBB) (cadr stageBB)
          (list (- gridMinX 160.0) (- gridMinY 160.0))
          (list (+ gridMaxX 160.0) (+ gridMaxY 160.0))
          (reverse slotBoxes))
      )

      ;; 7. Opt-In Paper Space 2D Sheets & 4-VP 3D Presentation Sheet
      (if (= (sca2d:cfg 'create-2d-sheets) 1)
        (sclayout:build-paper-sheets doc (cdr (assoc 'card1-rows ir)) card2Rows posMap)
      )
      (if (and (= (sca2d:cfg 'create-3d-sheet) 1) (fboundp 'sclayout:build-3d-sheet))
        (sclayout:build-3d-sheet doc rawName minP maxP (sca2d:cfg 'paper-id) (sca2d:cfg 'vs-3d-primary))
      )

      ;; 8. Persist View DAG Fingerprints, Sweep Temp Debris & Log Telemetry
      (if (fboundp 'CadSetup:ScA2dWriteXrec)
        (CadSetup:ScA2dWriteXrec ownerHandle "SCA2D_VIEW_FP" (list (sca2d:str-join ";" (reverse newFpPairs))))
      )
      (setq *SCA2D-SCRATCH-VP-HANDLE* nil)
      (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
      (sca2d:cfg-pop)

      (setq elapsedMs (fix (- (* 86400000.0 (getvar "TDUSRTIMER")) t0)))
      (sca2d:log-telemetry (if forceRebuildP "S2BR" "S2B") rawName builtCnt elapsedMs "OK"
        (strcat "cached=" (itoa skippedCnt) ";cleaned=" (itoa cleanedCnt)
                ";relayered=" (itoa relayedCnt) ";hatches=" (itoa hatchCnt)))

      (list builtCnt skippedCnt relayedCnt hatchCnt)
    )
  )
)

(defun scbuild:run-all (forceRebuildP / *error* doc mspace cards it own rawName res callRes
                                        tStart totMs totBuilt totSkip totRel totHatch errCnt)
  (setq doc      (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace   (vla-get-ModelSpace doc)
        tStart   (* 86400000.0 (getvar "TDUSRTIMER"))
        totBuilt 0 totSkip 0 totRel 0 totHatch 0 errCnt 0)

  (defun *error* (msg)
    (setq *SCA2D-SCRATCH-VP-HANDLE* nil)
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
  (sca2d:sync-bridge-paths)
  (setq cards (sca2d:cards-collect nil "CARD1"))
  (if (null cards)
    (princ "\n[SC2D-BUILD] No staged SCA2D assemblies found. Run S2S first.")
    (progn
      (sca2d:sysvar-snapshot-save)
      (setq *SCA2D-BUILD-LOCKED-LAYERS* (scbuild:unlock-all-layers doc))
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (vl-catch-all-apply 'setvar (list "LAYOUTREGENCTL" 2))
      (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
      (setvar "CTAB" "Model")

      (foreach it cards
        (setq own     (cdr (assoc 'owner (cdr (assoc 'meta it))))
              rawName (cdr (assoc 'raw-name (cdr (assoc 'meta it))))
              callRes (vl-catch-all-apply 'scbuild:build-assembly (list doc mspace own forceRebuildP)))
        (if (vl-catch-all-error-p callRes)
          (progn
            (setq errCnt (1+ errCnt))
            (princ (strcat "\n[SC2D-BUILD ERR] Assembly [" rawName "] failed: " (vl-catch-all-error-message callRes)))
            (sca2d:log-telemetry (if forceRebuildP "S2BR" "S2B") rawName 0 0 "ERR" (vl-catch-all-error-message callRes))
            (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
          )
          (if (listp callRes)
            (setq totBuilt (+ totBuilt (nth 0 callRes))
                  totSkip  (+ totSkip  (nth 1 callRes))
                  totRel   (+ totRel   (nth 2 callRes))
                  totHatch (+ totHatch (nth 3 callRes)))
          )
        )
      )

      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (scbuild:restore-layer-locks doc *SCA2D-BUILD-LOCKED-LAYERS*)
      (setq *SCA2D-BUILD-LOCKED-LAYERS* nil)
      (sca2d:sysvar-snapshot-restore)
      (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
      (setq totMs (max 1 (fix (- (* 86400000.0 (getvar "TDUSRTIMER")) tStart))))
      (princ (strcat "\n[" (if forceRebuildP "SC2D-REBUILD" "SC2D-BUILD") " DONE] Built "
                     (itoa totBuilt) " view(s), cached " (itoa totSkip)
                     ", relayered " (itoa totRel) ", hatched " (itoa totHatch)
                     " across " (itoa (length cards)) " assembly(s) in "
                     (rtos (/ totMs 1000.0) 2 2) "s"
                     (if (> errCnt 0) (strcat " [" (itoa errCnt) " error(s)]") "") "."))
    )
  )
  (princ)
)

(defun c:SC2D-BUILD   () (scbuild:run-all nil))
(defun c:SC2D-REBUILD () (scbuild:run-all T))

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/11_SCA2D_Builder_Orchestrator.lsp] Hardened Incremental S2B/S2BR Builder loaded.")
)
(princ)
