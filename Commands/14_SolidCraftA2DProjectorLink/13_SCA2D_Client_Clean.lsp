;;; ============================================================================
;;; 13_SCA2D_Client_Clean.lsp - Zero-Trace Client-Delivery Cleaner (SC2D-CLEAN)
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 5 - M5 Client-Delivery Footprint & Metadata Stripper
;;; Commands : SC2D-CLEAN, SC2D-CLIENT-CLEAN (Alias: S2CLEAN in 99_Aliases.lsp)
;;; Phases   :
;;;   [P0] Deletes all 3D staging gizmos (SCA2D_GVIEW/GSEC/GDET), 5 MText cards,
;;;        SCA2D-STAGE / SCA2D-ZONE / SCA2D-GRID entities, Model Space VPFRAMEs;
;;;        relocates Paper Space PViewports off SCA2D-VPFRAME -> Defpoints.
;;;   [P1] Strips all SCA2D_* Extension Dictionary XRecords & SCA2D_R2L_* XData
;;;        from all Model/Paper Space entities, block definitions, and layouts.
;;;   [P2] Renames surviving SCA2D-* layers & *_SCA2D-* named blocks cleanly
;;;        (merging into target layers if present) and clears layer descriptions.
;;;   [P3] Clears internal DWGPROPS, sweeps temp debris, runs optional -PURGE,
;;;        and prints a zero-trace verification audit report.
;;; ============================================================================

(vl-load-com)

(setq *SCCLN-XRECORD-KEYS*
  '("SCA2D_LINK"
    "SCA2D_SYNC_BASE"
    "SCA2D_CARD_META"
    "SCA2D_CARD3_PROPS"
    "SCA2D_SC_VIEWMAP"
    "SCA2D_STAGE_META"
    "SCA2D_STAGE_ORIGIN"
    "SCA2D_ZONE_META"
    "SCA2D_GRID_ORIGIN"
    "SCA2D_VIEW_META"
    "SCA2D_VIEW_TAG"
    "SCA2D_VIEW_FP"
    "SCA2D_TEMP_DEBRIS"
    "SCA2D_R2L_SYNC_SIG"))

(setq *SCCLN-XDATA-APPS*
  '("SCA2D_R2L_ORIG_RGB"
    "SCA2D_R2L_REG_ROLE"
    "SCA2D_R2L_GEN_HATCH"))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: STRING SANITIZATION & METADATA STRIPPING HELPERS
;;; ----------------------------------------------------------------------------

(defun sccln:str-replace-ci (str old new / uStr uOld lenOld pos res)
  (setq uStr   (strcase (if (and str (= (type str) 'STR)) str ""))
        uOld   (strcase old)
        lenOld (strlen old)
        res    "")
  (if (= lenOld 0)
    str
    (progn
      (while (setq pos (vl-string-search uOld uStr))
        (setq res  (strcat res (substr str 1 pos) new)
              str  (substr str (+ pos lenOld 1))
              uStr (substr uStr (+ pos lenOld 1)))
      )
      (strcat res str)
    )
  )
)

(defun sccln:strip-sca2d-name (rawName / s prev tok)
  (setq s (if (and rawName (= (type rawName) 'STR)) rawName ""))
  (foreach tok '("_SCA2D-" "_SCA2D_" "-SCA2D-" "-SCA2D_" "SCA2D-" "SCA2D_" "-SCA2D" "_SCA2D" "SCA2D")
    (setq s (sccln:str-replace-ci s tok "_"))
  )
  (setq prev "")
  (while (/= s prev)
    (setq prev s
          s (sccln:str-replace-ci s "__" "_")
          s (sccln:str-replace-ci s "--" "-")
          s (sccln:str-replace-ci s "_-" "_")
          s (sccln:str-replace-ci s "-_" "_"))
  )
  (setq s (vl-string-trim " _-" s))
  (if (= s "") "CLEANED" s)
)

(defun sccln:unique-block-name (baseName / cand idx)
  (setq cand baseName idx 1)
  (while (tblsearch "BLOCK" cand)
    (setq cand (strcat baseName "_" (itoa idx))
          idx  (1+ idx))
  )
  cand
)

(defun sccln:ensure-defpoints (doc / layObj)
  (if (null (tblsearch "LAYER" "Defpoints"))
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Add (list (vla-get-Layers doc) "Defpoints")))
      (if (sca2d:live-vla-p layObj)
        (vl-catch-all-apply 'vla-put-Plottable (list layObj :vlax-false))
      )
    )
  )
  "Defpoints"
)

(defun sccln:strip-xrecords-from-ename (ename / ed extDict cnt k pair)
  (setq cnt 0)
  (if (and ename (setq ed (entget ename)) (setq extDict (cdr (assoc 360 ed))))
    (progn
      (foreach k *SCCLN-XRECORD-KEYS*
        (if (dictsearch extDict k)
          (progn
            (vl-catch-all-apply 'dictremove (list extDict k))
            (setq cnt (1+ cnt))
          )
        )
      )
      (foreach pair (entget extDict)
        (if (and (= (car pair) 3) (wcmatch (strcase (cdr pair)) "*SCA2D*,*SC2D*"))
          (progn
            (vl-catch-all-apply 'dictremove (list extDict (cdr pair)))
            (setq cnt (1+ cnt))
          )
        )
      )
    )
  )
  cnt
)

(defun sccln:strip-xdata-from-ename (ename / ed xdList cnt appGrp appName uApp)
  (setq cnt 0)
  (if (and ename (setq ed (entget ename '("*"))))
    (if (setq xdList (cdr (assoc -3 ed)))
      (foreach appGrp xdList
        (setq appName (car appGrp)
              uApp    (strcase appName))
        (if (or (member uApp *SCCLN-XDATA-APPS*)
                (wcmatch uApp "*SCA2D*,*SC2D*"))
          (progn
            (vl-catch-all-apply 'entmod (list (list (cons -1 ename) (list -3 (list appName)))))
            (setq cnt (1+ cnt))
          )
        )
      )
    )
  )
  cnt
)

(defun sccln:is-gizmo-block-p (bName / u)
  (setq u (strcase (if (and bName (= (type bName) 'STR)) bName "")))
  (wcmatch u "SCA2D_GVIEW*,SCA2D_GSEC*,SCA2D_GDET*")
)

(defun sccln:is-stage-card-p (vlaObj / txt u)
  (if (and (sca2d:live-vla-p vlaObj) (= (strcase (vla-get-ObjectName vlaObj)) "ACDBMTEXT"))
    (progn
      (setq txt (vl-catch-all-apply 'vla-get-TextString (list vlaObj)))
      (if (and txt (not (vl-catch-all-error-p txt)) (= (type txt) 'STR))
        (progn
          (setq u (strcase txt))
          (or (wcmatch u "*SCA2D  |  CARD*")
              (not (null (sca2d:card-read-xrec vlaObj))))
        )
        nil
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: CORE CLIENT-CLEAN PIPELINE (SC2D-CLEAN / S2CLEAN)
;;; ----------------------------------------------------------------------------

(defun sccln:run-clean (runPurgeP / *error* doc lockedLayers layObj
                                    delCnt xrecCnt xdataCnt blkRenCnt layRenCnt propCnt
                                    stageU zoneU gridU vpU defLay
                                    blocks btr toDel ent oName layNm bName newName
                                    layers layList lName tgtLay sumInfo prop nCust i k v toDelCust
                                    remLayers remBlocks)
  (setq doc       (vla-get-ActiveDocument (vlax-get-acad-object))
        delCnt    0 xrecCnt 0 xdataCnt 0 blkRenCnt 0 layRenCnt 0 propCnt 0
        stageU    (strcase (sca2d:layer-name "STAGE"))
        zoneU     (strcase (sca2d:layer-name "ZONE"))
        gridU     (strcase (sca2d:layer-name "GRID"))
        vpU       (strcase (sca2d:layer-name "VPFRAME")))

  (defun *error* (msg)
    (if (and (boundp 'scbuild:restore-layer-locks) lockedLayers)
      (scbuild:restore-layer-locks doc lockedLayers)
    )
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-CLEAN Error]: " msg))
    )
    (princ)
  )

  ;; Sweep any temp debris / scratch layouts first
  (if (fboundp 'sca2d:recover-session) (sca2d:recover-session T))

  ;; Ensure CLAYER is safe ("0") before touching SCA2D-* layers
  (if (wcmatch (strcase (getvar "CLAYER")) "SCA2D-*,_SCA2D_*")
    (vl-catch-all-apply 'setvar (list "CLAYER" "0"))
  )

  (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (setq lockedLayers (if (fboundp 'scbuild:unlock-all-layers) (scbuild:unlock-all-layers doc) nil)
        defLay       (sccln:ensure-defpoints doc)
        blocks       (vla-get-Blocks doc))

  ;; [P0 + P1] Walk every BlockTableRecord (ModelSpace, PaperSpace layouts, and User Blocks)
  (vlax-for btr blocks
    (if (and (sca2d:live-vla-p btr) (= (vla-get-IsXRef btr) :vlax-false))
      (progn
        (setq toDel nil)
        (vlax-for ent btr
          (if (sca2d:live-vla-p ent)
            (progn
              (setq oName (strcase (vla-get-ObjectName ent))
                    layNm (strcase (vla-get-Layer ent)))
              (cond
                ;; Relocate Paper Space PViewports off SCA2D-VPFRAME to Defpoints
                ((and (= oName "ACDBVIEWPORT") (= layNm vpU))
                 (vl-catch-all-apply 'vla-put-Layer (list ent defLay))
                 (setq xrecCnt  (+ xrecCnt  (sccln:strip-xrecords-from-ename (vlax-vla-object->ename ent)))
                       xdataCnt (+ xdataCnt (sccln:strip-xdata-from-ename    (vlax-vla-object->ename ent))))
                )
                ;; Delete 3D staging gizmos, 5 MText cards, Zone boxes, Grid guides & Model Space VPFRAMEs
                ((or (= layNm stageU)
                     (= layNm zoneU)
                     (= layNm gridU)
                     (and (= layNm vpU) (= (strcase (vla-get-Name btr)) "*MODEL_SPACE"))
                     (sccln:is-stage-card-p ent)
                     (and (= oName "ACDBBLOCKREFERENCE")
                          (sccln:is-gizmo-block-p (vla-get-Name ent))))
                 (setq toDel (cons ent toDel))
                )
                ;; Strip all SCA2D XRecords & XData from surviving entities
                (T
                 (setq xrecCnt  (+ xrecCnt  (sccln:strip-xrecords-from-ename (vlax-vla-object->ename ent)))
                       xdataCnt (+ xdataCnt (sccln:strip-xdata-from-ename    (vlax-vla-object->ename ent))))
                )
              )
            )
          )
        )
        (foreach ent toDel
          (if (sca2d:safe-delete ent) (setq delCnt (1+ delCnt)))
        )
        ;; Strip XRecords on the BlockTableRecord itself
        (setq xrecCnt (+ xrecCnt (sccln:strip-xrecords-from-ename (vlax-vla-object->ename btr))))
      )
    )
  )

  ;; Strip XRecords on all Layout objects
  (vlax-for layObj (vla-get-Layouts doc)
    (if (sca2d:live-vla-p layObj)
      (setq xrecCnt (+ xrecCnt (sccln:strip-xrecords-from-ename (vlax-vla-object->ename layObj))))
    )
  )

  ;; [P2A] Rename surviving named blocks containing SCA2D (skip layouts, xrefs, anonymous blocks & gizmo defs)
  (vlax-for btr blocks
    (if (and (sca2d:live-vla-p btr)
             (= (vla-get-IsLayout btr) :vlax-false)
             (= (vla-get-IsXRef btr) :vlax-false))
      (progn
        (setq bName (vla-get-Name btr))
        (if (and (/= (substr bName 1 1) "*")
                 (wcmatch (strcase bName) "*SCA2D*")
                 (not (sccln:is-gizmo-block-p bName)))
          (progn
            (setq newName (sccln:strip-sca2d-name bName))
            (if (tblsearch "BLOCK" newName) (setq newName (sccln:unique-block-name newName)))
            (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Name (list btr newName))))
              (setq blkRenCnt (1+ blkRenCnt))
            )
          )
        )
      )
    )
  )

  ;; [P2B] Rename or merge surviving SCA2D-* layers (and clear layer descriptions)
  (setq layers (vla-get-Layers doc) layList nil)
  (vlax-for layObj layers
    (if (sca2d:live-vla-p layObj)
      (setq layList (cons (vla-get-Name layObj) layList))
    )
  )
  (foreach lName layList
    (if (and (wcmatch (strcase lName) "SCA2D-*")
             (not (member (strcase lName) (list stageU zoneU gridU vpU))))
      (progn
        (setq tgtLay (sccln:strip-sca2d-name lName)
              layObj (vl-catch-all-apply 'vla-Item (list layers lName)))
        (if (sca2d:live-vla-p layObj)
          (if (null (tblsearch "LAYER" tgtLay))
            (progn
              (vl-catch-all-apply 'vla-put-Description (list layObj ""))
              (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Name (list layObj tgtLay))))
                (setq layRenCnt (1+ layRenCnt))
              )
            )
            ;; Target layer exists -> move entities from lName onto tgtLay
            (progn
              (vlax-for btr blocks
                (if (and (sca2d:live-vla-p btr) (= (vla-get-IsXRef btr) :vlax-false))
                  (vlax-for ent btr
                    (if (and (sca2d:live-vla-p ent) (= (strcase (vla-get-Layer ent)) (strcase lName)))
                      (vl-catch-all-apply 'vla-put-Layer (list ent tgtLay))
                    )
                  )
                )
              )
              (setq layRenCnt (1+ layRenCnt))
            )
          )
        )
      )
    )
  )

  ;; [P3A] Clear sensitive DWGPROPS (Author/Comments/LastSavedBy/SCA2D custom props)
  (setq sumInfo (vl-catch-all-apply 'vla-get-SummaryInfo (list doc)))
  (if (sca2d:live-vla-p sumInfo)
    (progn
      (foreach prop '(vla-put-Author vla-put-Comments vla-put-HyperlinkBase vla-put-Keywords vla-put-LastSavedBy)
        (if (not (vl-catch-all-error-p (vl-catch-all-apply prop (list sumInfo ""))))
          (setq propCnt (1+ propCnt))
        )
      )
      (setq nCust (vl-catch-all-apply 'vla-NumCustomInfo (list sumInfo)))
      (if (and (numberp nCust) (> nCust 0))
        (progn
          (setq i 0 toDelCust nil)
          (while (< i nCust)
            (setq k nil v nil)
            (vl-catch-all-apply 'vla-GetCustomByIndex (list sumInfo i 'k 'v))
            (if (and (= (type k) 'STR) (wcmatch (strcase k) "*SCA2D*,*SC2D*"))
              (setq toDelCust (cons k toDelCust))
            )
            (setq i (1+ i))
          )
          (foreach k toDelCust
            (vl-catch-all-apply 'vla-RemoveCustomByKey (list sumInfo k))
            (setq propCnt (1+ propCnt))
          )
        )
      )
    )
  )

  (if (and (boundp 'scbuild:restore-layer-locks) lockedLayers)
    (scbuild:restore-layer-locks doc lockedLayers)
  )
  (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

  ;; [P3B] Deep Purge outside UndoStart/UndoEnd (AGENTS.md safety rule!)
  (if runPurgeP
    (progn
      (vl-catch-all-apply 'vl-cmdf (list "_.-PURGE" "_All" "*" "_No"))
      (vl-catch-all-apply 'vl-cmdf (list "_.-PURGE" "_Regapps" "*" "_No"))
      (if (fboundp 'scproj:drain-cmdactive) (scproj:drain-cmdactive))
    )
  )

  ;; [P3C] Zero-Trace Verification Audit
  (setq remLayers 0 remBlocks 0)
  (vlax-for layObj (vla-get-Layers doc)
    (if (wcmatch (strcase (vla-get-Name layObj)) "*SCA2D*") (setq remLayers (1+ remLayers)))
  )
  (vlax-for btr blocks
    (if (and (= (vla-get-IsLayout btr) :vlax-false) (wcmatch (strcase (vla-get-Name btr)) "*SCA2D*"))
      (setq remBlocks (1+ remBlocks))
    )
  )

  (princ (strcat "\n[SC2D-CLEAN DONE] Deleted " (itoa delCnt) " stage/gizmo/card/zone entity(s) | "
                 "Stripped " (itoa xrecCnt) " XRecord(s) & " (itoa xdataCnt) " XData app(s) | "
                 "Renamed " (itoa blkRenCnt) " block(s) & " (itoa layRenCnt) " layer(s) | "
                 "Cleared " (itoa propCnt) " DWGPROP(s)."))
  (princ (strcat "\n[SC2D-CLEAN AUDIT] Remaining *SCA2D* layers: " (itoa remLayers)
                 " | Remaining *SCA2D* blocks: " (itoa remBlocks)
                 (if (and (= remLayers 0) (= remBlocks 0)) "  -> ZERO-TRACE CLIENT READY!" "")))
  (list delCnt xrecCnt xdataCnt blkRenCnt layRenCnt remLayers remBlocks)
)

(defun c:SC2D-CLEAN ( / kw)
  (initget "Yes No")
  (setq kw (getkword "\n[SC2D-CLEAN] Strip ALL SCA2D gizmos, 5 cards, zones, XRecords & prefixes for client delivery? [Yes/No] <Yes>: "))
  (if (/= kw "No")
    (sccln:run-clean T)
    (princ "\n[SC2D-CLEAN] Cancelled.")
  )
  (princ)
)

(defun c:SC2D-CLIENT-CLEAN () (c:SC2D-CLEAN))

;;; ----------------------------------------------------------------------------
;;; SECTION 3: COLOR-8 HATCH COLLECTOR (SC2D-H2L / S2H2L — Legacy H2L Parity!)
;;;   Collects explicit ACI-8 section hatches across Model Space, Paper Space &
;;;   all non-Xref Block definitions onto layer "Hatch" (ByLayer, sent to back),
;;;   leaving ByLayer Elevation SOLID fills untouched on their material layers!
;;; ----------------------------------------------------------------------------
(defun sccln:is-explicit-color8-hatch-p (vlaObj / en ed c62)
  (and (sca2d:live-vla-p vlaObj)
       (= (strcase (vla-get-ObjectName vlaObj)) "ACDBHATCH")
       (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list vlaObj)))
       (not (vl-catch-all-error-p en))
       (setq ed (entget en))
       (null (assoc 420 ed))
       (setq c62 (cdr (assoc 62 ed)))
       (= c62 8))
)

(defun sccln:collect-color8-hatches (doc / layers layObj blocks btr movedList totalMoved contCnt ent)
  (setq totalMoved 0 contCnt 0
        layers     (vla-get-Layers doc))
  ;; Ensure layer "Hatch" exists (ACI 8, Continuous, LW 5 = 0.05mm, Plottable)
  (if (null (tblsearch "LAYER" "Hatch"))
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Add (list layers "Hatch")))
      (if (sca2d:live-vla-p layObj)
        (progn
          (vl-catch-all-apply 'vla-put-Color      (list layObj 8))
          (vl-catch-all-apply 'vla-put-Linetype   (list layObj "Continuous"))
          (vl-catch-all-apply 'vla-put-Lineweight (list layObj 5))
          (vl-catch-all-apply 'vla-put-Plottable  (list layObj :vlax-true))
        )
      )
    )
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Item (list layers "Hatch")))
      (if (sca2d:live-vla-p layObj)
        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      )
    )
  )

  (setq blocks (vla-get-Blocks doc))
  (vlax-for btr blocks
    (if (and (sca2d:live-vla-p btr) (= (vla-get-IsXRef btr) :vlax-false))
      (progn
        (setq movedList nil)
        (vlax-for ent btr
          (if (sccln:is-explicit-color8-hatch-p ent)
            (progn
              (vl-catch-all-apply 'vla-put-Layer (list ent "Hatch"))
              (if (fboundp 'scproj:r2l-set-color-bylayer)
                (scproj:r2l-set-color-bylayer ent)
                (vl-catch-all-apply 'vla-put-Color (list ent 256))
              )
              (vl-catch-all-apply 'vla-put-Linetype   (list ent "ByLayer"))
              (vl-catch-all-apply 'vla-put-Lineweight (list ent -1))
              (vl-catch-all-apply 'vlax-put-property  (list ent 'EntityTransparency "ByLayer"))
              (setq movedList  (cons ent movedList)
                    totalMoved (1+ totalMoved))
            )
          )
        )
        (if movedList
          (progn
            (setq contCnt (1+ contCnt))
            (if (fboundp 'scproj:set-draw-order)
              (scproj:set-draw-order btr movedList nil)
            )
          )
        )
      )
    )
  )
  (list totalMoved contCnt)
)

(defun c:SC2D-H2L ( / *error* doc oldCmd lockedLayers res nMoved nCont)
  (setq doc          (vla-get-ActiveDocument (vlax-get-acad-object))
        oldCmd       (getvar "CMDECHO")
        lockedLayers nil)
  (defun *error* (msg)
    (if (and (fboundp 'scbuild:restore-layer-locks) lockedLayers)
      (scbuild:restore-layer-locks doc lockedLayers)
    )
    (if oldCmd (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd)))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-H2L Error]: " msg))
    )
    (princ)
  )
  (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (setvar "CMDECHO" 0)
  (setq lockedLayers (if (fboundp 'scbuild:unlock-all-layers) (scbuild:unlock-all-layers doc) nil)
        res          (sccln:collect-color8-hatches doc)
        nMoved       (nth 0 res)
        nCont        (nth 1 res))
  (if (and (fboundp 'scbuild:restore-layer-locks) lockedLayers)
    (scbuild:restore-layer-locks doc lockedLayers)
  )
  (setq lockedLayers nil)
  (if (> nMoved 0)
    (vl-catch-all-apply 'vla-Regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
  )
  (setvar "CMDECHO" oldCmd)
  (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (if (> nMoved 0)
    (princ (strcat "\n[SC2D-H2L OK] Moved " (itoa nMoved) " explicit color-8 hatch(es) across "
                   (itoa nCont) " space/block(s) to layer \"Hatch\" (ByLayer, sent to back)."))
    (princ "\n[SC2D-H2L] No explicit color-8 hatches found in Model Space, Paper Space, or Blocks.")
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/13_SCA2D_Client_Clean.lsp] Zero-trace Client Cleaner & SC2D-H2L loaded.")
)
(princ)
