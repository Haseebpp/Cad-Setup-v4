;;; ============================================================================
;;; 15_A2D_Client_Clean.lsp - Complete A2D Footprint & Client-Delivery Cleaner
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Author : Antigravity
;;;
;;; Commands:
;;;   A2D-CLEAN        (Primary command)
;;;   A2CLEAN          (Short alias)
;;;   A2D-CLIENT-CLEAN (Descriptive alias)
;;;   HATCH2LAYER      (Standalone: collect all explicit color-8 hatches to layer Hatch)
;;;   H2L              (Short alias for HATCH2LAYER)
;;;
;;; What It Cleans (In-Place with Full Undo Support):
;;;   [P0] Deletes 3D staging gizmos (A2D_GVIEW_*, A2D_GSEC_*, A2D_GDET_*),
;;;        A2D-STAGE entities, Settings/R2L MText cards, Model Space view
;;;        meta-frames (A2D-VPFRAME), procedural ISO diagnostic stat lines,
;;;        and (optionally, default Yes) A2D auto-annotations (DIM/LEDR/ANNO).
;;;        Moves Paper Space VIEWPORTs off A2D-VPFRAME to Defpoints.
;;;   [P1] Strips all A2D Extension Dictionary XRecords (A2D_OWNER_HANDLE,
;;;        A2D_ANNO_VIEW, A2D_VIEW_TAG, A2D_VIEW_META, A2D_STAGE_META) from
;;;        all entities, blocks, and layouts, plus strips all A2D/R2L XData
;;;        (A2D_R2L_ORIG_RGB, A2D_R2L_REG_ROLE, A2D_R2L_GEN_HATCH,
;;;        A2D_R2L_SYNC_SIG, and any *A2D*/*R2L* APPID).
;;;   [P2] Renames all surviving A2D blocks and layers without the A2D prefix
;;;        (merging into existing target layers if already present), and clears
;;;        ALL layer descriptions and block descriptions.
;;;   [P3] Clears sensitive DWGPROPS (Author, LastSavedBy, Comments, Keywords,
;;;        HyperlinkBase, A2D/R2L custom props), removes unused layer filters,
;;;        warns on local-drive external references, runs deep PURGE (including
;;;        RegApps) + AUDIT, and prints a zero-trace verification report.
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: STRING & NAMING UTILITIES
;;; ----------------------------------------------------------------------------

;; Case-insensitive substring replacement
(defun a2cln:str-replace-ci (str old new / uStr uOld lenOld pos res)
  (setq uStr   (strcase str)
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

;; Strip all A2D- / A2D_ / A2D tokens from a block or layer name cleanly
(defun a2cln:strip-a2d-name (rawName / s prev)
  (setq s rawName)
  ;; Remove prefixed / suffixed / standalone A2D tokens
  (setq s (a2cln:str-replace-ci s "_A2D-" "_"))
  (setq s (a2cln:str-replace-ci s "_A2D_" "_"))
  (setq s (a2cln:str-replace-ci s "-A2D-" "-"))
  (setq s (a2cln:str-replace-ci s "-A2D_" "-"))
  (setq s (a2cln:str-replace-ci s "A2D-"  ""))
  (setq s (a2cln:str-replace-ci s "A2D_"  ""))
  (setq s (a2cln:str-replace-ci s "-A2D"  ""))
  (setq s (a2cln:str-replace-ci s "_A2D"  ""))
  (setq s (a2cln:str-replace-ci s "A2D"   ""))
  ;; Collapse repeated separators
  (setq prev "")
  (while (/= s prev)
    (setq prev s
          s (a2cln:str-replace-ci s "__" "_")
          s (a2cln:str-replace-ci s "--" "-")
          s (a2cln:str-replace-ci s "_-" "_")
          s (a2cln:str-replace-ci s "-_" "_"))
  )
  ;; Trim leading/trailing separators and spaces
  (setq s (vl-string-trim " _-" s))
  (if (= s "") "CLEANED" s)
)

;; Generate a unique symbol table name (BLOCK) if desired name already exists
(defun a2cln:unique-block-name (baseName / cand idx)
  (setq cand baseName idx 1)
  (while (tblsearch "BLOCK" cand)
    (setq cand (strcat baseName "_" (itoa idx))
          idx  (1+ idx))
  )
  cand
)

;; Safely delete a VLA object
(defun a2cln:safe-delete (vlaObj)
  (if (and vlaObj (not (vlax-erased-p vlaObj)))
    (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Delete (list vlaObj))))
    nil
  )
)

;; Ensure a non-plotting layer exists for Paper Space viewports (Defpoints)
(defun a2cln:ensure-vp-layer (doc / layers layObj)
  (setq layers (vla-get-Layers doc))
  (if (null (tblsearch "LAYER" "Defpoints"))
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Add (list layers "Defpoints")))
      (if (and layObj (not (vl-catch-all-error-p layObj)))
        (vl-catch-all-apply 'vla-put-Plottable (list layObj :vlax-false))
      )
    )
  )
  "Defpoints"
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: METADATA INSPECTION & STRIPPING (XRECORD + XDATA)
;;; ----------------------------------------------------------------------------

(setq *A2CLN-XRECORD-KEYS*
  '("A2D_OWNER_HANDLE"
    "A2D_ANNO_VIEW"
    "A2D_VIEW_TAG"
    "A2D_VIEW_META"
    "A2D_STAGE_META"
    "A2D_STAGE_ORIGIN"
    "A2D_STEP_LINK"
    "A2D_SC_LINK"
    "A2D_ZONE_META"
    "A2D_COMP_META"
    "A2D_3D_SIG"))

(setq *A2CLN-XDATA-APPS*
  '("A2D_R2L_ORIG_RGB"
    "A2D_R2L_REG_ROLE"
    "A2D_R2L_GEN_HATCH"
    "A2D_R2L_SYNC_SIG"))

;; Check whether an ename has a specific XRecord key in its extension dictionary
(defun a2cln:has-xrecord-p (ename key / ed extDict)
  (if (and ename
           (setq ed (entget ename))
           (setq extDict (cdr (assoc 360 ed))))
    (not (null (dictsearch extDict key)))
    nil
  )
)

;; Remove all A2D XRecords from an ename's extension dictionary; returns count removed
(defun a2cln:strip-xrecords-from-ename (ename / ed extDict cnt k)
  (setq cnt 0)
  (if (and ename
           (setq ed (entget ename))
           (setq extDict (cdr (assoc 360 ed))))
    (progn
      ;; Remove known keys
      (foreach k *A2CLN-XRECORD-KEYS*
        (if (dictsearch extDict k)
          (progn
            (vl-catch-all-apply 'dictremove (list extDict k))
            (setq cnt (1+ cnt))
          )
        )
      )
      ;; Also catch any other *A2D* or *R2L* keys in the extension dictionary
      (foreach pair (entget extDict)
        (if (and (= (car pair) 3)
                 (wcmatch (strcase (cdr pair)) "*A2D*,*R2L*"))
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

;; Strip all *A2D* / *R2L* XData applications from an ename; returns count stripped
(defun a2cln:strip-xdata-from-ename (ename / ed xdList cnt appGrp appName uApp)
  (setq cnt 0)
  (if (and ename (setq ed (entget ename '("*"))))
    (if (setq xdList (cdr (assoc -3 ed)))
      (foreach appGrp xdList
        (setq appName (car appGrp)
              uApp    (strcase appName))
        (if (or (member uApp *A2CLN-XDATA-APPS*)
                (wcmatch uApp "*A2D*,*R2L*"))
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

;;; ----------------------------------------------------------------------------
;;; SECTION 3: ENTITY CLASSIFICATION FOR P0 DELETION
;;; ----------------------------------------------------------------------------

;; Returns T if MTEXT/TEXT is an A2D control card or procedural diagnostic stat line
(defun a2cln:is-a2d-card-or-stat-text-p (vlaObj objName / txt uTxt)
  (if (or (= objName "AcDbMText") (= objName "AcDbText"))
    (progn
      (setq txt (vl-catch-all-apply 'vla-get-TextString (list vlaObj)))
      (if (and txt (not (vl-catch-all-error-p txt)))
        (progn
          (setq uTxt (strcase txt))
          (or (wcmatch uTxt "*AUTO2DPROJECTOR*")
              (wcmatch uTxt "*R2L SETTINGS*")
              (wcmatch uTxt "*ASSEMBLY DRAWING SETTINGS*")
              (wcmatch uTxt "*COMPONENT SEGREGATION*")
              (and (wcmatch uTxt "*ELONG:*") (wcmatch uTxt "*FLAT:*"))
              (and (wcmatch uTxt "*FILL:*%*") (wcmatch uTxt "*|*")))
        )
        nil
      )
    )
    nil
  )
)

;; Returns T if INSERT is a 3D staging gizmo block
(defun a2cln:is-stage-gizmo-p (vlaObj objName / bName uName)
  (if (= objName "AcDbBlockReference")
    (progn
      (setq bName (vl-catch-all-apply 'vla-get-EffectiveName (list vlaObj)))
      (if (or (null bName) (vl-catch-all-error-p bName))
        (setq bName (vl-catch-all-apply 'vla-get-Name (list vlaObj)))
      )
      (if (and bName (not (vl-catch-all-error-p bName)))
        (progn
          (setq uName (strcase bName))
          (wcmatch uName "A2D_GVIEW*,A2D_GSEC*,A2D_GDET*")
        )
        nil
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: CLIENT-DELIVERY HYGIENE HELPERS (DWGPROPS, FILTERS, XREF AUDIT)
;;; ----------------------------------------------------------------------------

;; Clear internal metadata from DWGPROPS (SummaryInfo)
(defun a2cln:clear-dwgprops (doc / sumInfo cnt nCust i key val toDel)
  (setq cnt 0)
  (setq sumInfo (vl-catch-all-apply 'vla-get-SummaryInfo (list doc)))
  (if (and sumInfo (not (vl-catch-all-error-p sumInfo)))
    (progn
      (foreach prop '(vla-put-Author vla-put-Comments vla-put-HyperlinkBase
                      vla-put-Keywords vla-put-LastSavedBy)
        (if (not (vl-catch-all-error-p (vl-catch-all-apply prop (list sumInfo ""))))
          (setq cnt (1+ cnt))
        )
      )
      ;; Remove any custom properties mentioning A2D or R2L
      (setq nCust (vl-catch-all-apply 'vla-NumCustomInfo (list sumInfo)))
      (if (and (numberp nCust) (> nCust 0))
        (progn
          (setq i 0 toDel nil)
          (while (< i nCust)
            (setq key nil val nil)
            (vl-catch-all-apply 'vla-GetCustomByIndex (list sumInfo i 'key 'val))
            (if (and (eq (type key) 'STR)
                     (wcmatch (strcase key) "*A2D*,*R2L*"))
              (setq toDel (cons key toDel))
            )
            (setq i (1+ i))
          )
          (foreach k toDel
            (vl-catch-all-apply 'vla-RemoveCustomByKey (list sumInfo k))
            (setq cnt (1+ cnt))
          )
        )
      )
    )
  )
  cnt
)

;; Remove unused layer filters from the Layer Table extension dictionary
(defun a2cln:clear-layer-filters ( / layTblEnt ed extDict cnt)
  (setq cnt 0)
  (if (and (setq layTblEnt (tblobjname "LAYER" "0"))
           (setq layTblEnt (cdr (assoc 330 (entget layTblEnt))))
           (setq ed (entget layTblEnt))
           (setq extDict (cdr (assoc 360 ed))))
    (foreach dictKey '("ACAD_LAYERFILTERS" "ACLYDICTIONARY")
      (if (dictsearch extDict dictKey)
        (progn
          (vl-catch-all-apply 'dictremove (list extDict dictKey))
          (setq cnt (1+ cnt))
        )
      )
    )
  )
  cnt
)

;; Audit external references (Xrefs, Images, Underlays) for local drive paths
(defun a2cln:check-local-ext-paths (doc / warnings blk p imgDict pair imgEnt ed)
  (setq warnings nil)
  ;; 1. Xref blocks
  (vlax-for blk (vla-get-Blocks doc)
    (if (= (vla-get-IsXRef blk) :vlax-true)
      (progn
        (setq p (vl-catch-all-apply 'vla-get-Path (list blk)))
        (if (and (eq (type p) 'STR) (wcmatch (strcase p) "?:\\*"))
          (setq warnings (cons (strcat "XREF [" (vla-get-Name blk) "] -> " p) warnings))
        )
      )
    )
  )
  ;; 2. Image / PDF / DWF / DGN definitions
  (foreach dictName '("ACAD_IMAGE_DICT" "ACAD_PDFDEFINITIONS" "ACAD_DWFDEFINITIONS" "ACAD_DGNDEFINITIONS")
    (if (setq imgDict (dictsearch (namedobjdict) dictName))
      (foreach pair imgDict
        (if (= (car pair) 350)
          (progn
            (setq imgEnt (cdr pair)
                  ed     (entget imgEnt)
                  p      (cdr (assoc 1 ed)))
            (if (and (eq (type p) 'STR) (wcmatch (strcase p) "?:\\*"))
              (setq warnings (cons (strcat dictName " -> " p) warnings))
            )
          )
        )
      )
    )
  )
  (reverse warnings)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4B: COLOR-8 HATCH COLLECTOR (EXPLICIT ACI 8 -> LAYER "Hatch")
;;; ----------------------------------------------------------------------------

;; Ensure layer "Hatch" exists (keeps existing properties if already present).
;; When newly created: Color 8, Continuous, Lineweight 0.05mm, Transp 0%, Plot Yes.
(defun a2cln:ensure-hatch-layer (doc / layers layObj)
  (setq layers (vla-get-Layers doc))
  (if (null (tblsearch "LAYER" "Hatch"))
    (progn
      (setq layObj (vl-catch-all-apply 'vla-Add (list layers "Hatch")))
      (if (and layObj (not (vl-catch-all-error-p layObj)))
        (progn
          (vl-catch-all-apply 'vla-put-Color      (list layObj 8))
          (vl-catch-all-apply 'vla-put-Linetype   (list layObj "Continuous"))
          (vl-catch-all-apply 'vla-put-Lineweight (list layObj 5)) ;; 0.05mm
          (vl-catch-all-apply 'vla-put-Plottable  (list layObj :vlax-true))
          (vl-catch-all-apply 'vla-put-Description (list layObj ""))
        )
      )
    )
  )
  "Hatch"
)

;; Returns T if vlaObj is an AcDbHatch with explicit entity color = ACI 8
;; (excludes ByLayer, ByBlock, and TrueColor RGB overrides).
(defun a2cln:is-explicit-color8-hatch-p (vlaObj / ename ed c62)
  (if (= (vla-get-ObjectName vlaObj) "AcDbHatch")
    (progn
      (setq ename (vl-catch-all-apply 'vlax-vla-object->ename (list vlaObj)))
      (if (and ename (not (vl-catch-all-error-p ename)) (setq ed (entget ename)))
        (progn
          (setq c62 (cdr (assoc 62 ed)))
          (and (= c62 8) (null (assoc 420 ed)))
        )
        nil
      )
    )
    nil
  )
)

;; Move hatch to target layer and reset Color, Linetype, Lineweight, and
;; Transparency to ByLayer (does NOT touch PlotStyleName / plot color).
(defun a2cln:reset-hatch-bylayer (vlaObj layName)
  (vl-catch-all-apply 'vla-put-Layer              (list vlaObj layName))
  (vl-catch-all-apply 'vla-put-Color              (list vlaObj 256))       ;; ByLayer
  (vl-catch-all-apply 'vla-put-Linetype           (list vlaObj "ByLayer"))
  (vl-catch-all-apply 'vla-put-Lineweight         (list vlaObj -1))        ;; acLnWtByLayer
  (vl-catch-all-apply 'vla-put-EntityTransparency (list vlaObj "ByLayer"))
  T
)

;; Send a list of VLA entities to the bottom of draw order inside blkDef
;; (works in Model Space, Paper Space, and inside Block definitions).
(defun a2cln:send-to-back (blkDef objList / extDict sortTbl sa)
  (if (and blkDef objList)
    (progn
      (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list blkDef)))
      (if (and extDict (not (vl-catch-all-error-p extDict)))
        (progn
          (setq sortTbl (vl-catch-all-apply 'vla-Item (list extDict "ACAD_SORTENTS")))
          (if (or (null sortTbl) (vl-catch-all-error-p sortTbl))
            (setq sortTbl (vl-catch-all-apply 'vla-AddObject
                            (list extDict "ACAD_SORTENTS" "AcDbSortentsTable")))
          )
          (if (and sortTbl (not (vl-catch-all-error-p sortTbl)))
            (progn
              (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objList)))))
              (vlax-safearray-fill sa objList)
              (vl-catch-all-apply 'vla-MoveToBottom (list sortTbl sa))
            )
          )
        )
      )
    )
  )
)

;; Collect all explicit color-8 hatches across Model Space, Paper Space, and
;; all non-Xref Block definitions onto layer "Hatch" with full ByLayer properties,
;; and send them to the back of draw order inside each space/block.
;; Assumes layers are already unlocked. Returns (list nMoved nContainers).
(defun a2cln:collect-color8-hatches (doc / blocks blkGroups blkDef blkTargets
                                           entObj grp nMoved nContainers hLay)
  (setq blocks      (vla-get-Blocks doc)
        blkGroups   nil
        nMoved      0
        nContainers 0)
  (vlax-for blkDef blocks
    (if (= (vla-get-IsXRef blkDef) :vlax-false)
      (progn
        (setq blkTargets nil)
        (vlax-for entObj blkDef
          (if (a2cln:is-explicit-color8-hatch-p entObj)
            (setq blkTargets (cons entObj blkTargets))
          )
        )
        (if blkTargets
          (setq blkGroups   (cons (cons blkDef blkTargets) blkGroups)
                nContainers (1+ nContainers))
        )
      )
    )
  )
  (if blkGroups
    (progn
      (setq hLay (a2cln:ensure-hatch-layer doc))
      (foreach grp blkGroups
        (setq blkDef     (car grp)
              blkTargets (cdr grp))
        (foreach entObj blkTargets
          (a2cln:reset-hatch-bylayer entObj hLay)
          (setq nMoved (1+ nMoved))
        )
        (a2cln:send-to-back blkDef blkTargets)
      )
    )
  )
  (list nMoved nContainers)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: MAIN COMMAND - C:A2D-CLEAN (Aliases: A2CLEAN, A2D-CLIENT-CLEAN)
;;; ----------------------------------------------------------------------------

(defun c:A2D-CLEAN ( / *error* doc blocks layers oldCmd oldLay oldTile
                       kwAnno delAnno kwPurge doPurge kwBay delBay hasBayComps
                       lockedLayers layList layObj layName uLay
                       blkList blkDef blkName isModel isLayout
                       entList entObj objName ename entLay uEntLay vpLay
                       toDelete nDelStage nDelFrame nDelAnno nDelStat nMovedVP
                       nXRec nXData layDict pair layObjEnt
                       nHatchMoved hRes
                       nBlkRen nBlkDesc nLayRen nLayMerge nLayDesc
                       newName mergeMap targetLay
                       nDwgProps nFilters extWarns
                       remLay remBlk remApp appRec)

  ;; Local error handler
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-CLEAN ERR] " msg))
    )
    ;; Restore lock states for any still-existing layers
    (if lockedLayers
      (foreach ln lockedLayers
        (if (tblsearch "LAYER" ln)
          (vl-catch-all-apply 'vla-put-Lock
            (list (vla-Item (vla-get-Layers doc) ln) :vlax-true))
        )
      )
    )
    (if oldCmd  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd)))
    (if (and oldLay (tblsearch "LAYER" oldLay))
      (vl-catch-all-apply 'setvar (list "CLAYER" oldLay))
    )
    (if doc (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (princ)
  )

  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        blocks (vla-get-Blocks doc)
        layers (vla-get-Layers doc))

  ;; User prompts (fast defaults: Enter, Enter)
  (initget "Yes No")
  (setq kwAnno (getkword "\n[A2D-CLEAN] Delete A2D auto-annotations (DIM/LEDR/ANNO)? [Yes/No] <Yes>: "))
  (setq delAnno (if (or (null kwAnno) (= kwAnno "Yes")) T nil))

  (initget "Yes No")
  (setq kwPurge (getkword "\n[A2D-CLEAN] Run deep PURGE (incl. RegApps) & AUDIT at end? [Yes/No] <Yes>: "))
  (setq doPurge (if (or (null kwPurge) (= kwPurge "Yes")) T nil))

  ;; Optional prompt only if dismantled 3D component bay copies exist in this drawing
  (setq hasBayComps (and (fboundp 'dism:collect-live-components)
                         (not (null (dism:collect-live-components nil))))
        delBay      nil)
  (if hasBayComps
    (progn
      (initget "Yes No")
      (setq kwBay  (getkword "\n[A2D-CLEAN] Delete dismantled 3D component bay copies? [Yes/No] <Yes>: ")
            delBay (if (or (null kwBay) (= kwBay "Yes")) T nil))
    )
  )

  ;; Save environment & start single Undo mark
  (setq oldCmd  (getvar "CMDECHO")
        oldLay  (getvar "CLAYER")
        oldTile (getvar "TILEMODE"))
  (vla-StartUndoMark doc)
  (setvar "CMDECHO" 0)
  (setvar "CLAYER" "0")

  ;; Counters
  (setq nDelStage 0 nDelFrame 0 nDelAnno 0 nDelStat 0 nMovedVP 0
        nXRec 0 nXData 0 nHatchMoved 0
        nBlkRen 0 nBlkDesc 0 nLayRen 0 nLayMerge 0 nLayDesc 0
        lockedLayers nil mergeMap nil)

  (princ "\n[A2D-CLEAN] Starting full A2D footprint & client-delivery cleanup...")

  ;; --------------------------------------------------------------------------
  ;; PRE-FLIGHT: Unlock all layers temporarily so edits/deletes never fail
  ;; --------------------------------------------------------------------------
  (vlax-for layObj layers
    (if (= (vla-get-Lock layObj) :vlax-true)
      (progn
        (setq lockedLayers (cons (vla-get-Name layObj) lockedLayers))
        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      )
    )
  )

  (setq vpLay (a2cln:ensure-vp-layer doc))

  ;; --------------------------------------------------------------------------
  ;; STEP 1 & 2 (P0): Delete Staging Gizmos, Cards, Meta-Frames & Auto-Anno
  ;; STEP 3     (P1): Strip XRecords & XData across ALL layouts & blocks
  ;; --------------------------------------------------------------------------
  (setq blkList nil)
  (vlax-for blkDef blocks
    (if (= (vla-get-IsXRef blkDef) :vlax-false)
      (setq blkList (cons blkDef blkList))
    )
  )

  (foreach blkDef blkList
    (setq blkName  (strcase (vla-get-Name blkDef))
          isModel  (= blkName "*MODEL_SPACE")
          isLayout (= (vla-get-IsLayout blkDef) :vlax-true)
          entList  nil
          toDelete nil)

    ;; Snapshot entities before mutating
    (vlax-for entObj blkDef
      (setq entList (cons entObj entList))
    )

    (foreach entObj entList
      (setq objName (vla-get-ObjectName entObj)
            ename   (vl-catch-all-apply 'vlax-vla-object->ename (list entObj))
            entLay  (vl-catch-all-apply 'vla-get-Layer (list entObj))
            uEntLay (if (eq (type entLay) 'STR) (strcase entLay) ""))

      (if (vl-catch-all-error-p ename) (setq ename nil))

      (cond
        ;; 1a. Staging layer, zone boxes, staging gizmos, or A2D_STAGE_META / A2D_ZONE_META
        ((or (= uEntLay "A2D-STAGE")
             (= uEntLay "A2D-ZONE")
             (a2cln:is-stage-gizmo-p entObj objName)
             (a2cln:has-xrecord-p ename "A2D_STAGE_META")
             (a2cln:has-xrecord-p ename "A2D_ZONE_META")
             (and delBay (a2cln:has-xrecord-p ename "A2D_COMP_META")))
         (setq toDelete  (cons entObj toDelete)
               nDelStage (1+ nDelStage))
        )

        ;; 1b. Settings/R2L cards or procedural ISO diagnostic stat texts
        ((a2cln:is-a2d-card-or-stat-text-p entObj objName)
         (setq toDelete (cons entObj toDelete)
               nDelStat (1+ nDelStat))
        )

        ;; 1c. A2D-VPFRAME handling: preserve Paper Space VIEWPORTs, delete meta-frames
        ((or (= uEntLay "A2D-VPFRAME")
             (a2cln:has-xrecord-p ename "A2D_VIEW_META"))
         (if (and (not isModel) (= objName "AcDbViewport"))
           (progn
             (vl-catch-all-apply 'vla-put-Layer (list entObj vpLay))
             (setq nMovedVP (1+ nMovedVP))
             ;; Strip any metadata on the surviving viewport
             (if ename
               (setq nXRec  (+ nXRec  (a2cln:strip-xrecords-from-ename ename))
                     nXData (+ nXData (a2cln:strip-xdata-from-ename ename)))
             )
           )
           (setq toDelete  (cons entObj toDelete)
                 nDelFrame (1+ nDelFrame))
         )
        )

        ;; 2. Auto-generated annotations (when delAnno = T)
        ((and delAnno
              (or (member uEntLay '("A2D-DIM" "A2D-LEDR" "A2D-ANNO"))
                  (a2cln:has-xrecord-p ename "A2D_ANNO_VIEW")))
         (setq toDelete (cons entObj toDelete)
               nDelAnno (1+ nDelAnno))
        )

        ;; 3. Surviving entity: strip all A2D XRecords & A2D/R2L XData
        (T
         (if ename
           (setq nXRec  (+ nXRec  (a2cln:strip-xrecords-from-ename ename))
                 nXData (+ nXData (a2cln:strip-xdata-from-ename ename)))
         )
        )
      )
    )

    ;; Execute deferred deletions for this block/layout
    (foreach entObj toDelete
      (a2cln:safe-delete entObj)
    )
  )

  ;; Strip A2D XRecords from all Layout objects in ACAD_LAYOUT dictionary
  (if (setq layDict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
    (foreach pair layDict
      (if (= (car pair) 350)
        (progn
          (setq layObjEnt (cdr pair)
                nXRec     (+ nXRec  (a2cln:strip-xrecords-from-ename layObjEnt))
                nXData    (+ nXData (a2cln:strip-xdata-from-ename layObjEnt)))
        )
      )
    )
  )

  ;; Strip A2D_MASTER_SCHEMA dictionary from Named Object Dictionary
  (if (dictsearch (namedobjdict) "A2D_MASTER_SCHEMA")
    (progn
      (vl-catch-all-apply 'dictremove (list (namedobjdict) "A2D_MASTER_SCHEMA"))
      (setq nXRec (1+ nXRec))
    )
  )

  ;; --------------------------------------------------------------------------
  ;; STEP 3B (P2): Collect all explicit color-8 hatches onto layer "Hatch"
  ;;               with full ByLayer properties (MS, PS & inside Blocks)
  ;; --------------------------------------------------------------------------
  (setq hRes        (a2cln:collect-color8-hatches doc)
        nHatchMoved (car hRes))

  ;; --------------------------------------------------------------------------
  ;; STEP 4 (P2): Delete unused gizmo block defs, rename surviving A2D blocks,
  ;;              and clear ALL block descriptions
  ;; --------------------------------------------------------------------------
  (setq blkList nil)
  (vlax-for blkDef blocks
    (if (and (= (vla-get-IsLayout blkDef) :vlax-false)
             (= (vla-get-IsXRef blkDef) :vlax-false)
             (not (wcmatch (vla-get-Name blkDef) "`*?*")))
      (setq blkList (cons blkDef blkList))
    )
  )

  (foreach blkDef blkList
    (setq blkName (vla-get-Name blkDef))
    ;; Clear block description/comments
    (if (and (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-get-Comments (list blkDef))))
             (/= (vla-get-Comments blkDef) ""))
      (progn
        (vl-catch-all-apply 'vla-put-Comments (list blkDef ""))
        (setq nBlkDesc (1+ nBlkDesc))
      )
    )
    ;; Delete staging gizmo block definitions directly if unused
    (if (wcmatch (strcase blkName) "A2D_GVIEW*,A2D_GSEC*,A2D_GDET*")
      (a2cln:safe-delete blkDef)
      ;; Otherwise, strip A2D from block name if present
      (if (wcmatch (strcase blkName) "*A2D*")
        (progn
          (setq newName (a2cln:unique-block-name (a2cln:strip-a2d-name blkName)))
          (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Name (list blkDef newName))))
            (setq nBlkRen (1+ nBlkRen))
          )
        )
      )
    )
  )

  ;; --------------------------------------------------------------------------
  ;; STEP 5 (P2): Clear ALL Layer Descriptions & Rename/Merge A2D Layers
  ;; --------------------------------------------------------------------------
  (setq layList nil)
  (vlax-for layObj layers
    (setq layList (cons layObj layList))
  )

  ;; 5a. Clear descriptions on ALL layers in the drawing
  (foreach layObj layList
    (if (and (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-get-Description (list layObj))))
             (/= (vla-get-Description layObj) ""))
      (progn
        (vl-catch-all-apply 'vla-put-Description (list layObj ""))
        (setq nLayDesc (1+ nLayDesc))
      )
    )
  )

  ;; 5b. Rename A2D-* layers (or schedule merge if target layer already exists)
  (foreach layObj layList
    (setq layName (vla-get-Name layObj)
          uLay    (strcase layName))
    (if (and (wcmatch uLay "*A2D*")
             (not (wcmatch uLay "*|*"))) ;; skip Xref-dependent layers
      (cond
        ;; Tool-only layers: map any stray survivor to "0" so layer can be purged
        ((or (= uLay "A2D-STAGE") (= uLay "A2D-VPFRAME") (= uLay "A2D-ZONE"))
         (setq mergeMap (cons (cons uLay "0") mergeMap))
        )
        ;; Deliverable layers: strip A2D- prefix
        (T
         (setq newName (a2cln:strip-a2d-name layName))
         (if (null (tblsearch "LAYER" newName))
           (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Name (list layObj newName))))
             (setq nLayRen (1+ nLayRen))
           )
           ;; Target layer already exists -> merge entities onto target layer
           (setq mergeMap  (cons (cons uLay newName) mergeMap)
                 nLayMerge (1+ nLayMerge))
         )
        )
      )
    )
  )

  ;; 5c. Apply layer merges across every block/layout if any target layers collided
  (if mergeMap
    (vlax-for blkDef blocks
      (if (= (vla-get-IsXRef blkDef) :vlax-false)
        (vlax-for entObj blkDef
          (setq entLay (vl-catch-all-apply 'vla-get-Layer (list entObj)))
          (if (and (eq (type entLay) 'STR)
                   (setq targetLay (cdr (assoc (strcase entLay) mergeMap))))
            (vl-catch-all-apply 'vla-put-Layer (list entObj targetLay))
          )
        )
      )
    )
  )

  ;; --------------------------------------------------------------------------
  ;; STEP 6 (P3): Client-Delivery Hygiene (DWGPROPS, Filters, Purge, Audit)
  ;; --------------------------------------------------------------------------
  (setq nDwgProps (a2cln:clear-dwgprops doc)
        nFilters  (a2cln:clear-layer-filters)
        extWarns  (a2cln:check-local-ext-paths doc))

  ;; Restore lock states (mapping renamed layers if needed)
  (foreach ln lockedLayers
    (cond
      ((tblsearch "LAYER" ln)
       (vl-catch-all-apply 'vla-put-Lock (list (vla-Item layers ln) :vlax-true))
      )
      ((and (wcmatch (strcase ln) "*A2D*")
            (tblsearch "LAYER" (a2cln:strip-a2d-name ln)))
       (vl-catch-all-apply 'vla-put-Lock
         (list (vla-Item layers (a2cln:strip-a2d-name ln)) :vlax-true))
      )
    )
  )
  (setq lockedLayers nil)

  ;; Deep Purge & Audit
  (if doPurge
    (progn
      ;; Purge unused RegApps (removes A2D_R2L_* APPIDs)
      (vl-catch-all-apply 'vl-cmdf (list "_.-PURGE" "_R" "*" "_N"))
      ;; Two-pass full purge to clear nested unused blocks, layers, styles
      (vl-catch-all-apply 'vla-PurgeAll (list doc))
      (vl-catch-all-apply 'vla-PurgeAll (list doc))
      (vl-catch-all-apply 'vl-cmdf (list "_.-PURGE" "_A" "*" "_N"))
      ;; Audit database integrity
      (vl-catch-all-apply 'vl-cmdf (list "_.AUDIT" "_Y"))
    )
  )

  ;; --------------------------------------------------------------------------
  ;; STEP 7: ZERO-TRACE VERIFICATION AUDIT & SUMMARY REPORT
  ;; --------------------------------------------------------------------------
  (setq remLay 0 remBlk 0 remApp 0)
  (vlax-for layObj layers
    (if (and (wcmatch (strcase (vla-get-Name layObj)) "*A2D*")
             (not (wcmatch (vla-get-Name layObj) "*|*")))
      (setq remLay (1+ remLay))
    )
  )
  (vlax-for blkDef blocks
    (if (and (= (vla-get-IsLayout blkDef) :vlax-false)
             (= (vla-get-IsXRef blkDef) :vlax-false)
             (wcmatch (strcase (vla-get-Name blkDef)) "*A2D*"))
      (setq remBlk (1+ remBlk))
    )
  )
  (setq appRec (tblnext "APPID" T))
  (while appRec
    (if (wcmatch (strcase (cdr (assoc 2 appRec))) "*A2D*,*R2L*")
      (setq remApp (1+ remApp))
    )
    (setq appRec (tblnext "APPID"))
  )

  ;; Regenerate viewports if hatches were reordered/moved
  (if (> nHatchMoved 0)
    (vl-catch-all-apply 'vla-Regen (list doc acAllViewports))
  )

  ;; Restore system variables & end Undo mark
  (setvar "CMDECHO" oldCmd)
  (setvar "CLAYER" "0")
  (vla-EndUndoMark doc)

  ;; Print crisp summary report
  (princ "\n=================================================================")
  (princ "\n  A2D CLIENT-DELIVERY CLEANUP COMPLETE")
  (princ "\n=================================================================")
  (princ (strcat "\n  [P0] Staging gizmos/cards deleted : " (itoa nDelStage)))
  (princ (strcat "\n  [P0] Settings/stat texts deleted  : " (itoa nDelStat)))
  (princ (strcat "\n  [P0] Meta-frames deleted          : " (itoa nDelFrame)))
  (princ (strcat "\n  [P0] Paper Space VPs moved safely : " (itoa nMovedVP)))
  (princ (strcat "\n  [P0] Auto-annotations deleted     : " (itoa nDelAnno)))
  (princ (strcat "\n  [P1] Extension XRecords stripped  : " (itoa nXRec)))
  (princ (strcat "\n  [P1] Entity XData apps stripped   : " (itoa nXData)))
  (princ (strcat "\n  [P2] Color-8 hatches -> Hatch     : " (itoa nHatchMoved)))
  (princ (strcat "\n  [P2] Blocks renamed (no A2D)      : " (itoa nBlkRen)))
  (princ (strcat "\n  [P2] Block descriptions cleared   : " (itoa nBlkDesc)))
  (princ (strcat "\n  [P2] Layers renamed / merged      : " (itoa nLayRen) " / " (itoa nLayMerge)))
  (princ (strcat "\n  [P2] Layer descriptions cleared   : " (itoa nLayDesc)))
  (princ (strcat "\n  [P3] DWGPROPS / Filters cleared   : " (itoa nDwgProps) " / " (itoa nFilters)))
  (princ "\n-----------------------------------------------------------------")
  (if (= (+ remLay remBlk remApp) 0)
    (princ "\n  [VERIFY OK] ZERO A2D / R2L traces remain in Layers, Blocks, or RegApps!")
    (princ (strcat "\n  [VERIFY WARN] Remaining -> Layers: " (itoa remLay)
                   " | Blocks: " (itoa remBlk)
                   " | RegApps: " (itoa remApp)
                   " (run PURGE again if needed)"))
  )
  (if extWarns
    (progn
      (princ "\n  [LOCAL PATH WARNINGS - Check before sharing with client]:")
      (foreach w extWarns (princ (strcat "\n    ! " w)))
    )
  )
  (princ "\n=================================================================\n")
  (princ)
)

;; Short aliases
(defun c:A2CLEAN () (c:A2D-CLEAN))
(defun c:A2D-CLIENT-CLEAN () (c:A2D-CLEAN))

;;; ----------------------------------------------------------------------------
;;; SECTION 6: STANDALONE COMMAND - C:HATCH2LAYER (Alias: H2L)
;;; Collects all explicit color-8 hatches (MS, PS & Blocks) onto layer "Hatch"
;;; with full ByLayer properties (Color, Linetype, Lineweight, Transp, PlotStyle).
;;; ----------------------------------------------------------------------------

(defun c:HATCH2LAYER ( / *error* doc layers oldCmd lockedLayers layObj hRes nMoved nCont)
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[HATCH2LAYER ERR] " msg))
    )
    (if lockedLayers
      (foreach ln lockedLayers
        (if (tblsearch "LAYER" ln)
          (vl-catch-all-apply 'vla-put-Lock
            (list (vla-Item (vla-get-Layers doc) ln) :vlax-true))
        )
      )
    )
    (if oldCmd (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd)))
    (if doc (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (princ)
  )

  (setq doc          (vla-get-ActiveDocument (vlax-get-acad-object))
        layers       (vla-get-Layers doc)
        oldCmd       (getvar "CMDECHO")
        lockedLayers nil)

  (vla-StartUndoMark doc)
  (setvar "CMDECHO" 0)

  ;; Temporarily unlock all layers so hatches on locked layers can be updated
  (vlax-for layObj layers
    (if (= (vla-get-Lock layObj) :vlax-true)
      (progn
        (setq lockedLayers (cons (vla-get-Name layObj) lockedLayers))
        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
      )
    )
  )

  (setq hRes   (a2cln:collect-color8-hatches doc)
        nMoved (car hRes)
        nCont  (cadr hRes))

  ;; Restore previously locked layers
  (foreach ln lockedLayers
    (if (tblsearch "LAYER" ln)
      (vl-catch-all-apply 'vla-put-Lock (list (vla-Item layers ln) :vlax-true))
    )
  )
  (setq lockedLayers nil)

  (if (> nMoved 0)
    (vl-catch-all-apply 'vla-Regen (list doc acAllViewports))
  )

  (setvar "CMDECHO" oldCmd)
  (vla-EndUndoMark doc)

  (if (> nMoved 0)
    (princ (strcat "\n[HATCH2LAYER] Moved " (itoa nMoved)
                   " color-8 hatch(es) across " (itoa nCont)
                   " space/block(s) to layer \"Hatch\" (ByLayer, sent to back)."))
    (princ "\n[HATCH2LAYER] No explicit color-8 hatches found in Model Space, Paper Space, or Blocks.")
  )
  (princ)
)

(defun c:H2L () (c:HATCH2LAYER))

(princ)
