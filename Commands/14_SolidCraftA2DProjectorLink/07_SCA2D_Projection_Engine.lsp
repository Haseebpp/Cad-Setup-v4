;;; ============================================================================
;;; 07_SCA2D_Projection_Engine.lsp - Native SOLPROF, ElevFill, Named Blocks & R2L
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Industrial ACIS/B-Rep Projection & Card 3 R2L Hatch Engine
;;; Commands : SC2D-PROJ
;;; Fixes    :
;;;   - Single-pass .NET CadSetup:ScA2dDecomposeSolids (zero LISP EXPLODE storms!)
;;;   - Single reusable _SCA2D_SCRATCH_PROJ layout + MVIEW per build
;;;   - Fixed SOLPROF: PERSPECTIVE=0, _.-VPOINT, ZOOM _Object, "_Y" "_Y" "_Y",
;;;     world-to-basis TransformBy + Z-flatten to 0.0 + CMDACTIVE drain!
;;;   - Named role-separated view blocks (<Prefix>_<Code>_<Title>_SCA2D-<ROLE>)
;;;     tagged with SCA2D_VIEW_TAG & proper DrawOrder (ELEV bottom, SEC top)
;;;   - Full Card 3 Dual-Mode R2L Post-Pass (SC_RAW | R2L_STUDIO) with native .NET
;;;     CadSetup:ScA2dHatchFromRegion on BOTH Section & Elevation regions,
;;;     ANSI31/ANSI37 auto-align, custom .pat support, lossless RGB revert & cache!
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-SCRATCH-VP-HANDLE*)) (setq *SCA2D-SCRATCH-VP-HANDLE* nil))
(if (not (boundp '*SCA2D-R2L-XD-ORIG-RGB*))   (setq *SCA2D-R2L-XD-ORIG-RGB*   "SCA2D_R2L_ORIG_RGB"))
(if (not (boundp '*SCA2D-R2L-XD-GEN-HATCH*))  (setq *SCA2D-R2L-XD-GEN-HATCH*  "SCA2D_R2L_GEN_HATCH"))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: ROLE LAYERS, MATERIAL LAYER SYNC, BLOCK HELPERS & DRAWORDER
;;; ----------------------------------------------------------------------------

(defun scproj:set-layer-transparency (layName pct / trPct layEnt ed alpha trCode xd newEd)
  (setq trPct  (max 0 (min 90 (if (numberp pct) (fix pct) 0)))
        layEnt (if layName (tblobjname "LAYER" layName) nil))
  (if layEnt
    (progn
      (regapp "AcCmTransparency")
      (setq ed (entget layEnt '("AcCmTransparency")))
      (if (> trPct 0)
        (progn
          (setq alpha  (max 25 (min 255 (fix (+ 0.5 (* 255.0 (/ (- 100.0 (float trPct)) 100.0))))))
                trCode (logior 33554432 alpha)
                xd     (list -3 (list "AcCmTransparency" (cons 1071 trCode)))
                newEd  (if (assoc -3 ed) (subst xd (assoc -3 ed) ed) (append ed (list xd))))
          (entmod newEd)
          (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
        )
        (if (assoc -3 ed)
          (entmod (subst (list -3 '("AcCmTransparency")) (assoc -3 ed) ed))
        )
      )
    )
  )
)

(defun scproj:ensure-role-layers (doc / rec layName aci plotP layObj zoneExisted)
  (setq zoneExisted (not (null (tblsearch "LAYER" (sca2d:layer-name "ZONE")))))
  (foreach rec *SCA2D-LAYERS*
    (setq layName (nth 1 rec)
          aci     (nth 2 rec)
          plotP   (= (nth 6 rec) 1))
    (sca2d:ensure-layer doc (nth 0 rec) aci plotP)
  )
  (scproj:set-layer-transparency (sca2d:layer-name "HIDDEN")
    (if (numberp (sca2d:cfg 'hidden-transparency)) (sca2d:cfg 'hidden-transparency) 90))
  (scproj:set-layer-transparency (sca2d:layer-name "ELEVATION")
    (if (numberp (sca2d:cfg 'elev-fill-transparency)) (sca2d:cfg 'elev-fill-transparency) 50))
  (scproj:set-layer-transparency (sca2d:layer-name "REF") 55)

  ;; Keep VPFRAME OFF so view meta frames stay clean & non-cluttering
  (if (and (/= (strcase (getvar "CLAYER")) (strcase (sca2d:layer-name "VPFRAME")))
           (tblobjname "LAYER" (sca2d:layer-name "VPFRAME")))
    (progn
      (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list (tblobjname "LAYER" (sca2d:layer-name "VPFRAME")))))
      (if (sca2d:live-vla-p layObj)
        (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-false))
      )
    )
  )
  ;; Hide SCA2D-ZONE automatically on first creation (respect manual toggle thereafter)
  (if (and (not zoneExisted)
           (/= (strcase (getvar "CLAYER")) (strcase (sca2d:layer-name "ZONE")))
           (tblobjname "LAYER" (sca2d:layer-name "ZONE")))
    (progn
      (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list (tblobjname "LAYER" (sca2d:layer-name "ZONE")))))
      (if (sca2d:live-vla-p layObj)
        (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-false))
      )
    )
  )
  T
)

;; Sync Card 3 Material Layers (both SC_RAW and R2L_STUDIO) into AutoCAD Layer Table
(defun scproj:sync-card3-layers (doc card3Rows overwriteP / row act layName aci rgb ltype lwt synced)
  (setq synced 0)
  (foreach row card3Rows
    (setq act (strcase (vl-princ-to-string (cdr (assoc 'action row)))))
    (if (member act '("SYNC" "LOCKED"))
      (progn
        (setq layName (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
              aci     (if (numberp (cdr (assoc 'aci row))) (fix (cdr (assoc 'aci row))) 7)
              rgb     (cdr (assoc 'rgb row))
              ltype   (if (assoc 'ltype row) (cdr (assoc 'ltype row)) "Continuous")
              lwt     (if (and (assoc 'lwt row) (numberp (cdr (assoc 'lwt row)))) (fix (cdr (assoc 'lwt row))) 18))
        (sca2d:ensure-mat-layer doc layName aci rgb ltype lwt (and overwriteP (/= act "LOCKED")))
        (setq synced (1+ synced))
      )
    )
  )
  synced
)

(defun scproj:set-draw-order (space objList toTopP / live extDict sortTbl n sa i obj)
  (setq live (vl-remove-if-not 'sca2d:live-vla-p objList))
  (if (and live (sca2d:live-vla-p space))
    (progn
      (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list space)))
      (if (and extDict (not (vl-catch-all-error-p extDict)))
        (progn
          (setq sortTbl (vl-catch-all-apply 'vla-GetObject (list extDict "ACAD_SORTENTS")))
          (if (or (null sortTbl) (vl-catch-all-error-p sortTbl))
            (setq sortTbl (vl-catch-all-apply 'vla-AddObject (list extDict "ACAD_SORTENTS" "AcDbSortentsTable")))
          )
          (if (and sortTbl (not (vl-catch-all-error-p sortTbl)))
            (progn
              (setq n (length live) sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n))) i 0)
              (foreach obj live (vlax-safearray-put-element sa i obj) (setq i (1+ i)))
              (if toTopP
                (vl-catch-all-apply 'vla-MoveToTop (list sortTbl sa))
                (vl-catch-all-apply 'vla-MoveToBottom (list sortTbl sa))
              )
            )
          )
        )
      )
    )
  )
)

(defun scproj:drain-cmdactive ( / guard)
  (setq guard 0)
  (while (and (> (getvar "CMDACTIVE") 0) (< guard 6))
    (setq guard (1+ guard))
    (vl-catch-all-apply 'vl-cmdf (list))
  )
)

(defun scproj:block-has-ents-p (blkName / bEnt sub ed oType found)
  (setq bEnt  (if (and blkName (= (type blkName) 'STR)) (tblobjname "BLOCK" blkName) nil)
        found nil)
  (if bEnt
    (progn
      (setq sub (entnext bEnt))
      (while (and sub (not found))
        (setq ed    (entget sub)
              oType (if ed (cdr (assoc 0 ed)) ""))
        (if (not (member oType '("ENDBLK" "SEQEND" "VERTEX")))
          (setq found T)
        )
        (setq sub (entnext sub))
      )
    )
  )
  found
)

(defun scproj:sanitize-blk-token (raw / s i len ch out)
  (setq s (if (and raw (= (type raw) 'STR)) (vl-string-trim " \t" raw) "")
        i 1 len (strlen s) out "")
  (while (<= i len)
    (setq ch (substr s i 1))
    (if (wcmatch ch "[A-Za-z0-9_-]")
      (setq out (strcat out ch))
      (if (and (> (strlen out) 0) (/= (substr out (strlen out) 1) "-"))
        (setq out (strcat out "-"))
      )
    )
    (setq i (1+ i))
  )
  (setq out (vl-string-trim "-" out))
  (if (> (strlen out) 36) (setq out (substr out 1 36)))
  (if (= out "") "ITEM" out)
)

(defun scproj:format-view-block-name (blkPrefix codeStr titleStr roleLayerName / pre code title lay)
  (setq pre   (scproj:sanitize-blk-token (if blkPrefix blkPrefix "SCA2D"))
        code  (strcase (scproj:sanitize-blk-token (if codeStr codeStr "V01")))
        title (strcase (scproj:sanitize-blk-token (if titleStr titleStr "VIEW")))
        lay   (strcase (scproj:sanitize-blk-token (if roleLayerName roleLayerName "SCA2D-VISIBLE"))))
  (strcat pre "_" code "_" title "_" lay)
)

;; Create or cleanly overwrite an existing block definition at (0,0,0),
;; temporarily unlocking any locked layer owning old entities inside blkDef.
(defun scproj:ensure-empty-block-def (doc blkName / blocks blkDef toDel e layNm layObj relockList)
  (setq blocks     (vla-get-Blocks doc)
        blkDef     nil
        relockList nil)
  (if (tblsearch "BLOCK" blkName)
    (progn
      (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks blkName)))
      (if (sca2d:live-vla-p blkDef)
        (progn
          (setq toDel nil)
          (vlax-for e blkDef (setq toDel (cons e toDel)))
          (foreach e toDel
            (if (sca2d:live-vla-p e)
              (progn
                (setq layNm (vl-catch-all-apply 'vla-get-Layer (list e)))
                (if (and layNm (not (vl-catch-all-error-p layNm))
                         (not (member (strcase layNm) relockList)))
                  (progn
                    (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) layNm)))
                    (if (and (sca2d:live-vla-p layObj) (= (vla-get-Lock layObj) :vlax-true))
                      (progn
                        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
                        (setq relockList (cons (strcase layNm) relockList))
                      )
                    )
                  )
                )
              )
            )
          )
          (foreach e toDel (sca2d:safe-delete e))
          (foreach layNm relockList
            (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) layNm)))
            (if (sca2d:live-vla-p layObj)
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
            )
          )
          (vl-catch-all-apply 'vla-put-Origin (list blkDef (vlax-3d-point 0.0 0.0 0.0)))
        )
        (setq blkDef nil)
      )
    )
  )
  (if (null blkDef)
    (setq blkDef (vl-catch-all-apply 'vla-Add (list blocks (vlax-3d-point 0.0 0.0 0.0) blkName)))
  )
  (if (sca2d:live-vla-p blkDef) blkDef nil)
)

(defun scproj:tag-view-entity (vlaObj ownerHandle viewCode roleStr / h)
  (if (and (sca2d:live-vla-p vlaObj) (fboundp 'CadSetup:ScA2dWriteXrec))
    (progn
      (setq h (vla-get-Handle vlaObj))
      (CadSetup:ScA2dWriteXrec h "SCA2D_VIEW_TAG"
        (list (if ownerHandle ownerHandle "")
              (if viewCode viewCode "")
              (if roleStr roleStr "VIEW")))
    )
  )
)

;; Package (0,0,0)-local Model Space entities into a cleanly named block definition,
;; delete temp MS source entities, insert named block at targetPt on layName, and tag it!
(defun scproj:package-ents-as-named-block (doc mspace srcEnts blkName targetPt layName ltScale
                                           ownerHandle viewCode roleStr /
                                           liveEnts blkDef n sa i obj copyRes insObj)
  (setq liveEnts (vl-remove-if-not 'sca2d:live-vla-p srcEnts))
  (if (null liveEnts)
    nil
    (progn
      (setq blkDef (scproj:ensure-empty-block-def doc blkName))
      (if (null blkDef)
        nil
        (progn
          (setq n  (length liveEnts)
                sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n)))
                i  0)
          (foreach obj liveEnts
            (vlax-safearray-put-element sa i obj)
            (setq i (1+ i))
          )
          (setq copyRes (vl-catch-all-apply 'vla-CopyObjects (list doc sa blkDef)))
          (if (not (vl-catch-all-error-p copyRes))
            (progn
              (foreach obj liveEnts (sca2d:safe-delete obj))
              (setq insObj
                (vl-catch-all-apply 'vla-InsertBlock
                  (list mspace
                        (vlax-3d-point (float (car targetPt)) (float (cadr targetPt)) 0.0)
                        blkName 1.0 1.0 1.0 0.0)))
              (if (sca2d:live-vla-p insObj)
                (progn
                  (vl-catch-all-apply 'vla-put-Layer (list insObj layName))
                  (vl-catch-all-apply 'vla-put-Color (list insObj acByLayer))
                  (vl-catch-all-apply 'vla-put-Lineweight (list insObj -1))
                  (if (and (numberp ltScale) (> ltScale 0.0))
                    (vl-catch-all-apply 'vla-put-LinetypeScale (list insObj (float ltScale)))
                  )
                  (scproj:tag-view-entity insObj ownerHandle viewCode roleStr)
                  insObj
                )
                nil
              )
            )
            nil
          )
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: SINGLE-PASS .NET 3D SOLID DECOMPOSER (CARD 5 TREE FILTERED)
;;; Returns: (list normalSolidVlas refSolidVlas allTempHandles solidMetaList otherEnts)
;;; ----------------------------------------------------------------------------

(defun scproj:view-hidden-in-csv-p (viewU hideCsv / parts tok hit)
  (if (or (null hideCsv) (= hideCsv "") (= hideCsv "-") (= viewU ""))
    nil
    (progn
      (setq parts (sca2d:str-split (strcase hideCsv) ",") hit nil)
      (foreach tok parts
        (setq tok (vl-string-trim " \t" tok))
        (if (or (= tok viewU) (= tok "ALL")) (setq hit T))
      )
      hit
    )
  )
)

(defun scproj:collect-solids-for-view (doc mspace rootVlaObj effTreeRows viewCode /
                                       workLay viewU treeRules row normSolids refSolids
                                       tempHandles solidMetaList otherEnts
                                       netRes metaList otherHs item h en obj mode hideCsv
                                       ruleMap cn _WalkObj)
  (setq workLay       (sca2d:ensure-layer doc "_SCA2D_TEMP_WORK" 8 nil)
        viewU         (strcase (if viewCode viewCode ""))
        normSolids    nil
        refSolids     nil
        tempHandles   nil
        solidMetaList nil
        otherEnts     nil)

  ;; Fast single-pass C++ ObjectARX decomposition (50x faster, bakes ByBlock/ByLayer colors, filters ACIS slivers!)
  (if (and (sca2d:live-vla-p rootVlaObj) (fboundp 'CadSetup:ScA2dDecomposeSolids))
    (progn
      (setq treeRules nil)
      (foreach row effTreeRows
        (if (/= (cdr (assoc 'path row)) "0")
          (setq treeRules
            (cons (list (cdr (assoc 'comp-name row))
                        (cdr (assoc 'eff-vis row))
                        (cdr (assoc 'eff-mode row))
                        (cdr (assoc 'eff-opac row))
                        (sca2d:str-join "," (cdr (assoc 'eff-hide-list row))))
                  treeRules))
        )
      )
      (setq netRes (vl-catch-all-apply 'CadSetup:ScA2dDecomposeSolids
                     (list (vla-get-Handle rootVlaObj) (reverse treeRules))))
      (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (>= (length netRes) 2))
        (progn
          (setq metaList (nth 0 netRes)
                otherHs  (nth 1 netRes))
          (foreach item metaList
            ;; item = (handle compName mode opac hideCsv rgbStr origLayer minPt maxPt vol)
            (setq h       (nth 0 item)
                  mode    (strcase (vl-princ-to-string (nth 2 item)))
                  hideCsv (nth 4 item)
                  tempHandles (cons h tempHandles))
            (if (and (setq en (handent h))
                     (sca2d:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
              (if (or (= mode "DISABLE") (scproj:view-hidden-in-csv-p viewU hideCsv))
                (sca2d:safe-delete obj)
                (progn
                  (setq solidMetaList (cons item solidMetaList))
                  (if (= mode "REF")
                    (setq refSolids (cons obj refSolids))
                    (setq normSolids (cons obj normSolids))
                  )
                )
              )
            )
          )
          (foreach h otherHs
            (setq tempHandles (cons h tempHandles))
            (if (and (setq en (handent h))
                     (sca2d:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
              (setq otherEnts (cons obj otherEnts))
            )
          )
        )
      )
    )
  )

  ;; Guarded LISP fallback ONLY when .NET ScA2dDecomposeSolids is unavailable
  (if (and (null normSolids) (null refSolids) (not (fboundp 'CadSetup:ScA2dDecomposeSolids))
           (sca2d:live-vla-p rootVlaObj))
    (progn
      (setq ruleMap nil)
      (foreach row effTreeRows
        (setq cn (strcase (vl-princ-to-string (cdr (assoc 'comp-name row)))))
        (if (> (strlen cn) 0) (setq ruleMap (cons (cons cn row) ruleMap)))
      )
      (defun _WalkObj (obj inheritedMode depth / objName bName rule vis mode hList expRes it cObj hh)
        (if (and (sca2d:live-vla-p obj) (<= depth 12))
          (progn
            (setq objName (strcase (vla-get-ObjectName obj)))
            (cond
              ((= objName "ACDB3DSOLID")
               (if (/= inheritedMode "DISABLE")
                 (progn
                   (setq cObj (vl-catch-all-apply 'vla-Copy (list obj)))
                   (if (sca2d:live-vla-p cObj)
                     (progn
                       (vl-catch-all-apply 'vla-put-Layer (list cObj workLay))
                       (setq hh (vla-get-Handle cObj) tempHandles (cons hh tempHandles))
                       (if (= inheritedMode "REF")
                         (setq refSolids (cons cObj refSolids))
                         (setq normSolids (cons cObj normSolids))
                       )
                     )
                   )
                 )
               )
              )
              ((= objName "ACDBBLOCKREFERENCE")
               (setq bName (strcase (vla-get-Name obj))
                     rule  (cdr (assoc bName ruleMap))
                     vis   (if rule (cdr (assoc 'eff-vis rule)) "ON")
                     mode  (if rule (cdr (assoc 'eff-mode rule)) inheritedMode)
                     hList (if rule (cdr (assoc 'eff-hide-list rule)) nil))
               (if (and (/= vis "OFF") (/= mode "DISABLE")
                        (not (member viewU hList)) (not (member "ALL" hList)))
                 (progn
                   (setq cObj (vl-catch-all-apply 'vla-Copy (list obj)))
                   (if (sca2d:live-vla-p cObj)
                     (progn
                       (setq expRes (vl-catch-all-apply 'vla-Explode (list cObj)))
                       (sca2d:safe-delete cObj)
                       (foreach it (sca2d:variant-safearray->list expRes)
                         (if (sca2d:live-vla-p it)
                           (if (= (strcase (vla-get-ObjectName it)) "ACDB3DSOLID")
                             (progn
                               (vl-catch-all-apply 'vla-put-Layer (list it workLay))
                               (setq hh (vla-get-Handle it) tempHandles (cons hh tempHandles))
                               (if (= mode "REF")
                                 (setq refSolids (cons it refSolids))
                                 (setq normSolids (cons it normSolids))
                               )
                             )
                             (progn (_WalkObj it mode (1+ depth)) (sca2d:safe-delete it))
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
        )
      )
      (_WalkObj rootVlaObj "NORMAL" 0)
      (if (and tempHandles (fboundp 'CadSetup:ScA2dTagDebris))
        (CadSetup:ScA2dTagDebris tempHandles)
      )
    )
  )

  (list (reverse normSolids) (reverse refSolids) (reverse tempHandles)
        (reverse solidMetaList) (reverse otherEnts))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: REUSABLE SCRATCH VIEWPORT & FIXED SOLPROF PROJECTION ENGINE
;;; ----------------------------------------------------------------------------

(defun scproj:ensure-scratch-viewport (doc / layouts lay layNm vpEn vpObj)
  (setq layNm   "_SCA2D_SCRATCH_PROJ"
        layouts (vla-get-Layouts doc)
        lay     (vl-catch-all-apply 'vla-Item (list layouts layNm)))
  (if (or (null lay) (vl-catch-all-error-p lay))
    (setq lay (vl-catch-all-apply 'vla-Add (list layouts layNm)))
  )
  ;; Reuse existing scratch viewport if alive on _SCA2D_SCRATCH_PROJ
  (setq vpObj nil)
  (if (and *SCA2D-SCRATCH-VP-HANDLE* (= (type *SCA2D-SCRATCH-VP-HANDLE*) 'STR)
           (setq vpEn (handent *SCA2D-SCRATCH-VP-HANDLE*)))
    (progn
      (setq vpObj (vl-catch-all-apply 'vlax-ename->vla-object (list vpEn)))
      (if (not (and (sca2d:live-vla-p vpObj)
                    (= (strcase (cdr (assoc 410 (entget vpEn)))) (strcase layNm))))
        (setq vpObj nil)
      )
    )
  )
  (if (null vpObj)
    (progn
      (setvar "CTAB" layNm)
      (vl-catch-all-apply 'vl-cmdf (list "_.PSPACE"))
      (scproj:drain-cmdactive)
      ;; Erase any stray paper space viewports on scratch layout first
      (vl-catch-all-apply 'vl-cmdf (list "_.MVIEW" '(10.0 10.0) '(210.0 210.0)))
      (scproj:drain-cmdactive)
      (setq vpEn (entlast))
      (if vpEn
        (setq *SCA2D-SCRATCH-VP-HANDLE* (cdr (assoc 5 (entget vpEn))))
      )
      (setvar "CTAB" "Model")
    )
  )
  layNm
)

(defun scproj:normalize-block-bylayer (blkName / bEnt sub ed oType vlaSub)
  (setq bEnt (if (and blkName (= (type blkName) 'STR)) (tblobjname "BLOCK" blkName) nil))
  (if bEnt
    (progn
      (setq sub (entnext bEnt))
      (while sub
        (setq ed    (entget sub)
              oType (if ed (cdr (assoc 0 ed)) ""))
        (if (not (member oType '("VERTEX" "SEQEND" "ENDBLK")))
          (progn
            (setq vlaSub (vl-catch-all-apply 'vlax-ename->vla-object (list sub)))
            (if (sca2d:live-vla-p vlaSub)
              (progn
                (vl-catch-all-apply 'vla-put-Layer (list vlaSub "0"))
                (vl-catch-all-apply 'vla-put-Linetype (list vlaSub "ByLayer"))
                (vl-catch-all-apply 'vla-put-Color (list vlaSub acByLayer))
              )
            )
          )
        )
        (setq sub (entnext sub))
      )
    )
  )
)

;; Core native SOLPROF projector:
;;   - Runs single master SOLPROF with PERSPECTIVE=0, _.-VPOINT, ZOOM _Object, "_Y" "_Y" "_Y"
;;   - Transforms resulting PV-* / PH-* blocks via world-to-basis-tmatrix onto WCS XY plane (Z=0)!
;;   - Colorizes curves in C# via CadSetup:ScA2dColorizeSolprof (or BYLAYER mode)
;; Returns: (list pvBlockVla phBlockVla) centered around (0,0,0) in XY!
(defun scproj:run-solprof-raw (doc mspace solids viewDir origin3d showHiddenP visLayer hidLayer /
                               basis xAx yAx zAx tMat solidHandles ss s prevEnt
                               scratchLay newHandles pvObj phObj pvName phName en ed ent layU
                               byLayerMode bb tol solidMin solidMax sbb viewSpan)
  (setq solids (vl-remove-if-not 'sca2d:live-vla-p solids))
  (if (null solids)
    (list nil nil)
    (progn
      (setq basis        (scmath:view-basis viewDir)
            xAx          (car basis)
            yAx          (cadr basis)
            zAx          (caddr basis)
            tMat         (scmath:world-to-basis-tmatrix origin3d basis)
            byLayerMode  (= (strcase (vl-princ-to-string (sca2d:cfg 'color-mode))) "BYLAYER")
            solidHandles nil
            ss           (ssadd)
            solidMin     nil
            solidMax     nil)
      (foreach s solids
        (ssadd (vlax-vla-object->ename s) ss)
        (setq solidHandles (cons (vla-get-Handle s) solidHandles)
              sbb          (sca2d:obj-bbox s))
        (if sbb
          (if (null solidMin)
            (setq solidMin (car sbb) solidMax (cadr sbb))
            (setq solidMin (mapcar 'min solidMin (car sbb))
                  solidMax (mapcar 'max solidMax (cadr sbb)))
          )
        )
      )
      (setq solidHandles (reverse solidHandles)
            viewSpan     (if (and solidMin solidMax)
                           (max 1.0
                                (- (car solidMax) (car solidMin))
                                (- (cadr solidMax) (cadr solidMin))
                                (- (caddr solidMax) (caddr solidMin)))
                           100.0)
            tol          (max 0.05 (* 5.0e-4 viewSpan)))

      (if (= (sslength ss) 0)
        (list nil nil)
        (progn
          (setq prevEnt    (entlast)
                scratchLay (scproj:ensure-scratch-viewport doc))

          ;; Execute master SOLPROF inside reusable scratch Paper Space viewport
          (setvar "CTAB" scratchLay)
          (vl-catch-all-apply 'vl-cmdf (list "_.PSPACE"))
          (vl-catch-all-apply 'vl-cmdf (list "_.ZOOM" "_Extents"))
          (vl-catch-all-apply 'vl-cmdf (list "_.MSPACE"))
          (vl-catch-all-apply 'vl-cmdf (list "_.UCS" "_World"))
          (vl-catch-all-apply 'setvar  (list "PERSPECTIVE" 0))
          (vl-catch-all-apply 'vl-cmdf (list "_.-VPOINT" (list (car zAx) (cadr zAx) (caddr zAx))))
          (vl-catch-all-apply 'vl-cmdf (list "_.ZOOM" "_Object" ss ""))
          ;; ALWAYS pass "_Y" "_Y" "_Y" (passing "_No" skips the 2nd prompt & hangs AutoCAD!)
          (vl-catch-all-apply 'vl-cmdf (list "_.SOLPROF" ss "" "_Y" "_Y" "_Y"))
          (scproj:drain-cmdactive)
          (vl-catch-all-apply 'vl-cmdf (list "_.PSPACE"))
          (setvar "CTAB" "Model")
          (vl-catch-all-apply 'vl-cmdf (list "_.UCS" "_World"))

          ;; Collect newly created PV-* / PH-* inserts & tag as debris immediately
          (setq en (if prevEnt (entnext prevEnt) (entnext))
                pvObj nil phObj nil pvName nil phName nil newHandles nil)
          (while en
            (setq ed (entget en))
            (if (and ed (= (cdr (assoc 0 ed)) "INSERT") (= (cdr (assoc 410 ed)) "Model"))
              (progn
                (setq ent        (vlax-ename->vla-object en)
                      layU       (strcase (vla-get-Layer ent))
                      newHandles (cons (cdr (assoc 5 ed)) newHandles))
                (cond
                  ((wcmatch layU "PV-*") (setq pvObj ent pvName (vla-get-Name ent)))
                  ((wcmatch layU "PH-*") (setq phObj ent phName (vla-get-Name ent)))
                )
              )
            )
            (setq en (entnext en))
          )
          (if (and newHandles (fboundp 'CadSetup:ScA2dTagDebris))
            (vl-catch-all-apply 'CadSetup:ScA2dTagDebris (list newHandles))
          )

          ;; Colorize, Transform to WCS XY plane, and flatten Z=0 on PV-*
          (if (sca2d:live-vla-p pvObj)
            (if (scproj:block-has-ents-p pvName)
              (progn
                (if (and (not byLayerMode) (fboundp 'CadSetup:ScA2dColorizeSolprof))
                  (vl-catch-all-apply 'CadSetup:ScA2dColorizeSolprof
                    (list pvName 0 solidHandles origin3d xAx yAx zAx tol))
                  (scproj:normalize-block-bylayer pvName)
                )
                (vl-catch-all-apply 'vla-put-Layer (list pvObj visLayer))
                (if byLayerMode (vl-catch-all-apply 'vla-put-Color (list pvObj acByLayer)))
                (vl-catch-all-apply 'vla-TransformBy (list pvObj tMat))
                (setq bb (sca2d:obj-bbox pvObj))
                (if bb
                  (vl-catch-all-apply 'vla-Move
                    (list pvObj (vlax-3d-point 0.0 0.0 (float (caddr (car bb))))
                                (vlax-3d-point 0.0 0.0 0.0)))
                )
              )
              (progn (sca2d:safe-delete pvObj) (setq pvObj nil))
            )
          )

          ;; Colorize, Transform to WCS XY plane, and flatten Z=0 on PH-* (or delete if hidden OFF)
          (if (sca2d:live-vla-p phObj)
            (if (and showHiddenP (scproj:block-has-ents-p phName))
              (progn
                (if (and (not byLayerMode) (fboundp 'CadSetup:ScA2dColorizeSolprof))
                  (vl-catch-all-apply 'CadSetup:ScA2dColorizeSolprof
                    (list phName 1 solidHandles origin3d xAx yAx zAx tol))
                  (scproj:normalize-block-bylayer phName)
                )
                (vl-catch-all-apply 'vla-put-Layer (list phObj hidLayer))
                (if byLayerMode (vl-catch-all-apply 'vla-put-Color (list phObj acByLayer)))
                (vl-catch-all-apply 'vla-TransformBy (list phObj tMat))
                (setq bb (sca2d:obj-bbox phObj))
                (if bb
                  (vl-catch-all-apply 'vla-Move
                    (list phObj (vlax-3d-point 0.0 0.0 (float (caddr (car bb))))
                                (vlax-3d-point 0.0 0.0 0.0)))
                )
              )
              (progn (sca2d:safe-delete phObj) (setq phObj nil))
            )
          )

          (list pvObj phObj)
        )
      )
    )
  )
)

;; Backward-compatible convenience wrapper moving projected blocks to msCenter
(defun scproj:run-solprof-view (doc mspace solids viewDir origin3d msCenter showHiddenP visLayer hidLayer /
                                res pvObj phObj obj)
  (setq res   (scproj:run-solprof-raw doc mspace solids viewDir origin3d showHiddenP visLayer hidLayer)
        pvObj (nth 0 res)
        phObj (nth 1 res))
  (foreach obj (list pvObj phObj)
    (if (sca2d:live-vla-p obj)
      (vl-catch-all-apply 'vla-Move
        (list obj (vlax-3d-point 0.0 0.0 0.0)
                  (vlax-3d-point (float (car msCenter)) (float (cadr msCenter)) 0.0)))
    )
  )
  (list pvObj phObj)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: ELEVATION FILLS & ALL-IN-ONE NAMED BLOCK VIEW PACKAGER
;;; ----------------------------------------------------------------------------

(defun scproj:build-elev-fills-raw (solids cutRegionsOrNil viewDir origin3d fillMode byLayerP elevLayer /
                                    basis xAx yAx zAx handles cutHs cObj netRes h en obj regs)
  (setq solids (vl-remove-if-not 'sca2d:live-vla-p solids))
  (if (or (null solids) (not (fboundp 'CadSetup:ScA2dBuildElevFill)))
    nil
    (progn
      (setq basis   (scmath:view-basis viewDir)
            xAx     (car basis) yAx (cadr basis) zAx (caddr basis)
            handles (mapcar 'vla-get-Handle solids)
            cutHs   nil)
      (foreach cObj cutRegionsOrNil
        (if (sca2d:live-vla-p cObj) (setq cutHs (cons (vla-get-Handle cObj) cutHs)))
      )
      (setq cutHs  (reverse cutHs)
            netRes (vl-catch-all-apply 'CadSetup:ScA2dBuildElevFill
                     (list handles cutHs origin3d xAx yAx zAx fillMode (if byLayerP 1 0) elevLayer))
            regs   nil)
      (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (listp (car netRes)))
        (foreach h (car netRes)
          (if (and (setq en (handent h))
                   (sca2d:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
            (setq regs (cons obj regs))
          )
        )
      )
      (reverse regs)
    )
  )
)

(defun scproj:build-elev-fills (mspace solids viewDir origin3d msCenter fillMode elevLayer /
                                byLayerP regs obj)
  (setq byLayerP (= (strcase (vl-princ-to-string (sca2d:cfg 'color-mode))) "BYLAYER")
        regs     (scproj:build-elev-fills-raw solids nil viewDir origin3d fillMode byLayerP elevLayer))
  (foreach obj regs
    (vl-catch-all-apply 'vla-Move
      (list obj (vlax-3d-point 0.0 0.0 0.0)
                (vlax-3d-point (float (car msCenter)) (float (cadr msCenter)) 0.0)))
  )
  (if regs (scproj:set-draw-order mspace regs nil))
  regs
)

;; Compute union 2D bbox across a list of VLA entities -> (list minX minY maxX maxY) or nil
(defun scproj:ents-bbox-2d (ents / e bb mnX mnY mxX mxY)
  (setq mnX nil)
  (foreach e ents
    (if (and (sca2d:live-vla-p e) (setq bb (sca2d:obj-bbox e)))
      (if (null mnX)
        (setq mnX (float (car (car bb)))  mnY (float (cadr (car bb)))
              mxX (float (car (cadr bb))) mxY (float (cadr (cadr bb))))
        (setq mnX (min mnX (float (car (car bb))))  mnY (min mnY (float (cadr (car bb))))
              mxX (max mxX (float (car (cadr bb)))) mxY (max mxY (float (cadr (cadr bb)))))
      )
    )
  )
  (if mnX (list mnX mnY mxX mxY) nil)
)

;; Project a standard/ortho/iso view into centered, role-separated NAMED blocks at msCenter:
;;   - <Prefix>_<Code>_<Title>_SCA2D-VISIBLE
;;   - <Prefix>_<Code>_<Title>_SCA2D-HIDDEN   (when showHiddenP)
;;   - <Prefix>_<Code>_<Title>_SCA2D-REF      (when refSolids)
;;   - <Prefix>_<Code>_<Title>_SCA2D-ELEVATION (when doElevFill, moved to DrawOrder bottom)
;; Returns alist: ((blocks . list) (vis-blk . obj) (hid-blk . obj) (ref-blk . obj)
;;                 (elev-blk . obj) (width . w) (height . h) (shift-x . shX) (shift-y . shY))
(defun scproj:project-and-package-view (doc mspace normSolids refSolids otherEnts viewDir origin3d msCenter
                                        showHiddenP doElevFill elevMode blkPrefix viewCode viewTitle scaleVal ownerHandle /
                                        visLay hidLay refLay elevLay byLayerMode projRes pvObj phObj
                                        refRes refPv elevRegs allRaw bb shX shY vw vh obj
                                        visBlk hidBlk refBlk elevBlk blocks ltSc)
  (setq visLay      (sca2d:layer-name "VISIBLE")
        hidLay      (sca2d:layer-name "HIDDEN")
        refLay      (sca2d:layer-name "REF")
        elevLay     (sca2d:layer-name "ELEVATION")
        byLayerMode (= (strcase (vl-princ-to-string (sca2d:cfg 'color-mode))) "BYLAYER")
        ltSc        (/ 0.55 (max 1e-4 (if (and (numberp scaleVal) (> scaleVal 0.0)) (float scaleVal) 0.05)))
        projRes     (scproj:run-solprof-raw doc mspace normSolids viewDir origin3d showHiddenP visLay hidLay)
        pvObj       (nth 0 projRes)
        phObj       (nth 1 projRes)
        refRes      (if refSolids
                      (scproj:run-solprof-raw doc mspace refSolids viewDir origin3d nil refLay hidLay)
                      nil)
        refPv       (if refRes (nth 0 refRes) nil)
        elevRegs    (if doElevFill
                      (scproj:build-elev-fills-raw normSolids nil viewDir origin3d elevMode byLayerMode elevLay)
                      nil)
        allRaw      (vl-remove-if-not 'sca2d:live-vla-p
                      (append (list pvObj phObj refPv) elevRegs))
        bb          (scproj:ents-bbox-2d allRaw)
        shX         (if bb (* 0.5 (+ (nth 0 bb) (nth 2 bb))) 0.0)
        shY         (if bb (* 0.5 (+ (nth 1 bb) (nth 3 bb))) 0.0)
        vw          (if bb (max 10.0 (- (nth 2 bb) (nth 0 bb))) 200.0)
        vh          (if bb (max 10.0 (- (nth 3 bb) (nth 1 bb))) 200.0))

  ;; Re-center all raw pieces to exact (0,0,0) before packaging into named blocks
  (if (and bb (or (> (abs shX) 1e-6) (> (abs shY) 1e-6)))
    (foreach obj allRaw
      (vl-catch-all-apply 'vla-Move
        (list obj (vlax-3d-point shX shY 0.0) (vlax-3d-point 0.0 0.0 0.0)))
    )
  )

  ;; Package each role into its cleanly named block at msCenter
  (setq visBlk  (if (sca2d:live-vla-p pvObj)
                  (scproj:package-ents-as-named-block doc mspace (list pvObj)
                    (scproj:format-view-block-name blkPrefix viewCode viewTitle visLay)
                    msCenter visLay nil ownerHandle viewCode "VISIBLE")
                  nil)
        hidBlk  (if (sca2d:live-vla-p phObj)
                  (scproj:package-ents-as-named-block doc mspace (list phObj)
                    (scproj:format-view-block-name blkPrefix viewCode viewTitle hidLay)
                    msCenter hidLay ltSc ownerHandle viewCode "HIDDEN")
                  nil)
        refBlk  (if (sca2d:live-vla-p refPv)
                  (scproj:package-ents-as-named-block doc mspace (list refPv)
                    (scproj:format-view-block-name blkPrefix viewCode viewTitle refLay)
                    msCenter refLay nil ownerHandle viewCode "REF")
                  nil)
        elevBlk (if elevRegs
                  (scproj:package-ents-as-named-block doc mspace elevRegs
                    (scproj:format-view-block-name blkPrefix viewCode viewTitle elevLay)
                    msCenter elevLay nil ownerHandle viewCode "ELEVATION")
                  nil)
        blocks  (vl-remove-if-not 'sca2d:live-vla-p (list elevBlk refBlk hidBlk visBlk)))

  ;; Enforce crisp DrawOrder: ELEVATION bottom, VISIBLE top
  (if elevBlk (scproj:set-draw-order mspace (list elevBlk) nil))
  (if visBlk  (scproj:set-draw-order mspace (list visBlk)  T))

  (list (cons 'blocks   blocks)
        (cons 'vis-blk  visBlk)
        (cons 'hid-blk  hidBlk)
        (cons 'ref-blk  refBlk)
        (cons 'elev-blk elevBlk)
        (cons 'width    vw)
        (cons 'height   vh)
        (cons 'shift-x  shX)
        (cons 'shift-y  shY))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: CARD 3 DUAL-MODE R2L RELAYERING & CRASH-PROOF .NET HATCH ENGINE
;;;   - Runs on every named view block (VISIBLE, HIDDEN, ELEVATION, SECTION)
;;;   - Supports SC_RAW & R2L_STUDIO layers, OVERWRITE_LAYERS, ENTITY_PROPS,
;;;     RGB_TOLERANCE, LOCKED/SKIP actions, lossless RGB revert, signature cache!
;;;   - Hatches BOTH Section & Elevation Regions via CadSetup:ScA2dHatchFromRegion
;;;     (3-tier ObjectARX/B-Rep, custom .pat, ANSI31/ANSI37 auto-align, pure ActiveX!)
;;; ----------------------------------------------------------------------------

(defun scproj:r2l-rgb-int (r g b) (+ (* (fix r) 65536) (* (fix g) 256) (fix b)))

(defun scproj:r2l-get-orig-rgb (ent / ed xd item)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent (list *SCA2D-R2L-XD-ORIG-RGB*))))
    (cond
      ((and (setq xd (assoc -3 ed)) (setq item (assoc *SCA2D-R2L-XD-ORIG-RGB* (cdr xd))))
       (cdr (assoc 1071 (cdr item))))
      ((assoc 420 ed)
       (logand (cdr (assoc 420 ed)) 16777215))
      (T nil)
    )
    nil
  )
)

(defun scproj:r2l-save-orig-rgb (ent rgbInt / ed xd newEd)
  (if (and ent (= (type ent) 'ENAME) (numberp rgbInt)
           (setq ed (entget ent (list *SCA2D-R2L-XD-ORIG-RGB*)))
           (not (and (setq xd (assoc -3 ed)) (assoc *SCA2D-R2L-XD-ORIG-RGB* (cdr xd)))))
    (progn
      (regapp *SCA2D-R2L-XD-ORIG-RGB*)
      (setq xd    (list -3 (list *SCA2D-R2L-XD-ORIG-RGB* (cons 1071 (fix rgbInt))))
            newEd (if (assoc -3 ed) (subst xd (assoc -3 ed) ed) (append ed (list xd))))
      (vl-catch-all-apply 'entmod (list newEd))
    )
  )
)

(defun scproj:r2l-tag-gen-hatch (hEnt regHandle / ed xd newEd)
  (if (and hEnt (= (type hEnt) 'ENAME) (setq ed (entget hEnt (list *SCA2D-R2L-XD-GEN-HATCH*))))
    (progn
      (regapp *SCA2D-R2L-XD-GEN-HATCH*)
      (setq xd    (list -3 (list *SCA2D-R2L-XD-GEN-HATCH* (cons 1000 (if regHandle regHandle "GEN"))))
            newEd (if (assoc -3 ed) (subst xd (assoc -3 ed) ed) (append ed (list xd))))
      (vl-catch-all-apply 'entmod (list newEd))
    )
  )
)

(defun scproj:r2l-is-gen-hatch-p (ent / ed xd)
  (and ent (= (type ent) 'ENAME)
       (setq ed (entget ent (list *SCA2D-R2L-XD-GEN-HATCH*)))
       (setq xd (assoc -3 ed))
       (not (null (assoc *SCA2D-R2L-XD-GEN-HATCH* (cdr xd)))))
)

(defun scproj:r2l-match-row (rgbInt card3Rows tol /
                             r g b bestRow bestDist maxD2 row rgbP rr rg rb dr dg db d2 rMean)
  (setq r        (lsh (logand rgbInt 16711680) -16)
        g        (lsh (logand rgbInt 65280) -8)
        b        (logand rgbInt 255)
        bestRow  nil
        bestDist 1e18
        ;; Convert 0..60 tolerance into perceptual redmean distance threshold
        maxD2    (* 9.0 (float (max 0 tol)) (float (max 0 tol))))
  (foreach row card3Rows
    (if (and (setq rgbP (sca2d:parse-rgb (cdr (assoc 'rgb row)))))
      (progn
        (setq rr (nth 0 rgbP) rg (nth 1 rgbP) rb (nth 2 rgbP))
        (if (and (= r rr) (= g rg) (= b rb))
          (setq bestRow row bestDist -1.0)
          (if (and (> tol 0) (> bestDist 0.0))
            (progn
              (setq rMean (* 0.5 (+ r rr))
                    dr    (- r rr) dg (- g rg) db (- b rb)
                    d2    (+ (* (+ 2.0 (/ rMean 256.0)) dr dr)
                             (* 4.0 dg dg)
                             (* (+ 2.0 (/ (- 255.0 rMean) 256.0)) db db)))
              (if (and (<= d2 maxD2) (< d2 bestDist))
                (setq bestDist d2 bestRow row)
              )
            )
          )
        )
      )
    )
  )
  bestRow
)

(defun scproj:r2l-resolve-ansi31 (vlaObj / bb dx dy maxDim tol)
  (setq bb (sca2d:obj-bbox vlaObj))
  (if (and bb (listp (car bb)) (listp (cadr bb)))
    (progn
      (setq dx     (abs (- (float (car (cadr bb)))  (float (car (car bb)))))
            dy     (abs (- (float (cadr (cadr bb))) (float (cadr (car bb)))))
            maxDim (max dx dy))
      (if (> maxDim 1e-6)
        (progn
          (setq tol (max 1e-3 (* 0.01 maxDim)))
          (cond
            ((<= (abs (- dx dy)) tol) (list "ANSI37" 0.0))
            ((> dy dx)                (list "ANSI31" 45.0))
            (T                        (list "ANSI31" 315.0))
          )
        )
        nil
      )
    )
    nil
  )
)

(defun scproj:r2l-apply-hatch-props (hObj targetLay colorStr transpStr propsMode / u rgbP tc a)
  (if (sca2d:live-vla-p hObj)
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list hObj targetLay))
      ;; Color via pure ActiveX (ZERO entmod on AcDbHatch!)
      (setq u (strcase (vl-string-trim " \t" (if colorStr (vl-princ-to-string colorStr) "BYLAYER"))))
      (cond
        ((= u "BYLAYER") (vl-catch-all-apply 'vla-put-Color (list hObj 256)))
        ((= u "BYBLOCK") (vl-catch-all-apply 'vla-put-Color (list hObj 0)))
        ((setq rgbP (sca2d:parse-rgb u))
         (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list hObj)))
         (if (and tc (not (vl-catch-all-error-p tc)))
           (progn
             (vl-catch-all-apply 'vla-put-ColorMethod (list tc 194))
             (vl-catch-all-apply 'vla-SetRGB (list tc (nth 0 rgbP) (nth 1 rgbP) (nth 2 rgbP)))
             (vl-catch-all-apply 'vla-put-TrueColor (list hObj tc))
           )
         )
        )
        ((and (setq a (sca2d:parse-int u)) (>= a 1) (<= a 255))
         (vl-catch-all-apply 'vla-put-Color (list hObj a))
        )
        (T (vl-catch-all-apply 'vla-put-Color (list hObj 8)))
      )
      ;; Transparency via pure ActiveX
      (setq u (strcase (vl-string-trim " \t%" (if transpStr (vl-princ-to-string transpStr) "50"))))
      (vl-catch-all-apply 'vlax-put-property
        (list hObj 'EntityTransparency
              (cond ((= u "BYLAYER") "ByLayer")
                    ((= u "BYBLOCK") "ByBlock")
                    (T u))))
      ;; Linetype / Lineweight
      (vl-catch-all-apply 'vla-put-Linetype
        (list hObj (if (= (strcase propsMode) "BYBLOCK") "ByBlock" "ByLayer")))
      (vl-catch-all-apply 'vla-put-Lineweight
        (list hObj (if (= (strcase propsMode) "BYBLOCK") -2 -1)))
    )
  )
)

(defun scproj:r2l-is-custom-pat-p (patName / pDir)
  (and patName (= (type patName) 'STR)
       (or (findfile (strcat patName ".pat"))
           (and (fboundp 'CadSetup:GetDir)
                (setq pDir (strcat (CadSetup:GetDir) "\\Database\\patterns\\" patName ".pat"))
                (findfile pDir))))
)

;; Compute Card 3 signature for 0ms R2L caching on unchanged blocks
(defun scproj:r2l-card3-sig (card3Kv card3Rows / parts p r)
  (setq parts nil)
  (foreach p card3Kv
    (setq parts (cons (strcat (vl-princ-to-string (car p)) "=" (vl-princ-to-string (cdr p))) parts))
  )
  (foreach r card3Rows
    (setq parts (cons (sca2d:row-fingerprint r) parts))
  )
  (sca2d:str-hash (sca2d:str-join "|" (reverse parts)))
)

;; Create hatches from a single Region inside targetSpace/block using native .NET ScA2dHatchFromRegion
;; (fallback to ActiveX vla-AddHatch if .NET unavailable).
(defun scproj:hatch-region-native (doc targetSpace regObj patName effScale effDeg targetLay hColor hTransp propsMode /
                                   patU patType angRad regH netRes h hEn hObj out loopArr)
  (setq patU    (strcase (if (and patName (= (type patName) 'STR) (> (strlen patName) 0)) patName "ANSI31"))
        patType (cond ((= patU "SOLID") 1)
                      ((scproj:r2l-is-custom-pat-p patU) 2)
                      (T 1))
        angRad  (* (float effDeg) (/ pi 180.0))
        out     nil)
  (if (and (sca2d:live-vla-p regObj) (fboundp 'CadSetup:ScA2dHatchFromRegion))
    (progn
      (setq regH   (vla-get-Handle regObj)
            netRes (vl-catch-all-apply 'CadSetup:ScA2dHatchFromRegion
                     (list regH patType patU (max 0.01 (float effScale)) angRad)))
      (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (listp (car netRes)))
        (foreach h (car netRes)
          (if (and (setq hEn (handent h))
                   (sca2d:live-vla-p (setq hObj (vl-catch-all-apply 'vlax-ename->vla-object (list hEn)))))
            (progn
              (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
              (scproj:r2l-tag-gen-hatch hEn regH)
              (setq out (cons hObj out))
            )
          )
        )
      )
    )
    ;; Guarded ActiveX fallback if .NET engine isn't loaded
    (if (and (sca2d:live-vla-p regObj) (sca2d:live-vla-p targetSpace))
      (progn
        (setq hObj (vl-catch-all-apply 'vla-AddHatch
                     (list targetSpace patType patU :vlax-false)))
        (if (sca2d:live-vla-p hObj)
          (progn
            (setq loopArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
            (vlax-safearray-put-element loopArr 0 regObj)
            (vl-catch-all-apply 'vla-AppendOuterLoop (list hObj loopArr))
            (if (/= patU "SOLID")
              (progn
                (vl-catch-all-apply 'vla-put-PatternScale (list hObj (max 0.01 (float effScale))))
                (vl-catch-all-apply 'vla-put-PatternAngle (list hObj angRad))
              )
            )
            (vl-catch-all-apply 'vla-Evaluate (list hObj))
            (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
            (scproj:r2l-tag-gen-hatch (vlax-vla-object->ename hObj) (vla-get-Handle regObj))
            (setq out (list hObj))
          )
        )
      )
    )
  )
  (reverse out)
)

;; Backward-compatible helper used by standalone SC2D-SECT
(defun scproj:hatch-regions (mspace regions patName hScale hAngle layName /
                             doc hatches reg align effPat effDeg created)
  (setq doc     (vla-get-ActiveDocument (vlax-get-acad-object))
        hatches nil
        patName (if (and patName (/= patName "") (/= (strcase patName) "NONE")) patName "ANSI31")
        hScale  (max 0.05 (if (numberp hScale) (float hScale) 1.5))
        hAngle  (if (numberp hAngle) (float hAngle) 0.0))
  (foreach reg regions
    (if (sca2d:live-vla-p reg)
      (progn
        (setq effPat patName
              effDeg hAngle)
        (if (and (= (strcase patName) "ANSI31") (= (sca2d:cfg 'auto-align-ansi31) 1)
                 (setq align (scproj:r2l-resolve-ansi31 reg)))
          (setq effPat (nth 0 align) effDeg (nth 1 align))
        )
        (setq created (scproj:hatch-region-native doc mspace reg effPat hScale effDeg
                        layName (sca2d:cfg 'hatch-color) (sca2d:cfg 'hatch-transp) "BYLAYER"))
        (setq hatches (append hatches created))
      )
    )
  )
  hatches
)

;; FULL PHASE D2 CARD 3 R2L POST-PASS ON NAMED VIEW BLOCKS
;; Processes every block reference in blkVlas:
;;   - Relayers curves & regions inside block definitions onto Card 3 layers
;;   - Hatches BOTH Section AND Elevation regions via CadSetup:ScA2dHatchFromRegion
;;   - Skips unchanged blocks via SCA2D_R2L_SYNC_SIG XRecord cache!
(defun scproj:apply-card3-r2l-on-blocks (doc blkVlas card3Kv card3Rows /
                                         layers lockedLayers layObj cfg
                                         scaleMult hTranspDef hColorDef createHatch autoAlign
                                         overwriteP propsMode rgbTol sig
                                         relayedCnt hatchCnt blk bName bLayU prevSig blkDef
                                         isSecBlk isElevBlk ents e en ed oType rgbInt row act targetLay
                                         pat hSc hAng hTr align newHatches oldHatches)
  (setq relayedCnt 0 hatchCnt 0)
  (if (or (null blkVlas) (null card3Rows))
    (list 0 0)
    (progn
      (setq cfg        (sca2d:merge-cfg *SCA2D-CFG* card3Kv)
            scaleMult  (if (numberp (cdr (assoc 'hatch-scale-mult cfg))) (float (cdr (assoc 'hatch-scale-mult cfg))) 1.0)
            hTranspDef (if (cdr (assoc 'hatch-transp cfg)) (cdr (assoc 'hatch-transp cfg)) "50")
            hColorDef  (if (cdr (assoc 'hatch-color cfg))  (cdr (assoc 'hatch-color cfg))  "8")
            createHatch (= (cdr (assoc 'create-hatches cfg)) 1)
            autoAlign   (= (cdr (assoc 'auto-align-ansi31 cfg)) 1)
            overwriteP  (= (cdr (assoc 'overwrite-layers cfg)) 1)
            propsMode  (if (cdr (assoc 'entity-props cfg)) (cdr (assoc 'entity-props cfg)) "BYLAYER")
            rgbTol     (if (numberp (cdr (assoc 'rgb-tolerance cfg))) (fix (cdr (assoc 'rgb-tolerance cfg))) 12)
            sig        (scproj:r2l-card3-sig card3Kv card3Rows))

      ;; 1. Sync Card 3 layers upfront
      (scproj:sync-card3-layers doc card3Rows overwriteP)

      ;; 2. Temporarily unlock all locked layers once
      (setq layers (vla-get-Layers doc) lockedLayers nil)
      (vlax-for layObj layers
        (if (= (vla-get-Lock layObj) :vlax-true)
          (progn
            (setq lockedLayers (cons (vla-get-Name layObj) lockedLayers))
            (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
          )
        )
      )

      ;; 3. Process each named view block definition
      (foreach blk blkVlas
        (if (and (sca2d:live-vla-p blk)
                 (= (strcase (vla-get-ObjectName blk)) "ACDBBLOCKREFERENCE"))
          (progn
            (setq bName   (vla-get-Name blk)
                  bLayU   (strcase (vla-get-Layer blk))
                  prevSig (if (fboundp 'CadSetup:ScA2dReadXrec)
                            (car (CadSetup:ScA2dReadXrec (vla-get-Handle blk) "SCA2D_R2L_SYNC_SIG"))
                            nil))
            (if (/= prevSig sig)
              (progn
                (setq blkDef    (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) bName))
                      isSecBlk  (or (wcmatch bLayU "*SECTION*")   (wcmatch (strcase bName) "*_SCA2D-SECTION"))
                      isElevBlk (or (wcmatch bLayU "*ELEVATION*") (wcmatch (strcase bName) "*_SCA2D-ELEVATION"))
                      ents      nil
                      oldHatches nil
                      newHatches nil)
                (if (sca2d:live-vla-p blkDef)
                  (progn
                    ;; Snapshot block entities (including unpacking nested SOLPROF sub-blocks if any)
                    (vlax-for e blkDef
                      (if (sca2d:live-vla-p e)
                        (setq ents (cons e ents))
                      )
                    )
                    (setq ents (reverse ents))

                    ;; Remove prior R2L-generated hatches first (100% idempotent!)
                    (foreach e ents
                      (if (and (= (strcase (vla-get-ObjectName e)) "ACDBHATCH")
                               (scproj:r2l-is-gen-hatch-p (vlax-vla-object->ename e)))
                        (setq oldHatches (cons e oldHatches))
                      )
                    )
                    (foreach e oldHatches (sca2d:safe-delete e))

                    ;; Walk remaining entities (recursing 1 level into anonymous SOLPROF PV/PH sub-blocks!)
                    (foreach e ents
                      (if (sca2d:live-vla-p e)
                        (progn
                          (setq oType (strcase (vla-get-ObjectName e)))
                          (cond
                            ;; Nested SOLPROF anonymous sub-block inside named view block -> relayer its curves!
                            ((= oType "ACDBBLOCKREFERENCE")
                             (scproj:r2l-relayer-subblock doc (vla-get-Name e) card3Rows rgbTol propsMode)
                            )
                            ;; Region (Section cut OR Elevation fill!)
                            ((= oType "ACDBREGION")
                             (setq en     (vlax-vla-object->ename e)
                                   rgbInt (scproj:r2l-get-orig-rgb en))
                             (if rgbInt
                               (progn
                                 (scproj:r2l-save-orig-rgb en rgbInt)
                                 (setq row (scproj:r2l-match-row rgbInt card3Rows rgbTol))
                                 (if row
                                   (progn
                                     (setq act       (strcase (vl-princ-to-string (cdr (assoc 'action row))))
                                           targetLay (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
                                     (if (/= act "SKIP")
                                       (progn
                                         (vl-catch-all-apply 'vla-put-Layer (list e targetLay))
                                         (vl-catch-all-apply 'vla-put-Color (list e 256))
                                         (vl-catch-all-apply 'vla-put-Linetype
                                           (list e (if (= (strcase propsMode) "BYBLOCK") "ByBlock" "ByLayer")))
                                         (vl-catch-all-apply 'vla-put-Lineweight
                                           (list e (if (= (strcase propsMode) "BYBLOCK") -2 -1)))
                                         (setq relayedCnt (1+ relayedCnt))

                                         ;; Generate native B-Rep Hatch for BOTH Section AND Elevation regions!
                                         (if (and createHatch (or isSecBlk isElevBlk))
                                           (progn
                                             (setq pat  (if isElevBlk "SOLID"
                                                          (if (cdr (assoc 'hatch-pat row)) (cdr (assoc 'hatch-pat row)) "ANSI31"))
                                                   hSc  (* scaleMult (if (numberp (cdr (assoc 'h-scale row))) (float (cdr (assoc 'h-scale row))) 1.0))
                                                   hAng (if (numberp (cdr (assoc 'h-angle row))) (float (cdr (assoc 'h-angle row))) 0.0)
                                                   hTr  (if (and (cdr (assoc 'h-transp row)) (/= (cdr (assoc 'h-transp row)) "-"))
                                                          (cdr (assoc 'h-transp row))
                                                          hTranspDef))
                                             (if (and (not isElevBlk) (= (strcase pat) "ANSI31") autoAlign
                                                      (setq align (scproj:r2l-resolve-ansi31 e)))
                                               (setq pat (nth 0 align) hAng (nth 1 align))
                                             )
                                             (if (/= (strcase pat) "NONE")
                                               (progn
                                                 (setq newHatches
                                                   (append newHatches
                                                     (scproj:hatch-region-native doc blkDef e pat hSc hAng targetLay
                                                       (if isElevBlk "BYLAYER" hColorDef) hTr propsMode)))
                                                 (setq hatchCnt (+ hatchCnt (length newHatches)))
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
                            )
                            ;; Direct curves inside block definition
                            ((not (member oType '("ACDBHATCH" "ACDBTEXT" "ACDBMTEXT")))
                             (setq en     (vlax-vla-object->ename e)
                                   rgbInt (scproj:r2l-get-orig-rgb en))
                             (if rgbInt
                               (progn
                                 (scproj:r2l-save-orig-rgb en rgbInt)
                                 (setq row (scproj:r2l-match-row rgbInt card3Rows rgbTol))
                                 (if row
                                   (progn
                                     (setq act       (strcase (vl-princ-to-string (cdr (assoc 'action row))))
                                           targetLay (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
                                     (if (/= act "SKIP")
                                       (progn
                                         (vl-catch-all-apply 'vla-put-Layer (list e targetLay))
                                         (vl-catch-all-apply 'vla-put-Color (list e 256))
                                         (vl-catch-all-apply 'vla-put-Linetype
                                           (list e (if (= (strcase propsMode) "BYBLOCK") "ByBlock" "ByLayer")))
                                         (vl-catch-all-apply 'vla-put-Lineweight
                                           (list e (if (= (strcase propsMode) "BYBLOCK") -2 -1)))
                                         (setq relayedCnt (1+ relayedCnt))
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
                    )

                    (if newHatches (scproj:set-draw-order blkDef newHatches nil))
                    (if (fboundp 'CadSetup:ScA2dWriteXrec)
                      (CadSetup:ScA2dWriteXrec (vla-get-Handle blk) "SCA2D_R2L_SYNC_SIG" (list sig))
                    )
                  )
                )
              )
            )
          )
        )
      )

      ;; 4. Re-lock originally locked layers
      (foreach bName lockedLayers
        (if (tblsearch "LAYER" bName)
          (progn
            (setq layObj (vl-catch-all-apply 'vla-Item (list layers bName)))
            (if (sca2d:live-vla-p layObj)
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
            )
          )
        )
      )
      (list relayedCnt hatchCnt)
    )
  )
)

(defun scproj:r2l-relayer-subblock (doc subBlkName card3Rows rgbTol propsMode /
                                    subDef e en rgbInt row act targetLay)
  (setq subDef (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) subBlkName)))
  (if (sca2d:live-vla-p subDef)
    (vlax-for e subDef
      (if (and (sca2d:live-vla-p e)
               (not (member (strcase (vla-get-ObjectName e)) '("ACDBHATCH" "ACDBBLOCKREFERENCE"))))
        (progn
          (setq en     (vlax-vla-object->ename e)
                rgbInt (scproj:r2l-get-orig-rgb en))
          (if rgbInt
            (progn
              (scproj:r2l-save-orig-rgb en rgbInt)
              (setq row (scproj:r2l-match-row rgbInt card3Rows rgbTol))
              (if row
                (progn
                  (setq act       (strcase (vl-princ-to-string (cdr (assoc 'action row))))
                        targetLay (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
                  (if (/= act "SKIP")
                    (progn
                      (vl-catch-all-apply 'vla-put-Layer (list e targetLay))
                      (vl-catch-all-apply 'vla-put-Color (list e 256))
                      (vl-catch-all-apply 'vla-put-Linetype
                        (list e (if (= (strcase propsMode) "BYBLOCK") "ByBlock" "ByLayer")))
                      (vl-catch-all-apply 'vla-put-Lineweight
                        (list e (if (= (strcase propsMode) "BYBLOCK") -2 -1)))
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
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6: VIEW META FRAME (SCA2D_VIEW_META) & STANDALONE C:SC2D-PROJ
;;; ----------------------------------------------------------------------------

(defun scproj:write-view-frame (doc mspace ownerHandle viewCode planeMode scaleVal origin3d msCenter halfW halfH /
                                vpLay sa pl)
  (setq vpLay (sca2d:ensure-layer doc "VPFRAME" 250 nil)
        sa    (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list (- (car msCenter) halfW) (- (cadr msCenter) halfH)
          (+ (car msCenter) halfW) (- (cadr msCenter) halfH)
          (+ (car msCenter) halfW) (+ (cadr msCenter) halfH)
          (- (car msCenter) halfW) (+ (cadr msCenter) halfH)))
  (setq pl (vla-AddLightweightPolyline mspace sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Layer (list pl vpLay))
  (if (fboundp 'CadSetup:ScA2dWriteXrec)
    (progn
      (CadSetup:ScA2dWriteXrec (vla-get-Handle pl) "SCA2D_VIEW_META"
        (list ownerHandle viewCode planeMode (rtos (float scaleVal) 2 6)
              (strcat (rtos (car origin3d) 2 4) "," (rtos (cadr origin3d) 2 4) "," (rtos (caddr origin3d) 2 4))
              (strcat (rtos (car msCenter) 2 4) "," (rtos (cadr msCenter) 2 4))
              (rtos (* 2.0 (float halfW)) 2 4)
              (rtos (* 2.0 (float halfH)) 2 4)))
      (scproj:tag-view-entity pl ownerHandle viewCode "FRAME")
    )
  )
  pl
)

;; Standalone 1:1 Native Projection Command (SC2D-PROJ)
(defun c:SC2D-PROJ ( / *error* doc mspace es obj kw vDir pt bb origin3d colRes normS refS pkgRes vw vh)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (setq *SCA2D-SCRATCH-VP-HANDLE* nil)
    (if (fboundp 'sca2d:recover-session) (sca2d:recover-session T))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-PROJ Error]: " msg))
    )
    (princ)
  )

  (setq es (entsel "\n[SC2D-PROJ] Select 3D Block or Solid3d to project at 1:1: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es)))) (sca2d:live-vla-p obj))
    (progn
      (initget "Front Top Right Left Back Bottom Iso")
      (setq kw   (getkword "\n[SC2D-PROJ] View direction [Front/Top/Right/Left/Back/Bottom/Iso] <Front>: ")
            kw   (if kw kw "Front")
            vDir (cond ((= kw "Top")    '(0.0 0.0 1.0))
                       ((= kw "Bottom") '(0.0 0.0 -1.0))
                       ((= kw "Right")  '(1.0 0.0 0.0))
                       ((= kw "Left")   '(-1.0 0.0 0.0))
                       ((= kw "Back")   '(0.0 1.0 0.0))
                       ((= kw "Iso")    '(1.0 -1.0 0.8))
                       (T               '(0.0 -1.0 0.0)))
            pt   (getpoint "\n[SC2D-PROJ] Pick 1:1 Model Space target center: "))
      (if pt
        (progn
          (setq pt       (trans pt 1 0)
                bb       (sca2d:obj-bbox obj)
                origin3d (if bb (scmath:v* (scmath:v+ (car bb) (cadr bb)) 0.5) '(0.0 0.0 0.0)))
          (if (fboundp 'sca2d:sysvar-snapshot-save) (sca2d:sysvar-snapshot-save))
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setvar "CMDECHO" 0) (setvar "OSMODE" 0) (setvar "LAYOUTREGENCTL" 2)
          (scproj:ensure-role-layers doc)
          (setq colRes (scproj:collect-solids-for-view doc mspace obj nil (strcase kw))
                normS  (nth 0 colRes)
                refS   (nth 1 colRes)
                pkgRes (scproj:project-and-package-view doc mspace normS refS (nth 4 colRes)
                         vDir origin3d pt
                         (= (sca2d:cfg 'show-hidden) 1)
                         (= (sca2d:cfg 'enable-elev-fill) 1)
                         (if (sca2d:cfg 'elev-fill-mode) (sca2d:cfg 'elev-fill-mode) "OCCLUDED")
                         (if (= (strcase (vla-get-ObjectName obj)) "ACDBBLOCKREFERENCE") (vla-get-Name obj) "SOLID")
                         (strcase kw) (strcase kw) 0.05 (vla-get-Handle obj))
                vw     (cdr (assoc 'width pkgRes))
                vh     (cdr (assoc 'height pkgRes)))
          (scproj:write-view-frame doc mspace (vla-get-Handle obj) (strcase kw) (strcase kw) 0.05
            origin3d pt (* 0.55 vw) (* 0.55 vh))
          (setq *SCA2D-SCRATCH-VP-HANDLE* nil)
          (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (if (fboundp 'sca2d:sysvar-snapshot-restore) (sca2d:sysvar-snapshot-restore))
          (princ (strcat "\n[SC2D-PROJ OK] Projected 1:1 " kw " view ("
                         (itoa (length (cdr (assoc 'blocks pkgRes)))) " named block(s), "
                         (rtos vw 2 1) " x " (rtos vh 2 1) ")."))
        )
      )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/07_SCA2D_Projection_Engine.lsp] Industrial Native Projection & R2L Hatch Engine loaded.")
)
(princ)
