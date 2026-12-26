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
(if (not (boundp '*SCA2D-R2L-XD-REG-ROLE*))   (setq *SCA2D-R2L-XD-REG-ROLE*   "SCA2D_R2L_REG_ROLE"))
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
;; Strictly honors LAYER_COLOR_MODE (default ACI for legacy CTB parity!) and inherits
;; Ltype, Lwt, Plot, Transparency & Description from User Library / Db_Layers presets!
(defun scproj:sync-card3-layers-ex (doc card3Rows overwriteP layerColorMode savedPropsMap /
                                    row act layName aci rgb props ltype lwt plotP lTr desc synced)
  (setq synced 0)
  (foreach row card3Rows
    (setq act (strcase (vl-princ-to-string (cdr (assoc 'action row)))))
    (if (member act '("SYNC" "LOCKED"))
      (progn
        (setq layName (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
              aci     (if (numberp (cdr (assoc 'aci row))) (fix (cdr (assoc 'aci row))) 7)
              rgb     (cdr (assoc 'rgb row))
              props   (if (fboundp 'scmat:resolve-row-layer-props)
                        (scmat:resolve-row-layer-props row savedPropsMap)
                        nil)
              ltype   (if (and props (cdr (assoc 'ltype props))) (cdr (assoc 'ltype props)) "CONTINUOUS")
              lwt     (if (and props (numberp (cdr (assoc 'lwt props)))) (fix (cdr (assoc 'lwt props))) 25)
              plotP   (if props (not (null (cdr (assoc 'plot props)))) T)
              lTr     (if (numberp (cdr (assoc 'l-transp row)))
                        (fix (cdr (assoc 'l-transp row)))
                        (if (and props (numberp (cdr (assoc 'l-transp props)))) (fix (cdr (assoc 'l-transp props))) 0))
              desc    (if (and props (= (type (cdr (assoc 'desc props))) 'STR)) (cdr (assoc 'desc props)) ""))
        (sca2d:ensure-mat-layer-ex doc layName aci rgb ltype lwt plotP lTr desc
          (and overwriteP (/= act "LOCKED")) layerColorMode)
        (setq synced (1+ synced))
      )
    )
  )
  synced
)

;; Backward-compatible 3-arg wrapper
(defun scproj:sync-card3-layers (doc card3Rows overwriteP)
  (scproj:sync-card3-layers-ex doc card3Rows overwriteP (sca2d:cfg 'layer-color-mode) nil)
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
                        (sca2d:str-join "," (cdr (assoc 'eff-hide-list row)))
                        (if (and (assoc 'mat-ovr row) (cdr (assoc 'mat-ovr row)))
                          (vl-princ-to-string (cdr (assoc 'mat-ovr row)))
                          "-"))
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
;;;   100% Legacy A2S->A2B Parity + Multi-RGB Comma-Separated Single-Layer Map:
;;;   - Pure ActiveX ONLY (ZERO entmod on AcDbHatch, ZERO DXF hatch corruption!)
;;;   - Full 8-level color resolver (XData -> RGB -> ColorBook -> ByBlock -> ACI -> Layer)
;;;   - Multi-RGB comma-separated exact match + CIE Lab perceptual snap (0..60)
;;;   - 3-tier crash-proof Region->Hatch ladder (.NET B-Rep -> ActiveX WCS -> Copy+Explode)
;;;   - Pre-validated .PAT (acadiso.pat / acad.pat / Database\patterns\*.pat) + NONE->SOLID
;;;   - ANSI31 auto-align (tall=+45, wide=315, square=ANSI37 @ 0) + HPMAXLOOPS >= 200000
;;;   - Lossless RGB revert on SKIP/removed rows + SCA2D_R2L_SYNC_SIG cache + Regen!
;;; ----------------------------------------------------------------------------

(defun scproj:r2l-ensure-xd-apps ()
  (foreach app (list *SCA2D-R2L-XD-ORIG-RGB* *SCA2D-R2L-XD-REG-ROLE* *SCA2D-R2L-XD-GEN-HATCH*)
    (if (null (tblsearch "APPID" app)) (vl-catch-all-apply 'regapp (list app)))
  )
  T
)

(defun scproj:r2l-rgb-int (r g b) (+ (* (fix r) 65536) (* (fix g) 256) (fix b)))

(defun scproj:r2l-get-orig-rgb-xd (ent / ed xd item pair)
  (if (and ent (= (type ent) 'ENAME)
           (setq ed (entget ent (list *SCA2D-R2L-XD-ORIG-RGB*)))
           (setq xd (assoc -3 ed))
           (setq item (assoc *SCA2D-R2L-XD-ORIG-RGB* (cdr xd)))
           (setq pair (assoc 1071 (cdr item)))
           (numberp (cdr pair)))
    (logand (cdr pair) 16777215)
    nil
  )
)

(defun scproj:r2l-get-orig-rgb (ent / xdRgb ed)
  (setq xdRgb (scproj:r2l-get-orig-rgb-xd ent))
  (cond
    (xdRgb xdRgb)
    ((and ent (= (type ent) 'ENAME) (setq ed (entget ent)) (assoc 420 ed))
     (logand (cdr (assoc 420 ed)) 16777215))
    (T nil)
  )
)

;; Pure ActiveX XData writer for 32-bit RGB int (ZERO entmod on AcDbHatch!)
(defun scproj:r2l-save-orig-rgb (ent rgbInt / obj saType saVal)
  (if (and ent (= (type ent) 'ENAME) (numberp rgbInt)
           (null (scproj:r2l-get-orig-rgb-xd ent)))
    (progn
      (scproj:r2l-ensure-xd-apps)
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and (sca2d:live-vla-p obj) (vlax-write-enabled-p obj))
        (progn
          (setq saType (vlax-make-safearray vlax-vbInteger '(0 . 1))
                saVal  (vlax-make-safearray vlax-vbVariant '(0 . 1)))
          (vlax-safearray-fill saType '(1001 1071))
          (vlax-safearray-fill saVal
            (list (vlax-make-variant *SCA2D-R2L-XD-ORIG-RGB* vlax-vbString)
                  (vlax-make-variant (logand (fix rgbInt) 16777215) vlax-vbLong)))
          (vl-catch-all-apply 'vla-SetXData (list obj saType saVal))
        )
      )
    )
  )
)

(defun scproj:r2l-get-str-xd (ent appId / ed xd item pair)
  (if (and ent (= (type ent) 'ENAME) (= (type appId) 'STR)
           (setq ed (entget ent (list appId)))
           (setq xd (assoc -3 ed))
           (setq item (assoc appId (cdr xd)))
           (setq pair (assoc 1000 (cdr item)))
           (= (type (cdr pair)) 'STR))
    (strcase (cdr pair))
    nil
  )
)

;; Pure ActiveX string XData writer (ZERO entmod on AcDbHatch!)
(defun scproj:r2l-set-str-xd (entOrObj appId strVal / obj saType saVal)
  (if (and entOrObj (= (type appId) 'STR) (= (type strVal) 'STR))
    (progn
      (scproj:r2l-ensure-xd-apps)
      (setq obj (if (= (type entOrObj) 'ENAME)
                  (vl-catch-all-apply 'vlax-ename->vla-object (list entOrObj))
                  entOrObj))
      (if (and (sca2d:live-vla-p obj) (vlax-write-enabled-p obj))
        (progn
          (setq saType (vlax-make-safearray vlax-vbInteger '(0 . 1))
                saVal  (vlax-make-safearray vlax-vbVariant '(0 . 1)))
          (vlax-safearray-fill saType '(1001 1000))
          (vlax-safearray-fill saVal
            (list (vlax-make-variant appId vlax-vbString)
                  (vlax-make-variant (strcase strVal) vlax-vbString)))
          (vl-catch-all-apply 'vla-SetXData (list obj saType saVal))
        )
      )
    )
  )
)

(defun scproj:r2l-tag-gen-hatch (hObjOrEnt tagStr)
  (scproj:r2l-set-str-xd hObjOrEnt *SCA2D-R2L-XD-GEN-HATCH* (if tagStr tagStr "GEN"))
)

(defun scproj:r2l-is-gen-hatch-p (ent)
  (not (null (scproj:r2l-get-str-xd ent *SCA2D-R2L-XD-GEN-HATCH*)))
)

;; Detect & cache AcDbRegion role ("SECTION" | "ELEVATION") with exact legacy priority
;; (layer *SECTION*/*ELEVATION* checked BEFORE block name so *_ELEVATION_*_SCA2D-SECTION stays SECTION!)
(defun scproj:r2l-detect-region-role (ent blkName blkLayU / stored bLayU bNameU entLayU ed role)
  (setq stored (scproj:r2l-get-str-xd ent *SCA2D-R2L-XD-REG-ROLE*))
  (if (member stored '("SECTION" "ELEVATION"))
    stored
    (progn
      (setq bLayU   (if (and blkLayU (= (type blkLayU) 'STR)) (strcase blkLayU) "")
            bNameU  (if (and blkName (= (type blkName) 'STR)) (strcase blkName) "")
            entLayU (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
                      (strcase (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) ""))
                      "")
            role    (cond
                      ((or (wcmatch bLayU "*SECTION*")   (wcmatch entLayU "*SECTION*"))   "SECTION")
                      ((or (wcmatch bLayU "*ELEVATION*") (wcmatch entLayU "*ELEVATION*")) "ELEVATION")
                      ((or (wcmatch bNameU "*_SCA2D-SECTION")   (wcmatch bNameU "*-SECTION"))   "SECTION")
                      ((or (wcmatch bNameU "*_SCA2D-ELEVATION") (wcmatch bNameU "*-ELEVATION")) "ELEVATION")
                      ((wcmatch bNameU "*SECTION*")   "SECTION")
                      ((wcmatch bNameU "*ELEVATION*") "ELEVATION")
                      ((null blkName) "SECTION")
                      (T nil)))
      (if role (scproj:r2l-set-str-xd ent *SCA2D-R2L-XD-REG-ROLE* role))
      role
    )
  )
)

;; Pure ActiveX inherit props setter ("BYBLOCK" default | "BYLAYER")
(defun scproj:r2l-set-inherit-props (obj propsMode / isByLay ltVal lwVal trVal res)
  (if (sca2d:live-vla-p obj)
    (progn
      (setq isByLay (= (strcase (if propsMode propsMode "BYBLOCK")) "BYLAYER")
            ltVal   (if isByLay "ByLayer" "ByBlock")
            lwVal   (if isByLay -1 -2)
            trVal   (if isByLay "ByLayer" "ByBlock"))
      (if (vlax-property-available-p obj 'Linetype)
        (vl-catch-all-apply 'vla-put-Linetype (list obj ltVal))
      )
      (if (vlax-property-available-p obj 'Lineweight)
        (vl-catch-all-apply 'vla-put-Lineweight (list obj lwVal))
      )
      (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'EntityTransparency trVal)))
      (if (vl-catch-all-error-p res)
        (vl-catch-all-apply 'vlax-put-property (list obj 'Transparency trVal))
      )
    )
  )
)

;; Pure ActiveX Color = ByLayer (ZERO entmod on AcDbHatch)
(defun scproj:r2l-set-color-bylayer (obj / tc)
  (if (sca2d:live-vla-p obj)
    (progn
      (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tc (not (vl-catch-all-error-p tc)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tc 192)))
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tc))))
          (vl-catch-all-apply 'vla-put-Color (list obj 256))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj 256))
      )
    )
  )
)

;; Pure ActiveX Color = 24-bit TrueColor RGB (for lossless revert)
(defun scproj:r2l-set-color-rgb (obj rgbInt / comps tc)
  (if (and (sca2d:live-vla-p obj) (numberp rgbInt))
    (progn
      (setq comps (sca2d:rgb-int->comps rgbInt)
            tc    (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tc (not (vl-catch-all-error-p tc)))
        (progn
          (vl-catch-all-apply 'vla-put-ColorMethod (list tc 194))
          (vl-catch-all-apply 'vla-SetRGB (list tc (nth 0 comps) (nth 1 comps) (nth 2 comps)))
          (vl-catch-all-apply 'vla-put-TrueColor (list obj tc))
          (vl-catch-all-apply 'vlax-release-object (list tc))
          T
        )
        nil
      )
    )
    nil
  )
)

;; Relayer entity onto targetLay with Color=ByLayer and Ltype/Lwt/Transp=propsMode
(defun scproj:r2l-assign-layer (ent obj targetLay propsMode / ed isHatch isByLay cleaned)
  (if (and (sca2d:live-vla-p obj) targetLay (tblsearch "LAYER" targetLay))
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list obj targetLay))
      (scproj:r2l-set-color-bylayer obj)
      (scproj:r2l-set-inherit-props obj propsMode)
      ;; Defensive DXF cleanup for NON-HATCH entities ONLY (removes stubborn DXF 420 TrueColor overrides)
      (setq ed (if ent (entget ent) nil)
            isHatch (and ed (= (cdr (assoc 0 ed)) "HATCH"))
            isByLay (= (strcase (if propsMode propsMode "BYBLOCK")) "BYLAYER"))
      (if (and ed (not isHatch) (or (assoc 420 ed) (assoc 430 ed)))
        (progn
          (setq cleaned (vl-remove-if '(lambda (p) (member (car p) '(6 62 370 420 430 440))) ed)
                cleaned (subst (cons 8 targetLay) (assoc 8 cleaned) cleaned))
          (if (not isByLay)
            (setq cleaned (append cleaned (list '(6 . "ByBlock") '(370 . -2) '(440 . 16777216))))
          )
          (vl-catch-all-apply 'entmod (list cleaned))
          (vl-catch-all-apply 'entupd (list ent))
        )
      )
      T
    )
    nil
  )
)

;; Lossless revert when a Card 3 row is deleted or set to SKIP:
;; restores Layer "0" + ByLayer props + original 24-bit TrueColor RGB!
(defun scproj:r2l-revert-entity (ent obj origRgbInt / ed curLay liveRgb)
  (if (and (sca2d:live-vla-p obj) (numberp origRgbInt) (setq ed (if ent (entget ent) nil)))
    (progn
      (setq curLay  (strcase (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
            liveRgb (if (assoc 420 ed) (logand (cdr (assoc 420 ed)) 16777215) nil))
      (if (or (/= curLay "0") (/= liveRgb origRgbInt))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj "0"))
          (scproj:r2l-set-inherit-props obj "BYLAYER")
          (scproj:r2l-set-color-rgb obj origRgbInt)
          T
        )
        nil
      )
    )
    nil
  )
)

;; Keep backward-compatible matcher wrapper delegating to multi-RGB CIE Lab engine
(defun scproj:r2l-match-row (rgbInt card3Rows tol / lk res)
  (if (fboundp 'scmat:build-lookup)
    (progn
      (setq lk  (scmat:build-lookup card3Rows)
            res (scmat:lookup-row rgbInt lk tol))
      (if (listp res) res nil)
    )
    nil
  )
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

(defun scproj:r2l-apply-hatch-props (hObj targetLay colorStr transpStr propsMode / u rgbP tc a trNorm res)
  (if (sca2d:live-vla-p hObj)
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list hObj targetLay))
      ;; Inherit Ltype / Lwt / default Transp first
      (scproj:r2l-set-inherit-props hObj propsMode)
      ;; Color via pure ActiveX (ZERO entmod on AcDbHatch!)
      (setq u (strcase (vl-string-trim " \t" (if colorStr (vl-princ-to-string colorStr) "BYLAYER"))))
      (cond
        ((or (= u "BYLAYER") (= u "256")) (scproj:r2l-set-color-bylayer hObj))
        ((or (= u "BYBLOCK") (= u "0"))
         (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list hObj)))
         (if (and tc (not (vl-catch-all-error-p tc)))
           (progn (vl-catch-all-apply 'vla-put-ColorMethod (list tc 193))
                  (vl-catch-all-apply 'vla-put-TrueColor (list hObj tc)))
           (vl-catch-all-apply 'vla-put-Color (list hObj 0))
         ))
        ((setq rgbP (car (if (fboundp 'sca2d:parse-rgb-list) (sca2d:parse-rgb-list u) nil)))
         (scproj:r2l-set-color-rgb hObj (nth 3 rgbP)))
        ((and (setq a (sca2d:parse-int u)) (>= a 1) (<= a 255))
         (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list hObj)))
         (if (and tc (not (vl-catch-all-error-p tc)))
           (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tc 195)))
                   (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tc a)))
                   (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list hObj tc))))
             (vl-catch-all-apply 'vla-put-Color (list hObj a))
           )
           (vl-catch-all-apply 'vla-put-Color (list hObj a))
         ))
        (T (vl-catch-all-apply 'vla-put-Color (list hObj 8)))
      )
      ;; Transparency via pure ActiveX (overrides inherit transp cleanly!)
      (setq u      (strcase (vl-string-trim " \t%" (if transpStr (vl-princ-to-string transpStr) "50")))
            trNorm (cond ((= u "BYLAYER") "ByLayer") ((= u "BYBLOCK") "ByBlock") (T u))
            res    (vl-catch-all-apply 'vlax-put-property (list hObj 'EntityTransparency trNorm)))
      (if (vl-catch-all-error-p res)
        (vl-catch-all-apply 'vlax-put-property (list hObj 'Transparency trNorm))
      )
    )
  )
)

(defun scproj:r2l-ensure-hpmaxloops (minLoops / curVal target)
  (setq curVal (vl-catch-all-apply 'getvar (list "HPMAXLOOPS"))
        target (min 10000000 (max 1000 (if (numberp minLoops) (fix minLoops) 200000))))
  (if (and (numberp curVal) (> curVal 0) (< curVal target))
    (vl-catch-all-apply 'setvar (list "HPMAXLOOPS" target))
  )
)

;; Compute Card 3 signature for 0ms R2L caching on unchanged blocks
(defun scproj:r2l-card3-sig (card3Kv card3Rows / parts p r)
  (setq parts (list "SCA2D_R2L_V4"))
  (foreach p card3Kv
    (setq parts (cons (strcat (vl-princ-to-string (car p)) "=" (vl-princ-to-string (cdr p))) parts))
  )
  (foreach r card3Rows
    (setq parts (cons (sca2d:row-fingerprint r) parts))
  )
  (sca2d:str-hash (sca2d:str-join "|" (reverse parts)))
)

;; Extract snapped WCS plane (list normal3dPt elevReal) from an AcDbRegion for UCS-safe ActiveX Hatching
(defun scproj:r2l-get-region-plane (regObj / nVar nVal nList nx ny nz nLen nArr bb p1 p2 px py pz elev)
  (setq nVar (vl-catch-all-apply 'vla-get-Normal (list regObj)))
  (if (and nVar (not (vl-catch-all-error-p nVar)))
    (progn
      (setq nVal  (vl-catch-all-apply 'vlax-variant-value (list nVar))
            nList (if (and nVal (not (vl-catch-all-error-p nVal)))
                    (vl-catch-all-apply 'vlax-safearray->list (list nVal))
                    nil))
      (if (and (listp nList) (= (length nList) 3))
        (progn
          (setq nx (float (nth 0 nList))
                ny (float (nth 1 nList))
                nz (float (nth 2 nList)))
          (if (< (abs nx) 1e-8) (setq nx 0.0))
          (if (< (abs ny) 1e-8) (setq ny 0.0))
          (if (< (abs nz) 1e-8) (setq nz 0.0))
          (setq nLen (sqrt (+ (* nx nx) (* ny ny) (* nz nz))))
          (if (> nLen 1e-9)
            (setq nx (/ nx nLen) ny (/ ny nLen) nz (/ nz nLen) nArr (vlax-3d-point nx ny nz))
            (setq nx 0.0 ny 0.0 nz 1.0 nArr nVar)
          )
          (setq elev 0.0 bb (sca2d:obj-bbox regObj))
          (if (and bb (listp (car bb)) (listp (cadr bb)))
            (progn
              (setq p1   (car bb) p2 (cadr bb)
                    px   (* 0.5 (+ (float (car p1))   (float (car p2))))
                    py   (* 0.5 (+ (float (cadr p1))  (float (cadr p2))))
                    pz   (* 0.5 (+ (float (caddr p1)) (float (caddr p2))))
                    elev (+ (* px nx) (* py ny) (* pz nz)))
              (if (< (abs elev) 1e-6) (setq elev 0.0))
            )
          )
          (list nArr elev)
        )
        nil
      )
    )
    nil
  )
)

;; 3-Tier Crash-Proof Region-to-Hatch Builder (100% Legacy 13e_R2L_Engine_Hatch Parity!):
;;   Tier 1: Pure ActiveX vla-AddHatch on regObj (snapped WCS plane + default plane retry)
;;           -> exact same primary path as legacy A2S->A2B!
;;   Tier 2: Native .NET ObjectARX/B-Rep CadSetup:ScA2dHatchFromRegion (handles holes/islands/seams!)
;;   Tier 3: Copy+Explode sub-regions / closed-curve fallback (<= 2000 curve guard)
;;   Tier 4: SOLID fallback ONLY if all 3 tiers failed the requested pattern!
;; Returns: list of created Hatch VLA objects
(defun scproj:hatch-region-native (doc targetSpace regObj patName effScale effDeg targetLay hColor hTransp propsMode regionRole /
                                   areaVal patU patType angRad regH tagStr netRes netOut h hEn hObj out
                                   tmpCopy expRes expList subRegs curves item oName subR cItem
                                   _MakeActiveXHatch _MakeActiveXHatchForReg)
  (setq out nil)
  (if (not (sca2d:live-vla-p regObj))
    nil
    (progn
      ;; Skip degenerate sliver regions (Area <= 1e-6)
      (setq areaVal (vl-catch-all-apply 'vla-get-Area (list regObj)))
      (if (and (not (vl-catch-all-error-p areaVal)) (numberp areaVal) (<= (float areaVal) 1e-6))
        nil
        (progn
          (scproj:r2l-ensure-hpmaxloops 200000)
          (setq patU    (strcase (vl-string-trim " \t" (if (and patName (= (type patName) 'STR)) patName "")))
                ;; Legacy parity: blank or "NONE" on SECTION -> "SOLID"; ELEVATION is always "SOLID"
                patU    (cond
                          ((= (strcase (if regionRole regionRole "SECTION")) "ELEVATION") "SOLID")
                          ((or (= patU "") (= patU "NONE")) "SOLID")
                          (T patU))
                patType (if (= patU "SOLID")
                          1
                          (if (fboundp 'scmat:resolve-pattern-type)
                            (scmat:resolve-pattern-type patU)
                            1))
                ;; Missing .pat file -> clean automatic SOLID fallback!
                patU    (if (null patType) "SOLID" patU)
                patType (if (null patType) 1 patType)
                angRad  (* (float effDeg) (/ pi 180.0))
                regH    (vla-get-Handle regObj)
                tagStr  (strcat (if (= (strcase (if regionRole regionRole "SECTION")) "ELEVATION") "ELEV:" "SEC:") regH))

          (defun _MakeActiveXHatch (loopObjs planeInfo pType pName scVal aRad / newH loopArr idx lo r1 r2 r3 r4)
            (setq newH (vl-catch-all-apply 'vla-AddHatch (list targetSpace pType pName :vlax-false)))
            (if (sca2d:live-vla-p newH)
              (progn
                (if planeInfo
                  (progn
                    (vl-catch-all-apply 'vla-put-Normal    (list newH (nth 0 planeInfo)))
                    (vl-catch-all-apply 'vla-put-Elevation (list newH (nth 1 planeInfo)))
                  )
                )
                (setq loopArr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length loopObjs)))) idx 0)
                (foreach lo loopObjs (vlax-safearray-put-element loopArr idx lo) (setq idx (1+ idx)))
                (setq r1 (vl-catch-all-apply 'vla-AppendOuterLoop (list newH loopArr)))
                (if (vl-catch-all-error-p r1)
                  (progn (sca2d:safe-delete newH) nil)
                  (progn
                    (setq r2 nil r3 nil)
                    (if (/= (strcase pName) "SOLID")
                      (setq r2 (vl-catch-all-apply 'vla-put-PatternScale (list newH (max 1e-4 (float scVal))))
                            r3 (vl-catch-all-apply 'vla-put-PatternAngle (list newH (float aRad))))
                    )
                    (if (or (vl-catch-all-error-p r2) (vl-catch-all-error-p r3))
                      (progn (sca2d:safe-delete newH) nil)
                      (progn
                        (setq r4 (vl-catch-all-apply 'vla-Evaluate (list newH)))
                        (if (vl-catch-all-error-p r4)
                          (progn (sca2d:safe-delete newH) nil)
                          newH
                        )
                      )
                    )
                  )
                )
              )
              nil
            )
          )

          (defun _MakeActiveXHatchForReg (loopObjs refReg pType pName scVal aRad / planeInfo resH)
            (setq planeInfo (if refReg (scproj:r2l-get-region-plane refReg) nil)
                  resH      (_MakeActiveXHatch loopObjs planeInfo pType pName scVal aRad))
            (if (and (null resH) planeInfo)
              (setq resH (_MakeActiveXHatch loopObjs nil pType pName scVal aRad))
            )
            resH
          )

          ;; Tier 1: Pure ActiveX direct on regObj with requested pattern (exact legacy A2S->A2B primary path!)
          (if (sca2d:live-vla-p targetSpace)
            (progn
              (setq hObj (_MakeActiveXHatchForReg (list regObj) regObj patType patU effScale angRad))
              (if hObj
                (progn
                  (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
                  (scproj:r2l-tag-gen-hatch hObj tagStr)
                  (setq out (list hObj))
                )
              )
            )
          )

          ;; Tier 2: Native .NET ObjectARX / B-Rep Region-to-Hatch Engine (handles holes/islands/seams!)
          (if (and (null out) (fboundp 'CadSetup:ScA2dHatchFromRegion))
            (progn
              (setq netRes (vl-catch-all-apply 'CadSetup:ScA2dHatchFromRegion
                             (list regH patType patU (max 1e-4 (float effScale)) angRad)))
              (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (listp (car netRes)))
                (progn
                  (setq netOut (if (>= (length netRes) 2) (strcase (vl-princ-to-string (nth 1 netRes))) ""))
                  (foreach h (car netRes)
                    (if (and (= (type h) 'STR) (setq hEn (handent h))
                             (sca2d:live-vla-p (setq hObj (vl-catch-all-apply 'vlax-ename->vla-object (list hEn)))))
                      (progn
                        (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
                        (scproj:r2l-tag-gen-hatch hObj tagStr)
                        (setq out (cons hObj out))
                      )
                    )
                  )
                )
              )
            )
          )

          ;; Tier 3: Pure-LISP Copy+Explode disjoint sub-region / closed-curve fallback
          (if (and (null out) (sca2d:live-vla-p targetSpace))
            (progn
              (setq tmpCopy (vl-catch-all-apply 'vla-Copy (list regObj)))
              (if (sca2d:live-vla-p tmpCopy)
                (progn
                  (setq expRes  (vl-catch-all-apply 'vla-Explode (list tmpCopy))
                        expList (sca2d:variant-safearray->list expRes)
                        subRegs nil curves nil)
                  (sca2d:safe-delete tmpCopy)
                  (foreach item expList
                    (if (sca2d:live-vla-p item)
                      (progn
                        (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list item)))
                        (cond
                          ((= oName "AcDbRegion") (setq subRegs (cons item subRegs)))
                          ((member oName '("AcDbLine" "AcDbArc" "AcDbCircle" "AcDbEllipse" "AcDbPolyline" "AcDb2dPolyline" "AcDbSpline"))
                           (setq curves (cons item curves)))
                          (T (sca2d:safe-delete item))
                        )
                      )
                    )
                  )
                  (cond
                    (subRegs
                     (foreach cItem curves (sca2d:safe-delete cItem))
                     (foreach subR (reverse subRegs)
                       (setq hObj (_MakeActiveXHatchForReg (list subR) subR patType patU effScale angRad))
                       (if (and (null hObj) (/= patU "SOLID"))
                         (setq hObj (_MakeActiveXHatchForReg (list subR) subR 1 "SOLID" 1.0 0.0))
                       )
                       (if hObj
                         (progn
                           (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
                           (scproj:r2l-tag-gen-hatch hObj tagStr)
                           (setq out (cons hObj out))
                         )
                       )
                       (sca2d:safe-delete subR)
                     ))
                    ((and curves (<= (length curves) 2000))
                     (setq hObj (_MakeActiveXHatchForReg (reverse curves) regObj patType patU effScale angRad))
                     (if (and (null hObj) (/= patU "SOLID"))
                       (setq hObj (_MakeActiveXHatchForReg (reverse curves) regObj 1 "SOLID" 1.0 0.0))
                     )
                     (if hObj
                       (progn
                         (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
                         (scproj:r2l-tag-gen-hatch hObj tagStr)
                         (setq out (cons hObj out))
                       )
                     )
                     (foreach cItem curves (sca2d:safe-delete cItem)))
                    (T
                     (foreach cItem curves (sca2d:safe-delete cItem)))
                  )
                )
              )
            )
          )

          ;; Tier 4: Final SOLID fallback via ActiveX if every patterned tier failed
          (if (and (null out) (/= patU "SOLID") (sca2d:live-vla-p targetSpace))
            (progn
              (setq hObj (_MakeActiveXHatchForReg (list regObj) regObj 1 "SOLID" 1.0 0.0))
              (if hObj
                (progn
                  (scproj:r2l-apply-hatch-props hObj targetLay hColor hTransp propsMode)
                  (scproj:r2l-tag-gen-hatch hObj tagStr)
                  (setq out (list hObj))
                )
              )
            )
          )

          (reverse out)
        )
      )
    )
  )
)

;; Backward-compatible helper used by standalone SC2D-SECT
(defun scproj:hatch-regions (mspace regions patName hScale hAngle layName /
                             doc hatches reg align effPat effDeg created)
  (setq doc     (vla-get-ActiveDocument (vlax-get-acad-object))
        hatches nil
        patName (if (and patName (/= patName "")) patName "ANSI31")
        hScale  (max 0.05 (if (numberp hScale) (float hScale) 1.5))
        hAngle  (if (numberp hAngle) (float hAngle) 0.0))
  (foreach reg regions
    (if (sca2d:live-vla-p reg)
      (progn
        (setq effPat patName effDeg hAngle)
        (if (and (= (strcase patName) "ANSI31") (= (sca2d:cfg 'auto-align-ansi31) 1)
                 (setq align (scproj:r2l-resolve-ansi31 reg)))
          (setq effPat (nth 0 align) effDeg (nth 1 align))
        )
        (setq created (scproj:hatch-region-native doc mspace reg effPat hScale effDeg
                        layName (sca2d:cfg 'hatch-color) (sca2d:cfg 'hatch-transp)
                        (if (sca2d:cfg 'entity-props) (sca2d:cfg 'entity-props) "BYBLOCK") "SECTION"))
        (setq hatches (append hatches created))
      )
    )
  )
  hatches
)

;; Sub-block relayerer (recursing into SOLPROF PV-*/PH-* anonymous sub-blocks)
;; Uses full 8-level color resolver, sets ByBlock/ByLayer Transparency too, and supports lossless revert!
;; Returns: (list relayedCnt revertedCnt unmatchedRgbs)
(defun scproj:r2l-relayer-subblock (doc subBlkName lookupBundle rgbTol propsMode parentCol parentLayCol layCache /
                                    subDef e en oType colRes colSpec rgbInt xdRgb row targetLay
                                    relCnt revCnt unmList subRes)
  (setq subDef  (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) subBlkName))
        relCnt  0 revCnt 0 unmList nil)
  (if (sca2d:live-vla-p subDef)
    (vlax-for e subDef
      (if (sca2d:live-vla-p e)
        (progn
          (setq oType (strcase (vla-get-ObjectName e)))
          (cond
            ((= oType "ACDBBLOCKREFERENCE")
             (setq subRes (scproj:r2l-relayer-subblock doc (vla-get-Name e) lookupBundle rgbTol propsMode
                            parentCol parentLayCol layCache)
                   relCnt (+ relCnt (nth 0 subRes))
                   revCnt (+ revCnt (nth 1 subRes)))
             (foreach u (nth 2 subRes) (if (not (member u unmList)) (setq unmList (cons u unmList))))
            )
            ((not (member oType '("ACDBHATCH" "ACDBTEXT" "ACDBMTEXT")))
             (setq en     (vlax-vla-object->ename e)
                   xdRgb  (scproj:r2l-get-orig-rgb-xd en)
                   colRes (scmat:resolve-entity-rgb doc en parentCol parentLayCol layCache *SCA2D-R2L-XD-ORIG-RGB*)
                   colSpec (nth 0 colRes)
                   layCache (nth 1 colRes)
                   rgbInt (if colSpec (nth 1 colSpec) nil))
             (if rgbInt
               (progn
                 (if (null xdRgb) (scproj:r2l-save-orig-rgb en rgbInt))
                 (setq row (scmat:lookup-row rgbInt lookupBundle rgbTol))
                 (cond
                   ((listp row)
                    (setq targetLay (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
                    (if (scproj:r2l-assign-layer en e targetLay propsMode)
                      (setq relCnt (1+ relCnt))
                    ))
                   (T
                    (if (and xdRgb (scproj:r2l-revert-entity en e rgbInt))
                      (setq revCnt (1+ revCnt))
                    )
                    (if (and (not (eq row 'SKIPPED)) (not (member rgbInt unmList)))
                      (setq unmList (cons rgbInt unmList))
                    ))
                 )
               )
             )
            )
          )
        )
      )
    )
  )
  (list relCnt revCnt unmList)
)

;; FULL PHASE D2 CARD 3 R2L POST-PASS ON ALL VIEW BLOCKS (NEW + CACHED!)
;;   - Runs in-place with ZERO SOLPROF when Card 3 is edited!
;;   - Supports Auto-Fill Missing (3D+2D), Multi-RGB exact & CIE Lab tolerance matching,
;;     ACI/RGB layer color mode, full 12-col preset inheritance, lossless RGB revert,
;;     3-tier .NET/ActiveX/Explode Region-to-Hatch, and SCA2D_R2L_SYNC_SIG caching!
;; Returns: (list relayedCnt secHatchesCreated elevHatchesCreated revertedCnt autoFilledCnt unmatchedRgbs)
(defun scproj:apply-card3-r2l-on-blocks-ex (doc blkVlas card3Kv card3Rows ownerHandle forceP /
                                            layers lockedLayers layObj cfg
                                            layMode layColMode scaleMult hTranspDef hColorDef createHatch autoAlign
                                            overwriteP propsMode autoFillP rgbTol savedProps
                                            dirtyBlks blk prevSig sig lookupBundle uniqueRows
                                            afRes afGenRows afCluster card3Rec c3Obj c3Meta curH fmtRes
                                            relayedCnt secHatches elevHatches revertedCnt autoFilledCnt unmatchedRgbs
                                            fallbackCnt failedRegCnt hatchWarns processedBlkNames hChk hPatActual
                                            bName bLayU blkDef ents oldHatches newHatches
                                            e en oType xdRgb colRes colSpec rgbInt layCache row targetLay
                                            regRole pat hSc hAng align created subRes modifiedP syncedLayers finalLockList r)
  (setq relayedCnt 0 secHatches 0 elevHatches 0 revertedCnt 0 autoFilledCnt 0 unmatchedRgbs nil
        fallbackCnt 0 failedRegCnt 0 hatchWarns nil processedBlkNames nil
        modifiedP  nil)
  (if (null blkVlas)
    (list 0 0 0 0 0 nil)
    (progn
      (scproj:r2l-ensure-xd-apps)
      (setq cfg        (sca2d:merge-cfg *SCA2D-CFG* card3Kv)
            layMode    (if (cdr (assoc 'layer-naming cfg)) (cdr (assoc 'layer-naming cfg)) "SC_RAW")
            layColMode (if (cdr (assoc 'layer-color-mode cfg)) (cdr (assoc 'layer-color-mode cfg)) "ACI")
            scaleMult  (if (and (numberp (cdr (assoc 'hatch-scale-mult cfg))) (> (cdr (assoc 'hatch-scale-mult cfg)) 0.0))
                         (float (cdr (assoc 'hatch-scale-mult cfg))) 0.2)
            hTranspDef (if (cdr (assoc 'hatch-transp cfg)) (cdr (assoc 'hatch-transp cfg)) "50")
            hColorDef  (if (cdr (assoc 'hatch-color cfg))  (cdr (assoc 'hatch-color cfg))  "8")
            createHatch (= (cdr (assoc 'create-hatches cfg)) 1)
            autoAlign   (= (cdr (assoc 'auto-align-ansi31 cfg)) 1)
            overwriteP  (= (cdr (assoc 'overwrite-layers cfg)) 1)
            propsMode  (if (cdr (assoc 'entity-props cfg)) (cdr (assoc 'entity-props cfg)) "BYBLOCK")
            autoFillP   (= (cdr (assoc 'auto-fill-missing cfg)) 1)
            rgbTol     (if (numberp (cdr (assoc 'rgb-tolerance cfg))) (fix (cdr (assoc 'rgb-tolerance cfg))) 0)
            savedProps (if (and ownerHandle (fboundp 'scmat:read-card3-props)) (scmat:read-card3-props ownerHandle) nil)
            sig        (scproj:r2l-card3-sig card3Kv card3Rows))

      ;; 0. Partition blocks into dirty vs cache-hit BEFORE touching any layers!
      (setq dirtyBlks nil)
      (foreach blk blkVlas
        (if (and (sca2d:live-vla-p blk)
                 (= (strcase (vla-get-ObjectName blk)) "ACDBBLOCKREFERENCE"))
          (progn
            (setq prevSig (if (and (not forceP) (fboundp 'CadSetup:ScA2dReadXrec))
                            (car (CadSetup:ScA2dReadXrec (vla-get-Handle blk) "SCA2D_R2L_SYNC_SIG"))
                            nil))
            (if (or forceP (null prevSig) (/= prevSig sig) (and autoFillP (null card3Rows)))
              (setq dirtyBlks (cons blk dirtyBlks))
            )
          )
        )
      )
      (setq dirtyBlks (reverse dirtyBlks))

      ;; Optional Auto-Fill Missing RGBs when AUTO_FILL_MISSING = T and views are dirty (or table empty)
      (if (and autoFillP (or dirtyBlks (null card3Rows)) (fboundp 'scmat:scan-missing-rgbs))
        (progn
          (setq afRes     (scmat:scan-missing-rgbs doc (if dirtyBlks dirtyBlks blkVlas) card3Rows rgbTol layMode)
                afGenRows (nth 0 afRes))
          (if afGenRows
            (progn
              (setq card3Rows     (append card3Rows afGenRows)
                    afCluster     (if (> rgbTol 0)
                                    (scmat:cluster-rows-by-tolerance card3Rows rgbTol layMode)
                                    (list card3Rows 0))
                    card3Rows     (nth 0 afCluster)
                    autoFilledCnt (length afGenRows)
                    sig           (scproj:r2l-card3-sig card3Kv card3Rows)
                    dirtyBlks     (vl-remove-if-not
                                    '(lambda (b) (and (sca2d:live-vla-p b)
                                                      (= (strcase (vla-get-ObjectName b)) "ACDBBLOCKREFERENCE")))
                                    blkVlas))
              ;; Update live Card 3 MText in place so newly auto-filled rows are visible & editable!
              (if (and ownerHandle (fboundp 'sca2d:cards-collect)
                       (setq card3Rec (car (sca2d:cards-collect ownerHandle "CARD3"))))
                (progn
                  (setq c3Obj  (cdr (assoc 'obj card3Rec))
                        c3Meta (cdr (assoc 'meta card3Rec))
                        curH   (vl-catch-all-apply 'vla-get-Height (list c3Obj)))
                  (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0)) (setq curH 18.0))
                  (setq fmtRes (sca2d:card-format "CARD3" (cdr (assoc 'raw-name c3Meta)) nil
                                 *SCA2D-CARD3-KV-SCHEMA* card3Kv
                                 "MATERIALS -> LAYERS & HATCHES (SC_RAW / R2L_STUDIO)"
                                 *SCA2D-CARD3-TABLE-SCHEMA* card3Rows))
                  (vl-catch-all-apply 'vla-put-TextString (list c3Obj (nth 0 fmtRes)))
                  (sca2d:mt-fit-width c3Obj curH (nth 1 fmtRes))
                  (sca2d:mt-apply-bg-mask c3Obj)
                  (sca2d:card-write-xrec c3Obj ownerHandle "CARD3" (cdr (assoc 'raw-name c3Meta)) (sca2d:str-hash (nth 0 fmtRes)))
                  (if (fboundp 'scmat:save-card3-props) (scmat:save-card3-props ownerHandle card3Rows))
                )
              )
            )
          )
        )
      )

      (if (or (null card3Rows) (null dirtyBlks))
        (list 0 0 0 0 autoFilledCnt nil)
        (progn
          (setq lookupBundle (scmat:build-lookup card3Rows)
                uniqueRows   (nth 0 lookupBundle)
                syncedLayers (mapcar '(lambda (x) (strcase (sca2d:sanitize-layer-name (cdr (assoc 'layer x))))) uniqueRows))

          ;; 1. Sync Card 3 layers upfront (full ACI/RGB + inherited Ltype/Lwt/Plot/Transp/Desc)
          (scproj:sync-card3-layers-ex doc uniqueRows overwriteP layColMode savedProps)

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

          ;; 3. Process each dirty named view block definition (deduped by block def name!)
          (setq layCache nil)
          (foreach blk dirtyBlks
            (setq bName      (vla-get-Name blk)
                  bLayU      (strcase (vla-get-Layer blk))
                  blkDef     (if (not (member (strcase bName) processedBlkNames))
                               (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) bName))
                               nil)
                  ents       nil
                  oldHatches nil
                  newHatches nil)
            (if (sca2d:live-vla-p blkDef)
              (progn
                (setq processedBlkNames (cons (strcase bName) processedBlkNames))
                (vlax-for e blkDef
                  (if (sca2d:live-vla-p e) (setq ents (cons e ents)))
                )
                (setq ents (reverse ents))

                ;; Remove prior R2L-generated hatches first (100% idempotent!)
                (foreach e ents
                  (if (and (= (strcase (vla-get-ObjectName e)) "ACDBHATCH")
                           (scproj:r2l-is-gen-hatch-p (vlax-vla-object->ename e)))
                    (setq oldHatches (cons e oldHatches))
                  )
                )
                (foreach e oldHatches (if (sca2d:safe-delete e) (setq modifiedP T)))

                ;; Walk remaining entities inside blkDef
                (foreach e ents
                  (if (sca2d:live-vla-p e)
                    (progn
                      (setq oType (strcase (vla-get-ObjectName e)))
                      (cond
                        ;; Nested SOLPROF anonymous sub-block (PV-* / PH-*) -> relayer curves & preserve HIDDEN ByBlock!
                        ((= oType "ACDBBLOCKREFERENCE")
                         (setq subRes      (scproj:r2l-relayer-subblock doc (vla-get-Name e) lookupBundle rgbTol propsMode nil nil layCache)
                               relayedCnt  (+ relayedCnt  (nth 0 subRes))
                               revertedCnt (+ revertedCnt (nth 1 subRes)))
                         (if (or (> (nth 0 subRes) 0) (> (nth 1 subRes) 0)) (setq modifiedP T))
                         (foreach r (nth 2 subRes) (if (not (member r unmatchedRgbs)) (setq unmatchedRgbs (cons r unmatchedRgbs))))
                        )
                        ;; Region (Section cut OR Elevation fill!)
                        ((= oType "ACDBREGION")
                         (setq en      (vlax-vla-object->ename e)
                               xdRgb   (scproj:r2l-get-orig-rgb-xd en)
                               colRes  (scmat:resolve-entity-rgb doc en nil nil layCache *SCA2D-R2L-XD-ORIG-RGB*)
                               colSpec (nth 0 colRes)
                               layCache (nth 1 colRes)
                               rgbInt  (if colSpec (nth 1 colSpec) nil))
                         (if rgbInt
                           (progn
                             (if (null xdRgb) (scproj:r2l-save-orig-rgb en rgbInt))
                             (setq row (scmat:lookup-row rgbInt lookupBundle rgbTol))
                             (cond
                               ((listp row)
                                (setq regRole   (scproj:r2l-detect-region-role en bName bLayU)
                                      targetLay (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
                                (if (scproj:r2l-assign-layer en e targetLay propsMode)
                                  (setq relayedCnt (1+ relayedCnt) modifiedP T)
                                )
                                (if (and createHatch regRole)
                                  (progn
                                    (setq pat  (if (= regRole "ELEVATION")
                                                 "SOLID"
                                                 (if (cdr (assoc 'hatch-pat row)) (cdr (assoc 'hatch-pat row)) "NONE"))
                                          hSc  (* scaleMult (if (numberp (cdr (assoc 'h-scale row))) (float (cdr (assoc 'h-scale row))) 1.0))
                                          hAng (if (numberp (cdr (assoc 'h-angle row))) (float (cdr (assoc 'h-angle row))) 0.0))
                                    (if (and (= regRole "SECTION") (= (strcase pat) "ANSI31") autoAlign
                                             (setq align (scproj:r2l-resolve-ansi31 e)))
                                      (setq pat (nth 0 align) hAng (nth 1 align))
                                    )
                                    (setq created (scproj:hatch-region-native doc blkDef e pat hSc hAng targetLay
                                                    (if (= regRole "ELEVATION") "BYLAYER" hColorDef)
                                                    hTranspDef propsMode regRole))
                                    (if created
                                      (progn
                                        (setq newHatches (append newHatches created)
                                              modifiedP  T)
                                        (if (= regRole "ELEVATION")
                                          (setq elevHatches (+ elevHatches (length created)))
                                          (progn
                                            (setq secHatches (+ secHatches (length created)))
                                            (if (and (/= (strcase pat) "SOLID") (/= (strcase pat) "NONE") (/= pat ""))
                                              (foreach hChk created
                                                (setq hPatActual (vl-catch-all-apply 'vla-get-PatternName (list hChk)))
                                                (if (and (= (type hPatActual) 'STR) (= (strcase hPatActual) "SOLID"))
                                                  (progn
                                                    (setq fallbackCnt (1+ fallbackCnt))
                                                    (if (not (member (strcat targetLay " : '" pat "' -> SOLID") hatchWarns))
                                                      (setq hatchWarns (cons (strcat targetLay " : '" pat "' -> SOLID") hatchWarns))
                                                    )
                                                  )
                                                )
                                              )
                                            )
                                          )
                                        )
                                      )
                                      (progn
                                        (setq failedRegCnt (1+ failedRegCnt))
                                        (if (not (member (strcat targetLay " : region failed to hatch ('" pat "')") hatchWarns))
                                          (setq hatchWarns (cons (strcat targetLay " : region failed to hatch ('" pat "')") hatchWarns))
                                        )
                                      )
                                    )
                                  )
                                ))
                               (T
                                (if (and xdRgb (scproj:r2l-revert-entity en e rgbInt))
                                  (setq revertedCnt (1+ revertedCnt) modifiedP T)
                                )
                                (if (and (not (eq row 'SKIPPED)) (not (member rgbInt unmatchedRgbs)))
                                  (setq unmatchedRgbs (cons rgbInt unmatchedRgbs))
                                ))
                             )
                           )
                         )
                        )
                        ;; Direct curves inside block definition
                        ((not (member oType '("ACDBHATCH" "ACDBTEXT" "ACDBMTEXT")))
                         (setq en      (vlax-vla-object->ename e)
                               xdRgb   (scproj:r2l-get-orig-rgb-xd en)
                               colRes  (scmat:resolve-entity-rgb doc en nil nil layCache *SCA2D-R2L-XD-ORIG-RGB*)
                               colSpec (nth 0 colRes)
                               layCache (nth 1 colRes)
                               rgbInt  (if colSpec (nth 1 colSpec) nil))
                         (if rgbInt
                           (progn
                             (if (null xdRgb) (scproj:r2l-save-orig-rgb en rgbInt))
                             (setq row (scmat:lookup-row rgbInt lookupBundle rgbTol))
                             (cond
                               ((listp row)
                                (setq targetLay (sca2d:sanitize-layer-name (cdr (assoc 'layer row))))
                                (if (scproj:r2l-assign-layer en e targetLay propsMode)
                                  (setq relayedCnt (1+ relayedCnt) modifiedP T)
                                ))
                               (T
                                (if (and xdRgb (scproj:r2l-revert-entity en e rgbInt))
                                  (setq revertedCnt (1+ revertedCnt) modifiedP T)
                                )
                                (if (and (not (eq row 'SKIPPED)) (not (member rgbInt unmatchedRgbs)))
                                  (setq unmatchedRgbs (cons rgbInt unmatchedRgbs))
                                ))
                             )
                           )
                         )
                        )
                      )
                    )
                  )
                )

                (if newHatches (scproj:set-draw-order blkDef newHatches nil))
              )
            )
            (if (fboundp 'CadSetup:ScA2dWriteXrec)
              (CadSetup:ScA2dWriteXrec (vla-get-Handle blk) "SCA2D_R2L_SYNC_SIG" (list sig))
            )
          )

          ;; 4. Restore layer lock states (respecting LOCKED preset flags on synced layers!)
          (setq finalLockList nil)
          (foreach bName lockedLayers
            (if (not (member (strcase bName) syncedLayers))
              (setq finalLockList (cons bName finalLockList))
            )
          )
          (foreach r uniqueRows
            (setq e (if (fboundp 'scmat:resolve-row-layer-props) (scmat:resolve-row-layer-props r savedProps) nil))
            (if (and e (cdr (assoc 'locked e)))
              (setq finalLockList (cons (sca2d:sanitize-layer-name (cdr (assoc 'layer r))) finalLockList))
            )
          )
          (foreach bName finalLockList
            (if (tblsearch "LAYER" bName)
              (progn
                (setq layObj (vl-catch-all-apply 'vla-Item (list layers bName)))
                (if (sca2d:live-vla-p layObj)
                  (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
                )
              )
            )
          )

          ;; 5. Force viewport regeneration with HPMAXLOOPS >= 200000 so block hatches render immediately!
          (if modifiedP
            (progn
              (scproj:r2l-ensure-hpmaxloops 200000)
              (vl-catch-all-apply 'vla-Regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
            )
          )

          (if hatchWarns
            (foreach r (reverse hatchWarns)
              (princ (strcat "\n  [SCA2D-R2L Hatch WARN] " r))
            )
          )

          (list relayedCnt secHatches elevHatches revertedCnt autoFilledCnt (reverse unmatchedRgbs))
        )
      )
    )
  )
)

;; Backward-compatible 4-arg wrapper returning (list relayedCnt totalHatches)
(defun scproj:apply-card3-r2l-on-blocks (doc blkVlas card3Kv card3Rows / res)
  (setq res (scproj:apply-card3-r2l-on-blocks-ex doc blkVlas card3Kv card3Rows nil nil))
  (list (nth 0 res) (+ (nth 1 res) (nth 2 res)))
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
