;;; ============================================================================
;;; 07_A2D_Leader_Engine.lsp - Smart Multi-Mode MLEADER & BOM Balloon Engine
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3 - Auto-Leader Toolset Seam (C:A2D-LEAD)
;;; ============================================================================

(vl-load-com)

;; Extract clean human-readable material name from Cad-Setup-v4 Db_Layers.lsp or layer name
(defun lead:clean-material-name (layName / layData desc pos1 pos2 sub)
  (setq layData (if (fboundp 'CadSetup:GetLayerData) (CadSetup:GetLayerData layName) nil))
  (if (and layData (stringp (nth 10 layData)))
    (progn
      (setq desc (nth 10 layData)
            pos1 (vl-string-search "): " desc))
      (if pos1
        (progn
          (setq sub  (substr desc (+ pos1 4))
                pos2 (vl-string-search " - " sub))
          (if pos2 (substr sub 1 pos2) sub)
        )
        layName
      )
    )
    (progn
      (setq sub (strcase layName))
      (foreach pfx '("R-MAT-" "R-ARCH-" "R-HARD-" "R-ELEC-" "R-LINE-" "A2D-")
        (if (= (substr sub 1 (strlen pfx)) pfx)
          (setq sub (substr sub (1+ (strlen pfx))))
        )
      )
      (vl-string-translate "-" " " sub)
    )
  )
)

;; Build deterministic BOM dictionary & rows across all 3D solid features
;; Returns: (list bomKeyToItemMap bomRowsList)
(defun lead:build-bom-table (features / sigMap f layNm partNm dx dy dz dims key cell idx rows)
  (setq sigMap nil idx 1)
  (foreach f features
    (if (cdr (assoc 'is-solid f))
      (progn
        (setq layNm  (cdr (assoc 'layer f))
              partNm (cdr (assoc 'part-name f))
              dims   (util:sort-by (list (cdr (assoc 'dx f)) (cdr (assoc 'dy f)) (cdr (assoc 'dz f)))
                                   (function (lambda (v) v)) T)
              key    (strcat (strcase partNm) "|" (strcase layNm) "|"
                             (rtos (nth 0 dims) 2 1) "x"
                             (rtos (nth 1 dims) 2 1) "x"
                             (rtos (nth 2 dims) 2 1))
              cell   (assoc key sigMap))
        (if cell
          (setq sigMap (subst (list key (nth 1 cell) (1+ (nth 2 cell))
                                    (nth 3 cell) (nth 4 cell) (nth 5 cell))
                              cell sigMap))
          (progn
            (setq sigMap (cons (list key idx 1 partNm layNm dims) sigMap)
                  idx (1+ idx))
          )
        )
      )
    )
  )
  (setq rows (reverse sigMap))
  (list sigMap rows)
)

(defun lead:feature-bom-key (f / layNm partNm dims)
  (setq layNm  (cdr (assoc 'layer f))
        partNm (cdr (assoc 'part-name f))
        dims   (util:sort-by (list (cdr (assoc 'dx f)) (cdr (assoc 'dy f)) (cdr (assoc 'dz f)))
                             (function (lambda (v) v)) T))
  (strcat (strcase partNm) "|" (strcase layNm) "|"
          (rtos (nth 0 dims) 2 1) "x"
          (rtos (nth 1 dims) 2 1) "x"
          (rtos (nth 2 dims) 2 1))
)

;; Format leader text string according to selected leader-mode
(defun lead:format-solid-label (f mode bomMap / layNm partNm thk dims matName bRec)
  (setq layNm  (cdr (assoc 'layer f))
        partNm (cdr (assoc 'part-name f))
        thk    (cdr (assoc 'thk f))
        dims   (util:sort-by (list (cdr (assoc 'dx f)) (cdr (assoc 'dy f)) (cdr (assoc 'dz f)))
                             (function (lambda (v) v)) T))
  (cond
    ((= (strcase mode) "PART_NAME")
      (strcat partNm " (" (rtos (nth 0 dims) 2 0) "x"
              (rtos (nth 1 dims) 2 0) "x"
              (rtos (nth 2 dims) 2 0) ")")
    )
    ((= (strcase mode) "BOM_BALLOON")
      (setq bRec (assoc (lead:feature-bom-key f) bomMap))
      (if bRec
        (strcat "[" (itoa (nth 1 bRec)) "] " (lead:clean-material-name layNm)
                " (" (rtos thk 2 0) "mm)")
        (strcat "[?] " (lead:clean-material-name layNm))
      )
    )
    (T ;; "MATERIAL_THK"
      (setq matName (lead:clean-material-name layNm))
      (strcat matName " (" (rtos thk 2 0) "mm)")
    )
  )
)

;; Place a single native MLEADER (with clean polyline+mtext fallback) in Model Space
(defun lead:place-mleader (mspace targetPt landingPt textStr txtH scaleFactor blkHandle viewId /
                           pts sa mlObj dirX dogPt pl mt ledrLay)
  (setq ledrLay (a2d:layer-name "LEDR")
        dirX    (if (< (car landingPt) (car targetPt)) -1.0 1.0)
        dogPt   (list (+ (car landingPt) (* dirX (* 2.5 txtH))) (cadr landingPt) 0.0))

  ;; Try native AutoCAD MLEADER via Safe COM Variant
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 8)))
  (vlax-safearray-fill sa
    (list (float (car targetPt))  (float (cadr targetPt))  0.0
          (float (car landingPt)) (float (cadr landingPt)) 0.0
          (float (car dogPt))     (float (cadr dogPt))     0.0))
  (setq mlObj (vl-catch-all-apply 'vla-AddMLeader (list mspace sa 0)))
  (if (and mlObj (not (vl-catch-all-error-p mlObj)) (util:live-vla-p mlObj))
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list mlObj ledrLay))
      (vl-catch-all-apply 'vla-put-ScaleFactor (list mlObj (float scaleFactor)))
      (vl-catch-all-apply 'vla-put-TextString (list mlObj textStr))
      (vl-catch-all-apply 'vla-put-TextHeight (list mlObj (float txtH)))
      (a2d:tag-anno-view mlObj blkHandle viewId)
      mlObj
    )
    (progn
      ;; Fallback: Polyline leader + MText
      (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 5)))
      (vlax-safearray-fill sa
        (list (float (car targetPt))  (float (cadr targetPt))
              (float (car landingPt)) (float (cadr landingPt))
              (float (car dogPt))     (float (cadr dogPt))))
      (setq pl (vla-AddLightweightPolyline mspace sa))
      (vla-put-Layer pl ledrLay)
      (a2d:tag-anno-view pl blkHandle viewId)
      (setq mt (vla-AddMText mspace (vlax-3d-point dogPt) 0.0 textStr))
      (vla-put-Layer mt (a2d:layer-name "ANNO"))
      (vl-catch-all-apply 'vla-put-Height (list mt (float txtH)))
      (vl-catch-all-apply 'vla-put-AttachmentPoint
        (list mt (if (< dirX 0.0) acAttachmentPointMiddleRight acAttachmentPointMiddleLeft)))
      (a2d:tag-anno-view mt blkHandle viewId)
      mt
    )
  )
)

;; Annotate one 1:1 Model Space view with deduplicated, non-crossing Left/Right leader rails
(defun lead:annotate-view-ms (mspace features origin3d msViewCenter viewW viewH
                              basisX basisY viewScale leftDimPad rightDimPad
                              mode dedupP maxCount blkHandle viewId bomMap /
                              invScale txtH cands f rel u v lbl areaScore
                              seenLbls kept leftList rightList sideList railX
                              sortedSide n stepY startY i item ly tp lp)
  (setq invScale (/ 1.0 (max 1e-6 viewScale))
        txtH     (* (a2d:cfg 'dim-txt-h) invScale)
        cands    nil)

  (foreach f features
    (if (cdr (assoc 'is-solid f))
      (progn
        (setq rel       (v- (cdr (assoc 'center f)) origin3d)
              u         (vdot rel basisX)
              v         (vdot rel basisY)
              areaScore (cdr (assoc 'vol f))
              lbl       (lead:format-solid-label f mode bomMap))
        (setq cands (cons (list areaScore u v lbl) cands))
      )
    )
  )
  ;; Sort by volume descending, then deduplicate labels if requested
  (setq cands    (util:sort-by cands 'car T)
        seenLbls nil
        kept     nil)
  (foreach item cands
    (if (< (length kept) maxCount)
      (if (or (not dedupP) (not (member (strcase (nth 3 item)) seenLbls)))
        (progn
          (setq kept     (cons item kept)
                seenLbls (cons (strcase (nth 3 item)) seenLbls))
        )
      )
    )
  )
  (setq kept (reverse kept))

  ;; Split into Left (u <= 0) & Right (u > 0) sides, then sort strictly by ascending Y to prevent crossing!
  (setq leftList nil rightList nil)
  (foreach item kept
    (if (<= (nth 1 item) 0.0)
      (setq leftList  (cons item leftList))
      (setq rightList (cons item rightList))
    )
  )

  (foreach sidePair (list (list leftList
                                (- (car msViewCenter) (* 0.5 viewW) (* leftDimPad invScale) (* 9.0 invScale)))
                          (list rightList
                                (+ (car msViewCenter) (* 0.5 viewW) (* rightDimPad invScale) (* 9.0 invScale))))
    (setq sideList (car sidePair)
          railX    (cadr sidePair))
    (if sideList
      (progn
        (setq sortedSide (util:sort-by sideList (function (lambda (x) (nth 2 x))) nil)
              n          (length sortedSide)
              stepY      (max (* 3.2 txtH) (/ (max viewH (* 4.0 txtH)) (float (max 1 n))))
              startY     (- (cadr msViewCenter) (* 0.5 (* (1- n) stepY)))
              i          0)
        (foreach item sortedSide
          (setq tp (list (+ (car msViewCenter) (nth 1 item))
                         (+ (cadr msViewCenter) (nth 2 item)))
                ly (+ startY (* i stepY))
                lp (list railX ly))
          (lead:place-mleader mspace tp lp (nth 3 item) txtH invScale blkHandle viewId)
          (setq i (1+ i))
        )
      )
    )
  )
)

;; Draw a crisp Parts / Material BOM Schedule Table in 1:1 Model Space
(defun lead:draw-bom-table-ms (mspace bomRows anchorPt viewScale blkHandle /
                               invScale rowH txtH colWidths totalW totalH
                               x0 y0 curY r c xCol bdrLay annLay txtStr obj dims)
  (if bomRows
    (progn
      (setq invScale  (/ 1.0 (max 1e-6 viewScale))
            rowH      (* 7.0 invScale)
            txtH      (* 2.6 invScale)
            colWidths (list (* 14.0 invScale) (* 48.0 invScale) (* 44.0 invScale) (* 14.0 invScale) (* 48.0 invScale))
            totalW    (apply '+ colWidths)
            totalH    (* (+ 2 (length bomRows)) rowH)
            x0        (car anchorPt)
            y0        (cadr anchorPt)
            bdrLay    (a2d:layer-name "BORDER")
            annLay    (a2d:layer-name "ANNO"))

      ;; Outer border + header dividers
      (setq obj (draft:add-rect mspace x0 (- y0 totalH) (+ x0 totalW) y0 bdrLay))
      (a2d:tag-anno-view obj blkHandle "BOM_TABLE")
      (setq obj (draft:add-text mspace "PARTS & MATERIAL SCHEDULE"
                  (list (+ x0 (* 2.0 invScale)) (- y0 (* 0.72 rowH))) txtH annLay))
      (a2d:tag-anno-view obj blkHandle "BOM_TABLE")

      ;; Column headers
      (setq curY (- y0 rowH) xCol x0 c 0)
      (setq obj (draft:add-line mspace (list x0 curY) (list (+ x0 totalW) curY) bdrLay))
      (a2d:tag-anno-view obj blkHandle "BOM_TABLE")
      (foreach hdr '("ITEM" "PART / BLOCK" "MATERIAL" "QTY" "SIZE (L x W x T)")
        (setq obj (draft:add-text mspace hdr (list (+ xCol (* 2.0 invScale)) (- curY (* 0.72 rowH))) txtH annLay))
        (a2d:tag-anno-view obj blkHandle "BOM_TABLE")
        (setq xCol (+ xCol (nth c colWidths)) c (1+ c))
      )

      ;; Data rows
      (setq curY (- curY rowH))
      (foreach r bomRows
        (setq obj (draft:add-line mspace (list x0 curY) (list (+ x0 totalW) curY) bdrLay))
        (a2d:tag-anno-view obj blkHandle "BOM_TABLE")
        (setq dims (nth 5 r)
              xCol x0 c 0)
        (foreach cell (list (itoa (nth 1 r))
                            (nth 3 r)
                            (lead:clean-material-name (nth 4 r))
                            (itoa (nth 2 r))
                            (strcat (rtos (nth 0 dims) 2 0) " x "
                                    (rtos (nth 1 dims) 2 0) " x "
                                    (rtos (nth 2 dims) 2 0)))
          (setq obj (draft:add-text mspace cell (list (+ xCol (* 2.0 invScale)) (- curY (* 0.72 rowH))) txtH annLay))
          (a2d:tag-anno-view obj blkHandle "BOM_TABLE")
          (setq xCol (+ xCol (nth c colWidths)) c (1+ c))
        )
        (setq curY (- curY rowH))
      )
    )
  )
)

;; Pipeline hook invoked by 09_A2D_Sheet_Viewport_Builder.lsp
(defun lead:run-on-job (doc mspace blkHandle features center3d msFrontPt msTopPt msRightPt
                        spanX spanY spanZ sheetScale projAngle /
                        mode scopes dedupP maxCnt bomData bomMap bomRows
                        enabledViews frames fr meta vId invScale tblPt)
  (setq mode         (a2d:cfg 'leader-mode)
        scopes       (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'leader-scopes)))
        dedupP       (= (a2d:cfg 'leader-dedup) 1)
        maxCnt       (a2d:cfg 'leader-max-per-view)
        enabledViews (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'views-enabled)))
        bomData      (lead:build-bom-table features)
        bomMap       (car bomData)
        bomRows      (cadr bomData)
        invScale     (/ 1.0 (max 1e-6 sheetScale)))

  (if (member "PRIMARY" scopes)
    (progn
      (if (member "FRONT" enabledViews)
        (lead:annotate-view-ms mspace features center3d msFrontPt spanX spanZ
          '(1.0 0.0 0.0) '(0.0 0.0 1.0) sheetScale
          (if (= projAngle 3) 33.0 6.0) 6.0
          mode dedupP maxCnt blkHandle "FRONT" bomMap)
      )
      (if (and (member "RIGHT" enabledViews) (= (length (member "FRONT" enabledViews)) 0))
        (lead:annotate-view-ms mspace features center3d msRightPt spanY spanZ
          '(0.0 1.0 0.0) '(0.0 0.0 1.0) sheetScale
          6.0 6.0 mode dedupP maxCnt blkHandle "RIGHT" bomMap)
      )
    )
  )

  (if (member "SECTION" scopes)
    (progn
      (setq frames (a2d:collect-view-frames blkHandle))
      (foreach fr frames
        (setq meta (nth 1 fr)
              vId  (strcase (cdr (assoc 'view-id meta))))
        (if (wcmatch vId "SEC_*")
          (lead:annotate-view-ms mspace features (cdr (assoc 'origin3d meta))
            (cdr (assoc 'ms-center meta)) (cdr (assoc 'view-w meta)) (cdr (assoc 'view-h meta))
            (cdr (assoc 'basis-x meta)) (cdr (assoc 'basis-y meta)) (cdr (assoc 'scale meta))
            30.0 8.0 mode dedupP maxCnt blkHandle vId bomMap)
        )
      )
    )
  )

  (if (and (= (a2d:cfg 'leader-bom-table) 1) bomRows)
    (progn
      (setq tblPt (list (+ (car msRightPt) (* 0.5 spanY) (* 35.0 invScale))
                        (+ (cadr msTopPt) (* 0.5 spanY))))
      (lead:draw-bom-table-ms mspace bomRows tblPt sheetScale blkHandle)
    )
  )
)

;; Standalone Toolset Command: C:A2D-LEAD
;; Generates or clears smart non-crossing MLeaders (+ BOM Table) on any 1:1 view(s).
(defun c:A2D-LEAD ( / *error* doc mspace oldCmd oldOs oldLay
                      fr frames meta ownerHandle viewId targetScale origin3d msCenter
                      bX bY viewW viewH kw mode bomData bomMap bomRows
                      ss3d entVlaList i decomp allTemp features placePt)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-LEAD Error]: " msg))
    )
    (princ)
  )

  (setq fr (a2d:pick-view-frame "\n[A2D-LEAD] Click inside a 1:1 Model Space view (or Enter for all views): "))
  (setq frames (if fr (list fr) (a2d:collect-view-frames nil)))
  (if (null frames)
    (princ "\n[A2D-LEAD] No 1:1 Auto2DProjector view frames found in Model Space.")
    (progn
      (initget "MaterialThk PartName BomBalloon Table Clear")
      (setq kw (getkword "\nLeader mode [MaterialThk/PartName/BomBalloon/Table/Clear] <MaterialThk>: "))
      (if (or (null kw) (= kw "")) (setq kw "MaterialThk"))

      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (setvar "CTAB"    "Model")
      (draft:ensure-layers doc)

      (setq ownerHandle (cdr (assoc 'owner (nth 1 (car frames)))))
      (if (= kw "Clear")
        (progn
          (foreach fItem frames
            (a2d:cleanup-view-annos (cdr (assoc 'owner (nth 1 fItem)))
                                    (cdr (assoc 'view-id (nth 1 fItem)))
                                    (a2d:layer-name "LEDR"))
          )
          (princ "\n[A2D-LEAD OK] Cleared automated leaders from selected view(s).")
        )
        (progn
          (if (wcmatch ownerHandle "GRP_*")
            (setq ss3d (ssget "_X" '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>"))))
            (if (handent ownerHandle) (setq ss3d (ssadd (handent ownerHandle))))
          )
          (setq features nil)
          (if (and ss3d (> (sslength ss3d) 0))
            (progn
              (setq entVlaList nil i 0)
              (while (< i (sslength ss3d))
                (setq entVlaList (cons (vlax-ename->vla-object (ssname ss3d i)) entVlaList))
                (setq i (1+ i))
              )
              (setq decomp   (geom:clone-and-explode-input doc (reverse entVlaList) (a2d:cfg 'max-explode-depth))
                    allTemp  (car decomp)
                    *A2D-TEMP-ENTS* allTemp
                    features (car (geom:extract-step-features allTemp)))
              (foreach obj allTemp (util:safe-delete obj))
              (setq *A2D-TEMP-ENTS* nil)
            )
          )
          (if features
            (progn
              (setq bomData (lead:build-bom-table features)
                    bomMap  (car bomData)
                    bomRows (cadr bomData))
              (if (= kw "Table")
                (progn
                  (setq placePt (getpoint "\nSpecify top-left corner for BOM Schedule Table: "))
                  (if placePt
                    (progn
                      (a2d:cleanup-view-annos ownerHandle "BOM_TABLE" nil)
                      (lead:draw-bom-table-ms mspace bomRows placePt
                        (cdr (assoc 'scale (nth 1 (car frames)))) ownerHandle)
                      (princ (strcat "\n[A2D-LEAD OK] Placed BOM Schedule Table (" (itoa (length bomRows)) " items)."))
                    )
                  )
                )
                (progn
                  (setq mode (cond ((= kw "PartName")   "PART_NAME")
                                   ((= kw "BomBalloon") "BOM_BALLOON")
                                   (T                   "MATERIAL_THK")))
                  (a2d:set-cfg 'leader-mode mode)
                  (foreach fItem frames
                    (setq meta        (nth 1 fItem)
                          ownerHandle (cdr (assoc 'owner meta))
                          viewId      (cdr (assoc 'view-id meta))
                          targetScale (cdr (assoc 'scale meta))
                          origin3d    (cdr (assoc 'origin3d meta))
                          msCenter    (cdr (assoc 'ms-center meta))
                          bX          (cdr (assoc 'basis-x meta))
                          bY          (cdr (assoc 'basis-y meta))
                          viewW       (cdr (assoc 'view-w meta))
                          viewH       (cdr (assoc 'view-h meta)))
                    (a2d:cleanup-view-annos ownerHandle viewId (a2d:layer-name "LEDR"))
                    (lead:annotate-view-ms mspace features origin3d msCenter viewW viewH bX bY
                      targetScale 30.0 8.0 mode (= (a2d:cfg 'leader-dedup) 1)
                      (a2d:cfg 'leader-max-per-view) ownerHandle viewId bomMap)
                  )
                  (princ (strcat "\n[A2D-LEAD OK] Placed " mode " leaders on " (itoa (length frames)) " view(s)."))
                )
              )
            )
            (princ "\n[A2D-LEAD WARN] Could not locate 3D source solids for selected view.")
          )
        )
      )

      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
    )
  )
  (princ)
)

(princ)
