;;; ============================================================================
;;; 05_A2D_Detail_Engine.lsp - Popup Detail Boxes, XCLIP & Standalone C:A2D-DET
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3 - Popup Detail Box Toolset Seam
;;; ============================================================================

(vl-load-com)

;; Circular 36-gon Polygonal XCLIP for Block References
(defun native:xclip-circle (entName center radius segs / i ang pts p)
  (setq pts nil i 0)
  (while (< i segs)
    (setq ang (* 2.0 pi (/ (float i) (float segs))))
    (setq pts (cons (list (+ (car center) (* radius (cos ang)))
                          (+ (cadr center) (* radius (sin ang)))
                          0.0)
                    pts))
    (setq i (1+ i))
  )
  (command "_.XCLIP" entName "" "_New" "_Polygonal")
  (foreach p pts (command p))
  (command "")
)

;; Rectangular 4-point Polygonal XCLIP for Popup Detail Boxes
(defun native:xclip-rect (entName center hw hh / cx cy pBL pBR pTR pTL)
  (setq cx  (float (car center))
        cy  (float (cadr center))
        pBL (list (- cx hw) (- cy hh) 0.0)
        pBR (list (+ cx hw) (- cy hh) 0.0)
        pTR (list (+ cx hw) (+ cy hh) 0.0)
        pTL (list (- cx hw) (+ cy hh) 0.0))
  (command "_.XCLIP" entName "" "_New" "_Polygonal" pBL pBR pTR pTL "")
)

;; Collect all Model Space 2D geometry entities inside a 1:1 view frame
;; (excludes frames, dims, leaders, titles, cutlines, detail callouts, stage gizmos)
(defun ms2d:collect-view-geometry (frameEntry / minX minY maxX maxY ss i ent vlaObj lay
                                                bb p1 p2 cx cy res skipLays)
  (setq minX (nth 2 frameEntry) minY (nth 3 frameEntry)
        maxX (nth 4 frameEntry) maxY (nth 5 frameEntry)
        skipLays (list (strcase (a2d:layer-name "VPFRAME"))
                       (strcase (a2d:layer-name "DIM"))
                       (strcase (a2d:layer-name "LEDR"))
                       (strcase (a2d:layer-name "DETAIL"))
                       (strcase (a2d:layer-name "CUTLINE"))
                       (strcase (a2d:layer-name "ANNO"))
                       (strcase (a2d:layer-name "STAGE")))
        res nil)
  (setq ss (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (util:live-vla-p vlaObj)
          (progn
            (setq lay (strcase (vla-get-Layer vlaObj)))
            (if (not (member lay skipLays))
              (progn
                (setq bb (geom:get-bbox vlaObj))
                (if bb
                  (progn
                    (setq p1 (car bb) p2 (cadr bb)
                          cx (* 0.5 (+ (car p1) (car p2)))
                          cy (* 0.5 (+ (cadr p1) (cadr p2))))
                    (if (and (>= cx minX) (<= cx maxX) (>= cy minY) (<= cy maxY))
                      (setq res (cons vlaObj res))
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
  (reverse res)
)

;; Clone parent named geometry blocks (A2D-ELEVATION, A2D-HIDDEN, A2D-VISIBLE, A2D-SECTION)
;; directly and XCLIP each clone as BOX or CIRCLE so Details share the exact same block definitions
;; and DrawOrder stacking as their parent projection/section. Falls back to wrap-and-clip for legacy non-blocks.
(defun ms2d:clone-and-clip-blocks (doc mspace srcEnts srcPt msTargetCtr shape hw hh blkHandle viewTag /
                                   liveEnts allBlks copied dup ename oldOs
                                   hidLayU elevLayU secLayU elevClones secClones insObj)
  (setq liveEnts (vl-remove-if-not 'util:live-vla-p srcEnts)
        hidLayU  (strcase (a2d:layer-name "HIDDEN"))
        elevLayU (strcase (a2d:layer-name "ELEVATION"))
        secLayU  (strcase (a2d:layer-name "SECTION")))
  (if (null liveEnts)
    nil
    (progn
      (setq allBlks T)
      (foreach dup liveEnts
        (if (/= (vla-get-ObjectName dup) "AcDbBlockReference")
          (setq allBlks nil)
        )
      )
      (if allBlks
        (progn
          (setq copied     (util:clone-ent-list liveEnts)
                oldOs      (getvar "OSMODE")
                elevClones nil
                secClones  nil)
          (setvar "CTAB" "Model")
          (setvar "OSMODE" 0)
          (setvar "XCLIPFRAME" 0)
          (command "_.UCS" "_World")
          (foreach dup copied
            (vl-catch-all-apply 'vla-Move
              (list dup
                    (vlax-3d-point (float (car srcPt)) (float (cadr srcPt)) 0.0)
                    (vlax-3d-point (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0)))
            (cond
              ((= (strcase (vla-get-Layer dup)) hidLayU)
                (vl-catch-all-apply 'vla-put-LinetypeScale (list dup 0.55))
              )
              ((= (strcase (vla-get-Layer dup)) elevLayU)
                (setq elevClones (cons dup elevClones))
              )
              ((= (strcase (vla-get-Layer dup)) secLayU)
                (setq secClones (cons dup secClones))
              )
            )
            (if (and viewTag (fboundp 'a2d:set-ent-view-tag))
              (a2d:set-ent-view-tag dup blkHandle viewTag)
              (if blkHandle (sheet:set-layout-owner dup blkHandle))
            )
            (setq ename (vlax-vla-object->ename dup))
            (if (= shape 'BOX)
              (native:xclip-rect ename msTargetCtr hw hh)
              (native:xclip-circle ename msTargetCtr (max hw hh) (a2d:cfg 'clip-segments))
            )
          )
          (if elevClones (draft:set-draw-order mspace elevClones nil))
          (if secClones  (draft:set-draw-order mspace secClones T))
          (vl-catch-all-apply 'setvar (list "OSMODE" oldOs))
          copied
        )
        (progn
          (setq insObj (ms2d:wrap-and-clip-entities doc mspace liveEnts srcPt msTargetCtr
                                                    shape hw hh blkHandle))
          (if insObj
            (progn
              (if (and viewTag (fboundp 'a2d:set-ent-view-tag))
                (a2d:set-ent-view-tag insObj blkHandle viewTag)
              )
              (list insObj)
            )
            nil
          )
        )
      )
    )
  )
)

;; Build a temporary block definition from arbitrary Model Space entities (lines, SOLPROF blocks,
;; ACIS Regions, Hatches) centered on 'srcPt', insert at 'msTargetCtr', and XCLIP as BOX or CIRCLE.
(defun ms2d:wrap-and-clip-entities (doc mspace srcEnts srcPt msTargetCtr shape hw hh blkHandle /
                                    blkName blocks blkDef sa n i obj insObj ename oldOs)
  (setq srcEnts (vl-remove-if-not 'util:live-vla-p srcEnts))
  (if (null srcEnts)
    nil
    (progn
      (setq blkName (strcat "A2D_DET_" (itoa (fix (* 1000000.0 (rem (getvar "TDUSRTIMER") 1.0)))))
            blocks  (vla-get-Blocks doc))
      (while (tblsearch "BLOCK" blkName)
        (setq blkName (strcat blkName "X"))
      )
      (setq blkDef (vla-Add blocks (vlax-3d-point (float (car srcPt)) (float (cadr srcPt)) 0.0) blkName))
      (setq n  (length srcEnts)
            sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n)))
            i  0)
      (foreach obj srcEnts
        (vlax-safearray-put-element sa i obj)
        (setq i (1+ i))
      )
      (vl-catch-all-apply 'vla-CopyObjects (list doc sa blkDef))
      (setq insObj (vla-InsertBlock mspace (vlax-3d-point (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0)
                                    blkName 1.0 1.0 1.0 0.0))
      (vla-put-Layer insObj (a2d:layer-name "VISIBLE"))
      (if blkHandle (sheet:set-layout-owner insObj blkHandle))
      (setq ename (vlax-vla-object->ename insObj)
            oldOs (getvar "OSMODE"))
      (setvar "CTAB" "Model")
      (setvar "OSMODE" 0)
      (setvar "XCLIPFRAME" 0)
      (command "_.UCS" "_World")
      (if (= shape 'BOX)
        (native:xclip-rect ename msTargetCtr hw hh)
        (native:xclip-circle ename msTargetCtr (max hw hh) (a2d:cfg 'clip-segments))
      )
      (vl-catch-all-apply 'setvar (list "OSMODE" oldOs))
      insObj
    )
  )
)

;; Build a 1:1 XCLIPped Detail Cutout piece by cloning the FULL generated 1:1 section
;; named geometry blocks (A2D-VISIBLE, A2D-HIDDEN, A2D-SECTION), moving from 'srcPtOnSec'
;; to 'msTargetCtr', XCLIPping each cloned block directly, and framing with A2D-DETAIL.
(defun ms2d:create-section-xclip-detail (doc mspace secEnts srcPtOnSec hw hh shape mag
                                         baseScale msTargetCtr blkHandle viewTag /
                                         clippedBlks bObj detLay rad vpScale)
  (setq hw          (max 2.0 (float hw))
        hh          (max 2.0 (float hh))
        rad         (max hw hh)
        mag         (if (and (numberp mag) (> mag 0.1)) (float mag) (a2d:cfg-or 'detail-default-mag 3.0))
        vpScale     (* (max 1e-6 (float baseScale)) mag)
        detLay      (a2d:layer-name "DETAIL")
        clippedBlks (ms2d:clone-and-clip-blocks doc mspace secEnts srcPtOnSec msTargetCtr
                                                shape hw hh blkHandle viewTag))
  (if clippedBlks
    (progn
      (if (= shape 'BOX)
        (setq bObj (draft:add-rect mspace
                     (- (car msTargetCtr) hw) (- (cadr msTargetCtr) hh)
                     (+ (car msTargetCtr) hw) (+ (cadr msTargetCtr) hh)
                     detLay))
        (progn
          (setq bObj (vla-AddCircle mspace
                       (vlax-3d-point (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0)
                       rad))
          (vla-put-Layer bObj detLay)
        )
      )
      (if bObj
        (if (and viewTag (fboundp 'a2d:set-ent-view-tag))
          (a2d:set-ent-view-tag bObj blkHandle viewTag)
          (if blkHandle (sheet:set-layout-owner bObj blkHandle))
        )
      )
      (list
        (cons 'shape    shape)
        (cons 'ms-ctr   (list (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0))
        (cons 'ms-hw    hw)
        (cons 'ms-hh    hh)
        (cons 'ms-rad   rad)
        (cons 'src-w    (* 2.0 hw baseScale))
        (cons 'src-h    (* 2.0 hh baseScale))
        (cons 'src-rad  (* rad baseScale))
        (cons 'dst-w    (* 2.0 hw vpScale))
        (cons 'dst-h    (* 2.0 hh vpScale))
        (cons 'dst-rad  (* rad vpScale))
        (cons 'mag      mag)
        (cons 'vp-scale vpScale)
        (cons 'blk-obj  (car clippedBlks))
        (cons 'blk-objs clippedBlks)
        (cons 'bnd-obj  bObj)
      )
    )
    nil
  )
)

;; Create a separate 1:1 actual-size XCLIPped Detail Cutout piece in Model Space
;; supporting BOTH Rectangular BOX and Circular Cutouts.
;; srcCenterPt = Model Space center of srcBlks (or '(0.0 0.0 0.0) if still at origin).
(defun ms2d:create-1to1-detail-piece (srcBlks srcCenterPt origin baseScale detSpec maxDia
                                      msTargetCtr blkHandle /
                                      u v rad hw hh mag shape srcRad dstRad msDetRad msHW msHH
                                      srcW srcH dstW dstH sx sy du dv viewId copied dup ename
                                      doc mspace detLay annLay bObj)
  (setq u      (cdr (assoc 'u detSpec))
        v      (cdr (assoc 'v detSpec))
        rad    (cdr (assoc 'radius detSpec))
        viewId (strcase (if (cdr (assoc 'view-id detSpec)) (cdr (assoc 'view-id detSpec)) "FRONT"))
        shape  (if (cdr (assoc 'shape detSpec))
                 (cdr (assoc 'shape detSpec))
                 (if (= (strcase (vl-princ-to-string (a2d:cfg 'detail-shape))) "CIRCLE") 'CIRCLE 'BOX))
        hw     (if (cdr (assoc 'half-w detSpec)) (cdr (assoc 'half-w detSpec)) rad)
        hh     (if (cdr (assoc 'half-h detSpec)) (cdr (assoc 'half-h detSpec)) rad)
        srcRad (max 3.5 (* baseScale (max rad hw hh)))
        srcW   (max 7.0 (* 2.0 baseScale hw))
        srcH   (max 7.0 (* 2.0 baseScale hh))
        mag    (if (cdr (assoc 'mag detSpec))
                 (cdr (assoc 'mag detSpec))
                 (min 12.0 (max 1.5 (/ (* 0.5 maxDia) (max 1e-4 srcRad)))))
        dstRad (* srcRad mag)
        dstW   (* srcW mag)
        dstH   (* srcH mag))
  (if (> (max (* 2.0 dstRad) dstW dstH) maxDia)
    (progn
      (setq mag    (/ maxDia (max (* 2.0 srcRad) srcW srcH))
            dstRad (* srcRad mag)
            dstW   (* srcW mag)
            dstH   (* srcH mag))
    )
  )
  (setq msDetRad (/ srcRad (max 1e-6 baseScale))
        msHW     (/ (* 0.5 srcW) (max 1e-6 baseScale))
        msHH     (/ (* 0.5 srcH) (max 1e-6 baseScale))
        sx       (if srcCenterPt (float (car srcCenterPt)) 0.0)
        sy       (if srcCenterPt (float (cadr srcCenterPt)) 0.0)
        du       (+ sx (cond ((= viewId "RIGHT") (- u (cadr origin)))
                             (T                  (- u (car origin)))))
        dv       (+ sy (cond ((= viewId "TOP")   (- v (cadr origin)))
                             (T                  (- v (caddr origin)))))
        doc      (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace   (vla-get-ModelSpace doc)
        detLay   (a2d:layer-name "DETAIL")
        annLay   (a2d:layer-name "ANNO")
        copied   (util:clone-ent-list srcBlks))

  (setvar "CTAB" "Model")
  (setvar "XCLIPFRAME" 0)
  (foreach dup copied
    (vl-catch-all-apply 'vla-Move
      (list dup (vlax-3d-point du dv 0.0)
                (vlax-3d-point (car msTargetCtr) (cadr msTargetCtr) 0.0)))
    (if (= (strcase (vla-get-Layer dup)) (strcase (a2d:layer-name "HIDDEN")))
      (vl-catch-all-apply 'vla-put-LinetypeScale (list dup 0.55))
    )
    (if blkHandle (sheet:set-layout-owner dup blkHandle))
    (setq ename (vlax-vla-object->ename dup))
    (if (= shape 'BOX)
      (native:xclip-rect ename msTargetCtr msHW msHH)
      (native:xclip-circle ename msTargetCtr msDetRad (a2d:cfg 'clip-segments))
    )
  )
  (foreach dup copied
    (if (= (strcase (vla-get-Layer dup)) (strcase (a2d:layer-name "ELEVATION")))
      (draft:set-draw-order mspace (list dup) nil)
    )
  )

  ;; Dashed boundary on 1:1 Model Space Detail piece
  (if (= shape 'BOX)
    (setq bObj (draft:add-rect mspace
                 (- (car msTargetCtr) msHW) (- (cadr msTargetCtr) msHH)
                 (+ (car msTargetCtr) msHW) (+ (cadr msTargetCtr) msHH)
                 detLay))
    (progn
      (setq bObj (vla-AddCircle mspace (vlax-3d-point (car msTargetCtr) (cadr msTargetCtr) 0.0) msDetRad))
      (vla-put-Layer bObj detLay)
    )
  )
  (if (and bObj blkHandle) (sheet:set-layout-owner bObj blkHandle))

  (list
    (cons 'shape    shape)
    (cons 'ms-ctr   msTargetCtr)
    (cons 'ms-rad   msDetRad)
    (cons 'ms-hw    msHW)
    (cons 'ms-hh    msHH)
    (cons 'src-rad  srcRad)
    (cons 'src-w    srcW)
    (cons 'src-h    srcH)
    (cons 'dst-rad  dstRad)
    (cons 'dst-w    dstW)
    (cons 'dst-h    dstH)
    (cons 'mag      mag)
    (cons 'vp-scale (* baseScale mag))
  )
)

;; Legacy PS detail generator retained for compatibility
(defun native:generate-detail-in-pspace (doc parentPspace targetPspace targetLayName
                                         frontPSBlks frontCtr origin sc detSpec
                                         targetCtr maxDia labelPt sheetNote / )
  nil
)

;; Standalone Toolset Command: C:A2D-DET
;; Lets user draw a rectangular popup box directly over ANY 1:1 view or section in Model Space!
(defun c:A2D-DET ( / *error* doc mspace oldCmd oldOs oldLay
                     pt1 pt2 cx cy hw hh fr meta ownerHandle viewId targetScale origin3d
                     shapeKw shape lbl magStr magVal placePt srcEnts insObj bObj txtObj
                     detLay annLay vpScale)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER")
        detLay (a2d:layer-name "DETAIL")
        annLay (a2d:layer-name "ANNO"))

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-DET Error]: " msg))
    )
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-reset doc)
    (princ)
  )

  (setq pt1 (getpoint "\n[A2D-DET] Pick first corner of popup detail box inside any 1:1 view: "))
  (if pt1 (setq pt2 (getcorner pt1 "\nPick opposite corner of detail box: ")))
  (if (and pt1 pt2)
    (progn
      (setq cx (* 0.5 (+ (car pt1) (car pt2)))
            cy (* 0.5 (+ (cadr pt1) (cadr pt2)))
            hw (max 1.0 (* 0.5 (abs (- (car pt2) (car pt1)))))
            hh (max 1.0 (* 0.5 (abs (- (cadr pt2) (cadr pt1)))))
            fr (a2d:find-view-frame-at-pt (list cx cy)))
      (if (null fr)
        (princ "\n[A2D-DET] Box must lie inside an existing 1:1 Auto2DProjector view frame.")
        (progn
          (setq meta        (nth 1 fr)
                ownerHandle (cdr (assoc 'owner meta))
                viewId      (cdr (assoc 'view-id meta))
                targetScale (cdr (assoc 'scale meta))
                origin3d    (cdr (assoc 'origin3d meta)))

          (initget "Box Circle")
          (setq shapeKw (getkword (strcat "\nDetail shape [Box/Circle] <"
                                          (if (= (strcase (vl-princ-to-string (a2d:cfg 'detail-shape))) "CIRCLE") "Circle" "Box")
                                          ">: ")))
          (setq shape (cond
                        ((= shapeKw "Circle") 'CIRCLE)
                        ((= shapeKw "Box")    'BOX)
                        ((= (strcase (vl-princ-to-string (a2d:cfg 'detail-shape))) "CIRCLE") 'CIRCLE)
                        (T 'BOX)))

          (setq lbl (getstring "\nDetail label <A>: "))
          (if (or (null lbl) (= lbl "")) (setq lbl "A"))
          (setq lbl (strcase lbl))

          (setq magVal (getreal (strcat "\nMagnification factor <" (rtos (a2d:cfg 'detail-default-mag) 2 1) ">: ")))
          (if (or (null magVal) (<= magVal 0.1)) (setq magVal (a2d:cfg 'detail-default-mag)))
          (setq vpScale (* targetScale magVal))

          (setq placePt (getpoint "\nSpecify 1:1 Model Space placement center for Detail piece: "))
          (if placePt
            (progn
              (a2d:undo-start doc)
              (setvar "CMDECHO" 0)
              (setvar "OSMODE" 0)
              (setvar "XCLIPFRAME" 0)
              (setvar "CTAB" "Model")
              (draft:ensure-layers doc)

              (setq srcEnts (ms2d:collect-view-geometry fr))
              (setq insObj  (ms2d:clone-and-clip-blocks doc mspace srcEnts (list cx cy 0.0)
                              placePt shape hw hh ownerHandle nil))
              (if insObj
                (progn
                  ;; Combined attributed Detail Callout Block on parent 1:1 view (frame + 45-deg + stepped landing + #)
                  (setq bObj (sym:place-detail-callout-block doc mspace (list cx cy) hw hh shape lbl
                               (/ 1.0 (max 1e-6 targetScale)) ownerHandle nil))
                  (if bObj (a2d:tag-anno-view bObj ownerHandle viewId))

                  ;; Boundary + Attributed Drawing Title Block + Meta frame around Detail piece
                  (if (= shape 'BOX)
                    (setq bObj (draft:add-rect mspace (- (car placePt) hw) (- (cadr placePt) hh)
                                                      (+ (car placePt) hw) (+ (cadr placePt) hh) detLay))
                    (progn
                      (setq bObj (vla-AddCircle mspace (vlax-3d-point (car placePt) (cadr placePt) 0.0) (max hw hh)))
                      (vla-put-Layer bObj detLay)
                    )
                  )
                  (if bObj (sheet:set-layout-owner bObj ownerHandle))
                  (sym:place-title-block doc mspace
                    (list (car placePt) (- (cadr placePt) hh (/ 8.5 (max 1e-6 vpScale))))
                    lbl "DETAIL" (/ 1.0 (max 1e-6 vpScale)) ownerHandle (strcat "DET_" lbl "_TITLE"))

                  (a2d:create-view-frame mspace ownerHandle
                    (strcat "DET_" lbl) "DETAIL" vpScale origin3d placePt
                    (* 2.0 hw) (* 2.0 hh)
                    (cdr (assoc 'basis-x meta)) (cdr (assoc 'basis-y meta)))
                  (draft:hide-vpframe-layer doc)

                  (princ (strcat "\n[A2D-DET OK] Created 1:1 Popup Detail " lbl " from " viewId
                                 " (Scale " (math:scale-to-str vpScale) ")."))
                )
                (princ "\n[A2D-DET WARN] No source geometry found inside selected view.")
              )
              (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
              (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
              (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
              (a2d:undo-end doc)
            )
          )
        )
      )
    )
  )
  (princ)
)

(princ)
