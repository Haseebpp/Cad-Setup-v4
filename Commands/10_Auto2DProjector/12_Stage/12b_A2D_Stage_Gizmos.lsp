;;; ============================================================================
;;; 12b_A2D_Stage_Gizmos.lsp - 3D Staging Gizmo Builders & Placement Helpers
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Requires : 12a_A2D_Stage_Core_Step.lsp
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: 3D GIZMO BLOCK GEOMETRY BUILDERS
;;; ----------------------------------------------------------------------------

(defun stage:add-blk-line (blkDef p1 p2 colorSpec / ln)
  (setq ln (vla-AddLine blkDef
             (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
             (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))))
  (vl-catch-all-apply 'vla-put-Layer (list ln "0"))
  (if colorSpec (color:apply-vla ln colorSpec))
  ln
)

(defun stage:add-blk-3dface (blkDef p1 p2 p3 p4 colorSpec transpPct / fObj)
  (setq fObj (vl-catch-all-apply 'vla-Add3DFace
               (list blkDef
                     (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
                     (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))
                     (vlax-3d-point (float (car p3)) (float (cadr p3)) (float (caddr p3)))
                     (vlax-3d-point (float (car p4)) (float (cadr p4)) (float (caddr p4))))))
  (if (util:live-vla-p fObj)
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list fObj "0"))
      (if colorSpec (color:apply-vla fObj colorSpec))
      (if (and (numberp transpPct) (> transpPct 0))
        (stage:set-transparency fObj transpPct)
      )
      fObj
    )
    nil
  )
)

(defun stage:add-blk-rect-lw (blkDef x1 y1 x2 y2 zElev widthVal colorSpec / sa pl)
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list (float x1) (float y1) (float x2) (float y1)
          (float x2) (float y2) (float x1) (float y2)))
  (setq pl (vla-AddLightweightPolyline blkDef sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Elevation (list pl (float zElev)))
  (if (and (numberp widthVal) (> widthVal 0.0))
    (vl-catch-all-apply 'vla-put-ConstantWidth (list pl (float widthVal)))
  )
  (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
  (if colorSpec (color:apply-vla pl colorSpec))
  pl
)

(defun stage:add-blk-text (blkDef txtStr pt3d txtH colorSpec / tObj)
  (setq tObj (vla-AddText blkDef txtStr
               (vlax-3d-point (float (car pt3d)) (float (cadr pt3d)) (float (caddr pt3d)))
               (max 1.0 (float txtH))))
  (vl-catch-all-apply 'vla-put-Layer (list tObj "0"))
  (if colorSpec (color:apply-vla tObj colorSpec))
  tObj
)

;; 1. Colored 3D Elevation Arrow Block Definition
;; Local coords: Arrow tip at (0,0,0) pointing in -Z toward the assembly; shaft extends +Z to arrowLen.
(defun stage:make-view-arrow-def (doc code viewKey arrowLen colorSpec /
                                  blkName blkDef headLen headW shaftW tailW
                                  pTip b1 b2 b3 b4 pt txtH labelStr)
  (setq blkName  (stage:unique-blk-name "A2D_GVIEW")
        blkDef   (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        arrowLen (max 25.0 (float arrowLen))
        headLen  (* 0.38 arrowLen)
        headW    (* 0.20 arrowLen)
        shaftW   (* 0.045 arrowLen)
        tailW    (* 0.16 arrowLen)
        txtH     (max 6.0 (* 0.22 arrowLen))
        labelStr (strcat code " " (strcase (vl-princ-to-string viewKey)))
        pTip     '(0.0 0.0 0.0)
        b1       (list headW 0.0 headLen)
        b2       (list 0.0 headW headLen)
        b3       (list (- headW) 0.0 headLen)
        b4       (list 0.0 (- headW) headLen))

  ;; 3D Pyramid Arrowhead (4 shaded faces + crisp wireframe edges)
  (stage:add-blk-3dface blkDef pTip b1 b2 b2 colorSpec 20)
  (stage:add-blk-3dface blkDef pTip b2 b3 b3 colorSpec 20)
  (stage:add-blk-3dface blkDef pTip b3 b4 b4 colorSpec 20)
  (stage:add-blk-3dface blkDef pTip b4 b1 b1 colorSpec 20)
  (stage:add-blk-3dface blkDef b1 b2 b3 b4 colorSpec 20)
  (foreach pt (list b1 b2 b3 b4)
    (stage:add-blk-line blkDef pTip pt colorSpec)
  )
  (stage:add-blk-line blkDef b1 b2 colorSpec)
  (stage:add-blk-line blkDef b2 b3 colorSpec)
  (stage:add-blk-line blkDef b3 b4 colorSpec)
  (stage:add-blk-line blkDef b4 b1 colorSpec)

  ;; Crossed 3D Shaft Fins (visible from every 3D orbit angle)
  (stage:add-blk-3dface blkDef
    (list (- shaftW) 0.0 headLen) (list shaftW 0.0 headLen)
    (list shaftW 0.0 arrowLen)    (list (- shaftW) 0.0 arrowLen)
    colorSpec 25)
  (stage:add-blk-3dface blkDef
    (list 0.0 (- shaftW) headLen) (list 0.0 shaftW headLen)
    (list 0.0 shaftW arrowLen)    (list 0.0 (- shaftW) arrowLen)
    colorSpec 25)
  (stage:add-blk-line blkDef (list 0.0 0.0 headLen) (list 0.0 0.0 arrowLen) colorSpec)

  ;; Tail Collar Frame + Bold Label
  (stage:add-blk-rect-lw blkDef (- tailW) (- tailW) tailW tailW arrowLen (* 0.025 arrowLen) colorSpec)
  (stage:add-blk-text blkDef labelStr (list (* -0.45 (strlen labelStr) txtH 0.55) (* 1.35 tailW) arrowLen) txtH colorSpec)
  blkName
)

;; 2. Colored Semi-Transparent 3D Section Plane Block Definition
;; Local coords: Plane lies on Z=0, [-hw..+hw] x [-hh..+hh]; viewing arrows point strictly along -Z (kept side!)
(defun stage:make-section-plane-def (doc code hw hh colorSpec /
                                     blkName blkDef maxDim borderW aLen aHead aW tickL txtH
                                     pl regArr regRes regList regObj faceObj lblCol sx sy
                                     add-dir-arrow)
  (setq blkName (stage:unique-blk-name "A2D_GSEC")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        hw      (max 20.0 (float hw))
        hh      (max 20.0 (float hh))
        maxDim  (max hw hh)
        borderW (max 1.2 (* 0.014 maxDim))
        aLen    (max 18.0 (* 0.22 maxDim))
        aHead   (* 0.42 aLen)
        aW      (* 0.22 aLen)
        tickL   (max 8.0 (* 0.10 maxDim))
        txtH    (max 8.0 (* 0.11 maxDim))
        lblCol  '(RGB 255 255 220))

  ;; Semi-transparent (~65%) Colored Planar Sheet via Region (with 3DFace fallback)
  (setq pl (stage:add-blk-rect-lw blkDef (- hw) (- hh) hw hh 0.0 borderW colorSpec))
  (setq regArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element regArr 0 pl)
  (setq regRes  (vl-catch-all-apply 'vla-AddRegion (list blkDef regArr))
        regList (util:variant-safearray->list regRes))
  (if (and regList (util:live-vla-p (car regList)))
    (progn
      (setq regObj (car regList))
      (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
      (color:apply-vla regObj colorSpec)
      (stage:set-transparency regObj 65)
    )
    (stage:add-blk-3dface blkDef
      (list (- hw) (- hh) 0.0) (list hw (- hh) 0.0)
      (list hw hh 0.0)         (list (- hw) hh 0.0)
      colorSpec 65)
  )

  ;; Subtle Center Crosshair + Bold Corner Brackets (for easy snapping & visibility in Wireframe)
  (stage:add-blk-line blkDef (list (- tickL) 0.0 0.0) (list tickL 0.0 0.0) colorSpec)
  (stage:add-blk-line blkDef (list 0.0 (- tickL) 0.0) (list 0.0 tickL 0.0) colorSpec)
  (foreach sx '(-1.0 1.0)
    (foreach sy '(-1.0 1.0)
      (stage:add-blk-line blkDef
        (list (* sx hw) (* sy hh) 0.0)
        (list (* sx (- hw tickL)) (* sy hh) 0.0)
        lblCol)
      (stage:add-blk-line blkDef
        (list (* sx hw) (* sy hh) 0.0)
        (list (* sx hw) (* sy (- hh tickL)) 0.0)
        lblCol)
    )
  )

  ;; 3D Viewing-Direction Arrows pointing strictly along -Z (into kept half of 3D assembly!)
  (defun add-dir-arrow (ax ay / pBase pTip pMid pL pR pU pD)
    (setq pBase (list ax ay 0.0)
          pTip  (list ax ay (- aLen))
          pMid  (list ax ay (- aHead aLen))
          pL    (list (- ax aW) ay (- aHead aLen))
          pR    (list (+ ax aW) ay (- aHead aLen))
          pU    (list ax (+ ay aW) (- aHead aLen))
          pD    (list ax (- ay aW) (- aHead aLen)))
    (stage:add-blk-line blkDef pBase pTip lblCol)
    (stage:add-blk-3dface blkDef pTip pL pU pU colorSpec 15)
    (stage:add-blk-3dface blkDef pTip pU pR pR colorSpec 15)
    (stage:add-blk-3dface blkDef pTip pR pD pD colorSpec 15)
    (stage:add-blk-3dface blkDef pTip pD pL pL colorSpec 15)
    (stage:add-blk-line blkDef pTip pL lblCol)
    (stage:add-blk-line blkDef pTip pR lblCol)
    (stage:add-blk-line blkDef pTip pU lblCol)
    (stage:add-blk-line blkDef pTip pD lblCol)
  )
  ;; Place viewing arrows at Top, Bottom, Left, Right mid-edges for instant readability from any angle
  (add-dir-arrow 0.0 hh)
  (add-dir-arrow 0.0 (- hh))
  (add-dir-arrow hw 0.0)
  (add-dir-arrow (- hw) 0.0)

  ;; Crisp Section Code Labels ("S01") at top corners (slightly offset along +Z to prevent Z-fighting)
  (stage:add-blk-text blkDef (strcat code "-" code)
    (list (+ (- hw) (* 0.4 txtH)) (- hh (* 1.45 txtH)) 0.5) txtH lblCol)
  (stage:add-blk-text blkDef code
    (list (+ (- hw) (* 0.4 txtH)) (+ (- hh) (* 0.45 txtH)) 0.5) (* 0.85 txtH) lblCol)
  blkName
)

;; 3. Embedded Sub-Section Detail Frame Block Definition
;; Local coords: Lies flat on Z=0, strictly aligned to parent section plane's basis & viewing direction (-Z)
(defun stage:make-detail-frame-def (doc code hw hh shape mag colorSpec /
                                    blkName blkDef maxDim borderW rad txtH tickL
                                    pl circ regArr regRes regList regObj lblCol lblStr)
  (setq blkName (stage:unique-blk-name "A2D_GDET")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        hw      (max 8.0 (float hw))
        hh      (max 8.0 (float hh))
        rad     (max hw hh)
        maxDim  (max hw hh)
        borderW (max 1.0 (* 0.045 maxDim))
        tickL   (max 4.0 (* 0.22 maxDim))
        txtH    (max 5.0 (* 0.26 maxDim))
        lblCol  '(RGB 255 245 120)
        lblStr  (strcat code " (" (rtos (float mag) 2 1) "x)"))

  (if (= shape 'CIRCLE)
    (progn
      (setq circ (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ "0"))
      (color:apply-vla circ colorSpec)
      ;; Inner accent ring
      (setq pl (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) (* 0.93 rad)))
      (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
      (color:apply-vla pl lblCol)
      ;; Translucent circular region
      (setq regArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
      (vlax-safearray-put-element regArr 0 circ)
      (setq regRes  (vl-catch-all-apply 'vla-AddRegion (list blkDef regArr))
            regList (util:variant-safearray->list regRes))
      (if (and regList (util:live-vla-p (car regList)))
        (progn
          (setq regObj (car regList))
          (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
          (color:apply-vla regObj colorSpec)
          (stage:set-transparency regObj 78)
        )
      )
    )
    (progn
      ;; Outer bold rectangle + inner crisp yellow accent rectangle
      (setq pl (stage:add-blk-rect-lw blkDef (- hw) (- hh) hw hh 0.0 borderW colorSpec))
      (stage:add-blk-rect-lw blkDef (* -0.94 hw) (* -0.94 hh) (* 0.94 hw) (* 0.94 hh) 0.1 (* 0.4 borderW) lblCol)
      ;; Translucent region (with 3DFace fallback)
      (setq regArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
      (vlax-safearray-put-element regArr 0 pl)
      (setq regRes  (vl-catch-all-apply 'vla-AddRegion (list blkDef regArr))
            regList (util:variant-safearray->list regRes))
      (if (and regList (util:live-vla-p (car regList)))
        (progn
          (setq regObj (car regList))
          (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
          (color:apply-vla regObj colorSpec)
          (stage:set-transparency regObj 78)
        )
        (stage:add-blk-3dface blkDef
          (list (- hw) (- hh) 0.0) (list hw (- hh) 0.0)
          (list hw hh 0.0)         (list (- hw) hh 0.0)
          colorSpec 78)
      )
    )
  )

  ;; Center crosshair + subtle viewing-direction tick along -Z (matches parent section direction!)
  (stage:add-blk-line blkDef (list (- (* 0.18 maxDim)) 0.0 0.2) (list (* 0.18 maxDim) 0.0 0.2) lblCol)
  (stage:add-blk-line blkDef (list 0.0 (- (* 0.18 maxDim)) 0.2) (list 0.0 (* 0.18 maxDim) 0.2) lblCol)
  (stage:add-blk-line blkDef '(0.0 0.0 0.0) (list 0.0 0.0 (- tickL)) lblCol)

  ;; Detail code badge at top-right corner
  (stage:add-blk-text blkDef lblStr (list (+ hw (* 0.25 txtH)) (- hh (* 0.9 txtH)) 0.3) txtH lblCol)
  blkName
)

;; Insert a gizmo block definition on A2D-STAGE aligned to (p0, xAx, yAx, zAx) with metadata
(defun stage:place-gizmo-block (mspace blkName p0 xAx yAx zAx metaAlist / insObj)
  (setq insObj (vla-InsertBlock mspace (vlax-3d-point 0.0 0.0 0.0) blkName 1.0 1.0 1.0 0.0))
  (vl-catch-all-apply 'vla-put-Layer (list insObj (a2d:layer-name "STAGE")))
  (vl-catch-all-apply 'vla-TransformBy (list insObj (stage:basis-to-world-tmatrix p0 xAx yAx zAx)))
  (stage:set-meta insObj metaAlist)
  insObj
)

;; Place a single elevation arrow outside the matching face of assembly bbox (minP..maxP)
(defun stage:spawn-view-arrow (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                               code viewKey customVdir /
                               spanX spanY spanZ maxSpan arrowLen gapOff vdir basis
                               xAx yAx zAx tipPt col blkName meta)
  (setq spanX    (max 10.0 (- (car maxP)   (car minP)))
        spanY    (max 10.0 (- (cadr maxP)  (cadr minP)))
        spanZ    (max 10.0 (- (caddr maxP) (caddr minP)))
        maxSpan  (max spanX spanY spanZ)
        arrowLen (max 35.0 (* 0.22 maxSpan))
        gapOff   (max 20.0 (* 0.14 maxSpan))
        vdir     (if customVdir (vnorm customVdir) (stage:view-default-vdir viewKey))
        basis    (math:view-basis vdir)
        xAx      (car basis)
        yAx      (cadr basis)
        zAx      (caddr basis)
        col      (stage:view-color viewKey))
  ;; Position arrowhead tip cleanly outside the face corresponding to +vdir
  (setq tipPt
    (cond
      ((= (strcase viewKey) "FRONT")  (list (car center3d) (- (cadr minP) gapOff) (caddr center3d)))
      ((= (strcase viewKey) "BACK")   (list (car center3d) (+ (cadr maxP) gapOff) (caddr center3d)))
      ((= (strcase viewKey) "RIGHT")  (list (+ (car maxP) gapOff) (cadr center3d) (caddr center3d)))
      ((= (strcase viewKey) "LEFT")   (list (- (car minP) gapOff) (cadr center3d) (caddr center3d)))
      ((= (strcase viewKey) "TOP")    (list (car center3d) (cadr center3d) (+ (caddr maxP) gapOff)))
      ((= (strcase viewKey) "BOTTOM") (list (car center3d) (cadr center3d) (- (caddr minP) gapOff)))
      (T (v+ center3d (v* zAx (+ (* 0.62 (vlen (list spanX spanY spanZ))) gapOff))))
    )
  )
  (setq blkName (stage:make-view-arrow-def doc code viewKey arrowLen col)
        meta    (list
                  (cons 'owner         ownerHandle)
                  (cons 'kind          "VIEW")
                  (cons 'code          code)
                  (cons 'view-key      (strcase viewKey))
                  (cons 'parent-handle "")
                  (cons 'raw-name      rawName)
                  (cons 'members-csv   membersCsv)
                  (cons 'base-hw       arrowLen)
                  (cons 'base-hh       arrowLen)
                  (cons 'mag           1.0)
                  (cons 'color-idx     0)
                  (cons 'anchor-3d     center3d)
                  (cons 'aux-vec       vdir)))
  (stage:place-gizmo-block mspace blkName tipPt xAx yAx zAx meta)
)

;; Place a colored semi-transparent 3D section plane for any secSpec ('X | 'Y | 'Z | 'CUSTOM | 'PLANE)
(defun stage:spawn-section-plane (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                                  code secSpec colorIdx /
                                  spanX spanY spanZ planeInfo vdir p0 basis xAx yAx zAx
                                  hw hh col blkName axStr meta)
  (setq spanX     (max 10.0 (- (car maxP)   (car minP)))
        spanY     (max 10.0 (- (cadr maxP)  (cadr minP)))
        spanZ     (max 10.0 (- (caddr maxP) (caddr minP)))
        planeInfo (sec:resolve-plane secSpec center3d)
        vdir      (car planeInfo)
        p0        (cadr planeInfo)
        basis     (math:view-basis vdir)
        xAx       (car basis)
        yAx       (cadr basis)
        zAx       (caddr basis)
        axStr     (strcase (vl-princ-to-string (cdr (assoc 'axis secSpec))))
        col       (stage:section-color colorIdx))
  ;; Compute generous plane half-extents framing the assembly cleanly in its cut plane
  (setq hw (* 0.60 (+ (* spanX (abs (car xAx)))
                      (* spanY (abs (cadr xAx)))
                      (* spanZ (abs (caddr xAx)))))
        hh (* 0.60 (+ (* spanX (abs (car yAx)))
                      (* spanY (abs (cadr yAx)))
                      (* spanZ (abs (caddr yAx))))))
  (setq hw (max 25.0 hw)
        hh (max 25.0 hh))
  (setq blkName (stage:make-section-plane-def doc code hw hh col)
        meta    (list
                  (cons 'owner         ownerHandle)
                  (cons 'kind          "SECTION")
                  (cons 'code          code)
                  (cons 'view-key      axStr)
                  (cons 'parent-handle "")
                  (cons 'raw-name      rawName)
                  (cons 'members-csv   membersCsv)
                  (cons 'base-hw       hw)
                  (cons 'base-hh       hh)
                  (cons 'mag           1.0)
                  (cons 'color-idx     colorIdx)
                  (cons 'anchor-3d     center3d)
                  (cons 'aux-vec       vdir)))
  (stage:place-gizmo-block mspace blkName p0 xAx yAx zAx meta)
)

;; Place a Detail Frame embedded directly on a Section Plane's surface, following its exact direction!
(defun stage:spawn-embedded-detail (doc mspace secObj hitPt3d code hw hh shape mag /
                                    secMeta secXf secP0 secX secY secZ secHW secHH
                                    proj uOff vOff snapPt colorIdx col blkName meta)
  (setq secMeta  (stage:read-meta secObj)
        secXf    (stage:read-blk-transform secObj)
        secP0    (cdr (assoc 'p0 secXf))
        secX     (cdr (assoc 'x-ax secXf))
        secY     (cdr (assoc 'y-ax secXf))
        secZ     (cdr (assoc 'z-ax secXf))
        secHW    (* (cdr (assoc 'base-hw secMeta)) (cdr (assoc 'sx secXf)))
        secHH    (* (cdr (assoc 'base-hh secMeta)) (cdr (assoc 'sy secXf)))
        colorIdx (cdr (assoc 'color-idx secMeta))
        col      (stage:section-color colorIdx)
        hw       (max 8.0 (min (* 0.85 secHW) (float hw)))
        hh       (max 8.0 (min (* 0.85 secHH) (float hh)))
        proj     (stage:project-point-to-plane hitPt3d secP0 secX secY secZ)
        uOff     (max (- hw secHW) (min (- secHW hw) (nth 1 proj)))
        vOff     (max (- hh secHH) (min (- secHH hh) (nth 2 proj)))
        ;; Embedded on the section plane surface (+0.5mm visual offset along viewing normal to avoid Z-fighting)
        snapPt   (v+ secP0 (v+ (v* secX uOff) (v+ (v* secY vOff) (v* secZ 0.5)))))
  (setq blkName (stage:make-detail-frame-def doc code hw hh shape mag col)
        meta    (list
                  (cons 'owner         (cdr (assoc 'owner secMeta)))
                  (cons 'kind          "DETAIL")
                  (cons 'code          code)
                  (cons 'view-key      (if (= shape 'CIRCLE) "CIRCLE" "BOX"))
                  (cons 'parent-handle (vla-get-Handle secObj))
                  (cons 'raw-name      (cdr (assoc 'raw-name secMeta)))
                  (cons 'members-csv   (cdr (assoc 'members-csv secMeta)))
                  (cons 'base-hw       hw)
                  (cons 'base-hh       hh)
                  (cons 'mag           (float mag))
                  (cons 'color-idx     colorIdx)
                  (cons 'anchor-3d     (cdr (assoc 'anchor-3d secMeta)))
                  (cons 'aux-vec       secZ)))
  (stage:place-gizmo-block mspace blkName snapPt secX secY secZ meta)
)

;; Snap an existing detail frame BlockReference flush onto its parent section plane's live surface,
;; preserving its EXACT handle and any user X/Y scaling, while strictly following parent section direction!
(defun stage:snap-detail-to-section (detObj detMeta detXf secP0 secX secY secZ secHW secHH /
                                     detP0 effSx effSy effHW effHH proj uOff vOff snapPt)
  (setq detP0  (cdr (assoc 'p0 detXf))
        effSx  (cdr (assoc 'sx detXf))
        effSy  (cdr (assoc 'sy detXf))
        effHW  (* (cdr (assoc 'base-hw detMeta)) effSx)
        effHH  (* (cdr (assoc 'base-hh detMeta)) effSy)
        proj   (stage:project-point-to-plane detP0 secP0 secX secY secZ)
        uOff   (max (- (min effHW secHW) secHW) (min (- secHW (min effHW secHW)) (nth 1 proj)))
        vOff   (max (- (min effHH secHH) secHH) (min (- secHH (min effHH secHH)) (nth 2 proj)))
        snapPt (v+ secP0 (v+ (v* secX uOff) (v+ (v* secY vOff) (v* secZ 0.5)))))
  ;; Reset to WCS identity with exact user scale, then transform cleanly onto section plane surface
  (vl-catch-all-apply 'vla-put-Normal         (list detObj (vlax-3d-point 0.0 0.0 1.0)))
  (vl-catch-all-apply 'vla-put-Rotation       (list detObj 0.0))
  (vl-catch-all-apply 'vla-put-XScaleFactor   (list detObj effSx))
  (vl-catch-all-apply 'vla-put-YScaleFactor   (list detObj effSy))
  (vl-catch-all-apply 'vla-put-ZScaleFactor   (list detObj 1.0))
  (vl-catch-all-apply 'vla-put-InsertionPoint (list detObj (vlax-3d-point 0.0 0.0 0.0)))
  (vl-catch-all-apply 'vla-TransformBy        (list detObj (stage:basis-to-world-tmatrix snapPt secX secY secZ)))
  (list snapPt effHW effHH)
)

;; Rotate an existing Section Plane BlockReference 180 deg around its own local Y axis at p0
;; (flips viewing direction cleanly while keeping +Z/up orientation upright and handle intact!)
(defun stage:flip-section-obj (secObj / xf p0 xAx yAx zAx sx sy sz newX newZ)
  (setq xf   (stage:read-blk-transform secObj)
        p0   (cdr (assoc 'p0 xf))
        xAx  (cdr (assoc 'x-ax xf))
        yAx  (cdr (assoc 'y-ax xf))
        zAx  (cdr (assoc 'z-ax xf))
        sx   (cdr (assoc 'sx xf))
        sy   (cdr (assoc 'sy xf))
        sz   (cdr (assoc 'sz xf))
        newX (v* xAx -1.0)
        newZ (v* zAx -1.0))
  (vl-catch-all-apply 'vla-put-Normal         (list secObj (vlax-3d-point 0.0 0.0 1.0)))
  (vl-catch-all-apply 'vla-put-Rotation       (list secObj 0.0))
  (vl-catch-all-apply 'vla-put-XScaleFactor   (list secObj sx))
  (vl-catch-all-apply 'vla-put-YScaleFactor   (list secObj sy))
  (vl-catch-all-apply 'vla-put-ZScaleFactor   (list secObj sz))
  (vl-catch-all-apply 'vla-put-InsertionPoint (list secObj (vlax-3d-point 0.0 0.0 0.0)))
  (vl-catch-all-apply 'vla-TransformBy        (list secObj (stage:basis-to-world-tmatrix p0 newX yAx newZ)))
  T
)

;; Convert a live Section Plane gizmo's world transform into a canonical secSpec for 04_A2D_Section_Engine
(defun stage:xform-to-sec-spec (code secXf spanMax / p0 xAx zAx zx zy zz halfLen tVec p1 p2)
  (setq p0      (cdr (assoc 'p0 secXf))
        xAx     (cdr (assoc 'x-ax secXf))
        zAx     (vnorm (cdr (assoc 'z-ax secXf)))
        zx      (car zAx)
        zy      (cadr zAx)
        zz      (caddr zAx)
        halfLen (* 0.65 (max 50.0 spanMax)))
  (cond
    ;; Aligned with +X or -X
    ((> (abs zx) 0.9995)
      (list (cons 'label code) (cons 'axis 'X) (cons 'coord (car p0)) (cons 'flip (< zx 0.0))
            (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; Aligned with -Y or +Y
    ((> (abs zy) 0.9995)
      (list (cons 'label code) (cons 'axis 'Y) (cons 'coord (cadr p0)) (cons 'flip (> zy 0.0))
            (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; Aligned with +Z or -Z (Horizontal Plan Cut)
    ((> (abs zz) 0.9995)
      (list (cons 'label code) (cons 'axis 'Z) (cons 'coord (caddr p0)) (cons 'flip (< zz 0.0))
            (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; Vertical angled cut (rotated in XY) -> exact CUSTOM 2-point cut (draws angled cutline on TOP!)
    ((< (abs zz) 0.02)
      (setq tVec (vnorm (list zy (- zx) 0.0))
            p1   (v- p0 (v* tVec halfLen))
            p2   (v+ p0 (v* tVec halfLen)))
      (list (cons 'label code) (cons 'axis 'CUSTOM) (cons 'coord 0.0) (cons 'flip nil)
            (cons 'p1 p1) (cons 'p2 p2) (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; General 3D tilted plane -> exact ACIS PLANE cut
    (T
      (list (cons 'label code) (cons 'axis 'PLANE) (cons 'coord 0.0) (cons 'flip nil)
            (cons 'p0 p0) (cons 'vdir zAx))
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: INTERACTIVE STAGING COMMANDS (A2D-STAGE, A2D-STAGE-ADD-SEC, A2D-STAGE-ADD-DET,
;;;            A2D-STAGE-FLIP-SEC, A2D-STAGE-ADD-VIEW, A2D-STAGE-CLEAR)
;;; ----------------------------------------------------------------------------

;; Partition selected 3D entities into assembly jobs (reusing A2D-AUTO loose-solid clustering)
(defun stage:partition-selection (allSelected / blkList looseList vlaObj dwgBase solidsName
                                                jobList clusters cIdx grp grpName)
  (setq blkList nil looseList nil)
  (foreach vlaObj allSelected
    (if (util:live-vla-p vlaObj)
      (if (= (vla-get-ObjectName vlaObj) "AcDbBlockReference")
        (setq blkList   (cons vlaObj blkList))
        (setq looseList (cons vlaObj looseList))
      )
    )
  )
  (setq blkList    (reverse blkList)
        looseList  (reverse looseList)
        dwgBase    (vl-filename-base (getvar "DWGNAME"))
        solidsName (if (and dwgBase (/= dwgBase "")) dwgBase "SOLIDS_ASM")
        jobList    nil)
  (foreach vlaObj blkList
    (setq jobList
      (cons (list 'BLOCK
                  (list vlaObj)
                  (vla-get-EffectiveName vlaObj)
                  (vla-get-Handle vlaObj))
            jobList))
  )
  (setq jobList (reverse jobList))
  (if looseList
    (if (and (= (a2d:cfg-or 'auto-cluster-loose 1) 1) (> (length looseList) 1))
      (progn
        (setq clusters (algo:cluster-loose-solids looseList (a2d:cfg-or 'cluster-gap-ratio 0.35))
              cIdx 1)
        (foreach grp clusters
          (setq grpName (if (= (length clusters) 1) solidsName (strcat solidsName "_ASM" (itoa cIdx))))
          (setq jobList
            (append jobList
              (list (list 'SOLIDS grp grpName (strcat "GRP_" (vla-get-Handle (car grp)))))))
          (setq cIdx (1+ cIdx))
        )
      )
      (setq jobList
        (append jobList
          (list (list 'SOLIDS looseList solidsName (strcat "GRP_" (vla-get-Handle (car looseList)))))))
    )
  )
  jobList
)

;; Delete all staging gizmos for a specific owner handle (or all owners if nil)
(defun stage:clear-owner-gizmos (ownerHandleOrNil / gizmos g cnt)
  (setq gizmos (stage:collect-gizmos ownerHandleOrNil nil)
        cnt    0)
  (foreach g gizmos
    (util:safe-delete (cdr (assoc 'obj g)))
    (setq cnt (1+ cnt))
  )
  cnt
)

;; Helper: Find next sequential number for a gizmo kind on an assembly
(defun stage:next-code-num (ownerHandle kindStr / gizmos maxN g n)
  (setq gizmos (stage:collect-gizmos ownerHandle kindStr)
        maxN   0)
  (foreach g gizmos
    (setq n (stage:parse-code-num (cdr (assoc 'code (cdr (assoc 'meta g))))))
    (if (and (< n 999) (> n maxN)) (setq maxN n))
  )
  (1+ maxN)
)

;; Helper: Find staged assembly (or segregated component) closest to a 3D point
(defun stage:pick-staged-owner-near (pt3dOrNil / gizmos ownersMap g meta own anc bestOwn bestD d item
                                                 liveComps lc cObj cH cMeta cBB cCtr)
  (setq gizmos (stage:collect-gizmos nil nil)
        ownersMap nil)
  (foreach g gizmos
    (setq meta (cdr (assoc 'meta g))
          own  (cdr (assoc 'owner meta)))
    (if (not (assoc own ownersMap))
      (setq ownersMap (cons (cons own meta) ownersMap))
    )
  )
  ;; Also include live segregated components so A2S-ADD-SEC / A2S-ADD-VIEW work directly on them!
  (if (fboundp 'dism:collect-live-components)
    (foreach lc (dism:collect-live-components nil)
      (setq cObj  (cdr (assoc 'obj lc))
            cH    (cdr (assoc 'handle lc))
            cMeta (cdr (assoc 'meta lc)))
      (if (and cH (not (assoc cH ownersMap)) (util:live-vla-p cObj))
        (progn
          (setq cBB  (geom:get-bbox cObj)
                cCtr (if cBB (v* (v+ (car cBB) (cadr cBB)) 0.5) '(0.0 0.0 0.0)))
          (setq ownersMap
            (cons (cons cH (list (cons 'owner       cH)
                                 (cons 'raw-name    (cdr (assoc 'block-name cMeta)))
                                 (cons 'members-csv cH)
                                 (cons 'anchor-3d   cCtr)))
                  ownersMap))
        )
      )
    )
  )
  (cond
    ((null ownersMap) nil)
    ((= (length ownersMap) 1) (car ownersMap))
    ((null pt3dOrNil) (car ownersMap))
    (T
      (setq bestOwn (car ownersMap) bestD 1e30)
      (foreach item ownersMap
        (setq anc (cdr (assoc 'anchor-3d (cdr item)))
              d   (vlen (v- pt3dOrNil anc)))
        (if (< d bestD) (setq bestD d bestOwn item))
      )
      bestOwn
    )
  )
)

;; Auto-seed DBSCAN micro-feature detail frames directly onto staged section planes
(defun stage:seed-kde-details-on-sections (doc mspace secObjs features minP maxP /
                                           detNum sObj secMeta secXf secP0 secX secY secZ
                                           secHW secHH solidFeats spanMax slabTol pts idx
                                           f c proj sDist uOff vOff eps clusters cl
                                           minU maxU minV maxV p cu cv hw hh hit3d)
  (setq solidFeats (vl-remove-if-not (function (lambda (f) (cdr (assoc 'is-solid f)))) features)
        spanMax    (max 10.0 (- (car maxP) (car minP)) (- (cadr maxP) (cadr minP)) (- (caddr maxP) (caddr minP)))
        slabTol    (* 0.16 spanMax)
        detNum     1)
  (foreach sObj secObjs
    (if (util:live-vla-p sObj)
      (progn
        (setq secMeta (stage:read-meta sObj)
              secXf   (stage:read-blk-transform sObj)
              secP0   (cdr (assoc 'p0 secXf))
              secX    (cdr (assoc 'x-ax secXf))
              secY    (cdr (assoc 'y-ax secXf))
              secZ    (cdr (assoc 'z-ax secXf))
              secHW   (cdr (assoc 'base-hw secMeta))
              secHH   (cdr (assoc 'base-hh secMeta))
              pts     nil
              idx     0)
        ;; Collect small/micro solid centers near this section plane
        (foreach f solidFeats
          (if (<= (cdr (assoc 'size f)) (* (a2d:cfg-or 'micro-ratio 0.22) spanMax))
            (progn
              (setq c     (cdr (assoc 'center f))
                    proj  (stage:project-point-to-plane c secP0 secX secY secZ)
                    uOff  (nth 1 proj)
                    vOff  (nth 2 proj)
                    sDist (nth 3 proj))
              (if (<= (abs sDist) slabTol)
                (setq pts (cons (list idx uOff vOff) pts)
                      idx (1+ idx))
              )
            )
          )
        )
        (if (>= (length pts) (a2d:cfg-or 'dbscan-minpts 3))
          (progn
            (setq eps      (max 15.0 (* (a2d:cfg-or 'dbscan-eps-ratio 0.12) (* 2.0 (max secHW secHH))))
                  clusters (math:dbscan-2d-hashed pts eps (a2d:cfg-or 'dbscan-minpts 3)))
            (foreach cl clusters
              (if (<= detNum (a2d:cfg-or 'max-details 3))
                (progn
                  (setq minU 1e30 maxU -1e30 minV 1e30 maxV -1e30)
                  (foreach p cl
                    (setq minU (min minU (cadr p)) maxU (max maxU (cadr p))
                          minV (min minV (caddr p)) maxV (max maxV (caddr p)))
                  )
                  (setq cu    (* 0.5 (+ minU maxU))
                        cv    (* 0.5 (+ minV maxV))
                        hw    (max (* 0.14 (min secHW secHH)) (+ (* 0.5 (- maxU minU)) (* 0.04 spanMax)))
                        hh    (max (* 0.14 (min secHW secHH)) (+ (* 0.5 (- maxV minV)) (* 0.04 spanMax)))
                        hit3d (v+ secP0 (v+ (v* secX cu) (v* secY cv))))
                  (stage:spawn-embedded-detail doc mspace sObj hit3d
                    (stage:fmt-code "D" detNum) hw hh
                    (if (= (strcase (vl-princ-to-string (a2d:cfg-or 'detail-shape "BOX"))) "CIRCLE") 'CIRCLE 'BOX)
                    (a2d:cfg-or 'detail-default-mag 3.0))
                  (setq detNum (1+ detNum))
                )
              )
            )
          )
        )
      )
    )
  )
  (1- detNum)
)

;; Shared staging pipeline for a list of selected 3D VLA objects (used by STEP import,
;; fallback Model Space selection, and A2S-NEW).
(defun stage:stage-vla-selection (doc mspace allSelected /
                                  oldCmd oldOs oldLay jobList seedKw seedMode seedDef
                                  baseViews build-baseline-secs
                                  r2lDlgRes existMtRec existMtPlain existMtPos existMtH r2lPlaced
                                  existCfgRec r2lStackPos jobR2lEntries jobR2lRows jobR2lSettings jobR2lTol
                                  jobAfRes jobAfGen jobAfMerge jobAfBuilt
                                  job entVlaList rawName ownerHandle membersCsv obj
                                  decomp allTemp featData features asmBB minP maxP center3d
                                  vIdx vk sIdx secList secSpec secObjs nDet totalAsms
                                  nestedInfo dismMode dismKw)
  (defun build-baseline-secs (loPt hiPt / rows row ax ratio flip lo hi coord out)
    (setq rows (if (fboundp 'a2d:stage-baseline-sections)
                 (a2d:stage-baseline-sections)
                 '(("X" 0.50 nil) ("Y" 0.50 nil)))
          out  nil)
    (foreach row rows
      (setq ax    (strcase (vl-princ-to-string (nth 0 row)))
            ratio (float (nth 1 row))
            flip  (nth 2 row))
      (cond
        ((= ax "X") (setq lo (car loPt)   hi (car hiPt)))
        ((= ax "Y") (setq lo (cadr loPt)  hi (cadr hiPt)))
        ((= ax "Z") (setq lo (caddr loPt) hi (caddr hiPt)))
        (T          (setq lo nil          hi nil))
      )
      (if (and lo hi)
        (progn
          (setq coord (+ lo (* ratio (- hi lo))))
          (setq out (cons (list (cons 'axis (read ax)) (cons 'coord coord) (cons 'flip flip)) out))
        )
      )
    )
    (if out
      (reverse out)
      (list (list (cons 'axis 'X) (cons 'coord (* 0.5 (+ (car loPt) (car hiPt))))   (cons 'flip nil))
            (list (cons 'axis 'Y) (cons 'coord (* 0.5 (+ (cadr loPt) (cadr hiPt)))) (cons 'flip nil)))
    )
  )
  (setq oldCmd   (getvar "CMDECHO")
        oldOs    (getvar "OSMODE")
        oldLay   (getvar "CLAYER")
        seedMode (if (fboundp 'a2d:stage-seed-mode)    (a2d:stage-seed-mode)    "PROMPT")
        seedDef  (if (fboundp 'a2d:stage-seed-default) (a2d:stage-seed-default) "Baseline"))
  (cond
    ((= seedMode "BASELINE") (setq seedKw "Baseline"))
    ((= seedMode "AUTOKDE")  (setq seedKw "AutoKDE"))
    (T
     (initget "Baseline AutoKDE")
     (setq seedKw (getkword (strcat "\n[A2D-STAGE] Section & Detail seeding [Baseline/AutoKDE] <" seedDef ">: ")))
     (if (or (null seedKw) (= seedKw "")) (setq seedKw seedDef)))
  )

  (setq jobList   (stage:partition-selection allSelected)
        totalAsms 0
        r2lPlaced 0)

  ;; Check if any selected assembly already has an editable R2L MText (for fallback pre-load)
  (setq existMtPlain nil)
  (if (fboundp 'a2d:r2l-find-owner-mtext)
    (foreach job jobList
      (if (and (null existMtPlain)
               (setq existMtRec (a2d:r2l-find-owner-mtext (nth 3 job))))
        (setq existMtPlain (a2d:r2l-read-mtext-plain (cdr (assoc 'obj existMtRec))))
      )
    )
  )

  ;; Prompt RGB-to-Layer input ONCE before mutating drawing (Apply / Skip / Cancel)
  (setq r2lDlgRes
    (cond
      ((fboundp '_R2L:ShowDialogForEnts)
       (_R2L:ShowDialogForEnts 'STAGE existMtPlain nil allSelected))
      ((fboundp '_R2L:ShowDialogEx)
       (_R2L:ShowDialogEx 'STAGE existMtPlain nil))
      (T 'SKIP)
    )
  )

  (if (null r2lDlgRes)
    (princ "\n[A2D-STAGE] Cancelled.")
    (progn
      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (setvar "CTAB"    "Model")
      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
      (draft:ensure-layers doc)

      ;; Ensure A2D-STAGE layer is ON, Thawed, and Unlocked
      (vl-catch-all-apply
        (function (lambda ( / layObj)
          (setq layObj (vla-Item (vla-get-Layers doc) (a2d:layer-name "STAGE")))
          (vla-put-LayerOn layObj :vlax-true)
          (vla-put-Freeze  layObj :vlax-false)
          (vla-put-Lock    layObj :vlax-false))))

      (if (> (length jobList) 1)
        (geom:separate-overlapping-jobs jobList)
      )

      (foreach job jobList
        (setq entVlaList  (nth 1 job)
              rawName     (nth 2 job)
              ownerHandle (nth 3 job)
              membersCsv  (stage:handles-csv entVlaList))

        ;; Capture existing R2L MText pos/height before clearing gizmos (Skip preserves existing MText!)
        (setq existMtRec (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext ownerHandle) nil)
              existMtPos (if existMtRec
                           (util:variant-safearray->list
                             (vl-catch-all-apply 'vla-get-InsertionPoint (list (cdr (assoc 'obj existMtRec)))))
                           nil)
              existMtH   (if existMtRec
                           (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj existMtRec))))
                           nil))
        (if (vl-catch-all-error-p existMtH) (setq existMtH nil))

        ;; If already staged, replace 3D gizmos cleanly (leaves any existing R2L MText intact on Skip)
        (stage:clear-owner-gizmos ownerHandle)

        (setq decomp   (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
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
                  totalAsms (1+ totalAsms))

            ;; 0. Stamp exact 3D staging origin (full transform) on source entities for A2B/A2BR guard
            (stage:stamp-assembly-origin ownerHandle entVlaList center3d)

            ;; 1. Place Baseline Elevation Arrows from Config/A2D_Stage.lsp (E01..E07)
            (setq vIdx      1
                  baseViews (if (fboundp 'a2d:stage-baseline-views)
                              (a2d:stage-baseline-views)
                              '("FRONT" "TOP" "RIGHT" "LEFT" "BACK" "BOTTOM" "ISO")))
            (foreach vk baseViews
              (stage:spawn-view-arrow doc mspace ownerHandle rawName membersCsv
                minP maxP center3d (stage:fmt-code "E" vIdx) vk nil)
              (setq vIdx (1+ vIdx))
            )

            ;; 2. Place Section Planes (S01, S02...)
            (setq secList
              (if (= seedKw "AutoKDE")
                (progn
                  (setq secList (algo:detect-sections features minP maxP))
                  (if (null secList)
                    (build-baseline-secs minP maxP)
                    secList
                  )
                )
                ;; Baseline section cuts from Config/A2D_Stage.lsp (normalized bbox ratio 0.0..1.0)
                (build-baseline-secs minP maxP)
              )
            )
            (setq sIdx 1 secObjs nil)
            (foreach secSpec secList
              (setq secObjs
                (cons (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                        minP maxP center3d (stage:fmt-code "S" sIdx) secSpec (1- sIdx))
                      secObjs))
              (setq sIdx (1+ sIdx))
            )
            (setq secObjs (reverse secObjs))

            ;; 3. Optional AutoKDE embedded detail frames on those section planes
            (setq nDet 0)
            (if (= seedKw "AutoKDE")
              (setq nDet (stage:seed-kde-details-on-sections doc mspace secObjs features minP maxP))
            )

            ;; 4. Always place (or preserve existing) editable Assembly Drawing Settings card (top-right)
            (setq existCfgRec (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext ownerHandle) nil))
            (if (and (null existCfgRec) (fboundp 'a2d:cfg-spawn-mtext))
              (a2d:cfg-spawn-mtext doc mspace ownerHandle rawName membersCsv
                minP maxP center3d *A2D-CFG* nil nil)
            )

            ;; 5. Place editable RGB-to-Layer MText card stacked directly below Assembly Settings (if Apply)
            (setq jobR2lRows nil)
            (if (and (listp r2lDlgRes) (fboundp 'a2d:r2l-spawn-mtext))
              (progn
                (setq jobR2lRows     (nth 0 r2lDlgRes)
                      jobR2lEntries  (nth 5 r2lDlgRes)
                      jobR2lSettings (nth 6 r2lDlgRes)
                      jobR2lTol      (if (fboundp '_R2L:SettingGet)
                                       (_R2L:SettingGet jobR2lSettings "RGB_TOLERANCE" 0)
                                       0))
                (if (and (fboundp '_R2L:SettingGet)
                         (_R2L:SettingGet jobR2lSettings "AUTO_FILL_MISSING" nil)
                         (fboundp '_R2L:RunAutoFillScan)
                         entVlaList)
                  (progn
                    (setq jobAfRes (_R2L:RunAutoFillScan
                                     doc entVlaList (nth 1 r2lDlgRes) jobR2lRows
                                     (mapcar '(lambda (r) (strcase (nth 0 r))) jobR2lRows)
                                     T T T jobR2lTol)
                          jobAfGen (nth 0 jobAfRes))
                    (if jobAfGen
                      (progn
                        (setq jobR2lEntries (_R2L:AppendRowsToEntries jobR2lEntries jobAfGen)
                              jobAfMerge    (if (and (numberp jobR2lTol) (> jobR2lTol 0) (fboundp '_R2L:MergeEntriesByTolerance))
                                              (_R2L:MergeEntriesByTolerance jobR2lEntries jobR2lTol)
                                              (list jobR2lEntries 0))
                              jobR2lEntries (nth 0 jobAfMerge)
                              jobAfBuilt    (_R2L:BuildTables jobR2lEntries)
                              jobR2lRows    (nth 0 jobAfBuilt))
                      )
                    )
                  )
                )
                (setq r2lStackPos
                  (cond
                    (existMtPos existMtPos)
                    ((fboundp 'a2d:cfg-next-stack-point) (a2d:cfg-next-stack-point ownerHandle minP maxP))
                    (T nil)
                  )
                )
                (a2d:r2l-spawn-mtext doc mspace ownerHandle rawName membersCsv
                  minP maxP center3d jobR2lEntries jobR2lSettings r2lStackPos existMtH)
                (setq r2lPlaced (1+ r2lPlaced))
              )
            )

            (princ (strcat "\n[A2D-STAGE] Staged [" rawName "]: 7 Elevations (E01-E07), "
                           (itoa (length secObjs)) " Section(s)"
                           (if (> nDet 0) (strcat ", " (itoa nDet) " Embedded Detail(s)") "")
                           ", CFG MText" (if existCfgRec " (preserved)" "")
                           (cond
                             ((listp r2lDlgRes)
                              (strcat ", R2L MText (" (itoa (length jobR2lRows)) " layers)"))
                             (existMtRec ", R2L MText (preserved)")
                             (T ""))
                           "."))

            ;; 6. Register Master Assembly into A2D_MASTER_SCHEMA & check for nested blocks
            (if (fboundp 'cache:sync-assembly-record)
              (cache:sync-assembly-record doc ownerHandle rawName membersCsv nil nil nil nil nil nil nil nil)
            )
            (if (and (fboundp 'dism:has-nested-blocks-p)
                     (setq nestedInfo (dism:has-nested-blocks-p doc entVlaList)))
              (progn
                (setq dismMode (strcase (vl-princ-to-string
                                          (if (fboundp 'a2d:stage-dismantle-cfg)
                                            (a2d:stage-dismantle-cfg 'dismantle-on-stage "PROMPT")
                                            "PROMPT"))))
                (cond
                  ((= dismMode "AUTO")
                    (if (fboundp 'dism:run-for-master)
                      (dism:run-for-master doc mspace ownerHandle rawName membersCsv nil nil)
                    )
                  )
                  ((= dismMode "PROMPT")
                    (initget "Yes No")
                    (setq dismKw (getkword
                                   (strcat "\n[A2D-STAGE] Found " (itoa (nth 0 nestedInfo))
                                           " unique nested block(s) (" (itoa (nth 1 nestedInfo))
                                           " inst) in [" rawName
                                           "]. Dismantle & segregate now? [Yes/No] <No>: ")))
                    (if (and (= dismKw "Yes") (fboundp 'dism:run-for-master))
                      (dism:run-for-master doc mspace ownerHandle rawName membersCsv nil nil)
                      (princ "\n  Tip: Run A2DIS (A2D-DISMANTLE) anytime before A2B to segregate nested blocks.")
                    )
                  )
                  (T
                    (princ (strcat "\n  [A2D-STAGE] " (itoa (nth 0 nestedInfo))
                                   " nested block(s) detected — run A2DIS before A2B to dismantle & segregate."))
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
      (princ (strcat "\n[A2D-STAGE OK] " (itoa totalAsms)
                     " assembly(s) staged on layer A2D-STAGE."
                     "\n  Edit freely: MOVE / ROTATE / COPY / ERASE / SCALE (double-click CFG, R2L or COMPONENTS MText to edit)"
                     "\n  1-Click helpers: A2DIS (Dismantle) | A2DIS-GIZ | A2INFO (Cache) | A2S (Replace STEP) | A2S-SYNC | A2S-ADD-SEC | A2S-ADD-DET | A2S-SET-ORIGIN | A2B"))
    )
  )
)

;; Import a brand-new STEP / 3D CAD file, prompt for insertion point (Enter = 0,0,0),
;; and immediately stage it through the full A2S pipeline.
(defun stage:import-and-stage-new-step (doc mspace filePath /
                                        insPtUcs insPtWcs res newHandle blkName fileName syncedStr
                                        nestedCnt en blkObj)
  (if (not (fboundp 'CadSetup:StepImportOrReplace))
    (progn
      (princ "\n[A2S-STEP ERR] DotNet_StepLink is not loaded. Run DNB (DOTNET-BUILD) or reload Autorun.lsp.")
      nil
    )
    (progn
      (setvar "CTAB" "Model")
      (setq insPtUcs (getpoint "\n[A2S-STEP] Specify insertion point <0,0,0>: ")
            insPtWcs (if insPtUcs (trans insPtUcs 1 0) '(0.0 0.0 0.0)))
      (a2d:undo-start doc)
      (if (fboundp 'sc:sync-cli-setting) (sc:sync-cli-setting))
      (setq res (vl-catch-all-apply 'CadSetup:StepImportOrReplace (list filePath nil insPtWcs)))
      (a2d:undo-end doc)
      (if (or (vl-catch-all-error-p res) (not (listp res)) (/= (car res) "OK"))
        (progn
          (princ (strcat "\n[A2S-STEP ERR] "
                         (cond
                           ((vl-catch-all-error-p res) (vl-catch-all-error-message res))
                           ((and (listp res) (cadr res)) (vl-princ-to-string (cadr res)))
                           (T "Failed to import STEP file."))))
          nil
        )
        (progn
          (setq newHandle (nth 1 res)
                blkName   (nth 2 res)
                fileName  (nth 3 res)
                syncedStr (nth 4 res)
                nestedCnt (nth 6 res)
                en        (handent newHandle)
                blkObj    (if en (vl-catch-all-apply 'vlax-ename->vla-object (list en)) nil))
          (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
          (princ (strcat "\n[A2S-STEP OK] Imported \"" fileName "\" as block [" blkName
                         "] (Synced: " syncedStr
                         (if (> nestedCnt 0) (strcat ", " (itoa nestedCnt) " shared nested block(s) updated") "")
                         ")."))
          (if (util:live-vla-p blkObj)
            (stage:stage-vla-selection doc mspace (list blkObj))
            (princ "\n[A2S-STEP ERR] Imported block handle could not be resolved.")
          )
          T
        )
      )
    )
  )
)

(princ)
