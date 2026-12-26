;;; ============================================================================
;;; 09_SCA2D_Annotation_Tables.lsp - Exact Scene Dims/MLeaders, Symbols & BOM
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Styled Dimensions, View Titles, Cutlines & Real-QTY BOM
;;; Commands : SC2D-DIM, SC2D-LEAD, SC2D-BOM
;;; Fixes    :
;;;   - Zero undefined stringp calls (uses (= (type x) 'STR) everywhere!)
;;;   - Marks SolidCraft drawing.scene boxes (fixed . T) so auto-dims route cleanly
;;;   - Applies DIM_STYLE (ARCH_TICK | ISO_ARROW) & TEXT_HEIGHT to every dimension
;;;   - Places crisp 1:1 View Titles, Section Cutlines & Detail Callouts on views
;;;   - Real BOM QTY from CadSetup:ScA2dReadBom + Card 5 [xN] fallback (never "1"!)
;;;   - Tags all generated annotations/tables with SCA2D_VIEW_TAG for clean rebuilds
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DIMENSION STYLE & MLEADER HELPERS
;;; ----------------------------------------------------------------------------

(defun scanno:style-dim-obj (dimObj scaleVal / uScale txtH dStyle)
  (if (sca2d:live-vla-p dimObj)
    (progn
      (setq uScale (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio scaleVal)))
            txtH   (max 1.5 (float (if (numberp (sca2d:cfg 'text-height)) (sca2d:cfg 'text-height) 3.5)))
            dStyle (strcase (vl-princ-to-string (if (sca2d:cfg 'dim-style) (sca2d:cfg 'dim-style) "ARCH_TICK"))))
      (vl-catch-all-apply 'vla-put-TextHeight        (list dimObj (* txtH uScale)))
      (vl-catch-all-apply 'vla-put-ArrowheadSize     (list dimObj (* (* 0.72 txtH) uScale)))
      (vl-catch-all-apply 'vla-put-ExtensionLineExtend (list dimObj (* (* 0.55 txtH) uScale)))
      (vl-catch-all-apply 'vla-put-ExtensionLineOffset (list dimObj (* (* 0.45 txtH) uScale)))
      (vl-catch-all-apply 'vla-put-TextGap           (list dimObj (* (* 0.35 txtH) uScale)))
      (vl-catch-all-apply 'vla-put-PrimaryUnitsPrecision (list dimObj 0))
      (if (= dStyle "ARCH_TICK")
        (progn
          (vl-catch-all-apply 'vla-put-Arrowhead1Type (list dimObj acArrowArchTick))
          (vl-catch-all-apply 'vla-put-Arrowhead2Type (list dimObj acArrowArchTick))
        )
        (progn
          (vl-catch-all-apply 'vla-put-Arrowhead1Type (list dimObj acArrowDefault))
          (vl-catch-all-apply 'vla-put-Arrowhead2Type (list dimObj acArrowDefault))
        )
      )
    )
  )
)

(defun scanno:place-mleader (mspace pt1 pt2 txtStr txtH layName ownerHandle viewCode /
                             sa mlObj lnObj mtObj)
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 5)))
  (vlax-safearray-fill sa
    (list (float (car pt1)) (float (cadr pt1)) 0.0
          (float (car pt2)) (float (cadr pt2)) 0.0))
  (setq mlObj (vl-catch-all-apply 'vla-AddMLeader (list mspace sa 0)))
  (if (sca2d:live-vla-p mlObj)
    (progn
      (vl-catch-all-apply 'vla-put-TextString (list mlObj txtStr))
      (vl-catch-all-apply 'vla-put-TextHeight (list mlObj (max 1.5 (float txtH))))
      (vl-catch-all-apply 'vla-put-Layer      (list mlObj layName))
      (if ownerHandle (scproj:tag-view-entity mlObj ownerHandle viewCode "LEADER"))
      mlObj
    )
    ;; Safe Line + MText fallback (accoreconsole-safe)
    (progn
      (setq lnObj (vl-catch-all-apply 'vla-AddLine
                    (list mspace (vlax-3d-point (car pt1) (cadr pt1) 0.0)
                                 (vlax-3d-point (car pt2) (cadr pt2) 0.0)))
            mtObj (vl-catch-all-apply 'vla-AddMText
                    (list mspace (vlax-3d-point (car pt2) (cadr pt2) 0.0) 0.0 txtStr)))
      (if (sca2d:live-vla-p lnObj)
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list lnObj layName))
          (if ownerHandle (scproj:tag-view-entity lnObj ownerHandle viewCode "LEADER"))
        )
      )
      (if (sca2d:live-vla-p mtObj)
        (progn
          (vl-catch-all-apply 'vla-put-Height (list mtObj (max 1.5 (float txtH))))
          (vl-catch-all-apply 'vla-put-Layer  (list mtObj layName))
          (if ownerHandle (scproj:tag-view-entity mtObj ownerHandle viewCode "LEADER"))
        )
      )
      mtObj
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: EXACT drawing.scene NATIVE DIMENSIONS & MLEADERS (FIXED OBSTACLES!)
;;; ----------------------------------------------------------------------------

(defun scanno:place-scene-annotations-ex (doc mspace bundlePath drawingId sheetId viewScale
                                          viewSheetCtr msViewCtr dimSource noteSource
                                          viewScId ownerHandle viewCode msViewW msViewH /
                                          dimLay ledrLay uScale txtH anchors item kind tips txtPt txtStr
                                          p1 p2 dimObj fixedBoxes placedDims placedNotes)
  (setq dimLay      (sca2d:ensure-layer doc "DIM"  20  T)
        ledrLay     (sca2d:ensure-layer doc "LEDR" 252 T)
        uScale      (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio viewScale)))
        txtH        (* (max 1.5 (float (if (numberp (sca2d:cfg 'text-height)) (sca2d:cfg 'text-height) 3.5))) uScale)
        fixedBoxes  nil
        placedDims  0
        placedNotes 0)
  (if (and bundlePath (= (type bundlePath) 'STR) (findfile bundlePath)
           (fboundp 'CadSetup:ScA2dReadSceneAnchors))
    (progn
      (setq anchors (vl-catch-all-apply 'CadSetup:ScA2dReadSceneAnchors
                      (list bundlePath
                            (if drawingId drawingId "")
                            (if sheetId sheetId "")
                            (scmath:parse-scale-ratio viewScale)
                            (float (car viewSheetCtr)) (float (cadr viewSheetCtr))
                            (float (car msViewCtr))    (float (cadr msViewCtr))
                            (if viewScId viewScId "")
                            (if (numberp msViewW) (float msViewW) 0.0)
                            (if (numberp msViewH) (float msViewH) 0.0))))
      (if (and (not (vl-catch-all-error-p anchors)) (listp anchors))
        (foreach item anchors
          (if (and (listp item) (>= (length item) 5))
            (progn
              (setq kind   (strcase (vl-princ-to-string (nth 0 item)))
                    tips   (nth 2 item)
                    txtPt  (nth 3 item)
                    txtStr (nth 4 item))
              (cond
                ;; Native AutoCAD Aligned Dimension from exact drawing.scene arrow tips
                ((and (= kind "DIMENSION")
                      (member (strcase dimSource) '("SC+AUTO" "SC_ONLY"))
                      (listp tips) (>= (length tips) 2))
                 (setq p1 (nth 0 tips) p2 (nth 1 tips))
                 (if (> (scmath:vdist2d p1 p2) 1e-3)
                   (progn
                     (setq dimObj
                       (vl-catch-all-apply 'vla-AddDimAligned
                         (list mspace
                               (vlax-3d-point (car p1) (cadr p1) 0.0)
                               (vlax-3d-point (car p2) (cadr p2) 0.0)
                               (vlax-3d-point (car txtPt) (cadr txtPt) 0.0))))
                     (if (sca2d:live-vla-p dimObj)
                       (progn
                         (vl-catch-all-apply 'vla-put-Layer (list dimObj dimLay))
                         (scanno:style-dim-obj dimObj viewScale)
                         (if ownerHandle (scproj:tag-view-entity dimObj ownerHandle viewCode "SCDIM"))
                         (setq placedDims (1+ placedDims)
                               fixedBoxes (cons (list (cons 'id (strcat "SCDIM_" (itoa placedDims)))
                                                      (cons 'cx (float (car txtPt)))
                                                      (cons 'cy (float (cadr txtPt)))
                                                      (cons 'hw (* 12.0 uScale))
                                                      (cons 'hh (* 4.0 uScale))
                                                      (cons 'fixed T))
                                                fixedBoxes))
                       )
                     )
                   )
                 )
                )
                ;; Native MLeader / Callout Note from exact drawing.scene note anchor
                ((and (= kind "NOTE")
                      (member (strcase noteSource) '("SC+AUTO" "SC_ONLY"))
                      (= (type txtStr) 'STR) (> (strlen txtStr) 0))
                 (setq p1 (if (and (listp tips) (car tips)) (car tips) txtPt))
                 (scanno:place-mleader mspace p1 txtPt txtStr txtH ledrLay ownerHandle viewCode)
                 (setq placedNotes (1+ placedNotes)
                       fixedBoxes  (cons (list (cons 'id (strcat "SCNOTE_" (itoa placedNotes)))
                                               (cons 'cx (float (car txtPt)))
                                               (cons 'cy (float (cadr txtPt)))
                                               (cons 'hw (* 18.0 uScale))
                                               (cons 'hh (* 5.5 uScale))
                                               (cons 'fixed T))
                                         fixedBoxes))
                )
              )
            )
          )
        )
      )
    )
  )
  (list placedDims placedNotes (reverse fixedBoxes))
)

;; Backward-compatible 10-arg wrapper
(defun scanno:place-scene-annotations (doc mspace bundlePath drawingId sheetId viewScale
                                       viewSheetCtr msViewCtr dimSource noteSource)
  (scanno:place-scene-annotations-ex doc mspace bundlePath drawingId sheetId viewScale
                                     viewSheetCtr msViewCtr dimSource noteSource nil nil nil 0.0 0.0)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: STYLED AUTO-DIMENSIONS, VIEW TITLES, CUTLINES & DETAIL CALLOUTS
;;; ----------------------------------------------------------------------------

(defun scanno:place-auto-overall-dims-ex (doc mspace minP maxP scaleVal fixedObstacles
                                          ownerHandle viewCode /
                                          dimLay uScale off1 dimBoxes resBoxes b1 b2 pBL pBR pTR d1 d2 cnt)
  (setq dimLay   (sca2d:ensure-layer doc "DIM" 20 T)
        uScale   (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio scaleVal)))
        off1     (* 14.0 uScale)
        pBL      (list (float (car minP)) (float (cadr minP)) 0.0)
        pBR      (list (float (car maxP)) (float (cadr minP)) 0.0)
        pTR      (list (float (car maxP)) (float (cadr maxP)) 0.0)
        cnt      0
        dimBoxes (append
                   fixedObstacles
                   (list
                     (list (cons 'id "AUTO_H")
                           (cons 'cx (* 0.5 (+ (car pBL) (car pBR))))
                           (cons 'cy (- (cadr pBL) off1))
                           (cons 'hw (* 14.0 uScale)) (cons 'hh (* 4.5 uScale)))
                     (list (cons 'id "AUTO_V")
                           (cons 'cx (+ (car pBR) off1))
                           (cons 'cy (* 0.5 (+ (cadr pBR) (cadr pTR))))
                           (cons 'hw (* 14.0 uScale)) (cons 'hh (* 4.5 uScale))))))
  (if (= (sca2d:cfg 'anti-collision) 1)
    (setq resBoxes (car (scmath:resolve-2d-collisions dimBoxes (* 3.5 uScale) 30)))
    (setq resBoxes dimBoxes)
  )
  (setq b1 (car (vl-remove-if-not '(lambda (x) (= (cdr (assoc 'id x)) "AUTO_H")) resBoxes))
        b2 (car (vl-remove-if-not '(lambda (x) (= (cdr (assoc 'id x)) "AUTO_V")) resBoxes)))
  (if (and b1 (> (- (car pBR) (car pBL)) 1e-3))
    (progn
      (setq d1 (vl-catch-all-apply 'vla-AddDimAligned
                 (list mspace (vlax-3d-point (car pBL) (cadr pBL) 0.0)
                              (vlax-3d-point (car pBR) (cadr pBR) 0.0)
                              (vlax-3d-point (cdr (assoc 'cx b1)) (cdr (assoc 'cy b1)) 0.0))))
      (if (sca2d:live-vla-p d1)
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list d1 dimLay))
          (scanno:style-dim-obj d1 scaleVal)
          (if ownerHandle (scproj:tag-view-entity d1 ownerHandle viewCode "AUTODIM"))
          (setq cnt (1+ cnt))
        )
      )
    )
  )
  (if (and b2 (> (- (cadr pTR) (cadr pBR)) 1e-3))
    (progn
      (setq d2 (vl-catch-all-apply 'vla-AddDimAligned
                 (list mspace (vlax-3d-point (car pBR) (cadr pBR) 0.0)
                              (vlax-3d-point (car pTR) (cadr pTR) 0.0)
                              (vlax-3d-point (cdr (assoc 'cx b2)) (cdr (assoc 'cy b2)) 0.0))))
      (if (sca2d:live-vla-p d2)
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list d2 dimLay))
          (scanno:style-dim-obj d2 scaleVal)
          (if ownerHandle (scproj:tag-view-entity d2 ownerHandle viewCode "AUTODIM"))
          (setq cnt (1+ cnt))
        )
      )
    )
  )
  cnt
)

(defun scanno:place-auto-overall-dims (doc mspace minP maxP scaleVal fixedObstacles)
  (scanno:place-auto-overall-dims-ex doc mspace minP maxP scaleVal fixedObstacles nil nil)
)

;; Crisp Architectural 1:1 View Title Symbol below each projected view
;; Dynamic Clearance Stack: geometry -> dims (14*uS) -> cutline bubbles (24*uS) -> view title (38*uS)!
(defun scanno:place-view-title (doc mspace msCenter vw vh code labelStr scaleStr ownerHandle /
                                annoLay uScale txtH rad baseY leftX barLen titleTxt circ tCode tTitle tScale ln obj)
  (setq annoLay  (sca2d:ensure-layer doc "ANNO" 2 T)
        uScale   (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio scaleStr)))
        txtH     (* (max 2.5 (float (if (numberp (sca2d:cfg 'text-height)) (sca2d:cfg 'text-height) 3.5))) uScale)
        rad      (* 1.45 txtH)
        baseY    (- (float (cadr msCenter)) (* 0.5 (float vh)) (* 38.0 uScale))
        leftX    (- (float (car msCenter)) (* 0.50 (float vw)))
        titleTxt (strcase (if (and labelStr (/= labelStr "")) labelStr code))
        barLen   (max (* 0.78 (float vw)) (* (+ (strlen titleTxt) 3) txtH 0.90)))

  (setq circ (vla-AddCircle mspace (vlax-3d-point (+ leftX rad) baseY 0.0) rad))
  (vl-catch-all-apply 'vla-put-Layer (list circ annoLay))

  (setq tCode (vla-AddText mspace (strcase code)
                (vlax-3d-point (+ leftX (* 0.32 rad)) (- baseY (* 0.36 txtH)) 0.0)
                (* 0.82 txtH)))
  (vl-catch-all-apply 'vla-put-Layer (list tCode annoLay))

  (setq ln (vla-AddLine mspace
             (vlax-3d-point (+ leftX (* 2.0 rad)) baseY 0.0)
             (vlax-3d-point (+ leftX (* 2.0 rad) barLen) baseY 0.0)))
  (vl-catch-all-apply 'vla-put-Layer (list ln annoLay))

  (setq tTitle (vla-AddText mspace titleTxt
                 (vlax-3d-point (+ leftX (* 2.45 rad)) (+ baseY (* 0.30 txtH)) 0.0)
                 (* 1.02 txtH)))
  (vl-catch-all-apply 'vla-put-Layer (list tTitle annoLay))

  (setq tScale (vla-AddText mspace (strcat "SCALE " (if (and scaleStr (/= scaleStr "")) scaleStr "1:50"))
                 (vlax-3d-point (+ leftX (* 2.45 rad)) (- baseY (* 1.15 txtH)) 0.0)
                 (* 0.78 txtH)))
  (vl-catch-all-apply 'vla-put-Layer (list tScale annoLay))

  (if ownerHandle
    (foreach obj (list circ tCode ln tTitle tScale)
      (scproj:tag-view-entity obj ownerHandle code "TITLE")
    )
  )
  T
)

;; Draw Section Cutting Plane Line & Callout Bubbles across Parent View
;; Respects Dynamic Clearance Stack: bottom cutline bubble stays cleanly ABOVE the 38*uScale view title!
(defun scanno:place-section-cutline (doc mspace parentCenter parentOrigin3d parentBasis
                                     parentShiftX parentShiftY parentW parentH
                                     secP0 secVdir secCode scaleStr ownerHandle /
                                     cutLay annoLay pZ n2d len2d t2d p2d cx cy halfAlong ext
                                     p1 p2 uScale rad ln c1 c2 t1 t2 obj)
  (setq pZ    (caddr parentBasis)
        len2d (abs (scmath:vdot secVdir pZ)))
  (if (< len2d 0.25)
    (progn
      (setq cutLay    (sca2d:ensure-layer doc "CUTLINE" 1 T)
            annoLay   (sca2d:ensure-layer doc "ANNO" 2 T)
            n2d       (list (scmath:vdot secVdir (car parentBasis))
                            (scmath:vdot secVdir (cadr parentBasis)))
            len2d     (max 1e-6 (sqrt (+ (* (car n2d) (car n2d)) (* (cadr n2d) (cadr n2d)))))
            n2d       (list (/ (car n2d) len2d) (/ (cadr n2d) len2d))
            t2d       (list (- (cadr n2d)) (car n2d))
            p2d       (scmath:project-pt-2d secP0 parentOrigin3d parentBasis)
            cx        (+ (float (car parentCenter))  (- (car p2d)  (float parentShiftX)))
            cy        (+ (float (cadr parentCenter)) (- (cadr p2d) (float parentShiftY)))
            uScale    (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio scaleStr)))
            rad       (* 4.2 uScale)
            halfAlong (+ (* 0.5 (float parentW) (abs (car t2d)))
                         (* 0.5 (float parentH) (abs (cadr t2d))))
            ;; Place cutline bubbles strictly at +24*uScale past geometry (clear of 14*uScale dims AND 38*uScale title!)
            ext       (+ halfAlong (* 24.0 uScale))
            p1        (list (- cx (* ext (car t2d))) (- cy (* ext (cadr t2d))) 0.0)
            p2        (list (+ cx (* ext (car t2d))) (+ cy (* ext (cadr t2d))) 0.0))

      (setq ln (vla-AddLine mspace (vlax-3d-point (car p1) (cadr p1) 0.0)
                                   (vlax-3d-point (car p2) (cadr p2) 0.0)))
      (vl-catch-all-apply 'vla-put-Layer (list ln cutLay))
      (vl-catch-all-apply 'vla-put-LinetypeScale (list ln (* 0.75 uScale)))

      (setq c1 (vla-AddCircle mspace (vlax-3d-point (car p1) (cadr p1) 0.0) rad)
            c2 (vla-AddCircle mspace (vlax-3d-point (car p2) (cadr p2) 0.0) rad)
            t1 (vla-AddText mspace (strcase secCode)
                 (vlax-3d-point (- (car p1) (* 0.55 rad)) (- (cadr p1) (* 0.35 rad)) 0.0) (* 0.65 rad))
            t2 (vla-AddText mspace (strcase secCode)
                 (vlax-3d-point (- (car p2) (* 0.55 rad)) (- (cadr p2) (* 0.35 rad)) 0.0) (* 0.65 rad)))
      (foreach obj (list c1 c2) (vl-catch-all-apply 'vla-put-Layer (list obj cutLay)))
      (foreach obj (list t1 t2) (vl-catch-all-apply 'vla-put-Layer (list obj annoLay)))
      (if ownerHandle
        (foreach obj (list ln c1 c2 t1 t2)
          (scproj:tag-view-entity obj ownerHandle secCode "CUTLINE")
        )
      )
      T
    )
    nil
  )
)

;; Draw Movable & Labeled 2D Detail Callout Ring/Box directly on Parent View at cropCenter!
;; Tagged DETAIL_CALLOUT so moving/resizing the circle on parent view + S2B re-crops that detail!
(defun scanno:place-detail-callout (doc mspace cropCenter hw hh isCircleP detCode parentScaleStr ownerHandle /
                                    detLay annoLay rad sa pl circ uScale ldrP1 ldrP2 bRad bCirc txt obj)
  (setq detLay  (sca2d:ensure-layer doc "DETAIL" 4 T)
        annoLay (sca2d:ensure-layer doc "ANNO" 2 T)
        rad     (max (float hw) (float hh))
        uScale  (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio parentScaleStr)))
        bRad    (max (* 3.2 uScale) (* 0.35 rad)))
  (if isCircleP
    (progn
      (setq circ (vla-AddCircle mspace (vlax-3d-point (car cropCenter) (cadr cropCenter) 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ detLay))
      (if ownerHandle (scproj:tag-view-entity circ ownerHandle detCode "DETAIL_CALLOUT"))
    )
    (progn
      (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
      (vlax-safearray-fill sa
        (list (- (car cropCenter) hw) (- (cadr cropCenter) hh)
              (+ (car cropCenter) hw) (- (cadr cropCenter) hh)
              (+ (car cropCenter) hw) (+ (cadr cropCenter) hh)
              (- (car cropCenter) hw) (+ (cadr cropCenter) hh)))
      (setq pl (vla-AddLightweightPolyline mspace sa))
      (vla-put-Closed pl :vlax-true)
      (vl-catch-all-apply 'vla-put-Layer (list pl detLay))
      (if ownerHandle (scproj:tag-view-entity pl ownerHandle detCode "DETAIL_CALLOUT"))
    )
  )
  ;; Crisp callout leader + labeled badge circle outside perimeter
  (setq ldrP1 (list (+ (car cropCenter) (* 0.707 rad)) (+ (cadr cropCenter) (* 0.707 rad)) 0.0)
        ldrP2 (list (+ (car ldrP1) (* 6.0 uScale))     (+ (cadr ldrP1) (* 6.0 uScale))     0.0)
        obj   (vla-AddLine mspace (vlax-3d-point (car ldrP1) (cadr ldrP1) 0.0)
                                  (vlax-3d-point (car ldrP2) (cadr ldrP2) 0.0))
        bCirc (vla-AddCircle mspace (vlax-3d-point (+ (car ldrP2) bRad) (cadr ldrP2) 0.0) bRad)
        txt   (vla-AddText mspace (strcase detCode)
                (vlax-3d-point (+ (car ldrP2) (* 0.35 bRad)) (- (cadr ldrP2) (* 0.38 bRad)) 0.0)
                (* 0.72 bRad)))
  (vl-catch-all-apply 'vla-put-Layer (list obj   detLay))
  (vl-catch-all-apply 'vla-put-Layer (list bCirc annoLay))
  (vl-catch-all-apply 'vla-put-Layer (list txt   annoLay))
  (if ownerHandle
    (foreach obj (list obj bCirc txt)
      (scproj:tag-view-entity obj ownerHandle detCode "DETAIL_CALLOUT_LBL")
    )
  )
  T
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: CARD 5-FILTERED NATIVE AcDbTable REAL-QTY BOM & REVISION TABLES
;;; ----------------------------------------------------------------------------

(defun scanno:filter-bom-by-tree (rawBomRows effTreeRows / excluded row cn mode vis out bDef)
  (setq excluded nil out nil)
  (foreach row effTreeRows
    (setq cn   (strcase (vl-princ-to-string (cdr (assoc 'comp-name row))))
          mode (strcase (vl-princ-to-string (cdr (assoc 'eff-mode row))))
          vis  (strcase (vl-princ-to-string (cdr (assoc 'eff-vis row)))))
    (if (or (= mode "DISABLE") (= vis "OFF"))
      (setq excluded (cons cn excluded))
    )
  )
  (foreach row rawBomRows
    (setq bDef (strcase (vl-princ-to-string (nth 1 row))))
    (if (not (member bDef excluded))
      (setq out (cons row out))
    )
  )
  (reverse out)
)

;; Build native AcDbTable BOM schedule:
;;   1) Primary: Real SolidCraft BOM rows via CadSetup:ScA2dReadBom (filtered by Card 5!)
;;   2) Fallback: Card 5 grouped tree using REAL [xN] instance counts (never hardcoded "1"!)
(defun scanno:build-bom-table-ex (doc insPt txtH effTreeRows bundlePath ownerHandle /
                                  annoLay headers rows bomRes rawBom filtered idx r mode vis cn cnt mat tblH tblObj)
  (setq annoLay (sca2d:ensure-layer doc "ANNO" 2 T)
        rows    nil)

  ;; 1. Try real SolidCraft BOM from .sca2d.json first
  (if (and bundlePath (= (type bundlePath) 'STR) (findfile bundlePath)
           (fboundp 'CadSetup:ScA2dReadBom))
    (progn
      (setq bomRes (vl-catch-all-apply 'CadSetup:ScA2dReadBom (list bundlePath)))
      (if (and (not (vl-catch-all-error-p bomRes)) (listp bomRes) (= (car bomRes) "OK") (listp (cadr bomRes)))
        (progn
          (setq rawBom   (cadr bomRes)
                filtered (scanno:filter-bom-by-tree rawBom effTreeRows)
                headers  '("ITEM" "COMPONENT" "QTY" "MATERIAL" "FINISH" "DIMS (MM)")
                rows     filtered)
        )
      )
    )
  )

  ;; 2. Fallback: Card 5 grouped tree with REAL instance counts ([xN])!
  (if (null rows)
    (progn
      (setq headers '("ITEM" "COMPONENT" "QTY" "MODE" "MATERIAL / LAYER")
            idx     1)
      (foreach r effTreeRows
        (setq mode (strcase (vl-princ-to-string (cdr (assoc 'eff-mode r))))
              vis  (strcase (vl-princ-to-string (cdr (assoc 'eff-vis r)))))
        (if (and (/= (cdr (assoc 'path r)) "0")
                 (/= mode "DISABLE")
                 (/= vis "OFF"))
          (progn
            (setq cn  (cdr (assoc 'comp-name r))
                  mat (vl-princ-to-string (cdr (assoc 'mat-ovr r)))
                  cnt (itoa (max 1 (if (numberp (cdr (assoc 'inst-count r)))
                                     (fix (cdr (assoc 'inst-count r)))
                                     (sca2d:tree-parse-count (cdr (assoc 'node-tree r))))))
                  rows (cons (list (itoa idx) cn cnt mode (if (= mat "-") "As Model" mat)) rows)
                  idx  (1+ idx))
          )
        )
      )
      (setq rows (reverse rows))
    )
  )

  (if (and rows (fboundp 'CadSetup:ScA2dBuildTable))
    (progn
      (setq tblH (CadSetup:ScA2dBuildTable "PARTS LIST (BOM) - CARD 5 FILTERED" insPt txtH annoLay headers rows))
      (if (and tblH ownerHandle (handent tblH)
               (sca2d:live-vla-p (setq tblObj (vl-catch-all-apply 'vlax-ename->vla-object (list (handent tblH))))))
        (scproj:tag-view-entity tblObj ownerHandle "BOM" "TABLE")
      )
      tblH
    )
    nil
  )
)

(defun scanno:build-bom-table (doc insPt txtH effTreeRows)
  (scanno:build-bom-table-ex doc insPt txtH effTreeRows nil nil)
)

(defun scanno:build-rev-table-ex (doc insPt txtH card1Rows ownerHandle / annoLay headers rows r tblH tblObj)
  (setq annoLay (sca2d:ensure-layer doc "ANNO" 2 T)
        headers '("SHEET" "DWG NO." "REV" "TITLE")
        rows    nil)
  (foreach r card1Rows
    (setq rows
      (cons (list (vl-princ-to-string (cdr (assoc 'sheet-id r)))
                  (vl-princ-to-string (cdr (assoc 'tb-dwg-no r)))
                  (vl-princ-to-string (cdr (assoc 'tb-rev r)))
                  (vl-princ-to-string (cdr (assoc 'tb-title r))))
            rows))
  )
  (if (and rows (fboundp 'CadSetup:ScA2dBuildTable))
    (progn
      (setq tblH (CadSetup:ScA2dBuildTable "DRAWING REVISION & SHEET SCHEDULE" insPt txtH annoLay headers (reverse rows)))
      (if (and tblH ownerHandle (handent tblH)
               (sca2d:live-vla-p (setq tblObj (vl-catch-all-apply 'vlax-ename->vla-object (list (handent tblH))))))
        (scproj:tag-view-entity tblObj ownerHandle "REV" "TABLE")
      )
      tblH
    )
    nil
  )
)

(defun scanno:build-rev-table (doc insPt txtH card1Rows)
  (scanno:build-rev-table-ex doc insPt txtH card1Rows nil)
)

;; Dedicated Right-Hand Schedule & Notes Dock (cleanly to the RIGHT of 2D Canonical Grid):
;;   Stacks vertically with auto-scaled text height & real-bbox spacing:
;;     1. General Notes & Specification Blocks (from SolidCraft sheet-level notes)
;;     2. Parts List (BOM) Native AcDbTable (Card 5-filtered)
;;     3. Revision & Sheet Schedule Native AcDbTable
;;   Returns: (list dockMinX dockMinY dockMaxX dockMaxY) or nil
(defun scanno:place-schedule-and-notes-dock (doc mspace dockPt primaryScale scPath drawId bundlePath
                                             effTree card1Rows noteSource ownerHandle /
                                             uScale dockTxtH dockGapY dockX curY
                                             dMinX dMinY dMaxX dMaxY _TrackObj
                                             notesRes noteItems blocks n mtText mtObj ledrLay
                                             bomH bomObj revH revObj)
  (setq uScale   (/ 1.0 (max 1e-4 (if (and (numberp primaryScale) (> primaryScale 0.0)) (float primaryScale) 0.02)))
        dockTxtH (max 35.0 (* 2.8 uScale))
        dockGapY (max 250.0 (* 5.0 dockTxtH))
        dockX    (float (car dockPt))
        curY     (float (cadr dockPt))
        dMinX    nil dMinY nil dMaxX nil dMaxY nil)

  (defun _TrackObj (vlaObj / bb)
    (if (and (sca2d:live-vla-p vlaObj) (setq bb (sca2d:obj-bbox vlaObj)))
      (progn
        (if (null dMinX)
          (setq dMinX (car (car bb))  dMinY (cadr (car bb))
                dMaxX (car (cadr bb)) dMaxY (cadr (cadr bb)))
          (setq dMinX (min dMinX (car (car bb)))  dMinY (min dMinY (cadr (car bb)))
                dMaxX (max dMaxX (car (cadr bb))) dMaxY (max dMaxY (cadr (cadr bb))))
        )
        (setq curY (- (cadr (car bb)) dockGapY))
      )
    )
  )

  ;; 1. General Notes & Specification Blocks (moved strictly off views into Right-Hand Dock!)
  (if (and (member (strcase (vl-princ-to-string noteSource)) '("SC+AUTO" "SC_ONLY"))
           scPath (= (type scPath) 'STR) (findfile scPath)
           (fboundp 'CadSetup:ScA2dReadSheetNotes))
    (progn
      (setq notesRes (vl-catch-all-apply 'CadSetup:ScA2dReadSheetNotes (list scPath (if drawId drawId "AUTO"))))
      (if (and (not (vl-catch-all-error-p notesRes)) (listp notesRes) (= (car notesRes) "OK") (listp (cadr notesRes)))
        (progn
          (setq noteItems (cadr notesRes)
                blocks    nil)
          (foreach n noteItems
            (if (and (listp n) (>= (length n) 2) (= (type (nth 1 n)) 'STR) (> (strlen (nth 1 n)) 0))
              (setq blocks (cons (vl-string-subst "\\P" "\n" (nth 1 n)) blocks))
            )
          )
          (if blocks
            (progn
              (setq blocks (reverse blocks)
                    mtText (strcat "{\\C2;\\LGENERAL NOTES & SPECIFICATIONS}\\P\\P"
                                   (sca2d:str-join "\\P------------------------------------------------------------\\P" blocks)))
              ;; Convert any remaining raw \n to \P cleanly
              (while (vl-string-search "\n" mtText)
                (setq mtText (vl-string-subst "\\P" "\n" mtText))
              )
              (setq ledrLay (sca2d:ensure-layer doc "LEDR" 252 T)
                    mtObj   (vla-AddMText mspace
                              (vlax-3d-point dockX curY 0.0)
                              (* 58.0 dockTxtH)
                              mtText))
              (if (sca2d:live-vla-p mtObj)
                (progn
                  (vl-catch-all-apply 'vla-put-Layer (list mtObj ledrLay))
                  (vl-catch-all-apply 'vla-put-Height (list mtObj dockTxtH))
                  (vl-catch-all-apply 'vla-put-AttachmentPoint (list mtObj 1))
                  (vl-catch-all-apply 'vla-put-InsertionPoint (list mtObj (vlax-3d-point dockX curY 0.0)))
                  (vl-catch-all-apply 'vla-put-LineSpacingFactor (list mtObj 1.25))
                  (if ownerHandle (scproj:tag-view-entity mtObj ownerHandle "DOCK" "NOTES"))
                  (_TrackObj mtObj)
                )
              )
            )
          )
        )
      )
    )
  )

  ;; 2. Native AcDbTable Parts List (BOM) — auto-scaled, stacked below General Notes
  (if (= (sca2d:cfg 'enable-bom-table) 1)
    (progn
      (setq bomH (scanno:build-bom-table-ex doc (list dockX curY 0.0) dockTxtH effTree bundlePath ownerHandle))
      (if (and bomH (handent bomH)
               (sca2d:live-vla-p (setq bomObj (vl-catch-all-apply 'vlax-ename->vla-object (list (handent bomH))))))
        (progn
          (if ownerHandle (scproj:tag-view-entity bomObj ownerHandle "DOCK" "BOM"))
          (_TrackObj bomObj)
        )
      )
    )
  )

  ;; 3. Native AcDbTable Revision & Sheet Schedule — stacked cleanly below BOM
  (if (= (sca2d:cfg 'enable-rev-table) 1)
    (progn
      (setq revH (scanno:build-rev-table-ex doc (list dockX curY 0.0) dockTxtH card1Rows ownerHandle))
      (if (and revH (handent revH)
               (sca2d:live-vla-p (setq revObj (vl-catch-all-apply 'vlax-ename->vla-object (list (handent revH))))))
        (progn
          (if ownerHandle (scproj:tag-view-entity revObj ownerHandle "DOCK" "REV"))
          (_TrackObj revObj)
        )
      )
    )
  )

  (if dMinX (list dMinX dMinY dMaxX dMaxY) nil)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: STANDALONE ANNOTATION & BOM COMMANDS (SC2D-DIM, SC2D-LEAD, SC2D-BOM)
;;; ----------------------------------------------------------------------------

(defun c:SC2D-DIM ( / *error* doc mspace es obj bb)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-DIM Error]: " msg))
    )
    (princ)
  )
  (setq es (entsel "\n[SC2D-DIM] Select a 1:1 projected view block to auto-dimension: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
           (sca2d:live-vla-p obj)
           (setq bb (sca2d:obj-bbox obj)))
    (progn
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (scanno:place-auto-overall-dims doc mspace (car bb) (cadr bb) "1:20" nil)
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (princ "\n[SC2D-DIM OK] Placed styled anti-collision overall dimensions.")
    )
  )
  (princ)
)

(defun c:SC2D-LEAD ( / *error* doc mspace p1 p2 txt)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-LEAD Error]: " msg))
    )
    (princ)
  )
  (setq p1  (getpoint "\n[SC2D-LEAD] Pick callout anchor point: ")
        p2  (if p1 (getpoint p1 "\n[SC2D-LEAD] Pick landing text point: ") nil)
        txt (if p2 (getstring T "\n[SC2D-LEAD] Callout text: ") nil))
  (if (and p1 p2 txt (> (strlen txt) 0))
    (progn
      (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (sca2d:ensure-layer doc "LEDR" 252 T)
      (scanno:place-mleader mspace p1 p2 txt 35.0 (sca2d:layer-name "LEDR") nil nil)
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (princ "\n[SC2D-LEAD OK] Placed callout leader.")
    )
  )
  (princ)
)

(defun c:SC2D-BOM ( / *error* doc ownRec own ir eff linkRec bundlePath pt h)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-BOM Error]: " msg))
    )
    (princ)
  )
  (setq ownRec (sca2d:pick-staged-owner "\n[SC2D-BOM] Select staged assembly for BOM AcDbTable: "))
  (if (null ownRec)
    (princ "\n[SC2D-BOM] No staged assembly found. Run S2S first.")
    (progn
      (setq own        (nth 0 ownRec)
            ir         (sca2d:ui-read-live-cards own)
            eff        (sca2d:tree-resolve-effective (cdr (assoc 'card5-rows ir)))
            linkRec    (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec own "SCA2D_LINK") nil)
            bundlePath (if (and (listp linkRec) (nth 2 linkRec)) (nth 2 linkRec) "")
            pt         (getpoint "\n[SC2D-BOM] Pick top-left insertion point for Card 5-filtered BOM AcDbTable: "))
      (if pt
        (progn
          (setq pt (trans pt 1 0))
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setq h (scanno:build-bom-table-ex doc pt 35.0 eff bundlePath own))
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (if h
            (princ (strcat "\n[SC2D-BOM OK] Built native AcDbTable BOM [" h "] with real QTYs (Card 5 filtered)."))
            (princ "\n[SC2D-BOM WARN] No active BOM rows or DotNet_ScA2dBridge not loaded.")
          )
        )
      )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/09_SCA2D_Annotation_Tables.lsp] Hardened Annotation, Symbols & Real-QTY BOM Engine loaded.")
)
(princ)
