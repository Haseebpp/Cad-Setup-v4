;;; ============================================================================
;;; 11_A2D_UI_Controller.lsp - Master 4-Zone DCL Dashboard & Dual Live Previews
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 6 - Interactive DCL UI Controller (C:A2D / C:AUTO2D)
;;; ============================================================================

(vl-load-com)

;; Map resolved color spec to approximate AutoCAD ACI 1..7 for crisp DCL vector preview
(defun a2d:ui-color-aci (cSpec / r g b)
  (cond
    ((not (vl-consp cSpec)) 7)
    ((= (car cSpec) 'ACI)
      (if (and (> (cadr cSpec) 0) (< (cadr cSpec) 256)) (cadr cSpec) 7)
    )
    ((= (car cSpec) 'RGB)
      (setq r (nth 1 cSpec) g (nth 2 cSpec) b (nth 3 cSpec))
      (cond
        ((and (> r 170) (< g 100) (< b 100)) 1)
        ((and (> r 170) (> g 170) (< b 100)) 2)
        ((and (< r 110) (> g 160) (< b 110)) 3)
        ((and (< r 110) (> g 160) (> b 160)) 4)
        ((and (< r 110) (< g 110) (> b 170)) 5)
        ((and (> r 160) (< g 110) (> b 160)) 6)
        (T 7)
      )
    )
    (T 7)
  )
)

;; Fast non-destructive assembly scan for DCL previews (zero SOLPROF calls)
(defun a2d:ui-scan-assembly (doc entVlaList / decomp allTemp featData features totalVol
                                               asmBB minP maxP spanX spanY spanZ center3d
                                               secs dets obj)
  (if entVlaList
    (progn
      (setq decomp   (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
            allTemp  (car decomp)
            featData (geom:extract-step-features allTemp)
            features (car featData)
            totalVol (cadr featData)
            asmBB    (geom:group-bbox allTemp))
      (foreach obj allTemp (util:safe-delete obj))
    )
  )
  (if (and asmBB features)
    (progn
      (setq minP     (car asmBB)
            maxP     (cadr asmBB)
            spanX    (max 1.0 (- (car maxP) (car minP)))
            spanY    (max 1.0 (- (cadr maxP) (cadr minP)))
            spanZ    (max 1.0 (- (caddr maxP) (caddr minP)))
            center3d (v* (v+ minP maxP) 0.5)
            secs     (if (= (a2d:cfg 'auto-sections) 1) (algo:detect-sections features minP maxP) nil)
            dets     (if (= (a2d:cfg 'auto-details) 1)  (algo:detect-details features minP maxP) nil))
      (list (cons 'is-demo nil)
            (cons 'features features)
            (cons 'minp minP) (cons 'maxp maxP)
            (cons 'spanx spanX) (cons 'spany spanY) (cons 'spanz spanZ)
            (cons 'center3d center3d)
            (cons 'sections secs) (cons 'details dets))
    )
    ;; Synthetic demo model for previewing settings in an empty template DWG
    (progn
      (setq minP '(0.0 0.0 0.0) maxP '(800.0 500.0 900.0)
            features
              (list
                (list (cons 'is-solid T) (cons 'minp '(0.0 0.0 0.0)) (cons 'maxp '(20.0 500.0 900.0))
                      (cons 'dx 20.0) (cons 'dy 500.0) (cons 'dz 900.0) (cons 'center '(10.0 250.0 450.0))
                      (cons 'vol 9000000.0) (cons 'size 900.0) (cons 'color '(ACI 3)))
                (list (cons 'is-solid T) (cons 'minp '(780.0 0.0 0.0)) (cons 'maxp '(800.0 500.0 900.0))
                      (cons 'dx 20.0) (cons 'dy 500.0) (cons 'dz 900.0) (cons 'center '(790.0 250.0 450.0))
                      (cons 'vol 9000000.0) (cons 'size 900.0) (cons 'color '(ACI 3)))
                (list (cons 'is-solid T) (cons 'minp '(20.0 20.0 440.0)) (cons 'maxp '(780.0 480.0 460.0))
                      (cons 'dx 760.0) (cons 'dy 460.0) (cons 'dz 20.0) (cons 'center '(400.0 250.0 450.0))
                      (cons 'vol 6992000.0) (cons 'size 760.0) (cons 'color '(ACI 4)))
              )
            secs (list (list (cons 'label "A") (cons 'axis 'X) (cons 'coord 400.0) (cons 'flip nil) (cons 'enabled T)))
            dets (list (list (cons 'label "A") (cons 'view-id "FRONT") (cons 'shape 'BOX)
                             (cons 'u 780.0) (cons 'v 450.0) (cons 'half-w 70.0) (cons 'half-h 70.0)
                             (cons 'radius 70.0) (cons 'mag 3.0) (cons 'enabled T))))
      (list (cons 'is-demo T)
            (cons 'features features)
            (cons 'minp minP) (cons 'maxp maxP)
            (cons 'spanx 800.0) (cons 'spany 500.0) (cons 'spanz 900.0)
            (cons 'center3d '(400.0 250.0 450.0))
            (cons 'sections secs) (cons 'details dets))
    )
  )
)

(defun a2d:ui-draw-rect-px (x1 y1 x2 y2 col)
  (vector_image x1 y1 x2 y1 col)
  (vector_image x2 y1 x2 y2 col)
  (vector_image x2 y2 x1 y2 col)
  (vector_image x1 y2 x1 y1 col)
)

;; Render Interactive Assembly Silhouette + Section Planes + Detail Boxes on img_asm_preview
;; Stores transform parameters in *A2D-UI-ASM-XFORM* = (uMin uSpan vMin vSpan scl offX offY imgH)
(defun a2d:ui-render-asm-preview (scanData prvPlane workSections workDetails selSecIdx selDetIdx /
                                  w h pad minP maxP uMin uMax vMin vMax uSpan vSpan scl offX offY
                                  _px _py f p1 p2 fu1 fv1 fu2 fv2 col idx s ax coord isEn isSel
                                  px1 py1 px2 py2 d shp cu cv hw hh rad p1c p2c)
  (setq w (dimx_tile "img_asm_preview")
        h (dimy_tile "img_asm_preview"))
  (if (and w h (> w 0) (> h 0))
    (progn
      (start_image "img_asm_preview")
      (fill_image 0 0 w h 250)

      (setq minP (cdr (assoc 'minp scanData))
            maxP (cdr (assoc 'maxp scanData)))
      (cond
        ((= prvPlane "XY")
          (setq uMin (car minP) uMax (car maxP) vMin (cadr minP) vMax (cadr maxP))
        )
        ((= prvPlane "YZ")
          (setq uMin (cadr minP) uMax (cadr maxP) vMin (caddr minP) vMax (caddr maxP))
        )
        (T ;; "XZ" Front
          (setq uMin (car minP) uMax (car maxP) vMin (caddr minP) vMax (caddr maxP))
        )
      )
      (setq uSpan (max 1.0 (- uMax uMin))
            vSpan (max 1.0 (- vMax vMin))
            pad   14.0
            scl   (min (/ (- (float w) (* 2.0 pad)) uSpan)
                       (/ (- (float h) (* 2.0 pad)) vSpan))
            offX  (+ pad (* 0.5 (- (- (float w) (* 2.0 pad)) (* uSpan scl))))
            offY  (+ pad (* 0.5 (- (- (float h) (* 2.0 pad)) (* vSpan scl)))))

      (setq *A2D-UI-ASM-XFORM* (list uMin uSpan vMin vSpan scl offX offY (float h)))

      (defun _px (u) (fix (+ offX (* (- u uMin) scl))))
      (defun _py (v) (fix (- (float h) (+ offY (* (- v vMin) scl)))))

      ;; 1. Draw Solid Bounding Rectangles in resolved ACI colors
      (foreach f (cdr (assoc 'features scanData))
        (setq p1 (cdr (assoc 'minp f))
              p2 (cdr (assoc 'maxp f))
              col (a2d:ui-color-aci (cdr (assoc 'color f))))
        (cond
          ((= prvPlane "XY") (setq fu1 (car p1) fv1 (cadr p1) fu2 (car p2) fv2 (cadr p2)))
          ((= prvPlane "YZ") (setq fu1 (cadr p1) fv1 (caddr p1) fu2 (cadr p2) fv2 (caddr p2)))
          (T                 (setq fu1 (car p1) fv1 (caddr p1) fu2 (car p2) fv2 (caddr p2)))
        )
        (a2d:ui-draw-rect-px (_px fu1) (_py fv2) (_px fu2) (_py fv1) col)
      )

      ;; 2. Draw Section Cutting Planes
      (setq idx 0)
      (foreach s workSections
        (setq ax    (cdr (assoc 'axis s))
              coord (cdr (assoc 'coord s))
              isEn  (cdr (assoc 'enabled s))
              isSel (= idx selSecIdx)
              col   (cond ((not isEn) 8) (isSel 2) (T 1)))
        (cond
          ((and (= ax 'X) (or (= prvPlane "XZ") (= prvPlane "XY")))
            (setq px1 (_px coord))
            (vector_image px1 4 px1 (- h 4) col)
            (vector_image (- px1 4) 8 (+ px1 4) 8 col)
          )
          ((and (= ax 'Y) (= prvPlane "XY"))
            (setq py1 (_py coord))
            (vector_image 4 py1 (- w 4) py1 col)
          )
          ((and (= ax 'Y) (= prvPlane "YZ"))
            (setq px1 (_px coord))
            (vector_image px1 4 px1 (- h 4) col)
          )
          ((and (= ax 'Z) (or (= prvPlane "XZ") (= prvPlane "YZ")))
            (setq py1 (_py coord))
            (vector_image 4 py1 (- w 4) py1 col)
          )
          ((and (= ax 'CUSTOM) (= prvPlane "XY"))
            (setq p1c (cdr (assoc 'p1 s)) p2c (cdr (assoc 'p2 s)))
            (if (and p1c p2c)
              (vector_image (_px (car p1c)) (_py (cadr p1c)) (_px (car p2c)) (_py (cadr p2c)) col)
            )
          )
        )
        (setq idx (1+ idx))
      )

      ;; 3. Draw Detail Popup Boxes / Circles
      (setq idx 0)
      (foreach d workDetails
        (setq isEn  (cdr (assoc 'enabled d))
              isSel (= idx selDetIdx)
              col   (cond ((not isEn) 8) (isSel 2) (T 4))
              shp   (cdr (assoc 'shape d))
              cu    (cdr (assoc 'u d))
              cv    (cdr (assoc 'v d))
              hw    (if (cdr (assoc 'half-w d)) (cdr (assoc 'half-w d)) (cdr (assoc 'radius d)))
              hh    (if (cdr (assoc 'half-h d)) (cdr (assoc 'half-h d)) (cdr (assoc 'radius d))))
        (if (= prvPlane "XZ")
          (progn
            (setq px1 (_px (- cu hw)) py1 (_py (+ cv hh))
                  px2 (_px (+ cu hw)) py2 (_py (- cv hh)))
            (a2d:ui-draw-rect-px px1 py1 px2 py2 col)
            (if (= shp 'CIRCLE)
              (progn
                (vector_image px1 py1 px2 py2 col)
                (vector_image px1 py2 px2 py1 col)
              )
            )
          )
        )
        (setq idx (1+ idx))
      )

      ;; Plane label hint at top-left
      (vector_image 6 (- h 8) 18 (- h 8) 1)
      (vector_image 6 (- h 8) 6 (- h 20) 3)
      (end_image)
    )
  )
)

;; Render Live Pure-Math Sheet Packing, Scale, Dim Density & Leader Rails on img_sheet_preview
(defun a2d:ui-render-sheet-preview (scanData workSections workDetails curSheetIdx /
                                    w h pad oldSA oldRel actSecs actDets sw sh ml mo tbw tbh projAngle
                                    optPlan sc scaleStr pBlk px0 py0 p1Items extraPages fills totalShts
                                    curItems curFill scl offX offY _sx _sy
                                    ix1 iy1 ix2 iy2 tbx1 tby1 tbx2 tby2
                                    enViews col1W col2W row1H row2H viewX0 viewY0 padL padB gapX gapY
                                    dens x1 y1 x2 y2 item payload bx by bw bh col leadOn
                                    vRects vr rx1 ry1 rx2 ry2)
  (setq w (dimx_tile "img_sheet_preview")
        h (dimy_tile "img_sheet_preview"))
  (if (and w h (> w 0) (> h 0))
    (progn
      ;; Filter enabled sections/details
      (setq actSecs (vl-remove-if-not (function (lambda (x) (cdr (assoc 'enabled x)))) workSections)
            actDets (vl-remove-if-not (function (lambda (x) (cdr (assoc 'enabled x)))) workDetails))

      ;; Fast SA iteration budget for instant interactive DCL preview
      (setq oldSA  (a2d:cfg 'sa-iterations)
            oldRel (a2d:cfg 'relax-iterations))
      (a2d:set-cfg 'sa-iterations 8)
      (a2d:set-cfg 'relax-iterations 4)

      (setq sw (a2d:cfg 'sheet-w) sh (a2d:cfg 'sheet-h)
            ml (a2d:cfg 'margin-left) mo (a2d:cfg 'margin-other)
            tbw (a2d:cfg 'tb-w) tbh (a2d:cfg 'tb-h)
            projAngle (a2d:cfg 'proj-angle))

      (setq optPlan (layout:optimize-all-sheets
                      (cdr (assoc 'spanx scanData))
                      (cdr (assoc 'spany scanData))
                      (cdr (assoc 'spanz scanData))
                      actSecs actDets sw sh ml mo tbw tbh projAngle))

      (a2d:set-cfg 'sa-iterations oldSA)
      (a2d:set-cfg 'relax-iterations oldRel)

      (setq sc         (cdr (assoc 'scale optPlan))
            scaleStr   (math:scale-to-str sc)
            pBlk       (cdr (assoc 'primary optPlan))
            px0        (cdr (assoc 'prim-x0 optPlan))
            py0        (cdr (assoc 'prim-y0 optPlan))
            p1Items    (cdr (assoc 'page1-items optPlan))
            extraPages (cdr (assoc 'extra-pages optPlan))
            fills      (cdr (assoc 'sheet-fills optPlan))
            totalShts  (1+ (length extraPages)))
      (if (< curSheetIdx 1) (setq curSheetIdx 1))
      (if (> curSheetIdx totalShts) (setq curSheetIdx totalShts))
      (setq curItems (if (= curSheetIdx 1) p1Items (nth (- curSheetIdx 2) extraPages))
            curFill  (nth (1- curSheetIdx) fills))

      (set_tile "txt_sht_info"
        (strcat "Sheet " (itoa curSheetIdx) "/" (itoa totalShts)
                " | Scale " scaleStr
                " | Fill " (rtos (* 100.0 (if curFill curFill 0.0)) 2 1) "%"))

      (start_image "img_sheet_preview")
      (fill_image 0 0 w h 250)

      (setq pad  8.0
            scl  (min (/ (- (float w) (* 2.0 pad)) (max 1.0 sw))
                      (/ (- (float h) (* 2.0 pad)) (max 1.0 sh)))
            offX (+ pad (* 0.5 (- (- (float w) (* 2.0 pad)) (* sw scl))))
            offY (+ pad (* 0.5 (- (- (float h) (* 2.0 pad)) (* sh scl)))))

      (defun _sx (x) (fix (+ offX (* x scl))))
      (defun _sy (y) (fix (- (float h) (+ offY (* y scl)))))

      ;; Sheet edge & Margin border
      (a2d:ui-draw-rect-px (_sx 0.0) (_sy sh) (_sx sw) (_sy 0.0) 8)
      (setq ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo))
      (a2d:ui-draw-rect-px (_sx ix1) (_sy iy2) (_sx ix2) (_sy iy1) 7)

      ;; Titleblock
      (setq tbx1 (- ix2 tbw) tby1 iy1 tbx2 ix2 tby2 (+ iy1 tbh))
      (a2d:ui-draw-rect-px (_sx tbx1) (_sy tby2) (_sx tbx2) (_sy tby1) 3)

      ;; Primary 2x2 views on Sheet 1
      (setq dens   (a2d:cfg 'dim-density)
            leadOn (= (a2d:cfg 'enable-leaders) 1)
            enViews (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'views-enabled))))
      (if (= curSheetIdx 1)
        (progn
          (setq col1W  (cdr (assoc 'col1W pBlk)) col2W (cdr (assoc 'col2W pBlk))
                row1H  (cdr (assoc 'row1H pBlk)) row2H (cdr (assoc 'row2H pBlk))
                padL   (cdr (assoc 'padL pBlk))  padB  (cdr (assoc 'padB pBlk))
                gapX   (cdr (assoc 'gapX pBlk))  gapY  (cdr (assoc 'gapY pBlk))
                viewX0 (+ px0 padL) viewY0 (+ py0 padB))
          (setq vRects
            (list
              (list "FRONT" viewX0 viewY0 col1W row1H)
              (list "TOP"   viewX0 (+ viewY0 row1H gapY) col1W row2H)
              (list "RIGHT" (+ viewX0 col1W gapX) viewY0 col2W row1H)
              (list "ISO"   (+ viewX0 col1W gapX) (+ viewY0 row1H gapY) col2W row2H)
            ))
          (foreach vr vRects
            (if (member (car vr) enViews)
              (progn
                (setq rx1 (nth 1 vr) ry1 (nth 2 vr)
                      rx2 (+ rx1 (nth 3 vr)) ry2 (+ ry1 (nth 4 vr)))
                (a2d:ui-draw-rect-px (_sx rx1) (_sy ry2) (_sx rx2) (_sy ry1) 4)
                ;; Simulated Dimension Density lines
                (if (and (> dens 0) (/= (car vr) "ISO"))
                  (progn
                    (vector_image (_sx rx1) (_sy (- ry1 4.0)) (_sx rx2) (_sy (- ry1 4.0)) 2)
                    (if (> dens 20)
                      (vector_image (_sx (- rx1 4.0)) (_sy ry1) (_sx (- rx1 4.0)) (_sy ry2) 2)
                    )
                    (if (> dens 60)
                      (vector_image (_sx rx1) (_sy (- ry1 8.0)) (_sx rx2) (_sy (- ry1 8.0)) 6)
                    )
                  )
                )
                ;; Simulated Leader Rails
                (if (and leadOn (= (car vr) "FRONT"))
                  (progn
                    (vector_image (_sx (- rx1 10.0)) (_sy (+ ry1 5.0)) (_sx rx1) (_sy (+ ry1 10.0)) 9)
                    (vector_image (_sx (+ rx2 10.0)) (_sy (+ ry1 5.0)) (_sx rx2) (_sy (+ ry1 10.0)) 9)
                  )
                )
              )
            )
          )
        )
      )

      ;; Packed Auxiliary Items (Sections, Ortho Aux, Details)
      (foreach item curItems
        (setq bx (nth 1 item) by (nth 2 item) bw (nth 3 item) bh (nth 4 item)
              payload (nth 5 item)
              col (cond ((= (car payload) 'SECTION) 1)
                        ((= (car payload) 'DETAIL)  6)
                        (T                          3)))
        (a2d:ui-draw-rect-px (_sx bx) (_sy (+ by bh)) (_sx (+ bx bw)) (_sy by) col)
        (if (and (> dens 35) (= (car payload) 'SECTION)
                 (member "SECTION" (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'dim-scopes)))))
          (vector_image (_sx bx) (_sy (- by 2.0)) (_sx (+ bx bw)) (_sy (- by 2.0)) 2)
        )
      )

      (end_image)
    )
  )
  curSheetIdx
)

;; Main Interactive Master 4-Zone DCL Command Center: C:A2D / C:AUTO2D
(defun c:A2D ( / *error* doc mspace dclPath dclId act done
                 selFilter ss i entVlaList scanData workSections workDetails
                 prvPlane curSheetIdx selSecIdx selDetIdx
                 paperList scaleModes fixedScales projAngles tbModes colorModes elevFillModes vs3dList
                 dimPresets dimStyles leadModes magList
                 sync-ui-from-cfg refresh-lists refresh-previews read-cfg-from-ui
                 apply-dim-preset add-section-from-pt add-detail-from-pt
                 ptA ptB uA vA uB vB center3d minP maxP lbl nextLabel)

  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))

  (defun *error* (msg)
    (if (and dclId (>= dclId 0))
      (vl-catch-all-apply 'unload_dialog (list dclId))
    )
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[A2D UI Error]: " msg))
    )
    (princ)
  )

  (setq dclPath (a2d:ui-path "Auto2DProjector.dcl"))
  (if (or (null dclPath) (not (findfile dclPath)))
    (progn
      (princ "\n[A2D ERR] Could not find UI/Auto2DProjector.dcl.")
      (exit)
    )
  )

  ;; Select target 3D assembly (supports PickFirst, interactive select, all in MS, or demo preview)
  (setq selFilter '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
  (setq ss (ssget "_I" selFilter))
  (if (null ss)
    (progn
      (princ "\n[A2D] Select 3D Block(s)/Solid(s) [Enter for all in Model Space]: ")
      (setq ss (ssget selFilter))
      (if (null ss) (setq ss (ssget "_X" selFilter)))
    )
  )
  (setq entVlaList nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq entVlaList (cons (vlax-ename->vla-object (ssname ss i)) entVlaList))
        (setq i (1+ i))
      )
      (setq entVlaList (reverse entVlaList))
    )
  )

  (setq scanData     (a2d:ui-scan-assembly doc entVlaList)
        workSections (cdr (assoc 'sections scanData))
        workDetails  (cdr (assoc 'details  scanData))
        prvPlane     "XZ"
        curSheetIdx  1
        selSecIdx    0
        selDetIdx    0)

  (setq paperList   (mapcar 'car *A2D-PAPERS*)
        scaleModes  '("AUTO" "FIXED")
        fixedScales '("2:1" "1:1" "1:2" "1:5" "1:10" "1:20" "1:25" "1:50" "1:100")
        projAngles  '("3rd Angle (ANSI)" "1st Angle (ISO)")
        tbModes     '("PROCEDURAL" "CUSTOM_BLOCK")
        colorModes    '("SOLID_COLOR" "BYLAYER")
        elevFillModes '("OCCLUDED" "PAINTER")
        vs3dList    '("Shaded with edges" "Conceptual" "Realistic" "Shaded" "X-Ray" "Wireframe")
        dimPresets  '("Custom (Slider)" "Off (0%)" "Overall Only (15%)" "Low (35%)" "Medium (60%)" "High / Shop (85%)" "Ultra (100%)")
        dimStyles   '("ARCH_TICK" "ISO_ARROW")
        leadModes   '("MATERIAL_THK" "PART_NAME" "BOM_BALLOON")
        magList     '("2.0" "2.5" "3.0" "4.0" "5.0" "8.0" "10.0"))

  (defun nextLabel (existingLst / chars c used)
    (setq chars '("A" "B" "C" "D" "E" "F" "G" "H" "J" "K" "L" "M")
          used  (mapcar (function (lambda (x) (strcase (cdr (assoc 'label x))))) existingLst))
    (while (and chars (member (car chars) used)) (setq chars (cdr chars)))
    (if chars (car chars) (itoa (1+ (length existingLst))))
  )

  (defun refresh-lists ( / sItems dItems s ax co fl en d)
    (setq sItems nil)
    (foreach s workSections
      (setq ax (cdr (assoc 'axis s))
            co (cdr (assoc 'coord s))
            fl (if (cdr (assoc 'flip s)) "Flip" "Norm")
            en (if (cdr (assoc 'enabled s)) "ON" "OFF"))
      (setq sItems (cons (strcat "[" en "] " (cdr (assoc 'label s)) "-" (cdr (assoc 'label s))
                                 " (" (vl-princ-to-string ax) " @ " (rtos co 2 0) " " fl ")")
                         sItems))
    )
    (setq sItems (reverse sItems))
    (start_list "lst_sections")
    (if sItems (mapcar 'add_list sItems) (add_list "<No Sections>"))
    (end_list)
    (if sItems
      (progn
        (if (>= selSecIdx (length sItems)) (setq selSecIdx (1- (length sItems))))
        (set_tile "lst_sections" (itoa (max 0 selSecIdx)))
      )
    )

    (setq dItems nil)
    (foreach d workDetails
      (setq en (if (cdr (assoc 'enabled d)) "ON" "OFF"))
      (setq dItems (cons (strcat "[" en "] DET " (cdr (assoc 'label d))
                                 " (" (vl-princ-to-string (cdr (assoc 'shape d)))
                                 " " (rtos (cdr (assoc 'mag d)) 2 1) "x)")
                         dItems))
    )
    (setq dItems (reverse dItems))
    (start_list "lst_details")
    (if dItems (mapcar 'add_list dItems) (add_list "<No Details>"))
    (end_list)
    (if dItems
      (progn
        (if (>= selDetIdx (length dItems)) (setq selDetIdx (1- (length dItems))))
        (set_tile "lst_details" (itoa (max 0 selDetIdx)))
      )
    )
  )

  (defun refresh-previews ()
    (a2d:ui-render-asm-preview scanData prvPlane workSections workDetails selSecIdx selDetIdx)
    (setq curSheetIdx (a2d:ui-render-sheet-preview scanData workSections workDetails curSheetIdx))
  )

  (defun sync-ui-from-cfg ( / idx ev ds ls)
    (start_list "pop_profile") (mapcar 'add_list *A2D-PROFILES*) (end_list)
    (setq idx (vl-position *A2D-ACTIVE-PROFILE* *A2D-PROFILES*))
    (set_tile "pop_profile" (itoa (if idx idx 0)))

    (start_list "pop_paper") (mapcar 'add_list (mapcar 'cadr *A2D-PAPERS*)) (end_list)
    (setq idx (vl-position (strcase (vl-princ-to-string (a2d:cfg 'paper-id))) paperList))
    (set_tile "pop_paper" (itoa (if idx idx 1)))
    (set_tile "eb_cust_w" (rtos (a2d:cfg 'custom-sheet-w) 2 1))
    (set_tile "eb_cust_h" (rtos (a2d:cfg 'custom-sheet-h) 2 1))

    (start_list "pop_scale_mode") (mapcar 'add_list '("Auto-Optimal Fit" "Fixed Scale")) (end_list)
    (set_tile "pop_scale_mode" (if (= (strcase (vl-princ-to-string (a2d:cfg 'scale-mode))) "FIXED") "1" "0"))

    (start_list "pop_fixed_scale") (mapcar 'add_list fixedScales) (end_list)
    (setq idx (vl-position (a2d:cfg 'fixed-scale) fixedScales))
    (set_tile "pop_fixed_scale" (itoa (if idx idx 4)))

    (start_list "pop_proj_angle") (mapcar 'add_list projAngles) (end_list)
    (set_tile "pop_proj_angle" (if (= (a2d:cfg 'proj-angle) 1) "1" "0"))

    (start_list "pop_tb_mode") (mapcar 'add_list '("Procedural ISO Frame" "Custom Block / DWG")) (end_list)
    (set_tile "pop_tb_mode" (if (= (strcase (vl-princ-to-string (a2d:cfg 'titleblock-mode))) "CUSTOM_BLOCK") "1" "0"))
    (set_tile "eb_tb_block" (vl-princ-to-string (a2d:cfg 'titleblock-block)))
    (set_tile "tog_pdf" (if (= (a2d:cfg 'auto-pdf-setup) 1) "1" "0"))

    (setq ev (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'views-enabled))))
    (set_tile "tog_v_front"  (if (member "FRONT"  ev) "1" "0"))
    (set_tile "tog_v_top"    (if (member "TOP"    ev) "1" "0"))
    (set_tile "tog_v_right"  (if (member "RIGHT"  ev) "1" "0"))
    (set_tile "tog_v_left"   (if (member "LEFT"   ev) "1" "0"))
    (set_tile "tog_v_back"   (if (member "BACK"   ev) "1" "0"))
    (set_tile "tog_v_bottom" (if (member "BOTTOM" ev) "1" "0"))
    (set_tile "tog_v_iso"    (if (member "ISO"    ev) "1" "0"))
    (set_tile "tog_hidden"    (if (= (a2d:cfg 'show-hidden) 1) "1" "0"))
    (set_tile "eb_hidden_tr"  (itoa (max 0 (min 90 (fix (a2d:cfg-or 'hidden-transparency 90))))))
    (set_tile "tog_elev_fill" (if (= (a2d:cfg-or 'enable-elev-fill 1) 1) "1" "0"))
    (start_list "pop_elev_mode") (mapcar 'add_list '("Occluded 2D" "Painter Stack")) (end_list)
    (set_tile "pop_elev_mode" (if (= (strcase (vl-princ-to-string (a2d:cfg-or 'elev-fill-mode "OCCLUDED"))) "PAINTER") "1" "0"))
    (set_tile "eb_elev_tr" (itoa (max 0 (min 90 (fix (a2d:cfg-or 'elev-fill-transparency 50))))))

    (start_list "pop_color_mode") (mapcar 'add_list '("Preserve 3D Solid Colors" "Strict ByLayer Colors")) (end_list)
    (set_tile "pop_color_mode" (if (= (strcase (vl-princ-to-string (a2d:cfg 'color-mode))) "BYLAYER") "1" "0"))

    (set_tile "tog_out_2d" (if (= (a2d:cfg 'enable-2d-sheets) 1) "1" "0"))
    (set_tile "tog_out_3d" (if (= (a2d:cfg 'enable-3d-sheet) 1)  "1" "0"))
    (start_list "pop_vs_3d") (mapcar 'add_list vs3dList) (end_list)
    (setq idx (vl-position (a2d:cfg 'vs-3d-primary) vs3dList))
    (set_tile "pop_vs_3d" (itoa (if idx idx 0)))

    (start_list "pop_click_mode") (mapcar 'add_list '("Click = Add Section" "Click = Add Detail Box")) (end_list)
    (set_tile "pop_click_mode" "0")
    (set_tile "tog_auto_sec" (if (= (a2d:cfg 'auto-sections) 1) "1" "0"))
    (set_tile "tog_auto_det" (if (= (a2d:cfg 'auto-details)  1) "1" "0"))
    (set_tile "sld_sec_pos" "50")

    (start_list "pop_det_shape") (mapcar 'add_list '("BOX" "CIRCLE")) (end_list)
    (set_tile "pop_det_shape" (if (= (strcase (vl-princ-to-string (a2d:cfg 'detail-shape))) "CIRCLE") "1" "0"))
    (start_list "pop_det_mag") (mapcar 'add_list magList) (end_list)
    (set_tile "pop_det_mag" "2")

    (start_list "pop_dim_preset") (mapcar 'add_list dimPresets) (end_list)
    (set_tile "pop_dim_preset" "0")
    (set_tile "eb_dim_dens"  (itoa (a2d:cfg 'dim-density)))
    (set_tile "sld_dim_dens" (itoa (a2d:cfg 'dim-density)))
    (start_list "pop_dim_style") (mapcar 'add_list '("Arch Tick" "ISO Arrow")) (end_list)
    (set_tile "pop_dim_style" (if (= (strcase (vl-princ-to-string (a2d:cfg 'dim-style-mode))) "ISO_ARROW") "1" "0"))

    (setq ds (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'dim-scopes))))
    (set_tile "tog_dim_prim" (if (member "PRIMARY" ds) "1" "0"))
    (set_tile "tog_dim_sec"  (if (member "SECTION" ds) "1" "0"))
    (set_tile "tog_dim_det"  (if (member "DETAIL"  ds) "1" "0"))
    (set_tile "tog_dim_hole" (if (member "HOLES"   ds) "1" "0"))

    (set_tile "tog_lead_on"    (if (= (a2d:cfg 'enable-leaders) 1) "1" "0"))
    (start_list "pop_lead_mode") (mapcar 'add_list '("Material + Thickness" "Nested Part Name" "BOM Balloon #")) (end_list)
    (setq idx (vl-position (strcase (vl-princ-to-string (a2d:cfg 'leader-mode))) leadModes))
    (set_tile "pop_lead_mode" (itoa (if idx idx 0)))
    (setq ls (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'leader-scopes))))
    (set_tile "tog_lead_prim"  (if (member "PRIMARY" ls) "1" "0"))
    (set_tile "tog_lead_sec"   (if (member "SECTION" ls) "1" "0"))
    (set_tile "tog_lead_dedup" (if (= (a2d:cfg 'leader-dedup) 1) "1" "0"))
    (set_tile "tog_lead_bom"   (if (= (a2d:cfg 'leader-bom-table) 1) "1" "0"))

    (set_tile "eb_ms_gap"    (rtos (float (a2d:cfg-or 'ms-model-gap-ratio 1.35)) 2 2))
    (set_tile "eb_pack_gap"  (rtos (float (a2d:cfg-or 'pack-gap-mm 16.0)) 2 1))
    (set_tile "eb_clust_gap" (rtos (float (a2d:cfg-or 'cluster-gap-ratio 0.35)) 2 2))
    (set_tile "eb_hatch_sc"  (rtos (float (a2d:cfg-or 'hatch-scale-mm 1.8)) 2 2))
    (set_tile "eb_dim_txth"  (rtos (float (a2d:cfg-or 'dim-txt-h 2.8)) 2 1))
    (set_tile "eb_dim_gap"   (rtos (float (a2d:cfg-or 'dim-min-gap-mm 13.0)) 2 1))

    (set_tile "txt_status"
      (if (cdr (assoc 'is-demo scanData))
        "Preview Mode (No 3D solids selected - showing demo assembly)."
        (strcat "Loaded " (itoa (length (cdr (assoc 'features scanData)))) " 3D feature(s). Ready.")))
  )

  (defun read-cfg-from-ui ( / ev ds ls)
    (a2d:set-cfg 'custom-sheet-w (max 100.0 (atof (get_tile "eb_cust_w"))))
    (a2d:set-cfg 'custom-sheet-h (max 100.0 (atof (get_tile "eb_cust_h"))))
    (a2d:apply-paper (nth (atoi (get_tile "pop_paper")) paperList))
    (a2d:set-cfg 'scale-mode      (nth (atoi (get_tile "pop_scale_mode")) scaleModes))
    (a2d:set-cfg 'fixed-scale     (nth (atoi (get_tile "pop_fixed_scale")) fixedScales))
    (a2d:set-cfg 'proj-angle      (if (= (get_tile "pop_proj_angle") "1") 1 3))
    (a2d:set-cfg 'titleblock-mode (nth (atoi (get_tile "pop_tb_mode")) tbModes))
    (a2d:set-cfg 'titleblock-block (get_tile "eb_tb_block"))
    (a2d:set-cfg 'auto-pdf-setup  (atoi (get_tile "tog_pdf")))

    (setq ev nil)
    (if (= (get_tile "tog_v_front")  "1") (setq ev (append ev '("FRONT"))))
    (if (= (get_tile "tog_v_top")    "1") (setq ev (append ev '("TOP"))))
    (if (= (get_tile "tog_v_right")  "1") (setq ev (append ev '("RIGHT"))))
    (if (= (get_tile "tog_v_left")   "1") (setq ev (append ev '("LEFT"))))
    (if (= (get_tile "tog_v_back")   "1") (setq ev (append ev '("BACK"))))
    (if (= (get_tile "tog_v_bottom") "1") (setq ev (append ev '("BOTTOM"))))
    (if (= (get_tile "tog_v_iso")    "1") (setq ev (append ev '("ISO"))))
    (a2d:set-cfg 'views-enabled (if ev (a2d:pipe-join ev) "FRONT"))
    (a2d:set-cfg 'show-hidden            (atoi (get_tile "tog_hidden")))
    (a2d:set-cfg 'hidden-transparency    (max 0 (min 90 (atoi (get_tile "eb_hidden_tr")))))
    (a2d:set-cfg 'enable-elev-fill       (atoi (get_tile "tog_elev_fill")))
    (a2d:set-cfg 'elev-fill-mode         (nth (atoi (get_tile "pop_elev_mode")) elevFillModes))
    (a2d:set-cfg 'elev-fill-transparency (max 0 (min 90 (atoi (get_tile "eb_elev_tr")))))
    (a2d:set-cfg 'color-mode             (nth (atoi (get_tile "pop_color_mode")) colorModes))
    (a2d:set-cfg 'enable-2d-sheets (atoi (get_tile "tog_out_2d")))
    (a2d:set-cfg 'enable-3d-sheet  (atoi (get_tile "tog_out_3d")))
    (a2d:set-cfg 'vs-3d-primary (nth (atoi (get_tile "pop_vs_3d")) vs3dList))

    (a2d:set-cfg 'auto-sections (atoi (get_tile "tog_auto_sec")))
    (a2d:set-cfg 'auto-details  (atoi (get_tile "tog_auto_det")))
    (a2d:set-cfg 'detail-shape  (if (= (get_tile "pop_det_shape") "1") "CIRCLE" "BOX"))

    (a2d:set-cfg 'dim-density    (max 0 (min 100 (atoi (get_tile "eb_dim_dens")))))
    (a2d:set-cfg 'dim-style-mode (nth (atoi (get_tile "pop_dim_style")) dimStyles))
    (setq ds nil)
    (if (= (get_tile "tog_dim_prim") "1") (setq ds (append ds '("PRIMARY"))))
    (if (= (get_tile "tog_dim_sec")  "1") (setq ds (append ds '("SECTION"))))
    (if (= (get_tile "tog_dim_det")  "1") (setq ds (append ds '("DETAIL"))))
    (if (= (get_tile "tog_dim_hole") "1") (setq ds (append ds '("HOLES"))))
    (a2d:set-cfg 'dim-scopes (a2d:pipe-join ds))

    (a2d:set-cfg 'enable-leaders  (atoi (get_tile "tog_lead_on")))
    (a2d:set-cfg 'leader-mode     (nth (atoi (get_tile "pop_lead_mode")) leadModes))
    (setq ls nil)
    (if (= (get_tile "tog_lead_prim") "1") (setq ls (append ls '("PRIMARY"))))
    (if (= (get_tile "tog_lead_sec")  "1") (setq ls (append ls '("SECTION"))))
    (a2d:set-cfg 'leader-scopes    (a2d:pipe-join ls))
    (a2d:set-cfg 'leader-dedup     (atoi (get_tile "tog_lead_dedup")))
    (a2d:set-cfg 'leader-bom-table (atoi (get_tile "tog_lead_bom")))

    (a2d:set-cfg 'ms-model-gap-ratio (max 0.2  (min 5.0  (atof (get_tile "eb_ms_gap")))))
    (a2d:set-cfg 'pack-gap-mm        (max 4.0  (min 40.0 (atof (get_tile "eb_pack_gap")))))
    (a2d:set-cfg 'cluster-gap-ratio  (max 0.05 (min 2.0  (atof (get_tile "eb_clust_gap")))))
    (a2d:set-cfg 'hatch-scale-mm     (max 0.2  (min 20.0 (atof (get_tile "eb_hatch_sc")))))
    (a2d:set-cfg 'dim-txt-h          (max 1.5  (min 8.0  (atof (get_tile "eb_dim_txth")))))
    (a2d:set-cfg 'dim-min-gap-mm     (max 4.0  (min 40.0 (atof (get_tile "eb_dim_gap")))))
  )

  (defun add-section-from-pt (px py / uMin uSpan vMin vSpan scl offX offY ih u v ax coord lbl newSec)
    (if *A2D-UI-ASM-XFORM*
      (progn
        (setq uMin  (nth 0 *A2D-UI-ASM-XFORM*) uSpan (nth 1 *A2D-UI-ASM-XFORM*)
              vMin  (nth 2 *A2D-UI-ASM-XFORM*) vSpan (nth 3 *A2D-UI-ASM-XFORM*)
              scl   (nth 4 *A2D-UI-ASM-XFORM*) offX  (nth 5 *A2D-UI-ASM-XFORM*)
              offY  (nth 6 *A2D-UI-ASM-XFORM*) ih    (nth 7 *A2D-UI-ASM-XFORM*)
              u     (+ uMin (/ (- (float px) offX) (max 1e-6 scl)))
              v     (+ vMin (/ (- (- ih (float py)) offY) (max 1e-6 scl))))
        (if (= prvPlane "XY")
          (setq ax 'Y coord v)
          (if (= prvPlane "YZ")
            (setq ax 'Y coord u)
            (setq ax 'X coord u)
          )
        )
        (setq lbl (nextLabel workSections)
              newSec (list (cons 'label lbl) (cons 'axis ax) (cons 'coord coord)
                           (cons 'flip nil) (cons 'enabled T)))
        (setq workSections (append workSections (list newSec))
              selSecIdx    (1- (length workSections)))
        (refresh-lists)
        (refresh-previews)
        (set_tile "txt_status" (strcat "Added Section " lbl "-" lbl " at " (vl-princ-to-string ax) "=" (rtos coord 2 1)))
      )
    )
  )

  (defun add-detail-from-pt (px py / uMin uSpan vMin vSpan scl offX offY ih u v lbl shp mag hw newDet)
    (if *A2D-UI-ASM-XFORM*
      (progn
        (setq uMin  (nth 0 *A2D-UI-ASM-XFORM*) uSpan (nth 1 *A2D-UI-ASM-XFORM*)
              vMin  (nth 2 *A2D-UI-ASM-XFORM*) vSpan (nth 3 *A2D-UI-ASM-XFORM*)
              scl   (nth 4 *A2D-UI-ASM-XFORM*) offX  (nth 5 *A2D-UI-ASM-XFORM*)
              offY  (nth 6 *A2D-UI-ASM-XFORM*) ih    (nth 7 *A2D-UI-ASM-XFORM*)
              u     (+ uMin (/ (- (float px) offX) (max 1e-6 scl)))
              v     (+ vMin (/ (- (- ih (float py)) offY) (max 1e-6 scl)))
              hw    (* 0.12 (max uSpan vSpan))
              lbl   (nextLabel workDetails)
              shp   (if (= (get_tile "pop_det_shape") "1") 'CIRCLE 'BOX)
              mag   (atof (nth (atoi (get_tile "pop_det_mag")) magList))
              newDet (list (cons 'label lbl) (cons 'view-id "FRONT") (cons 'shape shp)
                           (cons 'u u) (cons 'v v) (cons 'half-w hw) (cons 'half-h hw)
                           (cons 'radius hw) (cons 'mag mag) (cons 'enabled T)))
        (setq workDetails (append workDetails (list newDet))
              selDetIdx   (1- (length workDetails)))
        (refresh-lists)
        (refresh-previews)
        (set_tile "txt_status" (strcat "Added Popup Detail " lbl " (" (vl-princ-to-string shp) " " (rtos mag 2 1) "x)"))
      )
    )
  )

  ;; Dialog re-entry loop for CAD Hide-and-Pick actions
  (setq done nil act 0)
  (while (not done)
    (setq dclId (load_dialog dclPath))
    (if (or (null dclId) (< dclId 0) (not (new_dialog "a2d_main_dialog" dclId)))
      (progn
        (if (and dclId (>= dclId 0)) (unload_dialog dclId))
        (princ "\n[A2D ERR] Failed to open a2d_main_dialog.")
        (setq done T act 0)
      )
      (progn
        (sync-ui-from-cfg)
        (refresh-lists)
        (refresh-previews)

        ;; Top LISP Config Bar Callbacks
        (action_tile "pop_profile"
          "(a2d:load-profile (nth (atoi $value) *A2D-PROFILES*))
           (sync-ui-from-cfg) (refresh-previews)
           (set_tile \"txt_status\" (strcat \"Loaded Profile: \" *A2D-ACTIVE-PROFILE*))")
        (action_tile "btn_save_cfg"
          "(read-cfg-from-ui)
           (if (a2d:save-settings-lsp nil)
             (set_tile \"txt_status\" \"Saved all decisions to Config/A2D_Settings.lsp [OK]\")
             (set_tile \"txt_status\" \"Failed writing Config/A2D_Settings.lsp!\"))")
        (action_tile "btn_reload_cfg"
          "(a2d:load-all-configs) (sync-ui-from-cfg) (refresh-previews)
           (set_tile \"txt_status\" \"Reloaded all LISP config files from Config/ [OK]\")")
        (action_tile "btn_open_cfg"
          "(a2d:open-config-file \"A2D_Settings.lsp\")
           (set_tile \"txt_status\" \"Opened A2D_Settings.lsp in external editor. Edit, Save, then click Reload Config.\")")
        (action_tile "btn_import_cfg"
          "((lambda (p) (if p (progn (a2d:import-settings-lsp p) (sync-ui-from-cfg) (refresh-previews) (set_tile \"txt_status\" (strcat \"Imported: \" p)))))
            (getfiled \"Import A2D Settings LISP\" \"\" \"lsp\" 0))")
        (action_tile "btn_export_cfg"
          "((lambda (p) (if p (progn (read-cfg-from-ui) (a2d:save-settings-lsp p) (set_tile \"txt_status\" (strcat \"Exported: \" p)))))
            (getfiled \"Export Job Settings LISP\" \"A2D_Job.lsp\" \"lsp\" 1))")

        ;; Left Column Callbacks
        (foreach k '("pop_paper" "eb_cust_w" "eb_cust_h" "pop_scale_mode" "pop_fixed_scale"
                     "pop_proj_angle" "pop_tb_mode" "eb_tb_block" "tog_pdf"
                     "tog_v_front" "tog_v_top" "tog_v_right" "tog_v_left" "tog_v_back" "tog_v_bottom" "tog_v_iso"
                     "tog_hidden" "eb_hidden_tr" "tog_elev_fill" "pop_elev_mode" "eb_elev_tr"
                     "pop_color_mode" "tog_out_2d" "tog_out_3d" "pop_vs_3d")
          (action_tile k "(read-cfg-from-ui) (refresh-previews)")
        )

        ;; Center Interactive Preview & Section/Detail Callbacks
        (action_tile "btn_prv_front" "(setq prvPlane \"XZ\") (refresh-previews)")
        (action_tile "btn_prv_top"   "(setq prvPlane \"XY\") (refresh-previews)")
        (action_tile "btn_prv_right" "(setq prvPlane \"YZ\") (refresh-previews)")
        (action_tile "img_asm_preview"
          "(if (= (get_tile \"pop_click_mode\") \"1\")
             (add-detail-from-pt $x $y)
             (add-section-from-pt $x $y))")
        (action_tile "tog_auto_sec"
          "(read-cfg-from-ui)
           (if (= $value \"1\")
             (setq workSections (algo:detect-sections (cdr (assoc 'features scanData)) (cdr (assoc 'minp scanData)) (cdr (assoc 'maxp scanData)))))
           (refresh-lists) (refresh-previews)")
        (action_tile "lst_sections" "(setq selSecIdx (atoi $value)) (refresh-previews)")
        (action_tile "btn_sec_toggle"
          "(if (and workSections (< selSecIdx (length workSections)))
             (progn
               (setq workSections (util:replace-nth selSecIdx
                 (subst (cons 'enabled (not (cdr (assoc 'enabled (nth selSecIdx workSections)))))
                        (assoc 'enabled (nth selSecIdx workSections))
                        (nth selSecIdx workSections))
                 workSections))
               (refresh-lists) (refresh-previews)))")
        (action_tile "btn_sec_flip"
          "(if (and workSections (< selSecIdx (length workSections)))
             (progn
               (setq workSections (util:replace-nth selSecIdx
                 (subst (cons 'flip (not (cdr (assoc 'flip (nth selSecIdx workSections)))))
                        (assoc 'flip (nth selSecIdx workSections))
                        (nth selSecIdx workSections))
                 workSections))
               (refresh-lists) (refresh-previews)))")
        (action_tile "btn_sec_del"
          "(if (and workSections (< selSecIdx (length workSections)))
             (progn
               (setq workSections (vl-remove (nth selSecIdx workSections) workSections)
                     selSecIdx (max 0 (1- selSecIdx)))
               (refresh-lists) (refresh-previews)))")
        (action_tile "sld_sec_pos"
          "(if (and workSections (< selSecIdx (length workSections)))
             (progn
               (setq s (nth selSecIdx workSections) ax (cdr (assoc 'axis s))
                     minP (cdr (assoc 'minp scanData)) maxP (cdr (assoc 'maxp scanData)))
               (if (member ax '(X Y Z))
                 (progn
                   (setq uA (nth (cond ((= ax 'X) 0) ((= ax 'Y) 1) (T 2)) minP)
                         uB (nth (cond ((= ax 'X) 0) ((= ax 'Y) 1) (T 2)) maxP)
                         vA (+ uA (* (/ (atof $value) 100.0) (- uB uA))))
                   (setq workSections (util:replace-nth selSecIdx
                     (subst (cons 'coord vA) (assoc 'coord s) s) workSections))
                   (refresh-lists) (refresh-previews)))))")
        (action_tile "btn_pick_sec_cad" "(read-cfg-from-ui) (done_dialog 4)")

        (action_tile "tog_auto_det"
          "(read-cfg-from-ui)
           (if (= $value \"1\")
             (setq workDetails (algo:detect-details (cdr (assoc 'features scanData)) (cdr (assoc 'minp scanData)) (cdr (assoc 'maxp scanData)))))
           (refresh-lists) (refresh-previews)")
        (action_tile "lst_details" "(setq selDetIdx (atoi $value)) (refresh-previews)")
        (action_tile "pop_det_shape"
          "(read-cfg-from-ui)
           (if (and workDetails (< selDetIdx (length workDetails)))
             (progn
               (setq workDetails (util:replace-nth selDetIdx
                 (subst (cons 'shape (if (= $value \"1\") 'CIRCLE 'BOX))
                        (assoc 'shape (nth selDetIdx workDetails))
                        (nth selDetIdx workDetails))
                 workDetails))
               (refresh-lists) (refresh-previews)))")
        (action_tile "pop_det_mag"
          "(if (and workDetails (< selDetIdx (length workDetails)))
             (progn
               (setq workDetails (util:replace-nth selDetIdx
                 (subst (cons 'mag (atof (nth (atoi $value) magList)))
                        (assoc 'mag (nth selDetIdx workDetails))
                        (nth selDetIdx workDetails))
                 workDetails))
               (refresh-lists) (refresh-previews)))")
        (action_tile "btn_det_del"
          "(if (and workDetails (< selDetIdx (length workDetails)))
             (progn
               (setq workDetails (vl-remove (nth selDetIdx workDetails) workDetails)
                     selDetIdx (max 0 (1- selDetIdx)))
               (refresh-lists) (refresh-previews)))")
        (action_tile "btn_pick_det_cad" "(read-cfg-from-ui) (done_dialog 5)")

        (action_tile "btn_prev_sht" "(setq curSheetIdx (max 1 (1- curSheetIdx))) (refresh-previews)")
        (action_tile "btn_next_sht" "(setq curSheetIdx (1+ curSheetIdx)) (refresh-previews)")

        ;; Right Column: Dimension Density & Automated Leaders
        (action_tile "pop_dim_preset"
          "((lambda (pIdx / pct)
              (setq pct (nth pIdx '(nil 0 15 35 60 85 100)))
              (if pct
                (progn
                  (set_tile \"eb_dim_dens\" (itoa pct))
                  (set_tile \"sld_dim_dens\" (itoa pct))
                  (read-cfg-from-ui) (refresh-previews))))
            (atoi $value))")
        (action_tile "sld_dim_dens"
          "(set_tile \"eb_dim_dens\" $value) (set_tile \"pop_dim_preset\" \"0\")
           (read-cfg-from-ui) (refresh-previews)")
        (action_tile "eb_dim_dens"
          "(set_tile \"sld_dim_dens\" (itoa (max 0 (min 100 (atoi $value)))))
           (set_tile \"pop_dim_preset\" \"0\")
           (read-cfg-from-ui) (refresh-previews)")
        (foreach k '("pop_dim_style" "tog_dim_prim" "tog_dim_sec" "tog_dim_det" "tog_dim_hole"
                     "tog_lead_on" "pop_lead_mode" "tog_lead_prim" "tog_lead_sec" "tog_lead_dedup" "tog_lead_bom"
                     "eb_ms_gap" "eb_pack_gap" "eb_clust_gap" "eb_hatch_sc" "eb_dim_txth" "eb_dim_gap")
          (action_tile k "(read-cfg-from-ui) (refresh-previews)")
        )

        ;; Standalone Toolset Quick Launchers
        (action_tile "btn_tool_proj"  "(read-cfg-from-ui) (done_dialog 6)")
        (action_tile "btn_tool_sect"  "(read-cfg-from-ui) (done_dialog 7)")
        (action_tile "btn_tool_det"   "(read-cfg-from-ui) (done_dialog 8)")
        (action_tile "btn_tool_dim"   "(read-cfg-from-ui) (done_dialog 9)")
        (action_tile "btn_tool_lead"  "(read-cfg-from-ui) (done_dialog 10)")
        (action_tile "btn_tool_sheet" "(read-cfg-from-ui) (done_dialog 11)")

        ;; Bottom Action Buttons
        (action_tile "btn_run_auto" "(read-cfg-from-ui) (done_dialog 1)")
        (action_tile "btn_run_step" "(read-cfg-from-ui) (done_dialog 2)")
        (action_tile "cancel"       "(done_dialog 0)")

        (setq act (start_dialog))
        (unload_dialog dclId)
        (setq dclId nil)

        (cond
          ((= act 0) (setq done T))
          ((= act 4) ;; Hide-and-Pick 2-point Section Cut in CAD
            (setq ptA (getpoint "\n[A2D] Pick first point of custom Section Cut in Model Space: "))
            (if ptA (setq ptB (getpoint ptA "\nPick second point of Section Cut: ")))
            (if (and ptA ptB)
              (progn
                (setq lbl (nextLabel workSections))
                (setq workSections
                  (append workSections
                    (list (list (cons 'label lbl) (cons 'axis 'CUSTOM) (cons 'coord 0.0)
                                (cons 'p1 ptA) (cons 'p2 ptB) (cons 'flip nil) (cons 'enabled T)))))
                (setq selSecIdx (1- (length workSections)))
              )
            )
          )
          ((= act 5) ;; Hide-and-Draw Detail Box in CAD
            (setq ptA (getpoint "\n[A2D] Pick first corner of Popup Detail Box in Model Space: "))
            (if ptA (setq ptB (getcorner ptA "\nPick opposite corner of Popup Detail Box: ")))
            (if (and ptA ptB)
              (progn
                (setq lbl (nextLabel workDetails)
                      uA  (* 0.5 (+ (car ptA) (car ptB)))
                      vA  (* 0.5 (+ (cadr ptA) (cadr ptB)))
                      uB  (max 5.0 (* 0.5 (abs (- (car ptB) (car ptA)))))
                      vB  (max 5.0 (* 0.5 (abs (- (cadr ptB) (cadr ptA))))))
                (setq workDetails
                  (append workDetails
                    (list (list (cons 'label lbl) (cons 'view-id "FRONT")
                                (cons 'shape (if (= (strcase (vl-princ-to-string (a2d:cfg 'detail-shape))) "CIRCLE") 'CIRCLE 'BOX))
                                (cons 'u uA) (cons 'v vA) (cons 'half-w uB) (cons 'half-h vB)
                                (cons 'radius (max uB vB)) (cons 'mag (a2d:cfg 'detail-default-mag))
                                (cons 'enabled T)))))
                (setq selDetIdx (1- (length workDetails)))
              )
            )
          )
          (T (setq done T))
        )
      )
    )
  )

  ;; Dispatch Selected Final Action
  (cond
    ((= act 1)
      (a2d:run-pipeline entVlaList
        (list (cons 'sections (vl-remove-if-not (function (lambda (x) (cdr (assoc 'enabled x)))) workSections))
              (cons 'details  (vl-remove-if-not (function (lambda (x) (cdr (assoc 'enabled x)))) workDetails))))
    )
    ((= act 2) (if (fboundp 'c:A2D-STEP) (c:A2D-STEP) (a2d:run-pipeline entVlaList nil)))
    ((= act 6) (c:A2D-PROJ))
    ((= act 7) (c:A2D-SECT))
    ((= act 8) (c:A2D-DET))
    ((= act 9) (c:A2D-DIM))
    ((= act 10) (c:A2D-LEAD))
    ((= act 11) (c:A2D-SHEET))
  )
  (princ)
)

(defun c:AUTO2D () (c:A2D))

(princ)
