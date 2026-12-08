;;; ============================================================================
;;; 04_A2D_Section_Engine.lsp - Generalized ACIS X/Y/Z/2-Point Section Engine
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3 - Section Cut Toolset Seam (C:A2D-SECT)
;;; ============================================================================

(vl-load-com)

;; Compute camera view direction & cut origin point p0 from any secSpec:
;;   axis: 'X | 'Y | 'Z | 'CUSTOM
;;   flip: T or nil
(defun sec:resolve-plane (secSpec origin / axis coord flip p1 p2 tVec vdir p0)
  (setq axis  (cdr (assoc 'axis secSpec))
        coord (cdr (assoc 'coord secSpec))
        flip  (cdr (assoc 'flip secSpec)))
  (cond
    ((= axis 'X)
      (setq vdir (if flip '(-1.0 0.0 0.0) '(1.0 0.0 0.0))
            p0   (list (float coord) (cadr origin) (caddr origin)))
    )
    ((= axis 'Z)
      (setq vdir (if flip '(0.0 0.0 -1.0) '(0.0 0.0 1.0))
            p0   (list (car origin) (cadr origin) (float coord)))
    )
    ((= axis 'PLANE)
      (setq vdir (vnorm (if (cdr (assoc 'vdir secSpec)) (cdr (assoc 'vdir secSpec)) '(0.0 -1.0 0.0)))
            p0   (if (cdr (assoc 'p0 secSpec)) (cdr (assoc 'p0 secSpec)) origin))
      (if flip (setq vdir (v* vdir -1.0)))
    )
    ((= axis 'CUSTOM)
      (setq p1   (cdr (assoc 'p1 secSpec))
            p2   (cdr (assoc 'p2 secSpec))
            tVec (vnorm (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) 0.0)))
      (if (< (vlen tVec) 1e-6) (setq tVec '(1.0 0.0 0.0)))
      (setq vdir (list (- (cadr tVec)) (car tVec) 0.0))
      (if flip (setq vdir (v* vdir -1.0)))
      (setq p0 (list (* 0.5 (+ (car p1) (car p2)))
                     (* 0.5 (+ (cadr p1) (cadr p2)))
                     (caddr origin)))
    )
    (T ;; 'Y (Longitudinal Front-facing cut)
      (setq vdir (if flip '(0.0 1.0 0.0) '(0.0 -1.0 0.0))
            p0   (list (car origin) (float coord) (caddr origin)))
    )
  )
  (list vdir p0)
)

;; Evaluate signed distance interval [dMin, dMax] of a 3D bbox relative to plane (p0, zAx)
(defun sec:bbox-signed-range (bb p0 zAx / p1 p2 xs ys zs x y z d dMin dMax)
  (setq p1 (car bb) p2 (cadr bb)
        xs (list (car p1) (car p2))
        ys (list (cadr p1) (cadr p2))
        zs (list (caddr p1) (caddr p2))
        dMin nil)
  (foreach x xs
    (foreach y ys
      (foreach z zs
        (setq d (vdot (v- (list x y z) p0) zAx))
        (if (null dMin)
          (setq dMin d dMax d)
          (setq dMin (min dMin d) dMax (max dMax d))
        )
      )
    )
  )
  (list dMin dMax)
)

;; Pure Native ACIS Full Section Cut Geometry Generator in Model Space (centered at origin):
;;   1. vla-SectionSolid -> Exact cut face Regions carrying each solid's own color (or ByLayer)
;;   2. vla-SliceSolid + colored SOLPROF -> True colored background edges behind cut plane
;; Supports X, Y, Z horizontal plan cuts, flipped views, and arbitrary 2-point angled cuts!
(defun native:build-section-ms-geometry (doc mspace scratchLay solids secSpec origin /
                                         planeInfo vdir p0 basis xAx yAx zAx tMat
                                         pt1 pt2 pt3 regions bgSolids s sCol bb dr dMin dMax
                                         solidThick faceEps regRes regBB areaRes clone cBB cP1 cP2
                                         bgEnts secLay byLayerMode
                                         solidHandles netRes cutHList bgHList skipCnt h en obj)
  (setq planeInfo   (sec:resolve-plane secSpec origin)
        vdir        (car planeInfo)
        p0          (cadr planeInfo)
        basis       (math:view-basis vdir)
        xAx         (car basis)
        yAx         (cadr basis)
        zAx         (caddr basis)
        tMat        (math:world-to-basis-tmatrix origin basis)
        secLay      (a2d:layer-name "SECTION")
        byLayerMode (= (strcase (vl-princ-to-string (a2d:cfg 'color-mode))) "BYLAYER")
        regions     nil
        bgSolids    nil)

  ;; Fast crash-proof .NET ACIS section & slice path (validates Solid3d.IsNull + Volume > 1e-6,
  ;; isolates temp background clones on _A2D_TEMP_WORK + A2D_TEMP_DEBRIS XRecord!)
  (if (and solids (fboundp 'CadSetup:A2dSectionSlice))
    (progn
      (setq solidHandles nil)
      (foreach s solids
        (if (util:live-vla-p s)
          (progn
            (setq h (vl-catch-all-apply 'vla-get-Handle (list s)))
            (if (and h (not (vl-catch-all-error-p h)))
              (setq solidHandles (cons h solidHandles))
            )
          )
        )
      )
      (setq solidHandles (reverse solidHandles))
      (if solidHandles
        (progn
          (setq netRes (vl-catch-all-apply 'CadSetup:A2dSectionSlice
                         (list solidHandles p0 xAx yAx zAx origin (if byLayerMode 1 0) secLay)))
          (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (>= (length netRes) 3))
            (progn
              (setq cutHList (nth 0 netRes)
                    bgHList  (nth 1 netRes)
                    skipCnt  (nth 2 netRes))
              (foreach h cutHList
                (if (and (setq en (handent h))
                         (util:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
                  (setq regions (cons obj regions))
                )
              )
              (foreach h bgHList
                (if (and (setq en (handent h))
                         (util:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
                  (setq bgSolids        (cons obj bgSolids)
                        *A2D-TEMP-ENTS* (cons obj *A2D-TEMP-ENTS*))
                )
              )
              (setq regions  (reverse regions)
                    bgSolids (reverse bgSolids))
              (if (and (numberp skipCnt) (> skipCnt 0))
                (princ (strcat "\n      [A2D-ACIS] Skipped " (itoa skipCnt) " degenerate/sliver solid(s) safely."))
              )
            )
            (setq netRes nil)
          )
        )
      )
    )
    (setq netRes nil)
  )

  ;; Legacy COM fallback (only when DotNet_A2dEngine is not loaded)
  (if (and solids (null netRes))
    (progn
      ;; Right-hand rule: (p2 - p1) x (p3 - p1) = yAx x xAx = -zAx (points into kept background)
      ;; Use 100-unit baseline vectors so ACIS plane normal remains numerically exact at large world coords
      (setq pt1 (vlax-3d-point p0)
            pt2 (vlax-3d-point (v+ p0 (v* yAx 100.0)))
            pt3 (vlax-3d-point (v+ p0 (v* xAx 100.0))))

      (foreach s solids
        (setq bb (geom:get-bbox s))
        (if bb
          (progn
            (setq sCol       (if byLayerMode nil (color:resolve-vla doc s nil nil))
                  dr         (sec:bbox-signed-range bb p0 zAx)
                  dMin       (car dr)
                  dMax       (cadr dr)
                  solidThick (max 1e-4 (- dMax dMin))
                  faceEps    (max 0.05 (* 1e-3 solidThick)))

            ;; 1. Exact ACIS Cut Face Region ONLY when solid strictly straddles cutting plane
            (if (and (< dMin (- faceEps)) (> dMax faceEps))
              (progn
                (setq regRes (vl-catch-all-apply 'vla-SectionSolid (list s pt1 pt2 pt3)))
                (if (and (util:live-vla-p regRes)
                         (= (vla-get-ObjectName regRes) "AcDbRegion"))
                  (progn
                    ;; Validate non-empty ACIS region via GetBoundingBox BEFORE querying Area
                    (setq regBB (geom:get-bbox regRes))
                    (if regBB
                      (progn
                        (setq areaRes (vl-catch-all-apply 'vla-get-Area (list regRes)))
                        (if (and (numberp areaRes) (> areaRes 1e-6))
                          (progn
                            (vl-catch-all-apply 'vla-TransformBy (list regRes tMat))
                            (setq regBB (geom:get-bbox regRes))
                            (if regBB
                              (vl-catch-all-apply 'vla-Move
                                (list regRes (vlax-3d-point 0.0 0.0 (caddr (car regBB)))
                                             (vlax-3d-point 0.0 0.0 0.0)))
                            )
                            (vl-catch-all-apply 'vla-put-Layer (list regRes secLay))
                            (if sCol
                              (color:apply-vla regRes sCol)
                              (vl-catch-all-apply 'vla-put-Color (list regRes acByLayer))
                            )
                            (setq regions (cons regRes regions))
                          )
                          (util:safe-delete regRes)
                        )
                      )
                      (util:safe-delete regRes)
                    )
                  )
                )
              )
            )

            ;; 2. Background solid behind cut plane (-zAx side) via ACIS vla-SliceSolid
            (cond
              ;; Entirely behind (or touching behind) cut plane -> keep full clone without slicing
              ((<= dMax faceEps)
                (setq clone (vl-catch-all-apply 'vla-Copy (list s)))
                (if (util:live-vla-p clone)
                  (progn
                    (if sCol (color:apply-vla clone sCol))
                    (setq bgSolids (cons clone bgSolids)
                          *A2D-TEMP-ENTS* (cons clone *A2D-TEMP-ENTS*))
                  )
                )
              )
              ;; Strictly straddles cut plane -> slice clone, keeping -zAx background side
              ;; Validate residual solid via GetBoundingBox (NEVER vla-get-Volume on null ACIS body!)
              ((and (< dMin (- faceEps)) (> dMax faceEps))
                (setq clone (vl-catch-all-apply 'vla-Copy (list s)))
                (if (util:live-vla-p clone)
                  (progn
                    (if sCol (color:apply-vla clone sCol))
                    (if (not (vl-catch-all-error-p
                               (vl-catch-all-apply 'vla-SliceSolid (list clone pt1 pt2 pt3 :vlax-false))))
                      (if (and (util:live-vla-p clone)
                               (setq cBB (geom:get-bbox clone))
                               (setq cP1 (car cBB) cP2 (cadr cBB))
                               (> (max (- (car cP2) (car cP1))
                                       (- (cadr cP2) (cadr cP1))
                                       (- (caddr cP2) (caddr cP1)))
                                  1e-3))
                        (progn
                          (if sCol (color:apply-vla clone sCol))
                          (setq bgSolids (cons clone bgSolids)
                                *A2D-TEMP-ENTS* (cons clone *A2D-TEMP-ENTS*))
                        )
                        (util:safe-delete clone)
                      )
                      (util:safe-delete clone)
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

  ;; Project sliced background edges via colored SOLPROF + A2D-ELEVATION background fills
  ;; (passing section cut-face 'regions' so OCCLUDED mode cleanly subtracts cut faces from background!)
  (setq bgEnts nil)
  (if bgSolids
    (progn
      (setq bgEnts (native:run-solprof-ex doc mspace scratchLay bgSolids nil origin vdir regions))
      (foreach s bgSolids (util:safe-delete s))
    )
  )

  (append bgEnts regions)
)

;; Transfer pre-built 1:1 section entities into Paper Space (kept for compatibility; regions only, no projection-time hatching)
(defun native:place-section-in-pspace (doc pspace allMS sc targetCtr)
  (geom:center-ms-ents allMS)
  (native:place-view-in-pspace doc pspace allMS sc targetCtr)
)

(defun native:generate-section-in-pspace (doc mspace pspace scratchLay solids secSpec
                                          origin sc targetCtr / allMS)
  (setq allMS (native:build-section-ms-geometry doc mspace scratchLay solids secSpec origin))
  (native:place-section-in-pspace doc pspace allMS sc targetCtr)
)

;; Unified Attributed Section Cut Symbol Block Renderer:
;; Draws ONE combined block containing the red cutting plane line, two crisp 90-degree
;; turning red flags pointing in the viewing direction, and two "#" code attributes
;; oriented strictly perpendicular to and facing the flag!
(defun draft:draw-cut-line-impl (targetSpace parentCtr parentW parentH secSpec origin sc
                                 symScale blkHandle viewId /
                                 doc axis coord flip lbl extNear extFar
                                 cutX cutY yTop yBot xL xR dirSgn p1 p2 u1 u2 tV nV
                                 ptA ptB viewNorm blkObj)
  (setq doc     (vla-get-ActiveDocument (vlax-get-acad-object))
        axis    (cdr (assoc 'axis secSpec))
        coord   (cdr (assoc 'coord secSpec))
        flip    (cdr (assoc 'flip secSpec))
        lbl     (cdr (assoc 'label secSpec))
        extNear (* 5.5 symScale)
        extFar  (* 7.5 symScale)
        dirSgn  (if flip 1.0 -1.0))

  (cond
    ((= axis 'X)
      ;; Vertical cutting plane on Front View; 90-deg flags turn in viewing direction (-X default, +X if flip)
      (setq cutX     (+ (car parentCtr) (* sc (- coord (car origin))))
            yTop     (+ (cadr parentCtr) (* 0.5 parentH) extFar)
            yBot     (- (cadr parentCtr) (* 0.5 parentH) extNear)
            ptA      (list cutX yBot)
            ptB      (list cutX yTop)
            viewNorm (list dirSgn 0.0))
    )
    ((= axis 'Z)
      ;; Horizontal Plan Cut on Front View; 90-deg flags turn DOWN (-Z default) or UP (+Z if flip)
      (setq cutY     (+ (cadr parentCtr) (* sc (- coord (caddr origin))))
            xL       (- (car parentCtr) (* 0.5 parentW) extNear)
            xR       (+ (car parentCtr) (* 0.5 parentW) extFar)
            dirSgn   (if flip 1.0 -1.0)
            ptA      (list xL cutY)
            ptB      (list xR cutY)
            viewNorm (list 0.0 dirSgn))
    )
    ((= axis 'CUSTOM)
      ;; 2-Point Arbitrary Cut on Top View
      (setq p1 (cdr (assoc 'p1 secSpec))
            p2 (cdr (assoc 'p2 secSpec))
            u1 (list (+ (car parentCtr) (* sc (- (car p1) (car origin))))
                     (+ (cadr parentCtr) (* sc (- (cadr p1) (cadr origin)))))
            u2 (list (+ (car parentCtr) (* sc (- (car p2) (car origin))))
                     (+ (cadr parentCtr) (* sc (- (cadr p2) (cadr origin)))))
            tV (vnorm (list (- (car u2) (car u1)) (- (cadr u2) (cadr u1)) 0.0)))
      (if (< (vlen tV) 1e-6) (setq tV '(1.0 0.0 0.0)))
      (setq nV (list (- (cadr tV)) (car tV) 0.0))
      (if flip (setq nV (v* nV -1.0)))
      ;; Note: nV = vdir = camera side; viewing direction (kept half) is -nV!
      (setq ptA      u1
            ptB      u2
            viewNorm (list (- (car nV)) (- (cadr nV))))
    )
    (T ;; 'Y Horizontal cut on Top View; 90-deg flags turn +Y default, -Y if flip
      (setq cutY     (+ (cadr parentCtr) (* sc (- coord (cadr origin))))
            xL       (- (car parentCtr) (* 0.5 parentW) extNear)
            xR       (+ (car parentCtr) (* 0.5 parentW) extFar)
            dirSgn   (if flip -1.0 1.0)
            ptA      (list xL cutY)
            ptB      (list xR cutY)
            viewNorm (list 0.0 dirSgn))
    )
  )

  (setq blkObj (sym:place-section-symbol-block doc targetSpace ptA ptB viewNorm lbl symScale blkHandle nil))
  (if (and blkObj blkHandle)
    (a2d:tag-anno-view blkObj blkHandle (if viewId viewId "CUTLINE"))
  )
  (if blkObj (list blkObj) nil)
)

(defun draft:draw-cut-line (pspace parentCtr parentW parentH secSpec origin sc)
  (draft:draw-cut-line-impl pspace parentCtr parentW parentH secSpec origin sc 1.0 nil nil)
)

(defun draft:draw-cut-line-ms (mspace parentCtr parentW parentH secSpec origin sheetScale blkHandle viewId)
  (draft:draw-cut-line-impl mspace parentCtr parentW parentH secSpec origin 1.0
                            (/ 1.0 (max 1e-6 sheetScale)) blkHandle viewId)
)

;; Standalone Toolset Command: C:A2D-SECT
;; Lets user pick any 1:1 view (or 3D solid), define X/Y/Z/2-Point cut + Flip, and place 1:1 Section View.
(defun c:A2D-SECT ( / *error* doc mspace oldCmd oldOs oldLay scratchLay
                      fr meta ownerHandle viewId planeMode targetScale origin3d msCenter
                      bX bY viewW viewH ss3d entVlaList i modeKw ptA ptB flipKw lbl
                      secSpec placePt decomp allTemp solids others secEnts dims secW secH
                      planeInfo secBas sLay blkPrefix clean-up)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER")
        scratchLay "_A2D_SCRATCH_SECT")

  (defun clean-up (/ sL obj)
    (foreach obj *A2D-SOLPROF-TMP* (util:safe-delete obj))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (setq sL (sheet:find-layout scratchLay))
    (if (util:live-vla-p sL)
      (progn (vl-catch-all-apply 'setvar (list "CTAB" "Model")) (util:safe-delete sL))
    )
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-end doc)
  )

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-SECT Error]: " msg))
    )
    (clean-up)
    (a2d:undo-reset doc)
    (princ)
  )

  (setq fr (a2d:pick-view-frame "\n[A2D-SECT] Click inside a 1:1 Model Space view (or Enter to select 3D solids): "))
  (if fr
    (progn
      (setq meta        (nth 1 fr)
            ownerHandle (cdr (assoc 'owner meta))
            viewId      (cdr (assoc 'view-id meta))
            planeMode   (cdr (assoc 'plane-mode meta))
            targetScale (cdr (assoc 'scale meta))
            origin3d    (cdr (assoc 'origin3d meta))
            msCenter    (cdr (assoc 'ms-center meta))
            bX          (cdr (assoc 'basis-x meta))
            bY          (cdr (assoc 'basis-y meta))
            viewW       (cdr (assoc 'view-w meta))
            viewH       (cdr (assoc 'view-h meta)))
      (if (wcmatch ownerHandle "GRP_*")
        (setq ss3d (ssget "_X" '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>"))))
        (if (handent ownerHandle)
          (setq ss3d (ssadd (handent ownerHandle)))
        )
      )
    )
    (progn
      (princ "\n[A2D-SECT] Select 3D Block(s) or Solid(s): ")
      (setq ss3d        (ssget '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
            targetScale (a2d:parse-scale-str (a2d:cfg 'fixed-scale))
            planeMode   "XY"
            bX          '(1.0 0.0 0.0)
            bY          '(0.0 1.0 0.0))
    )
  )

  (if (or (null ss3d) (= (sslength ss3d) 0))
    (progn (princ "\n[A2D-SECT] No 3D source geometry found.") (princ))
    (progn
      (setq entVlaList nil i 0)
      (while (< i (sslength ss3d))
        (setq entVlaList (cons (vlax-ename->vla-object (ssname ss3d i)) entVlaList))
        (setq i (1+ i))
      )
      (setq entVlaList (reverse entVlaList))
      (if (null ownerHandle) (setq ownerHandle (vla-get-Handle (car entVlaList))))

      (initget "AxisX AxisY PlanZ 2Points")
      (setq modeKw (getkword "\nCut mode [AxisX/AxisY/PlanZ/2Points] <2Points>: "))
      (if (or (null modeKw) (= modeKw "")) (setq modeKw "2Points"))

      (setq secSpec nil)
      (cond
        ((= modeKw "2Points")
          (setq ptA (getpoint "\nPick first point of cut line: "))
          (if ptA (setq ptB (getpoint ptA "\nPick second point of cut line: ")))
          (if (and ptA ptB)
            (progn
              (if msCenter
                (setq ptA (v+ origin3d (v+ (v* bX (- (car ptA) (car msCenter))) (v* bY (- (cadr ptA) (cadr msCenter)))))
                      ptB (v+ origin3d (v+ (v* bX (- (car ptB) (car msCenter))) (v* bY (- (cadr ptB) (cadr msCenter))))))
              )
              (setq secSpec (list (cons 'axis 'CUSTOM) (cons 'coord 0.0) (cons 'p1 ptA) (cons 'p2 ptB)))
            )
          )
        )
        (T
          (setq ptA (getpoint "\nPick cut position point: "))
          (if ptA
            (progn
              (if msCenter
                (setq ptA (v+ origin3d (v+ (v* bX (- (car ptA) (car msCenter))) (v* bY (- (cadr ptA) (cadr msCenter))))))
              )
              (cond
                ((= modeKw "AxisX") (setq secSpec (list (cons 'axis 'X) (cons 'coord (car ptA)))))
                ((= modeKw "AxisY") (setq secSpec (list (cons 'axis 'Y) (cons 'coord (cadr ptA)))))
                (T                  (setq secSpec (list (cons 'axis 'Z) (cons 'coord (caddr ptA)))))
              )
            )
          )
        )
      )

      (if secSpec
        (progn
          (initget "Yes No")
          (setq flipKw (getkword "\nFlip viewing direction? [Yes/No] <No>: "))
          (setq lbl (getstring "\nSection label <A>: "))
          (if (or (null lbl) (= lbl "")) (setq lbl "A"))
          (setq lbl (strcase lbl))
          (setq secSpec (append (list (cons 'label lbl) (cons 'flip (= flipKw "Yes"))) secSpec))
          (setq placePt (getpoint "\nSpecify 1:1 Model Space placement center for Section View: "))
          (if placePt
            (progn
              (a2d:undo-start doc)
              (setvar "CMDECHO" 0)
              (setvar "OSMODE" 0)
              (setvar "CTAB" "Model")
              (draft:ensure-layers doc)

              (setq decomp  (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
                    allTemp (car decomp)
                    *A2D-TEMP-ENTS* allTemp
                    solids  (cadr decomp))
              (if (null origin3d)
                (setq origin3d (v* (v+ (car (geom:group-bbox allTemp)) (cadr (geom:group-bbox allTemp))) 0.5))
              )

              (sheet:create-layout doc scratchLay nil)
              (command "_.PSPACE")
              (command "_.ZOOM" "_Window" '(0.0 0.0 0.0) '(200.0 200.0 0.0))
              (command "_.MVIEW" '(10.0 10.0) '(190.0 190.0))
              (command "_.MVIEW" "_ON" (entlast) "")
              (command "_.ZOOM" "_Extents")

              (setq blkPrefix (util:sanitize-block-prefix (util:resolve-input-block-name entVlaList))
                    secEnts   (native:build-section-ms-geometry doc mspace scratchLay solids secSpec origin3d)
                    dims      (geom:center-ms-ents secEnts)
                    secW      (if dims (car dims) 100.0)
                    secH      (if dims (cadr dims) 100.0))
              (ms2d:place-1to1-view-named doc mspace secEnts placePt targetScale ownerHandle nil
                blkPrefix lbl "SECTION")

              (setq planeInfo (sec:resolve-plane secSpec origin3d)
                    secBas    (math:view-basis (car planeInfo)))
              (a2d:create-view-frame mspace ownerHandle
                (strcat "SEC_" lbl)
                (strcat "SEC_" (vl-princ-to-string (cdr (assoc 'axis secSpec))))
                targetScale origin3d placePt secW secH (car secBas) (cadr secBas))
              (sym:place-title-block doc mspace
                (list (car placePt) (- (cadr placePt) (* 0.5 secH) (/ 8.5 (max 1e-6 targetScale))))
                lbl "SECTION" (/ 1.0 (max 1e-6 targetScale)) ownerHandle (strcat "SEC_" lbl "_TITLE"))

              (if msCenter
                (draft:draw-cut-line-ms mspace msCenter viewW viewH secSpec origin3d targetScale ownerHandle viewId)
              )
              (draft:hide-vpframe-layer doc)

              (clean-up)
              (setvar "CTAB" "Model")
              (princ (strcat "\n[A2D-SECT OK] Created 1:1 Section " lbl "-" lbl " in Model Space."))
            )
          )
        )
      )
    )
  )
  (princ)
)

(princ)
