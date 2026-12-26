;;; ============================================================================
;;; 08_SCA2D_Section_Detail_Engine.lsp - Planar ACIS Sections & XCLIP Details
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Named-Block Planar ACIS Section & Multi-Block Detail Engine
;;; Commands : SC2D-SECT, SC2D-DET
;;; Fixes    :
;;;   - Parses SolidCraft extra-spec (axis, flip, ratio, line, radius, center)
;;;   - Background solids projected cleanly onto WCS XY plane via run-solprof-raw
;;;   - Elevation fills receive cutRegions as occluders (zero overlap!)
;;;   - Packages Section cut + bg visible + bg hidden + elev fill into named blocks
;;;     with SCA2D_VIEW_TAG & proper DrawOrder (ELEV bottom, SECTION top)
;;;   - Multi-block XCLIP Details clone ALL parent role blocks (VISIBLE + HIDDEN +
;;;     SECTION + ELEVATION) using exact 3D-gizmo-to-2D-parent projection!
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: PLANAR SECTION SPEC PARSER & ACIS SECTION ENGINE
;;; ----------------------------------------------------------------------------

;; Parse key=val;key=val string from SolidCraft extra-spec -> alist
;; Handles RADIUS (real), CENTER (x,y), plus generic key=val strings cleanly
(defun scproj:parse-extra-spec (specStr / parts p kv k v xy out)
  (setq out nil)
  (if (and specStr (= (type specStr) 'STR) (> (strlen specStr) 0))
    (foreach p (sca2d:str-split specStr ";")
      (setq kv (sca2d:str-split p "="))
      (if (= (length kv) 2)
        (progn
          (setq k (strcase (vl-string-trim " \t" (nth 0 kv)))
                v (vl-string-trim " \t" (nth 1 kv)))
          (cond
            ((= k "RADIUS")
             (if (> (atof v) 0.0) (setq out (cons (cons 'radius (atof v)) out))))
            ((= k "CENTER")
             (setq xy (sca2d:str-split v ","))
             (if (= (length xy) 2)
               (setq out (cons (cons 'center (list (atof (nth 0 xy)) (atof (nth 1 xy)))) out))
             ))
            (T (setq out (cons (cons k v) out)))
          )
        )
      )
    )
  )
  (reverse out)
)

;; Resolve (vdir p0) from a secSpec alist:
;;   axis: 'X | 'Y | 'Z | 'CUSTOM | 'GIZMO
(defun scproj:resolve-section-plane (secSpec origin3d / axis coord flip p1 p2 tVec vdir p0 gObj normV)
  (setq axis  (cdr (assoc 'axis secSpec))
        coord (cdr (assoc 'coord secSpec))
        flip  (cdr (assoc 'flip secSpec)))
  (cond
    ((and (eq axis 'GIZMO) (sca2d:live-vla-p (cdr (assoc 'gizmo-obj secSpec))))
     (setq gObj  (cdr (assoc 'gizmo-obj secSpec))
           p0    (sca2d:variant-safearray->list (vla-get-InsertionPoint gObj))
           normV (sca2d:variant-safearray->list (vla-get-Normal gObj))
           vdir  (scmath:vnorm (if normV normV '(1.0 0.0 0.0))))
     (if flip (setq vdir (scmath:v* vdir -1.0)))
    )
    ((eq axis 'X)
     (setq vdir (if flip '(-1.0 0.0 0.0) '(1.0 0.0 0.0))
           p0   (list (float (if (numberp coord) coord (car origin3d)))
                      (float (cadr origin3d))
                      (float (caddr origin3d))))
    )
    ((eq axis 'Z)
     (setq vdir (if flip '(0.0 0.0 -1.0) '(0.0 0.0 1.0))
           p0   (list (float (car origin3d))
                      (float (cadr origin3d))
                      (float (if (numberp coord) coord (caddr origin3d)))))
    )
    ((and (eq axis 'CUSTOM) (cdr (assoc 'p1 secSpec)) (cdr (assoc 'p2 secSpec)))
     (setq p1   (cdr (assoc 'p1 secSpec))
           p2   (cdr (assoc 'p2 secSpec))
           tVec (scmath:vnorm (list (- (float (car p2)) (float (car p1)))
                                    (- (float (cadr p2)) (float (cadr p1)))
                                    0.0))
           vdir (list (- (cadr tVec)) (car tVec) 0.0))
     (if flip (setq vdir (scmath:v* vdir -1.0)))
     (setq p0 (list (* 0.5 (+ (float (car p1)) (float (car p2))))
                    (* 0.5 (+ (float (cadr p1)) (float (cadr p2))))
                    (float (caddr origin3d))))
    )
    (T ;; 'Y
     (setq vdir (if flip '(0.0 1.0 0.0) '(0.0 -1.0 0.0))
           p0   (list (float (car origin3d))
                      (float (if (numberp coord) coord (cadr origin3d)))
                      (float (caddr origin3d))))
    )
  )
  (list vdir p0)
)

;; Industrial Planar ACIS Section Builder & Named Block Packager:
;;   1. Slices valid solids with CadSetup:ScA2dSectionSlice (background kept on -zAx)
;;   2. Projects background solids via scproj:run-solprof-raw (exact same origin3d & basis!)
;;   3. Optionally builds background Elevation Fills using cutRegions as occluders!
;;   4. Re-centers all pieces together to (0,0,0) and packages into named blocks:
;;        <Prefix>_<Code>_<Title>_SCA2D-SECTION   (TOP DrawOrder)
;;        <Prefix>_<Code>_<Title>_SCA2D-VISIBLE
;;        <Prefix>_<Code>_<Title>_SCA2D-HIDDEN    (if showHiddenP)
;;        <Prefix>_<Code>_<Title>_SCA2D-ELEVATION (BOTTOM DrawOrder)
;; Returns alist: ((blocks ...) (sec-blk ...) (vis-blk ...) (hid-blk ...) (elev-blk ...)
;;                 (width . vw) (height . vh) (shift-x . shX) (shift-y . shY) (vdir . vdir) (p0 . p0))
(defun scproj:build-section-and-package (doc mspace normSolids refSolids secSpec origin3d msCenter
                                         showHiddenP doElevFill elevMode blkPrefix viewCode viewTitle scaleVal ownerHandle /
                                         planeInfo vdir p0 basis xAx yAx zAx handles refHandles secLay visLay hidLay refLay elevLay
                                         byLayerMode netRes cutHs bgHs refNetRes refBgHs refBgSolids refProj refPv
                                         h en obj cutRegs bgSolids
                                         bgProj pvObj phObj elevRegs allRaw bb shX shY vw vh
                                         secBlk visBlk hidBlk refBlk elevBlk blocks ltSc)
  (setq normSolids (vl-remove-if-not 'sca2d:live-vla-p normSolids)
        refSolids  (vl-remove-if-not 'sca2d:live-vla-p refSolids))
  (if (or (null normSolids) (not (fboundp 'CadSetup:ScA2dSectionSlice)))
    (list (cons 'blocks nil) (cons 'width 200.0) (cons 'height 200.0) (cons 'shift-x 0.0) (cons 'shift-y 0.0))
    (progn
      (setq planeInfo   (scproj:resolve-section-plane secSpec origin3d)
            vdir        (car planeInfo)
            p0          (cadr planeInfo)
            basis       (scmath:view-basis vdir)
            xAx         (car basis) yAx (cadr basis) zAx (caddr basis)
            handles     (mapcar 'vla-get-Handle normSolids)
            refHandles  (if refSolids (mapcar 'vla-get-Handle refSolids) nil)
            secLay      (sca2d:layer-name "SECTION")
            visLay      (sca2d:layer-name "VISIBLE")
            hidLay      (sca2d:layer-name "HIDDEN")
            refLay      (sca2d:layer-name "REF")
            elevLay     (sca2d:layer-name "ELEVATION")
            byLayerMode (= (strcase (vl-princ-to-string (sca2d:cfg 'color-mode))) "BYLAYER")
            ltSc        (/ 0.55 (max 1e-4 (if (and (numberp scaleVal) (> scaleVal 0.0)) (float scaleVal) 0.05)))
            netRes      (vl-catch-all-apply 'CadSetup:ScA2dSectionSlice
                          (list handles p0 xAx yAx zAx origin3d (if byLayerMode 1 0) secLay))
            cutRegs     nil
            bgSolids    nil
            refBgSolids nil)

      (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (>= (length netRes) 2))
        (progn
          (setq cutHs (nth 0 netRes)
                bgHs  (nth 1 netRes))
          (foreach h cutHs
            (if (and (setq en (handent h))
                     (sca2d:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
              (setq cutRegs (cons obj cutRegs))
            )
          )
          (foreach h bgHs
            (if (and (setq en (handent h))
                     (sca2d:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
              (setq bgSolids (cons obj bgSolids))
            )
          )
        )
      )
      ;; Also slice MODE=REF context solids into background (discarding their cut faces so REF stays light!)
      (if refHandles
        (progn
          (setq refNetRes (vl-catch-all-apply 'CadSetup:ScA2dSectionSlice
                            (list refHandles p0 xAx yAx zAx origin3d 1 refLay)))
          (if (and (not (vl-catch-all-error-p refNetRes)) (listp refNetRes) (>= (length refNetRes) 2))
            (progn
              (foreach h (nth 0 refNetRes)
                (if (setq en (handent h)) (sca2d:safe-delete en))
              )
              (foreach h (nth 1 refNetRes)
                (if (and (setq en (handent h))
                         (sca2d:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
                  (setq refBgSolids (cons obj refBgSolids))
                )
              )
            )
          )
        )
      )
      (setq cutRegs     (reverse cutRegs)
            bgSolids    (reverse bgSolids)
            refBgSolids (reverse refBgSolids))

      ;; Project background solids along the exact section camera direction
      (setq bgProj   (if bgSolids
                       (scproj:run-solprof-raw doc mspace bgSolids vdir origin3d showHiddenP visLay hidLay)
                       nil)
            pvObj    (if bgProj (nth 0 bgProj) nil)
            phObj    (if bgProj (nth 1 bgProj) nil)
            refProj  (if refBgSolids
                       (scproj:run-solprof-raw doc mspace refBgSolids vdir origin3d nil refLay hidLay)
                       nil)
            refPv    (if refProj (nth 0 refProj) nil)
            elevRegs (if (and doElevFill bgSolids)
                       (scproj:build-elev-fills-raw bgSolids cutRegs vdir origin3d elevMode byLayerMode elevLay)
                       nil)
            allRaw   (vl-remove-if-not 'sca2d:live-vla-p
                       (append cutRegs (list pvObj phObj refPv) elevRegs))
            bb       (scproj:ents-bbox-2d allRaw)
            shX      (if bb (* 0.5 (+ (nth 0 bb) (nth 2 bb))) 0.0)
            shY      (if bb (* 0.5 (+ (nth 1 bb) (nth 3 bb))) 0.0)
            vw       (if bb (max 10.0 (- (nth 2 bb) (nth 0 bb))) 200.0)
            vh       (if bb (max 10.0 (- (nth 3 bb) (nth 1 bb))) 200.0))

      ;; Re-center all section pieces together around (0,0,0) before block packaging
      (if (and bb (or (> (abs shX) 1e-6) (> (abs shY) 1e-6)))
        (foreach obj allRaw
          (vl-catch-all-apply 'vla-Move
            (list obj (vlax-3d-point shX shY 0.0) (vlax-3d-point 0.0 0.0 0.0)))
        )
      )

      (setq secBlk  (if cutRegs
                      (scproj:package-ents-as-named-block doc mspace cutRegs
                        (scproj:format-view-block-name blkPrefix viewCode viewTitle secLay)
                        msCenter secLay nil ownerHandle viewCode "SECTION")
                      nil)
            visBlk  (if (sca2d:live-vla-p pvObj)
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
            blocks  (vl-remove-if-not 'sca2d:live-vla-p (list elevBlk refBlk hidBlk visBlk secBlk)))

      ;; Crisp DrawOrder: ELEVATION bottom, SECTION cut on top
      (if elevBlk (scproj:set-draw-order mspace (list elevBlk) nil))
      (if secBlk  (scproj:set-draw-order mspace (list secBlk)  T))

      (list (cons 'blocks   blocks)
            (cons 'sec-blk  secBlk)
            (cons 'vis-blk  visBlk)
            (cons 'hid-blk  hidBlk)
            (cons 'ref-blk  refBlk)
            (cons 'elev-blk elevBlk)
            (cons 'width    vw)
            (cons 'height   vh)
            (cons 'shift-x  shX)
            (cons 'shift-y  shY)
            (cons 'vdir     vdir)
            (cons 'p0       p0))
    )
  )
)

;; Backward-compatible wrapper used by standalone C:SC2D-SECT
(defun scproj:build-section-view (doc mspace solids secSpec origin3d msCenter showHiddenP hatchPat hatchScale /
                                  pkg secBlk blkDef e regs hatches)
  (setq pkg (scproj:build-section-and-package doc mspace solids nil secSpec origin3d msCenter
              showHiddenP (= (sca2d:cfg 'enable-elev-fill) 1)
              (if (sca2d:cfg 'elev-fill-mode) (sca2d:cfg 'elev-fill-mode) "OCCLUDED")
              "SECT" "S01" "SECTION" 0.05 "STANDALONE")
        secBlk (cdr (assoc 'sec-blk pkg))
        hatches nil)
  (if (and secBlk (= (sca2d:cfg 'create-hatches) 1))
    (progn
      (setq blkDef (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) (vla-get-Name secBlk)))
            regs   nil)
      (if (sca2d:live-vla-p blkDef)
        (progn
          (vlax-for e blkDef
            (if (and (sca2d:live-vla-p e) (= (strcase (vla-get-ObjectName e)) "ACDBREGION"))
              (setq regs (cons e regs))
            )
          )
          (setq hatches (scproj:hatch-regions blkDef regs hatchPat hatchScale 0.0 (sca2d:layer-name "SECTION")))
        )
      )
    )
  )
  (list (if secBlk (list secBlk) nil)
        (list (cdr (assoc 'vis-blk pkg)) (cdr (assoc 'hid-blk pkg)))
        hatches)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: MULTI-BLOCK XCLIP DETAIL ENGINE (3D GIZMO -> 2D PARENT CROP)
;;; ----------------------------------------------------------------------------

(defun scproj:xclip-rect (entName center hw hh / cx cy pBL pBR pTR pTL)
  (setq cx  (float (car center)) cy (float (cadr center))
        pBL (list (- cx hw) (- cy hh) 0.0)
        pBR (list (+ cx hw) (- cy hh) 0.0)
        pTR (list (+ cx hw) (+ cy hh) 0.0)
        pTL (list (- cx hw) (+ cy hh) 0.0))
  (vl-catch-all-apply 'vl-cmdf (list "_.XCLIP" entName "" "_New" "_Polygonal" pBL pBR pTR pTL ""))
  (scproj:drain-cmdactive)
)

(defun scproj:xclip-circle (entName center radius segs / i ang pts args p)
  (setq pts nil i 0 segs (max 24 (fix segs)))
  (while (< i segs)
    (setq ang (* 2.0 pi (/ (float i) (float segs)))
          pts (cons (list (+ (float (car center)) (* (float radius) (cos ang)))
                          (+ (float (cadr center)) (* (float radius) (sin ang)))
                          0.0)
                    pts)
          i   (1+ i))
  )
  (setq args (append (list "_.XCLIP" entName "" "_New" "_Polygonal") (reverse pts) (list "")))
  (vl-catch-all-apply 'vl-cmdf args)
  (scproj:drain-cmdactive)
)

;; Snapshot live 2D DETAIL_CALLOUT circle/box on parent view BEFORE dirty cleanup!
;; Returns: alist ((detCode . (centerPt hw hh)) ...)
(defun scproj:snapshot-live-detail-callouts (ownerHandle zoneBox /
                                             detLay ss i ent obj xr vc role bb ctr hw hh out)
  (setq detLay (sca2d:layer-name "DETAIL")
        ss     (ssget "_X" (list '(410 . "Model") (cons 8 detLay)))
        out    nil)
  (if (and ss ownerHandle (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_TAG"))
            (if (and (listp xr) (>= (length xr) 3)
                     (= (nth 0 xr) ownerHandle)
                     (= (strcase (nth 2 xr)) "DETAIL_CALLOUT"))
              (progn
                (setq vc (strcase (nth 1 xr))
                      bb (sca2d:obj-bbox obj))
                (if (and bb (listp (car bb)) (listp (cadr bb)))
                  (progn
                    (setq ctr (list (* 0.5 (+ (car (car bb)) (car (cadr bb))))
                                    (* 0.5 (+ (cadr (car bb)) (cadr (cadr bb))))
                                    0.0)
                          hw  (max 15.0 (* 0.5 (- (car (cadr bb)) (car (car bb)))))
                          hh  (max 15.0 (* 0.5 (- (cadr (cadr bb)) (cadr (car bb))))))
                    (if (or (null zoneBox) (sca2d:point-in-zone-p ctr zoneBox 120.0))
                      (setq out (cons (cons vc (list ctr hw hh)) out))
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
  (reverse out)
)

;; Resolve exact 2D detail crop (list cropCenter2d hw hh) on parent view:
;;   Priority 1: User-moved live 2D DETAIL_CALLOUT circle (snapshotted before clean)
;;   Priority 2: Live 3D detail gizmo (if user placed one via S2S-ADD-DET)
;;   Priority 3: Exact SolidCraft extraSpec (center=u,v;radius=r) matched to parent world-projected range
;;   Priority 4: Distinct staggered perimeter corners (never stacks D01 & D02 identically!)
(defun scproj:resolve-detail-crop (detCode extraSpec detGizmo liveCallout parentInfo detIndex /
                                   pMsCtr pOrigin3d pBasis pShiftX pShiftY pW pH
                                   spec scCtr scRad xAx yAx wOffX wOffY wMinX wMaxX wMinY wMaxY
                                   u v cands c cx cy dx dy d2 bestD2 bestPt msX msY rad fracX fracY)
  (cond
    ;; Priority 1: Live moved/resized 2D DETAIL_CALLOUT circle on parent view
    ((and liveCallout (>= (length liveCallout) 3))
     liveCallout
    )

    ;; Priority 2: Explicit 3D Detail Gizmo
    ((and parentInfo (sca2d:live-vla-p detGizmo))
     (scproj:detail-gizmo-to-2d-crop detGizmo
       (nth 1 parentInfo) (nth 2 parentInfo) (nth 3 parentInfo) (nth 4 parentInfo) (nth 0 parentInfo))
    )

    ;; Priority 3: Exact SolidCraft boundary.circle.{centre, radius} mapped onto parent 2D coords
    ((and parentInfo extraSpec (= (type extraSpec) 'STR) (> (strlen extraSpec) 0)
          (setq spec (scproj:parse-extra-spec extraSpec))
          (setq scCtr (cdr (assoc 'center spec))))
     (setq pMsCtr    (nth 0 parentInfo)
           pOrigin3d (nth 1 parentInfo)
           pBasis    (nth 2 parentInfo)
           pShiftX   (float (nth 3 parentInfo))
           pShiftY   (float (nth 4 parentInfo))
           pW        (max 100.0 (float (nth 5 parentInfo)))
           pH        (max 100.0 (float (nth 6 parentInfo)))
           xAx       (car pBasis)
           yAx       (cadr pBasis)
           wOffX     (scmath:vdot pOrigin3d xAx)
           wOffY     (scmath:vdot pOrigin3d yAx)
           wMinX     (- (+ pShiftX wOffX) (* 0.5 pW))
           wMaxX     (+ (+ pShiftX wOffX) (* 0.5 pW))
           wMinY     (- (+ pShiftY wOffY) (* 0.5 pH))
           wMaxY     (+ (+ pShiftY wOffY) (* 0.5 pH))
           u         (float (nth 0 scCtr))
           v         (float (nth 1 scCtr))
           ;; Evaluate all 8 signed axis permutations (handles plan, elev, +X/-X/+Y/-Y vertical->horizontal sections!)
           cands     (list (list u v) (list v (- u)) (list (- v) (- u)) (list (- v) u)
                           (list v u) (list u (- v)) (list (- u) v) (list (- u) (- v)))
           bestD2    1e30
           bestPt    (car cands))
     (foreach c cands
       (setq cx (nth 0 c) cy (nth 1 c)
             dx (cond ((< cx wMinX) (- wMinX cx)) ((> cx wMaxX) (- cx wMaxX)) (T 0.0))
             dy (cond ((< cy wMinY) (- wMinY cy)) ((> cy wMaxY) (- cy wMaxY)) (T 0.0))
             d2 (+ (* dx dx) (* dy dy)))
       (if (< d2 bestD2)
         (setq bestD2 d2 bestPt c)
       )
     )
     (setq msX (+ (float (car pMsCtr))  (- (- (nth 0 bestPt) wOffX) pShiftX))
           msY (+ (float (cadr pMsCtr)) (- (- (nth 1 bestPt) wOffY) pShiftY))
           scRad (if (numberp (cdr (assoc 'radius spec))) (float (cdr (assoc 'radius spec))) 150.0)
           rad   (max 80.0 (min scRad (* 0.35 (max pW pH)))))
     (list (list msX msY 0.0) rad rad)
    )

    ;; Priority 4: Distinct staggered perimeter corners (never stacks multiple details identically!)
    (parentInfo
     (setq pMsCtr (nth 0 parentInfo)
           pW     (max 100.0 (float (nth 5 parentInfo)))
           pH     (max 100.0 (float (nth 6 parentInfo)))
           rad    (max 120.0 (min (* 0.16 pW) (* 0.48 (max pH 260.0))))
           fracX  (nth (rem (max 0 (fix detIndex)) 4) '(-0.34 0.34 -0.18 0.18))
           fracY  (nth (rem (max 0 (fix detIndex)) 4) '(-0.15 -0.15 0.15 0.15)))
     (list (list (+ (float (car pMsCtr)) (* fracX pW))
                 (+ (float (cadr pMsCtr)) (* fracY pH))
                 0.0)
           rad rad)
    )

    (T (list '(0.0 0.0 0.0) 150.0 150.0))
  )
)

;; Project a 3D Detail Gizmo's bounding box onto its Parent View's 2D Model Space coords!
;; Returns: (list srcCropCenter2d halfW halfH)
(defun scproj:detail-gizmo-to-2d-crop (detGizmoObj parentOrigin3d parentBasis parentShiftX parentShiftY parentMsCenter /
                                       bb pMin pMax corners c pt2d mnX mxX mnY mxY cx cy hw hh)
  (setq bb (if (sca2d:live-vla-p detGizmoObj) (sca2d:obj-bbox detGizmoObj) nil))
  (if (null bb)
    (list parentMsCenter 120.0 120.0)
    (progn
      (setq pMin (car bb) pMax (cadr bb)
            corners
              (list (list (car pMin) (cadr pMin) (caddr pMin))
                    (list (car pMax) (cadr pMin) (caddr pMin))
                    (list (car pMax) (cadr pMax) (caddr pMin))
                    (list (car pMin) (cadr pMax) (caddr pMin))
                    (list (car pMin) (cadr pMin) (caddr pMax))
                    (list (car pMax) (cadr pMin) (caddr pMax))
                    (list (car pMax) (cadr pMax) (caddr pMax))
                    (list (car pMin) (cadr pMax) (caddr pMax)))
            mnX nil)
      (foreach c corners
        (setq pt2d (scmath:project-pt-2d c parentOrigin3d parentBasis))
        (if (null mnX)
          (setq mnX (car pt2d) mxX (car pt2d) mnY (cadr pt2d) mxY (cadr pt2d))
          (setq mnX (min mnX (car pt2d)) mxX (max mxX (car pt2d))
                mnY (min mnY (cadr pt2d)) mxY (max mxY (cadr pt2d)))
        )
      )
      (setq cx (+ (float (car parentMsCenter))  (- (* 0.5 (+ mnX mxX)) (float parentShiftX)))
            cy (+ (float (cadr parentMsCenter)) (- (* 0.5 (+ mnY mxY)) (float parentShiftY)))
            hw (max 15.0 (* 0.5 (- mxX mnX)))
            hh (max 15.0 (* 0.5 (- mxY mnY))))
      (list (list cx cy 0.0) hw hh)
    )
  )
)

;; Clone ALL parent view role blocks (VISIBLE + HIDDEN + SECTION + ELEVATION + REF),
;; move srcCenter -> msTargetCtr, apply XCLIP BOX or CIRCLE, draw callout border & tag!
(defun scproj:build-detail-view-tagged (doc mspace srcBlockVlas srcCenter msTargetCtr
                                        isCircleP hw hh labelStr ownerHandle viewCode /
                                        detLay annoLay dup cloned cObj en rad sa pl circ txtObj)
  (setq detLay  (sca2d:ensure-layer doc "DETAIL" 4 T)
        annoLay (sca2d:ensure-layer doc "ANNO" 2 T)
        rad     (max (float hw) (float hh))
        cloned  nil)
  (setvar "CTAB" "Model")
  (setvar "OSMODE" 0)
  (vl-catch-all-apply 'setvar (list "XCLIPFRAME" 0))
  (vl-catch-all-apply 'vl-cmdf (list "_.UCS" "_World"))
  (scproj:drain-cmdactive)

  (foreach dup srcBlockVlas
    (if (and (sca2d:live-vla-p dup)
             (= (strcase (vla-get-ObjectName dup)) "ACDBBLOCKREFERENCE"))
      (progn
        (setq cObj (vl-catch-all-apply 'vla-Copy (list dup)))
        (if (sca2d:live-vla-p cObj)
          (progn
            (vl-catch-all-apply 'vla-Move
              (list cObj
                    (vlax-3d-point (float (car srcCenter)) (float (cadr srcCenter)) 0.0)
                    (vlax-3d-point (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0)))
            (setq en (vlax-vla-object->ename cObj))
            ;; Clear any existing XCLIP boundary if cloning an already-clipped block
            (vl-catch-all-apply 'vl-cmdf (list "_.XCLIP" en "" "_Delete"))
            (scproj:drain-cmdactive)
            (if isCircleP
              (scproj:xclip-circle en msTargetCtr rad 36)
              (scproj:xclip-rect   en msTargetCtr hw hh)
            )
            (if ownerHandle (scproj:tag-view-entity cObj ownerHandle viewCode "DETAIL_BLK"))
            (setq cloned (cons cObj cloned))
          )
        )
      )
    )
  )

  ;; Draw tight detail boundary frame on SCA2D-DETAIL at target center
  ;; (Note: single crisp architectural view title is placed by scanno:place-view-title!)
  (if isCircleP
    (progn
      (setq circ (vla-AddCircle mspace (vlax-3d-point (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ detLay))
      (if ownerHandle (scproj:tag-view-entity circ ownerHandle viewCode "DETAIL_BORDER"))
    )
    (progn
      (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
      (vlax-safearray-fill sa
        (list (- (car msTargetCtr) hw) (- (cadr msTargetCtr) hh)
              (+ (car msTargetCtr) hw) (- (cadr msTargetCtr) hh)
              (+ (car msTargetCtr) hw) (+ (cadr msTargetCtr) hh)
              (- (car msTargetCtr) hw) (+ (cadr msTargetCtr) hh)))
      (setq pl (vla-AddLightweightPolyline mspace sa))
      (vla-put-Closed pl :vlax-true)
      (vl-catch-all-apply 'vla-put-Layer (list pl detLay))
      (if ownerHandle (scproj:tag-view-entity pl ownerHandle viewCode "DETAIL_BORDER"))
    )
  )
  (reverse cloned)
)

;; Backward-compatible 9-arg wrapper
(defun scproj:build-detail-view (doc mspace srcBlockVlas srcCenter msTargetCtr isCircleP hw hh labelStr)
  (scproj:build-detail-view-tagged doc mspace srcBlockVlas srcCenter msTargetCtr isCircleP hw hh labelStr nil nil)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: STANDALONE TOOLSET COMMANDS (SC2D-SECT & SC2D-DET)
;;; ----------------------------------------------------------------------------

(defun c:SC2D-SECT ( / *error* doc mspace es obj kw pt bb origin3d axisSym secSpec colRes normS)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (setq *SCA2D-SCRATCH-VP-HANDLE* nil)
    (if (fboundp 'sca2d:recover-session) (sca2d:recover-session T))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-SECT Error]: " msg))
    )
    (princ)
  )

  (setq es (entsel "\n[SC2D-SECT] Select 3D Block or Solid3d to cut planar ACIS section: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es)))) (sca2d:live-vla-p obj))
    (progn
      (initget "AxisX AxisY PlanZ")
      (setq kw      (getkword "\n[SC2D-SECT] Section axis [AxisX/AxisY/PlanZ] <AxisX>: ")
            axisSym (cond ((= kw "AxisY") 'Y) ((= kw "PlanZ") 'Z) (T 'X))
            pt      (getpoint "\n[SC2D-SECT] Pick 1:1 Model Space target center for section view: "))
      (if pt
        (progn
          (setq pt       (trans pt 1 0)
                bb       (sca2d:obj-bbox obj)
                origin3d (if bb (scmath:v* (scmath:v+ (car bb) (cadr bb)) 0.5) '(0.0 0.0 0.0))
                secSpec  (list (cons 'axis axisSym)
                               (cons 'coord (cond ((eq axisSym 'X) (car origin3d))
                                                  ((eq axisSym 'Z) (caddr origin3d))
                                                  (T (cadr origin3d))))
                               (cons 'flip nil)))
          (if (fboundp 'sca2d:sysvar-snapshot-save) (sca2d:sysvar-snapshot-save))
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setvar "CMDECHO" 0) (setvar "OSMODE" 0) (setvar "LAYOUTREGENCTL" 2)
          (scproj:ensure-role-layers doc)
          (setq colRes (scproj:collect-solids-for-view doc mspace obj nil "SEC")
                normS  (nth 0 colRes))
          (scproj:build-section-view doc mspace normS secSpec origin3d pt
            (= (sca2d:cfg 'show-hidden) 1) "ANSI31" 1.8)
          (setq *SCA2D-SCRATCH-VP-HANDLE* nil)
          (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (if (fboundp 'sca2d:sysvar-snapshot-restore) (sca2d:sysvar-snapshot-restore))
          (princ "\n[SC2D-SECT OK] Cut planar ACIS section view at 1:1.")
        )
      )
    )
  )
  (princ)
)

(defun c:SC2D-DET ( / *error* doc mspace ss i en obj blks p1 p2 tgt shapeKw srcCtr hw hh)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-DET Error]: " msg))
    )
    (princ)
  )

  (princ "\n[SC2D-DET] Select 1:1 projected view BlockReference(s) to detail: ")
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
    (progn
      (setq blks nil i 0)
      (while (< i (sslength ss))
        (setq en  (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
        (if (sca2d:live-vla-p obj) (setq blks (cons obj blks)))
        (setq i (1+ i))
      )
      (initget "Box Circle")
      (setq shapeKw (getkword "\n[SC2D-DET] Detail callout shape [Box/Circle] <Box>: ")
            p1      (getpoint "\n[SC2D-DET] Pick first corner of detail region: ")
            p2      (if p1 (getcorner p1 "\n[SC2D-DET] Pick opposite corner: ") nil)
            tgt     (if p2 (getpoint "\n[SC2D-DET] Pick target placement center for 1:1 detail piece: ") nil))
      (if (and blks p1 p2 tgt)
        (progn
          (setq p1     (trans p1 1 0) p2 (trans p2 1 0) tgt (trans tgt 1 0)
                srcCtr (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))) 0.0)
                hw     (max 10.0 (* 0.5 (abs (- (car p2) (car p1)))))
                hh     (max 10.0 (* 0.5 (abs (- (cadr p2) (cadr p1))))))
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (scproj:ensure-role-layers doc)
          (scproj:build-detail-view doc mspace (reverse blks) srcCtr tgt (= shapeKw "Circle") hw hh "DETAIL")
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (princ (strcat "\n[SC2D-DET OK] Created 1:1 XCLIP detail view across " (itoa (length blks)) " block(s)."))
        )
      )
    )
    (princ "\n[SC2D-DET] Cancelled.")
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/08_SCA2D_Section_Detail_Engine.lsp] Section & Multi-Block Detail Engine loaded.")
)
(princ)
