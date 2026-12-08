;;; ============================================================================
;;; 02_A2D_Decompose_Analyze.lsp - 3D Assembly Decomposition, PCA & Feature Detectors
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 2 - Geometric Analysis & Detectors
;;; ============================================================================

(vl-load-com)
;;; ----------------------------------------------------------------------------
;;; SECTION 4: BLOCK & MULTI-SOLID RECURSIVE DECOMPOSITION & FEATURE EXTRACTION
;;; ----------------------------------------------------------------------------

(defun geom:get-bbox (vlaObj / minSa maxSa res)
  (if (not (util:live-vla-p vlaObj))
    nil
    (progn
      (setq res (vl-catch-all-apply 'vla-GetBoundingBox (list vlaObj 'minSa 'maxSa)))
      (if (vl-catch-all-error-p res)
        nil
        (list (vlax-safearray->list minSa) (vlax-safearray->list maxSa))
      )
    )
  )
)

(defun geom:group-bbox (vlaList / bb p1 p2 minX minY minZ maxX maxY maxZ obj)
  (setq minX nil)
  (foreach obj vlaList
    (setq bb (geom:get-bbox obj))
    (if bb
      (progn
        (setq p1 (car bb) p2 (cadr bb))
        (if (null minX)
          (setq minX (car p1) minY (cadr p1) minZ (caddr p1)
                maxX (car p2) maxY (cadr p2) maxZ (caddr p2))
          (setq minX (min minX (car p1))  minY (min minY (cadr p1))  minZ (min minZ (caddr p1))
                maxX (max maxX (car p2))  maxY (max maxY (cadr p2))  maxZ (max maxZ (caddr p2)))
        )
      )
    )
  )
  (if minX (list (list minX minY minZ) (list maxX maxY maxZ)) nil)
)

;; Clones & recursively explodes any list of input VLA entities (Block References
;; and/or loose 3D Solids / Bodies / Surfaces / Meshes) into temp Model Space
;; entities for analysis + SOLPROF while leaving all originals 100% untouched.
;; Propagates ByBlock & Layer-"0" ByLayer colors AND source layer / parent block name
;; through nested blocks, recording per-solid metadata in *A2D-SOLID-META*.
(defun geom:clone-and-explode-input (doc entVlaList maxDepth /
                                     queue nextQueue depth item obj pCol pLayCol
                                     pLayer pPart myCol objLay myLayCol myEffLayer
                                     myPartName expRes sub clone
                                     solids others allTemp tempHandles oName h tmpLayObj)
  (setq *A2D-SOLID-META* nil
        queue nil depth 0 solids nil others nil allTemp nil tempHandles nil)
  ;; Ensure isolated temp layer "_A2D_TEMP_WORK" exists (ON, Thawed, Unlocked)
  (vl-catch-all-apply
    (function (lambda ( / lays)
      (setq lays (vla-get-Layers doc))
      (setq tmpLayObj (if (tblsearch "LAYER" "_A2D_TEMP_WORK")
                        (vla-Item lays "_A2D_TEMP_WORK")
                        (vla-Add lays "_A2D_TEMP_WORK")))
      (vla-put-LayerOn tmpLayObj :vlax-true)
      (vla-put-Freeze  tmpLayObj :vlax-false)
      (vla-put-Lock    tmpLayObj :vlax-false))))
  (foreach obj entVlaList
    (setq clone (vl-catch-all-apply 'vla-Copy (list obj)))
    (if (and clone (not (vl-catch-all-error-p clone)))
      (setq queue (cons (list clone nil nil nil nil) queue))
    )
  )
  (setq queue (reverse queue))

  (while (and queue (< depth maxDepth))
    (setq nextQueue nil)
    (foreach item queue
      (setq obj     (nth 0 item)
            pCol    (nth 1 item)
            pLayCol (nth 2 item)
            pLayer  (nth 3 item)
            pPart   (nth 4 item))
      (if (util:live-vla-p obj)
        (progn
          (setq oName  (vla-get-ObjectName obj)
                myCol  (color:resolve-vla doc obj pCol pLayCol)
                objLay (vl-catch-all-apply 'vla-get-Layer (list obj)))
          (if (or (vl-catch-all-error-p objLay) (null objLay)) (setq objLay "0"))
          (setq myEffLayer
            (if (and (= (strcase objLay) "0") pLayer (/= (strcase pLayer) "0"))
              pLayer
              objLay
            )
          )
          (setq myLayCol
            (if (and (= (strcase objLay) "0") (vl-consp pLayCol))
              pLayCol
              (color:layer-color doc objLay)
            )
          )
          (if (= oName "AcDbBlockReference")
            (progn
              (setq myPartName (vl-catch-all-apply 'vla-get-EffectiveName (list obj)))
              (if (or (vl-catch-all-error-p myPartName) (null myPartName) (= (substr myPartName 1 1) "*"))
                (setq myPartName pPart)
              )
              (setq expRes (vl-catch-all-apply 'vla-Explode (list obj)))
              (util:safe-delete obj)
              (foreach sub (util:variant-safearray->list expRes)
                (if (util:live-vla-p sub)
                  (setq nextQueue (cons (list sub myCol myLayCol myEffLayer myPartName) nextQueue))
                )
              )
            )
            (progn
              ;; Bake resolved color directly onto the temporary clone & isolate onto _A2D_TEMP_WORK
              (color:apply-vla obj myCol)
              (vl-catch-all-apply 'vla-put-Layer (list obj "_A2D_TEMP_WORK"))
              (setq h (vl-catch-all-apply 'vla-get-Handle (list obj)))
              (if (and h (not (vl-catch-all-error-p h)))
                (progn
                  (setq tempHandles (cons h tempHandles))
                  (setq *A2D-SOLID-META*
                    (cons (cons h (list (cons 'layer myEffLayer)
                                        (cons 'part-name (if pPart pPart myEffLayer))
                                        (cons 'color myCol)))
                          *A2D-SOLID-META*))
                )
              )
              (setq allTemp (cons obj allTemp))
              (if (= oName "AcDb3dSolid")
                (setq solids (cons obj solids))
                (setq others (cons obj others))
              )
            )
          )
        )
      )
    )
    (setq queue (reverse nextQueue) depth (1+ depth))
  )

  (foreach item queue
    (setq obj (nth 0 item))
    (if (util:live-vla-p obj)
      (progn
        (setq myCol      (color:resolve-vla doc obj (nth 1 item) (nth 2 item))
              objLay     (vl-catch-all-apply 'vla-get-Layer (list obj))
              myEffLayer (if (and objLay (not (vl-catch-all-error-p objLay)) (/= (strcase objLay) "0"))
                           objLay
                           (if (nth 3 item) (nth 3 item) "0"))
              myPartName (if (nth 4 item) (nth 4 item) myEffLayer))
        (color:apply-vla obj myCol)
        (vl-catch-all-apply 'vla-put-Layer (list obj "_A2D_TEMP_WORK"))
        (setq h (vl-catch-all-apply 'vla-get-Handle (list obj)))
        (if (and h (not (vl-catch-all-error-p h)))
          (progn
            (setq tempHandles (cons h tempHandles))
            (setq *A2D-SOLID-META*
              (cons (cons h (list (cons 'layer myEffLayer)
                                  (cons 'part-name myPartName)
                                  (cons 'color myCol)))
                    *A2D-SOLID-META*))
          )
        )
        (setq allTemp (cons obj allTemp))
        (if (= (vla-get-ObjectName obj) "AcDb3dSolid")
          (setq solids (cons obj solids))
          (setq others (cons obj others))
        )
      )
    )
  )
  ;; Tag all temp clones with A2D_TEMP_DEBRIS XRecord so crash recovery can sweep 100% cleanly!
  (if (and tempHandles (fboundp 'CadSetup:A2dTagTempDebris))
    (vl-catch-all-apply 'CadSetup:A2dTagTempDebris (list tempHandles))
  )
  (list (reverse allTemp) (reverse solids) (reverse others))
)

(defun geom:extract-step-features (entList / features obj oName bb p1 p2 dx dy dz c vol
                                             isSolid isBody vRes cRes charSize totalVol
                                             h meta layNm partNm colSpec thk)
  (setq features nil totalVol 0.0)
  (foreach obj entList
    (setq bb (geom:get-bbox obj))
    (if bb
      (progn
        (setq oName (vla-get-ObjectName obj))
        (setq p1 (car bb) p2 (cadr bb))
        (setq dx (max 1e-6 (- (car p2) (car p1)))
              dy (max 1e-6 (- (cadr p2) (cadr p1)))
              dz (max 1e-6 (- (caddr p2) (caddr p1)))
              thk (min dx dy dz))
        (setq charSize (max dx dy dz))
        (setq isSolid (= oName "AcDb3dSolid")
              isBody  (or isSolid (= oName "AcDbBody") (= oName "AcDbSubDMesh") (wcmatch oName "*Surface*")))
        (setq h (vl-catch-all-apply 'vla-get-Handle (list obj)))
        (setq meta (if (and h (not (vl-catch-all-error-p h))) (cdr (assoc h *A2D-SOLID-META*)) nil))
        (setq layNm  (if meta (cdr (assoc 'layer meta))
                              (progn (setq layNm (vl-catch-all-apply 'vla-get-Layer (list obj)))
                                     (if (or (vl-catch-all-error-p layNm) (null layNm)) "0" layNm)))
              partNm (if meta (cdr (assoc 'part-name meta)) layNm)
              colSpec (if meta (cdr (assoc 'color meta)) '(ACI 7)))
        (if isSolid
          (progn
            (setq vRes (vl-catch-all-apply 'vla-get-Volume (list obj)))
            (setq cRes (vl-catch-all-apply 'vla-get-Centroid (list obj)))
            (setq vol (if (not (vl-catch-all-error-p vRes)) (abs vRes) (* dx dy dz)))
            (setq c   (if (and (not (vl-catch-all-error-p cRes))
                               (util:variant-safearray->list cRes))
                        (util:variant-safearray->list cRes)
                        (v* (v+ p1 p2) 0.5)))
            (setq totalVol (+ totalVol vol))
          )
          (progn
            (setq vol (* dx dy dz (if isBody 0.35 0.10)))
            (setq c (v* (v+ p1 p2) 0.5))
            (if isBody (setq totalVol (+ totalVol vol)))
          )
        )
        (setq features
          (cons
            (list
              (cons 'is-solid isSolid)
              (cons 'is-body  isBody)
              (cons 'minp p1)
              (cons 'maxp p2)
              (cons 'dx dx)
              (cons 'dy dy)
              (cons 'dz dz)
              (cons 'thk thk)
              (cons 'center c)
              (cons 'vol (max 1e-6 vol))
              (cons 'size charSize)
              (cons 'handle (if (and h (not (vl-catch-all-error-p h))) h ""))
              (cons 'layer layNm)
              (cons 'part-name partNm)
              (cons 'color colSpec)
            )
            features
          )
        )
      )
    )
  )
  (list features totalVol)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: PCA SHAPE ANALYSIS, SECTION, DETAIL & CYLINDER DETECTORS
;;; ----------------------------------------------------------------------------

(defun algo:analyze-shape (features totalVol minP maxP / sumW meanC f w c
                           c00 c01 c02 c11 c12 c22 dx dy dz cov eigs l1 l2 l3
                           elong flat spher bboxVol fillDensity entropy)
  (setq sumW 0.0 meanC '(0.0 0.0 0.0))
  (foreach f features
    (setq w (cdr (assoc 'vol f)) c (cdr (assoc 'center f)))
    (setq sumW (+ sumW w) meanC (v+ meanC (v* c w)))
  )
  (setq meanC (v* meanC (/ 1.0 (max 1e-12 sumW))))

  (setq c00 0.0 c01 0.0 c02 0.0 c11 0.0 c12 0.0 c22 0.0)
  (foreach f features
    (setq w (cdr (assoc 'vol f)) c (v- (cdr (assoc 'center f)) meanC))
    (setq dx (car c) dy (cadr c) dz (caddr c))
    (setq c00 (+ c00 (* w dx dx)) c01 (+ c01 (* w dx dy)) c02 (+ c02 (* w dx dz))
          c11 (+ c11 (* w dy dy)) c12 (+ c12 (* w dy dz)) c22 (+ c22 (* w dz dz)))
  )
  (setq cov (list (list (/ c00 sumW) (/ c01 sumW) (/ c02 sumW))
                  (list (/ c01 sumW) (/ c11 sumW) (/ c12 sumW))
                  (list (/ c02 sumW) (/ c12 sumW) (/ c22 sumW))))
  (setq eigs (math:jacobi-3x3 cov))
  (setq l1 (max 1e-9 (car (nth 0 eigs)))
        l2 (max 1e-9 (car (nth 1 eigs)))
        l3 (max 1e-9 (car (nth 2 eigs))))
  (setq elong (sqrt (/ l1 l2))
        flat  (sqrt (/ l2 l3))
        spher (sqrt (/ l3 l1)))
  (setq bboxVol (max 1e-6 (* (- (car maxP) (car minP))
                             (- (cadr maxP) (cadr minP))
                             (- (caddr maxP) (caddr minP)))))
  (setq fillDensity (min 1.0 (/ totalVol bboxVol)))
  (setq entropy (math:shannon-voxel-entropy features minP maxP (a2d:cfg 'voxel-res)))

  (list
    (cons 'centroid meanC)
    (cons 'eigen-pairs eigs)
    (cons 'elongation elong)
    (cons 'flatness flat)
    (cons 'sphericity spher)
    (cons 'fill-density fillDensity)
    (cons 'entropy entropy)
  )
)

(defun algo:pca-hero-vdir (shapeStats / eigs e1 e2 e3 v)
  (setq eigs (cdr (assoc 'eigen-pairs shapeStats)))
  (setq e1 (cdr (nth 0 eigs))
        e2 (cdr (nth 1 eigs))
        e3 (cdr (nth 2 eigs)))
  (if (< (caddr e3) 0.0) (setq e3 (v* e3 -1.0)))
  (setq v (vnorm (v+ (v+ (v* e1 0.65) (v* e2 -0.85)) (v* e3 0.72))))
  (if (< (caddr v) 0.35) (setq v (vnorm (list (car v) (cadr v) 0.62))))
  v
)

;; Bilateral Reflectional Symmetry Scorer across X, Y, Z assembly midplanes.
;; Returns alist: ((sym-x . sx) (sym-y . sy) (sym-z . sz)) in [0.0, 1.0].
(defun algo:detect-symmetry (features minP maxP /
                             solidFeats spanX spanY spanZ asmSpan totalV
                             midX midY midZ eval-axis f)
  (setq solidFeats (vl-remove-if-not (function (lambda (f) (cdr (assoc 'is-solid f)))) features))
  (if (null solidFeats) (setq solidFeats features))
  (setq spanX (max 1e-4 (- (car maxP) (car minP)))
        spanY (max 1e-4 (- (cadr maxP) (cadr minP)))
        spanZ (max 1e-4 (- (caddr maxP) (caddr minP)))
        asmSpan (max spanX spanY spanZ)
        midX (* 0.5 (+ (car minP) (car maxP)))
        midY (* 0.5 (+ (cadr minP) (cadr maxP)))
        midZ (* 0.5 (+ (caddr minP) (caddr maxP)))
        totalV 0.0)
  (foreach f solidFeats
    (setq totalV (+ totalV (cdr (assoc 'vol f))))
  )

  (defun eval-axis (axisIdx midVal / acc fi ci mirC di vi bestD dj cj dDist dDim)
    (if (<= (length solidFeats) 1)
      1.0
      (progn
        (setq acc 0.0)
        (foreach fi solidFeats
          (setq ci (cdr (assoc 'center fi))
                vi (cdr (assoc 'vol fi))
                mirC (cond
                       ((= axisIdx 0) (list (- (* 2.0 midVal) (car ci)) (cadr ci) (caddr ci)))
                       ((= axisIdx 1) (list (car ci) (- (* 2.0 midVal) (cadr ci)) (caddr ci)))
                       (T             (list (car ci) (cadr ci) (- (* 2.0 midVal) (caddr ci))))
                     )
                bestD 1e9)
          (foreach fj solidFeats
            (setq cj (cdr (assoc 'center fj))
                  dDist (/ (vlen (v- mirC cj)) asmSpan)
                  dDim  (/ (+ (abs (- (cdr (assoc 'dx fi)) (cdr (assoc 'dx fj))))
                              (abs (- (cdr (assoc 'dy fi)) (cdr (assoc 'dy fj))))
                              (abs (- (cdr (assoc 'dz fi)) (cdr (assoc 'dz fj)))))
                           (* 2.0 asmSpan))
                  dj    (+ dDist (* 0.5 dDim)))
            (if (< dj bestD) (setq bestD dj))
          )
          (setq acc (+ acc (* vi (exp (* -8.0 bestD)))))
        )
        (/ acc (max 1e-9 totalV))
      )
    )
  )

  (list
    (cons 'sym-x (eval-axis 0 midX))
    (cons 'sym-y (eval-axis 1 midY))
    (cons 'sym-z (eval-axis 2 midZ))
  )
)

;; Composite Geometric Complexity Index (GCI) & Symmetry Profile for A2D-AUTO
(defun algo:compute-complexity-metrics (features shapeStats minP maxP /
                                        nSolids f logs meanL varL lVal dispNorm
                                        ent fill termN wH wN wV wD nRef gci sym)
  (setq nSolids 0 logs nil)
  (foreach f features
    (if (cdr (assoc 'is-solid f)) (setq nSolids (1+ nSolids)))
    (setq logs (cons (log (+ 1.0 (cdr (assoc 'size f)))) logs))
  )
  (if (= nSolids 0) (setq nSolids (length features)))
  (if (> (length logs) 1)
    (progn
      (setq meanL (/ (apply '+ logs) (float (length logs)))
            varL  (/ (apply '+ (mapcar (function (lambda (x) (* (- x meanL) (- x meanL)))) logs))
                     (float (length logs)))
            dispNorm (min 1.0 (/ (sqrt (max 0.0 varL)) 1.5)))
    )
    (setq dispNorm 0.0)
  )

  (setq ent  (cdr (assoc 'entropy shapeStats))
        fill (cdr (assoc 'fill-density shapeStats))
        nRef (max 2.0 (float (a2d:cfg-or 'auto-gci-nref 32)))
        termN (min 1.0 (/ (log (float (1+ nSolids))) (log (1+ nRef))))
        wH   (a2d:cfg-or 'auto-gci-w-entropy 0.35)
        wN   (a2d:cfg-or 'auto-gci-w-count 0.30)
        wV   (a2d:cfg-or 'auto-gci-w-void 0.15)
        wD   (a2d:cfg-or 'auto-gci-w-disp 0.20)
        gci  (max 0.0 (min 1.0 (+ (* wH ent) (* wN termN) (* wV (- 1.0 fill)) (* wD dispNorm))))
        sym  (algo:detect-symmetry features minP maxP))

  (append
    (list
      (cons 'solid-count nSolids)
      (cons 'size-disp dispNorm)
      (cons 'count-norm termN)
      (cons 'gci gci)
    )
    sym
  )
)

;; 3D Single-Linkage Spatial Connected-Component Clustering for Loose Solids.
;; Separates spatially disconnected assemblies in Model Space into distinct drawing jobs.
(defun algo:cluster-loose-solids (vlaList gapRatio /
                                  recs obj bb p1 p2 dx dy dz sp spans medSpan tol
                                  n i j visited queue cur comp groups boxesOverlap)
  (if (<= (length vlaList) 1)
    (if vlaList (list vlaList) nil)
    (progn
      (setq recs nil spans nil i 0)
      (foreach obj vlaList
        (setq bb (geom:get-bbox obj))
        (if bb
          (progn
            (setq p1 (car bb) p2 (cadr bb)
                  dx (- (car p2) (car p1))
                  dy (- (cadr p2) (cadr p1))
                  dz (- (caddr p2) (caddr p1))
                  sp (max 1.0 dx dy dz))
            (setq spans (cons sp spans)
                  recs  (cons (list i obj (car p1) (cadr p1) (caddr p1)
                                          (car p2) (cadr p2) (caddr p2))
                              recs)
                  i     (1+ i))
          )
        )
      )
      (setq recs  (reverse recs)
            spans (util:sort-by spans (function (lambda (x) x)) nil)
            medSpan (if spans (nth (/ (length spans) 2) spans) 100.0)
            tol   (max 10.0 (* (max 0.05 gapRatio) medSpan))
            n     (length recs))

      (defun boxesOverlap (rA rB)
        (and (<= (- (nth 2 rA) tol) (nth 5 rB)) (>= (+ (nth 5 rA) tol) (nth 2 rB))
             (<= (- (nth 3 rA) tol) (nth 6 rB)) (>= (+ (nth 6 rA) tol) (nth 3 rB))
             (<= (- (nth 4 rA) tol) (nth 7 rB)) (>= (+ (nth 7 rA) tol) (nth 4 rB)))
      )

      (setq visited nil groups nil i 0)
      (while (< i n)
        (if (not (member i visited))
          (progn
            (setq visited (cons i visited)
                  queue   (list i)
                  comp    nil)
            (while queue
              (setq cur   (car queue)
                    queue (cdr queue)
                    comp  (cons (nth 1 (nth cur recs)) comp)
                    j     0)
              (while (< j n)
                (if (and (not (member j visited))
                         (boxesOverlap (nth cur recs) (nth j recs)))
                  (setq visited (cons j visited)
                        queue   (cons j queue))
                )
                (setq j (1+ j))
              )
            )
            (setq groups (cons (reverse comp) groups))
          )
        )
        (setq i (1+ i))
      )
      ;; Deterministic left-to-right ordering by group minX
      (util:sort-by (reverse groups)
        (function (lambda (grp / gbb)
          (setq gbb (geom:group-bbox grp))
          (if gbb (car (car gbb)) 0.0)))
        nil)
    )
  )
)

;; Silverman KDE * ln(1 + Ray-Occlusion) * (1 + Edge-Gradient) Section-Cut Detector
;; Supports X, Y, Z axes via CSV section-axes and optional sec-edge-weight.
(defun algo:detect-sections (features minP maxP / solidFeats analyze-axis axesList candList
                                                  allCands selected c idx labels edgeW maxSec)
  (setq solidFeats (vl-remove-if-not (function (lambda (f) (cdr (assoc 'is-solid f)))) features)
        edgeW      (a2d:cfg-or 'sec-edge-weight 0.0)
        maxSec     (a2d:cfg 'max-sections))

  (defun analyze-axis (axisIdx axisSym / vals weights lo hi span kde scores item u dVal
                                         occ edgeHits edgeBonus edgeBand f p1 p2
                                         n i prev cur next peaks best kept minSep s delta nudged)
    (setq lo (nth axisIdx minP) hi (nth axisIdx maxP) span (max 1e-6 (- hi lo))
          edgeBand (* 0.035 span))
    (setq vals    (mapcar (function (lambda (f) (nth axisIdx (cdr (assoc 'center f))))) solidFeats))
    (setq weights (mapcar (function (lambda (f) (cdr (assoc 'vol f)))) solidFeats))
    (setq kde (math:kde-1d vals weights lo hi (a2d:cfg 'kde-samples)))

    (setq scores nil)
    (foreach item kde
      (setq u (car item) dVal (cadr item) occ 0 edgeHits 0)
      (foreach f solidFeats
        (setq p1 (nth axisIdx (cdr (assoc 'minp f)))
              p2 (nth axisIdx (cdr (assoc 'maxp f))))
        (if (and (<= p1 u) (>= p2 u)) (setq occ (1+ occ)))
        (if (and (> edgeW 0.0)
                 (or (<= (abs (- u p1)) edgeBand)
                     (<= (abs (- u p2)) edgeBand)))
          (setq edgeHits (1+ edgeHits))
        )
      )
      (setq edgeBonus (+ 1.0 (* edgeW (/ (float edgeHits) (float (max 1 (length solidFeats)))))))
      (setq s (* dVal (+ 1.0 (log (float (1+ occ)))) edgeBonus))
      (setq scores (cons (list u s occ dVal) scores))
    )
    (setq scores (reverse scores) n (length scores) i 1 peaks nil)

    (while (< i (1- n))
      (setq prev (nth (1- i) scores) cur (nth i scores) next (nth (1+ i) scores))
      (if (and (>= (cadr cur) (cadr prev))
               (>= (cadr cur) (cadr next))
               (>= (caddr cur) (a2d:cfg 'section-min-occ))
               (>= (cadr cur) (a2d:cfg 'section-thresh))
               (> (car cur) (+ lo (* 0.14 span)))
               (< (car cur) (- hi (* 0.14 span))))
        (setq peaks (cons (list (cons 'axis axisSym)
                                (cons 'coord (car cur))
                                (cons 'score (cadr cur))
                                (cons 'occ (caddr cur))
                                (cons 'flip nil)
                                (cons 'enabled T))
                          peaks))
      )
      (setq i (1+ i))
    )

    (setq peaks (util:sort-by peaks (function (lambda (x) (cdr (assoc 'score x)))) T))
    (setq minSep (* 0.22 span) kept nil)
    (foreach best peaks
      (if (not (vl-some (function (lambda (k)
                          (< (abs (- (cdr (assoc 'coord best)) (cdr (assoc 'coord k)))) minSep)))
                        kept))
        (progn
          ;; Nudge cut plane strictly away from coplanar ACIS solid faces (prevents tangent Section/Slice errors)
          (setq u (cdr (assoc 'coord best))
                nudged nil)
          (if (vl-some (function (lambda (f)
                         (or (< (abs (- u (nth axisIdx (cdr (assoc 'minp f))))) (max 0.5 (* 0.0008 span)))
                             (< (abs (- u (nth axisIdx (cdr (assoc 'maxp f))))) (max 0.5 (* 0.0008 span))))))
                       solidFeats)
            (foreach delta (list (* 0.0018 span) (* -0.0018 span) (* 0.004 span) (* -0.004 span) 1.5 -1.5 3.5 -3.5)
              (if (and (not nudged)
                       (> (+ u delta) (+ lo (* 0.08 span)))
                       (< (+ u delta) (- hi (* 0.08 span)))
                       (not (vl-some (function (lambda (f)
                                       (or (< (abs (- (+ u delta) (nth axisIdx (cdr (assoc 'minp f))))) (max 0.5 (* 0.0008 span)))
                                           (< (abs (- (+ u delta) (nth axisIdx (cdr (assoc 'maxp f))))) (max 0.5 (* 0.0008 span))))))
                                     solidFeats)))
                (setq best   (subst (cons 'coord (+ u delta)) (assoc 'coord best) best)
                      nudged T)
              )
            )
          )
          (setq kept (cons best kept))
        )
      )
    )
    kept
  )

  (if (< (length solidFeats) 1)
    nil
    (progn
      (setq axesList (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'section-axes)))
            candList nil)
      (if (null axesList) (setq axesList '("X" "Y")))
      (if (member "X" axesList) (setq candList (append candList (analyze-axis 0 'X))))
      (if (member "Y" axesList) (setq candList (append candList (analyze-axis 1 'Y))))
      (if (member "Z" axesList) (setq candList (append candList (analyze-axis 2 'Z))))
      (setq allCands (util:sort-by candList
                                   (function (lambda (x) (cdr (assoc 'score x)))) T))
      (setq labels '("A" "B" "C" "D" "E" "F" "G" "H") selected nil idx 0)
      (foreach c allCands
        (if (and (< idx maxSec) (< idx (length labels)))
          (progn
            (setq selected (cons (cons (cons 'label (nth idx labels)) c) selected))
            (setq idx (1+ idx))
          )
        )
      )
      (reverse selected)
    )
  )
)

;; Spatial-Hash 2D DBSCAN Micro-Feature Detail Detector (Multi-Plane: FRONT, TOP, RIGHT)
(defun algo:detect-details (features minP maxP / asmSpan planes scan-plane allCands
                            cands selected dIdx labels c samePlane)
  (setq asmSpan (max 1e-6 (- (car maxP) (car minP))
                          (- (cadr maxP) (cadr minP))
                          (- (caddr maxP) (caddr minP))))
  (setq planes (mapcar 'strcase (a2d:pipe-split (a2d:cfg-or 'detail-planes "FRONT"))))
  (if (null planes) (setq planes '("FRONT")))

  (defun scan-plane (planeId / uIdx vIdx viewSpan defShape microPts idx f cc
                               eps clusters snapScales cl minU maxU minV maxV
                               cu cv rad hw hh pt densityIdx rawScale bestScale sc planeCands)
    (cond
      ((= planeId "TOP")
        (setq uIdx 0 vIdx 1
              viewSpan (max 1e-6 (- (car maxP) (car minP)) (- (cadr maxP) (cadr minP)))))
      ((= planeId "RIGHT")
        (setq uIdx 1 vIdx 2
              viewSpan (max 1e-6 (- (cadr maxP) (cadr minP)) (- (caddr maxP) (caddr minP)))))
      (T ;; "FRONT"
        (setq planeId "FRONT" uIdx 0 vIdx 2
              viewSpan (max 1e-6 (- (car maxP) (car minP)) (- (caddr maxP) (caddr minP)))))
    )
    (setq defShape (if (= (strcase (vl-princ-to-string (a2d:cfg 'detail-shape))) "CIRCLE")
                     'CIRCLE
                     'BOX))
    (setq microPts nil idx 0)
    (foreach f features
      (if (<= (/ (cdr (assoc 'size f)) asmSpan) (a2d:cfg 'micro-ratio))
        (progn
          (setq cc (cdr (assoc 'center f)))
          (setq microPts (cons (list idx (nth uIdx cc) (nth vIdx cc) (cdr (assoc 'size f))) microPts))
          (setq idx (1+ idx))
        )
      )
    )
    (if (< (length microPts) (a2d:cfg 'dbscan-minpts))
      nil
      (progn
        (setq eps (* (a2d:cfg 'dbscan-eps-ratio) viewSpan))
        (setq clusters (math:dbscan-2d-hashed microPts eps (a2d:cfg 'dbscan-minpts)))
        (setq snapScales '(2.0 3.0 4.0 5.0 8.0 10.0) planeCands nil)
        (foreach cl clusters
          (setq minU (cadr (car cl)) maxU minU minV (caddr (car cl)) maxV minV)
          (foreach pt cl
            (setq minU (min minU (- (cadr pt) (* 0.5 (cadddr pt))))
                  maxU (max maxU (+ (cadr pt) (* 0.5 (cadddr pt))))
                  minV (min minV (- (caddr pt) (* 0.5 (cadddr pt))))
                  maxV (max maxV (+ (caddr pt) (* 0.5 (cadddr pt)))))
          )
          (setq cu (* 0.5 (+ minU maxU))
                cv (* 0.5 (+ minV maxV)))
          (setq hw  (max 1e-4 (* 0.60 (- maxU minU)))
                hh  (max 1e-4 (* 0.60 (- maxV minV)))
                rad (* 0.65 (max 1e-4 (sqrt (+ (expt (- maxU minU) 2)
                                               (expt (- maxV minV) 2))))))
          (setq densityIdx (/ (* (float (length cl)) viewSpan) (+ (* 2.0 rad) 1e-6)))
          (if (and (>= densityIdx (a2d:cfg 'detail-thresh))
                   (< rad (* 0.24 viewSpan)))
            (progn
              (setq rawScale (/ (* 0.26 viewSpan) (max 1e-4 rad)) bestScale 2.0)
              (foreach sc snapScales
                (if (<= sc (+ rawScale 0.5)) (setq bestScale sc))
              )
              (setq planeCands
                (cons (list (cons 'view-id planeId)
                            (cons 'view-span viewSpan)
                            (cons 'shape defShape)
                            (cons 'u cu) (cons 'v cv)
                            (cons 'half-w (max hw (* 0.6 rad)))
                            (cons 'half-h (max hh (* 0.6 rad)))
                            (cons 'radius rad)
                            (cons 'mag bestScale)
                            (cons 'score densityIdx)
                            (cons 'count (length cl))
                            (cons 'enabled T))
                      planeCands))
            )
          )
        )
        planeCands
      )
    )
  )

  (setq allCands nil)
  (foreach p planes
    (setq allCands (append allCands (scan-plane p)))
  )
  (if (null allCands)
    nil
    (progn
      (setq cands (util:sort-by allCands (function (lambda (x) (cdr (assoc 'score x)))) T))
      (setq labels '("A" "B" "C" "D" "E" "F" "G" "H") selected nil dIdx 0)
      (foreach c cands
        (if (and (< dIdx (a2d:cfg 'max-details))
                 (< dIdx (length labels))
                 (not (vl-some
                        (function
                          (lambda (k)
                            (and (= (strcase (cdr (assoc 'view-id c)))
                                    (strcase (cdr (assoc 'view-id k))))
                                 (< (vdist2d (list (cdr (assoc 'u c)) (cdr (assoc 'v c)))
                                             (list (cdr (assoc 'u k)) (cdr (assoc 'v k))))
                                    (max (* 0.08 (cdr (assoc 'view-span c)))
                                         (* 1.25 (+ (cdr (assoc 'radius c))
                                                    (cdr (assoc 'radius k)))))))))
                        selected)))
          (progn
            (setq selected (cons (cons (cons 'label (nth dIdx labels)) c) selected))
            (setq dIdx (1+ dIdx))
          )
        )
      )
      (reverse selected)
    )
  )
)

;; Cylindrical Bore / Boss / Shaft Detector (Volume-to-Bounding-Cylinder Invariant)
(defun algo:detect-cylinders (features planeMode asmSpan / cands f d1 d2 len r vCyl ratio
                                                           c u v kept item dup)
  (setq cands nil)
  (foreach f features
    (if (cdr (assoc 'is-solid f))
      (progn
        (if (= planeMode 'XZ)
          (setq d1 (cdr (assoc 'dx f)) d2 (cdr (assoc 'dz f)) len (cdr (assoc 'dy f))
                c  (cdr (assoc 'center f)) u (car c) v (caddr c))
          (setq d1 (cdr (assoc 'dx f)) d2 (cdr (assoc 'dy f)) len (cdr (assoc 'dz f))
                c  (cdr (assoc 'center f)) u (car c) v (cadr c))
        )
        (setq r (* 0.25 (+ d1 d2)))
        (if (and (> r (* 0.015 asmSpan))
                 (< r (* 0.45 asmSpan))
                 (< (/ (abs (- d1 d2)) (max 1e-6 (max d1 d2))) 0.035))
          (progn
            (setq vCyl (* pi r r (max 1e-6 len)))
            (setq ratio (/ (cdr (assoc 'vol f)) vCyl))
            (if (and (>= ratio 0.14) (<= ratio 1.08))
              (setq cands (cons (list (cons 'u u) (cons 'v v) (cons 'r r) (cons 'score r)) cands))
            )
          )
        )
      )
    )
  )
  (setq cands (util:sort-by cands (function (lambda (x) (cdr (assoc 'score x)))) T))
  (setq kept nil)
  (foreach item cands
    (setq dup nil)
    (foreach k kept
      (if (< (vdist2d (list (cdr (assoc 'u item)) (cdr (assoc 'v item)))
                      (list (cdr (assoc 'u k))    (cdr (assoc 'v k))))
             (* 0.6 (+ (cdr (assoc 'r item)) (cdr (assoc 'r k)))))
        (setq dup T)
      )
    )
    (if (and (not dup) (< (length kept) (a2d:cfg 'dim-max-cyls)))
      (setq kept (cons item kept))
    )
  )
  (reverse kept)
)


(princ)
