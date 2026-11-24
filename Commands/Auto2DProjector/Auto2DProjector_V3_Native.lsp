;;; ============================================================================
;;; Auto2DProjector_V3_Native.lsp
;;; 100% Pure Native AutoCAD 3D STEP-Block to 2D & 3D Layout Generator
;;; ZERO Inventor / ZERO VIEWBASE / ZERO Dialog Dependencies
;;;
;;; Outputs Non-Overlapping ISO A1 Paper Space Layouts + 1:1 Model Space 2D Drawing:
;;;   1. <Block>_2D (+ automatic <Block>_2D_2, <Block>_2D_3... continuation sheets):
;;;      - Native SOLPROF Orthographic (Front, Top, Right) + Isometric Views
;;;      - Silverman KDE + Ray-Occlusion Section Cuts (ACIS SectionSolid +
;;;        SliceSolid background edges + Paper Space ANSI31 Cross-Hatching)
;;;      - O(N) Spatial-Hash 2D DBSCAN Magnified Detail Cutouts (Circular XCLIP)
;;;      - Strict Non-Overlapping MaxRects (BSSF) 2D Multi-Sheet Pagination Engine
;;;      - 2-Tier Clustered Chain/Overall + Cylindrical Bore Auto-Dimensions
;;;   2. 1:1 Model Space 2D Arrangement + <Block>_2D_VP (+ <Block>_2D_VP_2...):
;;;      - True 1:1 actual-size projected views, section hatches, detail cutout pieces,
;;;        and 1:1 dimensions in Model Space arranged via the Elevation-Aligned
;;;        Whitespace Algorithm (Front, Right & Sections locked on WCS Z datum)
;;;      - Exact replica Paper Space layouts (<Block>_2D_VP, <Block>_2D_VP_2...) using
;;;        individual scaled Paper Space Viewports (MVIEWs) per view and detail piece
;;;   3. <Block>_3D :
;;;      - 4 Live Locked Native 3D MVIEW Viewports (PCA Hero, Rear Conceptual,
;;;        Elevated Trimetric, and Internal X-Ray Inspection)
;;;
;;; Command: AUTO2DNATIVE
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: CONFIGURATION (ISO A1 METRIC DEFAULTS)
;;; ----------------------------------------------------------------------------
(setq *A2D-CFG*
  (list
    ;; Sheet geometry in millimeters (ISO A1 = 841 x 594; A3 = 420 x 297)
    (cons 'sheet-w           841.0)
    (cons 'sheet-h           594.0)
    (cons 'margin-left       20.0)
    (cons 'margin-other      10.0)
    (cons 'tb-w              185.0)
    (cons 'tb-h              58.0)

    ;; Projection standard: 3 = Third-Angle (ANSI), 1 = First-Angle (ISO)
    (cons 'proj-angle        3)
    (cons 'max-explode-depth 16)

    ;; Algorithmic Section Cut parameters (Silverman KDE * ln(1 + Occlusion))
    (cons 'kde-samples       64)
    (cons 'section-min-occ   2)
    (cons 'section-thresh    1.30)
    (cons 'max-sections      3)
    (cons 'hatch-pattern     "ANSI31")
    (cons 'hatch-scale-mm    1.8)

    ;; Algorithmic Detail Cutout parameters (Spatial-Hash 2D DBSCAN + XCLIP)
    (cons 'micro-ratio       0.20)
    (cons 'dbscan-eps-ratio  0.12)
    (cons 'dbscan-minpts     3)
    (cons 'detail-thresh     10.5)
    (cons 'max-details       3)
    (cons 'clip-segments     36)

    ;; Auto-Dimensioning parameters (Paper Space mm)
    (cons 'dim-txt-h         2.8)
    (cons 'dim-arrow-sz      2.5)
    (cons 'dim-tier1-off     15.0)
    (cons 'dim-tier2-off     26.0)
    (cons 'dim-min-gap-mm    13.0)
    (cons 'dim-max-chains    6)
    (cons 'dim-max-cyls      3)

    ;; Entropy, Simulated Annealing Packing & Whitespace Relaxation
    (cons 'voxel-res         5)
    (cons 'pack-gap-mm       16.0)
    (cons 'target-fill-ratio 0.76)
    (cons 'sa-iterations     48)
    (cons 'relax-iterations  16)
  )
)

(defun a2d:cfg (key) (cdr (assoc key *A2D-CFG*)))

;;; ----------------------------------------------------------------------------
;;; SECTION 2: UTILITIES, VECTOR MATH & JACOBI 3x3 EIGENSOLVER
;;; ----------------------------------------------------------------------------

(defun math:floor (x / fx)
  (setq fx (fix x))
  (if (and (< x 0.0) (/= x (float fx))) (1- fx) fx)
)

(defun util:replace-nth (idx val lst / i res)
  (setq i 0 res nil)
  (foreach item lst
    (setq res (cons (if (= i idx) val item) res))
    (setq i (1+ i))
  )
  (reverse res)
)

;; Safe insertion sort (avoids AutoLISP vl-sort duplicate-element bug)
(defun util:sort-by (lst keyFn desc / sorted insert-item)
  (defun insert-item (item acc / head tail kItem kHead cmp)
    (if (null acc)
      (list item)
      (progn
        (setq head (car acc) tail (cdr acc))
        (setq kItem (apply keyFn (list item)))
        (setq kHead (apply keyFn (list head)))
        (setq cmp (if desc (> kItem kHead) (< kItem kHead)))
        (if cmp (cons item acc) (cons head (insert-item item tail)))
      )
    )
  )
  (setq sorted nil)
  (foreach x lst (setq sorted (insert-item x sorted)))
  sorted
)

(defun util:sanitize-name (str / bad ch res i)
  (setq bad '("\\" "/" ":" "*" "?" "\"" "<" ">" "|" "`" ";") res "" i 1)
  (while (<= i (strlen str))
    (setq ch (substr str i 1))
    (if (member ch bad)
      (setq res (strcat res "_"))
      (setq res (strcat res ch))
    )
    (setq i (1+ i))
  )
  (if (= res "") (setq res "STEP_MODEL"))
  (if (> (strlen res) 18) (substr res 1 18) res)
)

(defun math:scale-to-str (sc / inv r)
  (if (>= sc 0.9999)
    (progn
      (setq r (float (fix (+ sc 0.5))))
      (if (< (abs (- sc r)) 0.02)
        (strcat (itoa (fix r)) ":1")
        (strcat (rtos sc 2 2) ":1")
      )
    )
    (progn
      (setq inv (/ 1.0 sc)
            r   (float (fix (+ inv 0.5))))
      (if (< (abs (- inv r)) 0.02)
        (strcat "1:" (itoa (fix r)))
        (strcat "1:" (rtos inv 2 1))
      )
    )
  )
)

;; Dense ISO/DIN engineering scale ladder (~1.25x geometric progression)
;; Eliminates 2x-step quantization whitespace loss (worst-case area fill >= 64% vs 25%)
(defun math:eng-scales ()
  '(10.0 8.0 6.0 5.0 4.0 3.0 2.5 2.0 1.5 1.25 1.0
    0.8 0.75 0.6 0.5 0.4 0.33333333 0.25 0.2 0.16666667
    0.125 0.1 0.08 0.06666667 0.05 0.04 0.03333333 0.025
    0.02 0.015 0.0125 0.01 0.008 0.005 0.004 0.0025 0.002 0.001)
)

;; Overflow-safe 16-bit-modulus LCG PRNG for Metropolis Simulated Annealing noise
(setq *A2D-RNG* 42197)
(defun math:rng-seed (s) (setq *A2D-RNG* (rem (abs (fix s)) 65536)))
(defun math:rng-01 ()
  (setq *A2D-RNG* (rem (+ (* *A2D-RNG* 25173) 13849) 65536))
  (/ (float *A2D-RNG*) 65536.0)
)
(defun math:rng-int (n)
  (if (<= n 1) 0 (min (1- n) (fix (* (math:rng-01) (float n)))))
)

(defun util:swap-nth (lst i j / vi vj)
  (if (= i j)
    lst
    (progn
      (setq vi (nth i lst) vj (nth j lst))
      (util:replace-nth j vi (util:replace-nth i vj lst))
    )
  )
)

(defun v+ (a b) (mapcar '+ a b))
(defun v- (a b) (mapcar '- a b))
(defun v* (v s) (mapcar (function (lambda (c) (* (float c) (float s)))) v))
(defun vdot (a b) (apply '+ (mapcar '* a b)))

(defun vcross (a b)
  (list
    (- (* (cadr a) (caddr b)) (* (caddr a) (cadr b)))
    (- (* (caddr a) (car b))  (* (car a)  (caddr b)))
    (- (* (car a)  (cadr b))  (* (cadr a) (car b)))
  )
)

(defun vlen (v) (sqrt (max 0.0 (vdot v v))))

(defun vnorm (v / len)
  (setq len (vlen v))
  (if (< len 1e-12) '(0.0 0.0 1.0) (v* v (/ 1.0 len)))
)

(defun vdist2d (a b / dx dy)
  (setq dx (- (car a) (car b))
        dy (- (cadr a) (cadr b)))
  (sqrt (+ (* dx dx) (* dy dy)))
)

(defun mat:get (m r c) (nth c (nth r m)))
(defun mat:set (m r c val)
  (util:replace-nth r (util:replace-nth c (float val) (nth r m)) m)
)
(defun mat:eye3 () '((1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0)))

;; Cyclic Jacobi 3x3 Real Symmetric Eigensolver
(defun math:jacobi-3x3 (matA / A V iter maxIter p q maxOff apq app aqq tau tVal c s
                               r arp arq newRp newRq newPp newQq vrp vrq pairs col)
  (setq A (mapcar (function (lambda (row) (mapcar 'float row))) matA))
  (setq V (mat:eye3) iter 0 maxIter 40)

  (while (< iter maxIter)
    (setq p 0 q 1 maxOff (abs (mat:get A 0 1)))
    (if (> (abs (mat:get A 0 2)) maxOff) (setq p 0 q 2 maxOff (abs (mat:get A 0 2))))
    (if (> (abs (mat:get A 1 2)) maxOff) (setq p 1 q 2 maxOff (abs (mat:get A 1 2))))

    (if (< maxOff 1e-10)
      (setq iter maxIter)
      (progn
        (setq app (mat:get A p p) aqq (mat:get A q q) apq (mat:get A p q))
        (setq tau (/ (- aqq app) (* 2.0 apq)))
        (setq tVal
          (if (>= tau 0.0)
            (/ 1.0 (+ tau (sqrt (+ 1.0 (* tau tau)))))
            (/ -1.0 (- (sqrt (+ 1.0 (* tau tau))) tau))
          )
        )
        (setq c (/ 1.0 (sqrt (+ 1.0 (* tVal tVal)))) s (* tVal c))

        (foreach r '(0 1 2)
          (if (and (/= r p) (/= r q))
            (progn
              (setq arp (mat:get A r p) arq (mat:get A r q))
              (setq newRp (- (* c arp) (* s arq))
                    newRq (+ (* s arp) (* c arq)))
              (setq A (mat:set A r p newRp) A (mat:set A p r newRp)
                    A (mat:set A r q newRq) A (mat:set A q r newRq))
            )
          )
        )
        (setq newPp (+ (- (* c c app) (* 2.0 s c apq)) (* s s aqq))
              newQq (+ (+ (* s s app) (* 2.0 s c apq)) (* c c aqq)))
        (setq A (mat:set A p p newPp) A (mat:set A q q newQq)
              A (mat:set A p q 0.0)   A (mat:set A q p 0.0))

        (foreach r '(0 1 2)
          (setq vrp (mat:get V r p) vrq (mat:get V r q))
          (setq V (mat:set V r p (- (* c vrp) (* s vrq)))
                V (mat:set V r q (+ (* s vrp) (* c vrq))))
        )
        (setq iter (1+ iter))
      )
    )
  )

  (setq pairs nil)
  (foreach col '(0 1 2)
    (setq pairs
      (cons (cons (max 0.0 (mat:get A col col))
                  (vnorm (list (mat:get V 0 col) (mat:get V 1 col) (mat:get V 2 col))))
            pairs))
  )
  (util:sort-by pairs 'car T)
)

;; Orthonormal Right-Handed View Basis (xAx yAx zAx) with det = +1
(defun math:view-basis (vdir / zAx xAx yAx)
  (setq zAx (vnorm vdir))
  (cond
    ((> (caddr zAx) 0.999)
      (setq xAx '(1.0 0.0 0.0) yAx '(0.0 1.0 0.0) zAx '(0.0 0.0 1.0))
    )
    ((< (caddr zAx) -0.999)
      (setq xAx '(1.0 0.0 0.0) yAx '(0.0 -1.0 0.0) zAx '(0.0 0.0 -1.0))
    )
    (T
      (setq xAx (vnorm (vcross '(0.0 0.0 1.0) zAx)))
      (setq yAx (vnorm (vcross zAx xAx)))
    )
  )
  (list xAx yAx zAx)
)

;; Rigid 4x4 Transform mapping world point 'origin' -> (0,0,0) and 'basis' -> WCS XYZ
(defun math:world-to-basis-tmatrix (origin basis / xAx yAx zAx tx ty tz)
  (setq xAx (car basis) yAx (cadr basis) zAx (caddr basis))
  (setq tx (- (vdot origin xAx))
        ty (- (vdot origin yAx))
        tz (- (vdot origin zAx)))
  (vlax-tmatrix
    (list
      (list (float (car xAx)) (float (cadr xAx)) (float (caddr xAx)) (float tx))
      (list (float (car yAx)) (float (cadr yAx)) (float (caddr yAx)) (float ty))
      (list (float (car zAx)) (float (cadr zAx)) (float (caddr zAx)) (float tz))
      (list 0.0 0.0 0.0 1.0)
    )
  )
)

(defun math:project-pt-2d (pt origin basis / rel)
  (setq rel (v- pt origin))
  (list (vdot rel (car basis)) (vdot rel (cadr basis)))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: SILVERMAN KDE, SHANNON ENTROPY & O(N) SPATIAL-HASH 2D DBSCAN
;;; ----------------------------------------------------------------------------

(defun math:weighted-mean (vals weights / sW)
  (setq sW (apply '+ weights))
  (if (< sW 1e-12) 0.0 (/ (apply '+ (mapcar '* vals weights)) sW))
)

(defun math:weighted-stddev (vals weights / mu sW sVar)
  (setq mu (math:weighted-mean vals weights) sW (apply '+ weights))
  (if (< sW 1e-12)
    1.0
    (progn
      (setq sVar (apply '+ (mapcar (function (lambda (x w) (* w (* (- x mu) (- x mu))))) vals weights)))
      (sqrt (max 1e-12 (/ sVar sW)))
    )
  )
)

(defun math:kde-1d (vals weights minV maxV nSamples / n sig span bw step i u acc normW z dVal res)
  (setq n (length vals) span (max 1e-6 (- maxV minV)))
  (setq sig (math:weighted-stddev vals weights))
  (setq bw (max (* 0.04 span) (* 1.06 sig (expt (float (max 1 n)) -0.2))))
  (setq normW (max 1e-12 (apply '+ weights)))
  (setq step (/ span (float (max 2 (1- nSamples)))) i 0 res nil)

  (while (< i nSamples)
    (setq u (+ minV (* (float i) step)) acc 0.0)
    (mapcar
      (function (lambda (x w)
        (setq z (/ (- u x) bw))
        (setq acc (+ acc (* (/ w normW) (exp (* -0.5 z z)))))
      ))
      vals weights
    )
    (setq dVal (* acc (/ span (* bw 2.50662827))))
    (setq res (cons (list u dVal) res))
    (setq i (1+ i))
  )
  (reverse res)
)

(defun math:shannon-voxel-entropy (features minP maxP gridN / spanX spanY spanZ bins
                                   f c ix iy iz key cell total H p)
  (setq spanX (max 1e-6 (- (car maxP) (car minP)))
        spanY (max 1e-6 (- (cadr maxP) (cadr minP)))
        spanZ (max 1e-6 (- (caddr maxP) (caddr minP))))
  (setq bins nil total 0.0)
  (foreach f features
    (setq c (cdr (assoc 'center f)))
    (setq ix (min (1- gridN) (max 0 (fix (* gridN (/ (- (car c) (car minP)) spanX)))))
          iy (min (1- gridN) (max 0 (fix (* gridN (/ (- (cadr c) (cadr minP)) spanY)))))
          iz (min (1- gridN) (max 0 (fix (* gridN (/ (- (caddr c) (caddr minP)) spanZ))))))
    (setq key (+ (* ix gridN gridN) (* iy gridN) iz))
    (setq cell (assoc key bins))
    (if cell
      (setq bins (subst (cons key (+ (cdr cell) 1.0)) cell bins))
      (setq bins (cons (cons key 1.0) bins))
    )
    (setq total (+ total 1.0))
  )
  (if (<= total 1.0)
    0.0
    (progn
      (setq H 0.0)
      (foreach cell bins
        (setq p (/ (cdr cell) total))
        (if (> p 0.0) (setq H (- H (* p (log p)))))
      )
      (/ H (max 1e-6 (log (float (* gridN gridN gridN)))))
    )
  )
)

;; Spatial-Hash Grid 2D DBSCAN: O(N) expected runtime on dense STEP assemblies
(defun math:dbscan-2d-hashed (pts eps minPts / grid p gx gy key cell ptMap visited assigned
                                              clusters nbrs queue curIdx curPt curNbrs nIdx
                                              clusterPts grid-neighbors)
  (setq grid nil ptMap nil)
  (foreach p pts
    (setq ptMap (cons (cons (car p) p) ptMap))
    (setq gx (math:floor (/ (cadr p) eps))
          gy (math:floor (/ (caddr p) eps))
          key (strcat (itoa gx) "," (itoa gy)))
    (setq cell (assoc key grid))
    (if cell
      (setq grid (subst (cons key (cons p (cdr cell))) cell grid))
      (setq grid (cons (cons key (list p)) grid))
    )
  )

  (defun grid-neighbors (targetPt / tp gx gy dx dy k bkt q res)
    (setq tp (list (cadr targetPt) (caddr targetPt))
          gx (math:floor (/ (car tp) eps))
          gy (math:floor (/ (cadr tp) eps))
          res nil)
    (foreach dx '(-1 0 1)
      (foreach dy '(-1 0 1)
        (setq k (strcat (itoa (+ gx dx)) "," (itoa (+ gy dy))))
        (setq bkt (cdr (assoc k grid)))
        (foreach q bkt
          (if (<= (vdist2d tp (list (cadr q) (caddr q))) eps)
            (setq res (cons (car q) res))
          )
        )
      )
    )
    res
  )

  (setq visited nil assigned nil clusters nil)
  (foreach p pts
    (setq curIdx (car p))
    (if (not (member curIdx visited))
      (progn
        (setq visited (cons curIdx visited))
        (setq nbrs (grid-neighbors p))
        (if (>= (length nbrs) minPts)
          (progn
            (setq clusterPts (list p)
                  assigned (cons curIdx assigned)
                  queue (vl-remove curIdx nbrs))
            (while queue
              (setq curIdx (car queue) queue (cdr queue))
              (setq curPt (cdr (assoc curIdx ptMap)))
              (if (not (member curIdx visited))
                (progn
                  (setq visited (cons curIdx visited))
                  (setq curNbrs (grid-neighbors curPt))
                  (if (>= (length curNbrs) minPts)
                    (foreach nIdx curNbrs
                      (if (and (not (member nIdx queue))
                               (not (member nIdx assigned)))
                        (setq queue (append queue (list nIdx)))
                      )
                    )
                  )
                )
              )
              (if (not (member curIdx assigned))
                (progn
                  (setq assigned (cons curIdx assigned))
                  (setq clusterPts (cons curPt clusterPts))
                )
              )
            )
            (setq clusters (cons clusterPts clusters))
          )
        )
      )
    )
  )
  clusters
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: STEP RECURSIVE DECOMPOSITION & FEATURE EXTRACTION
;;; ----------------------------------------------------------------------------

(defun geom:get-bbox (vlaObj / minSa maxSa res)
  (setq res (vl-catch-all-apply 'vla-GetBoundingBox (list vlaObj 'minSa 'maxSa)))
  (if (vl-catch-all-error-p res)
    nil
    (list (vlax-safearray->list minSa) (vlax-safearray->list maxSa))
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

;; Clones & explodes STEP block into temp Model Space entities for analysis + SOLPROF
;; Original STEP block remains completely untouched.
(defun geom:clone-and-explode-step (blkVla maxDepth / clone queue nextQueue depth obj expRes
                                                      solids others allTemp oName)
  (setq clone (vla-Copy blkVla))
  (setq queue (list clone) depth 0 solids nil others nil allTemp nil)

  (while (and queue (< depth maxDepth))
    (setq nextQueue nil)
    (foreach obj queue
      (setq oName (vla-get-ObjectName obj))
      (if (= oName "AcDbBlockReference")
        (progn
          (setq expRes (vl-catch-all-apply 'vla-Explode (list obj)))
          (vl-catch-all-apply 'vla-Delete (list obj))
          (if (not (vl-catch-all-error-p expRes))
            (foreach sub (vlax-safearray->list (vlax-variant-value expRes))
              (setq nextQueue (cons sub nextQueue))
            )
          )
        )
        (progn
          (setq allTemp (cons obj allTemp))
          (if (= oName "AcDb3dSolid")
            (setq solids (cons obj solids))
            (setq others (cons obj others))
          )
        )
      )
    )
    (setq queue nextQueue depth (1+ depth))
  )

  (foreach obj queue
    (setq allTemp (cons obj allTemp))
    (if (= (vla-get-ObjectName obj) "AcDb3dSolid")
      (setq solids (cons obj solids))
      (setq others (cons obj others))
    )
  )
  (list allTemp solids others)
)

(defun geom:extract-step-features (entList / features obj oName bb p1 p2 dx dy dz c vol
                                             isSolid isBody vRes cRes charSize totalVol)
  (setq features nil totalVol 0.0)
  (foreach obj entList
    (setq bb (geom:get-bbox obj))
    (if bb
      (progn
        (setq oName (vla-get-ObjectName obj))
        (setq p1 (car bb) p2 (cadr bb))
        (setq dx (max 1e-6 (- (car p2) (car p1)))
              dy (max 1e-6 (- (cadr p2) (cadr p1)))
              dz (max 1e-6 (- (caddr p2) (caddr p1))))
        (setq charSize (max dx dy dz))
        (setq isSolid (= oName "AcDb3dSolid")
              isBody  (or isSolid (= oName "AcDbBody") (= oName "AcDbSubDMesh") (wcmatch oName "*Surface*")))
        (if isSolid
          (progn
            (setq vRes (vl-catch-all-apply 'vla-get-Volume (list obj)))
            (setq cRes (vl-catch-all-apply 'vla-get-Centroid (list obj)))
            (setq vol (if (not (vl-catch-all-error-p vRes)) (abs vRes) (* dx dy dz)))
            (setq c   (if (not (vl-catch-all-error-p cRes))
                        (vlax-safearray->list (vlax-variant-value cRes))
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
              (cons 'center c)
              (cons 'vol (max 1e-6 vol))
              (cons 'size charSize)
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

;; Silverman KDE * ln(1 + Ray-Occlusion) Section-Cut Detector
(defun algo:detect-sections (features minP maxP / solidFeats analyze-axis candX candY
                                                  allCands selected c idx labels)
  (setq solidFeats (vl-remove-if-not (function (lambda (f) (cdr (assoc 'is-solid f)))) features))

  (defun analyze-axis (axisIdx axisSym / vals weights lo hi span kde scores item u dVal
                                         occ f p1 p2 n i prev cur next peaks best kept minSep s)
    (setq lo (nth axisIdx minP) hi (nth axisIdx maxP) span (max 1e-6 (- hi lo)))
    (setq vals    (mapcar (function (lambda (f) (nth axisIdx (cdr (assoc 'center f))))) solidFeats))
    (setq weights (mapcar (function (lambda (f) (cdr (assoc 'vol f)))) solidFeats))
    (setq kde (math:kde-1d vals weights lo hi (a2d:cfg 'kde-samples)))

    (setq scores nil)
    (foreach item kde
      (setq u (car item) dVal (cadr item) occ 0)
      (foreach f solidFeats
        (setq p1 (nth axisIdx (cdr (assoc 'minp f)))
              p2 (nth axisIdx (cdr (assoc 'maxp f))))
        (if (and (<= p1 u) (>= p2 u)) (setq occ (1+ occ)))
      )
      (setq s (* dVal (+ 1.0 (log (float (1+ occ))))))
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
                                (cons 'occ (caddr cur)))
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
        (setq kept (cons best kept))
      )
    )
    kept
  )

  (if (< (length solidFeats) 1)
    nil
    (progn
      (setq candX (analyze-axis 0 'X) candY (analyze-axis 1 'Y))
      (setq allCands (util:sort-by (append candX candY)
                                   (function (lambda (x) (cdr (assoc 'score x)))) T))
      (setq labels '("A" "B" "C" "D" "E") selected nil idx 0)
      (foreach c allCands
        (if (< idx (a2d:cfg 'max-sections))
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

;; Spatial-Hash 2D DBSCAN Micro-Feature Detail Detector (Front View X-Z plane)
(defun algo:detect-details (features minP maxP / asmSpan viewSpan microPts idx f c
                            eps clusters cl minU maxU minV maxV cu cv rad pt densityIdx
                            rawScale snapScales bestScale sc cands selected dIdx labels)
  (setq asmSpan  (max 1e-6 (- (car maxP) (car minP))
                           (- (cadr maxP) (cadr minP))
                           (- (caddr maxP) (caddr minP))))
  (setq viewSpan (max 1e-6 (- (car maxP) (car minP))
                           (- (caddr maxP) (caddr minP))))

  (setq microPts nil idx 0)
  (foreach f features
    (if (<= (/ (cdr (assoc 'size f)) asmSpan) (a2d:cfg 'micro-ratio))
      (progn
        (setq c (cdr (assoc 'center f)))
        (setq microPts (cons (list idx (car c) (caddr c) (cdr (assoc 'size f))) microPts))
        (setq idx (1+ idx))
      )
    )
  )

  (if (< (length microPts) (a2d:cfg 'dbscan-minpts))
    nil
    (progn
      (setq eps (* (a2d:cfg 'dbscan-eps-ratio) viewSpan))
      (setq clusters (math:dbscan-2d-hashed microPts eps (a2d:cfg 'dbscan-minpts)))
      (setq snapScales '(2.0 3.0 4.0 5.0 8.0 10.0) cands nil)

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
        (setq rad (* 0.65 (max 1e-4 (sqrt (+ (expt (- maxU minU) 2)
                                             (expt (- maxV minV) 2))))))
        (setq densityIdx (/ (* (float (length cl)) viewSpan) (+ (* 2.0 rad) 1e-6)))

        (if (and (>= densityIdx (a2d:cfg 'detail-thresh))
                 (< rad (* 0.24 viewSpan)))
          (progn
            (setq rawScale (/ (* 0.26 viewSpan) (max 1e-4 rad)) bestScale 2.0)
            (foreach sc snapScales
              (if (<= sc (+ rawScale 0.5)) (setq bestScale sc))
            )
            (setq cands
              (cons (list (cons 'u cu) (cons 'v cv)
                          (cons 'radius rad)
                          (cons 'mag bestScale)
                          (cons 'score densityIdx)
                          (cons 'count (length cl)))
                    cands))
          )
        )
      )
      (setq cands (util:sort-by cands (function (lambda (x) (cdr (assoc 'score x)))) T))
      (setq labels '("A" "B" "C" "D" "E" "F" "G" "H") selected nil dIdx 0)
      (foreach c cands
        (if (and (< dIdx (a2d:cfg 'max-details))
                 (not (vl-some
                        (function
                          (lambda (k)
                            (< (vdist2d (list (cdr (assoc 'u c)) (cdr (assoc 'v c)))
                                        (list (cdr (assoc 'u k)) (cdr (assoc 'v k))))
                               (max (* 0.08 viewSpan)
                                    (* 1.25 (+ (cdr (assoc 'radius c))
                                               (cdr (assoc 'radius k))))))))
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

;;; ----------------------------------------------------------------------------
;;; SECTION 6: PURE NATIVE AUTOCAD 2D PROJECTION, SECTION & XCLIP ENGINES
;;; ----------------------------------------------------------------------------

(defun draft:ensure-linetype (doc ltName / lts)
  (if (null (tblsearch "LTYPE" ltName))
    (progn
      (setq lts (vla-get-Linetypes doc))
      (vl-catch-all-apply 'vla-Load (list lts ltName "acadiso.lin"))
      (if (null (tblsearch "LTYPE" ltName))
        (vl-catch-all-apply 'vla-Load (list lts ltName "acad.lin"))
      )
    )
  )
)

(defun draft:ensure-layers (doc / layers spec lay)
  (draft:ensure-linetype doc "HIDDEN")
  (draft:ensure-linetype doc "CENTER")
  (draft:ensure-linetype doc "DASHED")
  (setq layers (vla-get-Layers doc))

  (foreach spec
    '(("A2D-VISIBLE" 7 "Continuous")
      ("A2D-HIDDEN"  8 "HIDDEN")
      ("A2D-SECTION" 1 "Continuous")
      ("A2D-HATCH"   9 "Continuous")
      ("A2D-DETAIL"  4 "DASHED")
      ("A2D-CUTLINE" 6 "CENTER")
      ("A2D-DIM"     6 "Continuous")
      ("A2D-ANNO"    2 "Continuous")
      ("A2D-BORDER"  7 "Continuous")
      ("A2D-TITLE"   3 "Continuous")
      ("A2D-VPFRAME" 8 "Continuous"))
    (setq lay (vl-catch-all-apply 'vla-Add (list layers (car spec))))
    (if (not (vl-catch-all-error-p lay))
      (progn
        (vla-put-Color lay (cadr spec))
        (vl-catch-all-apply 'vla-put-Linetype (list lay (caddr spec)))
      )
    )
  )
)

(defun draft:normalize-block-def (doc blkName / bEnt subEnt vlaSub)
  (setq bEnt (tblobjname "BLOCK" blkName))
  (if bEnt
    (progn
      (setq subEnt (entnext bEnt))
      (while subEnt
        (setq vlaSub (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
        (if (and vlaSub (not (vl-catch-all-error-p vlaSub)))
          (progn
            (vl-catch-all-apply 'vla-put-Layer (list vlaSub "0"))
            (vl-catch-all-apply 'vla-put-Color (list vlaSub acByLayer))
            (vl-catch-all-apply 'vla-put-Linetype (list vlaSub "ByLayer"))
          )
        )
        (setq subEnt (entnext subEnt))
      )
    )
  )
)

;; Transfer Model Space entities cleanly into a target Paper Space Layout Block
;; and delete the temporary Model Space originals.
(defun util:transfer-to-space (doc targetSpace entList / n sa i obj res)
  (if (null entList)
    nil
    (progn
      (setq n (length entList))
      (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n))))
      (setq i 0)
      (foreach obj entList
        (vlax-safearray-put-element sa i obj)
        (setq i (1+ i))
      )
      (setq res (vl-catch-all-apply 'vla-CopyObjects (list doc sa targetSpace)))
      (foreach obj entList (vl-catch-all-apply 'vla-Delete (list obj)))
      (if (vl-catch-all-error-p res)
        nil
        (vlax-safearray->list (vlax-variant-value res))
      )
    )
  )
)

;; Copy entities into a target Paper Space Layout Block without deleting originals
(defun util:copy-to-space (doc targetSpace entList / n sa i obj res)
  (if (null entList)
    nil
    (progn
      (setq n (length entList))
      (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n))))
      (setq i 0)
      (foreach obj entList
        (vlax-safearray-put-element sa i obj)
        (setq i (1+ i))
      )
      (setq res (vl-catch-all-apply 'vla-CopyObjects (list doc sa targetSpace)))
      (if (vl-catch-all-error-p res)
        nil
        (vlax-safearray->list (vlax-variant-value res))
      )
    )
  )
)

;; Clone a list of VLA entities in place within the same owner space
(defun util:clone-ent-list (entList / res obj c)
  (setq res nil)
  (foreach obj entList
    (setq c (vl-catch-all-apply 'vla-Copy (list obj)))
    (if (and c (not (vl-catch-all-error-p c)))
      (setq res (cons c res))
    )
  )
  (reverse res)
)

;; Re-center a list of Model Space 2D entities around (0,0,0) using their true 2D AABB
(defun geom:center-ms-ents (msEnts / bb p1 p2 cx cy cz obj)
  (setq bb (geom:group-bbox msEnts))
  (if bb
    (progn
      (setq p1 (car bb) p2 (cadr bb)
            cx (* 0.5 (+ (car p1) (car p2)))
            cy (* 0.5 (+ (cadr p1) (cadr p2)))
            cz (caddr p1))
      (foreach obj msEnts
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point cx cy cz) (vlax-3d-point 0.0 0.0 0.0)))
      )
      (list (max 1e-4 (- (car p2) (car p1)))
            (max 1e-4 (- (cadr p2) (cadr p1))))
    )
    nil
  )
)

;; Re-center Model Space 2D entities in X only (cx -> 0.0, cz -> 0.0) while
;; strictly preserving Y (0.0 -> 0.0) so WCS Z-elevation datum stays locked to center3d!
(defun geom:center-ms-ents-x-only (msEnts / bb p1 p2 cx cz obj)
  (setq bb (geom:group-bbox msEnts))
  (if bb
    (progn
      (setq p1 (car bb) p2 (cadr bb)
            cx (* 0.5 (+ (car p1) (car p2)))
            cz (caddr p1))
      (foreach obj msEnts
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point cx 0.0 cz) (vlax-3d-point 0.0 0.0 0.0)))
      )
      (list (max 1e-4 (- (car p2) (car p1)))
            (max 1e-4 (- (cadr p2) (cadr p1))))
    )
    nil
  )
)

;; Analytical 2D wireframe projection fallback for non-solid lines / 3DFaces
(defun draft:project-wireframe (mspace otherEnts origin basis / created obj oName p1 p2
                                                                u1 u2 coords i nPts a b ln)
  (setq created nil)
  (foreach obj otherEnts
    (setq oName (vla-get-ObjectName obj))
    (cond
      ((= oName "AcDbLine")
        (setq p1 (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint obj)))
              p2 (vlax-safearray->list (vlax-variant-value (vla-get-EndPoint obj))))
        (setq u1 (math:project-pt-2d p1 origin basis)
              u2 (math:project-pt-2d p2 origin basis))
        (if (> (vdist2d u1 u2) 1e-6)
          (progn
            (setq ln (vla-AddLine mspace
                                  (vlax-3d-point (car u1) (cadr u1) 0.0)
                                  (vlax-3d-point (car u2) (cadr u2) 0.0)))
            (vla-put-Layer ln "A2D-VISIBLE")
            (setq created (cons ln created))
          )
        )
      )
      ((= oName "AcDbFace")
        (setq coords (vlax-safearray->list (vlax-variant-value (vla-get-Coordinates obj))))
        (setq nPts (/ (length coords) 3) i 0)
        (while (< i nPts)
          (setq a (list (nth (* i 3) coords) (nth (+ (* i 3) 1) coords) (nth (+ (* i 3) 2) coords)))
          (setq b (list (nth (* (rem (1+ i) nPts) 3) coords)
                        (nth (+ (* (rem (1+ i) nPts) 3) 1) coords)
                        (nth (+ (* (rem (1+ i) nPts) 3) 2) coords)))
          (setq u1 (math:project-pt-2d a origin basis)
                u2 (math:project-pt-2d b origin basis))
          (if (> (vdist2d u1 u2) 1e-6)
            (progn
              (setq ln (vla-AddLine mspace
                                    (vlax-3d-point (car u1) (cadr u1) 0.0)
                                    (vlax-3d-point (car u2) (cadr u2) 0.0)))
              (vla-put-Layer ln "A2D-VISIBLE")
              (setq created (cons ln created))
            )
          )
          (setq i (1+ i))
        )
      )
    )
  )
  created
)

;; Pure Native AutoCAD SOLPROF Projection (Zero Inventor)
;; Projects solidSS onto WCS Z=0 centered exactly on projected 'origin'.
;; Returns list of Model Space VLA entities (PV/PH blocks + wireframe).
(defun native:run-solprof (doc mspace scratchLay solidSS otherEnts origin vdir /
                           basis tMat lastE curE ed vlaE layName projBlks wireEnts bb)
  (setq basis (math:view-basis vdir)
        tMat  (math:world-to-basis-tmatrix origin basis)
        projBlks nil)

  (if (and solidSS (> (sslength solidSS) 0))
    (progn
      (setvar "CTAB" scratchLay)
      (command "_.PSPACE")
      (command "_.ZOOM" "_Extents")
      (command "_.MSPACE")
      (command "_.UCS" "_World")
      (setvar "PERSPECTIVE" 0)
      (command "_.-VPOINT" (list (car vdir) (cadr vdir) (caddr vdir)))
      (command "_.ZOOM" "_Object" solidSS "")

      (setq lastE (entlast))
      (command "_.SOLPROF" solidSS "" "_Y" "_Y" "_Y")
      (command "_.PSPACE")
      (setvar "CTAB" "Model")

      (setq curE (if lastE (entnext lastE) nil))
      (while curE
        (setq ed (entget curE))
        (if (and (= (cdr (assoc 0 ed)) "INSERT")
                 (= (cdr (assoc 410 ed)) "Model"))
          (progn
            (setq vlaE (vlax-ename->vla-object curE))
            (setq layName (strcase (vla-get-Layer vlaE)))
            (draft:normalize-block-def doc (vla-get-Name vlaE))
            (cond
              ((wcmatch layName "PV-*") (vla-put-Layer vlaE "A2D-VISIBLE"))
              ((wcmatch layName "PH-*") (vla-put-Layer vlaE "A2D-HIDDEN"))
              (T (vla-put-Layer vlaE "A2D-VISIBLE"))
            )
            (vla-TransformBy vlaE tMat)
            ;; Flatten Z to 0.0 without shifting exact (u, v) alignment to origin
            (setq bb (geom:get-bbox vlaE))
            (if bb
              (vla-Move vlaE (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                             (vlax-3d-point 0.0 0.0 0.0))
            )
            (setq projBlks (cons vlaE projBlks))
          )
        )
        (setq curE (entnext curE))
      )
    )
  )

  (setq wireEnts (if otherEnts (draft:project-wireframe mspace otherEnts origin basis) nil))
  (append projBlks wireEnts)
)

;; Transfer projected entities into Paper Space, scale by 'sc', place at 'targetCtr'
(defun native:place-view-in-pspace (doc pspace msEnts sc targetCtr / psEnts obj)
  (setq psEnts (util:transfer-to-space doc pspace msEnts))
  (foreach obj psEnts
    (vla-ScaleEntity obj (vlax-3d-point 0.0 0.0 0.0) sc)
    (vla-Move obj (vlax-3d-point 0.0 0.0 0.0)
                  (vlax-3d-point (car targetCtr) (cadr targetCtr) 0.0))
    ;; Compensate dashed hidden linetype scale for Paper Space readability
    (if (= (strcase (vla-get-Layer obj)) "A2D-HIDDEN")
      (vl-catch-all-apply 'vla-put-LinetypeScale (list obj (/ 0.55 (max 1e-4 sc))))
    )
  )
  psEnts
)

;; Pure Native ACIS Full Section Cut Geometry Generator in Model Space (centered at origin):
;;   1. vla-SectionSolid -> Exact cut face Regions (transformed by tMat around origin)
;;   2. vla-SliceSolid + SOLPROF -> True background edges behind cut plane (around origin)
;; Returns un-shifted 1:1 Model Space entities (bgEnts + regions) whose local Y=0 is caddr origin.
(defun native:build-section-ms-geometry (doc mspace scratchLay solids secSpec origin /
                                         axis coord vdir basis xAx yAx tMat
                                         p0 pt1 pt2 pt3 regions bgSolids s bb sMin sMax
                                         regRes clone bgSS bgEnts)
  (setq axis  (cdr (assoc 'axis secSpec))
        coord (cdr (assoc 'coord secSpec)))

  ;; Section basis: X-cut looks along Right View (+X->-X); Y-cut looks along Front (-Y->+Y)
  (if (= axis 'X)
    (setq vdir '(1.0 0.0 0.0)
          p0   (list coord (cadr origin) (caddr origin)))
    (setq vdir '(0.0 -1.0 0.0)
          p0   (list (car origin) coord (caddr origin)))
  )
  (setq basis (math:view-basis vdir)
        xAx   (car basis)
        yAx   (cadr basis)
        tMat  (math:world-to-basis-tmatrix origin basis))

  ;; Right-hand rule: (p2 - p1) x (p3 - p1) = yAx x xAx = -zAx (points into kept background)
  (setq pt1 (vlax-3d-point p0)
        pt2 (vlax-3d-point (v+ p0 yAx))
        pt3 (vlax-3d-point (v+ p0 xAx)))

  (setq regions nil bgSolids nil)
  (foreach s solids
    (setq bb (geom:get-bbox s))
    (if bb
      (progn
        (setq sMin (if (= axis 'X) (car (car bb))  (cadr (car bb)))
              sMax (if (= axis 'X) (car (cadr bb)) (cadr (cadr bb))))

        ;; 1. Exact ACIS Cut Face Region if solid crosses cutting plane
        (if (and (<= sMin coord) (>= sMax coord))
          (progn
            (setq regRes (vl-catch-all-apply 'vla-SectionSolid (list s pt1 pt2 pt3)))
            (if (and (not (vl-catch-all-error-p regRes))
                     regRes
                     (= (vla-get-ObjectName regRes) "AcDbRegion"))
              (if (> (vla-get-Area regRes) 1e-6)
                (progn
                  (vla-TransformBy regRes tMat)
                  (setq bb (geom:get-bbox regRes))
                  (if bb
                    (vla-Move regRes (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                                     (vlax-3d-point 0.0 0.0 0.0))
                  )
                  (vla-put-Layer regRes "A2D-SECTION")
                  (setq regions (cons regRes regions))
                )
                (vl-catch-all-apply 'vla-Delete (list regRes))
              )
            )
          )
        )

        ;; 2. Background solid behind cut plane via ACIS vla-SliceSolid
        (cond
          ;; Entirely behind cut plane -> keep full clone
          ((or (and (= axis 'X) (<= sMax coord))
               (and (= axis 'Y) (>= sMin coord)))
            (setq bgSolids (cons (vla-Copy s) bgSolids))
          )
          ;; Straddles cut plane -> slice clone, keeping positive side (-zAx = background)
          ((and (< sMin coord) (> sMax coord))
            (setq clone (vla-Copy s))
            (if (not (vl-catch-all-error-p
                       (vl-catch-all-apply 'vla-SliceSolid (list clone pt1 pt2 pt3 :vlax-false))))
              (if (and (not (vlax-erased-p clone))
                       (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-get-Volume (list clone)))))
                (setq bgSolids (cons clone bgSolids))
                (vl-catch-all-apply 'vla-Delete (list clone))
              )
              (vl-catch-all-apply 'vla-Delete (list clone))
            )
          )
        )
      )
    )
  )

  ;; Project sliced background edges via SOLPROF
  (setq bgEnts nil)
  (if bgSolids
    (progn
      (setq bgSS (ssadd))
      (foreach s bgSolids (ssadd (vlax-vla-object->ename s) bgSS))
      (setq bgEnts (native:run-solprof doc mspace scratchLay bgSS nil origin vdir))
      (foreach s bgSolids (vl-catch-all-apply 'vla-Delete (list s)))
    )
  )

  (append bgEnts regions)
)

;; Transfer pre-built (or newly built) 1:1 section entities into Paper Space,
;; scale, place, and add crisp ANSI31 Hatching
(defun native:place-section-in-pspace (doc pspace allMS sc targetCtr / psEnts obj hObj loopArr)
  (geom:center-ms-ents allMS)
  (setq psEnts (native:place-view-in-pspace doc pspace allMS sc targetCtr))

  ;; Generate crisp ISO Paper Space ANSI31 Cross-Hatching on all cut regions
  (foreach obj psEnts
    (if (= (vla-get-ObjectName obj) "AcDbRegion")
      (vl-catch-all-apply
        (function
          (lambda ()
            (setq hObj (vla-AddHatch pspace acHatchPatternTypePreDefined
                                     (a2d:cfg 'hatch-pattern) :vlax-true))
            (setq loopArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
            (vlax-safearray-put-element loopArr 0 obj)
            (vla-AppendOuterLoop hObj loopArr)
            (vla-put-PatternScale hObj (a2d:cfg 'hatch-scale-mm))
            (vla-Evaluate hObj)
            (vla-put-Layer hObj "A2D-HATCH")
          )
        )
      )
    )
  )
  psEnts
)

;; Legacy wrapper: build section geometry and transfer directly into Paper Space
(defun native:generate-section-in-pspace (doc mspace pspace scratchLay solids secSpec
                                          origin sc targetCtr / allMS)
  (setq allMS (native:build-section-ms-geometry doc mspace scratchLay solids secSpec origin))
  (native:place-section-in-pspace doc pspace allMS sc targetCtr)
)

;; Circular 36-gon Polygonal XCLIP for magnified Detail Cutouts in Paper Space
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

;; Generate magnified circularly clipped Detail Cutout in target Paper Space layout
;; while placing the parent callout circle & label on parentPspace (Sheet 1)
(defun native:generate-detail-in-pspace (doc parentPspace targetPspace targetLayName
                                         frontPSBlks frontCtr origin sc detSpec
                                         targetCtr maxDia labelPt sheetNote /
                                         u v rad mag srcC srcRad dstRad blksToCopy copiedBlks
                                         dup ename circ callAng callPt callTxt)
  (setq u   (cdr (assoc 'u detSpec))
        v   (cdr (assoc 'v detSpec))
        rad (cdr (assoc 'radius detSpec))
        mag (cdr (assoc 'mag detSpec)))

  (setq srcC   (list (+ (car frontCtr)  (* sc (- u (car origin))))
                     (+ (cadr frontCtr) (* sc (- v (caddr origin)))))
        srcRad (max 3.5 (* sc rad))
        mag    (min 12.0 (max 1.5 (/ (* 0.5 maxDia) (max 1e-4 srcRad))))
        dstRad (* srcRad mag))

  ;; Clamp radius strictly to allocated slot & keep reported scale factor 100% truthful
  (if (> (* 2.0 dstRad) maxDia)
    (progn
      (setq dstRad (* 0.5 maxDia))
      (setq mag (/ dstRad srcRad))
    )
  )

  (setq blksToCopy
    (vl-remove-if-not
      (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
      frontPSBlks))
  (setq copiedBlks (util:copy-to-space doc targetPspace blksToCopy))

  (setvar "CTAB" targetLayName)
  (command "_.PSPACE")
  (foreach dup copiedBlks
    (vla-ScaleEntity dup (vlax-3d-point (car srcC) (cadr srcC) 0.0) mag)
    (vla-Move dup (vlax-3d-point (car srcC) (cadr srcC) 0.0)
                  (vlax-3d-point (car targetCtr) (cadr targetCtr) 0.0))
    (setq ename (vlax-vla-object->ename dup))
    (native:xclip-circle ename targetCtr dstRad (a2d:cfg 'clip-segments))
  )

  ;; Clean dashed circular boundary on magnified detail (target sheet) & parent callout (Sheet 1)
  (setq circ (vla-AddCircle targetPspace (vlax-3d-point (car targetCtr) (cadr targetCtr) 0.0) dstRad))
  (vla-put-Layer circ "A2D-DETAIL")
  (setq circ (vla-AddCircle parentPspace (vlax-3d-point (car srcC) (cadr srcC) 0.0) srcRad))
  (vla-put-Layer circ "A2D-DETAIL")

  ;; Position parent callout label radially toward view interior to avoid edge collisions
  (setq callAng (atan (- (cadr frontCtr) (cadr srcC)) (- (car frontCtr) (car srcC))))
  (setq callPt  (list (+ (car srcC)  (* (+ srcRad 2.2) (cos callAng)))
                      (+ (cadr srcC) (* (+ srcRad 2.2) (sin callAng)))))
  (setq callTxt (strcat "DET " (cdr (assoc 'label detSpec))
                        (if (and sheetNote (/= sheetNote "")) (strcat " (" sheetNote ")") "")))
  (draft:add-text parentPspace callTxt callPt 2.6 "A2D-ANNO")

  (draft:add-text targetPspace
    (strcat "DETAIL " (cdr (assoc 'label detSpec))
            "  (SCALE " (math:scale-to-str (* sc mag)) ")")
    (if labelPt labelPt (list (- (car targetCtr) dstRad) (- (cadr targetCtr) dstRad 6.5)))
    2.9 "A2D-ANNO")
)

;;; ----------------------------------------------------------------------------
;;; SECTION 7: SCIENTIFIC SHEET-FILL OPTIMIZER (L-SHAPED MAXRECTS + METROPOLIS
;;;            SIMULATED ANNEALING + ELASTIC SCALING + WHITESPACE RELAXATION)
;;; ----------------------------------------------------------------------------

;; Check whether rectangle a=(x y w h) is contained inside b=(x y w h)
(defun layout:rect-contained-p (a b)
  (and (>= (car a) (- (car b) 1e-5))
       (>= (cadr a) (- (cadr b) 1e-5))
       (<= (+ (car a) (caddr a)) (+ (car b) (caddr b) 1e-5))
       (<= (+ (cadr a) (cadddr a)) (+ (cadr b) (cadddr b) 1e-5)))
)

;; Subtract rectangular obstacle obs=(ox oy ow oh) from maximal free-rect list
;; and prune dominated sub-rectangles. Exact rectilinear obstacle decomposition.
(defun layout:subtract-obstacle (freeRects obs / ox oy ow oh ox2 oy2 nextFree r rx ry rw rh
                                 rx2 ry2 pruned a b isSub)
  (setq ox  (car obs)  oy  (cadr obs)
        ow  (caddr obs) oh (cadddr obs)
        ox2 (+ ox ow)  oy2 (+ oy oh)
        nextFree nil)
  (foreach r freeRects
    (setq rx (car r) ry (cadr r) rw (caddr r) rh (cadddr r)
          rx2 (+ rx rw) ry2 (+ ry rh))
    (if (or (>= ox rx2) (<= ox2 rx) (>= oy ry2) (<= oy2 ry))
      (setq nextFree (cons r nextFree))
      (progn
        (if (> ox rx)   (setq nextFree (cons (list rx ry (- ox rx) rh) nextFree)))
        (if (< ox2 rx2) (setq nextFree (cons (list ox2 ry (- rx2 ox2) rh) nextFree)))
        (if (> oy ry)   (setq nextFree (cons (list rx ry rw (- oy ry)) nextFree)))
        (if (< oy2 ry2) (setq nextFree (cons (list rx oy2 rw (- ry2 oy2)) nextFree)))
      )
    )
  )
  ;; Remove degenerate slivers (< 4mm) and dominated sub-rectangles
  (setq pruned nil)
  (foreach a nextFree
    (if (and (> (caddr a) 4.0) (> (cadddr a) 4.0))
      (progn
        (setq isSub nil)
        (foreach b nextFree
          (if (and (not (equal a b)) (layout:rect-contained-p a b)) (setq isSub T))
        )
        (if (not isSub) (setq pruned (cons a pruned)))
      )
    )
  )
  pruned
)

;; Build maximal free-rectangle decomposition of sheet bounds=(bx1 by1 bx2 by2)
;; minus a list of fixed obstacle rectangles (Title Block, Primary Views, etc.)
(defun layout:sheet-free-rects (bounds fixedObs / fr obs)
  (setq fr (list (list (nth 0 bounds)
                       (nth 1 bounds)
                       (- (nth 2 bounds) (nth 0 bounds))
                       (- (nth 3 bounds) (nth 1 bounds)))))
  (foreach obs fixedObs
    (setq fr (layout:subtract-obstacle fr obs))
  )
  fr
)

;; Multi-Heuristic Obstacle-Aware MaxRects Decoder (never overlaps; exact inter-box 'gap')
;; heuristics: 0=BSSF, 1=BLSF, 2=BAF, 3=BottomLeft, 4=TopRight-BSSF
;; Returns: (list placedList unplacedList)
(defun layout:maxrects-pack-rects (boxes initFreeRects gap heuristic /
                                   freeRects placed unplaced box id w h
                                   bestS1 bestS2 bestPos fr fx fy fw fh
                                   s1 s2 candX candY px py excl)
  (setq freeRects initFreeRects
        placed    nil
        unplaced  nil)

  (foreach box boxes
    (setq id (car box) w (cadr box) h (caddr box))
    (setq bestS1 nil bestS2 nil bestPos nil)
    (foreach fr freeRects
      (setq fx (car fr) fy (cadr fr) fw (caddr fr) fh (cadddr fr))
      (if (and (>= fw (- w 1e-4)) (>= fh (- h 1e-4)))
        (progn
          (cond
            ((= heuristic 0) ;; BSSF (Best Short Side Fit)
              (setq s1 (min (- fw w) (- fh h))
                    s2 (max (- fw w) (- fh h))
                    candX fx candY fy))
            ((= heuristic 1) ;; BLSF (Best Long Side Fit)
              (setq s1 (max (- fw w) (- fh h))
                    s2 (min (- fw w) (- fh h))
                    candX fx candY fy))
            ((= heuristic 2) ;; BAF (Best Area Fit)
              (setq s1 (- (* fw fh) (* w h))
                    s2 (min (- fw w) (- fh h))
                    candX fx candY fy))
            ((= heuristic 3) ;; Bottom-Left
              (setq s1 fy s2 fx
                    candX fx candY fy))
            (T               ;; Top-Right / Upper-Pocket BSSF
              (setq s1 (min (- fw w) (- fh h))
                    s2 (- 10000.0 (+ fy fh))
                    candX (+ fx (- fw w))
                    candY (+ fy (- fh h))))
          )
          (if (or (null bestS1) (< s1 bestS1)
                  (and (= s1 bestS1) (< s2 bestS2)))
            (setq bestS1 s1 bestS2 s2 bestPos (list candX candY))
          )
        )
      )
    )
    (if (null bestPos)
      (setq unplaced (cons box unplaced))
      (progn
        (setq px (car bestPos) py (cadr bestPos))
        (setq placed (cons (list id px py w h (cadddr box)) placed))
        ;; Subtract box expanded by 'gap' on all 4 sides -> exact >= gap between any two boxes
        (setq excl (list (- px gap) (- py gap) (+ w (* 2.0 gap)) (+ h (* 2.0 gap))))
        (setq freeRects (layout:subtract-obstacle freeRects excl))
      )
    )
  )
  (list (reverse placed) (reverse unplaced))
)

;; Multi-objective packing energy for Simulated Annealing:
;; Minimizes unplaced count, wasted whitespace, fragmented dead gaps, and centroid imbalance.
(defun layout:eval-pack-energy (placed unplaced availArea bounds /
                                placedArea minX minY maxX maxY sumMx sumMy
                                item x1 y1 x2 y2 a cx cy bboxArea
                                scx scy sdiag balErr wasteRatio fragRatio)
  (setq placedArea 0.0 sumMx 0.0 sumMy 0.0 minX nil)
  (foreach item placed
    (setq x1 (nth 1 item) y1 (nth 2 item)
          x2 (+ x1 (nth 3 item)) y2 (+ y1 (nth 4 item))
          a  (* (nth 3 item) (nth 4 item))
          cx (* 0.5 (+ x1 x2)) cy (* 0.5 (+ y1 y2)))
    (setq placedArea (+ placedArea a)
          sumMx (+ sumMx (* a cx))
          sumMy (+ sumMy (* a cy)))
    (if (null minX)
      (setq minX x1 minY y1 maxX x2 maxY y2)
      (setq minX (min minX x1) minY (min minY y1)
            maxX (max maxX x2) maxY (max maxY y2))
    )
  )
  (setq wasteRatio (max 0.0 (- 1.0 (/ placedArea (max 1.0 availArea)))))
  (if (and minX (> placedArea 1.0))
    (progn
      (setq bboxArea (max placedArea (* (- maxX minX) (- maxY minY)))
            fragRatio (/ (- bboxArea placedArea) (max 1.0 availArea))
            scx (* 0.5 (+ (nth 0 bounds) (nth 2 bounds)))
            scy (* 0.5 (+ (nth 1 bounds) (nth 3 bounds)))
            sdiag (max 1.0 (vdist2d (list (nth 0 bounds) (nth 1 bounds))
                                    (list (nth 2 bounds) (nth 3 bounds))))
            balErr (/ (vdist2d (list (/ sumMx placedArea) (/ sumMy placedArea))
                               (list scx scy))
                      sdiag))
    )
    (setq fragRatio 1.0 balErr 1.0)
  )
  (+ (* 100.0 (float (length unplaced)))
     (* 3.2 wasteRatio)
     (* 1.1 fragRatio)
     (* 0.65 balErr))
)

;; Metropolis-Hastings Simulated Annealing (Stochastic Noise) Packing Optimizer
;; Explores permutations + 5 MaxRects heuristics with Boltzmann uphill acceptance
;; to escape greedy whitespace traps. Returns: (list bestPlaced bestUnplaced bestEnergy)
(defun layout:sa-pack-sheet (boxes initFreeRects gap availArea bounds /
                             n orders ord h res e bestPlaced bestUnplaced bestE
                             curOrder curH curE temp coolRate iter maxIter
                             candOrder candH idx1 idx2 delta)
  (if (or (null boxes) (null initFreeRects))
    (list nil boxes (* 100.0 (float (length boxes))))
    (progn
      (setq n (length boxes)
            bestPlaced nil bestUnplaced boxes bestE 1e9
            curOrder boxes curH 0 curE 1e9)

      ;; 1. Deterministic multi-order multi-heuristic warm start
      (setq orders
        (list
          (util:sort-by boxes (function (lambda (b) (* (cadr b) (caddr b)))) T)
          (util:sort-by boxes (function (lambda (b) (max (cadr b) (caddr b)))) T)
          (util:sort-by boxes (function (lambda (b) (cadr b))) T)
          (util:sort-by boxes (function (lambda (b) (caddr b))) T)
        )
      )
      (foreach ord orders
        (foreach h '(0 1 2 3 4)
          (setq res (layout:maxrects-pack-rects ord initFreeRects gap h)
                e   (layout:eval-pack-energy (car res) (cadr res) availArea bounds))
          (if (< e bestE)
            (setq bestE e bestPlaced (car res) bestUnplaced (cadr res)
                  curOrder ord curH h curE e)
          )
        )
      )

      ;; 2. Stochastic Simulated Annealing perturbation loop (Metropolis-Hastings noise)
      (if (> n 1)
        (progn
          (setq temp 1.8 coolRate 0.91 iter 0 maxIter (a2d:cfg 'sa-iterations))
          (while (< iter maxIter)
            (setq candOrder curOrder candH curH)
            (if (< (math:rng-01) 0.72)
              (progn
                (setq idx1 (math:rng-int n) idx2 (math:rng-int n))
                (if (= idx1 idx2) (setq idx2 (rem (1+ idx1) n)))
                (setq candOrder (util:swap-nth curOrder idx1 idx2))
              )
              (setq candH (math:rng-int 5))
            )
            (setq res   (layout:maxrects-pack-rects candOrder initFreeRects gap candH)
                  e     (layout:eval-pack-energy (car res) (cadr res) availArea bounds)
                  delta (- e curE))
            (if (or (< delta 0.0)
                    (< (math:rng-01) (exp (/ (- delta) (max 1e-4 temp)))))
              (setq curOrder candOrder curH candH curE e)
            )
            (if (< e bestE)
              (setq bestE e bestPlaced (car res) bestUnplaced (cadr res))
            )
            (setq temp (* temp coolRate) iter (1+ iter))
          )
        )
      )
      (list bestPlaced bestUnplaced bestE)
    )
  )
)

;; Axis-Alternating Gauss-Seidel Potential-Field / Centroidal Whitespace Relaxation
;; Smoothly equalizes margins and inter-view gaps across the entire sheet while
;; MATHEMATICALLY GUARANTEEING zero overlap with neighbors, obstacles, or borders.
(defun layout:relax-whitespace (placed fixedObs bounds minGap nIters /
                                cur bx1 by1 bx2 by2 iter n i item x1 y1 w h x2 y2
                                dLeft dRight dDown dUp j other jx1 jy1 jx2 jy2
                                obs ox1 oy1 ox2 oy2 dx dy newItem)
  (if (null placed)
    nil
    (progn
      (setq cur placed
            bx1 (nth 0 bounds) by1 (nth 1 bounds)
            bx2 (nth 2 bounds) by2 (nth 3 bounds)
            n   (length cur)
            iter 0)
      (while (< iter nIters)
        (setq i 0)
        (while (< i n)
          (setq item (nth i cur)
                x1   (nth 1 item) y1 (nth 2 item)
                w    (nth 3 item) h  (nth 4 item)
                x2   (+ x1 w)     y2 (+ y1 h))

          ;; Pass 1: Pure Horizontal (X) corridor equilibrium
          (setq dLeft (- x1 bx1) dRight (- bx2 x2) j 0)
          (while (< j n)
            (if (/= j i)
              (progn
                (setq other (nth j cur)
                      jx1 (nth 1 other) jy1 (nth 2 other)
                      jx2 (+ jx1 (nth 3 other)) jy2 (+ jy1 (nth 4 other)))
                (if (and (< y1 (+ jy2 minGap -1e-4)) (> y2 (- jy1 minGap -1e-4)))
                  (progn
                    (if (<= jx2 (+ x1 1e-3)) (setq dLeft  (min dLeft  (- x1 (+ jx2 minGap)))))
                    (if (>= jx1 (- x2 1e-3)) (setq dRight (min dRight (- (- jx1 minGap) x2))))
                  )
                )
              )
            )
            (setq j (1+ j))
          )
          (foreach obs fixedObs
            (setq ox1 (nth 0 obs) oy1 (nth 1 obs)
                  ox2 (+ ox1 (nth 2 obs)) oy2 (+ oy1 (nth 3 obs)))
            (if (and (< y1 (- oy2 1e-4)) (> y2 (+ oy1 1e-4)))
              (progn
                (if (<= ox2 (+ x1 1e-3)) (setq dLeft  (min dLeft  (- x1 ox2))))
                (if (>= ox1 (- x2 1e-3)) (setq dRight (min dRight (- ox1 x2))))
              )
            )
          )
          (setq dLeft  (max 0.0 dLeft)
                dRight (max 0.0 dRight)
                dx     (* 0.45 0.5 (- dRight dLeft)))
          (if (< dx (- dLeft)) (setq dx (- dLeft)))
          (if (> dx dRight)    (setq dx dRight))
          (setq x1 (+ x1 dx) x2 (+ x1 w))

          ;; Pass 2: Pure Vertical (Y) corridor equilibrium at updated X
          (setq dDown (- y1 by1) dUp (- by2 y2) j 0)
          (while (< j n)
            (if (/= j i)
              (progn
                (setq other (nth j cur)
                      jx1 (nth 1 other) jy1 (nth 2 other)
                      jx2 (+ jx1 (nth 3 other)) jy2 (+ jy1 (nth 4 other)))
                (if (and (< x1 (+ jx2 minGap -1e-4)) (> x2 (- jx1 minGap -1e-4)))
                  (progn
                    (if (<= jy2 (+ y1 1e-3)) (setq dDown (min dDown (- y1 (+ jy2 minGap)))))
                    (if (>= jy1 (- y2 1e-3)) (setq dUp   (min dUp   (- (- jy1 minGap) y2))))
                  )
                )
              )
            )
            (setq j (1+ j))
          )
          (foreach obs fixedObs
            (setq ox1 (nth 0 obs) oy1 (nth 1 obs)
                  ox2 (+ ox1 (nth 2 obs)) oy2 (+ oy1 (nth 3 obs)))
            (if (and (< x1 (- ox2 1e-4)) (> x2 (+ ox1 1e-4)))
              (progn
                (if (<= oy2 (+ y1 1e-3)) (setq dDown (min dDown (- y1 oy2))))
                (if (>= oy1 (- y2 1e-3)) (setq dUp   (min dUp   (- oy1 y2))))
              )
            )
          )
          (setq dDown (max 0.0 dDown)
                dUp   (max 0.0 dUp)
                dy    (* 0.45 0.5 (- dUp dDown)))
          (if (< dy (- dDown)) (setq dy (- dDown)))
          (if (> dy dUp)       (setq dy dUp))
          (setq y1 (+ y1 dy))

          (setq newItem (list (nth 0 item) x1 y1 w h (nth 5 item)))
          (setq cur (util:replace-nth i newItem cur))
          (setq i (1+ i))
        )
        (setq iter (1+ iter))
      )
      cur
    )
  )
)

;; Snap a continuous scale factor to the nearest valid scale in (math:eng-scales) <= targetSc
(defun layout:snap-eng-scale (targetSc / best sc)
  (setq best 0.001)
  (foreach sc (math:eng-scales)
    (if (and (<= sc (* targetSc 1.001)) (> sc best))
      (setq best sc)
    )
  )
  best
)

;; Build box descriptors (id boxW boxH payload) for Sections & Details at a given scale multiplier
;; Payload stores:
;;   SECTION -> (list 'SECTION secSpec viewScale)
;;   DETAIL  -> (list 'DETAIL  detSpec baseScale)
(defun layout:make-aux-boxes (auxSpecs spanX spanY spanZ baseScale secScaleMul detScaleMul
                              labelH maxDetDia / res item id kind spec secSc rawW rawH
                              detRadMM detDia bw bh)
  (setq res nil)
  (foreach item auxSpecs
    (setq id (car item) kind (cadr item) spec (caddr item))
    (if (= kind 'SECTION)
      (progn
        (setq secSc (layout:snap-eng-scale (* baseScale secScaleMul)))
        (if (= (cdr (assoc 'axis spec)) 'X)
          (setq rawW (* secSc spanY) rawH (* secSc spanZ))
          (setq rawW (* secSc spanX) rawH (* secSc spanZ))
        )
        (setq bw (max 74.0 (+ (max 45.0 rawW) 10.0))
              bh (+ (max 45.0 rawH) labelH 6.0))
        (setq res (cons (list id bw bh (list 'SECTION spec secSc)) res))
      )
      (progn
        (setq detRadMM (* baseScale (cdr (assoc 'radius spec)) (cdr (assoc 'mag spec)) detScaleMul))
        (setq detDia   (max 52.0 (min maxDetDia (* 2.0 detRadMM))))
        (setq bw (max 74.0 (+ detDia 10.0))
              bh (+ detDia labelH 6.0))
        (setq res (cons (list id bw bh (list 'DETAIL spec baseScale)) res))
      )
    )
  )
  (reverse res)
)

;; Elastic Per-Sheet Continuation Packer:
;;   1. Packs maximum subset of remaining specs onto one L-shaped sheet at 1.0x.
;;   2. Ascends scale multiplier along standard engineering scales so the sheet reaches
;;      high fill density (~65%-82%) without leaving sparse whitespace.
;;   3. Relaxes placed boxes via Axis-Alternating Whitespace Relaxation.
;; Returns: (list relaxedPlaced remainingRawSpecs sheetFillRatio)
(defun layout:elastic-pack-continuation (rawSpecs spanX spanY spanZ baseScale
                                         initFreeRects fixedObs bounds gap availArea labelH /
                                         baseBoxes saRes placedIds sheetSpecs remSpecs
                                         bestPlaced bestArea item mults m testBoxes
                                         testRes testArea testFill relaxed fitScale b0 bw0 bh0)
  (setq baseBoxes (layout:make-aux-boxes rawSpecs spanX spanY spanZ baseScale 1.0 1.0 labelH 165.0))
  (setq saRes (layout:sa-pack-sheet baseBoxes initFreeRects gap availArea bounds))

  ;; Safety guard if single item exceeded sheet at 1.0x -> shrink down to fit
  (if (null (car saRes))
    (progn
      (setq b0 (car baseBoxes) bw0 (cadr b0) bh0 (caddr b0))
      (setq fitScale (* 0.88 (min (/ (- (nth 2 bounds) (nth 0 bounds) 20.0) (max 1.0 bw0))
                                  (/ (- (nth 3 bounds) (nth 1 bounds) 80.0) (max 1.0 bh0)))))
      (setq baseBoxes (layout:make-aux-boxes rawSpecs spanX spanY spanZ baseScale fitScale fitScale labelH 165.0))
      (setq saRes (layout:sa-pack-sheet baseBoxes initFreeRects gap availArea bounds))
    )
  )

  (if (null (car saRes))
    ;; Ultimate fallback: place first box safely inside top-left of free rect
    (progn
      (setq b0 (car baseBoxes))
      (list
        (list (list (car b0) (nth 0 bounds) (+ (nth 1 bounds) 75.0)
                    (min 500.0 (cadr b0)) (min 400.0 (caddr b0)) (cadddr b0)))
        (cdr rawSpecs)
        0.40)
    )
    (progn
      (setq placedIds (mapcar 'car (car saRes))
            sheetSpecs nil remSpecs nil)
      (foreach item rawSpecs
        (if (member (car item) placedIds)
          (setq sheetSpecs (cons item sheetSpecs))
          (setq remSpecs   (cons item remSpecs))
        )
      )
      (setq sheetSpecs (reverse sheetSpecs)
            remSpecs   (reverse remSpecs)
            bestPlaced (car saRes))

      ;; Elastic Scale Ascent: smoothly scale UP sheetSpecs to fill sparse continuation sheets!
      (setq mults '(1.15 1.25 1.4 1.6 1.8 2.0 2.25 2.5 3.0 3.5 4.0))
      (foreach m mults
        (setq testBoxes (layout:make-aux-boxes sheetSpecs spanX spanY spanZ baseScale m m labelH 280.0))
        (setq testArea 0.0)
        (foreach item testBoxes (setq testArea (+ testArea (* (cadr item) (caddr item)))))
        (if (<= (/ testArea (max 1.0 availArea)) 0.84)
          (progn
            (setq testRes (layout:sa-pack-sheet testBoxes initFreeRects gap availArea bounds))
            (if (null (cadr testRes))
              (setq bestPlaced (car testRes))
            )
          )
        )
      )

      ;; Stage 4: Centroidal Whitespace Relaxation across full L-shaped sheet
      (setq relaxed (layout:relax-whitespace bestPlaced fixedObs bounds gap (a2d:cfg 'relax-iterations)))
      (setq bestArea 0.0)
      (foreach item relaxed (setq bestArea (+ bestArea (* (nth 3 item) (nth 4 item)))))
      (setq testFill (min 1.0 (/ bestArea (max 1.0 availArea))))
      (list relaxed remSpecs testFill)
    )
  )
)

;; Compute exact Primary 2x2 Orthographic + Isometric Macro-Block geometry at scale 'sc'
(defun layout:compute-primary-block (sc spanX spanY spanZ projAngle /
                                     estIsoW estIsoH fW fH tW tH rW rH
                                     col1W col2W row1H row2H
                                     padL padR padB padT gapX gapY totalW totalH)
  (setq estIsoW (* 0.72 (+ spanX spanY))
        estIsoH (+ (* 0.42 (+ spanX spanY)) (* 0.82 spanZ))
        fW (* sc spanX) fH (* sc spanZ)
        tW (* sc spanX) tH (* sc spanY)
        rW (* sc spanY) rH (* sc spanZ))
  (setq col1W (max fW 58.0)
        col2W (max rW (min (* sc estIsoW) (* 0.90 (max fW rW))) 64.0)
        row1H (max fH 42.0)
        row2H (max tH (min (* sc estIsoH) (* 0.90 (max fH tH))) 50.0))
  (setq padL 38.0
        padR (if (= projAngle 3) 14.0 38.0)
        padB 40.0
        padT (if (= projAngle 3) 18.0 38.0)
        gapX 46.0
        gapY 50.0)
  (setq totalW (+ padL col1W gapX col2W padR)
        totalH (+ padB row1H gapY row2H padT))
  (list
    (cons 'scale sc)
    (cons 'fW fW) (cons 'fH fH)
    (cons 'tW tW) (cons 'tH tH)
    (cons 'rW rW) (cons 'rH rH)
    (cons 'col1W col1W) (cons 'col2W col2W)
    (cons 'row1H row1H) (cons 'row2H row2H)
    (cons 'padL padL) (cons 'padR padR)
    (cons 'padB padB) (cons 'padT padT)
    (cons 'gapX gapX) (cons 'gapY gapY)
    (cons 'totalW totalW) (cons 'totalH totalH)
  )
)

;; Master Joint Multi-Sheet Scientific Layout Optimizer:
;; Evaluates candidate dense ISO scales using:
;;   - Full L-shaped free-space obstacle subtraction (Title Block + Primary Macro-Block)
;;   - Metropolis-Hastings Simulated Annealing (LCG noise + 5 MaxRects heuristics)
;;   - Per-sheet Elastic Scale Ascent on continuation sheets
;;   - Axis-Alternating Gauss-Seidel Centroidal Whitespace Relaxation
;; Minimizes Global Energy E = sheetCount + wastedWhitespace + tinyPrimaryPenalty.
(defun layout:optimize-all-sheets (spanX spanY spanZ sections details sw sh ml mo tbw tbh projAngle /
                                   ix1 iy1 ix2 iy2 tbx1 tby2 bounds usableW usableH usableArea
                                   tbObs baseFreeRects gap labelH rawSpecs id s d cand item
                                   feasibleScales sc pBlk tw th maxWFull maxHFull maxHAboveTB
                                   fitsFull fitsAboveTB bestPlan bestEnergy centerAboveTB
                                   px0 py0 primObs s1FixedObs s1FreeRects s1AvailArea
                                   auxBoxes s1Res s1Placed s1PlacedIds s1RemSpecs
                                   extraPages extraFills remOverflow contRes s1AuxArea primArea
                                   s1Fill totalSheets sumFill avgFill primFrac energy
                                   bestPBlk bestS1Placed bestExtraPages bestFills
                                   bestS1FixedObs slackX slackY newPx0 newPy0 newGapX newGapY
                                   detMult testS1Boxes testS1Res testS1Area s1OnlySpecs)
  (math:rng-seed (+ (fix (* 100.0 spanX)) (* 7 (fix (* 100.0 spanY))) (* 13 (length sections))))

  (setq ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo)
        tbx1 (- ix2 tbw) tby2 (+ iy1 tbh)
        bounds     (list (+ ix1 8.0) (+ iy1 8.0) (- ix2 8.0) (- iy2 8.0))
        usableW    (- (nth 2 bounds) (nth 0 bounds))
        usableH    (- (nth 3 bounds) (nth 1 bounds))
        tbObs      (list (- tbx1 8.0) iy1 (+ tbw 18.0) (+ tbh 16.0))
        usableArea (- (* usableW usableH) (* (+ tbw 8.0) (+ tbh 8.0)))
        gap        (a2d:cfg 'pack-gap-mm)
        labelH     14.0
        baseFreeRects (layout:sheet-free-rects bounds (list tbObs)))

  ;; Build unified raw auxiliary specification list
  (setq rawSpecs nil id 0)
  (foreach s sections
    (setq id (1+ id))
    (setq rawSpecs (cons (list id 'SECTION s) rawSpecs))
  )
  (foreach d details
    (setq id (1+ id))
    (setq rawSpecs (cons (list id 'DETAIL d) rawSpecs))
  )
  (setq rawSpecs (reverse rawSpecs))

  ;; Gather up to 7 largest feasible standard scales from dense ladder
  (setq maxWFull    usableW
        maxHFull    usableH
        maxHAboveTB (- (nth 3 bounds) (+ tby2 10.0))
        feasibleScales nil)
  (foreach sc (math:eng-scales)
    (if (< (length feasibleScales) 7)
      (progn
        (setq pBlk (layout:compute-primary-block sc spanX spanY spanZ projAngle)
              tw   (cdr (assoc 'totalW pBlk))
              th   (cdr (assoc 'totalH pBlk))
              fitsFull    (and (<= tw (- (- tbx1 10.0) (nth 0 bounds))) (<= th maxHFull))
              fitsAboveTB (and (<= tw maxWFull) (<= th maxHAboveTB)))
        (if (or fitsFull fitsAboveTB)
          (setq feasibleScales (cons (list sc pBlk fitsFull) feasibleScales))
        )
      )
    )
  )
  (if (null feasibleScales)
    (setq feasibleScales
      (list (list 0.001 (layout:compute-primary-block 0.001 spanX spanY spanZ projAngle) T)))
  )
  (setq feasibleScales (reverse feasibleScales))

  ;; Evaluate Global Multi-Objective Energy across candidate scales
  (setq bestPlan nil bestEnergy 1e9)
  (foreach cand feasibleScales
    (setq sc       (car cand)
          pBlk     (cadr cand)
          fitsFull (caddr cand)
          tw       (cdr (assoc 'totalW pBlk))
          th       (cdr (assoc 'totalH pBlk)))

    ;; Anchor Primary Macro-Block inside L-shaped Sheet 1 (avoiding Title Block)
    (setq px0 (nth 0 bounds)
          py0 (if fitsFull (nth 1 bounds) (+ tby2 10.0)))
    ;; Primary obstacle rectangle (expanded by 12mm clearance on free sides)
    (setq primObs    (list (- px0 4.0) (- py0 4.0) (+ tw 12.0) (+ th 12.0))
          s1FixedObs (list tbObs primObs)
          s1FreeRects (layout:sheet-free-rects bounds s1FixedObs)
          primArea   (* tw th)
          s1AvailArea (max 1.0 (- usableArea primArea)))

    ;; Pack auxiliary views into ALL remaining pockets on Sheet 1 (Right + Top + Bottom-Left!)
    (if rawSpecs
      (progn
        (setq auxBoxes (layout:make-aux-boxes rawSpecs spanX spanY spanZ sc 1.0 1.0 labelH 150.0))
        (setq s1Res    (layout:sa-pack-sheet auxBoxes s1FreeRects gap s1AvailArea bounds)
              s1Placed (car s1Res)
              s1PlacedIds (mapcar 'car s1Placed)
              s1RemSpecs nil)
        (foreach item rawSpecs
          (if (not (member (car item) s1PlacedIds))
            (setq s1RemSpecs (cons item s1RemSpecs))
          )
        )
        (setq s1RemSpecs (reverse s1RemSpecs))
      )
      (setq s1Placed nil s1RemSpecs nil)
    )

    ;; Paginate any overflow auxiliary views onto elastically-scaled Continuation Sheets
    (setq extraPages nil extraFills nil remOverflow s1RemSpecs)
    (while remOverflow
      (setq contRes     (layout:elastic-pack-continuation
                          remOverflow spanX spanY spanZ sc baseFreeRects (list tbObs) bounds gap usableArea labelH)
            extraPages  (cons (nth 0 contRes) extraPages)
            remOverflow (nth 1 contRes)
            extraFills  (cons (nth 2 contRes) extraFills))
    )
    (setq extraPages (reverse extraPages)
          extraFills (reverse extraFills))

    ;; Compute Sheet 1 fill & Global Multi-Objective Energy E(sc)
    (setq s1AuxArea 0.0)
    (foreach item s1Placed (setq s1AuxArea (+ s1AuxArea (* (nth 3 item) (nth 4 item)))))
    (setq s1Fill      (min 1.0 (/ (+ primArea s1AuxArea) (max 1.0 usableArea)))
          totalSheets (1+ (length extraPages))
          sumFill     (+ s1Fill (apply '+ (if extraFills extraFills '(0.0))))
          avgFill     (/ sumFill (float totalSheets))
          primFrac    (/ primArea (max 1.0 usableArea)))

    ;; Energy balances: minimal wasted whitespace across ALL sheets + strong primary size + sheet economy
    (setq energy
      (+ (* 3.8 (- 1.0 avgFill))
         (* 1.6 (max 0.0 (- 0.68 s1Fill)))
         (* 0.55 (float (1- totalSheets)))
         (* 1.15 (max 0.0 (- 0.34 primFrac)))))

    (if (< energy bestEnergy)
      (setq bestEnergy     energy
            bestPBlk       pBlk
            bestS1Placed   s1Placed
            bestExtraPages extraPages
            bestFills      (cons s1Fill extraFills)
            bestS1FixedObs s1FixedObs
            bestPlan       (list sc px0 py0 fitsFull))
    )
  )

  ;; Post-Optimization Polish on Sheet 1:
  (setq sc       (nth 0 bestPlan)
        px0      (nth 1 bestPlan)
        py0      (nth 2 bestPlan)
        fitsFull (nth 3 bestPlan)
        tw       (cdr (assoc 'totalW bestPBlk))
        th       (cdr (assoc 'totalH bestPBlk)))

  (if (null bestS1Placed)
    ;; Case A: Sheet 1 holds ONLY the 4 Primary Views -> optically center across full sheet & expand gaps!
    (progn
      (setq centerAboveTB (<= th maxHAboveTB))
      (setq slackX (- (if centerAboveTB usableW (- (- tbx1 10.0) (nth 0 bounds))) tw)
            slackY (- (if centerAboveTB maxHAboveTB usableH) th))
      (setq newGapX (+ (cdr (assoc 'gapX bestPBlk)) (min 28.0 (* 0.30 (max 0.0 slackX))))
            newGapY (+ (cdr (assoc 'gapY bestPBlk)) (min 28.0 (* 0.30 (max 0.0 slackY)))))
      (setq tw (+ tw (- newGapX (cdr (assoc 'gapX bestPBlk))))
            th (+ th (- newGapY (cdr (assoc 'gapY bestPBlk)))))
      (setq bestPBlk (subst (cons 'gapX newGapX) (assoc 'gapX bestPBlk) bestPBlk)
            bestPBlk (subst (cons 'gapY newGapY) (assoc 'gapY bestPBlk) bestPBlk)
            bestPBlk (subst (cons 'totalW tw)    (assoc 'totalW bestPBlk) bestPBlk)
            bestPBlk (subst (cons 'totalH th)    (assoc 'totalH bestPBlk) bestPBlk))
      (setq newPx0 (+ (nth 0 bounds)
                      (* 0.5 (max 0.0 (- (if centerAboveTB usableW (- (- tbx1 10.0) (nth 0 bounds))) tw))))
            newPy0 (+ (if centerAboveTB (+ tby2 10.0) (nth 1 bounds))
                      (* 0.5 (max 0.0 (- (if centerAboveTB maxHAboveTB usableH) th)))))
      (setq px0 newPx0 py0 newPy0)
      (setq bestFills (cons (min 1.0 (/ (* tw th) (max 1.0 usableArea))) (cdr bestFills)))
    )
    ;; Case B: Sheet 1 holds Primary Views + Auxiliary Views -> Elastic Pocket Boost + Whitespace Relaxation!
    (progn
      (setq s1PlacedIds (mapcar 'car bestS1Placed)
            s1OnlySpecs nil)
      (foreach item rawSpecs
        (if (member (car item) s1PlacedIds)
          (setq s1OnlySpecs (cons item s1OnlySpecs))
        )
      )
      (setq s1OnlySpecs (reverse s1OnlySpecs)
            s1FreeRects (layout:sheet-free-rects bounds bestS1FixedObs)
            s1AvailArea (max 1.0 (- usableArea (* tw th))))
      ;; Elastic Pocket Expansion on Sheet 1:
      ;; First boost Detail magnifications inside Sheet 1 pockets (keeping Section scales synced).
      ;; If Sheet 1 still has large whitespace (e.g., tall/skinny part with wide right pocket, fill < 0.68),
      ;; elastically step up BOTH Section & Detail scales inside Sheet 1 pockets (explicitly labeled on each view).
      (setq s1AuxArea 0.0)
      (foreach item bestS1Placed (setq s1AuxArea (+ s1AuxArea (* (nth 3 item) (nth 4 item)))))
      (foreach detMult '(1.15 1.30 1.50 1.75 2.00)
        (setq testS1Boxes (layout:make-aux-boxes s1OnlySpecs spanX spanY spanZ sc 1.0 detMult labelH 210.0))
        (setq testS1Area (* tw th))
        (foreach item testS1Boxes (setq testS1Area (+ testS1Area (* (cadr item) (caddr item)))))
        (if (<= (/ testS1Area (max 1.0 usableArea)) 0.82)
          (progn
            (setq testS1Res (layout:sa-pack-sheet testS1Boxes s1FreeRects gap s1AvailArea bounds))
            (if (null (cadr testS1Res))
              (setq bestS1Placed (car testS1Res))
            )
          )
        )
      )
      (setq s1AuxArea 0.0)
      (foreach item bestS1Placed (setq s1AuxArea (+ s1AuxArea (* (nth 3 item) (nth 4 item)))))
      (if (< (/ (+ (* tw th) s1AuxArea) (max 1.0 usableArea)) 0.68)
        (foreach detMult '(1.25 1.50 1.75 2.00 2.50)
          (setq testS1Boxes (layout:make-aux-boxes s1OnlySpecs spanX spanY spanZ sc detMult detMult labelH 240.0))
          (setq testS1Area (* tw th))
          (foreach item testS1Boxes (setq testS1Area (+ testS1Area (* (cadr item) (caddr item)))))
          (if (<= (/ testS1Area (max 1.0 usableArea)) 0.82)
            (progn
              (setq testS1Res (layout:sa-pack-sheet testS1Boxes s1FreeRects gap s1AvailArea bounds))
              (if (null (cadr testS1Res))
                (setq bestS1Placed (car testS1Res))
              )
            )
          )
        )
      )
      ;; Relax Sheet 1 auxiliary views evenly inside their pockets around Primary Block + Title Block
      (setq bestS1Placed
        (layout:relax-whitespace bestS1Placed bestS1FixedObs bounds gap (a2d:cfg 'relax-iterations)))
      (setq s1AuxArea 0.0)
      (foreach item bestS1Placed (setq s1AuxArea (+ s1AuxArea (* (nth 3 item) (nth 4 item)))))
      (setq bestFills (cons (min 1.0 (/ (+ (* tw th) s1AuxArea) (max 1.0 usableArea))) (cdr bestFills)))
    )
  )

  (list
    (cons 'scale        sc)
    (cons 'primary      bestPBlk)
    (cons 'prim-x0      px0)
    (cons 'prim-y0      py0)
    (cons 'page1-items  bestS1Placed)
    (cons 'extra-pages  bestExtraPages)
    (cons 'sheet-fills  bestFills)
    (cons 'label-h      labelH)
  )
)

(defun draft:add-rect (space x1 y1 x2 y2 layer / sa pl)
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa (list (float x1) (float y1) (float x2) (float y1)
                                (float x2) (float y2) (float x1) (float y2)))
  (setq pl (vla-AddLightweightPolyline space sa))
  (vla-put-Closed pl :vlax-true)
  (vla-put-Layer pl layer)
  pl
)

(defun draft:add-line (space p1 p2 layer / ln)
  (setq ln (vla-AddLine space (vlax-3d-point (car p1) (cadr p1) 0.0)
                              (vlax-3d-point (car p2) (cadr p2) 0.0)))
  (vla-put-Layer ln layer)
  ln
)

(defun draft:add-text (space txt pt height layer / tObj)
  (setq tObj (vla-AddText space txt (vlax-3d-point (car pt) (cadr pt) 0.0) height))
  (vla-put-Layer tObj layer)
  tObj
)

;; Draw ISO Cutting Plane Line with Directional Viewing Arrows on Parent View
;; Uses dedicated compact bands (5.5mm bottom/left, 8.5mm top/right) so arrows & labels
;; never overlap Tier 1 (15.0mm) or Tier 2 (26.0mm) linear dimensions.
(defun draft:draw-cut-line (pspace parentCtr parentW parentH secSpec origin sc /
                            axis coord lbl cutX cutY extNear extFar aLen yTop yBot xL xR)
  (setq axis    (cdr (assoc 'axis secSpec))
        coord   (cdr (assoc 'coord secSpec))
        lbl     (cdr (assoc 'label secSpec))
        extNear 5.5
        extFar  8.5
        aLen    5.5)

  (if (= axis 'X)
    (progn
      ;; Vertical cutting plane on Front View; arrows point LEFT (-X viewing dir)
      (setq cutX (+ (car parentCtr) (* sc (- coord (car origin))))
            yTop (+ (cadr parentCtr) (* 0.5 parentH) extFar)
            yBot (- (cadr parentCtr) (* 0.5 parentH) extNear))
      (draft:add-line pspace (list cutX yBot) (list cutX yTop) "A2D-CUTLINE")
      ;; Top & Bottom directional arrows
      (draft:add-line pspace (list cutX yTop) (list (- cutX aLen) yTop) "A2D-ANNO")
      (draft:add-line pspace (list (- cutX aLen) yTop) (list (- cutX (* 0.55 aLen)) (+ yTop 1.4)) "A2D-ANNO")
      (draft:add-line pspace (list (- cutX aLen) yTop) (list (- cutX (* 0.55 aLen)) (- yTop 1.4)) "A2D-ANNO")
      (draft:add-line pspace (list cutX yBot) (list (- cutX aLen) yBot) "A2D-ANNO")
      (draft:add-line pspace (list (- cutX aLen) yBot) (list (- cutX (* 0.55 aLen)) (+ yBot 1.4)) "A2D-ANNO")
      (draft:add-line pspace (list (- cutX aLen) yBot) (list (- cutX (* 0.55 aLen)) (- yBot 1.4)) "A2D-ANNO")
      (draft:add-text pspace lbl (list (- cutX aLen 3.2) (- yTop 1.3)) 2.8 "A2D-ANNO")
      (draft:add-text pspace lbl (list (- cutX aLen 3.2) (- yBot 1.3)) 2.8 "A2D-ANNO")
    )
    (progn
      ;; Horizontal cutting plane on Top View; arrows point UP (+Y viewing dir)
      (setq cutY (+ (cadr parentCtr) (* sc (- coord (cadr origin))))
            xL   (- (car parentCtr) (* 0.5 parentW) extNear)
            xR   (+ (car parentCtr) (* 0.5 parentW) extFar))
      (draft:add-line pspace (list xL cutY) (list xR cutY) "A2D-CUTLINE")
      (draft:add-line pspace (list xL cutY) (list xL (+ cutY aLen)) "A2D-ANNO")
      (draft:add-line pspace (list xL (+ cutY aLen)) (list (- xL 1.4) (+ cutY (* 0.55 aLen))) "A2D-ANNO")
      (draft:add-line pspace (list xL (+ cutY aLen)) (list (+ xL 1.4) (+ cutY (* 0.55 aLen))) "A2D-ANNO")
      (draft:add-line pspace (list xR cutY) (list xR (+ cutY aLen)) "A2D-ANNO")
      (draft:add-line pspace (list xR (+ cutY aLen)) (list (- xR 1.4) (+ cutY (* 0.55 aLen))) "A2D-ANNO")
      (draft:add-line pspace (list xR (+ cutY aLen)) (list (+ xR 1.4) (+ cutY (* 0.55 aLen))) "A2D-ANNO")
      (draft:add-text pspace lbl (list (- xL 1.3) (+ cutY aLen 1.5)) 2.8 "A2D-ANNO")
      (draft:add-text pspace lbl (list (- xR 1.3) (+ cutY aLen 1.5)) 2.8 "A2D-ANNO")
    )
  )
)

;; Pure DXF Dictionary Layout Lookup (zero COM vla-Item "Automation Error. Key not found")
(defun sheet:find-layout (layName / layDict rec vlaObj)
  (if (and (setq layDict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
           (setq rec (dictsearch (cdr (assoc -1 layDict)) layName)))
    (progn
      (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (cdr (assoc -1 rec)))))
      (if (vl-catch-all-error-p vlaObj) nil vlaObj)
    )
    nil
  )
)

;; Track which 3D Block Reference handle owns a generated Layout via pure DXF XRecord
(defun sheet:set-layout-owner (layObj blkHandle / extDict extEnt xEnt)
  (if (and layObj blkHandle)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary layObj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_OWNER_HANDLE")
            (dictremove extEnt "A2D_OWNER_HANDLE")
          )
          (setq xEnt (entmakex (list '(0 . "XRECORD")
                                     '(100 . "AcDbXrecord")
                                     (cons 1 blkHandle))))
          (if xEnt (dictadd extEnt "A2D_OWNER_HANDLE" xEnt))
        )
      )
    )
  )
)

(defun sheet:get-layout-owner (layObj / extDict extEnt rec)
  (if (and layObj (= (vla-get-HasExtensionDictionary layObj) :vlax-true))
    (progn
      (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list layObj)))
      (if (and extDict (not (vl-catch-all-error-p extDict)))
        (progn
          (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
          (if (and extEnt
                   (not (vl-catch-all-error-p extEnt))
                   (setq rec (dictsearch extEnt "A2D_OWNER_HANDLE")))
            (cdr (assoc 1 rec))
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; Resolve a unique layout base name for a given 3D block handle so multiple drawings
;; with identical or colliding names never overwrite each other's layouts.
(defun sheet:resolve-unique-base (doc rawBase blkHandle usedBases /
                                  base candidate idx found lay2d layVp lay3d own2d ownVp own3d)
  (setq base  (util:sanitize-name rawBase)
        idx   1
        found nil)
  (while (null found)
    (setq candidate
      (if (= idx 1)
        base
        (strcat (if (> (strlen base) 15) (substr base 1 15) base) "_" (itoa idx))
      )
    )
    (if (member (strcase candidate) usedBases)
      (setq idx (1+ idx))
      (progn
        (setq lay2d (sheet:find-layout (strcat candidate "_2D"))
              layVp (sheet:find-layout (strcat candidate "_2D_VP"))
              lay3d (sheet:find-layout (strcat candidate "_3D")))
        (if (and (null lay2d) (null layVp) (null lay3d))
          (setq found candidate)
          (progn
            (setq own2d (if lay2d (sheet:get-layout-owner lay2d) nil)
                  ownVp (if layVp (sheet:get-layout-owner layVp) nil)
                  own3d (if lay3d (sheet:get-layout-owner lay3d) nil))
            (if (or (and own2d (= own2d blkHandle))
                    (and ownVp (= ownVp blkHandle))
                    (and own3d (= own3d blkHandle)))
              (setq found candidate)
              (setq idx (1+ idx))
            )
          )
        )
      )
    )
  )
  found
)

;; Remove stale continuation layouts (<base>_2D_2..20 and <base>_2D_VP_2..20) belonging to this block
(defun sheet:cleanup-old-continuations (doc baseName blkHandle / i cName lay own prefix)
  (foreach prefix (list (strcat baseName "_2D_") (strcat baseName "_2D_VP_"))
    (setq i 2)
    (while (<= i 20)
      (setq cName (strcat prefix (itoa i))
            lay   (sheet:find-layout cName))
      (if lay
        (progn
          (setq own (sheet:get-layout-owner lay))
          (if (or (null own) (= own blkHandle))
            (progn
              (setvar "CTAB" "Model")
              (vl-catch-all-apply 'vla-Delete (list lay))
            )
          )
        )
      )
      (setq i (1+ i))
    )
  )
)

;; Tag a list of persistent 1:1 Model Space entities with their owning 3D block handle
(defun ms2d:tag-ent-list (entList blkHandle / obj)
  (if blkHandle
    (foreach obj entList
      (sheet:set-layout-owner obj blkHandle)
    )
  )
)

;; Remove stale 1:1 Model Space 2D entities from a previous run for this 3D block handle
(defun ms2d:cleanup-block-entities (blkHandle / ss i ent vlaObj own)
  (if blkHandle
    (progn
      (setq ss (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (and vlaObj (not (vl-catch-all-error-p vlaObj)))
              (progn
                (setq own (sheet:get-layout-owner vlaObj))
                (if (and own (= own blkHandle))
                  (vl-catch-all-apply 'vla-Delete (list vlaObj))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
)

;; Create/Reset a clean ISO A1 Paper Space Layout with zero default viewports
(defun sheet:create-layout (doc layName blkHandle / layouts oldLay lay ssVp i vpEnt)
  (setq layouts (vla-get-Layouts doc)
        oldLay  (sheet:find-layout layName))
  (if oldLay
    (progn
      (setvar "CTAB" "Model")
      (vl-catch-all-apply 'vla-Delete (list oldLay))
    )
  )
  (setq lay (vla-Add layouts layName))
  (if blkHandle (sheet:set-layout-owner lay blkHandle))
  (setvar "CTAB" layName)
  (if (= (getvar "TILEMODE") 0) (command "_.PSPACE"))
  (vl-catch-all-apply 'vla-put-PaperUnits (list lay acMillimeters))
  (vl-catch-all-apply 'vla-put-PlotRotation (list lay ac0degrees))

  ;; Remove any auto-created floating viewports (DXF 69 > 1) without vlax-for
  (setq ssVp (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 layName))))
  (if ssVp
    (progn
      (setq i 0)
      (while (< i (sslength ssVp))
        (setq vpEnt (ssname ssVp i))
        (if (> (cdr (assoc 69 (entget vpEnt))) 1)
          (vl-catch-all-apply 'entdel (list vpEnt))
        )
        (setq i (1+ i))
      )
    )
  )
  lay
)

(defun sheet:draw-iso-frame (pspace blkName sheetTitle scaleStr shapeStats nParts nSec nDet sheetFill /
                             sw sh ml mo ix1 iy1 ix2 iy2 tbw tbh tbx1 tby1 tbx2 tby2
                             i gx gy cols rows fillVal)
  (setq sw (a2d:cfg 'sheet-w) sh (a2d:cfg 'sheet-h)
        ml (a2d:cfg 'margin-left) mo (a2d:cfg 'margin-other)
        tbw (a2d:cfg 'tb-w) tbh (a2d:cfg 'tb-h))
  (setq ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo))
  (setq tbx1 (- ix2 tbw) tby1 iy1 tbx2 ix2 tby2 (+ iy1 tbh))
  (setq fillVal (if sheetFill (* 100.0 sheetFill) (* 100.0 (cdr (assoc 'fill-density shapeStats)))))

  (draft:add-rect pspace 0.0 0.0 sw sh "A2D-VPFRAME")
  (draft:add-rect pspace ix1 iy1 ix2 iy2 "A2D-BORDER")

  (setq cols 8 i 1)
  (while (< i cols)
    (setq gx (+ ix1 (* (- ix2 ix1) (/ (float i) (float cols)))))
    (draft:add-line pspace (list gx iy2) (list gx (+ iy2 4.0)) "A2D-BORDER")
    (draft:add-line pspace (list gx iy1) (list gx (- iy1 4.0)) "A2D-BORDER")
    (setq i (1+ i))
  )
  (setq rows 6 i 1)
  (while (< i rows)
    (setq gy (+ iy1 (* (- iy2 iy1) (/ (float i) (float rows)))))
    (draft:add-line pspace (list ix1 gy) (list (- ix1 4.0) gy) "A2D-BORDER")
    (draft:add-line pspace (list ix2 gy) (list (+ ix2 4.0) gy) "A2D-BORDER")
    (setq i (1+ i))
  )

  (draft:add-rect pspace tbx1 tby1 tbx2 tby2 "A2D-TITLE")
  (draft:add-line pspace (list tbx1 (+ tby1 42.0)) (list tbx2 (+ tby1 42.0)) "A2D-TITLE")
  (draft:add-line pspace (list tbx1 (+ tby1 28.0)) (list tbx2 (+ tby1 28.0)) "A2D-TITLE")
  (draft:add-line pspace (list tbx1 (+ tby1 14.0)) (list tbx2 (+ tby1 14.0)) "A2D-TITLE")
  (draft:add-line pspace (list (+ tbx1 92.0) tby1) (list (+ tbx1 92.0) (+ tby1 28.0)) "A2D-TITLE")

  (draft:add-text pspace (strcat sheetTitle " - " (strcase blkName))
                  (list (+ tbx1 4.0) (+ tby1 47.0)) 3.8 "A2D-ANNO")
  (draft:add-text pspace
    (strcat "STEP PARTS: " (itoa nParts)
            " | PCA ELONG: " (rtos (cdr (assoc 'elongation shapeStats)) 2 2)
            " | FLAT: "      (rtos (cdr (assoc 'flatness shapeStats)) 2 2)
            " | H: "         (rtos (cdr (assoc 'entropy shapeStats)) 2 3))
    (list (+ tbx1 4.0) (+ tby1 33.0)) 2.5 "A2D-ANNO")
  (draft:add-text pspace (strcat "SCALE: " scaleStr)
                  (list (+ tbx1 4.0) (+ tby1 19.0)) 3.0 "A2D-ANNO")
  (draft:add-text pspace (strcat "SECTIONS: " (itoa nSec) "  DETAILS: " (itoa nDet))
                  (list (+ tbx1 96.0) (+ tby1 19.0)) 2.6 "A2D-ANNO")
  (draft:add-text pspace (strcat "NATIVE AUTOCAD | PROJ: "
                                 (if (= (a2d:cfg 'proj-angle) 3) "3RD ANGLE" "1ST ANGLE"))
                  (list (+ tbx1 4.0) (+ tby1 5.0)) 2.4 "A2D-ANNO")
  (draft:add-text pspace (strcat "SHEET FILL: " (rtos fillVal 2 1) "% | A1")
                  (list (+ tbx1 96.0) (+ tby1 5.0)) 2.4 "A2D-ANNO")
)

;; Map human-readable Visual Style name to native _.VSCURRENT global option keyword
;; Prompt: [2dwireframe/Wireframe/Hidden/Realistic/Conceptual/Shaded/shaded with Edges/shades of Gray/SKetchy/X-ray/Other]
(defun native:vs-name-to-cmd-kw (nm / u)
  (setq u (strcase nm))
  (cond
    ((wcmatch u "*SHADED*EDGE*,*SHADEDWITHEDGES*") "_E")
    ((wcmatch u "*CONCEPTUAL*")                    "_C")
    ((wcmatch u "*REALISTIC*")                     "_R")
    ((wcmatch u "*X-RAY*,*XRAY*")                  "_X")
    ((wcmatch u "*SHADE*GRAY*")                    "_G")
    ((wcmatch u "*SKETCHY*")                       "_SK")
    ((wcmatch u "SHADED")                          "_S")
    ((wcmatch u "*HIDDEN*")                        "_H")
    ((wcmatch u "2D*")                             "_2")
    ((wcmatch u "*WIREFRAME*")                     "_W")
    (T nil)
  )
)

;; Resolve first available Visual Style from vsNames and activate it in current MSPACE viewport
(defun native:set-vp-visual-style (vsNames / dict chosen nm kw)
  (setq dict   (dictsearch (namedobjdict) "ACAD_VISUALSTYLE")
        dict   (if dict (cdr (assoc -1 dict)) nil)
        chosen nil)
  (foreach nm vsNames
    (if (and (null chosen)
             (or (null dict) (dictsearch dict nm)))
      (setq chosen nm)
    )
  )
  (if (null chosen) (setq chosen (car vsNames)))
  (setq kw (if chosen (native:vs-name-to-cmd-kw chosen) nil))
  (initcommandversion 2)
  (if kw
    (command "_.VSCURRENT" kw)
    (if chosen (command "_.VSCURRENT" chosen))
  )
  (while (> (getvar "CMDACTIVE") 0) (command ""))
  chosen
)

;; Native 3D MVIEW Viewport Builder with Live Hardware 3D Shader Activation
;; Turns on the PViewport, activates its CVPORT in MSPACE, aligns the 3D camera
;; (_.-VPOINT + View-UCS _.ZOOM _C) and 3D Visual Style (_.VSCURRENT), then locks in PSPACE.
(defun native:create-3d-mview (pspace center3d minP maxP cx cy vw vh vdir vsNames label /
                               doc vpObj vpEnt vpId basis xAx yAx hx hy hz projW projH vpScale viewH)
  (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
        basis (math:view-basis vdir)
        xAx   (car basis)
        yAx   (cadr basis)
        hx    (* 0.5 (max 1e-4 (- (car maxP)   (car minP))))
        hy    (* 0.5 (max 1e-4 (- (cadr maxP)  (cadr minP))))
        hz    (* 0.5 (max 1e-4 (- (caddr maxP) (caddr minP)))))

  ;; Exact projected 2D extent of 3D bounding box along vdir
  (setq projW   (max 1e-4 (* 2.0 (+ (* hx (abs (car xAx)))
                                    (* hy (abs (cadr xAx)))
                                    (* hz (abs (caddr xAx))))))
        projH   (max 1e-4 (* 2.0 (+ (* hx (abs (car yAx)))
                                    (* hy (abs (cadr yAx)))
                                    (* hz (abs (caddr yAx))))))
        vpScale (* 0.85 (min (/ vw projW) (/ vh projH)))
        viewH   (/ (float vh) (max 1e-6 vpScale)))

  (if (/= (getvar "CVPORT") 1) (command "_.PSPACE"))
  (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))

  (setq vpObj (vla-AddPViewport pspace (vlax-3d-point cx cy 0.0) vw vh))
  (vl-catch-all-apply 'vla-put-Layer (list vpObj "A2D-VPFRAME"))
  (vl-catch-all-apply 'vla-Display (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-ViewportOn (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-DisplayLocked (list vpObj :vlax-false))
  (vl-catch-all-apply 'vla-put-ShadePlot (list vpObj acShadePlotAsDisplayed))
  (vl-catch-all-apply 'vla-Update (list vpObj))

  (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list vpObj)))
  (if (and vpEnt (not (vl-catch-all-error-p vpEnt)))
    (progn
      (command "_.MVIEW" "_ON" vpEnt "")
      (setq vpId (cdr (assoc 69 (entget vpEnt))))
      (command "_.MSPACE")
      (if (and vpId (> vpId 1))
        (vl-catch-all-apply 'setvar (list "CVPORT" vpId))
      )
      (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-true))
      (vl-catch-all-apply 'vla-put-ActivePViewport (list doc vpObj))
      (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))
      (vl-catch-all-apply 'setvar (list "PERSPECTIVE" 0))
      (command "_.UCS" "_World")
      (command "_.-VPOINT" (list (car vdir) (cadr vdir) (caddr vdir)))
      (command "_.UCS" "_View")
      (command "_.ZOOM" "_C" (trans center3d 0 1) viewH)
      (command "_.UCS" "_World")
      ;; Freeze 2D drafting layers inside 3D presentation viewports so 1:1 Model Space 2D views never appear in 3D backgrounds
      (command "_.VPLAYER" "_Freeze"
               "A2D-VISIBLE,A2D-HIDDEN,A2D-SECTION,A2D-HATCH,A2D-DETAIL,A2D-CUTLINE,A2D-DIM,A2D-ANNO"
               "_Current" "")
      (native:set-vp-visual-style vsNames)
      (command "_.PSPACE")
      (command "_.MVIEW" "_Lock" "_ON" vpEnt "")
    )
  )

  (if label
    (draft:add-text pspace label
                    (list (- cx (* 0.5 vw)) (- cy (* 0.5 vh) 5.5))
                    3.0 "A2D-ANNO")
  )
  vpObj
)

;; Native 2D MVIEW Viewport Builder for <Block>_2D_VP (and <Block>_2D_VP_2...)
;; Creates a locked Paper Space Viewport at (psCx, psCy) of size (vpW, vpH)
;; aimed directly at 1:1 Model Space geometry at (msCx, msCy, 0.0) and resized to exact scale 'sc'.
(defun native:create-2d-mview (pspace msCx msCy psCx psCy vpW vpH sc /
                               doc vpObj vpEnt vpId viewH)
  (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
        vpW   (max 8.0 (float vpW))
        vpH   (max 8.0 (float vpH))
        viewH (/ vpH (max 1e-6 (float sc))))

  (if (/= (getvar "CVPORT") 1) (command "_.PSPACE"))
  (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))

  (setq vpObj (vla-AddPViewport pspace (vlax-3d-point psCx psCy 0.0) vpW vpH))
  (vl-catch-all-apply 'vla-put-Layer (list vpObj "A2D-VPFRAME"))
  (vl-catch-all-apply 'vla-Display (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-ViewportOn (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-DisplayLocked (list vpObj :vlax-false))
  (vl-catch-all-apply 'vla-Update (list vpObj))

  (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list vpObj)))
  (if (and vpEnt (not (vl-catch-all-error-p vpEnt)))
    (progn
      (command "_.MVIEW" "_ON" vpEnt "")
      (setq vpId (cdr (assoc 69 (entget vpEnt))))
      (command "_.MSPACE")
      (if (and vpId (> vpId 1))
        (vl-catch-all-apply 'setvar (list "CVPORT" vpId))
      )
      (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-true))
      (vl-catch-all-apply 'vla-put-ActivePViewport (list doc vpObj))
      (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))
      (vl-catch-all-apply 'setvar (list "PERSPECTIVE" 0))
      (command "_.UCS" "_World")
      (command "_.-VPOINT" '(0.0 0.0 1.0))
      (command "_.ZOOM" "_C" (list (float msCx) (float msCy) 0.0) viewH)
      (command "_.PSPACE")
      (command "_.MVIEW" "_Lock" "_ON" vpEnt "")
    )
  )
  vpObj
)

;;; ----------------------------------------------------------------------------
;;; SECTION 8: ALGORITHMIC MULTI-TIER AUTO-DIMENSIONING ENGINE (PAPER SPACE)
;;; ----------------------------------------------------------------------------

(defun dim:configure-style (sheetScale / invScale)
  (setq invScale (/ 1.0 (max 1e-6 sheetScale)))
  (setvar "DIMTXT"   (a2d:cfg 'dim-txt-h))
  (setvar "DIMASZ"   (a2d:cfg 'dim-arrow-sz))
  (setvar "DIMEXO"   1.5)
  (setvar "DIMEXE"   1.5)
  (setvar "DIMGAP"   1.2)
  (setvar "DIMTAD"   1)
  (setvar "DIMTIH"   0)
  (setvar "DIMTOH"   0)
  (setvar "DIMDEC"   1)
  (setvar "DIMZIN"   8)
  (setvar "DIMSCALE" 1.0)
  (setvar "DIMLFAC"  invScale)
  (setvar "DIMCLRD"  6)
  (setvar "DIMCLRE"  6)
  (setvar "DIMCLRT"  2)
)

;; 1D Agglomerative Datum Clustering with Saliency Ranking
(defun dim:cluster-datums (features axisIdx minV maxV sheetScale /
                           raw tol sorted clusters curSum curCnt curMax x
                           interm ranked kept d tooClose)
  (setq tol (/ (a2d:cfg 'dim-min-gap-mm) (max 1e-6 sheetScale)))
  (setq raw nil)
  (foreach f features
    (setq raw (cons (nth axisIdx (cdr (assoc 'minp f))) raw))
    (setq raw (cons (nth axisIdx (cdr (assoc 'maxp f))) raw))
  )
  (setq sorted (util:sort-by raw (function (lambda (v) v)) nil))

  (setq clusters nil)
  (if sorted
    (progn
      (setq curSum (car sorted) curCnt 1 curMax (car sorted))
      (foreach x (cdr sorted)
        (if (<= (- x curMax) (* 0.45 tol))
          (setq curSum (+ curSum x) curCnt (1+ curCnt) curMax x)
          (progn
            (setq clusters (cons (cons (/ curSum (float curCnt)) curCnt) clusters))
            (setq curSum x curCnt 1 curMax x)
          )
        )
      )
      (setq clusters (cons (cons (/ curSum (float curCnt)) curCnt) clusters))
    )
  )

  (setq interm nil)
  (foreach c clusters
    (if (and (> (- (car c) minV) (* 0.85 tol))
             (> (- maxV (car c)) (* 0.85 tol)))
      (setq interm (cons c interm))
    )
  )

  (setq ranked (util:sort-by interm 'cdr T))
  (setq kept (list minV maxV))
  (foreach c ranked
    (if (< (length kept) (a2d:cfg 'dim-max-chains))
      (progn
        (setq d (car c) tooClose nil)
        (foreach k kept
          (if (< (abs (- d k)) tol) (setq tooClose T))
        )
        (if (not tooClose) (setq kept (cons d kept)))
      )
    )
  )
  (util:sort-by kept (function (lambda (v) v)) nil)
)

(defun dim:add-linear (pspace p1 p2 dimPt rotRad sheetScale / dObj)
  (setq dObj (vla-AddDimRotated pspace
                                (vlax-3d-point (car p1) (cadr p1) 0.0)
                                (vlax-3d-point (car p2) (cadr p2) 0.0)
                                (vlax-3d-point (car dimPt) (cadr dimPt) 0.0)
                                rotRad))
  (vla-put-Layer dObj "A2D-DIM")
  (vl-catch-all-apply 'vla-put-LinearScaleFactor (list dObj (/ 1.0 (max 1e-6 sheetScale))))
  dObj
)

(defun dim:annotate-axis (pspace datums modelCenter viewCenter viewW viewH sheetScale
                          orient side / t1 t2 i d1 d2 u1 u2 yBase xBase)
  (setq t1 (a2d:cfg 'dim-tier1-off)
        t2 (a2d:cfg 'dim-tier2-off))

  (if (= orient 'HORIZ)
    (progn
      (setq yBase (if (= side 'BOTTOM)
                    (- (cadr viewCenter) (* 0.5 viewH))
                    (+ (cadr viewCenter) (* 0.5 viewH))))
      (if (> (length datums) 2)
        (progn
          (setq i 0)
          (while (< i (1- (length datums)))
            (setq d1 (nth i datums) d2 (nth (1+ i) datums))
            (setq u1 (+ (car viewCenter) (* sheetScale (- d1 modelCenter)))
                  u2 (+ (car viewCenter) (* sheetScale (- d2 modelCenter))))
            (dim:add-linear pspace (list u1 yBase) (list u2 yBase)
              (list (* 0.5 (+ u1 u2)) (if (= side 'BOTTOM) (- yBase t1) (+ yBase t1)))
              0.0 sheetScale)
            (setq i (1+ i))
          )
        )
      )
      (setq u1 (+ (car viewCenter) (* sheetScale (- (car datums) modelCenter)))
            u2 (+ (car viewCenter) (* sheetScale (- (last datums) modelCenter))))
      (dim:add-linear pspace (list u1 yBase) (list u2 yBase)
        (list (* 0.5 (+ u1 u2))
              (if (= side 'BOTTOM)
                (- yBase (if (> (length datums) 2) t2 t1))
                (+ yBase (if (> (length datums) 2) t2 t1))))
        0.0 sheetScale)
    )
    (progn
      (setq xBase (if (= side 'LEFT)
                    (- (car viewCenter) (* 0.5 viewW))
                    (+ (car viewCenter) (* 0.5 viewW))))
      (if (> (length datums) 2)
        (progn
          (setq i 0)
          (while (< i (1- (length datums)))
            (setq d1 (nth i datums) d2 (nth (1+ i) datums))
            (setq u1 (+ (cadr viewCenter) (* sheetScale (- d1 modelCenter)))
                  u2 (+ (cadr viewCenter) (* sheetScale (- d2 modelCenter))))
            (dim:add-linear pspace (list xBase u1) (list xBase u2)
              (list (if (= side 'LEFT) (- xBase t1) (+ xBase t1)) (* 0.5 (+ u1 u2)))
              (* 0.5 pi) sheetScale)
            (setq i (1+ i))
          )
        )
      )
      (setq u1 (+ (cadr viewCenter) (* sheetScale (- (car datums) modelCenter)))
            u2 (+ (cadr viewCenter) (* sheetScale (- (last datums) modelCenter))))
      (dim:add-linear pspace (list xBase u1) (list xBase u2)
        (list (if (= side 'LEFT)
                (- xBase (if (> (length datums) 2) t2 t1))
                (+ xBase (if (> (length datums) 2) t2 t1)))
              (* 0.5 (+ u1 u2)))
        (* 0.5 pi) sheetScale)
    )
  )
)

(defun dim:annotate-cylinders (pspace cyls modelU0 modelV0 viewCenter sheetScale /
                               idx cyl cu cv rRad baseAng ang p1 p2 leadLen dObj)
  (setq idx 0)
  (foreach cyl cyls
    (setq cu (+ (car viewCenter)  (* sheetScale (- (cdr (assoc 'u cyl)) modelU0)))
          cv (+ (cadr viewCenter) (* sheetScale (- (cdr (assoc 'v cyl)) modelV0)))
          rRad (* sheetScale (cdr (assoc 'r cyl))))
    (if (>= rRad 2.2)
      (progn
        ;; Direct leader angle inward toward viewCenter (+ staggered offset) so it never pokes outside view bounds
        (setq baseAng (atan (- (cadr viewCenter) cv) (- (car viewCenter) cu)))
        (setq ang (+ baseAng (* (- (rem idx 3) 1) 0.42)))
        (if (< (abs (sin ang)) 0.25) (setq ang (+ ang 0.38)))
        (setq p1 (list (+ cu (* rRad (cos ang))) (+ cv (* rRad (sin ang))))
              p2 (list (- cu (* rRad (cos ang))) (- cv (* rRad (sin ang))))
              leadLen (max 3.5 (min 6.5 (* 0.35 rRad))))
        (setq dObj (vla-AddDimDiametric pspace
                                        (vlax-3d-point (car p1) (cadr p1) 0.0)
                                        (vlax-3d-point (car p2) (cadr p2) 0.0)
                                        leadLen))
        (vla-put-Layer dObj "A2D-DIM")
        (vl-catch-all-apply 'vla-put-LinearScaleFactor (list dObj (/ 1.0 (max 1e-6 sheetScale))))
        (setq idx (1+ idx))
      )
    )
  )
)

;; Configure AutoCAD dimension variables for 1:1 Actual-Size Model Space views
;; (DIMLFAC = 1.0 for true 1:1 measurement; DIMSCALE = 1/sheetScale so dimensions
;; appear at exact ISO mm size inside <Block>_2D_VP viewports and in Model Space)
(defun dim:configure-style-ms (sheetScale / invScale)
  (setq invScale (/ 1.0 (max 1e-6 sheetScale)))
  (setvar "DIMTXT"   (a2d:cfg 'dim-txt-h))
  (setvar "DIMASZ"   (a2d:cfg 'dim-arrow-sz))
  (setvar "DIMEXO"   1.5)
  (setvar "DIMEXE"   1.5)
  (setvar "DIMGAP"   1.2)
  (setvar "DIMTAD"   1)
  (setvar "DIMTIH"   0)
  (setvar "DIMTOH"   0)
  (setvar "DIMDEC"   1)
  (setvar "DIMZIN"   8)
  (setvar "DIMSCALE" invScale)
  (setvar "DIMLFAC"  1.0)
  (setvar "DIMCLRD"  6)
  (setvar "DIMCLRE"  6)
  (setvar "DIMCLRT"  2)
)

(defun dim:add-linear-ms (mspace p1 p2 dimPt rotRad sheetScale blkHandle / dObj invScale)
  (setq invScale (/ 1.0 (max 1e-6 sheetScale)))
  (setq dObj (vla-AddDimRotated mspace
                                (vlax-3d-point (car p1) (cadr p1) 0.0)
                                (vlax-3d-point (car p2) (cadr p2) 0.0)
                                (vlax-3d-point (car dimPt) (cadr dimPt) 0.0)
                                rotRad))
  (vla-put-Layer dObj "A2D-DIM")
  (vl-catch-all-apply 'vla-put-ScaleFactor (list dObj invScale))
  (vl-catch-all-apply 'vla-put-LinearScaleFactor (list dObj 1.0))
  (if blkHandle (sheet:set-layout-owner dObj blkHandle))
  dObj
)

;; 1:1 Model Space Multi-Tier Linear Chain & Overall Auto-Dimensioning
(defun dim:annotate-axis-ms (mspace datums modelCenter msViewCenter viewW1to1 viewH1to1
                             sheetScale orient side blkHandle /
                             invScale t1 t2 i d1 d2 u1 u2 yBase xBase)
  (setq invScale (/ 1.0 (max 1e-6 sheetScale))
        t1       (* (a2d:cfg 'dim-tier1-off) invScale)
        t2       (* (a2d:cfg 'dim-tier2-off) invScale))

  (if (= orient 'HORIZ)
    (progn
      (setq yBase (if (= side 'BOTTOM)
                    (- (cadr msViewCenter) (* 0.5 viewH1to1))
                    (+ (cadr msViewCenter) (* 0.5 viewH1to1))))
      (if (> (length datums) 2)
        (progn
          (setq i 0)
          (while (< i (1- (length datums)))
            (setq d1 (nth i datums) d2 (nth (1+ i) datums))
            (setq u1 (+ (car msViewCenter) (- d1 modelCenter))
                  u2 (+ (car msViewCenter) (- d2 modelCenter)))
            (dim:add-linear-ms mspace (list u1 yBase) (list u2 yBase)
              (list (* 0.5 (+ u1 u2)) (if (= side 'BOTTOM) (- yBase t1) (+ yBase t1)))
              0.0 sheetScale blkHandle)
            (setq i (1+ i))
          )
        )
      )
      (setq u1 (+ (car msViewCenter) (- (car datums) modelCenter))
            u2 (+ (car msViewCenter) (- (last datums) modelCenter)))
      (dim:add-linear-ms mspace (list u1 yBase) (list u2 yBase)
        (list (* 0.5 (+ u1 u2))
              (if (= side 'BOTTOM)
                (- yBase (if (> (length datums) 2) t2 t1))
                (+ yBase (if (> (length datums) 2) t2 t1))))
        0.0 sheetScale blkHandle)
    )
    (progn
      (setq xBase (if (= side 'LEFT)
                    (- (car msViewCenter) (* 0.5 viewW1to1))
                    (+ (car msViewCenter) (* 0.5 viewW1to1))))
      (if (> (length datums) 2)
        (progn
          (setq i 0)
          (while (< i (1- (length datums)))
            (setq d1 (nth i datums) d2 (nth (1+ i) datums))
            (setq u1 (+ (cadr msViewCenter) (- d1 modelCenter))
                  u2 (+ (cadr msViewCenter) (- d2 modelCenter)))
            (dim:add-linear-ms mspace (list xBase u1) (list xBase u2)
              (list (if (= side 'LEFT) (- xBase t1) (+ xBase t1)) (* 0.5 (+ u1 u2)))
              (* 0.5 pi) sheetScale blkHandle)
            (setq i (1+ i))
          )
        )
      )
      (setq u1 (+ (cadr msViewCenter) (- (car datums) modelCenter))
            u2 (+ (cadr msViewCenter) (- (last datums) modelCenter)))
      (dim:add-linear-ms mspace (list xBase u1) (list xBase u2)
        (list (if (= side 'LEFT)
                (- xBase (if (> (length datums) 2) t2 t1))
                (+ xBase (if (> (length datums) 2) t2 t1)))
              (* 0.5 (+ u1 u2)))
        (* 0.5 pi) sheetScale blkHandle)
    )
  )
)

;; 1:1 Model Space Cylindrical Bore / Boss Diameter Auto-Dimensioning
(defun dim:annotate-cylinders-ms (mspace cyls modelU0 modelV0 msViewCenter sheetScale blkHandle /
                                  invScale idx cyl cu cv rRad1to1 rRadPS baseAng ang p1 p2 leadLen dObj)
  (setq invScale (/ 1.0 (max 1e-6 sheetScale))
        idx      0)
  (foreach cyl cyls
    (setq cu       (+ (car msViewCenter)  (- (cdr (assoc 'u cyl)) modelU0))
          cv       (+ (cadr msViewCenter) (- (cdr (assoc 'v cyl)) modelV0))
          rRad1to1 (cdr (assoc 'r cyl))
          rRadPS   (* sheetScale rRad1to1))
    (if (>= rRadPS 2.2)
      (progn
        (setq baseAng (atan (- (cadr msViewCenter) cv) (- (car msViewCenter) cu)))
        (setq ang (+ baseAng (* (- (rem idx 3) 1) 0.42)))
        (if (< (abs (sin ang)) 0.25) (setq ang (+ ang 0.38)))
        (setq p1      (list (+ cu (* rRad1to1 (cos ang))) (+ cv (* rRad1to1 (sin ang))))
              p2      (list (- cu (* rRad1to1 (cos ang))) (- cv (* rRad1to1 (sin ang))))
              leadLen (* (max 3.5 (min 6.5 (* 0.35 rRadPS))) invScale))
        (setq dObj (vla-AddDimDiametric mspace
                                        (vlax-3d-point (car p1) (cadr p1) 0.0)
                                        (vlax-3d-point (car p2) (cadr p2) 0.0)
                                        leadLen))
        (vla-put-Layer dObj "A2D-DIM")
        (vl-catch-all-apply 'vla-put-ScaleFactor (list dObj invScale))
        (vl-catch-all-apply 'vla-put-LinearScaleFactor (list dObj 1.0))
        (if blkHandle (sheet:set-layout-owner dObj blkHandle))
        (setq idx (1+ idx))
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 9: MULTI-DRAWING & MULTI-LAYOUT ENGINE (C:AUTO2DNATIVE)
;;; ----------------------------------------------------------------------------

;; Ensure multiple 3D STEP blocks in Model Space do not overlap each other in 3D space
;; (so 3D MVIEW presentation viewports never show another block overlapping in the background)
(defun geom:separate-overlapping-blocks (blkVlaList / placedBoxes maxRightX blk bb p1 p2
                                                      bx1 by1 bx2 by2 spanX gap overlaps
                                                      pb px1 py1 px2 py2 shiftX)
  (setq placedBoxes nil maxRightX nil)
  (foreach blk blkVlaList
    (setq bb (geom:get-bbox blk))
    (if bb
      (progn
        (setq p1 (car bb) p2 (cadr bb)
              bx1 (car p1) by1 (cadr p1)
              bx2 (car p2) by2 (cadr p2)
              spanX (max 1.0 (- bx2 bx1))
              gap   (* 0.45 spanX)
              overlaps nil)
        (foreach pb placedBoxes
          (setq px1 (nth 0 pb) py1 (nth 1 pb) px2 (nth 2 pb) py2 (nth 3 pb))
          (if (and (< bx1 (+ px2 gap)) (> bx2 (- px1 gap))
                   (< by1 (+ py2 gap)) (> by2 (- py1 gap)))
            (setq overlaps T)
          )
        )
        (if (and overlaps maxRightX)
          (progn
            (setq shiftX (- (+ maxRightX gap) bx1))
            (vl-catch-all-apply 'vla-Move
              (list blk (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point shiftX 0.0 0.0)))
            (setq bx1 (+ bx1 shiftX) bx2 (+ bx2 shiftX))
          )
        )
        (setq placedBoxes (cons (list bx1 by1 bx2 by2) placedBoxes))
        (setq maxRightX (if maxRightX (max maxRightX bx2) bx2))
      )
    )
  )
)

;; Render a list of packed & relaxed Section & Detail items (in absolute Paper Space coords)
;; Simultaneously captures 1:1 Model Space section geometry (with X-only centering so WCS Z
;; elevation datum y=0 stays 100% locked to center3d) into *A2D-AUX-1TO1-MAP* for Model Space + _2D_VP!
(defun a2d:render-packed-items (doc mspace parentPspace targetPspace targetLayName scratchLay
                                packedItems labelH
                                solids psFront frontPt topPt fW fH tW tH
                                center3d baseScale sheetIdx /
                                item id bx by bw bh ix iy lx ly geomW geomH payload
                                secSpec secScale secScaleStr secAllMS secMS1to1 secDims1to1
                                detSpec sheetNote)
  (setq sheetNote (if (> sheetIdx 1) (strcat "SH." (itoa sheetIdx)) ""))
  (foreach item packedItems
    (setq id      (nth 0 item)
          bx      (nth 1 item)
          by      (nth 2 item)
          bw      (nth 3 item)
          bh      (nth 4 item)
          payload (nth 5 item)
          geomW   (- bw 10.0)
          geomH   (- bh labelH 6.0)
          ix      (+ bx (* 0.5 bw))
          iy      (+ by labelH 3.0 (* 0.5 geomH))
          lx      (+ bx 3.0)
          ly      (+ by 3.0))
    (cond
      ((= (car payload) 'SECTION)
        (setq secSpec     (cadr payload)
              secScale    (caddr payload)
              secScaleStr (math:scale-to-str secScale))
        ;; Build ACIS section geometry once in Model Space centered on center3d
        (setq secAllMS    (native:build-section-ms-geometry doc mspace scratchLay solids secSpec center3d)
              secMS1to1   (util:clone-ent-list secAllMS)
              secDims1to1 (geom:center-ms-ents-x-only secMS1to1))
        (setq *A2D-TEMP-ENTS* (append secMS1to1 *A2D-TEMP-ENTS*))
        (setq *A2D-AUX-1TO1-MAP*
          (cons (list id 'SECTION secSpec secScale secMS1to1 secDims1to1) *A2D-AUX-1TO1-MAP*))
        ;; Place original in <Block>_2D Paper Space
        (native:place-section-in-pspace doc targetPspace secAllMS secScale (list ix iy))
        (draft:add-text targetPspace
          (strcat "SECTION " (cdr (assoc 'label secSpec)) "-" (cdr (assoc 'label secSpec))
                  "  (SCALE " secScaleStr ")")
          (list lx ly) 2.9 "A2D-ANNO")
        ;; Draw Cutting Plane Line + Viewing Arrows on Parent View (Sheet 1)
        (if (= (cdr (assoc 'axis secSpec)) 'X)
          (draft:draw-cut-line parentPspace frontPt fW fH secSpec center3d baseScale)
          (draft:draw-cut-line parentPspace topPt   tW tH secSpec center3d baseScale)
        )
      )
      ((= (car payload) 'DETAIL)
        (setq detSpec (cadr payload))
        (setq *A2D-AUX-1TO1-MAP*
          (cons (list id 'DETAIL detSpec baseScale (min geomW geomH)) *A2D-AUX-1TO1-MAP*))
        (native:generate-detail-in-pspace
          doc parentPspace targetPspace targetLayName
          psFront frontPt center3d baseScale detSpec
          (list ix iy) (min geomW geomH) (list lx ly) sheetNote)
      )
    )
  )
)

;; Move a 1:1 (0,0)-centered Model Space view entity list to targetPt, add 1:1 ANSI31
;; hatching to any ACIS cut regions, normalize hidden linetype scale for PSLTSCALE=1,
;; and tag all entities with blkHandle.
(defun ms2d:place-1to1-view (mspace entList targetPt viewScale blkHandle /
                             tx ty obj hObj loopArr patScale)
  (setq tx       (float (car targetPt))
        ty       (float (cadr targetPt))
        patScale (/ (a2d:cfg 'hatch-scale-mm) (max 1e-6 (float viewScale))))
  (foreach obj entList
    (vl-catch-all-apply 'vla-Move
      (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point tx ty 0.0)))
    (if (= (strcase (vla-get-Layer obj)) "A2D-HIDDEN")
      (vl-catch-all-apply 'vla-put-LinetypeScale (list obj 0.55))
    )
    (if blkHandle (sheet:set-layout-owner obj blkHandle))
    (if (= (vla-get-ObjectName obj) "AcDbRegion")
      (vl-catch-all-apply
        (function
          (lambda ()
            (setq hObj (vla-AddHatch mspace acHatchPatternTypePreDefined
                                     (a2d:cfg 'hatch-pattern) :vlax-true))
            (setq loopArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
            (vlax-safearray-put-element loopArr 0 obj)
            (vla-AppendOuterLoop hObj loopArr)
            (vla-put-PatternScale hObj patScale)
            (vla-Evaluate hObj)
            (vla-put-Layer hObj "A2D-HATCH")
            (if blkHandle (sheet:set-layout-owner hObj blkHandle))
          )
        )
      )
    )
  )
)

;; Create a separate 1:1 actual-size circularly XCLIPped Detail Cutout piece in Model Space
;; at msTargetCtr from the (0,0)-centered 1:1 Front View block references.
(defun ms2d:create-1to1-detail-piece (frontMSBlksAtOrigin origin baseScale detSpec maxDia
                                      msTargetCtr blkHandle /
                                      u v rad mag srcRad dstRad msDetRad du dv
                                      copied dup ename)
  (setq u      (cdr (assoc 'u detSpec))
        v      (cdr (assoc 'v detSpec))
        rad    (cdr (assoc 'radius detSpec))
        srcRad (max 3.5 (* baseScale rad))
        mag    (min 12.0 (max 1.5 (/ (* 0.5 maxDia) (max 1e-4 srcRad))))
        dstRad (* srcRad mag))
  (if (> (* 2.0 dstRad) maxDia)
    (setq dstRad (* 0.5 maxDia)
          mag    (/ dstRad srcRad))
  )
  (setq msDetRad (/ srcRad (max 1e-6 baseScale))
        du       (- u (car origin))
        dv       (- v (caddr origin))
        copied   (util:clone-ent-list frontMSBlksAtOrigin))

  (setvar "CTAB" "Model")
  (foreach dup copied
    (vl-catch-all-apply 'vla-Move
      (list dup (vlax-3d-point du dv 0.0)
                (vlax-3d-point (car msTargetCtr) (cadr msTargetCtr) 0.0)))
    (if (= (strcase (vla-get-Layer dup)) "A2D-HIDDEN")
      (vl-catch-all-apply 'vla-put-LinetypeScale (list dup 0.55))
    )
    (if blkHandle (sheet:set-layout-owner dup blkHandle))
    (setq ename (vlax-vla-object->ename dup))
    (native:xclip-circle ename msTargetCtr msDetRad (a2d:cfg 'clip-segments))
  )

  (list
    (cons 'ms-ctr   msTargetCtr)
    (cons 'ms-rad   msDetRad)
    (cons 'src-rad  srcRad)
    (cons 'dst-rad  dstRad)
    (cons 'mag      mag)
    (cons 'vp-scale (* baseScale mag))
  )
)

;; Elevation-Aligned 1:1 Model Space Whitespace Packing & Relaxation Algorithm:
;;   - Locks Front View, Right View, and ALL 1:1 Section Views to the exact same horizontal
;;     WCS Z-elevation baseline (Y = msElevY) so every elevation feature aligns 100%.
;;   - Locks Top View to Front View's vertical X-datum (X = msFrontX).
;;   - Packs 1:1 Detail Cutout pieces into the upper row / whitespace pocket using
;;     L-Shaped MaxRects + Simulated Annealing (layout:sa-pack-sheet) and relaxes them
;;     with Axis-Alternating Gauss-Seidel Whitespace Relaxation (layout:relax-whitespace).
;;   - Equalizes horizontal corridors between Section Views along Y = msElevY via 1D
;;     Gauss-Seidel relaxation without breaking their vertical Y = msElevY datum lock!
(defun ms2d:compute-elev-aligned-layout (spanX spanY spanZ isoW isoH auxMap
                                         sheetScale projAngle minP globalMin3dY /
                                         uScale msGap secPad
                                         fPadL fPadR fPadB fPadT
                                         tPadL tPadR tPadB tPadT
                                         rPadL rPadR rPadB rPadT
                                         fLeft fRight fBot fTop
                                         tLeft tRight tBot tTop
                                         rLeft rRight rBot rTop
                                         secEntries detEntries entry kind id spec dims1to1
                                         secW detBoxes maxDia rad srcRad msDetRad detBoxW
                                         primW1to1 secTotalW detTotalW
                                         msTotalWEst msTotalHEst msX0 msY0
                                         msFrontX msRightX msElevY msTopY msIsoX msIsoY
                                         primRightX curSecX secPlaced sId sW
                                         pocketX1 pocketY1 pocketX2 pocketY2 pocketBounds
                                         pocketAvail saRes detPlaced unplaced uBox ux uy uw uh
                                         maxRightUsed rightBound nSec iter i item nextItem
                                         prevRight nextLeft dLeft dRight dx
                                         secPosMap detPosMap totalMaxX)
  (setq uScale (/ 1.0 (max 1e-6 sheetScale))
        msGap  (* 24.0 uScale)
        secPad (* 8.0 uScale))

  ;; Asymmetric 1:1 dimension envelopes around Front, Top, Right
  (if (= projAngle 3)
    (setq fPadL (* 33.0 uScale) fPadR (* 6.0 uScale)  fPadB (* 31.0 uScale) fPadT (* 6.0 uScale)
          tPadL (* 33.0 uScale) tPadR (* 6.0 uScale)  tPadB (* 6.0 uScale)  tPadT (* 6.0 uScale)
          rPadL (* 6.0 uScale)  rPadR (* 6.0 uScale)  rPadB (* 22.0 uScale) rPadT (* 6.0 uScale))
    (setq fPadL (* 6.0 uScale)  fPadR (* 6.0 uScale)  fPadB (* 6.0 uScale)  fPadT (* 22.0 uScale)
          tPadL (* 6.0 uScale)  tPadR (* 33.0 uScale) tPadB (* 31.0 uScale) tPadT (* 6.0 uScale)
          rPadL (* 33.0 uScale) rPadR (* 6.0 uScale)  rPadB (* 6.0 uScale)  rPadT (* 6.0 uScale))
  )

  (setq fLeft (+ (* 0.5 spanX) fPadL) fRight (+ (* 0.5 spanX) fPadR)
        fBot  (+ (* 0.5 spanZ) fPadB) fTop   (+ (* 0.5 spanZ) fPadT)
        tLeft (+ (* 0.5 spanX) tPadL) tRight (+ (* 0.5 spanX) tPadR)
        tBot  (+ (* 0.5 spanY) tPadB) tTop   (+ (* 0.5 spanY) tPadT)
        rLeft (+ (* 0.5 spanY) rPadL) rRight (+ (* 0.5 spanY) rPadR)
        rBot  (+ (* 0.5 spanZ) rPadB) rTop   (+ (* 0.5 spanZ) rPadT))

  ;; Partition auxiliary map into ordered Sections and Details
  (setq secEntries nil detEntries nil)
  (foreach entry (reverse auxMap)
    (setq kind (nth 1 entry))
    (if (= kind 'SECTION)
      (setq secEntries (cons entry secEntries))
      (setq detEntries (cons entry detEntries))
    )
  )
  (setq secEntries (reverse secEntries)
        detEntries (reverse detEntries))

  (setq secTotalW 0.0)
  (foreach entry secEntries
    (setq spec     (nth 2 entry)
          dims1to1 (nth 5 entry)
          secW     (if dims1to1
                     (car dims1to1)
                     (if (= (cdr (assoc 'axis spec)) 'X) spanY spanX)))
    (setq secTotalW (+ secTotalW secW (* 2.0 secPad) msGap))
  )

  (setq detBoxes nil detTotalW 0.0)
  (foreach entry detEntries
    (setq id       (nth 0 entry)
          spec     (nth 2 entry)
          maxDia   (nth 4 entry)
          rad      (cdr (assoc 'radius spec))
          srcRad   (max 3.5 (* sheetScale rad))
          msDetRad (/ srcRad (max 1e-6 sheetScale))
          detBoxW  (+ (* 2.0 msDetRad) (* 2.0 secPad)))
    (setq detBoxes  (cons (list id detBoxW detBoxW spec) detBoxes)
          detTotalW (+ detTotalW detBoxW msGap))
  )
  (setq detBoxes (reverse detBoxes))

  (setq primW1to1   (+ fLeft fRight msGap (max rLeft (* 0.5 isoW)) (max rRight (* 0.5 isoW)))
        msTotalWEst (+ primW1to1 (max secTotalW detTotalW) (* 2.0 msGap))
        msTotalHEst (+ fBot fTop msGap (max (+ tBot tTop) isoH (* 120.0 uScale)) msGap))

  ;; Anchor 1:1 Model Space arrangement cleanly below (-Y) all 3D STEP blocks
  (setq msX0 (if *A2D-MS2D-NEXT-X* (max (car minP) *A2D-MS2D-NEXT-X*) (car minP))
        msY0 (- globalMin3dY (max (* 1.35 (max spanX spanY spanZ)) (* 95.0 uScale)) msTotalHEst))

  ;; 1. Position Locked Primary Orthographic + Isometric Views at 1:1
  (if (= projAngle 3)
    (progn
      (setq msFrontX (+ msX0 (max fLeft tLeft))
            msElevY  (+ msY0 (max fBot rBot (* 0.5 spanZ)))
            msRightX (+ msFrontX (max fRight tRight) msGap (max rLeft (* 0.5 isoW)))
            msTopY   (+ msElevY (max fTop rTop) msGap (max tBot (* 0.5 isoH)))
            msIsoX   msRightX
            msIsoY   msTopY)
    )
    (progn
      (setq msRightX (+ msX0 (max rLeft (* 0.5 isoW)))
            msFrontX (+ msRightX (max rRight (* 0.5 isoW)) msGap (max fLeft tLeft))
            msTopY   (+ msY0 (max tBot (* 0.5 isoH)))
            msElevY  (+ msTopY (max tTop (* 0.5 isoH)) msGap (max fBot rBot (* 0.5 spanZ)))
            msIsoX   msRightX
            msIsoY   msTopY)
    )
  )

  (setq primRightX (max (+ msFrontX (max fRight tRight))
                        (+ msRightX (max rRight (* 0.5 isoW)))))

  ;; 2. Place All 1:1 Section Views Along the Exact Locked Elevation Datum (Y = msElevY)
  (setq curSecX   (+ primRightX msGap)
        secPlaced nil)
  (foreach entry secEntries
    (setq sId      (nth 0 entry)
          spec     (nth 2 entry)
          dims1to1 (nth 5 entry)
          sW       (+ (if dims1to1
                        (car dims1to1)
                        (if (= (cdr (assoc 'axis spec)) 'X) spanY spanX))
                      (* 2.0 secPad)))
    ;; Store (id x1 y1 w h) locked on msElevY
    (setq secPlaced (cons (list sId curSecX (- msElevY (* 0.5 spanZ)) sW spanZ) secPlaced))
    (setq curSecX (+ curSecX sW msGap))
  )
  (setq secPlaced (reverse secPlaced))

  ;; 3. Pack & Relax 1:1 Detail Pieces in the Non-Elevation Row Pocket via SA MaxRects + Whitespace Relaxation
  (setq detPosMap nil
        maxRightUsed (max primRightX (- curSecX msGap)))
  (if detBoxes
    (progn
      (setq pocketX1 (+ primRightX msGap)
            pocketX2 (+ pocketX1 (max (- curSecX pocketX1) (+ detTotalW (* 2.0 msGap))))
            pocketY1 (if (= projAngle 3)
                       (- msTopY (max tBot (* 0.5 isoH)))
                       (- msTopY (max tBot (* 0.5 isoH))))
            pocketY2 (+ pocketY1 (max (+ tBot tTop) isoH (* 110.0 uScale)))
            pocketBounds (list pocketX1 pocketY1 pocketX2 pocketY2)
            pocketAvail  (max 1.0 (* (- pocketX2 pocketX1) (- pocketY2 pocketY1))))
      (setq saRes (layout:sa-pack-sheet
                    detBoxes
                    (list (list pocketX1 pocketY1 (- pocketX2 pocketX1) (- pocketY2 pocketY1)))
                    msGap pocketAvail pocketBounds))
      (setq detPlaced (car saRes)
            unplaced  (cadr saRes))
      ;; Append any overflow detail boxes linearly along pocketX2 so 100% of details are placed
      (setq ux pocketX2)
      (foreach uBox unplaced
        (setq uw (cadr uBox) uh (caddr uBox) uy pocketY1)
        (setq detPlaced (append detPlaced (list (list (car uBox) ux uy uw uh (cadddr uBox)))))
        (setq ux (+ ux uw msGap))
      )
      (setq pocketX2 (max pocketX2 ux)
            pocketBounds (list pocketX1 pocketY1 pocketX2 pocketY2))
      (setq detPlaced (layout:relax-whitespace detPlaced nil pocketBounds msGap (a2d:cfg 'relax-iterations)))
      (foreach item detPlaced
        (setq maxRightUsed (max maxRightUsed (+ (nth 1 item) (nth 3 item))))
        (setq detPosMap
          (cons (cons (nth 0 item)
                      (list (+ (nth 1 item) (* 0.5 (nth 3 item)))
                            (+ (nth 2 item) (* 0.5 (nth 4 item)))))
                detPosMap))
      )
    )
  )

  ;; 4. 1D Horizontal Gauss-Seidel Corridor Relaxation on Section Views (strictly preserving Y = msElevY!)
  (setq rightBound maxRightUsed
        nSec       (length secPlaced))
  (if (and (> nSec 0) (> rightBound (- curSecX msGap)))
    (progn
      (setq iter 0)
      (while (< iter (a2d:cfg 'relax-iterations))
        (setq i 0)
        (while (< i nSec)
          (setq item (nth i secPlaced)
                prevRight (if (= i 0)
                            (+ primRightX msGap)
                            (+ (nth 1 (nth (1- i) secPlaced)) (nth 3 (nth (1- i) secPlaced)) msGap))
                nextLeft  (if (= i (1- nSec))
                            rightBound
                            (- (nth 1 (nth (1+ i) secPlaced)) msGap))
                dLeft     (max 0.0 (- (nth 1 item) prevRight))
                dRight    (max 0.0 (- nextLeft (+ (nth 1 item) (nth 3 item))))
                dx        (* 0.45 0.5 (- dRight dLeft)))
          (if (< dx (- dLeft)) (setq dx (- dLeft)))
          (if (> dx dRight)    (setq dx dRight))
          (setq secPlaced
            (util:replace-nth i
              (list (nth 0 item) (+ (nth 1 item) dx) (nth 2 item) (nth 3 item) (nth 4 item))
              secPlaced))
          (setq i (1+ i))
        )
        (setq iter (1+ iter))
      )
    )
  )

  (setq secPosMap nil
        totalMaxX maxRightUsed)
  (foreach item secPlaced
    (setq totalMaxX (max totalMaxX (+ (nth 1 item) (nth 3 item))))
    ;; Section center X is (+ x1 (* 0.5 w)), Y is STRICTLY msElevY!
    (setq secPosMap
      (cons (cons (nth 0 item)
                  (list (+ (nth 1 item) (* 0.5 (nth 3 item))) msElevY))
            secPosMap))
  )

  (setq *A2D-MS2D-NEXT-X* (+ totalMaxX (* 65.0 uScale)))

  (list
    (cons 'front-pt (list msFrontX msElevY))
    (cons 'top-pt   (list msFrontX msTopY))
    (cons 'right-pt (list msRightX msElevY))
    (cons 'iso-pt   (list msIsoX   msIsoY))
    (cons 'elev-y   msElevY)
    (cons 'sec-map  secPosMap)
    (cons 'det-map  detPosMap)
  )
)

;; Collision-Free Post-Relaxation Elevation Alignment Snap for <Block>_2D_VP Sheets:
;; Checks each SECTION box's collision-free vertical corridor [y1 - dDown, y1 + dUp].
;;   - On Sheet 1 (when targetElevY is provided and secScale == sheetScale), snaps section
;;     elevation center iy to targetElevY if within its collision-free corridor.
;;   - Across multiple sections on the same horizontal row of a sheet, snaps their iy
;;     centers to their shared feasible elevation corridor intersection.
;; Guarantees 0% overlap and 100% identical sheet count & pagination as <Block>_2D!
(defun layout:align-packed-section-elevations (placed fixedObs bounds minGap labelH
                                               targetElevY sheetScale /
                                               cur bx1 by1 bx2 by2 n i item payload
                                               x1 y1 w h x2 y2 geomH iy dDown dUp
                                               j other jx1 jy1 jx2 jy2 obs ox1 oy1 ox2 oy2
                                               iyMin iyMax k otherK ky1 kh kGeomH kIy dy)
  (if (null placed)
    nil
    (progn
      (setq cur placed
            bx1 (nth 0 bounds) by1 (nth 1 bounds)
            bx2 (nth 2 bounds) by2 (nth 3 bounds)
            n   (length cur)
            i   0)
      (while (< i n)
        (setq item    (nth i cur)
              payload (nth 5 item))
        (if (= (car payload) 'SECTION)
          (progn
            (setq x1    (nth 1 item) y1 (nth 2 item)
                  w     (nth 3 item) h  (nth 4 item)
                  x2    (+ x1 w)     y2 (+ y1 h)
                  geomH (- h labelH 6.0)
                  iy    (+ y1 labelH 3.0 (* 0.5 geomH))
                  dDown (- y1 by1)
                  dUp   (- by2 y2)
                  j     0)
            (while (< j n)
              (if (/= j i)
                (progn
                  (setq other (nth j cur)
                        jx1 (nth 1 other) jy1 (nth 2 other)
                        jx2 (+ jx1 (nth 3 other)) jy2 (+ jy1 (nth 4 other)))
                  (if (and (< x1 (+ jx2 minGap -1e-4)) (> x2 (- jx1 minGap -1e-4)))
                    (progn
                      (if (<= jy2 (+ y1 1e-3)) (setq dDown (min dDown (- y1 (+ jy2 minGap)))))
                      (if (>= jy1 (- y2 1e-3)) (setq dUp   (min dUp   (- (- jy1 minGap) y2))))
                    )
                  )
                )
              )
              (setq j (1+ j))
            )
            (foreach obs fixedObs
              (setq ox1 (nth 0 obs) oy1 (nth 1 obs)
                    ox2 (+ ox1 (nth 2 obs)) oy2 (+ oy1 (nth 3 obs)))
              (if (and (< x1 (- ox2 1e-4)) (> x2 (+ ox1 1e-4)))
                (progn
                  (if (<= oy2 (+ y1 1e-3)) (setq dDown (min dDown (- y1 oy2))))
                  (if (>= oy1 (- y2 1e-3)) (setq dUp   (min dUp   (- oy1 y2))))
                )
              )
            )
            (setq dDown (max 0.0 dDown)
                  dUp   (max 0.0 dUp)
                  iyMin (- iy dDown)
                  iyMax (+ iy dUp))

            (cond
              ;; Priority 1: Snap directly to Primary Front/Right elevation line if feasible
              ((and targetElevY
                    (<= (abs (- (caddr payload) sheetScale)) 1e-4)
                    (>= targetElevY iyMin)
                    (<= targetElevY iyMax))
                (setq dy (- targetElevY iy)
                      cur (util:replace-nth i (list (nth 0 item) x1 (+ y1 dy) w h payload) cur))
              )
              ;; Priority 2: Align with sibling section view in the same horizontal band
              (T
                (setq k 0)
                (while (< k i)
                  (setq otherK (nth k cur))
                  (if (= (car (nth 5 otherK)) 'SECTION)
                    (progn
                      (setq ky1    (nth 2 otherK)
                            kh     (nth 4 otherK)
                            kGeomH (- kh labelH 6.0)
                            kIy    (+ ky1 labelH 3.0 (* 0.5 kGeomH)))
                      (if (and (>= kIy iyMin) (<= kIy iyMax))
                        (setq dy  (- kIy iy)
                              cur (util:replace-nth i (list (nth 0 item) x1 (+ y1 dy) w h payload) cur)
                              k   i)
                      )
                    )
                  )
                  (setq k (1+ k))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
      cur
    )
  )
)

;; Render a list of packed & elevation-aligned Section & Detail items on <Block>_2D_VP
;; (or <Block>_2D_VP_2...) using individual locked Paper Space Viewports (MVIEWs)
;; pointing to the 1:1 Model Space views, plus Paper Space labels, cutlines & callouts.
(defun a2d:render-vp-packed-items (parentVpSpace targetVpSpace targetLayName
                                   packedItems labelH
                                   frontPt topPt fW fH tW tH
                                   center3d baseScale spanX spanY spanZ
                                   secPosMap detMetaMap sheetIdx /
                                   sheetNote item id bx by bw bh payload geomW geomH
                                   ix iy lx ly secSpec secScale secScaleStr msSecPt
                                   auxEntry dims1to1 secW1to1 vpW vpH
                                   detSpec detMeta msDetPt srcRad dstRad mag vpScale
                                   u v srcC circ callAng callPt callTxt)
  (setq sheetNote (if (> sheetIdx 1) (strcat "SH." (itoa sheetIdx)) ""))
  (setvar "CTAB" targetLayName)
  (command "_.PSPACE")

  (foreach item packedItems
    (setq id      (nth 0 item)
          bx      (nth 1 item)
          by      (nth 2 item)
          bw      (nth 3 item)
          bh      (nth 4 item)
          payload (nth 5 item)
          geomW   (- bw 10.0)
          geomH   (- bh labelH 6.0)
          ix      (+ bx (* 0.5 bw))
          iy      (+ by labelH 3.0 (* 0.5 geomH))
          lx      (+ bx 3.0)
          ly      (+ by 3.0))
    (cond
      ((= (car payload) 'SECTION)
        (setq secSpec     (cadr payload)
              secScale    (caddr payload)
              secScaleStr (math:scale-to-str secScale)
              msSecPt     (cdr (assoc id secPosMap))
              auxEntry    (assoc id *A2D-AUX-1TO1-MAP*)
              dims1to1    (if auxEntry (nth 5 auxEntry) nil)
              secW1to1    (if dims1to1
                            (car dims1to1)
                            (if (= (cdr (assoc 'axis secSpec)) 'X) spanY spanX))
              vpW         (min (- bw 2.0) (+ (* secScale secW1to1) 8.0))
              vpH         (min (+ geomH 4.0) (+ (* secScale spanZ) 8.0)))
        (if msSecPt
          (native:create-2d-mview targetVpSpace
            (car msSecPt) (cadr msSecPt) ix iy vpW vpH secScale)
        )
        (draft:add-text targetVpSpace
          (strcat "SECTION " (cdr (assoc 'label secSpec)) "-" (cdr (assoc 'label secSpec))
                  "  (SCALE " secScaleStr ")")
          (list lx ly) 2.9 "A2D-ANNO")
        ;; Draw ISO Cutting Plane Line + Viewing Arrows on Parent View (Sheet 1 of _2D_VP)
        (if (= (cdr (assoc 'axis secSpec)) 'X)
          (draft:draw-cut-line parentVpSpace frontPt fW fH secSpec center3d baseScale)
          (draft:draw-cut-line parentVpSpace topPt   tW tH secSpec center3d baseScale)
        )
      )
      ((= (car payload) 'DETAIL)
        (setq detSpec (cadr payload)
              detMeta (cdr (assoc id detMetaMap)))
        (if detMeta
          (progn
            (setq msDetPt (cdr (assoc 'ms-ctr   detMeta))
                  srcRad  (cdr (assoc 'src-rad  detMeta))
                  dstRad  (cdr (assoc 'dst-rad  detMeta))
                  mag     (cdr (assoc 'mag      detMeta))
                  vpScale (cdr (assoc 'vp-scale detMeta))
                  u       (cdr (assoc 'u detSpec))
                  v       (cdr (assoc 'v detSpec))
                  srcC    (list (+ (car frontPt)  (* baseScale (- u (car center3d))))
                                (+ (cadr frontPt) (* baseScale (- v (caddr center3d))))))
            ;; Dedicated small Paper Space Viewport zoomed to the 1:1 Detail piece at magnified scale
            (native:create-2d-mview targetVpSpace
              (car msDetPt) (cadr msDetPt) ix iy (* 2.02 dstRad) (* 2.02 dstRad) vpScale)
            ;; Dashed circular boundary on magnified detail viewport & parent callout on Sheet 1
            (setq circ (vla-AddCircle targetVpSpace (vlax-3d-point ix iy 0.0) dstRad))
            (vla-put-Layer circ "A2D-DETAIL")
            (setq circ (vla-AddCircle parentVpSpace (vlax-3d-point (car srcC) (cadr srcC) 0.0) srcRad))
            (vla-put-Layer circ "A2D-DETAIL")
            (setq callAng (atan (- (cadr frontPt) (cadr srcC)) (- (car frontPt) (car srcC)))
                  callPt  (list (+ (car srcC)  (* (+ srcRad 2.2) (cos callAng)))
                                (+ (cadr srcC) (* (+ srcRad 2.2) (sin callAng))))
                  callTxt (strcat "DET " (cdr (assoc 'label detSpec))
                                  (if (and sheetNote (/= sheetNote "")) (strcat " (" sheetNote ")") "")))
            (draft:add-text parentVpSpace callTxt callPt 2.6 "A2D-ANNO")
            (draft:add-text targetVpSpace
              (strcat "DETAIL " (cdr (assoc 'label detSpec))
                      "  (SCALE " (math:scale-to-str vpScale) ")")
              (list lx ly) 2.9 "A2D-ANNO")
          )
        )
      )
    )
  )
)

;; Create a primary view Paper Space Viewport on <Block>_2D_VP with asymmetric dimension
;; padding so the viewport encloses both the 1:1 geometry and its 1:1 Model Space dimensions
;; while keeping the view's projection origin locked at exact Paper Space point psPt!
(defun a2d:create-padded-primary-mview (pspace msPt psPt geomW geomH
                                        padL padR padB padT sc /
                                        dxPs dyPs vpW vpH vpPsCx vpPsCy vpMsCx vpMsCy)
  (setq dxPs   (* 0.5 (- padR padL))
        dyPs   (* 0.5 (- padT padB))
        vpW    (+ geomW padL padR)
        vpH    (+ geomH padB padT)
        vpPsCx (+ (car psPt) dxPs)
        vpPsCy (+ (cadr psPt) dyPs)
        vpMsCx (+ (car msPt)  (/ dxPs (max 1e-6 sc)))
        vpMsCy (+ (cadr msPt) (/ dyPs (max 1e-6 sc))))
  (native:create-2d-mview pspace vpMsCx vpMsCy vpPsCx vpPsCy vpW vpH sc)
)

;; Build the complete 1:1 Actual-Size Model Space 2D Arrangement (with 1:1 dimensions)
;; AND the exact-replica Viewport-Based 2D Layouts (<Base>_2D_VP, <Base>_2D_VP_2, ...)
(defun a2d:build-ms-and-vp-layouts (doc mspace baseName blkHandle
                                    msFront1to1 msTop1to1 msRight1to1 msIso1to1
                                    minP maxP center3d spanX spanY spanZ isoW isoH
                                    features shapeStats sections details
                                    cylFront cylTop datX datY datZ
                                    sheetScale scaleStr isoScale projAngle
                                    sw sh ml mo tbw tbh
                                    primX0 primY0 pBlk
                                    frontPt topPt rightPt isoPt
                                    fW fH tW tH rW rH col1W col2W row1H row2H
                                    page1Items extraPages sheetFills labelH total2dSheets /
                                    msPlan msFrontPt msTopPt msRightPt msIsoPt
                                    secPosMap detPosMap frontMSBlks detMetaMap
                                    entry id kind secSpec secScale secEnts msSecPt
                                    detSpec baseSc maxDia msDetPt detMeta
                                    layVpName layVpObj layVpBlk vpCreated
                                    ix1 iy1 ix2 iy2 tbx1 tby2 bounds tbObs primObs s1FixedObs gap
                                    vpPage1Items pageIdx contVpName contVpObj contVpBlk
                                    pageItems vpPageItems pageFill)
  ;; 1. Clean up any previous run's 1:1 Model Space 2D entities for this block handle
  (ms2d:cleanup-block-entities blkHandle)

  ;; 2. Compute Elevation-Aligned 1:1 Model Space Whitespace Layout
  (setq msPlan    (ms2d:compute-elev-aligned-layout
                    spanX spanY spanZ isoW isoH *A2D-AUX-1TO1-MAP*
                    sheetScale projAngle minP
                    (if *A2D-GLOBAL-MIN3D-Y* *A2D-GLOBAL-MIN3D-Y* (cadr minP)))
        msFrontPt (cdr (assoc 'front-pt msPlan))
        msTopPt   (cdr (assoc 'top-pt   msPlan))
        msRightPt (cdr (assoc 'right-pt msPlan))
        msIsoPt   (cdr (assoc 'iso-pt   msPlan))
        secPosMap (cdr (assoc 'sec-map  msPlan))
        detPosMap (cdr (assoc 'det-map  msPlan)))

  ;; 3. Build Separate 1:1 Circularly-XCLIPped Detail Cutout Pieces in Model Space
  ;;    (before moving msFront1to1 away from origin or attaching dimensions to it)
  (setq frontMSBlks
    (vl-remove-if-not
      (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
      msFront1to1))
  (setq detMetaMap nil)
  (foreach entry (reverse *A2D-AUX-1TO1-MAP*)
    (setq id   (nth 0 entry)
          kind (nth 1 entry))
    (if (= kind 'DETAIL)
      (progn
        (setq detSpec (nth 2 entry)
              baseSc  (nth 3 entry)
              maxDia  (nth 4 entry)
              msDetPt (cdr (assoc id detPosMap)))
        (if msDetPt
          (progn
            (setq detMeta (ms2d:create-1to1-detail-piece
                            frontMSBlks center3d baseSc detSpec maxDia msDetPt blkHandle))
            (setq detMetaMap (cons (cons id detMeta) detMetaMap))
          )
        )
      )
    )
  )

  ;; 4. Place 1:1 Primary Views & 1:1 Section Views at their Elevation-Aligned Model Space Coordinates
  (ms2d:place-1to1-view mspace msFront1to1 msFrontPt sheetScale blkHandle)
  (ms2d:place-1to1-view mspace msTop1to1   msTopPt   sheetScale blkHandle)
  (ms2d:place-1to1-view mspace msRight1to1 msRightPt sheetScale blkHandle)
  (ms2d:place-1to1-view mspace msIso1to1   msIsoPt   isoScale   blkHandle)

  (foreach entry (reverse *A2D-AUX-1TO1-MAP*)
    (setq id   (nth 0 entry)
          kind (nth 1 entry))
    (if (= kind 'SECTION)
      (progn
        (setq secScale (nth 3 entry)
              secEnts  (nth 4 entry)
              msSecPt  (cdr (assoc id secPosMap)))
        (if msSecPt
          (ms2d:place-1to1-view mspace secEnts msSecPt secScale blkHandle)
        )
      )
    )
  )

  ;; 5. Generate 1:1 Model Space Clustered Chain/Overall & Cylindrical Auto-Dimensions
  (setvar "CTAB" "Model")
  (dim:configure-style-ms sheetScale)
  (if (= projAngle 3)
    (progn
      (dim:annotate-axis-ms mspace datX (car center3d)   msFrontPt spanX spanZ sheetScale 'HORIZ 'BOTTOM blkHandle)
      (dim:annotate-axis-ms mspace datZ (caddr center3d) msFrontPt spanX spanZ sheetScale 'VERT  'LEFT   blkHandle)
      (dim:annotate-axis-ms mspace datY (cadr center3d)  msTopPt   spanX spanY sheetScale 'VERT  'LEFT   blkHandle)
      (dim:annotate-axis-ms mspace (list (car datY) (last datY)) (cadr center3d) msRightPt spanY spanZ sheetScale 'HORIZ 'BOTTOM blkHandle)
    )
    (progn
      (dim:annotate-axis-ms mspace datX (car center3d)   msTopPt   spanX spanY sheetScale 'HORIZ 'BOTTOM blkHandle)
      (dim:annotate-axis-ms mspace datZ (caddr center3d) msRightPt spanY spanZ sheetScale 'VERT  'LEFT   blkHandle)
      (dim:annotate-axis-ms mspace datY (cadr center3d)  msTopPt   spanX spanY sheetScale 'VERT  'RIGHT  blkHandle)
      (dim:annotate-axis-ms mspace (list (car datX) (last datX)) (car center3d) msFrontPt spanX spanZ sheetScale 'HORIZ 'TOP blkHandle)
    )
  )
  (dim:annotate-cylinders-ms mspace cylFront (car center3d) (caddr center3d) msFrontPt sheetScale blkHandle)
  (dim:annotate-cylinders-ms mspace cylTop   (car center3d) (cadr center3d)  msTopPt   sheetScale blkHandle)

  ;; 6. Create Replicated Viewport-Based 2D Layouts (<Base>_2D_VP + <Base>_2D_VP_2...)
  ;;    with the EXACT same sheet count as <Base>_2D!
  (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
  (setq layVpName (strcat baseName "_2D_VP")
        layVpObj  (sheet:create-layout doc layVpName blkHandle)
        layVpBlk  (vla-get-Block layVpObj)
        vpCreated (list layVpName))

  (sheet:draw-iso-frame
    layVpBlk baseName
    (if (> total2dSheets 1)
      (strcat "2D VP PROJECTION (1/" (itoa total2dSheets) ")")
      "2D VP ENGINEERING PROJECTION")
    scaleStr shapeStats (length features) (length sections) (length details)
    (car sheetFills))
  (command "_.PSPACE")
  (command "_.ZOOM" "_Extents")

  ;; Create individual locked Paper Space Viewports for Front, Top, Right & Isometric
  (if (= projAngle 3)
    (progn
      (a2d:create-padded-primary-mview layVpBlk msFrontPt frontPt fW fH 33.0 6.0 31.0 6.0 sheetScale)
      (a2d:create-padded-primary-mview layVpBlk msTopPt   topPt   tW tH 33.0 6.0 6.0  6.0 sheetScale)
      (a2d:create-padded-primary-mview layVpBlk msRightPt rightPt rW rH 6.0  6.0 22.0 6.0 sheetScale)
    )
    (progn
      (a2d:create-padded-primary-mview layVpBlk msFrontPt frontPt fW fH 6.0  6.0  6.0  22.0 sheetScale)
      (a2d:create-padded-primary-mview layVpBlk msTopPt   topPt   tW tH 6.0  33.0 31.0 6.0  sheetScale)
      (a2d:create-padded-primary-mview layVpBlk msRightPt rightPt rW rH 33.0 6.0  6.0  6.0  sheetScale)
    )
  )
  (native:create-2d-mview layVpBlk
    (car msIsoPt) (cadr msIsoPt)
    (car isoPt)   (cadr isoPt)
    (min col2W (+ (* isoScale isoW) 6.0))
    (min row2H (+ (* isoScale isoH) 6.0))
    isoScale)

  ;; Draw Paper Space View Labels on <Base>_2D_VP
  (draft:add-text layVpBlk (strcat "FRONT VIEW (" scaleStr ")")
    (list (- (car frontPt) (* 0.5 col1W))
          (- (cadr frontPt) (* 0.5 row1H) (if (= projAngle 3) 34.5 11.5)))
    3.0 "A2D-ANNO")
  (draft:add-text layVpBlk (strcat "TOP VIEW (" scaleStr ")")
    (list (- (car topPt) (* 0.5 col1W))
          (- (cadr topPt) (* 0.5 row2H) (if (= projAngle 3) 11.5 34.5)))
    3.0 "A2D-ANNO")
  (draft:add-text layVpBlk (strcat "RIGHT VIEW (" scaleStr ")")
    (list (- (car rightPt) (* 0.5 col2W))
          (- (cadr rightPt) (* 0.5 row1H) (if (= projAngle 3) 34.5 11.5)))
    3.0 "A2D-ANNO")
  (draft:add-text layVpBlk "ISOMETRIC VIEW"
    (list (- (car isoPt) (* 0.5 col2W))
          (- (cadr isoPt) (* 0.5 row2H) 11.5))
    3.0 "A2D-ANNO")

  ;; Compute sheet bounds & obstacles for collision-free section elevation alignment on _2D_VP
  (setq ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo)
        tbx1 (- ix2 tbw) tby2 (+ iy1 tbh)
        bounds     (list (+ ix1 8.0) (+ iy1 8.0) (- ix2 8.0) (- iy2 8.0))
        tbObs      (list (- tbx1 8.0) iy1 (+ tbw 18.0) (+ tbh 16.0))
        primObs    (list (- primX0 4.0) (- primY0 4.0)
                         (+ (cdr (assoc 'totalW pBlk)) 12.0)
                         (+ (cdr (assoc 'totalH pBlk)) 12.0))
        s1FixedObs (list tbObs primObs)
        gap        (a2d:cfg 'pack-gap-mm))

  ;; Render Sheet 1 Auxiliary Viewports on <Base>_2D_VP
  (if page1Items
    (progn
      (setq vpPage1Items
        (layout:align-packed-section-elevations
          page1Items s1FixedObs bounds gap labelH (cadr frontPt) sheetScale))
      (a2d:render-vp-packed-items
        layVpBlk layVpBlk layVpName
        vpPage1Items labelH
        frontPt topPt fW fH tW tH
        center3d sheetScale spanX spanY spanZ
        secPosMap detMetaMap 1)
    )
  )
  (command "_.ZOOM" "_Extents")

  ;; Render Continuation Viewport Layouts (<Base>_2D_VP_2, <Base>_2D_VP_3, ...)
  (setq pageIdx 2)
  (foreach pageItems extraPages
    (setq contVpName (strcat baseName "_2D_VP_" (itoa pageIdx))
          pageFill   (nth (1- pageIdx) sheetFills))
    (princ (strcat "\n      -> Creating viewport-based continuation layout [" contVpName
                   "] (Fill " (rtos (* 100.0 pageFill) 2 1) "%)..."))
    (setq contVpObj (sheet:create-layout doc contVpName blkHandle)
          contVpBlk (vla-get-Block contVpObj)
          vpCreated (append vpCreated (list contVpName)))
    (sheet:draw-iso-frame
      contVpBlk baseName
      (strcat "2D VP SECTIONS & DETAILS (" (itoa pageIdx) "/" (itoa total2dSheets) ")")
      "AS NOTED" shapeStats (length features) (length sections) (length details)
      pageFill)
    (command "_.PSPACE")
    (command "_.ZOOM" "_Extents")

    (setq vpPageItems
      (layout:align-packed-section-elevations
        pageItems (list tbObs) bounds gap labelH nil sheetScale))
    (a2d:render-vp-packed-items
      layVpBlk contVpBlk contVpName
      vpPageItems labelH
      frontPt topPt fW fH tW tH
      center3d sheetScale spanX spanY spanZ
      secPosMap detMetaMap pageIdx)
    (command "_.ZOOM" "_Extents")
    (setq pageIdx (1+ pageIdx))
  )

  vpCreated
)

;; Process a single 3D STEP Block Reference into scientifically balanced, high-fill,
;; non-overlapping 2D (+ continuation), 1:1 Model Space + 2D_VP (+ continuation), and 3D layouts
(defun a2d:process-single-block (doc mspace blkVla scratchLay usedBases /
                                 rawName blkHandle baseName lay2dName lay3dName
                                 decomp allTemp solids others solidSS featData features totalVol
                                 asmBB minP maxP center3d spanX spanY spanZ asmSpan
                                 shapeStats sections details cylFront cylTop
                                 sw sh ml mo tbw tbh projAngle
                                 optPlan sheetScale scaleStr pBlk primX0 primY0
                                 padL padB gapX gapY col1W col2W row1H row2H
                                 fW fH tW tH rW rH viewX0 viewY0
                                 frontPt topPt rightPt isoPt
                                 page1Items extraPages sheetFills labelH total2dSheets
                                 lay2dObj lay2dBlk lay3dObj lay3dBlk
                                 msFront msTop msRight msIso
                                 msFront1to1 msTop1to1 msRight1to1 msIso1to1
                                 psFront isoDims isoW isoH isoScale
                                 pageIdx contLayName contLayObj contLayBlk pageItems pageFill
                                 datX datY datZ vpLayouts
                                 heroDir rearDir top3dDir xrayDir ux1 uy1 ux2 uy2 vpGap vpW vpH
                                 sLay createdLayouts)
  (setq rawName   (vla-get-EffectiveName blkVla)
        blkHandle (vla-get-Handle blkVla)
        *A2D-AUX-1TO1-MAP* nil)

  ;; 1. Decompose Cloned STEP Block (Original stays untouched)
  (princ (strcat "\n[1/9] Decomposing STEP assembly [" rawName "] & extracting ACIS features..."))
  (setq decomp          (geom:clone-and-explode-step blkVla (a2d:cfg 'max-explode-depth))
        allTemp         (car decomp)
        *A2D-TEMP-ENTS* allTemp
        solids          (cadr decomp)
        others          (caddr decomp))

  (if (null allTemp)
    (progn
      (princ (strcat "\nSkipping [" rawName "] - contains no projectable geometry."))
      nil
    )
    (progn
      (setq featData (geom:extract-step-features allTemp)
            features (car featData)
            totalVol (cadr featData)
            asmBB    (geom:group-bbox allTemp))

      (if (or (null asmBB)
              (and (null solids)
                   (< (- (caddr (cadr asmBB)) (caddr (car asmBB))) 1e-4)))
        (progn
          (foreach obj allTemp (vl-catch-all-apply 'vla-Delete (list obj)))
          (princ (strcat "\nSkipping [" rawName "] - flat 2D block with no 3D solids."))
          nil
        )
        (progn
          (setq baseName  (sheet:resolve-unique-base doc rawName blkHandle usedBases)
                lay2dName (strcat baseName "_2D")
                lay3dName (strcat baseName "_3D"))
          (sheet:cleanup-old-continuations doc baseName blkHandle)

          (setq solidSS (ssadd))
          (foreach s solids (ssadd (vlax-vla-object->ename s) solidSS))

          (setq minP     (car asmBB)
                maxP     (cadr asmBB)
                center3d (v* (v+ minP maxP) 0.5)
                spanX    (max 1e-4 (- (car maxP) (car minP)))
                spanY    (max 1e-4 (- (cadr maxP) (cadr minP)))
                spanZ    (max 1e-4 (- (caddr maxP) (caddr minP)))
                asmSpan  (max spanX spanY spanZ))

          ;; 2. Mathematical Engines
          (princ "\n[2/9] Running Jacobi 3x3 PCA, Voxel Entropy & Cylinder Detection...")
          (setq shapeStats (algo:analyze-shape features totalVol minP maxP)
                cylFront   (algo:detect-cylinders features 'XZ asmSpan)
                cylTop     (algo:detect-cylinders features 'XY asmSpan))

          (princ "\n[3/9] Running Silverman KDE + Occlusion Sections & Spatial-Hash DBSCAN Details...")
          (setq sections (algo:detect-sections features minP maxP)
                details  (algo:detect-details  features minP maxP))

          ;; 3. Scientific Global Multi-Sheet Fill Optimization (L-Shaped MaxRects + SA + Elastic + Relaxation)
          (princ "\n[4/9] Optimizing sheet fill (L-Shaped MaxRects + Simulated Annealing + Whitespace Relaxation)...")
          (setq sw        (a2d:cfg 'sheet-w)      sh  (a2d:cfg 'sheet-h)
                ml        (a2d:cfg 'margin-left)  mo  (a2d:cfg 'margin-other)
                tbw       (a2d:cfg 'tb-w)         tbh (a2d:cfg 'tb-h)
                projAngle (a2d:cfg 'proj-angle))

          (setq optPlan       (layout:optimize-all-sheets
                                spanX spanY spanZ sections details sw sh ml mo tbw tbh projAngle)
                sheetScale    (cdr (assoc 'scale optPlan))
                scaleStr      (math:scale-to-str sheetScale)
                pBlk          (cdr (assoc 'primary optPlan))
                primX0        (cdr (assoc 'prim-x0 optPlan))
                primY0        (cdr (assoc 'prim-y0 optPlan))
                page1Items    (cdr (assoc 'page1-items optPlan))
                extraPages    (cdr (assoc 'extra-pages optPlan))
                sheetFills    (cdr (assoc 'sheet-fills optPlan))
                labelH        (cdr (assoc 'label-h optPlan))
                total2dSheets (1+ (length extraPages)))

          (setq fW    (cdr (assoc 'fW pBlk))    fH    (cdr (assoc 'fH pBlk))
                tW    (cdr (assoc 'tW pBlk))    tH    (cdr (assoc 'tH pBlk))
                rW    (cdr (assoc 'rW pBlk))    rH    (cdr (assoc 'rH pBlk))
                col1W (cdr (assoc 'col1W pBlk)) col2W (cdr (assoc 'col2W pBlk))
                row1H (cdr (assoc 'row1H pBlk)) row2H (cdr (assoc 'row2H pBlk))
                padL  (cdr (assoc 'padL pBlk))  padB  (cdr (assoc 'padB pBlk))
                gapX  (cdr (assoc 'gapX pBlk))  gapY  (cdr (assoc 'gapY pBlk))
                viewX0 (+ primX0 padL)
                viewY0 (+ primY0 padB))

          (if (= projAngle 3)
            (setq frontPt (list (+ viewX0 (* 0.5 col1W)) (+ viewY0 (* 0.5 row1H)))
                  topPt   (list (+ viewX0 (* 0.5 col1W)) (+ viewY0 row1H gapY (* 0.5 row2H)))
                  rightPt (list (+ viewX0 col1W gapX (* 0.5 col2W)) (+ viewY0 (* 0.5 row1H)))
                  isoPt   (list (+ viewX0 col1W gapX (* 0.5 col2W)) (+ viewY0 row1H gapY (* 0.5 row2H))))
            (setq rightPt (list (+ viewX0 (* 0.5 col2W)) (+ viewY0 row2H gapY (* 0.5 row1H)))
                  frontPt (list (+ viewX0 col2W gapX (* 0.5 col1W)) (+ viewY0 row2H gapY (* 0.5 row1H)))
                  topPt   (list (+ viewX0 col2W gapX (* 0.5 col1W)) (+ viewY0 (* 0.5 row2H)))
                  isoPt   (list (+ viewX0 (* 0.5 col2W)) (+ viewY0 (* 0.5 row2H))))
          )

          ;; 4. Create Scratch SOLPROF Viewport & Primary Layout (<Base>_2D)
          (sheet:create-layout doc scratchLay nil)
          (command "_.PSPACE")
          (command "_.ZOOM" "_Window" '(0.0 0.0 0.0) '(200.0 200.0 0.0))
          (command "_.MVIEW" '(10.0 10.0) '(190.0 190.0))
          (command "_.MVIEW" "_ON" (entlast) "")
          (command "_.ZOOM" "_Extents")

          (setq lay2dObj (sheet:create-layout doc lay2dName blkHandle)
                lay2dBlk (vla-get-Block lay2dObj)
                createdLayouts (list lay2dName))
          (sheet:draw-iso-frame
            lay2dBlk baseName
            (if (> total2dSheets 1)
              (strcat "2D PROJECTION (1/" (itoa total2dSheets) ")")
              "2D ENGINEERING PROJECTION")
            scaleStr shapeStats (length features) (length sections) (length details)
            (car sheetFills))
          (command "_.PSPACE")
          (command "_.ZOOM" "_Extents")

          ;; 5. Project 4 Primary Views via Native SOLPROF, Clone 1:1 for Model Space, & Transfer to <Base>_2D
          (princ (strcat "\n[5/9] Projecting Front, Top, Right & Isometric views (Scale " scaleStr
                         ", Sheet 1 Fill " (rtos (* 100.0 (car sheetFills)) 2 1) "%)..."))
          (setq msFront     (native:run-solprof doc mspace scratchLay solidSS others center3d '(0.0 -1.0 0.0))
                msFront1to1 (util:clone-ent-list msFront)
                *A2D-TEMP-ENTS* (append msFront1to1 *A2D-TEMP-ENTS*))
          (setq psFront (native:place-view-in-pspace doc lay2dBlk msFront sheetScale frontPt))
          (draft:add-text lay2dBlk (strcat "FRONT VIEW (" scaleStr ")")
            (list (- (car frontPt) (* 0.5 col1W))
                  (- (cadr frontPt) (* 0.5 row1H) (if (= projAngle 3) 34.5 11.5)))
            3.0 "A2D-ANNO")

          (setq msTop     (native:run-solprof doc mspace scratchLay solidSS others center3d '(0.0 0.0 1.0))
                msTop1to1 (util:clone-ent-list msTop)
                *A2D-TEMP-ENTS* (append msTop1to1 *A2D-TEMP-ENTS*))
          (native:place-view-in-pspace doc lay2dBlk msTop sheetScale topPt)
          (draft:add-text lay2dBlk (strcat "TOP VIEW (" scaleStr ")")
            (list (- (car topPt) (* 0.5 col1W))
                  (- (cadr topPt) (* 0.5 row2H) (if (= projAngle 3) 11.5 34.5)))
            3.0 "A2D-ANNO")

          (setq msRight     (native:run-solprof doc mspace scratchLay solidSS others center3d '(1.0 0.0 0.0))
                msRight1to1 (util:clone-ent-list msRight)
                *A2D-TEMP-ENTS* (append msRight1to1 *A2D-TEMP-ENTS*))
          (native:place-view-in-pspace doc lay2dBlk msRight sheetScale rightPt)
          (draft:add-text lay2dBlk (strcat "RIGHT VIEW (" scaleStr ")")
            (list (- (car rightPt) (* 0.5 col2W))
                  (- (cadr rightPt) (* 0.5 row1H) (if (= projAngle 3) 34.5 11.5)))
            3.0 "A2D-ANNO")

          (setq msIso   (native:run-solprof doc mspace scratchLay solidSS others center3d '(1.0 -1.0 1.0))
                isoDims (geom:center-ms-ents msIso))
          (if isoDims
            (progn
              (setq isoW     (car isoDims)
                    isoH     (cadr isoDims)
                    isoScale (min sheetScale (/ (- col2W 6.0) isoW) (/ (- row2H 6.0) isoH)))
            )
            (setq isoW (* 0.72 (+ spanX spanY))
                  isoH (+ (* 0.42 (+ spanX spanY)) (* 0.82 spanZ))
                  isoScale (* 0.80 sheetScale))
          )
          (setq msIso1to1 (util:clone-ent-list msIso)
                *A2D-TEMP-ENTS* (append msIso1to1 *A2D-TEMP-ENTS*))
          (native:place-view-in-pspace doc lay2dBlk msIso isoScale isoPt)
          (draft:add-text lay2dBlk "ISOMETRIC VIEW"
            (list (- (car isoPt) (* 0.5 col2W))
                  (- (cadr isoPt) (* 0.5 row2H) 11.5))
            3.0 "A2D-ANNO")

          ;; 6. Render Sheet 1 Auxiliary Views + Elastically-Filled Continuation Layouts (<Base>_2D_2, ...)
          (princ "\n[6/9] Generating ACIS Section Cuts & Circular XCLIP Detail Cutouts...")
          (if page1Items
            (a2d:render-packed-items
              doc mspace lay2dBlk lay2dBlk lay2dName scratchLay
              page1Items labelH
              solids psFront frontPt topPt fW fH tW tH
              center3d sheetScale 1)
          )

          (setq pageIdx 2)
          (foreach pageItems extraPages
            (setq contLayName (strcat baseName "_2D_" (itoa pageIdx))
                  pageFill    (nth (1- pageIdx) sheetFills))
            (princ (strcat "\n      -> Creating elastically-filled continuation layout [" contLayName
                           "] (Fill " (rtos (* 100.0 pageFill) 2 1) "%)..."))
            (setq contLayObj (sheet:create-layout doc contLayName blkHandle)
                  contLayBlk (vla-get-Block contLayObj)
                  createdLayouts (append createdLayouts (list contLayName)))
            (sheet:draw-iso-frame
              contLayBlk baseName
              (strcat "2D SECTIONS & DETAILS (" (itoa pageIdx) "/" (itoa total2dSheets) ")")
              "AS NOTED" shapeStats (length features) (length sections) (length details)
              pageFill)
            (command "_.PSPACE")
            (command "_.ZOOM" "_Extents")

            (a2d:render-packed-items
              doc mspace lay2dBlk contLayBlk contLayName scratchLay
              pageItems labelH
              solids psFront frontPt topPt fW fH tW tH
              center3d sheetScale pageIdx)
            (command "_.ZOOM" "_Extents")
            (setq pageIdx (1+ pageIdx))
          )

          ;; Clean up temporary exploded STEP copies & scratch layout (keeping 1:1 views for Model Space)
          (foreach obj allTemp (vl-catch-all-apply 'vla-Delete (list obj)))
          (setq allTemp nil *A2D-TEMP-ENTS* nil)
          (setq sLay (sheet:find-layout scratchLay))
          (if sLay
            (progn
              (setvar "CTAB" "Model")
              (vl-catch-all-apply 'vla-Delete (list sLay))
            )
          )

          ;; 7. Algorithmic Multi-Tier Auto-Dimensioning on Primary 2D Layout (<Base>_2D)
          (princ "\n[7/9] Generating clustered Chain/Overall & Cylindrical Auto-Dimensions...")
          (setvar "CTAB" lay2dName)
          (dim:configure-style sheetScale)

          (setq datX (dim:cluster-datums features 0 (car minP)   (car maxP)   sheetScale)
                datY (dim:cluster-datums features 1 (cadr minP)  (cadr maxP)  sheetScale)
                datZ (dim:cluster-datums features 2 (caddr minP) (caddr maxP) sheetScale))

          (if (= projAngle 3)
            (progn
              (dim:annotate-axis lay2dBlk datX (car center3d)   frontPt fW fH sheetScale 'HORIZ 'BOTTOM)
              (dim:annotate-axis lay2dBlk datZ (caddr center3d) frontPt fW fH sheetScale 'VERT  'LEFT)
              (dim:annotate-axis lay2dBlk datY (cadr center3d)  topPt   tW tH sheetScale 'VERT  'LEFT)
              (dim:annotate-axis lay2dBlk (list (car datY) (last datY)) (cadr center3d) rightPt rW rH sheetScale 'HORIZ 'BOTTOM)
            )
            (progn
              (dim:annotate-axis lay2dBlk datX (car center3d)   topPt   tW tH sheetScale 'HORIZ 'BOTTOM)
              (dim:annotate-axis lay2dBlk datZ (caddr center3d) rightPt rW rH sheetScale 'VERT  'LEFT)
              (dim:annotate-axis lay2dBlk datY (cadr center3d)  topPt   tW tH sheetScale 'VERT  'RIGHT)
              (dim:annotate-axis lay2dBlk (list (car datX) (last datX)) (car center3d) frontPt fW fH sheetScale 'HORIZ 'TOP)
            )
          )
          (dim:annotate-cylinders lay2dBlk cylFront (car center3d) (caddr center3d) frontPt sheetScale)
          (dim:annotate-cylinders lay2dBlk cylTop   (car center3d) (cadr center3d)  topPt   sheetScale)
          (command "_.ZOOM" "_Extents")

          ;; 8. Build 1:1 Elevation-Aligned Model Space 2D Arrangement + Replicated Viewport Layouts (<Base>_2D_VP...)
          (princ (strcat "\n[8/9] Arranging 1:1 elevation-aligned 2D views in Model Space & creating ["
                         baseName "_2D_VP] viewport layout(s)..."))
          (setq vpLayouts
            (a2d:build-ms-and-vp-layouts
              doc mspace baseName blkHandle
              msFront1to1 msTop1to1 msRight1to1 msIso1to1
              minP maxP center3d spanX spanY spanZ isoW isoH
              features shapeStats sections details
              cylFront cylTop datX datY datZ
              sheetScale scaleStr isoScale projAngle
              sw sh ml mo tbw tbh
              primX0 primY0 pBlk
              frontPt topPt rightPt isoPt
              fW fH tW tH rW rH col1W col2W row1H row2H
              page1Items extraPages sheetFills labelH total2dSheets))
          (setq createdLayouts (append createdLayouts vpLayouts)
                *A2D-AUX-1TO1-MAP* nil)

          ;; 9. Build Multi-Angle Native 3D Presentation Layout (100% Paper Space)
          (princ (strcat "\n[9/9] Creating 3D Presentation Layout [" lay3dName "] with 4 live 3D viewports..."))
          (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
          (setq lay3dObj (sheet:create-layout doc lay3dName blkHandle)
                lay3dBlk (vla-get-Block lay3dObj)
                createdLayouts (append createdLayouts (list lay3dName)))
          (sheet:draw-iso-frame lay3dBlk baseName "3D PRESENTATION VIEWS" "AUTO FIT"
                                shapeStats (length features) (length sections) (length details)
                                0.84)
          (command "_.PSPACE")
          (command "_.ZOOM" "_Extents")

          (setq heroDir  (algo:pca-hero-vdir shapeStats)
                rearDir  (vnorm (list (- (car heroDir)) (- (cadr heroDir)) (caddr heroDir)))
                top3dDir (vnorm (list (* 0.55 (car heroDir)) (* 0.65 (cadr heroDir)) 1.35))
                xrayDir  (vnorm '(1.0 -1.35 0.72)))

          (setq ux1 (+ ml 10.0)    uy1 (+ mo tbh 12.0)
                ux2 (- sw mo 10.0) uy2 (- sh mo 10.0)
                vpGap 16.0)
          (setq vpW (* 0.5 (- (- ux2 ux1) vpGap))
                vpH (* 0.5 (- (- uy2 uy1) vpGap)))

          (native:create-3d-mview lay3dBlk center3d minP maxP
            (+ ux1 (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) vpW vpH
            heroDir '("Shaded with edges" "Shaded")
            "3D VIEW 1 - PCA OPTIMAL HERO (SHADED WITH EDGES)")

          (native:create-3d-mview lay3dBlk center3d minP maxP
            (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) vpW vpH
            rearDir '("Conceptual" "Realistic")
            "3D VIEW 2 - REVERSE ISOMETRIC (CONCEPTUAL)")

          (native:create-3d-mview lay3dBlk center3d minP maxP
            (+ ux1 (* 0.5 vpW)) (+ uy1 (* 0.5 vpH)) vpW vpH
            top3dDir '("Shaded with edges" "Shaded")
            "3D VIEW 3 - ELEVATED TRIMETRIC OVERVIEW")

          (native:create-3d-mview lay3dBlk center3d minP maxP
            (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 (* 0.5 vpH)) vpW vpH
            xrayDir '("X-Ray" "X-ray" "Wireframe")
            "3D VIEW 4 - INTERNAL CAVITY INSPECTION (X-RAY)")

          (command "_.ZOOM" "_Extents")
          (setvar "CTAB" (strcat baseName "_2D_VP"))
          (command "_.ZOOM" "_Extents")

          (list baseName createdLayouts)
        )
      )
    )
  )
)

(defun C:AUTO2DNATIVE (/ *error* doc mspace oldCmd oldOs oldLay oldTab oldXclip oldPslt
                         scratchLay ssSel i blkEnt blkVla blkList all3dBB usedBases allCreated res
                         clean-up)

  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))

  (setq oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        oldTab     (getvar "CTAB")
        oldXclip   (getvar "XCLIPFRAME")
        oldPslt    (getvar "PSLTSCALE")
        scratchLay "_A2D_SCRATCH_VP")

  (defun clean-up (/ sLay layRec lName toDel layEnt layVla obj)
    (foreach obj *A2D-TEMP-ENTS* (vl-catch-all-apply 'vla-Delete (list obj)))
    (setq *A2D-TEMP-ENTS* nil
          *A2D-AUX-1TO1-MAP* nil)
    (setq sLay (sheet:find-layout scratchLay))
    (if sLay
      (progn
        (setvar "CTAB" "Model")
        (vl-catch-all-apply 'vla-Delete (list sLay))
      )
    )
    ;; Purge empty SOLPROF PV-* and PH-* layers using native tblnext (zero vlax-for COM errors)
    (setq layRec (tblnext "LAYER" T) toDel nil)
    (while layRec
      (setq lName (cdr (assoc 2 layRec)))
      (if (and lName (wcmatch (strcase lName) "PV-*,PH-*"))
        (setq toDel (cons lName toDel))
      )
      (setq layRec (tblnext "LAYER"))
    )
    (foreach lName toDel
      (if (setq layEnt (tblobjname "LAYER" lName))
        (progn
          (setq layVla (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
          (if (and layVla (not (vl-catch-all-error-p layVla)))
            (vl-catch-all-apply 'vla-Delete (list layVla))
          )
        )
      )
    )
    (setvar "CMDECHO"    oldCmd)
    (setvar "OSMODE"     oldOs)
    (setvar "CLAYER"     oldLay)
    (setvar "XCLIPFRAME" oldXclip)
    (setvar "PSLTSCALE"  oldPslt)
    (vla-EndUndoMark doc)
  )

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[AUTO2DNATIVE Error]: " msg))
    )
    (clean-up)
    (princ)
  )

  ;; Select 1 or more 3D STEP Block References (or press Enter for all 3D blocks in Model Space)
  (princ "\nSelect imported 3D STEP Block Reference(s) [press Enter for all in Model Space]: ")
  (setq ssSel (ssget '((0 . "INSERT") (410 . "Model"))))
  (if (null ssSel)
    (setq ssSel (ssget "_X" '((0 . "INSERT") (410 . "Model"))))
  )
  (if (or (null ssSel) (= (sslength ssSel) 0))
    (progn (princ "\nNo Block References found in Model Space.") (exit))
  )

  (setq blkList nil i 0)
  (while (< i (sslength ssSel))
    (setq blkEnt (ssname ssSel i)
          blkVla (vlax-ename->vla-object blkEnt))
    (if (= (vla-get-ObjectName blkVla) "AcDbBlockReference")
      (setq blkList (cons blkVla blkList))
    )
    (setq i (1+ i))
  )
  (setq blkList (reverse blkList))

  (vla-StartUndoMark doc)
  (setvar "CMDECHO"    0)
  (setvar "OSMODE"     0)
  (setvar "XCLIPFRAME" 0)
  (setvar "PSLTSCALE"  1)
  (setvar "CTAB"       "Model")
  (draft:ensure-layers doc)

  ;; Ensure multiple 3D STEP blocks in Model Space don't physically overlap each other
  (if (> (length blkList) 1)
    (geom:separate-overlapping-blocks blkList)
  )

  ;; Compute global minimum Y across all 3D blocks so 1:1 Model Space 2D views sit cleanly below all 3D geometry
  (setq all3dBB (geom:group-bbox blkList)
        *A2D-GLOBAL-MIN3D-Y* (if all3dBB (cadr (car all3dBB)) 0.0)
        *A2D-MS2D-NEXT-X*    nil)

  (setq usedBases nil allCreated nil)
  (foreach blkVla blkList
    (setq res (a2d:process-single-block doc mspace blkVla scratchLay usedBases))
    (if res
      (setq usedBases  (cons (strcase (car res)) usedBases)
            allCreated (append allCreated (cadr res)))
    )
  )

  (clean-up)
  (if allCreated
    (princ
      (strcat "\nDone! Created " (itoa (length allCreated))
              " non-overlapping layout(s) across " (itoa (length usedBases))
              " drawing(s): ["
              (apply 'strcat
                (cons (car allCreated)
                      (mapcar (function (lambda (nm) (strcat ", " nm))) (cdr allCreated))))
              "].")
    )
    (princ "\nNo valid 3D STEP blocks were processed.")
  )
  (princ)
)

(princ "\nAuto2DProjector V3 (100% Pure Native AutoCAD) loaded. Type AUTO2DNATIVE to run.")
(princ)
