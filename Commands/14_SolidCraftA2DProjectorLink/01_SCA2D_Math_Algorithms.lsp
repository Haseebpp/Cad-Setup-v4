;;; ============================================================================
;;; 01_SCA2D_Math_Algorithms.lsp - Mathematical & Algorithmic Engine
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 2 - Core Math + 4 SolidCraft-Aware Algorithmic Upgrades
;;; Hardening:
;;;   - Native C vl-sort in scmath:sort-by (O(N log N), zero recursion stack crash!)
;;;   - Coplanar face-avoidance nudge in scalgo:detect-sections-weighted
;;;   - Immovable fixed-obstacle support ((fixed . T)) in scmath:resolve-2d-collisions
;;;   - scalgo:build-solid-features bridge for DotNet ScA2dDecomposeSolids metadata
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: VECTOR, MATRIX, BASIS & SCALE PRIMITIVES
;;; ----------------------------------------------------------------------------

(defun scmath:floor (x / fx)
  (setq fx (fix x))
  (if (and (< x 0.0) (/= x (float fx))) (1- fx) fx)
)

(defun scmath:replace-nth (idx val lst / i res item)
  (setq i 0 res nil)
  (foreach item lst
    (setq res (cons (if (= i idx) val item) res)
          i   (1+ i))
  )
  (reverse res)
)

;; Iterative O(N log N) sort backed by AutoCAD C vl-sort (zero stack overflow!)
(defun scmath:sort-by (lst keyFn desc / keyed sorted)
  (if (or (null lst) (null (cdr lst)))
    lst
    (progn
      (setq keyed
        (mapcar (function (lambda (it) (cons (apply keyFn (list it)) it))) lst))
      (setq sorted
        (vl-sort keyed
          (function
            (lambda (a b)
              (if desc (> (car a) (car b)) (< (car a) (car b)))
            )
          )))
      (mapcar 'cdr sorted)
    )
  )
)

(defun scmath:v+ (a b) (mapcar '+ a b))
(defun scmath:v- (a b) (mapcar '- a b))
(defun scmath:v* (v s) (mapcar (function (lambda (c) (* (float c) (float s)))) v))
(defun scmath:vdot (a b) (apply '+ (mapcar '* a b)))

(defun scmath:vcross (a b)
  (list (- (* (cadr a) (caddr b)) (* (caddr a) (cadr b)))
        (- (* (caddr a) (car b))  (* (car a) (caddr b)))
        (- (* (car a) (cadr b))   (* (cadr a) (car b))))
)

(defun scmath:vlen (v) (sqrt (max 0.0 (scmath:vdot v v))))

(defun scmath:vnorm (v / len)
  (setq len (scmath:vlen v))
  (if (< len 1e-12) '(0.0 0.0 1.0) (scmath:v* v (/ 1.0 len)))
)

(defun scmath:vdist2d (a b / dx dy)
  (setq dx (- (float (car a)) (float (car b)))
        dy (- (float (cadr a)) (float (cadr b))))
  (sqrt (+ (* dx dx) (* dy dy)))
)

(defun scmath:mat-get (m r c) (nth c (nth r m)))
(defun scmath:mat-set (m r c val)
  (scmath:replace-nth r (scmath:replace-nth c (float val) (nth r m)) m)
)
(defun scmath:mat-eye3 () '((1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0)))

;; Orthonormal Right-Handed View Basis (xAx yAx zAx) with det = +1
(defun scmath:view-basis (vdir / zAx xAx yAx)
  (setq zAx (scmath:vnorm vdir))
  (cond
    ((> (caddr zAx) 0.999)
     (setq xAx '(1.0 0.0 0.0) yAx '(0.0 1.0 0.0) zAx '(0.0 0.0 1.0)))
    ((< (caddr zAx) -0.999)
     (setq xAx '(1.0 0.0 0.0) yAx '(0.0 -1.0 0.0) zAx '(0.0 0.0 -1.0)))
    (T
     (setq xAx (scmath:vnorm (scmath:vcross '(0.0 0.0 1.0) zAx))
           yAx (scmath:vnorm (scmath:vcross zAx xAx))))
  )
  (list xAx yAx zAx)
)

(defun scmath:world-to-basis-tmatrix (origin basis / xAx yAx zAx tx ty tz)
  (setq xAx (car basis) yAx (cadr basis) zAx (caddr basis)
        tx  (- (scmath:vdot origin xAx))
        ty  (- (scmath:vdot origin yAx))
        tz  (- (scmath:vdot origin zAx)))
  (vlax-tmatrix
    (list
      (list (float (car xAx)) (float (cadr xAx)) (float (caddr xAx)) (float tx))
      (list (float (car yAx)) (float (cadr yAx)) (float (caddr yAx)) (float ty))
      (list (float (car zAx)) (float (cadr zAx)) (float (caddr zAx)) (float tz))
      (list 0.0 0.0 0.0 1.0)))
)

(defun scmath:project-pt-2d (pt origin basis / rel)
  (setq rel (scmath:v- pt origin))
  (list (scmath:vdot rel (car basis)) (scmath:vdot rel (cadr basis)))
)

;; Parse scale string "1:60" or "2:1" or real -> numeric ratio (paper / model)
(defun scmath:parse-scale-ratio (scaleSpec / parts a b)
  (cond
    ((and (numberp scaleSpec) (> scaleSpec 0.0)) (float scaleSpec))
    ((and (= (type scaleSpec) 'STR) (> (strlen scaleSpec) 0))
     (setq parts (sca2d:str-split (vl-string-trim " \t" scaleSpec) ":"))
     (cond
       ((= (length parts) 2)
        (setq a (atof (nth 0 parts)) b (atof (nth 1 parts)))
        (if (and (> a 0.0) (> b 0.0)) (/ a b) 1.0))
       (T
        (setq a (atof scaleSpec))
        (if (> a 0.0) a 1.0))
     )
    )
    (T 1.0)
  )
)

;; Build standardized feature records from DotNet ScA2dDecomposeSolids metadata tuples
;; Tuple: (handle compName mode opac hideCsv rgbStr origLayer minPt maxPt vol)
(defun scalgo:build-solid-features (solidMetaList / out it p1 p2 c sz vol)
  (setq out nil)
  (foreach it solidMetaList
    (if (>= (length it) 10)
      (progn
        (setq p1  (nth 7 it)
              p2  (nth 8 it)
              c   (scmath:v* (scmath:v+ p1 p2) 0.5)
              sz  (max (abs (- (car p2) (car p1)))
                       (abs (- (cadr p2) (cadr p1)))
                       (abs (- (caddr p2) (caddr p1))))
              vol (max 1.0 (float (nth 9 it)))
              out (cons (list (cons 'handle (nth 0 it))
                              (cons 'comp   (nth 1 it))
                              (cons 'mat    (nth 6 it))
                              (cons 'min    p1)
                              (cons 'max    p2)
                              (cons 'center c)
                              (cons 'size   sz)
                              (cons 'vol    vol))
                        out))
      )
    )
  )
  (reverse out)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: 3x3 CYCLIC JACOBI EIGENSOLVER & PCA HERO ORIENTATION
;;; ----------------------------------------------------------------------------

(defun scmath:jacobi-3x3 (matA / A V iter maxIter p q maxOff apq app aqq tau tVal c s
                                 r arp arq newRp newRq newPp newQq vrp vrq pairs col)
  (setq A (mapcar (function (lambda (row) (mapcar 'float row))) matA)
        V (scmath:mat-eye3)
        iter 0
        maxIter 40)

  (while (< iter maxIter)
    (setq p 0 q 1 maxOff (abs (scmath:mat-get A 0 1)))
    (if (> (abs (scmath:mat-get A 0 2)) maxOff) (setq p 0 q 2 maxOff (abs (scmath:mat-get A 0 2))))
    (if (> (abs (scmath:mat-get A 1 2)) maxOff) (setq p 1 q 2 maxOff (abs (scmath:mat-get A 1 2))))

    (if (< maxOff 1e-10)
      (setq iter maxIter)
      (progn
        (setq app (scmath:mat-get A p p)
              aqq (scmath:mat-get A q q)
              apq (scmath:mat-get A p q)
              tau (/ (- aqq app) (* 2.0 apq))
              tVal (if (>= tau 0.0)
                     (/ 1.0 (+ tau (sqrt (+ 1.0 (* tau tau)))))
                     (/ -1.0 (- (sqrt (+ 1.0 (* tau tau))) tau)))
              c   (/ 1.0 (sqrt (+ 1.0 (* tVal tVal))))
              s   (* tVal c))

        (foreach r '(0 1 2)
          (if (and (/= r p) (/= r q))
            (progn
              (setq arp (scmath:mat-get A r p)
                    arq (scmath:mat-get A r q)
                    newRp (- (* c arp) (* s arq))
                    newRq (+ (* s arp) (* c arq)))
              (setq A (scmath:mat-set A r p newRp) A (scmath:mat-set A p r newRp)
                    A (scmath:mat-set A r q newRq) A (scmath:mat-set A q r newRq))
            )
          )
        )
        (setq newPp (+ (- (* c c app) (* 2.0 s c apq)) (* s s aqq))
              newQq (+ (+ (* s s app) (* 2.0 s c apq)) (* c c aqq)))
        (setq A (scmath:mat-set A p p newPp) A (scmath:mat-set A q q newQq)
              A (scmath:mat-set A p q 0.0)   A (scmath:mat-set A q p 0.0))

        (foreach r '(0 1 2)
          (setq vrp (scmath:mat-get V r p) vrq (scmath:mat-get V r q))
          (setq V (scmath:mat-set V r p (- (* c vrp) (* s vrq)))
                V (scmath:mat-set V r q (+ (* s vrp) (* c vrq))))
        )
        (setq iter (1+ iter))
      )
    )
  )

  (setq pairs nil)
  (foreach col '(0 1 2)
    (setq pairs
      (cons (cons (max 0.0 (scmath:mat-get A col col))
                  (scmath:vnorm (list (scmath:mat-get V 0 col)
                                      (scmath:mat-get V 1 col)
                                      (scmath:mat-get V 2 col))))
            pairs))
  )
  (scmath:sort-by pairs 'car T)
)

(defun scalgo:pca-analyze (features / sumW cx cy cz f w c cxx cxy cxz cyy cyz czz dx dy dz cov eigs)
  (setq sumW 0.0 cx 0.0 cy 0.0 cz 0.0)
  (foreach f features
    (setq w (max 1e-6 (float (if (cdr (assoc 'vol f)) (cdr (assoc 'vol f)) 1.0)))
          c (cdr (assoc 'center f))
          sumW (+ sumW w)
          cx (+ cx (* w (car c)))
          cy (+ cy (* w (cadr c)))
          cz (+ cz (* w (caddr c))))
  )
  (if (<= sumW 1e-9)
    (list (cons 'mean '(0.0 0.0 0.0)) (cons 'eigs (scmath:jacobi-3x3 (scmath:mat-eye3))))
    (progn
      (setq cx (/ cx sumW) cy (/ cy sumW) cz (/ cz sumW)
            cxx 0.0 cxy 0.0 cxz 0.0 cyy 0.0 cyz 0.0 czz 0.0)
      (foreach f features
        (setq w  (max 1e-6 (float (if (cdr (assoc 'vol f)) (cdr (assoc 'vol f)) 1.0)))
              c  (cdr (assoc 'center f))
              dx (- (car c) cx) dy (- (cadr c) cy) dz (- (caddr c) cz)
              cxx (+ cxx (* w dx dx)) cxy (+ cxy (* w dx dy)) cxz (+ cxz (* w dx dz))
              cyy (+ cyy (* w dy dy)) cyz (+ cyz (* w dy dz)) czz (+ czz (* w dz dz)))
      )
      (setq cov  (list (list (/ cxx sumW) (/ cxy sumW) (/ cxz sumW))
                       (list (/ cxy sumW) (/ cyy sumW) (/ cyz sumW))
                       (list (/ cxz sumW) (/ cyz sumW) (/ czz sumW)))
            eigs (scmath:jacobi-3x3 cov))
      (list (cons 'mean (list cx cy cz)) (cons 'eigs eigs))
    )
  )
)

(defun scalgo:pca-hero-vdir (pcaRes / eigs e1 e2 e3 v)
  (setq eigs (cdr (assoc 'eigs pcaRes))
        e1   (cdr (nth 0 eigs))
        e2   (cdr (nth 1 eigs))
        e3   (cdr (nth 2 eigs))
        v    (scmath:vnorm (scmath:v+ (scmath:v+ (scmath:v* e1 0.55) (scmath:v* e2 0.65)) (scmath:v* e3 0.52))))
  (if (< (caddr v) 0.15) (setq v (scmath:vnorm (list (car v) (cadr v) 0.55))))
  v
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: BILATERAL SYMMETRY & SHANNON VOXEL ENTROPY / GCI
;;; ----------------------------------------------------------------------------

(defun scalgo:detect-symmetry (features minP maxP / midX midY tol matchX matchY total f c mx my q qc foundX foundY)
  (setq midX (* 0.5 (+ (car minP) (car maxP)))
        midY (* 0.5 (+ (cadr minP) (cadr maxP)))
        tol  (max 2.0 (* 0.05 (max (- (car maxP) (car minP)) (- (cadr maxP) (cadr minP)) 1.0)))
        matchX 0.0 matchY 0.0 total (float (max 1 (length features))))
  (foreach f features
    (setq c (cdr (assoc 'center f))
          mx (- (* 2.0 midX) (car c))
          my (- (* 2.0 midY) (cadr c))
          foundX nil foundY nil)
    (foreach q features
      (setq qc (cdr (assoc 'center q)))
      (if (and (null foundX)
               (<= (abs (- (car qc) mx)) tol)
               (<= (abs (- (cadr qc) (cadr c))) tol)
               (<= (abs (- (caddr qc) (caddr c))) tol))
        (setq foundX T)
      )
      (if (and (null foundY)
               (<= (abs (- (car qc) (car c))) tol)
               (<= (abs (- (cadr qc) my)) tol)
               (<= (abs (- (caddr qc) (caddr c))) tol))
        (setq foundY T)
      )
    )
    (if foundX (setq matchX (+ matchX 1.0)))
    (if foundY (setq matchY (+ matchY 1.0)))
  )
  (list (cons 'sym-x (/ matchX total)) (cons 'sym-y (/ matchY total)))
)

(defun scmath:shannon-voxel-entropy (features minP maxP gridN / spanX spanY spanZ bins
                                     f c ix iy iz key cell total H p)
  (setq spanX (max 1e-6 (- (car maxP) (car minP)))
        spanY (max 1e-6 (- (cadr maxP) (cadr minP)))
        spanZ (max 1e-6 (- (caddr maxP) (caddr minP)))
        bins  nil total 0.0)
  (foreach f features
    (setq c  (cdr (assoc 'center f))
          ix (min (1- gridN) (max 0 (fix (* gridN (/ (- (car c) (car minP)) spanX)))))
          iy (min (1- gridN) (max 0 (fix (* gridN (/ (- (cadr c) (cadr minP)) spanY)))))
          iz (min (1- gridN) (max 0 (fix (* gridN (/ (- (caddr c) (caddr minP)) spanZ)))))
          key (+ (* ix gridN gridN) (* iy gridN) iz)
          cell (assoc key bins))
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

(defun scalgo:compute-gci (features minP maxP gridN / H nScore gci)
  (setq H      (scmath:shannon-voxel-entropy features minP maxP (max 3 gridN))
        nScore (min 1.0 (/ (float (length features)) 32.0))
        gci    (+ (* 0.55 H) (* 0.45 nScore)))
  (list (cons 'entropy H) (cons 'count-score nScore) (cons 'gci gci))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: UPGRADE A — COMPONENT & MATERIAL-TRANSITION WEIGHTED 1D KDE
;;;            WITH COPLANAR FACE-AVOIDANCE NUDGE
;;; ----------------------------------------------------------------------------

(defun scmath:weighted-mean (vals weights / sW)
  (setq sW (apply '+ weights))
  (if (< sW 1e-12) 0.0 (/ (apply '+ (mapcar '* vals weights)) sW))
)

(defun scmath:weighted-stddev (vals weights / mu sW sVar)
  (setq mu (scmath:weighted-mean vals weights) sW (apply '+ weights))
  (if (< sW 1e-12)
    1.0
    (progn
      (setq sVar (apply '+ (mapcar (function (lambda (x w) (* w (* (- x mu) (- x mu))))) vals weights)))
      (sqrt (max 1e-12 (/ sVar sW)))
    )
  )
)

(defun scmath:kde-1d (vals weights minV maxV nSamples / n sig span bw step i u acc normW z dVal res)
  (setq n (length vals) span (max 1e-6 (- maxV minV))
        sig (scmath:weighted-stddev vals weights)
        bw  (max (* 0.04 span) (* 1.06 sig (expt (float (max 1 n)) -0.2)))
        normW (max 1e-12 (apply '+ weights))
        step (/ span (float (max 2 (1- nSamples))))
        i 0 res nil)
  (while (< i nSamples)
    (setq u (+ minV (* (float i) step)) acc 0.0)
    (mapcar
      (function (lambda (x w)
        (setq z (/ (- u x) bw)
              acc (+ acc (* (/ w normW) (exp (* -0.5 z z)))))
      ))
      vals weights)
    (setq dVal (* acc (/ span (* bw 2.50662827)))
          res  (cons (list u dVal) res)
          i    (1+ i))
  )
  (reverse res)
)

;; Nudge a cut coordinate away from any coplanar solid face boundary (prevents tangent 0-area cuts!)
(defun scalgo:nudge-off-coplanar (u features axisIdx minV maxV / eps f pMin pMax hit nudge)
  (setq eps (max 0.5 (* 0.002 (- maxV minV))) hit nil)
  (foreach f features
    (setq pMin (nth axisIdx (cdr (assoc 'min f)))
          pMax (nth axisIdx (cdr (assoc 'max f))))
    (if (or (< (abs (- u pMin)) eps) (< (abs (- u pMax)) eps))
      (setq hit T)
    )
  )
  (if hit
    (progn
      (setq nudge (max 1.5 (* 0.006 (- maxV minV))))
      (if (< (+ u nudge) (- maxV eps)) (+ u nudge) (- u nudge))
    )
    u
  )
)

;; Upgrade A: Component & Material-Transition Weighted Section Discovery
(defun scalgo:detect-sections-weighted (features axisIdx minV maxV nSamples maxPeaks /
                                        vals weights kdePts span minSep scored pt u dVal
                                        occ distinctMats f pMin pMax matName score
                                        peaks idx prev cur nxt selected cand tooClose nudgedPos)
  (if (or (null features) (<= (- maxV minV) 1e-6))
    nil
    (progn
      (setq vals    (mapcar (function (lambda (f) (float (nth axisIdx (cdr (assoc 'center f)))))) features)
            weights (mapcar (function (lambda (f) (max 1.0 (float (if (cdr (assoc 'vol f)) (cdr (assoc 'vol f)) 1.0))))) features)
            kdePts  (scmath:kde-1d vals weights minV maxV (max 16 nSamples))
            span    (- maxV minV)
            minSep  (* 0.14 span)
            scored  nil)

      (foreach pt kdePts
        (setq u (car pt) dVal (cadr pt) occ 0 distinctMats nil)
        (foreach f features
          (setq pMin (nth axisIdx (cdr (assoc 'min f)))
                pMax (nth axisIdx (cdr (assoc 'max f))))
          (if (and (<= pMin u) (>= pMax u))
            (progn
              (setq occ (1+ occ)
                    matName (if (cdr (assoc 'mat f)) (strcase (vl-princ-to-string (cdr (assoc 'mat f)))) "DEFAULT"))
              (if (not (member matName distinctMats))
                (setq distinctMats (cons matName distinctMats))
              )
            )
          )
        )
        (setq score  (+ (* 1.0 dVal) (* 0.35 (float occ)) (* 1.80 (float (length distinctMats))))
              scored (cons (list (cons 'pos u) (cons 'score score) (cons 'occ occ) (cons 'mats (length distinctMats))) scored))
      )
      (setq scored (reverse scored) peaks nil idx 1)
      (while (< idx (1- (length scored)))
        (setq prev (cdr (assoc 'score (nth (1- idx) scored)))
              cur  (cdr (assoc 'score (nth idx scored)))
              nxt  (cdr (assoc 'score (nth (1+ idx) scored))))
        (if (and (>= cur prev) (>= cur nxt) (> cur 0.0))
          (setq peaks (cons (nth idx scored) peaks))
        )
        (setq idx (1+ idx))
      )
      (setq peaks (scmath:sort-by peaks (function (lambda (x) (cdr (assoc 'score x)))) T)
            selected nil)
      (foreach cand peaks
        (if (< (length selected) (max 1 maxPeaks))
          (progn
            (setq tooClose nil)
            (foreach pt selected
              (if (< (abs (- (cdr (assoc 'pos cand)) (cdr (assoc 'pos pt)))) minSep)
                (setq tooClose T)
              )
            )
            (if (null tooClose)
              (progn
                (setq nudgedPos (scalgo:nudge-off-coplanar (cdr (assoc 'pos cand)) features axisIdx minV maxV)
                      cand      (subst (cons 'pos nudgedPos) (assoc 'pos cand) cand)
                      selected  (cons cand selected))
              )
            )
          )
        )
      )
      (reverse selected)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: O(N) SPATIAL-HASH 2D DBSCAN MICRO-FEATURE DETAIL CLUSTERING
;;; ----------------------------------------------------------------------------

(defun scmath:dbscan-2d-hashed (pts eps minPts / grid p gx gy key cell ptMap visited assigned
                                                clusters nbrs queue curIdx curPt curNbrs nIdx
                                                clusterPts grid-neighbors)
  (setq grid nil ptMap nil eps (max 1e-4 (float eps)))
  (foreach p pts
    (setq ptMap (cons (cons (car p) p) ptMap)
          gx    (scmath:floor (/ (float (cadr p)) eps))
          gy    (scmath:floor (/ (float (caddr p)) eps))
          key   (strcat (itoa gx) "," (itoa gy))
          cell  (assoc key grid))
    (if cell
      (setq grid (subst (cons key (cons p (cdr cell))) cell grid))
      (setq grid (cons (cons key (list p)) grid))
    )
  )

  (defun grid-neighbors (targetPt / tp gx gy dx dy k bkt q res)
    (setq tp (list (cadr targetPt) (caddr targetPt))
          gx (scmath:floor (/ (float (car tp)) eps))
          gy (scmath:floor (/ (float (cadr tp)) eps))
          res nil)
    (foreach dx '(-1 0 1)
      (foreach dy '(-1 0 1)
        (setq k (strcat (itoa (+ gx dx)) "," (itoa (+ gy dy)))
              bkt (cdr (assoc k grid)))
        (foreach q bkt
          (if (<= (scmath:vdist2d tp (list (cadr q) (caddr q))) eps)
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
        (setq visited (cons curIdx visited)
              nbrs    (grid-neighbors p))
        (if (>= (length nbrs) minPts)
          (progn
            (setq clusterPts (list p)
                  assigned   (cons curIdx assigned)
                  queue      (vl-remove curIdx nbrs))
            (while queue
              (setq curIdx (car queue) queue (cdr queue)
                    curPt  (cdr (assoc curIdx ptMap)))
              (if (not (member curIdx visited))
                (progn
                  (setq visited (cons curIdx visited)
                        curNbrs (grid-neighbors curPt))
                  (if (>= (length curNbrs) minPts)
                    (foreach nIdx curNbrs
                      (if (and (not (member nIdx queue)) (not (member nIdx assigned)))
                        (setq queue (append queue (list nIdx)))
                      )
                    )
                  )
                )
              )
              (if (and curPt (not (member curIdx assigned)))
                (setq assigned   (cons curIdx assigned)
                      clusterPts (cons curPt clusterPts))
              )
            )
            (setq clusters (cons (reverse clusterPts) clusters))
          )
        )
      )
    )
  )
  (reverse clusters)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6: UPGRADE B — PARENT-CHILD VIEW DEPENDENCY GRAPH (DAG)
;;; ----------------------------------------------------------------------------

(defun scmath:dag-toposort (viewRows / rowMap inDeg children row c p q ordered cur kids k deg)
  (setq rowMap nil inDeg nil children nil)
  (foreach row viewRows
    (setq c      (strcase (vl-princ-to-string (cdr (assoc 'code row))))
          rowMap (cons (cons c row) rowMap)
          inDeg  (cons (cons c 0) inDeg))
  )
  (foreach row viewRows
    (setq c (strcase (vl-princ-to-string (cdr (assoc 'code row))))
          p (strcase (vl-princ-to-string (cdr (assoc 'parent row)))))
    (if (and (/= p "-") (/= p "") (assoc p rowMap) (/= p c))
      (progn
        (setq inDeg (subst (cons c (1+ (cdr (assoc c inDeg)))) (assoc c inDeg) inDeg))
        (if (assoc p children)
          (setq children (subst (cons p (append (cdr (assoc p children)) (list c))) (assoc p children) children))
          (setq children (cons (cons p (list c)) children))
        )
      )
    )
  )
  (setq q nil)
  (foreach row viewRows
    (setq c (strcase (vl-princ-to-string (cdr (assoc 'code row)))))
    (if (= (cdr (assoc c inDeg)) 0)
      (setq q (append q (list c)))
    )
  )
  (setq ordered nil)
  (while q
    (setq cur     (car q)
          q       (cdr q)
          ordered (cons (cdr (assoc cur rowMap)) ordered)
          kids    (cdr (assoc cur children)))
    (foreach k kids
      (setq deg   (1- (cdr (assoc k inDeg)))
            inDeg (subst (cons k deg) (assoc k inDeg) inDeg))
      (if (= deg 0) (setq q (append q (list k))))
    )
  )
  (foreach row viewRows
    (if (not (member row ordered))
      (setq ordered (cons row ordered))
    )
  )
  (reverse ordered)
)

(defun scmath:dag-dirty-propagate (viewRows seedDirtyCodes / dirty changed row c p)
  (setq dirty   (mapcar 'strcase seedDirtyCodes)
        changed T)
  (while changed
    (setq changed nil)
    (foreach row viewRows
      (setq c (strcase (vl-princ-to-string (cdr (assoc 'code row))))
            p (strcase (vl-princ-to-string (cdr (assoc 'parent row)))))
      (if (and (member p dirty) (not (member c dirty)))
        (setq dirty (cons c dirty) changed T)
      )
    )
  )
  (reverse dirty)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 7: UPGRADE C — EXACT drawing.scene -> 1:1 MODEL SPACE RESOLVER (Q15)
;;; ----------------------------------------------------------------------------

(defun scmath:scene-pt-to-ms (sheetPt viewSheetCenter viewScale msViewCenter / inv)
  (setq inv (/ 1.0 (max 1e-9 (scmath:parse-scale-ratio viewScale))))
  (list (+ (float (car msViewCenter))  (* (- (float (car sheetPt))  (float (car viewSheetCenter)))  inv))
        (+ (float (cadr msViewCenter)) (* (- (float (cadr sheetPt)) (float (cadr viewSheetCenter))) inv))
        0.0)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 8: UPGRADE D — 2D ANTI-COLLISION SOLVER (WITH IMMOVABLE FIXED OBSTACLES!)
;;; ----------------------------------------------------------------------------

;; Boxes: list of ((id . str) (cx . r) (cy . r) (hw . r) (hh . r) [(fixed . T)])
;; Boxes with (fixed . T) NEVER move — movable boxes receive 100% of repulsion!
;; Returns: (list resolvedBoxes remainingMovableOverlaps iterationsUsed)
(defun scmath:resolve-2d-collisions (boxes pad maxIters /
                                     cur n iter overlaps i j bi bj fixI fixJ
                                     dx dy ox oy pushX pushY signX signY
                                     _UpdateBox)
  (defun _UpdateBox (lst idx ddx ddy / b fx)
    (setq b  (nth idx lst)
          fx (assoc 'fixed b))
    (scmath:replace-nth idx
      (append
        (list (assoc 'id b)
              (cons 'cx (+ (float (cdr (assoc 'cx b))) ddx))
              (cons 'cy (+ (float (cdr (assoc 'cy b))) ddy))
              (assoc 'hw b)
              (assoc 'hh b))
        (if fx (list fx) nil))
      lst)
  )

  (setq cur      (mapcar (function (lambda (b) b)) boxes)
        n        (length cur)
        pad      (max 0.0 (float pad))
        iter     0
        overlaps 1)

  (while (and (< iter (max 1 maxIters)) (> overlaps 0))
    (setq overlaps 0 i 0)
    (while (< i n)
      (setq j (1+ i))
      (while (< j n)
        (setq bi   (nth i cur)
              bj   (nth j cur)
              fixI (not (null (cdr (assoc 'fixed bi))))
              fixJ (not (null (cdr (assoc 'fixed bj)))))
        ;; Skip fixed-vs-fixed pairs (neither can move)
        (if (not (and fixI fixJ))
          (progn
            (setq dx (- (float (cdr (assoc 'cx bj))) (float (cdr (assoc 'cx bi))))
                  dy (- (float (cdr (assoc 'cy bj))) (float (cdr (assoc 'cy bi))))
                  ox (- (+ (float (cdr (assoc 'hw bi))) (float (cdr (assoc 'hw bj))) pad) (abs dx))
                  oy (- (+ (float (cdr (assoc 'hh bi))) (float (cdr (assoc 'hh bj))) pad) (abs dy)))
            (if (and (> ox 1e-4) (> oy 1e-4))
              (progn
                (setq overlaps (1+ overlaps))
                (if (<= oy ox)
                  (progn
                    (setq signY (if (< dy 0.0) -1.0 1.0))
                    (cond
                      (fixI (setq cur (_UpdateBox cur j 0.0 (* 1.02 (+ oy 0.1) signY))))
                      (fixJ (setq cur (_UpdateBox cur i 0.0 (* -1.02 (+ oy 0.1) signY))))
                      (T
                       (setq pushY (* 0.52 (+ oy 0.1) signY)
                             cur   (_UpdateBox cur i 0.0 (- pushY))
                             cur   (_UpdateBox cur j 0.0 pushY)))
                    )
                  )
                  (progn
                    (setq signX (if (< dx 0.0) -1.0 1.0))
                    (cond
                      (fixI (setq cur (_UpdateBox cur j (* 1.02 (+ ox 0.1) signX) 0.0)))
                      (fixJ (setq cur (_UpdateBox cur i (* -1.02 (+ ox 0.1) signX) 0.0)))
                      (T
                       (setq pushX (* 0.52 (+ ox 0.1) signX)
                             cur   (_UpdateBox cur i (- pushX) 0.0)
                             cur   (_UpdateBox cur j pushX 0.0)))
                    )
                  )
                )
              )
            )
          )
        )
        (setq j (1+ j))
      )
      (setq i (1+ i))
    )
    (if (> overlaps 0) (setq iter (1+ iter)))
  )

  ;; Final verification overlap count (excluding fixed-vs-fixed)
  (setq overlaps 0 i 0)
  (while (< i n)
    (setq j (1+ i))
    (while (< j n)
      (setq bi   (nth i cur) bj (nth j cur)
            fixI (not (null (cdr (assoc 'fixed bi))))
            fixJ (not (null (cdr (assoc 'fixed bj)))))
      (if (not (and fixI fixJ))
        (progn
          (setq dx (abs (- (float (cdr (assoc 'cx bj))) (float (cdr (assoc 'cx bi)))))
                dy (abs (- (float (cdr (assoc 'cy bj))) (float (cdr (assoc 'cy bi)))))
                ox (- (+ (float (cdr (assoc 'hw bi))) (float (cdr (assoc 'hw bj))) pad) dx)
                oy (- (+ (float (cdr (assoc 'hh bi))) (float (cdr (assoc 'hh bj))) pad) dy))
          (if (and (> ox 1e-3) (> oy 1e-3)) (setq overlaps (1+ overlaps)))
        )
      )
      (setq j (1+ j))
    )
    (setq i (1+ i))
  )

  (list cur overlaps iter)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/01_SCA2D_Math_Algorithms.lsp] Hardened Math & Algorithmic Engine loaded.")
)
(princ)
