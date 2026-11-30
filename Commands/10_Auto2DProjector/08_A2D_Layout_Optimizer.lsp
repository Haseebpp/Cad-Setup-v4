;;; ============================================================================
;;; 08_A2D_Layout_Optimizer.lsp - L-Shaped MaxRects, Simulated Annealing & 1:1 Elev Layout
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 4 - Pure-Math Sheet & MS Optimizer
;;; ============================================================================

(vl-load-com)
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

;; Build box descriptors (id boxW boxH payload) for Sections, Extra Ortho Views & Details
;; Payload stores:
;;   SECTION   -> (list 'SECTION   secSpec viewScale)
;;   ORTHO_AUX -> (list 'ORTHO_AUX ortSpec viewScale)
;;   DETAIL    -> (list 'DETAIL    detSpec baseScale)
(defun layout:make-aux-boxes (auxSpecs spanX spanY spanZ baseScale secScaleMul detScaleMul
                              labelH maxDetDia / res item id kind spec secSc rawW rawH
                              detRadMM detDia bw bh ax vk)
  (setq res nil)
  (foreach item auxSpecs
    (setq id (car item) kind (cadr item) spec (caddr item))
    (cond
      ((= kind 'SECTION)
        (setq secSc (layout:snap-eng-scale (* baseScale secScaleMul))
              ax    (cdr (assoc 'axis spec)))
        (cond
          ((= ax 'X) (setq rawW (* secSc spanY) rawH (* secSc spanZ)))
          ((= ax 'Z) (setq rawW (* secSc spanX) rawH (* secSc spanY)))
          ((= ax 'CUSTOM) (setq rawW (* secSc (max spanX spanY)) rawH (* secSc spanZ)))
          (T (setq rawW (* secSc spanX) rawH (* secSc spanZ)))
        )
        (setq bw (max 74.0 (+ (max 45.0 rawW) 10.0))
              bh (+ (max 45.0 rawH) labelH 6.0))
        (setq res (cons (list id bw bh (list 'SECTION spec secSc)) res))
      )
      ((= kind 'ORTHO_AUX)
        (setq secSc (layout:snap-eng-scale (* baseScale secScaleMul))
              vk    (strcase (cdr (assoc 'view spec))))
        (cond
          ((= vk "LEFT")   (setq rawW (* secSc spanY) rawH (* secSc spanZ)))
          ((= vk "BACK")   (setq rawW (* secSc spanX) rawH (* secSc spanZ)))
          ((= vk "BOTTOM") (setq rawW (* secSc spanX) rawH (* secSc spanY)))
          (T               (setq rawW (* secSc spanX) rawH (* secSc spanZ)))
        )
        (setq bw (max 74.0 (+ (max 45.0 rawW) 10.0))
              bh (+ (max 45.0 rawH) labelH 6.0))
        (setq res (cons (list id bw bh (list 'ORTHO_AUX spec secSc)) res))
      )
      (T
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
                                   tbObs baseFreeRects gap labelH rawSpecs id s d cand item vk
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

  ;; Build unified raw auxiliary specification list (Extra Ortho Views, Sections, Details)
  (setq rawSpecs nil id 0)
  (foreach vk (a2d:pipe-split (a2d:cfg 'views-enabled))
    (if (member (strcase vk) '("LEFT" "BACK" "BOTTOM"))
      (progn
        (setq id (1+ id))
        (setq rawSpecs (cons (list id 'ORTHO_AUX (list (cons 'view (strcase vk)) (cons 'label (strcase vk)))) rawSpecs))
      )
    )
  )
  (foreach s sections
    (setq id (1+ id))
    (setq rawSpecs (cons (list id 'SECTION s) rawSpecs))
  )
  (foreach d details
    (setq id (1+ id))
    (setq rawSpecs (cons (list id 'DETAIL d) rawSpecs))
  )
  (setq rawSpecs (reverse rawSpecs))

  ;; Gather candidate standard scales (or single locked Fixed scale)
  (setq maxWFull    usableW
        maxHFull    usableH
        maxHAboveTB (- (nth 3 bounds) (+ tby2 10.0))
        feasibleScales nil)
  (if (= (strcase (vl-princ-to-string (a2d:cfg 'scale-mode))) "FIXED")
    (progn
      (setq sc (a2d:parse-scale-str (a2d:cfg 'fixed-scale))
            pBlk (layout:compute-primary-block sc spanX spanY spanZ projAngle)
            tw   (cdr (assoc 'totalW pBlk))
            th   (cdr (assoc 'totalH pBlk))
            fitsFull (and (<= tw (- (- tbx1 10.0) (nth 0 bounds))) (<= th maxHFull)))
      (setq feasibleScales (list (list sc pBlk fitsFull)))
    )
    (progn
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
    )
  )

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
      (+ (* (a2d:cfg-or 'opt-w-waste 3.8)  (- 1.0 avgFill))
         (* (a2d:cfg-or 'opt-w-s1fill 1.6) (max 0.0 (- (a2d:cfg-or 'opt-s1fill-target 0.68) s1Fill)))
         (* (a2d:cfg-or 'opt-w-sheets 0.55) (float (1- totalSheets)))
         (* (a2d:cfg-or 'opt-w-prim 1.15)  (max 0.0 (- (a2d:cfg-or 'opt-prim-target 0.34) primFrac)))))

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
    (cons 'energy       bestEnergy)
  )
)

;; Evaluate candidate paper sizes from auto-paper-pool and select optimal paper-id
;; minimizing global sheet packing energy + legibility deficit + paper-size bloat.
(defun layout:select-optimal-paper (spanX spanY spanZ sections details projAngle /
                                    pool curPaper minSc bestPaper bestScore pid rec
                                    sw sh ml mo tbw tbh plan sc nShts fills avgFill
                                    legibPen sizePen score)
  (setq curPaper  (a2d:cfg 'paper-id)
        pool      (mapcar 'strcase (a2d:pipe-split (a2d:cfg-or 'auto-paper-pool "ISO_A3_L|ISO_A2_L|ISO_A1_L|ISO_A0_L")))
        minSc     (a2d:cfg-or 'auto-min-scale 0.02)
        bestPaper curPaper
        bestScore 1e9)
  (foreach pid pool
    (setq rec (assoc pid *A2D-PAPERS*))
    (if rec
      (progn
        (setq sw  (nth 2 rec) sh (nth 3 rec)
              ml  (nth 5 rec) mo (nth 6 rec)
              tbw (nth 7 rec) tbh (nth 8 rec)
              plan (layout:optimize-all-sheets
                     spanX spanY spanZ sections details sw sh ml mo tbw tbh projAngle)
              sc      (cdr (assoc 'scale plan))
              fills   (cdr (assoc 'sheet-fills plan))
              nShts   (1+ (length (cdr (assoc 'extra-pages plan))))
              avgFill (/ (apply '+ (if fills fills '(0.0))) (float (max 1 nShts)))
              legibPen (if (< sc minSc) (* 6.0 (/ (- minSc sc) (max 1e-6 minSc))) 0.0)
              sizePen  (* 0.12 (/ (* sw sh) 1000000.0))
              score    (+ (- 1.0 avgFill)
                          (* 0.45 (float (1- nShts)))
                          legibPen
                          sizePen))
        (if (< score bestScore)
          (setq bestScore score bestPaper pid)
        )
      )
    )
  )
  (a2d:apply-paper bestPaper)
  bestPaper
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

  ;; Partition auxiliary map into ordered Elevation Views (Sections + LEFT/BACK) and Pocket Views (Details + BOTTOM)
  (setq secEntries nil detEntries nil)
  (foreach entry (reverse auxMap)
    (setq kind (nth 1 entry)
          spec (nth 2 entry))
    (cond
      ((= kind 'SECTION)
        (setq secEntries (cons entry secEntries))
      )
      ((and (= kind 'ORTHO_AUX) (member (strcase (cdr (assoc 'view spec))) '("LEFT" "BACK")))
        (setq secEntries (cons entry secEntries))
      )
      (T
        (setq detEntries (cons entry detEntries))
      )
    )
  )
  (setq secEntries (reverse secEntries)
        detEntries (reverse detEntries))

  (setq secTotalW 0.0)
  (foreach entry secEntries
    (setq kind     (nth 1 entry)
          spec     (nth 2 entry)
          dims1to1 (nth 5 entry)
          secW     (cond
                     (dims1to1 (car dims1to1))
                     ((= kind 'ORTHO_AUX)
                      (if (= (strcase (cdr (assoc 'view spec))) "LEFT") spanY spanX))
                     ((= (cdr (assoc 'axis spec)) 'X) spanY)
                     ((= (cdr (assoc 'axis spec)) 'Z) spanX)
                     (T spanX)))
    (setq secTotalW (+ secTotalW secW (* 2.0 secPad) msGap))
  )

  (setq detBoxes nil detTotalW 0.0)
  (foreach entry detEntries
    (setq id       (nth 0 entry)
          kind     (nth 1 entry)
          spec     (nth 2 entry)
          maxDia   (nth 4 entry))
    (if (= kind 'ORTHO_AUX)
      (setq detBoxW (+ spanX (* 2.0 secPad))
            detBoxes (cons (list id detBoxW (+ spanY (* 2.0 secPad)) spec) detBoxes))
      (progn
        (setq rad      (cdr (assoc 'radius spec))
              srcRad   (max 3.5 (* sheetScale rad))
              msDetRad (/ srcRad (max 1e-6 sheetScale))
              detBoxW  (+ (* 2.0 msDetRad) (* 2.0 secPad)))
        (setq detBoxes (cons (list id detBoxW detBoxW spec) detBoxes))
      )
    )
    (setq detTotalW (+ detTotalW detBoxW msGap))
  )
  (setq detBoxes (reverse detBoxes))

  (setq primW1to1   (+ fLeft fRight msGap (max rLeft (* 0.5 isoW)) (max rRight (* 0.5 isoW)))
        msTotalWEst (+ primW1to1 (max secTotalW detTotalW) (* 2.0 msGap))
        msTotalHEst (+ fBot fTop msGap (max (+ tBot tTop) isoH (* 120.0 uScale)) msGap))

  ;; Anchor 1:1 Model Space arrangement cleanly below (-Y) all 3D geometry
  (setq msX0 (if *A2D-MS2D-NEXT-X* (max (car minP) *A2D-MS2D-NEXT-X*) (car minP))
        msY0 (- globalMin3dY
                (max (* (max 0.2 (a2d:cfg-or 'ms-model-gap-ratio 1.35)) (max spanX spanY spanZ))
                     (* 95.0 uScale))
                msTotalHEst))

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

  ;; 2. Place All 1:1 Section Views & Elevation Ortho Views Along the Exact Locked Elevation Datum (Y = msElevY)
  (setq curSecX   (+ primRightX msGap)
        secPlaced nil)
  (foreach entry secEntries
    (setq sId      (nth 0 entry)
          kind     (nth 1 entry)
          spec     (nth 2 entry)
          dims1to1 (nth 5 entry)
          sW       (+ (cond
                        (dims1to1 (car dims1to1))
                        ((= kind 'ORTHO_AUX)
                         (if (= (strcase (cdr (assoc 'view spec))) "LEFT") spanY spanX))
                        ((= (cdr (assoc 'axis spec)) 'X) spanY)
                        (T spanX))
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
            pocketY1 (- msTopY (max tBot (* 0.5 isoH)))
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

;; Collision-Free Post-Relaxation Elevation Alignment Snap for <Name>_2D_VP Sheets:
;; Checks each SECTION box's collision-free vertical corridor [y1 - dDown, y1 + dUp].
;;   - On Sheet 1 (when targetElevY is provided and secScale == sheetScale), snaps section
;;     elevation center iy to targetElevY if within its collision-free corridor.
;;   - Across multiple sections on the same horizontal row of a sheet, snaps their iy
;;     centers to their shared feasible elevation corridor intersection.
;; Guarantees 0% overlap and 100% identical sheet count & pagination as <Name>_2D!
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

(princ)
