;;; ============================================================================
;;; 01_A2D_Math_Utils.lsp - Core Utilities, TrueColor Resolver, 3D Math & KDE/DBSCAN
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 1 - Pure Math & Color Utilities
;;; ============================================================================

(vl-load-com)
;;; ----------------------------------------------------------------------------
;;; SECTION 2: UTILITIES, COLOR RESOLUTION, VECTOR MATH & JACOBI 3x3 EIGENSOLVER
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

;; Sanitize full block-name token without 18-char layout truncation:
;; Replaces spaces/tabs with "-" and invalid AutoCAD symbol characters with "_".
(defun util:sanitize-block-prefix (str / s bad ch res i prevDash)
  (setq s        (if str (vl-string-trim " \t" (vl-princ-to-string str)) "")
        bad      '("\\" "/" ":" "*" "?" "\"" "<" ">" "|" "`" ";" "=" ",")
        res      ""
        i        1
        prevDash nil)
  (while (<= i (strlen s))
    (setq ch (substr s i 1))
    (cond
      ((or (= ch " ") (= ch "\t"))
        (if (and (/= res "") (not prevDash))
          (setq res (strcat res "-") prevDash T)
        )
      )
      ((member ch bad)
        (setq res (strcat res "_") prevDash nil)
      )
      ((= ch "-")
        (if (not prevDash)
          (setq res (strcat res "-") prevDash T)
        )
      )
      (T
        (setq res (strcat res ch) prevDash nil)
      )
    )
    (setq i (1+ i))
  )
  (setq res (vl-string-trim "-_" res))
  (if (= res "") (setq res "STEP_MODEL"))
  (if (> (strlen res) 160) (substr res 1 160) res)
)

;; Preserve full sanitized input block name while mirroring any collision suffix
;; ("_2", "_3"...) that sheet:resolve-unique-base added for duplicate instances.
(defun util:resolve-unique-block-prefix (rawName baseName / fullPre san18 len pos ch digits)
  (setq fullPre (util:sanitize-block-prefix rawName)
        san18   (util:sanitize-name (if rawName rawName "STEP_MODEL")))
  (if (and baseName (/= (strcase baseName) (strcase san18)))
    (progn
      (setq len (strlen baseName) pos len digits "")
      (while (and (> pos 0)
                  (>= (ascii (setq ch (substr baseName pos 1))) 48)
                  (<= (ascii ch) 57))
        (setq digits (strcat ch digits)
              pos    (1- pos))
      )
      (if (and (> (strlen digits) 0) (> pos 0) (= (substr baseName pos 1) "_"))
        (strcat fullPre "_" digits)
        fullPre
      )
    )
    fullPre
  )
)

;; Extract clean input block name from a VLA entity list (falls back to SOLID_GROUP)
(defun util:resolve-input-block-name (entVlaList / obj nm found)
  (setq found nil)
  (foreach obj entVlaList
    (if (and (null found) (util:live-vla-p obj) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
      (progn
        (setq nm (vl-catch-all-apply 'vla-get-EffectiveName (list obj)))
        (if (or (vl-catch-all-error-p nm) (null nm) (= nm ""))
          (setq nm (vl-catch-all-apply 'vla-get-Name (list obj)))
        )
        (if (and nm (not (vl-catch-all-error-p nm)) (/= nm ""))
          (setq found nm)
        )
      )
    )
  )
  (if found found "SOLID_GROUP")
)

;; Safe check that a VLA object is valid and has not been erased
(defun util:live-vla-p (obj)
  (and obj
       (= (type obj) 'VLA-OBJECT)
       (not (vl-catch-all-error-p obj))
       (not (vlax-erased-p obj)))
)

;; Safe VLA object deletion (never calls vla-Delete on nil or already-erased objects)
(defun util:safe-delete (obj)
  (if (util:live-vla-p obj)
    (vl-catch-all-apply 'vla-Delete (list obj))
  )
)

;; Safe Variant-Safearray -> Lisp list converter
;; Prevents "ActiveX Server returned an error: Invalid index" on empty (0 . -1) safearrays
(defun util:variant-safearray->list (v / vt sa lb ub res)
  (if (and v
           (not (vl-catch-all-error-p v))
           (= (type v) 'VARIANT))
    (progn
      (setq vt (vlax-variant-type v))
      (if (>= vt 8192) ;; vlax-vbArray bit
        (progn
          (setq sa (vl-catch-all-apply 'vlax-variant-value (list v)))
          (if (and sa (not (vl-catch-all-error-p sa)))
            (progn
              (setq lb (vl-catch-all-apply 'vlax-safearray-get-l-bound (list sa 1))
                    ub (vl-catch-all-apply 'vlax-safearray-get-u-bound (list sa 1)))
              (if (and (numberp lb) (numberp ub) (>= ub lb))
                (progn
                  (setq res (vl-catch-all-apply 'vlax-safearray->list (list sa)))
                  (if (vl-catch-all-error-p res) nil res)
                )
                nil
              )
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; Check whether a Block Definition actually contains at least one entity
(defun util:block-has-ents-p (blkName / bEnt)
  (and blkName
       (setq bEnt (tblobjname "BLOCK" blkName))
       (not (null (entnext bEnt))))
)

;; Convert an AutoCAD IAcadAcCmColor object to a portable Lisp color spec:
;;   '(RGB r g b) | '(ACI idx) | 'BYBLOCK | 'BYLAYER
(defun color:from-truecolor (tc / cm aci r g b)
  (if (or (null tc) (vl-catch-all-error-p tc))
    'BYLAYER
    (progn
      (setq cm (vl-catch-all-apply 'vla-get-ColorMethod (list tc)))
      (cond
        ((vl-catch-all-error-p cm) 'BYLAYER)
        ;; acColorMethodByRGB (194) or ColorBook (197)
        ((or (= cm 194) (= cm 197))
          (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                g (vl-catch-all-apply 'vla-get-Green (list tc))
                b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
          (if (and (numberp r) (numberp g) (numberp b))
            (list 'RGB (fix r) (fix g) (fix b))
            '(ACI 7)
          )
        )
        ;; acColorMethodByACI (195)
        ((= cm 195)
          (setq aci (vl-catch-all-apply 'vla-get-ColorIndex (list tc)))
          (cond
            ((or (not (numberp aci)) (= aci 256)) 'BYLAYER)
            ((= aci 0) 'BYBLOCK)
            ((and (>= aci 1) (<= aci 255)) (list 'ACI (fix aci)))
            (T '(ACI 7))
          )
        )
        ;; acColorMethodByBlock (193)
        ((= cm 193) 'BYBLOCK)
        ;; acColorMethodByLayer (192) or other
        (T 'BYLAYER)
      )
    )
  )
)

;; Resolve a Layer's concrete color ('(RGB r g b) or '(ACI 1..255)) via pure DXF tblobjname lookup
(defun color:layer-color (doc layName / layEnt layObj tc spec aci)
  (setq spec nil)
  (if (and layName (setq layEnt (tblobjname "LAYER" layName)))
    (progn
      (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
      (if (util:live-vla-p layObj)
        (progn
          (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
          (if (and tc (not (vl-catch-all-error-p tc)))
            (progn
              (setq spec (color:from-truecolor tc))
              (vl-catch-all-apply 'vlax-release-object (list tc))
            )
          )
          (if (not (vl-consp spec))
            (progn
              (setq aci (vl-catch-all-apply 'vla-get-Color (list layObj)))
              (if (and (numberp aci) (>= aci 1) (<= aci 255))
                (setq spec (list 'ACI (fix aci)))
              )
            )
          )
        )
      )
    )
  )
  (if (vl-consp spec) spec '(ACI 7))
)

;; Resolve a VLA entity's concrete effective color ('(RGB r g b) or '(ACI 1..255)),
;; faithfully honoring ByBlock and Layer-"0" ByLayer block inheritance.
(defun color:resolve-vla (doc vlaObj parentColor parentLayerColor /
                          tc spec layName res)
  (if (not (util:live-vla-p vlaObj))
    '(ACI 7)
    (progn
      (setq layName (vl-catch-all-apply 'vla-get-Layer (list vlaObj)))
      (if (or (vl-catch-all-error-p layName) (null layName)) (setq layName "0"))
      (setq tc   (vl-catch-all-apply 'vla-get-TrueColor (list vlaObj))
            spec (color:from-truecolor tc))
      (if (and tc (not (vl-catch-all-error-p tc)))
        (vl-catch-all-apply 'vlax-release-object (list tc))
      )
      (cond
        ((vl-consp spec) (setq res spec))
        ((= spec 'BYBLOCK)
          (setq res
            (if (vl-consp parentColor)
              parentColor
              (color:layer-color doc layName)
            )
          )
        )
        (T ;; BYLAYER
          (setq res
            (if (and (= (strcase layName) "0") (vl-consp parentLayerColor))
              parentLayerColor
              (color:layer-color doc layName)
            )
          )
        )
      )
      (if (vl-consp res) res '(ACI 7))
    )
  )
)

;; Apply a concrete Lisp color spec ('(RGB r g b) or '(ACI idx)) to a VLA entity
(defun color:apply-vla (targetObj colorSpec / tc)
  (if (and (util:live-vla-p targetObj) (vl-consp colorSpec))
    (cond
      ((= (car colorSpec) 'ACI)
        (vl-catch-all-apply 'vla-put-Color (list targetObj (cadr colorSpec)))
      )
      ((= (car colorSpec) 'RGB)
        (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list targetObj)))
        (if (and tc (not (vl-catch-all-error-p tc)))
          (progn
            (vl-catch-all-apply 'vla-SetRGB
              (list tc (nth 1 colorSpec) (nth 2 colorSpec) (nth 3 colorSpec)))
            (vl-catch-all-apply 'vla-put-TrueColor (list targetObj tc))
            (vl-catch-all-apply 'vlax-release-object (list tc))
          )
        )
      )
    )
  )
)

;; Canonical hash key for grouping solids by color
(defun color:spec-key (colorSpec)
  (cond
    ((not (vl-consp colorSpec)) "ACI:7")
    ((= (car colorSpec) 'RGB)
      (strcat "RGB:" (itoa (nth 1 colorSpec)) ","
                     (itoa (nth 2 colorSpec)) ","
                     (itoa (nth 3 colorSpec)))
    )
    ((= (car colorSpec) 'ACI)
      (strcat "ACI:" (itoa (cadr colorSpec)))
    )
    (T "ACI:7")
  )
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

;; Exact 2D point-to-segment Euclidean distance (pure LISP, zero COM)
(defun geom:pt-seg-dist2d (px py x1 y1 x2 y2 / dx dy len2 tVal projX projY)
  (setq dx   (- x2 x1)
        dy   (- y2 y1)
        len2 (+ (* dx dx) (* dy dy)))
  (if (< len2 1e-12)
    (sqrt (+ (* (- px x1) (- px x1)) (* (- py y1) (- py y1))))
    (progn
      (setq tVal  (max 0.0 (min 1.0 (/ (+ (* (- px x1) dx) (* (- py y1) dy)) len2)))
            projX (+ x1 (* tVal dx))
            projY (+ y1 (* tVal dy)))
      (sqrt (+ (* (- px projX) (- px projX)) (* (- py projY) (- py projY))))
    )
  )
)

;; Pure Cox-de Boor / de Boor B-spline point evaluator at parameter u
;; Evaluates rational or non-rational DXF SPLINE without calling vlax-curve-*
(defun math:bspline-eval-pt (deg knots ctrlPts weights u /
                             n k i r j alpha denom dPts dWgts pA pB wA wB newD newW
                             x y z wSum)
  (setq n (length ctrlPts))
  (cond
    ((= n 0) nil)
    ((or (= n 1) (<= deg 0) (< (length knots) (+ n deg 1)))
      (car ctrlPts)
    )
    (T
      ;; Clamp u to valid domain [knots[deg], knots[n]]
      (setq u (max (nth deg knots) (min (nth n knots) (float u))))
      ;; Find knot span k such that knots[k] <= u < knots[k+1]
      (setq k deg)
      (while (and (< k (1- n)) (>= u (nth (1+ k) knots)))
        (setq k (1+ k))
      )
      ;; Build homogeneous local control points (w*x, w*y, w*z, w) for j = 0..deg
      (setq dPts nil j 0)
      (while (<= j deg)
        (setq i  (max 0 (min (1- n) (+ (- k deg) j)))
              pA (nth i ctrlPts)
              wA (if (and weights (< i (length weights))) (float (nth i weights)) 1.0))
        (setq dPts (cons (list (* wA (float (car pA)))
                               (* wA (float (cadr pA)))
                               (* wA (float (if (caddr pA) (caddr pA) 0.0)))
                               wA)
                         dPts))
        (setq j (1+ j))
      )
      (setq dPts (reverse dPts))
      ;; De Boor recursion r = 1..deg
      (setq r 1)
      (while (<= r deg)
        (setq newD nil j deg)
        (while (>= j r)
          (setq i     (+ (- k deg) j)
                denom (- (nth (+ i 1 (- deg r)) knots) (nth i knots))
                alpha (if (> (abs denom) 1e-12) (/ (- u (nth i knots)) denom) 0.0)
                pA    (nth (1- j) dPts)
                pB    (nth j dPts))
          (setq newD
            (cons (list (+ (* (- 1.0 alpha) (nth 0 pA)) (* alpha (nth 0 pB)))
                        (+ (* (- 1.0 alpha) (nth 1 pA)) (* alpha (nth 1 pB)))
                        (+ (* (- 1.0 alpha) (nth 2 pA)) (* alpha (nth 2 pB)))
                        (+ (* (- 1.0 alpha) (nth 3 pA)) (* alpha (nth 3 pB))))
                  newD))
          (setq j (1- j))
        )
        ;; Preserve prefix 0..(r-1) + updated r..deg
        (setq j 0 dWgts nil)
        (while (< j r)
          (setq dWgts (cons (nth j dPts) dWgts) j (1+ j))
        )
        (setq dPts (append (reverse dWgts) newD)
              r    (1+ r))
      )
      (setq pA   (nth deg dPts)
            wSum (nth 3 pA))
      (if (> (abs wSum) 1e-12)
        (list (/ (nth 0 pA) wSum) (/ (nth 1 pA) wSum) (/ (nth 2 pA) wSum))
        (list (nth 0 pA) (nth 1 pA) (nth 2 pA))
      )
    )
  )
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


(princ)
