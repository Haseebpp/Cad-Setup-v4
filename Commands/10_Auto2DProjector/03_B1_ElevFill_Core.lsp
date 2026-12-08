;;; ============================================================================
;;; 03_B1_ElevFill_Core.lsp - Shared A2D-ELEVATION 2D Solid Silhouette Engine
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3B - Solid->2D Region Extraction, Depth Comparator & Diagnostics
;;; Loads  : Immediately after 03_A2D_Projection_Engine.lsp (before 03_B2 / 03_B3)
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DIAGNOSTIC ERROR TRAPPING & TELEMETRY
;;; ----------------------------------------------------------------------------

(setq *A2D-ELEV-ERRS*  nil)
(setq *A2D-ELEV-STATS* nil)

(defun elev:diag-reset ()
  (setq *A2D-ELEV-ERRS*  nil
        *A2D-ELEV-STATS* (list (cons 'solids-in    0)
                               (cons 'planar-ok    0)
                               (cons 'curved-cnt   0)
                               (cons 'dup-skipped  0)
                               (cons 'culled-fast  0)
                               (cons 'culled-bool  0)
                               (cons 'bool-calls   0)
                               (cons 'regions-out  0)
                               (cons 'err-count    0)))
)

(defun elev:diag-inc (key delta / pair cur)
  (setq pair (assoc key *A2D-ELEV-STATS*)
        cur  (if pair (cdr pair) 0))
  (if pair
    (setq *A2D-ELEV-STATS* (subst (cons key (+ cur delta)) pair *A2D-ELEV-STATS*))
    (setq *A2D-ELEV-STATS* (cons (cons key delta) *A2D-ELEV-STATS*))
  )
)

(defun elev:diag-get (key / pair)
  (setq pair (assoc key *A2D-ELEV-STATS*))
  (if pair (cdr pair) 0)
)

(defun elev:diag-err (stepTag errVal / msg entry)
  (setq msg (cond
              ((vl-catch-all-error-p errVal) (vl-catch-all-error-message errVal))
              ((= (type errVal) 'STR)        errVal)
              (T                             (vl-princ-to-string errVal))))
  (elev:diag-inc 'err-count 1)
  (setq entry (strcat "[" stepTag "] " msg))
  (if (and (< (length *A2D-ELEV-ERRS*) 8) (not (member entry *A2D-ELEV-ERRS*)))
    (setq *A2D-ELEV-ERRS* (append *A2D-ELEV-ERRS* (list entry)))
  )
  nil
)

(defun elev:diag-report (modeStr elapsedSec / nIn nOut nCurv nFast nBool nErr e)
  (setq nIn   (elev:diag-get 'solids-in)
        nOut  (elev:diag-get 'regions-out)
        nCurv (elev:diag-get 'curved-cnt)
        nFast (elev:diag-get 'culled-fast)
        nBool (elev:diag-get 'culled-bool)
        nErr  (elev:diag-get 'err-count))
  (princ (strcat "\n      [A2D-ELEV " modeStr "] "
                 (itoa nIn) " solids -> " (itoa nOut) " fill region(s)"
                 (if (> nCurv 0) (strcat " | curved:" (itoa nCurv)) "")
                 (if (> (+ nFast nBool) 0)
                   (strcat " | culled:" (itoa (+ nFast nBool)) " (" (itoa nFast) " fast)")
                   "")
                 (if (> nErr 0) (strcat " | ERRORS:" (itoa nErr)) "")
                 " (" (rtos (max 0.0 elapsedSec) 2 2) "s)"))
  (foreach e *A2D-ELEV-ERRS*
    (princ (strcat "\n        [A2D-ELEV ERR] " e))
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: 2D GEOMETRY, NATIVE 3DSOLID EXPLODE & HOLE-AWARE REGION BUILDER
;;; ----------------------------------------------------------------------------

;; Safe native AutoCAD _.EXPLODE for AcDb3dSolid / AcDbBody / AcDbSurface
;; (COM vla-Explode does NOT exist on IAcad3DSolid in AutoCAD ActiveX!)
(defun elev:explode-solid-native (sObj / en lastBefore curE res vObj oldQa)
  (if (not (util:live-vla-p sObj))
    nil
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list sObj "0"))
      (setq en         (vl-catch-all-apply 'vlax-vla-object->ename (list sObj))
            oldQa      (getvar "QAFLAGS")
            lastBefore (entlast)
            res        nil)
      (if (or (null en) (vl-catch-all-error-p en))
        (progn (elev:diag-err "EXPLODE-ENAME" en) nil)
        (progn
          (if (and (numberp oldQa) (/= oldQa 0))
            (vl-catch-all-apply 'setvar (list "QAFLAGS" 0))
          )
          (vl-catch-all-apply 'vl-cmdf (list "_.EXPLODE" en))
          (while (> (getvar "CMDACTIVE") 0)
            (vl-catch-all-apply 'vl-cmdf (list ""))
          )
          (if (and (numberp oldQa) (/= oldQa 0))
            (vl-catch-all-apply 'setvar (list "QAFLAGS" oldQa))
          )
          (setq curE (if lastBefore (entnext lastBefore) (entnext)))
          (while curE
            (setq vObj (vl-catch-all-apply 'vlax-ename->vla-object (list curE)))
            (if (util:live-vla-p vObj)
              (setq res (cons vObj res))
            )
            (setq curE (entnext curE))
          )
          ;; If solid somehow failed to explode, delete clone cleanly and log error
          (if (util:live-vla-p sObj)
            (progn
              (if (null res)
                (elev:diag-err "EXPLODE-SOLID" (strcat "Native _.EXPLODE left " (vla-get-ObjectName sObj) " intact"))
              )
              (util:safe-delete sObj)
            )
          )
          (reverse res)
        )
      )
    )
  )
)

(defun elev:add-poly2d (mspace pts closedP / clean prev p n sa i pl)
  (setq clean nil prev nil)
  (foreach p pts
    (if (or (null prev) (> (vdist2d prev p) 1e-5))
      (setq clean (cons p clean) prev p)
    )
  )
  (setq clean (reverse clean))
  (if (and closedP (> (length clean) 2) (< (vdist2d (car clean) (last clean)) 1e-5))
    (setq clean (reverse (cdr (reverse clean))))
  )
  (setq n (length clean))
  (if (or (and closedP (< n 3)) (and (not closedP) (< n 2)))
    nil
    (progn
      (setq sa (vlax-make-safearray vlax-vbDouble (cons 0 (1- (* 2 n))))
            i  0)
      (foreach p clean
        (vlax-safearray-put-element sa (* 2 i)       (float (car p)))
        (vlax-safearray-put-element sa (+ (* 2 i) 1) (float (cadr p)))
        (setq i (1+ i))
      )
      (setq pl (vl-catch-all-apply 'vla-AddLightweightPolyline (list mspace sa)))
      (if (util:live-vla-p pl)
        (progn
          (if closedP (vl-catch-all-apply 'vla-put-Closed (list pl :vlax-true)))
          pl
        )
        (progn (elev:diag-err "ADD-POLY2D" pl) nil)
      )
    )
  )
)

;; Flatten any 3D view-space curve (after tMat, camera = +Z) onto WCS Z=0
(defun elev:flatten-curve-to-z0 (mspace cObj /
                                 en ed oName p1 p2 ctr rad norm n nz wCtr
                                 a1 a2 pStart pEnd ang1 ang2 tmpAng majVec minVec ratio
                                 nSegs i ang pt pts deg knots ctrlPts wgts item
                                 elev vList bList closedP pl idx bul res)
  (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list cObj)))
  (if (or (null en) (vl-catch-all-error-p en))
    nil
    (progn
      (setq ed    (entget en)
            oName (if ed (cdr (assoc 0 ed)) ""))
      (cond
        ((= oName "LINE")
          (setq p1 (cdr (assoc 10 ed)) p2 (cdr (assoc 11 ed)))
          (if (and (vl-consp p1) (vl-consp p2) (> (vdist2d p1 p2) 1e-5))
            (progn
              (setq res (vl-catch-all-apply 'vla-AddLine
                          (list mspace
                                (vlax-3d-point (float (car p1)) (float (cadr p1)) 0.0)
                                (vlax-3d-point (float (car p2)) (float (cadr p2)) 0.0))))
              (if (util:live-vla-p res) res (elev:diag-err "FLAT-LINE" res))
            )
            nil
          )
        )
        ((= oName "CIRCLE")
          (setq ctr  (cdr (assoc 10 ed))
                rad  (cdr (assoc 40 ed))
                norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
                n    (vnorm norm)
                nz   (caddr n))
          (if (and (vl-consp ctr) (numberp rad) (> rad 1e-5))
            (progn
              (setq wCtr (trans ctr norm 0))
              (if (> (abs nz) 0.9999)
                (progn
                  (setq res (vl-catch-all-apply 'vla-AddCircle
                              (list mspace (vlax-3d-point (float (car wCtr)) (float (cadr wCtr)) 0.0) (float rad))))
                  (if (util:live-vla-p res) res (elev:diag-err "FLAT-CIRC" res))
                )
                (if (> (abs nz) 1e-4)
                  (progn
                    (setq majVec (v* (vnorm (list (- (cadr n)) (car n) 0.0)) (float rad))
                          ratio  (max 1e-4 (min 1.0 (abs nz)))
                          res    (vl-catch-all-apply 'vla-AddEllipse
                                   (list mspace
                                         (vlax-3d-point (float (car wCtr)) (float (cadr wCtr)) 0.0)
                                         (vlax-3d-point (float (car majVec)) (float (cadr majVec)) 0.0)
                                         ratio)))
                    (if (util:live-vla-p res) res (elev:diag-err "FLAT-ELL" res))
                  )
                  nil
                )
              )
            )
            nil
          )
        )
        ((= oName "ARC")
          (setq ctr  (cdr (assoc 10 ed))
                rad  (cdr (assoc 40 ed))
                a1   (cdr (assoc 50 ed))
                a2   (cdr (assoc 51 ed))
                norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
                n    (vnorm norm)
                nz   (caddr n))
          (if (and (vl-consp ctr) (numberp rad) (> rad 1e-5) (numberp a1) (numberp a2))
            (progn
              (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
              (if (> (abs nz) 0.9999)
                (progn
                  (setq wCtr   (trans ctr norm 0)
                        pStart (trans (list (+ (car ctr) (* rad (cos a1))) (+ (cadr ctr) (* rad (sin a1))) (caddr ctr)) norm 0)
                        pEnd   (trans (list (+ (car ctr) (* rad (cos a2))) (+ (cadr ctr) (* rad (sin a2))) (caddr ctr)) norm 0)
                        ang1   (atan (- (cadr pStart) (cadr wCtr)) (- (car pStart) (car wCtr)))
                        ang2   (atan (- (cadr pEnd)   (cadr wCtr)) (- (car pEnd)   (car wCtr))))
                  (if (< nz 0.0)
                    (setq tmpAng ang1 ang1 ang2 ang2 tmpAng)
                  )
                  (setq res (vl-catch-all-apply 'vla-AddArc
                              (list mspace
                                    (vlax-3d-point (float (car wCtr)) (float (cadr wCtr)) 0.0)
                                    (float rad) ang1 ang2)))
                  (if (util:live-vla-p res) res (elev:diag-err "FLAT-ARC" res))
                )
                (progn
                  (setq nSegs (max 8 (min 24 (fix (+ 0.5 (* 16.0 (/ (- a2 a1) pi))))))
                        i 0 pts nil)
                  (while (<= i nSegs)
                    (setq ang (+ a1 (* (- a2 a1) (/ (float i) (float nSegs))))
                          pt  (trans (list (+ (car ctr) (* rad (cos ang)))
                                           (+ (cadr ctr) (* rad (sin ang)))
                                           (caddr ctr))
                                     norm 0)
                          pts (cons (list (float (car pt)) (float (cadr pt))) pts)
                          i   (1+ i))
                  )
                  (elev:add-poly2d mspace (reverse pts) nil)
                )
              )
            )
            nil
          )
        )
        ((= oName "ELLIPSE")
          (setq ctr    (cdr (assoc 10 ed))
                majVec (cdr (assoc 11 ed))
                ratio  (cdr (assoc 40 ed))
                a1     (cdr (assoc 41 ed))
                a2     (cdr (assoc 42 ed))
                norm   (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
          (if (and (vl-consp ctr) (vl-consp majVec) (numberp ratio) (numberp a1) (numberp a2))
            (progn
              (setq minVec (v* (vcross (vnorm norm) majVec) ratio))
              (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
              (setq closedP (>= (- a2 a1) (- (* 2.0 pi) 1e-4))
                    nSegs   (if closedP 32 20)
                    i 0 pts nil)
              (while (<= i nSegs)
                (setq ang (+ a1 (* (- a2 a1) (/ (float i) (float nSegs))))
                      pt  (v+ ctr (v+ (v* majVec (cos ang)) (v* minVec (sin ang))))
                      pts (cons (list (float (car pt)) (float (cadr pt))) pts)
                      i   (1+ i))
              )
              (elev:add-poly2d mspace (reverse pts) closedP)
            )
            nil
          )
        )
        ((= oName "SPLINE")
          (setq deg (cdr (assoc 71 ed))
                closedP (= (logand (if (assoc 70 ed) (cdr (assoc 70 ed)) 0) 1) 1)
                knots nil ctrlPts nil wgts nil)
          (foreach item ed
            (cond
              ((= (car item) 40) (setq knots   (cons (float (cdr item)) knots)))
              ((= (car item) 10) (setq ctrlPts (cons (cdr item) ctrlPts)))
              ((= (car item) 41) (setq wgts    (cons (float (cdr item)) wgts)))
            )
          )
          (setq knots   (reverse knots)
                ctrlPts (reverse ctrlPts)
                wgts    (if wgts (reverse wgts) nil))
          (if (and (numberp deg) (> deg 0) ctrlPts (>= (length knots) (+ (length ctrlPts) deg 1)))
            (progn
              (setq a1 (nth deg knots) a2 (nth (length ctrlPts) knots)
                    nSegs 24 i 0 pts nil)
              (while (<= i nSegs)
                (setq pt  (math:bspline-eval-pt deg knots ctrlPts wgts
                            (+ a1 (* (- a2 a1) (/ (float i) (float nSegs)))))
                      pts (cons (list (float (car pt)) (float (cadr pt))) pts)
                      i   (1+ i))
              )
              (elev:add-poly2d mspace (reverse pts) closedP)
            )
            (if (>= (length ctrlPts) 2)
              (elev:add-poly2d mspace
                (mapcar (function (lambda (p) (list (float (car p)) (float (cadr p))))) ctrlPts)
                closedP)
              nil
            )
          )
        )
        ((= oName "LWPOLYLINE")
          (setq elev    (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
                norm    (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
                n       (vnorm norm)
                nz      (caddr n)
                closedP (= (logand (if (assoc 70 ed) (cdr (assoc 70 ed)) 0) 1) 1)
                vList   nil
                bList   nil)
          (foreach item ed
            (cond
              ((= (car item) 10)
                (setq pt (trans (list (cadr item) (caddr item) elev) norm 0))
                (setq vList (cons (list (float (car pt)) (float (cadr pt))) vList)
                      bList (cons 0.0 bList))
              )
              ((and (= (car item) 42) bList)
                (setq bList (cons (float (cdr item)) (cdr bList)))
              )
            )
          )
          (setq vList (reverse vList)
                bList (reverse bList))
          (setq pl (elev:add-poly2d mspace vList closedP))
          (if (and pl (> (abs nz) 0.9999))
            (progn
              (setq idx 0)
              (foreach bul bList
                (if (> (abs bul) 1e-6)
                  (vl-catch-all-apply 'vla-SetBulge (list pl idx (if (< nz 0.0) (- bul) bul)))
                )
                (setq idx (1+ idx))
              )
            )
          )
          pl
        )
        (T nil)
      )
    )
  )
)

;; Compute 2D bounding box '(minX minY maxX maxY) of a VLA entity
(defun elev:get-bbox-2d (obj / bb p1 p2)
  (setq bb (geom:get-bbox obj))
  (if bb
    (progn
      (setq p1 (car bb) p2 (cadr bb))
      (list (float (car p1)) (float (cadr p1)) (float (car p2)) (float (cadr p2)))
    )
    nil
  )
)

(defun elev:bbox2d-overlap-p (b1 b2 tol)
  (and b1 b2
       (<= (- (nth 0 b1) tol) (+ (nth 2 b2) tol))
       (>= (+ (nth 2 b1) tol) (- (nth 0 b2) tol))
       (<= (- (nth 1 b1) tol) (+ (nth 3 b2) tol))
       (>= (+ (nth 3 b1) tol) (- (nth 1 b2) tol)))
)

;; Return T if bOuter completely encloses bInner within tolerance
(defun elev:bbox2d-contains-p (bOuter bInner tol)
  (and bOuter bInner
       (<= (- (nth 0 bOuter) tol) (nth 0 bInner))
       (>= (+ (nth 2 bOuter) tol) (nth 2 bInner))
       (<= (- (nth 1 bOuter) tol) (nth 1 bInner))
       (>= (+ (nth 3 bOuter) tol) (nth 3 bInner)))
)

;; Safe ACIS boolean wrapper with error trapping (mutates r1 in-place, deletes r2)
(defun elev:region-bool (r1 op r2 / res)
  (if (and (util:live-vla-p r1) (util:live-vla-p r2))
    (progn
      (elev:diag-inc 'bool-calls 1)
      (setq res (vl-catch-all-apply 'vla-Boolean (list r1 op r2)))
      (if (vl-catch-all-error-p res)
        (progn
          (elev:diag-err "ACIS-BOOL" res)
          (util:safe-delete r2)
          nil
        )
        T
      )
    )
    (progn (if (util:live-vla-p r2) (util:safe-delete r2)) nil)
  )
)

;; Validate non-degenerate region area (never calls Area before GetBoundingBox!)
(defun elev:region-area (reg / bb a)
  (if (and (util:live-vla-p reg) (setq bb (geom:get-bbox reg)))
    (progn
      (setq a (vl-catch-all-apply 'vla-get-Area (list reg)))
      (if (and (numberp a) (> a 1e-6)) a 0.0)
    )
    0.0
  )
)

;; Detect whether a Region fills >=99.5% of its 2D bounding box (solid unholed rectangle)
;; Used by OCCLUDED algorithm for O(1) instant containment culling without ACIS booleans.
(defun elev:region-full-rect-p (reg bb2d / a bw bh)
  (if (and (util:live-vla-p reg) bb2d)
    (progn
      (setq bw (- (nth 2 bb2d) (nth 0 bb2d))
            bh (- (nth 3 bb2d) (nth 1 bb2d))
            a  (elev:region-area reg))
      (and (> bw 1e-4) (> bh 1e-4) (>= a (* 0.995 bw bh)))
    )
    nil
  )
)

;; Build a single hole-aware AcDbRegion from flattened Z=0 boundary curves of a planar face
(defun elev:curves-to-region-with-holes (mspace flatCurves /
                                         live n sa i obj regRes rawRegs regs r a
                                         sorted items it outer depth maxD d resReg c1 c2)
  (setq live (vl-remove-if-not 'util:live-vla-p flatCurves))
  (if (null live)
    nil
    (progn
      (setq n  (length live)
            sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n)))
            i  0)
      (foreach obj live
        (vlax-safearray-put-element sa i obj)
        (setq i (1+ i))
      )
      (setq regRes (vl-catch-all-apply 'vla-AddRegion (list mspace sa)))
      (if (vl-catch-all-error-p regRes)
        (progn (elev:diag-err "ADD-REGION" regRes) nil)
        (progn
          (setq rawRegs (util:variant-safearray->list regRes)
                regs    nil)
          (foreach r rawRegs
            (setq a (elev:region-area r))
            (if (> a 1e-5)
              (setq regs (cons (list r a (elev:get-bbox-2d r)) regs))
              (util:safe-delete r)
            )
          )
          (cond
            ((null regs) nil)
            ((= (length regs) 1) (car (car regs)))
            (T
              ;; Sort descending by Area and compute ACIS nesting depth (even=solid, odd=hole)
              (setq sorted (util:sort-by regs (function (lambda (x) (cadr x))) T)
                    items  nil
                    maxD   0)
              (foreach it sorted
                (setq depth 0)
                (foreach outer items
                  (if (elev:bbox2d-overlap-p (caddr it) (caddr outer) 1e-3)
                    (progn
                      (setq c1 (vl-catch-all-apply 'vla-Copy (list (car it)))
                            c2 (vl-catch-all-apply 'vla-Copy (list (car outer))))
                      (if (and (util:live-vla-p c1) (util:live-vla-p c2))
                        (if (elev:region-bool c1 acIntersection c2)
                          (if (> (elev:region-area c1) (* 0.85 (cadr it)))
                            (setq depth (1+ depth))
                          )
                        )
                      )
                      (util:safe-delete c1)
                      (util:safe-delete c2)
                    )
                  )
                )
                (if (> depth maxD) (setq maxD depth))
                (setq items (append items (list (list (car it) (cadr it) (caddr it) depth))))
              )
              (setq resReg nil d 0)
              (while (<= d maxD)
                (foreach it items
                  (if (= (nth 3 it) d)
                    (if (= (rem d 2) 0)
                      (if (null resReg)
                        (setq resReg (car it))
                        (elev:region-bool resReg acUnion (car it))
                      )
                      (if resReg
                        (elev:region-bool resReg acSubtraction (car it))
                        (util:safe-delete (car it))
                      )
                    )
                  )
                )
                (setq d (1+ d))
              )
              (if (and resReg (> (elev:region-area resReg) 1e-5))
                resReg
                (progn (util:safe-delete resReg) nil)
              )
            )
          )
        )
      )
    )
  )
)

;; 2D Andrew's Monotone Chain Convex Hull (Tier-2 curved-surface silhouette fallback)
(defun elev:2d-convex-hull (pts2d / cross2d sorted lower upper p)
  (defun cross2d (o a b)
    (- (* (- (car a) (car o)) (- (cadr b) (cadr o)))
       (* (- (cadr a) (cadr o)) (- (car b) (car o))))
  )
  (if (< (length pts2d) 3)
    pts2d
    (progn
      (setq sorted (util:sort-by pts2d
                     (function (lambda (p) (+ (* 1e7 (float (car p))) (float (cadr p)))))
                     nil)
            lower  nil
            upper  nil)
      (foreach p sorted
        (while (and (>= (length lower) 2)
                    (<= (cross2d (cadr lower) (car lower) p) 1e-7))
          (setq lower (cdr lower))
        )
        (setq lower (cons p lower))
      )
      (foreach p (reverse sorted)
        (while (and (>= (length upper) 2)
                    (<= (cross2d (cadr upper) (car upper) p) 1e-7))
          (setq upper (cdr upper))
        )
        (setq upper (cons p upper))
      )
      (append (reverse (cdr lower)) (reverse (cdr upper)))
    )
  )
)

;; Sample dense 2D points from Z=0 VLA curves and build a convex-hull AcDbRegion
(defun elev:hull-region-from-curves (mspace curves2d /
                                     pts cObj en ed oName p1 p2 ctr rad a1 a2 i nSegs ang
                                     majVec minVec ratio norm deg knots ctrlPts wgts item
                                     hull pl sa regRes regs res r)
  (setq pts nil)
  (foreach cObj curves2d
    (if (util:live-vla-p cObj)
      (progn
        (setq en    (vl-catch-all-apply 'vlax-vla-object->ename (list cObj))
              ed    (if (and en (not (vl-catch-all-error-p en))) (entget en) nil)
              oName (if ed (cdr (assoc 0 ed)) ""))
        (cond
          ((= oName "LINE")
            (setq p1 (cdr (assoc 10 ed)) p2 (cdr (assoc 11 ed)))
            (if (and (vl-consp p1) (vl-consp p2))
              (setq pts (cons (list (float (car p1)) (float (cadr p1)))
                              (cons (list (float (car p2)) (float (cadr p2))) pts)))
            )
          )
          ((= oName "CIRCLE")
            (setq ctr  (cdr (assoc 10 ed))
                  rad  (cdr (assoc 40 ed))
                  norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
                  nSegs 24 i 0)
            (if (and (vl-consp ctr) (numberp rad) (> rad 1e-5))
              (progn
                (setq p1 (trans ctr norm 0))
                (while (< i nSegs)
                  (setq ang (* 2.0 pi (/ (float i) (float nSegs)))
                        pts (cons (list (+ (car p1) (* rad (cos ang)))
                                        (+ (cadr p1) (* rad (sin ang)))) pts)
                        i (1+ i))
                )
              )
            )
          )
          ((= oName "ARC")
            (setq ctr (cdr (assoc 10 ed)) rad (cdr (assoc 40 ed))
                  a1 (cdr (assoc 50 ed)) a2 (cdr (assoc 51 ed))
                  norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
            (if (and (vl-consp ctr) (numberp rad) (numberp a1) (numberp a2))
              (progn
                (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
                (setq nSegs 16 i 0)
                (while (<= i nSegs)
                  (setq ang (+ a1 (* (- a2 a1) (/ (float i) (float nSegs))))
                        p1  (trans (list (+ (car ctr) (* rad (cos ang))) (+ (cadr ctr) (* rad (sin ang))) (caddr ctr)) norm 0)
                        pts (cons (list (float (car p1)) (float (cadr p1))) pts)
                        i (1+ i))
                )
              )
            )
          )
          ((= oName "ELLIPSE")
            (setq ctr (cdr (assoc 10 ed)) majVec (cdr (assoc 11 ed)) ratio (cdr (assoc 40 ed))
                  a1 (cdr (assoc 41 ed)) a2 (cdr (assoc 42 ed))
                  norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
            (if (and (vl-consp ctr) (vl-consp majVec) (numberp ratio) (numberp a1) (numberp a2))
              (progn
                (setq minVec (v* (vcross (vnorm norm) majVec) ratio))
                (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
                (setq nSegs 24 i 0)
                (while (<= i nSegs)
                  (setq ang (+ a1 (* (- a2 a1) (/ (float i) (float nSegs))))
                        p1  (v+ ctr (v+ (v* majVec (cos ang)) (v* minVec (sin ang))))
                        pts (cons (list (float (car p1)) (float (cadr p1))) pts)
                        i (1+ i))
                )
              )
            )
          )
          ((= oName "SPLINE")
            (setq deg (cdr (assoc 71 ed)) knots nil ctrlPts nil wgts nil)
            (foreach item ed
              (cond
                ((= (car item) 40) (setq knots   (cons (float (cdr item)) knots)))
                ((= (car item) 10) (setq ctrlPts (cons (cdr item) ctrlPts)))
                ((= (car item) 41) (setq wgts    (cons (float (cdr item)) wgts)))
              )
            )
            (setq knots (reverse knots) ctrlPts (reverse ctrlPts) wgts (if wgts (reverse wgts) nil))
            (if (and (numberp deg) (> deg 0) ctrlPts (>= (length knots) (+ (length ctrlPts) deg 1)))
              (progn
                (setq a1 (nth deg knots) a2 (nth (length ctrlPts) knots) nSegs 16 i 0)
                (while (<= i nSegs)
                  (setq p1  (math:bspline-eval-pt deg knots ctrlPts wgts (+ a1 (* (- a2 a1) (/ (float i) (float nSegs)))))
                        pts (cons (list (float (car p1)) (float (cadr p1))) pts)
                        i (1+ i))
                )
              )
              (foreach p1 ctrlPts (setq pts (cons (list (float (car p1)) (float (cadr p1))) pts)))
            )
          )
          ((= oName "LWPOLYLINE")
            (setq norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
            (foreach item ed
              (if (= (car item) 10)
                (progn
                  (setq p1 (trans (list (cadr item) (caddr item) 0.0) norm 0))
                  (setq pts (cons (list (float (car p1)) (float (cadr p1))) pts))
                )
              )
            )
          )
        )
      )
    )
  )
  (setq hull (elev:2d-convex-hull pts)
        pl   (if (>= (length hull) 3) (elev:add-poly2d mspace hull T) nil)
        res  nil)
  (if pl
    (progn
      (setq sa (vlax-make-safearray vlax-vbObject '(0 . 0)))
      (vlax-safearray-put-element sa 0 pl)
      (setq regRes (vl-catch-all-apply 'vla-AddRegion (list mspace sa)))
      (util:safe-delete pl)
      (if (not (vl-catch-all-error-p regRes))
        (foreach r (util:variant-safearray->list regRes)
          (if (and (null res) (> (elev:region-area r) 1e-5))
            (setq res r)
            (util:safe-delete r)
          )
        )
        (elev:diag-err "HULL-REGION" regRes)
      )
    )
  )
  res
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: TIER 1 (PLANAR FACES) & TIER 2 (CURVED FACES) SILHOUETTE BUILDERS
;;; ----------------------------------------------------------------------------

;; Quantized face-bbox key for skipping identical back-side parallel faces (2x speedup on Ortho!)
(defun elev:face-dedup-key (fp1 fp2)
  (strcat (rtos (car fp1) 2 1) "," (rtos (cadr fp1) 2 1) "|"
          (rtos (car fp2) 2 1) "," (rtos (cadr fp2) 2 1))
)

;; Tier 1: Explode a cloned 3DSOLID natively (_.EXPLODE), project planar faces onto Z=0
;; (skipping edge-on faces & duplicate parallel back-faces), record face planes & detect curved faces.
(defun elev:extract-solid-planar-data (doc mspace s tMat byLayerMode /
                                       cSpec sClone sBB p1 p2 minX minY minZ maxX maxY maxZ
                                       expFaces face oName norm nz fBB fp1 fp2 dVal
                                       fKey seenKeys fCurves fc flatList fc2d fReg fPts
                                       solidReg hasCurved facePlanes regBB isFullRect)
  (elev:diag-inc 'solids-in 1)
  (setq cSpec      (if byLayerMode nil (color:resolve-vla doc s nil nil))
        solidReg   nil
        hasCurved  nil
        facePlanes nil
        seenKeys   nil
        sClone     (vl-catch-all-apply 'vla-Copy (list s)))
  (if (not (util:live-vla-p sClone))
    (progn (elev:diag-err "COPY-SOLID" sClone) nil)
    (progn
      (vl-catch-all-apply 'vla-TransformBy (list sClone tMat))
      (setq sBB (geom:get-bbox sClone))
      (if (null sBB)
        (progn (util:safe-delete sClone) (elev:diag-err "SOLID-BBOX" "Empty bbox") nil)
        (progn
          (setq p1   (car sBB)  p2   (cadr sBB)
                minX (float (car p1))   minY (float (cadr p1))   minZ (float (caddr p1))
                maxX (float (car p2))   maxY (float (cadr p2))   maxZ (float (caddr p2)))
          ;; Use native AutoCAD _.EXPLODE (COM vla-Explode does not exist on AcDb3dSolid!)
          (setq expFaces (elev:explode-solid-native sClone))
          (foreach face expFaces
            (if (util:live-vla-p face)
              (progn
                (setq oName (vla-get-ObjectName face))
                (if (= oName "AcDbRegion")
                  (progn
                    (setq norm (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list face)))
                          nz   (if (and norm (numberp (caddr norm))) (float (caddr norm)) 0.0))
                    (if (> (abs nz) 1e-4)
                      (progn
                        (setq fBB (geom:get-bbox face))
                        (if fBB
                          (progn
                            (setq fp1  (car fBB) fp2 (cadr fBB)
                                  fKey (if (> (abs nz) 0.9999) (elev:face-dedup-key fp1 fp2) nil))
                            ;; Always record plane equation for exact overlap depth checks!
                            (if (> (abs nz) 0.9999)
                              (setq dVal (* nz (float (caddr fp1)))
                                    facePlanes
                                      (cons (list (float (car fp1)) (float (cadr fp1))
                                                  (float (car fp2)) (float (cadr fp2))
                                                  (float (car norm)) (float (cadr norm))
                                                  (float (caddr norm)) (float dVal))
                                            facePlanes))
                            )
                            (if (and fKey (member fKey seenKeys))
                              (elev:diag-inc 'dup-skipped 1)
                              (progn
                                (if fKey (setq seenKeys (cons fKey seenKeys)))
                                (setq fCurves (util:variant-safearray->list (vl-catch-all-apply 'vla-Explode (list face)))
                                      flatList nil
                                      fPts     nil)
                                (foreach fc fCurves
                                  (if (util:live-vla-p fc)
                                    (progn
                                      (if (and (null fPts) (<= (abs nz) 0.9999))
                                        (setq fPts (geom:sample-curve-3pts (vlax-vla-object->ename fc)))
                                      )
                                      (setq fc2d (elev:flatten-curve-to-z0 mspace fc))
                                      (if fc2d (setq flatList (cons fc2d flatList)))
                                      (util:safe-delete fc)
                                    )
                                  )
                                )
                                (if (and (<= (abs nz) 0.9999) fPts)
                                  (progn
                                    (setq dVal (vdot norm (car fPts))
                                          facePlanes
                                            (cons (list (float (car fp1)) (float (cadr fp1))
                                                        (float (car fp2)) (float (cadr fp2))
                                                        (float (car norm)) (float (cadr norm))
                                                        (float (caddr norm)) (float dVal))
                                                  facePlanes))
                                  )
                                )
                                (if flatList
                                  (progn
                                    (setq fReg (elev:curves-to-region-with-holes mspace flatList))
                                    (foreach fc2d flatList (util:safe-delete fc2d))
                                    (if (util:live-vla-p fReg)
                                      (if (null solidReg)
                                        (setq solidReg fReg)
                                        (elev:region-bool solidReg acUnion fReg)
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
                  )
                  ;; Non-planar face (AcDbSurface / AcDbBody: cylinder, fillet, sphere, etc.)
                  (setq hasCurved T)
                )
                (util:safe-delete face)
              )
            )
          )
          (if hasCurved (elev:diag-inc 'curved-cnt 1))
          (if (util:live-vla-p solidReg) (elev:diag-inc 'planar-ok 1))
          (setq regBB      (if (util:live-vla-p solidReg) (elev:get-bbox-2d solidReg) (list minX minY maxX maxY))
                isFullRect (if (and (not hasCurved) (util:live-vla-p solidReg))
                             (elev:region-full-rect-p solidReg regBB)
                             nil))
          (list
            (cons 'solid        s)
            (cons 'region       solidReg)
            (cons 'has-curved   hasCurved)
            (cons 'is-full-rect isFullRect)
            (cons 'color        cSpec)
            (cons 'min-z        minZ)
            (cons 'max-z        maxZ)
            (cons 'mid-z        (* 0.5 (+ minZ maxZ)))
            (cons 'bbox2d       regBB)
            (cons 'planes       facePlanes)
          )
        )
      )
    )
  )
)

;; Tier 2: Augment a curved solid's 2D silhouette AcDbRegion using its single-solid visible SOLPROF
(defun elev:augment-curved-solid-region (mspace rec rawSolprofPairs tMat /
                                         solidReg pair vlaE isHid bb expCurves cObj
                                         curves2d cBB cMinX cMinY cMaxX cMaxY
                                         rBB sa n i regRes regs r hullReg needHull isRect)
  (setq solidReg (cdr (assoc 'region rec))
        curves2d nil
        cMinX    nil)
  (foreach pair rawSolprofPairs
    (setq vlaE (car pair) isHid (cadr pair))
    (if (util:live-vla-p vlaE)
      (if (and (not isHid) (util:block-has-ents-p (vla-get-Name vlaE)))
        (progn
          (vl-catch-all-apply 'vla-TransformBy (list vlaE tMat))
          (setq bb (geom:get-bbox vlaE))
          (if bb
            (vl-catch-all-apply 'vla-Move
              (list vlaE (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                         (vlax-3d-point 0.0 0.0 0.0)))
          )
          (setq expCurves (util:variant-safearray->list (vl-catch-all-apply 'vla-Explode (list vlaE))))
          (util:safe-delete vlaE)
          (foreach cObj expCurves
            (if (util:live-vla-p cObj)
              (progn
                (setq cBB (elev:get-bbox-2d cObj))
                (if cBB
                  (if (null cMinX)
                    (setq cMinX (nth 0 cBB) cMinY (nth 1 cBB) cMaxX (nth 2 cBB) cMaxY (nth 3 cBB))
                    (setq cMinX (min cMinX (nth 0 cBB)) cMinY (min cMinY (nth 1 cBB))
                          cMaxX (max cMaxX (nth 2 cBB)) cMaxY (max cMaxY (nth 3 cBB)))
                  )
                )
                (setq curves2d (cons cObj curves2d))
              )
            )
          )
        )
        (util:safe-delete vlaE)
      )
    )
  )
  (if curves2d
    (progn
      ;; 1. Try exact analytical AddRegion on the solid's visible SOLPROF curves
      (setq n  (length curves2d)
            sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n)))
            i  0)
      (foreach cObj curves2d
        (vlax-safearray-put-element sa i cObj)
        (setq i (1+ i))
      )
      (setq regRes (vl-catch-all-apply 'vla-AddRegion (list mspace sa)))
      (if (not (vl-catch-all-error-p regRes))
        (foreach r (util:variant-safearray->list regRes)
          (if (> (elev:region-area r) 1e-5)
            (if (null solidReg)
              (setq solidReg r)
              (elev:region-bool solidReg acUnion r)
            )
            (util:safe-delete r)
          )
        )
      )
      ;; 2. Check if curved barrel/fillet T-junctions left uncovered silhouette span (e.g. Iso cylinder)
      (setq needHull (null solidReg))
      (if (and (not needHull) cMinX (setq rBB (elev:get-bbox-2d solidReg)))
        (if (or (> (- (nth 0 rBB) cMinX) (* 0.03 (max 1.0 (- cMaxX cMinX))))
                (> (- cMaxX (nth 2 rBB)) (* 0.03 (max 1.0 (- cMaxX cMinX))))
                (> (- (nth 1 rBB) cMinY) (* 0.03 (max 1.0 (- cMaxY cMinY))))
                (> (- cMaxY (nth 3 rBB)) (* 0.03 (max 1.0 (- cMaxY cMinY)))))
          (setq needHull T)
        )
      )
      (if needHull
        (progn
          (setq hullReg (elev:hull-region-from-curves mspace curves2d))
          (if (util:live-vla-p hullReg)
            (if (null solidReg)
              (setq solidReg hullReg)
              (elev:region-bool solidReg acUnion hullReg)
            )
          )
        )
      )
      (foreach cObj curves2d (util:safe-delete cObj))
    )
  )
  (if (and solidReg (> (elev:region-area solidReg) 1e-5))
    (progn
      (setq rBB    (elev:get-bbox-2d solidReg)
            isRect (elev:region-full-rect-p solidReg rBB))
      (subst (cons 'is-full-rect isRect) (assoc 'is-full-rect rec)
             (subst (cons 'region solidReg) (assoc 'region rec)
                    (subst (cons 'bbox2d rBB) (assoc 'bbox2d rec) rec)))
    )
    (progn
      (util:safe-delete solidReg)
      (subst (cons 'region nil) (assoc 'region rec) rec)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: DEPTH COMPARATOR, FINALIZER & ALGORITHM DISPATCHER
;;; ----------------------------------------------------------------------------

;; Evaluate maximum planar face Z of a solid record at 2D point (ox, oy)
(defun elev:max-face-z-at-pt (rec ox oy / minZ maxZ bestZ pl nz z)
  (setq minZ  (cdr (assoc 'min-z rec))
        maxZ  (cdr (assoc 'max-z rec))
        bestZ nil)
  (foreach pl (cdr (assoc 'planes rec))
    (if (and (<= (- (nth 0 pl) 0.5) ox) (>= (+ (nth 2 pl) 0.5) ox)
             (<= (- (nth 1 pl) 0.5) oy) (>= (+ (nth 3 pl) 0.5) oy))
      (progn
        (setq nz (nth 6 pl))
        (if (> (abs nz) 1e-4)
          (progn
            (setq z (/ (- (nth 7 pl) (* (nth 4 pl) ox) (* (nth 5 pl) oy)) nz))
            (if (< z minZ) (setq z minZ))
            (if (> z maxZ) (setq z maxZ))
            (if (or (null bestZ) (> z bestZ)) (setq bestZ z))
          )
        )
      )
    )
  )
  bestZ
)

;; Return T if solid record A is strictly closer to the camera (+Z) than B
(defun elev:rec-in-front-p (a b / bbA bbB minZA maxZA minZB maxZB ox oy zA zB midZA midZB)
  (setq bbA   (cdr (assoc 'bbox2d a))
        bbB   (cdr (assoc 'bbox2d b))
        minZA (cdr (assoc 'min-z a)) maxZA (cdr (assoc 'max-z a))
        minZB (cdr (assoc 'min-z b)) maxZB (cdr (assoc 'max-z b)))
  (if (and (elev:bbox2d-overlap-p bbA bbB 0.1)
           (< minZA (+ maxZB 0.1))
           (< minZB (+ maxZA 0.1)))
    (progn
      (setq ox (* 0.5 (+ (max (nth 0 bbA) (nth 0 bbB)) (min (nth 2 bbA) (nth 2 bbB))))
            oy (* 0.5 (+ (max (nth 1 bbA) (nth 1 bbB)) (min (nth 3 bbA) (nth 3 bbB))))
            zA (elev:max-face-z-at-pt a ox oy)
            zB (elev:max-face-z-at-pt b ox oy))
      (if (and zA zB (> (abs (- zA zB)) 1e-2))
        (> zA zB)
        (progn
          (setq midZA (cdr (assoc 'mid-z a)) midZB (cdr (assoc 'mid-z b)))
          (cond
            ((> (abs (- maxZA maxZB)) 1e-2) (> maxZA maxZB))
            ((> (abs (- midZA midZB)) 1e-2) (> midZA midZB))
            (T                              (> minZA minZB))
          )
        )
      )
    )
    (progn
      (setq midZA (cdr (assoc 'mid-z a)) midZB (cdr (assoc 'mid-z b)))
      (cond
        ((> (abs (- maxZA maxZB)) 1e-2) (> maxZA maxZB))
        ((> (abs (- midZA midZB)) 1e-2) (> midZA midZB))
        (T                              (> minZA minZB))
      )
    )
  )
)

;; Iterative insertion sort using binary comparator (avoids AutoLISP vl-sort duplicate bug
;; AND eliminates recursion stack overflow on 80-300+ solid assemblies!)
(defun elev:sort-recs (recs cmpFn / sorted r left right inserted)
  (setq sorted nil)
  (foreach r recs
    (setq left nil right sorted inserted nil)
    (while (and right (not inserted))
      (if (apply cmpFn (list r (car right)))
        (setq inserted T)
        (setq left  (cons (car right) left)
              right (cdr right))
      )
    )
    (setq sorted (append (reverse left) (cons r right)))
  )
  sorted
)

;; Finalize solved (region colorSpec) pairs onto A2D-ELEVATION layer
(defun elev:finalize-fill-regions (doc pairs byLayerMode / elevLay res pair regObj cSpec)
  (setq elevLay (a2d:layer-name "ELEVATION")
        res     nil)
  (foreach pair pairs
    (setq regObj (car pair)
          cSpec  (cadr pair))
    (if (util:live-vla-p regObj)
      (progn
        (vl-catch-all-apply 'vla-put-Layer (list regObj elevLay))
        (if (and (not byLayerMode) (vl-consp cSpec))
          (color:apply-vla regObj cSpec)
          (vl-catch-all-apply 'vla-put-Color (list regObj acByLayer))
        )
        (setq res (cons regObj res))
      )
    )
  )
  (elev:diag-inc 'regions-out (length res))
  (reverse res)
)

;; Dispatch to selected A2D-ELEVATION algorithm (03_B2 OCCLUDED vs 03_B3 PAINTER)
(defun elev:run-elevation-fill-dispatch (doc mspace solidRecs cutRegionsOrNil modeStr byLayerMode tStart /
                                         modeU pairs regs tEnd)
  (setq modeU (strcase (if modeStr (vl-princ-to-string modeStr) "OCCLUDED"))
        pairs (cond
                ((and (= modeU "PAINTER") (fboundp 'elev:algo-painter))
                 (elev:algo-painter doc mspace solidRecs cutRegionsOrNil))
                ((fboundp 'elev:algo-occluded)
                 (elev:algo-occluded doc mspace solidRecs cutRegionsOrNil))
                (T
                 (elev:diag-err "DISPATCH" (strcat "Algorithm module not loaded for mode: " modeU))
                 nil))
        regs  (elev:finalize-fill-regions doc pairs byLayerMode)
        tEnd  (* 86400.0 (getvar "TDUSRTIMER")))
  (elev:diag-report modeU (if tStart (- tEnd tStart) 0.0))
  regs
)

(princ)
