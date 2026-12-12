;;; ==========================================================================
;;; 11_PolyConverter.lsp - Universal Entity-to-LWPOLYLINE Converter (ANY2PL)
;;; Layer: Commands (Priority 11)
;;; Author   : Haseeb
;;; Commands : ANY2PL (Alias: 2PL)
;;; ==========================================================================
;;; Converts arbitrary AutoCAD geometry & boundaries into clean LWPOLYLINEs:
;;;   - SPLINE (NURBS) : Circular-arc approximation (true LWPOLYLINE bulges)
;;;   - ELLIPSE        : Circular-arc approximation (true LWPOLYLINE bulges)
;;;   - 3DPOLYLINE     : Planar 3D polylines keep exact 3D plane; non-planar project to XY
;;;   - REGION         : Closed boundary loop(s), arc-fitting any NURBS/ellipse edges
;;;   - HATCH          : Closed boundary loop(s), arc-fitting any spline/ellipse edges
;;;   - XCLIP (INSERT) : Clipped block / XREF boundary polyline
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 1. PROPERTY & ENTITY CONSTRUCTION HELPERS
;;; --------------------------------------------------------------------------

;; _A2P-GetProps - Builds DXF property list for entmakex based on layMode ('SOURCE or 'CURRENT)
(defun _A2P-GetProps (srcEd layMode / codes props item)
  (setq props nil)
  ;; Always preserve model/paper space ownership
  (foreach code '(67 410)
    (if (setq item (assoc code srcEd))
      (setq props (cons item props))
    )
  )
  (if (eq layMode 'CURRENT)
    (setq props (cons (cons 8 (getvar "CLAYER")) props))
    (foreach code '(8 6 48 62 420 430 370 440 390)
      (if (setq item (assoc code srcEd))
        (setq props (cons item props))
      )
    )
  )
  (reverse props)
)

;; _A2P-ApplyProps - Applies target layer/visual properties to an existing entity (e.g. from HATCH/XCLIP)
(defun _A2P-ApplyProps (targetEnt srcEd layMode / ed item codes)
  (if (and targetEnt (setq ed (entget targetEnt)))
    (progn
      (if (eq layMode 'CURRENT)
        (progn
          ;; Move to current layer and reset explicit visual overrides to ByLayer
          (setq ed (subst (cons 8 (getvar "CLAYER")) (assoc 8 ed) ed))
          (foreach code '(6 48 62 420 430 370 440 390)
            (setq ed (vl-remove-if '(lambda (x) (= (car x) code)) ed))
          )
        )
        (progn
          ;; Strip existing overrides then copy source overrides
          (foreach code '(8 6 48 62 420 430 370 440 390)
            (setq ed (vl-remove-if '(lambda (x) (= (car x) code)) ed))
          )
          (foreach code '(8 6 48 62 420 430 370 440 390)
            (if (setq item (assoc code srcEd))
              (setq ed (append ed (list item)))
            )
          )
        )
      )
      (vl-catch-all-apply 'entmod (list ed))
      (vl-catch-all-apply 'entupd (list targetEnt))
    )
  )
  targetEnt
)

;; _A2P-MakeLwPolyFromSegs - Creates an LWPOLYLINE from directed OCS 2D segments ((p1 p2 bulge) ...)
(defun _A2P-MakeLwPolyFromSegs (segs isClosed norm elev props
                                 / vDxf seg p1 p2 b lastPt nVerts dxfList)
  (if (or (null segs) (= (length segs) 0))
    nil
    (progn
      (setq vDxf nil)
      (foreach seg segs
        (setq p1 (nth 0 seg)
              b  (nth 2 seg))
        (if (not (numberp b)) (setq b 0.0))
        (setq vDxf (cons (list 10 (float (car p1)) (float (cadr p1))) vDxf))
        (if (> (abs b) 1e-9)
          (setq vDxf (cons (cons 42 (float b)) vDxf))
        )
      )
      (if isClosed
        (setq nVerts (length segs))
        (progn
          (setq lastPt (nth 1 (last segs))
                vDxf   (cons (list 10 (float (car lastPt)) (float (cadr lastPt))) vDxf)
                nVerts (1+ (length segs)))
        )
      )
      (setq vDxf (reverse vDxf))
      (if (< nVerts 2)
        nil
        (progn
          (setq dxfList
            (append
              (list '(0 . "LWPOLYLINE")
                    '(100 . "AcDbEntity"))
              props
              (list '(100 . "AcDbPolyline")
                    (cons 90 nVerts)
                    (cons 70 (if isClosed 1 0))
                    (cons 38 (if (numberp elev) (float elev) 0.0)))
              vDxf
              (list (cons 210 (if norm norm '(0.0 0.0 1.0))))
            )
          )
          (entmakex dxfList)
        )
      )
    )
  )
)

;; _A2P-ResolveNormal - Determines a valid non-zero OCS normal vector from DXF data
(defun _A2P-ResolveNormal (ed / norm)
  (setq norm (cdr (assoc 210 ed)))
  (if (and norm (> (distance '(0.0 0.0 0.0) norm) 1e-6))
    norm
    '(0.0 0.0 1.0)
  )
)

;; _A2P-CollectAfter - Returns list of all entities created after prevLastEnt
(defun _A2P-CollectAfter (prevLastEnt / cur res)
  (setq res nil)
  (if prevLastEnt
    (progn
      (setq cur (entnext prevLastEnt))
      (while cur
        (setq res (cons cur res)
              cur (entnext cur))
      )
    )
    (progn
      ;; Drawing was empty before command
      (setq cur (entnext))
      (while cur
        (setq res (cons cur res)
              cur (entnext cur))
      )
    )
  )
  (reverse res)
)

;; _A2P-IsLayerLockedP - Returns T if entity's layer is locked
(defun _A2P-IsLayerLockedP (ed / layRec)
  (setq layRec (tblsearch "LAYER" (cdr (assoc 8 ed))))
  (and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
)

;;; --------------------------------------------------------------------------
;;; 2. SEGMENT CHAINING ENGINE (FOR REGION LOOPS)
;;; --------------------------------------------------------------------------

;; _A2P-ChainSegsToLoops - Chains unordered directed 2D segments ((p1 p2 bulge) ...)
;; into continuous closed/open loops. Automatically reverses segments when needed.
;; Returns list of (loopSegs . isClosed).
(defun _A2P-ChainSegsToLoops (segs fuzz
                              / remSegs loops curLoop curEnd found bestIdx bestRev
                                idx s p1 p2 b nextSeg startPt endPt isClosed)
  (if (not (and (numberp fuzz) (> fuzz 0.0))) (setq fuzz 1e-3))
  (setq remSegs segs
        loops   nil)

  (while remSegs
    ;; Start a new chain with the first remaining segment
    (setq curLoop (list (car remSegs))
          remSegs (cdr remSegs)
          curEnd  (nth 1 (car curLoop))
          found   T)

    ;; Extend chain forward until no matching segment remains or loop closes
    (while (and found remSegs)
      (setq found   nil
            bestIdx nil
            bestRev nil
            idx     0)
      (while (and (< idx (length remSegs)) (null bestIdx))
        (setq s  (nth idx remSegs)
              p1 (nth 0 s)
              p2 (nth 1 s))
        (cond
          ((equal curEnd p1 fuzz)
           (setq bestIdx idx bestRev nil)
          )
          ((equal curEnd p2 fuzz)
           (setq bestIdx idx bestRev T)
          )
        )
        (setq idx (1+ idx))
      )

      (if bestIdx
        (progn
          (setq nextSeg (nth bestIdx remSegs)
                found   T)
          ;; Remove matched segment from remSegs
          (setq remSegs
            (progn
              (setq idx 0)
              (vl-remove-if
                '(lambda (x)
                   (setq idx (1+ idx))
                   (= (1- idx) bestIdx))
                remSegs
              )
            )
          )
          (if bestRev
            (setq nextSeg (list (nth 1 nextSeg)
                                (nth 0 nextSeg)
                                (- (if (numberp (nth 2 nextSeg)) (nth 2 nextSeg) 0.0))))
          )
          (setq curLoop (append curLoop (list nextSeg))
                curEnd  (nth 1 nextSeg))
          ;; Stop extending if closed back to start
          (if (equal curEnd (nth 0 (car curLoop)) fuzz)
            (setq found nil)
          )
        )
      )
    )

    (setq startPt  (nth 0 (car curLoop))
          endPt    (nth 1 (last curLoop))
          isClosed (equal startPt endPt fuzz)
          loops    (cons (cons curLoop isClosed) loops))
  )

  (reverse loops)
)

;;; --------------------------------------------------------------------------
;;; 3. PER-ENTITY CONVERTERS
;;; --------------------------------------------------------------------------

;; _A2P-ConvertCircle - Exact 2-arc closed LWPOLYLINE from CIRCLE
(defun _A2P-ConvertCircle (ent srcEd layMode / ed norm ce ra elev p1 p2 props)
  (setq ed    (entget ent)
        norm  (_A2P-ResolveNormal ed)
        ce    (cdr (assoc 10 ed))
        ra    (float (cdr (assoc 40 ed)))
        elev  (float (if (caddr ce) (caddr ce) 0.0))
        p1    (list (- (float (car ce)) ra) (float (cadr ce)))
        p2    (list (+ (float (car ce)) ra) (float (cadr ce)))
        props (_A2P-GetProps (if srcEd srcEd ed) layMode))
  (if (> ra 1e-9)
    (_A2P-MakeLwPolyFromSegs
      (list (list p1 p2 1.0) (list p2 p1 1.0))
      T norm elev props)
    nil
  )
)

;; _A2P-ConvertSplineOrEllipse - Arc-fitted LWPOLYLINE from SPLINE or ELLIPSE
(defun _A2P-ConvertSplineOrEllipse (ent srcEd tol layMode / ed obj norm fit props)
  (setq ed   (entget ent)
        obj  (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (or (vl-catch-all-error-p obj) (null obj))
    nil
    (progn
      (setq norm  (_A2P-ResolveNormal ed)
            fit   (CadSetup:FitCurveToArcSegments obj norm tol)
            props (_A2P-GetProps (if srcEd srcEd ed) layMode))
      (if fit
        (_A2P-MakeLwPolyFromSegs
          (cdr (assoc 'segs fit))
          (cdr (assoc 'closed fit))
          norm
          (cdr (assoc 'elev fit))
          props)
        nil
      )
    )
  )
)

;; _A2P-VecCross - 3D cross product u x v (delegates to Help_Geometry when loaded)
(defun _A2P-VecCross (u v)
  (if (fboundp 'CadSetup:VecCross)
    (CadSetup:VecCross u v)
    (list
      (- (* (cadr u) (caddr v)) (* (caddr u) (cadr v)))
      (- (* (caddr u) (car v))  (* (car u)   (caddr v)))
      (- (* (car u)   (cadr v)) (* (cadr u)  (car v)))
    )
  )
)

;; _A2P-VecDot - 3D dot product u . v (delegates to Help_Geometry when loaded)
(defun _A2P-VecDot (u v)
  (if (fboundp 'CadSetup:VecDot)
    (CadSetup:VecDot u v)
    (+ (* (car u) (car v))
       (* (cadr u) (cadr v))
       (* (caddr u) (caddr v)))
  )
)

;; _A2P-FindCoplanarNormal - Determines the OCS normal for a list of 3D WCS points.
;; - Horizontal points -> '(0.0 0.0 1.0)
;; - Coplanar tilted/vertical points -> unit plane normal (preserves exact 3D geometry)
;; - Collinear non-horizontal points -> vertical plane normal containing the line
;; - Non-planar 3D points -> '(0.0 0.0 1.0) (projects cleanly to WCS XY plane)
(defun _A2P-FindCoplanarNormal (pts
                                / z0 sameZ p p0 maxDist farPt d v1 bestCross bestLen
                                  v2 cr clen n d0 isPlanar ref)
  (setq p0    (car pts)
        z0    (caddr p0)
        sameZ T)
  (foreach p (cdr pts)
    (if (> (abs (- (caddr p) z0)) 1e-6)
      (setq sameZ nil)
    )
  )
  (if sameZ
    '(0.0 0.0 1.0)
    (progn
      ;; Find point farthest from p0 for stable primary direction vector v1
      (setq maxDist 0.0 farPt nil)
      (foreach p (cdr pts)
        (setq d (distance p0 p))
        (if (> d maxDist)
          (setq maxDist d farPt p)
        )
      )
      (if (or (null farPt) (<= maxDist 1e-9))
        '(0.0 0.0 1.0)
        (progn
          (setq v1        (mapcar '- farPt p0)
                bestCross nil
                bestLen   0.0)
          ;; Find point maximizing |v1 x (p - p0)| for stable plane normal
          (foreach p (cdr pts)
            (setq v2   (mapcar '- p p0)
                  cr   (_A2P-VecCross v1 v2)
                  clen (distance '(0.0 0.0 0.0) cr))
            (if (> clen bestLen)
              (setq bestLen clen bestCross cr)
            )
          )
          (if (> bestLen 1e-6)
            (progn
              (setq n (mapcar '(lambda (x) (/ (float x) bestLen)) bestCross))
              (if (< (caddr n) -1e-9)
                (setq n (mapcar '- n))
              )
              (setq d0       (_A2P-VecDot n p0)
                    isPlanar T)
              (foreach p pts
                (if (> (abs (- (_A2P-VecDot n p) d0)) 1e-4)
                  (setq isPlanar nil)
                )
              )
              (if isPlanar n '(0.0 0.0 1.0))
            )
            (progn
              ;; Collinear 3D points: pick a normal perpendicular to v1
              (setq ref  (if (> (+ (* (car v1) (car v1)) (* (cadr v1) (cadr v1))) 1e-12)
                           '(0.0 0.0 1.0)
                           '(1.0 0.0 0.0))
                    cr   (_A2P-VecCross v1 ref)
                    clen (distance '(0.0 0.0 0.0) cr))
              (if (> clen 1e-9)
                (mapcar '(lambda (x) (/ (float x) clen)) cr)
                '(0.0 0.0 1.0)
              )
            )
          )
        )
      )
    )
  )
)

;; _A2P-Convert3dPoly - Converts a 3D POLYLINE (DXF 70 bit 8) into an LWPOLYLINE.
;; Handles both standard and spline-fitted 3D polylines (skipping spline frame control points).
(defun _A2P-Convert3dPoly (ent srcEd layMode
                           / ed flags isClosed vEnt vEd vFlags pt pts norm
                             ocsPts elev pOcs p2d cleanPts segs prevPt curPt props)
  (setq ed    (entget ent)
        flags (cond ((cdr (assoc 70 ed))) (0)))
  ;; Verify 3D polyline (bit 8) and not a 3D mesh (bit 16) or polyface mesh (bit 64)
  (if (not (and (= (logand flags 8) 8)
                (= (logand flags (+ 16 64)) 0)))
    nil
    (progn
      (setq isClosed (= (logand flags 1) 1)
            vEnt     (entnext ent)
            pts      nil)
      (while (and vEnt
                  (setq vEd (entget vEnt))
                  (/= (cdr (assoc 0 vEd)) "SEQEND"))
        (if (= (cdr (assoc 0 vEd)) "VERTEX")
          (progn
            (setq vFlags (cond ((cdr (assoc 70 vEd))) (0)))
            ;; Skip spline frame control points (bit 16)
            (if (= (logand vFlags 16) 0)
              (if (setq pt (cdr (assoc 10 vEd)))
                (setq pts (cons (list (float (car pt))
                                      (float (cadr pt))
                                      (float (if (caddr pt) (caddr pt) 0.0)))
                                pts))
              )
            )
          )
        )
        (setq vEnt (entnext vEnt))
      )
      (setq pts (reverse pts))

      (if (< (length pts) 2)
        nil
        (progn
          (setq norm   (_A2P-FindCoplanarNormal pts)
                ocsPts nil
                elev   nil)
          (foreach pt pts
            (setq pOcs (trans pt 0 norm)
                  p2d  (list (float (car pOcs)) (float (cadr pOcs))))
            (if (null elev)
              (setq elev (float (if (caddr pOcs) (caddr pOcs) 0.0)))
            )
            ;; Skip consecutive duplicate 2D vertices (e.g. vertical steps when flattened)
            (if (or (null ocsPts) (not (equal p2d (car ocsPts) 1e-8)))
              (setq ocsPts (cons p2d ocsPts))
            )
          )
          (setq cleanPts (reverse ocsPts))

          ;; If closed and last vertex duplicates first vertex, drop trailing duplicate
          (if (and isClosed
                   (> (length cleanPts) 2)
                   (equal (car cleanPts) (last cleanPts) 1e-8))
            (setq cleanPts (reverse (cdr (reverse cleanPts))))
          )

          (if (< (length cleanPts) 2)
            nil
            (progn
              (setq segs   nil
                    prevPt (car cleanPts))
              (foreach curPt (cdr cleanPts)
                (setq segs   (cons (list prevPt curPt 0.0) segs)
                      prevPt curPt)
              )
              (if isClosed
                (setq segs (cons (list prevPt (car cleanPts) 0.0) segs))
              )
              (setq segs  (reverse segs)
                    props (_A2P-GetProps (if srcEd srcEd ed) layMode))
              (_A2P-MakeLwPolyFromSegs segs isClosed norm elev props)
            )
          )
        )
      )
    )
  )
)

;; _A2P-EdgeToOcsSegs - Converts a single exploded REGION edge (LINE/ARC/ELLIPSE/SPLINE)
;; into directed OCS 2D segments ((p1 p2 bulge) ...) in the target plane `norm`.
(defun _A2P-EdgeToOcsSegs (ent norm tol
                           / ed eType p1 p2 ce ra sa ea sweep bulge obj fit)
  (setq ed    (entget ent)
        eType (cdr (assoc 0 ed)))
  (cond
    ((= eType "LINE")
     (setq p1 (trans (cdr (assoc 10 ed)) 0 norm)
           p2 (trans (cdr (assoc 11 ed)) 0 norm))
     (list (list (list (float (car p1)) (float (cadr p1)))
                 (list (float (car p2)) (float (cadr p2)))
                 0.0))
    )
    ((= eType "ARC")
     (setq ce    (cdr (assoc 10 ed))
           ra    (float (cdr (assoc 40 ed)))
           sa    (float (cdr (assoc 50 ed)))
           ea    (float (cdr (assoc 51 ed))))
     (if (<= ea sa) (setq ea (+ ea (* 2.0 pi))))
     (setq sweep (- ea sa)
           bulge (/ (sin (/ sweep 4.0)) (cos (/ sweep 4.0)))
           ;; Convert arc endpoints from arc's OCS -> WCS -> target norm OCS
           p1    (trans (trans (list (+ (car ce) (* ra (cos sa)))
                                     (+ (cadr ce) (* ra (sin sa)))
                                     (if (caddr ce) (caddr ce) 0.0))
                               (_A2P-ResolveNormal ed) 0)
                        0 norm)
           p2    (trans (trans (list (+ (car ce) (* ra (cos ea)))
                                     (+ (cadr ce) (* ra (sin ea)))
                                     (if (caddr ce) (caddr ce) 0.0))
                               (_A2P-ResolveNormal ed) 0)
                        0 norm))
     ;; Flip bulge sign if arc OCS normal is opposite to target norm
     (if (< (+ (* (car (_A2P-ResolveNormal ed))   (car norm))
               (* (cadr (_A2P-ResolveNormal ed))  (cadr norm))
               (* (caddr (_A2P-ResolveNormal ed)) (caddr norm)))
            0.0)
       (setq bulge (- bulge))
     )
     (list (list (list (float (car p1)) (float (cadr p1)))
                 (list (float (car p2)) (float (cadr p2)))
                 bulge))
    )
    ((or (= eType "SPLINE") (= eType "ELLIPSE"))
     (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
     (if (and (not (vl-catch-all-error-p obj)) obj)
       (progn
         (setq fit (CadSetup:FitCurveToArcSegments obj norm tol))
         (if fit (cdr (assoc 'segs fit)) nil)
       )
       nil
     )
    )
    (t nil)
  )
)

;; _A2P-ExplodeRegionEdges - Recursively explodes a cloned REGION VLA-OBJECT into atomic edge ENAMEs
;; Returns (edgeEnames . allTempEnamesToDelete)
(defun _A2P-ExplodeRegionEdges (regObj / expVar expList subObj subEnt subType edges toDel subRes)
  (setq edges nil toDel nil)
  (setq expVar (vl-catch-all-apply 'vla-explode (list regObj)))
  (if (and (not (vl-catch-all-error-p expVar)) expVar)
    (progn
      (setq expList (vl-catch-all-apply 'vlax-safearray->list (list (vlax-variant-value expVar))))
      (if (not (vl-catch-all-error-p expList))
        (foreach subObj expList
          (setq subEnt (vl-catch-all-apply 'vlax-vla-object->ename (list subObj)))
          (if (and (not (vl-catch-all-error-p subEnt)) subEnt)
            (progn
              (setq toDel   (cons subEnt toDel)
                    subType (cdr (assoc 0 (entget subEnt))))
              (if (= subType "REGION")
                (progn
                  (setq subRes (_A2P-ExplodeRegionEdges subObj)
                        edges  (append edges (car subRes))
                        toDel  (append toDel (cdr subRes)))
                )
                (setq edges (cons subEnt edges))
              )
            )
          )
        )
      )
    )
  )
  (cons edges toDel)
)

;; _A2P-ConvertRegion - Converts a REGION into closed LWPOLYLINE loop(s), arc-fitting NURBS/ellipses
;; Returns list of created LWPOLYLINE ENAMEs.
(defun _A2P-ConvertRegion (ent tol layMode
                           / srcEd regObj copyObj copyEnt expRes edges tempEnts
                             norm elev firstEdge fEd fPt created allSegs e eType
                             newPl props loops lp)
  (setq srcEd   (entget ent)
        regObj  (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
        created nil)
  (if (or (vl-catch-all-error-p regObj) (null regObj))
    nil
    (progn
      ;; Clone region so original is untouched until caller decides to delete
      (setq copyObj (vl-catch-all-apply 'vla-copy (list regObj)))
      (if (or (vl-catch-all-error-p copyObj) (null copyObj))
        nil
        (progn
          (setq copyEnt  (vlax-vla-object->ename copyObj)
                expRes   (_A2P-ExplodeRegionEdges copyObj)
                edges    (car expRes)
                tempEnts (cons copyEnt (cdr expRes)))

          ;; Determine region plane normal & elevation from its edges
          (setq norm nil elev 0.0)
          (foreach e edges
            (if (null norm)
              (progn
                (setq fEd (entget e))
                (if (and (assoc 210 fEd)
                         (> (distance '(0.0 0.0 0.0) (cdr (assoc 210 fEd))) 1e-6))
                  (setq norm (cdr (assoc 210 fEd)))
                )
              )
            )
          )
          (if (null norm) (setq norm '(0.0 0.0 1.0)))

          ;; Compute OCS elevation from first available edge point
          (if edges
            (progn
              (setq fEd (entget (car edges))
                    fPt (cdr (assoc 10 fEd)))
              (if fPt
                (setq elev (if (member (cdr (assoc 0 fEd)) '("ARC" "CIRCLE"))
                             (float (if (caddr fPt) (caddr fPt) 0.0))
                             (float (caddr (trans fPt 0 norm)))))
              )
            )
          )

          (setq props   (_A2P-GetProps srcEd layMode)
                allSegs nil)

          (foreach e edges
            (setq eType (cdr (assoc 0 (entget e))))
            (if (= eType "CIRCLE")
              (progn
                (setq newPl (_A2P-ConvertCircle e srcEd layMode))
                (if newPl (setq created (cons newPl created)))
              )
              (setq allSegs (append allSegs (_A2P-EdgeToOcsSegs e norm tol)))
            )
          )

          ;; Clean up all temporary exploded edges and region copy
          (foreach e tempEnts
            (if (and e (entget e))
              (vl-catch-all-apply 'entdel (list e))
            )
          )

          ;; Chain remaining segments into closed loops and emit LWPOLYLINEs
          (if allSegs
            (progn
              (setq loops (_A2P-ChainSegsToLoops allSegs 1e-3))
              (foreach lp loops
                (setq newPl (_A2P-MakeLwPolyFromSegs (car lp) (cdr lp) norm elev props))
                (if newPl (setq created (cons newPl created)))
              )
            )
          )
          (reverse created)
        )
      )
    )
  )
)

;; _A2P-ConvertHatch - Generates closed LWPOLYLINE(s) from HATCH boundaries
;; Converts any generated SPLINE/ELLIPSE/CIRCLE/REGION boundaries to arc-fitted LWPOLYLINEs.
(defun _A2P-ConvertHatch (ent tol layMode
                          / srcEd prevLast genEnts created gEnt gType newPl subPls)
  (setq srcEd    (entget ent)
        prevLast (entlast)
        created  nil)
  (vl-catch-all-apply 'command (list "_.HATCHGENERATEBOUNDARY" ent ""))
  (setq genEnts (_A2P-CollectAfter prevLast))
  (foreach gEnt genEnts
    (if (entget gEnt)
      (progn
        (setq gType (cdr (assoc 0 (entget gEnt))))
        (cond
          ((= gType "LWPOLYLINE")
           (_A2P-ApplyProps gEnt srcEd layMode)
           (setq created (cons gEnt created))
          )
          ((or (= gType "SPLINE") (= gType "ELLIPSE"))
           (setq newPl (_A2P-ConvertSplineOrEllipse gEnt srcEd tol layMode))
           (if newPl
             (progn
               (vl-catch-all-apply 'entdel (list gEnt))
               (setq created (cons newPl created))
             )
             (progn
               (_A2P-ApplyProps gEnt srcEd layMode)
               (setq created (cons gEnt created))
             )
           )
          )
          ((= gType "CIRCLE")
           (setq newPl (_A2P-ConvertCircle gEnt srcEd layMode))
           (if newPl
             (progn
               (vl-catch-all-apply 'entdel (list gEnt))
               (setq created (cons newPl created))
             )
           )
          )
          ((= gType "REGION")
           (setq subPls (_A2P-ConvertRegion gEnt tol layMode))
           (if subPls
             (progn
               (vl-catch-all-apply 'entdel (list gEnt))
               (foreach p subPls
                 (_A2P-ApplyProps p srcEd layMode)
                 (setq created (cons p created))
               )
             )
           )
          )
          (t
           (_A2P-ApplyProps gEnt srcEd layMode)
           (setq created (cons gEnt created))
          )
        )
      )
    )
  )
  (reverse created)
)

;; _A2P-HasXClipP - Returns T if INSERT entity has an ACAD_FILTER -> SPATIAL clip boundary
(defun _A2P-HasXClipP (ent / ed xDict fDict spRec)
  (and ent
       (setq ed (entget ent))
       (= (cdr (assoc 0 ed)) "INSERT")
       (setq xDict (cdr (assoc 360 (member '(102 . "{ACAD_XDICTIONARY") ed))))
       (setq fDict (cdr (assoc -1 (dictsearch xDict "ACAD_FILTER"))))
       (setq spRec (dictsearch fDict "SPATIAL"))
       (assoc 10 spRec)
  )
)

;; _A2P-ConvertXClip - Generates LWPOLYLINE from a clipped INSERT / XREF boundary
(defun _A2P-ConvertXClip (ent layMode / srcEd prevLast genEnts created gEnt)
  (if (not (_A2P-HasXClipP ent))
    nil
    (progn
      (setq srcEd    (entget ent)
            prevLast (entlast)
            created  nil)
      (vl-catch-all-apply 'command (list "_.XCLIP" ent "" "_P"))
      (setq genEnts (_A2P-CollectAfter prevLast))
      (foreach gEnt genEnts
        (if (entget gEnt)
          (progn
            (_A2P-ApplyProps gEnt srcEd layMode)
            (setq created (cons gEnt created))
          )
        )
      )
      (reverse created)
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 4. MAIN COMMAND: ANY2PL (Alias: 2PL)
;;; --------------------------------------------------------------------------

;; ANY2PL : Universal Entity-to-LWPOLYLINE Converter
;; Supports: SPLINE (NURBS -> arcs), ELLIPSE (-> arcs), 3DPOLYLINE (-> LWPOLYLINE),
;;           REGION (-> closed loops + arcs), HATCH (-> closed loops + arcs),
;;           XCLIP (clipped INSERT/XREF -> clip polyline).
(defun c:ANY2PL ( / *error* oldCmd ssFilter ss i ent ed eType ents done tol deleteOrig layMode
                    inp newTol createdList createdCount convertedCount deletedCount
                    skippedUnclipped skippedLockedDel skippedFailed resPl msgParts )
  ;; 1. Localized Error Handler & Safe Stack Reset
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[ANY2PL] Error: " msg))
    )
    (princ)
  )

  ;; 2. Save drafting environment
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 3. Initialize session-remembered defaults
  (if (not (and (boundp '*CadSetup-Any2Pl-Tol*)
                (numberp *CadSetup-Any2Pl-Tol*)
                (> *CadSetup-Any2Pl-Tol* 0.0)))
    (setq *CadSetup-Any2Pl-Tol* 0.5)
  )
  (if (not (boundp '*CadSetup-Any2Pl-Delete*))
    (setq *CadSetup-Any2Pl-Delete* nil) ;; Default: Keep originals
  )
  (if (not (and (boundp '*CadSetup-Any2Pl-Layer*)
                (member *CadSetup-Any2Pl-Layer* '(SOURCE CURRENT))))
    (setq *CadSetup-Any2Pl-Layer* 'SOURCE)
  )

  ;; 4. Support Pickfirst pre-selection or prompt for supported entities
  ;; Match SPLINE, ELLIPSE, REGION, HATCH, INSERT, or 3D POLYLINE (DXF 70 bit 8)
  (setq ssFilter
    '((-4 . "<OR")
        (0 . "SPLINE,ELLIPSE,REGION,HATCH,INSERT")
        (-4 . "<AND")
          (0 . "POLYLINE")
          (-4 . "&")
          (70 . 8)
        (-4 . "AND>")
      (-4 . "OR>"))
  )
  (setq ss (ssget "_I" ssFilter))
  (if (not ss)
    (progn
      (princ "\nSelect splines, ellipses, 3D polylines, regions, hatches, or XCLIP blocks/XREFs: ")
      (setq ss (ssget ssFilter))
    )
  )

  (if (and ss (> (sslength ss) 0))
    (progn
      (sssetfirst nil nil)
      (setq i 0 ents nil)
      (while (< i (sslength ss))
        (setq ents (cons (ssname ss i) ents)
              i    (1+ i))
      )
      (setq ents (reverse ents))

      ;; 5. Interactive Options Loop (Enter runs immediately; number sets tolerance & runs)
      (setq done nil)
      (while (not done)
        (setq tol        *CadSetup-Any2Pl-Tol*
              deleteOrig *CadSetup-Any2Pl-Delete*
              layMode    *CadSetup-Any2Pl-Layer*)
        (initget 6 "Tolerance Delete Keep Layer")
        (setq inp
          (getreal
            (strcat
              "\n[ANY2PL] ArcTol=" (rtos tol 2 4)
              " | Original=" (if deleteOrig "Delete" "Keep")
              " | Layer=" (if (eq layMode 'SOURCE) "Source" "Current")
              " — Enter tol or [Tolerance/Delete/Keep/Layer] <Run>: "
            )
          )
        )
        (cond
          ((null inp)
           (setq done T)
          )
          ((numberp inp)
           (setq *CadSetup-Any2Pl-Tol* inp
                 done T)
          )
          ((= inp "Tolerance")
           (initget 6)
           (setq newTol (getreal (strcat "\nMax arc deviation tolerance in drawing units <"
                                         (rtos *CadSetup-Any2Pl-Tol* 2 4) ">: ")))
           (if (and (numberp newTol) (> newTol 0.0))
             (setq *CadSetup-Any2Pl-Tol* newTol)
           )
          )
          ((= inp "Delete")
           (setq *CadSetup-Any2Pl-Delete* T)
          )
          ((= inp "Keep")
           (setq *CadSetup-Any2Pl-Delete* nil)
          )
          ((= inp "Layer")
           (setq *CadSetup-Any2Pl-Layer*
             (if (eq *CadSetup-Any2Pl-Layer* 'SOURCE) 'CURRENT 'SOURCE))
          )
        )
      )

      ;; 6. Batch Conversion inside Atomic Undo Transaction
      (setq tol              *CadSetup-Any2Pl-Tol*
            deleteOrig       *CadSetup-Any2Pl-Delete*
            layMode          *CadSetup-Any2Pl-Layer*
            convertedCount   0
            createdCount     0
            deletedCount     0
            skippedUnclipped 0
            skippedLockedDel 0
            skippedFailed    0)

      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

      (foreach ent ents
        (if (setq ed (entget ent))
          (progn
            (setq eType       (cdr (assoc 0 ed))
                  createdList nil)
            (cond
              ((or (= eType "SPLINE") (= eType "ELLIPSE"))
               (if (setq resPl (_A2P-ConvertSplineOrEllipse ent ed tol layMode))
                 (setq createdList (list resPl))
               )
              )
              ((= eType "POLYLINE")
               (if (setq resPl (_A2P-Convert3dPoly ent ed layMode))
                 (setq createdList (list resPl))
               )
              )
              ((= eType "REGION")
               (setq createdList (_A2P-ConvertRegion ent tol layMode))
              )
              ((= eType "HATCH")
               (setq createdList (_A2P-ConvertHatch ent tol layMode))
              )
              ((= eType "INSERT")
               (if (_A2P-HasXClipP ent)
                 (setq createdList (_A2P-ConvertXClip ent layMode))
                 (setq skippedUnclipped (1+ skippedUnclipped))
               )
              )
            )

            (if createdList
              (progn
                (setq convertedCount (1+ convertedCount)
                      createdCount   (+ createdCount (length createdList)))
                (if deleteOrig
                  (if (_A2P-IsLayerLockedP ed)
                    (setq skippedLockedDel (1+ skippedLockedDel))
                    (if (not (vl-catch-all-error-p (vl-catch-all-apply 'entdel (list ent))))
                      (setq deletedCount (1+ deletedCount))
                    )
                  )
                )
              )
              (if (not (and (= eType "INSERT") (not (_A2P-HasXClipP ent))))
                (setq skippedFailed (1+ skippedFailed))
              )
            )
          )
        )
      )

      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

      ;; 7. Summary Report
      (setq msgParts
        (strcat "\n[ANY2PL] Converted " (itoa convertedCount) " object(s) -> "
                (itoa createdCount) " LWPOLYLINE(s) "
                "(ArcTol=" (rtos tol 2 4)
                ", Layer=" (if (eq layMode 'SOURCE) "Source" "Current")
                (if deleteOrig
                  (strcat ", Deleted=" (itoa deletedCount))
                  ", Originals kept")
                ")."))
      (if (> skippedUnclipped 0)
        (setq msgParts (strcat msgParts " (" (itoa skippedUnclipped) " unclipped block/XREF skipped.)"))
      )
      (if (> skippedLockedDel 0)
        (setq msgParts (strcat msgParts " (" (itoa skippedLockedDel) " original(s) on locked layer kept.)"))
      )
      (if (> skippedFailed 0)
        (setq msgParts (strcat msgParts " (" (itoa skippedFailed) " failed/unsupported skipped.)"))
      )
      (princ msgParts)
    )
    (princ "\n[ANY2PL] No supported objects selected.")
  )

  ;; 8. Restore drafting environment
  (setvar "CMDECHO" oldCmd)
  (princ)
)

(if *CadSetup-Debug*
  (princ "\n[11_PolyConverter.lsp] Universal entity-to-LWPOLYLINE converter (ANY2PL) loaded.")
)
(princ)
