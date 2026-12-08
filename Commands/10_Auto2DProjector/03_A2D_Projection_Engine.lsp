;;; ============================================================================
;;; 03_A2D_Projection_Engine.lsp - Layer Setup, Primitives & Color-Preserving Native SOLPROF
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 3 - 2D Projection Toolset Seam
;;; ============================================================================

(vl-load-com)
;;; ----------------------------------------------------------------------------
;;; SECTION 6: PURE NATIVE AUTOCAD 2D PROJECTION, COLOR MATCHING, SECTION & XCLIP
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

(defun draft:ensure-layers (doc / layers spec lay ltName lw lwtEnum aci isPlot zoneLayExisted)
  (draft:ensure-linetype doc "HIDDEN")
  (draft:ensure-linetype doc "CENTER")
  (draft:ensure-linetype doc "DASHED")
  (setq layers         (vla-get-Layers doc)
        zoneLayExisted (not (null (tblsearch "LAYER" (a2d:layer-name "ZONE")))))

  (foreach spec
    (if (and (boundp '*A2D-LAYERS*) *A2D-LAYERS*)
      *A2D-LAYERS*
      '(("VISIBLE"   "A2D-VISIBLE"   4   "0;110;150"   "Continuous" 25 1 1 "Visible")
        ("HIDDEN"    "A2D-HIDDEN"    9   "110;115;120" "HIDDEN"     15 1 1 "Hidden")
        ("ELEVATION" "A2D-ELEVATION" 8   "200;200;200" "Continuous"  5 1 1 "Elevation Solid Color Fills")
        ("SECTION"   "A2D-SECTION"   3   "0;120;50"    "Continuous" 30 1 1 "Section Cut Face Boundaries and Hatching")
        ("DETAIL"  "A2D-DETAIL"  4   "0;127;95"    "DASHED"     18 1 1 "Popup Detail Callout Frames")
        ("CUTLINE" "A2D-CUTLINE" 1   "180;0;0"     "CENTER"     35 1 1 "Cutline")
        ("DIM"     "A2D-DIM"     20  "180;75;0"    "Continuous" 18 1 1 "Dimensions")
        ("LEDR"    "A2D-LEDR"    252 "80;80;80"    "Continuous" 15 1 1 "Leaders")
        ("ANNO"    "A2D-ANNO"    2   "170;115;0"   "Continuous" 25 1 1 "Annotations")
        ("BORDER"  "A2D-BORDER"  7   "0;0;0"       "Continuous" 35 1 0 "Border")
        ("TITLE"   "A2D-TITLE"   3   "0;120;50"    "Continuous" 35 1 0 "Titleblock")
        ("VPFRAME" "A2D-VPFRAME" 250 "30;30;30"    "Continuous"  5 0 1 "VPFrame")
        ("STAGE"   "A2D-STAGE"   6   "200;80;200"  "Continuous" 25 0 1 "Stage")
        ("ZONE"    "A2D-ZONE"    40  "245;185;60"  "DASHED"     18 0 1 "Zone Boxes"))
    )
    (setq aci    (nth 2 spec)
          ltName (nth 4 spec)
          lw     (nth 5 spec)
          isPlot (= (nth 6 spec) 1))
    (if (and ltName (/= (strcase ltName) "CONTINUOUS"))
      (draft:ensure-linetype doc ltName)
    )
    (setq lay (vl-catch-all-apply 'vla-Add (list layers (nth 1 spec))))
    (if (and lay (not (vl-catch-all-error-p lay)))
      (progn
        (vl-catch-all-apply 'vla-put-Color (list lay aci))
        (if ltName
          (vl-catch-all-apply 'vla-put-Linetype (list lay ltName))
        )
        (if (and (numberp lw) (> lw 0))
          (vl-catch-all-apply 'vla-put-Lineweight (list lay (fix lw)))
        )
        (vl-catch-all-apply 'vla-put-Plottable (list lay (if isPlot :vlax-true :vlax-false)))
      )
    )
  )
  (draft:set-layer-transparency (a2d:layer-name "HIDDEN")    (a2d:cfg-or 'hidden-transparency 90))
  (draft:set-layer-transparency (a2d:layer-name "ELEVATION") (a2d:cfg-or 'elev-fill-transparency 50))
  ;; Guarantee A2D-ZONE layer exists even if an older A2D_Layers.csv lacked a ZONE row
  (if (null (tblsearch "LAYER" (a2d:layer-name "ZONE")))
    (progn
      (setq lay (vl-catch-all-apply 'vla-Add (list layers (a2d:layer-name "ZONE"))))
      (if (and lay (not (vl-catch-all-error-p lay)))
        (progn
          (vl-catch-all-apply 'vla-put-Color      (list lay 40))
          (vl-catch-all-apply 'vla-put-Linetype   (list lay "DASHED"))
          (vl-catch-all-apply 'vla-put-Lineweight (list lay 18))
          (vl-catch-all-apply 'vla-put-Plottable  (list lay :vlax-false))
        )
      )
    )
  )
  (draft:hide-vpframe-layer doc)
  ;; Hide A2D-ZONE automatically when first created, while respecting manual ON/OFF on later runs
  (if (not zoneLayExisted)
    (draft:hide-zone-layer doc)
  )
)

;; Apply AutoCAD native Layer Transparency (0..90%) via AcCmTransparency XData (zero command echo)
;; and enable TRANSPARENCYDISPLAY when > 0 so pastel elevation fills render immediately.
(defun draft:set-layer-transparency (layName pct / trPct layEnt ed alpha trCode xd newEd)
  (setq trPct  (max 0 (min 90 (if (numberp pct) (fix pct) 0)))
        layEnt (if layName (tblobjname "LAYER" layName) nil))
  (if layEnt
    (progn
      (regapp "AcCmTransparency")
      (setq ed (entget layEnt '("AcCmTransparency")))
      (if (> trPct 0)
        (progn
          (setq alpha  (max 25 (min 255 (fix (+ 0.5 (* 255.0 (/ (- 100.0 (float trPct)) 100.0))))))
                trCode (logior 33554432 alpha)
                xd     (list -3 (list "AcCmTransparency" (cons 1071 trCode)))
                newEd  (if (assoc -3 ed) (subst xd (assoc -3 ed) ed) (append ed (list xd))))
          (entmod newEd)
          (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
        )
        (if (assoc -3 ed)
          (entmod (subst (list -3 '("AcCmTransparency")) (assoc -3 ed) ed))
        )
      )
    )
  )
)

;; Set AutoCAD DrawOrder (MoveToTop / MoveToBottom) on a space's ACAD_SORTENTS table
(defun draft:set-draw-order (space objList toTopP / live extDict sortTbl n sa i obj)
  (setq live (vl-remove-if-not 'util:live-vla-p objList))
  (if (and live (util:live-vla-p space))
    (progn
      (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list space)))
      (if (and extDict (not (vl-catch-all-error-p extDict)))
        (progn
          (setq sortTbl (vl-catch-all-apply 'vla-GetObject (list extDict "ACAD_SORTENTS")))
          (if (or (null sortTbl) (vl-catch-all-error-p sortTbl))
            (setq sortTbl (vl-catch-all-apply 'vla-AddObject (list extDict "ACAD_SORTENTS" "AcDbSortentsTable")))
          )
          (if (and sortTbl (not (vl-catch-all-error-p sortTbl)))
            (progn
              (setq n  (length live)
                    sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n)))
                    i  0)
              (foreach obj live
                (vlax-safearray-put-element sa i obj)
                (setq i (1+ i))
              )
              (if toTopP
                (vl-catch-all-apply 'vla-MoveToTop (list sortTbl sa))
                (vl-catch-all-apply 'vla-MoveToBottom (list sortTbl sa))
              )
            )
          )
        )
      )
    )
  )
)

;; Turn A2D-VPFRAME layer OFF so Model Space frames and Paper Space viewport borders
;; never clutter drawings while viewport contents & A2D_VIEW_META remain 100% active.
(defun draft:hide-vpframe-layer (doc / layEnt layObj curLay)
  (setq curLay (strcase (getvar "CLAYER")))
  (if (= curLay (strcase (a2d:layer-name "VPFRAME")))
    (vl-catch-all-apply 'setvar (list "CLAYER" "0"))
  )
  (if (setq layEnt (tblobjname "LAYER" (a2d:layer-name "VPFRAME")))
    (progn
      (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
      (if (util:live-vla-p layObj)
        (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-false))
      )
    )
  )
)

;; Turn A2D-ZONE layer OFF when first created (non-plotting 3-level zone boxes hidden by default).
(defun draft:hide-zone-layer (doc / layEnt layObj curLay)
  (setq curLay (strcase (getvar "CLAYER")))
  (if (= curLay (strcase (a2d:layer-name "ZONE")))
    (vl-catch-all-apply 'setvar (list "CLAYER" "0"))
  )
  (if (setq layEnt (tblobjname "LAYER" (a2d:layer-name "ZONE")))
    (progn
      (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
      (if (util:live-vla-p layObj)
        (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-false))
      )
    )
  )
)

;; Normalize a single-color SOLPROF block definition: keep sub-entities on Layer "0"
;; with Linetype "ByLayer" (so A2D-VISIBLE / A2D-HIDDEN controls linetype & visibility)
;; while applying the owning solid's explicit color (ACI or RGB TrueColor).
(defun draft:normalize-block-def-colored (doc blkName colorSpec / bEnt subEnt ed oType vlaSub)
  (setq bEnt (tblobjname "BLOCK" blkName))
  (if bEnt
    (progn
      (setq subEnt (entnext bEnt))
      (while subEnt
        (setq ed    (entget subEnt)
              oType (if ed (cdr (assoc 0 ed)) ""))
        (if (not (member oType '("VERTEX" "SEQEND" "ENDBLK")))
          (progn
            (setq vlaSub (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
            (if (and vlaSub (not (vl-catch-all-error-p vlaSub)))
              (progn
                (vl-catch-all-apply 'vla-put-Layer (list vlaSub "0"))
                (vl-catch-all-apply 'vla-put-Linetype (list vlaSub "ByLayer"))
                (if (vl-consp colorSpec)
                  (color:apply-vla vlaSub colorSpec)
                  (vl-catch-all-apply 'vla-put-Color (list vlaSub acByLayer))
                )
              )
            )
          )
        )
        (setq subEnt (entnext subEnt))
      )
    )
  )
)

;; Pure-DXF 3D Curve Sampler (ZERO vlax-curve-* COM calls - 100% safe on block-def sub-entities & ISO splines)
(defun geom:sample-curve-3pts (entName / ed oName ptA ptB ctr rad norm a1 a2 ang
                                         majVec minVec ratio p1 p2 deg knots ctrlPts wgts fitPts
                                         uLo uHi item elev verts n)
  (setq ed    (if entName (entget entName) nil)
        oName (if ed (cdr (assoc 0 ed)) ""))
  (cond
    ((= oName "LINE")
      (setq ptA (cdr (assoc 10 ed)) ptB (cdr (assoc 11 ed)))
      (if (and (vl-consp ptA) (vl-consp ptB))
        (list (v+ ptA (v* (v- ptB ptA) 0.21))
              (v* (v+ ptA ptB) 0.50)
              (v+ ptA (v* (v- ptB ptA) 0.79)))
        nil
      )
    )
    ((= oName "CIRCLE")
      (setq ctr  (cdr (assoc 10 ed))
            rad  (cdr (assoc 40 ed))
            norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
      (if (and (vl-consp ctr) (numberp rad) (> rad 1e-8))
        (list (trans (list (+ (car ctr) rad) (cadr ctr) (caddr ctr)) norm 0)
              (trans (list (+ (car ctr) (* rad (cos 2.0943951))) (+ (cadr ctr) (* rad (sin 2.0943951))) (caddr ctr)) norm 0)
              (trans (list (+ (car ctr) (* rad (cos 4.1887902))) (+ (cadr ctr) (* rad (sin 4.1887902))) (caddr ctr)) norm 0))
        nil
      )
    )
    ((= oName "ARC")
      (setq ctr  (cdr (assoc 10 ed))
            rad  (cdr (assoc 40 ed))
            a1   (cdr (assoc 50 ed))
            a2   (cdr (assoc 51 ed))
            norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
      (if (and (vl-consp ctr) (numberp rad) (> rad 1e-8) (numberp a1) (numberp a2))
        (progn
          (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
          (mapcar
            (function (lambda (f)
              (setq ang (+ a1 (* f (- a2 a1))))
              (trans (list (+ (car ctr) (* rad (cos ang)))
                           (+ (cadr ctr) (* rad (sin ang)))
                           (caddr ctr))
                     norm 0)))
            '(0.21 0.50 0.79))
        )
        nil
      )
    )
    ((= oName "ELLIPSE")
      (setq ctr    (cdr (assoc 10 ed))
            majVec (cdr (assoc 11 ed))
            ratio  (cdr (assoc 40 ed))
            p1     (cdr (assoc 41 ed))
            p2     (cdr (assoc 42 ed))
            norm   (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
      (if (and (vl-consp ctr) (vl-consp majVec) (numberp ratio) (numberp p1) (numberp p2))
        (progn
          (setq minVec (v* (vcross (vnorm norm) majVec) ratio))
          (if (<= p2 p1) (setq p2 (+ p2 (* 2.0 pi))))
          (mapcar
            (function (lambda (f)
              (setq ang (+ p1 (* f (- p2 p1))))
              (v+ ctr (v+ (v* majVec (cos ang)) (v* minVec (sin ang))))))
            '(0.21 0.50 0.79))
        )
        nil
      )
    )
    ((= oName "SPLINE")
      (setq deg (cdr (assoc 71 ed))
            knots nil ctrlPts nil wgts nil fitPts nil)
      (foreach item ed
        (cond
          ((= (car item) 40) (setq knots   (cons (float (cdr item)) knots)))
          ((= (car item) 10) (setq ctrlPts (cons (cdr item) ctrlPts)))
          ((= (car item) 41) (setq wgts    (cons (float (cdr item)) wgts)))
          ((= (car item) 11) (setq fitPts  (cons (cdr item) fitPts)))
        )
      )
      (setq knots   (reverse knots)
            ctrlPts (reverse ctrlPts)
            wgts    (if wgts (reverse wgts) nil)
            fitPts  (reverse fitPts))
      (cond
        ((and (numberp deg) (> deg 0) ctrlPts (>= (length knots) (+ (length ctrlPts) deg 1)))
          (setq uLo (nth deg knots)
                uHi (nth (length ctrlPts) knots))
          (mapcar
            (function (lambda (f)
              (math:bspline-eval-pt deg knots ctrlPts wgts (+ uLo (* f (- uHi uLo))))))
            '(0.21 0.50 0.79))
        )
        ((>= (length fitPts) 3)
          (list (car fitPts) (nth (/ (length fitPts) 2) fitPts) (last fitPts))
        )
        (fitPts fitPts)
        ((>= (length ctrlPts) 2)
          (list (car ctrlPts) (v* (v+ (car ctrlPts) (last ctrlPts)) 0.5) (last ctrlPts))
        )
        (T ctrlPts)
      )
    )
    ((= oName "LWPOLYLINE")
      (setq elev  (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
            norm  (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
            verts nil)
      (foreach item ed
        (if (= (car item) 10)
          (setq verts (cons (trans (list (cadr item) (caddr item) elev) norm 0) verts))
        )
      )
      (setq verts (reverse verts) n (length verts))
      (cond
        ((>= n 3) (list (car verts) (nth (/ n 2) verts) (last verts)))
        ((= n 2)  (list (v+ (car verts) (v* (v- (cadr verts) (car verts)) 0.21))
                        (v* (v+ (car verts) (cadr verts)) 0.50)
                        (v+ (car verts) (v* (v- (cadr verts) (car verts)) 0.79))))
        (T verts)
      )
    )
    ((member oName '("VERTEX" "SEQEND" "ENDBLK" "POINT")) nil)
    ((assoc 10 ed) (list (cdr (assoc 10 ed))))
    (T nil)
  )
)

;; Convert an exploded Z=0 reference curve VLA entity into a pure-LISP 2D matching record
;; Format: (list minX minY maxX maxY kind payload)
;; Eliminates ALL vlax-curve-getClosestPointTo COM calls during SOLPROF colorization!
(defun geom:curve-to-2d-rec (cObj cMinX cMinY cMaxX cMaxY /
                             en ed oName p1 p2 ctr rad norm a1 a2 ang majVec minVec ratio
                             deg knots ctrlPts wgts elev verts pts i nSegs pt item)
  (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list cObj)))
  (if (or (null en) (vl-catch-all-error-p en)
          (< (max (- cMaxX cMinX) (- cMaxY cMinY)) 1e-6))
    nil
    (progn
      (setq ed    (entget en)
            oName (if ed (cdr (assoc 0 ed)) ""))
      (cond
        ((= oName "LINE")
          (setq p1 (cdr (assoc 10 ed)) p2 (cdr (assoc 11 ed)))
          (if (and (vl-consp p1) (vl-consp p2))
            (list cMinX cMinY cMaxX cMaxY 'LINE
                  (list (float (car p1)) (float (cadr p1)) (float (car p2)) (float (cadr p2))))
            nil
          )
        )
        ((= oName "CIRCLE")
          (setq ctr  (cdr (assoc 10 ed))
                rad  (cdr (assoc 40 ed))
                norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
          (if (and (vl-consp ctr) (numberp rad) (> rad 1e-6))
            (progn
              (setq pt (trans ctr norm 0))
              (list cMinX cMinY cMaxX cMaxY 'CIRCLE
                    (list (float (car pt)) (float (cadr pt)) (float rad)))
            )
            nil
          )
        )
        ((= oName "ARC")
          (setq ctr  (cdr (assoc 10 ed))
                rad  (cdr (assoc 40 ed))
                a1   (cdr (assoc 50 ed))
                a2   (cdr (assoc 51 ed))
                norm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
          (if (and (vl-consp ctr) (numberp rad) (> rad 1e-6) (numberp a1) (numberp a2))
            (progn
              (if (<= a2 a1) (setq a2 (+ a2 (* 2.0 pi))))
              (setq nSegs 12 i 0 pts nil)
              (while (<= i nSegs)
                (setq ang (+ a1 (* (- a2 a1) (/ (float i) (float nSegs))))
                      pt  (trans (list (+ (car ctr) (* rad (cos ang)))
                                       (+ (cadr ctr) (* rad (sin ang)))
                                       (caddr ctr))
                                 norm 0)
                      pts (cons (list (float (car pt)) (float (cadr pt))) pts)
                      i   (1+ i))
              )
              (list cMinX cMinY cMaxX cMaxY 'POLY (reverse pts))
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
              (setq nSegs 16 i 0 pts nil)
              (while (<= i nSegs)
                (setq ang (+ a1 (* (- a2 a1) (/ (float i) (float nSegs))))
                      pt  (v+ ctr (v+ (v* majVec (cos ang)) (v* minVec (sin ang))))
                      pts (cons (list (float (car pt)) (float (cadr pt))) pts)
                      i   (1+ i))
              )
              (list cMinX cMinY cMaxX cMaxY 'POLY (reverse pts))
            )
            nil
          )
        )
        ((= oName "SPLINE")
          (setq deg (cdr (assoc 71 ed))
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
                    nSegs 14 i 0 pts nil)
              (while (<= i nSegs)
                (setq pt  (math:bspline-eval-pt deg knots ctrlPts wgts
                            (+ a1 (* (- a2 a1) (/ (float i) (float nSegs)))))
                      pts (cons (list (float (car pt)) (float (cadr pt))) pts)
                      i   (1+ i))
              )
              (list cMinX cMinY cMaxX cMaxY 'POLY (reverse pts))
            )
            (if (>= (length ctrlPts) 2)
              (list cMinX cMinY cMaxX cMaxY 'POLY
                    (mapcar (function (lambda (p) (list (float (car p)) (float (cadr p))))) ctrlPts))
              nil
            )
          )
        )
        ((= oName "LWPOLYLINE")
          (setq elev  (if (assoc 38 ed) (cdr (assoc 38 ed)) 0.0)
                norm  (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0))
                verts nil)
          (foreach item ed
            (if (= (car item) 10)
              (progn
                (setq pt (trans (list (cadr item) (caddr item) elev) norm 0))
                (setq verts (cons (list (float (car pt)) (float (cadr pt))) verts))
              )
            )
          )
          (if (>= (length verts) 2)
            (list cMinX cMinY cMaxX cMaxY 'POLY (reverse verts))
            nil
          )
        )
        (T nil)
      )
    )
  )
)

;; Pure-LISP 2D point-to-curve-record distance
(defun geom:pt-rec-dist2d (pt rec / px py kind pay bestD pA pB d)
  (setq px   (float (car pt))
        py   (float (cadr pt))
        kind (nth 4 rec)
        pay  (nth 5 rec))
  (cond
    ((= kind 'LINE)
      (geom:pt-seg-dist2d px py (nth 0 pay) (nth 1 pay) (nth 2 pay) (nth 3 pay))
    )
    ((= kind 'CIRCLE)
      (abs (- (vdist2d (list px py) (list (nth 0 pay) (nth 1 pay))) (nth 2 pay)))
    )
    ((= kind 'POLY)
      (setq bestD 1e30 pA (car pay))
      (foreach pB (cdr pay)
        (setq d (geom:pt-seg-dist2d px py (car pA) (cadr pA) (car pB) (cadr pB)))
        (if (< d bestD) (setq bestD d))
        (setq pA pB)
      )
      bestD
    )
    (T 1e30)
  )
)

;; Project a 3D solid's 8 WCS bounding-box corners into view basis (u, v, w)
;; Returns: (list minU maxU minV maxV minW maxW) where +W points toward camera.
(defun geom:solid-proj-box (solidObj origin basis / bb p1 p2 xs ys zs x y z
                                                    rel u v w minU maxU minV maxV minW maxW)
  (setq bb (geom:get-bbox solidObj))
  (if (null bb)
    nil
    (progn
      (setq p1 (car bb) p2 (cadr bb)
            xs (list (car p1) (car p2))
            ys (list (cadr p1) (cadr p2))
            zs (list (caddr p1) (caddr p2))
            minU nil)
      (foreach x xs
        (foreach y ys
          (foreach z zs
            (setq rel (v- (list x y z) origin)
                  u   (vdot rel (car basis))
                  v   (vdot rel (cadr basis))
                  w   (vdot rel (caddr basis)))
            (if (null minU)
              (setq minU u maxU u minV v maxV v minW w maxW w)
              (setq minU (min minU u) maxU (max maxU u)
                    minV (min minV v) maxV (max maxV v)
                    minW (min minW w) maxW (max maxW w))
            )
          )
        )
      )
      (list minU maxU minV maxV minW maxW)
    )
  )
)

;; Compute view-space depth score of a color group at 2D midpoint (mx, my)
;; Visible curves prefer frontmost solid (highest maxW); hidden prefer occluded (lowest maxW).
(defun geom:group-depth-at-pt (solidBoxes mx my tol isHidden / hitW allW sb)
  (setq hitW nil allW nil)
  (foreach sb solidBoxes
    (setq allW (cons (nth 5 sb) allW))
    (if (and (<= (- (nth 0 sb) tol) mx) (>= (+ (nth 1 sb) tol) mx)
             (<= (- (nth 2 sb) tol) my) (>= (+ (nth 3 sb) tol) my))
      (setq hitW (cons (nth 5 sb) hitW))
    )
  )
  (if hitW
    (if isHidden (apply 'min hitW) (apply 'max hitW))
    (if allW
      (if isHidden (- (apply 'min allW) 1e6) (- (apply 'max allW) 1e6))
      0.0
    )
  )
)

;; Test whether all 2D sample points pts2d lie within 'tol' of color group's reference curves
;; Pure-LISP analytical distance (zero vlax-curve-getClosestPointTo COM calls)
(defun geom:pts-match-curve-index (pts2d qx1 qy1 qx2 qy2 overallBB curveRecs tol /
                                   matched rec ok pt d ptOk)
  (if (or (null curveRecs)
          (null overallBB)
          (< (+ (nth 2 overallBB) tol) qx1)
          (> (- (nth 0 overallBB) tol) qx2)
          (< (+ (nth 3 overallBB) tol) qy1)
          (> (- (nth 1 overallBB) tol) qy2))
    nil
    (progn
      ;; Fast path: single reference curve covers all sample points
      (setq matched nil)
      (foreach rec curveRecs
        (if (and (not matched)
                 (<= (- (nth 0 rec) tol) qx1) (>= (+ (nth 2 rec) tol) qx2)
                 (<= (- (nth 1 rec) tol) qy1) (>= (+ (nth 3 rec) tol) qy2))
          (progn
            (setq ok T)
            (foreach pt pts2d
              (if ok
                (if (> (geom:pt-rec-dist2d pt rec) tol)
                  (setq ok nil)
                )
              )
            )
            (if ok (setq matched T))
          )
        )
      )
      ;; Fallback path: collinear split edges (each sample point matches some curve in group)
      (if (not matched)
        (progn
          (setq ok T)
          (foreach pt pts2d
            (if ok
              (progn
                (setq ptOk nil)
                (foreach rec curveRecs
                  (if (and (not ptOk)
                           (<= (- (nth 0 rec) tol) (car pt))  (>= (+ (nth 2 rec) tol) (car pt))
                           (<= (- (nth 1 rec) tol) (cadr pt)) (>= (+ (nth 3 rec) tol) (cadr pt)))
                    (if (<= (geom:pt-rec-dist2d pt rec) tol)
                      (setq ptOk T)
                    )
                  )
                )
                (if (not ptOk) (setq ok nil))
              )
            )
          )
          (setq matched ok)
        )
      )
      matched
    )
  )
)

;; Colorize every sub-entity inside an occluded SOLPROF block definition using
;; per-color-group reference curve matching + camera-depth tie-breaking.
(defun draft:colorize-solprof-block (doc blkName isHidden origin basis grpRefList tol /
                                     bEnt subEnt ed oType vlaSub pts3d pts2d pt qx1 qy1 qx2 qy2
                                     midPt mx my matches grp bestColor bestZ dScore
                                     fallbackColor fallbackZ sb)
  (setq bEnt (tblobjname "BLOCK" blkName))
  (if bEnt
    (progn
      (setq subEnt (entnext bEnt))
      (while subEnt
        (setq ed    (entget subEnt)
              oType (if ed (cdr (assoc 0 ed)) ""))
        (if (not (member oType '("VERTEX" "SEQEND" "ENDBLK")))
          (progn
            (setq vlaSub (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
            (if (and vlaSub (not (vl-catch-all-error-p vlaSub)))
              (progn
                (vl-catch-all-apply 'vla-put-Layer (list vlaSub "0"))
                (vl-catch-all-apply 'vla-put-Linetype (list vlaSub "ByLayer"))

                (setq pts3d (geom:sample-curve-3pts subEnt)
                      bestColor nil)
                (if pts3d
                  (progn
                    (setq pts2d (mapcar (function (lambda (p) (math:project-pt-2d p origin basis))) pts3d)
                          qx1   (car (car pts2d))  qx2 qx1
                          qy1   (cadr (car pts2d)) qy2 qy1)
                    (foreach pt (cdr pts2d)
                      (setq qx1 (min qx1 (car pt))  qx2 (max qx2 (car pt))
                            qy1 (min qy1 (cadr pt)) qy2 (max qy2 (cadr pt)))
                    )
                    (setq midPt (nth (/ (length pts2d) 2) pts2d)
                          mx    (car midPt)
                          my    (cadr midPt))

                    ;; 1. Exact curve match against per-color-group SOLPROF references
                    (setq matches nil)
                    (foreach grp grpRefList
                      (if (geom:pts-match-curve-index
                            pts2d qx1 qy1 qx2 qy2 (nth 2 grp) (nth 3 grp) tol)
                        (setq matches (cons grp matches))
                      )
                    )
                    (if matches
                      (progn
                        (setq bestZ nil)
                        (foreach grp matches
                          (setq dScore (geom:group-depth-at-pt (nth 1 grp) mx my (* 4.0 tol) isHidden))
                          (if (or (null bestZ)
                                  (if isHidden (< dScore bestZ) (> dScore bestZ)))
                            (setq bestZ dScore bestColor (nth 0 grp))
                          )
                        )
                      )
                    )

                    ;; 2. Fallback: projected 3D solid bounding-box containment + depth
                    (if (null bestColor)
                      (progn
                        (setq fallbackColor nil fallbackZ nil)
                        (foreach grp grpRefList
                          (foreach sb (nth 1 grp)
                            (if (and (<= (- (nth 0 sb) (* 4.0 tol)) mx) (>= (+ (nth 1 sb) (* 4.0 tol)) mx)
                                     (<= (- (nth 2 sb) (* 4.0 tol)) my) (>= (+ (nth 3 sb) (* 4.0 tol)) my))
                              (progn
                                (setq dScore (nth 5 sb))
                                (if (or (null fallbackZ)
                                        (if isHidden (< dScore fallbackZ) (> dScore fallbackZ)))
                                  (setq fallbackZ dScore fallbackColor (nth 0 grp))
                                )
                              )
                            )
                          )
                        )
                        (setq bestColor (if fallbackColor fallbackColor (nth 0 (car grpRefList))))
                      )
                    )
                  )
                  (setq bestColor (nth 0 (car grpRefList)))
                )

                (if (vl-consp bestColor)
                  (color:apply-vla vlaSub bestColor)
                  (vl-catch-all-apply 'vla-put-Color (list vlaSub acByLayer))
                )
              )
            )
          )
        )
        (setq subEnt (entnext subEnt))
      )
    )
  )
)

;; Transfer Model Space entities cleanly into a target Paper Space Layout Block
;; and delete the temporary Model Space originals.
(defun util:transfer-to-space (doc targetSpace entList / liveEnts n sa i obj res)
  (setq liveEnts (vl-remove-if-not 'util:live-vla-p entList))
  (if (null liveEnts)
    nil
    (progn
      (setq n (length liveEnts))
      (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n))))
      (setq i 0)
      (foreach obj liveEnts
        (vlax-safearray-put-element sa i obj)
        (setq i (1+ i))
      )
      (setq res (vl-catch-all-apply 'vla-CopyObjects (list doc sa targetSpace)))
      (foreach obj liveEnts (util:safe-delete obj))
      (util:variant-safearray->list res)
    )
  )
)

;; Copy entities into a target Paper Space Layout Block without deleting originals
(defun util:copy-to-space (doc targetSpace entList / liveEnts n sa i obj res)
  (setq liveEnts (vl-remove-if-not 'util:live-vla-p entList))
  (if (null liveEnts)
    nil
    (progn
      (setq n (length liveEnts))
      (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n))))
      (setq i 0)
      (foreach obj liveEnts
        (vlax-safearray-put-element sa i obj)
        (setq i (1+ i))
      )
      (setq res (vl-catch-all-apply 'vla-CopyObjects (list doc sa targetSpace)))
      (util:variant-safearray->list res)
    )
  )
)

;; Clone a list of VLA entities in place within the same owner space
(defun util:clone-ent-list (entList / res obj c)
  (setq res nil)
  (foreach obj entList
    (if (util:live-vla-p obj)
      (progn
        (setq c (vl-catch-all-apply 'vla-Copy (list obj)))
        (if (util:live-vla-p c)
          (setq res (cons c res))
        )
      )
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

;; Re-center Model Space 2D entities and return exact (list w h shiftX shiftY)
;; so 3D plane-local (u, v) coordinates map with 0.0mm precision onto the placed 1:1 view.
(defun geom:center-ms-ents-with-shift (msEnts xOnlyP / bb p1 p2 cx cy cz obj)
  (setq bb (geom:group-bbox msEnts))
  (if bb
    (progn
      (setq p1 (car bb) p2 (cadr bb)
            cx (* 0.5 (+ (car p1) (car p2)))
            cy (if xOnlyP 0.0 (* 0.5 (+ (cadr p1) (cadr p2))))
            cz (caddr p1))
      (foreach obj msEnts
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point cx cy cz) (vlax-3d-point 0.0 0.0 0.0)))
      )
      (list (max 1e-4 (- (car p2) (car p1)))
            (max 1e-4 (- (cadr p2) (cadr p1)))
            cx
            cy)
    )
    nil
  )
)

;; Analytical 2D wireframe projection fallback for non-solid lines / 3DFaces (preserving own color or ByLayer)
(defun draft:project-wireframe (doc mspace otherEnts origin basis / created obj oName entCol
                                                                    p1 p2 u1 u2 coords i nPts a b ln
                                                                    visLay byLayerMode)
  (setq created nil
        visLay  (a2d:layer-name "VISIBLE")
        byLayerMode (= (strcase (vl-princ-to-string (a2d:cfg 'color-mode))) "BYLAYER"))
  (foreach obj otherEnts
    (if (util:live-vla-p obj)
      (progn
        (setq oName  (vla-get-ObjectName obj)
              entCol (if byLayerMode nil (color:resolve-vla doc obj nil nil)))
        (cond
          ((= oName "AcDbLine")
            (setq p1 (util:variant-safearray->list (vl-catch-all-apply 'vla-get-StartPoint (list obj)))
                  p2 (util:variant-safearray->list (vl-catch-all-apply 'vla-get-EndPoint (list obj))))
            (if (and p1 p2)
              (progn
                (setq u1 (math:project-pt-2d p1 origin basis)
                      u2 (math:project-pt-2d p2 origin basis))
                (if (> (vdist2d u1 u2) 1e-6)
                  (progn
                    (setq ln (vla-AddLine mspace
                                          (vlax-3d-point (car u1) (cadr u1) 0.0)
                                          (vlax-3d-point (car u2) (cadr u2) 0.0)))
                    (vla-put-Layer ln visLay)
                    (if entCol
                      (color:apply-vla ln entCol)
                      (vl-catch-all-apply 'vla-put-Color (list ln acByLayer))
                    )
                    (setq created (cons ln created))
                  )
                )
              )
            )
          )
          ((= oName "AcDbFace")
            (setq coords (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Coordinates (list obj))))
            (if coords
              (progn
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
                      (vla-put-Layer ln visLay)
                      (if entCol
                        (color:apply-vla ln entCol)
                        (vl-catch-all-apply 'vla-put-Color (list ln acByLayer))
                      )
                      (setq created (cons ln created))
                    )
                  )
                  (setq i (1+ i))
                )
              )
            )
          )
        )
      )
    )
  )
  created
)

;; Note: A2D-ELEVATION 2D Solid Fill Engine & Algorithms live in:
;;   03_B1_ElevFill_Core.lsp      (Solid->2D Region extraction & diagnostics)
;;   03_B2_ElevFill_Occluded.lsp  (Algorithm 1: OCCLUDED true 2D subtraction)
;;   03_B3_ElevFill_Painter.lsp   (Algorithm 2: PAINTER back-to-front stack)

;; Pure Native AutoCAD SOLPROF Projection with Per-Solid Color Preservation (or ByLayer)
;; AND optional A2D-ELEVATION 2D solid-color fill regions (OCCLUDED or PAINTER algorithm).
;; Returns list of Model Space VLA entities (PV/PH blocks + wireframe + A2D-ELEVATION regions).
(defun native:run-solprof-ex (doc mspace scratchLay solids otherEnts origin vdir cutRegionsOrNil /
                              basis xAx yAx zAx tMat solidSS s cSpec cKey cell colorGroups
                              run-one-solprof masterPairs grpRawBlks grp grpSS grpPairs
                              pair vlaE isHid bb projBlks wireEnts
                              grpRefList sBoxes sb gMinX gMinY gMaxX gMaxY
                              curveRecs refBlk expRes cObj cBB cMinX cMinY cMaxX cMaxY cRec
                              allMinX allMinY allMaxX allMaxY viewSpan tol
                              showHid byLayerMode visLay hidLay elevLay
                              doElevFill elevMode elevT0 elevPlanarRecs rec curvedRawPairs cSS cPairs
                              elevFinalRecs elevRegEnts
                              useNetEngine solidHandles filterRes validH skipCnt h en obj
                              cutRegHandles efRes efHList efSkip solidBBs)
  (setq basis        (math:view-basis vdir)
        xAx          (car basis)
        yAx          (cadr basis)
        zAx          (caddr basis)
        tMat         (math:world-to-basis-tmatrix origin basis)
        projBlks     nil
        elevRegEnts  nil
        showHid      (= (a2d:cfg-or 'show-hidden 0) 1)
        doElevFill   (= (a2d:cfg-or 'enable-elev-fill 1) 1)
        elevMode     (strcase (vl-princ-to-string (a2d:cfg-or 'elev-fill-mode "OCCLUDED")))
        byLayerMode  (= (strcase (vl-princ-to-string (a2d:cfg 'color-mode))) "BYLAYER")
        visLay       (a2d:layer-name "VISIBLE")
        hidLay       (a2d:layer-name "HIDDEN")
        elevLay      (a2d:layer-name "ELEVATION")
        useNetEngine (and (fboundp 'CadSetup:A2dFilterValidSolids)
                          (fboundp 'CadSetup:A2dColorizeSolprof)
                          (fboundp 'CadSetup:A2dBuildElevFill)))

  (defun run-one-solprof (ss / lastE curE ed blkObj layName res newHandles guard)
    (setq lastE (entlast) res nil newHandles nil)
    (vl-catch-all-apply 'vl-cmdf (list "_.SOLPROF" ss "" "_Y" "_Y" "_Y"))
    (setq guard 0)
    (while (and (> (getvar "CMDACTIVE") 0) (< guard 5))
      (setq guard (1+ guard))
      (vl-catch-all-apply 'vl-cmdf (list))
    )
    (setq curE (if lastE (entnext lastE) nil))
    (while curE
      (setq ed (entget curE))
      (if (and (= (cdr (assoc 0 ed)) "INSERT")
               (= (cdr (assoc 410 ed)) "Model"))
        (progn
          (setq blkObj     (vlax-ename->vla-object curE)
                layName    (strcase (vla-get-Layer blkObj))
                newHandles (cons (cdr (assoc 5 ed)) newHandles)
                res        (cons (list blkObj (wcmatch layName "PH-*")) res))
        )
      )
      (setq curE (entnext curE))
    )
    ;; Tag raw PV-*/PH-* scratch blocks as temp debris immediately so a crash never leaves stacked junk!
    (if (and newHandles (fboundp 'CadSetup:A2dTagTempDebris))
      (vl-catch-all-apply 'CadSetup:A2dTagTempDebris (list newHandles))
    )
    (reverse res)
  )

  (setq solids (vl-remove-if-not 'util:live-vla-p solids))

  ;; Native C++ ACIS pre-validation: strip null/corrupt/zero-volume slivers BEFORE SOLPROF!
  (if (and solids useNetEngine)
    (progn
      (setq solidHandles nil)
      (foreach s solids
        (setq h (vl-catch-all-apply 'vla-get-Handle (list s)))
        (if (and h (not (vl-catch-all-error-p h)))
          (setq solidHandles (cons h solidHandles))
        )
      )
      (setq solidHandles (reverse solidHandles)
            filterRes    (vl-catch-all-apply 'CadSetup:A2dFilterValidSolids (list solidHandles)))
      (if (and (not (vl-catch-all-error-p filterRes)) (listp filterRes))
        (progn
          (setq validH  (nth 0 filterRes)
                skipCnt (nth 1 filterRes)
                solids  nil
                solidHandles validH)
          (foreach h validH
            (if (and (setq en (handent h))
                     (util:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
              (setq solids (cons obj solids))
            )
          )
          (setq solids (reverse solids))
          (if (and (numberp skipCnt) (> skipCnt 0))
            (princ (strcat "\n      [A2D-ACIS] Filtered " (itoa skipCnt) " invalid/sliver solid(s) prior to SOLPROF."))
          )
        )
      )
    )
  )

  (if solids
    (progn
      ;; Build master selection set & partition solids by resolved color
      (setq solidSS (ssadd) colorGroups nil)
      (foreach s solids
        (ssadd (vlax-vla-object->ename s) solidSS)
        (if (not byLayerMode)
          (progn
            (setq cSpec (color:resolve-vla doc s nil nil)
                  cKey  (color:spec-key cSpec)
                  cell  (assoc cKey colorGroups))
            (if cell
              (setq colorGroups
                (subst (list cKey cSpec (cons s (caddr cell))) cell colorGroups))
              (setq colorGroups
                (cons (list cKey cSpec (list s)) colorGroups))
            )
          )
        )
      )
      (setq colorGroups (reverse colorGroups))

      ;; ====================================================================
      ;; FAST CRASH-PROOF .NET B-REP ENGINE PATH:
      ;;   - Runs ONLY 1 SINGLE master _.SOLPROF (zero per-color/curved loops!)
      ;;   - Colorizes master PV/PH blocks in C# via acdbmgdbrep.dll (<30ms)
      ;;   - Builds A2D-ELEVATION regions strictly in-memory via B-Rep (zero EXPLODE!)
      ;; ====================================================================
      (if useNetEngine
        (progn
          ;; 1. Single master SOLPROF pass on pre-validated solids
          (setvar "CTAB" scratchLay)
          (command "_.PSPACE")
          (command "_.ZOOM" "_Extents")
          (command "_.MSPACE")
          (command "_.UCS" "_World")
          (setvar "PERSPECTIVE" 0)
          (command "_.-VPOINT" (list (car vdir) (cadr vdir) (caddr vdir)))
          (command "_.ZOOM" "_Object" solidSS "")
          (setq masterPairs (run-one-solprof solidSS))
          (command "_.PSPACE")
          (setvar "CTAB" "Model")

          ;; 2. In-memory B-Rep Elevation Fill (zero Model Space EXPLODE, native IsNull guards)
          (if doElevFill
            (progn
              (setq cutRegHandles nil)
              (foreach cObj cutRegionsOrNil
                (if (util:live-vla-p cObj)
                  (progn
                    (setq h (vl-catch-all-apply 'vla-get-Handle (list cObj)))
                    (if (and h (not (vl-catch-all-error-p h)))
                      (setq cutRegHandles (cons h cutRegHandles))
                    )
                  )
                )
              )
              (setq cutRegHandles (reverse cutRegHandles)
                    efRes (vl-catch-all-apply 'CadSetup:A2dBuildElevFill
                            (list solidHandles cutRegHandles origin xAx yAx zAx
                                  elevMode (if byLayerMode 1 0) elevLay)))
              (if (and (not (vl-catch-all-error-p efRes)) (listp efRes))
                (progn
                  (setq efHList (nth 0 efRes))
                  (foreach h efHList
                    (if (and (setq en (handent h))
                             (util:live-vla-p (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
                      (setq elevRegEnts (cons obj elevRegEnts))
                    )
                  )
                  (setq elevRegEnts (reverse elevRegEnts))
                )
              )
            )
          )

          ;; 3. Colorize & transform master occluded PV/PH blocks in C# (10x faster than multi-SOLPROF!)
          (if (or byLayerMode (= (length colorGroups) 1))
            (progn
              (setq cSpec (if byLayerMode nil (cadr (car colorGroups))))
              (foreach pair masterPairs
                (setq vlaE (car pair) isHid (cadr pair))
                (if (util:live-vla-p vlaE)
                  (if (and (or showHid (not isHid))
                           (util:block-has-ents-p (vla-get-Name vlaE)))
                    (progn
                      (draft:normalize-block-def-colored doc (vla-get-Name vlaE) cSpec)
                      (vl-catch-all-apply 'vla-put-Layer (list vlaE (if isHid hidLay visLay)))
                      (if byLayerMode
                        (vl-catch-all-apply 'vla-put-Color (list vlaE acByLayer))
                      )
                      (vl-catch-all-apply 'vla-TransformBy (list vlaE tMat))
                      (setq bb (geom:get-bbox vlaE))
                      (if bb
                        (vl-catch-all-apply 'vla-Move
                          (list vlaE (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                                     (vlax-3d-point 0.0 0.0 0.0)))
                      )
                      (setq projBlks (cons vlaE projBlks))
                    )
                    (util:safe-delete vlaE)
                  )
                )
              )
            )
            (progn
              ;; Compute view span tolerance from solids' 3D bbox
              (setq solidBBs (geom:group-bbox solids)
                    viewSpan (if solidBBs
                               (max 1.0
                                    (- (car (cadr solidBBs)) (car (car solidBBs)))
                                    (- (cadr (cadr solidBBs)) (cadr (car solidBBs)))
                                    (- (caddr (cadr solidBBs)) (caddr (car solidBBs))))
                               100.0)
                    tol      (max 0.05 (* 5.0e-4 viewSpan)))
              (foreach pair masterPairs
                (setq vlaE (car pair) isHid (cadr pair))
                (if (util:live-vla-p vlaE)
                  (if (and (or showHid (not isHid))
                           (util:block-has-ents-p (vla-get-Name vlaE)))
                    (progn
                      (vl-catch-all-apply 'CadSetup:A2dColorizeSolprof
                        (list (vla-get-Name vlaE) (if isHid 1 0) solidHandles origin xAx yAx zAx tol))
                      (vl-catch-all-apply 'vla-put-Layer (list vlaE (if isHid hidLay visLay)))
                      (vl-catch-all-apply 'vla-TransformBy (list vlaE tMat))
                      (setq bb (geom:get-bbox vlaE))
                      (if bb
                        (vl-catch-all-apply 'vla-Move
                          (list vlaE (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                                     (vlax-3d-point 0.0 0.0 0.0)))
                      )
                      (setq projBlks (cons vlaE projBlks))
                    )
                    (util:safe-delete vlaE)
                  )
                )
              )
            )
          )
        )

        ;; ====================================================================
        ;; LEGACY PURE-AUTOLISP FALLBACK PATH (only when DotNet_A2dEngine is not loaded)
        ;; ====================================================================
        (progn
          ;; Tier 1 (Model Space): Extract planar face silhouettes & detect curved solids BEFORE leaving Model!
          (setq elevPlanarRecs nil elevT0 nil)
          (if doElevFill
            (if (fboundp 'elev:extract-solid-planar-data)
              (progn
                (elev:diag-reset)
                (setq elevT0 (* 86400.0 (getvar "TDUSRTIMER")))
                (setvar "CTAB" "Model")
                (foreach s solids
                  (setq rec (elev:extract-solid-planar-data doc mspace s tMat byLayerMode))
                  (if rec
                    (progn
                      (if (util:live-vla-p (cdr (assoc 'region rec)))
                        (setq *A2D-SOLPROF-TMP* (cons (cdr (assoc 'region rec)) *A2D-SOLPROF-TMP*))
                      )
                      (setq elevPlanarRecs (cons rec elevPlanarRecs))
                    )
                  )
                )
                (setq elevPlanarRecs (reverse elevPlanarRecs))
              )
              (princ "\n      [A2D-ELEV WARN] 03_B1_ElevFill_Core.lsp not loaded - run A2D-RELOAD!")
            )
          )

          ;; Enter scratch SOLPROF viewport once & run occluded master SOLPROF
          (setvar "CTAB" scratchLay)
          (command "_.PSPACE")
          (command "_.ZOOM" "_Extents")
          (command "_.MSPACE")
          (command "_.UCS" "_World")
          (setvar "PERSPECTIVE" 0)
          (command "_.-VPOINT" (list (car vdir) (cadr vdir) (caddr vdir)))
          (command "_.ZOOM" "_Object" solidSS "")

          (setq masterPairs    (run-one-solprof solidSS)
                grpRawBlks     nil
                curvedRawPairs nil)

          ;; Multi-color assembly: run per-color-group reference SOLPROFs in same camera view
          (if (and (not byLayerMode)
                   (> (length colorGroups) 1)
                   (<= (length colorGroups) (a2d:cfg 'max-color-solprof)))
            (foreach grp colorGroups
              (setq grpSS (ssadd))
              (foreach s (caddr grp) (ssadd (vlax-vla-object->ename s) grpSS))
              (setq grpPairs (run-one-solprof grpSS))
              (foreach pair grpPairs
                (setq *A2D-SOLPROF-TMP* (cons (car pair) *A2D-SOLPROF-TMP*))
              )
              (setq grpRawBlks (cons (list (cadr grp) (caddr grp) grpPairs) grpRawBlks))
            )
            (if (and (not byLayerMode) (> (length colorGroups) 1))
              (foreach grp colorGroups
                (setq grpRawBlks (cons (list (cadr grp) (caddr grp) nil) grpRawBlks))
              )
            )
          )
          (setq grpRawBlks (reverse grpRawBlks))

          ;; Tier 2 (same scratch viewport): run single-solid SOLPROF ONLY for curved solids!
          (if (and doElevFill elevPlanarRecs)
            (foreach rec elevPlanarRecs
              (if (cdr (assoc 'has-curved rec))
                (progn
                  (setq cSS (ssadd (vlax-vla-object->ename (cdr (assoc 'solid rec))))
                        cPairs (run-one-solprof cSS))
                  (foreach pair cPairs
                    (setq *A2D-SOLPROF-TMP* (cons (car pair) *A2D-SOLPROF-TMP*))
                  )
                  (setq curvedRawPairs (cons (cons (cdr (assoc 'solid rec)) cPairs) curvedRawPairs))
                )
              )
            )
          )

          (command "_.PSPACE")
          (setvar "CTAB" "Model")

          ;; Finish Tier 2 curved silhouettes & dispatch to selected algorithm (03_B2 OCCLUDED vs 03_B3 PAINTER)
          (if (and doElevFill elevPlanarRecs (fboundp 'elev:run-elevation-fill-dispatch))
            (progn
              (setq elevFinalRecs nil)
              (foreach rec elevPlanarRecs
                (if (cdr (assoc 'has-curved rec))
                  (setq rec (elev:augment-curved-solid-region mspace rec
                              (cdr (assoc (cdr (assoc 'solid rec)) curvedRawPairs)) tMat))
                )
                (if (util:live-vla-p (cdr (assoc 'region rec)))
                  (setq elevFinalRecs (cons rec elevFinalRecs))
                )
              )
              (setq elevFinalRecs (reverse elevFinalRecs)
                    elevRegEnts   (elev:run-elevation-fill-dispatch
                                    doc mspace elevFinalRecs cutRegionsOrNil elevMode byLayerMode elevT0))
              ;; Detach surviving elevRegEnts from *A2D-SOLPROF-TMP* so temp cleanup keeps them alive!
              (foreach cObj elevRegEnts
                (setq *A2D-SOLPROF-TMP* (vl-remove cObj *A2D-SOLPROF-TMP*))
              )
            )
          )

          (if (or byLayerMode (= (length colorGroups) 1))
            ;; Fast path: ByLayer mode OR single uniform solid color across entire selection
            (progn
              (setq cSpec (if byLayerMode nil (cadr (car colorGroups))))
              (foreach pair masterPairs
                (setq vlaE (car pair) isHid (cadr pair))
                (if (util:live-vla-p vlaE)
                  (if (and (or showHid (not isHid))
                           (util:block-has-ents-p (vla-get-Name vlaE)))
                    (progn
                      (draft:normalize-block-def-colored doc (vla-get-Name vlaE) cSpec)
                      (vl-catch-all-apply 'vla-put-Layer (list vlaE (if isHid hidLay visLay)))
                      (if byLayerMode
                        (vl-catch-all-apply 'vla-put-Color (list vlaE acByLayer))
                      )
                      (vl-catch-all-apply 'vla-TransformBy (list vlaE tMat))
                      (setq bb (geom:get-bbox vlaE))
                      (if bb
                        (vl-catch-all-apply 'vla-Move
                          (list vlaE (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                                     (vlax-3d-point 0.0 0.0 0.0)))
                      )
                      (setq projBlks (cons vlaE projBlks))
                    )
                    (util:safe-delete vlaE)
                  )
                )
              )
            )
            ;; Multi-color path: explode per-color reference SOLPROFs & match every occluded curve
            (progn
              (setq grpRefList nil allMinX nil)
              (foreach grp grpRawBlks
                (setq sBoxes nil gMinX nil curveRecs nil)
                ;; 1. Projected 3D solid bounding boxes (with camera-depth interval W)
                (foreach s (cadr grp)
                  (setq sb (geom:solid-proj-box s origin basis))
                  (if sb
                    (progn
                      (setq sBoxes (cons sb sBoxes))
                      (if (null allMinX)
                        (setq allMinX (nth 0 sb) allMaxX (nth 1 sb)
                              allMinY (nth 2 sb) allMaxY (nth 3 sb))
                        (setq allMinX (min allMinX (nth 0 sb)) allMaxX (max allMaxX (nth 1 sb))
                              allMinY (min allMinY (nth 2 sb)) allMaxY (max allMaxY (nth 3 sb)))
                      )
                    )
                  )
                )
                ;; 2. Transform, flatten & explode group reference SOLPROF blocks into 2D curves
                (foreach pair (caddr grp)
                  (setq refBlk (car pair))
                  (if (util:live-vla-p refBlk)
                    (if (util:block-has-ents-p (vla-get-Name refBlk))
                      (progn
                        (vl-catch-all-apply 'vla-TransformBy (list refBlk tMat))
                        (setq bb (geom:get-bbox refBlk))
                        (if bb
                          (vl-catch-all-apply 'vla-Move
                            (list refBlk (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                                         (vlax-3d-point 0.0 0.0 0.0)))
                        )
                        (setq expRes (vl-catch-all-apply 'vla-Explode (list refBlk)))
                        (util:safe-delete refBlk)
                        (foreach cObj (util:variant-safearray->list expRes)
                          (if (util:live-vla-p cObj)
                            (progn
                              (setq *A2D-SOLPROF-TMP* (cons cObj *A2D-SOLPROF-TMP*))
                              (setq cBB (geom:get-bbox cObj))
                              (if cBB
                                (progn
                                  (setq cMinX (car (car cBB))  cMinY (cadr (car cBB))
                                        cMaxX (car (cadr cBB)) cMaxY (cadr (cadr cBB))
                                        cRec  (geom:curve-to-2d-rec cObj cMinX cMinY cMaxX cMaxY))
                                  (if cRec
                                    (progn
                                      (setq curveRecs (cons cRec curveRecs))
                                      (if (null gMinX)
                                        (setq gMinX cMinX gMinY cMinY gMaxX cMaxX gMaxY cMaxY)
                                        (setq gMinX (min gMinX cMinX) gMinY (min gMinY cMinY)
                                              gMaxX (max gMaxX cMaxX) gMaxY (max gMaxY cMaxY))
                                      )
                                    )
                                  )
                                )
                              )
                              ;; Delete exploded temp curve immediately after extracting pure-LISP geometry!
                              (util:safe-delete cObj)
                            )
                          )
                        )
                      )
                      (util:safe-delete refBlk)
                    )
                  )
                )
                (setq grpRefList
                  (cons (list (car grp)
                              sBoxes
                              (if gMinX (list gMinX gMinY gMaxX gMaxY) nil)
                              curveRecs)
                        grpRefList))
              )
              (setq grpRefList (reverse grpRefList))

              (setq viewSpan (if allMinX (max 1.0 (- allMaxX allMinX) (- allMaxY allMinY)) 100.0)
                    tol      (max 1e-3 (* 2.5e-4 viewSpan)))

              ;; 3. Colorize master occluded PV & PH block definitions curve-by-curve
              (foreach pair masterPairs
                (setq vlaE (car pair) isHid (cadr pair))
                (if (util:live-vla-p vlaE)
                  (if (and (or showHid (not isHid))
                           (util:block-has-ents-p (vla-get-Name vlaE)))
                    (progn
                      (draft:colorize-solprof-block doc (vla-get-Name vlaE) isHid origin basis grpRefList tol)
                      (vl-catch-all-apply 'vla-put-Layer (list vlaE (if isHid hidLay visLay)))
                      (vl-catch-all-apply 'vla-TransformBy (list vlaE tMat))
                      (setq bb (geom:get-bbox vlaE))
                      (if bb
                        (vl-catch-all-apply 'vla-Move
                          (list vlaE (vlax-3d-point 0.0 0.0 (caddr (car bb)))
                                     (vlax-3d-point 0.0 0.0 0.0)))
                      )
                      (setq projBlks (cons vlaE projBlks))
                    )
                    (util:safe-delete vlaE)
                  )
                )
              )

              ;; 4. Delete all temporary reference curves safely
              (foreach cObj *A2D-SOLPROF-TMP*
                (util:safe-delete cObj)
              )
              (setq *A2D-SOLPROF-TMP* nil)
            )
          )
        )
      )
    )
  )

  (setq wireEnts (if otherEnts (draft:project-wireframe doc mspace otherEnts origin basis) nil))
  (append (reverse projBlks) wireEnts elevRegEnts)
)

(defun native:run-solprof (doc mspace scratchLay solids otherEnts origin vdir)
  (native:run-solprof-ex doc mspace scratchLay solids otherEnts origin vdir nil)
)

;; Transfer projected entities into Paper Space, scale by 'sc', place at 'targetCtr'
(defun native:place-view-in-pspace (doc pspace msEnts sc targetCtr / psEnts obj)
  (setq psEnts (util:transfer-to-space doc pspace msEnts))
  (foreach obj psEnts
    (if (util:live-vla-p obj)
      (progn
        (vl-catch-all-apply 'vla-ScaleEntity (list obj (vlax-3d-point 0.0 0.0 0.0) sc))
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point 0.0 0.0 0.0)
                    (vlax-3d-point (car targetCtr) (cadr targetCtr) 0.0)))
        ;; Compensate dashed hidden linetype scale for Paper Space readability
        (if (= (strcase (vla-get-Layer obj)) "A2D-HIDDEN")
          (vl-catch-all-apply 'vla-put-LinetypeScale (list obj (/ 0.55 (max 1e-4 sc))))
        )
      )
    )
  )
  psEnts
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

;;; ----------------------------------------------------------------------------
;;; SECTION 6A: NAMED VIEW & SECTION BLOCK PACKAGING / IN-PLACE RENAMING ENGINE
;;;   Format: <InputBlockName>_<CalloutCode>_<DrawingName>_<LayerName>
;;;   Example: Kitchen-cabinet_E01_FRONT-ELEVATION_A2D-VISIBLE
;;;            Kitchen-cabinet_S01_SECTION_A2D-SECTION
;;; ----------------------------------------------------------------------------

(defun draft:format-view-block-name (blkPrefix codeStr titleStr layerName /
                                     pre code title lay)
  (setq pre   (util:sanitize-block-prefix (if blkPrefix blkPrefix "STEP_MODEL"))
        code  (if (and codeStr (/= (vl-string-trim " \t" (vl-princ-to-string codeStr)) ""))
                (strcase (util:sanitize-block-prefix codeStr))
                nil)
        title (strcase (util:sanitize-block-prefix (if (and titleStr (/= titleStr "")) titleStr "VIEW")))
        lay   (strcase (util:sanitize-block-prefix (if (and layerName (/= layerName "")) layerName "A2D-VISIBLE"))))
  (if code
    (strcat pre "_" code "_" title "_" lay)
    (strcat pre "_" title "_" lay)
  )
)

;; Create a new block definition at (0,0,0) OR clear an existing definition in-place
;; so re-runs overwrite cleanly without orphan _2/_3 duplicates and update live refs.
;; Temporarily unlocks any locked layer owning entities inside blkDef so R2L-locked
;; layers never leave stale/duplicated geometry behind!
(defun draft:ensure-empty-block-def (doc blkName / blocks blkDef toDel e layNm layObj relockList)
  (setq blocks     (vla-get-Blocks doc)
        blkDef     nil
        relockList nil)
  (if (tblsearch "BLOCK" blkName)
    (progn
      (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks blkName)))
      (if (and blkDef (not (vl-catch-all-error-p blkDef)))
        (progn
          (setq toDel nil)
          (vlax-for e blkDef
            (setq toDel (cons e toDel))
          )
          ;; Unlock any locked layer referenced by entities inside this block def
          (foreach e toDel
            (if (util:live-vla-p e)
              (progn
                (setq layNm (vl-catch-all-apply 'vla-get-Layer (list e)))
                (if (and layNm (not (vl-catch-all-error-p layNm))
                         (not (member (strcase layNm) relockList)))
                  (progn
                    (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) layNm)))
                    (if (and layObj (not (vl-catch-all-error-p layObj))
                             (= (vla-get-Lock layObj) :vlax-true))
                      (progn
                        (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
                        (setq relockList (cons (strcase layNm) relockList))
                      )
                    )
                  )
                )
              )
            )
          )
          (foreach e toDel (util:safe-delete e))
          (foreach layNm relockList
            (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) layNm)))
            (if (and layObj (not (vl-catch-all-error-p layObj)))
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
            )
          )
          (vl-catch-all-apply 'vla-put-Origin (list blkDef (vlax-3d-point 0.0 0.0 0.0)))
        )
        (setq blkDef nil)
      )
    )
  )
  (if (null blkDef)
    (setq blkDef (vl-catch-all-apply 'vla-Add (list blocks (vlax-3d-point 0.0 0.0 0.0) blkName)))
  )
  (if (and blkDef (not (vl-catch-all-error-p blkDef))) blkDef nil)
)

;; Package (0,0,0)-centered Model Space entities into a cleanly named block definition
;; (overwriting in-place if it already exists), delete the temporary MS source entities,
;; and insert the named block at targetPt on layName (with optional LinetypeScale).
(defun draft:package-ents-as-named-block (doc mspace srcEnts blkName targetPt layName ltScale /
                                          liveEnts blkDef n sa i obj copyRes insObj)
  (setq liveEnts (vl-remove-if-not 'util:live-vla-p srcEnts))
  (if (null liveEnts)
    nil
    (progn
      (setq blkDef (draft:ensure-empty-block-def doc blkName))
      (if (null blkDef)
        nil
        (progn
          (setq n  (length liveEnts)
                sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n)))
                i  0)
          (foreach obj liveEnts
            (vlax-safearray-put-element sa i obj)
            (setq i (1+ i))
          )
          (setq copyRes (vl-catch-all-apply 'vla-CopyObjects (list doc sa blkDef)))
          (if (not (vl-catch-all-error-p copyRes))
            (progn
              (foreach obj liveEnts (util:safe-delete obj))
              (setq insObj
                (vl-catch-all-apply 'vla-InsertBlock
                  (list mspace
                        (vlax-3d-point (float (car targetPt)) (float (cadr targetPt)) 0.0)
                        blkName 1.0 1.0 1.0 0.0)))
              (if (util:live-vla-p insObj)
                (progn
                  (vl-catch-all-apply 'vla-put-Layer (list insObj layName))
                  (vl-catch-all-apply 'vla-put-Color (list insObj acByLayer))
                  (vl-catch-all-apply 'vla-put-Lineweight (list insObj -1))
                  (if (and (numberp ltScale) (> ltScale 0.0))
                    (vl-catch-all-apply 'vla-put-LinetypeScale (list insObj (float ltScale)))
                  )
                  insObj
                )
                nil
              )
            )
            nil
          )
        )
      )
    )
  )
)

;; Two-phase atomic in-place block definition rename for cache-hit renumbering
;; (safely handles permutations like E01 <-> E02 and unpurged obsolete target names).
;; renamePairs = list of (oldBlkName . newBlkName)
(defun draft:rename-block-defs-batch (doc renamePairs /
                                      blocks dedup pair oName nName staged idx
                                      blkDef tmpName existDef staleName delRes)
  (setq blocks (vla-get-Blocks doc)
        dedup  nil)
  (foreach pair renamePairs
    (setq oName (car pair)
          nName (cdr pair))
    (if (and oName nName
             (/= (substr oName 1 1) "*")
             (/= (strcase oName) (strcase nName))
             (not (assoc (strcase oName) dedup)))
      (setq dedup (cons (list (strcase oName) oName nName) dedup))
    )
  )
  (setq dedup (reverse dedup)
        staged nil
        idx    1)
  ;; Pass 1: Move all source definitions to collision-free temporary names
  (foreach pair dedup
    (setq oName (cadr pair)
          nName (caddr pair))
    (if (tblsearch "BLOCK" oName)
      (progn
        (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks oName)))
        (if (and blkDef (not (vl-catch-all-error-p blkDef)))
          (progn
            (setq tmpName (strcat "_A2D_REN_TMP_" (itoa idx)))
            (while (tblsearch "BLOCK" tmpName)
              (setq idx (1+ idx)
                    tmpName (strcat "_A2D_REN_TMP_" (itoa idx)))
            )
            (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-Name (list blkDef tmpName))))
              (setq staged (cons (cons tmpName nName) staged))
            )
            (setq idx (1+ idx))
          )
        )
      )
    )
  )
  ;; Pass 2: Move staged definitions to their final target names
  (foreach pair (reverse staged)
    (setq tmpName (car pair)
          nName   (cdr pair))
    (if (tblsearch "BLOCK" nName)
      (progn
        (setq existDef (vl-catch-all-apply 'vla-Item (list blocks nName)))
        (if (and existDef (not (vl-catch-all-error-p existDef)))
          (progn
            (setq delRes (vl-catch-all-apply 'vla-Delete (list existDef)))
            (if (vl-catch-all-error-p delRes)
              (progn
                (setq staleName (strcat "_A2D_STALE_" (itoa idx)))
                (while (tblsearch "BLOCK" staleName)
                  (setq idx (1+ idx)
                        staleName (strcat "_A2D_STALE_" (itoa idx)))
                )
                (vl-catch-all-apply 'vla-put-Name (list existDef staleName))
                (setq idx (1+ idx))
              )
            )
          )
        )
      )
    )
    (if (tblsearch "BLOCK" tmpName)
      (progn
        (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks tmpName)))
        (if (and blkDef (not (vl-catch-all-error-p blkDef)))
          (vl-catch-all-apply 'vla-put-Name (list blkDef nName))
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6B: ARCHITECTURAL ATTRIBUTED SYMBOL BLOCK ENGINE
;;;   1. Drawing Title Block   (A2D_SYM_TITLE)     : (#) TITLE  [attrs: # , TITLE]
;;;   2. Section Cut Block     (A2D_SYM_SEC_*)     : Red cutline + 90 deg flags + perp # attrs
;;;   3. Detail Callout Block  (A2D_SYM_DET_*)     : Dashed frame + 45 deg + stepped landing + # attr
;;; ----------------------------------------------------------------------------

(setq *A2D-SYM-SEQ* 0)

(defun sym:unique-name (prefix / stamp nm)
  (setq *A2D-SYM-SEQ* (1+ *A2D-SYM-SEQ*)
        stamp (itoa (fix (* 100000.0 (rem (getvar "TDUSRTIMER") 1.0))))
        nm    (strcat prefix "_" stamp "_" (itoa *A2D-SYM-SEQ*)))
  (while (tblsearch "BLOCK" nm)
    (setq *A2D-SYM-SEQ* (1+ *A2D-SYM-SEQ*)
          nm (strcat prefix "_" stamp "_" (itoa *A2D-SYM-SEQ*)))
  )
  nm
)

;; Map canonical view/section/detail keys to clean concise drawing titles
(defun sym:default-view-title (kindOrKey / k)
  (setq k (strcase (vl-princ-to-string kindOrKey)))
  (cond
    ((= k "FRONT")   "FRONT ELEVATION")
    ((= k "TOP")     "TOP PLAN")
    ((= k "RIGHT")   "RIGHT ELEVATION")
    ((= k "LEFT")    "LEFT ELEVATION")
    ((= k "BACK")    "BACK ELEVATION")
    ((= k "BOTTOM")  "BOTTOM PLAN")
    ((= k "ISO")     "ISOMETRIC VIEW")
    ((= k "CUSTOM")  "AUXILIARY ELEVATION")
    ((= k "SECTION") "SECTION")
    ((= k "DETAIL")  "DETAIL")
    (T               k)
  )
)

;; Add an AttributeDefinition inside a Block definition with exact alignment & rotation
(defun sym:add-attr-def (blkDef tagStr promptStr defVal pt3d txtH rotRad alignEnum aciOrNil layName /
                         att pt)
  (setq pt  (vlax-3d-point (float (car pt3d)) (float (cadr pt3d)) (float (if (caddr pt3d) (caddr pt3d) 0.0)))
        att (vla-AddAttribute blkDef (max 0.5 (float txtH)) 0 promptStr pt tagStr defVal))
  (vl-catch-all-apply 'vla-put-Layer (list att (if layName layName "0")))
  (if (and (numberp aciOrNil) (> aciOrNil 0))
    (vl-catch-all-apply 'vla-put-Color (list att (fix aciOrNil)))
    (vl-catch-all-apply 'vla-put-Color (list att acByLayer))
  )
  (if (and (numberp alignEnum) (/= alignEnum 0))
    (progn
      (vl-catch-all-apply 'vla-put-Alignment (list att (fix alignEnum)))
      (vl-catch-all-apply 'vla-put-TextAlignmentPoint (list att pt))
    )
  )
  (if (and (numberp rotRad) (/= rotRad 0.0))
    (vl-catch-all-apply 'vla-put-Rotation (list att (float rotRad)))
  )
  att
)

;; Update attribute values on a live BlockReference by tag-value alist (e.g. '(("#" . "E01") ("TITLE" . "FRONT ELEVATION")))
(defun sym:set-block-attrs (blkRef tagValPairs / attrs a tag pair)
  (if (util:live-vla-p blkRef)
    (progn
      (setq attrs (util:variant-safearray->list (vl-catch-all-apply 'vla-GetAttributes (list blkRef))))
      (foreach a attrs
        (if (util:live-vla-p a)
          (progn
            (setq tag  (strcase (vla-get-TagString a))
                  pair (assoc tag tagValPairs))
            (if pair
              (vl-catch-all-apply 'vla-put-TextString (list a (cdr pair)))
            )
          )
        )
      )
      (vl-catch-all-apply 'vla-Update (list blkRef))
    )
  )
  blkRef
)

;; Normalize text baseline angle to readable architectural range (-pi/2, +pi/2]
;; (vertical text always reads bottom-to-top +90 deg; horizontal reads left-to-right 0 deg)
(defun sym:normalize-readable-angle (ang / halfPi)
  (setq halfPi (* 0.5 pi))
  (while (> ang (+ halfPi 1e-6))   (setq ang (- ang pi)))
  (while (<= ang (- 1e-6 halfPi))  (setq ang (+ ang pi)))
  ang
)

;; 1. Reusable Drawing Title Block Definition: "A2D_SYM_TITLE" (Paper-Space mm units)
;;    Visual: (E01) FRONT ELEVATION; Attributes: # and TITLE
;;    Origin (0,0) is at left start of "(" on vertical text centerline.
(defun sym:ensure-title-block-def (doc / blkName blkDef txtH tL tR)
  (setq blkName "A2D_SYM_TITLE"
        txtH    3.2)
  (if (not (tblsearch "BLOCK" blkName))
    (progn
      (setq blkDef (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName))
      ;; Left & Right round brackets hugging attribute # cleanly
      (setq tL (vla-AddText blkDef "(" (vlax-3d-point 0.0 0.0 0.0) txtH))
      (vl-catch-all-apply 'vla-put-Layer (list tL "0"))
      (vl-catch-all-apply 'vla-put-Alignment (list tL 9)) ;; MiddleLeft
      (vl-catch-all-apply 'vla-put-TextAlignmentPoint (list tL (vlax-3d-point 0.0 0.0 0.0)))

      (sym:add-attr-def blkDef "#" "Drawing Code" "E01" '(5.8 0.0 0.0) txtH 0.0 10 nil "0")

      (setq tR (vla-AddText blkDef ")" (vlax-3d-point 11.6 0.0 0.0) txtH))
      (vl-catch-all-apply 'vla-put-Layer (list tR "0"))
      (vl-catch-all-apply 'vla-put-Alignment (list tR 11)) ;; MiddleRight
      (vl-catch-all-apply 'vla-put-TextAlignmentPoint (list tR (vlax-3d-point 11.6 0.0 0.0)))

      ;; Drawing Title attribute right after round bracket
      (sym:add-attr-def blkDef "TITLE" "Drawing Title" "FRONT ELEVATION" '(13.8 0.0 0.0) txtH 0.0 9 nil "0")
    )
    (progn
      ;; Remove legacy underline polyline if block already exists in drawing
      (setq blkDef (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) blkName)))
      (if (not (vl-catch-all-error-p blkDef))
        (vlax-for ent blkDef
          (if (= (vla-get-ObjectName ent) "AcDbPolyline")
            (vl-catch-all-apply 'vla-Delete (list ent))
          )
        )
      )
    )
  )
  blkName
)

;; Insert Drawing Title Block centered optically below a 1:1 view in Model Space (or Paper Space)
;; centerBottomPt = (list viewCenterX titleY)
;; symScale       = (/ 1.0 viewScale) in 1:1 Model Space, or 1.0 in Paper Space
(defun sym:place-title-block (doc targetSpace centerBottomPt codeStr titleStr symScale blkHandle viewTag /
                              blkName estW xIns yIns insObj)
  (setq blkName (sym:ensure-title-block-def doc)
        codeStr (strcase (if codeStr codeStr "E01"))
        titleStr (strcase (if titleStr titleStr "VIEW"))
        estW    (max 26.0 (+ 14.0 (* 2.25 (float (strlen titleStr)))))
        xIns    (- (float (car centerBottomPt)) (* 0.5 estW (float symScale)))
        yIns    (float (cadr centerBottomPt))
        insObj  (vla-InsertBlock targetSpace (vlax-3d-point xIns yIns 0.0) blkName
                                 (float symScale) (float symScale) (float symScale) 0.0))
  (vl-catch-all-apply 'vla-put-Layer (list insObj (a2d:layer-name "ANNO")))
  (sym:set-block-attrs insObj (list (cons "#" codeStr) (cons "TITLE" titleStr)))
  (if (and viewTag (fboundp 'a2d:set-ent-view-tag))
    (a2d:set-ent-view-tag insObj blkHandle viewTag)
    (if (and blkHandle (fboundp 'sheet:set-layout-owner))
      (sheet:set-layout-owner insObj blkHandle)
    )
  )
  insObj
)

;; 2. Combined Attributed Section Cut Symbol Block:
;;    Red cut line + two 90-degree turning red flags + two "#" attributes
;;    strictly perpendicular to & facing the flag!
(defun sym:place-section-symbol-block (doc targetSpace pt1 pt2 viewNormal2d codeStr symScale
                                       blkHandle viewTag /
                                       midPt pA pB tV nV flagLen stemLen txtH txtGap txtRot
                                       blkName blkDef ln sa pl tipA tipB stemA stemB corner
                                       txtPtA txtPtB insObj)
  (setq midPt   (list (* 0.5 (+ (float (car pt1))  (float (car pt2))))
                      (* 0.5 (+ (float (cadr pt1)) (float (cadr pt2))))
                      0.0)
        pA      (list (- (float (car pt1))  (car midPt))  (- (float (cadr pt1))  (cadr midPt))  0.0)
        pB      (list (- (float (car pt2))  (car midPt))  (- (float (cadr pt2))  (cadr midPt))  0.0)
        tV      (vnorm (v- pB pA))
        nV      (vnorm (list (float (car viewNormal2d)) (float (cadr viewNormal2d)) 0.0))
        flagLen (* 6.5 (float symScale))
        stemLen (* 2.2 (float symScale))
        txtH    (* 2.8 (float symScale))
        txtGap  (* 2.4 (float symScale))
        ;; Text baseline is strictly perpendicular to flag nV (= parallel to cut tangent tV),
        ;; normalized to (-pi/2, +pi/2] so it always reads cleanly facing the flag!
        txtRot  (sym:normalize-readable-angle (atan (cadr tV) (car tV)))
        codeStr (strcase (if codeStr codeStr "S01"))
        blkName (sym:unique-name "A2D_SYM_SEC")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName))

  ;; Main Red Cut Line (inherits A2D-CUTLINE linetype & bold lineweight, explicit ACI 1 Red)
  (setq ln (vla-AddLine blkDef (vlax-3d-point pA) (vlax-3d-point pB)))
  (vl-catch-all-apply 'vla-put-Layer (list ln "0"))
  (vl-catch-all-apply 'vla-put-Color (list ln 1))

  ;; Crisp Continuous Red 90-degree Turning Flags at both ends (bold L-corner + flag leg)
  (setq tipA  (v+ pA (v* nV flagLen))
        stemA (v+ pA (v* tV stemLen))
        tipB  (v+ pB (v* nV flagLen))
        stemB (v- pB (v* tV stemLen)))
  (foreach corner (list (list stemA pA tipA) (list stemB pB tipB))
    (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 5)))
    (vlax-safearray-fill sa
      (list (float (car (nth 0 corner))) (float (cadr (nth 0 corner)))
            (float (car (nth 1 corner))) (float (cadr (nth 1 corner)))
            (float (car (nth 2 corner))) (float (cadr (nth 2 corner)))))
    (setq pl (vla-AddLightweightPolyline blkDef sa))
    (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
    (vl-catch-all-apply 'vla-put-Linetype (list pl "Continuous"))
    (vl-catch-all-apply 'vla-put-Color (list pl 1))
    (vl-catch-all-apply 'vla-put-ConstantWidth (list pl (* 0.42 (float symScale))))
  )

  ;; Two "#" Attributes (one at each end, strictly perpendicular to & facing the flag tip)
  (setq txtPtA (v+ tipA (v* nV txtGap))
        txtPtB (v+ tipB (v* nV txtGap)))
  (sym:add-attr-def blkDef "#" "Section Code" codeStr txtPtA txtH txtRot 10 1 "0")
  (sym:add-attr-def blkDef "#" "Section Code" codeStr txtPtB txtH txtRot 10 1 "0")

  ;; Insert combined Section Cut Block at midPt on A2D-CUTLINE
  (setq insObj (vla-InsertBlock targetSpace (vlax-3d-point midPt) blkName 1.0 1.0 1.0 0.0))
  (vl-catch-all-apply 'vla-put-Layer (list insObj (a2d:layer-name "CUTLINE")))
  (sym:set-block-attrs insObj (list (cons "#" codeStr)))
  (if (and viewTag (fboundp 'a2d:set-ent-view-tag))
    (a2d:set-ent-view-tag insObj blkHandle viewTag)
    (if (and blkHandle (fboundp 'sheet:set-layout-owner))
      (sheet:set-layout-owner insObj blkHandle)
    )
  )
  insObj
)

;; 3. Combined Attributed Detail Callout Symbol Block:
;;    Dashed detail frame (Box/Circle) + 45-deg callout line + horizontal parallel-stepped landing + "#" attribute
(defun sym:place-detail-callout-block (doc targetSpace centerPt hw hh shape codeStr symScale
                                       blkHandle viewTag /
                                       rad blkName blkDef sa pl circ
                                       pStart diagD pElbow landLen pLand txtH txtPt insObj)
  (setq hw      (max 1.0 (float hw))
        hh      (max 1.0 (float hh))
        rad     (max hw hh)
        codeStr (strcase (if codeStr codeStr "D01"))
        blkName (sym:unique-name "A2D_SYM_DET")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName))

  ;; 1. Dashed Detail Frame (inherits A2D-DETAIL color & DASHED linetype)
  (if (= shape 'CIRCLE)
    (progn
      (setq circ (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ "0"))
      (setq pStart (list (* 0.70710678 rad) (* 0.70710678 rad)))
    )
    (progn
      (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
      (vlax-safearray-fill sa (list (- hw) (- hh) hw (- hh) hw hh (- hw) hh))
      (setq pl (vla-AddLightweightPolyline blkDef sa))
      (vla-put-Closed pl :vlax-true)
      (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
      (setq pStart (list hw hh))
    )
  )

  ;; 2. 45-degree Diagonal Callout Line + Horizontal Parallel-Stepped Landing Shelf (Continuous)
  (setq diagD   (* 5.2 (float symScale))
        landLen (* 9.5 (float symScale))
        pElbow  (list (+ (car pStart) diagD) (+ (cadr pStart) diagD))
        pLand   (list (+ (car pElbow) landLen) (cadr pElbow)))
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 5)))
  (vlax-safearray-fill sa
    (list (float (car pStart)) (float (cadr pStart))
          (float (car pElbow)) (float (cadr pElbow))
          (float (car pLand))  (float (cadr pLand))))
  (setq pl (vla-AddLightweightPolyline blkDef sa))
  (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
  (vl-catch-all-apply 'vla-put-Linetype (list pl "Continuous"))
  (vl-catch-all-apply 'vla-put-ConstantWidth (list pl (* 0.28 (float symScale))))

  ;; 3. Detail Code "#" Attribute cleanly above the horizontal stepped landing
  (setq txtH  (* 2.8 (float symScale))
        txtPt (list (+ (car pElbow) (* 0.5 landLen)) (+ (cadr pElbow) (* 0.9 (float symScale))) 0.0))
  (sym:add-attr-def blkDef "#" "Detail Code" codeStr txtPt txtH 0.0 13 nil "0")

  ;; Insert combined Detail Callout Block on A2D-DETAIL
  (setq insObj (vla-InsertBlock targetSpace
                 (vlax-3d-point (float (car centerPt)) (float (cadr centerPt)) 0.0)
                 blkName 1.0 1.0 1.0 0.0))
  (vl-catch-all-apply 'vla-put-Layer (list insObj (a2d:layer-name "DETAIL")))
  (sym:set-block-attrs insObj (list (cons "#" codeStr)))
  (if (and viewTag (fboundp 'a2d:set-ent-view-tag))
    (a2d:set-ent-view-tag insObj blkHandle viewTag)
    (if (and blkHandle (fboundp 'sheet:set-layout-owner))
      (sheet:set-layout-owner insObj blkHandle)
    )
  )
  insObj
)

;; Standalone Toolset Command: C:A2D-PROJ
;; Projects selected 3D block(s)/solid(s) into 1:1 Model Space views with "A2D_VIEW_META" frames.
(defun c:A2D-PROJ ( / *error* doc mspace oldCmd oldOs oldLay oldTab scratchLay
                      selFilter ss i ent entVlaList decomp allTemp solids others
                      asmBB minP maxP center3d spanX spanY spanZ vChoice placePt
                      viewDefs vd curX targetScale viewEnts bb dims vw vh basis sLay
                      blkPrefix eIdx eCodeStr createdCount clean-up)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER")
        oldTab (getvar "CTAB")
        scratchLay "_A2D_SCRATCH_PROJ"
        createdCount 0)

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
      (princ (strcat "\n[A2D-PROJ Error]: " msg))
    )
    (clean-up)
    (a2d:undo-reset doc)
    (princ)
  )

  (setq selFilter '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
  (princ "\n[A2D-PROJ] Select 3D Block(s) or Solid(s) to project: ")
  (setq ss (ssget selFilter))
  (if (or (null ss) (= (sslength ss) 0))
    (progn (princ "\n[A2D-PROJ] Cancelled.") (princ))
    (progn
      (initget "Front Top Right Left Back Bottom Iso AllPrimary")
      (setq vChoice (getkword "\nView [Front/Top/Right/Left/Back/Bottom/Iso/AllPrimary] <AllPrimary>: "))
      (if (or (null vChoice) (= vChoice "")) (setq vChoice "AllPrimary"))
      (setq placePt (getpoint "\nSpecify 1:1 Model Space placement point: "))
      (if placePt
        (progn
          (setq entVlaList nil i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  entVlaList (cons (vlax-ename->vla-object ent) entVlaList))
            (setq i (1+ i))
          )
          (setq entVlaList (reverse entVlaList))
          (a2d:undo-start doc)
          (setvar "CMDECHO" 0)
          (setvar "OSMODE" 0)
          (setvar "CTAB" "Model")
          (draft:ensure-layers doc)

          (setq decomp (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
                allTemp (car decomp)
                *A2D-TEMP-ENTS* allTemp
                solids  (cadr decomp)
                others  (caddr decomp)
                asmBB   (geom:group-bbox allTemp))
          (if asmBB
            (progn
              (setq minP (car asmBB) maxP (cadr asmBB)
                    center3d (v* (v+ minP maxP) 0.5)
                    spanX (max 1.0 (- (car maxP) (car minP)))
                    spanY (max 1.0 (- (cadr maxP) (cadr minP)))
                    spanZ (max 1.0 (- (caddr maxP) (caddr minP)))
                    targetScale (a2d:parse-scale-str (a2d:cfg 'fixed-scale)))
              (sheet:create-layout doc scratchLay nil)
              (command "_.PSPACE")
              (command "_.ZOOM" "_Window" '(0.0 0.0 0.0) '(200.0 200.0 0.0))
              (command "_.MVIEW" '(10.0 10.0) '(190.0 190.0))
              (command "_.MVIEW" "_ON" (entlast) "")
              (command "_.ZOOM" "_Extents")

              (setq viewDefs
                (cond
                  ((= vChoice "Front")  '(("FRONT"  "XZ"  (0.0 -1.0 0.0))))
                  ((= vChoice "Top")    '(("TOP"    "XY"  (0.0 0.0 1.0))))
                  ((= vChoice "Right")  '(("RIGHT"  "YZ"  (1.0 0.0 0.0))))
                  ((= vChoice "Left")   '(("LEFT"   "YZ"  (-1.0 0.0 0.0))))
                  ((= vChoice "Back")   '(("BACK"   "XZ"  (0.0 1.0 0.0))))
                  ((= vChoice "Bottom") '(("BOTTOM" "XY"  (0.0 0.0 -1.0))))
                  ((= vChoice "Iso")    '(("ISO"    "ISO" (1.0 -1.0 1.0))))
                  (T '(("FRONT" "XZ" (0.0 -1.0 0.0))
                       ("TOP"   "XY" (0.0 0.0 1.0))
                       ("RIGHT" "YZ" (1.0 0.0 0.0))
                       ("ISO"   "ISO" (1.0 -1.0 1.0))))))

              (setq curX      (car placePt)
                    blkPrefix (util:sanitize-block-prefix (util:resolve-input-block-name entVlaList))
                    eIdx      1)
              (foreach vd viewDefs
                (setq viewEnts (native:run-solprof doc mspace scratchLay solids others center3d (caddr vd))
                      dims     (geom:center-ms-ents viewEnts)
                      vw       (if dims (car dims) spanX)
                      vh       (if dims (cadr dims) spanZ)
                      basis    (math:view-basis (caddr vd))
                      eCodeStr (strcat "E" (if (< eIdx 10) (strcat "0" (itoa eIdx)) (itoa eIdx))))
                (ms2d:place-1to1-view-named doc mspace viewEnts
                  (list (+ curX (* 0.5 vw)) (cadr placePt)) targetScale
                  (vla-get-Handle (car entVlaList)) nil
                  blkPrefix eCodeStr (sym:default-view-title (car vd)))
                (a2d:create-view-frame mspace (vla-get-Handle (car entVlaList))
                  (car vd) (cadr vd) targetScale center3d
                  (list (+ curX (* 0.5 vw)) (cadr placePt))
                  vw vh (car basis) (cadr basis))
                (setq curX (+ curX vw (* 0.35 (max spanX spanY spanZ)))
                      eIdx (1+ eIdx)
                      createdCount (1+ createdCount))
              )
            )
          )
          (clean-up)
          (setvar "CTAB" "Model")
          (princ (strcat "\n[A2D-PROJ OK] Projected " (itoa createdCount) " 1:1 view(s) into Model Space."))
        )
      )
    )
  )
  (princ)
)


(princ)
