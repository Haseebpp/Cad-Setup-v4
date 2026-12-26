;;; ============================================================================
;;; 05_SCA2D_Stage_Gizmos.lsp - 3D Spatial Gizmos, Origin Guard, Zones & 2-Way Sync
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 3 - Industrial 3D Staging Gizmos, 3D Origin Guard & Zones
;;; Fixes    :
;;;   - Rigid basis-to-world-tmatrix orientation for ALL 3D view arrows & sections
;;;   - Exact OCS read-blk-transform + ray-hit-plane for interactive 3D gizmos
;;;   - Local-Y 180-deg section flip + automatic child detail gizmo re-snap
;;;   - Embedded detail frames lying flat on parent section plane surface
;;;   - Full 2-way Gizmo <-> Card 2 sync (copy-stable, deleted -> ACTIVE=nil)
;;;   - 3D Origin Guard (SCA2D_STAGE_ORIGIN) & 3-Level SCA2D-ZONE boxes!
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-GIZMO-SEQ*)) (setq *SCA2D-GIZMO-SEQ* 0))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: 3D TRANSFORM, OCS AXIS & COLOR/TRANSPARENCY PRIMITIVES
;;; ----------------------------------------------------------------------------

(defun sca2d:gizmo-unique-blk (prefix / nm)
  (setq *SCA2D-GIZMO-SEQ* (1+ *SCA2D-GIZMO-SEQ*)
        nm (strcat prefix "_" (itoa *SCA2D-GIZMO-SEQ*)))
  (while (tblsearch "BLOCK" nm)
    (setq *SCA2D-GIZMO-SEQ* (1+ *SCA2D-GIZMO-SEQ*)
          nm (strcat prefix "_" (itoa *SCA2D-GIZMO-SEQ*)))
  )
  nm
)

;; Rigid 4x4 transform mapping local block XYZ -> world (p0, xAx, yAx, zAx)
(defun sca2d:basis-to-world-tmatrix (p0 xAx yAx zAx)
  (vlax-tmatrix
    (list
      (list (float (car xAx))   (float (car yAx))   (float (car zAx))   (float (car p0)))
      (list (float (cadr xAx))  (float (cadr yAx))  (float (cadr zAx))  (float (cadr p0)))
      (list (float (caddr xAx)) (float (caddr yAx)) (float (caddr zAx)) (float (caddr p0)))
      (list 0.0 0.0 0.0 1.0)))
)

;; Read exact live world origin, signed orthonormal axes & scales of any INSERT
(defun sca2d:read-blk-transform (blkObj / p0 ocsNorm rot sx sy sz ocsX ocsY blkX blkY blkZ effX effY effZ)
  (if (not (sca2d:live-vla-p blkObj))
    nil
    (progn
      (setq p0      (sca2d:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list blkObj)))
            ocsNorm (sca2d:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list blkObj)))
            rot     (vl-catch-all-apply 'vla-get-Rotation (list blkObj))
            sx      (vl-catch-all-apply 'vla-get-XScaleFactor (list blkObj))
            sy      (vl-catch-all-apply 'vla-get-YScaleFactor (list blkObj))
            sz      (vl-catch-all-apply 'vla-get-ZScaleFactor (list blkObj)))
      (if (null p0)      (setq p0 '(0.0 0.0 0.0)))
      (if (null ocsNorm) (setq ocsNorm '(0.0 0.0 1.0)))
      (if (not (numberp rot)) (setq rot 0.0))
      (if (not (numberp sx))  (setq sx 1.0))
      (if (not (numberp sy))  (setq sy 1.0))
      (if (not (numberp sz))  (setq sz 1.0))
      (setq ocsNorm (scmath:vnorm ocsNorm)
            ocsX    (scmath:vnorm (trans '(1.0 0.0 0.0) ocsNorm 0 T))
            ocsY    (scmath:vnorm (trans '(0.0 1.0 0.0) ocsNorm 0 T))
            blkX    (scmath:vnorm (scmath:v+ (scmath:v* ocsX (cos rot)) (scmath:v* ocsY (sin rot))))
            blkY    (scmath:vnorm (scmath:v+ (scmath:v* ocsX (- (sin rot))) (scmath:v* ocsY (cos rot))))
            blkZ    ocsNorm
            effX    (if (< sx 0.0) (scmath:v* blkX -1.0) blkX)
            effY    (if (< sy 0.0) (scmath:v* blkY -1.0) blkY)
            effZ    (if (< sz 0.0) (scmath:v* blkZ -1.0) blkZ))
      (list (cons 'p0 p0) (cons 'x-ax effX) (cons 'y-ax effY) (cons 'z-ax effZ)
            (cons 'sx (max 1e-4 (abs sx))) (cons 'sy (max 1e-4 (abs sy))) (cons 'sz (max 1e-4 (abs sz))))
    )
  )
)

(defun sca2d:project-point-to-plane (pt p0 xAx yAx zAx / rel u v d projPt)
  (setq rel    (scmath:v- pt p0)
        u      (scmath:vdot rel xAx)
        v      (scmath:vdot rel yAx)
        d      (scmath:vdot rel zAx)
        projPt (scmath:v+ p0 (scmath:v+ (scmath:v* xAx u) (scmath:v* yAx v))))
  (list projPt u v d)
)

(defun sca2d:ray-hit-plane (pickPtUcs p0 zAx / rayPt camDir denom tVal)
  (setq rayPt  (trans pickPtUcs 1 0)
        camDir (scmath:vnorm (trans (getvar "VIEWDIR") 1 0 T))
        denom  (scmath:vdot camDir zAx))
  (if (> (abs denom) 0.04)
    (progn
      (setq tVal (/ (scmath:vdot (scmath:v- p0 rayPt) zAx) denom))
      (scmath:v+ rayPt (scmath:v* camDir tVal))
    )
    (car (sca2d:project-point-to-plane rayPt p0 '(1.0 0.0 0.0) '(0.0 1.0 0.0) zAx))
  )
)

(defun sca2d:gizmo-transform-sig (vlaObj / xf p0 zAx sx sy sz)
  (setq xf (sca2d:read-blk-transform vlaObj))
  (if xf
    (progn
      (setq p0  (cdr (assoc 'p0 xf))
            zAx (cdr (assoc 'z-ax xf))
            sx  (cdr (assoc 'sx xf))
            sy  (cdr (assoc 'sy xf))
            sz  (cdr (assoc 'sz xf)))
      (strcat (rtos (car p0) 2 2) "," (rtos (cadr p0) 2 2) "," (rtos (caddr p0) 2 2) "|"
              (rtos (car zAx) 2 3) "," (rtos (cadr zAx) 2 3) "," (rtos (caddr zAx) 2 3) "|"
              (rtos sx 2 3) "," (rtos sy 2 3) "," (rtos sz 2 3))
    )
    "NONE"
  )
)

(defun sca2d:gizmo-apply-rgb (vlaObj rgbList / tc)
  (if (and (sca2d:live-vla-p vlaObj) (listp rgbList) (>= (length rgbList) 3))
    (progn
      (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list vlaObj)))
      (if (and tc (not (vl-catch-all-error-p tc)))
        (progn
          (vl-catch-all-apply 'vla-SetRGB (list tc (fix (nth 0 rgbList)) (fix (nth 1 rgbList)) (fix (nth 2 rgbList))))
          (vl-catch-all-apply 'vla-put-TrueColor (list vlaObj tc))
        )
      )
    )
  )
)

(defun sca2d:gizmo-set-transp (vlaObj pct / en ed cleaned alpha)
  (if (and (sca2d:live-vla-p vlaObj) (numberp pct) (> pct 0))
    (progn
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list vlaObj)))
      (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
        (progn
          (setq alpha   (fix (* 255.0 (/ (- 100.0 (min 90.0 (max 0.0 (float pct)))) 100.0)))
                cleaned (vl-remove-if '(lambda (p) (= (car p) 440)) ed)
                cleaned (append cleaned (list (cons 440 (+ 33554432 alpha)))))
          (vl-catch-all-apply 'entmod (list cleaned))
        )
      )
    )
  )
)

(defun sca2d:gizmo-add-line (blkDef p1 p2 rgb / ln)
  (setq ln (vla-AddLine blkDef
             (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
             (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))))
  (vl-catch-all-apply 'vla-put-Layer (list ln "0"))
  (sca2d:gizmo-apply-rgb ln rgb)
  ln
)

(defun sca2d:gizmo-add-3dface (blkDef p1 p2 p3 p4 rgb transpPct / f)
  (setq f (vl-catch-all-apply 'vla-Add3DFace
            (list blkDef
                  (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
                  (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))
                  (vlax-3d-point (float (car p3)) (float (cadr p3)) (float (caddr p3)))
                  (vlax-3d-point (float (car p4)) (float (cadr p4)) (float (caddr p4))))))
  (if (sca2d:live-vla-p f)
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list f "0"))
      (sca2d:gizmo-apply-rgb f rgb)
      (sca2d:gizmo-set-transp f transpPct)
      f
    )
    nil
  )
)

(defun sca2d:gizmo-add-rect (blkDef x1 y1 x2 y2 zElev wid rgb / sa pl)
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list (float x1) (float y1) (float x2) (float y1)
          (float x2) (float y2) (float x1) (float y2)))
  (setq pl (vla-AddLightweightPolyline blkDef sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Elevation (list pl (float zElev)))
  (if (> wid 0.0) (vl-catch-all-apply 'vla-put-ConstantWidth (list pl (float wid))))
  (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
  (sca2d:gizmo-apply-rgb pl rgb)
  pl
)

(defun sca2d:gizmo-add-text (blkDef txt pt txtH rgb / tObj)
  (setq tObj (vla-AddText blkDef txt
               (vlax-3d-point (float (car pt)) (float (cadr pt)) (float (caddr pt)))
               (max 1.0 (float txtH))))
  (vl-catch-all-apply 'vla-put-Layer (list tObj "0"))
  (sca2d:gizmo-apply-rgb tObj rgb)
  tObj
)

(defun sca2d:section-palette (idx / pal)
  (setq pal '((255 135 55) (80 235 160) (255 95 145) (110 190 255) (245 210 75) (195 125 255)))
  (nth (rem (max 0 (fix idx)) (length pal)) pal)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: 3D GIZMO BLOCK DEFINITIONS
;;; ----------------------------------------------------------------------------

;; 1. 3D Elevation Arrow (tip at 0,0,0 pointing -Z into assembly; shaft along +Z)
(defun sca2d:gizmo-make-view-arrow (doc code labelTxt arrowLen rgb /
                                    blkName blkDef headLen headW shaftW tailW
                                    pTip b1 b2 b3 b4 pt txtH fullLbl)
  (setq blkName  (sca2d:gizmo-unique-blk "SCA2D_GVIEW")
        blkDef   (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        arrowLen (max 25.0 (float arrowLen))
        headLen  (* 0.38 arrowLen)
        headW    (* 0.20 arrowLen)
        shaftW   (* 0.045 arrowLen)
        tailW    (* 0.16 arrowLen)
        txtH     (max 6.0 (* 0.22 arrowLen))
        fullLbl  (strcat code " " labelTxt)
        pTip     '(0.0 0.0 0.0)
        b1       (list headW 0.0 headLen)
        b2       (list 0.0 headW headLen)
        b3       (list (- headW) 0.0 headLen)
        b4       (list 0.0 (- headW) headLen))

  (sca2d:gizmo-add-3dface blkDef pTip b1 b2 b2 rgb 20)
  (sca2d:gizmo-add-3dface blkDef pTip b2 b3 b3 rgb 20)
  (sca2d:gizmo-add-3dface blkDef pTip b3 b4 b4 rgb 20)
  (sca2d:gizmo-add-3dface blkDef pTip b4 b1 b1 rgb 20)
  (sca2d:gizmo-add-3dface blkDef b1 b2 b3 b4 rgb 20)
  (foreach pt (list b1 b2 b3 b4) (sca2d:gizmo-add-line blkDef pTip pt rgb))
  (sca2d:gizmo-add-line blkDef b1 b2 rgb)
  (sca2d:gizmo-add-line blkDef b2 b3 rgb)
  (sca2d:gizmo-add-line blkDef b3 b4 rgb)
  (sca2d:gizmo-add-line blkDef b4 b1 rgb)
  (sca2d:gizmo-add-3dface blkDef (list (- shaftW) 0.0 headLen) (list shaftW 0.0 headLen) (list shaftW 0.0 arrowLen) (list (- shaftW) 0.0 arrowLen) rgb 25)
  (sca2d:gizmo-add-3dface blkDef (list 0.0 (- shaftW) headLen) (list 0.0 shaftW headLen) (list 0.0 shaftW arrowLen) (list 0.0 (- shaftW) arrowLen) rgb 25)
  (sca2d:gizmo-add-line blkDef (list 0.0 0.0 headLen) (list 0.0 0.0 arrowLen) rgb)
  (sca2d:gizmo-add-rect blkDef (- tailW) (- tailW) tailW tailW arrowLen (* 0.025 arrowLen) rgb)
  (sca2d:gizmo-add-text blkDef fullLbl (list (* -0.30 (strlen fullLbl) txtH) (* 1.35 tailW) arrowLen) txtH rgb)
  blkName
)

;; 2. Semi-Transparent Planar Section Sheet (Z=0, viewing arrows strictly along -Z)
(defun sca2d:gizmo-make-section-plane (doc code hw hh rgb /
                                       blkName blkDef maxDim borderW aLen aHead aW tickL txtH
                                       pl lblRgb sx sy _AddDirArrow)
  (setq blkName (sca2d:gizmo-unique-blk "SCA2D_GSEC")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        hw      (max 20.0 (float hw))
        hh      (max 20.0 (float hh))
        maxDim  (max hw hh)
        borderW (max 1.2 (* 0.014 maxDim))
        aLen    (max 18.0 (* 0.22 maxDim))
        aHead   (* 0.42 aLen)
        aW      (* 0.22 aLen)
        tickL   (max 8.0 (* 0.10 maxDim))
        txtH    (max 8.0 (* 0.11 maxDim))
        lblRgb  '(255 255 220))

  (setq pl (sca2d:gizmo-add-rect blkDef (- hw) (- hh) hw hh 0.0 borderW rgb))
  (sca2d:gizmo-add-3dface blkDef (list (- hw) (- hh) 0.0) (list hw (- hh) 0.0) (list hw hh 0.0) (list (- hw) hh 0.0) rgb 65)
  (sca2d:gizmo-add-line blkDef (list (- tickL) 0.0 0.0) (list tickL 0.0 0.0) rgb)
  (sca2d:gizmo-add-line blkDef (list 0.0 (- tickL) 0.0) (list 0.0 tickL 0.0) rgb)
  (foreach sx '(-1.0 1.0)
    (foreach sy '(-1.0 1.0)
      (sca2d:gizmo-add-line blkDef (list (* sx hw) (* sy hh) 0.0) (list (* sx (- hw tickL)) (* sy hh) 0.0) lblRgb)
      (sca2d:gizmo-add-line blkDef (list (* sx hw) (* sy hh) 0.0) (list (* sx hw) (* sy (- hh tickL)) 0.0) lblRgb)
    )
  )

  (defun _AddDirArrow (ax ay / pBase pTip pL pR pU pD)
    (setq pBase (list ax ay 0.0)
          pTip  (list ax ay (- aLen))
          pL    (list (- ax aW) ay (- aHead aLen))
          pR    (list (+ ax aW) ay (- aHead aLen))
          pU    (list ax (+ ay aW) (- aHead aLen))
          pD    (list ax (- ay aW) (- aHead aLen)))
    (sca2d:gizmo-add-line blkDef pBase pTip lblRgb)
    (sca2d:gizmo-add-3dface blkDef pTip pL pU pU rgb 15)
    (sca2d:gizmo-add-3dface blkDef pTip pU pR pR rgb 15)
    (sca2d:gizmo-add-3dface blkDef pTip pR pD pD rgb 15)
    (sca2d:gizmo-add-3dface blkDef pTip pD pL pL rgb 15)
  )
  (_AddDirArrow 0.0 hh)
  (_AddDirArrow 0.0 (- hh))
  (_AddDirArrow hw 0.0)
  (_AddDirArrow (- hw) 0.0)

  (sca2d:gizmo-add-text blkDef (strcat code "-" code) (list (+ (- hw) (* 0.4 txtH)) (- hh (* 1.45 txtH)) 0.5) txtH lblRgb)
  blkName
)

;; 3. Embedded Detail Callout Frame (DET_BOX or DET_CIR, flat on Z=0 w/ -Z direction tick)
(defun sca2d:gizmo-make-detail-frame (doc code hw hh isCircleP scaleStr rgb /
                                      blkName blkDef rad maxDim borderW tickL txtH circ lblRgb)
  (setq blkName (sca2d:gizmo-unique-blk "SCA2D_GDET")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        hw      (max 10.0 (float hw))
        hh      (max 10.0 (float hh))
        rad     (max hw hh)
        maxDim  rad
        borderW (max 1.0 (* 0.045 maxDim))
        tickL   (max 4.0 (* 0.20 maxDim))
        txtH    (max 5.0 (* 0.24 maxDim))
        lblRgb  '(255 245 120))
  (if isCircleP
    (progn
      (setq circ (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ "0"))
      (sca2d:gizmo-apply-rgb circ rgb)
    )
    (progn
      (sca2d:gizmo-add-rect blkDef (- hw) (- hh) hw hh 0.0 borderW rgb)
      (sca2d:gizmo-add-rect blkDef (* -0.94 hw) (* -0.94 hh) (* 0.94 hw) (* 0.94 hh) 0.1 (* 0.4 borderW) lblRgb)
      (sca2d:gizmo-add-3dface blkDef (list (- hw) (- hh) 0.0) (list hw (- hh) 0.0) (list hw hh 0.0) (list (- hw) hh 0.0) rgb 78)
    )
  )
  (sca2d:gizmo-add-line blkDef (list (* -0.18 maxDim) 0.0 0.2) (list (* 0.18 maxDim) 0.0 0.2) lblRgb)
  (sca2d:gizmo-add-line blkDef (list 0.0 (* -0.18 maxDim) 0.2) (list 0.0 (* 0.18 maxDim) 0.2) lblRgb)
  (sca2d:gizmo-add-line blkDef '(0.0 0.0 0.0) (list 0.0 0.0 (- tickL)) lblRgb)
  (sca2d:gizmo-add-text blkDef (strcat code " (" scaleStr ")") (list (+ hw (* 0.25 txtH)) (- hh (* 0.9 txtH)) 0.3) txtH lblRgb)
  blkName
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: GIZMO XRECORD METADATA, ORIENTED PLACEMENT & COPY-STABLE SORT
;;; ----------------------------------------------------------------------------

(defun sca2d:gizmo-write-meta (vlaObj ownerHandle kind code parentCode scaleStr labelStr rawName /
                               extDict xrec tvTypes tvData)
  (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list vlaObj)))
  (if (and extDict (not (vl-catch-all-error-p extDict)))
    (progn
      (vl-catch-all-apply 'vla-Remove (list extDict "SCA2D_STAGE_META"))
      (setq xrec (vl-catch-all-apply 'vla-AddXRecord (list extDict "SCA2D_STAGE_META")))
      (if (and xrec (not (vl-catch-all-error-p xrec)))
        (progn
          ;; Use safe DXF codes 300..306 (never code 5 Handle!)
          (setq tvTypes (vlax-make-safearray vlax-vbInteger '(0 . 6))
                tvData  (vlax-make-safearray vlax-vbVariant '(0 . 6)))
          (vlax-safearray-fill tvTypes '(300 301 302 303 304 305 306))
          (vlax-safearray-fill tvData  (list (if ownerHandle ownerHandle "")
                                             (if kind kind "")
                                             (if code code "")
                                             (if parentCode parentCode "-")
                                             (if scaleStr scaleStr "1:50")
                                             (if labelStr labelStr "")
                                             (if rawName rawName "")))
          (vl-catch-all-apply 'vla-SetXRecordData (list xrec tvTypes tvData))
          T
        )
        nil
      )
    )
    nil
  )
)

;; Backward-compatible reader supporting BOTH new 300..306 AND legacy 1..7 codes!
(defun sca2d:gizmo-read-meta (vlaObj / hasDict extDict xrec tvTypes tvData types vals i c out)
  (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list vlaObj)))
  (if (and (not (vl-catch-all-error-p hasDict)) (= hasDict :vlax-true))
    (progn
      (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list vlaObj))
            xrec    (if (and extDict (not (vl-catch-all-error-p extDict)))
                      (vl-catch-all-apply 'vla-Item (list extDict "SCA2D_STAGE_META"))
                      nil))
      (if (and xrec (not (vl-catch-all-error-p xrec)))
        (progn
          (vl-catch-all-apply 'vla-GetXRecordData (list xrec 'tvTypes 'tvData))
          (if (and tvTypes tvData)
            (progn
              (setq types (vlax-safearray->list tvTypes)
                    vals  (mapcar 'vlax-variant-value (vlax-safearray->list tvData))
                    i     0
                    out   nil)
              (while (< i (length types))
                (setq c (nth i types))
                (cond
                  ((or (= c 300) (= c 1)) (setq out (cons (cons 'owner    (nth i vals)) out)))
                  ((or (= c 301) (= c 2)) (setq out (cons (cons 'kind     (nth i vals)) out)))
                  ((or (= c 302) (= c 3)) (setq out (cons (cons 'code     (nth i vals)) out)))
                  ((or (= c 303) (= c 4)) (setq out (cons (cons 'parent   (nth i vals)) out)))
                  ((or (= c 304) (= c 5)) (setq out (cons (cons 'scale    (nth i vals)) out)))
                  ((or (= c 305) (= c 6)) (setq out (cons (cons 'label    (nth i vals)) out)))
                  ((or (= c 306) (= c 7)) (setq out (cons (cons 'raw-name (nth i vals)) out)))
                )
                (setq i (1+ i))
              )
              (reverse out)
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

(defun sca2d:place-gizmo-block (mspace blkName p0 xAx yAx zAx
                                ownerHandle kind code parentCode scaleStr labelStr rawName / insObj)
  (setq insObj (vla-InsertBlock mspace (vlax-3d-point 0.0 0.0 0.0) blkName 1.0 1.0 1.0 0.0))
  (vl-catch-all-apply 'vla-put-Layer (list insObj (sca2d:layer-name "STAGE")))
  (vl-catch-all-apply 'vla-TransformBy (list insObj (sca2d:basis-to-world-tmatrix p0 xAx yAx zAx)))
  (sca2d:gizmo-write-meta insObj ownerHandle kind code parentCode scaleStr labelStr rawName)
  insObj
)

(defun sca2d:gizmos-collect (ownerFilterOrNil kindFilterOrNil /
                             stageLay ss i ent vlaObj meta res)
  (setq stageLay (sca2d:layer-name "STAGE")
        ss       (ssget "_X" (list '(0 . "INSERT") '(410 . "Model") (cons 8 stageLay)))
        res      nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p vlaObj)
          (progn
            (setq meta (sca2d:gizmo-read-meta vlaObj))
            (if (and meta
                     (or (null ownerFilterOrNil) (= (cdr (assoc 'owner meta)) ownerFilterOrNil))
                     (or (null kindFilterOrNil)  (= (strcase (cdr (assoc 'kind meta))) (strcase kindFilterOrNil))))
              (setq res (cons (list (cons 'obj    vlaObj)
                                    (cons 'handle (vla-get-Handle vlaObj))
                                    (cons 'meta   meta))
                              res))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

(defun sca2d:gizmos-clear (ownerFilterOrNil kindFilterOrNil / items it cnt)
  (setq items (sca2d:gizmos-collect ownerFilterOrNil kindFilterOrNil) cnt 0)
  (foreach it items
    (if (sca2d:safe-delete (cdr (assoc 'obj it)))
      (setq cnt (1+ cnt))
    )
  )
  cnt
)

(defun sca2d:hex-to-num (hStr / s i len ch code d acc)
  (setq s (strcase (vl-string-trim " \t" (if hStr hStr ""))) len (strlen s) i 1 acc 0.0)
  (while (<= i len)
    (setq ch   (substr s i 1)
          code (ascii ch)
          d    (cond ((and (>= code 48) (<= code 57)) (- code 48))
                     ((and (>= code 65) (<= code 70)) (- code 55))
                     (T 0))
          acc  (+ (* acc 16.0) (float d))
          i    (1+ i))
  )
  acc
)

;; Copy-stable gizmo sorter (COPY never hijacks existing V01/S01/D01 slots!)
(defun sca2d:gizmos-sort-stable (rawGizmos builtHandles / builtU)
  (setq builtU (mapcar 'strcase (if builtHandles builtHandles nil)))
  (vl-sort rawGizmos
    (function
      (lambda (a b / ha hb exA exB hnA hnB)
        (setq ha  (strcase (if (cdr (assoc 'handle a)) (cdr (assoc 'handle a)) ""))
              hb  (strcase (if (cdr (assoc 'handle b)) (cdr (assoc 'handle b)) ""))
              exA (if (member ha builtU) 0 1)
              exB (if (member hb builtU) 0 1)
              hnA (sca2d:hex-to-num ha)
              hnB (sca2d:hex-to-num hb))
        (if (/= exA exB) (< exA exB) (< hnA hnB))
      )
    )
  )
)

;; Snap a child detail gizmo cleanly onto its parent section plane surface
(defun sca2d:snap-detail-to-section (detObj secObj / detXf secXf secP0 secX secY secZ detP0 proj snapPt sx sy sz)
  (if (and (sca2d:live-vla-p detObj) (sca2d:live-vla-p secObj))
    (progn
      (setq detXf  (sca2d:read-blk-transform detObj)
            secXf  (sca2d:read-blk-transform secObj)
            detP0  (cdr (assoc 'p0 detXf))
            sx     (cdr (assoc 'sx detXf))
            sy     (cdr (assoc 'sy detXf))
            sz     (cdr (assoc 'sz detXf))
            secP0  (cdr (assoc 'p0 secXf))
            secX   (cdr (assoc 'x-ax secXf))
            secY   (cdr (assoc 'y-ax secXf))
            secZ   (cdr (assoc 'z-ax secXf))
            proj   (sca2d:project-point-to-plane detP0 secP0 secX secY secZ)
            snapPt (scmath:v+ (car proj) (scmath:v* secZ 0.5)))
      (vl-catch-all-apply 'vla-put-Normal         (list detObj (vlax-3d-point 0.0 0.0 1.0)))
      (vl-catch-all-apply 'vla-put-Rotation       (list detObj 0.0))
      (vl-catch-all-apply 'vla-put-XScaleFactor   (list detObj sx))
      (vl-catch-all-apply 'vla-put-YScaleFactor   (list detObj sy))
      (vl-catch-all-apply 'vla-put-ZScaleFactor   (list detObj 1.0))
      (vl-catch-all-apply 'vla-put-InsertionPoint (list detObj (vlax-3d-point 0.0 0.0 0.0)))
      (vl-catch-all-apply 'vla-TransformBy        (list detObj (sca2d:basis-to-world-tmatrix snapPt secX secY secZ)))
      T
    )
    nil
  )
)

;; Flip any 3D section gizmo 180 deg around its OWN local Y axis (keeping up-axis upright
;; & handle intact!) AND re-snap all its child detail gizmos onto the flipped plane!
(defun sca2d:gizmo-flip-section (secObj / xf p0 xAx yAx zAx sx sy sz newX newZ meta own code dets d dMeta)
  (if (sca2d:live-vla-p secObj)
    (progn
      (setq xf   (sca2d:read-blk-transform secObj)
            p0   (cdr (assoc 'p0 xf))
            xAx  (cdr (assoc 'x-ax xf))
            yAx  (cdr (assoc 'y-ax xf))
            zAx  (cdr (assoc 'z-ax xf))
            sx   (cdr (assoc 'sx xf))
            sy   (cdr (assoc 'sy xf))
            sz   (cdr (assoc 'sz xf))
            newX (scmath:v* xAx -1.0)
            newZ (scmath:v* zAx -1.0))
      (vl-catch-all-apply 'vla-put-Normal         (list secObj (vlax-3d-point 0.0 0.0 1.0)))
      (vl-catch-all-apply 'vla-put-Rotation       (list secObj 0.0))
      (vl-catch-all-apply 'vla-put-XScaleFactor   (list secObj sx))
      (vl-catch-all-apply 'vla-put-YScaleFactor   (list secObj sy))
      (vl-catch-all-apply 'vla-put-ZScaleFactor   (list secObj sz))
      (vl-catch-all-apply 'vla-put-InsertionPoint (list secObj (vlax-3d-point 0.0 0.0 0.0)))
      (vl-catch-all-apply 'vla-TransformBy        (list secObj (sca2d:basis-to-world-tmatrix p0 newX yAx newZ)))

      ;; Re-snap any embedded child detail gizmos belonging to this section
      (setq meta (sca2d:gizmo-read-meta secObj))
      (if meta
        (progn
          (setq own  (cdr (assoc 'owner meta))
                code (strcase (vl-princ-to-string (cdr (assoc 'code meta))))
                dets (sca2d:gizmos-collect own "DET"))
          (foreach d dets
            (setq dMeta (cdr (assoc 'meta d)))
            (if (= (strcase (vl-princ-to-string (cdr (assoc 'parent dMeta)))) code)
              (sca2d:snap-detail-to-section (cdr (assoc 'obj d)) secObj)
            )
          )
        )
      )
      T
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: ORIENTED GIZMO SPAWNERS & 2-WAY GIZMO <-> CARD 2 SYNC
;;; ----------------------------------------------------------------------------

(defun sca2d:resolve-view-vdir (row / dv preset orient lbl kind comb)
  (setq dv     (cdr (assoc 'dir-vec row))
        preset (strcase (vl-princ-to-string (if (cdr (assoc 'view-preset row)) (cdr (assoc 'view-preset row)) "")))
        orient (strcase (vl-princ-to-string (if (cdr (assoc 'orient-str row))  (cdr (assoc 'orient-str row))  "")))
        lbl    (strcase (vl-princ-to-string (if (cdr (assoc 'label row))       (cdr (assoc 'label row))       "")))
        kind   (strcase (vl-princ-to-string (if (cdr (assoc 'kind row))        (cdr (assoc 'kind row))        "")))
        comb   (strcat preset " " orient " " lbl))
  (cond
    ((and (listp dv) (>= (length dv) 3)) (scmath:vnorm dv))
    ((or (= kind "ISO") (wcmatch comb "*ISO*,*3D*,*TRIMETRIC*,*DIMETRIC*"))
     (scmath:vnorm '(1.0 -1.0 0.8)))
    ((wcmatch comb "*BOTTOM*,*SOFFIT*,*REFLECTED*,*RCP*") '(0.0 0.0 -1.0))
    ((wcmatch comb "*TOP*,*PLAN*,*CEILING*")              '(0.0 0.0 1.0))
    ((wcmatch comb "*RIGHT*")                             '(1.0 0.0 0.0))
    ((wcmatch comb "*LEFT*")                              '(-1.0 0.0 0.0))
    ((wcmatch comb "*BACK*,*REAR*")                       '(0.0 1.0 0.0))
    (T                                                    '(0.0 -1.0 0.0))
  )
)

;; Spawn a single oriented 3D View Arrow gizmo pointing cleanly into assembly face
(defun sca2d:spawn-view-gizmo (doc mspace ownerHandle rawName minP maxP code labelTxt scaleStr vdir isIsoP /
                               cx cy cz sx sy sz span arrowLen offDist basis xAx yAx zAx tipPt blkName)
  (sca2d:ensure-layer doc "STAGE" 6 nil)
  (setq cx       (* 0.5 (+ (car minP) (car maxP)))
        cy       (* 0.5 (+ (cadr minP) (cadr maxP)))
        cz       (* 0.5 (+ (caddr minP) (caddr maxP)))
        sx       (max 50.0 (- (car maxP) (car minP)))
        sy       (max 50.0 (- (cadr maxP) (cadr minP)))
        sz       (max 50.0 (- (caddr maxP) (caddr minP)))
        span     (max sx sy sz)
        arrowLen (max 35.0 (* 0.20 span))
        offDist  (max 25.0 (* 0.14 span))
        vdir     (scmath:vnorm vdir)
        basis    (scmath:view-basis vdir)
        xAx      (car basis) yAx (cadr basis) zAx (caddr basis)
        tipPt    (cond
                   ((> (caddr zAx) 0.99)  (list cx cy (+ (caddr maxP) offDist)))
                   ((< (caddr zAx) -0.99) (list cx cy (- (caddr minP) offDist)))
                   ((> (car zAx) 0.99)    (list (+ (car maxP) offDist) cy cz))
                   ((< (car zAx) -0.99)   (list (- (car minP) offDist) cy cz))
                   ((> (cadr zAx) 0.99)   (list cx (+ (cadr maxP) offDist) cz))
                   ((< (cadr zAx) -0.99)  (list cx (- (cadr minP) offDist) cz))
                   (T (scmath:v+ (list cx cy cz) (scmath:v* zAx (+ (* 0.60 (scmath:vlen (list sx sy sz))) offDist)))))
        blkName  (sca2d:gizmo-make-view-arrow doc code labelTxt arrowLen
                   (if isIsoP '(255 205 75) '(80 225 255))))
  (sca2d:place-gizmo-block mspace blkName tipPt xAx yAx zAx
    ownerHandle "VIEW" code "-" scaleStr labelTxt rawName)
)

;; Spawn a single oriented 3D Section Plane gizmo at p0 looking along -vdir
(defun sca2d:spawn-section-gizmo (doc mspace ownerHandle rawName minP maxP code parentCode scaleStr labelTxt
                                  p0 vdir colorIdx /
                                  sx sy sz basis xAx yAx zAx hw hh blkName)
  (sca2d:ensure-layer doc "STAGE" 6 nil)
  (setq sx      (max 50.0 (- (car maxP) (car minP)))
        sy      (max 50.0 (- (cadr maxP) (cadr minP)))
        sz      (max 50.0 (- (caddr maxP) (caddr minP)))
        basis   (scmath:view-basis vdir)
        xAx     (car basis) yAx (cadr basis) zAx (caddr basis)
        hw      (max 25.0 (* 0.60 (+ (* sx (abs (car xAx))) (* sy (abs (cadr xAx))) (* sz (abs (caddr xAx))))))
        hh      (max 25.0 (* 0.60 (+ (* sx (abs (car yAx))) (* sy (abs (cadr yAx))) (* sz (abs (caddr yAx))))))
        blkName (sca2d:gizmo-make-section-plane doc code hw hh (sca2d:section-palette colorIdx)))
  (sca2d:place-gizmo-block mspace blkName p0 xAx yAx zAx
    ownerHandle "SEC" code parentCode scaleStr labelTxt rawName)
)

;; Spawn a Detail gizmo embedded flat onto a parent Section Plane (or oriented on a parent View face!)
(defun sca2d:spawn-embedded-detail (doc mspace ownerHandle rawName parentObjOrNil hitPt3d
                                    code parentCode scaleStr labelTxt hw hh isCircleP /
                                    xf p0 xAx yAx zAx proj snapPt blkName)
  (sca2d:ensure-layer doc "STAGE" 6 nil)
  (if (sca2d:live-vla-p parentObjOrNil)
    (setq xf     (sca2d:read-blk-transform parentObjOrNil)
          p0     (cdr (assoc 'p0 xf))
          xAx    (cdr (assoc 'x-ax xf))
          yAx    (cdr (assoc 'y-ax xf))
          zAx    (cdr (assoc 'z-ax xf))
          proj   (sca2d:project-point-to-plane hitPt3d p0 xAx yAx zAx)
          snapPt (scmath:v+ (car proj) (scmath:v* zAx 0.5)))
    (setq xAx    '(1.0 0.0 0.0)
          yAx    '(0.0 0.0 1.0)
          zAx    '(0.0 -1.0 0.0)
          snapPt hitPt3d)
  )
  (setq blkName (sca2d:gizmo-make-detail-frame doc code hw hh isCircleP scaleStr '(235 100 255)))
  (sca2d:place-gizmo-block mspace blkName snapPt xAx yAx zAx
    ownerHandle "DET" code parentCode scaleStr labelTxt rawName)
)

;; Spawn all 3D gizmos from Card 2 rows with proper orientation & embedded details!
(defun sca2d:gizmos-spawn-from-card2 (doc mspace ownerHandle rawName minP maxP card2Rows /
                                      cx cy cz sx sy sz span row code kind active scaleStr lbl
                                      parentCode secMap secIdx detIdx vdir p0 ax ratio flip extra
                                      bref parObj hitPt spawned)
  (sca2d:ensure-layer doc "STAGE" 6 nil)
  (setq cx     (* 0.5 (+ (car minP) (car maxP)))
        cy     (* 0.5 (+ (cadr minP) (cadr maxP)))
        cz     (* 0.5 (+ (caddr minP) (caddr maxP)))
        sx     (max 50.0 (- (car maxP) (car minP)))
        sy     (max 50.0 (- (cadr maxP) (cadr minP)))
        sz     (max 50.0 (- (caddr maxP) (caddr minP)))
        span   (max sx sy sz)
        secIdx 0
        detIdx 0
        secMap nil
        spawned nil)

  (sca2d:gizmos-clear ownerHandle nil)

  ;; Pass 1: Views & Sections (so Pass 2 details can embed onto their parent section planes!)
  (foreach row card2Rows
    (setq active (cdr (assoc 'active row)))
    (if (and (numberp active) (/= active 0))
      (progn
        (setq code       (cdr (assoc 'code row))
              kind       (strcase (vl-princ-to-string (cdr (assoc 'kind row))))
              scaleStr   (vl-princ-to-string (cdr (assoc 'scale row)))
              lbl        (vl-princ-to-string (cdr (assoc 'label row)))
              parentCode (vl-princ-to-string (if (cdr (assoc 'parent row)) (cdr (assoc 'parent row)) "-")))
        (cond
          ((wcmatch kind "SEC_*")
           (setq extra (if (and (fboundp 'scproj:parse-extra-spec) (cdr (assoc 'extra-spec row)))
                         (scproj:parse-extra-spec (cdr (assoc 'extra-spec row)))
                         nil)
                 ax    (strcase (cond ((cdr (assoc 'axis row)) (vl-princ-to-string (cdr (assoc 'axis row))))
                                      ((cdr (assoc "AXIS" extra)) (cdr (assoc "AXIS" extra)))
                                      ((= (rem secIdx 3) 0) "X")
                                      ((= (rem secIdx 3) 1) "Y")
                                      (T "Z")))
                 ratio (cond ((numberp (cdr (assoc 'ratio row))) (float (cdr (assoc 'ratio row))))
                             ((cdr (assoc "RATIO" extra)) (atof (cdr (assoc "RATIO" extra))))
                             (T 0.5))
                 flip  (or (= (cdr (assoc 'flip row)) 1) (= (cdr (assoc "FLIP" extra)) "1")))
           (cond
             ((= ax "X")
              (setq p0   (list (+ (car minP) (* ratio sx)) cy cz)
                    vdir (if flip '(-1.0 0.0 0.0) '(1.0 0.0 0.0))))
             ((= ax "Z")
              (setq p0   (list cx cy (+ (caddr minP) (* ratio sz)))
                    vdir (if flip '(0.0 0.0 -1.0) '(0.0 0.0 1.0))))
             (T
              (setq p0   (list cx (+ (cadr minP) (* ratio sy)) cz)
                    vdir (if flip '(0.0 1.0 0.0) '(0.0 -1.0 0.0))))
           )
           (setq bref   (sca2d:spawn-section-gizmo doc mspace ownerHandle rawName minP maxP
                          code parentCode scaleStr lbl p0 vdir secIdx)
                 secMap (cons (cons (strcase code) bref) secMap)
                 secIdx (1+ secIdx)
                 spawned (cons bref spawned))
          )
          ((not (wcmatch kind "DET_*"))
           (setq vdir (sca2d:resolve-view-vdir row)
                 bref (sca2d:spawn-view-gizmo doc mspace ownerHandle rawName minP maxP
                        code lbl scaleStr vdir (= kind "ISO"))
                 secMap (cons (cons (strcase code) bref) secMap)
                 spawned (cons bref spawned))
          )
        )
      )
    )
  )

  ;; Pass 2: Details (embedded directly on parent Section Plane if present!)
  (foreach row card2Rows
    (setq active (cdr (assoc 'active row))
          kind   (strcase (vl-princ-to-string (cdr (assoc 'kind row)))))
    (if (and (numberp active) (/= active 0) (wcmatch kind "DET_*"))
      (progn
        (setq code       (cdr (assoc 'code row))
              scaleStr   (vl-princ-to-string (cdr (assoc 'scale row)))
              lbl        (vl-princ-to-string (cdr (assoc 'label row)))
              parentCode (strcase (vl-princ-to-string (if (cdr (assoc 'parent row)) (cdr (assoc 'parent row)) "-")))
              parObj     (cdr (assoc parentCode secMap))
              detIdx     (1+ detIdx)
              hitPt      (list (+ (car minP) (* (min 0.85 (* 0.28 detIdx)) sx))
                               cy
                               (+ (caddr minP) (* 0.55 sz)))
              bref       (sca2d:spawn-embedded-detail doc mspace ownerHandle rawName
                           (if (and parObj (= (strcase (cdr (assoc 'kind (sca2d:gizmo-read-meta parObj)))) "SEC")) parObj nil)
                           hitPt code parentCode scaleStr lbl
                           (* 0.14 span) (* 0.14 span) (= kind "DET_CIR"))
              spawned    (cons bref spawned))
      )
    )
  )
  (reverse spawned)
)

;; Next sequential code helper (V01.., S01.., D01..)
(defun sca2d:gizmo-next-code (ownerHandle prefixChar / gizmos c2Rec rows maxN g c num)
  (setq maxN 0)
  (foreach g (sca2d:gizmos-collect ownerHandle nil)
    (setq c (strcase (vl-princ-to-string (cdr (assoc 'code (cdr (assoc 'meta g)))))))
    (if (and (> (strlen c) 1) (= (substr c 1 1) (strcase prefixChar)))
      (progn (setq num (atoi (substr c 2))) (if (> num maxN) (setq maxN num)))
    )
  )
  (if (setq c2Rec (car (sca2d:cards-collect ownerHandle "CARD2")))
    (progn
      (setq rows (nth 1 (sca2d:card-parse (cdr (assoc 'obj c2Rec)) nil *SCA2D-CARD2-TABLE-SCHEMA*)))
      (foreach g rows
        (setq c (strcase (vl-princ-to-string (cdr (assoc 'code g)))))
        (if (and (> (strlen c) 1) (= (substr c 1 1) (strcase prefixChar)))
          (progn (setq num (atoi (substr c 2))) (if (> num maxN) (setq maxN num)))
        )
      )
    )
  )
  (strcat (strcase prefixChar) (sca2d:pad2 (1+ maxN)))
)

;; 2-Way Gizmo -> Card 2 Sync:
;;   - Deduplicates user-copied gizmos (assigning fresh sequential codes via copy-stable handle-age sort!)
;;   - Appends any new gizmo not yet in Card 2
;;   - Marks Card 2 rows whose gizmo was deleted as ACTIVE = 0
;;   - Updates Card 2 IN PLACE if any change occurred!
(defun sca2d:gizmos-sync-to-card2 (doc mspace ownerHandle /
                                   c2Rec c2Obj c2Meta rawName liveRows gizmos sorted
                                   seenCodes g gObj gMeta gKind gCode newCode
                                   presentCodes updatedRows changed row rc act rowByCode
                                   item newKind insPt txtH)
  (setq c2Rec (car (sca2d:cards-collect ownerHandle "CARD2")))
  (if (null c2Rec)
    nil
    (progn
      (setq c2Obj    (cdr (assoc 'obj c2Rec))
            c2Meta   (cdr (assoc 'meta c2Rec))
            rawName  (cdr (assoc 'raw-name c2Meta))
            liveRows (nth 1 (sca2d:card-parse c2Obj nil *SCA2D-CARD2-TABLE-SCHEMA*))
            gizmos   (sca2d:gizmos-collect ownerHandle nil)
            sorted   (sca2d:gizmos-sort-stable gizmos nil)
            seenCodes nil
            presentCodes nil
            changed  nil)

      ;; 1. Detect duplicate codes from user COPY of a gizmo -> assign fresh sequential code to newer handle!
      (foreach g sorted
        (setq gObj  (cdr (assoc 'obj g))
              gMeta (cdr (assoc 'meta g))
              gKind (strcase (vl-princ-to-string (cdr (assoc 'kind gMeta))))
              gCode (strcase (vl-princ-to-string (cdr (assoc 'code gMeta)))))
        (if (member gCode seenCodes)
          (progn
            (setq newCode (sca2d:gizmo-next-code ownerHandle
                            (cond ((= gKind "SEC") "S") ((= gKind "DET") "D") (T "V"))))
            (sca2d:gizmo-write-meta gObj ownerHandle gKind newCode
              (cdr (assoc 'parent gMeta)) (cdr (assoc 'scale gMeta))
              (strcat (cdr (assoc 'label gMeta)) " (" newCode ")") rawName)
            (setq gCode newCode changed T)
          )
        )
        (setq seenCodes    (cons gCode seenCodes)
              presentCodes (cons (list gCode gKind gMeta) presentCodes))
      )

      ;; 2. Update existing Card 2 rows: mark deleted gizmos ACTIVE=0 (only if gizmos exist at all)
      (setq updatedRows nil rowByCode nil)
      (foreach row liveRows
        (setq rc  (strcase (vl-princ-to-string (cdr (assoc 'code row))))
              act (cdr (assoc 'active row))
              rowByCode (cons rc rowByCode))
        (if (and gizmos (= act 1) (not (assoc rc presentCodes)))
          (setq row (subst (cons 'active 0) (assoc 'active row) row)
                changed T)
        )
        (setq updatedRows (cons row updatedRows))
      )
      (setq updatedRows (reverse updatedRows))

      ;; 3. Append rows for any new/copied gizmos not yet listed in Card 2
      (foreach item (reverse presentCodes)
        (setq gCode (nth 0 item) gKind (nth 1 item) gMeta (nth 2 item))
        (if (not (member gCode rowByCode))
          (progn
            (setq newKind (cond ((= gKind "SEC") "SEC_PLANAR")
                                ((= gKind "DET") "DET_BOX")
                                ((wcmatch (strcase (vl-princ-to-string (cdr (assoc 'label gMeta)))) "*ISO*") "ISO")
                                (T "BASE"))
                  updatedRows (append updatedRows
                                (list
                                  (list (cons 'code      gCode)
                                        (cons 'kind      newKind)
                                        (cons 'parent    (if (cdr (assoc 'parent gMeta)) (cdr (assoc 'parent gMeta)) "-"))
                                        (cons 'sheet     "SHT_01")
                                        (cons 'scale     (if (cdr (assoc 'scale gMeta)) (cdr (assoc 'scale gMeta)) "1:50"))
                                        (cons 'style     "VISIBLE")
                                        (cons 'hidden    0)
                                        (cons 'elev-fill 0)
                                        (cons 'active    1)
                                        (cons 'label     (if (cdr (assoc 'label gMeta)) (cdr (assoc 'label gMeta)) gCode)))))
                  changed T)
          )
        )
      )

      ;; 4. Re-render Card 2 IN PLACE if anything changed
      (if changed
        (progn
          (setq insPt (sca2d:variant-safearray->list (vla-get-InsertionPoint c2Obj))
                txtH  (vla-get-Height c2Obj))
          (sca2d:card-upsert doc mspace ownerHandle "CARD2" rawName nil
            nil nil "VIEWS, SECTIONS & DETAILS (2-WAY GIZMO SYNC)"
            *SCA2D-CARD2-TABLE-SCHEMA* updatedRows insPt txtH T)
        )
      )
      updatedRows
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: 3D ORIGIN GUARD (SCA2D_STAGE_ORIGIN) & 3-LEVEL ZONE BOXES
;;; ----------------------------------------------------------------------------

(defun sca2d:origin-write (ownerHandle anchor3d / )
  (if (and ownerHandle anchor3d (fboundp 'CadSetup:ScA2dWriteXrec))
    (CadSetup:ScA2dWriteXrec ownerHandle "SCA2D_STAGE_ORIGIN"
      (list (rtos (float (car anchor3d)) 2 4)
            (rtos (float (cadr anchor3d)) 2 4)
            (rtos (float (caddr anchor3d)) 2 4)))
  )
)

(defun sca2d:origin-read (ownerHandle / xr)
  (if (and ownerHandle (fboundp 'CadSetup:ScA2dReadXrec)
           (setq xr (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_STAGE_ORIGIN"))
           (>= (length xr) 3))
    (list (atof (nth 0 xr)) (atof (nth 1 xr)) (atof (nth 2 xr)))
    nil
  )
)

;; Enforce 3D Origin Lock: if 3D assembly drifted >0.5mm from its locked SCA2D_STAGE_ORIGIN,
;; snap it back cleanly so 3D gizmos & section cuts stay aligned! Returns T if snapped back.
(defun sca2d:origin-enforce (ownerHandle rawName / en blkObj lockedPt curPt dx)
  (if (and ownerHandle (setq lockedPt (sca2d:origin-read ownerHandle))
           (setq en (handent ownerHandle))
           (sca2d:live-vla-p (setq blkObj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))))
    (progn
      (setq curPt (sca2d:variant-safearray->list (vla-get-InsertionPoint blkObj)))
      (if curPt
        (progn
          (setq dx (scmath:vlen (scmath:v- curPt lockedPt)))
          (if (> dx 0.5)
            (progn
              (vl-catch-all-apply 'vla-Move
                (list blkObj
                      (vlax-3d-point (car curPt) (cadr curPt) (caddr curPt))
                      (vlax-3d-point (car lockedPt) (cadr lockedPt) (caddr lockedPt))))
              (princ (strcat "\n[SCA2D-ORIGIN] Snapped drifted 3D assembly [" rawName "] back by "
                             (rtos dx 2 1) " mm to locked origin (use S2S-SET-ORIGIN to relocate intentionally)."))
              T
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

;; 3-Level Non-Plotting Zone Boxes on SCA2D-ZONE:
;;   Level 1: ZONE_3D (3D bounding wireframe around staged assembly + gizmos)
;;   Level 2: GRID_2D (2D master rectangle around canonical grid — protects outside user copies!)
;;   Level 3: SLOT    (individual sheet/view slot guides)
(defun sca2d:zones-clear (ownerFilterOrNil / zoneLay ss i ent obj xr own cnt)
  (setq zoneLay (sca2d:layer-name "ZONE")
        ss      (ssget "_X" (list '(410 . "Model") (cons 8 zoneLay)))
        cnt     0)
  (if (and ss (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr  (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_ZONE_META")
                  own (if (and (listp xr) (car xr)) (car xr) nil))
            (if (and own (or (null ownerFilterOrNil) (= own ownerFilterOrNil)))
              (if (sca2d:safe-delete obj) (setq cnt (1+ cnt)))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  cnt
)

;; Read Level-2 GRID_2D zone box -> (list minX minY maxX maxY) or nil
(defun sca2d:zones-read-2d-box (ownerHandle / zoneLay ss i ent obj xr res)
  (setq zoneLay (sca2d:layer-name "ZONE")
        ss      (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 zoneLay)))
        res     nil)
  (if (and ss ownerHandle (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (and (< i (sslength ss)) (null res))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_ZONE_META"))
            (if (and (listp xr) (>= (length xr) 6)
                     (= (nth 0 xr) ownerHandle)
                     (= (nth 1 xr) "GRID_2D"))
              (setq res (list (atof (nth 2 xr)) (atof (nth 3 xr)) (atof (nth 4 xr)) (atof (nth 5 xr))))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  res
)

(defun sca2d:point-in-zone-p (pt2d zoneBox pad / px py)
  (if (and pt2d zoneBox (>= (length zoneBox) 4))
    (progn
      (setq px (float (car pt2d)) py (float (cadr pt2d)) pad (float (if pad pad 0.0)))
      (and (>= px (- (nth 0 zoneBox) pad))
           (<= px (+ (nth 2 zoneBox) pad))
           (>= py (- (nth 1 zoneBox) pad))
           (<= py (+ (nth 3 zoneBox) pad)))
    )
    T
  )
)

(if (not (boundp '*SCA2D-ZONE-VISIBLE*)) (setq *SCA2D-ZONE-VISIBLE* nil))

(defun sca2d:zones-apply-layer-vis (doc / zoneLay layObj layEnt ed colVal newCol)
  (setq zoneLay (sca2d:ensure-layer doc "ZONE" 32 nil))
  (if (and doc (= (type doc) 'VLA-OBJECT)
           (sca2d:live-vla-p (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) zoneLay)))))
    (progn
      (vl-catch-all-apply 'vla-put-Plottable (list layObj :vlax-false))
      (vl-catch-all-apply 'vla-put-LayerOn   (list layObj (if *SCA2D-ZONE-VISIBLE* :vlax-true :vlax-false)))
    )
    ;; Pure-DXF fallback (works in headless accoreconsole.exe too!)
    (if (and (setq layEnt (tblobjname "LAYER" zoneLay)) (setq ed (entget layEnt)))
      (progn
        (setq colVal (abs (if (numberp (cdr (assoc 62 ed))) (cdr (assoc 62 ed)) 32))
              newCol (if *SCA2D-ZONE-VISIBLE* colVal (- colVal))
              ed     (subst (cons 62 newCol) (assoc 62 ed) ed)
              ed     (if (assoc 290 ed) (subst '(290 . 0) (assoc 290 ed) ed) (append ed '((290 . 0)))))
        (vl-catch-all-apply 'entmod (list ed))
      )
    )
  )
)

;; Legacy A2B 3-Level Color-Coded Zone Boxes (hidden & non-plotting by default; toggle via S2Z):
;;   Level 1 (ZONE_3D) : Violet RGB(215,95,255) 12-edge 3D wireframe around stageBB + pad3d
;;   Level 2 (GRID_2D) : Gold/Amber RGB(255,205,55) outer box around 2D canonical grid + dock
;;   Level 3 (SLOT_2D) : Views Cyan(0,215,255), Sections Emerald(45,225,125), Details Orange(255,165,40), Dock Lavender(180,140,255)
(defun sca2d:zones-draw-3level (doc mspace ownerHandle rawName asmMinP asmMaxP gridMinP gridMaxP slotBoxes /
                                zoneLay _AddRect _AddLine3d _AddLbl
                                span3d pad3d z1x z1y z1z z2x z2y z2z slot sCode sRgb)
  (setq zoneLay (sca2d:ensure-layer doc "ZONE" 32 nil))
  (sca2d:zones-clear ownerHandle)

  (defun _AddRect (x1 y1 x2 y2 zElev kindStr rgb / sa pl)
    (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
    (vlax-safearray-fill sa (list (float x1) (float y1) (float x2) (float y1)
                                  (float x2) (float y2) (float x1) (float y2)))
    (setq pl (vla-AddLightweightPolyline mspace sa))
    (vla-put-Closed pl :vlax-true)
    (vl-catch-all-apply 'vla-put-Elevation (list pl (float zElev)))
    (vl-catch-all-apply 'vla-put-Layer (list pl zoneLay))
    (sca2d:gizmo-apply-rgb pl rgb)
    (if (fboundp 'CadSetup:ScA2dWriteXrec)
      (CadSetup:ScA2dWriteXrec (vla-get-Handle pl) "SCA2D_ZONE_META"
        (list ownerHandle kindStr
              (rtos (float x1) 2 4) (rtos (float y1) 2 4)
              (rtos (float x2) 2 4) (rtos (float y2) 2 4)))
    )
    pl
  )

  (defun _AddLine3d (pA pB kindStr rgb / ln)
    (setq ln (vla-AddLine mspace
               (vlax-3d-point (float (car pA)) (float (cadr pA)) (float (caddr pA)))
               (vlax-3d-point (float (car pB)) (float (cadr pB)) (float (caddr pB)))))
    (vl-catch-all-apply 'vla-put-Layer (list ln zoneLay))
    (sca2d:gizmo-apply-rgb ln rgb)
    (if (fboundp 'CadSetup:ScA2dWriteXrec)
      (CadSetup:ScA2dWriteXrec (vla-get-Handle ln) "SCA2D_ZONE_META" (list ownerHandle kindStr "0" "0" "0" "0"))
    )
    ln
  )

  (defun _AddLbl (pt txt txtH kindStr rgb / mt)
    (setq mt (vla-AddText mspace txt (vlax-3d-point (float (car pt)) (float (cadr pt)) (float (caddr pt))) (max 6.0 (float txtH))))
    (vl-catch-all-apply 'vla-put-Layer (list mt zoneLay))
    (sca2d:gizmo-apply-rgb mt rgb)
    (if (fboundp 'CadSetup:ScA2dWriteXrec)
      (CadSetup:ScA2dWriteXrec (vla-get-Handle mt) "SCA2D_ZONE_META" (list ownerHandle kindStr "0" "0" "0" "0"))
    )
    mt
  )

  ;; Level 1: 3D Stage Zone (12-edge Violet 3D wireframe around stageBB + pad3d)
  (if (and asmMinP asmMaxP)
    (progn
      (setq span3d (max 100.0 (- (float (car asmMaxP)) (float (car asmMinP)))
                              (- (float (cadr asmMaxP)) (float (cadr asmMinP)))
                              (- (float (caddr asmMaxP)) (float (caddr asmMinP))))
            pad3d  (max 25.0 (* 0.04 span3d))
            z1x (- (float (car asmMinP)) pad3d)   z1y (- (float (cadr asmMinP)) pad3d)   z1z (- (float (caddr asmMinP)) pad3d)
            z2x (+ (float (car asmMaxP)) pad3d)   z2y (+ (float (cadr asmMaxP)) pad3d)   z2z (+ (float (caddr asmMaxP)) pad3d))
      (_AddRect z1x z1y z2x z2y z1z "ZONE_3D" '(215 95 255))
      (_AddRect z1x z1y z2x z2y z2z "ZONE_3D" '(215 95 255))
      (_AddLine3d (list z1x z1y z1z) (list z1x z1y z2z) "ZONE_3D" '(215 95 255))
      (_AddLine3d (list z2x z1y z1z) (list z2x z1y z2z) "ZONE_3D" '(215 95 255))
      (_AddLine3d (list z2x z2y z1z) (list z2x z2y z2z) "ZONE_3D" '(215 95 255))
      (_AddLine3d (list z1x z2y z1z) (list z1x z2y z2z) "ZONE_3D" '(215 95 255))
      (_AddLbl (list z1x (+ z2y (* 0.4 pad3d)) z1z)
        (strcat "ZONE 1 [3D STAGE] : " rawName) (max 12.0 (* 0.015 span3d)) "ZONE_3D" '(215 95 255))
    )
  )

  ;; Level 2: 2D Grid Zone (Gold/Amber master clean-before-rebuild fence)
  (if (and gridMinP gridMaxP)
    (progn
      (_AddRect (car gridMinP) (cadr gridMinP) (car gridMaxP) (cadr gridMaxP) 0.0 "GRID_2D" '(255 205 55))
      (_AddLbl (list (car gridMinP) (+ (cadr gridMaxP) 30.0) 0.0)
        (strcat "ZONE 2 [2D CANONICAL GRID] : " rawName "  (Drag copies OUTSIDE this box to preserve from S2B rebuilds)")
        (max 16.0 (* 0.012 (max 500.0 (- (float (car gridMaxP)) (float (car gridMinP)))))) "GRID_2D" '(255 205 55))
    )
  )

  ;; Level 3: Color-coded Individual Slot Zones (Views=Cyan, Sections=Emerald, Details=Orange, Dock=Lavender)
  (foreach slot slotBoxes
    ;; slot = (code x1 y1 x2 y2)
    (if (>= (length slot) 5)
      (progn
        (setq sCode (strcase (vl-princ-to-string (nth 0 slot)))
              sRgb  (cond
                      ((wcmatch sCode "DOCK*") '(180 140 255))
                      ((wcmatch sCode "S*")    '(45 225 125))
                      ((wcmatch sCode "D*")    '(255 165 40))
                      (T                       '(0 215 255))))
        (_AddRect (nth 1 slot) (nth 2 slot) (nth 3 slot) (nth 4 slot) 0.0 (strcat "SLOT:" sCode) sRgb)
      )
    )
  )

  ;; Enforce default hidden & non-plotting layer state (toggled anytime via S2Z)
  (sca2d:zones-apply-layer-vis doc)
  T
)

;; Toggle 3-Level SCA2D-ZONE visibility on/off (Command: SC2D-ZONE-TOGGLE, Alias: S2Z)
(defun c:SC2D-ZONE-TOGGLE ( / acad doc zoneLay layObj layEnt ed isOn)
  (setq acad    (vl-catch-all-apply 'vlax-get-acad-object nil)
        doc     (if (and acad (not (vl-catch-all-error-p acad)))
                  (vl-catch-all-apply 'vla-get-ActiveDocument (list acad))
                  nil)
        doc     (if (and doc (not (vl-catch-all-error-p doc))) doc nil)
        zoneLay (sca2d:ensure-layer doc "ZONE" 32 nil)
        layObj  (if doc (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) zoneLay)) nil))
  (cond
    ((sca2d:live-vla-p layObj)
     (setq isOn (eq (vla-get-LayerOn layObj) :vlax-true)
           *SCA2D-ZONE-VISIBLE* (not isOn))
     (sca2d:zones-apply-layer-vis doc)
     (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
     (princ (strcat "\n[S2Z] SCA2D-ZONE 3-level zone boxes: "
                    (if *SCA2D-ZONE-VISIBLE* "VISIBLE (non-plotting)" "HIDDEN")))
    )
    ((and (setq layEnt (tblobjname "LAYER" zoneLay)) (setq ed (entget layEnt)))
     (setq isOn (and (numberp (cdr (assoc 62 ed))) (> (cdr (assoc 62 ed)) 0))
           *SCA2D-ZONE-VISIBLE* (not isOn))
     (sca2d:zones-apply-layer-vis nil)
     (princ (strcat "\n[S2Z] SCA2D-ZONE 3-level zone boxes: "
                    (if *SCA2D-ZONE-VISIBLE* "VISIBLE (non-plotting)" "HIDDEN")))
    )
    (T (princ "\n[S2Z] SCA2D-ZONE layer not found."))
  )
  (princ)
)

;; Compute combined 3D stage bounding box (3D assembly + all its gizmos)
(defun sca2d:stage-get-bbox (ownerHandle minP maxP / gizmos g bb p1 p2 x1 y1 z1 x2 y2 z2)
  (setq x1 (float (car minP))   y1 (float (cadr minP))   z1 (float (caddr minP))
        x2 (float (car maxP))   y2 (float (cadr maxP))   z2 (float (caddr maxP))
        gizmos (sca2d:gizmos-collect ownerHandle nil))
  (foreach g gizmos
    (setq bb (sca2d:obj-bbox (cdr (assoc 'obj g))))
    (if (and bb (listp (car bb)) (listp (cadr bb)))
      (setq p1 (car bb) p2 (cadr bb)
            x1 (min x1 (float (car p1)))   y1 (min y1 (float (cadr p1)))   z1 (min z1 (float (caddr p1)))
            x2 (max x2 (float (car p2)))   y2 (max y2 (float (cadr p2)))   z2 (max z2 (float (caddr p2))))
    )
  )
  (list (list x1 y1 z1) (list x2 y2 z2))
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/05_SCA2D_Stage_Gizmos.lsp] Hardened 3D Spatial Gizmos, Origin Guard & Zones loaded.")
)
(princ)
