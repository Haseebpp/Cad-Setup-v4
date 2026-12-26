;;; ============================================================================
;;; 05_SCA2D_Stage_Gizmos.lsp - 3D Spatial Gizmos & 2-Way Card 2 Sync
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 3 - 10_Auto2DProjector-Pattern 3D Staging Gizmos
;;; Design   : Strictly follows 10_Auto2DProjector/12_Stage/12b & 12d:
;;;            - 3D Elevation Arrows (V01..), Semi-Transparent Planar Section
;;;              Sheets w/ 4 viewing arrows (S01..), Detail Callout Frames (D01..)
;;;            - Copy-stable handle-age sorting (COPY never hijacks S01/V01/D01)
;;;            - Self-contained SCA2D_STAGE_META ExtensionDictionary XRecords
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*SCA2D-GIZMO-SEQ*)) (setq *SCA2D-GIZMO-SEQ* 0))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: LOW-LEVEL 3D BLOCK & COLOR/TRANSPARENCY HELPERS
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

(defun sca2d:gizmo-apply-rgb (vlaObj rgbList / tc)
  (if (and vlaObj (listp rgbList) (>= (length rgbList) 3))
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
  (if (and vlaObj (numberp pct) (> pct 0))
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
  (if (and f (not (vl-catch-all-error-p f)))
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

;;; ----------------------------------------------------------------------------
;;; SECTION 2: 3D GIZMO BLOCK DEFINITIONS (10_Auto2DProjector TECHNIQUE)
;;; ----------------------------------------------------------------------------

;; 1. 3D Elevation Arrow (tip at 0,0,0 pointing -Z toward assembly; shaft along +Z)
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
  (sca2d:gizmo-add-text blkDef fullLbl (list (* -0.35 (strlen fullLbl) txtH) (* 1.35 tailW) arrowLen) txtH rgb)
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

;; 3. Detail Callout Frame (DET_BOX or DET_CIR)
(defun sca2d:gizmo-make-detail-frame (doc code hw hh isCircleP scaleStr rgb /
                                      blkName blkDef rad borderW txtH circ lblRgb)
  (setq blkName (sca2d:gizmo-unique-blk "SCA2D_GDET")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        hw      (max 10.0 (float hw))
        hh      (max 10.0 (float hh))
        rad     (max hw hh)
        borderW (max 1.0 (* 0.045 rad))
        txtH    (max 5.0 (* 0.24 rad))
        lblRgb  '(255 245 120))
  (if isCircleP
    (progn
      (setq circ (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ "0"))
      (sca2d:gizmo-apply-rgb circ rgb)
    )
    (sca2d:gizmo-add-rect blkDef (- hw) (- hh) hw hh 0.0 borderW rgb)
  )
  (sca2d:gizmo-add-text blkDef (strcat code " (" scaleStr ")") (list (- hw) (+ hh (* 0.35 txtH)) 0.5) txtH lblRgb)
  blkName
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: GIZMO XRECORD METADATA, ORIENTATION & COPY-STABLE SORTING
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
          (setq tvTypes (vlax-make-safearray vlax-vbInteger '(0 . 6))
                tvData  (vlax-make-safearray vlax-vbVariant '(0 . 6)))
          (vlax-safearray-fill tvTypes '(1 2 3 4 5 6 7))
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

(defun sca2d:gizmo-read-meta (vlaObj / hasDict extDict xrec tvTypes tvData types vals i out)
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
                (cond
                  ((= (nth i types) 1) (setq out (cons (cons 'owner    (nth i vals)) out)))
                  ((= (nth i types) 2) (setq out (cons (cons 'kind     (nth i vals)) out)))
                  ((= (nth i types) 3) (setq out (cons (cons 'code     (nth i vals)) out)))
                  ((= (nth i types) 4) (setq out (cons (cons 'parent   (nth i vals)) out)))
                  ((= (nth i types) 5) (setq out (cons (cons 'scale    (nth i vals)) out)))
                  ((= (nth i types) 6) (setq out (cons (cons 'label    (nth i vals)) out)))
                  ((= (nth i types) 7) (setq out (cons (cons 'raw-name (nth i vals)) out)))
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
        (if (and vlaObj (not (vl-catch-all-error-p vlaObj)) (not (vlax-erased-p vlaObj)))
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
    (vl-catch-all-apply 'vla-Delete (list (cdr (assoc 'obj it))))
    (setq cnt (1+ cnt))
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

;; Copy-stable gizmo sorter (mirrors 10_Auto2DProjector stage:sort-gizmos-stable)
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

;; Flip any 3D section gizmo's viewing direction 180 deg around its local Y axis
(defun sca2d:gizmo-flip-section (vlaObj / insPt nrm rotMat)
  (if (and vlaObj (= (type vlaObj) 'VLA-OBJECT) (not (vlax-erased-p vlaObj)))
    (progn
      (setq insPt (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint vlaObj)))
            nrm   (vlax-safearray->list (vlax-variant-value (vla-get-Normal vlaObj))))
      (vl-catch-all-apply 'vla-Rotate3D
        (list vlaObj
              (vlax-3d-point (car insPt) (cadr insPt) (caddr insPt))
              (vlax-3d-point (car insPt) (+ (cadr insPt) 100.0) (caddr insPt))
              pi))
      T
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: SPAWN 3D GIZMOS FROM CARD 2 & STAGE BOUNDING BOX
;;; ----------------------------------------------------------------------------

(defun sca2d:gizmos-spawn-from-card2 (doc mspace ownerHandle rawName minP maxP card2Rows /
                                      stageLay cx cy cz sx sy sz span arrowLen offDist
                                      row code kind active scaleStr lbl blkName bref
                                      dirVec insPt nrmVec secIdx detIdx secHw secHh spawned)
  (setq stageLay (sca2d:ensure-layer doc "STAGE" 6 nil)
        cx       (* 0.5 (+ (car minP) (car maxP)))
        cy       (* 0.5 (+ (cadr minP) (cadr maxP)))
        cz       (* 0.5 (+ (caddr minP) (caddr maxP)))
        sx       (max 50.0 (- (car maxP) (car minP)))
        sy       (max 50.0 (- (cadr maxP) (cadr minP)))
        sz       (max 50.0 (- (caddr maxP) (caddr minP)))
        span     (max sx sy sz)
        arrowLen (max 35.0 (* 0.16 span))
        offDist  (max 30.0 (* 0.14 span))
        secIdx   0
        detIdx   0
        spawned  nil)

  (sca2d:gizmos-clear ownerHandle nil)

  (foreach row card2Rows
    (setq active (cdr (assoc 'active row)))
    (if (and (numberp active) (/= active 0))
      (progn
        (setq code     (cdr (assoc 'code row))
              kind     (strcase (vl-princ-to-string (cdr (assoc 'kind row))))
              scaleStr (vl-princ-to-string (cdr (assoc 'scale row)))
              lbl      (vl-princ-to-string (cdr (assoc 'label row))))
        (cond
          ;; Section Plane Gizmo
          ((wcmatch kind "SEC_*")
           (setq secIdx  (1+ secIdx)
                 secHw   (* 0.62 (max sx sy))
                 secHh   (* 0.62 (max sy sz))
                 blkName (sca2d:gizmo-make-section-plane doc code secHw secHh '(255 135 55))
                 insPt   (list (+ cx (* (if (= (rem secIdx 2) 1) 0.0 0.15) sx)) cy cz)
                 bref    (vla-InsertBlock mspace
                           (vlax-3d-point (car insPt) (cadr insPt) (caddr insPt))
                           blkName 1.0 1.0 1.0 0.0))
           (vl-catch-all-apply 'vla-put-Layer (list bref stageLay))
           ;; Orient alternate sections orthogonal (X-cut vs Y-cut)
           (if (= (rem secIdx 2) 1)
             (vl-catch-all-apply 'vla-Rotate3D (list bref (vlax-3d-point (car insPt) (cadr insPt) (caddr insPt))
                                                     (vlax-3d-point (car insPt) (+ (cadr insPt) 10.0) (caddr insPt)) (* 0.5 pi)))
             (vl-catch-all-apply 'vla-Rotate3D (list bref (vlax-3d-point (car insPt) (cadr insPt) (caddr insPt))
                                                     (vlax-3d-point (+ (car insPt) 10.0) (cadr insPt) (caddr insPt)) (* 0.5 pi)))
           )
           (sca2d:gizmo-write-meta bref ownerHandle "SEC" code (cdr (assoc 'parent row)) scaleStr lbl rawName)
           (setq spawned (cons bref spawned))
          )
          ;; Detail Callout Gizmo
          ((wcmatch kind "DET_*")
           (setq detIdx  (1+ detIdx)
                 blkName (sca2d:gizmo-make-detail-frame doc code (* 0.12 span) (* 0.12 span) (= kind "DET_CIR") scaleStr '(235 100 255))
                 insPt   (list (+ (car minP) (* 0.25 detIdx sx)) (- (cadr minP) (* 0.5 offDist)) cz)
                 bref    (vla-InsertBlock mspace
                           (vlax-3d-point (car insPt) (cadr insPt) (caddr insPt))
                           blkName 1.0 1.0 1.0 0.0))
           (vl-catch-all-apply 'vla-put-Layer (list bref stageLay))
           (sca2d:gizmo-write-meta bref ownerHandle "DET" code (cdr (assoc 'parent row)) scaleStr lbl rawName)
           (setq spawned (cons bref spawned))
          )
          ;; Base / Ortho / Iso Elevation Arrow Gizmo
          (T
           (setq blkName (sca2d:gizmo-make-view-arrow doc code lbl arrowLen
                           (if (= kind "ISO") '(255 205 75) '(80 225 255)))
                 insPt   (cond
                           ((wcmatch (strcase lbl) "*TOP*,*CEILING*,*PLAN*")
                            (list cx cy (+ (caddr maxP) offDist)))
                           ((wcmatch (strcase lbl) "*RIGHT*")
                            (list (+ (car maxP) offDist) cy cz))
                           ((wcmatch (strcase lbl) "*LEFT*")
                            (list (- (car minP) offDist) cy cz))
                           ((wcmatch (strcase lbl) "*BACK*")
                            (list cx (+ (cadr maxP) offDist) cz))
                           ((or (= kind "ISO") (wcmatch (strcase lbl) "*ISO*,*3D*"))
                            (list (+ (car maxP) offDist) (- (cadr minP) offDist) (+ (caddr maxP) offDist)))
                           (T
                            (list cx (- (cadr minP) offDist) cz)))
                 bref    (vla-InsertBlock mspace
                           (vlax-3d-point (car insPt) (cadr insPt) (caddr insPt))
                           blkName 1.0 1.0 1.0 0.0))
           (vl-catch-all-apply 'vla-put-Layer (list bref stageLay))
           (sca2d:gizmo-write-meta bref ownerHandle "VIEW" code (cdr (assoc 'parent row)) scaleStr lbl rawName)
           (setq spawned (cons bref spawned))
          )
        )
      )
    )
  )
  (reverse spawned)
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
  (princ "\n[14_SolidCraftA2DProjectorLink/05_SCA2D_Stage_Gizmos.lsp] 3D Spatial Gizmos module loaded.")
)
(princ)
