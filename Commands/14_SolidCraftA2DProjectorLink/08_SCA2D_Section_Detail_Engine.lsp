;;; ============================================================================
;;; 08_SCA2D_Section_Detail_Engine.lsp - Planar ACIS Sections & XCLIP Details
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - 10_Auto2DProjector-Pattern Section & Detail Engine
;;; Commands : SC2D-SECT, SC2D-DET
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: PLANAR SECTION RESOLVER & ACIS SECTION BUILDER
;;; Strictly follows 10_Auto2DProjector planar ACIS technique (X/Y/Z/2Pt/GIZMO)
;;; ----------------------------------------------------------------------------

;; Resolve (vdir p0) from a secSpec alist:
;;   axis: 'X | 'Y | 'Z | 'CUSTOM | 'GIZMO
(defun scproj:resolve-section-plane (secSpec origin3d / axis coord flip p1 p2 tVec vdir p0 gObj)
  (setq axis  (cdr (assoc 'axis secSpec))
        coord (cdr (assoc 'coord secSpec))
        flip  (cdr (assoc 'flip secSpec)))
  (cond
    ((eq axis 'GIZMO)
     (setq gObj (cdr (assoc 'gizmo-obj secSpec))
           p0   (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint gObj)))
           vdir (scmath:vnorm (vlax-safearray->list (vlax-variant-value (vla-get-Normal gObj)))))
     (if flip (setq vdir (scmath:v* vdir -1.0)))
    )
    ((eq axis 'X)
     (setq vdir (if flip '(-1.0 0.0 0.0) '(1.0 0.0 0.0))
           p0   (list (float coord) (cadr origin3d) (caddr origin3d)))
    )
    ((eq axis 'Z)
     (setq vdir (if flip '(0.0 0.0 -1.0) '(0.0 0.0 1.0))
           p0   (list (car origin3d) (cadr origin3d) (float coord)))
    )
    ((eq axis 'CUSTOM)
     (setq p1   (cdr (assoc 'p1 secSpec))
           p2   (cdr (assoc 'p2 secSpec))
           tVec (scmath:vnorm (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) 0.0))
           vdir (list (- (cadr tVec)) (car tVec) 0.0))
     (if flip (setq vdir (scmath:v* vdir -1.0)))
     (setq p0 (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))) (caddr origin3d)))
    )
    (T ;; 'Y
     (setq vdir (if flip '(0.0 1.0 0.0) '(0.0 -1.0 0.0))
           p0   (list (car origin3d) (float coord) (caddr origin3d)))
    )
  )
  (list vdir p0)
)

;; Build 1:1 planar ACIS section view in Model Space at msCenter
;; Returns: (list cutRegions bgProjRes hatches)
(defun scproj:build-section-view (doc mspace solids secSpec origin3d msCenter showHiddenP hatchPat hatchScale /
                                  planeInfo vdir p0 basis xAx yAx zAx handles secLay
                                  netRes cutHs bgHs h en obj cutRegs bgSolids bgProj hatches)
  (if (or (null solids) (not (fboundp 'CadSetup:ScA2dSectionSlice)))
    (list nil nil nil)
    (progn
      (setq planeInfo (scproj:resolve-section-plane secSpec origin3d)
            vdir      (car planeInfo)
            p0        (cadr planeInfo)
            basis     (scmath:view-basis vdir)
            xAx       (car basis) yAx (cadr basis) zAx (caddr basis)
            handles   (mapcar 'vla-get-Handle solids)
            secLay    (sca2d:layer-name "SECTION")
            netRes    (CadSetup:ScA2dSectionSlice handles p0 xAx yAx zAx origin3d 0 secLay)
            cutRegs   nil
            bgSolids  nil)
      (if (and (listp netRes) (>= (length netRes) 2))
        (progn
          (setq cutHs (nth 0 netRes)
                bgHs  (nth 1 netRes))
          (foreach h cutHs
            (if (and (setq en (handent h))
                     (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en))))
              (progn
                (vl-catch-all-apply 'vla-Move
                  (list obj
                        (vlax-3d-point 0.0 0.0 0.0)
                        (vlax-3d-point (float (car msCenter)) (float (cadr msCenter)) 0.0)))
                (setq cutRegs (cons obj cutRegs))
              )
            )
          )
          (foreach h bgHs
            (if (and (setq en (handent h))
                     (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en))))
              (setq bgSolids (cons obj bgSolids))
            )
          )
        )
      )
      (setq bgProj  (if bgSolids
                      (scproj:run-solprof-view doc mspace bgSolids vdir origin3d msCenter
                        showHiddenP (sca2d:layer-name "VISIBLE") (sca2d:layer-name "HIDDEN"))
                      nil)
            hatches (if (and cutRegs (= (sca2d:cfg 'create-hatches) 1))
                      (scproj:hatch-regions mspace cutRegs hatchPat hatchScale 0.0 secLay)
                      nil))
      (if cutRegs (scproj:set-draw-order mspace cutRegs T))
      (list (reverse cutRegs) bgProj hatches)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: POPUP DETAIL BOX / CIRCLE XCLIP ENGINE (10_Auto2DProjector PATTERN)
;;; ----------------------------------------------------------------------------

(defun scproj:xclip-rect (entName center hw hh / cx cy pBL pBR pTR pTL)
  (setq cx  (float (car center)) cy (float (cadr center))
        pBL (list (- cx hw) (- cy hh) 0.0)
        pBR (list (+ cx hw) (- cy hh) 0.0)
        pTR (list (+ cx hw) (+ cy hh) 0.0)
        pTL (list (- cx hw) (+ cy hh) 0.0))
  (command "_.XCLIP" entName "" "_New" "_Polygonal" pBL pBR pTR pTL "")
)

(defun scproj:xclip-circle (entName center radius segs / i ang pts p)
  (setq pts nil i 0 segs (max 16 (fix segs)))
  (while (< i segs)
    (setq ang (* 2.0 pi (/ (float i) (float segs)))
          pts (cons (list (+ (car center) (* radius (cos ang)))
                          (+ (cadr center) (* radius (sin ang)))
                          0.0)
                    pts)
          i   (1+ i))
  )
  (command "_.XCLIP" entName "" "_New" "_Polygonal")
  (foreach p pts (command p))
  (command "")
)

;; Clone parent view block(s), move to msTargetCtr, XCLIP as BOX or CIRCLE, and draw callout frame
(defun scproj:build-detail-view (doc mspace srcBlockVlas srcCenter msTargetCtr isCircleP hw hh labelStr /
                                 detLay dup cloned en rad sa pl circ txtObj)
  (setq detLay (sca2d:ensure-layer doc "DETAIL" 4 T)
        rad    (max (float hw) (float hh))
        cloned nil)
  (setvar "CTAB" "Model")
  (setvar "OSMODE" 0)
  (setvar "XCLIPFRAME" 0)
  (command "_.UCS" "_World")

  (foreach dup srcBlockVlas
    (if (and (= (type dup) 'VLA-OBJECT) (not (vlax-erased-p dup))
             (= (strcase (vla-get-ObjectName dup)) "ACDBBLOCKREFERENCE"))
      (progn
        (setq en (vl-catch-all-apply 'vla-Copy (list dup)))
        (if (and en (not (vl-catch-all-error-p en)))
          (progn
            (vl-catch-all-apply 'vla-Move
              (list en
                    (vlax-3d-point (float (car srcCenter)) (float (cadr srcCenter)) 0.0)
                    (vlax-3d-point (float (car msTargetCtr)) (float (cadr msTargetCtr)) 0.0)))
            (if isCircleP
              (scproj:xclip-circle (vlax-vla-object->ename en) msTargetCtr rad 36)
              (scproj:xclip-rect   (vlax-vla-object->ename en) msTargetCtr hw hh)
            )
            (setq cloned (cons en cloned))
          )
        )
      )
    )
  )

  ;; Draw detail boundary frame on SCA2D-DETAIL at target center
  (if isCircleP
    (progn
      (setq circ (vla-AddCircle mspace (vlax-3d-point (car msTargetCtr) (cadr msTargetCtr) 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ detLay))
    )
    (progn
      (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
      (vlax-safearray-fill sa
        (list (- (car msTargetCtr) hw) (- (cadr msTargetCtr) hh)
              (+ (car msTargetCtr) hw) (- (cadr msTargetCtr) hh)
              (+ (car msTargetCtr) hw) (+ (cadr msTargetCtr) hh)
              (- (car msTargetCtr) hw) (+ (cadr msTargetCtr) hh)))
      (setq pl (vla-AddLightweightPolyline mspace sa))
      (vla-put-Closed pl :vlax-true)
      (vl-catch-all-apply 'vla-put-Layer (list pl detLay))
    )
  )
  (if (and labelStr (> (strlen labelStr) 0))
    (progn
      (setq txtObj (vla-AddText mspace labelStr
                     (vlax-3d-point (- (car msTargetCtr) hw) (- (cadr msTargetCtr) rad (* 0.18 rad)) 0.0)
                     (max 3.5 (* 0.12 rad))))
      (vl-catch-all-apply 'vla-put-Layer (list txtObj (sca2d:layer-name "ANNO")))
    )
  )
  (reverse cloned)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: STANDALONE TOOLSET COMMANDS (SC2D-SECT & SC2D-DET)
;;; ----------------------------------------------------------------------------

(defun c:SC2D-SECT ( / *error* doc mspace es obj kw pt bb origin3d axisSym secSpec colRes normS)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (sca2d:recover-session T)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-SECT Error]: " msg))
    )
    (princ)
  )

  (setq es (entsel "\n[SC2D-SECT] Select 3D Block or Solid3d to cut planar ACIS section: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es)))))
    (progn
      (initget "AxisX AxisY PlanZ")
      (setq kw      (getkword "\n[SC2D-SECT] Section axis [AxisX/AxisY/PlanZ] <AxisX>: ")
            axisSym (cond ((= kw "AxisY") 'Y) ((= kw "PlanZ") 'Z) (T 'X))
            pt      (getpoint "\n[SC2D-SECT] Pick 1:1 Model Space target center for section view: "))
      (if pt
        (progn
          (setq pt       (trans pt 1 0)
                bb       (sca2d:obj-bbox obj)
                origin3d (if bb (scmath:v* (scmath:v+ (car bb) (cadr bb)) 0.5) '(0.0 0.0 0.0))
                secSpec  (list (cons 'axis axisSym)
                               (cons 'coord (cond ((eq axisSym 'X) (car origin3d))
                                                  ((eq axisSym 'Z) (caddr origin3d))
                                                  (T (cadr origin3d))))
                               (cons 'flip nil)))
          (sca2d:sysvar-snapshot-save)
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setvar "CMDECHO" 0) (setvar "OSMODE" 0)
          (scproj:ensure-role-layers doc)
          (setq colRes (scproj:collect-solids-for-view doc mspace obj nil "SEC")
                normS  (nth 0 colRes))
          (scproj:build-section-view doc mspace normS secSpec origin3d pt
            (= (sca2d:cfg 'show-hidden) 1) "ANSI31" 1.8)
          (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (sca2d:sysvar-snapshot-restore)
          (princ "\n[SC2D-SECT OK] Cut planar ACIS section view at 1:1.")
        )
      )
    )
  )
  (princ)
)

(defun c:SC2D-DET ( / *error* doc mspace es obj p1 p2 tgt shapeKw srcCtr hw hh)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-DET Error]: " msg))
    )
    (princ)
  )

  (setq es (entsel "\n[SC2D-DET] Select a 1:1 projected view BlockReference: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
           (= (strcase (vla-get-ObjectName obj)) "ACDBBLOCKREFERENCE"))
    (progn
      (initget "Box Circle")
      (setq shapeKw (getkword "\n[SC2D-DET] Detail callout shape [Box/Circle] <Box>: ")
            p1      (getpoint "\n[SC2D-DET] Pick first corner of detail region: ")
            p2      (if p1 (getcorner p1 "\n[SC2D-DET] Pick opposite corner: ") nil)
            tgt     (if p2 (getpoint "\n[SC2D-DET] Pick target placement center for 1:1 detail piece: ") nil))
      (if (and p1 p2 tgt)
        (progn
          (setq p1     (trans p1 1 0) p2 (trans p2 1 0) tgt (trans tgt 1 0)
                srcCtr (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2))) 0.0)
                hw     (max 10.0 (* 0.5 (abs (- (car p2) (car p1)))))
                hh     (max 10.0 (* 0.5 (abs (- (cadr p2) (cadr p1))))))
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (scproj:ensure-role-layers doc)
          (scproj:build-detail-view doc mspace (list obj) srcCtr tgt (= shapeKw "Circle") hw hh "DETAIL")
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (princ "\n[SC2D-DET OK] Created 1:1 XCLIP detail view.")
        )
      )
    )
    (princ "\n[SC2D-DET] Cancelled or selected entity is not a BlockReference.")
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/08_SCA2D_Section_Detail_Engine.lsp] Section & Detail Engine loaded (SC2D-SECT, SC2D-DET).")
)
(princ)
