;;; ============================================================================
;;; 07_SCA2D_Projection_Engine.lsp - Native SOLPROF, ElevFill & Material Hatch
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - 10_Auto2DProjector-Pattern Native Projection Engine
;;; Commands : SC2D-PROJ
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: ROLE LAYERS, RAW MATERIAL LAYER SYNC & DRAWORDER
;;; ----------------------------------------------------------------------------

(defun scproj:set-layer-transparency (layName pct / trPct layEnt ed alpha trCode xd newEd)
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

(defun scproj:ensure-role-layers (doc / rec layName aci plotP layObj)
  (foreach rec *SCA2D-LAYERS*
    (setq layName (nth 1 rec)
          aci     (nth 2 rec)
          plotP   (= (nth 6 rec) 1))
    (sca2d:ensure-layer doc (nth 0 rec) aci plotP)
  )
  (scproj:set-layer-transparency (sca2d:layer-name "HIDDEN")    (if (numberp (sca2d:cfg 'hidden-transparency)) (sca2d:cfg 'hidden-transparency) 90))
  (scproj:set-layer-transparency (sca2d:layer-name "ELEVATION") (if (numberp (sca2d:cfg 'elev-fill-transparency)) (sca2d:cfg 'elev-fill-transparency) 50))
  (scproj:set-layer-transparency (sca2d:layer-name "REF")       55)
  ;; Keep VPFRAME non-cluttering (OFF) unless active CLAYER
  (if (and (/= (strcase (getvar "CLAYER")) (strcase (sca2d:layer-name "VPFRAME")))
           (tblobjname "LAYER" (sca2d:layer-name "VPFRAME")))
    (progn
      (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list (tblobjname "LAYER" (sca2d:layer-name "VPFRAME")))))
      (if (and layObj (not (vl-catch-all-error-p layObj)))
        (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-false))
      )
    )
  )
  T
)

;; Sync Card 3 Raw SolidCraft Material Layers into AutoCAD Layer Table
(defun scproj:sync-card3-layers (doc card3Rows overwriteP / layers row act layName aci rgb rgbP layObj tc synced rgbInt)
  (setq layers (if (and doc (= (type doc) 'VLA-OBJECT)) (vla-get-Layers doc) nil)
        synced 0)
  (foreach row card3Rows
    (setq act (strcase (vl-princ-to-string (cdr (assoc 'action row)))))
    (if (= act "SYNC")
      (progn
        (setq layName (sca2d:sanitize-layer-name (cdr (assoc 'layer row)))
              aci     (if (numberp (cdr (assoc 'aci row))) (fix (cdr (assoc 'aci row))) 7)
              rgb     (cdr (assoc 'rgb row))
              rgbP    (if (fboundp 'sca2d:parse-rgb) (sca2d:parse-rgb rgb) nil))
        (if (or (null (tblsearch "LAYER" layName)) overwriteP)
          (if layers
            (progn
              (setq layObj (if (tblsearch "LAYER" layName)
                             (vl-catch-all-apply 'vla-Item (list layers layName))
                             (vl-catch-all-apply 'vla-Add (list layers layName))))
              (if (and layObj (not (vl-catch-all-error-p layObj)))
                (progn
                  (if rgbP
                    (progn
                      (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
                      (if (and tc (not (vl-catch-all-error-p tc)))
                        (progn
                          (vl-catch-all-apply 'vla-SetRGB (list tc (nth 0 rgbP) (nth 1 rgbP) (nth 2 rgbP)))
                          (vl-catch-all-apply 'vla-put-TrueColor (list layObj tc))
                        )
                      )
                    )
                    (vl-catch-all-apply 'vla-put-Color (list layObj aci))
                  )
                  (setq synced (1+ synced))
                )
              )
            )
            ;; Headless accoreconsole-safe pure DXF fallback
            (progn
              (setq rgbInt (if rgbP (+ (* (nth 0 rgbP) 65536) (* (nth 1 rgbP) 256) (nth 2 rgbP)) nil))
              (if (null (tblsearch "LAYER" layName))
                (entmake
                  (append
                    (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                          (cons 2 layName) '(70 . 0) (cons 62 aci) '(6 . "Continuous") '(290 . 1))
                    (if rgbInt (list (cons 420 rgbInt)) nil)))
              )
              (setq synced (1+ synced))
            )
          )
        )
      )
    )
  )
  synced
)

(defun scproj:set-draw-order (space objList toTopP / live extDict sortTbl n sa i obj)
  (setq live (vl-remove-if-not '(lambda (o) (and (= (type o) 'VLA-OBJECT) (not (vlax-erased-p o)))) objList))
  (if (and live space (= (type space) 'VLA-OBJECT))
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
              (setq n (length live) sa (vlax-make-safearray vlax-vbObject (cons 0 (1- n))) i 0)
              (foreach obj live (vlax-safearray-put-element sa i obj) (setq i (1+ i)))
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

;;; ----------------------------------------------------------------------------
;;; SECTION 2: CARD 5 TREE-FILTERED 3D SOLID COLLECTOR
;;; ----------------------------------------------------------------------------

;; Clone and explode staged 3D block into temp ACIS Solid3ds on _SCA2D_TEMP_WORK,
;; honoring Card 5 effective tree rules (VIS=OFF, MODE=DISABLE, MODE=REF, VIEWS_HIDE).
;; Returns: (list normalSolidVlas refSolidVlas allTempHandles)
(defun scproj:collect-solids-for-view (doc mspace rootVlaObj effTreeRows viewCode /
                                       ruleMap row cn normSolids refSolids tempHandles
                                       workLay viewU _WalkObj)
  (setq workLay     (sca2d:ensure-layer doc "_SCA2D_TEMP_WORK" 8 nil)
        viewU       (strcase (if viewCode viewCode ""))
        ruleMap     nil
        normSolids  nil
        refSolids   nil
        tempHandles nil)

  (foreach row effTreeRows
    (setq cn (strcase (vl-princ-to-string (cdr (assoc 'comp-name row)))))
    (if (> (strlen cn) 0)
      (setq ruleMap (cons (cons cn row) ruleMap))
    )
  )

  (defun _WalkObj (obj inheritedMode depth / objName bName rule vis mode hList expRes item cObj h)
    (if (and obj (= (type obj) 'VLA-OBJECT) (not (vlax-erased-p obj)) (<= depth 12))
      (progn
        (setq objName (strcase (vla-get-ObjectName obj)))
        (cond
          ((= objName "ACDB3DSOLID")
           (if (/= inheritedMode "DISABLE")
             (progn
               (setq cObj (vl-catch-all-apply 'vla-Copy (list obj)))
               (if (and cObj (not (vl-catch-all-error-p cObj)))
                 (progn
                   (vl-catch-all-apply 'vla-put-Layer (list cObj workLay))
                   (setq h (vla-get-Handle cObj)
                         tempHandles (cons h tempHandles))
                   (if (= inheritedMode "REF")
                     (setq refSolids (cons cObj refSolids))
                     (setq normSolids (cons cObj normSolids))
                   )
                 )
               )
             )
           )
          )
          ((= objName "ACDBBLOCKREFERENCE")
           (setq bName (strcase (vla-get-Name obj))
                 rule  (cdr (assoc bName ruleMap))
                 vis   (if rule (cdr (assoc 'eff-vis rule)) "ON")
                 mode  (if rule (cdr (assoc 'eff-mode rule)) inheritedMode)
                 hList (if rule (cdr (assoc 'eff-hide-list rule)) nil))
           (if (and (/= vis "OFF")
                    (/= mode "DISABLE")
                    (not (member viewU hList))
                    (not (member "ALL" hList)))
             (progn
               (setq cObj (vl-catch-all-apply 'vla-Copy (list obj)))
               (if (and cObj (not (vl-catch-all-error-p cObj)))
                 (progn
                   (setq expRes (vl-catch-all-apply 'vla-Explode (list cObj)))
                   (vl-catch-all-apply 'vla-Delete (list cObj))
                   (if (and expRes (not (vl-catch-all-error-p expRes)))
                     (foreach item (vlax-safearray->list (vlax-variant-value expRes))
                       (if (= (strcase (vla-get-ObjectName item)) "ACDB3DSOLID")
                         (progn
                           (vl-catch-all-apply 'vla-put-Layer (list item workLay))
                           (setq h (vla-get-Handle item)
                                 tempHandles (cons h tempHandles))
                           (if (= mode "REF")
                             (setq refSolids (cons item refSolids))
                             (setq normSolids (cons item normSolids))
                           )
                         )
                         (progn
                           (_WalkObj item mode (1+ depth))
                           (vl-catch-all-apply 'vla-Delete (list item))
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
    )
  )

  (_WalkObj rootVlaObj "NORMAL" 0)
  (if (and tempHandles (fboundp 'CadSetup:ScA2dTagDebris))
    (CadSetup:ScA2dTagDebris tempHandles)
  )
  ;; Pre-validate solids via .NET ACIS filter (prevents 0xC0000005 sliver crashes!)
  (if (and normSolids (fboundp 'CadSetup:ScA2dFilterValidSolids))
    (progn
      (setq normSolids
        (vl-remove-if-not
          '(lambda (o) (member (vla-get-Handle o) (car (CadSetup:ScA2dFilterValidSolids (mapcar 'vla-get-Handle normSolids)))))
          normSolids))
    )
  )
  (list (reverse normSolids) (reverse refSolids) (reverse tempHandles))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: NATIVE SOLPROF PROJECTION ENGINE (10_Auto2DProjector TECHNIQUE)
;;; ----------------------------------------------------------------------------

(defun scproj:ensure-scratch-layout (doc / layouts lay)
  (setq layouts (vla-get-Layouts doc)
        lay     (vl-catch-all-apply 'vla-Item (list layouts "_SCA2D_SCRATCH_PROJ")))
  (if (or (null lay) (vl-catch-all-error-p lay))
    (setq lay (vl-catch-all-apply 'vla-Add (list layouts "_SCA2D_SCRATCH_PROJ")))
  )
  lay
)

;; Project a list of valid Solid3ds along viewDir (WCS) into 1:1 Model Space at msCenter
;; Returns: (list pvBlockVla phBlockVla)
(defun scproj:run-solprof-view (doc mspace solids viewDir origin3d msCenter showHiddenP visLayer hidLayer /
                                basis xAx yAx zAx solidHandles ss s lastEnt prevEnt
                                pvObj phObj pvName phName vpObj en ent)
  (if (null solids)
    (list nil nil)
    (progn
      (setq basis        (scmath:view-basis viewDir)
            xAx          (car basis)
            yAx          (cadr basis)
            zAx          (caddr basis)
            solidHandles (mapcar 'vla-get-Handle solids)
            ss           (ssadd))
      (foreach s solids
        (if (and (= (type s) 'VLA-OBJECT) (not (vlax-erased-p s)))
          (ssadd (vlax-vla-object->ename s) ss)
        )
      )
      (if (= (sslength ss) 0)
        (list nil nil)
        (progn
          (setq prevEnt (entlast))
          (scproj:ensure-scratch-layout doc)
          (setvar "CTAB" "_SCA2D_SCRATCH_PROJ")
          (command "_.PSPACE")
          (command "_.MVIEW" '(0.0 0.0) '(200.0 200.0))
          (setq vpObj (vlax-ename->vla-object (entlast)))
          (command "_.MSPACE")
          (command "_.UCS" "_World")
          (command "_.VPOINT" (list (car zAx) (cadr zAx) (caddr zAx)))
          (command "_.ZOOM" "_Extents")
          ;; Run native AutoCAD SOLPROF: Display hidden? (Y/N), Separate layer (Y), Tangential (Y)
          (command "_.SOLPROF" ss "" (if showHiddenP "_Yes" "_No") "_Yes" "_Yes")
          (command "_.PSPACE")
          (vl-catch-all-apply 'vla-Delete (list vpObj))
          (setvar "CTAB" "Model")
          (command "_.UCS" "_World")

          ;; Collect newly created PV-* and PH-* anonymous blocks in Model Space
          (setq en (if prevEnt (entnext prevEnt) (entnext)) pvObj nil phObj nil)
          (while en
            (if (= (cdr (assoc 0 (entget en))) "INSERT")
              (progn
                (setq ent (vlax-ename->vla-object en))
                (cond
                  ((wcmatch (strcase (vla-get-Layer ent)) "PV-*")
                   (setq pvObj ent pvName (vla-get-Name ent)))
                  ((wcmatch (strcase (vla-get-Layer ent)) "PH-*")
                   (setq phObj ent phName (vla-get-Name ent)))
                )
              )
            )
            (setq en (entnext en))
          )

          ;; Colorize via DotNet_ScA2dEngine + move to 1:1 Model Space target center
          (if pvObj
            (progn
              (if (fboundp 'CadSetup:ScA2dColorizeSolprof)
                (CadSetup:ScA2dColorizeSolprof pvName 0 solidHandles origin3d xAx yAx zAx 2.0)
              )
              (vl-catch-all-apply 'vla-put-Layer (list pvObj visLayer))
              (vl-catch-all-apply 'vla-Move
                (list pvObj
                      (vlax-3d-point (float (car origin3d)) (float (cadr origin3d)) 0.0)
                      (vlax-3d-point (float (car msCenter)) (float (cadr msCenter)) 0.0)))
            )
          )
          (if phObj
            (progn
              (if showHiddenP
                (progn
                  (vl-catch-all-apply 'vla-put-Layer (list phObj hidLayer))
                  (vl-catch-all-apply 'vla-Move
                    (list phObj
                          (vlax-3d-point (float (car origin3d)) (float (cadr origin3d)) 0.0)
                          (vlax-3d-point (float (car msCenter)) (float (cadr msCenter)) 0.0)))
                )
                (vl-catch-all-apply 'vla-Delete (list phObj))
              )
            )
          )
          (list pvObj (if showHiddenP phObj nil))
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: ELEVATION FILLS & CARD 3 DIRECTIONAL HATCH ENGINE
;;; ----------------------------------------------------------------------------

(defun scproj:build-elev-fills (mspace solids viewDir origin3d msCenter fillMode elevLayer /
                                basis xAx yAx zAx handles netRes regHs h en obj regs)
  (if (or (null solids) (not (fboundp 'CadSetup:ScA2dBuildElevFill)))
    nil
    (progn
      (setq basis   (scmath:view-basis viewDir)
            xAx     (car basis) yAx (cadr basis) zAx (caddr basis)
            handles (mapcar 'vla-get-Handle solids)
            netRes  (CadSetup:ScA2dBuildElevFill handles nil origin3d xAx yAx zAx fillMode 0 elevLayer)
            regs    nil)
      (if (and (listp netRes) (listp (car netRes)))
        (foreach h (car netRes)
          (if (and (setq en (handent h))
                   (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en))))
            (progn
              (vl-catch-all-apply 'vla-Move
                (list obj
                      (vlax-3d-point 0.0 0.0 0.0)
                      (vlax-3d-point (float (car msCenter)) (float (cadr msCenter)) 0.0)))
              (setq regs (cons obj regs))
            )
          )
        )
      )
      (if regs (scproj:set-draw-order mspace regs nil))
      (reverse regs)
    )
  )
)

;; Create associative hatches on Region list using Card 3 settings & material hatch specs
(defun scproj:hatch-regions (mspace regions patName hScale hAngle layName /
                             hatches reg hObj loopArr bb w h effAng)
  (setq hatches nil
        patName (if (and patName (/= patName "") (/= (strcase patName) "NONE")) patName "ANSI31")
        hScale  (max 0.05 (if (numberp hScale) (float hScale) 1.5))
        hAngle  (if (numberp hAngle) (float hAngle) 0.0))
  (foreach reg regions
    (if (and (= (type reg) 'VLA-OBJECT) (not (vlax-erased-p reg)))
      (progn
        ;; Auto-align ANSI31 angle to panel aspect (tall=+45, wide=-45)
        (setq effAng hAngle)
        (if (= (strcase patName) "ANSI31")
          (progn
            (setq bb (sca2d:obj-bbox reg))
            (if (and bb (listp (car bb)) (listp (cadr bb)))
              (progn
                (setq w (- (car (cadr bb)) (car (car bb)))
                      h (- (cadr (cadr bb)) (cadr (car bb))))
                (if (> h (* 1.35 w)) (setq effAng (* 0.25 pi)))
              )
            )
          )
        )
        (setq hObj (vl-catch-all-apply 'vla-AddHatch
                     (list mspace acHatchPatternTypePreDefined patName :vlax-true)))
        (if (and hObj (not (vl-catch-all-error-p hObj)))
          (progn
            (setq loopArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
            (vlax-safearray-put-element loopArr 0 reg)
            (vl-catch-all-apply 'vla-AppendOuterLoop (list hObj loopArr))
            (vl-catch-all-apply 'vla-put-PatternScale (list hObj hScale))
            (vl-catch-all-apply 'vla-put-PatternAngle (list hObj effAng))
            (vl-catch-all-apply 'vla-put-Layer (list hObj layName))
            (vl-catch-all-apply 'vla-Evaluate (list hObj))
            (setq hatches (cons hObj hatches))
          )
        )
      )
    )
  )
  (reverse hatches)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: VIEW META FRAME (SCA2D_VIEW_META) & STANDALONE C:SC2D-PROJ
;;; ----------------------------------------------------------------------------

(defun scproj:write-view-frame (doc mspace ownerHandle viewCode planeMode scaleVal origin3d msCenter halfW halfH /
                                vpLay sa pl)
  (setq vpLay (sca2d:ensure-layer doc "VPFRAME" 250 nil)
        sa    (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list (- (car msCenter) halfW) (- (cadr msCenter) halfH)
          (+ (car msCenter) halfW) (- (cadr msCenter) halfH)
          (+ (car msCenter) halfW) (+ (cadr msCenter) halfH)
          (- (car msCenter) halfW) (+ (cadr msCenter) halfH)))
  (setq pl (vla-AddLightweightPolyline mspace sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Layer (list pl vpLay))
  (if (fboundp 'CadSetup:ScA2dWriteXrec)
    (CadSetup:ScA2dWriteXrec (vla-get-Handle pl) "SCA2D_VIEW_META"
      (list ownerHandle viewCode planeMode (rtos (float scaleVal) 2 6)
            (strcat (rtos (car origin3d) 2 4) "," (rtos (cadr origin3d) 2 4) "," (rtos (caddr origin3d) 2 4))
            (strcat (rtos (car msCenter) 2 4) "," (rtos (cadr msCenter) 2 4))))
  )
  pl
)

;; Standalone 1:1 Native Projection Command (SC2D-PROJ)
(defun c:SC2D-PROJ ( / *error* doc mspace es obj kw vDir pt bb origin3d colRes normS refS projRes)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (sca2d:recover-session T)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-PROJ Error]: " msg))
    )
    (princ)
  )

  (setq es (entsel "\n[SC2D-PROJ] Select 3D Block or Solid3d to project at 1:1: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es)))))
    (progn
      (initget "Front Top Right Left Back Iso")
      (setq kw   (getkword "\n[SC2D-PROJ] View direction [Front/Top/Right/Left/Back/Iso] <Front>: ")
            kw   (if kw kw "Front")
            vDir (cond ((= kw "Top")   '(0.0 0.0 1.0))
                       ((= kw "Right") '(1.0 0.0 0.0))
                       ((= kw "Left")  '(-1.0 0.0 0.0))
                       ((= kw "Back")  '(0.0 1.0 0.0))
                       ((= kw "Iso")   '(1.0 -1.0 0.8))
                       (T              '(0.0 -1.0 0.0)))
            pt   (getpoint "\n[SC2D-PROJ] Pick 1:1 Model Space target center: "))
      (if pt
        (progn
          (setq pt       (trans pt 1 0)
                bb       (sca2d:obj-bbox obj)
                origin3d (if bb (scmath:v* (scmath:v+ (car bb) (cadr bb)) 0.5) '(0.0 0.0 0.0)))
          (sca2d:sysvar-snapshot-save)
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setvar "CMDECHO" 0) (setvar "OSMODE" 0)
          (scproj:ensure-role-layers doc)
          (setq colRes  (scproj:collect-solids-for-view doc mspace obj nil (strcase kw))
                normS   (nth 0 colRes)
                refS    (nth 1 colRes)
                projRes (scproj:run-solprof-view doc mspace normS vDir origin3d pt
                          (= (sca2d:cfg 'show-hidden) 1)
                          (sca2d:layer-name "VISIBLE")
                          (sca2d:layer-name "HIDDEN")))
          (if refS
            (scproj:run-solprof-view doc mspace refS vDir origin3d pt nil
              (sca2d:layer-name "REF") (sca2d:layer-name "HIDDEN"))
          )
          (scproj:write-view-frame doc mspace (vla-get-Handle obj) (strcase kw) (strcase kw) 0.05 origin3d pt 500.0 500.0)
          (if (fboundp 'CadSetup:ScA2dSweepDebris) (CadSetup:ScA2dSweepDebris))
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (sca2d:sysvar-snapshot-restore)
          (princ (strcat "\n[SC2D-PROJ OK] Projected 1:1 " kw " view with SCA2D_VIEW_META."))
        )
      )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/07_SCA2D_Projection_Engine.lsp] Native Projection Engine loaded (SC2D-PROJ).")
)
(princ)
