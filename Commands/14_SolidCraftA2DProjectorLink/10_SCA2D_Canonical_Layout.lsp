;;; ============================================================================
;;; 10_SCA2D_Canonical_Layout.lsp - Dual-Mode 1:1 Canonical Grids & Opt-In Sheets
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 5 - SHEET_ROW & 10_Auto2DProjector ORTHO_ALIGNED Grids
;;; Commands : SC2D-STAGE-SET-ORIGIN, SC2D-SHEET
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DUAL-MODE 1:1 CANONICAL MODEL SPACE GRID COMPUTATION
;;; Mode A (SHEET_ROW)    : Labeled horizontal 1:1 band per SolidCraft sheet
;;;                         (SHT_01..SHT_N), views aligned on shared Y datum +
;;;                         schedule dock at right end of each sheet band.
;;; Mode B (ORTHO_ALIGNED): Matches 10_Auto2DProjector elevation-aligned grid
;;;                         (TOP above FRONT, RIGHT/LEFT/BACK/SEC aligned on
;;;                         horizontal Z-datum, ISO & Details in upper pocket).
;;; ----------------------------------------------------------------------------

;; Compute SHEET_ROW canonical positions -> alist ((viewCode . (msX msY 0.0)) ... (SHEET_DOCK_<id> . (x y 0.0)))
(defun sclayout:compute-sheet-row-grid (originPt spanX spanY spanZ sheetRows viewRows gapRatio /
                                        cellW cellH gapX gapY curY sh shId shViews
                                        curX vw code posMap)
  (setq cellW  (max 300.0 (* 1.35 (max spanX spanY)))
        cellH  (max 300.0 (* 1.35 (max spanY spanZ)))
        gapX   (max 120.0 (* 0.45 gapRatio cellW))
        gapY   (max 180.0 (* 0.55 gapRatio cellH))
        curY   (float (cadr originPt))
        posMap nil)

  (foreach sh sheetRows
    (setq shId    (strcase (vl-princ-to-string (cdr (assoc 'sheet-id sh))))
          shViews (vl-remove-if-not
                    '(lambda (v)
                       (and (= (strcase (vl-princ-to-string (cdr (assoc 'sheet v)))) shId)
                            (= (cdr (assoc 'active v)) 1)))
                    viewRows)
          curX    (float (car originPt)))
    (foreach vw shViews
      (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
            posMap (cons (cons code (list curX curY 0.0)) posMap)
            curX   (+ curX cellW gapX))
    )
    ;; Reserve schedule dock at right end of this sheet's 1:1 band
    (setq posMap (cons (cons (strcat "DOCK_" shId) (list curX (+ curY (* 0.45 cellH)) 0.0)) posMap)
          curY   (- curY cellH gapY))
  )
  (reverse posMap)
)

;; Compute ORTHO_ALIGNED canonical positions matching 10_Auto2DProjector's elevation-aligned datum grid
(defun sclayout:compute-ortho-elev-grid (originPt spanX spanY spanZ viewRows gapRatio /
                                         gapX gapY baseX elevY topY secX detX
                                         vw code kind lbl posMap)
  (setq gapX   (max 150.0 (* 0.55 gapRatio (max spanX spanY)))
        gapY   (max 150.0 (* 0.55 gapRatio (max spanY spanZ)))
        baseX  (float (car originPt))
        elevY  (float (cadr originPt))
        topY   (+ elevY (* 0.5 spanZ) (* 0.5 spanY) gapY)
        secX   (+ baseX spanX spanY (* 2.0 gapX))
        detX   (+ baseX spanX gapX)
        posMap nil)

  (foreach vw viewRows
    (if (= (cdr (assoc 'active vw)) 1)
      (progn
        (setq code (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              lbl  (strcase (vl-princ-to-string (cdr (assoc 'label vw)))))
        (cond
          ((wcmatch lbl "*TOP*,*PLAN*,*CEILING*")
           (setq posMap (cons (cons code (list baseX topY 0.0)) posMap)))
          ((wcmatch lbl "*RIGHT*")
           (setq posMap (cons (cons code (list (+ baseX (* 0.5 spanX) (* 0.5 spanY) gapX) elevY 0.0)) posMap)))
          ((wcmatch lbl "*LEFT*")
           (setq posMap (cons (cons code (list (- baseX (* 0.5 spanX) (* 0.5 spanY) gapX) elevY 0.0)) posMap)))
          ((wcmatch lbl "*BACK*")
           (setq posMap (cons (cons code (list (+ baseX spanX spanY (* 1.5 gapX)) elevY 0.0)) posMap)))
          ((or (= kind "ISO") (wcmatch lbl "*ISO*,*3D*"))
           (setq posMap (cons (cons code (list (+ baseX (* 0.5 spanX) (* 0.5 spanY) gapX) topY 0.0)) posMap)))
          ((wcmatch kind "SEC_*")
           (setq posMap (cons (cons code (list secX elevY 0.0)) posMap)
                 secX   (+ secX (max spanX spanY) gapX)))
          ((wcmatch kind "DET_*")
           (setq posMap (cons (cons code (list detX (+ topY (* 0.65 spanY) gapY) 0.0)) posMap)
                 detX   (+ detX (* 0.65 (max spanX spanY)) gapX)))
          (T ;; FRONT / primary elevation on main datum
           (setq posMap (cons (cons code (list baseX elevY 0.0)) posMap)))
        )
      )
    )
  )
  (setq posMap (cons (cons "DOCK_SHT_01" (list secX (+ elevY (* 0.5 spanZ)) 0.0)) posMap))
  (reverse posMap)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: PURE-DXF LAYOUT LOOKUP & OPT-IN PAPER SPACE SHEET BUILDER
;;; Strictly follows 10_Auto2DProjector/09_A2D_Sheet_Viewport_Builder.lsp
;;; ----------------------------------------------------------------------------

(defun sclayout:find-layout (layName / layDict rec vlaObj)
  (if (and (setq layDict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
           (setq rec (dictsearch (cdr (assoc -1 layDict)) layName)))
    (progn
      (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (cdr (assoc -1 rec)))))
      (if (vl-catch-all-error-p vlaObj) nil vlaObj)
    )
    nil
  )
)

(defun sclayout:draw-iso-border (pspace paperW paperH tbTitle tbDwgNo tbRev scaleStr /
                                 sa pl tbX1 tbY1 tbX2 tbY2 tObj)
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list 15.0 8.0 (- paperW 8.0) 8.0 (- paperW 8.0) (- paperH 8.0) 15.0 (- paperH 8.0)))
  (setq pl (vla-AddLightweightPolyline pspace sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Layer (list pl (sca2d:layer-name "BORDER")))

  ;; Procedural ISO Titleblock Box in bottom-right corner
  (setq tbX2 (- paperW 8.0) tbY1 8.0 tbX1 (- tbX2 180.0) tbY2 (+ tbY1 55.0))
  (vlax-safearray-fill sa (list tbX1 tbY1 tbX2 tbY1 tbX2 tbY2 tbX1 tbY2))
  (setq pl (vla-AddLightweightPolyline pspace sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Layer (list pl (sca2d:layer-name "TITLE")))

  (setq tObj (vla-AddMText pspace
               (vlax-3d-point (+ tbX1 5.0) (- tbY2 5.0) 0.0)
               170.0
               (strcat tbTitle "\\PDWG: " tbDwgNo "  |  REV: " tbRev "  |  SCALE: " scaleStr)))
  (vl-catch-all-apply 'vla-put-Height (list tObj 4.0))
  (vl-catch-all-apply 'vla-put-Layer (list tObj (sca2d:layer-name "TITLE")))
  T
)

;; Build opt-in Paper Space viewport layouts for Card 1 sheets (when CREATE_2D_SHEETS = T)
(defun sclayout:build-paper-sheets (doc sheetRows viewRows posMap /
                                    sh shId shName paperRec pw ph layouts layObj pspace
                                    shViews vw code msPt scVal vp builtCnt vx vy vwW vwH)
  (setq layouts  (vla-get-Layouts doc)
        builtCnt 0)
  (foreach sh sheetRows
    (setq shId     (strcase (vl-princ-to-string (cdr (assoc 'sheet-id sh))))
          shName   (sca2d:sanitize-layer-name (cdr (assoc 'name sh)))
          paperRec (assoc (strcase (vl-princ-to-string (cdr (assoc 'paper sh)))) *SCA2D-PAPERS*)
          pw       (if paperRec (nth 2 paperRec) 420.0)
          ph       (if paperRec (nth 3 paperRec) 297.0)
          layObj   (sclayout:find-layout shName))
    (if (null layObj)
      (setq layObj (vl-catch-all-apply 'vla-Add (list layouts shName)))
    )
    (if (and layObj (not (vl-catch-all-error-p layObj)))
      (progn
        (vl-catch-all-apply 'vla-put-ConfigName (list layObj "DWG To PDF.pc3"))
        (if (and paperRec (nth 10 paperRec))
          (vl-catch-all-apply 'vla-put-CanonicalMediaName (list layObj (nth 10 paperRec)))
        )
        (setq pspace (vla-get-Block layObj))
        (sclayout:draw-iso-border pspace pw ph
          (vl-princ-to-string (cdr (assoc 'tb-title sh)))
          (vl-princ-to-string (cdr (assoc 'tb-dwg-no sh)))
          (vl-princ-to-string (cdr (assoc 'tb-rev sh)))
          (vl-princ-to-string (cdr (assoc 'scale sh))))

        ;; Place 1:1 scaled PViewport for each active view belonging to this sheet
        (setq shViews (vl-remove-if-not
                        '(lambda (v)
                           (and (= (strcase (vl-princ-to-string (cdr (assoc 'sheet v)))) shId)
                                (= (cdr (assoc 'active v)) 1)))
                        viewRows)
              vx 95.0 vy (- ph 95.0) vwW 140.0 vwH 110.0)
        (foreach vw shViews
          (setq code  (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
                msPt  (cdr (assoc code posMap))
                scVal (scmath:parse-scale-ratio (cdr (assoc 'scale vw))))
          (if msPt
            (progn
              (setq vp (vl-catch-all-apply 'vla-AddPViewport
                         (list pspace (vlax-3d-point vx vy 0.0) vwW vwH)))
              (if (and vp (not (vl-catch-all-error-p vp)))
                (progn
                  (vl-catch-all-apply 'vla-put-Layer (list vp (sca2d:layer-name "VPFRAME")))
                  (vl-catch-all-apply 'vla-Display (list vp :vlax-true))
                  (vl-catch-all-apply 'vla-put-Target (list vp (vlax-3d-point (car msPt) (cadr msPt) 0.0)))
                  (vl-catch-all-apply 'vla-put-CustomScale (list vp scVal))
                  (vl-catch-all-apply 'vla-put-DisplayLocked (list vp :vlax-true))
                )
              )
              (setq vx (+ vx vwW 12.0))
              (if (> (+ vx (* 0.5 vwW)) (- pw 20.0))
                (setq vx 95.0 vy (- vy vwH 12.0))
              )
            )
          )
        )
        (setq builtCnt (1+ builtCnt))
      )
    )
  )
  builtCnt
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: CUSTOM 2D GRID ORIGIN (SC2D-STAGE-SET-ORIGIN) & SC2D-SHEET
;;; ----------------------------------------------------------------------------

(defun c:SC2D-STAGE-SET-ORIGIN ( / cards c1 own pt)
  (setq cards (sca2d:cards-collect nil "CARD1"))
  (if (null cards)
    (princ "\n[SC2D-STAGE-SET-ORIGIN] No staged assembly found. Run S2S first.")
    (progn
      (setq c1  (car cards)
            own (cdr (assoc 'owner (cdr (assoc 'meta c1))))
            pt  (getpoint "\n[SC2D-STAGE-SET-ORIGIN] Pick custom 1:1 Canonical Model Space grid origin: "))
      (if (and pt (fboundp 'CadSetup:ScA2dWriteXrec))
        (progn
          (setq pt (trans pt 1 0))
          (CadSetup:ScA2dWriteXrec own "SCA2D_GRID_ORIGIN"
            (list (rtos (car pt) 2 4) (rtos (cadr pt) 2 4) "0.0"))
          (princ (strcat "\n[SC2D-STAGE-SET-ORIGIN OK] Saved custom 2D grid anchor at ("
                         (rtos (car pt) 2 1) ", " (rtos (cadr pt) 2 1) "). Run S2B to build there."))
        )
      )
    )
  )
  (princ)
)

(defun c:SC2D-SHEET ( / *error* doc cards c1 own ir posMap cnt)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-SHEET Error]: " msg))
    )
    (princ)
  )
  (setq cards (sca2d:cards-collect nil "CARD1"))
  (if (null cards)
    (princ "\n[SC2D-SHEET] No staged assembly found. Run S2S first.")
    (progn
      (setq c1  (car cards)
            own (cdr (assoc 'owner (cdr (assoc 'meta c1))))
            ir  (sca2d:ui-read-live-cards own)
            posMap (sclayout:compute-sheet-row-grid '(0.0 -3000.0 0.0) 1500.0 1500.0 1000.0
                     (cdr (assoc 'card1-rows ir)) (cdr (assoc 'card2-rows ir)) 1.35))
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (scproj:ensure-role-layers doc)
      (setq cnt (sclayout:build-paper-sheets doc (cdr (assoc 'card1-rows ir)) (cdr (assoc 'card2-rows ir)) posMap))
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (princ (strcat "\n[SC2D-SHEET OK] Built/updated " (itoa cnt) " Paper Space sheet layout(s)."))
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/10_SCA2D_Canonical_Layout.lsp] Dual-Mode Canonical Layout Engine loaded.")
)
(princ)
