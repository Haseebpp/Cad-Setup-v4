;;; ============================================================================
;;; 09_SCA2D_Annotation_Tables.lsp - Exact Scene Dims/MLeaders & Native Tables
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Annotations, 2D Anti-Collision & Card 5-Filtered BOM
;;; Commands : SC2D-DIM, SC2D-LEAD, SC2D-BOM
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: EXACT drawing.scene NATIVE DIMENSIONS & MLEADERS (Q8 / Q15)
;;; Places SolidCraft annotations at exact inverse-scaled 1:1 Model Space coords
;;; (no geometry snap) and returns their bounding boxes as FIXED obstacles so
;;; auto-generated annotations route cleanly around them via 2D Anti-Collision!
;;; ----------------------------------------------------------------------------

(defun scanno:place-scene-annotations (doc mspace bundlePath drawingId sheetId viewScale
                                       viewSheetCtr msViewCtr dimSource noteSource /
                                       dimLay ledrLay anchors item kind tips txtPt txtStr
                                       p1 p2 dimObj mlObj fixedBoxes placedDims placedNotes)
  (setq dimLay      (sca2d:ensure-layer doc "DIM"  20  T)
        ledrLay     (sca2d:ensure-layer doc "LEDR" 252 T)
        fixedBoxes  nil
        placedDims  0
        placedNotes 0)
  (if (and bundlePath (findfile bundlePath) (fboundp 'CadSetup:ScA2dReadSceneAnchors))
    (progn
      (setq anchors (CadSetup:ScA2dReadSceneAnchors
                      bundlePath drawingId sheetId
                      (scmath:parse-scale-ratio viewScale)
                      (float (car viewSheetCtr)) (float (cadr viewSheetCtr))
                      (float (car msViewCtr))    (float (cadr msViewCtr))))
      (foreach item anchors
        (setq kind   (strcase (nth 0 item))
              tips   (nth 2 item)
              txtPt  (nth 3 item)
              txtStr (nth 4 item))
        (cond
          ;; Native AutoCAD Aligned Dimension from exact drawing.scene arrow tips
          ((and (= kind "DIMENSION")
                (member (strcase dimSource) '("SC+AUTO" "SC_ONLY"))
                (listp tips) (>= (length tips) 2))
           (setq p1 (nth 0 tips) p2 (nth 1 tips))
           (if (> (scmath:vdist2d p1 p2) 1e-3)
             (progn
               (setq dimObj
                 (vl-catch-all-apply 'vla-AddDimAligned
                   (list mspace
                         (vlax-3d-point (car p1) (cadr p1) 0.0)
                         (vlax-3d-point (car p2) (cadr p2) 0.0)
                         (vlax-3d-point (car txtPt) (cadr txtPt) 0.0))))
               (if (and dimObj (not (vl-catch-all-error-p dimObj)))
                 (progn
                   (vl-catch-all-apply 'vla-put-Layer (list dimObj dimLay))
                   (setq placedDims (1+ placedDims)
                         fixedBoxes (cons (list (cons 'id (strcat "SCDIM_" (itoa placedDims)))
                                                (cons 'cx (float (car txtPt)))
                                                (cons 'cy (float (cadr txtPt)))
                                                (cons 'hw 45.0) (cons 'hh 14.0))
                                          fixedBoxes))
                 )
               )
             )
           )
          )
          ;; Native AutoCAD MText / Leader from exact drawing.scene note anchor
          ((and (= kind "NOTE")
                (member (strcase noteSource) '("SC+AUTO" "SC_ONLY"))
                (stringp txtStr) (> (strlen txtStr) 0))
           (setq mlObj (vl-catch-all-apply 'vla-AddMText
                         (list mspace (vlax-3d-point (car txtPt) (cadr txtPt) 0.0) 0.0 txtStr)))
           (if (and mlObj (not (vl-catch-all-error-p mlObj)))
             (progn
               (vl-catch-all-apply 'vla-put-Layer (list mlObj ledrLay))
               (if (and (listp tips) (car tips))
                 (progn
                   (setq p1 (car tips))
                   (vl-catch-all-apply 'vla-AddLine
                     (list mspace (vlax-3d-point (car p1) (cadr p1) 0.0)
                                  (vlax-3d-point (car txtPt) (cadr txtPt) 0.0)))
                 )
               )
               (setq placedNotes (1+ placedNotes)
                     fixedBoxes  (cons (list (cons 'id (strcat "SCNOTE_" (itoa placedNotes)))
                                             (cons 'cx (float (car txtPt)))
                                             (cons 'cy (float (cadr txtPt)))
                                             (cons 'hw 60.0) (cons 'hh 18.0))
                                       fixedBoxes))
             )
           )
          )
        )
      )
    )
  )
  (list placedDims placedNotes (reverse fixedBoxes))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: AUTO-DIMENSIONS & ANTI-COLLISION ROUTING AROUND FIXED OBSTACLES
;;; ----------------------------------------------------------------------------

;; Place overall H + V native dimensions for a 1:1 view bbox, routing around fixed SC obstacles
(defun scanno:place-auto-overall-dims (doc mspace minP maxP scaleVal fixedObstacles /
                                       dimLay uScale off1 dimBoxes resBoxes b1 b2 pBL pBR pTR d1 d2)
  (setq dimLay   (sca2d:ensure-layer doc "DIM" 20 T)
        uScale   (/ 1.0 (max 1e-6 (scmath:parse-scale-ratio scaleVal)))
        off1     (* 15.0 uScale)
        pBL      (list (float (car minP)) (float (cadr minP)) 0.0)
        pBR      (list (float (car maxP)) (float (cadr minP)) 0.0)
        pTR      (list (float (car maxP)) (float (cadr maxP)) 0.0)
        dimBoxes (append
                   fixedObstacles
                   (list
                     (list (cons 'id "AUTO_H")
                           (cons 'cx (* 0.5 (+ (car pBL) (car pBR))))
                           (cons 'cy (- (cadr pBL) off1))
                           (cons 'hw (* 12.0 uScale)) (cons 'hh (* 4.0 uScale)))
                     (list (cons 'id "AUTO_V")
                           (cons 'cx (+ (car pBR) off1))
                           (cons 'cy (* 0.5 (+ (cadr pBR) (cadr pTR))))
                           (cons 'hw (* 12.0 uScale)) (cons 'hh (* 4.0 uScale))))))
  (if (= (sca2d:cfg 'anti-collision) 1)
    (setq resBoxes (car (scmath:resolve-2d-collisions dimBoxes (* 3.0 uScale) 25)))
    (setq resBoxes dimBoxes)
  )
  (setq b1 (car (vl-remove-if-not '(lambda (x) (= (cdr (assoc 'id x)) "AUTO_H")) resBoxes))
        b2 (car (vl-remove-if-not '(lambda (x) (= (cdr (assoc 'id x)) "AUTO_V")) resBoxes)))
  (if (and b1 (> (- (car pBR) (car pBL)) 1e-3))
    (progn
      (setq d1 (vl-catch-all-apply 'vla-AddDimAligned
                 (list mspace (vlax-3d-point (car pBL) (cadr pBL) 0.0)
                              (vlax-3d-point (car pBR) (cadr pBR) 0.0)
                              (vlax-3d-point (cdr (assoc 'cx b1)) (cdr (assoc 'cy b1)) 0.0))))
      (if (and d1 (not (vl-catch-all-error-p d1))) (vl-catch-all-apply 'vla-put-Layer (list d1 dimLay)))
    )
  )
  (if (and b2 (> (- (cadr pTR) (cadr pBR)) 1e-3))
    (progn
      (setq d2 (vl-catch-all-apply 'vla-AddDimAligned
                 (list mspace (vlax-3d-point (car pBR) (cadr pBR) 0.0)
                              (vlax-3d-point (car pTR) (cadr pTR) 0.0)
                              (vlax-3d-point (cdr (assoc 'cx b2)) (cdr (assoc 'cy b2)) 0.0))))
      (if (and d2 (not (vl-catch-all-error-p d2))) (vl-catch-all-apply 'vla-put-Layer (list d2 dimLay)))
    )
  )
  2
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: CARD 5-FILTERED NATIVE AcDbTable BOM & REVISION SCHEDULES
;;; Excludes MODE=DISABLE / VIS=OFF context parts so fabrication BOM stays clean!
;;; ----------------------------------------------------------------------------

;; Filter BOM rows ((item def mat finish count) ...) against resolved Card 5 tree rules
(defun scanno:filter-bom-by-tree (rawBomRows effTreeRows / excluded row cn mode vis out bDef)
  (setq excluded nil out nil)
  (foreach row effTreeRows
    (setq cn   (strcase (vl-princ-to-string (cdr (assoc 'comp-name row))))
          mode (strcase (vl-princ-to-string (cdr (assoc 'eff-mode row))))
          vis  (strcase (vl-princ-to-string (cdr (assoc 'eff-vis row)))))
    (if (or (= mode "DISABLE") (= vis "OFF"))
      (setq excluded (cons cn excluded))
    )
  )
  (foreach row rawBomRows
    (setq bDef (strcase (vl-princ-to-string (nth 1 row))))
    (if (not (member bDef excluded))
      (setq out (cons row out))
    )
  )
  (reverse out)
)

;; Build native AutoCAD AcDbTable BOM schedule from Card 5 grouped tree + Card 3 materials
(defun scanno:build-bom-table (doc insPt txtH effTreeRows / annoLay headers rows idx r mode vis cn cnt mat)
  (setq annoLay (sca2d:ensure-layer doc "ANNO" 2 T)
        headers '("ITEM" "COMPONENT" "QTY" "MODE" "MATERIAL / LAYER")
        rows    nil
        idx     1)
  (foreach r effTreeRows
    (setq mode (strcase (vl-princ-to-string (cdr (assoc 'eff-mode r))))
          vis  (strcase (vl-princ-to-string (cdr (assoc 'eff-vis r)))))
    (if (and (/= (cdr (assoc 'path r)) "0")
             (/= mode "DISABLE")
             (/= vis "OFF"))
      (progn
        (setq cn   (cdr (assoc 'comp-name r))
              mat  (vl-princ-to-string (cdr (assoc 'mat-ovr r)))
              cnt  "1"
              rows (cons (list (itoa idx) cn cnt mode (if (= mat "-") "As Model" mat)) rows)
              idx  (1+ idx))
      )
    )
  )
  (if (and rows (fboundp 'CadSetup:ScA2dBuildTable))
    (CadSetup:ScA2dBuildTable "PARTS LIST (BOM) - CARD 5 FILTERED" insPt txtH annoLay headers (reverse rows))
    nil
  )
)

(defun scanno:build-rev-table (doc insPt txtH card1Rows / annoLay headers rows r)
  (setq annoLay (sca2d:ensure-layer doc "ANNO" 2 T)
        headers '("SHEET" "DWG NO." "REV" "TITLE")
        rows    nil)
  (foreach r card1Rows
    (setq rows
      (cons (list (vl-princ-to-string (cdr (assoc 'sheet-id r)))
                  (vl-princ-to-string (cdr (assoc 'tb-dwg-no r)))
                  (vl-princ-to-string (cdr (assoc 'tb-rev r)))
                  (vl-princ-to-string (cdr (assoc 'tb-title r))))
            rows))
  )
  (if (and rows (fboundp 'CadSetup:ScA2dBuildTable))
    (CadSetup:ScA2dBuildTable "DRAWING REVISION & SHEET SCHEDULE" insPt txtH annoLay headers (reverse rows))
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: STANDALONE ANNOTATION & BOM COMMANDS (SC2D-DIM, SC2D-LEAD, SC2D-BOM)
;;; ----------------------------------------------------------------------------

(defun c:SC2D-DIM ( / *error* doc mspace es obj bb)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-DIM Error]: " msg))
    )
    (princ)
  )
  (setq es (entsel "\n[SC2D-DIM] Select a 1:1 projected view block to auto-dimension: "))
  (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
           (setq bb (sca2d:obj-bbox obj)))
    (progn
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (scanno:place-auto-overall-dims doc mspace (car bb) (cadr bb) "1:20" nil)
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (princ "\n[SC2D-DIM OK] Placed anti-collision overall dimensions.")
    )
  )
  (princ)
)

(defun c:SC2D-LEAD ( / *error* doc mspace p1 p2 txt mObj)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-LEAD Error]: " msg))
    )
    (princ)
  )
  (setq p1  (getpoint "\n[SC2D-LEAD] Pick callout anchor point: ")
        p2  (if p1 (getpoint p1 "\n[SC2D-LEAD] Pick landing text point: ") nil)
        txt (if p2 (getstring T "\n[SC2D-LEAD] Callout text: ") nil))
  (if (and p1 p2 txt (> (strlen txt) 0))
    (progn
      (setq p1 (trans p1 1 0) p2 (trans p2 1 0))
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (sca2d:ensure-layer doc "LEDR" 252 T)
      (vl-catch-all-apply 'vla-put-Layer (list (vla-AddLine mspace (vlax-3d-point (car p1) (cadr p1) 0.0) (vlax-3d-point (car p2) (cadr p2) 0.0)) (sca2d:layer-name "LEDR")))
      (setq mObj (vla-AddMText mspace (vlax-3d-point (car p2) (cadr p2) 0.0) 0.0 txt))
      (vl-catch-all-apply 'vla-put-Layer (list mObj (sca2d:layer-name "LEDR")))
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (princ "\n[SC2D-LEAD OK] Placed callout leader.")
    )
  )
  (princ)
)

(defun c:SC2D-BOM ( / *error* doc cards c5 own ir eff pt h)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-BOM Error]: " msg))
    )
    (princ)
  )
  (setq cards (sca2d:cards-collect nil "CARD5"))
  (if (null cards)
    (princ "\n[SC2D-BOM] No staged Card 5 Component Browser found. Run S2S first.")
    (progn
      (setq c5  (car cards)
            own (cdr (assoc 'owner (cdr (assoc 'meta c5))))
            ir  (sca2d:ui-read-live-cards own)
            eff (sca2d:tree-resolve-effective (cdr (assoc 'card5-rows ir)))
            pt  (getpoint "\n[SC2D-BOM] Pick top-left insertion point for Card 5-filtered BOM AcDbTable: "))
      (if pt
        (progn
          (setq pt (trans pt 1 0))
          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setq h (scanno:build-bom-table doc pt 35.0 eff))
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (if h
            (princ (strcat "\n[SC2D-BOM OK] Built native AcDbTable BOM [" h "] (Card 5 DISABLE/OFF nodes excluded)."))
            (princ "\n[SC2D-BOM WARN] No active BOM rows or DotNet_ScA2dBridge not loaded.")
          )
        )
      )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/09_SCA2D_Annotation_Tables.lsp] Annotation & Native Table Engine loaded.")
)
(princ)
