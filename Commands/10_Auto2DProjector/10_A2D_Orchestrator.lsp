;;; ============================================================================
;;; 10_A2D_Orchestrator.lsp - Multi-Job Pipeline Orchestrator & Full-Auto Runner
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 5 - Pipeline & Step-by-Step Runner
;;; ============================================================================

(vl-load-com)
;;; ----------------------------------------------------------------------------
;;; SECTION 9: MULTI-DRAWING & MULTI-LAYOUT ENGINE (C:AUTO2DNATIVE / C:A2D-AUTO)
;;; ----------------------------------------------------------------------------

;; Ensure multiple distinct 3D jobs (blocks or loose-solid groups) in Model Space do not
;; physically overlap each other in 3D space (so 3D MVIEW viewports never show another
;; job overlapping in the background). Entities within the same job move rigidly together.
(defun geom:separate-overlapping-jobs (jobList / placedBoxes maxRightX job entList bb p1 p2
                                                 bx1 by1 bx2 by2 spanX gap overlaps
                                                 pb px1 py1 px2 py2 shiftX obj)
  (setq placedBoxes nil maxRightX nil)
  (foreach job jobList
    (setq entList (nth 1 job)
          bb      (geom:group-bbox entList))
    (if bb
      (progn
        (setq p1 (car bb) p2 (cadr bb)
              bx1 (car p1) by1 (cadr p1)
              bx2 (car p2) by2 (cadr p2)
              spanX (max 1.0 (- bx2 bx1))
              gap   (* 0.45 spanX)
              overlaps nil)
        (foreach pb placedBoxes
          (setq px1 (nth 0 pb) py1 (nth 1 pb) px2 (nth 2 pb) py2 (nth 3 pb))
          (if (and (< bx1 (+ px2 gap)) (> bx2 (- px1 gap))
                   (< by1 (+ py2 gap)) (> by2 (- py1 gap)))
            (setq overlaps T)
          )
        )
        (if (and overlaps maxRightX)
          (progn
            (setq shiftX (- (+ maxRightX gap) bx1))
            (foreach obj entList
              (vl-catch-all-apply 'vla-Move
                (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point shiftX 0.0 0.0)))
            )
            (setq bx1 (+ bx1 shiftX) bx2 (+ bx2 shiftX))
          )
        )
        (setq placedBoxes (cons (list bx1 by1 bx2 by2) placedBoxes))
        (setq maxRightX (if maxRightX (max maxRightX bx2) bx2))
      )
    )
  )
)

;; Collect Model Space 1:1 auxiliary items (Sections, Extra Ortho Views, Details)
;; directly into *A2D-AUX-1TO1-MAP* without creating duplicate Paper Space geometry.
(defun a2d:prepare-aux-items-ms (doc mspace scratchLay allItems solids others center3d baseScale /
                                 item id bx by bw bh geomW geomH payload
                                 secSpec secScale secMS1to1 secDims1to1
                                 ortSpec ortScale ortView ortVdir ortMS1to1 ortDims1to1
                                 detSpec)
  (foreach item allItems
    (setq id      (nth 0 item)
          bx      (nth 1 item)
          by      (nth 2 item)
          bw      (nth 3 item)
          bh      (nth 4 item)
          payload (nth 5 item)
          geomW   (- bw 10.0)
          geomH   (- bh 20.0))
    (cond
      ((= (car payload) 'SECTION)
        (setq secSpec     (cadr payload)
              secScale    (caddr payload))
        (princ (strcat "\n      -> Cutting ACIS Section " (cdr (assoc 'label secSpec)) "-" (cdr (assoc 'label secSpec)) "..."))
        (setq secMS1to1   (native:build-section-ms-geometry doc mspace scratchLay solids secSpec center3d)
              secDims1to1 (geom:center-ms-ents-x-only secMS1to1))
        (setq *A2D-TEMP-ENTS* (append secMS1to1 *A2D-TEMP-ENTS*))
        (setq *A2D-AUX-1TO1-MAP*
          (cons (list id 'SECTION secSpec secScale secMS1to1 secDims1to1) *A2D-AUX-1TO1-MAP*))
      )
      ((= (car payload) 'ORTHO_AUX)
        (setq ortSpec  (cadr payload)
              ortScale (caddr payload)
              ortView  (strcase (cdr (assoc 'view ortSpec)))
              ortVdir  (cond ((= ortView "LEFT")   '(-1.0 0.0 0.0))
                             ((= ortView "BACK")   '(0.0 1.0 0.0))
                             ((= ortView "BOTTOM") '(0.0 0.0 -1.0))
                             (T                    '(1.0 0.0 0.0))))
        (princ (strcat "\n      -> Projecting Aux View [" ortView "]..."))
        (setq ortMS1to1 (native:run-solprof doc mspace scratchLay solids others center3d ortVdir)
              ortDims1to1 (if (= ortView "BOTTOM")
                            (geom:center-ms-ents ortMS1to1)
                            (geom:center-ms-ents-x-only ortMS1to1)))
        (setq *A2D-TEMP-ENTS* (append ortMS1to1 *A2D-TEMP-ENTS*))
        (setq *A2D-AUX-1TO1-MAP*
          (cons (list id 'ORTHO_AUX ortSpec ortScale ortMS1to1 ortDims1to1) *A2D-AUX-1TO1-MAP*))
      )
      ((= (car payload) 'DETAIL)
        (setq detSpec (cadr payload))
        (setq *A2D-AUX-1TO1-MAP*
          (cons (list id 'DETAIL detSpec baseScale (min geomW geomH)) *A2D-AUX-1TO1-MAP*))
      )
    )
  )
)

;; Append a quantitative research telemetry row to Commands/10_Auto2DProjector/Logs/a2d-auto_telemetry.csv
(defun a2d:append-telemetry-csv (rec / root logDir csvPath needHdr fp row line first cell)
  (setq root (a2d:root-dir))
  (if root
    (progn
      (setq logDir  (strcat root "\\Logs")
            csvPath (strcat logDir "\\a2d-auto_telemetry.csv"))
      (if (not (vl-file-directory-p logDir))
        (vl-catch-all-apply 'vl-mkdir (list logDir))
      )
      (setq needHdr (not (findfile csvPath)))
      (if (setq fp (open csvPath (if needHdr "w" "a")))
        (progn
          (if needHdr
            (write-line
              "Timestamp,Drawing,JobName,Profile,Solids,GCI,Entropy,Elongation,Flatness,SymX,SymY,SymZ,PaperID,Scale,FillPct,Sheets,DimDensity,Sections,Details,Views,ElapsedSec"
              fp)
          )
          (setq row (list
                      (rtos (getvar "CDATE") 2 6)
                      (vl-filename-base (getvar "DWGNAME"))
                      (cdr (assoc 'base-name rec))
                      (if *A2D-AUTO-ACTIVE-PROFILE* *A2D-AUTO-ACTIVE-PROFILE* "Current")
                      (itoa (cdr (assoc 'solid-count rec)))
                      (rtos (cdr (assoc 'gci rec)) 2 4)
                      (rtos (cdr (assoc 'entropy rec)) 2 4)
                      (rtos (cdr (assoc 'elongation rec)) 2 3)
                      (rtos (cdr (assoc 'flatness rec)) 2 3)
                      (rtos (cdr (assoc 'sym-x rec)) 2 3)
                      (rtos (cdr (assoc 'sym-y rec)) 2 3)
                      (rtos (cdr (assoc 'sym-z rec)) 2 3)
                      (cdr (assoc 'paper-id rec))
                      (cdr (assoc 'scale-str rec))
                      (rtos (* 100.0 (cdr (assoc 'fill1 rec))) 2 1)
                      (itoa (cdr (assoc 'sheets rec)))
                      (itoa (cdr (assoc 'dim-density rec)))
                      (itoa (cdr (assoc 'n-sec rec)))
                      (itoa (cdr (assoc 'n-det rec)))
                      (cdr (assoc 'views rec))
                      (rtos (cdr (assoc 'elapsed rec)) 2 2)))
          (setq line "" first T)
          (foreach cell row
            (setq line (strcat line (if first "" ",") (a2d:csv-escape cell))
                  first nil)
          )
          (write-line line fp)
          (close fp)
        )
      )
    )
  )
)

;; Process a single 3D job using the unified 1:1 Model Space + Viewport Sheet (<Base>_2D) + <Base>_3D architecture.
;; job = (list jobKind entVlaList rawName ownerHandle)
;; jobOverrides = optional alist: ((sections . ...) (details . ...) (auto-mode . T))
(defun a2d:process-single-job (doc mspace job scratchLay usedBases jobOverrides /
                               entVlaList rawName blkHandle baseName blkPrefix lay3dName
                               decomp allTemp solids others featData features totalVol
                               asmBB minP maxP center3d spanX spanY spanZ asmSpan
                               shapeStats compMetrics gci symX symY symZ nSolids
                               isAutoMode savedJobCfg enViews dPlanes filtPlanes
                               symTh asymTh flatRatio dMin dMax effDens effMaxSec effMaxDet
                               sections details cylFront cylTop
                               sw sh ml mo tbw tbh projAngle sfx
                               optPlan sheetScale scaleStr pBlk primX0 primY0
                               padL padB gapX gapY col1W col2W row1H row2H
                               fW fH tW tH rW rH viewX0 viewY0
                               frontPt topPt rightPt isoPt
                               page1Items extraPages sheetFills labelH total2dSheets
                               allPackedAux lay3dObj lay3dBlk
                               msFront1to1 msTop1to1 msRight1to1 msIso1to1
                               isoDims isoW isoH isoScale
                               datX datY datZ vpLayouts
                               heroDir rearDir top3dDir xrayDir ux1 uy1 ux2 uy2 vpGap vpW vpH
                               sLay createdLayouts ovSec ovDet vsPrim tStart tEnd elapsed
                               telemRec)
  (setq tStart     (* 86400.0 (getvar "TDUSRTIMER"))
        entVlaList (nth 1 job)
        rawName    (nth 2 job)
        blkHandle  (nth 3 job)
        isAutoMode (cdr (assoc 'auto-mode jobOverrides))
        *A2D-AUX-1TO1-MAP* nil
        sfx (a2d:cfg 'sheet-2d-suffix))
  (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))

  ;; Snapshot per-job adapted config keys so multi-job runs stay isolated per assembly
  (setq savedJobCfg
    (list (cons 'paper-id      (a2d:cfg 'paper-id))
          (cons 'views-enabled (a2d:cfg 'views-enabled))
          (cons 'dim-density   (a2d:cfg 'dim-density))
          (cons 'max-sections  (a2d:cfg 'max-sections))
          (cons 'max-details   (a2d:cfg 'max-details))
          (cons 'detail-planes (a2d:cfg-or 'detail-planes "FRONT"))))

  ;; 1. Clone & Decompose Input Entities with Full Color & Metadata Inheritance
  (princ (strcat "\n[1/7] Cloning & analyzing 3D assembly [" rawName "] ("
                 (itoa (length entVlaList)) " selected object(s))..."))
  (setq decomp          (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
        allTemp         (car decomp)
        *A2D-TEMP-ENTS* allTemp
        solids          (cadr decomp)
        others          (caddr decomp))

  (if (null allTemp)
    (progn
      (princ (strcat "\nSkipping [" rawName "] - contains no projectable geometry."))
      nil
    )
    (progn
      (setq featData (geom:extract-step-features allTemp)
            features (car featData)
            totalVol (cadr featData)
            asmBB    (geom:group-bbox allTemp))

      (if (or (null asmBB)
              (and (null solids)
                   (< (- (caddr (cadr asmBB)) (caddr (car asmBB))) 1e-4)))
        (progn
          (foreach obj allTemp (util:safe-delete obj))
          (setq *A2D-TEMP-ENTS* nil)
          (princ (strcat "\nSkipping [" rawName "] - flat 2D geometry with no 3D solids."))
          nil
        )
        (progn
          (setq baseName  (sheet:resolve-unique-base doc rawName blkHandle usedBases)
                blkPrefix (util:resolve-unique-block-prefix rawName baseName)
                lay3dName (strcat baseName "_3D"))
          (sheet:cleanup-old-continuations doc baseName blkHandle)

          (setq minP     (car asmBB)
                maxP     (cadr asmBB)
                center3d (v* (v+ minP maxP) 0.5)
                spanX    (max 1e-4 (- (car maxP) (car minP)))
                spanY    (max 1e-4 (- (cadr maxP) (cadr minP)))
                spanZ    (max 1e-4 (- (caddr maxP) (caddr minP)))
                asmSpan  (max spanX spanY spanZ))

          ;; 2. Mathematical Engines (Jacobi PCA, Voxel Entropy, Complexity Index & Symmetry)
          (princ "\n[2/7] Running Jacobi 3x3 PCA, Voxel Entropy, Symmetry & Cylinder Detection...")
          (setq shapeStats  (algo:analyze-shape features totalVol minP maxP)
                compMetrics (algo:compute-complexity-metrics features shapeStats minP maxP)
                gci         (cdr (assoc 'gci compMetrics))
                symX        (cdr (assoc 'sym-x compMetrics))
                symY        (cdr (assoc 'sym-y compMetrics))
                symZ        (cdr (assoc 'sym-z compMetrics))
                nSolids     (cdr (assoc 'solid-count compMetrics))
                cylFront    (algo:detect-cylinders features 'XZ asmSpan)
                cylTop      (algo:detect-cylinders features 'XY asmSpan))

          ;; 2a. A2D-AUTO Mathematical Adaptation Rules (driven by Config/a2d-auto_settings.csv)
          (if isAutoMode
            (progn
              (setq enViews (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'views-enabled))))
              (if (null enViews) (setq enViews '("FRONT" "TOP" "RIGHT" "ISO")))

              ;; Symmetry & Aspect View Adaptation
              (if (= (a2d:cfg-or 'auto-adaptive-views 0) 1)
                (progn
                  (setq symTh     (a2d:cfg-or 'auto-sym-thresh 0.88)
                        asymTh    (a2d:cfg-or 'auto-asym-add-thresh 0.55)
                        flatRatio (a2d:cfg-or 'auto-flat-prune-ratio 0.04))
                  (if (>= symX symTh) (setq enViews (vl-remove "LEFT" enViews)))
                  (if (>= symY symTh) (setq enViews (vl-remove "BACK" enViews)))
                  (if (and (< (/ spanY (max spanX spanZ)) flatRatio)
                           (>= symY symTh)
                           (member "TOP" enViews)
                           (> (length enViews) 2))
                    (setq enViews (vl-remove "RIGHT" enViews))
                  )
                  (if (= (a2d:cfg-or 'auto-add-asym-views 0) 1)
                    (progn
                      (if (and (< symX asymTh) (not (member "LEFT" enViews)))
                        (setq enViews (append enViews '("LEFT")))
                      )
                      (if (and (< symY asymTh) (not (member "BACK" enViews)))
                        (setq enViews (append enViews '("BACK")))
                      )
                    )
                  )
                  (if (null enViews) (setq enViews '("FRONT")))
                  (a2d:set-cfg 'views-enabled (a2d:pipe-join enViews))
                )
              )

              ;; Filter DBSCAN detail planes to active primary views so every callout has a parent view
              (setq dPlanes (mapcar 'strcase (a2d:pipe-split (a2d:cfg-or 'detail-planes "FRONT")))
                    filtPlanes nil)
              (foreach p dPlanes
                (if (member p enViews) (setq filtPlanes (append filtPlanes (list p))))
              )
              (if (null filtPlanes)
                (setq filtPlanes (list (cond ((member "FRONT" enViews) "FRONT")
                                             ((member "TOP"   enViews) "TOP")
                                             ((member "RIGHT" enViews) "RIGHT")
                                             (T                        "FRONT")))))
              (a2d:set-cfg 'detail-planes (a2d:pipe-join filtPlanes))

              ;; Complexity-Modulated Section & Detail Budgets
              (if (= (a2d:cfg-or 'auto-adaptive-budget 0) 1)
                (progn
                  (if (> (a2d:cfg 'max-sections) 0)
                    (progn
                      (setq effMaxSec
                        (if (and (<= nSolids 1) (> (a2d:cfg 'section-min-occ) 1))
                          0
                          (max 1 (fix (+ 0.5 (* gci (float (a2d:cfg 'max-sections))))))))
                      (a2d:set-cfg 'max-sections effMaxSec)
                    )
                  )
                  (if (> (a2d:cfg 'max-details) 0)
                    (progn
                      (setq effMaxDet
                        (if (< nSolids (a2d:cfg 'dbscan-minpts))
                          0
                          (max 1 (fix (+ 0.5 (* gci (float (a2d:cfg 'max-details))))))))
                      (a2d:set-cfg 'max-details effMaxDet)
                    )
                  )
                )
              )

              ;; Complexity-Modulated Adaptive Dimension Density
              (if (= (a2d:cfg-or 'auto-adaptive-dim 0) 1)
                (progn
                  (setq dMin    (a2d:cfg-or 'auto-dim-min 25)
                        dMax    (a2d:cfg-or 'auto-dim-max 90)
                        effDens (max 0 (min 100 (fix (+ 0.5 dMin (* gci (float (- dMax dMin))))))))
                  (a2d:set-cfg 'dim-density effDens)
                )
              )
            )
          )

          (princ "\n[3/7] Preparing Section Cuts & Multi-Plane Detail Callouts...")
          (setq ovSec (assoc 'sections jobOverrides)
                ovDet (assoc 'details  jobOverrides))
          (setq sections (if ovSec
                           (cdr ovSec)
                           (if (= (a2d:cfg 'auto-sections) 1)
                             (algo:detect-sections features minP maxP)
                             nil))
                details  (if ovDet
                           (cdr ovDet)
                           (if (= (a2d:cfg 'auto-details) 1)
                             (algo:detect-details features minP maxP)
                             nil)))

          ;; 3. Scientific Global Multi-Sheet Fill Optimization (+ Auto Paper Selection if enabled)
          (princ "\n[4/7] Optimizing sheet packing, paper size & scale...")
          (setq projAngle (a2d:cfg 'proj-angle))
          (if (and isAutoMode
                   (= (a2d:cfg-or 'auto-paper-select 0) 1)
                   (fboundp 'layout:select-optimal-paper))
            (layout:select-optimal-paper spanX spanY spanZ sections details projAngle)
          )
          (setq sw  (a2d:cfg 'sheet-w)      sh  (a2d:cfg 'sheet-h)
                ml  (a2d:cfg 'margin-left)  mo  (a2d:cfg 'margin-other)
                tbw (a2d:cfg 'tb-w)         tbh (a2d:cfg 'tb-h))

          (setq optPlan       (layout:optimize-all-sheets
                                spanX spanY spanZ sections details sw sh ml mo tbw tbh projAngle)
                sheetScale    (cdr (assoc 'scale optPlan))
                scaleStr      (math:scale-to-str sheetScale)
                pBlk          (cdr (assoc 'primary optPlan))
                primX0        (cdr (assoc 'prim-x0 optPlan))
                primY0        (cdr (assoc 'prim-y0 optPlan))
                page1Items    (cdr (assoc 'page1-items optPlan))
                extraPages    (cdr (assoc 'extra-pages optPlan))
                sheetFills    (cdr (assoc 'sheet-fills optPlan))
                labelH        (cdr (assoc 'label-h optPlan))
                total2dSheets (1+ (length extraPages)))

          (setq fW    (cdr (assoc 'fW pBlk))    fH    (cdr (assoc 'fH pBlk))
                tW    (cdr (assoc 'tW pBlk))    tH    (cdr (assoc 'tH pBlk))
                rW    (cdr (assoc 'rW pBlk))    rH    (cdr (assoc 'rH pBlk))
                col1W (cdr (assoc 'col1W pBlk)) col2W (cdr (assoc 'col2W pBlk))
                row1H (cdr (assoc 'row1H pBlk)) row2H (cdr (assoc 'row2H pBlk))
                padL  (cdr (assoc 'padL pBlk))  padB  (cdr (assoc 'padB pBlk))
                gapX  (cdr (assoc 'gapX pBlk))  gapY  (cdr (assoc 'gapY pBlk))
                viewX0 (+ primX0 padL)
                viewY0 (+ primY0 padB))

          (if (= projAngle 3)
            (setq frontPt (list (+ viewX0 (* 0.5 col1W)) (+ viewY0 (* 0.5 row1H)))
                  topPt   (list (+ viewX0 (* 0.5 col1W)) (+ viewY0 row1H gapY (* 0.5 row2H)))
                  rightPt (list (+ viewX0 col1W gapX (* 0.5 col2W)) (+ viewY0 (* 0.5 row1H)))
                  isoPt   (list (+ viewX0 col1W gapX (* 0.5 col2W)) (+ viewY0 row1H gapY (* 0.5 row2H))))
            (setq rightPt (list (+ viewX0 (* 0.5 col2W)) (+ viewY0 row2H gapY (* 0.5 row1H)))
                  frontPt (list (+ viewX0 col2W gapX (* 0.5 col1W)) (+ viewY0 row2H gapY (* 0.5 row1H)))
                  topPt   (list (+ viewX0 col2W gapX (* 0.5 col1W)) (+ viewY0 (* 0.5 row2H)))
                  isoPt   (list (+ viewX0 (* 0.5 col2W)) (+ viewY0 (* 0.5 row2H))))
          )

          ;; 4. Create Scratch SOLPROF Viewport (strictly temporary for SOLPROF camera)
          (sheet:create-layout doc scratchLay nil)
          (command "_.PSPACE")
          (command "_.ZOOM" "_Window" '(0.0 0.0 0.0) '(200.0 200.0 0.0))
          (command "_.MVIEW" '(10.0 10.0) '(190.0 190.0))
          (command "_.MVIEW" "_ON" (entlast) "")
          (command "_.ZOOM" "_Extents")

          ;; 5. Project 1:1 Primary Views (only enabled views!) & Auxiliary Views into Model Space
          (setq enViews (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'views-enabled))))
          (princ (strcat "\n[5/7] Projecting 1:1 views [" (a2d:cfg 'views-enabled)
                         "] & ACIS sections (Paper " (a2d:cfg 'paper-id)
                         ", Scale " scaleStr
                         ", Sheet 1 Fill " (rtos (* 100.0 (car sheetFills)) 2 1) "%)..."))
          (setq msFront1to1
            (if (or (member "FRONT" enViews)
                    (vl-some (function (lambda (d) (= (strcase (cdr (assoc 'view-id d))) "FRONT"))) details))
              (progn
                (princ "\n      -> Projecting FRONT view...")
                (native:run-solprof doc mspace scratchLay solids others center3d '(0.0 -1.0 0.0))
              )
              nil)
            *A2D-TEMP-ENTS* (append msFront1to1 *A2D-TEMP-ENTS*))
          (setq msTop1to1
            (if (or (member "TOP" enViews)
                    (vl-some (function (lambda (d) (= (strcase (cdr (assoc 'view-id d))) "TOP"))) details))
              (progn
                (princ "\n      -> Projecting TOP view...")
                (native:run-solprof doc mspace scratchLay solids others center3d '(0.0 0.0 1.0))
              )
              nil)
            *A2D-TEMP-ENTS* (append msTop1to1 *A2D-TEMP-ENTS*))
          (setq msRight1to1
            (if (or (member "RIGHT" enViews)
                    (vl-some (function (lambda (d) (= (strcase (cdr (assoc 'view-id d))) "RIGHT"))) details))
              (progn
                (princ "\n      -> Projecting RIGHT view...")
                (native:run-solprof doc mspace scratchLay solids others center3d '(1.0 0.0 0.0))
              )
              nil)
            *A2D-TEMP-ENTS* (append msRight1to1 *A2D-TEMP-ENTS*))
          (if (member "ISO" enViews)
            (progn
              (princ "\n      -> Projecting ISO view...")
              (setq msIso1to1 (native:run-solprof doc mspace scratchLay solids others center3d '(1.0 -1.0 1.0))
                    isoDims   (geom:center-ms-ents msIso1to1))
              (if isoDims
                (setq isoW     (car isoDims)
                      isoH     (cadr isoDims)
                      isoScale (min sheetScale (/ (- col2W 6.0) isoW) (/ (- row2H 6.0) isoH)))
                (setq isoW     (* 0.72 (+ spanX spanY))
                      isoH     (+ (* 0.42 (+ spanX spanY)) (* 0.82 spanZ))
                      isoScale (* 0.80 sheetScale))
              )
              (setq *A2D-TEMP-ENTS* (append msIso1to1 *A2D-TEMP-ENTS*))
            )
            (setq msIso1to1 nil
                  isoW      (* 0.72 (+ spanX spanY))
                  isoH      (+ (* 0.42 (+ spanX spanY)) (* 0.82 spanZ))
                  isoScale  (* 0.80 sheetScale))
          )

          (setq allPackedAux (append page1Items (apply 'append extraPages)))
          (if allPackedAux
            (a2d:prepare-aux-items-ms doc mspace scratchLay allPackedAux solids others center3d sheetScale)
          )

          ;; Clean up temporary cloned/exploded 3D copies & scratch layout
          (foreach obj allTemp (util:safe-delete obj))
          (setq allTemp nil)
          (setq sLay (sheet:find-layout scratchLay))
          (if sLay
            (progn
              (setvar "CTAB" "Model")
              (util:safe-delete sLay)
            )
          )

          ;; Compute datum clusters
          (setq datX (dim:cluster-datums features 0 (car minP)   (car maxP)   sheetScale)
                datY (dim:cluster-datums features 1 (cadr minP)  (cadr maxP)  sheetScale)
                datZ (dim:cluster-datums features 2 (caddr minP) (caddr maxP) sheetScale))

          ;; 6. Build 1:1 Elevation-Aligned Model Space Arrangement + Viewport Layouts (<Base>_2D...)
          (princ (strcat "\n[6/7] Arranging 1:1 Model Space views, annotations & creating ["
                         baseName sfx "] layout(s)..."))
          (setq createdLayouts nil)
          (setq vpLayouts
            (a2d:build-ms-and-vp-layouts
              doc mspace baseName blkPrefix blkHandle
              msFront1to1 msTop1to1 msRight1to1 msIso1to1
              minP maxP center3d spanX spanY spanZ isoW isoH
              features shapeStats sections details
              cylFront cylTop datX datY datZ
              sheetScale scaleStr isoScale projAngle
              sw sh ml mo tbw tbh
              primX0 primY0 pBlk
              frontPt topPt rightPt isoPt
              fW fH tW tH rW rH col1W col2W row1H row2H
              page1Items extraPages sheetFills labelH total2dSheets))
          (setq createdLayouts (append createdLayouts vpLayouts)
                *A2D-AUX-1TO1-MAP* nil
                *A2D-TEMP-ENTS* nil)

          ;; 7. Build Multi-Angle Native 3D Presentation Layout (<Base>_3D)
          (if (= (a2d:cfg 'enable-3d-sheet) 1)
            (progn
              (princ (strcat "\n[7/7] Creating 3D Presentation Layout [" lay3dName "] with 4 live 3D viewports..."))
              (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
              (setq lay3dObj (sheet:create-layout doc lay3dName blkHandle)
                    lay3dBlk (vla-get-Block lay3dObj)
                    createdLayouts (append createdLayouts (list lay3dName)))
              (sheet:draw-iso-frame lay3dBlk baseName "3D PRESENTATION VIEWS" "AUTO FIT"
                                    shapeStats (length features) (length sections) (length details)
                                    0.84)
              (command "_.PSPACE")
              (command "_.ZOOM" "_Extents")

              (setq heroDir  (algo:pca-hero-vdir shapeStats)
                    rearDir  (vnorm (list (- (car heroDir)) (- (cadr heroDir)) (caddr heroDir)))
                    top3dDir (vnorm (list (* 0.55 (car heroDir)) (* 0.65 (cadr heroDir)) 1.35))
                    xrayDir  (vnorm '(1.0 -1.35 0.72)))

              (setq ux1 (+ ml 10.0)    uy1 (+ mo tbh 12.0)
                    ux2 (- sw mo 10.0) uy2 (- sh mo 10.0)
                    vpGap 16.0)
              (setq vpW (* 0.5 (- (- ux2 ux1) vpGap))
                    vpH (* 0.5 (- (- uy2 uy1) vpGap)))
              (setq vsPrim (a2d:cfg 'vs-3d-primary))

              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) vpW vpH
                heroDir (list vsPrim "Shaded with edges" "Shaded")
                (strcat "3D VIEW 1 - PCA OPTIMAL HERO (" (strcase vsPrim) ")"))

              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) vpW vpH
                rearDir '("Conceptual" "Realistic")
                "3D VIEW 2 - REVERSE ISOMETRIC (CONCEPTUAL)")

              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 (* 0.5 vpW)) (+ uy1 (* 0.5 vpH)) vpW vpH
                top3dDir '("Shaded with edges" "Shaded")
                "3D VIEW 3 - ELEVATED TRIMETRIC OVERVIEW")

              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 (* 0.5 vpH)) vpW vpH
                xrayDir '("X-Ray" "X-ray" "Wireframe")
                "3D VIEW 4 - INTERNAL CAVITY INSPECTION (X-RAY)")

              (command "_.ZOOM" "_Extents")
            )
          )

          (if vpLayouts
            (progn
              (setvar "CTAB" (car vpLayouts))
              (command "_.ZOOM" "_Extents")
            )
            (setvar "CTAB" "Model")
          )

          ;; Telemetry & Research Logging for A2D-AUTO
          (setq tEnd     (* 86400.0 (getvar "TDUSRTIMER"))
                elapsed  (max 0.0 (- tEnd tStart))
                telemRec (list
                           (cons 'base-name   baseName)
                           (cons 'solid-count nSolids)
                           (cons 'gci         gci)
                           (cons 'entropy     (cdr (assoc 'entropy shapeStats)))
                           (cons 'elongation  (cdr (assoc 'elongation shapeStats)))
                           (cons 'flatness    (cdr (assoc 'flatness shapeStats)))
                           (cons 'sym-x       symX)
                           (cons 'sym-y       symY)
                           (cons 'sym-z       symZ)
                           (cons 'paper-id    (a2d:cfg 'paper-id))
                           (cons 'scale-str   scaleStr)
                           (cons 'fill1       (car sheetFills))
                           (cons 'sheets      total2dSheets)
                           (cons 'dim-density (a2d:cfg 'dim-density))
                           (cons 'n-sec       (length sections))
                           (cons 'n-det       (length details))
                           (cons 'views       (a2d:cfg 'views-enabled))
                           (cons 'elapsed     elapsed)))
          (if (and isAutoMode (= (a2d:cfg-or 'auto-report-log 1) 1))
            (princ
              (strcat "\n[A2D-AUTO Math] " baseName
                      " | Solids=" (itoa nSolids)
                      " GCI=" (rtos gci 2 3)
                      " H=" (rtos (cdr (assoc 'entropy shapeStats)) 2 3)
                      " Sym=(" (rtos symX 2 2) "," (rtos symY 2 2) "," (rtos symZ 2 2) ")"
                      " | Paper=" (a2d:cfg 'paper-id)
                      " Scale=" scaleStr
                      " Fill1=" (rtos (* 100.0 (car sheetFills)) 2 1) "%"
                      " Dim=" (itoa (a2d:cfg 'dim-density)) "%"
                      " Sec=" (itoa (length sections))
                      " Det=" (itoa (length details))
                      " (" (rtos elapsed 2 2) "s)"))
          )
          (if (and isAutoMode (= (a2d:cfg-or 'auto-telemetry-csv 1) 1))
            (a2d:append-telemetry-csv telemRec)
          )

          ;; Restore per-job baseline config keys before next job
          (foreach pair savedJobCfg
            (a2d:set-cfg (car pair) (cdr pair))
          )
          (a2d:apply-paper (a2d:cfg 'paper-id))

          (list baseName createdLayouts)
        )
      )
    )
  )
)

;; Reusable Pipeline Runner (called by C:A2D-AUTO, C:AUTO2DNATIVE, C:A2D-STEP, and C:A2D DCL)
;; When (cdr (assoc 'auto-mode jobOverrides)) is T:
;;   - Loads Config/a2d-auto_settings.csv via (a2d:begin-auto-cfg) and restores in clean-up / *error*
;;   - Honors auto-select-mode (PICKFIRST_OR_PROMPT | AUTO_ALL | PROMPT)
;;   - Runs 3D spatial clustering on disconnected loose solid groups when auto-cluster-loose=1
(defun a2d:run-pipeline (preSelectedEnts jobOverrides /
                         *error* doc mspace oldCmd oldOs oldLay oldTab oldXclip oldPslt
                         scratchLay selFilter ssSel isAutoAll isAutoMode autoActive selMode
                         i ent vlaObj blkList looseList allSelected jobList
                         dwgBase solidsName clusters cIdx grpName
                         all3dEnts all3dBB usedBases allCreated job res clean-up restore-auto-cfg)
  (setq isAutoMode (cdr (assoc 'auto-mode jobOverrides))
        autoActive nil)
  (if isAutoMode
    (progn
      (a2d:begin-auto-cfg)
      (setq autoActive T)
    )
  )

  (defun restore-auto-cfg ()
    (if autoActive
      (progn
        (setq autoActive nil)
        (a2d:end-auto-cfg)
      )
    )
  )

  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))

  (setq oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        oldTab     (getvar "CTAB")
        oldXclip   (getvar "XCLIPFRAME")
        oldPslt    (getvar "PSLTSCALE")
        scratchLay "_A2D_SCRATCH_VP")

  (defun clean-up (/ sLay layRec lName toDel layEnt layVla obj)
    (foreach obj *A2D-SOLPROF-TMP* (util:safe-delete obj))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil
          *A2D-AUX-1TO1-MAP* nil)
    (setq sLay (sheet:find-layout scratchLay))
    (if (util:live-vla-p sLay)
      (progn
        (vl-catch-all-apply 'setvar (list "CTAB" "Model"))
        (util:safe-delete sLay)
      )
    )
    ;; Purge empty SOLPROF PV-* and PH-* layers using native tblnext
    (setq layRec (tblnext "LAYER" T) toDel nil)
    (while layRec
      (setq lName (cdr (assoc 2 layRec)))
      (if (and lName (wcmatch (strcase lName) "PV-*,PH-*"))
        (setq toDel (cons lName toDel))
      )
      (setq layRec (tblnext "LAYER"))
    )
    (foreach lName toDel
      (if (setq layEnt (tblobjname "LAYER" lName))
        (progn
          (setq layVla (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
          (util:safe-delete layVla)
        )
      )
    )
    (vl-catch-all-apply 'setvar (list "CMDECHO"    oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"     oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"     oldLay))
    (vl-catch-all-apply 'setvar (list "XCLIPFRAME" oldXclip))
    (vl-catch-all-apply 'setvar (list "PSLTSCALE"  oldPslt))
    (a2d:undo-end doc)
    (restore-auto-cfg)
  )

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-AUTO Error]: " msg "\n"))
    )
    (foreach obj *A2D-SOLPROF-TMP* (util:safe-delete obj))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil *A2D-AUX-1TO1-MAP* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO"    oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"     oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"     oldLay))
    (vl-catch-all-apply 'setvar (list "XCLIPFRAME" oldXclip))
    (vl-catch-all-apply 'setvar (list "PSLTSCALE"  oldPslt))
    (a2d:undo-reset doc)
    (restore-auto-cfg)
    (princ)
  )

  ;; Select 1+ 3D Block Reference(s) and/or 1+ 3D Solid(s)/Body/Surface/Mesh
  (setq selFilter
    '((410 . "Model")
      (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE")
      (-4 . "<NOT")
        (8 . "A2D-*")
      (-4 . "NOT>")))

  (if preSelectedEnts
    (setq allSelected preSelectedEnts
          isAutoAll nil)
    (progn
      (setq selMode (if isAutoMode
                      (strcase (vl-princ-to-string (a2d:cfg-or 'auto-select-mode "PICKFIRST_OR_PROMPT")))
                      "PROMPT")
            ssSel nil
            isAutoAll nil)
      (cond
        ((= selMode "AUTO_ALL")
          (setq ssSel (ssget "_X" selFilter)
                isAutoAll T)
        )
        ((= selMode "PICKFIRST_OR_PROMPT")
          (setq ssSel (ssget "_I" selFilter))
          (if (null ssSel)
            (progn
              (princ "\n[A2D-AUTO] Select 3D Block(s) and/or 3D Solid(s) [Enter for all in Model Space]: ")
              (setq ssSel (ssget selFilter))
              (if (null ssSel)
                (setq ssSel (ssget "_X" selFilter)
                      isAutoAll T)
              )
            )
          )
        )
        (T ;; "PROMPT"
          (princ "\nSelect 3D Block(s) and/or 3D Solid(s) [press Enter for all in Model Space]: ")
          (setq ssSel (ssget selFilter))
          (if (null ssSel)
            (setq ssSel (ssget "_X" selFilter)
                  isAutoAll T)
          )
        )
      )
      (if (or (null ssSel) (= (sslength ssSel) 0))
        (progn
          (princ "\nNo 3D Block References or 3D Solids found in Model Space.")
          (restore-auto-cfg)
          (exit)
        )
      )
      (setq allSelected nil i 0)
      (while (< i (sslength ssSel))
        (setq ent    (ssname ssSel i)
              vlaObj (vlax-ename->vla-object ent))
        (setq allSelected (cons vlaObj allSelected))
        (setq i (1+ i))
      )
      (setq allSelected (reverse allSelected))
    )
  )

  ;; Partition selected objects into Block References and loose 3D entities
  (setq blkList nil looseList nil)
  (foreach vlaObj allSelected
    (if (util:live-vla-p vlaObj)
      (if (= (vla-get-ObjectName vlaObj) "AcDbBlockReference")
        (setq blkList   (cons vlaObj blkList))
        (setq looseList (cons vlaObj looseList))
      )
    )
  )
  (setq blkList   (reverse blkList)
        looseList (reverse looseList))

  (setq dwgBase    (vl-filename-base (getvar "DWGNAME"))
        solidsName (if (and dwgBase (/= dwgBase "")) dwgBase "SOLIDS_ASM"))

  (setq jobList nil)
  (cond
    ((and blkList (null looseList))
      (foreach vlaObj blkList
        (setq jobList
          (cons (list 'BLOCK
                      (list vlaObj)
                      (vla-get-EffectiveName vlaObj)
                      (vla-get-Handle vlaObj))
                jobList))
      )
      (setq jobList (reverse jobList))
    )
    ((and looseList (null blkList))
      (if (and isAutoMode
               (= (a2d:cfg-or 'auto-cluster-loose 1) 1)
               (> (length looseList) 1))
        (progn
          (setq clusters (algo:cluster-loose-solids looseList (a2d:cfg-or 'cluster-gap-ratio 0.35))
                cIdx 1)
          (foreach grp clusters
            (setq grpName (if (= (length clusters) 1)
                            solidsName
                            (strcat solidsName "_ASM" (itoa cIdx))))
            (setq jobList
              (cons (list 'SOLIDS
                          grp
                          grpName
                          (strcat "GRP_" (vla-get-Handle (car grp))))
                    jobList))
            (setq cIdx (1+ cIdx))
          )
          (setq jobList (reverse jobList))
        )
        (setq jobList
          (list (list 'SOLIDS
                      looseList
                      solidsName
                      (strcat "GRP_" (vla-get-Handle (car looseList))))))
      )
    )
    ((and blkList looseList (not isAutoAll))
      (setq jobList
        (list (list 'MIXED
                    allSelected
                    (vla-get-EffectiveName (car blkList))
                    (strcat "GRP_" (vla-get-Handle (car allSelected))))))
    )
    (T
      (foreach vlaObj blkList
        (setq jobList
          (cons (list 'BLOCK
                      (list vlaObj)
                      (vla-get-EffectiveName vlaObj)
                      (vla-get-Handle vlaObj))
                jobList))
      )
      (setq jobList (reverse jobList))
      (if (and isAutoMode
               (= (a2d:cfg-or 'auto-cluster-loose 1) 1)
               (> (length looseList) 1))
        (progn
          (setq clusters (algo:cluster-loose-solids looseList (a2d:cfg-or 'cluster-gap-ratio 0.35))
                cIdx 1)
          (foreach grp clusters
            (setq grpName (if (= (length clusters) 1)
                            solidsName
                            (strcat solidsName "_ASM" (itoa cIdx))))
            (setq jobList
              (append jobList
                (list (list 'SOLIDS
                            grp
                            grpName
                            (strcat "GRP_" (vla-get-Handle (car grp)))))))
            (setq cIdx (1+ cIdx))
          )
        )
        (setq jobList
          (append jobList
                  (list (list 'SOLIDS
                              looseList
                              solidsName
                              (strcat "GRP_" (vla-get-Handle (car looseList)))))))
      )
    )
  )

  (a2d:undo-start doc)
  (setvar "CMDECHO"    0)
  (setvar "OSMODE"     0)
  (setvar "XCLIPFRAME" 0)
  (setvar "PSLTSCALE"  1)
  (setvar "CTAB"       "Model")
  (draft:ensure-layers doc)

  (if (> (length jobList) 1)
    (geom:separate-overlapping-jobs jobList)
  )

  (setq all3dEnts nil)
  (foreach job jobList
    (setq all3dEnts (append all3dEnts (nth 1 job)))
  )
  (setq all3dBB (geom:group-bbox all3dEnts)
        *A2D-GLOBAL-MIN3D-Y* (if all3dBB (cadr (car all3dBB)) 0.0)
        *A2D-MS2D-NEXT-X*    nil
        *A2D-SOLPROF-TMP*    nil)

  (setq usedBases nil allCreated nil)
  (foreach job jobList
    (setq res (a2d:process-single-job doc mspace job scratchLay usedBases jobOverrides))
    (if res
      (setq usedBases  (cons (strcase (car res)) usedBases)
            allCreated (append allCreated (cadr res)))
    )
  )

  (clean-up)
  (if allCreated
    (princ
      (strcat "\n[OK] Created " (itoa (length allCreated))
              " 2D/3D layout(s) across " (itoa (length usedBases))
              " drawing(s): ["
              (apply 'strcat
                (cons (car allCreated)
                      (mapcar (function (lambda (nm) (strcat ", " nm))) (cdr allCreated))))
              "] + 1:1 Model Space views.")
    )
    (if usedBases
      (princ (strcat "\n[OK] Generated 1:1 Model Space views for " (itoa (length usedBases)) " assembly(s)."))
      (princ "\nNo valid 3D blocks or solids were processed.")
    )
  )
  (princ)
)

(defun C:AUTO2DNATIVE () (a2d:run-pipeline nil '((auto-mode . T))))
(defun C:A2D-AUTO () (a2d:run-pipeline nil '((auto-mode . T))))

;; Guided Step-by-Step Interactive Pipeline Runner: C:A2D-STEP
;; Walks through each drafting stage with live command-line options & Model Space previews.
(defun C:A2D-STEP ( / *error* doc mspace oldCmd oldOs oldLay oldTab
                      selFilter ss i entVlaList job decomp allTemp solids others
                      featData features totalVol asmBB minP maxP center3d spanX spanY spanZ
                      sections details kw densPct leadMode paperKw scStr
                      useSec useDet run2d run3d ovSec ovDet)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER")
        oldTab (getvar "CTAB"))

  (defun *error* (msg)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STEP Error]: " msg))
    )
    (princ)
  )

  (setq selFilter '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
  (princ "\n[A2D-STEP] Select 3D Block(s)/Solid(s) [Enter for all in Model Space]: ")
  (setq ss (ssget selFilter))
  (if (null ss) (setq ss (ssget "_X" selFilter)))
  (if (or (null ss) (= (sslength ss) 0))
    (princ "\n[A2D-STEP] No 3D entities found in Model Space.")
    (progn
      (setq entVlaList nil i 0)
      (while (< i (sslength ss))
        (setq entVlaList (cons (vlax-ename->vla-object (ssname ss i)) entVlaList))
        (setq i (1+ i))
      )
      (setq entVlaList (reverse entVlaList))

      ;; Quick pre-scan so Step-by-Step can preview counts before running SOLPROF
      (setq decomp   (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
            allTemp  (car decomp)
            *A2D-TEMP-ENTS* allTemp
            featData (geom:extract-step-features allTemp)
            features (car featData)
            asmBB    (geom:group-bbox allTemp))
      (foreach obj allTemp (util:safe-delete obj))
      (setq *A2D-TEMP-ENTS* nil)

      (if asmBB
        (progn
          (setq minP (car asmBB) maxP (cadr asmBB)
                sections (if (= (a2d:cfg 'auto-sections) 1) (algo:detect-sections features minP maxP) nil)
                details  (if (= (a2d:cfg 'auto-details) 1)  (algo:detect-details  features minP maxP) nil))

          ;; Stage 1: Views, Hidden Lines & Color Mode
          (initget "Continue ToggleHidden ToggleByLayer")
          (setq kw (getkword (strcat "\n[Step 1/6 Views] Views=" (a2d:cfg 'views-enabled)
                                     " Hidden=" (if (= (a2d:cfg 'show-hidden) 1) "ON" "OFF")
                                     " Color=" (a2d:cfg 'color-mode)
                                     " [Continue/ToggleHidden/ToggleByLayer] <Continue>: ")))
          (if (= kw "ToggleHidden")
            (a2d:set-cfg 'show-hidden (if (= (a2d:cfg 'show-hidden) 1) 0 1))
          )
          (if (= kw "ToggleByLayer")
            (a2d:set-cfg 'color-mode
              (if (= (strcase (vl-princ-to-string (a2d:cfg 'color-mode))) "BYLAYER")
                "SOLID_COLOR" "BYLAYER"))
          )

          ;; Stage 2: Section Cuts
          (initget "AcceptAuto Clear Skip")
          (setq kw (getkword (strcat "\n[Step 2/6 Sections] Auto-detected " (itoa (length sections))
                                     " section(s) [AcceptAuto/Clear/Skip] <AcceptAuto>: ")))
          (setq ovSec (cond ((or (= kw "Clear") (= kw "Skip")) nil) (T sections)))

          ;; Stage 3: Popup Detail Boxes
          (initget "AcceptAuto Clear Skip")
          (setq kw (getkword (strcat "\n[Step 3/6 Details] Auto-detected " (itoa (length details))
                                     " detail(s) [AcceptAuto/Clear/Skip] <AcceptAuto>: ")))
          (setq ovDet (cond ((or (= kw "Clear") (= kw "Skip")) nil) (T details)))

          ;; Stage 4: Dimension Density
          (initget "Accept Off Low Medium High Ultra Custom")
          (setq kw (getkword (strcat "\n[Step 4/6 Dimensions] Current Density=" (itoa (a2d:cfg 'dim-density))
                                     "% [Accept/Off/Low/Medium/High/Ultra/Custom] <Accept>: ")))
          (cond
            ((= kw "Off")    (a2d:set-cfg 'dim-density 0))
            ((= kw "Low")    (a2d:set-cfg 'dim-density 35))
            ((= kw "Medium") (a2d:set-cfg 'dim-density 60))
            ((= kw "High")   (a2d:set-cfg 'dim-density 85))
            ((= kw "Ultra")  (a2d:set-cfg 'dim-density 100))
            ((= kw "Custom")
              (setq densPct (getint "\nEnter dimension density 0-100: "))
              (if densPct (a2d:set-cfg 'dim-density (max 0 (min 100 densPct))))
            )
          )

          ;; Stage 5: Automated Leaders
          (initget "MaterialThk PartName BomBalloon Skip")
          (setq kw (getkword (strcat "\n[Step 5/6 Leaders] Current=" (a2d:cfg 'leader-mode)
                                     " [MaterialThk/PartName/BomBalloon/Skip] <" (a2d:cfg 'leader-mode) ">: ")))
          (cond
            ((= kw "Skip")       (a2d:set-cfg 'enable-leaders 0))
            ((= kw "PartName")   (a2d:set-cfg 'enable-leaders 1) (a2d:set-cfg 'leader-mode "PART_NAME"))
            ((= kw "BomBalloon") (a2d:set-cfg 'enable-leaders 1) (a2d:set-cfg 'leader-mode "BOM_BALLOON"))
            ((= kw "MaterialThk")(a2d:set-cfg 'enable-leaders 1) (a2d:set-cfg 'leader-mode "MATERIAL_THK"))
          )

          ;; Stage 6: Paper Size, Scale & 3D Sheet
          (initget "Build A3 A1 A0 FixedScale Skip2D")
          (setq kw (getkword (strcat "\n[Step 6/6 Sheets] Paper=" (a2d:cfg 'paper-id)
                                     " Scale=" (a2d:cfg 'scale-mode)
                                     " [Build/A3/A1/A0/FixedScale/Skip2D] <Build>: ")))
          (cond
            ((= kw "A3") (a2d:apply-paper "ISO_A3_L") (a2d:set-cfg 'enable-2d-sheets 1))
            ((= kw "A1") (a2d:apply-paper "ISO_A1_L") (a2d:set-cfg 'enable-2d-sheets 1))
            ((= kw "A0") (a2d:apply-paper "ISO_A0_L") (a2d:set-cfg 'enable-2d-sheets 1))
            ((= kw "FixedScale")
              (setq scStr (getstring "\nEnter fixed scale (e.g. 1:10): "))
              (if (and scStr (/= scStr ""))
                (progn (a2d:set-cfg 'scale-mode "FIXED") (a2d:set-cfg 'fixed-scale scStr))
              )
            )
            ((= kw "Skip2D") (a2d:set-cfg 'enable-2d-sheets 0))
            (T (a2d:set-cfg 'enable-2d-sheets 1))
          )

          ;; Execute configured pipeline
          (a2d:run-pipeline entVlaList
            (list (cons 'sections ovSec)
                  (cons 'details  ovDet)))

          ;; Offer immediate interactive CAD additions on generated 1:1 Model Space views
          (initget "Done AddSection AddDetailBox")
          (setq kw (getkword "\n[Post-Step] Add interactive cuts or detail boxes on 1:1 MS views? [Done/AddSection/AddDetailBox] <Done>: "))
          (while (member kw '("AddSection" "AddDetailBox"))
            (setvar "CTAB" "Model")
            (if (= kw "AddSection") (c:A2D-SECT) (c:A2D-DET))
            (initget "Done AddSection AddDetailBox RebuildSheets")
            (setq kw (getkword "\n[Post-Step] Next action [Done/AddSection/AddDetailBox/RebuildSheets] <Done>: "))
            (if (= kw "RebuildSheets") (progn (c:A2D-SHEET) (setq kw "Done")))
          )
        )
      )
    )
  )
  (princ)
)

(princ)
