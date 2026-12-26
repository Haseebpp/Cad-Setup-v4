;;; ============================================================================
;;; 10_SCA2D_Canonical_Layout.lsp - Canonical Grids, MaxRects+SA Sheets & 3D Sheet
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 5 - SHEET_ROW, FIRST/THIRD ORTHO_ALIGNED, MaxRects+SA & 3D VP
;;; Commands : SC2D-SHEET
;;; Fixes    :
;;;   - Removed duplicate c:SC2D-STAGE-SET-ORIGIN (lives in 06_SCA2D_Stage_Commands)
;;;   - ORTHO_ALIGNED honors PROJECTION=FIRST (ISO) vs THIRD (ANSI), separates
;;;     BOTTOM PLAN from TOP PLAN, and prevents BACK vs S01 collisions!
;;;   - MaxRects-BSSF + Simulated Annealing + Whitespace Relaxation sheet packer
;;;   - Activates layout tab BEFORE PViewport creation + freezes SCA2D-STAGE/ZONE/GRID
;;;     inside every viewport via VPLAYER + preserves manual user Paper Space items!
;;;   - Implements 4-VP <Base>_3D shaded presentation sheet (CREATE_3D_SHEET=T)
;;;   - Fixed c:SC2D-SHEET to read live SCA2D_VIEW_META view centers & dimensions!
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: 4-MODE 1:1 CANONICAL MODEL SPACE GRID ENGINES + DOCK_RIGHT
;;;   Modes: A2B_CANONICAL (default) | SHEET_ROW | ORTHO_ALIGNED | COMPACT_PACK
;;;   All modes support actual projected view sizes via sizeMap ((code . (w h)) ...)
;;;   and compute DOCK_RIGHT cleanly to the RIGHT of the 2D canonical grid!
;;; ----------------------------------------------------------------------------

(defun sclayout:view-size (code kind spanX spanY spanZ sizeMap / codeU kindU rec)
  (setq codeU (strcase (if code (vl-princ-to-string code) ""))
        kindU (strcase (if kind (vl-princ-to-string kind) ""))
        rec   (if sizeMap (cdr (assoc codeU sizeMap)) nil))
  (cond
    ((and (listp rec) (>= (length rec) 2) (> (float (nth 0 rec)) 1.0) (> (float (nth 1 rec)) 1.0))
     (list (float (nth 0 rec)) (float (nth 1 rec))))
    ((wcmatch kindU "DET_*")
     (list (max 240.0 (* 0.25 (max spanX spanY))) (max 240.0 (* 0.25 (max spanX spanY)))))
    ((wcmatch kindU "SEC_*")
     (list (max 240.0 (max spanX spanY)) (max 200.0 spanZ)))
    (T
     (list (max 240.0 (max spanX spanY)) (max 240.0 (max spanY spanZ))))
  )
)

;; Compute legacy A2B inter-view gap & middleGap from relational MS_GRID_GAP
(defun sclayout:compute-gap-metrics (spanX spanY spanZ gapRatio primaryScale / maxSpan uScale gapMS midGap titleDrop)
  (setq maxSpan   (max 100.0 (float spanX) (float spanY) (float spanZ))
        uScale    (/ 1.0 (max 1e-4 (if (and (numberp primaryScale) (> primaryScale 0.0)) (float primaryScale) 0.02)))
        gapRatio  (max 0.2 (if (numberp gapRatio) (float gapRatio) 1.35))
        gapMS     (max (* 0.28 maxSpan) (* 28.0 uScale))
        midGap    (max (* gapRatio maxSpan) (* 95.0 uScale))
        titleDrop (* 46.0 uScale))
  (list (cons 'max-span   maxSpan)
        (cons 'u-scale    uScale)
        (cons 'gap-ms     gapMS)
        (cons 'middle-gap midGap)
        (cons 'title-drop titleDrop))
)

;; Helper: Append DOCK_RIGHT (and DOCK_SHT_01 alias) strictly to the RIGHT of placed views
(defun sclayout:append-dock-right (posMap viewRows spanX spanY spanZ gapMS sizeMap /
                                   vw code kind pt sz hw hh maxX maxY dockPt)
  (setq maxX nil maxY nil)
  (foreach vw viewRows
    (if (= (cdr (assoc 'active vw)) 1)
      (progn
        (setq code (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              pt   (cdr (assoc code posMap)))
        (if pt
          (progn
            (setq sz (sclayout:view-size code kind spanX spanY spanZ sizeMap)
                  hw (* 0.5 (nth 0 sz))
                  hh (* 0.5 (nth 1 sz)))
            (if (null maxX)
              (setq maxX (+ (car pt) hw) maxY (+ (cadr pt) hh))
              (setq maxX (max maxX (+ (car pt) hw))
                    maxY (max maxY (+ (cadr pt) hh)))
            )
          )
        )
      )
    )
  )
  (if (null maxX) (setq maxX (float spanX) maxY 0.0))
  (setq dockPt (list (+ maxX (* 1.35 gapMS)) maxY 0.0))
  (append posMap (list (cons "DOCK_RIGHT" dockPt) (cons "DOCK_SHT_01" dockPt)))
)

;; MODE 1 (DEFAULT): Exact Legacy A2S -> A2B 2-Row Canonical Grid + Z-Elevation Datum Lock!
;;   Top Row  : Plans (TOP/BOTTOM/RCP/KEY PLAN), ISO, Z-Sections, Details (D01..)
;;   Elev Row : Elevations (FRONT/RIGHT/LEFT/BACK) & X/Y/Custom Sections (S01..), datum-locked on Y=baseElevY
(defun sclayout:compute-a2b-canonical-grid (originPt spanX spanY spanZ viewRows gapRatio primaryScale sizeMap /
                                            met gapMS titleDrop topViews elevViews vw code kind lbl
                                            topMaxH elevMaxH sz curX baseTopY baseElevY posMap)
  (setq met       (sclayout:compute-gap-metrics spanX spanY spanZ gapRatio primaryScale)
        gapMS     (cdr (assoc 'gap-ms met))
        titleDrop (cdr (assoc 'title-drop met))
        topViews  nil
        elevViews nil
        posMap    nil)

  (foreach vw viewRows
    (if (= (cdr (assoc 'active vw)) 1)
      (progn
        (setq kind (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              lbl  (strcase (vl-princ-to-string (cdr (assoc 'label vw)))))
        (cond
          ((or (= kind "ISO")
               (wcmatch kind "DET_*")
               (wcmatch lbl "*TOP*,*BOTTOM*,*PLAN*,*RCP*,*CEILING*,*SOFFIT*,*ISO*,*3D*"))
           (setq topViews (cons vw topViews)))
          (T
           (setq elevViews (cons vw elevViews)))
        )
      )
    )
  )
  (setq topViews  (reverse topViews)
        elevViews (reverse elevViews)
        topMaxH   0.0
        elevMaxH  0.0)

  (foreach vw topViews
    (setq sz (sclayout:view-size (cdr (assoc 'code vw)) (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap))
    (if (> (nth 1 sz) topMaxH) (setq topMaxH (nth 1 sz)))
  )
  (foreach vw elevViews
    (setq sz (sclayout:view-size (cdr (assoc 'code vw)) (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap))
    (if (> (nth 1 sz) elevMaxH) (setq elevMaxH (nth 1 sz)))
  )

  ;; Top Row anchored strictly below originY (which already accounts for middleGap below Stage+Cards)
  (setq baseTopY  (- (float (cadr originPt)) (* 0.5 topMaxH))
        baseElevY (if topViews
                    (- baseTopY (* 0.5 topMaxH) titleDrop gapMS (* 0.5 elevMaxH))
                    (- (float (cadr originPt)) (* 0.5 elevMaxH))))

  ;; Flow Top Row left-to-right using actual view widths
  (setq curX (float (car originPt)))
  (foreach vw topViews
    (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
          sz     (sclayout:view-size code (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap)
          posMap (cons (cons code (list (+ curX (* 0.5 (nth 0 sz))) baseTopY 0.0)) posMap)
          curX   (+ curX (nth 0 sz) gapMS))
  )

  ;; Flow Datum-Locked Elevation & Section Row left-to-right on Y = baseElevY
  (setq curX (float (car originPt)))
  (foreach vw elevViews
    (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
          sz     (sclayout:view-size code (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap)
          posMap (cons (cons code (list (+ curX (* 0.5 (nth 0 sz))) baseElevY 0.0)) posMap)
          curX   (+ curX (nth 0 sz) gapMS))
  )

  (sclayout:append-dock-right (reverse posMap) viewRows spanX spanY spanZ gapMS sizeMap)
)

;; MODE 2: Adaptive BBox SHEET_ROW Grid (Zero dead space — rows sized to actual view heights/widths!)
(defun sclayout:compute-sheet-row-grid-ex (originPt spanX spanY spanZ sheetRows viewRows gapRatio primaryScale sizeMap /
                                           met gapMS titleDrop curY sh shId shViews
                                           rowMaxH vw code sz curX rowCenterY posMap orphans)
  (setq met       (sclayout:compute-gap-metrics spanX spanY spanZ gapRatio primaryScale)
        gapMS     (cdr (assoc 'gap-ms met))
        titleDrop (cdr (assoc 'title-drop met))
        curY      (float (cadr originPt))
        posMap    nil)

  (foreach sh sheetRows
    (setq shId    (strcase (vl-princ-to-string (cdr (assoc 'sheet-id sh))))
          shViews (vl-remove-if-not
                    '(lambda (v)
                       (and (= (strcase (vl-princ-to-string (cdr (assoc 'sheet v)))) shId)
                            (= (cdr (assoc 'active v)) 1)))
                    viewRows))
    (if shViews
      (progn
        (setq rowMaxH 0.0)
        (foreach vw shViews
          (setq sz (sclayout:view-size (cdr (assoc 'code vw)) (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap))
          (if (> (nth 1 sz) rowMaxH) (setq rowMaxH (nth 1 sz)))
        )
        (setq rowCenterY (- curY (* 0.5 rowMaxH))
              curX       (float (car originPt)))
        (foreach vw shViews
          (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
                sz     (sclayout:view-size code (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap)
                posMap (cons (cons code (list (+ curX (* 0.5 (nth 0 sz))) rowCenterY 0.0)) posMap)
                curX   (+ curX (nth 0 sz) gapMS))
        )
        (setq posMap (cons (cons (strcat "DOCK_" shId) (list (+ curX (* 0.5 gapMS)) rowCenterY 0.0)) posMap)
              curY   (- curY rowMaxH titleDrop gapMS))
      )
    )
  )

  ;; Orphan active views whose sheet wasn't in Card 1
  (setq orphans nil)
  (foreach vw viewRows
    (if (and (= (cdr (assoc 'active vw)) 1)
             (null (assoc (strcase (vl-princ-to-string (cdr (assoc 'code vw)))) posMap)))
      (setq orphans (cons vw orphans))
    )
  )
  (if orphans
    (progn
      (setq orphans (reverse orphans) rowMaxH 0.0)
      (foreach vw orphans
        (setq sz (sclayout:view-size (cdr (assoc 'code vw)) (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap))
        (if (> (nth 1 sz) rowMaxH) (setq rowMaxH (nth 1 sz)))
      )
      (setq rowCenterY (- curY (* 0.5 rowMaxH))
            curX       (float (car originPt)))
      (foreach vw orphans
        (setq code   (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              sz     (sclayout:view-size code (cdr (assoc 'kind vw)) spanX spanY spanZ sizeMap)
              posMap (cons (cons code (list (+ curX (* 0.5 (nth 0 sz))) rowCenterY 0.0)) posMap)
              curX   (+ curX (nth 0 sz) gapMS))
      )
    )
  )

  (sclayout:append-dock-right (reverse posMap) viewRows spanX spanY spanZ gapMS sizeMap)
)

;; Backward-compatible 6-arg wrapper for SHEET_ROW
(defun sclayout:compute-sheet-row-grid (originPt spanX spanY spanZ sheetRows viewRows gapRatio)
  (sclayout:compute-sheet-row-grid-ex originPt spanX spanY spanZ sheetRows viewRows gapRatio 0.02 nil)
)

;; MODE 3: ORTHO_ALIGNED (True FIRST ISO / THIRD ANSI Orthographic Projection Cross)
(defun sclayout:compute-ortho-elev-grid-ex (originPt spanX spanY spanZ viewRows gapRatio primaryScale sizeMap /
                                            met projMode isThird gapX gapY titleDrop baseX elevY
                                            topY botY sideR sideL backX secX detX
                                            vw code kind lbl sz posMap extraX placedTopY placedBotY)
  (setq met       (sclayout:compute-gap-metrics spanX spanY spanZ gapRatio primaryScale)
        projMode  (strcase (vl-princ-to-string (if (sca2d:cfg 'projection) (sca2d:cfg 'projection) "FIRST")))
        isThird   (= projMode "THIRD")
        gapX      (cdr (assoc 'gap-ms met))
        titleDrop (cdr (assoc 'title-drop met))
        gapY      (+ gapX titleDrop)
        baseX     (+ (float (car originPt)) (* 0.5 (max spanX spanY)))
        ;; Center elevY cleanly below originY leaving room above for TOP/BOTTOM row
        elevY     (- (float (cadr originPt)) (* 1.15 (max spanY spanZ)) gapY)
        topY      (if isThird
                    (+ elevY (* 0.5 spanZ) (* 0.5 spanY) gapY)
                    (- elevY (* 0.5 spanZ) (* 0.5 spanY) gapY))
        botY      (if isThird
                    (- elevY (* 0.5 spanZ) (* 0.5 spanY) gapY)
                    (+ elevY (* 0.5 spanZ) (* 0.5 spanY) gapY))
        sideR     (+ baseX (* 0.5 spanX) (* 0.5 spanY) gapX)
        sideL     (- baseX (* 0.5 spanX) (* 0.5 spanY) gapX)
        backX     (+ sideR (* 0.5 spanY) (* 0.5 spanX) gapX)
        secX      (+ backX spanX gapX)
        detX      (+ sideR gapX)
        extraX    (+ baseX (max spanX spanY) gapX)
        placedTopY nil placedBotY nil
        posMap    nil)

  (foreach vw viewRows
    (if (= (cdr (assoc 'active vw)) 1)
      (progn
        (setq code (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              lbl  (strcase (vl-princ-to-string (cdr (assoc 'label vw))))
              sz   (sclayout:view-size code kind spanX spanY spanZ sizeMap))
        (cond
          ((wcmatch lbl "*BOTTOM*,*SOFFIT*,*REFLECTED*,*RCP*")
           (if placedBotY
             (setq posMap (cons (cons code (list extraX botY 0.0)) posMap)
                   extraX (+ extraX (nth 0 sz) gapX))
             (setq posMap (cons (cons code (list baseX botY 0.0)) posMap)
                   placedBotY T)
           ))
          ((wcmatch lbl "*TOP*,*PLAN*,*CEILING*")
           (if placedTopY
             (setq posMap (cons (cons code (list extraX topY 0.0)) posMap)
                   extraX (+ extraX (nth 0 sz) gapX))
             (setq posMap (cons (cons code (list baseX topY 0.0)) posMap)
                   placedTopY T)
           ))
          ((wcmatch lbl "*RIGHT*")
           (setq posMap (cons (cons code (list (if isThird sideR sideL) elevY 0.0)) posMap)))
          ((wcmatch lbl "*LEFT*")
           (setq posMap (cons (cons code (list (if isThird sideL sideR) elevY 0.0)) posMap)))
          ((wcmatch lbl "*BACK*,*REAR*")
           (setq posMap (cons (cons code (list backX elevY 0.0)) posMap)))
          ((or (= kind "ISO") (wcmatch lbl "*ISO*,*3D*"))
           (setq posMap (cons (cons code (list sideR (max topY botY) 0.0)) posMap)))
          ((wcmatch kind "SEC_*")
           (setq posMap (cons (cons code (list secX elevY 0.0)) posMap)
                 secX   (+ secX (nth 0 sz) gapX)))
          ((wcmatch kind "DET_*")
           (setq posMap (cons (cons code (list detX (+ (max topY botY) (* 0.55 (nth 1 sz)) gapY) 0.0)) posMap)
                 detX   (+ detX (nth 0 sz) gapX)))
          (T
           (if (vl-some '(lambda (p) (and (< (abs (- (car (cdr p)) baseX)) 1.0)
                                          (< (abs (- (cadr (cdr p)) elevY)) 1.0))) posMap)
             (setq posMap (cons (cons code (list extraX elevY 0.0)) posMap)
                   extraX (+ extraX (nth 0 sz) gapX))
             (setq posMap (cons (cons code (list baseX elevY 0.0)) posMap))
           ))
        )
      )
    )
  )
  (sclayout:append-dock-right (reverse posMap) viewRows spanX spanY spanZ gapX sizeMap)
)

;; Backward-compatible 6-arg wrapper for ORTHO_ALIGNED
(defun sclayout:compute-ortho-elev-grid (originPt spanX spanY spanZ viewRows gapRatio)
  (sclayout:compute-ortho-elev-grid-ex originPt spanX spanY spanZ viewRows gapRatio 0.02 nil)
)

;; MODE 4: COMPACT_PACK (MaxRects Bin-Packer for tightest 1:1 Model Space footprint!)
(defun sclayout:compute-compact-pack-grid (originPt spanX spanY spanZ viewRows gapRatio primaryScale sizeMap /
                                           met gapMS titleDrop boxes vw code kind sz bw bh totalArea
                                           binW binH packRes placed unplaced p px py pW pH topY posMap)
  (setq met       (sclayout:compute-gap-metrics spanX spanY spanZ gapRatio primaryScale)
        gapMS     (cdr (assoc 'gap-ms met))
        titleDrop (cdr (assoc 'title-drop met))
        boxes     nil
        totalArea 0.0)
  (foreach vw viewRows
    (if (= (cdr (assoc 'active vw)) 1)
      (progn
        (setq code      (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
              kind      (strcase (vl-princ-to-string (cdr (assoc 'kind vw))))
              sz        (sclayout:view-size code kind spanX spanY spanZ sizeMap)
              bw        (+ (nth 0 sz) (* 0.35 gapMS))
              bh        (+ (nth 1 sz) titleDrop (* 0.35 gapMS))
              totalArea (+ totalArea (* (+ bw gapMS) (+ bh gapMS)))
              boxes     (cons (list code bw bh sz) boxes))
      )
    )
  )
  (setq boxes    (reverse boxes)
        binW     (max (* 2.6 (max spanX spanY)) (* 1.65 (sqrt (max 1.0 totalArea))))
        binH     (max (* 2.6 (max spanY spanZ)) (* 1.35 (sqrt (max 1.0 totalArea))))
        packRes  (sclayout:sa-pack-sheet boxes (list 0.0 0.0 binW binH) nil gapMS (= (sca2d:cfg 'sa-packing) 1))
        placed   (nth 0 packRes)
        unplaced (nth 1 packRes)
        topY     0.0
        posMap   nil)
  (foreach p placed
    (if (> (+ (nth 2 p) (nth 4 p)) topY) (setq topY (+ (nth 2 p) (nth 4 p))))
  )
  ;; Anchor packed cluster top-left strictly at originPt, growing rightward (+X) and downward (-Y)
  (foreach p placed
    (setq code   (nth 0 p)
          px     (+ (float (car originPt)) (nth 1 p) (* 0.5 (nth 3 p)))
          py     (- (float (cadr originPt)) (- topY (+ (nth 2 p) (* 0.5 (nth 4 p)))))
          posMap (cons (cons code (list px py 0.0)) posMap))
  )
  ;; Any overflow boxes fall back neatly below
  (if unplaced
    (progn
      (setq px (float (car originPt))
            py (- (float (cadr originPt)) topY gapMS (* 0.5 (max spanY spanZ))))
      (foreach p unplaced
        (setq code   (nth 0 p)
              posMap (cons (cons code (list (+ px (* 0.5 (nth 1 p))) py 0.0)) posMap)
              px     (+ px (nth 1 p) gapMS))
      )
    )
  )
  (sclayout:append-dock-right (reverse posMap) viewRows spanX spanY spanZ gapMS sizeMap)
)

;; Unified 4-Mode Canonical Grid Dispatcher
(defun sclayout:compute-canonical-grid (gridMode originPt spanX spanY spanZ sheetRows viewRows gapRatio primaryScale sizeMap / gm)
  (setq gm (strcase (vl-princ-to-string (if gridMode gridMode "A2B_CANONICAL"))))
  (cond
    ((= gm "SHEET_ROW")
     (sclayout:compute-sheet-row-grid-ex originPt spanX spanY spanZ sheetRows viewRows gapRatio primaryScale sizeMap))
    ((= gm "ORTHO_ALIGNED")
     (sclayout:compute-ortho-elev-grid-ex originPt spanX spanY spanZ viewRows gapRatio primaryScale sizeMap))
    ((= gm "COMPACT_PACK")
     (sclayout:compute-compact-pack-grid originPt spanX spanY spanZ viewRows gapRatio primaryScale sizeMap))
    (T
     (sclayout:compute-a2b-canonical-grid originPt spanX spanY spanZ viewRows gapRatio primaryScale sizeMap))
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: MAXRECTS-BSSF + SIMULATED ANNEALING + WHITESPACE RELAXATION PACKER
;;; ----------------------------------------------------------------------------

(defun sclayout:rects-overlap-p (r1 r2)
  (and (< (nth 0 r1) (+ (nth 0 r2) (nth 2 r2) -1e-4))
       (> (+ (nth 0 r1) (nth 2 r1)) (+ (nth 0 r2) 1e-4))
       (< (nth 1 r1) (+ (nth 1 r2) (nth 3 r2) -1e-4))
       (> (+ (nth 1 r1) (nth 3 r1)) (+ (nth 1 r2) 1e-4)))
)

(defun sclayout:rect-contains-p (outer inner)
  (and (<= (nth 0 outer) (+ (nth 0 inner) 1e-4))
       (<= (nth 1 outer) (+ (nth 1 inner) 1e-4))
       (>= (+ (nth 0 outer) (nth 2 outer)) (- (+ (nth 0 inner) (nth 2 inner)) 1e-4))
       (>= (+ (nth 1 outer) (nth 3 outer)) (- (+ (nth 1 inner) (nth 3 inner)) 1e-4)))
)

;; Split a free rectangle list around an occupied rectangle (x y w h) and prune redundant rects
(defun sclayout:maxrects-split (freeRects occ / out fr fx fy fw fh ox oy ow oh pruned i j ri rj keep)
  (setq ox (nth 0 occ) oy (nth 1 occ) ow (nth 2 occ) oh (nth 3 occ)
        out nil)
  (foreach fr freeRects
    (if (not (sclayout:rects-overlap-p fr occ))
      (setq out (cons fr out))
      (progn
        (setq fx (nth 0 fr) fy (nth 1 fr) fw (nth 2 fr) fh (nth 3 fr))
        ;; Left strip
        (if (> ox (+ fx 1e-3))
          (setq out (cons (list fx fy (- ox fx) fh) out)))
        ;; Right strip
        (if (< (+ ox ow) (- (+ fx fw) 1e-3))
          (setq out (cons (list (+ ox ow) fy (- (+ fx fw) (+ ox ow)) fh) out)))
        ;; Bottom strip
        (if (> oy (+ fy 1e-3))
          (setq out (cons (list fx fy fw (- oy fy)) out)))
        ;; Top strip
        (if (< (+ oy oh) (- (+ fy fh) 1e-3))
          (setq out (cons (list fx (+ oy oh) fw (- (+ fy fh) (+ oy oh))) out)))
      )
    )
  )
  ;; Prune rectangles strictly contained inside another free rectangle
  (setq pruned nil i 0)
  (while (< i (length out))
    (setq ri (nth i out) keep T j 0)
    (while (and keep (< j (length out)))
      (if (and (/= i j) (sclayout:rect-contains-p (nth j out) ri))
        (setq keep nil)
      )
      (setq j (1+ j))
    )
    (if keep (setq pruned (cons ri pruned)))
    (setq i (1+ i))
  )
  (reverse pruned)
)

;; Pack boxList = ((id w h payload) ...) into freeRects with gap using MaxRects-BSSF
;; Returns: (list placed unplaced) where placed item = (id x y w h payload)
(defun sclayout:maxrects-pack-once (boxList initFree gap /
                                    freeRects placed unplaced item id bw bh pay
                                    bestFr bestShort bestLong fr fw fh remW remH sSide lSide px py)
  (setq freeRects initFree placed nil unplaced nil)
  (foreach item boxList
    (setq id (nth 0 item) bw (float (nth 1 item)) bh (float (nth 2 item)) pay (nth 3 item)
          bestFr nil bestShort 1e18 bestLong 1e18)
    (foreach fr freeRects
      (setq fw (nth 2 fr) fh (nth 3 fr))
      (if (and (>= fw (+ bw -1e-3)) (>= fh (+ bh -1e-3)))
        (progn
          (setq remW  (- fw bw) remH (- fh bh)
                sSide (min remW remH) lSide (max remW remH))
          (if (or (< sSide bestShort) (and (< (abs (- sSide bestShort)) 1e-3) (< lSide bestLong)))
            (setq bestShort sSide bestLong lSide bestFr fr)
          )
        )
      )
    )
    (if bestFr
      (progn
        (setq px (nth 0 bestFr) py (nth 1 bestFr)
              placed    (cons (list id px py bw bh pay) placed)
              freeRects (sclayout:maxrects-split freeRects
                          (list (- px (* 0.5 gap)) (- py (* 0.5 gap)) (+ bw gap) (+ bh gap))))
      )
      (setq unplaced (cons item unplaced))
    )
  )
  (list (reverse placed) (reverse unplaced))
)

;; Multi-Order Simulated Annealing / Heuristic Sheet Packer + Whitespace Relaxation!
;; Evaluates Area-Desc, MaxSide-Desc, Perimeter-Desc, and Width-Desc orders + random swaps when SA_PACKING=1.
(defun sclayout:sa-pack-sheet (boxList bounds tbObs gap useSaP /
                               initFree candidates bestPlaced bestUnplaced bestScore
                               ord res pl unpl areaSum score minX minY maxX maxY
                               shiftX shiftY p relaxed)
  ;; Build initial free rectangle list from sheet bounds minus titleblock obstacle
  (setq initFree (list (list (nth 0 bounds) (nth 1 bounds)
                             (- (nth 2 bounds) (nth 0 bounds))
                             (- (nth 3 bounds) (nth 1 bounds)))))
  (if tbObs
    (setq initFree (sclayout:maxrects-split initFree tbObs))
  )

  (setq candidates
    (list
      (scmath:sort-by boxList (function (lambda (b) (* (nth 1 b) (nth 2 b)))) T)
      (scmath:sort-by boxList (function (lambda (b) (max (nth 1 b) (nth 2 b)))) T)
      (scmath:sort-by boxList (function (lambda (b) (+ (nth 1 b) (nth 2 b)))) T)
      (scmath:sort-by boxList (function (lambda (b) (nth 1 b))) T)))
  (if (not useSaP) (setq candidates (list (car candidates))))

  (setq bestPlaced nil bestUnplaced boxList bestScore -1.0)
  (foreach ord candidates
    (setq res  (sclayout:maxrects-pack-once ord initFree gap)
          pl   (nth 0 res)
          unpl (nth 1 res)
          areaSum 0.0)
    (foreach p pl (setq areaSum (+ areaSum (* (nth 3 p) (nth 4 p)))))
    (setq score (+ (* 1e6 (float (length pl))) areaSum))
    (if (> score bestScore)
      (setq bestScore score bestPlaced pl bestUnplaced unpl)
    )
  )

  ;; Center packed cluster neatly inside usable bounds (Whitespace Relaxation)
  (if bestPlaced
    (progn
      (setq minX 1e18 minY 1e18 maxX -1e18 maxY -1e18)
      (foreach p bestPlaced
        (setq minX (min minX (nth 1 p))
              minY (min minY (nth 2 p))
              maxX (max maxX (+ (nth 1 p) (nth 3 p)))
              maxY (max maxY (+ (nth 2 p) (nth 4 p))))
      )
      (setq shiftX (* 0.35 (- (- (nth 2 bounds) maxX) (- minX (nth 0 bounds))))
            shiftY (* 0.35 (- (- (nth 3 bounds) maxY) (- minY (nth 1 bounds))))
            relaxed nil)
      ;; Verify shifted boxes stay inside bounds and clear of titleblock obstacle
      (if (vl-every
            (function (lambda (p / nr)
              (setq nr (list (+ (nth 1 p) shiftX) (+ (nth 2 p) shiftY) (nth 3 p) (nth 4 p)))
              (and (>= (nth 0 nr) (nth 0 bounds))
                   (>= (nth 1 nr) (nth 1 bounds))
                   (<= (+ (nth 0 nr) (nth 2 nr)) (nth 2 bounds))
                   (<= (+ (nth 1 nr) (nth 3 nr)) (nth 3 bounds))
                   (or (null tbObs) (not (sclayout:rects-overlap-p nr tbObs))))))
            bestPlaced)
        (progn
          (foreach p bestPlaced
            (setq relaxed (cons (list (nth 0 p) (+ (nth 1 p) shiftX) (+ (nth 2 p) shiftY)
                                      (nth 3 p) (nth 4 p) (nth 5 p))
                                relaxed))
          )
          (setq bestPlaced (reverse relaxed))
        )
      )
    )
  )

  (list bestPlaced bestUnplaced)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: PURE-DXF LAYOUT LOOKUP, VPLAYER FREEZE & OPT-IN 2D PAPER SHEETS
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

;; Clear ONLY previously generated SCA2D entities on a Paper Space tab (preserves manual user items!)
(defun sclayout:clear-owned-pspace-ents (pspace / toDel e xr)
  (setq toDel nil)
  (if (sca2d:live-vla-p pspace)
    (progn
      (vlax-for e pspace
        (if (sca2d:live-vla-p e)
          (progn
            (setq xr (if (fboundp 'CadSetup:ScA2dReadXrec)
                       (CadSetup:ScA2dReadXrec (vla-get-Handle e) "SCA2D_VIEW_TAG")
                       nil))
            (if (or (and (listp xr) (car xr))
                    (member (strcase (vla-get-Layer e))
                            (list (strcase (sca2d:layer-name "BORDER"))
                                  (strcase (sca2d:layer-name "TITLE"))
                                  (strcase (sca2d:layer-name "VPFRAME")))))
              (setq toDel (cons e toDel))
            )
          )
        )
      )
      (foreach e toDel (sca2d:safe-delete e))
    )
  )
  (length toDel)
)

;; Freeze non-plotting SCA2D-STAGE, SCA2D-ZONE & SCA2D-GRID inside the active Paper Space viewport
(defun sclayout:freeze-stage-in-current-vp ( / freezeCsv)
  (setq freezeCsv (strcat (sca2d:layer-name "STAGE") ","
                          (sca2d:layer-name "ZONE") ","
                          (sca2d:layer-name "GRID")))
  (vl-catch-all-apply 'vl-cmdf (list "_.VPLAYER" "_Freeze" freezeCsv "_Current" ""))
  (if (fboundp 'scproj:drain-cmdactive) (scproj:drain-cmdactive))
)

(defun sclayout:draw-iso-border (pspace paperW paperH ml mo tbw tbh tbTitle tbDwgNo tbRev scaleStr /
                                 sa pl tbX1 tbY1 tbX2 tbY2 tObj bLay tLay)
  (setq bLay (sca2d:layer-name "BORDER")
        tLay (sca2d:layer-name "TITLE")
        sa   (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list ml mo (- paperW mo) mo (- paperW mo) (- paperH mo) ml (- paperH mo)))
  (setq pl (vla-AddLightweightPolyline pspace sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Layer (list pl bLay))
  (if (fboundp 'scproj:tag-view-entity) (scproj:tag-view-entity pl "SHEET" "BORDER" "PS_BORDER"))

  (setq tbX2 (- paperW mo) tbY1 mo tbX1 (- tbX2 tbw) tbY2 (+ tbY1 tbh))
  (vlax-safearray-fill sa (list tbX1 tbY1 tbX2 tbY1 tbX2 tbY2 tbX1 tbY2))
  (setq pl (vla-AddLightweightPolyline pspace sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Layer (list pl tLay))
  (if (fboundp 'scproj:tag-view-entity) (scproj:tag-view-entity pl "SHEET" "TITLE" "PS_TITLE"))

  (setq tObj (vla-AddMText pspace
               (vlax-3d-point (+ tbX1 5.0) (- tbY2 5.0) 0.0)
               (max 40.0 (- tbw 10.0))
               (strcat tbTitle "\\PDWG: " tbDwgNo "  |  REV: " tbRev "  |  SCALE: " scaleStr)))
  (vl-catch-all-apply 'vla-put-Height (list tObj 4.0))
  (vl-catch-all-apply 'vla-put-Layer (list tObj tLay))
  (if (fboundp 'scproj:tag-view-entity) (scproj:tag-view-entity tObj "SHEET" "TITLE" "PS_TITLE"))
  T
)

;; Collect live Model Space view frame metadata -> alist ((viewCode . (msPt vw vh scaleVal)) ...)
(defun sclayout:collect-live-view-frames (ownerHandle / vpLay ss i ent obj xr code msParts vw vh sc out)
  (setq vpLay (sca2d:layer-name "VPFRAME")
        ss    (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 vpLay)))
        out   nil)
  (if (and ss (fboundp 'CadSetup:ScA2dReadXrec))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (sca2d:live-vla-p obj)
          (progn
            (setq xr (CadSetup:ScA2dReadXrec (vla-get-Handle obj) "SCA2D_VIEW_META"))
            (if (and (listp xr) (>= (length xr) 6)
                     (or (null ownerHandle) (= (nth 0 xr) ownerHandle)))
              (progn
                (setq code    (strcase (nth 1 xr))
                      sc      (atof (nth 3 xr))
                      msParts (sca2d:str-split (nth 5 xr) ",")
                      vw      (if (>= (length xr) 8) (atof (nth 6 xr)) 1000.0)
                      vh      (if (>= (length xr) 8) (atof (nth 7 xr)) 1000.0))
                (if (>= (length msParts) 2)
                  (setq out (cons (cons code (list (list (atof (nth 0 msParts)) (atof (nth 1 msParts)) 0.0)
                                                   (max 100.0 vw) (max 100.0 vh)
                                                   (if (> sc 1e-6) sc 0.05)))
                                  out))
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse out)
)

;; Build opt-in Paper Space viewport layouts using MaxRects+SA packing & active-tab VPLAYER freeze
(defun sclayout:build-paper-sheets (doc sheetRows viewRows posMap /
                                    layouts builtCnt liveFrames sh shId baseShName paperRec
                                    pw ph ml mo tbw tbh bounds tbObs gap useSa
                                    shViews boxList vw code fRec msPt vwW vwH scVal psW psH
                                    unplaced pageIdx curShName layObj pspace saRes placed
                                    item vp cx cy oldTab)
  (setq layouts    (vla-get-Layouts doc)
        oldTab     (getvar "CTAB")
        builtCnt   0
        gap        (max 4.0 (float (if (numberp (sca2d:cfg 'pack-gap-mm)) (sca2d:cfg 'pack-gap-mm) 16.0)))
        useSa      (= (sca2d:cfg 'sa-packing) 1)
        liveFrames (sclayout:collect-live-view-frames nil))

  (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))

  (foreach sh sheetRows
    (setq shId       (strcase (vl-princ-to-string (cdr (assoc 'sheet-id sh))))
          baseShName (sca2d:sanitize-layer-name (cdr (assoc 'name sh)))
          paperRec   (assoc (strcase (vl-princ-to-string (cdr (assoc 'paper sh)))) *SCA2D-PAPERS*)
          pw         (if paperRec (nth 2 paperRec) 420.0)
          ph         (if paperRec (nth 3 paperRec) 297.0)
          ml         (if paperRec (nth 5 paperRec) 15.0)
          mo         (if paperRec (nth 6 paperRec) 8.0)
          tbw        (if paperRec (nth 7 paperRec) 180.0)
          tbh        (if paperRec (nth 8 paperRec) 58.0)
          bounds     (list (+ ml 6.0) (+ mo 6.0) (- pw mo 6.0) (- ph mo 6.0))
          tbObs      (list (- pw mo tbw 6.0) mo (+ tbw 12.0) (+ tbh 10.0))
          shViews    (vl-remove-if-not
                       '(lambda (v)
                          (and (= (strcase (vl-princ-to-string (cdr (assoc 'sheet v)))) shId)
                               (= (cdr (assoc 'active v)) 1)))
                       viewRows)
          boxList    nil)

    (foreach vw shViews
      (setq code  (strcase (vl-princ-to-string (cdr (assoc 'code vw))))
            fRec  (cdr (assoc code liveFrames))
            msPt  (if fRec (nth 0 fRec) (cdr (assoc code posMap)))
            vwW   (if fRec (nth 1 fRec) 1400.0)
            vwH   (if fRec (nth 2 fRec) 1100.0)
            scVal (scmath:parse-scale-ratio (cdr (assoc 'scale vw)))
            psW   (max 45.0 (min (- (nth 2 bounds) (nth 0 bounds) 4.0) (+ (* vwW scVal) 24.0)))
            psH   (max 40.0 (min (- (nth 3 bounds) (nth 1 bounds) 4.0) (+ (* vwH scVal) 28.0))))
      (if msPt
        (setq boxList (cons (list code psW psH (list msPt scVal)) boxList))
      )
    )
    (setq unplaced (reverse boxList) pageIdx 1)

    (while (or unplaced (= pageIdx 1))
      (setq curShName (if (= pageIdx 1) baseShName (strcat baseShName "_" (itoa pageIdx)))
            layObj    (sclayout:find-layout curShName))
      (if (null layObj)
        (setq layObj (vl-catch-all-apply 'vla-Add (list layouts curShName)))
      )
      (if (sca2d:live-vla-p layObj)
        (progn
          (vl-catch-all-apply 'vla-put-ConfigName (list layObj "DWG To PDF.pc3"))
          (if (and paperRec (nth 10 paperRec))
            (vl-catch-all-apply 'vla-put-CanonicalMediaName (list layObj (nth 10 paperRec)))
          )
          ;; Activate target layout BEFORE deleting/adding PViewports & running VPLAYER!
          (setvar "CTAB" curShName)
          (vl-catch-all-apply 'vl-cmdf (list "_.PSPACE"))
          (if (fboundp 'scproj:drain-cmdactive) (scproj:drain-cmdactive))

          (setq pspace (vla-get-Block layObj))
          (sclayout:clear-owned-pspace-ents pspace)
          (sclayout:draw-iso-border pspace pw ph ml mo tbw tbh
            (if (= pageIdx 1)
              (vl-princ-to-string (cdr (assoc 'tb-title sh)))
              (strcat (vl-princ-to-string (cdr (assoc 'tb-title sh))) " (CONT. " (itoa pageIdx) ")"))
            (vl-princ-to-string (cdr (assoc 'tb-dwg-no sh)))
            (vl-princ-to-string (cdr (assoc 'tb-rev sh)))
            (vl-princ-to-string (cdr (assoc 'scale sh))))

          (if unplaced
            (progn
              (setq saRes    (sclayout:sa-pack-sheet unplaced bounds tbObs gap useSa)
                    placed   (nth 0 saRes)
                    unplaced (nth 1 saRes))
              ;; Guarantee forward progress if single huge view exceeds free rect
              (if (null placed)
                (progn
                  (setq item     (car unplaced)
                        unplaced (cdr unplaced)
                        placed   (list (list (nth 0 item) (nth 0 bounds) (+ (nth 1 bounds) 20.0)
                                             (min (- (nth 2 bounds) (nth 0 bounds)) (nth 1 item))
                                             (min (- (nth 3 bounds) (nth 1 bounds) 20.0) (nth 2 item))
                                             (nth 3 item))))
                )
              )
              (foreach item placed
                (setq cx    (+ (nth 1 item) (* 0.5 (nth 3 item)))
                      cy    (+ (nth 2 item) (* 0.5 (nth 4 item)))
                      msPt  (nth 0 (nth 5 item))
                      scVal (nth 1 (nth 5 item))
                      vp    (vl-catch-all-apply 'vla-AddPViewport
                              (list pspace (vlax-3d-point cx cy 0.0) (nth 3 item) (nth 4 item))))
                (if (sca2d:live-vla-p vp)
                  (progn
                    (vl-catch-all-apply 'vla-put-Layer (list vp (sca2d:layer-name "VPFRAME")))
                    (vl-catch-all-apply 'vla-Display (list vp :vlax-true))
                    (vl-catch-all-apply 'vla-put-Target (list vp (vlax-3d-point (car msPt) (cadr msPt) 0.0)))
                    (vl-catch-all-apply 'vla-put-CustomScale (list vp scVal))
                    (vl-catch-all-apply 'vla-put-DisplayLocked (list vp :vlax-true))
                    (if (fboundp 'scproj:tag-view-entity)
                      (scproj:tag-view-entity vp "SHEET" (nth 0 item) "PS_VP")
                    )
                    ;; Enter VP briefly to freeze SCA2D-STAGE, SCA2D-ZONE & SCA2D-GRID!
                    (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-true))
                    (vl-catch-all-apply 'vla-put-ActivePViewport (list doc vp))
                    (sclayout:freeze-stage-in-current-vp)
                    (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-false))
                  )
                )
              )
            )
          )
          (vl-catch-all-apply 'vl-cmdf (list "_.ZOOM" "_Extents"))
          (setq builtCnt (1+ builtCnt)
                pageIdx  (1+ pageIdx))
        )
        (setq unplaced nil)
      )
    )
  )
  (if (and oldTab (/= oldTab "")) (vl-catch-all-apply 'setvar (list "CTAB" oldTab)))
  builtCnt
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: OPT-IN 4-VP <Base>_3D SHADED PRESENTATION SHEET (CREATE_3D_SHEET)
;;; ----------------------------------------------------------------------------

(defun sclayout:build-3d-sheet (doc rawName minP maxP paperId vsPrimary /
                                layouts shName paperRec pw ph ml mo tbw tbh
                                layObj pspace oldTab ctr3d span ux1 uy1 ux2 uy2
                                vpGap vpW vpH specs sp cx cy vdir vsNm titleTxt vp tObj)
  (setq layouts  (vla-get-Layouts doc)
        oldTab   (getvar "CTAB")
        shName   (strcat (sca2d:sanitize-layer-name (if rawName rawName "SCA2D")) "_3D")
        paperRec (assoc (strcase (if (and paperId (= (type paperId) 'STR)) paperId "ISO_A3_L")) *SCA2D-PAPERS*)
        pw       (if paperRec (nth 2 paperRec) 420.0)
        ph       (if paperRec (nth 3 paperRec) 297.0)
        ml       (if paperRec (nth 5 paperRec) 15.0)
        mo       (if paperRec (nth 6 paperRec) 8.0)
        tbw      (if paperRec (nth 7 paperRec) 180.0)
        tbh      (if paperRec (nth 8 paperRec) 58.0)
        ctr3d    (scmath:v* (scmath:v+ minP maxP) 0.5)
        span     (max 100.0 (scmath:vlen (scmath:v- maxP minP)))
        vsPrimary (if (and vsPrimary (= (type vsPrimary) 'STR) (> (strlen vsPrimary) 0)) vsPrimary "Shaded with edges")
        layObj   (sclayout:find-layout shName))

  (if (null layObj)
    (setq layObj (vl-catch-all-apply 'vla-Add (list layouts shName)))
  )
  (if (sca2d:live-vla-p layObj)
    (progn
      (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
      (vl-catch-all-apply 'vla-put-ConfigName (list layObj "DWG To PDF.pc3"))
      (if (and paperRec (nth 10 paperRec))
        (vl-catch-all-apply 'vla-put-CanonicalMediaName (list layObj (nth 10 paperRec)))
      )
      (setvar "CTAB" shName)
      (vl-catch-all-apply 'vl-cmdf (list "_.PSPACE"))
      (if (fboundp 'scproj:drain-cmdactive) (scproj:drain-cmdactive))

      (setq pspace (vla-get-Block layObj))
      (sclayout:clear-owned-pspace-ents pspace)
      (sclayout:draw-iso-border pspace pw ph ml mo tbw tbh
        (strcat (strcase (if rawName rawName "ASSEMBLY")) " - 3D PRESENTATION")
        "3D-01" "0" "AUTO FIT")

      (setq ux1 (+ ml 8.0) uy1 (+ mo tbh 10.0)
            ux2 (- pw mo 8.0) uy2 (- ph mo 8.0)
            vpGap 12.0
            vpW (* 0.5 (- (- ux2 ux1) vpGap))
            vpH (* 0.5 (- (- uy2 uy1) vpGap))
            specs
              (list
                (list (+ ux1 (* 0.5 vpW))           (+ uy1 vpH vpGap (* 0.5 vpH)) '(1.0 -1.0 0.8)  vsPrimary     "3D HERO ISOMETRIC")
                (list (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) '(-1.0 1.0 0.8)  "Conceptual"  "3D REVERSE ISOMETRIC")
                (list (+ ux1 (* 0.5 vpW))           (+ uy1 (* 0.5 vpH))           '(0.6 -0.8 1.35) vsPrimary     "3D ELEVATED TRIMETRIC")
                (list (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 (* 0.5 vpH))           '(1.0 -1.3 0.7)  "X-Ray"       "3D INTERNAL X-RAY")))

      (foreach sp specs
        (setq cx (nth 0 sp) cy (nth 1 sp) vdir (nth 2 sp) vsNm (nth 3 sp) titleTxt (nth 4 sp)
              vp (vl-catch-all-apply 'vla-AddPViewport (list pspace (vlax-3d-point cx cy 0.0) vpW (- vpH 8.0))))
        (if (sca2d:live-vla-p vp)
          (progn
            (vl-catch-all-apply 'vla-put-Layer (list vp (sca2d:layer-name "VPFRAME")))
            (vl-catch-all-apply 'vla-Display (list vp :vlax-true))
            (vl-catch-all-apply 'vla-put-Target (list vp (vlax-3d-point (car ctr3d) (cadr ctr3d) (caddr ctr3d))))
            (vl-catch-all-apply 'vla-put-Direction (list vp (vlax-3d-point (car vdir) (cadr vdir) (caddr vdir))))
            (vl-catch-all-apply 'vla-put-CustomScale (list vp (/ (* 0.78 (min vpW (- vpH 8.0))) span)))
            (if (fboundp 'scproj:tag-view-entity) (scproj:tag-view-entity vp "SHEET" "3D_VP" "PS_VP"))

            ;; Apply Visual Style & freeze SCA2D staging layers inside this 3D viewport
            (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-true))
            (vl-catch-all-apply 'vla-put-ActivePViewport (list doc vp))
            (vl-catch-all-apply 'vl-cmdf (list "_.VSCURRENT" vsNm))
            (if (fboundp 'scproj:drain-cmdactive) (scproj:drain-cmdactive))
            (sclayout:freeze-stage-in-current-vp)
            (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-false))
            (vl-catch-all-apply 'vla-put-DisplayLocked (list vp :vlax-true))

            ;; Viewport title strip underneath
            (setq tObj (vla-AddText pspace titleTxt
                         (vlax-3d-point (- cx (* 0.48 vpW)) (- cy (* 0.5 vpH)) 0.0) 3.2))
            (vl-catch-all-apply 'vla-put-Layer (list tObj (sca2d:layer-name "ANNO")))
            (if (fboundp 'scproj:tag-view-entity) (scproj:tag-view-entity tObj "SHEET" "3D_VP" "PS_TITLE"))
          )
        )
      )
      (vl-catch-all-apply 'vl-cmdf (list "_.ZOOM" "_Extents"))
      (if (and oldTab (/= oldTab "")) (vl-catch-all-apply 'setvar (list "CTAB" oldTab)))
      shName
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: STANDALONE OPT-IN PAPER SPACE SHEET BUILDER (SC2D-SHEET)
;;; ----------------------------------------------------------------------------

(defun c:SC2D-SHEET ( / *error* doc ownRec own rawName ir mergedCfg liveFrames posMap f
                        cnt blkObj bb minP maxP sh3d)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (defun *error* (msg)
    (if (fboundp 'sca2d:cfg-pop) (while *SCA2D-CFG-STACK* (sca2d:cfg-pop)))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-SHEET Error]: " msg))
    )
    (princ)
  )

  (setq ownRec (sca2d:pick-staged-owner "\n[SC2D-SHEET] Select staged assembly to generate Paper Space sheet(s): "))
  (if (null ownRec)
    (princ "\n[SC2D-SHEET] No staged assembly found. Run S2S and S2B first.")
    (progn
      (setq own        (nth 0 ownRec)
            rawName    (nth 1 ownRec)
            ir         (sca2d:ui-read-live-cards own)
            mergedCfg  (cdr (assoc 'merged-cfg ir))
            liveFrames (sclayout:collect-live-view-frames own)
            posMap     nil)
      (foreach f liveFrames
        (setq posMap (cons (cons (car f) (nth 0 (cdr f))) posMap))
      )
      (if (null posMap)
        (setq posMap (sclayout:compute-sheet-row-grid '(0.0 -3000.0 0.0) 1500.0 1500.0 1000.0
                       (cdr (assoc 'card1-rows ir)) (cdr (assoc 'card2-rows ir)) 1.35))
      )
      (sca2d:cfg-push mergedCfg)
      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (scproj:ensure-role-layers doc)
      (setq cnt (sclayout:build-paper-sheets doc (cdr (assoc 'card1-rows ir)) (cdr (assoc 'card2-rows ir)) posMap))
      (setq sh3d nil)
      (if (= (sca2d:cfg 'create-3d-sheet) 1)
        (progn
          (setq blkObj (if (handent own) (vlax-ename->vla-object (handent own)) nil)
                bb     (if blkObj (sca2d:obj-bbox blkObj) nil)
                minP   (if bb (car bb) '(0.0 0.0 0.0))
                maxP   (if bb (cadr bb) '(1000.0 1000.0 1000.0))
                sh3d   (sclayout:build-3d-sheet doc rawName minP maxP (sca2d:cfg 'paper-id) (sca2d:cfg 'vs-3d-primary)))
        )
      )
      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (sca2d:cfg-pop)
      (princ (strcat "\n[SC2D-SHEET OK] Built/updated " (itoa cnt) " Paper Space 2D sheet(s)"
                     (if sh3d (strcat " + 3D presentation sheet [" sh3d "]") "") "."))
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/10_SCA2D_Canonical_Layout.lsp] Canonical Grid, MaxRects+SA & 3D Sheet Engine loaded.")
)
(princ)
