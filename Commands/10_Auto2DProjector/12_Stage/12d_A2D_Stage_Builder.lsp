;;; ============================================================================
;;; 12d_A2D_Stage_Builder.lsp - Incremental 2D/3D Build & Sheet Packer (A2B/A2BR)
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Commands : A2D-BUILD (A2B, A2D-UPDATE), A2D-REBUILD (A2BR), A2D-STAGE-SET-ORIGIN (A2S-SET-ORIGIN)
;;; Requires : 12a..12c, DotNet_A2dEngine.cs (optional acceleration)
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: SMART 1-CLICK INCREMENTAL BUILD & SHEET PACKER (A2D-BUILD / A2B)
;;; ----------------------------------------------------------------------------

;; Unlock all currently locked layers so block/entity deletion never silently fails on R2L-locked layers.
;; Works with COM VLA Document or pure-DXF fallback (accoreconsole safe). Returns list of unlocked layer names.
(defun stage:unlock-all-layers (docOrNil / locked layObj layRec lName lEnt ed flg)
  (setq locked nil)
  (if (and docOrNil (= (type docOrNil) 'VLA-OBJECT))
    (vl-catch-all-apply
      (function (lambda ()
        (vlax-for layObj (vla-get-Layers docOrNil)
          (if (= (vla-get-Lock layObj) :vlax-true)
            (progn
              (setq locked (cons (vla-get-Name layObj) locked))
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
            )
          )
        )
      )))
    (progn
      (setq layRec (tblnext "LAYER" T))
      (while layRec
        (setq lName (cdr (assoc 2 layRec))
              flg   (cdr (assoc 70 layRec)))
        (if (and lName (numberp flg) (= (logand flg 4) 4)
                 (setq lEnt (tblobjname "LAYER" lName))
                 (setq ed (entget lEnt)))
          (progn
            (setq locked (cons lName locked))
            (entmod (subst (cons 70 (- flg 4)) (assoc 70 ed) ed))
          )
        )
        (setq layRec (tblnext "LAYER"))
      )
    )
  )
  (reverse locked)
)

;; Restore layer locks previously captured by stage:unlock-all-layers.
(defun stage:restore-layer-locks (docOrNil lockedNames / lName layObj lEnt ed flg)
  (if lockedNames
    (if (and docOrNil (= (type docOrNil) 'VLA-OBJECT))
      (foreach lName lockedNames
        (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers docOrNil) lName)))
        (if (and layObj (not (vl-catch-all-error-p layObj)))
          (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
        )
      )
      (foreach lName lockedNames
        (if (and (setq lEnt (tblobjname "LAYER" lName))
                 (setq ed (entget lEnt))
                 (numberp (setq flg (cdr (assoc 70 ed))))
                 (= (logand flg 4) 0))
          (entmod (subst (cons 70 (+ flg 4)) (assoc 70 ed) ed))
        )
      )
    )
  )
)

;; Convert a hex handle string ("1A3F") to a numeric rank for deterministic older-first sorting.
(defun stage:hex-to-num (hStr / s i len ch code d acc)
  (if (and hStr (= (type hStr) 'STR) (> (strlen hStr) 0))
    (progn
      (setq s   (strcase (vl-string-trim " \t" hStr))
            len (strlen s)
            i   1
            acc 0.0)
      (while (<= i len)
        (setq ch   (substr s i 1)
              code (ascii ch)
              d    (cond
                     ((and (>= code 48) (<= code 57)) (- code 48))
                     ((and (>= code 65) (<= code 70)) (- code 55))
                     (T 0))
              acc  (+ (* acc 16.0) (float d))
              i    (1+ i))
      )
      acc
    )
    1e18
  )
)

;; Copy-stable gizmo sorter:
;;   - Existing built gizmos (in builtHandles) ALWAYS sort before newly copied gizmos so COPY
;;     never hijacks S01/E01/D01 from the original gizmo (new copies get the next free code!).
;;   - Tie-breaks by parsed code number, then by handle age (older handle first).
;;   - When viewModeP is T (Elevations), groups by canonical view rank (FRONT..ISO) first.
(defun stage:sort-gizmos-stable (rawGizmos builtHandles viewModeP / builtU)
  (setq builtU (mapcar 'strcase builtHandles))
  (vl-sort rawGizmos
    (function
      (lambda (a b / ma mb ha hb exA exB rA rB nA nB hnA hnB)
        (setq ma  (cdr (assoc 'meta a))
              mb  (cdr (assoc 'meta b))
              ha  (strcase (if (cdr (assoc 'handle a)) (cdr (assoc 'handle a)) ""))
              hb  (strcase (if (cdr (assoc 'handle b)) (cdr (assoc 'handle b)) ""))
              exA (if (member ha builtU) 0 1)
              exB (if (member hb builtU) 0 1)
              nA  (stage:parse-code-num (cdr (assoc 'code ma)))
              nB  (stage:parse-code-num (cdr (assoc 'code mb)))
              hnA (stage:hex-to-num ha)
              hnB (stage:hex-to-num hb))
        (if viewModeP
          (progn
            (setq rA (stage:view-canonical-rank (cdr (assoc 'view-key ma)))
                  rB (stage:view-canonical-rank (cdr (assoc 'view-key mb))))
            (cond
              ((/= rA rB)   (< rA rB))
              ((/= exA exB) (< exA exB))
              ((/= nA nB)   (< nA nB))
              (T            (< hnA hnB))
            )
          )
          (cond
            ((/= exA exB) (< exA exB))
            ((/= nA nB)   (< nA nB))
            (T            (< hnA hnB))
          )
        )
      )
    )
  )
)

;; Read the ACTUAL live Model Space center of a built view/section/detail (even if user
;; manually moved the 2D view while A2D-VPFRAME was hidden!). Falls back to fallbackMsPt.
(defun stage:read-view-live-center (ownerHandle viewCode fallbackMsPt isDetailP /
                                    detLayU ents detBnd geomEnts obj insPt bb)
  (setq ents (ms2d:collect-entities-by-view-tag ownerHandle viewCode T))
  (cond
    ((null ents) fallbackMsPt)
    (isDetailP
      (setq detLayU (strcase (a2d:layer-name "DETAIL"))
            detBnd  nil
            geomEnts nil)
      (foreach obj (ms2d:collect-entities-by-view-tag ownerHandle viewCode nil)
        (if (util:live-vla-p obj)
          (if (= (strcase (vla-get-Layer obj)) detLayU)
            (setq detBnd (cons obj detBnd))
            (if (/= (strcase (vla-get-Layer obj)) (strcase (a2d:layer-name "VPFRAME")))
              (setq geomEnts (cons obj geomEnts))
            )
          )
        )
      )
      (setq bb (if detBnd (geom:group-bbox detBnd) (if geomEnts (geom:group-bbox geomEnts) nil)))
      (if bb
        (list (* 0.5 (+ (car (car bb)) (car (cadr bb))))
              (* 0.5 (+ (cadr (car bb)) (cadr (cadr bb))))
              0.0)
        fallbackMsPt
      )
    )
    (T
      (setq insPt nil)
      (foreach obj ents
        (if (and (null insPt) (util:live-vla-p obj)
                 (= (vla-get-ObjectName obj) "AcDbBlockReference"))
          (setq insPt (util:variant-safearray->list
                        (vl-catch-all-apply 'vla-get-InsertionPoint (list obj))))
        )
      )
      (if insPt
        (list (float (car insPt)) (float (cadr insPt)) 0.0)
        fallbackMsPt
      )
    )
  )
)

;; Atomic two-phase retag of cached views/sections/details whose code changed (oldCode -> newCode).
;; renameSpecs = list of (list oldCode newCode frameObj newTitle newParentTagOrNil isDetailP)
;; Runs BEFORE dirty/new views are generated so tag/title-stealing collisions are impossible!
(defun stage:retag-cached-views-batch (ownerHandle renameSpecs /
                                       tagPairs spec oCode nCode fObj vTitle pTag isDet fMeta)
  (setq tagPairs nil)
  (foreach spec renameSpecs
    (setq oCode (nth 0 spec)
          nCode (nth 1 spec)
          isDet (nth 5 spec))
    (if (and oCode nCode (/= (strcase oCode) (strcase nCode)))
      (progn
        (setq tagPairs (cons (cons oCode nCode) tagPairs)
              tagPairs (cons (cons (strcat oCode "_TITLE") (strcat nCode "_TITLE")) tagPairs))
        (if isDet
          (setq tagPairs (cons (cons (strcat oCode "_CALLOUT") (strcat nCode "_CALLOUT")) tagPairs))
        )
      )
    )
  )
  (if tagPairs
    (ms2d:retag-view-entities-batch ownerHandle (reverse tagPairs))
  )
  (foreach spec renameSpecs
    (setq oCode  (nth 0 spec)
          nCode  (nth 1 spec)
          fObj   (nth 2 spec)
          vTitle (nth 3 spec)
          pTag   (nth 4 spec))
    (if (and (util:live-vla-p fObj) (setq fMeta (a2d:read-view-meta fObj)))
      (progn
        (setq fMeta (subst (cons 'view-id nCode) (assoc 'view-id fMeta) fMeta))
        (if (assoc 'view-title fMeta)
          (setq fMeta (subst (cons 'view-title vTitle) (assoc 'view-title fMeta) fMeta))
        )
        (if (and pTag (assoc 'parent-tag fMeta))
          (setq fMeta (subst (cons 'parent-tag pTag) (assoc 'parent-tag fMeta) fMeta))
        )
        (a2d:set-view-meta fObj fMeta)
      )
    )
  )
  (length renameSpecs)
)

;; Determine whether Paper Space <Base>_2D sheets should be refreshed during A2B / A2BR.
(defun stage:should-rebuild-2d-sheets (forceRebuild exist2dLay obsoleteCount newCount
                                       renumberedAny detSizeChanged viewResizedAny
                                       viewMovedAny layoutShiftedAny cfgSheetChanged)
  (if (or forceRebuild
          (null exist2dLay)
          (> obsoleteCount 0)
          (> newCount 0)
          renumberedAny
          detSizeChanged
          viewResizedAny
          viewMovedAny
          layoutShiftedAny
          cfgSheetChanged)
    T
    nil
  )
)

;; Compute non-overlapping 1:1 Model Space anchor for a brand-new staged view/section/detail.
;; Appends neatly to the right of the rightmost existing view in preferRow at that row's live Y!
(defun stage:alloc-ms-slot (existingRects preferRow baseMsX baseElevY baseTopY w1to1 h1to1 gapMS /
                            maxX foundRow rowY r rx2 curY)
  ;; existingRects = list of (list cx cy w h rowKind)
  (setq maxX     baseMsX
        foundRow nil
        rowY     nil)
  (foreach r existingRects
    (if (= (nth 4 r) preferRow)
      (progn
        (setq rx2 (+ (nth 0 r) (* 0.5 (nth 2 r))))
        (if (or (null foundRow) (> rx2 maxX))
          (setq maxX     rx2
                rowY     (nth 1 r)
                foundRow T)
        )
      )
    )
  )
  (setq curY (if foundRow rowY (if (= preferRow 'ELEV) baseElevY baseTopY)))
  (if foundRow
    (list (+ maxX gapMS (* 0.5 w1to1)) curY)
    (list (+ baseMsX (* 0.5 w1to1)) curY)
  )
)

;; Create or incrementally update the 1:1 Model Space attributed Drawing Title block (A2D_SYM_TITLE)
;; directly below a view (zone-scoped: deduplicates extra inside-zone copies & restores 0-deg/scale).
(defun stage:sync-view-title-block (doc mspace ownerHandle oldCode newCode titleStr
                                    msPt viewH viewScale /
                                    oldTag newTag ents o updated titleY symSc
                                    titleU estW tgtPt curPt curRot curNorm curSx curSy)
  (setq oldTag  (if oldCode (strcat oldCode "_TITLE") nil)
        newTag  (strcat newCode "_TITLE")
        symSc   (/ 1.0 (max 1e-6 (float viewScale)))
        titleY  (- (cadr msPt) (* 0.5 (float viewH)) (* 9.0 symSc))
        titleU  (strcase (if titleStr titleStr "VIEW"))
        estW    (max 26.0 (+ 14.0 (* 2.25 (float (strlen titleU)))))
        tgtPt   (list (- (float (car msPt)) (* 0.5 estW symSc)) (float titleY) 0.0)
        updated nil)
  (if oldTag
    (progn
      (if (/= (strcase oldTag) (strcase newTag))
        (ms2d:retag-view-entities ownerHandle oldTag newTag)
      )
      (setq ents (ms2d:collect-entities-by-view-tag ownerHandle newTag nil))
      (foreach o ents
        (if (and (not updated) (= (vla-get-ObjectName o) "AcDbBlockReference"))
          (progn
            (sym:set-block-attrs o (list (cons "#" newCode) (cons "TITLE" titleStr)))
            (setq curPt   (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list o)))
                  curNorm (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list o)))
                  curRot  (vl-catch-all-apply 'vla-get-Rotation (list o))
                  curSx   (vl-catch-all-apply 'vla-get-XScaleFactor (list o))
                  curSy   (vl-catch-all-apply 'vla-get-YScaleFactor (list o)))
            (if (or (null curPt) (> (vdist2d curPt tgtPt) 0.05)
                    (null curNorm) (> (distance curNorm '(0.0 0.0 1.0)) 1e-4)
                    (not (numberp curRot)) (> (abs curRot) 1e-4)
                    (not (numberp curSx)) (> (abs (- curSx symSc)) (* 0.01 (max 1e-4 symSc)))
                    (not (numberp curSy)) (> (abs (- curSy symSc)) (* 0.01 (max 1e-4 symSc))))
              (progn
                (vl-catch-all-apply 'vla-put-Normal         (list o (vlax-3d-point 0.0 0.0 1.0)))
                (vl-catch-all-apply 'vla-put-Rotation       (list o 0.0))
                (vl-catch-all-apply 'vla-put-XScaleFactor   (list o symSc))
                (vl-catch-all-apply 'vla-put-YScaleFactor   (list o symSc))
                (vl-catch-all-apply 'vla-put-ZScaleFactor   (list o symSc))
                (vl-catch-all-apply 'vla-put-InsertionPoint (list o (vlax-3d-point (car tgtPt) (cadr tgtPt) 0.0)))
              )
            )
            (setq updated T)
          )
          ;; Delete any extra duplicate title block copies strictly inside *A2D-ACTIVE-2D-ZONE*
          (util:safe-delete o)
        )
      )
    )
  )
  (if (not updated)
    (progn
      (ms2d:delete-entities-by-view-tag ownerHandle newTag)
      (sym:place-title-block doc mspace (list (car msPt) titleY)
        newCode titleStr symSc ownerHandle newTag)
    )
  )
)

;; Expand a 2D zone box (minX minY maxX maxY) to include a view centered at pt with size (vw, vh) + pad.
(defun stage:expand-box-2d (box2d pt vw vh pad / x1 y1 x2 y2 p)
  (if (and box2d pt)
    (progn
      (setq p  (if (numberp pad) (float pad) 50.0)
            x1 (- (float (car pt))  (* 0.5 (max 10.0 (float vw))) p)
            y1 (- (float (cadr pt)) (* 0.5 (max 10.0 (float vh))) p)
            x2 (+ (float (car pt))  (* 0.5 (max 10.0 (float vw))) p)
            y2 (+ (float (cadr pt)) (* 0.5 (max 10.0 (float vh))) p))
      (list (min (nth 0 box2d) x1)
            (min (nth 1 box2d) y1)
            (max (nth 2 box2d) x2)
            (max (nth 3 box2d) y2))
    )
    box2d
  )
)

;; Deduplicate A2D-VPFRAME polylines inside *A2D-ACTIVE-2D-ZONE* sharing the same gizmo-handle
;; (keeps oldest handle, deletes duplicate frames inside the zone box).
(defun stage:dedup-view-frames-inside-zone (frames / sorted seenGH kept fr gh fObj delCnt)
  (setq sorted
          (vl-sort frames
            (function (lambda (a b)
              (< (stage:hex-to-num (vla-get-Handle (nth 0 a)))
                 (stage:hex-to-num (vla-get-Handle (nth 0 b)))))))
        seenGH nil
        kept   nil
        delCnt 0)
  (foreach fr sorted
    (setq fObj (nth 0 fr)
          gh   (cdr (assoc 'gizmo-handle (nth 1 fr))))
    (if (and gh (/= gh "") (member (strcase gh) seenGH))
      (progn
        (util:safe-delete fObj)
        (setq delCnt (1+ delCnt))
      )
      (progn
        (if (and gh (/= gh "")) (setq seenGH (cons (strcase gh) seenGH)))
        (setq kept (cons fr kept))
      )
    )
  )
  (list (reverse kept) delCnt)
)

;; When a cached Elevation/Section view was MOVED OUTSIDE the 2D Zone Box (0 geometry entities
;; remain inside *A2D-ACTIVE-2D-ZONE*, while 1+ tagged copy exists outside), leave ALL outside
;; copies parked untouched with their exact blocks & A2D tags, and CLONE one clean managed set
;; back into targetPt at 0 deg / 1:1 scale! Returns count of cloned entities.
(defun stage:clone-moved-outside-view-back (ownerHandle viewCode targetPt /
                                            allEnts sorted seenLay obj layU copyObj clonedCnt)
  (setq allEnts   (ms2d:collect-entities-by-view-tag-all ownerHandle viewCode T)
        clonedCnt 0)
  (if allEnts
    (progn
      ;; Oldest handle first so one deterministic representative per layer role is cloned
      (setq sorted
              (vl-sort allEnts
                (function (lambda (a b)
                  (< (stage:hex-to-num (vla-get-Handle a))
                     (stage:hex-to-num (vla-get-Handle b))))))
            seenLay nil)
      (foreach obj sorted
        (if (and (util:live-vla-p obj) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
          (progn
            (setq layU (strcase (vla-get-Layer obj)))
            (if (not (member layU seenLay))
              (progn
                (setq seenLay (cons layU seenLay)
                      copyObj (vl-catch-all-apply 'vla-Copy (list obj)))
                (if (and copyObj (not (vl-catch-all-error-p copyObj)) (util:live-vla-p copyObj))
                  (progn
                    (vl-catch-all-apply 'vla-put-Normal         (list copyObj (vlax-3d-point 0.0 0.0 1.0)))
                    (vl-catch-all-apply 'vla-put-Rotation       (list copyObj 0.0))
                    (vl-catch-all-apply 'vla-put-XScaleFactor   (list copyObj 1.0))
                    (vl-catch-all-apply 'vla-put-YScaleFactor   (list copyObj 1.0))
                    (vl-catch-all-apply 'vla-put-ZScaleFactor   (list copyObj 1.0))
                    (vl-catch-all-apply 'vla-put-InsertionPoint
                      (list copyObj (vlax-3d-point (float (car targetPt)) (float (cadr targetPt)) 0.0)))
                    (a2d:set-ent-view-tag copyObj ownerHandle viewCode)
                    (setq clonedCnt (1+ clonedCnt))
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  clonedCnt
)

;; Inspect a cached Detail cutout inside *A2D-ACTIVE-2D-ZONE*.
;; Returns T if it was moved outside (missing inside), duplicated inside, rotated, scaled,
;; or split apart from its A2D-DETAIL border â€” triggering a fast clean re-XCLIP at canonPt
;; while leaving any outside Detail copies untouched!
(defun stage:detail-needs-rexclip-p (ownerHandle viewCode /
                                     vpLayU detLayU allEnts detBnds geomBlks obj layU
                                     seenLay needReclip curNorm curRot curSx curSy curSz
                                     bBB gBB bCtr gCtr bSpan)
  (setq vpLayU     (strcase (a2d:layer-name "VPFRAME"))
        detLayU    (strcase (a2d:layer-name "DETAIL"))
        allEnts    (ms2d:collect-entities-by-view-tag ownerHandle viewCode nil)
        detBnds    nil
        geomBlks   nil
        needReclip nil)
  (foreach obj allEnts
    (if (util:live-vla-p obj)
      (progn
        (setq layU (strcase (vla-get-Layer obj)))
        (cond
          ((= layU vpLayU)  nil)
          ((= layU detLayU) (setq detBnds  (cons obj detBnds)))
          (T                (setq geomBlks (cons obj geomBlks)))
        )
      )
    )
  )
  (cond
    ;; Missing border or clipped blocks inside the 2D Zone Box (e.g. moved outside)
    ((or (null detBnds) (null geomBlks))
      (setq needReclip T)
    )
    ;; Duplicate border(s) inside the 2D Zone Box
    ((> (length detBnds) 1)
      (setq needReclip T)
    )
    (T
      ;; Check duplicate layer blocks or rotated/scaled clipped blocks
      (setq seenLay nil)
      (foreach obj geomBlks
        (if (and (not needReclip) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
          (progn
            (setq layU (strcase (vla-get-Layer obj)))
            (if (member layU seenLay)
              (setq needReclip T)
              (setq seenLay (cons layU seenLay))
            )
            (setq curNorm (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list obj)))
                  curRot  (vl-catch-all-apply 'vla-get-Rotation (list obj))
                  curSx   (vl-catch-all-apply 'vla-get-XScaleFactor (list obj))
                  curSy   (vl-catch-all-apply 'vla-get-YScaleFactor (list obj))
                  curSz   (vl-catch-all-apply 'vla-get-ZScaleFactor (list obj)))
            (if (or (null curNorm) (> (distance curNorm '(0.0 0.0 1.0)) 1e-4)
                    (not (numberp curRot)) (> (abs curRot) 1e-4)
                    (not (numberp curSx))  (> (abs (- curSx 1.0)) 1e-4)
                    (not (numberp curSy))  (> (abs (- curSy 1.0)) 1e-4)
                    (not (numberp curSz))  (> (abs (- curSz 1.0)) 1e-4))
              (setq needReclip T)
            )
          )
        )
      )
      ;; Check whether clipped geometry was split far away from its A2D-DETAIL border
      (if (not needReclip)
        (progn
          (setq bBB (geom:group-bbox detBnds)
                gBB (geom:group-bbox geomBlks))
          (if (and bBB gBB)
            (progn
              (setq bCtr  (list (* 0.5 (+ (car (car bBB)) (car (cadr bBB))))
                                (* 0.5 (+ (cadr (car bBB)) (cadr (cadr bBB)))) 0.0)
                    gCtr  (list (* 0.5 (+ (car (car gBB)) (car (cadr gBB))))
                                (* 0.5 (+ (cadr (car gBB)) (cadr (cadr gBB)))) 0.0)
                    bSpan (max 10.0 (- (car (cadr bBB)) (car (car bBB)))
                                    (- (cadr (cadr bBB)) (cadr (car bBB)))))
              (if (> (vdist2d bCtr gCtr) (* 0.75 bSpan))
                (setq needReclip T)
              )
            )
          )
        )
      )
    )
  )
  needReclip
)

;; Sweep any orphaned A2D-* entities owned by ownerHandle strictly INSIDE zoneBox
;; whose A2D_VIEW_TAG is not in validTags (leaving A2D-STAGE, A2D-ZONE, A2D-DIM, A2D-LEDR,
;; manual non-A2D user drawings, and ALL copies parked OUTSIDE zoneBox completely untouched!).
(defun stage:sweep-orphan-2d-inside-zone (ownerHandle zoneBox validTags /
                                          stageLay zoneLay dimLay ledLay ss i ent obj lay own tag validU cnt)
  (setq cnt 0)
  (if (and ownerHandle zoneBox)
    (progn
      (setq stageLay (strcase (a2d:layer-name "STAGE"))
            zoneLay  (strcase (a2d:layer-name "ZONE"))
            dimLay   (strcase (a2d:layer-name "DIM"))
            ledLay   (strcase (a2d:layer-name "LEDR"))
            validU   (mapcar 'strcase validTags)
            ss       (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq lay (strcase (vla-get-Layer obj)))
                (if (not (member lay (list stageLay zoneLay dimLay ledLay)))
                  (progn
                    (setq own (sheet:get-layout-owner obj)
                          tag (a2d:get-ent-view-tag obj))
                    (if (and own (= (strcase own) (strcase ownerHandle))
                             (ms2d:ent-in-zone-p obj zoneBox)
                             (or (null tag) (not (member (strcase tag) validU))))
                      (progn
                        (util:safe-delete obj)
                        (setq cnt (1+ cnt))
                      )
                    )
                  )
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  cnt
)

;; Relocate, deduplicate (inside *A2D-ACTIVE-2D-ZONE*), and full-transform-restore ALL Model Space
;; entities of a staged view/section/detail to its exact canonical newMsPt (0 deg, 1:1 scale)!
;; Strictly respects *A2D-ACTIVE-2D-ZONE* so outside copied blocks stay untouched where placed.
;; Returns: (list metaMovedP entRestoredP dupDeletedCnt)
;;   - metaMovedP = T ONLY when storedMsPt (VPFRAME / Paper Space target) changed vs newMsPt
;;   - entRestoredP = T when any drifted/rotated/scaled entity was snapped back to newMsPt
;;   - dupDeletedCnt = count of duplicate copies deleted strictly inside the 2D zone box
(defun stage:relocate-view-to-pt (ownerHandle viewCode newMsPt storedMsPt isDetailP oldCodeOrNil /
                                  vpLayU detLayU dimLayU ledLayU allEnts frObjs detBndObjs geomEnts
                                  obj layU metaMovedP entRestoredP dupDelCnt refOldPt
                                  sortedBlks keptByLay blkLayU insPt curNorm curRot curSx curSy curSz
                                  bb curCtr dx dy fMeta fMsPt keptFr
                                  ssAnno i aEnt aObj aOwn aView tagSet)
  (setq vpLayU       (strcase (a2d:layer-name "VPFRAME"))
        detLayU      (strcase (a2d:layer-name "DETAIL"))
        dimLayU      (strcase (a2d:layer-name "DIM"))
        ledLayU      (strcase (a2d:layer-name "LEDR"))
        allEnts      (ms2d:collect-entities-by-view-tag ownerHandle viewCode nil)
        frObjs       nil
        detBndObjs   nil
        geomEnts     nil
        metaMovedP   nil
        entRestoredP nil
        dupDelCnt    0
        refOldPt     nil)

  (foreach obj allEnts
    (if (util:live-vla-p obj)
      (progn
        (setq layU (strcase (vla-get-Layer obj)))
        (cond
          ((= layU vpLayU)  (setq frObjs     (cons obj frObjs)))
          ((= layU detLayU) (setq detBndObjs (cons obj detBndObjs)))
          (T                (setq geomEnts   (cons obj geomEnts)))
        )
      )
    )
  )

  ;; 1. Deduplicate inside-zone copies & full-transform-restore Geometry Entities to exact newMsPt
  (if isDetailP
    (progn
      ;; Detail piece center is anchored by its A2D-DETAIL border (fallback: geometry bbox / storedMsPt)
      (setq bb (if detBndObjs (geom:group-bbox detBndObjs) nil))
      (if (null bb) (setq bb (if geomEnts (geom:group-bbox geomEnts) nil)))
      (setq curCtr (if bb
                     (list (* 0.5 (+ (car (car bb)) (car (cadr bb))))
                           (* 0.5 (+ (cadr (car bb)) (cadr (cadr bb))))
                           0.0)
                     storedMsPt)
            refOldPt curCtr)
      (if (and curCtr (> (vdist2d curCtr newMsPt) 0.05))
        (progn
          (setq dx (- (float (car newMsPt))  (float (car curCtr)))
                dy (- (float (cadr newMsPt)) (float (cadr curCtr))))
          (foreach obj (append detBndObjs geomEnts)
            (vl-catch-all-apply 'vla-Move
              (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))
          )
          (setq entRestoredP T)
        )
      )
    )
    (progn
      ;; Elevation / Section: deduplicate named blocks per layer role (keep oldest handle),
      ;; and restore exact InsertionPoint = newMsPt, Normal = (0,0,1), Rotation = 0.0, Scale = (1,1,1)!
      (setq sortedBlks
              (vl-sort
                (vl-remove-if-not
                  (function (lambda (o) (= (vla-get-ObjectName o) "AcDbBlockReference")))
                  geomEnts)
                (function (lambda (a b)
                  (< (stage:hex-to-num (vla-get-Handle a))
                     (stage:hex-to-num (vla-get-Handle b))))))
            keptByLay nil)
      (foreach obj sortedBlks
        (setq blkLayU (strcase (vla-get-Layer obj)))
        (if (member blkLayU keptByLay)
          ;; Extra duplicate block inside the 2D Zone Box -> DELETE cleanly!
          (progn
            (util:safe-delete obj)
            (setq dupDelCnt (1+ dupDelCnt))
          )
          (progn
            (setq keptByLay (cons blkLayU keptByLay)
                  insPt     (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list obj)))
                  curNorm   (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list obj)))
                  curRot    (vl-catch-all-apply 'vla-get-Rotation (list obj))
                  curSx     (vl-catch-all-apply 'vla-get-XScaleFactor (list obj))
                  curSy     (vl-catch-all-apply 'vla-get-YScaleFactor (list obj))
                  curSz     (vl-catch-all-apply 'vla-get-ZScaleFactor (list obj)))
            (if (null insPt)   (setq insPt   '(0.0 0.0 0.0)))
            (if (null curNorm) (setq curNorm '(0.0 0.0 1.0)))
            (if (not (numberp curRot)) (setq curRot 0.0))
            (if (not (numberp curSx))  (setq curSx 1.0))
            (if (not (numberp curSy))  (setq curSy 1.0))
            (if (not (numberp curSz))  (setq curSz 1.0))
            (if (null refOldPt) (setq refOldPt insPt))
            (if (or (> (vdist2d insPt newMsPt) 0.05)
                    (> (abs (float (if (caddr insPt) (caddr insPt) 0.0))) 0.05)
                    (> (distance curNorm '(0.0 0.0 1.0)) 1e-4)
                    (> (abs curRot) 1e-4)
                    (> (abs (- curSx 1.0)) 1e-4)
                    (> (abs (- curSy 1.0)) 1e-4)
                    (> (abs (- curSz 1.0)) 1e-4))
              (progn
                (vl-catch-all-apply 'vla-put-Normal         (list obj (vlax-3d-point 0.0 0.0 1.0)))
                (vl-catch-all-apply 'vla-put-Rotation       (list obj 0.0))
                (vl-catch-all-apply 'vla-put-XScaleFactor   (list obj 1.0))
                (vl-catch-all-apply 'vla-put-YScaleFactor   (list obj 1.0))
                (vl-catch-all-apply 'vla-put-ZScaleFactor   (list obj 1.0))
                (vl-catch-all-apply 'vla-put-InsertionPoint
                  (list obj (vlax-3d-point (float (car newMsPt)) (float (cadr newMsPt)) 0.0)))
                (setq entRestoredP T)
              )
            )
          )
        )
      )
      (if (null refOldPt) (setq refOldPt storedMsPt))
      ;; Move any non-block fallback geometry entities rigidly by refOldPt -> newMsPt
      (if (and refOldPt (> (vdist2d refOldPt newMsPt) 0.05))
        (progn
          (setq dx (- (float (car newMsPt))  (float (car refOldPt)))
                dy (- (float (cadr newMsPt)) (float (cadr refOldPt))))
          (foreach obj geomEnts
            (if (and (util:live-vla-p obj) (/= (vla-get-ObjectName obj) "AcDbBlockReference"))
              (progn
                (vl-catch-all-apply 'vla-Move
                  (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))
                (setq entRestoredP T)
              )
            )
          )
        )
      )
    )
  )

  ;; 2. Deduplicate & Sync A2D-VPFRAME Polyline + A2D_VIEW_META ms-center
  (setq keptFr nil)
  (foreach obj frObjs
    (if keptFr
      (progn
        (util:safe-delete obj)
        (setq dupDelCnt (1+ dupDelCnt))
      )
      (progn
        (setq keptFr obj
              bb     (geom:get-bbox obj)
              curCtr (if bb
                       (list (* 0.5 (+ (car (car bb)) (car (cadr bb))))
                             (* 0.5 (+ (cadr (car bb)) (cadr (cadr bb))))
                             0.0)
                       storedMsPt))
        (if (and curCtr (> (vdist2d curCtr newMsPt) 0.05))
          (progn
            (vl-catch-all-apply 'vla-Move
              (list obj (vlax-3d-point (float (car curCtr)) (float (cadr curCtr)) 0.0)
                        (vlax-3d-point (float (car newMsPt)) (float (cadr newMsPt)) 0.0)))
            (setq entRestoredP T)
          )
        )
        (setq fMeta (a2d:read-view-meta obj))
        (if fMeta
          (progn
            (setq fMsPt (cdr (assoc 'ms-center fMeta)))
            (if (or (null fMsPt) (> (vdist2d fMsPt newMsPt) 0.05))
              (progn
                (a2d:set-view-meta obj
                  (subst (cons 'ms-center (list (float (car newMsPt)) (float (cadr newMsPt)) 0.0))
                         (assoc 'ms-center fMeta)
                         fMeta))
                (setq metaMovedP T)
              )
            )
          )
        )
      )
    )
  )

  ;; 3. Move any inside-zone A2D_ANNO_VIEW-tagged dimensions/leaders owned by this view along with it
  (if (and refOldPt (> (vdist2d refOldPt newMsPt) 0.05))
    (progn
      (setq dx     (- (float (car newMsPt))  (float (car refOldPt)))
            dy     (- (float (cadr newMsPt)) (float (cadr refOldPt)))
            tagSet (list (strcase viewCode)))
      (if (and oldCodeOrNil (/= (strcase oldCodeOrNil) (strcase viewCode)))
        (setq tagSet (cons (strcase oldCodeOrNil) tagSet))
      )
      (setq ssAnno (ssget "_X" (list '(410 . "Model") (cons 8 (strcat dimLayU "," ledLayU)))))
      (if ssAnno
        (progn
          (setq i 0)
          (while (< i (sslength ssAnno))
            (setq aEnt (ssname ssAnno i)
                  aObj (vl-catch-all-apply 'vlax-ename->vla-object (list aEnt)))
            (if (and (util:live-vla-p aObj) (ms2d:ent-in-zone-p aObj *A2D-ACTIVE-2D-ZONE*))
              (progn
                (setq aOwn  (sheet:get-layout-owner aObj)
                      aView (a2d:get-anno-view aObj))
                (if (and aOwn (= aOwn ownerHandle)
                         aView (member (strcase aView) tagSet))
                  (progn
                    (vl-catch-all-apply 'vla-Move
                      (list aObj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))
                    (if (and oldCodeOrNil (/= (strcase aView) (strcase viewCode)))
                      (a2d:tag-anno-view aObj ownerHandle viewCode)
                    )
                  )
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )

  ;; Trigger Paper Space sheet sync ONLY when stored ms-center differed from canonical newMsPt!
  (if (and storedMsPt (> (vdist2d storedMsPt newMsPt) 0.05))
    (setq metaMovedP T)
  )
  (list metaMovedP entRestoredP dupDelCnt)
)

;; Compute optimal engineering scale & pack ALL live staged views (E01.., S01.., D01..)
;; onto 1+ clean borderless sheets on <Base>_2D (preserving all non-A2D user entities on existing tabs!).
;; All Drawing Titles, Red Section Flags, and 45-deg Stepped Detail Callouts live as attributed blocks
;; in 1:1 Model Space â€” zero Paper Space label clutter and hidden A2D-VPFRAME!
(defun stage:rebuild-2d-sheets (doc baseName ownerHandle shapeStats nFeatures
                                liveViews liveSecs liveDets /
                                sw sh ml mo tbw tbh ix1 iy1 ix2 iy2 tbx1 tby2
                                bounds usableW usableH usableArea tbObs baseFreeRects
                                gap labelH sfx allItems it kind vw vh mag
                                candScales sc bestSc bestScore boxList psW psH fitsAll
                                unplaced pages pageIdx saRes placed remBoxes item
                                totArea fills avgFill score
                                curLay layObj curBlk msC vSc
                                bx by bw bh ix iy geomWPs geomHPs padL padR padB padT
                                createdLayouts totalShts i staleLay oldOwn)
  (setq sw  (a2d:cfg 'sheet-w)      sh  (a2d:cfg 'sheet-h)
        ml  (a2d:cfg 'margin-left)  mo  (a2d:cfg 'margin-other)
        tbw (a2d:cfg 'tb-w)         tbh (a2d:cfg 'tb-h)
        sfx (a2d:cfg 'sheet-2d-suffix)
        ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo)
        tbx1 (- ix2 tbw) tby2 (+ iy1 tbh)
        bounds     (list (+ ix1 8.0) (+ iy1 8.0) (- ix2 8.0) (- iy2 8.0))
        usableW    (- (nth 2 bounds) (nth 0 bounds))
        usableH    (- (nth 3 bounds) (nth 1 bounds))
        tbObs      (list (- tbx1 8.0) iy1 (+ tbw 18.0) (+ tbh 16.0))
        usableArea (- (* usableW usableH) (* (+ tbw 8.0) (+ tbh 8.0)))
        baseFreeRects (layout:sheet-free-rects bounds (list tbObs))
        gap        (a2d:cfg 'pack-gap-mm)
        labelH     16.0)
  (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))

  (setq allItems (append liveViews liveSecs liveDets))
  (if (null allItems)
    nil
    (progn
      ;; 1. Choose optimal engineering scale across all active staged items
      (if (= (strcase (vl-princ-to-string (a2d:cfg 'scale-mode))) "FIXED")
        (setq candScales (list (a2d:parse-scale-str (a2d:cfg 'fixed-scale))))
        (setq candScales (math:eng-scales))
      )
      (setq bestSc 0.05 bestScore 1e9)
      (foreach sc candScales
        (setq boxList nil fitsAll T)
        (foreach it allItems
          (setq kind (cdr (assoc 'kind it))
                vw   (max 1.0 (cdr (assoc 'view-w it)))
                vh   (max 1.0 (cdr (assoc 'view-h it)))
                mag  (if (= kind 'DETAIL) (cdr (assoc 'mag it)) 1.0)
                psW  (max 62.0 (+ (* sc mag vw) (if (= kind 'DETAIL) 20.0 34.0)))
                psH  (max 54.0 (+ (* sc mag vh) (if (= kind 'DETAIL) 18.0 30.0) labelH)))
          (if (or (> psW usableW) (> psH usableH)) (setq fitsAll nil))
          (setq boxList (cons (list (cdr (assoc 'code it)) psW psH it) boxList))
        )
        (if (or fitsAll (= (length candScales) 1))
          (progn
            (setq unplaced (reverse boxList) pages nil fills nil)
            (while (and unplaced (< (length pages) 12))
              (setq saRes    (layout:sa-pack-sheet unplaced baseFreeRects gap usableArea bounds)
                    placed   (car saRes)
                    remBoxes (cadr saRes))
              (if (null placed)
                (progn
                  (setq item     (car remBoxes)
                        remBoxes (cdr remBoxes)
                        placed   (list (list (car item) (nth 0 bounds) (+ (nth 1 bounds) 10.0)
                                             (min usableW (cadr item)) (min usableH (caddr item)) (cadddr item))))
                )
              )
              (setq totArea 0.0)
              (foreach item placed (setq totArea (+ totArea (* (nth 3 item) (nth 4 item)))))
              (setq pages    (cons placed pages)
                    fills    (cons (min 1.0 (/ totArea (max 1.0 usableArea))) fills)
                    unplaced remBoxes)
            )
            (setq avgFill (/ (apply '+ fills) (float (max 1 (length fills))))
                  score   (+ (* 3.6 (- 1.0 avgFill))
                             (* 0.65 (float (1- (length pages))))
                             (if (< sc (a2d:cfg-or 'auto-min-scale 0.02)) 1.5 0.0)))
            (if (< score bestScore)
              (setq bestScore score bestSc sc)
            )
          )
        )
      )

      ;; 2. Final SA Pack + Whitespace Relaxation at bestSc
      (setq boxList nil)
      (foreach it allItems
        (setq kind (cdr (assoc 'kind it))
              vw   (max 1.0 (cdr (assoc 'view-w it)))
              vh   (max 1.0 (cdr (assoc 'view-h it)))
              mag  (if (= kind 'DETAIL) (cdr (assoc 'mag it)) 1.0)
              psW  (max 62.0 (+ (* bestSc mag vw) (if (= kind 'DETAIL) 20.0 34.0)))
              psH  (max 54.0 (+ (* bestSc mag vh) (if (= kind 'DETAIL) 18.0 30.0) labelH)))
        (setq boxList (cons (list (cdr (assoc 'code it)) psW psH it) boxList))
      )
      (setq unplaced (reverse boxList) pages nil fills nil)
      (while (and unplaced (< (length pages) 12))
        (setq saRes    (layout:sa-pack-sheet unplaced baseFreeRects gap usableArea bounds)
              placed   (car saRes)
              remBoxes (cadr saRes))
        (if (null placed)
          (progn
            (setq item     (car remBoxes)
                  remBoxes (cdr remBoxes)
                  placed   (list (list (car item) (nth 0 bounds) (+ (nth 1 bounds) 10.0)
                                       (min usableW (cadr item)) (min usableH (caddr item)) (cadddr item))))
          )
        )
        (setq placed (layout:relax-whitespace placed (list tbObs) bounds gap (a2d:cfg 'relax-iterations)))
        (setq totArea 0.0)
        (foreach item placed (setq totArea (+ totArea (* (nth 3 item) (nth 4 item)))))
        (setq pages    (cons placed pages)
              fills    (cons (min 1.0 (/ totArea (max 1.0 usableArea))) fills)
              unplaced remBoxes)
      )
      (setq pages          (reverse pages)
            fills          (reverse fills)
            totalShts      (length pages)
            createdLayouts nil
            pageIdx        1)

      (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))

      ;; 3. Render each sheet preserving non-A2D user entities on existing layout tabs!
      (foreach placed pages
        (setq curLay (if (= pageIdx 1) (strcat baseName sfx) (strcat baseName sfx "_" (itoa pageIdx)))
              layObj (sheet:ensure-or-clean-a2d-layout doc curLay ownerHandle)
              curBlk (vla-get-Block layObj)
              createdLayouts (append createdLayouts (list curLay)))

        (sheet:draw-iso-frame curBlk baseName
          (if (> totalShts 1)
            (strcat "2D STAGED PROJECTION (" (itoa pageIdx) "/" (itoa totalShts) ")")
            "2D STAGED PROJECTION")
          (math:scale-to-str bestSc) shapeStats nFeatures (length liveSecs) (length liveDets)
          (nth (1- pageIdx) fills))
        (command "_.PSPACE")
        (command "_.ZOOM" "_Extents")

        (foreach item placed
          (setq it      (nth 5 item)
                kind    (cdr (assoc 'kind it))
                msC     (cdr (assoc 'ms-center it))
                mag     (if (= kind 'DETAIL) (cdr (assoc 'mag it)) 1.0)
                vSc     (* bestSc mag)
                bx      (nth 1 item)
                by      (nth 2 item)
                bw      (nth 3 item)
                bh      (nth 4 item)
                geomWPs (* (max 1.0 (cdr (assoc 'view-w it))) vSc)
                geomHPs (* (max 1.0 (cdr (assoc 'view-h it))) vSc)
                padL    (if (= kind 'DETAIL) 10.0 16.0)
                padR    (if (= kind 'DETAIL) 10.0 18.0)
                padB    18.0
                padT    (if (= kind 'DETAIL) 8.0 14.0)
                ix      (+ bx (* 0.5 bw))
                iy      (+ by padB (* 0.5 (max geomHPs (- bh padB padT)))))
          ;; Clean borderless Paper Space Viewport framing the 1:1 view + symbols + 1:1 Title block below
          (a2d:create-padded-primary-mview curBlk msC (list ix iy)
            (min (- bw padL padR) geomWPs)
            (min (- bh padB padT) geomHPs)
            padL padR padB padT vSc)
        )
        (command "_.ZOOM" "_Extents")
        (setq pageIdx (1+ pageIdx))
      )

      ;; 4. Remove stale excess continuation tabs owned by this assembly beyond totalShts
      (setq i (1+ totalShts))
      (while (<= i 20)
        (setq staleLay (sheet:find-layout (strcat baseName sfx "_" (itoa i))))
        (if staleLay
          (progn
            (setq oldOwn (sheet:get-layout-owner staleLay))
            (if (or (null oldOwn) (= oldOwn ownerHandle))
              (progn (setvar "CTAB" "Model") (util:safe-delete staleLay))
            )
          )
        )
        (setq i (1+ i))
      )

      (draft:hide-vpframe-layer doc)
      (list createdLayouts bestSc)
    )
  )
)

;; Process a single staged assembly with Smart Incremental Diffing + Embedded Section XCLIP Detailing
;;   - Enforces the 3D-anchored Canonical Grid on BOTH A2B and A2BR (cached views stay cached!).
;;   - Strictly zone-scoped to the assembly's 2D Canonical Grid Zone Box so copies placed OUTSIDE
;;     remain parked untouched with their exact same blocks & A2D tags (auto-updating on rebuild/R2L!).
;;   - Draws/updates the Three-Level Zone Boxes on layer A2D-ZONE (multi-colored, hidden by default).
;; Backward-compatible 8-arg wrapper (Master Assembly build)
(defun stage:build-single-assembly (doc mspace ownerHandle rawName membersCsv usedBases scratchLay forceRebuild)
  (stage:build-single-assembly-ex doc mspace ownerHandle rawName membersCsv usedBases scratchLay forceRebuild nil)
)

;; Unified Master + Segregated Component Incremental Builder (compCtx = nil for Master, or
;; (list masterOwner compRec compSettings floorYOverride baseMsXOverride) for a dismantled component).
(defun stage:build-single-assembly-ex (doc mspace ownerHandle rawName membersCsv usedBases scratchLay forceRebuild compCtx /
                                    tStart tEnd elapsed ents asmBB minP maxP center3d
                                    spanX spanY spanZ maxSpan baseName blkPrefix sfx lay3dName
                                    isCompP masterOwner compRec compSettings floorYOverride baseMsXOverride
                                    compId compQty compHash qtySuffix dispRawName
                                    prev2dZone rawFrames dedupFrRes existingFrames builtHandles
                                    rawViews rawSecs rawDets
                                    sortedViews sortedSecs sortedDets
                                    usedDefNames normViews normSecs normDets
                                    vIdx sIdx dIdx g obj h meta xf vKey vdir code newDef newMeta
                                    secMap secSigMap secEntry secXf secMeta secP0 secX secY secZ secHW secHH secCode secColIdx
                                    pHandle bestSec bestDist dP0 proj sDist snapRes
                                    localU localV effHW effHH shape mag
                                    frameByGizmo cachedFrameByGizmo dirtyAnchorByGizmo fr fMeta gh
                                    allNormItems itemByGizmo retagSpecs liveCtr oldAnchor isDetF
                                    hasInsideGeom clonedBackCnt detDirtyP
                                    stepLinkInfo asmSig sig3d targetScale estSc needSolprof blkRenPairs
                                    preLockedLayers
                                    decomp allTemp solids others featData features totalVol shapeStats
                                    wantHandles obsoleteCount cachedCount rebuiltCount newCount
                                    restored2dCount dup2dDelCount orphanDelCnt relocRes
                                    renumberedAny detSizeChanged viewResizedAny viewMovedAny layoutShiftedAny
                                    nonDetFr uScale middleGap titleDrop estIsoH topEstH globalMinY
                                    topMaxH elevMaxH curTopX curElevX canonPt updatedViews updatedSecs
                                    isTopRow detW detH validTags new2dZone
                                    existRects r o baseMsX baseElevY baseTopY gapMS
                                    liveViews liveSecs liveDets item exFr exMeta oldMsPt oldVw oldVh oldCode isCached
                                    vEnts dims vw vh shX shY basis msPt vTitle fObj
                                    secSpec secMS secEnts parentEntry pMeta pMsPt pShiftX pShiftY
                                    srcPtOnSec detMeta bObj txtObj callTag
                                    frontView topView fCtr tCtr fSh tSh secInfo ax
                                    exist2dLay exist3dLay prev3dSig needSheetRebuild need3dRebuild layStatus
                                    sheetRes createdLayouts
                                    cfgScopeRes cfgSheetChanged r2lCallRes buildRes
                                    lay3dObj lay3dBlk sw sh ml mo tbh ux1 uy1 ux2 uy2 vpGap vpW vpH
                                    heroDir rearDir top3dDir xrayDir vsPrim sLay
                                    frMinX frMinY frMaxX frMaxY padInit)
  (setq tStart          (* 86400.0 (getvar "TDUSRTIMER"))
        isCompP         (not (null compCtx))
        masterOwner     (if isCompP (nth 0 compCtx) ownerHandle)
        compRec         (if isCompP (nth 1 compCtx) nil)
        compSettings    (if isCompP (nth 2 compCtx) nil)
        floorYOverride  (if isCompP (nth 3 compCtx) nil)
        baseMsXOverride (if isCompP (nth 4 compCtx) nil)
        compId          (if compRec (cache:alist-get compRec 'comp-id "") "")
        compQty         (if compRec (cache:alist-get compRec 'qty 1) 1)
        qtySuffix       (if (and isCompP (> compQty 1) (cache:alist-get compSettings 'show-qty-title T))
                          (strcat " (x" (itoa compQty) ")")
                          "")
        dispRawName     (if isCompP (strcat compId "_" rawName) rawName)
        compHash        (if (and isCompP (fboundp 'dism:hash-block-def))
                          (dism:hash-block-def (cache:alist-get compRec 'block-name ownerHandle))
                          "")
        ents            (stage:resolve-assembly-ents ownerHandle membersCsv)
        cfgScopeRes     (if (fboundp 'a2d:cfg-apply-scoped) (a2d:cfg-apply-scoped doc masterOwner) (list nil nil))
        cfgSheetChanged (cadr cfgScopeRes)
        preLockedLayers nil
        buildRes        nil
        restored2dCount 0
        dup2dDelCount   0
        orphanDelCnt    0)
  (if (null ents)
    (progn
      (princ (strcat "\n[A2D-BUILD WARN] Source 3D geometry for [" rawName "] no longer exists. Skipping."))
    )
    (progn
      (setq asmBB (geom:group-bbox ents))
      (if asmBB
        (progn
          (setq minP     (car asmBB)
                maxP     (cadr asmBB)
                center3d (v* (v+ minP maxP) 0.5)
                spanX    (max 1.0 (- (car maxP)   (car minP)))
                spanY    (max 1.0 (- (cadr maxP)  (cadr minP)))
                spanZ    (max 1.0 (- (caddr maxP) (caddr minP)))
                maxSpan  (max spanX spanY spanZ)
                sfx       (a2d:cfg 'sheet-2d-suffix)
                baseName  (sheet:resolve-unique-base doc dispRawName ownerHandle usedBases)
                blkPrefix (util:resolve-unique-block-prefix dispRawName baseName)
                lay3dName (strcat baseName "_3D"))
          (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))

          ;; 0. Unlock any locked layers (e.g. R2L LOCK=YES) so block & view cleanup NEVER fails silently!
          (setq preLockedLayers (stage:unlock-all-layers doc)
                *A2D-BUILD-LOCKED-LAYERS* preLockedLayers)

          ;; 0A. Self-heal any accidentally deleted A2D-VPFRAMEs / origins from A2D_MASTER_SCHEMA
          (if (and (not forceRebuild) (fboundp 'cache:heal-owner-cache))
            (cache:heal-owner-cache doc mspace ownerHandle
              (if isCompP compRec (if (fboundp 'cache:read-assembly) (cache:read-assembly ownerHandle) nil)))
          )

          ;; 0B. Resolve previous Outer 2D Canonical Grid Zone Box so all deletions/dedup/relocations
          ;;     operate strictly INSIDE the 2D zone box â€” leaving outside copied blocks untouched!
          (setq *A2D-ACTIVE-2D-ZONE* nil
                prev2dZone           (stage:read-owner-2d-zone-box ownerHandle))
          (if (null prev2dZone)
            (progn
              (setq rawFrames (a2d:collect-view-frames ownerHandle))
              (if rawFrames
                (progn
                  (setq frMinX nil frMinY nil frMaxX nil frMaxY nil
                        padInit (max 250.0 (* 0.5 maxSpan)))
                  (foreach fr rawFrames
                    (setq frMinX (if frMinX (min frMinX (nth 2 fr)) (nth 2 fr))
                          frMinY (if frMinY (min frMinY (nth 3 fr)) (nth 3 fr))
                          frMaxX (if frMaxX (max frMaxX (nth 4 fr)) (nth 4 fr))
                          frMaxY (if frMaxY (max frMaxY (nth 5 fr)) (nth 5 fr)))
                  )
                  (if frMinX
                    (setq prev2dZone (list (- frMinX padInit) (- frMinY padInit)
                                           (+ frMaxX padInit) (+ frMaxY padInit)))
                  )
                )
              )
            )
          )
          (setq *A2D-ACTIVE-2D-ZONE* prev2dZone)

          ;; 1. Collect & deduplicate existing 1:1 MS view frames INSIDE prev2dZone FIRST so copy-stable
          ;;    sorting keeps original built gizmos pinned to their existing codes!
          (setq dedupFrRes     (stage:dedup-view-frames-inside-zone (a2d:collect-view-frames ownerHandle))
                existingFrames (nth 0 dedupFrRes)
                dup2dDelCount  (+ dup2dDelCount (nth 1 dedupFrRes))
                builtHandles   nil)
          (foreach fr existingFrames
            (setq gh (cdr (assoc 'gizmo-handle (nth 1 fr))))
            (if (and gh (/= gh "")) (setq builtHandles (cons gh builtHandles)))
          )

          ;; Collect all live 3D gizmos for this assembly (or synthesize lightweight CARD views for components!)
          (setq rawViews (stage:collect-gizmos ownerHandle "VIEW")
                rawSecs  (stage:collect-gizmos ownerHandle "SECTION")
                rawDets  (stage:collect-gizmos ownerHandle "DETAIL"))

          ;; 2. Copy-Stable Sort & Sequential Numbering (E01.., S01.., D01..)
          ;;    Existing built gizmos ALWAYS sort before new COPY duplicates!
          (setq sortedViews (stage:sort-gizmos-stable rawViews builtHandles T)
                sortedSecs  (stage:sort-gizmos-stable rawSecs  builtHandles nil))

          (setq usedDefNames   nil
                renumberedAny  nil
                detSizeChanged nil
                viewResizedAny nil
                viewMovedAny   nil
                normViews      nil
                vIdx           1)
          (if (and isCompP (null rawViews) (null rawSecs) (fboundp 'dism:build-card-norm-views))
            ;; Lightweight CARD-mode component views (zero 3D gizmo clutter; deterministic cache keys!)
            (setq normViews
              (mapcar
                (function (lambda (it)
                  (if (/= qtySuffix "")
                    (subst (cons 'view-title (strcat (cdr (assoc 'view-title it)) qtySuffix))
                           (assoc 'view-title it) it)
                    it)))
                (dism:build-card-norm-views ownerHandle (cache:alist-get compRec 'views-spec "FRONT|TOP|RIGHT|ISO"))))
            (progn
              (foreach g sortedViews
                (setq obj  (cdr (assoc 'obj g))
                      h    (cdr (assoc 'handle g))
                      meta (cdr (assoc 'meta g))
                      xf   (cdr (assoc 'xform g))
                      vKey (strcase (cdr (assoc 'view-key meta)))
                      vdir (vnorm (cdr (assoc 'z-ax xf)))
                      code (stage:fmt-code "E" vIdx))
                ;; Rebuild block def if code changed or user COPY'd another arrow sharing the same def name
                (if (or (/= (strcase (cdr (assoc 'code meta))) code)
                        (member (strcase (vla-get-Name obj)) usedDefNames))
                  (progn
                    (if (/= (strcase (cdr (assoc 'code meta))) code) (setq renumberedAny T))
                    (setq newDef (stage:make-view-arrow-def doc code vKey (cdr (assoc 'base-hw meta)) (stage:view-color vKey)))
                    (stage:swap-blk-def obj newDef)
                    (setq meta (stage:meta-set meta 'code code))
                    (stage:set-meta obj meta)
                  )
                )
                (setq usedDefNames (cons (strcase (vla-get-Name obj)) usedDefNames)
                      normViews (cons (list (cons 'kind 'VIEW)
                                            (cons 'code code)
                                            (cons 'view-key vKey)
                                            (cons 'vdir vdir)
                                            (cons 'gizmo-handle h)
                                            (cons 'view-title (strcat (sym:default-view-title vKey) qtySuffix))
                                            (cons 'obj obj))
                                      normViews)
                      vIdx (1+ vIdx))
              )
              (setq normViews (reverse normViews))
            )
          )

          ;; Normalize & Sync Section Planes (S01, S02...)
          (setq normSecs nil secMap nil sIdx 1)
          (foreach g sortedSecs
            (setq obj       (cdr (assoc 'obj g))
                  h         (cdr (assoc 'handle g))
                  meta      (cdr (assoc 'meta g))
                  xf        (cdr (assoc 'xform g))
                  code      (stage:fmt-code "S" sIdx)
                  secColIdx (1- sIdx)
                  secSpec   (stage:xform-to-sec-spec code xf maxSpan))
            (if (or (/= (strcase (cdr (assoc 'code meta))) code)
                    (/= (cdr (assoc 'color-idx meta)) secColIdx)
                    (member (strcase (vla-get-Name obj)) usedDefNames))
              (progn
                (if (/= (strcase (cdr (assoc 'code meta))) code) (setq renumberedAny T))
                (setq newDef (stage:make-section-plane-def doc code
                               (cdr (assoc 'base-hw meta)) (cdr (assoc 'base-hh meta))
                               (stage:section-color secColIdx)))
                (stage:swap-blk-def obj newDef)
                (setq meta (stage:meta-set (stage:meta-set meta 'code code) 'color-idx secColIdx))
                (stage:set-meta obj meta)
              )
            )
            (setq usedDefNames (cons (strcase (vla-get-Name obj)) usedDefNames)
                  secEntry (list (cons 'kind 'SECTION)
                                 (cons 'code code)
                                 (cons 'sec-spec secSpec)
                                 (cons 'xform xf)
                                 (cons 'meta meta)
                                 (cons 'color-idx secColIdx)
                                 (cons 'gizmo-handle h)
                                 (cons 'view-title "SECTION")
                                 (cons 'obj obj))
                  normSecs (cons secEntry normSecs)
                  secMap   (cons (cons h secEntry) secMap)
                  sIdx     (1+ sIdx))
          )
          (setq normSecs (reverse normSecs))

          ;; Normalize, Snap & Embed Detail Frames strictly on their Parent Section Plane surface!
          (setq sortedDets (stage:sort-gizmos-stable rawDets builtHandles nil))
          (setq normDets nil dIdx 1)
          (foreach g sortedDets
            (setq obj      (cdr (assoc 'obj g))
                  h        (cdr (assoc 'handle g))
                  meta     (cdr (assoc 'meta g))
                  xf       (cdr (assoc 'xform g))
                  dP0      (cdr (assoc 'p0 xf))
                  pHandle  (cdr (assoc 'parent-handle meta))
                  bestSec  (cdr (assoc pHandle secMap))
                  bestDist 1e30)
            (if bestSec
              (progn
                (setq secXf    (cdr (assoc 'xform bestSec))
                      proj     (stage:project-point-to-plane dP0
                                 (cdr (assoc 'p0 secXf)) (cdr (assoc 'x-ax secXf))
                                 (cdr (assoc 'y-ax secXf)) (cdr (assoc 'z-ax secXf)))
                      bestDist (abs (nth 3 proj)))
              )
            )
            ;; If parent was deleted, OR user COPIED/moved detail frame directly onto another section plane:
            (if (and normSecs (or (null bestSec) (> bestDist 25.0)))
              (foreach secEntry normSecs
                (setq secXf (cdr (assoc 'xform secEntry))
                      proj  (stage:project-point-to-plane dP0
                              (cdr (assoc 'p0 secXf)) (cdr (assoc 'x-ax secXf))
                              (cdr (assoc 'y-ax secXf)) (cdr (assoc 'z-ax secXf)))
                      sDist (abs (nth 3 proj)))
                (if (and (< sDist bestDist)
                         (or (null bestSec) (< sDist 15.0)))
                  (setq bestDist sDist bestSec secEntry)
                )
              )
            )
            (if bestSec
              (progn
                (setq secXf     (cdr (assoc 'xform bestSec))
                      secMeta   (cdr (assoc 'meta bestSec))
                      secP0     (cdr (assoc 'p0 secXf))
                      secX      (cdr (assoc 'x-ax secXf))
                      secY      (cdr (assoc 'y-ax secXf))
                      secZ      (cdr (assoc 'z-ax secXf))
                      secHW     (* (cdr (assoc 'base-hw secMeta)) (cdr (assoc 'sx secXf)))
                      secHH     (* (cdr (assoc 'base-hh secMeta)) (cdr (assoc 'sy secXf)))
                      secCode   (cdr (assoc 'code bestSec))
                      secColIdx (cdr (assoc 'color-idx bestSec))
                      code      (stage:fmt-code "D" dIdx)
                      shape     (if (= (strcase (cdr (assoc 'view-key meta))) "CIRCLE") 'CIRCLE 'BOX)
                      mag       (cdr (assoc 'mag meta)))
                ;; Snap 3D detail frame strictly onto parent section plane surface following its exact direction!
                (setq snapRes (stage:snap-detail-to-section obj meta xf secP0 secX secY secZ secHW secHH)
                      effHW   (nth 1 snapRes)
                      effHH   (nth 2 snapRes)
                      ;; Local (u, v) relative to center3d in parent section's EXACT view basis!
                      basis   (math:view-basis (car (sec:resolve-plane (cdr (assoc 'sec-spec bestSec)) center3d)))
                      localU  (vdot (v- (nth 0 snapRes) center3d) (car basis))
                      localV  (vdot (v- (nth 0 snapRes) center3d) (cadr basis)))
                (if (or (/= (strcase (cdr (assoc 'code meta))) code)
                        (/= (cdr (assoc 'color-idx meta)) secColIdx)
                        (/= (cdr (assoc 'parent-handle meta)) (cdr (assoc 'gizmo-handle bestSec)))
                        (member (strcase (vla-get-Name obj)) usedDefNames))
                  (progn
                    (if (/= (strcase (cdr (assoc 'code meta))) code) (setq renumberedAny T))
                    (setq newDef (stage:make-detail-frame-def doc code
                                   (cdr (assoc 'base-hw meta)) (cdr (assoc 'base-hh meta))
                                   shape mag (stage:section-color secColIdx)))
                    (stage:swap-blk-def obj newDef)
                    (setq meta (stage:meta-set
                                 (stage:meta-set
                                   (stage:meta-set meta 'code code)
                                   'color-idx secColIdx)
                                 'parent-handle (cdr (assoc 'gizmo-handle bestSec))))
                    (stage:set-meta obj meta)
                  )
                )
                (setq usedDefNames (cons (strcase (vla-get-Name obj)) usedDefNames)
                      normDets (cons (list (cons 'kind 'DETAIL)
                                           (cons 'code code)
                                           (cons 'parent-code secCode)
                                           (cons 'parent-handle (cdr (assoc 'gizmo-handle bestSec)))
                                           (cons 'local-u localU)
                                           (cons 'local-v localV)
                                           (cons 'hw effHW)
                                           (cons 'hh effHH)
                                           (cons 'shape shape)
                                           (cons 'mag mag)
                                           (cons 'gizmo-handle h)
                                           (cons 'view-title "DETAIL")
                                           (cons 'obj obj))
                                     normDets)
                      dIdx (1+ dIdx))
              )
              (princ (strcat "\n  [WARN] Skipped orphaned Detail " (cdr (assoc 'code meta)) " (no surviving Section Plane)."))
            )
          )
          (setq normDets (reverse normDets))

          ;; 3. Build Canonical State Signatures & Atomic Stage-1 Pre-Pass!
          ;;    Uses translation-invariant 3D extents + orientation/scale (and origin-relative section p0)
          ;;    so A2S-SET-ORIGIN shifts the 3D origin & 2D Canonical Grid with ZERO SOLPROF/ACIS regeneration!
          (setq stepLinkInfo (if isCompP nil (stage:read-step-link ownerHandle))
                sig3d  (if isCompP
                         (strcat "CH:" compHash "|"
                                 (stage:vec-sig (v- maxP minP) 1)
                                 (stage:assembly-xform-sig ents)
                                 "|Q" (itoa compQty))
                         (strcat (stage:vec-sig (v- maxP minP) 1)
                                 (stage:assembly-xform-sig ents)
                                 "|N" (itoa (length ents))
                                 (if (and stepLinkInfo (cdr (assoc 'rev-stamp stepLinkInfo)))
                                   (strcat "|SL" (cdr (assoc 'rev-stamp stepLinkInfo)))
                                   "")))
                asmSig (strcat sig3d
                               "|H" (itoa (a2d:cfg 'show-hidden))
                               "|C" (strcase (vl-princ-to-string (a2d:cfg 'color-mode)))
                               "|EF" (itoa (a2d:cfg-or 'enable-elev-fill 1))
                               "|EM" (strcase (vl-princ-to-string (a2d:cfg-or 'elev-fill-mode "OCCLUDED")))
                               "|B5"))

          ;; Attach exact sig to every View, Section, and Detail (Detail embeds parent Section's sig!)
          (setq normViews
            (mapcar
              (function (lambda (it)
                (cons (cons 'sig (strcat "V|" (stage:vec-sig (cdr (assoc 'vdir it)) 4) "|" asmSig)) it)))
              normViews))
          (setq normSecs
            (mapcar
              (function (lambda (it / xf relP0)
                (setq xf    (cdr (assoc 'xform it))
                      relP0 (v- (cdr (assoc 'p0 xf)) center3d))
                (cons (cons 'sig (strcat "S|" (stage:vec-sig relP0 1)
                                         "|" (stage:vec-sig (cdr (assoc 'z-ax xf)) 4)
                                         "|" asmSig))
                      it)))
              normSecs))
          (setq secSigMap (mapcar (function (lambda (s) (cons (cdr (assoc 'gizmo-handle s)) (cdr (assoc 'sig s))))) normSecs))
          (setq normDets
            (mapcar
              (function (lambda (it / pSig)
                (setq pSig (if (assoc (cdr (assoc 'parent-handle it)) secSigMap)
                             (cdr (assoc (cdr (assoc 'parent-handle it)) secSigMap))
                             ""))
                (cons (cons 'sig (strcat "D|" pSig
                                         "|" (stage:round-str (cdr (assoc 'local-u it)) 1)
                                         "," (stage:round-str (cdr (assoc 'local-v it)) 1)
                                         "|" (stage:round-str (cdr (assoc 'hw it)) 1)
                                         "x" (stage:round-str (cdr (assoc 'hh it)) 1)
                                         "|" (vl-princ-to-string (cdr (assoc 'shape it)))
                                         "|" (stage:round-str (cdr (assoc 'mag it)) 2)))
                      it)))
              normDets))

          ;; Build gizmo-handle -> live item lookup across all Views, Sections, and Details
          (setq allNormItems       (append normViews normSecs normDets)
                itemByGizmo        (mapcar (function (lambda (x) (cons (cdr (assoc 'gizmo-handle x)) x))) allNormItems)
                wantHandles        (mapcar 'car itemByGizmo)
                cachedFrameByGizmo nil
                dirtyAnchorByGizmo nil
                obsoleteCount      0
                existRects         nil
                blkRenPairs        nil
                retagSpecs         nil)

          ;; STAGE 1 PRE-PASS: Cleanly separate A2BR nuclear sweep vs A2B collision-free incremental diff!
          (if forceRebuild
            ;; A2BR: Wipe ALL owned non-A2D-STAGE Model Space outputs (views, frames, titles, cutlines,
            ;; callouts, orphaned blocks, and A2D-* dims/leaders), preserving non-A2D user entities & A2D-STAGE!
            (progn
              (ms2d:delete-all-owner-2d-outputs ownerHandle)
              (setq existingFrames nil)
            )
            ;; A2B Incremental Pre-Pass:
            ;;   (a) Delete all Obsolete frames & entities (deleted gizmos)
            ;;   (b) For Dirty frames: record live MS center + oldVw/oldVh, THEN delete old entities upfront
            ;;   (c) For Cache Hits: collect block-def renames & tag/title renames and execute ATOMICALLY!
            (progn
              (foreach fr existingFrames
                (setq fMeta  (nth 1 fr)
                      gh     (cdr (assoc 'gizmo-handle fMeta))
                      oldCode (cdr (assoc 'view-id fMeta))
                      isDetF (= (strcase (vl-princ-to-string (cdr (assoc 'plane-mode fMeta)))) "DETAIL")
                      item   (if (and gh (/= gh "")) (cdr (assoc gh itemByGizmo)) nil))
                (cond
                  ;; Obsolete / deleted gizmo or legacy non-staged frame -> delete cleanly
                  ((null item)
                    (ms2d:delete-entities-by-view-tag ownerHandle oldCode)
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_TITLE"))
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_CUTLINE"))
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_CALLOUT"))
                    (util:safe-delete (nth 0 fr))
                    (setq obsoleteCount (1+ obsoleteCount))
                  )
                  ;; Check sig match -> handle inside-zone cache hit OR moved-outside clone-back!
                  ((= (cdr (assoc 'sig fMeta)) (cdr (assoc 'sig item)))
                    (setq hasInsideGeom (ms2d:collect-entities-by-view-tag ownerHandle oldCode (not isDetF))
                          detDirtyP     nil)
                    ;; If an Elevation/Section was MOVED outside prev2dZone (0 inside, 1+ outside),
                    ;; leave the outside blocks parked untouched with their tags AND clone a managed copy back!
                    (if (and (not isDetF) (null hasInsideGeom))
                      (progn
                        (setq clonedBackCnt
                          (stage:clone-moved-outside-view-back ownerHandle oldCode (cdr (assoc 'ms-center fMeta))))
                        (if (> clonedBackCnt 0)
                          (setq hasInsideGeom   (ms2d:collect-entities-by-view-tag ownerHandle oldCode T)
                                restored2dCount (1+ restored2dCount))
                        )
                      )
                    )
                    ;; If a Detail inside prev2dZone was moved outside, duplicated, rotated, scaled, or split,
                    ;; cleanly re-XCLIP it from parent Section in Phase D (leaving outside Detail copies untouched!)
                    (if isDetF
                      (setq detDirtyP (stage:detail-needs-rexclip-p ownerHandle oldCode))
                    )
                    (if (and hasInsideGeom (not detDirtyP))
                      (progn
                        (setq liveCtr (cdr (assoc 'ms-center fMeta))
                              cachedFrameByGizmo (cons (cons gh (list fr liveCtr)) cachedFrameByGizmo)
                              existRects (cons (list (car liveCtr)
                                                     (cadr liveCtr)
                                                     (cdr (assoc 'view-w fMeta))
                                                     (cdr (assoc 'view-h fMeta))
                                                     (if (or isDetF
                                                             (member (strcase (cdr (assoc 'plane-mode fMeta))) '("TOP" "BOTTOM" "ISO" "SEC_Z")))
                                                       'TOP 'ELEV))
                                               existRects))
                        (if (and (not isDetF) (/= (strcase oldCode) (strcase (cdr (assoc 'code item)))))
                          (setq blkRenPairs
                            (append blkRenPairs
                              (ms2d:collect-view-block-rename-pairs
                                ownerHandle oldCode (cdr (assoc 'code item)) blkPrefix (cdr (assoc 'view-title item)))))
                        )
                        (if (or (/= (strcase oldCode) (strcase (cdr (assoc 'code item))))
                                (and isDetF
                                     (/= (strcase (vl-princ-to-string (cdr (assoc 'parent-tag fMeta))))
                                         (strcase (cdr (assoc 'parent-code item))))))
                          (progn
                            (setq renumberedAny T)
                            (setq retagSpecs
                              (cons (list oldCode
                                          (cdr (assoc 'code item))
                                          (nth 0 fr)
                                          (cdr (assoc 'view-title item))
                                          (if isDetF (cdr (assoc 'parent-code item)) nil)
                                          isDetF)
                                    retagSpecs))
                          )
                        )
                      )
                      ;; Geometry missing inside zone (and not recoverable by clone) or corrupted Detail -> Dirty
                      (progn
                        (if detDirtyP (setq restored2dCount (1+ restored2dCount)))
                        (setq liveCtr (cdr (assoc 'ms-center fMeta))
                              dirtyAnchorByGizmo
                                (cons (cons gh (list liveCtr
                                                     (float (cdr (assoc 'view-w fMeta)))
                                                     (float (cdr (assoc 'view-h fMeta)))
                                                     oldCode))
                                      dirtyAnchorByGizmo))
                        (ms2d:delete-entities-by-view-tag ownerHandle oldCode)
                        (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_TITLE"))
                        (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_CALLOUT"))
                        (util:safe-delete (nth 0 fr))
                      )
                    )
                  )
                  ;; Dirty (gizmo moved/rotated/flipped/STEP-replaced):
                  ;; Capture stored ms-center & old size, THEN wipe inside-zone entities upfront!
                  (T
                    (setq liveCtr (cdr (assoc 'ms-center fMeta))
                          dirtyAnchorByGizmo
                            (cons (cons gh (list liveCtr
                                                 (float (cdr (assoc 'view-w fMeta)))
                                                 (float (cdr (assoc 'view-h fMeta)))
                                                 oldCode))
                                  dirtyAnchorByGizmo))
                    (ms2d:delete-entities-by-view-tag ownerHandle oldCode)
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_TITLE"))
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_CALLOUT"))
                    (util:safe-delete (nth 0 fr))
                  )
                )
              )
              ;; Execute atomic two-phase block def renames & tag/title/callout retags BEFORE building anything new!
              (if blkRenPairs
                (draft:rename-block-defs-batch doc blkRenPairs)
              )
              (if retagSpecs
                (stage:retag-cached-views-batch ownerHandle (reverse retagSpecs))
              )
            )
          )

          ;; Determine whether ANY View or Section actually needs SOLPROF / ACIS re-projection!
          (setq needSolprof nil)
          (foreach item (append normViews normSecs)
            (if (null (assoc (cdr (assoc 'gizmo-handle item)) cachedFrameByGizmo))
              (setq needSolprof T)
            )
          )

          ;; Baseline 1:1 Model Space origin (below all 3D geometry in -Y, matching A2D middle-gap formula)
          (setq nonDetFr    (if forceRebuild
                              nil
                              (car (vl-remove-if
                                     (function (lambda (f)
                                       (= (strcase (vl-princ-to-string (cdr (assoc 'plane-mode (nth 1 f))))) "DETAIL")))
                                     existingFrames)))
                estSc       (layout:snap-eng-scale
                              (min (/ (* 0.34 (a2d:cfg 'sheet-w)) (max 1.0 maxSpan))
                                   (/ (* 0.34 (a2d:cfg 'sheet-h)) (max 1.0 maxSpan))))
                targetScale (cond
                              ((= (strcase (vl-princ-to-string (a2d:cfg 'scale-mode))) "FIXED")
                               (a2d:parse-scale-str (a2d:cfg 'fixed-scale)))
                              (nonDetFr
                               (cdr (assoc 'scale (nth 1 nonDetFr))))
                              (T (max 0.005 (min 2.0 estSc))))
                uScale      (/ 1.0 (max 1e-4 targetScale))
                gapMS       (max (* 0.35 maxSpan) (* 26.0 uScale))
                middleGap   (if floorYOverride
                              (max (* 0.35 maxSpan) (* 45.0 uScale))
                              (max (* (max 0.2 (a2d:cfg-or 'ms-model-gap-ratio 1.35)) maxSpan)
                                   (* 95.0 uScale)))
                titleDrop   (* 18.0 uScale)
                estIsoH     (+ (* 0.42 (+ spanX spanY)) (* 0.82 spanZ))
                topEstH     (max spanY spanZ estIsoH)
                globalMinY  (if floorYOverride (float floorYOverride) (cadr minP))
                baseMsX     (if baseMsXOverride (float baseMsXOverride) (car minP))
                baseTopY    (- globalMinY middleGap (* 0.5 topEstH))
                baseElevY   (- baseTopY (* 0.5 topEstH) titleDrop gapMS (* 0.5 spanZ))
                layoutShiftedAny nil)

          ;; Determine if <Base>_3D sheet needs rebuild (first build, A2BR, or 3D STEP model changed!)
          (setq exist3dLay    (sheet:find-layout lay3dName)
                prev3dSig     (if exist3dLay (sheet:get-layout-3d-sig exist3dLay) nil)
                need3dRebuild (and (= (a2d:cfg 'enable-3d-sheet) 1)
                                   (or forceRebuild
                                       (null exist3dLay)
                                       (null prev3dSig)
                                       (/= prev3dSig sig3d))))

          ;; Lazy-clone 3D geometry & create scratch viewport ONLY if SOLPROF/ACIS or 3D sheet is needed!
          (setq allTemp nil solids nil others nil features nil
                shapeStats (list (cons 'elongation 1.0) (cons 'flatness 1.0) (cons 'entropy 0.0) (cons 'fill-density 0.65)))
          (if (or needSolprof forceRebuild need3dRebuild)
            (progn
              (setq decomp   (geom:clone-and-explode-input doc ents (a2d:cfg 'max-explode-depth))
                    allTemp  (car decomp)
                    *A2D-TEMP-ENTS* allTemp
                    solids   (cadr decomp)
                    others   (caddr decomp)
                    featData (geom:extract-step-features allTemp)
                    features (car featData)
                    totalVol (cadr featData)
                    shapeStats (algo:analyze-shape features totalVol minP maxP))
            )
          )
          (if needSolprof
            (progn
              (sheet:create-layout doc scratchLay nil)
              (command "_.PSPACE")
              (command "_.ZOOM" "_Window" '(0.0 0.0 0.0) '(200.0 200.0 0.0))
              (command "_.MVIEW" '(10.0 10.0) '(190.0 190.0))
              (command "_.MVIEW" "_ON" (entlast) "")
              (command "_.ZOOM" "_Extents")
            )
          )

          (setq cachedCount 0 rebuiltCount 0 newCount 0)

          ;; ----------------------------------------------------------------
          ;; PHASE A: Build or Reuse Elevation Views (E01, E02...)
          ;; ----------------------------------------------------------------
          (setq liveViews nil)
          (foreach item normViews
            (setq gh        (cdr (assoc 'gizmo-handle item))
                  code      (cdr (assoc 'code item))
                  vKey      (cdr (assoc 'view-key item))
                  vdir      (cdr (assoc 'vdir item))
                  vTitle    (cdr (assoc 'view-title item))
                  exFr      (cdr (assoc gh cachedFrameByGizmo))
                  oldAnchor (cdr (assoc gh dirtyAnchorByGizmo)))
            (if exFr
              ;; CACHE HIT! Already atomically retagged in Stage 1 â€” Phase B2 snaps to canonical grid!
              (progn
                (setq fObj    (nth 0 (nth 0 exFr))
                      exMeta  (a2d:read-view-meta fObj)
                      liveCtr (cdr (assoc 'ms-center exMeta)))
                (setq cachedCount (1+ cachedCount)
                      liveViews (cons (append item
                                        (list (cons 'ms-center  liveCtr)
                                              (cons 'view-w     (cdr (assoc 'view-w exMeta)))
                                              (cons 'view-h     (cdr (assoc 'view-h exMeta)))
                                              (cons 'proj-shift (cdr (assoc 'proj-shift exMeta)))
                                              (cons 'is-cached  T)))
                                      liveViews))
              )
              ;; DIRTY OR NEW -> Generate ONLY this elevation view!
              (progn
                (if oldAnchor
                  (setq oldMsPt      (nth 0 oldAnchor)
                        oldVw        (nth 1 oldAnchor)
                        oldVh        (nth 2 oldAnchor)
                        rebuiltCount (1+ rebuiltCount))
                  (setq oldMsPt  nil
                        oldVw    nil
                        oldVh    nil
                        newCount (1+ newCount))
                )
                (princ (strcat "\n  -> Projecting " vTitle "..."))
                (setq vEnts  (native:run-solprof doc mspace scratchLay solids others center3d vdir)
                      basis  (math:view-basis vdir)
                      dims   (geom:center-ms-ents-with-shift vEnts (not (member vKey '("TOP" "BOTTOM" "ISO"))))
                      vw     (if dims (nth 0 dims) spanX)
                      vh     (if dims (nth 1 dims) spanZ)
                      shX    (if dims (nth 2 dims) 0.0)
                      shY    (if dims (nth 3 dims) 0.0)
                      msPt   (if (and (not forceRebuild) oldMsPt)
                               oldMsPt
                               (stage:alloc-ms-slot existRects
                                 (if (member vKey '("TOP" "BOTTOM" "ISO")) 'TOP 'ELEV)
                                 baseMsX baseElevY baseTopY vw vh gapMS)))
                (if (and oldVw oldVh
                         (or (> (abs (- vw oldVw)) 2.0) (> (abs (- vh oldVh)) 2.0)))
                  (setq viewResizedAny T)
                )
                (setvar "CTAB" "Model")
                (ms2d:place-1to1-view-named doc mspace vEnts msPt targetScale ownerHandle code
                  blkPrefix code vTitle)
                (a2d:create-view-frame-ext mspace ownerHandle code vKey targetScale center3d msPt
                  vw vh (car basis) (cadr basis)
                  (list (cons 'sig (cdr (assoc 'sig item)))
                        (cons 'gizmo-handle gh)
                        (cons 'view-title vTitle)
                        (cons 'proj-shift (list shX shY 0.0))))
                (setq *A2D-ACTIVE-2D-ZONE* (stage:expand-box-2d *A2D-ACTIVE-2D-ZONE* msPt vw vh gapMS))
                (setq existRects (cons (list (car msPt) (cadr msPt) vw vh
                                             (if (member vKey '("TOP" "BOTTOM" "ISO")) 'TOP 'ELEV))
                                       existRects)
                      liveViews (cons (append item
                                        (list (cons 'ms-center  msPt)
                                              (cons 'view-w     vw)
                                              (cons 'view-h     vh)
                                              (cons 'proj-shift (list shX shY 0.0))
                                              (cons 'is-cached  nil)))
                                      liveViews))
              )
            )
          )
          (setq liveViews (reverse liveViews))

          ;; ----------------------------------------------------------------
          ;; PHASE B: Build or Reuse Colored Section Views (S01, S02...)
          ;; ----------------------------------------------------------------
          (setq liveSecs nil)
          (foreach item normSecs
            (setq gh        (cdr (assoc 'gizmo-handle item))
                  code      (cdr (assoc 'code item))
                  secSpec   (cdr (assoc 'sec-spec item))
                  vTitle    (cdr (assoc 'view-title item))
                  ax        (cdr (assoc 'axis secSpec))
                  exFr      (cdr (assoc gh cachedFrameByGizmo))
                  oldAnchor (cdr (assoc gh dirtyAnchorByGizmo)))
            (if exFr
              ;; CACHE HIT! Already atomically retagged in Stage 1 â€” Phase B2 snaps to canonical grid!
              (progn
                (setq fObj    (nth 0 (nth 0 exFr))
                      exMeta  (a2d:read-view-meta fObj)
                      liveCtr (cdr (assoc 'ms-center exMeta)))
                (setq cachedCount (1+ cachedCount)
                      liveSecs (cons (append item
                                       (list (cons 'ms-center  liveCtr)
                                             (cons 'view-w     (cdr (assoc 'view-w exMeta)))
                                             (cons 'view-h     (cdr (assoc 'view-h exMeta)))
                                             (cons 'basis-x    (cdr (assoc 'basis-x exMeta)))
                                             (cons 'basis-y    (cdr (assoc 'basis-y exMeta)))
                                             (cons 'proj-shift (cdr (assoc 'proj-shift exMeta)))
                                             (cons 'is-cached  T)))
                                     liveSecs))
              )
              ;; DIRTY OR NEW -> Cut & project ONLY this Section Plane!
              (progn
                (if oldAnchor
                  (setq oldMsPt (nth 0 oldAnchor)
                        oldVw   (nth 1 oldAnchor)
                        oldVh   (nth 2 oldAnchor))
                  (setq oldMsPt nil oldVw nil oldVh nil)
                )
                (princ (strcat "\n  -> Cutting ACIS (" code ") " vTitle "..."))
                (setq secMS (native:build-section-ms-geometry doc mspace scratchLay solids secSpec center3d))
                (if (null secMS)
                  ;; Empty section cut (plane moved outside 3D model): stale geometry already removed in Stage 1;
                  ;; warn cleanly and skip placing any empty frame/title until the plane cuts the model again!
                  (progn
                    (if oldAnchor (setq obsoleteCount (1+ obsoleteCount)))
                    (if (= (getvar "NOMUTT") 1)
                      (progn
                        (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
                        (princ (strcat "\n  [A2D-BUILD WARN] Section " code
                                       " does not intersect 3D geometry â€” skipped (stale view removed)."))
                        (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
                      )
                      (princ (strcat "\n  [A2D-BUILD WARN] Section " code
                                     " does not intersect 3D geometry â€” skipped (stale view removed)."))
                    )
                  )
                  (progn
                    (if oldAnchor
                      (setq rebuiltCount (1+ rebuiltCount))
                      (setq newCount     (1+ newCount))
                    )
                    (setq basis (math:view-basis (car (sec:resolve-plane secSpec center3d)))
                          dims  (geom:center-ms-ents-with-shift secMS (/= ax 'Z))
                          vw    (if dims (nth 0 dims) spanX)
                          vh    (if dims (nth 1 dims) spanZ)
                          shX   (if dims (nth 2 dims) 0.0)
                          shY   (if dims (nth 3 dims) 0.0)
                          msPt  (if (and (not forceRebuild) oldMsPt)
                                  oldMsPt
                                  (stage:alloc-ms-slot existRects
                                    (if (= ax 'Z) 'TOP 'ELEV)
                                    baseMsX baseElevY baseTopY vw vh gapMS)))
                    (if (and oldVw oldVh
                             (or (> (abs (- vw oldVw)) 2.0) (> (abs (- vh oldVh)) 2.0)))
                      (setq viewResizedAny T)
                    )
                    (setvar "CTAB" "Model")
                    ;; Package visible/hidden SOLPROF curves & grouped A2D-SECTION cut regions into named blocks tagged with code!
                    (ms2d:place-1to1-view-named doc mspace secMS msPt targetScale ownerHandle code
                      blkPrefix code vTitle)
                    (a2d:create-view-frame-ext mspace ownerHandle code (strcat "SEC_" (vl-princ-to-string ax))
                      targetScale center3d msPt vw vh (car basis) (cadr basis)
                      (list (cons 'sig (cdr (assoc 'sig item)))
                            (cons 'gizmo-handle gh)
                            (cons 'view-title vTitle)
                            (cons 'proj-shift (list shX shY 0.0))))
                    (setq *A2D-ACTIVE-2D-ZONE* (stage:expand-box-2d *A2D-ACTIVE-2D-ZONE* msPt vw vh gapMS))
                    (setq existRects (cons (list (car msPt) (cadr msPt) vw vh (if (= ax 'Z) 'TOP 'ELEV)) existRects)
                          liveSecs (cons (append item
                                           (list (cons 'ms-center  msPt)
                                                 (cons 'view-w     vw)
                                                 (cons 'view-h     vh)
                                                 (cons 'basis-x    (car basis))
                                                 (cons 'basis-y    (cadr basis))
                                                 (cons 'proj-shift (list shX shY 0.0))
                                                 (cons 'is-cached  nil)))
                                         liveSecs))
                  )
                )
              )
            )
          )
          (setq liveSecs (reverse liveSecs))

          ;; Clean up temporary 3D clones & scratch layout immediately after SOLPROF/ACIS phase
          (foreach obj allTemp (util:safe-delete obj))
          (setq *A2D-TEMP-ENTS* nil allTemp nil)
          (setq sLay (sheet:find-layout scratchLay))
          (if (util:live-vla-p sLay)
            (progn (setvar "CTAB" "Model") (util:safe-delete sLay))
          )

          ;; ----------------------------------------------------------------
          ;; PHASE B2: 3D-Anchored Canonical Grid Enforcement & Title Sync
          ;;   - Recomputes strict canonical top/elevation rows below THIS assembly's 3D origin on
          ;;     EVERY A2B & A2BR, deduplicating inside-zone copies & restoring full transform (0 deg, 1:1),
          ;;     while leaving outside copied blocks untouched with their exact blocks & tags!
          ;; ----------------------------------------------------------------
          (setvar "CTAB" "Model")
          (setq topMaxH nil elevMaxH nil)
          (foreach item liveViews
            (setq vh (max 1.0 (float (cdr (assoc 'view-h item)))))
            (if (member (cdr (assoc 'view-key item)) '("TOP" "BOTTOM" "ISO"))
              (setq topMaxH  (if topMaxH  (max topMaxH  vh) vh))
              (setq elevMaxH (if elevMaxH (max elevMaxH vh) vh))
            )
          )
          (foreach item liveSecs
            (setq vh (max 1.0 (float (cdr (assoc 'view-h item))))
                  ax (cdr (assoc 'axis (cdr (assoc 'sec-spec item)))))
            (if (= ax 'Z)
              (setq topMaxH  (if topMaxH  (max topMaxH  vh) vh))
              (setq elevMaxH (if elevMaxH (max elevMaxH vh) vh))
            )
          )
          (foreach item normDets
            (setq vh (max 2.0 (* 2.0 (float (cdr (assoc 'hh item))))))
            (setq topMaxH (if topMaxH (max topMaxH vh) vh))
          )

          (if topMaxH
            (setq baseTopY  (- globalMinY middleGap (* 0.5 topMaxH))
                  baseElevY (- baseTopY (* 0.5 topMaxH) titleDrop gapMS
                               (* 0.5 (if elevMaxH elevMaxH spanZ))))
            (setq baseElevY (- globalMinY middleGap (* 0.5 (if elevMaxH elevMaxH spanZ)))
                  baseTopY  baseElevY)
          )

          (setq curTopX      baseMsX
                curElevX     baseMsX
                updatedViews nil
                updatedSecs  nil)

          (foreach item liveViews
            (setq code     (cdr (assoc 'code item))
                  isCached (cdr (assoc 'is-cached item))
                  vKey     (cdr (assoc 'view-key item))
                  vTitle   (cdr (assoc 'view-title item))
                  vw       (max 1.0 (float (cdr (assoc 'view-w item))))
                  vh       (max 1.0 (float (cdr (assoc 'view-h item))))
                  isTopRow (member vKey '("TOP" "BOTTOM" "ISO")))
            (if isTopRow
              (setq canonPt (list (+ curTopX (* 0.5 vw)) baseTopY 0.0)
                    curTopX (+ curTopX vw gapMS))
              (setq canonPt  (list (+ curElevX (* 0.5 vw)) baseElevY 0.0)
                    curElevX (+ curElevX vw gapMS))
            )
            (setq relocRes (stage:relocate-view-to-pt ownerHandle code canonPt
                             (cdr (assoc 'ms-center item)) nil nil))
            (if (nth 0 relocRes) (setq layoutShiftedAny T))
            (if (nth 1 relocRes) (setq restored2dCount (1+ restored2dCount)))
            (setq dup2dDelCount (+ dup2dDelCount (nth 2 relocRes))
                  *A2D-ACTIVE-2D-ZONE* (stage:expand-box-2d *A2D-ACTIVE-2D-ZONE* canonPt vw vh gapMS))
            ;; Cache-hit titles were ALREADY atomically retagged in Stage 1; rebuilt/new had old titles deleted.
            (stage:sync-view-title-block doc mspace ownerHandle (if isCached code nil) code vTitle
              canonPt vh targetScale)
            (setq updatedViews
              (cons (subst (cons 'ms-center canonPt) (assoc 'ms-center item) item)
                    updatedViews))
          )
          (setq liveViews (reverse updatedViews))

          (foreach item liveSecs
            (setq code     (cdr (assoc 'code item))
                  isCached (cdr (assoc 'is-cached item))
                  vTitle   (cdr (assoc 'view-title item))
                  vw       (max 1.0 (float (cdr (assoc 'view-w item))))
                  vh       (max 1.0 (float (cdr (assoc 'view-h item))))
                  ax       (cdr (assoc 'axis (cdr (assoc 'sec-spec item))))
                  isTopRow (= ax 'Z))
            (if isTopRow
              (setq canonPt (list (+ curTopX (* 0.5 vw)) baseTopY 0.0)
                    curTopX (+ curTopX vw gapMS))
              (setq canonPt  (list (+ curElevX (* 0.5 vw)) baseElevY 0.0)
                    curElevX (+ curElevX vw gapMS))
            )
            (setq relocRes (stage:relocate-view-to-pt ownerHandle code canonPt
                             (cdr (assoc 'ms-center item)) nil nil))
            (if (nth 0 relocRes) (setq layoutShiftedAny T))
            (if (nth 1 relocRes) (setq restored2dCount (1+ restored2dCount)))
            (setq dup2dDelCount (+ dup2dDelCount (nth 2 relocRes))
                  *A2D-ACTIVE-2D-ZONE* (stage:expand-box-2d *A2D-ACTIVE-2D-ZONE* canonPt vw vh gapMS))
            (stage:sync-view-title-block doc mspace ownerHandle (if isCached code nil) code vTitle
              canonPt vh targetScale)
            (setq updatedSecs
              (cons (subst (cons 'ms-center canonPt) (assoc 'ms-center item) item)
                    updatedSecs))
          )
          (setq liveSecs (reverse updatedSecs))

          ;; ----------------------------------------------------------------
          ;; PHASE C: Wipe ALL Old Cutlines & Draw Fresh 1:1 Cutlines on FRONT / TOP
          ;;          (Zero ghost cutlines after delete/renumber/rotate!)
          ;; ----------------------------------------------------------------
          (setvar "CTAB" "Model")
          (ms2d:delete-all-owner-cutlines ownerHandle)
          (setq frontView (car (vl-remove-if-not (function (lambda (v) (= (cdr (assoc 'view-key v)) "FRONT"))) liveViews))
                topView   (car (vl-remove-if-not (function (lambda (v) (= (cdr (assoc 'view-key v)) "TOP")))   liveViews)))
          (if frontView
            (setq fSh  (if (cdr (assoc 'proj-shift frontView)) (cdr (assoc 'proj-shift frontView)) '(0.0 0.0 0.0))
                  fCtr (list (- (car  (cdr (assoc 'ms-center frontView))) (car  fSh))
                             (- (cadr (cdr (assoc 'ms-center frontView))) (cadr fSh))))
          )
          (if topView
            (setq tSh  (if (cdr (assoc 'proj-shift topView)) (cdr (assoc 'proj-shift topView)) '(0.0 0.0 0.0))
                  tCtr (list (- (car  (cdr (assoc 'ms-center topView))) (car  tSh))
                             (- (cadr (cdr (assoc 'ms-center topView))) (cadr tSh))))
          )
          (foreach secEntry liveSecs
            (setq code    (cdr (assoc 'code secEntry))
                  secSpec (cdr (assoc 'sec-spec secEntry))
                  ax      (cdr (assoc 'axis secSpec))
                  callTag (strcat code "_CUTLINE"))
            (cond
              ((and (or (= ax 'X) (= ax 'Z)) frontView)
                (foreach o (draft:draw-cut-line-ms mspace
                             fCtr
                             (cdr (assoc 'view-w frontView))
                             (cdr (assoc 'view-h frontView))
                             secSpec center3d targetScale ownerHandle "FRONT")
                  (a2d:set-ent-view-tag o ownerHandle callTag)
                )
              )
              ((and (or (= ax 'Y) (= ax 'CUSTOM)) topView)
                (foreach o (draft:draw-cut-line-ms mspace
                             tCtr
                             (cdr (assoc 'view-w topView))
                             (cdr (assoc 'view-h topView))
                             secSpec center3d targetScale ownerHandle "TOP")
                  (a2d:set-ent-view-tag o ownerHandle callTag)
                )
              )
            )
          )

          ;; ----------------------------------------------------------------
          ;; PHASE D: Build or Reuse Embedded Detail Views (D01, D02...)
          ;;          Strictly XCLIPped from the FULL generated parent Section!
          ;; ----------------------------------------------------------------
          (setq liveDets nil)
          (foreach item normDets
            (setq gh        (cdr (assoc 'gizmo-handle item))
                  code      (cdr (assoc 'code item))
                  secCode   (cdr (assoc 'parent-code item))
                  vTitle    (cdr (assoc 'view-title item))
                  localU    (cdr (assoc 'local-u item))
                  localV    (cdr (assoc 'local-v item))
                  effHW     (cdr (assoc 'hw item))
                  effHH     (cdr (assoc 'hh item))
                  detW      (max 2.0 (* 2.0 effHW))
                  detH      (max 2.0 (* 2.0 effHH))
                  shape     (cdr (assoc 'shape item))
                  mag       (cdr (assoc 'mag item))
                  callTag   (strcat code "_CALLOUT")
                  exFr      (cdr (assoc gh cachedFrameByGizmo))
                  oldAnchor (cdr (assoc gh dirtyAnchorByGizmo))
                  parentEntry (car (vl-remove-if-not
                                     (function (lambda (s) (= (cdr (assoc 'gizmo-handle s))
                                                              (cdr (assoc 'parent-handle item)))))
                                     liveSecs)))
            (if parentEntry
              (progn
                (setq pMsPt      (cdr (assoc 'ms-center parentEntry))
                      pShiftX    (car  (cdr (assoc 'proj-shift parentEntry)))
                      pShiftY    (cadr (cdr (assoc 'proj-shift parentEntry)))
                      srcPtOnSec (list (+ (car pMsPt)  (- localU pShiftX))
                                       (+ (cadr pMsPt) (- localV pShiftY))
                                       0.0))

                (if exFr
                  ;; CACHE HIT! Already atomically retagged in Stage 1 â€” snap to canonical Top row slot!
                  (progn
                    (setq fObj    (nth 0 (nth 0 exFr))
                          exMeta  (a2d:read-view-meta fObj)
                          canonPt (list (+ curTopX (* 0.5 detW)) baseTopY 0.0)
                          curTopX (+ curTopX detW gapMS))
                    (setq relocRes (stage:relocate-view-to-pt ownerHandle code canonPt
                                     (cdr (assoc 'ms-center exMeta)) T nil))
                    (if (nth 0 relocRes) (setq layoutShiftedAny T))
                    (if (nth 1 relocRes) (setq restored2dCount (1+ restored2dCount)))
                    (setq dup2dDelCount (+ dup2dDelCount (nth 2 relocRes))
                          *A2D-ACTIVE-2D-ZONE* (stage:expand-box-2d *A2D-ACTIVE-2D-ZONE* canonPt detW detH gapMS))
                    (stage:sync-view-title-block doc mspace ownerHandle code code vTitle
                      canonPt detH (* targetScale mag))
                    ;; Refresh detail callout block strictly onto parent Section's final live position
                    (ms2d:delete-entities-by-view-tag ownerHandle callTag)
                    (sym:place-detail-callout-block doc mspace srcPtOnSec effHW effHH shape code
                      (/ 1.0 (max 1e-6 targetScale)) ownerHandle callTag)
                    (setq cachedCount (1+ cachedCount)
                          liveDets (cons (append item
                                           (list (cons 'ms-center canonPt)
                                                 (cons 'view-w    detW)
                                                 (cons 'view-h    detH)))
                                         liveDets))
                  )
                  ;; DIRTY OR NEW -> Select FULL parent section geometry and XCLIP cleanly at canonical Top slot!
                  (progn
                    (if oldAnchor
                      (progn
                        (setq oldMsPt (nth 0 oldAnchor)
                              oldVw   (nth 1 oldAnchor)
                              oldVh   (nth 2 oldAnchor))
                        (if (or (> (abs (- oldVw detW)) 2.0) (> (abs (- oldVh detH)) 2.0))
                          (setq detSizeChanged T)
                        )
                        (setq rebuiltCount (1+ rebuiltCount))
                      )
                      (setq oldMsPt nil newCount (1+ newCount))
                    )
                    (setq msPt    (list (+ curTopX (* 0.5 detW)) baseTopY 0.0)
                          curTopX (+ curTopX detW gapMS))
                    (if (and oldMsPt (> (vdist2d oldMsPt msPt) 0.05))
                      (setq layoutShiftedAny T)
                    )
                    ;; Select 100% of parent Section's generated 1:1 entities inside zone (shared block defs!)
                    (setq secEnts (ms2d:collect-entities-by-view-tag ownerHandle secCode T))
                    (if secEnts
                      (progn
                        (princ (strcat "\n  -> XCLIPping (" code ") " vTitle " from full Section " secCode
                                       " (" (itoa (length secEnts)) " entities)..."))
                        (setq detMeta (ms2d:create-section-xclip-detail
                                        doc mspace secEnts srcPtOnSec effHW effHH shape mag
                                        targetScale msPt ownerHandle code))
                        (if detMeta
                          (progn
                            (a2d:create-view-frame-ext mspace ownerHandle code "DETAIL"
                              (cdr (assoc 'vp-scale detMeta)) center3d msPt
                              detW detH
                              (cdr (assoc 'basis-x parentEntry))
                              (cdr (assoc 'basis-y parentEntry))
                              (list (cons 'sig (cdr (assoc 'sig item)))
                                    (cons 'gizmo-handle gh)
                                    (cons 'view-title vTitle)
                                    (cons 'parent-tag secCode)))
                            (setq *A2D-ACTIVE-2D-ZONE* (stage:expand-box-2d *A2D-ACTIVE-2D-ZONE* msPt detW detH gapMS))
                            ;; Place attributed Drawing Title Block ("(D01) DETAIL") below the 1:1 Detail cutout!
                            (stage:sync-view-title-block doc mspace ownerHandle nil code vTitle
                              msPt detH (cdr (assoc 'vp-scale detMeta)))
                            ;; Place combined attributed Detail Callout Block ON the 1:1 parent Section view!
                            (ms2d:delete-entities-by-view-tag ownerHandle callTag)
                            (sym:place-detail-callout-block doc mspace srcPtOnSec effHW effHH shape code
                              (/ 1.0 (max 1e-6 targetScale)) ownerHandle callTag)
                            (setq existRects (cons (list (car msPt) (cadr msPt) detW detH 'TOP) existRects)
                                  liveDets (cons (append item
                                                   (list (cons 'ms-center msPt)
                                                         (cons 'view-w detW)
                                                         (cons 'view-h detH)))
                                                 liveDets))
                          )
                        )
                      )
                      (princ (strcat "\n  [WARN] Parent Section " secCode " has no 1:1 geometry to XCLIP for " code "."))
                    )
                  )
                )
              )
            )
          )
          (setq liveDets (reverse liveDets))

          ;; ----------------------------------------------------------------
          ;; PHASE D1: Sweep Orphaned A2D Entities strictly inside prev2dZone &
          ;;           Draw Updated Three-Level Zone Boxes on layer A2D-ZONE!
          ;; ----------------------------------------------------------------
          (setvar "CTAB" "Model")
          (setq validTags nil)
          (foreach item liveViews
            (setq validTags (cons (cdr (assoc 'code item))
                                  (cons (strcat (cdr (assoc 'code item)) "_TITLE") validTags)))
          )
          (foreach item liveSecs
            (setq validTags (cons (cdr (assoc 'code item))
                                  (cons (strcat (cdr (assoc 'code item)) "_TITLE")
                                        (cons (strcat (cdr (assoc 'code item)) "_CUTLINE") validTags))))
          )
          (foreach item liveDets
            (setq validTags (cons (cdr (assoc 'code item))
                                  (cons (strcat (cdr (assoc 'code item)) "_TITLE")
                                        (cons (strcat (cdr (assoc 'code item)) "_CALLOUT") validTags))))
          )
          (if prev2dZone
            (setq orphanDelCnt (stage:sweep-orphan-2d-inside-zone ownerHandle prev2dZone validTags)
                  dup2dDelCount (+ dup2dDelCount orphanDelCnt))
          )
          (setq new2dZone (stage:draw-three-level-zones doc mspace ownerHandle
                            (strcat dispRawName qtySuffix) minP maxP
                            liveViews liveSecs liveDets targetScale gapMS)
                *A2D-ACTIVE-2D-ZONE* new2dZone)

          ;; Restore original layer locks right BEFORE R2L runs so R2L sees true lock states
          ;; and applies/restores LOCK=YES layers accurately!
          (if preLockedLayers
            (progn
              (stage:restore-layer-locks doc preLockedLayers)
              (setq preLockedLayers nil
                    *A2D-BUILD-LOCKED-LAYERS* nil)
            )
          )

          ;; ----------------------------------------------------------------
          ;; PHASE D2: Zero-Prompt RGB-to-Layer Sync from Editable Staging MText
          ;;           Signature-cached: skips unchanged views & MText with zero Regen!
          ;;           Fault-isolated: an unexpected R2L error never aborts A2B or sheets.
          ;; ----------------------------------------------------------------
          (setq r2lCallRes nil
                *A2D-R2L-CARD-OWNER* (if isCompP masterOwner nil))
          (cond
            ((fboundp 'a2d:r2l-apply-to-assembly-ex)
              (setq r2lCallRes
                (vl-catch-all-apply
                  'a2d:r2l-apply-to-assembly-ex
                  (list doc ownerHandle
                    (append (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveViews)
                            (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveSecs)
                            (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveDets))
                    targetScale
                    forceRebuild)))
            )
            ((fboundp 'a2d:r2l-apply-to-assembly)
              (setq r2lCallRes
                (vl-catch-all-apply
                  'a2d:r2l-apply-to-assembly
                  (list doc ownerHandle
                    (append (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveViews)
                            (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveSecs)
                            (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveDets))
                    targetScale)))
            )
          )
          (setq *A2D-R2L-CARD-OWNER* nil)
          (if (vl-catch-all-error-p r2lCallRes)
            (progn
              (setq *R2L-LayersAllUnlocked* nil
                    *R2L-XDataAppsReady*    nil)
              (if (= (getvar "NOMUTT") 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [A2D-R2L WARN] Sync encountered an error ("
                             (vl-catch-all-error-message r2lCallRes)
                             ") - keeping completed changes and continuing build."))
              (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
            )
          )

          ;; Advance global MS X cursor cleanly past this assembly's 1:1 footprint
          (setq *A2D-MS2D-NEXT-X*
            (max (if *A2D-MS2D-NEXT-X* *A2D-MS2D-NEXT-X* (+ baseMsX maxSpan))
                 (+ (max curTopX curElevX) gapMS)))

          ;; ----------------------------------------------------------------
          ;; PHASE E: Smart Paper Space <Base>_2D & <Base>_3D Sheet Refresh
          ;;          (Preserves all manual non-A2D Paper Space annotations/titleblocks!)
          ;; ----------------------------------------------------------------
          (setq exist2dLay       (sheet:find-layout (strcat baseName sfx))
                needSheetRebuild (stage:should-rebuild-2d-sheets
                                   forceRebuild exist2dLay obsoleteCount newCount
                                   renumberedAny detSizeChanged viewResizedAny
                                   viewMovedAny layoutShiftedAny cfgSheetChanged)
                createdLayouts   nil)
          (if (= (a2d:cfg 'enable-2d-sheets) 1)
            (if needSheetRebuild
              (progn
                (setq sheetRes (stage:rebuild-2d-sheets doc baseName ownerHandle shapeStats
                                 (max (length ents) (length features))
                                 liveViews liveSecs liveDets))
                (if sheetRes (setq createdLayouts (car sheetRes)))
              )
              (setq createdLayouts (list (strcat baseName sfx)))
            )
          )

          ;; Rebuild <Base>_3D on first build, A2BR, OR when the 3D STEP model changed!
          ;; Uses sheet:ensure-or-clean-a2d-layout so manual Paper Space annotations on _3D stay intact!
          (if need3dRebuild
            (progn
              (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
              (setq lay3dObj (sheet:ensure-or-clean-a2d-layout doc lay3dName ownerHandle)
                    lay3dBlk (vla-get-Block lay3dObj)
                    createdLayouts (append createdLayouts (list lay3dName))
                    sw  (a2d:cfg 'sheet-w) sh (a2d:cfg 'sheet-h)
                    ml  (a2d:cfg 'margin-left) mo (a2d:cfg 'margin-other)
                    tbh (a2d:cfg 'tb-h))
              (sheet:draw-iso-frame lay3dBlk baseName "3D PRESENTATION VIEWS" "AUTO FIT"
                shapeStats (max (length ents) (length features)) (length liveSecs) (length liveDets) 0.84)
              (command "_.PSPACE")
              (command "_.ZOOM" "_Extents")
              (setq heroDir  (algo:pca-hero-vdir shapeStats)
                    rearDir  (vnorm (list (- (car heroDir)) (- (cadr heroDir)) (caddr heroDir)))
                    top3dDir (vnorm (list (* 0.55 (car heroDir)) (* 0.65 (cadr heroDir)) 1.35))
                    xrayDir  (vnorm '(1.0 -1.35 0.72))
                    ux1 (+ ml 10.0)    uy1 (+ mo tbh 12.0)
                    ux2 (- sw mo 10.0) uy2 (- sh mo 10.0)
                    vpGap 16.0
                    vpW (* 0.5 (- (- ux2 ux1) vpGap))
                    vpH (* 0.5 (- (- uy2 uy1) vpGap))
                    vsPrim (a2d:cfg 'vs-3d-primary))
              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) vpW vpH
                heroDir (list vsPrim "Shaded with edges" "Shaded")
                (strcat "3D VIEW 1 - HERO (" (strcase vsPrim) ")"))
              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 vpH vpGap (* 0.5 vpH)) vpW vpH
                rearDir '("Conceptual" "Realistic")
                "3D VIEW 2 - REVERSE ISOMETRIC")
              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 (* 0.5 vpW)) (+ uy1 (* 0.5 vpH)) vpW vpH
                top3dDir '("Shaded with edges" "Shaded")
                "3D VIEW 3 - ELEVATED OVERVIEW")
              (native:create-3d-mview lay3dBlk center3d minP maxP
                (+ ux1 vpW vpGap (* 0.5 vpW)) (+ uy1 (* 0.5 vpH)) vpW vpH
                xrayDir '("X-Ray" "X-ray" "Wireframe")
                "3D VIEW 4 - X-RAY INSPECTION")
              (command "_.ZOOM" "_Extents")
              (sheet:set-layout-3d-sig lay3dObj sig3d)
            )
          )

          (draft:hide-vpframe-layer doc)
          (if createdLayouts
            (progn (setvar "CTAB" (car createdLayouts)) (command "_.ZOOM" "_Extents"))
            (setvar "CTAB" "Model")
          )

          (setq tEnd    (* 86400.0 (getvar "TDUSRTIMER"))
                elapsed (max 0.0 (- tEnd tStart))
                layStatus (cond
                            ((and (= (a2d:cfg 'enable-2d-sheets) 0) (= (a2d:cfg 'enable-3d-sheet) 0)) "Off")
                            ((or (and (= (a2d:cfg 'enable-2d-sheets) 1) needSheetRebuild) need3dRebuild) "Synced")
                            (T "In-Place")))
          (if (= (getvar "NOMUTT") 1)
            (progn
              (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
              (princ (strcat "\n[" (if forceRebuild "A2D-REBUILD OK" "A2D-BUILD OK") "] " baseName
                             " | E:" (itoa (length liveViews))
                             " S:" (itoa (length liveSecs))
                             " D:" (itoa (length liveDets))
                             " | Cached:" (itoa cachedCount)
                             " Updated:" (itoa rebuiltCount)
                             " Added:" (itoa newCount)
                             " Removed:" (itoa obsoleteCount)
                             (if (> restored2dCount 0) (strcat " Restored:" (itoa restored2dCount)) "")
                             (if (> dup2dDelCount 0)   (strcat " Dedup:"    (itoa dup2dDelCount))   "")
                             " | Layout:" layStatus
                             " (" (rtos elapsed 2 2) "s)\n"))
              (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
            )
            (princ (strcat "\n[" (if forceRebuild "A2D-REBUILD OK" "A2D-BUILD OK") "] " baseName
                           " | E:" (itoa (length liveViews))
                           " S:" (itoa (length liveSecs))
                           " D:" (itoa (length liveDets))
                           " | Cached:" (itoa cachedCount)
                           " Updated:" (itoa rebuiltCount)
                           " Added:" (itoa newCount)
                           " Removed:" (itoa obsoleteCount)
                           (if (> restored2dCount 0) (strcat " Restored:" (itoa restored2dCount)) "")
                           (if (> dup2dDelCount 0)   (strcat " Dedup:"    (itoa dup2dDelCount))   "")
                           " | Layout:" layStatus
                           " (" (rtos elapsed 2 2) "s)\n"))
          )
          ;; ----------------------------------------------------------------
          ;; PHASE F: Persist Complete Drawing & Cache Snapshot to A2D_MASTER_SCHEMA
          ;; ----------------------------------------------------------------
          (if isCompP
            (if (fboundp 'cache:sync-component-build)
              (cache:sync-component-build doc masterOwner compId ownerHandle compHash
                liveViews liveSecs liveDets targetScale new2dZone)
            )
            (if (fboundp 'cache:sync-assembly-record)
              (cache:sync-assembly-record doc ownerHandle rawName membersCsv baseName sig3d asmSig
                liveViews liveSecs liveDets targetScale new2dZone)
            )
          )

          (setq buildRes (list baseName createdLayouts new2dZone))
        )
      )
    )
  )
  (setq *A2D-ACTIVE-2D-ZONE* nil
        *A2D-R2L-CARD-OWNER* nil)
  (if preLockedLayers
    (progn
      (stage:restore-layer-locks doc preLockedLayers)
      (setq preLockedLayers nil
            *A2D-BUILD-LOCKED-LAYERS* nil)
    )
  )
  (if (fboundp 'a2d:cfg-restore-scoped) (a2d:cfg-restore-scoped))
  buildRes
)

;; ============================================================================
;; COMMAND 7 & 8: A2D-BUILD (A2B / A2D-UPDATE) & A2D-REBUILD (A2BR)
;;   - A2D-BUILD   : 1-Click Smart Incremental Build/Update (cache-aware)
;;   - A2D-REBUILD : 1-Click Full Clean Regeneration (bypasses cache, rebuilds all views & sheets)
;; Both support PickFirst selection to target specific staged assemblies, or all staged assemblies.
;; ============================================================================
(defun stage:run-build (forceRebuild / *error* doc mspace oldCmd oldOs oldLay oldTab oldXclip oldPslt
                                       oldRegenMode oldHighlight oldLayRegen oldNomutt
                                       cmdTag autoActive scratchLay ssPick i ent obj meta cMeta compFound
                                       targetOwners pickedCompTargets
                                       allGizmos ownerMap cachedAsms asm g own pair all3dEnts all3dBB usedBases
                                       guardLocked guardRes newOwnerMap r3d d3d c3d
                                       mOwn mName mCsv dismRes compSettings compsList projectMasterP
                                       masterEnts masterBB masterZone2d compBaseX compFloorY stripGap
                                       cRec cOwn cId cName cGuardRes cRes cZone2d tComp mAsm compCard
                                       res clean-up restore-auto-cfg)
  (setq doc          (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace       (vla-get-ModelSpace doc)
        oldCmd       (getvar "CMDECHO")
        oldOs        (getvar "OSMODE")
        oldLay       (getvar "CLAYER")
        oldTab       (getvar "CTAB")
        oldXclip     (getvar "XCLIPFRAME")
        oldPslt      (getvar "PSLTSCALE")
        oldRegenMode (getvar "REGENMODE")
        oldHighlight (getvar "HIGHLIGHT")
        oldLayRegen  (getvar "LAYOUTREGENCTL")
        oldNomutt    (getvar "NOMUTT")
        cmdTag       (if forceRebuild "A2D-REBUILD" "A2D-BUILD")
        scratchLay   "_A2D_SCRATCH_STAGE"
        autoActive   nil)

  (defun restore-auto-cfg ()
    (while (and (boundp '*A2D-STAGE-CFG-STACK*) *A2D-STAGE-CFG-STACK* (fboundp 'a2d:cfg-restore-scoped))
      (a2d:cfg-restore-scoped)
    )
    (if autoActive
      (progn (setq autoActive nil) (a2d:end-auto-cfg))
    )
  )

  (defun clean-up ( / sLay layRec lName toDel layEnt o)
    (setq *A2D-ACTIVE-2D-ZONE*       nil
          *A2D-R2L-CARD-OWNER*       nil
          *A2D-BUILD-OVERWROTE-LAYERS* nil)
    (foreach o *A2D-SOLPROF-TMP* (util:safe-delete o))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach o *A2D-TEMP-ENTS* (util:safe-delete o))
    (setq *A2D-TEMP-ENTS* nil)
    (if (fboundp 'CadSetup:A2dSweepTempDebris)
      (vl-catch-all-apply 'CadSetup:A2dSweepTempDebris nil)
    )
    (setq sLay (sheet:find-layout scratchLay))
    (if (util:live-vla-p sLay)
      (progn (vl-catch-all-apply 'setvar (list "CTAB" "Model")) (util:safe-delete sLay))
    )
    ;; Purge empty _A2D_TEMP_WORK / SOLPROF PV-*/PH-* layers
    (setq layRec (tblnext "LAYER" T) toDel nil)
    (while layRec
      (setq lName (cdr (assoc 2 layRec)))
      (if (and lName (wcmatch (strcase lName) "_A2D_TEMP_WORK,PV-*,PH-*"))
        (setq toDel (cons lName toDel))
      )
      (setq layRec (tblnext "LAYER"))
    )
    (foreach lName toDel
      (if (setq layEnt (tblobjname "LAYER" lName))
        (util:safe-delete (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
      )
    )
    (stage:sysvar-snapshot-restore)
    (a2d:undo-end doc)
    (restore-auto-cfg)
  )

  (defun *error* (msg)
    (setq *A2D-ACTIVE-2D-ZONE*         nil
          *A2D-R2L-CARD-OWNER*         nil
          *A2D-BUILD-OVERWROTE-LAYERS* nil
          *R2L-LayersAllUnlocked*      nil
          *R2L-XDataAppsReady*         nil)
    (if (and (boundp '*A2D-BUILD-LOCKED-LAYERS*) *A2D-BUILD-LOCKED-LAYERS*)
      (progn
        (stage:restore-layer-locks doc *A2D-BUILD-LOCKED-LAYERS*)
        (setq *A2D-BUILD-LOCKED-LAYERS* nil)
      )
    )
    (if (numberp oldNomutt)    (vl-catch-all-apply 'setvar (list "NOMUTT" oldNomutt)))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[" cmdTag " Error]: " msg "\n"))
    )
    (foreach o *A2D-SOLPROF-TMP* (util:safe-delete o))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach o *A2D-TEMP-ENTS* (util:safe-delete o))
    (setq *A2D-TEMP-ENTS* nil)
    (if (fboundp 'CadSetup:A2dSweepTempDebris)
      (vl-catch-all-apply 'CadSetup:A2dSweepTempDebris nil)
    )
    (stage:sysvar-snapshot-restore)
    (a2d:undo-reset doc)
    (restore-auto-cfg)
    (princ)
  )

  ;; Auto-recover any leaked temp debris or sysvars from a previous aborted/crashed build!
  (stage:recover-session doc T)

  ;; Inspect PickFirst selection (supports surgical single-component rebuild OR Master assembly build!)
  (setq targetOwners      nil
        pickedCompTargets nil
        ssPick            (ssget "_I"))
  (if ssPick
    (progn
      (setq i 0)
      (while (< i (sslength ssPick))
        (setq ent (ssname ssPick i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (util:live-vla-p obj)
          (progn
            (setq meta      (stage:read-meta obj)
                  cMeta     (if (fboundp 'dism:read-comp-meta) (dism:read-comp-meta obj) nil)
                  own       (cond
                              (cMeta (vla-get-Handle obj))
                              (meta  (cdr (assoc 'owner meta)))
                              (T     (vla-get-Handle obj)))
                  compFound (if (fboundp 'cache:find-component-by-owner)
                              (cache:find-component-by-owner own)
                              nil))
            (if compFound
              (if (not (vl-some (function (lambda (x) (= (strcase (cache:alist-get (nth 1 x) 'comp-owner "")) (strcase own))))
                                pickedCompTargets))
                (setq pickedCompTargets (cons compFound pickedCompTargets))
              )
              (setq targetOwners (cons own targetOwners))
            )
          )
        )
        (setq i (1+ i))
      )
      (setq pickedCompTargets (reverse pickedCompTargets))
    )
  )

  ;; Discover all staged Master assemblies (from A2D-STAGE gizmos + A2D_MASTER_SCHEMA)
  ;; Exclude segregated component owners that have their own 3D gizmos so they build under their Master!
  (setq allGizmos  (stage:collect-gizmos nil nil)
        cachedAsms (if (fboundp 'cache:list-assemblies) (cache:list-assemblies) nil)
        ownerMap   nil)

  (cond
    ;; CASE 1: Surgical PickFirst on segregated component(s) ONLY -> rebuild ONLY those component(s)!
    ((and pickedCompTargets (null targetOwners))
      (stage:sysvar-snapshot-save)
      (a2d:begin-auto-cfg)
      (setq autoActive T)
      (a2d:undo-start doc)
      (setvar "CMDECHO"    0)
      (setvar "OSMODE"     0)
      (setvar "XCLIPFRAME" 0)
      (setvar "PSLTSCALE"  1)
      (vl-catch-all-apply 'setvar (list "LAYOUTREGENCTL" 2))
      (vl-catch-all-apply 'setvar (list "NOMUTT"         1))
      (setvar "CTAB"       "Model")
      (draft:ensure-layers doc)

      (setq usedBases nil
            *A2D-BUILD-OVERWROTE-LAYERS* nil
            *A2D-MS2D-NEXT-X* nil
            *A2D-SOLPROF-TMP* nil)
      (foreach tComp pickedCompTargets
        (setq mOwn         (nth 0 tComp)
              cRec         (nth 1 tComp)
              cId          (cache:alist-get cRec 'comp-id "")
              cOwn         (cache:alist-get cRec 'comp-owner "")
              cName        (cache:alist-get cRec 'block-name cId)
              mAsm         (cache:read-assembly mOwn)
              compCard     (if (fboundp 'dism:find-comp-card) (dism:find-comp-card mOwn) nil)
              compSettings (if compCard
                             (nth 0 (dism:read-comp-card (cdr (assoc 'obj compCard))))
                             (if (fboundp 'dism:default-settings) (dism:default-settings) nil))
              ;; Guard this component's segregated 3D coordinate first
              guardLocked  (stage:unlock-all-layers doc)
              *A2D-BUILD-LOCKED-LAYERS* guardLocked)
        (stage:enforce-3d-origin doc cOwn cName cOwn)
        (if guardLocked
          (progn (stage:restore-layer-locks doc guardLocked) (setq guardLocked nil *A2D-BUILD-LOCKED-LAYERS* nil))
        )
        ;; Anchor in existing 2D strip slot if present, else below Master's 2D zone
        (setq cZone2d      (cache:alist-get cRec 'zone-2d-box nil)
              masterZone2d (if mAsm (cache:alist-get mAsm 'zone-2d-box nil) nil)
              compBaseX    (cond
                             (cZone2d      (+ (nth 0 cZone2d) 60.0))
                             (masterZone2d (+ (nth 0 masterZone2d) 60.0))
                             (T nil))
              compFloorY   (cond
                             (cZone2d      (+ (nth 3 cZone2d) 80.0))
                             (masterZone2d (- (nth 1 masterZone2d) 120.0))
                             (T nil)))
        (setq cRes
          (vl-catch-all-apply
            'stage:build-single-assembly-ex
            (list doc mspace cOwn cName cOwn usedBases scratchLay forceRebuild
                  (list mOwn cRec compSettings compFloorY compBaseX))))
        (if (and (not (vl-catch-all-error-p cRes)) (listp cRes) (car cRes))
          (setq usedBases (cons (strcase (car cRes)) usedBases))
          (if (vl-catch-all-error-p cRes)
            (progn
              (setq *A2D-ACTIVE-2D-ZONE* nil *A2D-R2L-CARD-OWNER* nil)
              (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
              (princ (strcat "\n[" cmdTag " WARN] Component [" cId "] " cName " error: "
                             (vl-catch-all-error-message cRes) "\n"))
              (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
            )
          )
        )
      )
      (clean-up)
    )

    ;; CASE 2: No staged assemblies and no cached Master assemblies
    ((and (null allGizmos) (null cachedAsms))
      (princ (strcat "\n[" cmdTag "] No staged assemblies found on layer A2D-STAGE. Run A2D-STAGE (A2S) first."))
    )

    ;; CASE 3: Full Master + Segregated Components Incremental Build
    (T
      (foreach g allGizmos
        (setq meta (cdr (assoc 'meta g))
              own  (cdr (assoc 'owner meta)))
        ;; Skip segregated component owners (they are built under their Master Assembly below)
        (if (and (or (null targetOwners) (member own targetOwners))
                 (not (assoc own ownerMap))
                 (not (and (fboundp 'cache:find-component-by-owner)
                           (cache:find-component-by-owner own))))
          (setq ownerMap (cons (list own (cdr (assoc 'raw-name meta)) (cdr (assoc 'members-csv meta))) ownerMap))
        )
      )
      ;; Also include any dismantled-only Master assemblies registered in A2D_MASTER_SCHEMA
      (foreach asm cachedAsms
        (setq mOwn  (cache:alist-get asm 'owner-handle "")
              mName (cache:alist-get asm 'raw-name "")
              mCsv  (cache:alist-get asm 'members-csv mOwn))
        (if (and (/= mOwn "")
                 (or (null targetOwners) (member mOwn targetOwners))
                 (not (assoc mOwn ownerMap))
                 (cache:list-components mOwn)
                 (stage:resolve-assembly-ents mOwn mCsv))
          (setq ownerMap (cons (list mOwn mName mCsv) ownerMap))
        )
      )
      (setq ownerMap (reverse ownerMap))

      (if (null ownerMap)
        (princ (strcat "\n[" cmdTag "] None of the selected objects have staged gizmos or dismantled components."))
        (progn
          (stage:sysvar-snapshot-save)
          (a2d:begin-auto-cfg)
          (setq autoActive T)
          (a2d:undo-start doc)
          (setvar "CMDECHO"    0)
          (setvar "OSMODE"     0)
          (setvar "XCLIPFRAME" 0)
          (setvar "PSLTSCALE"  1)
          (vl-catch-all-apply 'setvar (list "LAYOUTREGENCTL" 2))
          (vl-catch-all-apply 'setvar (list "NOMUTT"         1))
          (setvar "CTAB"       "Model")
          (draft:ensure-layers doc)

          ;; STEP 0: 3D Source Assembly Origin Guard FIRST (Master + all active Segregated Components!):
          ;;   Deletes duplicate 3D copies everywhere, adopts surviving copy if original deleted,
          ;;   restores full original 3D transform, and smart co-moves co-moved gizmos/cards!
          (setq guardLocked (stage:unlock-all-layers doc)
                *A2D-BUILD-LOCKED-LAYERS* guardLocked
                newOwnerMap nil)
          (foreach pair ownerMap
            (setq guardRes (stage:enforce-3d-origin doc (nth 0 pair) (nth 1 pair) (nth 2 pair))
                  r3d      (nth 2 guardRes)
                  d3d      (nth 3 guardRes)
                  c3d      (nth 4 guardRes)
                  mOwn     (nth 0 guardRes)
                  newOwnerMap (cons (list mOwn (nth 1 pair) (nth 1 guardRes)) newOwnerMap))
            (if (or (> r3d 0) (> d3d 0))
              (progn
                (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
                (princ (strcat "\n  [A2D-ORIGIN] [" (nth 1 pair) "]"
                               (if (> r3d 0) (strcat " restored 3D transform (" (itoa r3d) " ent)") "")
                               (if (> c3d 0) (strcat ", co-moved " (itoa c3d) " gizmo/card(s)") "")
                               (if (> d3d 0) (strcat ", deleted " (itoa d3d) " duplicate 3D copy(s)") "")
                               "."))
                (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
              )
            )
            ;; Enforce 3D origin guard on every segregated component belonging to this Master!
            (if (fboundp 'cache:list-components)
              (foreach cRec (cache:list-components mOwn)
                (setq cOwn  (cache:alist-get cRec 'comp-owner "")
                      cId   (cache:alist-get cRec 'comp-id "")
                      cName (cache:alist-get cRec 'block-name cId))
                (if (and (/= cOwn "") (/= (cache:alist-get cRec 'status "") "MISSING_IN_MASTER"))
                  (progn
                    (setq cGuardRes (stage:enforce-3d-origin doc cOwn (strcat cId "_" cName) cOwn))
                    (if (and (nth 0 cGuardRes) (/= (strcase (nth 0 cGuardRes)) (strcase cOwn)))
                      (cache:write-component mOwn cId (cache:alist-set cRec 'comp-owner (nth 0 cGuardRes)))
                    )
                    (if (or (> (nth 2 cGuardRes) 0) (> (nth 3 cGuardRes) 0))
                      (progn
                        (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
                        (princ (strcat "\n  [A2D-ORIGIN] Component [" cId "] " cName
                                       (if (> (nth 2 cGuardRes) 0) " restored 3D transform" "")
                                       (if (> (nth 3 cGuardRes) 0) (strcat ", deleted " (itoa (nth 3 cGuardRes)) " dup copy(s)") "")
                                       "."))
                        (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
                      )
                    )
                  )
                )
              )
            )
          )
          (setq ownerMap (reverse newOwnerMap))
          (if guardLocked
            (progn
              (stage:restore-layer-locks doc guardLocked)
              (setq guardLocked nil
                    *A2D-BUILD-LOCKED-LAYERS* nil)
            )
          )

          ;; Compute global 3D Y floor across restored staged assemblies
          (setq all3dEnts nil)
          (foreach pair ownerMap
            (setq all3dEnts (append all3dEnts (stage:resolve-assembly-ents (nth 0 pair) (nth 2 pair))))
          )
          (setq all3dBB (geom:group-bbox all3dEnts)
                *A2D-GLOBAL-MIN3D-Y* (if all3dBB (cadr (car all3dBB)) 0.0)
                *A2D-MS2D-NEXT-X*    nil
                *A2D-SOLPROF-TMP*    nil)

          (setq usedBases nil
                *A2D-BUILD-OVERWROTE-LAYERS* nil)
          (foreach pair ownerMap
            (setq mOwn           (nth 0 pair)
                  mName          (nth 1 pair)
                  mCsv           (nth 2 pair)
                  compsList      nil
                  compSettings   nil
                  projectMasterP T
                  masterZone2d   nil)

            ;; Reconcile COMPONENTS card & segregated bay edits (EXPAND / ORIENT / PROJECT / VIEWS)
            (if (and (fboundp 'dism:run-for-master)
                     (or (and (fboundp 'dism:find-comp-card) (dism:find-comp-card mOwn))
                         (and (fboundp 'cache:list-components) (cache:list-components mOwn))))
              (progn
                (setq dismRes (vl-catch-all-apply 'dism:run-for-master (list doc mspace mOwn mName mCsv nil T)))
                (if (and (not (vl-catch-all-error-p dismRes)) (listp dismRes))
                  (setq compsList      (nth 0 dismRes)
                        compSettings   (nth 1 dismRes)
                        projectMasterP (cache:alist-get compSettings 'project-master T))
                  (setq compsList (if (fboundp 'cache:list-components) (cache:list-components mOwn) nil))
                )
              )
            )

            ;; A. Build Master Assembly (when PROJECT_MASTER = T and Master has 3D gizmos)
            (if (and projectMasterP (stage:collect-gizmos mOwn nil))
              (progn
                (setq res
                  (vl-catch-all-apply
                    'stage:build-single-assembly-ex
                    (list doc mspace mOwn mName mCsv usedBases scratchLay forceRebuild nil)))
                (cond
                  ((vl-catch-all-error-p res)
                    (setq *A2D-ACTIVE-2D-ZONE*    nil
                          *A2D-R2L-CARD-OWNER*    nil
                          *R2L-LayersAllUnlocked* nil
                          *R2L-XDataAppsReady*    nil)
                    (if (and (boundp '*A2D-BUILD-LOCKED-LAYERS*) *A2D-BUILD-LOCKED-LAYERS*)
                      (progn
                        (stage:restore-layer-locks doc *A2D-BUILD-LOCKED-LAYERS*)
                        (setq *A2D-BUILD-LOCKED-LAYERS* nil)
                      )
                    )
                    (while (and (boundp '*A2D-STAGE-CFG-STACK*) *A2D-STAGE-CFG-STACK* (fboundp 'a2d:cfg-restore-scoped))
                      (a2d:cfg-restore-scoped)
                    )
                    (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
                    (princ (strcat "\n[" cmdTag " WARN] [" mName "] encountered an error ("
                                   (vl-catch-all-error-message res)
                                   ") - continuing remaining assemblies.\n"))
                    (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
                  )
                  ((and (listp res) (car res))
                    (setq usedBases    (cons (strcase (car res)) usedBases)
                          masterZone2d (nth 2 res))
                  )
                )
              )
            )

            ;; B. Build All Active Segregated Component 2D Strips neatly below Master 2D Grid!
            (if compsList
              (progn
                (setq masterEnts (stage:resolve-assembly-ents mOwn mCsv)
                      masterBB   (if masterEnts (geom:group-bbox masterEnts) nil)
                      compBaseX  (if masterBB (car (car masterBB)) 0.0)
                      stripGap   (if masterBB
                                   (max 250.0 (* 0.25 (max 10.0
                                                        (- (car (cadr masterBB)) (car (car masterBB)))
                                                        (- (cadr (cadr masterBB)) (cadr (car masterBB))))))
                                   300.0)
                      compFloorY (cond
                                   (masterZone2d (- (float (nth 1 masterZone2d)) stripGap))
                                   (masterBB     (- (float (cadr (car masterBB))) (* 2.5 stripGap)))
                                   (T            -1000.0)))
                (foreach cRec compsList
                  (setq cOwn  (cache:alist-get cRec 'comp-owner "")
                        cId   (cache:alist-get cRec 'comp-id "")
                        cName (cache:alist-get cRec 'block-name cId))
                  (if (and (cache:alist-get cRec 'project T)
                           (/= (cache:alist-get cRec 'status "") "MISSING_IN_MASTER")
                           (/= cOwn "")
                           (handent cOwn))
                    (progn
                      (setq cRes
                        (vl-catch-all-apply
                          'stage:build-single-assembly-ex
                          (list doc mspace cOwn cName cOwn usedBases scratchLay forceRebuild
                                (list mOwn cRec compSettings compFloorY compBaseX))))
                      (cond
                        ((vl-catch-all-error-p cRes)
                          (setq *A2D-ACTIVE-2D-ZONE*    nil
                                *A2D-R2L-CARD-OWNER*    nil
                                *R2L-LayersAllUnlocked* nil
                                *R2L-XDataAppsReady*    nil)
                          (if (and (boundp '*A2D-BUILD-LOCKED-LAYERS*) *A2D-BUILD-LOCKED-LAYERS*)
                            (progn
                              (stage:restore-layer-locks doc *A2D-BUILD-LOCKED-LAYERS*)
                              (setq *A2D-BUILD-LOCKED-LAYERS* nil)
                            )
                          )
                          (while (and (boundp '*A2D-STAGE-CFG-STACK*) *A2D-STAGE-CFG-STACK* (fboundp 'a2d:cfg-restore-scoped))
                            (a2d:cfg-restore-scoped)
                          )
                          (vl-catch-all-apply 'setvar (list "NOMUTT" 0))
                          (princ (strcat "\n[" cmdTag " WARN] Component [" cId "] " cName " error ("
                                         (vl-catch-all-error-message cRes) ") - continuing.\n"))
                          (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
                        )
                        ((and (listp cRes) (car cRes))
                          (setq usedBases (cons (strcase (car cRes)) usedBases)
                                cZone2d   (nth 2 cRes))
                          (if (and cZone2d (= (length cZone2d) 4))
                            (setq compFloorY (- (float (nth 1 cZone2d)) stripGap))
                          )
                        )
                      )
                    )
                  )
                )
                ;; Refresh Master's COMPONENTS card so live view counts & cache status stay current!
                (if (and masterBB (fboundp 'dism:spawn-comp-card) (fboundp 'cache:list-components))
                  (dism:spawn-comp-card doc mspace mOwn mName mCsv
                    (car masterBB) (cadr masterBB) (v* (v+ (car masterBB) (cadr masterBB)) 0.5)
                    (if compSettings compSettings (dism:default-settings))
                    (cache:list-components mOwn))
                )
              )
            )
          )

          (clean-up)
        )
      )
    )
  )
  (princ)
)

(defun c:A2D-BUILD () (stage:run-build nil))
(defun c:A2B () (stage:run-build nil))
(defun c:A2D-UPDATE () (stage:run-build nil))
(defun c:A2D-REBUILD () (stage:run-build T))
(defun c:A2BR () (stage:run-build T))

;; ============================================================================
;; COMMAND 9: A2D-STAGE-SET-ORIGIN (Alias: A2S-SET-ORIGIN)
;; Intentionally re-anchor a staged 3D assembly's origin:
;;   - Press Enter to adopt the 3D assembly's current moved/rotated/scaled location, OR
;;   - Pick a new 3D base point to move the assembly (and co-move gizmos/cards) there.
;; Immediately shifts ONLY the canonical 2D Grid inside the 2D Zone Box, Three-Level Zone Boxes,
;; A2D-VPFRAMEs, and existing Paper Space viewports' Target in-place â€” ZERO regeneration,
;; while leaving all copied blocks parked OUTSIDE the 2D Zone Box completely untouched!
;; ============================================================================

;; Shift all Paper Space viewports on layouts owned by ownerHandle in-place (zero rebuild!):
;;   - <Base>_2D* tabs: shift Target by (dx, dy, 0.0)
;;   - <Base>_3D  tab : shift Target by (dx, dy, dz)
(defun stage:shift-owner-paper-viewports (doc ownerHandle dx dy dz /
                                          layouts layObj layName layU own is3dLay
                                          layBlk entObj vpEnt vpId wasLocked tgt newTgt shiftedCnt)
  (setq layouts    (vla-get-Layouts doc)
        shiftedCnt 0)
  (vlax-for layObj layouts
    (setq layName (vla-get-Name layObj)
          layU    (strcase layName))
    (if (/= layU "MODEL")
      (progn
        (setq own (sheet:get-layout-owner layObj))
        (if (and own (= (strcase own) (strcase ownerHandle)))
          (progn
            (setq is3dLay (wcmatch layU "*_3D")
                  layBlk  (vla-get-Block layObj))
            (vlax-for entObj layBlk
              (if (= (vla-get-ObjectName entObj) "AcDbViewport")
                (progn
                  ;; Skip Paper Space overall viewport #1 (DXF 69 = 1)
                  (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list entObj))
                        vpId  (if (and vpEnt (not (vl-catch-all-error-p vpEnt)))
                                (cdr (assoc 69 (entget vpEnt)))
                                nil))
                  (if (and (numberp vpId) (> vpId 1))
                    (progn
                      (setq wasLocked (= (vl-catch-all-apply 'vla-get-DisplayLocked (list entObj)) :vlax-true)
                            tgt       (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Target (list entObj))))
                      (if tgt
                        (progn
                          (if wasLocked
                            (vl-catch-all-apply 'vla-put-DisplayLocked (list entObj :vlax-false))
                          )
                          (setq newTgt (list (+ (float (car tgt))   (float dx))
                                             (+ (float (cadr tgt))  (float dy))
                                             (+ (float (caddr tgt)) (if is3dLay (float dz) 0.0))))
                          (vl-catch-all-apply 'vla-put-Target (list entObj (vlax-3d-point (car newTgt) (cadr newTgt) (caddr newTgt))))
                          (vl-catch-all-apply 'vla-Update (list entObj))
                          (if wasLocked
                            (vl-catch-all-apply 'vla-put-DisplayLocked (list entObj :vlax-true))
                          )
                          (setq shiftedCnt (1+ shiftedCnt))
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
  shiftedCnt
)

(defun c:A2D-STAGE-SET-ORIGIN ( / *error* doc mspace oldCmd oldOs oldLay lockedLayers
                            stagedOwners targetRec ssPick ent obj meta own done sel
                            ownerHandle rawName membersCsv ents oMeta
                            oldAnchor3d curBB curCtr curBasePt pickUcs newBaseWcs moveVec
                            newBB newCtr delta3d dx dy dz
                            gizmos g gObj gPt gMeta cardRec cardObj cardBB cardPt
                            prev2dZone rawFrames fr frMinX frMinY frMaxX frMaxY padInit
                            stageLay zoneLay ss i lay fMeta fMsPt zMeta zp1 zp2 zKind
                            nShifted2d nShiftedVp)
  (setq doc          (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace       (vla-get-ModelSpace doc)
        oldCmd       (getvar "CMDECHO")
        oldOs        (getvar "OSMODE")
        oldLay       (getvar "CLAYER")
        lockedLayers nil)

  (defun *error* (msg)
    (setq *A2D-ACTIVE-2D-ZONE* nil)
    (if lockedLayers
      (progn (stage:restore-layer-locks doc lockedLayers) (setq lockedLayers nil))
    )
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-SET-ORIGIN Error]: " msg))
    )
    (princ)
  )

  (setq stagedOwners (stage:collect-staged-owners))
  (cond
    ((null stagedOwners)
      (princ "\n[A2D-STAGE-SET-ORIGIN] No staged assemblies found on layer A2D-STAGE. Run A2S first.")
    )
    (T
      ;; 1. Resolve target staged assembly (auto-select if 1, else PickFirst or interactive pick)
      (setq targetRec nil)
      (if (= (length stagedOwners) 1)
        (setq targetRec (car stagedOwners))
        (progn
          (setq ssPick (ssget "_I"))
          (if (and ssPick (= (sslength ssPick) 1))
            (progn
              (setq ent (ssname ssPick 0)
                    obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
              (if (util:live-vla-p obj)
                (progn
                  (setq meta (stage:read-meta obj)
                        own  (if meta (cdr (assoc 'owner meta)) (vla-get-Handle obj))
                        targetRec (assoc own stagedOwners))
                )
              )
            )
          )
          (if (null targetRec)
            (progn
              (setq done nil)
              (while (null done)
                (setq sel (entsel "\n[A2D-STAGE-SET-ORIGIN] Pick staged 3D assembly, gizmo, or CFG/R2L card: "))
                (cond
                  ((null sel) (setq done T))
                  ((listp sel)
                    (setq ent (car sel)
                          obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                    (if (util:live-vla-p obj)
                      (progn
                        (setq meta (stage:read-meta obj)
                              own  (if meta (cdr (assoc 'owner meta)) (vla-get-Handle obj))
                              targetRec (assoc own stagedOwners))
                        (if targetRec
                          (setq done T)
                          (princ "\n  Picked object is not part of a staged assembly.")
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

      (if (null targetRec)
        (princ "\n[A2D-STAGE-SET-ORIGIN] Cancelled.")
        (progn
          (setq ownerHandle (nth 0 targetRec)
                rawName     (nth 1 targetRec)
                membersCsv  (nth 2 targetRec)
                ents        (stage:resolve-assembly-ents ownerHandle membersCsv))
          (if (null ents)
            (princ (strcat "\n[A2D-STAGE-SET-ORIGIN ERR] Could not resolve 3D geometry for [" rawName "]."))
            (progn
              (setq curBB       (geom:group-bbox ents)
                    curCtr      (if curBB (v* (v+ (car curBB) (cadr curBB)) 0.5) '(0.0 0.0 0.0))
                    oMeta       (stage:read-3d-origin (car ents))
                    gizmos      (stage:collect-gizmos ownerHandle nil)
                    oldAnchor3d (cond
                                  ((and oMeta (cdr (assoc 'anchor-3d oMeta))) (cdr (assoc 'anchor-3d oMeta)))
                                  ((and gizmos (cdr (assoc 'anchor-3d (cdr (assoc 'meta (car gizmos))))))
                                    (cdr (assoc 'anchor-3d (cdr (assoc 'meta (car gizmos))))))
                                  (T curCtr))
                    curBasePt   (if (and (= (length ents) 1) (= (vla-get-ObjectName (car ents)) "AcDbBlockReference"))
                                  (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list (car ents))))
                                  curCtr))
              (if (null curBasePt) (setq curBasePt curCtr))

              (setq pickUcs (getpoint (trans curBasePt 0 1)
                              (strcat "\n[A2D-STAGE-SET-ORIGIN] Pick new 3D origin point for [" rawName
                                      "] <Enter to adopt current location>: ")))

              (a2d:undo-start doc)
              (setvar "CMDECHO" 0)
              (setvar "OSMODE"  0)
              (setvar "CTAB"    "Model")
              (setq lockedLayers (stage:unlock-all-layers doc))

              ;; 2. Move 3D assembly if a new point was picked, and compute exact 3D delta vs oldAnchor3d
              (if pickUcs
                (progn
                  (setq newBaseWcs (trans pickUcs 1 0)
                        moveVec    (v- newBaseWcs curBasePt))
                  (if (> (vlen moveVec) 0.05)
                    (foreach obj ents
                      (vl-catch-all-apply 'vla-Move
                        (list obj (vlax-3d-point 0.0 0.0 0.0)
                                  (vlax-3d-point (float (car moveVec)) (float (cadr moveVec)) (float (caddr moveVec)))))
                    )
                  )
                )
              )

              (setq newBB   (geom:group-bbox ents)
                    newCtr  (if newBB (v* (v+ (car newBB) (cadr newBB)) 0.5) curCtr)
                    delta3d (v- newCtr oldAnchor3d)
                    dx      (float (car delta3d))
                    dy      (float (cadr delta3d))
                    dz      (float (caddr delta3d)))

              ;; 3. Co-move gizmos & CFG/R2L cards cleanly to the new 3D assembly location:
              ;;    - Items that were with the 3D model at curCtr move by (newCtr - curCtr)
              ;;    - Items still sitting at oldAnchor3d move by (newCtr - oldAnchor3d)
              (setq gizmos (stage:collect-gizmos ownerHandle nil))
              (foreach g gizmos
                (setq gObj  (cdr (assoc 'obj g))
                      gPt   (cdr (assoc 'p0 (cdr (assoc 'xform g))))
                      gMeta (cdr (assoc 'meta g)))
                (if (and (util:live-vla-p gObj) gPt)
                  (progn
                    (setq moveVec
                      (if (< (distance gPt oldAnchor3d) (distance gPt curCtr))
                        (v- newCtr oldAnchor3d)
                        (v- newCtr curCtr)))
                    (if (> (vlen moveVec) 0.05)
                      (vl-catch-all-apply 'vla-Move
                        (list gObj (vlax-3d-point 0.0 0.0 0.0)
                                   (vlax-3d-point (float (car moveVec)) (float (cadr moveVec)) (float (caddr moveVec)))))
                    )
                    (if gMeta
                      (stage:set-meta gObj (stage:meta-set gMeta 'anchor-3d newCtr))
                    )
                  )
                )
              )
              (foreach cardRec (list (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext ownerHandle) nil)
                                     (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext ownerHandle) nil))
                (if (and cardRec (util:live-vla-p (setq cardObj (cdr (assoc 'obj cardRec)))))
                  (progn
                    (setq cardBB (if (fboundp 'geom:get-bbox) (geom:get-bbox cardObj) nil)
                          cardPt (if cardBB
                                   (v* (v+ (car cardBB) (cadr cardBB)) 0.5)
                                   (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list cardObj))))
                          gMeta  (stage:read-meta cardObj))
                    (if cardPt
                      (progn
                        (setq moveVec
                          (if (< (distance cardPt oldAnchor3d) (distance cardPt curCtr))
                            (v- newCtr oldAnchor3d)
                            (v- newCtr curCtr)))
                        (if (> (vlen moveVec) 0.05)
                          (vl-catch-all-apply 'vla-Move
                            (list cardObj (vlax-3d-point 0.0 0.0 0.0)
                                          (vlax-3d-point (float (car moveVec)) (float (cadr moveVec)) (float (caddr moveVec)))))
                        )
                      )
                    )
                    (if gMeta
                      (stage:set-meta cardObj (stage:meta-set gMeta 'anchor-3d newCtr))
                    )
                  )
                )
              )

              ;; 4. Record exact new 3D origin transform on all source 3D entities
              (stage:stamp-assembly-origin ownerHandle ents newCtr)

              ;; 5. Shift ONLY the canonical 2D Grid INSIDE prev2dZone + Three-Level Zone Boxes +
              ;;    Paper Space viewports' Target in-place (ZERO regeneration; outside copies stay parked!)
              (setq nShifted2d 0
                    nShiftedVp 0)
              (if (> (vlen delta3d) 0.05)
                (progn
                  (setq *A2D-ACTIVE-2D-ZONE* nil
                        prev2dZone (stage:read-owner-2d-zone-box ownerHandle))
                  (if (null prev2dZone)
                    (progn
                      (setq rawFrames (a2d:collect-view-frames ownerHandle))
                      (if rawFrames
                        (progn
                          (setq frMinX nil frMinY nil frMaxX nil frMaxY nil
                                padInit 500.0)
                          (foreach fr rawFrames
                            (setq frMinX (if frMinX (min frMinX (nth 2 fr)) (nth 2 fr))
                                  frMinY (if frMinY (min frMinY (nth 3 fr)) (nth 3 fr))
                                  frMaxX (if frMaxX (max frMaxX (nth 4 fr)) (nth 4 fr))
                                  frMaxY (if frMaxY (max frMaxY (nth 5 fr)) (nth 5 fr)))
                          )
                          (if frMinX
                            (setq prev2dZone (list (- frMinX padInit) (- frMinY padInit)
                                                   (+ frMaxX padInit) (+ frMaxY padInit)))
                          )
                        )
                      )
                    )
                  )

                  (setq stageLay (strcase (a2d:layer-name "STAGE"))
                        zoneLay  (strcase (a2d:layer-name "ZONE"))
                        ss       (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
                  (if ss
                    (progn
                      (setq i 0)
                      (while (< i (sslength ss))
                        (setq ent (ssname ss i)
                              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                        (if (util:live-vla-p obj)
                          (progn
                            (setq lay (strcase (vla-get-Layer obj))
                                  own (sheet:get-layout-owner obj))
                            (cond
                              ;; Shift A2D-ZONE boxes & update A2D_ZONE_META bounds
                              ((and (= lay zoneLay) own (= (strcase own) (strcase ownerHandle)))
                                (setq zMeta (stage:read-zone-meta obj)
                                      zKind (if zMeta (strcase (vl-princ-to-string (cdr (assoc 'zone-kind zMeta)))) ""))
                                (if (= zKind "ZONE_3D")
                                  (vl-catch-all-apply 'vla-Move
                                    (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy dz)))
                                  (vl-catch-all-apply 'vla-Move
                                    (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))
                                )
                                (if zMeta
                                  (progn
                                    (setq zp1 (cdr (assoc 'min-pt zMeta))
                                          zp2 (cdr (assoc 'max-pt zMeta)))
                                    (if (and zp1 zp2)
                                      (stage:set-zone-meta obj
                                        (stage:meta-set
                                          (stage:meta-set zMeta 'min-pt
                                            (list (+ (float (car zp1)) dx)
                                                  (+ (float (cadr zp1)) dy)
                                                  (+ (float (caddr zp1)) (if (= zKind "ZONE_3D") dz 0.0))))
                                          'max-pt
                                          (list (+ (float (car zp2)) dx)
                                                (+ (float (cadr zp2)) dy)
                                                (+ (float (caddr zp2)) (if (= zKind "ZONE_3D") dz 0.0)))))
                                    )
                                  )
                                )
                              )
                              ;; Shift canonical 2D Grid entities strictly INSIDE prev2dZone (never outside copies!)
                              ((and (/= lay stageLay) (/= lay zoneLay)
                                    own (= (strcase own) (strcase ownerHandle))
                                    (ms2d:ent-in-zone-p obj prev2dZone))
                                (if (> (sqrt (+ (* dx dx) (* dy dy))) 0.05)
                                  (progn
                                    (vl-catch-all-apply 'vla-Move
                                      (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))
                                    (setq nShifted2d (1+ nShifted2d))
                                  )
                                )
                                (setq fMeta (a2d:read-view-meta obj))
                                (if fMeta
                                  (progn
                                    (setq fMsPt (cdr (assoc 'ms-center fMeta)))
                                    (if fMsPt
                                      (setq fMeta (subst (cons 'ms-center (list (+ (float (car fMsPt)) dx)
                                                                                (+ (float (cadr fMsPt)) dy) 0.0))
                                                         (assoc 'ms-center fMeta) fMeta))
                                    )
                                    (if (assoc 'origin3d fMeta)
                                      (setq fMeta (subst (cons 'origin3d newCtr) (assoc 'origin3d fMeta) fMeta))
                                    )
                                    (a2d:set-view-meta obj fMeta)
                                  )
                                )
                              )
                            )
                          )
                        )
                        (setq i (1+ i))
                      )
                    )
                  )
                  ;; Shift Paper Space viewports' Target in-place (zero rebuild!)
                  (setq nShiftedVp (stage:shift-owner-paper-viewports doc ownerHandle dx dy dz))
                )
              )

              ;; Sync updated Master 3D origin & shifted 2D zone into A2D_MASTER_SCHEMA
              (if (fboundp 'cache:sync-assembly-record)
                (cache:sync-assembly-record doc ownerHandle rawName membersCsv nil nil nil nil nil nil nil
                  (stage:read-owner-2d-zone-box ownerHandle))
              )

              (if lockedLayers
                (progn (stage:restore-layer-locks doc lockedLayers) (setq lockedLayers nil))
              )
              (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
              (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
              (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
              (a2d:undo-end doc)
              (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))

              (princ (strcat "\n[A2D-STAGE-SET-ORIGIN OK] Updated origin for [" rawName "]"
                             " (delta: " (rtos dx 2 1) ", " (rtos dy 2 1) ", " (rtos dz 2 1) ")"
                             " | Shifted " (itoa nShifted2d) " canonical 2D ent(s)"
                             " & " (itoa nShiftedVp) " Paper Space viewport(s) in-place (zero regeneration)."))
            )
          )
        )
      )
    )
  )
  (princ)
)
(defun c:A2S-SET-ORIGIN () (c:A2D-STAGE-SET-ORIGIN))

(princ)
