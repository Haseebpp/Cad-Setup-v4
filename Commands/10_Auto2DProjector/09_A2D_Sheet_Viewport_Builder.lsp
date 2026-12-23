;;; ============================================================================
;;; 09_A2D_Sheet_Viewport_Builder.lsp - XRecord Metadata, ISO Frame, 2D & 3D MVIEWs
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 4 - Sheet & 3D Viewport Toolset
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DXF LAYOUT LOOKUP & XRECORD OWNERSHIP / VIEW METADATA
;;; ----------------------------------------------------------------------------

;; Pure DXF Dictionary Layout Lookup (zero COM vla-Item "Automation Error. Key not found")
(defun sheet:find-layout (layName / layDict rec vlaObj)
  (if (and (setq layDict (dictsearch (namedobjdict) "ACAD_LAYOUT"))
           (setq rec (dictsearch (cdr (assoc -1 layDict)) layName)))
    (progn
      (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (cdr (assoc -1 rec)))))
      (if (vl-catch-all-error-p vlaObj) nil vlaObj)
    )
    nil
  )
)

;; Track which 3D input handle owns a generated Layout or MS entity via pure DXF XRecord
(defun sheet:set-layout-owner (layObj blkHandle / extDict extEnt xEnt)
  (if (and layObj blkHandle)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary layObj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_OWNER_HANDLE")
            (dictremove extEnt "A2D_OWNER_HANDLE")
          )
          (setq xEnt (entmakex (list '(0 . "XRECORD")
                                     '(100 . "AcDbXrecord")
                                     (cons 1 blkHandle))))
          (if xEnt (dictadd extEnt "A2D_OWNER_HANDLE" xEnt))
        )
      )
    )
  )
)

(defun sheet:get-layout-owner (layObj / hasDict extDict extEnt rec)
  (if (util:live-vla-p layObj)
    (progn
      (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list layObj)))
      (if (= hasDict :vlax-true)
        (progn
          (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list layObj)))
          (if (and extDict (not (vl-catch-all-error-p extDict)))
            (progn
              (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
              (if (and extEnt
                       (not (vl-catch-all-error-p extEnt))
                       (setq rec (dictsearch extEnt "A2D_OWNER_HANDLE")))
                (cdr (assoc 1 rec))
                nil
              )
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

;; Track 3D model geometry/STEP signature on <Base>_3D layout so A2B refreshes 3D viewports
;; automatically when the 3D STEP model changes, while skipping unchanged runs.
(defun sheet:set-layout-3d-sig (layObj sigStr / extDict extEnt xEnt)
  (if (and (util:live-vla-p layObj) sigStr)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary layObj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_3D_SIG")
            (dictremove extEnt "A2D_3D_SIG")
          )
          (setq xEnt (entmakex (list '(0 . "XRECORD")
                                     '(100 . "AcDbXrecord")
                                     (cons 1 sigStr))))
          (if xEnt (dictadd extEnt "A2D_3D_SIG" xEnt))
        )
      )
    )
  )
)

(defun sheet:get-layout-3d-sig (layObj / hasDict extDict extEnt rec)
  (if (util:live-vla-p layObj)
    (progn
      (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list layObj)))
      (if (= hasDict :vlax-true)
        (progn
          (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list layObj)))
          (if (and extDict (not (vl-catch-all-error-p extDict)))
            (progn
              (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
              (if (and extEnt
                       (not (vl-catch-all-error-p extEnt))
                       (setq rec (dictsearch extEnt "A2D_3D_SIG")))
                (cdr (assoc 1 rec))
                nil
              )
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

;; Tag an annotation entity (dimension / leader / callout) with owner + viewId
(defun a2d:tag-anno-view (obj blkHandle viewId / extDict extEnt xEnt)
  (if (and (util:live-vla-p obj) blkHandle)
    (sheet:set-layout-owner obj blkHandle)
  )
  (if (and (util:live-vla-p obj) viewId)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_ANNO_VIEW")
            (dictremove extEnt "A2D_ANNO_VIEW")
          )
          (setq xEnt (entmakex (list '(0 . "XRECORD")
                                     '(100 . "AcDbXrecord")
                                     (cons 1 viewId))))
          (if xEnt (dictadd extEnt "A2D_ANNO_VIEW" xEnt))
        )
      )
    )
  )
)

(defun a2d:get-anno-view (obj / hasDict extDict extEnt rec)
  (if (util:live-vla-p obj)
    (progn
      (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list obj)))
      (if (= hasDict :vlax-true)
        (progn
          (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list obj)))
          (if (and extDict (not (vl-catch-all-error-p extDict)))
            (progn
              (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
              (if (and extEnt
                       (not (vl-catch-all-error-p extEnt))
                       (setq rec (dictsearch extEnt "A2D_ANNO_VIEW")))
                (cdr (assoc 1 rec))
                nil
              )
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

;; Delete Model Space annotations matching ownerHandle, optional viewId, and optional layerName
;; Strictly preserves interactive 3D gizmos on A2D-STAGE!
(defun a2d:cleanup-view-annos (ownerHandle viewIdOrNil layerOrNil / ss filter i ent vlaObj own av stageLay layNm)
  (if ownerHandle
    (progn
      (setq stageLay (strcase (a2d:layer-name "STAGE"))
            filter   (list '(410 . "Model")
                           (cons 8 (if layerOrNil layerOrNil "A2D-*"))))
      (setq ss (ssget "_X" filter))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn
                (setq layNm (strcase (vla-get-Layer vlaObj)))
                (if (/= layNm stageLay)
                  (progn
                    (setq own (sheet:get-layout-owner vlaObj)
                          av  (a2d:get-anno-view vlaObj))
                    (if (and own (= own ownerHandle)
                             (or (null viewIdOrNil)
                                 (and av (= (strcase av) (strcase viewIdOrNil)))))
                      (util:safe-delete vlaObj)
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
)

;; Tag any Model Space view entity (geometry, hatch, region, frame, callout) with owner + exact viewTag
(defun a2d:set-ent-view-tag (obj blkHandle viewTag / extDict extEnt xEnt)
  (if (and (util:live-vla-p obj) blkHandle)
    (sheet:set-layout-owner obj blkHandle)
  )
  (if (and (util:live-vla-p obj) viewTag)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_VIEW_TAG")
            (dictremove extEnt "A2D_VIEW_TAG")
          )
          (setq xEnt (entmakex (list '(0 . "XRECORD")
                                     '(100 . "AcDbXrecord")
                                     (cons 1 viewTag))))
          (if xEnt (dictadd extEnt "A2D_VIEW_TAG" xEnt))
        )
      )
    )
  )
)

(defun a2d:get-ent-view-tag (obj / hasDict extDict extEnt rec)
  (if (util:live-vla-p obj)
    (progn
      (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list obj)))
      (if (= hasDict :vlax-true)
        (progn
          (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list obj)))
          (if (and extDict (not (vl-catch-all-error-p extDict)))
            (progn
              (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
              (if (and extEnt (not (vl-catch-all-error-p extEnt))
                       (setq rec (dictsearch extEnt "A2D_VIEW_TAG")))
                (cdr (assoc 1 rec))
                nil
              )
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

;; Active 2D Canonical Grid Zone Box filter: (list minX minY maxX maxY) or nil (unrestricted).
;; When bound during A2B/A2BR/A2S-SET-ORIGIN, all entity collections, deletions, relocations, and
;; retags operate strictly INSIDE this 2D zone box — leaving outside copied blocks untouched
;; with their exact blocks and A2D tags intact!
(if (not (boundp '*A2D-ACTIVE-2D-ZONE*))
  (setq *A2D-ACTIVE-2D-ZONE* nil)
)

;; Compute visual 2D center of a Model Space entity (bbox center, fallback InsertionPoint).
(defun ms2d:ent-center-2d (obj / bb insPt)
  (if (util:live-vla-p obj)
    (progn
      (setq bb (if (fboundp 'geom:get-bbox) (geom:get-bbox obj) nil))
      (cond
        ((and bb (listp (car bb)) (listp (cadr bb)))
          (list (* 0.5 (+ (float (car (car bb)))  (float (car (cadr bb)))))
                (* 0.5 (+ (float (cadr (car bb))) (float (cadr (cadr bb)))))
                0.0)
        )
        ((and (setq insPt (vl-catch-all-apply 'vla-get-InsertionPoint (list obj)))
              (not (vl-catch-all-error-p insPt))
              (setq insPt (util:variant-safearray->list insPt)))
          (list (float (car insPt)) (float (cadr insPt)) 0.0)
        )
        (T nil)
      )
    )
    nil
  )
)

;; Test whether 2D point pt = (x y ...) lies inside box2d = (minX minY maxX maxY) with tolerance tol.
(defun ms2d:pt-in-box-2d (pt box2d tol / px py tVal)
  (if (and pt (listp pt) box2d (= (length box2d) 4))
    (progn
      (setq px   (float (car pt))
            py   (float (cadr pt))
            tVal (if (numberp tol) (float tol) 0.0))
      (and (>= px (- (float (nth 0 box2d)) tVal))
           (<= px (+ (float (nth 2 box2d)) tVal))
           (>= py (- (float (nth 1 box2d)) tVal))
           (<= py (+ (float (nth 3 box2d)) tVal)))
    )
    nil
  )
)

;; Return T if obj lies inside zoneBoxOrNil (or if zoneBoxOrNil is nil = unrestricted).
(defun ms2d:ent-in-zone-p (obj zoneBoxOrNil / ctr)
  (cond
    ((null zoneBoxOrNil) T)
    ((null (util:live-vla-p obj)) nil)
    (T
      (setq ctr (ms2d:ent-center-2d obj))
      (if ctr
        (ms2d:pt-in-box-2d ctr zoneBoxOrNil 1.0)
        nil
      )
    )
  )
)

;; Core Model Space entity collector owned by blkHandle with exact A2D_VIEW_TAG = viewTag,
;; optionally restricted to zoneBoxOrNil = (minX minY maxX maxY).
;; Always excludes A2D-STAGE and A2D-ZONE.
(defun ms2d:collect-entities-by-view-tag-ex (blkHandle viewTag geometryOnlyP zoneBoxOrNil /
                                             ss i ent vlaObj lay own tag
                                             stageLay zoneLay vpLay dimLay ledLay detLay cutLay annLay res)
  (setq res      nil
        stageLay (strcase (a2d:layer-name "STAGE"))
        zoneLay  (strcase (a2d:layer-name "ZONE"))
        vpLay    (strcase (a2d:layer-name "VPFRAME"))
        dimLay   (strcase (a2d:layer-name "DIM"))
        ledLay   (strcase (a2d:layer-name "LEDR"))
        detLay   (strcase (a2d:layer-name "DETAIL"))
        cutLay   (strcase (a2d:layer-name "CUTLINE"))
        annLay   (strcase (a2d:layer-name "ANNO")))
  (if (and blkHandle viewTag)
    (progn
      (setq ss (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn
                (setq lay (strcase (vla-get-Layer vlaObj)))
                (if (and (/= lay stageLay)
                         (/= lay zoneLay)
                         (or (not geometryOnlyP)
                             (not (member lay (list vpLay dimLay ledLay detLay cutLay annLay)))))
                  (progn
                    (setq own (sheet:get-layout-owner vlaObj)
                          tag (a2d:get-ent-view-tag vlaObj))
                    (if (and own (= own blkHandle)
                             tag (= (strcase tag) (strcase viewTag))
                             (ms2d:ent-in-zone-p vlaObj zoneBoxOrNil))
                      (setq res (cons vlaObj res))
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
  (reverse res)
)

;; Collect Model Space entities owned by blkHandle with exact A2D_VIEW_TAG = viewTag,
;; respecting *A2D-ACTIVE-2D-ZONE* when bound!
(defun ms2d:collect-entities-by-view-tag (blkHandle viewTag geometryOnlyP)
  (ms2d:collect-entities-by-view-tag-ex blkHandle viewTag geometryOnlyP *A2D-ACTIVE-2D-ZONE*)
)

;; Unrestricted collector across ALL of Model Space (ignores *A2D-ACTIVE-2D-ZONE*)
;; for inspecting both inside-zone and outside-zone copies.
(defun ms2d:collect-entities-by-view-tag-all (blkHandle viewTag geometryOnlyP)
  (ms2d:collect-entities-by-view-tag-ex blkHandle viewTag geometryOnlyP nil)
)

;; Surgically delete ONLY Model Space entities belonging to (blkHandle, viewTag).
(defun ms2d:delete-entities-by-view-tag (blkHandle viewTag / ents obj)
  (setq ents (ms2d:collect-entities-by-view-tag blkHandle viewTag nil))
  (foreach obj ents (util:safe-delete obj))
  (length ents)
)

;; Rename A2D_VIEW_TAG across all cached MS entities of a view (zero re-projection when renumbering!)
(defun ms2d:retag-view-entities (blkHandle oldViewTag newViewTag / ents obj)
  (if (and blkHandle oldViewTag newViewTag (/= (strcase oldViewTag) (strcase newViewTag)))
    (progn
      (setq ents (ms2d:collect-entities-by-view-tag blkHandle oldViewTag nil))
      (foreach obj ents
        (a2d:set-ent-view-tag obj blkHandle newViewTag)
      )
      (length ents)
    )
    0
  )
)

;; Atomic two-phase A2D_VIEW_TAG + A2D_ANNO_VIEW rename across a batch of (oldTag . newTag) pairs.
;; Pass 1 moves every source tag to a collision-free temporary tag "_A2D_RTMP_<idx>";
;; Pass 2 moves each temporary tag to its final target tag.
;; Eliminates 100% of tag/title-stealing collisions during shifts (S02->S03) or swaps (S01<->S02).
(defun ms2d:retag-view-entities-batch (blkHandle tagPairs /
                                       dedup pair oTag nTag staged idx tmpTag
                                       ss i ent vlaObj lay stageLay own av annoPairs)
  (if (and blkHandle tagPairs)
    (progn
      (setq dedup nil)
      (foreach pair tagPairs
        (setq oTag (car pair)
              nTag (cdr pair))
        (if (and oTag nTag (/= oTag "") (/= nTag "")
                 (/= (strcase oTag) (strcase nTag))
                 (not (assoc (strcase oTag) dedup)))
          (setq dedup (cons (list (strcase oTag) oTag nTag) dedup))
        )
      )
      (setq dedup  (reverse dedup)
            staged nil
            idx    1)
      ;; Pass 1: Move all source tags -> temporary tags
      (foreach pair dedup
        (setq oTag   (cadr pair)
              nTag   (caddr pair)
              tmpTag (strcat "_A2D_RTMP_" (itoa idx)))
        (ms2d:retag-view-entities blkHandle oTag tmpTag)
        (setq staged (cons (list tmpTag nTag oTag) staged)
              idx    (1+ idx))
      )
      ;; Pass 2: Move all temporary tags -> final target tags
      (foreach pair (reverse staged)
        (ms2d:retag-view-entities blkHandle (nth 0 pair) (nth 1 pair))
      )
      ;; Also atomically retag any A2D_ANNO_VIEW-tagged dims/leaders on A2D-DIM / A2D-LEDR
      (setq annoPairs (mapcar (function (lambda (p) (cons (strcase (nth 2 p)) (nth 1 p)))) staged)
            stageLay  (strcase (a2d:layer-name "STAGE"))
            ss        (ssget "_X" (list '(410 . "Model")
                                        (cons 8 (strcat (a2d:layer-name "DIM") "," (a2d:layer-name "LEDR"))))))
      (if (and ss annoPairs)
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn
                (setq lay (strcase (vla-get-Layer vlaObj))
                      own (sheet:get-layout-owner vlaObj)
                      av  (a2d:get-anno-view vlaObj))
                (if (and (/= lay stageLay) own (= own blkHandle) av
                         (ms2d:ent-in-zone-p vlaObj *A2D-ACTIVE-2D-ZONE*)
                         (setq pair (assoc (strcase av) annoPairs)))
                  (a2d:tag-anno-view vlaObj blkHandle (cdr pair))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
      (length staged)
    )
    0
  )
)

;; Delete ALL Model Space cutline symbols (*_CUTLINE) owned by blkHandle inside *A2D-ACTIVE-2D-ZONE*
;; (prevents ghost cutlines after deleting, renumbering, or rotating sections while preserving outside copies!).
(defun ms2d:delete-all-owner-cutlines (blkHandle /
                                       ss i ent vlaObj stageLay zoneLay cutLay lay own tag cnt)
  (setq cnt 0)
  (if blkHandle
    (progn
      (setq stageLay (strcase (a2d:layer-name "STAGE"))
            zoneLay  (strcase (a2d:layer-name "ZONE"))
            cutLay   (strcase (a2d:layer-name "CUTLINE"))
            ss       (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn
                (setq lay (strcase (vla-get-Layer vlaObj)))
                (if (and (/= lay stageLay) (/= lay zoneLay))
                  (progn
                    (setq own (sheet:get-layout-owner vlaObj)
                          tag (a2d:get-ent-view-tag vlaObj))
                    (if (and own (= own blkHandle)
                             (or (= lay cutLay)
                                 (and tag (wcmatch (strcase tag) "*_CUTLINE")))
                             (ms2d:ent-in-zone-p vlaObj *A2D-ACTIVE-2D-ZONE*))
                      (progn
                        (util:safe-delete vlaObj)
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

;; Clean sweep for A2D-REBUILD (A2BR): deletes Model Space A2D-* entities owned by blkHandle
;; strictly INSIDE *A2D-ACTIVE-2D-ZONE* (views, frames, titles, cutlines, callouts, detail borders,
;; and A2D-* dims/leaders), preserving A2D-STAGE, A2D-ZONE, all non-A2D user entities, and any
;; copied 2D views parked OUTSIDE the 2D Canonical Grid Zone Box!
(defun ms2d:delete-all-owner-2d-outputs (blkHandle /
                                         ss i ent vlaObj stageLay zoneLay lay own cnt)
  (setq cnt 0)
  (if blkHandle
    (progn
      (setq stageLay (strcase (a2d:layer-name "STAGE"))
            zoneLay  (strcase (a2d:layer-name "ZONE"))
            ss       (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn
                (setq lay (strcase (vla-get-Layer vlaObj)))
                (if (and (/= lay stageLay) (/= lay zoneLay))
                  (progn
                    (setq own (sheet:get-layout-owner vlaObj))
                    (if (and own (= own blkHandle)
                             (ms2d:ent-in-zone-p vlaObj *A2D-ACTIVE-2D-ZONE*))
                      (progn
                        (util:safe-delete vlaObj)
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

;; Collect (oldBlkName . newBlkName) pairs for a cached view's named geometry blocks
;; (A2D-VISIBLE, A2D-HIDDEN, A2D-ELEVATION, A2D-SECTION) so renumbering updates block definitions in-place.
(defun ms2d:collect-view-block-rename-pairs (blkHandle viewTag newCode blkPrefix viewTitle /
                                             ents obj lay layU visU hidU elevU secU curName tgtName pairs)
  (setq visU  (strcase (a2d:layer-name "VISIBLE"))
        hidU  (strcase (a2d:layer-name "HIDDEN"))
        elevU (strcase (a2d:layer-name "ELEVATION"))
        secU  (strcase (a2d:layer-name "SECTION"))
        ents  (ms2d:collect-entities-by-view-tag blkHandle viewTag T)
        pairs nil)
  (foreach obj ents
    (if (and (util:live-vla-p obj) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
      (progn
        (setq lay  (vla-get-Layer obj)
              layU (strcase lay))
        (if (member layU (list visU hidU elevU secU))
          (progn
            (setq curName (vl-catch-all-apply 'vla-get-Name (list obj)))
            (if (and curName (not (vl-catch-all-error-p curName))
                     (/= curName "") (/= (substr curName 1 1) "*"))
              (progn
                (setq tgtName (draft:format-view-block-name blkPrefix newCode viewTitle lay))
                (if (/= (strcase curName) (strcase tgtName))
                  (setq pairs (cons (cons curName tgtName) pairs))
                )
              )
            )
          )
        )
      )
    )
  )
  (reverse pairs)
)

;; Attach "A2D_VIEW_META" XRecord onto a 1:1 Model Space view frame polyline
;; Backward-compatible: optional keys sig, gizmo-handle, view-title, parent-tag, proj-shift
(defun a2d:set-view-meta (obj metaAlist / extDict extEnt xEnt recLst pShift)
  (if (and (util:live-vla-p obj) metaAlist)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_VIEW_META")
            (dictremove extEnt "A2D_VIEW_META")
          )
          (setq pShift (if (cdr (assoc 'proj-shift metaAlist))
                         (cdr (assoc 'proj-shift metaAlist))
                         '(0.0 0.0 0.0)))
          (setq recLst
            (list
              '(0 . "XRECORD")
              '(100 . "AcDbXrecord")
              (cons 1   (cdr (assoc 'owner metaAlist)))
              (cons 2   (cdr (assoc 'view-id metaAlist)))
              (cons 3   (cdr (assoc 'plane-mode metaAlist)))
              (cons 40  (float (cdr (assoc 'scale metaAlist))))
              (cons 41  (float (cdr (assoc 'view-w metaAlist))))
              (cons 42  (float (cdr (assoc 'view-h metaAlist))))
              (cons 10  (cdr (assoc 'origin3d metaAlist)))
              (cons 11  (cdr (assoc 'ms-center metaAlist)))
              (cons 12  (cdr (assoc 'basis-x metaAlist)))
              (cons 13  (cdr (assoc 'basis-y metaAlist)))
              (cons 14  pShift)
              (cons 300 (if (cdr (assoc 'sig metaAlist))          (cdr (assoc 'sig metaAlist))          ""))
              (cons 301 (if (cdr (assoc 'gizmo-handle metaAlist)) (cdr (assoc 'gizmo-handle metaAlist)) ""))
              (cons 302 (if (cdr (assoc 'view-title metaAlist))   (cdr (assoc 'view-title metaAlist))   ""))
              (cons 303 (if (cdr (assoc 'parent-tag metaAlist))   (cdr (assoc 'parent-tag metaAlist))   ""))
            )
          )
          (setq xEnt (entmakex recLst))
          (if xEnt (dictadd extEnt "A2D_VIEW_META" xEnt))
        )
      )
    )
  )
)

(defun a2d:read-view-meta (entOrVla / vlaObj hasDict extDict extEnt rec)
  (setq vlaObj (if (= (type entOrVla) 'ENAME)
                 (vl-catch-all-apply 'vlax-ename->vla-object (list entOrVla))
                 entOrVla))
  (if (util:live-vla-p vlaObj)
    (progn
      (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list vlaObj)))
      (if (= hasDict :vlax-true)
        (progn
          (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list vlaObj)))
          (if (and extDict (not (vl-catch-all-error-p extDict)))
            (progn
              (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
              (if (and extEnt (not (vl-catch-all-error-p extEnt))
                       (setq rec (dictsearch extEnt "A2D_VIEW_META")))
                (list
                  (cons 'owner        (cdr (assoc 1 rec)))
                  (cons 'view-id      (cdr (assoc 2 rec)))
                  (cons 'plane-mode   (cdr (assoc 3 rec)))
                  (cons 'scale        (cdr (assoc 40 rec)))
                  (cons 'view-w       (cdr (assoc 41 rec)))
                  (cons 'view-h       (cdr (assoc 42 rec)))
                  (cons 'origin3d     (cdr (assoc 10 rec)))
                  (cons 'ms-center    (cdr (assoc 11 rec)))
                  (cons 'basis-x      (cdr (assoc 12 rec)))
                  (cons 'basis-y      (cdr (assoc 13 rec)))
                  (cons 'proj-shift   (if (assoc 14 rec)  (cdr (assoc 14 rec))  '(0.0 0.0 0.0)))
                  (cons 'sig          (if (assoc 300 rec) (cdr (assoc 300 rec)) ""))
                  (cons 'gizmo-handle (if (assoc 301 rec) (cdr (assoc 301 rec)) ""))
                  (cons 'view-title   (if (assoc 302 rec) (cdr (assoc 302 rec)) ""))
                  (cons 'parent-tag   (if (assoc 303 rec) (cdr (assoc 303 rec)) ""))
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
    nil
  )
)

;; Extended view frame creator supporting incremental signatures, gizmo handle, titles & proj-shift
(defun a2d:create-view-frame-ext (mspace ownerHandle viewId planeMode targetScale
                                  origin3d msCenter w1to1 h1to1 basisX basisY extraMeta /
                                  hw hh pl meta)
  (setq hw (* 0.5 (max 1.0 (float w1to1)))
        hh (* 0.5 (max 1.0 (float h1to1))))
  (setq pl (draft:add-rect mspace
             (- (car msCenter) hw) (- (cadr msCenter) hh)
             (+ (car msCenter) hw) (+ (cadr msCenter) hh)
             (a2d:layer-name "VPFRAME")))
  (if ownerHandle (sheet:set-layout-owner pl ownerHandle))
  (if (and ownerHandle viewId) (a2d:set-ent-view-tag pl ownerHandle viewId))
  (setq meta
    (append
      (list
        (cons 'owner      (if ownerHandle ownerHandle ""))
        (cons 'view-id    (if viewId viewId "VIEW"))
        (cons 'plane-mode (if planeMode planeMode "XZ"))
        (cons 'scale      (if targetScale targetScale 0.1))
        (cons 'view-w     (float w1to1))
        (cons 'view-h     (float h1to1))
        (cons 'origin3d   (if origin3d origin3d '(0.0 0.0 0.0)))
        (cons 'ms-center  (list (float (car msCenter)) (float (cadr msCenter)) 0.0))
        (cons 'basis-x    (if basisX basisX '(1.0 0.0 0.0)))
        (cons 'basis-y    (if basisY basisY '(0.0 0.0 1.0)))
      )
      (if extraMeta extraMeta nil)
    )
  )
  (a2d:set-view-meta pl meta)
  pl
)

;; Draw non-plotting view frame on A2D-VPFRAME in Model Space with full "A2D_VIEW_META"
(defun a2d:create-view-frame (mspace ownerHandle viewId planeMode targetScale
                              origin3d msCenter w1to1 h1to1 basisX basisY)
  (a2d:create-view-frame-ext mspace ownerHandle viewId planeMode targetScale
                             origin3d msCenter w1to1 h1to1 basisX basisY nil)
)

;; Collect all 1:1 view frames in Model Space (optionally filtered by ownerHandle and *A2D-ACTIVE-2D-ZONE*)
;; Returns list of (list frameVla meta minX minY maxX maxY)
(defun a2d:collect-view-frames (ownerHandleOrNil / ss i ent vlaObj meta bb p1 p2 res)
  (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model") (cons 8 (a2d:layer-name "VPFRAME"))))
        res nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (util:live-vla-p vlaObj)
          (progn
            (setq meta (a2d:read-view-meta vlaObj))
            (if (and meta
                     (or (null ownerHandleOrNil)
                         (= (cdr (assoc 'owner meta)) ownerHandleOrNil))
                     (ms2d:ent-in-zone-p vlaObj *A2D-ACTIVE-2D-ZONE*))
              (progn
                (setq bb (geom:get-bbox vlaObj))
                (if bb
                  (progn
                    (setq p1 (car bb) p2 (cadr bb))
                    (setq res (cons (list vlaObj meta (car p1) (cadr p1) (car p2) (cadr p2)) res))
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
  (reverse res)
)

;; Find smallest-area 1:1 view frame containing 2D point pt2d
(defun a2d:find-view-frame-at-pt (pt2d / frames px py best bestArea fr area pad)
  (setq frames (a2d:collect-view-frames nil)
        px (car pt2d) py (cadr pt2d)
        best nil bestArea 1e30)
  (foreach fr frames
    (setq area (* (- (nth 4 fr) (nth 2 fr)) (- (nth 5 fr) (nth 3 fr)))
          pad  (* 0.04 (max (- (nth 4 fr) (nth 2 fr)) (- (nth 5 fr) (nth 3 fr)))))
    (if (and (>= px (- (nth 2 fr) pad)) (<= px (+ (nth 4 fr) pad))
             (>= py (- (nth 3 fr) pad)) (<= py (+ (nth 5 fr) pad))
             (< area bestArea))
      (setq bestArea area best fr)
    )
  )
  best
)

(defun a2d:pick-view-frame (promptStr / pt)
  (setq pt (getpoint (if promptStr promptStr "\nClick inside a 1:1 Model Space view: ")))
  (if pt (a2d:find-view-frame-at-pt pt) nil)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: LAYOUT MANAGEMENT, PDF PLOT SETUP & TITLEBLOCKS
;;; ----------------------------------------------------------------------------

;; Resolve a unique layout base name for a given 3D input owner handle so multiple drawings
;; with identical or colliding names never overwrite each other's layouts.
(defun sheet:resolve-unique-base (doc rawBase blkHandle usedBases /
                                  base candidate idx found sfx lay2d layVp lay3d own2d ownVp own3d)
  (setq base  (util:sanitize-name rawBase)
        sfx   (a2d:cfg 'sheet-2d-suffix)
        idx   1
        found nil)
  (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))
  (while (null found)
    (setq candidate
      (if (= idx 1)
        base
        (strcat (if (> (strlen base) 15) (substr base 1 15) base) "_" (itoa idx))
      )
    )
    (if (member (strcase candidate) usedBases)
      (setq idx (1+ idx))
      (progn
        (setq lay2d (sheet:find-layout (strcat candidate sfx))
              layVp (sheet:find-layout (strcat candidate "_2D_VP"))
              lay3d (sheet:find-layout (strcat candidate "_3D")))
        (if (and (null lay2d) (null layVp) (null lay3d))
          (setq found candidate)
          (progn
            (setq own2d (if lay2d (sheet:get-layout-owner lay2d) nil)
                  ownVp (if layVp (sheet:get-layout-owner layVp) nil)
                  own3d (if lay3d (sheet:get-layout-owner lay3d) nil))
            (if (or (and own2d (= own2d blkHandle))
                    (and ownVp (= ownVp blkHandle))
                    (and own3d (= own3d blkHandle)))
              (setq found candidate)
              (setq idx (1+ idx))
            )
          )
        )
      )
    )
  )
  found
)

;; Remove stale continuation layouts (<base>_2D_2..20 and legacy <base>_2D_VP*) belonging to this input
(defun sheet:cleanup-old-continuations (doc baseName blkHandle / i cName lay own prefix sfx)
  (setq sfx (a2d:cfg 'sheet-2d-suffix))
  (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))
  ;; Also remove legacy _2D_VP main tab if present for this handle
  (setq lay (sheet:find-layout (strcat baseName "_2D_VP")))
  (if lay
    (progn
      (setq own (sheet:get-layout-owner lay))
      (if (or (null own) (= own blkHandle))
        (progn (setvar "CTAB" "Model") (util:safe-delete lay))
      )
    )
  )
  (foreach prefix (list (strcat baseName sfx "_") (strcat baseName "_2D_") (strcat baseName "_2D_VP_"))
    (setq i 2)
    (while (<= i 20)
      (setq cName (strcat prefix (itoa i))
            lay   (sheet:find-layout cName))
      (if lay
        (progn
          (setq own (sheet:get-layout-owner lay))
          (if (or (null own) (= own blkHandle))
            (progn
              (setvar "CTAB" "Model")
              (util:safe-delete lay)
            )
          )
        )
      )
      (setq i (1+ i))
    )
  )
)

;; Tag a list of persistent 1:1 Model Space entities with their owning 3D input handle
(defun ms2d:tag-ent-list (entList blkHandle / obj)
  (if blkHandle
    (foreach obj entList
      (sheet:set-layout-owner obj blkHandle)
    )
  )
)

;; Remove stale 1:1 Model Space 2D entities from a previous run for this 3D input handle
;; Strictly preserves interactive 3D gizmos on A2D-STAGE!
(defun ms2d:cleanup-block-entities (blkHandle / ss i ent vlaObj own stageLay layNm)
  (if blkHandle
    (progn
      (setq stageLay (strcase (a2d:layer-name "STAGE"))
            ss       (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn
                (setq layNm (strcase (vla-get-Layer vlaObj)))
                (if (/= layNm stageLay)
                  (progn
                    (setq own (sheet:get-layout-owner vlaObj))
                    (if (and own (= own blkHandle))
                      (util:safe-delete vlaObj)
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
)

;; Reuse an existing Paper Space Layout owned by blkHandle (clearing ONLY A2D-* entities so
;; user-drawn notes/dims on non-A2D layers stay untouched!), or create a fresh layout if absent.
(defun sheet:ensure-or-clean-a2d-layout (doc layName blkHandle /
                                         layouts lay own ssA2d i ent ed pRec plotter media)
  (setq layouts (vla-get-Layouts doc)
        lay     (sheet:find-layout layName))
  (if lay
    (progn
      (setq own (sheet:get-layout-owner lay))
      (if (and own blkHandle (/= own blkHandle))
        ;; Layout belongs to a different owner -> recreate cleanly
        (setq lay (sheet:create-layout doc layName blkHandle))
        (progn
          (if blkHandle (sheet:set-layout-owner lay blkHandle))
          (setvar "CTAB" layName)
          (if (= (getvar "TILEMODE") 0) (command "_.PSPACE"))
          (vl-catch-all-apply 'vla-put-PaperUnits (list lay acMillimeters))
          (vl-catch-all-apply 'vla-put-PlotRotation (list lay ac0degrees))
          (if (= (a2d:cfg 'auto-pdf-setup) 1)
            (progn
              (setq pRec (assoc (strcase (vl-princ-to-string (a2d:cfg 'paper-id))) *A2D-PAPERS*))
              (if pRec
                (progn
                  (setq plotter (nth 9 pRec) media (nth 10 pRec))
                  (if (and plotter (/= plotter "")) (vl-catch-all-apply 'vla-put-ConfigName (list lay plotter)))
                  (if (and media (/= media ""))     (vl-catch-all-apply 'vla-put-CanonicalMediaName (list lay media)))
                  (vl-catch-all-apply 'vla-put-PlotType (list lay acLayout))
                  (vl-catch-all-apply 'vla-put-StandardScale (list lay ac1_1))
                )
              )
            )
          )
          ;; Delete ONLY A2D-* entities (and never Paper Space viewport #1)
          (setq ssA2d (ssget "_X" (list (cons 410 layName) '(8 . "A2D-*"))))
          (if ssA2d
            (progn
              (setq i 0)
              (while (< i (sslength ssA2d))
                (setq ent (ssname ssA2d i)
                      ed  (entget ent))
                (if (not (and (= (cdr (assoc 0 ed)) "VIEWPORT")
                              (<= (cdr (assoc 69 ed)) 1)))
                  (vl-catch-all-apply 'entdel (list ent))
                )
                (setq i (1+ i))
              )
            )
          )
        )
      )
    )
    (setq lay (sheet:create-layout doc layName blkHandle))
  )
  lay
)

;; Create/Reset a clean Paper Space Layout with zero default viewports & CSV PDF plot setup
(defun sheet:create-layout (doc layName blkHandle / layouts oldLay lay ssVp i vpEnt pRec plotter media)
  (setq layouts (vla-get-Layouts doc)
        oldLay  (sheet:find-layout layName))
  (if oldLay
    (progn
      (setvar "CTAB" "Model")
      (util:safe-delete oldLay)
    )
  )
  (setq lay (vla-Add layouts layName))
  (if blkHandle (sheet:set-layout-owner lay blkHandle))
  (setvar "CTAB" layName)
  (if (= (getvar "TILEMODE") 0) (command "_.PSPACE"))
  (vl-catch-all-apply 'vla-put-PaperUnits (list lay acMillimeters))
  (vl-catch-all-apply 'vla-put-PlotRotation (list lay ac0degrees))

  ;; Optional automatic PDF plotter & canonical media setup from A2D_PaperSizes.csv
  (if (= (a2d:cfg 'auto-pdf-setup) 1)
    (progn
      (setq pRec (assoc (strcase (vl-princ-to-string (a2d:cfg 'paper-id))) *A2D-PAPERS*))
      (if pRec
        (progn
          (setq plotter (nth 9 pRec)
                media   (nth 10 pRec))
          (if (and plotter (/= plotter ""))
            (vl-catch-all-apply 'vla-put-ConfigName (list lay plotter))
          )
          (if (and media (/= media ""))
            (vl-catch-all-apply 'vla-put-CanonicalMediaName (list lay media))
          )
          (vl-catch-all-apply 'vla-put-PlotType (list lay acLayout))
          (vl-catch-all-apply 'vla-put-StandardScale (list lay ac1_1))
        )
      )
    )
  )

  ;; Remove any auto-created floating viewports (DXF 69 > 1) without vlax-for
  (setq ssVp (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 layName))))
  (if ssVp
    (progn
      (setq i 0)
      (while (< i (sslength ssVp))
        (setq vpEnt (ssname ssVp i))
        (if (> (cdr (assoc 69 (entget vpEnt))) 1)
          (vl-catch-all-apply 'entdel (list vpEnt))
        )
        (setq i (1+ i))
      )
    )
  )
  lay
)

(defun sheet:draw-iso-frame (pspace blkName sheetTitle scaleStr shapeStats nParts nSec nDet sheetFill /
                             sw sh ml mo ix1 iy1 ix2 iy2 tbw tbh tbx1 tby1 tbx2 tby2
                             i gx gy cols rows fillVal tbMode tbBlk paperTag
                             vpLay bdrLay ttlLay annLay insObj rowH)
  (setq sw (a2d:cfg 'sheet-w) sh (a2d:cfg 'sheet-h)
        ml (a2d:cfg 'margin-left) mo (a2d:cfg 'margin-other)
        tbw (a2d:cfg 'tb-w) tbh (a2d:cfg 'tb-h)
        vpLay  (a2d:layer-name "VPFRAME")
        bdrLay (a2d:layer-name "BORDER")
        ttlLay (a2d:layer-name "TITLE")
        annLay (a2d:layer-name "ANNO")
        paperTag (strcase (vl-princ-to-string (a2d:cfg 'paper-id))))
  (setq ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo))
  (setq tbx1 (- ix2 tbw) tby1 iy1 tbx2 ix2 tby2 (+ iy1 tbh))
  (setq fillVal (if sheetFill (* 100.0 sheetFill) (* 100.0 (cdr (assoc 'fill-density shapeStats)))))

  ;; Custom Titleblock Block or External DWG option
  (setq tbMode (strcase (vl-princ-to-string (a2d:cfg 'titleblock-mode)))
        tbBlk  (a2d:cfg 'titleblock-block))
  (if (and (= tbMode "CUSTOM_BLOCK")
           tbBlk (/= (strcase tbBlk) "NONE") (/= tbBlk "")
           (or (tblsearch "BLOCK" tbBlk) (findfile tbBlk)))
    (progn
      (draft:add-rect pspace 0.0 0.0 sw sh vpLay)
      (setq insObj (vl-catch-all-apply 'vla-InsertBlock
                     (list pspace (vlax-3d-point 0.0 0.0 0.0) tbBlk 1.0 1.0 1.0 0.0)))
      (if (and insObj (not (vl-catch-all-error-p insObj)))
        (vl-catch-all-apply 'vla-put-Layer (list insObj ttlLay))
      )
    )
    (progn
      ;; Procedural ISO Border + Grid + Dynamic Titleblock
      (draft:add-rect pspace 0.0 0.0 sw sh vpLay)
      (draft:add-rect pspace ix1 iy1 ix2 iy2 bdrLay)

      (setq cols 8 i 1)
      (while (< i cols)
        (setq gx (+ ix1 (* (- ix2 ix1) (/ (float i) (float cols)))))
        (draft:add-line pspace (list gx iy2) (list gx (+ iy2 4.0)) bdrLay)
        (draft:add-line pspace (list gx iy1) (list gx (- iy1 4.0)) bdrLay)
        (setq i (1+ i))
      )
      (setq rows 6 i 1)
      (while (< i rows)
        (setq gy (+ iy1 (* (- iy2 iy1) (/ (float i) (float rows)))))
        (draft:add-line pspace (list ix1 gy) (list (- ix1 4.0) gy) bdrLay)
        (draft:add-line pspace (list ix2 gy) (list (+ ix2 4.0) gy) bdrLay)
        (setq i (1+ i))
      )

      (setq rowH (/ tbh 4.0))
      (draft:add-rect pspace tbx1 tby1 tbx2 tby2 ttlLay)
      (draft:add-line pspace (list tbx1 (+ tby1 (* 3.0 rowH))) (list tbx2 (+ tby1 (* 3.0 rowH))) ttlLay)
      (draft:add-line pspace (list tbx1 (+ tby1 (* 2.0 rowH))) (list tbx2 (+ tby1 (* 2.0 rowH))) ttlLay)
      (draft:add-line pspace (list tbx1 (+ tby1 rowH)) (list tbx2 (+ tby1 rowH)) ttlLay)
      (draft:add-line pspace (list (+ tbx1 (* 0.5 tbw)) tby1) (list (+ tbx1 (* 0.5 tbw)) (+ tby1 (* 2.0 rowH))) ttlLay)

      (draft:add-text pspace (strcat sheetTitle " - " (strcase blkName))
                      (list (+ tbx1 4.0) (+ tby1 (* 3.0 rowH) 4.0)) 3.4 annLay)
      (draft:add-text pspace
        (strcat "PARTS: " (itoa nParts)
                " | ELONG: " (rtos (cdr (assoc 'elongation shapeStats)) 2 2)
                " | FLAT: "  (rtos (cdr (assoc 'flatness shapeStats)) 2 2)
                " | H: "     (rtos (cdr (assoc 'entropy shapeStats)) 2 3))
        (list (+ tbx1 4.0) (+ tby1 (* 2.0 rowH) 4.0)) 2.3 annLay)
      (draft:add-text pspace (strcat "SCALE: " scaleStr)
                      (list (+ tbx1 4.0) (+ tby1 rowH 4.0)) 2.7 annLay)
      (draft:add-text pspace (strcat "SEC: " (itoa nSec) "  DET: " (itoa nDet))
                      (list (+ tbx1 (* 0.5 tbw) 4.0) (+ tby1 rowH 4.0)) 2.4 annLay)
      (draft:add-text pspace (strcat "PROJ: "
                                     (if (= (a2d:cfg 'proj-angle) 3) "3RD ANGLE" "1ST ANGLE"))
                      (list (+ tbx1 4.0) (+ tby1 4.0)) 2.2 annLay)
      (draft:add-text pspace (strcat "FILL: " (rtos fillVal 2 1) "% | " paperTag)
                      (list (+ tbx1 (* 0.5 tbw) 4.0) (+ tby1 4.0)) 2.2 annLay)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: 2D & 3D VIEWPORT (MVIEW) BUILDERS
;;; ----------------------------------------------------------------------------

;; Map human-readable Visual Style name to native _.VSCURRENT global option keyword
(defun native:vs-name-to-cmd-kw (nm / u)
  (setq u (strcase nm))
  (cond
    ((wcmatch u "*SHADED*EDGE*,*SHADEDWITHEDGES*") "_E")
    ((wcmatch u "*CONCEPTUAL*")                    "_C")
    ((wcmatch u "*REALISTIC*")                     "_R")
    ((wcmatch u "*X-RAY*,*XRAY*")                  "_X")
    ((wcmatch u "*SHADE*GRAY*")                    "_G")
    ((wcmatch u "*SKETCHY*")                       "_SK")
    ((wcmatch u "SHADED")                          "_S")
    ((wcmatch u "*HIDDEN*")                        "_H")
    ((wcmatch u "2D*")                             "_2")
    ((wcmatch u "*WIREFRAME*")                     "_W")
    (T nil)
  )
)

;; Resolve first available Visual Style from vsNames and activate it in current MSPACE viewport
(defun native:set-vp-visual-style (vsNames / dict chosen nm kw)
  (setq dict   (dictsearch (namedobjdict) "ACAD_VISUALSTYLE")
        dict   (if dict (cdr (assoc -1 dict)) nil)
        chosen nil)
  (foreach nm vsNames
    (if (and (null chosen)
             (or (null dict) (dictsearch dict nm)))
      (setq chosen nm)
    )
  )
  (if (null chosen) (setq chosen (car vsNames)))
  (setq kw (if chosen (native:vs-name-to-cmd-kw chosen) nil))
  (initcommandversion 2)
  (if kw
    (command "_.VSCURRENT" kw)
    (if chosen (command "_.VSCURRENT" chosen))
  )
  (while (> (getvar "CMDACTIVE") 0) (command ""))
  chosen
)

;; Native 3D MVIEW Viewport Builder with Live Hardware 3D Shader Activation
(defun native:create-3d-mview (pspace center3d minP maxP cx cy vw vh vdir vsNames label /
                               doc vpObj vpEnt vpId basis xAx yAx hx hy hz projW projH vpScale viewH freezeStr)
  (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
        basis (math:view-basis vdir)
        xAx   (car basis)
        yAx   (cadr basis)
        hx    (* 0.5 (max 1e-4 (- (car maxP)   (car minP))))
        hy    (* 0.5 (max 1e-4 (- (cadr maxP)  (cadr minP))))
        hz    (* 0.5 (max 1e-4 (- (caddr maxP) (caddr minP))))
        freezeStr (a2d:freeze-3d-layers-csv))

  ;; Exact projected 2D extent of 3D bounding box along vdir
  (setq projW   (max 1e-4 (* 2.0 (+ (* hx (abs (car xAx)))
                                    (* hy (abs (cadr xAx)))
                                    (* hz (abs (caddr xAx))))))
        projH   (max 1e-4 (* 2.0 (+ (* hx (abs (car yAx)))
                                    (* hy (abs (cadr yAx)))
                                    (* hz (abs (caddr yAx))))))
        vpScale (* 0.85 (min (/ vw projW) (/ vh projH)))
        viewH   (/ (float vh) (max 1e-6 vpScale)))

  (if (/= (getvar "CVPORT") 1) (command "_.PSPACE"))
  (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))

  (setq vpObj (vla-AddPViewport pspace (vlax-3d-point cx cy 0.0) vw vh))
  (vl-catch-all-apply 'vla-put-Layer (list vpObj (a2d:layer-name "VPFRAME")))
  (vl-catch-all-apply 'vla-Display (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-ViewportOn (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-DisplayLocked (list vpObj :vlax-false))
  (vl-catch-all-apply 'vla-put-ShadePlot (list vpObj acShadePlotAsDisplayed))
  (vl-catch-all-apply 'vla-Update (list vpObj))

  (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list vpObj)))
  (if (and vpEnt (not (vl-catch-all-error-p vpEnt)))
    (progn
      (command "_.MVIEW" "_ON" vpEnt "")
      (setq vpId (cdr (assoc 69 (entget vpEnt))))
      (command "_.MSPACE")
      (if (and vpId (> vpId 1))
        (vl-catch-all-apply 'setvar (list "CVPORT" vpId))
      )
      (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-true))
      (vl-catch-all-apply 'vla-put-ActivePViewport (list doc vpObj))
      (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))
      (vl-catch-all-apply 'setvar (list "PERSPECTIVE" 0))
      (command "_.UCS" "_World")
      (command "_.-VPOINT" (list (car vdir) (cadr vdir) (caddr vdir)))
      (command "_.UCS" "_View")
      (command "_.ZOOM" "_C" (trans center3d 0 1) viewH)
      (command "_.UCS" "_World")
      ;; Freeze 2D drafting layers inside 3D presentation viewports so 1:1 Model Space 2D views never appear in 3D backgrounds
      (if (and freezeStr (/= freezeStr ""))
        (command "_.VPLAYER" "_Freeze" freezeStr "_Current" "")
      )
      (native:set-vp-visual-style vsNames)
      (command "_.PSPACE")
      (command "_.MVIEW" "_Lock" "_ON" vpEnt "")
    )
  )

  (if label
    (draft:add-text pspace label
                    (list (- cx (* 0.5 vw)) (- cy (* 0.5 vh) 5.5))
                    3.0 (a2d:layer-name "ANNO"))
  )
  vpObj
)

;; Native 2D MVIEW Viewport Builder
(defun native:create-2d-mview (pspace msCx msCy psCx psCy vpW vpH sc /
                               doc vpObj vpEnt vpId viewH)
  (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
        vpW   (max 8.0 (float vpW))
        vpH   (max 8.0 (float vpH))
        viewH (/ vpH (max 1e-6 (float sc))))

  (if (/= (getvar "CVPORT") 1) (command "_.PSPACE"))
  (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))

  (setq vpObj (vla-AddPViewport pspace (vlax-3d-point psCx psCy 0.0) vpW vpH))
  (vl-catch-all-apply 'vla-put-Layer (list vpObj (a2d:layer-name "VPFRAME")))
  (vl-catch-all-apply 'vla-Display (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-ViewportOn (list vpObj :vlax-true))
  (vl-catch-all-apply 'vla-put-DisplayLocked (list vpObj :vlax-false))
  (vl-catch-all-apply 'vla-Update (list vpObj))

  (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list vpObj)))
  (if (and vpEnt (not (vl-catch-all-error-p vpEnt)))
    (progn
      (command "_.MVIEW" "_ON" vpEnt "")
      (setq vpId (cdr (assoc 69 (entget vpEnt))))
      (command "_.MSPACE")
      (if (and vpId (> vpId 1))
        (vl-catch-all-apply 'setvar (list "CVPORT" vpId))
      )
      (vl-catch-all-apply 'vla-put-MSpace (list doc :vlax-true))
      (vl-catch-all-apply 'vla-put-ActivePViewport (list doc vpObj))
      (vl-catch-all-apply 'setvar (list "UCSFOLLOW" 0))
      (vl-catch-all-apply 'setvar (list "PERSPECTIVE" 0))
      (command "_.UCS" "_World")
      (command "_.-VPOINT" '(0.0 0.0 1.0))
      (command "_.ZOOM" "_C" (list (float msCx) (float msCy) 0.0) viewH)
      ;; Freeze non-plotting interactive 3D staging gizmos & zone boxes inside every 2D viewport
      (if (tblsearch "LAYER" (a2d:layer-name "STAGE"))
        (command "_.VPLAYER" "_Freeze" (a2d:layer-name "STAGE") "_Current" "")
      )
      (if (tblsearch "LAYER" (a2d:layer-name "ZONE"))
        (command "_.VPLAYER" "_Freeze" (a2d:layer-name "ZONE") "_Current" "")
      )
      (command "_.PSPACE")
      (command "_.MVIEW" "_Lock" "_ON" vpEnt "")
    )
  )
  vpObj
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: 1:1 MODEL SPACE PLACEMENT & UNIFIED VIEWPORT SHEET BUILDER
;;; ----------------------------------------------------------------------------

;; Package a 1:1 (0,0)-centered Model Space view entity list into cleanly named,
;; view-centered blocks (<Input>_<Code>_<Title>_A2D-ELEVATION / A2D-HIDDEN / A2D-VISIBLE / A2D-SECTION),
;; grouping elevation fill AcDbRegions on Layer "0" inside A2D-ELEVATION (sent to back in DrawOrder
;; with ByLayer transparency) and section cut AcDbRegions inside A2D-SECTION (brought to top in DrawOrder),
;; leaving hatching deferred to R2L for faster projection and tagging every placed block.
(defun ms2d:place-1to1-view-named (doc mspace entList targetPt viewScale blkHandle viewTag
                                   blkPrefix codeStr titleStr /
                                   tx ty visLay hidLay elevLay secLay
                                   visLayU hidLayU elevLayU secLayU
                                   byLayerMode visBlks visWires hidBlks elevRegions secRegions miscEnts
                                   obj oName layU explode-solprof-blks
                                   visPair visSubs visFallback hidPair hidSubs hidFallback
                                   wObj insObj insElev insSec regObj regCol
                                   elevFillEnts secFillEnts placed tag-placed)
  (setq tx          (float (car targetPt))
        ty          (float (cadr targetPt))
        visLay      (a2d:layer-name "VISIBLE")
        hidLay      (a2d:layer-name "HIDDEN")
        elevLay     (a2d:layer-name "ELEVATION")
        secLay      (a2d:layer-name "SECTION")
        visLayU     (strcase visLay)
        hidLayU     (strcase hidLay)
        elevLayU    (strcase elevLay)
        secLayU     (strcase secLay)
        byLayerMode (= (strcase (vl-princ-to-string (a2d:cfg 'color-mode))) "BYLAYER")
        visBlks     nil
        visWires    nil
        hidBlks     nil
        elevRegions nil
        secRegions  nil
        miscEnts    nil
        insElev     nil
        insSec      nil
        placed      nil)

  (defun tag-placed (o)
    (if (util:live-vla-p o)
      (progn
        (if viewTag
          (a2d:set-ent-view-tag o blkHandle viewTag)
          (if blkHandle (sheet:set-layout-owner o blkHandle))
        )
        (setq placed (cons o placed))
      )
    )
  )

  (defun explode-solprof-blks (blkList / subs fallbacks b expRes items subObj)
    (setq subs nil fallbacks nil)
    (foreach b blkList
      (if (util:live-vla-p b)
        (progn
          (setq expRes (vl-catch-all-apply 'vla-Explode (list b))
                items  (util:variant-safearray->list expRes))
          (if items
            (progn
              (util:safe-delete b)
              (foreach subObj items
                (if (util:live-vla-p subObj)
                  (progn
                    (vl-catch-all-apply 'vla-put-Layer (list subObj "0"))
                    (vl-catch-all-apply 'vla-put-Linetype (list subObj "ByLayer"))
                    (vl-catch-all-apply 'vla-put-Lineweight (list subObj -1))
                    (vl-catch-all-apply 'vla-put-EntityTransparency (list subObj "ByLayer"))
                    (if byLayerMode
                      (vl-catch-all-apply 'vla-put-Color (list subObj acByLayer))
                    )
                    (setq subs (cons subObj subs))
                  )
                )
              )
            )
            (setq fallbacks (cons b fallbacks))
          )
        )
      )
    )
    (list (reverse subs) (reverse fallbacks))
  )

  ;; Partition raw (0,0)-centered entities by role (preserving back-to-front elevRegions order)
  (foreach obj entList
    (if (util:live-vla-p obj)
      (progn
        (setq oName (vla-get-ObjectName obj)
              layU  (strcase (vla-get-Layer obj)))
        (cond
          ((and (= oName "AcDbRegion") (= layU elevLayU))
            (setq elevRegions (cons obj elevRegions))
          )
          ((= oName "AcDbRegion")
            (setq secRegions (cons obj secRegions))
          )
          ((and (= oName "AcDbBlockReference") (= layU hidLayU))
            (setq hidBlks (cons obj hidBlks))
          )
          ((and (= oName "AcDbBlockReference") (= layU visLayU))
            (setq visBlks (cons obj visBlks))
          )
          ((= layU visLayU)
            (setq visWires (cons obj visWires))
          )
          (T
            (setq miscEnts (cons obj miscEnts))
          )
        )
      )
    )
  )
  (setq visBlks     (reverse visBlks)
        visWires    (reverse visWires)
        hidBlks     (reverse hidBlks)
        elevRegions (reverse elevRegions)
        secRegions  (reverse secRegions)
        miscEnts    (reverse miscEnts))

  ;; 1. Elevation Solid-Color Regions -> Named Block on A2D-ELEVATION (regions only; R2L creates hatches)
  ;;    Inserted FIRST & sent to bottom in DrawOrder (below A2D-HIDDEN, A2D-VISIBLE, A2D-SECTION).
  ;;    Internal entities sit on Layer "0" with ByLayer lineweight & ByLayer transparency.
  (if elevRegions
    (progn
      (setq elevFillEnts nil)
      (foreach regObj elevRegions
        (if (util:live-vla-p regObj)
          (progn
            (setq regCol (if byLayerMode nil (color:resolve-vla doc regObj nil nil)))
            (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
            (vl-catch-all-apply 'vla-put-Linetype (list regObj "ByLayer"))
            (vl-catch-all-apply 'vla-put-Lineweight (list regObj -1))
            (vl-catch-all-apply 'vla-put-EntityTransparency (list regObj "ByLayer"))
            (if regCol
              (color:apply-vla regObj regCol)
              (vl-catch-all-apply 'vla-put-Color (list regObj acByLayer))
            )
            (setq elevFillEnts (cons regObj elevFillEnts))
          )
        )
      )
      (if elevFillEnts
        (progn
          (setq insElev
            (draft:package-ents-as-named-block doc mspace (reverse elevFillEnts)
              (draft:format-view-block-name blkPrefix codeStr titleStr elevLay)
              targetPt elevLay nil))
          (if (util:live-vla-p insElev)
            (progn
              (vl-catch-all-apply 'vla-put-EntityTransparency (list insElev "ByLayer"))
              (tag-placed insElev)
            )
          )
        )
      )
    )
  )

  ;; 2. Hidden Geometry -> Named Block on A2D-HIDDEN
  (setq hidPair     (explode-solprof-blks hidBlks)
        hidSubs     (car hidPair)
        hidFallback (cadr hidPair))
  (if hidSubs
    (progn
      (setq insObj
        (draft:package-ents-as-named-block doc mspace hidSubs
          (draft:format-view-block-name blkPrefix codeStr titleStr hidLay)
          targetPt hidLay 0.55))
      (if (util:live-vla-p insObj)
        (progn
          (vl-catch-all-apply 'vla-put-EntityTransparency (list insObj "ByLayer"))
          (tag-placed insObj)
        )
      )
    )
  )
  (foreach obj hidFallback
    (if (util:live-vla-p obj)
      (progn
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point tx ty 0.0)))
        (vl-catch-all-apply 'vla-put-LinetypeScale (list obj 0.55))
        (vl-catch-all-apply 'vla-put-EntityTransparency (list obj "ByLayer"))
        (tag-placed obj)
      )
    )
  )

  ;; 3. Visible Geometry -> Named Block on A2D-VISIBLE (SOLPROF curves + wireframe fallback)
  (setq visPair     (explode-solprof-blks visBlks)
        visSubs     (car visPair)
        visFallback (cadr visPair))
  (foreach wObj visWires
    (if (util:live-vla-p wObj)
      (progn
        (vl-catch-all-apply 'vla-put-Layer (list wObj "0"))
        (vl-catch-all-apply 'vla-put-Linetype (list wObj "ByLayer"))
        (vl-catch-all-apply 'vla-put-Lineweight (list wObj -1))
        (if byLayerMode
          (vl-catch-all-apply 'vla-put-Color (list wObj acByLayer))
        )
        (setq visSubs (append visSubs (list wObj)))
      )
    )
  )
  (if visSubs
    (progn
      (setq insObj
        (draft:package-ents-as-named-block doc mspace visSubs
          (draft:format-view-block-name blkPrefix codeStr titleStr visLay)
          targetPt visLay nil))
      (tag-placed insObj)
    )
  )
  (foreach obj visFallback
    (if (util:live-vla-p obj)
      (progn
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point tx ty 0.0)))
        (tag-placed obj)
      )
    )
  )

  ;; 4. Section Cut Regions -> Single Named Block on A2D-SECTION (regions only; R2L creates hatches)
  ;;    Internal regions live on Layer "0" with ByLayer lineweight, preserving color-mode.
  (if secRegions
    (progn
      (setq secFillEnts nil)
      (foreach regObj secRegions
        (if (util:live-vla-p regObj)
          (progn
            (setq regCol (if byLayerMode nil (color:resolve-vla doc regObj nil nil)))
            (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
            (vl-catch-all-apply 'vla-put-Linetype (list regObj "ByLayer"))
            (vl-catch-all-apply 'vla-put-Lineweight (list regObj -1))
            (if regCol
              (color:apply-vla regObj regCol)
              (vl-catch-all-apply 'vla-put-Color (list regObj acByLayer))
            )
            (setq secFillEnts (cons regObj secFillEnts))
          )
        )
      )
      (if secFillEnts
        (progn
          (setq insSec
            (draft:package-ents-as-named-block doc mspace (reverse secFillEnts)
              (draft:format-view-block-name blkPrefix codeStr titleStr secLay)
              targetPt secLay nil))
          (tag-placed insSec)
        )
      )
    )
  )

  ;; 5. Any remaining miscellaneous entities
  (foreach obj miscEnts
    (if (util:live-vla-p obj)
      (progn
        (vl-catch-all-apply 'vla-Move
          (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point tx ty 0.0)))
        (if (= (strcase (vla-get-Layer obj)) hidLayU)
          (vl-catch-all-apply 'vla-put-LinetypeScale (list obj 0.55))
        )
        (tag-placed obj)
      )
    )
  )

  ;; 6. Enforce DrawOrder: A2D-ELEVATION strictly at bottom, A2D-SECTION strictly at top
  (if (util:live-vla-p insElev)
    (draft:set-draw-order mspace (list insElev) nil)
  )
  (if (util:live-vla-p insSec)
    (draft:set-draw-order mspace (list insSec) T)
  )

  (reverse placed)
)

(defun ms2d:place-1to1-view-tagged (doc mspace entList targetPt viewScale blkHandle viewTag)
  (ms2d:place-1to1-view-named doc mspace entList targetPt viewScale blkHandle viewTag
    nil viewTag nil)
)

(defun ms2d:place-1to1-view (doc mspace entList targetPt viewScale blkHandle)
  (ms2d:place-1to1-view-named doc mspace entList targetPt viewScale blkHandle nil
    nil nil nil)
)

;; Render a list of packed & elevation-aligned Section, Ortho Aux & Detail items on <Name>_2D
;; using clean borderless Paper Space Viewports pointing to 1:1 Model Space views.
;; All drawing titles, red-flag section symbols, and 45-deg stepped detail callouts live as
;; attributed blocks in 1:1 Model Space (zero Paper Space label clutter!).
(defun a2d:render-vp-packed-items (parentVpSpace targetVpSpace targetLayName
                                   packedItems labelH
                                   frontPt topPt rightPt fW fH tW tH
                                   center3d baseScale spanX spanY spanZ
                                   secPosMap detMetaMap sheetIdx /
                                   item id bx by bw bh payload geomW geomH
                                   ix iy secSpec secScale msSecPt
                                   auxEntry dims1to1 secW1to1 secH1to1
                                   detSpec detMeta msDetPt srcRad dstRad vpScale
                                   dstW dstH
                                   ortSpec ortView ortScale msOrtPt ortW1to1 ortH1to1
                                   ax)
  (setvar "CTAB" targetLayName)
  (command "_.PSPACE")

  (foreach item packedItems
    (setq id      (nth 0 item)
          bx      (nth 1 item)
          by      (nth 2 item)
          bw      (nth 3 item)
          bh      (nth 4 item)
          payload (nth 5 item)
          geomW   (- bw 10.0)
          geomH   (- bh labelH 6.0)
          ix      (+ bx (* 0.5 bw))
          iy      (+ by labelH 3.0 (* 0.5 geomH)))
    (cond
      ((= (car payload) 'SECTION)
        (setq secSpec     (cadr payload)
              secScale    (caddr payload)
              msSecPt     (cdr (assoc id secPosMap))
              auxEntry    (assoc id *A2D-AUX-1TO1-MAP*)
              dims1to1    (if auxEntry (nth 5 auxEntry) nil)
              ax          (cdr (assoc 'axis secSpec))
              secW1to1    (if dims1to1
                            (car dims1to1)
                            (cond ((= ax 'X) spanY) ((= ax 'Z) spanX) (T spanX)))
              secH1to1    (if dims1to1
                            (cadr dims1to1)
                            (if (= ax 'Z) spanY spanZ)))
        (if msSecPt
          (a2d:create-padded-primary-mview targetVpSpace msSecPt (list ix iy)
            (min (- bw 8.0) (* secScale secW1to1))
            (min geomH      (* secScale secH1to1))
            10.0 14.0 16.0 10.0 secScale)
        )
      )
      ((= (car payload) 'ORTHO_AUX)
        (setq ortSpec  (cadr payload)
              ortScale (caddr payload)
              ortView  (strcase (cdr (assoc 'view ortSpec)))
              msOrtPt  (cdr (assoc id secPosMap))
              auxEntry (assoc id *A2D-AUX-1TO1-MAP*)
              dims1to1 (if auxEntry (nth 5 auxEntry) nil)
              ortW1to1 (if dims1to1 (car dims1to1) (if (= ortView "LEFT") spanY spanX))
              ortH1to1 (if dims1to1 (cadr dims1to1) (if (= ortView "BOTTOM") spanY spanZ)))
        (if (null msOrtPt) (setq msOrtPt (cdr (assoc id detMetaMap))))
        (if msOrtPt
          (a2d:create-padded-primary-mview targetVpSpace msOrtPt (list ix iy)
            (min (- bw 8.0) (* ortScale ortW1to1))
            (min geomH      (* ortScale ortH1to1))
            8.0 8.0 16.0 8.0 ortScale)
        )
      )
      ((= (car payload) 'DETAIL)
        (setq detSpec (cadr payload)
              detMeta (cdr (assoc id detMetaMap)))
        (if detMeta
          (progn
            (setq msDetPt (cdr (assoc 'ms-ctr   detMeta))
                  dstRad  (cdr (assoc 'dst-rad  detMeta))
                  vpScale (cdr (assoc 'vp-scale detMeta))
                  dstW    (if (cdr (assoc 'dst-w detMeta)) (cdr (assoc 'dst-w detMeta)) (* 2.0 dstRad))
                  dstH    (if (cdr (assoc 'dst-h detMeta)) (cdr (assoc 'dst-h detMeta)) (* 2.0 dstRad)))
            ;; Borderless Paper Space Viewport framing the 1:1 Detail cutout + its 1:1 Title block below
            (a2d:create-padded-primary-mview targetVpSpace msDetPt (list ix iy)
              dstW dstH 8.0 8.0 16.0 6.0 vpScale)
          )
        )
      )
    )
  )
)

;; Create a primary view Paper Space Viewport on <Name>_2D with asymmetric dimension
;; padding so the viewport encloses both the 1:1 geometry and its 1:1 Model Space dimensions
;; while keeping the view's projection origin locked at exact Paper Space point psPt!
(defun a2d:create-padded-primary-mview (pspace msPt psPt geomW geomH
                                        padL padR padB padT sc /
                                        dxPs dyPs vpW vpH vpPsCx vpPsCy vpMsCx vpMsCy)
  (setq dxPs   (* 0.5 (- padR padL))
        dyPs   (* 0.5 (- padT padB))
        vpW    (+ geomW padL padR)
        vpH    (+ geomH padB padT)
        vpPsCx (+ (car psPt) dxPs)
        vpPsCy (+ (cadr psPt) dyPs)
        vpMsCx (+ (car msPt)  (/ dxPs (max 1e-6 sc)))
        vpMsCy (+ (cadr msPt) (/ dyPs (max 1e-6 sc))))
  (native:create-2d-mview pspace vpMsCx vpMsCy vpPsCx vpPsCy vpW vpH sc)
)

;; Build the complete 1:1 Actual-Size Model Space 2D Arrangement (with "A2D_VIEW_META" frames,
;; 1:1 dimensions, and 1:1 leaders) AND the Viewport-Based 2D Layouts (<Base>_2D, <Base>_2D_2, ...)
(defun a2d:build-ms-and-vp-layouts (doc mspace baseName blkPrefix blkHandle
                                    msFront1to1 msTop1to1 msRight1to1 msIso1to1
                                    minP maxP center3d spanX spanY spanZ isoW isoH
                                    features shapeStats sections details
                                    cylFront cylTop datX datY datZ
                                    sheetScale scaleStr isoScale projAngle
                                    sw sh ml mo tbw tbh
                                    primX0 primY0 pBlk
                                    frontPt topPt rightPt isoPt
                                    fW fH tW tH rW rH col1W col2W row1H row2H
                                    page1Items extraPages sheetFills labelH total2dSheets /
                                    msPlan msFrontPt msTopPt msRightPt msIsoPt
                                    secPosMap detPosMap frontMSBlks topMSBlks rightMSBlks
                                    frontDetCtr topDetCtr rightDetCtr tempParentEnts
                                    srcDetBlks srcDetCtr detView detBasX detBasY detMetaMap
                                    entry id kind secSpec secScale secEnts msSecPt dims1to1
                                    ortSpec ortView ortEnts msOrtPt ortScale
                                    detSpec baseSc maxDia msDetPt detMeta parentMsPt
                                    sfx layVpName layVpObj layVpBlk vpCreated
                                    ix1 iy1 ix2 iy2 tbx1 tby2 bounds tbObs primObs s1FixedObs gap
                                    vpPage1Items pageIdx contVpName contVpObj contVpBlk
                                    pageItems vpPageItems pageFill enabledViews annLay
                                    bX bY ax secBas secW1to1 secH1to1 obj
                                    eCodeNum sCodeNum dCodeNum titleDropMM
                                    eCodeStr detCodeStr secCodeStr placedView)
  (setq sfx (a2d:cfg 'sheet-2d-suffix)
        annLay (a2d:layer-name "ANNO")
        enabledViews (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'views-enabled)))
        blkPrefix (if (and blkPrefix (/= blkPrefix "")) blkPrefix (util:sanitize-block-prefix baseName)))
  (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))

  ;; 1. Clean up any previous run's 1:1 Model Space 2D entities for this owner handle
  (ms2d:cleanup-block-entities blkHandle)

  ;; 2. Compute Elevation-Aligned 1:1 Model Space Whitespace Layout
  (setq msPlan    (ms2d:compute-elev-aligned-layout
                    spanX spanY spanZ isoW isoH *A2D-AUX-1TO1-MAP*
                    sheetScale projAngle minP
                    (if *A2D-GLOBAL-MIN3D-Y* *A2D-GLOBAL-MIN3D-Y* (cadr minP)))
        msFrontPt (cdr (assoc 'front-pt msPlan))
        msTopPt   (cdr (assoc 'top-pt   msPlan))
        msRightPt (cdr (assoc 'right-pt msPlan))
        msIsoPt   (cdr (assoc 'iso-pt   msPlan))
        secPosMap (cdr (assoc 'sec-map  msPlan))
        detPosMap (cdr (assoc 'det-map  msPlan)))

  ;; 3. Place 1:1 Primary Views as Named Blocks FIRST so Detail XCLIPs reuse the exact named blocks!
  (setq detMetaMap     nil
        frontMSBlks    nil
        topMSBlks      nil
        rightMSBlks    nil
        frontDetCtr    '(0.0 0.0 0.0)
        topDetCtr      '(0.0 0.0 0.0)
        rightDetCtr    '(0.0 0.0 0.0)
        tempParentEnts nil
        eCodeNum       1
        sCodeNum       1
        dCodeNum       1
        titleDropMM    (if (> (a2d:cfg 'dim-density) 0) 30.0 9.0))

  (if (and msFront1to1 (member "FRONT" enabledViews))
    (progn
      (setq eCodeStr   (strcat "E" (if (< eCodeNum 10) (strcat "0" (itoa eCodeNum)) (itoa eCodeNum)))
            placedView (ms2d:place-1to1-view-named doc mspace msFront1to1 msFrontPt sheetScale
                         blkHandle nil blkPrefix eCodeStr (sym:default-view-title "FRONT"))
            frontMSBlks (vl-remove-if-not
                          (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
                          placedView)
            frontDetCtr msFrontPt)
      (a2d:create-view-frame mspace blkHandle "FRONT" "XZ" sheetScale center3d msFrontPt
        spanX spanZ '(1.0 0.0 0.0) '(0.0 0.0 1.0))
      (sym:place-title-block doc mspace
        (list (car msFrontPt) (- (cadr msFrontPt) (* 0.5 spanZ) (/ titleDropMM (max 1e-6 sheetScale))))
        eCodeStr (sym:default-view-title "FRONT") (/ 1.0 (max 1e-6 sheetScale)) blkHandle "FRONT_TITLE")
      (setq eCodeNum (1+ eCodeNum))
    )
    (if msFront1to1
      (progn
        ;; Projected only to serve a Detail cutout -> package cleanly at (0,0), clone for Detail, then delete unshown parent
        (setq placedView (ms2d:place-1to1-view-named doc mspace msFront1to1 '(0.0 0.0 0.0) sheetScale
                           blkHandle nil blkPrefix nil (sym:default-view-title "FRONT"))
              frontMSBlks (vl-remove-if-not
                            (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
                            placedView)
              frontDetCtr '(0.0 0.0 0.0)
              tempParentEnts (append placedView tempParentEnts))
      )
    )
  )
  (if (and msTop1to1 (member "TOP" enabledViews))
    (progn
      (setq eCodeStr   (strcat "E" (if (< eCodeNum 10) (strcat "0" (itoa eCodeNum)) (itoa eCodeNum)))
            placedView (ms2d:place-1to1-view-named doc mspace msTop1to1 msTopPt sheetScale
                         blkHandle nil blkPrefix eCodeStr (sym:default-view-title "TOP"))
            topMSBlks  (vl-remove-if-not
                         (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
                         placedView)
            topDetCtr  msTopPt)
      (a2d:create-view-frame mspace blkHandle "TOP" "XY" sheetScale center3d msTopPt
        spanX spanY '(1.0 0.0 0.0) '(0.0 1.0 0.0))
      (sym:place-title-block doc mspace
        (list (car msTopPt) (- (cadr msTopPt) (* 0.5 spanY) (/ (if (and (= projAngle 1) (> (a2d:cfg 'dim-density) 0)) 30.0 9.0) (max 1e-6 sheetScale))))
        eCodeStr (sym:default-view-title "TOP") (/ 1.0 (max 1e-6 sheetScale)) blkHandle "TOP_TITLE")
      (setq eCodeNum (1+ eCodeNum))
    )
    (if msTop1to1
      (progn
        (setq placedView (ms2d:place-1to1-view-named doc mspace msTop1to1 '(0.0 0.0 0.0) sheetScale
                           blkHandle nil blkPrefix nil (sym:default-view-title "TOP"))
              topMSBlks  (vl-remove-if-not
                           (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
                           placedView)
              topDetCtr  '(0.0 0.0 0.0)
              tempParentEnts (append placedView tempParentEnts))
      )
    )
  )
  (if (and msRight1to1 (member "RIGHT" enabledViews))
    (progn
      (setq eCodeStr    (strcat "E" (if (< eCodeNum 10) (strcat "0" (itoa eCodeNum)) (itoa eCodeNum)))
            placedView  (ms2d:place-1to1-view-named doc mspace msRight1to1 msRightPt sheetScale
                          blkHandle nil blkPrefix eCodeStr (sym:default-view-title "RIGHT"))
            rightMSBlks (vl-remove-if-not
                          (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
                          placedView)
            rightDetCtr msRightPt)
      (a2d:create-view-frame mspace blkHandle "RIGHT" "YZ" sheetScale center3d msRightPt
        spanY spanZ '(0.0 1.0 0.0) '(0.0 0.0 1.0))
      (sym:place-title-block doc mspace
        (list (car msRightPt) (- (cadr msRightPt) (* 0.5 spanZ) (/ (if (> (a2d:cfg 'dim-density) 0) 24.0 9.0) (max 1e-6 sheetScale))))
        eCodeStr (sym:default-view-title "RIGHT") (/ 1.0 (max 1e-6 sheetScale)) blkHandle "RIGHT_TITLE")
      (setq eCodeNum (1+ eCodeNum))
    )
    (if msRight1to1
      (progn
        (setq placedView  (ms2d:place-1to1-view-named doc mspace msRight1to1 '(0.0 0.0 0.0) sheetScale
                            blkHandle nil blkPrefix nil (sym:default-view-title "RIGHT"))
              rightMSBlks (vl-remove-if-not
                            (function (lambda (b) (= (vla-get-ObjectName b) "AcDbBlockReference")))
                            placedView)
              rightDetCtr '(0.0 0.0 0.0)
              tempParentEnts (append placedView tempParentEnts))
      )
    )
  )
  (if (and msIso1to1 (member "ISO" enabledViews))
    (progn
      (setq eCodeStr (strcat "E" (if (< eCodeNum 10) (strcat "0" (itoa eCodeNum)) (itoa eCodeNum))))
      (ms2d:place-1to1-view-named doc mspace msIso1to1 msIsoPt isoScale
        blkHandle nil blkPrefix eCodeStr (sym:default-view-title "ISO"))
      (a2d:create-view-frame mspace blkHandle "ISO" "ISO" isoScale center3d msIsoPt
        isoW isoH '(1.0 0.0 0.0) '(0.0 1.0 0.0))
      (sym:place-title-block doc mspace
        (list (car msIsoPt) (- (cadr msIsoPt) (* 0.5 isoH) (/ 9.0 (max 1e-6 isoScale))))
        eCodeStr (sym:default-view-title "ISO") (/ 1.0 (max 1e-6 isoScale)) blkHandle "ISO_TITLE")
      (setq eCodeNum (1+ eCodeNum))
    )
    (foreach obj msIso1to1 (util:safe-delete obj))
  )

  ;; 4. Build Separate 1:1 XCLIPped Detail Cutout Pieces by directly cloning parent Named Blocks
  (foreach entry (reverse *A2D-AUX-1TO1-MAP*)
    (setq id   (nth 0 entry)
          kind (nth 1 entry))
    (if (= kind 'DETAIL)
      (progn
        (setq detSpec (nth 2 entry)
              baseSc  (nth 3 entry)
              maxDia  (nth 4 entry)
              msDetPt (cdr (assoc id detPosMap))
              detView (strcase (if (cdr (assoc 'view-id detSpec)) (cdr (assoc 'view-id detSpec)) "FRONT"))
              srcDetBlks (cond ((and (= detView "TOP")   topMSBlks)   topMSBlks)
                               ((and (= detView "RIGHT") rightMSBlks) rightMSBlks)
                               (T                                     frontMSBlks))
              srcDetCtr  (cond ((and (= detView "TOP")   topMSBlks)   topDetCtr)
                               ((and (= detView "RIGHT") rightMSBlks) rightDetCtr)
                               (T                                     frontDetCtr))
              detBasX (if (= detView "RIGHT") '(0.0 1.0 0.0) '(1.0 0.0 0.0))
              detBasY (if (= detView "TOP")   '(0.0 1.0 0.0) '(0.0 0.0 1.0)))
        (if (and msDetPt srcDetBlks)
          (progn
            (setq detMeta (ms2d:create-1to1-detail-piece
                            srcDetBlks srcDetCtr center3d baseSc detSpec maxDia msDetPt blkHandle)
                  detCodeStr (strcat "D" (if (< dCodeNum 10) (strcat "0" (itoa dCodeNum)) (itoa dCodeNum)))
                  dCodeNum   (1+ dCodeNum))
            (setq detMetaMap (cons (cons id (cons (cons 'code detCodeStr) detMeta)) detMetaMap))
            (a2d:create-view-frame mspace blkHandle
              (strcat "DET_" (cdr (assoc 'label detSpec)))
              "DETAIL"
              (cdr (assoc 'vp-scale detMeta))
              center3d msDetPt
              (* 2.0 (cdr (assoc 'ms-rad detMeta)))
              (* 2.0 (cdr (assoc 'ms-rad detMeta)))
              detBasX detBasY)
            (sym:place-title-block doc mspace
              (list (car msDetPt) (- (cadr msDetPt) (cdr (assoc 'ms-hh detMeta)) (/ 8.5 (max 1e-6 (cdr (assoc 'vp-scale detMeta))))))
              detCodeStr "DETAIL" (/ 1.0 (max 1e-6 (cdr (assoc 'vp-scale detMeta)))) blkHandle (strcat detCodeStr "_TITLE"))
          )
        )
      )
    )
  )
  (foreach obj tempParentEnts (util:safe-delete obj))

  ;; 4b. Place Section Views (with grouped A2D-SECTION cut+hatch block) & Extra Ortho Views
  (foreach entry (reverse *A2D-AUX-1TO1-MAP*)
    (setq id   (nth 0 entry)
          kind (nth 1 entry))
    (cond
      ((= kind 'SECTION)
        (setq secSpec  (nth 2 entry)
              secScale (nth 3 entry)
              secEnts  (nth 4 entry)
              dims1to1 (nth 5 entry)
              msSecPt  (cdr (assoc id secPosMap))
              ax       (cdr (assoc 'axis secSpec))
              secW1to1 (if dims1to1 (car dims1to1) (if (= ax 'X) spanY spanX))
              secH1to1 (if dims1to1 (cadr dims1to1) (if (= ax 'Z) spanY spanZ))
              secBas   (math:view-basis
                         (cond ((= ax 'X) '(1.0 0.0 0.0))
                               ((= ax 'Z) '(0.0 0.0 1.0))
                               (T         '(0.0 -1.0 0.0))))
              secCodeStr (strcat "S" (if (< sCodeNum 10) (strcat "0" (itoa sCodeNum)) (itoa sCodeNum)))
              sCodeNum   (1+ sCodeNum))
        (if msSecPt
          (progn
            (ms2d:place-1to1-view-named doc mspace secEnts msSecPt secScale
              blkHandle nil blkPrefix secCodeStr "SECTION")
            (a2d:create-view-frame mspace blkHandle
              (strcat "SEC_" (cdr (assoc 'label secSpec)))
              (strcat "SEC_" (vl-princ-to-string ax))
              secScale center3d msSecPt
              secW1to1 secH1to1 (car secBas) (cadr secBas))
            (sym:place-title-block doc mspace
              (list (car msSecPt) (- (cadr msSecPt) (* 0.5 secH1to1) (/ 9.0 (max 1e-6 secScale))))
              secCodeStr "SECTION" (/ 1.0 (max 1e-6 secScale)) blkHandle (strcat secCodeStr "_TITLE"))
          )
        )
      )
      ((= kind 'ORTHO_AUX)
        (setq ortSpec  (nth 2 entry)
              ortView  (strcase (cdr (assoc 'view ortSpec)))
              ortScale (nth 3 entry)
              ortEnts  (nth 4 entry)
              dims1to1 (nth 5 entry)
              msOrtPt  (if (member ortView '("LEFT" "BACK"))
                         (cdr (assoc id secPosMap))
                         (cdr (assoc id detPosMap)))
              bX       (cond ((= ortView "LEFT") '(0.0 -1.0 0.0))
                             ((= ortView "BACK") '(-1.0 0.0 0.0))
                             (T                  '(1.0 0.0 0.0)))
              bY       (if (= ortView "BOTTOM") '(0.0 -1.0 0.0) '(0.0 0.0 1.0)))
        (if (and msOrtPt ortEnts)
          (progn
            (setq eCodeStr (strcat "E" (if (< eCodeNum 10) (strcat "0" (itoa eCodeNum)) (itoa eCodeNum))))
            (ms2d:place-1to1-view-named doc mspace ortEnts msOrtPt ortScale
              blkHandle nil blkPrefix eCodeStr (sym:default-view-title ortView))
            (a2d:create-view-frame mspace blkHandle ortView ortView ortScale center3d msOrtPt
              (if dims1to1 (car dims1to1) spanX)
              (if dims1to1 (cadr dims1to1) spanZ)
              bX bY)
            (sym:place-title-block doc mspace
              (list (car msOrtPt) (- (cadr msOrtPt) (* 0.5 (if dims1to1 (cadr dims1to1) spanZ)) (/ 9.0 (max 1e-6 ortScale))))
              eCodeStr (sym:default-view-title ortView) (/ 1.0 (max 1e-6 ortScale)) blkHandle (strcat ortView "_TITLE"))
            (setq eCodeNum (1+ eCodeNum))
          )
        )
      )
    )
  )

  ;; 5. Generate 1:1 Model Space Clustered Chain/Overall & Cylindrical Auto-Dimensions
  (setvar "CTAB" "Model")
  (if (> (a2d:cfg 'dim-density) 0)
    (progn
      (dim:configure-style-ms sheetScale)
      (setq *A2D-CUR-DIM-VIEWID* "FRONT")
      (if (member "FRONT" enabledViews)
        (if (= projAngle 3)
          (progn
            (dim:annotate-axis-ms mspace datX (car center3d)   msFrontPt spanX spanZ sheetScale 'HORIZ 'BOTTOM blkHandle)
            (dim:annotate-axis-ms mspace datZ (caddr center3d) msFrontPt spanX spanZ sheetScale 'VERT  'LEFT   blkHandle)
            (dim:annotate-cylinders-ms mspace cylFront (car center3d) (caddr center3d) msFrontPt sheetScale blkHandle)
          )
          (progn
            (dim:annotate-axis-ms mspace (list (car datX) (last datX)) (car center3d) msFrontPt spanX spanZ sheetScale 'HORIZ 'TOP blkHandle)
            (dim:annotate-cylinders-ms mspace cylFront (car center3d) (caddr center3d) msFrontPt sheetScale blkHandle)
          )
        )
      )
      (setq *A2D-CUR-DIM-VIEWID* "TOP")
      (if (member "TOP" enabledViews)
        (if (= projAngle 3)
          (progn
            (dim:annotate-axis-ms mspace datY (cadr center3d) msTopPt spanX spanY sheetScale 'VERT 'LEFT blkHandle)
            (dim:annotate-cylinders-ms mspace cylTop (car center3d) (cadr center3d) msTopPt sheetScale blkHandle)
          )
          (progn
            (dim:annotate-axis-ms mspace datX (car center3d) msTopPt spanX spanY sheetScale 'HORIZ 'BOTTOM blkHandle)
            (dim:annotate-axis-ms mspace datY (cadr center3d) msTopPt spanX spanY sheetScale 'VERT  'RIGHT  blkHandle)
            (dim:annotate-cylinders-ms mspace cylTop (car center3d) (cadr center3d) msTopPt sheetScale blkHandle)
          )
        )
      )
      (setq *A2D-CUR-DIM-VIEWID* "RIGHT")
      (if (member "RIGHT" enabledViews)
        (if (= projAngle 3)
          (dim:annotate-axis-ms mspace (list (car datY) (last datY)) (cadr center3d) msRightPt spanY spanZ sheetScale 'HORIZ 'BOTTOM blkHandle)
          (dim:annotate-axis-ms mspace datZ (caddr center3d) msRightPt spanY spanZ sheetScale 'VERT 'LEFT blkHandle)
        )
      )
      (setq *A2D-CUR-DIM-VIEWID* nil)

      ;; Optional Section & Detail scope auto-dimensions in 1:1 Model Space
      (if (member "SECTION" (mapcar 'strcase (a2d:pipe-split (a2d:cfg 'dim-scopes))))
        (foreach entry (reverse *A2D-AUX-1TO1-MAP*)
          (if (= (nth 1 entry) 'SECTION)
            (progn
              (setq secSpec  (nth 2 entry)
                    secScale (nth 3 entry)
                    dims1to1 (nth 5 entry)
                    msSecPt  (cdr (assoc (nth 0 entry) secPosMap))
                    ax       (cdr (assoc 'axis secSpec))
                    secBas   (math:view-basis (car (sec:resolve-plane secSpec center3d))))
              (if msSecPt
                (dim:annotate-projected-view-ms mspace features center3d msSecPt
                  (if dims1to1 (car dims1to1) spanX) (if dims1to1 (cadr dims1to1) spanZ)
                  (car secBas) (cadr secBas) secScale blkHandle
                  (strcat "SEC_" (cdr (assoc 'label secSpec))))
              )
            )
          )
        )
      )
    )
  )

  ;; 5a. Draw 1:1 Model Space Attributed Section Flag Symbols & 45-deg Stepped Detail Callouts
  (setq sCodeNum 1)
  (foreach entry (reverse *A2D-AUX-1TO1-MAP*)
    (setq id   (nth 0 entry)
          kind (nth 1 entry))
    (cond
      ((= kind 'SECTION)
        (setq secSpec    (nth 2 entry)
              ax         (cdr (assoc 'axis secSpec))
              secCodeStr (strcat "S" (if (< sCodeNum 10) (strcat "0" (itoa sCodeNum)) (itoa sCodeNum)))
              sCodeNum   (1+ sCodeNum)
              secSpec    (subst (cons 'label secCodeStr) (assoc 'label secSpec) secSpec))
        (if (or (= ax 'X) (= ax 'Z))
          (if (member "FRONT" enabledViews)
            (draft:draw-cut-line-ms mspace msFrontPt spanX spanZ secSpec center3d sheetScale blkHandle "FRONT")
          )
          (if (member "TOP" enabledViews)
            (draft:draw-cut-line-ms mspace msTopPt spanX spanY secSpec center3d sheetScale blkHandle "TOP")
          )
        )
      )
      ((= kind 'DETAIL)
        (setq detSpec (nth 2 entry)
              detMeta (cdr (assoc id detMetaMap))
              detView (strcase (if (cdr (assoc 'view-id detSpec)) (cdr (assoc 'view-id detSpec)) "FRONT"))
              parentMsPt (cond ((= detView "TOP")   msTopPt)
                               ((= detView "RIGHT") msRightPt)
                               (T                   msFrontPt)))
        (if (and detMeta (member detView enabledViews))
          (progn
            (setq bX (list (+ (car parentMsPt)
                              (- (cdr (assoc 'u detSpec))
                                 (if (= detView "RIGHT") (cadr center3d) (car center3d))))
                           (+ (cadr parentMsPt)
                              (- (cdr (assoc 'v detSpec))
                                 (if (= detView "TOP") (cadr center3d) (caddr center3d)))))
                  detCodeStr (if (cdr (assoc 'code detMeta)) (cdr (assoc 'code detMeta)) (cdr (assoc 'label detSpec))))
            (setq bY (sym:place-detail-callout-block doc mspace bX
                       (cdr (assoc 'ms-hw detMeta)) (cdr (assoc 'ms-hh detMeta))
                       (cdr (assoc 'shape detMeta)) detCodeStr
                       (/ 1.0 (max 1e-6 sheetScale)) blkHandle nil))
            (if bY (a2d:tag-anno-view bY blkHandle detView))
          )
        )
      )
    )
  )

  ;; 5b. Automated Leaders Seam (Phase 4)
  (if (and (= (a2d:cfg 'enable-leaders) 1) (fboundp 'lead:run-on-job))
    (lead:run-on-job doc mspace blkHandle features center3d msFrontPt msTopPt msRightPt
                     spanX spanY spanZ sheetScale projAngle)
  )

  ;; 6. Create Viewport-Based 2D Layouts (<Base>_2D + <Base>_2D_2...) when enabled
  (setq vpCreated nil)
  (if (= (a2d:cfg 'enable-2d-sheets) 1)
    (progn
      (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
      (setq layVpName (strcat baseName sfx)
            layVpObj  (sheet:create-layout doc layVpName blkHandle)
            layVpBlk  (vla-get-Block layVpObj)
            vpCreated (list layVpName))

      (sheet:draw-iso-frame
        layVpBlk baseName
        (if (> total2dSheets 1)
          (strcat "2D ENGINEERING PROJECTION (1/" (itoa total2dSheets) ")")
          "2D ENGINEERING PROJECTION")
        scaleStr shapeStats (length features) (length sections) (length details)
        (car sheetFills))
      (command "_.PSPACE")
      (command "_.ZOOM" "_Extents")

      ;; Create individual borderless Paper Space Viewports for enabled Primary Views
      ;; (padded cleanly to enclose 1:1 Model Space titles, red section flags & detail callouts!)
      (if (= projAngle 3)
        (progn
          (if (member "FRONT" enabledViews)
            (a2d:create-padded-primary-mview layVpBlk msFrontPt frontPt fW fH 33.0 16.0 36.0 16.0 sheetScale)
          )
          (if (member "TOP" enabledViews)
            (a2d:create-padded-primary-mview layVpBlk msTopPt   topPt   tW tH 33.0 16.0 16.0 16.0 sheetScale)
          )
          (if (member "RIGHT" enabledViews)
            (a2d:create-padded-primary-mview layVpBlk msRightPt rightPt rW rH 10.0 10.0 28.0 10.0 sheetScale)
          )
        )
        (progn
          (if (member "FRONT" enabledViews)
            (a2d:create-padded-primary-mview layVpBlk msFrontPt frontPt fW fH 16.0 16.0 16.0 22.0 sheetScale)
          )
          (if (member "TOP" enabledViews)
            (a2d:create-padded-primary-mview layVpBlk msTopPt   topPt   tW tH 16.0 33.0 36.0 16.0 sheetScale)
          )
          (if (member "RIGHT" enabledViews)
            (a2d:create-padded-primary-mview layVpBlk msRightPt rightPt rW rH 33.0 10.0 16.0 10.0 sheetScale)
          )
        )
      )
      (if (member "ISO" enabledViews)
        (a2d:create-padded-primary-mview layVpBlk msIsoPt isoPt
          (* isoScale isoW) (* isoScale isoH) 8.0 8.0 16.0 8.0 isoScale)
      )

      ;; Compute sheet bounds & obstacles for collision-free section elevation alignment
      (setq ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo)
            tbx1 (- ix2 tbw) tby2 (+ iy1 tbh)
            bounds     (list (+ ix1 8.0) (+ iy1 8.0) (- ix2 8.0) (- iy2 8.0))
            tbObs      (list (- tbx1 8.0) iy1 (+ tbw 18.0) (+ tbh 16.0))
            primObs    (list (- primX0 4.0) (- primY0 4.0)
                             (+ (cdr (assoc 'totalW pBlk)) 12.0)
                             (+ (cdr (assoc 'totalH pBlk)) 12.0))
            s1FixedObs (list tbObs primObs)
            gap        (a2d:cfg 'pack-gap-mm))

      ;; Render Sheet 1 Auxiliary Viewports
      (if page1Items
        (progn
          (setq vpPage1Items
            (layout:align-packed-section-elevations
              page1Items s1FixedObs bounds gap labelH (cadr frontPt) sheetScale))
          (a2d:render-vp-packed-items
            layVpBlk layVpBlk layVpName
            vpPage1Items labelH
            frontPt topPt rightPt fW fH tW tH
            center3d sheetScale spanX spanY spanZ
            secPosMap detMetaMap 1)
        )
      )
      (command "_.ZOOM" "_Extents")

      ;; Render Continuation Viewport Layouts (<Base>_2D_2, <Base>_2D_3, ...)
      (setq pageIdx 2)
      (foreach pageItems extraPages
        (setq contVpName (strcat baseName sfx "_" (itoa pageIdx))
              pageFill   (nth (1- pageIdx) sheetFills))
        (princ (strcat "\n      -> Creating viewport continuation layout [" contVpName
                       "] (Fill " (rtos (* 100.0 pageFill) 2 1) "%)..."))
        (setq contVpObj (sheet:create-layout doc contVpName blkHandle)
              contVpBlk (vla-get-Block contVpObj)
              vpCreated (append vpCreated (list contVpName)))
        (sheet:draw-iso-frame
          contVpBlk baseName
          (strcat "2D SECTIONS & DETAILS (" (itoa pageIdx) "/" (itoa total2dSheets) ")")
          "AS NOTED" shapeStats (length features) (length sections) (length details)
          pageFill)
        (command "_.PSPACE")
        (command "_.ZOOM" "_Extents")

        (setq vpPageItems
          (layout:align-packed-section-elevations
            pageItems (list tbObs) bounds gap labelH nil sheetScale))
        (a2d:render-vp-packed-items
          layVpBlk contVpBlk contVpName
          vpPageItems labelH
          frontPt topPt rightPt fW fH tW tH
          center3d sheetScale spanX spanY spanZ
          secPosMap detMetaMap pageIdx)
        (command "_.ZOOM" "_Extents")
        (setq pageIdx (1+ pageIdx))
      )
    )
  )

  ;; Keep A2D-VPFRAME layer OFF so Model Space frames and Paper Space viewport borders stay invisible
  (draft:hide-vpframe-layer doc)
  vpCreated
)

;; Standalone Toolset Command: C:A2D-SHEET
;; Packs all existing 1:1 Model Space views (including manually added A2D-SECT / A2D-DET views)
;; onto fresh Paper Space layouts using the active CSV Paper Size & Scale settings!
(defun c:A2D-SHEET ( / *error* doc mspace oldCmd oldOs oldLay
                       fr frames ownerHandle rawName blkObj baseName sfx
                       primFront primTop primRight primIso auxFrames
                       sw sh ml mo tbw tbh projAngle fixedSc sc
                       ix1 iy1 ix2 iy2 tbx1 tby2 bounds tbObs gap labelH
                       layObj layBlk created placedBoxes auxBoxes boxList
                       meta vId vw vh psW psH saRes placed unplaced pageIdx
                       curLay curBlk item payload fItem msC shapeStats)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-SHEET Error]: " msg))
    )
    (princ)
  )

  (setq fr (a2d:pick-view-frame "\n[A2D-SHEET] Click any 1:1 Model Space view of the assembly (or Enter for all): "))
  (setq ownerHandle (if fr (cdr (assoc 'owner (nth 1 fr))) nil))
  (setq frames (a2d:collect-view-frames ownerHandle))
  (if (null frames)
    (princ "\n[A2D-SHEET] No 1:1 Auto2DProjector views found in Model Space.")
    (progn
      (if (null ownerHandle) (setq ownerHandle (cdr (assoc 'owner (nth 1 (car frames))))))
      (setq rawName (if (and (not (wcmatch ownerHandle "GRP_*")) (handent ownerHandle))
                      (vla-get-EffectiveName (vlax-ename->vla-object (handent ownerHandle)))
                      (vl-filename-base (getvar "DWGNAME"))))
      (if (or (null rawName) (= rawName "")) (setq rawName "A2D_SHEET"))

      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (draft:ensure-layers doc)
      (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))

      (setq sfx (a2d:cfg 'sheet-2d-suffix))
      (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))
      (setq baseName (sheet:resolve-unique-base doc rawName ownerHandle nil))
      (sheet:cleanup-old-continuations doc baseName ownerHandle)

      (setq sw (a2d:cfg 'sheet-w) sh (a2d:cfg 'sheet-h)
            ml (a2d:cfg 'margin-left) mo (a2d:cfg 'margin-other)
            tbw (a2d:cfg 'tb-w) tbh (a2d:cfg 'tb-h)
            ix1 ml iy1 mo ix2 (- sw mo) iy2 (- sh mo)
            tbx1 (- ix2 tbw) tby2 (+ iy1 tbh)
            bounds (list (+ ix1 8.0) (+ iy1 8.0) (- ix2 8.0) (- iy2 8.0))
            tbObs  (list (- tbx1 8.0) iy1 (+ tbw 18.0) (+ tbh 16.0))
            gap    (a2d:cfg 'pack-gap-mm)
            labelH 14.0
            sc     (cdr (assoc 'scale (nth 1 (car frames)))))
      (if (= (strcase (vl-princ-to-string (a2d:cfg 'scale-mode))) "FIXED")
        (setq sc (a2d:parse-scale-str (a2d:cfg 'fixed-scale)))
      )

      (setq boxList nil)
      (foreach fItem frames
        (setq meta (nth 1 fItem)
              vId  (cdr (assoc 'view-id meta))
              vw   (cdr (assoc 'view-w meta))
              vh   (cdr (assoc 'view-h meta))
              psW  (max 74.0 (+ (* sc vw) 38.0))
              psH  (max 60.0 (+ (* sc vh) 38.0 labelH)))
        (setq boxList (cons (list vId psW psH fItem) boxList))
      )
      (setq boxList (reverse boxList)
            shapeStats (list (cons 'elongation 1.0) (cons 'flatness 1.0) (cons 'entropy 0.0) (cons 'fill-density 0.75)))

      (setq unplaced boxList pageIdx 1 created nil)
      (while unplaced
        (setq saRes    (layout:sa-pack-sheet unplaced
                         (layout:sheet-free-rects bounds (list tbObs))
                         gap (* (- ix2 ix1) (- iy2 iy1)) bounds)
              placed   (car saRes)
              unplaced (cadr saRes))
        (if (null placed)
          (progn
            (setq item (car unplaced)
                  unplaced (cdr unplaced)
                  placed (list (list (car item) (nth 0 bounds) (+ (nth 1 bounds) 20.0)
                                     (min (- (nth 2 bounds) (nth 0 bounds)) (cadr item))
                                     (min (- (nth 3 bounds) (nth 1 bounds) 20.0) (caddr item))
                                     (cadddr item))))
          )
        )
        (setq placed (layout:relax-whitespace placed (list tbObs) bounds gap (a2d:cfg 'relax-iterations)))
        (setq curLay (if (= pageIdx 1) (strcat baseName sfx) (strcat baseName sfx "_" (itoa pageIdx)))
              layObj (sheet:create-layout doc curLay ownerHandle)
              curBlk (vla-get-Block layObj)
              created (append created (list curLay)))
        (sheet:draw-iso-frame curBlk baseName
          (strcat "2D SHEET (" (itoa pageIdx) ")")
          (math:scale-to-str sc) shapeStats (length frames) 0 0 0.75)
        (command "_.PSPACE")
        (command "_.ZOOM" "_Extents")

        (foreach item placed
          (setq fItem (nth 5 item)
                meta  (nth 1 fItem)
                msC   (cdr (assoc 'ms-center meta)))
          (a2d:create-padded-primary-mview curBlk msC
            (list (+ (nth 1 item) (* 0.5 (nth 3 item)))
                  (+ (nth 2 item) labelH (* 0.5 (- (nth 4 item) labelH))))
            (- (nth 3 item) 16.0) (- (nth 4 item) labelH 16.0)
            8.0 8.0 16.0 8.0
            (if (wcmatch (strcase (cdr (assoc 'view-id meta))) "DET_*")
              (cdr (assoc 'scale meta))
              sc))
        )
        (command "_.ZOOM" "_Extents")
        (setq pageIdx (1+ pageIdx))
      )
      (draft:hide-vpframe-layer doc)
      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
      (princ (strcat "\n[A2D-SHEET OK] Rebuilt " (itoa (length created)) " viewport sheet(s): " (car created)))
    )
  )
  (princ)
)

;; Standalone Toolset Command: C:A2D-3D
;; Rebuilds <Base>_3D presentation layout for selected 3D block(s)/solid(s).
(defun c:A2D-3D ( / *error* doc oldCmd oldOs oldLay ss i entVlaList decomp allTemp
                    featData features totalVol asmBB minP maxP center3d shapeStats
                    ownerHandle rawName baseName lay3dName lay3dObj lay3dBlk
                    sw sh ml mo tbh ux1 uy1 ux2 uy2 vpGap vpW vpH
                    heroDir rearDir top3dDir xrayDir vsPrim)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-3D Error]: " msg))
    )
    (princ)
  )

  (princ "\n[A2D-3D] Select 3D Block(s)/Solid(s) [Enter for all in Model Space]: ")
  (setq ss (ssget '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>"))))
  (if (null ss)
    (setq ss (ssget "_X" '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>"))))
  )
  (if (or (null ss) (= (sslength ss) 0))
    (princ "\n[A2D-3D] No 3D entities found in Model Space.")
    (progn
      (setq entVlaList nil i 0)
      (while (< i (sslength ss))
        (setq entVlaList (cons (vlax-ename->vla-object (ssname ss i)) entVlaList))
        (setq i (1+ i))
      )
      (setq entVlaList (reverse entVlaList))
      (setq ownerHandle (vla-get-Handle (car entVlaList))
            rawName     (if (= (vla-get-ObjectName (car entVlaList)) "AcDbBlockReference")
                          (vla-get-EffectiveName (car entVlaList))
                          (vl-filename-base (getvar "DWGNAME"))))
      (if (or (null rawName) (= rawName "")) (setq rawName "SOLIDS_3D"))

      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (draft:ensure-layers doc)
      (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))

      (setq decomp   (geom:clone-and-explode-input doc entVlaList (a2d:cfg 'max-explode-depth))
            allTemp  (car decomp)
            *A2D-TEMP-ENTS* allTemp
            featData (geom:extract-step-features allTemp)
            features (car featData)
            totalVol (cadr featData)
            asmBB    (geom:group-bbox allTemp))
      (foreach obj allTemp (util:safe-delete obj))
      (setq *A2D-TEMP-ENTS* nil)

      (if asmBB
        (progn
          (setq minP (car asmBB) maxP (cadr asmBB)
                center3d (v* (v+ minP maxP) 0.5)
                shapeStats (algo:analyze-shape features totalVol minP maxP)
                baseName (sheet:resolve-unique-base doc rawName ownerHandle nil)
                lay3dName (strcat baseName "_3D")
                lay3dObj  (sheet:create-layout doc lay3dName ownerHandle)
                lay3dBlk  (vla-get-Block lay3dObj)
                sw (a2d:cfg 'sheet-w) sh (a2d:cfg 'sheet-h)
                ml (a2d:cfg 'margin-left) mo (a2d:cfg 'margin-other)
                tbh (a2d:cfg 'tb-h)
                vsPrim (a2d:cfg 'vs-3d-primary))
          (sheet:draw-iso-frame lay3dBlk baseName "3D PRESENTATION VIEWS" "AUTO FIT"
            shapeStats (length features) 0 0 0.84)
          (command "_.PSPACE")
          (command "_.ZOOM" "_Extents")

          (setq heroDir  (algo:pca-hero-vdir shapeStats)
                rearDir  (vnorm (list (- (car heroDir)) (- (cadr heroDir)) (caddr heroDir)))
                top3dDir (vnorm (list (* 0.55 (car heroDir)) (* 0.65 (cadr heroDir)) 1.35))
                xrayDir  (vnorm '(1.0 -1.35 0.72))
                ux1 (+ ml 10.0) uy1 (+ mo tbh 12.0)
                ux2 (- sw mo 10.0) uy2 (- sh mo 10.0)
                vpGap 16.0
                vpW (* 0.5 (- (- ux2 ux1) vpGap))
                vpH (* 0.5 (- (- uy2 uy1) vpGap)))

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
          (princ (strcat "\n[A2D-3D OK] Built 3D Presentation Layout [" lay3dName "]."))
        )
      )
      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
    )
  )
  (princ)
)

(princ)
