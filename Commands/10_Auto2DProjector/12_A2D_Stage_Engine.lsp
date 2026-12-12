;;; ============================================================================
;;; 12_A2D_Stage_Engine.lsp - Interactive 3D Staging Gizmos & Incremental Builder
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 6 - Interactive 3D Preview, Embedded Section Details & 1-Click Update
;;; Commands:
;;;   A2D-STAGE       (alias A2S)      - Import/link STEP & place 3D gizmos, or replace linked STEP in-place
;;;   A2D-STAGE-NEW   (alias A2S-NEW)  - Import & stage an additional live-linked STEP assembly
;;;   A2D-STEP-SYNC   (alias A2S-SYNC) - Zero-dialog 1-click reload of all linked STEP files from disk
;;;   A2D-RECOVER     (alias A2REC)    - Restore sysvars, locks & sweep any leaked temp build debris
;;;   A2D-BUILD       (alias A2B / A2D-UPDATE) - 1-click Smart Incremental Build / Update
;;;   A2D-REBUILD     (alias A2BR)   - 1-click Full Clean Regeneration (bypasses cache)
;;;   A2D-ADD-SEC     (alias A2SEC)  - Fast 1-click loop to add X/Y/Z/2Point/KDE section planes
;;;   A2D-ADD-DET     (alias A2DET)  - Fast 1-click loop to embed detail frames on section planes
;;;   A2D-FLIP-SEC    (alias A2FLIP) - Flip section plane (and embedded detail frames) 180 deg
;;;   A2D-ADD-VIEW    (alias A2VIEW) - Restore deleted elevation arrow or add custom angled view
;;;   A2D-CFG         (alias A2CFG)  - Create or reset editable Assembly Drawing Settings MText
;;;   A2D-R2L         (alias A2R2L)  - Add or replace editable RGB-to-Layer MText on staged assembly
;;;   A2D-SET-ORIGIN  (alias A2ORG)  - Re-anchor 3D assembly origin & shift 2D Canonical Grid in-place
;;;   A2D-CLEAR-STAGE (alias A2CLR)  - Remove 3D staging gizmos & MText cards cleanly
;;; ============================================================================

(vl-load-com)

(setq *A2D-STAGE-BLK-SEQ* 0)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: COLOR PALETTES, NUMBERING, TRANSPARENCY & 3D TRANSFORM MATH
;;; ----------------------------------------------------------------------------

(defun stage:view-color (viewKey / k)
  (setq k (strcase (vl-princ-to-string viewKey)))
  (cond
    ((= k "FRONT")  '(RGB 0 215 255))
    ((= k "TOP")    '(RGB 60 225 110))
    ((= k "RIGHT")  '(RGB 255 210 40))
    ((= k "LEFT")   '(RGB 255 140 35))
    ((= k "BACK")   '(RGB 95 160 255))
    ((= k "BOTTOM") '(RGB 125 235 175))
    ((= k "ISO")    '(RGB 230 105 255))
    (T              '(RGB 255 110 120))
  )
)

(defun stage:section-color (idx / pal n)
  (setq pal '((RGB 255 72 72)
              (RGB 40 218 125)
              (RGB 65 155 255)
              (RGB 255 188 32)
              (RGB 198 96 255)
              (RGB 0 228 228))
        n   (length pal))
  (nth (rem (max 0 (fix idx)) n) pal)
)

(defun stage:fmt-code (prefix num / s)
  (setq s (itoa (max 1 (fix num))))
  (if (< (strlen s) 2) (setq s (strcat "0" s)))
  (strcat (strcase prefix) s)
)

(defun stage:parse-code-num (codeStr / s)
  (if (and (stringp codeStr) (> (strlen codeStr) 1))
    (progn
      (setq s (substr codeStr 2))
      (if (> (atoi s) 0) (atoi s) 999)
    )
    999
  )
)

(defun stage:view-canonical-rank (viewKey / k)
  (setq k (strcase (vl-princ-to-string viewKey)))
  (cond
    ((= k "FRONT")  1)
    ((= k "TOP")    2)
    ((= k "RIGHT")  3)
    ((= k "LEFT")   4)
    ((= k "BACK")   5)
    ((= k "BOTTOM") 6)
    ((= k "ISO")    7)
    (T              20)
  )
)

(defun stage:view-default-vdir (viewKey / k)
  (setq k (strcase (vl-princ-to-string viewKey)))
  (cond
    ((= k "FRONT")  '(0.0 -1.0 0.0))
    ((= k "TOP")    '(0.0 0.0 1.0))
    ((= k "RIGHT")  '(1.0 0.0 0.0))
    ((= k "LEFT")   '(-1.0 0.0 0.0))
    ((= k "BACK")   '(0.0 1.0 0.0))
    ((= k "BOTTOM") '(0.0 0.0 -1.0))
    ((= k "ISO")    (vnorm '(1.0 -1.0 1.0)))
    (T              '(0.0 -1.0 0.0))
  )
)

(defun stage:unique-blk-name (prefix / stamp nm)
  (setq *A2D-STAGE-BLK-SEQ* (1+ *A2D-STAGE-BLK-SEQ*)
        stamp (itoa (fix (* 100000.0 (rem (getvar "TDUSRTIMER") 1.0))))
        nm    (strcat prefix "_" stamp "_" (itoa *A2D-STAGE-BLK-SEQ*)))
  (while (tblsearch "BLOCK" nm)
    (setq *A2D-STAGE-BLK-SEQ* (1+ *A2D-STAGE-BLK-SEQ*)
          nm (strcat prefix "_" stamp "_" (itoa *A2D-STAGE-BLK-SEQ*)))
  )
  nm
)

;; Set entity transparency (0..90%) safely via COM EntityTransparency with DXF 440 fallback
(defun stage:set-transparency (vlaObj pct / res en ed alpha val440)
  (if (util:live-vla-p vlaObj)
    (progn
      (setq pct (max 0 (min 90 (fix pct))))
      (setq res (vl-catch-all-apply 'vla-put-EntityTransparency (list vlaObj (itoa pct))))
      (if (vl-catch-all-error-p res)
        (progn
          (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list vlaObj)))
          (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
            (progn
              (setq alpha  (max 1 (min 254 (fix (* 255.0 (- 1.0 (/ (float pct) 100.0))))))
                    val440 (+ 33554432 alpha))
              (if (assoc 440 ed)
                (entmod (subst (cons 440 val440) (assoc 440 ed) ed))
                (entmod (append ed (list (cons 440 val440))))
              )
            )
          )
        )
      )
    )
  )
)

;; Rigid 4x4 transform mapping local block XYZ -> world (p0, xAx, yAx, zAx)
(defun stage:basis-to-world-tmatrix (p0 xAx yAx zAx)
  (vlax-tmatrix
    (list
      (list (float (car xAx))   (float (car yAx))   (float (car zAx))   (float (car p0)))
      (list (float (cadr xAx))  (float (cadr yAx))  (float (cadr zAx))  (float (cadr p0)))
      (list (float (caddr xAx)) (float (caddr yAx)) (float (caddr zAx)) (float (caddr p0)))
      (list 0.0 0.0 0.0 1.0)
    )
  )
)

;; Read exact live world center, orthonormal signed axes (effX effY effZ) & scales of any INSERT
(defun stage:read-blk-transform (blkObj / p0 ocsNorm rot sx sy sz ocsX ocsY blkX blkY blkZ effX effY effZ)
  (if (not (util:live-vla-p blkObj))
    nil
    (progn
      (setq p0      (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list blkObj)))
            ocsNorm (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list blkObj)))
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
      (setq ocsNorm (vnorm ocsNorm)
            ocsX    (vnorm (trans '(1.0 0.0 0.0) ocsNorm 0 T))
            ocsY    (vnorm (trans '(0.0 1.0 0.0) ocsNorm 0 T))
            blkX    (vnorm (v+ (v* ocsX (cos rot)) (v* ocsY (sin rot))))
            blkY    (vnorm (v+ (v* ocsX (- (sin rot))) (v* ocsY (cos rot))))
            blkZ    ocsNorm
            effX    (if (< sx 0.0) (v* blkX -1.0) blkX)
            effY    (if (< sy 0.0) (v* blkY -1.0) blkY)
            effZ    (if (< sz 0.0) (v* blkZ -1.0) blkZ))
      (list
        (cons 'p0   p0)
        (cons 'x-ax effX)
        (cons 'y-ax effY)
        (cons 'z-ax effZ)
        (cons 'sx   (max 1e-4 (abs sx)))
        (cons 'sy   (max 1e-4 (abs sy)))
        (cons 'sz   (max 1e-4 (abs sz)))
      )
    )
  )
)

;; Intersect active 3D viewport camera ray through pickPtUcs with plane (p0, zAx)
(defun stage:ray-hit-plane (pickPtUcs p0 zAx / rayPt camDir denom tVal rel)
  (setq rayPt  (trans pickPtUcs 1 0)
        camDir (vnorm (trans (getvar "VIEWDIR") 1 0 T))
        denom  (vdot camDir zAx))
  (if (> (abs denom) 0.04)
    (progn
      (setq tVal (/ (vdot (v- p0 rayPt) zAx) denom))
      (v+ rayPt (v* camDir tVal))
    )
    (progn
      (setq rel (v- rayPt p0))
      (v- rayPt (v* zAx (vdot rel zAx)))
    )
  )
)

;; Orthogonally project 3D point pt3d onto plane (p0, xAx, yAx, zAx)
;; Returns: (list projPt3d uOff vOff signedDist)
(defun stage:project-point-to-plane (pt3d p0 xAx yAx zAx / rel uOff vOff sDist projPt)
  (setq rel    (v- pt3d p0)
        uOff   (vdot rel xAx)
        vOff   (vdot rel yAx)
        sDist  (vdot rel zAx)
        projPt (v+ p0 (v+ (v* xAx uOff) (v* yAx vOff))))
  (list projPt uOff vOff sDist)
)

(defun stage:round-str (val dec)
  (rtos (float val) 2 dec)
)

(defun stage:vec-sig (v dec)
  (strcat (stage:round-str (car v) dec) ","
          (stage:round-str (cadr v) dec) ","
          (stage:round-str (caddr v) dec))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: GIZMO XRECORD METADATA ("A2D_STAGE_META")
;;; ----------------------------------------------------------------------------

(defun stage:set-meta (obj metaAlist / extDict extEnt xEnt)
  (if (and (util:live-vla-p obj) metaAlist)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_STAGE_META")
            (dictremove extEnt "A2D_STAGE_META")
          )
          (setq xEnt
            (entmakex
              (list
                '(0 . "XRECORD")
                '(100 . "AcDbXrecord")
                (cons 1  (if (cdr (assoc 'owner metaAlist))         (cdr (assoc 'owner metaAlist))         ""))
                (cons 2  (if (cdr (assoc 'kind metaAlist))          (cdr (assoc 'kind metaAlist))          ""))
                (cons 3  (if (cdr (assoc 'code metaAlist))          (cdr (assoc 'code metaAlist))          ""))
                (cons 4  (if (cdr (assoc 'view-key metaAlist))      (cdr (assoc 'view-key metaAlist))      ""))
                (cons 5  (if (cdr (assoc 'parent-handle metaAlist)) (cdr (assoc 'parent-handle metaAlist)) ""))
                (cons 6  (if (cdr (assoc 'raw-name metaAlist))      (cdr (assoc 'raw-name metaAlist))      ""))
                (cons 7  (if (cdr (assoc 'members-csv metaAlist))   (cdr (assoc 'members-csv metaAlist))   ""))
                (cons 40 (float (if (cdr (assoc 'base-hw metaAlist)) (cdr (assoc 'base-hw metaAlist)) 100.0)))
                (cons 41 (float (if (cdr (assoc 'base-hh metaAlist)) (cdr (assoc 'base-hh metaAlist)) 100.0)))
                (cons 42 (float (if (cdr (assoc 'mag metaAlist))     (cdr (assoc 'mag metaAlist))     3.0)))
                (cons 70 (fix   (if (cdr (assoc 'color-idx metaAlist)) (cdr (assoc 'color-idx metaAlist)) 0)))
                (cons 10 (if (cdr (assoc 'anchor-3d metaAlist))     (cdr (assoc 'anchor-3d metaAlist))     '(0.0 0.0 0.0)))
                (cons 11 (if (cdr (assoc 'aux-vec metaAlist))       (cdr (assoc 'aux-vec metaAlist))       '(0.0 -1.0 0.0)))
              )
            )
          )
          (if xEnt (dictadd extEnt "A2D_STAGE_META" xEnt))
        )
      )
    )
  )
)

(defun stage:read-meta (entOrVla / vlaObj hasDict extDict extEnt rec)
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
                       (setq rec (dictsearch extEnt "A2D_STAGE_META")))
                (list
                  (cons 'owner         (cdr (assoc 1 rec)))
                  (cons 'kind          (cdr (assoc 2 rec)))
                  (cons 'code          (cdr (assoc 3 rec)))
                  (cons 'view-key      (cdr (assoc 4 rec)))
                  (cons 'parent-handle (cdr (assoc 5 rec)))
                  (cons 'raw-name      (cdr (assoc 6 rec)))
                  (cons 'members-csv   (cdr (assoc 7 rec)))
                  (cons 'base-hw       (cdr (assoc 40 rec)))
                  (cons 'base-hh       (cdr (assoc 41 rec)))
                  (cons 'mag           (cdr (assoc 42 rec)))
                  (cons 'color-idx     (cdr (assoc 70 rec)))
                  (cons 'anchor-3d     (cdr (assoc 10 rec)))
                  (cons 'aux-vec       (cdr (assoc 11 rec)))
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

(defun stage:meta-set (meta key val / pair)
  (if (setq pair (assoc key meta))
    (subst (cons key val) pair meta)
    (cons (cons key val) meta)
  )
)

;; Collect all live 3D staging gizmos on A2D-STAGE, optionally filtered by owner & kind.
;; Each item: (list (cons 'obj vlaObj) (cons 'handle h) (cons 'meta meta) (cons 'xform xf))
(defun stage:collect-gizmos (ownerFilterOrNil kindFilterOrNil /
                             stageLay ss i ent vlaObj meta xf h res)
  (setq stageLay (a2d:layer-name "STAGE")
        ss       (ssget "_X" (list '(0 . "INSERT") '(410 . "Model") (cons 8 stageLay)))
        res      nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (util:live-vla-p vlaObj)
          (progn
            (setq meta (stage:read-meta vlaObj))
            (if (and meta
                     (or (null ownerFilterOrNil)
                         (= (cdr (assoc 'owner meta)) ownerFilterOrNil))
                     (or (null kindFilterOrNil)
                         (= (strcase (cdr (assoc 'kind meta))) (strcase kindFilterOrNil))))
              (progn
                (setq xf (stage:read-blk-transform vlaObj)
                      h  (vla-get-Handle vlaObj))
                (setq res (cons (list (cons 'obj vlaObj)
                                      (cons 'handle h)
                                      (cons 'meta meta)
                                      (cons 'xform xf))
                                res))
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

;; Compute full 3D stage bounding box (3D assembly minP..maxP union all live staging gizmos
;; on A2D-STAGE for ownerHandle, excluding MText cards). Returns (list stageMinP stageMaxP).
(defun stage:get-stage-bbox (ownerHandle asmMinP asmMaxP /
                             gizmos g obj bb p1 p2 minX minY minZ maxX maxY maxZ)
  (setq minX   (float (car asmMinP))
        minY   (float (cadr asmMinP))
        minZ   (float (caddr asmMinP))
        maxX   (float (car asmMaxP))
        maxY   (float (cadr asmMaxP))
        maxZ   (float (caddr asmMaxP))
        gizmos (stage:collect-gizmos ownerHandle nil))
  (foreach g gizmos
    (setq obj (cdr (assoc 'obj g))
          bb  (if (and (util:live-vla-p obj) (fboundp 'geom:get-bbox)) (geom:get-bbox obj) nil))
    (if (and bb (listp (car bb)) (listp (cadr bb)))
      (progn
        (setq p1 (car bb) p2 (cadr bb))
        (if (< (car p1)   minX) (setq minX (float (car p1))))
        (if (< (cadr p1)  minY) (setq minY (float (cadr p1))))
        (if (< (caddr p1) minZ) (setq minZ (float (caddr p1))))
        (if (> (car p2)   maxX) (setq maxX (float (car p2))))
        (if (> (cadr p2)  maxY) (setq maxY (float (cadr p2))))
        (if (> (caddr p2) maxZ) (setq maxZ (float (caddr p2))))
      )
    )
  )
  (list (list minX minY minZ) (list maxX maxY maxZ))
)

;; Resolve live 3D source entity list from ownerHandle & stored membersCsv
(defun stage:resolve-assembly-ents (ownerHandle membersCsv / parts h en obj res)
  (setq res nil)
  (if (and membersCsv (/= membersCsv ""))
    (progn
      (setq parts (a2d:split-delim membersCsv ","))
      (foreach h parts
        (if (and h (/= h "") (setq en (handent h)))
          (progn
            (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
            (if (util:live-vla-p obj) (setq res (cons obj res)))
          )
        )
      )
      (setq res (reverse res))
    )
  )
  (if (and (null res) ownerHandle (not (wcmatch ownerHandle "GRP_*")) (setq en (handent ownerHandle)))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
      (if (util:live-vla-p obj) (setq res (list obj)))
    )
  )
  res
)

(defun stage:handles-csv (vlaList / out obj)
  (setq out "")
  (foreach obj vlaList
    (if (util:live-vla-p obj)
      (setq out (if (= out "") (vla-get-Handle obj) (strcat out "," (vla-get-Handle obj))))
    )
  )
  out
)

;; Swap an INSERT's block definition name via DXF entmod (preserves EXACT handle & 3D transform!)
(defun stage:swap-blk-def (blkObj newDefName / en ed)
  (if (and (util:live-vla-p blkObj) newDefName (tblsearch "BLOCK" newDefName))
    (progn
      (setq en (vlax-vla-object->ename blkObj)
            ed (entget en))
      (if ed
        (progn
          (entmod (subst (cons 2 newDefName) (assoc 2 ed) ed))
          (entupd en)
          T
        )
        nil
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2B: LIVE-LINKED STEP / 3D CAD IMPORT & IN-PLACE REPLACEMENT ENGINE
;;; ----------------------------------------------------------------------------

;; Read A2D_STEP_LINK XRecord from a BlockReference ownerHandle (uses .NET if loaded,
;; with pure-DXF fallback so metadata stays readable in every session).
;; Returns alist: ((path . ...) (filename . ...) (top-blk . ...) (synced . ...) (rev-stamp . ...) (mtime . ...)) or nil
(defun stage:read-step-link (ownerHandle / netRes en vlaObj hasDict extDict extEnt rec pth)
  (if (and ownerHandle (= (type ownerHandle) 'STR) (> (strlen ownerHandle) 0)
           (not (wcmatch ownerHandle "GRP_*")))
    (cond
      ((and (fboundp 'CadSetup:StepReadLink)
            (setq netRes (vl-catch-all-apply 'CadSetup:StepReadLink (list ownerHandle)))
            (not (vl-catch-all-error-p netRes))
            (listp netRes)
            (>= (length netRes) 6))
        (list (cons 'path      (nth 0 netRes))
              (cons 'filename  (nth 1 netRes))
              (cons 'top-blk   (nth 2 netRes))
              (cons 'synced    (nth 3 netRes))
              (cons 'rev-stamp (nth 4 netRes))
              (cons 'mtime     (nth 5 netRes)))
      )
      ((setq en (handent ownerHandle))
        (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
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
                             (setq rec (dictsearch extEnt "A2D_STEP_LINK"))
                             (setq pth (cdr (assoc 1 rec)))
                             (> (strlen pth) 0))
                      (list (cons 'path      pth)
                            (cons 'filename  (if (cdr (assoc 2 rec)) (cdr (assoc 2 rec)) (vl-filename-base pth)))
                            (cons 'top-blk   (if (cdr (assoc 3 rec)) (cdr (assoc 3 rec)) ""))
                            (cons 'synced    (if (cdr (assoc 4 rec)) (cdr (assoc 4 rec)) ""))
                            (cons 'rev-stamp (if (cdr (assoc 5 rec)) (cdr (assoc 5 rec)) ""))
                            (cons 'mtime     (if (cdr (assoc 6 rec)) (cdr (assoc 6 rec)) "")))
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
      (T nil)
    )
    nil
  )
)

;; Format read-only STEP_LINK display line for CFG MText card & command line
(defun stage:step-link-label (ownerHandle / info fn sy)
  (setq info (stage:read-step-link ownerHandle))
  (if info
    (progn
      (setq fn (cdr (assoc 'filename info))
            sy (cdr (assoc 'synced info)))
      (strcat (if (and fn (/= fn "")) fn (cdr (assoc 'path info)))
              (if (and sy (/= sy "")) (strcat "  |  Synced: " sy) "")
              "  (update via A2S / A2S-SYNC)")
    )
    nil
  )
)

;; Collect unique staged assemblies from live gizmos on A2D-STAGE.
;; Returns list of: (list ownerHandle rawName membersCsv meta)
(defun stage:collect-staged-owners ( / gizmos owners g meta own)
  (setq gizmos (stage:collect-gizmos nil nil)
        owners nil)
  (foreach g gizmos
    (setq meta (cdr (assoc 'meta g))
          own  (cdr (assoc 'owner meta)))
    (if (and own (/= own "") (not (assoc own owners)))
      (setq owners (cons (list own
                               (if (cdr (assoc 'raw-name meta)) (cdr (assoc 'raw-name meta)) "")
                               (if (cdr (assoc 'members-csv meta)) (cdr (assoc 'members-csv meta)) "")
                               meta)
                         owners))
    )
  )
  (reverse owners)
)

;; Open native Windows/AutoCAD STEP & 3D CAD file picker (with format dropdown via .NET,
;; falling back gracefully to getfiled if .NET is not yet loaded).
(defun stage:pick-step-file (title defaultPathOrDir / res defArg)
  (setq defArg (if (and defaultPathOrDir (= (type defaultPathOrDir) 'STR)) defaultPathOrDir ""))
  (if (fboundp 'CadSetup:StepPickFile)
    (progn
      (setq res (vl-catch-all-apply 'CadSetup:StepPickFile (list title defArg)))
      (cond
        ((vl-catch-all-error-p res)
          (princ (strcat "\n[A2S-STEP WARN] File dialog error (" (vl-catch-all-error-message res) "); falling back to getfiled."))
          (getfiled title defArg "stp;step;iges;igs;sat;sldprt;sldasm;ipt;iam" 0)
        )
        ((and (listp res) (= (type (car res)) 'STR) (> (strlen (car res)) 0))
          (car res)
        )
        ((and (= (type res) 'STR) (> (strlen res) 0))
          res
        )
        (T nil)
      )
    )
    (getfiled title defArg "stp;step;iges;igs;sat;sldprt;sldasm;ipt;iam" 0)
  )
)

;; Rename all Paper Space layout tabs owned by ownerHandle from <oldBase>* to <newBase>*
;; in-place, preserving every manual annotation, titleblock, and viewport on those tabs!
(defun stage:rename-owner-layouts (doc ownerHandle oldRawName newRawName /
                                   oldBase newBase oldBaseU sfx layouts layObj layName layNameU
                                   own suffix targetName candidate idx renamedCount)
  (setq oldBase      (util:sanitize-name oldRawName)
        newBase      (util:sanitize-name newRawName)
        oldBaseU     (strcase oldBase)
        sfx          (a2d:cfg 'sheet-2d-suffix)
        renamedCount 0)
  (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))
  (if (and oldBase newBase (/= oldBaseU (strcase newBase)))
    (progn
      (setq layouts (vla-get-Layouts doc))
      (vlax-for layObj layouts
        (setq layName (vla-get-Name layObj))
        (if (/= (strcase layName) "MODEL")
          (progn
            (setq own (sheet:get-layout-owner layObj))
            (if (and own (= own ownerHandle))
              (progn
                (setq layNameU (strcase layName)
                      suffix   nil)
                (cond
                  ;; Exact prefix match on sanitized oldBase (covers _2D, _2D_2.._20, _3D, _2D_VP)
                  ((and (>= (strlen layName) (strlen oldBase))
                        (= (substr layNameU 1 (strlen oldBase)) oldBaseU))
                    (setq suffix (substr layName (1+ (strlen oldBase))))
                  )
                  ;; Fallback suffix match for continuation/standard tabs if oldBase had numeric suffix
                  ((wcmatch layNameU "*_3D")    (setq suffix "_3D"))
                  ((wcmatch layNameU "*_2D_VP") (setq suffix "_2D_VP"))
                  ((wcmatch layNameU (strcat "*" (strcase sfx) "_#"))
                    (setq suffix (substr layName (- (strlen layName) (+ (strlen sfx) 1))))
                  )
                  ((wcmatch layNameU (strcat "*" (strcase sfx) "_##"))
                    (setq suffix (substr layName (- (strlen layName) (+ (strlen sfx) 2))))
                  )
                  ((wcmatch layNameU (strcat "*" (strcase sfx)))
                    (setq suffix sfx)
                  )
                )
                (if (and suffix (/= suffix ""))
                  (progn
                    (setq targetName (strcat newBase suffix)
                          candidate  targetName
                          idx        2)
                    (if (/= (strcase candidate) layNameU)
                      (progn
                        (while (and (sheet:find-layout candidate)
                                    (/= (strcase candidate) layNameU))
                          (setq candidate (strcat newBase "_" (itoa idx) suffix)
                                idx       (1+ idx))
                        )
                        (if (not (vl-catch-all-error-p
                                   (vl-catch-all-apply 'vla-put-Name (list layObj candidate))))
                          (setq renamedCount (1+ renamedCount))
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
  renamedCount
)

;; Update assembly raw-name across ALL gizmos, CFG MText, R2L MText, and owned layout tabs.
(defun stage:rename-assembly-everywhere (doc ownerHandle oldRawName newRawName /
                                         gizmos g obj meta tabCnt)
  (setq gizmos (stage:collect-gizmos ownerHandle nil))
  (foreach g gizmos
    (setq obj  (cdr (assoc 'obj g))
          meta (cdr (assoc 'meta g)))
    (if (and (util:live-vla-p obj) meta)
      (stage:set-meta obj (stage:meta-set meta 'raw-name newRawName))
    )
  )
  (if (fboundp 'a2d:cfg-refresh-step-link)
    (a2d:cfg-refresh-step-link ownerHandle newRawName)
  )
  (if (fboundp 'a2d:r2l-update-owner-name)
    (a2d:r2l-update-owner-name ownerHandle newRawName)
  )
  (setq tabCnt (stage:rename-owner-layouts doc ownerHandle oldRawName newRawName))
  tabCnt
)

;; Replace a staged BlockReference's geometry in-place from a STEP / 3D CAD file,
;; redefining matching top-level & nested blocks drawing-wide while preserving exact
;; handle, 3D transform, gizmos, CFG MText, and R2L MText.
(defun stage:replace-staged-step (doc ownerHandle oldRawName filePath manageUndoP /
                                  en ed res status newHandle newRawName fileName syncedStr
                                  revStamp nestedCnt renamedTabs blkObj unmappedRgbs)
  (cond
    ((not (fboundp 'CadSetup:StepImportOrReplace))
      (princ "\n[A2S-STEP ERR] DotNet_StepLink is not loaded. Run DNB (DOTNET-BUILD) or reload Autorun.lsp.")
      nil
    )
    ((or (null ownerHandle) (wcmatch ownerHandle "GRP_*")
         (null (setq en (handent ownerHandle)))
         (null (setq ed (entget en)))
         (/= (cdr (assoc 0 ed)) "INSERT"))
      (princ (strcat "\n[A2S-STEP WARN] Staged assembly [" oldRawName
                     "] is not a BlockReference and cannot be replaced in-place. Use A2S-NEW to import a STEP block."))
      nil
    )
    (T
      (if manageUndoP (a2d:undo-start doc))
      (setq res (vl-catch-all-apply 'CadSetup:StepImportOrReplace (list filePath ownerHandle nil)))
      (if (or (vl-catch-all-error-p res) (not (listp res)) (/= (car res) "OK"))
        (progn
          (if manageUndoP (a2d:undo-end doc))
          (princ (strcat "\n[A2S-STEP ERR] "
                         (cond
                           ((vl-catch-all-error-p res) (vl-catch-all-error-message res))
                           ((and (listp res) (cadr res)) (vl-princ-to-string (cadr res)))
                           (T "Failed to import/replace STEP file."))))
          nil
        )
        (progn
          (setq newHandle   (nth 1 res)
                newRawName  (nth 2 res)
                fileName    (nth 3 res)
                syncedStr   (nth 4 res)
                revStamp    (nth 5 res)
                nestedCnt   (nth 6 res)
                renamedTabs 0)

          (if (/= (strcase (if oldRawName oldRawName "")) (strcase newRawName))
            (setq renamedTabs (stage:rename-assembly-everywhere doc ownerHandle oldRawName newRawName))
            (if (fboundp 'a2d:cfg-refresh-step-link)
              (a2d:cfg-refresh-step-link ownerHandle nil)
            )
          )

          (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))

          ;; Preserve/ensure A2D_STAGE_ORIGIN on replaced 3D block (geometry growth must not shift origin!)
          (setq blkObj (vl-catch-all-apply 'vlax-ename->vla-object (list (handent newHandle))))
          (if (util:live-vla-p blkObj)
            (progn
              (if (null (stage:read-3d-origin blkObj))
                (stage:stamp-assembly-origin ownerHandle (list blkObj) nil)
              )
              ;; Scan updated 3D block for new unmapped RGB colors (keeps existing R2L card untouched!)
              (if (fboundp 'a2d:r2l-scan-unmapped-rgbs)
                (setq unmappedRgbs (a2d:r2l-scan-unmapped-rgbs doc ownerHandle (list blkObj)))
              )
            )
          )

          (if manageUndoP (a2d:undo-end doc))

          (princ (strcat "\n[A2S-STEP OK] Replaced [" oldRawName
                         (if (/= (strcase (if oldRawName oldRawName "")) (strcase newRawName))
                           (strcat " -> " newRawName)
                           "")
                         "] from \"" fileName "\" (Synced: " syncedStr
                         (if (> nestedCnt 0) (strcat ", " (itoa nestedCnt) " nested block(s) redefined drawing-wide") "")
                         (if (> renamedTabs 0) (strcat ", " (itoa renamedTabs) " layout tab(s) renamed") "")
                         ")."))
          (if unmappedRgbs
            (princ (strcat "\n  [A2S-STEP NOTICE] " (itoa (length unmappedRgbs))
                           " new unmapped RGB color(s) detected: "
                           (if (fboundp '_R2L:JoinStrings) (_R2L:JoinStrings " | " unmappedRgbs) (car unmappedRgbs))
                           "  -> Run A2R2L to add them to the R2L table."))
          )
          (princ "\n  Gizmos, CFG & R2L cards preserved in-place -> Inspect 3D model and run A2B to update 2D views & sheets.")
          T
        )
      )
    )
  )
)

;; Interactive picker when multiple staged assemblies exist in the drawing.
;; Returns: matched owner record (list ownerHandle rawName membersCsv meta), 'NEW, or nil (cancelled).
(defun stage:pick-staged-assembly-or-new (stagedOwners /
                                          ssPick ent obj meta own hit done sel)
  ;; Honor PickFirst selection if user already selected a staged block or gizmo
  (setq hit nil
        ssPick (ssget "_I"))
  (if (and ssPick (= (sslength ssPick) 1))
    (progn
      (setq ent (ssname ssPick 0)
            obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (util:live-vla-p obj)
        (progn
          (setq meta (stage:read-meta obj)
                own  (if meta (cdr (assoc 'owner meta)) (vla-get-Handle obj)))
          (setq hit (assoc own stagedOwners))
        )
      )
    )
  )
  (if hit
    hit
    (progn
      (setq done nil)
      (while (null done)
        (initget "New")
        (setq sel (entsel (strcat "\n[A2D-STAGE] " (itoa (length stagedOwners))
                                  " staged assemblies found. Pick assembly (or gizmo) to replace STEP [New]: ")))
        (cond
          ((null sel)
            (setq hit nil done T)
          )
          ((= sel "New")
            (setq hit 'NEW done T)
          )
          ((listp sel)
            (setq ent (car sel)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq meta (stage:read-meta obj)
                      own  (if meta (cdr (assoc 'owner meta)) (vla-get-Handle obj))
                      hit  (assoc own stagedOwners))
                (if hit
                  (setq done T)
                  (princ "\n  Picked object is not part of a staged assembly. Pick a staged 3D block, gizmo, or type New.")
                )
              )
            )
          )
        )
      )
      hit
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2C: 3D ORIGIN GUARD, FULL-TRANSFORM RESTORE & SMART CO-MOVE
;;; ----------------------------------------------------------------------------

;; Write "A2D_STAGE_ORIGIN" XRecord directly onto a staged 3D source entity, recording its
;; exact original full transform (InsertionPoint, Normal, Rotation, X/Y/Z Scale for INSERT;
;; bbox center for loose solids/surfaces) plus assembly anchor-3d.
(defun stage:write-3d-origin (obj ownerHandle anchor3d /
                              isIns entKind h insPt norm rot sx sy sz bb anc extDict extEnt xEnt)
  (if (and (util:live-vla-p obj) ownerHandle (/= ownerHandle ""))
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq isIns   (= (vla-get-ObjectName obj) "AcDbBlockReference")
                entKind (if isIns "INSERT" "SOLID")
                h       (vla-get-Handle obj)
                norm    '(0.0 0.0 1.0)
                rot     0.0
                sx      1.0
                sy      1.0
                sz      1.0)
          (if isIns
            (progn
              (setq insPt (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list obj)))
                    norm  (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list obj)))
                    rot   (vl-catch-all-apply 'vla-get-Rotation (list obj))
                    sx    (vl-catch-all-apply 'vla-get-XScaleFactor (list obj))
                    sy    (vl-catch-all-apply 'vla-get-YScaleFactor (list obj))
                    sz    (vl-catch-all-apply 'vla-get-ZScaleFactor (list obj)))
              (if (null insPt) (setq insPt '(0.0 0.0 0.0)))
              (if (null norm)  (setq norm  '(0.0 0.0 1.0)))
              (if (not (numberp rot)) (setq rot 0.0))
              (if (not (numberp sx))  (setq sx 1.0))
              (if (not (numberp sy))  (setq sy 1.0))
              (if (not (numberp sz))  (setq sz 1.0))
            )
            (progn
              (setq bb    (if (fboundp 'geom:get-bbox) (geom:get-bbox obj) nil)
                    insPt (if (and bb (listp (car bb)) (listp (cadr bb)))
                            (v* (v+ (car bb) (cadr bb)) 0.5)
                            '(0.0 0.0 0.0)))
            )
          )
          (setq anc (if (and anchor3d (listp anchor3d)) anchor3d insPt))
          (setq extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_STAGE_ORIGIN")
            (dictremove extEnt "A2D_STAGE_ORIGIN")
          )
          (setq xEnt
            (entmakex
              (list
                '(0 . "XRECORD")
                '(100 . "AcDbXrecord")
                (cons 1  ownerHandle)
                (cons 2  h)
                (cons 3  entKind)
                (cons 10 (list (float (car insPt)) (float (cadr insPt)) (float (caddr insPt))))
                (cons 11 (list (float (car norm))  (float (cadr norm))  (float (caddr norm))))
                (cons 12 (list (float (car anc))   (float (cadr anc))   (float (caddr anc))))
                (cons 40 (float rot))
                (cons 41 (float sx))
                (cons 42 (float sy))
                (cons 43 (float sz))
              )
            )
          )
          (if xEnt (dictadd extEnt "A2D_STAGE_ORIGIN" xEnt))
        )
      )
    )
  )
)

;; Read "A2D_STAGE_ORIGIN" XRecord from a 3D entity (ENAME or VLA-OBJECT).
(defun stage:read-3d-origin (entOrVla / vlaObj hasDict extDict extEnt rec)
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
                       (setq rec (dictsearch extEnt "A2D_STAGE_ORIGIN")))
                (list
                  (cons 'owner       (cdr (assoc 1 rec)))
                  (cons 'orig-handle (cdr (assoc 2 rec)))
                  (cons 'ent-kind    (cdr (assoc 3 rec)))
                  (cons 'ins-pt      (cdr (assoc 10 rec)))
                  (cons 'normal      (if (assoc 11 rec) (cdr (assoc 11 rec)) '(0.0 0.0 1.0)))
                  (cons 'anchor-3d   (if (assoc 12 rec) (cdr (assoc 12 rec)) (cdr (assoc 10 rec))))
                  (cons 'rot         (if (assoc 40 rec) (cdr (assoc 40 rec)) 0.0))
                  (cons 'sx          (if (assoc 41 rec) (cdr (assoc 41 rec)) 1.0))
                  (cons 'sy          (if (assoc 42 rec) (cdr (assoc 42 rec)) 1.0))
                  (cons 'sz          (if (assoc 43 rec) (cdr (assoc 43 rec)) 1.0))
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

;; Stamp A2D_STAGE_ORIGIN on every live 3D entity belonging to an assembly.
(defun stage:stamp-assembly-origin (ownerHandle entList anchor3dOrNil / bb anc obj)
  (setq anc anchor3dOrNil)
  (if (null anc)
    (progn
      (setq bb (if (and entList (fboundp 'geom:group-bbox)) (geom:group-bbox entList) nil))
      (if bb (setq anc (v* (v+ (car bb) (cadr bb)) 0.5)))
    )
  )
  (foreach obj entList
    (if (util:live-vla-p obj)
      (stage:write-3d-origin obj ownerHandle anc)
    )
  )
  anc
)

;; Scan Model Space (excluding A2D-* layers) for all live entities carrying A2D_STAGE_ORIGIN
;; matching ownerHandle. Returns list of (list vlaObj liveHandle originMeta).
(defun stage:find-3d-origin-tagged (ownerHandle / ss i ent obj meta res)
  (setq res nil)
  (if (and ownerHandle (/= ownerHandle ""))
    (progn
      (setq ss (ssget "_X" '((410 . "Model") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq meta (stage:read-3d-origin obj))
                (if (and meta (= (strcase (vl-princ-to-string (cdr (assoc 'owner meta))))
                                 (strcase ownerHandle)))
                  (setq res (cons (list obj (vla-get-Handle obj) meta) res))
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

;; Read assembly's 3D orientation/scale signature so sig3d is translation-invariant (A2ORG
;; shifts with ZERO regeneration) while intentional 3D rotations/scales still rebuild views!
(defun stage:assembly-xform-sig (ents / obj isIns norm rot sx sy sz)
  (setq obj (car ents))
  (if (and (util:live-vla-p obj) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
    (progn
      (setq norm (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list obj)))
            rot  (vl-catch-all-apply 'vla-get-Rotation (list obj))
            sx   (vl-catch-all-apply 'vla-get-XScaleFactor (list obj))
            sy   (vl-catch-all-apply 'vla-get-YScaleFactor (list obj))
            sz   (vl-catch-all-apply 'vla-get-ZScaleFactor (list obj)))
      (if (null norm) (setq norm '(0.0 0.0 1.0)))
      (if (not (numberp rot)) (setq rot 0.0))
      (if (not (numberp sx))  (setq sx 1.0))
      (if (not (numberp sy))  (setq sy 1.0))
      (if (not (numberp sz))  (setq sz 1.0))
      (strcat "|X" (stage:vec-sig norm 4)
              "|R" (stage:round-str rot 4)
              "|S" (stage:round-str sx 4) "," (stage:round-str sy 4) "," (stage:round-str sz 4))
    )
    ""
  )
)

;; Re-link all gizmos, CFG/R2L cards, Model Space A2D-* entities (inside & outside zone),
;; A2D-VPFRAME meta, A2D-ZONE meta, and Paper Space layouts from oldOwner -> newOwner / newMembersCsv.
(defun stage:relink-owner-everywhere (doc oldOwner newOwner newMembersCsv /
                                      gizmos g obj meta cfgRec r2lRec ss i ent own
                                      fMeta zMeta layObj)
  ;; 1. Update A2D-STAGE gizmos
  (setq gizmos (stage:collect-gizmos oldOwner nil))
  (foreach g gizmos
    (setq obj  (cdr (assoc 'obj g))
          meta (cdr (assoc 'meta g)))
    (if (and (util:live-vla-p obj) meta)
      (progn
        (setq meta (stage:meta-set meta 'owner newOwner))
        (if newMembersCsv (setq meta (stage:meta-set meta 'members-csv newMembersCsv)))
        (stage:set-meta obj meta)
      )
    )
  )
  ;; 2. Update CFG & R2L MText cards
  (if (fboundp 'a2d:cfg-find-owner-mtext)
    (if (setq cfgRec (a2d:cfg-find-owner-mtext oldOwner))
      (progn
        (setq obj  (cdr (assoc 'obj cfgRec))
              meta (stage:read-meta obj))
        (if (and (util:live-vla-p obj) meta)
          (progn
            (setq meta (stage:meta-set meta 'owner newOwner))
            (if newMembersCsv (setq meta (stage:meta-set meta 'members-csv newMembersCsv)))
            (stage:set-meta obj meta)
          )
        )
      )
    )
  )
  (if (fboundp 'a2d:r2l-find-owner-mtext)
    (if (setq r2lRec (a2d:r2l-find-owner-mtext oldOwner))
      (progn
        (setq obj  (cdr (assoc 'obj r2lRec))
              meta (stage:read-meta obj))
        (if (and (util:live-vla-p obj) meta)
          (progn
            (setq meta (stage:meta-set meta 'owner newOwner))
            (if newMembersCsv (setq meta (stage:meta-set meta 'members-csv newMembersCsv)))
            (stage:set-meta obj meta)
          )
        )
      )
    )
  )
  ;; 3. If ownerHandle actually changed, re-tag ALL MS A2D-* entities (including outside copies!),
  ;;    VPFRAMEs, ZONE boxes, and Paper Space layouts!
  (if (/= (strcase oldOwner) (strcase newOwner))
    (progn
      (setq ss (ssget "_X" '((410 . "Model") (8 . "A2D-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq own (sheet:get-layout-owner obj))
                (if (and own (= (strcase own) (strcase oldOwner)))
                  (sheet:set-layout-owner obj newOwner)
                )
                (setq fMeta (a2d:read-view-meta obj))
                (if (and fMeta (= (strcase (vl-princ-to-string (cdr (assoc 'owner fMeta)))) (strcase oldOwner)))
                  (a2d:set-view-meta obj (subst (cons 'owner newOwner) (assoc 'owner fMeta) fMeta))
                )
                (setq zMeta (stage:read-zone-meta obj))
                (if (and zMeta (= (strcase (vl-princ-to-string (cdr (assoc 'owner zMeta)))) (strcase oldOwner)))
                  (stage:set-zone-meta obj (stage:meta-set zMeta 'owner newOwner))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )
      (vlax-for layObj (vla-get-Layouts doc)
        (if (/= (strcase (vla-get-Name layObj)) "MODEL")
          (progn
            (setq own (sheet:get-layout-owner layObj))
            (if (and own (= (strcase own) (strcase oldOwner)))
              (sheet:set-layout-owner layObj newOwner)
            )
          )
        )
      )
    )
  )
  T
)

;; Restore a single 3D entity to its exact saved A2D_STAGE_ORIGIN full transform
;; (position + rotation + normal + scale for INSERT; bbox translation for loose solid).
;; Returns T if any transform component changed.
(defun stage:restore-3d-entity-transform (obj origMeta /
                                          isIns curPt curNorm curRot curSx curSy curSz
                                          tgtPt tgtNorm tgtRot tgtSx tgtSy tgtSz
                                          rotDiff changed bb curCtr dx dy dz)
  (setq changed nil)
  (if (and (util:live-vla-p obj) origMeta)
    (progn
      (setq isIns (= (vla-get-ObjectName obj) "AcDbBlockReference")
            tgtPt (cdr (assoc 'ins-pt origMeta)))
      (if (and isIns (= (strcase (vl-princ-to-string (cdr (assoc 'ent-kind origMeta)))) "INSERT"))
        (progn
          (setq curPt   (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list obj)))
                curNorm (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list obj)))
                curRot  (vl-catch-all-apply 'vla-get-Rotation (list obj))
                curSx   (vl-catch-all-apply 'vla-get-XScaleFactor (list obj))
                curSy   (vl-catch-all-apply 'vla-get-YScaleFactor (list obj))
                curSz   (vl-catch-all-apply 'vla-get-ZScaleFactor (list obj))
                tgtNorm (cdr (assoc 'normal origMeta))
                tgtRot  (float (cdr (assoc 'rot origMeta)))
                tgtSx   (float (cdr (assoc 'sx origMeta)))
                tgtSy   (float (cdr (assoc 'sy origMeta)))
                tgtSz   (float (cdr (assoc 'sz origMeta))))
          (if (null curPt)   (setq curPt   '(0.0 0.0 0.0)))
          (if (null curNorm) (setq curNorm '(0.0 0.0 1.0)))
          (if (not (numberp curRot)) (setq curRot 0.0))
          (if (not (numberp curSx))  (setq curSx 1.0))
          (if (not (numberp curSy))  (setq curSy 1.0))
          (if (not (numberp curSz))  (setq curSz 1.0))
          (setq rotDiff (abs (rem (- curRot tgtRot) (* 2.0 pi))))
          (if (> rotDiff pi) (setq rotDiff (abs (- rotDiff (* 2.0 pi)))))
          (if (or (> (distance curPt tgtPt) 0.05)
                  (> (distance curNorm tgtNorm) 1e-4)
                  (> rotDiff 1e-4)
                  (> (abs (- curSx tgtSx)) 1e-4)
                  (> (abs (- curSy tgtSy)) 1e-4)
                  (> (abs (- curSz tgtSz)) 1e-4))
            (progn
              (vl-catch-all-apply 'vla-put-Normal         (list obj (vlax-3d-point (float (car tgtNorm)) (float (cadr tgtNorm)) (float (caddr tgtNorm)))))
              (vl-catch-all-apply 'vla-put-Rotation       (list obj tgtRot))
              (vl-catch-all-apply 'vla-put-XScaleFactor   (list obj tgtSx))
              (vl-catch-all-apply 'vla-put-YScaleFactor   (list obj tgtSy))
              (vl-catch-all-apply 'vla-put-ZScaleFactor   (list obj tgtSz))
              (vl-catch-all-apply 'vla-put-InsertionPoint (list obj (vlax-3d-point (float (car tgtPt)) (float (cadr tgtPt)) (float (caddr tgtPt)))))
              (setq changed T)
            )
          )
        )
        ;; Loose 3D solid/surface/mesh: restore translation via bbox center
        (progn
          (setq bb (if (fboundp 'geom:get-bbox) (geom:get-bbox obj) nil))
          (if (and bb tgtPt)
            (progn
              (setq curCtr (v* (v+ (car bb) (cadr bb)) 0.5))
              (if (> (distance curCtr tgtPt) 0.05)
                (progn
                  (setq dx (- (float (car tgtPt))   (float (car curCtr)))
                        dy (- (float (cadr tgtPt))  (float (cadr curCtr)))
                        dz (- (float (caddr tgtPt)) (float (caddr curCtr))))
                  (vl-catch-all-apply 'vla-Move
                    (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy dz)))
                  (setq changed T)
                )
              )
            )
          )
        )
      )
    )
  )
  changed
)

;; Smart Co-Move for A2D-STAGE gizmos and CFG/R2L MText cards when a moved 3D assembly
;; is restored from preCtr -> postCtr: ONLY shifts gizmos/cards that moved WITH the 3D model
;; (closer to preCtr than postCtr), leaving stationary gizmos untouched!
(defun stage:comove-stage-items (ownerHandle preCtr postCtr /
                                 delta3d gizmos g obj gPt dPre dPost movedCnt
                                 cfgRec r2lRec cardObj cardBB cardPt)
  (setq delta3d  (v- postCtr preCtr)
        movedCnt 0)
  (if (> (vlen delta3d) 0.5)
    (progn
      ;; 1. Check all gizmos of ownerHandle
      (setq gizmos (stage:collect-gizmos ownerHandle nil))
      (foreach g gizmos
        (setq obj (cdr (assoc 'obj g))
              gPt (cdr (assoc 'p0 (cdr (assoc 'xform g)))))
        (if (and (util:live-vla-p obj) gPt)
          (progn
            (setq dPre  (distance gPt preCtr)
                  dPost (distance gPt postCtr))
            (if (< dPre dPost)
              (progn
                (vl-catch-all-apply 'vla-Move
                  (list obj (vlax-3d-point 0.0 0.0 0.0)
                            (vlax-3d-point (float (car delta3d)) (float (cadr delta3d)) (float (caddr delta3d)))))
                (setq movedCnt (1+ movedCnt))
              )
            )
          )
        )
      )
      ;; 2. Check CFG & R2L MText cards
      (foreach cardRec (list (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext ownerHandle) nil)
                             (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext ownerHandle) nil))
        (if (and cardRec (util:live-vla-p (setq cardObj (cdr (assoc 'obj cardRec)))))
          (progn
            (setq cardBB (if (fboundp 'geom:get-bbox) (geom:get-bbox cardObj) nil)
                  cardPt (if cardBB
                           (v* (v+ (car cardBB) (cadr cardBB)) 0.5)
                           (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list cardObj)))))
            (if cardPt
              (if (< (distance cardPt preCtr) (distance cardPt postCtr))
                (progn
                  (vl-catch-all-apply 'vla-Move
                    (list cardObj (vlax-3d-point 0.0 0.0 0.0)
                                  (vlax-3d-point (float (car delta3d)) (float (cadr delta3d)) (float (caddr delta3d)))))
                  (setq movedCnt (1+ movedCnt))
                )
              )
            )
          )
        )
      )
    )
  )
  movedCnt
)

;; Master 3D Source Assembly Guard (runs FIRST on every A2B & A2BR before global layout math):
;;   1. Deletes duplicate 3D assembly copies everywhere (leaves A2D-STAGE gizmos/cards untouched).
;;   2. If original 3D assembly was deleted and only a copy remains, adopts & re-links it.
;;   3. Restores full original transform (position + rotation + scale); lazily stamps legacy drawings.
;;   4. Smart co-moves any A2D-STAGE gizmos/cards that moved along with the 3D assembly.
;; Returns: (list finalOwner finalMembersCsv restoredCnt deletedCopyCnt comovedCnt)
(defun stage:enforce-3d-origin (doc ownerHandle rawName membersCsv /
                                origEnts origHandles tagged3d tRec tObj tH tMeta
                                finalOwner finalCsv adoptedEnts survivors seenOrig
                                delCopyCnt restoredCnt comovedCnt
                                preBB preCtr postBB postCtr gizmos gAnchor delta3d obj oMeta)
  (setq origEnts    (stage:resolve-assembly-ents ownerHandle membersCsv)
        origHandles (mapcar (function (lambda (o) (strcase (vla-get-Handle o)))) origEnts)
        tagged3d    (stage:find-3d-origin-tagged ownerHandle)
        finalOwner  ownerHandle
        finalCsv    membersCsv
        delCopyCnt  0
        restoredCnt 0
        comovedCnt  0)

  ;; Step 1 & 2: Duplicate 3D cleanup (everywhere) OR orphan copy adoption if original deleted!
  (cond
    ;; Case A: Original 3D source entity(ies) exist -> delete ANY duplicate 3D copies everywhere!
    (origEnts
      (foreach tRec tagged3d
        (setq tObj (nth 0 tRec)
              tH   (strcase (nth 1 tRec)))
        (if (and (util:live-vla-p tObj) (not (member tH origHandles)))
          (progn
            (util:safe-delete tObj)
            (setq delCopyCnt (1+ delCopyCnt))
          )
        )
      )
    )
    ;; Case B: Original 3D source entity(ies) deleted, but copied 3D entity(ies) exist -> adopt & re-link!
    (tagged3d
      ;; Sort oldest handle first so deterministic survivor is adopted
      (setq tagged3d
        (vl-sort tagged3d
          (function (lambda (a b) (< (stage:hex-to-num (nth 1 a)) (stage:hex-to-num (nth 1 b)))))))
      (setq adoptedEnts nil seenOrig nil)
      (foreach tRec tagged3d
        (setq tObj  (nth 0 tRec)
              tMeta (nth 2 tRec))
        (if (util:live-vla-p tObj)
          (if (not (member (strcase (vl-princ-to-string (cdr (assoc 'orig-handle tMeta)))) seenOrig))
            (setq seenOrig    (cons (strcase (vl-princ-to-string (cdr (assoc 'orig-handle tMeta)))) seenOrig)
                  adoptedEnts (cons tObj adoptedEnts))
            (progn
              (util:safe-delete tObj)
              (setq delCopyCnt (1+ delCopyCnt))
            )
          )
        )
      )
      (setq origEnts (reverse adoptedEnts))
      (if origEnts
        (progn
          (setq finalCsv   (stage:handles-csv origEnts)
                finalOwner (if (and (= (length origEnts) 1) (not (wcmatch ownerHandle "GRP_*")))
                             (vla-get-Handle (car origEnts))
                             ownerHandle))
          (stage:relink-owner-everywhere doc ownerHandle finalOwner finalCsv)
          (princ (strcat "\n  [A2D-ORIGIN] Adopted surviving 3D copy for [" rawName "] -> re-linked handle " finalOwner "."))
        )
      )
    )
  )

  ;; Step 3: Restore full transform (position + rotation + scale) on surviving 3D entities
  (if origEnts
    (progn
      (setq preBB  (geom:group-bbox origEnts)
            preCtr (if preBB (v* (v+ (car preBB) (cadr preBB)) 0.5) nil))
      ;; Check whether entities already have A2D_STAGE_ORIGIN stamped
      (if (stage:read-3d-origin (car origEnts))
        (progn
          (foreach obj origEnts
            (setq oMeta (stage:read-3d-origin obj))
            (if (and oMeta (stage:restore-3d-entity-transform obj oMeta))
              (setq restoredCnt (1+ restoredCnt))
            )
          )
          ;; Re-stamp if adopted under new handle so orig-handle matches live handle
          (if (/= (strcase finalOwner) (strcase ownerHandle))
            (progn
              (setq postBB  (geom:group-bbox origEnts)
                    postCtr (if postBB (v* (v+ (car postBB) (cadr postBB)) 0.5) preCtr))
              (stage:stamp-assembly-origin finalOwner origEnts postCtr)
            )
          )
        )
        ;; Legacy already-staged drawing (no A2D_STAGE_ORIGIN yet): compare against gizmos' anchor-3d!
        (progn
          (setq gizmos  (stage:collect-gizmos finalOwner nil)
                gAnchor (if gizmos (cdr (assoc 'anchor-3d (cdr (assoc 'meta (car gizmos))))) nil))
          (if (and preCtr gAnchor (> (distance preCtr gAnchor) 0.5))
            (progn
              (setq delta3d (v- gAnchor preCtr))
              (foreach obj origEnts
                (vl-catch-all-apply 'vla-Move
                  (list obj (vlax-3d-point 0.0 0.0 0.0)
                            (vlax-3d-point (float (car delta3d)) (float (cadr delta3d)) (float (caddr delta3d)))))
              )
              (setq restoredCnt (length origEnts))
            )
          )
          (setq postBB  (geom:group-bbox origEnts)
                postCtr (if postBB (v* (v+ (car postBB) (cadr postBB)) 0.5) preCtr))
          (stage:stamp-assembly-origin finalOwner origEnts postCtr)
        )
      )

      ;; Step 4: Smart co-move gizmos & CFG/R2L cards ONLY if 3D assembly translated back
      (setq postBB  (geom:group-bbox origEnts)
            postCtr (if postBB (v* (v+ (car postBB) (cadr postBB)) 0.5) preCtr))
      (if (and (> restoredCnt 0) preCtr postCtr (> (distance preCtr postCtr) 0.5))
        (setq comovedCnt (stage:comove-stage-items finalOwner preCtr postCtr))
      )
    )
  )

  (list finalOwner finalCsv restoredCnt delCopyCnt comovedCnt)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2D: THREE-LEVEL ZONE BOXES ON LAYER A2D-ZONE (MULTI-COLORED, HIDDEN)
;;; ----------------------------------------------------------------------------

;; Write "A2D_ZONE_META" XRecord onto a zone box / label entity on layer A2D-ZONE.
(defun stage:set-zone-meta (obj metaAlist / extDict extEnt xEnt p1 p2)
  (if (and (util:live-vla-p obj) metaAlist)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq p1      (if (cdr (assoc 'min-pt metaAlist)) (cdr (assoc 'min-pt metaAlist)) '(0.0 0.0 0.0))
                p2      (if (cdr (assoc 'max-pt metaAlist)) (cdr (assoc 'max-pt metaAlist)) '(0.0 0.0 0.0))
                extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt "A2D_ZONE_META")
            (dictremove extEnt "A2D_ZONE_META")
          )
          (setq xEnt
            (entmakex
              (list
                '(0 . "XRECORD")
                '(100 . "AcDbXrecord")
                (cons 1  (if (cdr (assoc 'owner metaAlist))     (cdr (assoc 'owner metaAlist))     ""))
                (cons 2  (if (cdr (assoc 'zone-kind metaAlist)) (cdr (assoc 'zone-kind metaAlist)) ""))
                (cons 3  (if (cdr (assoc 'slot-code metaAlist)) (cdr (assoc 'slot-code metaAlist)) ""))
                (cons 10 (list (float (car p1)) (float (cadr p1)) (float (if (caddr p1) (caddr p1) 0.0))))
                (cons 11 (list (float (car p2)) (float (cadr p2)) (float (if (caddr p2) (caddr p2) 0.0))))
              )
            )
          )
          (if xEnt (dictadd extEnt "A2D_ZONE_META" xEnt))
        )
      )
    )
  )
)

;; Read "A2D_ZONE_META" XRecord from an entity on layer A2D-ZONE.
(defun stage:read-zone-meta (entOrVla / vlaObj hasDict extDict extEnt rec)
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
                       (setq rec (dictsearch extEnt "A2D_ZONE_META")))
                (list
                  (cons 'owner     (cdr (assoc 1 rec)))
                  (cons 'zone-kind (cdr (assoc 2 rec)))
                  (cons 'slot-code (cdr (assoc 3 rec)))
                  (cons 'min-pt    (cdr (assoc 10 rec)))
                  (cons 'max-pt    (cdr (assoc 11 rec)))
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

;; Read the assembly's existing Outer 2D Canonical Grid Zone Box from layer A2D-ZONE.
;; Returns (list minX minY maxX maxY) or nil if none has been drawn yet.
(defun stage:read-owner-2d-zone-box (ownerHandle / zoneLay ss i ent obj zMeta p1 p2 res)
  (setq zoneLay (a2d:layer-name "ZONE")
        res     nil)
  (if (and ownerHandle (/= ownerHandle ""))
    (progn
      (setq ss (ssget "_X" (list '(410 . "Model") (cons 8 zoneLay))))
      (if ss
        (progn
          (setq i 0)
          (while (and (< i (sslength ss)) (null res))
            (setq ent (ssname ss i)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq zMeta (stage:read-zone-meta obj))
                (if (and zMeta
                         (= (strcase (vl-princ-to-string (cdr (assoc 'owner zMeta)))) (strcase ownerHandle))
                         (= (strcase (vl-princ-to-string (cdr (assoc 'zone-kind zMeta)))) "GRID_2D"))
                  (progn
                    (setq p1 (cdr (assoc 'min-pt zMeta))
                          p2 (cdr (assoc 'max-pt zMeta)))
                    (if (and p1 p2)
                      (setq res (list (float (car p1)) (float (cadr p1))
                                      (float (car p2)) (float (cadr p2))))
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
  res
)

;; Delete all Model Space A2D-ZONE entities belonging to ownerHandle (or all if nil).
(defun stage:clear-owner-zone-boxes (ownerHandleOrNil / zoneLay ss i ent obj zMeta own cnt)
  (setq zoneLay (a2d:layer-name "ZONE")
        cnt     0)
  (setq ss (ssget "_X" (list '(410 . "Model") (cons 8 zoneLay))))
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (util:live-vla-p obj)
          (progn
            (setq zMeta (stage:read-zone-meta obj)
                  own   (if zMeta (cdr (assoc 'owner zMeta)) (sheet:get-layout-owner obj)))
            (if (or (null ownerHandleOrNil)
                    (and own (= (strcase own) (strcase ownerHandleOrNil))))
              (progn
                (util:safe-delete obj)
                (setq cnt (1+ cnt))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  cnt
)

;; Helper: add a colored 3D line on A2D-ZONE with owner & zone metadata.
(defun stage:add-zone-line3d (mspace p1 p2 zoneLay colorSpec ownerHandle zoneKind / ln)
  (setq ln (vla-AddLine mspace
             (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
             (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))))
  (if (util:live-vla-p ln)
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list ln zoneLay))
      (if colorSpec (color:apply-vla ln colorSpec))
      (sheet:set-layout-owner ln ownerHandle)
      (stage:set-zone-meta ln (list (cons 'owner ownerHandle) (cons 'zone-kind zoneKind) (cons 'slot-code "")))
    )
  )
  ln
)

;; Helper: add a colored MText zone header / slot label on A2D-ZONE.
(defun stage:add-zone-label (mspace pt3d txtStr txtH zoneLay colorSpec ownerHandle zoneKind slotCode / mt)
  (setq mt (vl-catch-all-apply 'vla-AddMText
             (list mspace
                   (vlax-3d-point (float (car pt3d)) (float (cadr pt3d)) (float (if (caddr pt3d) (caddr pt3d) 0.0)))
                   0.0
                   txtStr)))
  (if (and mt (not (vl-catch-all-error-p mt)) (util:live-vla-p mt))
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list mt zoneLay))
      (vl-catch-all-apply 'vla-put-Height (list mt (max 2.0 (float txtH))))
      (vl-catch-all-apply 'vla-put-AttachmentPoint (list mt acAttachmentPointBottomLeft))
      (vl-catch-all-apply 'vla-put-InsertionPoint
        (list mt (vlax-3d-point (float (car pt3d)) (float (cadr pt3d)) (float (if (caddr pt3d) (caddr pt3d) 0.0)))))
      (if colorSpec (color:apply-vla mt colorSpec))
      (sheet:set-layout-owner mt ownerHandle)
      (stage:set-zone-meta mt (list (cons 'owner ownerHandle) (cons 'zone-kind zoneKind) (cons 'slot-code slotCode)))
    )
  )
  mt
)

;; Draw all Three-Level Zone Boxes on single layer A2D-ZONE (explicit per-entity multi-colors):
;;   Level 1: 3D Assembly Zone Box (12-edge 3D wireframe around 3D model + gizmos, Violet/Magenta)
;;   Level 2: Outer 2D Canonical Grid Zone Box (around entire 2D grid + assembly label, Gold/Amber)
;;   Level 3: Inner Slot Boxes around each 2D view + its 1:1 title below:
;;            Elevations E01.. = Cyan | Sections S01.. = Green | Details D01.. = Orange
;; Returns: Outer 2D Grid Zone Box (list minX minY maxX maxY) or nil.
(defun stage:draw-three-level-zones (doc mspace ownerHandle rawName asmMinP asmMaxP
                                     liveViews liveSecs liveDets targetScale gapMS /
                                     zoneLay zoneLayObj stageBB p1 p2 x1 y1 z1 x2 y2 z2 maxSpan pad3d
                                     col3d colOuter colElev colSec colDet lblH3d
                                     allItems it kind code vTitle msC vw vh mag effSc symSc
                                     padSide padTop padBot sx1 sy1 sx2 sy2 slotCol slotPl slotLblH
                                     gMinX gMinY gMaxX gMaxY outerPad ox1 oy1 ox2 oy2 outerPl outerLblH)
  (setq zoneLay  (a2d:layer-name "ZONE")
        col3d    '(RGB 215 95 255)   ;; Level 1: 3D Assembly Zone (Violet/Magenta)
        colOuter '(RGB 255 205 55)   ;; Level 2: Outer 2D Canonical Grid Zone (Gold/Amber)
        colElev  '(RGB 0 215 255)    ;; Level 3: Elevation Slots E01.. (Cyan)
        colSec   '(RGB 45 225 125)   ;; Level 3: Section Slots S01.. (Emerald Green)
        colDet   '(RGB 255 165 40))  ;; Level 3: Detail Slots D01.. (Warm Orange)

  ;; Guarantee zoneLay exists in the Layer Table (hidden & non-plotting if newly created)
  (if (null (tblsearch "LAYER" zoneLay))
    (progn
      (if (fboundp 'draft:ensure-linetype) (draft:ensure-linetype doc "DASHED"))
      (setq zoneLayObj (vl-catch-all-apply 'vla-Add (list (vla-get-Layers doc) zoneLay)))
      (if (and zoneLayObj (not (vl-catch-all-error-p zoneLayObj)))
        (progn
          (vl-catch-all-apply 'vla-put-Color      (list zoneLayObj 40))
          (vl-catch-all-apply 'vla-put-Linetype   (list zoneLayObj "DASHED"))
          (vl-catch-all-apply 'vla-put-Lineweight (list zoneLayObj 18))
          (vl-catch-all-apply 'vla-put-Plottable  (list zoneLayObj :vlax-false))
          (vl-catch-all-apply 'vla-put-LayerOn    (list zoneLayObj :vlax-false))
        )
      )
    )
  )

  ;; Clear previous zone boxes for this assembly
  (stage:clear-owner-zone-boxes ownerHandle)

  ;; ------------------------------------------------------------------------
  ;; LEVEL 1: 3D Assembly Zone Box (12-edge 3D wireframe around 3D model + gizmos)
  ;; ------------------------------------------------------------------------
  (setq stageBB (stage:get-stage-bbox ownerHandle asmMinP asmMaxP))
  (if (and stageBB (listp (car stageBB)) (listp (cadr stageBB)))
    (progn
      (setq p1      (car stageBB)
            p2      (cadr stageBB)
            maxSpan (max 10.0 (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) (- (caddr p2) (caddr p1)))
            pad3d   (max 25.0 (* 0.04 maxSpan))
            x1      (- (float (car p1))   pad3d)
            y1      (- (float (cadr p1))  pad3d)
            z1      (- (float (caddr p1)) pad3d)
            x2      (+ (float (car p2))   pad3d)
            y2      (+ (float (cadr p2))  pad3d)
            z2      (+ (float (caddr p2)) pad3d)
            lblH3d  (max 12.0 (* 0.03 maxSpan)))
      ;; 4 bottom edges
      (stage:add-zone-line3d mspace (list x1 y1 z1) (list x2 y1 z1) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x2 y1 z1) (list x2 y2 z1) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x2 y2 z1) (list x1 y2 z1) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x1 y2 z1) (list x1 y1 z1) zoneLay col3d ownerHandle "ZONE_3D")
      ;; 4 top edges
      (stage:add-zone-line3d mspace (list x1 y1 z2) (list x2 y1 z2) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x2 y1 z2) (list x2 y2 z2) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x2 y2 z2) (list x1 y2 z2) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x1 y2 z2) (list x1 y1 z2) zoneLay col3d ownerHandle "ZONE_3D")
      ;; 4 vertical edges
      (stage:add-zone-line3d mspace (list x1 y1 z1) (list x1 y1 z2) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x2 y1 z1) (list x2 y1 z2) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x2 y2 z1) (list x2 y2 z2) zoneLay col3d ownerHandle "ZONE_3D")
      (stage:add-zone-line3d mspace (list x1 y2 z1) (list x1 y2 z2) zoneLay col3d ownerHandle "ZONE_3D")
      ;; Header label above 3D Assembly Zone Box
      (stage:add-zone-label mspace
        (list x1 (+ y2 (* 0.35 lblH3d)) z2)
        (strcat "[" (if rawName rawName "ASSEMBLY") "]  3D ASSEMBLY ZONE")
        lblH3d zoneLay col3d ownerHandle "ZONE_3D" "")
    )
  )

  ;; ------------------------------------------------------------------------
  ;; LEVEL 3: Inner Slot Boxes around each 2D View + 1:1 Title Block below
  ;; ------------------------------------------------------------------------
  (setq allItems (append liveViews liveSecs liveDets)
        gMinX    nil
        gMinY    nil
        gMaxX    nil
        gMaxY    nil)
  (foreach it allItems
    (setq kind    (cdr (assoc 'kind it))
          code    (cdr (assoc 'code it))
          vTitle  (cdr (assoc 'view-title it))
          msC     (cdr (assoc 'ms-center it))
          vw      (max 10.0 (float (cdr (assoc 'view-w it))))
          vh      (max 10.0 (float (cdr (assoc 'view-h it))))
          mag     (if (= kind 'DETAIL) (float (cdr (assoc 'mag it))) 1.0)
          effSc   (* (max 1e-6 (float targetScale)) mag)
          symSc   (/ 1.0 (max 1e-6 effSc))
          padSide (max 15.0 (* 8.0 symSc))
          padTop  (max 15.0 (* 8.0 symSc))
          padBot  (max 25.0 (* 18.0 symSc))
          sx1     (- (float (car msC))  (* 0.5 vw) padSide)
          sy1     (- (float (cadr msC)) (* 0.5 vh) padBot)
          sx2     (+ (float (car msC))  (* 0.5 vw) padSide)
          sy2     (+ (float (cadr msC)) (* 0.5 vh) padTop)
          slotCol (cond
                    ((= kind 'SECTION) colSec)
                    ((= kind 'DETAIL)  colDet)
                    (T                 colElev))
          slotLblH (max 6.0 (* 3.2 symSc)))
    (setq slotPl (draft:add-rect mspace sx1 sy1 sx2 sy2 zoneLay))
    (if (util:live-vla-p slotPl)
      (progn
        (color:apply-vla slotPl slotCol)
        (sheet:set-layout-owner slotPl ownerHandle)
        (stage:set-zone-meta slotPl
          (list (cons 'owner     ownerHandle)
                (cons 'zone-kind "SLOT_2D")
                (cons 'slot-code code)
                (cons 'min-pt    (list sx1 sy1 0.0))
                (cons 'max-pt    (list sx2 sy2 0.0))))
      )
    )
    (stage:add-zone-label mspace
      (list (+ sx1 (* 0.4 slotLblH)) (+ sy2 (* 0.25 slotLblH)) 0.0)
      (strcat code "  " (if vTitle (strcase vTitle) ""))
      slotLblH zoneLay slotCol ownerHandle "SLOT_2D" code)
    (setq gMinX (if gMinX (min gMinX sx1) sx1)
          gMinY (if gMinY (min gMinY sy1) sy1)
          gMaxX (if gMaxX (max gMaxX sx2) sx2)
          gMaxY (if gMaxY (max gMaxY sy2) sy2))
  )

  ;; ------------------------------------------------------------------------
  ;; LEVEL 2: Outer 2D Canonical Grid Zone Box (around entire 2D grid + label)
  ;; ------------------------------------------------------------------------
  (if (and gMinX gMinY gMaxX gMaxY)
    (progn
      (setq outerPad  (max 40.0 (* 0.28 (if (numberp gapMS) gapMS 200.0)))
            outerLblH (max 14.0 (* 5.5 (/ 1.0 (max 1e-6 (float targetScale)))))
            ox1       (- gMinX outerPad)
            oy1       (- gMinY outerPad)
            ox2       (+ gMaxX outerPad)
            oy2       (+ gMaxY outerPad (* 1.6 outerLblH))
            outerPl   (draft:add-rect mspace ox1 oy1 ox2 oy2 zoneLay))
      (if (util:live-vla-p outerPl)
        (progn
          (color:apply-vla outerPl colOuter)
          (vl-catch-all-apply 'vla-put-Lineweight (list outerPl 30))
          (sheet:set-layout-owner outerPl ownerHandle)
          (stage:set-zone-meta outerPl
            (list (cons 'owner     ownerHandle)
                  (cons 'zone-kind "GRID_2D")
                  (cons 'slot-code "")
                  (cons 'min-pt    (list ox1 oy1 0.0))
                  (cons 'max-pt    (list ox2 oy2 0.0))))
        )
      )
      (stage:add-zone-label mspace
        (list (+ ox1 (* 0.35 outerPad)) (+ oy2 (* 0.35 outerLblH)) 0.0)
        (strcat "[" (if rawName rawName "ASSEMBLY") "]  2D CANONICAL GRID")
        outerLblH zoneLay colOuter ownerHandle "GRID_2D_LABEL" "")
      (list ox1 oy1 ox2 oy2)
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: 3D GIZMO BLOCK GEOMETRY BUILDERS
;;; ----------------------------------------------------------------------------

(defun stage:add-blk-line (blkDef p1 p2 colorSpec / ln)
  (setq ln (vla-AddLine blkDef
             (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
             (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))))
  (vl-catch-all-apply 'vla-put-Layer (list ln "0"))
  (if colorSpec (color:apply-vla ln colorSpec))
  ln
)

(defun stage:add-blk-3dface (blkDef p1 p2 p3 p4 colorSpec transpPct / fObj)
  (setq fObj (vl-catch-all-apply 'vla-Add3DFace
               (list blkDef
                     (vlax-3d-point (float (car p1)) (float (cadr p1)) (float (caddr p1)))
                     (vlax-3d-point (float (car p2)) (float (cadr p2)) (float (caddr p2)))
                     (vlax-3d-point (float (car p3)) (float (cadr p3)) (float (caddr p3)))
                     (vlax-3d-point (float (car p4)) (float (cadr p4)) (float (caddr p4))))))
  (if (util:live-vla-p fObj)
    (progn
      (vl-catch-all-apply 'vla-put-Layer (list fObj "0"))
      (if colorSpec (color:apply-vla fObj colorSpec))
      (if (and (numberp transpPct) (> transpPct 0))
        (stage:set-transparency fObj transpPct)
      )
      fObj
    )
    nil
  )
)

(defun stage:add-blk-rect-lw (blkDef x1 y1 x2 y2 zElev widthVal colorSpec / sa pl)
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 7)))
  (vlax-safearray-fill sa
    (list (float x1) (float y1) (float x2) (float y1)
          (float x2) (float y2) (float x1) (float y2)))
  (setq pl (vla-AddLightweightPolyline blkDef sa))
  (vla-put-Closed pl :vlax-true)
  (vl-catch-all-apply 'vla-put-Elevation (list pl (float zElev)))
  (if (and (numberp widthVal) (> widthVal 0.0))
    (vl-catch-all-apply 'vla-put-ConstantWidth (list pl (float widthVal)))
  )
  (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
  (if colorSpec (color:apply-vla pl colorSpec))
  pl
)

(defun stage:add-blk-text (blkDef txtStr pt3d txtH colorSpec / tObj)
  (setq tObj (vla-AddText blkDef txtStr
               (vlax-3d-point (float (car pt3d)) (float (cadr pt3d)) (float (caddr pt3d)))
               (max 1.0 (float txtH))))
  (vl-catch-all-apply 'vla-put-Layer (list tObj "0"))
  (if colorSpec (color:apply-vla tObj colorSpec))
  tObj
)

;; 1. Colored 3D Elevation Arrow Block Definition
;; Local coords: Arrow tip at (0,0,0) pointing in -Z toward the assembly; shaft extends +Z to arrowLen.
(defun stage:make-view-arrow-def (doc code viewKey arrowLen colorSpec /
                                  blkName blkDef headLen headW shaftW tailW
                                  pTip b1 b2 b3 b4 pt txtH labelStr)
  (setq blkName  (stage:unique-blk-name "A2D_GVIEW")
        blkDef   (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        arrowLen (max 25.0 (float arrowLen))
        headLen  (* 0.38 arrowLen)
        headW    (* 0.20 arrowLen)
        shaftW   (* 0.045 arrowLen)
        tailW    (* 0.16 arrowLen)
        txtH     (max 6.0 (* 0.22 arrowLen))
        labelStr (strcat code " " (strcase (vl-princ-to-string viewKey)))
        pTip     '(0.0 0.0 0.0)
        b1       (list headW 0.0 headLen)
        b2       (list 0.0 headW headLen)
        b3       (list (- headW) 0.0 headLen)
        b4       (list 0.0 (- headW) headLen))

  ;; 3D Pyramid Arrowhead (4 shaded faces + crisp wireframe edges)
  (stage:add-blk-3dface blkDef pTip b1 b2 b2 colorSpec 20)
  (stage:add-blk-3dface blkDef pTip b2 b3 b3 colorSpec 20)
  (stage:add-blk-3dface blkDef pTip b3 b4 b4 colorSpec 20)
  (stage:add-blk-3dface blkDef pTip b4 b1 b1 colorSpec 20)
  (stage:add-blk-3dface blkDef b1 b2 b3 b4 colorSpec 20)
  (foreach pt (list b1 b2 b3 b4)
    (stage:add-blk-line blkDef pTip pt colorSpec)
  )
  (stage:add-blk-line blkDef b1 b2 colorSpec)
  (stage:add-blk-line blkDef b2 b3 colorSpec)
  (stage:add-blk-line blkDef b3 b4 colorSpec)
  (stage:add-blk-line blkDef b4 b1 colorSpec)

  ;; Crossed 3D Shaft Fins (visible from every 3D orbit angle)
  (stage:add-blk-3dface blkDef
    (list (- shaftW) 0.0 headLen) (list shaftW 0.0 headLen)
    (list shaftW 0.0 arrowLen)    (list (- shaftW) 0.0 arrowLen)
    colorSpec 25)
  (stage:add-blk-3dface blkDef
    (list 0.0 (- shaftW) headLen) (list 0.0 shaftW headLen)
    (list 0.0 shaftW arrowLen)    (list 0.0 (- shaftW) arrowLen)
    colorSpec 25)
  (stage:add-blk-line blkDef (list 0.0 0.0 headLen) (list 0.0 0.0 arrowLen) colorSpec)

  ;; Tail Collar Frame + Bold Label
  (stage:add-blk-rect-lw blkDef (- tailW) (- tailW) tailW tailW arrowLen (* 0.025 arrowLen) colorSpec)
  (stage:add-blk-text blkDef labelStr (list (* -0.45 (strlen labelStr) txtH 0.55) (* 1.35 tailW) arrowLen) txtH colorSpec)
  blkName
)

;; 2. Colored Semi-Transparent 3D Section Plane Block Definition
;; Local coords: Plane lies on Z=0, [-hw..+hw] x [-hh..+hh]; viewing arrows point strictly along -Z (kept side!)
(defun stage:make-section-plane-def (doc code hw hh colorSpec /
                                     blkName blkDef maxDim borderW aLen aHead aW tickL txtH
                                     pl regArr regRes regList regObj faceObj lblCol sx sy
                                     add-dir-arrow)
  (setq blkName (stage:unique-blk-name "A2D_GSEC")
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
        lblCol  '(RGB 255 255 220))

  ;; Semi-transparent (~65%) Colored Planar Sheet via Region (with 3DFace fallback)
  (setq pl (stage:add-blk-rect-lw blkDef (- hw) (- hh) hw hh 0.0 borderW colorSpec))
  (setq regArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element regArr 0 pl)
  (setq regRes  (vl-catch-all-apply 'vla-AddRegion (list blkDef regArr))
        regList (util:variant-safearray->list regRes))
  (if (and regList (util:live-vla-p (car regList)))
    (progn
      (setq regObj (car regList))
      (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
      (color:apply-vla regObj colorSpec)
      (stage:set-transparency regObj 65)
    )
    (stage:add-blk-3dface blkDef
      (list (- hw) (- hh) 0.0) (list hw (- hh) 0.0)
      (list hw hh 0.0)         (list (- hw) hh 0.0)
      colorSpec 65)
  )

  ;; Subtle Center Crosshair + Bold Corner Brackets (for easy snapping & visibility in Wireframe)
  (stage:add-blk-line blkDef (list (- tickL) 0.0 0.0) (list tickL 0.0 0.0) colorSpec)
  (stage:add-blk-line blkDef (list 0.0 (- tickL) 0.0) (list 0.0 tickL 0.0) colorSpec)
  (foreach sx '(-1.0 1.0)
    (foreach sy '(-1.0 1.0)
      (stage:add-blk-line blkDef
        (list (* sx hw) (* sy hh) 0.0)
        (list (* sx (- hw tickL)) (* sy hh) 0.0)
        lblCol)
      (stage:add-blk-line blkDef
        (list (* sx hw) (* sy hh) 0.0)
        (list (* sx hw) (* sy (- hh tickL)) 0.0)
        lblCol)
    )
  )

  ;; 3D Viewing-Direction Arrows pointing strictly along -Z (into kept half of 3D assembly!)
  (defun add-dir-arrow (ax ay / pBase pTip pMid pL pR pU pD)
    (setq pBase (list ax ay 0.0)
          pTip  (list ax ay (- aLen))
          pMid  (list ax ay (- aHead aLen))
          pL    (list (- ax aW) ay (- aHead aLen))
          pR    (list (+ ax aW) ay (- aHead aLen))
          pU    (list ax (+ ay aW) (- aHead aLen))
          pD    (list ax (- ay aW) (- aHead aLen)))
    (stage:add-blk-line blkDef pBase pTip lblCol)
    (stage:add-blk-3dface blkDef pTip pL pU pU colorSpec 15)
    (stage:add-blk-3dface blkDef pTip pU pR pR colorSpec 15)
    (stage:add-blk-3dface blkDef pTip pR pD pD colorSpec 15)
    (stage:add-blk-3dface blkDef pTip pD pL pL colorSpec 15)
    (stage:add-blk-line blkDef pTip pL lblCol)
    (stage:add-blk-line blkDef pTip pR lblCol)
    (stage:add-blk-line blkDef pTip pU lblCol)
    (stage:add-blk-line blkDef pTip pD lblCol)
  )
  ;; Place viewing arrows at Top, Bottom, Left, Right mid-edges for instant readability from any angle
  (add-dir-arrow 0.0 hh)
  (add-dir-arrow 0.0 (- hh))
  (add-dir-arrow hw 0.0)
  (add-dir-arrow (- hw) 0.0)

  ;; Crisp Section Code Labels ("S01") at top corners (slightly offset along +Z to prevent Z-fighting)
  (stage:add-blk-text blkDef (strcat code "-" code)
    (list (+ (- hw) (* 0.4 txtH)) (- hh (* 1.45 txtH)) 0.5) txtH lblCol)
  (stage:add-blk-text blkDef code
    (list (+ (- hw) (* 0.4 txtH)) (+ (- hh) (* 0.45 txtH)) 0.5) (* 0.85 txtH) lblCol)
  blkName
)

;; 3. Embedded Sub-Section Detail Frame Block Definition
;; Local coords: Lies flat on Z=0, strictly aligned to parent section plane's basis & viewing direction (-Z)
(defun stage:make-detail-frame-def (doc code hw hh shape mag colorSpec /
                                    blkName blkDef maxDim borderW rad txtH tickL
                                    pl circ regArr regRes regList regObj lblCol lblStr)
  (setq blkName (stage:unique-blk-name "A2D_GDET")
        blkDef  (vla-Add (vla-get-Blocks doc) (vlax-3d-point 0.0 0.0 0.0) blkName)
        hw      (max 8.0 (float hw))
        hh      (max 8.0 (float hh))
        rad     (max hw hh)
        maxDim  (max hw hh)
        borderW (max 1.0 (* 0.045 maxDim))
        tickL   (max 4.0 (* 0.22 maxDim))
        txtH    (max 5.0 (* 0.26 maxDim))
        lblCol  '(RGB 255 245 120)
        lblStr  (strcat code " (" (rtos (float mag) 2 1) "x)"))

  (if (= shape 'CIRCLE)
    (progn
      (setq circ (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) rad))
      (vl-catch-all-apply 'vla-put-Layer (list circ "0"))
      (color:apply-vla circ colorSpec)
      ;; Inner accent ring
      (setq pl (vla-AddCircle blkDef (vlax-3d-point 0.0 0.0 0.0) (* 0.93 rad)))
      (vl-catch-all-apply 'vla-put-Layer (list pl "0"))
      (color:apply-vla pl lblCol)
      ;; Translucent circular region
      (setq regArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
      (vlax-safearray-put-element regArr 0 circ)
      (setq regRes  (vl-catch-all-apply 'vla-AddRegion (list blkDef regArr))
            regList (util:variant-safearray->list regRes))
      (if (and regList (util:live-vla-p (car regList)))
        (progn
          (setq regObj (car regList))
          (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
          (color:apply-vla regObj colorSpec)
          (stage:set-transparency regObj 78)
        )
      )
    )
    (progn
      ;; Outer bold rectangle + inner crisp yellow accent rectangle
      (setq pl (stage:add-blk-rect-lw blkDef (- hw) (- hh) hw hh 0.0 borderW colorSpec))
      (stage:add-blk-rect-lw blkDef (* -0.94 hw) (* -0.94 hh) (* 0.94 hw) (* 0.94 hh) 0.1 (* 0.4 borderW) lblCol)
      ;; Translucent region (with 3DFace fallback)
      (setq regArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
      (vlax-safearray-put-element regArr 0 pl)
      (setq regRes  (vl-catch-all-apply 'vla-AddRegion (list blkDef regArr))
            regList (util:variant-safearray->list regRes))
      (if (and regList (util:live-vla-p (car regList)))
        (progn
          (setq regObj (car regList))
          (vl-catch-all-apply 'vla-put-Layer (list regObj "0"))
          (color:apply-vla regObj colorSpec)
          (stage:set-transparency regObj 78)
        )
        (stage:add-blk-3dface blkDef
          (list (- hw) (- hh) 0.0) (list hw (- hh) 0.0)
          (list hw hh 0.0)         (list (- hw) hh 0.0)
          colorSpec 78)
      )
    )
  )

  ;; Center crosshair + subtle viewing-direction tick along -Z (matches parent section direction!)
  (stage:add-blk-line blkDef (list (- (* 0.18 maxDim)) 0.0 0.2) (list (* 0.18 maxDim) 0.0 0.2) lblCol)
  (stage:add-blk-line blkDef (list 0.0 (- (* 0.18 maxDim)) 0.2) (list 0.0 (* 0.18 maxDim) 0.2) lblCol)
  (stage:add-blk-line blkDef '(0.0 0.0 0.0) (list 0.0 0.0 (- tickL)) lblCol)

  ;; Detail code badge at top-right corner
  (stage:add-blk-text blkDef lblStr (list (+ hw (* 0.25 txtH)) (- hh (* 0.9 txtH)) 0.3) txtH lblCol)
  blkName
)

;; Insert a gizmo block definition on A2D-STAGE aligned to (p0, xAx, yAx, zAx) with metadata
(defun stage:place-gizmo-block (mspace blkName p0 xAx yAx zAx metaAlist / insObj)
  (setq insObj (vla-InsertBlock mspace (vlax-3d-point 0.0 0.0 0.0) blkName 1.0 1.0 1.0 0.0))
  (vl-catch-all-apply 'vla-put-Layer (list insObj (a2d:layer-name "STAGE")))
  (vl-catch-all-apply 'vla-TransformBy (list insObj (stage:basis-to-world-tmatrix p0 xAx yAx zAx)))
  (stage:set-meta insObj metaAlist)
  insObj
)

;; Place a single elevation arrow outside the matching face of assembly bbox (minP..maxP)
(defun stage:spawn-view-arrow (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                               code viewKey customVdir /
                               spanX spanY spanZ maxSpan arrowLen gapOff vdir basis
                               xAx yAx zAx tipPt col blkName meta)
  (setq spanX    (max 10.0 (- (car maxP)   (car minP)))
        spanY    (max 10.0 (- (cadr maxP)  (cadr minP)))
        spanZ    (max 10.0 (- (caddr maxP) (caddr minP)))
        maxSpan  (max spanX spanY spanZ)
        arrowLen (max 35.0 (* 0.22 maxSpan))
        gapOff   (max 20.0 (* 0.14 maxSpan))
        vdir     (if customVdir (vnorm customVdir) (stage:view-default-vdir viewKey))
        basis    (math:view-basis vdir)
        xAx      (car basis)
        yAx      (cadr basis)
        zAx      (caddr basis)
        col      (stage:view-color viewKey))
  ;; Position arrowhead tip cleanly outside the face corresponding to +vdir
  (setq tipPt
    (cond
      ((= (strcase viewKey) "FRONT")  (list (car center3d) (- (cadr minP) gapOff) (caddr center3d)))
      ((= (strcase viewKey) "BACK")   (list (car center3d) (+ (cadr maxP) gapOff) (caddr center3d)))
      ((= (strcase viewKey) "RIGHT")  (list (+ (car maxP) gapOff) (cadr center3d) (caddr center3d)))
      ((= (strcase viewKey) "LEFT")   (list (- (car minP) gapOff) (cadr center3d) (caddr center3d)))
      ((= (strcase viewKey) "TOP")    (list (car center3d) (cadr center3d) (+ (caddr maxP) gapOff)))
      ((= (strcase viewKey) "BOTTOM") (list (car center3d) (cadr center3d) (- (caddr minP) gapOff)))
      (T (v+ center3d (v* zAx (+ (* 0.62 (vlen (list spanX spanY spanZ))) gapOff))))
    )
  )
  (setq blkName (stage:make-view-arrow-def doc code viewKey arrowLen col)
        meta    (list
                  (cons 'owner         ownerHandle)
                  (cons 'kind          "VIEW")
                  (cons 'code          code)
                  (cons 'view-key      (strcase viewKey))
                  (cons 'parent-handle "")
                  (cons 'raw-name      rawName)
                  (cons 'members-csv   membersCsv)
                  (cons 'base-hw       arrowLen)
                  (cons 'base-hh       arrowLen)
                  (cons 'mag           1.0)
                  (cons 'color-idx     0)
                  (cons 'anchor-3d     center3d)
                  (cons 'aux-vec       vdir)))
  (stage:place-gizmo-block mspace blkName tipPt xAx yAx zAx meta)
)

;; Place a colored semi-transparent 3D section plane for any secSpec ('X | 'Y | 'Z | 'CUSTOM | 'PLANE)
(defun stage:spawn-section-plane (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                                  code secSpec colorIdx /
                                  spanX spanY spanZ planeInfo vdir p0 basis xAx yAx zAx
                                  hw hh col blkName axStr meta)
  (setq spanX     (max 10.0 (- (car maxP)   (car minP)))
        spanY     (max 10.0 (- (cadr maxP)  (cadr minP)))
        spanZ     (max 10.0 (- (caddr maxP) (caddr minP)))
        planeInfo (sec:resolve-plane secSpec center3d)
        vdir      (car planeInfo)
        p0        (cadr planeInfo)
        basis     (math:view-basis vdir)
        xAx       (car basis)
        yAx       (cadr basis)
        zAx       (caddr basis)
        axStr     (strcase (vl-princ-to-string (cdr (assoc 'axis secSpec))))
        col       (stage:section-color colorIdx))
  ;; Compute generous plane half-extents framing the assembly cleanly in its cut plane
  (setq hw (* 0.60 (+ (* spanX (abs (car xAx)))
                      (* spanY (abs (cadr xAx)))
                      (* spanZ (abs (caddr xAx)))))
        hh (* 0.60 (+ (* spanX (abs (car yAx)))
                      (* spanY (abs (cadr yAx)))
                      (* spanZ (abs (caddr yAx))))))
  (setq hw (max 25.0 hw)
        hh (max 25.0 hh))
  (setq blkName (stage:make-section-plane-def doc code hw hh col)
        meta    (list
                  (cons 'owner         ownerHandle)
                  (cons 'kind          "SECTION")
                  (cons 'code          code)
                  (cons 'view-key      axStr)
                  (cons 'parent-handle "")
                  (cons 'raw-name      rawName)
                  (cons 'members-csv   membersCsv)
                  (cons 'base-hw       hw)
                  (cons 'base-hh       hh)
                  (cons 'mag           1.0)
                  (cons 'color-idx     colorIdx)
                  (cons 'anchor-3d     center3d)
                  (cons 'aux-vec       vdir)))
  (stage:place-gizmo-block mspace blkName p0 xAx yAx zAx meta)
)

;; Place a Detail Frame embedded directly on a Section Plane's surface, following its exact direction!
(defun stage:spawn-embedded-detail (doc mspace secObj hitPt3d code hw hh shape mag /
                                    secMeta secXf secP0 secX secY secZ secHW secHH
                                    proj uOff vOff snapPt colorIdx col blkName meta)
  (setq secMeta  (stage:read-meta secObj)
        secXf    (stage:read-blk-transform secObj)
        secP0    (cdr (assoc 'p0 secXf))
        secX     (cdr (assoc 'x-ax secXf))
        secY     (cdr (assoc 'y-ax secXf))
        secZ     (cdr (assoc 'z-ax secXf))
        secHW    (* (cdr (assoc 'base-hw secMeta)) (cdr (assoc 'sx secXf)))
        secHH    (* (cdr (assoc 'base-hh secMeta)) (cdr (assoc 'sy secXf)))
        colorIdx (cdr (assoc 'color-idx secMeta))
        col      (stage:section-color colorIdx)
        hw       (max 8.0 (min (* 0.85 secHW) (float hw)))
        hh       (max 8.0 (min (* 0.85 secHH) (float hh)))
        proj     (stage:project-point-to-plane hitPt3d secP0 secX secY secZ)
        uOff     (max (- hw secHW) (min (- secHW hw) (nth 1 proj)))
        vOff     (max (- hh secHH) (min (- secHH hh) (nth 2 proj)))
        ;; Embedded on the section plane surface (+0.5mm visual offset along viewing normal to avoid Z-fighting)
        snapPt   (v+ secP0 (v+ (v* secX uOff) (v+ (v* secY vOff) (v* secZ 0.5)))))
  (setq blkName (stage:make-detail-frame-def doc code hw hh shape mag col)
        meta    (list
                  (cons 'owner         (cdr (assoc 'owner secMeta)))
                  (cons 'kind          "DETAIL")
                  (cons 'code          code)
                  (cons 'view-key      (if (= shape 'CIRCLE) "CIRCLE" "BOX"))
                  (cons 'parent-handle (vla-get-Handle secObj))
                  (cons 'raw-name      (cdr (assoc 'raw-name secMeta)))
                  (cons 'members-csv   (cdr (assoc 'members-csv secMeta)))
                  (cons 'base-hw       hw)
                  (cons 'base-hh       hh)
                  (cons 'mag           (float mag))
                  (cons 'color-idx     colorIdx)
                  (cons 'anchor-3d     (cdr (assoc 'anchor-3d secMeta)))
                  (cons 'aux-vec       secZ)))
  (stage:place-gizmo-block mspace blkName snapPt secX secY secZ meta)
)

;; Snap an existing detail frame BlockReference flush onto its parent section plane's live surface,
;; preserving its EXACT handle and any user X/Y scaling, while strictly following parent section direction!
(defun stage:snap-detail-to-section (detObj detMeta detXf secP0 secX secY secZ secHW secHH /
                                     detP0 effSx effSy effHW effHH proj uOff vOff snapPt)
  (setq detP0  (cdr (assoc 'p0 detXf))
        effSx  (cdr (assoc 'sx detXf))
        effSy  (cdr (assoc 'sy detXf))
        effHW  (* (cdr (assoc 'base-hw detMeta)) effSx)
        effHH  (* (cdr (assoc 'base-hh detMeta)) effSy)
        proj   (stage:project-point-to-plane detP0 secP0 secX secY secZ)
        uOff   (max (- (min effHW secHW) secHW) (min (- secHW (min effHW secHW)) (nth 1 proj)))
        vOff   (max (- (min effHH secHH) secHH) (min (- secHH (min effHH secHH)) (nth 2 proj)))
        snapPt (v+ secP0 (v+ (v* secX uOff) (v+ (v* secY vOff) (v* secZ 0.5)))))
  ;; Reset to WCS identity with exact user scale, then transform cleanly onto section plane surface
  (vl-catch-all-apply 'vla-put-Normal         (list detObj (vlax-3d-point 0.0 0.0 1.0)))
  (vl-catch-all-apply 'vla-put-Rotation       (list detObj 0.0))
  (vl-catch-all-apply 'vla-put-XScaleFactor   (list detObj effSx))
  (vl-catch-all-apply 'vla-put-YScaleFactor   (list detObj effSy))
  (vl-catch-all-apply 'vla-put-ZScaleFactor   (list detObj 1.0))
  (vl-catch-all-apply 'vla-put-InsertionPoint (list detObj (vlax-3d-point 0.0 0.0 0.0)))
  (vl-catch-all-apply 'vla-TransformBy        (list detObj (stage:basis-to-world-tmatrix snapPt secX secY secZ)))
  (list snapPt effHW effHH)
)

;; Rotate an existing Section Plane BlockReference 180 deg around its own local Y axis at p0
;; (flips viewing direction cleanly while keeping +Z/up orientation upright and handle intact!)
(defun stage:flip-section-obj (secObj / xf p0 xAx yAx zAx sx sy sz newX newZ)
  (setq xf   (stage:read-blk-transform secObj)
        p0   (cdr (assoc 'p0 xf))
        xAx  (cdr (assoc 'x-ax xf))
        yAx  (cdr (assoc 'y-ax xf))
        zAx  (cdr (assoc 'z-ax xf))
        sx   (cdr (assoc 'sx xf))
        sy   (cdr (assoc 'sy xf))
        sz   (cdr (assoc 'sz xf))
        newX (v* xAx -1.0)
        newZ (v* zAx -1.0))
  (vl-catch-all-apply 'vla-put-Normal         (list secObj (vlax-3d-point 0.0 0.0 1.0)))
  (vl-catch-all-apply 'vla-put-Rotation       (list secObj 0.0))
  (vl-catch-all-apply 'vla-put-XScaleFactor   (list secObj sx))
  (vl-catch-all-apply 'vla-put-YScaleFactor   (list secObj sy))
  (vl-catch-all-apply 'vla-put-ZScaleFactor   (list secObj sz))
  (vl-catch-all-apply 'vla-put-InsertionPoint (list secObj (vlax-3d-point 0.0 0.0 0.0)))
  (vl-catch-all-apply 'vla-TransformBy        (list secObj (stage:basis-to-world-tmatrix p0 newX yAx newZ)))
  T
)

;; Convert a live Section Plane gizmo's world transform into a canonical secSpec for 04_A2D_Section_Engine
(defun stage:xform-to-sec-spec (code secXf spanMax / p0 xAx zAx zx zy zz halfLen tVec p1 p2)
  (setq p0      (cdr (assoc 'p0 secXf))
        xAx     (cdr (assoc 'x-ax secXf))
        zAx     (vnorm (cdr (assoc 'z-ax secXf)))
        zx      (car zAx)
        zy      (cadr zAx)
        zz      (caddr zAx)
        halfLen (* 0.65 (max 50.0 spanMax)))
  (cond
    ;; Aligned with +X or -X
    ((> (abs zx) 0.9995)
      (list (cons 'label code) (cons 'axis 'X) (cons 'coord (car p0)) (cons 'flip (< zx 0.0))
            (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; Aligned with -Y or +Y
    ((> (abs zy) 0.9995)
      (list (cons 'label code) (cons 'axis 'Y) (cons 'coord (cadr p0)) (cons 'flip (> zy 0.0))
            (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; Aligned with +Z or -Z (Horizontal Plan Cut)
    ((> (abs zz) 0.9995)
      (list (cons 'label code) (cons 'axis 'Z) (cons 'coord (caddr p0)) (cons 'flip (< zz 0.0))
            (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; Vertical angled cut (rotated in XY) -> exact CUSTOM 2-point cut (draws angled cutline on TOP!)
    ((< (abs zz) 0.02)
      (setq tVec (vnorm (list zy (- zx) 0.0))
            p1   (v- p0 (v* tVec halfLen))
            p2   (v+ p0 (v* tVec halfLen)))
      (list (cons 'label code) (cons 'axis 'CUSTOM) (cons 'coord 0.0) (cons 'flip nil)
            (cons 'p1 p1) (cons 'p2 p2) (cons 'p0 p0) (cons 'vdir zAx))
    )
    ;; General 3D tilted plane -> exact ACIS PLANE cut
    (T
      (list (cons 'label code) (cons 'axis 'PLANE) (cons 'coord 0.0) (cons 'flip nil)
            (cons 'p0 p0) (cons 'vdir zAx))
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: INTERACTIVE STAGING COMMANDS (A2D-STAGE, A2D-ADD-SEC, A2D-ADD-DET,
;;;            A2D-FLIP-SEC, A2D-ADD-VIEW, A2D-CLEAR-STAGE)
;;; ----------------------------------------------------------------------------

;; Partition selected 3D entities into assembly jobs (reusing A2D-AUTO loose-solid clustering)
(defun stage:partition-selection (allSelected / blkList looseList vlaObj dwgBase solidsName
                                                jobList clusters cIdx grp grpName)
  (setq blkList nil looseList nil)
  (foreach vlaObj allSelected
    (if (util:live-vla-p vlaObj)
      (if (= (vla-get-ObjectName vlaObj) "AcDbBlockReference")
        (setq blkList   (cons vlaObj blkList))
        (setq looseList (cons vlaObj looseList))
      )
    )
  )
  (setq blkList    (reverse blkList)
        looseList  (reverse looseList)
        dwgBase    (vl-filename-base (getvar "DWGNAME"))
        solidsName (if (and dwgBase (/= dwgBase "")) dwgBase "SOLIDS_ASM")
        jobList    nil)
  (foreach vlaObj blkList
    (setq jobList
      (cons (list 'BLOCK
                  (list vlaObj)
                  (vla-get-EffectiveName vlaObj)
                  (vla-get-Handle vlaObj))
            jobList))
  )
  (setq jobList (reverse jobList))
  (if looseList
    (if (and (= (a2d:cfg-or 'auto-cluster-loose 1) 1) (> (length looseList) 1))
      (progn
        (setq clusters (algo:cluster-loose-solids looseList (a2d:cfg-or 'cluster-gap-ratio 0.35))
              cIdx 1)
        (foreach grp clusters
          (setq grpName (if (= (length clusters) 1) solidsName (strcat solidsName "_ASM" (itoa cIdx))))
          (setq jobList
            (append jobList
              (list (list 'SOLIDS grp grpName (strcat "GRP_" (vla-get-Handle (car grp)))))))
          (setq cIdx (1+ cIdx))
        )
      )
      (setq jobList
        (append jobList
          (list (list 'SOLIDS looseList solidsName (strcat "GRP_" (vla-get-Handle (car looseList)))))))
    )
  )
  jobList
)

;; Delete all staging gizmos for a specific owner handle (or all owners if nil)
(defun stage:clear-owner-gizmos (ownerHandleOrNil / gizmos g cnt)
  (setq gizmos (stage:collect-gizmos ownerHandleOrNil nil)
        cnt    0)
  (foreach g gizmos
    (util:safe-delete (cdr (assoc 'obj g)))
    (setq cnt (1+ cnt))
  )
  cnt
)

;; Helper: Find next sequential number for a gizmo kind on an assembly
(defun stage:next-code-num (ownerHandle kindStr / gizmos maxN g n)
  (setq gizmos (stage:collect-gizmos ownerHandle kindStr)
        maxN   0)
  (foreach g gizmos
    (setq n (stage:parse-code-num (cdr (assoc 'code (cdr (assoc 'meta g))))))
    (if (and (< n 999) (> n maxN)) (setq maxN n))
  )
  (1+ maxN)
)

;; Helper: Find staged assembly closest to a 3D point (or the single staged assembly)
(defun stage:pick-staged-owner-near (pt3dOrNil / gizmos ownersMap g meta own anc bestOwn bestD d item)
  (setq gizmos (stage:collect-gizmos nil nil)
        ownersMap nil)
  (foreach g gizmos
    (setq meta (cdr (assoc 'meta g))
          own  (cdr (assoc 'owner meta)))
    (if (not (assoc own ownersMap))
      (setq ownersMap (cons (cons own meta) ownersMap))
    )
  )
  (cond
    ((null ownersMap) nil)
    ((= (length ownersMap) 1) (car ownersMap))
    ((null pt3dOrNil) (car ownersMap))
    (T
      (setq bestOwn (car ownersMap) bestD 1e30)
      (foreach item ownersMap
        (setq anc (cdr (assoc 'anchor-3d (cdr item)))
              d   (vlen (v- pt3dOrNil anc)))
        (if (< d bestD) (setq bestD d bestOwn item))
      )
      bestOwn
    )
  )
)

;; Auto-seed DBSCAN micro-feature detail frames directly onto staged section planes
(defun stage:seed-kde-details-on-sections (doc mspace secObjs features minP maxP /
                                           detNum sObj secMeta secXf secP0 secX secY secZ
                                           secHW secHH solidFeats spanMax slabTol pts idx
                                           f c proj sDist uOff vOff eps clusters cl
                                           minU maxU minV maxV p cu cv hw hh hit3d)
  (setq solidFeats (vl-remove-if-not (function (lambda (f) (cdr (assoc 'is-solid f)))) features)
        spanMax    (max 10.0 (- (car maxP) (car minP)) (- (cadr maxP) (cadr minP)) (- (caddr maxP) (caddr minP)))
        slabTol    (* 0.16 spanMax)
        detNum     1)
  (foreach sObj secObjs
    (if (util:live-vla-p sObj)
      (progn
        (setq secMeta (stage:read-meta sObj)
              secXf   (stage:read-blk-transform sObj)
              secP0   (cdr (assoc 'p0 secXf))
              secX    (cdr (assoc 'x-ax secXf))
              secY    (cdr (assoc 'y-ax secXf))
              secZ    (cdr (assoc 'z-ax secXf))
              secHW   (cdr (assoc 'base-hw secMeta))
              secHH   (cdr (assoc 'base-hh secMeta))
              pts     nil
              idx     0)
        ;; Collect small/micro solid centers near this section plane
        (foreach f solidFeats
          (if (<= (cdr (assoc 'size f)) (* (a2d:cfg-or 'micro-ratio 0.22) spanMax))
            (progn
              (setq c     (cdr (assoc 'center f))
                    proj  (stage:project-point-to-plane c secP0 secX secY secZ)
                    uOff  (nth 1 proj)
                    vOff  (nth 2 proj)
                    sDist (nth 3 proj))
              (if (<= (abs sDist) slabTol)
                (setq pts (cons (list idx uOff vOff) pts)
                      idx (1+ idx))
              )
            )
          )
        )
        (if (>= (length pts) (a2d:cfg-or 'dbscan-minpts 3))
          (progn
            (setq eps      (max 15.0 (* (a2d:cfg-or 'dbscan-eps-ratio 0.12) (* 2.0 (max secHW secHH))))
                  clusters (math:dbscan-2d-hashed pts eps (a2d:cfg-or 'dbscan-minpts 3)))
            (foreach cl clusters
              (if (<= detNum (a2d:cfg-or 'max-details 3))
                (progn
                  (setq minU 1e30 maxU -1e30 minV 1e30 maxV -1e30)
                  (foreach p cl
                    (setq minU (min minU (cadr p)) maxU (max maxU (cadr p))
                          minV (min minV (caddr p)) maxV (max maxV (caddr p)))
                  )
                  (setq cu    (* 0.5 (+ minU maxU))
                        cv    (* 0.5 (+ minV maxV))
                        hw    (max (* 0.14 (min secHW secHH)) (+ (* 0.5 (- maxU minU)) (* 0.04 spanMax)))
                        hh    (max (* 0.14 (min secHW secHH)) (+ (* 0.5 (- maxV minV)) (* 0.04 spanMax)))
                        hit3d (v+ secP0 (v+ (v* secX cu) (v* secY cv))))
                  (stage:spawn-embedded-detail doc mspace sObj hit3d
                    (stage:fmt-code "D" detNum) hw hh
                    (if (= (strcase (vl-princ-to-string (a2d:cfg-or 'detail-shape "BOX"))) "CIRCLE") 'CIRCLE 'BOX)
                    (a2d:cfg-or 'detail-default-mag 3.0))
                  (setq detNum (1+ detNum))
                )
              )
            )
          )
        )
      )
    )
  )
  (1- detNum)
)

;; Shared staging pipeline for a list of selected 3D VLA objects (used by STEP import,
;; fallback Model Space selection, and A2S-NEW).
(defun stage:stage-vla-selection (doc mspace allSelected /
                                  oldCmd oldOs oldLay jobList seedKw
                                  r2lDlgRes existMtRec existMtPlain existMtPos existMtH r2lPlaced
                                  existCfgRec r2lStackPos jobR2lEntries jobR2lRows jobR2lSettings jobR2lTol
                                  jobAfRes jobAfGen jobAfMerge jobAfBuilt
                                  job entVlaList rawName ownerHandle membersCsv obj
                                  decomp allTemp featData features asmBB minP maxP center3d
                                  vIdx vk sIdx secList secSpec secObjs nDet totalAsms)
  (setq oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))
  (initget "Baseline AutoKDE")
  (setq seedKw (getkword "\n[A2D-STAGE] Section & Detail seeding [Baseline/AutoKDE] <Baseline>: "))
  (if (or (null seedKw) (= seedKw "")) (setq seedKw "Baseline"))

  (setq jobList   (stage:partition-selection allSelected)
        totalAsms 0
        r2lPlaced 0)

  ;; Check if any selected assembly already has an editable R2L MText (for fallback pre-load)
  (setq existMtPlain nil)
  (if (fboundp 'a2d:r2l-find-owner-mtext)
    (foreach job jobList
      (if (and (null existMtPlain)
               (setq existMtRec (a2d:r2l-find-owner-mtext (nth 3 job))))
        (setq existMtPlain (a2d:r2l-read-mtext-plain (cdr (assoc 'obj existMtRec))))
      )
    )
  )

  ;; Prompt RGB-to-Layer input ONCE before mutating drawing (Apply / Skip / Cancel)
  (setq r2lDlgRes
    (cond
      ((fboundp '_R2L:ShowDialogForEnts)
       (_R2L:ShowDialogForEnts 'STAGE existMtPlain nil allSelected))
      ((fboundp '_R2L:ShowDialogEx)
       (_R2L:ShowDialogEx 'STAGE existMtPlain nil))
      (T 'SKIP)
    )
  )

  (if (null r2lDlgRes)
    (princ "\n[A2D-STAGE] Cancelled.")
    (progn
      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (setvar "CTAB"    "Model")
      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
      (draft:ensure-layers doc)

      ;; Ensure A2D-STAGE layer is ON, Thawed, and Unlocked
      (vl-catch-all-apply
        (function (lambda ( / layObj)
          (setq layObj (vla-Item (vla-get-Layers doc) (a2d:layer-name "STAGE")))
          (vla-put-LayerOn layObj :vlax-true)
          (vla-put-Freeze  layObj :vlax-false)
          (vla-put-Lock    layObj :vlax-false))))

      (if (> (length jobList) 1)
        (geom:separate-overlapping-jobs jobList)
      )

      (foreach job jobList
        (setq entVlaList  (nth 1 job)
              rawName     (nth 2 job)
              ownerHandle (nth 3 job)
              membersCsv  (stage:handles-csv entVlaList))

        ;; Capture existing R2L MText pos/height before clearing gizmos (Skip preserves existing MText!)
        (setq existMtRec (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext ownerHandle) nil)
              existMtPos (if existMtRec
                           (util:variant-safearray->list
                             (vl-catch-all-apply 'vla-get-InsertionPoint (list (cdr (assoc 'obj existMtRec)))))
                           nil)
              existMtH   (if existMtRec
                           (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj existMtRec))))
                           nil))
        (if (vl-catch-all-error-p existMtH) (setq existMtH nil))

        ;; If already staged, replace 3D gizmos cleanly (leaves any existing R2L MText intact on Skip)
        (stage:clear-owner-gizmos ownerHandle)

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
            (setq minP     (car asmBB)
                  maxP     (cadr asmBB)
                  center3d (v* (v+ minP maxP) 0.5)
                  totalAsms (1+ totalAsms))

            ;; 0. Stamp exact 3D staging origin (full transform) on source entities for A2B/A2BR guard
            (stage:stamp-assembly-origin ownerHandle entVlaList center3d)

            ;; 1. Always place all 7 standard Elevation Arrows (E01..E07)
            (setq vIdx 1)
            (foreach vk '("FRONT" "TOP" "RIGHT" "LEFT" "BACK" "BOTTOM" "ISO")
              (stage:spawn-view-arrow doc mspace ownerHandle rawName membersCsv
                minP maxP center3d (stage:fmt-code "E" vIdx) vk nil)
              (setq vIdx (1+ vIdx))
            )

            ;; 2. Place Section Planes (S01, S02...)
            (setq secList
              (if (= seedKw "AutoKDE")
                (progn
                  (setq secList (algo:detect-sections features minP maxP))
                  (if (null secList)
                    (list (list (cons 'axis 'X) (cons 'coord (car center3d))  (cons 'flip nil))
                          (list (cons 'axis 'Y) (cons 'coord (cadr center3d)) (cons 'flip nil)))
                    secList
                  )
                )
                ;; Clean fixed baseline: 1 center X section (S01) + 1 center Y section (S02)
                (list (list (cons 'axis 'X) (cons 'coord (car center3d))  (cons 'flip nil))
                      (list (cons 'axis 'Y) (cons 'coord (cadr center3d)) (cons 'flip nil)))
              )
            )
            (setq sIdx 1 secObjs nil)
            (foreach secSpec secList
              (setq secObjs
                (cons (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                        minP maxP center3d (stage:fmt-code "S" sIdx) secSpec (1- sIdx))
                      secObjs))
              (setq sIdx (1+ sIdx))
            )
            (setq secObjs (reverse secObjs))

            ;; 3. Optional AutoKDE embedded detail frames on those section planes
            (setq nDet 0)
            (if (= seedKw "AutoKDE")
              (setq nDet (stage:seed-kde-details-on-sections doc mspace secObjs features minP maxP))
            )

            ;; 4. Always place (or preserve existing) editable Assembly Drawing Settings card (top-right)
            (setq existCfgRec (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext ownerHandle) nil))
            (if (and (null existCfgRec) (fboundp 'a2d:cfg-spawn-mtext))
              (a2d:cfg-spawn-mtext doc mspace ownerHandle rawName membersCsv
                minP maxP center3d *A2D-CFG* nil nil)
            )

            ;; 5. Place editable RGB-to-Layer MText card stacked directly below Assembly Settings (if Apply)
            (setq jobR2lRows nil)
            (if (and (listp r2lDlgRes) (fboundp 'a2d:r2l-spawn-mtext))
              (progn
                (setq jobR2lRows     (nth 0 r2lDlgRes)
                      jobR2lEntries  (nth 5 r2lDlgRes)
                      jobR2lSettings (nth 6 r2lDlgRes)
                      jobR2lTol      (if (fboundp '_R2L:SettingGet)
                                       (_R2L:SettingGet jobR2lSettings "RGB_TOLERANCE" 0)
                                       0))
                (if (and (fboundp '_R2L:SettingGet)
                         (_R2L:SettingGet jobR2lSettings "AUTO_FILL_MISSING" nil)
                         (fboundp '_R2L:RunAutoFillScan)
                         entVlaList)
                  (progn
                    (setq jobAfRes (_R2L:RunAutoFillScan
                                     doc entVlaList (nth 1 r2lDlgRes) jobR2lRows
                                     (mapcar '(lambda (r) (strcase (nth 0 r))) jobR2lRows)
                                     T T T jobR2lTol)
                          jobAfGen (nth 0 jobAfRes))
                    (if jobAfGen
                      (progn
                        (setq jobR2lEntries (_R2L:AppendRowsToEntries jobR2lEntries jobAfGen)
                              jobAfMerge    (if (and (numberp jobR2lTol) (> jobR2lTol 0) (fboundp '_R2L:MergeEntriesByTolerance))
                                              (_R2L:MergeEntriesByTolerance jobR2lEntries jobR2lTol)
                                              (list jobR2lEntries 0))
                              jobR2lEntries (nth 0 jobAfMerge)
                              jobAfBuilt    (_R2L:BuildTables jobR2lEntries)
                              jobR2lRows    (nth 0 jobAfBuilt))
                      )
                    )
                  )
                )
                (setq r2lStackPos
                  (cond
                    (existMtPos existMtPos)
                    ((fboundp 'a2d:cfg-next-stack-point) (a2d:cfg-next-stack-point ownerHandle minP maxP))
                    (T nil)
                  )
                )
                (a2d:r2l-spawn-mtext doc mspace ownerHandle rawName membersCsv
                  minP maxP center3d jobR2lEntries jobR2lSettings r2lStackPos existMtH)
                (setq r2lPlaced (1+ r2lPlaced))
              )
            )

            (princ (strcat "\n[A2D-STAGE] Staged [" rawName "]: 7 Elevations (E01-E07), "
                           (itoa (length secObjs)) " Section(s)"
                           (if (> nDet 0) (strcat ", " (itoa nDet) " Embedded Detail(s)") "")
                           ", CFG MText" (if existCfgRec " (preserved)" "")
                           (cond
                             ((listp r2lDlgRes)
                              (strcat ", R2L MText (" (itoa (length jobR2lRows)) " layers)"))
                             (existMtRec ", R2L MText (preserved)")
                             (T ""))
                           "."))
          )
        )
      )

      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
      (princ (strcat "\n[A2D-STAGE OK] " (itoa totalAsms)
                     " assembly(s) staged on layer A2D-STAGE."
                     "\n  Edit freely: MOVE / ROTATE / COPY / ERASE / SCALE (double-click CFG or R2L MText to edit)"
                     "\n  1-Click helpers: A2S (Replace STEP) | A2S-NEW (+STEP) | A2S-SYNC (Reload All) | A2SEC | A2DET | A2FLIP | A2VIEW | A2CFG | A2R2L | A2ORG | A2B"))
    )
  )
)

;; Import a brand-new STEP / 3D CAD file, prompt for insertion point (Enter = 0,0,0),
;; and immediately stage it through the full A2S pipeline.
(defun stage:import-and-stage-new-step (doc mspace filePath /
                                        insPtUcs insPtWcs res newHandle blkName fileName syncedStr
                                        nestedCnt en blkObj)
  (if (not (fboundp 'CadSetup:StepImportOrReplace))
    (progn
      (princ "\n[A2S-STEP ERR] DotNet_StepLink is not loaded. Run DNB (DOTNET-BUILD) or reload Autorun.lsp.")
      nil
    )
    (progn
      (setvar "CTAB" "Model")
      (setq insPtUcs (getpoint "\n[A2S-STEP] Specify insertion point <0,0,0>: ")
            insPtWcs (if insPtUcs (trans insPtUcs 1 0) '(0.0 0.0 0.0)))
      (a2d:undo-start doc)
      (setq res (vl-catch-all-apply 'CadSetup:StepImportOrReplace (list filePath nil insPtWcs)))
      (a2d:undo-end doc)
      (if (or (vl-catch-all-error-p res) (not (listp res)) (/= (car res) "OK"))
        (progn
          (princ (strcat "\n[A2S-STEP ERR] "
                         (cond
                           ((vl-catch-all-error-p res) (vl-catch-all-error-message res))
                           ((and (listp res) (cadr res)) (vl-princ-to-string (cadr res)))
                           (T "Failed to import STEP file."))))
          nil
        )
        (progn
          (setq newHandle (nth 1 res)
                blkName   (nth 2 res)
                fileName  (nth 3 res)
                syncedStr (nth 4 res)
                nestedCnt (nth 6 res)
                en        (handent newHandle)
                blkObj    (if en (vl-catch-all-apply 'vlax-ename->vla-object (list en)) nil))
          (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
          (princ (strcat "\n[A2S-STEP OK] Imported \"" fileName "\" as block [" blkName
                         "] (Synced: " syncedStr
                         (if (> nestedCnt 0) (strcat ", " (itoa nestedCnt) " shared nested block(s) updated") "")
                         ")."))
          (if (util:live-vla-p blkObj)
            (stage:stage-vla-selection doc mspace (list blkObj))
            (princ "\n[A2S-STEP ERR] Imported block handle could not be resolved.")
          )
          T
        )
      )
    )
  )
)

;; ============================================================================
;; CRASH RECOVERY & BLACKBOARD SYSVAR GUARD (A2D-RECOVER / A2REC)
;; Persists true pre-build sysvars on AutoCAD blackboard so even an uncatchable
;; C++ 0xC0000005 exception cannot leave SYSVARMONITOR corrupted or temp solids
;; stacked on top of your 3D model!
;; ============================================================================
(defun stage:sysvar-snapshot-save ( / cur)
  ;; Only snapshot if not already holding an unrecovered pre-crash snapshot!
  (if (null (vl-bb-ref '*A2D-BB-SYSVARS*))
    (progn
      (setq cur (list
                  (cons "CMDECHO"        (getvar "CMDECHO"))
                  (cons "OSMODE"         (getvar "OSMODE"))
                  (cons "NOMUTT"         (getvar "NOMUTT"))
                  (cons "XCLIPFRAME"     (getvar "XCLIPFRAME"))
                  (cons "PSLTSCALE"      (getvar "PSLTSCALE"))
                  (cons "LAYOUTREGENCTL" (getvar "LAYOUTREGENCTL"))
                  (cons "CLAYER"         (getvar "CLAYER"))))
      (vl-bb-set '*A2D-BB-SYSVARS* cur)
    )
  )
  (vl-bb-ref '*A2D-BB-SYSVARS*)
)

(defun stage:sysvar-snapshot-restore ( / saved pair k v restored)
  (setq saved    (vl-bb-ref '*A2D-BB-SYSVARS*)
        restored 0)
  (if (listp saved)
    (foreach pair saved
      (setq k (car pair) v (cdr pair))
      (cond
        ((= k "CLAYER")
          (if (and (= (type v) 'STR) (/= v "") (tblsearch "LAYER" v))
            (progn (vl-catch-all-apply 'setvar (list k v)) (setq restored (1+ restored)))
          )
        )
        ((numberp v)
          (vl-catch-all-apply 'setvar (list k v))
          (setq restored (1+ restored))
        )
      )
    )
  )
  (vl-bb-set '*A2D-BB-SYSVARS* nil)
  restored
)

;; Sweep all leaked temp debris (_A2D_TEMP_WORK, A2D_TEMP_DEBRIS, PV-*/PH-*, _A2D_SCRATCH_*)
;; and restore sysvars, locked layers, and config stack. Silent when nothing was leaked.
(defun stage:recover-session (doc silentP / swept netRes ss i ent vlaObj layRec lName toDel layEnt
                                            sLay sysRestored lockRestored cfgPopped hadDebris)
  (setq swept        0
        sysRestored  0
        lockRestored 0
        cfgPopped    0)

  ;; 1. Restore blackboard sysvars if a prior crash left a dangling snapshot
  (if (vl-bb-ref '*A2D-BB-SYSVARS*)
    (setq sysRestored (stage:sysvar-snapshot-restore))
  )

  ;; 2. Flush any stuck *A2D-STAGE-CFG-STACK* entries
  (while (and (boundp '*A2D-STAGE-CFG-STACK*) *A2D-STAGE-CFG-STACK* (fboundp 'a2d:cfg-restore-scoped))
    (a2d:cfg-restore-scoped)
    (setq cfgPopped (1+ cfgPopped))
  )

  ;; 3. Restore any layers left unlocked by an aborted build
  (if (and (boundp '*A2D-BUILD-LOCKED-LAYERS*) *A2D-BUILD-LOCKED-LAYERS*)
    (progn
      (setq lockRestored (length *A2D-BUILD-LOCKED-LAYERS*))
      (stage:restore-layer-locks doc *A2D-BUILD-LOCKED-LAYERS*)
      (setq *A2D-BUILD-LOCKED-LAYERS* nil)
    )
  )

  ;; 4. Delete tracked in-memory temp lists first
  (foreach vlaObj *A2D-SOLPROF-TMP*
    (if (util:live-vla-p vlaObj) (progn (util:safe-delete vlaObj) (setq swept (1+ swept))))
  )
  (setq *A2D-SOLPROF-TMP* nil)
  (foreach vlaObj *A2D-TEMP-ENTS*
    (if (util:live-vla-p vlaObj) (progn (util:safe-delete vlaObj) (setq swept (1+ swept))))
  )
  (setq *A2D-TEMP-ENTS* nil)

  ;; 5. Fast .NET sweep of _A2D_TEMP_WORK, A2D_TEMP_DEBRIS XRecord, PV-*/PH-*, and _A2D_SCRATCH_* layouts
  (if (fboundp 'CadSetup:A2dSweepTempDebris)
    (progn
      (setq netRes (vl-catch-all-apply 'CadSetup:A2dSweepTempDebris nil))
      (if (and (not (vl-catch-all-error-p netRes)) (numberp netRes))
        (setq swept (+ swept netRes))
      )
    )
    ;; Pure-LISP fallback sweep if .NET is not loaded
    (progn
      (setq ss (ssget "_X" '((410 . "Model") (8 . "_A2D_TEMP_WORK,PV-*,PH-*"))))
      (if ss
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent    (ssname ss i)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p vlaObj)
              (progn (util:safe-delete vlaObj) (setq swept (1+ swept)))
            )
            (setq i (1+ i))
          )
        )
      )
      (setq sLay (if (fboundp 'sheet:find-layout) (sheet:find-layout "_A2D_SCRATCH_STAGE") nil))
      (if (util:live-vla-p sLay)
        (progn
          (vl-catch-all-apply 'setvar (list "CTAB" "Model"))
          (util:safe-delete sLay)
          (setq swept (1+ swept))
        )
      )
    )
  )

  ;; 6. Purge empty _A2D_TEMP_WORK / PV-* / PH-* layers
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

  ;; 7. Ensure CTAB is never stranded on a scratch tab
  (if (wcmatch (strcase (getvar "CTAB")) "_A2D_SCRATCH*")
    (vl-catch-all-apply 'setvar (list "CTAB" "Model"))
  )

  (setq hadDebris (or (> swept 0) (> sysRestored 0) (> lockRestored 0) (> cfgPopped 0)))
  (if (or (not silentP) hadDebris)
    (princ (strcat "\n[A2D-RECOVER] "
                   (if hadDebris
                     (strcat "Cleaned " (itoa swept) " temp item(s)"
                             (if (> sysRestored 0) (strcat ", restored " (itoa sysRestored) " sysvar(s)") "")
                             (if (> lockRestored 0) (strcat ", restored " (itoa lockRestored) " layer lock(s)") "")
                             (if (> cfgPopped 0) (strcat ", flushed " (itoa cfgPopped) " cfg frame(s)") "")
                             ".")
                     "Session is clean (no leaked temp debris or corrupted sysvars).")))
  )
  hadDebris
)

(defun c:A2D-RECOVER ( / doc)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (stage:recover-session doc nil)
  (princ)
)
(defun c:A2REC () (c:A2D-RECOVER))

;; ============================================================================
;; COMMAND 1: A2D-STAGE (Alias: A2S)
;; - Fresh drawing (no staged assemblies): Opens STEP file picker immediately
;;   (Cancel falls back to selecting existing 3D blocks/solids in Model Space).
;; - 1 staged assembly: Opens STEP file picker pre-filled with linked STEP file
;;   to replace the block in-place (Cancel aborts).
;; - Multiple staged assemblies: Pick assembly/gizmo to replace or choose New.
;; ============================================================================
(defun c:A2D-STAGE ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                       stagedOwners targetRec ownerHandle rawName linkInfo defaultPath
                       pickedFile selFilter ss i allSelected obj)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (if (fboundp '_R2L:CleanupAllTempFiles) (_R2L:CleanupAllTempFiles))
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq stagedOwners (stage:collect-staged-owners))

  (cond
    ;; Case 1: Fresh drawing (no staged assemblies yet) -> STEP file picker first, Cancel falls back to Model Space
    ((null stagedOwners)
      (setq pickedFile (stage:pick-step-file "A2S - Select STEP / 3D CAD File to Import" nil))
      (if pickedFile
        (stage:import-and-stage-new-step doc mspace pickedFile)
        (progn
          (setq selFilter '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
          (setq ss (ssget "_I" selFilter))
          (if (null ss)
            (progn
              (princ "\n[A2D-STAGE] STEP dialog cancelled -> Select 3D Block(s) and/or Solid(s) [Enter for all in Model Space]: ")
              (setq ss (ssget selFilter))
              (if (null ss) (setq ss (ssget "_X" selFilter)))
            )
          )
          (if (or (null ss) (= (sslength ss) 0))
            (princ "\n[A2D-STAGE] No 3D Blocks or Solids found in Model Space.")
            (progn
              (setq allSelected nil i 0)
              (while (< i (sslength ss))
                (setq allSelected (cons (vlax-ename->vla-object (ssname ss i)) allSelected)
                      i (1+ i))
              )
              (stage:stage-vla-selection doc mspace (reverse allSelected))
            )
          )
        )
      )
    )

    ;; Case 2: Single staged assembly -> Immediately open STEP picker pre-filled with linked STEP file
    ((= (length stagedOwners) 1)
      (setq targetRec   (car stagedOwners)
            ownerHandle (nth 0 targetRec)
            rawName     (nth 1 targetRec)
            linkInfo    (stage:read-step-link ownerHandle)
            defaultPath (if linkInfo (cdr (assoc 'path linkInfo)) nil)
            pickedFile  (stage:pick-step-file (strcat "A2S - Replace [" rawName "] with STEP / 3D File") defaultPath))
      (if pickedFile
        (stage:replace-staged-step doc ownerHandle rawName pickedFile T)
        (princ "\n[A2D-STAGE] Cancelled.")
      )
    )

    ;; Case 3: Multiple staged assemblies -> Pick which assembly to replace or choose New
    (T
      (setq targetRec (stage:pick-staged-assembly-or-new stagedOwners))
      (cond
        ((null targetRec)
          (princ "\n[A2D-STAGE] Cancelled.")
        )
        ((eq targetRec 'NEW)
          (setq pickedFile (stage:pick-step-file "A2S - Select Additional STEP / 3D CAD File to Import" nil))
          (if pickedFile
            (stage:import-and-stage-new-step doc mspace pickedFile)
            (princ "\n[A2D-STAGE] Cancelled.")
          )
        )
        (T
          (setq ownerHandle (nth 0 targetRec)
                rawName     (nth 1 targetRec)
                linkInfo    (stage:read-step-link ownerHandle)
                defaultPath (if linkInfo (cdr (assoc 'path linkInfo)) nil)
                pickedFile  (stage:pick-step-file (strcat "A2S - Replace [" rawName "] with STEP / 3D File") defaultPath))
          (if pickedFile
            (stage:replace-staged-step doc ownerHandle rawName pickedFile T)
            (princ "\n[A2D-STAGE] Cancelled.")
          )
        )
      )
    )
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S () (c:A2D-STAGE))

;; ============================================================================
;; COMMAND 1B: A2D-STAGE-NEW (Alias: A2S-NEW)
;; Always imports and stages an additional live-linked STEP / 3D CAD assembly.
;; ============================================================================
(defun c:A2D-STAGE-NEW ( / *error* doc mspace oldCmd oldOs oldLay autoActive pickedFile obj)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (if (fboundp '_R2L:CleanupAllTempFiles) (_R2L:CleanupAllTempFiles))
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2S-NEW Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq pickedFile (stage:pick-step-file "A2S-NEW - Select STEP / 3D CAD File to Import" nil))
  (if pickedFile
    (stage:import-and-stage-new-step doc mspace pickedFile)
    (princ "\n[A2S-NEW] Cancelled.")
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S-NEW () (c:A2D-STAGE-NEW))

;; ============================================================================
;; COMMAND 1C: A2D-STEP-SYNC (Alias: A2S-SYNC)
;; Zero-dialog 1-click reload of all live-linked STEP assemblies from disk.
;; ============================================================================
(defun c:A2D-STEP-SYNC ( / *error* doc autoActive stagedOwners linkedList
                           rec ownerHandle rawName linkInfo fPath syncedCnt missCnt failCnt)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        autoActive nil)

  (defun *error* (msg)
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2S-SYNC Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq stagedOwners (stage:collect-staged-owners)
        linkedList   nil)
  (foreach rec stagedOwners
    (if (setq linkInfo (stage:read-step-link (nth 0 rec)))
      (setq linkedList (cons (list (nth 0 rec) (nth 1 rec) linkInfo) linkedList))
    )
  )
  (setq linkedList (reverse linkedList))

  (cond
    ((null stagedOwners)
      (princ "\n[A2S-SYNC] No staged assemblies found. Run A2S to import & stage a STEP file.")
    )
    ((null linkedList)
      (princ "\n[A2S-SYNC] None of the staged assemblies have a saved STEP link. Run A2S to link one.")
    )
    (T
      (setq syncedCnt 0 missCnt 0 failCnt 0)
      (a2d:undo-start doc)
      (foreach rec linkedList
        (setq ownerHandle (nth 0 rec)
              rawName     (nth 1 rec)
              linkInfo    (nth 2 rec)
              fPath       (cdr (assoc 'path linkInfo)))
        (if (and fPath
                 (if (fboundp 'CadSetup:StepFileExists)
                   (CadSetup:StepFileExists fPath)
                   (findfile fPath)))
          (if (stage:replace-staged-step doc ownerHandle rawName fPath nil)
            (setq syncedCnt (1+ syncedCnt))
            (setq failCnt   (1+ failCnt))
          )
          (progn
            (setq missCnt (1+ missCnt))
            (princ (strcat "\n[A2S-SYNC WARN] Missing linked file for [" rawName "]: " (if fPath fPath "<empty>")
                           "  -> Run A2S to browse and re-link."))
          )
        )
      )
      (a2d:undo-end doc)
      (princ (strcat "\n[A2S-SYNC DONE] Synced " (itoa syncedCnt) "/" (itoa (length linkedList))
                     " linked assembly(s)"
                     (if (> missCnt 0) (strcat ", " (itoa missCnt) " missing") "")
                     (if (> failCnt 0) (strcat ", " (itoa failCnt) " failed") "")
                     (if (> syncedCnt 0) " -> Run A2B when ready to update 2D views & sheets." ".")))
    )
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S-SYNC () (c:A2D-STEP-SYNC))

;; ============================================================================
;; COMMAND 2: A2D-ADD-SEC (Alias: A2SEC)
;; Fast 1-click loop to drop new colored section planes (X / Y / Z / 2Point / KDE).
;; ============================================================================
(defun c:A2D-ADD-SEC ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                         curAxis done ptA ptB ownerPair ownerHandle meta rawName membersCsv
                         ents asmBB minP maxP center3d nextN secSpec secObj obj
                         decomp allTemp featData features kdeSecs s)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil
        curAxis    "X"
        done       nil)

  (defun *error* (msg)
    (foreach obj *A2D-TEMP-ENTS* (util:safe-delete obj))
    (setq *A2D-TEMP-ENTS* nil)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-ADD-SEC Error]: " msg))
    )
    (princ)
  )

  (if (null (stage:collect-gizmos nil nil))
    (princ "\n[A2D-ADD-SEC] No staged assemblies found. Run A2D-STAGE (A2S) first.")
    (progn
      (a2d:begin-auto-cfg)
      (setq autoActive T)
      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "CTAB" "Model")
      (draft:ensure-layers doc)
      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))

      (while (not done)
        (initget "X Y Z 2Point KDE Done")
        (setq ptA (getpoint (strcat "\n[A2D-ADD-SEC] Click point for " curAxis
                                    "-Section [X/Y/Z/2Point/KDE/Done] <Done>: ")))
        (cond
          ((or (null ptA) (= ptA "Done")) (setq done T))
          ((member ptA '("X" "Y" "Z"))
            (setq curAxis ptA)
            (princ (strcat "\n  -> Active section axis set to " curAxis ". Click a point to place."))
          )
          ((= ptA "2Point")
            (setq ptA (getpoint "\n  Pick 1st point of angled cut plane: "))
            (if ptA (setq ptB (getpoint ptA "\n  Pick 2nd point of angled cut plane: ")))
            (if (and ptA ptB)
              (progn
                (setq ptA (trans ptA 1 0)
                      ptB (trans ptB 1 0)
                      ownerPair (stage:pick-staged-owner-near (v* (v+ ptA ptB) 0.5)))
                (if ownerPair
                  (progn
                    (setq ownerHandle (car ownerPair)
                          meta        (cdr ownerPair)
                          rawName     (cdr (assoc 'raw-name meta))
                          membersCsv  (cdr (assoc 'members-csv meta))
                          ents        (stage:resolve-assembly-ents ownerHandle membersCsv)
                          asmBB       (geom:group-bbox ents))
                    (if asmBB
                      (progn
                        (setq minP     (car asmBB)
                              maxP     (cadr asmBB)
                              center3d (v* (v+ minP maxP) 0.5)
                              nextN    (stage:next-code-num ownerHandle "SECTION")
                              secSpec  (list (cons 'axis 'CUSTOM) (cons 'coord 0.0)
                                             (cons 'p1 ptA) (cons 'p2 ptB) (cons 'flip nil)))
                        (setvar "OSMODE" 0)
                        (setq secObj (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                                       minP maxP center3d (stage:fmt-code "S" nextN) secSpec (1- nextN)))
                        (setvar "OSMODE" oldOs)
                        (princ (strcat "\n  [+] Added angled Section " (stage:fmt-code "S" nextN) " on [" rawName "]."))
                      )
                    )
                  )
                )
              )
            )
          )
          ((= ptA "KDE")
            (setq ownerPair (stage:pick-staged-owner-near nil))
            (if ownerPair
              (progn
                (setq ownerHandle (car ownerPair)
                      meta        (cdr ownerPair)
                      rawName     (cdr (assoc 'raw-name meta))
                      membersCsv  (cdr (assoc 'members-csv meta))
                      ents        (stage:resolve-assembly-ents ownerHandle membersCsv))
                (setq decomp   (geom:clone-and-explode-input doc ents (a2d:cfg 'max-explode-depth))
                      allTemp  (car decomp)
                      *A2D-TEMP-ENTS* allTemp
                      featData (geom:extract-step-features allTemp)
                      features (car featData)
                      asmBB    (geom:group-bbox allTemp))
                (foreach obj allTemp (util:safe-delete obj))
                (setq *A2D-TEMP-ENTS* nil)
                (if asmBB
                  (progn
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5)
                          kdeSecs  (algo:detect-sections features minP maxP))
                    (setvar "OSMODE" 0)
                    (foreach s kdeSecs
                      (setq nextN (stage:next-code-num ownerHandle "SECTION"))
                      (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                        minP maxP center3d (stage:fmt-code "S" nextN) s (1- nextN))
                    )
                    (setvar "OSMODE" oldOs)
                    (princ (strcat "\n  [+] Added " (itoa (length kdeSecs)) " KDE section plane(s) on [" rawName "]."))
                  )
                )
              )
            )
          )
          ((vl-consp ptA)
            (setq ptA       (trans ptA 1 0)
                  ownerPair (stage:pick-staged-owner-near ptA))
            (if ownerPair
              (progn
                (setq ownerHandle (car ownerPair)
                      meta        (cdr ownerPair)
                      rawName     (cdr (assoc 'raw-name meta))
                      membersCsv  (cdr (assoc 'members-csv meta))
                      ents        (stage:resolve-assembly-ents ownerHandle membersCsv)
                      asmBB       (geom:group-bbox ents))
                (if asmBB
                  (progn
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5)
                          nextN    (stage:next-code-num ownerHandle "SECTION")
                          secSpec  (cond
                                     ((= curAxis "X") (list (cons 'axis 'X) (cons 'coord (car ptA))   (cons 'flip nil)))
                                     ((= curAxis "Y") (list (cons 'axis 'Y) (cons 'coord (cadr ptA))  (cons 'flip nil)))
                                     (T               (list (cons 'axis 'Z) (cons 'coord (caddr ptA)) (cons 'flip nil)))))
                    (setvar "OSMODE" 0)
                    (stage:spawn-section-plane doc mspace ownerHandle rawName membersCsv
                      minP maxP center3d (stage:fmt-code "S" nextN) secSpec (1- nextN))
                    (setvar "OSMODE" oldOs)
                    (princ (strcat "\n  [+] Added " curAxis "-Section " (stage:fmt-code "S" nextN) " on [" rawName "]."))
                  )
                )
              )
            )
          )
        )
      )

      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
      (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    )
  )
  (princ)
)
(defun c:A2SEC () (c:A2D-ADD-SEC))

;; ============================================================================
;; COMMAND 3: A2D-ADD-DET (Alias: A2DET)
;; Fast 1-click loop: click directly on ANY colored 3D Section Plane to drop an
;; embedded Detail Frame (D01, D02...) flat on its surface following its direction!
;; ============================================================================
(defun c:A2D-ADD-DET ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                         curShape curMag sizeFrac done es ent pickUcs vlaObj meta
                         secXf secP0 secZ secHW secHH hitPt3d hw hh nextN code newVal)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-ADD-DET Error]: " msg))
    )
    (princ)
  )

  (if (null (stage:collect-gizmos nil "SECTION"))
    (princ "\n[A2D-ADD-DET] No staged Section Planes found. Run A2D-STAGE (A2S) or A2SEC first.")
    (progn
      (a2d:begin-auto-cfg)
      (setq autoActive T
            curShape   (if (= (strcase (vl-princ-to-string (a2d:cfg-or 'detail-shape "BOX"))) "CIRCLE") 'CIRCLE 'BOX)
            curMag     (a2d:cfg-or 'detail-default-mag 3.0)
            sizeFrac   0.22
            done       nil)

      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "CTAB" "Model")
      (draft:ensure-layers doc)
      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))

      (while (not done)
        (initget "Box Circle Mag Size Done")
        (setq es (entsel (strcat "\n[A2D-ADD-DET] Click Section Plane to embed "
                                 (if (= curShape 'CIRCLE) "CIRCLE" "BOX")
                                 " Detail (" (rtos curMag 2 1) "x) [Box/Circle/Mag/Size/Done] <Done>: ")))
        (cond
          ((or (null es) (= es "Done")) (setq done T))
          ((= es "Box")    (setq curShape 'BOX)    (princ "\n  -> Shape: BOX"))
          ((= es "Circle") (setq curShape 'CIRCLE) (princ "\n  -> Shape: CIRCLE"))
          ((= es "Mag")
            (setq newVal (getreal (strcat "\n  Detail magnification <" (rtos curMag 2 1) ">: ")))
            (if (and newVal (> newVal 0.5) (<= newVal 20.0)) (setq curMag newVal))
          )
          ((= es "Size")
            (setq newVal (getreal (strcat "\n  Frame size fraction of section (0.05..0.50) <" (rtos sizeFrac 2 2) ">: ")))
            (if (and newVal (>= newVal 0.05) (<= newVal 0.50)) (setq sizeFrac newVal))
          )
          ((vl-consp es)
            (setq ent     (car es)
                  pickUcs (cadr es)
                  vlaObj  (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
                  meta    (if (util:live-vla-p vlaObj) (stage:read-meta vlaObj) nil))
            (if (and meta (= (strcase (cdr (assoc 'kind meta))) "SECTION"))
              (progn
                (setq secXf   (stage:read-blk-transform vlaObj)
                      secP0   (cdr (assoc 'p0 secXf))
                      secZ    (cdr (assoc 'z-ax secXf))
                      secHW   (* (cdr (assoc 'base-hw meta)) (cdr (assoc 'sx secXf)))
                      secHH   (* (cdr (assoc 'base-hh meta)) (cdr (assoc 'sy secXf)))
                      hitPt3d (stage:ray-hit-plane pickUcs secP0 secZ)
                      hw      (max 10.0 (* sizeFrac (min secHW secHH)))
                      hh      hw
                      nextN   (stage:next-code-num (cdr (assoc 'owner meta)) "DETAIL")
                      code    (stage:fmt-code "D" nextN))
                (setvar "OSMODE" 0)
                (stage:spawn-embedded-detail doc mspace vlaObj hitPt3d code hw hh curShape curMag)
                (setvar "OSMODE" oldOs)
                (princ (strcat "\n  [+] Embedded Detail " code " on Section "
                               (cdr (assoc 'code meta)) " (" (rtos curMag 2 1) "x). MOVE/SCALE freely on plane."))
              )
              (princ "\n  [!] Please click directly on a colored 3D Section Plane gizmo.")
            )
          )
        )
      )

      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
      (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    )
  )
  (princ)
)
(defun c:A2DET () (c:A2D-ADD-DET))

;; ============================================================================
;; COMMAND 4: A2D-FLIP-SEC (Alias: A2FLIP)
;; Click any Section Plane to flip its viewing direction 180 deg (and sync embedded details!)
;; ============================================================================
(defun c:A2D-FLIP-SEC ( / *error* doc oldCmd oldOs done es ent vlaObj meta secH
                          secXf secP0 secX secY secZ secHW secHH childDets d dMeta dXf)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        done   nil)

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-FLIP-SEC Error]: " msg))
    )
    (princ)
  )

  (a2d:undo-start doc)
  (setvar "CMDECHO" 0)
  (while (not done)
    (initget "Done")
    (setq es (entsel "\n[A2D-FLIP-SEC] Click a Section Plane to flip viewing direction [Done] <Done>: "))
    (cond
      ((or (null es) (= es "Done")) (setq done T))
      ((vl-consp es)
        (setq ent    (car es)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
              meta   (if (util:live-vla-p vlaObj) (stage:read-meta vlaObj) nil))
        (if (and meta (= (strcase (cdr (assoc 'kind meta))) "SECTION"))
          (progn
            (setvar "OSMODE" 0)
            (stage:flip-section-obj vlaObj)
            (setq secH  (vla-get-Handle vlaObj)
                  secXf (stage:read-blk-transform vlaObj)
                  secP0 (cdr (assoc 'p0 secXf))
                  secX  (cdr (assoc 'x-ax secXf))
                  secY  (cdr (assoc 'y-ax secXf))
                  secZ  (cdr (assoc 'z-ax secXf))
                  secHW (* (cdr (assoc 'base-hw meta)) (cdr (assoc 'sx secXf)))
                  secHH (* (cdr (assoc 'base-hh meta)) (cdr (assoc 'sy secXf))))
            ;; Immediately re-align all embedded Detail Frames on this Section Plane!
            (setq childDets (stage:collect-gizmos (cdr (assoc 'owner meta)) "DETAIL"))
            (foreach d childDets
              (setq dMeta (cdr (assoc 'meta d))
                    dXf   (cdr (assoc 'xform d)))
              (if (= (cdr (assoc 'parent-handle dMeta)) secH)
                (stage:snap-detail-to-section (cdr (assoc 'obj d)) dMeta dXf
                  secP0 secX secY secZ secHW secHH)
              )
            )
            (setvar "OSMODE" oldOs)
            (princ (strcat "\n  [OK] Flipped Section " (cdr (assoc 'code meta)) " viewing direction 180 deg."))
          )
          (princ "\n  [!] Not a Section Plane gizmo.")
        )
      )
    )
  )
  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
  (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
  (a2d:undo-end doc)
  (princ)
)
(defun c:A2FLIP () (c:A2D-FLIP-SEC))

;; ============================================================================
;; COMMAND 5: A2D-ADD-VIEW (Alias: A2VIEW)
;; Restore any deleted Elevation Arrow (FRONT..ISO) or place a Custom angled elevation.
;; ============================================================================
(defun c:A2D-ADD-VIEW ( / *error* doc mspace oldCmd oldOs oldLay
                          ownerPair ownerHandle meta rawName membersCsv ents asmBB minP maxP center3d
                          existKeys g vKw ptEye ptTgt vdir nextN code)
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
      (princ (strcat "\n[A2D-ADD-VIEW Error]: " msg))
    )
    (princ)
  )

  (setq ownerPair (stage:pick-staged-owner-near nil))
  (if (null ownerPair)
    (princ "\n[A2D-ADD-VIEW] No staged assemblies found. Run A2D-STAGE (A2S) first.")
    (progn
      (setq ownerHandle (car ownerPair)
            meta        (cdr ownerPair)
            rawName     (cdr (assoc 'raw-name meta))
            membersCsv  (cdr (assoc 'members-csv meta))
            ents        (stage:resolve-assembly-ents ownerHandle membersCsv)
            asmBB       (geom:group-bbox ents))
      (if (null asmBB)
        (princ "\n[A2D-ADD-VIEW] Could not resolve source 3D assembly.")
        (progn
          (setq minP      (car asmBB)
                maxP      (cadr asmBB)
                center3d  (v* (v+ minP maxP) 0.5)
                existKeys (mapcar (function (lambda (g) (strcase (cdr (assoc 'view-key (cdr (assoc 'meta g)))))))
                                  (stage:collect-gizmos ownerHandle "VIEW")))
          (princ (strcat "\n[A2D-ADD-VIEW] Active views on [" rawName "]: " (a2d:pipe-join existKeys)))
          (initget "Front Top Right Left Back Bottom Iso Custom")
          (setq vKw (getkword "\nAdd elevation arrow [Front/Top/Right/Left/Back/Bottom/Iso/Custom]: "))
          (if vKw
            (progn
              (setq vdir nil)
              (if (= vKw "Custom")
                (progn
                  (setq ptEye (getpoint "\nPick camera/arrow position point: "))
                  (if ptEye (setq ptTgt (getpoint ptEye "\nPick target point on model (Enter for center): ")))
                  (if ptEye
                    (setq vdir (vnorm (v- (trans ptEye 1 0) (if ptTgt (trans ptTgt 1 0) center3d))))
                  )
                )
              )
              (if (or (/= vKw "Custom") vdir)
                (progn
                  (a2d:undo-start doc)
                  (setvar "CMDECHO" 0)
                  (setvar "OSMODE"  0)
                  (setvar "CTAB"    "Model")
                  (draft:ensure-layers doc)
                  (setq nextN (stage:next-code-num ownerHandle "VIEW")
                        code  (stage:fmt-code "E" nextN))
                  (stage:spawn-view-arrow doc mspace ownerHandle rawName membersCsv
                    minP maxP center3d code (strcase vKw) vdir)
                  (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
                  (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
                  (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
                  (a2d:undo-end doc)
                  (princ (strcat "\n  [+] Added Elevation Arrow " code " (" (strcase vKw) ")."))
                )
              )
            )
          )
        )
      )
    )
  )
  (princ)
)
(defun c:A2VIEW () (c:A2D-ADD-VIEW))

;; ============================================================================
;; COMMAND 6: A2D-CLEAR-STAGE (Alias: A2CLR)
;; Cleanly removes 3D staging gizmos, CFG & R2L MTexts on A2D-STAGE (leaves all 2D/3D sheets intact!)
;; ============================================================================
(defun c:A2D-CLEAR-STAGE ( / doc kw es ent obj meta own nDel nMt nCfg)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (initget "All Select")
  (setq kw (getkword "\n[A2D-CLEAR-STAGE] Remove 3D staging gizmos & MText cards [All/Select] <All>: "))
  (if (or (null kw) (= kw "")) (setq kw "All"))
  (a2d:undo-start doc)
  (if (= kw "Select")
    (progn
      (setq es (entsel "\nPick any gizmo or CFG/R2L MText card of the assembly to clear: "))
      (if (and es (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
               (setq meta (stage:read-meta obj)))
        (progn
          (setq own  (cdr (assoc 'owner meta))
                nDel (stage:clear-owner-gizmos own)
                nMt  (if (fboundp 'a2d:r2l-clear-owner-mtexts) (a2d:r2l-clear-owner-mtexts own) 0)
                nCfg (if (fboundp 'a2d:cfg-clear-owner-mtexts) (a2d:cfg-clear-owner-mtexts own) 0))
          (stage:clear-owner-zone-boxes own)
          (princ (strcat "\n[A2D-CLEAR-STAGE] Removed " (itoa nDel) " gizmo(s)"
                         (if (> (+ nMt nCfg) 0) (strcat " & " (itoa (+ nMt nCfg)) " MText card(s)") "")
                         " for [" (cdr (assoc 'raw-name meta)) "]."))
        )
        (princ "\n[A2D-CLEAR-STAGE] No valid staging gizmo or MText card selected.")
      )
    )
    (progn
      (setq nDel (stage:clear-owner-gizmos nil)
            nMt  (if (fboundp 'a2d:r2l-clear-owner-mtexts) (a2d:r2l-clear-owner-mtexts nil) 0)
            nCfg (if (fboundp 'a2d:cfg-clear-owner-mtexts) (a2d:cfg-clear-owner-mtexts nil) 0))
      (stage:clear-owner-zone-boxes nil)
      (princ (strcat "\n[A2D-CLEAR-STAGE] Removed " (itoa nDel) " staging gizmo(s)"
                     (if (> (+ nMt nCfg) 0) (strcat " & " (itoa (+ nMt nCfg)) " MText card(s)") "")
                     " from Model Space."))
    )
  )
  (a2d:undo-end doc)
  (princ)
)
(defun c:A2CLR () (c:A2D-CLEAR-STAGE))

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
;; or split apart from its A2D-DETAIL border — triggering a fast clean re-XCLIP at canonPt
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
;; in 1:1 Model Space — zero Paper Space label clutter and hidden A2D-VPFRAME!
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
(defun stage:build-single-assembly (doc mspace ownerHandle rawName membersCsv usedBases scratchLay forceRebuild /
                                    tStart tEnd elapsed ents asmBB minP maxP center3d
                                    spanX spanY spanZ maxSpan baseName blkPrefix sfx lay3dName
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
                                    cfgScopeRes cfgSheetChanged buildRes
                                    lay3dObj lay3dBlk sw sh ml mo tbh ux1 uy1 ux2 uy2 vpGap vpW vpH
                                    heroDir rearDir top3dDir xrayDir vsPrim sLay
                                    frMinX frMinY frMaxX frMaxY padInit)
  (setq tStart          (* 86400.0 (getvar "TDUSRTIMER"))
        ents            (stage:resolve-assembly-ents ownerHandle membersCsv)
        cfgScopeRes     (if (fboundp 'a2d:cfg-apply-scoped) (a2d:cfg-apply-scoped doc ownerHandle) (list nil nil))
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
                baseName  (sheet:resolve-unique-base doc rawName ownerHandle usedBases)
                blkPrefix (util:resolve-unique-block-prefix rawName baseName)
                lay3dName (strcat baseName "_3D"))
          (if (or (null sfx) (= sfx "")) (setq sfx "_2D"))

          ;; 0. Unlock any locked layers (e.g. R2L LOCK=YES) so block & view cleanup NEVER fails silently!
          (setq preLockedLayers (stage:unlock-all-layers doc)
                *A2D-BUILD-LOCKED-LAYERS* preLockedLayers)

          ;; 0B. Resolve previous Outer 2D Canonical Grid Zone Box so all deletions/dedup/relocations
          ;;     operate strictly INSIDE the 2D zone box — leaving outside copied blocks untouched!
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

          ;; Collect all live 3D gizmos for this assembly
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
                                        (cons 'view-title (sym:default-view-title vKey))
                                        (cons 'obj obj))
                                  normViews)
                  vIdx (1+ vIdx))
          )
          (setq normViews (reverse normViews))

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
          ;;    so A2ORG shifts the 3D origin & 2D Canonical Grid with ZERO SOLPROF/ACIS regeneration!
          (setq stepLinkInfo (stage:read-step-link ownerHandle)
                sig3d  (strcat (stage:vec-sig (v- maxP minP) 1)
                               (stage:assembly-xform-sig ents)
                               "|N" (itoa (length ents))
                               (if (and stepLinkInfo (cdr (assoc 'rev-stamp stepLinkInfo)))
                                 (strcat "|SL" (cdr (assoc 'rev-stamp stepLinkInfo)))
                                 ""))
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
                middleGap   (max (* (max 0.2 (a2d:cfg-or 'ms-model-gap-ratio 1.35)) maxSpan)
                                 (* 95.0 uScale))
                titleDrop   (* 18.0 uScale)
                estIsoH     (+ (* 0.42 (+ spanX spanY)) (* 0.82 spanZ))
                topEstH     (max spanY spanZ estIsoH)
                globalMinY  (cadr minP)
                baseMsX     (car minP)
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
              ;; CACHE HIT! Already atomically retagged in Stage 1 — Phase B2 snaps to canonical grid!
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
              ;; CACHE HIT! Already atomically retagged in Stage 1 — Phase B2 snaps to canonical grid!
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
                                       " does not intersect 3D geometry — skipped (stale view removed)."))
                        (vl-catch-all-apply 'setvar (list "NOMUTT" 1))
                      )
                      (princ (strcat "\n  [A2D-BUILD WARN] Section " code
                                     " does not intersect 3D geometry — skipped (stale view removed)."))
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
                  ;; CACHE HIT! Already atomically retagged in Stage 1 — snap to canonical Top row slot!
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
          (setq new2dZone (stage:draw-three-level-zones doc mspace ownerHandle rawName minP maxP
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
          ;; ----------------------------------------------------------------
          (cond
            ((fboundp 'a2d:r2l-apply-to-assembly-ex)
              (a2d:r2l-apply-to-assembly-ex doc ownerHandle
                (append (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveViews)
                        (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveSecs)
                        (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveDets))
                targetScale
                forceRebuild)
            )
            ((fboundp 'a2d:r2l-apply-to-assembly)
              (a2d:r2l-apply-to-assembly doc ownerHandle
                (append (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveViews)
                        (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveSecs)
                        (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveDets))
                targetScale)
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
                             " (" (rtos elapsed 2 2) "s)"))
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
                           " (" (rtos elapsed 2 2) "s)"))
          )
          (setq buildRes (list baseName createdLayouts))
        )
      )
    )
  )
  (setq *A2D-ACTIVE-2D-ZONE* nil)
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
                                       cmdTag autoActive scratchLay ssPick i ent obj meta targetOwners
                                       allGizmos ownerMap g own pair all3dEnts all3dBB usedBases
                                       guardLocked guardRes newOwnerMap r3d d3d c3d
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
    (setq *A2D-ACTIVE-2D-ZONE* nil)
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
    (setq *A2D-ACTIVE-2D-ZONE*    nil
          *R2L-LayersAllUnlocked* nil
          *R2L-XDataAppsReady*    nil)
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

  ;; Discover all staged assemblies in Model Space (filtered by PickFirst selection if any)
  (setq allGizmos (stage:collect-gizmos nil nil))
  (if (null allGizmos)
    (princ (strcat "\n[" cmdTag "] No staged assemblies found on layer A2D-STAGE. Run A2D-STAGE (A2S) first."))
    (progn
      (setq targetOwners nil
            ssPick (ssget "_I"))
      (if ssPick
        (progn
          (setq i 0)
          (while (< i (sslength ssPick))
            (setq ent (ssname ssPick i)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq meta (stage:read-meta obj))
                (if meta
                  (setq targetOwners (cons (cdr (assoc 'owner meta)) targetOwners))
                  (setq targetOwners (cons (vla-get-Handle obj) targetOwners))
                )
              )
            )
            (setq i (1+ i))
          )
        )
      )

      (setq ownerMap nil)
      (foreach g allGizmos
        (setq meta (cdr (assoc 'meta g))
              own  (cdr (assoc 'owner meta)))
        (if (and (or (null targetOwners) (member own targetOwners))
                 (not (assoc own ownerMap)))
          (setq ownerMap (cons (list own (cdr (assoc 'raw-name meta)) (cdr (assoc 'members-csv meta))) ownerMap))
        )
      )
      (setq ownerMap (reverse ownerMap))

      (if (null ownerMap)
        (princ (strcat "\n[" cmdTag "] None of the selected objects have staged gizmos."))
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

          ;; STEP 0: 3D Source Assembly Origin Guard FIRST (before global bbox or 2D grid math!):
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
                  newOwnerMap (cons (list (nth 0 guardRes) (nth 1 pair) (nth 1 guardRes)) newOwnerMap))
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

          (setq usedBases nil)
          (foreach pair ownerMap
            (setq res (stage:build-single-assembly doc mspace
                        (nth 0 pair) (nth 1 pair) (nth 2 pair) usedBases scratchLay forceRebuild))
            (if res (setq usedBases (cons (strcase (car res)) usedBases)))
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
;; COMMAND 9: A2D-SET-ORIGIN (Aliases: A2SET-ORIGIN / A2ORG)
;; Intentionally re-anchor a staged 3D assembly's origin:
;;   - Press Enter to adopt the 3D assembly's current moved/rotated/scaled location, OR
;;   - Pick a new 3D base point to move the assembly (and co-move gizmos/cards) there.
;; Immediately shifts ONLY the canonical 2D Grid inside the 2D Zone Box, Three-Level Zone Boxes,
;; A2D-VPFRAMEs, and existing Paper Space viewports' Target in-place — ZERO regeneration,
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

(defun c:A2D-SET-ORIGIN ( / *error* doc mspace oldCmd oldOs oldLay lockedLayers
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
      (princ (strcat "\n[A2D-SET-ORIGIN Error]: " msg))
    )
    (princ)
  )

  (setq stagedOwners (stage:collect-staged-owners))
  (cond
    ((null stagedOwners)
      (princ "\n[A2D-SET-ORIGIN] No staged assemblies found on layer A2D-STAGE. Run A2S first.")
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
                (setq sel (entsel "\n[A2D-SET-ORIGIN] Pick staged 3D assembly, gizmo, or CFG/R2L card: "))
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
        (princ "\n[A2D-SET-ORIGIN] Cancelled.")
        (progn
          (setq ownerHandle (nth 0 targetRec)
                rawName     (nth 1 targetRec)
                membersCsv  (nth 2 targetRec)
                ents        (stage:resolve-assembly-ents ownerHandle membersCsv))
          (if (null ents)
            (princ (strcat "\n[A2D-SET-ORIGIN ERR] Could not resolve 3D geometry for [" rawName "]."))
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
                              (strcat "\n[A2D-SET-ORIGIN] Pick new 3D origin point for [" rawName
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

              (if lockedLayers
                (progn (stage:restore-layer-locks doc lockedLayers) (setq lockedLayers nil))
              )
              (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
              (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
              (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
              (a2d:undo-end doc)
              (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))

              (princ (strcat "\n[A2D-SET-ORIGIN OK] Updated origin for [" rawName "]"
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
(defun c:A2SET-ORIGIN () (c:A2D-SET-ORIGIN))
(defun c:A2ORG () (c:A2D-SET-ORIGIN))

(princ)
