;;; ============================================================================
;;; 12_A2D_Stage_Engine.lsp - Interactive 3D Staging Gizmos & Incremental Builder
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 6 - Interactive 3D Preview, Embedded Section Details & 1-Click Update
;;; Commands:
;;;   A2D-STAGE            (alias A2S)            - Import/link STEP & place 3D gizmos, or replace linked STEP in-place
;;;   A2D-STAGE-NEW        (alias A2S-NEW)        - Import & stage an additional live-linked STEP assembly
;;;   A2D-STAGE-SYNC       (alias A2S-SYNC)       - Zero-dialog 1-click reload of all linked STEP files from disk
;;;   A2D-RECOVER          (alias A2REC)          - Restore sysvars, locks & sweep any leaked temp build debris
;;;   A2D-BUILD            (alias A2B / A2D-UPDATE) - 1-click Smart Incremental Build / Update
;;;   A2D-REBUILD          (alias A2BR)           - 1-click Full Clean Regeneration (bypasses cache)
;;;   A2D-STAGE-ADD-SEC    (alias A2S-ADD-SEC)    - Fast 1-click loop to add X/Y/Z/2Point/KDE section planes
;;;   A2D-STAGE-ADD-DET    (alias A2S-ADD-DET)    - Fast 1-click loop to embed detail frames on section planes
;;;   A2D-STAGE-FLIP-SEC   (alias A2S-FLIP-SEC)   - Flip section plane (and embedded detail frames) 180 deg
;;;   A2D-STAGE-ADD-VIEW   (alias A2S-ADD-VIEW)   - Restore deleted elevation arrow or add custom angled view
;;;   A2D-STAGE-CFG        (alias A2S-CFG)        - Create or reset editable Assembly Drawing Settings MText
;;;   A2D-STAGE-R2L        (alias A2S-R2L)        - Add or replace editable RGB-to-Layer MText on staged assembly
;;;   A2D-STAGE-SET-ORIGIN (alias A2S-SET-ORIGIN) - Re-anchor 3D assembly origin & shift 2D Canonical Grid in-place
;;;   A2D-STAGE-CLEAR      (alias A2S-CLEAR)      - Remove 3D staging gizmos & MText cards cleanly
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
          (getfiled title defArg "sc;solidcraft;stp;step;iges;igs;sat;sldprt;sldasm;ipt;iam" 0)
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
    (getfiled title defArg "sc;solidcraft;stp;step;iges;igs;sat;sldprt;sldasm;ipt;iam" 0)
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
      (if (fboundp 'sc:sync-cli-setting) (sc:sync-cli-setting))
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
              ;; Reconcile dismantled nested components & Master Cache automatically after STEP replace
              (if (and (fboundp 'cache:list-components)
                       (cache:list-components ownerHandle)
                       (fboundp 'dism:run-for-master))
                (dism:run-for-master doc (vla-get-ModelSpace doc) ownerHandle newRawName newHandle nil T)
                (if (fboundp 'cache:sync-assembly-record)
                  (cache:sync-assembly-record doc ownerHandle newRawName newHandle nil nil nil nil nil nil nil nil)
                )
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
                           "  -> Run A2S-R2L to add them to the R2L table."))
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

;; Read assembly's 3D orientation/scale signature so sig3d is translation-invariant (A2S-SET-ORIGIN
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
  (if (fboundp 'dism:find-comp-card)
    (if (setq cfgRec (dism:find-comp-card oldOwner))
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
  (if (fboundp 'cache:relink-master-owner)
    (cache:relink-master-owner oldOwner newOwner newMembersCsv)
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
      ;; 2. Check CFG, R2L & COMPONENTS MText cards
      (foreach cardRec (list (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext ownerHandle) nil)
                             (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext ownerHandle) nil)
                             (if (fboundp 'dism:find-comp-card)      (dism:find-comp-card ownerHandle)      nil))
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

(princ)
