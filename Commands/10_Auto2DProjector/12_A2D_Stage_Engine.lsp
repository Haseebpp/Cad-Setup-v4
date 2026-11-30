;;; ============================================================================
;;; 12_A2D_Stage_Engine.lsp - Interactive 3D Staging Gizmos & Incremental Builder
;;; Suite  : Auto2DProjector Modular Drafting Software
;;; Role   : Level 6 - Interactive 3D Preview, Embedded Section Details & 1-Click Update
;;; Commands:
;;;   A2D-STAGE       (alias A2S)    - Place live 3D elevation arrows & colored section planes
;;;   A2D-BUILD       (alias A2B / A2D-UPDATE) - 1-click Smart Incremental Build / Update
;;;   A2D-ADD-SEC     (alias A2SEC)  - Fast 1-click loop to add X/Y/Z/2Point/KDE section planes
;;;   A2D-ADD-DET     (alias A2DET)  - Fast 1-click loop to embed detail frames on section planes
;;;   A2D-FLIP-SEC    (alias A2FLIP) - Flip section plane (and embedded detail frames) 180 deg
;;;   A2D-ADD-VIEW    (alias A2VIEW) - Restore deleted elevation arrow or add custom angled view
;;;   A2D-CFG         (alias A2CFG)  - Create or reset editable Assembly Drawing Settings MText
;;;   A2D-R2L         (alias A2R2L)  - Add or replace editable RGB-to-Layer MText on staged assembly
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

;; ============================================================================
;; COMMAND 1: A2D-STAGE (Alias: A2S)
;; Places live 3D Elevation Arrows (E01..E07) + Colored Section Planes (S01..S02)
;; with optional KDE-detected sections & embedded DBSCAN detail frames.
;; ============================================================================
(defun c:A2D-STAGE ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                       selFilter ss i allSelected jobList seedKw existKw
                       r2lDlgRes existMtRec existMtPlain existMtPos existMtH r2lPlaced
                       existCfgRec r2lStackPos
                       job entVlaList rawName ownerHandle membersCsv obj
                       decomp allTemp featData features asmBB minP maxP center3d
                       vIdx vk sIdx secList secSpec secObjs nDet totalAsms)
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

  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq selFilter '((410 . "Model") (0 . "INSERT,3DSOLID,BODY,*SURFACE,MESH,3DFACE") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
  (setq ss (ssget "_I" selFilter))
  (if (null ss)
    (progn
      (princ "\n[A2D-STAGE] Select 3D Block(s) and/or Solid(s) [Enter for all in Model Space]: ")
      (setq ss (ssget selFilter))
      (if (null ss) (setq ss (ssget "_X" selFilter)))
    )
  )

  (if (or (null ss) (= (sslength ss) 0))
    (princ "\n[A2D-STAGE] No 3D Blocks or Solids found in Model Space.")
    (progn
      (initget "Baseline AutoKDE")
      (setq seedKw (getkword "\n[A2D-STAGE] Section & Detail seeding [Baseline/AutoKDE] <Baseline>: "))
      (if (or (null seedKw) (= seedKw "")) (setq seedKw "Baseline"))

      (setq allSelected nil i 0)
      (while (< i (sslength ss))
        (setq allSelected (cons (vlax-ename->vla-object (ssname ss i)) allSelected)
              i (1+ i))
      )
      (setq allSelected (reverse allSelected)
            jobList     (stage:partition-selection allSelected)
            totalAsms   0
            r2lPlaced   0)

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
        (if (fboundp '_R2L:ShowDialogEx)
          (_R2L:ShowDialogEx 'STAGE existMtPlain nil)
          'SKIP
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
                (if (and (listp r2lDlgRes) (fboundp 'a2d:r2l-spawn-mtext))
                  (progn
                    (setq r2lStackPos
                      (cond
                        (existMtPos existMtPos)
                        ((fboundp 'a2d:cfg-next-stack-point) (a2d:cfg-next-stack-point ownerHandle minP maxP))
                        (T nil)
                      )
                    )
                    (a2d:r2l-spawn-mtext doc mspace ownerHandle rawName membersCsv
                      minP maxP center3d (nth 5 r2lDlgRes) (nth 6 r2lDlgRes) r2lStackPos existMtH)
                    (setq r2lPlaced (1+ r2lPlaced))
                  )
                )

                (princ (strcat "\n[A2D-STAGE] Staged [" rawName "]: 7 Elevations (E01-E07), "
                               (itoa (length secObjs)) " Section(s)"
                               (if (> nDet 0) (strcat ", " (itoa nDet) " Embedded Detail(s)") "")
                               ", CFG MText" (if existCfgRec " (preserved)" "")
                               (cond
                                 ((listp r2lDlgRes)
                                  (strcat ", R2L MText (" (itoa (length (nth 0 r2lDlgRes))) " layers)"))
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
                         "\n  1-Click helpers: A2SEC (+Section) | A2DET (+Detail) | A2FLIP | A2VIEW | A2CFG (Settings) | A2R2L (R2L Table) | A2B (Build/Update)"))
        )
      )
    )
  )
  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2S () (c:A2D-STAGE))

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

;; Compute non-overlapping 1:1 Model Space anchor for a brand-new staged view/section/detail
(defun stage:alloc-ms-slot (existingRects preferRow baseMsX baseElevY baseTopY w1to1 h1to1 gapMS /
                            maxX r rx2 curY)
  ;; existingRects = list of (list cx cy w h rowKind)
  (setq maxX baseMsX)
  (foreach r existingRects
    (if (= (nth 4 r) preferRow)
      (progn
        (setq rx2 (+ (nth 0 r) (* 0.5 (nth 2 r))))
        (if (> rx2 maxX) (setq maxX rx2))
      )
    )
  )
  (setq curY (if (= preferRow 'ELEV) baseElevY baseTopY))
  (if (> maxX baseMsX)
    (list (+ maxX gapMS (* 0.5 w1to1)) curY)
    (list (+ baseMsX (* 0.5 w1to1)) curY)
  )
)

;; Create or incrementally update the 1:1 Model Space attributed Drawing Title block (A2D_SYM_TITLE)
;; directly below a view. Updates "#" & "TITLE" attributes AND snaps position/scale in-place!
(defun stage:sync-view-title-block (doc mspace ownerHandle oldCode newCode titleStr
                                    msPt viewH viewScale /
                                    oldTag newTag ents o updated titleY symSc
                                    titleU estW tgtPt curPt curSc)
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
        (if (= (vla-get-ObjectName o) "AcDbBlockReference")
          (progn
            (setq curSc (vl-catch-all-apply 'vla-get-XScaleFactor (list o)))
            (if (and (numberp curSc) (<= (abs (- curSc symSc)) (* 0.01 (max 1e-4 symSc))))
              (progn
                (sym:set-block-attrs o (list (cons "#" newCode) (cons "TITLE" titleStr)))
                (setq curPt (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list o))))
                (if (and curPt (> (vdist2d curPt tgtPt) 0.05))
                  (vl-catch-all-apply 'vla-Move
                    (list o (vlax-3d-point (float (car curPt)) (float (cadr curPt)) 0.0)
                            (vlax-3d-point (car tgtPt) (cadr tgtPt) 0.0)))
                )
                (setq updated T)
              )
            )
          )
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

;; Relocate ALL Model Space entities of a staged view/section/detail to its canonical newMsPt,
;; even if the user manually moved the view while A2D-VPFRAME was hidden!
;; Moves named geometry blocks, XCLIPped detail blocks & border, A2D-VPFRAME + A2D_VIEW_META,
;; and any A2D_ANNO_VIEW-tagged dimensions/leaders. Returns T if any entity or metadata moved.
(defun stage:relocate-view-to-pt (ownerHandle viewCode newMsPt storedMsPt isDetailP oldCodeOrNil /
                                  vpLayU detLayU dimLayU ledLayU allEnts frObjs detBndObjs geomEnts
                                  obj layU movedAny refOldPt insPt bb curCtr dx dy
                                  fMeta fMsPt ssAnno i aEnt aObj aOwn aView tagSet)
  (setq vpLayU     (strcase (a2d:layer-name "VPFRAME"))
        detLayU    (strcase (a2d:layer-name "DETAIL"))
        dimLayU    (strcase (a2d:layer-name "DIM"))
        ledLayU    (strcase (a2d:layer-name "LEDR"))
        allEnts    (ms2d:collect-entities-by-view-tag ownerHandle viewCode nil)
        frObjs     nil
        detBndObjs nil
        geomEnts   nil
        movedAny   nil
        refOldPt   nil)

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

  ;; 1. Move Geometry Entities to exact canonical newMsPt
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
          (setq movedAny T)
        )
      )
    )
    (progn
      ;; Elevation / Section: every named block's InsertionPoint sits strictly at the view center!
      (foreach obj geomEnts
        (if (= (vla-get-ObjectName obj) "AcDbBlockReference")
          (progn
            (setq insPt (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list obj))))
            (if insPt
              (progn
                (if (null refOldPt) (setq refOldPt insPt))
                (if (> (vdist2d insPt newMsPt) 0.05)
                  (progn
                    (vl-catch-all-apply 'vla-Move
                      (list obj (vlax-3d-point (float (car insPt)) (float (cadr insPt)) 0.0)
                                (vlax-3d-point (float (car newMsPt)) (float (cadr newMsPt)) 0.0)))
                    (setq movedAny T)
                  )
                )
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
            (if (/= (vla-get-ObjectName obj) "AcDbBlockReference")
              (progn
                (vl-catch-all-apply 'vla-Move
                  (list obj (vlax-3d-point 0.0 0.0 0.0) (vlax-3d-point dx dy 0.0)))
                (setq movedAny T)
              )
            )
          )
        )
      )
    )
  )

  ;; 2. Move A2D-VPFRAME Polyline(s) & Sync A2D_VIEW_META ms-center
  (foreach obj frObjs
    (setq bb     (geom:get-bbox obj)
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
        (setq movedAny T)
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
            (setq movedAny T)
          )
        )
      )
    )
  )

  ;; 3. Move any A2D_ANNO_VIEW-tagged dimensions/leaders owned by this view along with it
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
            (if (util:live-vla-p aObj)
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

  ;; Ensure Paper Space sheet sync triggers whenever stored ms-center differed from canonical newMsPt
  (if (and storedMsPt (> (vdist2d storedMsPt newMsPt) 0.05))
    (setq movedAny T)
  )
  movedAny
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
(defun stage:build-single-assembly (doc mspace ownerHandle rawName membersCsv usedBases scratchLay /
                                    tStart tEnd elapsed ents asmBB minP maxP center3d
                                    spanX spanY spanZ maxSpan baseName blkPrefix sfx lay3dName
                                    rawViews rawSecs rawDets
                                    sortedViews sortedSecs sortedDets
                                    usedDefNames normViews normSecs normDets
                                    vIdx sIdx dIdx g obj h meta xf vKey vdir code newDef newMeta
                                    secMap secSigMap secEntry secXf secMeta secP0 secX secY secZ secHW secHH secCode secColIdx
                                    pHandle bestSec bestDist dP0 proj sDist snapRes
                                    localU localV effHW effHH shape mag
                                    existingFrames frameByGizmo fr fMeta gh
                                    asmSig targetScale estSc needSolprof blkRenPairs
                                    decomp allTemp solids others featData features totalVol shapeStats
                                    wantHandles obsoleteCount cachedCount rebuiltCount newCount
                                    renumberedAny detSizeChanged layoutShiftedAny
                                    nonDetFr uScale middleGap titleDrop estIsoH topEstH globalMinY
                                    topMaxH elevMaxH curTopX curElevX canonPt updatedViews updatedSecs
                                    isTopRow detW detH
                                    existRects r o baseMsX baseElevY baseTopY gapMS
                                    liveViews liveSecs liveDets item exFr exMeta oldMsPt oldCode
                                    vEnts dims vw vh shX shY basis msPt vTitle fObj
                                    secSpec secMS secEnts parentEntry pMeta pMsPt pShiftX pShiftY
                                    srcPtOnSec detMeta bObj txtObj callTag
                                    frontView topView fCtr tCtr fSh tSh secInfo ax
                                    exist2dLay needSheetRebuild sheetRes createdLayouts
                                    cfgScopeRes cfgSheetChanged buildRes
                                    lay3dObj lay3dBlk sw sh ml mo tbh ux1 uy1 ux2 uy2 vpGap vpW vpH
                                    heroDir rearDir top3dDir xrayDir vsPrim sLay)
  (setq tStart          (* 86400.0 (getvar "TDUSRTIMER"))
        ents            (stage:resolve-assembly-ents ownerHandle membersCsv)
        cfgScopeRes     (if (fboundp 'a2d:cfg-apply-scoped) (a2d:cfg-apply-scoped doc ownerHandle) (list nil nil))
        cfgSheetChanged (cadr cfgScopeRes)
        buildRes        nil)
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

          ;; 1. Collect all live 3D gizmos for this assembly
          (setq rawViews (stage:collect-gizmos ownerHandle "VIEW")
                rawSecs  (stage:collect-gizmos ownerHandle "SECTION")
                rawDets  (stage:collect-gizmos ownerHandle "DETAIL"))

          ;; 2. Sort & Sequentially Renumber Surviving Gizmos (E01.., S01.., D01..)
          ;;    and sync updated codes/colors back onto 3D gizmos (handling COPY duplicates!)
          (setq sortedViews
            (util:sort-by rawViews
              (function (lambda (x / m)
                (setq m (cdr (assoc 'meta x)))
                (+ (* 1000 (stage:view-canonical-rank (cdr (assoc 'view-key m))))
                   (stage:parse-code-num (cdr (assoc 'code m))))))
              nil))
          (setq sortedSecs
            (util:sort-by rawSecs
              (function (lambda (x / m)
                (setq m (cdr (assoc 'meta x)))
                (stage:parse-code-num (cdr (assoc 'code m)))))
              nil))

          (setq usedDefNames nil
                renumberedAny nil
                detSizeChanged nil
                normViews nil
                vIdx 1)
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
            (setq obj     (cdr (assoc 'obj g))
                  h       (cdr (assoc 'handle g))
                  meta    (cdr (assoc 'meta g))
                  xf      (cdr (assoc 'xform g))
                  code    (stage:fmt-code "S" sIdx)
                  secColIdx (1- sIdx)
                  secSpec (stage:xform-to-sec-spec code xf maxSpan))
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
          (setq sortedDets
            (util:sort-by rawDets
              (function (lambda (x / m)
                (setq m (cdr (assoc 'meta x)))
                (stage:parse-code-num (cdr (assoc 'code m)))))
              nil))
          (setq normDets nil dIdx 1)
          (foreach g sortedDets
            (setq obj     (cdr (assoc 'obj g))
                  h       (cdr (assoc 'handle g))
                  meta    (cdr (assoc 'meta g))
                  xf      (cdr (assoc 'xform g))
                  dP0     (cdr (assoc 'p0 xf))
                  pHandle (cdr (assoc 'parent-handle meta))
                  bestSec (cdr (assoc pHandle secMap))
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

          ;; 3. Build Canonical State Signatures & Diff Against Existing 1:1 MS Frames!
          (setq asmSig (strcat (stage:vec-sig minP 1) "|" (stage:vec-sig maxP 1)
                               "|N" (itoa (length ents))
                               "|H" (itoa (a2d:cfg 'show-hidden))
                               "|C" (strcase (vl-princ-to-string (a2d:cfg 'color-mode)))
                               "|P" (strcase (vl-princ-to-string (a2d:cfg 'hatch-pattern)))
                               "|S" (stage:round-str (a2d:cfg 'hatch-scale-mm) 2)
                               "|EF" (itoa (a2d:cfg-or 'enable-elev-fill 1))
                               "|EM" (strcase (vl-princ-to-string (a2d:cfg-or 'elev-fill-mode "OCCLUDED")))
                               "|B3"))

          ;; Attach exact sig to every View, Section, and Detail (Detail embeds parent Section's sig!)
          (setq normViews
            (mapcar
              (function (lambda (it)
                (cons (cons 'sig (strcat "V|" (stage:vec-sig (cdr (assoc 'vdir it)) 4) "|" asmSig)) it)))
              normViews))
          (setq normSecs
            (mapcar
              (function (lambda (it / xf)
                (setq xf (cdr (assoc 'xform it)))
                (cons (cons 'sig (strcat "S|" (stage:vec-sig (cdr (assoc 'p0 xf)) 1)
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

          ;; Map existing 1:1 MS view frames by gizmo-handle
          (setq existingFrames (a2d:collect-view-frames ownerHandle)
                frameByGizmo   nil
                wantHandles    (append (mapcar (function (lambda (x) (cdr (assoc 'gizmo-handle x)))) normViews)
                                       (mapcar (function (lambda (x) (cdr (assoc 'gizmo-handle x)))) normSecs)
                                       (mapcar (function (lambda (x) (cdr (assoc 'gizmo-handle x)))) normDets))
                obsoleteCount  0
                existRects     nil)

          (foreach fr existingFrames
            (setq fMeta (nth 1 fr)
                  gh    (cdr (assoc 'gizmo-handle fMeta)))
            (if (and gh (/= gh "") (member gh wantHandles))
              (progn
                (setq frameByGizmo (cons (cons gh fr) frameByGizmo)
                      existRects   (cons (list (car (cdr (assoc 'ms-center fMeta)))
                                               (cadr (cdr (assoc 'ms-center fMeta)))
                                               (cdr (assoc 'view-w fMeta))
                                               (cdr (assoc 'view-h fMeta))
                                               (if (or (= (cdr (assoc 'plane-mode fMeta)) "DETAIL")
                                                       (member (strcase (cdr (assoc 'plane-mode fMeta))) '("TOP" "BOTTOM" "ISO" "SEC_Z")))
                                                 'TOP 'ELEV))
                                         existRects))
              )
              (progn
                ;; Obsolete / deleted gizmo (or legacy non-staged frame) -> surgically delete ONLY its entities!
                (ms2d:delete-entities-by-view-tag ownerHandle (cdr (assoc 'view-id fMeta)))
                (ms2d:delete-entities-by-view-tag ownerHandle (strcat (cdr (assoc 'view-id fMeta)) "_TITLE"))
                (ms2d:delete-entities-by-view-tag ownerHandle (strcat (cdr (assoc 'view-id fMeta)) "_CUTLINE"))
                (ms2d:delete-entities-by-view-tag ownerHandle (strcat (cdr (assoc 'view-id fMeta)) "_CALLOUT"))
                (util:safe-delete (nth 0 fr))
                (setq obsoleteCount (1+ obsoleteCount))
              )
            )
          )

          ;; Determine whether ANY View or Section actually needs SOLPROF / ACIS re-projection!
          (setq needSolprof nil)
          (foreach item (append normViews normSecs)
            (setq exFr (cdr (assoc (cdr (assoc 'gizmo-handle item)) frameByGizmo)))
            (if (or (null exFr)
                    (/= (cdr (assoc 'sig (nth 1 exFr))) (cdr (assoc 'sig item)))
                    (null (ms2d:collect-entities-by-view-tag ownerHandle (cdr (assoc 'view-id (nth 1 exFr))) T)))
              (setq needSolprof T)
            )
          )

          ;; Baseline 1:1 Model Space origin (below all 3D geometry in -Y, matching A2D middle-gap formula)
          ;; Estimate realistic sheet scale up front (or reuse existing non-detail cached scale) so
          ;; 1:1 section hatch patterns and cutline/callout text heights match the printed sheet!
          (setq nonDetFr    (car (vl-remove-if
                                   (function (lambda (f)
                                     (= (strcase (vl-princ-to-string (cdr (assoc 'plane-mode (nth 1 f))))) "DETAIL")))
                                   existingFrames))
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
                globalMinY  (if *A2D-GLOBAL-MIN3D-Y* *A2D-GLOBAL-MIN3D-Y* (cadr minP))
                baseMsX     (if *A2D-MS2D-NEXT-X* (max (car minP) *A2D-MS2D-NEXT-X*) (car minP))
                baseTopY    (- globalMinY middleGap (* 0.5 topEstH))
                baseElevY   (- baseTopY (* 0.5 topEstH) titleDrop gapMS (* 0.5 spanZ))
                layoutShiftedAny nil)

          ;; Lazy-clone 3D geometry & create scratch viewport ONLY if SOLPROF/ACIS is needed!
          (setq allTemp nil solids nil others nil features nil
                shapeStats (list (cons 'elongation 1.0) (cons 'flatness 1.0) (cons 'entropy 0.0) (cons 'fill-density 0.65)))
          (if (or needSolprof (null (sheet:find-layout lay3dName)))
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

          ;; Atomic in-place rename of cached named block definitions when views/sections renumber
          ;; (e.g. E02 -> E01 or swaps E01 <-> E02) so block names always match live callout codes.
          (setq blkRenPairs nil)
          (foreach item (append normViews normSecs)
            (setq exFr   (cdr (assoc (cdr (assoc 'gizmo-handle item)) frameByGizmo))
                  exMeta (if exFr (nth 1 exFr) nil))
            (if (and exFr (= (cdr (assoc 'sig exMeta)) (cdr (assoc 'sig item))))
              (setq blkRenPairs
                (append blkRenPairs
                  (ms2d:collect-view-block-rename-pairs
                    ownerHandle
                    (cdr (assoc 'view-id exMeta))
                    (cdr (assoc 'code item))
                    blkPrefix
                    (cdr (assoc 'view-title item)))))
            )
          )
          (if blkRenPairs
            (draft:rename-block-defs-batch doc blkRenPairs)
          )

          ;; ----------------------------------------------------------------
          ;; PHASE A: Build or Reuse Elevation Views (E01, E02...)
          ;; ----------------------------------------------------------------
          (setq liveViews nil)
          (foreach item normViews
            (setq gh     (cdr (assoc 'gizmo-handle item))
                  code   (cdr (assoc 'code item))
                  vKey   (cdr (assoc 'view-key item))
                  vdir   (cdr (assoc 'vdir item))
                  vTitle (cdr (assoc 'view-title item))
                  exFr   (cdr (assoc gh frameByGizmo))
                  exMeta (if exFr (nth 1 exFr) nil))
            (if (and exFr
                     (= (cdr (assoc 'sig exMeta)) (cdr (assoc 'sig item)))
                     (ms2d:collect-entities-by-view-tag ownerHandle (cdr (assoc 'view-id exMeta)) T))
              ;; CACHE HIT! Zero SOLPROF!
              (progn
                (setq oldCode (cdr (assoc 'view-id exMeta)))
                (if (/= (strcase oldCode) (strcase code))
                  (progn
                    (ms2d:retag-view-entities ownerHandle oldCode code)
                    (a2d:set-view-meta (nth 0 exFr)
                      (subst (cons 'view-title vTitle) (assoc 'view-title exMeta)
                        (subst (cons 'view-id code) (assoc 'view-id exMeta) exMeta)))
                  )
                )
                (setq cachedCount (1+ cachedCount)
                      liveViews (cons (append item
                                        (list (cons 'ms-center (cdr (assoc 'ms-center exMeta)))
                                              (cons 'view-w    (cdr (assoc 'view-w exMeta)))
                                              (cons 'view-h    (cdr (assoc 'view-h exMeta)))
                                              (cons 'proj-shift (cdr (assoc 'proj-shift exMeta)))
                                              (cons 'old-code  oldCode)))
                                      liveViews))
              )
              ;; DIRTY OR NEW -> Generate ONLY this elevation view!
              (progn
                (if exFr
                  (progn
                    (setq oldCode (cdr (assoc 'view-id exMeta))
                          oldMsPt (cdr (assoc 'ms-center exMeta)))
                    (ms2d:delete-entities-by-view-tag ownerHandle oldCode)
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_TITLE"))
                    (util:safe-delete (nth 0 exFr))
                    (setq rebuiltCount (1+ rebuiltCount))
                  )
                  (setq oldCode nil oldMsPt nil newCount (1+ newCount))
                )
                (princ (strcat "\n  -> Projecting " vTitle "..."))
                (setq vEnts  (native:run-solprof doc mspace scratchLay solids others center3d vdir)
                      basis  (math:view-basis vdir)
                      dims   (geom:center-ms-ents-with-shift vEnts (not (member vKey '("TOP" "BOTTOM" "ISO"))))
                      vw     (if dims (nth 0 dims) spanX)
                      vh     (if dims (nth 1 dims) spanZ)
                      shX    (if dims (nth 2 dims) 0.0)
                      shY    (if dims (nth 3 dims) 0.0)
                      msPt   (if oldMsPt
                               oldMsPt
                               (stage:alloc-ms-slot existRects
                                 (if (member vKey '("TOP" "BOTTOM" "ISO")) 'TOP 'ELEV)
                                 baseMsX baseElevY baseTopY vw vh gapMS)))
                (setvar "CTAB" "Model")
                (ms2d:place-1to1-view-named doc mspace vEnts msPt targetScale ownerHandle code
                  blkPrefix code vTitle)
                (a2d:create-view-frame-ext mspace ownerHandle code vKey targetScale center3d msPt
                  vw vh (car basis) (cadr basis)
                  (list (cons 'sig (cdr (assoc 'sig item)))
                        (cons 'gizmo-handle gh)
                        (cons 'view-title vTitle)
                        (cons 'proj-shift (list shX shY 0.0))))
                (setq existRects (cons (list (car msPt) (cadr msPt) vw vh
                                             (if (member vKey '("TOP" "BOTTOM" "ISO")) 'TOP 'ELEV))
                                       existRects)
                      liveViews (cons (append item
                                        (list (cons 'ms-center msPt)
                                              (cons 'view-w vw)
                                              (cons 'view-h vh)
                                              (cons 'proj-shift (list shX shY 0.0))
                                              (cons 'old-code oldCode)))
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
            (setq gh      (cdr (assoc 'gizmo-handle item))
                  code    (cdr (assoc 'code item))
                  secSpec (cdr (assoc 'sec-spec item))
                  vTitle  (cdr (assoc 'view-title item))
                  ax      (cdr (assoc 'axis secSpec))
                  exFr    (cdr (assoc gh frameByGizmo))
                  exMeta  (if exFr (nth 1 exFr) nil))
            (if (and exFr
                     (= (cdr (assoc 'sig exMeta)) (cdr (assoc 'sig item)))
                     (ms2d:collect-entities-by-view-tag ownerHandle (cdr (assoc 'view-id exMeta)) T))
              ;; CACHE HIT! Zero ACIS Slicing / SOLPROF!
              (progn
                (setq oldCode (cdr (assoc 'view-id exMeta)))
                (if (/= (strcase oldCode) (strcase code))
                  (progn
                    (ms2d:retag-view-entities ownerHandle oldCode code)
                    (a2d:set-view-meta (nth 0 exFr)
                      (subst (cons 'view-title vTitle) (assoc 'view-title exMeta)
                        (subst (cons 'view-id code) (assoc 'view-id exMeta) exMeta)))
                  )
                )
                (setq cachedCount (1+ cachedCount)
                      liveSecs (cons (append item
                                       (list (cons 'ms-center  (cdr (assoc 'ms-center exMeta)))
                                             (cons 'view-w     (cdr (assoc 'view-w exMeta)))
                                             (cons 'view-h     (cdr (assoc 'view-h exMeta)))
                                             (cons 'basis-x    (cdr (assoc 'basis-x exMeta)))
                                             (cons 'basis-y    (cdr (assoc 'basis-y exMeta)))
                                             (cons 'proj-shift (cdr (assoc 'proj-shift exMeta)))
                                             (cons 'old-code   oldCode)))
                                     liveSecs))
              )
              ;; DIRTY OR NEW -> Cut & project ONLY this Section Plane!
              (progn
                (if exFr
                  (progn
                    (setq oldCode (cdr (assoc 'view-id exMeta))
                          oldMsPt (cdr (assoc 'ms-center exMeta)))
                    (ms2d:delete-entities-by-view-tag ownerHandle oldCode)
                    (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_TITLE"))
                    (util:safe-delete (nth 0 exFr))
                    (setq rebuiltCount (1+ rebuiltCount))
                  )
                  (setq oldCode nil oldMsPt nil newCount (1+ newCount))
                )
                (princ (strcat "\n  -> Cutting ACIS " vTitle "..."))
                (setq secMS (native:build-section-ms-geometry doc mspace scratchLay solids secSpec center3d)
                      basis (math:view-basis (car (sec:resolve-plane secSpec center3d)))
                      dims  (geom:center-ms-ents-with-shift secMS (/= ax 'Z))
                      vw    (if dims (nth 0 dims) spanX)
                      vh    (if dims (nth 1 dims) spanZ)
                      shX   (if dims (nth 2 dims) 0.0)
                      shY   (if dims (nth 3 dims) 0.0)
                      msPt  (if oldMsPt
                              oldMsPt
                              (stage:alloc-ms-slot existRects
                                (if (= ax 'Z) 'TOP 'ELEV)
                                baseMsX baseElevY baseTopY vw vh gapMS)))
                (setvar "CTAB" "Model")
                ;; Package visible/hidden SOLPROF curves & grouped A2D-SECTION cut+hatch into named blocks tagged with code ("S01")!
                (ms2d:place-1to1-view-named doc mspace secMS msPt targetScale ownerHandle code
                  blkPrefix code vTitle)
                (a2d:create-view-frame-ext mspace ownerHandle code (strcat "SEC_" (vl-princ-to-string ax))
                  targetScale center3d msPt vw vh (car basis) (cadr basis)
                  (list (cons 'sig (cdr (assoc 'sig item)))
                        (cons 'gizmo-handle gh)
                        (cons 'view-title vTitle)
                        (cons 'proj-shift (list shX shY 0.0))))
                (setq existRects (cons (list (car msPt) (cadr msPt) vw vh (if (= ax 'Z) 'TOP 'ELEV)) existRects)
                      liveSecs (cons (append item
                                       (list (cons 'ms-center  msPt)
                                             (cons 'view-w     vw)
                                             (cons 'view-h     vh)
                                             (cons 'basis-x    (car basis))
                                             (cons 'basis-y    (cadr basis))
                                             (cons 'proj-shift (list shX shY 0.0))
                                             (cons 'old-code   oldCode)))
                                     liveSecs))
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
          ;; PHASE B2: Canonical Top-Down 1:1 Model Space Layout & Forced Repositioning
          ;;   - Guarantees clear middle gap = max(ms-model-gap-ratio * maxSpan, 95 * uScale)
          ;;     from 3D model bottom (globalMinY) down to the top edge of the topmost 2D row.
          ;;   - Snaps EVERY live view/section (even if cached or manually moved) into exact
          ;;     collision-free canonical slots with zero re-projection!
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
                  oldCode  (cdr (assoc 'old-code item))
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
            (if (stage:relocate-view-to-pt ownerHandle code canonPt
                  (cdr (assoc 'ms-center item)) nil oldCode)
              (setq layoutShiftedAny T)
            )
            (stage:sync-view-title-block doc mspace ownerHandle oldCode code vTitle
              canonPt vh targetScale)
            (setq updatedViews
              (cons (subst (cons 'ms-center canonPt) (assoc 'ms-center item) item)
                    updatedViews))
          )
          (setq liveViews (reverse updatedViews))

          (foreach item liveSecs
            (setq code     (cdr (assoc 'code item))
                  oldCode  (cdr (assoc 'old-code item))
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
            (if (stage:relocate-view-to-pt ownerHandle code canonPt
                  (cdr (assoc 'ms-center item)) nil oldCode)
              (setq layoutShiftedAny T)
            )
            (stage:sync-view-title-block doc mspace ownerHandle oldCode code vTitle
              canonPt vh targetScale)
            (setq updatedSecs
              (cons (subst (cons 'ms-center canonPt) (assoc 'ms-center item) item)
                    updatedSecs))
          )
          (setq liveSecs (reverse updatedSecs))

          ;; ----------------------------------------------------------------
          ;; PHASE C: Refresh 1:1 Model Space Cutlines on FRONT / TOP Views
          ;; ----------------------------------------------------------------
          (setvar "CTAB" "Model")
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
            (ms2d:delete-entities-by-view-tag ownerHandle callTag)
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
            (setq gh      (cdr (assoc 'gizmo-handle item))
                  code    (cdr (assoc 'code item))
                  secCode (cdr (assoc 'parent-code item))
                  vTitle  (cdr (assoc 'view-title item))
                  localU  (cdr (assoc 'local-u item))
                  localV  (cdr (assoc 'local-v item))
                  effHW   (cdr (assoc 'hw item))
                  effHH   (cdr (assoc 'hh item))
                  detW    (max 2.0 (* 2.0 effHW))
                  detH    (max 2.0 (* 2.0 effHH))
                  shape   (cdr (assoc 'shape item))
                  mag     (cdr (assoc 'mag item))
                  callTag (strcat code "_CALLOUT")
                  exFr    (cdr (assoc gh frameByGizmo))
                  exMeta  (if exFr (nth 1 exFr) nil)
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
                                       0.0)
                      canonPt    (list (+ curTopX (* 0.5 detW)) baseTopY 0.0)
                      curTopX    (+ curTopX detW gapMS))

                (if (and exFr
                         (= (cdr (assoc 'sig exMeta)) (cdr (assoc 'sig item)))
                         (ms2d:collect-entities-by-view-tag ownerHandle (cdr (assoc 'view-id exMeta)) nil))
                  ;; CACHE HIT! Zero re-XCLIP — snap to exact canonical slot!
                  (progn
                    (setq oldCode (cdr (assoc 'view-id exMeta)))
                    (if (or (/= (strcase oldCode) (strcase code))
                            (/= (strcase (vl-princ-to-string (cdr (assoc 'parent-tag exMeta)))) (strcase secCode)))
                      (progn
                        (setq renumberedAny T)
                        (if (/= (strcase oldCode) (strcase code))
                          (progn
                            (ms2d:retag-view-entities ownerHandle oldCode code)
                            (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_CALLOUT"))
                          )
                        )
                        (a2d:set-view-meta (nth 0 exFr)
                          (subst (cons 'parent-tag secCode) (assoc 'parent-tag exMeta)
                            (subst (cons 'view-title vTitle) (assoc 'view-title exMeta)
                              (subst (cons 'view-id code) (assoc 'view-id exMeta) exMeta))))
                      )
                    )
                    (if (stage:relocate-view-to-pt ownerHandle code canonPt
                          (cdr (assoc 'ms-center exMeta)) T oldCode)
                      (setq layoutShiftedAny T)
                    )
                    (stage:sync-view-title-block doc mspace ownerHandle oldCode code vTitle
                      canonPt detH (* targetScale mag))
                    ;; Refresh detail callout block strictly onto parent Section's final canonical position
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
                  ;; DIRTY OR NEW -> Select FULL parent section geometry and XCLIP cleanly at canonPt!
                  (progn
                    (if exFr
                      (progn
                        (setq oldCode (cdr (assoc 'view-id exMeta)))
                        (if (or (> (abs (- (cdr (assoc 'view-w exMeta)) detW)) 2.0)
                                (> (abs (- (cdr (assoc 'view-h exMeta)) detH)) 2.0)
                                (> (vdist2d (cdr (assoc 'ms-center exMeta)) canonPt) 0.05))
                          (setq detSizeChanged T)
                        )
                        (ms2d:delete-entities-by-view-tag ownerHandle oldCode)
                        (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_TITLE"))
                        (ms2d:delete-entities-by-view-tag ownerHandle (strcat oldCode "_CALLOUT"))
                        (util:safe-delete (nth 0 exFr))
                        (setq rebuiltCount (1+ rebuiltCount))
                      )
                      (setq newCount (1+ newCount))
                    )
                    ;; Select 100% of parent Section's generated 1:1 entities (SOLPROF blocks, Regions, Hatches!)
                    (setq secEnts (ms2d:collect-entities-by-view-tag ownerHandle secCode T)
                          msPt    canonPt)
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
                            ;; Place attributed Drawing Title Block ("(D01) DETAIL") below the 1:1 Detail cutout!
                            (stage:sync-view-title-block doc mspace ownerHandle nil code vTitle
                              msPt detH (cdr (assoc 'vp-scale detMeta)))
                            ;; Place combined attributed Detail Callout Block ON the 1:1 parent Section view!
                            ;; (Dashed frame + 45-deg callout line + horizontal stepped landing + "#" attribute)
                            (ms2d:delete-entities-by-view-tag ownerHandle callTag)
                            (sym:place-detail-callout-block doc mspace srcPtOnSec effHW effHH shape code
                              (/ 1.0 (max 1e-6 targetScale)) ownerHandle callTag)

                            (setq liveDets (cons (append item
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
          ;; PHASE D2: Zero-Prompt RGB-to-Layer Sync from Editable Staging MText
          ;;           Updates all 2D projected blocks (E/S/D) in-place with zero SOLPROF!
          ;; ----------------------------------------------------------------
          (if (fboundp 'a2d:r2l-apply-to-assembly)
            (a2d:r2l-apply-to-assembly doc ownerHandle
              (append (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveViews)
                      (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveSecs)
                      (mapcar (function (lambda (x) (cdr (assoc 'code x)))) liveDets))
              targetScale)
          )

          ;; Advance global MS X cursor cleanly past this assembly's 1:1 canonical footprint
          (setq *A2D-MS2D-NEXT-X*
            (max (if *A2D-MS2D-NEXT-X* *A2D-MS2D-NEXT-X* (+ baseMsX maxSpan))
                 (+ (max curTopX curElevX) gapMS)))

          ;; ----------------------------------------------------------------
          ;; PHASE E: Smart Paper Space <Base>_2D Layout Preservation / Rebuild
          ;; ----------------------------------------------------------------
          (setq exist2dLay (sheet:find-layout (strcat baseName sfx))
                needSheetRebuild (or (null exist2dLay)
                                     (> obsoleteCount 0)
                                     (> newCount 0)
                                     renumberedAny
                                     detSizeChanged
                                     layoutShiftedAny
                                     cfgSheetChanged)
                createdLayouts nil)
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

          ;; Create <Base>_3D presentation sheet on first build (A2D-STAGE automatically frozen!)
          (if (and (= (a2d:cfg 'enable-3d-sheet) 1)
                   (null (sheet:find-layout lay3dName)))
            (progn
              (vl-catch-all-apply 'setvar (list "MAXACTVP" 64))
              (setq lay3dObj (sheet:create-layout doc lay3dName ownerHandle)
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
            )
          )

          (draft:hide-vpframe-layer doc)
          (if createdLayouts
            (progn (setvar "CTAB" (car createdLayouts)) (command "_.ZOOM" "_Extents"))
            (setvar "CTAB" "Model")
          )

          (setq tEnd    (* 86400.0 (getvar "TDUSRTIMER"))
                elapsed (max 0.0 (- tEnd tStart)))
          (princ (strcat "\n[A2D-BUILD OK] " baseName
                         " | E:" (itoa (length liveViews))
                         " S:" (itoa (length liveSecs))
                         " D:" (itoa (length liveDets))
                         " | Cached:" (itoa cachedCount)
                         " Updated:" (itoa rebuiltCount)
                         " Added:" (itoa newCount)
                         " Removed:" (itoa obsoleteCount)
                         " | Layout:" (if needSheetRebuild "Synced" "In-Place")
                         " (" (rtos elapsed 2 2) "s)"))
          (setq buildRes (list baseName createdLayouts))
        )
      )
    )
  )
  (if (fboundp 'a2d:cfg-restore-scoped) (a2d:cfg-restore-scoped))
  buildRes
)

;; ============================================================================
;; COMMAND 7: A2D-BUILD (Aliases: A2B, A2D-UPDATE)
;; 1-Click Smart Incremental Build/Update for all staged assemblies (or PickFirst selection).
;; ============================================================================
(defun c:A2D-BUILD ( / *error* doc mspace oldCmd oldOs oldLay oldTab oldXclip oldPslt
                       autoActive scratchLay ssPick i ent obj meta targetOwners
                       allGizmos ownerMap g own pair all3dEnts all3dBB usedBases
                       res clean-up restore-auto-cfg)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        oldTab     (getvar "CTAB")
        oldXclip   (getvar "XCLIPFRAME")
        oldPslt    (getvar "PSLTSCALE")
        scratchLay "_A2D_SCRATCH_STAGE"
        autoActive nil)

  (defun restore-auto-cfg ()
    (while (and (boundp '*A2D-STAGE-CFG-STACK*) *A2D-STAGE-CFG-STACK* (fboundp 'a2d:cfg-restore-scoped))
      (a2d:cfg-restore-scoped)
    )
    (if autoActive
      (progn (setq autoActive nil) (a2d:end-auto-cfg))
    )
  )

  (defun clean-up ( / sLay layRec lName toDel layEnt layVla o)
    (foreach o *A2D-SOLPROF-TMP* (util:safe-delete o))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach o *A2D-TEMP-ENTS* (util:safe-delete o))
    (setq *A2D-TEMP-ENTS* nil)
    (setq sLay (sheet:find-layout scratchLay))
    (if (util:live-vla-p sLay)
      (progn (vl-catch-all-apply 'setvar (list "CTAB" "Model")) (util:safe-delete sLay))
    )
    ;; Purge empty SOLPROF PV-*/PH-* layers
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
        (util:safe-delete (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
      )
    )
    (if (numberp oldCmd)   (vl-catch-all-apply 'setvar (list "CMDECHO"    oldCmd)))
    (if (numberp oldOs)    (vl-catch-all-apply 'setvar (list "OSMODE"     oldOs)))
    (if (and (= (type oldLay) 'STR) (/= oldLay "") (tblsearch "LAYER" oldLay))
      (vl-catch-all-apply 'setvar (list "CLAYER" oldLay))
    )
    (if (numberp oldXclip) (vl-catch-all-apply 'setvar (list "XCLIPFRAME" oldXclip)))
    (if (numberp oldPslt)  (vl-catch-all-apply 'setvar (list "PSLTSCALE"  oldPslt)))
    (a2d:undo-end doc)
    (restore-auto-cfg)
  )

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-BUILD Error]: " msg "\n"))
    )
    (foreach o *A2D-SOLPROF-TMP* (util:safe-delete o))
    (setq *A2D-SOLPROF-TMP* nil)
    (foreach o *A2D-TEMP-ENTS* (util:safe-delete o))
    (setq *A2D-TEMP-ENTS* nil)
    (if (numberp oldCmd)   (vl-catch-all-apply 'setvar (list "CMDECHO"    oldCmd)))
    (if (numberp oldOs)    (vl-catch-all-apply 'setvar (list "OSMODE"     oldOs)))
    (if (and (= (type oldLay) 'STR) (/= oldLay "") (tblsearch "LAYER" oldLay))
      (vl-catch-all-apply 'setvar (list "CLAYER" oldLay))
    )
    (if (numberp oldXclip) (vl-catch-all-apply 'setvar (list "XCLIPFRAME" oldXclip)))
    (if (numberp oldPslt)  (vl-catch-all-apply 'setvar (list "PSLTSCALE"  oldPslt)))
    (a2d:undo-reset doc)
    (restore-auto-cfg)
    (princ)
  )

  ;; Discover all staged assemblies in Model Space (filtered by PickFirst selection if any)
  (setq allGizmos (stage:collect-gizmos nil nil))
  (if (null allGizmos)
    (princ "\n[A2D-BUILD] No staged assemblies found on layer A2D-STAGE. Run A2D-STAGE (A2S) first.")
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
        (princ "\n[A2D-BUILD] None of the selected objects have staged gizmos.")
        (progn
          (a2d:begin-auto-cfg)
          (setq autoActive T)
          (a2d:undo-start doc)
          (setvar "CMDECHO"    0)
          (setvar "OSMODE"     0)
          (setvar "XCLIPFRAME" 0)
          (setvar "PSLTSCALE"  1)
          (setvar "CTAB"       "Model")
          (draft:ensure-layers doc)

          ;; Compute global 3D Y floor across staged assemblies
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
                        (nth 0 pair) (nth 1 pair) (nth 2 pair) usedBases scratchLay))
            (if res (setq usedBases (cons (strcase (car res)) usedBases)))
          )

          (clean-up)
        )
      )
    )
  )
  (princ)
)
(defun c:A2B () (c:A2D-BUILD))
(defun c:A2D-UPDATE () (c:A2D-BUILD))

(princ)
