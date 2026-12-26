;;; ============================================================================
;;; 12f_A2D_Dismantle.lsp - Intermediate Nested Block Dismantle & Segregation
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Role     : Level 6 - Sits between A2S (Stage) and A2B (Project):
;;;            Dismantles nested blocks into deduplicated live INSERT prototypes
;;;            in a 3D Component Segregation Bay, caches all assembled &
;;;            segregated coordinates/bboxes in A2D_MASTER_SCHEMA, renders an
;;;            editable COMPONENTS MText card, and supports on-demand 3D gizmos.
;;; Commands : A2D-DISMANTLE      (alias A2DIS)      - Dismantle/reconcile nested blocks
;;;            A2D-COMP-GIZMOS    (alias A2DIS-GIZ)  - Add/remove full 3D gizmos on a component
;;;            A2D-DISMANTLE-CARD (alias A2DIS-CARD) - Create or refresh editable COMPONENTS card
;;; Requires : 12a..12e, Schemas/A2D_MasterCache_Schema.lsp
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: COMPONENT XRECORD METADATA ("A2D_COMP_META") & DEFAULTS
;;; ----------------------------------------------------------------------------

(defun dism:set-comp-meta (obj metaAlist / extDict extEnt xEnt)
  (if (and (util:live-vla-p obj) metaAlist)
    (vl-catch-all-apply
      (function
        (lambda ()
          (setq extDict (vla-GetExtensionDictionary obj)
                extEnt  (vlax-vla-object->ename extDict))
          (if (dictsearch extEnt *A2D-COMP-META-XREC*)
            (dictremove extEnt *A2D-COMP-META-XREC*)
          )
          (setq xEnt
            (entmakex
              (list
                '(0 . "XRECORD")
                '(100 . "AcDbXrecord")
                (cons 1  (if (cdr (assoc 'master-owner metaAlist)) (cdr (assoc 'master-owner metaAlist)) ""))
                (cons 2  (if (cdr (assoc 'comp-id metaAlist))      (cdr (assoc 'comp-id metaAlist))      ""))
                (cons 3  (if (cdr (assoc 'block-name metaAlist))   (cdr (assoc 'block-name metaAlist))   ""))
                (cons 4  (if (cdr (assoc 'variant-key metaAlist))  (cdr (assoc 'variant-key metaAlist))  ""))
                (cons 5  (if (cdr (assoc 'parent-path metaAlist))  (cdr (assoc 'parent-path metaAlist))  ""))
                (cons 6  (if (cdr (assoc 'orient-mode metaAlist))  (cdr (assoc 'orient-mode metaAlist))  "LOCAL"))
                (cons 70 (fix (if (cdr (assoc 'qty metaAlist))     (cdr (assoc 'qty metaAlist))          1)))
              )
            )
          )
          (if xEnt (dictadd extEnt *A2D-COMP-META-XREC* xEnt))
        )
      )
    )
  )
)

(defun dism:read-comp-meta (entOrVla / vlaObj hasDict extDict extEnt rec)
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
                       (setq rec (dictsearch extEnt *A2D-COMP-META-XREC*)))
                (list
                  (cons 'master-owner (cdr (assoc 1 rec)))
                  (cons 'comp-id      (cdr (assoc 2 rec)))
                  (cons 'block-name   (cdr (assoc 3 rec)))
                  (cons 'variant-key  (cdr (assoc 4 rec)))
                  (cons 'parent-path  (cdr (assoc 5 rec)))
                  (cons 'orient-mode  (if (assoc 6 rec)  (cdr (assoc 6 rec))  "LOCAL"))
                  (cons 'qty          (if (assoc 70 rec) (cdr (assoc 70 rec)) 1))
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

(defun dism:default-settings ()
  (list
    (cons 'bay-side       (strcase (vl-princ-to-string (a2d:stage-dismantle-cfg 'bay-side "RIGHT"))))
    (cons 'bay-gap-ratio  (float (a2d:stage-dismantle-cfg 'bay-gap-ratio 0.45)))
    (cons 'default-orient (strcase (vl-princ-to-string (a2d:stage-dismantle-cfg 'default-orient "LOCAL"))))
    (cons 'default-views  (strcase (vl-princ-to-string (a2d:stage-dismantle-cfg 'default-views "FRONT|TOP|RIGHT|ISO"))))
    (cons 'show-qty-title (if (= (a2d:bool->int (a2d:stage-dismantle-cfg 'show-qty-title T)) 1) T nil))
    (cons 'project-master (if (= (a2d:bool->int (a2d:stage-dismantle-cfg 'project-master T)) 1) T nil))
  )
)

;; Collect all live segregated component INSERTs in Model Space (optionally filtered by masterOwner)
(defun dism:collect-live-components (masterOwnerOrNil / ss i ent obj cMeta res)
  (setq ss  (ssget "_X" '((0 . "INSERT") (410 . "Model") (-4 . "<NOT") (8 . "A2D-*") (-4 . "NOT>")))
        res nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (util:live-vla-p obj)
          (progn
            (setq cMeta (dism:read-comp-meta obj))
            (if (and cMeta
                     (or (null masterOwnerOrNil)
                         (= (strcase (cdr (assoc 'master-owner cMeta))) (strcase masterOwnerOrNil))))
              (setq res (cons (list (cons 'obj obj)
                                    (cons 'handle (vla-get-Handle obj))
                                    (cons 'meta cMeta))
                              res))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: NESTED BLOCK INSPECTOR & CONTENT HASHER (.NET + PURE-LISP FALLBACK)
;;; ----------------------------------------------------------------------------

(defun dism:ignorable-block-p (bName / u)
  (if (or (null bName) (/= (type bName) 'STR) (= bName ""))
    T
    (progn
      (setq u (strcase bName))
      (or (= (substr u 1 1) "*")
          (wcmatch u "A2D_GVIEW*,A2D_GSEC*,A2D_GDET*"))
    )
  )
)

;; Pure-LISP check if a block definition contains any non-ignorable child INSERTs
(defun dism:btr-has-children-lisp (bName / blkEnt sub ed typ subNm found)
  (setq blkEnt (tblobjname "BLOCK" bName)
        found  nil)
  (if blkEnt
    (progn
      (setq sub (entnext blkEnt))
      (while (and sub (not found))
        (setq ed  (entget sub)
              typ (if ed (cdr (assoc 0 ed)) ""))
        (if (= typ "INSERT")
          (progn
            (setq subNm (cdr (assoc 2 ed)))
            (if (not (dism:ignorable-block-p subNm))
              (setq found T)
            )
          )
        )
        (setq sub (entnext sub))
      )
    )
  )
  found
)

;; Deterministic pure-LISP content hash for a block definition (fallback when .NET unavailable)
(defun dism:hash-btr-lisp (bName visited / blkEnt sub ed typ subNm parts p10 scx scy scz rot
                                           acc s i len ch)
  (if (or (dism:ignorable-block-p bName) (member (strcase bName) visited))
    "00000000"
    (progn
      (setq visited (cons (strcase bName) visited)
            blkEnt  (tblobjname "BLOCK" bName)
            parts   nil)
      (if blkEnt
        (progn
          (setq sub (entnext blkEnt))
          (while sub
            (setq ed  (entget sub)
                  typ (if ed (cdr (assoc 0 ed)) ""))
            (if (and ed (not (member typ '("ENDBLK" "SEQEND" "VERTEX"))))
              (if (= typ "INSERT")
                (progn
                  (setq subNm (cdr (assoc 2 ed))
                        p10   (if (assoc 10 ed) (cdr (assoc 10 ed)) '(0.0 0.0 0.0))
                        scx   (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)
                        scy   (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0)
                        scz   (if (assoc 43 ed) (cdr (assoc 43 ed)) 1.0)
                        rot   (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
                  (if (not (dism:ignorable-block-p subNm))
                    (setq parts
                      (cons (strcat "BLK|" (strcase subNm) "|"
                                    (dism:hash-btr-lisp subNm visited) "|"
                                    (rtos (car p10) 2 1) "," (rtos (cadr p10) 2 1) "," (rtos (caddr p10) 2 1) "|"
                                    (rtos scx 2 2) "," (rtos scy 2 2) "," (rtos scz 2 2) "|"
                                    (rtos rot 2 3))
                            parts))
                  )
                )
                (setq parts
                  (cons (strcat typ "|"
                                (if (assoc 8 ed) (strcase (cdr (assoc 8 ed))) "0") "|"
                                (if (assoc 62 ed) (itoa (cdr (assoc 62 ed))) "256") "|"
                                (if (assoc 420 ed) (itoa (cdr (assoc 420 ed))) "0") "|"
                                (if (assoc 10 ed)
                                  (strcat (rtos (car (cdr (assoc 10 ed))) 2 1) ","
                                          (rtos (cadr (cdr (assoc 10 ed))) 2 1))
                                  "0"))
                        parts))
              )
            )
            (setq sub (entnext sub))
          )
        )
      )
      (setq parts (vl-sort parts '<)
            acc   2166136261.0)
      (foreach s parts
        (setq i 1 len (strlen s))
        (while (<= i len)
          (setq ch  (ascii (substr s i 1))
                acc (rem (+ (* acc 131.0) (float ch)) 2147483647.0)
                i   (1+ i))
        )
      )
      (strcat "L" (itoa (fix acc)) "_" (itoa (length parts)))
    )
  )
)

;; Public block content hasher: uses .NET ACIS/B-Rep FNV-1a hash when loaded, pure-LISP fallback otherwise
(defun dism:hash-block-def (blkNameOrHandle / netRes en ed bName)
  (setq netRes nil)
  (if (and (fboundp 'CadSetup:A2dHashBlockDef) (= (type blkNameOrHandle) 'STR) (> (strlen blkNameOrHandle) 0))
    (progn
      (setq netRes (vl-catch-all-apply 'CadSetup:A2dHashBlockDef (list blkNameOrHandle)))
      (if (or (vl-catch-all-error-p netRes) (not (= (type netRes) 'STR)) (= netRes ""))
        (setq netRes nil)
      )
    )
  )
  (if netRes
    netRes
    (progn
      (setq bName blkNameOrHandle)
      (if (and (= (type blkNameOrHandle) 'STR)
               (null (tblsearch "BLOCK" blkNameOrHandle))
               (setq en (handent blkNameOrHandle))
               (setq ed (entget en))
               (= (cdr (assoc 0 ed)) "INSERT"))
        (setq bName (cdr (assoc 2 ed)))
      )
      (if (and (= (type bName) 'STR) (tblsearch "BLOCK" bName))
        (dism:hash-btr-lisp bName nil)
        "EMPTY"
      )
    )
  )
)

;; Pure-LISP recursive local extents of a block definition (via temporary non-exploded bbox or sub-entity scan)
(defun dism:btr-local-bbox-lisp (doc bName / mspace tmpIns bb)
  (setq bb nil)
  (if (and doc (tblsearch "BLOCK" bName))
    (progn
      (setq mspace (vla-get-ModelSpace doc)
            tmpIns (vl-catch-all-apply 'vla-InsertBlock
                     (list mspace (vlax-3d-point 0.0 0.0 0.0) bName 1.0 1.0 1.0 0.0)))
      (if (and tmpIns (not (vl-catch-all-error-p tmpIns)) (util:live-vla-p tmpIns))
        (progn
          (setq bb (geom:get-bbox tmpIns))
          (util:safe-delete tmpIns)
        )
      )
    )
  )
  (if bb bb (list '(0.0 0.0 0.0) '(0.0 0.0 0.0)))
)

;; Transform local 3D point by rigid/scaled parent basis (p0 xAx yAx zAx sx sy sz)
(defun dism:xform-pt (pt xf / p0 xAx yAx zAx sx sy sz)
  (setq p0  (cdr (assoc 'p0 xf))
        xAx (cdr (assoc 'x-ax xf))
        yAx (cdr (assoc 'y-ax xf))
        zAx (cdr (assoc 'z-ax xf))
        sx  (float (cdr (assoc 'sx xf)))
        sy  (float (cdr (assoc 'sy xf)))
        sz  (float (cdr (assoc 'sz xf))))
  (v+ p0
      (v+ (v* xAx (* (float (car pt))   sx))
          (v+ (v* yAx (* (float (cadr pt))  sy))
              (v* zAx (* (float (caddr pt)) sz)))))
)

;; Pure-LISP nested block inspector fallback (used when .NET is not loaded, e.g. accoreconsole)
(defun dism:inspect-nested-lisp (doc rootObj expandKeysList /
                                 rootName rootXf expandU looseCount rows walk-btr)
  (setq rootName   (vla-get-EffectiveName rootObj)
        rootXf     (stage:read-blk-transform rootObj)
        expandU    (mapcar 'strcase (if (listp expandKeysList) expandKeysList nil))
        looseCount 0
        rows       nil)

  (defun walk-btr (bName parentXf parentPath parentBlk depth visited /
                   blkEnt sub ed typ subNm subP0 subSx subSy subSz subRot subNorm
                   ocsX ocsY locX locY locZ effX effY effZ wOrigin wX wY wZ
                   wSx wSy wSz sgnX sgnY sgnZ isMir sMin sMax nonUni
                   vKey curPath hasCh hVal locBB locMin locMax childXf
                   cPts cMinX cMinY cMinZ cMaxX cMaxY cMaxZ cx cy cz pt wPt wRot)
    (if (and (<= depth 16) (not (member (strcase bName) visited)))
      (progn
        (setq visited (cons (strcase bName) visited)
              blkEnt  (tblobjname "BLOCK" bName))
        (if blkEnt
          (progn
            (setq sub (entnext blkEnt))
            (while sub
              (setq ed  (entget sub)
                    typ (if ed (cdr (assoc 0 ed)) ""))
              (cond
                ((= typ "INSERT")
                  (setq subNm (cdr (assoc 2 ed)))
                  (if (not (dism:ignorable-block-p subNm))
                    (progn
                      (setq subP0   (if (assoc 10 ed)  (cdr (assoc 10 ed))  '(0.0 0.0 0.0))
                            subSx   (float (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0))
                            subSy   (float (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0))
                            subSz   (float (if (assoc 43 ed) (cdr (assoc 43 ed)) 1.0))
                            subRot  (float (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
                            subNorm (vnorm (if (assoc 210 ed) (cdr (assoc 210 ed)) '(0.0 0.0 1.0)))
                            ocsX    (vnorm (trans '(1.0 0.0 0.0) subNorm 0 T))
                            ocsY    (vnorm (trans '(0.0 1.0 0.0) subNorm 0 T))
                            locX    (vnorm (v+ (v* ocsX (cos subRot)) (v* ocsY (sin subRot))))
                            locY    (vnorm (v+ (v* ocsX (- (sin subRot))) (v* ocsY (cos subRot))))
                            locZ    subNorm
                            wOrigin (dism:xform-pt subP0 parentXf)
                            wX      (vnorm (v+ (v* (cdr (assoc 'x-ax parentXf)) (car locX))
                                               (v+ (v* (cdr (assoc 'y-ax parentXf)) (cadr locX))
                                                   (v* (cdr (assoc 'z-ax parentXf)) (caddr locX)))))
                            wY      (vnorm (v+ (v* (cdr (assoc 'x-ax parentXf)) (car locY))
                                               (v+ (v* (cdr (assoc 'y-ax parentXf)) (cadr locY))
                                                   (v* (cdr (assoc 'z-ax parentXf)) (caddr locY)))))
                            wZ      (vnorm (v+ (v* (cdr (assoc 'x-ax parentXf)) (car locZ))
                                               (v+ (v* (cdr (assoc 'y-ax parentXf)) (cadr locZ))
                                                   (v* (cdr (assoc 'z-ax parentXf)) (caddr locZ)))))
                            wSx     (* (float (cdr (assoc 'sx parentXf))) subSx)
                            wSy     (* (float (cdr (assoc 'sy parentXf))) subSy)
                            wSz     (* (float (cdr (assoc 'sz parentXf))) subSz)
                            sgnX    (if (< wSx 0.0) -1.0 1.0)
                            sgnY    (if (< wSy 0.0) -1.0 1.0)
                            sgnZ    (if (< wSz 0.0) -1.0 1.0)
                            isMir   (< (* sgnX sgnY sgnZ) 0.0)
                            sMin    (min (max 1e-4 (abs wSx)) (max 1e-4 (abs wSy)) (max 1e-4 (abs wSz)))
                            sMax    (max (max 1e-4 (abs wSx)) (max 1e-4 (abs wSy)) (max 1e-4 (abs wSz)))
                            nonUni  (> (/ sMax sMin) 1.02)
                            vKey    subNm)
                      (if isMir
                        (setq vKey (strcat vKey "|MIR_"
                                           (if (< sgnX 0.0) "N" "P")
                                           (if (< sgnY 0.0) "N" "P")
                                           (if (< sgnZ 0.0) "N" "P")))
                      )
                      (if nonUni
                        (setq vKey (strcat vKey "|SCL_" (rtos (abs wSx) 2 2) "_"
                                           (rtos (abs wSy) 2 2) "_" (rtos (abs wSz) 2 2)))
                      )
                      (setq curPath (if (= parentPath "") subNm (strcat parentPath "/" subNm))
                            hasCh   (if (dism:btr-has-children-lisp subNm) 1 0)
                            hVal    (dism:hash-btr-lisp subNm nil)
                            locBB   (dism:btr-local-bbox-lisp doc subNm)
                            locMin  (car locBB)
                            locMax  (cadr locBB)
                            childXf (list (cons 'p0 wOrigin) (cons 'x-ax wX) (cons 'y-ax wY) (cons 'z-ax wZ)
                                          (cons 'sx wSx) (cons 'sy wSy) (cons 'sz wSz))
                            wRot    (atan (cadr wX) (car wX)))
                      ;; Compute exact world bbox across all 8 corners
                      (setq cMinX nil cMinY nil cMinZ nil cMaxX nil cMaxY nil cMaxZ nil)
                      (foreach cx (list (car locMin) (car locMax))
                        (foreach cy (list (cadr locMin) (cadr locMax))
                          (foreach cz (list (caddr locMin) (caddr locMax))
                            (setq wPt (dism:xform-pt (list cx cy cz) childXf))
                            (if (null cMinX)
                              (setq cMinX (car wPt) cMinY (cadr wPt) cMinZ (caddr wPt)
                                    cMaxX (car wPt) cMaxY (cadr wPt) cMaxZ (caddr wPt))
                              (setq cMinX (min cMinX (car wPt))   cMinY (min cMinY (cadr wPt))   cMinZ (min cMinZ (caddr wPt))
                                    cMaxX (max cMaxX (car wPt))   cMaxY (max cMaxY (cadr wPt))   cMaxZ (max cMaxZ (caddr wPt)))
                            )
                          )
                        )
                      )
                      (setq rows
                        (cons
                          (list subNm vKey curPath parentBlk depth hasCh hVal
                                locMin locMax (list sgnX sgnY sgnZ)
                                wOrigin wZ wRot (list wSx wSy wSz)
                                (list cMinX cMinY cMinZ) (list cMaxX cMaxY cMaxZ))
                          rows))
                      (if (and (= hasCh 1)
                               (or (member (strcase vKey) expandU)
                                   (member (strcase subNm) expandU)
                                   (member (strcase curPath) expandU)))
                        (walk-btr subNm childXf curPath vKey (1+ depth) visited)
                      )
                    )
                  )
                )
                ((and (= depth 1) (member typ '("3DSOLID" "BODY" "SURFACE" "PLANESURFACE" "MESH" "3DFACE")))
                  (setq looseCount (1+ looseCount))
                )
              )
              (setq sub (entnext sub))
            )
          )
        )
      )
    )
  )

  (walk-btr rootName rootXf rootName "" 1 nil)
  (list looseCount (reverse rows))
)

;; Unified Nested Block Inspector: returns (list looseCount instanceRows)
(defun dism:inspect-nested-blocks (doc rootObj expandKeysList / h netRes)
  (if (and (util:live-vla-p rootObj) (= (vla-get-ObjectName rootObj) "AcDbBlockReference"))
    (progn
      (setq h      (vla-get-Handle rootObj)
            netRes nil)
      (if (fboundp 'CadSetup:A2dInspectBlockChildren)
        (progn
          (setq netRes (vl-catch-all-apply 'CadSetup:A2dInspectBlockChildren
                         (list h (if expandKeysList expandKeysList nil))))
          (if (or (vl-catch-all-error-p netRes) (not (listp netRes)) (< (length netRes) 2))
            (setq netRes nil)
          )
        )
      )
      (if netRes
        netRes
        (dism:inspect-nested-lisp doc rootObj expandKeysList)
      )
    )
    (list 0 nil)
  )
)

;; Fast check for A2S optional prompt: returns (list uniqueCount totalInstCount looseCount) or nil
(defun dism:has-nested-blocks-p (doc entVlaList / firstObj res looseCnt rows uniqKeys r vk)
  (setq firstObj (car entVlaList))
  (if (and (= (length entVlaList) 1)
           (util:live-vla-p firstObj)
           (= (vla-get-ObjectName firstObj) "AcDbBlockReference"))
    (progn
      (setq res      (dism:inspect-nested-blocks doc firstObj nil)
            looseCnt (nth 0 res)
            rows     (nth 1 res)
            uniqKeys nil)
      (foreach r rows
        (setq vk (strcase (nth 1 r)))
        (if (not (member vk uniqKeys))
          (setq uniqKeys (cons vk uniqKeys))
        )
      )
      (if rows
        (list (length uniqKeys) (length rows) looseCnt)
        nil
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: DEDUPLICATION, HIERARCHICAL IDS & MASTER SCHEMA MERGING
;;; ----------------------------------------------------------------------------

(defun dism:union-bbox-pair (bMin1 bMax1 bMin2 bMax2)
  (if (null bMin1)
    (list bMin2 bMax2)
    (list
      (list (min (car bMin1)   (car bMin2))
            (min (cadr bMin1)  (cadr bMin2))
            (min (caddr bMin1) (caddr bMin2)))
      (list (max (car bMax1)   (car bMax2))
            (max (cadr bMax1)  (cadr bMax2))
            (max (caddr bMax1) (caddr bMax2)))
    )
  )
)

(defun dism:parse-top-comp-num (cid / s)
  (if (and (= (type cid) 'STR) (> (strlen cid) 1) (= (strcase (substr cid 1 1)) "C"))
    (progn
      (setq s (substr cid 2))
      (if (vl-string-search "." s)
        (atoi (substr s 1 (vl-string-search "." s)))
        (atoi s)
      )
    )
    0
  )
)

(defun dism:fmt-top-comp-id (n / s)
  (setq s (itoa (max 1 (fix n))))
  (if (< (strlen s) 2) (setq s (strcat "0" s)))
  (strcat "C" s)
)

;; Deduplicate raw nested block instances by variantKey, preserving existing comp-id,
;; comp-owner handles, cached views/sheets, and user card overrides!
;; Returns ordered list of merged COMPONENT alists (ready for bay placement & caching).
(defun dism:deduplicate-and-merge (masterOwner rawRows prevComps cardRows settings /
                                   groups grpOrder r vk gEntry instRec
                                   prevByKey cardByKey cardById maxTopNum p c cid num
                                   usedIds mergedKeys merged m pRec cRow parentVk parentId
                                   childSeqMap pSeq newCid blkName pPath pBlk depth hasCh
                                   cHash locMin locMax scSign instList uMin uMax bbRes
                                   dispBase indentStr i dispName projFlag expFlag oriMode gMode vSpec
                                   defOrient defViews cPrevViews cPrevSheets cPrevOwner cPrevSegOrigin
                                   cPrevSegNorm cPrevSegRot cPrevSegSc cPrevSegAnc cPrevSegMin cPrevSegMax
                                   cPrevZone2d cPrevZone3dMin cPrevZone3dMax)
  (setq defOrient (cache:alist-get settings 'default-orient "LOCAL")
        defViews  (cache:alist-get settings 'default-views  "FRONT|TOP|RIGHT|ISO")
        groups    nil
        grpOrder  nil)

  ;; 1. Group raw instances by variantKey while preserving deterministic encounter order
  (foreach r rawRows
    (setq vk      (strcase (nth 1 r))
          instRec (list
                    (cons 'parent-path  (nth 2 r))
                    (cons 'world-origin (nth 10 r))
                    (cons 'world-normal (nth 11 r))
                    (cons 'world-rot    (nth 12 r))
                    (cons 'world-scale  (nth 13 r))
                    (cons 'world-min    (nth 14 r))
                    (cons 'world-max    (nth 15 r))))
    (if (setq gEntry (assoc vk groups))
      (setq groups
        (subst
          (cons vk (append (cdr gEntry) (list (list r instRec))))
          gEntry
          groups))
      (setq groups   (cons (cons vk (list (list r instRec))) groups)
            grpOrder (cons vk grpOrder))
    )
  )
  (setq grpOrder (reverse grpOrder))

  ;; 2. Index previous cached components & live card rows
  (setq prevByKey nil cardByKey nil cardById nil maxTopNum 0 usedIds nil)
  (foreach p prevComps
    (setq cid (cache:alist-get p 'comp-id "")
          vk  (strcase (cache:alist-get p 'variant-key (cache:alist-get p 'block-name "")))
          num (dism:parse-top-comp-num cid))
    (if (> num maxTopNum) (setq maxTopNum num))
    (if (/= cid "") (setq usedIds (cons (strcase cid) usedIds)))
    (if (/= vk "")  (setq prevByKey (cons (cons vk p) prevByKey)))
  )
  (foreach c cardRows
    (setq cid (strcase (cache:alist-get c 'comp-id ""))
          vk  (strcase (cache:alist-get c 'variant-key "")))
    (if (/= cid "") (setq cardById  (cons (cons cid c) cardById)))
    (if (/= vk "")  (setq cardByKey (cons (cons vk c)  cardByKey)))
  )

  ;; 3. Build merged component records
  (setq merged nil mergedKeys nil childSeqMap nil)
  (foreach vk grpOrder
    (setq gEntry   (cdr (assoc vk groups))
          r        (car (car gEntry))
          instList (mapcar 'cadr gEntry)
          blkName  (nth 0 r)
          pPath    (nth 2 r)
          pBlk     (nth 3 r)
          depth    (nth 4 r)
          hasCh    (= (nth 5 r) 1)
          cHash    (nth 6 r)
          locMin   (nth 7 r)
          locMax   (nth 8 r)
          scSign   (nth 9 r)
          pRec     (cdr (assoc vk prevByKey))
          cRow     (or (if pRec (cdr (assoc (strcase (cache:alist-get pRec 'comp-id "")) cardById)) nil)
                       (cdr (assoc vk cardByKey))))

    ;; Union assembled 3D bbox across all QTY instances inside Master
    (setq uMin nil uMax nil)
    (foreach instRec instList
      (setq bbRes (dism:union-bbox-pair uMin uMax
                    (cdr (assoc 'world-min instRec))
                    (cdr (assoc 'world-max instRec)))
            uMin  (car bbRes)
            uMax  (cadr bbRes))
    )

    ;; Resolve stable hierarchical ID (preserve existing ID, else allocate C01.. or ParentID.1..)
    (setq parentId "")
    (if (and (> depth 1) (/= pBlk ""))
      (progn
        (setq parentVk (strcase pBlk))
        (foreach m merged
          (if (= (strcase (cache:alist-get m 'variant-key "")) parentVk)
            (setq parentId (cache:alist-get m 'comp-id ""))
          )
        )
      )
    )
    (cond
      ((and pRec (/= (cache:alist-get pRec 'comp-id "") ""))
        (setq newCid (cache:alist-get pRec 'comp-id ""))
      )
      ((/= parentId "")
        (setq pSeq (if (assoc (strcase parentId) childSeqMap)
                     (1+ (cdr (assoc (strcase parentId) childSeqMap)))
                     1))
        (while (member (strcase (strcat parentId "." (itoa pSeq))) usedIds)
          (setq pSeq (1+ pSeq))
        )
        (if (assoc (strcase parentId) childSeqMap)
          (setq childSeqMap (subst (cons (strcase parentId) pSeq) (assoc (strcase parentId) childSeqMap) childSeqMap))
          (setq childSeqMap (cons (cons (strcase parentId) pSeq) childSeqMap))
        )
        (setq newCid  (strcat parentId "." (itoa pSeq))
              usedIds (cons (strcase newCid) usedIds))
      )
      (T
        (setq maxTopNum (1+ maxTopNum)
              newCid    (dism:fmt-top-comp-id maxTopNum))
        (while (member (strcase newCid) usedIds)
          (setq maxTopNum (1+ maxTopNum)
                newCid    (dism:fmt-top-comp-id maxTopNum))
        )
        (setq usedIds (cons (strcase newCid) usedIds))
      )
    )

    ;; Indented display name for expanded nested children
    (setq indentStr "" i 1)
    (while (< i depth) (setq indentStr (strcat indentStr "  ") i (1+ i)))
    (setq dispBase (if (wcmatch (strcase (nth 1 r)) "*|MIR_*")
                     (strcat blkName " [MIR]")
                     blkName)
          dispName (if (> depth 1) (strcat indentStr "|- " dispBase) dispBase))

    ;; Resolve user-editable settings (Card overrides PrevCache overrides Defaults)
    (setq projFlag (cond
                     ((and cRow (assoc 'project cRow)) (cdr (assoc 'project cRow)))
                     ((and pRec (assoc 'project pRec)) (cdr (assoc 'project pRec)))
                     (T T))
          expFlag  (if hasCh
                     (cond
                       ((and cRow (assoc 'expanded cRow)) (cdr (assoc 'expanded cRow)))
                       ((and pRec (assoc 'expanded pRec)) (cdr (assoc 'expanded pRec)))
                       (T nil))
                     nil)
          oriMode  (cond
                     ((and cRow (assoc 'orient-mode cRow)) (strcase (cdr (assoc 'orient-mode cRow))))
                     ((and pRec (assoc 'orient-mode pRec)) (strcase (cdr (assoc 'orient-mode pRec))))
                     (T defOrient))
          gMode    (cond
                     ((and cRow (assoc 'gizmo-mode cRow)) (strcase (cdr (assoc 'gizmo-mode cRow))))
                     ((and pRec (assoc 'gizmo-mode pRec)) (strcase (cdr (assoc 'gizmo-mode pRec))))
                     (T "CARD"))
          vSpec    (cond
                     ((and cRow (assoc 'views-spec cRow) (/= (cdr (assoc 'views-spec cRow)) ""))
                      (strcase (cdr (assoc 'views-spec cRow))))
                     ((and pRec (assoc 'views-spec pRec) (/= (cdr (assoc 'views-spec pRec)) ""))
                      (strcase (cdr (assoc 'views-spec pRec))))
                     (T defViews)))

    ;; Preserve existing segregated handle, origin, zones, and cached views/sheets
    (setq cPrevOwner     (if pRec (cache:alist-get pRec 'comp-owner "") "")
          cPrevSegOrigin (if pRec (cache:alist-get pRec 'seg-origin-pt nil) nil)
          cPrevSegNorm   (if pRec (cache:alist-get pRec 'seg-normal '(0.0 0.0 1.0)) '(0.0 0.0 1.0))
          cPrevSegRot    (if pRec (cache:alist-get pRec 'seg-rot 0.0) 0.0)
          cPrevSegSc     (if pRec (cache:alist-get pRec 'seg-scale scSign) scSign)
          cPrevSegAnc    (if pRec (cache:alist-get pRec 'seg-anchor-3d nil) nil)
          cPrevSegMin    (if pRec (cache:alist-get pRec 'seg-bbox-min nil) nil)
          cPrevSegMax    (if pRec (cache:alist-get pRec 'seg-bbox-max nil) nil)
          cPrevZone3dMin (if pRec (cache:alist-get pRec 'zone-3d-min nil) nil)
          cPrevZone3dMax (if pRec (cache:alist-get pRec 'zone-3d-max nil) nil)
          cPrevZone2d    (if pRec (cache:alist-get pRec 'zone-2d-box nil) nil)
          cPrevViews     (if pRec (cache:alist-get pRec 'views nil) nil)
          cPrevSheets    (if pRec (cache:alist-get pRec 'sheets nil) nil))

    (setq mergedKeys (cons vk mergedKeys)
          merged
            (cons
              (list
                (cons 'comp-id             newCid)
                (cons 'master-owner        masterOwner)
                (cons 'comp-owner          cPrevOwner)
                (cons 'block-name          blkName)
                (cons 'variant-key         (nth 1 r))
                (cons 'display-name        dispName)
                (cons 'parent-path         pPath)
                (cons 'parent-comp-id      parentId)
                (cons 'depth               depth)
                (cons 'qty                 (length instList))
                (cons 'has-children        hasCh)
                (cons 'expanded            expFlag)
                (cons 'project             projFlag)
                (cons 'orient-mode         oriMode)
                (cons 'gizmo-mode          gMode)
                (cons 'views-spec          vSpec)
                (cons 'scale-sign          scSign)
                (cons 'assembled-instances instList)
                (cons 'assembled-bbox-min  uMin)
                (cons 'assembled-bbox-max  uMax)
                (cons 'local-bbox-min      locMin)
                (cons 'local-bbox-max      locMax)
                (cons 'seg-origin-pt       cPrevSegOrigin)
                (cons 'seg-normal          cPrevSegNorm)
                (cons 'seg-rot             cPrevSegRot)
                (cons 'seg-scale           cPrevSegSc)
                (cons 'seg-anchor-3d       cPrevSegAnc)
                (cons 'seg-bbox-min        cPrevSegMin)
                (cons 'seg-bbox-max        cPrevSegMax)
                (cons 'zone-3d-min         cPrevZone3dMin)
                (cons 'zone-3d-max         cPrevZone3dMax)
                (cons 'zone-2d-box         cPrevZone2d)
                (cons 'content-hash        cHash)
                (cons 'status              (if expFlag "EXPANDED" (if projFlag "ACTIVE" "SKIPPED")))
                (cons 'views               cPrevViews)
                (cons 'sheets              cPrevSheets)
              )
              merged))
  )

  ;; 4. Preserve previously cached components removed in a newer STEP revision as MISSING_IN_MASTER
  (foreach p prevComps
    (setq vk (strcase (cache:alist-get p 'variant-key (cache:alist-get p 'block-name ""))))
    (if (and (/= vk "") (not (member vk mergedKeys)))
      (setq merged
        (cons
          (cache:alist-set
            (cache:alist-set p 'status "MISSING_IN_MASTER")
            'project nil)
          merged))
    )
  )

  (reverse merged)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 4: 3D COMPONENT SEGREGATION BAY PLACEMENT & 3D ZONE BOXES
;;; ----------------------------------------------------------------------------

;; Compute outer 3D footprint of Master Assembly + gizmos + CFG/R2L/COMP MText cards
(defun dism:master-footprint-with-cards (masterOwner asmMinP asmMaxP /
                                         stageBB p1 p2 minX minY minZ maxX maxY maxZ
                                         cardRec cardObj bb c1 c2)
  (setq stageBB (if (fboundp 'stage:get-stage-bbox)
                  (stage:get-stage-bbox masterOwner asmMinP asmMaxP)
                  (list asmMinP asmMaxP))
        p1      (car stageBB)
        p2      (cadr stageBB)
        minX    (float (car p1))  minY (float (cadr p1))  minZ (float (caddr p1))
        maxX    (float (car p2))  maxY (float (cadr p2))  maxZ (float (caddr p2)))
  (foreach cardRec (list (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext masterOwner) nil)
                         (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext masterOwner) nil)
                         (dism:find-comp-card masterOwner))
    (if (and cardRec (util:live-vla-p (setq cardObj (cdr (assoc 'obj cardRec)))))
      (progn
        (setq bb (if (fboundp 'geom:get-bbox) (geom:get-bbox cardObj) nil))
        (if (and bb (listp (car bb)) (listp (cadr bb)))
          (progn
            (setq c1 (car bb) c2 (cadr bb))
            (setq minX (min minX (float (car c1)))
                  minY (min minY (float (cadr c1)))
                  maxX (max maxX (float (car c2)))
                  maxY (max maxY (float (cadr c2))))
          )
        )
      )
    )
  )
  (list (list minX minY minZ) (list maxX maxY maxZ))
)

;; Draw 3D wireframe Zone Boxes for all Segregated Components + outer Component Bay on A2D-ZONE
(defun dism:draw-comp-bay-zones (doc mspace masterOwner rawName comps bayBox /
                                 zoneLay zoneLayObj colBay colComp
                                 c cid bName qty cOwn p1 p2 x1 y1 z1 x2 y2 z2 maxSpan pad3d lblH)
  (setq zoneLay (a2d:layer-name "ZONE")
        colBay  '(RGB 75 235 190)   ;; Outer Component Segregation Bay (Mint-Teal)
        colComp '(RGB 45 215 245))  ;; Individual Component 3D Zone (Electric Cyan)

  ;; Ensure A2D-ZONE layer exists (hidden by default)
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

  ;; Clear any previous COMP_BAY_3D zones owned by masterOwner
  (dism:clear-bay-zones masterOwner zoneLay)

  ;; Draw individual Component 3D Zone wireframes
  (foreach c comps
    (setq cOwn (cache:alist-get c 'comp-owner "")
          p1   (cache:alist-get c 'seg-bbox-min nil)
          p2   (cache:alist-get c 'seg-bbox-max nil))
    (if (and (/= cOwn "") p1 p2 (/= (cache:alist-get c 'status "") "MISSING_IN_MASTER"))
      (progn
        (setq cid     (cache:alist-get c 'comp-id "")
              bName   (cache:alist-get c 'block-name "")
              qty     (cache:alist-get c 'qty 1)
              maxSpan (max 10.0 (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) (- (caddr p2) (caddr p1)))
              pad3d   (max 15.0 (* 0.04 maxSpan))
              x1      (- (float (car p1))   pad3d)
              y1      (- (float (cadr p1))  pad3d)
              z1      (- (float (caddr p1)) pad3d)
              x2      (+ (float (car p2))   pad3d)
              y2      (+ (float (cadr p2))  pad3d)
              z2      (+ (float (caddr p2)) pad3d)
              lblH    (max 10.0 (* 0.035 maxSpan)))
        (dism:clear-comp-zone-3d cOwn zoneLay)
        (stage:add-zone-line3d mspace (list x1 y1 z1) (list x2 y1 z1) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x2 y1 z1) (list x2 y2 z1) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x2 y2 z1) (list x1 y2 z1) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x1 y2 z1) (list x1 y1 z1) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x1 y1 z2) (list x2 y1 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x2 y1 z2) (list x2 y2 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x2 y2 z2) (list x1 y2 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x1 y2 z2) (list x1 y1 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x1 y1 z1) (list x1 y1 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x2 y1 z1) (list x2 y1 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x2 y2 z1) (list x2 y2 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-line3d mspace (list x1 y2 z1) (list x1 y2 z2) zoneLay colComp cOwn "COMP_ZONE_3D")
        (stage:add-zone-label mspace
          (list x1 (+ y2 (* 0.35 lblH)) z2)
          (strcat "[" cid "] " bName (if (> qty 1) (strcat " (x" (itoa qty) ")") ""))
          lblH zoneLay colComp cOwn "COMP_ZONE_3D" cid)
      )
    )
  )

  ;; Draw Outer Component Segregation Bay Zone Box
  (if (and bayBox (= (length bayBox) 6))
    (progn
      (setq maxSpan (max 20.0 (- (nth 3 bayBox) (nth 0 bayBox))
                              (- (nth 4 bayBox) (nth 1 bayBox))
                              (- (nth 5 bayBox) (nth 2 bayBox)))
            pad3d   (max 40.0 (* 0.03 maxSpan))
            x1      (- (float (nth 0 bayBox)) pad3d)
            y1      (- (float (nth 1 bayBox)) pad3d)
            z1      (- (float (nth 2 bayBox)) pad3d)
            x2      (+ (float (nth 3 bayBox)) pad3d)
            y2      (+ (float (nth 4 bayBox)) pad3d)
            z2      (+ (float (nth 5 bayBox)) pad3d)
            lblH    (max 14.0 (* 0.025 maxSpan)))
      (stage:add-zone-line3d mspace (list x1 y1 z1) (list x2 y1 z1) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x2 y1 z1) (list x2 y2 z1) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x2 y2 z1) (list x1 y2 z1) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x1 y2 z1) (list x1 y1 z1) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x1 y1 z2) (list x2 y1 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x2 y1 z2) (list x2 y2 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x2 y2 z2) (list x1 y2 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x1 y2 z2) (list x1 y1 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x1 y1 z1) (list x1 y1 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x2 y1 z1) (list x2 y1 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x2 y2 z1) (list x2 y2 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-line3d mspace (list x1 y2 z1) (list x1 y2 z2) zoneLay colBay masterOwner "COMP_BAY_3D")
      (stage:add-zone-label mspace
        (list x1 (+ y2 (* 0.4 lblH)) z2)
        (strcat "[" (if rawName rawName "MASTER") "]  3D COMPONENT SEGREGATION BAY")
        lblH zoneLay colBay masterOwner "COMP_BAY_3D" "")
    )
  )
)

(defun dism:clear-bay-zones (masterOwner zoneLay / ss i ent obj zMeta zKind own)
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
                  own   (if zMeta (cdr (assoc 'owner zMeta)) nil)
                  zKind (if zMeta (strcase (vl-princ-to-string (cdr (assoc 'zone-kind zMeta)))) ""))
            (if (and own (= (strcase own) (strcase masterOwner)) (= zKind "COMP_BAY_3D"))
              (util:safe-delete obj)
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
)

(defun dism:clear-comp-zone-3d (compOwner zoneLay / ss i ent obj zMeta zKind own)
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
                  own   (if zMeta (cdr (assoc 'owner zMeta)) nil)
                  zKind (if zMeta (strcase (vl-princ-to-string (cdr (assoc 'zone-kind zMeta)))) ""))
            (if (and own (= (strcase own) (strcase compOwner)) (= zKind "COMP_ZONE_3D"))
              (util:safe-delete obj)
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
)

;; Place / reconcile all Segregated Component live INSERTs in the 3D Component Segregation Bay.
;; Preserves existing live comp-owner handles whenever possible so cached 2D views stay linked!
;; Returns (list updatedComps bayBox placedCount reusedCount)
(defun dism:sync-segregation-bay (doc mspace masterOwner rawName asmMinP asmMaxP
                                  comps settings forceRelayoutP /
                                  fp fpMin fpMax spanX spanY spanZ masterMaxSpan
                                  baySide gapRatio bayGap rowWrapW baseZ
                                  curX curY rowMaxY dirX startX
                                  placedCnt reusedCnt updatedComps
                                  bayMinX bayMinY bayMinZ bayMaxX bayMaxY bayMaxZ
                                  c cid bName vKey pPath qty oriMode scSign
                                  cOwn en insObj existingP needReposition
                                  inst0 wNorm wRot wSc sx sy sz
                                  bb bMin bMax dx dy dz slotX slotY shiftVec
                                  newBB newMin newMax newAnc newInsPt st3d)
  (setq fp            (dism:master-footprint-with-cards masterOwner asmMinP asmMaxP)
        fpMin         (car fp)
        fpMax         (cadr fp)
        spanX         (max 10.0 (- (car asmMaxP)   (car asmMinP)))
        spanY         (max 10.0 (- (cadr asmMaxP)  (cadr asmMinP)))
        spanZ         (max 10.0 (- (caddr asmMaxP) (caddr asmMinP)))
        masterMaxSpan (max spanX spanY spanZ)
        baySide       (strcase (cache:alist-get settings 'bay-side "RIGHT"))
        gapRatio      (max 0.15 (min 3.0 (float (cache:alist-get settings 'bay-gap-ratio 0.45))))
        bayGap        (max 120.0 (* gapRatio masterMaxSpan))
        rowWrapW      (max (* 3.2 spanX) (* 2.8 masterMaxSpan))
        baseZ         (float (caddr asmMinP))
        placedCnt     0
        reusedCnt     0
        updatedComps  nil
        bayMinX nil bayMinY nil bayMinZ nil bayMaxX nil bayMaxY nil bayMaxZ nil)

  ;; Bay anchor stays strictly at Y >= asmMinY so it NEVER overlaps the 2D Canonical Grid below!
  (cond
    ((= baySide "TOP")
      (setq startX (float (car asmMinP))
            curX   startX
            curY   (+ (float (cadr fpMax)) bayGap)
            dirX   1.0)
    )
    ((= baySide "LEFT")
      (setq startX (- (float (car fpMin)) bayGap)
            curX   startX
            curY   (float (cadr asmMinP))
            dirX   -1.0)
    )
    (T ;; "RIGHT" (default)
      (setq startX (+ (float (car fpMax)) bayGap)
            curX   startX
            curY   (float (cadr asmMinP))
            dirX   1.0)
    )
  )
  (setq rowMaxY 0.0)

  (foreach c comps
    (setq cid     (cache:alist-get c 'comp-id "")
          bName   (cache:alist-get c 'block-name "")
          vKey    (cache:alist-get c 'variant-key bName)
          pPath   (cache:alist-get c 'parent-path bName)
          qty     (cache:alist-get c 'qty 1)
          oriMode (strcase (cache:alist-get c 'orient-mode "LOCAL"))
          scSign  (cache:alist-get c 'scale-sign '(1.0 1.0 1.0))
          cOwn    (cache:alist-get c 'comp-owner ""))

    (if (or (= (cache:alist-get c 'status "") "MISSING_IN_MASTER")
            (null (tblsearch "BLOCK" bName)))
      (setq updatedComps (cons c updatedComps))
      (progn
        ;; Check if existing segregated INSERT is still live in Model Space
        (setq insObj    nil
              existingP nil)
        (if (and (= (type cOwn) 'STR) (/= cOwn "") (setq en (handent cOwn)))
          (progn
            (setq insObj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
            (if (and (util:live-vla-p insObj) (= (vla-get-ObjectName insObj) "AcDbBlockReference"))
              (setq existingP T)
              (setq insObj nil)
            )
          )
        )

        ;; Compute desired orientation parameters (LOCAL = 0 deg WCS; WORLD = assembled rotation)
        (setq inst0 (car (cache:alist-get c 'assembled-instances nil)))
        (if (and (= oriMode "WORLD") inst0)
          (setq wNorm (cdr (assoc 'world-normal inst0))
                wRot  (float (cdr (assoc 'world-rot inst0)))
                wSc   (cdr (assoc 'world-scale inst0))
                sx    (float (car wSc))
                sy    (float (cadr wSc))
                sz    (float (caddr wSc)))
          (setq wNorm '(0.0 0.0 1.0)
                wRot  0.0
                sx    (float (car scSign))
                sy    (float (cadr scSign))
                sz    (float (caddr scSign)))
        )

        (setq needReposition
          (or (not existingP)
              forceRelayoutP
              (and (dism:read-comp-meta insObj)
                   (/= (strcase (cdr (assoc 'orient-mode (dism:read-comp-meta insObj)))) oriMode))))

        ;; Insert brand-new live INSERT if missing
        (if (null insObj)
          (progn
            (setq insObj (vl-catch-all-apply 'vla-InsertBlock
                           (list mspace (vlax-3d-point curX curY baseZ) bName sx sy sz wRot)))
            (if (or (vl-catch-all-error-p insObj) (not (util:live-vla-p insObj)))
              (setq insObj nil)
              (progn
                (vl-catch-all-apply 'vla-put-Layer (list insObj "0"))
                (setq cOwn      (vla-get-Handle insObj)
                      placedCnt (1+ placedCnt))
              )
            )
          )
          (setq reusedCnt (1+ reusedCnt))
        )

        (if (util:live-vla-p insObj)
          (progn
            (if needReposition
              (progn
                ;; Apply target orientation & scale cleanly, then measure actual bbox to place flush in bay slot
                (vl-catch-all-apply 'vla-put-Normal       (list insObj (vlax-3d-point (float (car wNorm)) (float (cadr wNorm)) (float (caddr wNorm)))))
                (vl-catch-all-apply 'vla-put-Rotation     (list insObj wRot))
                (vl-catch-all-apply 'vla-put-XScaleFactor (list insObj sx))
                (vl-catch-all-apply 'vla-put-YScaleFactor (list insObj sy))
                (vl-catch-all-apply 'vla-put-ZScaleFactor (list insObj sz))
                (setq bb   (geom:get-bbox insObj)
                      bMin (if bb (car bb)  (list curX curY baseZ))
                      bMax (if bb (cadr bb) (list (+ curX 100.0) (+ curY 100.0) (+ baseZ 100.0)))
                      dx   (max 10.0 (- (float (car bMax))  (float (car bMin))))
                      dy   (max 10.0 (- (float (cadr bMax)) (float (cadr bMin))))
                      dz   (max 10.0 (- (float (caddr bMax)) (float (caddr bMin)))))
                ;; Wrap to next row upward (+Y) when row width exceeds rowWrapW
                (if (and (> rowMaxY 0.0) (> (abs (- curX startX)) rowWrapW))
                  (setq curX    startX
                        curY    (+ curY rowMaxY (* 0.55 bayGap))
                        rowMaxY 0.0)
                )
                (setq slotX    (if (< dirX 0.0) (- curX dx) curX)
                      slotY    curY
                      shiftVec (list (- slotX (float (car bMin)))
                                     (- slotY (float (cadr bMin)))
                                     (- baseZ (float (caddr bMin)))))
                (if (> (vlen shiftVec) 1e-4)
                  (vl-catch-all-apply 'vla-Move
                    (list insObj (vlax-3d-point 0.0 0.0 0.0)
                                 (vlax-3d-point (car shiftVec) (cadr shiftVec) (caddr shiftVec))))
                )
                (setq curX    (+ curX (* dirX (+ dx (* 0.45 bayGap))))
                      rowMaxY (max rowMaxY dy))
              )
              ;; Reused existing live INSERT: advance bay cursor past it so new components never overlap it
              (progn
                (setq bb   (geom:get-bbox insObj)
                      bMin (if bb (car bb)  (list curX curY baseZ))
                      bMax (if bb (cadr bb) (list (+ curX 100.0) (+ curY 100.0) (+ baseZ 100.0)))
                      dx   (max 10.0 (- (float (car bMax))  (float (car bMin))))
                      dy   (max 10.0 (- (float (cadr bMax)) (float (cadr bMin)))))
                (if (> dirX 0.0)
                  (setq curX (max curX (+ (float (car bMax)) (* 0.45 bayGap))))
                  (setq curX (min curX (- (float (car bMin)) (* 0.45 bayGap))))
                )
                (setq rowMaxY (max rowMaxY dy))
              )
            )

            ;; Measure final segregated bbox & stamp A2D_STAGE_ORIGIN + A2D_COMP_META!
            (setq newBB  (geom:get-bbox insObj)
                  newMin (if newBB (car newBB)  (list curX curY baseZ))
                  newMax (if newBB (cadr newBB) (list (+ curX 100.0) (+ curY 100.0) (+ baseZ 100.0)))
                  newAnc (v* (v+ newMin newMax) 0.5))
            (stage:write-3d-origin insObj cOwn newAnc)
            (dism:set-comp-meta insObj
              (list
                (cons 'master-owner masterOwner)
                (cons 'comp-id      cid)
                (cons 'block-name   bName)
                (cons 'variant-key  vKey)
                (cons 'parent-path  pPath)
                (cons 'qty          qty)
                (cons 'orient-mode  oriMode)))

            (setq st3d (cache:extract-3d-state (list insObj)))
            (if (null bayMinX)
              (setq bayMinX (car newMin)  bayMinY (cadr newMin)  bayMinZ (caddr newMin)
                    bayMaxX (car newMax)  bayMaxY (cadr newMax)  bayMaxZ (caddr newMax))
              (setq bayMinX (min bayMinX (car newMin))   bayMinY (min bayMinY (cadr newMin))   bayMinZ (min bayMinZ (caddr newMin))
                    bayMaxX (max bayMaxX (car newMax))   bayMaxY (max bayMaxY (cadr newMax))   bayMaxZ (max bayMaxZ (caddr newMax)))
            )

            (setq c (cache:alist-merge c
                      (list
                        (cons 'comp-owner    cOwn)
                        (cons 'seg-origin-pt (cdr (assoc 'origin-pt st3d)))
                        (cons 'seg-normal    (cdr (assoc 'origin-normal st3d)))
                        (cons 'seg-rot       (cdr (assoc 'origin-rot st3d)))
                        (cons 'seg-scale     (cdr (assoc 'origin-scale st3d)))
                        (cons 'seg-anchor-3d newAnc)
                        (cons 'seg-bbox-min  newMin)
                        (cons 'seg-bbox-max  newMax)
                        (cons 'zone-3d-min   newMin)
                        (cons 'zone-3d-max   newMax))))
            (setq updatedComps (cons c updatedComps))
          )
          (setq updatedComps (cons c updatedComps))
        )
      )
    )
  )

  (setq updatedComps (reverse updatedComps))
  (list updatedComps
        (if bayMinX (list bayMinX bayMinY bayMinZ bayMaxX bayMaxY bayMaxZ) nil)
        placedCnt
        reusedCnt)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: EDITABLE COMPONENT SEGREGATION MTEXT CARD (ON A2D-STAGE)
;;; ----------------------------------------------------------------------------

(defun dism:collect-comp-cards (ownerFilterOrNil / stageLay ss i ent vlaObj meta h res)
  (setq stageLay (a2d:layer-name "STAGE")
        ss       (ssget "_X" (list '(0 . "MTEXT") '(410 . "Model") (cons 8 stageLay)))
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
                     (= (strcase (vl-princ-to-string (cdr (assoc 'kind meta)))) "COMP")
                     (or (null ownerFilterOrNil)
                         (= (strcase (cdr (assoc 'owner meta))) (strcase ownerFilterOrNil))))
              (setq res (cons (list (cons 'obj vlaObj)
                                    (cons 'handle (vla-get-Handle vlaObj))
                                    (cons 'meta meta))
                              res))
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

(defun dism:find-comp-card (masterOwner)
  (car (dism:collect-comp-cards masterOwner))
)

(defun dism:clear-comp-cards (masterOwnerOrNil / items it cnt)
  (setq items (dism:collect-comp-cards masterOwnerOrNil)
        cnt   0)
  (foreach it items
    (util:safe-delete (cdr (assoc 'obj it)))
    (setq cnt (1+ cnt))
  )
  cnt
)

(defun dism:format-comp-card-mtext (settings comps rawNameOrNil /
                                    tab fontReg fontBold colTitle colHint colRule colSubRule colCat colKey colHdr
                                    colGreen colRed colGold colCyan colPurple colSilver
                                    _StyleCell item setRows sKey sVal sCol sHint
                                    maxSKey maxSVal maxSHint sRuler sStop
                                    tblRows c cid disp qty proj exp hasCh ori gMode vSpec bbStr stStr
                                    w0 w1 w2 w3 w4 w5 w6 w7 w8 tRuler tStop
                                    titleStr ruleChars heavyRule lines row)
  (setq tab        (chr 9)
        fontReg    "\\fConsolas|b0|i0|c0|p49;"
        fontBold   "\\fConsolas|b1|i0|c0|p49;"
        ;; Distinct Emerald-Teal card accent (CFG = Gold, R2L = Cyan, COMPONENTS = Emerald)
        colTitle   (_R2L:RgbToMTextCode 85 240 185)
        colHint    (_R2L:RgbToMTextCode 155 170 190)
        colRule    (_R2L:RgbToMTextCode 55 155 125)
        colSubRule (_R2L:RgbToMTextCode 85 100 115)
        colCat     (_R2L:RgbToMTextCode 110 245 215)
        colKey     (_R2L:RgbToMTextCode 140 210 255)
        colHdr     (_R2L:RgbToMTextCode 255 215 105)
        colGreen   (_R2L:RgbToMTextCode 90 230 140)
        colRed     (_R2L:RgbToMTextCode 255 105 110)
        colGold    (_R2L:RgbToMTextCode 255 210 95)
        colCyan    (_R2L:RgbToMTextCode 90 230 245)
        colPurple  (_R2L:RgbToMTextCode 215 165 255)
        colSilver  (_R2L:RgbToMTextCode 200 212 228))

  (defun _StyleCell (boldP colorCode txt)
    (strcat "{" (if boldP fontBold fontReg) colorCode (_R2L:EscapeMTextLiteral txt) "}")
  )

  ;; Prepare settings rows
  (setq maxSKey 16 maxSVal 20 maxSHint 34 setRows nil)
  (foreach item *A2D-COMP-SETTINGS-SCHEMA*
    (if (eq (car item) 'KEY)
      (progn
        (setq sKey  (nth 1 item)
              sHint (if (nth 5 item) (nth 5 item) "")
              sVal  (cond
                      ((eq (nth 3 item) 'BOOL)
                       (if (cache:alist-get settings (nth 2 item) T) "T" "nil"))
                      ((eq (nth 3 item) 'REAL)
                       (_R2L:FormatNumCompact (float (cache:alist-get settings (nth 2 item) 0.45)) 2))
                      (T (strcase (vl-princ-to-string (cache:alist-get settings (nth 2 item) "")))))
              sCol  (cond
                      ((eq (nth 3 item) 'BOOL) (if (= sVal "T") colGreen colRed))
                      ((eq (nth 3 item) 'ENUM) colPurple)
                      ((eq (nth 3 item) 'REAL) colCyan)
                      (T colGold)))
        (if (> (strlen sKey) maxSKey)  (setq maxSKey (strlen sKey)))
        (if (> (strlen sVal) maxSVal)  (setq maxSVal (strlen sVal)))
        (if (> (strlen sHint) maxSHint) (setq maxSHint (strlen sHint)))
        (setq setRows (cons (list sKey sVal sCol sHint) setRows))
      )
    )
  )
  (setq setRows (reverse setRows))

  ;; Prepare component rows & measure column widths
  (setq w0 6 w1 20 w2 5 w3 7 w4 7 w5 7 w6 7 w7 20 w8 20 tblRows nil)
  (foreach c comps
    (setq cid   (cache:alist-get c 'comp-id "")
          disp  (cache:alist-get c 'display-name (cache:alist-get c 'block-name ""))
          qty   (strcat "x" (itoa (cache:alist-get c 'qty 1)))
          proj  (if (cache:alist-get c 'project T) "T" "nil")
          hasCh (cache:alist-get c 'has-children nil)
          exp   (if hasCh (if (cache:alist-get c 'expanded nil) "T" "nil") "-")
          ori   (strcase (cache:alist-get c 'orient-mode "LOCAL"))
          gMode (strcase (cache:alist-get c 'gizmo-mode "CARD"))
          vSpec (if (= gMode "GIZMOS") "GIZMOS" (strcase (cache:alist-get c 'views-spec "FRONT|TOP|RIGHT|ISO")))
          stStr (strcase (cache:alist-get c 'status "ACTIVE"))
          bbStr (strcat (cache:fmt-bbox-dims (cache:alist-get c 'seg-bbox-min nil)
                                             (cache:alist-get c 'seg-bbox-max nil))
                        (cond
                          ((= stStr "MISSING_IN_MASTER") " [MISSING]")
                          ((= stStr "EXPANDED")          " [EXPANDED]")
                          ((cache:alist-get c 'views nil)
                           (strcat " [" (itoa (length (cache:alist-get c 'views nil))) "v]"))
                          (T ""))))
    (if (> (strlen cid) w0)   (setq w0 (strlen cid)))
    (if (> (strlen disp) w1)  (setq w1 (strlen disp)))
    (if (> (strlen qty) w2)   (setq w2 (strlen qty)))
    (if (> (strlen proj) w3)  (setq w3 (strlen proj)))
    (if (> (strlen exp) w4)   (setq w4 (strlen exp)))
    (if (> (strlen ori) w5)   (setq w5 (strlen ori)))
    (if (> (strlen gMode) w6) (setq w6 (strlen gMode)))
    (if (> (strlen vSpec) w7) (setq w7 (strlen vSpec)))
    (if (> (strlen bbStr) w8) (setq w8 (strlen bbStr)))
    (setq tblRows (cons (list cid disp qty proj exp ori gMode vSpec bbStr stStr) tblRows))
  )
  (setq tblRows (reverse tblRows))

  (setq sRuler    (_R2L:BuildTabRuler (list maxSKey maxSVal) '(4.0 4.0))
        sStop     (nth 0 sRuler)
        tRuler    (_R2L:BuildTabRuler (list w0 w1 w2 w3 w4 w5 w6 w7) '(3.0 3.0 3.0 3.0 3.0 3.0 3.0 3.0))
        tStop     (nth 0 tRuler)
        titleStr  (strcat "AUTO2DPROJECTOR  |  COMPONENT SEGREGATION"
                          (if (and rawNameOrNil (= (type rawNameOrNil) 'STR) (> (strlen rawNameOrNil) 0))
                            (strcat "  [ " rawNameOrNil " ]")
                            ""))
        ruleChars (max (fix (+ (* 1.25 (strlen titleStr)) 2))
                       (fix (+ (nth 1 sRuler) maxSHint 2))
                       (fix (+ (nth 1 tRuler) w8 2)))
        *R2L-LastTabBoxChars* ruleChars
        heavyRule (_R2L:RepeatChar "\\U+2501" ruleChars))

  (setq lines
    (list
      (strcat "\\pxqc;" fontReg "{" fontBold "\\H1.25x;" colTitle (_R2L:EscapeMTextLiteral titleStr) "}")
      (strcat "{" fontReg "\\H0.85x;" colHint "Dismantled nested blocks (deduplicated + cached coords/bboxes)  |  Double-click to edit  ->  A2DIS or A2B}")
      (strcat "\\pxql;" fontReg "{" fontReg colRule heavyRule "}")
      (strcat sStop (_R2L:FormatSectionRule "DISMANTLE SETTINGS" ruleChars fontReg fontBold colSubRule colCat))
    )
  )
  (setq lines (reverse lines))

  (foreach row setRows
    (setq lines
      (cons (strcat (_StyleCell T colKey (nth 0 row)) tab
                    (_StyleCell T (nth 2 row) (nth 1 row)) tab
                    (_StyleCell nil colHint (nth 3 row)))
            lines))
  )

  (setq lines
    (cons (strcat tStop (_R2L:FormatSectionRule
                          (strcat "DISMANTLED COMPONENTS (" (itoa (length tblRows)) ")")
                          ruleChars fontReg fontBold colSubRule colCat))
          lines))

  ;; Table column headers
  (setq lines
    (cons (strcat (_StyleCell T colHdr "ID") tab
                  (_StyleCell T colHdr "COMPONENT") tab
                  (_StyleCell T colHdr "QTY") tab
                  (_StyleCell T colHdr "PROJECT") tab
                  (_StyleCell T colHdr "EXPAND") tab
                  (_StyleCell T colHdr "ORIENT") tab
                  (_StyleCell T colHdr "MODE") tab
                  (_StyleCell T colHdr "VIEWS") tab
                  (_StyleCell T colHdr "BBOX_MM"))
          lines))

  (foreach row tblRows
    (setq lines
      (cons (strcat (_StyleCell T colCyan (nth 0 row)) tab
                    (_StyleCell (= (nth 9 row) "ACTIVE")
                                (if (= (nth 9 row) "MISSING_IN_MASTER") colRed colSilver)
                                (nth 1 row)) tab
                    (_StyleCell T colGold (nth 2 row)) tab
                    (_StyleCell T (if (= (nth 3 row) "T") colGreen colRed) (nth 3 row)) tab
                    (_StyleCell T (cond ((= (nth 4 row) "T") colPurple) ((= (nth 4 row) "nil") colHint) (T colSubRule)) (nth 4 row)) tab
                    (_StyleCell T (if (= (nth 5 row) "LOCAL") colPurple colGold) (nth 5 row)) tab
                    (_StyleCell T (if (= (nth 6 row) "GIZMOS") colGold colCyan) (nth 6 row)) tab
                    (_StyleCell nil colSilver (nth 7 row)) tab
                    (_StyleCell nil colHint (nth 8 row)))
            lines))
  )

  (setq lines (cons (strcat "{" fontReg colRule heavyRule "}") lines))
  (_R2L:JoinStrings "\\P" (reverse lines))
)

;; Parse an editable COMPONENTS MText card (VLA-OBJECT or ENAME) -> (list settingsAlist compRows invalidCount invalidKeys)
(defun dism:read-comp-card (mtObj / rawTxt ed pair plain lines ln trimmed stripped rawParts toks p tr
                                    kTok valTok item schItem bRes rVal settings compRows
                                    invalidCount invalidKeys cidTok dispTok qtyTok projTok expTok oriTok modeTok viewsTok
                                    cleanName isExp isProj)
  (setq settings     (dism:default-settings)
        compRows     nil
        invalidCount 0
        invalidKeys  nil
        rawTxt       nil)
  (cond
    ((= (type mtObj) 'ENAME)
      (if (setq ed (entget mtObj))
        (progn
          (setq rawTxt "")
          (foreach pair ed
            (if (or (= (car pair) 3) (= (car pair) 1))
              (setq rawTxt (strcat rawTxt (cdr pair)))
            )
          )
        )
      )
    )
    ((util:live-vla-p mtObj)
      (setq rawTxt (a2d:r2l-read-mtext-raw mtObj))
    )
  )
  (if (and (= (type rawTxt) 'STR) (> (strlen rawTxt) 0))
    (progn
      (setq plain (_R2L:StripMTextFormatting rawTxt)
            lines (_R2L:SplitLines plain))
      (foreach ln lines
        (setq trimmed (vl-string-trim " \t" ln))
        (if (and (> (strlen trimmed) 0)
                 (/= (substr trimmed 1 1) ";")
                 (vl-string-search (chr 9) trimmed))
          (progn
            (setq stripped (_R2L:StripLineComment trimmed)
                  rawParts (_R2L:SplitByTab stripped)
                  toks     nil)
            (foreach p rawParts
              (setq tr (vl-string-trim " \t" p))
              (if (> (strlen tr) 0) (setq toks (cons tr toks)))
            )
            (setq toks (reverse toks))
            (if (>= (length toks) 2)
              (progn
                (setq kTok (strcase (nth 0 toks)))
                (cond
                  ;; Skip header row
                  ((= kTok "ID") nil)
                  ;; Component row: starts with C<digit>
                  ((and (>= (strlen kTok) 2) (= (substr kTok 1 1) "C")
                        (>= (ascii (substr kTok 2 1)) 48) (<= (ascii (substr kTok 2 1)) 57)
                        (>= (length toks) 7))
                    (setq cidTok   kTok
                          dispTok  (nth 1 toks)
                          qtyTok   (nth 2 toks)
                          projTok  (nth 3 toks)
                          expTok   (nth 4 toks)
                          oriTok   (strcase (nth 5 toks))
                          modeTok  (strcase (nth 6 toks))
                          viewsTok (if (>= (length toks) 8) (strcase (nth 7 toks)) "")
                          isProj   (if (setq bRes (_R2L:ParseBoolStrict projTok)) (cadr bRes) T)
                          isExp    (cond
                                     ((= expTok "-") nil)
                                     ((setq bRes (_R2L:ParseBoolStrict expTok)) (cadr bRes))
                                     (T nil))
                          oriTok   (if (member oriTok '("LOCAL" "WORLD")) oriTok "LOCAL")
                          modeTok  (if (member modeTok '("CARD" "GIZMOS")) modeTok "CARD")
                          cleanName dispTok)
                    (if (wcmatch cleanName "*|- *")
                      (setq cleanName (substr cleanName (+ (vl-string-search "|- " cleanName) 4)))
                    )
                    (setq compRows
                      (cons
                        (list
                          (cons 'comp-id     cidTok)
                          (cons 'display-raw dispTok)
                          (cons 'variant-key cleanName)
                          (cons 'project     isProj)
                          (cons 'expanded    isExp)
                          (cons 'orient-mode oriTok)
                          (cons 'gizmo-mode  modeTok)
                          (cons 'views-spec  (if (= viewsTok "GIZMOS") "" viewsTok))
                        )
                        compRows))
                  )
                  ;; Settings key row
                  (T
                    (setq schItem nil)
                    (foreach item *A2D-COMP-SETTINGS-SCHEMA*
                      (if (and (null schItem) (eq (car item) 'KEY) (= (strcase (nth 1 item)) kTok))
                        (setq schItem item)
                      )
                    )
                    (if schItem
                      (progn
                        (setq valTok (nth 1 toks))
                        (cond
                          ((eq (nth 3 schItem) 'BOOL)
                            (if (setq bRes (_R2L:ParseBoolStrict valTok))
                              (setq settings (cache:alist-set settings (nth 2 schItem) (cadr bRes)))
                              (setq invalidCount (1+ invalidCount) invalidKeys (cons kTok invalidKeys))
                            )
                          )
                          ((eq (nth 3 schItem) 'ENUM)
                            (if (member (strcase valTok) (nth 4 schItem))
                              (setq settings (cache:alist-set settings (nth 2 schItem) (strcase valTok)))
                              (setq invalidCount (1+ invalidCount) invalidKeys (cons kTok invalidKeys))
                            )
                          )
                          ((eq (nth 3 schItem) 'REAL)
                            (if (and (setq rVal (_R2L:ParseRealStrict valTok))
                                     (>= rVal (nth 0 (nth 4 schItem)))
                                     (<= rVal (nth 1 (nth 4 schItem))))
                              (setq settings (cache:alist-set settings (nth 2 schItem) (float rVal)))
                              (setq invalidCount (1+ invalidCount) invalidKeys (cons kTok invalidKeys))
                            )
                          )
                          ((eq (nth 3 schItem) 'STR)
                            (if (> (strlen valTok) 0)
                              (setq settings (cache:alist-set settings (nth 2 schItem) (strcase valTok)))
                              (setq invalidCount (1+ invalidCount) invalidKeys (cons kTok invalidKeys))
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
  )
  (list settings (reverse compRows) invalidCount (reverse invalidKeys))
)

;; Compute insertion point for COMPONENTS MText card (cleanly stacked below R2L / CFG card)
(defun dism:card-stack-point (masterOwner minP maxP /
                              r2lRec cfgRec refRec refObj insPt bb botY txtH stageBB stageH gapY)
  (setq r2lRec  (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext masterOwner) nil)
        cfgRec  (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext masterOwner) nil)
        refRec  (if r2lRec r2lRec cfgRec)
        stageBB (if (fboundp 'stage:get-stage-bbox) (stage:get-stage-bbox masterOwner minP maxP) (list minP maxP))
        stageH  (max 10.0 (- (cadr (cadr stageBB)) (cadr (car stageBB))))
        gapY    (max 10.0 (* 0.04 stageH)))
  (if refRec
    (progn
      (setq refObj (cdr (assoc 'obj refRec))
            insPt  (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list refObj)))
            txtH   (vl-catch-all-apply 'vla-get-Height (list refObj))
            bb     (if (fboundp 'geom:get-bbox) (geom:get-bbox refObj) nil)
            botY   (if (and bb (listp (car bb))) (cadr (car bb)) (- (cadr insPt) (* 0.35 stageH))))
      (if (or (vl-catch-all-error-p txtH) (not (numberp txtH)) (<= txtH 0.0))
        (setq txtH (max 1.0 (/ (* 0.40 stageH) 36.0)))
      )
      (list (list (car insPt) (- botY gapY) (caddr insPt)) txtH)
    )
    (list (list (+ (car (cadr stageBB)) (max 20.0 (* 0.08 stageH))) (cadr (cadr stageBB)) (caddr (car stageBB)))
          (max 1.0 (/ (* 0.40 stageH) 36.0)))
  )
)

;; Spawn or update the editable COMPONENTS MText card on A2D-STAGE
(defun dism:spawn-comp-card (doc mspace masterOwner rawName membersCsv minP maxP center3d
                             settings comps /
                             existRec existObj existPos existH stackRes insPt txtH
                             stageLay bodyStr mtObj meta)
  (setq existRec (dism:find-comp-card masterOwner)
        existPos nil
        existH   nil)
  (if existRec
    (progn
      (setq existObj (cdr (assoc 'obj existRec))
            existPos (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list existObj)))
            existH   (vl-catch-all-apply 'vla-get-Height (list existObj)))
      (if (or (vl-catch-all-error-p existH) (not (numberp existH)) (<= existH 0.0))
        (setq existH nil)
      )
    )
  )
  (setq stackRes (dism:card-stack-point masterOwner minP maxP)
        insPt    (if existPos existPos (nth 0 stackRes))
        txtH     (if existH   existH   (nth 1 stackRes))
        stageLay (a2d:layer-name "STAGE")
        bodyStr  (dism:format-comp-card-mtext settings comps rawName))

  (if (and existObj (util:live-vla-p existObj))
    (progn
      (vl-catch-all-apply 'vla-put-Height     (list existObj txtH))
      (vl-catch-all-apply 'vla-put-TextString (list existObj bodyStr))
      (_R2L:FitMTextTabBoxWidth existObj txtH)
      (_R2L:ApplyMTextBackgroundMask existObj)
      (setq mtObj existObj)
    )
    (progn
      (setq mtObj (vla-AddMText mspace
                    (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))
                    0.0
                    bodyStr))
      (vl-catch-all-apply 'vla-put-Layer             (list mtObj stageLay))
      (vl-catch-all-apply 'vla-put-AttachmentPoint   (list mtObj 1))
      (vl-catch-all-apply 'vla-put-InsertionPoint    (list mtObj (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))))
      (vl-catch-all-apply 'vla-put-Height            (list mtObj txtH))
      (_R2L:FitMTextTabBoxWidth mtObj txtH)
      (vl-catch-all-apply 'vla-put-LineSpacingStyle  (list mtObj 1))
      (vl-catch-all-apply 'vla-put-LineSpacingFactor (list mtObj 1.22))
      (_R2L:SetEntityColorRgb mtObj (+ (* 205 65536) (* 245 256) 230))
      (_R2L:ApplyMTextBackgroundMask mtObj)
    )
  )

  (setq meta (list
               (cons 'owner         masterOwner)
               (cons 'kind          "COMP")
               (cons 'code          "COMP")
               (cons 'view-key      "COMP")
               (cons 'parent-handle "")
               (cons 'raw-name      rawName)
               (cons 'members-csv   membersCsv)
               (cons 'base-hw       txtH)
               (cons 'base-hh       txtH)
               (cons 'mag           1.0)
               (cons 'color-idx     0)
               (cons 'anchor-3d     center3d)
               (cons 'aux-vec       '(0.0 0.0 1.0))))
  (stage:set-meta mtObj meta)
  mtObj
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6: CORE DISMANTLE & RECONCILE PIPELINE (USED BY A2DIS, A2S & A2B)
;;; ----------------------------------------------------------------------------

;; Core non-interactive dismantle & reconcile engine for a staged Master Assembly.
;; Returns (list updatedComps settings bayBox placedCount reusedCount looseCount) or nil.
(defun dism:run-for-master (doc mspace masterOwner rawName membersCsv forceRelayoutP quietP /
                            ents rootObj asmBB minP maxP center3d
                            prevAsm prevComps cardRec parsedCard settings cardRows invalidCnt
                            expandKeys c p vk inspRes looseCnt rawRows
                            mergedComps bayRes updatedComps bayBox placedCnt reusedCnt
                            compIds hasExpanded dMode mtObj)
  (setq ents (stage:resolve-assembly-ents masterOwner membersCsv))
  (if (or (null ents) (/= (length ents) 1)
          (/= (vla-get-ObjectName (car ents)) "AcDbBlockReference"))
    (progn
      (if (not quietP)
        (princ (strcat "\n[A2D-DISMANTLE] [" rawName "] is not a single BlockReference (no nested blocks to dismantle)."))
      )
      nil
    )
    (progn
      (setq rootObj  (car ents)
            asmBB    (geom:get-bbox rootObj)
            minP     (car asmBB)
            maxP     (cadr asmBB)
            center3d (v* (v+ minP maxP) 0.5)
            prevAsm  (cache:read-assembly masterOwner)
            prevComps (cache:list-components masterOwner)
            cardRec  (dism:find-comp-card masterOwner))

      ;; Read live COMPONENTS card edits if present
      (if cardRec
        (progn
          (setq parsedCard (dism:read-comp-card (cdr (assoc 'obj cardRec)))
                settings   (nth 0 parsedCard)
                cardRows   (nth 1 parsedCard)
                invalidCnt (nth 2 parsedCard))
          (if (and (> invalidCnt 0) (not quietP))
            (princ (strcat "\n  [A2D-DISMANTLE WARN] " (itoa invalidCnt)
                           " invalid setting(s) in COMPONENTS card — using safe defaults for those keys."))
          )
        )
        (setq settings (dism:default-settings)
              cardRows nil)
      )

      ;; Collect EXPAND = T keys from live card + previous cache so inspector drills deeper!
      (setq expandKeys nil)
      (foreach p prevComps
        (if (cache:alist-get p 'expanded nil)
          (progn
            (setq vk (cache:alist-get p 'variant-key (cache:alist-get p 'block-name "")))
            (if (not (member (strcase vk) (mapcar 'strcase expandKeys)))
              (setq expandKeys (cons vk expandKeys))
            )
          )
        )
      )
      ;; Card edits take precedence: add newly expanded, remove collapsed
      (foreach c cardRows
        (setq vk nil)
        (foreach p prevComps
          (if (= (strcase (cache:alist-get p 'comp-id "")) (strcase (cache:alist-get c 'comp-id "")))
            (setq vk (cache:alist-get p 'variant-key (cache:alist-get p 'block-name "")))
          )
        )
        (if (null vk) (setq vk (cache:alist-get c 'variant-key "")))
        (if (and vk (/= vk ""))
          (if (cache:alist-get c 'expanded nil)
            (if (not (member (strcase vk) (mapcar 'strcase expandKeys)))
              (setq expandKeys (cons vk expandKeys))
            )
            (setq expandKeys
              (vl-remove-if (function (lambda (k) (= (strcase k) (strcase vk)))) expandKeys))
          )
        )
      )

      ;; Inspect nested blocks (recursing strictly into expanded sub-assemblies)
      (setq inspRes  (dism:inspect-nested-blocks doc rootObj expandKeys)
            looseCnt (nth 0 inspRes)
            rawRows  (nth 1 inspRes))

      (if (and (null rawRows) (null prevComps))
        (progn
          (if (not quietP)
            (princ (strcat "\n[A2D-DISMANTLE] [" rawName "] has 0 nested blocks (" (itoa looseCnt)
                           " loose solid(s)) — stays a single-assembly model."))
          )
          nil
        )
        (progn
          ;; Merge & deduplicate instances -> stable C01.. components
          (setq mergedComps (dism:deduplicate-and-merge masterOwner rawRows prevComps cardRows settings))

          ;; Sync live INSERTs in the 3D Component Segregation Bay
          (setq bayRes       (dism:sync-segregation-bay doc mspace masterOwner rawName minP maxP
                               mergedComps settings forceRelayoutP)
                updatedComps (nth 0 bayRes)
                bayBox       (nth 1 bayRes)
                placedCnt    (nth 2 bayRes)
                reusedCnt    (nth 3 bayRes))

          ;; Draw/refresh Component 3D Zone Boxes & Outer Bay Zone on A2D-ZONE
          (dism:draw-comp-bay-zones doc mspace masterOwner rawName updatedComps bayBox)

          ;; Spawn or re-beautify editable COMPONENTS MText card on A2D-STAGE
          (setq mtObj (dism:spawn-comp-card doc mspace masterOwner rawName membersCsv
                        minP maxP center3d settings updatedComps))

          ;; Persist Master Assembly + ALL Segregated Components into A2D_MASTER_SCHEMA!
          (setq compIds     (mapcar (function (lambda (x) (cache:alist-get x 'comp-id ""))) updatedComps)
                hasExpanded (vl-some (function (lambda (x) (> (cache:alist-get x 'depth 1) 1))) updatedComps)
                dMode       (if hasExpanded "MIXED" "LEVEL1"))
          (cache:sync-assembly-record doc masterOwner rawName membersCsv nil nil nil nil nil nil nil nil)
          (setq prevAsm (cache:read-assembly masterOwner))
          (cache:write-assembly masterOwner
            (cache:alist-merge prevAsm
              (list
                (cons 'dismantle-mode   dMode)
                (cons 'project-master   (cache:alist-get settings 'project-master T))
                (cons 'comp-bay-box     bayBox)
                (cons 'comp-card-handle (if (util:live-vla-p mtObj) (vla-get-Handle mtObj) ""))
                (cons 'component-ids    compIds))))
          (foreach c updatedComps
            (cache:write-component masterOwner (cache:alist-get c 'comp-id "") c)
          )

          (if (not quietP)
            (princ (strcat "\n[A2D-DISMANTLE OK] [" rawName "] segregated "
                           (itoa (length updatedComps)) " component(s) ("
                           (itoa placedCnt) " placed, " (itoa reusedCnt) " preserved"
                           (if (> looseCnt 0) (strcat ", " (itoa looseCnt) " root solid(s)") "")
                           ") in " (cache:alist-get settings 'bay-side "RIGHT") " Bay."
                           "\n  Double-click COMPONENTS card to toggle PROJECT / EXPAND / ORIENT / VIEWS."
                           "\n  Run A2DIS-GIZ to add 3D sections/details to any component, or run A2B to build."))
          )
          (list updatedComps settings bayBox placedCnt reusedCnt looseCnt)
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 7: SYNTHETIC CARD-DRIVEN VIEW SPEC & ON-DEMAND 3D GIZMOS (A2DIS-GIZ)
;;; ----------------------------------------------------------------------------

;; Build synthetic normViews list from a component's VIEWS string ("FRONT|TOP|RIGHT|ISO")
;; for lightweight gizmo-mode="CARD" projection with deterministic cache keys!
(defun dism:build-card-norm-views (compOwner viewsSpec / keys out idx vk vdir code)
  (setq keys (a2d:pipe-split (if (and (= (type viewsSpec) 'STR) (/= viewsSpec ""))
                               viewsSpec
                               "FRONT|TOP|RIGHT|ISO"))
        out  nil
        idx  1)
  (foreach vk keys
    (setq vk (strcase (vl-string-trim " \t" vk)))
    (if (member vk '("FRONT" "TOP" "RIGHT" "LEFT" "BACK" "BOTTOM" "ISO"))
      (progn
        (setq vdir (stage:view-default-vdir vk)
              code (stage:fmt-code "E" idx)
              out  (cons (list (cons 'kind 'VIEW)
                               (cons 'code code)
                               (cons 'view-key vk)
                               (cons 'vdir vdir)
                               (cons 'gizmo-handle (strcat "CARD_" (strcase compOwner) "_" vk))
                               (cons 'view-title (sym:default-view-title vk))
                               (cons 'obj nil))
                         out)
              idx  (1+ idx))
      )
    )
  )
  (reverse out)
)

;; Spawn full 3D staging gizmos (Elevation arrows + Baseline sections) on a segregated component
(defun dism:spawn-component-gizmos (doc mspace masterOwner compRec /
                                    cOwn cid bName en obj bb minP maxP center3d
                                    vIdx baseViews vk sIdx rows row ax ratio flip lo hi coord secSpec)
  (setq cOwn  (cache:alist-get compRec 'comp-owner "")
        cid   (cache:alist-get compRec 'comp-id "")
        bName (cache:alist-get compRec 'block-name "")
        en    (if (/= cOwn "") (handent cOwn) nil)
        obj   (if en (vl-catch-all-apply 'vlax-ename->vla-object (list en)) nil))
  (if (and (util:live-vla-p obj) (setq bb (geom:get-bbox obj)))
    (progn
      (setq minP     (car bb)
            maxP     (cadr bb)
            center3d (v* (v+ minP maxP) 0.5))
      (stage:clear-owner-gizmos cOwn)
      (draft:ensure-layers doc)
      ;; Seed views from component's VIEWS spec (fallback: baseline views)
      (setq baseViews (a2d:pipe-split (cache:alist-get compRec 'views-spec "FRONT|TOP|RIGHT|ISO")))
      (if (null baseViews) (setq baseViews '("FRONT" "TOP" "RIGHT" "ISO")))
      (setq vIdx 1)
      (foreach vk baseViews
        (setq vk (strcase (vl-string-trim " \t" vk)))
        (if (member vk '("FRONT" "TOP" "RIGHT" "LEFT" "BACK" "BOTTOM" "ISO"))
          (progn
            (stage:spawn-view-arrow doc mspace cOwn bName cOwn
              minP maxP center3d (stage:fmt-code "E" vIdx) vk nil)
            (setq vIdx (1+ vIdx))
          )
        )
      )
      ;; Seed baseline sections from Config/A2D_Stage.lsp
      (setq rows (if (fboundp 'a2d:stage-baseline-sections)
                   (a2d:stage-baseline-sections)
                   '(("X" 0.50 nil) ("Y" 0.50 nil)))
            sIdx 1)
      (foreach row rows
        (setq ax    (strcase (vl-princ-to-string (nth 0 row)))
              ratio (float (nth 1 row))
              flip  (nth 2 row))
        (cond
          ((= ax "X") (setq lo (car minP)   hi (car maxP)))
          ((= ax "Y") (setq lo (cadr minP)  hi (cadr maxP)))
          ((= ax "Z") (setq lo (caddr minP) hi (caddr maxP)))
          (T          (setq lo nil          hi nil))
        )
        (if (and lo hi)
          (progn
            (setq coord   (+ lo (* ratio (- hi lo)))
                  secSpec (list (cons 'axis (read ax)) (cons 'coord coord) (cons 'flip flip)))
            (stage:spawn-section-plane doc mspace cOwn bName cOwn
              minP maxP center3d (stage:fmt-code "S" sIdx) secSpec (1- sIdx))
            (setq sIdx (1+ sIdx))
          )
        )
      )
      (setq compRec (cache:alist-set compRec 'gizmo-mode "GIZMOS"))
      (cache:write-component masterOwner cid compRec)
      T
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 8: USER COMMANDS (A2D-DISMANTLE / A2DIS, A2D-COMP-GIZMOS / A2DIS-GIZ,
;;;            A2D-DISMANTLE-CARD / A2DIS-CARD)
;;; ----------------------------------------------------------------------------

;; Resolve a target Master Assembly for A2DIS / A2DIS-CARD (supports PickFirst, single staged, or entsel)
(defun dism:pick-target-master (promptStr / stagedOwners ssPick ent obj meta cMeta own hit done sel)
  (setq stagedOwners (stage:collect-staged-owners)
        ;; Exclude segregated component owners that have 3D gizmos of their own
        stagedOwners (vl-remove-if
                       (function (lambda (rec) (not (null (cache:find-component-by-owner (nth 0 rec))))))
                       stagedOwners)
        hit nil)

  ;; 1. Honor PickFirst selection
  (setq ssPick (ssget "_I"))
  (if (and ssPick (= (sslength ssPick) 1))
    (progn
      (setq ent (ssname ssPick 0)
            obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (util:live-vla-p obj)
        (progn
          (setq meta  (stage:read-meta obj)
                cMeta (dism:read-comp-meta obj)
                own   (cond
                        (cMeta (cdr (assoc 'master-owner cMeta)))
                        (meta  (cdr (assoc 'owner meta)))
                        (T     (vla-get-Handle obj)))
                hit   (assoc own stagedOwners))
          ;; Also allow PickFirst of a non-staged Master BlockReference directly!
          (if (and (null hit) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
            (setq hit (list (vla-get-Handle obj) (vla-get-EffectiveName obj) (vla-get-Handle obj) nil))
          )
        )
      )
    )
  )

  ;; 2. Auto-select if exactly 1 staged Master Assembly exists
  (if (and (null hit) (= (length stagedOwners) 1))
    (setq hit (car stagedOwners))
  )

  ;; 3. Interactive pick
  (if (null hit)
    (progn
      (setq done nil)
      (while (null done)
        (setq sel (entsel promptStr))
        (cond
          ((null sel) (setq done T))
          ((listp sel)
            (setq ent (car sel)
                  obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (util:live-vla-p obj)
              (progn
                (setq meta  (stage:read-meta obj)
                      cMeta (dism:read-comp-meta obj)
                      own   (cond
                              (cMeta (cdr (assoc 'master-owner cMeta)))
                              (meta  (cdr (assoc 'owner meta)))
                              (T     (vla-get-Handle obj)))
                      hit   (assoc own stagedOwners))
                (if (and (null hit) (= (vla-get-ObjectName obj) "AcDbBlockReference"))
                  (setq hit (list (vla-get-Handle obj) (vla-get-EffectiveName obj) (vla-get-Handle obj) nil))
                )
                (if hit
                  (setq done T)
                  (princ "\n  Picked object is not a staged assembly or 3D BlockReference.")
                )
              )
            )
          )
        )
      )
    )
  )
  hit
)

(defun c:A2D-DISMANTLE ( / *error* doc mspace oldCmd oldOs oldLay autoActive lockedLayers
                           targetRec masterOwner rawName membersCsv kwRelayout forceRelayoutP)
  (setq doc          (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace       (vla-get-ModelSpace doc)
        oldCmd       (getvar "CMDECHO")
        oldOs        (getvar "OSMODE")
        oldLay       (getvar "CLAYER")
        autoActive   nil
        lockedLayers nil)

  (defun *error* (msg)
    (if lockedLayers
      (progn (stage:restore-layer-locks doc lockedLayers) (setq lockedLayers nil))
    )
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (a2d:undo-reset doc)
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-DISMANTLE Error]: " msg))
    )
    (princ)
  )

  (stage:recover-session doc T)
  (a2d:begin-auto-cfg)
  (setq autoActive T)

  (setq targetRec (dism:pick-target-master "\n[A2D-DISMANTLE] Select staged 3D Master Block (or gizmo/card): "))
  (if (null targetRec)
    (princ "\n[A2D-DISMANTLE] Cancelled.")
    (progn
      (setq masterOwner    (nth 0 targetRec)
            rawName        (nth 1 targetRec)
            membersCsv     (nth 2 targetRec)
            forceRelayoutP nil)
      ;; If already dismantled, offer clean In-Place Reconcile vs Relayout Bay
      (if (cache:list-components masterOwner)
        (progn
          (initget "Reconcile Relayout")
          (setq kwRelayout (getkword "\n[A2D-DISMANTLE] Existing segregated components found [Reconcile/Relayout] <Reconcile>: "))
          (if (= kwRelayout "Relayout") (setq forceRelayoutP T))
        )
      )
      (a2d:undo-start doc)
      (setvar "CMDECHO" 0)
      (setvar "OSMODE"  0)
      (setvar "CTAB"    "Model")
      (draft:ensure-layers doc)
      (setq lockedLayers (stage:unlock-all-layers doc))

      (dism:run-for-master doc mspace masterOwner rawName membersCsv forceRelayoutP nil)

      (if lockedLayers
        (progn (stage:restore-layer-locks doc lockedLayers) (setq lockedLayers nil))
      )
      (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
      (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
      (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
      (a2d:undo-end doc)
      (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
    )
  )

  (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
  (princ)
)
(defun c:A2DIS () (c:A2D-DISMANTLE))

(defun c:A2D-COMP-GIZMOS ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                             es ent obj cMeta meta compOwner found masterOwner compRec cid
                             kwAct asm ents asmBB)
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
      (princ (strcat "\n[A2D-COMP-GIZMOS Error]: " msg))
    )
    (princ)
  )

  (setq es (entsel "\n[A2D-COMP-GIZMOS] Select a segregated 3D Component block (or its gizmo): "))
  (if (null es)
    (princ "\n[A2D-COMP-GIZMOS] Cancelled.")
    (progn
      (setq ent   (car es)
            obj   (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
            cMeta (if (util:live-vla-p obj) (dism:read-comp-meta obj) nil)
            meta  (if (util:live-vla-p obj) (stage:read-meta obj) nil)
            compOwner (cond
                        (cMeta (vla-get-Handle obj))
                        (meta  (cdr (assoc 'owner meta)))
                        (T     (if (util:live-vla-p obj) (vla-get-Handle obj) "")))
            found (cache:find-component-by-owner compOwner))
      (if (null found)
        (princ "\n[A2D-COMP-GIZMOS] Picked object is not a segregated component. Run A2DIS first.")
        (progn
          (setq masterOwner (nth 0 found)
                compRec     (nth 1 found)
                cid         (cache:alist-get compRec 'comp-id ""))
          (initget "Add Remove")
          (setq kwAct (getkword (strcat "\n[A2D-COMP-GIZMOS] Component [" cid "] "
                                        (cache:alist-get compRec 'block-name "")
                                        " [Add/Remove] <"
                                        (if (= (cache:alist-get compRec 'gizmo-mode "CARD") "GIZMOS") "Remove" "Add")
                                        ">: ")))
          (if (or (null kwAct) (= kwAct ""))
            (setq kwAct (if (= (cache:alist-get compRec 'gizmo-mode "CARD") "GIZMOS") "Remove" "Add"))
          )
          (a2d:begin-auto-cfg)
          (setq autoActive T)
          (a2d:undo-start doc)
          (setvar "CMDECHO" 0)
          (setvar "OSMODE"  0)
          (setvar "CTAB"    "Model")

          (if (= kwAct "Add")
            (progn
              (dism:spawn-component-gizmos doc mspace masterOwner compRec)
              (princ (strcat "\n[A2D-COMP-GIZMOS OK] Spawned full 3D gizmos on [" cid "] "
                             (cache:alist-get compRec 'block-name "")
                             " (MODE -> GIZMOS). Use A2S-ADD-SEC / A2S-ADD-DET freely, then A2B."))
            )
            (progn
              (stage:clear-owner-gizmos compOwner)
              (setq compRec (cache:alist-set compRec 'gizmo-mode "CARD"))
              (cache:write-component masterOwner cid compRec)
              (princ (strcat "\n[A2D-COMP-GIZMOS OK] Removed 3D gizmos from [" cid "] "
                             (cache:alist-get compRec 'block-name "")
                             " (MODE -> CARD)."))
            )
          )

          ;; Refresh Master's COMPONENTS MText card cleanly in-place
          (setq asm  (cache:read-assembly masterOwner)
                ents (if asm (stage:resolve-assembly-ents masterOwner (cache:alist-get asm 'members-csv "")) nil)
                asmBB (if ents (geom:group-bbox ents) nil))
          (if (and asm asmBB)
            (dism:spawn-comp-card doc mspace masterOwner
              (cache:alist-get asm 'raw-name "")
              (cache:alist-get asm 'members-csv "")
              (car asmBB) (cadr asmBB) (v* (v+ (car asmBB) (cadr asmBB)) 0.5)
              (if (dism:find-comp-card masterOwner)
                (nth 0 (dism:read-comp-card (cdr (assoc 'obj (dism:find-comp-card masterOwner)))))
                (dism:default-settings))
              (cache:list-components masterOwner))
          )

          (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
          (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
          (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
          (a2d:undo-end doc)
          (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
        )
      )
    )
  )
  (princ)
)
(defun c:A2DIS-GIZ () (c:A2D-COMP-GIZMOS))

(defun c:A2D-DISMANTLE-CARD ( / *error* doc mspace oldCmd oldOs oldLay
                                targetRec masterOwner rawName membersCsv comps ents asmBB settings)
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
      (princ (strcat "\n[A2D-DISMANTLE-CARD Error]: " msg))
    )
    (princ)
  )

  (setq targetRec (dism:pick-target-master "\n[A2D-DISMANTLE-CARD] Pick staged Master Assembly: "))
  (if (null targetRec)
    (princ "\n[A2D-DISMANTLE-CARD] Cancelled.")
    (progn
      (setq masterOwner (nth 0 targetRec)
            rawName     (nth 1 targetRec)
            membersCsv  (nth 2 targetRec)
            comps       (cache:list-components masterOwner)
            ents        (stage:resolve-assembly-ents masterOwner membersCsv)
            asmBB       (if ents (geom:group-bbox ents) nil))
      (if (null comps)
        (princ "\n[A2D-DISMANTLE-CARD] No dismantled components cached yet. Run A2DIS first.")
        (if asmBB
          (progn
            (setq settings (if (dism:find-comp-card masterOwner)
                             (nth 0 (dism:read-comp-card (cdr (assoc 'obj (dism:find-comp-card masterOwner)))))
                             (dism:default-settings)))
            (a2d:undo-start doc)
            (setvar "CMDECHO" 0)
            (setvar "OSMODE"  0)
            (setvar "CTAB"    "Model")
            (draft:ensure-layers doc)
            (dism:clear-comp-cards masterOwner)
            (dism:spawn-comp-card doc mspace masterOwner rawName membersCsv
              (car asmBB) (cadr asmBB) (v* (v+ (car asmBB) (cadr asmBB)) 0.5)
              settings comps)
            (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
            (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
            (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
            (a2d:undo-end doc)
            (princ (strcat "\n[A2D-DISMANTLE-CARD OK] Refreshed editable COMPONENTS MText card for [" rawName "]."))
          )
        )
      )
    )
  )
  (princ)
)
(defun c:A2DIS-CARD () (c:A2D-DISMANTLE-CARD))

(princ)
