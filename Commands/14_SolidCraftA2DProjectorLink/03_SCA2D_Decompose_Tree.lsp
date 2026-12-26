;;; ============================================================================
;;; 03_SCA2D_Decompose_Tree.lsp - Dual-Mode Material/Hatch Seeder & Tree Resolver
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 2 - SC_RAW/R2L_STUDIO Seeding, Grouped [xN] Tree & 3D Sync
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: DUAL-MODE REALISTIC LAYER & HATCH MATCHING (SC_RAW | R2L_STUDIO)
;;;   Delegates CIE Lab + HSV + Keyword Hints + User Library matching to
;;;   03_SCA2D_Material_Engine.lsp (keeping all legacy wrapper signatures!).
;;; ----------------------------------------------------------------------------

;; Match an RGB string "R,G,B" (with optional material/component hints)
;; Returns full record:
;;   (list r2lLayerName aci rgb ltype lwt hatchPat hatchScale hatchAngle distSq)
(defun sca2d:match-realistic-layer-ex (rgbStr scMatName hintStr / m swRow)
  (if (fboundp 'scmat:match-material)
    (progn
      (setq m     (scmat:match-material rgbStr
                    (if (and scMatName (= (type scMatName) 'STR) (> (strlen scMatName) 0)) (list scMatName) nil)
                    (if (and hintStr   (= (type hintStr)   'STR) (> (strlen hintStr)   0)) (list hintStr)   nil)
                    (if (and scMatName (= (type scMatName) 'STR) (> (strlen scMatName) 0)) (list scMatName) nil)
                    nil nil)
            swRow (nth 0 m))
      (list
        (if (= (type (nth 0 swRow)) 'STR) (nth 0 swRow) "R-MAT-WOOD-PANEL")
        (if (numberp (nth 1 swRow)) (fix (nth 1 swRow)) 7)
        (if (= (type (nth 2 swRow)) 'STR) (nth 2 swRow) "180,180,180")
        (if (= (type (nth 3 swRow)) 'STR) (nth 3 swRow) "CONTINUOUS")
        (if (numberp (nth 4 swRow)) (fix (nth 4 swRow)) 25)
        (if (= (type (nth 6 swRow)) 'STR) (nth 6 swRow) "NONE")
        (if (numberp (nth 7 swRow)) (float (nth 7 swRow)) 1.0)
        (if (numberp (nth 8 swRow)) (float (nth 8 swRow)) 0.0)
        (if (numberp (nth 2 m)) (float (nth 2 m)) 0.0))
    )
    (list "R-MAT-WOOD-PANEL" 32 (if rgbStr rgbStr "180,180,180") "CONTINUOUS" 25 "ANSI31" 5.0 0.0 0.0)
  )
)

(defun sca2d:match-realistic-layer (rgbStr)
  (sca2d:match-realistic-layer-ex rgbStr nil nil)
)

;; Backward-compatible hatch matcher returning (list aci hatchPat hatchScale hatchAngle)
(defun sca2d:match-realistic-hatch (rgbStr / m)
  (setq m (sca2d:match-realistic-layer rgbStr))
  (list (nth 1 m) (nth 5 m) (nth 6 m) (nth 7 m))
)

;; Resolve Card 3 target layer name based on LAYER_NAMING mode:
;;   SC_RAW     -> raw sanitized SolidCraft material name
;;   R2L_STUDIO -> matched Db_RealisticLayers.lsp / User Library studio layer (e.g. R-MAT-WOOD-SOLID)
(defun sca2d:resolve-mat-layer-name (rawMatName rgbStr layerNamingMode / mode m)
  (setq mode (strcase (if (and layerNamingMode (= (type layerNamingMode) 'STR))
                        layerNamingMode
                        (if (sca2d:cfg 'layer-naming) (sca2d:cfg 'layer-naming) "SC_RAW"))))
  (if (= mode "R2L_STUDIO")
    (progn
      (setq m (sca2d:match-realistic-layer-ex rgbStr rawMatName nil))
      (if (and (nth 0 m) (/= (nth 0 m) "R-MAT-GENERIC"))
        (nth 0 m)
        (sca2d:sanitize-layer-name rawMatName)
      )
    )
    (sca2d:sanitize-layer-name rawMatName)
  )
)

;; Retarget existing Card 3 rows when user switches LAYER_NAMING between SC_RAW & R2L_STUDIO
;; Preserves LOCKED rows and allocates unique layer names cleanly!
(defun sca2d:retarget-card3-layer-naming (card3Rows layerNamingMode /
                                          out usedNamesU row scMat rgb pre newLay allocNm)
  (setq out nil usedNamesU nil)
  (foreach row card3Rows
    (if (= (strcase (vl-princ-to-string (cdr (assoc 'action row)))) "LOCKED")
      (setq usedNamesU (cons (strcase (cdr (assoc 'layer row))) usedNamesU)
            out        (cons row out))
      (progn
        (setq scMat  (if (and (assoc 'sc-mat row) (cdr (assoc 'sc-mat row)))
                       (vl-princ-to-string (cdr (assoc 'sc-mat row)))
                       (vl-princ-to-string (cdr (assoc 'layer row))))
              rgb    (vl-princ-to-string (cdr (assoc 'rgb row)))
              pre    (if (and (assoc 'preset row) (cdr (assoc 'preset row)) (/= (cdr (assoc 'preset row)) ""))
                       (vl-princ-to-string (cdr (assoc 'preset row)))
                       nil)
              newLay (if (and (= (strcase layerNamingMode) "R2L_STUDIO") pre)
                       pre
                       (sca2d:resolve-mat-layer-name scMat rgb layerNamingMode))
              allocNm (if (fboundp 'scmat:allocate-unique-layer)
                        (scmat:allocate-unique-layer newLay usedNamesU)
                        newLay)
              usedNamesU (cons (strcase allocNm) usedNamesU)
              out    (cons (subst (cons 'layer allocNm) (assoc 'layer row) row) out))
      )
    )
  )
  (reverse out)
)

;; Seed Card 3 rows from SolidCraft materials & active appearances (using Hybrid CIE Lab + Keyword + User Library!)
(defun sca2d:seed-materials-from-sc-ex (scPath bundleJsonOrNil layerNamingMode /
                                        res rawList item nm rgb hintStr m row allocNm usedNamesU out)
  (setq out nil usedNamesU nil)
  (if (fboundp 'CadSetup:ScA2dReadMaterials)
    (progn
      (setq res (CadSetup:ScA2dReadMaterials
                  (if scPath scPath "")
                  (if bundleJsonOrNil bundleJsonOrNil "")))
      (if (and (listp res) (= (car res) "OK") (listp (cadr res)))
        (progn
          (setq rawList (cadr res))
          (foreach item rawList
            (setq nm      (nth 0 item)
                  rgb     (nth 1 item)
                  hintStr (if (> (length item) 3) (nth 3 item) "")
                  m       (scmat:match-material rgb (list nm)
                            (if (> (strlen hintStr) 0) (list hintStr) nil)
                            (list nm) nil nil)
                  row     (scmat:make-card3-row nm rgb layerNamingMode m)
                  allocNm (scmat:allocate-unique-layer (cdr (assoc 'layer row)) usedNamesU)
                  usedNamesU (cons (strcase allocNm) usedNamesU)
                  row     (subst (cons 'layer allocNm) (assoc 'layer row) row)
                  out     (cons row out))
          )
        )
      )
    )
  )
  (reverse out)
)

(defun sca2d:seed-materials-from-sc (scPath bundleJsonOrNil)
  (sca2d:seed-materials-from-sc-ex scPath bundleJsonOrNil (sca2d:cfg 'layer-naming))
)

;; Seed Card 3 rows from a raw AutoCAD 3D block/STEP import (using Hybrid CIE Lab + Keyword + User Library!)
(defun sca2d:seed-materials-from-cad-ex (doc blkVlaObj layerNamingMode /
                                         res item nm rgb hintStr m row allocNm usedNamesU seen out _WalkBtr)
  (setq out nil usedNamesU nil)
  ;; 1. Fast, crash-proof .NET single-transaction scan
  (if (and (sca2d:live-vla-p blkVlaObj) (fboundp 'CadSetup:ScA2dReadCadMaterials))
    (progn
      (setq res (vl-catch-all-apply 'CadSetup:ScA2dReadCadMaterials (list (vla-get-Handle blkVlaObj))))
      (if (and (not (vl-catch-all-error-p res)) (listp res) (= (car res) "OK") (listp (cadr res)))
        (foreach item (cadr res)
          (setq nm      (nth 0 item)
                rgb     (nth 1 item)
                hintStr (if (> (length item) 3) (nth 3 item) "")
                m       (scmat:match-material rgb (list nm)
                          (if (> (strlen hintStr) 0) (list hintStr) nil)
                          (list nm) nil (list nm))
                row     (scmat:make-card3-row nm rgb layerNamingMode m)
                allocNm (scmat:allocate-unique-layer (cdr (assoc 'layer row)) usedNamesU)
                usedNamesU (cons (strcase allocNm) usedNamesU)
                row     (subst (cons 'layer allocNm) (assoc 'layer row) row)
                out     (cons row out))
        )
      )
    )
  )

  ;; 2. Guarded LISP fallback if .NET bridge wasn't loaded or returned empty
  (if (and (null out) doc (sca2d:live-vla-p blkVlaObj)
           (= (strcase (vla-get-ObjectName blkVlaObj)) "ACDBBLOCKREFERENCE"))
    (progn
      (setq seen nil)
      (defun _WalkBtr (btrName depth / btr ent oName lay colRes colSpec rgbInt rgbStr matLabel mm rr aNm)
        (if (<= depth 6)
          (progn
            (setq btr (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) btrName)))
            (if (and btr (not (vl-catch-all-error-p btr)))
              (vlax-for ent btr
                (setq oName (strcase (vla-get-ObjectName ent)))
                (if (= oName "ACDBBLOCKREFERENCE")
                  (_WalkBtr (vla-get-Name ent) (1+ depth))
                  (progn
                    (setq lay    (vla-get-Layer ent)
                          colRes (scmat:resolve-entity-rgb doc (vlax-vla-object->ename ent) nil nil nil nil)
                          colSpec (nth 0 colRes)
                          rgbInt (if colSpec (nth 1 colSpec) (sca2d:rgb->int 180 180 180))
                          rgbStr (sca2d:rgb-int->str rgbInt))
                    (if (not (member rgbInt seen))
                      (progn
                        (setq seen     (cons rgbInt seen)
                              matLabel (if (= (strcase lay) "0")
                                         (strcat "STEP_RGB_" (vl-string-translate "," "_" rgbStr))
                                         lay)
                              mm       (scmat:match-material rgbStr (list matLabel) nil (list btrName) nil (list lay))
                              rr       (scmat:make-card3-row matLabel rgbStr layerNamingMode mm)
                              aNm      (scmat:allocate-unique-layer (cdr (assoc 'layer rr)) usedNamesU)
                              usedNamesU (cons (strcase aNm) usedNamesU)
                              rr       (subst (cons 'layer aNm) (assoc 'layer rr) rr)
                              out      (cons rr out))
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
      (_WalkBtr (vla-get-Name blkVlaObj) 0)
    )
  )
  (reverse out)
)

(defun sca2d:seed-materials-from-cad (doc blkVlaObj)
  (sca2d:seed-materials-from-cad-ex doc blkVlaObj (sca2d:cfg 'layer-naming))
)

;; Seed from BOTH SolidCraft .sc JSON AND the real imported STEP 3D block so every actual STEP RGB is mapped!
(defun sca2d:seed-materials-from-sc-and-block (doc scPath bundleJsonOrNil blkVlaObj layerNamingMode /
                                               scRows cadRes cadItems)
  (setq scRows (sca2d:seed-materials-from-sc-ex scPath bundleJsonOrNil layerNamingMode))
  (if (and (sca2d:live-vla-p blkVlaObj) (fboundp 'CadSetup:ScA2dReadCadMaterials))
    (progn
      (setq cadRes   (vl-catch-all-apply 'CadSetup:ScA2dReadCadMaterials (list (vla-get-Handle blkVlaObj)))
            cadItems (if (and (not (vl-catch-all-error-p cadRes)) (listp cadRes) (= (car cadRes) "OK"))
                       (cadr cadRes)
                       nil))
      (if cadItems
        (scmat:correlate-sc-and-step-rows scRows cadItems layerNamingMode)
        scRows
      )
    )
    scRows
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: COMPONENT TREE OUTLINER (CARD 5) INHERITANCE & CAD BUILDER
;;; ----------------------------------------------------------------------------

;; Strip ASCII tree connectors ("|- ", "`- ", "|  ") and trailing " [xN]" badge -> raw component name
(defun sca2d:tree-strip-label (rawLabel / s pos)
  (setq s (if (and rawLabel (= (type rawLabel) 'STR)) rawLabel ""))
  (while (and (> (strlen s) 0)
              (member (substr s 1 1) '(" " "|" "-" "`")))
    (setq s (substr s 2))
  )
  (setq s (vl-string-trim " \t" s))
  (if (setq pos (vl-string-search " [x" s))
    (setq s (vl-string-trim " \t" (substr s 1 pos)))
  )
  s
)

;; Extract instance count [xN] from a Card 5 node-tree label (returns 1 if no badge)
(defun sca2d:tree-parse-count (rawLabel / pos endPos numStr n)
  (if (and rawLabel (= (type rawLabel) 'STR) (setq pos (vl-string-search " [x" rawLabel)))
    (progn
      (setq endPos (vl-string-search "]" rawLabel (+ pos 3)))
      (if endPos
        (progn
          (setq numStr (substr rawLabel (+ pos 4) (- endPos (+ pos 3)))
                n      (atoi numStr))
          (if (> n 0) n 1)
        )
        1
      )
    )
    1
  )
)

;; Compute parent path of "0.2.1" -> "0.2" (or nil for root "0")
(defun sca2d:tree-parent-path (pathStr / parts)
  (setq parts (sca2d:str-split (if pathStr pathStr "") "."))
  (if (> (length parts) 1)
    (sca2d:str-join "." (reverse (cdr (reverse parts))))
    nil
  )
)

;; Resolve hierarchical inheritance across Card 5 rows:
;;   If any ancestor has VIS="OFF", MODE="DISABLE", MODE="REF", or OPAC < child OPAC,
;;   propagate down cleanly so Card 5 behaves just like SolidCraft's Browser!
;; Returns list of enriched rows adding (comp-name inst-count eff-vis eff-mode eff-opac eff-hide-list)
(defun sca2d:tree-resolve-effective (card5Rows / byPath resolved row p pp pEff
                                                 vis mode opac vhide effVis effMode effOpac
                                                 effHide hParts tok)
  (setq byPath nil resolved nil)
  (foreach row card5Rows
    (setq p       (cdr (assoc 'path row))
          pp      (sca2d:tree-parent-path p)
          pEff    (if pp (cdr (assoc pp byPath)) nil)
          vis     (strcase (vl-princ-to-string (cdr (assoc 'vis row))))
          mode    (strcase (vl-princ-to-string (cdr (assoc 'mode row))))
          opac    (if (numberp (cdr (assoc 'opac row))) (fix (cdr (assoc 'opac row))) 100)
          vhide   (vl-princ-to-string (cdr (assoc 'views-hide row)))
          effVis  (if (or (= vis "OFF") (= mode "DISABLE")
                          (and pEff (= (cdr (assoc 'eff-vis pEff)) "OFF")))
                    "OFF"
                    "ON")
          effMode (cond
                    ((or (= mode "DISABLE") (and pEff (= (cdr (assoc 'eff-mode pEff)) "DISABLE"))) "DISABLE")
                    ((or (= mode "REF")     (and pEff (= (cdr (assoc 'eff-mode pEff)) "REF")))     "REF")
                    (T "NORMAL"))
          effOpac (if pEff (min opac (cdr (assoc 'eff-opac pEff))) opac)
          effHide (if pEff (cdr (assoc 'eff-hide-list pEff)) nil))
    (if (= effVis "OFF") (setq effOpac 0))
    (if (and vhide (/= vhide "-") (/= vhide ""))
      (progn
        (setq hParts (sca2d:str-split (strcase vhide) ","))
        (foreach tok hParts
          (setq tok (vl-string-trim " \t" tok))
          (if (and (> (strlen tok) 0) (not (member tok effHide)))
            (setq effHide (cons tok effHide))
          )
        )
      )
    )
    (setq pEff
      (append row
        (list
          (cons 'comp-name     (sca2d:tree-strip-label (cdr (assoc 'node-tree row))))
          (cons 'inst-count    (if (assoc 'inst-count row)
                                 (cdr (assoc 'inst-count row))
                                 (sca2d:tree-parse-count (cdr (assoc 'node-tree row)))))
          (cons 'eff-vis       effVis)
          (cons 'eff-mode      effMode)
          (cons 'eff-opac      effOpac)
          (cons 'eff-hide-list effHide))))
    (setq byPath   (cons (cons p pEff) byPath)
          resolved (cons pEff resolved))
  )
  (reverse resolved)
)

;; Build grouped [xN] Card 5 rows from a raw AutoCAD 3D BlockReference (Baseline mode)
(defun sca2d:tree-from-cad-block (doc blkVlaObj rawName / rows visited walk-btr)
  (setq rows (list (list (cons 'path "0") (cons 'node-tree rawName) (cons 'inst-count 1) (cons 'comp-name rawName)
                         (cons 'vis "ON") (cons 'mode "NORMAL") (cons 'opac 100)
                         (cons 'views-hide "-") (cons 'mat-ovr "-")))
        visited nil)

  (defun walk-btr (btrName parentPath indent depth / btr counts order ent nm idx total pair isLast branch badge p)
    (if (and (<= depth 6) (not (member (strcase btrName) visited)))
      (progn
        (setq visited (cons (strcase btrName) visited)
              btr     (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) btrName)))
        (if (and btr (not (vl-catch-all-error-p btr)))
          (progn
            (setq counts nil order nil)
            (vlax-for ent btr
              (if (= (strcase (vla-get-ObjectName ent)) "ACDBBLOCKREFERENCE")
                (progn
                  (setq nm (vla-get-Name ent))
                  (if (assoc nm counts)
                    (setq counts (subst (cons nm (1+ (cdr (assoc nm counts)))) (assoc nm counts) counts))
                    (setq counts (cons (cons nm 1) counts)
                          order  (cons nm order))
                  )
                )
              )
            )
            (setq order (reverse order) idx 1 total (length order))
            (foreach nm order
              (setq pair   (assoc nm counts)
                    isLast (= idx total)
                    branch (if isLast "`- " "|- ")
                    badge  (if (> (cdr pair) 1) (strcat " [x" (itoa (cdr pair)) "]") "")
                    p      (strcat parentPath "." (itoa idx))
                    rows   (cons
                             (list (cons 'path p)
                                   (cons 'node-tree (strcat indent branch nm badge))
                                   (cons 'inst-count (cdr pair))
                                   (cons 'comp-name nm)
                                   (cons 'vis "ON") (cons 'mode "NORMAL") (cons 'opac 100)
                                   (cons 'views-hide "-") (cons 'mat-ovr "-"))
                             rows))
              (walk-btr nm p (strcat indent (if isLast "   " "|  ")) (1+ depth))
              (setq idx (1+ idx))
            )
          )
        )
        (setq visited (vl-remove (strcase btrName) visited))
      )
    )
  )

  (if (and doc (sca2d:live-vla-p blkVlaObj)
           (= (strcase (vla-get-ObjectName blkVlaObj)) "ACDBBLOCKREFERENCE"))
    (walk-btr (vla-get-Name blkVlaObj) "0" "" 1)
  )
  (reverse rows)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: LIVE NON-DESTRUCTIVE 3D PREVIEW SYNC (S2TREE)
;;; Uses nested rule list ((comp vis opac) ...) — zero 255-argument limit!
;;; ----------------------------------------------------------------------------
(defun sca2d:tree-apply-3d-preview (doc ownerHandle / card5Rec mtObj parsed rows eff ruleTuples row cnt)
  (setq card5Rec (car (sca2d:cards-collect ownerHandle "CARD5")))
  (cond
    ((null card5Rec) 0)
    ((not (fboundp 'CadSetup:ScA2dApplyTreePreview)) 0)
    (T
      (setq mtObj  (cdr (assoc 'obj card5Rec))
            parsed (sca2d:card-parse mtObj nil *SCA2D-CARD5-TABLE-SCHEMA*)
            rows   (nth 1 parsed))
      (if (null rows)
        0
        (progn
          (setq eff        (sca2d:tree-resolve-effective rows)
                ruleTuples nil)
          (foreach row eff
            (if (/= (cdr (assoc 'path row)) "0")
              (setq ruleTuples
                (cons (list (cdr (assoc 'comp-name row))
                            (cdr (assoc 'eff-vis   row))
                            (cdr (assoc 'eff-opac  row)))
                      ruleTuples))
            )
          )
          (setq cnt (if ruleTuples
                      (vl-catch-all-apply 'CadSetup:ScA2dApplyTreePreview
                        (list ownerHandle (reverse ruleTuples)))
                      0))
          (if (and (not (vl-catch-all-error-p cnt)) (numberp cnt))
            (progn
              (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
              (vl-catch-all-apply 'vla-Regen (list doc acActiveViewport))
              cnt
            )
            0
          )
        )
      )
    )
  )
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/03_SCA2D_Decompose_Tree.lsp] Dual-mode Material seeder & Component Tree resolver loaded.")
)
(princ)
