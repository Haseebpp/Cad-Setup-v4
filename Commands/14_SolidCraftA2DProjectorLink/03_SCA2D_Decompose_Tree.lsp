;;; ============================================================================
;;; 03_SCA2D_Decompose_Tree.lsp - Material/Hatch Seeder & Component Tree Resolver
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 2 - Raw Material Seeding, Grouped [xN] Tree & Live 3D Sync
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: SMART HATCH MATCHING (RAW SC MATERIAL NAMES + Db_RealisticLayers)
;;; ----------------------------------------------------------------------------

;; Match an RGB string "R,G,B" against *CadSetup-Realistic-Layers-Data*
;; Returns (list aci hatchPat hatchScale hatchAngle) using perceptual weighted RGB distance
(defun sca2d:match-realistic-hatch (rgbStr / rgbP r g b best bestDist rec rRgb rr rg rb dr dg db dist)
  (setq rgbP (if (fboundp 'sca2d:parse-rgb) (sca2d:parse-rgb rgbStr) nil)
        best (list 7 "ANSI31" 2.0 0.0)
        bestDist 1e18)
  (if (and rgbP (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*)
    (progn
      (setq r (float (nth 0 rgbP))
            g (float (nth 1 rgbP))
            b (float (nth 2 rgbP)))
      (foreach rec *CadSetup-Realistic-Layers-Data*
        (setq rRgb (if (fboundp 'sca2d:parse-rgb) (sca2d:parse-rgb (nth 2 rec)) nil))
        (if rRgb
          (progn
            (setq rr (float (nth 0 rRgb))
                  rg (float (nth 1 rRgb))
                  rb (float (nth 2 rRgb))
                  dr (- r rr) dg (- g rg) db (- b rb)
                  ;; Perceptual redmean weighted RGB distance
                  dist (+ (* 2.0 dr dr) (* 4.0 dg dg) (* 3.0 db db)))
            (if (< dist bestDist)
              (setq bestDist dist
                    best (list (if (numberp (nth 1 rec)) (fix (nth 1 rec)) 7)
                               (if (and (= (type (nth 6 rec)) 'STR) (/= (strcase (nth 6 rec)) "NONE"))
                                 (nth 6 rec)
                                 "ANSI31")
                               (if (numberp (nth 7 rec)) (float (nth 7 rec)) 2.0)
                               (if (numberp (nth 8 rec)) (float (nth 8 rec)) 0.0)))
            )
          )
        )
      )
    )
  )
  best
)

;; Seed Card 3 rows from SolidCraft materials & active appearances.
;; Decision Q10: LAYER_NAME = raw sanitized SolidCraft material/appearance name!
(defun sca2d:seed-materials-from-sc (scPath bundleJsonOrNil / res rawList item nm rgb match out)
  (setq out nil)
  (if (fboundp 'CadSetup:ScA2dReadMaterials)
    (progn
      (setq res (CadSetup:ScA2dReadMaterials
                  (if scPath scPath "")
                  (if bundleJsonOrNil bundleJsonOrNil "")))
      (if (and (listp res) (= (car res) "OK") (listp (cadr res)))
        (progn
          (setq rawList (cadr res))
          (foreach item rawList
            (setq nm    (nth 0 item)
                  rgb   (nth 1 item)
                  match (sca2d:match-realistic-hatch rgb)
                  out   (cons
                          (list
                            (cons 'sc-mat    nm)
                            (cons 'layer     (sca2d:sanitize-layer-name nm))
                            (cons 'aci       (nth 0 match))
                            (cons 'rgb       rgb)
                            (cons 'hatch-pat (nth 1 match))
                            (cons 'h-scale   (nth 2 match))
                            (cons 'h-angle   (nth 3 match))
                            (cons 'h-transp  "50")
                            (cons 'action    "SYNC"))
                          out))
          )
        )
      )
    )
  )
  (reverse out)
)

;; Seed Card 3 rows from a raw AutoCAD 3D block/STEP import (recursing into nested blocks!)
(defun sca2d:seed-materials-from-cad (doc blkVlaObj / seen out _WalkBtr)
  (setq seen nil out nil)

  (defun _WalkBtr (btrName depth / btr ent oName lay tc r g b rgb key matLabel match)
    (if (<= depth 6)
      (progn
        (setq btr (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) btrName)))
        (if (and btr (not (vl-catch-all-error-p btr)))
          (vlax-for ent btr
            (setq oName (strcase (vla-get-ObjectName ent)))
            (if (= oName "ACDBBLOCKREFERENCE")
              (_WalkBtr (vla-get-Name ent) (1+ depth))
              (progn
                (setq lay (vla-get-Layer ent)
                      tc  (vl-catch-all-apply 'vla-get-TrueColor (list ent))
                      r   (if (and tc (not (vl-catch-all-error-p tc))) (vla-get-Red tc) 180)
                      g   (if (and tc (not (vl-catch-all-error-p tc))) (vla-get-Green tc) 180)
                      b   (if (and tc (not (vl-catch-all-error-p tc))) (vla-get-Blue tc) 180)
                      rgb (strcat (itoa r) "," (itoa g) "," (itoa b))
                      key (strcat (strcase lay) "|" rgb))
                (if (not (member key seen))
                  (progn
                    (setq seen     (cons key seen)
                          matLabel (if (= (strcase lay) "0")
                                     (strcat "STEP_RGB_" (itoa r) "_" (itoa g) "_" (itoa b))
                                     lay)
                          match    (sca2d:match-realistic-hatch rgb)
                          out      (cons
                                     (list
                                       (cons 'sc-mat    matLabel)
                                       (cons 'layer     (sca2d:sanitize-layer-name matLabel))
                                       (cons 'aci       (nth 0 match))
                                       (cons 'rgb       rgb)
                                       (cons 'hatch-pat (nth 1 match))
                                       (cons 'h-scale   (nth 2 match))
                                       (cons 'h-angle   (nth 3 match))
                                       (cons 'h-transp  "50")
                                       (cons 'action    "SYNC"))
                                     out))
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (if (and doc blkVlaObj (= (type blkVlaObj) 'VLA-OBJECT)
           (= (strcase (vla-get-ObjectName blkVlaObj)) "ACDBBLOCKREFERENCE"))
    (_WalkBtr (vla-get-Name blkVlaObj) 0)
  )
  (reverse out)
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
;; Returns list of enriched rows adding (comp-name eff-vis eff-mode eff-opac eff-hide-list)
(defun sca2d:tree-resolve-effective (card5Rows / byPath resolved row p pp pEff
                                                 vis mode opac vhide effVis effMode effOpac
                                                 effHide pHide hParts tok)
  (setq byPath nil resolved nil)
  (foreach row card5Rows
    (setq p       (cdr (assoc 'path row))
          pp      (sca2d:tree-parent-path p)
          pEff    (if pp (cdr (assoc pp byPath)) nil)
          vis     (strcase (vl-princ-to-string (cdr (assoc 'vis row))))
          mode    (strcase (vl-princ-to-string (cdr (assoc 'mode row))))
          opac    (if (numberp (cdr (assoc 'opac row))) (fix (cdr (assoc 'opac row))) 100)
          vhide   (vl-princ-to-string (cdr (assoc 'views-hide row)))
          ;; Inherit OFF / DISABLE / REF / lower OPAC from parent
          effVis  (if (or (= vis "OFF") (= mode "DISABLE")
                          (and pEff (= (cdr (assoc 'eff-vis pEff)) "OFF")))
                    "OFF"
                    "ON")
          effMode (cond
                    ((or (= mode "DISABLE") (and pEff (= (cdr (assoc 'eff-mode pEff)) "DISABLE"))) "DISABLE")
                    ((or (= mode "REF")     (and pEff (= (cdr (assoc 'eff-mode pEff)) "REF")))     "REF")
                    (T "NORMAL"))
          effOpac (if pEff
                    (min opac (cdr (assoc 'eff-opac pEff)))
                    opac)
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
(defun sca2d:tree-from-cad-block (doc blkVlaObj rawName / rows walk-btr)
  (setq rows (list (list (cons 'path "0") (cons 'node-tree rawName)
                         (cons 'vis "ON") (cons 'mode "NORMAL") (cons 'opac 100)
                         (cons 'views-hide "-") (cons 'mat-ovr "-"))))

  (defun walk-btr (btrName parentPath indent depth / btr counts order ent nm idx total pair isLast branch badge p)
    (if (<= depth 5)
      (progn
        (setq btr (vl-catch-all-apply 'vla-Item (list (vla-get-Blocks doc) btrName)))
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
                                   (cons 'vis "ON") (cons 'mode "NORMAL") (cons 'opac 100)
                                   (cons 'views-hide "-") (cons 'mat-ovr "-"))
                             rows))
              (walk-btr nm p (strcat indent (if isLast "   " "|  ")) (1+ depth))
              (setq idx (1+ idx))
            )
          )
        )
      )
    )
  )

  (if (and doc blkVlaObj (= (type blkVlaObj) 'VLA-OBJECT)
           (= (strcase (vla-get-ObjectName blkVlaObj)) "ACDBBLOCKREFERENCE"))
    (walk-btr (vla-get-Name blkVlaObj) "0" "" 1)
  )
  (reverse rows)
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: LIVE NON-DESTRUCTIVE 3D PREVIEW SYNC (S2TREE)
;;; ----------------------------------------------------------------------------
(defun sca2d:tree-apply-3d-preview (doc ownerHandle / card5Rec mtObj parsed rows eff flatArgs row cnt)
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
          (setq eff      (sca2d:tree-resolve-effective rows)
                flatArgs (list ownerHandle))
          (foreach row eff
            (if (/= (cdr (assoc 'path row)) "0")
              (setq flatArgs
                (append flatArgs
                  (list (cdr (assoc 'comp-name row))
                        (cdr (assoc 'eff-vis   row))
                        (cdr (assoc 'eff-opac  row)))))
            )
          )
          (setq cnt (vl-catch-all-apply 'CadSetup:ScA2dApplyTreePreview flatArgs))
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
  (princ "\n[14_SolidCraftA2DProjectorLink/03_SCA2D_Decompose_Tree.lsp] Material seeder & Component Tree resolver loaded.")
)
(princ)
