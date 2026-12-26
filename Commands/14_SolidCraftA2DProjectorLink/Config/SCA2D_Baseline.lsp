;;; ============================================================================
;;; SCA2D_Baseline.lsp - Baseline Seeding Recipe (SolidCraft-Aligned Schema)
;;; Suite  : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role   : Config (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; Note   : Used when SOURCE_MODE is BASELINE or when a .sc file has no
;;;          drawings/*.json. Synthesizes the exact same IR as SC_DRAWING.
;;; ============================================================================

;; Format: (Code ViewPreset DirVec UpVec Scale VisualStyle Hidden ElevFill Active Label)
(setq *SCA2D-BASELINE-VIEWS* '(
  ("V01" "FRONT"  (0.0 -1.0 0.0)  (0.0 0.0 1.0)  "1:20" "VISIBLE"        0 1 1 "FRONT ELEVATION")
  ("V02" "TOP"    (0.0  0.0 1.0)  (0.0 1.0 0.0)  "1:20" "VISIBLE"        0 0 1 "TOP PLAN")
  ("V03" "RIGHT"  (1.0  0.0 0.0)  (0.0 0.0 1.0)  "1:20" "VISIBLE"        0 1 1 "RIGHT ELEVATION")
  ("V04" "LEFT"   (-1.0 0.0 0.0)  (0.0 0.0 1.0)  "1:20" "VISIBLE"        0 1 1 "LEFT ELEVATION")
  ("V05" "BACK"   (0.0  1.0 0.0)  (0.0 0.0 1.0)  "1:20" "VISIBLE"        0 0 0 "BACK ELEVATION")
  ("V06" "BOTTOM" (0.0  0.0 -1.0) (0.0 1.0 0.0)  "1:20" "VISIBLE"        0 0 0 "BOTTOM PLAN")
  ("V07" "ISO"    (1.0 -1.0 0.8)  (0.0 0.0 1.0)  "1:20" "SHADED_VISIBLE" 0 1 1 "3D ISOMETRIC VIEW")
))

;; Baseline planar section cuts (strictly following 10_Auto2DProjector planar ACIS engine)
;; Format: (Code Axis Ratio Flip Scale Active Label)
(setq *SCA2D-BASELINE-SECTIONS* '(
  ("S01" "X" 0.50 0 "1:20" 1 "SECTION A-A (X-MID)")
  ("S02" "Y" 0.50 0 "1:20" 1 "SECTION B-B (Y-MID)")
  ("S03" "Z" 0.50 0 "1:20" 0 "PLAN SECTION C-C (Z-MID)")
))
(princ)
