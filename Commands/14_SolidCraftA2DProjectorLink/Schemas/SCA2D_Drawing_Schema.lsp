;;; ============================================================================
;;; SCA2D_Drawing_Schema.lsp - solidcraft-drawing/30 -> SCA2D IR Translation Spec
;;; Suite  : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role   : Schema (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; ============================================================================

;; SolidCraft standard paper ID -> SCA2D_PaperSizes.lsp PaperID map
;; Format: ((scStandard scOrient) . sca2dPaperId)
(setq *SCA2D-SC-PAPER-MAP* '(
  (("a0" "landscape") . "ISO_A0_L")
  (("a1" "landscape") . "ISO_A1_L")
  (("a2" "landscape") . "ISO_A2_L")
  (("a3" "landscape") . "ISO_A3_L")
  (("a3" "portrait")  . "ISO_A3_P")
  (("a4" "landscape") . "ISO_A4_L")
  (("a4" "portrait")  . "ISO_A4_P")
  (("ansi_d" "landscape") . "ANSI_D_L")
))

;; SolidCraft view preset -> (DirVec UpVec) in WCS (Z-up, mm)
(setq *SCA2D-SC-VIEW-DIR-MAP* '(
  ("front"           ((0.0 -1.0 0.0)  (0.0 0.0 1.0)))
  ("back"            ((0.0  1.0 0.0)  (0.0 0.0 1.0)))
  ("top"             ((0.0  0.0 1.0)  (0.0 1.0 0.0)))
  ("bottom"          ((0.0  0.0 -1.0) (0.0 1.0 0.0)))
  ("left"            ((-1.0 0.0 0.0)  (0.0 0.0 1.0)))
  ("right"           ((1.0  0.0 0.0)  (0.0 0.0 1.0)))
  ("iso"             ((1.0 -1.0 0.8)  (0.0 0.0 1.0)))
  ("iso_front_right" ((1.0 -1.0 0.8)  (0.0 0.0 1.0)))
  ("iso_front_left"  ((-1.0 -1.0 0.8) (0.0 0.0 1.0)))
  ("iso_back_right"  ((1.0  1.0 0.8)  (0.0 0.0 1.0)))
  ("iso_back_left"   ((-1.0 1.0 0.8)  (0.0 0.0 1.0)))
))

;; SolidCraft visual_style -> SCA2D Card 2 STYLE token
(setq *SCA2D-SC-STYLE-MAP* '(
  ("visible"               . "VISIBLE")
  ("visible_hidden"        . "VISIBLE_HIDDEN")
  ("shaded"                . "SHADED_VISIBLE")
  ("shaded_visible"        . "SHADED_VISIBLE")
  ("shaded_visible_hidden" . "SHADED_VISIBLE")
  ("unlit_visible"         . "VISIBLE")
))
(princ)
