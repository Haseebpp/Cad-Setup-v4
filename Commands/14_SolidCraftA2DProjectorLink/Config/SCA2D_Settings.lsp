;;; ============================================================================
;;; SCA2D_Settings.lsp - Default Runtime Settings for 14_SolidCraftA2DProjectorLink
;;; Role   : Config (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; ============================================================================

(setq *SCA2D-CFG* '(
  ;; Card 1: Drawing & Sheets Defaults
  (source-mode             . "SC_DRAWING")
  (drawing-id              . "AUTO")
  (projection              . "FIRST")
  (line-group              . 0.5)
  (text-height             . 3.5)
  (units                   . "mm")
  (grid-mode               . "SHEET_ROW")
  (paper-id                . "ISO_A3_L")
  (scale-mode              . "AUTO")
  (fixed-scale             . "1:50")

  ;; Card 3: Material / Hatch Defaults
  (hatch-scale-mult        . 1.0)
  (hatch-transp            . "50")
  (hatch-color             . "8")
  (create-hatches          . 1)
  (auto-align-ansi31       . 1)
  (overwrite-layers        . 0)
  (entity-props            . "BYLAYER")
  (rgb-tolerance           . 0)

  ;; Card 4: Engine, Math & Annotation Defaults
  (show-hidden             . 0)
  (hidden-transparency     . 90)
  (enable-elev-fill        . 0)
  (elev-fill-mode          . "OCCLUDED")
  (elev-fill-transparency  . 50)
  (color-mode              . "SOLID_COLOR")
  (create-2d-sheets        . 0)
  (create-3d-sheet         . 0)
  (vs-3d-primary           . "Shaded with edges")
  (ms-grid-gap             . 1.35)
  (pack-gap-mm             . 16.0)
  (enable-pca              . 1)
  (enable-symmetry         . 1)
  (kde-weight-mode         . "MAT_COMP")
  (dbscan-details          . 1)
  (sa-packing              . 1)
  (anti-collision          . 1)
  (dim-source              . "SC+AUTO")
  (dim-density             . 40)
  (dim-style               . "ARCH_TICK")
  (note-source             . "SC+AUTO")
  (enable-bom-table        . 1)
  (enable-rev-table        . 1)
))
(princ)
