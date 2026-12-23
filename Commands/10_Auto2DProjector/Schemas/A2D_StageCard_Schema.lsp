;;; ==========================================================================
;;; A2D_StageCard_Schema.lsp - Per-Assembly Stage Settings MText Card Schema
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Schema (Pure Data - Loaded before Config/*.lsp)
;;; UsedBy: 14_A2D_Stage_Settings_MText.lsp (A2D-STAGE / A2D-BUILD / A2D-CFG)
;;; ==========================================================================

;; ===========================================================================
;; LIVE PER-ASSEMBLY EDITABLE DRAWING SETTINGS SCHEMA
;; Format:
;;   (HEADING "Section Title")
;;   (KEY "TEXT_KEY" cfg-sym TYPE constraint "Hint text")
;; Add future assembly-level A2B settings here — parser & MText renderer pick
;; them up automatically on next Reload Config / A2S / A2B!
;; ===========================================================================
(setq *A2D-STAGE-CFG-SCHEMA* '(

  (HEADING "2D VIEWS & VISUALS")
  (KEY "SHOW_HIDDEN"      show-hidden            BOOL   nil                     "T | nil  - Project hidden occluded lines (A2D-HIDDEN)")
  (KEY "HIDDEN_TRANSP"    hidden-transparency    INT    (0 90)                  "0..90  - A2D-HIDDEN layer transparency (%)")
  (KEY "ELEV_FILL"        enable-elev-fill       BOOL   nil                     "T | nil  - Generate A2D-ELEVATION solid-color fills")
  (KEY "ELEV_FILL_MODE"   elev-fill-mode         ENUM   ("OCCLUDED" "PAINTER")  "OCCLUDED | PAINTER  - 2D subtraction vs back-to-front")
  (KEY "ELEV_FILL_TRANSP" elev-fill-transparency INT    (0 90)                  "0..90  - A2D-ELEVATION layer transparency (%)")
  (KEY "COLOR_MODE"       color-mode             ENUM   ("SOLID_COLOR" "BYLAYER") "SOLID_COLOR | BYLAYER  - Preserve 3D RGB colors vs ByLayer")

  (HEADING "SHEET, SCALE & 3D PRESENTATION")
  (KEY "PAPER_SIZE"       paper-id               PAPER  nil                     "ISO_A1_L | ISO_A2_L | ISO_A3_L | ISO_A0_L | ISO_A3_P | ISO_A4_L | CUSTOM")
  (KEY "SCALE_MODE"       scale-mode             ENUM   ("AUTO" "FIXED")        "AUTO | FIXED  - Auto-fit engineering scale vs locked scale")
  (KEY "FIXED_SCALE"      fixed-scale            SCALE  nil                     "1:1 | 1:2 | 1:5 | 1:10 | 1:20 | 1:25 | 1:50 | 1:100 (when FIXED)")
  (KEY "CREATE_2D_SHEETS" enable-2d-sheets       BOOL   nil                     "T | nil  - Generate <Base>_2D viewport layout(s)")
  (KEY "CREATE_3D_SHEET"  enable-3d-sheet        BOOL   nil                     "T | nil  - Generate <Base>_3D presentation layout")
  (KEY "VS_3D_PRIMARY"    vs-3d-primary          STR    nil                     "Shaded with edges | Conceptual | Realistic | Shaded | X-Ray | Wireframe")
  (KEY "SHEET_2D_SUFFIX"  sheet-2d-suffix        STR    nil                     "Layout suffix for 2D sheets (e.g. _2D)")

  (HEADING "LAYOUT SPACING")
  (KEY "MS_MODEL_GAP"     ms-model-gap-ratio     REAL   (0.2 5.0)               "0.2..5.0  - Gap ratio between 3D model and 2D views")
  (KEY "PACK_GAP_MM"      pack-gap-mm            REAL   (4.0 40.0)              "4.0..40.0  - Minimum gap between packed views on sheet (mm)")

))
(princ)
