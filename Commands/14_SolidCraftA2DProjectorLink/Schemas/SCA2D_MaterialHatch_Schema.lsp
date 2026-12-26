;;; ============================================================================
;;; SCA2D_MaterialHatch_Schema.lsp - Compact Schema for Card 3 (Material -> Layer)
;;; Role   : Schema (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; Note   : Supports:
;;;          - Dual LAYER_NAMING     : SC_RAW (keep names) | R2L_STUDIO (R-MAT-*)
;;;          - Dual LAYER_COLOR_MODE : ACI (legacy CTB) | RGB (raw TrueColor)
;;;          - Comma-separated multiple RGBs mapped to a single target layer
;;;          - Ltype/Lwt/Plot/Lock/Desc inherited from User Library / Db_Layers
;;; ============================================================================

(setq *SCA2D-CARD3-KV-SCHEMA* '(
  (HEADING "HATCH & LAYER SYNC SETTINGS")
  (KEY "LAYER_NAMING"      layer-naming      ENUM   ("SC_RAW" "R2L_STUDIO")   "SC_RAW (keep names) | R2L_STUDIO (R-MAT-*)")
  (KEY "LAYER_COLOR_MODE"  layer-color-mode  ENUM   ("ACI" "RGB")             "ACI (legacy CTB standard) | RGB (TrueColor)")
  (KEY "HATCH_SCALE_MULT"  hatch-scale-mult  REAL   (0.01 100.0)              "Section hatch scale multiplier (legacy 0.2)")
  (KEY "HATCH_TRANSP"      hatch-transp      TRANSP nil                       "Created hatch transparency (0..90 | BYLAYER | BYBLOCK)")
  (KEY "HATCH_COLOR"       hatch-color       HCOLOR nil                       "Section hatch color (ACI 1..255 | R,G,B | BYLAYER | BYBLOCK)")
  (KEY "CREATE_HATCHES"    create-hatches    BOOL   nil                       "T | nil  - Create hatches from Section & Elevation regions")
  (KEY "AUTO_ALIGN_ANSI31" auto-align-ansi31 BOOL   nil                       "T | nil  - ANSI31: tall=V(+45), wide=H(315), sq=ANSI37")
  (KEY "OVERWRITE_LAYERS"  overwrite-layers  BOOL   nil                       "T | nil  - Overwrite existing AutoCAD layer properties")
  (KEY "ENTITY_PROPS"      entity-props      ENUM   ("BYBLOCK" "BYLAYER")     "BYBLOCK (legacy default) | BYLAYER  - Relayered Ltype/Lwt/Tr")
  (KEY "AUTO_FILL_MISSING" auto-fill-missing BOOL   nil                       "T | nil  - Auto-map missing 3D/2D RGBs from Realistic DB")
  (KEY "RGB_TOLERANCE"     rgb-tolerance     INT    (0 60)                    "0..60  - CIE Lab perceptual merge & snap tolerance (0=exact)")
))

;; Compact 8-column Card 3 Table Schema:
;;   - RGB accepts 1 or more comma-separated RGB triplets (e.g. "88,54,32, 124,74,40")
;;     and also parses semicolon/pipe separators if typed manually.
;;   - TRANSP is the AutoCAD Layer transparency (0..90); created hatch transparency
;;     is controlled cleanly by HATCH_TRANSP above (matching legacy A2S/A2B).
;;   - Ltype, Lwt, Plot, Lock & Description are inherited automatically from
;;     Config/SCA2D_UserMaterials.lsp or Database/Db_Layers.lsp / Db_RealisticLayers.lsp.
(setq *SCA2D-CARD3-TABLE-SCHEMA* '(
  (COL "LAYER_NAME" layer     STR      nil                      22 4.0)
  (COL "ACI"        aci       INT      (1 255)                  4  3.0)
  (COL "RGB"        rgb       RGB_LIST nil                      15 4.0)
  (COL "HATCH"      hatch-pat STR      nil                      10 3.0)
  (COL "H_SCALE"    h-scale   REAL     (0.01 500.0)             7  3.0)
  (COL "H_ANGLE"    h-angle   REAL     (-360.0 360.0)           7  3.0)
  (COL "TRANSP"     l-transp  INT      (0 90)                   6  3.0)
  (COL "ACTION"     action    ENUM     ("SYNC" "SKIP" "LOCKED") 6  3.0)
))

;; Legacy 9-column Card 3 schema retained strictly for seamless backward-compatible
;; parsing of DWGs staged prior to the Compact Multi-RGB Card 3 upgrade.
(setq *SCA2D-CARD3-LEGACY9-SCHEMA* '(
  (COL "SC_MATERIAL" sc-mat    STR      nil                      22 4.0)
  (COL "LAYER_NAME"  layer     STR      nil                      22 4.0)
  (COL "ACI"         aci       INT      (1 255)                  4  4.0)
  (COL "RGB"         rgb       RGB_LIST nil                      11 4.0)
  (COL "HATCH_PAT"   hatch-pat STR      nil                      10 4.0)
  (COL "H_SCALE"     h-scale   REAL     (0.01 500.0)             7  4.0)
  (COL "H_ANGLE"     h-angle   REAL     (-360.0 360.0)           7  4.0)
  (COL "H_TRANSP"    h-transp  TRANSP   nil                      8  4.0)
  (COL "ACTION"      action    ENUM     ("SYNC" "SKIP" "LOCKED") 6  4.0)
))
(princ)
