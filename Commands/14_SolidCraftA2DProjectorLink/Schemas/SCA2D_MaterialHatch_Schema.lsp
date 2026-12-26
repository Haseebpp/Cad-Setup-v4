;;; ============================================================================
;;; SCA2D_MaterialHatch_Schema.lsp - Schema for Card 3 (Material -> Layer/Hatch)
;;; Role   : Schema (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; Note   : Dual-mode layer naming:
;;;          - SC_RAW     : raw sanitized SolidCraft material names + smart hatches
;;;          - R2L_STUDIO : studio R-MAT-* layers from Db_RealisticLayers.lsp
;;; ============================================================================

(setq *SCA2D-CARD3-KV-SCHEMA* '(
  (HEADING "HATCH & LAYER SYNC SETTINGS")
  (KEY "LAYER_NAMING"      layer-naming      ENUM  ("SC_RAW" "R2L_STUDIO")    "SC_RAW (SolidCraft names) | R2L_STUDIO (Db_RealisticLayers R-MAT-*)")
  (KEY "HATCH_SCALE_MULT"  hatch-scale-mult  REAL  (0.01 100.0)               "Global section/elevation hatch scale multiplier")
  (KEY "HATCH_TRANSP"      hatch-transp      TRANSP nil                       "0..90 | BYLAYER | BYBLOCK")
  (KEY "HATCH_COLOR"       hatch-color       HCOLOR nil                       "ACI 1..255 | R,G,B | BYLAYER | BYBLOCK")
  (KEY "CREATE_HATCHES"    create-hatches    BOOL  nil                        "T | nil  - Create hatches from Section & Elevation regions")
  (KEY "AUTO_ALIGN_ANSI31" auto-align-ansi31 BOOL  nil                        "T | nil  - Auto-align ANSI31 angle (H=315, V=45, Sq=ANSI37)")
  (KEY "OVERWRITE_LAYERS"  overwrite-layers  BOOL  nil                        "T | nil  - Overwrite existing AutoCAD layer properties")
  (KEY "ENTITY_PROPS"      entity-props      ENUM  ("BYLAYER" "BYBLOCK")      "BYLAYER | BYBLOCK  - Relayered curve Ltype/Lwt/Transp")
  (KEY "RGB_TOLERANCE"     rgb-tolerance     INT   (0 60)                     "0..60  - CIE perceptual tolerance for CAD/STEP solids")
))

(setq *SCA2D-CARD3-TABLE-SCHEMA* '(
  (COL "SC_MATERIAL"   sc-mat     STR    nil                       22 4.0)
  (COL "LAYER_NAME"    layer      STR    nil                       22 4.0)
  (COL "ACI"           aci        INT    (1 255)                   4  4.0)
  (COL "RGB"           rgb        RGB    nil                       11 4.0)
  (COL "HATCH_PAT"     hatch-pat  STR    nil                       10 4.0)
  (COL "H_SCALE"       h-scale    REAL   (0.01 500.0)              7  4.0)
  (COL "H_ANGLE"       h-angle    REAL   (-360.0 360.0)            7  4.0)
  (COL "H_TRANSP"      h-transp   TRANSP nil                       8  4.0)
  (COL "ACTION"        action     ENUM   ("SYNC" "SKIP" "LOCKED")  6  4.0)
))
(princ)
