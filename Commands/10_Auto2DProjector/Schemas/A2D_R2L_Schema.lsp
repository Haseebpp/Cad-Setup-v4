;;; ==========================================================================
;;; A2D_R2L_Schema.lsp - RGB-to-Layer MText Card Settings Schema
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Schema (Pure Data - Loaded before Config/*.lsp)
;;; UsedBy: 13_RGBToLayer/13a_R2L_State_IO.lsp & 13b_R2L_Parser_Formatter.lsp
;;; ==========================================================================

;; ===========================================================================
;; EXTENSIBLE R2L SETTINGS SCHEMA
;; Format: (KEY | LABEL | HINT)
;; Add future R2L settings here and wire their normalizer in
;; _R2L:NormalizeSettingPair (13b_R2L_Parser_Formatter.lsp).
;; ===========================================================================
(setq *R2L-SETTINGS-SCHEMA* '(

  ;; Key                Label                Hint
  ("HATCH_SCALE_MULT"   "Hatch Scale Mult"   "Section hatch scale multiplier (e.g. 1.0, 10.0, 20.0)")
  ("HATCH_TRANSP"       "Hatch Transp"       "Created hatch transparency (0..90 | BYLAYER | BYBLOCK)")
  ("HATCH_COLOR"        "Hatch Color"        "Section hatch color (ACI 1..255 | R,G,B | BYLAYER | BYBLOCK)")
  ("CREATE_HATCHES"     "Create Hatches"     "Create hatches from Section & Elevation regions (T | nil)")
  ("AUTO_ALIGN_ANSI31"  "Auto-Align ANSI31"  "ANSI31: tall=V(+45), wide=H(-45), square=ANSI37 (T | nil)")
  ("OVERWRITE_LAYERS"   "Overwrite Layers"   "Overwrite existing layer properties (T | nil)")
  ("ENTITY_PROPS"       "Entity Props"       "Relayered entity Ltype/Lwt/Transp (BYBLOCK | BYLAYER)")
  ("AUTO_FILL_MISSING"  "Auto-Fill Missing"  "Auto-create missing RGBs from Realistic DB (T | nil)")
  ("RGB_TOLERANCE"      "RGB Tolerance"      "Perceptual Lab merge & snap tolerance (0=exact .. 60)")

))
(princ)
