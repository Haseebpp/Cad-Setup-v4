;;; ==========================================================================
;;; A2D_Stage.lsp - Interactive 3D Staging Baseline Seeding Recipe
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Config (Pure Data - Hot-Reloaded on A2D / A2S / A2B / A2D-RELOAD)
;;; Note  : Controls what A2D-STAGE (A2S) spawns by default. Drawing settings
;;;         live solely in A2D_Settings.lsp; gizmo visuals stay in 12a/12b.
;;; ==========================================================================

;; ===========================================================================
;; 1. SEEDING PROMPT CONTROL
;; Format: (Key | Value | Description)
;; ===========================================================================
(setq *A2D-STAGE-SEED-CONFIG* '(

  ;; Key          Value       Description
  (seed-mode      "PROMPT"    "[PROMPT|BASELINE|AUTOKDE] Prompt on A2S or run zero-prompt with Baseline / AutoKDE")
  (seed-default   "Baseline"  "[Baseline|AutoKDE] Default keyword when seed-mode is PROMPT")

))

;; ===========================================================================
;; 2. BASELINE ELEVATION VIEWS SEEDED ON A2D-STAGE (E01..E07)
;; Format: (ViewKey | Enabled (T/nil) | Description)
;; ===========================================================================
(setq *A2D-STAGE-VIEWS-DATA* '(

  ;; ViewKey  Enabled  Description
  ("FRONT"    T        "Front Elevation (-Y)")
  ("TOP"      T        "Top Plan (+Z)")
  ("RIGHT"    T        "Right Elevation (+X)")
  ("LEFT"     T        "Left Elevation (-X)")
  ("BACK"     T        "Back Elevation (+Y)")
  ("BOTTOM"   nill        "Bottom Plan (-Z)")
  ("ISO"      T        "3D Isometric View")

))

;; ===========================================================================
;; 3. BASELINE SECTION CUTS SEEDED ON A2D-STAGE (S01, S02...)
;;    Also used as fallback if AutoKDE finds zero section candidates.
;; Format: (Axis | Ratio (0.0..1.0) | Flip (T/nil) | Enabled (T/nil) | Description)
;; ===========================================================================
(setq *A2D-STAGE-SECTIONS-DATA* '(

  ;; Axis  Ratio  Flip  Enabled  Description
  ("X"     0.50   nil   T        "[0.0..1.0] Center X Section (S01)")
  ("Y"     0.50   nil   T        "[0.0..1.0] Center Y Section (S02)")
  ("Z"     0.50   nil   nil      "[0.0..1.0] Center Horizontal Plan Section (disabled by default)")

))

;; ===========================================================================
;; 4. DISMANTLE & COMPONENT SEGREGATION DEFAULTS (A2D-DISMANTLE / A2DIS)
;; Format: (Key | Value | Description)
;; ===========================================================================
(setq *A2D-STAGE-DISMANTLE-CONFIG* '(

  ;; Key               Value                   Description
  (dismantle-on-stage  "PROMPT"                "[PROMPT|AUTO|MANUAL] Prompt during A2S when nested blocks are found")
  (bay-side            "RIGHT"                 "[RIGHT|TOP|LEFT] 3D Component Segregation Bay placement side")
  (bay-gap-ratio       0.45                    "[0.15..3.0] Gap ratio between dismantled 3D blocks in the bay")
  (default-orient      "LOCAL"                 "[LOCAL|WORLD] Normalize dismantled INSERTs to local 0-deg axes")
  (default-views       "FRONT|TOP|RIGHT|ISO"   "Default lightweight card views for each dismantled component")
  (show-qty-title      T                       "[T|nil] Append (QTY: N) to component 2D titles when QTY > 1")
  (project-master      T                       "[T|nil] Keep projecting overall Master Assembly alongside components")

))
(princ)
