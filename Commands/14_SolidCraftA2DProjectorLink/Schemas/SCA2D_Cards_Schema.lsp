;;; ============================================================================
;;; SCA2D_Cards_Schema.lsp - Declarative Schemas for Cards 1, 2, and 4
;;; Role   : Schema (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; Note   : Consumed by 04_SCA2D_Stage_Cards.lsp for rendering, strict
;;;          validation, in-place re-beautification, and 3-way S2SYNC merge.
;;; ============================================================================

;; ---------------------------------------------------------------------------
;; CARD 1: DRAWING & SHEETS / TITLEBLOCK
;; Mixed KV header + Sheet Table
;; KV Row Format  : (HEADING "Title") | (KEY "TEXT_KEY" cfg-sym TYPE constraint "Hint")
;; Col Row Format : (COL "HDR" field-sym TYPE constraint minW gutter)
;; ---------------------------------------------------------------------------
(setq *SCA2D-CARD1-KV-SCHEMA* '(
  (HEADING "SOLIDCRAFT DRAWING SETTINGS")
  (KEY "SOURCE_MODE"  source-mode  ENUM  ("SC_DRAWING" "BASELINE" "AUTOKDE" "HYBRID") "SC_DRAWING | BASELINE | AUTOKDE | HYBRID")
  (KEY "DRAWING_ID"   drawing-id   STR   nil                                          "SolidCraft drawing id or AUTO")
  (KEY "PROJECTION"   projection   ENUM  ("FIRST" "THIRD")                            "FIRST (ISO) | THIRD (ANSI)")
  (KEY "LINE_GROUP"   line-group   REAL  (0.25 2.0)                                   "ISO 128 wide line mm: 0.25|0.35|0.5|0.7|1|1.4|2")
  (KEY "TEXT_HEIGHT"  text-height  REAL  (1.5 12.0)                                   "Default annotation text height (mm)")
  (KEY "UNITS"        units        ENUM  ("MM" "IN" "CM" "M")                         "MM | IN | CM | M")
  (KEY "GRID_MODE"    grid-mode    ENUM  ("A2B_CANONICAL" "SHEET_ROW" "ORTHO_ALIGNED" "COMPACT_PACK") "A2B_CANONICAL | SHEET_ROW | ORTHO_ALIGNED | COMPACT_PACK")
))

(setq *SCA2D-CARD1-TABLE-SCHEMA* '(
  (COL "SHEET_ID"    sheet-id    STR   nil                           8  4.0)
  (COL "NAME"        name        STR   nil                           24 4.0)
  (COL "PAPER"       paper       PAPER nil                           8  4.0)
  (COL "ORIENT"      orient      ENUM  ("LANDSCAPE" "PORTRAIT")      9  4.0)
  (COL "SCALE"       scale       SCALE nil                           6  4.0)
  (COL "PS_SHEET"    create-ps   BOOL  nil                           8  4.0)
  (COL "TB_DWG_NO"   tb-dwg-no   STR   nil                           14 4.0)
  (COL "TB_REV"      tb-rev      STR   nil                           6  4.0)
  (COL "TB_TITLE"    tb-title    STR   nil                           26 4.0)
))

;; ---------------------------------------------------------------------------
;; CARD 2: VIEWS, SECTIONS & DETAILS MANIFEST (2-Way Synced with 3D Gizmos)
;; ---------------------------------------------------------------------------
(setq *SCA2D-CARD2-TABLE-SCHEMA* '(
  (COL "CODE"        code        STR   nil                                                                  6  4.0)
  (COL "KIND"        kind        ENUM  ("BASE" "PROJ" "SEC_FULL" "SEC_PLANAR" "DET_BOX" "DET_CIR" "ISO")    10 4.0)
  (COL "PARENT"      parent      STR   nil                                                                  6  4.0)
  (COL "SHEET"       sheet       STR   nil                                                                  6  4.0)
  (COL "SCALE"       scale       SCALE nil                                                                  6  4.0)
  (COL "STYLE"       style       ENUM  ("VISIBLE" "VISIBLE_HIDDEN" "SHADED_VISIBLE" "WIREFRAME")            14 4.0)
  (COL "HIDDEN"      hidden      BOOL  nil                                                                  6  4.0)
  (COL "ELEV_FILL"   elev-fill   BOOL  nil                                                                  9  4.0)
  (COL "ACTIVE"      active      BOOL  nil                                                                  6  4.0)
  (COL "LABEL"       label       STR   nil                                                                  26 4.0)
))

;; ---------------------------------------------------------------------------
;; CARD 4: ENGINE, MATH & ANNOTATION SETTINGS
;; ---------------------------------------------------------------------------
(setq *SCA2D-CARD4-KV-SCHEMA* '(
  (HEADING "2D PROJECTION & VISUALS (10_Auto2DProjector ENGINE)")
  (KEY "SHOW_HIDDEN"      show-hidden            BOOL  nil                              "T | nil  - Project hidden occluded lines (SCA2D-HIDDEN)")
  (KEY "HIDDEN_TRANSP"    hidden-transparency    INT   (0 90)                           "0..90  - SCA2D-HIDDEN layer transparency (%)")
  (KEY "ELEV_FILL"        enable-elev-fill       BOOL  nil                              "T | nil  - Generate SCA2D-ELEVATION solid-color fills")
  (KEY "ELEV_FILL_MODE"   elev-fill-mode         ENUM  ("OCCLUDED" "PAINTER")           "OCCLUDED (2D Region sub) | PAINTER (back-to-front)")
  (KEY "ELEV_FILL_TRANSP" elev-fill-transparency INT   (0 90)                           "0..90  - SCA2D-ELEVATION transparency (%)")
  (KEY "COLOR_MODE"       color-mode             ENUM  ("SOLID_COLOR" "BYLAYER")        "SOLID_COLOR | BYLAYER")

  (HEADING "CANONICAL GRID & OPT-IN PAPER SPACE SHEETS")
  (KEY "CREATE_2D_SHEETS" create-2d-sheets       BOOL  nil                              "T | nil  - Opt-in Paper Space viewport layouts (default nil)")
  (KEY "CREATE_3D_SHEET"  create-3d-sheet        BOOL  nil                              "T | nil  - Opt-in 3D shaded presentation layout")
  (KEY "VS_3D_PRIMARY"    vs-3d-primary          STR   nil                              "Shaded with edges | Conceptual | Realistic | X-Ray")
  (KEY "MS_GRID_GAP"      ms-grid-gap            REAL  (0.2 5.0)                        "0.2..5.0  - Gap ratio between 3D stage & 1:1 canonical grid")
  (KEY "PACK_GAP_MM"      pack-gap-mm            REAL  (4.0 40.0)                       "4.0..40.0  - Minimum gap between packed views on sheet (mm)")

  (HEADING "MATHEMATICAL & ALGORITHMIC ENGINE")
  (KEY "ENABLE_PCA"       enable-pca             BOOL  nil                              "T | nil  - 3x3 Jacobi PCA hero orientation")
  (KEY "ENABLE_SYMMETRY"  enable-symmetry        BOOL  nil                              "T | nil  - Bilateral symmetry view pruning (AUTOKDE)")
  (KEY "KDE_WEIGHT_MODE"  kde-weight-mode        ENUM  ("MAT_COMP" "SOLID_ONLY" "OFF")  "MAT_COMP (Material+Comp KDE) | SOLID_ONLY | OFF")
  (KEY "DBSCAN_DETAILS"   dbscan-details         BOOL  nil                              "T | nil  - 2D Hashed DBSCAN micro-feature detail boxes")
  (KEY "SA_PACKING"       sa-packing             BOOL  nil                              "T | nil  - MaxRects + Simulated Annealing + Relaxation")
  (KEY "ANTI_COLLISION"   anti-collision         BOOL  nil                              "T | nil  - 2D Interval/Force solver for dims & MLeaders")

  (HEADING "DIMENSIONS, LEADERS & NATIVE TABLES")
  (KEY "DIM_SOURCE"       dim-source             ENUM  ("SC+AUTO" "SC_ONLY" "AUTO_ONLY" "OFF") "SC+AUTO | SC_ONLY | AUTO_ONLY | OFF")
  (KEY "DIM_DENSITY"      dim-density            INT   (0 100)                          "0..100  - Auto-dimension density (%)")
  (KEY "DIM_STYLE"        dim-style              ENUM  ("ARCH_TICK" "ISO_ARROW")        "ARCH_TICK | ISO_ARROW")
  (KEY "NOTE_SOURCE"      note-source            ENUM  ("SC+AUTO" "SC_ONLY" "AUTO_ONLY" "OFF") "SC+AUTO | SC_ONLY | AUTO_ONLY | OFF")
  (KEY "ENABLE_BOM_TABLE" enable-bom-table       BOOL  nil                              "T | nil  - Native AcDbTable Parts List (BOM)")
  (KEY "ENABLE_REV_TABLE" enable-rev-table       BOOL  nil                              "T | nil  - Native AcDbTable Revision Schedule")
))
(princ)
