;;; ==========================================================================
;;; A2D_Settings_Schema.lsp - Schema, Categories & Validation for A2D_Settings
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Schema (Pure Data - Loaded before Config/*.lsp)
;;; ==========================================================================

;; ===========================================================================
;; SETTINGS SCHEMA TABLE
;; Format: (Key | Category | Type | Constraint | Default)
;;   Type       : BOOL | INT | REAL | ENUM | PAPER | SCALE | STR
;;   Constraint : (min max) for INT/REAL, ("OPT1" ...) for ENUM, or nil
;;   Default    : Safe fallback value if a hand-edited Config value is invalid
;; ===========================================================================
(setq *A2D-SETTINGS-SCHEMA-DATA* '(

  ;; Key                    Category        Type   Constraint                                                                                 Default
  ;; AutoPipeline
  (auto-select-mode         "AutoPipeline"  ENUM   ("PICKFIRST_OR_PROMPT" "AUTO_ALL" "PROMPT")                                                "PICKFIRST_OR_PROMPT")
  (auto-cluster-loose       "AutoPipeline"  BOOL   nil                                                                                        T)
  (cluster-gap-ratio        "AutoPipeline"  REAL   (0.05 2.0)                                                                                 0.35)
  (auto-report-log          "AutoPipeline"  BOOL   nil                                                                                        T)
  (auto-telemetry-csv       "AutoPipeline"  BOOL   nil                                                                                        T)

  ;; Sheet
  (paper-id                 "Sheet"         PAPER  nil                                                                                        "ISO_A1_L")
  (auto-paper-select        "Sheet"         BOOL   nil                                                                                        nil)
  (auto-paper-pool          "Sheet"         STR    nil                                                                                        "ISO_A3_L|ISO_A2_L|ISO_A1_L|ISO_A0_L")
  (auto-min-scale           "Sheet"         REAL   (0.001 1.0)                                                                                0.02)
  (custom-sheet-w           "Sheet"         REAL   (100.0 5000.0)                                                                             841.0)
  (custom-sheet-h           "Sheet"         REAL   (100.0 5000.0)                                                                             594.0)
  (sheet-2d-suffix          "Sheet"         STR    nil                                                                                        "_2D")
  (scale-mode               "Sheet"         ENUM   ("AUTO" "FIXED")                                                                           "AUTO")
  (fixed-scale              "Sheet"         SCALE  nil                                                                                        "1:10")
  (proj-angle               "Sheet"         INT    (1 3)                                                                                      3)
  (titleblock-mode          "Sheet"         ENUM   ("PROCEDURAL" "CUSTOM_BLOCK")                                                              "PROCEDURAL")
  (titleblock-block         "Sheet"         STR    nil                                                                                        "NONE")
  (auto-pdf-setup           "Sheet"         BOOL   nil                                                                                        T)

  ;; Views
  (views-enabled            "Views"         STR    nil                                                                                        "FRONT|TOP|RIGHT|ISO")
  (auto-adaptive-views      "Views"         BOOL   nil                                                                                        T)
  (auto-add-asym-views      "Views"         BOOL   nil                                                                                        T)
  (auto-sym-thresh          "Views"         REAL   (0.50 1.0)                                                                                 0.88)
  (auto-asym-add-thresh     "Views"         REAL   (0.10 0.90)                                                                                0.55)
  (auto-flat-prune-ratio    "Views"         REAL   (0.005 0.25)                                                                               0.04)
  (show-hidden              "Views"         BOOL   nil                                                                                        nil)
  (hidden-transparency      "Views"         INT    (0 90)                                                                                     90)
  (enable-elev-fill         "Views"         BOOL   nil                                                                                        nil)
  (elev-fill-mode           "Views"         ENUM   ("OCCLUDED" "PAINTER")                                                                     "OCCLUDED")
  (elev-fill-transparency   "Views"         INT    (0 90)                                                                                     50)
  (color-mode               "Views"         ENUM   ("SOLID_COLOR" "BYLAYER")                                                                  "SOLID_COLOR")
  (enable-2d-sheets         "Views"         BOOL   nil                                                                                        nil)
  (enable-3d-sheet          "Views"         BOOL   nil                                                                                        nil)
  (vs-3d-primary            "Views"         STR    nil                                                                                        "Shaded with edges")
  (max-explode-depth        "Views"         INT    (1 64)                                                                                     16)
  (max-color-solprof        "Views"         INT    (1 128)                                                                                    48)

  ;; AutoMath
  (auto-gci-w-entropy       "AutoMath"      REAL   (0.0 1.0)                                                                                  0.35)
  (auto-gci-w-count         "AutoMath"      REAL   (0.0 1.0)                                                                                  0.30)
  (auto-gci-w-void          "AutoMath"      REAL   (0.0 1.0)                                                                                  0.15)
  (auto-gci-w-disp          "AutoMath"      REAL   (0.0 1.0)                                                                                  0.20)
  (auto-gci-nref            "AutoMath"      INT    (4 200)                                                                                    32)
  (auto-adaptive-budget     "AutoMath"      BOOL   nil                                                                                        T)

  ;; Sections
  (auto-sections            "Sections"      BOOL   nil                                                                                        T)
  (section-axes             "Sections"      STR    nil                                                                                        "X|Y")
  (kde-samples              "Sections"      INT    (16 256)                                                                                   64)
  (section-min-occ          "Sections"      INT    (1 20)                                                                                     2)
  (section-thresh           "Sections"      REAL   (0.1 10.0)                                                                                 1.30)
  (sec-edge-weight          "Sections"      REAL   (0.0 3.0)                                                                                  0.35)
  (max-sections             "Sections"      INT    (0 10)                                                                                     3)
  (hatch-pattern            "Sections"      STR    nil                                                                                        "ANSI31")
  (hatch-scale-mm           "Sections"      REAL   (0.2 20.0)                                                                                 1.8)

  ;; Details
  (auto-details             "Details"       BOOL   nil                                                                                        T)
  (detail-planes            "Details"       STR    nil                                                                                        "FRONT|TOP")
  (detail-shape             "Details"       ENUM   ("BOX" "CIRCLE")                                                                           "BOX")
  (micro-ratio              "Details"       REAL   (0.05 0.60)                                                                                0.20)
  (dbscan-eps-ratio         "Details"       REAL   (0.02 0.40)                                                                                0.12)
  (dbscan-minpts            "Details"       INT    (2 20)                                                                                     3)
  (detail-thresh            "Details"       REAL   (1.0 50.0)                                                                                 10.5)
  (max-details              "Details"       INT    (0 12)                                                                                     3)
  (detail-default-mag       "Details"       REAL   (1.5 12.0)                                                                                 3.0)
  (clip-segments            "Details"       INT    (12 72)                                                                                    36)

  ;; Dims
  (dim-density              "Dims"          INT    (0 100)                                                                                    0)
  (auto-adaptive-dim        "Dims"          BOOL   nil                                                                                        nil)
  (auto-dim-min             "Dims"          INT    (0 100)                                                                                    25)
  (auto-dim-max             "Dims"          INT    (0 100)                                                                                    90)
  (dim-saliency-mode        "Dims"          ENUM   ("COUNT" "HYBRID_VOL")                                                                     "HYBRID_VOL")
  (dim-vol-weight           "Dims"          REAL   (0.0 2.0)                                                                                  0.45)
  (dim-style-mode           "Dims"          ENUM   ("ARCH_TICK" "ISO_ARROW")                                                                  "ARCH_TICK")
  (dim-scopes               "Dims"          STR    nil                                                                                        "PRIMARY|HOLES")
  (dim-txt-h                "Dims"          REAL   (1.5 8.0)                                                                                  2.8)
  (dim-arrow-sz             "Dims"          REAL   (1.0 8.0)                                                                                  2.5)
  (dim-tier1-off            "Dims"          REAL   (6.0 40.0)                                                                                 15.0)
  (dim-tier2-off            "Dims"          REAL   (12.0 60.0)                                                                                26.0)
  (dim-min-gap-mm           "Dims"          REAL   (4.0 40.0)                                                                                 13.0)
  (dim-max-chains           "Dims"          INT    (2 30)                                                                                     6)
  (dim-max-cyls             "Dims"          INT    (0 20)                                                                                     3)

  ;; Leaders
  (enable-leaders           "Leaders"       BOOL   nil                                                                                        nil)
  (leader-mode              "Leaders"       ENUM   ("MATERIAL_THK" "PART_NAME" "BOM_BALLOON")                                                 "MATERIAL_THK")
  (leader-scopes            "Leaders"       STR    nil                                                                                        "PRIMARY|SECTION")
  (leader-dedup             "Leaders"       BOOL   nil                                                                                        T)
  (leader-max-per-view      "Leaders"       INT    (1 30)                                                                                     8)
  (leader-bom-table         "Leaders"       BOOL   nil                                                                                        nil)

  ;; Optimizer
  (voxel-res                "Optimizer"     INT    (3 12)                                                                                     5)
  (pack-gap-mm              "Optimizer"     REAL   (4.0 40.0)                                                                                 16.0)
  (ms-model-gap-ratio       "Optimizer"     REAL   (0.2 5.0)                                                                                  1.35)
  (target-fill-ratio        "Optimizer"     REAL   (0.40 0.92)                                                                                0.76)
  (sa-iterations            "Optimizer"     INT    (8 128)                                                                                    48)
  (relax-iterations         "Optimizer"     INT    (4 48)                                                                                     16)
  (opt-w-waste              "Optimizer"     REAL   (0.0 20.0)                                                                                 3.8)
  (opt-w-s1fill             "Optimizer"     REAL   (0.0 20.0)                                                                                 1.6)
  (opt-w-sheets             "Optimizer"     REAL   (0.0 10.0)                                                                                 0.55)
  (opt-w-prim               "Optimizer"     REAL   (0.0 20.0)                                                                                 1.15)
  (opt-s1fill-target        "Optimizer"     REAL   (0.30 0.90)                                                                                0.68)
  (opt-prim-target          "Optimizer"     REAL   (0.15 0.65)                                                                                0.34)

))
(princ)
