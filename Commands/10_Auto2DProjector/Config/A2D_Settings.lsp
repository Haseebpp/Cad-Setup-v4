;;; ==========================================================================
;;; A2D_Settings.lsp - Master Auto2DProjector Settings & Profiles Dictionary
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Config (Pure Data - Hot-Reloaded on A2D / A2S / A2B / A2D-RELOAD)
;;; ==========================================================================

;; ===========================================================================
;; MASTER SETTINGS TABLE
;; Columns: (Key | Current | Profile_Auto_Balanced | Profile_Shop_Dense | Profile_Research_Lab | Description)
;; Booleans use idiomatic LISP T / nil (normalized to 1 / 0 at load time).
;; ===========================================================================
(setq *A2D-SETTINGS-PROFILES*
  '("Current" "Profile_Auto_Balanced" "Profile_Shop_Dense" "Profile_Research_Lab")
)

(setq *A2D-SETTINGS-DATA* '(

  ;; AutoPipeline
  (auto-select-mode         "PICKFIRST_OR_PROMPT"           "PICKFIRST_OR_PROMPT"       "PICKFIRST_OR_PROMPT"  "AUTO_ALL"                      "[PICKFIRST_OR_PROMPT|AUTO_ALL|PROMPT] How A2D-AUTO acquires 3D blocks and solids")
  (auto-cluster-loose       T                               T                           T                      T                               "[T|nil] Split disconnected loose 3D solid groups into separate jobs")
  (cluster-gap-ratio        0.35                            0.35                        0.30                   0.40                            "[0.05..2.0] BBox expansion ratio of median solid span for 3D spatial clustering")
  (auto-report-log          T                               T                           T                      T                               "[T|nil] Print PCA/Entropy/Symmetry/Packing summary after A2D-AUTO")
  (auto-telemetry-csv       T                               nil                         T                      T                               "[T|nil] Append quantitative run metrics to Logs/a2d-auto_telemetry.csv")

  ;; Sheet
  (paper-id                 "ISO_A1_L"                      "ISO_A1_L"                  "ISO_A3_L"             "ISO_A1_L"                      "[ISO_A0_L|ISO_A1_L|ISO_A2_L|ISO_A3_L|ISO_A3_P|ISO_A4_L|ISO_A4_P|ANSI_D_L|CUSTOM] Default paper size")
  (auto-paper-select        nil                             nil                         nil                    T                               "[T|nil] Evaluate candidate papers in auto-paper-pool and pick optimal sheet")
  (auto-paper-pool          "ISO_A3_L|ISO_A2_L|ISO_A1_L|ISO_A0_L" "ISO_A3_L|ISO_A2_L|ISO_A1_L" "ISO_A3_L|ISO_A2_L" "ISO_A3_L|ISO_A2_L|ISO_A1_L|ISO_A0_L" "Pipe-separated PaperIDs evaluated when auto-paper-select=T")
  (auto-min-scale           0.02                            0.02                        0.02                   0.025                           "[0.001..1.0] Preferred minimum projection scale (0.02=1:50) for auto paper selection")
  (custom-sheet-w           841.0                           841.0                       420.0                  841.0                           "[100..5000] Custom paper width (mm) when paper-id is CUSTOM")
  (custom-sheet-h           594.0                           594.0                       297.0                  594.0                           "[100..5000] Custom paper height (mm) when paper-id is CUSTOM")
  (sheet-2d-suffix          "_2D"                           "_2D"                       "_2D"                  "_2D"                           "Layout suffix for 2D viewport sheets")
  (scale-mode               "AUTO"                          "AUTO"                      "AUTO"                 "AUTO"                          "[AUTO|FIXED] Auto-fit optimal engineering scale or lock fixed scale")
  (fixed-scale              "1:10"                          "1:10"                      "1:20"                 "1:10"                          "[2:1|1:1|1:2|1:5|1:10|1:20|1:25|1:50|1:100] Used when scale-mode is FIXED")
  (proj-angle               3                               3                           3                      1                               "[1|3] 3=Third-Angle (ANSI) | 1=First-Angle (ISO)")
  (titleblock-mode          "PROCEDURAL"                    "PROCEDURAL"                "PROCEDURAL"           "PROCEDURAL"                    "[PROCEDURAL|CUSTOM_BLOCK] Built-in ISO frame or user block/DWG")
  (titleblock-block         "NONE"                          "NONE"                      "NONE"                 "NONE"                          "Block name in DWG or .dwg file path")
  (auto-pdf-setup           T                               T                           T                      T                               "[T|nil] Configure DWG To PDF.pc3 media size on layouts")

  ;; Views
  (views-enabled            "FRONT|TOP|RIGHT|ISO"           "FRONT|TOP|RIGHT|ISO"       "FRONT|TOP|RIGHT|ISO"  "FRONT|TOP|RIGHT|ISO"           "Base pipe-separated enabled views (FRONT TOP RIGHT LEFT BACK BOTTOM ISO)")
  (auto-adaptive-views      T                               T                           nil                    T                               "[T|nil] Prune redundant flat views or add LEFT/BACK on asymmetric assemblies")
  (auto-add-asym-views      T                               nil                         nil                    T                               "[T|nil] Automatically include LEFT/BACK when bilateral symmetry < threshold")
  (auto-sym-thresh          0.88                            0.88                        0.90                   0.85                            "[0.50..1.0] Symmetry score above which mirror views are redundant")
  (auto-asym-add-thresh     0.55                            0.55                        0.50                   0.62                            "[0.10..0.90] Symmetry score below which opposite ortho views (LEFT/BACK) are added")
  (auto-flat-prune-ratio    0.04                            0.04                        0.03                   0.05                            "[0.005..0.25] Depth/span ratio below which thin side/top profiles may be simplified")
  (show-hidden              nil                             nil                         nil                    nil                             "[T|nil] Project hidden lines (PH-* -> A2D-HIDDEN)")
  (hidden-transparency      90                              90                          90                     90                              "[0..90] A2D-HIDDEN layer transparency percentage (0=Opaque 90=Subtle)")
  (enable-elev-fill         nil                             nil                         nil                    nil                             "[T|nil] Generate A2D-ELEVATION solid-color region + SOLID hatch fills on all views")
  (elev-fill-mode           "OCCLUDED"                      "OCCLUDED"                  "OCCLUDED"             "OCCLUDED"                      "[OCCLUDED|PAINTER] OCCLUDED=True 2D subtraction | PAINTER=Back-to-front full silhouettes")
  (elev-fill-transparency   50                              50                          50                     50                              "[0..90] A2D-ELEVATION layer transparency percentage (0=Opaque 50=Pastel 90=Subtle)")
  (color-mode               "SOLID_COLOR"                   "SOLID_COLOR"               "SOLID_COLOR"          "SOLID_COLOR"                   "[SOLID_COLOR|BYLAYER] Preserve 3D solid RGB/ACI colors or force ByLayer")
  (enable-2d-sheets         nil                             nil                         nil                    nil                             "[T|nil] Generate <Base>_2D viewport layout(s)")
  (enable-3d-sheet          nil                             nil                         nil                    nil                             "[T|nil] Generate <Base>_3D presentation layout")
  (vs-3d-primary            "Shaded with edges"             "Shaded with edges"         "Shaded with edges"    "Realistic"                     "[Shaded with edges|Conceptual|Realistic|Shaded|X-Ray|Wireframe] Visual style for Hero 3D viewport")
  (max-explode-depth        16                              16                          16                     16                              "[1..64] Maximum recursive block nesting depth")
  (max-color-solprof        48                              48                          48                     64                              "[1..128] Max distinct colors before fallback matching")

  ;; AutoMath
  (auto-gci-w-entropy       0.35                            0.35                        0.35                   0.40                            "[0.0..1.0] Weight of 3D Shannon voxel entropy in Geometric Complexity Index")
  (auto-gci-w-count         0.30                            0.30                        0.30                   0.25                            "[0.0..1.0] Weight of log solid count in Geometric Complexity Index")
  (auto-gci-w-void          0.15                            0.15                        0.15                   0.15                            "[0.0..1.0] Weight of (1 - fillDensity) in Geometric Complexity Index")
  (auto-gci-w-disp          0.20                            0.20                        0.20                   0.20                            "[0.0..1.0] Weight of log-size dispersion in Geometric Complexity Index")
  (auto-gci-nref            32                              32                          32                     24                              "[4..200] Reference assembly solid count N_ref where log count term saturates to 1.0")
  (auto-adaptive-budget     T                               T                           nil                    T                               "[T|nil] Modulate max sections and details dynamically from Geometric Complexity Index")

  ;; Sections
  (auto-sections            T                               T                           T                      T                               "[T|nil] Enable KDE + occlusion automatic section detection")
  (section-axes             "X|Y"                           "X|Y"                       "X|Y"                  "X|Y|Z"                         "Pipe-separated allowed axes for auto section cuts (X Y Z)")
  (kde-samples              64                              64                          64                     96                              "[16..256] 1D Silverman KDE grid samples")
  (section-min-occ          2                               2                           2                      1                               "[1..20] Minimum solids crossed for auto section cut")
  (section-thresh           1.30                            1.30                        1.20                   1.10                            "[0.1..10.0] Minimum KDE x ln(1+occ) score")
  (sec-edge-weight          0.35                            0.35                        0.25                   0.50                            "[0.0..3.0] Bonus weight for solid boundary transitions at candidate cut plane")
  (max-sections             3                               3                           3                      5                               "[0..10] Maximum automatic section cuts")
  (hatch-pattern            "ANSI31"                        "ANSI31"                    "ANSI31"               "ANSI31"                        "AutoCAD hatch pattern for cut faces")
  (hatch-scale-mm           1.8                             1.8                         1.5                    1.6                             "[0.2..20.0] Paper-space target hatch scale in mm")

  ;; Details
  (auto-details             T                               T                           T                      T                               "[T|nil] Enable DBSCAN micro-feature detail cutouts")
  (detail-planes            "FRONT|TOP"                     "FRONT"                     "FRONT"                "FRONT|TOP|RIGHT"               "Pipe-separated views scanned by DBSCAN detail detector (FRONT TOP RIGHT)")
  (detail-shape             "BOX"                           "BOX"                       "BOX"                  "BOX"                           "[BOX|CIRCLE] Rectangular popup box or circular cutout")
  (micro-ratio              0.20                            0.20                        0.22                   0.25                            "[0.05..0.60] Max solid size ratio relative to assembly span")
  (dbscan-eps-ratio         0.12                            0.12                        0.12                   0.14                            "[0.02..0.40] Neighborhood epsilon ratio of view span")
  (dbscan-minpts            3                               3                           3                      2                               "[2..20] Minimum cluster size for detail detection")
  (detail-thresh            10.5                            10.5                        9.5                    8.5                             "[1.0..50.0] Minimum DBSCAN density index")
  (max-details              3                               3                           3                      5                               "[0..12] Maximum automatic detail boxes")
  (detail-default-mag       3.0                             3.0                         3.0                    4.0                             "[1.5..12.0] Default magnification multiplier for popup boxes")
  (clip-segments            36                              36                          36                     36                              "[12..72] Polygon segments for circular XCLIP")

  ;; Dims
  (dim-density              0                               0                           0                      0                               "[0..100] Base dimension density (used directly when auto-adaptive-dim=nil)")
  (auto-adaptive-dim        nil                             nil                         nil                    nil                             "[T|nil] Scale dim-density automatically between auto-dim-min and auto-dim-max using GCI")
  (auto-dim-min             25                              25                          40                     30                              "[0..100] Minimum dimension density for simple assemblies (%)")
  (auto-dim-max             90                              90                          95                     100                             "[0..100] Maximum dimension density for complex assemblies (%)")
  (dim-saliency-mode        "HYBRID_VOL"                    "HYBRID_VOL"                "HYBRID_VOL"           "HYBRID_VOL"                    "[COUNT|HYBRID_VOL] Rank chain datums by frequency COUNT or frequency+volume HYBRID_VOL")
  (dim-vol-weight           0.45                            0.45                        0.35                   0.60                            "[0.0..2.0] Log-volume saliency multiplier in HYBRID_VOL datum clustering")
  (dim-style-mode           "ARCH_TICK"                     "ARCH_TICK"                 "ARCH_TICK"            "ISO_ARROW"                     "[ARCH_TICK|ISO_ARROW] Architectural ticks vs ISO arrows")
  (dim-scopes               "PRIMARY|HOLES"                 "PRIMARY|HOLES"             "PRIMARY|SECTION|HOLES" "PRIMARY|SECTION|DETAIL|HOLES" "Pipe-separated views receiving auto-dimensions")
  (dim-txt-h                2.8                             2.8                         2.6                    2.8                             "[1.5..8.0] Paper-space dimension text height in mm")
  (dim-arrow-sz             2.5                             2.5                         2.3                    2.5                             "[1.0..8.0] Paper-space arrow or tick size in mm")
  (dim-tier1-off            15.0                            15.0                        14.0                   15.0                            "[6.0..40.0] First chain dimension offset from view in mm")
  (dim-tier2-off            26.0                            26.0                        24.0                   26.0                            "[12.0..60.0] Overall dimension tier offset from view in mm")
  (dim-min-gap-mm           13.0                            13.0                        10.0                   12.0                            "[4.0..40.0] Base minimum datum spacing in mm (scaled by density)")
  (dim-max-chains           6                               6                           10                     8                               "[2..30] Max datum steps per axis (scaled by density)")
  (dim-max-cyls             3                               3                           5                      4                               "[0..20] Max diametric hole/boss callouts per view")

  ;; Leaders
  (enable-leaders           nil                             nil                         nil                    nil                             "[T|nil] Enable automated MLEADER generation")
  (leader-mode              "MATERIAL_THK"                  "MATERIAL_THK"              "BOM_BALLOON"          "MATERIAL_THK"                  "[MATERIAL_THK|PART_NAME|BOM_BALLOON] Callout content template")
  (leader-scopes            "PRIMARY|SECTION"               "PRIMARY|SECTION"           "PRIMARY|SECTION"      "PRIMARY|SECTION"               "Pipe-separated views receiving automated leaders")
  (leader-dedup             T                               T                           T                      T                               "[T|nil] Avoid repeating identical callout labels in the same view")
  (leader-max-per-view      8                               8                           10                     10                              "[1..30] Maximum leader callouts per view")
  (leader-bom-table         nil                             nil                         T                      nil                             "[T|nil] Generate parts/material schedule table in Model Space")

  ;; Optimizer
  (voxel-res                5                               5                           5                      6                               "[3..12] 3D voxel grid resolution for Shannon entropy")
  (pack-gap-mm              16.0                            16.0                        14.0                   16.0                            "[4.0..40.0] Minimum whitespace gap between packed views on sheet")
  (ms-model-gap-ratio       1.35                            1.35                        1.35                   1.35                            "[0.2..5.0] Clear gap ratio of 3D assembly span between 3D model and generated 2D views")
  (target-fill-ratio        0.76                            0.76                        0.78                   0.80                            "[0.40..0.92] Target packing density ratio")
  (sa-iterations            48                              48                          56                     72                              "[8..128] Stochastic SA packing iterations")
  (relax-iterations         16                              16                          16                     24                              "[4..48] Gauss-Seidel centroidal relaxation passes")
  (opt-w-waste              3.8                             3.8                         3.8                    4.2                             "[0.0..20.0] Global optimizer penalty weight for (1 - avgFill)")
  (opt-w-s1fill             1.6                             1.6                         1.6                    1.8                             "[0.0..20.0] Global optimizer penalty weight when Sheet 1 fill < opt-s1fill-target")
  (opt-w-sheets             0.55                            0.55                        0.45                   0.65                            "[0.0..10.0] Global optimizer penalty per continuation sheet")
  (opt-w-prim               1.15                            1.15                        1.15                   1.10                            "[0.0..20.0] Global optimizer penalty when primary macro-block < opt-prim-target")
  (opt-s1fill-target        0.68                            0.68                        0.70                   0.72                            "[0.30..0.90] Minimum desired Sheet 1 fill ratio before penalty applies")
  (opt-prim-target          0.34                            0.34                        0.34                   0.36                            "[0.15..0.65] Minimum desired primary view area fraction on Sheet 1")

))
(princ)
