;;; ==========================================================================
;;; A2D_MasterCache_Schema.lsp - Master Drawing Cache & Component Segregation Schema
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Schema (Pure Data - Loaded before Config/*.lsp)
;;; UsedBy: 12e_A2D_Master_Cache.lsp, 12f_A2D_Dismantle.lsp, 12d_A2D_Stage_Builder.lsp
;;; ==========================================================================

;; ===========================================================================
;; 1. MASTER DRAWING CACHE REGISTRY CONSTANTS (DWG Named Object Dictionary)
;; ===========================================================================
(setq *A2D-MASTER-CACHE-VERSION* "A2D-CACHE-V1")
(setq *A2D-MASTER-NOD-KEY*       "A2D_MASTER_SCHEMA")
(setq *A2D-COMP-META-XREC*       "A2D_COMP_META")

;; ===========================================================================
;; 2. MASTER CACHE ENTITY RECORD SCHEMAS
;; Format: (RecordType ((fieldSym type default "Description") ...))
;;   Types: STR | INT | REAL | BOOL | PT3 | VEC3 | BOX4 | BOX6 | LIST
;; ===========================================================================
(setq *A2D-MASTER-SCHEMA-SPEC* '(

  ;; Top-level Master Assembly record (stored as NOD["A2D_MASTER_SCHEMA"]["ASM_<owner>"])
  (ASSEMBLY
    (schema-version    STR  "A2D-CACHE-V1"      "Schema version tag for forward migration")
    (owner-handle      STR  ""                  "Live Model Space handle of Master 3D block (or GRP_<h>)")
    (raw-name          STR  ""                  "Original assembly / block name")
    (base-name         STR  ""                  "Sanitized unique base name for layouts and block prefixes")
    (members-csv       STR  ""                  "Comma-separated source 3D entity handles")
    (step-path         STR  ""                  "Linked STEP / SolidCraft file path if any")
    (step-rev          STR  ""                  "Last synced STEP revision stamp")
    (step-synced       STR  ""                  "Last synced timestamp string")
    (origin-pt         PT3  (0.0 0.0 0.0)       "Guarded 3D Master InsertionPoint / origin")
    (origin-normal     VEC3 (0.0 0.0 1.0)       "Guarded 3D Master Normal vector")
    (origin-rot        REAL 0.0                 "Guarded 3D Master Rotation (rad)")
    (origin-scale      PT3  (1.0 1.0 1.0)       "Guarded 3D Master (sx sy sz)")
    (anchor-3d         PT3  (0.0 0.0 0.0)       "Guarded 3D Master bounding-box center")
    (bbox-min          PT3  (0.0 0.0 0.0)       "Master 3D bounding box min (WCS)")
    (bbox-max          PT3  (0.0 0.0 0.0)       "Master 3D bounding box max (WCS)")
    (zone-3d-min       PT3  (0.0 0.0 0.0)       "Level-1 3D Assembly Zone box min")
    (zone-3d-max       PT3  (0.0 0.0 0.0)       "Level-1 3D Assembly Zone box max")
    (zone-2d-box       BOX4 nil                 "Level-2 Outer 2D Canonical Grid Zone (minX minY maxX maxY)")
    (comp-bay-box      BOX6 nil                 "3D Component Segregation Bay outer bbox (x1 y1 z1 x2 y2 z2)")
    (sig-3d            STR  ""                  "Translation-invariant 3D geometry/xform/STEP signature")
    (asm-sig           STR  ""                  "Full assembly projection signature")
    (cfg-handle        STR  ""                  "Live CFG MText card handle")
    (r2l-handle        STR  ""                  "Live R2L MText card handle")
    (comp-card-handle  STR  ""                  "Live COMPONENTS MText card handle")
    (dismantle-mode    STR  "NONE"              "NONE | LEVEL1 | MIXED")
    (project-master    BOOL T                   "Whether A2B projects the overall Master Assembly")
    (component-ids     LIST nil                 "Ordered list of active/known component IDs (C01, C02, C02.1...)")
    (views             LIST nil                 "List of VIEW_CACHE alists for Master Assembly")
    (sheets            LIST nil                 "List of SHEET_CACHE alists for Master Assembly")
    (updated-at        STR  ""                  "Last updated timestamp / session timer")
  )

  ;; Dismantled / Segregated Nested Component record
  ;; Stored as NOD["A2D_MASTER_SCHEMA"]["COMP_<masterOwner>_<compId>"]
  (COMPONENT
    (schema-version      STR  "A2D-CACHE-V1"    "Schema version tag")
    (comp-id             STR  ""                "Stable hierarchical ID (C01, C02, C02.1...)")
    (master-owner        STR  ""                "Parent Master Assembly owner-handle")
    (comp-owner          STR  ""                "Live Model Space segregated INSERT handle")
    (block-name          STR  ""                "Nested BlockTableRecord effective name")
    (variant-key         STR  ""                "Dedup key: BLOCK_NAME or BLOCK_NAME|MIRROR_SIGN")
    (display-name        STR  ""                "Human-readable component name")
    (parent-path         STR  ""                "Nested hierarchy path inside Master (e.g. Master/SubAsm/Part)")
    (parent-comp-id      STR  ""                "Parent component ID if expanded from another component, else empty")
    (depth               INT  1                 "Nesting depth inside Master (1 = direct child)")
    (qty                 INT  1                 "Total deduplicated instance count inside Master")
    (has-children        BOOL nil               "T if this block definition itself contains nested blocks")
    (expanded            BOOL nil               "T if user expanded this component into its children")
    (project             BOOL T                 "T = project 2D views in A2B; nil = keep in 3D bay only")
    (orient-mode         STR  "LOCAL"           "LOCAL (normalized 0 deg axes) | WORLD (assembled rotation)")
    (gizmo-mode          STR  "CARD"            "CARD (lightweight default views) | GIZMOS (full 3D gizmos)")
    (views-spec          STR  "FRONT|TOP|RIGHT|ISO" "Pipe-separated views when gizmo-mode=CARD")
    (scale-sign          PT3  (1.0 1.0 1.0)     "Signed prototype scale (preserves mirrored variants -1/1)")
    (assembled-instances LIST nil               "List of assembled home transforms+bboxes inside Master")
    (assembled-bbox-min  PT3  (0.0 0.0 0.0)     "Union 3D bbox min across all instances inside Master")
    (assembled-bbox-max  PT3  (0.0 0.0 0.0)     "Union 3D bbox max across all instances inside Master")
    (local-bbox-min      PT3  (0.0 0.0 0.0)     "Local block-space 3D bbox min")
    (local-bbox-max      PT3  (0.0 0.0 0.0)     "Local block-space 3D bbox max")
    (seg-origin-pt       PT3  (0.0 0.0 0.0)     "Guarded segregated INSERT InsertionPoint (WCS)")
    (seg-normal          VEC3 (0.0 0.0 1.0)     "Guarded segregated INSERT Normal")
    (seg-rot             REAL 0.0               "Guarded segregated INSERT Rotation (rad)")
    (seg-scale           PT3  (1.0 1.0 1.0)     "Guarded segregated INSERT (sx sy sz)")
    (seg-anchor-3d       PT3  (0.0 0.0 0.0)     "Guarded segregated 3D bounding-box center")
    (seg-bbox-min        PT3  (0.0 0.0 0.0)     "Segregated 3D bounding box min (WCS)")
    (seg-bbox-max        PT3  (0.0 0.0 0.0)     "Segregated 3D bounding box max (WCS)")
    (zone-3d-min         PT3  (0.0 0.0 0.0)     "Component 3D Zone box min")
    (zone-3d-max         PT3  (0.0 0.0 0.0)     "Component 3D Zone box max")
    (zone-2d-box         BOX4 nil               "Component 2D Canonical Grid Zone (minX minY maxX maxY)")
    (content-hash        STR  ""                "Per-block geometry/color/extents hash for incremental cache")
    (status              STR  "ACTIVE"          "ACTIVE | EXPANDED | MISSING_IN_MASTER | SKIPPED")
    (views               LIST nil               "List of VIEW_CACHE alists generated for this component")
    (sheets              LIST nil               "List of SHEET_CACHE alists generated for this component")
    (updated-at          STR  ""                "Last updated timestamp / session timer")
  )

  ;; Generated 2D View / Section / Detail cache entry (nested inside ASSEMBLY / COMPONENT)
  (VIEW_CACHE
    (view-code        STR  ""                "Canonical code: E01.. | S01.. | D01..")
    (kind             STR  "VIEW"            "VIEW | SECTION | DETAIL")
    (view-key         STR  ""                "FRONT | TOP | RIGHT | X | Y | Z | BOX | CIRCLE...")
    (view-title       STR  ""                "Display title on 1:1 Drawing Title block")
    (gizmo-handle     STR  ""                "Live 3D gizmo handle (or synthetic CARD_* key)")
    (frame-handle     STR  ""                "Live A2D-VPFRAME polyline handle")
    (sig              STR  ""                "Exact view projection signature")
    (ms-center        PT3  (0.0 0.0 0.0)     "1:1 Model Space canonical center")
    (view-w           REAL 0.0               "1:1 view width")
    (view-h           REAL 0.0               "1:1 view height")
    (proj-shift       PT3  (0.0 0.0 0.0)     "Projection centering shift")
    (basis-x          VEC3 (1.0 0.0 0.0)     "View basis X unit vector")
    (basis-y          VEC3 (0.0 1.0 0.0)     "View basis Y unit vector")
    (scale            REAL 0.1               "Target viewport scale")
    (parent-tag       STR  ""                "Parent section code (for DETAIL views)")
    (block-defs       LIST nil               "Named 2D block definition names created for this view")
    (entity-handles   LIST nil               "Live Model Space entity handles belonging to this view")
    (r2l-sig          STR  ""                "Last synced R2L table signature")
  )

  ;; Generated Paper Space Layout cache entry
  (SHEET_CACHE
    (layout-name      STR  ""                "AutoCAD Paper Space layout tab name")
    (sheet-kind       STR  "2D"              "2D | 3D")
    (paper-id         STR  "ISO_A1_L"        "Paper size ID")
    (scale-str        STR  "1:10"            "Display engineering scale")
    (sheet-sig        STR  ""                "Sheet content signature")
    (viewport-handles LIST nil               "Live AcDbViewport handles on this layout")
  )

))

;; ===========================================================================
;; 3. EDITABLE COMPONENT SEGREGATION MTEXT CARD SCHEMA
;; Settings Format: (KEY "TEXT_KEY" sym TYPE constraint "Hint text")
;; Table Format   : (COL "HEADER" sym TYPE constraint minWidth)
;; ===========================================================================
(setq *A2D-COMP-SETTINGS-SCHEMA* '(

  (KEY "BAY_SIDE"       bay-side        ENUM ("RIGHT" "TOP" "LEFT") "RIGHT | TOP | LEFT  - 3D Component Bay placement side")
  (KEY "BAY_GAP_RATIO"  bay-gap-ratio   REAL (0.15 3.0)             "0.15..3.0  - Spacing ratio between segregated 3D blocks")
  (KEY "DEFAULT_ORIENT" default-orient  ENUM ("LOCAL" "WORLD")      "LOCAL | WORLD  - Local-axis 0-deg straightening vs assembled angle")
  (KEY "DEFAULT_VIEWS"  default-views   STR  nil                    "Pipe-separated default views (e.g. FRONT|TOP|RIGHT|ISO)")
  (KEY "SHOW_QTY_TITLE" show-qty-title  BOOL nil                    "T | nil  - Append (QTY: N) on component titles when QTY > 1")
  (KEY "PROJECT_MASTER" project-master  BOOL nil                    "T | nil  - Also project the overall Master Assembly on A2B")

))

(setq *A2D-COMP-TABLE-SCHEMA* '(

  (COL "ID"          comp-id      STR  nil                 6)
  (COL "COMPONENT"   display-name STR  nil                 22)
  (COL "QTY"         qty          INT  (1 9999)            5)
  (COL "PROJECT"     project      BOOL nil                 7)
  (COL "EXPAND"      expanded     STR  nil                 7)
  (COL "ORIENT"      orient-mode  ENUM ("LOCAL" "WORLD")   7)
  (COL "MODE"        gizmo-mode   ENUM ("CARD" "GIZMOS")   7)
  (COL "VIEWS"       views-spec   STR  nil                 20)
  (COL "BBOX_MM"     bbox-info    STR  nil                 22)

))

(princ)
