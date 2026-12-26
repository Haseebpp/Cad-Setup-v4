;;; ============================================================================
;;; SCA2D_Layers.lsp - Role Layers for 14_SolidCraftA2DProjectorLink
;;; Role   : Config (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; Note   : Material layers use raw sanitized SolidCraft material names (SC_RAW)
;;;          or Db_RealisticLayers studio names (R2L_STUDIO); SCA2D-* layers are
;;;          reserved strictly for staging, zones, gizmos, frames & drafting roles.
;;; ============================================================================

;; Format: (RoleKey LayerName ACI PlotRGB Linetype Lineweight Plot FreezeIn3D Description)
(setq *SCA2D-LAYERS* '(
  ("STAGE"     "SCA2D-STAGE"     6   "200;80;200"  "Continuous" 25 0 1 "Interactive 3D Staging Gizmos and 5 MText Cards (Non-Plotting)")
  ("ZONE"      "SCA2D-ZONE"      32  "235;165;65"  "DASHED"     18 0 1 "3-Level Non-Plotting Staging Zone Boundaries (ZONE_3D, GRID_2D, Slots)")
  ("GRID"      "SCA2D-GRID"      40  "245;185;60"  "DASHED"     18 0 1 "1:1 Canonical Model Space Sheet-Row & Ortho Grid Guides (Non-Plotting)")
  ("VPFRAME"   "SCA2D-VPFRAME"   250 "30;30;30"    "Continuous"  5 0 1 "Non-Plotting View Meta & Viewport Frames")
  ("VISIBLE"   "SCA2D-VISIBLE"   4   "0;110;150"   "Continuous" 25 1 1 "Fallback Visible Projected Edges")
  ("HIDDEN"    "SCA2D-HIDDEN"    9   "110;115;120" "HIDDEN"     15 1 1 "Hidden Occluded Edges")
  ("REF"       "SCA2D-REF"       8   "140;145;155" "DASHED"     13 1 1 "Component Tree Reference (MODE=REF) Context Geometry")
  ("ELEVATION" "SCA2D-ELEVATION" 8   "200;200;200" "Continuous"  5 1 1 "Elevation Solid Color Fills")
  ("SECTION"   "SCA2D-SECTION"   3   "0;120;50"    "Continuous" 30 1 1 "Planar Section Cut Outlines and Hatching")
  ("DETAIL"    "SCA2D-DETAIL"    4   "0;127;95"    "DASHED"     18 1 1 "Popup Detail Callout Frames")
  ("CUTLINE"   "SCA2D-CUTLINE"   1   "180;0;0"     "CENTER"     35 1 1 "Section Cutting Plane Lines")
  ("DIM"       "SCA2D-DIM"       20  "180;75;0"    "Continuous" 18 1 1 "SolidCraft & Auto-Generated Dimensions")
  ("LEDR"      "SCA2D-LEDR"      252 "80;80;80"    "Continuous" 15 1 1 "SolidCraft Notes & Auto-Generated MLeaders")
  ("ANNO"      "SCA2D-ANNO"      2   "170;115;0"   "Continuous" 25 1 1 "View Titles, Tags and Native AcDbTable Schedules")
  ("BORDER"    "SCA2D-BORDER"    7   "0;0;0"       "Continuous" 35 1 0 "Opt-In Sheet Margin Border")
  ("TITLE"     "SCA2D-TITLE"     3   "0;120;50"    "Continuous" 35 1 0 "Opt-In Titleblock Geometry")
))
(princ)
