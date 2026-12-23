;;; ==========================================================================
;;; A2D_Layers.lsp - Auto2DProjector Layer Dictionary & Plot Specifications
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Config (Pure Data - Hot-Reloaded on A2D / A2S / A2B / A2D-RELOAD)
;;; ==========================================================================

;; ===========================================================================
;; MASTER LAYER TABLE
;; Format: (RoleKey | LayerName | ACI | PlotRGB | Linetype | Lineweight (0.01mm) | Plot (T/nil) | FreezeIn3D (T/nil) | Description)
;; ===========================================================================
(setq *A2D-LAYERS-DATA* '(

  ;; RoleKey     LayerName        ACI  PlotRGB        Linetype      LW  Plot  Freeze3D  Description
  ("VISIBLE"     "A2D-VISIBLE"    4    "0;110;150"    "Continuous"  25  T     T         "Visible Projected Edges")
  ("HIDDEN"      "A2D-HIDDEN"     9    "110;115;120"  "HIDDEN"      15  T     T         "Hidden Occluded Edges")
  ("ELEVATION"   "A2D-ELEVATION"  8    "200;200;200"  "Continuous"  5   T     T         "Elevation Solid Color Fills")
  ("SECTION"     "A2D-SECTION"    3    "0;120;50"     "Continuous"  30  T     T         "Section Cut Face Boundaries and Hatching")
  ("DETAIL"      "A2D-DETAIL"     4    "0;127;95"     "DASHED"      18  T     T         "Popup Detail Callout Frames")
  ("CUTLINE"     "A2D-CUTLINE"    1    "180;0;0"      "CENTER"      35  T     T         "Section Cutting Plane Lines")
  ("DIM"         "A2D-DIM"        20   "180;75;0"     "Continuous"  18  T     T         "Auto-Generated Dimensions")
  ("LEDR"        "A2D-LEDR"       252  "80;80;80"     "Continuous"  15  T     T         "Auto-Generated MLeaders and Balloons")
  ("ANNO"        "A2D-ANNO"       2    "170;115;0"    "Continuous"  25  T     T         "View Titles Tags and Schedules")
  ("BORDER"      "A2D-BORDER"     7    "0;0;0"        "Continuous"  35  T     nil       "Sheet Margin Border")
  ("TITLE"       "A2D-TITLE"      3    "0;120;50"     "Continuous"  35  T     nil       "Titleblock Geometry")
  ("VPFRAME"     "A2D-VPFRAME"    250  "30;30;30"     "Continuous"  5   nil   T         "Non-Plotting Viewport and View Meta Frames")
  ("STAGE"       "A2D-STAGE"      6    "200;80;200"   "Continuous"  25  nil   T         "Interactive 3D Staging Gizmos (Non-Plotting)")
  ("ZONE"        "A2D-ZONE"       40   "245;185;60"   "DASHED"      18  nil   T         "3-Level Assembly & 2D Canonical Grid Zone Boxes (Hidden by Default)")

))
(princ)
