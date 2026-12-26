;;; ============================================================================
;;; SCA2D_UserMaterials.lsp - Persistent User Material Presets & Mapping Rules
;;; Suite : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role  : Config (Pure Data - Auto-loaded by 00_SCA2D_Config.lsp, updated by S2M)
;;; ============================================================================
;;; Format of *SCA2D-USER-MAT-PRESETS* (12-col Db_Layers-compatible material specs):
;;;   (LayerName ACI SampleRGB Ltype Lwt Plot HatchPat HScale HRot LTransp Locked Desc)
;;;
;;; Format of *SCA2D-USER-MAT-RULES* (Saved manual mappings remembered across DWGs):
;;;   (MatchKind MatchKey TargetLayer KeepNameP PresetName ACI HatchPat HScale HRot LTransp Ltype Lwt Plot Locked Desc)
;;;     MatchKind : "NAME" (SolidCraft/CAD material name) | "RGB" ("R,G,B")
;;; ============================================================================

(setq *SCA2D-USER-MAT-PRESETS* '(
))

(setq *SCA2D-USER-MAT-RULES* '(
))
(princ)
