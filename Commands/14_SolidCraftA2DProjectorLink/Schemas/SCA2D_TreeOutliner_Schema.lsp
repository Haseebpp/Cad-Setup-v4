;;; ============================================================================
;;; SCA2D_TreeOutliner_Schema.lsp - Schema for Card 5 (Component Browser Tree)
;;; Role   : Schema (Pure Data - Loaded by 00_SCA2D_Config.lsp)
;;; Note   : SolidCraft Browser-style indented tree with [xN] instance grouping,
;;;          hierarchical inheritance (VIS/MODE/OPAC), and per-view hiding.
;;; ============================================================================

(setq *SCA2D-CARD5-TABLE-SCHEMA* '(
  (COL "PATH"          path        STR   nil                                 8  4.0)
  (COL "NODE_TREE"     node-tree   STR   nil                                 32 4.0)
  (COL "VIS"           vis         ENUM  ("ON" "OFF")                        4  4.0)
  (COL "MODE"          mode        ENUM  ("NORMAL" "REF" "DISABLE")          7  4.0)
  (COL "OPAC"          opac        INT   (0 100)                             5  4.0)
  (COL "VIEWS_HIDE"    views-hide  STR   nil                                 12 4.0)
  (COL "MAT_OVERRIDE"  mat-ovr     STR   nil                                 18 4.0)
))
(princ)
