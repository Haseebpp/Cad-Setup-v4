;;; ==========================================================================
;;; A2D_PaperSizes.lsp - Auto2DProjector Sheet Sizes, Margins & PDF Plot Media
;;; Suite : Auto2DProjector Modular Drafting Software
;;; Role  : Config (Pure Data - Hot-Reloaded on A2D / A2S / A2B / A2D-RELOAD)
;;; ==========================================================================

;; ===========================================================================
;; MASTER PAPER SIZE TABLE
;; Format: (PaperID | Label | WidthMM | HeightMM | Orientation | MarginLeft | MarginOther | TBWidth | TBHeight | PlotterName | CanonicalMediaName)
;; ===========================================================================
(setq *A2D-PAPERS-DATA* '(

  ;; PaperID    Label                            WidthMM  HeightMM  Orientation  MLeft  MOther  TBW    TBH   PlotterName       CanonicalMediaName
  ("ISO_A0_L"   "ISO A0 Landscape (1189x841)"    1189.0   841.0     "Landscape"  20.0   10.0    185.0  58.0  "DWG To PDF.pc3"  "ISO_full_bleed_A0_(841.00_x_1189.00_MM)")
  ("ISO_A1_L"   "ISO A1 Landscape (841x594)"     841.0    594.0     "Landscape"  20.0   10.0    185.0  58.0  "DWG To PDF.pc3"  "ISO_full_bleed_A1_(841.00_x_594.00_MM)")
  ("ISO_A2_L"   "ISO A2 Landscape (594x420)"     594.0    420.0     "Landscape"  20.0   10.0    185.0  58.0  "DWG To PDF.pc3"  "ISO_full_bleed_A2_(594.00_x_420.00_MM)")
  ("ISO_A3_L"   "ISO A3 Landscape (420x297)"     420.0    297.0     "Landscape"  15.0   8.0     155.0  48.0  "DWG To PDF.pc3"  "ISO_full_bleed_A3_(420.00_x_297.00_MM)")
  ("ISO_A3_P"   "ISO A3 Portrait (297x420)"      297.0    420.0     "Portrait"   15.0   8.0     155.0  48.0  "DWG To PDF.pc3"  "ISO_full_bleed_A3_(297.00_x_420.00_MM)")
  ("ISO_A4_L"   "ISO A4 Landscape (297x210)"     297.0    210.0     "Landscape"  12.0   6.0     130.0  42.0  "DWG To PDF.pc3"  "ISO_full_bleed_A4_(297.00_x_210.00_MM)")
  ("ISO_A4_P"   "ISO A4 Portrait (210x297)"      210.0    297.0     "Portrait"   12.0   6.0     130.0  42.0  "DWG To PDF.pc3"  "ISO_full_bleed_A4_(210.00_x_297.00_MM)")
  ("ANSI_D_L"   "ANSI D Landscape (863.6x558.8)" 863.6    558.8     "Landscape"  20.0   10.0    185.0  58.0  "DWG To PDF.pc3"  "ANSI_full_bleed_D_(34.00_x_22.00_Inches)")
  ("CUSTOM"     "Custom Size (from Settings)"    841.0    594.0     "Landscape"  20.0   10.0    185.0  58.0  "DWG To PDF.pc3"  "ISO_full_bleed_A1_(841.00_x_594.00_MM)")

))
(princ)
