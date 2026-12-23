;;; ==========================================================================
;;; 05_Selection-Filters.lsp - Smart Entity Filter & Isolation Shortcuts
;;; Layer: Commands (Priority 05)
;;; Author   : Haseeb
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; FILTER & ISOLATION COMMANDS
;;; Powered by CadSetup:FilterSelection from Helpers/Help_Selection.lsp
;;; --------------------------------------------------------------------------

;; Dimensions: SD = Isolate, SDI = Exclude
(defun c:SD  () (CadSetup:FilterSelection "SD"  "DIMENSION"          T   "Dimension"))
(defun c:SDI () (CadSetup:FilterSelection "SDI" "DIMENSION"          nil "Dimension"))

;; Leaders (Standard & Multileader): SL = Isolate, SLI = Exclude
(defun c:SL  () (CadSetup:FilterSelection "SL"  "LEADER,MULTILEADER" T   "Leader"))
(defun c:SLI () (CadSetup:FilterSelection "SLI" "LEADER,MULTILEADER" nil "Leader"))

;; Dimensions & Leaders (Standard & Multileader): SDL = Isolate, SDLI = Exclude
(defun c:SDL  () (CadSetup:FilterSelection "SDL"  "DIMENSION,LEADER,MULTILEADER" T   "Dimension/Leader"))
(defun c:SDLI () (CadSetup:FilterSelection "SDLI" "DIMENSION,LEADER,MULTILEADER" nil "Dimension/Leader"))

;; Block References: SB = Isolate, SBI = Exclude
(defun c:SB  () (CadSetup:FilterSelection "SB"  "INSERT"             T   "Block"))
(defun c:SBI () (CadSetup:FilterSelection "SBI" "INSERT"             nil "Block"))

;; Hatches: SHT / SH = Isolate, SHTI / SHI = Exclude
(defun c:SHT  () (CadSetup:FilterSelection "SHT"  "HATCH"              T   "Hatch"))
(defun c:SHTI () (CadSetup:FilterSelection "SHTI" "HATCH"              nil "Hatch"))
(defun c:SH   () (c:SHT))
(defun c:SHI  () (c:SHTI))

;; Text (Single-Line & MText): ST = Isolate, STI = Exclude
(defun c:ST   () (CadSetup:FilterSelection "ST"   "TEXT,MTEXT"         T   "Text"))
(defun c:STI  () (CadSetup:FilterSelection "STI"  "TEXT,MTEXT"         nil "Text"))

;; External References (Xrefs): SX = Isolate, SXI = Exclude
(defun c:SX   () (CadSetup:FilterSelection "SX"   'CadSetup:IsXref     T   "Xref"))
(defun c:SXI  () (CadSetup:FilterSelection "SXI"  'CadSetup:IsXref     nil "Xref"))

;; Polylines (2D/3D & Lightweight): SP = Isolate, SPI = Exclude
(defun c:SP   () (CadSetup:FilterSelection "SP"   "*POLYLINE"          T   "Polyline"))
(defun c:SPI  () (CadSetup:FilterSelection "SPI"  "*POLYLINE"          nil "Polyline"))

;; Lines: SLN = Isolate, SLNI = Exclude
(defun c:SLN  () (CadSetup:FilterSelection "SLN"  "LINE"               T   "Line"))
(defun c:SLNI () (CadSetup:FilterSelection "SLNI" "LINE"               nil "Line"))

;; Circles & Arcs: SCIR = Isolate, SCIRI = Exclude
(defun c:SCIR  () (CadSetup:FilterSelection "SCIR"  "CIRCLE,ARC"       T   "Circle/Arc"))
(defun c:SCIRI () (CadSetup:FilterSelection "SCIRI" "CIRCLE,ARC"       nil "Circle/Arc"))

;; Viewports: SVP / SV = Isolate, SVPI / SVI = Exclude
(defun c:SVP  () (CadSetup:FilterSelection "SVP"  "VIEWPORT"           T   "Viewport"))
(defun c:SVPI () (CadSetup:FilterSelection "SVPI" "VIEWPORT"           nil "Viewport"))
(defun c:SV   () (c:SVP))
(defun c:SVI  () (c:SVPI))

;; Tables: STB = Isolate, STBI = Exclude
(defun c:STB  () (CadSetup:FilterSelection "STB"  "TABLE"              T   "Table"))
(defun c:STBI () (CadSetup:FilterSelection "STBI" "TABLE"              nil "Table"))

;; Wipeouts: SW = Isolate, SWI = Exclude
(defun c:SW   () (CadSetup:FilterSelection "SW"   "WIPEOUT"            T   "Wipeout"))
(defun c:SWI  () (CadSetup:FilterSelection "SWI"  "WIPEOUT"            nil "Wipeout"))

;; Regions: SR = Isolate, SRI = Exclude
(defun c:SR   () (CadSetup:FilterSelection "SR"   "REGION"             T   "Region"))
(defun c:SRI  () (CadSetup:FilterSelection "SRI"  "REGION"             nil "Region"))

;; All Annotations: SA = Isolate, SAI = Exclude
(defun c:SA   () (CadSetup:FilterSelection "SA"   'CadSetup:IsAnnotation T   "Annotation"))
(defun c:SAI  () (CadSetup:FilterSelection "SAI"  'CadSetup:IsAnnotation nil "Annotation"))

;; Vertical / Taller Objects (Height > Width): SVERT = Isolate, SVERTI = Exclude
(defun c:SVERT  () (CadSetup:FilterSelection "SVERT"  'CadSetup:IsVertical   T   "Vertical/Taller Object"))
(defun c:SVERTI () (CadSetup:FilterSelection "SVERTI" 'CadSetup:IsVertical   nil "Vertical/Taller Object"))

;; Horizontal / Wider Objects (Width > Height): SHOR = Isolate, SHORI = Exclude
(defun c:SHOR   () (CadSetup:FilterSelection "SHOR"   'CadSetup:IsHorizontal T   "Horizontal/Wider Object"))
(defun c:SHORI  () (CadSetup:FilterSelection "SHORI"  'CadSetup:IsHorizontal nil "Horizontal/Wider Object"))

;;; --------------------------------------------------------------------------
;;; VIEWPORT MODEL-SPACE OBJECT SELECTION
;;; Powered by CadSetup:SelectViewportObjects from Helpers/Help_Selection.lsp
;;; --------------------------------------------------------------------------

;; Select all visible Model Space objects inside a Layout viewport boundary (_CP)
(defun c:SELVP () (CadSetup:SelectViewportObjects "SELVP"))

(if *CadSetup-Debug*
  (princ "\n[05_Selection-Filters.lsp] Smart selection filter shortcuts loaded.")
)
(princ)
