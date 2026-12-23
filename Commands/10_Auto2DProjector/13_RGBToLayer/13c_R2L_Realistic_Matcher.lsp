;;; ============================================================================
;;; 13c_R2L_Realistic_Matcher.lsp - Realistic Material DB & Adaptive RGB Matcher
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Requires : 13a..13b, Database\Db_RealisticLayers.lsp (optional with fallback)
;;; ============================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 2e. REALISTIC MATERIAL DB, EFFECTIVE RGB/ACI RESOLVER & ADAPTIVE MATCHER
;;; --------------------------------------------------------------------------

;; _R2L:FallbackRealisticRows - Compact standalone fallback if Db_RealisticLayers.lsp
;; is not loaded via Autorun.lsp (mirrors Db_Layers.lsp ACI/hatch specs with realistic RGBs).
(defun _R2L:FallbackRealisticRows ()
  '(
    ("R-MAT-WALL"         104 "255,255,255" "CONTINUOUS" 25 T "ANSI32"   2.0  0.0  0  nil "Color 104 (Green): Architectural Walls - White drywall / plaster")
    ("R-MAT-WALL"         104 "240,238,234" "CONTINUOUS" 25 T "ANSI32"   2.0  0.0  0  nil "Color 104 (Green): Architectural Walls - Off-white plaster wall")
    ("R-MAT-WOOD-SOLID"   30  "92,56,34"    "CONTINUOUS" 25 T "ANSI38"   6.0  0.0  0  nil "Color 30 (Orange): Solid Wood - Dark walnut timber")
    ("R-MAT-WOOD-SOLID"   30  "154,94,46"   "CONTINUOUS" 25 T "ANSI38"   6.0  0.0  0  nil "Color 30 (Orange): Solid Wood - Warm hardwood timber")
    ("R-MAT-WOOD-PANEL"   32  "168,124,78"  "CONTINUOUS" 25 T "ANSI31"   5.0  0.0  0  nil "Color 32 (Brown): Wood Panel - MDF / plywood substrate")
    ("R-MAT-WOOD-VENEER"  40  "186,144,96"  "CONTINUOUS" 15 T "TRANS"    5.0  0.0  0  nil "Color 40 (Light Brown): Wood Veneer - Natural oak veneer")
    ("R-MAT-LAMI-MELM"    42  "214,200,178" "CONTINUOUS" 18 T "ANSI31"   3.0  0.0  0  nil "Color 42 (Ochre): Laminate / Melamine - Beige / cashmere HPL")
    ("R-MAT-METAL"        90  "28,28,30"    "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Matte black steel")
    ("R-MAT-METAL"        90  "96,100,106"  "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Dark grey steel")
    ("R-MAT-METAL"        90  "165,170,176" "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Brushed stainless steel")
    ("R-MAT-METAL"        90  "200,170,96"  "CONTINUOUS" 25 T "ANSI34"   3.0  0.0  0  nil "Color 90 (Light Green): Metal Structure - Brushed brass trim")
    ("R-MAT-GLASS"        140 "180,218,230" "CONTINUOUS" 18 T "NONE"     1.0  0.0  20 nil "Color 140 (Light Cyan): Glass - Clear / tempered glass")
    ("R-MAT-MIRROR"       142 "208,224,234" "CONTINUOUS" 18 T "AR-RROOF" 2.0 45.0  0  nil "Color 142 (Ice Blue): Mirror - Silvered glass mirror")
    ("R-MAT-CORIAN"       51  "245,242,235" "CONTINUOUS" 25 T "AR-SAND"  0.5  0.0  0  nil "Color 51 (Ivory/Alabaster): Corian / Solid Surface")
    ("R-MAT-STONE-MARBLE" 152 "226,225,222" "CONTINUOUS" 25 T "MARBLE2"  1.0  0.0  0  nil "Color 152 (Cool Slate Gray): Marble - Veined marble")
    ("R-MAT-STONE-QUARTZ" 162 "196,195,192" "CONTINUOUS" 25 T "NET"      4.0  0.0  0  nil "Color 162 (Medium Slate): Quartz - Composite stone")
    ("R-MAT-STONE-SOLID"  150 "116,114,112" "CONTINUOUS" 25 T "AR-CONC"  1.0  0.0  0  nil "Color 150 (Slate Gray): Solid Stone - Granite / basalt")
    ("R-MAT-FABRIC"       211 "168,158,146" "CONTINUOUS" 15 T "ANSI37"   3.0  0.0  0  nil "Color 211 (Pink): Fabric - Acoustic textile panel")
    ("R-MAT-UPHL"         213 "142,88,58"   "CONTINUOUS" 18 T "HOUND"    4.0  0.0  0  nil "Color 213 (Plum): Upholstery & Leather")
    ("R-MAT-PNT-COAT"     11  "196,82,64"   "CONTINUOUS" 13 T "DOTS"     8.0  0.0  0  nil "Color 11 (Salmon): Paint / Coating - PU lacquer")
    ("R-MAT-PLNT"         72  "70,128,56"   "CONTINUOUS" 18 T "NONE"     1.0  0.0  0  nil "Color 72 (Green): Plants & Biophilia")
    ("R-MAT-LIGHTING"     5   "255,240,180" "CONTINUOUS" 25 T "NONE"     1.0  0.0  0  nil "Color 5 (Blue): Lighting - LED profile / diffuser")
  )
)

;; _R2L:FallbackRealisticHints - Minimal fallback keyword table when standalone
(defun _R2L:FallbackRealisticHints ()
  '(
    ("R-MAT-WALL"         0.0 ("WALL" "DRYWALL" "GYPSUM" "PLASTER" "PARTITION"))
    ("R-MAT-WOOD-SOLID"   0.0 ("WALNUT" "OAK" "TEAK" "TIMBER" "WOOD" "HARDWOOD"))
    ("R-MAT-WOOD-PANEL"   1.0 ("MDF" "PLYWOOD" "PLY" "BOARD" "CARCASS"))
    ("R-MAT-WOOD-VENEER"  1.5 ("VENEER" "SLAT"))
    ("R-MAT-LAMI-MELM"    2.0 ("LAMINATE" "MELAMINE" "HPL" "MFC"))
    ("R-MAT-METAL"        0.0 ("METAL" "STEEL" "ALUM" "BRASS" "BRONZE" "IRON" "CHROME" "STAINLESS" "FRAME"))
    ("R-MAT-GLASS"        0.0 ("GLASS" "GLAZING" "VITRINE"))
    ("R-MAT-MIRROR"       4.0 ("MIRROR"))
    ("R-MAT-CORIAN"       5.0 ("CORIAN" "SOLID-SURFACE" "COUNTERTOP"))
    ("R-MAT-STONE-MARBLE" 2.5 ("MARBLE" "CALACATTA" "CARRARA" "TRAVERTINE"))
    ("R-MAT-STONE-QUARTZ" 3.0 ("QUARTZ" "SILESTONE" "DEKTON" "PORCELAIN"))
    ("R-MAT-STONE-SOLID"  3.0 ("STONE" "GRANITE" "BASALT" "SLATE" "CONCRETE"))
    ("R-MAT-FABRIC"       2.0 ("FABRIC" "TEXTILE" "LINEN" "FELT" "ACOUSTIC"))
    ("R-MAT-UPHL"         3.5 ("LEATHER" "UPHOLSTERY" "VELVET" "CUSHION"))
    ("R-MAT-PNT-COAT"     2.5 ("PAINT" "LACQUER" "COAT" "ENAMEL"))
    ("R-MAT-PLNT"         0.0 ("PLANT" "FOLIAGE" "MOSS" "GREEN" "TREE"))
    ("R-MAT-LIGHTING"     1.5 ("LIGHT" "LED" "LAMP" "DIFFUSER"))
  )
)

;; _R2L:EnsureRealisticDbLoaded - Returns *CadSetup-Realistic-Layers-Data* (auto-loading
;; Database\Db_RealisticLayers.lsp if available) or standalone fallback.
(defun _R2L:EnsureRealisticDbLoaded ( / baseDir cand)
  (if (not (and (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*))
    (progn
      (setq cand (findfile "Db_RealisticLayers.lsp"))
      (if (and (null cand) (fboundp 'CadSetup:GetDir) (setq baseDir (CadSetup:GetDir)))
        (setq cand (findfile (strcat baseDir "\\Database\\Db_RealisticLayers.lsp")))
      )
      (if cand
        (vl-catch-all-apply 'load (list cand))
      )
    )
  )
  (if (and (boundp '*CadSetup-Realistic-Layers-Data*) *CadSetup-Realistic-Layers-Data*)
    *CadSetup-Realistic-Layers-Data*
    (_R2L:FallbackRealisticRows)
  )
)

;; _R2L:GetRealisticHints - Returns material keyword hints & default priority penalties
(defun _R2L:GetRealisticHints ()
  (_R2L:EnsureRealisticDbLoaded)
  (if (and (boundp '*CadSetup-Realistic-Material-Hints*) *CadSetup-Realistic-Material-Hints*)
    *CadSetup-Realistic-Material-Hints*
    (_R2L:FallbackRealisticHints)
  )
)

;; _R2L:SrgbLinear - sRGB [0..255] -> linear [0..1]
(defun _R2L:SrgbLinear (c / v)
  (setq v (/ (float c) 255.0))
  (if (<= v 0.04045)
    (/ v 12.92)
    (expt (/ (+ v 0.055) 1.055) 2.4)
  )
)

;; _R2L:LabF - CIE Lab transfer function
(defun _R2L:LabF (tVal)
  (if (> tVal 0.008856)
    (expt tVal (/ 1.0 3.0))
    (+ (* 7.787 tVal) (/ 16.0 116.0))
  )
)

;; _R2L:RgbToLab - Converts (r g b) [0..255] to CIE Lab + Chroma: (list L a b C)
(defun _R2L:RgbToLab (r g b / rl gl bl x y z fx fy fz lVal aVal bVal cVal)
  (setq rl (_R2L:SrgbLinear r)
        gl (_R2L:SrgbLinear g)
        bl (_R2L:SrgbLinear b)
        x  (/ (+ (* rl 0.4124564) (* gl 0.3575761) (* bl 0.1804375)) 0.95047)
        y  (/ (+ (* rl 0.2126729) (* gl 0.7151522) (* bl 0.0721750)) 1.00000)
        z  (/ (+ (* rl 0.0193339) (* gl 0.1191920) (* bl 0.9503041)) 1.08883)
        fx (_R2L:LabF x)
        fy (_R2L:LabF y)
        fz (_R2L:LabF z)
        lVal (- (* 116.0 fy) 16.0)
        aVal (* 500.0 (- fx fy))
        bVal (* 200.0 (- fy fz))
        cVal (sqrt (+ (* aVal aVal) (* bVal bVal))))
  (list lVal aVal bVal cVal)
)

;; _R2L:RgbToHsv - Converts (r g b) [0..255] to (list H S V) where H in [0..360), S,V in [0..1]
(defun _R2L:RgbToHsv (r g b / rf gf bf cmax cmin delta h s v)
  (setq rf    (/ (float r) 255.0)
        gf    (/ (float g) 255.0)
        bf    (/ (float b) 255.0)
        cmax  (max rf gf bf)
        cmin  (min rf gf bf)
        delta (- cmax cmin)
        v     cmax
        s     (if (> cmax 1e-6) (/ delta cmax) 0.0)
        h     (cond
                ((<= delta 1e-6) 0.0)
                ((= cmax rf) (* 60.0 (rem (+ (/ (- gf bf) delta) 6.0) 6.0)))
                ((= cmax gf) (* 60.0 (+ (/ (- bf rf) delta) 2.0)))
                (T           (* 60.0 (+ (/ (- rf gf) delta) 4.0)))))
  (list h s v)
)

;; _R2L:PerceptualColorDist - Weighted CIE Lab + chroma/hue distance so warm wood browns
;; stay cleanly separated from neutral greys/blacks, whites, cool glass, and greens.
(defun _R2L:PerceptualColorDist (lab1 hsv1 lab2 hsv2 / dl da db de c1 c2 hDiff chromaPen huePen)
  (setq dl    (- (nth 0 lab1) (nth 0 lab2))
        da    (- (nth 1 lab1) (nth 1 lab2))
        db    (- (nth 2 lab1) (nth 2 lab2))
        de    (sqrt (+ (* dl dl) (* da da) (* db db)))
        c1    (nth 3 lab1)
        c2    (nth 3 lab2)
        chromaPen 0.0
        huePen    0.0)
  ;; Penalize crossing the achromatic <-> chromatic boundary (e.g. dark brown vs dark grey metal)
  (if (or (and (> c1 14.0) (< c2 5.0))
          (and (> c2 14.0) (< c1 5.0)))
    (setq chromaPen 14.0)
  )
  ;; Gentle hue separation when both colors are clearly chromatic
  (if (and (> c1 10.0) (> c2 10.0))
    (progn
      (setq hDiff (abs (- (nth 0 hsv1) (nth 0 hsv2))))
      (if (> hDiff 180.0) (setq hDiff (- 360.0 hDiff)))
      (setq huePen (* 0.14 hDiff))
    )
  )
  (+ de chromaPen huePen)
)

;; _R2L:GetRealisticSwatches - Returns cached list of precomputed swatches:
;;   (list (list normRow lab hsv baseNameU) ...)
(defun _R2L:GetRealisticSwatches ( / rawRows swatches item norm comps lab hsv)
  (setq rawRows (_R2L:EnsureRealisticDbLoaded))
  (if (and *R2L-RealisticCache* (eq (car *R2L-RealisticCache*) rawRows))
    (cdr *R2L-RealisticCache*)
    (progn
      (setq swatches nil)
      (foreach item rawRows
        (if (setq norm (_R2L:NormalizeLayerRow item))
          (progn
            (setq comps    (_R2L:RgbIntToComponents (nth 3 norm))
                  lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  swatches (cons (list norm lab hsv (strcase (nth 0 norm))) swatches))
          )
        )
      )
      (setq swatches (reverse swatches)
            *R2L-RealisticCache* (cons rawRows swatches))
      swatches
    )
  )
)

;; _R2L:AciToRgbComponents - Converts AutoCAD ACI (1..255) to exact AutoCAD (r g b rgbInt)
;; using AutoCAD's own AcCmColor palette (cached per session, never mutates any layer).
(defun _R2L:AciToRgbComponents (doc aci / hit lay0 tc r g b rgbInt res fromCom)
  (setq aci (if (numberp aci) (min 255 (max 1 (fix (abs aci)))) nil))
  (if (null aci)
    nil
    (if (setq hit (assoc aci *R2L-AciRgbCache*))
      (cdr hit)
      (progn
        (setq res nil fromCom nil)
        (if (and doc (not (vl-catch-all-error-p doc)))
          (progn
            (setq lay0 (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) "0")))
            (if (and lay0 (not (vl-catch-all-error-p lay0)))
              (progn
                (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list lay0)))
                (if (and tc (not (vl-catch-all-error-p tc)))
                  (progn
                    (vl-catch-all-apply 'vla-put-ColorIndex (list tc aci))
                    (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                          g (vl-catch-all-apply 'vla-get-Green (list tc))
                          b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                    (vl-catch-all-apply 'vlax-release-object (list tc))
                    (if (and (numberp r) (numberp g) (numberp b))
                      (progn
                        (setq r       (min 255 (max 0 (fix r)))
                              g       (min 255 (max 0 (fix g)))
                              b       (min 255 (max 0 (fix b)))
                              rgbInt  (+ (* r 65536) (* g 256) b)
                              res     (list r g b rgbInt)
                              fromCom T)
                      )
                    )
                  )
                )
              )
            )
          )
        )
        ;; Safe fallback for core standard ACI indices if COM unavailable
        (if (null res)
          (setq res
            (cond
              ((= aci 1)   (list 255 0   0   16711680))
              ((= aci 2)   (list 255 255 0   16776960))
              ((= aci 3)   (list 0   255 0   65280))
              ((= aci 4)   (list 0   255 255 65535))
              ((= aci 5)   (list 0   0   255 255))
              ((= aci 6)   (list 255 0   255 16711935))
              ((= aci 7)   (list 255 255 255 16777215))
              ((= aci 8)   (list 128 128 128 8421504))
              ((= aci 9)   (list 192 192 192 12632256))
              ((= aci 250) (list 51  51  51  3355443))
              ((= aci 251) (list 91  91  91  5987163))
              ((= aci 252) (list 132 132 132 8684676))
              ((= aci 253) (list 173 173 173 11382189))
              ((= aci 254) (list 214 214 214 14079702))
              ((= aci 255) (list 255 255 255 16777215))
              (T           (list 180 180 180 11842740))))
        )
        ;; Cache exact COM lookups and hardcoded standard ACI indices only (never poison cache with generic fallback)
        (if (or fromCom (member aci '(1 2 3 4 5 6 7 8 9 250 251 252 253 254 255)))
          (setq *R2L-AciRgbCache* (cons (cons aci res) *R2L-AciRgbCache*))
        )
        res
      )
    )
  )
)

;; _R2L:AciToRgbInt - Returns 24-bit RGB integer for AutoCAD ACI (1..255)
(defun _R2L:AciToRgbInt (doc aci / comps)
  (if (setq comps (_R2L:AciToRgbComponents doc aci))
    (nth 3 comps)
    nil
  )
)

;; _R2L:IsIgnoredDraftingLayerP - Returns T if layName is a drafting/annotation/staging layer
;; that should never be treated as a 3D/material entity source during auto-fill.
(defun _R2L:IsIgnoredDraftingLayerP (layName skipA2dViewsP / u)
  (setq u (strcase (vl-string-trim " \t" (if layName layName ""))))
  (or (= u "")
      (wcmatch u "R-ANNO-*,01-HELP-LINE,02-VIEW-PORT,03-GRID-LINE,DEFPOINTS")
      (if skipA2dViewsP
        (wcmatch u "A2D-*")
        (wcmatch u "A2D-STAGE,A2D-DIMS,A2D-TEXT,A2D-HATCH,A2D-HIDDEN,A2D-CENTER,A2D-TITLE,A2D-VPORT,A2D-BREAK")
      )
  )
)

;; _R2L:GetLayerEffectiveColor - Resolves a layer's concrete color:
;;   Checks DXF 420 -> ActiveX TrueColor/ColorBook (194/197) -> DXF 62 ACI -> ACI 7 fallback.
;;   Returns (list colSpec newLayCache) where colSpec = (list kind rgbInt aciOrNil).
(defun _R2L:GetLayerEffectiveColor (doc layName layCache / key hit layEnt layEd c420 c62
                                                          layObj tc cm r g b aci rgbInt res)
  (setq key (strcase (if (and layName (= (type layName) 'STR) (> (strlen layName) 0)) layName "0")))
  (if (and layCache (setq hit (assoc key layCache)))
    (list (cdr hit) layCache)
    (progn
      (setq res    nil
            layEnt (tblobjname "LAYER" (if (and layName (= (type layName) 'STR)) layName "0"))
            layEd  (if layEnt (entget layEnt) nil))
      (if layEd
        (cond
          ((setq c420 (assoc 420 layEd))
           (setq res (list 'RGB (logand (cdr c420) 16777215) nil)))
          ;; ColorBook (DXF 430) or ActiveX TrueColor fallback on Layer
          ((assoc 430 layEd)
           (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
           (if (and layObj (not (vl-catch-all-error-p layObj)))
             (progn
               (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
               (if (and tc (not (vl-catch-all-error-p tc)))
                 (progn
                   (setq cm (vl-catch-all-apply 'vla-get-ColorMethod (list tc))
                         r  (vl-catch-all-apply 'vla-get-Red   (list tc))
                         g  (vl-catch-all-apply 'vla-get-Green (list tc))
                         b  (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                   (vl-catch-all-apply 'vlax-release-object (list tc))
                   (if (and (numberp r) (numberp g) (numberp b))
                     (setq res (list 'RGB (+ (* (fix r) 65536) (* (fix g) 256) (fix b)) nil))
                   )
                 )
               )
             )
           ))
        )
      )
      (if (and (null res) layEd (setq c62 (assoc 62 layEd)))
        (progn
          (setq aci    (abs (cdr c62))
                rgbInt (_R2L:AciToRgbInt doc aci))
          (if rgbInt
            (setq res (list 'ACI rgbInt aci))
          )
        )
      )
      ;; Never-nil fallback (ACI 7 white) so no drawable entity can ever be left uncolored
      (if (null res)
        (setq res (list 'ACI (if (_R2L:AciToRgbInt doc 7) (_R2L:AciToRgbInt doc 7) 16777215) 7))
      )
      (list res (cons (cons key res) layCache))
    )
  )
)

;; _R2L:CleanMaterialHint - Returns nil for generic AutoCAD material names (ByLayer/ByBlock/Global)
(defun _R2L:CleanMaterialHint (matStr / tr u)
  (if (and matStr (= (type matStr) 'STR))
    (progn
      (setq tr (vl-string-trim " \t" matStr)
            u  (strcase tr))
      (if (or (= u "") (member u '("BYLAYER" "BYBLOCK" "GLOBAL" "STANDARD" "DEFAULT")))
        nil
        tr
      )
    )
    nil
  )
)

;; _R2L:GetEntityMaterialHint - Reads AutoCAD Render Material name from an entity (or its layer)
;; for extra keyword classification on uncolored solids / STEP / Revit / SketchUp imports.
(defun _R2L:GetEntityMaterialHint (ent layName matLayCache / obj rawMat cleanMat layKey hit layEnt layObj)
  (setq cleanMat nil)
  (if (and ent (= (type ent) 'ENAME))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (vlax-property-available-p obj 'Material))
        (progn
          (setq rawMat (vl-catch-all-apply 'vla-get-Material (list obj)))
          (if (not (vl-catch-all-error-p rawMat))
            (setq cleanMat (_R2L:CleanMaterialHint rawMat))
          )
        )
      )
    )
  )
  ;; Fallback to layer material (cached per layer name)
  (if (and (null cleanMat) layName (= (type layName) 'STR) (> (strlen layName) 0))
    (progn
      (setq layKey (strcase layName))
      (if (and matLayCache (setq hit (assoc layKey matLayCache)))
        (setq cleanMat (cdr hit))
        (progn
          (setq layEnt (tblobjname "LAYER" layName))
          (if layEnt
            (progn
              (setq layObj (vl-catch-all-apply 'vlax-ename->vla-object (list layEnt)))
              (if (and layObj (not (vl-catch-all-error-p layObj)) (vlax-property-available-p layObj 'Material))
                (progn
                  (setq rawMat (vl-catch-all-apply 'vla-get-Material (list layObj)))
                  (if (not (vl-catch-all-error-p rawMat))
                    (setq cleanMat (_R2L:CleanMaterialHint rawMat))
                  )
                )
              )
            )
          )
          (setq matLayCache (cons (cons layKey cleanMat) matLayCache))
        )
      )
    )
  )
  (list cleanMat matLayCache)
)

;; _R2L:ResolveEntityEffectiveColor - Full effective color resolver for an entity:
;;   Priority: XData ORIG_RGB -> DXF 420 -> ColorBook (DXF 430) -> ByBlock parent ->
;;             Explicit ACI -> Layer-"0" parent -> Layer color -> ACI 7 fallback (never nil).
;;   Returns (list colSpec newLayCache) where colSpec = (list kind rgbInt aciOrNil inheritedP).
;;   kind is one of: 'XDATA_RGB | 'RGB | 'ACI
(defun _R2L:ResolveEntityEffectiveColor (doc ent parentColSpec parentLayColSpec layCache /
                                         ed xdRgb c420 c430 c62 curLay aci rgbInt layRes colSpec
                                         obj tc r g b)
  (setq colSpec nil)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
    (progn
      (setq xdRgb  (_R2L:GetOrigRgbXData ent)
            c420   (assoc 420 ed)
            c430   (assoc 430 ed)
            c62    (cdr (assoc 62 ed))
            curLay (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
      (cond
        (xdRgb
         (setq colSpec (list 'XDATA_RGB xdRgb nil nil)))
        (c420
         (setq colSpec (list 'RGB (logand (cdr c420) 16777215) nil nil)))
        (c430
         (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
         (if (and obj (not (vl-catch-all-error-p obj)))
           (progn
             (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
             (if (and tc (not (vl-catch-all-error-p tc)))
               (progn
                 (setq r (vl-catch-all-apply 'vla-get-Red   (list tc))
                       g (vl-catch-all-apply 'vla-get-Green (list tc))
                       b (vl-catch-all-apply 'vla-get-Blue  (list tc)))
                 (vl-catch-all-apply 'vlax-release-object (list tc))
                 (if (and (numberp r) (numberp g) (numberp b))
                   (setq colSpec (list 'RGB (+ (* (fix r) 65536) (* (fix g) 256) (fix b)) nil nil))
                 )
               )
             )
           )
         ))
        ((and (numberp c62) (= c62 0)) ;; ByBlock
         (if parentColSpec
           (setq colSpec (list (nth 0 parentColSpec) (nth 1 parentColSpec) (nth 2 parentColSpec) T))
           (progn
             (setq layRes   (_R2L:GetLayerEffectiveColor doc curLay layCache)
                   colSpec  (nth 0 layRes)
                   layCache (nth 1 layRes))
             (if colSpec
               (setq colSpec (list (nth 0 colSpec) (nth 1 colSpec) (nth 2 colSpec) T))
             )
           )
         ))
        ((and (numberp c62) (>= c62 1) (<= c62 255)) ;; Explicit ACI
         (setq aci    (fix c62)
               rgbInt (_R2L:AciToRgbInt doc aci))
         (if rgbInt
           (setq colSpec (list 'ACI rgbInt aci nil))
         ))
        (T ;; ByLayer (c62 nil or 256)
         (if (and (= (strcase curLay) "0") parentLayColSpec)
           (setq colSpec (list (nth 0 parentLayColSpec) (nth 1 parentLayColSpec) (nth 2 parentLayColSpec) T))
           (progn
             (setq layRes   (_R2L:GetLayerEffectiveColor doc curLay layCache)
                   colSpec  (nth 0 layRes)
                   layCache (nth 1 layRes))
             (if colSpec
               (setq colSpec (list (nth 0 colSpec) (nth 1 colSpec) (nth 2 colSpec) nil))
             )
           )
         ))
      )
      ;; Never-nil fallback (ACI 7 white) for any drawable entity
      (if (null colSpec)
        (setq colSpec (list 'ACI (if (_R2L:AciToRgbInt doc 7) (_R2L:AciToRgbInt doc 7) 16777215) 7 nil))
      )
    )
  )
  (list colSpec layCache)
)

;; _R2L:TokenizeHintString - Uppercases s and splits on separators into word tokens
(defun _R2L:TokenizeHintString (s / norm pos tok toks)
  (if (and s (= (type s) 'STR) (> (strlen s) 0))
    (progn
      (setq norm (strcase (vl-string-translate "_-./\\()[],:;|" "             " s))
            norm (vl-string-trim " \t" norm)
            toks nil)
      (while (> (strlen norm) 0)
        (if (setq pos (vl-string-search " " norm))
          (progn
            (setq tok  (substr norm 1 pos)
                  norm (vl-string-left-trim " \t" (substr norm (+ pos 2))))
            (if (> (strlen tok) 0) (setq toks (cons tok toks)))
          )
          (progn
            (setq toks (cons norm toks)
                  norm "")
          )
        )
      )
      (reverse toks)
    )
    nil
  )
)

;; _R2L:ScoreHintNameList - Scores a list of context strings against a material's keyword list.
;; Returns (list bestScore bestKeyword) where exact whole-word match = 100, substring (len>=4) = 70.
(defun _R2L:ScoreHintNameList (names keywords weight / bestSc bestKw nm nmU nmNorm toks kw kwU kwNorm sc)
  (setq bestSc 0.0 bestKw nil)
  (foreach nm names
    (if (and nm (= (type nm) 'STR) (> (strlen nm) 0))
      (progn
        (setq nmU    (strcase nm)
              nmNorm (vl-string-translate "_-" "  " nmU)
              toks   (_R2L:TokenizeHintString nmU))
        (foreach kw keywords
          (setq kwU    (strcase kw)
                kwNorm (vl-string-translate "_-" "  " kwU)
                sc     0.0)
          (cond
            ;; Multi-word or hyphenated compound keyword
            ((vl-string-search " " kwNorm)
             (if (or (vl-string-search kwNorm nmNorm) (vl-string-search kwU nmU))
               (setq sc (* 110.0 weight))
             ))
            ;; Exact token match (required for short <= 3 char tokens like MDF, PLY, OAK, ASH, LED)
            ((member kwU toks)
             (setq sc (* 100.0 weight)))
            ;; Substring match only for descriptive keywords (>= 4 chars)
            ((and (>= (strlen kwU) 4) (vl-string-search kwU nmU))
             (setq sc (* 70.0 weight)))
          )
          (if (> sc bestSc)
            (setq bestSc sc bestKw kwU)
          )
        )
      )
    )
  )
  (list bestSc bestKw)
)

;; _R2L:ScoreMaterialHints - Evaluates render materials (highest priority), root block names,
;; nested block names, and entity layer names for a given R-MAT-* target layer.
;; Returns (list totalBoost matchedKw sourceKind)
(defun _R2L:ScoreMaterialHints (keywords matNames rootBlks subBlks layNames /
                                mRes rRes sRes lRes bestSc bestKw srcKind)
  (setq mRes    (_R2L:ScoreHintNameList matNames keywords 1.45)
        rRes    (_R2L:ScoreHintNameList rootBlks keywords 1.35)
        sRes    (_R2L:ScoreHintNameList subBlks  keywords 1.00)
        lRes    (_R2L:ScoreHintNameList layNames keywords 0.85)
        bestSc  0.0
        bestKw  nil
        srcKind nil)
  (if (> (nth 0 mRes) bestSc)
    (setq bestSc (nth 0 mRes) bestKw (nth 1 mRes) srcKind "Mat")
  )
  (if (> (nth 0 rRes) bestSc)
    (setq bestSc (nth 0 rRes) bestKw (nth 1 rRes) srcKind "Block")
  )
  (if (> (nth 0 sRes) bestSc)
    (setq bestSc (nth 0 sRes) bestKw (nth 1 sRes) srcKind "Block")
  )
  (if (> (nth 0 lRes) bestSc)
    (setq bestSc (nth 0 lRes) bestKw (nth 1 lRes) srcKind "Layer")
  )
  (list bestSc bestKw srcKind)
)

;; _R2L:MatchRgbToRealisticDb - Hybrid adaptive matcher comparing rgbInt + render materials +
;; root/nested block and layer hints against Db_RealisticLayers.lsp ONLY.
;; Returns (list matchedSwatchNormRow effectiveScore colorDist matchTag)
(defun _R2L:MatchRgbToRealisticDb (rgbInt rootBlks subBlks layNames matNames /
                                   swatches hints comps lab hsv
                                   bestRow bestScore bestColorDist bestTag
                                   hintCache hRow hKey hPen hKws hEval
                                   sw swRow swLab swHsv swNameU hEntry pen
                                   cDist boost effScore confPct tag)
  (setq swatches (_R2L:GetRealisticSwatches)
        hints    (_R2L:GetRealisticHints)
        comps    (_R2L:RgbIntToComponents rgbInt)
        lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
        hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
        hintCache nil
        bestRow   nil
        bestScore 1e9
        bestColorDist 1e9
        bestTag   "[Auto: RGB]")

  ;; Pre-evaluate hint scores once per material family
  (foreach hRow hints
    (setq hKey  (strcase (nth 0 hRow))
          hPen  (float (nth 1 hRow))
          hKws  (nth 2 hRow)
          hEval (_R2L:ScoreMaterialHints hKws matNames rootBlks subBlks layNames)
          hintCache (cons (list hKey hPen (nth 0 hEval) (nth 1 hEval) (nth 2 hEval)) hintCache))
  )

  (foreach sw swatches
    (setq swRow   (nth 0 sw)
          swLab   (nth 1 sw)
          swHsv   (nth 2 sw)
          swNameU (nth 3 sw)
          cDist   (_R2L:PerceptualColorDist lab hsv swLab swHsv)
          hEntry  (assoc swNameU hintCache)
          pen     (if hEntry (nth 1 hEntry) 3.0)
          boost   (if (and hEntry (> (nth 2 hEntry) 0.0))
                    (if (and (< (nth 3 lab) 5.0) (> (nth 0 lab) 92.0))
                      ;; Uncolored default white (e.g. ACI 7): let explicit material block name guide it strongly
                      (min 85.0 (* 0.65 (nth 2 hEntry)))
                      ;; Colored entity: break material ties cleanly without overriding incompatible colors in multi-material assemblies
                      (min 30.0 (* 0.25 (nth 2 hEntry)))
                    )
                    0.0))
    ;; Exact existing R-MAT-* layer name lock-in (prevents ACI Db_Layers layers from drifting by color)
    (if (vl-some '(lambda (ln) (wcmatch (strcase ln) (strcat swNameU "*"))) layNames)
      (setq boost (max boost 90.0))
    )
    ;; When block/layer explicitly names the material, remove niche tie-break penalty and apply boost
    (setq effScore (if (> boost 0.0) (- cDist boost) (+ cDist pen)))
    (if (< effScore bestScore)
      (progn
        (setq bestScore     effScore
              bestColorDist cDist
              bestRow       swRow)
        (if (> boost 0.0)
          (setq bestTag
            (if (and hEntry (> (nth 2 hEntry) 0.0))
              (strcat "[Auto: " (nth 4 hEntry) " '" (nth 3 hEntry) "' + RGB]")
              (strcat "[Auto: Layer '" swNameU "' + RGB]")))
          (progn
            (setq confPct (min 99 (max 15 (fix (- 100.0 (* 1.1 cDist)))))
                  bestTag (strcat "[Auto: RGB ~" (itoa confPct) "%]"))
          )
        )
      )
    )
  )
  (list bestRow bestScore bestColorDist bestTag)
)

;; _R2L:AllocateAdaptiveLayerName - Returns exact Db_Layers.lsp baseName if unused,
;; else baseName-02, baseName-03, ... (guaranteed unique against usedNamesU).
(defun _R2L:AllocateAdaptiveLayerName (baseName usedNamesU / baseU idx cand)
  (setq baseU (strcase baseName))
  (if (not (member baseU usedNamesU))
    baseName
    (progn
      (setq idx 2 cand nil)
      (while (null cand)
        (setq cand (strcat baseName "-" (if (< idx 10) (strcat "0" (itoa idx)) (itoa idx))))
        (if (member (strcase cand) usedNamesU)
          (setq cand nil idx (1+ idx))
        )
      )
      cand
    )
  )
)

;; _R2L:EscapeLispString - Escapes backslashes and quotes for clean LISP row text output
(defun _R2L:EscapeLispString (s / i len ch out)
  (if (not (and s (= (type s) 'STR)))
    ""
    (progn
      (setq i 1 len (strlen s) out "")
      (while (<= i len)
        (setq ch (substr s i 1))
        (cond
          ((= ch "\\") (setq out (strcat out "\\\\")))
          ((= ch "\"") (setq out (strcat out "\\\"")))
          (T           (setq out (strcat out ch)))
        )
        (setq i (1+ i))
      )
      out
    )
  )
)

;; _R2L:RowToLispLine - Formats a normalized 13-element row spec into a clean 12-col LISP row
(defun _R2L:RowToLispLine (row / lName lAci rgbStr lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc)
  (setq lName   (nth 0 row)
        lAci    (nth 1 row)
        rgbStr  (nth 2 row)
        lType   (nth 4 row)
        lWt     (nth 5 row)
        lPlot   (nth 6 row)
        lHatch  (nth 7 row)
        lHScale (nth 8 row)
        lHRot   (nth 9 row)
        lTrans  (nth 10 row)
        lLocked (nth 11 row)
        lDesc   (if (nth 12 row) (nth 12 row) ""))
  (strcat "  ("
          (_R2L:PadRight (strcat "\"" (_R2L:EscapeLispString lName) "\"") 24) " "
          (_R2L:PadRight (itoa lAci) 3) " "
          (_R2L:PadRight (strcat "\"" rgbStr "\"") 14) " "
          (_R2L:PadRight (strcat "\"" (_R2L:EscapeLispString lType) "\"") 13) " "
          (_R2L:PadRight (itoa lWt) 3) " "
          (_R2L:PadRight (if lPlot "T" "nil") 4) " "
          (_R2L:PadRight (strcat "\"" (_R2L:EscapeLispString lHatch) "\"") 11) " "
          (_R2L:PadRight (_R2L:FormatNumCompact lHScale 2) 4) " "
          (_R2L:PadRight (_R2L:FormatNumCompact lHRot 1) 4) " "
          (_R2L:PadRight (itoa lTrans) 3) " "
          (_R2L:PadRight (if lLocked "T" "nil") 4) " "
          "\"" (_R2L:EscapeLispString lDesc) "\")")
)

;; _R2L:AppendRowsToRawText - Appends generated rows cleanly to rawText under
;; ";; Auto-Matched Realistic Materials", preserving all existing lines & settings.
(defun _R2L:AppendRowsToRawText (rawText genRows / baseTrim hasHdr outLines r)
  (if (null genRows)
    (if rawText rawText "")
    (progn
      (setq baseTrim (vl-string-right-trim " \t\r\n" (if (and rawText (= (type rawText) 'STR)) rawText ""))
            hasHdr   (and (> (strlen baseTrim) 0)
                          (vl-string-search "AUTO-MATCHED REALISTIC MATERIALS" (strcase baseTrim)))
            outLines nil)
      (if (not hasHdr)
        (setq outLines (cons ";; Auto-Matched Realistic Materials" outLines))
      )
      (foreach r genRows
        (setq outLines (cons (_R2L:RowToLispLine r) outLines))
      )
      (setq outLines (reverse outLines))
      (if (> (strlen baseTrim) 0)
        (strcat baseTrim "\n\n" (_R2L:JoinStrings "\n" outLines))
        (_R2L:JoinStrings "\n" outLines)
      )
    )
  )
)

;; _R2L:AppendRowsToEntries - Appends generated rows to an existing parsed entries list
;; under a single "Auto-Matched Realistic Materials" heading.
(defun _R2L:AppendRowsToEntries (entries genRows / hasHdr res r)
  (if (null genRows)
    entries
    (progn
      (setq hasHdr nil)
      (foreach item entries
        (if (and (eq (car item) 'HEADING)
                 (= (strcase (cdr item)) "AUTO-MATCHED REALISTIC MATERIALS"))
          (setq hasHdr T)
        )
      )
      (setq res (if entries entries nil))
      (if (not hasHdr)
        (setq res (append res (list (cons 'HEADING "Auto-Matched Realistic Materials"))))
      )
      (foreach r genRows
        (setq res (append res (list (cons 'ROW r))))
      )
      res
    )
  )
)

;; _R2L:AddUniqueStr - Prepends s to lst (case-insensitive dedup, skips generic names)
(defun _R2L:AddUniqueHintStr (s lst / tr u)
  (if (and s (= (type s) 'STR) (> (strlen (setq tr (vl-string-trim " \t" s))) 0))
    (progn
      (setq u (strcase tr))
      (if (or (= u "0") (= u "DEFPOINTS") (wcmatch u "`*U*,`*D*,`*X*,A2D_V_*,A2D-*")
              (vl-some '(lambda (x) (= (strcase x) u)) lst))
        lst
        (cons tr lst)
      )
    )
    lst
  )
)

;; _R2L:BaseMaterialKey - Strips trailing numeric collision suffix (-02, -03, -12, ...)
;; so R-MAT-WOOD-SOLID-02 and R-MAT-WOOD-SOLID share the same base material family.
(defun _R2L:BaseMaterialKey (layName / s len i dashPos suffix allDigits j ch)
  (setq s (vl-string-trim " \t" (if (and layName (= (type layName) 'STR)) layName "")))
  (setq len (strlen s) dashPos nil i len)
  (while (and (> i 1) (null dashPos))
    (if (= (substr s i 1) "-")
      (setq dashPos i)
    )
    (setq i (1- i))
  )
  (if (and dashPos (> dashPos 1) (>= (- len dashPos) 2))
    (progn
      (setq suffix    (substr s (1+ dashPos))
            allDigits T
            j         1)
      (while (and allDigits (<= j (strlen suffix)))
        (setq ch (ascii (substr suffix j 1)))
        (if (or (< ch 48) (> ch 57)) (setq allDigits nil))
        (setq j (1+ j))
      )
      (if allDigits (substr s 1 (1- dashPos)) s)
    )
    s
  )
)

;; _R2L:PrecomputeLookupLabs - Builds precomputed CIE Lab/HSV table for fast fuzzy lookup:
;;   (list (list rgbInt row lab hsv) ...)
(defun _R2L:PrecomputeLookupLabs (uniqueRows / out r rgbInt comps lab hsv)
  (setq out nil)
  (foreach r uniqueRows
    (setq rgbInt (nth 3 r)
          comps  (_R2L:RgbIntToComponents rgbInt)
          lab    (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
          hsv    (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
          out    (cons (list rgbInt r lab hsv) out))
  )
  (reverse out)
)

;; _R2L:LookupRowWithTolerance - Fast exact RGB match first, then perceptual CIE Lab snap
;; within rgbTol (0 = exact only). Returns matched normalized row spec or nil.
(defun _R2L:LookupRowWithTolerance (origRgb exactLookup labLookup rgbTol /
                                    hit comps lab hsv bestRow bestDist entry d)
  (if (null origRgb)
    nil
    (if (setq hit (assoc origRgb exactLookup))
      (cdr hit)
      (if (and (numberp rgbTol) (> rgbTol 0) labLookup)
        (progn
          (setq comps    (_R2L:RgbIntToComponents origRgb)
                lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
                bestRow  nil
                bestDist (+ (float rgbTol) 1e-6))
          (foreach entry labLookup
            (setq d (_R2L:PerceptualColorDist lab hsv (nth 2 entry) (nth 3 entry)))
            (if (< d bestDist)
              (setq bestDist d bestRow (nth 1 entry))
            )
          )
          bestRow
        )
        nil
      )
    )
  )
)

;; _R2L:StripMergedSuffix - Removes any prior "(+N merged)" tag from a description string
(defun _R2L:StripMergedSuffix (desc / pos)
  (if (and desc (= (type desc) 'STR))
    (progn
      (setq pos (vl-string-search " (+" desc))
      (if (and pos (vl-string-search " merged)" desc pos))
        (vl-string-right-trim " \t" (substr desc 1 pos))
        desc
      )
    )
    ""
  )
)

;; _R2L:MergeEntriesByTolerance - Material-safe perceptual RGB merger for R2L/A2S-R2L/A2B.
;; Merges closest RGB rows ONLY within the same base material family (_R2L:BaseMaterialKey)
;; when CIE Lab perceptual distance <= rgbTol, re-numbers surviving collision suffixes cleanly
;; (-02, -03, ...), and drops emptied category headings.
;; Returns (list mergedEntries mergedCount)
(defun _R2L:MergeEntriesByTolerance (entries rgbTol /
                                     tolF familyClusters keptOrder mergedCount nextRepId repId
                                     item row lName baseName baseKey rgbInt comps lab hsv
                                     famHit reps bestIdx bestDist idx rep d
                                     updatedReps newRep
                                     usedNamesU finalEntries outItems
                                     repRow mCnt newName baseDesc newDesc newRow
                                     pendingHdr)
  (if (or (null entries) (null rgbTol) (not (numberp rgbTol)) (<= rgbTol 0))
    (list entries 0)
    (progn
      (setq tolF           (float rgbTol)
            familyClusters nil   ;; alist: (baseKey . ((repId row lab hsv mergedCnt baseName) ...))
            keptOrder      nil   ;; ordered stream of ('HEADING . str) or ('REP . (baseKey . repId))
            mergedCount    0
            nextRepId      0)

      ;; Pass 1: greedy representative clustering within each base material family
      (foreach item entries
        (if (eq (car item) 'HEADING)
          (setq keptOrder (cons item keptOrder))
          (progn
            (setq row      (if (eq (car item) 'ROW) (cdr item) item)
                  lName    (nth 0 row)
                  baseName (_R2L:BaseMaterialKey lName)
                  baseKey  (strcase baseName)
                  rgbInt   (nth 3 row)
                  comps    (_R2L:RgbIntToComponents rgbInt)
                  lab      (_R2L:RgbToLab (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  hsv      (_R2L:RgbToHsv (nth 0 comps) (nth 1 comps) (nth 2 comps))
                  famHit   (assoc baseKey familyClusters)
                  reps     (if famHit (cdr famHit) nil)
                  bestIdx  nil
                  bestDist (+ tolF 1e-6)
                  idx      0)
            (foreach rep reps
              (setq d (_R2L:PerceptualColorDist lab hsv (nth 2 rep) (nth 3 rep)))
              (if (< d bestDist)
                (setq bestDist d bestIdx idx)
              )
              (setq idx (1+ idx))
            )
            (if bestIdx
              (progn
                ;; Absorb into closest representative in this material family
                (setq mergedCount (1+ mergedCount)
                      idx         0
                      updatedReps nil)
                (foreach rep reps
                  (if (= idx bestIdx)
                    (setq updatedReps
                      (cons (list (nth 0 rep) (nth 1 rep) (nth 2 rep) (nth 3 rep)
                                  (1+ (nth 4 rep)) (nth 5 rep))
                            updatedReps))
                    (setq updatedReps (cons rep updatedReps))
                  )
                  (setq idx (1+ idx))
                )
                (setq familyClusters
                  (subst (cons baseKey (reverse updatedReps)) famHit familyClusters))
              )
              (progn
                ;; Start a new representative cluster in this material family
                (setq nextRepId (1+ nextRepId)
                      newRep    (list nextRepId row lab hsv 0 baseName))
                (if famHit
                  (setq familyClusters
                    (subst (cons baseKey (append reps (list newRep))) famHit familyClusters))
                  (setq familyClusters
                    (cons (cons baseKey (list newRep)) familyClusters))
                )
                (setq keptOrder (cons (cons 'REP (cons baseKey nextRepId)) keptOrder))
              )
            )
          )
        )
      )

      ;; Pass 2: rebuild entries with clean sequential re-numbering & "(+N merged)" tags
      (setq keptOrder  (reverse keptOrder)
            usedNamesU nil
            outItems   nil)
      (foreach item keptOrder
        (if (eq (car item) 'HEADING)
          (setq outItems (cons item outItems))
          (progn
            (setq baseKey (car (cdr item))
                  repId   (cdr (cdr item))
                  famHit  (assoc baseKey familyClusters)
                  rep     (if famHit (assoc repId (cdr famHit)) nil))
            (if rep
              (progn
                (setq repRow   (nth 1 rep)
                      mCnt     (nth 4 rep)
                      baseName (nth 5 rep)
                      newName  (if (= (strcase (nth 0 repRow)) (strcase baseName))
                                 (if (not (member (strcase baseName) usedNamesU))
                                   baseName
                                   (_R2L:AllocateAdaptiveLayerName baseName usedNamesU))
                                 (_R2L:AllocateAdaptiveLayerName baseName usedNamesU))
                      usedNamesU (cons (strcase newName) usedNamesU)
                      baseDesc (_R2L:StripMergedSuffix (nth 12 repRow))
                      newDesc  (if (> mCnt 0)
                                 (strcat baseDesc (if (> (strlen baseDesc) 0) " " "")
                                         "(+" (itoa mCnt) " merged)")
                                 baseDesc)
                      newRow   (list newName
                                     (nth 1 repRow) (nth 2 repRow) (nth 3 repRow)
                                     (nth 4 repRow) (nth 5 repRow) (nth 6 repRow)
                                     (nth 7 repRow) (nth 8 repRow) (nth 9 repRow)
                                     (nth 10 repRow) (nth 11 repRow) newDesc)
                      outItems (cons (cons 'ROW newRow) outItems))
              )
            )
          )
        )
      )
      (setq outItems (reverse outItems))

      ;; Pass 3: drop any heading that has no rows immediately following it
      (setq finalEntries nil pendingHdr nil)
      (foreach item outItems
        (if (eq (car item) 'HEADING)
          (setq pendingHdr item)
          (progn
            (if pendingHdr
              (setq finalEntries (cons pendingHdr finalEntries)
                    pendingHdr   nil)
            )
            (setq finalEntries (cons item finalEntries))
          )
        )
      )
      (list (reverse finalEntries) mergedCount)
    )
  )
)

;; _R2L:EntriesToRawText - Serializes ordered entries (headings + rows) into clean LISP text
(defun _R2L:EntriesToRawText (entries / lines prevKind item)
  (setq lines nil prevKind nil)
  (foreach item entries
    (if (eq (car item) 'HEADING)
      (progn
        (if (eq prevKind 'ROW) (setq lines (cons "" lines)))
        (setq lines    (cons (strcat ";; " (cdr item)) lines)
              prevKind 'HEADING)
      )
      (setq lines    (cons (_R2L:RowToLispLine (if (eq (car item) 'ROW) (cdr item) item)) lines)
            prevKind 'ROW)
    )
  )
  (_R2L:JoinStrings "\n" (reverse lines))
)

;; _R2L:Collect3DHintMap - Lightweight read-only walk of 3D assembly entities returning:
;;   ((rgbInt . (list rootBlks subBlks layNames matNames)) ...)
;; Handles reused sub-blocks with distinct parent ByBlock / Layer-"0" colors + Render Materials!
(defun _R2L:Collect3DHintMap (doc entList / layCache matLayCache visited hintMap
                                            _RecordHint _WalkEnt _WalkBlk item en)
  (setq layCache nil matLayCache nil visited nil hintMap nil)

  (defun _RecordHint (rgbInt rootBlk subBlks layName matName / hit prev rL sL lL mL)
    (if (and rgbInt (numberp rgbInt))
      (progn
        (setq hit (assoc rgbInt hintMap))
        (if hit
          (progn
            (setq prev (cdr hit)
                  rL   (if rootBlk (_R2L:AddUniqueHintStr rootBlk (nth 0 prev)) (nth 0 prev))
                  sL   (nth 1 prev)
                  lL   (_R2L:AddUniqueHintStr layName (nth 2 prev))
                  mL   (if matName (_R2L:AddUniqueHintStr matName (nth 3 prev)) (nth 3 prev)))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq hintMap (subst (cons rgbInt (list rL sL lL mL)) hit hintMap))
          )
          (progn
            (setq rL (if rootBlk (_R2L:AddUniqueHintStr rootBlk nil) nil)
                  sL nil
                  lL (_R2L:AddUniqueHintStr layName nil)
                  mL (if matName (_R2L:AddUniqueHintStr matName nil) nil))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq hintMap (cons (cons rgbInt (list rL sL lL mL)) hintMap))
          )
        )
      )
    )
  )

  (defun _WalkEnt (e rootBlk subBlks parentCol parentLayCol parentMat blkStack /
                   ed tp layName bNm vObj effNm useNm insColRes insCol insLayRes insLay
                   matRes entMat effMat colRes colSpec)
    (if (and e (= (type e) 'ENAME) (setq ed (entget e)))
      (progn
        (setq tp      (cdr (assoc 0 ed))
              layName (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
        (cond
          ((= tp "INSERT")
           (setq insColRes   (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                 insCol      (nth 0 insColRes)
                 layCache    (nth 1 insColRes)
                 insLayRes   (_R2L:GetLayerEffectiveColor doc layName layCache)
                 insLay      (nth 0 insLayRes)
                 layCache    (nth 1 insLayRes)
                 matRes      (_R2L:GetEntityMaterialHint e layName matLayCache)
                 entMat      (nth 0 matRes)
                 matLayCache (nth 1 matRes)
                 effMat      (if entMat entMat parentMat)
                 bNm         (cdr (assoc 2 ed))
                 effNm       nil
                 vObj        (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
           (if (and vObj (not (vl-catch-all-error-p vObj))
                    (vlax-property-available-p vObj 'EffectiveName))
             (progn
               (setq effNm (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
               (if (vl-catch-all-error-p effNm) (setq effNm nil))
             )
           )
           (setq useNm (if (and effNm (> (strlen effNm) 0)) effNm bNm))
           (if useNm
             (_WalkBlk useNm
                       (if rootBlk rootBlk useNm)
                       (if rootBlk (cons useNm subBlks) subBlks)
                       insCol
                       (if (= (strcase layName) "0") parentLayCol insLay)
                       effMat
                       blkStack)
           )
           (if (and bNm useNm (/= (strcase bNm) (strcase useNm)))
             (_WalkBlk bNm
                       (if rootBlk rootBlk useNm)
                       (if rootBlk (cons bNm subBlks) subBlks)
                       insCol
                       (if (= (strcase layName) "0") parentLayCol insLay)
                       effMat
                       blkStack)
           ))
          ((and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB")))
                (not (_R2L:IsIgnoredDraftingLayerP layName T)))
           (setq colRes      (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                 colSpec     (nth 0 colRes)
                 layCache    (nth 1 colRes)
                 matRes      (_R2L:GetEntityMaterialHint e layName matLayCache)
                 entMat      (nth 0 matRes)
                 matLayCache (nth 1 matRes)
                 effMat      (if entMat entMat parentMat))
           (if (and colSpec (nth 1 colSpec))
             (_RecordHint (nth 1 colSpec) rootBlk subBlks layName effMat)
           ))
        )
      )
    )
  )

  (defun _WalkBlk (bName rootBlk subBlks parentCol parentLayCol parentMat blkStack /
                   bU key bEnt subEnt)
    (if (and bName (= (type bName) 'STR) (> (strlen bName) 0))
      (progn
        (setq bU (strcase bName))
        (if (not (member bU blkStack))
          (progn
            (setq key (strcat bU "|" (strcase (if rootBlk rootBlk "")) "|"
                              (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-") "|"
                              (if (and parentLayCol (nth 1 parentLayCol)) (itoa (nth 1 parentLayCol)) "-") "|"
                              (strcase (if parentMat parentMat ""))))
            (if (not (member key visited))
              (progn
                (setq visited (cons key visited)
                      bEnt    (tblobjname "BLOCK" bName))
                (if bEnt
                  (progn
                    (setq subEnt (entnext bEnt))
                    (while subEnt
                      (_WalkEnt subEnt rootBlk subBlks parentCol parentLayCol parentMat (cons bU blkStack))
                      (setq subEnt (entnext subEnt))
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (foreach item entList
    (cond
      ((= (type item) 'ENAME)
       (_WalkEnt item nil nil nil nil nil nil))
      ((and (= (type item) 'VLA-OBJECT) (not (vl-catch-all-error-p item)))
       (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list item)))
       (if (and en (not (vl-catch-all-error-p en)))
         (_WalkEnt en nil nil nil nil nil nil)
       ))
    )
  )
  hintMap
)

;; _R2L:ScanEntitiesForMissingRgbs - Scans selection set OR list of ENAMEs/VLA-OBJECTs
;; for ANY effective RGB (including ByBlock, ByLayer TrueColor, ColorBook, and ACI->RGB)
;; not yet matched by existingLookup (optionally within rgbTol), adaptively matches each
;; against Db_RealisticLayers.lsp using CIE Lab/HSV + Render Material + root/nested block
;; & layer name hints, safely stamps ACI solids/INSERTs with their resolved TrueColor RGB,
;; and returns: (list generatedRows aciStampedCount scannedCount)
(defun _R2L:ScanEntitiesForMissingRgbs (doc entsOrSS existingLookup existingNamesU
                                        includeBlocksP stampAciSolidsP skipA2dViewsP extraHintMap /
                                        blocks layCache matLayCache visited unmappedMap aciStampQueue
                                        scannedCount aciStampedCount entList idx item en
                                        usedNamesU candidates generatedRows rec rgbInt
                                        rBlks sBlks lNms mNms exH matchRes swRow tag baseName
                                        allocName newDesc rgbStr newRow
                                        stampLocked qPair qEnt qRgb qEd qLay qObj
                                        _RecordUnmapped _WalkEnt _WalkBlk)
  (setq blocks          (if (and doc (not (vl-catch-all-error-p doc)))
                          (vl-catch-all-apply 'vla-get-Blocks (list doc)))
        layCache        nil
        matLayCache     nil
        visited         nil
        unmappedMap     nil
        aciStampQueue   nil
        scannedCount    0
        aciStampedCount 0
        entList         nil)

  ;; Normalize selection set or list into entList of ENAMEs
  (cond
    ((= (type entsOrSS) 'PICKSET)
     (setq idx 0)
     (while (< idx (sslength entsOrSS))
       (setq entList (cons (ssname entsOrSS idx) entList)
             idx     (1+ idx))
     )
     (setq entList (reverse entList)))
    ((listp entsOrSS)
     (foreach item entsOrSS
       (cond
         ((= (type item) 'ENAME)
          (setq entList (cons item entList)))
         ((and (= (type item) 'VLA-OBJECT) (not (vl-catch-all-error-p item)))
          (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list item)))
          (if (and en (not (vl-catch-all-error-p en)))
            (setq entList (cons en entList))
          ))
       )
     )
     (setq entList (reverse entList)))
  )

  (defun _RecordUnmapped (rgbInt rootBlk subBlks layName matName / hit prev cnt rL sL lL mL)
    (if (and rgbInt (numberp rgbInt) (not (assoc rgbInt existingLookup)))
      (progn
        (setq hit (assoc rgbInt unmappedMap))
        (if hit
          (progn
            (setq prev (cdr hit)
                  cnt  (1+ (nth 0 prev))
                  rL   (if rootBlk (_R2L:AddUniqueHintStr rootBlk (nth 1 prev)) (nth 1 prev))
                  sL   (nth 2 prev)
                  lL   (_R2L:AddUniqueHintStr layName (nth 3 prev))
                  mL   (if matName (_R2L:AddUniqueHintStr matName (nth 4 prev)) (nth 4 prev)))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq unmappedMap (subst (cons rgbInt (list cnt rL sL lL mL)) hit unmappedMap))
          )
          (progn
            (setq rL (if rootBlk (_R2L:AddUniqueHintStr rootBlk nil) nil)
                  sL nil
                  lL (_R2L:AddUniqueHintStr layName nil)
                  mL (if matName (_R2L:AddUniqueHintStr matName nil) nil))
            (foreach sb subBlks (setq sL (_R2L:AddUniqueHintStr sb sL)))
            (setq unmappedMap (cons (cons rgbInt (list 1 rL sL lL mL)) unmappedMap))
          )
        )
      )
    )
  )

  (defun _WalkEnt (e rootBlk subBlks parentCol parentLayCol parentMat parentInsEnt
                   inEditableBlkP blkStack /
                   ed tp layName bNm vObj effNm useNm insColRes insCol insLayRes insLay
                   matRes entMat effMat colRes colSpec colKind rgbInt inheritedP stampTarget)
    (if (and e (= (type e) 'ENAME) (setq ed (entget e)))
      (progn
        (setq tp      (cdr (assoc 0 ed))
              layName (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0"))
        (cond
          ((= tp "INSERT")
           (if includeBlocksP
             (progn
               (setq insColRes   (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                     insCol      (nth 0 insColRes)
                     layCache    (nth 1 insColRes)
                     insLayRes   (_R2L:GetLayerEffectiveColor doc layName layCache)
                     insLay      (nth 0 insLayRes)
                     layCache    (nth 1 insLayRes)
                     matRes      (_R2L:GetEntityMaterialHint e layName matLayCache)
                     entMat      (nth 0 matRes)
                     matLayCache (nth 1 matRes)
                     effMat      (if entMat entMat parentMat)
                     bNm         (cdr (assoc 2 ed))
                     effNm       nil
                     vObj        (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
               (if (and vObj (not (vl-catch-all-error-p vObj))
                        (vlax-property-available-p vObj 'EffectiveName))
                 (progn
                   (setq effNm (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                   (if (vl-catch-all-error-p effNm) (setq effNm nil))
                 )
               )
               (setq useNm (if (and effNm (> (strlen effNm) 0)) effNm bNm))
               (if useNm
                 (_WalkBlk useNm
                           (if rootBlk rootBlk useNm)
                           (if rootBlk (cons useNm subBlks) subBlks)
                           insCol
                           (if (= (strcase layName) "0") parentLayCol insLay)
                           effMat
                           e
                           blkStack)
               )
               (if (and bNm useNm (/= (strcase bNm) (strcase useNm)))
                 (_WalkBlk bNm
                           (if rootBlk rootBlk useNm)
                           (if rootBlk (cons bNm subBlks) subBlks)
                           insCol
                           (if (= (strcase layName) "0") parentLayCol insLay)
                           effMat
                           e
                           blkStack)
               )
             )
           ))
          ((and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB")))
                (not (and (= tp "HATCH") (_R2L:GetGenHatchXData e)))
                (not (_R2L:IsIgnoredDraftingLayerP layName skipA2dViewsP)))
           (setq scannedCount (1+ scannedCount)
                 colRes       (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                 colSpec      (nth 0 colRes)
                 layCache     (nth 1 colRes)
                 matRes       (_R2L:GetEntityMaterialHint e layName matLayCache)
                 entMat       (nth 0 matRes)
                 matLayCache  (nth 1 matRes)
                 effMat       (if entMat entMat parentMat))
           (if colSpec
             (progn
               (setq colKind    (nth 0 colSpec)
                     rgbInt     (nth 1 colSpec)
                     inheritedP (nth 3 colSpec))
               (if (and stampAciSolidsP (eq colKind 'ACI) rgbInt)
                 (progn
                   ;; If inherited via ByBlock / Layer-0 from a parent INSERT, stamp the parent INSERT
                   ;; so shared block definitions keep their multi-instance color independence!
                   (setq stampTarget (if (and inheritedP parentInsEnt) parentInsEnt (if inEditableBlkP e nil)))
                   (if (and stampTarget (not (assoc stampTarget aciStampQueue)))
                     (setq aciStampQueue (cons (cons stampTarget rgbInt) aciStampQueue))
                   )
                 )
               )
               (_RecordUnmapped rgbInt rootBlk subBlks layName effMat)
             )
           ))
        )
      )
    )
  )

  (defun _WalkBlk (bName rootBlk subBlks parentCol parentLayCol parentMat parentInsEnt blkStack /
                   bU key blkDef bEnt subEnt editableP)
    (if (and bName (= (type bName) 'STR) (> (strlen bName) 0))
      (progn
        (setq bU (strcase bName))
        (if (not (member bU blkStack))
          (progn
            (setq key (strcat bU "|" (strcase (if rootBlk rootBlk "")) "|"
                              (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-") "|"
                              (if (and parentLayCol (nth 1 parentLayCol)) (itoa (nth 1 parentLayCol)) "-") "|"
                              (strcase (if parentMat parentMat ""))))
            (if (not (member key visited))
              (progn
                (setq visited   (cons key visited)
                      blkDef    (if (and blocks (not (vl-catch-all-error-p blocks)))
                                  (vl-catch-all-apply 'vla-Item (list blocks bName)))
                      editableP (_R2L:IsEditableBlockDefP blkDef)
                      bEnt      (tblobjname "BLOCK" bName))
                (if bEnt
                  (progn
                    (setq subEnt (entnext bEnt))
                    (while subEnt
                      (_WalkEnt subEnt rootBlk subBlks parentCol parentLayCol parentMat
                                parentInsEnt editableP (cons bU blkStack))
                      (setq subEnt (entnext subEnt))
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )

  (foreach en entList
    (_WalkEnt en nil nil nil nil nil nil T nil)
  )

  ;; Stamp ACI entities/solids (or parent INSERTs for ByBlock) with their resolved AutoCAD TrueColor RGB
  (if (and stampAciSolidsP aciStampQueue doc (not (vl-catch-all-error-p doc)))
    (progn
      (setq stampLocked nil)
      (if (fboundp 'a2d:undo-start)
        (a2d:undo-start doc)
        (vl-catch-all-apply 'vla-StartUndoMark (list doc))
      )
      (foreach qPair (reverse aciStampQueue)
        (setq qEnt (car qPair)
              qRgb (cdr qPair)
              qEd  (if qEnt (entget qEnt) nil)
              qLay (if qEd (cdr (assoc 8 qEd)) nil))
        (if (and qEd (null (assoc 420 qEd)))
          (progn
            (if (and qLay (_R2L:EnsureLayerUnlocked doc qLay)
                     (not (member (strcase qLay) (mapcar 'strcase stampLocked))))
              (setq stampLocked (cons qLay stampLocked))
            )
            (setq qObj (vl-catch-all-apply 'vlax-ename->vla-object (list qEnt)))
            (if (and qObj (not (vl-catch-all-error-p qObj))
                     (_R2L:SetEntityColorRgb qObj qRgb))
              (setq aciStampedCount (1+ aciStampedCount))
            )
          )
        )
      )
      (if stampLocked
        (_R2L:SetLayersLocked doc stampLocked)
      )
      (if (fboundp 'a2d:undo-end)
        (a2d:undo-end doc)
        (vl-catch-all-apply 'vla-EndUndoMark (list doc))
      )
    )
  )

  ;; Match every unmapped RGB against Db_RealisticLayers.lsp
  (setq candidates nil)
  (foreach rec unmappedMap
    (setq rgbInt (car rec)
          rBlks  (nth 1 (cdr rec))
          sBlks  (nth 2 (cdr rec))
          lNms   (nth 3 (cdr rec))
          mNms   (nth 4 (cdr rec)))
    ;; Merge any 3D assembly source hints (used by A2B on flattened 2D views)
    (if (and extraHintMap (setq exH (assoc rgbInt extraHintMap)))
      (progn
        (foreach x (nth 0 (cdr exH)) (setq rBlks (_R2L:AddUniqueHintStr x rBlks)))
        (foreach x (nth 1 (cdr exH)) (setq sBlks (_R2L:AddUniqueHintStr x sBlks)))
        (foreach x (nth 2 (cdr exH)) (setq lNms  (_R2L:AddUniqueHintStr x lNms)))
        (foreach x (nth 3 (cdr exH)) (setq mNms  (_R2L:AddUniqueHintStr x mNms)))
      )
    )
    (setq matchRes (_R2L:MatchRgbToRealisticDb rgbInt rBlks sBlks lNms mNms)
          swRow    (nth 0 matchRes)
          tag      (nth 3 matchRes))
    (if swRow
      (setq candidates
        (cons (list (nth 0 swRow) rgbInt swRow tag (nth 0 (cdr rec))) candidates))
    )
  )

  ;; Sort deterministically by matched base Db_Layers name, then highest entity count, then RGB
  (setq candidates
    (vl-sort candidates
      '(lambda (a b)
         (cond
           ((/= (strcase (nth 0 a)) (strcase (nth 0 b)))
            (< (strcase (nth 0 a)) (strcase (nth 0 b))))
           ((/= (nth 4 a) (nth 4 b))
            (> (nth 4 a) (nth 4 b)))
           (T (< (nth 1 a) (nth 1 b)))))))

  ;; Allocate collision-free R-MAT-* / R-MAT-*-02 names and construct normalized 13-elem rows
  (setq usedNamesU    (mapcar 'strcase existingNamesU)
        generatedRows nil)
  (foreach rec candidates
    (setq baseName  (nth 0 rec)
          rgbInt    (nth 1 rec)
          swRow     (nth 2 rec)
          tag       (nth 3 rec)
          allocName (_R2L:AllocateAdaptiveLayerName baseName usedNamesU)
          usedNamesU (cons (strcase allocName) usedNamesU)
          rgbStr    (_R2L:RgbIntToString rgbInt)
          newDesc   (strcat (if (and (nth 12 swRow) (> (strlen (nth 12 swRow)) 0))
                              (strcat (nth 12 swRow) " ")
                              "")
                            tag)
          newRow    (list allocName
                          (nth 1 swRow)   ;; AutoCAD ACI from Db_RealisticLayers / Db_Layers
                          rgbStr          ;; Exact scanned entity RGB
                          rgbInt          ;; Exact 24-bit RGB integer
                          (nth 4 swRow)   ;; Linetype
                          (nth 5 swRow)   ;; Lineweight
                          (nth 6 swRow)   ;; Plot
                          (nth 7 swRow)   ;; Hatch pattern
                          (nth 8 swRow)   ;; Hatch scale
                          (nth 9 swRow)   ;; Hatch rotation
                          (nth 10 swRow)  ;; Transparency
                          (nth 11 swRow)  ;; Locked
                          newDesc))
    (setq generatedRows (cons newRow generatedRows))
  )

  (list (reverse generatedRows) aciStampedCount scannedCount)
)

;; _R2L:FilterRowsBeyondTol - Drops generated rows whose RGB is already snapped within rgbTol
;; of an existing table row (avoids creating duplicate rows when RGB_TOLERANCE > 0).
(defun _R2L:FilterRowsBeyondTol (genRows existingLookup existingRows rgbTol / labLookup out r)
  (if (or (null genRows) (null rgbTol) (<= rgbTol 0) (null existingRows))
    genRows
    (progn
      (setq labLookup (_R2L:PrecomputeLookupLabs existingRows)
            out       nil)
      (foreach r genRows
        (if (null (_R2L:LookupRowWithTolerance (nth 3 r) existingLookup labLookup rgbTol))
          (setq out (cons r out))
        )
      )
      (reverse out)
    )
  )
)

;; _R2L:RunAutoFillScan - Unified Auto-Fill helper supporting PICKSET, flat entity list, or
;; ('DUAL ents3d ents2d) (used by A2S-R2L so BOTH 3D source + existing 2D views are scanned!).
;; Returns (list genRows aciStampedCount scannedCount)
(defun _R2L:RunAutoFillScan (doc scanTarget existingLookup existingRows existingNamesU
                             includeBlocksP stampAciSolidsP isStageP rgbTol /
                             ents3d ents2d res1 gen1 aci1 cnt1
                             combLookup combNamesU hint3d res2 gen2 cnt2 allGen)
  (cond
    ((and (listp scanTarget) (eq (car scanTarget) 'DUAL))
     (setq ents3d (nth 1 scanTarget)
           ents2d (nth 2 scanTarget)
           res1   (if ents3d
                    (_R2L:ScanEntitiesForMissingRgbs
                      doc ents3d existingLookup existingNamesU T stampAciSolidsP T nil)
                    (list nil 0 0))
           gen1   (nth 0 res1)
           aci1   (nth 1 res1)
           cnt1   (nth 2 res1)
           allGen gen1)
     (if ents2d
       (progn
         (setq combLookup existingLookup
               combNamesU existingNamesU)
         (foreach r gen1
           (setq combLookup (cons (cons (nth 3 r) r) combLookup)
                 combNamesU (cons (strcase (nth 0 r)) combNamesU))
         )
         (setq hint3d (if ents3d (_R2L:Collect3DHintMap doc ents3d) nil)
               res2   (_R2L:ScanEntitiesForMissingRgbs
                        doc ents2d combLookup combNamesU T nil nil hint3d)
               gen2   (nth 0 res2)
               cnt2   (nth 2 res2))
         (if gen2
           (setq allGen (append allGen gen2))
         )
         (setq cnt1 (+ cnt1 cnt2))
       )
     )
     (if (and rgbTol (> rgbTol 0))
       (setq allGen (_R2L:FilterRowsBeyondTol allGen existingLookup existingRows rgbTol))
     )
     (list allGen aci1 cnt1))
    (T
     (setq res1   (_R2L:ScanEntitiesForMissingRgbs
                    doc scanTarget existingLookup existingNamesU
                    includeBlocksP stampAciSolidsP isStageP nil)
           allGen (nth 0 res1))
     (if (and rgbTol (> rgbTol 0))
       (setq allGen (_R2L:FilterRowsBeyondTol allGen existingLookup existingRows rgbTol))
     )
     (list allGen (nth 1 res1) (nth 2 res1)))
  )
)

(princ)
