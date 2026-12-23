;;; ==========================================================================
;;; Db_RealisticLayers.lsp - Realistic Material RGB Dictionary for R2L / A2S-R2L
;;; Layer: Database (Level 2 - Pure Data)
;;; ==========================================================================
;;; Purpose:
;;;   Mirrors the exact 12-column row pattern and AutoCAD ACI / Hatch /
;;;   Lineweight / Linetype / Transparency specifications of Db_Layers.lsp
;;;   for R-MAT-* material layers ONLY, paired with realistic 3D/render RGB
;;;   anchor swatches (multiple tones per material family) so R2L, A2S-R2L,
;;;   A2S, and A2B can adaptively classify imported realistic-colored models
;;;   and transform them into standardized Db_Layers.lsp layers.
;;;
;;; Format (identical to Db_Layers.lsp):
;;;   (Layer Name | Layer Color (ACI) | Realistic RGB | Linetype |
;;;    Lineweight (0.01 mm) | Plot (T/nil) | Hatch Pattern | Hatch Scale |
;;;    Hatch Rotation (deg) | Transparency (%) | Locked (T/nil) | Description)
;;; ==========================================================================

(setq *CadSetup-Realistic-Layers-Data* '(

  ;; ==========================================================================
  ;; WALLS, CEILINGS & FLOORS (Whites, Off-Whites, Plasters, Screeds)
  ;; ==========================================================================
  ("R-MAT-WALL"         104 "255,255,255" "CONTINUOUS"  25  T    "ANSI32"    2.0  0.0  0   nil  "Color 104 (Green): Architectural Walls - Pure white drywall, plaster, gypsum enclosures")
  ("R-MAT-WALL"         104 "246,245,242" "CONTINUOUS"  25  T    "ANSI32"    2.0  0.0  0   nil  "Color 104 (Green): Architectural Walls - Warm white gypsum partition, painted masonry")
  ("R-MAT-WALL"         104 "238,236,232" "CONTINUOUS"  25  T    "ANSI32"    2.0  0.0  0   nil  "Color 104 (Green): Architectural Walls - Off-white plaster wall, architectural enclosure")
  ("R-MAT-WALL"         104 "226,225,220" "CONTINUOUS"  25  T    "ANSI32"    2.0  0.0  0   nil  "Color 104 (Green): Architectural Walls - Light warm grey-white partition wall")

  ("R-MAT-CLNG"         141 "244,245,248" "HIDDEN2"     15  T    "NONE"      1.0  0.0  0   nil  "Color 141 (Sky Blue): Ceiling & Bulkhead - White gypsum false ceilings, soffits, bulkheads")
  ("R-MAT-CLNG"         141 "230,232,236" "HIDDEN2"     15  T    "NONE"      1.0  0.0  0   nil  "Color 141 (Sky Blue): Ceiling & Bulkhead - Light grey painted soffits, pelmet recesses")

  ("R-MAT-FLOR"         251 "158,154,148" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 251 (Charcoal): Floor & Plinth - Concrete screed, finished floor datum")
  ("R-MAT-FLOR"         251 "132,128,122" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 251 (Charcoal): Floor & Plinth - Warm stone floor tile, plinth base")

  ;; ==========================================================================
  ;; WOODS, VENEERS & LAMINATES (Walnut, Oak, Teak, Ash, MDF, Melamine)
  ;; ==========================================================================
  ("R-MAT-WOOD-SOLID"   30  "88,54,32"    "CONTINUOUS"  25  T    "ANSI38"    6.0  0.0  0   nil  "Color 30 (Orange): Solid Wood - Dark American walnut hardwood timber")
  ("R-MAT-WOOD-SOLID"   30  "124,74,40"   "CONTINUOUS"  25  T    "ANSI38"    6.0  0.0  0   nil  "Color 30 (Orange): Solid Wood - Rich walnut / teak solid timber framing")
  ("R-MAT-WOOD-SOLID"   30  "154,94,46"   "CONTINUOUS"  25  T    "ANSI38"    6.0  0.0  0   nil  "Color 30 (Orange): Solid Wood - Warm cherry / chestnut solid hardwood")
  ("R-MAT-WOOD-SOLID"   30  "174,126,72"  "CONTINUOUS"  25  T    "ANSI38"    6.0  0.0  0   nil  "Color 30 (Orange): Solid Wood - Natural oak solid timber & lippings")
  ("R-MAT-WOOD-SOLID"   30  "106,50,30"   "CONTINUOUS"  25  T    "ANSI38"    6.0  0.0  0   nil  "Color 30 (Orange): Solid Wood - Mahogany / reddish hardwood framing")
  ("R-MAT-WOOD-SOLID"   30  "68,42,26"    "CONTINUOUS"  25  T    "ANSI38"    6.0  0.0  0   nil  "Color 30 (Orange): Solid Wood - Espresso / dark smoked solid timber")

  ("R-MAT-WOOD-PANEL"   32  "168,124,78"  "CONTINUOUS"  25  T    "ANSI31"    5.0  0.0  0   nil  "Color 32 (Brown): Wood Panel - Raw MDF, tan chipboard substrate core")
  ("R-MAT-WOOD-PANEL"   32  "192,154,106" "CONTINUOUS"  25  T    "ANSI31"    5.0  0.0  0   nil  "Color 32 (Brown): Wood Panel - Natural birch plywood / light wood core")
  ("R-MAT-WOOD-PANEL"   32  "144,100,60"  "CONTINUOUS"  25  T    "ANSI31"    5.0  0.0  0   nil  "Color 32 (Brown): Wood Panel - Medium brown wood panel substrate")
  ("R-MAT-WOOD-PANEL"   32  "118,80,48"   "CONTINUOUS"  25  T    "ANSI31"    5.0  0.0  0   nil  "Color 32 (Brown): Wood Panel - Dark brown plywood / timber panel")

  ("R-MAT-WOOD-VENEER"  40  "186,144,96"  "CONTINUOUS"  15  T    "TRANS"     5.0  0.0  0   nil  "Color 40 (Light Brown): Wood Veneer - Natural white oak architectural veneer")
  ("R-MAT-WOOD-VENEER"  40  "158,116,74"  "CONTINUOUS"  15  T    "TRANS"     5.0  0.0  0   nil  "Color 40 (Light Brown): Wood Veneer - Warm stained oak veneer")
  ("R-MAT-WOOD-VENEER"  40  "210,180,136" "CONTINUOUS"  15  T    "TRANS"     5.0  0.0  0   nil  "Color 40 (Light Brown): Wood Veneer - Bleached / pale ash veneer")
  ("R-MAT-WOOD-VENEER"  40  "114,78,50"   "CONTINUOUS"  15  T    "TRANS"     5.0  0.0  0   nil  "Color 40 (Light Brown): Wood Veneer - Smoked oak / walnut veneer")

  ("R-MAT-LAMI-MELM"    42  "218,205,184" "CONTINUOUS"  18  T    "ANSI31"    3.0  0.0  0   nil  "Color 42 (Ochre): Laminate / Melamine - Cashmere / warm beige HPL & MFC board")
  ("R-MAT-LAMI-MELM"    42  "196,178,150" "CONTINUOUS"  18  T    "ANSI31"    3.0  0.0  0   nil  "Color 42 (Ochre): Laminate / Melamine - Light sand / taupe melamine carcass")
  ("R-MAT-LAMI-MELM"    42  "174,156,128" "CONTINUOUS"  18  T    "ANSI31"    3.0  0.0  0   nil  "Color 42 (Ochre): Laminate / Melamine - Warm greige HPL laminate")
  ("R-MAT-LAMI-MELM"    42  "204,198,188" "CONTINUOUS"  18  T    "ANSI31"    3.0  0.0  0   nil  "Color 42 (Ochre): Laminate / Melamine - Light warm grey MFC board")

  ;; ==========================================================================
  ;; METALS & HARDWARE (Black Steel, Grey/Silver Steel, Brass, Bronze, Fittings)
  ;; ==========================================================================
  ("R-MAT-METAL"        90  "24,24,26"    "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Matte black powder-coated steel frame")
  ("R-MAT-METAL"        90  "56,58,62"    "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Anthracite / dark charcoal metal")
  ("R-MAT-METAL"        90  "76,80,86"    "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Dark grey powder-coated steel")
  ("R-MAT-METAL"        90  "96,100,106"  "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Dark gunmetal steel structure")
  ("R-MAT-METAL"        90  "140,145,152" "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Brushed stainless steel frame")
  ("R-MAT-METAL"        90  "182,186,192" "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Anodized silver aluminum profile")
  ("R-MAT-METAL"        90  "202,172,96"  "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Brushed brass / satin gold metal trim")
  ("R-MAT-METAL"        90  "132,102,72"  "CONTINUOUS"  25  T    "ANSI34"    3.0  0.0  0   nil  "Color 90 (Light Green): Metal Structure - Antique bronze / aged brass trim")

  ("R-MAT-FITTINGS"     252 "152,156,160" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 252 (Pale Gray): Hardware Fittings - Nickel-plated hinges, brackets, connectors")
  ("R-MAT-FITTINGS"     252 "124,128,134" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 252 (Pale Gray): Hardware Fittings - Zinc-plated steel hardware brackets")

  ("R-MAT-HANDLES"      210 "186,154,104" "CONTINUOUS"  25  T    "NONE"      1.0  0.0  0   nil  "Color 210 (Magenta/Violet): Hardware Handles - Brushed champagne / brass edge pulls")
  ("R-MAT-HANDLES"      210 "168,120,92"  "CONTINUOUS"  25  T    "NONE"      1.0  0.0  0   nil  "Color 210 (Magenta/Violet): Hardware Handles - Rose-gold / copper handles & knobs")

  ("R-MAT-RUNNERS"      252 "112,116,122" "CONTINUOUS"  25  T    "NONE"      1.0  0.0  0   nil  "Color 252 (Pale Gray): Hardware Runners - Galvanized drawer slides, sliding tracks")

  ("R-MAT-LOCKS"        212 "165,168,174" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 212 (Magenta): Locks & Security - Chrome cylinder locks, cam locks")

  ("R-MAT-SEAL-GASK"    253 "16,16,18"    "CONTINUOUS"  13  T    "HONEY"     3.0  0.0  0   nil  "Color 253 (Dark Gray): Seals / Gaskets - Black EPDM rubber, silicone glazing gasket")
  ("R-MAT-SEAL-GASK"    253 "42,42,44"    "CONTINUOUS"  13  T    "HONEY"     3.0  0.0  0   nil  "Color 253 (Dark Gray): Seals / Gaskets - Dark grey neoprene dust seal")

  ;; ==========================================================================
  ;; STONES & SOLID SURFACES (Corian, Marble, Quartz, Granite / Basalt)
  ;; ==========================================================================
  ("R-MAT-CORIAN"       51  "245,242,235" "CONTINUOUS"  25  T    "AR-SAND"   0.5  0.0  0   nil  "Color 51 (Ivory/Alabaster): Corian / Solid Surface - Glacier white seamless counter")
  ("R-MAT-CORIAN"       51  "234,226,212" "CONTINUOUS"  25  T    "AR-SAND"   0.5  0.0  0   nil  "Color 51 (Ivory/Alabaster): Corian / Solid Surface - Ivory / alabaster solid surface")

  ("R-MAT-STONE-MARBLE" 152 "232,232,230" "CONTINUOUS"  25  T    "MARBLE2"   1.0  0.0  0   nil  "Color 152 (Cool Slate Gray): Marble - Calacatta / Carrara white-grey veined marble")
  ("R-MAT-STONE-MARBLE" 152 "208,206,202" "CONTINUOUS"  25  T    "MARBLE2"   1.0  0.0  0   nil  "Color 152 (Cool Slate Gray): Marble - Light grey polished natural marble")
  ("R-MAT-STONE-MARBLE" 152 "188,182,174" "CONTINUOUS"  25  T    "MARBLE2"   1.0  0.0  0   nil  "Color 152 (Cool Slate Gray): Marble - Warm travertine / beige veined marble")

  ("R-MAT-STONE-QUARTZ" 162 "220,218,212" "CONTINUOUS"  25  T    "NET"       4.0  0.0  0   nil  "Color 162 (Medium Slate): Quartz - Light engineered composite quartz slab")
  ("R-MAT-STONE-QUARTZ" 162 "194,194,190" "CONTINUOUS"  25  T    "NET"       4.0  0.0  0   nil  "Color 162 (Medium Slate): Quartz - Medium cool grey quartz countertop")
  ("R-MAT-STONE-QUARTZ" 162 "168,168,166" "CONTINUOUS"  25  T    "NET"       4.0  0.0  0   nil  "Color 162 (Medium Slate): Quartz - Concrete-tone composite quartz")

  ("R-MAT-STONE-SOLID"  150 "116,114,112" "CONTINUOUS"  25  T    "AR-CONC"   1.0  0.0  0   nil  "Color 150 (Slate Gray): Solid Stone - Medium grey granite / dense monolithic stone")
  ("R-MAT-STONE-SOLID"  150 "82,80,78"    "CONTINUOUS"  25  T    "AR-CONC"   1.0  0.0  0   nil  "Color 150 (Slate Gray): Solid Stone - Dark basalt / charcoal granite stone")
  ("R-MAT-STONE-SOLID"  150 "148,144,136" "CONTINUOUS"  25  T    "AR-CONC"   1.0  0.0  0   nil  "Color 150 (Slate Gray): Solid Stone - Warm limestone / architectural sandstone")

  ;; ==========================================================================
  ;; GLASS, MIRROR & ACRYLIC
  ;; ==========================================================================
  ("R-MAT-GLASS"        140 "186,222,232" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  20  nil  "Color 140 (Light Cyan): Glass - Clear float / tempered architectural glass (Transp: 20%)")
  ("R-MAT-GLASS"        140 "146,204,218" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  20  nil  "Color 140 (Light Cyan): Glass - Blue-green tempered vitrine glass (Transp: 20%)")
  ("R-MAT-GLASS"        140 "206,228,224" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  20  nil  "Color 140 (Light Cyan): Glass - Frosted / fluted translucent glass (Transp: 20%)")
  ("R-MAT-GLASS"        140 "116,162,176" "CONTINUOUS"  18  T    "NONE"      1.0  0.0  20  nil  "Color 140 (Light Cyan): Glass - Tinted architectural glazing (Transp: 20%)")

  ("R-MAT-MIRROR"       142 "208,224,234" "CONTINUOUS"  18  T    "AR-RROOF"  2.0  45.0 0   nil  "Color 142 (Ice Blue): Mirror - Silvered clear float glass mirror")
  ("R-MAT-MIRROR"       142 "178,200,214" "CONTINUOUS"  18  T    "AR-RROOF"  2.0  45.0 0   nil  "Color 142 (Ice Blue): Mirror - Cool reflective architectural mirror")
  ("R-MAT-MIRROR"       142 "164,146,132" "CONTINUOUS"  18  T    "AR-RROOF"  2.0  45.0 0   nil  "Color 142 (Ice Blue): Mirror - Bronze-tinted feature wall mirror")

  ("R-MAT-PLAS-ACRY"    141 "224,236,244" "CONTINUOUS"  18  T    "ANSI37"    6.0  0.0  15  nil  "Color 141 (Sky Blue): Plastic / Acrylic - Opal frosted acrylic diffuser (Transp: 15%)")
  ("R-MAT-PLAS-ACRY"    141 "164,210,240" "CONTINUOUS"  18  T    "ANSI37"    6.0  0.0  15  nil  "Color 141 (Sky Blue): Plastic / Acrylic - Translucent blue acrylic profile (Transp: 15%)")

  ;; ==========================================================================
  ;; TEXTILES, UPHOLSTERY, PAINT & INSULATION
  ;; ==========================================================================
  ("R-MAT-FABRIC"       211 "174,164,150" "CONTINUOUS"  15  T    "ANSI37"    3.0  0.0  0   nil  "Color 211 (Pink): Fabric - Oatmeal / linen woven acoustic panel")
  ("R-MAT-FABRIC"       211 "132,140,150" "CONTINUOUS"  15  T    "ANSI37"    3.0  0.0  0   nil  "Color 211 (Pink): Fabric - Heather slate grey acoustic textile")
  ("R-MAT-FABRIC"       211 "104,126,152" "CONTINUOUS"  15  T    "ANSI37"    3.0  0.0  0   nil  "Color 211 (Pink): Fabric - Muted blue / denim acoustic fabric")
  ("R-MAT-FABRIC"       211 "168,114,118" "CONTINUOUS"  15  T    "ANSI37"    3.0  0.0  0   nil  "Color 211 (Pink): Fabric - Dusty rose / warm textile wall panel")
  ("R-MAT-FABRIC"       211 "116,134,114" "CONTINUOUS"  15  T    "ANSI37"    3.0  0.0  0   nil  "Color 211 (Pink): Fabric - Sage green woven acoustic fabric")

  ("R-MAT-UPHL"         213 "142,88,58"   "CONTINUOUS"  18  T    "HOUND"     4.0  0.0  0   nil  "Color 213 (Plum): Upholstery & Leather - Cognac / saddle leather seat")
  ("R-MAT-UPHL"         213 "152,88,100"  "CONTINUOUS"  18  T    "HOUND"     4.0  0.0  0   nil  "Color 213 (Plum): Upholstery & Leather - Plum / burgundy velvet banquette")
  ("R-MAT-UPHL"         213 "76,94,112"   "CONTINUOUS"  18  T    "HOUND"     4.0  0.0  0   nil  "Color 213 (Plum): Upholstery & Leather - Slate blue upholstered cushion")
  ("R-MAT-UPHL"         213 "186,160,138" "CONTINUOUS"  18  T    "HOUND"     4.0  0.0  0   nil  "Color 213 (Plum): Upholstery & Leather - Cream / beige padded leather")

  ("R-MAT-PNT-COAT"     11  "196,82,64"   "CONTINUOUS"  13  T    "DOTS"      8.0  0.0  0   nil  "Color 11 (Salmon): Paint / Coating - Terracotta / coral PU lacquer finish")
  ("R-MAT-PNT-COAT"     11  "182,46,46"   "CONTINUOUS"  13  T    "DOTS"      8.0  0.0  0   nil  "Color 11 (Salmon): Paint / Coating - Red / crimson accent lacquer coating")
  ("R-MAT-PNT-COAT"     11  "48,98,162"   "CONTINUOUS"  13  T    "DOTS"      8.0  0.0  0   nil  "Color 11 (Salmon): Paint / Coating - Royal / navy blue PU lacquer")
  ("R-MAT-PNT-COAT"     11  "224,166,48"  "CONTINUOUS"  13  T    "DOTS"      8.0  0.0  0   nil  "Color 11 (Salmon): Paint / Coating - Mustard / ochre accent paint")
  ("R-MAT-PNT-COAT"     11  "204,108,142" "CONTINUOUS"  13  T    "DOTS"      8.0  0.0  0   nil  "Color 11 (Salmon): Paint / Coating - Rose / magenta accent lacquer")

  ("R-MAT-INSL-CORE"    43  "168,158,88"  "CONTINUOUS"  15  T    "BATTS"     8.0  0.0  0   nil  "Color 43 (Olive): Insulation Core - Yellow-olive mineral wool / acoustic batts")
  ("R-MAT-INSL-CORE"    43  "210,186,104" "CONTINUOUS"  15  T    "BATTS"     8.0  0.0  0   nil  "Color 43 (Olive): Insulation Core - Fiberglass wool thermal / acoustic core")

  ;; ==========================================================================
  ;; PLANTS, LIGHTING & WIRING
  ;; ==========================================================================
  ("R-MAT-PLNT"         72  "70,128,56"   "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 72 (Green): Plants & Biophilia - Natural green indoor foliage & planters")
  ("R-MAT-PLNT"         72  "50,94,44"    "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 72 (Green): Plants & Biophilia - Deep forest greenery & shrubs")
  ("R-MAT-PLNT"         72  "112,156,74"  "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 72 (Green): Plants & Biophilia - Fresh moss wall / bright foliage")
  ("R-MAT-PLNT"         72  "88,120,68"   "CONTINUOUS"  18  T    "NONE"      1.0  0.0  0   nil  "Color 72 (Green): Plants & Biophilia - Olive / eucalyptus decorative plants")

  ("R-MAT-LIGHTING"     5   "255,242,188" "CONTINUOUS"  25  T    "NONE"      1.0  0.0  0   nil  "Color 5 (Blue): Lighting - Warm white 3000K LED strip / diffuser")
  ("R-MAT-LIGHTING"     5   "255,220,120" "CONTINUOUS"  25  T    "NONE"      1.0  0.0  0   nil  "Color 5 (Blue): Lighting - Warm amber 2700K LED profile / puck light")
  ("R-MAT-LIGHTING"     5   "255,250,218" "CONTINUOUS"  25  T    "NONE"      1.0  0.0  0   nil  "Color 5 (Blue): Lighting - Neutral white 4000K light diffuser")

  ("R-MAT-WIRING"       221 "122,68,158"  "PHANTOM2"    18  T    "NONE"      1.0  0.0  0   nil  "Color 221 (Violet): Wiring Path - Power feed, conduit & driver cable route")
  ("R-MAT-WIRING"       221 "178,92,42"   "PHANTOM2"    18  T    "NONE"      1.0  0.0  0   nil  "Color 221 (Violet): Wiring Path - Copper electrical wiring / conduit run")
))

;; ===========================================================================
;; MATERIAL KEYWORD HINTS (Root Block / Nested Block / Layer Name Matching)
;; Format: (TargetLayerName PriorityPenalty (keyword1 keyword2 ...))
;;   PriorityPenalty: Small Lab delta-E bias applied ONLY during pure-color
;;   matching (no keyword match) so common architectural materials (WALL,
;;   METAL, WOOD, GLASS, STONE) naturally win color ties over niche sub-layers
;;   (FITTINGS, LOCKS, RUNNERS, CLNG, SEAL-GASK, WIRING) unless named.
;; ===========================================================================
(setq *CadSetup-Realistic-Material-Hints* '(
  ("R-MAT-WALL"         0.0  ("WALL" "DRYWALL" "GYPSUM" "PARTITION" "MASONRY" "PLASTER" "STUCCO" "BLOCKWORK" "CLADDING"))
  ("R-MAT-CLNG"         7.0  ("CLNG" "CEILING" "SOFFIT" "BULKHEAD" "PELMET" "COVE" "BAFFLE"))
  ("R-MAT-FLOR"         5.0  ("FLOR" "FLOOR" "PLINTH" "SCREED" "SKIRTING" "BASEBOARD" "PARQUET" "TERRAZZO" "PAVER" "TILE"))
  ("R-MAT-WOOD-SOLID"   0.0  ("SOLIDWOOD" "SOLID-WOOD" "SOLID_WOOD" "TIMBER" "HARDWOOD" "WALNUT" "OAK" "TEAK" "ASH" "BEECH" "MAPLE" "CHERRY" "MAHOGANY" "PINE" "CEDAR" "LIPPING" "WOOD"))
  ("R-MAT-WOOD-PANEL"   1.0  ("WOOD-PANEL" "WOOD_PANEL" "MDF" "PLYWOOD" "PLY" "CHIPBOARD" "PARTICLE" "CARCASS" "OSB" "BOARD" "SUBSTRATE"))
  ("R-MAT-WOOD-VENEER"  1.5  ("VENEER" "VEN" "FLUTED-WOOD" "FLUTED_WOOD" "SLAT" "RIBBED"))
  ("R-MAT-LAMI-MELM"    2.0  ("LAMI" "LAMINATE" "MELM" "MELAMINE" "HPL" "MFC" "FORMICA" "FENIX" "EGGER" "EDGEBAND"))
  ("R-MAT-METAL"        0.0  ("METAL" "STEEL" "IRON" "ALUM" "ALUMINIUM" "ALUMINUM" "BRASS" "BRONZE" "COPPER" "CHROME" "STAINLESS" "INOX" "TITANIUM" "POWDER" "ANODIZED" "GUNMETAL" "FRAME" "BRACKET" "TUBE" "CHANNEL"))
  ("R-MAT-FITTINGS"     8.0  ("FITTING" "HINGE" "MINIFIX" "DOWEL" "SCREW" "BOLT" "CLIP" "CONNECTOR" "FASTENER" "SHELF-PIN" "CAM"))
  ("R-MAT-HANDLES"      8.0  ("HANDLE" "PULL" "KNOB" "GRIP" "PUSH-LATCH" "FINGER-PULL"))
  ("R-MAT-RUNNERS"      8.0  ("RUNNER" "SLIDE" "TRACK" "RAIL" "BLUM" "HETTICH" "DRAWER-SLIDE" "SOFT-CLOSE" "GUIDE"))
  ("R-MAT-LOCKS"        9.0  ("LOCK" "CYLINDER" "LATCH" "DEADBOLT" "KEY" "RFID" "SECURITY"))
  ("R-MAT-SEAL-GASK"    8.0  ("SEAL" "GASKET" "RUBBER" "SILICONE" "NEOPRENE" "EPDM" "WEATHERSTRIP" "CAULK"))
  ("R-MAT-CORIAN"       5.0  ("CORIAN" "SOLID-SURFACE" "SOLID_SURFACE" "KRION" "HIMACS" "HI-MACS" "STARON" "AVONITE" "COUNTERTOP" "BASIN" "SINK"))
  ("R-MAT-STONE-MARBLE" 2.5  ("MARBLE" "CALACATTA" "CARRARA" "STATUARIO" "TRAVERTINE" "ONYX" "EMPERADOR" "NERO-MARQUINA"))
  ("R-MAT-STONE-QUARTZ" 3.0  ("QUARTZ" "SILESTONE" "CAESARSTONE" "DEKTON" "SINTERED" "PORCELAIN" "CERAMIC" "NEOLITH"))
  ("R-MAT-STONE-SOLID"  4.5  ("STONE" "GRANITE" "BASALT" "SLATE" "LIMESTONE" "SANDSTONE" "CONCRETE" "CEMENT" "ROCK"))
  ("R-MAT-GLASS"        0.0  ("GLASS" "GLAZING" "VITRINE" "TEMPERED" "FROSTED" "CLEAR-GLASS" "FLUTED-GLASS" "WINDOW"))
  ("R-MAT-MIRROR"       4.0  ("MIRROR" "SILVERED" "REFLECTIVE" "LOOKING-GLASS"))
  ("R-MAT-PLAS-ACRY"    4.0  ("ACRYL" "ACRYLIC" "PLASTIC" "PERSPEX" "PLEXI" "PVC" "POLYCARBONATE" "DIFFUSER" "ABS" "NYLON" "RESIN"))
  ("R-MAT-FABRIC"       2.0  ("FABRIC" "TEXTILE" "LINEN" "WOOL" "FELT" "ACOUSTIC" "CURTAIN" "DRAPE" "CARPET" "RUG" "WOVEN" "PINBOARD" "CLOTH"))
  ("R-MAT-UPHL"         3.5  ("UPHL" "UPHOLSTERY" "LEATHER" "SUEDE" "VELVET" "CUSHION" "FOAM" "SEAT" "BANQUETTE" "SOFA" "HEADBOARD" "PILLOW"))
  ("R-MAT-PNT-COAT"     2.5  ("PAINT" "LACQUER" "COAT" "ENAMEL" "PRIMER" "PU-PAINT" "DUCO" "SPRAY" "MATTE-FINISH" "GLOSS"))
  ("R-MAT-INSL-CORE"    6.0  ("INSL" "INSUL" "INSULATION" "ROCKWOOL" "MINERAL-WOOL" "BATT" "FIBERGLASS" "ACOUSTIC-CORE"))
  ("R-MAT-PLNT"         0.0  ("PLANT" "PLNT" "FOLIAGE" "LEAF" "LEAVES" "TREE" "SHRUB" "MOSS" "GREEN" "BIOPHILIA" "PLANTER" "FLOWER" "GRASS" "BUSH"))
  ("R-MAT-LIGHTING"     1.5  ("LIGHT" "LED" "LAMP" "SPOT" "PUCK" "STRIP" "SCONCE" "PENDANT" "CHANDELIER" "BULB" "GLOW" "LUMINAIRE" "EMISSIVE"))
  ("R-MAT-WIRING"       9.0  ("WIRE" "WIRING" "CABLE" "CONDUIT" "POWER" "DRIVER" "TRANSFORMER" "SOCKET" "SWITCH" "OUTLET" "ELEC"))
))

;; ===========================================================================
;; DATABASE ACCESSORS
;; ===========================================================================

;; CadSetup:GetRealisticLayers - Returns complete multi-swatch realistic layer list
(defun CadSetup:GetRealisticLayers ()
  *CadSetup-Realistic-Layers-Data*
)

;; CadSetup:GetRealisticMaterialHints - Returns material keyword hints & priority weights
(defun CadSetup:GetRealisticMaterialHints ()
  *CadSetup-Realistic-Material-Hints*
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[Database/Db_RealisticLayers.lsp] Realistic Material RGB Dictionary loaded.")
)
(princ)
