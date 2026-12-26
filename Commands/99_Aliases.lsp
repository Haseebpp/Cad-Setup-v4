;;; ==========================================================================
;;; 99_Aliases.lsp - Final Stage Consolidated Drafting Aliases & Overrides
;;; Layer    : Commands (Priority 99 - Always Loaded Last)
;;; Author   : Haseeb
;;; Purpose  : Pure 1-line command aliases and native AutoCAD command overrides
;;;            (takes deterministic precedence over acad.pgp). Multi-step macros
;;;            and session helpers live in Commands\12_Editor-Macros.lsp.
;;; ==========================================================================

(vl-load-com)

;;; --- DRAW & GEOMETRY ------------------------------------------------------
(defun c:W   () (initcommandversion) (command "_.PLINE")     (princ)) ; W   -> Draw 2D Polyline (ergonomic left-hand)
(defun c:P   () (initcommandversion) (command "_.PLINE")     (princ)) ; P   -> Draw 2D Polyline
(defun c:L   () (initcommandversion) (command "_.LINE")      (princ)) ; L   -> Draw Line segments
(defun c:R   () (initcommandversion) (command "_.RECTANG")   (princ)) ; R   -> Draw Rectangle
(defun c:CI  () (initcommandversion) (command "_.CIRCLE")    (princ)) ; CI  -> Draw Circle
(defun c:A   () (initcommandversion) (command "_.ARC")       (princ)) ; A   -> Draw 3-Point Arc
(defun c:H   () (initcommandversion) (command "_.HATCH")     (princ)) ; H   -> Open Hatch Ribbon / Fill boundaries
(defun c:HG  () (c:HBOUND))                                           ; HG  -> Generate associative polyline boundaries for hatches (HBOUND)
(defun c:WI  () (initcommandversion) (command "_.WIPEOUT")   (princ)) ; WI  -> Create polygonal mask/wipeout
(defun c:BO  () (initcommandversion) (command "_.BOUNDARY")  (princ)) ; BO  -> Create region/polyline boundary

;;; --- MEASURE & INQUIRE ----------------------------------------------------
(defun c:D   () (initcommandversion) (command "_.DIST")                 (princ)) ; D   -> Measure linear distance & angle
(defun c:T   () (initcommandversion) (command "_.MEASUREGEOM" "_QUICK") (princ)) ; T   -> Dynamic real-time quick measure
(defun c:AA  () (initcommandversion) (command "_.AREA")                 (princ)) ; AA  -> Calculate area and perimeter

;;; --- TRANSFORM & ARRANGE --------------------------------------------------
(defun c:V        () (initcommandversion) (command "_.MOVE")       (princ)) ; V        -> Move objects
(defun c:MP       () (initcommandversion) (command "_.MOVE" "_P" "") (princ)) ; MP       -> Move previously selected set
(defun c:C        () (initcommandversion) (command "_.COPY")       (princ)) ; C        -> Copy objects
(defun c:CP       () (initcommandversion) (command "_.COPY" "_P" "") (princ)) ; CP       -> Copy previously selected set
(defun c:CS       () (c:COPYSEG))                                             ; CS       -> Copy polyline segment with live drag (COPYSEG)
(defun c:CPYSEG   () (c:COPYSEG))                                             ; CPYSEG   -> Copy polyline segment with live drag (COPYSEG)
(defun c:CPY      () (c:COPYSEG))                                             ; CPY      -> Copy polyline segment with live drag (COPYSEG)
(defun c:COPY-SEG () (c:COPYSEG))                                             ; COPY-SEG -> Copy polyline segment with live drag (COPYSEG)
(defun c:CPY-SEG  () (c:COPYSEG))                                             ; CPY-SEG  -> Copy polyline segment with live drag (COPYSEG)
(defun c:RR       () (initcommandversion) (command "_.ROTATE")     (princ)) ; RR       -> Rotate objects around a basepoint
(defun c:HR       () (c:HROT))                                                ; HR       -> Rotate hatch patterns in selection (HROT)
(defun c:HROTATE  () (c:HROT))                                                ; HROTATE  -> Rotate hatch patterns in selection (HROT)
(defun c:SC       () (initcommandversion) (command "_.SCALE")      (princ)) ; SC       -> Scale objects uniformly
(defun c:HSC      () (c:HSCALE))                                              ; HSC      -> Multiply hatch scale of selected hatches (HSCALE)
;; (defun c:MI    () (initcommandversion) (command "_.MIRROR")     (princ)) ; MI       -> Mirror objects (retain source)
(defun c:AL       () (initcommandversion) (command "_.ALIGN")      (princ)) ; AL       -> Align 2D/3D objects with source/target points
(defun c:AR       () (initcommandversion) (command "_.ARRAY")      (princ)) ; AR       -> Modern Associative Array Ribbon
(defun c:AR1      () (initcommandversion 1) (command "_.ARRAY")    (princ)) ; AR1      -> Force legacy non-associative array
(defun c:AR2      () (initcommandversion 2) (command "_.ARRAY")    (princ)) ; AR2      -> Force modern associative ribbon array
(defun c:VO       () (initcommandversion) (command "_.PASTEORIG")  (princ)) ; VO       -> Paste clipboard to original coordinates
(defun c:VB       () (initcommandversion) (command "_.PASTEBLOCK") (princ)) ; VB       -> Paste clipboard as an anonymous block

;;; --- MODIFY & CLEANUP -----------------------------------------------------
(defun c:S        () (initcommandversion) (command "_.STRETCH")  (princ)) ; S        -> Stretch crossing-window selection
(defun c:DS       () (c:DYNSTRETCH))                                      ; DS       -> Multi-boundary dynamic stretch (DYNSTRETCH)
(defun c:DSTRETCH () (c:DYNSTRETCH))                                      ; DSTRETCH -> Multi-boundary dynamic stretch (DYNSTRETCH)
(defun c:WRAP     () (c:SHRINKWRAPVIS))                                   ; WRAP     -> Visual concave-hull & corridor-snap shrinkwrap
(defun c:O        () (initcommandversion) (command "_.OFFSET")   (princ)) ; O        -> Offset curves by parallel distance
(defun c:TR       () (initcommandversion) (command "_.TRIM")     (princ)) ; TR       -> Trim geometry to cutting edges
(defun c:EX       () (initcommandversion) (command "_.EXTEND")   (princ)) ; EX       -> Extend geometry to boundary edges
(defun c:F        () (initcommandversion) (command "_.FILLET")   (princ)) ; F        -> Round/fillet corners
(defun c:F0       () (c:FF))                                              ; F0       -> Alias for FF (zero-radius fillet)
(defun c:CH       () (initcommandversion) (command "_.CHAMFER")  (princ)) ; CH       -> Bevel/chamfer edges
(defun c:CH0      () (c:CC))                                              ; CH0      -> Alias for CC (zero-distance chamfer)
(defun c:J        () (initcommandversion) (command "_.JOIN")     (princ)) ; J        -> Join collinear/coincident entities
(defun c:X        () (initcommandversion) (command "_.EXPLODE")  (princ)) ; X        -> Break compound object into primitives
(defun c:E        () (initcommandversion) (command "_.ERASE")    (princ)) ; E        -> Delete selected objects
(defun c:OK       () (initcommandversion) (command "_.OVERKILL") (princ)) ; OK       -> Clean duplicate/overlapping lines
(defun c:BR       () (initcommandversion) (command "_.BREAK")    (princ)) ; BR       -> Break entity between 2 pick points

;;; --- SELECTION ------------------------------------------------------------
(defun c:QSL () (initcommandversion) (command "_.QSELECT") (princ)) ; QSL -> Quick Select filter dialog
(defun c:VS  () (c:SELVP))                                           ; VS  -> Select visible Model Space objects in Viewport (SELVP)

;;; --- LAYER TOOLS ----------------------------------------------------------
(defun c:Q   () (c:SMARTMATCH))                                           ; Q   -> Smart Match Properties (reverse 1+, Last, Nested/Xref, Layer-only)
(defun c:LI  () (setq *CadSetup-LayIso-Active* T)   (initcommandversion) (command "_.LAYISO")   (princ)) ; LI  -> Isolate layers of selected entities
(defun c:LU  () (setq *CadSetup-LayIso-Active* nil) (initcommandversion) (command "_.LAYUNISO") (princ)) ; LU  -> Restore layers hidden by LAYISO
(defun c:LO  () (initcommandversion) (command "_.LAYOFF")      (princ)) ; LO  -> Turn off layer of picked object
(defun c:LON () (initcommandversion) (command "_.LAYON")       (princ)) ; LON -> Turn ON all layers in drawing
(defun c:LF  () (initcommandversion) (command "_.LAYFRZ")      (princ)) ; LF  -> Freeze layer of picked object
(defun c:LTH () (initcommandversion) (command "_.LAYTHW")      (princ)) ; LTH -> Thaw ALL frozen layers
(defun c:LLK () (initcommandversion) (command "_.LAYLCK")      (princ)) ; LLK -> Lock layer of picked object
(defun c:LUK () (initcommandversion) (command "_.LAYULK")      (princ)) ; LUK -> Unlock layer of picked object
(defun c:LM  () (initcommandversion) (command "_.LAYMCH")      (princ)) ; LM  -> Match layer of selected object to target
(defun c:LC  () (initcommandversion) (command "_.LAYMCUR")     (princ)) ; LC  -> Set picked object's layer to Current
(defun c:LCC () (initcommandversion) (command "_.LAYCUR")      (princ)) ; LCC -> Move selected entities to current working layer
(defun c:LW  () (initcommandversion) (command "_.LAYWALK")     (princ)) ; LW  -> Interactive Layer Walk diagnostic dialog
(defun c:LMR () (initcommandversion) (command "_.LAYMRG")      (princ)) ; LMR -> Merge all items on layer into target layer
(defun c:LD  () (initcommandversion) (command "_.LAYDEL")      (princ)) ; LD  -> Force-purge layer and all nested entities

;;; --- BLOCKS & EXTERNAL REFERENCES -----------------------------------------
(defun c:B   () (initcommandversion) (initdia) (command "_.BLOCK") (princ)) ; B   -> Open Block Definition creation dialog
(defun c:I   () (initcommandversion) (command "_.INSERT") (princ))          ; I   -> Launch Modern Block Insertion palette
(defun c:G   () (c:GB))                                                     ; G   -> Quick Block In-Place at World Origin (GB)
(defun c:CPB () (c:CUTPASTEBLOCK))                                          ; CPB -> Cut with base point and paste as block at same point (CUTPASTEBLOCK)
(defun c:BL  () (c:BLOCK-PALETTE))                                          ; BL  -> Joinery Block Palette
(defun c:8   () (c:BLOCK-PALETTE))                                          ; 8   -> Workflow Key 8: Joinery Block Palette
(defun c:RH  () (c:RBH))                                                    ; RH  -> Flip block horizontally in place (RBH)
(defun c:RV  () (c:RBV))                                                    ; RV  -> Flip block vertically in place (RBV)
(defun c:XX  () (c:EXPLODE-BLOCKS))                                         ; XX  -> Recursively explode selected blocks until none remain

;;; --- ZOOM & VIEW SHORTCUTS ------------------------------------------------
(defun c:ZE    () (initcommandversion) (command "_.ZOOM" "_E") (princ)) ; ZE    -> Zoom Extents (fits all geometry to screen)
(defun c:ZW    () (initcommandversion) (command "_.ZOOM" "_W") (princ)) ; ZW    -> Zoom to user-defined rectangle Window
(defun c:ZP    () (initcommandversion) (command "_.ZOOM" "_P") (princ)) ; ZP    -> Zoom to Previous viewport state
(defun c:ZS    () (initcommandversion) (command "_.ZOOM" "_O") (princ)) ; ZS    -> Zoom to selected Object bounds
(defun c:REG   () (initcommandversion) (command "_.REGEN")     (princ)) ; REG   -> Regenerate active viewport display cache
(defun c:REA   () (initcommandversion) (command "_.REGENALL")  (princ)) ; REA   -> Regenerate all viewports and model tabs
(defun c:VR    () (c:VPCLIPRECTANGLE))                                  ; VR    -> Copy Viewport & Clip with Rectangle (VPCLIPRECTANGLE)
(defun c:VD    () (c:VPCLIPDELETE))                                     ; VD    -> Delete viewport clipping boundary (VPCLIPDELETE)
(defun c:SHS   () (c:SHEETSERIES))                                      ; SHS   -> Interactive ISO Sheet Scale Series Generator (SHEETSERIES)
(defun c:ZA    () (c:ZOOMANNO))                                         ; ZA    -> Dynamic Annotative Scale from Zoom (ZOOMANNO)
(defun c:ZANNO () (c:ZOOMANNO))                                         ; ZANNO -> Dynamic Annotative Scale from Zoom (ZOOMANNO)

;;; --- DIMENSIONING & ANNOTATION --------------------------------------------
(defun c:DA  () (initcommandversion) (command "_.DIMALIGNED")  (princ)) ; DA  -> Aligned dimension (follows curve angle)
(defun c:DDD () (c:DD))                                                 ; DDD -> Alias for DD (Smart Dim)
(defun c:DQ  () (initcommandversion) (command "_.QDIM")        (princ)) ; DQ  -> Quick Dimension (QDIM)
(defun c:QD  () (initcommandversion) (command "_.QDIM")        (princ)) ; QD  -> Quick Dimension (QDIM)
(defun c:DR  () (initcommandversion) (command "_.DIMRADIUS")   (princ)) ; DR  -> Radial dimension for arcs and circles
(defun c:DDI () (initcommandversion) (command "_.DIMDIAMETER") (princ)) ; DDI -> Diameter dimension for circles
(defun c:DAN () (initcommandversion) (command "_.DIMANGULAR")  (princ)) ; DAN -> Angular dimension between two vectors
(defun c:DC  () (initcommandversion) (command "_.DIMCONTINUE") (princ)) ; DC  -> Chain-continue from previous dimension extension line
(defun c:DE  () (initcommandversion) (command "_.DIMEDIT")     (princ)) ; DE  -> Edit dimension text / orientation
(defun c:TE  () (initcommandversion) (command "_.TEXTEDIT")    (princ)) ; TE  -> Edit MText, DText, or Dimension string
(defun c:CA   () (c:CANNO))                                             ; CA   -> Advanced Annotative Scale Manager (CANNO)
(defun c:VSCA () (c:SVCA))                                              ; VSCA -> Sync annotative scales of objects inside selected viewport(s) (SVCA)

;;; --- FILE UTILITIES -------------------------------------------------------
(defun c:CL  () (initcommandversion) (command "_.CLOSE")       (princ)) ; CL  -> Close current active drawing window

;;; --- WORKFLOW KEYS, LAYER SHORTCUTS & SYSTEM TOOLS ------------------------
(defun c:0              () (c:L0))                                ; 0              -> Workflow Key 0: Layer 0 & ByLayer Normalizer
(defun c:BY0            () (c:L0))                                ; BY0            -> Mnemonic alias for Layer 0 & ByLayer Normalizer
(defun c:1              () (c:HL))                                ; 1              -> Workflow Key 1: Help Line & Guide Points
(defun c:1M             () (c:HLMODE))                            ; 1M             -> Switch Help Line Mode (0=Points, 1=Lines, 2=Xlines)
(defun c:HLM            () (c:HLMODE))                            ; HLM            -> Switch Help Line Mode
(defun c:1X             () (c:TOGGLE-HLMODE-1-2))                 ; 1X             -> Toggle Help Line Mode between 1 (Lines) and 2 (Xlines)
(defun c:1XX            () (c:HL-XLINES))                         ; 1XX            -> Set HLMODE=2 (Infinite Xlines) & launch HL
(defun c:2              () (c:VP))                                ; 2              -> Workflow Key 2: Viewport Boundary
(defun c:3              () (c:GL))                                ; 3              -> Workflow Key 3: Structural Grid Generator
(defun c:GLS            () (CadSetup:DrawSingleGridLine) (princ)) ; GLS            -> Single Structural Grid Line
(defun c:GL1            () (CadSetup:DrawSingleGridLine) (princ)) ; GL1            -> Single Structural Grid Line
(defun c:4              () (c:AD))                                ; 4              -> Workflow Key 4: Drafting & Annotations Suite (R-ANNO-*)
(defun c:5              () (c:ML))                                ; 5              -> Workflow Key 5: Materials & Elements Suite (R-MAT-*)
(defun c:-              () (c:`))                                 ; -              -> R-Layer Selector
(defun c:R-             () (c:`))                                 ; R-             -> R-Layer Selector
(defun c:RLAY           () (c:`))                                 ; RLAY           -> R-Layer Selector
(defun c:/              () (c:TOGGLE-HELP-LINE))                  ; /              -> Toggle 01-HELP-LINE layer ON/OFF
(defun c:THL            () (c:TOGGLE-HELP-LINE))                  ; THL            -> Toggle 01-HELP-LINE layer ON/OFF
(defun c:RL             () (c:LOAD-LAYERS))                       ; RL             -> Load/Sync standard layers from database
(defun c:RELOAD-LAYERS  () (c:LOAD-LAYERS))                       ; RELOAD-LAYERS  -> Load/Sync standard layers from database
(defun c:DCL            () (c:LOAD-DEFAULT-CURRENT-LAYERS))       ; DCL            -> Apply default CLAYER/DIMLAYER/HPLAYER/HPCOLOR
(defun c:DEFAULT-LAYERS () (c:LOAD-DEFAULT-CURRENT-LAYERS))       ; DEFAULT-LAYERS -> Apply default CLAYER/DIMLAYER/HPLAYER/HPCOLOR
(defun c:BLL            () (c:BUILD-LAYER-LEGEND))                ; BLL            -> Draw model-space layer legend
(defun c:LAYER-LEGEND   () (c:BUILD-LAYER-LEGEND))                ; LAYER-LEGEND   -> Draw model-space layer legend
(defun c:RSV            () (c:APPLY-SYSVARS))                     ; RSV            -> Re-apply recommended system variables
(defun c:WR             () (c:WIPEOUTRECTANGLE))                ; WR             -> Draw rectangle and convert to wipeout
(defun c:QA             () (c:PUA))                               ; QA             -> Deep purge and audit
(defun c:LST            () (c:LOAD-STYLES))                       ; LST            -> Load standard text & dim styles
(defun c:TESS           () (c:TESSELLATE))                        ; TESS           -> Tessellate curves/polylines to faceted polylines
(defun c:2PL            () (c:ANY2PL))                            ; 2PL            -> Universal entity-to-LWPOLYLINE converter (ANY2PL)
(defun c:CADSETTINGS    () (c:CAD-SETTINGS))                      ; CADSETTINGS    -> Open CAD-SETTINGS dialog

;;; --- SOLIDCRAFT LIVE-LINK (13_SolidCraftLink) -----------------------------
(defun c:SCI            () (c:SC-IMPORT))                         ; SCI            -> Import SolidCraft .sc/.solidcraft (Stage or BlockOnly)
(defun c:SCS            () (c:SC-SYNC))                           ; SCS            -> Re-export & sync all SolidCraft-linked assemblies
(defun c:SCINF          () (c:SC-INFO))                           ; SCINF          -> Inspect extracted SolidCraft materials, BOM & metadata
(defun c:SCEXP          () (c:SC-EXPORT))                         ; SCEXP          -> Headless export .sc/.solidcraft -> .step + .sc.json

;;; --- SOLIDCRAFT A2D PROJECTOR LINK (14_SolidCraftA2DProjectorLink) --------
(defun c:S2S            () (c:SC2D-STAGE))                        ; S2S            -> Context-aware Setup DCL -> Stage/Update 3D model, gizmos & 5 MText cards
(defun c:S2S-NEW        () (c:SC2D-STAGE-NEW))                    ; S2S-NEW        -> Stage additional .sc or 3D CAD assembly side-by-side
(defun c:S2S-ADD-SEC    () (c:SC2D-STAGE-ADD-SEC))                ; S2S-ADD-SEC    -> Add interactive 3D section plane gizmo & sync Card 2
(defun c:S2S-ADD-DET    () (c:SC2D-STAGE-ADD-DET))                ; S2S-ADD-DET    -> Embed 3D detail callout gizmo on parent section/view & sync Card 2
(defun c:S2S-ADD-VIEW   () (c:SC2D-STAGE-ADD-VIEW))               ; S2S-ADD-VIEW   -> Add oriented 3D view arrow gizmo & sync Card 2
(defun c:S2S-FLIP-SEC   () (c:SC2D-STAGE-FLIP-SEC))               ; S2S-FLIP-SEC   -> Flip 3D section plane 180 deg around local Y & re-snap child details
(defun c:S2S-SET-ORIGIN () (c:SC2D-STAGE-SET-ORIGIN))             ; S2S-SET-ORIGIN -> Legacy A2S in-place origin & 2D grid shift (zero regen)
(defun c:S2O            () (c:SC2D-STAGE-SET-ORIGIN))             ; S2O            -> Short alias for SC2D-STAGE-SET-ORIGIN
(defun c:S2Z            () (c:SC2D-ZONE-TOGGLE))                  ; S2Z            -> Toggle 3-level SCA2D-ZONE boxes visibility ON/OFF
(defun c:S2S-CLEAR      () (c:SC2D-STAGE-CLEAR))                  ; S2S-CLEAR      -> Clear staging gizmos, 5 cards & zone boxes [All/Select]
(defun c:S2B            () (c:SC2D-BUILD))                        ; S2B            -> Zero-prompt incremental DAG build from 5 MText cards & gizmos
(defun c:S2BR           () (c:SC2D-REBUILD))                      ; S2BR           -> Full clean rebuild bypassing view fingerprint cache
(defun c:S2SYNC         () (c:SC2D-SYNC))                         ; S2SYNC         -> Cached re-export .sc & 3-way user-edits-win merge into 5 cards
(defun c:S2D            () (c:SC2D))                              ; S2D            -> Re-open 2-way DCL synced with live 5 MText cards
(defun c:S2M            () (c:SC2D-MAT))                          ; S2M            -> Interactive Material, Layer & Hatch Mapper (manual + auto + slider + pick)
(defun c:S2H2L          () (c:SC2D-H2L))                          ; S2H2L          -> Collect explicit color-8 section hatches onto layer "Hatch" (legacy H2L)
(defun c:S2TREE         () (c:SC2D-TREE))                         ; S2TREE         -> Apply Card 5 Component Browser VIS/OPAC live to 3D preview
(defun c:S2INF          () (c:SC2D-INFO))                         ; S2INF          -> Inspect staged assembly link, cache status, cards & gizmos
(defun c:S2CLEAN        () (c:SC2D-CLEAN))                        ; S2CLEAN        -> Zero-trace client-delivery cleaner (strips SCA2D artifacts & XRecords)
(defun c:S2REC          () (c:SC2D-RECOVER))                      ; S2REC          -> Blackboard sysvar & SCA2D_TEMP_DEBRIS crash recovery
(defun c:S2RELOAD       () (c:SC2D-RELOAD))                       ; S2RELOAD       -> Hot-reload 14_SolidCraftA2DProjectorLink modules & schemas

(if *CadSetup-Debug*
  (princ "\n[99_Aliases.lsp] Consolidated personal aliases loaded successfully.")
)
(princ)
