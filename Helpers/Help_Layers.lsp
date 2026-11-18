;;; ==========================================================================
;;; Help_Layers.lsp - Safe Layer & Linetype Management Engine
;;; Layer: Helpers (Level 1)
;;; ==========================================================================

(vl-load-com)

;; ===========================================================================
;; DYNAMIC LINETYPE LOADER
;; ===========================================================================

;; CadSetup:LoadLinetype - Loads linetype safely from acad.lin / acadiso.lin
(defun CadSetup:LoadLinetype (ltName / linFile acadApp doc lts)
  (if (and ltName (/= (strcase ltName) "CONTINUOUS") (not (tblsearch "LTYPE" ltName)))
    (progn
      (setq linFile (if (= (getvar "MEASUREMENT") 1) "acadiso.lin" "acad.lin"))
      (setq acadApp (vlax-get-acad-object))
      (if acadApp (setq doc (vla-get-activedocument acadApp)))
      (if doc     (setq lts (vla-get-linetypes doc)))

      (if lts
        (vl-catch-all-apply
          (function (lambda () (vla-load lts ltName linFile))))
        (vl-catch-all-apply
          (function (lambda () (command "._-linetype" "_load" ltName linFile ""))))
      )
    )
  )
)

;; ===========================================================================
;; LAYER CREATION & CONFIGURATION
;; ===========================================================================

;; CadSetup:EnsureLayer
;; Creates or updates a single layer with production-grade styling.
;; Parameters:
;;   lName    : Layer name (string)
;;   lCol     : ACI Color (integer 1-255)
;;   lPlotCol : RGB string (e.g. "180,0,180") or nil
;;   lType    : Linetype name (string)
;;   lWt      : Lineweight in 0.01 mm (integer, e.g. 25 = 0.25mm)
;;   lPlot    : Plottable flag (T or nil)
;;   lHatch   : Hatch pattern name or "NONE"
;;   lHScale  : Hatch scale (real)
;;   lHRot    : Hatch rotation (real)
;;   lTrans   : Transparency percentage (0 to 90)
;;   lLocked  : Locked state flag (T or nil)
;;   lDesc    : Description string
(defun CadSetup:EnsureLayer (lName lCol lPlotCol lType lWt lPlot 
                             lHatch lHScale lHRot lTrans lLocked lDesc /
                             acadApp doc layObj)
  (setq acadApp (vlax-get-acad-object))
  (if acadApp (setq doc (vla-get-activedocument acadApp)))

  ;; 1. Load linetype if needed
  (if lType (CadSetup:LoadLinetype lType))

  ;; 2. Create or access layer via ActiveX
  (if doc
    (progn
      (setq layObj (vla-add (vla-get-layers doc) lName))

      ;; Unlock initially so geometry/hatching operations succeed
      (vla-put-lock layObj :vlax-false)
      (if (numberp lCol) (vla-put-color layObj lCol))

      ;; Assign linetype
      (if (and lType (tblsearch "LTYPE" lType))
        (vl-catch-all-apply 'vla-put-linetype (list layObj lType))
      )

      ;; Assign lineweight
      (if (numberp lWt)
        (vl-catch-all-apply 'vla-put-lineweight (list layObj lWt))
      )

      ;; Plottable
      (vla-put-plottable layObj (if lPlot :vlax-true :vlax-false))

      ;; Description
      (if (and lDesc (> (strlen lDesc) 0))
        (vl-catch-all-apply 'vla-put-description (list layObj lDesc))
      )

      ;; Lock if specified
      (if lLocked
        (vla-put-lock layObj :vlax-true)
      )
    )
    (progn
      ;; Command-based fallback
      (vl-catch-all-apply
        (function
          (lambda ()
            (command "._-layer" "_m" lName "_c" lCol lName)
            (if (and lType (tblsearch "LTYPE" lType))
              (command "_l" lType lName)
            )
            (if (not lPlot) (command "_p" "_n" lName))
            (command "")
          )
        )
      )
    )
  )

  ;; 3. Apply layer transparency if greater than 0
  (if (and (numberp lTrans) (> lTrans 0))
    (vl-catch-all-apply
      (function (lambda () (command "._LAYER" "_TR" (itoa lTrans) lName ""))))
  )
  T
)

;; ===========================================================================
;; LAYER GROUP FILTER MANAGEMENT
;; ===========================================================================

;; Default Layer Properties Manager group name for database-loaded layers
(if (not (boundp '*DEFAULT-LAYER-GROUP*))
  (setq *DEFAULT-LAYER-GROUP* "CadSetup")
)

;; CadSetup:GetDefaultLayerGroupName - Returns configured group name or nil if disabled
(defun CadSetup:GetDefaultLayerGroupName ()
  (if (and (boundp '*DEFAULT-LAYER-GROUP*)
           (= (type *DEFAULT-LAYER-GROUP*) 'STR)
           (> (strlen *DEFAULT-LAYER-GROUP*) 0))
    *DEFAULT-LAYER-GROUP*
    nil
  )
)

;; CadSetup:AddLayersToGroup - Adds a list of layer names to a Layer Properties Manager group filter
;; Delegates to DotNet_LayerGroup.cs (CadSetup:NetAddLayersToGroup) when loaded.
;; Returns integer count of newly added layers, or nil if unavailable/skipped.
(defun CadSetup:AddLayersToGroup (groupName layerNames / cleanNames res)
  (if (and groupName
           (= (type groupName) 'STR)
           (> (strlen groupName) 0)
           layerNames
           (listp layerNames)
           (fboundp 'CadSetup:NetAddLayersToGroup))
    (progn
      (setq cleanNames nil)
      (foreach lName layerNames
        (if (and lName (= (type lName) 'STR) (> (strlen lName) 0))
          (setq cleanNames (cons lName cleanNames))
        )
      )
      (if cleanNames
        (progn
          (setq res (vl-catch-all-apply 'CadSetup:NetAddLayersToGroup
                                        (list groupName (reverse cleanNames))))
          (if (vl-catch-all-error-p res) nil res)
        )
        nil
      )
    )
    nil
  )
)

;; ===========================================================================
;; DATABASE LAYER LOADER
;; ===========================================================================

;; CadSetup:EnsureLayerFromDb - Loads and ensures layer with specifications from Database/Db_Layers.lsp
;; Returns T if layer exists or was successfully created from DB, nil otherwise.
(defun CadSetup:EnsureLayerFromDb (layName / dbRow lName lCol lPlotCol lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc grpName)
  (if (and layName (= (type layName) 'STR) (> (strlen layName) 0))
    (cond
      ;; Already exists in drawing database
      ((tblsearch "LAYER" layName)
       T
      )
      ;; Look up in master Database/Db_Layers.lsp
      ((setq dbRow (if (boundp 'CadSetup:GetLayerData)
                     (CadSetup:GetLayerData layName)
                     (if (boundp '*CadSetup-Layers-Data*)
                       (assoc (strcase layName) (mapcar '(lambda (x) (cons (strcase (car x)) (cdr x))) *CadSetup-Layers-Data*))
                       nil)))
       (setq lName    (if (nth 0 dbRow) (vl-princ-to-string (nth 0 dbRow)) layName)
             lCol     (if (numberp (nth 1 dbRow)) (nth 1 dbRow) 7)
             lPlotCol (if (nth 2 dbRow) (vl-princ-to-string (nth 2 dbRow)) "")
             lType    (if (nth 3 dbRow) (vl-princ-to-string (nth 3 dbRow)) "CONTINUOUS")
             lWt      (if (numberp (nth 4 dbRow)) (nth 4 dbRow) 25)
             lPlot    (nth 5 dbRow)
             lHatch   (if (nth 6 dbRow) (vl-princ-to-string (nth 6 dbRow)) "NONE")
             lHScale  (if (numberp (nth 7 dbRow)) (nth 7 dbRow) 1.0)
             lHRot    (if (numberp (nth 8 dbRow)) (nth 8 dbRow) 0.0)
             lTrans   (if (numberp (nth 9 dbRow)) (nth 9 dbRow) 0)
             lLocked  (nth 10 dbRow)
             lDesc    (if (nth 11 dbRow) (vl-princ-to-string (nth 11 dbRow)) ""))
       (if (CadSetup:EnsureLayer lName lCol lPlotCol lType lWt lPlot lHatch lHScale lHRot lTrans lLocked lDesc)
         (progn
           (if (not *CadSetup-BatchLayerLoad*)
             (if (setq grpName (CadSetup:GetDefaultLayerGroupName))
               (CadSetup:AddLayersToGroup grpName (list lName))
             )
           )
           T
         )
         nil
       )
      )
      ;; Layer is not defined in Database/Db_Layers.lsp -> Refuse blind creation and notify
      (t
       (princ (strcat "\n[Notice]: Layer \"" layName "\" not found in Database/Db_Layers.lsp. Refusing unstandardized layer creation."))
       nil
      )
    )
    nil
  )
)

;; CadSetup:EnsurePatternLayersLoaded - Ensures all DB layers matching wildcard pattern exist
;; and brings them into the default layer group in a single batch.
(defun CadSetup:EnsurePatternLayersLoaded (pattern / *CadSetup-BatchLayerLoad* allData count row lName loadedNames grpName)
  (setq *CadSetup-BatchLayerLoad* T
        allData     (if (boundp '*CadSetup-Layers-Data*) *CadSetup-Layers-Data* nil)
        count       0
        loadedNames nil)
  (if (and allData pattern (= (type pattern) 'STR))
    (foreach row allData
      (setq lName (if (nth 0 row) (vl-princ-to-string (nth 0 row)) ""))
      (if (wcmatch (strcase lName) (strcase pattern))
        (if (CadSetup:EnsureLayerFromDb lName)
          (progn
            (setq count (1+ count))
            (setq loadedNames (cons lName loadedNames))
          )
        )
      )
    )
  )
  (if (and loadedNames (setq grpName (CadSetup:GetDefaultLayerGroupName)))
    (CadSetup:AddLayersToGroup grpName (reverse loadedNames))
  )
  count
)

;; ===========================================================================
;; CURRENT LAYER SWITCHING & STATE READINESS
;; ===========================================================================

;; CadSetup:EnsureLayerReady - Ensures a layer exists (from DB if needed),
;; is thawed (not frozen), turned ON (not off), and unlocked (not locked).
;; Operates completely silently for clean, rapid drafting.
;; Returns T if layer exists and is ready, nil otherwise.
(defun CadSetup:EnsureLayerReady (layName / acadApp doc layObj)
  (if (and layName (= (type layName) 'STR) (> (strlen layName) 0))
    (progn
      ;; Ensure layer exists via Database lookup if not already in drawing
      (if (not (tblsearch "LAYER" layName))
        (if (boundp 'CadSetup:EnsureLayerFromDb)
          (CadSetup:EnsureLayerFromDb layName)
        )
      )
      (if (tblsearch "LAYER" layName)
        (progn
          ;; Ensure layer is thawed, turned ON, and unlocked
          (setq acadApp (vlax-get-acad-object))
          (if acadApp (setq doc (vla-get-activedocument acadApp)))
          (if doc
            (progn
              (setq layObj (vl-catch-all-apply 'vla-item (list (vla-get-layers doc) layName)))
              (if (and (not (vl-catch-all-error-p layObj)) (= (type layObj) 'VLA-OBJECT))
                (progn
                  (if (= (vla-get-freeze layObj) :vlax-true)
                    (vl-catch-all-apply 'vla-put-freeze (list layObj :vlax-false))
                  )
                  (if (= (vla-get-layeron layObj) :vlax-false)
                    (vl-catch-all-apply 'vla-put-layeron (list layObj :vlax-true))
                  )
                  (if (= (vla-get-lock layObj) :vlax-true)
                    (vl-catch-all-apply 'vla-put-lock (list layObj :vlax-false))
                  )
                )
              )
            )
          )
          T
        )
        nil
      )
    )
    nil
  )
)

;; CadSetup:SetCurrentLayerSafe - Safely switches active layer (CLAYER)
;; Ensures layer exists, is thawed, turned ON, and unlocked before making current.
;; Falls back to layer "0" if missing.
(defun CadSetup:SetCurrentLayerSafe (layName / res)
  (if (and layName (= (type layName) 'STR) (> (strlen layName) 0))
    (progn
      (setq res (CadSetup:EnsureLayerReady layName))
      (if res
        (progn
          (setvar "CLAYER" layName)
          T
        )
        (progn
          (princ (strcat "\n[Notice]: Layer \"" layName "\" unavailable. Falling back CLAYER to \"0\"."))
          (setvar "CLAYER" "0")
          nil
        )
      )
    )
    nil
  )
)

;; ===========================================================================
;; LAYER LOCK STATE MANAGEMENT
;; ===========================================================================

;; CadSetup:UnlockAllLayers - Unlocks all currently locked layers in the active drawing
;; Returns a list of strings containing the names of layers that were previously locked.
(defun CadSetup:UnlockAllLayers ( / acadDoc layers lockedList layObj i count )
  (setq acadDoc (CadSetup:GetDoc)
        lockedList nil)
  (if acadDoc
    (progn
      (setq layers (vla-get-Layers acadDoc)
            count  (vla-get-Count layers)
            i      0)
      (while (< i count)
        (setq layObj (vla-Item layers i))
        (if (= (vla-get-Lock layObj) :vlax-true)
          (progn
            (setq lockedList (cons (vla-get-Name layObj) lockedList))
            (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
          )
        )
        (setq i (1+ i))
      )
    )
  )
  lockedList
)

;; CadSetup:RestoreLockedLayers - Restores locked state to a specified list of layer names
(defun CadSetup:RestoreLockedLayers (layerNames / acadDoc layers layObj)
  (if (and layerNames (listp layerNames))
    (progn
      (setq acadDoc (CadSetup:GetDoc))
      (if acadDoc
        (progn
          (setq layers (vla-get-Layers acadDoc))
          (foreach lName layerNames
            (if (and lName (= (type lName) 'STR) (tblsearch "LAYER" lName))
              (vl-catch-all-apply
                (function
                  (lambda ()
                    (setq layObj (vla-Item layers lName))
                    (if layObj (vla-put-Lock layObj :vlax-true))
                  )
                )
              )
            )
          )
        )
      )
      T
    )
    nil
  )
)

;; ===========================================================================
;; ENTITY LAYER REASSIGNMENT ENGINE
;; ===========================================================================

;; CadSetup:AssignEntitiesToLayer - Assigns selected entities (ss or list of enames) to a target layer.
;; Unlocks target layer if locked, handles locked source layers, preserves CLAYER, retains active selection.
;; Parameters:
;;   ss      : Selection set (pickset) or list of enames
;;   layName : Target layer name string (e.g. "R-LINE-VISB", "01-HELP-LINE", "R-MAT-WOOD-SOLID")
;; Returns integer count of modified entities, or nil on failure.
(defun CadSetup:AssignEntitiesToLayer (ss layName / *error* acadApp doc count hatchCount i ent obj res ssRet
                                                    dbRow hPat hScl doAutoHatch hObj)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*")))
      (princ (strcat "\n[AssignLayer] Error: " msg))
    )
    (princ)
  )

  (if (and ss layName (= (type layName) 'STR) (> (strlen layName) 0))
    (progn
      ;; Ensure layer exists (load from DB if defined in Db_Layers.lsp)
      (if (not (tblsearch "LAYER" layName))
        (if (boundp 'CadSetup:EnsureLayerFromDb)
          (CadSetup:EnsureLayerFromDb layName)
        )
      )
      (if (not (tblsearch "LAYER" layName))
        (progn
          (princ (strcat "\n[AssignLayer] Error: Target layer \"" layName "\" unavailable."))
          nil
        )
        (progn
          ;; Ensure target layer is ready (thawed, turned ON, unlocked)
          (if (boundp 'CadSetup:EnsureLayerReady)
            (CadSetup:EnsureLayerReady layName)
          )

          ;; Check if target layer has an auto-hatch definition in Db_Layers.lsp
          (setq dbRow (if (boundp 'CadSetup:GetLayerData) (CadSetup:GetLayerData layName) nil))
          (if (null dbRow)
            (setq dbRow (assoc (strcase layName) (if (boundp '*CadSetup-Layers-Data*) *CadSetup-Layers-Data* nil)))
          )
          (setq hPat (if (and dbRow (nth 6 dbRow)) (vl-princ-to-string (nth 6 dbRow)) "NONE")
                hScl (if (and dbRow (numberp (nth 7 dbRow))) (nth 7 dbRow) 1.0))

          (setq doAutoHatch (and (boundp '*CadSetup-AutoHatch-Enabled*)
                                 *CadSetup-AutoHatch-Enabled*
                                 hPat
                                 (/= (strcase hPat) "NONE")
                                 (/= hPat "")))

          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          (setq count      0
                hatchCount 0
                i          0
                acadApp    (vlax-get-acad-object)
                doc        (if acadApp (vla-get-activedocument acadApp)))

          (cond
            ((= (type ss) 'PICKSET)
             (while (< i (sslength ss))
               (setq ent (ssname ss i))
               (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
               (if (and (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
                 (progn
                   (setq res (vl-catch-all-apply 'vla-put-layer (list obj layName)))
                   (if (vl-catch-all-error-p res)
                     (progn
                       (if (boundp 'CadSetup:EnsureLayerReady)
                         (CadSetup:EnsureLayerReady (cdr (assoc 8 (entget ent))))
                       )
                       (vl-catch-all-apply 'vla-put-layer (list obj layName))
                     )
                   )
                   (setq count (1+ count))

                   ;; Auto-hatch closed boundaries if enabled
                   (if (and doAutoHatch (boundp 'CadSetup:HatchBoundaryWithMaterial))
                     (if (setq hObj (CadSetup:HatchBoundaryWithMaterial obj layName))
                       (setq hatchCount (1+ hatchCount))
                     )
                   )
                 )
               )
               (setq i (1+ i))
             )
            )
            ((listp ss)
             (foreach ent ss
               (if (= (type ent) 'ENAME)
                 (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                 (if (= (type ent) 'VLA-OBJECT) (setq obj ent) (setq obj nil))
               )
               (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
                 (progn
                   (setq res (vl-catch-all-apply 'vla-put-layer (list obj layName)))
                   (if (vl-catch-all-error-p res)
                     (progn
                       (if (and (= (type ent) 'ENAME) (boundp 'CadSetup:EnsureLayerReady))
                         (CadSetup:EnsureLayerReady (cdr (assoc 8 (entget ent))))
                       )
                       (vl-catch-all-apply 'vla-put-layer (list obj layName))
                     )
                   )
                   (setq count (1+ count))

                   ;; Auto-hatch closed boundaries if enabled
                   (if (and doAutoHatch (boundp 'CadSetup:HatchBoundaryWithMaterial))
                     (if (setq hObj (CadSetup:HatchBoundaryWithMaterial obj layName))
                       (setq hatchCount (1+ hatchCount))
                     )
                   )
                 )
               )
             )
            )
          )

          ;; Retain selection for follow-up commands (Move, Copy, Scale, etc.)
          (cond
            ((= (type ss) 'PICKSET)
             (sssetfirst nil ss))
            ((listp ss)
             (setq ssRet (ssadd))
             (foreach ent ss
               (if (= (type ent) 'ENAME) (ssadd ent ssRet))
             )
             (if (> (sslength ssRet) 0) (sssetfirst nil ssRet))
            )
          )

          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          (if (> hatchCount 0)
            (princ (strcat "\n[OK] " (itoa count) " object(s) assigned to \"" layName "\". "
                           (itoa hatchCount) " closed boundary(ies) auto-hatched with " hPat " (Scale " (rtos hScl 2 2) ")."))
            (princ (strcat "\n[OK] " (itoa count) " object(s) assigned to layer: \"" layName "\"."))
          )
          count
        )
      )
    )
    nil
  )
)

;;; ===========================================================================
;;; LAYER 0 & BYLAYER NORMALIZATION ENGINE
;;; ===========================================================================

;; CadSetup:NormalizeToLayer0ByLayer - Deep normalizer to Layer 0 & ByLayer
;; Parameters:
;;   ss         : Selection set (pickset) or list of enames / vla-objects
;;   deepBlocks : Boolean (T = deeply normalize nested entities in block definitions)
;; Returns integer count of modified top-level entities, or 0 on failure.
(defun CadSetup:NormalizeToLayer0ByLayer (ss deepBlocks /
                                         *error* acadApp doc blocks processedBlocks
                                         count i ent obj res ssRet atts
                                         ResetObjProps CleanBlockDef)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*")))
      (princ (strcat "\n[NormalizeToLayer0] Error: " msg))
    )
    (princ)
  )

  (if (null ss)
    0
    (progn
      ;; Ensure Layer 0 exists, is thawed, ON, and unlocked
      (if (boundp 'CadSetup:EnsureLayerReady)
        (CadSetup:EnsureLayerReady "0")
      )

      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

      (setq count           0
            i               0
            processedBlocks nil
            acadApp         (if (boundp 'CadSetup:GetAcad) (CadSetup:GetAcad) (vlax-get-acad-object))
            doc             (if (boundp 'CadSetup:GetDoc)  (CadSetup:GetDoc)  (if acadApp (vla-get-activedocument acadApp)))
            blocks          (if doc (vla-get-blocks doc) nil))

      ;; Local function: Reset all standard properties of a VLA entity to Layer 0 & ByLayer
      (defun ResetObjProps (o / resPut)
        (if (and o (not (vl-catch-all-error-p o)) (= (type o) 'VLA-OBJECT))
          (progn
            ;; Target Layer: "0"
            (setq resPut (vl-catch-all-apply 'vla-put-layer (list o "0")))
            (if (vl-catch-all-error-p resPut)
              (progn
                (if (and (vlax-property-available-p o 'Layer) (boundp 'CadSetup:EnsureLayerReady))
                  (CadSetup:EnsureLayerReady (vla-get-layer o))
                )
                (vl-catch-all-apply 'vla-put-layer (list o "0"))
              )
            )
            ;; Color: 256 (acByLayer)
            (vl-catch-all-apply 'vla-put-color (list o 256))
            ;; Linetype: "ByLayer"
            (vl-catch-all-apply 'vla-put-linetype (list o "ByLayer"))
            ;; Lineweight: -1 (acLnWtByLayer)
            (if (vlax-property-available-p o 'Lineweight)
              (vl-catch-all-apply 'vla-put-lineweight (list o -1))
            )
            ;; Linetype Scale: 1.0 (default linescale)
            (if (vlax-property-available-p o 'LinetypeScale)
              (vl-catch-all-apply 'vla-put-linetypescale (list o 1.0))
            )
            ;; Global Width: 0.0 (default polyline width)
            (if (vlax-property-available-p o 'ConstantWidth)
              (progn
                (setq resPut (vl-catch-all-apply 'vla-put-constantwidth (list o 0.0)))
                (if (vl-catch-all-error-p resPut)
                  (vl-catch-all-apply
                    '(lambda ( / coords n )
                       (setq coords (vlax-get o 'Coordinates))
                       (if coords
                         (progn
                           (setq n 0)
                           (while (< n (/ (length coords) 2))
                             (vl-catch-all-apply 'vla-setwidth (list o n 0.0 0.0))
                             (setq n (1+ n))
                           )
                         )
                       )
                     )
                  )
                )
              )
            )
            ;; Heavy 2D Polyline width reset (AcDb2dPolyline)
            (if (= (vla-get-objectname o) "AcDb2dPolyline")
              (progn
                (vl-catch-all-apply 'vla-put-defaultstartwidth (list o 0.0))
                (vl-catch-all-apply 'vla-put-defaultendwidth (list o 0.0))
                (vlax-for vtx o
                  (if (= (vla-get-objectname vtx) "AcDb2dVertex")
                    (progn
                      (vl-catch-all-apply 'vla-put-startwidth (list vtx 0.0))
                      (vl-catch-all-apply 'vla-put-endwidth (list vtx 0.0))
                    )
                  )
                )
              )
            )
            ;; Transparency: "ByLayer"
            (if (vlax-property-available-p o 'Transparency)
              (vl-catch-all-apply 'vla-put-transparency (list o "ByLayer"))
            )
            ;; PlotStyleName: "ByLayer" (safe catch for CTB mode)
            (if (vlax-property-available-p o 'PlotStyleName)
              (vl-catch-all-apply 'vla-put-plotstylename (list o "ByLayer"))
            )
            ;; Material: "ByLayer"
            (if (vlax-property-available-p o 'Material)
              (vl-catch-all-apply 'vla-put-material (list o "ByLayer"))
            )
            ;; Thickness: 0.0 (default 2D extrusion)
            (if (vlax-property-available-p o 'Thickness)
              (vl-catch-all-apply 'vla-put-thickness (list o 0.0))
            )
            T
          )
          nil
        )
      )

      ;; Local recursive function: Recursively clean block definitions and nested sub-entities
      (defun CleanBlockDef (bName / blkDef subObj subName effName)
        (if (and bName
                 (= (type bName) 'STR)
                 (> (strlen bName) 0)
                 blocks
                 (not (member (strcase bName) processedBlocks)))
          (progn
            (setq processedBlocks (cons (strcase bName) processedBlocks))
            (setq blkDef (vl-catch-all-apply 'vla-item (list blocks bName)))
            (if (and (not (vl-catch-all-error-p blkDef)) blkDef)
              (vlax-for subObj blkDef
                (ResetObjProps subObj)
                (setq subName (vla-get-objectname subObj))
                (if (= subName "AcDbBlockReference")
                  (progn
                    (if (vlax-property-available-p subObj 'effectivename)
                      (setq effName (vla-get-effectivename subObj))
                      (setq effName (vla-get-name subObj))
                    )
                    (if effName (CleanBlockDef effName))
                    (CleanBlockDef (vla-get-name subObj))
                  )
                )
              )
            )
          )
        )
      )

      ;; Process selection set
      (cond
        ((= (type ss) 'PICKSET)
         (while (< i (sslength ss))
           (setq ent (ssname ss i))
           (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
           (if (and (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
             (progn
               (if (ResetObjProps obj)
                 (setq count (1+ count))
               )
               ;; Reset block attributes if block reference
               (if (and (= (vla-get-objectname obj) "AcDbBlockReference")
                        (= (vla-get-hasattributes obj) :vlax-true))
                 (progn
                   (setq atts (vl-catch-all-apply 'vlax-invoke (list obj 'getattributes)))
                   (if (and (not (vl-catch-all-error-p atts)) (listp atts))
                     (foreach att atts (ResetObjProps att))
                   )
                 )
               )
               ;; Deep recursive cleaning of block definitions
               (if (and deepBlocks (= (vla-get-objectname obj) "AcDbBlockReference"))
                 (progn
                   (if (vlax-property-available-p obj 'effectivename)
                     (CleanBlockDef (vla-get-effectivename obj))
                   )
                   (CleanBlockDef (vla-get-name obj))
                 )
               )
             )
           )
           (setq i (1+ i))
         )
        )
        ((listp ss)
         (foreach ent ss
           (if (= (type ent) 'ENAME)
             (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
             (if (= (type ent) 'VLA-OBJECT) (setq obj ent) (setq obj nil))
           )
           (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
             (progn
               (if (ResetObjProps obj)
                 (setq count (1+ count))
               )
               (if (and (= (vla-get-objectname obj) "AcDbBlockReference")
                        (= (vla-get-hasattributes obj) :vlax-true))
                 (progn
                   (setq atts (vl-catch-all-apply 'vlax-invoke (list obj 'getattributes)))
                   (if (and (not (vl-catch-all-error-p atts)) (listp atts))
                     (foreach att atts (ResetObjProps att))
                   )
                 )
               )
               (if (and deepBlocks (= (vla-get-objectname obj) "AcDbBlockReference"))
                 (progn
                   (if (vlax-property-available-p obj 'effectivename)
                     (CleanBlockDef (vla-get-effectivename obj))
                   )
                   (CleanBlockDef (vla-get-name obj))
                 )
               )
             )
           )
         )
        )
      )

      ;; Regenerate viewports if any block definitions were modified
      (if (and doc processedBlocks (> (length processedBlocks) 0))
        (vl-catch-all-apply 'vla-regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
      )

      ;; Retain selection for follow-up commands (Move, Copy, Scale, etc.)
      (cond
        ((= (type ss) 'PICKSET)
         (sssetfirst nil ss))
        ((listp ss)
         (setq ssRet (ssadd))
         (foreach ent ss
           (if (= (type ent) 'ENAME) (ssadd ent ssRet))
         )
         (if (> (sslength ssRet) 0) (sssetfirst nil ssRet))
        )
      )

      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

      (princ (strcat "\n[L0] " (itoa count) " object(s) reset to Layer \"0\" with properties set to ByLayer."))
      (if (and processedBlocks (> (length processedBlocks) 0))
        (princ (strcat "\n[L0] " (itoa (length processedBlocks)) " block definition(s) deeply normalized."))
      )
      count
    )
  )
)

(if *CadSetup-Debug*
  (princ "\n[Helpers/Help_Layers.lsp] Safe Layer & Linetype management loaded.")
)
(princ)
