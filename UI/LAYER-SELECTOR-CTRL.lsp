;;; ==========================================================================
;;; LAYER-SELECTOR-CTRL.lsp - Pure DCL Controller for Unified Layer Selector
;;; Layer: UI (Level 4)
;;; ==========================================================================

(vl-load-com)

;; Ensure AutoHatch toggle global is initialized when UI loads standalone
(if (not (boundp '*CadSetup-AutoHatch-Enabled*))
  (setq *CadSetup-AutoHatch-Enabled* T)
)

;; Snapshot master layers data on first load for 'Reset to DB Defaults' feature
(if (and (boundp '*CadSetup-Layers-Data*) (not (boundp '*CadSetup-Master-Layers-Backup*)))
  (setq *CadSetup-Master-Layers-Backup* *CadSetup-Layers-Data*)
)

;; CadSetup:GetLoadedLinetypes - Returns sorted list of all linetypes currently loaded in the drawing
(defun CadSetup:GetLoadedLinetypes ( / ltEntry ltList )
  (setq ltList nil)
  (setq ltEntry (tblnext "LTYPE" t))
  (while ltEntry
    (setq ltList (cons (cdr (assoc 2 ltEntry)) ltList))
    (setq ltEntry (tblnext "LTYPE" nil))
  )
  (if ltList (acad_strlsort ltList) '("Continuous"))
)

;; CadSetup:SanitizeText - Replaces unicode dashes or common ANSI corruptions with clean ASCII
(defun CadSetup:SanitizeText (str / res)
  (if (or (null str) (= str ""))
    ""
    (progn
      (setq res str)
      (while (vl-string-search "—" res) (setq res (vl-string-subst " - " "—" res)))
      (while (vl-string-search "–" res) (setq res (vl-string-subst " - " "–" res)))
      (while (vl-string-search "â€“" res) (setq res (vl-string-subst " - " "â€“" res)))
      (while (vl-string-search "â€”" res) (setq res (vl-string-subst " - " "â€”" res)))
      (while (vl-string-search "Â°" res) (setq res (vl-string-subst " deg" "Â°" res)))
      (while (vl-string-search "°" res) (setq res (vl-string-subst " deg" "°" res)))
      res
    )
  )
)

;; CadSetup:WrapText3Lines - Breaks a string into up to 3 lines at word boundaries
(defun CadSetup:WrapText3Lines (str maxLen / words curLine lineList pos w)
  (setq str (CadSetup:SanitizeText str))
  (if (or (null str) (= str ""))
    '("-" " " " ")
    (progn
      (setq words nil)
      (while (and str (/= str ""))
        (setq pos (vl-string-search " " str))
        (if pos
          (progn
            (setq w (substr str 1 pos))
            (if (> (strlen w) 0) (setq words (cons w words)))
            (setq str (substr str (+ pos 2)))
          )
          (progn
            (if (> (strlen str) 0) (setq words (cons str words)))
            (setq str nil)
          )
        )
      )
      (setq words (reverse words))
      (setq lineList nil
            curLine  "")
      (foreach w words
        (if (= curLine "")
          (setq curLine w)
          (if (<= (+ (strlen curLine) 1 (strlen w)) maxLen)
            (setq curLine (strcat curLine " " w))
            (progn
              (setq lineList (cons curLine lineList))
              (setq curLine w)
            )
          )
        )
      )
      (if (/= curLine "") (setq lineList (cons curLine lineList)))
      (setq lineList (reverse lineList))
      (list
        (if (>= (length lineList) 1) (nth 0 lineList) "-")
        (if (>= (length lineList) 2) (nth 1 lineList) " ")
        (if (>= (length lineList) 3) (nth 2 lineList) " ")
      )
    )
  )
)

;; CadSetup:UpdateLayerDataInMemory - Modifies hatch/transparency specs in *CadSetup-Layers-Data*
(defun CadSetup:UpdateLayerDataInMemory (lName newPat newScl newRot newTrans / oldRow newRow)
  (if (boundp '*CadSetup-Layers-Data*)
    (progn
      (setq oldRow (assoc (strcase lName) *CadSetup-Layers-Data*))
      (if oldRow
        (progn
          (setq newRow (list
            (nth 0 oldRow)
            (nth 1 oldRow)
            (nth 2 oldRow)
            (nth 3 oldRow)
            (nth 4 oldRow)
            (nth 5 oldRow)
            (if newPat newPat (nth 6 oldRow))
            (if (numberp newScl) newScl (nth 7 oldRow))
            (if (numberp newRot) newRot (nth 8 oldRow))
            (if (numberp newTrans) newTrans (nth 9 oldRow))
            (nth 10 oldRow)
            (nth 11 oldRow)
          ))
          (setq *CadSetup-Layers-Data*
            (mapcar
              (function (lambda (r) (if (= (strcase (car r)) (strcase lName)) newRow r)))
              *CadSetup-Layers-Data*
            )
          )
        )
      )
    )
  )
)

;; CadSetup:ShowLayerSelectorDialog - Pure DCL controller for Unified Layer Selector.
;; Returns (list actionKeyword selLayer pendingTransMap) or nil if DCL failed to open.
(defun CadSetup:ShowLayerSelectorDialog (filterPattern dialogTitle defaultTool showHatch matchingLayers isAssignMode /
                                         *error* dclPath dclId act
                                         acadApp acadDoc layersColl
                                         selIdx selLayer layObj curCol
                                         curTrans curHPat curHScl curHRot
                                         pendingTransMap ltList lwLabels lwValues
                                         updateDetails newCol selLtypeIdx selLwIdx
                                         rawVal rawScl defRow defCol defLt defLw
                                         defPlot defPat defScl defRot defTrans
                                         toolStr actionKw)
  (defun *error* (msg)
    (if (and dclId (>= dclId 0))
      (vl-catch-all-apply 'unload_dialog (list dclId))
    )
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[UDLS Dialog Error]: " msg))
    )
    (princ)
  )

  (setq dclPath (if (fboundp 'CadSetup:ResolveUiPath)
                  (CadSetup:ResolveUiPath "UNIFIED-LAYER-SELECTOR.dcl")
                  (findfile "UNIFIED-LAYER-SELECTOR.dcl")))

  (if (or (null dclPath) (not (findfile dclPath)))
    (progn
      (princ "\n[UDLS Error]: UNIFIED-LAYER-SELECTOR.dcl not found in UI/ directory.")
      nil
    )
    (progn
      (setq dclId (load_dialog dclPath))
      (if (or (null dclId) (< dclId 0) (not (new_dialog "unified_layer_selector_dialog" dclId)))
        (progn
          (if (and dclId (>= dclId 0)) (unload_dialog dclId))
          (princ "\n[UDLS Error]: Failed to initialize unified_layer_selector_dialog.")
          nil
        )
        (progn
          (setq acadApp         (vlax-get-acad-object)
                acadDoc         (vla-get-activedocument acadApp)
                layersColl      (vla-get-layers acadDoc)
                pendingTransMap nil)

          (setq lwLabels '("Default (-3)" "0.00 mm (0)" "0.05 mm (5)" "0.09 mm (9)"
                           "0.13 mm (13)" "0.15 mm (15)" "0.18 mm (18)" "0.20 mm (20)"
                           "0.25 mm (25)" "0.30 mm (30)" "0.35 mm (35)" "0.40 mm (40)"
                           "0.50 mm (50)" "0.60 mm (60)" "0.70 mm (70)" "0.80 mm (80)"
                           "0.90 mm (90)" "1.00 mm (100)" "1.20 mm (120)"))
          (setq lwValues '(-3 0 5 9 13 15 18 20 25 30 35 40 50 60 70 80 90 100 120))
          (setq ltList (CadSetup:GetLoadedLinetypes))

          ;; Configure list box label
          (set_tile "box_layers_list"
            (if isAssignMode
              (strcat "Assign to Selection (" filterPattern ")")
              (strcat "Available Layers (" filterPattern ")")
            )
          )

          ;; Populate lists
          (start_list "lst_layers")
          (mapcar 'add_list matchingLayers)
          (end_list)

          (start_list "pop_layer_ltype")
          (mapcar 'add_list ltList)
          (end_list)

          (start_list "pop_layer_lweight")
          (mapcar 'add_list lwLabels)
          (end_list)

          ;; Selection state initialization
          (setq selIdx 0)
          (if (and (boundp '*WF-LAYER-RL*) *WF-LAYER-RL* (vl-position *WF-LAYER-RL* matchingLayers))
            (setq selIdx (vl-position *WF-LAYER-RL* matchingLayers))
          )
          (setq selLayer (nth selIdx matchingLayers))
          (set_tile "lst_layers" (itoa selIdx))

          ;; Details Updater Subroutine
          (defun updateDetails (layName / obj cVal ltp lwt plt dbRow desc swW swH posLtp posLwt descLines pendT)
            (setq obj (vl-catch-all-apply 'vla-item (list layersColl layName)))
            (if (and (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
              (progn
                (setq layObj obj)
                (setq cVal (abs (vla-get-color layObj)))
                (setq curCol cVal)
                (setq ltp (vla-get-linetype layObj))
                (setq lwt (vla-get-lineweight layObj))
                (setq plt (= (vla-get-plottable layObj) :vlax-true))

                ;; Render Color Swatch
                (setq swW (dimx_tile "img_color_swatch")
                      swH (dimy_tile "img_color_swatch"))
                (start_image "img_color_swatch")
                (fill_image 0 0 swW swH cVal)
                (end_image)

                ;; Update textual tiles
                (set_tile "txt_layer_name" (strcat "Layer: " layName))
                (set_tile "txt_layer_color" (strcat "Color: " (itoa cVal) " (ACI)"))

                ;; Match and set Linetype popup
                (setq posLtp (vl-position (strcase ltp) (mapcar 'strcase ltList)))
                (if posLtp (set_tile "pop_layer_ltype" (itoa posLtp)))

                ;; Match and set Lineweight popup
                (setq posLwt (vl-position lwt lwValues))
                (if (null posLwt) (setq posLwt 0))
                (set_tile "pop_layer_lweight" (itoa posLwt))

                ;; Set Plottable toggle
                (set_tile "tog_layer_plot" (if plt "1" "0"))

                ;; Query in-memory and static Db_Layers specs
                (setq dbRow (if (boundp 'CadSetup:GetLayerData) (CadSetup:GetLayerData layName) nil))
                (if (null dbRow)
                  (setq dbRow (assoc (strcase layName) (if (boundp '*CadSetup-Layers-Data*) *CadSetup-Layers-Data* nil)))
                )
                (if dbRow
                  (progn
                    (setq curHPat (if (nth 6 dbRow) (vl-princ-to-string (nth 6 dbRow)) "NONE")
                          curHScl (if (numberp (nth 7 dbRow)) (nth 7 dbRow) 1.0)
                          curHRot (if (numberp (nth 8 dbRow)) (nth 8 dbRow) 0.0)
                          curTrans (if (numberp (nth 9 dbRow)) (nth 9 dbRow) 0)
                          desc (if (nth 11 dbRow) (vl-princ-to-string (nth 11 dbRow)) ""))
                  )
                  (progn
                    (setq curHPat "NONE" curHScl 1.0 curHRot 0.0 curTrans 0 desc "Custom Project Layer")
                  )
                )

                ;; Check if transparency was edited in pending map
                (setq pendT (assoc layName pendingTransMap))
                (if pendT (setq curTrans (cdr pendT)))

                ;; Populate Hatch & Transparency tiles
                (set_tile "eb_layer_trans" (itoa curTrans))
                (set_tile "eb_hatch_pat" curHPat)
                (set_tile "eb_hatch_scl" (rtos curHScl 2 2))
                (set_tile "eb_hatch_rot" (rtos curHRot 2 1))

                ;; 3-Line Word-Wrapped Description
                (setq descLines (CadSetup:WrapText3Lines desc 52))
                (set_tile "txt_layer_desc1" (nth 0 descLines))
                (set_tile "txt_layer_desc2" (nth 1 descLines))
                (set_tile "txt_layer_desc3" (nth 2 descLines))
              )
            )
          )

          ;; Initial display population
          (updateDetails selLayer)

          ;; Configure Hatch specifications & Smart Auto-Hatch
          (if showHatch
            (progn
              (mode_tile "eb_hatch_pat" 0)
              (mode_tile "eb_hatch_scl" 0)
              (mode_tile "eb_hatch_rot" 0)
              (mode_tile "tog_auto_hatch" 0)
              (set_tile "tog_auto_hatch" (if *CadSetup-AutoHatch-Enabled* "1" "0"))
            )
            (progn
              (mode_tile "eb_hatch_pat" 1)
              (mode_tile "eb_hatch_scl" 1)
              (mode_tile "eb_hatch_rot" 1)
              (mode_tile "tog_auto_hatch" 1)
            )
          )

          ;; Configure Action Buttons based on defaultTool / isAssignMode
          ;; In non-assign mode, all 3 action buttons (PL, REC, Make Current) stay enabled;
          ;; defaultTool controls initial button focus and double-click action.
          (setq toolStr (if defaultTool (strcase (vl-princ-to-string (if (listp defaultTool) (car defaultTool) defaultTool))) ""))
          (cond
            (isAssignMode
             (mode_tile "btn_draw_pl" 1)
             (mode_tile "btn_draw_rec" 1)
             (set_tile "btn_current" "Assign to Selection")
             (mode_tile "btn_current" 0)
             (mode_tile "btn_current" 2)
            )
            ((or (= toolStr "PL") (= toolStr "POLYLINE") (= toolStr ":TOOL-PL"))
             (set_tile "btn_current" "Make Current Only")
             (mode_tile "btn_draw_pl" 0)
             (mode_tile "btn_draw_rec" 0)
             (mode_tile "btn_current" 0)
             (mode_tile "btn_draw_pl" 2)
            )
            ((or (= toolStr "REC") (= toolStr "RECTANGLE") (= toolStr ":TOOL-REC"))
             (set_tile "btn_current" "Make Current Only")
             (mode_tile "btn_draw_pl" 0)
             (mode_tile "btn_draw_rec" 0)
             (mode_tile "btn_current" 0)
             (mode_tile "btn_draw_rec" 2)
            )
            ((or (= toolStr "NONE") (= toolStr "CURRENT") (= toolStr ":CURRENT") (= toolStr ":TOOL-CUR"))
             (set_tile "btn_current" "Make Current Only")
             (mode_tile "btn_draw_pl" 0)
             (mode_tile "btn_draw_rec" 0)
             (mode_tile "btn_current" 0)
             (mode_tile "btn_current" 2)
            )
            (t
             (set_tile "btn_current" "Make Current Only")
             (mode_tile "btn_draw_pl" 0)
             (mode_tile "btn_draw_rec" 0)
             (mode_tile "btn_current" 0)
            )
          )

          ;; Event Handlers
          (action_tile "tog_auto_hatch"
            "(setq *CadSetup-AutoHatch-Enabled* (= $value \"1\"))"
          )

          (action_tile "lst_layers"
            "(setq selIdx (atoi $value)
                   selLayer (nth selIdx matchingLayers))
             (updateDetails selLayer)
             (if (= $reason 4)
               (cond
                 (isAssignMode
                  (done_dialog 4))
                 ((or (= toolStr \"NONE\") (= toolStr \"CURRENT\") (= toolStr \":CURRENT\") (= toolStr \":TOOL-CUR\"))
                  (done_dialog 3))
                 ((or (= toolStr \"REC\") (= toolStr \"RECTANGLE\") (= toolStr \":TOOL-REC\"))
                  (done_dialog 2))
                 (t
                  (done_dialog 1))
               )
             )"
          )

          (action_tile "btn_edit_color"
            "(if layObj
               (progn
                 (setq newCol (acad_colordlg curCol nil))
                 (if (and newCol (numberp newCol))
                   (progn
                     (vla-put-color layObj newCol)
                     (setq curCol newCol)
                     (updateDetails selLayer)
                   )
                 )
               )
             )"
          )

          (action_tile "pop_layer_ltype"
            "(if layObj
               (progn
                 (setq selLtypeIdx (atoi $value))
                 (if (and (>= selLtypeIdx 0) (< selLtypeIdx (length ltList)))
                   (vl-catch-all-apply 'vla-put-linetype (list layObj (nth selLtypeIdx ltList)))
                 )
               )
             )"
          )

          (action_tile "pop_layer_lweight"
            "(if layObj
               (progn
                 (setq selLwIdx (atoi $value))
                 (if (and (>= selLwIdx 0) (< selLwIdx (length lwValues)))
                   (vl-catch-all-apply 'vla-put-lineweight (list layObj (nth selLwIdx lwValues)))
                 )
               )
             )"
          )

          (action_tile "tog_layer_plot"
            "(if layObj
               (vla-put-plottable layObj (if (= $value \"1\") :vlax-true :vlax-false))
             )"
          )

          (action_tile "eb_layer_trans"
            "(setq rawVal (atoi $value))
             (if (< rawVal 0) (setq rawVal 0))
             (if (> rawVal 90) (setq rawVal 90))
             (set_tile \"eb_layer_trans\" (itoa rawVal))
             (setq curTrans rawVal)
             (setq pendingTransMap (cons (cons selLayer curTrans)
                                         (vl-remove-if (function (lambda (x) (= (car x) selLayer))) pendingTransMap)))
             (CadSetup:UpdateLayerDataInMemory selLayer nil nil nil curTrans)"
          )

          (action_tile "eb_hatch_pat"
            "(setq curHPat (strcase (vl-string-trim \" \" $value)))
             (CadSetup:UpdateLayerDataInMemory selLayer curHPat nil nil nil)"
          )

          (action_tile "eb_hatch_scl"
            "(setq rawScl (distof $value))
             (if (and rawScl (> rawScl 0.0))
               (progn
                 (setq curHScl rawScl)
                 (CadSetup:UpdateLayerDataInMemory selLayer nil curHScl nil nil)
               )
               (set_tile \"eb_hatch_scl\" (rtos curHScl 2 2))
             )"
          )

          (action_tile "eb_hatch_rot"
            "(setq rawScl (distof $value))
             (if rawScl
               (progn
                 (setq curHRot rawScl)
                 (CadSetup:UpdateLayerDataInMemory selLayer nil nil curHRot nil)
               )
               (set_tile \"eb_hatch_rot\" (rtos curHRot 2 1))
             )"
          )

          (action_tile "btn_reset_defaults"
            "(if (boundp '*CadSetup-Master-Layers-Backup*)
               (setq defRow (assoc (strcase selLayer) *CadSetup-Master-Layers-Backup*))
               (setq defRow nil)
             )
             (if defRow
               (progn
                 (setq defCol   (if (numberp (nth 1 defRow)) (nth 1 defRow) 7)
                       defLt    (if (nth 3 defRow) (vl-princ-to-string (nth 3 defRow)) \"CONTINUOUS\")
                       defLw    (if (numberp (nth 4 defRow)) (nth 4 defRow) 25)
                       defPlot  (nth 5 defRow)
                       defPat   (if (nth 6 defRow) (vl-princ-to-string (nth 6 defRow)) \"NONE\")
                       defScl   (if (numberp (nth 7 defRow)) (nth 7 defRow) 1.0)
                       defRot   (if (numberp (nth 8 defRow)) (nth 8 defRow) 0.0)
                       defTrans (if (numberp (nth 9 defRow)) (nth 9 defRow) 0))

                 (if layObj
                   (progn
                     (vla-put-color layObj defCol)
                     (vl-catch-all-apply 'vla-put-linetype (list layObj defLt))
                     (vl-catch-all-apply 'vla-put-lineweight (list layObj defLw))
                     (vla-put-plottable layObj (if defPlot :vlax-true :vlax-false))
                   )
                 )
                 (setq curTrans defTrans)
                 (setq pendingTransMap (cons (cons selLayer curTrans)
                                             (vl-remove-if (function (lambda (x) (= (car x) selLayer))) pendingTransMap)))
                 (CadSetup:UpdateLayerDataInMemory selLayer defPat defScl defRot defTrans)
                 (updateDetails selLayer)
                 (princ (strcat \"\\n[UDLS] Reset \" selLayer \" to standard database defaults.\"))
               )
               (princ (strcat \"\\n[UDLS] No default definition found for \" selLayer))
             )"
          )

          (action_tile "btn_draw_pl" "(done_dialog 1)")
          (action_tile "btn_draw_rec" "(done_dialog 2)")
          (action_tile "btn_current"
            (if isAssignMode
              "(done_dialog 4)"
              "(done_dialog 3)"
            )
          )
          (action_tile "cancel" "(done_dialog 0)")

          (setq act (start_dialog))
          (unload_dialog dclId)

          (setq actionKw
            (cond
              ((= act 4) :assign)
              ((= act 1) :draw-pl)
              ((= act 2) :draw-rec)
              ((= act 3) :current)
              (t nil)
            )
          )
          (list actionKw selLayer pendingTransMap)
        )
      )
    )
  )
)

(if *CadSetup-Debug*
  (princ "\n[UI/LAYER-SELECTOR-CTRL.lsp] Unified Layer Selector UI controller loaded.")
)
(princ)
