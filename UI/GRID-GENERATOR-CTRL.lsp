;;; ==========================================================================
;;; GRID-GENERATOR-CTRL.lsp - Pure DCL Controller for Structural Grid Dialog
;;; Layer: UI (Level 4)
;;; ==========================================================================

(vl-load-com)

;; Global single-line and grid session defaults
(if (null *GL-SINGLE-TAG*) (setq *GL-SINGLE-TAG* "1"))
(if (null *GL-BUBBLE-RAD*) (setq *GL-BUBBLE-RAD* 450.0))
(if (null *GL-GRID-EXT*)   (setq *GL-GRID-EXT* 1000.0))
(if (null *GL-TEXT-HT*)    (setq *GL-TEXT-HT* 300.0))
(if (null *GL-BUBBLE-POS*) (setq *GL-BUBBLE-POS* "End"))

;; CadSetup:ShowGridGeneratorDialog - Pure DCL modal controller for grid parameters.
;; Returns (:single), (:grid strX strXTag strY strYTag popBubble bubbleRad gridExt textHt bayDims totalDims dimOff), or nil.
(defun CadSetup:ShowGridGeneratorDialog ( / *error* dclPath dclId act
                                            strX strXTag strY strYTag
                                            popBubble bubbleRad gridExt textHt
                                            bayDims totalDims dimOff )
  (defun *error* (msg)
    (if (and dclId (>= dclId 0))
      (vl-catch-all-apply 'unload_dialog (list dclId))
    )
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[GL Error]: " msg))
    )
    (princ)
  )

  (setq dclPath (if (fboundp 'CadSetup:ResolveUiPath)
                  (CadSetup:ResolveUiPath "GRID-GENERATOR.dcl")
                  (findfile "GRID-GENERATOR.dcl")))

  (if (or (null dclPath) (not (findfile dclPath)))
    (progn
      (princ "\n[GL Error]: GRID-GENERATOR.dcl not found in UI/ directory.")
      nil
    )
    (progn
      (setq dclId (load_dialog dclPath))
      (if (or (null dclId) (< dclId 0) (not (new_dialog "grid_system_dialog" dclId)))
        (progn
          (if (and dclId (>= dclId 0)) (unload_dialog dclId))
          (princ "\n[GL Error]: Failed to initialize grid_system_dialog.")
          nil
        )
        (progn
          ;; Initialize Pop-up list for bubble positions
          (start_list "pop_bubble_pos")
          (mapcar 'add_list '("0. Both Ends (Top/Bottom & Left/Right)"
                              "1. Top & Left Only"
                              "2. Bottom & Right Only"
                              "3. None (Lines Only)"))
          (end_list)

          ;; Fixed Sensible Defaults
          (set_tile "eb_x_spacings" "4*6000")
          (set_tile "eb_x_tag"      "1")
          (set_tile "eb_y_spacings" "3*5000")
          (set_tile "eb_y_tag"      "A")
          (set_tile "pop_bubble_pos"
            (cond
              ((= *GL-BUBBLE-POS* "Both")  "0")
              ((= *GL-BUBBLE-POS* "Start") "1")
              ((= *GL-BUBBLE-POS* "End")   "2")
              ((= *GL-BUBBLE-POS* "None")  "3")
              (t "0")
            )
          )
          (set_tile "eb_bubble_rad"  (rtos *GL-BUBBLE-RAD* 2 1))
          (set_tile "eb_grid_ext"    (rtos *GL-GRID-EXT* 2 1))
          (set_tile "eb_text_height" (rtos *GL-TEXT-HT* 2 1))
          (set_tile "tog_bay_dims"   "1")
          (set_tile "tog_total_dims" "1")
          (set_tile "eb_dim_offset"  "1200")

          ;; Button Handlers
          (action_tile "btn_single" "(done_dialog 2)")
          (action_tile "cancel"     "(done_dialog 0)")
          (action_tile "accept"
            "(progn
               (setq strX       (get_tile \"eb_x_spacings\")
                     strXTag    (get_tile \"eb_x_tag\")
                     strY       (get_tile \"eb_y_spacings\")
                     strYTag    (get_tile \"eb_y_tag\")
                     popBubble  (atoi (get_tile \"pop_bubble_pos\"))
                     bubbleRad  (distof (get_tile \"eb_bubble_rad\"))
                     gridExt    (distof (get_tile \"eb_grid_ext\"))
                     textHt     (distof (get_tile \"eb_text_height\"))
                     bayDims    (atoi (get_tile \"tog_bay_dims\"))
                     totalDims  (atoi (get_tile \"tog_total_dims\"))
                     dimOff     (distof (get_tile \"eb_dim_offset\")))
               (done_dialog 1)
             )"
          )

          (setq act (start_dialog))
          (unload_dialog dclId)

          (cond
            ((= act 1)
             (list :grid strX strXTag strY strYTag popBubble bubbleRad gridExt textHt bayDims totalDims dimOff))
            ((= act 2)
             (list :single))
            (t nil)
          )
        )
      )
    )
  )
)

(if *CadSetup-Debug*
  (princ "\n[UI/GRID-GENERATOR-CTRL.lsp] Grid Generator UI controller loaded.")
)
(princ)
