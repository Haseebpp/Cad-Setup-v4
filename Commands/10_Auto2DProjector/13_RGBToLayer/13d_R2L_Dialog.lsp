;;; ============================================================================
;;; 13d_R2L_Dialog.lsp - Runtime Temp DCL Preview, Paste & Hatch Settings Dialog
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Requires : 13a..13c
;;; ============================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 3. DCL PREVIEW, PASTE & HATCH SETTINGS DIALOG (SELF-CONTAINED TEMP DCL)
;;; --------------------------------------------------------------------------

;; _R2L:WriteTempDcl - Writes temporary DCL dialog file for STANDALONE or STAGE mode
(defun _R2L:WriteTempDcl (mode / isStage dclPath fh titleLbl okLbl stepDesc btnRow)
  (setq isStage  (eq mode 'STAGE)
        dclPath  (_R2L:TrackTempFile (vl-filename-mktemp "r2l_ui_" nil ".dcl"))
        titleLbl (if isStage
                   "Auto2DProjector - RGB to Layer Staging Table (A2S / A2S-R2L)"
                   "RGB to Layer Sync & Reassignment (RGB2LAYER / R2L)")
        okLbl    (if isStage "Apply" "Run")
        stepDesc (if isStage
                   "Places an editable MText ([ R2L SETTINGS ] + 12-col table) on A2D-STAGE; A2B reads & applies it automatically."
                   "Step 1: Sync ALL layers | Step 2: Relayer ALL elements | Step 3: Create HATCHes from Section & Elevation REGIONs."))
  (setq btnRow
    (if isStage
      (list
        "    : button {"
        "      key = \"accept\";"
        (strcat "      label = \"" okLbl "\";")
        "      is_default = true;"
        "      width = 16;"
        "    }"
        "    : button {"
        "      key = \"btn_skip\";"
        "      label = \"Skip\";"
        "      width = 16;"
        "    }"
        "    : button {"
        "      key = \"cancel\";"
        "      label = \"Cancel\";"
        "      is_cancel = true;"
        "      width = 16;"
        "    }"
      )
      (list
        "    : button {"
        "      key = \"accept\";"
        (strcat "      label = \"" okLbl "\";")
        "      is_default = true;"
        "      width = 16;"
        "    }"
        "    : button {"
        "      key = \"cancel\";"
        "      label = \"Cancel\";"
        "      is_cancel = true;"
        "      width = 16;"
        "    }"
      )
    )
  )
  (if (and dclPath (setq fh (open dclPath "w")))
    (progn
      (foreach ln
        (append
          (list
            "r2l_dialog : dialog {"
            (strcat "  label = \"" titleLbl "\";")
            "  : text {"
            "    key = \"lbl_status\";"
            "    width = 106;"
            "  }"
            "  : boxed_column {"
            "    label = \"Parsed Layer Specifications (LISP rows or Tab-Spaced rows)\";"
            "    : text {"
            "      key = \"lbl_header\";"
            "      fixed_width_font = true;"
            "      value = \"Layer Name                 | ACI | RGB             | Hatch Spec           | Step 1 Action\";"
            "    }"
            "    : list_box {"
            "      key = \"lst_layers\";"
            "      fixed_width_font = true;"
            "      width = 106;"
            "      height = 14;"
            "      allow_accept = false;"
            "    }"
            "    : row {"
            "      : button {"
            "        key = \"btn_paste\";"
            "        label = \"Paste from Clipboard\";"
            "        width = 22;"
            "      }"
            "      : button {"
            "        key = \"btn_notepad\";"
            "        label = \"Edit in Notepad...\";"
            "        width = 20;"
            "      }"
            "      : button {"
            "        key = \"btn_autofill\";"
            "        label = \"Auto-Fill Missing\";"
            "        width = 22;"
            "      }"
            "      : button {"
            "        key = \"btn_clear\";"
            "        label = \"Clear\";"
            "        width = 12;"
            "      }"
            "      spacer_1;"
            "    }"
            "  }"
            "  : boxed_column {"
            "    label = \"R2L Settings & Hatch Controllers\";"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_blocks\";"
            "        label = \"Include entities inside selected blocks (1 level)\";"
            "      }"
            "      : toggle {"
            "        key = \"chk_hatches\";"
            "        label = \"Create hatches from Section & Elevation regions\";"
            "      }"
            "      : popup_list {"
            "        key = \"pop_eprops\";"
            "        label = \"Entity Props:\";"
            "        edit_width = 12;"
            "      }"
            "    }"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_overwrite\";"
            "        label = \"Overwrite existing layer properties (unchecked = create missing layers only)\";"
            "      }"
            "    }"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_autofill\";"
            "        label = \"Auto-fill missing RGBs from Realistic DB on Run/Apply/A2B (works even on empty list)\";"
            "      }"
            "    }"
            "    : row {"
            "      : text {"
            "        label = \"RGB Merge Tolerance (0=Exact .. 60):\";"
            "        width = 36;"
            "        fixed_width = true;"
            "      }"
            "      : edit_box {"
            "        key = \"edt_rtol\";"
            "        edit_width = 4;"
            "        fixed_width = true;"
            "      }"
            "      : slider {"
            "        key = \"sld_rtol\";"
            "        min_value = 0;"
            "        max_value = 60;"
            "        small_increment = 1;"
            "        big_increment = 5;"
            "        width = 28;"
            "        fixed_width = true;"
            "      }"
            "      : text {"
            "        key = \"lbl_rtol_info\";"
            "        width = 32;"
            "      }"
            "    }"
            "    : row {"
            "      : toggle {"
            "        key = \"chk_ansi31\";"
            "        label = \"Auto-align ANSI31 hatches (tall = V / +45 deg, wide = H / -45 deg, square = ANSI37)\";"
            "      }"
            "    }"
            "    : row {"
            "      : edit_box {"
            "        key = \"edt_hscale\";"
            "        label = \"Hatch Scale Mult:\";"
            "        edit_width = 8;"
            "      }"
            "      : edit_box {"
            "        key = \"edt_htransp\";"
            "        label = \"Hatch Transp:\";"
            "        edit_width = 10;"
            "      }"
            "      : edit_box {"
            "        key = \"edt_hcolor\";"
            "        label = \"Hatch Color:\";"
            "        edit_width = 13;"
            "      }"
            "      : button {"
            "        key = \"btn_hcolor\";"
            "        label = \"Color...\";"
            "        width = 10;"
            "      }"
            "    }"
            "    : text {"
            "      key = \"lbl_hatch_info\";"
            "      width = 106;"
            "    }"
            "    : text {"
            (strcat "      value = \"" stepDesc "\";")
            "    }"
            "  }"
            "  spacer_1;"
            "  : row {"
            "    fixed_width = true;"
            "    alignment = centered;"
          )
          btnRow
          (list
            "  }"
            "}"
          )
        )
        (write-line ln fh)
      )
      (close fh)
      dclPath
    )
    nil
  )
)

;; _R2L:FormatPreviewHeading - Formats a semicolon comment category heading for the DCL list_box
(defun _R2L:FormatPreviewHeading (headingText / txt)
  (setq txt (if headingText (vl-princ-to-string headingText) ""))
  (if (> (strlen txt) 92)
    (setq txt (strcat (substr txt 1 89) "..."))
  )
  (strcat "=== " txt " ===")
)

;; _R2L:FormatPreviewRow - Formats one layer row for the fixed-width DCL list_box
(defun _R2L:FormatPreviewRow (row tag overwriteP / lName lAci rgbStr lHatch lHScale lHRot hatchDisp baseAction status)
  (setq lName      (nth 0 row)
        lAci       (nth 1 row)
        rgbStr     (nth 2 row)
        lHatch     (strcase (vl-string-trim " \t" (nth 7 row)))
        lHScale    (nth 8 row)
        lHRot      (nth 9 row)
        hatchDisp  (cond
                     ((or (= lHatch "") (= lHatch "NONE")) "NONE (-> SOLID)")
                     ((= lHatch "SOLID") "SOLID")
                     (T (strcat lHatch " S:" (rtos lHScale 2 1)
                                (if (/= lHRot 0.0) (strcat " R:" (rtos lHRot 2 0)) ""))))
        baseAction (if (tblsearch "LAYER" lName)
                     (if overwriteP "OVERWRITE existing" "KEEP existing")
                     "CREATE new")
        status     (cond
                     ((eq tag 'DUP_NAME) "DUP NAME (skipped)")
                     ((eq tag 'DUP_RGB)  (strcat baseAction " [DUP RGB]"))
                     (T                  baseAction)))
  (strcat (_R2L:PadRight lName 26) " | "
          (_R2L:PadLeft (itoa lAci) 3) " | "
          (_R2L:PadRight rgbStr 15) " | "
          (_R2L:PadRight hatchDisp 20) " | "
          status)
)

;; _R2L:ShowDialogCore - Displays the interactive preview/paste/settings DCL dialog.
;;   mode             : 'STANDALONE or 'STAGE
;;   initialTextOrNil : optional existing plain text (e.g., from existing MText)
;;   preferInitialP   : if T, prefer initialTextOrNil over Clipboard on open (used by A2S-R2L)
;;   scanTargetOrNil  : optional PICKSET or ENAME/VLA list for instant Auto-Fill Missing scanning
;; Returns:
;;   On Run/Apply : (list uniqueRows lookup includeBlocks createHatches rawText entries r2lSettings scanTarget)
;;   On Skip      : 'SKIP (only in 'STAGE mode)
;;   On Cancel    : nil
(defun _R2L:ShowDialogCore (mode initialTextOrNil preferInitialP scanTargetOrNil /
                            isStage dclPath dclId rawText sourceTag rows entries rawEntries built
                            uniqueRows lookup dupRgb dupName annotated mergedCount unmergedCount
                            includeBlocks createHatches autoAlignAnsi31 overwriteLayers autoFillMissing
                            rgbTolInt rgbTolStr hScaleStr hTranspStr hColorStr ePropsStr
                            loopDone dlgRc result edited clipTxt curSpec defAci pickedAci
                            scanTarget activeDoc scanRes genRows aciStamped scannedCnt existingNamesU
                            finalSettings outRawText _SyncSettingsFromParsed _UpdateHatchInfo _RefreshUi)
  (setq isStage         (eq mode 'STAGE)
        includeBlocks   (if isStage T *R2L-IncludeBlocks*)
        createHatches   *R2L-CreateHatches*
        autoAlignAnsi31 *R2L-AutoAlignAnsi31*
        overwriteLayers *R2L-OverwriteLayers*
        autoFillMissing *R2L-AutoFillMissing*
        rgbTolInt       (if (_R2L:ParseRgbTolerance *R2L-RgbTolerance*) (_R2L:ParseRgbTolerance *R2L-RgbTolerance*) 0)
        rgbTolStr       (itoa rgbTolInt)
        scanTarget      scanTargetOrNil
        mergedCount     0
        unmergedCount   0
        hScaleStr      (_R2L:FormatNumCompact
                         (if (and (numberp *R2L-HatchScaleMult*) (> *R2L-HatchScaleMult* 0.0))
                           *R2L-HatchScaleMult* 0.2)
                         2)
        hTranspStr     (if (_R2L:ParseHatchTransp *R2L-HatchTransp*) (_R2L:ParseHatchTransp *R2L-HatchTransp*) "50")
        hColorStr      (if (_R2L:ParseHatchColorSpec *R2L-HatchColor*) (nth 2 (_R2L:ParseHatchColorSpec *R2L-HatchColor*)) "8")
        ePropsStr      (if (_R2L:ParseEntityProps *R2L-EntityProps*) (_R2L:ParseEntityProps *R2L-EntityProps*) "BYBLOCK")
        loopDone       nil
        result         nil
        dclId          -1
        entries        nil
        rawEntries     nil)

  ;; Initial load priority:
  ;;   preferInitialP=T (A2S-R2L): Existing MText -> Clipboard -> Last session
  ;;   preferInitialP=nil (R2L / A2S): Clipboard -> Existing MText -> Last session
  (setq clipTxt (_R2L:GetClipboardText))
  (cond
    ((and preferInitialP initialTextOrNil (setq rows (_R2L:ParseLayerText initialTextOrNil)))
     (setq rawText   initialTextOrNil
           sourceTag "Existing MText"))
    ((and clipTxt (setq rows (_R2L:ParseLayerText clipTxt)))
     (setq rawText   clipTxt
           sourceTag "Clipboard"))
    ((and initialTextOrNil (setq rows (_R2L:ParseLayerText initialTextOrNil)))
     (setq rawText   initialTextOrNil
           sourceTag "Existing MText"))
    ((and *R2L-LastRawText* (setq rows (_R2L:ParseLayerText *R2L-LastRawText*)))
     (setq rawText   *R2L-LastRawText*
           sourceTag "Last session list"))
    (T
     (setq rawText   (if clipTxt clipTxt "")
           rows      nil
           sourceTag "Empty"))
  )

  ;; Sync dialog fields whenever pasted/existing text contains [ R2L SETTINGS ] lines
  (defun _SyncSettingsFromParsed (pSet / pair)
    (if pSet
      (progn
        (if (setq pair (assoc "HATCH_SCALE_MULT" pSet))
          (setq hScaleStr (_R2L:FormatNumCompact (cdr pair) 2))
        )
        (if (setq pair (assoc "HATCH_TRANSP" pSet))
          (setq hTranspStr (cdr pair))
        )
        (if (setq pair (assoc "HATCH_COLOR" pSet))
          (setq hColorStr (cdr pair))
        )
        (if (setq pair (assoc "CREATE_HATCHES" pSet))
          (setq createHatches (not (null (cdr pair))))
        )
        (if (setq pair (assoc "AUTO_ALIGN_ANSI31" pSet))
          (setq autoAlignAnsi31 (not (null (cdr pair))))
        )
        (if (setq pair (assoc "OVERWRITE_LAYERS" pSet))
          (setq overwriteLayers (not (null (cdr pair))))
        )
        (if (setq pair (assoc "ENTITY_PROPS" pSet))
          (setq ePropsStr (cdr pair))
        )
        (if (setq pair (assoc "AUTO_FILL_MISSING" pSet))
          (setq autoFillMissing (not (null (cdr pair))))
        )
        (if (setq pair (assoc "RGB_TOLERANCE" pSet))
          (setq rgbTolInt (if (_R2L:ParseRgbTolerance (cdr pair)) (_R2L:ParseRgbTolerance (cdr pair)) 0)
                rgbTolStr (itoa rgbTolInt))
        )
      )
    )
  )

  ;; Validate live hatch & tolerance control inputs & update summary banner + Run/Apply button state
  (defun _UpdateHatchInfo ( / vSc vTr vCol vTol errs colDisp trDisp canAccept)
    (setq vSc  (_R2L:ParseHatchScaleMult hScaleStr)
          vTr  (_R2L:ParseHatchTransp    hTranspStr)
          vCol (_R2L:ParseHatchColorSpec hColorStr)
          vTol (_R2L:ParseRgbTolerance   rgbTolStr)
          errs nil)
    (mode_tile "edt_hscale"  (if createHatches 0 1))
    (mode_tile "edt_htransp" (if createHatches 0 1))
    (mode_tile "edt_hcolor"  (if createHatches 0 1))
    (mode_tile "btn_hcolor"  (if createHatches 0 1))
    (if (null vTol) (setq errs (cons "RGB Tolerance must be 0..60" errs)))
    (if createHatches
      (progn
        (if (null vSc)  (setq errs (cons "Scale Mult must be > 0" errs)))
        (if (null vTr)  (setq errs (cons "Transp must be 0..90 / BYLAYER / BYBLOCK" errs)))
        (if (null vCol) (setq errs (cons "Color must be ACI 1..255 / R,G,B / BYLAYER / BYBLOCK" errs)))
      )
    )
    (if errs
      (set_tile "lbl_hatch_info" (strcat "Invalid setting: " (_R2L:JoinStrings " | " (reverse errs))))
      (if createHatches
        (progn
          (setq colDisp (cond
                          ((eq (nth 0 vCol) 'ACI) (strcat "ACI " (nth 2 vCol)))
                          ((eq (nth 0 vCol) 'RGB) (strcat "RGB " (nth 2 vCol)))
                          (T (nth 2 vCol)))
                trDisp  (if (_R2L:ParseNonNegIntStrict vTr) (strcat vTr "%") vTr))
          (set_tile "lbl_hatch_info"
            (strcat "Created Hatches: Sec = HScale x " (_R2L:FormatNumCompact vSc 2)
                    ", Col=" colDisp ", Tr=" trDisp
                    (if autoAlignAnsi31 ", ANSI31=Auto(V/H/37)" "")
                    " | Elev = SOLID (ByLayer, Tr=" trDisp ") | Props=" ePropsStr))
        )
        (set_tile "lbl_hatch_info"
          (strcat "Hatch creation OFF"
                  (if autoAlignAnsi31 " (matched ANSI31 Auto-Align ON)" "")
                  " | Relayered entity props = " ePropsStr " (Color ByLayer)"))
      )
    )
    (setq canAccept (and (or (> (length uniqueRows) 0) autoFillMissing) (null errs)))
    (mode_tile "accept" (if canAccept 0 1))
  )

  ;; Repopulate list_box, status banner, and sync parsed settings if applyParsedSettingsP=T
  (defun _RefreshUi (srcLabel applyParsedSettingsP / parsedEx invalidCount pSet mergeRes effTol
                                                     layerCount rgbCount warnStr prevKind item)
    (setq parsedEx     (_R2L:ParseLayerTextEx rawText)
          rows         (nth 0 parsedEx)
          rawEntries   (nth 1 parsedEx)
          invalidCount (nth 2 parsedEx)
          pSet         (nth 3 parsedEx))
    (if (and applyParsedSettingsP pSet)
      (progn
        (_SyncSettingsFromParsed pSet)
        (set_tile "chk_hatches"   (if createHatches   "1" "0"))
        (set_tile "chk_ansi31"    (if autoAlignAnsi31 "1" "0"))
        (set_tile "chk_overwrite" (if overwriteLayers "1" "0"))
        (set_tile "chk_autofill"  (if autoFillMissing "1" "0"))
        (set_tile "edt_rtol"      rgbTolStr)
        (set_tile "sld_rtol"      (itoa rgbTolInt))
        (set_tile "edt_hscale"    hScaleStr)
        (set_tile "edt_htransp"   hTranspStr)
        (set_tile "edt_hcolor"    hColorStr)
        (set_tile "pop_eprops"    (if (= ePropsStr "BYLAYER") "1" "0"))
      )
    )
    (setq effTol        (if (_R2L:ParseRgbTolerance rgbTolStr) (_R2L:ParseRgbTolerance rgbTolStr) 0)
          unmergedCount (length (nth 0 (_R2L:BuildTables rawEntries)))
          mergeRes      (_R2L:MergeEntriesByTolerance rawEntries effTol)
          entries       (nth 0 mergeRes)
          mergedCount   (nth 1 mergeRes)
          built         (_R2L:BuildTables entries)
          uniqueRows    (nth 0 built)
          lookup        (nth 1 built)
          dupRgb        (nth 2 built)
          dupName       (nth 3 built)
          annotated     (nth 4 built)
          layerCount    (length uniqueRows)
          rgbCount      (length lookup)
          warnStr       "")
    (set_tile "lbl_rtol_info"
      (cond
        ((<= effTol 0) "Exact RGB match (no merge)")
        ((> mergedCount 0)
         (strcat (itoa unmergedCount) " -> " (itoa layerCount) " layers (" (itoa mergedCount) " merged)"))
        (T (strcat "Tol " (itoa effTol) " (0 merged)"))))
    (if (> invalidCount 0)
      (setq warnStr (strcat warnStr " [" (itoa invalidCount) " invalid line(s) skipped]"))
    )
    (if (> dupName 0)
      (setq warnStr (strcat warnStr " [" (itoa dupName) " dup name skipped]"))
    )
    (if (> dupRgb 0)
      (setq warnStr (strcat warnStr " [" (itoa dupRgb) " dup RGB: first wins]"))
    )
    (if (> mergedCount 0)
      (setq warnStr (strcat warnStr " [" (itoa mergedCount) " close RGB(s) merged @ tol " (itoa effTol) "]"))
    )
    (start_list "lst_layers")
    (if annotated
      (progn
        (setq prevKind nil)
        (foreach item annotated
          (if (eq (car item) 'HEADING)
            (progn
              (if (eq prevKind 'ROW)
                (add_list "")
              )
              (add_list (_R2L:FormatPreviewHeading (cadr item)))
              (setq prevKind 'HEADING)
            )
            (progn
              (add_list (_R2L:FormatPreviewRow (cadr item) (caddr item) overwriteLayers))
              (setq prevKind 'ROW)
            )
          )
        )
        (if (= layerCount 0)
          (progn
            (add_list "")
            (add_list "(No valid layer rows parsed. Paste rows, click 'Auto-Fill Missing', or enable Auto-fill toggle.)")
          )
        )
      )
      (add_list "(No valid layer rows parsed. Paste rows, click 'Auto-Fill Missing', or enable Auto-fill toggle.)")
    )
    (end_list)
    (if (> layerCount 0)
      (set_tile "lbl_status"
        (strcat "Source: " srcLabel " | Ready: " (itoa layerCount) " layer(s), "
                (itoa rgbCount) " unique RGB(s)" warnStr))
      (set_tile "lbl_status"
        (strcat "Source: " srcLabel " | No layer rows yet." warnStr
                (if autoFillMissing
                  " Auto-Fill ON: click Run/Apply or Auto-Fill Missing to build from Realistic DB."
                  " Paste rows, click Auto-Fill Missing, or enable Auto-fill toggle.")))
    )
    (_UpdateHatchInfo)
  )

  ;; Pre-sync initial settings if rawText already contains [ R2L SETTINGS ]
  (_SyncSettingsFromParsed (nth 3 (_R2L:ParseLayerTextEx rawText)))

  (setq dclPath (_R2L:WriteTempDcl mode))
  (if (null dclPath)
    (progn
      (princ "\n[R2L] Error: Failed to create temporary DCL file.")
      nil
    )
    (progn
      (while (not loopDone)
        (setq dclId (load_dialog dclPath))
        (if (or (null dclId) (< dclId 0) (not (new_dialog "r2l_dialog" dclId)))
          (progn
            (if (and dclId (>= dclId 0)) (vl-catch-all-apply 'unload_dialog (list dclId)))
            (princ "\n[R2L] Error: Failed to load DCL dialog.")
            (setq loopDone T result nil)
          )
          (progn
            (start_list "pop_eprops")
            (add_list "ByBlock")
            (add_list "ByLayer")
            (end_list)
            (set_tile "pop_eprops"    (if (= ePropsStr "BYLAYER") "1" "0"))
            (set_tile "chk_blocks"    (if includeBlocks  "1" "0"))
            (if isStage (mode_tile "chk_blocks" 1))
            (set_tile "chk_hatches"   (if createHatches   "1" "0"))
            (set_tile "chk_ansi31"    (if autoAlignAnsi31 "1" "0"))
            (set_tile "chk_overwrite" (if overwriteLayers "1" "0"))
            (set_tile "chk_autofill"  (if autoFillMissing "1" "0"))
            (set_tile "edt_rtol"      rgbTolStr)
            (set_tile "sld_rtol"      (itoa rgbTolInt))
            (set_tile "edt_hscale"    hScaleStr)
            (set_tile "edt_htransp"   hTranspStr)
            (set_tile "edt_hcolor"    hColorStr)
            (_RefreshUi sourceTag nil)

            (action_tile "chk_blocks"    "(setq includeBlocks  (= $value \"1\"))")
            (action_tile "chk_hatches"   "(progn (setq createHatches (= $value \"1\")) (_UpdateHatchInfo))")
            (action_tile "chk_ansi31"    "(progn (setq autoAlignAnsi31 (= $value \"1\")) (_UpdateHatchInfo))")
            (action_tile "chk_overwrite" "(progn (setq overwriteLayers (= $value \"1\")) (_RefreshUi sourceTag nil))")
            (action_tile "chk_autofill"  "(progn (setq autoFillMissing (= $value \"1\")) (_RefreshUi sourceTag nil))")
            (action_tile "sld_rtol"
              "(progn
                 (setq rgbTolInt (min 60 (max 0 (atoi $value)))
                       rgbTolStr (itoa rgbTolInt))
                 (set_tile \"edt_rtol\" rgbTolStr)
                 (_RefreshUi sourceTag nil)
               )")
            (action_tile "edt_rtol"
              "(progn
                 (setq rgbTolStr $value)
                 (if (_R2L:ParseRgbTolerance rgbTolStr)
                   (progn
                     (setq rgbTolInt (_R2L:ParseRgbTolerance rgbTolStr))
                     (set_tile \"sld_rtol\" (itoa rgbTolInt))
                     (_RefreshUi sourceTag nil)
                   )
                   (_UpdateHatchInfo)
                 )
               )")
            (action_tile "pop_eprops"    "(progn (setq ePropsStr (if (= $value \"1\") \"BYLAYER\" \"BYBLOCK\")) (_UpdateHatchInfo))")
            (action_tile "edt_hscale"  "(progn (setq hScaleStr  $value) (_UpdateHatchInfo))")
            (action_tile "edt_htransp" "(progn (setq hTranspStr $value) (_UpdateHatchInfo))")
            (action_tile "edt_hcolor"  "(progn (setq hColorStr  $value) (_UpdateHatchInfo))")
            (action_tile "btn_hcolor"  "(done_dialog 4)")
            (action_tile "btn_paste"
              "(progn
                 (setq clipTxt (_R2L:GetClipboardText))
                 (if clipTxt
                   (progn (setq rawText clipTxt sourceTag \"Clipboard\") (_RefreshUi sourceTag T))
                   (set_tile \"lbl_status\" \"Clipboard is empty or contains no text.\")
                 )
               )")
            (action_tile "btn_clear"
              "(progn (setq rawText \"\" sourceTag \"Cleared\") (_RefreshUi sourceTag nil))")
            (action_tile "btn_autofill" "(done_dialog 5)")
            (action_tile "btn_notepad" "(done_dialog 2)")
            (if isStage
              (action_tile "btn_skip" "(done_dialog 3)")
            )
            (action_tile "accept"      "(done_dialog 1)")
            (action_tile "cancel"      "(done_dialog 0)")

            (setq dlgRc (start_dialog))
            (vl-catch-all-apply 'unload_dialog (list dclId))
            (setq dclId -1)

            (cond
              ;; 1 = Run / Apply
              ((= dlgRc 1)
               (setq finalSettings
                 (list
                   (cons "HATCH_SCALE_MULT"  (if (_R2L:ParseHatchScaleMult hScaleStr) (_R2L:ParseHatchScaleMult hScaleStr) 0.2))
                   (cons "HATCH_TRANSP"      (if (_R2L:ParseHatchTransp    hTranspStr) (_R2L:ParseHatchTransp hTranspStr) "50"))
                   (cons "HATCH_COLOR"       (if (_R2L:ParseHatchColorSpec hColorStr) (nth 2 (_R2L:ParseHatchColorSpec hColorStr)) "8"))
                   (cons "CREATE_HATCHES"    createHatches)
                   (cons "AUTO_ALIGN_ANSI31" autoAlignAnsi31)
                   (cons "OVERWRITE_LAYERS"  overwriteLayers)
                   (cons "ENTITY_PROPS"      ePropsStr)
                   (cons "AUTO_FILL_MISSING" autoFillMissing)
                   (cons "RGB_TOLERANCE"     (if (_R2L:ParseRgbTolerance rgbTolStr) (_R2L:ParseRgbTolerance rgbTolStr) 0))))
               (if (not isStage) (setq *R2L-IncludeBlocks* includeBlocks))
               (_R2L:SaveSettingsToSession finalSettings)
               (if (or (> (length uniqueRows) 0) autoFillMissing)
                 (progn
                   (setq outRawText (if (> mergedCount 0) (_R2L:EntriesToRawText entries) rawText))
                   (if (> (length uniqueRows) 0) (setq *R2L-LastRawText* outRawText))
                   (setq result (list uniqueRows lookup includeBlocks createHatches outRawText entries finalSettings scanTarget))
                 )
               )
               (setq loopDone T)
              )
              ;; 2 = Edit in Notepad, then reopen dialog
              ((= dlgRc 2)
               (setq edited (_R2L:EditInNotepad rawText))
               (if edited
                 (progn
                   (setq rawText edited sourceTag "Notepad")
                   (_SyncSettingsFromParsed (nth 3 (_R2L:ParseLayerTextEx rawText)))
                 )
               )
              )
              ;; 3 = Skip (STAGE mode only)
              ((= dlgRc 3)
               (setq result 'SKIP loopDone T)
              )
              ;; 4 = Native AutoCAD ACI color swatch picker (acad_colordlg), then reopen dialog
              ((= dlgRc 4)
               (setq curSpec (_R2L:ParseHatchColorSpec hColorStr)
                     defAci  (cond
                               ((and curSpec (eq (nth 0 curSpec) 'ACI))     (nth 1 curSpec))
                               ((and curSpec (eq (nth 0 curSpec) 'BYLAYER)) 256)
                               ((and curSpec (eq (nth 0 curSpec) 'BYBLOCK)) 0)
                               (T 8))
                     pickedAci (vl-catch-all-apply 'acad_colordlg (list defAci T)))
               (if (and (not (vl-catch-all-error-p pickedAci)) (numberp pickedAci))
                 (setq hColorStr
                   (cond
                     ((= pickedAci 256) "BYLAYER")
                     ((= pickedAci 0)   "BYBLOCK")
                     (T (itoa pickedAci))))
               )
              )
              ;; 5 = Auto-Fill Missing RGBs from Realistic DB, then reopen dialog
              ((= dlgRc 5)
               (setq activeDoc (vl-catch-all-apply 'vla-get-ActiveDocument (list (vlax-get-acad-object))))
               (if (and (not isStage) (null scanTarget))
                 (progn
                   (princ "\n[R2L] Select objects to scan & auto-fill missing RGBs: ")
                   (setq scanTarget (ssget))
                 )
               )
               (cond
                 ((null scanTarget)
                  (setq sourceTag "Auto-Fill cancelled (no objects selected)"))
                 ((or (null activeDoc) (vl-catch-all-error-p activeDoc))
                  (setq sourceTag "Auto-Fill error (no active document)"))
                 (T
                  ;; Scan against unmerged rawEntries so dragging tolerance slider 0..60 remains 100% lossless!
                  (setq built          (_R2L:BuildTables rawEntries)
                        existingNamesU (mapcar '(lambda (r) (strcase (nth 0 r))) (nth 0 built))
                        scanRes        (_R2L:RunAutoFillScan
                                         activeDoc scanTarget (nth 1 built) (nth 0 built) existingNamesU
                                         includeBlocks T isStage 0)
                        genRows        (nth 0 scanRes)
                        aciStamped     (nth 1 scanRes)
                        scannedCnt     (nth 2 scanRes))
                  (if genRows
                    (setq rawText   (_R2L:AppendRowsToRawText rawText genRows)
                          sourceTag (strcat "Auto-Filled +" (itoa (length genRows)) " layer(s)"
                                            (if (> aciStamped 0)
                                              (strcat " (" (itoa aciStamped) " ACI->RGB)")
                                              "")))
                    (setq sourceTag (strcat "Auto-Fill: 0 missing (" (itoa scannedCnt) " scanned"
                                            (if (> aciStamped 0)
                                              (strcat ", " (itoa aciStamped) " ACI->RGB")
                                              "")
                                            ")"))
                  )
                 )
               )
              )
              ;; 0 = Cancel
              (T
               (setq result nil loopDone T)
              )
            )
          )
        )
      )
      (_R2L:DeleteTempFile dclPath)
      result
    )
  )
)

;; _R2L:ShowDialogForEnts - Dialog launcher accepting an optional scan target (PICKSET or ENAME/VLA list)
(defun _R2L:ShowDialogForEnts (mode initialTextOrNil preferInitialP scanTargetOrNil)
  (_R2L:ShowDialogCore mode initialTextOrNil preferInitialP scanTargetOrNil)
)

;; _R2L:ShowDialogEx - Backward-compatible 3-arg wrapper
(defun _R2L:ShowDialogEx (mode initialTextOrNil preferInitialP)
  (_R2L:ShowDialogCore mode initialTextOrNil preferInitialP nil)
)

;; _R2L:ShowDialog - Backward-compatible wrapper for standalone RGB2LAYER / R2L
(defun _R2L:ShowDialog ()
  (_R2L:ShowDialogCore 'STANDALONE nil nil nil)
)

(princ)
