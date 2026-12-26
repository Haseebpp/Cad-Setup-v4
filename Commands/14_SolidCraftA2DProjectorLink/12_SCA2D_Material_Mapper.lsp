;;; ============================================================================
;;; 12_SCA2D_Material_Mapper.lsp - Interactive Material, Layer & Hatch Mapper
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Interactive Custom Material Mapper (S2M / SC2D-MAT)
;;; Commands : SC2D-MAT (Alias: S2M)
;;; Features :
;;;   - Keep original SolidCraft/CAD material names OR map to studio R-MAT-* /
;;;     custom / existing drawing layers (globally AND per row via Keep Name)
;;;   - Live CIE Lab RGB Tolerance Slider (0..60) with lossless clustering &
;;;     comma-separated multi-RGB merging onto single target layers
;;;   - Interactive manual picking from drawing (nentsel into nested 3D/2D):
;;;     Pick 3D/2D Obj, + Pick Obj RGB(s) multi-pick loop, Pick Layer, ACI dlg
;;;   - Merge Into... & Split RGBs for multi-RGB <-> single-RGB editing
;;;   - Auto-Match All (User Library + CIE Lab + HSV + Keyword Hints)
;;;   - Persistent User Material Library (Config/SCA2D_UserMaterials.lsp)
;;;   - Clipboard Paste & Notepad/WinForms Text Editor (8-col & 12-col legacy)
;;;   - Zero-SOLPROF live "Apply to Card 3 & Update 2D Now" (Phase D2 in-place)
;;; ============================================================================

(vl-load-com)

(setq *SCA2D-MAT-HATCH-CHOICES*
  '("NONE" "SOLID" "ANSI31" "ANSI32" "ANSI34" "ANSI37" "ANSI38"
    "AR-CONC" "AR-RROOF" "AR-SAND" "BRICK" "DOTS" "EARTH" "ENDGRAIN"
    "GRASS" "HOUND" "INSUL" "LINE" "MARBLE2" "NET" "PLAST" "TRANS" "(Custom)"))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: HELPERS FOR PRESET DROPDOWN & ROW FORMATTING
;;; ----------------------------------------------------------------------------

(defun scmat:ui-pad (s w / out)
  (setq out (if (and s (= (type s) 'STR)) s (if s (vl-princ-to-string s) "-")))
  (if (> (strlen out) w) (setq out (substr out 1 w)))
  (while (< (strlen out) w) (setq out (strcat out " ")))
  out
)

(defun scmat:ui-rpad (s w / out)
  (setq out (if (and s (= (type s) 'STR)) s (if s (vl-princ-to-string s) "")))
  (if (> (strlen out) w) (setq out (substr out 1 w)))
  (while (< (strlen out) w) (setq out (strcat " " out)))
  out
)

;; Collect unified list of Preset + Existing Drawing Layer choices for pop_preset:
;;   Each item = (list dispLabel layerName aci hatchPat hSc hAng lTr ltype lwt plotP lockP desc)
(defun scmat:ui-collect-presets-and-layers (doc / seen out rec nm aci hPat hSc hAng lTr
                                                  layRec lName lEnt lEd lAci lLt lLw lPl lLk lXd lApp lPair lAlpha lTrVal)
  (setq seen nil out nil)
  ;; 1. Studio + Persistent User Presets
  (foreach rec (scmat:all-presets)
    (setq nm   (nth 0 rec)
          aci  (if (numberp (nth 1 rec)) (fix (nth 1 rec)) 7)
          hPat (if (= (type (nth 6 rec)) 'STR) (strcase (nth 6 rec)) "NONE")
          hSc  (if (numberp (nth 7 rec)) (float (nth 7 rec)) 1.0)
          hAng (if (numberp (nth 8 rec)) (float (nth 8 rec)) 0.0)
          lTr  (if (numberp (nth 9 rec)) (fix (nth 9 rec)) 0)
          seen (cons (strcase nm) seen)
          out  (cons (list (strcat nm "  [ACI " (itoa aci) ", " hPat "]")
                           nm aci hPat hSc hAng lTr
                           (if (= (type (nth 3 rec)) 'STR) (nth 3 rec) "CONTINUOUS")
                           (if (numberp (nth 4 rec)) (scmat:snap-lineweight (nth 4 rec)) 25)
                           (if (nth 5 rec) T nil)
                           (if (nth 10 rec) T nil)
                           (if (= (type (nth 11 rec)) 'STR) (nth 11 rec) ""))
                     out))
  )
  ;; 2. Existing Drawing Layers (non-system / non-SCA2D)
  (setq layRec (tblnext "LAYER" T))
  (while layRec
    (setq lName (cdr (assoc 2 layRec)))
    (if (and lName
             (not (member (strcase lName) seen))
             (not (wcmatch (strcase lName) "0,DEFPOINTS,SCA2D-*,_SCA2D_*,PV-*,PH-*,*|*")))
      (progn
        (setq lEnt   (tblobjname "LAYER" lName)
              lEd    (if lEnt (entget lEnt '("AcCmTransparency")) nil)
              lAci   (if (and lEd (assoc 62 lEd)) (abs (cdr (assoc 62 lEd))) 7)
              lLt    (if (and lEd (assoc 6 lEd)) (cdr (assoc 6 lEd)) "CONTINUOUS")
              lLw    (if (and lEd (assoc 370 lEd) (>= (cdr (assoc 370 lEd)) 0))
                       (scmat:snap-lineweight (cdr (assoc 370 lEd)))
                       25)
              lPl    (if (and lEd (assoc 290 lEd)) (/= (cdr (assoc 290 lEd)) 0) T)
              lLk    (if (and lEd (assoc 70 lEd)) (= (logand (cdr (assoc 70 lEd)) 4) 4) nil)
              lTrVal 0)
        (if (and lEd (setq lXd (assoc -3 lEd)) (setq lApp (assoc "AcCmTransparency" (cdr lXd)))
                 (setq lPair (assoc 1071 (cdr lApp))) (numberp (cdr lPair)))
          (progn
            (setq lAlpha (logand (cdr lPair) 255)
                  lTrVal (min 90 (max 0 (fix (+ 0.5 (* 100.0 (- 1.0 (/ (float lAlpha) 255.0))))))))
          )
        )
        (setq seen (cons (strcase lName) seen)
              out  (cons (list (strcat "[DWG] " lName "  [ACI " (itoa lAci) "]")
                               lName lAci "ANSI31" 1.0 0.0 lTrVal lLt lLw lPl lLk "")
                         out))
      )
    )
    (setq layRec (tblnext "LAYER"))
  )
  (reverse out)
)

(defun scmat:ui-set-row-prop (row key val)
  (if (assoc key row)
    (subst (cons key val) (assoc key row) row)
    (append row (list (cons key val)))
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: REUSABLE INTERACTIVE MAPPER DIALOG ENGINE
;;; Returns: (list rc updatedCard3Kv updatedCard3Rows)
;;;   rc = 0 (Cancel) | 1 (Save to Card 3 Only) | 2 (Apply & Update 2D Now)
;;; ----------------------------------------------------------------------------
(defun sca2d:mat-open-mapper (doc ownerHandleOrNil rawName card3Kv card3Rows scanEntsOrNil has2dViewsP /
                              dclPath dclId curKv baseRows dispRows curTol mergedCnt selIdx
                              presetChoices statusMsg loopP rc finalRows
                              picked pickRgb pickLay pickComp kw addedCnt pickLoop
                              nres ent ed lName lEnt lEd lAci lLt lLw lPl lLk
                              curAci newAci curHCol curHColInt newHCol
                              ss i scanTargets scanRes newRows addedRows
                              editTxt parsedRows mergedIdx tgtIdx idx r item it
                              _ComputeDispRows _CommitClusterIfNeeded _FormatRowLine
                              _RefreshList _LoadRowIntoInspector _ReadGlobalTiles
                              _CommitInspectorToRow _ApplyPresetToSelected
                              _SplitSelectedRow _AddNewRow _DeleteSelectedRow
                              _AutoMatchAll _SaveSelectedToLib _PasteClipboard
                              _OnTolSlider _OnTolEdit _RunMergePicker)

  (setq dclPath (sca2d:ui-path "SCA2D_MaterialMapper.dcl"))
  (if (or (null dclPath) (not (findfile dclPath)))
    (progn
      (princ "\n[S2M ERR] Could not locate UI\\SCA2D_MaterialMapper.dcl.")
      (list 0 card3Kv card3Rows)
    )
    (progn
      (setq dclId         (load_dialog dclPath)
            curKv         (sca2d:filter-cfg-by-schema
                            (sca2d:merge-cfg *SCA2D-CFG* (if card3Kv card3Kv nil))
                            *SCA2D-CARD3-KV-SCHEMA*)
            baseRows      (if card3Rows
                            (scmat:enrich-card3-rows card3Rows
                              (if ownerHandleOrNil (scmat:read-card3-props ownerHandleOrNil) nil))
                            nil)
            curTol        (if (numberp (cdr (assoc 'rgb-tolerance curKv)))
                            (min 60 (max 0 (fix (cdr (assoc 'rgb-tolerance curKv)))))
                            0)
            mergedCnt     0
            dispRows      nil
            selIdx        0
            presetChoices (scmat:ui-collect-presets-and-layers doc)
            statusMsg     (strcat "Editing " (if (and rawName (/= rawName "")) rawName "Materials")
                                  " — " (itoa (length baseRows)) " row(s). Multi-RGB comma-separated supported.")
            loopP         T
            rc            0)

      ;; Recompute dispRows from lossless baseRows + curTol
      (defun _ComputeDispRows ( / layMode cRes)
        (setq layMode (strcase (vl-princ-to-string (if (assoc 'layer-naming curKv) (cdr (assoc 'layer-naming curKv)) "SC_RAW"))))
        (if (> curTol 0)
          (progn
            (setq cRes      (scmat:cluster-rows-by-tolerance baseRows curTol layMode)
                  dispRows  (nth 0 cRes)
                  mergedCnt (nth 1 cRes))
          )
          (setq dispRows  baseRows
                mergedCnt 0)
        )
        (if (null dispRows)
          (setq selIdx -1)
          (if (or (< selIdx 0) (>= selIdx (length dispRows)))
            (setq selIdx (max 0 (1- (length dispRows))))
          )
        )
      )

      ;; If user performs a manual row edit while tolerance clustering is active, commit clusters cleanly!
      (defun _CommitClusterIfNeeded ()
        (if (> mergedCnt 0)
          (progn
            (setq baseRows  dispRows
                  mergedCnt 0)
          )
        )
      )

      (defun _FormatRowLine (row / lay aci rgb hPat hSc hAng lTr act)
        (setq lay  (if (cdr (assoc 'layer row)) (vl-princ-to-string (cdr (assoc 'layer row))) "-")
              aci  (if (numberp (cdr (assoc 'aci row))) (itoa (fix (cdr (assoc 'aci row)))) "7")
              rgb  (sca2d:format-rgb-list (vl-princ-to-string (if (cdr (assoc 'rgb row)) (cdr (assoc 'rgb row)) "")))
              hPat (if (cdr (assoc 'hatch-pat row)) (strcase (vl-princ-to-string (cdr (assoc 'hatch-pat row)))) "NONE")
              hSc  (if (numberp (cdr (assoc 'h-scale row))) (rtos (float (cdr (assoc 'h-scale row))) 2 2) "1.00")
              hAng (if (numberp (cdr (assoc 'h-angle row))) (rtos (float (cdr (assoc 'h-angle row))) 2 0) "0")
              lTr  (if (numberp (cdr (assoc 'l-transp row))) (itoa (fix (cdr (assoc 'l-transp row)))) "0")
              act  (if (cdr (assoc 'action row)) (strcase (vl-princ-to-string (cdr (assoc 'action row)))) "SYNC"))
        (strcat (scmat:ui-pad lay 25) " | "
                (scmat:ui-rpad aci 3) " | "
                (scmat:ui-pad rgb 32) " | "
                (scmat:ui-pad hPat 8) " | "
                (scmat:ui-rpad hSc 4) " | "
                (scmat:ui-rpad hAng 3) " | "
                (scmat:ui-rpad lTr 2) " | "
                act)
      )

      (defun _LoadRowIntoInspector ( / row lay aci rgb hPat hSc hAng lTr act hIdx idx found preIdx preNm it k)
        (if (and dispRows (>= selIdx 0) (< selIdx (length dispRows)))
          (progn
            (setq row  (nth selIdx dispRows)
                  lay  (if (cdr (assoc 'layer row)) (vl-princ-to-string (cdr (assoc 'layer row))) "")
                  aci  (if (numberp (cdr (assoc 'aci row))) (itoa (fix (cdr (assoc 'aci row)))) "7")
                  rgb  (sca2d:format-rgb-list (vl-princ-to-string (if (cdr (assoc 'rgb row)) (cdr (assoc 'rgb row)) "")))
                  hPat (if (cdr (assoc 'hatch-pat row)) (strcase (vl-princ-to-string (cdr (assoc 'hatch-pat row)))) "NONE")
                  hSc  (if (numberp (cdr (assoc 'h-scale row))) (rtos (float (cdr (assoc 'h-scale row))) 2 2) "1.0")
                  hAng (if (numberp (cdr (assoc 'h-angle row))) (rtos (float (cdr (assoc 'h-angle row))) 2 1) "0.0")
                  lTr  (if (numberp (cdr (assoc 'l-transp row))) (itoa (fix (cdr (assoc 'l-transp row)))) "0")
                  act  (if (cdr (assoc 'action row)) (strcase (vl-princ-to-string (cdr (assoc 'action row)))) "SYNC"))
            (set_tile "edt_layer"    lay)
            (set_tile "chk_keep_name" (if (wcmatch (strcase lay) "R-MAT-*") "0" "1"))
            (set_tile "edt_rgbs"     rgb)
            (set_tile "edt_aci"      aci)
            (set_tile "edt_hatch"    hPat)
            (set_tile "edt_hscale"   hSc)
            (set_tile "edt_hangle"   hAng)
            (set_tile "edt_ltransp"  lTr)
            ;; Select matching hatch in dropdown or "(Custom)"
            (setq hIdx (1- (length *SCA2D-MAT-HATCH-CHOICES*)) idx 0 found nil)
            (foreach it *SCA2D-MAT-HATCH-CHOICES*
              (if (and (null found) (= (strcase it) hPat)) (setq hIdx idx found T))
              (setq idx (1+ idx))
            )
            (set_tile "pop_hatch" (itoa hIdx))
            (set_tile "pop_action"
              (cond ((= act "LOCKED") "1") ((= act "SKIP") "2") (T "0")))
            ;; Pre-select matching preset if any
            (setq preNm  (if (and (assoc 'preset row) (cdr (assoc 'preset row))) (strcase (cdr (assoc 'preset row))) (strcase lay))
                  preIdx 0 idx 0 found nil)
            (foreach it presetChoices
              (if (and (null found) (= (strcase (nth 1 it)) preNm)) (setq preIdx idx found T))
              (setq idx (1+ idx))
            )
            (if presetChoices (set_tile "pop_preset" (itoa preIdx)))
            (foreach k '("edt_layer" "chk_keep_name" "pop_preset" "btn_apply_preset" "btn_pick_lay"
                         "edt_rgbs" "btn_pick_add_rgb" "btn_save_lib"
                         "edt_aci" "btn_pick_aci" "pop_hatch" "edt_hatch" "edt_hscale" "edt_hangle"
                         "edt_ltransp" "pop_action" "btn_update_row" "btn_merge" "btn_split" "btn_del")
              (mode_tile k 0)
            )
            ;; Enable Split RGBs only when row has >1 RGBs
            (mode_tile "btn_split" (if (> (length (sca2d:parse-rgb-list rgb)) 1) 0 1))
            (mode_tile "btn_merge" (if (> (length dispRows) 1) 0 1))
          )
          (progn
            (set_tile "edt_layer" "")
            (set_tile "edt_rgbs"  "")
            (set_tile "edt_aci"   "7")
            (set_tile "edt_hatch" "NONE")
            (set_tile "edt_hscale" "1.0")
            (set_tile "edt_hangle" "0.0")
            (set_tile "edt_ltransp" "0")
            (foreach k '("edt_layer" "chk_keep_name" "pop_preset" "btn_apply_preset" "btn_pick_lay"
                         "edt_rgbs" "btn_pick_add_rgb" "btn_save_lib"
                         "edt_aci" "btn_pick_aci" "pop_hatch" "edt_hatch" "edt_hscale" "edt_hangle"
                         "edt_ltransp" "pop_action" "btn_update_row" "btn_merge" "btn_split" "btn_del")
              (mode_tile k 1)
            )
          )
        )
      )

      (defun _RefreshList ( / row)
        (_ComputeDispRows)
        (start_list "lst_rows")
        (if dispRows
          (foreach row dispRows (add_list (_FormatRowLine row)))
          (add_list "(No material rows yet — click 'Auto-Fill 3D+2D', 'Pick 3D/2D Obj...', or '+ Add Row')")
        )
        (end_list)
        (if (and dispRows (>= selIdx 0))
          (set_tile "lst_rows" (itoa selIdx))
        )
        (set_tile "edt_rtol" (itoa curTol))
        (set_tile "sld_rtol" (itoa curTol))
        (set_tile "lbl_rtol_info"
          (if (> curTol 0)
            (strcat "Tol " (itoa curTol) " -> " (itoa (length dispRows)) " layers (" (itoa mergedCnt) " merged)")
            (strcat "Exact (0) — " (itoa (length dispRows)) " layer(s)")))
        (set_tile "lbl_status" statusMsg)
        (_LoadRowIntoInspector)
      )

      (defun _ReadGlobalTiles ( / layMode colMode eProps hMult hTr hCol hColInt)
        (setq layMode (if (= (get_tile "pop_laymode") "1") "R2L_STUDIO" "SC_RAW")
              colMode (if (= (get_tile "pop_colmode") "1") "RGB" "ACI")
              eProps  (if (= (get_tile "pop_eprops") "1") "BYLAYER" "BYBLOCK")
              hMult   (atof (vl-string-trim " \t" (get_tile "edt_g_hscale")))
              hTr     (strcase (vl-string-trim " \t" (get_tile "edt_g_htransp")))
              hCol    (strcase (vl-string-trim " \t" (get_tile "edt_g_hcolor"))))
        (if (<= hMult 0.0) (setq hMult 0.2))
        (if (and (/= hTr "BYLAYER") (/= hTr "BYBLOCK"))
          (if (numberp (setq hColInt (scmat:parse-nonneg-int hTr)))
            (setq hTr (itoa (min 90 (max 0 hColInt))))
            (setq hTr "50")
          )
        )
        (if (and (/= hCol "BYLAYER") (/= hCol "BYBLOCK"))
          (if (numberp (setq hColInt (scmat:parse-nonneg-int hCol)))
            (setq hCol (itoa (min 255 (max 1 hColInt))))
            (setq hCol "8")
          )
        )
        (setq curKv
          (sca2d:filter-cfg-by-schema
            (sca2d:merge-cfg curKv
              (list
                (cons 'layer-naming      layMode)
                (cons 'layer-color-mode  colMode)
                (cons 'hatch-scale-mult  hMult)
                (cons 'hatch-transp      hTr)
                (cons 'hatch-color       hCol)
                (cons 'create-hatches    (atoi (get_tile "chk_hatches")))
                (cons 'auto-align-ansi31 (atoi (get_tile "chk_ansi31")))
                (cons 'overwrite-layers  (atoi (get_tile "chk_overwrite")))
                (cons 'entity-props      eProps)
                (cons 'auto-fill-missing (atoi (get_tile "chk_autofill")))
                (cons 'rgb-tolerance     curTol)))
            *SCA2D-CARD3-KV-SCHEMA*))
      )

      ;; Commit inspector fields into selected row; returns T on valid data, nil on error
      (defun _CommitInspectorToRow (silentP / rawLay lay rawAci aci rawRgb parsedRgb rgbStr
                                              hPat hSc hAng lTr act row newRow)
        (if (or (null dispRows) (< selIdx 0) (>= selIdx (length dispRows)))
          T
          (progn
            (setq rawLay    (vl-string-trim " \t" (get_tile "edt_layer"))
                  rawAci    (vl-string-trim " \t" (get_tile "edt_aci"))
                  rawRgb    (vl-string-trim " \t" (get_tile "edt_rgbs"))
                  parsedRgb (sca2d:parse-rgb-list rawRgb)
                  aci       (scmat:parse-nonneg-int rawAci)
                  hPat      (strcase (vl-string-trim " \t" (get_tile "edt_hatch")))
                  hSc       (atof (vl-string-trim " \t" (get_tile "edt_hscale")))
                  hAng      (atof (vl-string-trim " \t" (get_tile "edt_hangle")))
                  lTr       (scmat:parse-nonneg-int (get_tile "edt_ltransp"))
                  act       (cond ((= (get_tile "pop_action") "1") "LOCKED")
                                  ((= (get_tile "pop_action") "2") "SKIP")
                                  (T "SYNC")))
            (cond
              ((= rawLay "")
               (setq statusMsg "[ERR] Layer name cannot be empty.")
               (set_tile "lbl_status" statusMsg)
               nil
              )
              ((or (null aci) (< aci 1) (> aci 255))
               (setq statusMsg "[ERR] ACI must be an integer 1..255.")
               (set_tile "lbl_status" statusMsg)
               nil
              )
              ((null parsedRgb)
               (setq statusMsg "[ERR] RGB(s) must be 1 or more comma-separated R,G,B triplets (0..255), e.g. 88,54,32, 124,74,40")
               (set_tile "lbl_status" statusMsg)
               nil
              )
              (T
               (_CommitClusterIfNeeded)
               (setq lay    (sca2d:sanitize-layer-name rawLay)
                     rgbStr (sca2d:format-rgb-list parsedRgb)
                     hPat   (if (= hPat "") "NONE" hPat)
                     hSc    (if (<= hSc 0.0) 1.0 hSc)
                     lTr    (if (numberp lTr) (min 90 (max 0 lTr)) 0)
                     row    (nth selIdx baseRows)
                     newRow (scmat:ui-set-row-prop row    'layer     lay)
                     newRow (scmat:ui-set-row-prop newRow 'aci       aci)
                     newRow (scmat:ui-set-row-prop newRow 'rgb       rgbStr)
                     newRow (scmat:ui-set-row-prop newRow 'hatch-pat hPat)
                     newRow (scmat:ui-set-row-prop newRow 'h-scale   hSc)
                     newRow (scmat:ui-set-row-prop newRow 'h-angle   hAng)
                     newRow (scmat:ui-set-row-prop newRow 'l-transp  lTr)
                     newRow (scmat:ui-set-row-prop newRow 'action    act)
                     baseRows (sca2d:list-set-nth baseRows selIdx newRow))
               (if (not silentP)
                 (progn
                   (setq statusMsg (strcat "Updated row '" lay "' (" (itoa (length parsedRgb)) " RGB(s), ACI " (itoa aci) ", " hPat ")."))
                   (_RefreshList)
                 )
               )
               T
              )
            )
          )
        )
      )

      (defun _ApplyPresetToSelected ( / pIdx pre keepP row newRow newLay)
        (if (and dispRows (>= selIdx 0) (< selIdx (length dispRows)) presetChoices)
          (progn
            (_CommitClusterIfNeeded)
            (setq pIdx   (atoi (get_tile "pop_preset"))
                  pre    (nth (min (1- (length presetChoices)) (max 0 pIdx)) presetChoices)
                  keepP  (= (get_tile "chk_keep_name") "1")
                  row    (nth selIdx baseRows)
                  newLay (if keepP
                           (sca2d:sanitize-layer-name (if (> (strlen (vl-string-trim " \t" (get_tile "edt_layer"))) 0)
                                                        (get_tile "edt_layer")
                                                        (cdr (assoc 'layer row))))
                           (sca2d:sanitize-layer-name (nth 1 pre)))
                  newRow (scmat:ui-set-row-prop row    'layer     newLay)
                  newRow (scmat:ui-set-row-prop newRow 'aci       (nth 2 pre))
                  newRow (scmat:ui-set-row-prop newRow 'hatch-pat (nth 3 pre))
                  newRow (scmat:ui-set-row-prop newRow 'h-scale   (nth 4 pre))
                  newRow (scmat:ui-set-row-prop newRow 'h-angle   (nth 5 pre))
                  newRow (scmat:ui-set-row-prop newRow 'l-transp  (nth 6 pre))
                  newRow (scmat:ui-set-row-prop newRow 'preset    (nth 1 pre))
                  newRow (scmat:ui-set-row-prop newRow 'ltype     (nth 7 pre))
                  newRow (scmat:ui-set-row-prop newRow 'lwt       (nth 8 pre))
                  newRow (scmat:ui-set-row-prop newRow 'plot      (nth 9 pre))
                  newRow (scmat:ui-set-row-prop newRow 'locked    (nth 10 pre))
                  newRow (scmat:ui-set-row-prop newRow 'desc      (nth 11 pre))
                  baseRows (sca2d:list-set-nth baseRows selIdx newRow)
                  statusMsg (strcat "Applied preset '" (nth 1 pre) "' -> layer '" newLay "'"
                                    (if keepP " (kept original name)." " (adopted preset name).")))
            (_RefreshList)
          )
        )
      )

      (defun _SplitSelectedRow ( / row rgbList baseLay usedU out idx r it nm newR)
        (if (and dispRows (>= selIdx 0) (< selIdx (length dispRows)))
          (progn
            (_CommitClusterIfNeeded)
            (setq row     (nth selIdx baseRows)
                  rgbList (sca2d:parse-rgb-list (vl-princ-to-string (cdr (assoc 'rgb row)))))
            (if (> (length rgbList) 1)
              (progn
                (setq baseLay (cdr (assoc 'layer row))
                      usedU   nil
                      out     nil
                      idx     0)
                (foreach r baseRows
                  (if (/= idx selIdx) (setq usedU (cons (strcase (cdr (assoc 'layer r))) usedU)))
                  (setq idx (1+ idx))
                )
                (setq idx 0)
                (foreach r baseRows
                  (if (= idx selIdx)
                    (foreach it rgbList
                      (setq nm    (scmat:allocate-unique-layer baseLay usedU)
                            usedU (cons (strcase nm) usedU)
                            newR  (scmat:ui-set-row-prop (scmat:ui-set-row-prop row 'layer nm) 'rgb (nth 4 it))
                            out   (cons newR out))
                    )
                    (setq out (cons r out))
                  )
                  (setq idx (1+ idx))
                )
                (setq baseRows  (reverse out)
                      curTol    0
                      statusMsg (strcat "Split '" baseLay "' into " (itoa (length rgbList)) " individual RGB rows."))
                (_RefreshList)
              )
            )
          )
        )
      )

      (defun _AddNewRow ( / usedU newLay newRow)
        (_CommitClusterIfNeeded)
        (setq usedU  (mapcar '(lambda (r) (strcase (cdr (assoc 'layer r)))) baseRows)
              newLay (scmat:allocate-unique-layer "New_Material" usedU)
              newRow (list (cons 'layer newLay) (cons 'aci 7) (cons 'rgb "180,180,180")
                           (cons 'hatch-pat "ANSI31") (cons 'h-scale 1.0) (cons 'h-angle 0.0)
                           (cons 'l-transp 0) (cons 'action "SYNC")
                           (cons 'sc-mat newLay) (cons 'preset newLay)
                           (cons 'ltype "CONTINUOUS") (cons 'lwt 25) (cons 'plot T) (cons 'locked nil) (cons 'desc ""))
              baseRows  (append baseRows (list newRow))
              selIdx    (1- (length baseRows))
              statusMsg (strcat "Added new row '" newLay "'. Edit fields or click '+ Pick Obj RGB(s)'."))
        (_RefreshList)
      )

      (defun _DeleteSelectedRow ( / idx out r delNm)
        (if (and dispRows (>= selIdx 0) (< selIdx (length dispRows)))
          (progn
            (_CommitClusterIfNeeded)
            (setq delNm (cdr (assoc 'layer (nth selIdx baseRows)))
                  idx   0
                  out   nil)
            (foreach r baseRows
              (if (/= idx selIdx) (setq out (cons r out)))
              (setq idx (1+ idx))
            )
            (setq baseRows  (reverse out)
                  selIdx    (min selIdx (1- (length baseRows)))
                  statusMsg (strcat "Deleted row '" delNm "'."))
            (_RefreshList)
          )
        )
      )

      (defun _AutoMatchAll ( / layMode usedU out r act firstRgb scMat mRes newRow allocNm cnt)
        (_ReadGlobalTiles)
        (_CommitClusterIfNeeded)
        (setq layMode (strcase (vl-princ-to-string (cdr (assoc 'layer-naming curKv))))
              usedU   nil
              out     nil
              cnt     0)
        ;; Reserve locked/skip layer names first
        (foreach r baseRows
          (if (member (strcase (vl-princ-to-string (cdr (assoc 'action r)))) '("LOCKED" "SKIP"))
            (setq usedU (cons (strcase (cdr (assoc 'layer r))) usedU))
          )
        )
        (foreach r baseRows
          (setq act (strcase (vl-princ-to-string (cdr (assoc 'action r)))))
          (if (member act '("LOCKED" "SKIP"))
            (setq out (cons r out))
            (progn
              (setq firstRgb (car (sca2d:parse-rgb-list (vl-princ-to-string (cdr (assoc 'rgb r)))))
                    scMat    (if (and (assoc 'sc-mat r) (cdr (assoc 'sc-mat r)) (/= (cdr (assoc 'sc-mat r)) ""))
                               (cdr (assoc 'sc-mat r))
                               (cdr (assoc 'layer r)))
                    mRes     (scmat:match-material (if firstRgb (nth 4 firstRgb) "180,180,180")
                               (list scMat) nil (list scMat) nil (list (cdr (assoc 'layer r))))
                    newRow   (scmat:make-card3-row scMat (cdr (assoc 'rgb r)) layMode mRes)
                    allocNm  (scmat:allocate-unique-layer (cdr (assoc 'layer newRow)) usedU)
                    usedU    (cons (strcase allocNm) usedU)
                    newRow   (scmat:ui-set-row-prop newRow 'layer allocNm)
                    cnt      (1+ cnt)
                    out      (cons newRow out))
            )
          )
        )
        (setq baseRows  (reverse out)
              statusMsg (strcat "Auto-Matched " (itoa cnt) " unlocked row(s) via User Library + CIE Lab (" layMode ")."))
        (_RefreshList)
      )

      (defun _SaveSelectedToLib ( / keepP row ok it)
        (if (_CommitInspectorToRow T)
          (if (and baseRows (>= selIdx 0) (< selIdx (length baseRows)))
            (progn
              (setq keepP (= (get_tile "chk_keep_name") "1")
                    row   (nth selIdx baseRows)
                    ok    (scmat:save-row-to-user-library row keepP))
              (if ok
                (progn
                  (setq presetChoices (scmat:ui-collect-presets-and-layers doc)
                        statusMsg     (strcat "Saved '" (cdr (assoc 'layer row)) "' to Config\\SCA2D_UserMaterials.lsp ("
                                              (if keepP "Keep Name" "Map to Layer") ")."))
                  (start_list "pop_preset")
                  (foreach it presetChoices (add_list (nth 0 it)))
                  (end_list)
                  (_RefreshList)
                )
                (progn
                  (setq statusMsg "[ERR] Could not write Config\\SCA2D_UserMaterials.lsp.")
                  (set_tile "lbl_status" statusMsg)
                )
              )
            )
          )
        )
      )

      (defun _PasteClipboard ( / txt parsed)
        (setq txt (scmat:get-clipboard-text))
        (if (and txt (> (strlen (vl-string-trim " \t\r\n" txt)) 0))
          (progn
            (setq parsed (scmat:parse-text-to-rows txt))
            (if parsed
              (progn
                (setq baseRows  parsed
                      curTol    0
                      selIdx    0
                      statusMsg (strcat "Imported " (itoa (length parsed)) " row(s) from Clipboard."))
                (_RefreshList)
              )
              (progn
                (setq statusMsg "[WARN] Clipboard had no valid material rows (need Layer, ACI, RGB).")
                (set_tile "lbl_status" statusMsg)
              )
            )
          )
          (progn
            (setq statusMsg "[WARN] Clipboard is empty.")
            (set_tile "lbl_status" statusMsg)
          )
        )
      )

      (defun _OnTolSlider (valStr / v)
        (setq v (min 60 (max 0 (atoi valStr))))
        (if (/= v curTol)
          (progn
            (setq curTol v
                  curKv  (sca2d:merge-cfg curKv (list (cons 'rgb-tolerance curTol))))
            (_RefreshList)
          )
        )
      )

      (defun _OnTolEdit (valStr / v)
        (setq v (scmat:parse-nonneg-int valStr))
        (if (null v) (setq v curTol))
        (setq curTol (min 60 (max 0 v))
              curKv  (sca2d:merge-cfg curKv (list (cons 'rgb-tolerance curTol))))
        (_RefreshList)
      )

      ;; Secondary 2-click Merge Into... picker -> returns target index in baseRows or nil
      (defun _RunMergePicker (srcIdx / srcRow candIdxList idx r mRc pickPos)
        (setq srcRow      (nth srcIdx baseRows)
              candIdxList nil
              idx         0)
        (foreach r baseRows
          (if (/= idx srcIdx) (setq candIdxList (cons idx candIdxList)))
          (setq idx (1+ idx))
        )
        (setq candIdxList (reverse candIdxList))
        (if (and candIdxList (new_dialog "sca2d_merge_pick" dclId))
          (progn
            (set_tile "lbl_merge_src"
              (strcat "Merge RGB(s) [" (cdr (assoc 'rgb srcRow)) "] from '" (cdr (assoc 'layer srcRow)) "' into:"))
            (start_list "lst_merge_targets")
            (foreach idx candIdxList
              (setq r (nth idx baseRows))
              (add_list (strcat (scmat:ui-pad (cdr (assoc 'layer r)) 26) " | ACI "
                                (scmat:ui-rpad (itoa (fix (cdr (assoc 'aci r)))) 3) " | "
                                (vl-princ-to-string (cdr (assoc 'rgb r)))))
            )
            (end_list)
            (set_tile "lst_merge_targets" "0")
            (setq pickPos 0)
            (action_tile "lst_merge_targets" "(setq pickPos (atoi $value)) (if (= $reason 4) (done_dialog 1))")
            (action_tile "accept" "(done_dialog 1)")
            (action_tile "cancel" "(done_dialog 0)")
            (setq mRc (start_dialog))
            (if (= mRc 1)
              (nth (min (1- (length candIdxList)) (max 0 pickPos)) candIdxList)
              nil
            )
          )
          nil
        )
      )

      ;; Main modal reopen loop (allows interactive nentsel / acad_colordlg / Notepad seamlessly!)
      (while loopP
        (if (not (new_dialog "sca2d_mat_mapper" dclId))
          (setq loopP nil rc 0)
          (progn
            ;; Populate static dropdowns
            (start_list "pop_preset")
            (foreach it presetChoices (add_list (nth 0 it)))
            (end_list)
            (start_list "pop_hatch")
            (foreach it *SCA2D-MAT-HATCH-CHOICES* (add_list it))
            (end_list)
            (start_list "pop_action")
            (add_list "SYNC") (add_list "LOCKED") (add_list "SKIP")
            (end_list)
            (start_list "pop_laymode")
            (add_list "SC_RAW (Keep Names)") (add_list "R2L_STUDIO (R-MAT-*)")
            (end_list)
            (start_list "pop_colmode")
            (add_list "ACI (CTB Standard)") (add_list "RGB (TrueColor)")
            (end_list)
            (start_list "pop_eprops")
            (add_list "BYBLOCK") (add_list "BYLAYER")
            (end_list)

            ;; Load global KV tiles
            (set_tile "pop_laymode"   (if (= (strcase (vl-princ-to-string (cdr (assoc 'layer-naming curKv)))) "R2L_STUDIO") "1" "0"))
            (set_tile "pop_colmode"   (if (= (strcase (vl-princ-to-string (cdr (assoc 'layer-color-mode curKv)))) "RGB") "1" "0"))
            (set_tile "pop_eprops"    (if (= (strcase (vl-princ-to-string (cdr (assoc 'entity-props curKv)))) "BYLAYER") "1" "0"))
            (set_tile "chk_hatches"   (if (= (cdr (assoc 'create-hatches curKv)) 1) "1" "0"))
            (set_tile "chk_ansi31"    (if (= (cdr (assoc 'auto-align-ansi31 curKv)) 1) "1" "0"))
            (set_tile "chk_overwrite" (if (= (cdr (assoc 'overwrite-layers curKv)) 1) "1" "0"))
            (set_tile "chk_autofill"  (if (= (cdr (assoc 'auto-fill-missing curKv)) 1) "1" "0"))
            (set_tile "edt_g_hscale"  (rtos (if (numberp (cdr (assoc 'hatch-scale-mult curKv))) (float (cdr (assoc 'hatch-scale-mult curKv))) 0.2) 2 2))
            (set_tile "edt_g_htransp" (vl-princ-to-string (if (cdr (assoc 'hatch-transp curKv)) (cdr (assoc 'hatch-transp curKv)) "50")))
            (set_tile "edt_g_hcolor"  (vl-princ-to-string (if (cdr (assoc 'hatch-color curKv)) (cdr (assoc 'hatch-color curKv)) "8")))

            ;; Disable "Update 2D Now" when called pre-staging (no live 2D views yet)
            (if (not has2dViewsP)
              (progn
                (mode_tile "btn_apply_now" 1)
                (set_tile "lbl_hatch_info" "Pre-staging mode: click 'Save to Card 3 Only'.")
              )
            )

            (_RefreshList)

            ;; Wire actions
            (action_tile "lst_rows"         "(setq selIdx (atoi $value)) (_LoadRowIntoInspector)")
            (action_tile "pop_hatch"        "(if (< (atoi $value) (1- (length *SCA2D-MAT-HATCH-CHOICES*))) (set_tile \"edt_hatch\" (nth (atoi $value) *SCA2D-MAT-HATCH-CHOICES*)))")
            (action_tile "btn_apply_preset" "(_ApplyPresetToSelected)")
            (action_tile "btn_update_row"   "(_CommitInspectorToRow nil)")
            (action_tile "btn_save_lib"     "(_SaveSelectedToLib)")
            (action_tile "btn_split"        "(_SplitSelectedRow)")
            (action_tile "btn_add"          "(_AddNewRow)")
            (action_tile "btn_del"          "(_DeleteSelectedRow)")
            (action_tile "btn_automatch"    "(_AutoMatchAll)")
            (action_tile "btn_paste"        "(_PasteClipboard)")
            (action_tile "pop_laymode"      "(_ReadGlobalTiles) (_RefreshList)")
            (action_tile "sld_rtol"         "(_OnTolSlider $value)")
            (action_tile "edt_rtol"         "(_OnTolEdit $value)")

            ;; External interactive callbacks (close modal -> run AutoCAD action -> reopen)
            (action_tile "btn_pick_ent"     "(_ReadGlobalTiles) (done_dialog 10)")
            (action_tile "btn_pick_add_rgb" "(_ReadGlobalTiles) (_CommitInspectorToRow T) (done_dialog 11)")
            (action_tile "btn_pick_lay"     "(_ReadGlobalTiles) (_CommitInspectorToRow T) (done_dialog 12)")
            (action_tile "btn_pick_aci"     "(_ReadGlobalTiles) (_CommitInspectorToRow T) (done_dialog 13)")
            (action_tile "btn_g_hcolor"     "(_ReadGlobalTiles) (done_dialog 14)")
            (action_tile "btn_autofill"     "(_ReadGlobalTiles) (done_dialog 15)")
            (action_tile "btn_notepad"      "(_ReadGlobalTiles) (_CommitInspectorToRow T) (done_dialog 16)")
            (action_tile "btn_merge"        "(_ReadGlobalTiles) (_CommitInspectorToRow T) (done_dialog 17)")

            (action_tile "btn_apply_now"    "(_ReadGlobalTiles) (if (_CommitInspectorToRow T) (done_dialog 2))")
            (action_tile "accept"           "(_ReadGlobalTiles) (if (_CommitInspectorToRow T) (done_dialog 1))")
            (action_tile "cancel"           "(done_dialog 0)")

            (setq rc (start_dialog))

            (cond
              ;; Cancel / Save / Apply & Update 2D -> exit loop!
              ((member rc '(0 1 2))
               (setq loopP nil)
              )

              ;; rc=10: Pick 3D/2D Object -> locate existing row OR add/append!
              ((= rc 10)
               (setq picked (scmat:pick-entity-color-and-layer doc "\n[S2M] Pick any 3D solid, 2D curve, region, or hatch: "))
               (if picked
                 (progn
                   (setq pickRgb  (nth 0 picked)
                         pickLay  (nth 2 picked)
                         pickComp (nth 3 picked))
                   ;; Check if pickRgb is already mapped in dispRows
                   (setq mergedIdx nil idx 0)
                   (foreach r dispRows
                     (if (and (null mergedIdx) (member (nth 1 picked) (scmat:row-rgb-ints r)))
                       (setq mergedIdx idx)
                     )
                     (setq idx (1+ idx))
                   )
                   (if mergedIdx
                     (setq selIdx    mergedIdx
                           statusMsg (strcat "Picked RGB " pickRgb " -> matched existing row '" (cdr (assoc 'layer (nth mergedIdx dispRows))) "'."))
                     (progn
                       (_CommitClusterIfNeeded)
                       (if (and baseRows (>= selIdx 0) (< selIdx (length baseRows)))
                         (progn
                           (initget "New Append Cancel")
                           (setq kw (getkword (strcat "\n[S2M] Picked RGB " pickRgb " (Layer '" pickLay "') is new [New row/Append to '"
                                                      (cdr (assoc 'layer (nth selIdx baseRows))) "'/Cancel] <New>: ")))
                           (if (null kw) (setq kw "New"))
                         )
                         (setq kw "New")
                       )
                       (cond
                         ((= kw "Append")
                          (setq r        (nth selIdx baseRows)
                                baseRows (sca2d:list-set-nth baseRows selIdx
                                           (scmat:ui-set-row-prop r 'rgb
                                             (sca2d:merge-rgb-strings (cdr (assoc 'rgb r)) pickRgb)))
                                statusMsg (strcat "Appended RGB " pickRgb " to '" (cdr (assoc 'layer r)) "'."))
                         )
                         ((= kw "New")
                          (setq newRows  (scmat:match-material pickRgb
                                           (if (> (strlen pickComp) 0) (list pickComp) nil)
                                           nil
                                           (if (> (strlen pickComp) 0) (list pickComp) nil)
                                           nil (list pickLay))
                                r        (scmat:make-card3-row
                                           (cond ((and (> (strlen pickLay) 0) (/= (strcase pickLay) "0")
                                                       (not (wcmatch (strcase pickLay) "SCA2D-*"))) pickLay)
                                                 ((> (strlen pickComp) 0) pickComp)
                                                 (T (strcat "RGB_" (vl-string-translate "," "_" pickRgb))))
                                           pickRgb (cdr (assoc 'layer-naming curKv)) newRows)
                                r        (scmat:ui-set-row-prop r 'layer
                                           (scmat:allocate-unique-layer (cdr (assoc 'layer r))
                                             (mapcar '(lambda (x) (strcase (cdr (assoc 'layer x)))) baseRows)))
                                baseRows (append baseRows (list r))
                                selIdx   (1- (length baseRows))
                                statusMsg (strcat "Added picked RGB " pickRgb " -> '" (cdr (assoc 'layer r)) "'."))
                         )
                         (T (setq statusMsg "Pick cancelled."))
                       )
                     )
                   )
                 )
                 (setq statusMsg "No object picked.")
               )
              )

              ;; rc=11: + Pick Obj RGB(s) (multi-pick loop -> appends all clicked RGBs comma-separated!)
              ((= rc 11)
               (_CommitClusterIfNeeded)
               (if (and baseRows (>= selIdx 0) (< selIdx (length baseRows)))
                 (progn
                   (setq addedCnt 0 pickLoop T)
                   (while pickLoop
                     (setq picked (scmat:pick-entity-color-and-layer doc
                                    (strcat "\n[S2M] Pick object to add its RGB to '"
                                            (cdr (assoc 'layer (nth selIdx baseRows)))
                                            "' (Enter/Esc when done): ")))
                     (if picked
                       (progn
                         (setq pickRgb  (nth 0 picked)
                               r        (nth selIdx baseRows)
                               baseRows (sca2d:list-set-nth baseRows selIdx
                                          (scmat:ui-set-row-prop r 'rgb
                                            (sca2d:merge-rgb-strings (cdr (assoc 'rgb r)) pickRgb)))
                               addedCnt (1+ addedCnt))
                         (princ (strcat "\n  + Added RGB " pickRgb " -> [" (cdr (assoc 'rgb (nth selIdx baseRows))) "]"))
                       )
                       (setq pickLoop nil)
                     )
                   )
                   (setq statusMsg (if (> addedCnt 0)
                                     (strcat "Appended " (itoa addedCnt) " picked RGB(s) to '" (cdr (assoc 'layer (nth selIdx baseRows))) "'.")
                                     "No RGB added."))
                 )
               )
              )

              ;; rc=12: Pick Layer from any drawing object
              ((= rc 12)
               (_CommitClusterIfNeeded)
               (if (and baseRows (>= selIdx 0) (< selIdx (length baseRows)))
                 (progn
                   (setq nres (nentsel "\n[S2M] Pick any object to copy its AutoCAD layer name & properties: "))
                   (if (and nres (= (type (car nres)) 'ENAME) (setq ed (entget (car nres))))
                     (progn
                       (setq lName (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0")
                             lEnt  (tblobjname "LAYER" lName)
                             lEd   (if lEnt (entget lEnt) nil)
                             lAci  (if (and lEd (assoc 62 lEd)) (abs (cdr (assoc 62 lEd))) 7)
                             lLt   (if (and lEd (assoc 6 lEd)) (cdr (assoc 6 lEd)) "CONTINUOUS")
                             lLw   (if (and lEd (assoc 370 lEd) (>= (cdr (assoc 370 lEd)) 0))
                                     (scmat:snap-lineweight (cdr (assoc 370 lEd)))
                                     25)
                             lPl   (if (and lEd (assoc 290 lEd)) (/= (cdr (assoc 290 lEd)) 0) T)
                             lLk   (if (and lEd (assoc 70 lEd)) (= (logand (cdr (assoc 70 lEd)) 4) 4) nil)
                             r     (nth selIdx baseRows)
                             r     (scmat:ui-set-row-prop r 'layer lName)
                             r     (scmat:ui-set-row-prop r 'aci   lAci)
                             r     (scmat:ui-set-row-prop r 'ltype lLt)
                             r     (scmat:ui-set-row-prop r 'lwt   lLw)
                             r     (scmat:ui-set-row-prop r 'plot  lPl)
                             r     (scmat:ui-set-row-prop r 'locked lLk)
                             baseRows  (sca2d:list-set-nth baseRows selIdx r)
                             statusMsg (strcat "Adopted layer '" lName "' (ACI " (itoa lAci) ") from drawing."))
                     )
                     (setq statusMsg "No layer picked.")
                   )
                 )
               )
              )

              ;; rc=13: Pick ACI color for selected row via native AutoCAD Color Dialog
              ((= rc 13)
               (_CommitClusterIfNeeded)
               (if (and baseRows (>= selIdx 0) (< selIdx (length baseRows)))
                 (progn
                   (setq curAci (if (numberp (cdr (assoc 'aci (nth selIdx baseRows))))
                                  (fix (cdr (assoc 'aci (nth selIdx baseRows))))
                                  7)
                         newAci (acad_colordlg curAci nil))
                   (if (and (numberp newAci) (>= newAci 1) (<= newAci 255))
                     (setq baseRows  (sca2d:list-set-nth baseRows selIdx
                                       (scmat:ui-set-row-prop (nth selIdx baseRows) 'aci newAci))
                           statusMsg (strcat "Set '" (cdr (assoc 'layer (nth selIdx baseRows))) "' color to ACI " (itoa newAci) "."))
                   )
                 )
               )
              )

              ;; rc=14: Pick global Hatch Color via native AutoCAD Color Dialog (supports BYLAYER/BYBLOCK)
              ((= rc 14)
               (setq curHCol    (strcase (vl-princ-to-string (if (cdr (assoc 'hatch-color curKv)) (cdr (assoc 'hatch-color curKv)) "8")))
                     curHColInt (cond ((= curHCol "BYBLOCK") 0)
                                      ((= curHCol "BYLAYER") 256)
                                      ((numberp (scmat:parse-nonneg-int curHCol)) (scmat:parse-nonneg-int curHCol))
                                      (T 8))
                     newHCol    (acad_colordlg curHColInt T))
               (if (numberp newHCol)
                 (setq curKv     (sca2d:merge-cfg curKv
                                   (list (cons 'hatch-color
                                           (cond ((= newHCol 0) "BYBLOCK")
                                                 ((= newHCol 256) "BYLAYER")
                                                 (T (itoa newHCol))))))
                       statusMsg (strcat "Global HATCH_COLOR set to " (cdr (assoc 'hatch-color curKv)) "."))
               )
              )

              ;; rc=15: Auto-Fill Missing RGBs from 3D + 2D entities (or manual ssget)
              ((= rc 15)
               (_CommitClusterIfNeeded)
               (setq scanTargets scanEntsOrNil)
               (if (null scanTargets)
                 (progn
                   (princ "\n[S2M] Select 3D assembly and/or 2D view blocks to scan for missing RGBs: ")
                   (setq ss (ssget))
                   (if ss
                     (progn
                       (setq i 0)
                       (while (< i (sslength ss))
                         (setq scanTargets (cons (ssname ss i) scanTargets)
                               i           (1+ i))
                       )
                     )
                   )
                 )
               )
               (if scanTargets
                 (progn
                   (setq scanRes   (scmat:scan-missing-rgbs doc scanTargets baseRows curTol (cdr (assoc 'layer-naming curKv)))
                         addedRows (nth 0 scanRes))
                   (if addedRows
                     (setq baseRows  (append baseRows addedRows)
                           selIdx    (1- (length baseRows))
                           statusMsg (strcat "Auto-Fill scanned " (itoa (nth 1 scanRes)) " ent(s) -> added "
                                             (itoa (length addedRows)) " missing RGB row(s)."))
                     (setq statusMsg (strcat "Auto-Fill scanned " (itoa (nth 1 scanRes)) " ent(s) — all RGBs already mapped!"))
                   )
                 )
                 (setq statusMsg "Auto-Fill cancelled (no objects selected).")
               )
              )

              ;; rc=16: Edit table as text (WinForms Editor / Notepad)
              ((= rc 16)
               (_CommitClusterIfNeeded)
               (setq editTxt (scmat:edit-text-dialog "SCA2D Material Table (Tab-separated; Multi-RGB comma-separated)"
                               (scmat:rows-to-text baseRows)))
               (if editTxt
                 (progn
                   (setq parsedRows (scmat:parse-text-to-rows editTxt))
                   (if parsedRows
                     (setq baseRows  parsedRows
                           curTol    0
                           selIdx    0
                           statusMsg (strcat "Loaded " (itoa (length parsedRows)) " row(s) from text editor."))
                     (setq statusMsg "[WARN] Text editor returned 0 valid rows — previous table kept.")
                   )
                 )
                 (setq statusMsg "Text edit cancelled.")
               )
              )

              ;; rc=17: Merge selected row's RGBs into another target layer row
              ((= rc 17)
               (_CommitClusterIfNeeded)
               (if (and (> (length baseRows) 1) (>= selIdx 0) (< selIdx (length baseRows)))
                 (progn
                   (setq tgtIdx (_RunMergePicker selIdx))
                   (if (and (numberp tgtIdx) (/= tgtIdx selIdx))
                     (progn
                       (setq r      (nth tgtIdx baseRows)
                             newRows nil
                             idx    0)
                       (setq r (scmat:ui-set-row-prop r 'rgb
                                 (sca2d:merge-rgb-strings (cdr (assoc 'rgb r))
                                                          (cdr (assoc 'rgb (nth selIdx baseRows)))))
                             baseRows (sca2d:list-set-nth baseRows tgtIdx r))
                       (foreach item baseRows
                         (if (/= idx selIdx) (setq newRows (cons item newRows)))
                         (setq idx (1+ idx))
                       )
                       (setq baseRows  (reverse newRows)
                             selIdx    (if (> tgtIdx selIdx) (1- tgtIdx) tgtIdx)
                             statusMsg (strcat "Merged RGBs into '" (cdr (assoc 'layer (nth selIdx baseRows)))
                                               "' -> [" (cdr (assoc 'rgb (nth selIdx baseRows))) "]."))
                     )
                   )
                 )
               )
              )
            )
          )
        )
      )

      (unload_dialog dclId)
      (_ComputeDispRows)
      (setq finalRows (if dispRows dispRows baseRows))
      (list rc curKv finalRows)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: STANDALONE COMMAND SC2D-MAT (ALIAS: S2M)
;;;   Opens Material & Hatch Mapper on a staged assembly's live Card 3, updates
;;;   Card 3 MText IN-PLACE, and optionally runs Phase D2 R2L + Hatching LIVE
;;;   on all existing 2D view blocks with ZERO SOLPROF re-projection!
;;; ----------------------------------------------------------------------------
(defun c:SC2D-MAT ( / *error* doc mspace ownerRec ownerHandle rawName liveIr c3Obj c3Rec insPt txtH
                      srcBlk zoneBox viewMap blkList pair b scanEnts has2dP
                      dlgRes rc newKv newRows oldXr newS3 s1 s2 s5
                      lockedLayers r2lRes)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (and lockedLayers (fboundp 'scbuild:restore-layer-locks))
      (scbuild:restore-layer-locks doc lockedLayers)
    )
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-MAT Error]: " msg))
    )
    (princ)
  )

  (setq ownerRec (if (fboundp 'sca2d:pick-staged-owner)
                   (sca2d:pick-staged-owner "\n[S2M] Select staged assembly (3D block, card, or gizmo): ")
                   nil))
  (if (null ownerRec)
    (princ "\n[S2M] No staged assembly found. Run S2S (SC2D-STAGE) first.")
    (progn
      (setq ownerHandle (nth 0 ownerRec)
            rawName     (nth 1 ownerRec)
            liveIr      (sca2d:ui-read-live-cards ownerHandle)
            srcBlk      (sca2d:obj-from-handle doc ownerHandle)
            zoneBox     (if (fboundp 'sca2d:zones-read-2d-box) (sca2d:zones-read-2d-box ownerHandle) nil)
            viewMap     (if (fboundp 'scbuild:collect-existing-view-blocks)
                          (scbuild:collect-existing-view-blocks ownerHandle zoneBox)
                          nil)
            blkList     nil)
      (foreach pair viewMap
        (foreach b (cdr pair)
          (if (sca2d:live-vla-p b) (setq blkList (cons b blkList)))
        )
      )
      (setq blkList  (reverse blkList)
            scanEnts (vl-remove-if-not 'sca2d:live-vla-p (cons srcBlk blkList))
            has2dP   (not (null blkList))
            dlgRes   (sca2d:mat-open-mapper doc ownerHandle rawName
                       (cdr (assoc 'card3-kv liveIr))
                       (cdr (assoc 'card3-rows liveIr))
                       scanEnts has2dP)
            rc       (nth 0 dlgRes)
            newKv    (nth 1 dlgRes)
            newRows  (nth 2 dlgRes))

      (if (member rc '(1 2))
        (progn
          (setq c3Rec (car (sca2d:cards-collect ownerHandle "CARD3"))
                c3Obj (if c3Rec (cdr (assoc 'obj c3Rec)) nil)
                insPt (if (sca2d:live-vla-p c3Obj)
                        (sca2d:variant-safearray->list (vla-get-InsertionPoint c3Obj))
                        '(0.0 0.0 0.0))
                txtH  (if (sca2d:live-vla-p c3Obj) (vla-get-Height c3Obj) 18.0))

          (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
          ;; 1. Update Card 3 MText IN-PLACE (preserving position, height & HUD mask!)
          (sca2d:card-upsert doc mspace ownerHandle "CARD3" rawName nil
            *SCA2D-CARD3-KV-SCHEMA* newKv
            "MATERIALS -> LAYERS & HATCHES (SC_RAW / R2L_STUDIO)"
            *SCA2D-CARD3-TABLE-SCHEMA* newRows
            insPt txtH T)

          ;; 2. Persist hidden provenance XRecord (SCA2D_CARD3_PROPS)
          (if (fboundp 'scmat:save-card3-props)
            (scmat:save-card3-props ownerHandle newRows)
          )

          ;; 3. Refresh Card 3 hash inside SCA2D_SYNC_BASE without disturbing Cards 1/2/5
          (if (and (fboundp 'CadSetup:ScA2dReadXrec) (fboundp 'CadSetup:ScA2dWriteXrec))
            (progn
              (setq oldXr (CadSetup:ScA2dReadXrec ownerHandle "SCA2D_SYNC_BASE")
                    s1    (if (and (listp oldXr) (>= (length oldXr) 1)) (nth 0 oldXr) "")
                    s2    (if (and (listp oldXr) (>= (length oldXr) 2)) (nth 1 oldXr) "")
                    s3    (if (fboundp 'sca2d:pack-row-hashes) (sca2d:pack-row-hashes 'layer newRows) "")
                    s5    (if (and (listp oldXr) (>= (length oldXr) 4)) (nth 3 oldXr) ""))
              (CadSetup:ScA2dWriteXrec ownerHandle "SCA2D_SYNC_BASE" (list s1 s2 s3 s5))
            )
          )

          ;; 4. When rc=2 ("Apply & Update 2D Now"), execute Phase D2 R2L + Hatching LIVE (ZERO SOLPROF!)
          (if (and (= rc 2) blkList (fboundp 'scproj:apply-card3-r2l-on-blocks-ex))
            (progn
              (if (fboundp 'scbuild:unlock-all-layers)
                (setq lockedLayers (scbuild:unlock-all-layers doc))
              )
              (setq r2lRes (vl-catch-all-apply 'scproj:apply-card3-r2l-on-blocks-ex
                             (list doc blkList newKv newRows ownerHandle T)))
              (if (and lockedLayers (fboundp 'scbuild:restore-layer-locks))
                (progn
                  (scbuild:restore-layer-locks doc lockedLayers)
                  (setq lockedLayers nil)
                )
              )
              (if (and (not (vl-catch-all-error-p r2lRes)) (listp r2lRes))
                (princ (strcat "\n[S2M OK] Updated Card 3 & re-hatched " (itoa (length blkList))
                               " view block(s) with ZERO SOLPROF: "
                               (itoa (nth 0 r2lRes)) " relayered | "
                               (itoa (nth 1 r2lRes)) " section hatch(es) | "
                               (itoa (nth 2 r2lRes)) " elev fill(s)"
                               (if (> (nth 3 r2lRes) 0) (strcat " | " (itoa (nth 3 r2lRes)) " reverted") "")
                               "."))
                (princ "\n[S2M WARN] Card 3 saved, but live 2D update encountered an error (run S2B to retry).")
              )
            )
            (princ (strcat "\n[S2M OK] Saved " (itoa (length newRows))
                           " material row(s) to Card 3 MText"
                           (if has2dP " (run S2B or click 'Apply & Update 2D Now' to push to 2D)."
                                      " (run S2B to generate 2D views).")))
          )
          (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
        )
      )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/12_SCA2D_Material_Mapper.lsp] Interactive Material & Hatch Mapper loaded (SC2D-MAT / S2M).")
)
(princ)
