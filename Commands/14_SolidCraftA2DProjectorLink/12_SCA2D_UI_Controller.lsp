;;; ============================================================================
;;; 12_SCA2D_UI_Controller.lsp - 2-Way Setup DCL <-> 5 Live MText Cards (S2D)
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Thin 2-Way UI Controller
;;; Commands : SC2D (Alias: S2D)
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: READ ALL 5 LIVE MTEXT CARDS BACK INTO UNIFIED IR (2-WAY SYNC)
;;; ----------------------------------------------------------------------------
(defun sca2d:ui-read-live-cards (ownerHandle / c1 c2 c3 c4 c5 p1 p2 p3 p4 p5 rawName)
  (setq c1 (car (sca2d:cards-collect ownerHandle "CARD1"))
        c2 (car (sca2d:cards-collect ownerHandle "CARD2"))
        c3 (car (sca2d:cards-collect ownerHandle "CARD3"))
        c4 (car (sca2d:cards-collect ownerHandle "CARD4"))
        c5 (car (sca2d:cards-collect ownerHandle "CARD5"))
        rawName (if c1 (cdr (assoc 'raw-name (cdr (assoc 'meta c1)))) "Staged_Assembly")
        p1 (if c1 (sca2d:card-parse (cdr (assoc 'obj c1)) *SCA2D-CARD1-KV-SCHEMA* *SCA2D-CARD1-TABLE-SCHEMA*) nil)
        p2 (if c2 (sca2d:card-parse (cdr (assoc 'obj c2)) nil *SCA2D-CARD2-TABLE-SCHEMA*) nil)
        p3 (if c3 (sca2d:card-parse (cdr (assoc 'obj c3)) *SCA2D-CARD3-KV-SCHEMA* *SCA2D-CARD3-TABLE-SCHEMA*) nil)
        p4 (if c4 (sca2d:card-parse (cdr (assoc 'obj c4)) *SCA2D-CARD4-KV-SCHEMA* nil) nil)
        p5 (if c5 (sca2d:card-parse (cdr (assoc 'obj c5)) nil *SCA2D-CARD5-TABLE-SCHEMA*) nil))

  (list
    (cons 'drawing-name rawName)
    (cons 'card1-kv     (if p1 (sca2d:merge-cfg *SCA2D-CFG* (nth 0 p1)) *SCA2D-CFG*))
    (cons 'card1-rows   (if p1 (nth 1 p1) nil))
    (cons 'card2-rows   (if p2 (nth 1 p2) nil))
    (cons 'card3-kv     (if p3 (sca2d:merge-cfg *SCA2D-CFG* (nth 0 p3)) *SCA2D-CFG*))
    (cons 'card3-rows   (if p3 (nth 1 p3) nil))
    (cons 'card4-kv     (if p4 (sca2d:merge-cfg *SCA2D-CFG* (nth 0 p4)) *SCA2D-CFG*))
    (cons 'card5-rows   (if p5 (nth 1 p5) nil)))
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: 2-WAY SETUP & DASHBOARD DCL CONTROLLER
;;; Returns: (list actionCode scPath selectedDrawId updatedIrData)
;;;   actionCode: 0=Cancel | 1=Stage/Apply | 2=PickCAD | 3=SyncFromSC
;;; ----------------------------------------------------------------------------
(defun sca2d:ui-pad (s w / out)
  (setq out (if (and s (= (type s) 'STR)) s (if s (vl-princ-to-string s) "-")))
  (if (> (strlen out) w) (setq out (substr out 1 w)))
  (while (< (strlen out) w) (setq out (strcat out " ")))
  out
)

(defun sca2d:ui-show-dialog (isExistingP scPath irData drawingList /
                             dclPath dclId act curTab curMode curDrawId curScPath curIr curNotice
                             c1Kv c4Kv projIdx gridIdx res
                             _FillDrawings _RefreshPreview _LoadStateIntoTiles _ReadTilesIntoIr _OnPickSc _OnSelectDraw _OnModeChange)
  (setq dclPath (sca2d:ui-path "SolidCraftA2D.dcl"))
  (if (or (null dclPath) (not (findfile dclPath)))
    (progn
      (princ "\n[SCA2D UI ERR] Could not locate UI\\SolidCraftA2D.dcl.")
      (list 0 scPath nil irData)
    )
    (progn
      (setq dclId     (load_dialog dclPath)
            curScPath (if scPath scPath "")
            curIr     irData
            curNotice nil
            curTab    "tab_views"
            curDrawId (if (and curIr (assoc 'drawing-id (cdr (assoc 'card1-kv curIr))))
                        (cdr (assoc 'drawing-id (cdr (assoc 'card1-kv curIr))))
                        "AUTO")
            curMode   (if (and curIr (assoc 'source-mode (cdr (assoc 'card1-kv curIr))))
                        (cdr (assoc 'source-mode (cdr (assoc 'card1-kv curIr))))
                        (if (/= curScPath "") "SC_DRAWING" "BASELINE")))

      (defun _FillDrawings ( / d items)
        (start_list "pop_drawing")
        (if drawingList
          (foreach d drawingList
            (add_list (strcat (nth 1 d) " (" (itoa (nth 2 d)) " sht, " (itoa (nth 3 d)) " vw)"))
          )
          (add_list "(No SolidCraft drawings — Baseline / AutoKDE)")
        )
        (end_list)
        (set_tile "pop_drawing" "0")
      )

      (defun _RefreshPreview ( / lines r)
        (setq lines nil)
        (cond
          ((= curTab "tab_views")
           (set_tile "lbl_preview_hdr" "CODE  | KIND       | SHEET  | SCALE | LABEL")
           (if curIr
             (foreach r (cdr (assoc 'card2-rows curIr))
               (setq lines
                 (cons (strcat (sca2d:ui-pad (cdr (assoc 'code r)) 5) " | "
                               (sca2d:ui-pad (cdr (assoc 'kind r)) 10) " | "
                               (sca2d:ui-pad (cdr (assoc 'sheet r)) 6) " | "
                               (sca2d:ui-pad (cdr (assoc 'scale r)) 5) " | "
                               (vl-princ-to-string (cdr (assoc 'label r))))
                       lines))
             )
           )
          )
          ((= curTab "tab_mats")
           (set_tile "lbl_preview_hdr" "SC MATERIAL / LAYER        | ACI | RGB         | HATCH    | ACTION")
           (if curIr
             (foreach r (cdr (assoc 'card3-rows curIr))
               (setq lines
                 (cons (strcat (sca2d:ui-pad (cdr (assoc 'layer r)) 26) " | "
                               (sca2d:ui-pad (cdr (assoc 'aci r)) 3) " | "
                               (sca2d:ui-pad (cdr (assoc 'rgb r)) 11) " | "
                               (sca2d:ui-pad (cdr (assoc 'hatch-pat r)) 8) " | "
                               (vl-princ-to-string (cdr (assoc 'action r))))
                       lines))
             )
           )
          )
          (T
           (set_tile "lbl_preview_hdr" "PATH    | COMPONENT TREE [xN]                | VIS | MODE   | OPAC")
           (if curIr
             (foreach r (cdr (assoc 'card5-rows curIr))
               (setq lines
                 (cons (strcat (sca2d:ui-pad (cdr (assoc 'path r)) 7) " | "
                               (sca2d:ui-pad (cdr (assoc 'node-tree r)) 34) " | "
                               (sca2d:ui-pad (cdr (assoc 'vis r)) 3) " | "
                               (sca2d:ui-pad (cdr (assoc 'mode r)) 6) " | "
                               (vl-princ-to-string (cdr (assoc 'opac r))))
                       lines))
             )
           )
          )
        )
        (start_list "lst_preview")
        (if lines
          (foreach r (reverse lines) (add_list r))
          (add_list "(No items populated yet)")
        )
        (end_list)
        (if curNotice
          (set_tile "lbl_summary" curNotice)
          (if curIr
            (set_tile "lbl_summary"
              (strcat "Sheets: " (itoa (length (cdr (assoc 'card1-rows curIr))))
                      " | Views: " (itoa (length (cdr (assoc 'card2-rows curIr))))
                      " | Materials: " (itoa (length (cdr (assoc 'card3-rows curIr))))
                      " | Tree Nodes: " (itoa (length (cdr (assoc 'card5-rows curIr))))))
          )
        )
      )

      (defun _LoadStateIntoTiles ( / k1 k4 isStep hasDraws)
        (setq k1       (if curIr (cdr (assoc 'card1-kv curIr)) *SCA2D-CFG*)
              k4       (if curIr (cdr (assoc 'card4-kv curIr)) *SCA2D-CFG*)
              isStep   (and (/= curScPath "") (sca2d:is-step-file-p curScPath))
              hasDraws (and (not isStep) (not (null drawingList))))
        (set_tile "lbl_source"
          (cond
            (isStep
             (strcat "Source [Direct STEP]: " (vl-filename-base curScPath) (vl-filename-extension curScPath)))
            ((/= curScPath "")
             (strcat "Source [SolidCraft .sc]: " (vl-filename-base curScPath) (vl-filename-extension curScPath)))
            (isExistingP
             "Source: Staged AutoCAD Assembly (Live MText Cards)")
            (T
             "Source: <Pick .sc / .step File or Select 3D CAD>")))
        ;; Auto-lock invalid SolidCraft drawing modes when direct STEP or 0-drawing .sc is loaded
        (mode_tile "mode_sc"  (if (or hasDraws (and isExistingP (not isStep))) 0 1))
        (mode_tile "mode_hyb" (if (or hasDraws (and isExistingP (not isStep))) 0 1))
        (mode_tile "pop_drawing" (if hasDraws 0 1))
        (set_tile "rad_mode"
          (cond ((= curMode "BASELINE") "mode_base")
                ((= curMode "AUTOKDE")  "mode_auto")
                ((= curMode "HYBRID")   "mode_hyb")
                (T "mode_sc")))
        (start_list "pop_proj") (add_list "FIRST") (add_list "THIRD") (end_list)
        (set_tile "pop_proj" (if (= (cdr (assoc 'projection k1)) "THIRD") "1" "0"))
        (start_list "pop_grid") (add_list "SHEET_ROW") (add_list "ORTHO_ALIGNED") (end_list)
        (set_tile "pop_grid" (if (= (cdr (assoc 'grid-mode k1)) "ORTHO_ALIGNED") "1" "0"))
        (set_tile "tog_hidden"   (if (= (cdr (assoc 'show-hidden k4)) 1) "1" "0"))
        (set_tile "tog_elevfill" (if (= (cdr (assoc 'enable-elev-fill k4)) 1) "1" "0"))
        (set_tile "tog_bom"      (if (= (cdr (assoc 'enable-bom-table k4)) 1) "1" "0"))
        (set_tile "tog_rev"      (if (= (cdr (assoc 'enable-rev-table k4)) 1) "1" "0"))
        (set_tile "tog_anticoll" (if (= (cdr (assoc 'anti-collision k4)) 1) "1" "0"))
        (set_tile "tog_ps2d"     (if (= (cdr (assoc 'create-2d-sheets k4)) 1) "1" "0"))
        (set_tile "tog_ps3d"     (if (= (cdr (assoc 'create-3d-sheet k4)) 1) "1" "0"))
        (set_tile "rad_tab" curTab)
        (if isExistingP
          (set_tile "accept" "Apply Edits to 5 MText Cards")
        )
        (mode_tile "btn_sync" (if (and isExistingP (/= curScPath "")) 0 1))
        (_FillDrawings)
        (_RefreshPreview)
      )

      (defun _ReadTilesIntoIr ( / k1 k4)
        (if curIr
          (progn
            (setq k1 (sca2d:merge-cfg (cdr (assoc 'card1-kv curIr))
                       (list
                         (cons 'source-mode curMode)
                         (cons 'drawing-id  curDrawId)
                         (cons 'projection  (if (= (get_tile "pop_proj") "1") "THIRD" "FIRST"))
                         (cons 'grid-mode   (if (= (get_tile "pop_grid") "1") "ORTHO_ALIGNED" "SHEET_ROW"))))
                  k4 (sca2d:merge-cfg (cdr (assoc 'card4-kv curIr))
                       (list
                         (cons 'show-hidden      (atoi (get_tile "tog_hidden")))
                         (cons 'enable-elev-fill (atoi (get_tile "tog_elevfill")))
                         (cons 'enable-bom-table (atoi (get_tile "tog_bom")))
                         (cons 'enable-rev-table (atoi (get_tile "tog_rev")))
                         (cons 'anti-collision   (atoi (get_tile "tog_anticoll")))
                         (cons 'create-2d-sheets (atoi (get_tile "tog_ps2d")))
                         (cons 'create-3d-sheet  (atoi (get_tile "tog_ps3d"))))))
            (setq curIr (subst (cons 'card1-kv k1) (assoc 'card1-kv curIr) curIr)
                  curIr (subst (cons 'card4-kv k4) (assoc 'card4-kv curIr) curIr))
          )
        )
      )

      (defun _OnPickSc ( / picked insp tr sibSc treeRes rawTree c5Rows trItem matRows)
        (if (fboundp 'CadSetup:ScA2dPickFile)
          (progn
            (setq picked (CadSetup:ScA2dPickFile "Select SolidCraft (.sc) or STEP (.step) File" curScPath))
            (if picked
              (progn
                (setq curScPath picked
                      curNotice nil)
                (cond
                  ;; Direct STEP (.step / .stp) -> bypass SolidCraft ZIP/CLI completely!
                  ((sca2d:is-step-file-p picked)
                   (setq drawingList nil
                         curMode     "BASELINE"
                         curDrawId   "BASELINE"
                         curIr       (cadr (sca2d:synthesize-baseline-ir (vl-filename-base picked) "ISO_A3_L"))
                         sibSc       (sca2d:find-sibling-sc picked)
                         curNotice   (if sibSc
                                       (strcat "[Direct STEP] Note: sibling " (vl-filename-base sibSc)
                                               (vl-filename-extension sibSc) " found — pick .sc for SC drawings/BOM.")
                                       "[Direct STEP] Bypassing SolidCraft CLI -> AcTranslators.exe + Baseline/AutoKDE."))
                  )
                  ;; SolidCraft archive (.sc / .solidcraft)
                  ((sca2d:is-sc-file-p picked)
                   (setq insp        (CadSetup:ScA2dInspectArchive picked)
                         drawingList (if (and (listp insp) (= (car insp) "OK")) (nth 2 insp) nil))
                   (if drawingList
                     (progn
                       (setq tr (sca2d:translate-sc-drawing picked nil))
                       (if (and (listp tr) (= (car tr) "OK"))
                         (setq curIr     (cadr tr)
                               curMode   "SC_DRAWING"
                               curDrawId (cdr (assoc 'drawing-id (cdr (assoc 'card1-kv curIr)))))
                         (setq curIr     (cadr (sca2d:synthesize-baseline-ir (vl-filename-base picked) "ISO_A3_L"))
                               curMode   "BASELINE"
                               curDrawId "BASELINE")
                       )
                     )
                     ;; 0 drawings inside .sc -> clean fallback to BASELINE while keeping SC materials & grouped tree!
                     (progn
                       (setq curMode   "BASELINE"
                             curDrawId "BASELINE"
                             curIr     (cadr (sca2d:synthesize-baseline-ir (vl-filename-base picked) "ISO_A3_L"))
                             matRows   (if (fboundp 'sca2d:seed-materials-from-sc) (sca2d:seed-materials-from-sc picked nil) nil)
                             treeRes   (if (fboundp 'CadSetup:ScA2dReadComponentTree) (CadSetup:ScA2dReadComponentTree picked) nil)
                             c5Rows    nil)
                       (if (and (listp treeRes) (= (car treeRes) "OK"))
                         (foreach trItem (cadr treeRes)
                           (setq c5Rows
                             (cons (list (cons 'path       (nth 0 trItem))
                                         (cons 'node-tree  (nth 2 trItem))
                                         (cons 'vis        "ON")
                                         (cons 'mode       "NORMAL")
                                         (cons 'opac       100)
                                         (cons 'views-hide "-")
                                         (cons 'mat-ovr    "-"))
                                   c5Rows))
                         )
                       )
                       (if matRows (setq curIr (subst (cons 'card3-rows matRows) (assoc 'card3-rows curIr) curIr)))
                       (if c5Rows  (setq curIr (subst (cons 'card5-rows (reverse c5Rows)) (assoc 'card5-rows curIr) curIr)))
                       (setq curNotice "[SolidCraft .sc — 0 drawings] Using Baseline/AutoKDE + SC Materials & Component Tree.")
                     )
                   )
                  )
                  ;; Any other unsupported extension
                  (T
                   (setq drawingList nil
                         curMode     "BASELINE"
                         curDrawId   "BASELINE"
                         curIr       (cadr (sca2d:synthesize-baseline-ir (vl-filename-base picked) "ISO_A3_L"))
                         curNotice   (strcat "[Notice] Treating " (sca2d:file-ext-upper picked) " as direct CAD/Baseline."))
                  )
                )
                (_LoadStateIntoTiles)
              )
            )
          )
        )
      )

      (defun _OnSelectDraw (idxStr / idx d tr)
        (setq idx (atoi idxStr))
        (if (and drawingList (< idx (length drawingList)) (/= curScPath ""))
          (progn
            (setq d  (nth idx drawingList)
                  tr (sca2d:translate-sc-drawing curScPath (nth 0 d)))
            (if (and (listp tr) (= (car tr) "OK"))
              (progn
                (setq curIr     (cadr tr)
                      curDrawId (nth 0 d))
                (_RefreshPreview)
              )
            )
          )
        )
      )

      (defun _OnModeChange (val / baseName prevC3 prevC5 freshBase)
        (setq curMode (cond ((= val "mode_base") "BASELINE")
                            ((= val "mode_auto") "AUTOKDE")
                            ((= val "mode_hyb")  "HYBRID")
                            (T "SC_DRAWING")))
        (if (and (member curMode '("BASELINE" "AUTOKDE"))
                 (or (null curIr) (/= (cdr (assoc 'source-mode (cdr (assoc 'card1-kv curIr)))) curMode)))
          (progn
            (setq baseName  (if (/= curScPath "") (vl-filename-base curScPath) "Assembly")
                  prevC3    (if curIr (cdr (assoc 'card3-rows curIr)) nil)
                  prevC5    (if curIr (cdr (assoc 'card5-rows curIr)) nil)
                  freshBase (cadr (sca2d:synthesize-baseline-ir baseName "ISO_A3_L")))
            ;; Preserve already-loaded SolidCraft materials & component tree!
            (if prevC3 (setq freshBase (subst (cons 'card3-rows prevC3) (assoc 'card3-rows freshBase) freshBase)))
            (if prevC5 (setq freshBase (subst (cons 'card5-rows prevC5) (assoc 'card5-rows freshBase) freshBase)))
            (setq curIr freshBase)
            (set_tile "pop_grid" "1")
            (_RefreshPreview)
          )
        )
      )

      (if (not (new_dialog "sca2d_setup" dclId))
        (progn
          (unload_dialog dclId)
          (list 0 curScPath curDrawId curIr)
        )
        (progn
          (_LoadStateIntoTiles)
          (action_tile "btn_pick_sc"  "(_OnPickSc)")
          (action_tile "btn_pick_cad" "(_ReadTilesIntoIr) (done_dialog 2)")
          (action_tile "pop_drawing"  "(_OnSelectDraw $value)")
          (action_tile "rad_mode"     "(_OnModeChange $value)")
          (action_tile "rad_tab"      "(setq curTab $value) (_RefreshPreview)")
          (action_tile "btn_sync"     "(_ReadTilesIntoIr) (done_dialog 3)")
          (action_tile "accept"       "(_ReadTilesIntoIr) (done_dialog 1)")
          (action_tile "cancel"       "(done_dialog 0)")
          (setq act (start_dialog))
          (unload_dialog dclId)
          (list act curScPath curDrawId curIr)
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: COMMAND SC2D (ALIAS: S2D) — 2-WAY DASHBOARD ON STAGED ASSEMBLY
;;; ----------------------------------------------------------------------------
(defun c:SC2D ( / *error* doc mspace cards ownerMap c own meta selOwner es vlaObj
                  linkRec scPath insp drawList liveIr dlgRes act newIr c1Rec insPt txtH)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D Error]: " msg))
    )
    (princ)
  )

  ;; Discover staged assemblies via CARD1 MText cards
  (setq cards (sca2d:cards-collect nil "CARD1") ownerMap nil)
  (foreach c cards
    (setq meta (cdr (assoc 'meta c))
          own  (cdr (assoc 'owner meta)))
    (if (not (assoc own ownerMap)) (setq ownerMap (cons (cons own c) ownerMap)))
  )
  (setq ownerMap (reverse ownerMap))

  (cond
    ((null ownerMap)
     ;; No staged assembly yet -> delegate straight to SC2D-STAGE (S2S)!
     (if (fboundp 'c:SC2D-STAGE)
       (c:SC2D-STAGE)
       (princ "\n[SC2D] No staged assemblies found. Run SC2D-STAGE (S2S) first.")
     )
    )
    (T
     (if (= (length ownerMap) 1)
       (setq selOwner (car (car ownerMap)))
       (progn
         (setq es (entsel "\n[SC2D] Select any MText card or gizmo of target staged assembly: "))
         (if (and es (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es)))))
           (progn
             (setq meta (or (sca2d:card-read-xrec vlaObj) (if (fboundp 'sca2d:gizmo-read-meta) (sca2d:gizmo-read-meta vlaObj) nil)))
             (if meta (setq selOwner (cdr (assoc 'owner meta))))
           )
         )
       )
     )
     (if selOwner
       (progn
         (setq linkRec  (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec selOwner "SCA2D_LINK") nil)
               scPath   (if (and (listp linkRec) (car linkRec)) (car linkRec) "")
               drawList nil)
         (if (and (/= scPath "") (findfile scPath) (fboundp 'CadSetup:ScA2dInspectArchive))
           (progn
             (setq insp (CadSetup:ScA2dInspectArchive scPath))
             (if (and (listp insp) (= (car insp) "OK")) (setq drawList (nth 2 insp)))
           )
         )
         (setq liveIr (sca2d:ui-read-live-cards selOwner)
               dlgRes (sca2d:ui-show-dialog T scPath liveIr drawList)
               act    (nth 0 dlgRes)
               newIr  (nth 3 dlgRes))
         (cond
           ((= act 1)
            (setq c1Rec (car (sca2d:cards-collect selOwner "CARD1"))
                  insPt (if c1Rec
                          (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint (cdr (assoc 'obj c1Rec)))))
                          '(0.0 0.0 0.0))
                  txtH  (if c1Rec (vla-get-Height (cdr (assoc 'obj c1Rec))) 18.0))
            (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
            (sca2d:cards-spawn-cluster doc mspace selOwner (cdr (assoc 'drawing-name newIr))
              (if (/= scPath "") (strcat "SC_LINK: " (vl-filename-base scPath) (vl-filename-extension scPath)) nil)
              insPt txtH newIr)
            (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
            (princ "\n[SC2D OK] Synced DCL edits back into all 5 live MText cards.")
           )
           ((= act 3)
            (if (fboundp 'c:SC2D-SYNC) (c:SC2D-SYNC))
           )
         )
       )
     )
    )
  )
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/12_SCA2D_UI_Controller.lsp] 2-Way Setup DCL controller loaded (SC2D).")
)
(princ)
