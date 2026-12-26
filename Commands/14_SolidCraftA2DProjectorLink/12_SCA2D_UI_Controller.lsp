;;; ============================================================================
;;; 12_SCA2D_UI_Controller.lsp - 2-Way Setup DCL <-> 5 Live MText Cards (S2D)
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 4 - Hardened Thin 2-Way UI Controller
;;; Commands : SC2D (Alias: S2D)
;;; Fixes    :
;;;   - Eliminates Card 1 / Card 3 KV clobbering via strict per-card schema filtering
;;;   - Guards CadSetup:ScA2dInspectArchive on Direct STEP assemblies
;;;   - Wires Card 3 LAYER_NAMING (SC_RAW | R2L_STUDIO) with live preview retargeting
;;;   - Updates cards IN PLACE (preserving user positions & SC_LINK banner!)
;;;   - Allows selecting 3D assembly block directly when multiple assemblies exist
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; SECTION 1: READ ALL 5 LIVE MTEXT CARDS BACK INTO UNIFIED IR (ZERO CLOBBER!)
;;; ----------------------------------------------------------------------------
(defun sca2d:ui-read-live-cards (ownerHandle / c1 c2 c3 c4 c5 p1 p2 p3 p4 p5 rawName
                                               c1Kv c3Kv c4Kv mergedCfg linkBan)
  (setq c1 (car (sca2d:cards-collect ownerHandle "CARD1"))
        c2 (car (sca2d:cards-collect ownerHandle "CARD2"))
        c3 (car (sca2d:cards-collect ownerHandle "CARD3"))
        c4 (car (sca2d:cards-collect ownerHandle "CARD4"))
        c5 (car (sca2d:cards-collect ownerHandle "CARD5"))
        rawName (if c1 (cdr (assoc 'raw-name (cdr (assoc 'meta c1)))) "Staged_Assembly")
        linkBan (if c1 (sca2d:card-extract-link-banner (cdr (assoc 'obj c1))) nil)
        p1 (if c1 (sca2d:card-parse (cdr (assoc 'obj c1)) *SCA2D-CARD1-KV-SCHEMA* *SCA2D-CARD1-TABLE-SCHEMA*) nil)
        p2 (if c2 (sca2d:card-parse (cdr (assoc 'obj c2)) nil *SCA2D-CARD2-TABLE-SCHEMA*) nil)
        p3 (if c3 (sca2d:card-parse (cdr (assoc 'obj c3)) *SCA2D-CARD3-KV-SCHEMA* *SCA2D-CARD3-TABLE-SCHEMA*) nil)
        p4 (if c4 (sca2d:card-parse (cdr (assoc 'obj c4)) *SCA2D-CARD4-KV-SCHEMA* nil) nil)
        p5 (if c5 (sca2d:card-parse (cdr (assoc 'obj c5)) nil *SCA2D-CARD5-TABLE-SCHEMA*) nil)
        ;; Filter each card's KV strictly to its own schema so merging NEVER clobbers sibling cards!
        c1Kv (sca2d:filter-cfg-by-schema (if p1 (nth 0 p1) nil) *SCA2D-CARD1-KV-SCHEMA*)
        c3Kv (sca2d:filter-cfg-by-schema (if p3 (nth 0 p3) nil) *SCA2D-CARD3-KV-SCHEMA*)
        c4Kv (sca2d:filter-cfg-by-schema (if p4 (nth 0 p4) nil) *SCA2D-CARD4-KV-SCHEMA*)
        mergedCfg (sca2d:merge-cfg *SCA2D-CFG* (append c1Kv c3Kv c4Kv)))

  (list
    (cons 'owner-handle ownerHandle)
    (cons 'drawing-name rawName)
    (cons 'link-banner  linkBan)
    (cons 'merged-cfg   mergedCfg)
    (cons 'card1-kv     c1Kv)
    (cons 'card1-rows   (if p1 (nth 1 p1) nil))
    (cons 'card2-rows   (if p2 (nth 1 p2) nil))
    (cons 'card3-kv     c3Kv)
    (cons 'card3-rows   (if (and p3 (fboundp 'scmat:enrich-card3-rows))
                          (scmat:enrich-card3-rows (nth 1 p3) (scmat:read-card3-props ownerHandle))
                          (if p3 (nth 1 p3) nil)))
    (cons 'card4-kv     c4Kv)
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
                             dclPath dclId act loopP curTab curMode curDrawId curScPath curIr curNotice
                             doc ownH srcBlk zoneBox viewMap blkList pair b scanEnts mapRes mapRc
                             _FillDrawings _RefreshPreview _LoadStateIntoTiles _ReadTilesIntoIr
                             _OnPickSc _OnSelectDraw _OnModeChange _OnLayModeChange)
  (setq dclPath (sca2d:ui-path "SolidCraftA2D.dcl"))
  (if (or (null dclPath) (not (findfile dclPath)))
    (progn
      (princ "\n[SCA2D UI ERR] Could not locate UI\\SolidCraftA2D.dcl.")
      (list 0 scPath nil irData)
    )
    (progn
      (setq dclId     (load_dialog dclPath)
            curScPath (if (and scPath (= (type scPath) 'STR)) scPath "")
            curIr     irData
            curNotice nil
            curTab    "tab_views"
            curDrawId (if (and curIr (assoc 'drawing-id (cdr (assoc 'card1-kv curIr))))
                        (cdr (assoc 'drawing-id (cdr (assoc 'card1-kv curIr))))
                        "AUTO")
            curMode   (if (and curIr (assoc 'source-mode (cdr (assoc 'card1-kv curIr))))
                        (cdr (assoc 'source-mode (cdr (assoc 'card1-kv curIr))))
                        (if (and (/= curScPath "") (sca2d:is-sc-file-p curScPath) drawingList)
                          "SC_DRAWING"
                          "BASELINE")))

      (defun _FillDrawings ( / d idx selIdx)
        (setq selIdx 0 idx 0)
        (start_list "pop_drawing")
        (if drawingList
          (foreach d drawingList
            (add_list (strcat (nth 1 d) " (" (itoa (nth 2 d)) " sht, " (itoa (nth 3 d)) " vw)"))
            (if (and curDrawId (= (strcase (nth 0 d)) (strcase curDrawId)))
              (setq selIdx idx)
            )
            (setq idx (1+ idx))
          )
          (add_list "(No SolidCraft drawings — Baseline / AutoKDE)")
        )
        (end_list)
        (set_tile "pop_drawing" (itoa selIdx))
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
           (set_tile "lbl_preview_hdr" "LAYER NAME            | ACI | RGB(S)             | HATCH    | ACT")
           (if curIr
             (foreach r (cdr (assoc 'card3-rows curIr))
               (setq lines
                 (cons (strcat (sca2d:ui-pad (cdr (assoc 'layer r)) 21) " | "
                               (sca2d:ui-pad (cdr (assoc 'aci r)) 3) " | "
                               (sca2d:ui-pad (cdr (assoc 'rgb r)) 18) " | "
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

      (defun _LoadStateIntoTiles ( / k1 k3 k4 isStep hasDraws layMode)
        (setq k1       (if curIr (cdr (assoc 'card1-kv curIr)) *SCA2D-CFG*)
              k3       (if curIr (cdr (assoc 'card3-kv curIr)) *SCA2D-CFG*)
              k4       (if curIr (cdr (assoc 'card4-kv curIr)) *SCA2D-CFG*)
              isStep   (and (/= curScPath "") (sca2d:is-step-file-p curScPath))
              hasDraws (and (not isStep) (not (null drawingList)))
              layMode  (strcase (vl-princ-to-string (if (assoc 'layer-naming k3) (cdr (assoc 'layer-naming k3)) "SC_RAW"))))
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
        (mode_tile "mode_sc"  (if (or hasDraws (and isExistingP (not isStep) (/= curScPath ""))) 0 1))
        (mode_tile "mode_hyb" (if (or hasDraws (and isExistingP (not isStep) (/= curScPath ""))) 0 1))
        (mode_tile "pop_drawing" (if hasDraws 0 1))
        (set_tile "rad_mode"
          (cond ((= curMode "BASELINE") "mode_base")
                ((= curMode "AUTOKDE")  "mode_auto")
                ((= curMode "HYBRID")   "mode_hyb")
                (T "mode_sc")))
        (start_list "pop_proj") (add_list "FIRST") (add_list "THIRD") (end_list)
        (set_tile "pop_proj" (if (= (cdr (assoc 'projection k1)) "THIRD") "1" "0"))
        (start_list "pop_grid")
        (add_list "A2B_CANONICAL (Legacy 2-Row + Datum Lock)")
        (add_list "SHEET_ROW (Adaptive SC Sheet Bands)")
        (add_list "ORTHO_ALIGNED (First/Third Angle Cross)")
        (add_list "COMPACT_PACK (MaxRects Tight Pack)")
        (end_list)
        (set_tile "pop_grid"
          (cond ((= (cdr (assoc 'grid-mode k1)) "SHEET_ROW")     "1")
                ((= (cdr (assoc 'grid-mode k1)) "ORTHO_ALIGNED") "2")
                ((= (cdr (assoc 'grid-mode k1)) "COMPACT_PACK")  "3")
                (T "0")))
        (start_list "pop_laymode") (add_list "SC_RAW (SolidCraft Names)") (add_list "R2L_STUDIO (Db_RealisticLayers)") (end_list)
        (set_tile "pop_laymode" (if (= layMode "R2L_STUDIO") "1" "0"))
        (set_tile "tog_hidden"   (if (= (cdr (assoc 'show-hidden k4)) 1) "1" "0"))
        (set_tile "tog_elevfill" (if (= (cdr (assoc 'enable-elev-fill k4)) 1) "1" "0"))
        (set_tile "tog_bom"      (if (= (cdr (assoc 'enable-bom-table k4)) 1) "1" "0"))
        (set_tile "tog_rev"      (if (= (cdr (assoc 'enable-rev-table k4)) 1) "1" "0"))
        (set_tile "tog_anticoll" (if (= (cdr (assoc 'anti-collision k4)) 1) "1" "0"))
        (set_tile "tog_ps2d"     (if (= (cdr (assoc 'create-2d-sheets k4)) 1) "1" "0"))
        (set_tile "tog_ps3d"     (if (= (cdr (assoc 'create-3d-sheet k4)) 1) "1" "0"))
        (set_tile "rad_tab" curTab)
        (if isExistingP
          (set_tile "accept" "Update Staged Assembly & 5 Cards")
        )
        (mode_tile "btn_sync" (if (and isExistingP (/= curScPath "")) 0 1))
        (_FillDrawings)
        (_RefreshPreview)
      )

      (defun _ReadTilesIntoIr ( / k1 k3 k4 layMode)
        (if curIr
          (progn
            (setq layMode (if (= (get_tile "pop_laymode") "1") "R2L_STUDIO" "SC_RAW")
                  k1 (sca2d:filter-cfg-by-schema
                       (sca2d:merge-cfg (cdr (assoc 'card1-kv curIr))
                         (list
                           (cons 'source-mode curMode)
                           (cons 'drawing-id  curDrawId)
                           (cons 'projection  (if (= (get_tile "pop_proj") "1") "THIRD" "FIRST"))
                           (cons 'grid-mode   (cond ((= (get_tile "pop_grid") "1") "SHEET_ROW")
                                                    ((= (get_tile "pop_grid") "2") "ORTHO_ALIGNED")
                                                    ((= (get_tile "pop_grid") "3") "COMPACT_PACK")
                                                    (T "A2B_CANONICAL")))))
                       *SCA2D-CARD1-KV-SCHEMA*)
                  k3 (sca2d:filter-cfg-by-schema
                       (sca2d:merge-cfg (cdr (assoc 'card3-kv curIr))
                         (list (cons 'layer-naming layMode)))
                       *SCA2D-CARD3-KV-SCHEMA*)
                  k4 (sca2d:filter-cfg-by-schema
                       (sca2d:merge-cfg (cdr (assoc 'card4-kv curIr))
                         (list
                           (cons 'show-hidden      (atoi (get_tile "tog_hidden")))
                           (cons 'enable-elev-fill (atoi (get_tile "tog_elevfill")))
                           (cons 'enable-bom-table (atoi (get_tile "tog_bom")))
                           (cons 'enable-rev-table (atoi (get_tile "tog_rev")))
                           (cons 'anti-collision   (atoi (get_tile "tog_anticoll")))
                           (cons 'create-2d-sheets (atoi (get_tile "tog_ps2d")))
                           (cons 'create-3d-sheet  (atoi (get_tile "tog_ps3d")))))
                       *SCA2D-CARD4-KV-SCHEMA*))
            (setq curIr (subst (cons 'card1-kv k1) (assoc 'card1-kv curIr) curIr)
                  curIr (subst (cons 'card3-kv k3) (assoc 'card3-kv curIr) curIr)
                  curIr (subst (cons 'card4-kv k4) (assoc 'card4-kv curIr) curIr))
          )
        )
      )

      (defun _OnLayModeChange (idxStr / newMode curRows newRows k3)
        (setq newMode (if (= idxStr "1") "R2L_STUDIO" "SC_RAW"))
        (if curIr
          (progn
            (setq curRows (cdr (assoc 'card3-rows curIr))
                  newRows (if (and curRows (fboundp 'sca2d:retarget-card3-layer-naming))
                            (sca2d:retarget-card3-layer-naming curRows newMode)
                            curRows)
                  k3      (sca2d:merge-cfg (cdr (assoc 'card3-kv curIr)) (list (cons 'layer-naming newMode)))
                  curIr   (subst (cons 'card3-kv k3) (assoc 'card3-kv curIr) curIr)
                  curIr   (subst (cons 'card3-rows newRows) (assoc 'card3-rows curIr) curIr))
            (_RefreshPreview)
          )
        )
      )

      (defun _OnPickSc ( / picked insp tr sibSc treeRes c5Rows trItem matRows layMode)
        (if (fboundp 'CadSetup:ScA2dPickFile)
          (progn
            (setq picked (CadSetup:ScA2dPickFile "Select SolidCraft (.sc) or STEP (.step) File" curScPath))
            (if picked
              (progn
                (setq curScPath picked
                      curNotice nil
                      layMode   (if (= (get_tile "pop_laymode") "1") "R2L_STUDIO" "SC_RAW"))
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
                             matRows   (if (fboundp 'sca2d:seed-materials-from-sc-ex)
                                         (sca2d:seed-materials-from-sc-ex picked nil layMode)
                                         nil)
                             treeRes   (if (fboundp 'CadSetup:ScA2dReadComponentTree) (CadSetup:ScA2dReadComponentTree picked) nil)
                             c5Rows    nil)
                       (if (and (listp treeRes) (= (car treeRes) "OK"))
                         (foreach trItem (cadr treeRes)
                           (setq c5Rows
                             (cons (list (cons 'path       (nth 0 trItem))
                                         (cons 'node-tree  (nth 2 trItem))
                                         (cons 'inst-count (nth 3 trItem))
                                         (cons 'comp-name  (nth 4 trItem))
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
                   ;; Apply selected LAYER_NAMING mode to freshly seeded rows
                   (if (and (= layMode "R2L_STUDIO") curIr (fboundp 'sca2d:retarget-card3-layer-naming))
                     (setq curIr (subst (cons 'card3-rows (sca2d:retarget-card3-layer-naming (cdr (assoc 'card3-rows curIr)) layMode))
                                        (assoc 'card3-rows curIr) curIr)
                           curIr (subst (cons 'card3-kv (sca2d:merge-cfg (cdr (assoc 'card3-kv curIr)) (list (cons 'layer-naming layMode))))
                                        (assoc 'card3-kv curIr) curIr))
                   )
                  )
                  ;; Any other CAD file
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

      (defun _OnSelectDraw (idxStr / idx d tr layMode)
        (setq idx (atoi idxStr))
        (if (and drawingList (< idx (length drawingList)) (/= curScPath ""))
          (progn
            (setq d       (nth idx drawingList)
                  layMode (if (= (get_tile "pop_laymode") "1") "R2L_STUDIO" "SC_RAW")
                  tr      (sca2d:translate-sc-drawing curScPath (nth 0 d)))
            (if (and (listp tr) (= (car tr) "OK"))
              (progn
                (setq curIr     (cadr tr)
                      curDrawId (nth 0 d))
                (if (and (= layMode "R2L_STUDIO") (fboundp 'sca2d:retarget-card3-layer-naming))
                  (setq curIr (subst (cons 'card3-rows (sca2d:retarget-card3-layer-naming (cdr (assoc 'card3-rows curIr)) layMode))
                                     (assoc 'card3-rows curIr) curIr))
                )
                (_RefreshPreview)
              )
            )
          )
        )
      )

      (defun _OnModeChange (val / baseName prevC3 prevC5 prevK3 freshBase tr)
        (setq curMode (cond ((= val "mode_base") "BASELINE")
                            ((= val "mode_auto") "AUTOKDE")
                            ((= val "mode_hyb")  "HYBRID")
                            (T "SC_DRAWING")))
        (cond
          ((member curMode '("BASELINE" "AUTOKDE"))
           (if (or (null curIr) (/= (cdr (assoc 'source-mode (cdr (assoc 'card1-kv curIr)))) curMode))
             (progn
               (setq baseName  (if (/= curScPath "") (vl-filename-base curScPath)
                                 (if curIr (cdr (assoc 'drawing-name curIr)) "Assembly"))
                     prevC3    (if curIr (cdr (assoc 'card3-rows curIr)) nil)
                     prevK3    (if curIr (cdr (assoc 'card3-kv curIr)) nil)
                     prevC5    (if curIr (cdr (assoc 'card5-rows curIr)) nil)
                     freshBase (cadr (sca2d:synthesize-baseline-ir baseName "ISO_A3_L")))
               (if prevC3 (setq freshBase (subst (cons 'card3-rows prevC3) (assoc 'card3-rows freshBase) freshBase)))
               (if prevK3 (setq freshBase (subst (cons 'card3-kv prevK3) (assoc 'card3-kv freshBase) freshBase)))
               (if prevC5 (setq freshBase (subst (cons 'card5-rows prevC5) (assoc 'card5-rows freshBase) freshBase)))
               (setq curIr freshBase)
               (set_tile "pop_grid" "1")
               (_RefreshPreview)
             )
           )
          )
          ((and (member curMode '("SC_DRAWING" "HYBRID")) (/= curScPath "") (sca2d:is-sc-file-p curScPath) drawingList)
           (setq tr (sca2d:translate-sc-drawing curScPath (if (= curDrawId "BASELINE") nil curDrawId)))
           (if (and (listp tr) (= (car tr) "OK"))
             (progn
               (setq curIr     (cadr tr)
                     curDrawId (cdr (assoc 'drawing-id (cdr (assoc 'card1-kv curIr)))))
               (set_tile "pop_grid" "0")
               (_RefreshPreview)
             )
           )
          )
        )
      )

      (setq loopP T act 0)
      (while loopP
        (if (not (new_dialog "sca2d_setup" dclId))
          (setq loopP nil act 0)
          (progn
            (_LoadStateIntoTiles)
            (mode_tile "btn_mat_mapper" (if (and curIr (fboundp 'sca2d:mat-open-mapper)) 0 1))
            (action_tile "btn_pick_sc"    "(_OnPickSc) (mode_tile \"btn_mat_mapper\" (if (and curIr (fboundp 'sca2d:mat-open-mapper)) 0 1))")
            (action_tile "btn_pick_cad"   "(_ReadTilesIntoIr) (done_dialog 2)")
            (action_tile "btn_mat_mapper" "(_ReadTilesIntoIr) (done_dialog 4)")
            (action_tile "pop_drawing"    "(_OnSelectDraw $value)")
            (action_tile "pop_laymode"    "(_OnLayModeChange $value)")
            (action_tile "rad_mode"       "(_OnModeChange $value)")
            (action_tile "rad_tab"        "(setq curTab $value) (_RefreshPreview)")
            (action_tile "btn_sync"       "(_ReadTilesIntoIr) (done_dialog 3)")
            (action_tile "accept"         "(_ReadTilesIntoIr) (done_dialog 1)")
            (action_tile "cancel"         "(done_dialog 0)")
            (setq act (start_dialog))
            (if (and (= act 4) curIr (fboundp 'sca2d:mat-open-mapper))
              (progn
                (setq doc     (vla-get-ActiveDocument (vlax-get-acad-object))
                      ownH    (cdr (assoc 'owner-handle curIr))
                      srcBlk  (if ownH (sca2d:obj-from-handle doc ownH) nil)
                      zoneBox (if (and ownH (fboundp 'sca2d:zones-read-2d-box)) (sca2d:zones-read-2d-box ownH) nil)
                      viewMap (if (and ownH (fboundp 'scbuild:collect-existing-view-blocks))
                                (scbuild:collect-existing-view-blocks ownH zoneBox)
                                nil)
                      blkList nil)
                (foreach pair viewMap
                  (foreach b (cdr pair)
                    (if (sca2d:live-vla-p b) (setq blkList (cons b blkList)))
                  )
                )
                (setq scanEnts (vl-remove-if-not 'sca2d:live-vla-p (cons srcBlk (reverse blkList)))
                      mapRes   (sca2d:mat-open-mapper doc ownH (cdr (assoc 'drawing-name curIr))
                                 (cdr (assoc 'card3-kv curIr))
                                 (cdr (assoc 'card3-rows curIr))
                                 scanEnts nil)
                      mapRc    (nth 0 mapRes))
                (if (> mapRc 0)
                  (progn
                    (setq curIr (subst (cons 'card3-kv   (nth 1 mapRes)) (assoc 'card3-kv curIr) curIr)
                          curIr (subst (cons 'card3-rows (nth 2 mapRes)) (assoc 'card3-rows curIr) curIr))
                    (if (assoc 'card3-user-edited curIr)
                      (setq curIr (subst (cons 'card3-user-edited T) (assoc 'card3-user-edited curIr) curIr))
                      (setq curIr (append curIr (list (cons 'card3-user-edited T))))
                    )
                    (setq curTab    "tab_mats"
                          curNotice (strcat "[S2M] Updated " (itoa (length (nth 2 mapRes))) " material row(s) — click Stage/Update to apply."))
                  )
                )
              )
              (setq loopP nil)
            )
          )
        )
      )
      (unload_dialog dclId)
      (list act curScPath curDrawId curIr)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: COMMAND SC2D (ALIAS: S2D) — 2-WAY DASHBOARD ON STAGED ASSEMBLY
;;; ----------------------------------------------------------------------------
(defun c:SC2D ( / *error* doc mspace cards ownerMap c own meta selOwner es vlaObj candH
                  linkRec scPath insp drawList liveIr dlgRes act newIr c1Rec insPt txtH linkBan)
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
         (setq es (entsel "\n[SC2D] Select 3D assembly, MText card, or gizmo of target staged assembly: "))
         (if (and es (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
                  (sca2d:live-vla-p vlaObj))
           (progn
             (setq candH (vla-get-Handle vlaObj)
                   meta  (or (sca2d:card-read-xrec vlaObj)
                             (if (fboundp 'sca2d:gizmo-read-meta) (sca2d:gizmo-read-meta vlaObj) nil)))
             (cond
               (meta (setq selOwner (cdr (assoc 'owner meta))))
               ((assoc candH ownerMap) (setq selOwner candH))
             )
           )
         )
       )
     )
     (if selOwner
       (progn
         (setq linkRec  (if (fboundp 'CadSetup:ScA2dReadXrec) (CadSetup:ScA2dReadXrec selOwner "SCA2D_LINK") nil)
               scPath   (if (and (listp linkRec) (car linkRec)) (car linkRec) "")
               drawList nil)
         ;; Only inspect archive for actual .sc/.solidcraft files (never Direct STEP!)
         (if (and (/= scPath "") (sca2d:is-sc-file-p scPath) (findfile scPath) (fboundp 'CadSetup:ScA2dInspectArchive))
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
            (setq c1Rec   (car (sca2d:cards-collect selOwner "CARD1"))
                  insPt   (if c1Rec
                            (sca2d:variant-safearray->list (vla-get-InsertionPoint (cdr (assoc 'obj c1Rec))))
                            '(0.0 0.0 0.0))
                  txtH    (if c1Rec (vla-get-Height (cdr (assoc 'obj c1Rec))) 18.0)
                  linkBan (or (cdr (assoc 'link-banner liveIr))
                              (if (/= scPath "")
                                (strcat "SC_LINK: " (vl-filename-base scPath) (vl-filename-extension scPath))
                                nil)))
            (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
            ;; Update IN PLACE so manually arranged card positions & sizes are 100% preserved!
            (sca2d:cards-update-cluster doc mspace selOwner (cdr (assoc 'drawing-name newIr))
              linkBan insPt txtH newIr)
            (if (fboundp 'scmat:save-card3-props)
              (scmat:save-card3-props selOwner (cdr (assoc 'card3-rows newIr)))
            )
            (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
            (princ "\n[SC2D OK] Synced DCL edits back into all 5 live MText cards (positions preserved).")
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
  (princ "\n[14_SolidCraftA2DProjectorLink/12_SCA2D_UI_Controller.lsp] Hardened 2-Way Setup DCL controller loaded (SC2D).")
)
(princ)
