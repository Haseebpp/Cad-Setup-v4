;;; ============================================================================
;;; 02_SCA2D_Schema_Translator.lsp - SolidCraft Drawing/30 & Baseline -> SCA2D IR
;;; Suite    : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role     : Level 2 - Unified Schema Translator (SC_DRAWING & BASELINE)
;;; Commands : SC2D-INSPECT-SC
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; 1. SOLIDCRAFT FILE TYPE, PAPER, STYLE & LAYER NAME HELPERS
;;; ----------------------------------------------------------------------------

(defun sca2d:file-ext-upper (pathStr / ext)
  (setq ext (if (and pathStr (= (type pathStr) 'STR)) (vl-filename-extension pathStr) nil))
  (if ext (strcase ext) "")
)

(defun sca2d:is-sc-file-p (pathStr)
  (member (sca2d:file-ext-upper pathStr) '(".SC" ".SOLIDCRAFT"))
)

(defun sca2d:is-step-file-p (pathStr)
  (member (sca2d:file-ext-upper pathStr) '(".STEP" ".STP"))
)

(defun sca2d:find-sibling-sc (stepPath / dir base c1 c2)
  (if (and stepPath (= (type stepPath) 'STR))
    (progn
      (setq dir  (vl-filename-directory stepPath)
            base (vl-filename-base stepPath)
            c1   (strcat dir "\\" base ".sc")
            c2   (strcat dir "\\" base ".solidcraft"))
      (cond ((findfile c1) c1)
            ((findfile c2) c2)
            (T nil))
    )
    nil
  )
)

(defun sca2d:map-sc-paper (stdStr orientStr / key pair)
  (setq key  (list (strcase (if stdStr stdStr "a3") T)
                   (strcase (if orientStr orientStr "landscape") T))
        pair (assoc key *SCA2D-SC-PAPER-MAP*))
  (if pair (cdr pair) "ISO_A3_L")
)

(defun sca2d:map-sc-style (styleStr / pair)
  (setq pair (assoc (strcase (if styleStr styleStr "visible") T) *SCA2D-SC-STYLE-MAP*))
  (if pair (cdr pair) "VISIBLE")
)

(defun sca2d:sanitize-layer-name (rawMat / s pos i len ch out bad)
  ;; Strip sync warning flags (e.g. [REMOVED_IN_SC]) and sanitize AutoCAD illegal layer chars
  (setq s (if (and rawMat (= (type rawMat) 'STR)) rawMat ""))
  (if (setq pos (vl-string-search "[REMOVED_IN_SC]" (strcase s)))
    (setq s (vl-string-trim " \t" (substr s 1 pos)))
  )
  (setq bad "<>/\\\":;?*|=," i 1 len (strlen s) out "")
  (while (<= i len)
    (setq ch (substr s i 1))
    (if (vl-string-search ch bad)
      (setq out (strcat out "-"))
      (setq out (strcat out ch))
    )
    (setq i (1+ i))
  )
  (setq out (vl-string-trim " \t" out))
  (if (= out "") "Unnamed_Material" out)
)

(defun sca2d:pad2 (n)
  (if (< n 10) (strcat "0" (itoa n)) (itoa n))
)

;;; ----------------------------------------------------------------------------
;;; 2. TRANSLATE SOLIDCRAFT .SC ARCHIVE -> UNIFIED 5-CARD IR BUNDLE
;;; ----------------------------------------------------------------------------
(defun sca2d:translate-sc-drawing (scPath drawingIdOrNil /
                                   drRes treeRes meta rawSheets rawViews dimCnt noteCnt tblCnt
                                   sheetIdMap idx sh sCode paperId card1Rows
                                   viewIdMap vIdx sIdx dIdx vw vKind vCode pScId pCode shCode card2Rows
                                   orientStr extraSpec hideBodies
                                   rawTree tr card3Rows card5Rows card1Kv card3Kv card4Kv)
  (if (not (and (fboundp 'CadSetup:ScA2dReadDrawing)
                (fboundp 'CadSetup:ScA2dReadComponentTree)))
    (list "ERR" "DotNet_ScA2dBridge.cs is not loaded. Run DNB (DOTNET-BUILD) or RCS.")
    (progn
      (setq drRes   (CadSetup:ScA2dReadDrawing scPath (if drawingIdOrNil drawingIdOrNil ""))
            treeRes (CadSetup:ScA2dReadComponentTree scPath))
      (if (or (not (listp drRes)) (/= (car drRes) "OK"))
        drRes
        (progn
          (setq meta      (nth 1 drRes)
                rawSheets (nth 2 drRes)
                rawViews  (nth 3 drRes)
                dimCnt    (nth 4 drRes)
                noteCnt   (nth 5 drRes)
                tblCnt    (nth 6 drRes))

          ;; Scoped KV alists (strictly filtered per card schema so cards never clobber each other!)
          (setq card1Kv
            (sca2d:filter-cfg-by-schema
              (sca2d:merge-cfg *SCA2D-CFG*
                (list
                  (cons 'source-mode "SC_DRAWING")
                  (cons 'drawing-id  (nth 0 meta))
                  (cons 'projection  (if (= (nth 3 meta) "THIRD") "THIRD" "FIRST"))
                  (cons 'line-group  (float (nth 4 meta)))
                  (cons 'text-height (float (nth 5 meta)))
                  (cons 'units       (strcase (nth 6 meta)))
                  (cons 'grid-mode   "SHEET_ROW")))
              *SCA2D-CARD1-KV-SCHEMA*)
            card3Kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD3-KV-SCHEMA*)
            card4Kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD4-KV-SCHEMA*))

          ;; Build Card 1 Sheet rows & scSheetId -> SHT_NN map
          (setq sheetIdMap nil card1Rows nil idx 1)
          (foreach sh rawSheets
            (setq sCode      (strcat "SHT_" (sca2d:pad2 idx))
                  paperId    (sca2d:map-sc-paper (nth 2 sh) (nth 3 sh))
                  sheetIdMap (cons (cons (nth 0 sh) sCode) sheetIdMap)
                  card1Rows
                    (cons
                      (list
                        (cons 'sheet-id    sCode)
                        (cons 'sc-sheet-id (nth 0 sh))
                        (cons 'name        (nth 1 sh))
                        (cons 'paper       paperId)
                        (cons 'orient      (strcase (nth 3 sh)))
                        (cons 'scale       (nth 4 sh))
                        (cons 'create-ps   0)
                        (cons 'tb-dwg-no   (nth 5 sh))
                        (cons 'tb-rev      (nth 6 sh))
                        (cons 'tb-title    (nth 7 sh)))
                      card1Rows)
                  idx (1+ idx))
          )

          ;; First pass: assign codes V01.., S01.., D01.. to every SolidCraft view
          (setq viewIdMap nil vIdx 1 sIdx 1 dIdx 1)
          (foreach vw rawViews
            (setq vKind (strcase (nth 2 vw)))
            (cond
              ((= vKind "SECTION")
               (setq vCode (strcat "S" (sca2d:pad2 sIdx)) sIdx (1+ sIdx)))
              ((= vKind "DETAIL")
               (setq vCode (strcat "D" (sca2d:pad2 dIdx)) dIdx (1+ dIdx)))
              (T
               (setq vCode (strcat "V" (sca2d:pad2 vIdx)) vIdx (1+ vIdx)))
            )
            (setq viewIdMap (cons (cons (nth 0 vw) vCode) viewIdMap))
          )

          ;; Second pass: build Card 2 Views Manifest rows (preserving SC orientation, cut spec, coords & hide_bodies)
          (setq card2Rows nil)
          (foreach vw rawViews
            (setq vCode      (cdr (assoc (nth 0 vw) viewIdMap))
                  shCode     (if (assoc (nth 1 vw) sheetIdMap) (cdr (assoc (nth 1 vw) sheetIdMap)) "SHT_01")
                  vKind      (strcase (nth 2 vw))
                  pScId      (nth 3 vw)
                  pCode      (if (and pScId (/= pScId "-") (assoc pScId viewIdMap))
                               (cdr (assoc pScId viewIdMap))
                               "-")
                  orientStr  (if (> (length vw) 9)  (nth 9 vw)  "")
                  extraSpec  (if (> (length vw) 10) (nth 10 vw) "")
                  hideBodies (if (> (length vw) 11) (nth 11 vw) "")
                  card2Rows
                    (cons
                      (list
                        (cons 'code        vCode)
                        (cons 'sc-id       (nth 0 vw))
                        (cons 'sc-sheet-id (nth 1 vw))
                        (cons 'place-x     (float (nth 6 vw)))
                        (cons 'place-y     (float (nth 7 vw)))
                        (cons 'orient-str  orientStr)
                        (cons 'extra-spec  extraSpec)
                        (cons 'hide-bodies hideBodies)
                        (cons 'kind        (cond
                                             ((= vKind "SECTION") "SEC_PLANAR")
                                             ((= vKind "DETAIL")  "DET_CIR")
                                             ((= vKind "PROJECTED") "PROJ")
                                             ((or (wcmatch (strcase (nth 8 vw)) "*ISO*")
                                                  (wcmatch (strcase orientStr) "*ISO*")) "ISO")
                                             (T "BASE")))
                        (cons 'parent      pCode)
                        (cons 'sheet       shCode)
                        (cons 'scale       (nth 4 vw))
                        (cons 'style       (sca2d:map-sc-style (nth 5 vw)))
                        (cons 'hidden      (if (wcmatch (strcase (nth 5 vw)) "*HIDDEN*") 1 0))
                        (cons 'elev-fill   (if (wcmatch (strcase (nth 5 vw)) "*SHADED*") 1 0))
                        (cons 'active      1)
                        (cons 'label       (nth 8 vw)))
                      card2Rows))
          )

          ;; Build Card 5 Grouped [xN] Component Tree rows
          (setq card5Rows nil)
          (if (and (listp treeRes) (= (car treeRes) "OK"))
            (foreach tr (cadr treeRes)
              (setq card5Rows
                (cons
                  (list
                    (cons 'path       (nth 0 tr))
                    (cons 'node-tree  (nth 2 tr))
                    (cons 'inst-count (nth 3 tr))
                    (cons 'comp-name  (nth 4 tr))
                    (cons 'vis        "ON")
                    (cons 'mode       "NORMAL")
                    (cons 'opac       100)
                    (cons 'views-hide "-")
                    (cons 'mat-ovr    "-"))
                  card5Rows))
            )
          )

          ;; Build Card 3 Material -> Layer & Hatch rows
          (setq card3Rows
            (if (fboundp 'sca2d:seed-materials-from-sc)
              (sca2d:seed-materials-from-sc scPath nil)
              nil))

          (list "OK"
            (list
              (cons 'drawing-name (nth 1 meta))
              (cons 'counts       (list (length rawSheets) (length rawViews) dimCnt noteCnt tblCnt))
              (cons 'card1-kv     card1Kv)
              (cons 'card1-rows   (reverse card1Rows))
              (cons 'card2-rows   (reverse card2Rows))
              (cons 'card3-kv     card3Kv)
              (cons 'card3-rows   card3Rows)
              (cons 'card4-kv     card4Kv)
              (cons 'card5-rows   (reverse card5Rows))))
        )
      )
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; 3. SYNTHESIZE IDENTICAL 5-CARD IR FOR BASELINE / AUTOKDE MODE (NO .SC REQ.)
;;; ----------------------------------------------------------------------------
(defun sca2d:synthesize-baseline-ir (rawName paperId / card1Kv card3Kv card4Kv card1Rows card2Rows v s card5Rows)
  (setq paperId (if (and paperId (/= paperId "")) (strcase paperId) "ISO_A3_L")
        card1Kv (sca2d:filter-cfg-by-schema
                  (sca2d:merge-cfg *SCA2D-CFG*
                    (list
                      (cons 'source-mode "BASELINE")
                      (cons 'drawing-id  "BASELINE")
                      (cons 'grid-mode   "ORTHO_ALIGNED")
                      (cons 'paper-id    paperId)))
                  *SCA2D-CARD1-KV-SCHEMA*)
        card3Kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD3-KV-SCHEMA*)
        card4Kv (sca2d:filter-cfg-by-schema *SCA2D-CFG* *SCA2D-CARD4-KV-SCHEMA*)
        card1Rows
          (list
            (list (cons 'sheet-id "SHT_01") (cons 'name (strcat rawName " - Baseline 2D"))
                  (cons 'paper paperId) (cons 'orient "LANDSCAPE") (cons 'scale "1:20")
                  (cons 'create-ps 0) (cons 'tb-dwg-no "BASE-01") (cons 'tb-rev "0")
                  (cons 'tb-title (strcase rawName))))
        card2Rows nil)

  (foreach v *SCA2D-BASELINE-VIEWS*
    (setq card2Rows
      (cons
        (list (cons 'code        (nth 0 v))
              (cons 'view-preset (nth 1 v))
              (cons 'dir-vec     (nth 2 v))
              (cons 'up-vec      (nth 3 v))
              (cons 'kind        (if (= (nth 1 v) "ISO") "ISO" "BASE"))
              (cons 'parent      "-")
              (cons 'sheet       "SHT_01")
              (cons 'scale       (nth 4 v))
              (cons 'style       (nth 5 v))
              (cons 'hidden      (nth 6 v))
              (cons 'elev-fill   (nth 7 v))
              (cons 'active      (nth 8 v))
              (cons 'label       (nth 9 v)))
        card2Rows))
  )
  (foreach s *SCA2D-BASELINE-SECTIONS*
    (setq card2Rows
      (cons
        (list (cons 'code      (nth 0 s))
              (cons 'axis      (nth 1 s))
              (cons 'ratio     (nth 2 s))
              (cons 'flip      (nth 3 s))
              (cons 'kind      "SEC_PLANAR")
              (cons 'parent    "V01")
              (cons 'sheet     "SHT_01")
              (cons 'scale     (nth 4 s))
              (cons 'style     "VISIBLE")
              (cons 'hidden    0)
              (cons 'elev-fill 0)
              (cons 'active    (nth 5 s))
              (cons 'label     (nth 6 s)))
        card2Rows))
  )

  (setq card5Rows
    (list (list (cons 'path "0") (cons 'node-tree rawName) (cons 'inst-count 1) (cons 'comp-name rawName)
                (cons 'vis "ON") (cons 'mode "NORMAL") (cons 'opac 100)
                (cons 'views-hide "-") (cons 'mat-ovr "-"))))

  (list "OK"
    (list
      (cons 'drawing-name rawName)
      (cons 'counts       (list 1 (length card2Rows) 0 0 0))
      (cons 'card1-kv     card1Kv)
      (cons 'card1-rows   card1Rows)
      (cons 'card2-rows   (reverse card2Rows))
      (cons 'card3-kv     card3Kv)
      (cons 'card3-rows   nil)
      (cons 'card4-kv     card4Kv)
      (cons 'card5-rows   card5Rows)))
)

;;; ----------------------------------------------------------------------------
;;; 4. INTERACTIVE M0 SMOKE COMMAND: SC2D-INSPECT-SC
;;; ----------------------------------------------------------------------------
(defun c:SC2D-INSPECT-SC ( / *error* doc mspace scPath insp trRes irData cnts kw pt)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[SC2D-INSPECT-SC Error]: " msg))
    )
    (princ)
  )

  (if (not (fboundp 'CadSetup:ScA2dPickFile))
    (princ "\n[SC2D-INSPECT-SC ERR] DotNet_ScA2dBridge.cs is not loaded. Run DNB (DOTNET-BUILD) or RCS.")
    (progn
      (setq scPath (CadSetup:ScA2dPickFile "SC2D-INSPECT-SC - Select SolidCraft (.sc) File" nil))
      (if (null scPath)
        (princ "\n[SC2D-INSPECT-SC] Cancelled.")
        (progn
          (setq insp (CadSetup:ScA2dInspectArchive scPath))
          (if (or (not (listp insp)) (/= (car insp) "OK"))
            (princ (strcat "\n[SC2D-INSPECT-SC ERR] " (vl-princ-to-string (cadr insp))))
            (progn
              (princ (strcat "\n[SC2D-INSPECT-SC] Archive: " (vl-filename-base scPath) (vl-filename-extension scPath)))
              (princ (strcat "\n  Drawings: " (itoa (nth 1 insp))
                             " | Materials: " (itoa (nth 3 insp))
                             " | Components: " (itoa (nth 4 insp))
                             " | Occurrences: " (itoa (nth 5 insp))))
              (setq trRes (sca2d:translate-sc-drawing scPath nil))
              (if (and (listp trRes) (= (car trRes) "OK"))
                (progn
                  (setq irData (cadr trRes)
                        cnts   (cdr (assoc 'counts irData)))
                  (princ (strcat "\n  Translated Drawing \"" (cdr (assoc 'drawing-name irData)) "\": "
                                 (itoa (nth 0 cnts)) " sheet(s), "
                                 (itoa (nth 1 cnts)) " view(s), "
                                 (itoa (nth 2 cnts)) " dim(s), "
                                 (itoa (nth 3 cnts)) " note(s), "
                                 (itoa (length (cdr (assoc 'card5-rows irData)))) " grouped tree row(s)."))
                  (initget "SpawnCards Done")
                  (setq kw (getkword "\n[SC2D-INSPECT-SC] Spawn live 5-card cluster from this .sc? [SpawnCards/Done] <SpawnCards>: "))
                  (if (or (null kw) (= kw "SpawnCards"))
                    (progn
                      (setq pt (getpoint "\n[SC2D-INSPECT-SC] Pick top-left insertion point <0,0,0>: "))
                      (if (null pt) (setq pt '(0.0 0.0 0.0)) (setq pt (trans pt 1 0)))
                      (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
                      (sca2d:cards-spawn-cluster doc mspace "SC_INSPECT"
                        (vl-filename-base scPath)
                        (strcat "SC_LINK: " (vl-filename-base scPath) (vl-filename-extension scPath))
                        pt 18.0 irData)
                      (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
                      (princ "\n[SC2D-INSPECT-SC OK] Spawned all 5 live MText cards directly from SolidCraft archive.")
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
  (princ)
)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/02_SCA2D_Schema_Translator.lsp] Unified Schema Translator loaded.")
)
(princ)
