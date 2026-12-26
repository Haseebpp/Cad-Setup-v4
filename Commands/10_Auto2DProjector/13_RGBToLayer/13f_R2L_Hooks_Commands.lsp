;;; ============================================================================
;;; 13f_R2L_Hooks_Commands.lsp - Stage MText Hooks, A2B Sync & R2L Commands
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Commands : A2D-STAGE-R2L (A2S-R2L), RGB2LAYER (R2L)
;;; Requires : 13a..13e
;;; ============================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 7. AUTO2DPROJECTOR STAGING MTEXT & A2B INTEGRATION API
;;; --------------------------------------------------------------------------

(defun a2d:r2l-stage-layer-name ()
  (if (fboundp 'a2d:layer-name)
    (a2d:layer-name "STAGE")
    "A2D-STAGE"
  )
)

(defun a2d:r2l-read-mtext-raw (mtObj / txt en ed pair)
  (setq txt (vl-catch-all-apply 'vla-get-TextString (list mtObj)))
  (if (and (not (vl-catch-all-error-p txt)) (= (type txt) 'STR))
    txt
    (progn
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list mtObj)))
      (if (and en (not (vl-catch-all-error-p en)) (setq ed (entget en)))
        (progn
          (setq txt "")
          (foreach pair ed
            (if (or (= (car pair) 3) (= (car pair) 1))
              (setq txt (strcat txt (cdr pair)))
            )
          )
          txt
        )
        ""
      )
    )
  )
)

(defun a2d:r2l-collect-mtexts (ownerFilterOrNil / stageLay ss i ent vlaObj meta h res)
  (setq stageLay (a2d:r2l-stage-layer-name)
        ss       (ssget "_X" (list '(0 . "MTEXT") '(410 . "Model") (cons 8 stageLay)))
        res      nil)
  (if (and ss (fboundp 'stage:read-meta))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (and vlaObj (not (vl-catch-all-error-p vlaObj))
                 (if (fboundp 'util:live-vla-p) (util:live-vla-p vlaObj) (not (vlax-erased-p vlaObj))))
          (progn
            (setq meta (stage:read-meta vlaObj))
            (if (and meta
                     (= (strcase (vl-princ-to-string (cdr (assoc 'kind meta)))) "R2L")
                     (or (null ownerFilterOrNil)
                         (= (cdr (assoc 'owner meta)) ownerFilterOrNil)))
              (progn
                (setq h (vla-get-Handle vlaObj))
                (setq res (cons (list (cons 'obj vlaObj)
                                      (cons 'handle h)
                                      (cons 'meta meta))
                                res))
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

(defun a2d:r2l-find-owner-mtext (ownerHandle)
  (car (a2d:r2l-collect-mtexts ownerHandle))
)

(defun a2d:r2l-clear-owner-mtexts (ownerHandleOrNil / items it cnt obj)
  (setq items (a2d:r2l-collect-mtexts ownerHandleOrNil)
        cnt   0)
  (foreach it items
    (setq obj (cdr (assoc 'obj it)))
    (if (fboundp 'util:safe-delete)
      (util:safe-delete obj)
      (vl-catch-all-apply 'vla-Delete (list obj))
    )
    (setq cnt (1+ cnt))
  )
  cnt
)

(defun a2d:r2l-read-mtext-plain (mtObj)
  (_R2L:StripMTextFormatting (a2d:r2l-read-mtext-raw mtObj))
)

;; a2d:r2l-read-mtext - Reads and parses an R2L MText entity ([ R2L SETTINGS ] + layer rows).
;; Returns (list uniqueRows lookup r2lSettings plainText invalidCount dupRgb dupName entries)
(defun a2d:r2l-read-mtext (mtObj / meta legacyCreate plain parsedEx entries invalidCount
                                   parsedSettings baseSettings effSettings built)
  (setq meta           (if (fboundp 'stage:read-meta) (stage:read-meta mtObj) nil)
        legacyCreate   (if (and meta (= (strcase (vl-princ-to-string (cdr (assoc 'view-key meta)))) "0"))
                         nil
                         T)
        plain          (a2d:r2l-read-mtext-plain mtObj)
        parsedEx       (_R2L:ParseLayerTextEx plain)
        entries        (nth 1 parsedEx)
        invalidCount   (nth 2 parsedEx)
        parsedSettings (nth 3 parsedEx)
        baseSettings   (_R2L:SettingSet (_R2L:DefaultSettings) "CREATE_HATCHES" legacyCreate)
        effSettings    (_R2L:MergeSettings baseSettings parsedSettings)
        built          (_R2L:BuildTables entries))
  (list (nth 0 built)  ;; uniqueRows
        (nth 1 built)  ;; lookup
        effSettings    ;; r2lSettings alist
        plain          ;; plainText
        invalidCount   ;; invalidCount
        (nth 2 built)  ;; dupRgb
        (nth 3 built)  ;; dupName
        entries)       ;; ordered entries
)

;; a2d:r2l-spawn-mtext - Creates (or replaces at insPtOverrideOrNil) an editable multi-color
;; R2L MText card ([ R2L SETTINGS ] + 12-column layer table) on layer A2D-STAGE.
;; Shares the stage Y-span cleanly below CFG (~50% remaining share) and clamps via bbox calibration
;; so the combined CFG + R2L stack always stays alongside the stage's side!
(defun a2d:r2l-spawn-mtext (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                            entries r2lSettings insPtOverrideOrNil txtHOverrideOrNil /
                            stageBB stageMinP stageMaxP stageW stageH gapX cfgRec cfgH
                            insPt remH txtH effSettings createFlag bodyStr mtObj bb curMtH
                            meta stageLay)
  (setq stageBB     (if (fboundp 'stage:get-stage-bbox)
                      (stage:get-stage-bbox ownerHandle minP maxP)
                      (list minP maxP))
        stageMinP   (car stageBB)
        stageMaxP   (cadr stageBB)
        stageW      (max 10.0 (- (car stageMaxP)  (car stageMinP)))
        stageH      (max 10.0 (- (cadr stageMaxP) (cadr stageMinP)))
        gapX        (max 2.0 (* 0.08 (min stageW stageH)))
        cfgRec      (if (fboundp 'a2d:cfg-find-owner-mtext)
                      (a2d:cfg-find-owner-mtext ownerHandle)
                      nil)
        cfgH        (if cfgRec
                      (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj cfgRec))))
                      nil))
  (if (or (vl-catch-all-error-p cfgH) (not (numberp cfgH)) (<= cfgH 0.0))
    (setq cfgH nil)
  )
  (setq insPt       (cond
                      (insPtOverrideOrNil insPtOverrideOrNil)
                      ((fboundp 'a2d:cfg-next-stack-point)
                       (a2d:cfg-next-stack-point ownerHandle minP maxP))
                      (T (list (+ (car stageMaxP) gapX)
                               (cadr stageMaxP)
                               (caddr stageMinP))))
        remH        (max (* 0.25 stageH) (- (float (cadr insPt)) (float (cadr stageMinP))))
        txtH        (cond
                      ((and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0))
                       (float txtHOverrideOrNil))
                      (cfgH (float cfgH))
                      (T (max 0.25 (/ (* 0.50 stageH) 36.0))))
        effSettings (_R2L:MergeSettings (_R2L:DefaultSettings) r2lSettings)
        createFlag  (_R2L:SettingGet effSettings "CREATE_HATCHES" T)
        stageLay    (a2d:r2l-stage-layer-name)
        bodyStr     (_R2L:FormatMTextTable entries txtH rawName effSettings))

  (a2d:r2l-clear-owner-mtexts ownerHandle)

  (setq mtObj (vla-AddMText mspace
                (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))
                0.0
                bodyStr))
  (vl-catch-all-apply 'vla-put-Layer             (list mtObj stageLay))
  (vl-catch-all-apply 'vla-put-AttachmentPoint   (list mtObj 1))
  (vl-catch-all-apply 'vla-put-InsertionPoint    (list mtObj (vlax-3d-point (float (car insPt)) (float (cadr insPt)) (float (caddr insPt)))))
  (vl-catch-all-apply 'vla-put-Height            (list mtObj txtH))
  (_R2L:FitMTextTabBoxWidth mtObj txtH)
  (vl-catch-all-apply 'vla-put-LineSpacingStyle  (list mtObj 1))
  (vl-catch-all-apply 'vla-put-LineSpacingFactor (list mtObj 1.22))
  (_R2L:SetEntityColorRgb mtObj (+ (* 220 65536) (* 232 256) 248))
  (_R2L:ApplyMTextBackgroundMask mtObj)

  ;; 1-pass Y-height fit so R2L never overflows past stageMinY (always stays alongside stage's side!)
  (if (not (and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0)))
    (progn
      (setq bb (if (fboundp 'geom:get-bbox) (geom:get-bbox mtObj) nil))
      (if (and bb (listp (car bb)) (listp (cadr bb)))
        (progn
          (setq curMtH (- (float (cadr (cadr bb))) (float (cadr (car bb)))))
          (if (and (> curMtH 1e-4)
                   (or (> curMtH (* 1.01 remH))
                       (and (null cfgH) (> (abs (- curMtH (* 0.50 stageH))) (* 0.02 stageH)))))
            (progn
              (setq txtH    (max 0.25 (* txtH (/ (if cfgH remH (* 0.50 stageH)) curMtH)))
                    bodyStr (_R2L:FormatMTextTable entries txtH rawName effSettings))
              (vl-catch-all-apply 'vla-put-Height     (list mtObj txtH))
              (vl-catch-all-apply 'vla-put-TextString (list mtObj bodyStr))
              (_R2L:FitMTextTabBoxWidth mtObj txtH)
              (_R2L:ApplyMTextBackgroundMask mtObj)
            )
          )
        )
      )
    )
  )

  (if (fboundp 'stage:set-meta)
    (progn
      (setq meta (list
                   (cons 'owner         ownerHandle)
                   (cons 'kind          "R2L")
                   (cons 'code          "R2L")
                   (cons 'view-key      (if createFlag "1" "0"))
                   (cons 'parent-handle "")
                   (cons 'raw-name      rawName)
                   (cons 'members-csv   membersCsv)
                   (cons 'base-hw       txtH)
                   (cons 'base-hh       txtH)
                   (cons 'mag           1.0)
                   (cons 'color-idx     0)
                   (cons 'anchor-3d     center3d)
                   (cons 'aux-vec       '(0.0 0.0 1.0))))
      (stage:set-meta mtObj meta)
    )
  )
  mtObj
)

;; _R2L:ResolveRegionOwner - Resolves the VLA AcadBlock container owning regEnt (64-bit safe)
(defun _R2L:ResolveRegionOwner (doc blocks inBlkName regEnt / ownerObj ed tabName layObj)
  (if (and inBlkName (= (type inBlkName) 'STR) (> (strlen inBlkName) 0))
    (progn
      (setq ownerObj (vl-catch-all-apply 'vla-Item (list blocks inBlkName)))
      (if (and ownerObj (not (vl-catch-all-error-p ownerObj))) ownerObj nil)
    )
    (progn
      (setq ed      (if (and regEnt (= (type regEnt) 'ENAME)) (entget regEnt) nil)
            tabName (if ed (cdr (assoc 410 ed)) "Model"))
      (if (or (null tabName) (= (strcase tabName) "MODEL"))
        (vl-catch-all-apply 'vla-get-ModelSpace (list doc))
        (progn
          (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layouts doc) tabName)))
          (if (and layObj (not (vl-catch-all-error-p layObj)))
            (vl-catch-all-apply 'vla-get-Block (list layObj))
            (vl-catch-all-apply 'vla-get-ModelSpace (list doc))
          )
        )
      )
    )
  )
)

;; a2d:r2l-apply-to-assembly-ex - Runs RGB-to-Layer on 2D projected geometry blocks owned by
;; one staged assembly, reading its editable R2L MText directly (zero prompts).
;; Uses *R2L-XD-SYNC-SIG* signature caching on the R2L MText and per-view INSERTs:
;;   - When R2L MText is unchanged and no views were rebuilt (and forceFullP=nil): skips completely!
;;   - When R2L MText is unchanged and only some views were rebuilt: syncs ONLY rebuilt views!
;;   - When R2L MText changed or forceFullP=T (A2BR): syncs layers + all views & re-beautifies MText.
(defun a2d:r2l-apply-to-assembly-ex (doc ownerHandle viewCodes targetScale forceFullP /
                                     mtRec mtObj mtMeta mtRawName mtCurH parsed
                                     uniqueRows lookup labLookup r2lSettings createHatches overwriteLayers propsMode autoFillMissing rgbTol
                                     scaleMult transpStr colorStr
                                     invalidCount dupRgb dupName entries blocks
                                     r2lSig prevMtSig mtExplicitEditP mtChangedP missingLayerP needLayerSync
                                     vc viewEnts allViewObjs vObj vEnt vEd vSig vcDirty dirtyViewObjs
                                     syncedViewCount cachedViewCount
                                     autoFilledCount src3dEnts hintMap3D afScanObjs afNamesU afRes afGenRows afMergeRes builtAf
                                     previouslyLocked syncedLayerKeys
                                     newLayerCount overwroteLayerCount keptLayerCount failedLayerCount layerWarnings
                                     rowSpec layName layKeyU doOverwriteLay syncRes statusTag warnMsg
                                     scannedCount totalRelayered totalReverted failedEntityCount
                                     staleGenHatches staleDeleted regionQueue patCache
                                     secHatchesCreated elevHatchesCreated
                                     hatchesFallbackSolid hatchesFailed hatchWarnings
                                     unmatchedCounts processedBlocks modifiedBlockNames
                                     layColorCache blkLayU blkName effName vColRes vCol vLayRes vLay
                                     stItem rItem rEnt rRow rBlk rRole ownerObj patLookup patType
                                     hRes hOk hOutcome hWarn warnKey
                                     finalLockList lName newBody prevNomutt
                                     _ProcessViewSubEntity _ProcessViewBlockDef)
  (setq mtRec (a2d:r2l-find-owner-mtext
                (if (and (boundp '*A2D-R2L-CARD-OWNER*) *A2D-R2L-CARD-OWNER*)
                  *A2D-R2L-CARD-OWNER*
                  ownerHandle)))
  (if (null mtRec)
    nil
    (progn
      (setq mtObj           (cdr (assoc 'obj mtRec))
            mtMeta          (cdr (assoc 'meta mtRec))
            mtRawName       (if mtMeta (cdr (assoc 'raw-name mtMeta)) "")
            parsed          (a2d:r2l-read-mtext mtObj)
            uniqueRows      (nth 0 parsed)
            lookup          (nth 1 parsed)
            r2lSettings     (nth 2 parsed)
            invalidCount    (nth 4 parsed)
            dupRgb          (nth 5 parsed)
            dupName         (nth 6 parsed)
            entries         (nth 7 parsed)
            createHatches   (_R2L:SettingGet r2lSettings "CREATE_HATCHES"    T)
            overwriteLayers (_R2L:SettingGet r2lSettings "OVERWRITE_LAYERS"  nil)
            propsMode       (_R2L:SettingGet r2lSettings "ENTITY_PROPS"      "BYBLOCK")
            autoFillMissing (_R2L:SettingGet r2lSettings "AUTO_FILL_MISSING" nil)
            rgbTol          (_R2L:SettingGet r2lSettings "RGB_TOLERANCE"     0)
            scaleMult       (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT"  0.2)
            transpStr       (_R2L:SettingGet r2lSettings "HATCH_TRANSP"      "50")
            colorStr        (_R2L:SettingGet r2lSettings "HATCH_COLOR"       "8")
            autoFilledCount 0)
      (if (and (null uniqueRows) (not autoFillMissing))
        (progn
          (princ (strcat "\n[A2D-R2L WARN] Editable R2L MText has no valid layer rows"
                         (if (> invalidCount 0) (strcat " (" (itoa invalidCount) " invalid line(s))") "")
                         ". Skipping RGB-to-Layer."))
          nil
        )
        (progn
          ;; Compute R2L signature & partition view entities into dirty vs cached (pure read-only check!)
          (setq r2lSig          (_R2L:ComputeR2LSig r2lSettings uniqueRows)
                prevMtSig       (_R2L:GetSyncSigXData mtObj)
                mtExplicitEditP (and prevMtSig (/= prevMtSig r2lSig))
                mtChangedP      (or forceFullP (null prevMtSig) (/= prevMtSig r2lSig))
                missingLayerP   (not (vl-every '(lambda (r) (tblsearch "LAYER" (nth 0 r))) uniqueRows))
                needLayerSync   (or mtChangedP missingLayerP)
                allViewObjs     nil
                dirtyViewObjs   nil
                syncedViewCount 0
                cachedViewCount 0)

          (foreach vc viewCodes
            (setq viewEnts (ms2d:collect-entities-by-view-tag ownerHandle vc T)
                  vcDirty  nil)
            (foreach vObj viewEnts
              (if (util:live-vla-p vObj)
                (progn
                  (setq allViewObjs (cons vObj allViewObjs)
                        vSig        (if mtChangedP nil (_R2L:GetSyncSigXData vObj)))
                  (if (or mtChangedP (null vSig) (/= vSig r2lSig) (and autoFillMissing (null uniqueRows)))
                    (setq dirtyViewObjs (cons vObj dirtyViewObjs)
                          vcDirty       T)
                  )
                )
              )
            )
            (if viewEnts
              (if vcDirty
                (setq syncedViewCount (1+ syncedViewCount))
                (setq cachedViewCount (1+ cachedViewCount))
              )
            )
          )
          (setq allViewObjs   (reverse allViewObjs)
                dirtyViewObjs (reverse dirtyViewObjs))

          ;; When AUTO_FILL_MISSING = T and views are dirty (or table empty), scan for unmapped RGBs
          ;; using 3D source root-block hints + Db_RealisticLayers.lsp and update the R2L table & MText!
          (if (and autoFillMissing (or dirtyViewObjs (null uniqueRows)))
            (progn
              (setq afScanObjs (if dirtyViewObjs dirtyViewObjs allViewObjs)
                    hintMap3D  nil)
              (if (and mtMeta (fboundp 'stage:resolve-assembly-ents))
                (progn
                  (setq src3dEnts (stage:resolve-assembly-ents ownerHandle (cdr (assoc 'members-csv mtMeta))))
                  (if src3dEnts
                    (setq hintMap3D (_R2L:Collect3DHintMap doc src3dEnts))
                  )
                )
              )
              (if afScanObjs
                (progn
                  (setq afNamesU  (mapcar '(lambda (r) (strcase (nth 0 r))) uniqueRows)
                        afRes     (_R2L:ScanEntitiesForMissingRgbs
                                    doc afScanObjs lookup afNamesU T nil nil hintMap3D)
                        afGenRows (_R2L:FilterRowsBeyondTol (nth 0 afRes) lookup uniqueRows rgbTol))
                  (if afGenRows
                    (progn
                      (setq entries    (_R2L:AppendRowsToEntries entries afGenRows)
                            afMergeRes (if (> rgbTol 0)
                                         (_R2L:MergeEntriesByTolerance entries rgbTol)
                                         (list entries 0))
                            entries    (nth 0 afMergeRes)
                            builtAf    (_R2L:BuildTables entries)
                            uniqueRows (nth 0 builtAf)
                            lookup     (nth 1 builtAf)
                            dupRgb     (nth 2 builtAf)
                            dupName    (nth 3 builtAf)
                            autoFilledCount (length afGenRows)
                            r2lSig     (_R2L:ComputeR2LSig r2lSettings uniqueRows)
                            mtChangedP T
                            needLayerSync T
                            dirtyViewObjs allViewObjs
                            syncedViewCount (length viewCodes)
                            cachedViewCount 0)
                    )
                  )
                )
              )
            )
          )

          ;; If still no valid rows after optional Auto-Fill, skip cleanly
          (if (null uniqueRows)
            (progn
              (princ "\n  [A2D-R2L] Auto-Fill found 0 mappable RGBs in views â€” skipping.")
              nil
            )
            (progn
          ;; FAST PATH: 100% Cache Hit â€” zero layer unlock, zero scan, zero hatch recreate, zero Regen!
          (if (and (not needLayerSync) (null dirtyViewObjs))
            (progn
              (setq prevNomutt (getvar "NOMUTT"))
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [A2D-R2L] Cache hit â€” R2L table unchanged & all "
                             (itoa cachedViewCount) " view(s) already synced (skipped)."))
              (if (> invalidCount 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa invalidCount) " malformed line(s) skipped in MText (left unformatted so edits stay intact)."))
              )
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 1)))
              T
            )
            (progn
              (setq blocks (vla-get-Blocks doc)
                    *R2L-XDataAppsReady* nil)
              (_R2L:EnsureXDataApps)

              ;; Auto-rebeautify MText colors & tab stops in-place ONLY when MText changed & parsed cleanly
              (if (and mtChangedP (= invalidCount 0))
                (progn
                  (setq mtCurH (vl-catch-all-apply 'vla-get-Height (list mtObj)))
                  (if (or (vl-catch-all-error-p mtCurH) (not (numberp mtCurH)) (<= mtCurH 0.0))
                    (setq mtCurH 15.0)
                  )
                  (setq newBody (_R2L:FormatMTextTable entries mtCurH mtRawName r2lSettings))
                  (vl-catch-all-apply 'vla-put-TextString (list mtObj newBody))
                  (_R2L:FitMTextTabBoxWidth mtObj mtCurH)
                  (_R2L:ApplyMTextBackgroundMask mtObj)
                  (if (and mtMeta (fboundp 'stage:set-meta) (fboundp 'stage:meta-set))
                    (stage:set-meta mtObj (stage:meta-set mtMeta 'view-key (if createHatches "1" "0")))
                  )
                )
              )

              (setq previouslyLocked (_R2L:UnlockAllLayers doc))

              ;; --------------------------------------------------------------
              ;; STEP 1: SYNC LAYERS UPFRONT (SKIPPED WHEN MTEXT UNCHANGED & ALL EXIST)
              ;; --------------------------------------------------------------
              (setq syncedLayerKeys     nil
                    newLayerCount       0
                    overwroteLayerCount 0
                    keptLayerCount      0
                    failedLayerCount    0
                    layerWarnings       nil)
              (if needLayerSync
                (foreach rowSpec uniqueRows
                  (setq layName        (nth 0 rowSpec)
                        layKeyU        (strcase layName)
                        ;; Prevent a later unedited (never-cached) assembly in the same A2B run from
                        ;; clobbering shared layer colors that an earlier edited assembly just wrote.
                        doOverwriteLay (and mtChangedP
                                            overwriteLayers
                                            (or mtExplicitEditP
                                                forceFullP
                                                (not (and (boundp '*A2D-BUILD-OVERWROTE-LAYERS*)
                                                          (member layKeyU *A2D-BUILD-OVERWROTE-LAYERS*)))))
                        syncRes        (_R2L:EnsureAndSyncLayer doc rowSpec doOverwriteLay)
                        statusTag      (nth 0 syncRes)
                        warnMsg        (nth 1 syncRes))
                  (cond
                    ((= statusTag "NEW")
                     (setq newLayerCount   (1+ newLayerCount)
                           syncedLayerKeys (cons layKeyU syncedLayerKeys)))
                    ((= statusTag "OVERWROTE")
                     (setq overwroteLayerCount (1+ overwroteLayerCount)
                           syncedLayerKeys     (cons layKeyU syncedLayerKeys))
                     (if (and (boundp '*A2D-BUILD-OVERWROTE-LAYERS*)
                              (not (member layKeyU *A2D-BUILD-OVERWROTE-LAYERS*)))
                       (setq *A2D-BUILD-OVERWROTE-LAYERS* (cons layKeyU *A2D-BUILD-OVERWROTE-LAYERS*))
                     ))
                    ((= statusTag "KEPT")
                     (setq keptLayerCount (1+ keptLayerCount)))
                    (T
                     (setq failedLayerCount (1+ failedLayerCount)))
                  )
                  (if warnMsg
                    (setq layerWarnings (append layerWarnings (list (cons layName warnMsg))))
                  )
                )
              )

              ;; --------------------------------------------------------------
              ;; STEP 2: SCAN & RELAYER / REVERT DIRTY 2D VIEW BLOCK ENTITIES ONLY
              ;; --------------------------------------------------------------
              (setq scannedCount         0
                    totalRelayered       0
                    totalReverted        0
                    failedEntityCount    0
                    staleGenHatches      nil
                    staleDeleted         0
                    regionQueue          nil
                    patCache             nil
                    secHatchesCreated    0
                    elevHatchesCreated   0
                    hatchesFallbackSolid 0
                    hatchesFailed        0
                    hatchWarnings        nil
                    unmatchedCounts      nil
                    processedBlocks      nil
                    modifiedBlockNames   nil
                    layColorCache        nil
                    labLookup            (if (> rgbTol 0) (_R2L:PrecomputeLookupLabs uniqueRows) nil))

              (defun _ProcessViewSubEntity (e inBlkName blkLayU parentCol parentLayCol /
                                            eEd eType curLay liveRgb xdRgb colRes colSpec origRgb
                                            row targetLay regRole ok)
                (if (and e (= (type e) 'ENAME) (setq eEd (entget e)))
                  (progn
                    (setq eType (cdr (assoc 0 eEd)))
                    (if (and (= eType "HATCH") (_R2L:GetGenHatchXData e))
                      ;; Previously R2L-generated hatch -> queue for cleanup before fresh Step 3 generation
                      (setq staleGenHatches (cons (cons e inBlkName) staleGenHatches))
                      (progn
                        (setq scannedCount (1+ scannedCount)
                              curLay       (strcase (cdr (assoc 8 eEd)))
                              xdRgb        (_R2L:GetOrigRgbXData e)
                              liveRgb      (_R2L:GetEntityRgbInt e)
                              origRgb      (if xdRgb xdRgb liveRgb))
                        (if (and (null origRgb) (not (_R2L:IsIgnoredDraftingLayerP curLay nil)))
                          (progn
                            (setq colRes        (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layColorCache)
                                  colSpec       (nth 0 colRes)
                                  layColorCache (nth 1 colRes)
                                  origRgb       (if colSpec (nth 1 colSpec) nil))
                          )
                        )
                        (if origRgb
                          (progn
                            (if (null xdRgb)
                              (_R2L:SetOrigRgbXData e origRgb)
                            )
                            (if (setq row (_R2L:LookupRowWithTolerance origRgb lookup labLookup rgbTol))
                              (progn
                                (setq regRole   (if (= eType "REGION")
                                                  (_R2L:DetectRegionRole e inBlkName blkLayU)
                                                  nil)
                                      targetLay (nth 0 row)
                                      ok        (vl-catch-all-apply
                                                  '_R2L:AssignLayerAndColorByLayer
                                                  (list doc e targetLay propsMode)))
                                (if (and ok (not (vl-catch-all-error-p ok)))
                                  (progn
                                    (setq totalRelayered (1+ totalRelayered))
                                    (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                                      (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                                    )
                                    (if (and createHatches (= eType "REGION") regRole)
                                      (setq regionQueue (cons (list e row inBlkName regRole) regionQueue))
                                    )
                                  )
                                  (setq failedEntityCount (1+ failedEntityCount))
                                )
                              )
                              (progn
                                (if (and xdRgb (or (/= curLay "0") (/= liveRgb origRgb)))
                                  (progn
                                    (setq ok (vl-catch-all-apply
                                               '_R2L:RevertEntityToOrigRgb
                                               (list doc e origRgb)))
                                    (if (and ok (not (vl-catch-all-error-p ok)))
                                      (progn
                                        (setq totalReverted (1+ totalReverted))
                                        (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                                          (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                                        )
                                      )
                                      (setq failedEntityCount (1+ failedEntityCount))
                                    )
                                  )
                                )
                                (setq unmatchedCounts (_R2L:IncrementAssocCount origRgb unmatchedCounts))
                              )
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )

              (defun _ProcessViewBlockDef (bName blkLayU parentCol parentLayCol /
                                           key blkDef blkEnt subEnt subEd subType subLay
                                           subColRes subCol subLayRes subLayCol
                                           subObj subName effName)
                (if (and bName (= (type bName) 'STR) (> (strlen bName) 0)
                         blocks (not (vl-catch-all-error-p blocks)))
                  (progn
                    (setq key (strcase bName))
                    (if (not (member key processedBlocks))
                      (progn
                        (setq processedBlocks (cons key processedBlocks))
                        (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks bName)))
                        (if (_R2L:IsEditableBlockDefP blkDef)
                          (progn
                            (setq blkEnt (tblobjname "BLOCK" bName))
                            (if blkEnt
                              (progn
                                (setq subEnt (entnext blkEnt))
                                (while subEnt
                                  (setq subEd   (entget subEnt)
                                        subType (if subEd (cdr (assoc 0 subEd)) ""))
                                  (if (and subEd (not (member subType '("VERTEX" "SEQEND" "ENDBLK"))))
                                    (progn
                                      (if (= subType "INSERT")
                                        (progn
                                          (setq subLay    (if (cdr (assoc 8 subEd)) (cdr (assoc 8 subEd)) "0")
                                                subColRes (_R2L:ResolveEntityEffectiveColor doc subEnt parentCol parentLayCol layColorCache)
                                                subCol    (nth 0 subColRes)
                                                layColorCache (nth 1 subColRes)
                                                subLayRes (_R2L:GetLayerEffectiveColor doc subLay layColorCache)
                                                subLayCol (nth 0 subLayRes)
                                                layColorCache (nth 1 subLayRes)
                                                subObj    (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
                                          (if (and subObj (not (vl-catch-all-error-p subObj)))
                                            (progn
                                              (if (vlax-property-available-p subObj 'EffectiveName)
                                                (progn
                                                  (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list subObj)))
                                                  (if (and effName (not (vl-catch-all-error-p effName)))
                                                    (_ProcessViewBlockDef effName blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                                  )
                                                )
                                              )
                                              (setq subName (vl-catch-all-apply 'vla-get-Name (list subObj)))
                                              (if (and subName (not (vl-catch-all-error-p subName)))
                                                (_ProcessViewBlockDef subName blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                              )
                                            )
                                          )
                                        )
                                        (_ProcessViewSubEntity subEnt bName blkLayU parentCol parentLayCol)
                                      )
                                    )
                                  )
                                  (setq subEnt (entnext subEnt))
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

              (foreach vObj dirtyViewObjs
                (if (util:live-vla-p vObj)
                  (progn
                    (setq vEnt    (vlax-vla-object->ename vObj)
                          vEd     (if vEnt (entget vEnt) nil)
                          blkLayU (strcase (vla-get-Layer vObj)))
                    (if vEd
                      (if (= (cdr (assoc 0 vEd)) "INSERT")
                        (progn
                          (setq vColRes       (_R2L:ResolveEntityEffectiveColor doc vEnt nil nil layColorCache)
                                vCol          (nth 0 vColRes)
                                layColorCache (nth 1 vColRes)
                                vLayRes       (_R2L:GetLayerEffectiveColor doc (vla-get-Layer vObj) layColorCache)
                                vLay          (nth 0 vLayRes)
                                layColorCache (nth 1 vLayRes)
                                blkName       (cdr (assoc 2 vEd)))
                          (_ProcessViewBlockDef blkName blkLayU vCol vLay)
                          (if (vlax-property-available-p vObj 'EffectiveName)
                            (progn
                              (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                              (if (and effName (not (vl-catch-all-error-p effName)))
                                (_ProcessViewBlockDef effName blkLayU vCol vLay)
                              )
                            )
                          )
                        )
                        (_ProcessViewSubEntity vEnt nil blkLayU nil nil)
                      )
                    )
                  )
                )
              )

              ;; Delete previously R2L-generated hatches cleanly before recreating (or when CREATE_HATCHES = nil)
              (foreach stItem staleGenHatches
                (if (_R2L:DeleteEntitySafe (car stItem))
                  (progn
                    (setq staleDeleted (1+ staleDeleted))
                    (if (and (cdr stItem) (not (member (strcase (cdr stItem)) modifiedBlockNames)))
                      (setq modifiedBlockNames (cons (strcase (cdr stItem)) modifiedBlockNames))
                    )
                  )
                )
              )

              ;; --------------------------------------------------------------
              ;; STEP 3: CREATE NON-ASSOC HATCHES FROM MATCHED SECTION & ELEVATION REGIONS
              ;; --------------------------------------------------------------
              (if (and createHatches regionQueue)
                (progn
                  (setq regionQueue (reverse regionQueue))
                  (foreach rItem regionQueue
                    (setq rEnt     (nth 0 rItem)
                          rRow     (nth 1 rItem)
                          rBlk     (nth 2 rItem)
                          rRole    (nth 3 rItem)
                          ownerObj (_R2L:ResolveRegionOwner doc blocks rBlk rEnt))
                    (if (= rRole "ELEVATION")
                      (setq patType 1)
                      (progn
                        (setq patLookup (_R2L:ResolvePatternType (nth 7 rRow) patCache)
                              patType   (nth 0 patLookup)
                              patCache  (nth 1 patLookup))
                      )
                    )
                    (setq hRes (vl-catch-all-apply
                                 '_R2L:CreateHatchFromRegion
                                 (list doc ownerObj rEnt rRow r2lSettings patType rRole)))
                    (if (or (vl-catch-all-error-p hRes) (not (listp hRes)))
                      (progn
                        (setq hatchesFailed (1+ hatchesFailed))
                        (setq warnKey (strcat (nth 0 rRow) " : hatch creation error ("
                                              (if (vl-catch-all-error-p hRes)
                                                (vl-catch-all-error-message hRes)
                                                "unknown")
                                              ")"))
                        (if (not (member warnKey hatchWarnings))
                          (setq hatchWarnings (append hatchWarnings (list warnKey)))
                        )
                      )
                      (progn
                        (setq hOk      (nth 0 hRes)
                              hOutcome (nth 1 hRes)
                              hWarn    (nth 2 hRes))
                        (if hOk
                          (progn
                            (if (eq hOutcome 'ELEV_SOLID)
                              (setq elevHatchesCreated (1+ elevHatchesCreated))
                              (setq secHatchesCreated  (1+ secHatchesCreated))
                            )
                            (if (eq hOutcome 'FALLBACK_SOLID)
                              (setq hatchesFallbackSolid (1+ hatchesFallbackSolid))
                            )
                            (if (and rBlk (not (member (strcase rBlk) modifiedBlockNames)))
                              (setq modifiedBlockNames (cons (strcase rBlk) modifiedBlockNames))
                            )
                          )
                          (if (not (eq hOutcome 'SKIPPED_TINY))
                            (setq hatchesFailed (1+ hatchesFailed))
                          )
                        )
                        (if hWarn
                          (progn
                            (setq warnKey (strcat (nth 0 rRow) " : " hWarn))
                            (if (not (member warnKey hatchWarnings))
                              (setq hatchWarnings (append hatchWarnings (list warnKey)))
                            )
                          )
                        )
                      )
                    )
                  )
                )
              )

              ;; Stamp sync signature whenever layers synced cleanly so an isolated
              ;; un-hatchable region or bad sub-entity never prevents caching or forces
              ;; full re-relayering & layer overwrites on subsequent A2B runs.
              (if (= failedLayerCount 0)
                (progn
                  (_R2L:SetSyncSigXData mtObj r2lSig)
                  (foreach vObj dirtyViewObjs
                    (if (util:live-vla-p vObj)
                      (_R2L:SetSyncSigXData vObj r2lSig)
                    )
                  )
                )
              )

              ;; --------------------------------------------------------------
              ;; STEP 4: RESTORE LAYER LOCKS, REGEN & REPORT SUMMARY
              ;; --------------------------------------------------------------
              (setq finalLockList nil)
              (foreach lName previouslyLocked
                (if (not (member (strcase lName) syncedLayerKeys))
                  (setq finalLockList (cons lName finalLockList))
                )
              )
              (foreach rowSpec uniqueRows
                (if (and (nth 11 rowSpec)
                         (member (strcase (nth 0 rowSpec)) syncedLayerKeys))
                  (setq finalLockList (cons (nth 0 rowSpec) finalLockList))
                )
              )
              (_R2L:SetLayersLocked doc finalLockList)

              (if (or (> (length modifiedBlockNames) 0)
                      (> secHatchesCreated 0)
                      (> elevHatchesCreated 0)
                      (> staleDeleted 0)
                      (> totalReverted 0))
                (_R2L:CallWithHpMaxLoops 200000
                  (function (lambda ()
                    (vla-Regen doc (if (boundp 'acAllViewports) acAllViewports 1)))))
              )

              (setq prevNomutt (getvar "NOMUTT"))
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 0)))
              (princ (strcat "\n  [A2D-R2L] "
                             (if (> autoFilledCount 0)
                               (strcat "Auto-Fill: +" (itoa autoFilledCount) " realistic layer(s) (MText updated) | ")
                               "")
                             (if (> rgbTol 0)
                               (strcat "Tol=" (itoa rgbTol) " | ")
                               "")
                             (if needLayerSync
                               (strcat "Layers: " (itoa newLayerCount) " new, "
                                       (itoa overwroteLayerCount) " overwritten"
                                       (if (> keptLayerCount 0) (strcat ", " (itoa keptLayerCount) " kept") "")
                                       (if (> failedLayerCount 0) (strcat ", " (itoa failedLayerCount) " failed") ""))
                               "Layers: cached")
                             " | Views: " (itoa syncedViewCount) " synced"
                             (if (> cachedViewCount 0) (strcat ", " (itoa cachedViewCount) " cached") "")
                             " | Entities: " (itoa totalRelayered) " relayered"
                             (if (> totalReverted 0) (strcat ", " (itoa totalReverted) " reverted") "")
                             (if (> failedEntityCount 0) (strcat ", " (itoa failedEntityCount) " skipped") "")
                             " (" propsMode ", " (itoa (length modifiedBlockNames)) " blk(s))"
                             (if createHatches
                               (strcat " | Hatches: " (itoa secHatchesCreated) " sec, "
                                       (itoa elevHatchesCreated) " elev SOLID"
                                       (if (> staleDeleted 0) (strcat " (replaced " (itoa staleDeleted) ")") "")
                                       (if (> hatchesFailed 0) (strcat " [" (itoa hatchesFailed) " region(s) skipped]") "")
                                       " (x" (_R2L:FormatNumCompact scaleMult 2)
                                       ", Col=" colorStr ", Tr=" transpStr ")")
                               (strcat " | Hatches: OFF"
                                       (if (> staleDeleted 0) (strcat " (removed " (itoa staleDeleted) ")") "")))))
              (if (> invalidCount 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa invalidCount) " malformed line(s) skipped in MText (left unformatted so edits stay intact)."))
              )
              (if (> dupName 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa dupName) " duplicate layer name(s) skipped in MText."))
              )
              (if (> dupRgb 0)
                (princ (strcat "\n  [A2D-R2L WARN] " (itoa dupRgb) " duplicate RGB(s) in MText (first row wins)."))
              )
              (foreach w layerWarnings
                (princ (strcat "\n  [A2D-R2L Layer WARN] " (car w) " : " (cdr w)))
              )
              (foreach w hatchWarnings
                (princ (strcat "\n  [A2D-R2L Hatch WARN] " w))
              )
              (if unmatchedCounts
                (progn
                  (princ (strcat "\n  [A2D-R2L] Unmatched RGB(s) (" (itoa (length unmatchedCounts)) " unique):"))
                  (foreach pair unmatchedCounts
                    (princ (strcat "\n    ! RGB " (_R2L:PadRight (_R2L:RgbIntToString (car pair)) 13)
                                   " : " (itoa (cdr pair)) " object(s)"))
                  )
                )
              )
              (if (= prevNomutt 1) (vl-catch-all-apply 'setvar (list "NOMUTT" 1)))
              T
            )
          )
            )
          )
        )
      )
    )
  )
)

;; Backward-compatible 4-arg wrapper
(defun a2d:r2l-apply-to-assembly (doc ownerHandle viewCodes targetScale)
  (a2d:r2l-apply-to-assembly-ex doc ownerHandle viewCodes targetScale nil)
)

;; a2d:r2l-update-owner-name - Updates an assembly's R2L MText header & XRECORD raw-name
;; in-place when its linked STEP file is renamed, preserving all user rows/settings/height.
(defun a2d:r2l-update-owner-name (ownerHandle newRawName /
                                  mtRec mtObj meta parsed entries r2lSettings invalidCount
                                  curH bodyStr)
  (setq mtRec (a2d:r2l-find-owner-mtext
                (if (and (boundp '*A2D-R2L-CARD-OWNER*) *A2D-R2L-CARD-OWNER*)
                  *A2D-R2L-CARD-OWNER*
                  ownerHandle)))
  (if (and mtRec newRawName (= (type newRawName) 'STR) (> (strlen newRawName) 0))
    (progn
      (setq mtObj (cdr (assoc 'obj mtRec))
            meta  (cdr (assoc 'meta mtRec)))
      (if (and meta (fboundp 'stage:set-meta) (fboundp 'stage:meta-set))
        (stage:set-meta mtObj (stage:meta-set meta 'raw-name newRawName))
      )
      (setq parsed       (a2d:r2l-read-mtext mtObj)
            r2lSettings  (nth 2 parsed)
            invalidCount (nth 4 parsed)
            entries      (nth 7 parsed))
      (if (and (= invalidCount 0) entries)
        (progn
          (setq curH (vl-catch-all-apply 'vla-get-Height (list mtObj)))
          (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0))
            (setq curH 15.0)
          )
          (setq bodyStr (_R2L:FormatMTextTable entries curH newRawName r2lSettings))
          (vl-catch-all-apply 'vla-put-TextString (list mtObj bodyStr))
          (_R2L:FitMTextTabBoxWidth mtObj curH)
          (_R2L:ApplyMTextBackgroundMask mtObj)
          T
        )
        nil
      )
    )
    nil
  )
)

;; a2d:r2l-scan-unmapped-rgbs - Scans a 3D assembly (traversing nested block definitions)
;; and returns a list of unique "R,G,B" strings for any true-color RGBs not yet mapped
;; in the assembly's existing R2L MText card. Returns nil if no R2L card exists or all match.
(defun a2d:r2l-scan-unmapped-rgbs (doc ownerHandle entVlaList /
                                   mtRec mtObj parsed uniqueRows lookup r2lSettings rgbTol labLookup
                                   layCache visited unmapped
                                   obj en _WalkEnt _WalkBlk)
  (setq mtRec (a2d:r2l-find-owner-mtext
                (if (and (boundp '*A2D-R2L-CARD-OWNER*) *A2D-R2L-CARD-OWNER*)
                  *A2D-R2L-CARD-OWNER*
                  ownerHandle)))
  (if (null mtRec)
    nil
    (progn
      (setq mtObj       (cdr (assoc 'obj mtRec))
            parsed      (a2d:r2l-read-mtext mtObj)
            uniqueRows  (nth 0 parsed)
            lookup      (nth 1 parsed)
            r2lSettings (nth 2 parsed)
            rgbTol      (_R2L:SettingGet r2lSettings "RGB_TOLERANCE" 0)
            labLookup   (if (> rgbTol 0) (_R2L:PrecomputeLookupLabs uniqueRows) nil)
            layCache    nil
            visited     nil
            unmapped    nil)

      (defun _WalkEnt (e parentCol parentLayCol blkStack /
                       d tp layNm colRes colSpec rgb rgbStr bNm vObj effNm insColRes insCol insLayRes insLay)
        (if (and e (setq d (entget e)))
          (progn
            (setq tp    (cdr (assoc 0 d))
                  layNm (if (cdr (assoc 8 d)) (cdr (assoc 8 d)) "0"))
            (if (= tp "INSERT")
              (progn
                (setq insColRes (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                      insCol    (nth 0 insColRes)
                      layCache  (nth 1 insColRes)
                      insLayRes (_R2L:GetLayerEffectiveColor doc layNm layCache)
                      insLay    (nth 0 insLayRes)
                      layCache  (nth 1 insLayRes)
                      bNm       (cdr (assoc 2 d)))
                (if bNm (_WalkBlk bNm insCol (if (= (strcase layNm) "0") parentLayCol insLay) blkStack))
                (setq vObj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
                (if (and vObj (not (vl-catch-all-error-p vObj))
                         (vlax-property-available-p vObj 'EffectiveName))
                  (progn
                    (setq effNm (vl-catch-all-apply 'vla-get-EffectiveName (list vObj)))
                    (if (and effNm (not (vl-catch-all-error-p effNm))
                             (/= (strcase effNm) (strcase (if bNm bNm ""))))
                      (_WalkBlk effNm insCol (if (= (strcase layNm) "0") parentLayCol insLay) blkStack)
                    )
                  )
                )
              )
              (if (and (not (member tp '("VERTEX" "SEQEND" "ENDBLK" "ATTDEF" "ATTRIB")))
                       (not (_R2L:IsIgnoredDraftingLayerP layNm T)))
                (progn
                  (setq colRes   (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layCache)
                        colSpec  (nth 0 colRes)
                        layCache (nth 1 colRes)
                        rgb      (if colSpec (nth 1 colSpec) nil))
                  (if (and rgb (null (_R2L:LookupRowWithTolerance rgb lookup labLookup rgbTol)))
                    (progn
                      (setq rgbStr (_R2L:RgbIntToString rgb))
                      (if (not (member rgbStr unmapped))
                        (setq unmapped (cons rgbStr unmapped))
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )

      (defun _WalkBlk (bName parentCol parentLayCol blkStack / bU key bEnt subEnt)
        (if (and bName (= (type bName) 'STR) (> (strlen bName) 0))
          (progn
            (setq bU (strcase bName))
            (if (not (member bU blkStack))
              (progn
                (setq key (strcat bU "|"
                                  (if (and parentCol (nth 1 parentCol)) (itoa (nth 1 parentCol)) "-") "|"
                                  (if (and parentLayCol (nth 1 parentLayCol)) (itoa (nth 1 parentLayCol)) "-")))
                (if (not (member key visited))
                  (progn
                    (setq visited (cons key visited)
                          bEnt    (tblobjname "BLOCK" bName))
                    (if bEnt
                      (progn
                        (setq subEnt (entnext bEnt))
                        (while subEnt
                          (_WalkEnt subEnt parentCol parentLayCol (cons bU blkStack))
                          (setq subEnt (entnext subEnt))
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

      (foreach obj entVlaList
        (if (util:live-vla-p obj)
          (progn
            (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list obj)))
            (if (and en (not (vl-catch-all-error-p en)))
              (_WalkEnt en nil nil nil)
            )
          )
        )
      )
      (reverse unmapped)
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 8. HELPER COMMAND: A2D-STAGE-R2L (ALIAS: A2S-R2L)
;;;    Add or replace the editable R2L MText for any staged assembly anytime.
;;; --------------------------------------------------------------------------

(defun c:A2D-STAGE-R2L ( / *error* doc mspace oldCmd oldOs oldLay
                     allGizmos ownerMap g meta own
                     selOwner selMeta rawName membersCsv es vlaObj
                     existRec existPlain existPos existH dlgRes
                     ents view2dEnts ownGizmos gz gMeta gCode vEnts ve scanPair
                     asmBB minP maxP center3d cfgBottomPt
                     finRows finLookup finEntries finSettings finTol
                     afRes afGenRows afMergeRes afBuilt afAdded afAci)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc)
        oldCmd (getvar "CMDECHO")
        oldOs  (getvar "OSMODE")
        oldLay (getvar "CLAYER"))

  (defun *error* (msg)
    (_R2L:CleanupAllTempFiles)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if (fboundp 'a2d:undo-reset) (a2d:undo-reset doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-R2L Error]: " msg))
    )
    (princ)
  )

  (if (not (fboundp 'stage:collect-gizmos))
    (princ "\n[A2D-STAGE-R2L] Auto2DProjector Stage Engine (12_A2D_Stage_Engine.lsp) is not loaded.")
    (progn
      (setq allGizmos (stage:collect-gizmos nil nil)
            ownerMap  nil)
      (foreach g allGizmos
        (setq meta (cdr (assoc 'meta g))
              own  (cdr (assoc 'owner meta)))
        (if (not (assoc own ownerMap))
          (setq ownerMap (cons (cons own meta) ownerMap))
        )
      )
      (setq ownerMap (reverse ownerMap))

      (cond
        ((null ownerMap)
         (princ "\n[A2D-STAGE-R2L] No staged assemblies found. Run A2D-STAGE (A2S) first."))
        (T
         (if (= (length ownerMap) 1)
           (setq selOwner (car (car ownerMap))
                 selMeta  (cdr (car ownerMap)))
           (progn
             (setq es (entsel "\n[A2D-STAGE-R2L] Select any staging gizmo or MText card of the target assembly: "))
             (if (and es
                      (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
                      (setq meta   (stage:read-meta vlaObj)))
               (setq selOwner (cdr (assoc 'owner meta))
                     selMeta  meta)
               (princ "\n[A2D-STAGE-R2L] Cancelled or invalid staging object.")
             )
           )
         )
         (if selOwner
           (progn
             (setq rawName    (cdr (assoc 'raw-name selMeta))
                   membersCsv (cdr (assoc 'members-csv selMeta))
                   existRec   (a2d:r2l-find-owner-mtext selOwner)
                   existPlain (if existRec (a2d:r2l-read-mtext-plain (cdr (assoc 'obj existRec))) nil)
                   existPos   (if existRec
                                (util:variant-safearray->list
                                  (vl-catch-all-apply 'vla-get-InsertionPoint (list (cdr (assoc 'obj existRec)))))
                                nil)
                   existH     (if existRec
                                (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj existRec))))
                                nil))
             (if (vl-catch-all-error-p existH) (setq existH nil))

             (setq ents       (stage:resolve-assembly-ents selOwner membersCsv)
                   view2dEnts nil)
             ;; Collect any already-projected 2D view blocks owned by selOwner for dual 3D+2D scanning
             (if (and (fboundp 'stage:collect-gizmos) (fboundp 'ms2d:collect-entities-by-view-tag))
               (progn
                 (setq ownGizmos (stage:collect-gizmos selOwner nil))
                 (foreach gz ownGizmos
                   (setq gMeta (cdr (assoc 'meta gz))
                         gCode (if gMeta (cdr (assoc 'code gMeta)) nil))
                   (if (and gCode (/= (strcase gCode) "CFG") (/= (strcase gCode) "R2L"))
                     (progn
                       (setq vEnts (ms2d:collect-entities-by-view-tag selOwner gCode T))
                       (foreach ve vEnts
                         (if (util:live-vla-p ve)
                           (setq view2dEnts (cons ve view2dEnts))
                         )
                       )
                     )
                   )
                 )
                 (setq view2dEnts (reverse view2dEnts))
               )
             )
             (setq scanPair (if view2dEnts (list 'DUAL ents view2dEnts) ents)
                   dlgRes   (_R2L:ShowDialogForEnts 'STAGE existPlain (not (null existPlain)) scanPair))
             (cond
               ((or (null dlgRes) (eq dlgRes 'SKIP))
                (princ "\n[A2D-STAGE-R2L] Unchanged."))
               (T
                (setq asmBB       (geom:group-bbox ents)
                      finRows     (nth 0 dlgRes)
                      finLookup   (nth 1 dlgRes)
                      finEntries  (nth 5 dlgRes)
                      finSettings (nth 6 dlgRes)
                      finTol      (_R2L:SettingGet finSettings "RGB_TOLERANCE" 0)
                      afAdded     0
                      afAci       0)
                (if (null asmBB)
                  (princ "\n[A2D-STAGE-R2L] Could not resolve source 3D assembly bounds.")
                  (progn
                    (if (and (_R2L:SettingGet finSettings "AUTO_FILL_MISSING" nil) scanPair)
                      (progn
                        (setq afRes     (_R2L:RunAutoFillScan
                                          doc scanPair finLookup finRows
                                          (mapcar '(lambda (r) (strcase (nth 0 r))) finRows)
                                          T T T finTol)
                              afGenRows (nth 0 afRes)
                              afAci     (nth 1 afRes))
                        (if afGenRows
                          (progn
                            (setq finEntries (_R2L:AppendRowsToEntries finEntries afGenRows)
                                  afMergeRes (if (> finTol 0)
                                               (_R2L:MergeEntriesByTolerance finEntries finTol)
                                               (list finEntries 0))
                                  finEntries (nth 0 afMergeRes)
                                  afBuilt    (_R2L:BuildTables finEntries)
                                  finRows    (nth 0 afBuilt)
                                  afAdded    (length afGenRows))
                          )
                        )
                      )
                    )
                    (setq minP     (car asmBB)
                          maxP     (cadr asmBB)
                          center3d (v* (v+ minP maxP) 0.5))
                    ;; Always stack cleanly below CFG and fit within the stage's side
                    (setq existPos (if (fboundp 'a2d:cfg-next-stack-point)
                                     (a2d:cfg-next-stack-point selOwner minP maxP)
                                     nil))
                    (if (fboundp 'a2d:undo-start) (a2d:undo-start doc))
                    (setvar "CMDECHO" 0)
                    (setvar "OSMODE"  0)
                    (setvar "CTAB"    "Model")
                    (if (fboundp 'draft:ensure-layers) (draft:ensure-layers doc))
                    (a2d:r2l-spawn-mtext doc mspace selOwner rawName membersCsv
                      minP maxP center3d finEntries finSettings existPos nil)
                    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
                    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
                    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
                    (if (fboundp 'a2d:undo-end) (a2d:undo-end doc))
                    (princ (strcat "\n[A2D-STAGE-R2L OK] Placed editable RGB-to-Layer MText ("
                                   (itoa (length finRows)) " layer(s)"
                                   (if (> afAdded 0) (strcat ", +" (itoa afAdded) " auto-filled") "")
                                   (if (> afAci 0) (strcat ", " (itoa afAci) " ACI->RGB") "")
                                   ") for [" rawName "]. Run A2B to apply."))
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
(defun c:A2S-R2L () (c:A2D-STAGE-R2L))

;;; --------------------------------------------------------------------------
;;; 9. STANDALONE COMMAND: RGB2LAYER (ALIAS: R2L)
;;; --------------------------------------------------------------------------

(defun c:RGB2LAYER ( / *error* acadApp doc blocks preSS dlgRes uniqueRows lookup labLookup rawText entries dlgScanSS
                       includeBlocks createHatches autoAlignAnsi31 overwriteLayers autoFillMissing rgbTol
                       r2lSettings scaleMult transpStr colorStr propsMode
                       afRes afGenRows afAci afMergeRes afBuilt autoFilledCount
                       ss oldCmd oldRegenMode oldHighlight undoStarted previouslyLocked
                       layerStatusMap syncedLayerKeys newLayerCount overwroteLayerCount keptLayerCount
                       failedLayerCount layerWarnings
                       scannedCount totalRelayered failedEntityCount
                       staleGenHatches staleDeleted looseRegionHandles
                       regionQueue existingAnsi31Queue existingAnsi31Aligned
                       patCache secHatchesCreated elevHatchesCreated hatchesFallbackSolid
                       hatchesFailed hatchWarnings
                       stItem rItem rEnt rRow rBlk rRole ownerObj patLookup patType hRes hOk hOutcome hWarn warnKey
                       exItem alignTag
                       unmatchedCounts processedBlocks modifiedBlockNames layColorCache
                       i ent ed blkLayU blkName vlaIns effName insColRes insCol insLayRes insLay
                       syncRes statusTag warnMsg rowSpec layName finalLockList
                       _ProcessSingleEntity _ProcessInsertAttribs _ProcessBlockDef)

  (setq acadApp          (vl-catch-all-apply 'vlax-get-acad-object nil)
        doc              (if (and acadApp (not (vl-catch-all-error-p acadApp)))
                           (vl-catch-all-apply 'vla-get-ActiveDocument (list acadApp)))
        blocks           (if (and doc (not (vl-catch-all-error-p doc)))
                           (vl-catch-all-apply 'vla-get-Blocks (list doc)))
        oldCmd           (getvar "CMDECHO")
        oldRegenMode     (getvar "REGENMODE")
        oldHighlight     (getvar "HIGHLIGHT")
        undoStarted      nil
        previouslyLocked nil)

  (defun *error* (msg / guard)
    (setq guard 0)
    (while (and (> (getvar "CMDACTIVE") 0) (< guard 5))
      (setq guard (1+ guard))
      (if (fboundp 'command-s)
        (vl-catch-all-apply 'command-s (list ""))
        (vl-catch-all-apply 'vl-cmdf   (list))
      )
    )
    (_R2L:CleanupAllTempFiles)
    (setq *R2L-LayersAllUnlocked* nil
          *R2L-XDataAppsReady*    nil)
    (if (and doc (not (vl-catch-all-error-p doc)) previouslyLocked)
      (vl-catch-all-apply '_R2L:SetLayersLocked (list doc previouslyLocked))
    )
    (if (and doc (not (vl-catch-all-error-p doc)) undoStarted)
      (vl-catch-all-apply 'vla-EndUndoMark (list doc))
    )
    (if (numberp oldHighlight) (vl-catch-all-apply 'setvar (list "HIGHLIGHT" oldHighlight)))
    (if (numberp oldRegenMode) (vl-catch-all-apply 'setvar (list "REGENMODE" oldRegenMode)))
    (if oldCmd (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd)))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*,*break*")))
      (princ (strcat "\n[R2L] Error: " msg))
    )
    (princ)
  )

  (if (or (null doc) (vl-catch-all-error-p doc))
    (progn
      (princ "\n[R2L] Error: No active AutoCAD document available.")
      (princ)
    )
    (progn
      (setq preSS (ssget "_I"))

      (setq dlgRes (_R2L:ShowDialogForEnts 'STANDALONE nil nil preSS))
      (if (null dlgRes)
        (princ "\n[R2L] Cancelled.")
        (progn
          (setq uniqueRows      (nth 0 dlgRes)
                lookup          (nth 1 dlgRes)
                includeBlocks   (nth 2 dlgRes)
                createHatches   (nth 3 dlgRes)
                rawText         (nth 4 dlgRes)
                entries         (nth 5 dlgRes)
                r2lSettings     (nth 6 dlgRes)
                dlgScanSS       (nth 7 dlgRes)
                autoAlignAnsi31 (_R2L:SettingGet r2lSettings "AUTO_ALIGN_ANSI31" T)
                overwriteLayers (_R2L:SettingGet r2lSettings "OVERWRITE_LAYERS"  nil)
                autoFillMissing (_R2L:SettingGet r2lSettings "AUTO_FILL_MISSING" nil)
                rgbTol          (_R2L:SettingGet r2lSettings "RGB_TOLERANCE"     0)
                scaleMult       (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT"  0.2)
                transpStr       (_R2L:SettingGet r2lSettings "HATCH_TRANSP"      "50")
                colorStr        (_R2L:SettingGet r2lSettings "HATCH_COLOR"       "8")
                propsMode       (_R2L:SettingGet r2lSettings "ENTITY_PROPS"      "BYBLOCK")
                autoFilledCount 0
                afAci           0)

          (cond
            ((and preSS (= (type preSS) 'PICKSET) (> (sslength preSS) 0))
             (setq ss preSS))
            ((and dlgScanSS (= (type dlgScanSS) 'PICKSET) (> (sslength dlgScanSS) 0))
             (setq ss dlgScanSS))
            (T
             (princ "\n[R2L] Select objects to check & relayer [Enter to sync layers only]: ")
             (setq ss (ssget))
             (if (null ss)
               (princ "\n[R2L] No objects selected â€” syncing layers only (Step 1).")
             ))
          )

          ;; Optional Auto-Fill Missing RGBs from Realistic DB before Step 1 (works even on empty table!)
          (if (and autoFillMissing ss (> (sslength ss) 0))
            (progn
              (setq afRes     (_R2L:RunAutoFillScan
                                doc ss lookup uniqueRows
                                (mapcar '(lambda (r) (strcase (nth 0 r))) uniqueRows)
                                includeBlocks T nil rgbTol)
                    afGenRows (nth 0 afRes)
                    afAci     (nth 1 afRes))
              (if afGenRows
                (progn
                  (setq entries         (_R2L:AppendRowsToEntries entries afGenRows)
                        afMergeRes      (if (> rgbTol 0)
                                          (_R2L:MergeEntriesByTolerance entries rgbTol)
                                          (list entries 0))
                        entries         (nth 0 afMergeRes)
                        rawText         (_R2L:EntriesToRawText entries)
                        afBuilt         (_R2L:BuildTables entries)
                        uniqueRows      (nth 0 afBuilt)
                        lookup          (nth 1 afBuilt)
                        autoFilledCount (length afGenRows)
                        *R2L-LastRawText* rawText)
                  (princ (strcat "\n[R2L] Auto-Fill: generated " (itoa autoFilledCount)
                                 " realistic layer(s) from Db_RealisticLayers.lsp"
                                 (if (> rgbTol 0) (strcat " (merged @ tol " (itoa rgbTol) ")") "")
                                 (if (> afAci 0) (strcat " (" (itoa afAci) " ACI->RGB)") "")
                                 "."))
                )
              )
            )
          )

          (setvar "CMDECHO" 0)
          (vl-catch-all-apply 'setvar (list "REGENMODE" 0))
          (vl-catch-all-apply 'setvar (list "HIGHLIGHT" 0))
          (vl-catch-all-apply 'vla-StartUndoMark (list doc))
          (setq undoStarted T
                *R2L-XDataAppsReady* nil)
          (_R2L:EnsureXDataApps)

          (setq previouslyLocked (_R2L:UnlockAllLayers doc))

          ;; STEP 1: CREATE MISSING LAYERS UPFRONT (AND OVERWRITE EXISTING IF ENABLED)
          (setq layerStatusMap      nil
                syncedLayerKeys     nil
                newLayerCount       0
                overwroteLayerCount 0
                keptLayerCount      0
                failedLayerCount    0
                layerWarnings       nil)

          (princ (strcat "\n[R2L] Step 1/3: "
                         (if overwriteLayers "Creating & overwriting " "Creating missing ")
                         (itoa (length uniqueRows)) " layer(s) upfront..."))

          (foreach rowSpec uniqueRows
            (setq layName   (nth 0 rowSpec)
                  syncRes   (_R2L:EnsureAndSyncLayer doc rowSpec overwriteLayers)
                  statusTag (nth 0 syncRes)
                  warnMsg   (nth 1 syncRes))
            (cond
              ((= statusTag "NEW")
               (setq newLayerCount   (1+ newLayerCount)
                     syncedLayerKeys (cons (strcase layName) syncedLayerKeys)))
              ((= statusTag "OVERWROTE")
               (setq overwroteLayerCount (1+ overwroteLayerCount)
                     syncedLayerKeys     (cons (strcase layName) syncedLayerKeys)))
              ((= statusTag "KEPT")
               (setq keptLayerCount (1+ keptLayerCount)))
              (T
               (setq failedLayerCount (1+ failedLayerCount)))
            )
            (if warnMsg
              (setq layerWarnings (append layerWarnings (list (cons layName warnMsg))))
            )
            (setq layerStatusMap
              (append layerStatusMap (list (list layName statusTag 0))))
          )

          ;; STEP 2: CHECK ALL OBJECTS & RELAYER ALL ELEMENTS FIRST
          (setq scannedCount         0
                totalRelayered       0
                failedEntityCount    0
                staleGenHatches      nil
                staleDeleted         0
                looseRegionHandles    nil
                regionQueue           nil
                existingAnsi31Queue   nil
                existingAnsi31Aligned 0
                patCache              nil
                secHatchesCreated    0
                elevHatchesCreated   0
                hatchesFallbackSolid 0
                hatchesFailed        0
                hatchWarnings        nil
                unmatchedCounts      nil
                processedBlocks      nil
                modifiedBlockNames   nil
                layColorCache        nil
                labLookup            (if (> rgbTol 0) (_R2L:PrecomputeLookupLabs uniqueRows) nil))

          (defun _ProcessSingleEntity (e inBlkName blkLayU parentCol parentLayCol /
                                       eEd eType curLay xdRgb liveRgb colRes colSpec origRgb
                                       row targetLay regRole regH ok)
            (if (and e (= (type e) 'ENAME) (setq eEd (entget e)))
              (progn
                (setq eType (cdr (assoc 0 eEd)))
                (if (and (= eType "HATCH") (_R2L:GetGenHatchXData e))
                  ;; Previously R2L-generated hatch -> queue for cleanup before fresh Step 3 generation
                  (setq staleGenHatches (cons (cons e inBlkName) staleGenHatches))
                  (progn
                    (setq scannedCount (1+ scannedCount)
                          curLay       (if (cdr (assoc 8 eEd)) (cdr (assoc 8 eEd)) "0")
                          xdRgb        (_R2L:GetOrigRgbXData e)
                          liveRgb      (_R2L:GetEntityRgbInt e)
                          origRgb      (if xdRgb xdRgb liveRgb))
                    (if (and (null origRgb) (not (_R2L:IsIgnoredDraftingLayerP curLay nil)))
                      (progn
                        (setq colRes        (_R2L:ResolveEntityEffectiveColor doc e parentCol parentLayCol layColorCache)
                              colSpec       (nth 0 colRes)
                              layColorCache (nth 1 colRes)
                              origRgb       (if colSpec (nth 1 colSpec) nil))
                      )
                    )
                    (if origRgb
                      (if (setq row (_R2L:LookupRowWithTolerance origRgb lookup labLookup rgbTol))
                        (progn
                          (if (and (null xdRgb) (or inBlkName (= eType "REGION")))
                            (_R2L:SetOrigRgbXData e origRgb)
                          )
                          (setq regRole   (if (= eType "REGION")
                                            (_R2L:DetectRegionRole e inBlkName blkLayU)
                                            nil)
                                targetLay (nth 0 row)
                                ok        (vl-catch-all-apply
                                            '_R2L:AssignLayerAndColorByLayer
                                            (list doc e targetLay propsMode)))
                          (if (and ok (not (vl-catch-all-error-p ok)))
                            (progn
                              (setq totalRelayered (1+ totalRelayered))
                              (setq layerStatusMap
                                (mapcar
                                  '(lambda (entry)
                                     (if (= (strcase (car entry)) (strcase targetLay))
                                       (list (nth 0 entry) (nth 1 entry) (1+ (nth 2 entry)))
                                       entry))
                                  layerStatusMap))
                              (if (and inBlkName (not (member (strcase inBlkName) modifiedBlockNames)))
                                (setq modifiedBlockNames (cons (strcase inBlkName) modifiedBlockNames))
                              )
                              (if (and (= eType "REGION") regRole)
                                (progn
                                  (if (null inBlkName)
                                    (progn
                                      (setq regH (cdr (assoc 5 eEd)))
                                      (if (and regH (not (member regH looseRegionHandles)))
                                        (setq looseRegionHandles (cons regH looseRegionHandles))
                                      )
                                    )
                                  )
                                  (if createHatches
                                    (setq regionQueue (cons (list e row inBlkName regRole) regionQueue))
                                  )
                                )
                              )
                              (if (and (= eType "HATCH") autoAlignAnsi31)
                                (setq existingAnsi31Queue (cons (cons e inBlkName) existingAnsi31Queue))
                              )
                            )
                            (setq failedEntityCount (1+ failedEntityCount))
                          )
                        )
                        (setq unmatchedCounts (_R2L:IncrementAssocCount origRgb unmatchedCounts))
                      )
                    )
                  )
                )
              )
            )
          )

          (defun _ProcessInsertAttribs (insEnt parentCol parentLayCol / insEd subEnt subEd subType)
            (setq insEd (entget insEnt))
            (if (and insEd (= (cdr (assoc 66 insEd)) 1))
              (progn
                (setq subEnt (entnext insEnt))
                (while (and subEnt
                            (setq subEd (entget subEnt))
                            (setq subType (cdr (assoc 0 subEd)))
                            (/= subType "SEQEND"))
                  (if (= subType "ATTRIB")
                    (_ProcessSingleEntity subEnt nil nil parentCol parentLayCol)
                  )
                  (setq subEnt (entnext subEnt))
                )
              )
            )
          )

          (defun _ProcessBlockDef (bName blkLayU parentCol parentLayCol /
                                   key blkDef blkEnt subEnt subEd subType subLay
                                   subColRes subCol subLayRes subLayCol subInsObj subNm subEff)
            (if (and bName (= (type bName) 'STR) (> (strlen bName) 0)
                     blocks (not (vl-catch-all-error-p blocks)))
              (progn
                (setq key (strcase bName))
                (if (not (member key processedBlocks))
                  (progn
                    (setq processedBlocks (cons key processedBlocks))
                    (setq blkDef (vl-catch-all-apply 'vla-Item (list blocks bName)))
                    (if (_R2L:IsEditableBlockDefP blkDef)
                      (progn
                        (setq blkEnt (tblobjname "BLOCK" bName))
                        (if blkEnt
                          (progn
                            (setq subEnt (entnext blkEnt))
                            (while subEnt
                              (setq subEd   (entget subEnt)
                                    subType (if subEd (cdr (assoc 0 subEd)) ""))
                              (if (and subEd (not (member subType '("VERTEX" "SEQEND" "ENDBLK"))))
                                (if (= subType "INSERT")
                                  (progn
                                    (setq subLay    (if (cdr (assoc 8 subEd)) (cdr (assoc 8 subEd)) "0")
                                          subColRes (_R2L:ResolveEntityEffectiveColor doc subEnt parentCol parentLayCol layColorCache)
                                          subCol    (nth 0 subColRes)
                                          layColorCache (nth 1 subColRes)
                                          subLayRes (_R2L:GetLayerEffectiveColor doc subLay layColorCache)
                                          subLayCol (nth 0 subLayRes)
                                          layColorCache (nth 1 subLayRes)
                                          subNm     (cdr (assoc 2 subEd)))
                                    (_ProcessBlockDef subNm blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                    (setq subInsObj (vl-catch-all-apply 'vlax-ename->vla-object (list subEnt)))
                                    (if (and subInsObj (not (vl-catch-all-error-p subInsObj))
                                             (vlax-property-available-p subInsObj 'EffectiveName))
                                      (progn
                                        (setq subEff (vl-catch-all-apply 'vla-get-EffectiveName (list subInsObj)))
                                        (if (and subEff (not (vl-catch-all-error-p subEff)))
                                          (_ProcessBlockDef subEff blkLayU subCol (if (= (strcase subLay) "0") parentLayCol subLayCol))
                                        )
                                      )
                                    )
                                  )
                                  (_ProcessSingleEntity subEnt bName blkLayU parentCol parentLayCol)
                                )
                              )
                              (setq subEnt (entnext subEnt))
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

          (if (and ss (> (sslength ss) 0))
            (progn
              (princ (strcat "\n[R2L] Step 2/3: Checking & relayering "
                             (itoa (sslength ss)) " selected object(s) one by one (" propsMode ")..."))
              (setq i 0)
              (while (< i (sslength ss))
                (setq ent (ssname ss i)
                      ed  (if ent (entget ent) nil))
                (if ed
                  (progn
                    (setq blkLayU (strcase (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "")))
                    (if (and includeBlocks (= (cdr (assoc 0 ed)) "INSERT"))
                      (progn
                        (setq insColRes     (_R2L:ResolveEntityEffectiveColor doc ent nil nil layColorCache)
                              insCol        (nth 0 insColRes)
                              layColorCache (nth 1 insColRes)
                              insLayRes     (_R2L:GetLayerEffectiveColor doc (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) "0") layColorCache)
                              insLay        (nth 0 insLayRes)
                              layColorCache (nth 1 insLayRes))
                        ;; If this INSERT carries an A2B R2L cache signature, invalidate it so next A2B re-syncs cleanly
                        (if (_R2L:GetSyncSigXData ent)
                          (_R2L:SetSyncSigXData ent "MANUAL_R2L")
                        )
                        (_ProcessInsertAttribs ent insCol insLay)
                        (setq blkName (cdr (assoc 2 ed)))
                        (_ProcessBlockDef blkName blkLayU insCol insLay)
                        (setq vlaIns (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                        (if (and vlaIns (not (vl-catch-all-error-p vlaIns))
                                 (vlax-property-available-p vlaIns 'EffectiveName))
                          (progn
                            (setq effName (vl-catch-all-apply 'vla-get-EffectiveName (list vlaIns)))
                            (if (and effName (not (vl-catch-all-error-p effName)))
                              (_ProcessBlockDef effName blkLayU insCol insLay)
                            )
                          )
                        )
                      )
                      (_ProcessSingleEntity ent nil blkLayU nil nil)
                    )
                  )
                )
                (setq i (1+ i))
              )
              (princ (strcat "\n[R2L] Step 2/3 complete: " (itoa totalRelayered)
                             " object(s) relayered."))
            )
            (princ "\n[R2L] Step 2/3: No objects to scan (Step 1 layers were still created/overwritten).")
          )

          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoStarted nil)

          ;; STEP 3: CLEAN UP STALE R2L HATCHES & CREATE NEW NON-ASSOC HATCHES FROM MATCHED REGIONS
          (vl-catch-all-apply 'vla-StartUndoMark (list doc))
          (setq undoStarted T)

          (foreach stItem staleGenHatches
            (if (_R2L:DeleteEntitySafe (car stItem))
              (progn
                (setq staleDeleted (1+ staleDeleted))
                (if (and (cdr stItem) (not (member (strcase (cdr stItem)) modifiedBlockNames)))
                  (setq modifiedBlockNames (cons (strcase (cdr stItem)) modifiedBlockNames))
                )
              )
            )
          )
          (if looseRegionHandles
            (setq staleDeleted (+ staleDeleted (_R2L:DeleteLooseGenHatchesForRegs looseRegionHandles)))
          )

          (if (and createHatches regionQueue)
            (progn
              (setq regionQueue (reverse regionQueue))
              (princ (strcat "\n[R2L] Step 3/3: Creating hatches from " (itoa (length regionQueue))
                             " matched Section/Elevation region(s) (Mult=" (_R2L:FormatNumCompact scaleMult 2)
                             "x, Color=" colorStr ", Transp=" transpStr ")..."))
              (foreach rItem regionQueue
                (setq rEnt     (nth 0 rItem)
                      rRow     (nth 1 rItem)
                      rBlk     (nth 2 rItem)
                      rRole    (nth 3 rItem)
                      ownerObj (_R2L:ResolveRegionOwner doc blocks rBlk rEnt))
                (if (= rRole "ELEVATION")
                  (setq patType 1)
                  (progn
                    (setq patLookup (_R2L:ResolvePatternType (nth 7 rRow) patCache)
                          patType   (nth 0 patLookup)
                          patCache  (nth 1 patLookup))
                  )
                )
                (setq hRes (vl-catch-all-apply
                             '_R2L:CreateHatchFromRegion
                             (list doc ownerObj rEnt rRow r2lSettings patType rRole)))
                (if (or (vl-catch-all-error-p hRes) (not (listp hRes)))
                  (progn
                    (setq hatchesFailed (1+ hatchesFailed))
                    (setq warnKey (strcat (nth 0 rRow) " : hatch creation error ("
                                          (if (vl-catch-all-error-p hRes)
                                            (vl-catch-all-error-message hRes)
                                            "unknown")
                                          ")"))
                    (if (not (member warnKey hatchWarnings))
                      (setq hatchWarnings (append hatchWarnings (list warnKey)))
                    )
                  )
                  (progn
                    (setq hOk      (nth 0 hRes)
                          hOutcome (nth 1 hRes)
                          hWarn    (nth 2 hRes))
                    (if hOk
                      (progn
                        (if (eq hOutcome 'ELEV_SOLID)
                          (setq elevHatchesCreated (1+ elevHatchesCreated))
                          (setq secHatchesCreated  (1+ secHatchesCreated))
                        )
                        (if (eq hOutcome 'FALLBACK_SOLID)
                          (setq hatchesFallbackSolid (1+ hatchesFallbackSolid))
                        )
                        (if (and rBlk (not (member (strcase rBlk) modifiedBlockNames)))
                          (setq modifiedBlockNames (cons (strcase rBlk) modifiedBlockNames))
                        )
                      )
                      (if (not (eq hOutcome 'SKIPPED_TINY))
                        (setq hatchesFailed (1+ hatchesFailed))
                      )
                    )
                    (if hWarn
                      (progn
                        (setq warnKey (strcat (nth 0 rRow) " : " hWarn))
                        (if (not (member warnKey hatchWarnings))
                          (setq hatchWarnings (append hatchWarnings (list warnKey)))
                        )
                      )
                    )
                  )
                )
              )
            )
            (if createHatches
              (princ "\n[R2L] Step 3/3: No matched Section/Elevation REGION entities to hatch.")
              (if (> staleDeleted 0)
                (princ (strcat "\n[R2L] Step 3/3: Hatch creation OFF â€” removed " (itoa staleDeleted) " previous R2L hatch(es)."))
              )
            )
          )

          (if (and autoAlignAnsi31 existingAnsi31Queue)
            (progn
              (foreach exItem (reverse existingAnsi31Queue)
                (setq alignTag (_R2L:AutoAlignExistingAnsi31Hatch (car exItem)))
                (if alignTag
                  (progn
                    (setq existingAnsi31Aligned (1+ existingAnsi31Aligned))
                    (if (and (cdr exItem) (not (member (strcase (cdr exItem)) modifiedBlockNames)))
                      (setq modifiedBlockNames (cons (strcase (cdr exItem)) modifiedBlockNames))
                    )
                  )
                )
              )
            )
          )

          ;; STEP 4: RESTORE LOCK STATES, REGEN & CLOSE UNDO
          (setq finalLockList nil)
          (foreach lName previouslyLocked
            (if (not (member (strcase lName) syncedLayerKeys))
              (setq finalLockList (cons lName finalLockList))
            )
          )
          (foreach rowSpec uniqueRows
            (if (and (nth 11 rowSpec)
                     (member (strcase (nth 0 rowSpec)) syncedLayerKeys))
              (setq finalLockList (cons (nth 0 rowSpec) finalLockList))
            )
          )
          (_R2L:SetLayersLocked doc finalLockList)
          (setq previouslyLocked nil)

          (if (or (> (length modifiedBlockNames) 0)
                  (> secHatchesCreated 0)
                  (> elevHatchesCreated 0)
                  (> staleDeleted 0)
                  (> existingAnsi31Aligned 0))
            (_R2L:CallWithHpMaxLoops 200000
              (function (lambda ()
                (vla-Regen doc (if (boundp 'acAllViewports) acAllViewports 1)))))
          )

          (vl-catch-all-apply 'vla-EndUndoMark (list doc))
          (setq undoStarted nil)
          (if (numberp oldHighlight) (vl-catch-all-apply 'setvar (list "HIGHLIGHT" oldHighlight)))
          (if (numberp oldRegenMode) (vl-catch-all-apply 'setvar (list "REGENMODE" oldRegenMode)))
          (setvar "CMDECHO" oldCmd)
          (_R2L:CleanupAllTempFiles)

          ;; SUMMARY REPORT
          (princ "\n================================================================")
          (princ (strcat "\n[R2L] Step 1 â€” Layers synced upfront: "
                         (itoa newLayerCount) " created, "
                         (itoa overwroteLayerCount) " overwritten"
                         (if (> keptLayerCount 0)
                           (strcat ", " (itoa keptLayerCount) " kept existing")
                           "")
                         (if (> failedLayerCount 0)
                           (strcat ", " (itoa failedLayerCount) " FAILED")
                           "")
                         "."))
          (princ (strcat "\n[R2L] Step 2 â€” Entities relayered   : "
                         (itoa totalRelayered) " of " (itoa scannedCount) " scanned (" propsMode
                         (if (> rgbTol 0) (strcat ", Tol=" (itoa rgbTol)) "") ")"
                         (if (> (length modifiedBlockNames) 0)
                           (strcat " (" (itoa (length modifiedBlockNames)) " block definition(s) updated)")
                           "")
                         (if (> failedEntityCount 0)
                           (strcat " [" (itoa failedEntityCount) " entity(ies) could not be modified]")
                           "")
                         "."))
          (if createHatches
            (princ (strcat "\n[R2L] Step 3 â€” Hatches created      : "
                           (itoa secHatchesCreated) " section, "
                           (itoa elevHatchesCreated) " elevation SOLID"
                           " of " (itoa (length regionQueue)) " region(s)"
                           (if (> staleDeleted 0)
                             (strcat " (replaced " (itoa staleDeleted) ")")
                             "")
                           " (Mult=" (_R2L:FormatNumCompact scaleMult 2) "x, Color=" colorStr ", Transp=" transpStr
                           (if (> hatchesFallbackSolid 0)
                             (strcat ", " (itoa hatchesFallbackSolid) " fell back to SOLID")
                             "")
                           (if (> hatchesFailed 0)
                             (strcat ", " (itoa hatchesFailed) " failed/skipped")
                             "")
                           ")."))
            (if (> staleDeleted 0)
              (princ (strcat "\n[R2L] Step 3 â€” Hatches OFF          : removed " (itoa staleDeleted) " previous R2L hatch(es)."))
            )
          )
          (if (> existingAnsi31Aligned 0)
            (princ (strcat "\n[R2L] Step 3 â€” Existing ANSI31      : " (itoa existingAnsi31Aligned)
                           " matched hatch(es) auto-aligned (V/H/ANSI37)."))
          )
          (foreach entry layerStatusMap
            (princ (strcat "\n  - " (_R2L:PadRight (nth 0 entry) 24)
                           " [" (_R2L:PadRight (nth 1 entry) 9) "] : "
                           (itoa (nth 2 entry)) " object(s)"))
          )
          (if layerWarnings
            (progn
              (princ "\n[R2L] Layer warnings:")
              (foreach w layerWarnings
                (princ (strcat "\n  ! " (car w) " : " (cdr w)))
              )
            )
          )
          (if hatchWarnings
            (progn
              (princ "\n[R2L] Hatch pattern warnings:")
              (foreach w hatchWarnings
                (princ (strcat "\n  ! " w))
              )
            )
          )
          (if unmatchedCounts
            (progn
              (princ (strcat "\n[R2L] Unmatched RGB color(s) left untouched ("
                             (itoa (length unmatchedCounts)) " unique):"))
              (foreach pair unmatchedCounts
                (princ (strcat "\n  ! RGB " (_R2L:PadRight (_R2L:RgbIntToString (car pair)) 13)
                               " : " (itoa (cdr pair)) " object(s)"))
              )
            )
          )
          (princ "\n================================================================")
        )
      )
    )
  )
  (princ)
)

;; Short alias
(defun c:R2L () (c:RGB2LAYER))

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[13_A2D_RGB_To_Layer.lsp] Auto2DProjector RGB-to-Layer module loaded (RGB2LAYER / R2L / A2D-STAGE-R2L / A2S-R2L).")
)
(princ)
