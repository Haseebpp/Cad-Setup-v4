;;; ============================================================================
;;; 14_A2D_Stage_Settings_MText.lsp - Per-Assembly Editable Drawing Settings Card
;;; ============================================================================
;;; Suite      : Auto2DProjector Modular Drafting Software (Level 6 Extension)
;;; Commands   :
;;;   A2D-STAGE-CFG (Alias: A2S-CFG) - Create or reset a staged assembly's editable
;;;                                    Assembly Drawing Settings MText from A2D_Settings.lsp
;;; Integration:
;;;   A2S (A2D-STAGE) - Always creates (or preserves on re-stage) a beautified,
;;;                     tab-spaced Assembly Drawing Settings MText on A2D-STAGE
;;;                     above the R2L Table card to the right of each 3D preview.
;;;   A2B (A2D-BUILD) - Zero-prompt: reads the Assembly Settings MText as a scoped
;;;                     per-assembly override on top of Config/A2D_Settings.lsp
;;;                     (never mutating the config!), triggers sheet rebuild when
;;;                     sheet/scale settings change, and auto-refreshes card
;;;                     colors & tab alignment in-place when valid.
;;;   A2S-CLEAR       - Cleans up Assembly Settings MTexts along with gizmos & R2L.
;;; ============================================================================

(vl-load-com)

(if (not (boundp '*A2D-STAGE-CFG-STACK*)) (setq *A2D-STAGE-CFG-STACK* nil))

;; Schema loaded from Schemas/A2D_StageCard_Schema.lsp (fallback defined only if absent)
(if (and (not (boundp '*A2D-STAGE-CFG-SCHEMA*))
         (fboundp 'a2d:safe-load-config-lsp)
         (fboundp 'a2d:schema-path))
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_StageCard_Schema.lsp"))
)
(if (not (boundp '*A2D-STAGE-CFG-SCHEMA*))
  (setq *A2D-STAGE-CFG-SCHEMA*
    '(
      (HEADING "2D VIEWS & VISUALS")
      (KEY "SHOW_HIDDEN"      show-hidden            BOOL  nil
           "T | nil  - Project hidden occluded lines (A2D-HIDDEN)")
      (KEY "HIDDEN_TRANSP"    hidden-transparency    INT   (0 90)
           "0..90  - A2D-HIDDEN layer transparency (%)")
      (KEY "ELEV_FILL"        enable-elev-fill       BOOL  nil
           "T | nil  - Generate A2D-ELEVATION solid-color fills")
      (KEY "ELEV_FILL_MODE"   elev-fill-mode         ENUM  ("OCCLUDED" "PAINTER")
           "OCCLUDED | PAINTER  - 2D subtraction vs back-to-front")
      (KEY "ELEV_FILL_TRANSP" elev-fill-transparency INT   (0 90)
           "0..90  - A2D-ELEVATION layer transparency (%)")
      (KEY "COLOR_MODE"       color-mode             ENUM  ("SOLID_COLOR" "BYLAYER")
           "SOLID_COLOR | BYLAYER  - Preserve 3D RGB colors vs ByLayer")

      (HEADING "SHEET, SCALE & 3D PRESENTATION")
      (KEY "PAPER_SIZE"       paper-id               PAPER nil
           "ISO_A1_L | ISO_A2_L | ISO_A3_L | ISO_A0_L | ISO_A3_P | ISO_A4_L | CUSTOM")
      (KEY "SCALE_MODE"       scale-mode             ENUM  ("AUTO" "FIXED")
           "AUTO | FIXED  - Auto-fit engineering scale vs locked scale")
      (KEY "FIXED_SCALE"      fixed-scale            SCALE nil
           "1:1 | 1:2 | 1:5 | 1:10 | 1:20 | 1:25 | 1:50 | 1:100 (when FIXED)")
      (KEY "CREATE_2D_SHEETS" enable-2d-sheets       BOOL  nil
           "T | nil  - Generate <Base>_2D viewport layout(s)")
      (KEY "CREATE_3D_SHEET"  enable-3d-sheet        BOOL  nil
           "T | nil  - Generate <Base>_3D presentation layout")
      (KEY "VS_3D_PRIMARY"    vs-3d-primary          STR   nil
           "Shaded with edges | Conceptual | Realistic | Shaded | X-Ray | Wireframe")
      (KEY "SHEET_2D_SUFFIX"  sheet-2d-suffix        STR   nil
           "Layout suffix for 2D sheets (e.g. _2D)")

      (HEADING "LAYOUT SPACING")
      (KEY "MS_MODEL_GAP"     ms-model-gap-ratio     REAL  (0.2 5.0)
           "0.2..5.0  - Gap ratio between 3D model and 2D views")
      (KEY "PACK_GAP_MM"      pack-gap-mm            REAL  (4.0 40.0)
           "4.0..40.0  - Minimum gap between packed views on sheet (mm)")
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 1. SCHEMA LOOKUP, VALIDATION & MTEXT FORMATTER
;;; --------------------------------------------------------------------------

(defun a2d:cfg-schema-find (keyStr / k found item)
  (setq k (strcase (vl-string-trim " \t" (if keyStr keyStr "")))
        found nil)
  (foreach item *A2D-STAGE-CFG-SCHEMA*
    (if (and (null found) (eq (car item) 'KEY) (= (strcase (nth 1 item)) k))
      (setq found item)
    )
  )
  found
)

;; Validate rawValStr against a schema row -> (list 'OK cfgSym parsedVal) or (list 'INVALID keyStr)
(defun a2d:cfg-validate-value (schemaItem rawValStr / keyStr cfgSym typ lim v u bRes parts a b)
  (setq keyStr (nth 1 schemaItem)
        cfgSym (nth 2 schemaItem)
        typ    (nth 3 schemaItem)
        lim    (nth 4 schemaItem)
        v      (vl-string-trim " \t" (if rawValStr rawValStr "")))
  (cond
    ((eq typ 'BOOL)
     (if (setq bRes (_R2L:ParseBoolStrict v))
       (list 'OK cfgSym (if (cadr bRes) 1 0))
       (list 'INVALID keyStr)
     )
    )
    ((eq typ 'ENUM)
     (setq u (strcase v))
     (if (member u lim)
       (list 'OK cfgSym u)
       (list 'INVALID keyStr)
     )
    )
    ((eq typ 'INT)
     (if (and (setq a (_R2L:ParseIntStrict v))
              (or (null lim) (and (>= a (nth 0 lim)) (<= a (nth 1 lim)))))
       (list 'OK cfgSym a)
       (list 'INVALID keyStr)
     )
    )
    ((eq typ 'REAL)
     (if (and (setq a (_R2L:ParseRealStrict v))
              (or (null lim) (and (>= a (nth 0 lim)) (<= a (nth 1 lim)))))
       (list 'OK cfgSym (float a))
       (list 'INVALID keyStr)
     )
    )
    ((eq typ 'PAPER)
     (setq u (strcase v))
     (if (and (boundp '*A2D-PAPERS*) (assoc u *A2D-PAPERS*))
       (list 'OK cfgSym u)
       (list 'INVALID keyStr)
     )
    )
    ((eq typ 'SCALE)
     (setq parts (a2d:split-delim v ":"))
     (cond
       ((and (= (length parts) 2)
             (setq a (_R2L:ParseRealStrict (nth 0 parts)))
             (setq b (_R2L:ParseRealStrict (nth 1 parts)))
             (> a 0.0) (> b 0.0))
        (list 'OK cfgSym (strcat (vl-string-trim " \t" (nth 0 parts)) ":" (vl-string-trim " \t" (nth 1 parts)))))
       ((and (= (length parts) 1)
             (setq a (_R2L:ParseRealStrict v))
             (> a 0.0))
        (list 'OK cfgSym v))
       (T (list 'INVALID keyStr))
     )
    )
    ((eq typ 'STR)
     (if (> (strlen v) 0)
       (list 'OK cfgSym v)
       (list 'INVALID keyStr)
     )
    )
    (T (list 'INVALID keyStr))
  )
)

;; Format current cfg value into display text + semantic MText color code
(defun a2d:cfg-format-val-and-color (schemaItem cfgAlist /
                                     cfgSym typ val pair disp colCode)
  (setq cfgSym (nth 2 schemaItem)
        typ    (nth 3 schemaItem)
        pair   (assoc cfgSym cfgAlist)
        val    (if pair (cdr pair) (a2d:cfg cfgSym)))
  (cond
    ((eq typ 'BOOL)
     (setq disp    (if (and (numberp val) (/= val 0)) "T" "nil")
           colCode (if (= disp "T")
                     (_R2L:RgbToMTextCode 90 230 140)
                     (_R2L:RgbToMTextCode 255 105 110)))
    )
    ((eq typ 'ENUM)
     (setq disp    (strcase (if val (vl-princ-to-string val) ""))
           colCode (cond
                     ((member disp '("OCCLUDED" "SOLID_COLOR" "AUTO"))
                      (_R2L:RgbToMTextCode 215 165 255))
                     (T (_R2L:RgbToMTextCode 255 190 90))))
    )
    ((eq typ 'PAPER)
     (setq disp    (strcase (if val (vl-princ-to-string val) "ISO_A1_L"))
           colCode (_R2L:RgbToMTextCode 255 215 95))
    )
    ((eq typ 'SCALE)
     (setq disp    (if val (vl-princ-to-string val) "1:10")
           colCode (_R2L:RgbToMTextCode 255 215 95))
    )
    ((eq typ 'INT)
     (setq disp    (itoa (if (numberp val) (fix val) 0))
           colCode (_R2L:RgbToMTextCode 85 235 235))
    )
    ((eq typ 'REAL)
     (setq disp    (_R2L:FormatNumCompact (if (numberp val) (float val) 1.0) 2)
           colCode (_R2L:RgbToMTextCode 175 210 245))
    )
    (T
     (setq disp    (if val (vl-princ-to-string val) "")
           colCode (_R2L:RgbToMTextCode 215 225 240))
    )
  )
  (list disp colCode)
)

;; Compute compact signature of sheet-level settings to trigger needSheetRebuild on edits
(defun a2d:cfg-sheet-signature (cfgAlist / g)
  (defun g (sym def)
    (if (assoc sym cfgAlist) (vl-princ-to-string (cdr (assoc sym cfgAlist))) def)
  )
  (strcat (strcase (g 'paper-id "ISO_A1_L")) "|"
          (strcase (g 'scale-mode "AUTO")) "|"
          (strcase (g 'fixed-scale "1:10")) "|"
          (g 'enable-2d-sheets "0") "|"
          (g 'enable-3d-sheet "0") "|"
          (g 'sheet-2d-suffix "_2D") "|"
          (g 'pack-gap-mm "16.0") "|"
          (g 'ms-model-gap-ratio "1.35"))
)

;; Format the beautified multi-color Assembly Drawing Settings MText card
(defun a2d:cfg-format-mtext (cfgAlist txtH rawNameOrNil stepLinkStrOrNil /
                             tab fontReg fontBold colTitle colHint colLink colRule colSubRule colCat colKey
                             maxKey maxVal maxHint item sKey sHint fv dispStr ruler ruleChars heavyRule thinRule
                             stopStr titleStr lines prevKind _StyleCell)
  (setq tab        (chr 9)
        fontReg    "\\fConsolas|b0|i0|c0|p49;"
        fontBold   "\\fConsolas|b1|i0|c0|p49;"
        ;; Warm Gold / Amber card accent (distinct from the Electric Cyan R2L Table card below!)
        colTitle   (_R2L:RgbToMTextCode 255 205 75)   ;; Warm bright gold
        colHint    (_R2L:RgbToMTextCode 155 170 190)  ;; Soft cool silver
        colLink    (_R2L:RgbToMTextCode 110 235 255)  ;; Crisp cyan STEP live-link info
        colRule    (_R2L:RgbToMTextCode 165 125 55)   ;; Warm bronze-gold divider
        colSubRule (_R2L:RgbToMTextCode 85 95 115)    ;; Slate sub-divider
        colCat     (_R2L:RgbToMTextCode 95 235 195)   ;; Mint-teal section heading
        colKey     (_R2L:RgbToMTextCode 140 210 255)  ;; Crisp sky-blue setting key
        maxKey     18
        maxVal     18
        maxHint    36)

  (defun _StyleCell (boldP colorCode txt)
    (strcat "{" (if boldP fontBold fontReg) colorCode (_R2L:EscapeMTextLiteral txt) "}")
  )

  ;; Measure max key, value & hint widths dynamically for exact Consolas tab stops
  (foreach item *A2D-STAGE-CFG-SCHEMA*
    (if (eq (car item) 'KEY)
      (progn
        (setq sKey    (nth 1 item)
              sHint   (if (nth 5 item) (nth 5 item) "")
              fv      (a2d:cfg-format-val-and-color item cfgAlist)
              dispStr (nth 0 fv))
        (if (> (strlen sKey) maxKey)    (setq maxKey (strlen sKey)))
        (if (> (strlen dispStr) maxVal) (setq maxVal (strlen dispStr)))
        (if (> (strlen sHint) maxHint)  (setq maxHint (strlen sHint)))
      )
    )
  )

  ;; Smart dynamic tab ruler (+6 chars headroom on Key & Value for tight, clean layout)
  (setq ruler     (_R2L:BuildTabRuler (list maxKey maxVal) '(6.0 6.0))
        stopStr   (nth 0 ruler)
        titleStr  (strcat "AUTO2DPROJECTOR  |  ASSEMBLY DRAWING SETTINGS"
                          (if (and rawNameOrNil (= (type rawNameOrNil) 'STR) (> (strlen rawNameOrNil) 0))
                            (strcat "  [ " rawNameOrNil " ]")
                            ""))
        ruleChars (max (fix (+ (* 1.25 (strlen titleStr)) 1))
                       (if (and stepLinkStrOrNil (= (type stepLinkStrOrNil) 'STR))
                         (+ 12 (strlen stepLinkStrOrNil))
                         0)
                       (fix (+ (nth 1 ruler) maxHint 1)))
        *R2L-LastTabBoxChars* ruleChars
        heavyRule (_R2L:RepeatChar "\\U+2501" ruleChars)
        thinRule  (_R2L:RepeatChar "\\U+2500" ruleChars))

  (setq lines
    (list
      (strcat "\\pxqc;" fontReg "{" fontBold "\\H1.25x;" colTitle (_R2L:EscapeMTextLiteral titleStr) "}")
      (strcat "{" fontReg "\\H0.85x;" colHint "Per-assembly A2B overrides (seeded from A2D_Settings.lsp)  |  Double-click to edit  ->  Run A2B}")
    )
  )
  (if (and stepLinkStrOrNil (= (type stepLinkStrOrNil) 'STR) (> (strlen stepLinkStrOrNil) 0))
    (setq lines
      (append lines
        (list (strcat "{" fontBold "\\H0.88x;" colLink
                      (_R2L:EscapeMTextLiteral (strcat "STEP_LINK: " stepLinkStrOrNil))
                      "}"))))
  )
  (setq lines (append lines (list (strcat "\\pxql;" fontReg "{" fontReg colRule heavyRule "}"))))
  (setq lines (reverse lines) prevKind 'HEADER)

  (foreach item *A2D-STAGE-CFG-SCHEMA*
    (if (eq (car item) 'HEADING)
      (progn
        (setq lines
          (cons (strcat (if (eq prevKind 'HEADER) stopStr "")
                        (_R2L:FormatSectionRule (nth 1 item) ruleChars fontReg fontBold colSubRule colCat))
                lines)
              prevKind 'HEADING)
      )
      (progn
        (setq sKey (nth 1 item)
              fv   (a2d:cfg-format-val-and-color item cfgAlist))
        (setq lines
          (cons (strcat (_StyleCell T colKey sKey) tab
                        (_StyleCell T (nth 1 fv) (nth 0 fv)) tab
                        (_StyleCell nil colHint (nth 5 item)))
                lines)
              prevKind 'ROW)
      )
    )
  )

  (setq lines (cons (strcat "{" fontReg colRule heavyRule "}") lines))
  (_R2L:JoinStrings "\\P" (reverse lines))
)

;;; --------------------------------------------------------------------------
;;; 2. COLLECT, SPAWN, STACK-OFFSET & READ ASSEMBLY SETTINGS MTEXTS
;;; --------------------------------------------------------------------------

(defun a2d:cfg-collect-mtexts (ownerFilterOrNil / stageLay ss i ent vlaObj meta h res)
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
                     (= (strcase (vl-princ-to-string (cdr (assoc 'kind meta)))) "CFG")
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

(defun a2d:cfg-find-owner-mtext (ownerHandle)
  (car (a2d:cfg-collect-mtexts ownerHandle))
)

(defun a2d:cfg-clear-owner-mtexts (ownerHandleOrNil / items it cnt obj)
  (setq items (a2d:cfg-collect-mtexts ownerHandleOrNil)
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

;; Compute stacked insertion point for the R2L Table card directly below an assembly's CFG card!
(defun a2d:cfg-next-stack-point (ownerHandle minP maxP /
                                 cfgRec cfgObj insPt txtH bb botY
                                 stageBB stageMinP stageMaxP stageW stageH gapX gapY)
  (setq stageBB   (if (fboundp 'stage:get-stage-bbox)
                    (stage:get-stage-bbox ownerHandle minP maxP)
                    (list minP maxP))
        stageMinP (car stageBB)
        stageMaxP (cadr stageBB)
        stageW    (max 10.0 (- (car stageMaxP)  (car stageMinP)))
        stageH    (max 10.0 (- (cadr stageMaxP) (cadr stageMinP)))
        gapX      (max 2.0 (* 0.08 (min stageW stageH)))
        gapY      (max 1.0 (* 0.04 stageH))
        cfgRec    (a2d:cfg-find-owner-mtext ownerHandle))
  (if cfgRec
    (progn
      (setq cfgObj (cdr (assoc 'obj cfgRec))
            insPt  (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list cfgObj)))
            txtH   (vl-catch-all-apply 'vla-get-Height (list cfgObj))
            bb     (if (fboundp 'geom:get-bbox) (geom:get-bbox cfgObj) nil))
      (if (or (vl-catch-all-error-p txtH) (not (numberp txtH)) (<= txtH 0.0))
        (setq txtH (max 0.25 (/ (* 0.46 stageH) 36.0)))
      )
      (if (null insPt)
        (setq insPt (list (+ (car stageMaxP) gapX) (cadr stageMaxP) (caddr stageMinP)))
      )
      ;; Use real MText bounding box bottom if available, else estimate 46% share of stageH
      (setq botY (if (and bb (listp (car bb)))
                   (cadr (car bb))
                   (- (cadr insPt) (* 0.46 stageH))))
      (list (car insPt) (- botY gapY) (caddr insPt))
    )
    (list (+ (car stageMaxP) gapX)
          (cadr stageMaxP)
          (caddr stageMinP))
  )
)

;; Spawn (or replace) the editable Assembly Drawing Settings MText card on A2D-STAGE
;; Shares the stage Y-span cleanly: CFG takes top 46% (leaving 4% gap + 50% bottom share for R2L)
;; so both stacked MText cards stay strictly alongside the stage's side!
(defun a2d:cfg-spawn-mtext (doc mspace ownerHandle rawName membersCsv minP maxP center3d
                            cfgAlist insPtOverrideOrNil txtHOverrideOrNil /
                            stageBB stageMinP stageMaxP stageW stageH cfgTargetH gapX insPt txtH
                            stageLay stepLinkStr bodyStr mtObj bb curMtH meta sheetSig)
  (setq stageBB    (if (fboundp 'stage:get-stage-bbox)
                     (stage:get-stage-bbox ownerHandle minP maxP)
                     (list minP maxP))
        stageMinP  (car stageBB)
        stageMaxP  (cadr stageBB)
        stageW     (max 10.0 (- (car stageMaxP)  (car stageMinP)))
        stageH     (max 10.0 (- (cadr stageMaxP) (cadr stageMinP)))
        cfgTargetH (* 0.46 stageH)
        gapX       (max 2.0 (* 0.08 (min stageW stageH)))
        txtH       (if (and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0))
                     (float txtHOverrideOrNil)
                     (max 0.25 (/ cfgTargetH 36.0)))
        insPt      (if insPtOverrideOrNil
                     insPtOverrideOrNil
                     (list (+ (car stageMaxP) gapX)
                           (cadr stageMaxP)
                           (caddr stageMinP)))
        stageLay    (a2d:r2l-stage-layer-name)
        sheetSig    (a2d:cfg-sheet-signature cfgAlist)
        stepLinkStr (if (fboundp 'stage:step-link-label) (stage:step-link-label ownerHandle) nil)
        bodyStr     (a2d:cfg-format-mtext cfgAlist txtH rawName stepLinkStr))

  (a2d:cfg-clear-owner-mtexts ownerHandle)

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
  (_R2L:SetEntityColorRgb mtObj (+ (* 245 65536) (* 230 256) 200))
  (_R2L:ApplyMTextBackgroundMask mtObj)

  ;; 1-pass exact Y-height calibration against CFG's 46% share of stageH (when auto-sized)
  (if (not (and (numberp txtHOverrideOrNil) (> txtHOverrideOrNil 0.0)))
    (progn
      (setq bb (if (fboundp 'geom:get-bbox) (geom:get-bbox mtObj) nil))
      (if (and bb (listp (car bb)) (listp (cadr bb)))
        (progn
          (setq curMtH (- (float (cadr (cadr bb))) (float (cadr (car bb)))))
          (if (and (> curMtH 1e-4) (> (abs (- curMtH cfgTargetH)) (* 0.01 cfgTargetH)))
            (progn
              (setq txtH    (max 0.25 (* txtH (/ cfgTargetH curMtH)))
                    bodyStr (a2d:cfg-format-mtext cfgAlist txtH rawName stepLinkStr))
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
                   (cons 'kind          "CFG")
                   (cons 'code          "CFG")
                   (cons 'view-key      "CFG")
                   (cons 'parent-handle sheetSig) ;; stores last applied sheet-config signature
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

;; Parse an Assembly Drawing Settings MText -> (list overridesAlist invalidCount invalidKeys)
(defun a2d:cfg-read-mtext (mtObj / plain lines ln trimmed stripped rawParts toks p tr
                                   keyTok valTok schemaItem vRes overrides invalidCount invalidKeys)
  (setq plain        (_R2L:StripMTextFormatting (a2d:r2l-read-mtext-raw mtObj))
        lines        (_R2L:SplitLines plain)
        overrides    nil
        invalidCount 0
        invalidKeys  nil)
  (foreach ln lines
    (setq trimmed (vl-string-trim " \t" ln))
    (if (and (> (strlen trimmed) 0)
             (/= (substr trimmed 1 1) ";")
             (vl-string-search (chr 9) trimmed))
      (progn
        (setq stripped (_R2L:StripLineComment trimmed)
              rawParts (_R2L:SplitByTab stripped)
              toks     nil)
        (foreach p rawParts
          (setq tr (vl-string-trim " \t" p))
          (if (> (strlen tr) 0) (setq toks (cons tr toks)))
        )
        (setq toks (reverse toks))
        (if (>= (length toks) 2)
          (progn
            (setq keyTok     (strcase (nth 0 toks))
                  valTok     (nth 1 toks)
                  schemaItem (a2d:cfg-schema-find keyTok))
            (if schemaItem
              (progn
                (setq vRes (a2d:cfg-validate-value schemaItem valTok))
                (if (eq (car vRes) 'OK)
                  (setq overrides (cons (cons (nth 1 vRes) (nth 2 vRes)) overrides))
                  (setq invalidCount (1+ invalidCount)
                        invalidKeys  (cons keyTok invalidKeys))
                )
              )
              ;; Unknown UPPER_SNAKE key -> forward-compat ignore; other junk -> invalid
              (if (not (_R2L:IsUpperKeyTokenP keyTok))
                (setq invalidCount (1+ invalidCount)
                      invalidKeys  (cons keyTok invalidKeys))
              )
            )
          )
        )
      )
    )
  )
  (list (reverse overrides) invalidCount (reverse invalidKeys))
)

;;; --------------------------------------------------------------------------
;;; 3. SCOPED PER-ASSEMBLY OVERRIDE ENGINE FOR A2B
;;; --------------------------------------------------------------------------

;; Push *A2D-CFG*, overlay assembly's CFG MText settings, sync paper & layer transparencies,
;; auto-rebeautify MText if valid (0 invalid lines), and return (list appliedP sheetChangedP).
(defun a2d:cfg-apply-scoped (doc ownerHandle /
                             cfgRec mtObj meta rawName prevSheetSig parsed overrides
                             invalidCount invalidKeys curSheetSig sheetChangedP
                             curH newBody hidLay hidTr elevLay elevTr)
  (setq *A2D-STAGE-CFG-STACK* (cons *A2D-CFG* *A2D-STAGE-CFG-STACK*)
        cfgRec                (a2d:cfg-find-owner-mtext ownerHandle)
        sheetChangedP         nil)
  (if (null cfgRec)
    (list nil nil)
    (progn
      (setq mtObj        (cdr (assoc 'obj cfgRec))
            meta         (cdr (assoc 'meta cfgRec))
            rawName      (if meta (cdr (assoc 'raw-name meta)) "")
            prevSheetSig (if meta (cdr (assoc 'parent-handle meta)) "")
            parsed       (a2d:cfg-read-mtext mtObj)
            overrides    (nth 0 parsed)
            invalidCount (nth 1 parsed)
            invalidKeys  (nth 2 parsed))
      (if overrides
        (progn
          (setq *A2D-CFG* (a2d:merge-cfg-alist *A2D-CFG* overrides))
          (a2d:apply-paper (a2d:cfg 'paper-id))
          ;; Sync A2D-HIDDEN layer transparency live if overridden
          (if (assoc 'hidden-transparency overrides)
            (progn
              (setq hidLay (a2d:layer-name "HIDDEN")
                    hidTr  (a2d:cfg 'hidden-transparency))
              (if (and hidLay (tblsearch "LAYER" hidLay) (numberp hidTr))
                (progn
                  (_R2L:SetLayerTransparencySafe hidLay hidTr)
                  (if (> hidTr 0)
                    (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
                  )
                )
              )
            )
          )
          ;; Sync A2D-ELEVATION layer transparency live if overridden
          (if (assoc 'elev-fill-transparency overrides)
            (progn
              (setq elevLay (a2d:layer-name "ELEVATION")
                    elevTr  (a2d:cfg 'elev-fill-transparency))
              (if (and elevLay (tblsearch "LAYER" elevLay) (numberp elevTr))
                (progn
                  (_R2L:SetLayerTransparencySafe elevLay elevTr)
                  (if (> elevTr 0)
                    (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
                  )
                )
              )
            )
          )
        )
      )
      (setq curSheetSig   (a2d:cfg-sheet-signature *A2D-CFG*)
            sheetChangedP (and prevSheetSig (/= prevSheetSig "") (/= prevSheetSig curSheetSig)))
      ;; Auto-rebeautify CFG MText in-place when parsed cleanly (0 invalid lines)
      (if (= invalidCount 0)
        (progn
          (setq curH (vl-catch-all-apply 'vla-get-Height (list mtObj)))
          (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0))
            (setq curH 15.0)
          )
          (setq newBody (a2d:cfg-format-mtext *A2D-CFG* curH rawName
                          (if (fboundp 'stage:step-link-label) (stage:step-link-label ownerHandle) nil)))
          (vl-catch-all-apply 'vla-put-TextString (list mtObj newBody))
          (_R2L:FitMTextTabBoxWidth mtObj curH)
          (_R2L:ApplyMTextBackgroundMask mtObj)
          (if (and meta (fboundp 'stage:set-meta) (fboundp 'stage:meta-set))
            (stage:set-meta mtObj (stage:meta-set meta 'parent-handle curSheetSig))
          )
        )
        (princ (strcat "\n  [A2D-STAGE-CFG WARN] " (itoa invalidCount)
                       " invalid setting(s) in Assembly Settings MText ("
                       (_R2L:JoinStrings ", " invalidKeys)
                       ") — left unformatted so edits stay intact."))
      )
      (list T sheetChangedP)
    )
  )
)

;; Restore *A2D-CFG* after building a single assembly (guaranteed safe even if stack is empty)
(defun a2d:cfg-restore-scoped ()
  (if *A2D-STAGE-CFG-STACK*
    (progn
      (setq *A2D-CFG*             (car *A2D-STAGE-CFG-STACK*)
            *A2D-STAGE-CFG-STACK* (cdr *A2D-STAGE-CFG-STACK*))
      (a2d:apply-paper (a2d:cfg 'paper-id))
    )
  )
)

;; Refresh CFG MText header (rawName + read-only STEP_LINK info line) in-place without
;; losing any user-edited settings, position, or text height.
(defun a2d:cfg-refresh-step-link (ownerHandle newRawNameOrNil /
                                  cfgRec mtObj meta curRaw parsed overrides invalidCount
                                  mergedCfg curH stepLinkStr newBody)
  (setq cfgRec (a2d:cfg-find-owner-mtext ownerHandle))
  (if cfgRec
    (progn
      (setq mtObj  (cdr (assoc 'obj cfgRec))
            meta   (cdr (assoc 'meta cfgRec))
            curRaw (if (and newRawNameOrNil (= (type newRawNameOrNil) 'STR) (> (strlen newRawNameOrNil) 0))
                     newRawNameOrNil
                     (if meta (cdr (assoc 'raw-name meta)) "")))
      (if (and meta newRawNameOrNil (fboundp 'stage:set-meta) (fboundp 'stage:meta-set))
        (stage:set-meta mtObj (stage:meta-set meta 'raw-name curRaw))
      )
      (setq parsed       (a2d:cfg-read-mtext mtObj)
            overrides    (nth 0 parsed)
            invalidCount (nth 1 parsed))
      (if (= invalidCount 0)
        (progn
          (setq mergedCfg   (if overrides (a2d:merge-cfg-alist *A2D-CFG* overrides) *A2D-CFG*)
                curH        (vl-catch-all-apply 'vla-get-Height (list mtObj))
                stepLinkStr (if (fboundp 'stage:step-link-label) (stage:step-link-label ownerHandle) nil))
          (if (or (vl-catch-all-error-p curH) (not (numberp curH)) (<= curH 0.0))
            (setq curH 15.0)
          )
          (setq newBody (a2d:cfg-format-mtext mergedCfg curH curRaw stepLinkStr))
          (vl-catch-all-apply 'vla-put-TextString (list mtObj newBody))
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

;;; --------------------------------------------------------------------------
;;; 4. HELPER COMMAND: A2D-STAGE-CFG (ALIAS: A2S-CFG)
;;;    Create or reset a staged assembly's Assembly Drawing Settings MText.
;;; --------------------------------------------------------------------------

(defun c:A2D-STAGE-CFG ( / *error* doc mspace oldCmd oldOs oldLay autoActive
                     allGizmos ownerMap g meta own
                     selOwner selMeta rawName membersCsv es vlaObj
                     existRec existPos existH ents asmBB minP maxP center3d)
  (setq doc        (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace     (vla-get-ModelSpace doc)
        oldCmd     (getvar "CMDECHO")
        oldOs      (getvar "OSMODE")
        oldLay     (getvar "CLAYER")
        autoActive nil)

  (defun *error* (msg)
    (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
    (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
    (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
    (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
    (if (fboundp 'a2d:undo-reset) (a2d:undo-reset doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-STAGE-CFG Error]: " msg))
    )
    (princ)
  )

  (if (not (fboundp 'stage:collect-gizmos))
    (princ "\n[A2D-STAGE-CFG] Auto2DProjector Stage Engine (12_A2D_Stage_Engine.lsp) is not loaded.")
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
         (princ "\n[A2D-STAGE-CFG] No staged assemblies found. Run A2D-STAGE (A2S) first."))
        (T
         (if (= (length ownerMap) 1)
           (setq selOwner (car (car ownerMap))
                 selMeta  (cdr (car ownerMap)))
           (progn
             (setq es (entsel "\n[A2D-STAGE-CFG] Select any staging gizmo or MText card of the target assembly: "))
             (if (and es
                      (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list (car es))))
                      (setq meta   (stage:read-meta vlaObj)))
               (setq selOwner (cdr (assoc 'owner meta))
                     selMeta  meta)
               (princ "\n[A2D-STAGE-CFG] Cancelled or invalid staging object.")
             )
           )
         )
         (if selOwner
           (progn
             (a2d:begin-auto-cfg)
             (setq autoActive T
                   rawName    (cdr (assoc 'raw-name selMeta))
                   membersCsv (cdr (assoc 'members-csv selMeta))
                   existRec   (a2d:cfg-find-owner-mtext selOwner)
                   existPos   (if existRec
                                (util:variant-safearray->list
                                  (vl-catch-all-apply 'vla-get-InsertionPoint (list (cdr (assoc 'obj existRec)))))
                                nil)
                   existH     (if existRec
                                (vl-catch-all-apply 'vla-get-Height (list (cdr (assoc 'obj existRec))))
                                nil)
                   ents       (stage:resolve-assembly-ents selOwner membersCsv)
                   asmBB      (geom:group-bbox ents))
             (if (vl-catch-all-error-p existH) (setq existH nil))
             (if (null asmBB)
               (princ "\n[A2D-STAGE-CFG] Could not resolve source 3D assembly bounds.")
               (progn
                 (setq minP     (car asmBB)
                       maxP     (cadr asmBB)
                       center3d (v* (v+ minP maxP) 0.5))
                 (if (fboundp 'a2d:undo-start) (a2d:undo-start doc))
                 (setvar "CMDECHO" 0)
                 (setvar "OSMODE"  0)
                 (setvar "CTAB"    "Model")
                 (if (fboundp 'draft:ensure-layers) (draft:ensure-layers doc))
                 (a2d:cfg-spawn-mtext doc mspace selOwner rawName membersCsv
                   minP maxP center3d *A2D-CFG* nil nil)
                 (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd))
                 (vl-catch-all-apply 'setvar (list "OSMODE"  oldOs))
                 (vl-catch-all-apply 'setvar (list "CLAYER"  oldLay))
                 (if (fboundp 'a2d:undo-end) (a2d:undo-end doc))
                 (princ (strcat "\n[A2D-STAGE-CFG OK] "
                                (if existRec "Reset" "Placed")
                                " editable Assembly Drawing Settings MText from Config/A2D_Settings.csv for ["
                                rawName "]. Edit & run A2B."))
               )
             )
             (if autoActive (progn (setq autoActive nil) (a2d:end-auto-cfg)))
           )
         )
        )
      )
    )
  )
  (princ)
)
(defun c:A2S-CFG () (c:A2D-STAGE-CFG))

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_A2D_Stage_Settings_MText.lsp] Assembly Drawing Settings MText module loaded (A2D-STAGE-CFG / A2S-CFG).")
)
(princ)
