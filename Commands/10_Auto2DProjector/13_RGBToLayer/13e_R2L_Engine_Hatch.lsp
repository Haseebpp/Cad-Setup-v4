;;; ============================================================================
;;; 13e_R2L_Engine_Hatch.lsp - Layer Sync, Entity Relayering & Hatch Engine
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Requires : 13a..13d
;;; ============================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 4. STEP 1 â€” UPFRONT LAYER CREATION & OVERWRITE ENGINE
;;; --------------------------------------------------------------------------

(defun _R2L:LoadLinetype (doc ltName / lts primary fallback)
  (cond
    ((or (null ltName) (/= (type ltName) 'STR) (= (strlen ltName) 0))
     nil)
    ((= (strcase ltName) "CONTINUOUS")
     T)
    ((tblsearch "LTYPE" ltName)
     T)
    ((and doc (setq lts (vl-catch-all-apply 'vla-get-Linetypes (list doc)))
          (not (vl-catch-all-error-p lts)))
     (setq primary  (if (= (getvar "MEASUREMENT") 1) "acadiso.lin" "acad.lin")
           fallback (if (= (getvar "MEASUREMENT") 1) "acad.lin" "acadiso.lin"))
     (vl-catch-all-apply 'vla-Load (list lts ltName primary))
     (if (not (tblsearch "LTYPE" ltName))
       (vl-catch-all-apply 'vla-Load (list lts ltName fallback))
     )
     (not (null (tblsearch "LTYPE" ltName)))
    )
    (T nil)
  )
)

(defun _R2L:LayerHasTransparencyXdata (layName / layEname ed xd)
  (if (and layName
           (setq layEname (tblobjname "LAYER" layName))
           (setq ed (entget layEname '("AcCmTransparency")))
           (setq xd (assoc -3 ed)))
    T
    nil
  )
)

(defun _R2L:SetLayerTransparencySafe (lName lTrans / strTr)
  (setq strTr (itoa (min 90 (max 0 (fix lTrans)))))
  (vl-catch-all-apply
    '(lambda ()
       (if (fboundp 'command-s)
         (command-s "._-LAYER" "_TR" strTr lName "")
         (command   "._-LAYER" "_TR" strTr lName "")
       )
     )
  )
)

(defun _R2L:EnsureAndSyncLayer (doc rowSpec overwriteP / existed lName lAci lType lWt lPlot lTrans lDesc
                                                         layers layObj tcObj ltReady warns res)
  (setq lName   (nth 0 rowSpec)
        lAci    (nth 1 rowSpec)
        lType   (nth 4 rowSpec)
        lWt     (nth 5 rowSpec)
        lPlot   (nth 6 rowSpec)
        lTrans  (nth 10 rowSpec)
        lDesc   (nth 12 rowSpec)
        existed (not (null (tblsearch "LAYER" lName)))
        warns   nil)

  (cond
    ((not (and doc lName (snvalid lName)))
     (list "FAILED" "Invalid layer name or inactive document"))
    ((and existed (not overwriteP))
     (list "KEPT" nil))
    (T
     (progn
      (setq ltReady (_R2L:LoadLinetype doc lType))
      (if (and (not ltReady) (/= (strcase lType) "CONTINUOUS"))
        (setq warns (cons (strcat "linetype '" lType "' not found") warns))
      )
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (or (vl-catch-all-error-p layers) (null layers))
        (list "FAILED" "Unable to access Layers collection")
        (progn
          (setq layObj (vl-catch-all-apply 'vla-Add (list layers lName)))
          (if (or (vl-catch-all-error-p layObj) (null layObj))
            (list "FAILED" (if (vl-catch-all-error-p layObj)
                             (vl-catch-all-error-message layObj)
                             "vla-Add failed"))
            (progn
              (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))

              (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
              (if (and tcObj (not (vl-catch-all-error-p tcObj)))
                (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 195)))
                        (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tcObj lAci)))
                        (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list layObj tcObj))))
                  (vl-catch-all-apply 'vla-put-Color (list layObj lAci))
                )
                (vl-catch-all-apply 'vla-put-Color (list layObj lAci))
              )

              (if (and ltReady lType (tblsearch "LTYPE" lType))
                (vl-catch-all-apply 'vla-put-Linetype (list layObj lType))
              )
              (if (numberp lWt)
                (vl-catch-all-apply 'vla-put-Lineweight (list layObj (fix lWt)))
              )
              (vl-catch-all-apply 'vla-put-Plottable (list layObj (if lPlot :vlax-true :vlax-false)))
              (if (= (type lDesc) 'STR)
                (vl-catch-all-apply 'vla-put-Description (list layObj lDesc))
              )
              (if (or (> lTrans 0) (_R2L:LayerHasTransparencyXdata lName))
                (progn
                  (setq res (_R2L:SetLayerTransparencySafe lName lTrans))
                  (if (vl-catch-all-error-p res)
                    (setq warns (cons "transparency update skipped" warns))
                  )
                )
              )

              (list (if existed "OVERWROTE" "NEW")
                    (if warns (car (reverse warns)) nil))
            )
          )
        )
      )
     )
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 5. LAYER LOCK STATE HELPERS
;;; --------------------------------------------------------------------------

(defun _R2L:UnlockAllLayers (doc / layers locked layObj)
  (setq locked nil)
  (if doc
    (progn
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (and layers (not (vl-catch-all-error-p layers)))
        (progn
          (vlax-for layObj layers
            (if (= (vla-get-Lock layObj) :vlax-true)
              (progn
                (setq locked (cons (vla-get-Name layObj) locked))
                (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
              )
            )
          )
          (setq *R2L-LayersAllUnlocked* T)
        )
      )
    )
  )
  locked
)

;; Fast O(1) short-circuit when batch UnlockAllLayers is active; otherwise checks DXF 70 lock bit
;; BEFORE invoking COM vla-get-Layers / vla-Item so unlocked layers incur zero COM overhead.
;; Returns T if this call actually unlocked a previously locked layer, nil otherwise.
(defun _R2L:EnsureLayerUnlocked (doc layName / layRec flags layers layObj putRes unlockedP)
  (setq unlockedP nil)
  (if (and (not *R2L-LayersAllUnlocked*)
           doc layName (= (type layName) 'STR)
           (setq layRec (tblsearch "LAYER" layName)))
    (progn
      (setq flags (cdr (assoc 70 layRec)))
      (if (and (numberp flags) (/= (logand flags 4) 0))
        (progn
          (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
          (if (and layers (not (vl-catch-all-error-p layers)))
            (progn
              (setq layObj (vl-catch-all-apply 'vla-Item (list layers layName)))
              (if (and layObj (not (vl-catch-all-error-p layObj))
                       (= (vla-get-Lock layObj) :vlax-true))
                (progn
                  (setq putRes (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false)))
                  (if (not (vl-catch-all-error-p putRes))
                    (setq unlockedP T)
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  unlockedP
)

(defun _R2L:SetLayersLocked (doc layerNames / layers layObj)
  (setq *R2L-LayersAllUnlocked* nil
        *R2L-XDataAppsReady*    nil)
  (if (and doc layerNames)
    (progn
      (setq layers (vl-catch-all-apply 'vla-get-Layers (list doc)))
      (if (and layers (not (vl-catch-all-error-p layers)))
        (foreach lName layerNames
          (if (and lName (= (type lName) 'STR) (tblsearch "LAYER" lName))
            (progn
              (setq layObj (vl-catch-all-apply 'vla-Item (list layers lName)))
              (if (and layObj (not (vl-catch-all-error-p layObj)))
                (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
              )
            )
          )
        )
      )
    )
  )
)

;;; --------------------------------------------------------------------------
;;; 6. STEP 2 & STEP 3 â€” ENTITY RELAYERING, REVERT & CRASH-PROOF HATCH ENGINE
;;; --------------------------------------------------------------------------

(defun _R2L:GetEntityRgbInt (ent / ed c420)
  (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)) (setq c420 (assoc 420 ed)))
    (logand (cdr c420) 16777215)
    nil
  )
)

;; _R2L:SetEntityTransparencyValue - Pure ActiveX transparency setter ("ByBlock", "ByLayer", or "0".."90")
(defun _R2L:SetEntityTransparencyValue (obj strVal / normStr res)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT) (= (type strVal) 'STR))
    (progn
      (setq normStr (cond
                      ((= (strcase strVal) "BYLAYER") "ByLayer")
                      ((= (strcase strVal) "BYBLOCK") "ByBlock")
                      (T strVal)))
      (setq res (vl-catch-all-apply 'vlax-put-property (list obj 'EntityTransparency normStr)))
      (if (vl-catch-all-error-p res)
        (vl-catch-all-apply 'vlax-put-property (list obj 'Transparency normStr))
      )
    )
  )
)

;; _R2L:SetEntityInheritProps - Pure ActiveX setter for Linetype, Lineweight & Transparency
;;   propsMode: "BYBLOCK" (default) or "BYLAYER"
(defun _R2L:SetEntityInheritProps (obj propsMode / isByLayer ltVal lwVal trVal)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq isByLayer (= (strcase (if propsMode propsMode "BYBLOCK")) "BYLAYER")
            ltVal     (if isByLayer "ByLayer" "ByBlock")
            lwVal     (if isByLayer -1 -2)
            trVal     (if isByLayer "ByLayer" "ByBlock"))
      (if (vlax-property-available-p obj 'Linetype)
        (vl-catch-all-apply 'vla-put-Linetype (list obj ltVal))
      )
      (if (vlax-property-available-p obj 'Lineweight)
        (vl-catch-all-apply 'vla-put-Lineweight (list obj lwVal))
      )
      (_R2L:SetEntityTransparencyValue obj trVal)
    )
  )
)

;; _R2L:SetEntityColorByLayer - Pure ActiveX Color = ByLayer (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorByLayer (obj / tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 192))) ;; acColorMethodByLayer = 192
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj 256))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj 256))
      )
    )
  )
)

;; _R2L:SetEntityColorByBlock - Pure ActiveX Color = ByBlock (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorByBlock (obj / tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 193))) ;; acColorMethodByBlock = 193
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj 0))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj 0))
      )
    )
  )
)

;; _R2L:SetEntityColorAci - Pure ActiveX Color = ACI integer (ZERO entmod on HATCH)
(defun _R2L:SetEntityColorAci (obj aciCol / tcObj)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
    (progn
      (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 195)))
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tcObj aciCol)))
                (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list obj tcObj))))
          (vl-catch-all-apply 'vla-put-Color (list obj aciCol))
        )
        (vl-catch-all-apply 'vla-put-Color (list obj aciCol))
      )
    )
  )
)

;; _R2L:SetEntityColorRgb - Pure ActiveX Color = 24-bit RGB TrueColor (ZERO entmod on HATCH)
;; Returns T on success, nil on failure.
(defun _R2L:SetEntityColorRgb (obj rgbInt / comps tcObj r1 r2 r3 ok)
  (setq ok nil)
  (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT) (numberp rgbInt))
    (progn
      (setq comps (_R2L:RgbIntToComponents rgbInt)
            tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
      (if (and tcObj (not (vl-catch-all-error-p tcObj)))
        (progn
          (setq r1 (vl-catch-all-apply 'vla-put-ColorMethod (list tcObj 194)) ;; acColorMethodByRGB = 194
                r2 (vl-catch-all-apply 'vla-SetRGB (list tcObj (nth 0 comps) (nth 1 comps) (nth 2 comps)))
                r3 (vl-catch-all-apply 'vla-put-TrueColor (list obj tcObj)))
          (vl-catch-all-apply 'vlax-release-object (list tcObj))
          (if (and (not (vl-catch-all-error-p r1))
                   (not (vl-catch-all-error-p r2))
                   (not (vl-catch-all-error-p r3)))
            (setq ok T)
          )
        )
      )
    )
  )
  ok
)

;; _R2L:ApplyHatchColorSpec - Applies parsed HATCH_COLOR spec via Pure ActiveX (ZERO entmod on HATCH)
(defun _R2L:ApplyHatchColorSpec (hObj colorSpec / kind)
  (if (and hObj colorSpec)
    (progn
      (setq kind (nth 0 colorSpec))
      (cond
        ((eq kind 'BYLAYER) (_R2L:SetEntityColorByLayer hObj))
        ((eq kind 'BYBLOCK) (_R2L:SetEntityColorByBlock hObj))
        ((eq kind 'ACI)     (_R2L:SetEntityColorAci     hObj (nth 1 colorSpec)))
        ((eq kind 'RGB)     (_R2L:SetEntityColorRgb     hObj (nth 1 colorSpec)))
        (T                  (_R2L:SetEntityColorAci     hObj 8))
      )
    )
  )
)

;; _R2L:AssignLayerAndColorByLayer - Assigns targetLay, sets Color to ByLayer,
;; and sets Linetype, Lineweight, and Transparency to propsMode ("BYBLOCK" or "BYLAYER").
;; Never calls entmod on HATCH entities (prevents AcDbHatch DXF corruption/crashes).
(defun _R2L:AssignLayerAndColorByLayer (doc ent targetLay propsMode /
                                        ed isHatch isByLayer curLay obj cleaned modRes needFix)
  (if (and ent (= (type ent) 'ENAME) targetLay (tblsearch "LAYER" targetLay) (setq ed (entget ent)))
    (progn
      (setq isHatch   (= (cdr (assoc 0 ed)) "HATCH")
            isByLayer (= (strcase (if propsMode propsMode "BYBLOCK")) "BYLAYER")
            curLay    (cdr (assoc 8 ed))
            needFix   nil)
      (if (not *R2L-LayersAllUnlocked*)
        (progn
          (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
          (_R2L:EnsureLayerUnlocked doc targetLay)
        )
      )

      ;; Method 1: ActiveX Layer + Color = ByLayer + Linetype/Lineweight/Transparency = propsMode
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj targetLay))
          (_R2L:SetEntityColorByLayer obj)
          (_R2L:SetEntityInheritProps obj (if isByLayer "BYLAYER" "BYBLOCK"))
        )
      )

      ;; Method 2: Defensive DXF verification & fallback for NON-HATCH entities ONLY
      (if (not isHatch)
        (progn
          (setq ed (entget ent))
          (if ed
            (progn
              (setq needFix
                (or (/= (strcase (cdr (assoc 8 ed))) (strcase targetLay))
                    (assoc 420 ed)
                    (assoc 430 ed)
                    (and (assoc 62 ed) (/= (cdr (assoc 62 ed)) 256))
                    (if isByLayer
                      (or (and (assoc 6 ed) (/= (strcase (cdr (assoc 6 ed))) "BYLAYER"))
                          (and (assoc 370 ed) (/= (cdr (assoc 370 ed)) -1))
                          (assoc 440 ed))
                      (or (not (and (assoc 6 ed) (= (strcase (cdr (assoc 6 ed))) "BYBLOCK")))
                          (not (and (assoc 370 ed) (= (cdr (assoc 370 ed)) -2)))
                          (not (and (assoc 440 ed) (= (cdr (assoc 440 ed)) 16777216)))))))
              (if needFix
                (progn
                  (setq cleaned
                    (vl-remove-if '(lambda (pair) (member (car pair) '(6 62 370 420 430 440))) ed))
                  (setq cleaned (subst (cons 8 targetLay) (assoc 8 cleaned) cleaned))
                  (if (not isByLayer)
                    (setq cleaned (append cleaned (list '(6 . "ByBlock") '(370 . -2) '(440 . 16777216))))
                  )
                  (setq modRes (vl-catch-all-apply 'entmod (list cleaned)))
                  (if (not (vl-catch-all-error-p modRes))
                    (vl-catch-all-apply 'entupd (list ent))
                  )
                )
              )
            )
          )
        )
      )

      ;; Final verification (skip redundant 3rd entget when non-hatch Method 1 already verified clean!)
      (if (and (not isHatch) (not needFix) ed)
        T
        (progn
          (setq ed (entget ent))
          (if (and ed
                   (= (strcase (cdr (assoc 8 ed))) (strcase targetLay))
                   (not (assoc 420 ed))
                   (not (assoc 430 ed))
                   (or (not (assoc 62 ed)) (= (cdr (assoc 62 ed)) 256)))
            T
            nil
          )
        )
      )
    )
    nil
  )
)

;; _R2L:RevertEntityToOrigRgb - Restores an entity whose RGB row was removed from the MText
;; back to Layer "0" + its original 24-bit RGB TrueColor + ByLayer props.
;; Pure ActiveX ONLY (zero entmod on AcDbHatch).
(defun _R2L:RevertEntityToOrigRgb (doc ent origRgbInt / ed curLay obj)
  (if (and ent (= (type ent) 'ENAME) (numberp origRgbInt) (setq ed (entget ent)))
    (progn
      (setq curLay (cdr (assoc 8 ed)))
      (if curLay (_R2L:EnsureLayerUnlocked doc curLay))
      (_R2L:EnsureLayerUnlocked doc "0")

      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)) (vlax-write-enabled-p obj))
        (progn
          (vl-catch-all-apply 'vla-put-Layer (list obj "0"))
          (_R2L:SetEntityInheritProps obj "BYLAYER")
          (_R2L:SetEntityColorRgb obj origRgbInt)
          T
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:DetectRegionRole - Determines whether an AcDbRegion belongs to a Section cut
;; ("SECTION") or an Elevation fill ("ELEVATION"), or returns nil for non-hatchable block regions.
;; Priority:
;;   1) Cached XData (*R2L-XD-REG-ROLE*) for idempotent repeat runs after relayering
;;   2) Block/entity layer (*SECTION* / *ELEVATION*) before block name (prevents
;;      "*_ELEVATION_*_A2D-SECTION" blocks from being misclassified as ELEVATION SOLID)
;;   3) Explicit A2D block suffixes (*_A2D-SECTION / *_A2D-ELEVATION) then generic block name
;;   4) Standalone loose REGION fallback (blkName = nil): defaults to "SECTION"
(defun _R2L:DetectRegionRole (ent blkName blkLayU / stored bLayU bNameU entLayU ed role)
  (setq stored (_R2L:GetRegRoleXData ent))
  (cond
    ((member stored '("SECTION" "ELEVATION")) stored)
    (T
     (setq bLayU   (if (and blkLayU (= (type blkLayU) 'STR)) (strcase blkLayU) "")
           bNameU  (if (and blkName (= (type blkName) 'STR)) (strcase blkName) "")
           entLayU (if (and ent (= (type ent) 'ENAME) (setq ed (entget ent)))
                     (strcase (if (cdr (assoc 8 ed)) (cdr (assoc 8 ed)) ""))
                     "")
           role    (cond
                     ;; 1. Explicit layer match takes highest priority
                     ((or (wcmatch bLayU "*SECTION*")
                          (wcmatch entLayU "*SECTION*"))
                      "SECTION")
                     ((or (wcmatch bLayU "*ELEVATION*")
                          (wcmatch entLayU "*ELEVATION*"))
                      "ELEVATION")
                     ;; 2. Explicit A2D block suffix takes priority over view title in block name
                     ((or (wcmatch bNameU "*_A2D-SECTION")
                          (wcmatch bNameU "*-SECTION"))
                      "SECTION")
                     ((or (wcmatch bNameU "*_A2D-ELEVATION")
                          (wcmatch bNameU "*-ELEVATION"))
                      "ELEVATION")
                     ;; 3. Generic block name fallback
                     ((wcmatch bNameU "*SECTION*")
                      "SECTION")
                     ((wcmatch bNameU "*ELEVATION*")
                      "ELEVATION")
                     ;; 4. Loose top-level REGION in standalone R2L defaults to SECTION
                     ((null blkName)
                      "SECTION")
                     (T nil)))
     (if role
       (_R2L:SetRegRoleXData ent role)
     )
     role
    )
  )
)

;; _R2L:DeleteEntitySafe - Safely deletes an ENAME or VLA-OBJECT via ActiveX
(defun _R2L:DeleteEntitySafe (entOrObj / obj)
  (if entOrObj
    (progn
      (setq obj (if (= (type entOrObj) 'ENAME)
                  (vl-catch-all-apply 'vlax-ename->vla-object (list entOrObj))
                  entOrObj))
      (if (and obj (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT)
               (not (vlax-erased-p obj)))
        (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Delete (list obj))))
        nil
      )
    )
    nil
  )
)

;; _R2L:DeleteLooseGenHatchesForRegs - Removes previously R2L-generated top-level hatches
;; whose XData tag matches any handle in regHandles (prevents duplicates on repeat loose R2L).
(defun _R2L:DeleteLooseGenHatchesForRegs (regHandles / targetTags h ss i ent tag cnt)
  (setq cnt 0)
  (if regHandles
    (progn
      (setq targetTags nil)
      (foreach h regHandles
        (if (and h (= (type h) 'STR) (> (strlen h) 0))
          (setq targetTags (cons (strcat "SEC:"  (strcase h))
                                 (cons (strcat "ELEV:" (strcase h)) targetTags)))
        )
      )
      (if (and targetTags
               (setq ss (ssget "_X" (list '(0 . "HATCH") (list -3 (list *R2L-XD-GEN-HATCH*))))))
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  tag (_R2L:GetGenHatchXData ent))
            (if (and tag (member tag targetTags))
              (if (_R2L:DeleteEntitySafe ent)
                (setq cnt (1+ cnt))
              )
            )
            (setq i (1+ i))
          )
        )
      )
    )
  )
  cnt
)

;; _R2L:ResolveAnsi31Orientation - Inspects a VLA object's 2D bounding box and returns
;; the auto-aligned pattern & angle for ANSI31 hatches:
;;   Square (|dx - dy| <= max(1e-3, 0.01 * max(dx, dy))) -> ("ANSI37" 0.0   'SQUARE)
;;   Tall   (dy > dx)                                   -> ("ANSI31" 45.0  'VERTICAL)
;;   Wide   (dx > dy)                                   -> ("ANSI31" 315.0 'HORIZONTAL)
;; Note: ANSI31 is natively slanted at 45 deg, so +45 deg = vertical lines (90 deg)
;; and 315 deg (-45 deg normalized to [0, 360)) = horizontal lines (0 deg).
;; Returns nil if bounding box cannot be read or is degenerate.
(defun _R2L:ResolveAnsi31Orientation (vlaObj / bbRes minPt maxPt minL maxL dx dy maxDim tol)
  (if (and vlaObj (not (vl-catch-all-error-p vlaObj)) (= (type vlaObj) 'VLA-OBJECT)
           (not (vlax-erased-p vlaObj)))
    (progn
      (setq bbRes (vl-catch-all-apply 'vla-GetBoundingBox (list vlaObj 'minPt 'maxPt)))
      (if (and (not (vl-catch-all-error-p bbRes)) minPt maxPt)
        (progn
          (setq minL   (vl-catch-all-apply 'vlax-safearray->list (list minPt))
                maxL   (vl-catch-all-apply 'vlax-safearray->list (list maxPt)))
          (if (and (listp minL) (listp maxL) (>= (length minL) 2) (>= (length maxL) 2))
            (progn
              (setq dx     (abs (- (float (car maxL))  (float (car minL))))
                    dy     (abs (- (float (cadr maxL)) (float (cadr minL))))
                    maxDim (max dx dy))
              (if (> maxDim 1e-6)
                (progn
                  (setq tol (max 1e-3 (* 0.01 maxDim)))
                  (cond
                    ((<= (abs (- dx dy)) tol) (list "ANSI37" 0.0   'SQUARE))
                    ((> dy dx)                (list "ANSI31" 45.0  'VERTICAL))
                    (T                        (list "ANSI31" 315.0 'HORIZONTAL))
                  )
                )
                nil
              )
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:AutoAlignExistingAnsi31Hatch - Applies ANSI31 auto-alignment to a pre-existing
;; non-R2L AcDbHatch via pure ActiveX (zero entmod). Only modifies hatches whose current
;; PatternName is ANSI31. Preserves PatternScale when switching square hatches to ANSI37.
;; Returns 'VERTICAL, 'HORIZONTAL, 'SQUARE on success, or nil if skipped/failed.
(defun _R2L:AutoAlignExistingAnsi31Hatch (hEnt / hObj oName patName alignSpec
                                                 targetPat targetDeg targetTag
                                                 oldScale r1 r2 r3 r4)
  (if (and hEnt (= (type hEnt) 'ENAME))
    (progn
      (setq hObj (vl-catch-all-apply 'vlax-ename->vla-object (list hEnt)))
      (if (and hObj (not (vl-catch-all-error-p hObj)) (= (type hObj) 'VLA-OBJECT)
               (not (vlax-erased-p hObj)) (vlax-write-enabled-p hObj)
               (not (vl-catch-all-error-p (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list hObj)))))
               (= oName "AcDbHatch")
               (not (vl-catch-all-error-p (setq patName (vl-catch-all-apply 'vla-get-PatternName (list hObj)))))
               (= (type patName) 'STR)
               (= (strcase (vl-string-trim " \t" patName)) "ANSI31")
               (setq alignSpec (_R2L:ResolveAnsi31Orientation hObj)))
        (progn
          (setq targetPat (nth 0 alignSpec)
                targetDeg (nth 1 alignSpec)
                targetTag (nth 2 alignSpec)
                r1        nil
                r2        nil
                r3        nil)
          (if (= targetPat "ANSI37")
            (progn
              (setq oldScale (vl-catch-all-apply 'vla-get-PatternScale (list hObj))
                    r1       (vl-catch-all-apply 'vla-SetPattern (list hObj 1 "ANSI37")))
              (if (and (not (vl-catch-all-error-p r1))
                       (numberp oldScale) (> (float oldScale) 0.0))
                (setq r2 (vl-catch-all-apply 'vla-put-PatternScale (list hObj (float oldScale))))
              )
              (if (not (vl-catch-all-error-p r1))
                (setq r3 (vl-catch-all-apply 'vla-put-PatternAngle (list hObj 0.0)))
              )
            )
            (setq r3 (vl-catch-all-apply 'vla-put-PatternAngle (list hObj (* targetDeg (/ pi 180.0)))))
          )
          (if (and (not (vl-catch-all-error-p r1))
                   (not (vl-catch-all-error-p r2))
                   (not (vl-catch-all-error-p r3)))
            (progn
              (setq r4 (vl-catch-all-apply 'vla-Evaluate (list hObj)))
              (if (not (vl-catch-all-error-p r4)) targetTag nil)
            )
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:CallWithHpMaxLoops - Ensures AutoCAD HPMAXLOOPS (valid range 100..10,000,000) is
;; at least minLoops around thunk so dense regions/hatches (e.g. >1000 loops) are not skipped
;; during Evaluate/Regen. Keeps HPMAXLOOPS raised to at least minLoops when it was below
;; minLoops so AutoCAD's deferred post-command redraw never drops the hatch fill back out.
(defun _R2L:CallWithHpMaxLoops (minLoops thunk / oldVal targetVal)
  (setq oldVal    (vl-catch-all-apply 'getvar (list "HPMAXLOOPS"))
        targetVal (min 10000000 (max 1000 (if (numberp minLoops) (fix minLoops) 200000))))
  (if (and (numberp oldVal) (> oldVal 0) (< oldVal targetVal))
    (vl-catch-all-apply 'setvar (list "HPMAXLOOPS" targetVal))
  )
  (vl-catch-all-apply thunk nil)
)

;; _R2L:RegionIsDegenerateP - Returns T if an AcDbRegion has zero/negligible area (<= 1e-6).
(defun _R2L:RegionIsDegenerateP (regVla / areaVal)
  (setq areaVal (vl-catch-all-apply 'vla-get-Area (list regVla)))
  (and (not (vl-catch-all-error-p areaVal))
       (numberp areaVal)
       (<= (float areaVal) 1e-6))
)

;; _R2L:GetRegionPlaneInfo - Extracts (list normVariant elevReal) from an AcDbRegion
;; so a newly created AcDbHatch can be aligned to the region's exact WCS plane
;; regardless of the user's active UCS, flipped (0,0,-1) normals, or Z elevation.
;; Snaps near-zero normal/elevation components so minor floating-point noise never triggers
;; AppendOuterLoop Invalid input errors.
(defun _R2L:GetRegionPlaneInfo (regVla / nVar nVal nList nx ny nz nLen nArr
                                         bbRes minPt maxPt minL maxL px py pz elev)
  (setq nVar (vl-catch-all-apply 'vla-get-Normal (list regVla)))
  (if (and nVar (not (vl-catch-all-error-p nVar)))
    (progn
      (setq nVal  (vl-catch-all-apply 'vlax-variant-value (list nVar))
            nList (if (and nVal (not (vl-catch-all-error-p nVal)))
                    (vl-catch-all-apply 'vlax-safearray->list (list nVal))
                    nil))
      (if (and (listp nList) (= (length nList) 3))
        (progn
          (setq nx   (float (nth 0 nList))
                ny   (float (nth 1 nList))
                nz   (float (nth 2 nList)))
          (if (< (abs nx) 1e-8) (setq nx 0.0))
          (if (< (abs ny) 1e-8) (setq ny 0.0))
          (if (< (abs nz) 1e-8) (setq nz 0.0))
          (setq nLen (sqrt (+ (* nx nx) (* ny ny) (* nz nz))))
          (if (> nLen 1e-9)
            (setq nx   (/ nx nLen)
                  ny   (/ ny nLen)
                  nz   (/ nz nLen)
                  nArr (vlax-3d-point nx ny nz))
            (setq nx   0.0 ny 0.0 nz 1.0 nArr nVar)
          )
          (setq elev  0.0
                bbRes (vl-catch-all-apply 'vla-GetBoundingBox (list regVla 'minPt 'maxPt)))
          (if (and (not (vl-catch-all-error-p bbRes)) minPt maxPt)
            (progn
              (setq minL (vl-catch-all-apply 'vlax-safearray->list (list minPt))
                    maxL (vl-catch-all-apply 'vlax-safearray->list (list maxPt)))
              (if (and (listp minL) (listp maxL) (>= (length minL) 3) (>= (length maxL) 3))
                (progn
                  (setq px   (* 0.5 (+ (float (nth 0 minL)) (float (nth 0 maxL))))
                        py   (* 0.5 (+ (float (nth 1 minL)) (float (nth 1 maxL))))
                        pz   (* 0.5 (+ (float (nth 2 minL)) (float (nth 2 maxL))))
                        elev (+ (* px nx) (* py ny) (* pz nz)))
                  (if (< (abs elev) 1e-6) (setq elev 0.0))
                )
              )
            )
          )
          (list nArr elev)
        )
        nil
      )
    )
    nil
  )
)

;; _R2L:ExplodeRegionCopy - Copies and explodes srcReg, returning
;; (list subRegions curveObjs). Caller MUST delete ALL returned VLA objects.
(defun _R2L:ExplodeRegionCopy (srcReg / tmpCopy expRes expVal expList subRegs curves oName item)
  (setq subRegs nil
        curves  nil
        tmpCopy (vl-catch-all-apply 'vla-Copy (list srcReg)))
  (if (and tmpCopy (not (vl-catch-all-error-p tmpCopy)) (= (type tmpCopy) 'VLA-OBJECT))
    (progn
      (setq expRes (vl-catch-all-apply 'vla-Explode (list tmpCopy)))
      (_R2L:DeleteEntitySafe tmpCopy)
      (if (and expRes (not (vl-catch-all-error-p expRes)))
        (progn
          (setq expVal  (vl-catch-all-apply 'vlax-variant-value (list expRes))
                expList (if (and expVal (not (vl-catch-all-error-p expVal)))
                          (vl-catch-all-apply 'vlax-safearray->list (list expVal))
                          nil))
          (if (and (listp expList) (> (length expList) 0))
            (progn
              (foreach item expList
                (if (and item (= (type item) 'VLA-OBJECT) (not (vlax-erased-p item)))
                  (progn
                    (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list item)))
                    (cond
                      ((and (not (vl-catch-all-error-p oName)) (= oName "AcDbRegion"))
                       (setq subRegs (cons item subRegs)))
                      ((and (not (vl-catch-all-error-p oName))
                            (member oName '("AcDbLine" "AcDbArc" "AcDbCircle" "AcDbEllipse"
                                            "AcDbPolyline" "AcDb2dPolyline" "AcDb3dPolyline"
                                            "AcDbSpline")))
                       (setq curves (cons item curves)))
                      (T
                       (_R2L:DeleteEntitySafe item))
                    )
                  )
                )
              )
              (setq subRegs (reverse subRegs)
                    curves  (reverse curves))
            )
          )
        )
      )
    )
  )
  (list subRegs curves)
)

;; _R2L:SplitDisjointRegion - Backward-compatible wrapper returning only sub-AcDbRegions.
(defun _R2L:SplitDisjointRegion (srcReg / res c)
  (setq res (_R2L:ExplodeRegionCopy srcReg))
  (foreach c (nth 1 res) (_R2L:DeleteEntitySafe c))
  (nth 0 res)
)

;; _R2L:CreateHatchFromRegion - Creates fresh non-associative (:vlax-false) AcDbHatch(es)
;; directly inside ownerObj from a matched AcDbRegion (Step 3).
;; Pure ActiveX ONLY (zero entmod on AcDbHatch, zero CANNOSCALE lookup).
;; Automatically aligns hatch Normal & Elevation to the region's WCS plane (UCS-safe),
;; retries on default WCS plane if needed, bumps HPMAXLOOPS temporarily during Evaluate,
;; splits disjoint multi-island AcDbRegions via temporary copy+explode when needed,
;; falls back to exploded boundary curves when a single region fails AppendOuterLoop,
;; skips degenerate (<= 1e-6 area) sliver regions cleanly,
;; and reports exact ActiveX failure reasons in warnMsg.
;;   regionRole:
;;     "ELEVATION" -> SOLID hatch on targetLay, Color=ByLayer, ENTITY_PROPS, HATCH_TRANSP
;;     "SECTION"   -> Row pattern (NONE/blank -> SOLID) with HScale * HATCH_SCALE_MULT,
;;                    HRot (or ANSI31 auto-align H/V/ANSI37 when enabled), targetLay,
;;                    ENTITY_PROPS, HATCH_COLOR, HATCH_TRANSP
;; Returns (list okFlag outcomeTag warnMsg)
(defun _R2L:CreateHatchFromRegion (doc ownerObj regEnt rowSpec r2lSettings patType regionRole /
                                       targetLay rawPat baseScale rotDeg scaleMult transpStr
                                       colorSpec propsMode autoAlign regObj oName regHandle
                                       outcome warnMsg ok
                                       directRes netRes netHandles netOut netDetail netPat netPatType
                                       netRotDeg netAlign netScale netAngRad nh hEnt hVla anyNetOk
                                       expPair subRegs curveObjs subR subRes subOk subOut subWarn
                                       curveRes cItem anyOk anyFallback firstWarn
                                       _MakeHatchForLoopObjs _MakeHatchForReg _FinishHatchObj _HatchSingleObjList _HatchSingleReg)
  (setq targetLay (nth 0 rowSpec)
        rawPat    (strcase (vl-string-trim " \t" (if (nth 7 rowSpec) (nth 7 rowSpec) "")))
        baseScale (if (and (numberp (nth 8 rowSpec)) (> (nth 8 rowSpec) 0.0)) (float (nth 8 rowSpec)) 1.0)
        rotDeg    (if (numberp (nth 9 rowSpec)) (float (nth 9 rowSpec)) 0.0)
        scaleMult (_R2L:SettingGet r2lSettings "HATCH_SCALE_MULT"  0.2)
        transpStr (_R2L:SettingGet r2lSettings "HATCH_TRANSP"      "50")
        colorSpec (if (setq colorSpec (_R2L:ParseHatchColorSpec (_R2L:SettingGet r2lSettings "HATCH_COLOR" "8")))
                    colorSpec
                    (list 'ACI 8 "8"))
        propsMode (_R2L:SettingGet r2lSettings "ENTITY_PROPS"      "BYBLOCK")
        autoAlign (_R2L:SettingGet r2lSettings "AUTO_ALIGN_ANSI31" T)
        outcome   'CREATED
        warnMsg   nil
        ok        nil)

  (if (or (not (numberp scaleMult)) (<= scaleMult 0.0)) (setq scaleMult 1.0))

  ;; Helper 1a: build & evaluate a single non-associative AcDbHatch from loopObjList.
  ;; When planeInfo is supplied, aligns Normal & Elevation first; otherwise uses default WCS plane.
  ;; Temporarily raises HPMAXLOOPS around Evaluate so dense loops are never skipped.
  (defun _MakeHatchForLoopObjs (loopObjList planeInfo pType pName scVal angVal /
                                newH loopArr idx lo r1 r2 r3 r4 errStr)
    (setq newH (vl-catch-all-apply 'vla-AddHatch (list ownerObj pType pName :vlax-false)))
    (if (or (null newH) (vl-catch-all-error-p newH) (/= (type newH) 'VLA-OBJECT))
      (list nil (strcat "AddHatch: " (if (vl-catch-all-error-p newH) (vl-catch-all-error-message newH) "null")))
      (progn
        (if planeInfo
          (progn
            (vl-catch-all-apply 'vla-put-Normal    (list newH (nth 0 planeInfo)))
            (vl-catch-all-apply 'vla-put-Elevation (list newH (nth 1 planeInfo)))
          )
        )
        (setq loopArr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length loopObjList))))
              idx     0)
        (foreach lo loopObjList
          (vlax-safearray-put-element loopArr idx lo)
          (setq idx (1+ idx))
        )
        (setq r1 (vl-catch-all-apply 'vla-AppendOuterLoop (list newH loopArr)))
        (if (vl-catch-all-error-p r1)
          (progn
            (setq errStr (strcat "AppendOuterLoop: " (vl-catch-all-error-message r1)))
            (_R2L:DeleteEntitySafe newH)
            (list nil errStr)
          )
          (progn
            (setq r2 nil r3 nil)
            (if (/= (strcase pName) "SOLID")
              (progn
                (setq r2 (vl-catch-all-apply 'vla-put-PatternScale (list newH (max 1e-4 (float scVal))))
                      r3 (vl-catch-all-apply 'vla-put-PatternAngle (list newH (float angVal))))
              )
            )
            (cond
              ((vl-catch-all-error-p r2)
               (setq errStr (strcat "PatternScale: " (vl-catch-all-error-message r2)))
               (_R2L:DeleteEntitySafe newH)
               (list nil errStr))
              ((vl-catch-all-error-p r3)
               (setq errStr (strcat "PatternAngle: " (vl-catch-all-error-message r3)))
               (_R2L:DeleteEntitySafe newH)
               (list nil errStr))
              (T
               (setq r4 (_R2L:CallWithHpMaxLoops 200000
                          (function (lambda () (vla-Evaluate newH)))))
               (if (vl-catch-all-error-p r4)
                 (progn
                   (setq errStr (strcat "Evaluate: " (vl-catch-all-error-message r4)))
                   (_R2L:DeleteEntitySafe newH)
                   (list nil errStr)
                 )
                 (list newH nil)
               )
              )
            )
          )
        )
      )
    )
  )

  ;; Helper 1b: build & evaluate a hatch for loopObjList using refObj's WCS plane,
  ;; automatically retrying once on the default WCS plane if AppendOuterLoop fails.
  (defun _MakeHatchForReg (loopObjList refObj pType pName scVal angVal / planeInfo res)
    (setq planeInfo (if refObj (_R2L:GetRegionPlaneInfo refObj) nil)
          res       (_MakeHatchForLoopObjs loopObjList planeInfo pType pName scVal angVal))
    (if (and (null (nth 0 res)) planeInfo)
      (setq res (_MakeHatchForLoopObjs loopObjList nil pType pName scVal angVal))
    )
    res
  )

  ;; Helper 2: apply layer, props, color, transparency & R2L XData tag to a newly created hatch
  (defun _FinishHatchObj (hObj isElev)
    (vl-catch-all-apply 'vla-put-Layer (list hObj targetLay))
    (_R2L:SetEntityInheritProps hObj propsMode)
    (if isElev
      (_R2L:SetEntityColorByLayer hObj)
      (_R2L:ApplyHatchColorSpec hObj colorSpec)
    )
    (_R2L:SetEntityTransparencyValue hObj transpStr)
    (_R2L:SetGenHatchXData hObj (strcat (if isElev "ELEV:" "SEC:") regHandle))
  )

  ;; Helper 3: hatch one loop object list (using refObj for plane & ANSI31 bbox); returns (list okFlag outcomeTag warnMsg)
  (defun _HatchSingleObjList (loopObjList refObj / res1 res2 hObj err1 err2
                                                     effPat effPatType effRotDeg alignSpec effScale angRad
                                                     sOk sOut sWarn)
    (setq sOk nil sOut 'FAILED sWarn nil)
    (if (= regionRole "ELEVATION")
      (progn
        (setq res1 (_MakeHatchForReg loopObjList refObj 1 "SOLID" 1.0 0.0)
              hObj (nth 0 res1)
              err1 (nth 1 res1))
        (if hObj
          (progn
            (_FinishHatchObj hObj T)
            (setq sOk T sOut 'ELEV_SOLID)
          )
          (setq sOut 'FAILED
                sWarn (strcat "elevation SOLID failed" (if err1 (strcat " (" err1 ")") "")))
        )
      )
      (progn
        ;; SECTION region hatch creation
        (cond
          ((or (= rawPat "") (= rawPat "NONE"))
           (setq res1 (_MakeHatchForReg loopObjList refObj 1 "SOLID" 1.0 0.0)
                 hObj (nth 0 res1)
                 err1 (nth 1 res1))
           (if hObj
             (setq sOut 'NONE_TO_SOLID)
             (setq sOut 'FAILED
                   sWarn (strcat "section SOLID failed" (if err1 (strcat " (" err1 ")") "")))
           )
          )
          ((= rawPat "SOLID")
           (setq res1 (_MakeHatchForReg loopObjList refObj 1 "SOLID" 1.0 0.0)
                 hObj (nth 0 res1)
                 err1 (nth 1 res1))
           (if hObj
             (setq sOut 'CREATED)
             (setq sOut 'FAILED
                   sWarn (strcat "section SOLID failed" (if err1 (strcat " (" err1 ")") "")))
           )
          )
          ((null patType)
           (setq res1 (_MakeHatchForReg loopObjList refObj 1 "SOLID" 1.0 0.0)
                 hObj (nth 0 res1)
                 err1 (nth 1 res1))
           (if hObj
             (setq sOut 'FALLBACK_SOLID
                   sWarn (strcat "pattern '" rawPat "' not found -> SOLID"))
             (setq sOut 'FAILED
                   sWarn (strcat "pattern '" rawPat "' not found and SOLID fallback failed"
                                 (if err1 (strcat " (" err1 ")") "")))
           )
          )
          (T
           (setq effPat     rawPat
                 effPatType patType
                 effRotDeg  rotDeg)
           (if (and autoAlign (= rawPat "ANSI31") refObj
                    (setq alignSpec (_R2L:ResolveAnsi31Orientation refObj)))
             (setq effPat     (nth 0 alignSpec)
                   effRotDeg  (nth 1 alignSpec)
                   effPatType (if (= effPat "ANSI37") 1 patType))
           )
           (setq effScale (max 1e-4 (* baseScale (float scaleMult)))
                 angRad   (* effRotDeg (/ pi 180.0))
                 res1     (_MakeHatchForReg loopObjList refObj effPatType effPat effScale angRad)
                 hObj     (nth 0 res1)
                 err1     (nth 1 res1))
           (if hObj
             (setq sOut 'CREATED)
             (progn
               (setq res2 (_MakeHatchForReg loopObjList refObj 1 "SOLID" 1.0 0.0)
                     hObj (nth 0 res2)
                     err2 (nth 1 res2))
               (if hObj
                 (setq sOut 'FALLBACK_SOLID
                       sWarn (strcat "pattern '" effPat "' failed -> SOLID"
                                     (if err1 (strcat " (" err1 ")") "")))
                 (setq sOut 'FAILED
                       sWarn (strcat "pattern '" effPat "' and SOLID fallback failed"
                                     (if err2 (strcat " (" err2 ")")
                                       (if err1 (strcat " (" err1 ")") ""))))
               )
             )
           )
          )
        )
        (if hObj
          (progn
            (_FinishHatchObj hObj nil)
            (setq sOk T)
          )
        )
      )
    )
    (list sOk sOut sWarn)
  )

  (defun _HatchSingleReg (targetReg)
    (_HatchSingleObjList (list targetReg) targetReg)
  )

  (if (and ownerObj (not (vl-catch-all-error-p ownerObj)) (= (type ownerObj) 'VLA-OBJECT)
           regEnt (= (type regEnt) 'ENAME) targetLay (tblsearch "LAYER" targetLay)
           (member regionRole '("SECTION" "ELEVATION")))
    (progn
      (_R2L:EnsureLayerUnlocked doc targetLay)
      (setq regObj (vl-catch-all-apply 'vlax-ename->vla-object (list regEnt)))
      (if (and regObj
               (not (vl-catch-all-error-p regObj))
               (= (type regObj) 'VLA-OBJECT)
               (not (vlax-erased-p regObj))
               (vlax-read-enabled-p regObj)
               (not (vl-catch-all-error-p (setq oName (vl-catch-all-apply 'vla-get-ObjectName (list regObj)))))
               (= oName "AcDbRegion"))
        (if (_R2L:RegionIsDegenerateP regObj)
          (setq ok      nil
                outcome 'SKIPPED_TINY
                warnMsg nil)
          (progn
            (setq regHandle (vl-catch-all-apply 'vla-get-Handle (list regObj)))
            (if (or (vl-catch-all-error-p regHandle) (/= (type regHandle) 'STR))
              (setq regHandle "")
            )

            ;; Attempt 1: direct hatch on regObj (snapped WCS plane + default plane retry)
            (setq directRes (_HatchSingleReg regObj)
                  ok        (nth 0 directRes)
                  outcome   (nth 1 directRes)
                  warnMsg   (nth 2 directRes))

            ;; Attempt 2: Native .NET ObjectARX / B-Rep Hatch fallback (handles holes, flipped normals,
            ;; disjoint islands, and ACIS seam tolerances with ZERO temporary DB entities)
            (if (and (not ok) (fboundp 'CadSetup:A2dHatchFromRegion) (> (strlen regHandle) 0))
              (progn
                (cond
                  ((= regionRole "ELEVATION")
                   (setq netPat "SOLID" netPatType 1 netScale 1.0 netAngRad 0.0))
                  ((or (= rawPat "") (= rawPat "NONE") (= rawPat "SOLID") (null patType))
                   (setq netPat "SOLID" netPatType 1 netScale 1.0 netAngRad 0.0))
                  (T
                   (setq netPat     rawPat
                         netPatType patType
                         netRotDeg  rotDeg)
                   (if (and autoAlign (= rawPat "ANSI31")
                            (setq netAlign (_R2L:ResolveAnsi31Orientation regObj)))
                     (setq netPat     (nth 0 netAlign)
                           netRotDeg  (nth 1 netAlign)
                           netPatType (if (= netPat "ANSI37") 1 patType))
                   )
                   (setq netScale  (max 1e-4 (* baseScale (float scaleMult)))
                         netAngRad (* netRotDeg (/ pi 180.0)))
                  )
                )
                (setq netRes (vl-catch-all-apply
                               'CadSetup:A2dHatchFromRegion
                               (list regHandle netPatType netPat netScale netAngRad)))
                (if (and (not (vl-catch-all-error-p netRes)) (listp netRes) (>= (length netRes) 2))
                  (progn
                    (setq netHandles (nth 0 netRes)
                          netOut     (strcase (if (nth 1 netRes) (vl-princ-to-string (nth 1 netRes)) "FAILED"))
                          netDetail  (if (and (>= (length netRes) 3) (= (type (nth 2 netRes)) 'STR) (> (strlen (nth 2 netRes)) 0))
                                       (nth 2 netRes)
                                       nil))
                    (cond
                      ((= netOut "SKIPPED_TINY")
                       (setq ok nil outcome 'SKIPPED_TINY warnMsg nil))
                      ((and (listp netHandles) (> (length netHandles) 0))
                       (setq anyNetOk nil)
                       (foreach nh netHandles
                         (if (and (= (type nh) 'STR)
                                  (setq hEnt (handent nh))
                                  (setq hVla (vl-catch-all-apply 'vlax-ename->vla-object (list hEnt)))
                                  (not (vl-catch-all-error-p hVla))
                                  (= (type hVla) 'VLA-OBJECT)
                                  (not (vlax-erased-p hVla)))
                           (progn
                             (_FinishHatchObj hVla (= regionRole "ELEVATION"))
                             (setq anyNetOk T)
                           )
                         )
                       )
                       (if anyNetOk
                         (setq ok      T
                               outcome (cond
                                         ((= regionRole "ELEVATION") 'ELEV_SOLID)
                                         ((= netOut "FALLBACK_SOLID") 'FALLBACK_SOLID)
                                         ((or (= rawPat "") (= rawPat "NONE")) 'NONE_TO_SOLID)
                                         ((null patType) 'FALLBACK_SOLID)
                                         (T 'CREATED))
                               warnMsg (cond
                                         ((and (/= regionRole "ELEVATION") (null patType)
                                               (/= rawPat "") (/= rawPat "NONE") (/= rawPat "SOLID"))
                                          (strcat "pattern '" rawPat "' not found -> SOLID"))
                                         ((= netOut "FALLBACK_SOLID") netDetail)
                                         (T nil)))
                       )
                      )
                    )
                  )
                )
              )
            )

            ;; Attempt 3: Pure-LISP copy+explode fallback (disjoint multi-island AcDbRegions OR closed curve boundary)
            (if (and (not ok) (not (eq outcome 'SKIPPED_TINY)))
              (progn
                (setq expPair   (_R2L:ExplodeRegionCopy regObj)
                      subRegs   (nth 0 expPair)
                      curveObjs (nth 1 expPair))
                (cond
                  (subRegs
                   (foreach cItem curveObjs (_R2L:DeleteEntitySafe cItem))
                   (setq anyOk nil anyFallback nil firstWarn nil)
                   (foreach subR subRegs
                     (if (not (_R2L:RegionIsDegenerateP subR))
                       (progn
                         (setq subRes  (_HatchSingleReg subR)
                               subOk   (nth 0 subRes)
                               subOut  (nth 1 subRes)
                               subWarn (nth 2 subRes))
                         (if subOk (setq anyOk T))
                         (if (eq subOut 'FALLBACK_SOLID) (setq anyFallback T))
                         (if (and subWarn (null firstWarn)) (setq firstWarn subWarn))
                       )
                     )
                     (_R2L:DeleteEntitySafe subR)
                   )
                   (if anyOk
                     (setq ok      T
                           outcome (cond
                                     ((= regionRole "ELEVATION") 'ELEV_SOLID)
                                     (anyFallback                'FALLBACK_SOLID)
                                     (T                          'CREATED))
                           warnMsg firstWarn)
                   )
                  )
                  (curveObjs
                   ;; Guard against massive exploded curve counts (e.g. >2000) that stall COM AppendOuterLoop
                   (if (<= (length curveObjs) 2000)
                     (setq curveRes (_HatchSingleObjList curveObjs regObj))
                     (setq curveRes (list nil 'FAILED nil))
                   )
                   (foreach cItem curveObjs (_R2L:DeleteEntitySafe cItem))
                   (if (nth 0 curveRes)
                     (setq ok      T
                           outcome (nth 1 curveRes)
                           warnMsg (nth 2 curveRes))
                   )
                  )
                )
              )
            )
          )
        )
        (setq outcome 'FAILED warnMsg "invalid or erased AcDbRegion")
      )
    )
    (setq outcome 'FAILED warnMsg "invalid owner, layer, or region role")
  )
  (list ok outcome warnMsg)
)

(defun _R2L:IncrementAssocCount (key alist / pair)
  (if (setq pair (assoc key alist))
    (subst (cons key (1+ (cdr pair))) pair alist)
    (append alist (list (cons key 1)))
  )
)

(defun _R2L:IsEditableBlockDefP (blkDef)
  (and blkDef
       (not (vl-catch-all-error-p blkDef))
       (= (type blkDef) 'VLA-OBJECT)
       (not (and (vlax-property-available-p blkDef 'IsLayout)
                 (= (vla-get-IsLayout blkDef) :vlax-true)))
       (not (and (vlax-property-available-p blkDef 'IsXref)
                 (= (vla-get-IsXref blkDef) :vlax-true)))
       (not (and (vlax-property-available-p blkDef 'IsFromExternalReference)
                 (= (vlax-get-property blkDef 'IsFromExternalReference) :vlax-true)))
       (not (and (vlax-property-available-p blkDef 'IsFromOverlayReference)
                 (= (vlax-get-property blkDef 'IsFromOverlayReference) :vlax-true))))
)

(princ)
