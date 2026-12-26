;;; ============================================================================
;;; 00_SCA2D_Config.lsp - Root Resolver, Schema/Config Loader, Layer & Bridge Sync
;;; Suite  : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role   : Level 0 - Config, Schema, Pure-Data Seam & Core Runtime Primitives
;;; ============================================================================

(vl-load-com)

;;; ----------------------------------------------------------------------------
;;; 1. DIRECTORY & PATH RESOLUTION
;;; ----------------------------------------------------------------------------
(defun sca2d:root-dir ( / p cand)
  (cond
    ((and (boundp '*SCA2D-ROOT-DIR*)
          (= (type *SCA2D-ROOT-DIR*) 'STR)
          (vl-file-directory-p *SCA2D-ROOT-DIR*))
     *SCA2D-ROOT-DIR*)
    ((and (fboundp 'CadSetup:GetDir)
          (setq p (CadSetup:GetDir))
          (setq cand (strcat p "\\Commands\\14_SolidCraftA2DProjectorLink"))
          (vl-file-directory-p cand))
     (setq *SCA2D-ROOT-DIR* cand))
    ((and (setq p (findfile "00_SCA2D_Config.lsp"))
          (setq p (vl-filename-directory p))
          (vl-file-directory-p p))
     (setq *SCA2D-ROOT-DIR* (vl-string-right-trim "\\/" p)))
    (T nil)
  )
)

(defun sca2d:config-path (fileName / r)
  (if (setq r (sca2d:root-dir)) (strcat r "\\Config\\" fileName) nil)
)

(defun sca2d:schema-path (fileName / r)
  (if (setq r (sca2d:root-dir)) (strcat r "\\Schemas\\" fileName) nil)
)

(defun sca2d:ui-path (fileName / r)
  (if (setq r (sca2d:root-dir)) (strcat r "\\UI\\" fileName) nil)
)

(defun sca2d:script-path (fileName / r)
  (if (setq r (sca2d:root-dir)) (strcat r "\\Scripts\\" fileName) nil)
)

(defun sca2d:logs-dir ( / r d)
  (if (setq r (sca2d:root-dir))
    (progn
      (setq d (strcat r "\\Logs"))
      (if (not (vl-file-directory-p d))
        (vl-catch-all-apply 'vl-mkdir (list d))
      )
      d
    )
    nil
  )
)

(defun sca2d:safe-load-lsp (fullPath / res)
  (if (and fullPath (= (type fullPath) 'STR) (findfile fullPath))
    (progn
      (setq res (vl-catch-all-apply 'load (list fullPath)))
      (if (vl-catch-all-error-p res)
        (progn
          (princ (strcat "\n[SCA2D ERR] Failed loading " fullPath ": " (vl-catch-all-error-message res)))
          nil
        )
        T
      )
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; 2. SELF-CONTAINED COM/VLA SAFETY HELPERS
;;; ----------------------------------------------------------------------------
(defun sca2d:variant-safearray->list (v / sv)
  (cond
    ((null v) nil)
    ((listp v) v)
    ((= (type v) 'VARIANT)
     (setq sv (vl-catch-all-apply 'vlax-variant-value (list v)))
     (if (and sv (not (vl-catch-all-error-p sv)))
       (sca2d:variant-safearray->list sv)
       nil
     )
    )
    ((= (type v) 'SAFEARRAY)
     (setq sv (vl-catch-all-apply 'vlax-safearray->list (list v)))
     (if (vl-catch-all-error-p sv) nil sv)
    )
    (T nil)
  )
)

(defun sca2d:live-vla-p (obj)
  (and obj
       (= (type obj) 'VLA-OBJECT)
       (not (vl-catch-all-error-p obj))
       (not (vlax-erased-p obj)))
)

(defun sca2d:obj-from-handle (doc handleStr / en obj)
  (if (and handleStr (= (type handleStr) 'STR) (> (strlen handleStr) 0))
    (progn
      (setq en  (handent handleStr)
            obj (if en (vl-catch-all-apply 'vlax-ename->vla-object (list en)) nil))
      (if (sca2d:live-vla-p obj)
        obj
        (if (and doc (= (type doc) 'VLA-OBJECT))
          (progn
            (setq obj (vl-catch-all-apply 'vla-HandleToObject (list doc handleStr)))
            (if (sca2d:live-vla-p obj) obj nil)
          )
          nil
        )
      )
    )
    nil
  )
)

(defun sca2d:safe-delete (obj / en)
  (cond
    ((sca2d:live-vla-p obj)
     (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-Delete (list obj))))
    )
    ((and obj (= (type obj) 'ENAME) (entget obj))
     (not (vl-catch-all-error-p (vl-catch-all-apply 'entdel (list obj))))
    )
    (T nil)
  )
)

;;; ----------------------------------------------------------------------------
;;; 3. RUNTIME CONFIGURATION & SCOPED OVERRIDE STACK
;;; ----------------------------------------------------------------------------
(if (not (boundp '*SCA2D-CFG*))       (setq *SCA2D-CFG* nil))
(if (not (boundp '*SCA2D-CFG-STACK*)) (setq *SCA2D-CFG-STACK* nil))
(if (not (boundp '*SCA2D-LAYERS*))    (setq *SCA2D-LAYERS* nil))
(if (not (boundp '*SCA2D-PAPERS*))    (setq *SCA2D-PAPERS* nil))

(defun sca2d:cfg (key / pair)
  (if (setq pair (assoc key *SCA2D-CFG*)) (cdr pair) nil)
)

(defun sca2d:set-cfg (key val / pair)
  (if (setq pair (assoc key *SCA2D-CFG*))
    (setq *SCA2D-CFG* (subst (cons key val) pair *SCA2D-CFG*))
    (setq *SCA2D-CFG* (append *SCA2D-CFG* (list (cons key val))))
  )
  val
)

(defun sca2d:merge-cfg (baseAlist overAlist / out pair old)
  (setq out baseAlist)
  (foreach pair overAlist
    (if (setq old (assoc (car pair) out))
      (setq out (subst pair old out))
      (setq out (append out (list pair)))
    )
  )
  out
)

;; Filter a config alist to ONLY keys declared in a given card KV schema
;; (prevents Card 4 defaults from clobbering Card 1 / Card 3 keys!)
(defun sca2d:filter-cfg-by-schema (cfgAlist kvSchema / allowed item sym out pair)
  (setq allowed nil out nil)
  (foreach item kvSchema
    (if (eq (car item) 'KEY)
      (setq allowed (cons (nth 2 item) allowed))
    )
  )
  (foreach sym (reverse allowed)
    (cond
      ((setq pair (assoc sym cfgAlist))
       (setq out (cons pair out)))
      ((setq pair (assoc sym *SCA2D-CFG*))
       (setq out (cons pair out)))
    )
  )
  (reverse out)
)

(defun sca2d:cfg-push (overAlist)
  (setq *SCA2D-CFG-STACK* (cons *SCA2D-CFG* *SCA2D-CFG-STACK*))
  (if overAlist
    (setq *SCA2D-CFG* (sca2d:merge-cfg *SCA2D-CFG* overAlist))
  )
  *SCA2D-CFG*
)

(defun sca2d:cfg-pop ()
  (if *SCA2D-CFG-STACK*
    (progn
      (setq *SCA2D-CFG*       (car *SCA2D-CFG-STACK*)
            *SCA2D-CFG-STACK* (cdr *SCA2D-CFG-STACK*))
      T
    )
    nil
  )
)

;; Smart scene export decision (A4): only run expensive drawing.scene export
;; when SOURCE_MODE uses SolidCraft drawings AND DIM_SOURCE or NOTE_SOURCE reads SC!
(defun sca2d:need-drawing-scenes-p (cfg / sm dm nm)
  (setq sm (strcase (vl-princ-to-string (if (assoc 'source-mode cfg) (cdr (assoc 'source-mode cfg)) (sca2d:cfg 'source-mode))))
        dm (strcase (vl-princ-to-string (if (assoc 'dim-source cfg)  (cdr (assoc 'dim-source cfg))  (sca2d:cfg 'dim-source))))
        nm (strcase (vl-princ-to-string (if (assoc 'note-source cfg) (cdr (assoc 'note-source cfg)) (sca2d:cfg 'note-source)))))
  (and (member sm '("SC_DRAWING" "HYBRID"))
       (or (member dm '("SC+AUTO" "SC_ONLY"))
           (member nm '("SC+AUTO" "SC_ONLY"))))
)

;;; ----------------------------------------------------------------------------
;;; 4. FULL ROLE & MATERIAL LAYER MANAGEMENT (LINETYPE, LINEWEIGHT, RGB, PLOT)
;;; ----------------------------------------------------------------------------
(defun sca2d:layer-name (roleKey / rec)
  (setq rec (assoc (strcase roleKey) *SCA2D-LAYERS*))
  (if rec (nth 1 rec) (strcat "SCA2D-" (strcase roleKey)))
)

(defun sca2d:ensure-linetype (doc ltName / lts linFile res)
  (if (or (null ltName) (= (strcase ltName) "CONTINUOUS") (= ltName ""))
    "Continuous"
    (if (tblsearch "LTYPE" ltName)
      ltName
      (if (and doc (= (type doc) 'VLA-OBJECT))
        (progn
          (setq lts (vla-get-Linetypes doc))
          (foreach linFile '("acadiso.lin" "acad.lin")
            (if (and (not (tblsearch "LTYPE" ltName)) (findfile linFile))
              (vl-catch-all-apply 'vla-Load (list lts ltName linFile))
            )
          )
          (if (tblsearch "LTYPE" ltName) ltName "Continuous")
        )
        "Continuous"
      )
    )
  )
)

(defun sca2d:ensure-layer (doc roleOrName aci plotP /
                           rec layName layers layObj colVal ltName lwt desc plotFlag)
  (setq rec      (assoc (strcase roleOrName) *SCA2D-LAYERS*)
        layName  (if rec (nth 1 rec) roleOrName)
        colVal   (cond
                   ((and (numberp aci) (>= aci 1) (<= aci 255)) (fix aci))
                   ((and rec (numberp (nth 2 rec))) (fix (nth 2 rec)))
                   (T 7))
        ltName   (if (and rec (= (type (nth 4 rec)) 'STR)) (nth 4 rec) "Continuous")
        lwt      (if (and rec (numberp (nth 5 rec))) (fix (nth 5 rec)) -3)
        plotFlag (if rec (= (nth 6 rec) 1) (if plotP T nil))
        desc     (if (and rec (= (type (nth 8 rec)) 'STR)) (nth 8 rec) nil))

  (setq ltName (sca2d:ensure-linetype doc ltName))

  (if (not (tblsearch "LAYER" layName))
    (if (and doc (= (type doc) 'VLA-OBJECT))
      (progn
        (setq layers (vla-get-Layers doc)
              layObj (vl-catch-all-apply 'vla-Add (list layers layName)))
        (if (sca2d:live-vla-p layObj)
          (progn
            (vl-catch-all-apply 'vla-put-Color (list layObj colVal))
            (vl-catch-all-apply 'vla-put-Linetype (list layObj ltName))
            (if (>= lwt 0) (vl-catch-all-apply 'vla-put-Lineweight (list layObj lwt)))
            (vl-catch-all-apply 'vla-put-Plottable
              (list layObj (if plotFlag :vlax-true :vlax-false)))
            (if desc (vl-catch-all-apply 'vla-put-Description (list layObj desc)))
          )
        )
      )
      ;; Headless accoreconsole-safe pure DXF entmake fallback
      (entmake
        (list '(0 . "LAYER")
              '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord")
              (cons 2 layName)
              '(70 . 0)
              (cons 62 colVal)
              (cons 6 ltName)
              (cons 290 (if plotFlag 1 0))))
    )
    ;; Layer exists: ensure thawed, on, and unlocked so writes never fail
    (if (and doc (= (type doc) 'VLA-OBJECT))
      (progn
        (setq layObj (vl-catch-all-apply 'vla-Item (list (vla-get-Layers doc) layName)))
        (if (sca2d:live-vla-p layObj)
          (progn
            (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
            (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-true))
            (if (/= (strcase layName) (strcase (getvar "CLAYER")))
              (vl-catch-all-apply 'vla-put-Freeze (list layObj :vlax-false))
            )
          )
        )
      )
    )
  )
  layName
)

;; Ensure a Card 3 material layer with full ACI/RGB, Linetype, Lineweight, Plot,
;; Transparency (AcCmTransparency), Description & Lock support.
;;   layerColorMode: "ACI" (default, legacy A2S/A2B CTB standard) | "RGB" (TrueColor)
(defun sca2d:ensure-mat-layer-ex (doc layName aci rgbStr ltype lwt plotP lTransp descStr overwriteP layerColorMode /
                                  existed layers layObj colVal tc rgbList firstRgb ltName cleanName
                                  trPct layEnt ed alpha trCode xd newEd useRgbP)
  (setq cleanName (if (fboundp 'sca2d:sanitize-layer-name) (sca2d:sanitize-layer-name layName) layName)
        existed   (not (null (tblsearch "LAYER" cleanName)))
        colVal    (if (and (numberp aci) (>= aci 1) (<= aci 255)) (fix aci) 7)
        ltName    (sca2d:ensure-linetype doc (if (and ltype (= (type ltype) 'STR) (/= ltype "")) ltype "Continuous"))
        trPct     (max 0 (min 90 (if (numberp lTransp) (fix lTransp) 0)))
        useRgbP   (= (strcase (if (and layerColorMode (= (type layerColorMode) 'STR))
                                layerColorMode
                                (if (sca2d:cfg 'layer-color-mode) (sca2d:cfg 'layer-color-mode) "ACI")))
                     "RGB"))
  (if (and doc (= (type doc) 'VLA-OBJECT))
    (progn
      (setq layers (vla-get-Layers doc)
            layObj (if existed
                     (vl-catch-all-apply 'vla-Item (list layers cleanName))
                     (vl-catch-all-apply 'vla-Add  (list layers cleanName))))
      (if (sca2d:live-vla-p layObj)
        (progn
          (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-false))
          (vl-catch-all-apply 'vla-put-LayerOn (list layObj :vlax-true))
          (if (or (not existed) overwriteP)
            (progn
              ;; Set Color strictly according to LAYER_COLOR_MODE (default ACI for legacy CTB parity!)
              (setq tc (vl-catch-all-apply 'vla-get-TrueColor (list layObj)))
              (if useRgbP
                (progn
                  (setq rgbList  (if (and rgbStr (fboundp 'sca2d:parse-rgb-list))
                                   (sca2d:parse-rgb-list rgbStr)
                                   (if (and rgbStr (fboundp 'sca2d:parse-rgb) (sca2d:parse-rgb rgbStr))
                                     (list (sca2d:parse-rgb rgbStr))
                                     nil))
                        firstRgb (if rgbList (car rgbList) nil))
                  (if (and firstRgb tc (not (vl-catch-all-error-p tc)))
                    (progn
                      (vl-catch-all-apply 'vla-put-ColorMethod (list tc 194))
                      (vl-catch-all-apply 'vla-SetRGB (list tc (nth 0 firstRgb) (nth 1 firstRgb) (nth 2 firstRgb)))
                      (vl-catch-all-apply 'vla-put-TrueColor (list layObj tc))
                    )
                    (vl-catch-all-apply 'vla-put-Color (list layObj colVal))
                  )
                )
                ;; Legacy ACI ColorMethod=195 (never overwritten by 3D match RGB!)
                (if (and tc (not (vl-catch-all-error-p tc)))
                  (if (or (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorMethod (list tc 195)))
                          (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-ColorIndex  (list tc colVal)))
                          (vl-catch-all-error-p (vl-catch-all-apply 'vla-put-TrueColor   (list layObj tc))))
                    (vl-catch-all-apply 'vla-put-Color (list layObj colVal))
                  )
                  (vl-catch-all-apply 'vla-put-Color (list layObj colVal))
                )
              )
              (vl-catch-all-apply 'vla-put-Linetype (list layObj ltName))
              (if (and (numberp lwt) (>= lwt 0))
                (vl-catch-all-apply 'vla-put-Lineweight (list layObj (fix lwt)))
              )
              (vl-catch-all-apply 'vla-put-Plottable (list layObj (if plotP :vlax-true :vlax-false)))
              (if (and descStr (= (type descStr) 'STR))
                (vl-catch-all-apply 'vla-put-Description (list layObj descStr))
              )
              ;; Layer Transparency via AcCmTransparency XData (headless & GUI safe)
              (if (setq layEnt (tblobjname "LAYER" cleanName))
                (progn
                  (regapp "AcCmTransparency")
                  (setq ed (entget layEnt '("AcCmTransparency")))
                  (if (> trPct 0)
                    (progn
                      (setq alpha  (max 25 (min 255 (fix (+ 0.5 (* 255.0 (/ (- 100.0 (float trPct)) 100.0))))))
                            trCode (logior 33554432 alpha)
                            xd     (list -3 (list "AcCmTransparency" (cons 1071 trCode)))
                            newEd  (if (assoc -3 ed) (subst xd (assoc -3 ed) ed) (append ed (list xd))))
                      (vl-catch-all-apply 'entmod (list newEd))
                      (vl-catch-all-apply 'setvar (list "TRANSPARENCYDISPLAY" 1))
                    )
                    (if (assoc -3 ed)
                      (vl-catch-all-apply 'entmod (list (subst (list -3 '("AcCmTransparency")) (assoc -3 ed) ed)))
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
    ;; Headless accoreconsole-safe pure DXF fallback honoring ACI vs RGB & lineweight
    (if (not existed)
      (progn
        (setq rgbList  (if (and useRgbP rgbStr (fboundp 'sca2d:parse-rgb-list))
                         (sca2d:parse-rgb-list rgbStr)
                         nil)
              firstRgb (if rgbList (car rgbList) nil)
              newEd    (list '(0 . "LAYER")
                             '(100 . "AcDbSymbolTableRecord")
                             '(100 . "AcDbLayerTableRecord")
                             (cons 2 cleanName)
                             '(70 . 0)
                             (cons 62 colVal)
                             (cons 6 ltName)
                             (cons 290 (if plotP 1 0))))
        (if (and (numberp lwt) (>= lwt 0))
          (setq newEd (append newEd (list (cons 370 (fix lwt)))))
        )
        (if (and useRgbP firstRgb (>= (length firstRgb) 4))
          (setq newEd (append newEd (list (cons 420 (nth 3 firstRgb)))))
        )
        (entmake newEd)
      )
    )
  )
  cleanName
)

;; Backward-compatible 7-arg wrapper
(defun sca2d:ensure-mat-layer (doc layName aci rgbStr ltype lwt overwriteP)
  (sca2d:ensure-mat-layer-ex doc layName aci rgbStr ltype lwt T 0 "" overwriteP (sca2d:cfg 'layer-color-mode))
)

;;; ----------------------------------------------------------------------------
;;; 5. BRIDGE PATH SYNC & TELEMETRY LOGGER
;;; ----------------------------------------------------------------------------
(defun sca2d:sync-bridge-paths ( / scr)
  (if (and (fboundp 'CadSetup:ScA2dSetCliPath)
           (boundp '*CadSetup-SolidCraft-Cli*)
           (= (type *CadSetup-SolidCraft-Cli*) 'STR)
           (> (strlen *CadSetup-SolidCraft-Cli*) 0))
    (vl-catch-all-apply 'CadSetup:ScA2dSetCliPath (list *CadSetup-SolidCraft-Cli*))
  )
  (if (and (fboundp 'CadSetup:ScA2dSetScriptPath)
           (setq scr (sca2d:script-path "Export-ScA2dBundle.ps1"))
           (findfile scr))
    (vl-catch-all-apply 'CadSetup:ScA2dSetScriptPath (list scr))
  )
  T
)

(defun sca2d:log-telemetry (eventName ownerName viewCnt elapsedMs statusStr detailStr /
                            dir logPath needHdr fp ts clean)
  (defun clean (s)
    (if (and s (= (type s) 'STR))
      (vl-string-translate ",\r\n" ";  " s)
      (vl-string-translate ",\r\n" ";  " (vl-princ-to-string s))
    )
  )
  (if (setq dir (sca2d:logs-dir))
    (progn
      (setq logPath (strcat dir "\\sca2d_telemetry.csv")
            needHdr (not (findfile logPath))
            ts      (rtos (getvar "CDATE") 2 6)
            fp      (vl-catch-all-apply 'open (list logPath "a")))
      (if (and fp (not (vl-catch-all-error-p fp)))
        (progn
          (if needHdr
            (write-line "Timestamp,Event,Assembly,Views,ElapsedMs,Status,Detail" fp)
          )
          (write-line
            (strcat ts "," (clean eventName) "," (clean ownerName) ","
                    (itoa (if (numberp viewCnt) (fix viewCnt) 0)) ","
                    (itoa (if (numberp elapsedMs) (fix elapsedMs) 0)) ","
                    (clean statusStr) "," (clean detailStr))
            fp)
          (close fp)
        )
      )
    )
  )
  T
)

;;; ----------------------------------------------------------------------------
;;; 6. SCHEMA & CONFIG LOADER + HOT RELOADER (SC2D-RELOAD)
;;; ----------------------------------------------------------------------------
(defun sca2d:load-schemas-and-configs ( / )
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_Drawing_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_Cards_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_MaterialHatch_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_TreeOutliner_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_Layers.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_PaperSizes.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_Settings.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_Baseline.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_UserMaterials.lsp"))
  (sca2d:sync-bridge-paths)
  T
)

(defun c:SC2D-RELOAD ( / r files f ok err res)
  (setq r (sca2d:root-dir) ok 0 err 0)
  (if (null r)
    (princ "\n[SC2D-RELOAD ERR] Could not resolve Commands\\14_SolidCraftA2DProjectorLink.")
    (progn
      (sca2d:load-schemas-and-configs)
      (setq files (vl-sort (vl-directory-files r "*.lsp" 1)
                           (function (lambda (a b) (< (strcase a) (strcase b))))))
      (foreach f files
        (setq res (vl-catch-all-apply 'load (list (strcat r "\\" f))))
        (if (vl-catch-all-error-p res)
          (progn
            (setq err (1+ err))
            (princ (strcat "\n[SC2D-RELOAD ERR] " f ": " (vl-catch-all-error-message res)))
          )
          (setq ok (1+ ok))
        )
      )
      (sca2d:sync-bridge-paths)
      (princ (strcat "\n[SC2D-RELOAD] Reloaded " (itoa ok) " module(s), " (itoa err) " error(s)."))
    )
  )
  (princ)
)

(sca2d:load-schemas-and-configs)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/00_SCA2D_Config.lsp] Config, schema & bridge loader ready.")
)
(princ)
