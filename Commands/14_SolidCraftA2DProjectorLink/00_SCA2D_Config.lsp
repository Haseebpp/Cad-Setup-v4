;;; ============================================================================
;;; 00_SCA2D_Config.lsp - Root Resolver, Schema/Config Loader & Scoped State
;;; Suite  : 14_SolidCraftA2DProjectorLink (100% Self-Contained)
;;; Role   : Level 0 - Config, Schema & Pure-Data Seam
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
  (if (setq r (sca2d:root-dir))
    (strcat r "\\Config\\" fileName)
    nil
  )
)

(defun sca2d:schema-path (fileName / r)
  (if (setq r (sca2d:root-dir))
    (strcat r "\\Schemas\\" fileName)
    nil
  )
)

(defun sca2d:ui-path (fileName / r)
  (if (setq r (sca2d:root-dir))
    (strcat r "\\UI\\" fileName)
    nil
  )
)

(defun sca2d:script-path (fileName / r)
  (if (setq r (sca2d:root-dir))
    (strcat r "\\Scripts\\" fileName)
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
;;; 2. RUNTIME CONFIGURATION & SCOPED OVERRIDE STACK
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

(defun sca2d:layer-name (roleKey / rec)
  (setq rec (assoc (strcase roleKey) *SCA2D-LAYERS*))
  (if rec (nth 1 rec) (strcat "SCA2D-" (strcase roleKey)))
)

(defun sca2d:ensure-layer (doc roleOrName aci plotP / layName layers layObj colVal)
  (setq layName (if (assoc (strcase roleOrName) *SCA2D-LAYERS*)
                  (sca2d:layer-name roleOrName)
                  roleOrName)
        colVal  (if (and (numberp aci) (>= aci 1) (<= aci 255)) (fix aci) 7))
  (if (not (tblsearch "LAYER" layName))
    (if (and doc (= (type doc) 'VLA-OBJECT))
      (progn
        (setq layers (vla-get-Layers doc)
              layObj (vl-catch-all-apply 'vla-Add (list layers layName)))
        (if (and layObj (not (vl-catch-all-error-p layObj)))
          (progn
            (vl-catch-all-apply 'vla-put-Color (list layObj colVal))
            (vl-catch-all-apply 'vla-put-Plottable
              (list layObj (if plotP :vlax-true :vlax-false)))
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
              '(6 . "Continuous")
              (cons 290 (if plotP 1 0))))
    )
  )
  layName
)

;;; ----------------------------------------------------------------------------
;;; 3. SCHEMA & CONFIG LOADER + HOT RELOADER (SC2D-RELOAD)
;;; ----------------------------------------------------------------------------
(defun sca2d:load-schemas-and-configs ( / )
  ;; Schemas first (pure data)
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_Drawing_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_Cards_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_MaterialHatch_Schema.lsp"))
  (sca2d:safe-load-lsp (sca2d:schema-path "SCA2D_TreeOutliner_Schema.lsp"))
  ;; Configs second (pure data)
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_Layers.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_PaperSizes.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_Settings.lsp"))
  (sca2d:safe-load-lsp (sca2d:config-path "SCA2D_Baseline.lsp"))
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
      (princ (strcat "\n[SC2D-RELOAD] Reloaded " (itoa ok) " module(s), " (itoa err) " error(s)."))
    )
  )
  (princ)
)

(sca2d:load-schemas-and-configs)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[14_SolidCraftA2DProjectorLink/00_SCA2D_Config.lsp] Config & schema loader ready.")
)
(princ)
