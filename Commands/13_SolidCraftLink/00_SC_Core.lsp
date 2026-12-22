;;; ============================================================================
;;; 00_SC_Core.lsp - SolidCraft Live-Link Core Utilities & XRecord Helpers
;;; Suite  : Cad-Setup-v4 / Commands\13_SolidCraftLink
;;; Role   : Shared helpers for direct .sc/.solidcraft export, link inspection,
;;;          and integration with Auto2DProjector (A2S / A2S-SYNC / SC-*)
;;; ============================================================================

(vl-load-com)

;; Return root folder of Commands\13_SolidCraftLink (no trailing slash), or nil
(defun sc:module-dir ( / baseDir cand)
  (if (and (fboundp 'CadSetup:GetDir)
           (setq baseDir (CadSetup:GetDir))
           (vl-file-directory-p (setq cand (strcat baseDir "\\Commands\\13_SolidCraftLink"))))
    cand
    nil
  )
)

;; Resolve Export-SolidCraft.ps1 full path
(defun sc:export-script-path ( / modDir cand)
  (if (and (setq modDir (sc:module-dir))
           (setq cand (strcat modDir "\\Scripts\\Export-SolidCraft.ps1"))
           (findfile cand))
    cand
    nil
  )
)

;; Resolve sc_export_recipe.json full path
(defun sc:recipe-path ( / modDir cand)
  (if (and (setq modDir (sc:module-dir))
           (setq cand (strcat modDir "\\Config\\sc_export_recipe.json"))
           (findfile cand))
    cand
    nil
  )
)

;; Sync optional *CadSetup-SolidCraft-Cli* setting & Export-SolidCraft.ps1 path to .NET
(defun sc:sync-cli-setting ( / cliVal scriptPath)
  (if (and (boundp '*CadSetup-SolidCraft-Cli*)
           (= (type *CadSetup-SolidCraft-Cli*) 'STR)
           (> (strlen *CadSetup-SolidCraft-Cli*) 0))
    (setq cliVal *CadSetup-SolidCraft-Cli*)
    (setq cliVal "")
  )
  (if (fboundp 'CadSetup:ScSetCliPath)
    (vl-catch-all-apply 'CadSetup:ScSetCliPath (list cliVal))
  )
  (setq scriptPath (sc:export-script-path))
  (if (and scriptPath (fboundp 'CadSetup:ScSetScriptPath))
    (vl-catch-all-apply 'CadSetup:ScSetScriptPath (list scriptPath))
  )
  cliVal
)

;; Returns T when filePath has a .sc or .solidcraft extension
(defun sc:is-solidcraft-file-p (filePath / ext)
  (if (and (= (type filePath) 'STR) (> (strlen filePath) 0))
    (progn
      (setq ext (strcase (vl-filename-extension filePath)))
      (or (= ext ".SC") (= ext ".SOLIDCRAFT"))
    )
    nil
  )
)

;; Open SolidCraft file picker (.sc / .solidcraft), falling back to getfiled
(defun sc:pick-sc-file (title defaultPathOrDir / res defArg)
  (setq defArg (if (and defaultPathOrDir (= (type defaultPathOrDir) 'STR)) defaultPathOrDir ""))
  (if (fboundp 'CadSetup:ScPickFile)
    (progn
      (setq res (vl-catch-all-apply 'CadSetup:ScPickFile (list title defArg)))
      (cond
        ((vl-catch-all-error-p res)
          (getfiled title defArg "sc;solidcraft" 0)
        )
        ((and (= (type res) 'STR) (> (strlen res) 0))
          res
        )
        (T nil)
      )
    )
    (getfiled title defArg "sc;solidcraft" 0)
  )
)

;; Read A2D_SC_LINK XRecord from a BlockReference handle.
;; Returns alist: ((source . ...) (step . ...) (json . ...) (hash . ...) (version . ...) (synced . ...)) or nil
(defun sc:read-link (handleStr / netRes en vlaObj hasDict extDict extEnt rec src)
  (if (and (= (type handleStr) 'STR) (> (strlen handleStr) 0)
           (not (wcmatch handleStr "GRP_*")))
    (cond
      ((and (fboundp 'CadSetup:ScReadLink)
            (setq netRes (vl-catch-all-apply 'CadSetup:ScReadLink (list handleStr)))
            (not (vl-catch-all-error-p netRes))
            (listp netRes)
            (>= (length netRes) 6))
        (list (cons 'source  (nth 0 netRes))
              (cons 'step    (nth 1 netRes))
              (cons 'json    (nth 2 netRes))
              (cons 'hash    (nth 3 netRes))
              (cons 'version (nth 4 netRes))
              (cons 'synced  (nth 5 netRes)))
      )
      ((setq en (handent handleStr))
        (setq vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
        (if (and vlaObj (not (vl-catch-all-error-p vlaObj)) (not (vlax-erased-p vlaObj)))
          (progn
            (setq hasDict (vl-catch-all-apply 'vla-get-HasExtensionDictionary (list vlaObj)))
            (if (= hasDict :vlax-true)
              (progn
                (setq extDict (vl-catch-all-apply 'vla-GetExtensionDictionary (list vlaObj)))
                (if (and extDict (not (vl-catch-all-error-p extDict)))
                  (progn
                    (setq extEnt (vl-catch-all-apply 'vlax-vla-object->ename (list extDict)))
                    (if (and extEnt (not (vl-catch-all-error-p extEnt))
                             (setq rec (dictsearch extEnt "A2D_SC_LINK"))
                             (setq src (cdr (assoc 1 rec)))
                             (> (strlen src) 0))
                      (list (cons 'source  src)
                            (cons 'step    (if (cdr (assoc 2 rec)) (cdr (assoc 2 rec)) ""))
                            (cons 'json    (if (cdr (assoc 3 rec)) (cdr (assoc 3 rec)) ""))
                            (cons 'hash    (if (cdr (assoc 4 rec)) (cdr (assoc 4 rec)) ""))
                            (cons 'version (if (cdr (assoc 5 rec)) (cdr (assoc 5 rec)) ""))
                            (cons 'synced  (if (cdr (assoc 6 rec)) (cdr (assoc 6 rec)) "")))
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
      (T nil)
    )
    nil
  )
)

;; Collect all Model Space INSERTs linked to a SolidCraft (.sc / .solidcraft) file.
;; Checks both A2D_SC_LINK and A2D_STEP_LINK (when A2D_STEP_LINK points to .sc/.solidcraft).
;; Returns list of alists: ((handle . ...) (name . ...) (source . ...) (json . ...) (staged . T/nil))
(defun sc:collect-linked-blocks ( / ss i ent vlaObj h blkName scLink stepLink srcPath jsonPath
                                    stagedOwners stagedP res)
  (setq stagedOwners (if (fboundp 'stage:collect-staged-owners) (stage:collect-staged-owners) nil)
        ss           (ssget "_X" '((0 . "INSERT") (410 . "Model")))
        res          nil)
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (and vlaObj (not (vl-catch-all-error-p vlaObj)) (not (vlax-erased-p vlaObj)))
          (progn
            (setq h        (vla-get-Handle vlaObj)
                  scLink   (sc:read-link h)
                  stepLink (if (fboundp 'stage:read-step-link) (stage:read-step-link h) nil)
                  srcPath  (cond
                             ((and scLink (cdr (assoc 'source scLink))) (cdr (assoc 'source scLink)))
                             ((and stepLink (sc:is-solidcraft-file-p (cdr (assoc 'path stepLink))))
                              (cdr (assoc 'path stepLink)))
                             (T nil)))
            (if srcPath
              (progn
                (setq blkName  (vl-catch-all-apply 'vla-get-EffectiveName (list vlaObj))
                      blkName  (if (or (vl-catch-all-error-p blkName) (not (stringp blkName)))
                                 (vla-get-Name vlaObj)
                                 blkName)
                      jsonPath (if (and scLink (cdr (assoc 'json scLink)) (> (strlen (cdr (assoc 'json scLink))) 0))
                                 (cdr (assoc 'json scLink))
                                 (strcat (vl-filename-directory srcPath) "\\" (vl-filename-base srcPath) ".sc.json"))
                      stagedP  (not (null (assoc h stagedOwners))))
                (setq res (cons (list (cons 'handle  h)
                                      (cons 'name    blkName)
                                      (cons 'source  srcPath)
                                      (cons 'json    jsonPath)
                                      (cons 'staged  stagedP)
                                      (cons 'sc-link scLink))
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

;; Resolve a SolidCraft-linked block from PickFirst, single linked block, or interactive entsel.
;; Also accepts clicking any A2D-STAGE gizmo/card belonging to a SolidCraft-linked assembly.
(defun sc:pick-linked-block (promptMsg / linked ssPick ent vlaObj meta own hit es)
  (setq linked (sc:collect-linked-blocks)
        hit    nil)
  (cond
    ((null linked) nil)
    ((= (length linked) 1) (car linked))
    (T
      ;; Check PickFirst selection first
      (setq ssPick (ssget "_I"))
      (if (and ssPick (= (sslength ssPick) 1))
        (progn
          (setq ent    (ssname ssPick 0)
                vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
          (if (and vlaObj (not (vl-catch-all-error-p vlaObj)))
            (progn
              (setq meta (if (fboundp 'stage:read-meta) (stage:read-meta vlaObj) nil)
                    own  (if meta (cdr (assoc 'owner meta)) (vla-get-Handle vlaObj)))
              (foreach item linked
                (if (= (cdr (assoc 'handle item)) own) (setq hit item))
              )
            )
          )
        )
      )
      (while (null hit)
        (setq es (entsel promptMsg))
        (if (null es)
          (setq hit 'CANCEL)
          (progn
            (setq ent    (car es)
                  vlaObj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (and vlaObj (not (vl-catch-all-error-p vlaObj)))
              (progn
                (setq meta (if (fboundp 'stage:read-meta) (stage:read-meta vlaObj) nil)
                      own  (if meta (cdr (assoc 'owner meta)) (vla-get-Handle vlaObj)))
                (foreach item linked
                  (if (= (cdr (assoc 'handle item)) own) (setq hit item))
                )
                (if (null hit)
                  (princ "\n  [SC-LINK] Picked entity is not linked to a SolidCraft file.")
                )
              )
            )
          )
        )
      )
      (if (eq hit 'CANCEL) nil hit)
    )
  )
)

;; Sync CLI override on load
(sc:sync-cli-setting)

(if (and (boundp '*CadSetup-Debug*) *CadSetup-Debug*)
  (princ "\n[13_SolidCraftLink/00_SC_Core.lsp] SolidCraft Live-Link core loaded.")
)
(princ)
