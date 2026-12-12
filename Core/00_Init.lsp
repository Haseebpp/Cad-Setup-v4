;;; ==========================================================================
;;; 00_Init.lsp - Core Environment Initialization, Diagnostics & Path Resolvers
;;; Layer   : Core (Level 0)
;;; Exports : stringp, symbolp, fboundp, CadSetup:ResolveRepoFile,
;;;           CadSetup:ResolveUiPath, CadSetup:SyncDotNetDebug
;;; Commands: CAD-SETUP-DEBUG (CS-DEBUG)
;;; ==========================================================================

(vl-load-com)

;; ===========================================================================
;; DIAGNOSTIC VERBOSITY TOGGLE (SYNCS WITH .NET CADSETUP_DEBUG)
;; ===========================================================================

;; Global diagnostic verbosity switch (default: quiet/silent)
(if (null *CadSetup-Debug*)
  (setq *CadSetup-Debug* nil)
)

;; Syncs AutoLISP *CadSetup-Debug* to the .NET process-wide CADSETUP_DEBUG flag
(defun CadSetup:SyncDotNetDebug ()
  (if (fboundp 'CadSetup:NetSetDebug)
    (vl-catch-all-apply 'CadSetup:NetSetDebug (list (if *CadSetup-Debug* 1 0)))
  )
  (princ)
)

;; Command to toggle diagnostic verbosity across AutoLISP and .NET modules
(defun c:CAD-SETUP-DEBUG ()
  (setq *CadSetup-Debug* (not *CadSetup-Debug*))
  (CadSetup:SyncDotNetDebug)
  (if *CadSetup-Debug*
    (princ "\n[CadSetup DEBUG]: Diagnostic mode enabled (AutoLISP + .NET verbose logging ON).")
    (princ "\n[CadSetup DEBUG]: Diagnostic mode disabled (quiet logging ON).")
  )
  (princ)
)
(defun c:CS-DEBUG () (c:CAD-SETUP-DEBUG))

;; ===========================================================================
;; AUTOLISP COMPATIBILITY & REPOSITORY PATH RESOLVERS
;; ===========================================================================

(defun stringp (val)
  (= (type val) 'STR)
)

(defun symbolp (sym)
  (= (type sym) 'SYM)
)

(defun fboundp (sym)
  (and (= (type sym) 'SYM)
       (boundp sym)
       (member (type (vl-symbol-value sym)) '(SUBR USUBR EXRXSUBR)))
)

;; Resolves a file inside a system subdirectory (e.g. "UI", "Database") from the active repo root.
(defun CadSetup:ResolveRepoFile (subDir fileName / baseDir candidate)
  (cond
    ((and (fboundp 'CadSetup:GetDir)
          (setq baseDir (CadSetup:GetDir))
          (setq candidate (strcat baseDir "\\" subDir "\\" fileName))
          (findfile candidate))
     candidate)
    ((setq candidate (findfile fileName))
     candidate)
    ((setq candidate (findfile (strcat subDir "\\" fileName)))
     candidate)
    (T nil)
  )
)

;; Resolves a DCL or UI resource inside UI/.
(defun CadSetup:ResolveUiPath (fileName)
  (CadSetup:ResolveRepoFile "UI" fileName)
)

(if *CadSetup-Debug*
  (princ "\n[Core/00_Init.lsp] Core environment & diagnostic utilities initialized.")
)
(princ)
