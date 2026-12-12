;;; ==========================================================================
;;; Command_Template.lsp - Standard Cad-Setup-v4 Command Scaffolds
;;; Layer   : Commands (Level 3)
;;; Purpose : Copy either Pattern A (Batch/Data) or Pattern B (Interactive)
;;;           into a new file under Commands\ and add short aliases in
;;;           Commands\99_Aliases.lsp.
;;; Requires: Core\00_Init.lsp, Core\01_Undo-Manager.lsp
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; PATTERN A: Non-Interactive / Batch Execution (Data Processing)
;;; Use when transforming pre-selected entities or running atomic database edits
;;; without interactive (command ... pause) loops.
;;; --------------------------------------------------------------------------
(defun c:MYBATCHCMD ( / *error* oldCmd ss i ent )
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[MYBATCHCMD] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho))
  (setvar 'cmdecho 0)
  (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

  (princ "\nSelect objects to process: ")
  (if (setq ss (ssget))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i)
              i   (1+ i))
        ;; Process entity safely via Helpers/ functions
      )
      (princ (strcat "\n[MYBATCHCMD] Processed " (itoa (sslength ss)) " object(s)."))
    )
    (princ "\n[MYBATCHCMD] Nothing selected.")
  )

  (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (setvar 'cmdecho oldCmd)
  (princ)
)

;;; --------------------------------------------------------------------------
;;; PATTERN B: Interactive Pause Loop (Drafting Assistance)
;;; Use when switching active layer/sysvars temporarily while the user draws
;;; interactively with an AutoCAD command.
;;; --------------------------------------------------------------------------
(defun c:MYDRAWCMD ( / *error* oldCmd oldLay targetLay )
  (defun *error* (msg)
    (if oldLay (vl-catch-all-apply 'setvar (list 'clayer oldLay)))
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (fboundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[MYDRAWCMD] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd    (getvar 'cmdecho)
        oldLay    (getvar 'clayer)
        targetLay "R-ANNO-VISB")
  (setvar 'cmdecho 0)
  (if (fboundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

  (if (fboundp 'CadSetup:EnsureLayerFromDb)
    (CadSetup:EnsureLayerFromDb targetLay)
  )
  (if (tblsearch "LAYER" targetLay)
    (setvar 'clayer targetLay)
  )

  (command "_.PLINE")
  (while (> (getvar 'cmdactive) 0)
    (command pause)
  )

  (if oldLay (vl-catch-all-apply 'setvar (list 'clayer oldLay)))
  (if (fboundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (setvar 'cmdecho oldCmd)
  (princ)
)

(princ)
