;;; ==========================================================================
;;; 12_Editor-Macros.lsp - Multi-Step Drafting Macros & Session Exit Engine
;;; Layer    : Commands (Priority 12)
;;; Author   : Haseeb
;;; Purpose  : Multi-action transform/polyline macros with atomic undo and
;;;            smart step-out / cascade session cleanup (RefEdit, BEDIT, IB,
;;;            KB, GIS, Object/Layer Isolation, Viewports, RefEdit-safe Save).
;;; Requires : Core\00_Init.lsp, Core\01_Undo-Manager.lsp, Helpers\Help_Strings.lsp
;;; ==========================================================================

(vl-load-com)

;; O(1) session flags for Object Isolate/Hide (IS/HO) and Layer Isolate (LI/LU)
(if (not (boundp '*CadSetup-ObjIso-Active*)) (setq *CadSetup-ObjIso-Active* nil))
(if (not (boundp '*CadSetup-LayIso-Active*)) (setq *CadSetup-LayIso-Active* nil))

;;; --------------------------------------------------------------------------
;;; 1. TRANSFORM & DRAW-ORDER MULTI-ACTION MACROS
;;; --------------------------------------------------------------------------

;; ROR : Rotate by Reference angle
(defun c:ROR (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[ROR] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.ROTATE" ss "" pause "_R")
      (while (> (getvar 'cmdactive) 0)
        (command pause)
      )
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;; SCR : Scale by Reference length
(defun c:SCR (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[SCR] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.SCALE" ss "" pause "_R")
      (while (> (getvar 'cmdactive) 0)
        (command pause)
      )
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;; BF : Draw Order - Bring to absolute Front
(defun c:BF (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[BF] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.DRAWORDER" ss "" "_F")
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;; BB : Draw Order - Send to absolute Back
(defun c:BB (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[BB] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.DRAWORDER" ss "" "_B")
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;; ME : Mirror and erase source objects
(defun c:ME (/ *error* ss p1 p2)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[ME] Error: " msg))
    )
    (princ)
  )
  (if (and (setq ss (ssget))
           (setq p1 (getpoint "\nSpecify 1st point of mirror axis: "))
           (setq p2 (getpoint p1 "\nSpecify 2nd point of mirror axis: ")))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.MIRROR" ss "" p1 p2 "_Y")
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 2. MODIFY, CORNERS & POLYLINE MACROS
;;; --------------------------------------------------------------------------

;; BR1 : Split curve at a single pick point
(defun c:BR1 (/ *error*)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[BR1] Error: " msg))
    )
    (princ)
  )
  (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (if (vl-cmdf "_.BREAKATPOINT")
    (command "_.BREAKATPOINT")
    (progn (initcommandversion) (command "_.BREAKATPOINT"))
  )
  (while (> (getvar 'cmdactive) 0)
    (command pause)
  )
  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (princ)
)

;; FF : Fillet with Radius 0 (clean sharp corner join)
(defun c:FF ( / *error* )
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[FF] Error: " msg))
    )
    (princ)
  )
  (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (setvar "FILLETRAD" 0.0)
  (command "_.FILLET")
  (while (> (getvar 'cmdactive) 0)
    (command pause)
  )
  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (princ)
)

;; CC : Chamfer with 0x0 distances
(defun c:CC ( / *error* )
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[CC] Error: " msg))
    )
    (princ)
  )
  (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (setvar "CHAMFERA" 0.0)
  (setvar "CHAMFERB" 0.0)
  (command "_.CHAMFER")
  (while (> (getvar 'cmdactive) 0)
    (command pause)
  )
  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (princ)
)

;; JJ : Batch convert & join lines/arcs to 2D Polyline
(defun c:JJ (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[JJ] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget '((0 . "LINE,ARC,*POLYLINE"))))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (if (= (getvar "PEDITACCEPT") 1)
        (command "_.pedit" "_M" ss "" "_J" 0.0 "")
        (command "_.pedit" "_M" ss "" "_Y" "_J" 0.0 ""))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;; PC : Batch force Close polyline contours
(defun c:PC (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[PC] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget '((0 . "*POLYLINE"))))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.pedit" "_M" ss "" "_C" "")
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;; PO : Batch force Open polyline contours
(defun c:PO (/ *error* ss)
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[PO] Error: " msg))
    )
    (princ)
  )
  (if (setq ss (ssget '((0 . "*POLYLINE"))))
    (progn
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (command "_.pedit" "_M" ss "" "_O" "")
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
    )
  )
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 3. SELECTION, ISOLATION & SESSION EXIT ENGINE (SS, IS, HO, UN, UNA)
;;; --------------------------------------------------------------------------

;; SS : Select Similar (if objects selected) or restore Previous selection
(defun c:SS ( / ssP)
  (initcommandversion)
  (if (ssget "_I")
    (command "_.SELECTSIMILAR")
    (if (setq ssP (ssget "_P"))
      (sssetfirst nil ssP)
      (command "_.SELECTSIMILAR")
    )
  )
  (princ)
)

(defun c:IS ()
  (initcommandversion)
  (setq *CadSetup-ObjIso-Active* T)
  (command "_.ISOLATEOBJECTS")
  (princ)
)

(defun c:HO ()
  (initcommandversion)
  (setq *CadSetup-ObjIso-Active* T)
  (command "_.HIDEOBJECTS")
  (princ)
)

;; CadSetup:CloseActiveEditor - Single-pass silent save & close for RefEdit, Block Editor, or IB.
;; Returns (T statusMsg), (nil errMsg), or nil when no editor is active.
(defun CadSetup:CloseActiveEditor ( / refName refRes ok )
  (setq refName (getvar "REFEDITNAME"))
  (cond
    ;; 1. Active RefEdit session (blocks and external Xrefs, plus IB -REFEDIT stack)
    ((and refName (/= refName ""))
     (if (and (fboundp 'CadSetup:NetRefIbIsHideRest) (CadSetup:NetRefIbIsHideRest))
       (command "_.UNISOLATEOBJECTS")
     )
     (if (fboundp 'CadSetup:NetRefIbBeforeClose)
       (CadSetup:NetRefIbBeforeClose)
     )
     (sssetfirst nil nil)
     (setvar "EXPERT" 5)
     (command "_.refclose" "_S")
     (while (> (getvar "CMDACTIVE") 0)
       (command "_Y")
     )
     (if (= (getvar "REFEDITNAME") "")
       (if (and (fboundp 'CadSetup:NetRefIbAfterCloseOne)
                (setq refRes (CadSetup:NetRefIbAfterCloseOne)))
         (if (= (car refRes) "REOPEN")
           (progn
             (setq ok (if (fboundp 'CadSetup:RefIbOpenFromParams)
                        (CadSetup:RefIbOpenFromParams refRes T)
                        nil))
             (if ok
               (list T (strcat "IB stepped back -> L" (itoa (nth 8 refRes)) " \"" (nth 5 refRes) "\" (" (nth 7 refRes) ")"))
               (list nil (strcat "Failed to reopen parent block \"" (nth 5 refRes) "\""))
             )
           )
           (list T (strcat "IB saved & closed \"" (cadr refRes) "\" to Root"))
         )
         (list T "RefEdit saved & closed")
       )
       (list nil "Failed to close active RefEdit session")
     )
    )

    ;; 2. Active Block Editor session (BEDIT)
    ((and (getvar "BLOCKEDITOR") (= (getvar "BLOCKEDITOR") 1))
     (sssetfirst nil nil)
     (setvar "EXPERT" 5)
     (command "._BCLOSE")
     (if (> (getvar "CMDACTIVE") 0)
       (command "_Yes")
     )
     (if (= (getvar "BLOCKEDITOR") 1)
       (command "._BCLOSE" "_Yes")
     )
     (if (/= (getvar "BLOCKEDITOR") 1)
       (if (and (fboundp 'CadSetup:NetRefIbResumeBedit)
                (setq refRes (CadSetup:NetRefIbResumeBedit)))
         (progn
           (setq ok (if (fboundp 'CadSetup:RefIbOpenFromParams)
                      (CadSetup:RefIbOpenFromParams refRes T)
                      nil))
           (if ok
             (list T (strcat "Block Editor saved & closed -> IB L" (itoa (nth 8 refRes)) " \"" (nth 5 refRes) "\" (" (nth 7 refRes) ")"))
             (list nil (strcat "Block Editor closed, failed to resume IB \"" (nth 5 refRes) "\""))
           )
         )
         (list T "Block Editor saved & closed")
       )
       (list nil "Failed to close Block Editor")
     )
    )

    (T nil)
  )
)

;; CadSetup:ClearIsolations - O(1) isolation cleanup (zero ssget "_X" or layer-table scans).
;; Returns (handledFlag actionLabelsList).
(defun CadSetup:ClearIsolations (cascade / actions hadGis hadObjIso hadLayIso)
  (setq hadObjIso *CadSetup-ObjIso-Active*
        hadLayIso *CadSetup-LayIso-Active*)

  ;; 1. Group Isolate Session (GUN already calls UNISOLATEOBJECTS internally)
  (if (and (boundp '*CadSetup-GIS-Session*) *CadSetup-GIS-Session* (boundp 'c:GUN))
    (progn
      (setq hadGis T
            *CadSetup-ObjIso-Active* nil)
      (c:GUN)
      (if (not *CadSetup-GIS-Session*)
        (setq actions (append actions (list "GIS regrouped")))
      )
    )
    ;; 2. Standard Object Unisolate (instant C++ pointer check in AutoCAD; skipped if GUN already ran)
    (progn
      (setq *CadSetup-ObjIso-Active* nil)
      (command "_.UNISOLATEOBJECTS")
      (if hadObjIso
        (setq actions (append actions (list "Objects unisolated")))
      )
    )
  )

  ;; 3. Layer Unisolate (only invoked when LI was used or in UNA cascade mode)
  (if (or hadLayIso cascade)
    (progn
      (setq *CadSetup-LayIso-Active* nil)
      (command "_.LAYUNISO")
      (if hadLayIso
        (setq actions (append actions (list "Layers unisolated")))
      )
    )
  )

  (list (or hadGis hadObjIso hadLayIso) actions)
)

;; CadSetup:ExitViewport - Minimizes VPMAX and exits floating viewport to Paper Space.
(defun CadSetup:ExitViewport ( / actions )
  (if (and (getvar "VPMAXSTATE") (= (getvar "VPMAXSTATE") 1))
    (progn
      (command "_.VPMIN")
      (setq actions (append actions (list "Viewport minimized")))
    )
  )
  (if (and (= (getvar "TILEMODE") 0) (> (getvar "CVPORT") 1))
    (progn
      (command "_.PSPACE")
      (setq actions (append actions (list "Exited to Paper Space")))
    )
  )
  actions
)

;; CadSetup:RunUnisolate - Core runner for UN (step-out) and UNA (cascade to root).
(defun CadSetup:RunUnisolate (cascade / *error* tag oldCmd oldExp edRes ibActive innerIso aborted
                                        kbRes kbHandled isoRes isoHandled isoActions vpActions summary)
  (setq tag (if cascade "UNA" "UN"))

  (defun *error* (msg)
    (if oldExp (setvar "EXPERT" oldExp))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[" tag "] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO")
        oldExp (getvar "EXPERT"))
  (setvar "CMDECHO" 0)

  (setq ibActive (/= (getvar "REFEDITNAME") ""))
  (setq innerIso (or *CadSetup-ObjIso-Active*
                     (and (boundp '*CadSetup-GIS-Session*) *CadSetup-GIS-Session*)))

  (cond
    ;; Cascade Mode (UNA)
    (cascade
     (if (fboundp 'CadSetup:NetRefIbPrepareExitAll)
       (CadSetup:NetRefIbPrepareExitAll)
     )
     (if (or (/= (getvar "REFEDITNAME") "")
             (and (getvar "BLOCKEDITOR") (= (getvar "BLOCKEDITOR") 1)))
       (progn
         (setq edRes (CadSetup:CloseActiveEditor))
         (if (fboundp 'CadSetup:NetRefIbFinishBeditExitAll)
           (CadSetup:NetRefIbFinishBeditExitAll)
         )
         (if edRes
           (if (car edRes)
             (setq summary (append summary (list (cadr edRes))))
             (progn (setq aborted T) (princ (strcat "\n[" tag "] " (cadr edRes) ".")))
           )
         )
       )
     )

     (if (and (not aborted)
              (fboundp 'CadSetup:KbHasStack)
              (CadSetup:KbHasStack)
              (fboundp 'CadSetup:KbSaveOne))
       (progn
         (cond
           ((and (boundp '*CadSetup-GIS-Session*) *CadSetup-GIS-Session* (boundp 'c:GUN))
            (setq *CadSetup-ObjIso-Active* nil)
            (c:GUN)
            (if (not *CadSetup-GIS-Session*)
              (setq summary (append summary (list "GIS regrouped")))
            )
           )
           (*CadSetup-ObjIso-Active*
            (setq *CadSetup-ObjIso-Active* nil)
            (command "_.UNISOLATEOBJECTS")
            (setq summary (append summary (list "Objects unisolated")))
           )
         )
         (while (and (not aborted) (CadSetup:KbHasStack))
           (setq kbRes (CadSetup:KbSaveOne))
           (if kbRes
             (if (car kbRes)
               (setq summary (append summary (list (cadr kbRes))))
               (progn
                 (setq aborted T)
                 (princ (strcat "\n[" tag "] " (cadr kbRes) "."))
               )
             )
             (setq aborted T)
           )
         )
       )
     )

     (if (not aborted)
       (progn
         (setq isoRes     (CadSetup:ClearIsolations T)
               isoHandled (car isoRes)
               isoActions (cadr isoRes))
         (if isoActions (setq summary (append summary isoActions)))
       )
     )

     (if (not aborted)
       (progn
         (setq vpActions (CadSetup:ExitViewport))
         (if vpActions (setq summary (append summary vpActions)))
       )
     )
    )

    ;; Step-Out Mode (UN): 1 level per press
    (T
     (if (and ibActive innerIso)
       (progn
         (setq isoRes     (CadSetup:ClearIsolations nil)
               isoHandled (car isoRes)
               isoActions (cadr isoRes))
         (if isoActions (setq summary (append summary isoActions)))
       )
       (progn
         (setq edRes (CadSetup:CloseActiveEditor))
         (if edRes
           (if (car edRes)
             (setq summary (append summary (list (cadr edRes))))
             (progn
               (setq aborted T)
               (princ (strcat "\n[" tag "] " (cadr edRes) "."))
             )
           )
         )

         (if (and (not aborted)
                  (null edRes)
                  (fboundp 'CadSetup:KbHasStack)
                  (CadSetup:KbHasStack)
                  (fboundp 'CadSetup:KbSaveOne))
           (if innerIso
             (progn
               (setq isoRes     (CadSetup:ClearIsolations nil)
                     isoHandled (car isoRes)
                     isoActions (cadr isoRes))
               (if isoActions (setq summary (append summary isoActions)))
               (setq kbHandled T)
             )
             (progn
               (setq kbRes (CadSetup:KbSaveOne))
               (if kbRes
                 (if (car kbRes)
                   (progn
                     (setq summary (append summary (list (cadr kbRes))))
                     (setq kbHandled T)
                   )
                   (progn
                     (setq aborted T)
                     (princ (strcat "\n[" tag "] " (cadr kbRes) "."))
                   )
                 )
               )
             )
           )
         )

         (if (and (not aborted) (null edRes) (not kbHandled))
           (progn
             (setq isoRes     (CadSetup:ClearIsolations nil)
                   isoHandled (car isoRes)
                   isoActions (cadr isoRes))
             (if isoActions
               (setq summary (append summary isoActions))
             )
           )
         )

         (if (and (not aborted) (null edRes) (not kbHandled) (not isoHandled))
           (progn
             (setq vpActions (CadSetup:ExitViewport))
             (if vpActions
               (setq summary (append summary vpActions))
             )
           )
         )
       )
     )
    )
  )

  (setvar "EXPERT" oldExp)
  (setvar "CMDECHO" oldCmd)

  (if (not aborted)
    (cond
      (summary
        (princ (strcat "\n[" tag "] " (CadSetup:JoinStrings " -> " summary) "."))
      )
      ((not isoHandled)
        (princ (strcat "\n[" tag "] Unisolated / at root canvas."))
      )
    )
  )
  (princ)
)

;; UN  -> Smart Step-Out Unisolate
(defun c:UN () (CadSetup:RunUnisolate nil))

;; UNA -> Smart Cascade Unisolate All
(defun c:UNA () (CadSetup:RunUnisolate T))

;;; --------------------------------------------------------------------------
;;; 4. SMART DIMENSION & REFEDIT-SAFE FILE SAVE (DD, QS, SVC)
;;; --------------------------------------------------------------------------

;; DD -> Smart Dim: DIMCONTINUE (1 dim selected, sets style), QDIM (other selection), or modern DIM (none)
(defun c:DD ( / *error* ss ent ed dimStyle doc dsObj annoScales pt dimPick )
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[DD] Error: " msg))
    )
    (princ)
  )
  (setq ss (ssget "_I"))
  (cond
    ((and ss
          (= (sslength ss) 1)
          (setq ent (ssname ss 0))
          (setq ed (entget ent))
          (= (cdr (assoc 0 ed)) "DIMENSION"))
     (setq dimStyle (cdr (assoc 3 ed)))
     (if dimStyle
       (progn
         (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
         (if (not (vl-catch-all-error-p
                    (setq dsObj (vl-catch-all-apply 'vla-Item (list (vla-get-DimStyles doc) dimStyle)))))
           (vl-catch-all-apply 'vla-put-ActiveDimStyle (list doc dsObj))
         )
       )
     )
     (if (and (fboundp 'CadSetup:GetEntityAnnoScales) (fboundp 'CadSetup:SetAnnoScale))
       (if (setq annoScales (CadSetup:GetEntityAnnoScales ent))
         (if (not (vl-some '(lambda (s) (= (strcase s) (strcase (getvar "CANNOSCALE")))) annoScales))
           (CadSetup:SetAnnoScale (car annoScales))
         )
       )
     )
     (sssetfirst nil nil)
     (setq pt (cdr (assoc 10 ed)))
     (setq dimPick (if pt (list ent (trans pt 0 1)) ent))
     (initcommandversion)
     (command "_.DIMCONTINUE" "")
     (if (> (getvar "CMDACTIVE") 0)
       (command dimPick)
       (progn
         (initcommandversion)
         (command "_.DIMCONTINUE" dimPick)
       )
     )
    )
    (ss
     (initcommandversion)
     (command "_.QDIM")
    )
    (T
     (initcommandversion)
     (command "_.DIM")
    )
  )
  (princ)
)

;; Helper: Seamlessly run QSAVE / SAVEASCOPY while inside an IB -REFEDIT or KB in-place stack
(defun CadSetup:RunSaveInRefEdit ( cmdName pureSave / *error* oldCmd oldExp prepRes refRes rehide ok resumeNow
                                                      kbSaveRes kbAborted kbMsgs item )
  (defun resumeNow ( / r okRes )
    (if (and (= (getvar "REFEDITNAME") "")
             (fboundp 'CadSetup:NetRefIbAfterSaveCmd)
             (setq r (CadSetup:NetRefIbAfterSaveCmd)))
      (progn
        (setq okRes (if (fboundp 'CadSetup:RefIbOpenFromParams)
                      (CadSetup:RefIbOpenFromParams r T)
                      nil))
        (if okRes
          (princ (strcat "\n[IB] Saved & resumed \"" (nth 5 r) "\" (" (nth 7 r) ")."))
          (princ "\n[IB] Could not automatically reopen -REFEDIT stack.")
        )
      )
    )
  )

  (defun *error* (msg)
    (if (and prepRes (= (getvar "REFEDITNAME") ""))
      (vl-catch-all-apply 'resumeNow nil)
    )
    (if oldExp (setvar "EXPERT" oldExp))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*,*break*")))
      (princ (strcat "\n[Save] Error: " msg))
    )
    (princ)
  )

  ;; Auto-commit any active KB in-place block editing stack so the saved DWG has no loose geometry
  (setq kbAborted nil
        kbMsgs    nil)
  (if (and (fboundp 'CadSetup:KbHasStack)
           (CadSetup:KbHasStack)
           (fboundp 'CadSetup:KbSaveAll))
    (progn
      (setq kbSaveRes (CadSetup:KbSaveAll))
      (foreach item kbSaveRes
        (if (car item)
          (setq kbMsgs (append kbMsgs (list (cadr item))))
          (progn
            (setq kbAborted T)
            (princ (strcat "\n[KB] Save aborted: " (cadr item) "."))
          )
        )
      )
      (if (and (not kbAborted) kbMsgs)
        (princ (strcat "\n[KB] Auto-committed before save: " (CadSetup:JoinStrings " -> " kbMsgs) "."))
      )
    )
  )

  (if (not kbAborted)
    (if (and (/= (getvar "REFEDITNAME") "")
             (fboundp 'CadSetup:NetRefIbPrepareSave)
             (setq prepRes (CadSetup:NetRefIbPrepareSave (if pureSave 1 0))))
      (progn
        (setq oldCmd (getvar "CMDECHO")
              oldExp (getvar "EXPERT")
              rehide (cadr prepRes))
        (setvar "CMDECHO" 0)
        (setvar "EXPERT" 5)
        (if rehide (command "_.UNISOLATEOBJECTS"))
        (sssetfirst nil nil)
        (command "_.refclose" "_S")
        (while (> (getvar "CMDACTIVE") 0)
          (command "_Y")
        )
        (if (= (getvar "REFEDITNAME") "")
          (progn
            (initcommandversion)
            (command cmdName)
            (resumeNow)
          )
          (princ "\n[IB] Save aborted: failed to temporarily close active -REFEDIT.")
        )
        (setvar "EXPERT" oldExp)
        (setvar "CMDECHO" oldCmd)
      )
      (progn
        (initcommandversion)
        (command cmdName)
      )
    )
  )
)

(defun c:QS  () (CadSetup:RunSaveInRefEdit "_.QSAVE" T)      (princ)) ; QS  -> Quick Save (suspended -REFEDIT safe)
(defun c:SVC () (CadSetup:RunSaveInRefEdit "_.SAVEASCOPY" nil) (princ)) ; SVC -> Save incremental copy without changing active drawing

(if *CadSetup-Debug*
  (princ "\n[12_Editor-Macros.lsp] Multi-step drafting macros & session exit engine loaded.")
)
(princ)
