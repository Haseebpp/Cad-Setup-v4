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

;; AC : Continue tangent arc from last curve or [Select/Undo] (DIMCONTINUE-style)
(defun c:AC ( / *error* oldCmd undoStarted acGetEnd acSelectBase
                lastEnt baseData basePtWcs tanWcs baseUcs dirUcs
                ans ptUcs prevEnt newEnt history
                dx dy ux uy cross )
  (setq oldCmd      (getvar "CMDECHO")
        undoStarted nil
        history     nil)

  (defun *error* (msg)
    (if undoStarted (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset)))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[AC] Error: " msg))
    )
    (princ)
  )

  ;; Helper: extract (basePtWcs tanDirWcs) from ARC/LINE/open LWPOLYLINE/POLYLINE
  (defun acGetEnd (ent pickUcs / ed etype closedVal startPt endPt pickWcs cpWcs
                                 isStart pParam deriv mag)
    (if (and ent (setq ed (entget ent)))
      (progn
        (setq etype (cdr (assoc 0 ed)))
        (if (member etype '("ARC" "LINE" "LWPOLYLINE" "POLYLINE"))
          (progn
            (setq closedVal
              (if (member etype '("LWPOLYLINE" "POLYLINE"))
                (vl-catch-all-apply 'vlax-curve-isClosed (list ent))
                nil
              )
            )
            (if (and (not (vl-catch-all-error-p closedVal)) closedVal)
              nil
              (progn
                (setq startPt (vl-catch-all-apply 'vlax-curve-getStartPoint (list ent))
                      endPt   (vl-catch-all-apply 'vlax-curve-getEndPoint   (list ent)))
                (if (and (not (vl-catch-all-error-p startPt))
                         (not (vl-catch-all-error-p endPt))
                         startPt endPt)
                  (progn
                    (if pickUcs
                      (progn
                        (setq pickWcs (trans pickUcs 1 0)
                              cpWcs   (vlax-curve-getClosestPointTo ent pickWcs))
                        (setq isStart (< (distance cpWcs startPt) (distance cpWcs endPt)))
                      )
                      (setq isStart nil)
                    )
                    (if isStart
                      (setq pParam (vlax-curve-getStartParam ent)
                            deriv  (vlax-curve-getFirstDeriv ent pParam)
                            deriv  (list (- (car deriv)) (- (cadr deriv)) (- (caddr deriv))))
                      (setq pParam (vlax-curve-getEndParam ent)
                            deriv  (vlax-curve-getFirstDeriv ent pParam))
                    )
                    (setq mag (sqrt (+ (* (car deriv) (car deriv))
                                       (* (cadr deriv) (cadr deriv))
                                       (* (caddr deriv) (caddr deriv)))))
                    (if (> mag 1e-9)
                      (list (if isStart startPt endPt)
                            (list (/ (car deriv) mag)
                                  (/ (cadr deriv) mag)
                                  (/ (caddr deriv) mag)))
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

  ;; Helper: prompt user to select a curve to continue from
  (defun acSelectBase ( / sel data )
    (while (not data)
      (setq sel (entsel "\nSelect arc, line, or open polyline to continue from: "))
      (if sel
        (progn
          (setq data (acGetEnd (car sel) (cadr sel)))
          (if (not data)
            (princ "\n[AC] Selected object must be an arc, line, or open polyline.")
          )
        )
        (setq data 'CANCEL)
      )
    )
    (if (= data 'CANCEL) nil data)
  )

  ;; Acquire initial curve from entlast (or prompt Select if none)
  (setq lastEnt  (entlast)
        baseData (if lastEnt (acGetEnd lastEnt nil) nil))

  (if (not baseData)
    (setq baseData (acSelectBase))
  )

  (if baseData
    (progn
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart)
        (progn (CadSetup:UndoStart) (setq undoStarted T))
      )

      (while baseData
        (setq basePtWcs (car baseData)
              tanWcs    (cadr baseData)
              baseUcs   (trans basePtWcs 0 1)
              dirUcs    (trans (list (+ (car basePtWcs) (car tanWcs))
                                     (+ (cadr basePtWcs) (cadr tanWcs))
                                     (+ (caddr basePtWcs) (caddr tanWcs)))
                               0 1))
        (if history
          (initget "Select Undo")
          (initget "Select")
        )
        (setq ans (getpoint baseUcs
                    (if history
                      "\nSpecify end point of arc or [Select/Undo]: "
                      "\nSpecify end point of arc or [Select]: "
                    )))
        (cond
          ((null ans)
           (setq baseData nil)
          )
          ((= ans "Select")
           (if (setq newEnt (acSelectBase))
             (setq baseData newEnt)
           )
          )
          ((= ans "Undo")
           (if history
             (progn
               (setq prevEnt (car history)
                     history (cdr history))
               (if (car prevEnt) (entdel (car prevEnt)))
               (setq baseData (cadr prevEnt))
             )
             (princ "\n[AC] Nothing to undo.")
           )
          )
          ((listp ans)
           (setq ptUcs ans
                 dx    (- (car ptUcs) (car baseUcs))
                 dy    (- (cadr ptUcs) (cadr baseUcs))
                 ux    (- (car dirUcs) (car baseUcs))
                 uy    (- (cadr dirUcs) (cadr baseUcs))
                 cross (- (* ux dy) (* uy dx)))
           (cond
             ((< (distance baseUcs ptUcs) 1e-6)
              (princ "\n[AC] End point coincides with start point.")
             )
             ((< (abs cross) 1e-6)
              (princ "\n[AC] Point is collinear with tangent; cannot form arc.")
             )
             (T
              (setq prevEnt (entlast))
              (vl-cmdf "_.ARC" "_non" baseUcs "_E" "_non" ptUcs "_D" "_non" dirUcs)
              (setq newEnt (entlast))
              (if (and newEnt (not (equal newEnt prevEnt)))
                (progn
                  (setq history  (cons (list newEnt baseData) history)
                        baseData (acGetEnd newEnt nil))
                )
                (princ "\n[AC] Could not create tangent arc to that point.")
              )
             )
           )
          )
        )
      )

      (if undoStarted
        (progn (CadSetup:UndoEnd) (setq undoStarted nil))
      )
      (setvar "CMDECHO" oldCmd)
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

;;; --------------------------------------------------------------------------
;;; 5. SMART MATCH PROPERTIES (SMARTMATCH / Q)
;;; --------------------------------------------------------------------------
;;; Dynamic MATCHPROP wrapper modeled after DD:
;;;   - 0 pre-selected : Pick source (Enter/Space reuses Last) -> paint destinations
;;;   - 1+ pre-selected: Treat as Destinations -> pick source -> apply & keep gripped
;;; Supports auto-nested Xref picking, [Nested] for blocks, one-shot [Layer-only],
;;; [Settings] dialog, and XREF| layer stripping with host layer auto-creation.

;; Helper: Return T if *CadSetup-LastMatchSource* holds a valid entity or nested snapshot
(defun CadSetup:MatchValidLast ( / src )
  (setq src *CadSetup-LastMatchSource*)
  (cond
    ((not (listp src)) nil)
    ((eq (car src) 'ENT)
     (and (eq (type (cadr src)) 'ENAME) (entget (cadr src)) T)
    )
    ((eq (car src) 'NESTED)
     (and (listp (cadr src)) (cadr src) T)
    )
    (T nil)
  )
)

;; Helper: Return T if ent is an Xref INSERT
(defun CadSetup:MatchIsXref ( ent / ed blkName blkRec )
  (and ent
       (setq ed (entget ent))
       (= (cdr (assoc 0 ed)) "INSERT")
       (setq blkName (cdr (assoc 2 ed)))
       (setq blkRec (tblsearch "BLOCK" blkName))
       (> (logand 4 (cdr (assoc 70 blkRec))) 0)
  )
)

;; Helper: Return T if entity's current layer is locked
(defun CadSetup:MatchIsLayerLocked ( ent / ed layRec )
  (and ent
       (setq ed (entget ent))
       (setq layRec (tblsearch "LAYER" (cdr (assoc 8 ed))))
       (> (logand 4 (cdr (assoc 70 layRec))) 0)
  )
)

;; Helper: Strip XREF| prefix and ensure host layer exists (copying Xref layer properties)
(defun CadSetup:MatchResolveLayer ( layName / pos cleanName doc layers srcLay newLay ltypeName )
  (if (not (and (= (type layName) 'STR) (> (strlen layName) 0)))
    (getvar "CLAYER")
    (progn
      (setq cleanName layName)
      (while (setq pos (vl-string-search "|" cleanName))
        (setq cleanName (substr cleanName (+ pos 2)))
      )
      (if (= cleanName "")
        (setq cleanName (getvar "CLAYER"))
      )
      (if (and (not (tblsearch "LAYER" cleanName))
               (tblsearch "LAYER" layName))
        (progn
          (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
                layers (vla-get-Layers doc))
          (if (not (vl-catch-all-error-p
                     (setq newLay (vl-catch-all-apply 'vla-Add (list layers cleanName)))))
            (if (not (vl-catch-all-error-p
                       (setq srcLay (vl-catch-all-apply 'vla-Item (list layers layName)))))
              (progn
                (vl-catch-all-apply 'vla-put-TrueColor (list newLay (vla-get-TrueColor srcLay)))
                (vl-catch-all-apply 'vla-put-Lineweight (list newLay (vla-get-Lineweight srcLay)))
                (vl-catch-all-apply 'vla-put-Plottable (list newLay (vla-get-Plottable srcLay)))
                (setq ltypeName (vl-catch-all-apply 'vla-get-Linetype (list srcLay)))
                (if (and (= (type ltypeName) 'STR) (tblsearch "LTYPE" ltypeName))
                  (vl-catch-all-apply 'vla-put-Linetype (list newLay ltypeName))
                )
              )
            )
          )
        )
      )
      (if (tblsearch "LAYER" cleanName) cleanName (getvar "CLAYER"))
    )
  )
)

;; Helper: Extract effective properties from a nested entity (resolving Layer 0 / ByBlock via parents)
(defun CadSetup:MatchExtractNestedProps ( ent parentStack / ed lay col tcol ltype ltsc lwt etype p ped pLay pCol pLt pLwt )
  (setq ed    (entget ent)
        lay   (cdr (assoc 8 ed))
        col   (cdr (assoc 62 ed))
        tcol  (cdr (assoc 420 ed))
        ltype (cdr (assoc 6 ed))
        ltsc  (cdr (assoc 48 ed))
        lwt   (cdr (assoc 370 ed))
        etype (cdr (assoc 0 ed)))

  ;; Resolve Layer 0 and ByBlock properties against parent insert chain
  (foreach p parentStack
    (if (setq ped (entget p))
      (progn
        (if (and lay (= (strcase lay) "0"))
          (progn
            (setq pLay (cdr (assoc 8 ped)))
            (if (and pLay (/= (strcase pLay) "0")) (setq lay pLay))
          )
        )
        (if (and (= col 0) (not tcol))
          (progn
            (setq pCol (cdr (assoc 62 ped)))
            (setq tcol (cdr (assoc 420 ped)))
            (if pCol (setq col pCol) (if (not tcol) (setq col 256)))
          )
        )
        (if (and ltype (= (strcase ltype) "BYBLOCK"))
          (progn
            (setq pLt (cdr (assoc 6 ped)))
            (if pLt (setq ltype pLt) (setq ltype "ByLayer"))
          )
        )
        (if (= lwt -2)
          (progn
            (setq pLwt (cdr (assoc 370 ped)))
            (if pLwt (setq lwt pLwt) (setq lwt -1))
          )
        )
      )
    )
  )

  (setq lay (CadSetup:MatchResolveLayer lay))
  (list
    (cons 'LAYER     lay)
    (cons 'COLOR     (if col col 256))
    (cons 'TRUECOLOR tcol)
    (cons 'LTYPE     (if ltype ltype "ByLayer"))
    (cons 'LTSCALE   (if ltsc ltsc 1.0))
    (cons 'LWEIGHT   (if lwt lwt -1))
    (cons 'ETYPE     etype)
    (cons 'TSTYLE    (cdr (assoc 7 ed)))
    (cons 'DSTYLE    (cdr (assoc 3 ed)))
    (cons 'HPAT      (cdr (assoc 2 ed)))
    (cons 'HSCALE    (cdr (assoc 41 ed)))
    (cons 'HANGLE    (cdr (assoc 52 ed)))
  )
)

;; Helper: Open AutoCAD's native MATCHPROP Property Settings dialog
(defun CadSetup:MatchOpenSettings ( destSS / dummyEnt oldCmd )
  (setq dummyEnt
    (cond
      ((and destSS (> (sslength destSS) 0)) (ssname destSS 0))
      ((and (CadSetup:MatchValidLast) (eq (car *CadSetup-LastMatchSource*) 'ENT))
       (cadr *CadSetup-LastMatchSource*))
      (T (entlast))
    )
  )
  (if dummyEnt
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (sssetfirst nil nil)
      (initdia)
      (command "_.MATCHPROP" dummyEnt "_S")
      (while (> (getvar "CMDACTIVE") 0)
        (command "")
      )
      (setvar "CMDECHO" oldCmd)
    )
    (princ "\n[Q] No entity in drawing yet — pick a source object first to open Settings.")
  )
)

;; Helper: Interactive source picker with [Last/Nested/Layer-only/Settings] keywords
(defun CadSetup:MatchPickSource ( destCount destSS / hasLast nestedMode layerOnly done
                                                     kwStr promptStr pickRes ent pickPt
                                                     nRes srcRec )
  (setq hasLast    (CadSetup:MatchValidLast)
        nestedMode nil
        layerOnly  nil
        done       nil
        srcRec     nil)

  (while (not done)
    (setq kwStr (if hasLast "Last Nested Layer Settings" "Nested Layer Settings"))
    (setq promptStr
      (strcat
        "\nSelect "
        (if nestedMode "nested " "")
        "source object"
        (if (> destCount 0) (strcat " for " (itoa destCount) " object(s)") "")
        (if layerOnly " [Layer-only]" "")
        " ["
        (if hasLast "Last/" "")
        "Nested/Layer-only/Settings]"
        (if hasLast " <Last>: " ": ")
      )
    )
    (initget kwStr)
    (setq pickRes (if nestedMode (nentsel promptStr) (entsel promptStr)))
    (cond
      ((= pickRes "Last")
       (setq srcRec *CadSetup-LastMatchSource*
             done   T)
      )
      ((= pickRes "Nested")
       (setq nestedMode (not nestedMode))
       (princ (if nestedMode
                "\n[Q] Nested pick ON: click an entity inside a block or Xref."
                "\n[Q] Nested pick OFF: normal entity selection."))
      )
      ((= pickRes "Layer")
       (setq layerOnly (not layerOnly))
       (princ (if layerOnly
                "\n[Q] Layer-only mode ON (one-shot for this match)."
                "\n[Q] Full MATCHPROP mode restored."))
      )
      ((= pickRes "Settings")
       (CadSetup:MatchOpenSettings destSS)
      )
      ((listp pickRes)
       (setq ent    (car pickRes)
             pickPt (cadr pickRes))
       (cond
         ;; Explicit nested pick inside a block or Xref
         ((and nestedMode (= (length pickRes) 4))
          (setq srcRec (list 'NESTED (CadSetup:MatchExtractNestedProps ent (cadddr pickRes)))
                done   T)
         )
         ;; Normal pick hit an Xref -> auto-sample nested entity under pick point
         ((and (not nestedMode) (CadSetup:MatchIsXref ent))
          (setq nRes (nentselp pickPt))
          (if (and (listp nRes) (= (length nRes) 4))
            (setq srcRec (list 'NESTED (CadSetup:MatchExtractNestedProps (car nRes) (cadddr nRes))))
            (setq srcRec (list 'ENT ent))
          )
          (setq done T)
         )
         (T
          (setq srcRec (list 'ENT ent)
                done   T)
         )
       )
      )
      ;; Nil: either Enter/Space (if ERRNO=52) or missed pick (ERRNO=7)
      ((= (getvar "ERRNO") 52)
       (if hasLast
         (setq srcRec *CadSetup-LastMatchSource*
               done   T)
         (setq done T)
       )
      )
      (T
       (princ "\n[Q] Nothing selected. Try again or press Esc to cancel.")
      )
    )
  )
  (if srcRec (list srcRec layerOnly) nil)
)

;; Helper: Apply source record to destination selection set; returns (matched skipped layerName)
(defun CadSetup:MatchApplyToSS ( destSS srcRec layerOnly / i cnt ent ed obj matched skipped
                                                           props layName col tcol ltype ltsc lwt
                                                           srcType dstType tcObj oldCmd )
  (setq cnt     (sslength destSS)
        matched 0
        skipped 0)

  ;; Determine display layer name
  (setq layName
    (if (eq (car srcRec) 'NESTED)
      (cdr (assoc 'LAYER (cadr srcRec)))
      (CadSetup:MatchResolveLayer (cdr (assoc 8 (entget (cadr srcRec)))))
    )
  )

  ;; Fast path: Full native MATCHPROP from a top-level entity
  (if (and (not layerOnly) (eq (car srcRec) 'ENT))
    (progn
      (setq i 0)
      (while (< i cnt)
        (if (CadSetup:MatchIsLayerLocked (ssname destSS i))
          (setq skipped (1+ skipped))
          (setq matched (1+ matched))
        )
        (setq i (1+ i))
      )
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (sssetfirst nil nil)
      (command "_.MATCHPROP" (cadr srcRec) destSS "")
      (setvar "CMDECHO" oldCmd)
    )
    ;; Layer-only OR Nested/Xref source: apply via ActiveX
    (progn
      (setq props (if (eq (car srcRec) 'NESTED) (cadr srcRec) nil))
      (setq i 0)
      (while (< i cnt)
        (setq ent (ssname destSS i))
        (if (CadSetup:MatchIsLayerLocked ent)
          (setq skipped (1+ skipped))
          (progn
            (setq obj (vlax-ename->vla-object ent))
            (vl-catch-all-apply 'vla-put-Layer (list obj layName))
            (if (and (not layerOnly) props)
              (progn
                (setq col   (cdr (assoc 'COLOR props))
                      tcol  (cdr (assoc 'TRUECOLOR props))
                      ltype (cdr (assoc 'LTYPE props))
                      ltsc  (cdr (assoc 'LTSCALE props))
                      lwt   (cdr (assoc 'LWEIGHT props)))
                (if tcol
                  (progn
                    (setq tcObj (vl-catch-all-apply 'vla-get-TrueColor (list obj)))
                    (if (not (vl-catch-all-error-p tcObj))
                      (progn
                        (vl-catch-all-apply 'vla-SetRGB
                          (list tcObj
                                (lsh (logand tcol 16711680) -16)
                                (lsh (logand tcol 65280) -8)
                                (logand tcol 255)))
                        (vl-catch-all-apply 'vla-put-TrueColor (list obj tcObj))
                      )
                    )
                  )
                  (if col (vl-catch-all-apply 'vla-put-Color (list obj col)))
                )
                (if (and ltype (or (= (strcase ltype) "BYLAYER")
                                   (= (strcase ltype) "BYBLOCK")
                                   (tblsearch "LTYPE" ltype)))
                  (vl-catch-all-apply 'vla-put-Linetype (list obj ltype))
                )
                (if ltsc (vl-catch-all-apply 'vla-put-LinetypeScale (list obj ltsc)))
                (if lwt  (vl-catch-all-apply 'vla-put-Lineweight (list obj lwt)))

                ;; Entity-type specific styles
                (setq srcType (cdr (assoc 'ETYPE props))
                      dstType (cdr (assoc 0 (entget ent))))
                (cond
                  ((and (member srcType '("TEXT" "MTEXT"))
                        (member dstType '("TEXT" "MTEXT"))
                        (cdr (assoc 'TSTYLE props))
                        (tblsearch "STYLE" (cdr (assoc 'TSTYLE props))))
                   (vl-catch-all-apply 'vla-put-StyleName (list obj (cdr (assoc 'TSTYLE props))))
                  )
                  ((and (= srcType "DIMENSION")
                        (= dstType "DIMENSION")
                        (cdr (assoc 'DSTYLE props))
                        (tblsearch "DIMSTYLE" (cdr (assoc 'DSTYLE props))))
                   (vl-catch-all-apply 'vla-put-StyleName (list obj (cdr (assoc 'DSTYLE props))))
                  )
                  ((and (= srcType "HATCH") (= dstType "HATCH"))
                   (if (cdr (assoc 'HSCALE props))
                     (vl-catch-all-apply 'vla-put-PatternScale (list obj (cdr (assoc 'HSCALE props))))
                   )
                   (if (cdr (assoc 'HANGLE props))
                     (vl-catch-all-apply 'vla-put-PatternAngle (list obj (cdr (assoc 'HANGLE props))))
                   )
                  )
                )
              )
            )
            (setq matched (1+ matched))
          )
        )
        (setq i (1+ i))
      )
    )
  )
  (list matched skipped layName)
)

;; SMARTMATCH (Q) -> Dynamic Match Properties macro
(defun c:SMARTMATCH ( / *error* ss cnt pickRes srcRec layerOnly destSS res matched skipped layName undoStarted )
  (defun *error* (msg)
    (if undoStarted (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[Q] Error: " msg))
    )
    (princ)
  )

  (setq ss (ssget "_I"))
  (cond
    ;; Case 1: 1+ objects pre-selected -> Reverse Mode (Destinations -> pick Source)
    ((and ss (> (sslength ss) 0))
     (setq cnt (sslength ss))
     (setq pickRes (CadSetup:MatchPickSource cnt ss))
     (if pickRes
       (progn
         (setq srcRec    (car pickRes)
               layerOnly (cadr pickRes)
               *CadSetup-LastMatchSource* srcRec)
         (CadSetup:UndoStart)
         (setq undoStarted T)
         (setq res (CadSetup:MatchApplyToSS ss srcRec layerOnly))
         (CadSetup:UndoEnd)
         (setq undoStarted nil)
         ;; Keep destination objects selected (gripped)
         (sssetfirst nil ss)
         (setq matched (car res)
               skipped (cadr res)
               layName (caddr res))
         (princ
           (strcat
             "\n[Q] "
             (if layerOnly "Layer-matched " "Matched ")
             (itoa matched) " object(s) from \"" layName "\""
             (if (> skipped 0)
               (strcat " (" (itoa skipped) " skipped on locked layers)")
               ""
             )
             "."
           )
         )
       )
     )
    )

    ;; Case 2: 0 objects pre-selected -> Pick Source (or Enter for Last) -> Paint Destinations
    (T
     (setq pickRes (CadSetup:MatchPickSource 0 nil))
     (if pickRes
       (progn
         (setq srcRec    (car pickRes)
               layerOnly (cadr pickRes)
               *CadSetup-LastMatchSource* srcRec)
         (if (and (not layerOnly) (eq (car srcRec) 'ENT))
           (progn
             (initcommandversion)
             (command "_.MATCHPROP" (cadr srcRec))
           )
           (progn
             (princ "\nSelect destination object(s): ")
             (if (setq destSS (ssget))
               (progn
                 (CadSetup:UndoStart)
                 (setq undoStarted T)
                 (setq res (CadSetup:MatchApplyToSS destSS srcRec layerOnly))
                 (CadSetup:UndoEnd)
                 (setq undoStarted nil)
                 (setq matched (car res)
                       skipped (cadr res)
                       layName (caddr res))
                 (princ
                   (strcat
                     "\n[Q] "
                     (if layerOnly "Layer-matched " "Matched ")
                     (itoa matched) " object(s) from \"" layName "\""
                     (if (> skipped 0)
                       (strcat " (" (itoa skipped) " skipped on locked layers)")
                       ""
                     )
                     "."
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

(if *CadSetup-Debug*
  (princ "\n[12_Editor-Macros.lsp] Multi-step drafting macros & session exit engine loaded.")
)
(princ)
