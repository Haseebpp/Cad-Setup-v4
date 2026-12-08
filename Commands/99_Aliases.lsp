;;; ==========================================================================
;;; 99_Aliases.lsp - Final Stage Consolidated Drafting Aliases & Overrides
;;; ==========================================================================
;;; Category : Final-Stage Ergonomic Shortcuts & Command Remappings
;;; Author   : Haseeb
;;; ==========================================================================
;;; ARCHITECTURAL NOTE & DESIGN PRINCIPLES:
;;; 1. PRECEDENCE OVER ACAD.PGP:
;;;    Commands defined here (c:CMD) take deterministic precedence over acad.pgp
;;;    across all CAD workstations without requiring administrative file edits
;;;    or AutoCAD environment restarts (REINIT).
;;; 2. ERGONOMIC LEFT-HAND CLUSTERING:
;;;    High-frequency modification, query, and transform commands are optimized
;;;    for the left hand (e.g., V=Move, C=Copy, S=Stretch, Q=Matchprop, FF/CC=Zero-corners),
;;;    minimizing travel distance and maximizing drafting velocity.
;;; 3. TARGETED MODERN COMMAND VERSIONING:
;;;    (initcommandversion) is reserved strictly for commands that feature dual-mode
;;;    behaviors in modern AutoCAD (e.g., HATCH, ARRAY, INSERT, BREAKATPOINT) to
;;;    guarantee modern ribbon, contextual tab, and palette interfaces. Standard
;;;    drawing primitives remain lean and fast.
;;; 4. DEFENSIVE GUARDS & ATOMIC UNDO:
;;;    Multi-step macros are protected with null-selection guards (ssget checks)
;;;    and wrapped in re-entrant (CadSetup:UndoStart) / (CadSetup:UndoEnd) transactions
;;;    so that multi-action commands undo cleanly in a single Ctrl+Z keystroke.
;;; ==========================================================================

(vl-load-com)

;;; ==========================================================================
;;; HIGH-FREQUENCY ERGONOMIC OPTIMIZED DRAFTING ALIASES & MACROS
;;; ==========================================================================

;;; --- DRAW & GEOMETRY ------------------------------------------------------
(defun c:W   () (initcommandversion) (command "_.PLINE")     (princ)) ; W   -> Draw 2D Polyline (ergonomic left-hand)
(defun c:P   () (initcommandversion) (command "_.PLINE")     (princ)) ; P   -> Draw 2D Polyline
(defun c:L   () (initcommandversion) (command "_.LINE")      (princ)) ; L   -> Draw Line segments
(defun c:R   () (initcommandversion) (command "_.RECTANG")   (princ)) ; R   -> Draw Rectangle
(defun c:CI  () (initcommandversion) (command "_.CIRCLE")    (princ)) ; CI  -> Draw Circle
(defun c:A   () (initcommandversion) (command "_.ARC")       (princ)) ; A   -> Draw 3-Point Arc
(defun c:H   () (initcommandversion) (command "_.HATCH") (princ)) ; H   -> Open Hatch Ribbon / Fill boundaries
(defun c:WI  () (initcommandversion) (command "_.WIPEOUT")   (princ)) ; WI  -> Create polygonal mask/wipeout
(defun c:BO  () (initcommandversion) (command "_.BOUNDARY")  (princ)) ; BO  -> Create region/polyline boundary

;;; --- MEASURE & INQUIRE ----------------------------------------------------
(defun c:D   () (initcommandversion) (command "_.DIST")      (princ)) ; D   -> Measure linear distance & angle
(defun c:T   () (initcommandversion) (command "_.MEASUREGEOM" "_QUICK") (princ)) ; T   -> Dynamic real-time quick measure
(defun c:AA  () (initcommandversion) (command "_.AREA")      (princ)) ; AA  -> Calculate area and perimeter

;;; --- TRANSFORM & ARRANGE --------------------------------------------------
(defun c:V   () (initcommandversion) (command "_.MOVE")       (princ)) ; V   -> Move objects
(defun c:MP  () (initcommandversion) (command "_.MOVE" "_P" "")(princ)); VP  -> Move previously selected set
(defun c:C   () (initcommandversion) (command "_.COPY")       (princ)) ; C   -> Copy objects
(defun c:CP  () (initcommandversion) (command "_.COPY" "_P" "")(princ)); CP  -> Copy previously selected set
(defun c:CS       () (c:COPYSEG))                                          ; CS       -> Copy polyline segment with live drag (COPYSEG)
(defun c:CPYSEG   () (c:COPYSEG))                                          ; CPYSEG   -> Copy polyline segment with live drag (COPYSEG)
(defun c:CPY      () (c:COPYSEG))                                          ; CPY      -> Copy polyline segment with live drag (COPYSEG)
(defun c:COPY-SEG () (c:COPYSEG))                                          ; COPY-SEG -> Copy polyline segment with live drag (COPYSEG)
(defun c:CPY-SEG  () (c:COPYSEG))                                          ; CPY-SEG  -> Copy polyline segment with live drag (COPYSEG)
(defun c:RR       () (initcommandversion) (command "_.ROTATE")     (princ)) ; RR       -> Rotate objects around a basepoint
(defun c:HR       () (c:HROT))                                             ; HR       -> Rotate hatch patterns in selection (HROT)
(defun c:HROTATE  () (c:HROT))                                             ; HROTATE  -> Rotate hatch patterns in selection (HROT)
(defun c:SC       () (initcommandversion) (command "_.SCALE")      (princ)) ; SC       -> Scale objects uniformly
(defun c:HSC      () (c:HSCALE))                                           ; HSC      -> Multiply hatch scale of selected hatches (HSCALE)
;; (defun c:MI  () (initcommandversion) (command "_.MIRROR")     (princ)) ; MI  -> Mirror objects (retain source)
(defun c:AL  () (initcommandversion) (command "_.ALIGN")      (princ)) ; AL  -> Align 2D/3D objects with source/target points
(defun c:AR  () (initcommandversion) (command "_.ARRAY") (princ)) ; AR  -> Modern Associative Array Ribbon
(defun c:VO  () (initcommandversion) (command "_.PASTEORIG")  (princ)) ; VO  -> Paste clipboard to original coordinates
(defun c:VB  () (initcommandversion) (command "_.PASTEBLOCK") (princ)) ; VB  -> Paste clipboard as an anonymous block

;; Transform Multi-Action Macros (with null-selection guards and atomic undo)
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
) ; ROR -> Rotate by Reference angle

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
) ; SCR -> Scale by Reference length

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
) ; BF  -> Draw Order: Bring to absolute Front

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
) ; BB  -> Draw Order: Send to absolute Back

(defun c:ME (/ *error* ss p1 p2)                                                                 ; ME  -> Mirror and erase source objects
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

;;; --- MODIFY & CLEANUP -----------------------------------------------------
(defun c:S        () (initcommandversion) (command "_.STRETCH")   (princ)) ; S        -> Stretch crossing-window selection
(defun c:DS       () (c:DYNSTRETCH))                                      ; DS       -> Multi-boundary dynamic stretch (DYNSTRETCH)
(defun c:DSTRETCH () (c:DYNSTRETCH))                                      ; DSTRETCH -> Multi-boundary dynamic stretch (DYNSTRETCH)
(defun c:WRAP     () (c:SHRINKWRAPVIS))                                   ; WRAP     -> Visual concave-hull & corridor-snap shrinkwrap
(defun c:O    () (initcommandversion) (command "_.OFFSET")    (princ)) ; O    -> Offset curves by parallel distance
(defun c:TR   () (initcommandversion) (command "_.TRIM")      (princ)) ; TR   -> Trim geometry to cutting edges
(defun c:EX   () (initcommandversion) (command "_.EXTEND")    (princ)) ; EX   -> Extend geometry to boundary edges
(defun c:F    () (initcommandversion) (command "_.FILLET")    (princ)) ; F    -> Round/fillet corners
(defun c:CH   () (initcommandversion) (command "_.CHAMFER")   (princ)) ; CH   -> Bevel/chamfer edges
(defun c:J    () (initcommandversion) (command "_.JOIN")      (princ)) ; J    -> Join collinear/coincident entities
(defun c:X    () (initcommandversion) (command "_.EXPLODE")   (princ)) ; X    -> Break compound object into primitives
(defun c:E    () (initcommandversion) (command "_.ERASE")     (princ)) ; E    -> Delete selected objects
(defun c:OK   () (initcommandversion) (command "_.OVERKILL")  (princ)) ; OK   -> Clean duplicate/overlapping lines
(defun c:BR   () (initcommandversion) (command "_.BREAK")     (princ)) ; BR   -> Break entity between 2 pick points

;; Modern & Legacy Safe Break-At-Point
(defun c:BR1 (/ *error*)                                  ; BR1 -> Split curve at a single pick point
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

;; Explicit Array Versions
(defun c:AR1 () (initcommandversion 1) (command "_.ARRAY") (princ)) ; AR1 -> Force legacy non-associative array
(defun c:AR2 () (initcommandversion 2) (command "_.ARRAY") (princ)) ; AR2 -> Force modern associative ribbon array

;; Instant Zero-Radius / Zero-Distance Corners (Fast persistent resets)
(defun c:FF ( / *error* )                                                               ; FF  -> Fillet with Radius 0 (Clean sharp join)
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

(defun c:CC ( / *error* )                                                               ; CC  -> Chamfer with 0x0 Distances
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
(setq c:F0 c:FF  c:CH0 c:CC)

;; Robust Polyline Processing (with PEDITACCEPT handling & atomic undo)
(defun c:JJ (/ *error* ss)                                                              ; JJ  -> Batch convert & join lines/arcs to 2D Polyline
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

(defun c:PC (/ *error* ss)                                                              ; PC  -> Batch force Close polyline contours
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

(defun c:PO (/ *error* ss)                                                              ; PO  -> Batch force Open polyline contours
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

;;; --- SELECTION & ISOLATION ------------------------------------------------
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
) ; SS  -> Select Similar (if objects selected) or Select Previous (if nothing selected)
(defun c:QSL () (initcommandversion) (command "_.QSELECT")          (princ)) ; QSL -> Quick Select filter dialog (renamed from QS to prevent overwrite)
(defun c:SV  () (c:SELVP))                                                   ; SV  -> Select visible Model Space objects in Viewport (SELVP)
;; O(1) session flags for Object Isolate/Hide (IS/HO) and Layer Isolate (LI/LU)
;; (avoids full-drawing ssget "_X" and LAYER table scans during UN / UNA)
(if (not (boundp '*CadSetup-ObjIso-Active*)) (setq *CadSetup-ObjIso-Active* nil))
(if (not (boundp '*CadSetup-LayIso-Active*)) (setq *CadSetup-LayIso-Active* nil))

(defun c:IS ()
  (initcommandversion)
  (setq *CadSetup-ObjIso-Active* T)
  (command "_.ISOLATEOBJECTS")
  (princ)
) ; IS  -> Isolate selected entities

(defun c:HO ()
  (initcommandversion)
  (setq *CadSetup-ObjIso-Active* T)
  (command "_.HIDEOBJECTS")
  (princ)
) ; HO  -> Hide selected entities

;; --- Smart Unisolate & Session Exit Helpers (UN / UNA) ---

;; CadSetup:JoinStrings - Joins a list of strings with separator sep
(defun CadSetup:JoinStrings (sep items / out)
  (if items
    (progn
      (setq out (car items))
      (foreach item (cdr items)
        (setq out (strcat out sep item))
      )
      out
    )
    ""
  )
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
    ;;    Single-pass BCLOSE (closes with 0 saves if unmodified, 1 save if modified;
    ;;    avoids redundant BSAVE + BCLOSE double regeneration)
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
;; Returns list of action labels performed.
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
    ;; Cascade Mode (UNA): close active editor (RefEdit/BEDIT) -> cascade-save KB stack -> clear isolations -> exit viewport
    (cascade
     ;; Signal -REFEDIT stack (and any suspended BEDIT) to exit straight to Root without intermediate reopens
     (if (fboundp 'CadSetup:NetRefIbPrepareExitAll)
       (CadSetup:NetRefIbPrepareExitAll)
     )
     ;; 1. Close RefEdit / BEDIT if open (do not waste time resuming IB just to exit all)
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

     ;; 1b. Cascade-save all active KB In-Place Block Editor levels (innermost -> outermost)
     (if (and (not aborted)
              (fboundp 'CadSetup:KbHasStack)
              (CadSetup:KbHasStack)
              (fboundp 'CadSetup:KbSaveOne))
       (progn
         ;; Resolve any inner GIS or IS/HO isolation first so saved geometry is visible & regrouped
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

     ;; 2. Clear any GIS / Object / Layer isolation
     (if (not aborted)
       (progn
         (setq isoRes     (CadSetup:ClearIsolations T)
               isoHandled (car isoRes)
               isoActions (cadr isoRes))
         (if isoActions (setq summary (append summary isoActions)))
       )
     )

     ;; 3. Exit VPMAX / floating viewport
     (if (not aborted)
       (progn
         (setq vpActions (CadSetup:ExitViewport))
         (if vpActions (setq summary (append summary vpActions)))
       )
     )
    )

    ;; Step-Out Mode (UN): 1 level per press
    (T
     ;; If inside IB AND user isolated/hid objects inside IB, unisolate inner objects first
     (if (and ibActive innerIso)
       (progn
         (setq isoRes     (CadSetup:ClearIsolations nil)
               isoHandled (car isoRes)
               isoActions (cadr isoRes))
         (if isoActions (setq summary (append summary isoActions)))
       )
       (progn
         ;; Step 1: Active Editor (RefEdit / Block Editor / IB 1 level)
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

         ;; Step 1b: Active KB In-Place Block Editor (clear inner IS/HO first, otherwise save & pop 1 level)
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

         ;; Step 2: Active Isolations (GIS / UNISOLATEOBJECTS / LAYUNISO)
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

         ;; Step 3: Active Viewport (VPMAX -> VPMIN, floating CVPORT > 1 -> PSPACE)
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

;; UN  -> Smart Step-Out Unisolate:
;;        1. Inside RefEdit / Block Editor / IB: silently saves & closes 1 level.
;;        2. Inside KB In-Place Block Editor: clears inner IS/HO first, else saves & pops 1 KB level.
;;        3. Otherwise, if GIS / object / layer isolation is active: clears all isolations.
;;        4. Otherwise, if in VPMAX or floating viewport: returns to Paper Space.
(defun c:UN ()
  (CadSetup:RunUnisolate nil)
)

;; UNA -> Smart Cascade Unisolate All:
;;        Saves & closes any active editor (RefEdit/BEDIT/IB) and all nested KB levels,
;;        clears all isolations (GIS/Object/Layer), and exits VPMAX / floating viewports
;;        back to the root canvas in one press.
(defun c:UNA ()
  (CadSetup:RunUnisolate T)
)

;;; --- LAYER TOOLS ----------------------------------------------------------
(defun c:Q   () (initcommandversion) (command "_.MATCHPROP")   (princ)) ; Q   -> Painter tool: Match source properties
(defun c:LI  () (setq *CadSetup-LayIso-Active* T)   (initcommandversion) (command "_.LAYISO")   (princ)) ; LI  -> Isolate layers of selected entities
(defun c:LU  () (setq *CadSetup-LayIso-Active* nil) (initcommandversion) (command "_.LAYUNISO") (princ)) ; LU  -> Restore layers hidden by LAYISO
(defun c:LO  () (initcommandversion) (command "_.LAYOFF")      (princ)) ; LO  -> Turn off layer of picked object
(defun c:LON () (initcommandversion) (command "_.LAYON")       (princ)) ; LON -> Turn ON all layers in drawing
(defun c:LF  () (initcommandversion) (command "_.LAYFRZ")      (princ)) ; LF  -> Freeze layer of picked object
(defun c:LTH () (initcommandversion) (command "_.LAYTHW")      (princ)) ; LTH -> Thaw ALL frozen layers
(defun c:LLK () (initcommandversion) (command "_.LAYLCK")      (princ)) ; LLK -> Lock layer of picked object
(defun c:LUK () (initcommandversion) (command "_.LAYULK")      (princ)) ; LUK -> Unlock layer of picked object
(defun c:LM  () (initcommandversion) (command "_.LAYMCH")      (princ)) ; LM  -> Match layer of selected object to target
(defun c:LC  () (initcommandversion) (command "_.LAYMCUR")     (princ)) ; LC  -> Set picked object's layer to Current
(defun c:LCC () (initcommandversion) (command "_.LAYCUR")      (princ)) ; LCC -> Move selected entities to current working layer
(defun c:LW  () (initcommandversion) (command "_.LAYWALK")     (princ)) ; LW  -> Interactive Layer Walk diagnostic dialog
(defun c:LMR () (initcommandversion) (command "_.LAYMRG")      (princ)) ; LMR -> Merge all items on layer into target layer
(defun c:LD  () (initcommandversion) (command "_.LAYDEL")      (princ)) ; LD  -> Force-purge layer and all nested entities

;;; --- BLOCKS & EXTERNAL REFERENCES -----------------------------------------
(defun c:B   () (initcommandversion) (initdia) (command "_.BLOCK") (princ)) ; B   -> Open Block Definition creation dialog
(defun c:I   () (initcommandversion) (command "_.INSERT") (princ))          ; I   -> Launch Modern Block Insertion palette
(defun c:G   () (c:GB))                                                     ; G   -> Quick Block In-Place at World Origin (GB)
(defun c:BL  () (c:BLOCK-PALETTE))                                          ; BL  -> Joinery Block Palette
(defun c:8   () (c:BLOCK-PALETTE))                                          ; 8   -> Workflow Key 8: Joinery Block Palette
(defun c:RH  () (c:RBH))                                                    ; RH  -> Flip block horizontally in place (RBH)
(defun c:RV  () (c:RBV))                                                    ; RV  -> Flip block vertically in place (RBV)
(defun c:XX  () (c:EXPLODE-BLOCKS))                                         ; XX  -> Recursively explode selected blocks until none remain

;;; --- ZOOM & VIEW SHORTCUTS ------------------------------------------------
(defun c:ZE  () (initcommandversion) (command "_.ZOOM" "_E")   (princ)) ; ZE  -> Zoom Extents (fits all geometry to screen)
(defun c:ZW  () (initcommandversion) (command "_.ZOOM" "_W")   (princ)) ; ZW  -> Zoom to user-defined rectangle Window
(defun c:ZP  () (initcommandversion) (command "_.ZOOM" "_P")   (princ)) ; ZP  -> Zoom to Previous viewport state
(defun c:ZS  () (initcommandversion) (command "_.ZOOM" "_O")   (princ)) ; ZS  -> Zoom to selected Object bounds
(defun c:REG  () (initcommandversion) (command "_.REGEN")       (princ)) ; RE  -> Regenerate active viewport display cache
(defun c:REA () (initcommandversion) (command "_.REGENALL")    (princ)) ; REA -> Regenerate all viewports and model tabs
(defun c:VR  () (c:VPCLIPRECTANGLE))                                   ; VR  -> Copy Viewport & Clip with Rectangle (VPCLIPRECTANGLE)
(defun c:ZA  () (c:ZOOMANNO))                                          ; ZA  -> Dynamic Annotative Scale from Zoom (ZOOMANNO)
(defun c:ZANNO () (c:ZOOMANNO))                                       ; ZANNO -> Dynamic Annotative Scale from Zoom (ZOOMANNO)

;;; --- DIMENSIONING & ANNOTATION --------------------------------------------
(defun c:DA  () (initcommandversion) (command "_.DIMALIGNED")  (princ)) ; DA  -> Aligned dimension (follows curve angle)
(defun c:DD ( / ss ent ed dimStyle doc dsObj annoScales pt dimPick )
  (setq ss (ssget "_I"))
  (cond
    ;; Single DIMENSION selected -> set its dimstyle & annoscale current, then DIMCONTINUE from it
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
       ;; Previous dim existed: "" triggered <Select>, now at "Select continued dimension:"
       (command dimPick)
       ;; No previous dim: "" exited DIMCONTINUE; restart and pass dimPick directly
       (progn
         (initcommandversion)
         (command "_.DIMCONTINUE" dimPick)
       )
     )
    )
    ;; Any other pre-selected objects -> Quick Dimension
    (ss
     (initcommandversion)
     (command "_.QDIM")
    )
    ;; Nothing pre-selected -> Modern Smart DIM
    (T
     (initcommandversion)
     (command "_.DIM")
    )
  )
  (princ)
) ; DD  -> Smart Dim: DIMCONTINUE (1 dim selected, sets style), QDIM (other selection), or modern DIM (none)
(defun c:DDD () (c:DD))                                                 ; DDD -> Alias for DD (Smart Dim)
(defun c:DQ  () (initcommandversion) (command "_.QDIM")        (princ)) ; DQ  -> Quick Dimension (QDIM)
(defun c:QD  () (initcommandversion) (command "_.QDIM")        (princ)) ; QD  -> Quick Dimension (QDIM)
(defun c:DR  () (initcommandversion) (command "_.DIMRADIUS")   (princ)) ; DR  -> Radial dimension for arcs and circles
(defun c:DDI () (initcommandversion) (command "_.DIMDIAMETER") (princ)) ; DDI -> Diameter dimension for circles
(defun c:DAN () (initcommandversion) (command "_.DIMANGULAR")  (princ)) ; DAN -> Angular dimension between two vectors
(defun c:DC  () (initcommandversion) (command "_.DIMCONTINUE") (princ)) ; DC  -> Chain-continue from previous dimension extension line
(defun c:DE  () (initcommandversion) (command "_.DIMEDIT")     (princ)) ; DE  -> Edit dimension text / orientation
(defun c:TE  () (initcommandversion) (command "_.TEXTEDIT")    (princ)) ; TE  -> Edit MText, DText, or Dimension string
(defun c:CA  () (c:CANNO))                                              ; CA  -> Advanced Annotative Scale Manager (CANNO)

;;; --- PRODUCTIVITY & FILE UTILITIES ----------------------------------------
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
(defun c:CL  () (initcommandversion) (command "_.CLOSE")       (princ)) ; CL  -> Close current active drawing window

;;; --- WORKFLOW KEYS, LAYER SHORTCUTS & SYSTEM TOOLS ------------------------
(defun c:0              () (c:L0))                             ; 0              -> Workflow Key 0: Layer 0 & ByLayer Normalizer
(defun c:BY0            () (c:L0))                             ; BY0            -> Mnemonic alias for Layer 0 & ByLayer Normalizer
(defun c:1              () (c:HL))                             ; 1              -> Workflow Key 1: Help Line & Guide Points
(defun c:1M             () (c:HLMODE))                         ; 1M             -> Switch Help Line Mode (0=Points, 1=Lines, 2=Xlines)
(defun c:HLM            () (c:HLMODE))                         ; HLM            -> Switch Help Line Mode
(defun c:1X             () (c:TOGGLE-HLMODE-1-2))              ; 1X             -> Toggle Help Line Mode between 1 (Lines) and 2 (Xlines)
(defun c:1XX            () (c:HL-XLINES))                      ; 1XX            -> Set HLMODE=2 (Infinite Xlines) & launch HL
(defun c:2              () (c:VP))                             ; 2              -> Workflow Key 2: Viewport Boundary
(defun c:3              () (c:GL))                             ; 3              -> Workflow Key 3: Structural Grid Generator
(defun c:GLS            () (CadSetup:DrawSingleGridLine) (princ)) ; GLS         -> Single Structural Grid Line
(defun c:GL1            () (CadSetup:DrawSingleGridLine) (princ)) ; GL1         -> Single Structural Grid Line
(defun c:4              () (c:AD))                             ; 4              -> Workflow Key 4: Drafting & Annotations Suite (R-ANNO-*)
(defun c:5              () (c:ML))                             ; 5              -> Workflow Key 5: Materials & Elements Suite (R-MAT-*)
(defun c:-              () (c:`))                              ; -              -> R-Layer Selector
(defun c:R-             () (c:`))                              ; R-             -> R-Layer Selector
(defun c:RLAY           () (c:`))                              ; RLAY           -> R-Layer Selector
(defun c:/              () (c:TOGGLE-HELP-LINE))               ; /              -> Toggle 01-HELP-LINE layer ON/OFF
(defun c:THL            () (c:TOGGLE-HELP-LINE))               ; THL            -> Toggle 01-HELP-LINE layer ON/OFF
(defun c:RL             () (c:LOAD-LAYERS))                    ; RL             -> Load/Sync standard layers from database
(defun c:RELOAD-LAYERS  () (c:LOAD-LAYERS))                    ; RELOAD-LAYERS  -> Load/Sync standard layers from database
(defun c:DCL            () (c:LOAD-DEFAULT-CURRENT-LAYERS))    ; DCL            -> Apply default CLAYER/DIMLAYER/HPLAYER/HPCOLOR
(defun c:DEFAULT-LAYERS () (c:LOAD-DEFAULT-CURRENT-LAYERS))    ; DEFAULT-LAYERS -> Apply default CLAYER/DIMLAYER/HPLAYER/HPCOLOR
(defun c:BLL            () (c:BUILD-LAYER-LEGEND))             ; BLL            -> Draw model-space layer legend
(defun c:LAYER-LEGEND   () (c:BUILD-LAYER-LEGEND))             ; LAYER-LEGEND   -> Draw model-space layer legend
(defun c:RSV            () (c:APPLY-SYSVARS))                  ; RSV            -> Re-apply recommended system variables
(defun c:WR             () (c:WIPEOUTRECTANGLE))               ; WR             -> Draw rectangle and convert to wipeout
(defun c:QA             () (c:PUA))                            ; QA             -> Deep purge and audit
(defun c:LST            () (c:LOAD-STYLES))                    ; LST            -> Load standard text & dim styles
(defun c:TESS           () (c:TESSELLATE))                     ; TESS           -> Tessellate curves/polylines to faceted polylines
(defun c:2PL            () (c:ANY2PL))                         ; 2PL            -> Universal entity-to-LWPOLYLINE converter (ANY2PL)
(defun c:CADSETTINGS    () (c:CAD-SETTINGS))                   ; CADSETTINGS    -> Open CAD-SETTINGS dialog

;;; ==========================================================================
;;; FUTURE DRAFTING ALIASES TEMPLATE (USER-EXTENSIBLE)
;;; ==========================================================================
;;; Use the patterns below to add high-value shortcuts as your workflow evolves:
;;;
;;; Pattern 1: Standard Single-Command Shortcut
;;; (defun c:XC () (command "_.XCLIP")      (princ)) ; XC -> Clip XREF or Block boundaries
;;; (defun c:XR () (command "_.XREF")       (princ)) ; XR -> Launch External References Palette
;;; (defun c:PR () (command "_.PROPERTIES") (princ)) ; PR -> Toggle Properties Inspector Palette
;;;
;;; Pattern 2: Dialog-Invoking Shortcut (requires initdia to prevent CLI prompting)
;;; (defun c:PU () (initdia) (command "_.PURGE")  (princ)) ; PU -> Launch Purge dialog box
;;; (defun c:FD () (initdia) (command "_.FIND")   (princ)) ; FD -> Launch Find & Replace Text dialog
;;; (defun c:VP () (initdia) (command "_.VPORTS") (princ)) ; VP -> Launch Viewports configuration dialog
;;;
;;; Pattern 3: Environment/Sysvar Toggles
;;; (defun c:TI () (setvar "TILEMODE" (if (= (getvar "TILEMODE") 1) 0 1)) (princ)) ; TI -> Toggle Model/Paper tab
;;;
;;; Pattern 4: Multi-Action Macro with Atomic Undo
;;; (defun c:MYMACRO (/ ss)
;;;   (if (setq ss (ssget))
;;;     (progn
;;;       (CadSetup:UndoStart)
;;;       ;; ... your commands here ...
;;;       (CadSetup:UndoEnd)))
;;;   (princ))

(if *CadSetup-Debug*
  (princ "\n[99_Aliases.lsp] Consolidated personal aliases loaded successfully.")
)
(princ)
