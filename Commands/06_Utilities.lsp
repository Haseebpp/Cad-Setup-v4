;;; ==========================================================================
;;; 06_Utilities.lsp - Drawing Cleanup, Measurement, System Fixes & Utilities
;;; Layer: Commands (Priority 06)
;;; Author   : Haseeb
;;; Commands : TC, BBOX, FH, FV, CTRANS, CANNO (CA), SVCA (VSCA), FL0, HSCALE (HSC), HROT (HR), PUA (QA), FIXSELECT, FIXBOX, WF, WR, LOAD-STYLES (LST), TESSELLATE (TESS)
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 1. MEASUREMENT & CALCULATION
;;; --------------------------------------------------------------------------

;; TC : Total Curve & Length Calculator (Lines, Polylines, Arcs, Splines, Circles)
;; Powered by CadSetup:GetTotalCurveLength from Helpers/Help_Geometry.lsp
(defun c:TC (/ ss total)
  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ "\nSelect lines, polylines, arcs, circles, or splines for total length: ")
      (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,ELLIPSE"))))
    )
  )
  (if ss
    (progn
      (setq total (CadSetup:GetTotalCurveLength ss))
      (princ (strcat "\n[TC] Total Length of " (itoa (sslength ss)) " object(s) = " (rtos total 2 4)))
    )
    (princ "\n[TC] No objects selected.")
  )
  (princ)
)


;;; --------------------------------------------------------------------------
;;; 2. BOUNDING BOX & GEOMETRY BOUNDS
;;; --------------------------------------------------------------------------

;; BBOX : Draw Automatic Bounding Box Rectangle Around Selected Objects
;; Powered by CadSetup:GetBoundingBoxUcs from Helpers/Help_Geometry.lsp
(defun c:BBOX (/ *error* ss bbox p1 p2 oldCmd)
  (setq oldCmd (getvar 'cmdecho))

  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (CadSetup:UndoReset)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[BBOX] Error: " msg))
    )
    (princ)
  )

  (setvar 'cmdecho 0)

  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ "\nSelect objects to draw bounding box around: ")
      (setq ss (ssget))
    )
  )
  (if ss
    (progn
      (CadSetup:UndoStart)
      (setq bbox (CadSetup:GetBoundingBoxUcs ss))
      (if bbox
        (progn
          (setq p1 (car bbox)
                p2 (cadr bbox))
          (command "._rectang" "_non" p1 "_non" p2)
          (princ "\n[BBOX] Bounding box rectangle drawn.")
        )
        (princ "\n[BBOX] Could not calculate bounding box for selected entities.")
      )
      (CadSetup:UndoEnd)
    )
    (princ "\n[BBOX] No objects selected.")
  )
  (setvar 'cmdecho oldCmd)
  (princ)
)


;;; --------------------------------------------------------------------------
;;; 2b. WORLD-AXIS BOUNDING-CENTER FLIP (FH, FV)
;;; --------------------------------------------------------------------------

;; _CadSetup-FlipWorld - Mirrors unlocked selection around collective WCS bounding center
;; axis: 'FLIP_H (mirror across World Y-axis) or 'FLIP_V (mirror across World X-axis)
(defun _CadSetup-FlipWorld (axis cmdName / *error* oldCmd ss i ent layRec unlockedEnts
                                           skippedLocked bbox mid pt2 obj newObj delRes count)
  (defun *error* (msg)
    (if oldCmd (setvar 'cmdecho oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[" cmdName "] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar 'cmdecho))
  (setvar 'cmdecho 0)

  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ (strcat "\nSelect objects to flip "
                     (if (eq axis 'FLIP_H) "horizontally" "vertically")
                     " [" cmdName "]: "))
      (setq ss (ssget "_:L"))
    )
  )

  (if (and ss (> (sslength ss) 0))
    (progn
      (sssetfirst nil nil)
      (setq i 0 skippedLocked 0 unlockedEnts nil)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              layRec (tblsearch "LAYER" (cdr (assoc 8 (entget ent)))))
        (if (and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
          (setq skippedLocked (1+ skippedLocked))
          (setq unlockedEnts (cons ent unlockedEnts))
        )
        (setq i (1+ i))
      )
      (setq unlockedEnts (reverse unlockedEnts))

      (if unlockedEnts
        (progn
          (setq bbox (CadSetup:GetBoundingBoxWcs unlockedEnts))
          (if bbox
            (progn
              (setq mid (CadSetup:MidPoint (car bbox) (cadr bbox))
                    pt2 (if (eq axis 'FLIP_H)
                          (list (car mid) (+ (cadr mid) 100.0) (caddr mid))
                          (list (+ (car mid) 100.0) (cadr mid) (caddr mid))))
              (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
              (setq count 0)
              (foreach ent unlockedEnts
                (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                (if (and (not (vl-catch-all-error-p obj)) obj)
                  (progn
                    (setq newObj (vl-catch-all-apply 'vla-mirror
                                   (list obj (vlax-3d-point mid) (vlax-3d-point pt2))))
                    (if (not (vl-catch-all-error-p newObj))
                      (progn
                        (setq delRes (vl-catch-all-apply 'vla-delete (list obj)))
                        (if (vl-catch-all-error-p delRes)
                          (vl-catch-all-apply 'vla-delete (list newObj))
                          (progn
                            (vl-catch-all-apply 'vla-update (list newObj))
                            (setq count (1+ count))
                          )
                        )
                      )
                    )
                  )
                )
              )
              (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
              (princ (strcat "\n[" cmdName "] Flipped " (itoa count) " object(s) around WCS bounding center."
                             (if (> skippedLocked 0)
                               (strcat " (" (itoa skippedLocked) " on locked layer(s) skipped.)")
                               "")))
            )
            (princ (strcat "\n[" cmdName "] Could not calculate bounding box for selected objects."))
          )
        )
        (princ (strcat "\n[" cmdName "] All selected objects are on locked layers."))
      )
    )
    (princ (strcat "\n[" cmdName "] No objects selected."))
  )

  (setvar 'cmdecho oldCmd)
  (princ)
)

;; FH : Flip Horizontally across World Y-axis through selection bounding center
(defun c:FH () (_CadSetup-FlipWorld 'FLIP_H "FH"))

;; FV : Flip Vertically across World X-axis through selection bounding center
(defun c:FV () (_CadSetup-FlipWorld 'FLIP_V "FV"))


;;; --------------------------------------------------------------------------
;;; 3. OBJECT PROPERTIES & GEOMETRY MODIFIERS
;;; --------------------------------------------------------------------------

;; CTRANS : Set Object Transparency (0 to 90, ByLayer, ByBlock)
;; Recursively applies transparency across nested blocks and sub-entities
(defun c:CTRANS (/ *error* oldCmd ss val acadApp doc blocks
                   processedBlocks blkDefCount nestedCount i ent obj atts
                   _SetObjTransparency _ProcessBlockDef)
  (setq oldCmd (getvar "CMDECHO"))

  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[CTRANS] Error: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)

  ;; 1. Support implied pre-selection (Pickfirst) or prompt for selection
  (setq ss (ssget "_I"))
  (if (not ss)
    (progn
      (princ "\nSelect objects to change transparency: ")
      (setq ss (ssget))
    )
  )

  (if (and ss (> (sslength ss) 0))
    (progn
      ;; 2. Prompt for Transparency Value (0 to 90, ByLayer, ByBlock with session default)
      (if (not (and (boundp '*CadSetup-LastTransparency*)
                    (or (and (numberp *CadSetup-LastTransparency*)
                             (>= *CadSetup-LastTransparency* 0)
                             (<= *CadSetup-LastTransparency* 90))
                        (member (strcase (vl-princ-to-string *CadSetup-LastTransparency*))
                                '("BYLAYER" "BYBLOCK")))))
        (setq *CadSetup-LastTransparency* 50)
      )

      (initget 4 "ByLayer ByBlock")
      (setq val (getint (strcat "\nEnter transparency value (0 to 90), [ByLayer/ByBlock] <"
                                (if (numberp *CadSetup-LastTransparency*)
                                  (itoa *CadSetup-LastTransparency*)
                                  (vl-princ-to-string *CadSetup-LastTransparency*))
                                ">: ")))

      (cond
        ((null val)
         (setq val *CadSetup-LastTransparency*))
        ((numberp val)
         (setq *CadSetup-LastTransparency* val))
        ((= (type val) 'STR)
         (setq *CadSetup-LastTransparency* val))
      )

      (if (or (and (numberp val) (>= val 0) (<= val 90))
              (and (= (type val) 'STR) (member (strcase val) '("BYLAYER" "BYBLOCK"))))
        (progn
          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (setq acadApp         (if (boundp 'CadSetup:GetAcad) (CadSetup:GetAcad) (vlax-get-acad-object))
                doc             (if (boundp 'CadSetup:GetDoc)  (CadSetup:GetDoc)  (if acadApp (vla-get-activedocument acadApp)))
                blocks          (if doc (vla-get-blocks doc) nil)
                processedBlocks nil
                blkDefCount     0
                nestedCount     0
                i               0)

          ;; Local helper: Safely set transparency on any VLA object / ENAME
          (defun _SetObjTransparency (o tVal / strVal res ename ed alpha dxf440)
            (cond
              ((boundp 'CadSetup:SetEntityTransparency)
               (CadSetup:SetEntityTransparency o tVal))
              (t
               (if (and o (not (vl-catch-all-error-p o)))
                 (progn
                   (if (= (type o) 'ENAME)
                     (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list o)))
                   )
                   (if (and o (not (vl-catch-all-error-p o)) (= (type o) 'VLA-OBJECT))
                     (progn
                       (setq strVal (cond
                                      ((numberp tVal) (itoa (fix tVal)))
                                      ((= (type tVal) 'STR) tVal)
                                      (t "0")))
                       ;; Method 1: ActiveX EntityTransparency property
                       (setq res (vl-catch-all-apply 'vlax-put-property (list o 'EntityTransparency strVal)))
                       (if (vl-catch-all-error-p res)
                         (setq res (vl-catch-all-apply 'vlax-put-property (list o 'Transparency strVal)))
                       )
                       ;; Method 2: DXF Group 440 via entmod
                       (if (vl-catch-all-error-p res)
                         (progn
                           (setq ename (vl-catch-all-apply 'vlax-vla-object->ename (list o)))
                           (if (and ename (not (vl-catch-all-error-p ename)) (= (type ename) 'ENAME) (setq ed (entget ename)))
                             (progn
                               (cond
                                 ((numberp tVal)
                                  (setq alpha (fix (+ 0.5 (* 255.0 (/ (- 100 (max 0 (min 90 tVal))) 100.0)))))
                                  (setq dxf440 (+ 33554432 alpha)))
                                 ((= (strcase strVal) "BYBLOCK")
                                  (setq dxf440 16777216))
                                 (t ; ByLayer
                                  (setq dxf440 0))
                               )
                               (if (assoc 440 ed)
                                 (entmod (subst (cons 440 dxf440) (assoc 440 ed) ed))
                                 (entmod (append ed (list (cons 440 dxf440))))
                               )
                             )
                           )
                         )
                       )
                       T
                     )
                     nil
                   )
                 )
                 nil
               )
              )
            )
          )

          ;; Local recursive helper: Traverse and apply transparency across block definitions
          (defun _ProcessBlockDef (bName / blkDef subObj subName effName atts)
            (if (and bName
                     (= (type bName) 'STR)
                     (> (strlen bName) 0)
                     blocks
                     (not (member (strcase bName) processedBlocks)))
              (progn
                (setq processedBlocks (cons (strcase bName) processedBlocks))
                (setq blkDef (vl-catch-all-apply 'vla-item (list blocks bName)))
                (if (and (not (vl-catch-all-error-p blkDef))
                         blkDef
                         (= (type blkDef) 'VLA-OBJECT)
                         (not (and (vlax-property-available-p blkDef 'IsLayout)
                                   (= (vlax-get-property blkDef 'IsLayout) :vlax-true)))
                         (not (and (vlax-property-available-p blkDef 'IsXref)
                                   (= (vlax-get-property blkDef 'IsXref) :vlax-true))))
                  (progn
                    (setq blkDefCount (1+ blkDefCount))
                    (vlax-for subObj blkDef
                      ;; Apply transparency to every entity inside the block definition
                      (_SetObjTransparency subObj val)
                      (setq subName (vla-get-objectname subObj))
                      ;; If the sub-entity is a nested block reference, process it and recurse!
                      (if (= subName "AcDbBlockReference")
                        (progn
                          (setq nestedCount (1+ nestedCount))
                          ;; Apply transparency to attributes if any
                          (if (and (vlax-property-available-p subObj 'HasAttributes)
                                   (= (vla-get-hasattributes subObj) :vlax-true))
                            (progn
                              (setq atts (vl-catch-all-apply 'vlax-invoke (list subObj 'getattributes)))
                              (if (and (not (vl-catch-all-error-p atts)) (listp atts))
                                (foreach att atts (_SetObjTransparency att val))
                              )
                            )
                          )
                          ;; Recurse into nested block definition
                          (if (vlax-property-available-p subObj 'effectivename)
                            (setq effName (vla-get-effectivename subObj))
                            (setq effName (vla-get-name subObj))
                          )
                          (if effName (_ProcessBlockDef effName))
                          (_ProcessBlockDef (vla-get-name subObj))
                        )
                      )
                    )
                  )
                )
              )
            )
          )

          ;; 3. Process Selected Top-Level Objects & Nested Blocks
          (while (< i (sslength ss))
            (setq ent (ssname ss i))
            (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
            (if (and (not (vl-catch-all-error-p obj)) (= (type obj) 'VLA-OBJECT))
              (progn
                ;; Apply transparency to the top-level entity
                (_SetObjTransparency obj val)
                ;; If it's a block reference, update its attributes & nested block definitions
                (if (= (vla-get-objectname obj) "AcDbBlockReference")
                  (progn
                    (if (and (vlax-property-available-p obj 'HasAttributes)
                             (= (vla-get-hasattributes obj) :vlax-true))
                      (progn
                        (setq atts (vl-catch-all-apply 'vlax-invoke (list obj 'getattributes)))
                        (if (and (not (vl-catch-all-error-p atts)) (listp atts))
                          (foreach att atts (_SetObjTransparency att val))
                        )
                      )
                    )
                    (if (vlax-property-available-p obj 'effectivename)
                      (_ProcessBlockDef (vla-get-effectivename obj))
                    )
                    (_ProcessBlockDef (vla-get-name obj))
                  )
                )
              )
            )
            (setq i (1+ i))
          )

          ;; 4. Regenerate viewports if any block definitions were modified
          (if (and doc (> blkDefCount 0))
            (vl-catch-all-apply 'vla-regen (list doc (if (boundp 'acAllViewports) acAllViewports 1)))
          )

          ;; 5. Ensure AutoCAD displays transparency on-screen
          (if (= (getvar "TRANSPARENCYDISPLAY") 0)
            (progn
              (setvar "TRANSPARENCYDISPLAY" 1)
              (princ "\n[CTRANS] Enabled TRANSPARENCYDISPLAY (1) for on-screen transparency.")
            )
          )

          ;; 6. Retain selection for immediate follow-up editing
          (sssetfirst nil ss)

          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          (princ (strcat "\n[CTRANS] Transparency set to "
                         (if (numberp val) (strcat (itoa val) "%") val)
                         " for "
                         (itoa (sslength ss))
                         " object(s)"
                         (if (> blkDefCount 0)
                           (strcat " (" (itoa blkDefCount) " block definition(s)"
                                   (if (> nestedCount 0)
                                     (strcat ", " (itoa nestedCount) " nested block(s)")
                                     ""
                                   )
                                   " updated)")
                           "")
                         "."))
        )
        (princ "\n[CTRANS] Invalid transparency value. Must be between 0 and 90, ByLayer, or ByBlock.")
      )
    )
    (princ "\n[CTRANS] No objects selected.")
  )
  (setvar "CMDECHO" oldCmd)
  (princ)
)


;; ---------------------------------------------------------------------------
;; CANNO (Alias: CA) : Advanced Annotative Scale Manager
;; ---------------------------------------------------------------------------
;; Direct numeric/ratio input, append/remove/replace modes, multi-scale lists,
;; Viewport/Match/Inspect/List/Reset actions, Pickfirst support, and inline
;; per-drawing Settings (S).
;; ---------------------------------------------------------------------------

(defun _Canno-InitSettings (resetFlag)
  (if (or resetFlag (not (boundp '*CadSetup-Canno-Initialized*)))
    (setq *CadSetup-Canno-Filter*      "ALL" ; "ALL" or "DIMS"
          *CadSetup-Canno-AutoConvert* nil   ; nil=Off (skip non-annotative), T=On
          *CadSetup-Canno-SyncCanno*   T     ; T=On (sync Model CANNOSCALE / zoom active VP on Replace), nil=Off
          *CadSetup-Canno-KeepSel*     T     ; T=On (keep Pickfirst highlight), nil=Off
          *CadSetup-Canno-AutoCreate*  T     ; T=On (auto-register missing scales), nil=Off
          *CadSetup-Canno-AutoReset*   T     ; T=On (run ANNORESET after scale changes), nil=Off
          *CadSetup-Canno-VpResize*    T     ; T=On (proportionally resize viewport frame on scale change), nil=Off
          *CadSetup-Canno-Initialized* T)
  )
)

(defun _Canno-Join (sep items / out)
  (if (fboundp 'CadSetup:JoinStrings)
    (CadSetup:JoinStrings sep items)
    (if items
      (progn
        (setq out (car items))
        (foreach it (cdr items)
          (setq out (strcat out sep it))
        )
        out
      )
      ""
    )
  )
)

(defun _Canno-SplitByComma (str / pos res)
  (while (setq pos (vl-string-search "," str))
    (setq res (cons (vl-string-trim " \t" (substr str 1 pos)) res)
          str (substr str (+ pos 2)))
  )
  (reverse (cons (vl-string-trim " \t" str) res))
)

(defun _Canno-ParsePositiveNum (s / len i ch dotCount digitCount ok val)
  (setq s (vl-string-trim " \t" s))
  (if (and s (> (setq len (strlen s)) 0))
    (progn
      (setq i 1 dotCount 0 digitCount 0 ok T)
      (while (and ok (<= i len))
        (setq ch (substr s i 1))
        (cond
          ((and (>= (ascii ch) 48) (<= (ascii ch) 57))
           (setq digitCount (1+ digitCount)))
          ((= ch ".")
           (setq dotCount (1+ dotCount))
           (if (> dotCount 1) (setq ok nil)))
          (t (setq ok nil))
        )
        (setq i (1+ i))
      )
      (if (and ok (> digitCount 0))
        (progn
          (setq val (atof s))
          (if (> val 0.0) val nil)
        )
        nil
      )
    )
    nil
  )
)

(defun _Canno-ParseScaleList (rawStr / tokens valid result tok colonPos pVal dVal scStr)
  (setq tokens (_Canno-SplitByComma rawStr)
        valid  T
        result nil)
  (foreach tok tokens
    (setq scStr nil)
    (if valid
      (if (= tok "")
        (setq valid nil)
        (if (setq colonPos (vl-string-search ":" tok))
          (progn
            (setq pVal (_Canno-ParsePositiveNum (substr tok 1 colonPos))
                  dVal (_Canno-ParsePositiveNum (substr tok (+ colonPos 2))))
            (if (and pVal dVal (null (vl-string-search ":" (substr tok (+ colonPos 2)))))
              (setq scStr (strcat (CadSetup:FormatScaleNumber pVal) ":" (CadSetup:FormatScaleNumber dVal)))
              (setq valid nil)
            )
          )
          (progn
            (setq dVal (_Canno-ParsePositiveNum tok))
            (if dVal
              (setq scStr (strcat "1:" (CadSetup:FormatScaleNumber dVal)))
              (setq valid nil)
            )
          )
        )
      )
    )
    (if (and valid scStr (not (vl-some '(lambda (x) (= (strcase x) (strcase scStr))) result)))
      (setq result (append result (list scStr)))
    )
  )
  (if (and valid result) result nil)
)

(defun _Canno-GetCurrentScale ( / sc)
  (setq sc (getvar "CANNOSCALE"))
  (if (and (= (getvar "TILEMODE") 0) (> (getvar "CVPORT") 1)
           (or (null sc) (= sc "")))
    (setq sc (CadSetup:GetViewportScaleName (CadSetup:GetActiveViewportObject)))
  )
  (if (and sc (= (type sc) 'STR) (> (strlen sc) 0))
    sc
    "1:1"
  )
)

(defun _Canno-EntityFilterPattern (forceAll)
  (if (or forceAll (= *CadSetup-Canno-Filter* "ALL"))
    "*DIMENSION,LEADER,MULTILEADER,TEXT,MTEXT,TOLERANCE,HATCH,ATTDEF,INSERT"
    "*DIMENSION,LEADER,MULTILEADER"
  )
)

(defun _Canno-PrintSettings ()
  (princ (strcat
    "\n[CANNO Settings] "
    "Filter=" (if (= *CadSetup-Canno-Filter* "ALL") "All" "Dims")
    " | Convert=" (if *CadSetup-Canno-AutoConvert* "On" "Off")
    " | Sync=" (if *CadSetup-Canno-SyncCanno* "On" "Off")
    " | Keep=" (if *CadSetup-Canno-KeepSel* "On" "Off")
    " | AutoCreate=" (if *CadSetup-Canno-AutoCreate* "On" "Off")
    " | AutoReset=" (if *CadSetup-Canno-AutoReset* "On" "Off")
    " | VpResize=" (if *CadSetup-Canno-VpResize* "On" "Off")))
)

(defun _Canno-SettingsLoop ( / done opt)
  (setq done nil)
  (while (not done)
    (_Canno-PrintSettings)
    (initget "Filter Convert Sync Keep Autocreate Reset Vpresize Defaults eXit")
    (setq opt (getkword "\n[CANNO Settings] Toggle [Filter/Convert/Sync/Keep/Autocreate/Reset/Vpresize/Defaults/eXit] <eXit>: "))
    (cond
      ((or (null opt) (= opt "eXit"))
       (setq done T))
      ((= opt "Filter")
       (setq *CadSetup-Canno-Filter*
             (if (= *CadSetup-Canno-Filter* "ALL") "DIMS" "ALL")))
      ((= opt "Convert")
       (setq *CadSetup-Canno-AutoConvert* (not *CadSetup-Canno-AutoConvert*)))
      ((= opt "Sync")
       (setq *CadSetup-Canno-SyncCanno* (not *CadSetup-Canno-SyncCanno*)))
      ((= opt "Keep")
       (setq *CadSetup-Canno-KeepSel* (not *CadSetup-Canno-KeepSel*)))
      ((= opt "Autocreate")
       (setq *CadSetup-Canno-AutoCreate* (not *CadSetup-Canno-AutoCreate*)))
      ((= opt "Reset")
       (setq *CadSetup-Canno-AutoReset* (not *CadSetup-Canno-AutoReset*)))
      ((= opt "Vpresize")
       (setq *CadSetup-Canno-VpResize* (not *CadSetup-Canno-VpResize*)))
      ((= opt "Defaults")
       (_Canno-InitSettings T)
       (princ "\n[CANNO] Settings restored to defaults."))
    )
  )
)

(defun _Canno-ListDrawingScales ( / scales curSc formatted)
  (setq scales (CadSetup:GetScaleListNames)
        curSc  (_Canno-GetCurrentScale))
  (if scales
    (progn
      (setq formatted
        (mapcar '(lambda (s)
                   (if (= (strcase s) (strcase curSc))
                     (strcat "[" s "*]")
                     s))
                scales))
      (princ (strcat "\n[CANNO] Drawing scales (" (itoa (length scales)) ", * = current): "
                     (_Canno-Join ", " formatted)))
    )
    (princ "\n[CANNO] No scales found in drawing scale list.")
  )
)

(defun _Canno-SplitSelection (rawSS forceAll / pat annoSS vpSS i ent ed etype vpId)
  (setq pat    (_Canno-EntityFilterPattern forceAll)
        annoSS (ssadd)
        vpSS   (ssadd))
  (if (and rawSS (> (sslength rawSS) 0))
    (progn
      (setq i 0)
      (while (< i (sslength rawSS))
        (setq ent   (ssname rawSS i)
              ed    (entget ent)
              etype (if ed (cdr (assoc 0 ed)) nil))
        (cond
          ((and etype (= etype "VIEWPORT")
                (setq vpId (cdr (assoc 69 ed)))
                (> vpId 1))
           (ssadd ent vpSS))
          ((and etype (wcmatch etype pat))
           (ssadd ent annoSS))
        )
        (setq i (1+ i))
      )
    )
  )
  (list annoSS vpSS)
)

(defun _Canno-AcquireSelection (preSS promptMsg forceAll includeVPs / split annoSS vpSS filterPat ss)
  (if (and preSS (> (sslength preSS) 0))
    (progn
      (sssetfirst nil nil)
      (setq split  (_Canno-SplitSelection preSS forceAll)
            annoSS (nth 0 split)
            vpSS   (nth 1 split))
    )
    (setq annoSS (ssadd)
          vpSS   (ssadd))
  )
  (if (or (> (sslength annoSS) 0)
          (and includeVPs (> (sslength vpSS) 0)))
    (list annoSS (if includeVPs vpSS (ssadd)))
    (progn
      (princ promptMsg)
      (setq filterPat (if includeVPs
                        (strcat (_Canno-EntityFilterPattern forceAll) ",VIEWPORT")
                        (_Canno-EntityFilterPattern forceAll)))
      (setq ss (ssget (list (cons 0 filterPat))))
      (if ss
        (progn
          (setq split (_Canno-SplitSelection ss forceAll))
          (list (nth 0 split) (if includeVPs (nth 1 split) (ssadd)))
        )
        (list (ssadd) (ssadd))
      )
    )
  )
)

(defun _Canno-GetPreviewScale (preSS / split annoSS vpSS i n sc)
  (setq sc nil)
  (if (and preSS (> (sslength preSS) 0))
    (progn
      (setq split  (_Canno-SplitSelection preSS nil)
            annoSS (nth 0 split)
            vpSS   (nth 1 split))
      (cond
        ;; 1. First annotative object's primary scale (respects active Filter)
        ((> (sslength annoSS) 0)
         (setq i 0 n (sslength annoSS))
         (while (and (< i n) (null sc))
           (setq sc (CadSetup:GetEntityPrimaryAnnoScale (ssname annoSS i))
                 i  (1+ i))
         )
        )
        ;; 2. Viewports-only selection: first viewport's scale
        ((> (sslength vpSS) 0)
         (setq sc (CadSetup:GetEntityPrimaryAnnoScale (ssname vpSS 0)))
        )
      )
    )
  )
  sc
)

(defun _Canno-InspectVPs (vpSS / n i ent ed lay vpObj lockVal lockTag sc)
  (setq n (if vpSS (sslength vpSS) 0))
  (if (> n 0)
    (progn
      (princ (strcat "\n[CANNO] Inspecting " (itoa n) " viewport(s):"))
      (setq i 0)
      (while (< i n)
        (setq ent     (ssname vpSS i)
              ed      (entget ent)
              lay     (cdr (assoc 8 ed))
              vpObj   (vl-catch-all-apply 'vlax-ename->vla-object (list ent))
              lockVal (if (and vpObj (not (vl-catch-all-error-p vpObj)))
                        (vl-catch-all-apply 'vla-get-displaylocked (list vpObj))
                        nil)
              lockTag (if (and (not (vl-catch-all-error-p lockVal)) (= lockVal :vlax-true))
                        "Locked"
                        "Unlocked")
              sc      (CadSetup:GetViewportScaleName ent))
        (princ (strcat "\n  - VIEWPORT [" lay "] (" lockTag "): "
                       (if sc sc "(unknown scale)")))
        (setq i (1+ i))
      )
    )
  )
)

(defun _Canno-InspectSS (ss / n i ent ed etype lay isAnno scs key groups pair)
  (setq n (if ss (sslength ss) 0))
  (if (= n 0)
    (princ "\n[CANNO] No annotative-capable objects selected to inspect.")
    (if (<= n 15)
      (progn
        (princ (strcat "\n[CANNO] Inspecting " (itoa n) " object(s):"))
        (setq i 0)
        (while (< i n)
          (setq ent    (ssname ss i)
                ed     (entget ent)
                etype  (cdr (assoc 0 ed))
                lay    (cdr (assoc 8 ed))
                isAnno (CadSetup:IsEntityAnnotative ent)
                scs    (if isAnno (CadSetup:GetEntityAnnoScales ent) nil))
          (princ (strcat "\n  - " etype " [" lay "]: "
                         (if isAnno
                           (if scs (_Canno-Join ", " scs) "(Annotative, no scales)")
                           "Non-annotative")))
          (setq i (1+ i))
        )
      )
      (progn
        (setq groups nil i 0)
        (while (< i n)
          (setq ent    (ssname ss i)
                ed     (entget ent)
                etype  (cdr (assoc 0 ed))
                isAnno (CadSetup:IsEntityAnnotative ent)
                scs    (if isAnno (CadSetup:GetEntityAnnoScales ent) nil)
                key    (strcat etype " -> "
                               (if isAnno
                                 (if scs (_Canno-Join ", " scs) "(Annotative, no scales)")
                                 "Non-annotative")))
          (if (setq pair (assoc key groups))
            (setq groups (subst (cons key (1+ (cdr pair))) pair groups))
            (setq groups (append groups (list (cons key 1))))
          )
          (setq i (1+ i))
        )
        (princ (strcat "\n[CANNO] Inspected " (itoa n) " object(s) (grouped):"))
        (foreach pair groups
          (princ (strcat "\n  - (" (itoa (cdr pair)) "x) " (car pair)))
        )
      )
    )
  )
)

(defun _Canno-ResolveTargetScales (rawScales mode / canonList createdList missingList sc canon)
  (setq canonList nil createdList nil missingList nil)
  (foreach sc rawScales
    (setq canon (CadSetup:FindCanonicalScaleName sc))
    (cond
      (canon
       (setq canonList (append canonList (list canon))))
      ((eq mode 'REMOVE)
       (setq canonList (append canonList (list sc))))
      (*CadSetup-Canno-AutoCreate*
       (CadSetup:EnsureAnnoScale sc nil nil)
       (setq canon (CadSetup:FindCanonicalScaleName sc))
       (if canon
         (progn
           (setq canonList   (append canonList (list canon))
                 createdList (append createdList (list canon)))
         )
         (setq missingList (append missingList (list sc)))
       ))
      (t
       (setq missingList (append missingList (list sc))))
    )
  )
  (list canonList createdList missingList)
)

(defun _Canno-IsLockedLayer (ent / ed layRec)
  (and (setq ed (entget ent))
       (setq layRec (tblsearch "LAYER" (cdr (assoc 8 ed))))
       (= (logand (cdr (assoc 70 layRec)) 4) 4))
)

(defun c:CANNO ( / *error* oldCmd oldAnnoVis preSS preSplit previewScale curScale promptDefault
                   done rawInput trimInput upperInput
                   action mode targetScales vpPick vpEnt vpScale srcPick srcEnt srcScales
                   resolved canonScales createdScales missingScales
                   selSplit targetSS vpSS combSS n i ent status modSS keepSS resetSS
                   cntUpdated cntUnchanged cntNonAnno cntLocked cntProtected cntFailed cntRelocked
                   modeLabel extras syncRes targetVpScale )
  (_Canno-InitSettings nil)
  (setq oldCmd     (getvar "CMDECHO")
        oldAnnoVis (getvar "ANNOALLVISIBLE"))

  (defun *error* (msg)
    (if oldAnnoVis (vl-catch-all-apply 'setvar (list "ANNOALLVISIBLE" oldAnnoVis)))
    (if oldCmd     (vl-catch-all-apply 'setvar (list "CMDECHO" oldCmd)))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[CANNO] Error: " msg))
    )
    (princ)
  )

  ;; Capture Pickfirst selection BEFORE prompting so Settings/List never loses it
  (setq preSS        (ssget "_I")
        previewScale (_Canno-GetPreviewScale preSS))
  (if (and preSS (> (sslength preSS) 0))
    (progn
      (setq preSplit (_Canno-SplitSelection preSS nil))
      (if (and (= (sslength (nth 0 preSplit)) 0) (> (sslength (nth 1 preSplit)) 0))
        (princ (strcat "\n[CANNO] " (itoa (sslength (nth 1 preSplit))) " viewport(s) pre-selected"
                       (if previewScale (strcat " (current: " previewScale ").") ".")))
        (princ (strcat "\n[CANNO] " (itoa (sslength preSS)) " pre-selected object(s)"
                       (if previewScale (strcat " (first: " previewScale ").") ".")))
      )
    )
  )

  ;; 1. Main interactive prompt loop (Settings & List return here cleanly)
  (setq done nil action nil mode nil targetScales nil)
  (while (not done)
    (setq curScale      (_Canno-GetCurrentScale)
          previewScale  (_Canno-GetPreviewScale preSS)
          promptDefault (if previewScale previewScale curScale))
    (setq rawInput
      (getstring nil
        (strcat "\n[CANNO] Scale (N/+N/-N/N,N/P:D) [Viewport/Match/Inspect/List/Reset/Settings] <"
                promptDefault ">: ")))
    (setq trimInput  (if rawInput (vl-string-trim " \t" rawInput) "")
          upperInput (strcase trimInput))

    (cond
      ;; Empty Enter -> replace with inline default (first pre-selected object's scale, or current CANNOSCALE)
      ((= upperInput "")
       (setq action 'APPLY mode 'REPLACE targetScales (list promptDefault) done T))

      ;; "+" -> append current drawing CANNOSCALE
      ((= upperInput "+")
       (setq action 'APPLY mode 'ADD targetScales (list curScale) done T))

      ;; "-" -> remove current drawing CANNOSCALE
      ((= upperInput "-")
       (setq action 'APPLY mode 'REMOVE targetScales (list curScale) done T))

      ;; Settings submenu
      ((member upperInput '("S" "SET" "SETTINGS"))
       (_Canno-SettingsLoop))

      ;; List drawing scales
      ((member upperInput '("L" "LIST" "?"))
       (_Canno-ListDrawingScales))

      ;; Inspect objects
      ((member upperInput '("I" "INSPECT"))
       (setq action 'INSPECT done T))

      ;; Reset annotative positions (ANNORESET)
      ((member upperInput '("R" "RESET"))
       (setq action 'RESET done T))

      ;; Viewport inherit (V / +V / -V)
      ((member upperInput '("V" "VP" "VIEWPORT" "+V" "+VP" "+VIEWPORT" "-V" "-VP" "-VIEWPORT"))
       (setq mode (cond
                    ((= (substr upperInput 1 1) "+") 'ADD)
                    ((= (substr upperInput 1 1) "-") 'REMOVE)
                    (t 'REPLACE)))
       (sssetfirst nil nil)
       (setq vpPick (entsel "\n[CANNO] Select viewport to inherit annotative scale from: "))
       (if (and vpPick (setq vpEnt (car vpPick)) (= (cdr (assoc 0 (entget vpEnt))) "VIEWPORT"))
         (progn
           (setq vpScale (CadSetup:GetViewportScaleName vpEnt))
           (if (and vpScale (= (type vpScale) 'STR) (> (strlen vpScale) 0))
             (progn
               (princ (strcat "\n[CANNO] Viewport scale resolved: \"" vpScale "\""))
               (setq action 'APPLY targetScales (list vpScale) done T)
             )
             (princ "\n[CANNO] Could not resolve annotative scale from that viewport.")
           )
         )
         (princ "\n[CANNO] No valid viewport selected.")
       ))

      ;; Match source annotative object (M / +M / -M)
      ((member upperInput '("M" "MATCH" "+M" "+MATCH" "-M" "-MATCH"))
       (setq mode (cond
                    ((= (substr upperInput 1 1) "+") 'ADD)
                    ((= (substr upperInput 1 1) "-") 'REMOVE)
                    (t 'REPLACE)))
       (sssetfirst nil nil)
       (setq srcPick (entsel "\n[CANNO] Select source annotative object to match scales from: "))
       (if (and srcPick (setq srcEnt (car srcPick)))
         (if (and (CadSetup:IsEntityAnnotative srcEnt)
                  (setq srcScales (CadSetup:GetEntityAnnoScales srcEnt))
                  (> (length srcScales) 0))
           (progn
             (princ (strcat "\n[CANNO] Matched scale(s): " (_Canno-Join ", " srcScales)))
             (setq action 'APPLY targetScales srcScales done T)
           )
           (princ "\n[CANNO] Picked object is not annotative or has no scales.")
         )
         (princ "\n[CANNO] No source object selected.")
       ))

      ;; Direct numeric / ratio / comma-list input (with optional leading + or -)
      (t
       (cond
         ((= (substr trimInput 1 1) "+")
          (setq mode 'ADD
                targetScales (_Canno-ParseScaleList (substr trimInput 2))))
         ((= (substr trimInput 1 1) "-")
          (setq mode 'REMOVE
                targetScales (_Canno-ParseScaleList (substr trimInput 2))))
         (t
          (setq mode 'REPLACE
                targetScales (_Canno-ParseScaleList trimInput)))
       )
       (if targetScales
         (setq action 'APPLY done T)
         (princ (strcat "\n[CANNO] Invalid input \"" trimInput
                        "\". Enter N, +N, -N, N,N, P:D, or [V/M/I/L/R/S]."))
       ))
    )
  )

  ;; 2. Execute selected action
  (cond
    ;; --- INSPECT ---
    ((eq action 'INSPECT)
     (setq selSplit (_Canno-AcquireSelection preSS "\nSelect objects or viewports to inspect scales [CANNO]: " T T)
           targetSS (nth 0 selSplit)
           vpSS     (nth 1 selSplit))
     (cond
       ((and (= (sslength targetSS) 0) (= (sslength vpSS) 0))
        (princ "\n[CANNO] No annotative-capable objects or viewports selected to inspect."))
       (t
        (if (> (sslength targetSS) 0) (_Canno-InspectSS targetSS))
        (if (> (sslength vpSS) 0) (_Canno-InspectVPs vpSS))
        (if *CadSetup-Canno-KeepSel*
          (progn
            (setq combSS (ssadd) i 0)
            (while (< i (sslength targetSS)) (ssadd (ssname targetSS i) combSS) (setq i (1+ i)))
            (setq i 0)
            (while (< i (sslength vpSS)) (ssadd (ssname vpSS i) combSS) (setq i (1+ i)))
            (if (> (sslength combSS) 0) (sssetfirst nil combSS))
          )
        )
       )
     )
    )

    ;; --- RESET (ANNORESET) ---
    ((eq action 'RESET)
     (setq selSplit (_Canno-AcquireSelection preSS
                      (strcat "\nSelect " (if (= *CadSetup-Canno-Filter* "ALL") "annotative objects" "dimensions/leaders")
                              " to reset positions [CANNO]: ")
                      nil nil)
           targetSS (nth 0 selSplit))
     (if (and targetSS (> (sslength targetSS) 0))
       (progn
         (setq resetSS (ssadd) cntLocked 0 cntNonAnno 0 i 0 n (sslength targetSS))
         (while (< i n)
           (setq ent (ssname targetSS i) i (1+ i))
           (cond
             ((_Canno-IsLockedLayer ent)
              (setq cntLocked (1+ cntLocked)))
             ((not (CadSetup:IsEntityAnnotative ent))
              (setq cntNonAnno (1+ cntNonAnno)))
             (t (ssadd ent resetSS))
           )
         )
         (if (> (sslength resetSS) 0)
           (progn
             (setvar "CMDECHO" 0)
             (setvar "ANNOALLVISIBLE" 1)
             (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
             (command "._ANNORESET" resetSS "")
             (while (> (getvar "CMDACTIVE") 0) (command ""))
             (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
             (setvar "ANNOALLVISIBLE" oldAnnoVis)
             (setvar "CMDECHO" oldCmd)
             (if *CadSetup-Canno-KeepSel* (sssetfirst nil resetSS))
             (princ (strcat "\n[CANNO] Reset annotative positions on " (itoa (sslength resetSS)) " object(s)."
                            (if (> cntNonAnno 0) (strcat " (" (itoa cntNonAnno) " non-annotative skipped)") "")
                            (if (> cntLocked 0) (strcat " (" (itoa cntLocked) " on locked layer skipped)") "")))
           )
           (princ (strcat "\n[CANNO] No unlocked annotative objects to reset."
                          (if (> cntNonAnno 0) (strcat " (" (itoa cntNonAnno) " non-annotative)") "")
                          (if (> cntLocked 0) (strcat " (" (itoa cntLocked) " locked)") "")))
         )
       )
       (princ "\n[CANNO] No matching objects selected.")
     )
    )

    ;; --- APPLY (REPLACE / ADD / REMOVE) ---
    ((eq action 'APPLY)
     ;; Resolve & auto-create scales BEFORE prompting for objects so AutoCreate=Off fails fast
     (setvar "CMDECHO" 0)
     (setq resolved      (_Canno-ResolveTargetScales targetScales mode)
           canonScales   (nth 0 resolved)
           createdScales (nth 1 resolved)
           missingScales (nth 2 resolved))
     (setvar "CMDECHO" oldCmd)

     (if missingScales
       (princ (strcat "\n[CANNO] Scale(s) not defined in drawing: " (_Canno-Join ", " missingScales)
                      " (AutoCreate is Off — enable in Settings)."))
       (progn
         (if createdScales
           (princ (strcat "\n[CANNO] Registered new scale(s): " (_Canno-Join ", " createdScales)))
         )
         (setq modeLabel (cond
                           ((eq mode 'ADD)    "add")
                           ((eq mode 'REMOVE) "remove")
                           (t                 "set")))
         (setq selSplit
           (_Canno-AcquireSelection preSS
             (strcat "\nSelect "
                     (if (= *CadSetup-Canno-Filter* "ALL") "objects/viewports" "dimensions/leaders/viewports")
                     " to " modeLabel " scale(s) [" (_Canno-Join ", " canonScales) "]"
                     (if (and *CadSetup-Canno-SyncCanno* (eq mode 'REPLACE))
                       " (or Enter to sync view only)"
                       "")
                     ": ")
             nil T))
         (setq targetSS (nth 0 selSplit)
               vpSS     (nth 1 selSplit))

         (setq syncRes nil)
         (cond
           ;; A. Annotative objects selected (takes precedence in mixed selections so Paper Space window-selects stay safe)
           ((and targetSS (> (sslength targetSS) 0))
            (setvar "CMDECHO" 0)
            (setvar "ANNOALLVISIBLE" 1)
            (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

            (setq modSS        (ssadd)
                  keepSS       (ssadd)
                  cntUpdated   0
                  cntUnchanged 0
                  cntNonAnno   0
                  cntLocked    0
                  cntProtected 0
                  cntFailed    0
                  i            0
                  n            (sslength targetSS))

            (while (< i n)
              (setq ent (ssname targetSS i) i (1+ i))
              (if (_Canno-IsLockedLayer ent)
                (setq cntLocked (1+ cntLocked))
                (progn
                  (setq status (CadSetup:ModifyEntityAnnoScales ent mode canonScales *CadSetup-Canno-AutoConvert*))
                  (cond
                    ((eq status 'UPDATED)
                     (setq cntUpdated (1+ cntUpdated))
                     (ssadd ent modSS)
                     (ssadd ent keepSS))
                    ((eq status 'PARTIAL-PROTECTED)
                     (setq cntUpdated   (1+ cntUpdated)
                           cntProtected (1+ cntProtected))
                     (ssadd ent modSS)
                     (ssadd ent keepSS))
                    ((eq status 'UNCHANGED)
                     (setq cntUnchanged (1+ cntUnchanged))
                     (ssadd ent keepSS))
                    ((eq status 'PROTECTED-LAST-SCALE)
                     (setq cntProtected (1+ cntProtected))
                     (ssadd ent keepSS))
                    ((eq status 'SKIPPED-NON-ANNO)
                     (setq cntNonAnno (1+ cntNonAnno)))
                    (t
                     (setq cntFailed (1+ cntFailed)))
                  )
                )
              )
            )

            ;; Optional Auto-Reset positions on modified objects
            (if (and *CadSetup-Canno-AutoReset* (> (sslength modSS) 0))
              (progn
                (command "._ANNORESET" modSS "")
                (while (> (getvar "CMDACTIVE") 0) (command ""))
              )
            )

            ;; Optional Sync active Model Space CANNOSCALE or zoom/resize active floating Viewport (Replace mode only)
            (if (and *CadSetup-Canno-SyncCanno*
                     (eq mode 'REPLACE)
                     canonScales)
              (setq syncRes (CadSetup:SyncViewToAnnoScale (car canonScales) *CadSetup-Canno-VpResize*))
            )

            (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
            (setvar "ANNOALLVISIBLE" oldAnnoVis)
            (setvar "CMDECHO" oldCmd)

            ;; Keep modified/eligible objects selected if configured
            (if (and *CadSetup-Canno-KeepSel* (> (sslength keepSS) 0))
              (sssetfirst nil keepSS)
            )

            ;; Build concise summary message
            (setq extras nil)
            (if (> cntUnchanged 0)
              (setq extras (append extras (list (strcat (itoa cntUnchanged) " already matched")))))
            (if (> cntNonAnno 0)
              (setq extras (append extras (list (strcat (itoa cntNonAnno) " non-annotative skipped")))))
            (if (> cntLocked 0)
              (setq extras (append extras (list (strcat (itoa cntLocked) " locked skipped")))))
            (if (> cntProtected 0)
              (setq extras (append extras (list (strcat (itoa cntProtected) " last-scale protected")))))
            (if (> cntFailed 0)
              (setq extras (append extras (list (strcat (itoa cntFailed) " failed")))))
            (if (and *CadSetup-Canno-AutoReset* (> cntUpdated 0))
              (setq extras (append extras (list "positions reset"))))
            (cond
              ((eq syncRes 'VIEWPORT-RELOCKED)
               (setq extras (append extras (list (strcat "VP zoomed to " (car canonScales) " & re-locked")))))
              ((eq syncRes 'VIEWPORT)
               (setq extras (append extras (list (strcat "VP zoomed to " (car canonScales))))))
              ((or (eq syncRes 'MODEL) (eq syncRes 'PSPACE))
               (setq extras (append extras (list (strcat "CANNOSCALE=" (car canonScales))))))
            )

            (princ (strcat "\n[CANNO] "
                           (cond
                             ((eq mode 'ADD)    "Added ")
                             ((eq mode 'REMOVE) "Removed ")
                             (t                 "Set "))
                           "[" (_Canno-Join ", " canonScales) "] on "
                           (itoa cntUpdated) " object(s)."
                           (if extras (strcat " (" (_Canno-Join "; " extras) ")") "")))
           )

           ;; B. Viewports-only selection: apply single scale directly to selected Paper Space viewport(s)
           ((and vpSS (> (sslength vpSS) 0))
            (if (or (eq mode 'ADD) (eq mode 'REMOVE))
              (progn
                (if *CadSetup-Canno-KeepSel* (sssetfirst nil vpSS))
                (princ "\n[CANNO] Viewports only support a single scale — enter a scale without +/- (e.g. 50).")
              )
              (progn
                (setq targetVpScale (car canonScales)
                      keepSS        (ssadd)
                      cntUpdated    0
                      cntRelocked   0
                      cntLocked     0
                      cntFailed     0
                      i             0
                      n             (sslength vpSS))

                (setvar "CMDECHO" 0)
                (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

                (while (< i n)
                  (setq ent (ssname vpSS i) i (1+ i))
                  (if (_Canno-IsLockedLayer ent)
                    (setq cntLocked (1+ cntLocked))
                    (progn
                      (setq status (CadSetup:SetViewportAnnoScale ent targetVpScale *CadSetup-Canno-VpResize*))
                      (cond
                        ((eq status 'UPDATED-RELOCKED)
                         (setq cntUpdated  (1+ cntUpdated)
                               cntRelocked (1+ cntRelocked))
                         (ssadd ent keepSS))
                        ((eq status 'UPDATED)
                         (setq cntUpdated (1+ cntUpdated))
                         (ssadd ent keepSS))
                        (t
                         (setq cntFailed (1+ cntFailed)))
                      )
                    )
                  )
                )

                (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
                (setvar "CMDECHO" oldCmd)

                (if (and *CadSetup-Canno-KeepSel* (> (sslength keepSS) 0))
                  (sssetfirst nil keepSS)
                )

                (setq extras nil)
                (if (> (length canonScales) 1)
                  (setq extras (append extras (list (strcat "used first scale " targetVpScale)))))
                (if (and *CadSetup-Canno-VpResize* (> cntUpdated 0))
                  (setq extras (append extras (list "frame resized"))))
                (if (> cntRelocked 0)
                  (setq extras (append extras (list (strcat (itoa cntRelocked) " unlocked & re-locked")))))
                (if (> cntLocked 0)
                  (setq extras (append extras (list (strcat (itoa cntLocked) " on locked layer skipped")))))
                (if (> cntFailed 0)
                  (setq extras (append extras (list (strcat (itoa cntFailed) " failed")))))

                (princ (strcat "\n[CANNO] Set " (itoa cntUpdated) " viewport(s) to scale [" targetVpScale "]."
                               (if extras (strcat " (" (_Canno-Join "; " extras) ")") "")))
              )
            )
           )

           ;; C. Empty selection: if Sync is On in Replace mode, still sync Model Space / zoom active Viewport
           (t
            (if (and *CadSetup-Canno-SyncCanno* (eq mode 'REPLACE) canonScales)
              (progn
                (setvar "CMDECHO" 0)
                (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
                (setq syncRes (CadSetup:SyncViewToAnnoScale (car canonScales) *CadSetup-Canno-VpResize*))
                (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
                (setvar "CMDECHO" oldCmd)
                (cond
                  ((eq syncRes 'VIEWPORT-RELOCKED)
                   (princ (strcat "\n[CANNO] Viewport zoomed & scale set to " (car canonScales) " (re-locked).")))
                  ((eq syncRes 'VIEWPORT)
                   (princ (strcat "\n[CANNO] Viewport zoomed & scale set to " (car canonScales) ".")))
                  ((or (eq syncRes 'MODEL) (eq syncRes 'PSPACE))
                   (princ (strcat "\n[CANNO] Active CANNOSCALE set to " (car canonScales) ".")))
                  (t
                   (princ (strcat "\n[CANNO] Could not sync view scale to " (car canonScales) ".")))
                )
              )
              (princ (strcat "\n[CANNO] No matching "
                             (if (= *CadSetup-Canno-Filter* "ALL") "annotative-capable objects or viewports" "dimensions/leaders/viewports")
                             " selected."))
            )
           )
         )
       )
     )
    )
  )

  (setvar "ANNOALLVISIBLE" oldAnnoVis)
  (setvar "CMDECHO" oldCmd)
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 6B. VIEWPORT-TO-OBJECTS ANNOTATIVE SCALE SYNC (SVCA / VSCA)
;;; Auto-detects each selected viewport's scale and replaces annotative scales
;;; on annotative objects inside its boundary. Multiple viewports run in
;;; descending scale-denominator order (e.g. 1:100 -> 1:50 -> 1:20 -> 1:10)
;;; so detail viewports take precedence over overlapping overview viewports.
;;; --------------------------------------------------------------------------

(defun _Svca-ResolveViewport (ent / ed)
  (cond
    ((fboundp 'CadSetup:GetViewportEntity)
     (CadSetup:GetViewportEntity ent))
    ((and ent
          (setq ed (entget ent))
          (= (cdr (assoc 0 ed)) "VIEWPORT")
          (assoc 69 ed)
          (> (cdr (assoc 69 ed)) 1))
     ent)
    (t nil)
  )
)

(defun _Svca-GetScaleDenom (vpEnt / vpObj cScale)
  (setq vpObj (vl-catch-all-apply 'vlax-ename->vla-object (list vpEnt)))
  (if (and vpObj (not (vl-catch-all-error-p vpObj)))
    (progn
      (setq cScale (vl-catch-all-apply 'vla-get-customscale (list vpObj)))
      (if (and (not (vl-catch-all-error-p cScale)) (numberp cScale) (> cScale 1e-9))
        (/ 1.0 cScale)
        0.0
      )
    )
    0.0
  )
)

(defun c:SVCA ( / *error* oldCmd oldAnnoVis startCvport vpMax doc vpObj vpSS
                  ssPre ssPick i ent vp vpList vpCount psCtr psSize
                  vpIdx vpData vpNum clipEnt scName canonScale pts ctr w h
                  msPts selSS n status vpModSS
                  vpUpdated vpUnchanged vpNonAnno vpLocked vpFailed
                  totUpdated totUnchanged totNonAnno totLocked totFailed
                  cntVpDone cntVpOff cntVpNoScale doneScales extras )
  (_Canno-InitSettings nil)
  (setq oldCmd      (getvar "CMDECHO")
        oldAnnoVis  (getvar "ANNOALLVISIBLE")
        startCvport (getvar "CVPORT")
        vpMax       (and (getvar "VPMAXSTATE") (= (getvar "VPMAXSTATE") 1)))

  (defun *error* (msg)
    (if oldAnnoVis (setvar "ANNOALLVISIBLE" oldAnnoVis))
    (if oldCmd     (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*,*break*")))
      (princ (strcat "\n[SVCA] Error: " msg))
    )
    (princ)
  )

  (if (= (getvar "TILEMODE") 1)
    (princ "\n[SVCA] Switch to a Layout tab (Paper Space) to run this command.")
    (progn
      (setvar "CMDECHO" 0)
      (setq vpList nil)

      (cond
        ;; 1. Already inside a floating viewport -> fast path on active viewport
        ((> startCvport 1)
         (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
               vpObj (vl-catch-all-apply 'vla-get-ActivePViewport (list doc)))
         (if (and (not (vl-catch-all-error-p vpObj)) (= (type vpObj) 'VLA-OBJECT))
           (setq vp (vlax-vla-object->ename vpObj))
         )
         (if (not vp)
           (if (setq vpSS (ssget "_X" (list '(0 . "VIEWPORT")
                                            (cons 69 startCvport)
                                            (cons 410 (getvar "CTAB")))))
             (setq vp (ssname vpSS 0))
           )
         )
         (if vp (setq vpList (list vp)))
         (if (and vp (not vpMax))
           (command "_.PSPACE")
         )
        )

        ;; 2. Paper Space: check pre-selection (pickfirst) for 1+ viewports / clip boundaries
        (t
         (if (setq ssPre (ssget "_I"))
           (progn
             (setq i 0)
             (while (< i (sslength ssPre))
               (setq ent (ssname ssPre i)
                     vp  (_Svca-ResolveViewport ent)
                     i   (1+ i))
               (if (and vp (not (vl-position vp vpList)))
                 (setq vpList (cons vp vpList))
               )
             )
             (sssetfirst nil nil)
           )
         )
         ;; 3. Interactive multi-viewport selection if nothing valid was pre-selected
         (if (null vpList)
           (progn
             (princ "\n[SVCA] Select viewport(s) to sync object annotative scales: ")
             (if (setq ssPick (ssget))
               (progn
                 (setq i 0)
                 (while (< i (sslength ssPick))
                   (setq ent (ssname ssPick i)
                         vp  (_Svca-ResolveViewport ent)
                         i   (1+ i))
                   (if (and vp (not (vl-position vp vpList)))
                     (setq vpList (cons vp vpList))
                   )
                 )
               )
             )
           )
         )
         (setq vpList (reverse vpList))
        )
      )

      (if (null vpList)
        (princ "\n[SVCA] No valid viewports selected.")
        (progn
          (setq vpCount (length vpList))

          ;; Sort multiple viewports by scale denominator descending (e.g. 1:100 -> 1:50 -> 1:20 -> 1:10)
          ;; Skip sorting when only 1 viewport is selected (fast path)
          (if (> vpCount 1)
            (setq vpList
              (mapcar 'cdr
                (vl-sort
                  (mapcar '(lambda (v) (cons (_Svca-GetScaleDenom v) v)) vpList)
                  '(lambda (a b) (> (car a) (car b)))
                )
              )
            )
          )

          ;; Capture Paper Space view before zooming to viewports
          (if (not vpMax)
            (setq psCtr  (getvar "VIEWCTR")
                  psSize (getvar "VIEWSIZE"))
          )

          (setvar "ANNOALLVISIBLE" 1)
          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (setq vpIdx        0
                cntVpDone    0
                cntVpOff     0
                cntVpNoScale 0
                totUpdated   0
                totUnchanged 0
                totNonAnno   0
                totLocked    0
                totFailed    0
                doneScales   nil)

          (foreach vp vpList
            (setq vpIdx   (1+ vpIdx)
                  vpData  (entget vp)
                  vpNum   (cdr (assoc 69 vpData))
                  clipEnt (cdr (assoc 340 vpData))
                  pts     nil)

            (cond
              ;; Skip viewports that are turned off
              ((<= (cdr (assoc 68 vpData)) 0)
               (setq cntVpOff (1+ cntVpOff))
               (if (> vpCount 1)
                 (princ (strcat "\n[SVCA] [" (itoa vpIdx) "/" (itoa vpCount) "] Skipped (viewport is turned off)."))
               )
              )

              ;; Detect viewport scale name
              ((not (and (setq scName (CadSetup:GetViewportScaleName vp))
                         (= (type scName) 'STR)
                         (> (strlen scName) 0)))
               (setq cntVpNoScale (1+ cntVpNoScale))
               (if (> vpCount 1)
                 (princ (strcat "\n[SVCA] [" (itoa vpIdx) "/" (itoa vpCount) "] Skipped (could not detect viewport scale)."))
               )
              )

              ;; Process viewport
              (t
               (if (not (CadSetup:ScaleExistsP scName))
                 (CadSetup:EnsureAnnoScale scName nil nil)
               )
               (setq canonScale (CadSetup:FindCanonicalScaleName scName))
               (if (not canonScale) (setq canonScale scName))

               ;; Paper Space boundary points (clipped or rectangular)
               (if clipEnt
                 (setq pts (CadSetup:GetViewportClipPoints clipEnt))
               )
               (if (not pts)
                 (setq ctr (cdr (assoc 10 vpData))
                       w   (/ (cdr (assoc 40 vpData)) 2.0)
                       h   (/ (cdr (assoc 41 vpData)) 2.0)
                       pts (list
                             (list (- (car ctr) w) (- (cadr ctr) h) 0.0)
                             (list (+ (car ctr) w) (- (cadr ctr) h) 0.0)
                             (list (+ (car ctr) w) (+ (cadr ctr) h) 0.0)
                             (list (- (car ctr) w) (+ (cadr ctr) h) 0.0)
                           ))
               )

               ;; Zoom to viewport in Paper Space so off-screen objects aren't missed, then enter Model Space
               (if (not vpMax)
                 (progn
                   (if (> (getvar "CVPORT") 1)
                     (command "_.PSPACE")
                   )
                   (command "_.ZOOM" "_O" vp "")
                   (command "_.MSPACE")
                   (setvar "CVPORT" vpNum)
                 )
               )

               ;; Convert Paper Space DCS (3) -> Model Space DCS (2) -> Current UCS (1)
               (setq msPts (mapcar '(lambda (p) (trans (trans p 3 2) 2 1)) pts)
                     selSS (ssget "_CP" msPts '((0 . "*DIMENSION,LEADER,MULTILEADER,TEXT,MTEXT,TOLERANCE,HATCH,ATTDEF,INSERT")))
                     vpModSS      (ssadd)
                     vpUpdated    0
                     vpUnchanged  0
                     vpNonAnno    0
                     vpLocked     0
                     vpFailed     0)

               (if selSS
                 (progn
                   (setq i 0
                         n (sslength selSS))
                   (while (< i n)
                     (setq ent (ssname selSS i)
                           i   (1+ i))
                     (if (_Canno-IsLockedLayer ent)
                       (setq vpLocked (1+ vpLocked))
                       (progn
                         (setq status (CadSetup:ModifyEntityAnnoScales ent 'REPLACE (list canonScale) nil))
                         (cond
                           ((eq status 'UPDATED)
                            (setq vpUpdated (1+ vpUpdated))
                            (ssadd ent vpModSS))
                           ((eq status 'UNCHANGED)
                            (setq vpUnchanged (1+ vpUnchanged)))
                           ((eq status 'SKIPPED-NON-ANNO)
                            (setq vpNonAnno (1+ vpNonAnno)))
                           (t
                            (setq vpFailed (1+ vpFailed)))
                         )
                       )
                     )
                   )
                   (if (and *CadSetup-Canno-AutoReset* (> (sslength vpModSS) 0))
                     (progn
                       (command "._ANNORESET" vpModSS "")
                       (while (> (getvar "CMDACTIVE") 0) (command ""))
                     )
                   )
                 )
               )

               (setq cntVpDone    (1+ cntVpDone)
                     totUpdated   (+ totUpdated vpUpdated)
                     totUnchanged (+ totUnchanged vpUnchanged)
                     totNonAnno   (+ totNonAnno vpNonAnno)
                     totLocked    (+ totLocked vpLocked)
                     totFailed    (+ totFailed vpFailed)
                     doneScales   (append doneScales (list canonScale)))

               (if (> vpCount 1)
                 (princ (strcat "\n[SVCA] [" (itoa vpIdx) "/" (itoa vpCount) "] " canonScale
                                " -> " (itoa vpUpdated) " updated"
                                (if (> vpUnchanged 0) (strcat ", " (itoa vpUnchanged) " matched") "")
                                (if (> vpLocked 0)    (strcat ", " (itoa vpLocked) " locked") "")
                                "."))
               )
              )
            )
          )

          ;; Restore original space & Paper Space view
          (if (not vpMax)
            (if (= startCvport 1)
              (progn
                (if (> (getvar "CVPORT") 1)
                  (command "_.PSPACE")
                )
                (if (and psCtr psSize (> psSize 0.0))
                  (command "_.ZOOM" "_C" "_non" psCtr psSize)
                )
              )
              (progn
                (if (= (getvar "CVPORT") 1)
                  (command "_.MSPACE")
                )
                (setvar "CVPORT" startCvport)
              )
            )
          )

          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
          (setvar "ANNOALLVISIBLE" oldAnnoVis)
          (setvar "CMDECHO" oldCmd)

          ;; Concise summary message
          (setq extras nil)
          (if (> totUnchanged 0)
            (setq extras (append extras (list (strcat (itoa totUnchanged) " already matched")))))
          (if (> totNonAnno 0)
            (setq extras (append extras (list (strcat (itoa totNonAnno) " non-annotative skipped")))))
          (if (> totLocked 0)
            (setq extras (append extras (list (strcat (itoa totLocked) " locked skipped")))))
          (if (> totFailed 0)
            (setq extras (append extras (list (strcat (itoa totFailed) " failed")))))
          (if (> cntVpOff 0)
            (setq extras (append extras (list (strcat (itoa cntVpOff) " off VP skipped")))))
          (if (> cntVpNoScale 0)
            (setq extras (append extras (list (strcat (itoa cntVpNoScale) " unknown-scale VP skipped")))))
          (if (and *CadSetup-Canno-AutoReset* (> totUpdated 0))
            (setq extras (append extras (list "positions reset"))))

          (cond
            ((= cntVpDone 0)
             (princ (strcat "\n[SVCA] No viewports processed"
                            (if extras (strcat " (" (_Canno-Join ", " extras) ").") "."))))
            ((= vpCount 1)
             (princ (strcat "\n[SVCA] Viewport (" (car doneScales) "): "
                            (itoa totUpdated) " object(s) set to " (car doneScales)
                            (if extras (strcat " (" (_Canno-Join ", " extras) ").") "."))))
            (t
             (princ (strcat "\n[SVCA] Done: " (itoa cntVpDone) " viewport(s) ["
                            (_Canno-Join " -> " doneScales) "], "
                            (itoa totUpdated) " object(s) updated"
                            (if extras (strcat " (" (_Canno-Join ", " extras) ").") "."))))
          )
        )
      )
    )
  )

  (setvar "ANNOALLVISIBLE" oldAnnoVis)
  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; FL0 : Flatten Selected Objects to 2D (Z = 0)
(defun c:FL0 ( / *error* ss oldecho )
  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (if oldecho (setvar "CMDECHO" oldecho))
    (CadSetup:UndoReset)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[FL0] Error: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (princ "\nSelect objects to flatten (or Enter for all modelspace): ")
  (setq ss (ssget))
  (if (not ss) (setq ss (ssget "X" '((410 . "Model")))))
  (if ss
    (progn
      (CadSetup:UndoStart)
      (command "_.MOVE" ss "" '(0 0 0) '(0 0 1e99))
      (command "_.MOVE" ss "" '(0 0 0) '(0 0 -1e99))
      (CadSetup:UndoEnd)
      (princ (strcat "\n[FL0] " (itoa (sslength ss)) " object(s) flattened to Z=0."))
    )
    (princ "\n[FL0] No objects found to flatten.")
  )
  (setvar "CMDECHO" oldecho)
  (princ)
)

;; HSC / HSCALE : Multiply Hatch Scale by an Input Factor
(defun c:HSCALE ( / *error* oldCmd ss factor i ent obj patName patType curVal newVal
                    scaledCount solidCount lockedCount totalCount hasHatch err )
  (setq oldCmd (getvar "CMDECHO"))

  ;; 1. Localized Error Handler & Safe Stack Reset
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[HSCALE] Error: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)

  ;; 2. Get Selection (Support Noun/Verb pre-selection or interactive prompt)
  (setq ss (ssget "_I"))
  (if ss
    (sssetfirst nil nil) ; Clear active grip selection for clean command interaction
    (progn
      (princ "\nSelect hatches to scale (or window containing hatches): ")
      (setq ss (ssget))
    )
  )

  (if (not ss)
    (princ "\n[HSCALE] No objects selected.")
    (progn
      ;; 3. Scan selection to ensure at least one hatch is present
      (setq totalCount (sslength ss)
            i 0
            hasHatch nil)
      (while (and (< i totalCount) (not hasHatch))
        (setq ent (ssname ss i))
        (if (= (cdr (assoc 0 (entget ent))) "HATCH")
          (setq hasHatch T)
        )
        (setq i (1+ i))
      )

      (if (not hasHatch)
        (princ "\n[HSCALE] No hatch entities found in selection.")
        (progn
          ;; 4. Prompt for Scale Multiplier (Disallow <= 0, remember session default)
          (if (not (and (boundp '*CadSetup-HatchScaleFactor*)
                        (numberp *CadSetup-HatchScaleFactor*)
                        (> *CadSetup-HatchScaleFactor* 0)))
            (setq *CadSetup-HatchScaleFactor* 2.0)
          )
          (initget 6) ; Bit 2 (no 0) + Bit 4 (no negative numbers)
          (setq factor (getreal (strcat "\nEnter hatch scale multiplier <"
                                        (rtos *CadSetup-HatchScaleFactor* 2 2)
                                        ">: ")))
          (if (null factor)
            (setq factor *CadSetup-HatchScaleFactor*)
            (setq *CadSetup-HatchScaleFactor* factor)
          )

          ;; 5. Begin Atomic Undo Transaction
          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (setq scaledCount 0
                solidCount  0
                lockedCount 0
                i           0)

          ;; 6. Process Entities
          (while (< i totalCount)
            (setq ent (ssname ss i)
                  i   (1+ i))
            (if (= (cdr (assoc 0 (entget ent))) "HATCH")
              (progn
                (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                (if (and obj (not (vl-catch-all-error-p obj)))
                  (progn
                    (setq patName (strcase (vl-catch-all-apply 'vla-get-PatternName (list obj))))
                    (if (vl-catch-all-error-p patName) (setq patName ""))

                    ;; Detect solid fills or gradient objects (which do not support pattern scale)
                    (if (or (= patName "SOLID")
                            (and (vlax-property-available-p obj 'HatchObjectType)
                                 (= (vla-get-HatchObjectType obj) 1)))
                      (setq solidCount (1+ solidCount))
                      (progn
                        ;; Determine pattern type: 1 = UserDefined (PatternSpace), else PatternScale
                        (setq patType (vl-catch-all-apply 'vla-get-PatternType (list obj)))
                        (if (and (not (vl-catch-all-error-p patType)) (= patType 1))
                          ;; User-defined pattern -> multiply line spacing (PatternSpace)
                          (progn
                            (setq curVal (vl-catch-all-apply 'vla-get-PatternSpace (list obj)))
                            (if (and (numberp curVal) (> curVal 0))
                              (progn
                                (setq newVal (* curVal factor))
                                (setq err (vl-catch-all-apply 'vla-put-PatternSpace (list obj newVal)))
                                (if (vl-catch-all-error-p err)
                                  (setq lockedCount (1+ lockedCount))
                                  (progn
                                    (vl-catch-all-apply 'vla-Evaluate (list obj))
                                    (setq scaledCount (1+ scaledCount))
                                  )
                                )
                              )
                            )
                          )
                          ;; Predefined or Custom pattern -> multiply PatternScale
                          (progn
                            (setq curVal (vl-catch-all-apply 'vla-get-PatternScale (list obj)))
                            (if (and (numberp curVal) (> curVal 0))
                              (progn
                                (setq newVal (* curVal factor))
                                (setq err (vl-catch-all-apply 'vla-put-PatternScale (list obj newVal)))
                                (if (vl-catch-all-error-p err)
                                  (setq lockedCount (1+ lockedCount))
                                  (progn
                                    (vl-catch-all-apply 'vla-Evaluate (list obj))
                                    (setq scaledCount (1+ scaledCount))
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
              )
            )
          )

          ;; 7. Close Atomic Undo Transaction
          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          ;; 8. User Feedback Summary
          (princ (strcat "\n[HSCALE] Scaled " (itoa scaledCount) " hatch(es) by multiplier " (rtos factor 2 2) "."))
          (if (> solidCount 0)
            (princ (strcat " (" (itoa solidCount) " solid/gradient fill(s) skipped)"))
          )
          (if (> lockedCount 0)
            (princ (strcat " (" (itoa lockedCount) " hatch(es) on locked layers skipped)"))
          )
        )
      )
    )
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; HROT : Rotate Selected Hatches (Relative Delta or Absolute Angle)
(defun c:HROT ( / *error* oldCmd ss inp isAbsolute deltaAngle absAngle i ent obj patName
                  curAngleRad curAngleDeg newAngleDeg newAngleRad scaledCount solidCount
                  lockedCount totalCount hasHatch err )
  (setq oldCmd (getvar "CMDECHO"))

  ;; 1. Localized Error Handler & Safe Stack Reset
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[HROT] Error: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)

  ;; 2. Get Selection (Support Noun/Verb pre-selection or interactive prompt)
  (setq ss (ssget "_I"))
  (if ss
    (sssetfirst nil nil) ; Clear active grip selection for clean command interaction
    (progn
      (princ "\nSelect hatches to rotate (or window containing hatches): ")
      (setq ss (ssget))
    )
  )

  (if (not ss)
    (princ "\n[HROT] No objects selected.")
    (progn
      ;; 3. Scan selection to ensure at least one hatch is present
      (setq totalCount (sslength ss)
            i 0
            hasHatch nil)
      (while (and (< i totalCount) (not hasHatch))
        (setq ent (ssname ss i))
        (if (= (cdr (assoc 0 (entget ent))) "HATCH")
          (setq hasHatch T)
        )
        (setq i (1+ i))
      )

      (if (not hasHatch)
        (princ "\n[HROT] No hatch entities found in selection.")
        (progn
          ;; 4. Initialize session defaults
          (if (not (and (boundp '*CadSetup-HatchRotDelta*)
                        (numberp *CadSetup-HatchRotDelta*)))
            (setq *CadSetup-HatchRotDelta* 45.0)
          )
          (if (not (and (boundp '*CadSetup-HatchRotAbs*)
                        (numberp *CadSetup-HatchRotAbs*)))
            (setq *CadSetup-HatchRotAbs* 0.0)
          )

          ;; Prompt for rotation delta or [Absolute] keyword
          (initget "Absolute")
          (setq inp (getreal (strcat "\nEnter rotation angle to add in degrees or [Absolute] <"
                                     (rtos *CadSetup-HatchRotDelta* 2 1)
                                     ">: ")))

          (cond
            ((= inp "Absolute")
             (setq absAngle (getreal (strcat "\nEnter absolute hatch rotation angle in degrees <"
                                             (rtos *CadSetup-HatchRotAbs* 2 1)
                                             ">: ")))
             (if (null absAngle) (setq absAngle *CadSetup-HatchRotAbs*))
             (setq *CadSetup-HatchRotAbs* absAngle
                   isAbsolute T))
            ((numberp inp)
             (setq deltaAngle inp
                   *CadSetup-HatchRotDelta* inp
                   isAbsolute nil))
            (t
             (setq deltaAngle *CadSetup-HatchRotDelta*
                   isAbsolute nil))
          )

          ;; 5. Begin Atomic Undo Transaction
          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (setq scaledCount 0
                solidCount  0
                lockedCount 0
                i           0)

          ;; 6. Process Entities
          (while (< i totalCount)
            (setq ent (ssname ss i)
                  i   (1+ i))
            (if (= (cdr (assoc 0 (entget ent))) "HATCH")
              (progn
                (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
                (if (and obj (not (vl-catch-all-error-p obj)))
                  (progn
                    (setq patName (strcase (vl-catch-all-apply 'vla-get-PatternName (list obj))))
                    (if (vl-catch-all-error-p patName) (setq patName ""))

                    ;; Detect solid fills or gradient objects (which do not support pattern rotation)
                    (if (or (= patName "SOLID")
                            (and (vlax-property-available-p obj 'HatchObjectType)
                                 (= (vla-get-HatchObjectType obj) 1)))
                      (setq solidCount (1+ solidCount))
                      (progn
                        (setq curAngleRad (vl-catch-all-apply 'vla-get-PatternAngle (list obj)))
                        (if (and (not (vl-catch-all-error-p curAngleRad)) (numberp curAngleRad))
                          (progn
                            (if isAbsolute
                              (setq newAngleDeg absAngle)
                              (progn
                                (setq curAngleDeg (* curAngleRad (/ 180.0 pi)))
                                (setq newAngleDeg (+ curAngleDeg deltaAngle))
                              )
                            )
                            ;; Convert to radians
                            (setq newAngleRad (* newAngleDeg (/ pi 180.0)))
                            (setq err (vl-catch-all-apply 'vla-put-PatternAngle (list obj newAngleRad)))
                            (if (vl-catch-all-error-p err)
                              (setq lockedCount (1+ lockedCount))
                              (progn
                                (vl-catch-all-apply 'vla-Evaluate (list obj))
                                (setq scaledCount (1+ scaledCount))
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
          )

          ;; 7. Close Atomic Undo Transaction
          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          ;; 8. User Feedback Summary
          (if isAbsolute
            (princ (strcat "\n[HROT] Set rotation to " (rtos absAngle 2 1) "° for " (itoa scaledCount) " hatch(es)."))
            (princ (strcat "\n[HROT] Rotated " (itoa scaledCount) " hatch(es) by "
                           (if (>= deltaAngle 0) "+" "") (rtos deltaAngle 2 1) "°."))
          )
          (if (> solidCount 0)
            (princ (strcat " (" (itoa solidCount) " solid/gradient fill(s) skipped)"))
          )
          (if (> lockedCount 0)
            (princ (strcat " (" (itoa lockedCount) " hatch(es) on locked layers skipped)"))
          )
        )
      )
    )
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)


;; HBOUND / HG : Generate Associative Polyline Boundaries for Hatches
;; Loops over pre-selected or picked hatches, skips locked-layer hatches,
;; generates associative polyline boundaries on CLAYER (including for hatches
;; that are already associative, leaving old boundaries intact), and grips all
;; newly created boundary polylines on completion.
(defun c:HBOUND ( / *error* oldCmd preSS hatchSS newBoundsSS i ent ed layRec
                    lastEnt nextEnt createdForHatch genHatchCount boundCount
                    lockedCount failCount undoStarted )
  (setq oldCmd      (getvar "CMDECHO")
        undoStarted nil)

  (defun *error* (msg)
    (if undoStarted (CadSetup:UndoReset))
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[HG] Error: " msg))
    )
    (princ)
  )

  ;; 1. Acquire hatch selection (filter implied pre-selection, or prompt)
  (setq preSS   (ssget "_I")
        hatchSS (ssadd))
  (if preSS
    (progn
      (setq i 0)
      (while (< i (sslength preSS))
        (setq ent (ssname preSS i))
        (if (= (cdr (assoc 0 (entget ent))) "HATCH")
          (ssadd ent hatchSS)
        )
        (setq i (1+ i))
      )
    )
  )

  (if (= (sslength hatchSS) 0)
    (progn
      (princ "\n[HG] Select hatch(es) to generate associative boundaries: ")
      (setq hatchSS (ssget '((0 . "HATCH"))))
    )
  )

  (if (and hatchSS (> (sslength hatchSS) 0))
    (progn
      (setvar "CMDECHO" 0)
      (sssetfirst nil nil)

      (if (fboundp 'CadSetup:UndoStart)
        (progn (CadSetup:UndoStart) (setq undoStarted T))
      )

      (setq newBoundsSS   (ssadd)
            genHatchCount 0
            boundCount    0
            lockedCount   0
            failCount     0
            i             0)

      (while (< i (sslength hatchSS))
        (setq ent (ssname hatchSS i)
              ed  (entget ent)
              i   (1+ i))
        (setq layRec (tblsearch "LAYER" (cdr (assoc 8 ed))))
        (cond
          ;; Skip hatches on locked layers
          ((and layRec (> (logand 4 (cdr (assoc 70 layRec))) 0))
           (setq lockedCount (1+ lockedCount))
          )
          ;; Generate associative polyline boundary on CLAYER (even if already associative)
          (T
           (setq lastEnt (entlast))
           (command "_.-HATCHEDIT" ent "_B" "_P" "_Y")
           (while (> (getvar "CMDACTIVE") 0)
             (command "")
           )
           (setq createdForHatch 0
                 nextEnt (if lastEnt (entnext lastEnt) (entnext)))
           (while nextEnt
             (ssadd nextEnt newBoundsSS)
             (setq createdForHatch (1+ createdForHatch)
                   boundCount      (1+ boundCount)
                   nextEnt         (entnext nextEnt))
           )
           (if (> createdForHatch 0)
             (setq genHatchCount (1+ genHatchCount))
             (setq failCount (1+ failCount))
           )
          )
        )
      )

      (if undoStarted
        (progn (CadSetup:UndoEnd) (setq undoStarted nil))
      )

      ;; Grip newly generated boundary polylines
      (if (> (sslength newBoundsSS) 0)
        (sssetfirst nil newBoundsSS)
      )

      ;; Summary
      (princ
        (strcat
          "\n[HG] Generated " (itoa boundCount) " associative boundary polyline(s) from "
          (itoa genHatchCount) " hatch(es)."
          (if (> lockedCount 0)
            (strcat " (" (itoa lockedCount) " on locked layer skipped)")
            ""
          )
          (if (> failCount 0)
            (strcat " (" (itoa failCount) " failed)")
            ""
          )
        )
      )
    )
    (princ "\n[HG] No hatches selected.")
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)


;;; --------------------------------------------------------------------------
;;; 4. DRAWING CLEANING & REPAIR
;;; --------------------------------------------------------------------------

;; PUA / QA : Deep Purge & Database Audit
(defun c:PUA ( / *error* oldecho )
  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[PUA] Error: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (princ "\n[PUA] Purging all unused blocks, layers, and styles...")
  (command "-PURGE" "ALL" "*" "N")
  (command "-PURGE" "REGAPPS" "*" "N")
  (command "-PURGE" "ZERO" "N")
  (command "-PURGE" "EMPTY" "N")
  (princ "\n[PUA] Auditing database and fixing errors...")
  (command "_.AUDIT" "Y")
  (setvar "CMDECHO" oldecho)
  (princ "\n[PUA] Deep purge and audit complete.")
  (princ)
)


;;; --------------------------------------------------------------------------
;;; 5. SYSTEM REPAIR & ENVIRONMENT FIXES
;;; --------------------------------------------------------------------------

;; FIXSELECT : Restore Noun/Verb, Additive Selection, and Highlights
(defun c:FIXSELECT ( / *error* )
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[FIXSELECT] Error: " msg))
    )
    (princ)
  )

  (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (CadSetup:SafeSetVar "PICKFIRST" 1)
  (CadSetup:SafeSetVar "PICKADD" 2)
  (CadSetup:SafeSetVar "PICKAUTO" 5)
  (CadSetup:SafeSetVar "HIGHLIGHT" 1)
  (CadSetup:SafeSetVar "LEGACYCTRLPICK" 0)
  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (princ "\n[FIXSELECT] Selection environment restored (PICKFIRST=1, PICKADD=2, PICKAUTO=5, HIGHLIGHT=1, LEGACYCTRLPICK=0).")
  (princ)
)

;; FIXBOX : Restore File, Command & Attribute Dialog Boxes
(defun c:FIXBOX ( / *error* )
  (defun *error* (msg)
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[FIXBOX] Error: " msg))
    )
    (princ)
  )

  (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (CadSetup:SafeSetVar "FILEDIA" 1)
  (CadSetup:SafeSetVar "CMDDIA" 1)
  (CadSetup:SafeSetVar "ATTDIA" 1)
  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (princ "\n[FIXBOX] Dialog boxes restored (FILEDIA=1, CMDDIA=1, ATTDIA=1).")
  (princ)
)

;; WF : Wipeout Frame Toggle (Cycle: Visible & Printable -> Draft -> Hidden)
(defun c:WF (/ *error* oldecho curVal newVal)
  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (if oldecho (setvar "CMDECHO" oldecho))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[WF] Error: " msg))
    )
    (princ)
  )

  (setvar "CMDECHO" 0)
  (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
  (setq curVal (getvar "WIPEOUTFRAME"))
  (cond
    ((= curVal 0)
      (setvar "WIPEOUTFRAME" 1)
      (princ "\n[WF] WIPEOUTFRAME = 1 (Display & Plot)"))
    ((= curVal 1)
      (setvar "WIPEOUTFRAME" 2)
      (princ "\n[WF] WIPEOUTFRAME = 2 (Display Only, Do Not Plot)"))
    (t
      (setvar "WIPEOUTFRAME" 0)
      (princ "\n[WF] WIPEOUTFRAME = 0 (Frames Hidden)"))
  )
  (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
  (setvar "CMDECHO" oldecho)
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 8. WIPEOUT TOOLS
;;; --------------------------------------------------------------------------

;; WR / WIPEOUTRECTANGLE : Interactively draw a rectangle and convert to wipeout
(defun c:WIPEOUTRECTANGLE ( / *error* lastEnt newEnt )
  (defun *error* (msg)
    (CadSetup:UndoReset)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[WR] Error: " msg))
    )
    (princ)
  )
  (setq lastEnt (entlast))
  (CadSetup:UndoStart)
  (initcommandversion)
  (command "_.rectang")
  (while (> (getvar 'cmdactive) 0)
    (command pause)
  )
  (setq newEnt (entlast))
  (if (and newEnt (not (eq newEnt lastEnt)))
    (command "_.wipeout" "_p" newEnt "_y")
  )
  (CadSetup:UndoEnd)
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 9. PRODUCTION TEXT & DIMENSION STYLES LOADER
;;; --------------------------------------------------------------------------

;; CadSetup:LoadStandardStyles - Generates annotative text styles & dimstyles
(defun CadSetup:LoadStandardStyles ( / oldEcho )
  (setq oldEcho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; -------------------------------------------------------------------------
  ;; A. TYPOGRAPHY (Annotative & Scalable)
  ;; -------------------------------------------------------------------------
  (if (not (tblsearch "style" "ARCH-TEXT"))
    (command "-style" "ARCH-TEXT" "arial.ttf" "0.0" "1.0" "0" "_N" "_N")
  )
  (if (not (tblsearch "style" "ARCH-TITLE"))
    (command "-style" "ARCH-TITLE" "arialbd.ttf" "0.0" "1.0" "0" "_N" "_N")
  )

  ;; -------------------------------------------------------------------------
  ;; B. ANNOTATIVE DIMENSION STYLES
  ;; -------------------------------------------------------------------------
  (setvar "DIMTXSTY" "ARCH-TEXT")
  (setvar "DIMTXT"   2.5)         ; Plotted height = 2.5 mm
  (setvar "DIMTAD"   1)           ; Text above line
  (setvar "DIMJUST"  0)           ; Centered
  (setvar "DIMGAP"   0.8)         ; Gap between line and text
  (setvar "DIMEXE"   1.2)         ; Extension past dim line
  (setvar "DIMEXO"   1.0)         ; Extension line origin offset
  (setvar "DIMLUNIT" 2)           ; Decimal
  (setvar "DIMDEC"   0)           ; 0 decimal places
  (setvar "DIMZIN"   8)           ; Suppress trailing zeros
  (setvar "DIMCLRD"  256)         ; ByLayer
  (setvar "DIMCLRE"  256)         ; ByLayer
  (setvar "DIMCLRT"  256)         ; ByLayer
  (setvar "DIMLWD"   18)          ; 0.18 mm
  (setvar "DIMLWE"   18)          ; 0.18 mm
  (setvar "DIMTOFL"  1)           ; Force line between points

  ;; B1. Save ARCH-TICK (Annotative architectural tick)
  (setvar "DIMBLK" "_ArchTick")
  (setvar "DIMASZ" 1.5)
  (if (tblsearch "dimstyle" "ARCH-TICK")
    (command "-dimstyle" "_save" "ARCH-TICK" "_yes")
    (command "-dimstyle" "_save" "ARCH-TICK")
  )

  ;; B2. Save ARCH-ARROW (Annotative closed arrow)
  (setvar "DIMBLK" ".")
  (setvar "DIMASZ" 2.2)
  (if (tblsearch "dimstyle" "ARCH-ARROW")
    (command "-dimstyle" "_save" "ARCH-ARROW" "_yes")
    (command "-dimstyle" "_save" "ARCH-ARROW")
  )

  (command "-dimstyle" "_restore" "ARCH-TICK")
  (setvar "CMDECHO" oldEcho)
  T
)

;; LOAD-STYLES / LST : Loads production text and dimension styles on demand
(defun c:LOAD-STYLES ( / *error* )
  (defun *error* (msg)
    (CadSetup:UndoReset)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[LST] Error: " msg))
    )
    (princ)
  )

  (CadSetup:UndoStart)
  (princ "\n[LST] Loading production typography and dimension styles...")
  (CadSetup:LoadStandardStyles)
  (CadSetup:UndoEnd)
  (princ "\n[OK] Standard Text Styles (ARCH-TEXT, ARCH-TITLE) & Dimstyles (ARCH-TICK, ARCH-ARROW) loaded.")
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 12. CURVE & POLYLINE TESSELLATION (TESSELLATE / TESS)
;;; --------------------------------------------------------------------------

;; _CadSetup-TessCopyProps - Extracts common visual/space DXF properties from source entity
(defun _CadSetup-TessCopyProps (srcEd / codes props item)
  (setq codes '(67 410 8 6 48 62 420 430 370 440 390)
        props nil)
  (foreach code codes
    (if (setq item (assoc code srcEd))
      (setq props (cons item props))
    )
  )
  (reverse props)
)

;; _CadSetup-TessMakeEntity - Creates a faceted LWPOLYLINE (2D/planar) or 3D POLYLINE (non-planar)
;; data  : Result alist from CadSetup:CurveToPoints
;; srcEd : DXF entity list of original entity (for property preservation)
;; Returns new ENAME on success, or nil on failure.
(defun _CadSetup-TessMakeEntity (data srcEd / pts isClosed is3d norm elev props
                                              plineGen globW dxfList newEnt lay
                                              hdrRes vOk pt)
  (setq pts      (cdr (assoc 'pts data))
        isClosed (cdr (assoc 'closed data))
        is3d     (cdr (assoc 'is3d data))
        norm     (cdr (assoc 'normal data))
        elev     (cdr (assoc 'elev data))
        props    (_CadSetup-TessCopyProps srcEd))

  ;; Remove redundant closing point when closed flag is set (prevents zero-length closing segment)
  (if (and isClosed (> (length pts) 2) (equal (car pts) (last pts) 1e-4))
    (setq pts (reverse (cdr (reverse pts))))
  )

  (if (or (null pts) (< (length pts) 2))
    nil
    (if (not is3d)
      ;; 2D / Planar -> LWPOLYLINE in original OCS & elevation
      (progn
        (setq plineGen (if (and (assoc 70 srcEd) (= (logand (cdr (assoc 70 srcEd)) 128) 128)) 128 0)
              globW    (if (and (= (cdr (assoc 0 srcEd)) "LWPOLYLINE")
                                (assoc 43 srcEd)
                                (numberp (cdr (assoc 43 srcEd)))
                                (> (cdr (assoc 43 srcEd)) 0.0))
                         (cdr (assoc 43 srcEd))
                         nil))
        (setq dxfList
          (append
            (list '(0 . "LWPOLYLINE")
                  '(100 . "AcDbEntity"))
            props
            (list '(100 . "AcDbPolyline")
                  (cons 90 (length pts))
                  (cons 70 (+ (if isClosed 1 0) plineGen)))
            (if globW (list (cons 43 globW)) nil)
            (list (cons 38 (if (numberp elev) elev 0.0)))
            (mapcar '(lambda (p) (list 10 (float (car p)) (float (cadr p)))) pts)
            (list (cons 210 (if norm norm '(0.0 0.0 1.0))))
          )
        )
        (entmakex dxfList)
      )

      ;; Non-planar 3D -> 3D POLYLINE in WCS
      (progn
        (setq lay (if (assoc 8 srcEd) (cdr (assoc 8 srcEd)) (getvar "CLAYER")))
        (setq hdrRes
          (entmakex
            (append
              (list '(0 . "POLYLINE")
                    '(100 . "AcDbEntity"))
              props
              (list '(100 . "AcDb3dPolyline")
                    '(66 . 1)
                    '(10 0.0 0.0 0.0)
                    (cons 70 (if isClosed 9 8)))
            )
          )
        )
        (if hdrRes
          (progn
            (setq vOk T)
            (foreach pt pts
              (if vOk
                (if (not (entmake
                           (list '(0 . "VERTEX")
                                 '(100 . "AcDbEntity")
                                 (cons 8 lay)
                                 '(100 . "AcDbVertex")
                                 '(100 . "AcDb3dPolylineVertex")
                                 (list 10
                                       (float (car pt))
                                       (float (cadr pt))
                                       (float (if (caddr pt) (caddr pt) 0.0)))
                                 '(70 . 32))))
                  (setq vOk nil)
                )
              )
            )
            (if (and vOk
                     (entmake (list '(0 . "SEQEND")
                                    '(100 . "AcDbEntity")
                                    (cons 8 lay))))
              hdrRes
              (progn
                (vl-catch-all-apply 'entdel (list hdrRes))
                nil
              )
            )
          )
          nil
        )
      )
    )
  )
)

;; TESSELLATE (Alias: TESS) : Convert Curves & Curved Polylines to Faceted Polylines
;; Powered by CadSetup:CurveToPoints from Helpers/Help_Geometry.lsp
;; Supports: LWPOLYLINE, 2D/3D POLYLINE, ARC, CIRCLE, ELLIPSE, SPLINE.
;; Non-mutating extraction, atomic undo, locked-layer guard, property & 2D/3D preservation.
(defun c:TESSELLATE ( / *error* oldCmd ss i ent ed layRec unlockedEnts skippedLocked
                        mode val deleteOrig done inp newVal converted skippedInvalid
                        totalVerts data newEnt msgParts )
  ;; 1. Localized Error Handler & Safe Stack Reset
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[TESSELLATE] Error: " msg))
    )
    (princ)
  )

  ;; 2. Save drafting environment
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 3. Initialize session-remembered defaults
  (if (not (and (boundp '*CadSetup-Tess-Mode*)
                (member *CadSetup-Tess-Mode* '(DEVIATION ANGLE))))
    (setq *CadSetup-Tess-Mode* 'DEVIATION)
  )
  (if (not (and (boundp '*CadSetup-Tess-Dev*)
                (numberp *CadSetup-Tess-Dev*)
                (> *CadSetup-Tess-Dev* 0.0)))
    (setq *CadSetup-Tess-Dev* 1.0)
  )
  (if (not (and (boundp '*CadSetup-Tess-Angle*)
                (numberp *CadSetup-Tess-Angle*)
                (> *CadSetup-Tess-Angle* 0.0)))
    (setq *CadSetup-Tess-Angle* 15.0)
  )
  (if (not (boundp '*CadSetup-Tess-Delete*))
    (setq *CadSetup-Tess-Delete* T)
  )

  ;; 4. Support Pickfirst pre-selection or prompt for curves
  (setq ss (ssget "_I" '((0 . "LWPOLYLINE,POLYLINE,ARC,CIRCLE,ELLIPSE,SPLINE"))))
  (if (not ss)
    (progn
      (princ "\nSelect polylines, arcs, circles, ellipses, or splines to tessellate: ")
      (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,ARC,CIRCLE,ELLIPSE,SPLINE"))))
    )
  )

  (if (and ss (> (sslength ss) 0))
    (progn
      (sssetfirst nil nil)

      ;; Filter out objects on locked layers
      (setq i 0 skippedLocked 0 unlockedEnts nil)
      (while (< i (sslength ss))
        (setq ent    (ssname ss i)
              ed     (entget ent)
              layRec (tblsearch "LAYER" (cdr (assoc 8 ed))))
        (if (and layRec (= (logand (cdr (assoc 70 layRec)) 4) 4))
          (setq skippedLocked (1+ skippedLocked))
          (setq unlockedEnts (cons ent unlockedEnts))
        )
        (setq i (1+ i))
      )
      (setq unlockedEnts (reverse unlockedEnts))

      (if (null unlockedEnts)
        (princ "\n[TESSELLATE] All selected curves are on locked layers.")
        (progn
          ;; 5. Interactive Options Loop (Enter runs immediately; number sets active mode value)
          (setq done nil)
          (while (not done)
            (setq mode       *CadSetup-Tess-Mode*
                  val        (if (eq mode 'DEVIATION) *CadSetup-Tess-Dev* *CadSetup-Tess-Angle*)
                  deleteOrig *CadSetup-Tess-Delete*)
            (initget 6 "Angle Deviation Delete Keep")
            (setq inp
              (getreal
                (strcat
                  "\n[TESSELLATE] Mode="
                  (if (eq mode 'DEVIATION)
                    (strcat "Deviation (" (rtos val 2 4) ")")
                    (strcat "Angle (" (rtos val 2 2) " deg)"))
                  " | Original=" (if deleteOrig "Delete" "Keep")
                  " — Enter value or [Angle/Deviation/Delete/Keep] <Run>: "
                )
              )
            )
            (cond
              ((null inp)
               (setq done T)
              )
              ((numberp inp)
               (if (eq mode 'DEVIATION)
                 (setq *CadSetup-Tess-Dev* inp)
                 (setq *CadSetup-Tess-Angle* inp)
               )
               (setq done T)
              )
              ((= inp "Angle")
               (setq *CadSetup-Tess-Mode* 'ANGLE)
               (initget 6)
               (setq newVal (getreal (strcat "\nMax angle per arc segment in degrees <"
                                             (rtos *CadSetup-Tess-Angle* 2 2) ">: ")))
               (if (and (numberp newVal) (> newVal 0.0))
                 (setq *CadSetup-Tess-Angle* newVal)
               )
              )
              ((= inp "Deviation")
               (setq *CadSetup-Tess-Mode* 'DEVIATION)
               (initget 6)
               (setq newVal (getreal (strcat "\nMax chord-height deviation in drawing units <"
                                             (rtos *CadSetup-Tess-Dev* 2 4) ">: ")))
               (if (and (numberp newVal) (> newVal 0.0))
                 (setq *CadSetup-Tess-Dev* newVal)
               )
              )
              ((= inp "Delete")
               (setq *CadSetup-Tess-Delete* T)
              )
              ((= inp "Keep")
               (setq *CadSetup-Tess-Delete* nil)
              )
            )
          )

          ;; 6. Batch Process inside Atomic Undo Transaction
          (setq mode           *CadSetup-Tess-Mode*
                val            (if (eq mode 'DEVIATION) *CadSetup-Tess-Dev* *CadSetup-Tess-Angle*)
                deleteOrig     *CadSetup-Tess-Delete*
                converted      0
                skippedInvalid 0
                totalVerts     0)

          (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))

          (foreach ent unlockedEnts
            (setq ed   (entget ent)
                  data (CadSetup:CurveToPoints ent mode val))
            (if data
              (progn
                (setq newEnt (_CadSetup-TessMakeEntity data ed))
                (if newEnt
                  (progn
                    (setq converted  (1+ converted)
                          totalVerts (+ totalVerts (length (cdr (assoc 'pts data)))))
                    (if deleteOrig
                      (vl-catch-all-apply 'entdel (list ent))
                    )
                  )
                  (setq skippedInvalid (1+ skippedInvalid))
                )
              )
              (setq skippedInvalid (1+ skippedInvalid))
            )
          )

          (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))

          ;; 7. Summary Report
          (setq msgParts
            (strcat "\n[TESSELLATE] Converted " (itoa converted) " curve(s) ("
                    (itoa totalVerts) " total vertices) using "
                    (if (eq mode 'DEVIATION)
                      (strcat "Deviation=" (rtos val 2 4))
                      (strcat "Angle=" (rtos val 2 2) " deg"))
                    (if deleteOrig " [Originals deleted]" " [Originals kept]")
                    "."))
          (if (> skippedLocked 0)
            (setq msgParts (strcat msgParts " (" (itoa skippedLocked) " on locked layer skipped.)"))
          )
          (if (> skippedInvalid 0)
            (setq msgParts (strcat msgParts " (" (itoa skippedInvalid) " mesh/invalid curve(s) skipped.)"))
          )
          (princ msgParts)
        )
      )
    )
    (princ "\n[TESSELLATE] No supported curves selected.")
  )

  ;; 8. Restore drafting environment
  (setvar "CMDECHO" oldCmd)
  (princ)
)

(if *CadSetup-Debug*
  (princ "\n[06_Utilities.lsp] Productivity utilities, styles loader and system repair tools loaded.")
)
(princ)