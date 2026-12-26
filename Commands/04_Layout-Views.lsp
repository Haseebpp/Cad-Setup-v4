;;; ==========================================================================
;;; 04_Layout-Views.lsp - Zoom, Views, Annotation Shortcuts & Layout Presentation
;;; Layer: Commands (Priority 04)
;;; Author   : Haseeb
;;; Commands : TS, SHEETSERIES (SHS), A0SERIES..A4SERIES, VPCLIPRECTANGLE (VR), VPCLIPDELETE (VD), ZOOMANNO (ZA, ZANNO)
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 1. PRESENTATION THEME SWITCHER (TS)
;;; --------------------------------------------------------------------------

;; TS : Toggle Layout between Dark Mode and Presentation White Paper (with Plot Styles)
(defun c:TS ( / *error* acadApp doc prefObj dispPref layouts actLay isPlotStyleOn darkColor whiteColor )
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[TS] Error: " msg))
    )
    (princ)
  )

  (setq acadApp    (CadSetup:GetAcad)
        doc        (CadSetup:GetDoc)
        prefObj    (if acadApp (vla-get-preferences acadApp))
        dispPref   (if prefObj (vla-get-display prefObj))
        layouts    (if doc (vla-get-layouts doc))
        actLay     (if doc (vla-get-ActiveLayout doc))
        whiteColor 16777215  ;; RGB: 255, 255, 255
        darkColor  3156001)  ;; RGB: 33, 40, 48 (Dark Charcoal)

  (if (and actLay dispPref layouts)
    (progn
      (setq isPlotStyleOn (= (vla-get-ShowPlotStyles actLay) :vlax-true))

      (if isPlotStyleOn
        ;; Switch to Dark Drafting Mode
        (progn
          (vla-put-GraphicsWinLayoutBackgrndColor dispPref darkColor)
          (vla-put-LayoutDisplayPaper dispPref :vlax-false)
          (vla-put-LayoutDisplayMargins dispPref :vlax-true)
          (vlax-for lay layouts
            (if (/= (strcase (vla-get-name lay)) "MODEL")
              (vla-put-ShowPlotStyles lay :vlax-false)
            )
          )
          (vla-regen doc 1)
          (princ "\n[TS] Switched to Dark Drafting Mode.")
        )
        ;; Switch to White Presentation Mode
        (progn
          (vla-put-GraphicsWinLayoutBackgrndColor dispPref whiteColor)
          (vla-put-LayoutDisplayPaper dispPref :vlax-true)
          (vla-put-LayoutDisplayMargins dispPref :vlax-false)
          (vlax-for lay layouts
            (if (/= (strcase (vla-get-name lay)) "MODEL")
              (vla-put-ShowPlotStyles lay :vlax-true)
            )
          )
          (vla-regen doc 1)
          (princ "\n[TS] Switched to White Presentation Mode.")
        )
      )
    )
    (princ "\n[TS] Active layout or display preferences not available.")
  )
  (princ)
)

;;; --------------------------------------------------------------------------
;;; 2. ISO SHEET SCALE SERIES GENERATOR (A0 / A1 / A2 / A3 / A4)
;;; --------------------------------------------------------------------------

;; Session defaults for SHEETSERIES
(if (not (boundp '*CadSetup-SheetSeries-LastSize*))
  (setq *CadSetup-SheetSeries-LastSize* "A3")
)
(if (not (boundp '*CadSetup-SheetSeries-LastOrient*))
  (setq *CadSetup-SheetSeries-LastOrient* "Landscape")
)

;; Helper: Lookup ISO A-series sheet dimensions & proportional right-edge title-block strip (mm)
;; Base reference: A3 = 420x297 mm with 50 mm (5 cm) right-edge title-block strip inside the sheet.
;; Returns (list sizeKey baseW baseH tbStripW) adjusted for orientation, or nil if unknown.
(defun CadSetup:GetSheetSeriesSpec (sheetSize orientation / key raw orient w h tb)
  (setq key    (strcase (if sheetSize sheetSize "A3"))
        orient (strcase (if orientation orientation "Landscape"))
        raw    (assoc key '(("A0" 1189.0 841.0 141.0)
                            ("A1"  841.0 594.0 100.0)
                            ("A2"  594.0 420.0  71.0)
                            ("A3"  420.0 297.0  50.0)
                            ("A4"  297.0 210.0  35.0))))
  (if raw
    (progn
      (setq w  (nth 1 raw)
            h  (nth 2 raw)
            tb (nth 3 raw))
      (if (= orient "PORTRAIT")
        (list key h w tb)
        (list key w h tb)
      )
    )
    nil
  )
)

;; Shared Engine: Generate ISO Scaled Reference Frames Diagonally (1:1 to 1:50)
;; Each frame includes the outer ISO sheet boundary and an inner right-edge title-block divider.
(defun CadSetup:GenerateSheetSeries (sheetSize defaultOrient cmdTag / *error* doc old-echo old-osmode old-layer
                                     orient loopDone userInput startPt spec sizeKey baseW baseH tbStripW
                                     targetLayer scaleList currentScale curW curH curTbW usableW
                                     pt1 pt2 xDiv divPt1 divPt2 gapX gapY
                                     sizeFactor textHt textMargin textPt textStr )
  (setq old-echo   (getvar "CMDECHO")
        old-osmode (getvar "OSMODE")
        old-layer  (getvar "CLAYER")
        doc        (if (vlax-get-acad-object)
                     (vla-get-activedocument (vlax-get-acad-object))
                   )
        orient     (if defaultOrient defaultOrient "Landscape")
        cmdTag     (if cmdTag cmdTag "SHEETSERIES"))

  (defun *error* (msg)
    (if old-osmode (setvar "OSMODE"  old-osmode))
    (if old-layer  (setvar "CLAYER"  old-layer))
    (if old-echo   (setvar "CMDECHO" old-echo))
    (if (boundp 'CadSetup:UndoReset)
      (CadSetup:UndoReset)
      (if doc (vla-endundomark doc))
    )
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[" cmdTag "] Error: " msg))
    )
    (princ)
  )

  ;; 1. Prompt for starting insertion point with inline [Landscape/Portrait] toggle
  (setq loopDone nil
        startPt  '(0.0 0.0 0.0))
  (while (not loopDone)
    (initget "Landscape Portrait")
    (setq userInput
      (getpoint
        (strcat "\n[" cmdTag "] Specify starting insertion point or [Landscape/Portrait] <0,0,0> (" orient "): ")
      )
    )
    (cond
      ((= userInput "Landscape")
       (setq orient "Landscape")
      )
      ((= userInput "Portrait")
       (setq orient "Portrait")
      )
      ((listp userInput)
       (setq startPt  (if userInput userInput '(0.0 0.0 0.0))
             loopDone T)
      )
      (T
       (setq startPt  '(0.0 0.0 0.0)
             loopDone T)
      )
    )
  )
  (if (not (caddr startPt))
    (setq startPt (list (car startPt) (cadr startPt) 0.0))
  )

  (setq spec (CadSetup:GetSheetSeriesSpec sheetSize orient))
  (if (not spec)
    (progn
      (princ (strcat "\n[" cmdTag "] Unsupported sheet size: " (vl-princ-to-string sheetSize)))
      (exit)
    )
  )
  (setq sizeKey  (nth 0 spec)
        baseW    (nth 1 spec)
        baseH    (nth 2 spec)
        tbStripW (nth 3 spec)
        *CadSetup-SheetSeries-LastSize*   sizeKey
        *CadSetup-SheetSeries-LastOrient* orient)

  ;; 2. Start undo group and silence command echoing
  (if (boundp 'CadSetup:UndoStart)
    (CadSetup:UndoStart)
    (if doc (vla-startundomark doc))
  )
  (setvar "CMDECHO" 0)
  (setvar "OSMODE"  0)

  ;; 3. Ensure target layer exists and is active
  (setq targetLayer "R-ANNO-FRME")
  (if (and (boundp 'CadSetup:EnsureLayerFromDb) CadSetup:EnsureLayerFromDb)
    (CadSetup:EnsureLayerFromDb targetLayer)
  )
  (if (and (boundp 'CadSetup:SetCurrentLayerSafe) CadSetup:SetCurrentLayerSafe)
    (CadSetup:SetCurrentLayerSafe targetLayer)
    (if (tblsearch "LAYER" targetLayer)
      (setvar "CLAYER" targetLayer)
      (command "_.layer" "_make" targetLayer "")
    )
  )

  ;; 4. Scale list and proportional label factor (A3 short side = 297 mm -> factor 1.0)
  (setq scaleList  '(1 5 10 15 20 25 30 35 40 45 50)
        sizeFactor (/ (min baseW baseH) 297.0))

  ;; 5. Generate frames, right-edge title-block divider, and inside labels along (+X, +Y)
  (foreach currentScale scaleList
    (setq curW    (* baseW currentScale)
          curH    (* baseH currentScale)
          curTbW  (* tbStripW currentScale)
          usableW (- curW curTbW))

    (setq pt1    startPt
          pt2    (list (+ (car pt1) curW) (+ (cadr pt1) curH) (caddr pt1))
          xDiv   (+ (car pt1) usableW)
          divPt1 (list xDiv (cadr pt1) (caddr pt1))
          divPt2 (list xDiv (cadr pt2) (caddr pt1)))

    ;; Draw outer ISO sheet boundary (LWPOLYLINE with fallback to RECTANG)
    (if (not (entmake
               (list
                 '(0 . "LWPOLYLINE")
                 '(100 . "AcDbEntity")
                 (cons 8 targetLayer)
                 '(100 . "AcDbPolyline")
                 '(90 . 4)
                 '(70 . 1)  ;; Closed polyline
                 (cons 10 (list (car pt1) (cadr pt1)))
                 (cons 10 (list (car pt2) (cadr pt1)))
                 (cons 10 (list (car pt2) (cadr pt2)))
                 (cons 10 (list (car pt1) (cadr pt2)))
               )))
      (command "._RECTANG" "_non" pt1 "_non" pt2)
    )

    ;; Draw inner vertical divider for right-edge title-block strip
    (if (not (entmake
               (list
                 '(0 . "LINE")
                 '(100 . "AcDbEntity")
                 (cons 8 targetLayer)
                 '(100 . "AcDbLine")
                 (cons 10 divPt1)
                 (cons 11 divPt2)
               )))
      (command "._LINE" "_non" divPt1 "_non" divPt2 "")
    )

    ;; Inside label: positioned inset from bottom-left corner of usable drawing area
    (setq textHt     (* 10.0 sizeFactor currentScale)
          textMargin (* 5.0  sizeFactor currentScale)
          textPt     (list (+ (car pt1) textMargin) (+ (cadr pt1) textMargin) (caddr pt1))
          textStr    (if (= (strcase orient) "PORTRAIT")
                       (strcat sizeKey " (Portrait) @ 1:" (itoa currentScale))
                       (strcat sizeKey " @ 1:" (itoa currentScale))
                     ))

    ;; Create MTEXT with Bottom-Left justification (Attachment 71 = 7)
    (if (not (entmake
               (list
                 '(0 . "MTEXT")
                 '(100 . "AcDbEntity")
                 (cons 8 targetLayer)
                 '(100 . "AcDbMText")
                 (cons 10 textPt)
                 (cons 40 textHt)
                 '(41 . 0.0)
                 '(71 . 7)  ;; Bottom Left
                 '(72 . 1)  ;; Left to Right
                 (cons 1 textStr)
               )))
      (command "._TEXT" "_J" "_BL" "_non" textPt textHt "0" textStr)
    )

    ;; Calculate dynamic gap (10% of frame dimensions) and step diagonally (+X, +Y)
    (setq gapX (* curW 0.10)
          gapY (* curH 0.10))
    (setq startPt (list (+ (car pt1) curW gapX)
                        (+ (cadr pt1) curH gapY)
                        (caddr pt1)))
  )

  ;; 6. Restore environment and finish
  (if (and (boundp 'CadSetup:SetCurrentLayerSafe) CadSetup:SetCurrentLayerSafe)
    (CadSetup:SetCurrentLayerSafe old-layer)
    (if old-layer (setvar "CLAYER" old-layer))
  )
  (if (boundp 'CadSetup:UndoEnd)
    (CadSetup:UndoEnd)
    (if doc (vla-endundomark doc))
  )
  (setvar "CMDECHO" old-echo)
  (setvar "OSMODE"  old-osmode)
  (princ
    (strcat "\n[" cmdTag "] Success: Created " (itoa (length scaleList))
            " diagonal " sizeKey " " orient " frames (1:1 to 1:50, "
            (rtos baseW 2 0) "x" (rtos baseH 2 0) " mm, drawing area "
            (rtos (- baseW tbStripW) 2 0) "x" (rtos baseH 2 0) " mm + "
            (rtos tbStripW 2 0) " mm right TB strip) on layer \"" targetLayer "\"."
    )
  )
  (princ)
)

;; SHEETSERIES : Interactive ISO Sheet Scale Series Generator (A0-A4, Landscape/Portrait)
(defun c:SHEETSERIES ( / defSize chosenSize defOrient )
  (setq defSize   (if *CadSetup-SheetSeries-LastSize* *CadSetup-SheetSeries-LastSize* "A3")
        defOrient (if *CadSetup-SheetSeries-LastOrient* *CadSetup-SheetSeries-LastOrient* "Landscape"))
  (initget "A0 A1 A2 A3 A4")
  (setq chosenSize (getkword (strcat "\n[SHEETSERIES] Choose sheet size [A0/A1/A2/A3/A4] <" defSize ">: ")))
  (if (not chosenSize) (setq chosenSize defSize))
  (CadSetup:GenerateSheetSeries chosenSize defOrient "SHEETSERIES")
)

;; A0SERIES : Generate ISO A0 Scaled Reference Frames Diagonally (1:1 to 1:50, 141mm right TB strip)
(defun c:A0SERIES () (CadSetup:GenerateSheetSeries "A0" "Landscape" "A0SERIES"))

;; A1SERIES : Generate ISO A1 Scaled Reference Frames Diagonally (1:1 to 1:50, 100mm right TB strip)
(defun c:A1SERIES () (CadSetup:GenerateSheetSeries "A1" "Landscape" "A1SERIES"))

;; A2SERIES : Generate ISO A2 Scaled Reference Frames Diagonally (1:1 to 1:50, 71mm right TB strip)
(defun c:A2SERIES () (CadSetup:GenerateSheetSeries "A2" "Landscape" "A2SERIES"))

;; A3SERIES : Generate ISO A3 Scaled Reference Frames Diagonally (1:1 to 1:50, 50mm / 5cm right TB strip)
(defun c:A3SERIES () (CadSetup:GenerateSheetSeries "A3" "Landscape" "A3SERIES"))

;; A4SERIES : Generate ISO A4 Scaled Reference Frames Diagonally (1:1 to 1:50, 35mm right TB strip)
(defun c:A4SERIES () (CadSetup:GenerateSheetSeries "A4" "Landscape" "A4SERIES"))

;;; --------------------------------------------------------------------------
;;; 3. VPCLIP RECTANGLE DUPLICATOR (VPCLIPRECTANGLE / VR)
;;; --------------------------------------------------------------------------

;; Global Configuration: Target Viewport Layer
(if (not (boundp '*VPCLIP-LAYER*))
  (setq *VPCLIP-LAYER* "02-VIEW-PORT")
)

;; Helper: Resolves selection to the actual VIEWPORT entity
;; Accepts both regular viewports and clipping boundaries (LWPOLYLINE, REGION, etc.)
(defun CadSetup:GetViewportEntity (ent / ed ss i found vp)
  (if (and ent (setq ed (entget ent)))
    (cond
      ;; Direct Viewport entity (exclude layout overall viewport cvport=1)
      ((= (cdr (assoc 0 ed)) "VIEWPORT")
       (if (and (assoc 69 ed) (> (cdr (assoc 69 ed)) 1))
         ent
         nil
       )
      )
      ;; Boundary or other object: find parent viewport in current layout
      (t
       (setq ss (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 (getvar 'ctab)))))
       (if ss
         (repeat (setq i (sslength ss))
           (setq vp (ssname ss (setq i (1- i))))
           (if (and (= (cdr (assoc 71 (entget vp))) 1)
                    (equal (cdr (assoc 340 (entget vp))) ent))
             (setq found vp)
           )
         )
       )
       found
      )
    )
  )
)

;; VPCLIPRECTANGLE : Copy Viewport and Clip with User-Drawn Rectangle
(defun c:VPCLIPRECTANGLE ( / *error* doc oldLayer oldCmdecho targetLayer
                             ssPre vpList i ent sel vpEnt
                             ssCopy preRect rect preCopy newVp e)

  ;; Error handler: safely restores environment on cancel or error
  (defun *error* (msg)
    (if oldCmdecho (setvar 'cmdecho oldCmdecho))
    (if oldLayer   (setvar 'clayer oldLayer))
    (sssetfirst nil nil)
    (if (boundp 'CadSetup:UndoReset)
      (CadSetup:UndoReset)
      (if doc (vla-endundomark doc))
    )
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\n[VR] Error: " msg))
    )
    (princ)
  )

  ;; Ensure execution is in Paper Space (Layout mode)
  (if (and (= (getvar 'tilemode) 0) (= (getvar 'cvport) 1))
    (progn
      (setq targetLayer (if *VPCLIP-LAYER* *VPCLIP-LAYER* "02-VIEW-PORT"))

      ;; ---------------------------------------------------------
      ;; CHECK PRE-SELECTION (PICKFIRST / IMPLIED SELECTION)
      ;; ---------------------------------------------------------
      (setq ssPre (ssget "_I"))
      (if ssPre
        (progn
          (setq vpList nil)
          (repeat (setq i (sslength ssPre))
            (setq ent (ssname ssPre (setq i (1- i))))
            (setq vpEnt (CadSetup:GetViewportEntity ent))
            ;; Deduplicate if both boundary and viewport were selected
            (if (and vpEnt (not (vl-position vpEnt vpList)))
              (setq vpList (cons vpEnt vpList))
            )
          )
          (sssetfirst nil nil) ; Clear active selection set

          (cond
            ;; Exactly one viewport found in pre-selection -> use it directly
            ((= (length vpList) 1)
             (setq vpEnt (car vpList))
            )
            ;; Multiple viewports found -> reset and prompt
            ((> (length vpList) 1)
             (setq vpEnt nil)
             (princ "\n[VR] Multiple viewports selected. Please pick one.")
            )
            ;; Non-viewport objects selected -> reset and prompt
            (t
             (setq vpEnt nil)
            )
          )
        )
      )

      ;; ---------------------------------------------------------
      ;; INTERACTIVE PROMPT (If not pre-selected or multiple picked)
      ;; ---------------------------------------------------------
      (while (and (not vpEnt)
                  (setq sel (entsel "\nSelect viewport or clipping boundary to copy & clip: ")))
        (setq ent (car sel))
        (setq vpEnt (CadSetup:GetViewportEntity ent))
        (if (not vpEnt)
          (princ "\n[VR] Selected object is not a valid viewport or clipping boundary. Try again.")
        )
      )

      ;; ---------------------------------------------------------
      ;; DRAW RECTANGLE & DUPLICATE/CLIP
      ;; ---------------------------------------------------------
      (if vpEnt
        (progn
          (setq doc (vla-get-activedocument (vlax-get-acad-object)))
          (if (boundp 'CadSetup:UndoStart)
            (CadSetup:UndoStart)
            (vla-startundomark doc)
          )

          (setq oldCmdecho (getvar 'cmdecho))
          (setvar 'cmdecho 0)
          (setq oldLayer (getvar 'clayer))

          ;; Ensure target layer exists in database and is thawed/unlocked
          (if (and (boundp 'CadSetup:EnsureLayerFromDb) CadSetup:EnsureLayerFromDb)
            (CadSetup:EnsureLayerFromDb targetLayer)
          )
          (if (and (boundp 'CadSetup:SetCurrentLayerSafe) CadSetup:SetCurrentLayerSafe)
            (CadSetup:SetCurrentLayerSafe targetLayer)
            (if (tblsearch "LAYER" targetLayer)
              (command "_.layer" "_on" targetLayer "_thaw" targetLayer "_unlock" targetLayer "_set" targetLayer "")
              (command "_.layer" "_make" targetLayer "")
            )
          )

          ;; Draw clipping rectangle directly on the target layer
          (setvar 'cmdecho 1)
          (setq preRect (entlast))
          (initcommandversion)
          (command "_.rectang")
          (while (> (getvar 'cmdactive) 0) (command pause))
          (setvar 'cmdecho 0)
          (setq rect (entlast))

          ;; Verify rectangle was drawn successfully
          (if (and rect (not (equal rect preRect)))
            (progn
              ;; Copy ONLY the viewport entity itself.
              ;; Omitting the old clipping boundary polyline prevents AutoCAD
              ;; from cloning it and leaving a duplicate polyline behind.
              (setq ssCopy (ssadd vpEnt))

              (setq preCopy (entlast))
              (command "_.copy" ssCopy "" "_non" '(0 0 0) "_non" '(0 0 0))
              (while (> (getvar 'cmdactive) 0) (command ""))

              ;; Identify the newly copied viewport
              (setq newVp nil)
              (setq e preCopy)
              (while (setq e (entnext e))
                (if (= (cdr (assoc 0 (entget e))) "VIEWPORT")
                  (setq newVp e)
                )
              )

              (if newVp
                (progn
                  ;; Assign viewport entity to the target layer and turn it on
                  (command "_.chprop" newVp "" "_layer" targetLayer "")
                  (command "_.mview" "_on" newVp "")

                  ;; Apply new rectangle boundary to the new viewport
                  (command "_.vpclip" newVp rect)
                  (while (> (getvar 'cmdactive) 0) (command ""))

                  (princ (strcat "\n[VR] Success: Viewport copied and clipped on layer \"" targetLayer "\"."))
                )
                (princ "\n[VR] Error: Failed to copy viewport.")
              )
            )
            (princ "\n[VR] Rectangle cancelled. No changes made.")
          )

          ;; Revert to the original working layer and restore settings
          (if (and (boundp 'CadSetup:SetCurrentLayerSafe) CadSetup:SetCurrentLayerSafe)
            (CadSetup:SetCurrentLayerSafe oldLayer)
            (setvar 'clayer oldLayer)
          )
          (setvar 'cmdecho oldCmdecho)
          (if (boundp 'CadSetup:UndoEnd)
            (CadSetup:UndoEnd)
            (vla-endundomark doc)
          )
        )
      )
    )
    (princ "\n[VR] Command must be used in Paper Space layout.")
  )
  (princ)
)

;; VPCLIPDELETE : Delete clipping boundary polygon from viewport(s) via VPCLIP
(defun c:VPCLIPDELETE ( / *error* doc oldCmdecho ssPre i ent sel vpEnt vpList
                          clipEnt count skipped )

  (defun *error* (msg)
    (if oldCmdecho (setvar 'cmdecho oldCmdecho))
    (sssetfirst nil nil)
    (if (boundp 'CadSetup:UndoReset)
      (CadSetup:UndoReset)
      (if doc (vla-endundomark doc))
    )
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[VD] Error: " msg))
    )
    (princ)
  )

  ;; Ensure execution is in Paper Space (Layout mode)
  (if (and (= (getvar 'tilemode) 0) (= (getvar 'cvport) 1))
    (progn
      ;; Check pre-selection (PICKFIRST)
      (setq ssPre  (ssget "_I")
            vpList nil)
      (if ssPre
        (progn
          (repeat (setq i (sslength ssPre))
            (setq ent (ssname ssPre (setq i (1- i))))
            (setq vpEnt (CadSetup:GetViewportEntity ent))
            (if (and vpEnt (not (vl-position vpEnt vpList)))
              (setq vpList (cons vpEnt vpList))
            )
          )
          (sssetfirst nil nil)
        )
      )

      ;; Interactive selection if nothing valid was pre-selected
      (while (and (not vpList)
                  (setq sel (entsel "\nSelect clipped viewport or clipping boundary to delete clip: ")))
        (setq vpEnt (CadSetup:GetViewportEntity (car sel)))
        (if vpEnt
          (setq vpList (list vpEnt))
          (princ "\n[VD] Selected object is not a valid viewport or clipping boundary. Try again.")
        )
      )

      ;; Run VPCLIP -> Delete on each clipped viewport
      (if vpList
        (progn
          (setq doc (vla-get-activedocument (vlax-get-acad-object)))
          (if (boundp 'CadSetup:UndoStart)
            (CadSetup:UndoStart)
            (vla-startundomark doc)
          )
          (setq oldCmdecho (getvar 'cmdecho))
          (setvar 'cmdecho 0)

          (setq count   0
                skipped 0)
          (foreach vpEnt vpList
            (setq clipEnt (cdr (assoc 340 (entget vpEnt))))
            (if clipEnt
              (progn
                (command "_.vpclip" vpEnt "_Delete")
                (while (> (getvar 'cmdactive) 0) (command ""))
                (setq count (1+ count))
              )
              (setq skipped (1+ skipped))
            )
          )

          (setvar 'cmdecho oldCmdecho)
          (if (boundp 'CadSetup:UndoEnd)
            (CadSetup:UndoEnd)
            (vla-endundomark doc)
          )

          (cond
            ((and (> count 0) (= skipped 0))
             (princ (strcat "\n[VD] Deleted clipping boundary from " (itoa count)
                            (if (= count 1) " viewport." " viewports.")))
            )
            ((and (> count 0) (> skipped 0))
             (princ (strcat "\n[VD] Deleted clipping boundary from " (itoa count)
                            (if (= count 1) " viewport" " viewports")
                            " (" (itoa skipped) " not clipped, skipped)."))
            )
            (t
             (princ "\n[VD] Selected viewport is not clipped.")
            )
          )
        )
      )
    )
    (princ "\n[VD] Command must be used in Paper Space layout.")
  )
  (princ)
)


;;; --------------------------------------------------------------------------
;;; 4. ZOOM ANNOTATIVE SCALE ENGINE (ZOOMANNO)
;;; --------------------------------------------------------------------------

;; ZOOMANNO : Automatically calculate and set annotative scale based on zoomed view
;; Supports Model Space (A3 sheet calibration) and Layout Viewports (exact custom scale)
;; Keyword options: [Current/Window/Object] <Current>
(defun c:ZOOMANNO ( / *error* doc oldCmdecho opt pt1 pt2 ss rawRatio intRatio
                      scaleName oldScale wasCreated actVP isLocked )

  (defun *error* (msg)
    (if oldCmdecho (setvar 'cmdecho oldCmdecho))
    (if (boundp 'CadSetup:UndoReset)
      (CadSetup:UndoReset)
      (if doc (vla-endundomark doc))
    )
    (if (and msg (not (wcmatch (strcase msg t) "*cancel*,*quit*,*exit*")))
      (princ (strcat "\n[ZOOMANNO] Error: " msg))
    )
    (princ)
  )

  ;; Guard: Reject pure Paper Space execution (cvport = 1)
  (if (and (= (getvar "TILEMODE") 0) (= (getvar "CVPORT") 1))
    (progn
      (princ "\n[ZOOMANNO] Command requires Model Space or an active floating Viewport.")
      (princ)
    )
    (progn
      (setq oldCmdecho (getvar 'cmdecho))
      (setvar 'cmdecho 0)

      (setq doc (if (boundp 'CadSetup:GetDoc)
                  (CadSetup:GetDoc)
                  (vla-get-activedocument (vlax-get-acad-object))))
      (if (boundp 'CadSetup:UndoStart)
        (CadSetup:UndoStart)
        (if doc (vla-startundomark doc))
      )

      ;; Check if active layout viewport is locked (if in layout)
      (if (and (= (getvar "TILEMODE") 0) (> (getvar "CVPORT") 1))
        (progn
          (setq actVP (CadSetup:GetActiveViewportObject))
          (if (and actVP
                   (= (vl-catch-all-apply 'vla-get-displaylocked (list actVP)) :vlax-true))
            (setq isLocked T)
          )
        )
      )

      ;; Prompt for option: [Current/Window/Object] <Current>
      (initget "Current Window Object")
      (setq opt (getkword "\n[ZOOMANNO] Set annotative scale from zoom [Current/Window/Object] <Current>: "))
      (if (or (null opt) (= opt "")) (setq opt "Current"))

      (cond
        ((= opt "Window")
         (if isLocked
           (princ "\n[ZOOMANNO] Notice: Active viewport is locked; using current zoom dimensions.")
           (progn
             (setq pt1 (getpoint "\nSpecify first corner of zoom window: "))
             (if pt1
               (progn
                 (setq pt2 (getcorner pt1 "\nSpecify opposite corner: "))
                 (if pt2
                   (command "_.zoom" "_w" "_non" pt1 "_non" pt2)
                 )
               )
             )
           )
         )
        )
        ((= opt "Object")
         (if isLocked
           (princ "\n[ZOOMANNO] Notice: Active viewport is locked; using current zoom dimensions.")
           (progn
             (princ "\nSelect object(s) to zoom and scale to: ")
             (setq ss (ssget))
             (if ss
               (command "_.zoom" "_o" ss "")
             )
           )
         )
        )
        (t nil) ; "Current" - keep view as is
      )

      ;; Calculate zoom scale ratio
      (setq rawRatio (CadSetup:CalculateZoomScaleRatio))
      (if rawRatio
        (progn
          (setq intRatio   (CadSetup:CalculateZoomScaleInteger rawRatio)
                scaleName  (strcat "1:" (itoa intRatio))
                oldScale   (getvar "CANNOSCALE")
                wasCreated (CadSetup:EnsureAnnoScale scaleName 1 intRatio))

          (CadSetup:SetAnnoScale scaleName)

          (princ (strcat "\n[ZOOMANNO] Active scale set: " oldScale " -> " scaleName
                         (if wasCreated " (new scale created)" " (existing scale)") "."))
        )
        (princ "\n[ZOOMANNO] Could not derive scale ratio from active view.")
      )

      (if (boundp 'CadSetup:UndoEnd)
        (CadSetup:UndoEnd)
        (if doc (vla-endundomark doc))
      )
      (setvar 'cmdecho oldCmdecho)
      (princ)
    )
  )
)

(if *CadSetup-Debug*
  (princ "\n[04_Layout-Views.lsp] View navigation, dimensions, and layout tools loaded.")
)
(princ)
