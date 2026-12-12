;;; ==========================================================================
;;; 03_Block-Isolate-Net.lsp - In-Place Block Isolation (IB / KB .NET Bridges)
;;; Layer    : Commands (Priority 03 - Blocks Suite)
;;; Commands : IB, IBD, IBH, IB-RESUME, IBSTATUS, KB, UKB, DKB, KBH, KBF, KBL, KBADD, KBREM, KBB, KBSTATUS
;;; Requires : DotNet_IsolateBlock.cs, DotNet_KbBlockEdit.cs
;;; ==========================================================================

(vl-load-com)

;;; --------------------------------------------------------------------------
;;; 1c. IN-PLACE BLOCK ISOLATION / SKETCHUP-STYLE COMPONENT EDITING (IB)
;;; --------------------------------------------------------------------------
;; Workflow:
;;   IB       : SketchUp-style In-Place Block / Component / Xref editing powered by
;;              AutoCAD native -REFEDIT orchestrated with a true nesting stack
;;              (DotNet_IsolateBlock.cs -> RefEditIbEngine):
;;              - Single-level click workflow (Root -> A -> B -> C):
;;                * At Root: click a block/Xref to open it in -REFEDIT.
;;                * Inside -REFEDIT: click (or double-click) a child block in the
;;                  active working set to close the current block and drill into
;;                  the child block in -REFEDIT.
;;                * Inside -REFEDIT: click a faded outer block (or faded parent)
;;                  to close the current block and switch to that root/parent block.
;;              - Dynamic Blocks, non-uniformly scaled local blocks, MINSERT, and
;;                anonymous (*U) blocks automatically open in BEDIT (and auto-resume
;;                the parent -REFEDIT level on UN / BCLOSE).
;;              - Uneditable Xrefs (XEDIT=0 or non-uniformly scaled) prompt to open
;;                directly via XOPEN.
;;   UN       : Step out 1 level (C -> B -> A -> Root), also on double-click outside.
;;   UNA      : Cascade exit all levels straight back to Root.
;;   IBD      : Discard current IB level edits and step back 1 level.
;;   IBH      : Toggle "Hide Rest of Model" inside active IB session.
;;   IBSTATUS : Display current IB nesting stack status.

;; Helper: Case-insensitive check that active REFEDITNAME matches target block name
(defun CadSetup:IbNameMatches ( actualName expectedName / a e )
  (setq a (strcase (cond (actualName) ("")))
        e (strcase (cond (expectedName) (""))))
  (and (/= a "")
       (or (= e "")
           (= a e)
           (wcmatch e (strcat "*|" a))
           (wcmatch a (strcat "*|" e))))
)

;; Helper: Probe AutoCAD's viewport pickbox at UCS point `pt` via (nentselp pt).
;; Returns the exact 0-based _Next count needed to reach `targetRefEnt` inside `rootEnt`,
;; or nil if `pt` does not hit `targetRefEnt` inside `rootEnt` at the current zoom.
(defun CadSetup:IbProbeNentsel ( pt rootEnt targetRefEnt / nres containers idx found )
  (if pt
    (progn
      (setq nres (vl-catch-all-apply 'nentselp (list pt)))
      (if (and (not (vl-catch-all-error-p nres))
               nres
               (listp nres)
               (= (length nres) 4)
               (listp (nth 3 nres)))
        (progn
          ;; (nth 3 nres) is (innermostContainer ... outermostContainer)
          (setq containers (reverse (nth 3 nres)))
          (if (or (null rootEnt) (eq (car containers) rootEnt))
            (if (or (null targetRefEnt) (eq targetRefEnt rootEnt))
              0
              (progn
                (setq idx   0
                      found nil)
                (foreach c (cdr containers)
                  (setq idx (1+ idx))
                  (if (and (null found) (eq c targetRefEnt))
                    (setq found idx)
                  )
                )
                found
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

;; Helper: Silently discard an unintended -REFEDIT session if a pick landed on the wrong nesting level
(defun CadSetup:IbCancelWrongRefedit ( )
  (if (/= (getvar "REFEDITNAME") "")
    (progn
      (sssetfirst nil nil)
      (command "_.refclose" "_D")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_Y")
      )
    )
  )
)

;; Helper: Silently save & close an active native RefEdit session
(defun CadSetup:IbCloseActiveRefedit ( / oldCmd oldExp )
  (if (/= (getvar "REFEDITNAME") "")
    (progn
      (if (and (fboundp 'CadSetup:NetRefIbIsHideRest) (CadSetup:NetRefIbIsHideRest))
        (command "_.UNISOLATEOBJECTS")
      )
      (if (fboundp 'CadSetup:NetRefIbBeforeClose)
        (CadSetup:NetRefIbBeforeClose)
      )
      (setq oldCmd (getvar "CMDECHO")
            oldExp (getvar "EXPERT"))
      (setvar "CMDECHO" 0)
      (setvar "EXPERT" 5)
      (sssetfirst nil nil)
      (command "_.refclose" "_S")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_Y")
      )
      (setvar "EXPERT" oldExp)
      (setvar "CMDECHO" oldCmd)
    )
  )
  (= (getvar "REFEDITNAME") "")
)

;; Helper: Silently discard & close an active native RefEdit session
(defun CadSetup:IbDiscardActiveRefedit ( / oldCmd oldExp )
  (if (/= (getvar "REFEDITNAME") "")
    (progn
      (if (and (fboundp 'CadSetup:NetRefIbIsHideRest) (CadSetup:NetRefIbIsHideRest))
        (command "_.UNISOLATEOBJECTS")
      )
      (setq oldCmd (getvar "CMDECHO")
            oldExp (getvar "EXPERT"))
      (setvar "CMDECHO" 0)
      (setvar "EXPERT" 5)
      (sssetfirst nil nil)
      (command "_.refclose" "_D")
      (while (> (getvar "CMDACTIVE") 0)
        (command "_Y")
      )
      (setvar "EXPERT" oldExp)
      (setvar "CMDECHO" oldCmd)
    )
  )
  (= (getvar "REFEDITNAME") "")
)

;; Helper: Isolate active -REFEDIT working set when IBH "Hide Rest of Model" is enabled
(defun CadSetup:IbApplyHideRest ( / ss )
  (if (and (fboundp 'CadSetup:NetRefIbGetWorkSetSs)
           (setq ss (CadSetup:NetRefIbGetWorkSetSs)))
    (progn
      (sssetfirst nil nil)
      (command "_.ISOLATEOBJECTS" ss "")
      T
    )
    nil
  )
)

;; Helper: Live prompt state from the .NET prompt tracker -> (seq kind message) or nil.
;; LASTPROMPT only holds the last *completed* line, so while -REFEDIT waits at
;; "Select nesting level [Ok/Next]" it can still read "Select reference:" (stale).
;; The tracker reports the prompt AutoCAD is really waiting at.
(defun CadSetup:IbPromptState ( / r )
  (if (fboundp 'CadSetup:NetIbPromptState)
    (progn
      (setq r (vl-catch-all-apply 'CadSetup:NetIbPromptState nil))
      (if (and r (not (vl-catch-all-error-p r)) (listp r) (numberp (car r)))
        r
        nil
      )
    )
    nil
  )
)

;; Helper: Classify a -REFEDIT prompt / message string
;; -> REF | NEST | NESTSEL | METHOD | ATT | YESNO | ERR | nil
(defun CadSetup:IbClassifyPrompt ( s )
  (setq s (strcase (cond (s) (""))))
  (cond
    ((= s "") nil)
    ((wcmatch s "*NOT A VALID*,*NOT FOUND*,*INVALID*,*CANNOT*,*ERROR*,*NOT ALLOWED*,*UNABLE*") 'ERR)
    ((wcmatch s "*SELECT REFERENCE*") 'REF)
    ((or (wcmatch s "*NESTING LEVEL*") (and (wcmatch s "*OK*") (wcmatch s "*NEXT*"))) 'NEST)
    ((wcmatch s "*SELECT NESTED*") 'NESTSEL)
    ((and (wcmatch s "*ALL*") (wcmatch s "*NESTED*")) 'METHOD)
    ((wcmatch s "*ATTRIBUTE*") 'ATT)
    ((and (wcmatch s "*YES*") (wcmatch s "*NO*")) 'YESNO)
    (T nil)
  )
)

;; Global: plain-language attempt log of the last CadSetup:IbRunRefEdit call ("\n"-separated)
(setq *CadSetup:IbLastAttemptTrace* nil)

;; Helper: Verified, prompt-driven native -REFEDIT launcher.
;; Drives -REFEDIT with a phase state machine (REF -> NEST -> METHOD -> ATT) that is confirmed by
;; the live .NET prompt tracker when available, and never cancels on a stale LASTPROMPT.
;; Returns T when the target block is open in REFEDIT; otherwise records a narrated attempt log in
;; *CadSetup:IbLastAttemptTrace* (printed later as ONE grouped report, not as scattered errors).
(defun CadSetup:IbRunRefEdit ( targetEnt pt nextCount hasAtt targetRefEnt targetBlkName ptCandidates
                               / *error* tryOnce oldCmd oldExp oldOs oldNomutt oldPickFirst
                                 reqNext candPts ok allTraces zoomed probeNext tracker idx )
  (defun *error* (msg)
    (if zoomed       (vl-catch-all-apply 'command (list "_.ZOOM" "_P")))
    (if oldPickFirst (setvar "PICKFIRST" oldPickFirst))
    (if oldNomutt    (setvar "NOMUTT" oldNomutt))
    (if oldOs        (setvar "OSMODE" oldOs))
    (if oldExp       (setvar "EXPERT" oldExp))
    (if oldCmd       (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IB] RefEdit driver error: " msg))
    )
    (princ)
  )

  ;; One -REFEDIT attempt. mode: "PT" (pick point) or "LIST" (entity + pick point).
  (defun tryOnce ( mode curPt effNext doZoom label / steps maxSteps remNext refSent oldSize
                   probedAfterZoom activeRefName st lastSeq live liveKind kind lpKind lp phase
                   reachedNest reason outcome )
    (setq remNext  (if effNext effNext 0)
          steps    0
          refSent  nil
          zoomed   nil
          phase    'REF
          reachedNest nil
          reason   nil
          outcome  nil)

    (if (and doZoom curPt)
      (progn
        (setq oldSize (getvar "VIEWSIZE"))
        (command "_.ZOOM" "_C" curPt (max 0.25 (* 0.015 oldSize)))
        (setq zoomed T)
        ;; Re-probe with (nentselp curPt) after zooming so remNext is exact for this view
        (if (> reqNext 0)
          (progn
            (setq probedAfterZoom (CadSetup:IbProbeNentsel curPt targetEnt targetRefEnt))
            (if probedAfterZoom
              (setq remNext probedAfterZoom)
            )
          )
        )
      )
    )

    (setq maxSteps (+ 12 remNext)
          st       (CadSetup:IbPromptState)
          lastSeq  (if st (car st)))

    (cond
      ((and (= mode "LIST") targetEnt curPt) (setq refSent T) (command "_.-refedit" (list targetEnt curPt)))
      (curPt                                 (setq refSent T) (command "_.-refedit" curPt))
      (T                                     (command "_.-refedit"))
    )

    (while (and (> (getvar "CMDACTIVE") 0) (< steps maxSteps) (null outcome))
      (setq steps  (1+ steps)
            st     (CadSetup:IbPromptState)
            live   (and st lastSeq (/= (car st) lastSeq))
            liveKind (if live (CadSetup:IbClassifyPrompt (caddr st)))
            lp     (cond ((getvar "LASTPROMPT")) (""))
            lpKind (CadSetup:IbClassifyPrompt lp))
      (if st (setq lastSeq (car st)))

      ;; Decide which prompt AutoCAD is waiting at
      (setq kind
        (cond
          ;; Live tracker saw a brand-new prompt: trust it completely
          (liveKind liveKind)
          (live 'OTHER)
          ;; No fresh tracker info: explicit error text right after our pick = rejected
          ((and (eq phase 'REF) refSent (eq lpKind 'ERR)) 'ERR)
          ;; LASTPROMPT clearly shows a later -REFEDIT prompt: use it
          ((member lpKind '(METHOD ATT YESNO NESTSEL)) lpKind)
          ;; Otherwise follow the documented -REFEDIT order (stale-proof)
          ((and (eq phase 'REF) (not refSent)) 'REF)
          ((member phase '(REF NEST)) 'NEST)
          ((eq phase 'METHOD) 'METHOD)
          ((eq phase 'ATT) 'ATT)
          (T 'OTHER)
        )
      )

      (cond
        ((eq kind 'REF)
         (if refSent
           ;; Live re-prompt for a reference = AutoCAD refused our pick
           (progn
             (setq outcome 'REJECTED
                   reason  (if (eq lpKind 'ERR) lp nil))
             (command)
           )
           (progn
             (setq refSent T)
             (cond
               ((and (= mode "LIST") targetEnt curPt) (command (list targetEnt curPt)))
               (curPt                                 (command curPt))
               (T (setq outcome 'REJECTED) (command))
             )
           )
         )
        )
        ((eq kind 'ERR)
         (setq outcome 'REJECTED
               reason  lp)
         (command)
        )
        ((eq kind 'NEST)
         (setq reachedNest T
               phase       'NEST)
         (if (> remNext 0)
           (progn (setq remNext (1- remNext)) (command "_Next"))
           (progn (setq phase 'METHOD) (command "_Ok"))
         )
        )
        ((eq kind 'METHOD)
         (setq phase 'ATT)
         (command "_All")
        )
        ((eq kind 'ATT)
         (setq phase 'DONE)
         (command (if (and hasAtt (> hasAtt 0)) "_Yes" "_No"))
        )
        ((eq kind 'YESNO)
         (command "_Yes")
        )
        ((eq kind 'NESTSEL)
         (command "")
        )
        (T
         (command "")
        )
      )
    )

    ;; Never leave a half-answered -REFEDIT running
    (if (> (getvar "CMDACTIVE") 0)
      (progn
        (if (null outcome) (setq outcome 'TIMEOUT))
        (command)
      )
    )

    (if zoomed
      (progn
        (setq zoomed nil)
        (command "_.ZOOM" "_P")
      )
    )

    (setq activeRefName (getvar "REFEDITNAME"))
    (cond
      ((= activeRefName "")
       (setq allTraces
         (cons
           (strcat label " -> "
             (cond
               ((eq outcome 'REJECTED)
                (strcat "AutoCAD rejected the pick"
                        (if (and reason (/= reason ""))
                          (strcat ": \"" (vl-string-trim " \t\r\n" reason) "\"")
                          " (AutoCAD gave no reason)")))
               ((eq outcome 'TIMEOUT)
                "-REFEDIT kept asking unexpected questions; cancelled safely")
               (reachedNest
                "reached the nesting prompt but AutoCAD did not start the edit session")
               (T
                "-REFEDIT ended without opening anything")
             )
           )
           allTraces))
       nil
      )
      ((CadSetup:IbNameMatches activeRefName targetBlkName)
       T
      )
      (T
       ;; Opened the wrong nesting level (e.g. parent instead of child): discard and retry
       (setq allTraces
         (cons (strcat label " -> opened wrong block \"" activeRefName "\" instead of \""
                       (cond (targetBlkName) ("")) "\" (discarded automatically)")
               allTraces))
       (CadSetup:IbCancelWrongRefedit)
       nil
      )
    )
  )

  (setq oldCmd       (getvar "CMDECHO")
        oldExp       (getvar "EXPERT")
        oldOs        (getvar "OSMODE")
        oldNomutt    (getvar "NOMUTT")
        oldPickFirst (getvar "PICKFIRST")
        reqNext      (if nextCount nextCount 0)
        tracker      (fboundp 'CadSetup:NetIbPromptState)
        candPts      (cond
                       ((and ptCandidates (listp ptCandidates)) ptCandidates)
                       (pt (list pt))
                       (T nil)))

  ;; Ensure AutoCAD locks non-working objects and dims background visibly
  (vl-catch-all-apply 'vl-registry-write
    (list
      (strcat "HKEY_CURRENT_USER\\" (vlax-product-key) "\\Profiles\\" (getvar "CPROFILE") "\\Dialogs\\RefeditDialog")
      "LockObjects"
      "1"))
  (if (or (null (getvar "XFADECTL")) (<= (getvar "XFADECTL") 0))
    (setvar "XFADECTL" 50)
  )

  (sssetfirst nil nil)
  (setvar "EXPERT" 5)
  (setvar "OSMODE" 0)
  (if tracker
    ;; Live tracker reads prompts directly: keep the command line clean (no echo / native noise)
    (progn (setvar "CMDECHO" 0) (setvar "NOMUTT" 1))
    ;; Pure LISP: LASTPROMPT is the only prompt source, so keep echo on
    (progn (setvar "CMDECHO" 1) (setvar "NOMUTT" 0))
  )

  (setq ok        nil
        allTraces nil
        *CadSetup:IbLastAttemptTrace* nil)

  (if (= reqNext 0)
    ;; Root Level (0 _Nexts): open outermost reference directly.
    ;; Pick point first (what -REFEDIT expects); entity+point second; then zoomed retries.
    (progn
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (and (not ok) (<= idx 3))
          (setq ok (tryOnce "PT" candPt 0 nil (strcat "Pick point #" (itoa idx))))
        )
      )
      (if (and (not ok) targetEnt (car candPts))
        (setq ok (tryOnce "LIST" (car candPts) 0 nil "Pick point #1 + entity"))
      )
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (and (not ok) (<= idx 2))
          (setq ok (tryOnce "PT" candPt 0 T (strcat "Zoomed-in pick point #" (itoa idx))))
        )
      )
    )
    ;; Nested Level (> 0 _Nexts): probe candidate points with (nentselp) & verify targetBlkName
    (progn
      ;; Pass 1: candidate points that already hit targetRefEnt in the current view
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (not ok)
          (progn
            (setq probeNext (CadSetup:IbProbeNentsel candPt targetEnt targetRefEnt))
            (if (and probeNext (> probeNext 0))
              (progn
                (setq ok (tryOnce "PT" candPt probeNext nil (strcat "Pick point #" (itoa idx))))
                (if (not ok)
                  (setq ok (tryOnce "LIST" candPt probeNext nil (strcat "Pick point #" (itoa idx) " + entity")))
                )
              )
            )
          )
        )
      )
      ;; Pass 2: zoom tightly onto each candidate point, re-probe, open -REFEDIT, restore view
      (setq idx 0)
      (foreach candPt candPts
        (setq idx (1+ idx))
        (if (not ok)
          (progn
            (setq ok (tryOnce "PT" candPt reqNext T (strcat "Zoomed-in pick point #" (itoa idx))))
            (if (not ok)
              (setq ok (tryOnce "LIST" candPt reqNext T (strcat "Zoomed-in pick point #" (itoa idx) " + entity")))
            )
          )
        )
      )
    )
  )

  (if (and (not ok) (null candPts))
    (setq allTraces (cons "No pickable point could be computed on the block (it may be empty, off-screen or on hidden layers)" allTraces))
  )

  (setvar "PICKFIRST" oldPickFirst)
  (setvar "NOMUTT" oldNomutt)
  (setvar "OSMODE" oldOs)
  (setvar "EXPERT" oldExp)
  (setvar "CMDECHO" oldCmd)

  (if (and (not ok) allTraces)
    (setq *CadSetup:IbLastAttemptTrace*
      (substr
        (apply 'strcat (mapcar '(lambda (s) (strcat "\n" s)) (reverse allTraces)))
        2))
  )
  ok
)

;; Helper: Print a grouped, narrated report for the pure-LISP path (no .NET engine loaded)
(defun CadSetup:IbPrintLispFailure ( blkName / lines )
  (princ "\n------------------------------------------------------------")
  (princ (strcat "\n[IB] Could not open \"" (cond (blkName) ("?")) "\" for in-place editing (AutoCAD -REFEDIT)."))
  (if *CadSetup:IbLastAttemptTrace*
    (progn
      (princ "\n  What was tried:")
      (setq lines 0)
      (foreach s (CadSetup:IbSplitLines *CadSetup:IbLastAttemptTrace*)
        (setq lines (1+ lines))
        (princ (strcat "\n    " (itoa lines) ". " s))
      )
    )
  )
  (princ (strcat "\n  Next: "
                 (if (and blkName (not (wcmatch blkName "*|*")))
                   (strcat "Opening \"" blkName "\" in the Block Editor instead (BCLOSE to save & return).")
                   "Blocks from an Xref can only be edited in the Xref file: use XOPEN.")))
  (princ "\n------------------------------------------------------------")
  (princ)
)

;; Helper: Split a "\n"-separated string into a list of non-empty lines
(defun CadSetup:IbSplitLines ( str / pos out )
  (while (setq pos (vl-string-search "\n" str))
    (if (> pos 0) (setq out (cons (substr str 1 pos) out)))
    (setq str (substr str (+ pos 2)))
  )
  (if (/= str "") (setq out (cons str out)))
  (reverse out)
)

;; Helper: Open a local block definition in the Block Editor (BLOCKEDITLOCK temporarily off)
(defun CadSetup:IbOpenBedit ( blkName / oldBlkLock )
  (if (and blkName (/= blkName "") (tblsearch "BLOCK" blkName))
    (progn
      (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
      (setvar "BLOCKEDITLOCK" 0)
      (command "._BEDIT" blkName)
      (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
    )
  )
  (= (getvar "BLOCKEDITOR") 1)
)

;; Helper: Execute -REFEDIT open from NetRefIb tuple:
;; (verb rootHandle ptUcs nextCount hasAtt targetName rehide breadcrumb level targetRefHandle pt1 pt2 ...)
(defun CadSetup:RefIbOpenFromParams ( res quiet / hnd target ptUcs nextCount hasAtt blkName rehide
                                                  targetRefHnd targetRefEnt ptCandidates tail ok afterRes )
  (if (and res (listp res)
           (or (= (car res) "OPEN_REFEDIT") (= (car res) "REOPEN")))
    (progn
      (setq hnd          (cadr res)
            ptUcs        (caddr res)
            nextCount    (cadddr res)
            hasAtt       (nth 4 res)
            blkName      (nth 5 res)
            rehide       (nth 6 res)
            targetRefHnd (nth 9 res)
            target       (if (and hnd (/= hnd "")) (handent hnd) nil)
            targetRefEnt (if (and targetRefHnd (/= targetRefHnd "")) (handent targetRefHnd) target)
            tail         (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr (cdr res)))))))))))
      (setq ptCandidates nil)
      (foreach p tail
        (if (and p (listp p))
          (setq ptCandidates (append ptCandidates (list p)))
        )
      )
      (if (and (null ptCandidates) ptUcs)
        (setq ptCandidates (list ptUcs))
      )

      (setq ok (CadSetup:IbRunRefEdit target ptUcs nextCount hasAtt targetRefEnt blkName ptCandidates))
      (setq afterRes (if (fboundp 'CadSetup:NetRefIbAfterOpen)
                       (if ok
                         (CadSetup:NetRefIbAfterOpen 1)
                         ;; Failure: hand the attempt log to .NET for ONE grouped report.
                         ;; Block Editor fallback only for user-initiated opens (not quiet step-backs).
                         (CadSetup:NetRefIbAfterOpen 0
                                                     (cond (*CadSetup:IbLastAttemptTrace*) (""))
                                                     (if quiet 0 1)))
                       nil))
      (if (and ok rehide)
        (CadSetup:IbApplyHideRest)
      )
      (cond
        ;; -REFEDIT refused the block: print ONE grouped report, then open it in the Block Editor
        ((and afterRes (listp afterRes) (= (car afterRes) "FALLBACK_BEDIT"))
         (if (and (cadr afterRes) (/= (cadr afterRes) ""))
           (princ (strcat "\n" (vl-string-left-trim "\r\n" (cadr afterRes))))
         )
         (CadSetup:IbOpenBedit (caddr afterRes))
         (setq ok (= (getvar "BLOCKEDITOR") 1))
         (if (not ok)
           (princ (strcat "\n[IB] Block Editor could not open \"" (cond ((caddr afterRes)) ("?")) "\" either."))
         )
        )
        ;; Failure reports are always shown; success banners only when not quiet
        ((and afterRes (listp afterRes) (cadr afterRes) (/= (cadr afterRes) "")
              (or (not quiet) (= (car afterRes) "ERR")))
         (princ (strcat "\n" (vl-string-left-trim "\r\n" (cadr afterRes))))
        )
        ((and (not ok) (not (fboundp 'CadSetup:NetRefIbAfterOpen)))
         (CadSetup:IbPrintLispFailure blkName)
         (if (and blkName (not (wcmatch blkName "*|*")))
           (setq ok (CadSetup:IbOpenBedit blkName))
         )
        )
      )
      ok
    )
    (progn
      (if (and res (listp res) (= (car res) "ERR") (cadr res))
        (princ (strcat "\n" (cadr res)))
      )
      nil
    )
  )
)

;; Helper: Dispatch structured instruction list returned by RefEditIbEngine
(defun CadSetup:RefIbDispatchResult ( res / code a1 oldBlkLock )
  (if (and res (listp res))
    (progn
      (setq code (car res)
            a1   (cadr res))
      (cond
        ((or (= code "OPEN_REFEDIT") (= code "REOPEN"))
         (CadSetup:RefIbOpenFromParams res nil)
        )
        ((= code "CLOSE_TO_DRILL")
         (if (CadSetup:IbCloseActiveRefedit)
           (if (fboundp 'CadSetup:NetRefIbResolvePending)
             (CadSetup:RefIbOpenFromParams (CadSetup:NetRefIbResolvePending) nil)
           )
           (princ "\n[IB] Failed to save current level before drilling inward.")
         )
        )
        ((= code "CLOSE_TO_SWITCH")
         (if (CadSetup:IbCloseActiveRefedit)
           (if (fboundp 'CadSetup:NetRefIbResolvePending)
             (CadSetup:RefIbOpenFromParams (CadSetup:NetRefIbResolvePending) nil)
           )
           (princ "\n[IB] Failed to save current level before switching blocks.")
         )
        )
        ((= code "CLOSE_TO_BEDIT")
         (if (CadSetup:IbCloseActiveRefedit)
           (progn
             (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
             (setvar "BLOCKEDITLOCK" 0)
             (command "._BEDIT" a1)
             (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
           )
           (princ "\n[IB] Failed to save current level before opening BEDIT.")
         )
        )
        ((= code "CLOSE_TO_XOPEN")
         (if (CadSetup:IbCloseActiveRefedit)
           (progn
             (if (fboundp 'CadSetup:NetRefIbAfterCloseOne)
               (CadSetup:NetRefIbAfterCloseOne)
             )
             (if (and a1 (/= a1 ""))
               (command "._XOPEN" a1)
             )
           )
         )
        )
        ((= code "BEDIT")
         (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
         (setvar "BLOCKEDITLOCK" 0)
         (if (and a1 (/= a1 ""))
           (command "._BEDIT" a1)
           (command "._BEDIT")
         )
         (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
        )
        ((= code "XOPEN")
         (if (and a1 (/= a1 ""))
           (command "._XOPEN" a1)
         )
        )
        ((= code "OK")
         (if a1 (princ a1))
        )
        ((= code "ERR")
         (if a1 (princ (strcat "\n" (vl-string-left-trim "\r\n" a1))))
        )
        ((= code "NOOP")
         nil
        )
      )
    )
  )
)

;; Pure-LISP emergency fallback if DotNet_IsolateBlock.cs is not loaded
(defun CadSetup:IbFallbackLisp ( / *error* GetGeomPt GetBlkName IsDynamicBlk wasInRefedit ss ent d cols rows
                                   hnd bname isDyn pt sel target oldCmd oldBlkLock )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IB] Error: " msg))
    )
    (princ)
  )

  (defun IsDynamicBlk (e / obj)
    (if (and e (entget e) (= (cdr (assoc 0 (entget e))) "INSERT"))
      (progn
        (setq obj (vlax-ename->vla-object e))
        (and (vlax-property-available-p obj 'IsDynamicBlock)
             (= (vla-get-IsDynamicBlock obj) :vlax-true))
      )
    )
  )

  (defun GetBlkName (e / obj)
    (setq obj (vlax-ename->vla-object e))
    (if (vlax-property-available-p obj 'EffectiveName)
      (vla-get-EffectiveName obj)
      (vla-get-Name obj)
    )
  )

  (defun GetGeomPt (insEnt / insData bName b0 dxf10 dxf210 dxf41 dxf42 dxf43 dxf50
                             blkDef subEnt subType pStart pEnd midParam ptLocal
                             c s x1 y1 z1 vx vy vz pWCS minPt maxPt)
    (setq insData (entget insEnt)
          bName   (cdr (assoc 2 insData))
          dxf10   (cdr (assoc 10 insData))
          dxf210  (cdr (assoc 210 insData))
          dxf41   (cdr (assoc 41 insData))
          dxf42   (cdr (assoc 42 insData))
          dxf43   (cdr (assoc 43 insData))
          dxf50   (cdr (assoc 50 insData))
          blkDef  (tblobjname "BLOCK" bName)
          b0      (cdr (assoc 10 (entget blkDef)))
          subEnt  (entnext blkDef))
    (while (and subEnt (not ptLocal))
      (setq subType (cdr (assoc 0 (entget subEnt))))
      (if (and (not (member subType '("ATTDEF" "SEQEND")))
               (/= (cdr (assoc 60 (entget subEnt))) 1))
        (if (and (not (vl-catch-all-error-p
                        (setq pStart (vl-catch-all-apply 'vlax-curve-getStartParam (list subEnt)))))
                 (not (vl-catch-all-error-p
                        (setq pEnd (vl-catch-all-apply 'vlax-curve-getEndParam (list subEnt)))))
                 pStart pEnd)
          (progn
            (setq midParam (if (wcmatch subType "*POLYLINE")
                             (+ pStart (min 0.5 (* 0.5 (- pEnd pStart))))
                             (* 0.5 (+ pStart pEnd))))
            (setq ptLocal (vl-catch-all-apply 'vlax-curve-getPointAtParam (list subEnt midParam)))
            (if (vl-catch-all-error-p ptLocal) (setq ptLocal nil))
          )
        )
      )
      (setq subEnt (entnext subEnt))
    )
    (if ptLocal
      (progn
        (setq ptLocal (mapcar '- ptLocal b0)
              x1 (* (car ptLocal) dxf41) y1 (* (cadr ptLocal) dxf42) z1 (* (caddr ptLocal) dxf43)
              c (cos dxf50) s (sin dxf50)
              vx (- (* x1 c) (* y1 s)) vy (+ (* x1 s) (* y1 c)) vz z1
              pWCS (trans (mapcar '+ dxf10 (list vx vy vz)) dxf210 0))
        (trans pWCS 0 1)
      )
      (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-getboundingbox (list (vlax-ename->vla-object insEnt) 'minPt 'maxPt))))
        (trans (mapcar '(lambda (a b) (* 0.5 (+ a b))) (vlax-safearray->list minPt) (vlax-safearray->list maxPt)) 0 1)
        (trans dxf10 dxf210 1)
      )
    )
  )

  (setq oldCmd (getvar "CMDECHO"))
  (cond
    ((setq ss (ssget "_I" '((0 . "INSERT"))))
     (setq ent (ssname ss 0)
           pt  (GetGeomPt ent))
    )
    ((setq sel (entsel "\n[IB] Select block or Xref to isolate: "))
     (if (= (cdr (assoc 0 (entget (car sel)))) "INSERT")
       (setq ent (car sel)
             pt  (cadr sel))
       (princ "\n[IB] Selected object is not a block or Xref.")
     )
    )
  )

  (if ent
    (progn
      (setq d     (entget ent)
            hnd   (cdr (assoc 5 d))
            cols  (cdr (assoc 70 d))
            rows  (cdr (assoc 71 d))
            bname (GetBlkName ent)
            isDyn (IsDynamicBlk ent))
      (setq wasInRefedit (/= (getvar "REFEDITNAME") ""))
      (if wasInRefedit (CadSetup:IbCloseActiveRefedit))
      (if (or isDyn (and cols (> cols 1)) (and rows (> rows 1)))
        (progn
          (setq oldBlkLock (getvar "BLOCKEDITLOCK"))
          (setvar "BLOCKEDITLOCK" 0)
          (command "._BEDIT" bname)
          (if oldBlkLock (setvar "BLOCKEDITLOCK" oldBlkLock))
        )
        (if (not (if (and hnd (setq target (handent hnd)) (entget target))
                   (CadSetup:IbRunRefEdit target pt 0 0 target bname (if pt (list pt) nil))
                   (CadSetup:IbRunRefEdit nil pt 1 0 nil bname (if pt (list pt) nil))))
          (progn
            (CadSetup:IbPrintLispFailure bname)
            (if (and (not (wcmatch bname "*|*"))
                     (not (CadSetup:IbOpenBedit bname)))
              (princ (strcat "\n[IB] Block Editor could not open \"" bname "\" either."))
            )
          )
        )
      )
    )
  )
  (if oldCmd (setvar "CMDECHO" oldCmd))
  (princ)
)

;; IB : Isolate Block â€” Native -REFEDIT-orchestrated SketchUp-style component editor
(defun c:IB ( / *error* oldCmd res )
  (vl-load-com)
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IB] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (fboundp 'CadSetup:NetRefIbEnter)
    (progn
      (setq res (CadSetup:NetRefIbEnter))
      (CadSetup:RefIbDispatchResult res)
    )
    (CadSetup:IbFallbackLisp)
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IB-RESUME : Internal idle callback to resume suspended -REFEDIT stack after manual BCLOSE
(defun c:IB-RESUME ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (princ)
  )
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (if (and (fboundp 'CadSetup:NetRefIbResumeBedit)
           (= (getvar "REFEDITNAME") "")
           (/= (getvar "BLOCKEDITOR") 1)
           (setq res (CadSetup:NetRefIbResumeBedit)))
    (CadSetup:RefIbOpenFromParams res nil)
  )
  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IBD : Discard edits in active IB level and step back 1 level
(defun c:IBD ( / *error* oldCmd discRes )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[IBD] Error: " msg))
    )
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (/= (getvar "REFEDITNAME") "")
    (if (CadSetup:IbDiscardActiveRefedit)
      (if (and (fboundp 'CadSetup:NetRefIbAfterDiscard)
               (setq discRes (CadSetup:NetRefIbAfterDiscard)))
        (if (= (car discRes) "REOPEN")
          (if (CadSetup:RefIbOpenFromParams discRes T)
            (princ (strcat "\n[IBD] Discarded changes -> stepped back to \"" (nth 5 discRes) "\" (" (nth 7 discRes) ")."))
            (princ (strcat "\n[IBD] Discarded changes, but failed to reopen parent \"" (nth 5 discRes) "\"."))
          )
          (princ (strcat "\n[IBD] Discarded changes & exited \"" (cadr discRes) "\" to Root."))
        )
        (princ "\n[IBD] Discarded native RefEdit session.")
      )
      (princ "\n[IBD] Failed to discard active RefEdit session.")
    )
    (princ "\n[IBD] No active IB session to discard.")
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IBH : Toggle SketchUp-style "Hide Rest of Model" during active IB session
(defun c:IBH ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (princ)
  )

  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (and (/= (getvar "REFEDITNAME") "")
           (fboundp 'CadSetup:NetRefIbHasStack)
           (CadSetup:NetRefIbHasStack)
           (fboundp 'CadSetup:NetRefIbToggleHideRest))
    (progn
      (setq res (CadSetup:NetRefIbToggleHideRest))
      (if (and res (car res))
        (progn
          (CadSetup:IbApplyHideRest)
          (princ "\n[IBH] Hide Rest of Model: ON.")
        )
        (progn
          (command "_.UNISOLATEOBJECTS")
          (princ "\n[IBH] Hide Rest of Model: OFF.")
        )
      )
    )
    (princ "\n[IBH] No active IB session.")
  )

  (setvar "CMDECHO" oldCmd)
  (princ)
)

;; IBSTATUS : Display current IB nesting stack status
(defun c:IBSTATUS ( / st refName )
  (setq refName (getvar "REFEDITNAME"))
  (cond
    ((and (fboundp 'CadSetup:NetRefIbStatus) (setq st (CadSetup:NetRefIbStatus)))
     (princ (strcat "\n[IB -REFEDIT] Level " (itoa (car st)) ": " (cadr st)
                    " | Hide Rest: " (if (caddr st) "ON" "OFF")
                    (if (cadddr st) " [Suspended in BEDIT]" "")))
    )
    ((and refName (/= refName ""))
     (princ (strcat "\n[IB -REFEDIT] Native RefEdit active: \"" refName "\"."))
    )
    (T
     (princ "\n[IB] At root canvas (no active IB session).")
    )
  )
  (princ)
)

;; Command Aliases for Isolate Block
(defun c:ISOLATEBLOCK  () (c:IB))
(defun c:ISOLATE-BLOCK () (c:IB))
(defun c:REFEDITALL    () (c:IB))
(defun c:REFEDIT-ALL   () (c:IB))
(defun c:IB-DISCARD    () (c:IBD))
(defun c:IB-HIDE       () (c:IBH))


;;; --------------------------------------------------------------------------
;;; 1d. IN-PLACE -REFEDIT-STYLE BLOCK EDITOR (KB, UKB, DKB, KBH, KBF, KBL,
;;;     KBADD, KBREM, KBB, KBSTATUS)
;;; --------------------------------------------------------------------------
;; Workflow (backed by DotNet_KbBlockEdit.cs):
;;   KB       : Explode a static block IN-PLACE right where it sits (supports
;;              any rotation, uniform scale, and mirrored uniform blocks with
;;              zero deformation). Surrounding geometry stays visible, faded
;;              (KBF=ON), and locked (KBL=ON) while OSNAPs still work on walls.
;;              - Inside KB: run KB on a child block to drill in (L1 -> L2 -> L3).
;;              - Inside KB: run KB on a faded outside block to auto-save & switch.
;;   UKB / UN : Inverse-transform working set back to block definition space,
;;              redefine the block (updating all instances), restore the edited
;;              block reference in-place, and step back 1 level (UNA cascades all).
;;   DKB      : Discard current level edits (restores original block untouched)
;;              and step back 1 level.
;;   KBH      : Toggle Hide Rest of Model ON/OFF (default: OFF / visible).
;;   KBF      : Toggle Fade Rest of Model ON/OFF (default: ON  / faded).
;;   KBL      : Toggle Lock Rest of Model ON/OFF (default: ON  / locked).
;;   KBADD    : Pull existing outside objects into the active block (REFSET Add).
;;   KBREM    : Push objects out of the active block into parent/drawing (REFSET Remove).
;;   KBB      : Pick a new base point for the active block (or Reset to original).
;;   KBSTATUS : Display current KB nesting depth, breadcrumb, and toggle states.

;; Helper: Returns T if the active drawing has an open KB editing stack
(defun CadSetup:KbHasStack ()
  (and (fboundp 'CadSetup:NetKbHasStack)
       (CadSetup:NetKbHasStack))
)

;; Helper: Ensure DotNet_KbBlockEdit.cs is loaded; prints actionable message if missing
(defun CadSetup:KbEnsureLoaded (tag)
  (if (fboundp 'CadSetup:NetKbEnter)
    T
    (progn
      (princ (strcat "\n[" tag "] DotNet_KbBlockEdit module is not loaded. Run DNB (or RCS) to build & load it."))
      nil
    )
  )
)

;; Helper: Trigger a silent viewport REGEN safely from LISP (never inside .NET LispFunction or UndoStart)
(defun CadSetup:KbRegenSilent ( / oldCmd )
  (setq oldCmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (if (fboundp 'command-s)
    (vl-catch-all-apply 'command-s (list "_.REGEN"))
    (vl-cmdf "_.REGEN")
  )
  (setvar "CMDECHO" oldCmd)
)

;; Helper: Save & pop 1 KB level (shared by UKB, UN, UNA)
;; Returns (T statusMsg), (nil errMsg), or nil when stack is empty.
(defun CadSetup:KbSaveOne ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[UKB] Error: " msg))
    )
    (princ)
  )

  (if (not (CadSetup:KbHasStack))
    nil
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq res (CadSetup:NetKbSaveOne))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if (and res (car res))
        (CadSetup:KbRegenSilent)
      )
      (setvar "CMDECHO" oldCmd)
      res
    )
  )
)

;; Helper: Cascade-save all active KB levels (shared by UNA and QS/SV)
;; Returns list of (okFlag statusMsg) pairs, or nil when stack is empty.
(defun CadSetup:KbSaveAll ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[KB] Error: " msg))
    )
    (princ)
  )

  (if (not (CadSetup:KbHasStack))
    nil
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq res (CadSetup:NetKbSaveAll))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if res
        (CadSetup:KbRegenSilent)
      )
      (setvar "CMDECHO" oldCmd)
      res
    )
  )
)

;; Helper: Discard & pop 1 KB level (shared by DKB)
;; Returns (T statusMsg), (nil errMsg), or nil when stack is empty.
(defun CadSetup:KbDiscardOne ( / *error* oldCmd res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[DKB] Error: " msg))
    )
    (princ)
  )

  (if (not (CadSetup:KbHasStack))
    nil
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
      (setq res (CadSetup:NetKbDiscardOne))
      (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
      (if (and res (car res))
        (CadSetup:KbRegenSilent)
      )
      (setvar "CMDECHO" oldCmd)
      res
    )
  )
)

;; Helper: Print standard (okFlag msg) response from NetKb* functions
(defun CadSetup:KbPrintResult (tag res)
  (if (and res (listp res) (cadr res) (/= (cadr res) ""))
    (princ (strcat "\n[" tag "] " (vl-string-right-trim "." (cadr res)) "."))
  )
)

;; KB : In-Place -REFEDIT-Style Block Editor (Enter, Drill In, or Switch Block)
(defun c:KB ( / *error* oldCmd ss ent res )
  (defun *error* (msg)
    (if oldCmd (setvar "CMDECHO" oldCmd))
    (if (boundp 'CadSetup:UndoReset) (CadSetup:UndoReset))
    (if (and msg (not (wcmatch (strcase msg t) "*break*,*cancel*,*exit*,*quit*")))
      (princ (strcat "\n[KB] Error: " msg))
    )
    (princ)
  )

  (if (CadSetup:KbEnsureLoaded "KB")
    (progn
      (setq oldCmd (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)

      ;; Check PickFirst selection
      (setq ss  (ssget "_I")
            ent nil)
      (cond
        ((and ss (> (sslength ss) 1))
         (sssetfirst nil nil)
         (princ (strcat "\n[KB] Select a single block only (" (itoa (sslength ss)) " objects selected)."))
        )
        (T
         (if ss
           (progn
             (setq ent (ssname ss 0))
             (sssetfirst nil nil)
           )
         )
         (if (boundp 'CadSetup:UndoStart) (CadSetup:UndoStart))
         (setq res (if ent
                     (CadSetup:NetKbEnter ent)
                     (CadSetup:NetKbEnter)))
         (if (boundp 'CadSetup:UndoEnd) (CadSetup:UndoEnd))
         (if (and res (car res))
           (CadSetup:KbRegenSilent)
         )
         (CadSetup:KbPrintResult "KB" res)
        )
      )

      (setvar "CMDECHO" oldCmd)
    )
  )
  (princ)
)

;; UKB : Save & redefine top KB block level in-place and step back 1 level
(defun c:UKB ( / res )
  (if (CadSetup:KbEnsureLoaded "UKB")
    (progn
      (setq res (CadSetup:KbSaveOne))
      (if res
        (CadSetup:KbPrintResult "UKB" res)
        (princ "\n[UKB] No active KB session.")
      )
    )
  )
  (princ)
)

;; DKB : Discard top KB block level edits (restore original block untouched) and step back 1 level
(defun c:DKB ( / res )
  (if (CadSetup:KbEnsureLoaded "DKB")
    (progn
      (setq res (CadSetup:KbDiscardOne))
      (if res
        (CadSetup:KbPrintResult "DKB" res)
        (princ "\n[DKB] No active KB session.")
      )
    )
  )
  (princ)
)

;; KBH : Toggle Hide Rest of Model ON/OFF during active KB session (default: OFF)
(defun c:KBH ( / res )
  (if (CadSetup:KbEnsureLoaded "KBH")
    (progn
      (setq res (CadSetup:NetKbToggleHide))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBH" res)
    )
  )
  (princ)
)

;; KBF : Toggle Fade Rest of Model ON/OFF during active KB session (default: ON)
(defun c:KBF ( / res )
  (if (CadSetup:KbEnsureLoaded "KBF")
    (progn
      (setq res (CadSetup:NetKbToggleFade))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBF" res)
    )
  )
  (princ)
)

;; KBL : Toggle Lock Rest of Model ON/OFF during active KB session (default: ON)
(defun c:KBL ( / res )
  (if (CadSetup:KbEnsureLoaded "KBL")
    (progn
      (setq res (CadSetup:NetKbToggleLock))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBL" res)
    )
  )
  (princ)
)

;; KBADD : Pull existing outside objects into the active KB block working set (REFSET Add)
(defun c:KBADD ( / res )
  (if (CadSetup:KbEnsureLoaded "KBADD")
    (progn
      (sssetfirst nil nil)
      (setq res (CadSetup:NetKbAdd))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBADD" res)
    )
  )
  (princ)
)

;; KBREM : Push objects out of the active KB block into parent/drawing (REFSET Remove)
(defun c:KBREM ( / res )
  (if (CadSetup:KbEnsureLoaded "KBREM")
    (progn
      (sssetfirst nil nil)
      (setq res (CadSetup:NetKbRemove))
      (if (and res (car res)) (CadSetup:KbRegenSilent))
      (CadSetup:KbPrintResult "KBREM" res)
    )
  )
  (princ)
)

;; KBB : Pick a new base point for the active KB block (or Reset to original)
(defun c:KBB ( / res )
  (if (CadSetup:KbEnsureLoaded "KBB")
    (progn
      (setq res (CadSetup:NetKbSetBase))
      (CadSetup:KbPrintResult "KBB" res)
    )
  )
  (princ)
)

;; KBSTATUS : Display current KB nesting depth, breadcrumb, and visual/lock toggle states
(defun c:KBSTATUS ( / st )
  (if (and (fboundp 'CadSetup:NetKbStatus) (setq st (CadSetup:NetKbStatus)))
    (princ (strcat "\n[KB] Level " (itoa (nth 0 st))
                   ": " (nth 1 st)
                   " (" (itoa (nth 6 st)) " obj, Space: " (nth 2 st) ")"
                   " | Fade: " (if (nth 4 st) "ON" "OFF")
                   " | Lock: " (if (nth 5 st) "ON" "OFF")
                   " | Hide: " (if (nth 3 st) "ON" "OFF")))
    (princ "\n[KB] At root canvas (no active KB session).")
  )
  (princ)
)

;; Command Aliases for KB In-Place Block Editor
(defun c:KBBASE     () (c:KBB))
(defun c:KB-DISCARD () (c:DKB))
(defun c:KB-HIDE    () (c:KBH))
(defun c:KB-FADE    () (c:KBF))
(defun c:KB-LOCK    () (c:KBL))
(defun c:KB-ADD     () (c:KBADD))
(defun c:KB-REM     () (c:KBREM))
(defun c:KB-BASE    () (c:KBB))


(princ)
