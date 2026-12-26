;;; ============================================================================
;;; 12e_A2D_Master_Cache.lsp - Master Drawing Cache Schema & Persistence Manager
;;; Suite    : Auto2DProjector Modular Drafting Software
;;; Role     : Level 6 - Single Source of Truth in DWG Named Object Dictionary
;;;            (A2D_MASTER_SCHEMA) + Self-Healing + JSON Export & Audit
;;; Commands : A2D-CACHE-INFO (A2INFO), A2D-CACHE-EXPORT (A2CACHE-JSON)
;;; Requires : Schemas/A2D_MasterCache_Schema.lsp, 12a_A2D_Stage_Core_Step.lsp
;;; ============================================================================

(vl-load-com)

;; Ensure schema constants exist even if loaded standalone before 00_A2D_Config
(if (and (not (boundp '*A2D-MASTER-NOD-KEY*))
         (fboundp 'a2d:safe-load-config-lsp)
         (fboundp 'a2d:schema-path))
  (a2d:safe-load-config-lsp (a2d:schema-path "A2D_MasterCache_Schema.lsp"))
)
(if (not (boundp '*A2D-MASTER-CACHE-VERSION*)) (setq *A2D-MASTER-CACHE-VERSION* "A2D-CACHE-V1"))
(if (not (boundp '*A2D-MASTER-NOD-KEY*))       (setq *A2D-MASTER-NOD-KEY*       "A2D_MASTER_SCHEMA"))
(if (not (boundp '*A2D-COMP-META-XREC*))       (setq *A2D-COMP-META-XREC*       "A2D_COMP_META"))

;;; ----------------------------------------------------------------------------
;;; SECTION 1: ALIST UTILITIES & DIMZIN-SAFE DETERMINISTIC SERIALIZER
;;; ----------------------------------------------------------------------------

(defun cache:alist-get (al key defVal / pair)
  (if (and (listp al) (setq pair (assoc key al)))
    (cdr pair)
    defVal
  )
)

(defun cache:alist-set (al key val / pair)
  (if (and (listp al) (setq pair (assoc key al)))
    (subst (cons key val) pair al)
    (append (if (listp al) al nil) (list (cons key val)))
  )
)

(defun cache:alist-merge (baseAl patchAl / res pair)
  (setq res (if (listp baseAl) baseAl nil))
  (if (listp patchAl)
    (foreach pair patchAl
      (if (vl-consp pair)
        (setq res (cache:alist-set res (car pair) (cdr pair)))
      )
    )
  )
  res
)

;; Readable timestamp string from AutoCAD CDATE ("YYYY-MM-DD HH:MM:SS")
(defun cache:timestamp ( / s)
  (setq s (rtos (getvar "CDATE") 2 6))
  (if (>= (strlen s) 15)
    (strcat (substr s 1 4) "-" (substr s 5 2) "-" (substr s 7 2) " "
            (substr s 10 2) ":" (substr s 12 2) ":" (substr s 14 2))
    s
  )
)

;; Format float safely for AutoLISP (read ...) regardless of DIMZIN / LUNITS
(defun cache:fmt-real (val / s)
  (setq s (rtos (float val) 2 6))
  (cond
    ((= s "") "0.0")
    ((= (substr s 1 1) ".")  (setq s (strcat "0" s)))
    ((= (substr s 1 2) "-.") (setq s (strcat "-0." (substr s 3))))
  )
  (if (null (vl-string-search "." s))
    (setq s (strcat s ".0"))
  )
  s
)

;; Escape string for AutoLISP (read ...)
(defun cache:escape-lisp-str (s / i len ch out)
  (setq i 1 len (strlen s) out "\"")
  (while (<= i len)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\")     (setq out (strcat out "\\\\")))
      ((= ch "\"")     (setq out (strcat out "\\\"")))
      ((= ch (chr 10)) (setq out (strcat out "\\n")))
      ((= ch (chr 13)) (setq out (strcat out "")))
      ((= ch (chr 9))  (setq out (strcat out "\\t")))
      (T               (setq out (strcat out ch)))
    )
    (setq i (1+ i))
  )
  (strcat out "\"")
)

;; Proper-list predicate (distinguishes dotted pairs (k . v) from proper lists)
(defun cache:proper-list-p (x / cur)
  (setq cur x)
  (while (vl-consp cur)
    (setq cur (cdr cur))
  )
  (null cur)
)

;; Deterministic pure-LISP serializer guaranteed readable by (read ...)
(defun cache:serialize (expr / tp out cur firstP)
  (setq tp (type expr))
  (cond
    ((null expr) "nil")
    ((eq expr T) "T")
    ((= tp 'INT)  (itoa expr))
    ((= tp 'REAL) (cache:fmt-real expr))
    ((= tp 'STR)  (cache:escape-lisp-str expr))
    ((= tp 'SYM)  (vl-symbol-name expr))
    ((= tp 'LIST)
      (if (cache:proper-list-p expr)
        (progn
          (setq out "(" cur expr firstP T)
          (while cur
            (if firstP
              (setq firstP nil)
              (setq out (strcat out " "))
            )
            (setq out (strcat out (cache:serialize (car cur)))
                  cur (cdr cur))
          )
          (strcat out ")")
        )
        ;; Dotted pair (a . b)
        (strcat "(" (cache:serialize (car expr)) " . " (cache:serialize (cdr expr)) ")")
      )
    )
    (T (cache:escape-lisp-str (vl-princ-to-string expr)))
  )
)

;; Safe deserializer
(defun cache:deserialize (str / res)
  (if (and (= (type str) 'STR) (> (strlen str) 0))
    (progn
      (setq res (vl-catch-all-apply 'read (list str)))
      (if (vl-catch-all-error-p res) nil res)
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 2: DWG NAMED OBJECT DICTIONARY ("A2D_MASTER_SCHEMA") XRECORD ENGINE
;;; ----------------------------------------------------------------------------

;; Locate (or optionally create) the "A2D_MASTER_SCHEMA" dictionary in (namedobjdict)
(defun cache:get-nod-dict (createP / nod rec dictEnt)
  (setq nod (namedobjdict)
        rec (dictsearch nod *A2D-MASTER-NOD-KEY*))
  (cond
    (rec (cdr (assoc -1 rec)))
    (createP
      (setq dictEnt (entmakex '((0 . "DICTIONARY") (100 . "AcDbDictionary"))))
      (if dictEnt
        (progn
          (dictadd nod *A2D-MASTER-NOD-KEY* dictEnt)
          dictEnt
        )
        nil
      )
    )
    (T nil)
  )
)

;; Split a string into <= 200-char DXF (300 . chunk) pairs for safe XRecord storage
(defun cache:make-dxf-chunks (str / len pos sz chunks)
  (setq len    (strlen str)
        pos    1
        sz     200
        chunks nil)
  (if (= len 0)
    (list (cons 300 ""))
    (progn
      (while (<= pos len)
        (setq chunks (cons (cons 300 (substr str pos sz)) chunks)
              pos    (+ pos sz))
      )
      (reverse chunks)
    )
  )
)

;; Write any LISP expression to NOD["A2D_MASTER_SCHEMA"][keyName] as a chunked XRecord
(defun cache:write-xrec-expr (keyName expr / dictEnt payload chunks xEnt)
  (if (and (= (type keyName) 'STR) (> (strlen keyName) 0))
    (progn
      (setq dictEnt (cache:get-nod-dict T))
      (if dictEnt
        (progn
          (if (dictsearch dictEnt keyName)
            (vl-catch-all-apply 'dictremove (list dictEnt keyName))
          )
          (setq payload (cache:serialize expr)
                chunks  (cache:make-dxf-chunks payload)
                xEnt    (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord")) chunks)))
          (if xEnt
            (progn
              (dictadd dictEnt keyName xEnt)
              T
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

;; Read and deserialize LISP expression from NOD["A2D_MASTER_SCHEMA"][keyName]
(defun cache:read-xrec-expr (keyName / dictEnt rec pair parts payload)
  (setq dictEnt (cache:get-nod-dict nil))
  (if (and dictEnt (= (type keyName) 'STR) (> (strlen keyName) 0)
           (setq rec (dictsearch dictEnt keyName)))
    (progn
      (setq parts nil)
      (foreach pair rec
        (if (= (car pair) 300)
          (setq parts (cons (cdr pair) parts))
        )
      )
      (setq payload (apply 'strcat (reverse parts)))
      (cache:deserialize payload)
    )
    nil
  )
)

;; Delete a single key from NOD["A2D_MASTER_SCHEMA"]
(defun cache:delete-xrec (keyName / dictEnt)
  (setq dictEnt (cache:get-nod-dict nil))
  (if (and dictEnt (= (type keyName) 'STR) (dictsearch dictEnt keyName))
    (progn
      (vl-catch-all-apply 'dictremove (list dictEnt keyName))
      T
    )
    nil
  )
)

;; List all entry keys inside NOD["A2D_MASTER_SCHEMA"] optionally matching prefix
(defun cache:list-keys (prefixOrNil / dictEnt ed pair k pU out)
  (setq dictEnt (cache:get-nod-dict nil)
        out     nil
        pU      (if prefixOrNil (strcase prefixOrNil) nil))
  (if (and dictEnt (setq ed (entget dictEnt)))
    (foreach pair ed
      (if (= (car pair) 3)
        (progn
          (setq k (cdr pair))
          (if (or (null pU)
                  (and (>= (strlen k) (strlen pU))
                       (= (strcase (substr k 1 (strlen pU))) pU)))
            (setq out (cons k out))
          )
        )
      )
    )
  )
  (reverse out)
)

;; Wipe the entire "A2D_MASTER_SCHEMA" dictionary from (namedobjdict)
(defun cache:clear-all ( / nod)
  (setq nod (namedobjdict))
  (if (dictsearch nod *A2D-MASTER-NOD-KEY*)
    (progn
      (vl-catch-all-apply 'dictremove (list nod *A2D-MASTER-NOD-KEY*))
      T
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 3: HIGH-LEVEL MASTER ASSEMBLY & COMPONENT SCHEMA CRUD
;;; ----------------------------------------------------------------------------

(defun cache:asm-key (ownerHandle)
  (strcat "ASM_" (strcase (vl-princ-to-string ownerHandle)))
)

(defun cache:comp-key (masterOwner compId)
  (strcat "COMP_" (strcase (vl-princ-to-string masterOwner)) "_" (strcase (vl-princ-to-string compId)))
)

(defun cache:read-header ()
  (cache:read-xrec-expr "_HEADER")
)

(defun cache:write-header (ownerList / dedup o)
  (setq dedup nil)
  (foreach o ownerList
    (if (and (= (type o) 'STR) (> (strlen o) 0)
             (not (vl-some (function (lambda (x) (= (strcase x) (strcase o)))) dedup)))
      (setq dedup (cons o dedup))
    )
  )
  (cache:write-xrec-expr "_HEADER"
    (list
      (cons 'schema-version *A2D-MASTER-CACHE-VERSION*)
      (cons 'updated-at     (cache:timestamp))
      (cons 'assemblies     (reverse dedup))
    )
  )
)

(defun cache:read-assembly (ownerHandle)
  (if (and (= (type ownerHandle) 'STR) (> (strlen ownerHandle) 0))
    (cache:read-xrec-expr (cache:asm-key ownerHandle))
    nil
  )
)

(defun cache:write-assembly (ownerHandle asmAlist / rec hdr asms)
  (if (and (= (type ownerHandle) 'STR) (> (strlen ownerHandle) 0) (listp asmAlist))
    (progn
      (setq rec (cache:alist-merge
                  (list
                    (cons 'schema-version *A2D-MASTER-CACHE-VERSION*)
                    (cons 'owner-handle   ownerHandle)
                    (cons 'dismantle-mode "NONE")
                    (cons 'project-master T))
                  asmAlist)
            rec (cache:alist-set rec 'owner-handle ownerHandle)
            rec (cache:alist-set rec 'updated-at   (cache:timestamp)))
      (cache:write-xrec-expr (cache:asm-key ownerHandle) rec)
      (setq hdr  (cache:read-header)
            asms (if hdr (cache:alist-get hdr 'assemblies nil) nil))
      (if (not (vl-some (function (lambda (x) (= (strcase x) (strcase ownerHandle)))) asms))
        (cache:write-header (append asms (list ownerHandle)))
        (cache:write-header asms)
      )
      rec
    )
    nil
  )
)

(defun cache:delete-assembly (ownerHandle / asm cid k hdr asms newAsms)
  (if (and (= (type ownerHandle) 'STR) (> (strlen ownerHandle) 0))
    (progn
      (setq asm (cache:read-assembly ownerHandle))
      (if asm
        (foreach cid (cache:alist-get asm 'component-ids nil)
          (cache:delete-xrec (cache:comp-key ownerHandle cid))
        )
      )
      ;; Also remove any stray COMP_<owner>_* keys
      (foreach k (cache:list-keys (strcat "COMP_" (strcase ownerHandle) "_"))
        (cache:delete-xrec k)
      )
      (cache:delete-xrec (cache:asm-key ownerHandle))
      (setq hdr  (cache:read-header)
            asms (if hdr (cache:alist-get hdr 'assemblies nil) nil)
            newAsms (vl-remove-if
                      (function (lambda (x) (= (strcase x) (strcase ownerHandle))))
                      asms))
      (cache:write-header newAsms)
      T
    )
    nil
  )
)

(defun cache:list-assemblies ( / hdr owners out o k asm)
  (setq hdr    (cache:read-header)
        owners (if hdr (cache:alist-get hdr 'assemblies nil) nil)
        out    nil)
  (if owners
    (foreach o owners
      (if (setq asm (cache:read-assembly o))
        (setq out (cons asm out))
      )
    )
    ;; Fallback scan if header is missing
    (foreach k (cache:list-keys "ASM_")
      (if (setq asm (cache:read-xrec-expr k))
        (setq out (cons asm out))
      )
    )
  )
  (reverse out)
)

(defun cache:read-component (masterOwner compId)
  (if (and (= (type masterOwner) 'STR) (= (type compId) 'STR)
           (> (strlen masterOwner) 0) (> (strlen compId) 0))
    (cache:read-xrec-expr (cache:comp-key masterOwner compId))
    nil
  )
)

(defun cache:write-component (masterOwner compId compAlist / rec asm cids)
  (if (and (= (type masterOwner) 'STR) (= (type compId) 'STR) (listp compAlist))
    (progn
      (setq rec (cache:alist-merge
                  (list
                    (cons 'schema-version *A2D-MASTER-CACHE-VERSION*)
                    (cons 'comp-id        compId)
                    (cons 'master-owner   masterOwner)
                    (cons 'project        T)
                    (cons 'orient-mode    "LOCAL")
                    (cons 'gizmo-mode     "CARD")
                    (cons 'status         "ACTIVE"))
                  compAlist)
            rec (cache:alist-set rec 'comp-id      compId)
            rec (cache:alist-set rec 'master-owner masterOwner)
            rec (cache:alist-set rec 'updated-at   (cache:timestamp)))
      (cache:write-xrec-expr (cache:comp-key masterOwner compId) rec)
      ;; Keep parent assembly's component-ids index synced
      (setq asm (cache:read-assembly masterOwner))
      (if asm
        (progn
          (setq cids (cache:alist-get asm 'component-ids nil))
          (if (not (vl-some (function (lambda (x) (= (strcase x) (strcase compId)))) cids))
            (cache:write-assembly masterOwner
              (cache:alist-set asm 'component-ids (append cids (list compId))))
          )
        )
      )
      rec
    )
    nil
  )
)

(defun cache:delete-component (masterOwner compId / asm cids)
  (if (and (= (type masterOwner) 'STR) (= (type compId) 'STR))
    (progn
      (cache:delete-xrec (cache:comp-key masterOwner compId))
      (setq asm (cache:read-assembly masterOwner))
      (if asm
        (progn
          (setq cids (vl-remove-if
                       (function (lambda (x) (= (strcase x) (strcase compId))))
                       (cache:alist-get asm 'component-ids nil)))
          (cache:write-assembly masterOwner (cache:alist-set asm 'component-ids cids))
        )
      )
      T
    )
    nil
  )
)

(defun cache:list-components (masterOwner / asm cids out cid c k)
  (setq asm  (cache:read-assembly masterOwner)
        cids (if asm (cache:alist-get asm 'component-ids nil) nil)
        out  nil)
  (if cids
    (foreach cid cids
      (if (setq c (cache:read-component masterOwner cid))
        (setq out (cons c out))
      )
    )
    (foreach k (cache:list-keys (strcat "COMP_" (strcase masterOwner) "_"))
      (if (setq c (cache:read-xrec-expr k))
        (setq out (cons c out))
      )
    )
  )
  (reverse out)
)

;; Reverse lookup: given a segregated component's Model Space INSERT handle,
;; return (list masterOwner compRec) or nil.
(defun cache:find-component-by-owner (compOwnerHandle / targetU found asms asm mOwn comps c co)
  (setq found nil)
  (if (and (= (type compOwnerHandle) 'STR) (> (strlen compOwnerHandle) 0))
    (progn
      (setq targetU (strcase compOwnerHandle)
            asms    (cache:list-assemblies))
      (foreach asm asms
        (if (null found)
          (progn
            (setq mOwn  (cache:alist-get asm 'owner-handle "")
                  comps (cache:list-components mOwn))
            (foreach c comps
              (if (null found)
                (progn
                  (setq co (cache:alist-get c 'comp-owner ""))
                  (if (and (= (type co) 'STR) (= (strcase co) targetU))
                    (setq found (list mOwn c))
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  found
)

;; Migrate Master Assembly + all its Component records when ownerHandle changes (orphan copy adoption)
(defun cache:relink-master-owner (oldOwner newOwner newMembersCsv /
                                  asm comps c cid newAsm en)
  (if (and (= (type oldOwner) 'STR) (= (type newOwner) 'STR)
           (/= (strcase oldOwner) (strcase newOwner)))
    (progn
      (setq asm (cache:read-assembly oldOwner))
      (if asm
        (progn
          (setq comps  (cache:list-components oldOwner)
                newAsm (cache:alist-set asm 'owner-handle newOwner))
          (if newMembersCsv
            (setq newAsm (cache:alist-set newAsm 'members-csv newMembersCsv))
          )
          (cache:delete-assembly oldOwner)
          (cache:write-assembly newOwner newAsm)
          (foreach c comps
            (setq cid (cache:alist-get c 'comp-id ""))
            (if (/= cid "")
              (progn
                (setq c (cache:alist-set c 'master-owner newOwner))
                (cache:write-component newOwner cid c)
                ;; Update A2D_COMP_META on the live segregated component INSERT too
                (if (and (fboundp 'dism:set-comp-meta)
                         (setq en (handent (cache:alist-get c 'comp-owner ""))))
                  (dism:set-comp-meta
                    (vl-catch-all-apply 'vlax-ename->vla-object (list en))
                    (list (cons 'master-owner newOwner)
                          (cons 'comp-id      cid)
                          (cons 'block-name   (cache:alist-get c 'block-name ""))
                          (cons 'variant-key  (cache:alist-get c 'variant-key ""))
                          (cons 'parent-path  (cache:alist-get c 'parent-path ""))
                          (cons 'qty          (cache:alist-get c 'qty 1))
                          (cons 'orient-mode  (cache:alist-get c 'orient-mode "LOCAL"))))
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

;;; ----------------------------------------------------------------------------
;;; SECTION 4: CAPTURE GENERATED DRAWINGS (VIEWS, BLOCKS, SHEETS) INTO SCHEMA
;;; ----------------------------------------------------------------------------

;; Capture all generated 2D VIEW_CACHE records for ownerHandle (Master or Component)
(defun cache:capture-views-for-owner (ownerHandle liveViews liveSecs liveDets targetScale /
                                      frames frByCode fr fMeta vid allItems it code kind
                                      vKey vTitle gh msC vw vh mag effSc pShift bx by pTag sig
                                      fHandle ents blkDefs entHandles r2lSig o bNm h s out)
  (setq frames   (if (fboundp 'a2d:collect-view-frames) (a2d:collect-view-frames ownerHandle) nil)
        frByCode nil)
  (foreach fr frames
    (setq fMeta (nth 1 fr)
          vid   (strcase (vl-princ-to-string (cdr (assoc 'view-id fMeta)))))
    (setq frByCode (cons (cons vid fr) frByCode))
  )

  (setq allItems (append liveViews liveSecs liveDets)
        out      nil)
  (foreach it allItems
    (setq code   (cdr (assoc 'code it))
          kind   (strcase (vl-princ-to-string (cdr (assoc 'kind it))))
          vKey   (cond
                   ((= kind "VIEW")    (vl-princ-to-string (cdr (assoc 'view-key it))))
                   ((= kind "SECTION") (strcat "SEC_" (vl-princ-to-string (cdr (assoc 'axis (cdr (assoc 'sec-spec it)))))))
                   (T                  "DETAIL"))
          vTitle (if (cdr (assoc 'view-title it)) (cdr (assoc 'view-title it)) kind)
          gh     (if (cdr (assoc 'gizmo-handle it)) (cdr (assoc 'gizmo-handle it)) "")
          sig    (if (cdr (assoc 'sig it)) (cdr (assoc 'sig it)) "")
          msC    (if (cdr (assoc 'ms-center it)) (cdr (assoc 'ms-center it)) '(0.0 0.0 0.0))
          vw     (float (if (cdr (assoc 'view-w it)) (cdr (assoc 'view-w it)) 0.0))
          vh     (float (if (cdr (assoc 'view-h it)) (cdr (assoc 'view-h it)) 0.0))
          mag    (if (= kind "DETAIL") (float (if (cdr (assoc 'mag it)) (cdr (assoc 'mag it)) 1.0)) 1.0)
          effSc  (* (float (if targetScale targetScale 0.1)) mag)
          pShift (if (cdr (assoc 'proj-shift it)) (cdr (assoc 'proj-shift it)) '(0.0 0.0 0.0))
          pTag   (if (cdr (assoc 'parent-code it)) (cdr (assoc 'parent-code it)) "")
          fr     (cdr (assoc (strcase code) frByCode))
          fHandle (if (and fr (util:live-vla-p (nth 0 fr))) (vla-get-Handle (nth 0 fr)) "")
          fMeta  (if fr (nth 1 fr) nil)
          bx     (cond
                   ((and fMeta (cdr (assoc 'basis-x fMeta))) (cdr (assoc 'basis-x fMeta)))
                   ((cdr (assoc 'basis-x it)) (cdr (assoc 'basis-x it)))
                   (T '(1.0 0.0 0.0)))
          by     (cond
                   ((and fMeta (cdr (assoc 'basis-y fMeta))) (cdr (assoc 'basis-y fMeta)))
                   ((cdr (assoc 'basis-y it)) (cdr (assoc 'basis-y it)))
                   (T '(0.0 1.0 0.0))))

    ;; Collect live Model Space generated entities, block definitions & R2L sync signature
    (setq ents       (if (fboundp 'ms2d:collect-entities-by-view-tag)
                       (ms2d:collect-entities-by-view-tag ownerHandle code nil)
                       nil)
          blkDefs    nil
          entHandles nil
          r2lSig     "")
    (foreach o ents
      (if (util:live-vla-p o)
        (progn
          (setq h (vl-catch-all-apply 'vla-get-Handle (list o)))
          (if (and (not (vl-catch-all-error-p h)) (= (type h) 'STR))
            (setq entHandles (cons h entHandles))
          )
          (if (= (vla-get-ObjectName o) "AcDbBlockReference")
            (progn
              (setq bNm (vl-catch-all-apply 'vla-get-Name (list o)))
              (if (and (not (vl-catch-all-error-p bNm)) (= (type bNm) 'STR)
                       (not (member bNm blkDefs)))
                (setq blkDefs (cons bNm blkDefs))
              )
              (if (and (= r2lSig "") (fboundp '_R2L:GetSyncSigXData))
                (progn
                  (setq s (_R2L:GetSyncSigXData o))
                  (if (and (= (type s) 'STR) (> (strlen s) 0))
                    (setq r2lSig s)
                  )
                )
              )
            )
          )
        )
      )
    )

    (setq out
      (cons
        (list
          (cons 'view-code      code)
          (cons 'kind           kind)
          (cons 'view-key       vKey)
          (cons 'view-title     vTitle)
          (cons 'gizmo-handle   gh)
          (cons 'frame-handle   fHandle)
          (cons 'sig            sig)
          (cons 'ms-center      (list (float (car msC)) (float (cadr msC)) 0.0))
          (cons 'view-w         vw)
          (cons 'view-h         vh)
          (cons 'proj-shift     pShift)
          (cons 'basis-x        bx)
          (cons 'basis-y        by)
          (cons 'scale          effSc)
          (cons 'parent-tag     pTag)
          (cons 'block-defs     (reverse blkDefs))
          (cons 'entity-handles (reverse entHandles))
          (cons 'r2l-sig        r2lSig)
        )
        out))
  )
  (reverse out)
)

;; Capture all Paper Space layouts owned by ownerHandle
(defun cache:capture-sheets-for-owner (doc ownerHandle /
                                       layouts layObj layName own is3d layBlk entObj
                                       vpHandles vpEnt vpId sSig paperId out)
  (setq out     nil
        paperId (if (fboundp 'a2d:cfg) (a2d:cfg 'paper-id) "ISO_A1_L"))
  (if (and doc (= (type doc) 'VLA-OBJECT) ownerHandle)
    (vl-catch-all-apply
      (function (lambda ()
        (setq layouts (vla-get-Layouts doc))
        (vlax-for layObj layouts
          (setq layName (vla-get-Name layObj))
          (if (/= (strcase layName) "MODEL")
            (progn
              (setq own (if (fboundp 'sheet:get-layout-owner) (sheet:get-layout-owner layObj) nil))
              (if (and own (= (strcase own) (strcase ownerHandle)))
                (progn
                  (setq is3d      (wcmatch (strcase layName) "*_3D")
                        layBlk    (vla-get-Block layObj)
                        vpHandles nil
                        sSig      (if (and is3d (fboundp 'sheet:get-layout-3d-sig))
                                    (sheet:get-layout-3d-sig layObj)
                                    ""))
                  (vlax-for entObj layBlk
                    (if (= (vla-get-ObjectName entObj) "AcDbViewport")
                      (progn
                        (setq vpEnt (vl-catch-all-apply 'vlax-vla-object->ename (list entObj))
                              vpId  (if (and vpEnt (not (vl-catch-all-error-p vpEnt)))
                                      (cdr (assoc 69 (entget vpEnt)))
                                      nil))
                        (if (and (numberp vpId) (> vpId 1))
                          (setq vpHandles (cons (vla-get-Handle entObj) vpHandles))
                        )
                      )
                    )
                  )
                  (setq out
                    (cons
                      (list
                        (cons 'layout-name      layName)
                        (cons 'sheet-kind       (if is3d "3D" "2D"))
                        (cons 'paper-id         (if paperId paperId "ISO_A1_L"))
                        (cons 'scale-str        (if (fboundp 'a2d:cfg) (vl-princ-to-string (a2d:cfg 'fixed-scale)) "AUTO"))
                        (cons 'sheet-sig        (if sSig sSig ""))
                        (cons 'viewport-handles (reverse vpHandles))
                      )
                      out))
                )
              )
            )
          )
        )
      )))
  )
  (reverse out)
)

;; Extract live origin transform & 3D bbox for an entity list (Master or Segregated Component)
(defun cache:extract-3d-state (ents / firstObj isIns oMeta insPt norm rot sx sy sz bb minP maxP anc)
  (setq firstObj (car ents)
        isIns    (and (util:live-vla-p firstObj) (= (vla-get-ObjectName firstObj) "AcDbBlockReference"))
        oMeta    (if (and (util:live-vla-p firstObj) (fboundp 'stage:read-3d-origin))
                   (stage:read-3d-origin firstObj)
                   nil)
        bb       (if (and ents (fboundp 'geom:group-bbox)) (geom:group-bbox ents) nil)
        minP     (if bb (car bb) '(0.0 0.0 0.0))
        maxP     (if bb (cadr bb) '(0.0 0.0 0.0))
        anc      (v* (v+ minP maxP) 0.5))
  (cond
    (oMeta
      (setq insPt (cdr (assoc 'ins-pt oMeta))
            norm  (cdr (assoc 'normal oMeta))
            rot   (float (cdr (assoc 'rot oMeta)))
            sx    (float (cdr (assoc 'sx oMeta)))
            sy    (float (cdr (assoc 'sy oMeta)))
            sz    (float (cdr (assoc 'sz oMeta))))
    )
    (isIns
      (setq insPt (util:variant-safearray->list (vl-catch-all-apply 'vla-get-InsertionPoint (list firstObj)))
            norm  (util:variant-safearray->list (vl-catch-all-apply 'vla-get-Normal (list firstObj)))
            rot   (vl-catch-all-apply 'vla-get-Rotation (list firstObj))
            sx    (vl-catch-all-apply 'vla-get-XScaleFactor (list firstObj))
            sy    (vl-catch-all-apply 'vla-get-YScaleFactor (list firstObj))
            sz    (vl-catch-all-apply 'vla-get-ZScaleFactor (list firstObj)))
      (if (null insPt) (setq insPt '(0.0 0.0 0.0)))
      (if (null norm)  (setq norm  '(0.0 0.0 1.0)))
      (if (not (numberp rot)) (setq rot 0.0))
      (if (not (numberp sx))  (setq sx 1.0))
      (if (not (numberp sy))  (setq sy 1.0))
      (if (not (numberp sz))  (setq sz 1.0))
    )
    (T
      (setq insPt anc norm '(0.0 0.0 1.0) rot 0.0 sx 1.0 sy 1.0 sz 1.0)
    )
  )
  (list
    (cons 'origin-pt     insPt)
    (cons 'origin-normal norm)
    (cons 'origin-rot    (float rot))
    (cons 'origin-scale  (list (float sx) (float sy) (float sz)))
    (cons 'anchor-3d     anc)
    (cons 'bbox-min      minP)
    (cons 'bbox-max      maxP)
  )
)

;; Sync Master Assembly record into A2D_MASTER_SCHEMA (called on A2S, A2DIS, A2B, A2BR, A2S-SET-ORIGIN)
(defun cache:sync-assembly-record (doc ownerHandle rawName membersCsv baseName sig3d asmSig
                                   liveViews liveSecs liveDets targetScale new2dZone /
                                   prev ents st3d stepInfo stageBB cfgRec r2lRec compRec
                                   viewsRec sheetsRec patch)
  (if (and (= (type ownerHandle) 'STR) (> (strlen ownerHandle) 0))
    (progn
      (setq prev     (cache:read-assembly ownerHandle)
            ents     (if (fboundp 'stage:resolve-assembly-ents)
                       (stage:resolve-assembly-ents ownerHandle membersCsv)
                       nil)
            st3d     (cache:extract-3d-state ents)
            stepInfo (if (fboundp 'stage:read-step-link) (stage:read-step-link ownerHandle) nil)
            stageBB  (if (and ents (fboundp 'stage:get-stage-bbox))
                       (stage:get-stage-bbox ownerHandle
                         (cdr (assoc 'bbox-min st3d)) (cdr (assoc 'bbox-max st3d)))
                       (list (cdr (assoc 'bbox-min st3d)) (cdr (assoc 'bbox-max st3d))))
            cfgRec   (if (fboundp 'a2d:cfg-find-owner-mtext) (a2d:cfg-find-owner-mtext ownerHandle) nil)
            r2lRec   (if (fboundp 'a2d:r2l-find-owner-mtext) (a2d:r2l-find-owner-mtext ownerHandle) nil)
            compRec  (if (fboundp 'dism:find-comp-card)      (dism:find-comp-card ownerHandle)      nil)
            viewsRec (if (or liveViews liveSecs liveDets)
                       (cache:capture-views-for-owner ownerHandle liveViews liveSecs liveDets targetScale)
                       (if prev (cache:alist-get prev 'views nil) nil))
            sheetsRec (if doc
                        (cache:capture-sheets-for-owner doc ownerHandle)
                        (if prev (cache:alist-get prev 'sheets nil) nil)))
      (setq patch
        (list
          (cons 'raw-name         (if rawName rawName (cache:alist-get prev 'raw-name "")))
          (cons 'base-name        (if baseName baseName (cache:alist-get prev 'base-name "")))
          (cons 'members-csv      (if membersCsv membersCsv (cache:alist-get prev 'members-csv "")))
          (cons 'step-path        (if stepInfo (cdr (assoc 'path stepInfo))      (cache:alist-get prev 'step-path "")))
          (cons 'step-rev         (if stepInfo (cdr (assoc 'rev-stamp stepInfo)) (cache:alist-get prev 'step-rev "")))
          (cons 'step-synced      (if stepInfo (cdr (assoc 'synced stepInfo))    (cache:alist-get prev 'step-synced "")))
          (cons 'origin-pt        (cdr (assoc 'origin-pt st3d)))
          (cons 'origin-normal    (cdr (assoc 'origin-normal st3d)))
          (cons 'origin-rot       (cdr (assoc 'origin-rot st3d)))
          (cons 'origin-scale     (cdr (assoc 'origin-scale st3d)))
          (cons 'anchor-3d        (cdr (assoc 'anchor-3d st3d)))
          (cons 'bbox-min         (cdr (assoc 'bbox-min st3d)))
          (cons 'bbox-max         (cdr (assoc 'bbox-max st3d)))
          (cons 'zone-3d-min      (car stageBB))
          (cons 'zone-3d-max      (cadr stageBB))
          (cons 'zone-2d-box      (if new2dZone new2dZone (cache:alist-get prev 'zone-2d-box nil)))
          (cons 'sig-3d           (if sig3d sig3d (cache:alist-get prev 'sig-3d "")))
          (cons 'asm-sig          (if asmSig asmSig (cache:alist-get prev 'asm-sig "")))
          (cons 'cfg-handle       (if cfgRec  (cdr (assoc 'handle cfgRec))  (cache:alist-get prev 'cfg-handle "")))
          (cons 'r2l-handle       (if r2lRec  (cdr (assoc 'handle r2lRec))  (cache:alist-get prev 'r2l-handle "")))
          (cons 'comp-card-handle (if compRec (cdr (assoc 'handle compRec)) (cache:alist-get prev 'comp-card-handle "")))
          (cons 'views            viewsRec)
          (cons 'sheets           sheetsRec)
        )
      )
      (cache:write-assembly ownerHandle (cache:alist-merge prev patch))
    )
    nil
  )
)

;; Sync a Segregated Component's built 2D views, zones & sheets into A2D_MASTER_SCHEMA
(defun cache:sync-component-build (doc masterOwner compId compOwner contentHash
                                   liveViews liveSecs liveDets targetScale new2dZone /
                                   prev en obj st3d stageBB viewsRec sheetsRec patch)
  (if (and (= (type masterOwner) 'STR) (= (type compId) 'STR))
    (progn
      (setq prev      (cache:read-component masterOwner compId)
            en        (if (and (= (type compOwner) 'STR) (/= compOwner "")) (handent compOwner) nil)
            obj       (if en (vl-catch-all-apply 'vlax-ename->vla-object (list en)) nil)
            st3d      (if (util:live-vla-p obj) (cache:extract-3d-state (list obj)) nil)
            stageBB   (if (and st3d (fboundp 'stage:get-stage-bbox))
                        (stage:get-stage-bbox compOwner
                          (cdr (assoc 'bbox-min st3d)) (cdr (assoc 'bbox-max st3d)))
                        nil)
            viewsRec  (cache:capture-views-for-owner compOwner liveViews liveSecs liveDets targetScale)
            sheetsRec (if doc (cache:capture-sheets-for-owner doc compOwner) nil)
            patch     (list
                        (cons 'comp-owner   compOwner)
                        (cons 'content-hash (if contentHash contentHash (cache:alist-get prev 'content-hash "")))
                        (cons 'zone-2d-box  (if new2dZone new2dZone (cache:alist-get prev 'zone-2d-box nil)))
                        (cons 'views        viewsRec)
                        (cons 'sheets       sheetsRec)))
      (if st3d
        (setq patch
          (append patch
            (list
              (cons 'seg-origin-pt (cdr (assoc 'origin-pt st3d)))
              (cons 'seg-normal    (cdr (assoc 'origin-normal st3d)))
              (cons 'seg-rot       (cdr (assoc 'origin-rot st3d)))
              (cons 'seg-scale     (cdr (assoc 'origin-scale st3d)))
              (cons 'seg-anchor-3d (cdr (assoc 'anchor-3d st3d)))
              (cons 'seg-bbox-min  (cdr (assoc 'bbox-min st3d)))
              (cons 'seg-bbox-max  (cdr (assoc 'bbox-max st3d)))
              (cons 'zone-3d-min   (if stageBB (car stageBB)  (cdr (assoc 'bbox-min st3d))))
              (cons 'zone-3d-max   (if stageBB (cadr stageBB) (cdr (assoc 'bbox-max st3d))))
            )
          )
        )
      )
      (cache:write-component masterOwner compId (cache:alist-merge prev patch))
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 5: SELF-HEALING CACHE RECONCILIATION (PRESERVE EVERYTHING GENERATED)
;;; ----------------------------------------------------------------------------

;; Reconstruct any accidentally deleted A2D-VPFRAME polylines from A2D_MASTER_SCHEMA
;; whenever their 2D view geometry entities are still alive in Model Space!
;; Also re-stamps missing A2D_STAGE_ORIGIN on surviving 3D entities from cached coords.
;; Returns count of healed items.
(defun cache:heal-owner-cache (doc mspace ownerHandle cacheRec /
                               healed cachedViews existingFrames existCodes fr vc
                               vCode vKind vKey vTitle gh sig msC vw vh pShift bx by sc pTag
                               entHandles liveGeom h en obj origPt origNorm origRot origSc anc3d
                               srcEn srcObj origMeta)
  (setq healed 0)
  (if (and doc mspace ownerHandle (listp cacheRec))
    (progn
      ;; 1. Re-stamp missing A2D_STAGE_ORIGIN on 3D source entity if stripped
      (if (and (not (wcmatch ownerHandle "GRP_*"))
               (setq srcEn (handent ownerHandle))
               (setq srcObj (vl-catch-all-apply 'vlax-ename->vla-object (list srcEn)))
               (util:live-vla-p srcObj)
               (fboundp 'stage:read-3d-origin)
               (null (stage:read-3d-origin srcObj)))
        (progn
          (setq origPt   (or (cache:alist-get cacheRec 'origin-pt nil) (cache:alist-get cacheRec 'seg-origin-pt nil))
                anc3d    (or (cache:alist-get cacheRec 'anchor-3d nil) (cache:alist-get cacheRec 'seg-anchor-3d nil)))
          (if origPt
            (progn
              (stage:write-3d-origin srcObj ownerHandle (if anc3d anc3d origPt))
              (setq healed (1+ healed))
            )
          )
        )
      )

      ;; 2. Reconstruct missing A2D-VPFRAMEs when view geometry still lives in Model Space
      (setq cachedViews    (cache:alist-get cacheRec 'views nil)
            existingFrames (if (fboundp 'a2d:collect-view-frames) (a2d:collect-view-frames ownerHandle) nil)
            existCodes     (mapcar (function (lambda (f) (strcase (vl-princ-to-string (cdr (assoc 'view-id (nth 1 f)))))))
                                   existingFrames))
      (foreach vc cachedViews
        (setq vCode (cache:alist-get vc 'view-code ""))
        (if (and (/= vCode "") (not (member (strcase vCode) existCodes)))
          (progn
            ;; Check if the generated geometry entities still exist in Model Space
            (setq liveGeom (if (fboundp 'ms2d:collect-entities-by-view-tag)
                             (ms2d:collect-entities-by-view-tag ownerHandle vCode T)
                             nil))
            (if (null liveGeom)
              ;; Also check saved entity-handles in case A2D_VIEW_TAG was cleared on surviving blocks
              (foreach h (cache:alist-get vc 'entity-handles nil)
                (if (and (= (type h) 'STR) (setq en (handent h))
                         (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
                         (util:live-vla-p obj))
                  (progn
                    (if (fboundp 'a2d:set-ent-view-tag)
                      (a2d:set-ent-view-tag obj ownerHandle vCode)
                    )
                    (setq liveGeom (cons obj liveGeom))
                  )
                )
              )
            )
            (if (and liveGeom (fboundp 'a2d:create-view-frame-ext))
              (progn
                (setq vKey   (cache:alist-get vc 'view-key "FRONT")
                      vTitle (cache:alist-get vc 'view-title "VIEW")
                      gh     (cache:alist-get vc 'gizmo-handle "")
                      sig    (cache:alist-get vc 'sig "")
                      msC    (cache:alist-get vc 'ms-center '(0.0 0.0 0.0))
                      vw     (float (cache:alist-get vc 'view-w 100.0))
                      vh     (float (cache:alist-get vc 'view-h 100.0))
                      pShift (cache:alist-get vc 'proj-shift '(0.0 0.0 0.0))
                      bx     (cache:alist-get vc 'basis-x '(1.0 0.0 0.0))
                      by     (cache:alist-get vc 'basis-y '(0.0 1.0 0.0))
                      sc     (float (cache:alist-get vc 'scale 0.1))
                      pTag   (cache:alist-get vc 'parent-tag "")
                      anc3d  (or (cache:alist-get cacheRec 'anchor-3d nil)
                                 (cache:alist-get cacheRec 'seg-anchor-3d '(0.0 0.0 0.0))))
                (a2d:create-view-frame-ext mspace ownerHandle vCode vKey sc anc3d msC vw vh bx by
                  (list (cons 'sig sig)
                        (cons 'gizmo-handle gh)
                        (cons 'view-title vTitle)
                        (cons 'parent-tag pTag)
                        (cons 'proj-shift pShift)))
                (setq healed (1+ healed))
              )
            )
          )
        )
      )
    )
  )
  healed
)

;; Heal all cached assemblies & segregated components in the active drawing
(defun cache:heal-all (doc mspace / total asms asm mOwn comps c cOwn)
  (setq total 0
        asms  (cache:list-assemblies))
  (foreach asm asms
    (setq mOwn  (cache:alist-get asm 'owner-handle "")
          total (+ total (cache:heal-owner-cache doc mspace mOwn asm))
          comps (cache:list-components mOwn))
    (foreach c comps
      (setq cOwn (cache:alist-get c 'comp-owner ""))
      (if (/= cOwn "")
        (setq total (+ total (cache:heal-owner-cache doc mspace cOwn c)))
      )
    )
  )
  total
)

;;; ----------------------------------------------------------------------------
;;; SECTION 6: PURE-LISP JSON SERIALIZER & FILE EXPORTER
;;; ----------------------------------------------------------------------------

(defun cache:escape-json-str (s / i len ch out)
  (setq i 1 len (strlen s) out "\"")
  (while (<= i len)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\")     (setq out (strcat out "\\\\")))
      ((= ch "\"")     (setq out (strcat out "\\\"")))
      ((= ch (chr 10)) (setq out (strcat out "\\n")))
      ((= ch (chr 13)) (setq out (strcat out "\\r")))
      ((= ch (chr 9))  (setq out (strcat out "\\t")))
      (T               (setq out (strcat out ch)))
    )
    (setq i (1+ i))
  )
  (strcat out "\"")
)

(defun cache:indent-str (n / out i)
  (setq out "" i 0)
  (while (< i n) (setq out (strcat out "  ") i (1+ i)))
  out
)

;; Detect whether a proper list is a symbol-keyed alist ((sym . val) ...)
(defun cache:alist-p (lst)
  (and (vl-consp lst)
       (cache:proper-list-p lst)
       (vl-every (function (lambda (el) (and (vl-consp el) (= (type (car el)) 'SYM)))) lst))
)

;; Pretty-print any Master Cache LISP structure as valid JSON
(defun cache:to-json (val indent / tp ind indIn parts pair el kStr)
  (setq tp (type val))
  (cond
    ((null val) "null")
    ((eq val T) "true")
    ((= tp 'INT)  (itoa val))
    ((= tp 'REAL) (cache:fmt-real val))
    ((= tp 'STR)  (cache:escape-json-str val))
    ((= tp 'SYM)  (cache:escape-json-str (strcase (vl-symbol-name val) T)))
    ((= tp 'LIST)
      (if (cache:alist-p val)
        (progn
          (setq ind   (cache:indent-str indent)
                indIn (cache:indent-str (1+ indent))
                parts nil)
          (foreach pair val
            (setq kStr  (strcase (vl-symbol-name (car pair)) T)
                  parts (cons (strcat indIn (cache:escape-json-str kStr) ": "
                                      (cache:to-json (cdr pair) (1+ indent)))
                              parts))
          )
          (strcat "{\n" (cache:join-str ",\n" (reverse parts)) "\n" ind "}")
        )
        (if (cache:proper-list-p val)
          (if (vl-every (function (lambda (x) (or (numberp x) (= (type x) 'STR) (null x) (eq x T)))) val)
            ;; Compact single-line array for coordinates, bboxes, handle lists
            (strcat "[" (cache:join-str ", " (mapcar (function (lambda (x) (cache:to-json x 0))) val)) "]")
            (progn
              (setq ind   (cache:indent-str indent)
                    indIn (cache:indent-str (1+ indent))
                    parts nil)
              (foreach el val
                (setq parts (cons (strcat indIn (cache:to-json el (1+ indent))) parts))
              )
              (strcat "[\n" (cache:join-str ",\n" (reverse parts)) "\n" ind "]")
            )
          )
          ;; Dotted pair fallback
          (strcat "[" (cache:to-json (car val) indent) ", " (cache:to-json (cdr val) indent) "]")
        )
      )
    )
    (T (cache:escape-json-str (vl-princ-to-string val)))
  )
)

(defun cache:join-str (sep lst / out item firstP)
  (setq out "" firstP T)
  (foreach item lst
    (if firstP
      (setq out item firstP nil)
      (setq out (strcat out sep item))
    )
  )
  out
)

;; Assemble full hierarchical Master Cache snapshot object (Assemblies + embedded Components)
(defun cache:build-full-snapshot ( / asms fullAsms asm mOwn comps)
  (setq asms     (cache:list-assemblies)
        fullAsms nil)
  (foreach asm asms
    (setq mOwn     (cache:alist-get asm 'owner-handle "")
          comps    (cache:list-components mOwn)
          fullAsms (cons (cache:alist-set asm 'components comps) fullAsms))
  )
  (list
    (cons 'schema-version *A2D-MASTER-CACHE-VERSION*)
    (cons 'drawing        (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
    (cons 'exported-at    (cache:timestamp))
    (cons 'assembly-count (length fullAsms))
    (cons 'assemblies     (reverse fullAsms))
  )
)

;; Export Master Cache Schema to a pretty JSON file. Returns path on success, nil on failure.
(defun cache:export-json (filePathOrNil / targetPath stem snap jsonStr fp)
  (setq targetPath filePathOrNil)
  (if (or (null targetPath) (= targetPath ""))
    (progn
      (setq stem       (vl-filename-base (getvar "DWGNAME"))
            targetPath (strcat (getvar "DWGPREFIX")
                               (if (and stem (/= stem "")) stem "Drawing")
                               "_a2d_master_cache.json"))
    )
  )
  (setq snap    (cache:build-full-snapshot)
        jsonStr (cache:to-json snap 0)
        fp      (open targetPath "w"))
  (if fp
    (progn
      (write-line jsonStr fp)
      (close fp)
      targetPath
    )
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; SECTION 7: INTERACTIVE AUDIT & EXPORT COMMANDS (A2D-CACHE-INFO / A2INFO)
;;; ----------------------------------------------------------------------------

(defun cache:fmt-pt-short (pt)
  (if (and (listp pt) (>= (length pt) 3))
    (strcat "(" (rtos (float (car pt)) 2 1) ", "
                (rtos (float (cadr pt)) 2 1) ", "
                (rtos (float (caddr pt)) 2 1) ")")
    "(-)"
  )
)

(defun cache:fmt-bbox-dims (minP maxP)
  (if (and (listp minP) (listp maxP) (>= (length minP) 3) (>= (length maxP) 3))
    (strcat (rtos (abs (- (float (car maxP))   (float (car minP))))   2 0) "x"
            (rtos (abs (- (float (cadr maxP))  (float (cadr minP))))  2 0) "x"
            (rtos (abs (- (float (caddr maxP)) (float (caddr minP)))) 2 0) "mm")
    "-"
  )
)

(defun cache:print-report ( / asms asm mOwn rName dMode pMaster views sheets comps
                              c cid bName qty st ori gMode cOwn cHash cViews cSheets liveP)
  (setq asms (cache:list-assemblies))
  (princ (strcat "\n========================================================================"
                 "\n  AUTO2DPROJECTOR MASTER DRAWING CACHE SCHEMA (" *A2D-MASTER-CACHE-VERSION* ")"
                 "\n  DWG NOD Key: " *A2D-MASTER-NOD-KEY* "  |  Assemblies: " (itoa (length asms))
                 "\n========================================================================"))
  (if (null asms)
    (princ "\n  (Empty — run A2S / A2DIS / A2B to populate the Master Drawing Cache.)\n")
    (foreach asm asms
      (setq mOwn    (cache:alist-get asm 'owner-handle "")
            rName   (cache:alist-get asm 'raw-name "")
            dMode   (cache:alist-get asm 'dismantle-mode "NONE")
            pMaster (cache:alist-get asm 'project-master T)
            views   (cache:alist-get asm 'views nil)
            sheets  (cache:alist-get asm 'sheets nil)
            comps   (cache:list-components mOwn))
      (princ (strcat "\n\n  [MASTER] " rName "  (Handle: " mOwn " | Dismantle: " dMode
                     " | ProjectMaster: " (if pMaster "T" "nil") ")"
                     "\n    Origin3D : " (cache:fmt-pt-short (cache:alist-get asm 'origin-pt nil))
                     "  |  BBox3D: " (cache:fmt-bbox-dims (cache:alist-get asm 'bbox-min nil)
                                                          (cache:alist-get asm 'bbox-max nil))
                     "\n    2D Views : " (itoa (length views))
                     "  |  Sheets: " (itoa (length sheets))
                     "  |  Dismantled Components: " (itoa (length comps))
                     "  |  Updated: " (cache:alist-get asm 'updated-at "")))
      (if comps
        (progn
          (princ "\n    --------------------------------------------------------------------")
          (foreach c comps
            (setq cid     (cache:alist-get c 'comp-id "")
                  bName   (cache:alist-get c 'block-name "")
                  qty     (cache:alist-get c 'qty 1)
                  st      (cache:alist-get c 'status "ACTIVE")
                  ori     (cache:alist-get c 'orient-mode "LOCAL")
                  gMode   (cache:alist-get c 'gizmo-mode "CARD")
                  cOwn    (cache:alist-get c 'comp-owner "")
                  cHash   (cache:alist-get c 'content-hash "")
                  cViews  (cache:alist-get c 'views nil)
                  cSheets (cache:alist-get c 'sheets nil)
                  liveP   (and (/= cOwn "") (not (null (handent cOwn)))))
            (princ (strcat "\n    [" cid "] " bName " (x" (itoa qty) ")"
                           " | " st (if liveP "" " [UNLINKED]")
                           " | " ori "/" gMode
                           " | SegCoord: " (cache:fmt-pt-short (cache:alist-get c 'seg-origin-pt nil))
                           " | BBox: " (cache:fmt-bbox-dims (cache:alist-get c 'seg-bbox-min nil)
                                                            (cache:alist-get c 'seg-bbox-max nil))
                           "\n          Assembled Insts: " (itoa (length (cache:alist-get c 'assembled-instances nil)))
                           " | Hash: " (if (> (strlen cHash) 8) (substr cHash 1 8) cHash)
                           " | Views: " (itoa (length cViews))
                           " | Sheets: " (itoa (length cSheets))))
          )
        )
      )
    )
  )
  (princ "\n========================================================================\n")
)

(defun c:A2D-CACHE-INFO ( / *error* doc mspace kw outPath healed kwClr)
  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        mspace (vla-get-ModelSpace doc))
  (defun *error* (msg)
    (if (fboundp 'a2d:undo-reset) (a2d:undo-reset doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\n[A2D-CACHE-INFO Error]: " msg))
    )
    (princ)
  )
  (cache:print-report)
  (initget "ExportJSON Heal Clear Done")
  (setq kw (getkword "\n[A2D-CACHE-INFO] Action [ExportJSON/Heal/Clear/Done] <Done>: "))
  (cond
    ((= kw "ExportJSON")
      (setq outPath (getfiled "Export A2D Master Cache Schema (JSON)"
                      (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_a2d_master_cache.json")
                      "json" 1))
      (if outPath
        (if (cache:export-json outPath)
          (princ (strcat "\n[A2D-CACHE-INFO OK] Exported Master Cache JSON to: " outPath))
          (princ (strcat "\n[A2D-CACHE-INFO ERR] Could not write file: " outPath))
        )
      )
    )
    ((= kw "Heal")
      (if (fboundp 'a2d:undo-start) (a2d:undo-start doc))
      (setq healed (cache:heal-all doc mspace))
      (if (fboundp 'a2d:undo-end) (a2d:undo-end doc))
      (princ (strcat "\n[A2D-CACHE-INFO OK] Self-heal restored " (itoa healed) " missing cache frame(s)/origin(s)."))
    )
    ((= kw "Clear")
      (initget "Yes No")
      (setq kwClr (getkword "\n[A2D-CACHE-INFO] Clear A2D_MASTER_SCHEMA dictionary from this drawing? [Yes/No] <No>: "))
      (if (= kwClr "Yes")
        (progn
          (if (fboundp 'a2d:undo-start) (a2d:undo-start doc))
          (cache:clear-all)
          (if (fboundp 'a2d:undo-end) (a2d:undo-end doc))
          (princ "\n[A2D-CACHE-INFO OK] Cleared A2D_MASTER_SCHEMA dictionary.")
        )
      )
    )
  )
  (princ)
)
(defun c:A2INFO () (c:A2D-CACHE-INFO))

(defun c:A2D-CACHE-EXPORT ( / outPath)
  (setq outPath (getfiled "Export A2D Master Cache Schema (JSON)"
                  (strcat (getvar "DWGPREFIX") (vl-filename-base (getvar "DWGNAME")) "_a2d_master_cache.json")
                  "json" 1))
  (if outPath
    (if (cache:export-json outPath)
      (princ (strcat "\n[A2D-CACHE-EXPORT OK] Master Cache Schema exported to: " outPath))
      (princ (strcat "\n[A2D-CACHE-EXPORT ERR] Failed to write: " outPath))
    )
    (princ "\n[A2D-CACHE-EXPORT] Cancelled.")
  )
  (princ)
)
(defun c:A2CACHE-JSON () (c:A2D-CACHE-EXPORT))

(princ)
