;;; ==========================================================================
;;; Help_Strings.lsp - Shared String Manipulation Utilities
;;; Layer   : Helpers (Level 1)
;;; Exports : CadSetup:JoinStrings, CadSetup:SplitString, CadSetup:TrimString
;;; Requires: Core\00_Init.lsp
;;; ==========================================================================

(vl-load-com)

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

;; CadSetup:SplitString - Splits str by delimiter delim into a list of strings
(defun CadSetup:SplitString (str delim / pos res dlen)
  (if (and (= (type str) 'STR) (= (type delim) 'STR) (> (strlen delim) 0))
    (progn
      (setq dlen (strlen delim)
            res  nil)
      (while (setq pos (vl-string-search delim str))
        (setq res (cons (substr str 1 pos) res)
              str (substr str (+ pos dlen 1)))
      )
      (reverse (cons str res))
    )
    (if (= (type str) 'STR) (list str) nil)
  )
)

;; CadSetup:TrimString - Trims leading and trailing whitespace (space, tab, CR, LF)
(defun CadSetup:TrimString (str)
  (if (= (type str) 'STR)
    (vl-string-trim " \t\r\n" str)
    ""
  )
)

(if *CadSetup-Debug*
  (princ "\n[Helpers/Help_Strings.lsp] String utilities loaded.")
)
(princ)
