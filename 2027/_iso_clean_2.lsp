;; --- TOOL METADATA ---
(setq *tool-commands* '("icp1" "icw" "icp2" "icb"))

(vl-load-com)

;; ============================================================================
;; functions/ helpers to reverse order for: 
;; each pipe's id tag, and tag in cut leng table, weld #,
;; merge the duplicated item in BOM and update the bubble numbers in BOM and drawing area

(defun revtags:letter-p (code)
  (or (and (>= code 65) (<= code 90))   ; A-Z
      (and (>= code 97) (<= code 122))  ; a-z
  )
)

(defun revtags:digit-p (code)
  (and (>= code 48) (<= code 57))       ; 0-9
)

(defun revtags:word-char-p (ch / code)
  (if (and ch (> (strlen ch) 0))
    (progn
      (setq code (ascii ch))
      (or (revtags:letter-p code)
          (revtags:digit-p code)
          (= code 95)                   ; underscore _
      )
    )
    nil
  )
)

;; Shared undo-mark and error wrapper for all commands.
(defun revtags:with-undo (fn / *error* doc)
  (defun *error* (msg)
    (if doc (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*EXIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vla-StartUndoMark doc)
  (apply fn '())
  (vla-EndUndoMark doc)
  (princ)
)

;; Group items into horizontal rows using row-tol (0.5 units),
;; sorting rows top-to-bottom (Y descending) and items inside each row left-to-right (X ascending).
(defun revtags:sort-by-pos (items / row-tol by-y rows cur-row cur-y item y out)
  (setq row-tol 0.5
        by-y    (vl-sort items
                  '(lambda (e1 e2)
                     (> (cadr (cadr e1)) (cadr (cadr e2)))
                   )
                )
        rows    '()
        cur-row '()
        cur-y   nil
  )
  (foreach item by-y
    (setq y (cadr (cadr item)))
    (cond
      ((null cur-y)
       (setq cur-row (list item)
             cur-y   y
       )
      )
      ((<= (abs (- cur-y y)) row-tol)
       (setq cur-row (cons item cur-row))
      )
      (T
       (setq rows    (cons cur-row rows)
             cur-row (list item)
             cur-y   y
       )
      )
    )
  )
  (if cur-row
    (setq rows (cons cur-row rows))
  )
  (setq out '())
  (foreach r (reverse rows)
    (setq out
      (append out
        (vl-sort r
          '(lambda (e1 e2)
             (< (car (cadr e1)) (car (cadr e2)))
           )
        )
      )
    )
  )
  out
)

;; Prompt for a single ASCII prefix letter; remembers last valid choice in *revtags:prefix*.
(defun revtags:get-prefix ( / default raw )
  (setq default (if (and *revtags:prefix*
                         (= (strlen *revtags:prefix*) 1)
                         (revtags:letter-p (ascii *revtags:prefix*)))
                  (strcase *revtags:prefix*)
                  "W"
                )
  )
  (while (not (setq raw
                (progn
                  (setq raw (getstring (strcat "\nPrefix letter for <prefix><number>, W for weld. <" default ">: ")))
                  (cond
                    ((= raw "")
                     default
                    )
                    ((and (= (strlen raw) 1)
                          (revtags:letter-p (ascii raw)))
                     (strcase raw)
                    )
                    (T
                     (princ "\nPlease enter a single letter (A-Z or a-z).")
                     nil
                    )
                  )
                )
              )
         )
  )
  (setq *revtags:prefix* raw)
)
;; Match "<" + optional whitespace / MTEXT codes + single ASCII letter + optional whitespace / "}" + ">".
;; Returns (letter-pos 1 'ANGLE letter-char next-index) or nil.
(defun revtags:match-angle (str i len / j letter-pos letter-ch)
  (if (and (<= i len) (= (substr str i 1) "<"))
    (progn
      (setq j (1+ i))
      (while (and (<= j len)
                  (member (substr str j 1) '(" " "\t" "{" "\\")))
        (if (= (substr str j 1) "\\")
          (progn
            (setq j (1+ j))
            (while (and (<= j len) (/= (substr str j 1) ";"))
              (setq j (1+ j))
            )
            (if (<= j len) (setq j (1+ j)))
          )
          (setq j (1+ j))
        )
      )
      (if (and (<= j len)
               (revtags:letter-p (ascii (substr str j 1))))
        (progn
          (setq letter-pos j
                letter-ch  (substr str j 1)
                j          (1+ j)
          )
          (while (and (<= j len)
                      (member (substr str j 1) '(" " "\t" "}")))
            (setq j (1+ j))
          )
          (if (and (<= j len) (= (substr str j 1) ">"))
            (list letter-pos 1 'ANGLE letter-ch (1+ j))
            nil
          )
        )
        nil
      )
    )
    nil
  )
)

;; Scan str for "<letter>" and standalone "<prefix><digits>" (case-insensitive prefix).
(defun revtags:find-tokens (str do-angle prefix / up-prefix len i res ang prev-ch j after-ch digits)
  (setq up-prefix (if prefix (strcase prefix) nil)
        len       (strlen str)
        i         1
        res       '()
  )
  (while (<= i len)
    (cond
      ;; Pattern 1: <letter>
      ((and do-angle
            (setq ang (revtags:match-angle str i len)))
       (setq res (cons (list (nth 0 ang) (nth 1 ang) (nth 2 ang) (nth 3 ang)) res)
             i   (nth 4 ang)
       )
      )

      ;; Pattern 2: <prefix> (upper or lower) followed by 1+ digits (standalone token)
      ((and up-prefix
            (= (strcase (substr str i 1)) up-prefix)
            (<= (1+ i) len)
            (revtags:digit-p (ascii (substr str (1+ i) 1)))
            (progn
              (setq prev-ch (if (> i 1) (substr str (1- i) 1) ""))
              (not (revtags:word-char-p prev-ch))
            )
       )
       (setq j (1+ i))
       (while (and (<= j len) (revtags:digit-p (ascii (substr str j 1))))
         (setq j (1+ j))
       )
       (setq after-ch (if (<= j len) (substr str j 1) ""))
       (if (not (revtags:word-char-p after-ch))
         (progn
           (setq digits (substr str (1+ i) (- j (1+ i)))
                 res    (cons (list (1+ i) (strlen digits) 'PNUM digits) res)
                 i      j
           )
         )
         (setq i (1+ i))
       )
      )

      (T
       (setq i (1+ i))
      )
    )
  )
  (reverse res)
)

;; Build alphabetical mirror map for unique angle letters ("A"<->"E", "B"<->"D", "C"<->"C").
(defun revtags:build-angle-map (letters / uniq sorted-lets)
  (setq uniq '())
  (foreach ch letters
    (if (not (member ch uniq))
      (setq uniq (cons ch uniq))
    )
  )
  (setq sorted-lets
    (vl-sort uniq
      '(lambda (a b)
         (if (= (strcase a) (strcase b))
           (< a b)
           (< (strcase a) (strcase b))
         )
       )
    )
  )
  (mapcar 'cons sorted-lets (reverse sorted-lets))
)

;; Build numeric mirror map for unique digit strings ("1"<->"15", "2"<->"14", ...).
(defun revtags:build-pnum-map (digit-strs / uniq nums)
  (setq uniq '())
  (foreach d digit-strs
    (if (not (member d uniq))
      (setq uniq (cons d uniq))
    )
  )
  (setq nums
    (vl-sort uniq
      '(lambda (a b)
         (if (= (atoi a) (atoi b))
           (< a b)
           (< (atoi a) (atoi b))
         )
       )
    )
  )
  (mapcar 'cons nums (reverse nums))
)

;; Rebuild str using ordered replacement values (handles length changes like 1 -> 15).
(defun revtags:replace-tokens (str tokens new-vals / out cursor idx tok pos rlen val)
  (setq out    ""
        cursor 1
        idx    0
  )
  (while (< idx (length tokens))
    (setq tok    (nth idx tokens)
          pos    (car tok)
          rlen   (cadr tok)
          val    (nth idx new-vals)
          out    (strcat out (substr str cursor (- pos cursor)) val)
          cursor (+ pos rlen)
          idx    (1+ idx)
    )
  )
  (strcat out (substr str cursor))
)

;; Shared runner used by REVANGLE, REVPREFIX, and REVTAGS.
(defun revtags:run (do-angle prefix)
  (revtags:with-undo
    '(lambda ( / ss i ent obj typ pt tokens entries sorted
                 angles pnums angle-map pnum-map item tok kind new-vals new-str mapped )
       (princ "\nSelect pipe id tag or TEXT, MTEXT, MULTILEADER, attributed blocks: ")
       (if (setq ss (ssget '((-4 . "<OR")
                               (0 . "TEXT,MTEXT,MULTILEADER")
                               (-4 . "<AND") (0 . "INSERT") (66 . 1) (-4 . "AND>")
                             (-4 . "OR>"))))
         (progn
           (setq i 0 entries '())
           (while (< i (sslength ss))
             (setq ent (ssname ss i)
                   obj (vlax-ename->vla-object ent)
                   typ (vla-get-ObjectName obj)
             )
             (cond
               ((or (= typ "AcDbText")
                    (= typ "AcDbMText")
                    (= typ "AcDbMLeader"))
                (setq tokens (revtags:find-tokens (vla-get-TextString obj) do-angle prefix))
                (if tokens
                  (setq pt      (if (= typ "AcDbMLeader")
                                  '(0.0 0.0 0.0)
                                  (vlax-get obj 'InsertionPoint)
                                )
                        entries (cons (list obj pt tokens) entries)
                  )
                )
               )
               ((= typ "AcDbBlockReference")
                (foreach att (vlax-invoke obj 'GetAttributes)
                  (setq tokens (revtags:find-tokens (vla-get-TextString att) do-angle prefix))
                  (if tokens
                    (setq pt      (vlax-get att 'InsertionPoint)
                          entries (cons (list att pt tokens) entries)
                    )
                  )
                )
               )
             )
             (setq i (1+ i))
           )

           (if entries
             (progn
               (setq sorted (revtags:sort-by-pos entries)
                     angles '()
                     pnums  '()
               )
               (foreach item sorted
                 (foreach tok (caddr item)
                   (setq kind (caddr tok))
                   (cond
                     ((eq kind 'ANGLE) (setq angles (cons (cadddr tok) angles)))
                     ((eq kind 'PNUM)  (setq pnums  (cons (cadddr tok) pnums)))
                   )
                 )
               )
               (setq angle-map (if angles (revtags:build-angle-map angles) nil)
                     pnum-map  (if pnums  (revtags:build-pnum-map pnums)   nil)
               )

               (foreach item sorted
                 (setq obj      (car item)
                       tokens   (caddr item)
                       new-vals '()
                 )
                 (foreach tok tokens
                   (setq kind (caddr tok))
                   (cond
                     ((eq kind 'ANGLE)
                      (setq mapped   (cdr (assoc (cadddr tok) angle-map))
                            new-vals (cons (if mapped mapped (cadddr tok)) new-vals)
                      )
                     )
                     ((eq kind 'PNUM)
                      (setq mapped   (cdr (assoc (cadddr tok) pnum-map))
                            new-vals (cons (if mapped mapped (cadddr tok)) new-vals)
                      )
                     )
                   )
                 )
                 (setq new-str (revtags:replace-tokens
                                 (vla-get-TextString obj)
                                 tokens
                                 (reverse new-vals)
                               )
                 )
                 (vla-put-TextString obj new-str)
                 (vla-Update obj)
               )

               (cond
                 ((and do-angle prefix)
                  (princ (strcat "\nReversed "
                                 (itoa (length angles)) " <letter> and "
                                 (itoa (length pnums))  " " prefix "<number> token(s)."))
                 )
                 (do-angle
                  (princ (strcat "\nReversed " (itoa (length angles)) " <letter> token(s)."))
                 )
                 (prefix
                  (princ (strcat "\nReversed " (itoa (length pnums)) " " prefix "<number> token(s)."))
                 )
               )
             )
             (princ "\nNo matching tokens found in selection.")
           )
         )
         (princ "\nNothing selected.")
       )
     )
  )
)

;; Reverse first-attribute values and swap block line positions top-to-bottom.
(defun c:REVBLOCKS ()
  (revtags:with-undo
    '(lambda ( / ss i ent obj pt atts items sorted rev-pts rev-firsts idx item first-att new-pt new-val )
       (princ "\nSelect rows/blocks in pipe cut length table to reverse: ")
       (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
         (progn
           (setq i 0 items '())
           (while (< i (sslength ss))
             (setq ent  (ssname ss i)
                   obj  (vlax-ename->vla-object ent)
                   pt   (vlax-get obj 'InsertionPoint)
                   atts (vlax-invoke obj 'GetAttributes)
             )
             (if atts
               (setq items (cons (list obj pt (car atts) (vla-get-TextString (car atts))) items))
             )
             (setq i (1+ i))
           )

           (if (> (length items) 1)
             (progn
               (setq sorted     (revtags:sort-by-pos items)
                     rev-pts    (reverse (mapcar 'cadr sorted))
                     rev-firsts (reverse (mapcar 'cadddr sorted))
                     idx        0
               )
               (while (< idx (length sorted))
                 (setq item      (nth idx sorted)
                       obj       (car item)
                       first-att (caddr item)
                       new-pt    (nth idx rev-pts)
                       new-val   (nth idx rev-firsts)
                 )
                 (vla-put-TextString first-att new-val)
                 (vlax-put obj 'InsertionPoint new-pt)
                 (vla-Update obj)
                 (setq idx (1+ idx))
               )
               (princ (strcat "\nReversed " (itoa (length sorted)) " attributed blocks."))
             )
             (princ "\nSelect at least 2 attributed blocks.")
           )
         )
         (princ "\nNo attributed blocks selected.")
       )
     )
  )
)
;;;
;;;
;; Strip common MTEXT formatting codes and normalize whitespace + case.
(defun mergebom:clean-str (s / out prev-sp i len ch)
  (setq s       (vl-string-trim " \t\r\n" s)
        out     ""
        prev-sp nil
        i       1
        len     (strlen s)
  )
  (while (<= i len)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\")
       (setq i (1+ i))
       (while (and (<= i len) (/= (substr s i 1) ";"))
         (setq i (1+ i))
       )
       (setq i (1+ i))
      )
      ((member ch '("{" "}"))
       (setq i (1+ i))
      )
      ((member ch '(" " "\t" "\r" "\n"))
       (if (not prev-sp)
         (setq out     (strcat out " ")
               prev-sp T
         )
       )
       (setq i (1+ i))
      )
      (T
       (setq out     (strcat out ch)
             prev-sp nil
             i       (1+ i)
       )
      )
    )
  )
  (strcase (vl-string-trim " " out))
)

;; Format summed quantity: integer if whole number, otherwise trimmed decimal.
(defun mergebom:fmt-qty (val / s)
  (if (equal val (float (fix (+ val (if (>= val 0.0) 1e-9 -1e-9)))) 1e-6)
    (itoa (fix (+ val (if (>= val 0.0) 1e-9 -1e-9))))
    (progn
      (setq s (rtos val 2 4))
      (while (and (> (strlen s) 1)
                  (vl-string-search "." s)
                  (= (substr s (strlen s) 1) "0"))
        (setq s (substr s 1 (1- (strlen s))))
      )
      (if (= (substr s (strlen s) 1) ".")
        (setq s (substr s 1 (1- (strlen s))))
      )
      s
    )
  )
)

;; Parse leading number + trailing unit from a string (e.g. "14.3ft" -> (14.3 . "ft")).
;; Returns nil if no leading digits are found.
(defun mergebom:parse-qty (raw / s len i ch has-digit num-str unit-str)
  (setq s         (vl-string-trim " \t\r\n" raw)
        len       (strlen s)
        i         1
        has-digit nil
        num-str   ""
  )
  ;; Allow optional leading + or -
  (if (and (<= i len) (member (substr s i 1) '("+" "-")))
    (progn
      (setq num-str (substr s i 1)
            i       (1+ i)
      )
    )
  )
  ;; Consume digits and decimal point
  (while (and (<= i len)
              (or (revtags:digit-p (ascii (substr s i 1)))
                  (= (substr s i 1) ".")))
    (if (revtags:digit-p (ascii (substr s i 1)))
      (setq has-digit T)
    )
    (setq num-str (strcat num-str (substr s i 1))
          i       (1+ i)
    )
  )
  (if has-digit
    (progn
      (setq unit-str (vl-string-trim " \t\r\n" (substr s i)))
      (cons (atof num-str) unit-str)
    )
    nil
  )
)


;; Build key from column 3 onward (index >= 2): part code + description.
;; Build key from column 3 (index 2: part code) and column 4 (index 3: description) only.
(defun mergebom:row-key (cells / parts idx end-idx)
  (setq parts   ""
        idx     2
        end-idx (min 4 (length cells))
  )
  (while (< idx end-idx)
    (setq parts (strcat parts "|" (mergebom:clean-str (vla-get-TextString (nth idx cells))))
          idx   (1+ idx)
    )
  )
  parts
)


;; Return integer value if s is strictly digits (e.g. "9", "12"), otherwise nil.
(defun mergebom:int-str-p (s / i len ok ch)
  (setq s   (mergebom:clean-str s)
        len (strlen s)
        i   1
        ok  (> len 0)
  )
  (while (and ok (<= i len))
    (setq ch (ascii (substr s i 1)))
    (if (or (< ch 48) (> ch 57))
      (setq ok nil)
    )
    (setq i (1+ i))
  )
  (if ok (atoi s) nil)
)

;; Single-pass remap of item bubble blocks in the drawing.
;; remap is an alist of (old-int . new-int), e.g. ((10 . 9) (11 . 9) (12 . 10) (13 . 11)).
;; bom-handles lists VLA Handle strings of BOM row blocks so they are skipped.
(defun mergebom:update-bubbles (remap bom-handles / ss i ent obj vis-atts att raw num hit updated)
  (setq updated 0)
  (if (and remap
           (setq ss (ssget "_X" '((0 . "INSERT") (66 . 1)))))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i)
              obj (vlax-ename->vla-object ent)
        )
        (if (not (member (vla-get-Handle obj) bom-handles))
          (progn
            (setq vis-atts '())
            (foreach att (vlax-invoke obj 'GetAttributes)
              (if (and (= (vla-get-Invisible att) :vlax-false)
                       (/= (mergebom:clean-str (vla-get-TextString att)) ""))
                (setq vis-atts (cons att vis-atts))
              )
            )
            ;; Bubble blocks hold 1 or 2 short attributes (not 3+ BOM columns)
            (if (<= (length vis-atts) 2)
              (foreach att vis-atts
                (setq raw (vla-get-TextString att)
                      num (mergebom:int-str-p raw)
                      hit (if num (assoc num remap) nil)
                )
                (if (and hit (/= (car hit) (cdr hit)))
                  (progn
                    (vla-put-TextString att (itoa (cdr hit)))
                    (vla-Update att)
                    (setq updated (1+ updated))
                  )
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  updated
)

;; Combine duplicate attributed BOM rows, close vertical gaps, renumber col 1,
;; and update matching item bubble blocks in the drawing in one pass.
(defun c:MERGEBOM ()
  (revtags:with-undo
    '(lambda ( / ss i ent obj pt vis-atts att sorted-atts
                 rows orig-pts bom-handles row key entry groups
                 grp keeper dupes qty-obj right-obj total right-total
                 qval rval has-right d merged-cnt del-cnt
                 merge-map survivors start-num idx old-num new-num
                 old-pt new-pt remap bubble-cnt qparsed qty-unit rparsed right-unit)
       (princ "\nSelect all rows in BOM table (remove duplicates, shift & renumber): ")
       (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
         (progn
           (setq i           0
                 rows        '()
                 bom-handles '()
           )
           (while (< i (sslength ss))
             (setq ent      (ssname ss i)
                   obj      (vlax-ename->vla-object ent)
                   pt       (vlax-get obj 'InsertionPoint)
                   vis-atts '()
             )
             (foreach att (vlax-invoke obj 'GetAttributes)
               (if (and (= (vla-get-Invisible att) :vlax-false)
                        (/= (mergebom:clean-str (vla-get-TextString att)) ""))
                 (setq vis-atts (cons att vis-atts))
               )
             )
             (setq sorted-atts
               (vl-sort vis-atts
                 '(lambda (a b)
                    (< (car (vlax-get a 'InsertionPoint))
                       (car (vlax-get b 'InsertionPoint)))
                  )
               )
             )
             (if (>= (length sorted-atts) 3)
               (setq rows        (cons (list obj pt sorted-atts) rows)
                     bom-handles (cons (vla-get-Handle obj) bom-handles)
               )
             )
             (setq i (1+ i))
           )

           (if rows
             (progn
               ;; Sort top-to-bottom and save the original row slot coordinates
               (setq rows      (revtags:sort-by-pos rows)
                     orig-pts  (mapcar 'cadr rows)
                     groups    '()
                     merge-map '()
               )
               (foreach row rows
                 (setq key   (mergebom:row-key (caddr row))
                       entry (assoc key groups)
                 )
                 (if entry
                   (setq groups
                     (subst (cons key (append (cdr entry) (list row)))
                            entry
                            groups
                     )
                   )
                   (setq groups (cons (cons key (list row)) groups))
                 )
               )
               ;; Merge duplicates and record (dupe-item# . keeper-item#)
               (setq merged-cnt 0
                     del-cnt    0
               )
               (foreach grp (reverse groups)
                 (if (> (length (cdr grp)) 1)
                   (progn
                     (setq keeper      (cadr grp)
                           dupes       (cddr grp)
                           total       0.0
                           qty-unit    ""
                           right-total 0.0
                           right-unit  ""
                           has-right   nil
                     )
                     (foreach r (cdr grp)
                       (setq qparsed (mergebom:parse-qty (vla-get-TextString (nth 1 (caddr r)))))
                       (if qparsed
                         (progn
                           (setq total (+ total (car qparsed)))
                           (if (and (= qty-unit "") (/= (cdr qparsed) ""))
                             (setq qty-unit (cdr qparsed))
                           )
                         )
                       )
                       (if (> (length (caddr r)) 4)
                         (progn
                           (setq rparsed (mergebom:parse-qty (vla-get-TextString (last (caddr r)))))
                           (if rparsed
                             (progn
                               (setq right-total (+ right-total (car rparsed))
                                     has-right   T
                               )
                               (if (and (= right-unit "") (/= (cdr rparsed) ""))
                                 (setq right-unit (cdr rparsed))
                               )
                             )
                           )
                         )
                       )
                     )
                     (setq qty-obj (nth 1 (caddr keeper)))
                     (vla-put-TextString qty-obj (strcat (mergebom:fmt-qty total) qty-unit))
                     (vla-Update qty-obj)

                     (if (and has-right (> (length (caddr keeper)) 4))
                       (progn
                         (setq right-obj (last (caddr keeper)))
                         (vla-put-TextString right-obj (strcat (mergebom:fmt-qty right-total) right-unit))
                         (vla-Update right-obj)
                       )
                     )

                     (setq old-num (mergebom:int-str-p (vla-get-TextString (nth 0 (caddr keeper)))))
                     (foreach d dupes
                       (setq new-num (mergebom:int-str-p (vla-get-TextString (nth 0 (caddr d)))))
                       (if (and new-num old-num)
                         (setq merge-map (cons (cons new-num old-num) merge-map))
                       )
                       (if (not (vlax-erased-p (car d)))
                         (vla-Delete (car d))
                       )
                       (setq del-cnt (1+ del-cnt))
                     )
                     (setq merged-cnt (1+ merged-cnt))
                   )
                 )
               )



               (if (> del-cnt 0)
                 (progn
                   ;; Keep surviving rows in top-to-bottom order
                   (setq survivors '())
                   (foreach row rows
                     (if (not (vlax-erased-p (car row)))
                       (setq survivors (cons row survivors))
                     )
                   )
                   (setq survivors (reverse survivors)
                         start-num (mergebom:int-str-p (vla-get-TextString (nth 0 (caddr (car survivors)))))
                         remap     '()
                         idx       0
                   )

                   ;; Shift survivors up into original slot positions and renumber col 1
                   (foreach row survivors
                     (setq obj     (car row)
                           old-pt  (cadr row)
                           new-pt  (nth idx orig-pts)
                           old-num (mergebom:int-str-p (vla-get-TextString (nth 0 (caddr row))))
                     )
                     (if (not (equal old-pt new-pt 1e-6))
                       (vla-Move obj (vlax-3d-point old-pt) (vlax-3d-point new-pt))
                     )
                     (if start-num
                       (progn
                         (setq new-num (+ start-num idx))
                         (vla-put-TextString (nth 0 (caddr row)) (itoa new-num))
                         (if old-num
                           (setq remap (cons (cons old-num new-num) remap))
                         )
                       )
                     )
                     (vla-Update obj)
                     (setq idx (1+ idx))
                   )

                   ;; Add merged duplicates pointing to their keeper's final renumbered value
                   (foreach pair merge-map
                     (setq entry (assoc (cdr pair) remap))
                     (setq remap (cons (cons (car pair) (if entry (cdr entry) (cdr pair))) remap))
                   )

                   (setq bubble-cnt (mergebom:update-bubbles remap bom-handles))
                   (princ (strcat "\nMerged " (itoa merged-cnt)
                                  " group(s), deleted " (itoa del-cnt)
                                  " row(s), shifted/renumbered " (itoa (length survivors))
                                  " row(s), updated " (itoa bubble-cnt) " bubble(s)."))
                 )
                 (princ "\nNo duplicate BOM rows found.")
               )
             )
             (princ "\nNo BOM row blocks with at least 3 visible attributes found.")
           )
         )
         (princ "\nNothing selected.")
       )
     )
  )
)


;;;commands or alias:

;; Reverse only <letter> tokens for pipe id tag (<A>, <B>, <C>, ...)
(defun c:icp1 ()  (revtags:run T nil) (princ "\nDon't forget to run icp2 after."))

;; Reverse only <prefix><number> tokens, reverse weld tags (W1, W2, W3, ...)
(defun c:icw ()  (revtags:run nil (revtags:get-prefix)))

;; Reverse both <letter> and <prefix><number> in one pass
(defun c:REVall ()  (revtags:run T (revtags:get-prefix)))

;alias for REVBLOCKS, reverse and re-order pipe cut length table: block with attributes
(defun c:icp2 () (c:REVBLOCKS)(princ "\nRun icp1 already?")) ;clean cut length table

(defun c:icb () (c:MERGEBOM)) ; clean/merge bom table and update the numbering if required.

;; ============================================================================

;|
Here is the updated c:MERGEBOM that handles the full chain in one undoable pass:
1. Selects all BOM row blocks (include rows 9, 10, 11, and the rows after 11 in your selection so it can pack them upward and renumber them sequentially).
2. Combines duplicates (summing column 2 and the rightmost numeric attribute, just as before) and records each merged duplicate item number (10 -> 9, 11 -> 9).
3. Closes the vertical gap by moving the surviving BOM row blocks up into the original slot coordinates (top-to-bottom), using vla-Move so attributes translate cleanly with each block.
4. Renumbers column 1 sequentially starting from the first selected item number (9, 10, 11, ..., so old 12 becomes 10, old 13 becomes 11, and so on) and composes the final remap table (10 -> 9, 11 -> 9, 12 -> 10, 13 -> 11, ...).
5. Updates item bubble blocks across the drawing (using ssget "_X" on attributed blocks that aren't BOM row blocks, checking single-attribute or pure-integer visible attributes that match an old item number in the remap table). It applies the mapping in a single pass per bubble so 12 -> 10 never gets overwritten by 10 -> 9.

|;
