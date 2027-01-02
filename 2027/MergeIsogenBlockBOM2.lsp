(vl-load-com)

(defun c:MergeIsogenBlockBOM (/ sampleFile folder files dbxDoc bomList fPath verStr dwgName)
  
  ;; 1. Select ANY DWG inside the target folder (opens full Windows dialog with address bar)
  (setq sampleFile (getfiled "Select ANY Drawing Inside the Isogen Folder" "" "dwg" 0))
  (if (not sampleFile)
    (progn (princ "\nOperation cancelled.") (exit))
  )
  ;; Extract the folder path from the selected file
  (setq folder (vl-filename-directory sampleFile))

  ;; 2. Initialize ObjectDBX for background reading
  (setq verStr (itoa (atoi (getvar "ACADVER"))))
  (setq dbxDoc (vla-GetInterfaceObject (vlax-get-acad-object) 
                 (strcat "ObjectDBX.AxDbDocument." verStr)))

  (setq files (vl-directory-files folder "*.dwg" 1))
  (setq bomList '()) ; Master list: ((Key PartNo Desc Mat Qty Unit TotalWt Flag DwgList) ...)

  (princ (strcat "\nProcessing " (itoa (length files)) " drawings in: " folder))

  ;; 3. Loop through all DWGs in folder
  (foreach file files
    (setq fPath (strcat folder "\\" file))
    (setq dwgName (ExtractSheetNum (vl-filename-base file))) ; Extracts e.g. "003"
    (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbxDoc fPath))))
      (progn
        (setq bomList (ProcessBlockSpace (vla-get-ModelSpace dbxDoc) dwgName bomList))
        (setq bomList (ProcessBlockSpace (vla-get-PaperSpace dbxDoc) dwgName bomList))
        (princ (strcat "\nProcessed: " file " -> [" dwgName "]"))
      )
      (princ (strcat "\nSkipped (locked/corrupt): " file))
    )
  )

  (vlax-release-object dbxDoc)

  ;; 4. Export merged results to CSV
  (if bomList
    (ExportBlockBOMToCSV bomList folder)
    (princ "\nNo BOM1 blocks found in the selected drawings.")
  )
  (princ)
)


;; ============================================================================
;; Helper: Extract digits after last "-" and ignore anything in parentheses
;; e.g. "PIP-262897-3X0-51-003 (P-3X0003)" -> "003"
;; ============================================================================
(defun ExtractSheetNum (baseName / parenPos cleanName chars res)
  ;; 1. Remove everything from the first "(" onward
  (setq parenPos (vl-string-search "(" baseName))
  (if parenPos
    (setq cleanName (vl-string-trim " " (substr baseName 1 parenPos)))
    (setq cleanName (vl-string-trim " " baseName))
  )

  ;; 2. Walk backwards from the end until "-" (ASCII 45) is found
  (setq chars (reverse (vl-string->list cleanName)))
  (setq res '())
  (while (and chars (/= (car chars) 45))
    (setq res (cons (car chars) res))
    (setq chars (cdr chars))
  )

  ;; Fallback to full cleanName if no "-" was present
  (if res
    (vl-string-trim " " (vl-list->string res))
    cleanName
  )
)

;; ============================================================================
;; Scan ModelSpace or PaperSpace ONLY for BOM* Attributed Blocks
;; ============================================================================
(defun ProcessBlockSpace (space dwgName bomList / ent blkName attList tag val qtyStr partStr descStr matStr wtStr)
  (vlax-for ent space
    (if (and (= (vla-get-ObjectName ent) "AcDbBlockReference")
             (= (vla-get-HasAttributes ent) :vlax-true))
      (progn
        (setq blkName (strcase (vla-get-EffectiveName ent)))
        
        ;; Filter strictly for BOM blocks (BOM1, BOM2, etc.)
        (if (wcmatch blkName "BOM*")
          (progn
            (setq attList '())
            (foreach att (vlax-invoke ent 'GetAttributes)
              (setq tag (strcase (vla-get-TagString att)))
              (setq val (vl-string-trim " " (vla-get-TextString att)))
              (setq attList (cons (cons tag val) attList))
            )

            (setq descStr (GetAttVal "DESCRIPTION" attList))
            (setq qtyStr  (GetAttVal "QTY" attList))

            (if (and (/= descStr "") (/= qtyStr ""))
              (progn
                (setq partStr (GetAttVal "PART" attList))
                (setq matStr  (GetAttVal "MATRL" attList))
                (setq wtStr   (GetAttVal "WEIGHT" attList))
                (setq bomList (MergeBlockItem partStr descStr matStr qtyStr wtStr dwgName bomList))
              )
            )
          )
        )
      )
    )
  )
  bomList
)
;; ============================================================================
;; Helper: Get exact attribute value by tag name
;; ============================================================================
(defun GetAttVal (tagName attList / pair)
  (setq pair (assoc tagName attList))
  (if pair (cdr pair) "")
)

;; ============================================================================
;; Merge identical items, sum Qty/Length & Weight, Flag >= 2" NPS, Track DWGs
;; ============================================================================
(defun MergeBlockItem (partStr descStr matStr qtyStr wtStr dwgName bomList / parsedQty numVal unitStr wtVal flagStr key existing newQty newWt dwgList)
  (setq parsedQty (ParseQtyUnit qtyStr))
  (setq numVal  (car parsedQty)
        unitStr (cadr parsedQty))
  (setq wtVal   (atof wtStr))

  (setq flagStr (if (HasTwoInchOrLargerNPS descStr) "FLAG (>= 2\" NPS)" ""))
  (setq key (strcase (strcat descStr "|" matStr)))

  (setq existing (assoc key bomList))
  (if existing
    (progn
      (setq newQty (+ (nth 4 existing) numVal))
      (setq newWt  (+ (nth 6 existing) wtVal))
      (setq dwgList (nth 8 existing))
      ;; Add sheet number only if not already recorded for this item
      (if (not (member dwgName dwgList))
        (setq dwgList (append dwgList (list dwgName)))
      )
      (setq bomList (subst (list key partStr descStr matStr newQty unitStr newWt flagStr dwgList) existing bomList))
    )
    (setq bomList (cons (list key partStr descStr matStr numVal unitStr wtVal flagStr (list dwgName)) bomList))
  )
  bomList
)

;; ============================================================================
;; Helper: Extract primary size before "NPS" in Description and check if >= 2.0
;; ============================================================================
(defun HasTwoInchOrLargerNPS (desc / uDesc npsPos prefixChars sizeChars xPos mainSizeStr val spacePos slashPos)
  (setq uDesc (strcase desc))
  (setq npsPos (vl-string-search "NPS" uDesc))
  
  (if (and npsPos (> npsPos 0))
    (progn
      (setq prefixChars (reverse (vl-string->list (substr uDesc 1 npsPos))))
      (while (and prefixChars (= (car prefixChars) 32))
        (setq prefixChars (cdr prefixChars))
      )
      (setq sizeChars '())
      (while (and prefixChars
                  (or (= (car prefixChars) 32)
                      (= (car prefixChars) 46)
                      (= (car prefixChars) 47)
                      (= (car prefixChars) 88)
                      (and (>= (car prefixChars) 48) (<= (car prefixChars) 57))))
        (setq sizeChars (cons (car prefixChars) sizeChars))
        (setq prefixChars (cdr prefixChars))
      )
      (setq mainSizeStr (vl-string-trim " " (vl-list->string sizeChars)))

      (setq xPos (vl-string-search "X" mainSizeStr))
      (if xPos
        (setq mainSizeStr (vl-string-trim " " (substr mainSizeStr 1 xPos)))
      )

      (cond
        ((= mainSizeStr "") nil)
        ((vl-string-search "/" mainSizeStr)
         (setq spacePos (vl-string-search " " mainSizeStr))
         (setq slashPos (vl-string-search "/" mainSizeStr))
         (if spacePos
           (setq val (+ (atof (substr mainSizeStr 1 spacePos))
                        (/ (atof (substr mainSizeStr (+ spacePos 2) (- slashPos spacePos 1)))
                           (atof (substr mainSizeStr (+ slashPos 2))))))
           (setq val (/ (atof (substr mainSizeStr 1 slashPos))
                        (atof (substr mainSizeStr (+ slashPos 2)))))
         )
         (>= val 2.0)
        )
        (T (>= (atof mainSizeStr) 2.0))
      )
    )
    nil
  )
)

;; ============================================================================
;; Helper: Separate numeric value from unit (e.g., "14.3ft" -> (14.3 "ft"))
;; ============================================================================
(defun ParseQtyUnit (str / charList numChars unitChars)
  (setq charList (vl-string->list str))
  (setq numChars '() unitChars '())
  (foreach ch charList
    (if (or (= ch 46) (and (>= ch 48) (<= ch 57)))
      (setq numChars (append numChars (list ch)))
      (setq unitChars (append unitChars (list ch)))
    )
  )
  (list (atof (vl-list->string numChars))
        (vl-string-trim " " (vl-list->string unitChars)))
)

;; ============================================================================
;; Helper: Join a list of strings with a delimiter
;; ============================================================================
(defun JoinStrings (strList delim / res)
  (setq res "")
  (foreach s strList
    (if (= res "")
      (setq res s)
      (setq res (strcat res delim s))
    )
  )
  res
)

;; ============================================================================
;; Export Master List to CSV
;; ============================================================================
(defun ExportBlockBOMToCSV (bomList folder / csvPath f dwgJoined)
  (setq csvPath (strcat folder "\\Merged_Isogen_BOM.csv"))
  (setq f (open csvPath "w"))
  (write-line "Part No.,Description,Material,Total Qty/Length,Unit,Total Weight,Flag,Drawings Used" f)
  
  (foreach item (reverse bomList)
    (setq dwgJoined (JoinStrings (nth 8 item) ", "))
    (write-line 
      (strcat "\"" (nth 1 item) "\","
              "\"" (nth 2 item) "\","
              "\"" (nth 3 item) "\","
              (rtos (nth 4 item) 2 2) ","
              "\"" (nth 5 item) "\","
              (rtos (nth 6 item) 2 2) ","
              "\"" (nth 7 item) "\","
              "\"" dwgJoined "\"")
      f
    )
  )
  (close f)
  (princ (strcat "\nSuccess! Exported to: " csvPath))
)
