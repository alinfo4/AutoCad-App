;|
Isogen_Drawing_Weights.csv:

Every row shows Drawing File Name, Sheet No., Category (SHIP-ON or SHIP-LOOSE), Weight, and Unit, followed at the bottom by three separate totals:
TOTAL SHIP-ON
TOTAL SHIP-LOOSE
GRAND TOTAL

Note: If Isogen draws the ellipse or rectangle using 4 separate LINE entities instead of a closed POLYLINE or ELLIPSE, any drawing will show up as UNCLASSIFIED—if that happens, we can easily update ScanSpaceForShipMarks to detect 4-line boxes as well.

After running MERGEISOGENBLOCKBOM on your folder, let me know if any drawings show up as UNCLASSIFIED (or if the ellipse/rectangle is inside a block) so I can adjust the geometry detector to match your exact Isogen symbol objects!

If any drawings come back as UNCLASSIFIED (or if you want to separate Ship-On vs. Ship-Loose inside the main Merged_Isogen_BOM.csv as well), just share a quick sample or LIST output of the symbol and we'll get it updated right away.

Interactive NPS Threshold Prompt: 

1. When you run MERGEISOGENBLOCKBOM, it asks Enter minimum NPS size to flag <2.0>: just press Enter for 2, or type 1.5, 3, 4, etc. metric DN threshold scales automatically via NPS * 25.0.

2. Prelim / Size Flag Column:
	• Reads the [PRELIM] attribute tag (captures "P", "S.L.", etc. if present in the block).
	• Flags piping items at or above your chosen NPS threshold while excluding gaskets and studs/bolts (matches "GASKET", "GSKT", "STUD", "BOLT" in DESCRIPTION or TYPE).
	• Combines any existing [PRELIM] tag (like P or S.L.) with the size flag into one clear column so nothing is missed.
3. Ship-Loose Weight Column: Adds a Ship-Loose Weight column to Merged_Isogen_BOM.csv that sums the item weight specifically from drawings classified as SHIP-LOOSE (and any row explicitly tagged S.L. in [PRELIM]).

4. Sorting is now added to Merged_Isogen_BOM.csv, ordering rows automatically by Category (1. PIPE → 2. FITTINGS → 3. FLANGES → 4. VALVES → 5. BOLTS & GASKETS → 6. OTHER), then by NPS/DN Size descending (largest diameter first), and finally alphabetically by Description.


How the Sorting Orders Your CSV

1. Group 1 — Pipe (largest NPS to smallest)
2. Group 2 — Fittings (Elbows, Tees, Reducers, Olets, Caps, Couplings, Nipples, etc., largest NPS to smallest)
3. Group 3 — Flanges (Weld Neck, Slip-On, Blind, Spectacle, Orifice, largest NPS to smallest)
4. Group 4 — Valves & Inline (Gate, Globe, Ball, Check, Butterfly, Strainers, largest NPS to smallest)
5. Group 5 — Bolts & Gaskets (largest NPS to smallest)
6. Group 6 — Other / Supports (alphabetical)

If you'd like to insert blank separator rows or category headers between groups (e.g., --- PIPE ---, --- FITTINGS ---) or sort ascending (smallest to largest) instead, let me know!


|;

;; --- TOOL METADATA ---
(setq *tool-commands* '("isosum"))

(vl-load-com)

(defun c:MergeIsogenBlockBOM (/ lastFolder defaultPath sampleFile folder minNps minDn files dbxDoc bomList wtList fPath verStr dwgBase sheetNum shipCat res)
  
  ;; 1. Load previous folder from registry (falls back to current DWG folder if first run)
  (setq lastFolder (getenv "MergeIsogenBOM_LastFolder"))
  (if (and lastFolder (vl-file-directory-p lastFolder))
    (setq defaultPath (strcat lastFolder "\\"))
    (setq defaultPath (getvar "DWGPREFIX"))
  )

  ;; Select ANY DWG inside the target folder (opens at last used folder)
  (setq sampleFile (getfiled "Select ANY Drawing Inside the Isogen Folder" defaultPath "dwg" 0))
  (if (not sampleFile)
    (progn (princ "\nOperation cancelled.") (exit))
  )
  (setq folder (vl-filename-directory sampleFile))
  (setenv "MergeIsogenBOM_LastFolder" folder) ; Save folder for next session


  ;; 2. Prompt for adjustable NPS size threshold (default = 2.0")
  (initget 4)
  (setq minNps (getreal "\nEnter minimum NPS size for Prelim flag <2.0>: "))
  (if (not minNps) (setq minNps 2.0))
  (setq minDn (* minNps 25.0))

  ;; 3. Initialize ObjectDBX for background reading
  (setq verStr (itoa (atoi (getvar "ACADVER"))))
  (setq dbxDoc (vla-GetInterfaceObject (vlax-get-acad-object) 
                 (strcat "ObjectDBX.AxDbDocument." verStr)))

  (setq files (vl-directory-files folder "*.dwg" 1))
  (setq bomList '())
  (setq wtList  '())

  (princ (strcat "\nFlag threshold: >= " (rtos minNps 2 2) "\" NPS (DN" (rtos minDn 2 0) ") [excluding gaskets/studs]"))
  (princ (strcat "\nProcessing " (itoa (length files)) " drawings in: " folder))

  ;; 4. Loop through all DWGs in folder
  (foreach file files
    (setq fPath (strcat folder "\\" file))
    (setq dwgBase (vl-filename-base file))
    (setq sheetNum (ExtractSheetNum dwgBase))
    (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbxDoc fPath))))
      (progn
        (setq shipCat (DetectShipCategory dbxDoc))

        (setq res (ProcessBlockSpace (vla-get-ModelSpace dbxDoc) dwgBase sheetNum shipCat minNps minDn bomList wtList))
        (setq bomList (car res)
              wtList  (cadr res))
        (setq res (ProcessBlockSpace (vla-get-PaperSpace dbxDoc) dwgBase sheetNum shipCat minNps minDn bomList wtList))
        (setq bomList (car res)
              wtList  (cadr res))
        (princ (strcat "\nProcessed: " file " -> [" sheetNum " | " shipCat "]"))
      )
      (princ (strcat "\nSkipped (locked/corrupt): " file))
    )
  )

  (vlax-release-object dbxDoc)

  ;; 5. Export merged BOM CSV and Drawing Weights CSV
  (if bomList
    (ExportBlockBOMToCSV bomList folder minNps)
    (princ "\nNo BOM1 blocks found in the selected drawings.")
  )
  (if wtList
    (ExportDrawingWeightsToCSV wtList folder)
    (princ "\nNo DESIGNTEXTI-M weight blocks found in the selected drawings.")
  )
  (princ)
)

;; ============================================================================
;; Detect Ship-On vs Ship-Loose across ModelSpace and PaperSpace
;; ============================================================================
(defun DetectShipCategory (dbxDoc / foundOn foundLoose space res)
  (setq foundOn nil foundLoose nil)
  (foreach space (list (vla-get-ModelSpace dbxDoc) (vla-get-PaperSpace dbxDoc))
    (setq res (ScanSpaceForShipMarks space))
    (if (car res)  (setq foundOn T))
    (if (cadr res) (setq foundLoose T))
  )
  (cond
    (foundOn "SHIP-ON")
    (foundLoose "SHIP-LOOSE")
    (T "UNCLASSIFIED")
  )
)

(defun ScanSpaceForShipMarks (space / ent objName ellipses rects singleLetters longTexts
                                     minPt maxPt p1 p2 txtStr insPt isOn isLoose)
  (setq ellipses '() rects '() singleLetters '() longTexts '())

  (vlax-for ent space
    (setq objName (vla-get-ObjectName ent))
    (cond
      ((= objName "AcDbEllipse")
       (vla-GetBoundingBox ent 'minPt 'maxPt)
       (setq ellipses (cons (list (vlax-safearray->list minPt) (vlax-safearray->list maxPt)) ellipses))
      )
      ((and (= objName "AcDbPolyline") (= (vla-get-Closed ent) :vlax-true))
       (vla-GetBoundingBox ent 'minPt 'maxPt)
       (setq p1 (vlax-safearray->list minPt)
             p2 (vlax-safearray->list maxPt))
       (if (>= (length (vlax-safearray->list (vlax-variant-value (vla-get-Coordinates ent)))) 16)
         (setq ellipses (cons (list p1 p2) ellipses))
         (setq rects (cons (list p1 p2) rects))
       )
      )
      ((or (= objName "AcDbText") (= objName "AcDbMText"))
       (setq txtStr (vl-string-trim " " (vla-get-TextString ent)))
       (vla-GetBoundingBox ent 'minPt 'maxPt)
       (setq p1 (vlax-safearray->list minPt)
             p2 (vlax-safearray->list maxPt))
       (setq insPt (list (* 0.5 (+ (car p1) (car p2))) (* 0.5 (+ (cadr p1) (cadr p2)))))
       (cond
         ((and (= (strlen txtStr) 1)
               (>= (ascii txtStr) 65)
               (<= (ascii txtStr) 90))
          (setq singleLetters (cons insPt singleLetters))
         )
         ((and (>= (strlen txtStr) 8)
               (vl-string-search "-" txtStr))
          (setq longTexts (cons insPt longTexts))
         )
       )
      )
    )
  )

  (setq isOn nil)
  (foreach pt singleLetters
    (foreach box ellipses
      (if (PointInBox2D pt (car box) (cadr box))
        (setq isOn T)
      )
    )
  )

  (setq isLoose nil)
  (foreach pt longTexts
    (foreach box rects
      (if (PointInBox2D pt (car box) (cadr box))
        (setq isLoose T)
      )
    )
  )

  (list isOn isLoose)
)

(defun PointInBox2D (pt pMin pMax)
  (and (>= (car pt)  (car pMin))
       (<= (car pt)  (car pMax))
       (>= (cadr pt) (cadr pMin))
       (<= (cadr pt) (cadr pMax)))
)

;; ============================================================================
;; Helper: Extract digits after last "-" and ignore anything in parentheses
;; ============================================================================
(defun ExtractSheetNum (baseName / parenPos cleanName chars res)
  (setq parenPos (vl-string-search "(" baseName))
  (if parenPos
    (setq cleanName (vl-string-trim " " (substr baseName 1 parenPos)))
    (setq cleanName (vl-string-trim " " baseName))
  )

  (setq chars (reverse (vl-string->list cleanName)))
  (setq res '())
  (while (and chars (/= (car chars) 45))
    (setq res (cons (car chars) res))
    (setq chars (cdr chars))
  )

  (if res
    (vl-string-trim " " (vl-list->string res))
    cleanName
  )
)
;; ============================================================================
;; Scan ModelSpace or PaperSpace for BOM* and DESIGNTEXTI-M Blocks
;; ============================================================================
(defun ProcessBlockSpace (space dwgBase sheetNum shipCat minNps minDn bomList wtList
                          / ent blkName attList tag val qtyStr partStr descStr matStr wtStr prelimStr typeStr parsedDwgWt)
  (vlax-for ent space
    (if (and (= (vla-get-ObjectName ent) "AcDbBlockReference")
             (= (vla-get-HasAttributes ent) :vlax-true))
      (progn
        (setq blkName (strcase (vla-get-EffectiveName ent)))
        
        (cond
          ;; Case 1: BOM row blocks (BOM1, BOM2, etc.)
          ((wcmatch blkName "BOM*")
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
               (setq partStr   (GetAttVal "PART" attList))
               (setq matStr    (GetAttVal "MATRL" attList))
               (setq wtStr     (GetAttVal "WEIGHT" attList))
               (setq prelimStr (GetAttVal "PRELIM" attList))
               (setq typeStr   (GetAttVal "TYPE" attList))
               (setq bomList   (MergeBlockItem partStr descStr matStr qtyStr wtStr prelimStr typeStr sheetNum shipCat minNps minDn bomList))
             )
           )
          )

          ;; Case 2: Title/Design block (DESIGNTEXTI-M)
          ((= blkName "DESIGNTEXTI-M")
           (setq attList '())
           (foreach att (vlax-invoke ent 'GetAttributes)
             (setq tag (strcase (vla-get-TagString att)))
             (setq val (vl-string-trim " " (vla-get-TextString att)))
             (setq attList (cons (cons tag val) attList))
           )
           (setq wtStr (GetAttVal "WEIGHT" attList))
           (if (and (/= wtStr "") (not (assoc dwgBase wtList)))
             (progn
               (setq parsedDwgWt (ParseQtyUnit wtStr))
               (setq wtList (cons (list dwgBase sheetNum shipCat wtStr (car parsedDwgWt) (cadr parsedDwgWt)) wtList))
             )
           )
          )
        )
      )
    )
  )
  (list bomList wtList)
)

;; ============================================================================
;; Helper: Get exact attribute value by tag name
;; ============================================================================
(defun GetAttVal (tagName attList / pair)
  (setq pair (assoc tagName attList))
  (if pair (cdr pair) "")
)

;; ============================================================================
;; Helper: Exclude gaskets, studs, and bolts from size-based prelim flagging
;; ============================================================================
(defun IsExcludedFromSizeFlag (descStr typeStr / uDesc uType)
  (setq uDesc (strcase descStr)
        uType (strcase typeStr))
  (or (wcmatch uDesc "*GASKET*,*GSKT*,*STUD*,*BOLT*")
      (wcmatch uType "*GASKET*,*GSKT*,*STUD*,*BOLT*"))
)

;; ============================================================================
;; Merge identical items, sum Qty/Length, Total Weight, Ship-Loose Weight,
;; track [PRELIM] tags, and flag items >= minNps (excluding gaskets & studs)
;; ============================================================================
(defun MergeBlockItem (partStr descStr matStr qtyStr wtStr prelimStr typeStr sheetNum shipCat minNps minDn bomList
                       / parsedQty numVal unitStr wtVal slWtVal uPrelim isShipLooseItem
                         sizeFlag key existing newQty newWt newSlWt prelimList sizeFlagStr dwgList)
  (setq parsedQty (ParseQtyUnit qtyStr))
  (setq numVal  (car parsedQty)
        unitStr (cadr parsedQty))
  (setq wtVal   (atof wtStr))
  (setq uPrelim (strcase (vl-string-trim " " prelimStr)))

  ;; Item counts toward Ship-Loose weight if the drawing is SHIP-LOOSE OR block [PRELIM] is "S.L."
  (setq isShipLooseItem (or (= shipCat "SHIP-LOOSE")
                            (wcmatch uPrelim "*S.L.*,SL")))
  (setq slWtVal (if isShipLooseItem wtVal 0.0))

  ;; Check size threshold (skip gaskets and studs/bolts)
  (setq sizeFlag
    (if (and (not (IsExcludedFromSizeFlag descStr typeStr))
             (IsSizeAtLeastThreshold descStr minNps minDn))
      (strcat ">= " (rtos minNps 2 2) "\" NPS")
      ""
    )
  )

  ;; Merge key: Description + Material
  (setq key (strcase (strcat descStr "|" matStr)))

  (setq existing (assoc key bomList))
  (if existing
    (progn
      (setq newQty      (+ (nth 4 existing) numVal))
      (setq newWt       (+ (nth 6 existing) wtVal))
      (setq newSlWt     (+ (nth 7 existing) slWtVal))
      (setq prelimList  (nth 8 existing))
      (setq sizeFlagStr (nth 9 existing))
      (setq dwgList     (nth 10 existing))

      (if (and (/= uPrelim "") (not (member uPrelim prelimList)))
        (setq prelimList (append prelimList (list uPrelim)))
      )
      (if (and (= sizeFlagStr "") (/= sizeFlag ""))
        (setq sizeFlagStr sizeFlag)
      )
      (if (not (member sheetNum dwgList))
        (setq dwgList (append dwgList (list sheetNum)))
      )
      (setq bomList (subst (list key partStr descStr matStr newQty unitStr newWt newSlWt prelimList sizeFlagStr dwgList) existing bomList))
    )
    (progn
      (setq prelimList (if (/= uPrelim "") (list uPrelim) '()))
      (setq bomList (cons (list key partStr descStr matStr numVal unitStr wtVal slWtVal prelimList sizeFlag (list sheetNum)) bomList))
    )
  )
  bomList
)
;; ============================================================================
;; Helper: Extract numeric NPS size (in inches) from Description
;; Handles "8 NPS", "1 1/2 NPS", "8 X 1 NPS", and metric "DN200" (converted to in)
;; ============================================================================
(defun ExtractNumericNPS (desc / uDesc npsPos dnPos prefixChars suffixChars sizeChars xPos mainSizeStr spacePos slashPos)
  (setq uDesc (strcase desc))
  (setq npsPos (vl-string-search "NPS" uDesc))
  (setq dnPos  (vl-string-search "DN" uDesc))

  (cond
    ((and npsPos (> npsPos 0))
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
       ((= mainSizeStr "") 0.0)
       ((vl-string-search "/" mainSizeStr)
        (setq spacePos (vl-string-search " " mainSizeStr))
        (setq slashPos (vl-string-search "/" mainSizeStr))
        (if spacePos
          (+ (atof (substr mainSizeStr 1 spacePos))
             (/ (atof (substr mainSizeStr (+ spacePos 2) (- slashPos spacePos 1)))
                (atof (substr mainSizeStr (+ slashPos 2)))))
          (/ (atof (substr mainSizeStr 1 slashPos))
             (atof (substr mainSizeStr (+ slashPos 2))))
        )
       )
       (T (atof mainSizeStr))
     )
    )

    (dnPos
     (setq suffixChars (vl-string->list (substr uDesc (+ dnPos 3))))
     (while (and suffixChars (= (car suffixChars) 32))
       (setq suffixChars (cdr suffixChars))
     )
     (setq sizeChars '())
     (while (and suffixChars
                 (or (= (car suffixChars) 46)
                     (and (>= (car suffixChars) 48) (<= (car suffixChars) 57))))
       (setq sizeChars (append sizeChars (list (car suffixChars))))
       (setq suffixChars (cdr suffixChars))
     )
     (setq mainSizeStr (vl-list->string sizeChars))
     (if (/= mainSizeStr "")
       (/ (atof mainSizeStr) 25.0) ; Convert DN to approximate NPS for unified sorting
       0.0
     )
    )

    (T 0.0)
  )
)

;; ============================================================================
;; Helper: Check if size is >= minNps (imperial) OR >= minDn (metric)
;; ============================================================================
(defun IsSizeAtLeastThreshold (desc minNps minDn / npsVal)
  (setq npsVal (ExtractNumericNPS desc))
  (> npsVal (- minNps 0.0001))
)

;; ============================================================================
;; Helper: Assign sort priority rank by Piping Component Category
;; 1=PIPE, 2=FITTINGS, 3=FLANGES, 4=VALVES, 5=BOLTS/GASKETS, 6=OTHER
;; ============================================================================
(defun GetCategoryRank (desc / uDesc)
  (setq uDesc (strcase desc))
  (cond
    ((wcmatch uDesc "PIPE*,*PIPE:*") 1)
    ((wcmatch uDesc "*ELBOW*,*TEE*,*REDUCER*,*CAP*,*COUPLING*,*NIPPLE*,*OLET*,*WELDOLET*,*SOCKOLET*,*THREADOLET*,*UNION*,*BUSHING*,*PLUG*,*SWAGE*,*BEND*,*CROSS*") 2)
    ((wcmatch uDesc "*FLANGE*,*BLIND*,*SPECTACLE*,*ORIFICE*") 3)
    ((wcmatch uDesc "*VALVE*,*CHECK*,*GATE*,*GLOBE*,*BALL*,*BUTTERFLY*,*STRAINER*,*TRAP*") 4)
    ((wcmatch uDesc "*GASKET*,*GSKT*,*STUD*,*BOLT*,*NUT*") 5)
    (T 6)
  )
)

;; ============================================================================
;; Helper: Sort BOM list by Category Rank -> NPS Size Desc -> Description Asc
;; ============================================================================
(defun SortBOMList (bomList)
  (vl-sort bomList
    '(lambda (a b / descA descB rankA rankB sizeA sizeB)
       (setq descA (nth 2 a)
             descB (nth 2 b)
             rankA (GetCategoryRank descA)
             rankB (GetCategoryRank descB))
       (if (/= rankA rankB)
         (< rankA rankB)
         (progn
           (setq sizeA (ExtractNumericNPS descA)
                 sizeB (ExtractNumericNPS descB))
           (if (not (equal sizeA sizeB 0.001))
             (> sizeA sizeB)
             (< (strcase descA) (strcase descB))
           )
         )
       )
     )
  )
)

;; ============================================================================
;; Helper: Separate numeric value from unit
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
;; Export 1: Master Merged BOM CSV (Sorted by Category -> Size -> Description)
;; ============================================================================
(defun ExportBlockBOMToCSV (bomList folder minNps / csvPath f sortedList dwgJoined prelimJoined sizeFlagStr combinedFlag totAllWt totSlWt)
  (setq csvPath (strcat folder "\\Merged_Isogen_BOM.csv"))
  (setq f (open csvPath "w"))
  (write-line "Part No.,Description,Material,Total Qty/Length,Unit,Total Weight,Ship-Loose Weight,Prelim / Flag,Drawings Used" f)
  
  (setq totAllWt 0.0
        totSlWt  0.0)

  (setq sortedList (SortBOMList bomList))

  (foreach item sortedList
    (setq totAllWt     (+ totAllWt (nth 6 item)))
    (setq totSlWt      (+ totSlWt  (nth 7 item)))
    (setq prelimJoined (JoinStrings (nth 8 item) "/"))
    (setq sizeFlagStr  (nth 9 item))
    (setq dwgJoined    (JoinStrings (nth 10 item) ", "))

    (setq combinedFlag
      (cond
        ((and (/= prelimJoined "") (/= sizeFlagStr "")) (strcat prelimJoined " | " sizeFlagStr))
        ((/= prelimJoined "") prelimJoined)
        ((/= sizeFlagStr "") sizeFlagStr)
        (T "")
      )
    )

    (write-line 
      (strcat "\"" (nth 1 item) "\","
              "\"" (nth 2 item) "\","
              "\"" (nth 3 item) "\","
              (rtos (nth 4 item) 2 2) ","
              "\"" (nth 5 item) "\","
              (rtos (nth 6 item) 2 2) ","
              (rtos (nth 7 item) 2 2) ","
              "\"" combinedFlag "\","
              "\"" dwgJoined "\"")
      f
    )
  )

  (write-line "" f)
  (write-line (strcat "\"TOTAL WEIGHT\",\"\",\"\",\"\",\"\"," (rtos totAllWt 2 2) "," (rtos totSlWt 2 2) ",\"\",\"\"") f)

  (close f)
  (princ (strcat "\nSuccess! Exported Sorted BOM to: " csvPath))
)

;; ============================================================================
;; Export 2: Per-Drawing Weight Summary CSV with Ship-On / Ship-Loose Subtotals
;; ============================================================================
(defun ExportDrawingWeightsToCSV (wtList folder / csvPath f shipOnWt shipLooseWt otherWt totalWt lastUnit cat wtVal)
  (setq csvPath (strcat folder "\\Isogen_Drawing_Weights.csv"))
  (setq f (open csvPath "w"))
  (write-line "Drawing File Name,Sheet No.,Category,Weight,Unit,Raw Weight Text" f)
  
  (setq shipOnWt    0.0
        shipLooseWt 0.0
        otherWt     0.0
        totalWt     0.0
        lastUnit    "")

  (foreach item (reverse wtList)
    (setq cat   (nth 2 item)
          wtVal (nth 4 item))
    (setq totalWt (+ totalWt wtVal))
    (cond
      ((= cat "SHIP-ON")    (setq shipOnWt    (+ shipOnWt wtVal)))
      ((= cat "SHIP-LOOSE") (setq shipLooseWt (+ shipLooseWt wtVal)))
      (T                    (setq otherWt     (+ otherWt wtVal)))
    )
    (if (/= (nth 5 item) "")
      (setq lastUnit (nth 5 item))
    )
    (write-line 
      (strcat "\"" (nth 0 item) "\","
              "\"" (nth 1 item) "\","
              "\"" cat "\","
              (rtos wtVal 2 2) ","
              "\"" (nth 5 item) "\","
              "\"" (nth 3 item) "\"")
      f
    )
  )

  (write-line "" f)
  (write-line (strcat "\"TOTAL SHIP-ON\",\"\",\"SHIP-ON\"," (rtos shipOnWt 2 2) ",\"" lastUnit "\",\"\"") f)
  (write-line (strcat "\"TOTAL SHIP-LOOSE\",\"\",\"SHIP-LOOSE\"," (rtos shipLooseWt 2 2) ",\"" lastUnit "\",\"\"") f)
  (if (> otherWt 0.0)
    (write-line (strcat "\"TOTAL UNCLASSIFIED\",\"\",\"UNCLASSIFIED\"," (rtos otherWt 2 2) ",\"" lastUnit "\",\"\"") f)
  )
  (write-line (strcat "\"GRAND TOTAL\",\"\",\"ALL\"," (rtos totalWt 2 2) ",\"" lastUnit "\",\"\"") f)
  (close f)
  (princ (strcat "\nSuccess! Exported Weights to: " csvPath))
)

(princ)

;;;alias

(defun c:isosum ()(c:MergeIsogenBlockBOM))(princ)