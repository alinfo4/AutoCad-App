;|
Here is the complete AutoBoundaryTools.lsp updated with Automatic Clearance Offset (*ABT:OffsetDist*).

How Automatic Clearance Offset Works

1. Prompt on Startup / Mode Switch: When you run AUTOSUBTRACT, AUTOBOUNDARY, or AUTOMODE, after clicking your reference boundary, AutoCAD asks:
Enter clearance offset distance <0.000>:
	• Type a distance (e.g., 900 for 900 mm walking clearance around equipment) and press Enter: Every rectangle, circle, or polyline you snap around equipment will automatically expand outward by 900 units before subtracting from (or merging into) your boundary.
	• Press Enter (or type 0): No offset is applied—it uses the exact shape you draw.
2. Change Offset Anytime (AUTOOFFSET): You can also run the AUTOOFFSET command at any time while working to update the clearance distance without turning the reactor off.
3. Pure ActiveX Offset (vla-Offset): Uses ActiveX vla-Offset with automatic area comparison (> newArea oldArea) so it always picks the outward expanded loop regardless of whether you drew your rectangle/polyline clockwise or counter-clockwise.


How to Restore Removed Equipment Area Right Now

1. Run ABU (AutoBoundary), click your existing walking clearance boundary to lock onto it, and enter the same clearance offset distance (or 0 if you draw the full clearance patch).
2. Draw a rectangle, circle, or polyline over the cutout notch or hole where the removed equipment used to sit (make sure it slightly overlaps or touches the edges of the cutout).
3. ABU automatically fuses that area back into your walking clearance boundary, seamlessly healing the notch or filling the interior hole!

(defun C:ABU () (C:AutoBoundary)) ; Toggle Union (Add) mode
(defun C:ABS () (C:AutoSubtract)) ; Toggle Subtract (Cut) mode
(defun C:ABM () (C:AutoMode))     ; Pick mode [Union/Subtract/Off]
(defun C:ABO () (C:AutoOffset))   ; Set clearance offset distance
(defun C:ABP () (C:AutoPick))     ; Pick / switch locked boundary

|;

;; --- TOOL METADATA ---
(setq *tool-commands* '("abu" "abs" "abm" "abo" "abp"))
(vl-load-com)

;; Clean up any stale reactor & restore system variables if reloading the file
(if *ABT:Reactor*
  (progn
    (vlr-remove *ABT:Reactor*)
    (setq *ABT:Reactor* nil)
  )
)

(if *ABT:SavedOsnapZ*
  (progn
    (setvar "OSNAPZ" *ABT:SavedOsnapZ*)
    (setq *ABT:SavedOsnapZ* nil)
  )
)

(if *ABT:SavedElev*
  (progn
    (setvar "ELEVATION" *ABT:SavedElev*)
    (setq *ABT:SavedElev* nil)
  )
)

;; Global state variables
(setq *ABT:Mode*          nil
      *ABT:TargetZ*       nil
      *ABT:TargetLayer*   nil
      *ABT:TargetHandles* nil
      *ABT:OffsetDist*    0.0
)

;;; ========== USER COMMANDS ===============================================

(defun C:AutoBoundary ()
  (if (eq *ABT:Mode* "UNION")
    (ABT:SetMode nil)
    (ABT:SetMode "UNION")
  )
  (princ)
)

(defun C:AutoSubtract ()
  (if (eq *ABT:Mode* "SUBTRACT")
    (ABT:SetMode nil)
    (ABT:SetMode "SUBTRACT")
  )
  (princ)
)

(defun C:AutoMode (/ choice)
  (initget "Union Subtract Off")
  (setq choice (getkword "\nSelect AutoBoundary mode [Union/Subtract/Off] <Off>: "))
  (cond
    ((eq choice "Union")    (ABT:SetMode "UNION"))
    ((eq choice "Subtract") (ABT:SetMode "SUBTRACT"))
    (T                      (ABT:SetMode nil))
  )
  (princ)
)

(defun C:AutoOffset (/ dist)
  (initget 4)
  (setq dist (getdist (strcat "\nEnter clearance offset distance <" (rtos *ABT:OffsetDist* 2 3) ">: ")))
  (if dist
    (setq *ABT:OffsetDist* dist)
  )
  (princ (strcat "\n[AutoBoundary] Clearance offset set to: " (rtos *ABT:OffsetDist* 2 3)))
  (princ)
)

(defun C:AutoPick ()
  (ABT:PickTargetBoundary)
  (princ)
)

(defun ABT:PickTargetBoundary (/ pickEnt pickObj zVal)
  (setq pickEnt (car (entsel "\nClick the specific boundary you want to lock onto: ")))
  (if pickEnt
    (progn
      (setq pickObj (vlax-ename->vla-object pickEnt)
            zVal    (ABT:GetCurveElevation pickObj)
      )
      (setq *ABT:TargetZ*       zVal
            *ABT:TargetLayer*   (vla-get-layer pickObj)
            *ABT:TargetHandles* (list (cdr (assoc 5 (entget pickEnt))))
      )
      (setvar "CLAYER" *ABT:TargetLayer*)
      (setvar "ELEVATION" zVal)
      (princ (strcat "\n[AutoBoundary] Locked to boundary | Layer: " *ABT:TargetLayer*
                     " | Z=" (rtos *ABT:TargetZ* 2 3)))
      T
    )
    (progn
      (if (not *ABT:TargetZ*) (setq *ABT:TargetZ* (getvar "ELEVATION")))
      (if (not *ABT:TargetLayer*) (setq *ABT:TargetLayer* (getvar "CLAYER")))
      nil
    )
  )
)

(defun ABT:SetMode (newMode / dist)
  (setq *ABT:Mode* newMode)
  (if newMode
    (progn
      (if (not *ABT:SavedOsnapZ*)
        (setq *ABT:SavedOsnapZ* (getvar "OSNAPZ"))
      )
      (if (not *ABT:SavedElev*)
        (setq *ABT:SavedElev* (getvar "ELEVATION"))
      )

      (ABT:PickTargetBoundary)

      (initget 4)
      (setq dist (getdist (strcat "\nEnter clearance offset distance <" (rtos *ABT:OffsetDist* 2 3) ">: ")))
      (if dist
        (setq *ABT:OffsetDist* dist)
      )

      (setvar "OSNAPZ" 1)

      (if (not *ABT:Reactor*)
        (setq *ABT:Reactor*
               (vlr-command-reactor
                 "AutoBoundaryToolsReactor"
                 '((:vlr-commandEnded . ABT:OnCommandEnded))
               )
        )
      )
      (princ (strcat "\n[AutoBoundary: " newMode "] ON | Layer: " *ABT:TargetLayer*
                     " | Z=" (rtos *ABT:TargetZ* 2 3)
                     " | OFFSET=" (rtos *ABT:OffsetDist* 2 3)
                     " | Type AUTOPICK to switch boundary"))
    )
    (progn
      (if *ABT:Reactor*
        (progn
          (vlr-remove *ABT:Reactor*)
          (setq *ABT:Reactor* nil)
        )
      )
      (setq *ABT:TargetZ*       nil
            *ABT:TargetLayer*   nil
            *ABT:TargetHandles* nil
      )
      (if *ABT:SavedOsnapZ*
        (progn
          (setvar "OSNAPZ" *ABT:SavedOsnapZ*)
          (setq *ABT:SavedOsnapZ* nil)
        )
      )
      (if *ABT:SavedElev*
        (progn
          (setvar "ELEVATION" *ABT:SavedElev*)
          (setq *ABT:SavedElev* nil)
        )
      )
      (princ "\n[AutoBoundary] OFF (OSNAPZ & ELEVATION restored).")
    )
  )
)

;;; ========== REACTOR CALLBACK ============================================

(defun ABT:OnCommandEnded (reactor params / err)
  (if *ABT:Mode*
    (progn
      (setq err (vl-catch-all-apply 'ABT:ProcessCommand (list (car params))))
      (if (vl-catch-all-error-p err)
        (princ (strcat "\n[AutoBoundary Error]: " (vl-catch-all-error-message err)))
      )
    )
  )
  (princ)
)

(defun ABT:ProcessCommand (cmd / cmdName newEnt newObj layerName
                                 h ent obj hitObjs minPt maxPt
                                 minPt2 maxPt2 targetZ updatedHandles)
  (setq cmdName (strcase cmd))
  (if (member cmdName '("RECTANG" "PLINE" "POLYGON" "CIRCLE" "ELLIPSE"))
    (progn
      (setq newEnt (entlast))
      (if (and newEnt
               (entget newEnt)
               (ABT:IsClosedCurve newEnt))
        (progn
          (setq newObj    (vlax-ename->vla-object newEnt)
                layerName (if *ABT:TargetLayer* *ABT:TargetLayer* (vla-get-layer newObj))
                hitObjs   nil
                targetZ   *ABT:TargetZ*
          )

          (vla-put-layer newObj layerName)
          (if targetZ
            (progn
              (setvar "ELEVATION" targetZ)
              (ABT:SetCurveElevation newObj targetZ)
            )
          )

          (if (and *ABT:OffsetDist* (> *ABT:OffsetDist* 1e-6))
            (setq newObj (ABT:OffsetOutward newObj *ABT:OffsetDist* targetZ))
          )

          (if (and newObj (not (vlax-erased-p newObj)))
            (progn
              (setq newEnt (vlax-vla-object->ename newObj))
              (vla-getboundingbox newObj 'minPt 'maxPt)
              (setq minPt (vlax-safearray->list minPt)
                    maxPt (vlax-safearray->list maxPt)
              )

              ;; Check ONLY against the locked boundary handle(s)
              (setq updatedHandles nil)
              (foreach h *ABT:TargetHandles*
                (if (and h
                         (setq ent (handent h))
                         (entget ent)
                         (not (equal ent newEnt)))
                  (progn
                    (setq obj (vlax-ename->vla-object ent))
                    (if (eq (vla-get-objectname obj) "AcDb3dPolyline")
                      (progn
                        (setq obj (ABT:Convert3dPolyToLwPoly obj targetZ))
                        (setq h (cdr (assoc 5 (entget (vlax-vla-object->ename obj)))))
                      )
                    )
                    (setq updatedHandles (cons h updatedHandles))
                    (if (and obj targetZ (not (eq (vla-get-objectname obj) "AcDbRegion")))
                      (ABT:SetCurveElevation obj targetZ)
                    )
                    (vla-getboundingbox obj 'minPt2 'maxPt2)
                    (setq minPt2 (vlax-safearray->list minPt2)
                          maxPt2 (vlax-safearray->list maxPt2)
                    )
                    (if (and (ABT:BBoxOverlap minPt maxPt minPt2 maxPt2)
                             (ABT:CurvesTouchOrCross newObj obj))
                      (setq hitObjs (cons obj hitObjs))
                    )
                  )
                )
              )
              (setq *ABT:TargetHandles* (reverse updatedHandles))

              (cond
                ((not *ABT:TargetHandles*)
                 (princ "\n[AutoBoundary] Lost target boundary lock — type ABP to re-select boundary."))
                (hitObjs
                 (cond
                   ((eq *ABT:Mode* "UNION")
                    (ABT:ExecuteUnion (cons newObj hitObjs) targetZ))
                   ((eq *ABT:Mode* "SUBTRACT")
                    (ABT:ExecuteSubtract newObj hitObjs targetZ))
                 ))
                (T
                 (princ (strcat "\n[AutoBoundary] Shape did not cross your locked boundary (Z="
                                (rtos (ABT:GetCurveElevation newObj) 2 2)
                                " vs Target Z="
                                (if targetZ (rtos targetZ 2 2) "NIL") ").")))
              )
            )
          )
        )
      )
    )
  )
)




;;; ========== OUTWARD CLEARANCE OFFSET HELPER =============================

(defun ABT:OffsetOutward (obj dist targetZ / oldArea resPos resNeg listPos listNeg
                                             chosenObj allCreated item)
  (ABT:PrepareCurveForRegion obj)
  (setq oldArea    (vla-get-Area obj)
        resPos     (vl-catch-all-apply 'vla-Offset (list obj dist))
        resNeg     (vl-catch-all-apply 'vla-Offset (list obj (- dist)))
        listPos    (if (not (vl-catch-all-error-p resPos))
                     (vlax-safearray->list (vlax-variant-value resPos))
                     nil)
        listNeg    (if (not (vl-catch-all-error-p resNeg))
                     (vlax-safearray->list (vlax-variant-value resNeg))
                     nil)
        allCreated (append listPos listNeg)
        chosenObj  nil
  )

  (foreach item allCreated
    (if (and (not chosenObj)
             (vlax-property-available-p item 'Area)
             (> (vla-get-Area item) oldArea))
      (setq chosenObj item)
    )
  )

  (foreach item allCreated
    (if (and (not (equal item chosenObj))
             (not (vlax-erased-p item)))
      (vla-delete item)
    )
  )

  (if chosenObj
    (progn
      (if targetZ (ABT:SetCurveElevation chosenObj targetZ))
      (vla-put-layer chosenObj (vla-get-layer obj))
      (vla-put-color chosenObj (vla-get-color obj))
      (vla-put-linetype chosenObj (vla-get-linetype obj))
      (if (not (vlax-erased-p obj)) (vla-delete obj))
      chosenObj
    )
    obj
  )
)

;;; ========== 3D ELEVATION & 3DPOLY HELPERS ===============================

(defun ABT:GetCurveElevation (obj / en oname elev ctr minPt maxPt)
  (setq en    (vlax-vla-object->ename obj)
        oname (vla-get-objectname obj)
  )
  (cond
    ((eq oname "AcDbPolyline")
     (setq elev (vla-get-Elevation obj))
     (if (zerop elev)
       (caddr (vlax-curve-getStartPoint en))
       elev
     ))
    ((eq oname "AcDb3dPolyline")
     (caddr (vlax-curve-getStartPoint en)))
    ((member oname '("AcDbCircle" "AcDbEllipse"))
     (setq ctr (vlax-safearray->list (vlax-variant-value (vla-get-Center obj))))
     (caddr ctr))
    (T
	(vla-getboundingbox obj 'minPt 'maxPt)
	(caddr (vlax-safearray->list minPt)))
	)
)
(defun ABT:SetCurveElevation (obj zVal / oname ctr)
(setq oname (vla-get-objectname obj))
(cond
((eq oname "AcDbPolyline")
(vla-put-Normal obj (vlax-3d-point '(0.0 0.0 1.0)))
(vla-put-Elevation obj zVal))
((member oname '("AcDbCircle" "AcDbEllipse"))
(vla-put-Normal obj (vlax-3d-point '(0.0 0.0 1.0)))
(setq ctr (vlax-safearray->list (vlax-variant-value (vla-get-Center obj))))
(vla-put-Center obj (vlax-3d-point (list (car ctr) (cadr ctr) zVal))))
)
)
(defun ABT:Convert3dPolyToLwPoly (obj3d zVal / adoc space coords pts2d i ptList lwObj)
(setq adoc   (vla-get-activedocument (vlax-get-acad-object))
space  (vla-ObjectIDToObject adoc (vla-get-OwnerID obj3d))
coords (vlax-safearray->list (vlax-variant-value (vla-get-Coordinates obj3d)))
pts2d  nil
i      0
)
(while (< i (length coords))
(setq pts2d (append pts2d (list (nth i coords) (nth (1+ i) coords)))
i     (+ i 3)
)
)
(setq ptList (vlax-make-safearray vlax-vbDouble (cons 0 (1- (length pts2d)))))
(vlax-safearray-fill ptList pts2d)
(setq lwObj (vla-AddLightWeightPolyline space ptList))
(vla-put-closed lwObj :vlax-true)
(if zVal (vla-put-Elevation lwObj zVal))
(vla-put-layer lwObj (vla-get-layer obj3d))
(vla-put-color lwObj (vla-get-color obj3d))
(vla-put-linetype lwObj (vla-get-linetype obj3d))
(vla-delete obj3d)
lwObj
)
;;; ========== BOOLEAN UNION ENGINE ========================================
(defun ABT:ExecuteUnion (objList targetZ / adoc space props curveArr regVar
regList mainReg j expItems oldHandle)
(setq adoc  (vla-get-activedocument (vlax-get-acad-object))
space (vla-ObjectIDToObject adoc (vla-get-OwnerID (car objList)))
props (list (vla-get-layer (last objList))
(vla-get-color (last objList))
(vla-get-linetype (last objList)))
)
(foreach obj objList
(ABT:PrepareCurveForRegion obj)
)
(setq curveArr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objList)))))
(vlax-safearray-fill curveArr objList)
(setq regVar (vl-catch-all-apply 'vla-AddRegion (list space curveArr)))
(if (not (vl-catch-all-error-p regVar))
(progn
(setq regList (vlax-safearray->list (vlax-variant-value regVar)))
(if (> (length regList) 1)
(progn
(setq mainReg (car regList)
j 1)
(repeat (1- (length regList))
(vla-Boolean mainReg acUnion (nth j regList))
(setq j (1+ j))
)
(foreach obj objList
(if (not (vlax-erased-p obj))
(progn
(setq oldHandle (cdr (assoc 5 (entget (vlax-vla-object->ename obj)))))
(setq ABT:TargetHandles (vl-remove oldHandle ABT:TargetHandles))
(vla-delete obj)
)
)
)
(setq expItems (vlax-safearray->list (vlax-variant-value (vla-Explode mainReg))))
(vla-delete mainReg)
(ABT:RebuildFromSegments space expItems props targetZ)
)
)
)
(princ (strcat "\n[AutoBoundary Union] Region error: " (vl-catch-all-error-message regVar)))
)
)
;;; ========== BOOLEAN SUBTRACTION ENGINE ==================================
(defun ABT:ExecuteSubtract (cutterObj targetObjs targetZ / adoc space cutArr cutRegVar
cutReg targetObj props targArr
targRegVar targReg cutCopy expItems
anySuccess oldHandle)
(setq adoc       (vla-get-activedocument (vlax-get-acad-object))
space      (vla-ObjectIDToObject adoc (vla-get-OwnerID cutterObj))
anySuccess nil
)
(ABT:PrepareCurveForRegion cutterObj)
(setq cutArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
(vlax-safearray-put-element cutArr 0 cutterObj)
(setq cutRegVar (vl-catch-all-apply 'vla-AddRegion (list space cutArr)))
(if (not (vl-catch-all-error-p cutRegVar))
(progn
(setq cutReg (car (vlax-safearray->list (vlax-variant-value cutRegVar))))
(foreach targetObj targetObjs
(if (not (vlax-erased-p targetObj))
(progn
(setq props (list (vla-get-layer targetObj)
(vla-get-color targetObj)
(vla-get-linetype targetObj)))
(ABT:PrepareCurveForRegion targetObj)
(setq targArr (vlax-make-safearray vlax-vbObject '(0 . 0)))
(vlax-safearray-put-element targArr 0 targetObj)
(setq targRegVar (vl-catch-all-apply 'vla-AddRegion (list space targArr)))
(if (not (vl-catch-all-error-p targRegVar))
(progn
(setq targReg    (car (vlax-safearray->list (vlax-variant-value targRegVar)))
cutCopy    (vla-Copy cutReg)
anySuccess T
)
(vla-Boolean targReg acSubtraction cutCopy)
(setq oldHandle (cdr (assoc 5 (entget (vlax-vla-object->ename targetObj)))))
(setq ABT:TargetHandles (vl-remove oldHandle ABT:TargetHandles))
(vla-delete targetObj)
(if (< (vla-get-Area targReg) 1e-8)
(vla-delete targReg)
(progn
(setq expItems (vlax-safearray->list (vlax-variant-value (vla-Explode targReg))))
(vla-delete targReg)
(ABT:RebuildFromSegments space expItems props targetZ)
)
)
)
(princ (strcat "\n[AutoBoundary Subtract] Existing boundary invalid for Region (check for self-intersection): "
(vl-catch-all-error-message targRegVar)))
)
)
)
)
(if (not (vlax-erased-p cutReg)) (vla-delete cutReg))
(if (and anySuccess (not (vlax-erased-p cutterObj)))
(vla-delete cutterObj)
)
)
(princ (strcat "\n[AutoBoundary Subtract] Cutter Region error: " (vl-catch-all-error-message cutRegVar)))
)
)
;;; ========== SHARED REGION -> POLYLINE RECONSTRUCTION ====================
(defun ABT:RebuildFromSegments (space expItems props targetZ / loops loop chainRes
                                                               orderedPts bulges ptList
                                                               newPoly newEnt seg idx newHandle)
  (setq loops (ABT:GroupLoops expItems))
  (if loops
    (progn
      (foreach loop loops
        (if (setq chainRes (ABT:ChainSegments loop))
          (progn
            (setq orderedPts (car chainRes)
                  bulges     (cadr chainRes)
                  ptList     (vlax-make-safearray vlax-vbDouble (cons 0 (1- (length orderedPts))))
            )
            (vlax-safearray-fill ptList orderedPts)
            (setq newPoly (vla-AddLightWeightPolyline space ptList))
            (vla-put-closed newPoly :vlax-true)
            (if targetZ (ABT:SetCurveElevation newPoly targetZ))
            (vla-put-layer newPoly (nth 0 props))
            (vla-put-color newPoly (nth 1 props))
            (vla-put-linetype newPoly (nth 2 props))

            (setq idx 0)
            (foreach b bulges
              (if (/= b 0.0)
                (vla-SetBulge newPoly idx b)
              )
              (setq idx (1+ idx))
            )

            (setq newEnt (vlax-vla-object->ename newPoly))
            (ABT:DedupePoly newEnt)
            (if lib:CleanPoly
              (lib:CleanPoly newEnt)
            )
            ;; Re-enforce targetZ after entmod in DedupePoly/CleanPoly
            (if targetZ (ABT:SetCurveElevation (vlax-ename->vla-object newEnt) targetZ))

            (setq newHandle (cdr (assoc 5 (entget newEnt))))
            (if (and newHandle (not (member newHandle *ABT:TargetHandles*)))
              (setq *ABT:TargetHandles* (cons newHandle *ABT:TargetHandles*))
            )
          )
        )
      )
      (foreach seg expItems
        (if (not (vlax-erased-p seg)) (vla-delete seg))
      )
    )
    (princ "\n[AutoBoundary] Complex curve kept as segments.")
  )
)
;;; ========== SHARED GEOMETRY & TOPOLOGY HELPERS ==========================
(defun ABT:PrepareCurveForRegion (obj)
(if (eq (vla-get-objectname obj) "AcDbPolyline")
(progn
(vla-put-closed obj :vlax-true)
(ABT:DedupePoly (vlax-vla-object->ename obj))
)
)
)
(defun ABT:GroupLoops (segs / remSegs loops curLoop curSeg startPt nextPt
found sp ep)
(if (and segs
(ABT:Every
'(lambda (s) (member (vla-get-objectname s) '("AcDbLine" "AcDbArc")))
segs))
(progn
(setq remSegs segs
loops   nil
)
(while remSegs
(setq curSeg  (car remSegs)
remSegs (cdr remSegs)
curLoop (list curSeg)
startPt (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint curSeg)))
nextPt  (vlax-safearray->list (vlax-variant-value (vla-get-EndPoint curSeg)))
found   T
)
(while (and remSegs found (> (distance nextPt startPt) 1e-5))
(setq found nil)
(foreach s remSegs
(if (not found)
(progn
(setq sp (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint s)))
ep (vlax-safearray->list (vlax-variant-value (vla-get-EndPoint s)))
)
(cond
((< (distance nextPt sp) 1e-5)
(setq curLoop (append curLoop (list s))
nextPt  ep
remSegs (vl-remove s remSegs)
found   T))
((< (distance nextPt ep) 1e-5)
(setq curLoop (append curLoop (list s))
nextPt  sp
remSegs (vl-remove s remSegs)
found   T))
)
)
)
)
)
(setq loops (cons curLoop loops))
)
loops
)
nil
)
)
(defun ABT:ChainSegments (segs / remSegs curSeg startPt nextPt pts
bulges found sp ep)
(setq curSeg  (car segs)
remSegs (cdr segs)
startPt (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint curSeg)))
nextPt  (vlax-safearray->list (vlax-variant-value (vla-get-EndPoint curSeg)))
pts     (list (car startPt) (cadr startPt))
bulges  (list (ABT:GetSegmentBulge curSeg nil))
)
(while remSegs
(if (> (distance nextPt startPt) 1e-5)
(setq pts (append pts (list (car nextPt) (cadr nextPt))))
)
(setq found nil)
(foreach s remSegs
(if (not found)
(progn
(setq sp (vlax-safearray->list (vlax-variant-value (vla-get-StartPoint s)))
ep (vlax-safearray->list (vlax-variant-value (vla-get-EndPoint s)))
)
(cond
((< (distance nextPt sp) 1e-5)
(setq bulges  (append bulges (list (ABT:GetSegmentBulge s nil)))
nextPt  ep
remSegs (vl-remove s remSegs)
found   T))
((< (distance nextPt ep) 1e-5)
(setq bulges  (append bulges (list (ABT:GetSegmentBulge s T)))
nextPt  sp
remSegs (vl-remove s remSegs)
found   T))
)
)
)
)
(if (not found) (setq remSegs nil))
)
(list pts bulges)
)
(defun ABT:GetSegmentBulge (seg reversed / oname ang)
(setq oname (vla-get-objectname seg))
(if (eq oname "AcDbArc")
(progn
(setq ang (vla-get-TotalAngle seg))
(if reversed
(- (/ (sin (/ ang 4.0)) (cos (/ ang 4.0))))
(/ (sin (/ ang 4.0)) (cos (/ ang 4.0)))
)
)
0.0
)
)
(defun ABT:IsClosedCurve (ent / obj oname)
(setq obj   (vlax-ename->vla-object ent)
oname (vla-get-objectname obj)
)
(cond
((member oname '("AcDbCircle" "AcDbEllipse")) T)
((member oname '("AcDbPolyline" "AcDb3dPolyline"))
(or (= (vla-get-closed obj) :vlax-true)
(< (distance (vlax-curve-getStartPoint ent)
(vlax-curve-getEndPoint ent)) 1e-5))
)
(T nil)
)
)
(defun ABT:BBoxOverlap (min1 max1 min2 max2)
(and (<= (car min1) (car max2))
(>= (car max1) (car min2))
(<= (cadr min1) (cadr max2))
(>= (cadr max1) (cadr min2)))
)
(defun ABT:CurvesTouchOrCross (obj1 obj2 / intPts)
(setq intPts (vlax-invoke obj1 'IntersectWith obj2 acExtendNone))
(or (> (length intPts) 0)
(ABT:PtInCurve (vlax-curve-getStartPoint (vlax-vla-object->ename obj1)) obj2)
(ABT:PtInCurve (vlax-curve-getStartPoint (vlax-vla-object->ename obj2)) obj1))
)
(defun ABT:PtInCurve (pt curveObj / adoc space ray intPts)
(setq adoc   (vla-get-activedocument (vlax-get-acad-object))
space  (vla-ObjectIDToObject adoc (vla-get-OwnerID curveObj))
ray    (vla-addRay space
(vlax-3d-point pt)
(vlax-3d-point (list (+ (car pt) 1.0) (cadr pt) (caddr pt))))
intPts (vlax-invoke ray 'IntersectWith curveObj acExtendNone)
)
(vla-delete ray)
(= (rem (/ (length intPts) 3) 2) 1)
)
(defun ABT:DedupePoly (en / edata newData prevPt curPt skipNext)
(setq edata (entget en)
newData nil
prevPt nil
skipNext nil
)
(foreach item edata
(cond
((= (car item) 10)
(setq curPt (cdr item))
(if (and prevPt (< (distance prevPt curPt) 1e-6))
(setq skipNext T)
(progn
(setq skipNext nil
prevPt curPt
newData (cons item newData))
)
)
)
((and skipNext (member (car item) '(40 41 42 91)))
nil
)
(T
(setq skipNext nil
newData (cons item newData))
)
)
)
(entmod (reverse newData))
)
(defun ABT:Every (pred lst)
(cond ((null lst) T)
((not (apply pred (list (car lst)))) nil)
(T (ABT:Every pred (cdr lst))))
)


;;; ========== SHORT COMMAND ALIASES =======================================

(defun C:ABU () (C:AutoBoundary)) ; Toggle Union (Add) mode
(defun C:ABS () (C:AutoSubtract)) ; Toggle Subtract (Cut) mode
(defun C:ABM () (C:AutoMode))     ; Pick mode [Union/Subtract/Off]
(defun C:ABO () (C:AutoOffset))   ; Set clearance offset distance
(defun C:ABP () (C:AutoPick))     ; Pick / switch locked boundary

(princ "\n[AutoBoundaryTools] Loaded. Commands: ABU (Union), ABS (Subtract), ABM (Mode), ABO (Offset), ABP (Pick).")
(princ)
