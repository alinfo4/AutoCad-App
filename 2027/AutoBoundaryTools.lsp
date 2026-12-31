;|
Commands Included
• AUTOBOUNDARY: Toggles Union (Add) mode ON/OFF. Automatically switches off Subtract mode if active.
• AUTOSUBTRACT: Toggles Subtraction (Cut) mode ON/OFF. Automatically switches off Union mode if active.
• AUTOMODE: Lets you pick [Union/Subtract/Off] directly from the command line prompt.
|;
(vl-load-com)

;; Clean up any stale reactor if reloading the file
(if *ABT:Reactor*
  (progn
    (vlr-remove *ABT:Reactor*)
    (setq *ABT:Reactor* nil)
  )
)

;; Global mode state: nil (OFF), "UNION", or "SUBTRACT"
(setq *ABT:Mode* nil)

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

(defun ABT:SetMode (newMode)
  (setq *ABT:Mode* newMode)
  (if newMode
    (progn
      (if (not *ABT:Reactor*)
        (setq *ABT:Reactor*
               (vlr-command-reactor
                 "AutoBoundaryToolsReactor"
                 '((:vlr-commandEnded . ABT:OnCommandEnded))
               )
        )
      )
      (cond
        ((eq newMode "UNION")
         (princ "\n[AutoBoundary: UNION] ON — Crossing shapes on the same layer will merge."))
        ((eq newMode "SUBTRACT")
         (princ "\n[AutoBoundary: SUBTRACT] ON — Crossing shapes on the same layer will cut from existing boundaries."))
      )
    )
    (progn
      (if *ABT:Reactor*
        (progn
          (vlr-remove *ABT:Reactor*)
          (setq *ABT:Reactor* nil)
        )
      )
      (princ "\n[AutoBoundary] OFF.")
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
                                 ss i ent obj hitObjs minPt maxPt
                                 minPt2 maxPt2)
  (setq cmdName (strcase cmd))
  (if (member cmdName '("RECTANG" "PLINE" "POLYGON" "CIRCLE" "ELLIPSE"))
    (progn
      (setq newEnt (entlast))
      (if (and newEnt
               (entget newEnt)
               (ABT:IsClosedCurve newEnt))
        (progn
          (setq newObj    (vlax-ename->vla-object newEnt)
                layerName (vla-get-layer newObj)
                hitObjs   nil
          )
          (vla-getboundingbox newObj 'minPt 'maxPt)
          (setq minPt (vlax-safearray->list minPt)
                maxPt (vlax-safearray->list maxPt)
          )

          ;; Find existing closed boundaries on the exact same layer
          (if (setq ss (ssget "_X" (list (cons 0 "LWPOLYLINE,CIRCLE,ELLIPSE")
                                         (cons 8 layerName)
                                         (cons 410 (getvar "CTAB")))))
            (progn
              (setq i 0)
              (repeat (sslength ss)
                (setq ent (ssname ss i))
                (if (and (not (equal ent newEnt))
                         (entget ent)
                         (ABT:IsClosedCurve ent))
                  (progn
                    (setq obj (vlax-ename->vla-object ent))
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
                (setq i (1+ i))
              )
            )
          )

          (if hitObjs
            (cond
              ((eq *ABT:Mode* "UNION")
               (ABT:ExecuteUnion (cons newObj hitObjs)))
              ((eq *ABT:Mode* "SUBTRACT")
               (ABT:ExecuteSubtract newObj hitObjs))
            )
          )
        )
      )
    )
  )
)

;;; ========== BOOLEAN UNION ENGINE ========================================

(defun ABT:ExecuteUnion (objList / adoc space props curveArr regVar
                                   regList mainReg j expItems loops loop)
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

          ;; Delete original input shapes
          (foreach obj objList
            (if (not (vlax-erased-p obj)) (vla-delete obj))
          )

          ;; Rebuild clean LWPOLYLINE(s) from unified Region
          (setq expItems (vlax-safearray->list (vlax-variant-value (vla-Explode mainReg))))
          (vla-delete mainReg)
          (ABT:RebuildFromSegments space expItems props)
        )
      )
    )
    (princ (strcat "\n[AutoBoundary Union] Region error: " (vl-catch-all-error-message regVar)))
  )
)

;;; ========== BOOLEAN SUBTRACTION ENGINE ==================================

(defun ABT:ExecuteSubtract (cutterObj targetObjs / adoc space cutArr cutRegVar
                                                   cutReg targetObj props targArr
                                                   targRegVar targReg cutCopy expItems)
  (setq adoc  (vla-get-activedocument (vlax-get-acad-object))
        space (vla-ObjectIDToObject adoc (vla-get-OwnerID cutterObj))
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
                (setq targReg (car (vlax-safearray->list (vlax-variant-value targRegVar)))
                      cutCopy (vla-Copy cutReg)
                )
                (vla-Boolean targReg acSubtraction cutCopy)
                (vla-delete targetObj)

                (if (< (vla-get-Area targReg) 1e-8)
                  (vla-delete targReg)
                  (progn
                    (setq expItems (vlax-safearray->list (vlax-variant-value (vla-Explode targReg))))
                    (vla-delete targReg)
                    (ABT:RebuildFromSegments space expItems props)
                  )
                )
              )
            )
          )
        )
      )

      (if (not (vlax-erased-p cutReg)) (vla-delete cutReg))
      (if (not (vlax-erased-p cutterObj)) (vla-delete cutterObj))
    )
    (princ (strcat "\n[AutoBoundary Subtract] Region error: " (vl-catch-all-error-message cutRegVar)))
  )
)

;;; ========== SHARED REGION -> POLYLINE RECONSTRUCTION ====================

(defun ABT:RebuildFromSegments (space expItems props / loops loop chainRes
                                                       orderedPts bulges ptList
                                                       newPoly seg idx)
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

            (ABT:DedupePoly (vlax-vla-object->ename newPoly))
            (if lib:CleanPoly
              (lib:CleanPoly (vlax-vla-object->ename newPoly))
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
((eq oname "AcDbPolyline")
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