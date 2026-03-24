(defun replace-nth (n val lst / i res)
  (setq i 0)
  (foreach item lst
    (if (= i n)
      (setq res (cons val res))
      (setq res (cons item res))
    )
    (setq i (1+ i))
  )
  (reverse res)
)

(defun GetExplodedSolids (blkObj path / expObjs res blkName newPath)
  (setq res nil)
  (setq blkName (vl-catch-all-apply 'vla-get-Name (list blkObj)))
  (if (vl-catch-all-error-p blkName) (setq blkName "UnknownBlock"))
  
  (setq newPath (if (= path "") blkName (strcat path " > " blkName)))
  
  (if (not (vl-catch-all-error-p (setq expObjs (vl-catch-all-apply 'vlax-invoke (list blkObj 'Explode)))))
    (foreach item expObjs
      (cond
        ((= (vla-get-ObjectName item) "AcDb3dSolid")
         (setq res (append res (list (cons item newPath))))
        )
        ((= (vla-get-ObjectName item) "AcDbBlockReference")
         (setq res (append res (GetExplodedSolids item newPath)))
        )
      )
    )
  )
  res
)

(defun num2str (num decimals)
  (vl-string-subst "," "." (rtos num 2 decimals))
)

(defun GetNearestStandardSection (w h / stdList minDist bestMatch cW cH dist)
  (setq stdList '(
    (10 10) (10 20) (10 30) 
    (15 15) (15 25) (15 30) 
    (20 20) (20 30) (20 40) (20 50) 
    (25 25) (25 50) 
    (30 30) (30 40) (30 50) (30 60) 
    (40 40) (40 60) (40 80) 
    (50 50) (50 70) (50 90) (50 100) 
    (60 60) (60 80) (60 100) (60 120) 
    (70 70) 
    (80 80) (80 100) (80 120) 
    (90 90) 
    (100 100) (100 150) (100 200) 
    (120 120) 
    (150 150) 
    (200 200)
  ))
  (setq minDist 1e99)
  (setq bestMatch "-")
  (foreach std stdList
    (setq cW (car std))
    (setq cH (cadr std))
    (setq dist (+ (abs (- w cW)) (abs (- h cH))))
    (if (< dist minDist)
      (progn
        (setq minDist dist)
        (setq bestMatch (strcat (itoa cW) "x" (itoa cH)))
      )
    )
  )
  bestMatch
)

(defun OptimizePlate (totalAreaCm2 / stdSheets bestSheet minOrderedArea finalSheets bestWaste reqAreaCm2 sheetName sheetArea numSheets orderedArea)
  (setq stdSheets '(("1000x2000" 20000.0) ("1250x2500" 31250.0) ("1500x3000" 45000.0) ("2000x4000" 80000.0)))
  (setq bestSheet "NotFound")
  (setq minOrderedArea 1e99)
  (setq finalSheets 0)
  (setq bestWaste 0.0)

  (setq reqAreaCm2 (* totalAreaCm2 1.25))

  (foreach sheet stdSheets
    (setq sheetName (car sheet))
    (setq sheetArea (cadr sheet))
    (setq numSheets (fix (/ reqAreaCm2 sheetArea)))
    (if (> (rem reqAreaCm2 sheetArea) 0) (setq numSheets (1+ numSheets)))
    
    (setq orderedArea (* numSheets sheetArea))
    (if (< orderedArea minOrderedArea)
      (progn
        (setq minOrderedArea orderedArea)
        (setq bestSheet sheetName)
        (setq finalSheets numSheets)
        (setq bestWaste (* 100.0 (- 1.0 (/ totalAreaCm2 orderedArea))))
      )
    )
  )
  (list bestSheet finalSheets bestWaste)
)

;; Kisa komut (Alias) tanimlamasi
(defun c:QS ()
  (c:QuantitySolid)
)

(defun c:QuantitySolid (/ olderr secim i obj kopya centroid dirs ux uy uz vx vy vz wx wy wz mat minP maxP dx dy dz rotAxis ang step minArea bestDims cArea d1 d2 d3 dims vol str dosya yolu err colorInt colorStr key found currentItem lstProf lstPlaka lstDubel geoBoy volStr tempList bPath matType density stdLen kesitStr cutListBySecLay cutListByLay sortedCuts stocks placed stockIndex remaining askDetail askBlock askWeight totW unitNum conv unitFactor d1_mm d2_mm d3_mm tip headerStr count totLenCm unitStr stdLenPrompt grandTotalLenCm d2_cm d3_cm defaultLen bbVol_raw solRatio rawDiv totalProfileCount fullCount kesitTotalCount secLenRaw secLenCm secRawDiv secProfileCount cuts plakaOptList thk optRes bestSheet reqSheets minWaste qty totalArea thkStr data partArea versionInfo layStr secLayKey pos layName secName startEnt cleanupTempObjects)
  (vl-load-com)

  (setq versionInfo "\n\n--- VERSION INFO ---\nVersion: v3.8 (GitHub English Release)\nDate: 22 March 2026\n\nUpdates:\n1. 'Garbage Collector' replaced with bulletproof 'Entity Sequence Tracking' to prevent ghost objects upon interruption.\n2. Command name is 'QuantitySolid' (and 'QS').")

  ;; Mevcut cizimdeki en son nesneyi hafizaya aliyoruz (Guvenlik Isareti)
  (setq startEnt (entlast))

  ;; Temizlik Fonksiyonu: Isaretten sonra uretilen her seyi siler
  (defun cleanupTempObjects (sEnt / ent nextEnt)
    (if sEnt
      (setq ent (entnext sEnt))
      (setq ent (entnext))
    )
    (while ent
      (setq nextEnt (entnext ent))
      (if (entget ent)
        (vl-catch-all-apply 'entdel (list ent))
      )
      (setq ent nextEnt)
    )
  )

  (setq olderr *error*)
  (defun *error* (msg)
    (cleanupTempObjects startEnt)
    (setq *error* olderr)
    (alert (strcat "Process cancelled or an error occurred.\nYour drawing is safe, all temporary objects have been cleaned.\n\nError Detail: " msg versionInfo))
    (princ)
  )

  (setq unitNum (getvar "INSUNITS"))
  (setq unitStr 
    (cond 
      ((= unitNum 4) "mm") 
      ((= unitNum 5) "cm") 
      ((= unitNum 6) "m") 
      (t "Unit")
    )
  )
  (setq defaultLen 
    (cond 
      ((= unitNum 4) 6000.0) 
      ((= unitNum 5) 600.0)  
      ((= unitNum 6) 6.0)    
      (t 6000.0)
    )
  )
  (setq conv 
    (cond 
      ((= unitNum 4) 0.1)   
      ((= unitNum 5) 1.0)   
      ((= unitNum 6) 100.0) 
      (t 0.1)               
    )
  )
  (setq unitFactor
    (cond 
      ((= unitNum 4) 1.0)   
      ((= unitNum 5) 10.0)  
      ((= unitNum 6) 1000.0)
      (t 1.0)
    )
  )

  (setq stdLenPrompt (strcat "\nStandard Profile Length (" unitStr ") <" (rtos defaultLen 2 0) ">: "))
  (setq stdLen (getreal stdLenPrompt))
  (if (not stdLen) (setq stdLen defaultLen))

  (initget 1 "Yes No")
  (setq askDetail (getkword "\nDo you want a detailed report? (Block Path, Weight and Optimization settings) [Yes / No]: "))

  (if (= askDetail "Yes")
    (progn
      (initget 1 "Yes No")
      (setq askBlock (getkword "\nDo you want to include the block path in the detailed report? [Yes / No]: "))

      (initget 1 "Yes No")
      (setq askWeight (getkword "\nAdd weight information to the table? [Yes / No]: "))

      (if (= askWeight "Yes")
        (progn
          (initget 1 "Steel Aluminum Wood Custom")
          (setq matType (getkword "\nSelect material type [Steel / Aluminum / Wood / Custom]: "))
          (cond
            ((= matType "Steel") (setq density 7850.0))
            ((= matType "Aluminum") (setq density 2700.0))
            ((= matType "Wood") (setq density 700.0))
            ((= matType "Custom") (setq density (getreal "\nEnter custom specific gravity (kg/m3): ")))
          )
        )
        (setq density 0.0)
      )

      (initget 1 "Yes No")
      (setq askOpt (getkword "\nPerform detailed layer and waste optimization? [Yes / No]: "))
    )
    (progn
      (setq askBlock "No")
      (setq askWeight "No")
      (setq density 0.0)
      (setq askOpt "No")
    )
  )

  (setq yolu (getfiled "Save to Excel (Production List)" "Quantity_Solid_List.csv" "csv" 1))
  (if (not yolu) (exit))

  (prompt "\nSelect 3D Solid and BLOCK objects to extract quantities: ")
  (setq secim (ssget '((0 . "3DSOLID,INSERT"))))

  (if secim
    (progn
      (setq lstProf nil)
      (setq lstPlaka nil)
      (setq lstDubel nil)
      (setq cutListBySecLay nil)
      (setq cutListByLay nil)
      (setq grandTotalLenCm 0.0)
      (setq tempList nil)

      (setq i 0)
      (while (< i (sslength secim))
        (setq obj (vlax-ename->vla-object (ssname secim i)))
        (if (= (vla-get-ObjectName obj) "AcDb3dSolid")
          (progn
            (setq kopya (vla-copy obj))
            (setq tempList (cons (cons kopya "Free Object") tempList))
          )
          (if (= (vla-get-ObjectName obj) "AcDbBlockReference")
            (setq tempList (append (GetExplodedSolids obj "") tempList))
          )
        )
        (setq i (1+ i))
      )

      (foreach itemData tempList
        (setq kopya (car itemData))
        (setq bPath (cdr itemData))

        (if (= askBlock "No") (setq bPath "Group"))

        (setq colorInt (vla-get-color kopya))
        (setq colorStr
          (cond
            ((= colorInt 1) "Red")
            ((= colorInt 2) "Yellow")
            ((= colorInt 3) "Green")
            ((= colorInt 4) "Cyan")
            ((= colorInt 5) "Blue")
            ((= colorInt 6) "Magenta")
            ((= colorInt 7) "White/Black")
            ((= colorInt 8) "Dark Gray")
            ((= colorInt 9) "Light Gray")
            ((= colorInt 256) "ByLayer")
            (t (itoa colorInt))
          )
        )

        (setq vol (vlax-get kopya 'Volume))

        (setq err (vl-catch-all-apply
          (function (lambda ()
            (setq centroid (vlax-safearray->list (vlax-variant-value (vla-get-centroid kopya))))
            (vla-move kopya (vlax-3d-point centroid) (vlax-3d-point '(0.0 0.0 0.0)))

            (setq dirs (vlax-safearray->list (vlax-variant-value (vla-get-principaldirections kopya))))
            (setq ux (nth 0 dirs) uy (nth 1 dirs) uz (nth 2 dirs))
            (setq vx (nth 3 dirs) vy (nth 4 dirs) vz (nth 5 dirs))
            (setq wx (- (* uy vz) (* uz vy)))
            (setq wy (- (* uz vx) (* ux vz)))
            (setq wz (- (* ux vy) (* uy vx)))

            (setq mat (vlax-tmatrix
              (list
                (list ux uy uz 0.0)
                (list vx vy vz 0.0)
                (list wx wy wz 0.0)
                (list 0.0 0.0 0.0 1.0)
              )
            ))
            (vla-transformby kopya mat)

            (vla-getboundingbox kopya 'minP 'maxP)
            (setq minP (vlax-safearray->list minP) maxP (vlax-safearray->list maxP))
            (setq dx (abs (- (car maxP) (car minP))))
            (setq dy (abs (- (cadr maxP) (cadr minP))))
            (setq dz (abs (- (caddr maxP) (caddr minP))))

            (setq rotAxis (cond
                            ((and (>= dx dy) (>= dx dz)) '(1.0 0.0 0.0))
                            ((and (>= dy dx) (>= dy dz)) '(0.0 1.0 0.0))
                            (t '(0.0 0.0 1.0))
                          ))

            (setq minArea 1e99)
            (setq bestDims nil)
            (setq ang 0.0)
            (setq step (/ pi 90.0))

            (while (<= ang (/ pi 2.0))
               (vla-getboundingbox kopya 'minP 'maxP)
               (setq minP (vlax-safearray->list minP) maxP (vlax-safearray->list maxP))
               (setq d1 (abs (- (car maxP) (car minP))))
               (setq d2 (abs (- (cadr maxP) (cadr minP))))
               (setq d3 (abs (- (caddr maxP) (caddr minP))))

               (setq dims (vl-sort (list d1 d2 d3) '<))
               (setq cArea (* (nth 0 dims) (nth 1 dims)))

               (if (< cArea minArea)
                   (progn
                     (setq minArea cArea)
                     (setq bestDims dims)
                   )
               )
               (vla-rotate3d kopya (vlax-3d-point '(0.0 0.0 0.0)) (vlax-3d-point rotAxis) step)
               (setq ang (+ ang step))
            )

            (setq d1_mm (* (nth 0 bestDims) unitFactor))
            (setq d2_mm (* (nth 1 bestDims) unitFactor))
            (setq d3_mm (* (nth 2 bestDims) unitFactor))

            (setq bbVol_raw (* (nth 0 bestDims) (nth 1 bestDims) (nth 2 bestDims)))
            (setq solRatio (if (> bbVol_raw 0) (/ vol bbVol_raw) 1.0))

            (setq tip "Profile")
            (if (< solRatio 0.60)
                (setq tip "Profile")
                (if (and (<= d1_mm 30.0) (<= d2_mm 30.0) (> d3_mm 30.0))
                    (setq tip "Dowel")
                    (if (and (<= d1_mm 25.0) (> d2_mm 45.0))
                        (setq tip "Plate")
                        (setq tip "Profile")
                    )
                )
            )

            (setq volStr (num2str vol 2))
            (setq weight (if (= askWeight "Yes") (/ (* vol density) 1000000000.0) 0.0))
            (setq layStr (vla-get-layer kopya))
            (setq key (strcat volStr "_" layStr "_" colorStr "_" bPath))

            (cond
              ((= tip "Profile")
                (setq kesitStr (GetNearestStandardSection d1_mm d2_mm))
                (setq geoBoy (nth 2 bestDims))

                (setq found (assoc key lstProf))
                (if found
                    (setq lstProf (subst (cons key (list (1+ (cadr found)) layStr colorStr kesitStr geoBoy volStr bPath weight)) found lstProf))
                    (setq lstProf (cons (cons key (list 1 layStr colorStr kesitStr geoBoy volStr bPath weight)) lstProf))
                )
                
                (setq secLayKey (strcat layStr "|" kesitStr))
                (setq found (assoc secLayKey cutListBySecLay))
                (if found
                    (setq cutListBySecLay (subst (cons secLayKey (append (cdr found) (list geoBoy))) found cutListBySecLay))
                    (setq cutListBySecLay (cons (cons secLayKey (list geoBoy)) cutListBySecLay))
                )

                (setq found (assoc layStr cutListByLay))
                (if found
                    (setq cutListByLay (subst (cons layStr (append (cdr found) (list geoBoy))) found cutListByLay))
                    (setq cutListByLay (cons (cons layStr (list geoBoy)) cutListByLay))
                )
              )
              ((= tip "Plate")
                (setq found (assoc key lstPlaka))
                (if found
                    (setq lstPlaka (subst (cons key (list (1+ (cadr found)) layStr colorStr (nth 0 bestDims) (nth 1 bestDims) (nth 2 bestDims) volStr bPath weight)) found lstPlaka))
                    (setq lstPlaka (cons (cons key (list 1 layStr colorStr (nth 0 bestDims) (nth 1 bestDims) (nth 2 bestDims) volStr bPath weight)) lstPlaka))
                )
              )
              ((= tip "Dowel")
                (setq found (assoc key lstDubel))
                (if found
                    (setq lstDubel (subst (cons key (list (1+ (cadr found)) layStr colorStr (nth 1 bestDims) (nth 2 bestDims) volStr bPath weight)) found lstDubel))
                    (setq lstDubel (cons (cons key (list 1 layStr colorStr (nth 1 bestDims) (nth 2 bestDims) volStr bPath weight)) lstDubel))
                )
              )
            )

          ))
        ))
      )

      (if (or lstProf lstPlaka lstDubel)
        (progn
          (setq dosya (open yolu "w"))
          
          (if lstProf
            (progn
              (write-line "--- MAIN STRUCTURAL PROFILES ---" dosya)
              (setq headerStr "Layer;Color;Section;Geometric Length (cm);Qty;Total Length (cm)")
              (if (= askBlock "Yes") (setq headerStr (strcat "Block Path;" headerStr)))
              (if (= askWeight "Yes") (setq headerStr (strcat headerStr ";Volume;Unit Weight (Kg);Total Weight (Kg)")))
              (write-line headerStr dosya)

              (foreach item lstProf
                (setq currentItem (cdr item))
                (setq count (nth 0 currentItem))
                (setq geoBoyCm (* (nth 4 currentItem) conv))
                (setq totLenCm (* geoBoyCm count))
                (setq grandTotalLenCm (+ grandTotalLenCm totLenCm)) 
                (setq totW (* (nth 7 currentItem) count))
                
                (setq str "")
                (if (= askBlock "Yes") (setq str (strcat str (nth 6 currentItem) ";")))
                (setq str (strcat str
                  (nth 1 currentItem) ";"  
                  (nth 2 currentItem) ";"  
                  (nth 3 currentItem) ";"  
                  (num2str geoBoyCm 2) ";" 
                  (itoa count) ";" 
                  (num2str totLenCm 2)
                ))
                (if (= askWeight "Yes")
                    (setq str (strcat str ";" (nth 5 currentItem) ";" (num2str (nth 7 currentItem) 2) ";" (num2str totW 2)))
                )
                (write-line str dosya)
              )
            )
          )

          (if lstPlaka
            (progn
              (write-line "" dosya)
              (write-line "--- SHEET PLATES ---" dosya)
              (setq headerStr "Layer;Color;Thickness (cm);Size (cm x cm);Qty")
              (if (= askBlock "Yes") (setq headerStr (strcat "Block Path;" headerStr)))
              (if (= askWeight "Yes") (setq headerStr (strcat headerStr ";Volume;Unit Weight (Kg);Total Weight (Kg)")))
              (write-line headerStr dosya)

              (setq plakaOptList nil)

              (foreach item lstPlaka
                (setq currentItem (cdr item))
                (setq count (nth 0 currentItem))
                (setq thk (* (nth 3 currentItem) conv))
                (setq d2_cm (* (nth 4 currentItem) conv))
                (setq d3_cm (* (nth 5 currentItem) conv))
                (setq totW (* (nth 8 currentItem) count))
                
                (setq str "")
                (if (= askBlock "Yes") (setq str (strcat str (nth 7 currentItem) ";")))
                (setq str (strcat str
                  (nth 1 currentItem) ";"  
                  (nth 2 currentItem) ";"  
                  (num2str thk 2) ";"  
                  (strcat (num2str d2_cm 2) " x " (num2str d3_cm 2)) ";" 
                  (itoa count)
                ))
                (if (= askWeight "Yes")
                    (setq str (strcat str ";" (nth 6 currentItem) ";" (num2str (nth 8 currentItem) 2) ";" (num2str totW 2)))
                )
                (write-line str dosya)

                (setq thkStr (num2str thk 2))
                (setq partArea (* d2_cm d3_cm count))
                
                (setq found (assoc thkStr plakaOptList))
                (if found
                  (setq plakaOptList (subst (cons thkStr (list (+ count (car (cdr found))) (+ partArea (cadr (cdr found))))) found plakaOptList))
                  (setq plakaOptList (cons (cons thkStr (list count partArea)) plakaOptList))
                )
              )
            )
          )

          (if lstDubel
            (progn
              (write-line "" dosya)
              (write-line "--- FASTENERS (DOWEL / STUD / PIN) ---" dosya)
              (setq headerStr "Layer;Color;Diameter (cm);Length (cm);Qty")
              (if (= askBlock "Yes") (setq headerStr (strcat "Block Path;" headerStr)))
              (if (= askWeight "Yes") (setq headerStr (strcat headerStr ";Volume;Unit Weight (Kg);Total Weight (Kg)")))
              (write-line headerStr dosya)

              (foreach item lstDubel
                (setq currentItem (cdr item))
                (setq count (nth 0 currentItem))
                (setq totW (* (nth 7 currentItem) count))
                
                (setq str "")
                (if (= askBlock "Yes") (setq str (strcat str (nth 6 currentItem) ";")))
                (setq str (strcat str
                  (nth 1 currentItem) ";"  
                  (nth 2 currentItem) ";"  
                  (num2str (* (nth 3 currentItem) conv) 2) ";"  
                  (num2str (* (nth 4 currentItem) conv) 2) ";" 
                  (itoa count)
                ))
                (if (= askWeight "Yes")
                    (setq str (strcat str ";" (nth 5 currentItem) ";" (num2str (nth 7 currentItem) 2) ";" (num2str totW 2)))
                )
                (write-line str dosya)
              )
            )
          )

          (if plakaOptList
            (progn
              (write-line "" dosya)
              (write-line "--- SHEET PLATE PURCHASE AND NESTING OPTIMIZATION ---" dosya)
              (write-line "Thickness (cm);Total Combined Parts (Qty);Recommended Plate Size (mm);Required Full Plates;Estimated Total Waste (%)" dosya)
              
              (foreach item plakaOptList
                (setq thkStr (car item))
                (setq data (cdr item))
                (setq totalQty (nth 0 data))
                (setq totalArea (nth 1 data))
                
                (setq optRes (OptimizePlate totalArea))
                (setq bestSheet (car optRes))
                (setq reqSheets (cadr optRes))
                (setq wastePct (caddr optRes))
                
                (write-line (strcat thkStr ";" (itoa totalQty) ";" bestSheet ";" (itoa reqSheets) ";" (num2str wastePct 2)) dosya)
              )
            )
          )

          (if lstProf
            (progn
              (write-line "" dosya)
              (write-line "--- LAYER-ONLY BASED PROFILE REQUIREMENT SUMMARY (VERIFICATION) ---" dosya)
              (write-line "Layer;;Total Length (cm);Required Profile Qty" dosya)
              
              (foreach item cutListByLay
                (setq layName (car item))
                (setq cuts (cdr item))
                (setq secLenRaw 0.0)
                (foreach c cuts (setq secLenRaw (+ secLenRaw c)))
                (setq secLenCm (* secLenRaw conv))
                (setq secRawDiv (/ secLenCm (* stdLen conv)))
                (setq secProfileCount (fix secRawDiv))
                (if (> secRawDiv secProfileCount) (setq secProfileCount (1+ secProfileCount)))
                
                (write-line (strcat layName ";;" (num2str secLenCm 2) ";" (itoa secProfileCount)) dosya)
              )

              (write-line "" dosya)
              (write-line "--- SECTION-BASED PROFILE REQUIREMENT SUMMARY ---" dosya)
              (write-line "Layer;Section;Total Length (cm);Standard Profile Requirement (Qty)" dosya)
              
              (foreach item cutListBySecLay
                (setq secLayKey (car item))
                (setq cuts (cdr item))
                (setq pos (vl-string-position (ascii "|") secLayKey))
                (setq layName (substr secLayKey 1 pos))
                (setq secName (substr secLayKey (+ pos 2)))
                (setq secLenRaw 0.0)
                (foreach c cuts (setq secLenRaw (+ secLenRaw c)))
                (setq secLenCm (* secLenRaw conv))
                (setq secRawDiv (/ secLenCm (* stdLen conv)))
                (setq secProfileCount (fix secRawDiv))
                (if (> secRawDiv secProfileCount) (setq secProfileCount (1+ secProfileCount)))
                
                (write-line (strcat layName ";" secName ";" (num2str secLenCm 2) ";" (itoa secProfileCount)) dosya)
              )

              (setq rawDiv (/ grandTotalLenCm (* stdLen conv)))
              (setq totalProfileCount (fix rawDiv))
              (if (> rawDiv totalProfileCount) (setq totalProfileCount (1+ totalProfileCount)))

              (write-line "" dosya)
              (write-line "--- GENERAL PROFILE REQUIREMENT (TOTAL OF ALL PARTS) ---" dosya)
              (write-line (strcat "Project Total Cutting Length: " (num2str grandTotalLenCm 2) " cm (" (num2str (/ grandTotalLenCm 100.0) 2) " Meters)") dosya)
              (write-line (strcat "Total: " (itoa totalProfileCount) " pieces of " (num2str (* stdLen conv) 0) " cm length profiles are required. (Excluding waste calculation, based on raw length)") dosya)

              (if (= askOpt "Yes")
                (progn
                  (write-line "" dosya)
                  (write-line "--- DETAILED LAYER-BASED OPTIMIZATION ---" dosya)
                  (write-line "Layer;Required Profile Qty;Notes" dosya)

                  (foreach item cutListByLay
                    (setq layName (car item))
                    (setq sortedCuts (vl-sort (cdr item) '>))
                    (setq stocks nil)
                    (setq kesitTotalCount 0)

                    (foreach cutLen sortedCuts
                      (if (> cutLen stdLen)
                          (progn
                            (setq fullCount (fix (/ cutLen stdLen)))
                            (setq kesitTotalCount (+ kesitTotalCount fullCount))
                            (setq cutLen (- cutLen (* fullCount stdLen)))
                          )
                      )
                      (if (> cutLen 0.0)
                          (progn
                            (setq placed nil)
                            (setq stockIndex 0)
                            (while (and (not placed) (< stockIndex (length stocks)))
                              (setq remaining (nth stockIndex stocks))
                              (if (>= remaining cutLen)
                                  (progn
                                    (setq stocks (replace-nth stockIndex (- remaining cutLen) stocks)) 
                                    (setq placed t)
                                  )
                              )
                              (setq stockIndex (1+ stockIndex))
                            )
                            (if (not placed)
                                (setq stocks (append stocks (list (- stdLen cutLen))))
                            )
                          )
                      )
                    )
                    (setq kesitTotalCount (+ kesitTotalCount (length stocks)))
                    (write-line (strcat layName ";" (itoa kesitTotalCount) ";Long parts have been calculated by dividing them into standard lengths to be spliced.") dosya)
                  )
                )
              )
            )
          )

          (close dosya)
          
          ;; Basarili islem sonunda da tum gecici veritabanini temizle
          (cleanupTempObjects startEnt)
          (setq *error* olderr)

          (alert (strcat "Process Completed!\nExcel report created successfully." versionInfo))
        )
        (alert "Error: No 3D Solid found in the selected objects or blocks.")
      )
    )
  )
  (princ)
)