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
  (if (vl-catch-all-error-p blkName) (setq blkName "BilinmeyenBlok"))
  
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

(defun EnYakinStandartKesit (w h / stdList minDist bestMatch cW cH dist)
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

(defun OptimizePlaka (totalAreaCm2 / stdSheets bestSheet minOrderedArea finalSheets bestWaste reqAreaCm2 sheetName sheetArea numSheets orderedArea)
  (setq stdSheets '(("1000x2000" 20000.0) ("1250x2500" 31250.0) ("1500x3000" 45000.0) ("2000x4000" 80000.0)))
  (setq bestSheet "Bulunamadi")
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
(defun c:SM ()
  (c:SolidMetraj)
)

(defun c:SolidMetraj (/ olderr secim i obj kopya centroid dirs ux uy uz vx vy vz wx wy wz mat minP maxP dx dy dz rotAxis ang step minArea bestDims cArea d1 d2 d3 dims vol str dosya yolu err colorInt colorStr key found currentItem lstProf lstPlaka lstDubel geoBoy volStr tempList bPath matType density stdLen kesitStr cutListBySecLay cutListByLay sortedCuts stocks placed stockIndex remaining askDetail askBlock askWeight totW unitNum conv unitFactor d1_mm d2_mm d3_mm tip headerStr count totLenCm unitStr stdLenPrompt grandTotalLenCm d2_cm d3_cm defaultLen bbVol_raw solRatio rawDiv totalProfileCount fullCount kesitTotalCount secLenRaw secLenCm secRawDiv secProfileCount cuts plakaOptList thk optRes bestSheet reqSheets minWaste qty totalArea thkStr data partArea versionInfo layStr secLayKey pos layName secName startEnt cleanupTempObjects)
  (vl-load-com)

  (setq versionInfo "\n\n--- SURUM BILGISI ---\nVersiyon: v3.8 (GitHub Turkiye Surumu)\nTarih: 24 Mart 2026\n\nDegisiklikler:\n1. Islem iptal edildiginde hayalet kopyalarin kalmasini engelleyen kronolojik 'Veritabani Sira Takibi' guvenlik sistemi eklendi.\n2. Hizli erisim icin komut kisayolu (SM) tanimlandi.")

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
    (alert (strcat "Islem iptal edildi veya bir hata olustu.\nAncak ciziminiz guvende, tum gecici nesneler temizlendi.\n\nHata Detayi: " msg versionInfo))
    (princ)
  )

  (setq unitNum (getvar "INSUNITS"))
  (setq unitStr 
    (cond 
      ((= unitNum 4) "mm") 
      ((= unitNum 5) "cm") 
      ((= unitNum 6) "m") 
      (t "Birim")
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

  (setq stdLenPrompt (strcat "\nStandart Profil Boyu (" unitStr ") <" (rtos defaultLen 2 0) ">: "))
  (setq stdLen (getreal stdLenPrompt))
  (if (not stdLen) (setq stdLen defaultLen))

  (initget 1 "Evet Hayir")
  (setq askDetail (getkword "\nDetayli rapor ister misiniz? (Blok Yolu, Agirlik ve Optimizasyon ayarlari) [Evet / Hayir]: "))

  (if (= askDetail "Evet")
    (progn
      (initget 1 "Evet Hayir")
      (setq askBlock (getkword "\nBlok yolunu detayli rapora dahil etmek ister misiniz? [Evet / Hayir]: "))

      (initget 1 "Evet Hayir")
      (setq askWeight (getkword "\nTabloya agirlik bilgileri eklensin mi? [Evet / Hayir]: "))

      (if (= askWeight "Evet")
        (progn
          (initget 1 "Celik Aluminyum Ahsap Ozel")
          (setq matType (getkword "\nMalzeme turunu secin [Celik / Aluminyum / Ahsap / Ozel]: "))
          (cond
            ((= matType "Celik") (setq density 7850.0))
            ((= matType "Aluminyum") (setq density 2700.0))
            ((= matType "Ahsap") (setq density 700.0))
            ((= matType "Ozel") (setq density (getreal "\nOzel ozgul agirlik degerini (kg/m3) girin: ")))
          )
        )
        (setq density 0.0)
      )

      (initget 1 "Evet Hayir")
      (setq askOpt (getkword "\nDetayli katman ve fire optimizasyonu yapilsin mi? [Evet / Hayir]: "))
    )
    (progn
      (setq askBlock "Hayir")
      (setq askWeight "Hayir")
      (setq density 0.0)
      (setq askOpt "Hayir")
    )
  )

  (setq yolu (getfiled "Excel Kaydet (Uretim Listesi)" "Solid_Metraj_Listesi.csv" "csv" 1))
  (if (not yolu) (exit))

  (prompt "\nMetraji cikarilacak 3D Solid ve BLOK nesnelerini secin: ")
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
            (setq tempList (cons (cons kopya "Serbest Nesne") tempList))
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

        (if (= askBlock "Hayir") (setq bPath "Grup"))

        (setq colorInt (vla-get-color kopya))
        (setq colorStr
          (cond
            ((= colorInt 1) "Kirmizi")
            ((= colorInt 2) "Sari")
            ((= colorInt 3) "Yesil")
            ((= colorInt 4) "Cam Gobegi")
            ((= colorInt 5) "Mavi")
            ((= colorInt 6) "Eflatun")
            ((= colorInt 7) "Beyaz/Siyah")
            ((= colorInt 8) "Koyu Gri")
            ((= colorInt 9) "Acik Gri")
            ((= colorInt 256) "Katman Rengi")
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

            (setq tip "Profil")
            (if (< solRatio 0.60)
                (setq tip "Profil")
                (if (and (<= d1_mm 30.0) (<= d2_mm 30.0) (> d3_mm 30.0))
                    (setq tip "Dubel")
                    (if (and (<= d1_mm 25.0) (> d2_mm 45.0))
                        (setq tip "Plaka")
                        (setq tip "Profil")
                    )
                )
            )

            (setq volStr (num2str vol 2))
            (setq weight (if (= askWeight "Evet") (/ (* vol density) 1000000000.0) 0.0))
            (setq layStr (vla-get-layer kopya))
            (setq key (strcat volStr "_" layStr "_" colorStr "_" bPath))

            (cond
              ((= tip "Profil")
                (setq kesitStr (EnYakinStandartKesit d1_mm d2_mm))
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
              ((= tip "Plaka")
                (setq found (assoc key lstPlaka))
                (if found
                    (setq lstPlaka (subst (cons key (list (1+ (cadr found)) layStr colorStr (nth 0 bestDims) (nth 1 bestDims) (nth 2 bestDims) volStr bPath weight)) found lstPlaka))
                    (setq lstPlaka (cons (cons key (list 1 layStr colorStr (nth 0 bestDims) (nth 1 bestDims) (nth 2 bestDims) volStr bPath weight)) lstPlaka))
                )
              )
              ((= tip "Dubel")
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
              (write-line "--- ANA TASIYICI PROFILLER ---" dosya)
              (setq headerStr "Katman;Renk;Kesit;Geometrik Boy (cm);Adet;Toplam Boy (cm)")
              (if (= askBlock "Evet") (setq headerStr (strcat "Blok Yolu;" headerStr)))
              (if (= askWeight "Evet") (setq headerStr (strcat headerStr ";Hacim;Birim Agirlik (Kg);Toplam Agirlik (Kg)")))
              (write-line headerStr dosya)

              (foreach item lstProf
                (setq currentItem (cdr item))
                (setq count (nth 0 currentItem))
                (setq geoBoyCm (* (nth 4 currentItem) conv))
                (setq totLenCm (* geoBoyCm count))
                (setq grandTotalLenCm (+ grandTotalLenCm totLenCm)) 
                (setq totW (* (nth 7 currentItem) count))
                
                (setq str "")
                (if (= askBlock "Evet") (setq str (strcat str (nth 6 currentItem) ";")))
                (setq str (strcat str
                  (nth 1 currentItem) ";"  
                  (nth 2 currentItem) ";"  
                  (nth 3 currentItem) ";"  
                  (num2str geoBoyCm 2) ";" 
                  (itoa count) ";" 
                  (num2str totLenCm 2)
                ))
                (if (= askWeight "Evet")
                    (setq str (strcat str ";" (nth 5 currentItem) ";" (num2str (nth 7 currentItem) 2) ";" (num2str totW 2)))
                )
                (write-line str dosya)
              )
            )
          )

          (if lstPlaka
            (progn
              (write-line "" dosya)
              (write-line "--- SAC LEVHALAR (PLAKA) ---" dosya)
              (setq headerStr "Katman;Renk;Kalinlik (cm);Ebat (cm x cm);Adet")
              (if (= askBlock "Evet") (setq headerStr (strcat "Blok Yolu;" headerStr)))
              (if (= askWeight "Evet") (setq headerStr (strcat headerStr ";Hacim;Birim Agirlik (Kg);Toplam Agirlik (Kg)")))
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
                (if (= askBlock "Evet") (setq str (strcat str (nth 7 currentItem) ";")))
                (setq str (strcat str
                  (nth 1 currentItem) ";"  
                  (nth 2 currentItem) ";"  
                  (num2str thk 2) ";"  
                  (strcat (num2str d2_cm 2) " x " (num2str d3_cm 2)) ";" 
                  (itoa count)
                ))
                (if (= askWeight "Evet")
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
              (write-line "--- BAGLANTI ELEMANLARI (DUBEL / SAPLAMA / PIM) ---" dosya)
              (setq headerStr "Katman;Renk;Cap (cm);Uzunluk (cm);Adet")
              (if (= askBlock "Evet") (setq headerStr (strcat "Blok Yolu;" headerStr)))
              (if (= askWeight "Evet") (setq headerStr (strcat headerStr ";Hacim;Birim Agirlik (Kg);Toplam Agirlik (Kg)")))
              (write-line headerStr dosya)

              (foreach item lstDubel
                (setq currentItem (cdr item))
                (setq count (nth 0 currentItem))
                (setq totW (* (nth 7 currentItem) count))
                
                (setq str "")
                (if (= askBlock "Evet") (setq str (strcat str (nth 6 currentItem) ";")))
                (setq str (strcat str
                  (nth 1 currentItem) ";"  
                  (nth 2 currentItem) ";"  
                  (num2str (* (nth 3 currentItem) conv) 2) ";"  
                  (num2str (* (nth 4 currentItem) conv) 2) ";" 
                  (itoa count)
                ))
                (if (= askWeight "Evet")
                    (setq str (strcat str ";" (nth 5 currentItem) ";" (num2str (nth 7 currentItem) 2) ";" (num2str totW 2)))
                )
                (write-line str dosya)
              )
            )
          )

          (if plakaOptList
            (progn
              (write-line "" dosya)
              (write-line "--- SAC PLAKA SATIN ALMA VE KESIM OPTIMIZASYONU ---" dosya)
              (write-line "Kalinlik (cm);Kombine Edilen Toplam Parca (Adet);Onerilen Plaka Ebadi (mm);Gerekli Tam Plaka Sayisi;Tahmini Toplam Fire (%)" dosya)
              
              (foreach item plakaOptList
                (setq thkStr (car item))
                (setq data (cdr item))
                (setq totalQty (nth 0 data))
                (setq totalArea (nth 1 data))
                
                (setq optRes (OptimizePlaka totalArea))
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
              (write-line "--- SADECE KATMAN (LAYER) BAZLI PROFIL IHTIYAC OZETI (SAGLAMA) ---" dosya)
              (write-line "Katman (Layer);;Toplam Metraj (cm);Gereken Profil Adeti" dosya)
              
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
              (write-line "--- KESIT BAZLI PROFIL IHTIYAC OZETI ---" dosya)
              (write-line "Katman (Layer);Kesit;Toplam Metraj (cm);Standart Profil Ihtiyaci (Adet)" dosya)
              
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
              (write-line "--- GENEL PROFIL IHTIYACI (TUM PARCALAR TOPLAMI) ---" dosya)
              (write-line (strcat "Proje Toplam Kesim Metraji: " (num2str grandTotalLenCm 2) " cm (" (num2str (/ grandTotalLenCm 100.0) 2) " Metre)") dosya)
              (write-line (strcat "Toplam: " (itoa totalProfileCount) " adet " (num2str (* stdLen conv) 0) " cm boyunda profile ihtiyac vardir. (Fire hesabi haric, salt metraj uzerinden)") dosya)

              (if (= askOpt "Evet")
                (progn
                  (write-line "" dosya)
                  (write-line "--- DETAYLI KATMAN (LAYER) BAZLI OPTIMIZASYON ---" dosya)
                  (write-line "Katman (Layer);Gereken Profil Adeti;Notlar" dosya)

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
                    (write-line (strcat layName ";" (itoa kesitTotalCount) ";Uzun parcalar ek yapilacak sekilde standart boylara bolunerek hesaplanmistir.") dosya)
                  )
                )
              )
            )
          )

          (close dosya)
          
          ;; Basarili islem sonunda da tum gecici veritabanini temizle
          (cleanupTempObjects startEnt)
          (setq *error* olderr)

          (alert (strcat "Islem Tamamlandi!\nExcel raporu basariyla olusturuldu." versionInfo))
        )
        (alert "Hata: Secilen nesnelerin veya bloklarin icinde 3D Solid bulunamadi.")
      )
    )
  )
  (princ)
)