(vl-load-com)

(defun c:QDL (/ *error* oldEcho loop ent en layName layList hlList pt1 pt2 tempLine vlaTempLine ss i vlaObj entType copyObj expObjs pA pB sortedPts ptsList get-ints remove-dups)
  
  ;; Hata yakalama (İşlem iptal edilirse veya ESC'ye basılırsa parlamaları geri yüklemek için)
  (defun *error* (msg)
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (if hlList (foreach e hlList (redraw e 4))) ;; Parlayan cizgileri eski haline getir
    (if (and tempLine (entget tempLine)) (entdel tempLine))
    (princ (strcat "\nIslem iptal edildi veya tamamlanamadi: " msg))
    (princ)
  )

  ;; Sistem ayarlarini yedekle
  (setq oldEcho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 1. Referans Layer'lari secmek icin
  (setq layList nil)
  (setq hlList nil)
  (setq loop T)
  (princ "\nÖlcülendirilecek Layer'lara ait cizgilere tiklayiniz (Blok icindeki cizgilere tiklanabilir).")
  
  (while loop
    (setq ent (nentselp "\nReferans cizgi secin (Bitirmek icin bosa sag tiklayin veya Enter'a basin): "))
    (if ent
      (progn
        (setq en (car ent)) 
        
        ;; Objeyi Highlight (Parlak) yap ve listeye ekle
        (redraw en 3)
        (setq hlList (cons en hlList))

        ;; Tıklanan alt elemanın layerını bul
        (setq layName (cdr (assoc 8 (entget en))))
        (if (not (member layName layList))
          (progn
            (setq layList (cons layName layList))
            (princ (strcat "\n>>> Layer Eklendi: " layName))
          )
          (princ (strcat "\n--- Zaten listede: " layName))
        )
      )
      ;; Boşa tıklanırsa veya Enter'a basılırsa döngüden çık
      (if layList
        (setq loop nil)
        (progn 
          (if hlList (foreach e hlList (redraw e 4)))
          (princ "\nHic layer secilmedi, islem iptal edildi.") 
          (exit)
        )
      )
    )
  )

  ;; Secim islemi bittikten sonra tum parlamalari kaldir
  (if hlList (foreach e hlList (redraw e 4)))

  ;; 2. Ölçü hattını (kesme çizgisini) belirle
  (setq pt1 (getpoint "\nÖlcü hattinin BASLANGIC noktasini secin (1. Nokta): "))
  (if (not pt1) (exit))
  (setq pt2 (getpoint pt1 "\nÖlcü hattinin BITIS noktasini secin (2. Nokta): "))
  (if (not pt2) (exit))

  ;; 3. Arka planda gecici bir kesisim cizgisi olustur
  (entmake (list '(0 . "LINE") (cons 10 pt1) (cons 11 pt2)))
  (setq tempLine (entlast))
  (setq vlaTempLine (vlax-ename->vla-object tempLine))

  ;; Kesisim hesabi yapan alt fonksiyon
  (defun get-ints (objTemp / eLay intPts arr)
    (setq eLay (vla-get-Layer objTemp))
    (if (member eLay layList)
      (progn
        (setq intPts (vlax-variant-value (vla-IntersectWith objTemp vlaTempLine acExtendNone)))
        (if (>= (vlax-safearray-get-u-bound intPts 1) 0)
          (progn
            (setq arr (vlax-safearray->list intPts))
            (while arr
              (setq ptsList (cons (list (car arr) (cadr arr) (caddr arr)) ptsList))
              (setq arr (cdddr arr))
            )
          )
        )
      )
    )
  )

  ;; 4. Hat boyunca temas eden TUM objeleri sec (Bloklar dahil)
  (setq ptsList nil)
  (setq ss (ssget "F" (list pt1 pt2)))
  
  (if ss
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i))
        (setq vlaObj (vlax-ename->vla-object en))
        (setq entType (cdr (assoc 0 (entget en))))
        
        ;; Eger nesne BLOK (INSERT) ise
        (if (= entType "INSERT")
          (vl-catch-all-apply
            '(lambda ()
               (setq copyObj (vla-Copy vlaObj))
               (setq expObjs (vlax-invoke copyObj 'Explode))
               (vla-Delete copyObj)
               
               (foreach expObj expObjs
                 (get-ints expObj)
                 (vla-Delete expObj)
               )
             )
          )
          ;; Normal cizgiyse direkt isleme al
          (get-ints vlaObj)
        )
        (setq i (1+ i))
      )
    )
  )

  (entdel tempLine)

  ;; 5. Noktalari temizle ve sirala
  (if (and ptsList (> (length ptsList) 1))
    (progn
      (defun remove-dups (lst tol / newlst)
        (foreach pt lst
          (if (not (vl-some '(lambda (p) (< (distance p pt) tol)) newlst))
            (setq newlst (cons pt newlst))
          )
        )
        (reverse newlst)
      )
      
      (setq ptsList (remove-dups ptsList 0.001))
      (setq sortedPts (vl-sort ptsList '(lambda (p1 p2) (< (distance pt1 p1) (distance pt1 p2)))))

      ;; 6. Sirali noktalar arasina DIMALIGNED at (OSNAP KORUMALI)
      (setq i 0)
      (while (< i (1- (length sortedPts)))
        (setq pA (nth i sortedPts))
        (setq pB (nth (1+ i) sortedPts))
        
        ;; OSNAP ayarlarına DOKUNMADAN (gecici "_non" kullanarak) olcuyu yerlestir
        (command "_.dimaligned" "_non" pA "_non" pB "_non" pA)
        
        (setq i (1+ i))
      )
      (princ (strcat "\nBasarili! Bloklar dahil toplam " (itoa i) " adet aralik ölcülendirildi."))
    )
    (princ "\nBu hatta uygun kesisim bulunamadi (En az 2 kesisim gereklidir).")
  )
  
  (setvar "CMDECHO" oldEcho)
  (princ)
)

(princ "\n*** OSNAP Korumali ve Highlight Özellikli QDL Komutu basariyla yuklendi ***")
(princ)