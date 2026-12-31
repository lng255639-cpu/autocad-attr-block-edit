;;; CATT.lsp - 批次修改帶屬性的圖塊
;;; 指令: CATT
;;;
;;;   1. 一次框選多個圖塊 (沒有屬性的圖塊和其他物件自動略過)
;;;   2. 依序輸入新的屬性值, 文字字高, 圖層; 不改的項目直接按 Enter
;;;   3. 圖塊和屬性文字的顏色一律改為 ByLayer
;;;
;;; 本檔編碼為 Big5 (ANSI 950), 請勿另存為 UTF-8, 否則舊版 AutoCAD 顯示亂碼.
;;; 只用 AutoCAD 2000 就有的 AutoLISP 函數, 不需要 ActiveX.

;; 取出圖元 e 的 DXF 群碼 code 的值
(defun catt:dxf (code e) (cdr (assoc code (entget e))))

;; 讀取選集, 傳回 ((圖塊 屬性1 屬性2 ...) ...)
(defun catt:read (ss / i en e atts out)
  (setq i 0)
  (repeat (sslength ss)
    (setq en   (ssname ss i)
          i    (1+ i)
          e    (entnext en)
          atts nil
    )
    (while (and e (= (catt:dxf 0 e) "ATTRIB"))
      (setq atts (cons e atts)
            e    (entnext e)
      )
    )
    (if atts (setq out (cons (cons en (reverse atts)) out)))
  )
  (reverse out)
)

;; 所有屬性圖元合併為一個串列
(defun catt:atts (blks / out)
  (foreach b (reverse blks) (setq out (append (cdr b) out)))
  out
)

;; 只留下標籤為 tag 的屬性, 沒有該標籤的圖塊不處理
(defun catt:filter (blks tag / atts out)
  (foreach b blks
    (setq atts (vl-remove-if-not '(lambda (e) (= (catt:dxf 2 e) tag)) (cdr b)))
    (if atts (setq out (cons (cons (car b) atts) out)))
  )
  (reverse out)
)

;; 屬性標籤超過一種時, 詢問要改哪一種; 傳回標籤, 全部則傳回 nil
(defun catt:ask-tag (blks / tags tag old i n)
  (foreach e (catt:atts blks)
    (setq tag (catt:dxf 2 e))
    (if (setq old (assoc tag tags))
      (setq tags (subst (list tag (1+ (cadr old)) (caddr old)) old tags))
      (setq tags (append tags (list (list tag 1 (catt:dxf 1 e)))))
    )
  )
  (if (> (length tags) 1)
    (progn
      (princ "\n選到的圖塊有不同的屬性標籤:")
      (setq i 0)
      (foreach x tags
        (setq i (1+ i))
        (princ
          (strcat "\n  " (itoa i) ". " (car x)
                  "  (" (itoa (cadr x)) " 個, 例如 " (caddr x) ")"
          )
        )
      )
      (while
        (progn
          (initget 6)
          (setq n (getint (strcat "\n要改哪一種? 輸入編號 1-" (itoa i) " <全部>: ")))
          (and n (> n i))
        )
        (princ "\n沒有這個編號.")
      )
      (if (null n) (princ "\n注意: 若輸入新的屬性值, 所有標籤都改為同一個值."))
    )
  )
  (if n (car (nth (1- n) tags)))
)

;; 目前的值: 全部相同就傳回該值的文字, 不同則傳回 "不一致"
(defun catt:cur (atts code / v)
  (setq v (catt:dxf code (car atts)))
  (cond
    ((not (vl-every '(lambda (e) (equal v (catt:dxf code e) 1e-6)) atts)) "不一致")
    ((numberp v) (rtos v 2))
    (t v)
  )
)

;; 詢問新的圖層; 傳回圖層名稱, 不變則傳回 nil
(defun catt:ask-layer (/ sel name rec)
  (while
    (progn
      (initget "N")
      (setvar "ERRNO" 0)
      (setq sel (entsel "\n新的圖層: 點選目標圖層上的物件, 或 [輸入名稱(N)] <不變>: "))
      (cond
        ((= sel "N")
         (setq name (getstring T "\n圖層名稱: "))
         (if (setq rec (tblsearch "LAYER" name))
           (setq name (cdr (assoc 2 rec)))
           (progn (princ (strcat "\n找不到圖層: " name)) (setq name nil))
         )
         (not rec)
        )
        (sel (setq name (catt:dxf 8 (car sel))) nil)
        ((= (getvar "ERRNO") 52) nil)
        (t (princ "\n沒有點到物件.") t)
      )
    )
  )
  name
)

;; 修改圖元 e: 顏色改為 ByLayer, val/hgt/lay 為 nil 的項目保持原值; 失敗傳回 nil
;; 必須送回完整的 entget 資料, 只送要改的群碼時, 多行屬性只剩第一行文字
(defun catt:put (e val hgt lay / data old40 g new)
  (setq data  (entget e)
        old40 (assoc 40 data)
  )
  (foreach p data
    (setq g (car p))
    (cond
      ((member g '(62 420 430)))                ; 原本的顏色, 包含全彩
      ((= g 8)
       (setq new (cons '(62 . 256) (cons (if lay (cons 8 lay) p) new)))
      )
      ((and val (= g 1)) (setq new (cons (cons 1 val) new)))
      ((and val (= g 3)))                       ; 多行屬性的長文字分段
      ((and hgt (equal p old40 1e-6)) (setq new (cons (cons 40 hgt) new)))
      (t (setq new (cons p new)))
    )
  )
  (entmod (reverse new))
)

(defun c:CATT (/ ss blks atts tag val hgt lay scope nb na bad)
  (princ "\n選取帶有屬性的圖塊 (可框選): ")
  (if (setq ss (ssget "_:L" '((0 . "INSERT") (66 . 1))))
    (setq blks (catt:read ss))
  )
  (if (null blks)
    (princ "\n沒有選到帶屬性的圖塊.")
    (progn
      (if (setq tag (catt:ask-tag blks))
        (setq blks (catt:filter blks tag))
      )
      (setq atts (catt:atts blks))
      (princ
        (strcat "\n共 " (itoa (length blks)) " 個圖塊, "
                (itoa (length atts)) " 個屬性. 不改的項目直接按 Enter."
        )
      )
      (setq val (getstring T (strcat "\n新的屬性值 (目前 " (catt:cur atts 1) ") <不變>: ")))
      (initget 6)
      (setq hgt (getdist (strcat "\n新的文字字高 (目前 " (catt:cur atts 40) ") <不變>: ")))
      (if (setq lay (catt:ask-layer))
        (progn
          (princ (strcat "\n目標圖層: " lay))
          (initget "A B T")
          (setq scope (getkword "\n圖層套用到 [屬性文字(A)/圖塊(B)/兩者(T)] <兩者>: "))
        )
      )

      (if (= val "") (setq val nil))
      (setq nb 0 na 0 bad 0)
      (foreach b blks
        (foreach e (cdr b)
          (if (catt:put e val hgt (if (/= scope "B") lay))
            (setq na (1+ na))
            (setq bad (1+ bad))
          )
        )
        (if (catt:put (car b) nil nil (if (/= scope "A") lay))
          (setq nb (1+ nb))
          (setq bad (1+ bad))
        )
        (entupd (car b))
      )
      (princ (strcat "\n完成: " (itoa nb) " 個圖塊, " (itoa na) " 個屬性."))
      (if (> bad 0)
        (princ (strcat "\n注意: 有 " (itoa bad) " 個物件沒有改到, 請檢查圖層是否鎖護."))
      )
    )
  )
  (princ)
)

(princ "\nCATT 已載入. 指令: CATT (批次修改帶屬性的圖塊)")
(princ)
