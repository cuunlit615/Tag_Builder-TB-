;; TB_Integrated_Pro.lsp — 標籤自動遞增 (含模式選擇與記憶功能)
;; -------------------------------------------------------------------

(vl-load-com)

;; --- 全域變數預設 (支援 TB_SET 修改與工作階段記憶) ---
(if (not *TBlinc_mode*)   (setq *TBlinc_mode* "CL"))     ; 預設模式 CL
(if (not *TBlinc_prefix*) (setq *TBlinc_prefix* "A"))    ; 預設前綴
(if (not *TBlinc_start*)  (setq *TBlinc_start* 1))       ; 預設起始號
(if (not *TBlinc_tag*)    (setq *TBlinc_tag* "M00"))     ; 預設標籤
(if (not *TBlinc_coltol*) (setq *TBlinc_coltol* 1.5))   ; 預設容差 1.5

;; --- 內部工具函式 ---
(defun _zpad2 (n / s) ; 固定為 2 位數補零
  (setq s (itoa n))
  (if (= (strlen s) 1) (strcat "0" s) s)
)

(defun _pt-of (e / ed typ p)
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (cond ((member typ '("TEXT" "MTEXT" "ATTRIB" "INSERT"))
         (setq p (cdr (assoc 10 ed)))))
  (if p p (list 0.0 0.0 0.0))
)

;; 支援 MText 屬性與標準文字更新
(defun _update-TB-vla (e new tag / obj name done)
  (setq obj (vlax-ename->vla-object e)
        name (vla-get-ObjectName obj))
  (cond
    ((member name '("AcDbText" "AcDbMText" "AcDbAttributeReference"))
     (vla-put-TextString obj new) (vla-update obj) T)
    ((= name "AcDbBlockReference")
     (if (= :vlax-true (vla-get-HasAttributes obj))
       (progn
         (foreach a (vlax-invoke obj 'GetAttributes)
           (if (= (strcase (vla-get-TagString a)) (strcase tag))
               (progn (vla-put-TextString a new) (setq done T))
           ))
         (vla-update obj) done))))
)

;; 欄群組化排序 (CL 邏輯)
(defun _sort-CL (lst / xs tolX sorted buckets curX cur items result)
  (setq tolX *TBlinc_coltol*)
  (setq sorted (vl-sort lst (function (lambda (a b) (< (car (cdr a)) (car (cdr b)))))))
  (setq buckets '() curX nil cur '())
  (foreach it sorted
    (setq items (cdr it))
    (if (or (null curX) (> (abs (- (car items) curX)) tolX))
      (progn
        (if cur (setq buckets (append buckets (list (list curX cur)))))
        (setq curX (car items) cur (list it)))
      (setq cur (append cur (list it))))
  )
  (if cur (setq buckets (append buckets (list (list curX cur)))))
  (setq result '())
  (foreach b buckets
    (setq items (cadr b))
    (setq items (vl-sort items (function (lambda (a b) (> (cadr (cdr a)) (cadr (cdr b)))))))
    (setq result (append result items)))
  result
)

;; --- 主指令：TB ---
(defun c:TB (/ mode prefix start ss i e lst new cnt ent loop)
  (prompt "\n=== TB：標籤遞增 (固定位數2 / 步距1) ===")

  ;; 1) 先設定參數 (模式、前綴、起始號) [修正需求]
  (initget "CL P")
  (setq mode (getkword (strcat "\n[1/3] 選擇模式 [CL(同欄)/P(點選)] <" *TBlinc_mode* ">: ")))
  (if (null mode) (setq mode *TBlinc_mode*) (setq *TBlinc_mode* mode))

  (setq prefix (getstring T (strcat "\n[2/3] 輸入前綴 <" *TBlinc_prefix* ">: ")))
  (if (= prefix "") (setq prefix *TBlinc_prefix*) (setq *TBlinc_prefix* prefix))
  
  (setq start (getint (strcat "\n[3/3] 輸入起始號 <" (itoa *TBlinc_start*) ">: ")))
  (if (null start) (setq start *TBlinc_start*) (setq *TBlinc_start* start))

  ;; 2) 根據模式執行
  (setq cnt 0 i 0)
  (cond
    ;; --- 模式 P：點選順序 ---
    ((= mode "P")
     (setq loop t)
     (prompt "\n模式：[點選] - 請依序選取物件，按 Enter 結束。")
     (while loop
       (setvar "ERRNO" 0)
       (setq ent (entsel (strcat "\n下一編號 " prefix (_zpad2 (+ start i)) " - 請選擇物件: ")))
       (cond
         ((and ent (car ent))
          (setq new (strcat prefix (_zpad2 (+ start i))))
          (if (_update-TB-vla (car ent) new *TBlinc_tag*)
              (setq i (1+ i) cnt (1+ cnt))
              (princ "\n[錯誤] 此物件不含指定標籤。")))
         ((= (getvar "ERRNO") 52) (setq loop nil)) ; Enter 退出
         (t (princ "\n未選到物件，請繼續...")) ; 點空不停止
       ))
    )

    ;; --- 模式 CL：同欄排序 ---
    ((= mode "CL")
     (prompt "\n模式：[同欄] - 請框選物件：")
     (setq ss (ssget '((0 . "TEXT,MTEXT,INSERT"))))
     (if ss
       (progn
         (setq i 0 lst '())
         (repeat (sslength ss)
           (setq e (ssname ss i)
                 lst (cons (cons e (_pt-of e)) lst)
                 i (1+ i)))
         (setq lst (_sort-CL lst))
         (setq i 0)
         (foreach pair lst
           (setq e (car pair)
                 new (strcat prefix (_zpad2 (+ start i))))
           (if (_update-TB-vla e new *TBlinc_tag*) (setq cnt (1+ cnt)))
           (setq i (1+ i)))
       )
       (prompt "\n未選取物件。")
     )
    )
  )

  (prompt (strcat "\n指令結束。共成功更新 " (itoa cnt) " 個標籤。"))
  (princ)
)

;; --- 設定指令：TB_SET ---
(defun c:TB_SET (/ tg ct)
  (prompt "\n=== TB_SET：進階參數設定 ===")
  
  (setq tg (getstring T (strcat "\n指定屬性 Tag <" *TBlinc_tag* ">: ")))
  (if (and tg (/= tg "")) (setq *TBlinc_tag* tg))
  
  (setq ct (getreal (strcat "\n同欄容差 (僅限 CL 模式) <" (rtos *TBlinc_coltol* 2 2) ">: ")))
  (if ct (setq *TBlinc_coltol* ct))

  (prompt (strcat "\n設定已更新：Tag=" *TBlinc_tag* " / 容差=" (rtos *TBlinc_coltol* 2 2)))
  (princ)
)

(princ "\n[載入成功] TB (編號) | TB_SET (設定)")
(princ)