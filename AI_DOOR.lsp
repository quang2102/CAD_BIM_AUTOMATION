
(defun c:AIDOOR (/ *error* oldecho
                   e1 e2 d1 d2 p1 p2
                   a b u n side hinge
                   pt width half q1 q2
                   closed open mid ang
                   layer)

  (vl-load-com)

  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (setvar "CMDECHO" oldecho)
    (if (and msg
             (/= msg "Function cancelled")
             (/= msg "quit / exit abort"))
      (princ (strcat "\nLoi: " msg))
    )
    (princ)
  )

  (defun unitvec (v / len)
    (setq len (distance '(0 0 0) v))
    (if (> len 1e-9)
      (mapcar '(lambda (x) (/ x len)) v)
      nil
    )
  )

  (defun vadd (p v s)
    (mapcar '+ p (mapcar '(lambda (x) (* x s)) v))
  )

  (defun dot2 (a b)
    (+ (* (car a) (car b))
       (* (cadr a) (cadr b)))
  )

  (defun make-line (p q lay)
    (entmakex
      (list
        '(0 . "LINE")
        (cons 8 lay)
        (cons 10 p)
        (cons 11 q)
      )
    )
  )

  (defun project-on-line (p a u)
    (vadd a u (dot2
      (mapcar '- p a) u))
  )

  (setvar "CMDECHO" 0)

  ;; Tao layer neu chua co
  (setq layer "AI_DOOR")
  (if (not (tblsearch "LAYER" layer))
    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 layer)
        '(70 . 0)
        '(62 . 3)
        '(6 . "Continuous")
      )
    )
  )

  (princ "\n--- AI DOOR ASSISTANT ---")

  ;; Chon hai mep tuong
  (setq e1 (car (entsel "\nChon mep tuong thu nhat: ")))
  (if (not e1) (exit))

  (setq e2 (car (entsel "\nChon mep tuong thu hai: ")))
  (if (not e2) (exit))

  (if (or
        (/= (cdr (assoc 0 (entget e1))) "LINE")
        (/= (cdr (assoc 0 (entget e2))) "LINE"))
    (progn
      (princ "\nChi ho tro doi tuong LINE.")
      (exit)
    )
  )

  (setq d1 (entget e1)
        d2 (entget e2)
        a (cdr (assoc 10 d1))
        b (cdr (assoc 11 d1))
        p1 (cdr (assoc 10 d2))
        p2 (cdr (assoc 11 d2))
        u (unitvec (mapcar '- b a)))

  (if (or (not u)
          (> (abs (- 1.0
             (abs (dot2 u
               (unitvec (mapcar '- p2 p1))))))
             0.001))
    (progn
      (princ "\nHai mep tuong khong song song.")
      (exit)
    )
  )

  ;; Chon vi tri cua
  (setq pt (getpoint "\nChon tam vi tri cua: "))
  (if (not pt) (exit))

  (setq width
    (getdist "\nNhap chieu rong cua (mm): "))

  (if (or (not width) (<= width 0))
    (progn
      (princ "\nChieu rong khong hop le.")
      (exit)
    )
  )

  ;; Chon phia mo cua
  (setq side
    (getpoint "\nChon mot diem phia cua se mo: "))

  (if (not side) (exit))

  ;; Chon ban le
  (initget "Trai Phai")
  (setq hinge
    (getkword "\nBan le [Trai/Phai] <Trai>: "))

  (if (not hinge) (setq hinge "Trai"))

  ;; Tim trung diem tuong tai vi tri chon
  (setq q1 (project-on-line pt a u))
  (setq q2 (project-on-line q1 p1
           (unitvec (mapcar '- p2 p1))))

  ;; Xac dinh huong mo cua
  (setq n (list (- (cadr u)) (car u) 0.0))

  (if (<
       (dot2
         (mapcar '- side q1)
         n)
       0)
    (setq n (mapcar '- n))
  )

  ;; Xac dinh ban le
  (setq half (/ width 2.0))

  (if (= hinge "Trai")
    (setq q1 (vadd q1 u (- half)))
    (setq q1 (vadd q1 u half))
  )

  ;; Hinge nam tren mep tuong thu nhat
  (setq closed
    (vadd q1 u
      (if (= hinge "Trai") width (- width))))

  ;; Tao dau canh cua
  (setq open (vadd q1 n width))

  ;; Diem giua cung tron 90 do
  (setq mid
    (vadd
      (vadd q1 u
        (if (= hinge "Trai")
          (/ width (sqrt 2.0))
          (- (/ width (sqrt 2.0)))))
      n
      (/ width (sqrt 2.0))
    )
  )

  ;; Ve canh cua
  (make-line q1 open layer)

  ;; Ve cung mo cua qua ba diem
  (command "_.ARC" "_non" closed "_non" mid "_non" open)

  (princ "\nDa tao ky hieu cua thanh cong.")
  (princ "\nLayer: AI_DOOR")
  (setvar "CMDECHO" oldecho)
  (princ)
)
