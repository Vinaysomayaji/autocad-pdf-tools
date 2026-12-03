;;; SHEETNUM v3 - number all sheet frames at once
;;; Fills SHEET_NO (1, 2, 3 ...) and NO_OF_SH (total) in every title-block
;;; block that has a SHEET_NO attribute. Order: top row first, left to right.
;;; Asks ONE question: the start sheet number.
;;; Total sheets = first number - 1 + frames selected (so it counts the BOM pages too).
;;; Type SHEETNUM, drag a window around the pages (or press Enter for all pages).
;;; A pop-up confirms when the sheet numbers are updated. Undo with U.
(vl-load-com)

(defun sn:tag (o tag / r)
  (foreach a (vlax-invoke o 'GetAttributes)
    (if (= (strcase (vla-get-TagString a)) tag) (setq r a)))
  r)

;; information pop-up (on top of AutoCAD)
(defun sn:msg (msg / ws)
  (if acet-ui-message
    (acet-ui-message msg "SHEETNUM" 64)
    (progn
      (setq ws (vlax-create-object "WScript.Shell"))
      (vlax-invoke-method ws 'Popup msg 0 "SHEETNUM" (+ 64 4096))
      (vlax-release-object ws)))
  (princ (strcat "\n" msg)))

(defun c:SHEETNUM ( / doc ss i o lst tol st tot k mn mx a b)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setvar "TILEMODE" 1)
  (setq a (getpoint "\nSHEETNUM: drag a window around the pages to number - first corner (Enter = all pages): "))
  (if a
    (progn
      (setq b (getcorner a "\nOther corner: "))
      (if b (setq ss (ssget "_W" a b '((0 . "INSERT") (66 . 1))))))
    (setq ss (ssget "_X" '((0 . "INSERT") (66 . 1) (410 . "Model")))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq o (vlax-ename->vla-object (ssname ss i)) i (1+ i))
        (if (sn:tag o "SHEET_NO")
          (progn
            (vla-GetBoundingBox o 'mn 'mx)
            (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
            (setq lst (cons (list (car mn) (cadr mx) (- (cadr mx) (cadr mn)) o) lst)))))))
  (if lst
    (progn
      (setq tol (* 0.5 (caddr (car lst))))
      (setq lst (vl-sort lst
                  '(lambda (p q)
                     (if (> (abs (- (cadr p) (cadr q))) tol)
                       (> (cadr p) (cadr q))
                       (< (car p) (car q))))))
      (initget 7)                                   ; must type a whole number, 1 or more
      (setq st (getint "\nStart sheet number: "))
      (setq tot (+ st (length lst) -1))
      (vla-StartUndoMark doc)
      (setq k st)
      (foreach f lst
        (vla-put-TextString (sn:tag (last f) "SHEET_NO") (itoa k))
        (if (setq a (sn:tag (last f) "NO_OF_SH")) (vla-put-TextString a (itoa tot)))
        (vla-Update (last f))
        (setq k (1+ k)))
      (vla-EndUndoMark doc)
      (sn:msg (strcat "Sheet numbers updated.\n\n"
                      (itoa (length lst)) " pages numbered " (itoa st) " to " (itoa tot)
                      " (top row first, left to right).\nTotal sheets set to " (itoa tot) ".")))
    (sn:msg (strcat "No sheet numbers changed.\n\n"
                    "No title-block frames with a SHEET_NO attribute were found"
                    (if a " inside the window." " in the drawing.")
                    "\nDrag the window so each page is completely inside it.")))
  (princ))

(princ "\nSHEETNUM v3 loaded. Type SHEETNUM to number all sheet frames.")
(princ)
