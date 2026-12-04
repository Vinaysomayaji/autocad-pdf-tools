;;; PLOTFRAMES v23 - plot every sheet border in Model space to its own PDF, in one go,
;;; then merge them into one PDF named after the drawing.
;;; Commands:
;;;   AUTOPDF       plot the chosen sheets to PAGES\1.pdf ... and merge into PDF\<drawing>.pdf
;;;   PDFMERGE      merge whatever PDFs are in PAGES into PDF\<drawing>.pdf (no plotting)
;;;   PDFCUST       same as AUTOPDF but for the CUSTOMER COPY set of sheets:
;;;                 PAGES\CUSTOMER COPY\1.pdf ... merged into PDF\<drawing>_CUSTOMER COPY.pdf
;;;   PDFCUSTMERGE  merge whatever PDFs are in PAGES\CUSTOMER COPY into PDF\<drawing>_CUSTOMER COPY.pdf
;;;   PDFVER        same again for ANY other set: asks a name (e.g. VERSION 2), then
;;;                 PAGES\<name>\1.pdf ... merged into PDF\<drawing>_<name>.pdf
;;;   PDFVERMERGE   merge whatever PDFs are in PAGES\<name> into PDF\<drawing>_<name>.pdf
;;; How to use:
;;;   1. APPLOAD this file (replaces the old one).
;;;   2. Type PLOTFRAMES, then click two opposite OUTER corners of any one sheet
;;;      (bottom-left, then top-right - Endpoint snap helps).
;;;   3. Drag a window around the sheets you want (Enter = all), check the yellow boxes, answer Yes.
;;;   4. Every sheet with a border of the same size is plotted, top row first, left to right,
;;;      in colour to 1.pdf, 2.pdf ... in the PAGES folder beside the DWG folder
;;;      (falls back to the drawing's own folder if there is no PAGES folder; asks once before replacing files).
;;;   5. All pages are then merged into  PDF\<drawing name>.pdf  (e.g. PDF\MyDrawing.pdf) in the PDF folder
;;;      beside the DWG folder. Merging uses the free program qpdf (qpdf.exe), which must be unzipped
;;;      somewhere under C:\Program Files\ (or set QPDF below to its full path).
;;; Works even when a border is not one closed rectangle (e.g. a 3-sided polyline + a line):
;;; v5: plots with the -PLOT command (same as the Plot dialog) instead of the plot object.
;;; a sheet is accepted when at least 3 of its 4 border edges are found.
;;; v20: a sheet frame can be ANY of these, mixed in one drawing:
;;;   loose LINEs, LWPOLYLINEs / RECTANGs, old-style 2D/3D POLYLINEs, or a title-block BLOCK
;;;   (with attributes, nested blocks too).
;;;   A block that can't be read (xref) still counts when its outline is the same size as the sheet.
;;; v21: much faster on big drawings - the lines inside blocks are read straight from the block
;;;   definition (once per block name) instead of exploding every block into temporary copies.
;;; v22: faster again on drawings with big blocks - only the LONG lines inside blocks (possible
;;;   sheet borders) are kept and moved into place; all the short wiring/text lines are skipped.
;;; v23: short loose lines are skipped too, and the command line shows how long finding the
;;;   sheets took (lines, blocks, seconds) so a slow drawing can be diagnosed.

(vl-load-com)

(defun pf:pt2 (p / sa)
  (setq p (trans p 0 1))
  (setq sa (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill sa (list (car p) (cadr p)))
  sa)

;; first item of lst whose x,y is within tol of p (or nil)
(defun pf:find (p lst tol / hit)
  (foreach q lst (if (and (not hit) (equal (car p) (car q) tol) (equal (cadr p) (cadr q) tol)) (setq hit q)))
  hit)

(defun pf:near (p lst tol / hit)
  (foreach q lst (if (and (equal (car p) (car q) tol) (equal (cadr p) (cadr q) tol)) (setq hit T)))
  hit)

;; straight segments of one LINE, LWPOLYLINE or old-style POLYLINE (entity e), as ((x1 y1) (x2 y2)) ...
(defun pf:entsegs (e / ed typ pts segs a v vd)
  (setq ed (entget e) typ (cdr (assoc 0 ed)) segs nil pts nil)
  (cond
    ((= typ "LINE")
     (setq segs (list (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))))))
    ((= typ "LWPOLYLINE")
     (foreach a ed (if (= (car a) 10) (setq pts (cons (cdr a) pts)))))
    ((and (= typ "POLYLINE") (= 0 (logand 80 (cdr (assoc 70 ed)))))   ; 2D/3D polyline, not a mesh
     (setq v (entnext e))
     (while (and v (= "VERTEX" (cdr (assoc 0 (setq vd (entget v))))))
       (if (= 0 (logand 16 (cdr (assoc 70 vd))))                        ; skip spline control points
         (setq pts (cons (cdr (assoc 10 vd)) pts)))
       (setq v (entnext v)))))
  (if pts
    (progn
      (setq pts (reverse pts))
      (if (= 1 (logand 1 (cdr (assoc 70 ed)))) (setq pts (append pts (list (car pts)))))
      (while (cdr pts)
        (setq segs (cons (list (car pts) (cadr pts)) segs) pts (cdr pts)))))
  segs)

;; ---- reading the lines inside blocks (no exploding: read once per block definition) ----
;; transform of an INSERT (entget list ed): (insX insY scaleX scaleY cos sin baseX baseY)
(defun pf:insxf (ed / blk r)
  (setq blk (tblsearch "BLOCK" (cdr (assoc 2 ed)))
        r (cond ((cdr (assoc 50 ed))) (0.0)))
  (list (car (cdr (assoc 10 ed))) (cadr (cdr (assoc 10 ed)))
        (cond ((cdr (assoc 41 ed))) (1.0)) (cond ((cdr (assoc 42 ed))) (1.0))
        (cos r) (sin r)
        (if blk (car (cdr (assoc 10 blk))) 0.0) (if blk (cadr (cdr (assoc 10 blk))) 0.0)))

;; block point p -> outer coordinates with transform x
(defun pf:xpt (p x / dx dy)
  (setq dx (* (- (car p) (nth 6 x)) (nth 2 x))
        dy (* (- (cadr p) (nth 7 x)) (nth 3 x)))
  (list (+ (car x) (- (* dx (nth 4 x)) (* dy (nth 5 x))))
        (+ (cadr x) (* dx (nth 5 x)) (* dy (nth 4 x)))))

(defun pf:xsegs (segs x)
  (mapcar (function (lambda (sg) (list (pf:xpt (car sg) x) (pf:xpt (cadr sg) x)))) segs))

;; grow extents ext (x0 y0 x1 y1, or nil) by point q
(defun pf:extadd (ext q)
  (if ext
    (list (min (car ext) (car q)) (min (cadr ext) (cadr q))
          (max (caddr ext) (car q)) (max (cadddr ext) (cadr q)))
    (list (car q) (cadr q) (car q) (cadr q))))

;; block definition nm -> (long-segments-in-block-coordinates extents xref-flag), cached per run.
;; Only lines at least pf:*lmin* long are kept (a sheet border is long; wiring and text are not).
(setq pf:*defcache* nil pf:*lmin* 0.0)
(defun pf:blkdef (nm depth / key hit blk e ed segs ext xr d x q ne)
  (setq key (strcase nm))
  (cond
    ((setq hit (assoc key pf:*defcache*)) (cdr hit))
    ((> depth 8) (list nil nil nil))
    (T
     (setq blk (tblsearch "BLOCK" nm) segs nil ext nil xr nil)
     (cond
       ((null blk))
       ((= 4 (logand 4 (cdr (assoc 70 blk)))) (setq xr T))          ; xref: can't be read here
       (T
        (setq e (cdr (assoc -2 blk)))                                ; first object in the block
        (while e
          (setq ed (entget e))
          (if (= (cdr (assoc 0 ed)) "INSERT")                        ; nested block
            (progn
              (setq d (pf:blkdef (cdr (assoc 2 ed)) (1+ depth)) x (pf:insxf ed))
              (if (car d) (setq segs (append (pf:xsegs (car d) x) segs)))
              (if (setq ne (cadr d))
                (foreach q (list (list (car ne) (cadr ne)) (list (caddr ne) (cadr ne))
                                 (list (car ne) (cadddr ne)) (list (caddr ne) (cadddr ne)))
                  (setq ext (pf:extadd ext (pf:xpt q x))))))
            (foreach sg (pf:entsegs e)
              (setq ext (pf:extadd (pf:extadd ext (car sg)) (cadr sg)))
              (if (>= (distance (car sg) (cadr sg)) pf:*lmin*) (setq segs (cons sg segs)))))
          (setq e (entnext e)))))
     (setq hit (list segs ext xr))
     (setq pf:*defcache* (cons (cons key hit) pf:*defcache*))
     hit)))

;; T when a block with extents ext and transform x is about as wide or tall as the sheet (w x h)
(defun pf:big (ext x w h / a b r)
  (setq a (abs (* (- (caddr ext) (car ext)) (nth 2 x)))
        b (abs (* (- (cadddr ext) (cadr ext)) (nth 3 x))))
  (if (< (abs (nth 4 x)) 0.1) (setq r a a b b r))                    ; turned 90 degrees
  (or (>= a (* 0.98 w)) (>= b (* 0.98 h))))

;; all straight segments in Model space: loose LINEs / LWPOLYLINEs / POLYLINEs, plus the long ones
;; inside any block (title-block frame) that is at least about as wide or as tall as the sheet (w x h).
;; Big blocks and xrefs are also remembered in pf:*bigins* for the outline-size check.
(setq pf:*bigins* nil)
(defun pf:segs (w h / ss i segs e ed d x)
  (setq pf:*defcache* nil pf:*bigins* nil pf:*lmin* (* 0.3 (min w h)))
  (setq ss (ssget "_X" '((0 . "LINE,LWPOLYLINE,POLYLINE") (410 . "Model"))) i 0 segs nil)
  (setq pf:*nlines* (if ss (sslength ss) 0))
  (if ss
    (repeat (sslength ss)
      (foreach sg (pf:entsegs (ssname ss i))
        (if (>= (distance (car sg) (cadr sg)) pf:*lmin*) (setq segs (cons sg segs))))
      (setq i (1+ i))))
  (setq ss (ssget "_X" '((0 . "INSERT") (410 . "Model"))) i 0)
  (setq pf:*nins* (if ss (sslength ss) 0))
  (if ss
    (repeat (sslength ss)
      (setq e (ssname ss i) i (1+ i) ed (entget e)
            d (pf:blkdef (cdr (assoc 2 ed)) 0) x (pf:insxf ed))
      (cond
        ((caddr d) (setq pf:*bigins* (cons e pf:*bigins*)))
        ((and (cadr d) (pf:big (cadr d) x w h))
         (setq pf:*bigins* (cons e pf:*bigins*))
         (if (car d) (setq segs (append (pf:xsegs (car d) x) segs)))))))
  segs)

;; find qpdf.exe: the QPDF setting, the AutoCAD search path, or any qpdf* folder
;; (up to two levels deep) in Program Files / Program Files (x86) / C:\
(defun pf:qpdf (q / hit root d1 d2 cand c)
  (if (and q (findfile q)) (setq hit (findfile q)))
  (if (not hit) (setq hit (findfile "qpdf.exe")))
  (foreach root '("C:\\Program Files\\" "C:\\Program Files (x86)\\" "C:\\")
    (if (and (not hit) (vl-file-directory-p root))
      (foreach d1 (vl-directory-files root "qpdf*" -1)
        (if (not hit)
          (progn
            (setq cand (list (strcat root d1 "\\bin\\qpdf.exe") (strcat root d1 "\\qpdf.exe")))
            (foreach d2 (vl-remove-if '(lambda (x) (member x '("." ".."))) (vl-directory-files (strcat root d1) nil -1))
              (setq cand (append cand (list (strcat root d1 "\\" d2 "\\bin\\qpdf.exe")))))
            (foreach c cand (if (and (not hit) (findfile c)) (setq hit (findfile c)))))))))
  hit)

;; Yes/No style message box. flags as Windows MessageBox (4 = Yes/No, 5 = Retry/Cancel, 48 = warning
;; icon, 256 = 2nd button default). Returns 6 Yes, 7 No, 4 Retry, 2 Cancel.
(defun pf:ask (msg title flags / ws r)
  (if acet-ui-message
    (acet-ui-message msg title flags)                   ; Express Tools message box (on top of AutoCAD)
    (progn
      (setq ws (vlax-create-object "WScript.Shell"))
      (setq r (vlax-invoke-method ws 'Popup msg 0 title (+ flags 4096)))   ; 4096 = always on top
      (vlax-release-object ws)
      r)))

;; T if file f exists but is locked (open in Adobe Reader etc.): it can't even be renamed
(defun pf:locked (f / tmp)
  (setq tmp (strcat f ".lockcheck"))
  (if (findfile tmp) (vl-file-delete tmp))
  (if (findfile f)
    (if (vl-file-rename f tmp)
      (progn (vl-file-rename tmp f) nil)
      T)))

(defun pf:join (lst sep / r)
  (setq r (car lst))
  (foreach x (cdr lst) (setq r (strcat r sep x)))
  r)

;; merge the page PDFs in 'files' (in order) into 'merged' with qpdf.exe
(defun pf:merge (files merged QPDF / qp cmd ws rc)
  (setq qp (pf:qpdf QPDF))
          (cond
            ((null files) (princ "\nNo pages to merge."))
            ((null qp)
             (princ "\nMerged PDF NOT made: qpdf.exe not found. Unzip qpdf into C:\\Program Files\\qpdf (see notes at top of this file)."))
            ((and (findfile merged) (not (vl-file-delete merged)))
             (princ (strcat "\nMerged PDF NOT made: could not replace " merged
                            " - it is probably open in a PDF viewer. Close it and type PDFMERGE (merges only, no re-plotting).")))
            (T
             (setq cmd (strcat "\"" qp "\" --empty --pages"))
             (foreach f files (setq cmd (strcat cmd " \"" f "\"")))
             (setq cmd (strcat cmd " -- \"" merged "\""))
             (setq ws (vlax-create-object "WScript.Shell"))
             (setq rc (vl-catch-all-apply 'vlax-invoke-method (list ws 'Run cmd 0 :vlax-true)))
             (vlax-release-object ws)
             (if (findfile merged)
               (princ (strcat "\nMerged " (itoa (length files)) " pages -> " merged))
               (princ (strcat "\nMerged PDF NOT created: " merged
                              " (is it open in a PDF viewer? close it and type PDFMERGE)"))))))

;; plot one sheet c = (x0 y0 x1 y1) to file f with the -PLOT command; returns T when the PDF was created
(defun pf:plot1 (c f n PAPER CTB ROT / pad a b)
  (setq pad (* 0.005 (- (caddr c) (car c)))   ; small margin so edge lines are never clipped
        a (trans (list (- (car c) pad) (- (cadr c) pad)) 0 1)
        b (trans (list (+ (caddr c) pad) (+ (cadddr c) pad)) 0 1))
  (if (findfile f) (vl-file-delete f))
  ;; same answers you give in the Plot dialog: DWG To PDF, A4, Window, Fit, Center
  (command "_.-PLOT" "_Y" "Model" "DWG To PDF.pc3" PAPER "_M"
           (if (= ROT 1) "_P" "_L") "_N" "_W"
           (strcat (rtos (car a) 2 6) "," (rtos (cadr a) 2 6))
           (strcat (rtos (car b) 2 6) "," (rtos (cadr b) 2 6))
           "_F" "_C" "_Y" CTB "_Y" "_A" f "_N" "_Y")
  ;; answer any extra prompt with its default so the next sheet starts clean
  (while (> (getvar "CMDACTIVE") 0) (command ""))
  (princ (strcat "\n  Sheet " (itoa n) (if (findfile f) " OK " " NOT CREATED ") "window " (rtos (car a) 2 0) "," (rtos (cadr a) 2 0)
                 " to " (rtos (car b) 2 0) "," (rtos (cadr b) 2 0) "  -> " f))
  (if (findfile f) T nil))

;; folders for this drawing. Returns (pages-folder merged-pdf-path).
;;   normal:        ...\PAGES\1.pdf ...                 merged  ...\PDF\<drawing>.pdf
;;   customer copy: ...\PAGES\CUSTOMER COPY\1.pdf ...   merged  ...\PDF\<drawing>_CUSTOMER COPY.pdf
(defun pf:paths (CUST quiet / base proj pg pdfdir merged)
  (setq base   (getvar "DWGPREFIX")
        proj   (vl-filename-directory (substr base 1 (1- (strlen base))))
        pg     (strcat proj "\\PAGES")
        pdfdir (strcat proj "\\PDF"))
  (if (vl-file-directory-p pg)
    (setq base (strcat pg "\\"))
    (if (not quiet) (princ (strcat "\nNo PAGES folder found at " pg " - saving pages next to the drawing instead."))))
  (setq merged (strcat (if (vl-file-directory-p pdfdir) (strcat pdfdir "\\") base)
                       (vl-filename-base (getvar "DWGNAME"))
                       (cond ((= (type CUST) 'STR) (strcat "_" CUST)) (CUST CUSTNAME) (T ""))
                       ".pdf"))
  (if CUST
    (progn
      (setq base (strcat base (if (= (type CUST) 'STR) CUST "CUSTOMER COPY")))
      (if (not (vl-file-directory-p base)) (vl-mkdir base))
      (setq base (strcat base "\\"))))
  (list base merged))

(setq CUSTNAME "_CUSTOMER COPY")   ; added to the drawing name for the customer copy merged PDF

(defun c:PLOTFRAMES ()  (pf:run nil))
(defun c:AUTOPDF ()     (pf:run nil))
(defun c:PDFCUST ()     (pf:run T))
(defun c:PDFVER (/ nm)  (if (setq nm (pf:setname)) (pf:run nm)))

;; PDFVER / PDFVERMERGE: any other named set of sheets, e.g. "VERSION 2"
;;   pages -> PAGES\<name>\1.pdf ...   merged -> PDF\<drawing>_<name>.pdf
(setq pf:*lastset* nil)
(defun pf:setname (/ nm bad)
  (setq nm (getstring T (strcat "\nName for this set of sheets (e.g. VERSION 2)"
                                (if pf:*lastset* (strcat " <" pf:*lastset* ">") "") ": ")))
  (if (and (= nm "") pf:*lastset*) (setq nm pf:*lastset*))
  ;; remove characters Windows does not allow in file names
  (foreach bad '("\\" "/" ":" "*" "?" "\"" "<" ">" "|")
    (while (vl-string-search bad nm) (setq nm (vl-string-subst "" bad nm))))
  (setq nm (vl-string-trim " ." nm))
  (if (= nm "")
    (progn (princ "\nNo name given - cancelled.") nil)
    (setq pf:*lastset* nm)))

(defun pf:run (CUST / PAPER CTB ROT oldosm oldcmd p1 p2 x0 y0 w h tol segs hs vs s a b cand lst n f
                       base doc lay plt oldbg cnt c pg ex proj pdfdir merged qp files cmd ws rc QPDF pad lk skipped failed still go k
                       ss i o mn mx t0)
  ;; ---- settings -----------------------------------------------------------
  (setq PAPER "ISO full bleed A4 (297.00 x 210.00 MM)") ; A3: "ISO full bleed A3 (420.00 x 297.00 MM)"
  (setq CTB   "acad.ctb")                                ; black & white: "monochrome.ctb"
  (setq ROT   0)                                         ; 0 = landscape; use 1 if pages come out sideways
  (setq QPDF  nil)  ; nil = find qpdf.exe automatically; or e.g. "C:\\Program Files\\qpdf\\bin\\qpdf.exe"
  ;; -------------------------------------------------------------------------
  (setvar "TILEMODE" 1)
  (setq p1 (getpoint "\nClick one OUTER corner of any sheet: "))
  (if p1 (setq p2 (getcorner p1 "\nClick the opposite OUTER corner: ")))
  (if (not (and p1 p2))
    (princ "\nCancelled.")
    (progn
      (setq p1 (trans p1 1 0) p2 (trans p2 1 0)
            w (abs (- (car p2) (car p1))) h (abs (- (cadr p2) (cadr p1)))
            tol (* 0.01 w))
      ;; horizontal segments as long as the sheet is wide, vertical ones as tall as it is high
      (princ "\nLooking for sheets ...")
      (setq t0 (getvar "MILLISECS"))
      (setq segs (pf:segs w h) hs nil vs nil)
      (foreach s segs
        (setq a (car s) b (cadr s))
        (cond
          ((and (equal (cadr a) (cadr b) tol) (equal (abs (- (car b) (car a))) w tol))
           (setq hs (cons (list (min (car a) (car b)) (cadr a) (abs (- (car b) (car a)))) hs)))
          ((and (equal (car a) (car b) tol) (equal (abs (- (cadr b) (cadr a))) h tol))
           (setq vs (cons (list (car a) (min (cadr a) (cadr b)) (abs (- (cadr b) (cadr a)))) vs)))))
      ;; candidate bottom-left corners from every edge found
      (setq cand nil)
      (foreach s hs (setq cand (cons (list (car s) (cadr s)) cand) cand (cons (list (car s) (- (cadr s) h)) cand)))
      (foreach s vs (setq cand (cons (list (car s) (cadr s)) cand) cand (cons (list (- (car s) w) (cadr s)) cand)))
      (setq lst nil)
      (foreach c cand
        (if (not (pf:near c lst tol))
          (progn
            (setq cnt 0)
            (if (pf:near c hs tol) (setq cnt (1+ cnt)))                                   ; bottom
            (if (pf:near (list (car c) (+ (cadr c) h)) hs tol) (setq cnt (1+ cnt)))       ; top
            (if (pf:near c vs tol) (setq cnt (1+ cnt)))                                   ; left
            (if (pf:near (list (+ (car c) w) (cadr c)) vs tol) (setq cnt (1+ cnt)))       ; right
            (if (>= cnt 3) (setq lst (cons c lst))))))
      ;; measure each sheet's REAL border from its own lines (not from the two clicks),
      ;; so a slightly inaccurate click or a slightly bigger sheet never cuts the outer lines.
      ;; each sheet becomes (x0 y0 x1 y1)
      (setq lst (mapcar (function (lambda (c / bt tp lf rt)
                  (setq bt (pf:find c hs tol)
                        tp (pf:find (list (car c) (+ (cadr c) h)) hs tol)
                        lf (pf:find c vs tol)
                        rt (pf:find (list (+ (car c) w) (cadr c)) vs tol))
                  (list (cond (lf (car lf)) (bt (car bt)) (tp (car tp)) (T (car c)))
                        (cond (bt (cadr bt)) (lf (cadr lf)) (rt (cadr rt)) (T (cadr c)))
                        (cond (rt (car rt)) (bt (+ (car bt) (caddr bt))) (tp (+ (car tp) (caddr tp))) (T (+ (car c) w)))
                        (cond (tp (cadr tp)) (lf (+ (cadr lf) (caddr lf))) (rt (+ (cadr rt) (caddr rt))) (T (+ (cadr c) h))))))
                lst))
      ;; also block frames that could not be read line by line (xref):
      ;; a big block whose outline is the same size as the clicked sheet
      (foreach e pf:*bigins*
          (setq o (vlax-ename->vla-object e))
          (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-GetBoundingBox (list o 'mn 'mx))))
            (progn
              (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
              (if (and (equal (- (car mx) (car mn)) w tol)
                       (equal (- (cadr mx) (cadr mn)) h tol)
                       (not (pf:near mn lst tol)))
                (setq lst (cons (list (car mn) (cadr mn) (car mx) (cadr mx)) lst))))))
      (setq lst (vl-sort lst
                  (function (lambda (p q)
                    (if (equal (cadr p) (cadr q) (* 0.5 h))
                      (< (car p) (car q))
                      (> (cadr p) (cadr q)))))))
      (princ (strcat "\nSheet size " (rtos w 2 0) " x " (rtos h 2 0) ".  Found "
                     (itoa (length lst)) " sheets in the whole drawing."))
      (princ (strcat "\n(Read " (itoa pf:*nlines*) " lines/polylines and " (itoa pf:*nins*) " blocks ("
                     (itoa (length pf:*defcache*)) " kinds, " (itoa (length pf:*bigins*)) " sheet-sized) in "
                     (rtos (/ (- (getvar "MILLISECS") t0) 1000.0) 2 1) " s)"))
      ;; keep only the sheets inside a window the user drags around them
      (setq a (getpoint "\nNow drag a window around the sheets you want to plot - first corner (Enter = all): "))
      (if a
        (progn
          (setq b (getcorner a "\nOther corner: ")
                a (trans a 1 0) b (trans b 1 0))
          (setq lst (vl-remove-if-not
                      (function (lambda (c)
                        (and (>= (car c) (- (min (car a) (car b)) tol))
                             (>= (cadr c) (- (min (cadr a) (cadr b)) tol))
                             (<= (caddr c) (+ (max (car a) (car b)) tol))
                             (<= (cadddr c) (+ (max (cadr a) (cadr b)) tol)))))
                      lst))))
      ;; show what will be plotted (temporary yellow boxes) and ask before plotting
      (redraw)
      (foreach c lst
        (setq a (trans (list (car c) (cadr c)) 0 1) b (trans (list (caddr c) (cadddr c)) 0 1))
        (grvecs (list 2 a (list (car b) (cadr a))
                      2 (list (car b) (cadr a)) b
                      2 b (list (car a) (cadr b))
                      2 (list (car a) (cadr b)) a)))
      (initget "Yes No")
      (if (= "No" (getkword (strcat "\nPlot these " (itoa (length lst)) " sheets (yellow boxes)? [Yes/No] <Yes>: ")))
        (setq lst nil))
      (redraw)
      ;; PDFs go into the PAGES folder that sits beside the DWG folder:
      ;;   ...\Project\DWG\drawing.dwg  ->  ...\Project\PAGES\1.pdf, 2.pdf ...
      ;; No new folder is made. If there is no PAGES folder, they go next to the drawing.
      ;; merged file: PDF\<drawing name>.pdf  (or next to the pages if there is no PDF folder)
      ;; customer copy: PAGES\CUSTOMER COPY\ and PDF\<drawing name>_CUSTOMER COPY.pdf
      (setq base (pf:paths CUST nil) merged (cadr base) base (car base))
      (if CUST (princ (strcat "\n" (if (= (type CUST) 'STR) CUST "CUSTOMER COPY") ": pages -> " base "   merged -> " merged)))
      ;; ---- ask ONCE (pop-up window) before replacing PDFs that already exist ----
      (if lst
        (progn
          (setq n 0 ex 0 files nil)
          (repeat (length lst)
            (setq n (1+ n) f (strcat base (itoa n) ".pdf"))
            (if (findfile f) (setq ex (1+ ex) files (cons f files))))
          (if (findfile merged) (setq ex (1+ ex) files (cons merged files)))
          (if (and (> ex 0)
                   (/= 6 (pf:ask (strcat (itoa ex) " of these PDFs already exist:\n\n"
                                         "  Pages:   " base "1.pdf, 2.pdf ...\n"
                                         "  Merged:  " merged "\n\n"
                                         "Replace them all?\n(No = stop, nothing is changed)")
                                 "PLOTFRAMES - replace PDFs?" (+ 4 48 256))))     ; Yes/No, default No
            (progn (setq lst nil) (princ "\nStopped - existing PDFs were not touched.")))
          ))
      (if lst
        (progn
          (setq oldbg (getvar "BACKGROUNDPLOT") oldosm (getvar "OSMODE") oldcmd (getvar "CMDECHO"))
          (setvar "BACKGROUNDPLOT" 0) (setvar "OSMODE" 0) (setvar "CMDECHO" 1)
          ;; plot every sheet; a page whose PDF is open in a viewer (locked) is SKIPPED, the rest are saved
          (setq n 0 skipped nil failed nil)
          (foreach c lst
            (setq n (1+ n) f (strcat base (itoa n) ".pdf"))
            (cond
              ((pf:locked f)
               (setq skipped (append skipped (list (list n c f))))
               (princ (strcat "\n  Sheet " (itoa n) " SKIPPED - " f " is open in another program")))
              ((not (pf:plot1 c f n PAPER CTB ROT))
               (setq failed (append failed (list n))))))
          ;; skipped pages: close them and Retry to plot just those pages, or Cancel to leave them
          (setq go T)
          (while (and skipped go)
            (if (= 4 (pf:ask (strcat "These pages are open in another program and were NOT updated:\n\n  "
                                     (pf:join (mapcar 'caddr skipped) "\n  ")
                                     "\n\nClose them, then click Retry to plot just these pages now."
                                     "\n(Cancel = leave them as they are - the merged PDF will NOT be made)")
                             "PLOTFRAMES - pages not updated" (+ 5 48)))
              (progn
                (setq still nil)
                (foreach k skipped
                  (cond
                    ((pf:locked (caddr k)) (setq still (append still (list k))))
                    ((not (pf:plot1 (cadr k) (caddr k) (car k) PAPER CTB ROT))
                     (setq failed (append failed (list (car k)))))))
                (setq skipped still))
              (setq go nil)))
          (setvar "OSMODE" oldosm) (setvar "CMDECHO" oldcmd)
          (setvar "BACKGROUNDPLOT" oldbg)
          (princ (strcat "\nDone: " (itoa (- n (length skipped) (length failed))) " of " (itoa n) " PDFs saved in " base))
          ;; ---- merge 1.pdf, 2.pdf ... only when EVERY page was updated ----
          (cond
            (skipped
             (princ (strcat "\nMerged PDF NOT made: page(s) " (pf:join (mapcar '(lambda (k) (itoa (car k))) skipped) ", ")
                            " were open and not updated. Close them and run AUTOPDF again.")))
            (failed
             (princ (strcat "\nMerged PDF NOT made: page(s) " (pf:join (mapcar 'itoa failed) ", ")
                            " could not be created. Check the messages above.")))
            (T
             (setq files nil n 0)
             (repeat (length lst)
               (setq n (1+ n) files (append files (list (strcat base (itoa n) ".pdf")))))
             (setq go T)
             (while (and go (pf:locked merged))
               (if (/= 4 (pf:ask (strcat merged "\n\nis open in another program, so it can't be replaced.\n"
                                         "Close it, then click Retry.\n(Cancel = skip merging - you can type PDFMERGE later)")
                                 "PLOTFRAMES - close merged PDF" (+ 5 48)))
                 (setq go nil)))
             (if go
               (pf:merge files merged QPDF)
               (princ "\nMerged PDF not made - close it and type PDFMERGE."))))))))
  (princ))


;; PDFMERGE - merge WHATEVER PDFs are in PAGES (1.pdf, 2.pdf ... in number order) into PDF\<drawing>.pdf,
;; without plotting again. Handy when the merge was skipped because the merged PDF was open.
;; page number of a file name like "12.pdf" (nil if the name is not just a number)
(defun pf:num (nm / b)
  (setq b (vl-filename-base nm))
  (if (and (wcmatch b "#*") (= (itoa (atoi b)) b)) (atoi b)))

(defun c:PDFMERGE ()     (pf:mergecmd nil))
(defun c:PDFCUSTMERGE () (pf:mergecmd T))
(defun c:PDFVERMERGE (/ nm) (if (setq nm (pf:setname)) (pf:mergecmd nm)))

(defun pf:mergecmd (CUST / QPDF base merged n f files)
  (setq QPDF nil)   ; same setting as in PLOTFRAMES
  (setq base (pf:paths CUST T) merged (cadr base) base (car base) files nil)
  ;; every PDF in PAGES: 1.pdf, 2.pdf ... 10.pdf in number order, then any other names A-Z
  (foreach f (vl-directory-files base "*.pdf" 1)
    (if (/= (strcase (strcat base f)) (strcase merged)) (setq files (cons f files))))
  (setq files (vl-sort files
                (function (lambda (p q / np nq)
                  (setq np (pf:num p) nq (pf:num q))
                  (cond ((and np nq) (< np nq))
                        (np T)
                        (nq nil)
                        (T (< (strcase p) (strcase q))))))))
  (setq files (mapcar (function (lambda (f) (strcat base f))) files))
  (if files (princ (strcat "\nMerging " (itoa (length files)) " PDFs from " base ": "
                           (pf:join (mapcar 'vl-filename-base files) ", "))))
  (cond
    ((null files) (princ (strcat "\nNo PDFs found in " base)))
    ((and (findfile merged)
          (/= 6 (pf:ask (strcat merged "\nalready exists.\n\nReplace it with the " (itoa (length files))
                                " PDFs from\n" base " ?\n(No = stop, nothing is changed)")
                        "PDFMERGE - replace PDF?" (+ 4 48 256))))
     (princ "\nStopped - merged PDF not touched."))
    (T
     (while (and files (pf:locked merged))
       (if (/= 4 (pf:ask (strcat merged "\n\nis open in another program. Close it, then click Retry.\n(Cancel = stop)")
                         "PDFMERGE - close open PDF" (+ 5 48)))
         (setq files nil)))
     (if files (pf:merge files merged QPDF) (princ "\nStopped."))))
  (princ))
(princ "\nPLOTFRAMES v23 loaded (line, polyline and block frames). AUTOPDF / PDFMERGE = normal set.  PDFCUST / PDFCUSTMERGE = customer copy.  PDFVER / PDFVERMERGE = any named version.")
(princ)
