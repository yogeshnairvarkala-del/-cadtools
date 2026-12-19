;;; RECTCOORD_CLOCKWISE.lsp - AutoCAD for Windows (Visual LISP / ActiveX)
;;; Command: RECTCOORD
;;; Marks four corners of selected convex outlines, with red bubbles
;;; outside each rectangle and red leaders back to the exact WCS point.
(vl-load-com)

(defun rc:sub (a b) (mapcar '- a b))
(defun rc:add (a b) (mapcar '+ a b))
(defun rc:mul (a s) (mapcar '(lambda (x) (* x s)) a))
(defun rc:unit (v / d)
  (setq d (distance '(0.0 0.0 0.0) v))
  (if (> d 1e-10) (rc:mul v (/ 1.0 d))))
(defun rc:dot (a b) (apply '+ (mapcar '* a b)))
(defun rc:mid (pts) (rc:mul (apply 'mapcar (cons '+ pts)) 0.25))
(defun rc:pt (p) (vlax-3d-point p))

(defun rc:cross2 (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))

(defun rc:quad (pts / i p q a b turn sign area valid)
  ;; Accept any convex, planar, four-corner outline, not just right angles.
  (if (= (length pts) 4)
    (progn
      (setq i 0 sign nil area 0.0 valid T)
      (repeat 4
        (setq p (nth i pts) q (nth (rem (1+ i) 4) pts)
              a (rc:unit (rc:sub p (nth (rem (+ i 3) 4) pts)))
              b (rc:unit (rc:sub q p)))
        (if (or (not a) (not b)
                (not (equal (caddr p) (caddr (car pts)) 1e-6)))
          (setq valid nil)
          (progn
            (setq turn (rc:cross2 a b))
            (if (< (abs turn) 1e-10) (setq valid nil)
              (if sign (if (< (* sign turn) 0.0) (setq valid nil))
                (setq sign turn)))))
        (setq area (+ area (rc:cross2 (rc:sub p (car pts)) (rc:sub q (car pts))))
              i (1+ i)))
      (if (and valid (> (abs area) 1e-10))
        (if (> area 0.0) (cons (car pts) (reverse (cdr pts))) pts)))))

(defun rc:rectangle (e / ed typ flags obj endp pts i valid closed)
  (setq ed (entget e) typ (cdr (assoc 0 ed)) flags (cdr (assoc 70 ed)))
  (if (and (member typ '("LWPOLYLINE" "POLYLINE")) flags
           (or (= typ "LWPOLYLINE") (= 0 (logand flags 126))))
    (progn
      (setq obj (vlax-ename->vla-object e)
            endp (vlax-curve-getEndParam e)
            closed (vlax-curve-isClosed e))
      ;; Also accept an open polyline whose fifth vertex repeats the first.
      (if (and (equal endp 4.0 1e-8)
               (or closed (equal (vlax-curve-getStartPoint e)
                                 (vlax-curve-getEndPoint e) 1e-6)))
        (progn
          (setq i 0 pts nil valid T)
          (repeat 4
            (setq pts (append pts (list (vlax-curve-getPointAtParam e i))))
            (if (not (equal (vla-GetBulge obj i) 0.0 1e-9)) (setq valid nil))
            (setq i (1+ i)))
          (if valid (rc:quad pts)))))))

(defun rc:touch (edge pts / hit p)
  (foreach p pts
    (if (or (equal p (car edge) 1e-6)
            (equal p (cadr edge) 1e-6)) (setq hit T)))
  hit)

(defun rc:linequad (edges / first start cur pts matches ed nxt valid)
  ;; Accept an isolated closed loop of exactly four straight LINE entities.
  (if (= (length edges) 4)
    (progn
      (setq first (car edges) edges (cdr edges)
            start (car first) cur (cadr first)
            pts (list start cur) valid T)
      (while (and valid edges)
        (setq matches nil)
        (foreach ed edges
          (if (rc:touch ed (list cur)) (setq matches (cons ed matches))))
        (if (/= (length matches) 1)
          (setq valid nil)
          (progn
            (setq ed (car matches)
                  nxt (if (equal cur (car ed) 1e-6) (cadr ed) (car ed))
                  edges (vl-remove ed edges))
            (if edges (setq pts (append pts (list nxt))))
            (setq cur nxt))))
      (if (and valid (equal cur start 1e-6)) (rc:quad pts)))))

(defun rc:linegroups (edges / grp pts changed remain ed result quad bad)
  ;; Collect connected components; reject ambiguous or incomplete linework.
  (setq bad 0)
  (while edges
    (setq grp (list (car edges)) pts (car edges)
          edges (cdr edges) changed T)
    (while changed
      (setq changed nil remain nil)
      (foreach ed edges
        (if (rc:touch ed pts)
          (setq grp (cons ed grp) pts (append pts ed) changed T)
          (setq remain (cons ed remain))))
      (setq edges (reverse remain)))
    (if (setq quad (rc:linequad grp))
      (setq result (cons quad result))
      (setq bad (1+ bad))))
  (list (reverse result) bad))

;; Route entire rectangles, rather than sorting individual corners globally.
;; DCS is used for ordering only; table coordinates remain WCS.
(defun rc:x-less (a b / pa pb)
  (setq pa (car a) pb (car b))
  (cond ((/= (car pa) (car pb)) (< (car pa) (car pb)))
        ((/= (cadr pa) (cadr pb)) (> (cadr pa) (cadr pb)))
        (T (< (cadr a) (cadr b)))))

(defun rc:global-order (rows / keyed idx rr)
  (setq idx 0 keyed nil)
  (foreach rr rows
    (setq keyed (cons (list (trans (car rr) 0 2) idx rr) keyed)
          idx (1+ idx)))
  (mapcar 'caddr (vl-sort keyed 'rc:x-less)))

(defun rc:screen-center (poly / q)
  (setq q (trans (rc:mid poly) 0 2))
  (list (car q) (cadr q) 0.0))

(defun rc:left-key (poly / q xx yy pnt)
  (foreach pnt poly
    (setq q (trans pnt 0 2))
    (if (or (null xx) (< (car q) xx)
            (and (= (car q) xx) (> (cadr q) yy)))
      (setq xx (car q) yy (cadr q))))
  (list xx yy 0.0))

;; Clockwise angular sweep around the average of selected shape centers.
;; Start with the screen-leftmost outline, then follow the perimeter clockwise.
(defun rc:score-less (a b)
  (cond ((null a) nil)
        ((< (car a) (car b)) T)
        ((> (car a) (car b)) nil)
        (T (rc:score-less (cdr a) (cdr b)))))

(defun rc:clockwise-route (polys / poly q ctr n first firstkey key a0 a sweep keyed idx)
  (setq ctr '(0.0 0.0 0.0) n (length polys) idx 0)
  (foreach poly polys
    (setq ctr (rc:add ctr (rc:screen-center poly))
          key (rc:left-key poly))
    (if (or (null firstkey) (< (car key) (car firstkey))
            (and (= (car key) (car firstkey)) (> (cadr key) (cadr firstkey))))
      (setq first poly firstkey key)))
  (if (> n 0)
    (progn
      (setq ctr (rc:mul ctr (/ 1.0 n))
            q (rc:sub (rc:screen-center first) ctr)
            a0 (atan (cadr q) (car q)))
      (foreach poly polys
        (if (not (equal poly first))
          (progn
            (setq q (rc:sub (rc:screen-center poly) ctr)
                  a (atan (cadr q) (car q))
                  sweep (- a0 a))
            (while (< sweep 0.0) (setq sweep (+ sweep (* 2.0 pi))))
            (while (>= sweep (* 2.0 pi)) (setq sweep (- sweep (* 2.0 pi))))
            (setq keyed (cons (list (list sweep (distance ctr (rc:screen-center poly)) idx) poly) keyed))))
        (setq idx (1+ idx)))
      (cons first (mapcar 'cadr (vl-sort keyed '(lambda (a b) (rc:score-less (car a) (car b)))))))))

(defun rc:route-rows (ordered / rows localrows poly j p rr)
  ;; Finish all four corners before moving to the next rectangle.
  ;; Shared vertices are given one point ID only.
  (foreach poly ordered
    (setq localrows nil j 0)
    (repeat 4
      (setq p (nth j poly)
            localrows (cons (list p (nth (rem (+ j 3) 4) poly)
                                 (nth (rem (1+ j) 4) poly)) localrows)
            j (1+ j)))
    (foreach rr (rc:global-order (reverse localrows))
      (if (not (vl-some '(lambda (old) (equal (car rr) (car old) 1e-6)) rows))
        (setq rows (cons rr rows)))))
  (reverse rows))

(defun rc:fmt (x n / s pos)
  ;; Fixed decimal places, even when DIMZIN suppresses trailing zeros.
  (setq s (rtos x 2 n))
  (if (= (substr s 1 1) ".") (setq s (strcat "0" s)))
  (if (= (substr s 1 2) "-.") (setq s (strcat "-0" (substr s 2))))
  (if (> n 0)
    (progn
      (setq pos (vl-string-search "." s))
      (if (null pos) (setq s (strcat s ".") pos (1- (strlen s))))
      (while (< (- (strlen s) pos 1) n) (setq s (strcat s "0")))))
  s)

(defun rc:segdist (p a b / v f len2)
  ;; XY distance to finite segment, independent of elevation.
  (setq p (list (car p) (cadr p) 0.0)
        a (list (car a) (cadr a) 0.0)
        b (list (car b) (cadr b) 0.0)
        v (rc:sub b a) len2 (rc:dot v v))
  (setq f (if (> len2 1e-20)
            (max 0.0 (min 1.0 (/ (rc:dot (rc:sub p a) v) len2))) 0.0))
  (distance p (rc:add a (rc:mul v f))))

(defun rc:xy (p) (list (car p) (cadr p) 0.0))

(defun rc:inside (p pts / i a b ok)
  ;; All input quadrilaterals are clockwise.
  (setq i 0 ok T)
  (repeat 4
    (setq a (nth i pts) b (nth (rem (1+ i) 4) pts))
    (if (> (rc:cross2 (rc:sub b a) (rc:sub p a)) 1e-8)
      (setq ok nil))
    (setq i (1+ i)))
  ok)

(defun rc:free (cen r p tip placed outlines pad strict / ok old q rad poly i)
  (setq ok T)
  (foreach old placed
    (setq q (car old) rad (cadr old))
    (if (or (< (distance (rc:xy cen) (rc:xy q)) (+ r rad pad))
            (< (rc:segdist cen (nth 2 old) (nth 3 old)) (+ r pad))
            (< (rc:segdist q p tip) (+ rad pad)))
      (setq ok nil))
    (if (and strict (inters (rc:xy p) (rc:xy tip)
                            (rc:xy (nth 2 old)) (rc:xy (nth 3 old)) T))
      (setq ok nil)))
  (foreach poly outlines
    (if (rc:inside cen poly) (setq ok nil))
    (setq i 0)
    (repeat 4
      (if (< (rc:segdist cen (nth i poly) (nth (rem (1+ i) 4) poly)) (+ r pad))
        (setq ok nil))
      (setq i (1+ i))))
  ok)

(defun rc:bubble (sp p prev next label h gap placed outlines / u v n1 n2 dir cen tip cir ln tx d r lo hi dx dy base ang a ca sa trial proj offset step ring found strict pass)
  ;; Compact circle, fitted around actual text extents.
  (setq tx (vla-AddText sp label (rc:pt p) h))
  (vla-put-Color tx 1)
  (vla-put-Alignment tx 10)
  (vla-put-TextAlignmentPoint tx (rc:pt p))
  (vla-Update tx)
  (vla-GetBoundingBox tx 'lo 'hi)
  (setq lo (vlax-safearray->list lo) hi (vlax-safearray->list hi)
        dx (max (abs (- (car lo) (car p))) (abs (- (car hi) (car p))))
        dy (max (abs (- (cadr lo) (cadr p))) (abs (- (cadr hi) (cadr p))))
        r (+ 0.25 (sqrt (+ (* dx dx) (* dy dy)))))
  (setq u (rc:unit (rc:sub p prev)) v (rc:unit (rc:sub next p))
        n1 (list (- (cadr u)) (car u) 0.0)
        n2 (list (- (cadr v)) (car v) 0.0)
        base (rc:unit (rc:add n1 n2))
        step (max 2.0 (* 2.0 r))
        pass 0 found nil)
  ;; Try the outward bisector first, then nearby angles and longer leaders.
  ;; Second pass permits leader crossings, but never bubble/leader overlap.
  (while (and (not found) (< pass 2))
    (setq ring 0 strict (= pass 0))
    (while (and (not found) (< ring (if strict 24 160)))
      (foreach ang '(0.0 15.0 -15.0 30.0 -30.0 45.0 -45.0 60.0 -60.0 75.0 -75.0)
        (if (not found)
          (progn
            (setq a (* pi (/ ang 180.0)) ca (cos a) sa (sin a)
                  dir (list (- (* ca (car base)) (* sa (cadr base)))
                            (+ (* sa (car base)) (* ca (cadr base))) 0.0)
                  proj (min (rc:dot dir n1) (rc:dot dir n2)))
            (if (> proj 1e-8)
              (progn
                (setq d (+ (max (/ (+ r 0.25) proj) (+ r gap)) (* ring step))
                      cen (rc:add p (rc:mul dir d))
                      tip (rc:sub cen (rc:mul dir r)))
                (if (rc:free cen r p tip placed outlines 0.75 strict)
                  (setq found T)))))))
      (setq ring (1+ ring)))
    (setq pass (1+ pass)))
  (if found
    (progn
      (vla-put-TextAlignmentPoint tx (rc:pt cen))
      (setq ln (vla-AddLine sp (rc:pt p) (rc:pt tip)))
      (vla-put-Color ln 1)
      (setq cir (vla-AddCircle sp (rc:pt cen) r))
      (vla-put-Color cir 1)
      (list cen r p tip))
    (progn (vla-Delete tx) nil)))

(defun rc:run (/ *error* doc sp ss i e pts recs skipped rows p prev next
                     j found k h th prec ins gap label tbl row maxlen maxcoord
                     undo oldzin rr lines groups ed placed bubble missed
                     ordered)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        sp (if (= (getvar "CVPORT") 1) (vla-get-PaperSpace doc) (vla-get-ModelSpace doc)))
  (defun *error* (msg)
    (if oldzin (setvar "DIMZIN" oldzin))
    (if undo (progn (vla-EndUndoMark doc) (setq undo nil)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*")))
      (princ (strcat "\nRECTCOORD error: " msg " (UNDO removes changes.)")))
    (princ))
  (setq skipped 0 recs nil rows nil lines nil)
  (prompt "\nSelect all four-corner shapes (polylines or separate lines): ")
  (if (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE,LINE"))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) ed (entget e))
        (if (= (cdr (assoc 0 ed)) "LINE")
          (setq lines (cons (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed))) lines))
          (progn
            (setq pts (vl-catch-all-apply 'rc:rectangle (list e)))
            (if (and pts (not (vl-catch-all-error-p pts)))
              (setq recs (cons pts recs))
              (setq skipped (1+ skipped)))))
        (setq i (1+ i)))
      (setq groups (rc:linegroups (reverse lines))
            recs (append (reverse recs) (car groups))
            skipped (+ skipped (cadr groups)))))
      (if recs
        (progn
          (setq ordered (rc:clockwise-route recs))
          (setq rows (rc:route-rows ordered))
          ;; Fixed drawing-unit heights: point labels 2.75, table text 2.0.
          (setq h 2.75 th 2.0 gap 4.0 prec 3)
          (if (and rows (setq ins (getpoint "\nPick coordinate table insertion point: ")))
            (progn
              (setq ins (trans ins 1 0) oldzin (getvar "DIMZIN"))
              (setvar "DIMZIN" 0)
              (vla-StartUndoMark doc) (setq undo T)
              (setq maxlen (strlen (strcat "P" (itoa (length rows))))
                    maxcoord 12 k 1 placed nil missed nil)
              (foreach rr rows
                (setq p (car rr) label (strcat "P" (itoa k)))
                (setq bubble (rc:bubble sp p (cadr rr) (caddr rr) label h gap placed recs))
                (if bubble (setq placed (cons bubble placed))
                  (setq missed (cons label missed)))
                (setq maxcoord (max maxcoord (strlen (rc:fmt (car p) prec))
                                      (strlen (rc:fmt (cadr p) prec))) k (1+ k)))
              (setq tbl (vla-AddTable sp (rc:pt ins) (+ (length rows) 2) 3
                                      (* th 2.0) (* th (+ 3.0 (* 0.85 maxcoord)))))
              (vla-put-RegenerateTableSuppressed tbl :vlax-true)
              (vla-put-TitleSuppressed tbl :vlax-false)
              (vla-put-HeaderSuppressed tbl :vlax-false)
              (vla-SetTextHeight tbl 1 th)
              (vla-SetTextHeight tbl 2 th)
              (vla-SetTextHeight tbl 4 th)
              (vla-SetColumnWidth tbl 0 (* th (max 7.0 (+ 3.0 maxlen))))
              (vla-SetText tbl 0 0 "COORDINATE TABLE")
              (vla-SetText tbl 1 0 "POINT ID")
              (vla-SetText tbl 1 1 "X COORDINATE")
              (vla-SetText tbl 1 2 "Y COORDINATE")
              (setq row 2 k 1)
              (foreach rr rows
                (setq p (car rr))
                (vla-SetText tbl row 0 (strcat "P" (itoa k)))
                (vla-SetText tbl row 1 (rc:fmt (car p) prec))
                (vla-SetText tbl row 2 (rc:fmt (cadr p) prec))
                (setq row (1+ row) k (1+ k)))
              (vla-put-RegenerateTableSuppressed tbl :vlax-false)
              (vla-Update tbl)
              (setvar "DIMZIN" oldzin) (setq oldzin nil)
              (vla-EndUndoMark doc) (setq undo nil)
              (if missed (princ (strcat "\nWARNING: No clear bubble position for " (vl-princ-to-string (reverse missed)) ". Coordinates remain in table.")))
              (princ (strcat "\nCreated " (itoa (length placed)) " point labels and coordinate table."
                             " Skipped invalid outlines: " (itoa skipped) ".")))
            (prompt "\nCancelled; no drawing changes made.")))
        (prompt "\nNo valid four-corner outlines found. Join touching or incomplete linework with PEDIT first."))
  (princ))

(defun c:RECTCOORD () (rc:run))
(defun c:RECTCOORD21 () (rc:run))
(defun c:RECTCOORDCW () (rc:run))
(princ "\nRECTCOORD_CLOCKWISE loaded. Use RECTCOORDCW or RECTCOORD. Select all outlines, then click table location.")
(princ)
