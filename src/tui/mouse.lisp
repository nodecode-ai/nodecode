;;;; mouse.lisp --- the mouse suite, the one selection region, keyboard select mode. Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.evolved)

;;; --- mouse suite -------------------------------------------------------------
;;; Mouse gestures on the composed frame: scrollbar hit-test and drag,
;;; click-to-expand on tool cards, click-to-restore on user prompts, hover
;;; states, and drag-select with copy-on-release. All coordinates arrive
;;; 1-based from the decoder; the frame stack is blank, header, blank, then
;;; the transcript band.

(defun transcript-band-metrics (model &aux (window (chat-model-band model))
                                           (vp-height window.height)
                                           (total window.count))
  "=> (values VP-HEIGHT TOTAL Y-OFFSET TOP-PAD TEXT-WIDTH): the composed
frame's transcript band geometry."
  ;; Paint and pointer mapping share the same slack policy: a pinned
  ;; question stays at the top; only a promptless short band anchors below.
  (values vp-height total
          (band-window-offset window)
          (band-window-top-padding window)
          (transcript-text-width (max 20 (chat-model-term-width model)))))
(defun frame-transcript-position (model x y &optional owner-p)
  "Frame mouse X,Y (1-based) to transcript LINE-INDEX and display COLUMN.
Fixed composer status has no transcript owner."
  (bind (((vp-height total _ top-pad text-width) (transcript-band-metrics model))
         (band-row (- y 4))
         (column (- x 3))
         (index (and (<= 0 band-row) (< band-row vp-height) (<= 0 column) (< column text-width)
                     (band-window-row-index (chat-model-band model) (- band-row top-pad) owner-p))))
    (when (and index (<= 0 index) (< index total))
      (values index column))))
(defun transcript-item-at-line (model line-index &aux (refs (chat-model-line-rows model)))
  "What owns visual line LINE-INDEX: a TRANSCRIPT-ROW, a TOOL-GROUP's own
line, or NIL."
  (when (and (integerp line-index) (<= 0 line-index)
             (< line-index (length refs)))
    (let ((ref (aref refs line-index)))
      (and (or (transcript-row-p ref) (tool-group-p ref)) ref))))

(defun togglable-item-p (model item)
  "Whether a click on ITEM opens or closes it: a tool card, a group, or a
thought the detail level folds."
  (or (tool-group-p item)
      (and (transcript-row-p item)
           (or (eq :tool-call item.kind)
               (eq :reasoning item.kind)
               ;; A predicate keeps its Boolean contract across live callers.
               (and (row-notice-summary item) t)))))

(defun restorable-prompt-p (model item)
  "Whether a click on ITEM opens the checkpoint tree on it: an operator
prompt of the attached session, never one a dialog's preview shows."
  (and (transcript-row-p item)
       (eq :text item.kind)
       (equal "user" item.role)
       (equal (transcript-shown-session-id model) (chat-model-session-id model))))

(defun scroll-for-thumb-top (track-height visible-rows total-rows thumb-top
                             &key (round-fn #'floor))
  "Ceiling division that exactly inverts SCROLLBAR-THUMB's floor."
  ;;
  ;; ROUND-FN is the thumb rule the caller is inverting — SCROLLBAR-THUMB's own
  ;; two: the transcript's floor and the docked picker's ceiling
  ;; (renderShortcutPickerScrollbar). A drag inverts the geometry of the bar it
  ;; is dragging, or the same track row would land on two different offsets.
  (if (zerop track-height)
      0
      (let ((max-scroll (max 0 (- (max total-rows visible-rows) visible-rows)))
            ;; The thumb this inverts, measured by the one thumb geometry.
            (max-top (- track-height (nth-value 1 (scrollbar-thumb track-height visible-rows
                                                                   total-rows 0
                                                                   :round-fn round-fn)))))
        (cond ((zerop max-scroll) 0)
              ((zerop max-top) (if (plusp thumb-top) max-scroll 0))
              (t (floor (+ (* (min thumb-top max-top) max-scroll)
                           max-top -1)
                        max-top))))))

(defun transcript-rail-at-p (model x y &aux (band-row (- y 4)))
  "Whether frame mouse X, Y (1-based) is on the transcript's scroll gutter:
the frame's last two columns, the rail and the blank beside it, over the
band's rows."
  (and (>= (1- x) (- (max 8 (chat-model-term-width model)) 2))
       (<= 0 band-row) (< band-row (transcript-band-metrics model))))

(defun rail-hot-p (model)
  "Whether the rail's thumb is lit: the pointer rests on the gutter or drags
the thumb."
  (or (chat-model-rail-hover model)
      (eq :transcript (car (chat-model-scrollbar-drag model)))))

(defun apply-scrollbar-track-row (model track-row grab-offset)
  "Move the transcript so the thumb top lands at TRACK-ROW - GRAB-OFFSET."
  ;; Reaching the bottom re-sticks the follow, matching the wheel handoff.
  (let ((vp-height (transcript-band-metrics model))
        (max-scroll (band-window-max-offset (chat-model-band model))))
    (when (plusp max-scroll)
      (let ((target (scroll-for-thumb-top vp-height vp-height
                                          (+ vp-height max-scroll)
                                          (max 0 (- track-row
                                                    grab-offset)))))
        (cond ((>= target max-scroll) (pin-transcript-bottom model))
              (t (clear-transcript-pin model)
                 (setf (band-window-offset (chat-model-band model)) target
                       (chat-model-follow-bottom model) nil)
                 (grow-transcript-projection model)))))))

(defun grab-scrollbar (model surface apply track-row thumb-top thumb-height)
  "Arm a drag of SURFACE's bar pressed at TRACK-ROW: the thumb grabbed where
the pointer landed, or the track jumped through APPLY and the thumb grabbed
at its midpoint."
  ;; SURFACE is :transcript or :dialog, the bar the drag leg then moves.
  (let* ((on-thumb (<= thumb-top track-row (+ thumb-top thumb-height -1)))
         (grab (if on-thumb
                   (- track-row thumb-top)
                   (floor thumb-height 2))))
    (setf (chat-model-scrollbar-drag model) (cons surface grab))
    (unless on-thumb
      (funcall apply model track-row grab))))

(defun plain-column-index (text column)
  "The character index in TEXT at display COLUMN (wide characters claim
both their cells)."
  (loop with acc = 0
        for i from 0 below (length text)
        when (>= acc column) return i
        do (incf acc (char-display-width (char text i)))
        finally (return (length text))))

(defun word-char-p (ch)
  "Whether CH belongs to a selectable word: ASCII alphanumerics and `_',
plus every non-ASCII character, so a
Unicode word or an identifier stays whole."
  (or (alphanumericp ch) (char= ch #\_) (>= (char-code ch) 128)))

(defun word-span-at (text index)
  "=> (values START END) character indices of the word run around INDEX in
TEXT, END exclusive, or NIL when INDEX holds a separator or is past the
end."
  (when (and (integerp index) (<= 0 index) (< index (length text))
             (word-char-p (char text index)))
    (values (if-let (before (position-if-not #'word-char-p text
                                             :end index :from-end t))
              (1+ before) 0)
            (or (position-if-not #'word-char-p text :start index)
                (length text)))))

;;; --- the frame: the one selection region ---------------------------------
;;; A mark belongs to the FRAME, not to the transcript. Every row the shell
;;; paints — header, transcript, notice, turn bar, composer, dropdown,
;;; dialog panel, footer — is markable, and a region added later is markable
;;; the day it is painted, because the lane is stamped from the composed
;;; frame itself and nothing here names a region. Coordinates are screen
;;; cells: (ROW . COLUMN), both 0-based, ROW from the frame's top and COLUMN
;;; from the screen's left edge — so no region's inset, wrapped width, or
;;; scroll offset has to be known to mark its text, and a drag that crosses
;;; from the transcript into the composer is one span, not two.
;;;
;;; What the wash covers and what the copy reads are the same lane of the
;;; same frame, by construction: the wash marks the cells the guarded rows of
;;; COMPOSE-FRAME are laid out into (what is painted), and the copy reads the
;;; style-free lane derivable from exactly those rows.
;;;
;;; The lane is model-keyed and weak rather than a CHAT-MODEL slot: the live
;;; image runs its shells out of this file, and a slot added to CHAT-MODEL
;;; with instances alive leaves every one of them obsolete.
(defstruct (frame-lane (:constructor make-frame-lane (rows width height)))
  "One composed frame: ROWS as painted, the WIDTH and HEIGHT it was composed
at (a lane from another geometry is not this frame), and PLAIN — the
style-free lane derived from ROWS on first read, NIL until a gesture asks."
  (rows #() :type simple-vector)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (plain nil))

(nlk:define-side-table frame-lanes (:weakness :key)
  "The last frame each model composed, a FRAME-LANE.")

(defun frame-width (model)
  "The frame's width in columns: the one expression COMPOSE-FRAME paints at,
FRAME-POSITION clamps to, and the wash spans."
  (max 8 (chat-model-term-width model)))

(defun frame-height (model)
  "The frame's height in rows: the one expression COMPOSE-FRAME stacks to and
FRAME-POSITION clamps to."
  (max 4 (chat-model-term-height model)))

(defun transcript-lane (model)
  "=> (values TOP BOTTOM LEFT RIGHT), the frame cells the transcript's words
stand in, 0-based and inclusive: the band's rows, between its two-column
inset and the scroll gutter -- the one region a selection marks, washes and
copies."
  ;; The band opens under the frame head's three rows, the row the pointer
  ;; legs read as band row 0 (Y - 4, 1-based); its columns are COMPOSE-FRAME's.
  ;; The header, the composer, the footer, a docked panel, the inset and the
  ;; rail are the shell's, never the transcript's words ("we should not select
  ;; the TUI elements/artifacts").
  (values 3 (+ 2 (transcript-band-metrics model))
          2 (+ 1 (transcript-text-width (frame-width model)))))

(defun lane-mark (model anchor cell)
  "The mark a drag from ANCHOR to CELL, frame (ROW . COLUMN)s, lays on the
transcript's words: the two cells clamped into TRANSCRIPT-LANE, earlier
first -- a cell above the band its first cell, below it its last -- or NIL
when ANCHOR is off the band's rows, so a drag begun on the shell's chrome
marks nothing."
  (multiple-value-bind (top bottom left right) (transcript-lane model)
    (flet ((clamp (cell &aux (row (car cell)))
             (cond ((< row top) (cons top left))
                   ((> row bottom) (cons bottom right))
                   (t (cons row (max left (min right (cdr cell))))))))
      (when (<= top (car anchor) bottom)
        (reading-order (clamp anchor) (clamp cell))))))

(defun cell-before-p (a b)
  "Whether (ROW . COLUMN) cell A strictly precedes B in reading order."
  (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

(defun reading-order (a b)
  "A and B, (ROW . COLUMN) cells or points, as (EARLIER . LATER)."
  (if (cell-before-p b a) (cons b a) (cons a b)))

(defun mark-runs (mark lo hi left right)
  "=> ((ROW FIRST LAST) ...): MARK, ((R1 . C1) . (R2 . C2)), on rows LO..HI,
each row cut to columns LEFT..RIGHT and at the mark's ends."
  (destructuring-bind ((r1 . c1) . (r2 . c2)) mark
    (loop for row from (max lo r1) to (min hi r2)
          collect (list row (if (= row r1) (max left c1) left) (if (= row r2) (min right c2) right)))))

(defun plain-frame-row (row &aux (len (length row)))
  "ROW's painted text with the escape sequences this shell writes removed:
the characters a display column indexes, and what a copy carries."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i len)
          do (let* ((ch (char row i))
                    (end (and (char= ch #\Escape)
                              (own-sequence-end row i len))))
               (cond (end (setf i end))
                     (t (write-char ch out)
                        (incf i)))))))

(defun frame-plain-rows (model &aux (lane (frame-lanes model)))
  "The style-free text of every row of MODEL's frame, one string per screen
row — the selection's hit-test and copy source."
  ;; Built on first read and cached until the next frame; a frame that was
  ;; never painted, or was stamped at another geometry, is composed here,
  ;; because the frame a paint would produce IS the lane.
  (unless (and lane
               (= (frame-lane-width lane) (frame-width model))
               (= (frame-lane-height lane) (frame-height model)))
    (compose-frame model)
    (setf lane (frame-lanes model)))
  (or (frame-lane-plain lane)
      (setf (frame-lane-plain lane)
            (map 'vector #'plain-frame-row (frame-lane-rows lane)))))

(defun frame-position (model x y)
  "Frame mouse X,Y (1-based) as the screen cell (ROW . COLUMN), clamped
to the frame so a drag that leaves the window still marks the nearest cell."
  ;; No region geometry is consulted: this is the selection lane's own
  ;; coordinate system.
  (cons (max 0 (min (1- (frame-height model)) (1- (or y 1))))
        (max 0 (min (1- (frame-width model)) (1- (or x 1))))))

(defun word-selection-at (model row column &aux (plains (frame-plain-rows model)))
  "=> ((ROW . C1) . (ROW . C2)) covering the whole word at display COLUMN of
frame ROW, or NIL when that cell holds a separator, sits past the row, or no
row is there - backs the double-click gesture over the frame."
  ;; C2 is inclusive, the convention FRAME-SELECTION-TEXT and
  ;; SELECTION-OVERLAY share. Only the transcript's words select: a word on
  ;; the header, the composer or a panel is the shell's (TRANSCRIPT-LANE).
  (when (and (integerp row) column (< row (length plains))
             (multiple-value-bind (top bottom left right) (transcript-lane model)
               (and (<= top row bottom) (<= left column right))))
    (bind ((text (aref plains row))
           ((start end) (word-span-at text (plain-column-index text column))))
      (when start
        (cons (cons row (text-display-width (subseq text 0 start)))
              (cons row (1- (text-display-width (subseq text 0 end)))))))))

(defun selection-rows-text (rows)
  "ROWS -- (TEXT EDGE JOINT) per marked row, TEXT the words cut at the mark,
EDGE whether the row opens on the lane's edge and JOINT, for a row that goes
on the wrapped line of the row before it, the blanks the wrap took out
between them (LINE-JOINT), else NIL -- as the copy's text: the gutter's
indent the edge rows share taken off, each wrapped line put back together
as the one line it was cut from, and the lines joined with newlines."
  ;; The rows that open on the lane's edge open on the gutter's indent too:
  ;; the fewest blanks any of them opens on go, so a code block keeps its own
  ;; indent under the prose around it. A row the mark opens inside keeps its
  ;; words, never blanks. A wrap's break is the screen's, not the words': a
  ;; command a code block wrapped pastes into a shell as the one line it is,
  ;; and a paragraph as its own line. The row it goes on in joins on its first
  ;; word, the indent and the ↦ it opens on being the gutter's.
  (let ((indent (or (loop for (text edge joint) in rows
                          when (and edge (not joint) (plusp (length text)))
                            minimize (or (position #\Space text :test-not #'char=) 0))
                    0)))
    ;; The band's padding rows the mark crossed at either end are not
    ;; words; a blank row between paragraphs is.
    (string-trim '(#\Newline)
                 (with-output-to-string (out)
                   (loop for (text edge joint) in rows
                         for firstp = t then nil
                         do (cond ((and joint (not firstp)) (write-string joint out))
                                  ((not firstp) (terpri out)))
                            (write-string (if (and edge (not joint))
                                              (subseq text (min indent (length text)))
                                              (string-left-trim " " text))
                                          out))))))

(defun line-joint (plains line above)
  "The blanks a copy puts back between transcript LINE of PLAINS and ABOVE,
the line it copied just before, when LINE goes on the wrapped line ABOVE is
a row of (PLAIN-ROW-CONTINUES); NIL when LINE opens a line of its own."
  (and (integerp above) (integerp line) (= line (1+ above)) (< 0 line (length plains))
       (plain-row-continues (aref plains line))))

(defun cut-marked-row (text from to)
  "TEXT, a plain row, cut to display columns FROM..TO (inclusive) and
right-trimmed: the TEXT of a (TEXT EDGE JOINT) row SELECTION-ROWS-TEXT takes."
  ;; PLAIN-COLUMN-INDEX never answers past the text, so both cuts land in it.
  (let ((start (plain-column-index text from))
        (end (plain-column-index text (1+ to))))
    (string-right-trim " " (subseq text start (max start end)))))

(defun transcript-line-at-frame-row (model row)
  "Transcript source at the 0-based frame ROW, excluding padding and spacers."
  (let ((window (chat-model-band model)))
    (band-window-row-index window (- row 3 (band-window-top-padding window)))))

(defun selection-line-words (model row plain &optional frame-p)
  "Remove the gutter marks and timestamp without moving the text's columns."
  (let ((text (without-gutter-marks plain)))
    (if frame-p (without-message-clock model row text) (without-line-clock model row text))))

(defun frame-selection-text (model &aux (selection (chat-model-selection model)))
  "Copy the inclusive mark inside the transcript lane, keeping wrap joins
and indent. A drag retains the source rows that scrolled out of the frame."
  (when selection
    (let* ((span (mark-span model))
           (frame (unless span (frame-plain-rows model)))
           (source (chat-model-line-plain model))
           (plains (if span source frame)))
      (multiple-value-bind (top bottom left right)
          (if span (values 0 (1- (length source)) 0 (select-lane-end model)) (transcript-lane model))
        (selection-rows-text
         (loop with above = nil
               for (row from to) in (mark-runs (or span selection) top (min bottom (1- (length plains)))
                                              left right)
               for line = (if span row (transcript-line-at-frame-row model row))
               for text = (selection-line-words model row (aref plains row) (null span))
               collect (list (cut-marked-row text from to) (= from left) (line-joint source line above))
               do (setf above line)))))))

;;; A drag's mark is held on the transcript's lines, not on the screen: each
;;; end is a POINT -- (OWNER PLACE COLUMN LINE): the row that owns the line
;;; (or the nearest owned line above it), the line's place under that
;;; owner, its lane column, and the line index it had -- so the mark keeps
;;; its words while the window scrolls under it (the drag's own edge scroll,
;;; the wheel, a page key) and while the projection grows rows in above it.
;;; CHAT-MODEL-SELECTION stays the screen mark the gesture laid; the points
;;; ride beside it keyed on that very cons, so a mark replaced or cleared
;;; anywhere drops them with it.
(nlk:define-side-table mark-points (:weakness :key)
  "Weak memo: chat model -> (MARK . (FROM . TO)), the transcript points of
the screen MARK a drag laid.")

(nlk:define-side-table anchor-point (:weakness :key)
  "Weak memo: chat model -> (ANCHOR . POINT), a press's frame cell and the
transcript point it stood on when the drag left it.")

(nlk:define-side-table drag-edge (:weakness :key)
  "Weak memo: chat model -> (X Y . LAST): a held drag's pointer past the
band's first or last row, and when that last scrolled the window.")

(defun transcript-point (model line column &aux (refs (chat-model-line-rows model)))
  "The point at transcript LINE, lane COLUMN: (OWNER PLACE COLUMN LINE)."
  (let* ((owner (loop for i downfrom (min line (1- (length refs))) to 0
                      when (aref refs i) return (aref refs i)))
         (first (and owner (position owner refs))))
    (list owner (- line (or first 0)) column line)))

(defun point-line (model point &aux (refs (chat-model-line-rows model))
                                    (count (length (chat-model-line-plain model))))
  "POINT's transcript line now: its owner's first line plus its place, or
the line it had when the owner is no longer projected."
  (destructuring-bind (owner place column line) point
    (declare (ignore column))
    (let ((first (and owner (position owner refs))))
      (max 0 (min (1- count) (if first (+ first place) line))))))

(defun frame-cell-point (model cell)
  "The transcript point under frame CELL (ROW . COLUMN), clamped into
TRANSCRIPT-LANE: a cell above the band the first shown line's start, one
below it the last shown line's end, and a band row no line stands on
(padding, the spacer, an omission marker) the next line below it from its
start, else the last above it to its end. NIL when no line is shown."
  (multiple-value-bind (top bottom left right) (transcript-lane model)
    (let* ((count (length (chat-model-line-plain model)))
           (end (- right left))
           (row (car cell))
           (column (- (max left (min right (cdr cell))) left)))
      (flet ((line-at (r &aux (index (transcript-line-at-frame-row model r)))
               (and index (< -1 index count) index)))
        (cond ((< row top) (setf row top column 0))
              ((> row bottom) (setf row bottom column end)))
        (let ((line (line-at row)))
          (unless line
            (loop for r from (1+ row) to bottom
                  for source = (line-at r)
                  when source do (setf line source column 0) (return))
            (unless line
              (loop for r downfrom (1- row) to top
                    for source = (line-at r)
                    when source do (setf line source column end) (return))))
          (and line (transcript-point model line column)))))))

(defun mark-span (model &aux (mark (chat-model-selection model))
                             (entry (mark-points model)))
  "=> ((LINE1 . COLUMN1) . (LINE2 . COLUMN2)), MODEL's mark on the
transcript's lines as they stand now, earlier end first, lane columns, the
last inclusive; NIL for a mark no drag laid over the transcript."
  (when (and mark entry (eq mark (car entry)))
    (flet ((at (point) (cons (point-line model point) (third point))))
      (reading-order (at (cadr entry)) (at (cddr entry))))))

(defun extend-mark (model anchor cell &aux (old (chat-model-selection model))
                                           (before (mark-span model)))
  "Lay the mark a drag from ANCHOR to CELL makes (LANE-MARK) with its
transcript points, the anchor's taken where the drag left it, so a scroll
since cannot move that end. => whether the marked words moved."
  (when-let (mark (lane-mark model anchor cell))
    (let ((from (let ((entry (anchor-point model)))
                  (if (and entry (eq anchor (car entry)))
                      (cdr entry)
                      (cdr (setf (anchor-point model)
                                 (cons anchor (frame-cell-point model anchor))))))))
      ;; The points run anchor to pointer, not first to last: LANE-MARK's
      ;; order is the screen's, and the anchor may have scrolled off it.
      (setf (chat-model-selection model) mark)
      (let ((to (frame-cell-point model cell)))
        (if (and from to)
            (setf (mark-points model) (cons mark (cons from to)))
            (forget-mark-points model)))
      (if-let (after (mark-span model))
          (not (equal before after))
          (not (equal old mark))))))

(defparameter *drag-scroll-period-ms* 50
  "How often a drag held past the transcript band's edge scrolls it, in ms.")

(defun note-drag-edge (model x y)
  "Hold the drag's edge scroll while the pointer at frame X,Y (1-based)
stands above the band's first row or below its last; drop it otherwise."
  (multiple-value-bind (top bottom) (transcript-lane model)
    (let ((row (1- (or y 1))))
      (if (or (< row top) (> row bottom))
          (setf (drag-edge model) (list* x y (cddr (drag-edge model))))
          (forget-drag-edge model)))))

(defun drag-scroll-step (model &aux (held (drag-edge model)))
  "Scroll a drag held past the band's edge one step -- a row for each row
the pointer stands past it, up to three -- at most every
*DRAG-SCROLL-PERIOD-MS*, and extend the mark to the cell under the pointer.
The pointer's motion asks, and so does every tick while it holds still.
=> whether the window moved."
  (cond
    ((null held) nil)
    ((not (and (chat-model-selection-anchor model)
               (chat-model-selection-dragged model)
               (chat-model-selection model)))
     (forget-drag-edge model)
     nil)
    (t
     (destructuring-bind (x y . last) held
       (when (or (null last) (>= (since-ms last) *drag-scroll-period-ms*))
         (multiple-value-bind (top bottom) (transcript-lane model)
           (let* ((row (1- y))
                  (past (cond ((< row top) (- row top)) ((> row bottom) (- row bottom)) (t 0)))
                  (window (chat-model-band model))
                  (before (band-window-offset window)))
             (setf (drag-edge model) (list* x y (get-internal-real-time)))
             (unless (zerop past)
               (scroll-transcript model (if (minusp past) :line-up :line-down) (min 3 (abs past)))
               (unless (= before (band-window-offset window))
                 (extend-mark model (chat-model-selection-anchor model) (frame-position model x y))
                 t)))))))))

;;; The operator wants the selection faint, not solid: at an alpha of 55
;;; the wash covered the canvas with a heavy burnt
;;; band. 35 keeps the theme's :selection colour as a light tint — selected
;;; content still keeps its own foreground, like a browser text selection.
(defparameter +selection-overlay-alpha+ 35
  "Opacity (percent) of the transcript selection wash.")

(defun sgr-rgb (sgr &aux (codes (mapcar (lambda (part) (parse-integer part :junk-allowed t))
                                        (uiop:split-string (or sgr "") :separator ";"))))
  "The rgb a cell's SGR colour text names — `48;2;R;G;B', `48;5;N', or a
basic 40-47/100-107 — or NIL for the terminal's default."
  (case (length codes)
    (5 (cddr codes))
    (3 (ansi256-rgb (third codes)))
    (1 (and (first codes)
            (nth (- (first codes) (if (< (first codes) 100) 40 92)) *ansi16-palette*)))))

(defun selection-overlay (model &aux (selection (chat-model-selection model))
                                      (drafted (composer-mark-cells model))
                                      (profile (effective-color-profile))
                                      (selection-bg (visual-style-bg (style-for-tone :selection))))
  "The translucent drag-selection wash as the frame's overlay (NLT:MAKE-VIEW
:OVERLAY), or NIL while nothing is marked: every cell of the mark keeps its
glyph and foreground and gets the :selection background blended over its own
at +SELECTION-OVERLAY-ALPHA+."
  ;; Span semantics match FRAME-SELECTION-TEXT: screen cells inside
  ;; TRANSCRIPT-LANE, the release column inclusive, an interior row washed
  ;; across the lane's width, never the shell's chrome or the rail. A
  ;; cell with no background uses the canvas the terminal shows as its wash
  ;; ground (CANVAS-RGB), the theme's nominal one while the terminal has not
  ;; said what that is.
  ;; The wash reads the cells the painter laid out, so
  ;; it lands on whatever region painted the row and restyles no row: a
  ;; frame that moves only the mark lays out nothing twice. Colorless
  ;; frames (:none) carry no wash -- there is nothing to blend.
  ;; The draft's mark (COMPOSER-MARK-CELLS) washes the same way.
  (when (and (or selection drafted) selection-bg (not (eq profile :none)))
    (let ((canvas-bg (or (canvas-rgb) (visual-style-bg (style-for-tone :selection-ground))))
          ;; The parser hands every cell of one colour the same string, so a
          ;; frame blends each colour it washes once.
          (washes (make-hash-table :test 'eq)))
      (let ((cells (append (and selection (mark-frame-cells model selection)) drafted)))
        (lambda (buffer &aux (width (nlt:screen-buffer-width buffer)))
          (loop for (row first last) in cells
                when (< row (nlt:screen-buffer-height buffer))
                do (loop for col from (max 0 first) below (min width (1+ last))
                         for cell = (nlt:screen-buffer-ref buffer col row)
                         for under = (nlt:cell-bg cell)
                         do (setf (nlt:cell-bg cell)
                                  (or (gethash under washes)
                                      (setf (gethash under washes)
                                            (color-sgr (blend-rgb selection-bg
                                                                  (or (sgr-rgb under) canvas-bg)
                                                                  +selection-overlay-alpha+)
                                                       nil profile)))))))))))

(defun docked-panel-at-p (model y &key unpainted)
  "Whether Y is on the painted docked panel, excluding the canvas gap.
UNPAINTED also lets a dialog without a panel capture a press."
  (when (chat-model-dialog model)
    (multiple-value-bind (panel above) (docked-dialog-frame-rows model)
      (if panel (<= (1+ above) y (+ above (1- panel))) unpainted))))

(defun wheel-docked-list (model dialog y delta)
  "Move the list by DELTA and land the selection under the pointer."
  (when (dialog-list-selectable-p dialog)
    (multiple-value-bind (body-row height) (dialog-body-row-at model y)
      (let* ((rows (picker-visible-rows dialog))
             (total (length rows))
             (visible (min total (max 1 (or height (nth-value 1 (dialog-body-band model dialog)) 1))))
             (offset (alexandria:clamp (+ dialog.view-offset delta) 0 (max 0 (- total visible)))))
        (when (plusp total)
          (setf dialog.view-offset offset)
          (let* ((row (alexandria:clamp (or body-row (- dialog.selection offset)) 0 (1- visible)))
                 (target (past-headings rows (+ offset row) 1)))
            (unless (= target dialog.selection)
              (setf dialog.selection target)
              (picker-notify-highlight model dialog :instant t))))))))

(defun wheel-composer-dropdown (model y delta)
  "Scroll the dropdown over the footer; unlike arrows, the wheel stops at its ends."
  (bind (((rows _ count) (composer-dropdown-geometry model))
         (height (frame-height model))
         (first (and rows (1+ (- height (if (shell-footer-p height) 3 2) rows)))))
    (when (and rows (plusp count) (<= first y (+ first (1- rows))))
      (setf (chat-model-slash-selection model)
            (alexandria:clamp (+ (min (chat-model-slash-selection model) (1- count)) delta)
                              0 (1- count)))
      t)))

(defun handle-mouse-wheel (model msg)
  "Give the wheel to the sheet, docked panel or dropdown before the transcript."
  (let* ((y (or msg.y 0))
         (delta (* (if (eq :up (nlt:mouse-wheel-direction msg)) -1 1)
                   (max 1 (or (nlt:mouse-wheel-count msg) 1))))
         (dialog (chat-model-dialog model)))
    (cond
      ((sheet-dialog-p dialog)
       (multiple-value-bind (column row) (sheet-at model (or msg.x 0) y)
         (when column (funcall (sheet-dialog-wheel dialog) model dialog delta column row))))
      ((docked-panel-at-p model y) (wheel-docked-list model dialog y delta))
      ((wheel-composer-dropdown model y delta))
      (t (scroll-transcript model (if (minusp delta) :line-up :line-down) (* 3 (abs delta)))))))

;;; Model-keyed because one image can serve several shells, each with its own
;;; model (tracks last left-press time and cell).
(nlk:define-side-table left-press-state (:weakness :key)
  "The last left press per chat model, for the double-click test: (LINE
COLUMN INTERNAL-TIME).")

(defun note-left-press (model line column)
  "Record a left press at LINE, COLUMN and answer whether it is the second
click of a double-click — the same cell within 400ms."
  ;; A match consumes the pair, so a triple click starts a fresh cycle.
  (let* ((now (get-internal-real-time))
         (previous (left-press-state model))
         (doublep (and previous
                       (= (first previous) line)
                       (= (second previous) column)
                       (<= (since-ms (third previous) now) 400)))) ; double-click timeout (ms)
    (if doublep
        (forget-left-press-state model)
        (setf (left-press-state model) (list line column now)))
    doublep))

(defun disarm-pointer (model)
  "Drop every armed pointer gesture: the tool-card, link, ✕ and exec presses,
the selection anchor and its drag flag."
  (setf (chat-model-pressed-tool-row model) nil
        (chat-model-pressed-link model) nil
        (chat-model-armed-suggestion model) nil
        (chat-model-pressed-stop model) nil
        (chat-model-pressed-exec model) nil
        (chat-model-selection-anchor model) nil
        (chat-model-selection-dragged model) nil)
  (forget-anchor-point model)
  (forget-drag-edge model)
  (forget-composer-drag model))

(defun clickable-transcript-item-p (model item)
  "A card, disclosure or operator prompt that previews its click on hover."
  (or (togglable-item-p model item) (restorable-prompt-p model item)))

(defun grab-docked-scrollbar (model x y)
  "Take the painted dialog bar and its right gutter, never a row hidden by it."
  (when (>= x (- (frame-width model) *docked-panel-pad-right*))
    (bind (((first height total visible) (dialog-scrollbar-metrics model))
           (track-row (and first (- y first))))
      (when (and track-row (< -1 track-row height))
        (multiple-value-bind (top size)
            (scrollbar-thumb height visible total (picker-dialog-view-offset (chat-model-dialog model))
                             :round-fn #'ceiling :fits-nil t)
          (when size
            (grab-scrollbar model :dialog #'apply-dialog-scrollbar-track-row track-row top size)
            t))))))

(defun press-docked-panel (model x y)
  "Arm a panel action for release, or let its scrollbar capture the drag."
  (let ((target (frame-target-at-position model x y)))
    (unless (and (null target) (grab-docked-scrollbar model x y))
      (when target (setf (chat-model-pressed-link model) target))
      (setf (chat-model-selection-anchor model) (frame-position model x y)
            (chat-model-selection-dragged model) nil))))

(defun press-transcript-rail (model y)
  "The gutter owns a press even when the viewport cannot scroll."
  (bind (((height _ offset) (transcript-band-metrics model))
         (max-scroll (band-window-max-offset (chat-model-band model))))
    (when (plusp max-scroll)
      (multiple-value-call #'grab-scrollbar model :transcript #'apply-scrollbar-track-row
        (- y 4) (scrollbar-thumb height height (+ height max-scroll) offset)))))

(defun press-frame-content (model x y)
  "One mark at a time. A drag from chrome still cancels a click, but only
the transcript's lane or the draft's text can lay a mark."
  (disarm-pointer model)
  (setf (chat-model-selection model) nil)
  (forget-editor-mark (chat-model-editor model))
  (bind ((cell (frame-position model x y))
         ((line column) (frame-transcript-position model x y))
         (target (frame-target-at-position model x y)))
    (cond
      (target
       (setf (chat-model-pressed-link model) target
             (chat-model-selection-anchor model) cell)
       (when (and (consp target) (eq :suggestion (car target)))
         (let* ((rows (composer-suggestions-for model))
                (idx (cdr target))
                (row (and (< -1 idx (length rows)) (nth idx rows))))
           (setf (chat-model-armed-suggestion model)
                 (and row (composer-suggestion-text row))))))
      ((composer-press model cell))
      (t
       (setf (chat-model-selection-anchor model) cell)
       (bind ((stop (and line (band-stop-at model line column)))
              (exec (and line (band-exec-at model line)))
              (home (and line (home-command-at-position model line column)))
              (link (and line (link-at-position model line column)))
              (item (and line (transcript-item-at-line model line))))
         (cond
           (stop (setf (chat-model-pressed-stop model) stop))
           (exec (setf (chat-model-pressed-exec model) exec))
           (home (setf (chat-model-pressed-link model) home))
           ((or (openable-target-p link) (and (consp link) (eq :diff (first link))))
            (setf (chat-model-pressed-link model) link))
           ((clickable-transcript-item-p model item)
            (setf (chat-model-pressed-tool-row model) item))
           ((note-left-press model (car cell) (cdr cell))
            (when-let (word (word-selection-at model (car cell) (cdr cell)))
              (setf (chat-model-selection model) word
                    (chat-model-selection-anchor model) (car word)
                    (chat-model-selection-dragged model) t)))))))))

(defun handle-mouse-press (model msg &aux (x msg.x) (y msg.y)
                                          (left (eq :left (nlt:mouse-event-button msg))))
  "Ask the topmost surface first. A click arms a release, while a scrollbar
takes the whole drag. A sheet blocks the frame but not an exposed toast."
  (when (and left (transcript-select model)) (end-transcript-select model))
  (cond
    ((sheet-at model x y) t)
    ((multiple-value-bind (toast part) (toast-at model x y)
       (when toast
         (when (and left (eq part :close)) (close-toast model toast))
         t)))
    ((sheet-dialog-p (chat-model-dialog model)) t)
    ((not left) nil)
    ((docked-panel-at-p model y :unpainted t) (press-docked-panel model x y))
    (t
     ;; A fresh frame press discards a drag whose release was lost.
     (setf (chat-model-scrollbar-drag model) nil)
     (if (transcript-rail-at-p model x y)
         (press-transcript-rail model y)
         (press-frame-content model x y)))))

(defun drag-pointer (model x y)
  "A captured thumb or draft takes motion before the frame's selection."
  (let ((drag (chat-model-scrollbar-drag model)))
    (cond
      (drag
       (if (eq :dialog (car drag))
           (multiple-value-bind (first height) (dialog-scrollbar-metrics model)
             (when height (apply-dialog-scrollbar-track-row model (- y first) (cdr drag))))
           (apply-scrollbar-track-row model (max 0 (min (- y 4) (1- (transcript-band-metrics model))))
                                      (cdr drag)))
       t)
      ((composer-drag model) (composer-drag-to model x y))
      (t
       (when-let (anchor (chat-model-selection-anchor model))
         (let ((cell (frame-position model x y)))
           ;; A press that has not left its cell is still a click. Once it
           ;; moves, the mark follows even while an edge scrolls the frame.
           (unless (equal anchor cell)
             (setf (chat-model-selection-dragged model) t)
             (note-drag-edge model x y)
             (let ((moved (extend-mark model anchor cell)))
               (or (drag-scroll-step model) moved)))))))))

(defun hover-frame-content (model x y &aux (dialog (chat-model-dialog model)))
  "Hover a chooser row, transcript disclosure or target under the pointer."
  (let ((left (hover-toast model nil))
        (selection (and (picker-dialog-p dialog) dialog.selection)))
    (if (dialog-apply-hover model y)
        (or (not (eql selection dialog.selection)) left)
        (bind (((line column) (frame-transcript-position model x y))
               (owner (or line (frame-transcript-position model x y t)))
               (item (and owner (transcript-item-at-line model owner)))
               (row (and (clickable-transcript-item-p model item) item))
               (target (or (frame-target-at-position model x y)
                           (and line
                                (or (home-command-at-position model line column)
                                    (if-let (stop (band-stop-at model line column))
                                      (cons :stop stop)
                                      (let ((uri (link-at-position model line column)))
                                        (and (openable-target-p uri) uri))))))))
          (or (unless (and (eq row (chat-model-hover-row model))
                           (equal target (chat-model-hover-target model)))
                (setf (chat-model-hover-row model) row
                      (chat-model-hover-target model) target)
                (render-state model)
                t)
              left)))))

(defun hover-pointer (model x y &aux (dialog (chat-model-dialog model)))
  "The sheet freezes hover behind it. Otherwise a toast takes the hover first."
  (if (sheet-dialog-p dialog)
      (when (sheet-dialog-hover dialog)
        (multiple-value-bind (column row) (sheet-at model x y)
          (when column (funcall (sheet-dialog-hover dialog) model dialog column row))))
      (if-let (toast (toast-at model x y))
        (hover-toast model toast)
        (hover-frame-content model x y))))

(defun handle-mouse-motion (model msg &aux (x msg.x) (y msg.y))
  "Move a capture or hover; return whether the next frame will look different."
  (let ((changed (case msg.button
                   (:left (drag-pointer model x y))
                   ((nil) (hover-pointer model x y))))
        (clock-changed (note-message-timestamp-hover model msg))
        (rail-changed (let ((on (transcript-rail-at-p model x y)))
                        (unless (eq on (chat-model-rail-hover model))
                          (setf (chat-model-rail-hover model) on)
                          (plusp (band-window-max-offset (chat-model-band model)))))))
    (or changed clock-changed rail-changed)))

(defun copy-frame-selection (model &aux (text (frame-selection-text model)))
  "Hand MODEL's marked text to the program's clipboard writer, which never
waits behind the worker (a turn occupies it). A copy says something only
when it failed (CLIPBOARD-OUTCOME-NOTICE), and with no live program that
nothing was written; one that lands, and one with nothing marked, leave the
composer the caret alone. The release that ends a drag and the
:COPY-SELECTION key both come here."
  (unless (zerop (length text))
    (write-model-clipboard model text)))

(defun copy-marked-text (model)
  "The copy key (:COPY-SELECTION, and Ctrl+C or Ctrl+X over a marked draft):
the draft's marked text when it has some, else the frame's mark."
  (if-let (text (editor-selected-text (chat-model-editor model)))
    (write-model-clipboard model text)
    (copy-frame-selection model)))

;;; --- the draft's mark under the pointer -----------------------------------
;;; The draft marks under the pointer as the transcript's words do: a press on
;;; its text puts the caret there, a drag marks from the press to the pointer,
;;; both ends inclusive as a transcript drag's are, a double click marks the
;;; word, and the release copies what is marked. The mark is the editor's own
;;; (EDITOR-MARK), so the Shift keys go on from it and typing replaces it.

(nlk:define-side-table composer-origin (:weakness :key)
  "The frame cell (ROW . COLUMN) of the composer's first text cell on the last
composed frame, NIL while a panel stands over the composer.")

(nlk:define-side-table composer-drag (:weakness :key)
  "The draft place (ROW . COL) a left press on the composer's text landed on,
while the button is held.")

(defun composer-place-at (model cell &key clamp)
  "=> the draft place (ROW . COL) under frame CELL (ROW . COLUMN), or NIL when
CELL is off the draft's rows -- unless CLAMP, which takes the nearest."
  (when-let (origin (composer-origin model))
    (let* ((editor (chat-model-editor model))
           (y (- (car cell) (car origin))))
      (when (or clamp
                (and (plusp (length (editor-value editor)))
                     (< -1 y (min (editor-height editor) (composer-visible-rows model)))))
        (editor-position-at editor (max 0 (- (cdr cell) (cdr origin))) y)))))

(defun composer-press (model cell)
  "A left press on the draft at frame CELL puts the caret there and arms a drag
from it; the second click of a double click marks the word there instead.
=> whether the press was the draft's."
  (when-let (place (composer-place-at model cell))
    (let ((editor (chat-model-editor model)))
      (multiple-value-bind (from to) (and (note-left-press model (car cell) (cdr cell))
                                          (editor-word-at editor place))
        (if from
            (editor-select editor from to)
            (setf (editor-row editor) (car place)
                  (editor-col editor) (cdr place))))
      (setf (composer-drag model) place)
      t)))

(defun composer-drag-to (model x y &aux (editor (chat-model-editor model))
                                        (from (composer-drag model)))
  "The press on the draft held and moved to frame X,Y: mark from the press to
the place under the pointer, both inclusive, the caret at the pointer's end.
=> whether the mark moved."
  (flet ((past (place)
           ;; The place after PLACE's character, its line's end the last.
           (cons (car place) (min (1+ (cdr place))
                                  (length (aref (editor-lines editor) (car place)))))))
    (let ((to (composer-place-at model (frame-position model x y) :clamp t))
          (was (list (editor-mark editor) (editor-row editor) (editor-col editor))))
      ;; A press that has not left its character is not yet a drag.
      (when (and to (or (editor-mark editor) (not (equal to from))))
        (if (cell-before-p to from)
            (editor-select editor (past from) to)
            (editor-select editor from (past to)))
        (not (equal was (list (editor-mark editor) (editor-row editor) (editor-col editor))))))))

(defun composer-mark-cells (model)
  "=> ((ROW FIRST LAST) ...): the frame cells the draft's mark washes."
  (when-let (origin (composer-origin model))
    (loop with shown = (composer-visible-rows model)
          for (y first last) in (editor-visible-marks (chat-model-editor model))
          when (< y shown)
            collect (list (+ (car origin) y) (+ (cdr origin) first) (+ (cdr origin) last)))))

(defun write-model-clipboard (model text &aux (program (chat-model-program model)))
  "Put TEXT on the clipboard through MODEL's program, saying in the hint lane
only a failure (CLIPBOARD-OUTCOME-NOTICE) once the writer knows; with no live
program, that nothing was written."
  (if (null program)
      (show-status model +selection-copy-failed-hint+ :error-p t)
      (nlt:write-clipboard program text
                           (lambda (outcome)
                             (nlk:when-let (notice (clipboard-outcome-notice outcome))
                               (nlt:send program notice))))))

(defun clipboard-outcome-notice (outcome)
  "The SYSTEM-NOTICE-MSG a clipboard write's OUTCOME (NLT:WRITE-CLIPBOARD)
lands on the loop thread, or NIL: a clipboard tool or the terminal's OSC 52
took the text and there is nothing to say; neither did, and the failure
stands in the composer status."
  (unless (or (and (consp outcome) (eq :command (first outcome))) (eq :osc52 outcome))
    (make-instance 'system-notice-msg :text +selection-copy-failed-hint+ :error-p t :answer t)))

(defun mark-frame-cells (model selection)
  "=> ((ROW FIRST LAST) ...): the frame rows SELECTION washes on MODEL's
frame, each with its first and last column (inclusive), inside
TRANSCRIPT-LANE -- for a drag's mark the shown rows whose lines it holds
(MARK-SPAN), wherever the window has scrolled to."
  (multiple-value-bind (top bottom left right) (transcript-lane model)
    (if-let (span (mark-span model))
      (destructuring-bind ((l1 . c1) . (l2 . c2)) span
        (loop for row from top to bottom
              for line = (transcript-line-at-frame-row model row)
              when (and line (<= l1 line l2))
                collect (list row
                              (if (= line l1) (+ left c1) left)
                              (if (= line l2) (min right (+ left c2)) right))))
      (mark-runs selection top bottom left right))))

;;; --- keyboard select mode ------------------------------------------------
;;; The transcript's words mark from the keyboard as well as under a drag
;;; (Codex's transcript select mode, openai/codex#57221): the
;;; :SELECT-TRANSCRIPT chord sets a cursor on the last words the window shows,
;;; and the keys move it -- h j k l and the arrows by a character or a row,
;;; w b e and Ctrl+Left/Right by words, 0 ^ $ Home End to the ends of a
;;; logical line, the page keys and Ctrl+B/F/U/D by pages, g and G to the
;;; transcript's two ends. v (or Space) marks from the cursor, V marks whole
;;; lines, a Shift+arrow marks as it moves, o swaps the mark's ends, and y,
;;; Enter, Ctrl+C or the copy chord copy it and leave; Esc takes a mark away,
;;; then leaves.
;;;
;;; Nothing here paints a mark of its own: the mark is a drag's -- a screen
;;; mark held on transcript points (MARK-POINTS) -- so the wash, the copy and
;;; the scroll that keeps its words are the ones a drag's mark has, and a mark
;;; standing when the mode opens is taken up as its own. The hardware cursor
;;; parks on the cursor's cell while the mode lasts, the composer names the
;;; keys, and every key is the mode's but the quit chord: no letter reaches
;;; the composer, no Enter submits.

(defstruct (select-state (:constructor make-select-state (cursor &key anchor (unit :char))))
  "A keyboard selection over a transcript: CURSOR the transcript point the
keys move (TRANSCRIPT-POINT), ANCHOR the point its mark opened at or NIL
while nothing is marked, UNIT :CHAR or :LINE (a mark of whole logical
lines), and GOAL the display column a run of row motions keeps."
  cursor anchor (unit :char) goal)

(nlk:define-side-table transcript-select (:weakness :key)
  "Weak memo: chat model -> its SELECT-STATE while the keyboard selects the
transcript's words.")

(defun select-line-text (model line &aux (plains (chat-model-line-plain model)))
  "Transcript LINE's words as a copy reads them (SELECTION-LINE-WORDS): the
gutter's marks and a message's clock blanked, so its display columns are the
lane columns a mark is cut at. Empty past the transcript's lines."
  (if (< -1 line (length plains))
      (selection-line-words model line (aref plains line))
      ""))

(defun select-text-edge (text end)
  "The first or last nonblank character's index, or NIL for a blank line."
  (position #\Space text :test-not #'char= :from-end end))

(defun select-word-char-p (char)
  "Whether CHAR belongs to a word the w, b and e keys step by: a letter or a
digit of any script, or `_' -- a run of punctuation, a rule or a bullet is
passed over, as Codex's word motions pass it."
  (or (alphanumericp char) (char= char #\_)))

(defun select-logical-line (model line &aux (plains (chat-model-line-plain model))
                                            (count (length plains)))
  "=> (values FIRST LAST): the first and last transcript lines of the logical
line LINE is a row of -- the rows a wrapped line goes on in
(PLAIN-ROW-CONTINUES) belong to the line above them."
  (let ((first line) (last line))
    (loop while (and (< 0 first count) (plain-row-continues (aref plains first)))
          do (decf first))
    (loop while (and (< -1 (1+ last) count) (plain-row-continues (aref plains (1+ last))))
          do (incf last))
    (values first last)))

(defun select-point (model line index &aux (text (select-line-text model line)))
  "The transcript point at character INDEX of transcript LINE."
  (transcript-point model line (text-display-width (subseq text 0 (min index (length text))))))

(defun select-cursor-position (model state)
  "=> (values LINE INDEX): STATE's cursor on MODEL's lines as they stand now,
its index on the line's last character at most."
  (let* ((point (select-state-cursor state))
         (line (point-line model point))
         (text (select-line-text model line)))
    (values line (min (plain-column-index text (third point)) (max 0 (1- (length text)))))))

(defun select-step-char (model line index delta)
  "=> (values LINE INDEX) one character from LINE's INDEX, DELTA -1 or 1: on
the line while its words go on that way, else the near end of the next line
that has words; NIL past the last."
  (let* ((back (minusp delta))
         (edge (select-text-edge (select-line-text model line) (not back))))
    (if (and edge (if back (> index edge) (< index edge)))
        (values line (+ index delta))
        (select-boundary model back (+ line delta)))))

(defun select-word-edge-p (text index edge)
  "Whether character INDEX of TEXT opens (EDGE :START) or closes (:END) a word."
  (and (< -1 index (length text))
       (select-word-char-p (char text index))
       (let ((beside (if (eq edge :start) (1- index) (1+ index))))
         (not (and (< -1 beside (length text)) (select-word-char-p (char text beside)))))))

(defun select-step-word (model line index delta edge)
  "=> (values LINE INDEX) of the next word's EDGE (:START or :END) from
LINE's INDEX going DELTA (1 or -1), across lines -- w is forward to a
start, b back to one, e forward to an end; NIL when no word is left that way."
  (loop for at = line then (+ at delta)
        while (< -1 at (length (chat-model-line-plain model)))
        do (let ((text (select-line-text model at)))
             (loop for i = (cond ((= at line) (+ index delta))
                                 ((plusp delta) 0)
                                 (t (1- (length text))))
                     then (+ i delta)
                   while (< -1 i (length text))
                   when (select-word-edge-p text i edge)
                     do (return-from select-step-word (values at i))))))

(defun select-line-end (model line end)
  "=> (values LINE INDEX): the first words of LINE's logical line, or with
END its last character -- a row's ends are the wrapped line's."
  (multiple-value-bind (first last) (select-logical-line model line)
    (let ((at (if end last first)))
      (values at (or (select-text-edge (select-line-text model at) end) 0)))))

(defun select-step-rows (model line rows column)
  "=> (values LINE INDEX COLUMN) ROWS lines from LINE, up for a negative ROWS
and clamped to the transcript, at display COLUMN or the line's last character
when it ends before. A row with no words keeps COLUMN itself, the third
value, so a run of rows through a block's padding or a blank between
paragraphs goes straight down the column rather than out to the margin."
  (let* ((at (max 0 (min (1- (length (chat-model-line-plain model))) (+ line rows))))
         (text (select-line-text model at))
         (last (select-text-edge text t)))
    (if last
        (values at (min last (plain-column-index text column)))
        (values at 0 (min column (select-lane-end model))))))

(defun select-boundary (model end &optional from
                        &aux (count (length (chat-model-line-plain model))) (step (if end -1 1)))
  "=> (values LINE INDEX) of the next nonblank text starting on row FROM:
its first character going down, or last going up with END. Without FROM
find the corresponding end of the whole transcript."
  (loop for at = (or from (if end (1- count) 0)) then (+ at step)
        while (< -1 at count)
        do (when-let (index (select-text-edge (select-line-text model at) end))
             (return (values at index)))))

(defun select-text-column (model line end)
  "The first or last nonblank character's display column, or 0."
  (let ((text (select-line-text model line)))
    (if-let (index (select-text-edge text end))
      (text-display-width (subseq text 0 index))
      0)))

(defun select-lane-end (model)
  "The last lane column of a transcript line: as far right as a row motion
keeps its column on a row with no words."
  (multiple-value-bind (top bottom left right) (transcript-lane model)
    (declare (ignore top bottom))
    (- right left)))

(defun sync-select-mark (model state &aux (anchor (select-state-anchor state)))
  "Lay STATE's mark as MODEL's selection, the drag's own shape -- a screen
mark held on transcript points (MARK-SPAN) -- from its anchor to its cursor,
both ends inclusive, or for whole lines from the first logical line's start
to the last one's end; with nothing marked, take the selection down."
  (if (null anchor)
      (progn (setf (chat-model-selection model) nil)
             (forget-mark-points model))
      (let ((cursor (select-state-cursor state))
            ;; The screen cells are the points' to say: MARK-SPAN reads the
            ;; points whenever they ride this very cons.
            (mark (cons (cons 0 0) (cons 0 0))))
        (multiple-value-bind (from to)
            (if (eq :line (select-state-unit state))
                ;; Whole lines, held on their words: from the first line's first
                ;; character to the last one's last, so the wash keeps to the
                ;; text a block stands on and never spills into the margin; the
                ;; rows between are washed across the lane, as a drag's are.
                (let ((first (select-logical-line model (min (point-line model anchor)
                                                             (point-line model cursor))))
                      (last (nth-value 1 (select-logical-line model (max (point-line model anchor)
                                                                         (point-line model cursor))))))
                  (values (transcript-point model first (select-text-column model first nil))
                          (transcript-point model last (select-text-column model last t))))
                (values anchor cursor))
          (setf (chat-model-selection model) mark
                (mark-points model) (cons mark (cons from to)))))))

(defun select-line-band-row (model line &optional unbounded &aux (window (chat-model-band model)))
  "The 0-based band row that shows LINE, inverting the visible source runs.
UNBOUNDED includes a row clipped past the paint, for click-anchor correction."
  (loop with at = (band-window-top-padding window)
        for piece in (band-window-pieces window)
        for (start count) = (and (consp piece) piece)
        when (and (integerp start) (< -1 (- line start) count))
          do (let ((row (+ at (- line start))))
               (return (and (or unbounded (< row (band-window-height window))) row)))
        do (incf at (if (integerp start) count 1))))

(defun reveal-select-line (model line &aux (window (chat-model-band model)))
  "Scroll the transcript window the least that shows LINE, as a scroll moves
it: a found-block pin spent, the follow re-pinned only at the bottom."
  (unless (select-line-band-row model line)
    (clear-transcript-pin model)
    ;; The last piece is the run the window scrolls; a pinned prompt above it
    ;; can take rows, so the step is tried until the line stands.
    (loop repeat 4
          until (select-line-band-row model line)
          do (let ((run (car (last (band-window-pieces window)))))
               (unless (and (consp run) (integerp (first run)))
                 (return))
               (destructuring-bind (start count) run
                 (band-window-scroll window (if (< line start)
                                                (- line start)
                                                (- line (+ start count -1)))))))
    (setf (chat-model-follow-bottom model) (band-window-at-bottom-p window))))

(defun select-move (model state motion)
  "Move STATE's cursor by MOTION, carry its mark to it and scroll the window
to show it. MOTION is :LEFT, :RIGHT, (:ROWS N), :WORD-FORWARD,
:WORD-BACKWARD, :WORD-END, :LINE-START, :LINE-END, :BEGINNING or :END."
  ;; A motion up first grows the projection the way a scroll up does, so the
  ;; rows above the window's first are there to move onto; the points keep
  ;; the cursor on its words while the lines under it renumber.
  (when (or (member motion '(:word-backward :beginning))
            (and (consp motion) (minusp (second motion))))
    (setf (chat-model-follow-bottom model) nil)
    (grow-transcript-projection model :whole (eq motion :beginning)))
  (multiple-value-bind (line index) (select-cursor-position model state)
    (let ((rows (and (consp motion) (second motion)))
          (column (or (select-state-goal state) (third (select-state-cursor state)))))
      (multiple-value-bind (to at to-column)
          (cond (rows (select-step-rows model line rows column))
                (t (ecase motion
                     (:left (select-step-char model line index -1))
                     (:right (select-step-char model line index 1))
                     (:word-forward (select-step-word model line index 1 :start))
                     (:word-backward (select-step-word model line index -1 :start))
                     (:word-end (select-step-word model line index 1 :end))
                     (:line-start (select-line-end model line nil))
                     (:line-end (select-line-end model line t))
                     (:beginning (select-boundary model nil))
                     (:end (select-boundary model t)))))
        (when to
          (setf (select-state-cursor state) (if to-column
                                                 (transcript-point model to to-column)
                                                 (select-point model to at))
                ;; A run of row motions keeps the column it set out from.
                (select-state-goal state) (and rows column))
          (sync-select-mark model state)
          ;; G is the tail as End is: the window lands on the bottom, the
          ;; follow pinned again, and the cursor's line shown from there.
          (when (eq motion :end) (pin-transcript-bottom model))
          (reveal-select-line model to))))))

(defun select-toggle-mark (model state unit)
  "v and V: open a mark of UNIT at the cursor; the same key again takes it
away, and the other changes the standing mark's unit."
  (cond ((null (select-state-anchor state))
         (setf (select-state-anchor state) (select-state-cursor state)
               (select-state-unit state) unit))
        ((eq unit (select-state-unit state))
         (setf (select-state-anchor state) nil))
        (t (setf (select-state-unit state) unit)))
  (sync-select-mark model state))

(defun select-swap-ends (model state)
  "o: the cursor goes to the mark's other end, which stands where it was."
  (when-let (anchor (select-state-anchor state))
    (setf (select-state-anchor state) (select-state-cursor state)
          (select-state-cursor state) anchor
          (select-state-goal state) nil)
    (sync-select-mark model state)
    (reveal-select-line model (point-line model anchor))))

(defun begin-transcript-select (model)
  "Open the keyboard selection on MODEL's transcript: a mark standing is
taken up as its own, the cursor on its later end; else the cursor stands on
the first words of the last line the window shows. With no words to select
it says so and opens nothing. => whether it opened."
  (let* ((window (chat-model-band model))
         (span (mark-span model))
         (mark (chat-model-selection model))
         (ends (cond (span (cons (transcript-point model (caar span) (cdar span))
                                 (transcript-point model (cadr span) (cddr span))))
                     (mark (let ((from (frame-cell-point model (car mark)))
                                 (to (frame-cell-point model (cdr mark))))
                             (and from to (cons from to))))))
         (line (unless ends
                 (loop with pad = (band-window-top-padding window)
                       for row downfrom (- (band-window-height window) pad 1) to 0
                       for line = (band-window-row-index window row)
                       when (and line (select-text-edge (select-line-text model line) nil))
                         return line))))
    ;; A notice that is news (a turn's `Completed') gives the mode's own line
    ;; its place at once; a held one, a failure, stays to be read.
    (when (and (or ends line) (chat-model-composer-status model)
               (not (composer-status-held (chat-model-composer-status model))))
      (setf (chat-model-composer-status model) nil))
    (cond
      (ends
       ;; The cursor stands on the mark's last character, never past it.
       (let* ((to (cdr ends))
              (at (point-line model to))
              (text (select-line-text model at))
              (last (select-text-edge text t))
              (state (make-select-state
                      (select-point model at (min (or last 0) (plain-column-index text (third to))))
                      :anchor (car ends))))
         (setf (transcript-select model) state)
         (sync-select-mark model state)
         t))
      (line
       (setf (chat-model-selection model) nil
             (transcript-select model)
             (make-select-state (select-point model line (select-text-edge (select-line-text model line) nil))))
       (forget-mark-points model)
       t)
      (t (show-status model "Nothing to select yet")
         nil))))

(defun end-transcript-select (model &key keep-mark)
  "Close MODEL's keyboard selection: the hardware cursor goes back to the
composer, and the mark goes with the mode unless KEEP-MARK -- a copy leaves
what it took washed, as a drag's release does."
  (forget-transcript-select model)
  (unless keep-mark
    (setf (chat-model-selection model) nil)
    (forget-mark-points model)))

(defun select-copy (model state &key leave)
  "y, Enter, Ctrl+C and the copy chord: copy the mark and leave, the mark
kept; with nothing marked, LEAVE leaves and anything else does nothing."
  (cond ((select-state-anchor state)
         (copy-frame-selection model)
         (end-transcript-select model :keep-mark t))
        (leave (end-transcript-select model))))

(defun transcript-select-key (model key mod &aux (state (transcript-select model)))
  "One key pressed while MODEL's keyboard selection runs, KEY and MOD the
press's code and modifiers => T when the selection took it, which every key
but the quit chord is: a letter it has no use for types nothing."
  (let* ((ctrl (nlt:mod-contains mod nlt:+mod-ctrl+))
         (alt (nlt:mod-contains mod nlt:+mod-alt+))
         (shift (nlt:mod-contains mod nlt:+mod-shift+))
         (height (max 1 (band-window-height (chat-model-band model))))
         (page (max 1 (1- height)))
         (half (ceiling height 2)))
    ;; A letter's case says its key, whatever the shift bit says (KEYBIND-
    ;; MATCHES-P's rule), so V and v, G and g are told apart by the character.
    (flet ((char-key (char) (and (not ctrl) (not alt) (eql key char)))
           (ctrl-key (char) (and ctrl (not alt) (characterp key) (char-equal key char))))
      (let ((motion (cond ((or (ctrl-key #\b) (and (eq key :page-up) (not ctrl))) (list :rows (- page)))
                          ((or (ctrl-key #\f) (and (eq key :page-down) (not ctrl))) (list :rows page))
                          ((ctrl-key #\u) (list :rows (- half)))
                          ((ctrl-key #\d) (list :rows half))
                          ((and (or ctrl alt) (eq key :left)) :word-backward)
                          ((and (or ctrl alt) (eq key :right)) :word-forward)
                          ((and ctrl (eq key :home)) :beginning)
                          ((and ctrl (eq key :end)) :end)
                          ((or ctrl alt) nil)
                          ((or (eq key :left) (char-key #\h)) :left)
                          ((or (eq key :right) (char-key #\l)) :right)
                          ((or (eq key :up) (char-key #\k)) (list :rows -1))
                          ((or (eq key :down) (char-key #\j)) (list :rows 1))
                          ((char-key #\w) :word-forward)
                          ((char-key #\b) :word-backward)
                          ((char-key #\e) :word-end)
                          ((or (eq key :home) (char-key #\0) (char-key #\^)) :line-start)
                          ((or (eq key :end) (char-key #\$)) :line-end)
                          ((char-key #\g) :beginning)
                          ((char-key #\G) :end))))
        (cond
          ;; The chord that opened the mode closes it, as Ctrl+S does the picker.
          ((model-key-matches-p model :select-transcript key mod)
           (end-transcript-select model))
          ((or (model-key-matches-p model :copy-selection key mod)
               (ctrl-key #\c) (char-key #\y) (and (eq key :enter) (not ctrl) (not alt)))
           (select-copy model state :leave (not (char-key #\y))))
          ((eq key :escape)
           (if (select-state-anchor state)
               (select-toggle-mark model state (select-state-unit state))
               (end-transcript-select model)))
          ((char-key #\q) (end-transcript-select model))
          ((or (char-key #\v) (char-key #\Space)) (select-toggle-mark model state :char))
          ((char-key #\V) (select-toggle-mark model state :line))
          ((char-key #\o) (select-swap-ends model state))
          (motion
           ;; A Shift+arrow marks as it goes: the first one opens the mark.
           (when (and shift (member key '(:left :right :up :down))
                      (null (select-state-anchor state)))
             (select-toggle-mark model state :char))
           (select-move model state motion))
          ;; The quit chord still quits; Ctrl+D, a page here, never does.
          ((model-key-matches-p model :quit key mod)
           (return-from transcript-select-key nil)))
        t))))

(defun select-cursor-cell (model &aux (state (transcript-select model)))
  "The frame cell (COLUMN . ROW), both 0-based, the keyboard selection's
cursor stands on -- where the hardware cursor parks while the mode lasts --
or NIL while the window does not show its line."
  (when state
    (let* ((point (select-state-cursor state))
           (row (select-line-band-row model (point-line model point))))
      (when row
        (multiple-value-bind (top bottom left right) (transcript-lane model)
          (when (<= (+ top row) bottom)
            (cons (min right (+ left (third point))) (+ top row))))))))

(defun select-key-segs (state)
  "The keys the keyboard selection answers, each a filled cap before its
verb, as STEER-KEY-SEGS lays the running turn's."
  (loop for (cap verb) in (if (select-state-anchor state)
                              '(("o" "swap ends") ("y" "copy") ("esc" "unmark"))
                              '(("v" "mark") ("V" "lines") ("esc" "leave")))
        append (list (make-seg :text (format nil " ~a " cap) :tone :key-chip)
                     (make-seg :text (format nil " ~a  " verb) :tone :muted))))

(defun range-target (ranges index)
  "The TARGET of the (START END TARGET) in RANGES whose span holds INDEX, or NIL."
  (loop for (start end target) in ranges when (<= start index (1- end)) return target))

(defun frame-target-at-position (model x y)
  "The target at 1-based frame X,Y, recorded on that exact painted row.
Character ranges come from the painter's clipped segments; screen columns
are resolved through the frame's plain lane, including wide Unicode."
  (when (and (integerp x) (integerp y)
             (<= 1 x (frame-width model)) (<= 1 y (frame-height model)))
    ;; The plain lane first: reading it composes a frame that was never painted.
    (let ((plains (frame-plain-rows model)))
      (range-target (plain-row-links (aref (frame-lane-rows (frame-lanes model)) (1- y)))
                    (plain-column-index (aref plains (1- y)) (1- x))))))

(defun link-at-position (model line column &aux (plains (chat-model-line-plain model)))
  "The target painted at transcript visual LINE, display COLUMN, or NIL: the
ranges LLINE-ROWS recorded on that line's plain row."
  (when (and (integerp line) (< -1 line (length plains)) column)
    (let ((plain (aref plains line)))
      (range-target (plain-row-links plain) (plain-column-index plain column)))))

(defun open-target (uri &aux (path (file-uri-path uri)))
  "Hand URI — an http(s) page, or a file: target naming a file or a folder —
to the platform's own opener, detached with its output in the cache's
nodecode/open-url.log."
  ;; A folder reaches the operator's file manager and a file the program its
  ;; type is registered to; where the desktop answers a file with a chooser,
  ;; that chooser is what appears. The default handler decides, always: no
  ;; list of programs is kept here, and no host path is baked in. => T when
  ;; the opener started, else the keyword naming the refusal — :MISSING for a
  ;; file: target that is not there any more, :NO-OPENER for a POSIX shell
  ;; with neither WAYLAND_DISPLAY nor DISPLAY, which is an ssh session, or an
  ;; opener that would not start.
  ;;
  ;; A path is probed natively, never as a pathname: a `*' or a `[' in a file
  ;; name is a character here, the way it is everywhere else in this file.
  (if (and path
           (not (ignore-errors (uiop:probe-file* (uiop:parse-native-namestring path)))))
      :missing
      (let* ((target (or path uri))
             (command #+win32 (list "rundll32" "url.dll,FileProtocolHandler" target)
                      #+darwin (list "open" target)
                      #-(or win32 darwin)
                      (and (some (lambda (variable &aux (value (uiop:getenv variable)))
                                   (and value (plusp (length value))))
                                 '("WAYLAND_DISPLAY" "DISPLAY"))
                           (list "xdg-open" target))))
        (if (and command
                 (nlk:spawn-detached command (nlk:cache-path "nodecode/open-url.log")))
            t
            :no-opener))))

(defun open-refusal-hint (uri outcome &aux (path (file-uri-path uri)))
  "What a refused open says in the transient lane: which of the two things
it could not do, and why."
  ;; A click that did nothing has to say so — silence is what the operator
  ;; already reported as a broken click.
  (cond ((eq :missing outcome)
         (format nil "Not there any more — ~a" (home-abbreviated (or path uri))))
        (path "Nothing here opens files — drag across the path to copy it")
        (t "No browser to open links here — drag across one to copy it")))

(defun open-target-or-say (model uri &aux (outcome (open-target uri)))
  "Open URI (OPEN-TARGET), or say in MODEL's status why it did not open."
  (unless (eq t outcome)
    (show-status model (open-refusal-hint uri outcome))
    (render-state model)))

(defun render-disclosure-at-cursor (model owner line y)
  "Reproject a toggled disclosure without moving its clicked owner at Y."
  (let* ((refs (chat-model-line-rows model))
         (relative (- line (or (position owner refs :test #'eq) line)))
         (window (chat-model-band model)))
    (clear-transcript-pin model)
    (setf (chat-model-follow-bottom model) nil)
    (render-state model)
    (let* ((refs (chat-model-line-rows model))
           (start (or (position owner refs :test #'eq)
                      (when-let (group (row-groups owner))
                        (position group refs :test #'eq))))
           (target (when start
                     (+ start (min relative
                                   (1- (loop for i from start below (length refs)
                                             while (eq (aref refs i) (aref refs start)) count t))))))
           (wanted (- y 4)))
      (when target
        ;; Invert the shared piece lane, including pinned prompt separators.
        ;; The first estimate puts the title inline; the correction accounts
        ;; for the prompt's synthetic rows without duplicating its policy.
        (loop with offset = (- target wanted)
              repeat 3
              do (setf (band-window-top window)
                       (if (<= offset 0) (1- offset)
                           (min offset (band-window-max-offset window))))
                 (let ((actual (select-line-band-row model target t)))
                   (unless (and actual (/= actual wanted)) (return))
                   (incf offset (- actual wanted))))))))

(defun picker-dialog-command (kind)
  "The footer command a picker of KIND belongs to: a footer cell's repeat
click cancels the dialog its command opened. A kind is its command's name,
but /models walks three: its provider list, a provider's models and the
auxiliary model's."
  (case kind
    ((:model-providers :models :auxiliary-models) "models")
    (t (and kind (string-downcase (string kind))))))

(defun run-click-command (model name)
  "Run slash command NAME as a click on a footer or home-view hint does:
its notice said in the status; a click never hands the program a command."
  (multiple-value-bind (notice cmd) (execute-slash-command model name "")
    (when notice (show-status model notice))
    (when cmd (error "Clicked command ~a unexpectedly returned a program command" name))))

(defun toggle-clicked-item (model item line y)
  "Open or close the clicked disclosure without moving its title from Y."
  (if (restorable-prompt-p model item)
      (when-let (notice (slash-tree-op model)) (show-status model notice))
      (let* ((group (row-groups item))
             (current (chat-model-expanded-tool-call model))
             (group-p (tool-group-p item))
             (key (cond (group-p (tool-group-key item))
                        ((eq :tool-call (transcript-row-kind item)) (tool-row-expand-key item))
                        (t item))))
        (setf (chat-model-expanded-tool-call model)
              (cond ((and group-p (eq :process (first key)))
                     ;; Closing the run closes its members; opening keeps an open member.
                     (cond ((tool-group-open-p item current) nil)
                           ((tool-group-open-p item (open-key current)) (open-key current))
                           (t key)))
                    ((and group (not group-p) (eq :process (first group.key))
                          (not (tool-group-open-p group current)))
                     ;; A member of a closed run opens on its own.
                     (unless (equal key (open-key current)) (list :fold key)))
                    ((and group-p (eq :mutation (first key)) (tool-group-open-p item current))
                     (and group (tool-group-key group)))
                    ((not (equal key current)) key)
                    ((and group (not (eq group item))) group.key)))
        (render-disclosure-at-cursor model item line y))))

(defun release-frame-target (model uri &optional armed-suggestion)
  "Activate a target still under the release on the composed frame."
  (case (and (consp uri) (car uri))
    (:dialog-tab (picker-tab-pick model (cdr uri)))
    (:key (hint-key-press (cdr uri)))
    (:cancel-deep-search
     (cancel-composer-deep-search model (cdr uri))
     nil)
    (:suggestion
     (let* ((index (cdr uri))
            (rows (composer-suggestions-for model))
            (at (and (< -1 index (length rows)) (nth index rows)))
            (chosen (cond ((null armed-suggestion) (and at index))
                          ((and at (string= armed-suggestion (composer-suggestion-text at))) index)
                          (t (position armed-suggestion rows
                                       :key #'composer-suggestion-text :test #'string=)))))
       (when chosen
         (setf (chat-model-slash-selection model) chosen)
         (nlt:make-key-press-msg :code :enter))))
    (:command
     (let* ((dialog (chat-model-dialog model))
            (kind (and (picker-dialog-p dialog) (picker-dialog-kind dialog))))
       ;; The footer's repeat click cancels its picker, even with a query open.
       (if (and kind (string-equal (cdr uri) (picker-dialog-command kind)))
           (dismiss-dialog model (picker-dialog-on-cancel dialog))
           (run-click-command model (cdr uri)))
       (render-state model)))
    (t (open-target-or-say model uri))))

(defun release-pointer-link (model uri x y line column &optional armed-suggestion)
  "Release the pressed link only over the same target; status hints only hover."
  (when (eq uri :status-hint) (return-from release-pointer-link nil))
  (flet ((same-link-p () (and line (equal uri (link-at-position model line column)))))
    (cond
      ((and (consp uri) (eq :diff (first uri)) (same-link-p))
       (let* ((row (transcript-item-at-line model line))
              (group (row-groups row))
              (current (chat-model-expanded-tool-call model))
              (run (and group (eq :process (first group.key))))
              (key (cond ((not (equal uri (open-key current))) uri)
                         (run (tool-row-expand-key row))
                         (t (and group (tool-group-key group))))))
         ;; A file of a call can expand without opening its enclosing run.
         (setf (chat-model-expanded-tool-call model)
               (if (and run (not (tool-group-open-p group current))) (list :fold key) key))
         (render-disclosure-at-cursor model row line y)))
      ((equal uri (frame-target-at-position model x y))
       (release-frame-target model uri armed-suggestion))
      ((and (consp uri) (eq :home (car uri)) (equal uri (home-command-at-position model line column)))
       (if (eq :mark (cdr uri))
           (click-mark model)
           (progn (run-click-command model (cdr uri)) (render-state model))))
      ((same-link-p) (open-target-or-say model uri)))))

(defun release-armed-click (model x y item stop exec link)
  "After capture, confirm only the pressed object under the release cell."
  (let ((armed (chat-model-armed-suggestion model)))
    (disarm-pointer model)
    (multiple-value-bind (line column) (frame-transcript-position model x y)
      (cond
        (item
         (when (and line (eq item (transcript-item-at-line model line)))
           (toggle-clicked-item model item line y)))
        (stop
         (when (and line (eql stop (band-stop-at model line column)))
           (interrupt-band-exec model stop)
           (render-status-frame model)))
        (exec
         (when-let (row (and line (band-exec-row-at model line)))
           (when (eql exec (bg-band-row-shell-session-id row))
             (let ((key (band-row-expand-key row)))
               (setf (chat-model-expanded-tool-call model)
                     (unless (equal key (chat-model-expanded-tool-call model)) key)))
             (render-disclosure-at-cursor model row line y))))
        (link (release-pointer-link model link x y line column armed))))))

(defun handle-mouse-release (model msg &aux (x msg.x) (y msg.y) (dialog (chat-model-dialog model))
                                            (left (eq :left (nlt:mouse-event-button msg)))
                                            (dragged (chat-model-selection-dragged model))
                                            (item (chat-model-pressed-tool-row model))
                                            (stop (chat-model-pressed-stop model))
                                            (exec (chat-model-pressed-exec model))
                                            (link (and left (chat-model-pressed-link model))))
  "Release captures before clicks. A hint or suggestion returns a key to UPDATE."
  (cond
    ((chat-model-scrollbar-drag model) (setf (chat-model-scrollbar-drag model) nil))
    ((composer-drag model)
     (disarm-pointer model)
     (when-let (text (editor-selected-text (chat-model-editor model)))
       (write-model-clipboard model text)))
    ((sheet-dialog-p dialog)
     (disarm-pointer model)
     (multiple-value-bind (column row) (sheet-at model x y)
       (when (and column left)
         (funcall (sheet-dialog-click dialog) model dialog column row))))
    ((and (not dragged) (or item stop exec link))
     (release-armed-click model x y item stop exec link))
    ((and dialog left (not dragged))
     ;; An undragged click is the same confirm path as Enter on that row.
     (setf (chat-model-selection-anchor model) nil)
     (when (dialog-apply-hover model y) (picker-dialog-key model :enter)))
    (t
     (let ((copy (and dragged (chat-model-selection-anchor model))))
       (disarm-pointer model)
       (when (chat-model-selection model)
         (if copy (copy-frame-selection model)
             (progn (setf (chat-model-selection model) nil) (render-state model))))))))
