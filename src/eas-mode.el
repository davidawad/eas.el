;;; eas-mode.el --- native glue: buffers, keys and mouse -> event/v1 -*- lexical-binding: t; -*-

;; Copyright (C) 2026 David Awad
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Part of L6.  `eas-show' displays a view in a buffer: an SVG image
;; with :map hot spots in GUI frames, propertized text in terminals.
;; The glue only translates native input into event/v1 and calls
;; `eas-dispatch'; all behaviour lives in the reducer.
;;
;;   GUI       posn-object-x-y inside the image (divided by its :scale)
;;             -> px; mouse-movement needs `track-mouse', set locally.
;;   terminal  point motion, and xterm-mouse clicks/motion, -> the
;;             pixel centre of the cell.  Drags are built from
;;             down/motion/up (fc-qx1.14: no drag-mouse-1 under tmux).
;;
;; One keymap serves both: + - 0 zoom, [ ] history, < > pan, ESC
;; clears selections, RET clicks at point, g redraws, q quits.  In GUI
;; buffers the arrows pan; in text buffers they move point (hover) and
;; S-arrows pan.  The wheel (xterm-mouse's mouse-4/5 in terminals) and a
;; trackpad pinch zoom around the pointer; horizontal scrolling pans.
;; Redraws are idle-coalesced (spikes 8.8) while the header-line readout
;; updates on every move; text redraws rewrite only the changed cells
;; (`eas-mode-patch-text').
;;
;; Which of svg, text, kitty and sixel a buffer draws with comes from
;; `eas-output' (eas-output.el): the spec's x-eas.output, else the
;; buffer's, else the global value.  The pixel modes draw the SVG over
;; blank cells and handle input exactly as text buffers do: point is
;; the pointer, a cell maps to scene pixels by the terminal's cell size.

;;; Code:

(require 'eas-view)
(require 'eas-svg)
(require 'eas-text)
(require 'eas-zoom)
(require 'eas-crosshair)
(require 'eas-mode-patch)
(require 'eas-mode-strip)
(require 'eas-slice)
(require 'eas-readout)
(require 'eas-gc)
(require 'eas-live)
(require 'eas-output)

(defvar-local eas-mode--view nil "The view this buffer shows.")
(defvar-local eas-mode--timer nil "Pending idle redraw.")
(defvar-local eas-mode--last-px nil "Last pointer position sent.")
(defvar-local eas-mode--last-cell nil "Point's (LINE . COLUMN) when it last hovered.")
(defvar-local eas-mode--pinch nil "Last pinch scale of the current gesture.")
(defvar-local eas-mode--stale nil "Non-nil when the view changed while hidden.")
(defvar-local eas-mode--output nil
  "The `eas-output' mode this buffer draws with, or nil for its target.
nil when `eas-show' was given a target (svg or text) explicitly.")
(put 'eas-mode--output 'permanent-local t)
(defvar-local eas-mode--output-source nil
  "Where this buffer's output mode was asked for, e.g. \"eas-output (global)\".")
(defvar-local eas-mode--caller nil
  "The buffer `eas-show' was called from; its local `eas-output' counts.")
;; A chart buffer's own eas-output survives `eas-view-mode' (g reads it).
(put 'eas-output 'permanent-local t)
(defvar-local eas-mode--pixel-cells nil
  "(COLS . ROWS) of the blank cells a pixel-mode buffer holds now.")

(defun eas-mode--pixel-p ()
  "Non-nil when this buffer draws its SVG as terminal pixels."
  (memq eas-mode--output '(kitty sixel)))

(defun eas-mode--gui-p ()
  "Non-nil when this buffer draws an Emacs image."
  (and (eq (eas-view-target eas-mode--view) 'svg) (not (eas-mode--pixel-p))))

(defun eas-mode--cell ()
  "The cell size [W H]: the scene's, or the terminal's in pixel modes.
In pixel modes it is in layout pixels: the terminal's cell divided by
`eas-output-scale', since the chart is laid out that much smaller and
rasterized to full size."
  (if (eas-mode--pixel-p)
      (let ((cell (eas-output-cell (eas-output-surface-caps (eas-output-surface (current-buffer)))))
            (scale (if (and (numberp eas-output-scale) (> eas-output-scale 0)) eas-output-scale 1)))
        (if (= scale 1)
            (vector (car cell) (cdr cell))
          (vector (/ (car cell) (float scale)) (/ (cdr cell) (float scale)))))
    (plist-get (plist-get (eas-view-scene eas-mode--view) :size) :cell)))

(defun eas-mode-event-px (event &optional snap)
  "Scene pixels of mouse EVENT, or nil when it is not over the chart.
GUI events use `posn-object-x-y' divided by the image :scale; text
events use the cell under the pointer (SNAP as in `eas-mode-point-px')."
  (let* ((posn (event-start event)))
    (if (and (posn-image posn) (posn-object-x-y posn))
        (let* ((xy (posn-object-x-y posn))
               (scale (plist-get (cdr (posn-image posn)) :scale))
               ;; `create-image' leaves :scale `default' when none is given.
               (scale (if (numberp scale) scale 1)))
          ;; A tile knows where it lies in the chart (`eas-slice-frame').
          (let ((origin (or (plist-get (cdr (posn-image posn)) :eas-origin) '(0 . 0))))
            (vector (+ (car origin) (/ (car xy) (float scale)))
                    (+ (cdr origin) (/ (cdr xy) (float scale))))))
      (when-let* ((pos (posn-point posn)))
        (eas-mode-point-px pos snap)))))

(defun eas-mode-point-px (&optional pos snap)
  "Scene pixels at the centre of the text cell at POS (default point).
With SNAP, the datum drawn in the cell when it holds one: a cell is
wider than the click slop, so clicks and presses snap to hit what is
shown.  Point-motion hover snaps too, since hover needs the pointer on a
mark; xterm-mouse motion does not."
  (save-excursion
    (goto-char (or pos (point)))
    (let ((cell (eas-mode--cell)))
      (or (and snap (eas-mode--datum-px (get-text-property (point) 'eas-view)
                                          (get-text-property (point) 'eas-mark)
                                          (get-text-property (point) 'eas-datum)
                                          (current-column) (1- (line-number-at-pos)) cell))
          (vector (* (+ (current-column) 0.5) (aref cell 0))
                  (* (+ (1- (line-number-at-pos)) 0.5) (aref cell 1)))))))

(defun eas-mode--datum-px (view-id mark-id datum col row cell)
  "Pixel of DATUM of MARK-ID in VIEW-ID when it lies in or next to cell COL ROW.
The text renderer pulls glyphs on the plot's edge one cell inward."
  (when-let* ((datum)
              (view (seq-find (lambda (v) (equal (plist-get v :id) view-id))
                              (plist-get (eas-view-scene eas-mode--view) :views)))
              (mark (seq-find (lambda (m) (equal (plist-get m :id) mark-id)) (plist-get view :marks))))
    (cl-loop for item across (plist-get mark :items)
             for d = (plist-get item :datum)
             for k = (and (vectorp d) (seq-position d datum))
             for p = (cond (k (eas-hit--item-point item k)) ((equal d datum) (eas-hit--item-point item nil)))
             when (and p (<= (abs (- (floor (car p) (aref cell 0)) col)) 1)
                       (<= (abs (- (floor (cdr p) (aref cell 1)) row)) 1))
             return (vector (float (car p)) (float (cdr p))))))

(defun eas-mode--send (event)
  "Dispatch EVENT to this buffer's view, reporting failures in the echo area.
Collection waits until Emacs is idle (`eas-gc-defer')."
  (eas-gc-defer)
  (condition-case err
      (eas-dispatch eas-mode--view event)
    (eas-error (message "eas: %s" (plist-get (eas-error-plist err) :message)) nil)))

;;; Rendering

(defun eas-mode--window-size (window target)
  "Size to compile for WINDOW and TARGET, leaving the readout's lines.
A text chart is as wide as WINDOW shows a line whole: its body less
line numbers and, in a terminal, the column the truncation glyph takes
\(`window-max-chars-per-line'), so no line ends in `$' (fc-qx1.52).
A pixel-mode chart (target svg) is as many pixels as those cells."
  (cond
   ((and (eq target 'svg) (with-current-buffer (window-buffer window) (eas-mode--pixel-p)))
    ;; Pixel modes fill the cells a text chart would, at the cell size.
    (let* ((cells (eas-mode--window-size window 'text))
           (cell (with-current-buffer (window-buffer window) (eas-mode--cell))))
      (cons (round (* (plist-get cells :cols) (aref cell 0)))
            (round (* (plist-get cells :rows) (aref cell 1))))))
   ((eq target 'svg)
    (cons (window-body-width window t)
          (- (window-body-height window t) 4
             (* (eas-mode--readout-lines) (with-selected-window window (default-line-height))))))
   (t
    ;; A terminal window with a neighbour to its right also loses the
    ;; vertical-border column: `window-max-chars-per-line' still counts it,
    ;; so a full-width line ends in `$' (seen in neomacs -nw, 2026-10-05).
    (list :cols (max 20 (- (with-selected-window window (window-max-chars-per-line window))
                           (if (and (not (display-graphic-p (window-frame window)))
                                    (window-right window))
                               1 0)))
          ;; The header line counts once: the body excludes it when it is set.
          :rows (max 6 (- (window-body-height window) (eas-mode--readout-lines)
                          (if (buffer-local-value 'header-line-format (window-buffer window)) 0 1)))))))

(defun eas-mode--readout-lines ()
  "Lines this buffer's view reserves for its readout (eas-anj)."
  (if eas-mode--view (eas-readout-max-lines eas-mode--view) 1))

(defun eas-mode--flush-replaced (old new)
  "Drop image OLD from the image cache, unless the image NEW repeats it.
NEW is the image drawn next, or nil.
Each redraw is a new image; without a flush the cache keeps every one
\(fc-qx1.23: +1.28 MB per 800x400 move; fc-qx1.24: about 8 MB per
frame on a 1000x640 NS window).  When NEW has the same :data as OLD, the two
share one cache entry: flushing it would rasterize the same SVG again
\(fc-qx1.24: 90 ms for a hover that changed nothing), so it stays."
  (when (and (eq (car-safe old) 'image) (fboundp 'image-flush)
             (not (and (eq (car-safe new) 'image)
                       (equal (plist-get (cdr old) :data) (plist-get (cdr new) :data)))))
    (image-flush old t)))

(defun eas-mode--same-image-p (old new)
  "Non-nil when image NEW draws as OLD, the image already in the buffer.
Both must have the same SVG data and the same :map hot spots."
  (and (eq (car-safe old) 'image) (eq (car-safe new) 'image)
       (equal (plist-get (cdr old) :data) (plist-get (cdr new) :data))
       (equal (plist-get (cdr old) :map) (plist-get (cdr new) :map))
       (save-excursion (goto-char (point-min)) (forward-line 1) (bolp))))

(defun eas-mode-redraw (&optional buffer)
  "Redraw BUFFER (default current) from its view's scene."
  (with-current-buffer (or buffer (current-buffer))
    (setq eas-mode--timer nil eas-mode--stale nil)
    (let* ((view eas-mode--view) (scene (eas-view-scene view))
           ;; The marks the last update changed: renderers skip comparing
           ;; them, and compare the rest by `eq' (eas-b2s.7).
           (eas-render-cache-dirty (eas-view-dirty view))
           (inhibit-read-only t) (pos (point))
           ;; Text lines change length as labels change: keep point's cell.
           (line (line-number-at-pos)) (col (current-column)))
      (let ((old (get-text-property (point-min) 'display)))
        (cond
         ((not (eas-view-interactive view))
          (eas-slice-forget)
          (eas-mode--flush-replaced old nil) (erase-buffer) (eas-mode--insert-static view))
         ;; Pixels over blank cells: only the strip's line changes (eas-rhy).
         ((eas-mode--pixel-p)
          (eas-slice-forget)
          (eas-mode--flush-replaced old nil)
          (eas-mode--pixel-redraw view scene))
         ;; Tiles: only those the frame changed rasterize again (eas-e3s).
         ((and (eas-mode--gui-p) (eas-slice-p))
          (let ((map (eas-svg-hot-spots scene)))
            (unless (plist-get (cdr-safe old) :eas-origin) (eas-mode--flush-replaced old nil))
            (eas-slice-redraw scene (eas-svg-render scene) map
                              (and (display-graphic-p) (eas-svg-theme-from-faces))
                              (eas-mode-strip-string view))
            (eas-mode--hot-spot-keys (list 'image :map map))))
         ((eas-mode--gui-p)
          (eas-slice-forget)
          (let ((image (eas-svg-image scene :scale 1)))
            (if (eas-mode--same-image-p old image)
                ;; The same picture and hot spots: leave the image be.
                (progn (goto-char (point-min)) (forward-line 1)
                       (delete-region (point) (point-max))
                       (insert (eas-mode-strip-string view)))
              (eas-mode--flush-replaced old image)
              (erase-buffer)
              (insert-image image "[chart]")
              (insert "\n" (eas-mode-strip-string view)))
            (eas-mode--hot-spot-keys image)))
         ;; Terminal hover moves one column: rewrite only changed cells (fc-qx1.14).
         ;; A live frame (a push, a tick) defers collection as an event
         ;; does: at 4 frames a second the default threshold collected
         ;; every other frame, most of each frame's time (eas-b2s.5).
         (t (eas-gc-defer)
            (eas-slice-forget)
            (eas-mode--flush-replaced old nil)
            (eas-mode-patch-lines (nconc (eas-text-render-rows scene) (list (eas-mode-strip-string view)))))))
      (if (eas-mode--gui-p) (goto-char (min pos (point-max)))
        (goto-char (point-min))
        (forward-line (1- line))
        (move-to-column col))
      (eas-mode--readout))))

(defcustom eas-pixel-font "sans-serif"
  "Font family of kitty and sixel charts whose spec sets no config.font.
\"sans-serif\" draws Arial, \"serif\" Times New Roman, \"monospace\"
Courier New; any other value is used as the family name, e.g.
\"Helvetica Neue\".  A spec's config.font overrides it."
  :type 'string
  :group 'eas)

(defun eas-mode--pixel-font-into-spec (view)
  "Give VIEW's spec config.font `eas-pixel-font' when it names none.
Layout measures text in the config's font; the pixel theme's font only
draws it.  Without this a wider font (a monospace one) is laid out with
Arial's widths and its legend labels overlap."
  (let* ((spec (eas-view-spec view))
         (config (and (eas-object-p spec) (plist-get spec :config))))
    (when (and (eas-object-p spec) (stringp eas-pixel-font)
               (not (and (eas-object-p config) (stringp (plist-get config :font)))))
      (setf (eas-view-spec view)
            (plist-put (copy-sequence spec) :config
                       (plist-put (copy-sequence (if (eas-object-p config) config nil))
                                  :font eas-pixel-font))
            (eas-view-spec-hash-cache view) nil))))

(defun eas-mode--pixel-theme ()
  "The SVG theme in a pixel mode: the faces' colours when the terminal has them."
  (when (eas-output--background)
    (plist-put (eas-svg-theme-from-faces) :font eas-pixel-font)))

(defun eas-mode--pixel-redraw (view scene)
  "Draw VIEW's SCENE as pixels over blank cells, the strip on the line after.
The blank cells are rewritten only when their size changes, so
redisplay paints nothing under the image."
  (let* ((size (eas-view-size view))
         (cell (eas-mode--cell))
         (cells (cons (max 1 (floor (+ (/ (car size) (float (aref cell 0))) 0.01)))
                      (max 1 (floor (+ (/ (cdr size) (float (aref cell 1))) 0.01)))))
         (blank (eas-output-cells (car cells) (cdr cells))))
    (if (and (equal cells eas-mode--pixel-cells) (> (buffer-size) (length blank)))
        (delete-region (1+ (length blank)) (point-max))
      (erase-buffer)
      (insert blank)
      (setq eas-mode--pixel-cells cells))
    (goto-char (point-max))
    (insert (eas-mode-strip-string view))
    (eas-output-set-image (current-buffer) (eas-svg-render scene (eas-mode--pixel-theme))
                          (car cells) (cdr cells))))

(defun eas-mode--insert-static (view)
  "Insert why VIEW is static, after bin/chart's image if one was drawn.
There is an image only when `eas-static-fallback' is non-nil."
  (let ((fallback (eas-view-fallback view)))
    (when (and (plist-get fallback :data) (display-graphic-p) (image-type-available-p 'svg))
      (insert-image (create-image (plist-get fallback :data) 'svg t) "[chart]")
      (insert "\n"))
    (insert "Static chart (not interactive): the native engine does not support\n")
    (seq-doseq (w (eas-view-warnings view))
      (insert (format "  %s at %s\n" (or (plist-get w :feature) (plist-get w :code)) (plist-get w :path))))
    (when-let* ((err (plist-get fallback :error)))
      (insert (format "No static image (%s): %s\n" (plist-get err :code) (plist-get err :message))))))

(defvar eas-view-mode-map)

(defvar-local eas-mode--hot-spot-map nil
  "The local map binding hot-spot ids: (KEYMAP . IDS), IDS a hash table.")

(defun eas-mode--hot-spot-keys (image)
  "Bind IMAGE's :map area ids so clicks on hot spots reach the reducer.
The buffer keeps one map: a redraw binds only ids no earlier frame
bound (eas-b2s.2: rebinding 1000 points took 60 ms a frame)."
  (unless (and eas-mode--hot-spot-map (eq (current-local-map) (car eas-mode--hot-spot-map)))
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map eas-view-mode-map)
      (use-local-map map)
      (setq eas-mode--hot-spot-map (cons map (make-hash-table :test 'eq)))))
  (pcase-let ((`(,map . ,ids) eas-mode--hot-spot-map))
    (dolist (area (plist-get (cdr image) :map))
      (let ((id (nth 1 area)))
        (unless (gethash id ids)
          (puthash id t ids)
          (dolist (key '(mouse-1 down-mouse-1 mouse-movement))
            (define-key map (vector id key) (lookup-key eas-view-mode-map (vector key)))))))))

(defun eas-mode--readout ()
  "Show the hovered datum's readout (or the view id) in the header line.
The readout lists its encoding.tooltip fields (`eas-crosshair-readout').
The values strip under the chart follows the pointer's column."
  (let* ((view eas-mode--view) (hover (plist-get (eas-view-state view) :hover))
         (last (car (eas-view-log view))))
    (setq header-line-format
          (string-trim-right
           (if hover
               (format " %s  %s" (eas-view-id view)
                       (eas-crosshair-format (eas-crosshair-view-readout view)))
             (format " %s  %s" (eas-view-id view) (or (plist-get last :summary) "")))))
    (eas-mode-strip-update view)))

(defun eas-mode--schedule (view)
  "Coalesce a redraw of every buffer showing VIEW.
A hidden buffer is only marked stale; it redraws when shown (eas-live)."
  (when-let* ((buffer (eas-view-buffer view)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (cond
         ((not (eas-live-visible-p view)) (setq eas-mode--stale t) (eas-live-defer view))
         (eas-mode--timer)
         (t
          (setq eas-mode--timer
                (if noninteractive (progn (eas-mode-redraw buffer) nil)
                  (run-with-idle-timer 0 nil #'eas-mode-redraw buffer)))))))))

(add-hook 'eas-view-changed-functions #'eas-mode--schedule)

(defun eas-mode--wake (view)
  "Redraw VIEW's buffer when it changed while hidden."
  (when-let* ((buffer (eas-view-buffer view)))
    (when (and (buffer-live-p buffer) (buffer-local-value 'eas-mode--stale buffer))
      (eas-mode-redraw buffer))))

(add-hook 'eas-live-wake-functions #'eas-mode--wake)

;;; Commands

(defun eas-mode-pointer (event)
  "Translate mouse motion EVENT into pointermove."
  (interactive "e")
  (when-let* ((px (eas-mode-event-px event)))
    (unless (equal px eas-mode--last-px)
      (setq eas-mode--last-px px)
      (eas-mode--send (list :type "pointermove" :px px))
      (eas-mode--readout))))

(defun eas-mode-down (event)
  "Translate a mouse press EVENT into pointerdown."
  (interactive "e")
  (when-let* ((px (eas-mode-event-px event t)))
    (eas-mode--send (list :type "pointerdown" :px px))))

(defun eas-mode-up (event)
  "Translate a mouse release (or drag end) EVENT into pointerup."
  (interactive "e")
  (when-let* ((px (eas-mode-event-px (if (memq 'drag (event-modifiers event))
                                           (list (car event) (event-end event))
                                         event)
                                       t)))
    (eas-mode--send (list :type "pointerup" :px px))
    (eas-mode--readout)))

(defun eas-mode-dblclick (event)
  "Translate a double click EVENT into dblclick."
  (interactive "e")
  (when-let* ((px (eas-mode-event-px event t)))
    (eas-mode--send (list :type "dblclick" :px px))))

(defun eas-mode-wheel (event)
  "Translate wheel EVENT into wheel zoom around the pointer."
  (interactive "e")
  (when-let* ((px (eas-mode-event-px event)))
    (eas-mode--send (list :type "wheel" :px px :delta (eas-zoom-wheel-delta event)))))

(defun eas-mode-pinch (event)
  "Translate a trackpad pinch EVENT into wheel zoom around the pointer.
EVENT is (pinch POSITION DX DY SCALE ANGLE); SCALE is relative to the
gesture's start, so each event zooms by its change from the last."
  (interactive "e")
  (let ((scale (nth 4 event)))
    (when (or (null eas-mode--pinch) (and (= scale 1.0) (zerop (nth 2 event)) (zerop (nth 3 event))))
      (setq eas-mode--pinch 1.0))
    (let ((delta (eas-zoom-pinch-delta scale eas-mode--pinch)))
      (setq eas-mode--pinch scale)
      (when-let* (((/= delta 0)) (px (eas-mode-event-px event)))
        (eas-mode--send (list :type "wheel" :px px :delta delta))))))

(defun eas-mode-hscroll (event)
  "Translate horizontal scroll EVENT into a pan along x."
  (interactive "e")
  (eas-mode--send (list :type "key" :key (if (memq (event-basic-type event) '(wheel-left mouse-6))
                                               "left" "right"))))

(defun eas-mode-key ()
  "Send the key that invoked this command as an event/v1 key."
  (interactive)
  (let* ((key (this-command-keys-vector)) (k (aref key (1- (length key)))))
    (eas-mode--send (list :type "key"
                            :key (pcase k
                                   ((or 'left 'S-left ?<) "left") ((or 'right 'S-right ?>) "right")
                                   ((or 'up 'S-up) "up") ((or 'down 'S-down) "down")
                                   ((or 27 'escape) "escape") (_ (string k)))))))

(defun eas-mode-arrow ()
  "Pan in GUI buffers; move point (hover) in text buffers."
  (interactive)
  (if (eas-mode--gui-p) (eas-mode-key)
    (pcase (aref (this-command-keys-vector) 0)
      ('left (backward-char)) ('right (forward-char))
      ('up (line-move -1)) ('down (line-move 1)))))

(defun eas-mode-click-at-point ()
  "Click at point (terminal RET)."
  (interactive)
  (eas-mode--send (list :type "click" :px (eas-mode-point-px nil t))))

(defun eas-mode--post-command ()
  "In text buffers, moving point is hovering.
Only a move to another cell hovers: mouse events (xterm-mouse) carry
their own pointer, and a key pressed after them keeps the mouse's hover."
  (when (and eas-mode--view (not (eas-mode--gui-p)))
    (let ((cell (cons (line-number-at-pos) (current-column))))
      (cond ((consp last-command-event) (setq eas-mode--last-cell cell))
            ((not (equal cell eas-mode--last-cell))
             (setq eas-mode--last-cell cell)
             ;; Hover needs the pointer on a mark (fc-qx1.34): a cell that
             ;; draws a datum aims at it, as clicks do.
             (let ((px (eas-mode-point-px nil t)))
               (unless (equal px eas-mode--last-px)
                 (setq eas-mode--last-px px)
                 (eas-mode--send (list :type "pointermove" :px px))
                 (eas-mode--readout))))))))

(defun eas-mode-refresh ()
  "Recompile at the window's size and redraw.
The output mode is resolved again (`eas-output'), so a changed setting
or terminal takes effect."
  (interactive)
  (when eas-mode--output
    (eas-mode--apply-output eas-mode--view (current-buffer) (get-buffer-window) eas-mode--caller))
  (eas-view-resize eas-mode--view
                     (eas-mode--window-size (get-buffer-window) (eas-view-target eas-mode--view)))
  (eas-mode-redraw))

(defun eas-mode--follow-window (window)
  "Recompile this buffer's view when WINDOW, showing it, changed size.
Run from `window-size-change-functions' and `window-buffer-change-functions'
\(buffer-locally), so a chart always fills its window: after
`delete-other-windows', a split, a resized frame or a window switched
to the buffer.  WINDOW's buffer is made current: the hook may run
with another buffer current."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (and eas-mode--view (eas-view-interactive eas-mode--view))
        (let* ((target (eas-view-target eas-mode--view))
               (size (eas-mode--window-size window target)))
          (unless (equal size (eas-view-size eas-mode--view))
            (eas-view-resize eas-mode--view size)
            ;; This hook runs inside redisplay: text changed here is not
            ;; shown until the next redisplay, which with no further input
            ;; never comes (a stale half-width chart after
            ;; `delete-other-windows').  Redraw from a timer instead, which
            ;; is followed by a redisplay.
            (let ((buffer (current-buffer)))
              (run-at-time 0 nil (lambda ()
                                   (when (buffer-live-p buffer)
                                     (eas-mode-redraw buffer)))))))))))

(defvar eas-view-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (k '("+" "=" "-" "0" "[" "]" "<" ">")) (define-key map k #'eas-mode-key))
    (dolist (k '([escape] "c")) (define-key map k (lambda () (interactive) (eas-mode--send '(:type "key" :key "escape")))))
    (dolist (k '([left] [right] [up] [down])) (define-key map k #'eas-mode-arrow))
    (dolist (k '([S-left] [S-right] [S-up] [S-down])) (define-key map k #'eas-mode-key))
    (define-key map (kbd "RET") #'eas-mode-click-at-point)
    (define-key map "g" #'eas-mode-refresh)
    (define-key map [mouse-movement] #'eas-mode-pointer)
    (define-key map [down-mouse-1] #'eas-mode-down)
    (define-key map [mouse-1] #'eas-mode-up)
    (define-key map [drag-mouse-1] #'eas-mode-up)
    (define-key map [double-mouse-1] #'eas-mode-dblclick)
    (dolist (k '([wheel-up] [wheel-down] [mouse-4] [mouse-5])) (define-key map k #'eas-mode-wheel))
    (dolist (k '([wheel-left] [wheel-right] [mouse-6] [mouse-7])) (define-key map k #'eas-mode-hscroll))
    (define-key map [pinch] #'eas-mode-pinch)
    map)
  "Keymap shared by GUI and terminal eas buffers.")

(define-derived-mode eas-view-mode special-mode "Eas"
  "Major mode for a live eas chart.  See `eas-view-mode-map'."
  (setq-local track-mouse t)
  (setq truncate-lines t)
  ;; Frames rewrite cells many times a second: nothing to undo (eas-b2s.9).
  (buffer-disable-undo)
  ;; Line numbers would take columns from the chart.
  (when (bound-and-true-p display-line-numbers-mode) (display-line-numbers-mode -1))
  (setq-local display-line-numbers nil)
  (add-hook 'post-command-hook #'eas-mode--post-command nil t)
  (add-hook 'window-size-change-functions #'eas-mode--follow-window nil t)
  (add-hook 'window-buffer-change-functions #'eas-mode--follow-window nil t)
  (add-hook 'kill-buffer-hook #'eas-mode--close-view nil t)
  (eas-mode--reaper-start))

(defun eas-mode--close-view ()
  "Close the view shown in the current buffer, which is being killed.
The view holds the spec, data, plan and scene; once its buffer is gone
nothing draws it, so keeping it in `eas-views' only leaks them."
  (let ((view eas-mode--view))
    (when (and (eas-view-p view) (eq (eas-view-buffer view) (current-buffer))
               (eq (gethash (eas-view-id view) eas-views) view))
      (remhash (eas-view-id view) eas-views))))

(defcustom eas-reap-hidden-after 1800
  "Seconds a chart buffer may stay out of every window before it is killed.
Killing it closes its view (see `eas-mode--close-view').  nil keeps
hidden chart buffers forever."
  :type '(choice (const :tag "Never" nil) (integer :tag "Seconds"))
  :group 'eas)

(defvar eas-mode--reaper nil
  "Timer that kills chart buffers hidden longer than `eas-reap-hidden-after'.")

(defun eas-mode--reaper-start ()
  "Start the hidden chart buffer reaper unless it is running."
  (unless (or noninteractive (and (timerp eas-mode--reaper)
                                  (memq eas-mode--reaper timer-idle-list)))
    ;; A reload loses the variable's timer; never leave the old one running.
    (cancel-function-timers #'eas-mode-reap-hidden)
    (setq eas-mode--reaper (run-with-idle-timer 60 t #'eas-mode-reap-hidden))))

(defun eas-mode-reap-hidden (&optional now)
  "Kill chart buffers no window has shown for `eas-reap-hidden-after'.
NOW (a float time) defaults to the current time.  Return the names of
the buffers killed."
  (when eas-reap-hidden-after
    (let ((now (or now (float-time))) killed)
      (dolist (buffer (buffer-list))
        (when (and (eq (buffer-local-value 'major-mode buffer) 'eas-view-mode)
                   (not (get-buffer-window buffer t)))
          (let ((shown (buffer-local-value 'buffer-display-time buffer)))
            (when (> (- now (if shown (float-time shown) 0)) eas-reap-hidden-after)
              (push (buffer-name buffer) killed)
              (kill-buffer buffer)))))
      (nreverse killed))))

(defvar eas-show-functions nil
  "Hook run with VIEW and its BUFFER after `eas-show' drew VIEW.
Runtime extensions start there what needs a shown view (eas-play's
timer and keys).")

(defvar eas-mode--declared-output (make-hash-table :test 'eq :weakness 'key)
  "View -> the x-eas.output its source spec declared (resolving strips it).")

(defun eas-mode--remember-output (view source)
  "Keep the x-eas.output SOURCE declares for VIEW."
  (unless (eas-view-template view)
    (let* ((spec (cond ((eas-object-p source) source)
                       ((stringp source) (ignore-errors (eas-spec-parse source)))))
           (output (and (eas-object-p spec) (plist-get (plist-get spec :x-eas) :output))))
      (when output (puthash view output eas-mode--declared-output)))))

(add-hook 'eas-view-open-functions #'eas-mode--remember-output)

(defun eas-mode-output-setting (&optional view buffer caller)
  "The `eas-output' value for VIEW and where it comes from: (VALUE . SOURCE).
Precedence: VIEW's spec (or template) x-eas.output, then a buffer-local
`eas-output' in BUFFER (the chart's, default current) or CALLER (the
buffer `eas-show' was called from), then the global value."
  (let* ((view (or view eas-mode--view))
         (buffer (or buffer (current-buffer)))
         (caller (or caller (buffer-local-value 'eas-mode--caller buffer)))
         (template (and view (eas-view-template view) (eas-template-get (eas-view-template view))))
         (spec (and view (gethash view eas-mode--declared-output)))
         (meta (plist-get (plist-get template :meta) :output)))
    (cond (spec (cons spec "x-eas.output of the spec"))
          (meta (cons meta (format "x-eas.output of template %s" (eas-view-template view))))
          ((local-variable-p 'eas-output buffer)
           (cons (buffer-local-value 'eas-output buffer)
                 (format "buffer-local eas-output in %s" (buffer-name buffer))))
          ((and caller (buffer-live-p caller) (local-variable-p 'eas-output caller))
           (cons (buffer-local-value 'eas-output caller)
                 (format "buffer-local eas-output in %s" (buffer-name caller))))
          (t (cons (default-value 'eas-output) "eas-output (global)")))))

(defun eas-mode--apply-output (view buffer window caller)
  "Resolve VIEW's output mode for BUFFER in WINDOW (`eas-output').
CALLER is the buffer `eas-show' was called from.  Set the buffer's
mode and attach or detach its pixel surface; return the target to
compile for.  When the mode cannot show, write why into BUFFER and
signal `eas-output-unsupported' (or `eas-output-invalid'); nothing
reaches the terminal."
  (with-current-buffer buffer
    (pcase-let* ((`(,value . ,source) (eas-mode-output-setting view buffer caller))
                 (resolved
                  (condition-case err
                      (eas-output-resolve value :source source :window window :id (eas-view-id view))
                    (eas-error
                     (eas-output-detach buffer)
                     (let ((inhibit-read-only t))
                       (erase-buffer)
                       (insert (eas-output-error-text err)))
                     (goto-char (point-min))
                     (signal (car err) (cdr err)))))
                 (mode (plist-get resolved :mode)))
      (setq eas-mode--output mode eas-mode--output-source source eas-mode--caller caller)
      (if (memq mode '(kitty sixel))
          (progn (eas-output-attach buffer mode (plist-get resolved :caps))
                 (eas-mode--pixel-font-into-spec view))
        (eas-output-detach buffer))
      (if (eq mode 'text) 'text 'svg))))

(defun eas-show (view &optional target)
  "Show VIEW (an id or view) in its buffer; TARGET overrides svg/text.
Without TARGET the output mode follows `eas-output' (svg in graphic
frames with SVG support and text elsewhere by default; kitty or sixel
pixels in terminals that can show them when asked).  A mode asked for
that the window cannot show signals `eas-output-unsupported', after
writing why into the chart's buffer."
  (let* ((view (eas-view-get view))
         (caller (current-buffer))
         (buffer (get-buffer-create (format "*eas %s*" (eas-view-id view)))))
    (with-current-buffer buffer
      (eas-view-mode)
      (setq eas-mode--view view eas-mode--output nil eas-mode--pixel-cells nil)
      (setf (eas-view-buffer view) buffer))
    (pop-to-buffer buffer)
    (with-current-buffer buffer
      (let ((target (or target
                        (eas-mode--apply-output view buffer (get-buffer-window buffer) caller))))
        (eas-view-resize view (eas-mode--window-size (get-buffer-window buffer) target) target))
      (eas-mode-redraw buffer))
    (run-hook-with-args 'eas-show-functions view buffer)
    buffer))

(provide 'eas-mode)
;;; eas-mode.el ends here
