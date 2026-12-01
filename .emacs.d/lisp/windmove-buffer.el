;;; windmove-buffer.el --- Directional window moves and buffer moves -*- lexical-binding: t -*-

;; Shared by myInit.org (full config) and quick-init.el (emacs-q).
;; Tested by tests/windmove-buffer-tests.el.
;;
;; Directional moves keep both buffers: left/right place the current buffer
;; above the target; up/down place it to the target's left.  Only the
;; destination group's heights or widths are equalized.  Without a
;; left/right neighbor, create a full-height edge column and equalize the
;; resulting columns.  Compatible split groups remain combinable for
;; subsequent window balancing.  Without an up/down neighbor, or with only
;; one window, do nothing.
;;
;; `my/windmove-buffer-setup-keys' binds, under C-c w:
;;   h j k l      move to the window in that direction (windmove)
;;   s h/j/k/l    swap buffers with that window (windmove)
;;   m h/j/k/l    move the current buffer beside that window (this file)

;;; Code:

(defun my/windmove--edge-column (root direction)
  "Return ROOT's outermost full-height column in DIRECTION."
  (let ((window root))
    (while (and (window-child window)
                (window-combined-p (window-child window) t))
      (setq window (window-child window))
      (when (eq direction 'right)
        (while (window-next-sibling window)
          (setq window (window-next-sibling window)))))
    window))

(defun my/windmove--balance-group (window horizontal)
  "Equalize WINDOW's sibling sizes along the HORIZONTAL axis."
  (let* ((parent (window-parent window))
         (child (window-child parent))
         (children nil))
    (while child
      (push child children)
      (setq child (window-next-sibling child)))
    (setq children (nreverse children))
    (let ((total (apply #'+ (mapcar
                            (lambda (w) (window-total-size w horizontal))
                            children)))
          (count (length children))
          (position 0)
          (index 0))
      (dolist (w (butlast children))
        (setq index (1+ index)
              position (+ position (window-total-size w horizontal)))
        (let ((delta (- (/ (* total index) count) position)))
          (unless (zerop delta)
            (adjust-window-trailing-edge w delta horizontal))
          (setq position (+ position delta))))
      (let ((sizes (mapcar (lambda (w) (window-total-size w horizontal))
                           children)))
        (when (> (- (apply #'max sizes) (apply #'min sizes)) 1)
          (user-error "Cannot equalize destination windows"))))))

(defun my/windmove-buffer (direction)
  "Move the current buffer into a new split beside DIRECTION's neighbor.
Left/right moves split above the neighbor; up/down moves split to its
left.  Close the original window, balance the destination group, and
select the moved buffer.  Without a left/right neighbor, create an edge
column.  Without an up/down neighbor, leave everything unchanged."
  (let* ((source (selected-window))
         (target (window-in-direction direction source nil nil nil))
         (horizontal (memq direction '(up down)))
         (root (frame-root-window (window-frame source)))
         (new-column (and (not target) (not horizontal)
                          (not (window-live-p root))))
         (split-target (if new-column
                           (my/windmove--edge-column root direction)
                         target))
         (split-horizontal (or new-column horizontal)))
    (when (or new-column
              (and target (not (window-minibuffer-p target))))
      (when (or (window-dedicated-p source)
                (and target (window-dedicated-p target))
                (window-parameter source 'window-side)
                (and target (window-parameter target 'window-side)))
        (user-error "Cannot move buffers through dedicated or side windows"))
      (when (< (/ (window-total-size split-target split-horizontal) 2)
               (max (window-min-size source split-horizontal)
                    (window-min-size split-target split-horizontal)))
        (user-error "Destination window is too small to split equally"))
      (let ((configuration (current-window-configuration))
            (overlays (with-current-buffer (window-buffer source)
                        (delq nil
                              (mapcar
                               (lambda (overlay)
                                 (and (eq (overlay-get overlay 'window) source)
                                      overlay))
                               (overlays-in (point-min) (point-max))))))
            completed)
        (unwind-protect
            (let* ((window-combination-limit (if new-column nil
                                               window-combination-limit))
                   (destination (split-window
                                 split-target nil
                                 (if new-column direction
                                   (if horizontal 'left 'above)))))
              (window-swap-states source destination)
              (delete-window source)
              (my/windmove--balance-group destination split-horizontal)
              (select-window destination)
              (setq completed t))
          (unless completed
            (set-window-configuration configuration)
            (dolist (overlay overlays)
              (overlay-put overlay 'window source))))))))

(defun my/windmove-buffer-left ()
  "Move the current buffer above the left neighbor."
  (interactive)
  (my/windmove-buffer 'left))

(defun my/windmove-buffer-right ()
  "Move the current buffer above the right neighbor."
  (interactive)
  (my/windmove-buffer 'right))

(defun my/windmove-buffer-up ()
  "Move the current buffer to the left of the upper neighbor."
  (interactive)
  (my/windmove-buffer 'up))

(defun my/windmove-buffer-down ()
  "Move the current buffer to the left of the lower neighbor."
  (interactive)
  (my/windmove-buffer 'down))

(defun my/windmove-buffer-setup-keys ()
  "Bind the C-c w window and buffer move keys globally.
The windmove commands are autoloaded, so this does not load windmove."
  (dolist (binding '(("C-c w h" . windmove-left)
                     ("C-c w j" . windmove-down)
                     ("C-c w k" . windmove-up)
                     ("C-c w l" . windmove-right)
                     ("C-c w s h" . windmove-swap-states-left)
                     ("C-c w s j" . windmove-swap-states-down)
                     ("C-c w s k" . windmove-swap-states-up)
                     ("C-c w s l" . windmove-swap-states-right)
                     ("C-c w m h" . my/windmove-buffer-left)
                     ("C-c w m j" . my/windmove-buffer-down)
                     ("C-c w m k" . my/windmove-buffer-up)
                     ("C-c w m l" . my/windmove-buffer-right)))
    (global-set-key (kbd (car binding)) (cdr binding))))

(provide 'windmove-buffer)
;;; windmove-buffer.el ends here
