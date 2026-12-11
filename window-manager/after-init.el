;;;; Local extensions to Exordium: Window manager

;;; Frame geometry
(require 'treemacs)

(defconst pg/window-width 120)
(defconst pg/frame-height 120)

(add-to-list 'default-frame-alist `(width . ,pg/window-width))

(defun my/frame-top (frame)
  "Return the top pixel position of FRAME as a plain integer.
The `top' frame parameter can be a cons such as (+ 23) or (- 0)."
  (let ((top (frame-parameter frame 'top)))
    (cond ((consp top) (if (eq (car top) '-)
                           (- (nth 3 (frame-monitor-workarea frame)) (cadr top))
                         (cadr top)))
          ((integerp top) top)
          (t (nth 1 (frame-monitor-workarea frame))))))

(defun my/set-frame-height (frame lines)
  "Set FRAME height to LINES, clamped so the frame fits on its monitor.
Without clamping, a LINES value larger than the display can hold pushes
the mode line and the minibuffer below the bottom of the screen."
  (pcase-let* ((`(,_ ,wa-top ,_ ,wa-height) (frame-monitor-workarea frame))
               (char-height (frame-char-height frame))
               ;; Title bar, menu/tool/tab bars and internal borders: the
               ;; difference between the outer height and the text lines.
               (decorations (max 0 (- (frame-outer-height frame)
                                      (* char-height (frame-height frame)))))
               (top (max wa-top (min (my/frame-top frame)
                                     (+ wa-top wa-height))))
               (available (- (+ wa-top wa-height) top decorations))
               (max-lines (max 10 (floor available char-height))))
    (set-frame-height frame (min lines max-lines))))

(defun my/resize-frame (width height)
  "Resize the selected frame to WIDTH columns and at most HEIGHT lines.
Leave any maximized or fullscreen state first, otherwise the window
manager fights the explicit geometry."
  (let ((frame (selected-frame)))
    (when (frame-parameter frame 'fullscreen)
      (set-frame-parameter frame 'fullscreen nil)
      ;; macOS applies the un-maximize asynchronously; let it land before
      ;; measuring the frame geometry below.
      (redisplay t))
    (set-frame-width frame width)
    (my/set-frame-height frame height)))

(defun frame-show-one-window ()
  "Show a single window"
  (interactive)
  (delete-other-windows)
  ;; doesn't work with multiple monitors, need to find a solution
  ;;(modify-frame-parameters (selected-frame) '((top . 0) (left . 0)))
  (my/resize-frame (+ pg/window-width
                      (if (eq (treemacs-current-visibility) 'visible) 20 0))
                   pg/frame-height))

(global-set-key [(f10)] #'frame-show-one-window)

(defun frame-show-two-windows ()
  "Show two windows"
  (interactive)
  (delete-other-windows)
  ;; doesn't work with multiple monitors, need to find a solution
  ;;(modify-frame-parameters (selected-frame) '((top . 0) (left . 0)))
  (my/resize-frame (+ (* 2 pg/window-width)
                      (if (eq (treemacs-current-visibility) 'visible) 20 0))
                   pg/frame-height)
  (let ((win (split-window-right)))
    (switch-to-other-buffer)))

(global-set-key [(shift f10)] #'frame-show-two-windows)

(defun frame-show-component ()
  "Show all 3 files for a C++ component"
  (interactive)
  (delete-other-windows)
  (toggle-frame-fullscreen)
  (cpp-switch-h-cpp nil)
  (let ((win (split-window-right)))
    (switch-to-other-buffer))
  (cpp-switch-h-cpp t)
  (let ((win (split-window1-right)))
    (switch-to-other-buffer))
  (balance-windows))

(global-set-key [(meta f10)] #'frame-show-component)



;; Distraction-free mode
(use-package darkroom :ensure t :commands darkroom-mode)
(defun distraction-free-mode ()
  (interactive)
  (darkroom-mode 'toggle)
  (toggle-frame-fullscreen))

(global-set-key[(shift f11)] #'distraction-free-mode)




(require 'ace-window)

(setq aw-keys '(49 50 51 52 53 54 55 56 57))

(when (member exordium-theme '(catppuccin-mocha))
  (require 'color-theme-catppuccin)
  (with-catppuccin-colors
   exordium-catppuccin-flavor
   (set-face-attribute 'aw-leading-char-face nil :foreground red :height 4.0 :weight 'bold)))


;;; Split windows

(defun num-windows ()
  "Return the number of windows (unique buffers) in the current frame"
  (length (cl-delete-duplicates (mapcar #'window-buffer (window-list)))))

(defun toggle-window-split ()
  "Switch window split from horizontally to vertically, or vice versa.
i.e. change right window to bottom, or change bottom window to right."
  (interactive)
  (require 'windmove)
  (let ((done))
    (dolist (dirs '((right . down) (down . right)))
      (unless done
        (let* ((win (selected-window))
               (nextdir (car dirs))
               (neighbour-dir (cdr dirs))
               (next-win (windmove-find-other-window nextdir win))
               (neighbour1 (windmove-find-other-window neighbour-dir win))
               (neighbour2 (if next-win (with-selected-window next-win
                                          (windmove-find-other-window neighbour-dir next-win)))))
          ;;(message "win: %s\nnext-win: %s\nneighbour1: %s\nneighbour2:%s" win next-win neighbour1 neighbour2)
          (setq done (and (eq neighbour1 neighbour2)
                          (not (eq (minibuffer-window) next-win))))
          (if done
              (let* ((other-buf (window-buffer next-win)))
                (delete-window next-win)
                (if (eq nextdir 'right)
                    (split-window-vertically)
                  (split-window-horizontally))
                (set-window-buffer (windmove-find-other-window neighbour-dir) other-buf))))))))

;; (defun resplit-vertically ()
;;   "Switch window split from horizontal to vertical, resizing the frame as well"
;;   (interactive)
;;   (if (not (= 2 (num-windows)))
;;       (error "I don't see 2 windows")
;;     (frame-show-two-windows)
;;     (toggle-window-split)))

(defun my-split-window-with-other-buffer (split-function)
  "Call SPLIT-FUNCTION, then display `other-buffer' in the new window."
  (funcall split-function)
  (set-window-buffer (next-window) (other-buffer)))

(defun split-window-horizontally-instead ()
  "Delete other windows, split horizontally and show the other buffer."
  (interactive)
  (save-excursion
    (delete-other-windows)
    (my-split-window-with-other-buffer #'split-window-horizontally)))

(defun split-window-vertically-instead ()
  "Delete other windows, split vertically and show the other buffer."
  (interactive)
  (save-excursion
    (delete-other-windows)
    (my-split-window-with-other-buffer #'split-window-vertically)))

(global-set-key "\C-c3" 'split-window-horizontally-instead)
(global-set-key "\C-c2" 'split-window-vertically-instead)

;;; Window dedication
;; Make a window dedicated so Emacs won't reuse it for other buffers
(global-set-key (kbd "C-c w d") #'exordium-toggle-window-dedicated)



;;; Buffers

(defun kill-other-buffers ()
  "Kill all other buffers."
  (interactive)
  (mapc 'kill-buffer (delq (current-buffer) (buffer-list))))
