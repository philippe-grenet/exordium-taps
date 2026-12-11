;;;; Package --- summary: A minimal welcome screen at startup -*- lexical-binding: t -*-
;;; Commentary:
;; On a graphical frame, Emacs starts on a `*welcome*' buffer showing the
;; Emacs logo, centred in the window, with a line of text beneath it.  There
;; is no mode line and no cursor.  Any key dismisses it and leaves *scratch*
;; in its place; the key itself is consumed.
;;
;; Inspired by https://xenodium.com/emacs-a-welcoming-experiment/
;;
;; `M-x welcome' shows it again.  The second-brain dashboard of the dashboard
;; tap is still there, as `M-x dashboard'.
;;; Code:

(defgroup my-welcome nil
  "A minimal welcome screen at startup."
  :group 'convenience)

(defcustom my-welcome-at-startup t
  "Whether Emacs should start on the welcome screen rather than *scratch*.
Only ever on a graphical frame.  Set it from ~/.emacs.d/before-init.el:
`custom-file' is read too late to count for the session being started."
  :type 'boolean)

(defcustom my-welcome-logo
  (expand-file-name "emacs.png"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Image shown on the welcome screen, or nil for none.
Defaults to emacs.png in this tap.  The logo that ships with Emacs is
\=(expand-file-name \"images/splash.svg\" data-directory)."
  :type '(choice (const :tag "None" nil) file))

(defcustom my-welcome-logo-width 300
  "Maximum width of the logo, in pixels."
  :type 'natnum)

(defcustom my-welcome-text "Welcome to Emacs!"
  "Text shown beneath the logo, or nil for none."
  :type '(choice (const :tag "None" nil) string))

(defface my-welcome-text
  '((t :inherit shadow :height 1.4))
  "Face of the text beneath the logo.")

(defconst my-welcome-buffer-name "*welcome*"
  "Name of the welcome buffer.")

(defconst my-welcome--ignored-events
  '(switch-frame select-window focus-in focus-out mouse-movement help-echo)
  "Events that reach `welcome-dismiss' without the user pressing anything.")


;;; Drawing

(defun my-welcome--text-width (text frame)
  "Return the width of TEXT in pixels, as displayed in FRAME."
  (if (display-graphic-p frame)
      (string-pixel-width text)
    (* (string-width text) (frame-char-width frame))))

(defun my-welcome--logo (max-width)
  "Return the logo as an image no wider than MAX-WIDTH pixels, or nil."
  (when-let* (((display-graphic-p))
              (file my-welcome-logo)
              ((file-readable-p file))
              (type (image-supported-file-p file)))
    (create-image file type nil
                  :width (min my-welcome-logo-width max-width)
                  :ascent 'center)))

(defun my-welcome--pad (pixels)
  "Return a space PIXELS wide, for centring what follows it."
  (propertize " " 'display `(space :width (,(max 0 pixels)))))

(defun my-welcome--render (&optional window)
  "Draw the welcome screen into the current buffer, centred in WINDOW.
WINDOW defaults to the window showing the current buffer."
  (when-let* ((window (or window (get-buffer-window nil t))))
    (let* ((inhibit-read-only t)
           (frame (window-frame window))
           (width (window-body-width window t))
           (height (window-body-height window t))
           (image (my-welcome--logo (max 100 (- width 80))))
           (image-size (and image (image-size image t frame)))
           (text (and my-welcome-text
                      (propertize my-welcome-text 'face 'my-welcome-text)))
           ;; The text line plus the empty line above it.
           (text-height (if text (* 3 (frame-char-height frame)) 0))
           (top (/ (- height (or (cdr image-size) 0) text-height) 2)))
      (erase-buffer)
      (insert (propertize " " 'display `(space :width 0 :height (,(max 0 top))))
              "\n")
      (when image
        (insert (my-welcome--pad (/ (- width (car image-size)) 2)))
        (insert-image image)
        (insert "\n"))
      (when text
        (insert "\n"
                (my-welcome--pad (/ (- width (my-welcome--text-width text frame)) 2))
                text))
      (set-buffer-modified-p nil)
      (goto-char (point-max)))))

(defun my-welcome--redraw (window)
  "Redraw the welcome screen centred in WINDOW, which has been resized."
  (with-current-buffer (window-buffer window)
    (my-welcome--render window)))


;;; Commands

(defun welcome-dismiss ()
  "Kill the welcome screen and show *scratch* in its place."
  (interactive)
  (unless (memq (event-basic-type last-input-event)
                my-welcome--ignored-events)
    (let ((buffer (get-buffer my-welcome-buffer-name)))
      (switch-to-buffer (get-scratch-buffer-create))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun welcome ()
  "Show the welcome screen."
  (interactive)
  (let ((buffer (get-buffer-create my-welcome-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'welcome-mode)
        (welcome-mode)))
    (switch-to-buffer buffer)
    ;; Render once the buffer is on screen: centring depends on its window.
    (with-current-buffer buffer
      (my-welcome--render))))


;;; Major mode

(defvar welcome-mode-map
  (let ((map (make-sparse-keymap)))
    ;; A default binding: every key, including prefixes such as C-x that
    ;; are bound in the global map, runs `welcome-dismiss'.
    (define-key map [t] #'welcome-dismiss)
    map)
  "Keymap for `welcome-mode'.")

;; Not derived from `special-mode': a parent keymap's explicit bindings (q, g,
;; SPC...) would take precedence over the default binding above.
(define-derived-mode welcome-mode nil "Welcome"
  "Major mode for the welcome screen.  Any key dismisses it."
  (buffer-disable-undo)
  (setq-local buffer-read-only t
              mode-line-format nil
              header-line-format nil
              cursor-type nil
              cursor-in-non-selected-windows nil
              truncate-lines t
              show-trailing-whitespace nil
              indicate-empty-lines nil
              global-hl-line-mode nil)
  (display-line-numbers-mode -1)
  (add-hook 'window-size-change-functions #'my-welcome--redraw nil t))


;;; Opening at startup
;;
;; Same approach as the dashboard tap: `emacs-startup-hook', so that a file
;; named on the command line or a restored desktop takes precedence, and
;; `inhibit-startup-screen', or the GNU splash would replace the welcome.

(defun my-welcome--startup ()
  "Show the welcome screen, unless this session started on something else."
  (when (and my-welcome-at-startup
             (display-graphic-p)
             (not (buffer-file-name (window-buffer))))
    (welcome)))

(when my-welcome-at-startup
  (setq inhibit-startup-screen t)
  (add-hook 'emacs-startup-hook #'my-welcome--startup t))

;;; after-init.el ends here
