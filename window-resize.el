;; -*- lexical-binding: t; -*-
(require 'windmove)

(defvar window-resize-step 1 "Resize amount in lines or columns.")
(defvar window-resize-exit nil "Function to exit the active resize map.")

(defun window-resize--resize ()
  "Resize the selected window in the direction of the pressed key."
  (interactive)
  (let* ((event last-input-event)
         (base (event-basic-type event))
         (shift (memq 'shift (event-modifiers event)))
         (dir (pcase base
                ((or 'left ?h) 'left)
                ((or 'right ?l) 'right)
                ((or 'up ?k) 'above)
                ((or 'down ?j) 'below)))
         (horizontal (memq dir '(left right)))
         (window (selected-window))
         (before (window-in-direction
                  (if horizontal 'left 'above) window))
         (after (window-in-direction
                 (if horizontal 'right 'below) window))
         (middle (and before after))
         (leading (memq dir '(left above)))
         target delta)
    (if middle
        ;; Middle window: normal keys grow from indicated edge;
        ;; Shift keys shrink from the opposite edge.
        (setq target (if leading
                         (if shift window before)
                       (if shift before window))
              delta (* window-resize-step
                       (if leading -1 1)))
      ;; Edge window: both directions operate on its shared boundary.
      (setq target (or before window)
            delta (* window-resize-step
                     (if leading -1 1))))
    (condition-case nil
        (adjust-window-trailing-edge target delta horizontal)
      (error (message "Can't resize that window in that direction")))))

(defun window-resize--step-up ()
  "Increase the resize amount."
  (interactive)
  (setq window-resize-step (1+ window-resize-step)))

(defun window-resize--step-down ()
  "Decrease the resize amount, to a minimum of one."
  (interactive)
  (setq window-resize-step (max 1 (1- window-resize-step))))

(defun window-resize--quit ()
  "Exit the resize keymap."
  (interactive)
  (when window-resize-exit
    (funcall window-resize-exit)))

(defun window-resize--cleanup ()
  "Clear the exit function and echo-area hint."
  (setq window-resize-exit nil)
  (message nil))

(defvar window-resize-map nil "Transient window-resize keymap.")

(setq window-resize-map
      (let ((map (make-sparse-keymap)))
        (dolist (key '("<left>" "h" "<right>" "l"
                       "<up>" "k" "<down>" "j"
                       "S-<left>" "H" "S-<right>" "L"
                       "S-<up>" "K" "S-<down>" "J"))
          (define-key map (kbd key) #'window-resize--resize))
        (dolist (binding '(("w" . windmove-up)
                           ("a" . windmove-left)
                           ("s" . windmove-down)
                           ("d" . windmove-right)))
          (define-key map (kbd (car binding)) (cdr binding)))
        (define-key map (kbd "o") #'other-window)
        (dolist (key '("=" "+"))
          (define-key map (kbd key) #'window-resize--step-up))
        (define-key map (kbd "-") #'window-resize--step-down)
        (dolist (key '("q" "RET" "<return>" "C-g"))
          (define-key map (kbd key) #'window-resize--quit))
        map))

(defun window-resize-start ()
  "Activate the transient window-resize keymap."
  (interactive)
  (when window-resize-exit
    (funcall window-resize-exit))
  (setq window-resize-exit
        (set-transient-map window-resize-map t
                           #'window-resize--cleanup))
  (message "Resize: arrows/hjkl | Shift: shrink opposite edge | focus: wasd/o | amount: =/- | exit: q/RET/C-g"))

(provide 'window-resize)
;; (global-set-key (kbd "C-x ^") #'window-resize-start)
