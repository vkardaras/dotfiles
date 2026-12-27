
;;; Keymaps

;; Global keymaps
(global-set-key (kbd "C-=") 'text-scale-increase)
(global-set-key (kbd "C--") 'text-scale-decrease)
(global-set-key (kbd "<C-wheel-up>") 'text-scale-increase)
(global-set-key (kbd "<C-wheel-down>") 'text-scale-decrease)
(global-set-key (kbd "M-n") #'scroll-up-line)
(global-set-key (kbd "M-p") #'scroll-down-line)
(keymap-global-set "C-." 'completion-at-point)
(keymap-global-set "C-o" 'new-line-below)
(keymap-global-set "C-S-o" 'new-line-above)

;;; Key Bindings

;; Define a command
(defun test-command ()
  (interactive)
  (message "this is a test"))

(defun open-init-file ()
  "emacs init file"
  (interactive)
  (find-file (concat user-emacs-directory "init.el")))

(defun open-emacs-dir ()
  "open emacs directory"
  (interactive)
  (dired user-emacs-directory))

;; Define a sub-keymap
(defvar-keymap vk-prefix-file-map
  :doc "Switch to another buffer, or bookmarked file, or recently opened file"
  "c" 'open-init-file
  "d" 'find-grep-dired
  "e" 'open-emacs-dir
  "f" 'find-file
  "g" 'consult-grep
  "l" 'consult-line
  "o" 'consult-outline
  "r" 'consult-recent-file
  "u" 'sudo-edit-find-file
  "U" 'sudo-edit)

(defvar-keymap vk-prefix-buffer-map
  :doc "My prefix map for bookmarks and buffers"
  "b" 'consult-buffer
  "c" 'clone-indirect-buffer
  "C" 'clone-indirect-buffer-other-window
  "d" 'bookmark-delete
  "i" 'ibuffer
  "k" 'kill-current-buffer
  "K" 'kill-some-buffers
  "l" 'list-bookmarks
  "m" 'bookmark-set
  "n" 'next-buffer
  "o" 'consult-outline
  "p" 'previous-buffer
  "r" 'revert-buffer
  "R" 'rename-buffer
  "s" 'basic-save-buffer
  "S" 'save-some-buffers
  "w" 'bookmark-save)

(defvar-keymap vk-prefix-window-map
  :doc "My prefix map for windows and words"
  "c" 'delete-window
  "s" 'split-window-below
  "v" 'split-window-right
  "h" 'windmove-left
  "j" 'windmove-down
  "k" 'windmove-up
  "l" 'windmove-right
  "H" 'windmove-swap-states-left
  "J" 'windmove-swap-states-down
  "K" 'windmove-swap-states-up
  "L" 'windmove-swap-states-right
  "w" 'other-window
  "d" 'downcase-word
  "u" 'upcase-word
  "=" 'count-words)

(defvar-keymap vk-prefix-toggle-map
  :doc "My prefix map for toggle various windows"
  "v" 'vterm-toggle
  "t" 'treemacs)
  ;;"t" 'test-command)

;; Define a keymap
(defvar-keymap my-test-prefix-map
  :doc "My prefix map"
  "." 'find-file
  ;; "=" 'perspective-map
  "TAB TAB" 'comment-line
  "u" 'universal-argument
  "b" vk-prefix-buffer-map
  "f" vk-prefix-file-map
  "w" vk-prefix-window-map
  "d" 'dired
  "h" help-map
  "t" vk-prefix-toggle-map)

(global-set-key (kbd "M-;") my-test-prefix-map)

;; Set value for sub-keymap in which key
(which-key-add-keymap-based-replacements my-test-prefix-map
  "b" `("Buffer" . ,vk-prefix-buffer-map)
  "f" `("File" . ,vk-prefix-file-map)
  "w" `("Window" . ,vk-prefix-window-map)
  "h" `("Help" . ,help-map))

(provide 'keymaps)
