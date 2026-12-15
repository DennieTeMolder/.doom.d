;;; $DOOMDIR/+keybindings.el -*- lexical-binding: t; -*-

;;* Global
(map! :n  "C-<right>" #'dtm/move-splitter-right
      :n  "C-<left>"  #'dtm/move-splitter-left
      :n  "C-<down>"  #'dtm/move-splitter-down
      :n  "C-<up>"    #'dtm/move-splitter-up
      :gn "C-l"       #'+nav-flash/blink-cursor

      :i "C-x C-k" #'dtm/cape-keyword-dict
      :i "C-x C-s" #'tempel-complete
      :i "C-x s"   #'jinx-correct

      ;; Custom spell correction using jinx
      :m  "]s"   #'jinx-next
      :m  "[s"   #'jinx-previous

      ;; Free "g l"
      :nv "gl" nil                      ; `evil-lion-left'
      :nv "gL" nil                      ; `evil-lion-right'
      (:prefix ("ga" . "align")         ; overwrites `what-cursor-position'
       :nv "l" #'evil-lion-left
       :nv "r" #'evil-lion-right)

      ;; Move by indentation
      :m "gj" #'dtm/indent-move-forward-same-level
      :m "gk" #'dtm/indent-move-backward-same-level
      :m "gl" #'dtm/indent-move-down
      :m "gh" #'dtm/indent-move-up
      :m "gL" #'dtm/indent-move-block-end
      :m "gH" #'dtm/indent-move-block-start

      ;; Use mouse buttons to go forward/backward through window configs
      :n [mouse-8] #'winner-undo
      :n [mouse-9] #'winner-redo

      ;; Make mouse click behave same in margin is in buffer
      [left-margin mouse-1] (global-key-binding [mouse-1])
      [left-margin mouse-2] (global-key-binding [mouse-2])
      [left-margin mouse-3] (global-key-binding [mouse-3])
      [right-margin mouse-1] (global-key-binding [mouse-1])
      [right-margin mouse-2] (global-key-binding [mouse-2])
      [right-margin mouse-3] (global-key-binding [mouse-3]))

;;* <leader>
(map! :leader
      ;; Spacemacs style M-x
      ;; Old SPC SPC binding (`projectile-find-file') is available under "SPC p f"
      ;; This frees up the "SPC :" to be a fallback for evil-ex
      :desc "M-x"             "SPC" #'execute-extended-command
      :desc "Evil ex command" ":"   #'evil-ex

      ;; General
      :desc "Act all"             "A" #'embark-act-all
      :desc "Repeat last command" "r" #'repeat

      ;; Buffers
      (:prefix "b"
       :desc "Move buffer to workspace" "TAB" #'dtm/buffer-move-to-workspace
       :desc "Kill buffer and window"   "D"   #'kill-buffer-and-window
       :desc "Switch hidden buffer"     "h"   #'dtm/switch-orphan-buffer
       :desc "Other window move"        "o"   #'dtm/buffer-move-to-window
       :desc "Undo history"             "u"   #'vundo
       :desc "Save buffer as root"      "U"   #'doom/sudo-save-buffer)

      ;; Code
      (:prefix "c"
       :desc "Toggle LSP hints"       "h" #'eglot-inlay-hints-mode
       :desc "LSP start"              "l" #'dtm/eglot-start
       :desc "LSP stop"               "L" #'eglot-shutdown
       :desc "Multi-edit symbol"      "m" #'evil-multiedit-match-all
       :desc "Describe error checker" "X" #'dtm/diagnostics-describe)

      ;; File
      (:prefix "f"
       :desc "Delete this file"       "D" #'dtm/delete-this-file
       :desc "Yank working directory" "w" #'dtm/yank-default-directory)

      ;; Git
      (:prefix "g"
       :desc "Toggle status sections" "t" #'dtm/magit-status-toggle-sections
       :desc "Git time machine"       "T" #'git-timemachine-toggle)

      ;; Help
      :desc "Keymap" "h b k" #'embark-bindings-in-keymap

      ;; Insert
      :desc "Snippet" "i s" #'tempel-insert

      ;; Notes/roam
      (:prefix "n"
       :desc "Bibliography" "b" #'citar-open
       (:prefix ("r" . "Roam")
        :desc "Open index"       "o" #'dtm/org-roam-open-index
        :desc "Find file"        "f" #'dtm/org-roam-find-file
        :desc "Search directory" "s" #'dtm/org-roam-grep))

      ;; Open
      (:prefix "o"
       :desc "Folder sidebar"       "s" #'dtm/dirvish-side
       :desc "Find file in sidebar" "S" #'+dired/dirvish-side-and-follow)

      ;; Project
      :desc "List project todos" "p t" #'magit-todos-list

      ;; Search
      (:prefix "s"
       :desc "Search other directory" "D" #'dtm/search-other-dir-select
       :desc "Imenu"                  "i" #'dtm/consult-imenu)

      ;; Toggles
      (:prefix "t"
       :desc "Auto line-breaks"   "a" #'auto-fill-mode
       :desc "Line numbers"       "l" #'dtm/toggle-line-numbers
       :desc "Spell checking"     "s" #'jinx-mode
       :desc "Smooth scrolling"   "S" #'pixel-scroll-precision-mode
       :desc "Trash/delete files" "T" #'dtm/toggle-trash-delete)

      ;; Window management
      (:prefix "w"
       :desc "Kill window and buffer" "D" #'kill-buffer-and-window
                                      "e" #'evil-window-prev
       :desc "Window as frame"        "F" #'tear-off-window
       :desc "Other window"           "o" #'ace-window
                                      "O" #'doom/window-enlargen
                                      "s" #'dtm/split-window-optimally
                                      "S" #'evil-window-split
                                      "T" #'window-layout-rotate-clockwise)

      ;; Workspace
      (:prefix "TAB"
       :desc "Switch to last workspace" "l" #'+workspace/other
       :desc "Load workspace from file" "L" #'+workspace/load)

      ;; Popups
      "/" nil       ; Unbind `+default/search-project' (also bound to "SPC s p")
      (:prefix ("/" . "popup")
       :desc "Show/hide popup" "/" #'+popup/toggle
       :desc "Switch popup"    "." #'dtm/switch-popup-buffer
       :desc "Buffer to popup" "b" #'+popup/buffer
       :desc "Kill popup"      "k" #'dtm/popup-kill
       :desc "Kill other"      "o" #'dtm/popup-only
       :desc "Popup to buffer" "r" #'dtm/popup-raise))

;;* Custom modules
(map! :leader
      ;; :when (modulep! :ui zen-light)
      :desc "Zen/focus mode" "t z" #'+zen-light/toggle

      ;; :when (modulep! :ui keycast)
      ;; :desc "Keycast mode"     "t k" #'keycast-mode
      ;; :desc "Keycast log mode" "t K" #'keycast-log-mode

      ;; :when (modulep! :ui popper)
      ;;"/" nil ; Unbind `+default/search-project' (also bound to "SPC s p")
      ;; (:prefix ("/" . "popup")
      ;;  :desc "Show/hide"           "/" #'popper-toggle-latest
      ;;  :desc "Next"                "n" #'popper-cycle
      ;;  :desc "Kill"                "k" #'+popper/kill-latest-popup-keep-open
      ;;  :desc "Quit"                "q" #'popper-kill-latest-popup
      ;;  :desc "Toggle popup/buffer" "t" #'+popper/toggle-type
      ;;  :desc "Raise"               "r" #'+popper/raise-popup)
      )
