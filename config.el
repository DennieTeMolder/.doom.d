;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-
;;
;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!

;; Load library of personal functions/variables/macros (all prefixed with 'dtm-')
(load! "dtm-lib")

;;* Machine local settings
;; Use float for size as it indicates point size rather then pixels (better scaling)
(defvar dtm-default-font-size 11.0)
(defvar dtm-maximize-on-startup nil)
(defvar dtm-maximize-performance nil)
(defvar dtm-dirvish-local-entries '())

;; Allow above settings to be overridden
(load! "local_vars.el" nil t)

;;* Doom preamble
;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets. It is optional.
;; (setq user-full-name "John Doe"
;;       user-mail-address "john@doe.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom:
;;
;; - `doom-font' -- the primary font to use
;; - `doom-variable-pitch-font' -- a non-monospace font (where applicable)
;; - `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;; - `doom-symbol-font' -- for symbols
;; - `doom-serif-font' -- for the `fixed-pitch-serif' face
;;
;; See 'C-h v doom-font' for documentation and more examples of what they
;; accept. For example:
;;
;;(setq doom-font (font-spec :family "Fira Code" :size 12 :weight 'semi-light)
;;      doom-variable-pitch-font (font-spec :family "Fira Sans" :size 13))
;;
;; If you or Emacs can't find your font, use 'M-x describe-font' to look them
;; up, `M-x eval-region' to execute elisp code, and 'M-x doom/reload-font' to
;; refresh your font settings. If Emacs still can't find your font, it likely
;; wasn't installed correctly. Font issues are rarely Doom issues!
(setq doom-font (font-spec :family "Iosevka Term" :width 'expanded
                           :size dtm-default-font-size)
      doom-variable-pitch-font (font-spec :family "Iosevka Aile" :width 'normal))

(dtm-doom-check-fonts)

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:

;; Settings for smart defaults in `dtm-recommend-theme' & `dtm/consult-theme'
(setq dtm-light-theme 'doom-one-light
      dtm-dark-theme 'doom-vibrant
      dtm-presentation-theme 'doom-tomorrow-day
      dtm-alternative-light-theme 'doom-flatwhite
      dtm-alternative-dark-theme 'doom-monokai-ristretto)

;; Load theme based on custom function
(setq doom-flatwhite-no-highlight-variables t
      doom-theme (dtm-recommend-theme))

;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
;; NOTE Ensure the org dir exists (to prevent id hash-table errors)
(setq org-directory (dtm-ensure-dir "org" doom-data-dir))

;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)

;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `with-eval-after-load' block, otherwise Doom's defaults may override your
;; settings. E.g.
;;
;;   (with-eval-after-load 'PACKAGE
;;     (setq x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look them up).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;; Alternatively, use `C-h o' to look up a symbol (functions, variables, faces,
;; etc).
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.


;;* Basic Settings
(setq confirm-kill-emacs nil
      delete-by-moving-to-trash t
      window-combination-resize t
      text-scale-mode-step 1.1
      doom-font-increment 1
      ;; Add clipboard to kill ring
      ;; Cycle w/ <C-p> or <C-n> after pasting or use <M-y> `consult-yank-pop'
      save-interprogram-paste-before-kill t
      scroll-margin 3
      hscroll-margin 8
      scroll-preserve-screen-position 'always
      ;; Increase shift + mwheel sensitivity
      mouse-wheel-scroll-amount-horizontal 12)

(setq completion-ignored-extensions
      (delete ".idx" completion-ignored-extensions))

;;* UI Settings
;; Maximize Emacs if desired
(when dtm-maximize-on-startup
  (add-to-list 'default-frame-alist '(fullscreen . maximized)))

;; Replace the default doom splash screen with a more subtle one
(setq +dashboard-ascii-banner-fn #'dtm-dashboard-ascii-banner-fn)

;; Customise dashboard menu options to include org roam
(setq +dashboard-menu-sections
  '(("Reload last session"
     :icon (nerd-icons-faicon "nf-fa-history" :face '+dashboard-menu-title)
     :face (:inherit (+dashboard-menu-title bold))
     :when (cond ((modulep! :ui workspaces)
                  (file-exists-p (expand-file-name persp-auto-save-fname persp-save-dir)))
                 ((require 'desktop nil t)
                  (file-exists-p (desktop-full-file-name))))
     :action dtm/load-session)
    ("Recently opened files"
     :icon (nerd-icons-octicon "nf-oct-file" :face '+dashboard-menu-title)
     :action recentf-open-files)
    ("Jump to bookmark"
     :icon (nerd-icons-octicon "nf-oct-bookmark" :face '+dashboard-menu-title)
     :action bookmark-jump)
    ("Open project"
     :icon (nerd-icons-octicon "nf-oct-briefcase" :face '+dashboard-menu-title)
     :action projectile-switch-project)
    ("Open private configuration"
     :icon (nerd-icons-octicon "nf-oct-tools" :face '+dashboard-menu-title)
     :when (file-directory-p doom-user-dir)
     :action doom/open-private-config)
    ("Open documentation"
     :icon (nerd-icons-octicon "nf-oct-book" :face '+dashboard-menu-title)
     :action doom/help)))

(dtm-face-redefine 'minibuffer-nonselected :inherit 'isearch-fail)

(defalias 'hide-modeline-mode #'mode-line-invisible-mode)

;;* General Doom Settings
;; Inherit scratch buffer major mode from current buffer
(setq doom-scratch-initial-major-mode t)

;; Reflect `delete-by-moving-to-trash' state in y-or-n-p prompts
(advice-add 'doom/delete-this-file :around #'dtm-y-or-n-p-trash-a)

;; Report package load times when running 'emacs --debug-init'
(when init-file-debug
  (add-hook 'doom-after-init-hook #'use-package-report 110))

;; Don't recognise non file visiting buffers as packages
(defadvice! dtm-emacs-lisp--in-package-buffer-p-a ()
  :before-while #'+emacs-lisp--in-package-buffer-p
  (buffer-file-name (buffer-base-buffer)))

;; Disable global hl-line-mode
(remove-hook 'doom-first-input-hook #'global-hl-line-mode)

;; Make current line more visible
(set-face-attribute 'line-number-current-line nil :weight 'bold)

;; Do not scroll horizontally if auto-fill-mode is active
(setq-hook! 'auto-fill-mode-hook auto-hscroll-mode (not auto-fill-function))

;; Search options for "SPC s o" (`+lookup/online')
(setq +lookup-provider-url-alist
      '(("DuckDuckGo"        +lookup--online-backend-duckduckgo "https://duckduckgo.com/?q=%s")
        ("Wikipedia"         "https://wikipedia.org/search-redirect.php?language=en&go=Go&search=%s")
        ("Youtube"           "https://youtube.com/results?aq=f&oq=&search_query=%s")
        ("Github"            "https://github.com/search?ref=simplesearch&q=%s")
        ("StackOverflow"     "https://stackoverflow.com/search?q=%s")
        ("Arch wiki"         "https://wiki.archlinux.org/index.php?search=%s")
        ("Doom Emacs issues" "https://github.com/orgs/doomemacs/projects/2/views/30?filterQuery=%s")
        ("Ubuntu packages"   "https://packages.ubuntu.com/search?suite=resolute&arch=arm64&keywords=%s")
        ("Manjaro packages"  "https://packages.manjaro.org/?query=%s")
        ("AUR"               "https://aur.archlinux.org/packages?O=0&K=%s")
        ("Anaconda packages" "https://anaconda.org/search?q=%s")))

;;* Core functionality modifications
;; HACK: make .dir-locals search non-recursive in `dired-mode'
(advice-add 'dir-locals-find-file :around #'dtm-dir-locals-find-file-a)

(with-eval-after-load 'evil
  ;; Enable granular undo (remembers delete actions during insert state)
  (setq evil-want-fine-undo t
        evil-vsplit-window-right t
        evil-split-window-below t
        ;; During search treat all possible characters as special (prefix \V to disable)
        evil-magic 'very-magic)

  ;; Fix region remaining active when pressing I/A in visual mode
  (add-hook 'evil-insert-state-entry-hook #'deactivate-mark)

  ;; Indicate `evil-repeat' to ignore certain commands because they freeze emacs
  (evil-declare-not-repeat #'+workspace/switch-left)
  (evil-declare-not-repeat #'+workspace/switch-right)

  ;; Don't add "{/}" and "(/)" commands to jump list (C-o)
  (dolist (cmd #'(evil-forward-paragraph evil-backward-paragraph
                  evil-forward-sentence-begin evil-backward-sentence-begin))
    (evil-add-command-properties cmd :jump nil))

  (map! :map evil-motion-state-map
        "w" #'dtm-evil-forward-word-begin
        "b" #'dtm-evil-backward-word-begin
        ;; Swap these two commands making the former easier to access
        "'" #'evil-goto-mark
        "`" #'evil-goto-mark-line))

(with-eval-after-load 'evil-collection
  ;; BUG: inhibit-insert-state inhibits all replace bindings but `evil-enter-replace-state'
  (advice-add 'evil-collection-inhibit-insert-state :after #'dtm-evil-collection-inhibit-insert-state-a)

  ;; Doom doesn't use `evil-collection-want-unimpaired-p', protect Doom's kbinds
  (push "[" evil-collection-key-blacklist)
  (push "]" evil-collection-key-blacklist))

(with-eval-after-load 'evil-collection-magit
  ;; Fix confusing Doom bindings
  (map! :map magit-mode-map
        [remap evil-forward-section-begin] #'magit-section-forward-sibling
        [remap evil-backward-section-begin] #'magit-section-backward-sibling
        :nv "[" nil
        :nv "]" nil

        ;; Free the "g s" binding
        :map magit-status-mode-map
        :nv "gS" #'magit-jump-to-staged
        :nv "gs" nil

        :map (magit-section-mode-map magit-status-mode-map)
        :nv "gsj" #'evilem-motion-next-visual-line
        :nv "gsk" #'evilem-motion-previous-visual-line))

(with-eval-after-load 'evil-anzu
  ;; BUG: fix incorrect search count
  ;; Related?: https://github.com/emacsorphanage/anzu/issues/103
  (advice-add 'evil-anzu-search-next :around #'dtm-evil-anzu-search-next-a))

(with-eval-after-load 'evil-snipe
  ;; Make snipe commands (bound to f,F,t,T,s,S) go beyond the current line
  (setq evil-snipe-scope 'visible
        evil-snipe-repeat-keys nil)

  (add-to-list 'evil-snipe-disabled-modes 'pdf-view-mode)

  ;; Swap evil-snipe repeat keys
  (map! :map evil-snipe-override-local-mode-map
        :m "," #'evil-snipe-repeat
        :m ";" #'evil-snipe-repeat-reverse
        :map evil-snipe-parent-transient-map
        "," #'evil-snipe-repeat
        ";" #'evil-snipe-repeat-reverse))

(with-eval-after-load 'evil-easymotion
  ;; Use "g s i" to move by indentation
  (define-key evilem-map "i" #'evilem-motion-next-line-first-non-blank)
  (define-key evilem-map "I" #'evilem-motion-previous-line-first-non-blank))

(with-eval-after-load 'doom-themes-base
  ;; Distinguish the current `isearch' from `lazy-highlight' like evil-search
  (setf (cdr (assq 'isearch doom-themes-base-faces))
        (cdr (assq 'evil-ex-search doom-themes-base-faces)))

  (setf (cdr (assq 'org-headline-done doom-themes-base-faces))
        (cdr (assq 'font-lock-comment-face doom-themes-base-faces))))

(with-eval-after-load 'isearch
  ;; Perform lax matching across new lines and comment chars
  (setq search-whitespace-regexp "[ \t\n]+\\s<*[ \t]*"
        isearch-lazy-count t
        lazy-count-prefix-format nil
        lazy-count-suffix-format " [%s/%s]"
        lazy-highlight-max-at-a-time nil)

  (map! :map isearch-mode-map
        "C-w" #'doom/delete-backward-word
        "M-w" #'isearch-yank-word-or-char))

;; Improved isearch with evil-ex-search integration
(use-package ctrlf
  :hook (doom-first-buffer . ctrlf-mode)
  :init
  ;; Replace Evil bindings when ctrlf-mode is active
  (map! :map ctrlf-mode-map
        [remap evil-ex-search-forward]  #'ctrlf-forward-default
        [remap evil-ex-search-backward] #'ctrlf-backward-default
        [remap evil-ex-search-word-forward]  #'dtm/ctrlf-evil-search-word-forward
        [remap evil-ex-search-word-backward] #'dtm/ctrlf-evil-search-word-backward
        [remap evil-visualstar/begin-search-forward]  #'dtm/ctrlf-evil-search-visual-forward
        [remap evil-visualstar/begin-search-backward] #'dtm/ctrlf-evil-search-visual-backward)

  :config
  ;; Use 'M-s s' while searching to change styles
  (setq ctrlf-default-search-style 'lax
        ctrlf-go-to-end-of-match nil)

  ;; Literal matching using `search-whitespace-regexp' like `isearch-lax-whitespace'
  (setq ctrlf-style-alist
        (append '((lax . (:prompt "lax"
                          :translator dtm-ctrlf-translate-lax
                          :case-fold ctrlf-no-uppercase-literal-p))
                  (vim . (:prompt "vim"
                          :translator dtm-ctrlf-translate-evil
                          :case-fold dtm-ctrlf-case-fold-evil-p))
                  (rx . (:prompt "rx"
                         :translator dtm-ctrlf-translate-rx
                         :case-fold dtm-ctrlf-case-fold-rx-p)))
                ctrlf-style-alist))

  ;; Perform minibuffer setup for the `rx' style (smartparens & lispy)
  (advice-add 'ctrlf-change-search-style :after #'dtm-ctrlf-change-search-style-a)

  ;; Improve Evil integration
  (advice-add 'ctrlf--evil-remember-search-string :override #'dtm-ctrlf-evil-remember-a)
  (advice-add 'ctrlf--start :before (lambda (&rest _) (evil-ex-nohighlight)))

  ;; Reduce number of jumps stored to only the starting position
  (advice-add 'ctrlf--evil-set-jump :override #'dtm-ctrlf--evil-set-jump-a)

  (map! :map ctrlf-minibuffer-mode-map
        "M-w" #'dtm/ctrlf-yank-word-or-char
        "M-%" #'dtm/ctrlf-evil-substitute
        "M-s S" #'ctrlf-toggle-symbol
        "M-s w" #'dtm/ctrlf-toggle-word))

(with-eval-after-load 'projectile
  ;; Projectile sorting by recently opened
  (setq projectile-sort-order 'recently-active
        projectile-enable-caching t      ; Disable persistent cache
        projectile-auto-update-cache nil ; Can make deleting files slow
        projectile-ignored-project-function #'dtm-project-ignored-p)

  ;; HACK: Skip running `projectile-project-root-functions' when `dtm-project-ignored-p'
  (advice-add 'projectile-project-root :before-while #'dtm-projectile-project-root-a)

  ;; Define a generic project as hidden files are not synced on cloud drives
  (projectile-register-project-type 'generic '("PROJECT") :project-file "PROJECT"))

(with-eval-after-load 'recentf
  ;;Exclude non-existent & remote files from recent files list after cleanup
  (setq recentf-keep '(dtm-file-local-readable-p)
        recentf-max-saved-items 500)

  (add-to-list 'recentf-exclude #'dtm-ess-plot-file-p t)

  ;; Exclude autosave file/folder and root from recent files
  (add-to-list 'recentf-exclude (rx (seq "/autosave" (opt "/") eos)))
  (add-to-list 'recentf-exclude (rx (seq bos "/" eos))))

(with-eval-after-load 'doom-modeline
  (setq doom-modeline-buffer-file-name-style 'truncate-with-project
        doom-modeline-buffer-encoding 'nondefault
        doom-modeline-percent-position '(-3 "%P")
        mode-line-right-align-edge 'right-fringe)

  ;; BUG update `selection-info' when `buffer-position' segment is hidden
  (advice-add 'evil-visual-highlight :after #'dtm-doom-modeline-evil-update-visual))

(with-eval-after-load 'which-key
  (setq-hook! 'which-key-init-buffer-hook line-spacing 3)

  (add-to-list 'doom-which-key-trim-prefixes
               (rx  (seq bol "dtm" (any "/-") (? "outline-")))))

(with-eval-after-load 'vertico
  (setq vertico-resize 'grow-only
        vertico-scroll-margin (/ vertico-count 2))

  ;; Left truncate long file names
  (advice-add 'vertico--format-candidate :filter-args #'dtm-vertico-truncate-file)

  ;; Update `default-directory' to fix icon resolution (e.g. symlinks)
  (advice-add 'vertico--affixate :around #'dtm-vertico--affixate-a)

  ;; Notify when cycling back to the first group
  (advice-add 'vertico-next-group :around #'dtm-vertico-next-group-a))

(with-eval-after-load 'vertico-multiform
  ;; Display Jinx results in a grid
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 20) (vertico-count . 9)))

  (add-to-list 'vertico-multiform-commands
               '(consult-register (vertico-sort-function . dtm-vertico-sort-registers))))

;; Enable vertico mouse extension (included with vertico)
(use-package vertico-mouse
  :after vertico
  :config (vertico-mouse-mode +1))

(with-eval-after-load 'corfu
  (setq +corfu-want-tab-prefer-navigating-org-tables t
        +corfu-want-minibuffer-completion t
        corfu-preselect 'prompt)

  ;; Keep the corfu childframe alive when using this command
  (push #'dtm/corfu-complete-always corfu-continue-commands)
  (evil-declare-change-repeat #'dtm/corfu-complete-always)

  (map! :map corfu-map
        ;; Bind `corfu-complete', which allows `cape-file' to continue expansion
        "C-l"   #'dtm/corfu-complete-always
        "C-S-j" #'corfu-scroll-up
        "C-S-k" #'corfu-scroll-down))

(with-eval-after-load 'corfu-popupinfo
  ;; Free C-S-j/k bindings so they reach `corfu-map'
  (map! :map corfu-popupinfo-map
        "C-M-j" #'corfu-popupinfo-scroll-up
        "C-M-k" #'corfu-popupinfo-scroll-down
        "C-S-j" nil
        "C-S-k" nil))

(with-eval-after-load 'corfu-auto
  (setq corfu-auto-delay 0.4
        corfu-auto-prefix 3))

(with-eval-after-load 'cape
  (setq dtm-cape-dict-dir (expand-file-name "~/Sync/Emacs/Wordlists/")
        dtm-cape-dict-personal-dir (expand-file-name "~/.config/enchant/")
        cape-dict-file
        (list (concat dtm-cape-dict-personal-dir "en_US.dic")
              (concat dtm-cape-dict-dir "en_US")))

  ;; Enable cape-file in more modes then prog-mode
  (add-hook! '(conf-mode-hook text-mode-hook eshell-mode-hook)
             #'+corfu-add-cape-file-h)

  ;; Improve `cape-dict' candidate sorting
  (advice-add 'cape--dict-list :override #'dtm-cape--dict-list-a))

(with-eval-after-load 'consult
  ;; Hide single char and blank strings
  (consult-customize consult-yank-pop :predicate
                     (lambda (el) (and (length> el 1) (not (string-blank-p el)))))

  ;; Set default selection for `consult-theme' based on `dtm-recommend-theme'
  (consult-customize consult-theme :default (symbol-name (dtm-recommend-theme)))

  ;; Ensure custom `vertico-multiform-commands' sort function is used
  (consult-customize consult-register :sort t)

  ;; Fix repeating consult-yank-pop (M-y)
  (evil-declare-insert-at-point-repeat #'consult-yank-pop)

  ;; Make SPC i r paste over highlighted text in visual state as expected
  (advice-add 'consult-register-load :around #'dtm-consult-register-load-a)

  ;; Give headings a fixed text height
  (advice-add 'consult-org--headings :filter-return #'dtm-consult-org-headings-a))

(with-eval-after-load 'consult-imenu
  ;; Should match entries from `imenu-generic-expression'
  (setq consult-imenu-config
        '((emacs-lisp-mode :toplevel "Functions"
           :types ((?s "Section" font-lock-warning-face)
                   (?f "Functions" font-lock-function-name-face)
                   (?F "Inline functions" font-lock-function-name-face)
                   (?m "Macros" font-lock-function-name-face)
                   (?M "Module" font-lock-string-face)
                   (?p "Package" font-lock-string-face)
                   (?t "Types" font-lock-type-face)
                   (?v "Variables" font-lock-variable-name-face)
                   (?a "Advice" font-lock-keyword-face)
                   (?j "Major modes" font-lock-builtin-face)
                   (?i "Minor modes" font-lock-builtin-face)))
          (ess-r-mode
           :types ((?s "Section" font-lock-warning-face)
                   (?f "Functions" font-lock-function-name-face)
                   (?c "Classes" font-lock-type-face)
                   (?C "Coercions" font-lock-keyword-face)
                   (?g "Generics" font-lock-function-name-face)
                   (?m "Methods" font-lock-function-name-face)
                   (?p "Package" font-lock-string-face)
                   (?d "Data" font-lock-variable-name-face)))
          (python-mode :toplevel "Functions"
           :types ((?f "Functions" font-lock-function-name-face)
                   (?r "Rule" font-lock-string-face))))))

(with-eval-after-load 'embark
  ;; Open package source from `doom/help-packages' (SPC h p)
  (map! :map (+vertico-embark-doom-package-map embark-library-map)
        :desc "Find definition" "d" #'find-library
        :map embark-symbol-map
        :desc "Show help" "h" #'helpful-symbol))

(with-eval-after-load 'persp-mode
  (setq frame-title-format
        '((:eval (if persp-last-persp-name
                     (if (equal persp-last-persp-name persp-nil-name)
                         "main" persp-last-persp-name)
                   "%F"))))

  (add-hook 'persp-renamed-functions #'dtm-persp-update-last-name -10)

  ;; Open specific buffers in a dedicated workspace
  (advice-add 'persp-add-or-not-on-find-file :before #'dtm-workspace-dedicated-persp-a)
  (setq dtm-workspace-dedicated-alist
        `((,doom-user-dir . "*config*")
          (,(expand-file-name "~/Sync/Zotero/") . "*bib*")
          (,(expand-file-name "~/Sync/PKM/notes/") . "*bib*")
          (,(expand-file-name "~/Sync/PKM/") . "*notes*")))

  ;; Fix default input value for `doom/load-session'
  (global-set-key [remap doom/load-session] #'dtm/load-session))

(with-eval-after-load 'ibuffer
  (unless noninteractive
    ;; Ref: https://gist.github.com/Bad-ptr/1aca1ec54c3bdb2ee80996eb2b68ad2d#file-persp-mode-ibuffer-groups-el
    (define-ibuffer-filter persp
        "Toggle current view to buffers of selected perspective."
      (:description "persp-mode"
       :reader (persp-read-persp nil nil (safe-persp-name (get-frame-persp)) t))
      (cl-find buf (safe-persp-buffers (persp-get-by-name qualifier))))

    ;; Group buffers based on perspective/workspace
    (add-hook 'ibuffer-hook #'dtm-ibuffer-group-by-persp-h))

  (map! :map ibuffer-mode-map
        :n "g r" #'ibuffer-update
        :n "q"   #'kill-current-buffer))

(when (modulep! :ui popup)
  (set-popup-rules!
    ;; Redefine rules to keep popups alive
    `(("^\\*\\([Hh]elp\\|Apropos\\)"
       :slot 2 :vslot -8 :size 0.45 :select t :ttl nil)
      ("^\\*compilation"
       :vslot -2 :size 0.3 :autosave t :ttl dtm-compilation-kill-if-success)
      ("^\\*info\\*$"
       :slot 2 :vslot -8 :size 0.45 :select t :ttl nil)
      ("^\\*Backtrace"
       :vslot 99 :size 0.4 :select t :quit t :ttl nil)
      (,(format "^\\(%s\\|%s\\)"
                (regexp-quote shell-command-buffer-name)
                (regexp-quote shell-command-buffer-name-async))
       :ttl nil)))
  (unless (dtm-doctor-running-p)
    (+popup-cleanup-rules-h)))

(with-eval-after-load 'nerd-icons
  ;; Simplify and speed-up directory icons
  (advice-add 'nerd-icons-icon-for-dir :override #'dtm-nerd-icons-icon-for-dir-a))

(with-eval-after-load 'dired
  (setq dired-clean-confirm-killing-deleted-buffers nil
        dired-dwim-target nil
        dired-listing-switches
        "-lh --almost-all --group-directories-first")

  (map! :map (dired-mode-map wdired-mode-map)
        [remap evil-goto-first-line] #'dtm/dired-first-line
        [remap evil-goto-line]       #'dtm/dired-last-line
        :map dired-mode-map
        [remap dired-do-delete]      #'dtm/dired-do-delete
        [remap dired-diff]           #'dtm/dired-ediff))

(with-eval-after-load 'dired-x
  ;; Hide all files starting with a dot or pound sign by default
  (setq dired-omit-files (rx (seq bos (or "." "#")))
        dired-omit-extensions (remove ".idx" dired-omit-extensions))

  ;; Track number of files omitted for Dirvish modeline
  (advice-add 'dired-omit-expunge :filter-return #'dtm-dired-omit-expunge-remember-a))

(with-eval-after-load 'diredfl
  (set-face-attribute 'diredfl-dir-name nil :bold t))

(with-eval-after-load 'dirvish
  (setq dirvish-hide-details t
        dirvish-reuse-session nil
        dirvish-input-debounce 0.2
        dirvish-file-count-overflow 1000
        dirvish-history-sort-function #'dtm-dirvish-sort-history
        dirvish-mode-line-format
        '(:left (sort file-user " " file-time symlink) :right (yank omit index)))

  (setopt dirvish-quick-access-entries
          (let ((dcore (abbreviate-file-name doom-core-dir))
                (dlocal (abbreviate-file-name doom-local-dir))
                (dmodule (abbreviate-file-name (car (last doom-module-load-path))))
                (duser (abbreviate-file-name doom-user-dir)))
            (append
             `(("dc" ,dcore "Doom Core")
               ("dl" ,dlocal "Doom Local")
               ("dm" ,dmodule "Doom Modules")
               ("dr" ,(concat dlocal "straight/repos/") "Doom Repos")
               ("dp" ,duser "Doom Private")
               ("r" "/" "Root")
               ("h" "~/" "Home")
               ("D" "~/Downloads/" "Downloads"))
             dtm-dirvish-local-entries)))

  ;; Recognize Snakemake workflows (.smk) as text
  (delete "smk" dirvish-video-exts)
  (delete "smk" dirvish-binary-exts)
  (push "bgz" dirvish-archive-exts)
  (push "bgz" dirvish-binary-exts)

  ;; Improve history for `dirvish-history-jump'
  (advice-add 'dirvish-dired-noselect-a :before #'dtm-dirvish-dired-noselect-a)

  ;; BUG: Prevent Dirvish buffer from closing when opening in other window
  (advice-add 'dired-find-file-other-window :around #'dtm-dirvish-with-reuse-session-a)

  ;; Remove the fullframe layout to prevent buffers spawning unwanted windows when previewed
  (when dirvish-reuse-session
    (advice-add 'dirvish--clear-session :after #'dtm-dirvish--clear-session-a))

  ;; Make Dirvish recognize custom project types
  (advice-add 'dirvish--vc-root-dir :override #'projectile-project-root)

  (map! :map dirvish-mode-map
        :n "C-o" #'dirvish-history-jump
        :n "C-s" #'dtm/dirvish-search-cwd
        :n "TAB" #'dtm/dirvish-subtree-toggle
        :n "a"   #'dirvish-quick-access
        :n "s"   #'dirvish-quicksort
        :n "c"   #'dired-create-empty-file
        :n "h"   #'dired-up-directory
        :n "H"   #'dirvish-history-go-backward
        :n "f"   #'dirvish-file-info-menu
        :n "F"   #'dirvish-layout-toggle
        :n "l"   #'dired-find-file
        :n "L"   #'dirvish-history-go-forward
        :n "M"   #'dirvish-chxxx-menu
        :n "o"   #'dirvish-quick-access
        :n "y"   #'dirvish-yank-menu
        :n "Y"   #'dirvish-file-info-menu
        :n "z"   nil
        :n "z h" #'dired-omit-mode
        :n "."   #'dtm/dirvish-find-file
        :n "?"   #'dirvish-dispatch
        :localleader
        :desc "Configure UI"    "c" #'dirvish-setup-menu
        :desc "Emerge/group"    "e" #'dirvish-emerge-menu
        :desc "Fd"              "f" #'dtm/dirvish-fd
        :desc "Fd menu"         "F" #'dirvish-fd-switches-menu
        :desc "Git menu"        "g" #'dirvish-vc-menu
        :desc "Hide/omit files" "h" #'dired-omit-mode
        :desc "Ls menu"         "l" #'dirvish-ls-switches-menu
        :desc "Mark menu"       "m" #'dirvish-mark-menu
        :desc "Narrow to regex" "n" #'dtm/dirvish-narrow
        :desc "Subtree menu"    "s" #'dirvish-subtree-menu))

(with-eval-after-load 'dirvish-side
  ;; Make `persp-mode' remember and restore `dirvish-side' windows
  ;; Should run before `+dired--cleanup-dirvish-h'
  (add-hook 'persp-before-switch-functions #'dtm-persp-remember-dirvish-side)
  (add-hook 'persp-activated-functions #'dtm-persp-restore-dirvish-side)

  ;; BUG: Prevent side window from closing when `dirvish-reuse-session' = nil
  (advice-add 'dirvish-side-open-file :around #'dtm-dirvish-with-reuse-session-a))

(with-eval-after-load 'dirvish-widgets
  ;; Only show the "Omit" indicator when files are being hidden
  (advice-add 'dirvish-omit-ml :filter-return #'dtm-dirvish-omit-ml-a))

(with-eval-after-load 'dirvish-extras
  (transient-append-suffix
    'dirvish-mark-menu "X"
    '("TAB" "Toggle subtree state" dtm/dirvish-do-subtree-toggle)))

(with-eval-after-load 'dirvish-fd
  ;; BUG: fix unbound suffix <return>
  (transient-append-suffix
   'dirvish-fd-switches-menu "RET"
   '("<return>" "Rerun" dirvish-fd--apply-switches)))

(with-eval-after-load 'tramp
  (setq remote-file-name-inhibit-locks t
        tramp-use-scp-direct-remote-copying t
        tramp-copy-size-limit (* 1024 1024)
        tramp-verbose 2))

(with-eval-after-load 'avy
  ;; Make "g s s" search al windows (C-u to limit to current)
  (setq avy-all-windows t
        avy-all-windows-alt nil))

;; Still used by `special-lispy-x' & `special-lh-knight/body'
(with-eval-after-load 'hydra
  (setq hydra-hint-display-type 'posframe
        hydra-posframe-show-params
        '(:poshandler posframe-poshandler-frame-bottom-center
          :internal-border-width 1
          :internal-border-color "#51afef")))

(with-eval-after-load 'vundo
  (setq vundo-glyph-alist vundo-ascii-symbols
        vundo-diff-quit 'kill)

  (set-popup-rule! "^\\*vundo-diff-" :ttl nil :size nil)

  ;; Ensure cursor remains visible in the original buffer
  (add-hook 'vundo-pre-enter-hook #'dtm-vundo-pre-enter-h)
  (add-hook 'vundo-post-exit-hook #'dtm-vundo-post-exit-h)

  (map! :map vundo-mode-map
        :n "D" #'dtm-vundo-live-diff-mode))

(with-eval-after-load 'image
  (setq image-use-external-converter t))

(with-eval-after-load 'image-mode
  ;; Fix image-mode-previous not giving user-error when there is no file
  (advice-add 'image-mode--next-file :filter-return #'dtm-image-mode--next-file-a)
  (advice-add 'image-mode--directory-buffers :filter-return #'dtm-image-mode--directory-buffers-a)
  (advice-add 'image-toggle-display-image :after #'dtm-image-center-maybe)

  (map! :map image-mode-map
        :n "C-e" #'image-scroll-down
        :n "C-l" #'dtm/image-center
        :n "n" #'image-next-file
        :n "N" #'image-previous-file
        :n "p" #'image-previous-file
        "W" nil))

(when (modulep! :ui indent-guides)
  (remove-hook 'text-mode-hook #'+indent-guides-init-maybe-h))

(with-eval-after-load 'indent-bars
  (setq indent-bars-display-on-blank-lines nil))

(with-eval-after-load 'word-wrap-mode
  (dolist (sym '(?- 59 ?– ?—))
    (add-to-list 'word-wrap-whitespace-characters sym)))

(when (modulep! :editor word-wrap)
  ;; Word wrapping (visual-line-mode) at fill-column in text mode buffers
  (setq-hook! 'text-mode-hook +word-wrap-fill-style 'auto))

(with-eval-after-load 'helpful
  (setq helpful-max-buffers 10))

(with-eval-after-load 'ace-window
  (setq aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)
        aw-minibuffer-flag t)

  ;; Make q quit the ace window overlay
  (add-to-list 'aw-dispatch-alist '(?q keyboard-quit))

  (dtm-face-redefine 'aw-leading-char-face '(:inherit highlight :weight bold :height 2.5))

  (unless noninteractive (ace-window-posframe-mode +1)))

(with-eval-after-load 're-builder
  (setq reb-re-syntax 'rx))

(with-eval-after-load 'calc
  (setq calc-kill-line-numbering nil)

  (map! :map calc-mode-map
        :n "C-c ." #'dtm-calc-read-date
        :n "y"     #'calc-copy-as-kill))

(use-package pixel-scroll
  :if (>= emacs-major-version 29)
  :defer t
  :init
  (unless dtm-maximize-performance
    (add-hook 'doom-first-buffer-hook #'pixel-scroll-precision-mode))
  :config
  (setq pixel-scroll-precision-interpolation-total-time 0.15
        pixel-scroll-precision-interpolation-between-scroll 0.005
        pixel-scroll-precision-large-scroll-height 40
        pixel-scroll-precision-interpolate-page t)

  ;; Prevent comint/shell prompts from being partially off-screen
  (add-hook 'pixel-scroll-precision-mode-hook #'dtm-pixel-scroll-precision-mode-h)

  ;; Preserve cursor position during scrolling
  (advice-add 'pixel-scroll-precision :before #'dtm-pixel-scroll-store-screen-pos)
  (advice-add 'pixel-scroll-precision-scroll-down :after #'dtm-pixel-scroll-preserve-screen-pos)
  (advice-add 'pixel-scroll-precision-scroll-up :after #'dtm-pixel-scroll-preserve-screen-pos)

  (dolist (fn '(dtm-precision-scroll-up dtm-precision-scroll-page-up
                dtm-precision-scroll-down dtm-precision-scroll-page-down))
    (evil-declare-not-repeat fn))

  ;; Custom commands to smooth scroll using keys
  (map! :map pixel-scroll-precision-mode-map
        [prior] #'dtm-precision-scroll-page-up
        [next] #'dtm-precision-scroll-page-down
        [remap evil-scroll-up] #'dtm-precision-scroll-up
        [remap evil-scroll-down] #'dtm-precision-scroll-down
        [remap evil-scroll-page-up] #'dtm-precision-scroll-page-up
        [remap evil-scroll-page-down] #'dtm-precision-scroll-page-down))

(with-eval-after-load 'eww
  (add-hook 'eww-mode-hook #'fill-column-center-mode)
  (setq-hook! 'eww-mode-hook fill-column shr-max-width)

  (map! :map eww-mode-map
        :nvi [mouse-8] #'eww-back-url
        :nvi [mouse-9] #'eww-forward-url))

(with-eval-after-load 'ws-butler
  ;; Don't trim trailing tabs or other whitespace in .tsv files
  (add-to-list 'ws-butler-global-exempt-modes 'so-long-mode)
  (add-to-list 'ws-butler-global-exempt-modes 'csv-mode))

(with-eval-after-load 'so-long
  ;; Let long lines run off the screen
  (delete '(truncate-lines . nil) so-long-variable-overrides)
  (delete '(line-move-visual . t) so-long-variable-overrides))

(with-eval-after-load 'hl-line
  ;; Sticky highlighting is not always removed when pasting, disable it
  (setq global-hl-line-sticky-flag nil
        hl-line-sticky-flag nil))

;;* Core functionality extensions
;; Add colours to info pages to make them more readable
(use-package info-colors
  :hook (Info-selection . info-colors-fontify-node))

(use-package jinx
  :hook (doom-first-buffer . dtm-global-jinx-mode-safe)
  :general ([remap ispell-word] #'jinx-correct)
  :config
  ;; Disable spellchecking in csv/tsv-mode
  (add-hook! 'csv-mode-hook (jinx-mode -1))

  ;; Use an orange underline for dark themes (default is yellow)
  (custom-set-faces!
    '(jinx-misspelled (((class color) (min-colors 88) (background dark)
                        (supports :underline (:style wave)))
                       :underline (:style wave :color "#ff751a"))))

  ;; Move cursor back to what Evil considers as end of word
  (advice-add 'jinx-next :after (lambda (_) (backward-char))))

(with-eval-after-load 'magit
  (setq magit-diff-refine-hunk 'all)    ; Potentially slow

  (add-hook 'magit-status-headers-hook #'magit-insert-user-header 'append)
  (add-hook 'magit-section-movement-hook #'+nav-flash-blink-cursor 'append)

  ;; We already have `cape-dabbrev' installed
  (remove-hook 'git-commit-setup-hook #'git-commit-setup-capf)

  ;; Override `evil-mouse-drag-region' to prevent eager visual-state activation
  (map! :map magit-mode-map
        :m [down-mouse-1] #'mouse-drag-region))

(use-package magit-todos
  :defer t
  :config
  ;; Make colon suffix optional
  (setq magit-todos-keyword-suffix "\\(?:([^)]+)\\)?:?"
        magit-todos-max-items 20)
  (define-key magit-todos-section-map "j" nil))

;; Template/snippet system
(use-package tempel
  :defer t
  :init
  ;; Templates for new/empty files
  (add-hook 'doom-switch-buffer-hook #'dtm-tempel-autoinsert-check-h)
  :config
  (setq tempel-path (file-name-concat doom-user-dir "snippets.eld")
        tempel-user-elements '(dtm-tempel-whitespace
                               dtm-tempel-double-quote
                               dtm-tempel-include))

  (map! :map tempel-map
        :i [tab]     #'tempel-next
        :i [backtab] #'tempel-previous
           "C-c C-c" #'tempel-done
           "C-c C-k" #'tempel-abort))

;;* Writing/Organisation Tools
;; Spell checking
(with-eval-after-load 'flycheck
  (setq flycheck-lintr-linters
        "linters_with_defaults(line_length_linter(120), T_and_F_symbol_linter = NULL)")

  ;; Validate setup (SPC c X) in popup. Use SPC c x  to list errors
  (set-popup-rule! "^\\*Flycheck checkers\\*" :size 0.4 :select t :ttl 0))

(with-eval-after-load 'calendar
  ;; Show week numbers in calendar
  (setq calendar-week-start-day 1
        calendar-intermonth-text
        '(propertize
          (format "%2d"
                  (car
                   (calendar-iso-from-absolute
                    (calendar-absolute-from-gregorian (list month day year)))))
          'font-lock-face 'font-lock-comment-face)))

(with-eval-after-load 'text-mode
  ;; Disable ispell capf and replace with cape-dict
  (setq text-mode-ispell-word-completion nil)
  (add-hook 'text-mode-hook #'dtm-cape-dict-add-h)

  ;; Disable visual line mode by default
  (remove-hook 'text-mode-hook #'visual-line-mode)
  (remove-hook 'text-mode-hook #'+word-wrap-mode))

;; Org-mode settings
(with-eval-after-load 'org
  (setq org-ellipsis " …"
        org-duration-format 'h:mm
        dtm-org-line-spacing 0.1
        org-indent-indentation-per-level 1
        org-pretty-entities-include-sub-superscripts nil
        org-hide-emphasis-markers nil
        org-list-demote-modify-bullet '(("+" . "-") ("-" . "+") ("*" . "+"))
        org-image-actual-width '(640)   ; default if no ATTR_ is provided
        org-startup-shrink-all-tables t
        org-agenda-start-with-clockreport-mode t
        org-agenda-start-with-log-mode t
        org-agenda-start-on-weekday 1
        org-agenda-span 7
        org-agenda-current-time-string "<- NOW ────────"
        org-agenda-time-grid '((daily today require-timed remove-match)
                               (800 1200 1300 1700)
                               " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄"))

  ;; Prevent `+org-pretty-mode' from affecting styling globally
  (make-local-variable 'org-hide-emphasis-markers)

  ;; Make headings bold and larger
  (custom-set-faces!
    '((org-document-title outline-1 outline-2 outline-3 outline-4 outline-5
       outline-6 outline-7 outline-8)
      :weight semi-bold)
    '(org-document-title :height 1.3)
    '(outline-1 :height 1.2)
    '(outline-2 :height 1.1)
    '(outline-3 :height 1.05)
    ;; Prevent doom-themes from overwriting ellipsis color
    '(org-ellipsis :foreground unspecified :background unspecified))

  ;; Prettify, enable hard wrapping and automate paragraph filling
  (add-hook 'org-mode-hook #'dtm-org-mode-setup-h)

  ;; Enforce `+org/insert-item-below' to respect `org-blank-before-new-entry'
  (add-hook 'org-insert-heading-hook #'dtm-org-insert-heading-check-blank)

  ;; Custom link type [[as_png:<abbrev>:<file_name>]]
  (push '("as_png" . dtm-org-link-as-png) org-link-abbrev-alist)
  (add-hook 'org-export-before-parsing-functions #'dtm/org-link-as-png-convert)

  ;; Fake custom link type for completing #+name: candidates in `org-insert-link'
  (org-link-set-parameters "name" :complete #'dtm-org-link-complete-name)

  ;; BUG: org-read-date doesn't use org-mode so it won't trigger evil-org to load
  (add-transient-hook! 'org-read-date (require 'evil-org))

  (advice-add 'org-agenda-file-to-front :around #'dtm-cusomize-save-ignore-a)
  (advice-add 'org-remove-file :around #'dtm-cusomize-save-ignore-a))

;; Bind keys late enough to override `+org-init-keybinds-h'
(add-hook! 'org-load-hook :append
  (defun dtm-org-init-keybinds-h ()
    (map! :map org-mode-map
              "C-c [" nil               ; org-agenda-file-to-front
              "C-c ]" nil               ; org-remove-file
          :ni "C-c ]" #'org-cite-insert
          :n  "C-j"   #'+org/return

          :localleader
          :desc "Clock-in after last"   "c a" #'dtm/org-clock-in-after
          :desc "Delete link"           "l D" #'dtm/org-link-kill
          :desc "Toggle pretty visuals" "v"   #'dtm/org-pretty-mode-toggle
          (:prefix ("F" . "file")
           :desc "Add file to Agenda"      "a" #'org-agenda-file-to-front
           :desc "Remove file from Agenda" "A" #'org-remove-file))

    (map! :after org-agenda
          :map org-agenda-mode-map
          :localleader
          :desc "Log clocked time" "l" #'org-agenda-log-mode)))

(with-eval-after-load 'evil-org
  ;; Mark tab-navigation through tables as non-repeatable
  (evil-declare-not-repeat #'org-cycle)
  (evil-declare-not-repeat #'org-shifttab)

  ;; Disable Doom's table navigation bindings (use TAB instead)
  (map! :map evil-org-mode-map
        :i "C-h" nil
        :i "C-j" nil
        :i "C-k" nil
        :i "C-l" nil))

;; Org-cite settings
(with-eval-after-load 'oc
  ;; according to the `oc-biblatex.el' you should use bibstyle/citestyle
  (setq org-cite-csl-styles-dir "~/Sync/Zotero/Styles"
        org-cite-export-processors '((latex biblatex "ieee/numeric-comp")
                                     (t csl "ieee.csl"))))

(with-eval-after-load 'ox
  ;; BUG used by `dtm-reftex-TeX-master-file-a' to fix errors when exporting to buffer
  (add-hook 'org-export-before-processing-functions #'dtm-org-export-remember-source-file-h)

  ;; Make ODT/man/ASCII export ignore table width cookies (e.g. <10>)
  (advice-add 'org-export-table-cell-width :override #'ignore))

(with-eval-after-load 'ox-odt
  (setq org-odt-preferred-output-format "docx"
        org-odt-with-latex 'dvipng)

  (advice-add 'org-odt-convert :before-until #'dtm-org-odt-convert-prompt-a))

(with-eval-after-load 'org-appear
  (setq org-appear-autoentities t
        org-appear-autoemphasis t
        org-appear-inside-latex t))

(remove-hook 'org-mode-hook #'org-appear-mode)

(with-eval-after-load 'org-modern
  (setq org-modern-progress nil
        org-modern-table nil
        org-modern-list '((?+ . "›")
                          (?- . "‒")
                          (?* . "•")))

  ;; We use Iosevka expanded -> normal width gives narrower text
  (dtm-face-redefine 'org-modern-label :width 'normal :height 0.9)

  ;; Introduce `org-caption' face to enable spell checking
  (advice-add 'org-modern--make-font-lock-keywords :filter-return
              #'dtm-org-modern--make-font-lock-keywords-a))

(with-eval-after-load 'org-clock
  (setq org-clock-mode-line-total 'current
        org-clock-idle-time 15
        org-clock-string-limit 60
        org-clock-clocked-in-display 'frame-title
        org-clock-frame-title-format
        '(" " (:eval org-frame-title-format-backup) " -- " org-mode-line-string)))

(use-package org-clock-reminder
  :commands org-clock-reminder-mode
  :hook (org-clock-in . dtm-org-clock-reminder-mode-auto-h)
  :config
  (setq org-clock-reminder-active-text "Worked for %c on \"%h\""
        org-clock-reminder-inactive-text "No task is being clocked"
        org-clock-reminder-inactive-notifications-p t)

  ;; BUG correctly set `org-clock-reminder-icons'
  (let ((dir (concat dtm-doom-build-dir "org-clock-reminder")))
    (setq org-clock-reminder-icons
          (cons (file-name-concat dir "clocking.png")
                (file-name-concat dir "inactivity.png"))))

  (advice-add 'org-clock-reminder-on-clock-out
              :override #'dtm-org-clock-reminder-clock-out-silent)

  ;; BUG `org-clock-reminder-state' can get out of sync
  (add-hook! 'org-clock-reminder-mode-hook #'dtm-org-clock-reminder-fix))

(with-eval-after-load 'org-tree-slide
  ;; Make presentations even prettier
  (add-hook 'org-tree-slide-mode-hook #'dtm-org-tree-slide-setup-h 'append)

  ;; Disable spell checking and linting during presentations
  (advice-add 'org-tree-slide--setup :before #'dtm-org-tree-slide-no-squiggles-a)

  (map! :map org-tree-slide-mode-map
        :n "q"     #'org-tree-slide-mode
        :n [left]  #'org-tree-slide-move-previous-tree
        :n [right] #'org-tree-slide-move-next-tree
        :n [C-up]  #'org-tree-slide-content))

(with-eval-after-load 'org-download
  ;; BUG the doom custom download: link-format ignores the WIDTH attribute
  (setq org-download-link-format "[[file:%s]]\n"
        org-download-abbreviate-filename-function #'file-relative-name
        org-download-file-format-function #'dtm-org-download-file-format
        org-download-method #'directory
        org-download-image-dir dtm-org-link-as-png-dir
        org-download-timestamp "__%Y%m%d%H%M%S"
        org-download-heading-lvl nil))

;; Org-noter settings
(with-eval-after-load 'org-noter
  (setq org-noter-hide-other nil
        org-noter-always-create-frame nil)

  (map! :map (org-noter-notes-mode-map org-noter-doc-mode-map)
        "C-c q" #'org-noter-kill-session))

(setq dtm-org-roam-dir "~/Sync/PKM/"
      dtm-org-roam-index "~/Sync/PKM/pages/contents.org")

(when (modulep! :tools biblio)
  (setq citar-bibliography '("~/Sync/Zotero/master.bib")
        citar-library-paths '("~/Sync/Zotero/")))

;; BUG: should be part of doom's :init form not :config
(when (modulep! :tools pdf)
  (defadvice! +pdf-suppress-large-file-prompts-a (fn size op-type filename &optional offer-raw)
    :around #'abort-if-file-too-large
    (unless (string-match-p "\\.pdf\\'" filename)
      (funcall fn size op-type filename offer-raw))))

(with-eval-after-load 'pdf-tools
  (setq pdf-view-resize-factor 1.1
        pdf-isearch-search-fun-function 'dtm-pdf-isearch-search-fun)

  (add-hook 'pdf-tools-enabled-hook #'dtm-pdf-tools-setup-h)
  (add-hook 'pdf-annot-edit-contents-minor-mode-hook #'dtm-pdf-annot-edit-contents-setup-h)

  (map! (:map pdf-view-mode-map
         :n  "a"   #'pdf-annot-add-markup-annotation
         :n  "d"   #'pdf-view-scroll-up-or-next-page
         :n  "e"   #'pdf-view-scroll-down-or-previous-page
         :n  "C-e" #'pdf-view-scroll-down-or-previous-page
         :n  "D"   #'pdf-view-next-page-command
         :n  "E"   #'pdf-view-previous-page-command
         :n  "S"   #'dtm/pdf-view-fit-half-height
         :n  "i"   #'org-noter-insert-note
         :n  "v"   #'pdf-annot-add-highlight-markup-annotation
         :n  "V"   #'pdf-annot-add-underline-markup-annotation
         :n  "w"   #'pdf-annot-add-squiggly-markup-annotation
         :n  "x"   #'pdf-annot-add-strikeout-markup-annotation
         :nv "y"   #'pdf-view-kill-ring-save
         :n  "z t" #'pdf-view-themed-minor-mode
         (:prefix "s"
          :desc "Rotate page"        :n "r" #'pdf-view-rotate
          :desc "Slice original"     :n "o" #'pdf-view-reset-slice
          :desc "Slice bounding box" :n "b" #'pdf-view-set-slice-from-bounding-box
          :desc "Slice using mouse"  :n "m" #'pdf-view-set-slice-using-mouse)
         (:prefix "C-c"
          :desc "Add Note"            "a" #'pdf-annot-add-text-annotation
          :desc "Delete Annotation"   "d" #'pdf-annot-delete))

        (:map pdf-history-minor-mode-map
         :n [tab]     #'pdf-history-backward
         :n [backtab] #'pdf-history-forward
         :n [mouse-8] #'pdf-history-backward
         :n [mouse-9] #'pdf-history-forward)))

;; BUG: fix void function in `pdf-links-action-perform'
(with-eval-after-load 'pdf-links
  (require 'pdf-roll))

(with-eval-after-load 'pdf-annot
  ;; Display C-c C-q (also bound to `pdf-annot-edit-contents-abort') in the tooltip
  (keymap-unset pdf-annot-edit-contents-minor-mode-map "C-c C-k"))

(when (modulep! :lang latex)
  (setq +latex-viewers '(pdf-tools))

  ;; Enable latexmk (`org-latex-pdf-process' uses this by default if available)
  (setq-hook! LaTeX-mode TeX-command-default "LaTeXMk"))

(with-eval-after-load 'reftex
  ;; BUG: Fix stringp error when exporting to latex buffer from Org
  (advice-add 'reftex-TeX-master-file :around #'dtm-reftex-TeX-master-file-a))

(with-eval-after-load 'markdown-mode
  ;; Disable proselint in Rmarkdown files
  (add-hook 'markdown-mode-hook #'dtm-flycheck-disable-proselint-rmd-h))

(with-eval-after-load 'evil-markdown
  (evil-declare-motion 'dtm/markdown-backward-same-level)
  (evil-declare-motion 'markdown-outline-next-same-level)
  (evil-declare-motion 'dtm/markdown-up)

  (map! :map evil-markdown-mode-map
        [remap markdown-backward-same-level] #'dtm/markdown-backward-same-level
        [remap markdown-forward-same-level] #'markdown-outline-next-same-level
        [remap markdown-up-heading] #'dtm/markdown-up))

;;* Programming Languages
;; Don't replace case when programming
(setq-hook! 'prog-mode-hook dabbrev-case-replace nil)

(with-eval-after-load 'eldoc
  (setq eldoc-echo-area-use-multiline-p nil)

  ;; Add Eldoc based fallback for "K" `+lookup/documentation'
  (add-hook '+lookup-documentation-functions #'dtm-eldoc-help-at-point)

  (set-popup-rule! (rx "*eldoc") :height 0.3))

;; Header line showing current defun
(use-package topsy
  :hook ((prog-mode . topsy-mode)
         (magit-section-mode . topsy-mode))
  :config
  ;; Account for `header-line-indent-width' and debounce `topsy-fn' (helps w/ smooth scrolling)
  (setq topsy-header-line-format
        '((:propertize " " display (space :align-to header-line-indent-width))
          (:eval (dtm-topsy-fn-debounce))))

  ;; Smarter fallback function
  (setf (alist-get nil topsy-mode-functions) #'dtm-topsy-fallback-fn)

  ;; We circumvent `header-line-indent-mode' for efficiency
  (add-hook 'display-line-numbers-mode-hook #'dtm-topsy-header-line-update))

(when (modulep! :tools lsp)
  ;; Enforce `dtm-lsp-ignored-modes'
  (advice-add 'lsp! :before-while #'dtm-lsp-run-p))

(with-eval-after-load 'eglot
  ;; Remove hook functions that Eglot replaces
  (add-hook 'eglot-managed-mode-hook #'dtm-eglot-managed-mode-h)

  ;; Make Eglot respect `dtm-lsp-ignored-modes'
  (advice-add 'eglot-current-server :before-while #'dtm-lsp-run-p)

  ;; Remove non-Eglot Eldoc functions so they don't take precedence
  (advice-add 'eglot--managed-mode :around #'dtm-eglot--managed-mode-a)

  ;; Prevent `eglot-inlay-hints-mode' from auto activating
  (advice-add 'eglot--maybe-activate-editing-mode :around #'dtm-eglot--maybe-activate-editing-mode-a))

;;;###package compile
(add-hook 'compilation-mode-hook #'dtm-scroll-process-friendly-h)

(with-eval-after-load 'comint
  (setq comint-input-ignoredups t
        comint-scroll-to-bottom-on-input 'this
        comint-scroll-to-bottom-on-output 'others)

  (add-hook 'comint-mode-hook #'dtm-scroll-process-friendly-h)
  (add-hook 'comint-mode-hook #'dtm-hide-eob-on-window-change)

  ;; Prompt to create directory if missing
  (advice-add 'comint-write-input-ring :before #'dtm-comint-write-input-ring-a)

  ;; Complement `doom--comint-enable-undo-a' in .emacs.d/lisp/doom-emacs.el
  (advice-add 'comint-truncate-buffer :around #'dtm-undo-exclude-and-reset-a)

  ;; Shell style clear REPL binding
  (map! :map comint-mode-map
        :n "C-l" #'comint-clear-buffer
        :localleader "r" #'dtm/consult-repl-history))

;;;###package term
(add-hook 'term-mode-hook #'dtm-scroll-process-friendly-h)

(with-eval-after-load 'eshell
  (add-hook 'eshell-mode-hook #'dtm-scroll-process-friendly-h)

  ;; Fuzzy match parent directories (a.k.a. "bd")
  ;; The "z" command does the same but for dir history
  (add-to-list '+eshell-aliases '("up" "eshell-up $1")))

(with-eval-after-load 'ghostel
  ;; Prompt to install missing modules in `ghostel-comint-mode'
  (add-hook! 'ghostel-comint-mode-hook (ghostel--load-module 'prompt-user))

  (map! :map ghostel-semi-char-mode-map
        [remap ghostel-yank-pop] #'dtm/ghostel-yank-pop-consult))

(with-eval-after-load 'sh-script
  (map! :map sh-mode-map
        :nv [C-return] #'dtm/ghostel-send-current-region-or-line
        :localleader
        "TAB" #'dtm/ghostel-other-window
        "l" (cmd! (dtm/ghostel-send-current-region-or-line 'no-step))))

;; Recognize Apptainer/Singulairity definition files
(push `(,(rx (seq ".def" eos)) . conf-unix-mode) auto-mode-alist)

(when (modulep! :lang emacs-lisp)
  ;; Recognize `lispy-outline' bullets and add Imenu groups
  (setq +emacs-lisp-outline-regexp
        "^[ \t]*;;[;*]+[ \t]+\\([^\n]*?\\)\\(?:[ \t]*-[-*]-[^\n]*\\|$\\)")

  (add-hook 'emacs-lisp-mode-hook #'dtm-elisp-extend-imenu-h 'append)

  (set-face-attribute 'elisp-shorthand-font-lock-face nil :foreground 'unspecified)

  (defalias 'elisp-mode #'emacs-lisp-mode))

(with-eval-after-load 'elisp-mode
  (map! :map (emacs-lisp-mode-map lisp-interaction-mode-map)
        :localleader :prefix "d"
        :desc "Debug defun enable"     "d" #'+emacs-lisp/edebug-instrument-defun-on
        :desc "Debug defun disable"    "D" #'+emacs-lisp/edebug-instrument-defun-off
        :desc "Remove instrumentation" "r" #'edebug-remove-instrumentation))

(with-eval-after-load 'edebug
  ;; Stop Eldoc from hiding echoed values
  (add-hook! 'edebug-mode-hook (eldoc-mode (if edebug-mode -1 +1)))

  (map! :map edebug-mode-map :n "R" #'edebug-remove-instrumentation))

(with-eval-after-load 'elisp-refs
  (set-popup-rule! "\\*refs:" :slot 2 :vslot -8 :size 0.3 :select t :ttl 120)

  ;; Open files in other window to preserve the popup window
  (button-type-put 'elisp-refs-path-button
    'action #'dtm-elisp-refs-button-other-window)

  (map! :map elisp-refs-mode-map
        [remap elisp-refs-visit-match] #'elisp-refs-visit-match-other-window))

(with-eval-after-load 'lispy
  ;; Prettier function evaluation
  (setq lispy-eval-display-style 'overlay)

  ;; Undo doom's `+emacs-lisp-outline-regexp' integration for font-lock parity
  (setq lispy-outline "^;;\\(?:;[^#]\\|\\*+\\)")
  (advice-remove #'lispy-outline-level #'+emacs-lisp-outline-level)

  ;; Make `lispy-goto-symbol' (M-.) behave better with evil
  (evil-add-command-properties #'lispy-goto-symbol :jump t)
  (advice-add 'lispy-goto-symbol :after (lambda (&rest _) (evil-insert-state)))

  ;; Add Evil recentring commands to knight hydra (bound to "z")
  (defhydra+ lh-knight ()
    ("t" evil-scroll-line-to-top :exit t)
    ("z" evil-scroll-line-to-center :exit t)
    ("b" evil-scroll-line-to-bottom :exit t)
    ("q" nil))

  ;; Overwrite `lispy-occur' kbind (we drop the swiper package anyway)
  (lispy-define-key lispy-mode-map "y" #'dtm/lispy-yank-list)
  (lispy-define-key lispy-mode-map "c" #'dtm/lispy-change-symbol)
  (lispy-define-key lispy-mode-map "i" #'dtm/lispy-step-into)
  (lispy-define-key lispy-mode-map "D" #'dtm/lispy-delete-list)
  (lispy-define-key lispy-mode-map "S" #'dtm/lispy-wrap-round)
  (lispy-define-key lispy-mode-map "I" #'dtm/lispy-eval-and-insert)
  (lispy-define-key lispy-mode-map "H" #'lispy-slurp-or-barf-left)
  (lispy-define-key lispy-mode-map "L" #'lispy-slurp-or-barf-right)
  (lispy-define-key lispy-mode-map "P" #'dtm/lispy-paste-before)

  ;; Add/move around some of the keys to be more Evil
  (map! :map lispy-mode-map
        "=" #'special-lispy-tab
        "A" #'special-lispy-ace-subword
        "E" #'special-lispy-eval-other-window
        "J" #'special-lispy-move-down
        "K" #'special-lispy-move-up
        "Y" #'special-lispy-clone
        "g" #'special-lispy-other-mode
        "G" #'special-lispy-beginning-of-defun
        "n" #'special-lispy-narrow
        "N" #'special-lispy-widen
        "o" #'special-lispy-different
        "p" #'special-lispy-paste
        "s" #'special-lispy-stringify))

(with-eval-after-load 'lispyville
  ;; Custom (atom-movement t) key-theme
  (dtm-lispyville-smart-remap evil-forward-WORD-begin #'lispyville-forward-atom-begin)
  (dtm-lispyville-smart-remap evil-forward-WORD-end #'lispyville-forward-atom-end)
  (dtm-lispyville-smart-remap evil-backward-WORD-begin #'lispyville-backward-atom-begin)
  (dtm-lispyville-smart-remap evil-backward-WORD-end #'lispyville-backward-atom-end)

  ;; Tweak mark-toggle key-theme (allows switching between lispy & evil selection)
  (lispy-define-key lispy-mode-map "v" #'lispyville-toggle-mark-type)
  (advice-add 'lispyville-toggle-mark-type :around #'dtm-lispyville-toggle-mark-type-a))

;; Modify key-theme
(setq lispyville-key-theme
      '((operators normal) (prettify insert) mark-toggle c-w
        slurp/barf-lispy additional additional-insert))

(with-eval-after-load 'eros
  ;; Large results can freeze emacs, this limits the inconvenience
  (setq eros-eval-result-duration 2))

(with-eval-after-load 'ess
  ;; Use current dir for session
  (setq ess-startup-directory-function #'dtm-ess-startup-dir
        ess-ask-for-ess-directory nil
        ess-r-prettify-symbols nil
        ess-use-ido nil
        ess-style 'RStudio)

  (add-hook 'ess-mode-hook #'dtm-ess-mode-line-compact-process)
  (add-hook 'inferior-ess-mode-hook #'dtm-inferior-ess-mode-h)

  ;; We have better comint defaults than the ESS module's defaults
  (remove-hook! 'inferior-ess-mode-hook
    #'doom--setq-comint-move-point-for-output-for-inferior-ess-mode-h
    #'doom--setq-comint-scroll-to-bottom-on-output-for-inferior-ess-mode-h
    #'doom--setq-comint-scroll-to-bottom-on-input-for-inferior-ess-mode-h)

  ;; Make `tab-width' follow `ess-indent-offset'
  (set-indent-vars! 'ess-r-mode 'ess-indent-offset)

  ;; Enable additional font locking
  (dolist (keyword '(ess-fl-keyword:fun-calls ess-fl-keyword:numbers ess-R-fl-keyword:F&T))
    (setf (alist-get keyword ess-R-font-lock-keywords) t))

  (dtm-face-redefine 'ess-numbers-face :inherit 'font-lock-number-face)

  ;; Improve lookup experience
  (set-lookup-handlers! '(ess-r-mode ess-julia-mode)
    :documentation #'dtm/ess-lookup-documentation)

  ;; Deactivate the `ess-filename-completion' capf in favour of `cape-file'
  (add-hook! '(ess-mode-hook inferior-ess-mode-hook) #'dtm-corfu-ess-r-setup-capf)

  ;; Prevent ESS-R capfs from blocking further completion when process is busy
  (advice-add 'ess-r-package-completion :around #'dtm-ignore-user-error-a)
  (advice-add 'ess-r-object-completion :around #'dtm-ignore-user-error-a)

  ;; Register jumps when moving after eval
  (advice-add 'ess-skip-thing :around #'doom-set-jump-a)
  (advice-add 'ess-eval-region :around #'dtm-set-jump-a)

  ;; BUG: fix "Cannot syntax-propertize N..M because of narrowing!"
  (advice-add 'inferior-ess-fontify-region :before #'dtm-inferior-ess-fontify-region-a)

  ;; BUG prevent `ess-set-width' from setting invalid window sizes
  (advice-add 'ess-calculate-width :around #'dtm-ess-calculate-width-a)

  ;; BUG highlight single warning messages + more visible font
  (add-to-list 'ess-R-message-prefixes "Warning message")
  (setq ess-R-error-face 'show-paren-mismatch
        ess-R-fl-keyword:messages
        (cons (regexp-opt ess-R-message-prefixes 'enc-paren)
              'ess-R-error-face))

  ;; ESS R keybindings, make < add a <-, type twice to undo (same goes for >)
  (map! (:map (ess-r-mode-map inferior-ess-r-mode-map)
         :i "C-x C-a" #'ess-r-insert-obj-col-name
         :i "<"       #'dtm/ess-r-insert-assign
         :i ">"       #'dtm/ess-r-insert-pipe
         (:localleader
          :desc "Environment list R objects" "E" #'ess-rdired
          :desc "Print last value"           "k" #'dtm/ess-print-last-value
          :desc "Print current env"          "K" #'dtm/ess-print-ls-str
          :desc "View R object"              "o" #'ess-view-data-print
          :desc "Change selected process"    "s" #'ess-switch-process
          :desc "Quit Process"               "q" #'dtm/ess-quit-and-kill-no-save))

        (:map ess-r-mode-map
         ;; Only works in GUI Emacs
         :nv [C-return] #'ess-eval-region-or-line-and-step
         :localleader
         :desc "Eval reg|func|para"         "e" #'ess-eval-region-or-function-or-paragraph
         :desc "Source current file"        "S" #'ess-load-file
         :desc "Eval reg|func|para step"    "," #'dtm/ess-eval-rfp-and-step-recenter
         :desc "Eval object at point"       "." #'dtm/ess-eval-object-at-point)

        (:map inferior-ess-mode-map
         :n "RET" #'inferior-ess-send-input
         :localleader
         "TAB" #'ess-switch-to-inferior-or-script-buffer
         "h"    'ess-doc-map
         "p"    'ess-r-package-dev-map
         "v"    'ess-dev-map
         "x"    'ess-extra-map)

        (:map ess-dev-map
         "g" #'dtm/ess-debug-goto-previous)

        (:map ess-extra-map
         "w" #'dtm/ess-update-width)

        (:map ess-debug-minor-mode-map
         "M-K" #'dtm/ess-print-last-value
         "M-L" #'dtm/ess-print-ls-str)))

(with-eval-after-load 'ess-tracebug
  ;; Track previous debug position for `dtm/ess-debug-goto-previous' & `dtm/ess-print-last-value'
  (advice-add 'ess--dbg-activate-overlays :before #'dtm-ess-debug-track-previous))

(with-eval-after-load 'ess-s-lang
  ;; Imenu search entries, best invoked with `consult-imenu' (SPC s i)
  (add-to-list 'ess-imenu-S-generic-expression
               '("Section" "^\\(#+ .+\\) [-=#]\\{4,\\}" 1)))

(use-package ess-plot
  :hook (ess-r-post-run . ess-plot-on-startup-h))

(with-eval-after-load 'python
  ;; Remove deprecated Ipython flag
  (delete "--no-color-info" +python-ipython-command)

  ;; BUG: Doom only enables `pipenv-mode' for `python-mode'
  (add-hook 'python-ts-mode-hook #'pipenv-mode)

  ;; Restore `comint-scroll-to-bottom-on-output'
  (add-hook 'inferior-python-mode-hook #'dtm-inferior-python-mode-h)

  (map! (:map (python-mode-map python-ts-mode-map)
         :nv [C-return] #'dtm/elpy-send-dwim-and-step
         (:localleader
          :desc "Eval buffer"            "b"   #'elpy-shell-send-buffer
          :desc "Eval function"          "f"   #'elpy-shell-send-defun
          :desc "Eval DWIM"              "l"   #'dtm/elpy-send-dwim
          :desc "Eval top statement"     "s"   #'elpy-shell-send-top-statement
          :desc "Source current file"    "S"   #'elpy-shell-send-file
          :desc "Eval DWIM and step"     ","   #'dtm/elpy-send-dwim-and-step
          :desc "Print symbol or region" "."   #'dtm/elpy-print-symbol-or-region
          :desc "Switch to REPL"         "TAB" #'elpy-shell-switch-to-shell))

        (:map inferior-python-mode-map
         :localleader
         :desc "Switch to script" "TAB" #'elpy-shell-switch-to-buffer)

        (:map (python-mode-map python-ts-mode-map inferior-python-mode-map)
         :localleader :prefix ("c" . "Conda")
         "g" #'dtm/conda-env-guess
         "a" #'conda-env-activate
         "A" #'conda-env-activate-path
         "d" #'conda-env-deactivate)))

(use-package elpy-shell
  :defer t
  :config
  ;; Use Doom to create Elpy process for Pyenv support (also starts conda)
  (advice-add 'elpy-shell-get-or-create-process
              :override #'dtm-elpy-shell-get-doom-process-a))

;; Enable conda before compiling (useful for Snakemake)
(when (modulep! :lang python +conda)
  (add-hook 'compilation-mode-hook #'dtm-conda-env-guess-maybe))

(use-package snakemake-mode
  :defer t
  :init
  (add-to-list 'dtm-lsp-ignored-modes 'snakemake-mode))

(with-eval-after-load 'csv-mode
  ;; Assume the first line of a csv is a header
  (setq csv-header-lines 1)

  ;; Ensure delimiters are not hidden when aligning
  (setq-hook! 'csv-mode-hook
    buffer-invisibility-spec nil))

;; Recognize .bed files as TSV
(push `(,(rx (seq "." (or "bed" "agp") eos)) . tsv-mode) auto-mode-alist)

(load! "+keybindings")
