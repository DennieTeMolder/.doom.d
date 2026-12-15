;;; dtm-lib.el --- Library of personal functions -*- lexical-binding: t; -*-

;;* Utility
(defun dtm-doctor-running-p ()
  "Returns t when the doom doctor CLI is running.
Required because doctor sets `noninteractive' to nil."
  (boundp 'doom-doctor--errors))

(defun dtm-member-previous (item lst &optional test key)
  "Return the sublist of LST where the KEY of `cdr' matches ITEM using TEST.
Defaults to comparing with `car' using `equal'."
  (or test (setq test #'equal))
  (or key (setq key #'car))
  (unless (listp lst)
    (signal 'wrong-type-argument (list 'listp lst)))
  (named-let loop-list ((curr lst)
                        (prev nil))
    (cond ((not curr) nil)
          ((funcall test item (funcall key curr)) prev)
          (t (loop-list (cdr curr) curr)))))

(defmacro dtm-to-front (item lst &optional test key)
  "Push ITEM to the front of LST, modifying it in place.
ITEM is matched by comparing to KEY using TEST, see `dtm-member-previous'."
  `(progn
     (when-let ((prev (dtm-member-previous ,item ,lst ,test ,key)))
       (push (cadr prev) ,lst)
       (setcdr prev (cddr prev)))
     ,lst))

(defun dtm-buffer-list-unsaved (&optional buffers)
  "Return all modified BUFFERS with an associated file. Defaults to `buffer-list'."
  (thread-last
    (or buffers (buffer-list))
    (cl-remove-if-not #'buffer-modified-p)
    (mapcar #'buffer-file-name)
    (remq nil)))

(defun dtm-file-local-readable-p (file)
  "Return non-nil if FILE is local and readable."
  (unless (file-remote-p file)
    (file-readable-p file)))

(defun dtm-ensure-dir (dir &optional default-dir parents)
  "Check if DIR exists in DEFAULT-DIR, else create it and optionally its PARENTS."
  (setq dir (expand-file-name (file-name-as-directory dir) default-dir))
  (unless (file-exists-p dir)
    (make-directory dir parents))
  dir)

(defun dtm-file-name-as-title (&optional fname)
  "Convert NAME to title by replacing _,... to space and capitalising.
If NAME is not provided `buffer-file-name' is used."
  (let ((name (file-name-base (or fname buffer-file-name))))
    (capitalize (replace-regexp-in-string "[^A-Za-z0-9]+" " " name))))

(defun dtm-point-mark-same-line-p ()
  "Returns t if point and mark are on the same line"
  (<= (pos-bol) (mark) (pos-eol)))

(defun dtm-deactivate-mark ()
  "Run `deactivate-mark', keeping point left if `dtm-point-mark-same-line-p'."
  (and (< (mark) (point))
       (dtm-point-mark-same-line-p)
       (exchange-point-and-mark))
  (deactivate-mark))

(defun dtm-region-as-string (&optional deactivate)
  "Return marked region as a bare string. If DEACTIVATE call `dtm-deactivate-mark'."
  (when (use-region-p)
    (prog1 (buffer-substring-no-properties (mark) (point))
      (when deactivate (dtm-deactivate-mark)))))

(defun dtm-current-line-as-string ()
  "Return the current line as string."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(defun dtm-line-empty-p ()
  "Returns non-nil if the current line contains only whitespace."
  (save-excursion
    (beginning-of-line)
    (looking-at-p "[[:space:]]*$")))

(defun dtm-code-line-p ()
  "Returns nil if current line is blank or a comment."
  (save-excursion
    (eq (goto-char (pos-bol))
        (progn (forward-comment 1) (pos-bol)))))

(defun dtm-skip-comments-blank-lines (&optional direction)
  "Move in DIRECTION past comments and blank lines."
  (cond ((natnump (or direction 1))
         (forward-comment 9999))
        ((not (dtm-code-line-p))
         (forward-comment -9999))))

(defun dtm-advice-list (symbol)
  "Return the list of functions advising SYMBOL."
  (let (result)
    (advice-mapc (lambda (ad props) (push ad result))
     symbol)
    (nreverse result)))

(defvar dtm-doom-build-dir
  (file-name-as-directory
   (file-name-concat
    doom-local-dir "straight" (format "build-%s" emacs-version)))
  "Directory used by Doom for storing build packages.
Ref: lisp/doom-straight.el")

(defun dtm-straight-prioritize (pkg-dir)
  "Move/add package with base PKG-DIR to the front of `load-path'."
  (let ((pkg-path (concat dtm-doom-build-dir pkg-dir)))
    (if (file-exists-p pkg-path)
        (setq load-path (cons pkg-path (delete pkg-path load-path)))
      (warn "Could not find: %s" pkg-path))))

(defmacro dtm-profile (&rest body)
  "Profile CPU usage of BODY."
  `(unwind-protect (progn
                     (profiler-start 'cpu)
                     ,@body)
     (profiler-stop)
     (profiler-report)))

(defun dtm-face-redefine (face &rest spec)
  "Redefine SPEC of FACE defined by `defface'.
SPEC can either be a \"face spec\" like `defface', multiple attribute-value
pairs like `set-face-attribute', or a plist."
  (when (length< spec 2) (setq spec (car spec)))
  (unless (listp (car-safe spec)) (setq spec `((t ,spec))))
  (face-spec-set face spec 'face-defface-spec))

(defmacro dtm-set-jump-maybe ()
  "Register a jump of enclosing function was called interactively"
  '(and (called-interactively-p 'any)
        (better-jumper-set-jump)))

(defun dtm-set-jump-a (orig-fn &rest args)
  "Variation on `doom-set-jump-maybe-a' that stores `mark' for regions."
  (if (not (region-active-p))
      (apply #'doom-set-jump-maybe-a orig-fn args)
    (when-let* (((bound-and-true-p evil-visual-mark))
                (pos (marker-position evil-visual-mark)))
      (unless (<= (pos-bol) pos (pos-eol))
        (better-jumper-set-jump pos)))
    (let ((evil--jumps-jumping t)
          (better-jumper--jumping t))
      (apply orig-fn args))))

;;* General advice
(defun dtm-ignore-user-error-a (orig-fun &rest args)
  "Calls ORIG-FUN with ARGS, return nil when an `user-error' is raised.
Intended as :around advice (e.g. for capf functions)."
  (condition-case err
      (apply orig-fun args)
    (user-error nil)))

(defun dtm-undo-exclude-and-reset-a (orig-fn &rest args)
  "Call ORIG-FN without undo and reset `buffer-undo-list'.
Intended as :around advice."
  (buffer-disable-undo)
  (unwind-protect (apply orig-fn args)
    (setq buffer-undo-list nil)
    (buffer-enable-undo)))

(defun dtm-y-or-n-p-trash-a (orig-fun &rest args)
  "Replace delete by trashed in `y-or-n-p' prompts within ORIG-FUN.
Respects `delete-by-moving-to-trash'. Intended as :around advice."
  (letf! ((defadvice y-or-n-p (:filter-args (args))
            (when delete-by-moving-to-trash
              (setcar args (string-replace "delete" "trash" (car args))))
            args))
    (apply orig-fun args)))

(defun dtm-cusomize-save-ignore-a (orig-fn &rest args)
  "Evaluate ORIG-FN with ARGS suppressing `customize-save-variable'.
Intended as :around advice."
  (cl-letf (((symbol-function 'customize-save-variable) #'ignore))
    (apply orig-fn args)))

;;* Buffer functions
(defun dtm-buffer-dir-remote-p (&optional buf)
  "Returns t if BUF belongs to a remote directory."
  (or buf (setq buf (current-buffer)))
  (ignore-errors (file-remote-p (buffer-local-value 'default-directory buf))))

(defun dtm-get-buffer (b-or-n)
  "Wrapper for `get-buffer', that handles `read-buffer' cons cells."
  (let ((buf (cond ((listp b-or-n) (cdr b-or-n))
                   ((stringp b-or-n) (get-buffer b-or-n))
                   (t b-or-n))))
    (unless (bufferp buf)
      (error "No buffer found for: %s" b-or-n))
    buf))

;;* Window functions
(defun dtm/split-window-optimally (&optional window min-width)
  "Split WINDOW based on width of the new window after `balance-windows'.
Split right if width stays above MIN-WIDTH, else split below.
Defaults to `selected-window' and half of `split-width-threshold' + 10.
See also: `split-window-sensibly'"
  (interactive)
  (or min-width (setq min-width (+ (/ split-width-threshold 2) 10)))
  (with-selected-window (or window (selected-window))
    (let ((parent-tree (car (window--subtree (or (window-parent) (selected-window)))))
          width n-window)
      (if (windowp parent-tree)
          (setq n-window 2
                width (window-total-width))
        (setq n-window (1+ (if (car parent-tree) 1 (length (cddr parent-tree))))
              width (- (nth 2 (cadr parent-tree)) (nth 0 (cadr parent-tree)))))
      (setq window (if (< (/ width n-window) min-width)
                       (split-window-below)
                     (split-window-right)))
      (balance-windows (window-parent))))
  (if (called-interactively-p 'any) (select-window window) window))

(defun dtm/buffer-move-to-window ()
  "Move the current buffer to the window of `aw-select'."
  (interactive)
  (require 'ace-window)
  (let ((this-command 'ace-select-window)
        (aw-dispatch-when-more-than 2)
        (aw-dispatch-always nil)
        (p (point)))
    (when (eq 1 (length (aw-window-list)))
      (save-selected-window (dtm/split-window-optimally)))
    (aw-select " Ace - Move Buffer" #'aw-move-window)
    (goto-char p)))

(defun dtm-scroll-hide-eob (&optional window)
  "If lines past `point-max' are visible `recenter' to hide them."
  (with-selected-window (or window (selected-window))
    ;; If the first line is visible we cannot scroll any further
    (when (and (not (pos-visible-in-window-p 1))
               (pos-visible-in-window-p t))
      (save-excursion
        (goto-char (point-max))
        (recenter (- (1+ scroll-margin)))))))

(defun dtm-hide-eob-on-window-change ()
  "Call `dtm-scroll-hide-eob' if the windows size of `current-buffer' changes."
  (add-hook 'window-size-change-functions #'dtm-scroll-hide-eob 'append 'local))

(defun dtm/recenter-till-eob ()
  "Recenter point to middle of screen but do not scroll past EOB"
  (interactive)
  (recenter)
  (dtm-scroll-hide-eob))

;;* Dir-locals
(defun dtm-dir-locals-find-file-a (orig-fn &rest args)
  "Disable recursive file searches in `dired-mode' buffers.
Recursive paths in `dir-locals-directory-cache' are still returned.
Intended as `dir-locals-find-file' :around advice."
  ;; REVIEW: should this apply more generally?
  (if (derived-mode-p 'dired-mode)
      ;; Only search in `default-directory' for speed
      (letf! ((defun! locate-dominating-file (file name)
                (setq file (expand-file-name file))
                (when (and (not (directory-name-p file))
                           (file-directory-p file))
                  (setq file (file-name-as-directory file)))
                (when (if (stringp name)
                          (file-exists-p (expand-file-name name file))
                        (funcall name file))
                  file)))
        (apply orig-fn args))
    (apply orig-fn args)))

;;* Theme recommendations
(defvar dtm-first-hour-of-day 7
  "First hour of the day as integer")
(defvar dtm-last-hour-of-day 17
  "Last hour of the day as integer")
(defvar dtm-light-theme nil
  "Symbol of the theme that is active during the day.")
(defvar dtm-dark-theme nil
  "Symbol of the theme that is active at night")
(defvar dtm-presentation-theme nil
  "Symbol of theme active during `org-tree-slide-mode'.")
(defvar dtm-alternative-light-theme nil
  "Alternative `dtm-light-theme'.")
(defvar dtm-alternative-dark-theme nil
  "Alternative `dtm-dark-theme'.")

(defun dtm-theme-which-inactive (theme1 theme2)
  "Return THEME1 of not currently active, else return THEME2"
  (if (eq theme1 (car custom-enabled-themes)) theme2 theme1))

(defun dtm-recommend-theme ()
  "Recommend a NEW theme to use based on context and time of day."
 (if (bound-and-true-p org-tree-slide-mode)
     dtm-presentation-theme
   (let ((hour (string-to-number (substring (current-time-string) 11 13))))
     (if (member hour (number-sequence dtm-first-hour-of-day dtm-last-hour-of-day))
         (dtm-theme-which-inactive dtm-light-theme dtm-alternative-light-theme)
       (dtm-theme-which-inactive dtm-dark-theme dtm-alternative-dark-theme)))))

;;* UI
(defun dtm-doom-check-fonts ()
  "Check if doom fonts are installed, otherwise prevent a blank display."
  (when (display-graphic-p)
    (dolist (spec (list doom-font doom-variable-pitch-font doom-serif-font
                        doom-emoji-font doom-symbol-font))
      (when (and spec (not (find-font spec)))
        (warn "Font not found: %s (width: %s)"
              (font-get spec :family) (font-get spec :width))
        (font-put spec :family nil)
        (font-put spec :width nil)))))

(defun dtm-dashboard-ascii-banner-fn ()
  "Returns custom Doom dashboard banner string."
  (propertize
   (string-join
    '("                             "
      "  ,---.,-.-.,---.,---.,---.  "
      "  |---'| | |,---||    `---.  "
      "  `---'' ' '`---'`---'`---'  "
      "                         DOOM")
    "\n")
   'face '+dashboard-banner))

;;* Workspaces/perspectives
(defun dtm-workspace-switch-maybe (name)
  "Switch to workspace NAME if not already current"
  (unless (equal name (+workspace-current-name))
    ;; Recycle current workspace if empty
    (if (or (+workspace-exists-p name)
            (+workspace-buffer-list))
        (+workspace-switch name t)
      (+workspace-rename (+workspace-current-name) name))
    (+workspace/display)))

(defun dtm/buffer-move-to-workspace (name &optional alist)
  "Move `current-buffer' to workspace with NAME and switch"
  (interactive (list
                (completing-read "Move current buffer to workspace: "
                                 (+workspace-list-names))))
  (let ((buffer (current-buffer))
        (persp (get-current-persp))
        (persp-autokill-buffer-on-remove nil))
    (unless (equal name (+workspace-current-name))
      (when (persp-contain-buffer-p buffer persp)
        (persp-remove-buffer buffer persp))
      (dtm-workspace-switch-maybe name))
    (display-buffer-same-window buffer alist)))

(defvar dtm-workspace-dedicated-alist '()
  "List of base paths to open in a dedicated workspace/perspective.
Each element should be a `cons' of (PATH . WORKSPACE).")

(defun dtm-workspace-dedicated-persp-a ()
  "Open buffer in dedicated workspace based on `dtm-workspace-dedicated-alist'.
Intended as :before `persp-add-or-not-on-find-file' advice."
  (unless noninteractive
    (when-let ((path (or buffer-file-name default-directory)))
      (setq path (file-truename (expand-file-name path)))
      (cl-dolist (elt dtm-workspace-dedicated-alist)
        (when (string-prefix-p (car elt) path)
          (and (cdr elt) (dtm-workspace-switch-maybe (cdr elt)))
          (cl-return))))))

(defvar dtm-persp-with-dirvish-side '()
  "List of persps where `dirvish-side' should be activated.
Elements should be cons cells of: (name . path)")

(defun dtm-persp-remember-dirvish-side (_new-persp target)
  "Register persp to `dtm-persp-with-dirvish-side' if `dirvish-side' is open."
  (when-let* ((side-win (and (framep target)
                             (featurep 'dirvish-side)
                             (dirvish-side-session-visible-p)))
              (name (safe-persp-name (get-current-persp)))
              (path (with-selected-window side-win default-directory)))
    (cl-pushnew (cons name path) dtm-persp-with-dirvish-side
                :key #'car :test #'string=)))

(defun dtm-persp-restore-dirvish-side (type)
  "Restore `dirvish-side' if persp is in `dtm-persp-with-dirvish-side'."
  (when-let* (((eq type 'frame))
              (name (safe-persp-name (get-current-persp)))
              (path (cdr-safe (assoc name dtm-persp-with-dirvish-side))))
    (setq dtm-persp-with-dirvish-side
          (assoc-delete-all name dtm-persp-with-dirvish-side))
    (save-selected-window (dirvish-side--new path))))

(defun dtm-buffer-orphan-p (&optional buf)
  "Return t if buffer BUF does not belong to any workspace/perspective."
  (let ((buf (or buf (current-buffer))))
    (not (persp--buffer-in-persps (dtm-get-buffer buf)))))

(defun dtm/switch-orphan-buffer (buf)
  "Prompt user to select buffer matching `dtm-buffer-orphan-p'."
  (interactive
   (list (read-buffer "Select orphan-buffer: " nil t #'dtm-buffer-orphan-p)))
  (pop-to-buffer-same-window buf))

(defun dtm-persp-update-last-name (persp old-name new-name)
  "Update `persp-last-persp-name' from OLD-NAME to NEW-NAME.
Intended for `persp-renamed-functions'."
  (when (string= old-name persp-last-persp-name)
    (setq persp-last-persp-name new-name)))

;;* Projectile
(defvar dtm-true-emacs-dir (file-truename doom-emacs-dir)
  "Truename of what Doom considers to be the Emacs directory.")

(defvar dtm-project-ignore-regex nil
  "Regex string matching the root of projects to ignore.")

(defun dtm-project-ignored-p (path)
  "Return non-nil PATH is remote, temporary, or in `dtm-true-emacs-dir'.
Also checks against `dtm-project-ignore-regex'."
  (if (or (not path) (file-remote-p path)) 't
    (setq path (file-truename path))
    (or (string-prefix-p temporary-file-directory path)
        (string-prefix-p dtm-true-emacs-dir path)
        (and dtm-project-ignore-regex
             (string-match-p dtm-project-ignore-regex path)))))

(defun dtm-projectile-project-root-a (&optional dir)
  "Prevent potentially expensive Projecile root-dir lookup on ignored paths.
Intended as `projectile-project-root' :before-while advice."
  (not (dtm-project-ignored-p (or dir default-directory))))

;;* Doom-modeline
(defun dtm-doom-modeline-evil-update-visual (&optional arg)
  "Update mode line if ARG is nil or non-negative.
Intended as :after `evil-visual-highlight' advice."
  (unless (and (numberp arg) (< arg 1))
    (force-mode-line-update)))

;;* Doom Popup
(defun dtm-popup-ensure ()
  "Ensure a popup is selected."
  (or (+popup-window-p)
      (+popup/other)
      (user-error "No popups are open!"))
  (current-buffer))

(defun dtm/popup-raise ()
  "Wrapper for `+popup/raise' that will ensure a popup is selected."
  (interactive)
  (dtm-popup-ensure)
  (call-interactively #'+popup/raise)
  (when (bound-and-true-p mode-line-invisible-mode)
    (mode-line-invisible-mode -1)))

(defun dtm/popup-kill ()
  "Kill the currently open popup."
  (interactive)
  (dtm-popup-ensure)
  (+popup--remember (list (selected-window)))
  (kill-buffer-and-window))

(defun dtm-get-buffer-name (b-or-n)
  "Wrapper for `buffer-name', that handles `read-buffer' cons cells."
  (let ((bname (cond ((listp b-or-n) (car b-or-n))
                     ((bufferp b-or-n) (buffer-name b-or-n))
                     (t b-or-n))))
    (unless (stringp bname)
      (error "Could not find buffer string for: %s" b-or-n))
    bname))

(defun dtm/popup-only ()
  "Close all other popup except the currently selected one."
  (interactive)
  (let ((buf (dtm-popup-ensure)))
    (+popup/close-all)
    (display-buffer buf)))

(defun dtm-popup-get-rule (buf)
  "Returns (predicate . action) for BUF in `display-buffer-alist'.
Based on `+popup/diagnose'."
  (let ((bname (dtm-get-buffer-name buf)))
    (cl-loop for (pred . action) in display-buffer-alist
             if (and (functionp pred) (funcall pred bname action))
             return (cons pred action)
             else if (and (stringp pred) (string-match-p pred bname))
             return (cons pred action))))

(defun dtm-popup-buffer-p (&optional buf)
  "Returns t if BUF has a non-nil `set-popup-rule!' in `display-buffer-alist'."
  (or buf (setq buf (current-buffer)))
  (when-let ((rule (dtm-popup-get-rule buf)))
    (eq '+popup-buffer (caadr rule))))

(defun dtm/switch-popup-buffer (buf)
  "Prompt user to select buffer matching `dtm-popup-buffer-p'."
  (interactive
   (list (read-buffer "Select popup: " nil t #'dtm-popup-buffer-p)))
  (display-buffer buf))

(defun dtm-compilation-kill-if-success (buf)
  "Kill `compilation-mode' buffer BUF if compilation was successful."
  (when (string= ":exit [0]" (car (buffer-local-value 'mode-line-process buf)))
    (kill-buffer buf)))

;;* Imenu
(defun dtm-elisp-extend-imenu-h ()
  "Add `modulep!' and `+emacs-lisp-outline-regexp' support to `imenu'."
  (unless (cl-find "Module" imenu-generic-expression :test #'string= :key #'car)
    (push '("Module" "^\\s-*(when (modulep! +\\([^)]+\\))" 1)
          imenu-generic-expression))
  (setq imenu-generic-expression
        (append (cl-remove "Section" imenu-generic-expression :test #'string= :key #'car)
                `(("Section" ,+emacs-lisp-outline-regexp 1))))
  (setq imenu-generic-expression
        (append (cl-remove "Package" imenu-generic-expression :test #'string= :key #'car)
                '(("Package" "^\\s-*\\(?:;;;###package\\|(\\(?:package!\\|use-package!?\\|after!\\|with-eval-after-load\\)\\) +'?\\(\\_<[^ ()\n]+\\_>\\)" 1)))))

(defvar dtm-imenu-orginal-index-function nil
  "Original indexing function before calling `dtm-imenu-merge-index-h'")

(defun dtm-imenu-merge-index-h ()
  "Append results from `imenu-generic-expression' to the current imenu.
This is useful when the `imenu-create-index-function' does not
utilise the generic expression such as in `python-mode'.

Intended for appending to major-mode hooks."
  (setq-local dtm-imenu-orginal-index-function imenu-create-index-function
              imenu-create-index-function 'dtm-imenu-merge-index))

(defun dtm-imenu-merge-index ()
  "See `dtm-imenu-merge-index-h'."
  (let ((original-index (funcall dtm-imenu-orginal-index-function))
        (generic-index (imenu--generic-function imenu-generic-expression)))
    (append generic-index original-index)))

;;* Ibuffer
(defun dtm/ibuffer-orphans ()
  "Open an ibuffer window with all orphan buffers."
  (interactive)
  (let ((ibuffer-never-show-predicates '(persp--buffer-in-persps))
        (ibuffer-hook nil))
    (ibuffer)))

(defun dtm-ibuffer-popup-p (&optional buf)
  "Run `dtm-popup-buffer-p' but always return nil for `messages-buffer-name'."
  (or buf (setq buf (current-buffer)))
  (unless (string= (buffer-name buf) messages-buffer-name)
    (dtm-popup-buffer-p buf)))

(defun dtm-ibuffer-persp-filter-groups ()
  "Generate value for `ibuffer-filter-groups' based on perspectives.
Requires \"persp\" to be defined via `define-ibuffer-filter'.
Ref: `ibuffer-mode' section on \"Filter Groups\""
  (let ((persps (mapcar #'(lambda (pn) (list pn (cons 'persp pn)))
                        (cl-delete persp-nil-name
                                   (persp-names-current-frame-fast-ordered)
                                   :test 'string=))))
    `(("proc" (process))
      ,@persps
      ("popups" (predicate dtm-ibuffer-popup-p))
      (,persp-nil-name (persp . ,persp-nil-name)))))

(defun dtm-ibuffer-group-by-persp-h ()
  "Set the current filter groups to filter by perspective.
Based on `ibuffer-projectile-set-filter-groups' from ibuffer-projectile:
https://github.com/purcell/ibuffer-projectile"
  (interactive)
  (setq ibuffer-filter-groups (dtm-ibuffer-persp-filter-groups))
  (message "persp-ibuffer: grouping buffers by workspace")
  (let ((ibuf (get-buffer "*Ibuffer*")))
    (when ibuf
      (with-current-buffer ibuf
        (pop-to-buffer ibuf)
        (ibuffer-update nil t)))))

;;* Dired/Dirvish
(defun dtm-dirvish-setf-curr-layout (dv val)
  "Set curr-layout slot of `dirvish' struct DV to VAL.
Uses index to avoid `setf' void function errors."
  (if (eq (aref dv 10) (dv-curr-layout dv))
      (setf (aref dv 10) val)
    (warn "dtm-dirvish-setf-curr-layout: dv cl-defstruct has changed!")))

(defun dtm-dirvish--clear-session-a (dv &optional _from-quit)
  "Clear current layout of DV to make it single window.
This prevents the buffer from claiming the full frame when switched to later.
Intended as :after `dirvish--clear-session' advice."
  (dtm-dirvish-setf-curr-layout dv nil))

(defun dtm-dirvish-with-reuse-session-a (orig-fn &rest args)
  "Call ORIG-FUN with ARGS with `dirvish-reuse-session' = t.
Intended as :around advice."
  (let ((dirvish-reuse-session t))
    (ignore dirvish-reuse-session)
    (apply orig-fn args)))

(defun dtm-dirvish-preview-window-p (&optional window)
  "Returns t if WINDOW is a Dirvish preview window, defaults to `selected-window'."
  (when (fboundp 'dirvish-curr)
    (or window (setq window (selected-window)))
    (cl-some (lambda (win)
               (when-let (dv (with-current-buffer (window-buffer win)
                               (dirvish-curr)))
                 (eq window (dv-preview-window dv))))
             (window-list))))

(defun dtm-dirvish-dired-noselect-a (_ dir-or-list &rest _)
  "Remove DIR-OR-LIST from `dired-buffers' so its order is updated.
Intended as :after `dirvish-dired-noselect-a' advice."
  (when-let* ((dir (if (consp dir-or-list) (car dir-or-list) dir-or-list))
              (key (file-name-as-directory (expand-file-name dir)))
              (match (assoc key dired-buffers)))
    (setq dired-buffers (delq match dired-buffers))))

(defun dtm-dirvish-sort-history (hist)
  "Preserve sorting of HIST removing duplicates and the `default-directory'.
Intended for use as `vertico-sort-function' via `vertico-multiform-commands'."
  (let ((res))
    (dolist (x hist)
      (or (string= x default-directory)
          (cl-pushnew x res :test #'string=)))
    (nreverse res)))

(defun dtm/dired-first-line ()
  "Move point to the first line in the buffer."
  (interactive)
  (evil-goto-first-line)
  (move-end-of-line 1)
  (dired-move-to-filename))

(defun dtm/dired-last-line ()
  "Move the point to the last line in the buffer."
  (interactive)
  (evil-goto-line)
  (forward-char -1)
  (dired-move-to-filename))

(defun dtm/dired-do-delete ()
  "Delete marked or current file(s), with C-u toggle `delete-by-moving-to-trash'."
  (interactive)
  (let ((delete-by-moving-to-trash (if current-prefix-arg
                                       (not delete-by-moving-to-trash)
                                     delete-by-moving-to-trash)))
    (dired-do-delete)))

(defun dtm/dired-ediff ()
  "Compare file under cursor to file selected in prompt using Ediff"
  (interactive)
  (let* ((file (dired-get-filename t))
         (dir (dired-current-directory))
         (default nil)
         (target (read-file-name (format-prompt "Diff %s with" default file)
                                 default nil t)))
    (ediff (expand-file-name file dir) target)))

(defun dtm/dirvish-side ()
  "Wrapper for `dirvish-side' that always closes the window if visible."
  (interactive)
  (if-let (window (and (fboundp 'dirvish-side-session-visible-p)
                       (dirvish-side-session-visible-p)))
      (progn (select-window window) (dirvish-quit))
    (call-interactively #'dirvish-side)))

(defun dtm/dirvish-find-file ()
  "Like `find-file' but for use in `dirvish' buffers."
  (interactive)
  (dirvish--find-entry
   'find-file
   (read-file-name "Open: " nil default-directory
                   (confirm-nonexistent-file-or-buffer))))

(defun dtm/dirvish-search-cwd ()
  "Grep files from current directory, `dirvish-quit' on confirm."
  (interactive)
  (let ((dv (or (dirvish-curr)
                (user-error "Not a Dirvish buffer!")))
        (cwd default-directory))
    (when (dv-curr-layout dv)
      (dirvish-layout-toggle))
    ;; `dirvish-layout-toggle' temporarily messes with `default-directory'
    (let ((default-directory cwd)
          (dv-buf (current-buffer)))
      (+default/search-cwd)
      (set-buffer dv-buf)
      (dirvish-quit))))

(defun dtm/dirvish-narrow ()
  "Run `dirvish-narrow' and provide revert instruction after finish."
  (interactive)
  (call-interactively #'dirvish-narrow)
  (message "Run `revert-buffer' (%s) to un-narrow"
           (substitute-command-keys "\\[revert-buffer]")))

(defun dtm/dirvish-fd (dir pattern)
  "Like `dirvish-fd' but always prompts for PATTERN when interactive."
  (interactive (list (and current-prefix-arg
                          (read-directory-name "Fd target directory: " nil "" t))
                     (completing-read-multiple "Pattern: " nil)))
  (let ((current-prefix-arg '(16)))
   (dirvish-fd dir pattern)))

(defvar-local dtm-dired-omit-count 0
  "Number of files hidden by `dired-omit-mode'.")

(defun dtm-dired-omit-expunge-remember-a (count)
  "Set `dtm-dired-omit-count' to COUNT buffer local.
Intended as `dired-omit-expunge' :filter-return advice."
  (setq-local dtm-dired-omit-count count))

(defun dtm-dirvish-omit-ml-a (element)
  "Suppresses ELEMENT if `dtm-dired-omit-count' is 0.
Intended as `dirvish-omit-ml' :filter-return advice"
  (unless (zerop (or dtm-dired-omit-count 0))
    element))

(defun dtm/dirvish-do-subtree-toggle ()
  "Call `dirvish-subtree-toggle' on all marked files."
  (interactive)
  (dired-map-over-marks (dirvish-subtree-toggle) nil))

(defun dtm/dirvish-subtree-toggle ()
  "Like `dirvish-subtree-toggle' but C-u makes it act on marks."
  (interactive)
  (if current-prefix-arg (dtm/dirvish-do-subtree-toggle)
    (dirvish-subtree-toggle)))

;;* Vundo
(defun dtm-vundo-pre-enter-h ()
  "Ensure cursor remains visible in the edited buffer."
  (setq-local cursor-in-non-selected-windows t))

(defun dtm-vundo-post-exit-h ()
  "Revert `dtm-vundo-pre-enter-h'."
  (kill-local-variable 'cursor-in-non-selected-windows))

(defun dtm-vundo-diff-window ()
  "Return the diff window belonging to the current Vundo buffer."
  (get-buffer-window
   (concat "*vundo-diff-" (buffer-name vundo--orig-buffer) "*")))

(defun dtm-vundo-diff-window-resize (&optional window)
  "Resize the diff window to only show the relevant information."
  (unless (or window (setq window (dtm-vundo-diff-window)))
    (error "No vundo-diff window visible"))
  (let ((max-size 0.4))
   (with-selected-window window
     (unless (eq major-mode 'vundo-diff-mode)
       (error "Not a vundo-diff window: %s" window))
     (switch-to-buffer (window-buffer window))
     (goto-char (point-min))
     (forward-line 4)
     (recenter 0)
     (let ((delta (- (count-lines (point) (point-max)) 2 (window-height)))
           (delta-max (- (floor (* max-size (frame-height))) (window-height))))
       (window-resize window (min delta delta-max))))))

(defun dtm-vundo-live-diff-post-command ()
  "Post command hook function for live diffing."
  (unless (memq this-command '(vundo-quit vundo-confirm))
    (vundo-diff)
    (dtm-vundo-diff-window-resize)))

(define-minor-mode dtm-vundo-live-diff-mode
  "Live diff when moving in vundo buffer.
Ref: https://github.com/casouri/vundo/issues/112"
  :lighter ""
  (require 'vundo-diff)
  (if dtm-vundo-live-diff-mode
      (add-hook 'post-command-hook #'dtm-vundo-live-diff-post-command 0 'local)
    (remove-hook 'post-command-hook #'dtm-vundo-live-diff-post-command 'local)
    (with-current-buffer vundo--orig-buffer
      (vundo-diff--quit))))

;;* Image-mode
(defun dtm-image-overlay ()
  "Return current image overlay, create one if it not exists."
  (when (listp image-mode-winprops-alist)
    (or (image-mode-window-get 'overlay)
        (alist-get 'overlay (image-mode-window-put
                             'overlay (make-overlay (point-min) (point-max)))))))

(defun dtm/image-center ()
  "Center the current image in the window. Ref: `pdf-view-display-image'"
  (interactive)
  (when-let* ((overlay (dtm-image-overlay))
              (img-width (floor (car (image-size (image-get-display-property))))))
    (overlay-put overlay 'before-string
                 (when (> (window-width) img-width)
                   (propertize " " 'display
                               `(space :align-to ,(/ (- (window-width)
                                                        img-width)
                                                     2)))))))

(defun dtm-image-center-maybe ()
  "Call `dtm/image-center' if in `image-mode'.
Intended as :after `image-toggle-display-image' advice."
  (when (eq major-mode 'image-mode)
    (dtm/image-center)))

(defun dtm/image-cache-clear ()
  "Run `clear-image-cache' on all frames and prompt to clear `dirvish-cache-dir'."
  (interactive)
  (and (bound-and-true-p dirvish-cache-dir)
       (file-exists-p dirvish-cache-dir)
       (y-or-n-p (format "Also clear: '%s'? " dirvish-cache-dir))
       (delete-directory dirvish-cache-dir 'recursive))
  (clear-image-cache t)
  (message "Image cache(s) cleared"))

(defun dtm-image-mode--next-file-a (next-file)
  "Don't return NEXT-FILE if it is `buffer-file-name'.
Intended as :filter-return `image-mode--next-file' advice."
  (unless (and next-file (string= next-file buffer-file-name))
    next-file))

(defun dtm-image-mode--directory-buffers-a (bufs)
  "Update stale `dired' buffers in BUFS.
Intended as :filter-return `image-mode--directory-buffers' advice."
  (mapc (lambda (el)
          (when (eq 'dired (car el))
            (with-current-buffer (cdr el)
              (when (dired-buffer-stale-p)
                (revert-buffer)))))
        bufs))

;;* Elisp-refs
(defun dtm-elisp-refs-button-other-window (button)
  "Open the file referenced by BUTTON in the other window.
Ref: `elisp-refs--find-file'."
  (find-file-other-window (button-get button 'path))
  (goto-char (point-min)))

;;* Lispy
(defun dtm/lispy-mark-car ()
  "Wrap `lispy-mark-car' to also work on sharp-quoted symbols."
  (interactive)
  (letf! ((defadvice looking-at (:filter-args (args))
            (list (string-replace "'" "#'" (car args)))))
    (lispy-mark-car)))

(defun dtm/lispy-step-into (arg)
  "Step into the list at point, moving the point to after ARG atoms.
If REGION is active, call `dtm/lispy-mark-car' instead."
  (interactive "p")
  (cond ((region-active-p)
         (dtm/lispy-mark-car))
        ((lispy-left-p)
         (lispy-dotimes arg
           (if (lispy-left-p)
               (forward-char 1)
             (lispyville-forward-atom-end))))
        ((lispy-right-p)
         (lispy-dotimes arg
           (if (lispy-right-p)
               (forward-char -1)
             (lispyville-backward-atom-end))))
        (t (user-error "Unexpected"))))

(defun dtm/lispy-yank-list ()
  "Copy region or result of `lispy-mark-list' to kill-ring."
  (interactive)
  (unless (region-active-p)
    (lispy-mark-list 1)
    (exchange-point-and-mark)
    (evil-goggles--show-async-hint (region-beginning) (region-end)))
  (lispy-new-copy)
  (deactivate-mark))

(defun dtm/lispy-wrap-round (arg)
  "Surround the region of `lispy-mark-list' with parenthesis."
  (interactive "P")
  (let ((lispy-insert-space-after-wrap))
    (lispy-wrap-round arg)))

(defun dtm/lispy-delete-list ()
  "Call `lispy-delete-backward' on the current S-expression."
  (interactive)
  (if (region-active-p)
      (lispy-kill-at-point)
    (let ((right-p (cond ((lispy-right-p) t)
                        ((lispy-left-p) nil)
                        (t (user-error "Unexpected")))))
      (lispy-kill-at-point)
      (when (lispy-bolp) (lispy-delete-backward 1))
      (unless (and (lispy-right-p)
                   (or right-p
                       (save-excursion
                         (forward-char)
                         (lispy-right-p))))
        (lispy-forward 1))
      (unless right-p (backward-list)))))

(defun dtm/lispy-change-symbol (arg)
  "Call or `lispy-ace-symbol-replace' or delete region."
  (interactive "p")
  (if (region-active-p)
      (lispy-kill-at-point)
    (lispy-ace-symbol-replace arg)))

(defun dtm/lispy-eval-and-insert (arg)
  "ARG = 1 `lispy-eval-and-comment', ARG = 0/4 `lispy-eval-and-replace'.
Else call `lispy-eval-and-insert'."
  (interactive "p")
  (cond ((eq arg 1) (lispy-eval-and-comment))
        ((memq arg '(0 4)) (lispy-eval-and-replace))
        (t (lispy-eval-and-insert))))

(defun dtm/lispy-paste-before (arg)
  "Version of `lispy-paste' that pastes before the cursor."
  (interactive "p")
  (save-excursion
    (when (eq arg 1)
      (backward-char)
      (insert " "))
    (lispy-paste arg)))

;;* Lispyville
(defmacro dtm-lispyville-smart-remap (evil-fn lispy-fn)
  "Remap EVIL-FN to LISPY-FN unless `lispy--in-string-or-comment-p' is non-nil.
Ref: https://github.com/noctuid/lispyville/issues/284"
  `(define-key lispyville-mode-map
     [remap ,evil-fn]
     (general-predicate-dispatch ,lispy-fn
       (lispy--in-string-or-comment-p) #',evil-fn)))

(defun dtm-lispyville-toggle-mark-type-a (oldfun &rest args)
  "Around advice for `lispyville-toggle-mark-type' that preserves cursor position."
  (let ((evil-move-cursor-back nil)
        (evil-move-beyond-eol t))
    (apply oldfun args)))

;;* Ghostel
(defun dtm/ghostel-other-window ()
  "Switch to the dedicated `ghostel' terminal for the current workspace.
Uses `display-buffer-reuse-window'."
  (interactive)
  (unless (functionp '+ghostel--buffer-name)
    (autoload-do-load (symbol-function #'+ghostel/toggle)))
  (dlet ((ghostel-buffer-name (+ghostel--buffer-name)))
    (select-window
     (or (get-buffer-window ghostel-buffer-name)
         (display-buffer
          (save-window-excursion
            (with-current-buffer (ghostel)
              (setq-local ghostel-buffer-name-function nil)
              (current-buffer)))
          'display-buffer-reuse-window)))))

(defun dtm/ghostel-send-current-region-or-line (&optional no-step)
  "Send the current line to `dtm/ghostel-other-window'.
Moves the point to the next non-empty line unless NO-STEP is non-nil."
  (interactive "P")
  (let ((command (dtm-region-as-string 'deactivate)))
    (if command
        (setq command (string-trim command)
              no-step (or no-step (dtm-point-mark-same-line-p)))
      (setq command (dtm-current-line-as-string))
      (+nav-flash-blink-cursor))
    (unless no-step
      (forward-line)
      (dtm-skip-comments-blank-lines)
      (back-to-indentation))
    (save-selected-window
      (dtm/ghostel-other-window)
      (goto-char (point-max))
      (ghostel-send-string (concat command "\n")))))

(defun dtm/ghostel-cape-dabbrev ()
  "Ghostel compatible `cape-dabbrev' completion using `completing-read'.
`completion-at-point' fails for read-only buffers because preview is blocked.
Ref: https://github.com/akermu/emacs-libvterm/pull/401"
  (interactive)
  (let ((completion (dtm-cape-collect (cape-dabbrev))))
    (unless completion
      (user-error "cape-dabbrev: No completions"))
    (setq completion (completing-read "Dabbrev:" completion))
    (when (thing-at-point 'symbol)
      (evil-ghostel--passthrough-ctrl-w))
    (ghostel-send-string completion)))

(defun dtm/ghostel-yank-pop-consult ()
  "Re-implementation of `ghostel-yank-pop' that uses Consult."
  (interactive)
  (require 'consult)
  (if (memq last-command '(ghostel-yank ghostel-yank-pop))
      (ghostel-yank-pop)
    (when-let* ((text (consult--read-from-kill-ring)))
      (ghostel--on-user-input)
      (ghostel--paste-text text))))

;;* Vertico
(defun dtm-vertico-category (cand)
  "Return the Vertico category of CAND."
  (let ((cat (vertico--metadata-get 'category)))
    (or (and (eq cat 'multi-category)
             (car-safe (get-text-property 0 'multi-category (car cand))))
        cat)))

(defun dtm-vertico-truncate-file (cand)
  "Left-truncate long Vertico file candidates (CAND).
Intended as `vertico--format-candidate' :filter-args advice.
Ref: https://github.com/jdtsmith/vertico-truncate"
  (when (eq 'file (dtm-vertico-category cand))
    (let* ((str (car cand))
           (l (length str))
           (icon (length (cadr cand)))
           (w (- (vertico--window-width) icon 2)))
      (when (> l w)
        (setcar cand (concat "…" (truncate-string-to-width str l (- l w)))))))
  cand)

(defun dtm-vertico--affixate-a (orig-fn &rest args)
  "Update `default-directory' with `vertico--base' for ORIG-FN with ARGS.
Intended as `vertico--affixate' :around advice."
  (if (directory-name-p vertico--base)
      (let ((default-directory (if (file-name-absolute-p vertico--base)
                                   vertico--base
                                 (expand-file-name vertico--base))))
        (apply orig-fn args))
    (apply orig-fn args)))

(defvar-local dtm-vertico-first-group nil
  "Cons of (QUERY . FIRST_GROUP) for `dtm-vertico-next-group-a'.")

(defun dtm-vertico-next-group-a (orig-fn n)
  "Notify the user when a cycling back to the first group.
Intended as `vertico-next-group' :around advise."
  (when (cdr vertico--groups)
    (let ((query (minibuffer-contents-no-properties)))
      (unless (and dtm-vertico-first-group
                   (string= query (car dtm-vertico-first-group)))
        (setq-local dtm-vertico-first-group (cons query (car vertico--groups)))))
    (prog1 (funcall orig-fn n)
      (when (string= (car vertico--groups) (cdr dtm-vertico-first-group))
        (message "Back at first group")))))

(defun dtm-vertico-sort-registers (list)
  "Sort numbered registers in LIST first, the rest is sorted by alphabet.
Excludes empty and non-text registers. Intended for use with `consult-register'."
  (let ((regex (rx (seq bol "#" nonl (+ (not graph)) (?  "Garbage:") eol)))
        front back)
    (dolist (reg (vertico-sort-alpha list))
      (unless (string-match-p regex reg)
        (if (string-match-p "^#[0-9]" reg)
            (push reg front)
          (push reg back))))
    (nconc (nreverse front) (nreverse back))))

;;* Consult
(defun dtm/consult-repl-history ()
  "Call `consult-history' at end of buffer."
  (interactive)
  (goto-char (point-max))
  (call-interactively #'consult-history))

(defun dtm-consult-register-load-a (orig-fn &rest args)
  "Force ORIG-FN with ARGS to use `evil-paste-from-register'.
Intended as `consult-register-load' :around advice"
  (letf! (defun! insert-register (reg &optional arg)
           (evil-paste-from-register reg))
    (apply orig-fn args)))

(defun dtm/consult-imenu ()
  "Wrapper for `consult-imenu' diverts to mode specific commands."
  (interactive)
  (if (derived-mode-p 'org-mode)
      (consult-org-heading)
    (consult-imenu)))

(defun dtm-consult-org-headings-a (headings)
  "Sets height display property of HEADINGS to 1.
Intended as `consult-org--headings' :filter-return advice."
  (mapc (lambda (heading)
          (add-display-text-property 0 (1- (length heading))
                                     'height 1.0
                                     heading))
        headings))

;;* Corfu/Cape
(defun dtm/corfu-complete-always ()
  "Wrapper for `corfu-complete' that accepts the first selection when none
is selected."
  (interactive)
  (when (< corfu--index 0) (corfu-next))
  (corfu-complete))

(defun dtm-cape-collect (capf-table)
  "Collect all completions from the output of a capf as a list of strings."
  (all-completions "" (nth 2 capf-table)))

(defun dtm-cape-dict-add-h ()
  "Add `cape-dict' capf below `+corfu-add-cape-dabbrev-h'."
  (add-hook 'completion-at-point-functions #'cape-dict 30 'local))

(defun dtm-cape--dict-list-a (input)
  "Override advice for `cape--dict-list'.
Uses prefix matching and sorts the output."
  (let* ((inhibit-message t)
         (message-log-max nil)
         (default-directory
          (if (and (not (file-remote-p default-directory))
                   (file-directory-p default-directory))
              default-directory
            user-emacs-directory))
         (files (mapcar #'expand-file-name
                        (ensure-list
                         (if (functionp cape-dict-file)
                             (funcall cape-dict-file)
                           cape-dict-file))))
         (words
          (corfu-sort-length-alpha
           (apply #'process-lines-ignore-status
                  "grep"
                  (concat "-Eh"
                          (and (cape--case-fold-p cape-dict-case-fold) "i")
                          (and cape-dict-limit (format "m%d" cape-dict-limit)))
                  (concat "^" (regexp-quote input))
                  files))))
    (cons
     (apply-partially
      (if (and cape-dict-limit (length= words cape-dict-limit))
          #'equal #'string-search)
      input)
     (cape--case-replace-list cape-dict-case-replace input words))))

(defun dtm-cape-keyword-dict ()
  "Return results from `cape-keyword' and `cape-dict' combined."
  (cape-wrap-super #'cape-keyword #'cape-dict))

(defun dtm/cape-keyword-dict ()
  "Interactive version of `dtm-cape-keyword-dict'."
  (interactive)
  (cape-interactive #'dtm-cape-keyword-dict))

(defvar dtm-cape-dict-dir nil
  "Directory with `cape-dict' word dictionaries.")

(defvar dtm-cape-dict-personal-dir nil
  "Directory with personal `cape-dict' word dictionaries.")

(defun dtm/cape-dict-change-dictionary ()
  "Prompt user to change `cape-dict-file'.
Searches `dtm-cape-dict-dir' and `dtm-cape-dict-personal-dir'."
  (interactive)
  (let ((dict (mapcar
               (lambda (el) (and el (expand-file-name el dtm-cape-dict-dir)))
               (completing-read-multiple
                "Select dictionary for cape-dict:"
                (directory-files dtm-cape-dict-dir)
                (lambda (el) (not (string-match-p "\\." el))))))
        (pdict (mapcar
                (lambda (el) (and el (expand-file-name el dtm-cape-dict-personal-dir)))
                (completing-read-multiple
                 "Select personal dictionary for cape-dict:"
                 (directory-files dtm-cape-dict-personal-dir)
                 (lambda (el) (string= "dic" (file-name-extension el)))))))
    (setq-local cape-dict-file (nconc pdict dict))))

;;* Jinx
(defun dtm-global-jinx-mode-safe ()
  "Enable `global-jinx-mode' if `jinx--load-module' was successful."
  (require 'jinx)
  (condition-case err
      (progn (jinx--load-module) (global-jinx-mode))
    (error (message "Error: %s" (cadr err)))))

;;* Markdown
(defun dtm-flycheck-disable-proselint-rmd-h ()
  "Disable the \"proselint\" flycheck checker when in R markdown.
Intended for `markdown-mode-hook'."
  (when-let ((fname (buffer-file-name)))
    (when (string-match-p "\\.Rmd$" fname)
      (flycheck-disable-checker 'proselint))))

(defun dtm/markdown-backward-same-level ()
  "Move to previous list item or first heading above current line."
  (interactive)
  (if (or (markdown-on-heading-p) (markdown-cur-list-item-bounds))
      (markdown-outline-previous-same-level)
    (markdown-back-to-heading-over-code-block)))

(defun dtm/markdown-up ()
  "Move up in list or heading hierarchy. Ref: `markdown-outline-up'."
  (interactive)
  (unless (markdown-up-list)
    (if (markdown-on-heading-p)
        (markdown-up-heading 1)
      (markdown-back-to-heading-over-code-block))))

;;* Org-mode
(defun dtm-org-limit-styling-p ()
  "Return non-nil if limited styling should be applied."
  (or (eq major-mode 'doom-docs-mode)
      (doom-temp-buffer-p (current-buffer))
      (dtm-dirvish-preview-window-p)))

(defun dtm-org-fill-paragraph ()
  "Perform `org-fill-paragraph' unless el at point is a comment or source block."
  ;; Check if `auto-fill-mode' is active
  (when auto-fill-function
    (unless (memq (org-element-type (org-element-at-point-no-context))
                  '(src-block comment))
      (org-fill-paragraph))))

(defvar dtm-org-line-spacing 0
  "`line-spacing' used by `dtm-org-mode-setup-h'.
`org-modern-mode' recommends a value between 0.1-0.4.")

(defun dtm-org-mode-setup-h ()
  "Personal org-mode customisation's after mode startup"
  (unless (dtm-org-limit-styling-p)
    (if (version< emacs-version "31")
        (setq-local line-spacing dtm-org-line-spacing)
      (let ((spacing (/ dtm-org-line-spacing 2)))
        (setq-local line-spacing (cons spacing spacing))))
    (setq-local org-pretty-entities t)
    (org-appear-mode +1)
    (+word-wrap-mode +1)
    (+zen-light/toggle +1)
    (add-hook! 'evil-insert-state-exit-hook :local #'dtm-org-fill-paragraph)
    (dtm-org-link-as-png-check)))

(defun dtm-org-fold-font-lock-remove ()
  "Remove `org-activate-folds' from `font-lock-keywords'.
Prevents `font-lock-keyword-face' from propagating to line ends.
Intended for `org-font-lock-hook'."
  (font-lock-remove-keywords nil '(org-activate-folds)))

(defun dtm-org-get-title-value ()
  "Returns the value of #+TITLE for the current document"
  (cadar (org-collect-keywords '("TITLE"))))

(defun dtm/org-pretty-mode-toggle ()
  "Toggle `+org-pretty-mode' keeping `org-pretty-entities' in-sync.
Also syncs `org-appear-mode' and `org-pretty-entities-include-sub-superscripts'."
  (interactive)
  (let ((enable (not +org-pretty-mode)))
    (when (and org-pretty-entities enable)
      (setq-local org-pretty-entities nil))
    (setq-local org-pretty-entities-include-sub-superscripts enable)
    (+org-pretty-mode 'toggle)
    (org-appear-mode enable)))

(defun dtm/org-clock-in-after (&optional select)
  "Similar to C-u C-u `org-clock-in-last', but with ability to SELECT last clock."
  (interactive "@P")
  (org-clock-in
   nil
   (save-excursion
     (if select
         (let ((m (org-clock-select-task "Clock in after:")))
           (pop-to-buffer-same-window (marker-buffer m))
           (goto-char m))
       (org-clock-goto))
     (org-clock-get-last-clock-out-time))))

(defun dtm-org-insert-heading-check-blank ()
  "Enforce `org-blank-before-new-entry' assuming point is on a new entry.
Intended for `org-insert-heading-hook' when using `+org--insert-item'."
  (cond ((save-excursion
           (org-forward-heading-same-level -1)
           (org--blank-before-heading-p))
         (org-N-empty-lines-before-current 1))
        ((save-excursion
           (org-forward-heading-same-level 1)
           (org--blank-before-heading-p))
         (org-N-empty-lines-before-current 1))
        ((save-excursion
           (org-forward-heading-same-level 2)
           (org--blank-before-heading-p))
         (save-excursion
           (org-forward-heading-same-level 1)
           (org-N-empty-lines-before-current 1)))))

(defun dtm/org-link-kill ()
  "Kill the org link at point."
  (interactive)
  (let ((bounds (org--bounds-of-link-at-point)))
    (if bounds
        (kill-region (car bounds) (cdr bounds))
      (user-error "No link at point!"))))

(defun dtm-org-link-complete-name (&optional arg)
  "Complete Org link based on #+name:, <<target>>, and :CUSTOM_ID: values."
  (completing-read
   "Internal (#+name:, <<target>>, or :CUSTOM_ID:): "
   (org-element-map (org-element-parse-buffer 'element)
       '(headline paragraph table src-block target)
     (lambda (el)
       (pcase (org-element-type el)
         ('headline (let ((id (org-element-property :CUSTOM_ID el)))
                      (when id (concat "#" id))))
         ('target (org-element-property :value el))
         (_ (org-element-property :name el)))))))

(defun dtm/org-table-copy-to-clipboard ()
  "Copy the current table to the clipboard as TSV."
  (interactive)
  (unless (org-at-table-p)
    (user-error "Not an org table!"))
  (let ((tbl (org-table-to-lisp)))
    (gui-set-selection 'CLIPBOARD (orgtbl-to-tsv tbl nil)))
  (message "Table copied to clipboard"))

;;** Org-export (ox)
(defun dtm-org-odt-convert-prompt-a (&optional target output-fmt _open)
  "Request confirmation before conversion to `org-odt-preferred-output-format'.
Intended as :before-until `org-odt-convert' advice.
Should only activate during `org-export-dispatch' when not exporting async.
If conversion is canceled return TARGET like `org-odt--export-wrap'."
  (when (and (eq this-command 'org-export-dispatch)
             (not noninteractive))
    (unless (y-or-n-p (format "Convert '%s' to '%s'?" target output-fmt))
      target)))

(defvar dtm-org-export-source-file nil
  "Current source file. Set by `org-export-before-processing-functions'.
Not guaranteed to be correct during async export with multiple processes.")

(defun dtm-org-export-remember-source-file-h (&rest _)
  "Set `dtm-org-export-source-file' to `buffer-file-name'.
Intended for `org-export-before-processing-functions'."
  (setq dtm-org-export-source-file (buffer-file-name)))

(defun dtm-reftex-TeX-master-file-a (orig-fun &rest args)
  "Let bind `dtm-org-export-source-file' to `buffer-file-name' if nil.
RefTeX assumes `buffer-file-name' to be non-nil, which not always true.
Intended as :around advice for `reftex-TeX-master-file'."
  (let ((buffer-file-name (or buffer-file-name dtm-org-export-source-file)))
    (apply orig-fun args)))

;;** Org-link
(defvar dtm-org-link-as-png-dir "Media/"
  "Directory for storing converted png files.")

(defvar dtm-org-link-convert-executable
  ;; Avoid using the MS Windows command convert.exe .
  (unless (memq system-type '(ms-dos windows-nt))
    'executable-find)
  "Absolute path to the ImageMagick/convert program or `executable-find'.")

(defvar-local dtm-org-link-as-png-disable nil
  "Non-nil if org-link \"as_png:\" conversion should be disabled.
This variable takes precedence over `dtm-org-link-as-png-disabled-dispatchers'.")

(defvar dtm-org-link-as-png-disabled-dispatchers '(latex beamer)
  "List of `org-export-backends' for which \"as_png:\" conversion is disabled.")

(defun dtm-org-link-as-png-disabled-p ()
  "Returns non-nil if \"as_png:\" conversion is disabled in current context."
  (or dtm-org-link-as-png-disable
      (when (bound-and-true-p org-export-current-backend)
        (memq org-export-current-backend dtm-org-link-as-png-disabled-dispatchers))))

(defun dtm-org-link-as-png (tag)
  "Convert TAG to .png to the format generated by `dtm/org-link-as-png-convert'.
If TAG starts with an org link abbreviation (as defined by \"#+LINK:\") it is
expanded and the result is placed in ./Media/$LINKWORD/$TAG.

Intended for use in `org-link-abbrev-alist'."
  (if (dtm-org-link-as-png-disabled-p)
      (org-link-expand-abbrev tag)
    (file-name-concat
     (unless (string-match-p "^[~/.]" dtm-org-link-as-png-dir) ".")
     dtm-org-link-as-png-dir
     (thread-first
       (if-let ((split-at (string-search ":" tag)))
           (file-name-concat (substring tag nil split-at)
                             (substring tag (1+ split-at) nil))
         tag)
       (file-name-sans-extension)
       (concat ".png")))))

(defun dtm-org-link-string (link)
  "Return the raw string for org-element LINK without the description."
  (replace-regexp-in-string (rx (or "[[" (seq "]" (* nonl)))) ""
                            (buffer-substring-no-properties
                             (org-element-property :begin link)
                             (org-element-property :end link))))

(defun dtm-org-link-as-png-parse (link)
  "If LINK as an \"as_png:\" link, return file conversion alist (infile . outfile).
Else return nil"
  (let ((s (dtm-org-link-string link)))
    (when (string-prefix-p "as_png:" s)
      (thread-first
        (string-remove-prefix "as_png:" s)
        (org-link-expand-abbrev)
        (cons (org-element-property :path link))))))

(defun dtm-org-link-as-png-parse-all ()
  "Return a list of all \"as_png:\" file conversion in the current org buffer.
The elements of the list take the shape (infile . outfile)."
  (cl-remove-duplicates
   (remq nil (org-element-map (org-element-parse-buffer) 'link
               #'dtm-org-link-as-png-parse))
   :test #'string= :key #'cdr))

(defun dtm-org-link-as-png-conversions ()
  "Returns a categorised list of all \"as_png:\" conversion in the current org buf.
The zeroth element is total number of conversions
The first element is a list of conversions with missing output files
The second element is a list of conversions with outdated output files
The third element is a list of conversions with missing input files
These lists are similar to the return value of `dtm-org-link-as-png-parse-all'."
  (unless (dtm-org-link-as-png-disabled-p)
    (let ((conversions (dtm-org-link-as-png-parse-all))
          n-total missing outdated broken)
      (when conversions
        (setq n-total (length conversions))
        (dolist (conv conversions)
          (cond ((not (file-readable-p (cdr conv)))
                 (if (file-readable-p (car conv))
                     (push conv missing)
                   (push conv broken)))
                ((and (file-readable-p (car conv))
                      (file-newer-than-file-p (car conv) (cdr conv)))
                 (push conv outdated))))
        (list n-total missing outdated broken)))))

(defun dtm-org-link-as-png-check ()
  "Check the status of \"as_png:\" conversions in the current org buffer.
The result is printed to the echo-area."
  (when-let (conversions (dtm-org-link-as-png-conversions))
    (message "Org[as_png]: %s missing; %s outdated; %s broken (%s total)"
             (length (nth 1 conversions))
             (length (nth 2 conversions))
             (length (nth 3 conversions))
             (car conversions))))

(defun dtm/org-link-as-png-convert (&rest _)
  "Prompt the user to handle \"as_png:\" conversions for the current buffer."
  (interactive)
  (let ((conversions (dtm-org-link-as-png-conversions)))
    (if (not conversions)
        (message "Org[as_png]: No conversions detected")
      (let ((n-total (car conversions))
            (missing (nth 1 conversions))
            (outdated (nth 2 conversions))
            (n-broken (length (nth 3 conversions)))
            response)
        (if (not (or missing outdated))
            (message "Org[as_png]: All %s possible conversions are up to date (%s broken)"
                     (- n-total n-broken) n-broken)
          (setq response
                (thread-first
                  "Org[as_png]: %s missing; %d outdated (%d broken); Update [a]ll/[m]issing/[n]one? "
                  (format-prompt nil (length missing) (length outdated) n-broken)
                  (read-char-choice '(?a ?m ?n))))
          (if (not (memq response '(?a ?m)))
              (progn (message "Org[as_png]: Conversion cancelled by user") nil)
            (prog1 (dtm-org-link-as-png--convert
                    (append missing (when (eq ?a response) outdated)))
              ;; FIXME doesn't work when triggered by `org-export-before-parsing-functions'
              (font-lock-update))))))))

(defun dtm-org-link-as-png--convert (conversions)
  "Convert CONVERSIONS to PNG format.
CONVERSIONS should have the structure of `dtm-org-link-as-png-parse-all'."
  (unless (stringp dtm-org-link-convert-executable)
    (setq dtm-org-link-convert-executable (executable-find "convert")))
  (if (not (and dtm-org-link-convert-executable
                (file-executable-p dtm-org-link-convert-executable)))
      (progn (warn "Org[as_png]: `dtm-org-link-convert-executable' is non-executable!") nil)
    (let (warn-msg)
      (dolist (conv conversions)
        (let* ((infile (car conv))
               (outfile (cdr conv))
               (msg (format "Org[as_png]: Converting '%s' -> '%s'" infile outfile))
               (dir (file-name-directory outfile))
               status)
          (message "%s" msg)
          (with-temp-buffer
            (when dir (make-directory dir t))
            (insert "\n" msg "\n")
            (setq status
                  ;; The PNG32 prefix seems to prevent certain colorspace issues
                  (call-process dtm-org-link-convert-executable nil (current-buffer) nil
                                "-density" "250" "-quality" "90"
                                infile (concat "PNG32:" outfile)))
            (unless (and (numberp status) (= 0 status))
              (insert (format "Error, '%s' exited with status %s"
                              dtm-org-link-convert-executable status))
              (setq warn-msg (concat warn-msg (buffer-string)))))))
      (message "Org[as_png]: Done")
      (if warn-msg (progn (warn warn-msg) nil) t))))

;;* Org-modern
;; REVIEW This patch might be merged into org-mode in the future.
;; See: https://list.orgmode.org/87le6q5ip9.fsf@cassou.me/T/#u
(defface org-caption '((t (:inherit org-block)))
  "Face used for #+caption content.")

(defun dtm-org-modern--make-font-lock-keywords-a (ret-val)
  "Remove `org-activate-folds' and add #+caption rule to RET-VAL.
Intended as :filter-return `org-modern--make-font-lock-keywords' advice."
  ;; Prevent line-ends from inheriting `font-lock-keyword-face'
  ;; REVIEW this might have unintended side effects
  (nconc (delq 'org-activate-folds ret-val)
         ;; NOTE org-modern interferes with this rule if set during `org-font-lock-set-keywords-hook'
         `((,(rx (seq bol "#+" (or "caption" "CAPTION") ": " (group (+ nonl))))
            1 'org-caption t))))

;;* Org-clock-reminder
(defvar dtm-org-clock-reminder-mode-auto t
  "Controls `dtm-org-clock-reminder-mode-auto-h'.
Toggle with `dtm-org-clock-reminder-mode-auto-toggle'.")

(defun dtm-org-clock-reminder-mode-auto-toggle ()
  "Toggles `dtm-org-clock-reminder-mode-auto'."
  (interactive)
  (setq dtm-org-clock-reminder-mode-auto (not dtm-org-clock-reminder-mode-auto))
  (message "`org-clock-reminder-mode' will %s be automatically enabled when clocking in"
           (if dtm-org-clock-reminder-mode-auto "now" "no longer")))

(defun dtm-org-clock-reminder-mode-auto-h ()
  "Conditionally enables `org-clock-reminder-mode'.
Controlled by `dtm-org-clock-reminder-mode-auto'.
Intended for `org-clock-in-prepare-hook'."
  (when dtm-org-clock-reminder-mode-auto
    (org-clock-reminder-mode +1)))

(defun dtm-org-clock-reminder-clock-out-silent ()
  "Silent version of `org-clock-reminder-on-clock-out'."
  (setf org-clock-reminder-state :clocked-out)
  (org-clock-reminder-reset-timer))

(defun dtm-org-clock-reminder-fix ()
  "Ensure `org-clock-reminder-state' stays updated.
Intended for `org-clock-reminder-mode-hook'."
  (if org-clock-reminder-mode
      (progn
        ;; Org-clock-reminder-mode doesn't check if we are already clocked in
        (when (org-clocking-p) (org-clock-reminder-on-clock-in))
        (add-hook 'org-clock-cancel-hook #'dtm-org-clock-reminder-clock-out-silent))
    (remove-hook 'org-clock-cancel-hook #'dtm-org-clock-reminder-clock-out-silent)))

;;* Org-download
(defun dtm-org-download-file-format (filename)
  "Prefix FILENAME with `buffer-name' and `org-download-timestamp'."
  (format "%s%s--%s"
          (file-name-base (buffer-name))
          (format-time-string org-download-timestamp)
          filename))

;;* Org-tree-slide
(defun dtm-org-tree-slide-setup-h ()
  "Additional settings to prettify presentations"
  (if org-tree-slide-mode
      (progn
        (setq-local buffer-read-only t
                    evil-normal-state-cursor 'hbar)
        (display-line-numbers-mode -1)
        (hl-line-mode -1)
        (mixed-pitch-mode +1)
        (+org-pretty-mode +1)
        (org-appear-mode -1)
        (add-hook! 'minibuffer-exit-hook :append #'redraw-frame)
        (add-hook! 'pdf-view-mode-hook :append #'org-tree-slide-mode))
    (progn
      (setq-local buffer-read-only nil)
      (mixed-pitch-mode -1)
      (remove-hook! 'minibuffer-exit-hook #'redraw-frame)
      (remove-hook! 'pdf-view-mode-hook #'org-tree-slide-mode))))

(defun dtm-org-tree-slide-no-squiggles-a ()
  "Toggle modes that litter the buffer with squiggly lines.
Use as advice :before `org-tree-slide--setup'."
  (outline-show-all)
  (flycheck-mode -1)
  (jinx-mode -1))

;;* Org-roam
(defvar dtm-org-roam-index nil
  "Old org-roam index file.")

(defun dtm/org-roam-open-index ()
  "Open `dtm-org-roam-index' and activate `org-overview'."
  (interactive)
  (find-file dtm-org-roam-index)
  (while-let ((lvl (org-up-heading-safe))
              ((not (eq 1 lvl)))))
  (org-overview)
  (recenter))

(defvar dtm-org-roam-dir nil
  "Old org-roam-directory for grep.")

(defun dtm/org-roam-find-file ()
  "Find file in `dtm-org-roam-dir'."
  (interactive)
  (find-file (read-file-name "Open: " (concat dtm-org-roam-dir "pages/"))))

(defun dtm/org-roam-grep ()
  "Grep search through `dtm-org-roam-dir'."
  (interactive)
  (+vertico-file-search :in dtm-org-roam-dir))

;;* Pdf-tools
(defun dtm/pdf-view-fit-half-height ()
  "Fit PDF height to 2x window (minus 0.1 to fix scrolling).
Ref: `pdf-view-enlarge'"
  (interactive)
  (pdf-view-fit-height-to-window)
  (let* ((size (pdf-view-image-size))
         (pagesize (pdf-cache-pagesize
                    (pdf-view-current-page)))
         (scale (/ (float (car size))
                   (float (car pagesize)))))
    (setq pdf-view-display-size
          (- (* 2 scale) 0.1))
    (pdf-view-redisplay t)))

(defun dtm-pdf-tools-setup-h ()
  "Customizations for `pdf-view-mode-hook'."
  (anzu-mode -1)
  (ctrlf-local-mode -1))

(defun dtm-pdf-annot-edit-contents-setup-h ()
  "Customizations for `pdf-annot-edit-contents-minor-mode-hook'"
  ;; Inherit `jinx-languages' from pdf buffer
  (when-let ((langs (buffer-local-value 'jinx-languages
                                        (pdf-annot-get-buffer
                                         pdf-annot-edit-contents--annotation))))
    (jinx-languages langs))
  (auto-fill-mode -1)
  (+word-wrap-mode +1)
  (goto-char (point-max))
  (evil-insert-state))

(defun dtm-pdf-isearch-search-fun ()
  "Returns custom PDF search function, which uses
`pdf-isearch-hyphenation-character' for all string searches (not just word).
Ref: `pdf-isearch-search-fun-default'"
  (if (or (eq isearch-regexp-function t) isearch-regexp)
      (pdf-isearch-search-fun-default)
    (lambda (string &optional pages)
      (pdf-info-search-regexp
       (pdf-isearch-word-search-regexp
        string 'lax pdf-isearch-hyphenation-character)
       pages 'invalid-regexp))))


;;* Comint
(defun dtm-comint-write-input-ring-a ()
  "Prompt user to create dir for `comint-input-ring-file-name' if missing.
Intended as :before `comint-write-input-ring' advice"
  (when-let ((dir (and comint-input-ring-file-name
                       (file-name-directory comint-input-ring-file-name))))
    (and (not noninteractive)
         (not (file-exists-p dir))
         (y-or-n-p (format "Comint-history: create '%s'?" dir))
         (make-directory dir 'parents))))

;;* ESS
(defun dtm-ess-insert-string (mystr)
  "Insert string, undo if the same input event is issued twice"
  (let* ((event (event-basic-type last-input-event))
         (char (ignore-errors (format "%c" event))))
    (cond ((when char
             (or (ess-inside-string-or-comment-p)
                 (looking-back "[=|]" (1- (point)))))
           (insert char))
          ((re-search-backward mystr (- (point) (length mystr)) t)
           (if (and char (numberp event))
               (replace-match char t t)
             (replace-match "")))
          (t (insert mystr)))))

(defun dtm/ess-r-insert-assign ()
  "Rewrite of `ess-insert-assign' that respects white space, invoke twice to undo"
  (interactive)
  (dtm-ess-insert-string "<-"))

(defun dtm/ess-r-insert-pipe ()
  "Based on `ess-insert-assign', invoking the command twice reverts the insert"
  (interactive)
  (dtm-ess-insert-string "%>%"))

(defun dtm-ess-startup-dir ()
  "Returns `default-directory' unless in `ess-r-package-mode'."
  (unless ess-r-package-mode default-directory))

(defun dtm-ess-mode-line-compact-process ()
  "Set `mode-line-process' to a compacted version of the `ess-mode' default."
  (setcar mode-line-process "["))

(defun dtm-ess-mode-line-show-busy ()
  "Display spinner if ESS process is busy.
Ref: `ess--tb-start', https://github.com/seagle0128/doom-modeline/issues/410"
  (setq-local ess-busy-strings (cons "%s" (cdr ess-busy-strings))
              mode-line-process '("["
                                  ess--mode-line-process-indicator
                                  ess--local-mode-line-process-indicator
                                  "]: "
                                  (:eval (nth ess--busy-count ess-busy-strings))
                                  " ")))

(defun dtm-inferior-ess-mode-h ()
  "Run `dtm-ess-mode-line-show-busy' and disable string/comment font-lock."
  (dtm-ess-mode-line-show-busy)
  (setcar (cdr font-lock-defaults) t))

(defun dtm-ess-calculate-width-a (orig-fn &rest args)
  "Fix for `ess-calculate-width' that has a lower limit of 10 to prevent errors.
Intended as :around `ess-calculate-width' advice."
  (let (nchars)
    (let ((ess-execute-screen-options-command
           (when ess-execute-screen-options-command "%d")))
      (ignore ess-execute-screen-options-command)
      (setq nchars (string-to-number (apply orig-fn args))))
    (format ess-execute-screen-options-command (max nchars 10))))

(defun dtm/ess-update-width ()
  "Run `ess-execute-screen-options' on `ess-get-current-process-buffer'. "
  (interactive)
  (when-let* ((buf (ess-get-process-buffer))
              (win (get-buffer-window buf)))
    (with-selected-window win
      (ess-execute-screen-options))))

(defun dtm/ess-lookup-documentation ()
  "Wrapper for `ess-display-help-on-object' to improve `+lookup/documentation'.
Bypasses `ess-completing-read', defers further lookup if process is busy."
  (interactive)
  (condition-case err
      (ess-display-help-on-object (ess-helpobjs-at-point--read-obj))
    (user-error
     (message "%s" (error-message-string err))
     'deferred)))

(defun dtm/ess-quit-and-kill-no-save ()
  "Call `ess-quit' and prompt to kill the inferior process buffer and window."
  (interactive)
  (ess-force-buffer-current)
  (let* ((buf (ess-get-current-process-buffer))
         (ask (or (not (ess-process-live-p))
                  (when (y-or-n-p (format "Kill process '%s'?" ess-local-process-name))
                    (ess-quit 'no-save)
                    t)))
         (win (get-buffer-window buf)))
    (when (and ask (y-or-n-p "Delete process buffer & window?"))
      (and win (ignore-errors (delete-window win)))
      (and buf (kill-buffer buf))
      (and (featurep 'ess-plot) (ess-plot-hide)))))

(defun dtm/ess-eval-rfp-and-step-recenter ()
  "Call `ess-eval-region-or-function-or-paragraph-and-step' and recenter."
  (interactive)
  (prog1
      (call-interactively #'ess-eval-region-or-function-or-paragraph-and-step)
    (recenter)))

(defun dtm/ess-eval-object-at-point ()
  "Send the object under the cursor or region to the current ESS process."
  (interactive)
  (let ((str (or (dtm-region-as-string 'deactivate)
                 (when-let* ((bounds (ess-bounds-of-symbol)))
                   (buffer-substring-no-properties (car bounds) (cdr bounds))))))
    (if (not str)
        (when (called-interactively-p 'any)
          (user-error "No object at point!"))
      (ess-send-string (ess-get-current-process) str t)
      str)))

(defvar dtm-ess-debug-previous-position nil
  "Previous value of `ess--dbg-current-debug-position'.")

(defun dtm-ess-debug-track-previous ()
  "Update `dtm-ess-debug-previous-position'.
Intended as :before `ess--dbg-activate-overlays' advice."
  (setq dtm-ess-debug-previous-position
        (copy-marker ess--dbg-current-debug-position)))

(defun dtm/ess-debug-goto-previous ()
  "Goto to `dtm-ess-debug-previous-position' returning the buffer if successful."
  (interactive)
  (when (and (markerp dtm-ess-debug-previous-position)
             (buffer-live-p (marker-buffer dtm-ess-debug-previous-position)))
    (dtm-set-jump-maybe)
    (pop-to-buffer-same-window (marker-buffer dtm-ess-debug-previous-position))
    (goto-char (marker-position dtm-ess-debug-previous-position))
    (back-to-indentation)
    dtm-ess-debug-previous-position))

(defun dtm/ess-print-last-value ()
  "Print .Last.value in `ess-local-process-name'.
If `ess--dbg-is-active-p' eval the object at `dtm-ess-debug-previous-position'."
  (interactive)
  (ess-force-buffer-current)
  (if (ess--dbg-is-active-p)
      (let ((lproc ess-local-process-name)
            (eob-p (eobp)))
        (if (save-excursion
              (and (dtm/ess-debug-goto-previous)
                   (stringp ess-local-process-name)
                   (string= lproc ess-local-process-name)
                   (dtm/ess-eval-object-at-point)))
            (and eob-p (goto-char (point-max))))
        (user-error "ESS-dbg: location of last value is unknown"))
    (ess-send-string (ess-get-current-process) ".Last.value" t)))

(defvar dtm-ess-ls-str-cmd
  "print(utils::ls.str(all.names = FALSE), max.level = 1, list.len = 5, give.attr = FALSE)"
  "R command used by `dtm/ess-print-ls-str'.")

(defun dtm/ess-print-ls-str (&optional modify)
  "Evaluate `dtm-ess-ls-str-cmd', prompt for changes if MODIFY."
  (interactive "P")
  (when modify
    (setq dtm-ess-ls-str-cmd
          (read-string "Modified ls.str() cmd: " dtm-ess-ls-str-cmd)))
  (ess-send-string (ess-get-current-process) dtm-ess-ls-str-cmd t))

(defun dtm-ess-plot-file-p (file)
  "Return non-nil if FILE is an ESS plot."
  (when (fboundp 'ess-plot-file-p)
    (ess-plot-file-p file)))

;; REVIEW unused
(defun dtm-ess-recenter-proc-buffer (&optional name)
  "Recenter the buffer of console process NAME if visible.
Defaults to `ess-local-process-name'."
  (interactive)
  (or name (setq name ess-local-process-name))
  (when-let* ((buf (ess-get-current-process-buffer))
              (win (get-buffer-window buf)))
    (with-selected-window win
      (move-to-window-line (- (1+ scroll-margin)))
      (recenter -1))))

(defun dtm-cape-ess-keep-cache-p (old new)
  "Return non-nil if cache based on OLD remains valid for NEW."
  (or (< (length new) corfu-auto-prefix)
      (and (> (length new) (length old))
           (not (string-suffix-p "$" new)))))

(defun dtm-cape-ess-r-object-completion ()
  "Wrapper for `ess-r-object-completion' with correct caching."
  (cape-wrap-buster #'ess-r-object-completion #'dtm-cape-ess-keep-cache-p))

(defun dtm-corfu-ess-r-setup-capf ()
  "Setup `completion-at-point-functions' for `ess-r-mode'.
Replaces `ess-filename-completion' with `cape-file' and `ess-r-object-completion'
with `dtm-cape-ess-r-object-completion'."
  (thread-last
    completion-at-point-functions
    (remove #'cape-file)
    (cl-substitute #'dtm-cape-ess-r-object-completion
                   #'ess-r-object-completion)
    (cl-substitute #'cape-file
                   #'ess-filename-completion)
    (setq-local completion-at-point-functions)))

(defun dtm-inferior-ess-fontify-region-a (_beg end &rest _)
  "Fix \"Cannot syntax-propertize N..M because of narrowing!\" warnings.
Intened as `inferior-ess-fontify-region' :before advice.
Ref: https://github.com/emacs-ess/ESS/issues/1343"
  (save-restriction
    (widen)
    (syntax-propertize end)))

;;* Python/Elpy
(defun dtm-inferior-python-mode-h ()
  "Restores `comint-postoutput-scroll-to-bottom'."
  (add-hook 'comint-output-filter-functions #'comint-postoutput-scroll-to-bottom))

(defvar dtm-elpy-shell-use-ipython nil
  "Whether `elpy-shell-get-or-create-process' should use Ipython.")

(defun dtm-elpy-shell-get-doom-process-a (&optional sit)
  "Obtain a Python process using `+python/open-repl'.
Intended as override advice for `elpy-shell-get-or-create-process'.
Also prompts to activate a Conda env if executable is found."
  (or (python-shell-get-process)
      (progn
        (dtm/conda-env-guess)
        (let ((buf (save-selected-window
                     (if dtm-elpy-shell-use-ipython (+python/open-ipython-repl)
                       (+python/open-repl)))))
          (and sit (sit-for sit))
          (get-buffer-process buf)))))

(defun dtm-elpy-send-string (str)
  "Send STR to Python shell respecting `elpy-shell-echo-output'. "
  (elpy-shell--with-maybe-echo (python-shell-send-string str)))

(defun dtm/elpy-send-region-and-step ()
  "Send current region to Python shell, step if region is multi-line."
  (interactive)
  (unless (use-region-p)
    (user-error "Region is not active!"))
  (dtm-set-jump-maybe)
  (elpy-shell-send-region-or-buffer-and-step)
  (deactivate-mark)
  (elpy-shell--skip-to-next-code-line)
  (back-to-indentation))

(defun dtm/elpy-send-sexp-and-step ()
  "Send the current sexp or line and step."
  (interactive)
  (require 'elpy-shell)
  (dtm-set-jump-maybe)
  (elpy-shell--nav-beginning-of-statement)
  (let ((start (point)))
    (python-nav-forward-sexp-safe)
    (elpy-shell--flash-and-message-region start (point))
    (dtm-elpy-send-string
     (python-shell-buffer-substring start (point))))
  (if (not (looking-at-p "[[:space:]]*$"))
      (forward-char)
    (forward-line)
    (elpy-shell--skip-to-next-code-line)
    (back-to-indentation)))

(defun dtm/elpy-send-statement-and-step ()
  "Send the current statement and step."
  (interactive)
  (require 'elpy-shell)
  (dtm-set-jump-maybe)
  (elpy-shell-send-statement-and-step))

(defun dtm/elpy-send-dwim-and-step (&optional no-recenter)
  "Send current region, statement, or sexp to Python shell and step.
Call `recenter' unless NO-RECENTER."
  (interactive)
  (dtm-set-jump-maybe)
  (cond ((use-region-p)
         (dtm/elpy-send-region-and-step))
        ((python-info-statement-starts-block-p)
         (dtm/elpy-send-statement-and-step))
        (t (dtm/elpy-send-sexp-and-step)))
  (unless no-recenter (recenter)))

(defun dtm/elpy-send-dwim ()
  "Send current region, statement, or sexp to Python."
  (interactive)
  (save-excursion (dtm/elpy-send-dwim-and-step 'no-recenter)))

(defun dtm/elpy-print-symbol-or-region ()
  "Print the symbol at point or active region in the Python shell."
  (interactive)
  (let* ((reg (or (dtm-region-as-string 'deactivate)
                  (python-info-current-symbol)))
         (cmd (concat "print(" reg ")")))
    (dtm-elpy-send-string cmd)))

;;* Conda
(defun dtm-conda-env-infer-name ()
  "Alternative `conda--infer-env-from-buffer' that ignores `conda--get-config'.
Respects `conda-project-env-path' and `conda-activate-base-by-default'."
  (or (and (bound-and-true-p conda-project-env-path)
           (conda-env-dir-to-name conda-project-env-path))
      (conda--get-name-from-env-yaml
       (conda--find-env-yaml
        (and (buffer-file-name) (f-dirname (buffer-file-name)))))
      (and conda-activate-base-by-default "base")))

(defun dtm/conda-env-guess ()
  "Prompt the user to activate env from `dtm-conda-env-infer-name'.
Alternative `conda-env-activate-for-buffer' that prompts before activation."
  (interactive)
  (require 'conda)
  (when-let* (((ignore-errors (conda--get-executable-path)))
              (name (let ((conda-activate-base-by-default
                           (called-interactively-p 'any)))
                      (dtm-conda-env-infer-name))))
    (and (not (string= name conda-env-current-name))
         (y-or-n-p (format "Activate Conda env: %s?" name))
         (conda-env-activate name))))

(defun dtm-conda-env-guess-maybe ()
  "Run `dtm/conda-env-guess' unless `non-essential' or `dtm-buffer-dir-remote-p'."
  (unless (or non-essential (dtm-buffer-dir-remote-p))
    (dtm/conda-env-guess)))

;;* CTRLF
(defun dtm-ctrlf-translate-lax (input)
  "Translate INPUT like `isearch-lax-whitespace' is non-nil."
  (string-join (mapcar #'regexp-quote (ctrlf-split-fuzzy input))
               search-whitespace-regexp))

(defun dtm-ctrlf-translate-evil (input)
  "Translate INPUT using `evil-transform-vim-style-regexp'."
  (let ((evil-ex-search-vim-style-regexp t))
    (or (evil-ex-pattern-regex (evil-ex-make-pattern input 'ignore t)) "")))

(defun dtm-ctrlf-case-fold-evil-p (input)
  "Return non-nil if case should be ignored according to `evil-ex-regex-case'."
  (eq (evil-ex-regex-case input 'smart) 'insensitive))

(defun dtm-ctrlf-translate-rx (input)
  "Translate INPUT string using `rx'. Wraps INPUT as (seq INPUT)."
  (thread-first
    (concat "(seq " input ")")
    (read-from-string) (car)
    (rx-to-string) (ignore-errors)
    (or "")))

(defun dtm-ctrlf-case-fold-rx-p (input)
  "Return non-nil if case should be ignored in `rx' INPUT."
  (ctrlf-no-uppercase-regexp-p (dtm-ctrlf-translate-rx input)))

(defun dtm-ctrlf-change-search-style-a (style)
  "Set-up additional minibuffer functionality for STYLE.
Intended as `ctrlf-change-search-style' :after advice."
  (when (eq style 'rx)
    (let* ((contents (minibuffer-contents-no-properties))
           (empty-p (string-empty-p contents)))
      (unless empty-p
        (delete-minibuffer-contents)
        (let* ((q "\"")
               (escaped (string-replace q (concat "\\" q) contents)))
          (setq contents (concat q escaped q))))
      (insert (format "(seq %s)" contents))
      (backward-char (if empty-p 1 2)))
    (dolist (hook eval-expression-minibuffer-setup-hook)
      (unless (and (symbolp hook) (string-prefix-p "eldoc-" (symbol-name hook)))
        (funcall hook)))))

(defun dtm-ctrlf-evil-remember-a (str)
  "Improved `evil-search' integration (case-fold, `evil-ex-search-offset', etc.)
Intended as :override `'ctrlf--evil-remember-search-string' advice."
  (when (and (bound-and-true-p evil-mode)
             (eq evil-search-module 'evil-search))
    (with-no-warnings
      (let* ((style-plist (alist-get ctrlf--style ctrlf-style-alist))
             (translated-str (funcall (plist-get style-plist :translator) str))
             (ignore-case (if (eq ctrlf--case-fold-search :auto)
                              ctrlf--case-fold-search-last-guessed
                            ctrlf--case-fold-search)))
        (add-to-history 'evil-ex-search-history translated-str)
        (setq evil-ex-search-pattern (list translated-str ignore-case t)
              evil-ex-search-start-point ctrlf--starting-point
              evil-ex-search-offset nil
              ;; evil-ex-search-direction (if ctrlf--backward-p 'backward 'forward)
              evil-ex-last-was-search t)
        (when evil-ex-search-persistent-highlight
          (evil-ex-search-activate-highlight evil-ex-search-pattern)))))
  str)

(defun dtm-ctrlf--evil-set-jump-a ()
  "Reduce number of stored Evil jumps and set `evil-ex-search-direction'.
Only stores the location before search started (no intermediate/final matches).
Also doesn't store the location if search was canceled.
Intended as `ctrlf--evil-set-jump' :override advice. "
  (unless ctrlf--active-p
    (cond ((eq this-command 'exit-minibuffer)
           (when (fboundp 'evil-set-jump)
             (with-selected-window (or (minibuffer-selected-window) (selected-window))
               (save-excursion
                 (goto-char ctrlf--starting-point)
                 (evil-set-jump)))))
          ((string-match-p "\\<forward\\>" (symbol-name this-command))
           (setq evil-ex-search-direction 'forward))
          ((string-match-p "\\<backward\\>" (symbol-name this-command))
           (setq evil-ex-search-direction 'backward)))))

(defun dtm/ctrlf-evil-substitute ()
  "Run `evil-ex' substitute with the current/last CTRLF search query.
Ref: `ctrlf-occur'."
  (interactive)
  (let* ((input (if ctrlf--active-p
                    (minibuffer-contents-no-properties)
                  (or (car ctrlf-search-history)
                      (user-error "No previous search"))))
         (translator (plist-get (alist-get ctrlf--style ctrlf-style-alist)
                                :translator))
         (regexp (funcall translator input)))
    (save-excursion
      (with-current-buffer (window-buffer (minibuffer-selected-window))
        (evil-ex (concat (if (region-active-p) "'<,'>" "%") "s/" regexp "/"))))))

(defun dtm/ctrlf-yank-word-or-char ()
  "CTRLF version of `isearch-yank-word-or-char' (C-w).
Ref: https://github.com/radian-software/ctrlf/issues/65"
  (interactive)
  (let (yank)
    (with-current-buffer (window-buffer (minibuffer-selected-window))
      (setq yank (buffer-substring-no-properties
                  (goto-char (or (cdr-safe ctrlf--match-bounds)
                                 ctrlf--current-starting-point))
                  (progn (forward-word) (point)))))
    (goto-char (field-end (point-max)))
    (insert yank)))

(defun dtm/ctrlf-toggle-word ()
  "Toggle CTRLF style to `word' or back to `literal'."
  (interactive)
  (setq ctrlf--style (if (eq ctrlf--style 'word) ctrlf-default-search-style 'word)))

(defun dtm-ctrlf-backward (style &optional preserve initial-contents position fallback)
  "Wrapper for `ctrlf-backward' with same args as `ctrlf-forward'."
  (require 'ctrlf)
  (letf! ((defadvice ctrlf--start (:filter-args (&rest _))
            (list initial-contents position)))
    (ctrlf-backward style preserve fallback)))

(defun dtm/ctrlf-evil-search-word-forward ()
  "Ctrlf equivalent of `evil-ex-search-word-forward'."
  (interactive)
  (require 'ctrlf)
  (let* ((type (if evil-symbol-word-search 'symbol 'word))
         (string (or (evil-find-thing 'forward type)
                     (user-error "No word under point"))))
    (ctrlf-forward type nil string (1+ (point)))))

(defun dtm/ctrlf-evil-search-word-backward ()
  "Ctrlf equivalent of `evil-ex-search-word-backward'."
  (interactive)
  (let* ((type (if evil-symbol-word-search 'symbol 'word))
         (string (or (evil-find-thing nil type)
                     (user-error "No word under point"))))
    (dtm-ctrlf-backward type nil string)))

(evil-define-motion dtm/ctrlf-evil-search-visual-forward (beg end)
  "Search for the visual selection forwards."
  :jump t
  :repeat nil
  (interactive "<r>")
  (require 'ctrlf)
  (when (evil-visual-state-p)
    (evil-exit-visual-state)
    (ctrlf-forward 'literal nil (buffer-substring-no-properties beg end) (1+ (point)))))

(evil-define-motion dtm/ctrlf-evil-search-visual-backward (beg end)
  "Search for the visual selection forwards."
  :jump t
  :repeat nil
  (interactive "<r>")
  (when (evil-visual-state-p)
    (evil-exit-visual-state)
    (dtm-ctrlf-backward 'literal nil (buffer-substring-no-properties beg end))))

;;* Tempel
(defun dtm/tempel-open-template-file ()
  "Open the last file in `tempel-path' in the other window."
  (interactive)
  (require 'tempel)
  (let ((enable-local-variables :all))
    (find-file-other-window (last tempel-path))
    (goto-char (point-min))))

(defun dtm/tempel-add-template ()
  "Open the last file in `tempel-path' & insert a heading for current major-mode."
  (interactive)
  (let ((mode (symbol-name major-mode)))
    (dtm/tempel-open-template-file)
    (goto-char (point-max))
    (backward-char)
    (while (doom-point-in-comment-p)
      (forward-line -1))
    (end-of-line)
    (insert (concat "\n" mode "\n\n()\n"))
    (backward-char 2)
    (recenter)
    (evil-insert-state)))

(defvar +file-templates-inhibit nil
  "If non-nil, inhibit file template expansion.
Copied from the `file-templates' doom module.")

(defun dtm-tempel-autoinsert-template ()
  "Get the autoinsert/empty file template for current-buffer."
  (require 'tempel)
  (alist-get '__ (tempel--templates)))

(defun dtm-tempel-autoinsert-check-h ()
  "Expand the autoinsert/emtpy file template into the current buffer.
The buffer must be non-read-only, empty, and there must
be an entry for __ in `tempel-path' for the current mode."
  (and (not +file-templates-inhibit)
       buffer-file-name
       (not buffer-read-only)
       (bobp) (eobp)
       (not (member (substring (buffer-name) 0 1) '("*" " ")))
       (not (buffer-modified-p))
       (null (buffer-base-buffer))
       (when-let ((template (dtm-tempel-autoinsert-template)))
         (tempel-insert template))))

(defun dtm-tempel-double-quote (elt)
  "Insert a single double quote using the \"d\" as template ELT.
For use in `tempel-user-elements'."
  (when (eq elt 'd) "\""))

(defun dtm-tempel-whitespace (elt)
  "Insert a space using \"_\" or N spaces using \"(_ N)\" as template ELT.
For use in `tempel-user-elements'."
  (when-let ((n (cond ((eq elt '_) 1)
                      ((eq (car-safe elt) '_) (cadr elt)))))
    (make-string n 32)))

(defun dtm-tempel-include (elt)
  "Insert template with NAME using \"(i NAME)\" as template ELT.
Ref: https://github.com/minad/tempel"
  (when (eq (car-safe elt) 'i)
    (if-let (template (alist-get (cadr elt) (tempel--templates)))
        (cons 'l template)
      (message "Template %s not found" (cadr elt))
      nil)))

;;* Pixel-scroll-precision-mode
(defun dtm-scroll-process-friendly-h (&rest _)
  "Disable re-centering and scroll margin, desirable in process buffers."
  (setq-local scroll-conservatively 101
              scroll-margin 0))

(defun dtm-pixel-scroll-precision-mode-h ()
  "Set `make-cursor-line-fully-visible' default value to t.
Use with `pixel-scroll-precision-mode-hook'."
  (setq-default make-cursor-line-fully-visible t))

(defun dtm-pixel-scroll-event-window (event)
  "Return window associated with EVENT. Falls back to `selected-window'."
  (if (not event)
      (selected-window)
    (let ((window (mwheel-event-window event)))
      (if (framep window)
          (frame-selected-window window)
        window))))

(defvar dtm-pixel-scroll-window nil
  "Last/active window targeted by `pixel-scroll-precision' events.")

(defun dtm-pixel-scroll-store-screen-pos (&optional event)
  "Store current relative (X-CHAR . Y-PIXEL) position as `window-parameter'.
Required for `dtm-pixel-scroll-preserve-screen-pos' to function.
Intended as `pixel-scroll-precision' :before advice."
  (setq this-command 'pixel-scroll-precision)
  (let ((win (dtm-pixel-scroll-event-window event)))
    (unless (if (eq win dtm-pixel-scroll-window)
                (eq last-command 'pixel-scroll-precision)
              (setq dtm-pixel-scroll-window win)
              nil)
      (with-selected-window win
        (let* ((pos (pos-visible-in-window-p nil nil 'partially))
               (pnt (point))
               (xpos (- (car pos) (line-number-display-width 'pixelwise)))
               ;; Apply top `scroll-margin' to prevent off-screen cursor lag
               (ypos (if (< pnt (progn
                                  (move-to-window-line (max 1 scroll-margin))
                                  (point)))
                         (cadr (pos-visible-in-window-p nil nil 'partially))
                       (cadr pos))))
          (goto-char pnt)
          (set-window-parameter nil 'interpolated-scroll-screen-pos
                                (cons (/ xpos (frame-char-width)) ypos)))))))

(defun dtm-pixel-scroll-preserve-screen-pos (window)
  "Restore XY position of `point' to `dtm-pixel-scroll-store-screen-pos'.
This mimics `scroll-preserve-screen-position' == always.
Intended as `pixel-scroll-precision-scroll-up'/down :after advice."
  (when-let* ((target (window-parameter nil 'interpolated-scroll-screen-pos))
              (current (cadr (pos-visible-in-window-p nil nil 'partially))))
    (let ((cursor-in-non-selected-windows t) ; Reduces lag
          (direction (cons (car target) (if (< (cdr target) current) -1 1)))
          (height-diff (abs (- (cdr target) current)))
          (line-height (pixel-line-height (point))))
      (while (and (<= line-height height-diff)
                  (not (zerop (vertical-motion direction))))
        (setq height-diff (- height-diff line-height)
              line-height (pixel-line-height (point)))))))

(defvar dtm-precision-scroll-time-factor 5
  "Factor multiplying scrolling duration when scrolling a full frame.
Higher values give slower scrolling.")

(defun dtm-precision-scroll-window-fraction (fraction)
  "Smooth scroll window by FRACTION of total height."
  (dtm-pixel-scroll-store-screen-pos)
  (let* ((delta (* fraction (window-text-height nil 'pixelwise)))
         (pixel-scroll-precision-interpolation-total-time
          (* pixel-scroll-precision-interpolation-total-time
             (max 1 (* dtm-precision-scroll-time-factor
                       (/ (abs delta) (frame-pixel-height)))))))
    (ignore pixel-scroll-precision-interpolation-total-time)
    (pixel-scroll-precision-interpolate delta nil 1)))

(defun dtm-precision-scroll-up ()
  "Smooth scroll up half a window."
  (interactive)
  (dtm-precision-scroll-window-fraction 0.49))
(put 'dtm-precision-scroll-up 'scroll-command t)

(defun dtm-precision-scroll-down ()
  "Smooth scroll up down a window."
  (interactive)
  (dtm-precision-scroll-window-fraction -0.49))
(put 'dtm-precision-scroll-down 'scroll-command t)

(defun dtm-precision-scroll-page-up ()
  "Smooth scroll up a full window."
  (interactive)
  (dtm-precision-scroll-window-fraction 0.99))
(put 'dtm-precision-scroll-page-up 'scroll-command t)

(defun dtm-precision-scroll-page-down ()
  "Smooth scroll down a full window."
  (interactive)
  (dtm-precision-scroll-window-fraction -0.99))
(put 'dtm-precision-scroll-page-down 'scroll-command t)

;;* Evil
(defun dtm-evil-yank-string (str &optional register)
  "Yank STR to REGISTER like `evil-yank'."
  (with-temp-buffer
    (insert (if (stringp str) str (prin1-to-string str)))
    (let ((evil-was-yanked-without-register
           (and evil-was-yanked-without-register (not register))))
      (evil-yank-characters (point-min) (point-max) register)))
  str)

(evil-define-command dtm/evil-yank-from-kill-ring (&optional register)
  "Prompt for an entry in `kill-ring' to `evil-yank' to REGISTER.
Prefix with C-u to prompt for register."
  :suppress-operator t
  (interactive "<x>")
  (require 'consult)
  (cl-letf (((symbol-function 'consult--insertion-preview) #'ignore))
    (let ((str (consult--read-from-kill-ring))
          (reg (or register
                   (when current-prefix-arg
                     (read-char "Yank to register: ")))))
      (dtm-evil-yank-string str reg)
      (message "Yanked selection to register '%s'" (char-to-string (or reg ?0))))))

(defun dtm/evil-ex-search-set-offset (&optional offset)
  "Set `evil-ex-search-offset' independent of `evil-ex-start-search'.
OFFSET is number of lines after match (negative for before).
Prefix with s/b or e to offset characters from start or end."
  (interactive
   (list (read-string "Search offset ([seb]?<num>): ")))
  (goto-char evil-ex-search-start-point)
  (evil-ex-search-find-next-pattern evil-ex-search-pattern)
  (when (evil-ex-search-goto-offset offset)
    (setq evil-ex-search-offset offset)))

(evil-define-motion dtm-evil-forward-word-begin (count)
  "Replacement for `evil-forward-word-begin' that skips word -> symbol boundaries."
  :type exclusive
  (unless count (setq count 1))
  (if (evil-operator-state-p)
      (evil-forward-word-begin count)
    (let ((direction (if (> count 0) 1 -1))
          (count (abs count))
          (table (copy-syntax-table))
          (regex (rx (or word-start
                         (seq bol eol)
                         (seq symbol-start nonl (not (syntax word)))
                         (seq (or symbol-end (syntax whitespace))
                              (group (not (syntax whitespace))))))))
      ;; Treat ASCII punctuation as part of a symbol
      (dotimes (char 128)
        (when (eq ?. (char-syntax char))
          (modify-syntax-entry char "_" table)))
      (modify-syntax-entry ?\n " " table)
      (modify-syntax-entry ?\r " " table)
      (with-syntax-table table
        (while (> count 0)
          ;; Move search boundary past current match
          (when (or (eq direction 1) (and (bolp) (eolp)))
            (forward-char direction))
          (if (re-search-forward regex nil 'noerror direction)
              ;; Ignore invisible text
              (unless (invisible-p (goto-char (or (match-beginning 1)
                                                  (match-beginning 0))))
                (setq count (1- count)))
            (goto-char (if (eq direction 1) (point-max) (point-min)))
            (setq count -1)))))))

(evil-define-motion dtm-evil-backward-word-begin (count)
  "Replacement for `evil-backward-word-begin' that skips word -> symbol boundaries."
  :type exclusive
  (unless count (setq count 1))
  (dtm-evil-forward-word-begin (- count)))

;;* Evil-collection
(defun dtm-evil-collection-inhibit-insert-state-a (map-sym)
  "Ignore `evil-enter-replace-state' (R) in MAP-SYM.
Intended as :after `evil-collection-inhibit-insert-state' advice."
  (evil-collection-define-key 'normal map-sym
    [remap evil-enter-replace-state] #'ignore))

;;* Evil-anzu
(defun dtm-evil-anzu-search-next-a (orig-fn &optional pattern &rest args)
  "Set `case-fold-search' according to PATTERN and apply ORIG-FN with ARGS.
Intended as :around `evil-anzu-search-next' advice."
  (let ((case-fold-search (evil-ex-pattern-ignore-case
                           (or pattern evil-ex-search-pattern))))
    (apply orig-fn pattern args)))

;;* Calc
(defun dtm-calc-read-date ()
  "Use `org-read-date' to read a date form and push it onto the Calc stack.
Ref: https://mbork.pl/2025-09-15_Entering_dates_in_Emacs_Calc"
  (interactive)
  (let ((org-read-date-prefer-future nil))
    (ignore org-read-date-prefer-future)
    (calc-eval (format "<%s>" (org-read-date)) 'push)))

;;* Topsy
(defvar-local dtm-topsy--header-pos nil
  "The position of `window-start' for which `dtm-topsy--header' is valid.")
(defvar-local dtm-topsy--header nil
  "Debounced output of `topsy-fn'. Updated by `dtm-topsy--update'.")
(defvar-local dtm-topsy--timer nil
  "Timer responsible for updating `dtm-topsy--header'")

(defun dtm-topsy-fn-debounce ()
  "Debounce `topsy-fn' for better performance. For use in `header-line-format'.
Only updates if `window-start' changed.
Updates run on a 0.15s delay and also refresh `header-line-indent-width'."
  (unless (or (eq dtm-topsy--header-pos (window-start))
              (and (timerp dtm-topsy--timer)
                   (not (timer--triggered dtm-topsy--timer))))
    (setq dtm-topsy--timer
          (run-with-timer 0.15 nil #'dtm-topsy--update (current-buffer))))
  dtm-topsy--header)

(defun dtm-topsy--update (buf)
  "Timer function used by `dtm-topsy-fn-debounce' to update `dtm-topsy--header'."
  (when-let ((win (and (buffer-live-p buf)
                       (get-buffer-window buf))))
    (with-selected-window win
      (setq dtm-topsy--header (funcall topsy-fn)
            dtm-topsy--header-pos (window-start))
      (dtm-topsy-header-line-update))))

(defun dtm-topsy-header-line-update (&rest _)
  "Update `header-line-indent-width' and redisplay the header line."
  (when topsy-mode
    (or (bound-and-true-p header-line-indent-mode)
        (setq-local header-line-indent-width
                    (truncate (line-number-display-width 'columns))))
    ;; NOTE this will eval `header-line-format', be aware of infinite loops
    (force-mode-line-update)))

(defun dtm-topsy-fallback-fn ()
  "Return first line of `thing-at-point' \\='defun.
Will return nil when beyond end of defun, contrary to `beginning-of-defun'."
  (when (> (window-start) 1)
    (save-excursion
      (goto-char (window-start))
      (when-let ((start (car (bounds-of-thing-at-point 'defun))))
        (when (< start (point))
          (goto-char start)
          (font-lock-ensure (point) (pos-eol))
          (buffer-substring (point) (pos-eol)))))))

;;* Magit
(defun dtm/magit-set-local-user (&optional name email)
  "Set user.name and user.email for the current git project."
  (interactive
   (list (read-string "Git user: " (magit-get "user.name"))
         (read-string "Git email: " (magit-get "user.email"))))
  (when (length> name 0)
    (magit-set name "user.name"))
  (when (length> email 0)
    (magit-set email "user.email"))
  (when (eq major-mode 'magit-status-mode)
    (magit-refresh)))

(defun dtm/magit-set-local-user-default ()
  "Run `dtm/magit-set-local-user' with default values."
  (interactive)
  (let ((name "DennieTeMolder")
        (email "51680200+DennieTeMolder@users.noreply.github.com"))
    (when (y-or-n-p (format "Change git user to '%s <%s>'" name email))
      (dtm/magit-set-local-user name email))))

(defvar dtm-magit-nonessential-funcions
  '(magit-insert-status-headers
    magit-insert-untracked-files
    magit-insert-unpushed-to-pushremote
    magit-insert-unpushed-to-upstream-or-recent
    magit-insert-unpulled-from-pushremote
    magit-insert-unpulled-from-upstream)
  "List of (expensive) non-essential Magit functions.")

(defvar dtm-magit-status-sections-original nil
  "Original value of `magit-status-sections-hook'.")

(defun dtm/magit-status-toggle-sections ()
  "Toggle activation of `dtm-magit-nonessential-funcions' in `magit-status'."
  (interactive)
  (if dtm-magit-status-sections-original
      (setq magit-status-sections-hook dtm-magit-status-sections-original
            dtm-magit-status-sections-original nil)
    (setq dtm-magit-status-sections-original
          (copy-sequence magit-status-sections-hook))
    (dolist (fn dtm-magit-nonessential-funcions)
      (remove-hook 'magit-status-sections-hook fn)))
  (if (eq major-mode 'magit-status-mode)
      (if dtm-magit-status-sections-original
          (message "Magit: showing fewer sections on next refresh")
        (magit-refresh))
    (message "Magit: showing %s sections"
             (if dtm-magit-status-sections-original "fewer" "all"))))

;;* Eldoc
(defun dtm-eldoc-help-at-point ()
  "Doom compatible version of `eldoc-print-current-symbol-info'.
Intended for `+lookup-documentation-functions'."
  (interactive)
  (when eldoc--doc-buffer (kill-buffer eldoc--doc-buffer))
  (let ((eldoc-display-functions
         (list (lambda (docs _interactive)
                 (eldoc--format-doc-buffer docs)))))
    (eldoc--invoke-strategy nil))
  (when (and (buffer-live-p eldoc--doc-buffer)
             (> (buffer-size eldoc--doc-buffer) 0))
    (or (with-current-buffer eldoc--doc-buffer
          (when (save-excursion (goto-char (point-min)) (end-of-line) (eobp))
            (funcall eldoc-message-function (buffer-string))
            'deferred))
        (select-window (eldoc-doc-buffer t)))))

;;* Lsp/Eglot
(defvar dtm-lsp-ignored-modes '()
  "List of symbols for which the LSP is never started automatically.")

(defun dtm-lsp-run-p ()
  "Return t if `major-mode' is not in `dtm-lsp-ignored-modes'.`
Useful as `lsp!'/`eglot-current-server' :before-while advice."
  (not (member major-mode dtm-lsp-ignored-modes)))

(defun dtm/eglot-start ()
  (interactive)
  (call-interactively #'eglot)
  (message "Finished loading Eglot"))

(defun dtm-eglot-managed-mode-h ()
  "Remove hook functions superseded by Eglot.
Intended for `eglot-managed-mode-hook'."
  (when (eglot-managed-p)
    (remove-hook 'completion-at-point-functions #'python-completion-at-point 'local)))

(defvar-local dtm-eglot-eldoc-original-functions nil
  "Value of `eldoc-documentation-functions' before `eglot--managed-mode'.
Used by `dtm-eglot--managed-mode-a'.")

(defun dtm-eglot--managed-mode-a (orig-fn &rest args)
  "Clear all non-Eglot funs from `eldoc-documentation-functions'.
Resets `dtm-eglot-eldoc-original-functions' when Eglot is disabled.
Also inhibits activation of `eglot-inlay-hints-mode'.
Intended as `eglot--managed-mode' :around advice."
  (let (ret-val)
    (setq-local eldoc-documentation-functions
                (let ((old eldoc-documentation-functions)
                      eldoc-documentation-functions)
                  (setq ret-val (apply orig-fn args))
                  (if eglot--managed-mode
                      (progn
                        (setq-local dtm-eglot-eldoc-original-functions old)
                        eldoc-documentation-functions)
                    dtm-eglot-eldoc-original-functions)))
    ret-val))

(defun dtm-eglot--maybe-activate-editing-mode-a (orig-fn &rest args)
  "Inhibit activation of `eglot-inlay-hints-mode'.
Intended as `eglot--maybe-activate-editing-mode' :around advice."
  (cl-letf (((symbol-function 'eglot-inlay-hints-mode) #'ignore))
    (setq ret-val (apply orig-fn args))))

;;* Nerd-icons
(defun dtm-nerd-icons-icon-for-dir-a (dir &rest args)
  "Efficiently get the formatted icon for DIR.
ARGS should be a plist containing `:height',`:v-adjust' or `:face'properties.

Ignores `nerd-icons-dir-icon-alist' and doesn't traverse any additional dirs.
Intended as `nerd-icons-icon-for-dir' :override advice."
  (unless dir (setq dir (or default-directory "/")))
  (unless (file-name-absolute-p dir) (setq dir (expand-file-name dir)))
  (cond
   ((file-remote-p dir)
    (apply #'nerd-icons-codicon "nf-cod-remote" args))
   ((file-symlink-p (directory-file-name dir))
    (apply #'nerd-icons-codicon "nf-cod-file_symlink_directory" nil))
   (t (apply #'nerd-icons-sucicon "nf-custom-folder_oct" args))))

;;* Outline-indent
(defun dtm-indent-move (count pred)
  "Move forward until PRED returns non-nil COUNT times.
PRED is a function with a single argument: the initial `current-indentation'.
Negative COUNT moves backward. If PRED returns 'stop, abort immediately.
Returns remaining count or -1 when aborted."
  (let ((direction (if (natnump count) 1 -1))
        (count (abs count))
        (lvl (current-indentation))
        (lvl-start (current-indentation))
        (column (current-column)))
    (dtm-skip-comments-blank-lines direction)
    (while (and (> count 0)
                (line-move direction))
      (when-let* ((pred-val (funcall pred lvl)))
        (if (eq pred-val 'stop)
            (setq count -1)
          (setq count (1- count)
                lvl (current-indentation)))))
    (if (eq lvl-start (current-indentation))
        (move-to-column column)
      (back-to-indentation))
    count))

(evil-define-motion dtm/indent-move-forward-same-level (count)
  "Move forward COUNT lines with the same indentation level."
  :type exclusive
  (dtm-set-jump-maybe)
  (let (lvl-changed)
    (dtm-indent-move
     (or count 1)
     (lambda (lvl)
       (let ((ci (current-indentation)))
         ;; Wait for indentation to change before triggering
         (unless lvl-changed
           (when (or (dtm-line-empty-p)
                     (not (eq ci lvl)))
             (setq lvl-changed t)))
         ;; Return t when return to same lvl, stop when less indented
         (and lvl-changed (dtm-code-line-p)
              (or (eq ci lvl)
                  (when (< ci lvl) 'stop))))))))

(evil-define-motion dtm/indent-move-backward-same-level (count)
  "Move back COUNT lines with the same indentation level."
  :type exclusive
  (dtm-set-jump-maybe)
  (dtm/indent-move-forward-same-level (if count (- count) -1)))

(evil-define-motion dtm/indent-move-down (count)
  "Move down COUNT indentation levels."
  :type exclusive
  (dtm-set-jump-maybe)
  (dtm-indent-move
   (or count 1)
   (lambda (lvl)
     (when (dtm-code-line-p)
       (let ((ci (current-indentation)))
         (or (> ci lvl)
             (when (< ci lvl)
               (line-move -1)
               (dtm-skip-comments-blank-lines -1)
               'stop)))))))

(evil-define-motion dtm/indent-move-up (count)
  "Move up COUNT indentation levels."
  :type exclusive
  (setq count (- (or count 1)))
  (dtm-set-jump-maybe)
  (dtm-indent-move
   count
   (lambda (lvl)
     (if (> lvl 0)
         (and (dtm-code-line-p)
              (< (current-indentation) lvl))
       (dtm-skip-comments-blank-lines count)
       'stop))))

(evil-define-motion dtm/indent-move-block-end (direction)
  "Move to the last line of the current indentation block."
  :type line
  (setq direction (if (natnump (or direction 1)) 1 -1))
  (dtm-set-jump-maybe)
  (dtm-indent-move
   direction
   (lambda (lvl)
     (when (and (dtm-code-line-p)
                (< (current-indentation) lvl))
       (line-move (- direction))
       (dtm-skip-comments-blank-lines (- direction))
       'stop))))

(evil-define-motion dtm/indent-move-block-start ()
  "Move to the first line of the current indentation block."
  :type line
  (dtm-set-jump-maybe)
  (dtm/indent-move-block-end -1))

;;* Move-splitter
(defun dtm-move-right-splitter (amount)
  "Move the right splitter right by AMOUNT."
  (require 'windmove)
  (adjust-window-trailing-edge
   (let ((windmove-wrap-around))
     (or (when (windmove-find-other-window 'right)
           (selected-window))
         (windmove-find-other-window 'left)
         (selected-window)))
   amount 'horizontal))

(defun dtm-move-bottom-splitter (amount)
  "Move the bottom splitter down by AMOUNT."
  (require 'windmove)
  (adjust-window-trailing-edge
   (let ((windmove-wrap-around))
     (or (unless (window-minibuffer-p (windmove-find-other-window 'down))
           (selected-window))
         (windmove-find-other-window 'up)
         (selected-window)))
   amount))

(defun dtm/move-splitter-right (arg)
  "Move right window splitter right"
  (interactive "p")
  (dtm-move-right-splitter arg))

(defun dtm/move-splitter-left (arg)
  "Move right window splitter left."
  (interactive "p")
  (dtm-move-right-splitter (- arg)))

(defun dtm/move-splitter-down (arg)
  "Move bottom window splitter down."
  (interactive "p")
  (dtm-move-bottom-splitter arg))

(defun dtm/move-splitter-up (arg)
  "Move bottom window splitter up"
  (interactive "p")
  (dtm-move-bottom-splitter (- arg)))

;;* Commands
(defun dtm/load-session (file)
  "Stripped down `doom/load-session' with a proper default value.
Also checks if FILE exists."
  (interactive
   (let ((session-file (doom-session-file)))
     (list (read-file-name "Session to restore: "
                           (file-name-directory session-file)
                           session-file
                           t))))
  (doom-load-session file)
  (message "Session restored. Welcome back."))

(defun dtm/toggle-trash-delete ()
  "Toggle between trashing and deleting files"
  (interactive)
  (if (setq delete-by-moving-to-trash
            (not delete-by-moving-to-trash))
      (message "Moving deleted files to trash")
    (message "Deleting files PERMANTLY")))

(defun dtm/delete-this-file ()
  (interactive)
  (let ((delete-by-moving-to-trash (if current-prefix-arg
                                       (not delete-by-moving-to-trash)
                                     delete-by-moving-to-trash))
        current-prefix-arg)
    (call-interactively #'doom/delete-this-file)))

;; REVIEW: this functionality was merged into `advice-remove' in Emacs 30
(defun dtm/advice-remove (symbol advice)
  "Remove ADVICE from SYMBOL, with interactive support.
Ref: https://emacs.stackexchange.com/a/33344"
  (interactive
   (let* ((sym (intern (completing-read "Function: " obarray #'dtm-advice-list t)))
          (advice (let ((advice-names
                         (mapcar (lambda (ad) (cons (prin1-to-string ad) ad))
                                 (dtm-advice-list sym))))
                    (cdr (assoc (completing-read "Remove advice: " advice-names nil t)
                                advice-names)))))
     (list sym advice)))
  (advice-remove symbol advice))

(defun dtm/ediff-this-file ()
  "Ediff file associated with current buffer to file selected in prompt."
  (interactive)
  (when (and (buffer-modified-p)
             (y-or-n-p "Save current buffer?"))
    (save-buffer))
  (let ((current (buffer-file-name (current-buffer))))
    (unless current
      (user-error "No file associated with current buffer!"))
    (ediff current (read-file-name "Diff current file with:" nil nil t))))

(defun dtm/toggle-line-numbers ()
  "Toggle `display-line-numbers' on or off. With C-u toggle visual lines.
Relative lines are more performant, but fail with folded/wrapped lines"
  (interactive)
  (let ((type (if current-prefix-arg
                  (if (eq 'visual display-line-numbers) t 'visual)
                (not display-line-numbers))))
    (when (xor type display-line-numbers-mode)
      (display-line-numbers-mode 'toggle))
    (setq display-line-numbers type)))

(defun dtm/word-wrap-mode-no-fill ()
  "Enable `+word-wrap-mode' without wrapping at `fill-column'."
  (interactive)
  (setq-local +word-wrap-fill-style nil)
  (+word-wrap-mode 1))

(defun dtm/list-loaded-files ()
  "List loaded elisp files (`load-history'). C-u retains load order."
  (interactive)
  (with-current-buffer (get-buffer-create "*loaded-files*")
    (erase-buffer)
    (pop-to-buffer (current-buffer))
    (let ((files (seq-filter #'stringp (mapcar #'car load-history))))
      (insert (format "%s elisp files loaded:\n" (length files)))
      (unless current-prefix-arg
        (setq files (sort files #'string-lessp)))
      (dolist (file files) (insert "\n" file)))
    (goto-char (point-min))))

(defun dtm/diagnostics-describe ()
  "Describe the syntax checker/linter that provides current diagnostics."
  (interactive)
  (cond ((bound-and-true-p lsp-mode)
         (lsp-describe-session))
        ((bound-and-true-p flycheck-mode)
         (flycheck-verify-setup))
        ((bound-and-true-p flymake-mode)
         ;; Flymake doesn't seem to have a dedicated equivalent function
         (message "Flymake running: %s; disabled: %s"
                  (flymake-running-backends) (flymake-disabled-backends)))
        (t
         (user-error "No diagnostics backend detected. See `+default/diagnostics'."))))

(defun dtm/yank-default-directory (&optional root)
  "Copy the current buffer's `default-directory' to the kill ring."
  (interactive)
  (if (null default-directory)
      (user-error "Couldn't copy default directory in current buffer")
    (let ((path (abbreviate-file-name default-directory)))
      (kill-new path)
      (message "Copied path: %s" path))))

(defvar dtm-search-other-dir nil
  "Last searched directory used by `dtm/search-other-dir'.")

(defun dtm/search-other-dir ()
  "Search `dtm-search-other-dir' using `+default/search-cwd'.
Use `dtm/search-other-dir-select' to change directories and search."
  (interactive)
  (if dtm-search-other-dir
      (let ((default-directory dtm-search-other-dir))
        (+default/search-cwd))
    (dtm/search-other-dir-select)))

(defun dtm/search-other-dir-select (&optional arg)
  "Prompt for a directory and search, if ARG use `dtm-search-other-dir'.
Like `+default/search-other-cwd' but plays nicely with 'vertico-repeat'."
  (interactive "P")
  (unless (and arg dtm-search-other-dir)
    (setq dtm-search-other-dir (read-directory-name "Search directory: ")))
  (let ((this-command #'dtm/search-other-dir))
    (call-interactively #'dtm/search-other-dir)))
