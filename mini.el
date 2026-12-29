;;; mini.el --- Minimal emacs configuration without external packages. -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(blink-cursor-mode -1)
(global-font-lock-mode 1)
(show-paren-mode 1)

(electric-pair-mode 1)
(electric-indent-mode t)
(delete-selection-mode 1)
(global-so-long-mode 1)
(global-auto-revert-mode 1)
(repeat-mode 1)
(winner-mode 1)
(editorconfig-mode 1)

(setopt treesit-enabled-modes t
        xref-search-program 'ripgrep
        global-auto-revert-non-file-buffers t
        compilation-scroll-output 'first-error
        require-final-newline t
        sentence-end-double-space nil
        bidi-paragraph-direction 'left-to-right
        bidi-inhibit-bpa t
        read-process-output-max (* 1024 1024))

(setq mouse-wheel-progressive-speed nil)

(setq exec-path (append
                 (mapcar #'expand-file-name
                         '("~/go/bin"
                           "/opt/local/bin"
                           "/usr/local/bin"
                           "~/.cargo/bin"
                           "~/.local/bin"
                           "~/.dotnet/tools"
                           "/opt/homebrew/bin"))
                 exec-path))
(setenv "PATH" (string-join exec-path ":"))

(require 'icomplete)
(fido-mode -1)
(icomplete-mode 1)
(global-completion-preview-mode 1)

(setq-default icomplete-delay-completions-threshold 0)
(setq-default icomplete-max-delay-chars 0)
(setq-default icomplete-compute-delay 0)
(setq-default icomplete-with-completion-tables t)
(setq-default icomplete-in-buffer t)
(setq-default icomplete--in-region-buffer t)
(setq-default completion-styles '(basic partial-completion emacs22 initials flex))
(setq-default completion-category-overrides '((file (styles basic substring))))
(setq-default read-file-name-completion-ignore-case t)
(setq-default read-buffer-completion-ignore-case t)
(setq-default completion-ignore-case t)
(setq-default icomplete-hide-common-prefix nil)
(setq-default icomplete-show-matches-on-no-input t)
(setq-default resize-mini-windows 'grow-only)
(setq-default icomplete-prospects-height 10)
(icomplete-vertical-mode +1)

(define-key icomplete-minibuffer-map (kbd "<down>")  #'icomplete-forward-completions)
(define-key icomplete-minibuffer-map (kbd "C-n")  #'icomplete-forward-completions)
(define-key icomplete-minibuffer-map (kbd "<up>")  #'icomplete-backward-completions)
(define-key icomplete-minibuffer-map (kbd "C-p")  #'icomplete-backward-completions)
(define-key icomplete-minibuffer-map (kbd "<backspace>")  #'icomplete-fido-backward-updir)
(define-key icomplete-minibuffer-map (kbd "C-j")  #'icomplete-force-complete)
(define-key icomplete-minibuffer-map (kbd "C-M-j") #'exit-minibuffer)
(define-key icomplete-minibuffer-map (kbd "<RET>")  #'icomplete-force-complete-and-exit)

(defun my-directory-tidy ()
  "Tidy shadowed file name, see `rfn-eshadow-overlay'."
  (when (and (eq this-command #'self-insert-command)
             (bound-and-true-p rfn-eshadow-overlay)
             (overlay-buffer rfn-eshadow-overlay)
             (= (point) (point-max))
             (or (>= (- (point) (overlay-end rfn-eshadow-overlay)) 2)
                 (eq ?/ (char-before (- (point) 2)))))
    (delete-region (overlay-start rfn-eshadow-overlay) (overlay-end rfn-eshadow-overlay))))

(add-hook 'rfn-eshadow-update-overlay-hook #'my-directory-tidy)

(defun my-icomplete-yank-kill-ring ()
  "Insert the selected `kill-ring' item directly at point."
  (interactive)
  (let ((icomplete-separator
         (concat "\n" (propertize "..................." 'face 'shadow) "\n ")))
    (insert
     (completing-read "paste from kill ring: " kill-ring nil t))))

(global-set-key (kbd "M-y") 'my-icomplete-yank-kill-ring)

(global-set-key (kbd "C-;") #'hippie-expand)
(global-set-key (kbd "M-i") #'imenu)
(global-set-key (kbd "C-c f f") #'toggle-frame-fullscreen)
(global-set-key (kbd "C-x t") #'window-layout-transpose)
(fset 'yes-or-no-p 'y-or-n-p)

(defun my-narrow-dwim ()
  "Toggle narrowing."
  (interactive)
  (cond ((region-active-p)
         (call-interactively #'narrow-to-region)
         (deactivate-mark t))
        ((buffer-narrowed-p)
         (widen))
        (t
         (call-interactively #'narrow-to-defun))))

(global-set-key (kbd "C-x n n") #'my-narrow-dwim)

(add-hook 'prog-mode-hook #'flymake-mode)
(add-hook 'emacs-lisp-mode-hook #'flymake-mode)
(setq flymake-mode-line-format '(" " flymake-mode-line-counters))
(global-set-key (kbd "C-x `") #'flymake-goto-next-error)
(global-set-key (kbd "C-c r") #'flymake-show-diagnostics-buffer)

(global-set-key (kbd "M-p") #'other-window)
(global-set-key (kbd "M-J") #'scroll-up-line)
(global-set-key (kbd "M-K") #'scroll-down-line)

(defvar my-light-theme 'modus-operandi)
(defvar my-dark-theme 'misterioso)

(defun my-set-themes ()
  "Function for setting themes after init."
  (interactive)
  (mapc #'disable-theme custom-enabled-themes)
  (let ((dark-p
         (if (eq system-type 'darwin)
             (eq (frame-parameter nil 'ns-appearance) 'dark)
           (ignore-errors
             (string-suffix-p "-dark"
                              (string-replace "'" "" (car
                                                      (process-lines
                                                       "gsettings" "get"
                                                       "org.gnome.desktop.interface"
                                                       "gtk-theme"))))))))
    (load-theme (if dark-p my-dark-theme my-light-theme) t)))

(defun my-mac-apply-theme (appearance)
  "Load theme, taking current system APPEARANCE into consideration."
  (mapc #'disable-theme custom-enabled-themes)
  (pcase appearance
    ('light (load-theme my-light-theme t))
    ('dark (load-theme my-dark-theme t))))

(when (eq system-type 'darwin)
  (add-hook 'ns-system-appearance-change-functions #'my-mac-apply-theme))

(defun my-toggle-themes ()
  "Toggle light and dark themes."
  (interactive)
  (let ((cur-theme (if (equal (car custom-enabled-themes)
                              my-light-theme)
                       'light
                     'dark)))
    (mapc #'disable-theme custom-enabled-themes)
    (if (equal cur-theme 'light)
        (load-theme my-dark-theme t)
      (load-theme my-light-theme t))))

(defun my-set-font ()
  "Set font."
  (interactive)
  (set-frame-font (font-spec :size 15.0 :family "PT Mono") nil t))

(my-set-font)

(defun my-set-font--frame (_frame)
  "Reload font after make frame."
  (my-set-font))

(add-to-list 'after-make-frame-functions #'my-set-font--frame)

(global-set-key (kbd "<f6>") #'my-toggle-themes)


;; from helm-make
(defun my--make-target-list (makefile)
  "Return the target list for MAKEFILE by parsing it."
  (let ((go-p (eq major-mode 'go-ts-mode))
        targets)
    (with-temp-buffer
      (insert-file-contents makefile)
      (goto-char (point-min))
      (while (re-search-forward "^\\([^: \n]+\\) *:\\(?: \\|$\\)" nil t)
        (let ((str (match-string 1)))
          (unless (string-match "^\\." str)
            (push str targets)))))
    (when go-p
      (push "go build" targets))
    (nreverse targets)))


(defun my-make (arg)
  "Make current project with targets selection.
Use project root as default directory if universal ARG is not set.
Select it interactively otherwise."
  (interactive "p")
  (let* ((project (project-current))
         (default-directory (if (= arg 4)
                                (read-directory-name "select directory ")
                              (if project (project-root project)
                                default-directory)))
         (makefile (expand-file-name "Makefile" default-directory)))
    (if (file-exists-p makefile)
        (let* ((targets (my--make-target-list makefile))
               (target (completing-read "make " targets)))
          (compile (if (string= target "go build")
                       "go build ./..."
                     (format "make %s" target))))
      (compile (if (and (buffer-file-name)
                        (string= (file-name-nondirectory (buffer-file-name))
                                 "snippet.go"))
                   "go run snippet.go"
                 "go build ./...")))))

(defun my-isearch-next (arg)
  "Isearch symbol at point or next isearch history item.

When the search string is empty, yank the symbol at point into it.
Otherwise, move to the next history element ARG times."
  (interactive "p")
  (if (string= isearch-string "")
      (isearch-yank-string (format "%s" (or (symbol-at-point) "")))
    (next-history-element arg)))

(define-key isearch-mode-map (kbd "M-n") #'my-isearch-next)
(setq search-whitespace-regexp ".*"
      isearch-lax-whitespace t
      isearch-regexp-lax-whitespace nil)

(with-eval-after-load 'org-src
  (add-to-list 'org-src-lang-modes '("go" . go-ts)))

(use-package go-ts-mode
  :defer t
  :defines (go-ts-mode-map)
  :functions (my-make
	      flymake-start
	      my-go-mode-hook
	      my-go-test-project)
  :config
  (setenv "GOPATH"
          (concat
           (getenv "HOME")
           "/go"))
  (when (eq system-type 'darwin)
    (setenv "GOROOT"
            (string-trim
             (shell-command-to-string "/opt/homebrew/bin/go env GOROOT"))))
  (defun my-go-test-project (&optional arg)
    "Run all Go unit tests in the current project.
With prefix ARG, prompt for the test command."
    (interactive "P")
    (let ((default-directory (if-let* ((proj (project-current)))
				 (project-root proj)
			       default-directory))
	  (cmd "go test -v ./..."))
      (compile (if arg (read-shell-command "Go test command: " cmd) cmd))))
  (defun my-go-mode-hook ()
    "Setup for go."
    (eglot-ensure)
    (flymake-start t))
  (keymap-set go-ts-mode-map "C-c C-c" #'my-make)
  (keymap-set go-ts-mode-map "C-c C-t a" #'my-go-test-project)
  (add-hook 'go-ts-mode-hook #'my-go-mode-hook))

(dolist (hook '(rust-ts-mode-hook
                python-mode-hook
                python-ts-mode-hook
                c-mode-hook
                c-ts-mode-hook
                c++-mode-hook
                c++-ts-mode-hook
                csharp-mode-hook
                csharp-ts-mode-hook))
  (add-hook hook #'eglot-ensure))

(progn ; ocaml
  (defvar my-opam-env--initialized nil)

  (defun my-opam-env (&optional force)
    "Set opam environment once per session (or when FORCE is non-nil)."
    (interactive "P")
    (when (and (executable-find "opam")
               (or force (not my-opam-env--initialized)))
      (dolist (var (car (read-from-string
                         (shell-command-to-string "opam config env --sexp"))))
        (setenv (car var) (cadr var)))
      (dolist (p (mapcar #'expand-file-name
                         (string-split (getenv "PATH") ":")))
        (add-to-list 'exec-path p nil #'string=))
      (setq my-opam-env--initialized t)))

  (defun my-ocaml-indent-region (start end)
    "Indent OCaml region from START to END using `ocp-indent'."
    (interactive "r")
    (if (executable-find "ocp-indent")
        (let* ((end-pos (if (and (> end start) (eq (char-before end) ?\n))
                            (1- end)
                          end))
               (start-line (line-number-at-pos start))
               (end-line (line-number-at-pos end-pos))
               (out (with-output-to-string
                      (unless (zerop (call-process-region
                                      (point-min) (point-max)
                                      "ocp-indent" nil standard-output nil
                                      "--numeric"
                                      "--lines" (format "%d-%d" start-line end-line)))
                        (error "Command ocp-indent failed"))))
               (indents (mapcar #'string-to-number (split-string out nil t)))
               (in-indent (save-excursion (skip-chars-backward " \t") (bolp))))
          (save-excursion
            (goto-char start)
            (dolist (col indents)
              (indent-line-to col)
              (forward-line 1)))
          (when in-indent (back-to-indentation)))
      (indent-relative)))

  (defun my-ocaml-indent-line ()
    "Indent current OCaml line using `ocp-indent'."
    (interactive)
    (my-ocaml-indent-region (point) (point)))

  (defvar my-ocaml--keywords
    '("and" "as" "assert" "begin" "class" "constraint" "do" "done" "downto"
      "else" "end" "exception" "external" "for" "fun" "function" "functor"
      "if" "in" "include" "inherit" "initializer" "lazy" "let" "match"
      "method" "module" "mutable" "new" "nonrec" "object" "of" "open" "or"
      "private" "rec" "sig" "struct" "then" "to" "try" "type" "val"
      "virtual" "when" "while" "with"))

  (defun my-ocaml--font-lock-settings (lang)
    (treesit-font-lock-rules
     :language lang
     :feature 'comment
     '((comment) @font-lock-comment-face)

     :language lang
     :feature 'string
     '([(string) (character)] @font-lock-string-face)

     :language lang
     :feature 'keyword
     `([,@my-ocaml--keywords] @font-lock-keyword-face)

     :language lang
     :feature 'constant
     '([(number) (boolean)] @font-lock-constant-face
       (constructor_name) @font-lock-constant-face)

     :language lang
     :feature 'type
     '([(type_constructor) (type_variable) (module_name) (module_type_name)]
       @font-lock-type-face)

     :language lang
     :feature 'definition
     (if (eq lang 'ocaml)
         '((let_binding pattern: (value_name) @font-lock-function-name-face))
       '((value_specification (value_name) @font-lock-function-name-face)))))

  (defvar my-ocaml-ts-mode--syntax-table
    (let ((table (make-syntax-table)))
      (modify-syntax-entry ?\( "()1n" table)
      (modify-syntax-entry ?\) ")(4n" table)
      (modify-syntax-entry ?* ". 23n" table)
      (modify-syntax-entry ?' "_" table)
      (modify-syntax-entry ?_ "_" table)
      table))

  (defun my-ocaml--defun-name (node)
    (let ((target (pcase (treesit-node-type node)
                    ("let_binding" (treesit-node-child-by-field-name node "pattern"))
                    ("value_specification" (treesit-search-subtree node "value_name" nil nil 1))
                    ("type_binding" (treesit-node-child-by-field-name node "name"))
                    ("module_binding" (treesit-search-subtree node "module_name" nil nil 1)))))
      (when target (treesit-node-text target t))))

  (defun my-ocaml--setup-ts (lang)
    (my-opam-env)
    (setq-local comment-start "(* "
                comment-end " *)"
                comment-start-skip "(\\*+[ \t]*"
                indent-tabs-mode nil
                indent-line-function #'my-ocaml-indent-line
                indent-region-function #'my-ocaml-indent-region
                compile-command "dune build"
                compilation-read-command nil)
    (when (treesit-ready-p lang t)
      (treesit-parser-create lang)
      (setq-local treesit-defun-name-function #'my-ocaml--defun-name
                  treesit-font-lock-settings (my-ocaml--font-lock-settings lang)
                  treesit-font-lock-feature-list
                  '((comment string)
                    (keyword type)
                    (constant definition))
                  treesit-simple-imenu-settings
                  (if (eq lang 'ocaml)
                      '(("Value" "\\`let_binding\\'" nil nil)
                        ("Type" "\\`type_binding\\'" nil nil)
                        ("Module" "\\`module_binding\\'" nil nil))
                    '(("Value" "\\`value_specification\\'" nil nil)
                      ("Type" "\\`type_binding\\'" nil nil)
                      ("Module" "\\`module_binding\\'" nil nil))))
      (treesit-major-mode-setup))
    (keymap-local-set "C-c C-c" #'compile)
    (eglot-ensure))

  (define-derived-mode ocaml-ts-mode prog-mode "OCaml"
    "Minimal tree-sitter major mode for OCaml."
    :syntax-table my-ocaml-ts-mode--syntax-table
    (my-ocaml--setup-ts 'ocaml))

  (define-derived-mode ocaml-interface-ts-mode prog-mode "OCaml-Intf"
    "Minimal tree-sitter major mode for OCaml interface files."
    :syntax-table my-ocaml-ts-mode--syntax-table
    (my-ocaml--setup-ts 'ocaml-interface))

  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '((ocaml-interface-ts-mode :language-id "ocaml.interface") "ocamllsp")))

  (add-to-list 'auto-mode-alist '("\\.ml\\'" . ocaml-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.mli\\'" . ocaml-interface-ts-mode))
  (with-eval-after-load 'org-src
    (add-to-list 'org-src-lang-modes '("ocaml" . ocaml-ts))))

(defun my-go-playground ()
  "Create go snippet for play around."
  (interactive)
  (let* ((dir (expand-file-name
	       (concat "at-" (format-time-string "%Y-%m-%d-%H%M%S")) "~/go/src/playground/"))
	 (file (expand-file-name "snippet.go" dir)))
    (make-directory dir t)
    (let ((default-directory dir))
      (call-process "go" nil nil nil "mod" "init" (file-name-nondirectory dir)))
    (copy-file (expand-file-name "~/.emacs.d/snippet.go") file t)
    (find-file file)
    (local-set-key (kbd "C-<return>") (lambda () (interactive)
					(compile "go run snippet.go")))))

(defun my-go-playground-rm ()
  "Remove current go snippet."
  (interactive)
  (let ((filename (concat
		   (file-name-base (or (buffer-file-name) "")) "."
		   (file-name-extension (or (buffer-file-name) "")))))
    (when (and
	   (not (string= default-directory
			 (expand-file-name user-emacs-directory)))
	   (string= filename
		    "snippet.go"))
      (delete-directory default-directory t nil)
      (kill-buffer))))

(setq tab-always-indent 'complete)
(setq completion-auto-help 'visible)
(setq completion-auto-select 'second-tab)
(setq completions-format 'one-column)
(setq completions-header-format nil)
(setq completions-max-height 20)
(define-key minibuffer-mode-map (kbd "C-n") 'minibuffer-next-completion)
(define-key minibuffer-mode-map (kbd "C-p") 'minibuffer-previous-completion)
(define-key completion-in-region-mode-map (kbd "C-n") 'minibuffer-next-completion)
(define-key completion-in-region-mode-map (kbd "C-p") 'minibuffer-previous-completion)

(defun my-minibuffer-choose-completion (&optional no-exit no-quit)
  "Choose the completion at point in the minibuffer.

Interactively, a prefix argument (NO-EXIT) means do not exit
from the minibuffer after choosing the completion.  If NO-QUIT
is non-nil, do not quit the minibuffer session.

This binds `completion-use-base-affixes' to nil while
selecting the completion, so that base affixes are not applied
when completing."
  (interactive "P")
  (with-minibuffer-completions-window
    (let ((completion-use-base-affixes nil))
      (choose-completion nil no-exit no-quit))))

(define-key completion-in-region-mode-map (kbd "M-RET") 'my-minibuffer-choose-completion)
(define-key completion-in-region-mode-map (kbd "C-<return>") 'my-minibuffer-choose-completion)
(define-key completion-in-region-mode-map (kbd "RET") 'my-minibuffer-choose-completion)

(use-package grep
  :defer t
  :bind* (("C-c C-s" . my-lgrep))
  :functions (grep-apply-setting grep-read-regexp grep-read-files)
  :preface
  (defun my-lgrep ()
    "Recursive grep in current project."
    (interactive)
    (require 'grep)
    (let* ((regexp (grep-read-regexp))
           (files (grep-read-files regexp))
           (dir (read-directory-name "In directory: "
                                     (if (project-current)
                                         (project-root (project-current))
                                       default-directory)))
           (confirm (equal current-prefix-arg '(4))))
      (lgrep regexp files dir confirm)))
  :config
  (grep-apply-setting 'grep-template "rg --no-heading -H -S -g '<F>' -e <R> <D>"))

(when (boundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode +1))

(setq-default mode-line-format
	      (list
	       "["
	       ;; was this buffer modified since the last save?
	       '(:eval (when (buffer-modified-p)
			 (propertize "*"
				     'face 'font-lock-warning-face
				     'help-echo "Buffer has been modified")))

	       ;; is this buffer read-only?
	       '(:eval (when buffer-read-only
			 (propertize "RO"
				     'face 'font-lock-type-face
				     'help-echo "Buffer is read-only")))
	       "] "

	       ;; the buffer name; the file name as a tool tip
	       '(:eval (propertize "%b " 'face 'font-lock-keyword-face
				   'help-echo (buffer-file-name)))

	       ;; line and column
	       (propertize "%02l" 'face 'font-lock-constant-face) ":"
	       (propertize "%02c" 'face 'font-lock-constant-face)

	       "    "
	       '(:eval (when (stringp vc-mode)
			 vc-mode))
	       "    "
	       mode-line-modes
	       '("" mode-line-process)

	       ;; flymake errors
	       '(:eval (when (bound-and-true-p flymake--state)
			 flymake-mode-line-format))

	       ;; relative position, size of file
	       "    ["
	       (propertize "%p" 'face 'font-lock-constant-face) ;; % above top
	       "/"
	       (propertize "%I" 'face 'font-lock-constant-face) ;; size
	       "] "))

(defvar my-hidden-minor-modes
  '(which-key-mode
    eldoc-mode
    flymake-mode
    auto-revert-mode
    global-auto-revert-mode
    auto-fill-function
    editorconfig-mode)
  "Minor modes whose mode-line lighters should be hidden.")

(defun my-hide-minor-modes (&rest _)
  "Hide lighters for `my-hidden-minor-modes' in `minor-mode-alist'."
  (dolist (mode my-hidden-minor-modes)
    (when-let* ((entry (assq mode minor-mode-alist)))
      (setcdr entry '("")))))

(add-hook 'after-load-functions #'my-hide-minor-modes)
(my-hide-minor-modes)

(defun my-update-vc-mode ()
  "Update variable `vc-mode' for modeline."
  (when (stringp vc-mode)
    (let ((noback (replace-regexp-in-string
                   (format "^ %s"
                           (vc-backend buffer-file-name))
                   " " vc-mode)))
      (setq vc-mode (propertize vc-mode 'face
                                (cond
                                 ((string-match "^ -" noback)
                                  'font-lock-keyword-face)
                                 ((string-match "^ [:@]" noback)
                                  'font-lock-warning-face)
                                 ((string-match "^ [!\\?]" noback)
                                  'font-lock-warning-face)))))))

(add-hook 'after-revert-hook 'my-update-vc-mode)
(add-hook 'after-find-file 'my-update-vc-mode)

(setq-default eglot-workspace-configuration '((:gopls :usePlaceholders t :staticcheck t :completeUnimported t)))
(setq-default eglot-confirm-server-initiated-edits nil)
(eval-after-load 'eglot
  (lambda nil
    (defun my-eglot-organize-imports ()
      (interactive)
      (ignore-errors
	(when (equal 1 (length (eglot-code-actions nil nil "source.organizeImports" nil)))
	  (eglot-code-actions (point) nil "source.organizeImports" t))))
    (defun my-eglot-setup ()
      (interactive)
      (add-hook 'before-save-hook 'my-eglot-organize-imports nil t)
      (add-hook 'before-save-hook 'eglot-format-buffer nil t))
    (add-hook 'eglot-managed-mode-hook 'my-eglot-setup)
    (define-key eglot-mode-map (kbd "C-x l h h") 'eldoc)
    (define-key eglot-mode-map (kbd "C-x l w q") 'eglot-shutdown)
    (define-key eglot-mode-map (kbd "C-x l w r") 'eglot-reconnect)
    (define-key eglot-mode-map (kbd "C-x l r r") 'eglot-rename)
    (define-key eglot-mode-map (kbd "C-x l r o") 'eglot-code-action-organize-imports)
    (define-key eglot-mode-map (kbd "C-x l a a") 'eglot-code-actions)
    (define-key eglot-mode-map (kbd "C-x l g i") 'eglot-find-implementation)))

(setq-default project-vc-extra-root-markers
	      '("TAGS" "GTAGS"                                          ; tags
		"configure.ac" "configure.in"                           ; autoconf
		"cscope.out"                                            ; cscope
		"SConstruct"                                            ; scons
		"meson.build"                                           ; meson
		"default.nix" "flake.nix"                               ; nix
		"WORKSPACE"                                             ; bazel
		"debian/control"                                        ; debian
		"Makefile" "GNUMakefile" "CMakeLists.txt"               ; Make & CMake
		"composer.json"                                         ; PHP
		"rebar.config" "mix.exs"                                ; Erlang & Elixir
		"Gruntfile.js" "gulpfile.js" "package.json" "angular.json"
					; JavaScript
		"manage.py" "requirements.txt" "setup.py" "tox.ini" "Pipfile" "poetry.lock"
					; Python
		"pom.xml" "build.gradle" "gradlew" "application.yml"    ; Java & friends
		"build.sbt" "build.sc"                                  ; Scala
		"project.clj" "build.boot" "deps.edn" ".bloop"          ; Clojure
		"Gemfile"                                               ; Ruby
		"shard.yml"                                             ; Crystal
		"Cask" "Eldev" "Keg" "Eask"                             ; Emacs
		"DESCRIPTION"                                           ; R
		"bower.json" "psc-package.json" "spago.dhall"           ; PureScript
		"stack.yaml"                                            ; Haskell
		"Cargo.toml"                                            ; Rust
		"info.rkt"                                              ; Racket
		"pubspec.yaml"                                          ; Dart
		"dune-project"                                          ; OCaml
		"go.mod"                                                ; Go
		"*.cproj"                                               ; c#
		"*.fsproj"                                              ; f#
		".project"
		))

(use-package savehist
  :init
  (setq savehist-file "~/.emacs.d/savehist"
        history-length 1000
        history-delete-duplicates t
        savehist-save-minibuffer-history t)
  (savehist-mode 1))

(use-package saveplace
  :preface
  (setq save-place-file "~/.emacs.d/saveplace"
	save-place-forget-unreadable-files t)
  :config
  (save-place-mode 1))

(use-package recentf
  :preface
  (recentf-mode 1)
  (setq recentf-max-menu-items 300)
  (setq recentf-max-saved-items 300))

(bind-key* (kbd "C-o") 'other-window)
(bind-key* (kbd "C-x C-p") 'recentf)

(setq make-backup-files nil
      text-mode-hook 'turn-on-auto-fill)

(use-package open-file-as-root
  :preface
  (defun open-this-file-as-root ()
    "Edit current file as root, using `tramp' and `sudo'.
If the current buffer is not visiting a file, prompt for a file name."
    (interactive)
    (let* ((filename (or buffer-file-name
                         (read-file-name "Find file (as root): ")))
           (tramp-path (concat "/sudo:root@localhost:" filename)))
      (if buffer-file-name
          (find-alternate-file tramp-path)
        (find-file tramp-path))))

  :bind (("C-c C-r" . open-this-file-as-root)))

(progn ; my-screenshots
  (defun my-screenshot-svg ()
    "Save a screenshot of the current frame as an SVG image.
Saves to a temp file."
    (interactive)
    (require 'dired)
    (let* ((filename (make-temp-file "Emacs" nil ".svg"))
	   (data (x-export-frames nil 'svg)))
      (with-temp-file filename
        (insert data))
      (dired-rename-file filename (expand-file-name (file-name-nondirectory filename)
						    (expand-file-name "~/Pictures")) 1)))
  (defun my-screenshot-png ()
    "Save a screenshot of the current frame as an PNG image.
Saves to a temp file."
    (interactive)
    (require 'dired)
    (let* ((filename (make-temp-file "Emacs" nil ".png"))
	   (data (x-export-frames nil 'png)))
      (with-temp-file filename
        (insert data))
      (dired-rename-file filename
			 (expand-file-name (file-name-nondirectory filename)
					   (expand-file-name "~/Pictures"))
			 1))))

(defun my-load-builtin-theme ()
    "Load theme."
    (interactive)
    (let ((theme (intern
		  (completing-read "Load custom theme: "
				   (cl-delete-if
				    (lambda (theme)
				      (file-in-directory-p
				       (locate-file
					(concat theme "-theme.el")
					(custom-theme--load-path)
					'("" "c"))
				       (getenv "HOME")))
				    (mapcar #'symbol-name
					    (custom-available-themes)))))))
      (mapc #'disable-theme custom-enabled-themes)
      (load-theme theme t nil)))

(setq ring-bell-function 'ignore)

(setopt fill-column 80)
(global-visual-wrap-prefix-mode +1)
(kill-ring-deindent-mode +1)

(setopt x-hyper-keysym 'meta
	mac-option-modifier 'none
	mac-command-modifier 'meta
	mac-command-key-is-meta 't
	mac-option-key-is-meta nil)

(use-package which-key
  :commands which-key-mode
  :demand t
  :preface
  (setq which-key-show-transient-maps 't)
  :config
  (which-key-mode t))

(my-set-themes)
;;; mini.el ends here
