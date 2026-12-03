;; Added by Package.el.  This must come before configurations of  -*- lexical-binding: t; -*-
;; installed packages.  Don't delete this line.  If you don't want it,
;; just comment it out by adding a semicolon to the start of the line.
;; You may delete these explanatory comments.
(require 'package)
(setq package-archives
      '(("GNU ELPA"     . "https://elpa.gnu.org/packages/")
        ("NONGNU ELPA"  . "https://elpa.nongnu.org/nongnu/")
        ("MELPA"        . "https://melpa.org/packages/"))
      package-archive-priorities
      '(("MELPA" . 10)
        ("GNU ELPA" . 5)
        ("NONGNU ELPA" . 0)))

(setenv "PATH" (concat (getenv "PATH") ":/usr/local/bin:~/.local/bin"))
(setq exec-path (append exec-path '("/usr/local/bin" "~/.local/bin")))

(setq read-process-output-max (* 1024 1024)) ;; 1mb
(setq gc-cons-threshold 100000000)
(prefer-coding-system 'utf-8)
(setq locale-coding-system 'utf-8)
(setq mode-require-final-newline nil)
(fset 'yes-or-no-p 'y-or-n-p)
;; The beeping can be annoying--turn it off
(setq visible-bell t ring-bell-function #'ignore)

(require 'autorevert)
(setq global-auto-revert-non-file-buffers t) ;; Also auto refresh Dired, but be quiet about it
(setq auto-revert-verbose nil)
;; Auto refresh buffers when edits occur outside emacs
(global-auto-revert-mode 1)

(setq delete-by-moving-to-trash t) ;; Move files to trash when deleting
(setq inhibit-compacting-font-caches t) ;; Don’t compact font caches during GC.

(setq mouse-wheel-progressive-speed nil)
(setq scroll-step 1) ;; keyboard scroll lines at a time
(setq fast-but-imprecise-scrolling t)
(setq auto-window-vscroll nil)
(setq scroll-margin 3)
(setq mouse-wheel-scroll-amount '(3 ((shift) . 1) ((meta) . nil) ((control) . text-scale)))

(add-to-list 'default-frame-alist '(fullscreen . maximized))
(setq text-scale-mode-step '1.05)
(setq column-number-mode t)
(setq column-number-indicator-zero-based nil)
(setq line-number-mode t)
(setq-default truncate-lines t)

(tool-bar-mode -1)

(require 'hi-lock)
(setq hi-lock-auto-select-face t)

(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)
(setq-default c-basic-offset 4)
(setq-default standard-indent 4)

(setq auto-save-default nil)
(desktop-save-mode 1)
(column-number-mode t)
(menu-bar-mode -1)
(setq isearch-lazy-count t)
(setq create-lockfiles nil)
(winner-mode 1)

(require 'recentf)
(setq recentf-max-menu-items 25)
(setq recentf-max-saved-items 50)
(recentf-mode 1)

(save-place-mode 1)
(global-subword-mode 1)
(global-hl-line-mode 1)
(setq-default bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)
(setq backup-directory-alist
      `((".*" . ,(concat user-emacs-directory "backups"))))
(setq make-backup-files nil)

(windmove-default-keybindings 'meta)
(define-key isearch-mode-map (kbd "C-v") 'isearch-yank-kill)

(xterm-mouse-mode 1)

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(column-number-mode t)
 '(custom-safe-themes
   '("35d6a724654bf374bacd64aad295abcd03cd2911da7bf08c633c56bb5d1f8715"
     "0407bc59241a431e71d639f8fe8049f2490428a4c073b657edf5f5f915ae2aa0"
     "a68ec832444ed19b83703c829e60222c9cfad7186b7aea5fd794b79be54146e6"
     "adbcf269aaae0e40c9d30c244f8a7dc64d4ae719a2ff9e6c46931212cb3d4ee0"
     "07a42a3d2a5fa5cfaad0178e35b1c4e15f7bbfb6416395893dd75cac9a351750"
     "b11edd2e0f97a0a7d5e66a9b82091b44431401ac394478beb44389cf54e6db28"
     "4c92d278dc295b63daf817d668523d442058d6c90728958dc92b6bc976fffd96"
     "deb645f30fd25191b6e8d0f397cc1dd172a352f22094747be2ff527394cc9f57"
     "4a834ff02dc95816f0de7b1aaaef3ecbe10be7da58296a23385c5d147559fd61"
     "f1c8202c772d1de83eda4765fe21429a528a4fb350a28394d3705fe9678ed1f9"
     "6bdc4e5f585bb4a500ea38f563ecf126570b9ab3be0598bdf607034bb07a8875"
     "6fc9e40b4375d9d8d0d9521505849ab4d04220ed470db0b78b700230da0a86c1"
     "76ddb2e196c6ba8f380c23d169cf2c8f561fd2013ad54b987c516d3cabc00216"
     "833ddce3314a4e28411edf3c6efde468f6f2616fc31e17a62587d6a9255f4633"
     "36d4b9573ed57b3c53261cb517eef2353058b7cf95b957f691f5ad066933ae84"
     "830877f4aab227556548dc0a28bf395d0abe0e3a0ab95455731c9ea5ab5fe4e1"
     "53b6ea82cb4aa7547d3667b5a007638ff4a2bf877883e440ff3acd82e7bbdabc"
     "7fea145741b3ca719ae45e6533ad1f49b2a43bf199d9afaee5b6135fd9e6f9b8"
     "95b0bc7b8687101335ebbf770828b641f2befdcf6d3c192243a251ce72ab1692"
     "37768a79b479684b0756dec7c0fc7652082910c37d8863c35b702db3f16000f8"
     "fe1c13d75398b1c8fd7fdd1241a55c286b86c3e4ce513c4292d01383de152cb7"
     default))
 '(delete-selection-mode 1)
 '(package-selected-packages
   '(ansible bash-completion coffee-mode color-theme-sanityinc-tomorrow
             company coterm d-mode deadgrep delight desktop+
             dockerfile-mode dtrt-indent eglot eslint-fix
             expand-region find-file-in-project flimenu flymake
             flymake-eslint helm hl-todo markdown-mode php-mode
             project pug-mode rainbow-mode smartparens so-long
             symbols-outline undo-tree verb w3m web-mode xclip xref
             yasnippet yasnippet-snippets ztree))
 '(safe-local-variable-values '((ansible) (eval ansible))))

;; Auto install packages
(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))
(package-install-selected-packages)

(load-theme 'sanityinc-tomorrow-bright t)

(cua-mode 1)

(setq completion-styles '(basic substring partial-completion))

(setq completions-sort 'historical)
(setq completion-auto-select t)
(setq completions-format 'one-column)
(setq completions-max-height 20)
(setq completions-header-format nil)
(setq completion-ignore-case t)
(setq read-file-name-completion-ignore-case t)
(setq read-buffer-completion-ignore-case t)

(require 'helm)
(setq helm-move-to-line-cycle-in-source t)
(setq helm-grep-file-path-style 'relative)
(setq helm-display-header-line nil)
(setq helm-autoresize-min-height 5)
(setq helm-autoresize-max-height 25)

(helm-autoresize-mode 1)
(helm-mode 1)

(require 'company)
(add-hook 'after-init-hook 'global-company-mode)
(setq company-idle-delay 0)
(setq company-minimum-prefix-length 2)
(setq company-require-match nil)
(setq company-selection-wrap-around t)
(setq company-format-margin-function nil)

(require 'company-dabbrev)
(setq company-dabbrev-downcase nil)

(coterm-mode)

(require 'bash-completion)
(setq bash-completion-nospace t)
(bash-completion-setup)

(require 'paren)
(show-paren-mode t)

(electric-indent-mode t)

(add-hook 'prog-mode-hook (lambda ()
                            (display-line-numbers-mode)
                            (hs-minor-mode)
                            (flymake-mode t)
                            (setq show-trailing-whitespace t)
                            (require 'smartparens-config)
                            (smartparens-mode)
                            ))

(add-hook 'conf-mode-hook (lambda ()
                            (display-line-numbers-mode)
                            (setq show-trailing-whitespace t)
                            ))

(global-so-long-mode 1)

(semantic-mode -1) ;; Causes problem with imenu in php mode

(require 'imenu)
(setq imenu-max-item-length 1000)
(setq imenu-auto-rescan t)
(setq imenu-auto-rescan-maxout 1000000)

(require 'flimenu)
(flimenu-global-mode)

(require 'dabbrev)
(setq dabbrev-case-fold-search nil)
(setq dabbrev-upcase-means-case-search t)

(yas-global-mode)

(require 'flymake)
(setq flymake-start-on-flymake-mode t)
(flyspell-mode 0)

(add-hook 'emacs-lisp-mode-hook #'flymake-mode)

(require 'flymake-eslint)
(setq flymake-eslint-executable-name "eslint_d")
(setq flymake-eslint-prefer-json-diagnostics t)

(require 'eglot)
(setq eglot-stay-out-of '(flymake company))
(add-to-list 'eglot-server-programs '(js-ts-mode . ("typescript-language-server" "--stdio")))
(add-to-list 'eglot-server-programs '(typescript-ts-mode . ("typescript-language-server" "--stdio")))
(add-to-list 'eglot-server-programs '(php-mode . ("phpactor" "language-server")))
(add-to-list 'eglot-server-programs '(yaml-ts-mode . ("yaml-language-server" "--stdio")))
(add-to-list 'eglot-server-programs '(css-ts-mode . ("vscode-css-language-server" "--stdio")))
(add-to-list 'eglot-server-programs '(json-ts-mode . ("vscode-json-language-server" "--stdio")))
(add-to-list 'eglot-server-programs '(d-mode . ("serve-d")))

(with-eval-after-load 'js
  (define-key js-mode-map (kbd "M-.") nil)
  )

(require 'eslint-fix)
(setq eslint-fix-executable "eslint_d")

(require 'yaml-ts-mode)
(add-to-list 'auto-mode-alist '("\\.y?ml\\..*\\'" . yaml-ts-mode))
(add-hook 'yaml-ts-mode-hook (lambda ()
                            (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend)
                            (eglot-ensure)
                            ))

(add-to-list 'auto-mode-alist '("\\.env\\'" . conf-mode))
;; also supporting additional file extensions such as `.env.test'
(add-to-list 'auto-mode-alist '("\\.env\\..*\\'" . conf-mode))

(add-to-list 'auto-mode-alist '("\\.markdown\\'" . markdown-mode))
(add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-mode))

(add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))

(add-to-list 'auto-mode-alist '("\\.js\\'" . js-ts-mode))
(add-to-list 'auto-mode-alist '("\\.jsx\\'" . js-ts-mode))

(add-to-list 'auto-mode-alist '("\\.mjs\\'" . js-ts-mode))

(add-to-list 'auto-mode-alist '("\\.svg\\'" . xml-mode))

(add-to-list 'auto-mode-alist '("\\.scss\\'" . css-ts-mode))

(require 'web-mode)
(add-to-list 'auto-mode-alist '("\\.html?\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.twig\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.hbs\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.json\\'" . json-ts-mode))
;; for optionally supporting additional file extensions such as `.json.test' with this major mode
(add-to-list 'auto-mode-alist '("\\.json\\..*\\'" . json-ts-mode))
(setq web-mode-enable-current-element-highlight t)
(setq web-mode-enable-auto-closing t)
(setq web-mode-enable-auto-opening t)
(setq web-mode-enable-auto-pairing nil)
(setq web-mode-enable-auto-quoting t)
(setq web-mode-enable-heredoc-fontification nil)
(setq web-mode-enable-auto-indentation nil)
(setq web-mode-comment-style 2)
(add-to-list 'web-mode-indentation-params '("lineup-args" . nil))
(add-to-list 'web-mode-indentation-params '("lineup-calls" . nil))
(add-to-list 'web-mode-indentation-params '("lineup-concats" . nil))
(add-to-list 'web-mode-indentation-params '("lineup-ternary" . nil))

(add-hook 'json-ts-mode-hook (lambda ()
                               (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend)
                               (eglot-ensure)
                               ))

(add-hook 'css-ts-mode-hook (lambda ()
                           (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend)
                           (eglot-ensure)
                           ))

(add-hook 'js-ts-mode-hook (lambda ()
                          (eglot-ensure)
                          (flymake-eslint-enable)
                          (add-hook 'after-save-hook 'eslint-fix nil t)
                          ))

(add-hook 'typescript-ts-mode-hook (lambda ()
                                  (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend)
                                  (eglot-ensure)
                                  (flymake-eslint-enable)
                                  (add-hook 'after-save-hook 'eslint-fix nil t)
                                  ))

(add-hook 'tsx-ts-mode-hook (lambda ()
                          (eglot-ensure)
                          (flymake-eslint-enable)
                          (add-hook 'after-save-hook 'eslint-fix nil t)
                          ))

(require 'php-mode)
(setq php-mode-coding-style 'psr2)

(add-hook 'php-mode-hook
          (lambda ()
            (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend)
            (eglot-ensure)
            ))

(add-to-list 'auto-mode-alist '("\\.min.js\\'" . text-mode))
(add-to-list 'interpreter-mode-alist '("node" . js-mode))

(add-hook 'd-mode-hook
          (lambda ()
            (add-hook 'flymake-diagnostic-functions 'eglot-flymake-backend)
            (eglot-ensure)
            ))

(global-hl-todo-mode t)

(require 'undo-tree)
(setq undo-tree-auto-save-history nil)
(define-key undo-tree-map (kbd "C-/") nil)
(define-key undo-tree-map (kbd "C-_") nil)
(define-key undo-tree-map (kbd "C-?") nil)
(define-key undo-tree-map (kbd "M-_") nil)
(global-undo-tree-mode t)

(require 'xclip)
(xclip-mode t)

(require 'desktop+)

(add-hook 'write-file-hooks 'delete-trailing-whitespace)

(require 'dtrt-indent)
(setq dtrt-indent-verbosity 0)
(setq dtrt-indent-min-quality 70.0)

(setq dtrt-indent-hook-mapping-list
      (append
       '((css-ts-mode css css-indent-offset))
       dtrt-indent-hook-mapping-list))

(setq dtrt-indent-hook-mapping-list
      (append
       '((web-mode sgml (web-mode-markup-indent-offset
                         web-mode-code-indent-offset
                         web-mode-sql-indent-offset
                         web-mode-css-indent-offset web-mode-attr-indent-offset)))
       dtrt-indent-hook-mapping-list))

(dtrt-indent-global-mode t)

(require 'rainbow-mode)
(rainbow-mode)

(setq grep-use-headings t)

(setq ffip-prune-patterns '("*/.git" "*/.svn" "*/.cvs" "*/.tox" "*/.bzr" "*/.hg" "*/.DS_Store" "*/.sass-cache" "*/elpy" "*/dcache" "*/.npm" "*/.tmp" "*/.idea" "*/node_modules" "*/vendor" "*/cache" "*/.next" "*/.parcel-cache" "*/bower_components" "*/.gradle" "*/.cask"))
(setq ffip-ignore-filenames '("*.log" "tags" "TAGS" "*.tgz" "*.gz" "*.xz" "*.zip" "*.tar" "*.rar" "GTAGS" "GPATH" "GRTAGS" "*bundle.js" "*min.js" "*min.css" "*.png" "*.avif" "*.jpg" "*.jpeg" "*.gif" "*.bmp" "*.tiff" "*.ico" "*.doc" "*.docx" "*.xls" "*.ppt" "*.odt" "*.obj" "*.so" "*.o" "*.a" "*.ifso" "*.tbd" "*.dylib" "*.lib" "*.d" "*.dll" "*.exe" ".metadata*" "*.class" "*.war" "*.jar" "*flymake" "#*#" ".#*" "*.swp" "*~" "*.elc" "*.pyc"))

(require 'delight)
(delight '((abbrev-mode nil "abbrev")
           (eldoc-mode nil "eldoc")
           (subword-mode nil "subword")
           (hs-minor-mode nil "hideshow")
           (undo-tree-mode nil "undo-tree")
           (eglot-mode)
           (hi-lock-mode nil "hi-lock")
           (company-mode nil "company")
           (dtrt-indent-mode nil "dtrt-indent")
           (yas-minor-mode nil "yasnippet")
           (smartparens-mode nil "smartparens")
           (helm-mode nil "helm")
           ))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c C-r") verb-command-map))

(setq inferior-lisp-program "sbcl")

(global-set-key (kbd "C-F") 'deadgrep)
(global-set-key (kbd "M-\\") 'er/expand-region)
(global-set-key (kbd "C-c y") 'yas-insert-snippet)
(global-set-key (kbd "C-x C-b") 'ibuffer)
(global-set-key (kbd "C-t") 'find-file-in-project)
(global-set-key (kbd "M-DEL") 'kill-whole-line)
(global-set-key (kbd "C-_") 'comment-line)
(global-set-key (kbd "C-/") 'comment-line)
(global-set-key (kbd "C-c e") 'flymake-show-diagnostics-buffer)
(global-set-key (kbd "C-c DEL") 'fixup-whitespace)
(global-set-key (kbd "C-c d") 'duplicate-line)
(global-set-key (kbd "C-x k") (lambda () (interactive) (kill-buffer (current-buffer))))
(global-set-key (kbd "C-<home>") 'beginning-of-buffer)
(global-set-key (kbd "C-<end>") 'end-of-buffer)
(global-set-key (kbd "C-z") 'undo-tree-undo)
(global-set-key (kbd "M-z") 'undo-tree-redo)
(global-set-key (kbd "C-c SPC") 'company-complete)
(global-set-key (kbd "<backtab>") 'indent-rigidly-right-to-tab-stop)
(global-set-key (kbd "C-x C-f") 'helm-find-files)
(global-set-key (kbd "M-x") #'helm-M-x)
(global-set-key (kbd "C-c o") 'helm-occur)
(global-set-key (kbd "C-x b") 'helm-buffers-list)
(global-set-key (kbd "C-c i") 'helm-imenu)
(global-set-key (kbd "C-c r") 'helm-recentf)
(global-set-key (kbd "M-o") 'symbols-outline-show)

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
