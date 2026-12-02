
;; custom.el 文件，不然emacs总是把设置存在init里面，不好管理，还不好看
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file t t) ;; 加载custom

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; 由于emacs在terminal 下无法粘贴到剪贴板所有写两个函数用来实现
;; (defun abk/clipboard-copy (text)
;;   (with-temp-buffer ;; 以下内容使用一个temp临时buffer
;;   (insert text)
;;   (call-process-region ;; 对区域region 对用进程 call process 
;;    (point-min)(point-max) "/usr/bin/pbcopy")) ;; 将选中区域发给pbcopy
;;   )
(defun abk/clipboard-copy (text)
  (with-temp-buffer
    (insert text)
    (call-process-region
     (point-min) (point-max) "/usr/bin/pbcopy")))
;; 同样，粘贴可以这么写
;; Similarly, the paste can be writen like this
;; (defun abk/clipboard-paste()
;;   (with-temp-buffer
;;     (insert (shell-command-to-string "/usr/bin/pbpaste"))))
(defun abk/clipboard-paste ()
  (shell-command-to-string "/usr/bin/pbpaste"));; 因为直接调用，所以不用insert

(setq interprogram-cut-function #'abk/clipboard-copy
      interprogram-paste-function #'abk/clipboard-paste)

;; 复制当前行到下一行
(global-set-key (kbd "C-c d") #'duplicate-dwim)
;; 光标到新的一行
(setq duplicate-line-final-position 1)

;; 关闭锁文件(.#****)的生成，这玩意烦人
(setq create-lockfiles nil)

;; 其他的两个文件 *~ 备份文件以及 #*# 自动保存文件 存放到emacs的配置目录下
(let ((dir (expand-file-name "backups/" user-emacs-directory)))
  (make-directory dir t)
  (setq backup-directory-alist `(("." . ,dir))
	auto-save-file-name-transforms `((".*" ,dir t)))
  )


;; M-x 历史
(savehist-mode 1)
;; 最近打开的文件
(recentf-mode 1)
;; 重新打开文件时回到上次的光标位置
(save-place-mode 1)
;; 文件被外部修改时-自动刷新
(global-auto-revert-mode 1)
;; 自动补全括号
(electric-pair-mode 1)
;; 选中 文字 后 直接输入会替换选区内容
(delete-selection-mode 1)
;; 用y/n 替换 yes/no
(setq use-short-answers t)
;; 不再生成foo~以及foo#
;; (setq make-backup-files nil auto-save-default nil)
(add-hook 'prog-mode-hook #' display-line-numbers-mode)



(use-package lsp-mode
  :ensure t
  :init ;; init 插件加载之前就需要进行执行
  :custom
  (lsp-inlay-hint-enable t)
  (lsp-keep-workspace-alive nil);; 最后一个项目文件关闭后自动关闭LSP服务器
  (lsp-keymap-prefix "C-c l") ;; 将lsp按键前置改为C-c l
  :hook(
	(lsp-mode . lsp-enable-which-key-integration))
  :commands (lsp lsp-deferred)

  )

;; 引擎
(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode 1)
  )

;; 模板
(use-package yasnippet-snippets
  :ensure t
  :after yasnippet)


;; 记录一些操作
;; C-c l h g lsp-ui-doc-glance 右上角弹出悬浮窗显示文档
;; C-c l h h 下方打开一个新的窗口显示完整的文档
;; C-c l h s 显示函数的参数列表
(use-package lsp-ui
  :ensure t
  ;; lsp-ui的变量赋值
  :custom
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-show-with-cursor nil)
  (lsp-ui-imenu-auto-refresh t)
  (lsp-ui-sideline-show-hover nil)
  (lsp-ui-sideline-show-code-actions t)
  (lsp-ui-sideline-update-mode 'point)
  (lsp-ui-peek-enable t)
  (lsp-ui-peek-show-directory t)
  ;; lsp-ui的快捷键
  :config
  (define-key lsp-ui-mode-map [remap xref-find-definitions] #'lsp-ui-peek-find-definitions)
  (define-key lsp-ui-mode-map [remap xref-find-references] #'lsp-ui-peek-find-references)
  
  )

(use-package svelte-mode
  :ensure t
  :mode "\\.svelte\\'"
  :hook (svelte-mode . lsp-deferred))


(use-package treesit-auto
  :ensure t;
  :custom (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode))
(add-hook 'rust-ts-mode-hook #'lsp-deferred)
(add-hook 'typescript-ts-mode-hook #'lsp-deferred)
(add-hook 'tsx-ts-mode-hook #'lsp-deferred)




;; 跳转保存
(use-package flycheck
  :ensure t
  :hook (lsp-mode . flycheck-mode)
  :bind (:map flycheck-mode-map
              ("M-n" . flycheck-next-error)
              ("M-p" . flycheck-previous-error)
              ("C-c ! l" . flycheck-list-errors)))


;; C-h . copy报错到剪贴板中
(global-set-key (kbd "C-h .") #'flycheck-copy-errors-as-kill)


(use-package which-key
  :config
  (which-key-mode))

(use-package company
  :ensure t
  :custom
  (company-idle-delay 0.2)
  (company-minimum-prefix-length 2)
  :config
  (global-company-mode 1)
  )

(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status))
  :config
  (add-hook 'git-commit-setup-hook 'turn-off-flyspell)) ;; 关闭拼写检查


(use-package vterm
  :ensure t
  :bind (("C-c t" . vterm)))

(use-package ace-window
  :ensure t
  :bind (("M-o" . ace-window))
  )


(use-package kanagawa-themes
  :ensure t
  :config
  (load-theme 'kanagawa-dragon t))

;;; 居中留白
(use-package olivetti
  :ensure t
  :custom
  (olivetti-body-width 100)    ; 正文宽度为 100 列
  (olivetti-style nil)
  (olivetti-mode-on-hook nil)
  :hook ((prog-mode . olivetti-mode)
         (text-mode . olivetti-mode)
         (dired-mode . olivetti-mode))
  :bind ("C-c z" . olivetti-mode))

;; 候选结果竖向显示
(use-package vertico
  :ensure t
  :init
  (vertico-mode 1))

;; 多关键词匹配
(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides
   '((file (styles basic partial-completion)))))

;; 查找与跳转
(use-package consult
  :ensure t
  :bind (("C-s"   . consult-line)     ; 查当前文件内容
         ("C-c s" . consult-ripgrep) ; 查整个项目内容
         ("C-c i" . consult-imenu)   ; 查当前文件的函数等定义
         ("C-x b" . consult-buffer))) ; 查找并切换缓冲区

;; marginalia 在候选项旁边显示说明
(use-package marginalia
  :ensure t
  :init (marginalia-mode))

;; embark 在任何候选项上按一个键调出相关操作
(use-package embark
  :ensure t
  :bind (("C-." . embark-act)))
(use-package embark-consult
  :ensure t)


;; shell得PATH，Emacs可能拿不到
(use-package exec-path-from-shell
  :ensure t
  :if (memq window-system '(mac ns))
  :config (exec-path-from-shell-initialize)
  )

;; 保存时自动格式化
(use-package apheleia
  :ensure t
  :config
  (apheleia-global-mode 1))
