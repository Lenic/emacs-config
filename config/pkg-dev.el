;; -*- lexical-binding: t -*-

;; 添加 treesit 语言配置
(use-package treesit-auto
  :demand t
  :config
  (setq treesit-auto-install 'prompt)
  ;; 添加 Vue 文件的 treesit 映射
  (setq treesit-language-source-alist
      '((vue "https://github.com/ikatyang/tree-sitter-vue")))
  (global-treesit-auto-mode)

  ;; 缓存 `treesit-auto--ready-p' 的结果。
  ;; treesit-auto 在每次 `set-auto-mode-0' 前都会重建 `major-mode-remap-alist'，
  ;; 对 `treesit-auto-langs' 里的 60 多种语言逐个检查 grammar 是否可用；没装的 grammar
  ;; 每次都要到磁盘上找动态库，打开一个文件会重复 3 遍，约 2 秒（Claude Code 的 Ctrl+G
  ;; 打开 .md 就卡在这里）。结果只在安装新 grammar 后才会变化，所以安装后清空缓存。
  ;; 注意：`treesit-language-available-p' 是 primitive，native-comp 代码直接调用它，
  ;; 在它上面加 advice 不生效，只能缓存这一层。
  (defvar my/treesit-auto-ready-cache (make-hash-table :test #'eq)
    "缓存 `treesit-auto--ready-p' 的结果：major mode -> t 或 :no。")

  (defun my/treesit-auto-ready-cached (orig mode)
    "带缓存的 `treesit-auto--ready-p'。"
    (let ((v (gethash mode my/treesit-auto-ready-cache)))
      (if v
          (eq v t)
        (let ((r (funcall orig mode)))
          (puthash mode (if r t :no) my/treesit-auto-ready-cache)
          r))))

  (defun my/treesit-auto-ready-cache-clear (&rest _)
    "安装新的 grammar 后清空缓存。"
    (clrhash my/treesit-auto-ready-cache))

  (advice-add 'treesit-auto--ready-p :around #'my/treesit-auto-ready-cached)
  (advice-add 'treesit-install-language-grammar :after #'my/treesit-auto-ready-cache-clear)

  ;; daemon 启动时预热缓存，第一次打开文件就不用再等
  (when (daemonp)
    (add-hook 'after-init-hook #'treesit-auto--build-major-mode-remap-alist))
  :init
  ;; 设置代码高亮力度和现代编辑器相同，比如 VSCode
  (setq treesit-font-lock-level 4))

;; 设置 Major Mode 的自动映射
(setq major-mode-remap-alist
      '((js-mode . js-ts-mode)
        (typescript-mode . tsx-ts-mode)
        (typescript-ts-mode . tsx-ts-mode)
        (json-mode . json-ts-mode)
        (python-mode . python-ts-mode)))

;; 项目列表选择工具
(use-package projectile
  :commands (projectile-switch-project projectile-discover-projects-in-search-path)
  :bind ("C-c o" . projectile-switch-project)
  :config
  (projectile-mode +1)
  (setq projectile-project-search-path '("~/workspace/")
        projectile-require-project-root nil
        projectile-completion-system 'ivy-completing-read
        projectile-switch-project-action 'neotree-projectile-action
        projectile-mode-line-function '(lambda () " Projectile"))
  (projectile-register-project-type 'npm '("package.json")
                                    :project-file "package.json"
                                    :compile "npm ci"
                                    :test "npm test"
                                    :run "npm run serve"
                                    :test-suffix ".spec"))

;; 设置打开 NeoTree 树形列表展示
(use-package neotree
  :commands neotree-dir
  :config
  (setq neo-theme 'ascii           ; NeoTree 图标的样式
        neo-window-width 35
        neo-window-fixed-size nil)) ; 设置 NeoTree 窗口的宽度可以使用鼠标调整

;; 在文件左侧显示 Git 状态
(use-package git-gutter
  :commands git-gutter-mode)

;; 当前文件的修改历史展示
(use-package git-timemachine
  :commands git-timemachine)

;; 设置 Git 管理快捷键
(use-package magit
  :bind ("C-x m" . magit-status)
  :config
  (setq magit-diff-refine-hunk (quote all))
  ;; use-package 的 :hook 会自动补 `-hook' 后缀，这里写 magit-post-commit 即可；
  ;; 写成 magit-post-commit-hook 会挂到并不存在的 magit-post-commit-hook-hook 上
  :hook (magit-post-commit . git-gutter:update-all-windows))

;; 指定符号高亮
(use-package symbol-overlay
  :commands symbol-overlay-put
  :bind
  (("C-c i" . symbol-overlay-put)
   ("C-c q" . symbol-overlay-remove-all)))

;; 加载代码折叠配置：支持 HTML 标签的折叠
(use-package yafolding
  :commands (yafolding-mode)
  :bind (("M-RET" . yafolding-toggle-element)))

;; 代码片断自动补全工具
(use-package yasnippet
  :commands yas-minor-mode
  :config
  (setq yas-snippet-dirs (list (expand-file-name "snippets" user-emacs-directory)))
  (yas-reload-all))

;; 注释编辑工具
(use-package separedit
  :commands separedit
  :config
  (setq separedit-default-mode 'markdown-ts-mode))

;; 添加选区扩展功能插件
(use-package expand-region
  :commands (er/expand-region er/mark-word)
  :bind ("C-o" . er/expand-region)
  :config
  ;; 开着 `global-subword-mode' 时，expand-region 一加载就给每个 buffer 拷一份局部的
  ;; `er/try-expand-list'，之后新开的 buffer 也在 subword-mode-hook 里从全局值拷一份。
  ;; 直接 `add-to-list' 只会改到第一次按 C-o 的那个 buffer 的局部值，其它 Vue 文件
  ;; 都缺下面的扩展函数，所以要同时改全局值和所有已有的局部值
  (defun my/er-add-expansion (fn)
    "把 FN 加到 `er/try-expand-list' 的全局值和所有 buffer 的局部值的最前面。"
    (unless (memq fn (default-value 'er/try-expand-list))
      (set-default 'er/try-expand-list (cons fn (default-value 'er/try-expand-list))))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (local-variable-p 'er/try-expand-list)
          (add-to-list 'er/try-expand-list fn)))))

  (when (treesit-available-p)
    ;; 思路来自 https://emacs-china.org/t/treesit-expand-region-el/23406
    ;; vue-ts-mode 里 `:style="..."'、`{{ ... }}' 是独立的 local typescript parser，
    ;; 只用主 parser 的根节点会把整个属性值当成一个节点，一次跳过表达式内部的所有层级，
    ;; 所以这里从最内层的嵌入 parser 开始找，找不到更大的节点再交给外层 parser
    (defun my/treesit-mark-bigger-node ()
      "选中比当前选区大的最小 tree-sitter 节点，优先使用最内层的嵌入语法。"
      (let ((beg (region-beginning))
            (end (region-end)))
        (cl-loop
         for parser in (treesit-parsers-at beg)
         for node = (treesit-node-descendant-for-range
                     (treesit-parser-root-node parser) beg end)
         ;; 节点和选区一样大（或没包住选区）时继续往上找父节点
         do (while (and node
                        (or (> (treesit-node-start node) beg)
                            (< (treesit-node-end node) end)
                            (and (= (treesit-node-start node) beg)
                                 (= (treesit-node-end node) end))))
              (setq node (treesit-node-parent node)))
         ;; 嵌入 parser 的节点不能超出它自己的解析范围，否则交给外层 parser
         if (and node
                 (cl-some (lambda (range)
                            (and (<= (car range) (treesit-node-start node))
                                 (>= (cdr range) (treesit-node-end node))))
                          (or (treesit-parser-included-ranges parser)
                              (list (cons (point-min) (point-max))))))
         return (progn (set-mark (treesit-node-end node))
                       (goto-char (treesit-node-start node))))))
    (my/er-add-expansion 'my/treesit-mark-bigger-node)

    ;; `hover:bg-gray-100'、`w-[200px]' 里的 `:'、`[' 不是符号字符，mark-symbol 选不全，
    ;; 下一步就直接跳到整个属性值，这里补上「以空白为界的整个 class 名」这一步
    (defun my/treesit-mark-class-token ()
      "在属性值或字符串里选中当前选区所在、以空白为界的整段文本。"
      (let* ((beg (region-beginning))
             (end (region-end))
             (parser (car (treesit-parsers-at beg)))
             (node (and parser
                        (treesit-node-descendant-for-range
                         (treesit-parser-root-node parser) beg end))))
        (when (and node
                   (member (treesit-node-type node) '("attribute_value" "string_fragment"))
                   (<= (treesit-node-start node) beg)
                   (>= (treesit-node-end node) end))
          (let ((token-beg (save-excursion
                             (goto-char beg)
                             (skip-chars-backward "^ \t\n" (treesit-node-start node))
                             (point)))
                (token-end (save-excursion
                             (goto-char end)
                             (skip-chars-forward "^ \t\n" (treesit-node-end node))
                             (point))))
            (when (or (< token-beg beg) (> token-end end))
              (set-mark token-end)
              (goto-char token-beg))))))
    (my/er-add-expansion 'my/treesit-mark-class-token)))

;; DAP
(use-package dap-mode
  :commands (dap-debug dap-breakpoint-toggle)
  :config
  (dap-auto-configure-mode -1)
  ;; 调试暂停时 dap-ui-many-windows-mode 弹出哪些窗口：只显示局部变量和断点。
  ;; 这个变量名带 auto-configure，但 dap-ui-many-windows-mode 也读取它，
  ;; 关闭 dap-auto-configure-mode 后仍然生效
  (setq dap-auto-configure-features '(locals breakpoints controls))
  (dap-mode 1)
  (dap-ui-mode 1)
  (dap-ui-many-windows-mode 1)
  (require 'dap-hydra)
  ;; 启动调试后自动弹出 dap-hydra 操作面板
  (defun my/dap-show-hydra (&rest _)
    "在 `dap-debug' 之后显示 `dap-hydra'。"
    (dap-hydra))
  (advice-add #'dap-debug :after #'my/dap-show-hydra))

;; 变量命名转换
(use-package string-inflection
  :commands
  (string-inflection-kebab-case
   string-inflection-lower-camelcase
   string-inflection-camelcase
   string-inflection-underscore
   string-inflection-upcase
   string-inflection-all-cycle))

;; 加载 Web 开发配置
(require 'pkg-web)

;; ediff 结束后恢复到原来的布局
(use-package ediff
  :commands ediff
  :ensure nil
  :config
  ;; 必须挂在 ediff-after-quit-hook-internal 上：ediff-quit-hook 里的
  ;; ediff-cleanup-mess 会在之后继续清理窗口，提前恢复的布局会被打乱
  (add-hook 'ediff-after-quit-hook-internal #'winner-undo)
  ;; ediff 文件比对设置
  (setopt ediff-window-setup-function 'ediff-setup-windows-plain
          ediff-split-window-function 'split-window-horizontally))

;; Elisp 模式的必要设置
(defun my/elisp-mode-setup ()
  "Elisp 模式的 buffer 局部设置。"
  ;; 在文件左侧显示 Git 状态
  (git-gutter-mode 1)
  ;; 设置关闭自动换行
  (setq truncate-lines t)
  ;; 显示行号
  (display-line-numbers-mode 1)
  ;; 启动代码折叠功能
  (yafolding-mode 1))
(add-hook 'emacs-lisp-mode-hook #'my/elisp-mode-setup)

;; 加载 lsp 配置
(require 'pkg-lsp)

(provide 'pkg-dev)
