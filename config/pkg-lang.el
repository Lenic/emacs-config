;; -*- lexical-binding: t -*-

(use-package markdown-mode
  :commands markdown-mode)

;; Emacs 31 内置的 Markdown tree-sitter 模式。markdown-mode 仍然保留：
;; lsp-mode / lsp-ui 依赖它渲染悬浮文档。
;; Claude Code 的 Ctrl+G 打开的是 .md 临时文件，也会用这个模式。
(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.md\\'" . markdown-ts-mode)
  :config
  ;; 内置模式没有 autoload，grammar 的下载地址要等这个文件加载后才登记到
  ;; `treesit-language-source-alist'，所以在这里装。这段在模式函数体之前执行，
  ;; 第一次打开 .md 时装好就能直接用，不会退回 text-mode。
  ;; 装 grammar 需要 git 和 C 编译器（macOS 上是 Xcode Command Line Tools）。
  (dolist (lang '(markdown markdown-inline))
    (unless (treesit-language-available-p lang)
      (message "正在安装 tree-sitter grammar：%s ..." lang)
      (condition-case err
          (treesit-install-language-grammar lang)
        (error (message "安装 %s grammar 失败：%s" lang
                        (error-message-string err)))))))

(use-package markdown-ts-appear
  :ensure t
  :hook (markdown-ts-mode . markdown-ts-appear-mode))

(use-package dockerfile-mode
  :commands dockerfile-mode)

(use-package yaml-mode
  :commands yaml-mode)

(provide 'pkg-lang)
