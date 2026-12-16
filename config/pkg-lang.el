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
  ;;
  ;; 内置登记的 commit 413285231c（2025-03）的 inline scanner 有 bug：判断标点时
  ;; 把码点强转成 char，「本」U+672C 截成 0x2C（逗号），被当成标点，于是
  ;; 「开：**本地**」这类紧贴中文的粗体会被解析成斜体并露出一个 *。
  ;; 上游 9dca2b6（#200）已修，这里改用包含该修复的 v0.5.4。
  ;; 旧版本已装好的机器要手动重装一次：M-x treesit-install-language-grammar。
  (dolist (lang '(markdown markdown-inline))
    (let ((recipe (assq lang treesit-language-source-alist)))
      (when recipe
        (setcdr recipe (list "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                             :commit "41ff24a6c775492c543b09228aeb98d1cd2b3a0f"
                             :source-dir (plist-get (cddr recipe) :source-dir))))))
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
