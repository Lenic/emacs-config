;; -*- lexical-binding: t -*-

(defun my/activate-new-frame (new-frame)
  "Activate the newly created frame NEW-FRAME."
  (select-frame new-frame))
(add-hook 'after-make-frame-functions #'my/activate-new-frame)

(defun my/maximal-font ()
  "Switch the default font to a larger size (16pt)."
  (interactive)
  (set-face-attribute 'default nil :font "Sarasa Term SC Nerd 16" ))

(defun my/normal-font ()
  "Switch the default font to the normal size (14pt)."
  (interactive)
  (set-face-attribute 'default nil :font "Sarasa Term SC Nerd 14" ))

(defun my/minimal-font ()
  "Switch the default font to a smaller size (12pt)."
  (interactive)
  (set-face-attribute 'default nil :font "Sarasa Term SC Nerd 12" ))

(defun my/clear-kill-ring ()
  "Clear the kill ring (copy-paste stack)."
  (interactive)
  (setq kill-ring nil)
  (setq kill-ring-yank-pointer nil))

;; 设置 Emacs 的缺省工作路径：default-directory 是永久 buffer-local 变量，
;; 用 setq 只会改到「加载本文件时恰好是当前 buffer」的那一个 buffer
(setq-default default-directory "~/")

;; M-w 复制后，如果 Emacs 认为选区没有高亮（`region-indistinguishable-p'），
;; 会把光标移到 mark 处闪一下，并 `sit-for' 整整 1 秒（`copy-region-blink-delay'）。
;; 终端里这个判断会误报：两种颜色的色差低于 C 源码里写死的阈值
;; （xfaces.c 的 TTY_SAME_COLOR_THRESHOLD = 10000）就被当成一样。
;; spacemacs-dark 的选区 #444155 和背景 #292b2e 色差只有 7848，选区明明看得见，
;; 却每次复制都卡 1 秒、选区 1 秒后才消失。这里改成只在选区没有激活时才闪
(setq copy-region-blink-predicate (lambda () (not (region-active-p))))

;; daemon 同时连着多个终端的 emacsclient（如 iTerm2 和 Ghostty）时，用 ace-window 从 iTerm2
;; 跳到 Ghostty 的 frame 后，selected frame 属于 Ghostty，键盘输入却仍来自 iTerm2。
;; 默认情况下 M-x 等命令打开 minibuffer 时 Emacs 会进入单键盘模式，只读 minibuffer 所在
;; 终端（Ghostty）的输入，iTerm2 里敲什么都没反应；出错时 Emacs 31.1 还会泄漏 minibuffer
;; 层级，之后所有命令都报「Command attempted to use minibuffer while in minibuffer」。
;; 所有终端都是同一个人在同一台电脑上用，打开这个选项把各终端的键盘视为同一个：
;; minibuffer 开在光标所在的 frame 上，在哪个终端打字都能输入。
;; 注意：minibuffer 在另一个终端上时，C-g 要以 Kitty 键盘协议的按键序列到达（kkp 已开启）
;; 才能退出；终端发出原始的 C-g 会被当作中断，只提示 Quit 而退不出 minibuffer
(setq multiple-terminals-merge-keyboards t)

;; 设置平滑滚动
(setq scroll-step            1
      scroll-conservatively  10000)
(setq mouse-wheel-scroll-amount '(1 ((shift) . 1) ((control) . nil)))
(setq mouse-wheel-progressive-speed nil)

;; Emacs 31 起，在 Ghostty 等兼容终端里会自动开启 `xterm-mouse-mode'（见 term/xterm.el 的
;; `xterm--init'）。daemon 下用 emacsclient -t 打开时，触控板滑动产生的 SGR 鼠标序列
;; （ESC [ < 35;79;29 M 之类）会被当成普通字符插进 buffer。这里在 daemon 中显式关掉，
;; 关闭后也会置位 `xterm-mouse-mode-called'，之后新建的终端不会再被自动开启。
;; 鼠标交给 Ghostty 处理（copy-on-select 等），与 Emacs 30 及以前的行为一致。
(when (daemonp)
  (xterm-mouse-mode -1))

;; 终端（TUI）里窗口之间的竖直分隔线默认用 ASCII 的 `|' 画，字形上下不顶格，
;; 逐行拼起来是断开的虚线。换成制表符 U+2502（│），它在终端字体里撑满整个字符高度，
;; 上下行能连成一条实线。GUI frame 不用这个 glyph 画分隔线，不受影响；
;; `standard-display-table' 是全局的，daemon 下之后新建的终端 frame 也会生效。
(unless standard-display-table
  (setq standard-display-table (make-display-table)))
(set-display-table-slot standard-display-table 'vertical-border
                        (make-glyph-code ?│))

;; 保持鼠标所在行数不变屏幕向下滚动一行
(global-set-key (kbd "M-n") 'scroll-up-line)

;; 保持鼠标所在行数不变屏幕向上滚动一行
(global-set-key (kbd "M-p") 'scroll-down-line)

;; 滚动半屏设置
(defun my/scroll-half-page (direction)
  "按半屏高度滚动当前窗口。DIRECTION 为 1 时向下翻，为 -1 时向上翻。"
  (scroll-up (* direction (max 1 (/ (- (window-height) 5) 2)))))
(global-set-key (kbd "M-N") (lambda () (interactive) (my/scroll-half-page 1)))
(global-set-key (kbd "M-P") (lambda () (interactive) (my/scroll-half-page -1)))

;; 水平滚动只作用于光标所在行：适合只有一行超长的文件（如压缩过的 HTML）。
;; 重绘时按窗口所显示 buffer 的局部值读取 `auto-hscroll-mode'，所以只影响当前 buffer
(define-minor-mode my/hscroll-current-line-mode
  "开启时只水平滚动光标所在行，关闭后恢复整个窗口一起滚动。"
  :lighter " HScroll"
  (if my/hscroll-current-line-mode
      (setq-local auto-hscroll-mode 'current-line)
    (kill-local-variable 'auto-hscroll-mode)))
;; 与 C-x x t（`toggle-truncate-lines'）放在一起，h 即 hscroll
(define-key ctl-x-x-map (kbd "h") #'my/hscroll-current-line-mode)

;; 设置系统内置的 isearch 在删除待搜索字符时不变动光标位置
(use-package isearch
  :ensure nil
  :bind (:map isearch-mode-map
              ;; consistent with ivy-occur
              ("C-c C-o"                   . isearch-occur)
              ([remap isearch-delete-char] . isearch-del-char))
  :config
  ;; 设置每次前进或者后退搜索后将目标位置放置在屏幕垂直居中
  (defun my/isearch-recenter (&rest _)
    "Recenter the window after isearch."
    (recenter))
  (advice-add 'isearch-repeat-forward :after #'my/isearch-recenter)
  (advice-add 'isearch-repeat-backward :after #'my/isearch-recenter)
  :custom
  (isearch-lazy-count t)
  (lazy-count-prefix-format "%s/%s "))

;; 在 modeline 上显示所有的按键和执行的命令
;; (use-package keycast
;;   :defer 5
;;   :init
;;   (keycast-mode-line-mode t))

;; Settings for exec-path-from-shell
;; fix the PATH environment variable issue
(use-package exec-path-from-shell
  ;; :defer 3
  :when (or (memq window-system '(mac ns x))
        (unless cabins--os-win
          (daemonp)))
  :init (exec-path-from-shell-initialize))

(setopt mode-line-collapse-minor-modes
        '(projectile-mode
          whitespace-mode
          yas-minor-mode
          emmet-mode
          git-gutter-mode
          beacon-mode
          eldoc-mode
          prettier-js-mode
          eslintd-fix-on-save-mode
          my/lsp-workspaces-mode
          ))

;; macOS 上 Emacs 自己计算初始 frame 的位置，总是落在主显示器上，
;; 不管从 Spotlight 启动时鼠标在哪块屏幕。这里把 frame 挪到鼠标所在显示器
;; 的工作区并居中；后面的全屏会在 frame 当前所在的显示器上进行，所以要先挪再全屏。
;; 终端（TUI）frame 不满足 display-graphic-p，直接跳过
(defun my/move-frame-to-mouse-monitor (&optional frame)
  "把 FRAME（缺省为当前 frame）移动到鼠标所在显示器并居中。"
  (let ((frame (or frame (selected-frame))))
    (when (display-graphic-p frame)
      (let* ((mouse (mouse-absolute-pixel-position))
             (monitor
              (seq-find
               (lambda (m)
                 (let ((g (alist-get 'geometry m)))
                   (and (<= (nth 0 g) (car mouse) (+ (nth 0 g) (nth 2 g) -1))
                        (<= (nth 1 g) (cdr mouse) (+ (nth 1 g) (nth 3 g) -1)))))
               (display-monitor-attributes-list frame)))
             (wa (alist-get 'workarea monitor)))
        (when wa
          (set-frame-position
           frame
           (+ (nth 0 wa) (max 0 (/ (- (nth 2 wa) (frame-pixel-width frame)) 2)))
           (+ (nth 1 wa) (max 0 (/ (- (nth 3 wa) (frame-pixel-height frame)) 2)))))))))

(add-hook 'after-make-frame-functions #'my/move-frame-to-mouse-monitor)
;; 非 daemon 启动时，第一个 frame 在加载配置之前就已经创建好，不会触发上面的 hook。
;; early-init 里让它隐藏创建，这里挪到位后再显示，避免主显示器被切回桌面
(unless (daemonp)
  (let ((frame (selected-frame)))
    (unwind-protect
        (my/move-frame-to-mouse-monitor frame)
      (when (display-graphic-p frame)
        (make-frame-visible frame)))))

;; 首个图形 frame 启动后全屏。用 set-frame-parameter 直接设为全屏，
;; 而不是 toggle-frame-fullscreen：toggle 是「切换」，frame 已经是全屏时
;; （比如 macOS 恢复了上次的窗口状态）反而会退出全屏
(defvar my/fullscreen-done nil
  "首个图形 frame 是否已经执行过全屏。")

(defun my/fullscreen-first-graphic-frame (&optional frame)
  "FRAME（缺省为当前 frame）是首个图形 frame 时，延迟 1 秒将其全屏。"
  (let ((frame (or frame (selected-frame))))
    (when (and (not my/fullscreen-done)
               (display-graphic-p frame))
      (setq my/fullscreen-done t)
      (run-at-time 1 nil #'set-frame-parameter frame 'fullscreen 'fullboth))))

(add-hook 'after-make-frame-functions #'my/fullscreen-first-graphic-frame)
;; 非 daemon 启动时，第一个 frame 在加载配置之前就已经创建好，不会触发上面的 hook
(unless (daemonp)
  (my/fullscreen-first-graphic-frame))

(provide 'pkg-basic)
