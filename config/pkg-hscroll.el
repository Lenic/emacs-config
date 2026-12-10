;; -*- lexical-binding: t -*-

;;;; 水平滚动：只滚动光标所在行，以及按固定列数左右滚动（M-F / M-B）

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
;; 开发模式下默认开启
(add-hook 'prog-mode-hook #'my/hscroll-current-line-mode)

;; 按固定列数水平滚动光标所在行：M-F 往右看（forward），M-B 往左看（backward），
;; 按住 Meta 连按即可连续滚动。
;; 开启 `my/hscroll-current-line-mode' 时只滚动光标所在行；
;; 未开启时 Emacs 本来就整窗滚动，这里也跟着整窗滚动。
(defvar my/hscroll-step-columns 10
  "`my/hscroll-forward' 和 `my/hscroll-backward' 每次水平滚动的列数。")

(defun my/hscroll-step (direction)
  "把光标所在行水平滚动 `my/hscroll-step-columns' 列。
DIRECTION 为 1 时显示右侧内容，为 -1 时显示左侧内容。
滚动后光标原来的位置仍然可见，光标就留在原处；
滚出屏幕时，往右看就落到最左侧的字符，往左看就落到最右侧的字符。
最左/最右都要让开 `hscroll-margin' 列，否则自动水平滚动会把画面又滚回去。"
  (let* (;; 正文一行能显示的字符数：已扣除行号区，以及终端里行尾截断标记 $ 占的一列
         (width (window-max-chars-per-line))
         (old (window-hscroll))
         (col (current-column))
         (eol (save-excursion (end-of-line) (current-column)))
         ;; 最多滚到行尾贴近窗口右边，不滚进行尾之后的空白
         (limit (max 0 (- eol (- width hscroll-margin 1))))
         (new (max 0 (min (max old limit)
                          (+ old (* direction my/hscroll-step-columns)))))
         ;; 滚动后光标可以停留、又不会触发自动水平滚动的列范围
         (left (if (zerop new) 0 (+ new hscroll-margin)))
         (right (- (+ new width) hscroll-margin 1))
         (target (min eol (cond ((<= left col right) col)
                                ((> direction 0) left)
                                (t right)))))
    (unless (= new old)
      ;; 只滚当前行时光标必须真的移动：`set-window-hscroll' 会暂停自动水平滚动，
      ;; 直到光标位置变化才恢复，暂停期间整个窗口都会跟着滚。
      ;; 所以光标原地可见时也要挪一列，优先往滚动方向挪
      (when (and (= target col) my/hscroll-current-line-mode)
        (let ((ahead (+ col direction))
              (behind (- col direction)))
          (setq target (if (and (<= left ahead right) (<= 0 ahead eol))
                           ahead
                         behind))))
      (set-window-hscroll nil new)
      (move-to-column target))))

(defun my/hscroll-forward ()
  "光标所在行向左滚动 `my/hscroll-step-columns' 列，显示右侧内容。"
  (interactive)
  (my/hscroll-step 1))

(defun my/hscroll-backward ()
  "光标所在行向右滚动 `my/hscroll-step-columns' 列，显示左侧内容。"
  (interactive)
  (my/hscroll-step -1))

(global-set-key (kbd "M-F") #'my/hscroll-forward)
(global-set-key (kbd "M-B") #'my/hscroll-backward)

(provide 'pkg-hscroll)
