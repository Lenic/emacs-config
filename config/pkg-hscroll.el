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
DIRECTION 为 1 时显示右侧内容，光标移到滚动前屏幕最右边的字符；
为 -1 时显示左侧内容，光标移到滚动前屏幕最左边的字符。
这样光标落在刚才视线所在的位置，容易找到。"
  (let* (;; 正文一行能显示的字符数：已扣除行号区，以及终端里行尾截断标记 $ 占的一列
         (width (window-max-chars-per-line))
         (old (window-hscroll))
         (col (current-column))
         (eol (save-excursion (end-of-line) (current-column)))
         ;; 终端里水平滚动后，行首也有一列被截断标记 $ 盖住；GUI 的截断标记在边缘区里
         (first-visible (if (or (display-graphic-p) (zerop old)) old (1+ old)))
         (last-visible (+ old width -1))
         ;; 最多滚到行尾贴近窗口右边，不滚进行尾之后的空白
         (limit (max 0 (- eol (- width hscroll-margin 1))))
         (new (max 0 (min (max old limit)
                          (+ old (* direction my/hscroll-step-columns)))))
         (target (min eol (if (> direction 0) last-visible first-visible))))
    ;; 光标必须真的移动：`set-window-hscroll' 会暂停自动水平滚动直到光标移动，
    ;; 暂停期间 current-line 模式失效，整个窗口都会跟着滚。
    ;; 光标恰好已经在目标字符上时，往滚动方向的反方向挪一列；
    ;; 若目标是行尾（行尾已在屏幕里），就不滚
    (when (and (= target col) (/= target eol))
      (setq target (max 0 (- target direction))))
    (unless (or (= new old) (= target col))
      (set-window-hscroll nil new)
      (move-to-column target)
      ;; 兜底：光标仍在可见区域外时移进来
      (let ((left (+ new hscroll-margin))
            (right (- (+ new width) hscroll-margin 1)))
        (cond ((and (> new 0) (< (current-column) left)) (move-to-column left))
              ((> (current-column) right) (move-to-column right)))))))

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
