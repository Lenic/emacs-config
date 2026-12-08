;; -*- lexical-binding: t -*-

;;;; csv-mode 配置
;;
;; - 打开 csv 文件时自动启用 `csv-align-mode' 对齐各列。
;; - C-c C-o：在底部 3 行高的窗口中显示光标所在单元格的完整内容，
;;   随光标所在单元格自动更新；在其中的修改会实时写回原文档。
;;   在该窗口中按 C-c q（或 C-c C-o）关闭。

(use-package csv-mode
  :mode "\\.csv\\'"
  :hook
  (csv-mode . csv-align-mode)
  :bind (:map csv-mode-map
              ("C-c C-o" . my/csv-show-field))
  :config
  (defvar my/csv-field-buffer "*CSV Field*"
    "编辑单元格完整内容的 buffer 名称。")

  (defvar-local my/csv--source nil "单元格所在的 csv buffer。")
  (defvar-local my/csv--beg nil "单元格在 csv buffer 中的起点 marker。")
  (defvar-local my/csv--end nil "单元格在 csv buffer 中的终点 marker。")
  (defvar-local my/csv--quoted nil "单元格原本是否带引号。")

  (defvar-keymap my/csv-field-mode-map
    "C-c q" #'my/csv-field-quit
    "C-c C-o" #'my/csv-field-quit)

  (define-derived-mode my/csv-field-mode text-mode "CSV-Field"
    "编辑 csv 单元格的 mode，修改会实时写回原文档。"
    (setq buffer-read-only nil)
    (visual-line-mode 1)
    (add-hook 'after-change-functions #'my/csv--write-back nil t))

  (defun my/csv--field-bounds ()
    "返回光标所在单元格的 (BEG . END)。"
    (save-excursion
      (csv-beginning-of-field)
      (let ((beg (point)))
        (csv-end-of-field)
        (cons beg (point)))))

  (defun my/csv--decode (raw)
    "把单元格原始文本 RAW 解码成 (VALUE . QUOTED)。"
    (if (string-match "\\`\"\\(\\(?:.\\|\n\\)*\\)\"\\'" raw)
        (cons (string-replace "\"\"" "\"" (match-string 1 raw)) t)
      (cons raw nil)))

  (defun my/csv--encode (value quoted)
    "把 VALUE 编码成单元格原始文本；在 csv buffer 中调用。"
    (if (or quoted
            (string-match-p
             (concat "[\"\n" (apply #'string csv-separator-chars) "]")
             value))
        (concat "\"" (string-replace "\"" "\"\"" value) "\"")
      value))

  (defun my/csv--load-field ()
    "把当前 csv buffer 光标所在单元格载入编辑 buffer（单元格变化时才重载）。"
    (let* ((source (current-buffer))
           (bounds (my/csv--field-bounds))
           ;; marker 必须建在源 csv buffer 中
           (beg (copy-marker (car bounds)))
           (end (copy-marker (cdr bounds) t))
           (raw (buffer-substring-no-properties (car bounds) (cdr bounds))))
      (with-current-buffer (get-buffer-create my/csv-field-buffer)
        (unless (derived-mode-p 'my/csv-field-mode)
          (my/csv-field-mode))
        (if (and (eq my/csv--source source)
                 (markerp my/csv--beg)
                 (= my/csv--beg beg)
                 (= my/csv--end end)
                 (equal raw (my/csv--encode-in-source (buffer-string))))
            (progn (set-marker beg nil) (set-marker end nil))
          (let ((decoded (my/csv--decode raw))
                (inhibit-modification-hooks t))
            (when (markerp my/csv--beg)
              (set-marker my/csv--beg nil)
              (set-marker my/csv--end nil))
            (setq my/csv--source source
                  my/csv--beg beg
                  my/csv--end end
                  my/csv--quoted (cdr decoded))
            (erase-buffer)
            (insert (car decoded))
            (goto-char (point-min))
            (setq buffer-undo-list nil)
            (set-buffer-modified-p nil)
            (when-let* ((win (get-buffer-window (current-buffer))))
              (set-window-point win (point-min))
              (set-window-start win (point-min))))))))

  (defun my/csv--encode-in-source (value)
    "在编辑 buffer 中调用：按源 csv buffer 的分隔符编码 VALUE。"
    (let ((quoted my/csv--quoted))
      (with-current-buffer my/csv--source
        (my/csv--encode value quoted))))

  (defun my/csv--write-back (&rest _)
    "编辑 buffer 内容变化后，实时写回源 csv buffer。"
    (when (and (buffer-live-p my/csv--source)
               (markerp my/csv--beg))
      (let ((text (my/csv--encode-in-source
                   (buffer-substring-no-properties (point-min) (point-max))))
            (beg my/csv--beg)
            (end my/csv--end))
        (with-current-buffer my/csv--source
          (unless (equal text (buffer-substring-no-properties beg end))
            (save-excursion
              (goto-char beg)
              (delete-region beg end)
              (insert text)))))))

  (defun my/csv--follow-field ()
    "光标移动后更新编辑窗口；编辑窗口被关闭后停止跟随。"
    (if (get-buffer-window my/csv-field-buffer)
        (ignore-errors (my/csv--load-field))
      (remove-hook 'post-command-hook #'my/csv--follow-field t)))

  (defun my/csv-field-quit ()
    "关闭单元格编辑窗口，并停止跟随。"
    (interactive)
    (when-let* ((buf (get-buffer my/csv-field-buffer)))
      (with-current-buffer buf
        (when (buffer-live-p my/csv--source)
          (with-current-buffer my/csv--source
            (remove-hook 'post-command-hook #'my/csv--follow-field t))))
      (when-let* ((win (get-buffer-window buf)))
        (quit-window nil win))))

  (defun my/csv-show-field ()
    "开关单元格编辑窗口：在底部 3 行高的窗口中显示光标所在单元格的完整内容，
随光标所在单元格自动更新；在其中的修改会实时写回原文档。窗口大小可以自行调整。"
    (interactive)
    (if (get-buffer-window my/csv-field-buffer)
        (my/csv-field-quit)
      (my/csv--load-field)
      (display-buffer my/csv-field-buffer
                      '((display-buffer-reuse-window display-buffer-at-bottom)
                        (window-height . (body-lines . 3))))
      (add-hook 'post-command-hook #'my/csv--follow-field nil t))))

(provide 'pkg-csv)
