;; -*- lexical-binding: t -*-

;; 下面的函数会 let 绑定 pyim 的内部变量；本文件在 pyim 加载之前就被读入，
;; 先声明为动态变量，否则 let 绑定会变成词法绑定，对 pyim 的函数不起作用。
(defvar pyim-process--imobjs)

;; 设置光标颜色：同步兼容 PYIM 的光标颜色设置
(defconst my/pyim-cursor-color-chinese "#88E098"
  "pyim 输入中文时的光标颜色。")

(defconst my/pyim-cursor-color-english "#6CA8F0"
  "pyim 开启、输入英文时的光标颜色。")

;; 光标颜色的含义：主题色 = 当前 buffer 没开 pyim；蓝色 = 开着 pyim 输入英文；
;; 绿色 = 开着 pyim 输入中文。主题色每次都从当前主题的 cursor face 读取，换主题后跟着变。
(defun my/pyim-theme-cursor-color (&optional frame)
  "当前主题的光标颜色（cursor face 的背景色）；主题没设置时用 default face 的前景色。"
  (let ((color (face-background 'cursor frame t)))
    (if (and (stringp color) (not (string-prefix-p "unspecified" color)))
        color
      (face-foreground 'default frame t))))

(defun my/pyim-revert-to-theme-cursor-color ()
  "所有 buffer 都关掉 pyim 时，把光标恢复成当前主题的光标色。"
  (set-cursor-color (my/pyim-theme-cursor-color)))

(defun my/pyim-indicator-with-cursor-color (input-method chinese-input-p)
  "Set cursor color according to current input method."
  (let ((color (cond
                ;; 别的 buffer 还开着 pyim 时指示器仍在运行，切到没开 pyim 的 buffer 用主题色
                ((not (equal input-method "pyim")) (my/pyim-theme-cursor-color))
                (chinese-input-p my/pyim-cursor-color-chinese)
                (t my/pyim-cursor-color-english))))
    ;; 指示器每 0.4 秒调用一次。图形界面下颜色没变就不重复设置，避免无谓的帧刷新；
    ;; 终端下必须照常调用：pkg-terminal.el 靠它把颜色重新同步到终端（主题切换、
    ;; 挂起恢复、同一终端切换 frame 后），并且已经按终端去重，不会重复发送转义序列。
    (unless (and (display-graphic-p)
                 (equal color (frame-parameter nil 'cursor-color)))
      (set-cursor-color color))))

;; 同 `pyim-probe-dynamic-english'，但在行首（缩进之前）不再向上一行查找字符，
;; 即换行后不继承上一行末尾的中英文状态，强制使用英文
(defun my/pyim-probe-dynamic-english ()
  "Like `pyim-probe-dynamic-english', but force English at line beginning."
  (if (<= (point) (save-excursion (back-to-indentation) (point)))
      (not (> (length (pyim-process-get-entered 'point-before)) 0))
    (pyim-probe-dynamic-english)))

;; 修复 pyim 连续选词时与 M-b（光标后退一个音节）配合的问题。
;;
;; 根本原因：光标在拼音串开头时，`pyim-entered-get' 不管取光标前还是光标后都返回整串，
;; pyim 于是用整串去转换；但原实现选词后只删除「开头到光标」，光标在开头时什么也删不掉，
;; 已转换的拼音留了下来：选中整串会再上屏一次（多出一个词），选短词则把剩余拼音插到
;; 原串前面（拼音翻倍）。
;;
;; 修复后，删除范围按「这次实际转换了哪一段」计算：光标在开头时是整串，否则是光标前那段；
;; 从开头按选中词的字数逐个音节跳过，只删掉已转换的部分。删完之后：
;; - 转换的那段里还有没转换的拼音：光标停在它们之后，光标后的拼音继续保留；
;; - 转换的那段全部转换完、光标后还有拼音：光标只向后移动一个词（逐词确认），
;;   避免把后面整段拼音拼成的整句首选一次性上屏；
;; - 没有拼音了：照 pyim 普通选词的流程造词并结束输入。
(defun my/pyim-next-word-imelem-count (string)
  "返回 STRING 中第一个词占的 imelem 数，与 pyim 拼整句首选时的分词一致。
非全拼/双拼方案或无法分词时返回 nil。"
  (let ((scheme (pyim-scheme-current)))
    (when (pyim-scheme-quanpin-p scheme)
      (let* ((imobjs (pyim-imobjs-create string scheme))
             (word (car (pyim-candidates--quanpin imobjs scheme))))
        (when (and word (> (length word) 0))
          (length word))))))

(defun my/pyim--translated-end ()
  "本轮转换的拼音在 entered buffer 中的结束位置：光标在开头时是整串，否则是光标处。"
  (pyim-entered-with-entered-buffer
    (if (bobp) (point-max) (point))))

(defun my/pyim--selected-end (count limit)
  "从 entered buffer 开头跳过本轮 imobj 的前 COUNT 个音节后的位置，不超过 LIMIT。
按每个音节实际输入的按键长度跳过，并跳过音节之间的 ' 分隔符。"
  ;; imobj 是输入所在 buffer 的局部变量，要在切到 entered buffer 之前取出来
  (let ((imelems (seq-take (pyim-process-get-first-imobj) count)))
    (pyim-entered-with-entered-buffer
      (save-excursion
        (goto-char (point-min))
        (dolist (imelem imelems)
          (skip-chars-forward "'" limit)
          (forward-char (min (- limit (point))
                             (+ (length (nth 2 imelem)) (length (nth 3 imelem))))))
        (skip-chars-forward "'" limit)
        (point)))))

(defun my/pyim-process--select-word-in-next-step ()
  "Like `pyim-process--select-word-in-next-step', but delete only the translated part."
  (let* ((translated-end (my/pyim--translated-end))
         (selected-end (my/pyim--selected-end (length (pyim-outcome-diff)) translated-end))
         ;; 本轮转换的那段里，还没转换的拼音长度
         (untranslated (- translated-end selected-end)))
    (pyim-entered-with-entered-buffer
      (delete-region (point-min) selected-end))
    ;; 删除后光标落在开头，按上面的规则放到新位置
    (let ((target
           (if (> untranslated 0)
               (1+ untranslated)
             (let ((n (ignore-errors
                        (my/pyim-next-word-imelem-count (pyim-entered-get)))))
               (if n
                   (pyim-process-next-imelem-position n t 1)
                 (pyim-entered-with-entered-buffer (point-max)))))))
      (pyim-entered-with-entered-buffer
        (goto-char target)))
    (if (pyim-process-without-entered-p)
        (progn
          (pyim-process-create-word (pyim-process-get-select-result) t)
          (pyim-process-terminate))
      (pyim-process-run))))

;; 判断是否继续选词时，pyim 会看光标后有没有拼音；光标在开头时光标后会被误当成整串，
;; 选中整串后也会继续选词。光标在开头时只看本轮转换后还剩没剩拼音。
(defun my/pyim-process--multi-step-select-word-p (orig)
  "Like `pyim-process--multi-step-select-word-p', but correct at the beginning."
  (if (pyim-entered-with-entered-buffer (bobp))
      (and (not (pyim-process--select-char-in-word-p))
           (pyim-process--entered-to-be-translated)
           t)
    (funcall orig)))

;; M-b 最多退到第一个音节后面，不退到开头：光标在开头时 pyim 会转换整串，容易让人糊涂。
;; 光标已经在第一个音节后面（或在开头）时不移动，但仍要调用 `pyim-process-run'：
;; 选词框显示在 echo area 里，按键会把它清掉，每个命令都得重画一次，否则候选项会消失。
(defun my/pyim-backward-imelem (orig &optional search-forward)
  "Like `pyim-backward-imelem', but stop after the first syllable."
  (if search-forward
      (funcall orig search-forward)
    (let ((target (pyim-process-next-imelem-position 1))
          (first-end (pyim-process-next-imelem-position 1 t 1))
          (point (pyim-entered-with-entered-buffer (point))))
      ;; entered buffer 的开头总是 1
      (if (> target 1)
          (funcall orig)
        (when (< first-end point)
          (pyim-process-with-entered-buffer
            (goto-char first-end)))
        (pyim-process-run)))))

;; 选词框里显示光标后的拼音：pyim 的全拼会显示成「ni hao |shijie」，
;; 双拼却只显示光标前的部分，M-b 之后看不到后面还剩多少拼音。
;; 这里补上：光标在中间时显示「ni hk | ui jx」，光标在开头时学全拼显示「|ni hk ui jx」。
;; 光标后的部分用同一个函数转换（临时替换 imobjs），保证前后两段格式一致。
(defun my/pyim-page-preview-create-shuangpin (orig scheme &optional separator)
  "在双拼选词框的拼音预览中加上光标位置，并显示光标后的拼音。"
  (let ((point (pyim-entered-with-entered-buffer (point)))
        (before (funcall orig scheme separator)))
    (if (= point 1)
        (concat "|" before)
      (let ((after (pyim-entered-with-entered-buffer
                     (buffer-substring-no-properties (point) (point-max)))))
        (if (string-empty-p after)
            before
          (concat before " | "
                  (let ((pyim-process--imobjs (pyim-imobjs-create after scheme)))
                    (funcall orig scheme separator))))))))

;; 修复 pyim 光标处预览的剩余拼音：原实现用「已选结果 + 当前候选」的总长度去跳过
;; 音节，但 imobj 只对应本轮的拼音，连续选词时前几轮选的字也被算进去，导致剩余拼音
;; 显示不全（比如已选「你好」，本轮 shijie 选「是」，应显示「你好是jie」却只显示「你好是」）。
;; 这里改成只按当前候选的长度跳过。
(defun my/pyim-preview-string (orig scheme)
  "同 `pyim-preview-string'，但全拼/双拼下按当前候选长度计算剩余拼音。"
  (if (not (pyim-scheme-quanpin-p scheme))
      (funcall orig scheme)
    (let* ((candidates (pyim-process-get-candidates))
           (pos (min (pyim-process-word-position)
                     (1- (length candidates))))
           (candidate (or (nth pos candidates) ""))
           (rest (mapconcat
                  (lambda (py)
                    (concat (nth 0 py) (nth 1 py)))
                  (nthcdr (length candidate)
                          (pyim-process-get-first-imobj))
                  "'")))
      (pyim-process-magic-convert
       (concat (pyim-process-get-select-result) candidate rest)))))

;; pyim 会在当前 buffer 里按拼音前缀搜索词条（候选后标 (buf)），
;; 比如 bmli 会把 buffer 中的「变量」(bian-liang) 也找出来。
;; 这里只保留拼音与输入完全一致的词条（多音字任一读音匹配即可）。
;; 双拼方法内部会再以全拼方案调用一次本函数，过滤交给内层那次，外层直接返回。
(defun my/pyim-candidates-exact-buffer-words (orig imobjs scheme)
  "Filter buffer-searched words from ORIG to those whose pinyin match IMOBJS exactly."
  (if (pyim-scheme-shuangpin-p scheme)
      (funcall orig imobjs scheme)
    (my/pyim--exact-buffer-words (funcall orig imobjs scheme) imobjs)))

(defun my/pyim--exact-buffer-words (words imobjs)
  "只保留 WORDS 中拼音与 IMOBJS 完全一致的词条。"
  (let ((code (string-join (pyim-codes-create (car imobjs) (pyim-scheme-get 'quanpin)) "-")))
    (cl-remove-if-not
     (lambda (word) (member code (pyim-cstring-to-pinyin word nil "-" t)))
     words)))

;; pyim 的删词只清理个人词库缓存（icode2word 等），基础词库 basedict、
;; mine.pyim 以及 buffer 搜索出来的词条仍会出现在候选中。
;; 这里维护一份删词黑名单：删过的词从所有候选中过滤掉，并立即落盘。
;;
;; 只有手动删词才进黑名单：`pyim-delete-word'、`pyim-delete-last-word'、
;; `pyim-delete-words-in-file'。pyim 的触发键删词（「中文 + 数字 + -」再按触发键）
;; 容易误触发，只从个人词库删掉，不永久屏蔽。
(defvar my/pyim-blocked-words-file
  (expand-file-name "pyim/blocked-words.el" user-emacs-directory)
  "保存 pyim 删词黑名单的文件。")

(defvar my/pyim-blocked-words nil
  "pyim 删词黑名单（哈希表），首次使用时从文件加载。")

(defvar my/pyim--blocked-words-load-error nil
  "黑名单文件读取失败时的错误信息；非 nil 时拒绝保存，以免覆盖原文件。")


;; `defvar' 重新加载时不会重置已有的值；这里显式清空，修好文件后重新加载配置
;; （eval-buffer / load-file）就会重新读取黑名单，读取失败的标记也随之清除。
(setq my/pyim-blocked-words nil
      my/pyim--blocked-words-load-error nil)

(defvar my/pyim--blocking-delete nil
  "非 nil 时，`pyim-process-delete-word' 删掉的词会加入黑名单。
取值 `batch' 表示批量删词：只记入黑名单，等全部删完再统一保存。")

(defun my/pyim--read-blocked-words-file (file)
  "读取黑名单文件 FILE，返回词条列表；格式不对时报错。
文件是空的或只有注释时返回 nil。"
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    ;; 跳过空白和注释（要用 elisp 的语法表，; 才算注释）
    (with-syntax-table emacs-lisp-mode-syntax-table
      (forward-comment (buffer-size)))
    (let ((words (unless (eobp) (read (current-buffer)))))
      (unless (and (listp words) (cl-every #'stringp words))
        (error "内容不是字符串列表"))
      words)))

(defun my/pyim-blocked-words ()
  "返回黑名单哈希表，必要时从 `my/pyim-blocked-words-file' 加载。
文件不存在时是空表；文件存在但读取失败时也返回空表，但会警告并禁止保存。"
  (or my/pyim-blocked-words
      (let ((table (make-hash-table :test #'equal)))
        (when (file-exists-p my/pyim-blocked-words-file)
          (condition-case err
              (dolist (word (my/pyim--read-blocked-words-file my/pyim-blocked-words-file))
                (puthash word t table))
            (error
             (setq my/pyim--blocked-words-load-error err)
             (display-warning
              'pyim
              (format "读取删词黑名单 %s 失败：%s。本次运行期间不会保存黑名单，修复文件后重新加载配置。"
                      my/pyim-blocked-words-file (error-message-string err))
              :error))))
        (setq my/pyim-blocked-words table))))

(defun my/pyim-save-blocked-words ()
  "将黑名单写入 `my/pyim-blocked-words-file'。
先写临时文件再改名替换，避免写到一半的文件；读取失败过就不保存。"
  (my/pyim-blocked-words)
  (if my/pyim--blocked-words-load-error
      (display-warning
       'pyim
       (format "删词黑名单 %s 读取失败过，这次修改没有保存，以免覆盖原文件。"
               my/pyim-blocked-words-file)
       :error)
    (let* ((words (sort (hash-table-keys my/pyim-blocked-words) #'string<))
           (coding-system-for-write 'utf-8-unix)
           ;; 是符号链接时写到它指向的文件，不把链接换成普通文件
           (file (file-truename my/pyim-blocked-words-file))
           (tmp (make-temp-file (expand-file-name ".blocked-words-" (file-name-directory file))
                                nil ".tmp")))
      (unwind-protect
          (progn
            (with-temp-file tmp
              (insert ";; -*- coding: utf-8-unix; -*-\n;; pyim 删词黑名单，由 pkg-input.el 维护\n")
              (prin1 words (current-buffer))
              (insert "\n"))
            ;; 临时文件是 600 权限，改名前换成原文件的权限（新文件按默认权限）
            (set-file-modes tmp (or (file-modes file)
                                    (logand #o666 (default-file-modes))))
            (rename-file tmp file t))
        (when (file-exists-p tmp)
          (delete-file tmp))))))

(defun my/pyim-block-deleted-word (word)
  "`pyim-process-delete-word' 之后：立即保存个人词库；手动删词时还把 WORD 加入黑名单。
批量删词时两样都等全部删完再统一保存。"
  (when my/pyim--blocking-delete
    (puthash word t (my/pyim-blocked-words)))
  (unless (eq my/pyim--blocking-delete 'batch)
    (when my/pyim--blocking-delete
      (my/pyim-save-blocked-words))
    (pyim-process-save-dcaches t)))

(defun my/pyim--block-in-manual-delete (orig &rest args)
  "手动删词命令执行期间，删掉的词加入黑名单。"
  (let ((my/pyim--blocking-delete t))
    (apply orig args)))

(defun my/pyim--block-in-batch-delete (orig &rest args)
  "批量删词：删词期间只记入黑名单，全部删完后统一保存一次。"
  ;; 中途出错或按 C-g 时，已经删掉的词也要保存
  (unwind-protect
      (let ((my/pyim--blocking-delete 'batch))
        (apply orig args))
    (my/pyim-save-blocked-words)
    (pyim-process-save-dcaches t)))

(defun my/pyim-filter-blocked-words (orig &rest args)
  "从 ORIG 返回的候选中去掉黑名单里的词条。"
  (let ((words (apply orig args))
        (blocked (my/pyim-blocked-words)))
    (if (zerop (hash-table-count blocked))
        words
      (cl-remove-if (lambda (word) (gethash word blocked)) words))))

(defun my/pyim-filter-blocked-words-limit-time (orig imobjs scheme)
  "同 `my/pyim-filter-blocked-words'，但双拼时交给内层的全拼调用过滤，避免重复。"
  (if (pyim-scheme-shuangpin-p scheme)
      (funcall orig imobjs scheme)
    (my/pyim-filter-blocked-words orig imobjs scheme)))

(defun my/pyim-unblock-word (word)
  "把 WORD 从 pyim 删词黑名单中移除，让它重新出现在候选中。"
  (interactive
   (list (completing-read "恢复词条: " (hash-table-keys (my/pyim-blocked-words)) nil t)))
  (remhash word (my/pyim-blocked-words))
  (my/pyim-save-blocked-words)
  (unless my/pyim--blocked-words-load-error
    (message "已将词条 %S 移出黑名单。" word)))

;; pyim 选词上屏时会立刻把整段结果当成新词记入个人词库，误选的组合（比如「我县在」）
;; 也会被学进去。这里保留立即造词，但允许撤回：选词上屏后的 `my/pyim-create-word-undo-timeout'
;; 秒内，只看下一条命令，是删除类命令就把这次造词撤回，不是删除或超时都确认造词。
;; 撤回时恢复造词前这个词相关的词库条目，而不是删词：词以前就学过时，原来的词频和
;; 排序都还在，也不会进删词黑名单。
;;
;; 只影响选词上屏；手动造词（pyim-create-word-at-point 等）照旧立即生效、不能撤回。
;; 只支持默认的 pyim-dhashcache 词库后端，其他后端照常造词、不能撤回。
(defvar my/pyim-create-word-undo-timeout 2
  "选词造词后，多少秒内按删除键可以撤回这次造词。")

(defvar my/pyim-create-word-undo-commands
  '(delete-backward-char backward-delete-char backward-delete-char-untabify
    backward-kill-word kill-region undo undo-only vundo
    org-delete-backward-char)
  "选词后紧接着执行就会撤回造词的命令。")

(defvar my/pyim-create-word-undo-command-regexp
  "\\(?:backward-delete\\|delete-backward\\|backward-kill\\)"
  "命令名匹配这个正则时也算删除命令，覆盖各个模式自己的退格命令（如 ivy、paredit）。")

(defvar my/pyim--selecting-word nil
  "非 nil 时正在 `pyim-process-select-word' 里，造的词可以撤回。")

(defvar my/pyim--undo-snapshot nil
  "正在记录的造词快照：(WORD-ENTRIES . TABLE-ENTRIES)，见 `my/pyim--snapshot-entry'。")

(defvar my/pyim--pending-word nil
  "等待确认的造词：plist (:word :snapshot :buffer :timer :state :start :end)。
:state 为 `inserting' 时词条还在逐字插入 buffer，为 `waiting' 时等下一条命令。
:start、:end 是词条插入完成后它在 buffer 里的位置（marker），进入 `waiting' 时记录。")

(defconst my/pyim--undo-word-tables
  '(pyim-dhashcache-iword2count
    pyim-dhashcache-iword2count-log
    pyim-dhashcache-iword2priority)
  "以词条为键、造词时会修改的个人词库表。")

(defconst my/pyim--undo-recent-tables
  '(pyim-dhashcache-iword2count-recent-10-words
    pyim-dhashcache-iword2count-recent-50-words)
  "最近输入词条的计数表。造词会把别的词挤出去，表很小（最多 50 项），整张复制。")

(defun my/pyim--undo-supported-p ()
  (eq pyim-dcache-backend 'pyim-dhashcache))

(defun my/pyim--snapshot-entry (table-symbol key)
  "记下 TABLE-SYMBOL 里 KEY 的原值：(TABLE-SYMBOL KEY EXISTED VALUE)。"
  (let* ((table (symbol-value table-symbol))
         (missing (make-symbol "missing"))
         (value (if (hash-table-p table) (gethash key table missing) missing)))
    (list table-symbol key (not (eq value missing))
          (unless (eq value missing) (copy-tree value)))))

(defun my/pyim--record-entry (table-symbol key)
  "正在记录快照时，记下 TABLE-SYMBOL 里 KEY 的原值；同一个键只记第一次。"
  (when (and my/pyim--undo-snapshot
             (not (cl-find-if (lambda (e) (and (eq (nth 0 e) table-symbol)
                                               (equal (nth 1 e) key)))
                              (cdr my/pyim--undo-snapshot))))
    (push (my/pyim--snapshot-entry table-symbol key) (cdr my/pyim--undo-snapshot))))

(defun my/pyim--record-insert-word (word code &rest _)
  "`pyim-dcache-insert-word' 之前：记下 CODE 及其简码在个人词库里的原值。"
  (ignore word)
  (when my/pyim--undo-snapshot
    (my/pyim--record-entry 'pyim-dhashcache-icode2word code)
    (dolist (short (and (fboundp 'pyim-dhashcache--get-ishortcodes-ishortcodes)
                        (pyim-dhashcache--get-ishortcodes-ishortcodes code)))
      (my/pyim--record-entry 'pyim-dhashcache-ishortcode2word short))))

(defun my/pyim--restore-snapshot (snapshot)
  "把 SNAPSHOT 里记下的条目恢复到个人词库。"
  (pcase-let ((`(,word-state . ,entries) snapshot))
    (dolist (entry entries)
      (pcase-let ((`(,table-symbol ,key ,existed ,value) entry))
        (let ((table (symbol-value table-symbol)))
          (when (hash-table-p table)
            (if existed
                (puthash key value table)
              (remhash key table))))))
    (pcase-dolist (`(,symbol . ,value) word-state)
      (set symbol value))))

(defun my/pyim--confirm-pending-word ()
  "确认等待中的造词：不再监听，造词结果保留。"
  (when my/pyim--pending-word
    (let ((timer (plist-get my/pyim--pending-word :timer)))
      (when (timerp timer) (cancel-timer timer)))
    (dolist (key '(:start :end))
      (let ((marker (plist-get my/pyim--pending-word key)))
        (when (markerp marker) (set-marker marker nil))))
    (setq my/pyim--pending-word nil))
  (remove-hook 'post-command-hook #'my/pyim--watch-command-after-create))

(defun my/pyim--undo-pending-word ()
  "撤回等待中的造词。"
  (let ((word (plist-get my/pyim--pending-word :word))
        (snapshot (plist-get my/pyim--pending-word :snapshot)))
    (my/pyim--confirm-pending-word)
    (my/pyim--restore-snapshot snapshot)
    (message "已撤回造词：%s" word)))

(defun my/pyim--undo-command-p (command)
  (and (symbolp command)
       (or (memq command my/pyim-create-word-undo-commands)
           (string-match-p my/pyim-create-word-undo-command-regexp (symbol-name command)))))

(defun my/pyim--deleted-at-word-p ()
  "刚执行的删除是不是删在刚上屏的词上：这个词已经不完整了。
两个 marker 会随删除收缩：退格删掉词尾、撤销这次插入、剪切掉整个词时，
[:start, :end] 之间不再是原来的词；在 buffer 别处删除（哪怕紧挨着这个词）时，
这个词原样还在。"
  (let ((start (plist-get my/pyim--pending-word :start))
        (end (plist-get my/pyim--pending-word :end)))
    (and (markerp start) (markerp end)
         (eq (marker-buffer start) (current-buffer))
         (not (equal (buffer-substring-no-properties start end)
                     (plist-get my/pyim--pending-word :word))))))

(defun my/pyim--watch-command-after-create ()
  "`post-command-hook'：选词造词后看下一条命令，删除就撤回，否则确认。
词条上屏时每个字都是一条插入命令（剩下的字排在 `unread-post-input-method-events'），
要等这些插入命令都执行完，下一条命令才是用户真正按的键。
只有删到了刚上屏的词才撤回，在 buffer 别处删除（比如 C-w 剪切别的区域）不算。"
  (when my/pyim--pending-word
    (if (eq (plist-get my/pyim--pending-word :state) 'inserting)
        (unless unread-post-input-method-events
          ;; 最后一个字刚插入，光标就在词尾
          (let ((len (length (plist-get my/pyim--pending-word :word))))
            (plist-put my/pyim--pending-word :start
                       (copy-marker (max (point-min) (- (point) len))))
            (plist-put my/pyim--pending-word :end (copy-marker (point)))
            (plist-put my/pyim--pending-word :state 'waiting)))
      (if (and (eq (current-buffer) (plist-get my/pyim--pending-word :buffer))
               (my/pyim--undo-command-p this-command)
               (my/pyim--deleted-at-word-p))
          (my/pyim--undo-pending-word)
        (my/pyim--confirm-pending-word)))))

(defun my/pyim--select-word-with-undo (orig &rest args)
  "在 `pyim-process-select-word' 期间造的词可以撤回。"
  (let ((my/pyim--selecting-word t))
    (apply orig args)))

(defun my/pyim--create-word-with-undo (orig word &rest args)
  "选词期间造词：先确认上一个等待中的词，记下快照再造词，然后开始监听下一条命令。"
  (if (not (and my/pyim--selecting-word
                (my/pyim--undo-supported-p)
                (pyim-process--create-word-p word)))
      (apply orig word args)
    (my/pyim--confirm-pending-word)
    (let* ((word (substring-no-properties word))
           (word-state
            (cons (cons 'pyim-process--last-created-words
                        (copy-sequence pyim-process--last-created-words))
                  (mapcar (lambda (symbol)
                            (cons symbol (let ((table (symbol-value symbol)))
                                           (if (hash-table-p table)
                                               (copy-hash-table table)
                                             table))))
                          my/pyim--undo-recent-tables)))
           (my/pyim--undo-snapshot
            (cons word-state
                  (mapcar (lambda (symbol) (my/pyim--snapshot-entry symbol word))
                          my/pyim--undo-word-tables))))
      (prog1 (apply orig word args)
        (setq my/pyim--pending-word
              (list :word word
                    :snapshot my/pyim--undo-snapshot
                    :buffer (current-buffer)
                    :state 'inserting
                    :timer (run-with-timer my/pyim-create-word-undo-timeout nil
                                           #'my/pyim--confirm-pending-word)))
        (add-hook 'post-command-hook #'my/pyim--watch-command-after-create)))))

;; 基础词库：优先用雾凇拼音词库（8105 单字 + base + ext），没有时退回 pyim-basedict。
;;
;; pyim/rime-ice.pyim 不在仓库里（已加入 .gitignore），所以新机器 clone 下来后先用
;; basedict，开箱即可输入。执行 M-x my/pyim-use-rime-ice 会在后台运行
;; bin/rime-ice-to-pyim.py（只依赖 python3 标准库，从 GitHub 下载约 28 MB 词库并转换），
;; 成功后当前 Emacs 立即切到雾凇词库，之后启动时检测到文件存在也会自动使用它。
;; 想更新雾凇词库时，再执行一次这个命令即可。
;; 每个 daemon 各自切换：在一个 daemon 里执行命令，其他 daemon 要重启或各自执行一次。
(defvar my/pyim-rime-ice-file
  (expand-file-name "pyim/rime-ice.pyim" user-emacs-directory)
  "雾凇拼音转换出的 pyim 词库文件。")

(defvar my/pyim-rime-ice-script
  (expand-file-name "bin/rime-ice-to-pyim.py" user-emacs-directory)
  "把雾凇拼音词库转换成 pyim 词库的脚本。")

(defvar my/pyim--rime-ice-process nil
  "正在生成雾凇词库的进程。")

(defun my/pyim-enable-rime-ice ()
  "让 pyim 使用雾凇词库并停用 basedict（只改词库列表，不刷新缓存）。"
  (setq pyim-extra-dicts
        (seq-remove (lambda (dict) (equal (plist-get dict :name) "Basedict-elpa"))
                    pyim-extra-dicts))
  (add-to-list 'pyim-dicts `(:name "rime-ice" :file ,my/pyim-rime-ice-file) t))

(defun my/pyim-setup-dicts ()
  "雾凇词库存在就用它，否则退回 pyim-basedict。"
  (if (file-exists-p my/pyim-rime-ice-file)
      (my/pyim-enable-rime-ice)
    (require 'pyim-basedict)
    (pyim-basedict-enable)
    (message "pyim: 还没有雾凇词库，暂用 basedict；M-x my/pyim-use-rime-ice 生成并切换")))

(defun my/pyim--rime-ice-sentinel (proc _event)
  "生成雾凇词库的进程 PROC 结束后，成功就切换词库，失败就提示。"
  (when (memq (process-status proc) '(exit signal))
    (if (and (eq (process-status proc) 'exit)
             (zerop (process-exit-status proc)))
        (progn
          ;; pyim 还没加载时什么都不用做：加载时 `my/pyim-setup-dicts' 会选上雾凇词库
          (when (featurep 'pyim)
            (my/pyim-enable-rime-ice)
            (pyim-process-init-dcaches :force))
          (message "pyim: 雾凇词库已生成，词库缓存在后台重建，几秒后生效"))
      (message "pyim: 生成雾凇词库失败，仍使用原来的词库，详见 %s"
               (buffer-name (process-buffer proc))))))

(defun my/pyim-use-rime-ice ()
  "在后台生成（或更新）雾凇词库，成功后把 pyim 切换到雾凇词库。"
  (interactive)
  (when (process-live-p my/pyim--rime-ice-process)
    (user-error "雾凇词库正在生成中"))
  (let ((python (or (executable-find "python3") (user-error "找不到 python3")))
        (buffer (get-buffer-create "*rime-ice-to-pyim*")))
    (with-current-buffer buffer
      (erase-buffer))
    (setq my/pyim--rime-ice-process
          (make-process
           :name "rime-ice-to-pyim"
           :buffer buffer
           :command (list python "-I" my/pyim-rime-ice-script "-o" my/pyim-rime-ice-file)
           :sentinel #'my/pyim--rime-ice-sentinel))
    (message "pyim: 正在下载并生成雾凇词库，完成后自动切换……")))

;; 只负责安装，需要时由 `my/pyim-setup-dicts' 加载
(use-package pyim-basedict
  :defer t)

;; 输入法设置
(use-package pyim
  :commands pyim-convert-string-at-point
  :init
  ;; 设置使用拼音输入法；放在 :init 里，pyim 加载前第一次按 C-\ 也不会提示选择输入法
  (setq default-input-method "pyim")
  :custom
  ;; 个人词库；基础词库由 `my/pyim-setup-dicts' 添加
  (pyim-dicts `((:name "mine" :file ,(expand-file-name "pyim/mine.pyim" user-emacs-directory))))
  :config
  (my/pyim-setup-dicts)
  (advice-add 'pyim-process--select-word-in-next-step
              :override #'my/pyim-process--select-word-in-next-step)
  (advice-add 'pyim-process--multi-step-select-word-p
              :around #'my/pyim-process--multi-step-select-word-p)
  (advice-add 'pyim-backward-imelem :around #'my/pyim-backward-imelem)
  (cl-defmethod pyim-page-preview-create :around ((scheme pyim-scheme-shuangpin) &optional separator)
    (my/pyim-page-preview-create-shuangpin #'cl-call-next-method scheme separator))
  (advice-add 'pyim-preview-string :around #'my/pyim-preview-string)
  (advice-add 'pyim-candidates-create-limit-time
              :around #'my/pyim-candidates-exact-buffer-words)
  ;; 删词黑名单：手动删过的词不再出现在候选中；所有删词都立即保存词库缓存
  (advice-add 'pyim-process-delete-word :after #'my/pyim-block-deleted-word)
  (advice-add 'pyim-delete-word :around #'my/pyim--block-in-manual-delete)
  (advice-add 'pyim-delete-last-word :around #'my/pyim--block-in-manual-delete)
  (advice-add 'pyim-delete-words-in-file :around #'my/pyim--block-in-batch-delete)
  ;; 选词造词后 2 秒内按删除键可以撤回
  (advice-add 'pyim-process-select-word :around #'my/pyim--select-word-with-undo)
  (advice-add 'pyim-process-create-word :around #'my/pyim--create-word-with-undo)
  (advice-add 'pyim-dcache-insert-word :before #'my/pyim--record-insert-word)
  ;; 在生成候选的底层过滤，整句拼接和逐词确认的分词也不会用到被屏蔽的词；
  ;; 最终候选再过滤一次，挡住由单字拼出来、正好等于被屏蔽词的整句。
  (advice-add 'pyim-candidates--quanpin :around #'my/pyim-filter-blocked-words)
  (advice-add 'pyim-candidates-create :around #'my/pyim-filter-blocked-words)
  (advice-add 'pyim-candidates-create-limit-time :around #'my/pyim-filter-blocked-words-limit-time)
  ;; 使用微软双拼
  (setq pyim-default-scheme 'microsoft-shuangpin)
  ;; 设置不使用模糊拼音
  (setq pyim-pinyin-fuzzy-alist '())
  ;; 关闭联想词（前缀补全），避免 bmli 出现「变量」这类候选
  (setq pyim-enable-shortcode nil)
  ;; 设置光标颜色
  (setq pyim-indicator-list (list #'my/pyim-indicator-with-cursor-color #'pyim-indicator-with-modeline))
  ;; 所有 buffer 都关掉 pyim 时，pyim 会把光标恢复成「第一次启动时记下的颜色」；
  ;; 中途换过主题的话那是旧主题的颜色。改成恢复成当前主题的光标色。
  (advice-add 'pyim-indicator--revert-cursor-color :override
              #'my/pyim-revert-to-theme-cursor-color)
  ;; 设置 pyim 探针：只按光标前一个字符决定中英文，前面是中文就继续输入中文。
  ;; 不加 pyim-probe-program-mode：它会在代码区域强制英文，即使前面是中文
  (setq-default pyim-english-input-switch-functions
                '(my/pyim-probe-dynamic-english
                  pyim-probe-org-structure-template))
  (setq-default pyim-punctuation-half-width-functions
                '(pyim-probe-punctuation-line-beginning
                  pyim-probe-punctuation-after-punctuation))
  ;; 选词框显示5个候选词
  (setq pyim-page-length 5)
  ;; 百度输入法的云输入配置：会把输入的拼音发送到百度服务器，目前用不上，先注释掉
  ;; (setq pyim-cloudim 'baidu)
  ;; 设置选词框的绘制方式
  ;; (setq pyim-page-tooltip 'popup)
  (setq pyim-page-tooltip nil)
  ;; 指示弹窗只显示一行
  (setq pyim-page-style 'one-line)
  :bind
  ("M-j" . pyim-convert-string-at-point))

;; 在 swiper 中仍然可以输入中文，只不过换成了 M-i 这个快捷键
(with-eval-after-load 'ivy
  (define-key ivy-minibuffer-map (kbd "M-i") 'pyim-convert-string-at-point))

(provide 'pkg-input)
