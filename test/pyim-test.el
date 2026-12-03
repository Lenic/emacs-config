;; -*- lexical-binding: t -*-
;; config/pkg-input.el 里 pyim 定制逻辑的测试。
;;
;; 运行：
;;   /Applications/Emacs.app/Contents/MacOS/Emacs --batch -l test/pyim-test.el -f ert-run-tests-batch-and-exit
;;
;; 用一个很小的假词库代替真实词库，不读写 pyim/dcache，不会影响个人词库。
;; 方案固定为微软双拼：ni=ni hao=hk shi=ui jie=jx。

(require 'ert)
(require 'cl-lib)

(setq user-emacs-directory
      (file-name-as-directory
       (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
(package-initialize)
(require 'use-package)
(load (expand-file-name "config/pkg-input.el" user-emacs-directory) nil t)
(require 'pyim)

;;; 假词库

(defvar my/pyim-test-dict
  '(("ni-hao" "你好") ("shi-jie" "世界") ("ni" "你") ("hao" "好") ("shi" "是") ("jie" "接"))
  "编码（全拼，- 连接）到词条的映射，排在前面的是首选。")

(defun my/pyim-test--words (codes)
  "CODES 对应的词条。"
  (copy-sequence (cdr (assoc (string-join codes "-") my/pyim-test-dict))))

(defun my/pyim-test--first-word-codes (codes)
  "CODES 开头能组成的最长词条所占的编码数。"
  (or (cl-loop for n from (length codes) downto 1
               when (my/pyim-test--words (cl-subseq codes 0 n)) return n)
      1))

;; 只替换查词库这一步，pyim 自己的 `pyim-candidates-create' 照常用它拼整句。
;; depth 100：放在最内层，配置里的黑名单过滤（around）仍然包在外面生效
(advice-add 'pyim-candidates--quanpin :override
            (lambda (imobjs scheme &optional _fast)
              (let* ((codes (pyim-codes-create (car imobjs) scheme))
                     (n (my/pyim-test--first-word-codes codes)))
                ;; 开头最长的词在前（pyim 用第一个候选来拼整句），再加上首个编码的单字
                (delete-dups
                 (append (my/pyim-test--words (cl-subseq codes 0 n))
                         (my/pyim-test--words (list (car codes)))))))
            '((depth . 100)))

;; 不显示界面
(advice-add 'pyim-process-ui-refresh :override #'ignore)
(advice-add 'pyim-process--run-delay :override #'ignore)

;;; 工具

(defvar my/pyim-test-created nil "测试期间造过的词。")

;; 只记录造了哪些词，真正的造词照常执行，写进下面的测试用词库表。
;; depth -100：放在最外层，配置里的撤回 advice 包在里面照常生效。
(advice-add 'pyim-process-create-word :before
            (lambda (word &rest _) (push (substring-no-properties word) my/pyim-test-created))
            '((depth . -100)))

(defconst my/pyim-test-dcache-tables
  '(pyim-dhashcache-icode2word
    pyim-dhashcache-ishortcode2word
    pyim-dhashcache-iword2count
    pyim-dhashcache-iword2count-log
    pyim-dhashcache-iword2priority
    pyim-dhashcache-iword2count-recent-10-words
    pyim-dhashcache-iword2count-recent-50-words)
  "造词会修改的个人词库表。")

(defun my/pyim-test-reset-dcache ()
  "把个人词库表换成测试用的空表，不碰真实词库。"
  (setq pyim-dcache-backend 'pyim-dhashcache
        pyim-process--last-created-words nil)
  (dolist (symbol my/pyim-test-dcache-tables)
    (set symbol (make-hash-table :test #'equal))))

(defun my/pyim-test-dcache-dump ()
  "个人词库表和最近造词列表的内容，用来比较前后是否一致。"
  (cons (copy-sequence pyim-process--last-created-words)
        (mapcar (lambda (symbol)
                  (let (alist)
                    (maphash (lambda (k v) (push (cons k (copy-tree v)) alist))
                             (symbol-value symbol))
                    (cons symbol (sort alist (lambda (a b)
                                               (string< (format "%S" (car a))
                                                        (format "%S" (car b))))))))
                my/pyim-test-dcache-tables)))

(my/pyim-test-reset-dcache)

(defvar my/pyim-test-dir (make-temp-file "pyim-test-" t)
  "测试用临时目录，黑名单文件放在这里，不碰真实文件。")
(add-hook 'kill-emacs-hook (lambda () (delete-directory my/pyim-test-dir t)))

(setq my/pyim-blocked-words-file (expand-file-name "blocked-words.el" my/pyim-test-dir)
      my/pyim-blocked-words nil)

(defvar my/pyim-test-dcache-saves 0 "测试期间保存个人词库的次数。")
(defvar my/pyim-test-dcache-deleted nil "测试期间从个人词库删掉的词。")

;; 不碰真实的个人词库
(advice-add 'pyim-process-save-dcaches :override
            (lambda (&rest _) (cl-incf my/pyim-test-dcache-saves)))
(cl-defmethod pyim-dcache-delete-word (word &context ((pyim-dcache-backend) (eql pyim-dhashcache)))
  (push word my/pyim-test-dcache-deleted))

(defun my/pyim-test-reset-blocked (&optional content)
  "清空黑名单状态；CONTENT 非 nil 时先把它写进黑名单文件。"
  (setq my/pyim-blocked-words nil
        my/pyim--blocked-words-load-error nil
        my/pyim-test-dcache-saves 0
        my/pyim-test-dcache-deleted nil)
  (if content
      (with-temp-file my/pyim-blocked-words-file (insert content))
    (when (file-exists-p my/pyim-blocked-words-file)
      (delete-file my/pyim-blocked-words-file))))

(defun my/pyim-test-file-words ()
  "黑名单文件里的词条。"
  (my/pyim--read-blocked-words-file my/pyim-blocked-words-file))

(defun my/pyim-test-setup (entered point)
  "清空状态后输入 ENTERED，光标放在 POINT。"
  (setq pyim-default-scheme 'microsoft-shuangpin
        my/pyim-test-created nil)
  (my/pyim--confirm-pending-word)
  (my/pyim-test-reset-dcache)
  (pyim-process-terminate)
  (pyim-outcome-erase)
  (pyim-entered-with-entered-buffer
    (erase-buffer)
    (insert entered)
    (goto-char point))
  (pyim-process-run))

(defun my/pyim-test-select (word)
  "选择候选中的 WORD。"
  (let ((pos (cl-position word (pyim-process-get-candidates) :test #'equal)))
    (should pos)
    (pyim-process-plan-to-select-word pos)
    (pyim-process-select-word (pyim-scheme-current))))

(defun my/pyim-test-state ()
  "返回 (entered 光标位置 outcome)。"
  (list (pyim-entered-get)
        (pyim-entered-with-entered-buffer (point))
        (pyim-outcome-get)))

(defmacro my/pyim-test-with-temp (&rest body)
  (declare (indent 0))
  `(with-temp-buffer ,@body))

;;; P0：M-b / C-a 与连续选词

(ert-deftest my/pyim-test-backward-imelem-stops-after-first-syllable ()
  "M-b 最多退到第一个音节后面。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 9)
    (pyim-backward-imelem)
    (should (equal (my/pyim-test-state) '("nihkuijx" 7 nil)))
    (pyim-backward-imelem)
    (pyim-backward-imelem)
    (should (equal (my/pyim-test-state) '("nihkuijx" 3 nil)))
    (pyim-backward-imelem)
    (should (equal (my/pyim-test-state) '("nihkuijx" 3 nil)))))

(ert-deftest my/pyim-test-backward-imelem-refreshes-when-not-moving ()
  "光标已在第一个音节后面时按 M-b：光标不动，但仍要刷新选词框（原 bug：候选项消失）。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 3)
    (let ((runs 0))
      (cl-letf* ((orig-run (symbol-function 'pyim-process-run))
                 ((symbol-function 'pyim-process-run)
                  (lambda () (cl-incf runs) (funcall orig-run))))
        (pyim-backward-imelem))
      (should (equal (my/pyim-test-state) '("nihkuijx" 3 nil)))
      (should (= runs 1))
      (should (equal (pyim-process-get-candidates) '("你"))))))

(ert-deftest my/pyim-test-select-in-middle-keeps-rest ()
  "光标在中间选短词：光标前剩下的拼音留在光标前，光标后的保留。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 5)
    (my/pyim-test-select "你")
    (should (equal (my/pyim-test-state) '("hkuijx" 3 "你")))))

(ert-deftest my/pyim-test-select-before-point-then-next-word ()
  "光标前全部转换后，光标往后移一个词。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 5)
    (my/pyim-test-select "你好")
    (should (equal (my/pyim-test-state) '("uijx" 5 "你好")))))

(ert-deftest my/pyim-test-select-whole-at-beginning ()
  "光标在开头时选中整串：上屏、造词并结束，不重复上屏（原 bug：多出「世界」）。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 5)
    (my/pyim-test-select "你好")
    (pyim-beginning-of-line)
    (my/pyim-test-select "世界")
    (should (equal (my/pyim-test-state) '("" 1 "你好世界")))
    (should (equal my/pyim-test-created '("你好世界")))))

(ert-deftest my/pyim-test-select-short-at-beginning ()
  "光标在开头时选短词：只删掉已转换的部分（原 bug：拼音翻倍）。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 1)
    (my/pyim-test-select "你")
    (should (equal (my/pyim-test-state) '("hkuijx" 7 "你")))))

(ert-deftest my/pyim-test-select-all-then-finish ()
  "光标在末尾逐词选完：最后一次选完后结束并造整句。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 9)
    (my/pyim-test-select "你")
    (should (equal (my/pyim-test-state) '("hkuijx" 7 "你")))
    (my/pyim-test-select "好世界")
    (should (equal (my/pyim-test-state) '("" 1 "你好世界")))
    (should (equal my/pyim-test-created '("你好世界")))))

(ert-deftest my/pyim-test-reported-sequence ()
  "用户报告的操作：M-b 选词后再 M-b 选词，最后不多出词。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 9)
    (pyim-backward-imelem)
    (pyim-backward-imelem)
    (my/pyim-test-select "你好")
    (should (equal (my/pyim-test-state) '("uijx" 5 "你好")))
    (pyim-backward-imelem)
    (should (equal (my/pyim-test-state) '("uijx" 3 "你好")))
    (my/pyim-test-select "是")
    (should (equal (my/pyim-test-state) '("jx" 3 "你好是")))
    (my/pyim-test-select "接")
    (should (equal (my/pyim-test-state) '("" 1 "你好是接")))
    (should (equal my/pyim-test-created '("你好是接")))))

;;; 选词框与光标处预览

(ert-deftest my/pyim-test-page-preview-shows-rest ()
  "双拼选词框显示光标位置和光标后的拼音。"
  (my/pyim-test-with-temp
    (let ((page (lambda () (pyim-page-preview-create (pyim-scheme-current)))))
      (my/pyim-test-setup "nihkuijx" 9)
      (should (equal (funcall page) "ni hk ui jx"))
      (my/pyim-test-setup "nihkuijx" 5)
      (should (equal (funcall page) "ni hk | ui jx"))
      (my/pyim-test-setup "nihkuijx" 1)
      (should (equal (funcall page) "|ni hk ui jx")))))

(ert-deftest my/pyim-test-buffer-preview-rest-in-multi-step ()
  "连续选词时，光标处预览不会少显示剩余拼音。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "nihkuijx" 5)
    (my/pyim-test-select "你好")
    (pyim-process-with-entered-buffer (goto-char (point-max)))
    (pyim-process-run)
    (pyim-process-plan-to-select-word
     (cl-position "是" (pyim-process-get-candidates) :test #'equal))
    (should (equal (pyim-preview-string (pyim-scheme-current)) "你好是jie"))))

;;; P1：删词黑名单

(ert-deftest my/pyim-test-blocked-manual-delete ()
  "手动删词（选中区域 / 最近造的词）加入黑名单，并立即保存。"
  (my/pyim-test-reset-blocked)
  (with-temp-buffer
    (insert "倍绿")
    (transient-mark-mode 1)
    (set-mark (point-min))
    (goto-char (point-max))
    (activate-mark)
    (pyim-delete-word))
  (should (equal (my/pyim-test-file-words) '("倍绿")))
  (let ((pyim-process--last-created-words '("尼在")))
    (pyim-delete-last-word))
  (should (equal (my/pyim-test-file-words) '("倍绿" "尼在")))
  (should (= my/pyim-test-dcache-saves 2)))

(ert-deftest my/pyim-test-blocked-trigger-delete-not-blocked ()
  "触发键删词只从个人词库删，不进黑名单。"
  (my/pyim-test-reset-blocked)
  (with-temp-buffer
    (insert "我县在")
    (pyim-process-delete-word-at-point 2 t))
  (should (equal my/pyim-test-dcache-deleted '("县在")))
  ;; 个人词库立即保存，但不进黑名单
  (should (= my/pyim-test-dcache-saves 1))
  (should (zerop (hash-table-count (my/pyim-blocked-words))))
  (should-not (file-exists-p my/pyim-blocked-words-file)))

(ert-deftest my/pyim-test-blocked-batch-delete-saves-once ()
  "批量删词：全部进黑名单，但只保存一次。"
  (my/pyim-test-reset-blocked)
  (let ((file (expand-file-name "words.txt" my/pyim-test-dir))
        (writes 0))
    (with-temp-file file
      (insert ";;; -*- coding: utf-8-unix -*-\n倍绿\n尼在\n资源苏\n"))
    (cl-letf* ((orig (symbol-function 'my/pyim-save-blocked-words))
               ((symbol-function 'my/pyim-save-blocked-words)
                (lambda () (cl-incf writes) (funcall orig))))
      (pyim-delete-words-in-file file))
    (should (equal (my/pyim-test-file-words) '("倍绿" "尼在" "资源苏")))
    (should (= writes 1))
    (should (= my/pyim-test-dcache-saves 1))))

(ert-deftest my/pyim-test-blocked-bad-file-not-overwritten ()
  "黑名单文件损坏：警告、按空表处理，之后不保存，原文件不被覆盖。"
  (let ((bad ";; 损坏的文件\n(\"倍绿\" \"尼在\"\n"))
    (my/pyim-test-reset-blocked bad)
    (let ((warnings nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest args) (push args warnings))))
        (should (zerop (hash-table-count (my/pyim-blocked-words))))
        (should my/pyim--blocked-words-load-error)
        (let ((pyim-process--last-created-words '("我只前")))
          (pyim-delete-last-word)))
      (should (= (length warnings) 2)))
    (should (equal (with-temp-buffer
                     (insert-file-contents my/pyim-blocked-words-file)
                     (buffer-string))
                   bad))))

(ert-deftest my/pyim-test-blocked-missing-file-is-empty ()
  "黑名单文件不存在：空表，可以正常保存。"
  (my/pyim-test-reset-blocked)
  (should (zerop (hash-table-count (my/pyim-blocked-words))))
  (should-not my/pyim--blocked-words-load-error)
  (let ((pyim-process--last-created-words '("尼的")))
    (pyim-delete-last-word))
  (should (equal (my/pyim-test-file-words) '("尼的")))
  ;; 临时文件已经改名，不留残余
  (should (equal (directory-files my/pyim-test-dir nil "\\.tmp\\'") nil)))

(ert-deftest my/pyim-test-blocked-filtered-from-sentence-and-segment ()
  "被屏蔽的词不出现在整句候选里，也不参与逐词确认的分词。"
  (my/pyim-test-reset-blocked)
  (let ((my/pyim-test-dict (cons '("ni-hao" "你好" "拟好") my/pyim-test-dict)))
    (with-temp-buffer
      (my/pyim-test-setup "nihkuijx" 9)
      (should (equal (car (pyim-process-get-candidates)) "你好世界"))
      (puthash "你好" t (my/pyim-blocked-words))
      (pyim-process-run)
      ;; 整句改由下一个词「拟好」拼成，候选里也没有「你好」
      (should (equal (car (pyim-process-get-candidates)) "拟好世界"))
      (should-not (member "你好" (pyim-process-get-candidates)))))
  (my/pyim-test-reset-blocked))

;;; P2：立即造词，2 秒内按删除键撤回

(defun my/pyim-test-command (command &optional pending-chars)
  "模拟命令循环执行完 COMMAND；PENDING-CHARS 是词条还没插入的字。"
  (let ((this-command command)
        (unread-post-input-method-events pending-chars))
    (run-hooks 'post-command-hook)))

(defun my/pyim-test-select-and-insert (entered word)
  "输入 ENTERED 并选中 WORD，然后模拟词条逐字插入 buffer。"
  (pyim-entered-with-entered-buffer (erase-buffer) (insert entered))
  (pyim-outcome-erase)
  (pyim-process-run)
  (my/pyim-test-select word)
  (let ((chars (string-to-list word)))
    (while chars
      (insert (car chars))
      (my/pyim-test-command 'self-insert-command (cdr chars))
      (setq chars (cdr chars)))))

(defun my/pyim-test-backspace (&optional command)
  "模拟按退格：删掉光标前一个字，再跑 COMMAND（默认 `delete-backward-char'）的命令钩子。"
  (delete-char -1)
  (let ((inhibit-message t))
    (my/pyim-test-command (or command 'delete-backward-char))))

(ert-deftest my/pyim-test-undo-new-word ()
  "造新词后紧接着按退格：词库恢复原样，并提示。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (let ((before (my/pyim-test-dcache-dump)))
      (my/pyim-test-select-and-insert "nihkuijx" "你好世界")
      (should (equal my/pyim-test-created '("你好世界")))
      (should-not (equal (my/pyim-test-dcache-dump) before))
      (my/pyim-test-backspace)
      (should (equal (buffer-string) "你好世"))
      (should (equal (my/pyim-test-dcache-dump) before))
      (should (with-current-buffer (messages-buffer)
                (save-excursion
                  (goto-char (point-max))
                  (forward-line -1)
                  (looking-at-p "已撤回造词：你好世界$"))))
      (should-not my/pyim--pending-word)
      (should-not (memq #'my/pyim--watch-command-after-create post-command-hook)))))

(ert-deftest my/pyim-test-undo-existing-word-keeps-history ()
  "已经学过的词再选一次后撤回：恢复到第二次造词前，词不会被删掉。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (my/pyim-test-select-and-insert "nihk" "你好")
    (my/pyim-test-command 'next-line)
    (let ((after-first (my/pyim-test-dcache-dump)))
      (should (member "你好" (gethash "ni-hao" pyim-dhashcache-icode2word)))
      (my/pyim-test-select-and-insert "nihk" "你好")
      (should-not (equal (my/pyim-test-dcache-dump) after-first))
      (my/pyim-test-backspace 'backward-delete-char-untabify)
      (should (equal (my/pyim-test-dcache-dump) after-first))
      (should (member "你好" (gethash "ni-hao" pyim-dhashcache-icode2word))))))

(ert-deftest my/pyim-test-undo-confirm-on-other-command ()
  "下一条命令不是删除：确认造词，之后再删除也不撤回。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (my/pyim-test-select-and-insert "nihk" "你好")
    (let ((after (my/pyim-test-dcache-dump)))
      (my/pyim-test-command 'forward-char)
      (should-not my/pyim--pending-word)
      (my/pyim-test-backspace)
      (should (equal (my/pyim-test-dcache-dump) after)))))

(ert-deftest my/pyim-test-undo-confirm-on-timeout ()
  "超时没有按键：确认造词。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (my/pyim-test-select-and-insert "nihk" "你好")
    (let ((after (my/pyim-test-dcache-dump))
          (timer (plist-get my/pyim--pending-word :timer)))
      (should (timerp timer))
      ;; 定时器设在 2 秒后
      (should (time-less-p (timer--time timer)
                           (time-add nil (1+ my/pyim-create-word-undo-timeout))))
      (should (time-less-p (time-add nil (1- my/pyim-create-word-undo-timeout))
                           (timer--time timer)))
      (timer-event-handler timer)
      (should-not my/pyim--pending-word)
      (my/pyim-test-backspace)
      (should (equal (my/pyim-test-dcache-dump) after)))))

(ert-deftest my/pyim-test-undo-only-latest-word ()
  "连续造两个词再按删除：只撤回第二个。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (my/pyim-test-select-and-insert "nihk" "你好")
    (let ((after-first (my/pyim-test-dcache-dump)))
      (my/pyim-test-select-and-insert "uijx" "世界")
      (my/pyim-test-backspace)
      (should (equal (my/pyim-test-dcache-dump) after-first)))))

(ert-deftest my/pyim-test-undo-not-when-deleting-elsewhere ()
  "2 秒内在 buffer 别处删除（C-w 剪切别的区域，哪怕紧挨着这个词）：不撤回，确认造词。"
  (dolist (region '(after before))
    (my/pyim-test-with-temp
      (my/pyim-test-setup "" 1)
      (insert "前面的文字")
      (save-excursion (insert "后面的文字"))
      (my/pyim-test-select-and-insert "nihk" "你好")
      (let ((after (my/pyim-test-dcache-dump))
            (word-end (point)))
        ;; C-w：光标停在词尾，mark 在词后面或前面的文字那头，剪切的是那段文字
        (if (eq region 'after)
            (kill-region word-end (point-max))
          (kill-region (point-min) (- word-end 2)))
        (my/pyim-test-command 'kill-region)
        (should (string-match-p "你好" (buffer-string)))
        (should-not my/pyim--pending-word)
        (should (equal (my/pyim-test-dcache-dump) after))))))

(ert-deftest my/pyim-test-undo-when-killing-word ()
  "2 秒内 C-w 剪切掉的区域包含这个词：撤回造词。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (insert "前文")
    (let ((before (my/pyim-test-dcache-dump)))
      (my/pyim-test-select-and-insert "nihk" "你好")
      (kill-region (point-min) (point))
      (let ((inhibit-message t))
        (my/pyim-test-command 'kill-region))
      (should (equal (my/pyim-test-dcache-dump) before)))))

(ert-deftest my/pyim-test-undo-when-undoing-insertion ()
  "2 秒内用 undo 撤销这次插入（整个词被删掉）：撤回造词。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (insert "前文")
    (let ((before (my/pyim-test-dcache-dump)))
      (my/pyim-test-select-and-insert "nihk" "你好")
      (delete-region (- (point) 2) (point))
      (let ((inhibit-message t))
        (my/pyim-test-command 'undo))
      (should (equal (buffer-string) "前文"))
      (should (equal (my/pyim-test-dcache-dump) before)))))

(ert-deftest my/pyim-test-undo-not-during-insertion ()
  "词条还在逐字插入时不判断；插入完后的第一条命令才算。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (pyim-entered-with-entered-buffer (erase-buffer) (insert "nihk"))
    (pyim-process-run)
    (my/pyim-test-select "你好")
    (my/pyim-test-command 'self-insert-command '(?好))
    (should (eq (plist-get my/pyim--pending-word :state) 'inserting))
    (my/pyim-test-command 'self-insert-command)
    (should (eq (plist-get my/pyim--pending-word :state) 'waiting))))

(ert-deftest my/pyim-test-undo-command-matching ()
  "删除命令的判断：列表里的命令和名字像退格的命令算，其他不算。"
  (dolist (command '(delete-backward-char backward-kill-word kill-region undo
                     org-delete-backward-char ivy-backward-delete-char
                     paredit-backward-delete))
    (should (my/pyim--undo-command-p command)))
  (dolist (command '(self-insert-command forward-char delete-char exit-minibuffer
                     isearch-delete-char newline))
    (should-not (my/pyim--undo-command-p command))))

(ert-deftest my/pyim-test-undo-manual-create-not-watched ()
  "不是选词时造的词（手动造词）不监听，不能撤回。"
  (my/pyim-test-with-temp
    (my/pyim-test-setup "" 1)
    (pyim-process-create-word "你好" t)
    (should-not my/pyim--pending-word)
    (should (member "你好" (gethash "ni-hao" pyim-dhashcache-icode2word)))))

;;; code review 修复：黑名单

(ert-deftest my/pyim-test-blocked-empty-file-is-empty ()
  "黑名单文件是空的或只有注释：当作空表，不算读取失败，可以正常保存。"
  (dolist (content '("" ";; 只有注释\n" "\n  \n"))
    (my/pyim-test-reset-blocked content)
    (should (zerop (hash-table-count (my/pyim-blocked-words))))
    (should-not my/pyim--blocked-words-load-error))
  (let ((pyim-process--last-created-words '("倍绿")))
    (pyim-delete-last-word))
  (should (equal (my/pyim-test-file-words) '("倍绿"))))

(ert-deftest my/pyim-test-blocked-reload-config-clears-error ()
  "黑名单文件读取失败后，修好文件并重新加载配置：重新读取，并恢复保存。"
  (my/pyim-test-reset-blocked "(\"倍绿\"\n")
  (cl-letf (((symbol-function 'display-warning) #'ignore))
    (my/pyim-blocked-words))
  (should my/pyim--blocked-words-load-error)
  (with-temp-file my/pyim-blocked-words-file (insert "(\"倍绿\")\n"))
  (load (expand-file-name "config/pkg-input.el" user-emacs-directory) nil t)
  (should-not my/pyim--blocked-words-load-error)
  (should (gethash "倍绿" (my/pyim-blocked-words)))
  (let ((pyim-process--last-created-words '("尼在")))
    (pyim-delete-last-word))
  (should (equal (my/pyim-test-file-words) '("倍绿" "尼在"))))

(ert-deftest my/pyim-test-blocked-save-keeps-mode-and-symlink ()
  "保存黑名单：保留原文件权限；是符号链接时写到它指向的文件，链接不被替换。"
  (my/pyim-test-reset-blocked "(\"倍绿\")\n")
  (set-file-modes my/pyim-blocked-words-file #o644)
  (my/pyim-save-blocked-words)
  (should (= (file-modes my/pyim-blocked-words-file) #o644))
  (let* ((real my/pyim-blocked-words-file)
         (link (expand-file-name "blocked-link.el" my/pyim-test-dir))
         (my/pyim-blocked-words-file link))
    (make-symbolic-link real link t)
    (setq my/pyim-blocked-words nil)
    (let ((pyim-process--last-created-words '("尼在")))
      (pyim-delete-last-word))
    (should (file-symlink-p link))
    (should (equal (my/pyim--read-blocked-words-file real) '("倍绿" "尼在")))
    (should (= (file-modes real) #o644))
    (delete-file link))
  (my/pyim-test-reset-blocked))

(ert-deftest my/pyim-test-blocked-batch-delete-saves-on-error ()
  "批量删词中途出错：已经删掉的词也会保存。"
  (my/pyim-test-reset-blocked)
  (let ((file (expand-file-name "words-err.txt" my/pyim-test-dir)))
    (with-temp-file file
      (insert ";;; -*- coding: utf-8-unix -*-\n倍绿\n尼在\n"))
    (cl-letf* ((orig (symbol-function 'pyim-process-delete-word))
               ((symbol-function 'pyim-process-delete-word)
                (lambda (word)
                  (funcall orig word)
                  (when (equal word "尼在") (error "模拟中途出错")))))
      (should-error (pyim-delete-words-in-file file)))
    (should (equal (my/pyim-test-file-words) '("倍绿" "尼在")))
    (should (= my/pyim-test-dcache-saves 1))))

;;; 光标颜色：主题色 = 没开 pyim，蓝色 = 开着 pyim 输入英文，绿色 = 开着 pyim 输入中文

(defmacro my/pyim-test-with-cursor-colors (var &rest body)
  "执行 BODY，把期间 `set-cursor-color' 设置的颜色依次收集到 VAR（最近的在前）。"
  (declare (indent 1))
  `(let ((,var nil)
         (orig-cursor-bg (face-background 'cursor nil t)))
     (unwind-protect
         (cl-letf (((symbol-function 'set-cursor-color)
                    (lambda (color) (push color ,var))))
           ,@body)
       (set-face-background 'cursor orig-cursor-bg))))

(ert-deftest my/pyim-test-cursor-color-indicator ()
  "指示器：开着 pyim 时中文绿色、英文蓝色；当前 buffer 没开 pyim 时用主题色。"
  (my/pyim-test-with-cursor-colors colors
    (set-face-background 'cursor "#FFFFEF")
    (my/pyim-indicator-with-cursor-color "pyim" t)
    (my/pyim-indicator-with-cursor-color "pyim" nil)
    (my/pyim-indicator-with-cursor-color nil nil)
    (my/pyim-indicator-with-cursor-color "japanese" t)
    (should (equal (reverse colors)
                   (list my/pyim-cursor-color-chinese my/pyim-cursor-color-english
                         "#FFFFEF" "#FFFFEF")))))

(ert-deftest my/pyim-test-cursor-color-revert-to-theme ()
  "所有 buffer 都关掉 pyim：光标恢复成当前主题的光标色；中途换主题后恢复成新主题的颜色。"
  (my/pyim-test-with-cursor-colors colors
    (let ((pyim-indicator-use-post-command-hook t))
      (set-face-background 'cursor "#FFFFEF")
      (pyim-indicator--start-daemon)
      ;; 模拟中途换了主题
      (set-face-background 'cursor "#ABCDEF")
      (pyim-indicator--stop-daemon))
    (should (equal colors '("#ABCDEF")))))

(ert-deftest my/pyim-test-cursor-color-terminal-default-is-theme ()
  "pkg-terminal.el 的终端默认光标色就是当前主题的光标色。"
  ;; 只取出这一个函数：整个 pkg-terminal.el 会给 suspend-tty 等原语加 advice，
  ;; batch 下会触发 native 编译，这台机器上编译不了
  (with-temp-buffer
    (insert-file-contents (expand-file-name "config/pkg-terminal.el" user-emacs-directory))
    (re-search-forward "^(defun my/term--default-cursor-color")
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t))
  (my/pyim-test-with-cursor-colors _colors
    (set-face-background 'cursor "#FFFFEF")
    (should (equal (my/term--default-cursor-color) "#FFFFEF"))
    (set-face-background 'cursor "#ABCDEF")
    (should (equal (my/term--default-cursor-color (frame-terminal)) "#ABCDEF"))))

(provide 'pyim-test)
