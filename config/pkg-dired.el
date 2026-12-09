;; -*- lexical-binding: t -*-

(use-package dired
  :commands dired
  :ensure nil
  :custom
  (dired-kill-when-opening-new-dired-buffer t)
  ;; 设置 Dired 模式显示方式：增加文件大小的可读性
  (dired-listing-switches "-alh")
  ;; macOS 自带的 ls 不支持 --group-directories-first，改用 Emacs 内置的 ls-lisp
  ;; 生成列表（不调用系统的 ls），按名称排序且目录排在文件前面。dired 和侧边栏都生效
  (ls-lisp-use-insert-directory-program nil)
  (ls-lisp-dirs-first t)
  :config
  (require 'ls-lisp))

;; 为 t 时表示正在生成侧边栏的 dired buffer，见下面 dired-sidebar 的 :config
(defvar my/dired-sidebar--creating nil)
;; 侧边栏顶部显示路径的 overlay
(defvar-local my/dired-sidebar--header-ov nil)
(defvar dired-omit-mode)

;; 侧边栏里 TAB 展开/折叠子目录用的是 dired-subtree（dired-sidebar 检测到它才会启用）
(use-package dired-subtree
  :defer t)

;; dired-sidebar 只用于侧边栏。它是 dired-mode 派生出来的独立 major mode，
;; 不会改动普通的 dired，M-x dired 以及从侧边栏按 o 打开的目录仍然是普通的 dired
(use-package dired-sidebar
  :commands (dired-sidebar-toggle-sidebar dired-sidebar-show-sidebar)
  :custom
  ;; 侧边栏固定在右侧（neotree 默认在左侧，两者可以同时打开）
  (dired-sidebar-display-alist '((side . right) (slot . 0)))
  ;; 侧边栏宽度；和 neotree 一样可以用鼠标调整宽度
  (dired-sidebar-width 35)
  (dired-sidebar-window-fixed nil)
  ;; 用 +/- 表示目录的折叠/展开状态，不需要图标字体
  (dired-sidebar-theme 'ascii)
  ;; C-x 1 时保留侧边栏
  (dired-sidebar-no-delete-other-windows t)
  ;; 进入子目录、返回上级目录时复用同一个 buffer，不留下一堆侧边栏 buffer
  (dired-sidebar-use-one-instance t)
  ;; 切换项目时不自动刷新侧边栏，需要时用 my/find-in-dired-sidebar
  (dired-sidebar-refresh-on-project-switch nil)
  ;; global-auto-revert-mode 不处理 dired 这类非文件 buffer，用不到这个定时器
  (dired-sidebar-delay-auto-revert-updates nil)
  :config
  ;; 和 neotree（" *NeoTree*"）一样，侧边栏 buffer 名以空格开头。Emacs 把这类 buffer 当作
  ;; 内部 buffer：关闭 buffer 后挑下一个 buffer 时不会选中它（包括 kill-buffer 在 C 代码里的
  ;; 后备选择），C-x b、C-x k、ivy 等候选列表里也不显示它
  (advice-add 'dired-sidebar-buffer-name :filter-return
              (lambda (name) (concat " " name))
              '((name . my/dired-sidebar-hidden-buffer-name)))
  ;; 但 font-lock-mode 不会在空格开头的 buffer 里开启，dired 的颜色全靠它，
  ;; 所以侧边栏里要开启 font-lock 时绕过这条规则
  (advice-add 'font-lock-mode :after
              (lambda (&optional arg)
                (when (and (derived-mode-p 'dired-sidebar-mode)
                           (not font-lock-mode)
                           (or (null arg) (eq arg t) (and (numberp arg) (> arg 0))))
                  (setq font-lock-mode t)
                  (funcall font-lock-function t)))
              '((name . my/dired-sidebar-font-lock)))

  (keymap-set dired-sidebar-mode-map "<backtab>" #'dired-subtree-up)              ; 跳到所在子树的父目录
  (keymap-set dired-sidebar-mode-map "o" #'my/dired-sidebar-open-in-main-window) ; 在主窗口里打开
  ;; 新建、重命名、复制、删除，按键和 neotree 一致，见 my/dired-sidebar-create 上面的说明
  (keymap-set dired-sidebar-mode-map "C-c C-n" #'my/dired-sidebar-create)
  (keymap-set dired-sidebar-mode-map "C-c C-r" #'my/dired-sidebar-rename)
  (keymap-set dired-sidebar-mode-map "C-c C-p" #'my/dired-sidebar-copy)
  (keymap-set dired-sidebar-mode-map "C-c C-d" #'my/dired-sidebar-delete)

  ;; 生成侧边栏用的 dired buffer 时：
  ;; - 用 -A 列出文件，不显示 . 和 ..。dired-sidebar-mode 会重新调用 dired-mode，
  ;;   dired-mode 又会按 dired-listing-switches 重设 dired-actual-switches，所以它也要包进来；
  ;;   之后 revert 时沿用 buffer 自己的 dired-actual-switches
  ;; - 不复用已经打开的普通 dired buffer。dired-noselect 会先在 dired-buffers 里找同一目录的
  ;;   buffer，找到时 dired-sidebar 会把它改名并转成侧边栏，普通 dired 就被“偷”走了
  (defun my/dired-sidebar--fresh-listing (orig &rest args)
    (let ((dired-listing-switches "-Alh")
          (my/dired-sidebar--creating t))
      (apply orig args)))
  (dolist (fn '(dired-sidebar-get-or-create-buffer
                dired-sidebar-find-file
                dired-sidebar-up-directory
                dired-sidebar-mode))
    (advice-add fn :around #'my/dired-sidebar--fresh-listing))
  (advice-add 'dired-noselect :around
              (lambda (orig &rest args)
                (if my/dired-sidebar--creating
                    (let ((my/dired-sidebar--creating nil)
                          (dired-buffers nil))
                      (apply orig args))
                  (apply orig args)))
              '((name . my/dired-sidebar-skip-dired-buffers)))

  ;; 侧边栏切换到别的目录后，旧的侧边栏 buffer 没有用了，关掉它们
  (advice-add 'dired-sidebar-show-sidebar :after
              (lambda (&rest _)
                (dolist (buf (buffer-list))
                  (when (and (eq (buffer-local-value 'major-mode buf) 'dired-sidebar-mode)
                             (not (get-buffer-window buf t)))
                    (kill-buffer buf))))
              '((name . my/dired-sidebar-kill-hidden)))

  ;; 和 neotree 一样默认隐藏以 . 开头的文件，用 dired-x 的 C-x M-o（dired-omit-mode）切换。
  ;; 展开子目录后 dired-sidebar 会重新应用隐藏规则，子目录和顶层保持一致
  (defun my/dired-sidebar-setup-omit ()
    (setq-local dired-omit-files "\\`\\."
                ;; dired-omit-mode 默认还会隐藏 .elc 等扩展名，neotree 不隐藏，这里也不隐藏
                dired-omit-extensions nil
                dired-omit-verbose nil)
    (dired-omit-mode 1)
    ;; 刷新（revert）时 dired-subtree 在隐藏规则执行之后才把展开的子目录插回来，
    ;; 子目录里的 . 开头文件会重新出现，这里在最后再执行一次隐藏
    (add-hook 'dired-after-readin-hook
              (lambda ()
                (when dired-omit-mode
                  (let ((inhibit-message t)) (dired-omit-expunge))))
              90 t))
  (add-hook 'dired-sidebar-mode-hook #'my/dired-sidebar-setup-omit)

  ;; 打开文件时用 my/dired-sidebar--main-window 选窗口（dired-sidebar 默认用
  ;; get-mru-window，可能选到 neotree 窗口）。找不到时保持 dired-sidebar 的默认行为。
  ;; 加 C-u 或按 C-o 时仍然用 ace-window 选窗口
  (advice-add 'dired-sidebar-find-file :around
              (lambda (orig &rest args)
                (let ((mru (symbol-function 'get-mru-window)))
                  (cl-letf (((symbol-function 'get-mru-window)
                             (lambda (&rest a)
                               (or (my/dired-sidebar--main-window) (apply mru a)))))
                    (apply orig args))))
              '((name . my/dired-sidebar-main-window)))

  ;; dired 的表头行（"  /path/to/dir:" 以及 total 行）用 overlay 显示成一行缩写后的路径。
  ;; 路径太长时只保留末尾部分，前面用 … 代替。
  ;; 目录在 C-u my/dired-sidebar-switch-dir 打开的 worktree 里时，
  ;; 路径前面加上 worktree 当前的分支名或 commit 短 hash，和项目本身的目录区分开
  (defun my/dired-sidebar-show-dir-header ()
    (when (overlayp my/dired-sidebar--header-ov)
      (delete-overlay my/dired-sidebar--header-ov))
    (save-excursion
      (goto-char (point-min))
      (forward-line 1)
      (when (looking-at-p "^ *total ")
        (forward-line 1))
      (let* ((path (abbreviate-file-name default-directory))
             (commit (my/dired-sidebar--worktree-commit default-directory))
             (tag (if commit (propertize (format "[%s] " commit) 'face 'warning) ""))
             (max (- dired-sidebar-width 2 (string-width tag)))
             (ov (make-overlay (point-min) (point))))
        (when (> (string-width path) max)
          (setq path (concat "…" (truncate-string-to-width
                                  path (string-width path)
                                  (- (string-width path) (1- max))))))
        (overlay-put ov 'display
                     (concat " " tag (propertize path 'face 'dired-directory) "\n"))
        (setq my/dired-sidebar--header-ov ov))))
  (add-hook 'dired-sidebar-mode-hook
            (lambda ()
              (add-hook 'dired-after-readin-hook #'my/dired-sidebar-show-dir-header 90 t)
              (my/dired-sidebar-show-dir-header)))

  ;; ace-window 在窗口左上角放标记时会 move-to-window-line 0 再 recenter 0。point
  ;; 不能停在上面那行路径的 display 文本里，会落到第一个文件行，recenter 后侧边栏
  ;; 就往下滚了一行，路径被滚出窗口。这里放完标记后恢复侧边栏窗口原来的起始位置
  (defun my/aw-keep-sidebar-window-start (orig path leaf)
    (let* ((win (cdr leaf))
           (ws (and (eq (buffer-local-value 'major-mode (window-buffer win))
                        'dired-sidebar-mode)
                    (window-start win))))
      (prog1 (funcall orig path leaf)
        (when ws (set-window-start win ws t)))))
  (with-eval-after-load 'ace-window
    (advice-add 'aw--lead-overlay :around #'my/aw-keep-sidebar-window-start))

  ;; avy-goto-line 收集候选行时，表头（现在显示为路径）会被当成一行候选，这里去掉它；
  ;; 同时如果第一个文件行因为表头 overlay 被跳过，把它补回候选列表
  (defun my/avy-sidebar-add-first-line (orig &optional arg beg end bottom-up)
    ;; 先统一成从上到下的顺序，最后再按 bottom-up 反转
    (let* ((cands (funcall orig arg beg end nil))
           (wins (delete-dups (mapcar #'cdr cands))))
      (dolist (win wins)
        (with-current-buffer (window-buffer win)
          (when-let* (((overlayp my/dired-sidebar--header-ov))
                      (pos (overlay-end my/dired-sidebar--header-ov)))
            (setq cands (seq-remove (lambda (c)
                                      (and (eq (cdr c) win) (< (car c) pos)))
                                    cands))
            (when (and (<= (or beg (window-start win)) pos)
                       (< pos (or end (window-end win t)))
                       (not (invisible-p pos))
                       (not (member (cons pos win) cands)))
              (push (cons pos win) cands)))))
      ;; 按窗口顺序、位置重新排序，bottom-up 时整体反转，和 avy 原本的顺序一致
      (setq cands (sort cands
                        (lambda (a b)
                          (let ((ia (seq-position wins (cdr a)))
                                (ib (seq-position wins (cdr b))))
                            (if (= ia ib) (< (car a) (car b)) (< ia ib))))))
      (if bottom-up (nreverse cands) cands)))
  (with-eval-after-load 'avy
    (advice-add 'avy--line-cands :around #'my/avy-sidebar-add-first-line)))

;; 和 neotree 一样，打开文件时选择最近使用过的普通窗口：跳过侧边栏窗口、
;; 专用（dedicated）窗口和 neotree 窗口。找不到时返回 nil
(defun my/dired-sidebar--main-window ()
  (when-let* ((wins (seq-remove
                     (lambda (w)
                       (or (window-parameter w 'window-side)
                           (window-dedicated-p w)
                           (with-current-buffer (window-buffer w)
                             (derived-mode-p 'neotree-mode))))
                     (window-list nil 'nomini))))
    (car (sort wins (lambda (a b)
                      (> (window-use-time a) (window-use-time b)))))))

;; 在侧边栏里按 o：选中主窗口，目录用普通的 dired 打开，文件直接打开。
;; 没有主窗口时退回 dired 默认的 dired-find-file-other-window
(defun my/dired-sidebar-open-in-main-window ()
  "在主窗口里打开侧边栏当前行的文件或目录。"
  (interactive)
  (let ((file (dired-get-file-for-visit))
        (win (my/dired-sidebar--main-window)))
    (if (not win)
        (dired-find-file-other-window)
      (select-window win)
      (if (file-directory-p file)
          (dired file)
        (find-file file)))))

;; 侧边栏里用 TAB 展开的子目录（dired-subtree）不是 dired 的 subdir，dired 自带的新建、重命名
;; 等命令默认目录始终是顶层目录，新条目也只会加在顶层。下面这组命令按光标所在行操作，
;; 按键和 neotree 一致：C-c C-n 新建、C-c C-r 重命名、C-c C-p 复制、C-c C-d 删除。
;; 操作完成后刷新侧边栏（已展开的子目录保持展开），光标移到新条目上

;; 新建的位置：目录行建在该目录里面，文件行建在文件所在目录，其他行（如顶部路径）建在顶层目录
(defun my/dired-sidebar--target-dir ()
  (let ((file (dired-get-filename nil t)))
    (cond ((null file) (expand-file-name default-directory))
          ((file-directory-p file) (file-name-as-directory file))
          (t (file-name-directory file)))))

;; 光标所在行的文件或目录，不在文件行上时报错
(defun my/dired-sidebar--file-at-point ()
  (or (dired-get-filename nil t)
      (user-error "光标不在文件或目录上")))

(defun my/dired-sidebar--goto-new (path)
  (let ((root (expand-file-name default-directory)))
    (revert-buffer)
    (dired-sidebar-point-at-file (directory-file-name (expand-file-name path)) root)))

(defun my/dired-sidebar-create (name)
  "在光标所在位置的目录里新建 NAME：以 / 结尾时新建目录，否则新建空白文件。
NAME 里可以带子路径，缺少的上级目录会一并创建。"
  (interactive (list (read-file-name "新建（以 / 结尾为目录）: " (my/dired-sidebar--target-dir))))
  (let ((path (expand-file-name name)))
    (when (file-exists-p path)
      (user-error "已存在：%s" path))
    (if (directory-name-p name)
        (make-directory path 'parents)
      (make-empty-file path 'parents))
    (my/dired-sidebar--goto-new path)))

(defun my/dired-sidebar-rename (file newname)
  "把光标所在行的 FILE 重命名（或移动）为 NEWNAME。
打开着这个文件（或目录下文件）的 buffer 会跟着改名。"
  (interactive
   (let ((file (my/dired-sidebar--file-at-point)))
     (list file (read-file-name (format "重命名 %s 为: " (file-name-nondirectory file))
                                (file-name-directory file) nil nil
                                (file-name-nondirectory file)))))
  (let ((newname (expand-file-name newname)))
    (when (file-exists-p newname)
      (user-error "已存在：%s" newname))
    (make-directory (file-name-directory newname) 'parents)
    (dired-rename-file file newname nil)
    (my/dired-sidebar--goto-new newname)))

(defun my/dired-sidebar-copy (file newname)
  "把光标所在行的 FILE 复制为 NEWNAME，目录会连同内容一起复制。"
  (interactive
   (let ((file (my/dired-sidebar--file-at-point)))
     (list file (read-file-name (format "复制 %s 为: " (file-name-nondirectory file))
                                (file-name-directory file) nil nil
                                (file-name-nondirectory file)))))
  (let ((newname (expand-file-name newname)))
    (when (file-exists-p newname)
      (user-error "已存在：%s" newname))
    (make-directory (file-name-directory newname) 'parents)
    (let ((dired-recursive-copies 'always))
      (dired-copy-file file newname nil))
    (my/dired-sidebar--goto-new newname)))

(defun my/dired-sidebar-delete (file)
  "删除光标所在行的 FILE，目录连同内容一起删除。删除前确认，
之后按 dired 的设置询问是否关掉打开着这些文件的 buffer。"
  (interactive
   (let ((file (my/dired-sidebar--file-at-point)))
     (unless (yes-or-no-p (format "%s %s%s? "
                                  (if delete-by-moving-to-trash "移到废纸篓" "删除")
                                  (abbreviate-file-name file)
                                  (if (file-directory-p file) "（目录及其中所有内容）" "")))
       (user-error "已取消"))
     (list file)))
  (let ((line (line-number-at-pos)))
    (if (and (file-directory-p file) (not (file-symlink-p file)))
        (delete-directory file t delete-by-moving-to-trash)
      (delete-file file delete-by-moving-to-trash))
    (dired-clean-up-after-deletion file)
    (revert-buffer)
    ;; 光标留在原来的行附近
    (goto-char (point-min))
    (forward-line (1- line))
    (dired-move-to-filename)))

;; 在 DIR 下执行 git，返回 (退出码 . 输出)，输出里包含 stderr，失败时可以直接当错误信息显示
(defun my/dired-sidebar--git (dir &rest args)
  (with-temp-buffer
    (let* ((default-directory dir)
           (code (apply #'process-file "git" nil t nil args)))
      (cons code (string-trim (buffer-string))))))

;; 返回 DIR 所在仓库的 git 目录。FLAG 为 "--git-common-dir" 时是公共目录（主工作区的 .git），
;; 同一项目的所有 worktree 都相同；为 "--git-dir" 时是 DIR 所在工作区自己的 git 目录
(defun my/dired-sidebar--git-path (dir flag)
  (pcase-let ((`(,code . ,out) (my/dired-sidebar--git dir "rev-parse" "--path-format=absolute" flag)))
    (and (zerop code) (file-truename (file-name-as-directory out)))))

;; worktree 在项目目录里面且没有被忽略时，把它加到 .git/info/exclude 里：只对本地生效，
;; 不用改项目的 .gitignore。否则 worktree 会出现在项目的未跟踪文件里。
;; 在 .config 下面时忽略整个 .config，其他位置只忽略 worktree 目录本身
(defun my/dired-sidebar--ignore-worktree (main worktree)
  (let ((rel (file-relative-name (file-truename worktree) (file-truename main))))
    (unless (or (string-prefix-p "../" rel)
                (file-name-absolute-p rel)
                (zerop (car (my/dired-sidebar--git main "check-ignore" "-q" rel))))
      (let ((exclude (expand-file-name
                      (cdr (my/dired-sidebar--git main "rev-parse" "--git-path" "info/exclude"))
                      main)))
        (make-directory (file-name-directory exclude) t)
        (with-temp-buffer
          (when (file-exists-p exclude) (insert-file-contents exclude))
          (goto-char (point-max))
          (unless (bolp) (insert "\n"))
          (insert (if (string-prefix-p ".config/" rel) "/.config/" (concat "/" rel)) "\n")
          (write-region nil nil exclude nil 'silent))))))

;; 在 WORKTREE 创建项目的 worktree，代码停在项目当前的 commit 上。先 prune 一次，
;; 手动删过 worktree 目录时 git 里还留着登记信息，不清掉会创建失败
(defun my/dired-sidebar--create-worktree (main worktree)
  (my/dired-sidebar--git main "worktree" "prune")
  (pcase-let ((`(,code . ,out) (my/dired-sidebar--git
                                main "worktree" "add" "--detach"
                                (directory-file-name (expand-file-name worktree)) "HEAD")))
    (unless (zerop code)
      (user-error "创建 worktree 失败：%s" out))))

;; 已有的 WORKTREE 必须是当前项目的 worktree。只是普通目录时 git 会向上找到项目本身，
;; checkout 就切换到项目目录上去了；是别的仓库时切换的也不是这个项目的代码；
;; 是项目主目录时会把正在开发的代码切换掉
(defun my/dired-sidebar--check-worktree (main worktree)
  (pcase-let ((`(,code . ,wtop) (my/dired-sidebar--git worktree "rev-parse" "--show-toplevel")))
    (unless (and (zerop code)
                 (equal (file-truename (file-name-as-directory wtop))
                        (file-truename worktree)))
      (user-error "%s 不受 git 管理" (abbreviate-file-name worktree))))
  (let ((common (my/dired-sidebar--git-path worktree "--git-common-dir")))
    (unless (equal common (my/dired-sidebar--git-path main "--git-common-dir"))
      (user-error "%s 不是当前项目的 worktree" (abbreviate-file-name worktree)))
    (when (equal common (my/dired-sidebar--git-path worktree "--git-dir"))
      (user-error "%s 是项目的主目录，不能作为目标目录" (abbreviate-file-name worktree)))))

;; 项目有 node_modules 时，在 worktree 里建一个软链接指向它，worktree 里也能正常解析依赖
(defun my/dired-sidebar--link-node-modules (main worktree)
  (let ((src (expand-file-name "node_modules" main))
        (dst (expand-file-name "node_modules" worktree)))
    (when (and (file-directory-p src)
               (not (file-exists-p dst))
               (not (file-symlink-p dst)))
      (make-symbolic-link src dst))))

;; 在 worktree 的 git 目录（主工作区的 .git/worktrees/<名字>/）里放一个标记文件，记录这是
;; C-u my/dired-sidebar-switch-dir 使用的 worktree，重启 Emacs 后也能识别。删除 worktree 时
;; git 会连同这个目录一起删掉
;; 文件名沿用以前 dirvish-side 时的 "dirvish-side"，已经创建的 worktree 不用重新标记
(defconst my/dired-sidebar--marker "dirvish-side")

(defun my/dired-sidebar--mark-worktree (worktree)
  (when-let* ((gitdir (my/dired-sidebar--git-path worktree "--git-dir")))
    (write-region "" nil (expand-file-name my/dired-sidebar--marker gitdir) nil 'silent)))

;; DIR 在打过标记的 worktree 里时返回 worktree 根目录。worktree 根目录下的 .git 是一个文件，
;; 内容是 "gitdir: <git 目录>"，这里直接读文件，不调用 git，projectile 每次判断时开销很小
(defun my/dired-sidebar--marked-worktree (dir)
  (when-let* ((root (locate-dominating-file dir ".git"))
              (dotgit (expand-file-name ".git" root))
              ((file-regular-p dotgit))
              (gitdir (with-temp-buffer
                        (insert-file-contents dotgit)
                        (and (re-search-forward "^gitdir: \\(.+\\)$" nil t) (match-string 1))))
              ((file-exists-p (expand-file-name my/dired-sidebar--marker
                                                (expand-file-name gitdir root)))))
    (file-name-as-directory (expand-file-name root))))

;; projectile 不把这些 worktree 记到历史项目列表里
(with-eval-after-load 'projectile
  (setq projectile-ignored-project-function #'my/dired-sidebar--marked-worktree))

;; 返回已经在 WORKTREE 以外的工作区检出本地分支 BRANCH 的那个工作区目录，没有时返回 nil
(defun my/dired-sidebar--branch-worktree (worktree branch)
  (let ((self (file-truename worktree))
        (ref (concat "branch refs/heads/" branch))
        path found)
    (dolist (line (split-string (cdr (my/dired-sidebar--git worktree "worktree" "list" "--porcelain"))
                                "\n"))
      (cond ((string-prefix-p "worktree " line)
             (setq path (file-name-as-directory (substring line (length "worktree ")))))
            ((and (equal line ref) (not found)
                  (not (equal (file-truename path) self)))
             (setq found path))))
    found))

;; DIR 在用 C-u 切换过的 worktree 里时，返回该 worktree 当前的分支名，
;; 不在分支上（detached）时返回 commit 的短 hash
(defun my/dired-sidebar--worktree-commit (dir)
  (when-let* ((root (my/dired-sidebar--marked-worktree dir)))
    (pcase-let ((`(,code . ,out) (my/dired-sidebar--git root "symbolic-ref" "--short" "-q" "HEAD")))
      (if (zerop code)
          out
        (pcase-let ((`(,code . ,out) (my/dired-sidebar--git root "rev-parse" "--short" "HEAD")))
          (and (zerop code) out))))))

;; 把 DIR 所在项目的 worktree 切换到 COMMIT，返回 worktree 里和 DIR 对应的目录（该 commit
;; 里没有这个目录时返回 worktree 根目录）。worktree 的位置是 PATH，默认 .config/worktree：
;; 相对路径（包括 ../）从项目根目录展开，也可以用 ~/ 或绝对路径。项目根目录取主工作区，
;; 这样 DIR 本身就在 worktree 里时也能再次切换
(defun my/dired-sidebar--checkout-worktree (dir commit &optional path)
  (pcase-let ((`(,code . ,top) (my/dired-sidebar--git dir "rev-parse" "--show-toplevel")))
    (unless (zerop code)
      (user-error "目录不受 git 管理：%s" (abbreviate-file-name dir)))
    (let* ((main (with-temp-buffer
                   (insert (cdr (my/dired-sidebar--git dir "worktree" "list" "--porcelain")))
                   (goto-char (point-min))
                   (if (re-search-forward "^worktree \\(.+\\)$" nil t) (match-string 1) top)))
           (worktree (file-name-as-directory
                      (expand-file-name (or path ".config/worktree") main))))
      (when (file-exists-p worktree)
        (my/dired-sidebar--check-worktree main worktree))
      (my/dired-sidebar--ignore-worktree main worktree)
      (unless (file-exists-p worktree)
        (my/dired-sidebar--create-worktree main worktree))
      (my/dired-sidebar--link-node-modules main worktree)
      ;; 先解析成完整的 hash，找不到时给出明确的提示（直接 checkout 时 git 会把它当成路径报错）。
      ;; 输入的是本地分支时切换到分支本身；该分支已经在别的工作区检出时 git 不允许
      ;; 再检出一次，这时和输入 commit id 一样，用 --detach 停在分支最新的 commit 上
      (pcase-let* ((`(,code . ,hash) (my/dired-sidebar--git
                                      worktree "rev-parse" "--verify" "--quiet"
                                      (concat commit "^{commit}")))
                   (branch-p (and (zerop code)
                                  (zerop (car (my/dired-sidebar--git
                                               worktree "show-ref" "--verify" "--quiet"
                                               (concat "refs/heads/" commit))))))
                   (used-by (and branch-p (my/dired-sidebar--branch-worktree worktree commit)))
                   (`(,code . ,out)
                    (cond ((not (zerop code)) (cons code (format "找不到 commit 或分支 %s" commit)))
                          ((and branch-p (not used-by))
                           (my/dired-sidebar--git worktree "checkout" commit "--"))
                          (t (my/dired-sidebar--git worktree "checkout" "--detach" hash)))))
        (unless (zerop code)
          (user-error "切换到 %s 失败：%s" commit out))
        (when used-by
          (message "分支 %s 已在 %s 检出，worktree 停在它最新的 commit 上"
                   commit (abbreviate-file-name used-by))))
      ;; 打上标记；之前已经被 projectile 记到历史列表里的，顺便删掉
      (my/dired-sidebar--mark-worktree worktree)
      (when (bound-and-true-p projectile-known-projects)
        (let ((root (abbreviate-file-name worktree))
              (inhibit-message t))
          (when (member root projectile-known-projects)
            (projectile-remove-known-project root))))
      (let ((target (expand-file-name
                     (file-relative-name (file-truename dir)
                                         (file-truename (file-name-as-directory top)))
                     worktree)))
        (file-name-as-directory (if (file-directory-p target) target worktree))))))

;; 把侧边栏切换到指定目录：侧边栏已打开时直接切换，没打开时用该目录打开。
;; 写在 use-package 外面，这样 dired-sidebar 还没加载时也能用 M-x 调用。
;; 加 C-u 时先输入 commit id 和 worktree 的位置，把项目的 worktree（不存在时自动创建）
;; 切换到该 commit 后，在侧边栏里打开 worktree 中对应的目录
(defun my/dired-sidebar-switch-dir (dir &optional commit worktree)
  "在 dired-sidebar 侧边栏中打开目录 DIR，侧边栏没打开时先打开它。
COMMIT 非空（交互时加 C-u）时，把 DIR 所在项目的 worktree 切换到 COMMIT
（worktree 不存在时先创建），并打开 worktree 中和 DIR 对应的目录。
WORKTREE 是 worktree 的位置，默认 .config/worktree：相对路径（包括 ../）
从项目根目录展开，也可以用 ~/ 或绝对路径。"
  (interactive
   ;; 输入时允许嵌套 minibuffer：没有紧跟在 C-y 后面的 M-y 会再打开一个 minibuffer
   ;; 选择 kill-ring 里的内容，默认不允许嵌套，会报错
   (let* ((enable-recursive-minibuffers t)
          (commit (when current-prefix-arg
                    (let ((c (string-trim (read-string "Commit/Branch: "))))
                      (when (string-empty-p c) (user-error "没有输入 commit id 或分支名"))
                      c)))
          ;; 预先填好默认位置，直接回车确认；清空后回车也用默认位置
          (worktree (when commit
                      (let ((w (string-trim (read-string "Worktree: " ".config/worktree"))))
                        (unless (string-empty-p w) w))))
          ;; 没有全局开启 ivy-mode，这里临时用 ivy 补全目录，和 counsel-find-file 的体验一致
          (completing-read-function #'ivy-completing-read))
     (require 'ivy)
     (list (read-directory-name "Directory: ") commit worktree)))
  (require 'dired-sidebar)
  (let ((dir (file-name-as-directory (expand-file-name dir)))
        (win (dired-sidebar-showing-sidebar-p)))
    (when commit
      (setq dir (my/dired-sidebar--checkout-worktree dir commit worktree)))
    (if (and win (equal dir (expand-file-name
                             (buffer-local-value 'default-directory (window-buffer win)))))
        ;; 已经是这个目录时不重新打开。切换了 commit 时文件可能变了，刷新一下
        (when commit
          (with-current-buffer (window-buffer win) (revert-buffer)))
      (dired-sidebar-show-sidebar (dired-sidebar-get-or-create-buffer dir))
      ;; 侧边栏原来没打开时，和 dired-sidebar-toggle-sidebar 一样选中它
      (unless win
        (select-window (dired-sidebar-showing-sidebar-p))))))

;; 类似 neotree-find：在侧边栏中定位当前 buffer 的文件并选中侧边栏。
;; 文件在侧边栏当前目录下时直接展开到该文件；不在时侧边栏切换到文件所在的项目根目录
(defun my/find-in-dired-sidebar ()
  "在 dired-sidebar 侧边栏中定位当前 buffer 的文件，并选中侧边栏窗口。"
  (interactive)
  (require 'dired-sidebar)
  (if-let* ((win (dired-sidebar-showing-sidebar-p)))
      (let ((file (dired-sidebar-get-file-to-show))
            (root (expand-file-name
                   (buffer-local-value 'default-directory (window-buffer win)))))
        (if (and file (string-prefix-p root file))
            (dired-sidebar-point-at-file file root)
          (dired-sidebar-follow-file)))
    (dired-sidebar-toggle-sidebar))     ; 打开时会自动展开到当前文件
  (when-let* ((win (dired-sidebar-showing-sidebar-p)))
    (select-window win)))

;; desktop-clear 会关掉名字不在 desktop-clear-preserve-buffers 里的 buffer，侧边栏 buffer
;; （名字形如 ":~/path/"）也会被关掉，窗口跟着消失。这里临时把当前的侧边栏 buffer
;; 加进保留列表。之后的 delete-other-windows 因为窗口有 no-delete-other-windows 参数
;; 不会删掉侧边栏；但当前选中的是侧边栏窗口时 delete-other-windows 会报错，先切到主窗口
(defvar desktop-clear-preserve-buffers)
(defun my/desktop-clear-keep-dired-sidebar (orig &rest args)
  (require 'desktop)
  (let ((desktop-clear-preserve-buffers
         (append (mapcar (lambda (buf) (regexp-quote (buffer-name buf)))
                         (seq-filter (lambda (buf)
                                       (eq (buffer-local-value 'major-mode buf)
                                           'dired-sidebar-mode))
                                     (buffer-list)))
                 desktop-clear-preserve-buffers)))
    (when-let* (((window-parameter (selected-window) 'window-side))
                (win (my/dired-sidebar--main-window)))
      (select-window win))
    (apply orig args)))
(advice-add 'desktop-clear :around #'my/desktop-clear-keep-dired-sidebar)

;; ibuffer 以及基于它的 counsel-ibuffer（C-x C-b）不列出侧边栏 buffer
(defun my/dired-sidebar-buffer-p (buf)
  (eq (buffer-local-value 'major-mode buf) 'dired-sidebar-mode))
(defvar ibuffer-never-show-predicates)
;; 这个变量定义在 ibuf-ext 里，ibuffer 只在 ibuf-ext 加载过时才按它过滤，所以这里主动加载
(with-eval-after-load 'ibuffer
  (require 'ibuf-ext)
  (add-to-list 'ibuffer-never-show-predicates #'my/dired-sidebar-buffer-p))

;; 旧的命令名，原来绑定过的按键或习惯用的 M-x 仍然可以用
(define-obsolete-function-alias 'my/dirvish-side-switch-dir #'my/dired-sidebar-switch-dir "2026-12")
(define-obsolete-function-alias 'my/find-in-dirvish-side #'my/find-in-dired-sidebar "2026-12")

(provide 'pkg-dired)
