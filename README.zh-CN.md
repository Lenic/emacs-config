# ~/.emacs.d

[English](README.md) | 简体中文 | [日本語](README.ja.md)

我自己的 Emacs 配置，在 macOS 上使用。Emacs 以 daemon 方式常驻，再用 emacsclient 连上去，终端（Ghostty / iTerm2）和 GUI 窗口都可以。平时主要写前端（TypeScript、Vue 和各种 Web 项目），也经常输入中文。

## 目录结构

```
.
├── early-init.el        最先执行：native-comp 部署目标，启动期间关闭 GC
├── init.el              入口：包源、use-package、一些全局小设置，然后依次加载 config/
├── custom.el            Custom 自动写入，不要手动修改
├── config/              配置，按功能拆成多个模块
├── bin/                 命令行脚本（连接 server、生成词库等）
├── pyim/                输入法词库和删词黑名单
├── snippets/            yasnippet 代码片段（JS / TS / TSX / Vue / Org）
└── test/                ERT 测试
```

### config/

`init.el` 按下面的顺序加载：

| 模块 | 内容 |
| --- | --- |
| `pkg-basic.el` | 基础设置：切换字号、新 frame 自动获得焦点、isearch、exec-path-from-shell |
| `pkg-global.el` | 通用编辑：counsel/ivy、amx、rg + wgrep、avy、multiple-cursors、vundo + undo-fu-session、ace-window、剪贴板（xclip / clipetty）、kkp 键盘协议、elfeed 等 |
| `pkg-dired.el` | dired 和 dired-sidebar |
| `pkg-dev.el` | 开发相关：treesit-auto（加了 Vue 语法，并缓存了 grammar 检查结果）、projectile、magit、git-gutter、yasnippet、expand-region、dap-mode、ediff 等，并加载 `pkg-web` 和 `pkg-lsp` |
| `pkg-web.el` | 前端：web-mode、vue-ts-mode、json-ts-mode、emmet、prettier、flycheck、lsp-tailwindcss、reformatter |
| `pkg-lsp.el` | 补全和 LSP：corfu、orderless、lsp-mode、lsp-ui |
| `pkg-center-block.el` | 按 `M-o` 把光标所在的代码块在窗口里上下居中，并短暂高亮（有 tree-sitter 时优先用它） |
| `pkg-theme.el` | zenburn 主题 |
| `pkg-input.el` | pyim 中文输入法，见下文 |
| `pkg-terminal.el` | 终端里的 Emacs 和 Ghostty / iTerm2 配合：把 Command 键交给 Emacs 当 Meta 用，光标和背景色跟着主题变，以及 `ec --as-editor` 的编辑器模式 |
| `pkg-lang.el` | Markdown、Dockerfile、YAML、CSV 等语言模式 |
| `pkg-org.el` | org-mode 配置（目前在 `init.el` 里注释掉了） |

### bin/

| 脚本 | 作用 |
| --- | --- |
| `eds [名字]` | 启动 Emacs daemon，名字默认是 `server`；已经在运行就什么也不做 |
| `ec [@名字] [文件 ...]` | 在当前终端连接 server，没启动就先启动 |
| `eca` | 指向 `ec` 的软链接，相当于 `ec --as-editor`，用作 `$EDITOR` / `$VISUAL`（git commit、Claude Code 的 Ctrl+G 等）：`C-c C-c` 保存后返回，`C-c C-k` 放弃修改后返回 |
| `ecg [@名字] [文件 ...]` | 用 GUI 窗口连接 server |
| `make-ec-app [路径]` | 生成「Emacs Client.app」，它只是调用 `ecg` 的一层 AppleScript。可以直接点开，也可以把文件拖上去打开。挪动过 `~/.emacs.d` 的话要重新生成 |
| `rime-ice-to-pyim.py` | 把雾凇拼音词库转换成 pyim 词库，见下文 |

这些脚本都默认 Emacs 装在 `/Applications/Emacs.app`。

## 中文输入（pyim）

相关配置都在 `config/pkg-input.el`：

- 微软双拼，不用模糊音，不开联想，每页 5 个候选，单行显示
- 用光标颜色区分状态：主题色是没开 pyim，蓝色是开着 pyim 但在输英文，绿色是在输中文
- 输中文还是英文，只看光标前面的那个字符
- 删词黑名单：手动删掉的词会记到 `pyim/blocked-words.el`，以后不会再出现在候选里
- 撤回造词：选词时 pyim 自动造了新词的话，2 秒内按删除键就能撤回
- `M-j` 把光标前的拼音转成汉字（在 swiper 里用 `M-i`）

`pyim/` 下的文件：

| 文件 | 用途 | 是否提交 |
| --- | --- | --- |
| `mine.pyim` | 自己手写的词库 | 是 |
| `blocked-words.el` | 删词黑名单，由 `pkg-input.el` 维护 | 是 |
| `rime-ice.pyim` | 主词库，由雾凇拼音生成 | 否（在 `.gitignore` 里） |
| `dcache/` | pyim 的词库缓存和个人词频 | 否（在 `.gitignore` 里） |

### 生成 rime-ice.pyim

`pyim/rime-ice.pyim` 是用 `bin/rime-ice-to-pyim.py` 把[雾凇拼音](https://github.com/iDvel/rime-ice)的 `cn_dicts` 转换出来的。雾凇拼音的数据采用 GPL-3.0 协议，所以只在本地生成，不提交到仓库。没有这个文件时 pyim 会改用 `pyim-basedict`，新机器 clone 下来照样能打字。

脚本只用到 Python 3 标准库，不需要另装依赖。

**方法一：在 Emacs 里生成（推荐）**

```
M-x my/pyim-use-rime-ice
```

脚本会在后台运行，输出写到 `*rime-ice-to-pyim*` buffer。完成后，当前的 Emacs 马上换成雾凇词库，并在后台重建缓存，等几秒就能用了。之后每次启动，只要文件在，就会自动用它。想更新词库，再执行一次这个命令就行。

每个 daemon 是分开切换的：在一个 daemon 里执行后，其他 daemon 需要重启，或者各自再执行一次。

**方法二：在命令行生成**

```sh
# 从 GitHub 下载 8105、base、ext 三个词库，生成 pyim/rime-ice.pyim
python3 bin/rime-ice-to-pyim.py

# 用已经下载好的 cn_dicts 目录（里面是 *.dict.yaml），不联网
python3 bin/rime-ice-to-pyim.py --src ~/path/to/rime-ice/cn_dicts

# 自己选要合并的词库，比如再加上 41448 字表
python3 bin/rime-ice-to-pyim.py --dicts 8105 41448 base ext

# 输出到别的位置
python3 bin/rime-ice-to-pyim.py -o /path/to/out.pyim
```

用命令行生成后，要重启 Emacs（或者执行一次 `M-x my/pyim-use-rime-ice`）才会切换过去。

**转换规则**

- 默认合并三个词库：`8105`（通用规范汉字的单字）、`base`（基础词）、`ext`（扩展词）
- rime 词库的一行是「词 TAB 用空格隔开的拼音 TAB 权重」，转换后是 pyim 的「用 `-` 连起来的拼音 词1 词2 ...」
- 同一个拼音下的词按权重从高到低排，pyim 就按这个顺序给出候选；同一个词出现在多个词库里时，取最高的权重
- 没有拼音列的词库（比如 `tencent`）会被跳过；拼音不是纯小写字母的行、词里带空格的行也会跳过
- 先写到 `rime-ice.pyim.tmp`，写完再替换正式文件，所以中途出错也不会弄坏原来的词库

生成的文件大约 24 MB、78 万行，文件头第二行记着这次用了哪些词库：

```
;; -*- coding: utf-8-unix; -*-
;; 由 bin/rime-ice-to-pyim.py 从雾凇拼音生成，词库：8105 base ext
a 啊 阿 吖 锕 腌 呵 嗄
a-a 啊啊
...
```

## 测试

`test/pyim-test.el` 测的是 `pkg-input.el` 里对 pyim 的定制。测试用的是一个很小的假词库，不会读写 `pyim/dcache`，个人词库不受影响：

```sh
/Applications/Emacs.app/Contents/MacOS/Emacs --batch -l test/pyim-test.el -f ert-run-tests-batch-and-exit
```
