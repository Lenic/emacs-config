# ~/.emacs.d

[English](README.md) | [简体中文](README.zh-CN.md) | 日本語

macOS で使っている個人用の Emacs 設定です。Emacs はデーモンとして常駐させ、emacsclient で接続して使います。接続元はターミナル（Ghostty / iTerm2）でも GUI のフレームでも構いません。普段の用途は主にフロントエンド開発（TypeScript、Vue などの Web 全般）と中国語入力です。

## ディレクトリ構成

```
.
├── early-init.el        最初に読み込まれる。native-comp のデプロイメントターゲット指定、起動中の GC 停止
├── init.el              エントリポイント。パッケージアーカイブ、use-package、全体の細かい設定のあと config/ を順に読み込む
├── custom.el            Custom が自動で書き込むファイル。手で編集しない
├── config/              機能ごとに分けた設定モジュール
├── bin/                 シェルスクリプト（サーバーへの接続、辞書の生成など）
├── pyim/                入力メソッドの辞書とブロックリスト
├── snippets/            yasnippet のスニペット（JS / TS / TSX / Vue / Org）
└── test/                ERT のテスト
```

### config/

`init.el` が以下の順に読み込みます。

| モジュール | 内容 |
| --- | --- |
| `pkg-basic.el` | 基本設定：フォントサイズの切り替え、新しいフレームへのフォーカス移動、isearch、exec-path-from-shell |
| `pkg-global.el` | 編集全般：counsel/ivy、amx、rg + wgrep、avy、multiple-cursors、vundo + undo-fu-session、ace-window、クリップボード（xclip / clipetty）、kkp キーボードプロトコル、elfeed など |
| `pkg-dired.el` | dired と dired-sidebar |
| `pkg-dev.el` | 開発まわり：treesit-auto（Vue の文法を追加し、grammar の有無チェックをキャッシュ）、projectile、magit、git-gutter、yasnippet、expand-region、dap-mode、ediff など。`pkg-web` と `pkg-lsp` もここから読み込む |
| `pkg-web.el` | フロントエンド：web-mode、vue-ts-mode、json-ts-mode、emmet、prettier、flycheck、lsp-tailwindcss、reformatter |
| `pkg-lsp.el` | 補完と LSP：corfu、orderless、lsp-mode、lsp-ui |
| `pkg-center-block.el` | `M-o` でカーソル位置のコードブロックをウィンドウの上下中央に表示し、少しの間ハイライトする（tree-sitter があれば優先して使う） |
| `pkg-theme.el` | zenburn テーマ |
| `pkg-input.el` | 中国語入力メソッド pyim。後述 |
| `pkg-terminal.el` | ターミナル上の Emacs と Ghostty / iTerm2 の連携：Command キーを Meta として Emacs に渡す、カーソルと背景の色をテーマに合わせる、`ec --as-editor` のエディタモード |
| `pkg-lang.el` | Markdown、Dockerfile、YAML、CSV などのメジャーモード |
| `pkg-org.el` | org-mode の設定（現在は `init.el` でコメントアウト） |

### bin/

| スクリプト | 役割 |
| --- | --- |
| `eds [名前]` | Emacs デーモンを起動する。名前の既定値は `server`。すでに動いていれば何もしない |
| `ec [@名前] [ファイル ...]` | 今のターミナルからサーバーに接続する。サーバーが起動していなければ先に起動する |
| `eca` | `ec` へのシンボリックリンクで、`ec --as-editor` と同じ。`$EDITOR` / `$VISUAL` に設定して使う（git commit、Claude Code の Ctrl+G など）。`C-c C-c` で保存して戻り、`C-c C-k` で変更を破棄して戻る |
| `ecg [@名前] [ファイル ...]` | GUI フレームでサーバーに接続する |
| `make-ec-app [パス]` | 「Emacs Client.app」を作る。中身は `ecg` を呼ぶだけの AppleScript。クリックして起動するほか、ファイルをドロップして開くこともできる。`~/.emacs.d` を移動したら作り直す |
| `rime-ice-to-pyim.py` | rime-ice の辞書を pyim 形式に変換する。後述 |

どのスクリプトも Emacs が `/Applications/Emacs.app` にある前提です。

## 中国語入力（pyim）

設定はすべて `config/pkg-input.el` にあります。

- Microsoft 双拼、あいまい入力なし、前方一致の候補なし、1 ページ 5 候補を 1 行で表示
- カーソルの色で状態がわかる：テーマの色なら pyim はオフ、青なら pyim はオンだが英字入力中、緑なら中国語入力中
- 中国語と英字のどちらを入力するかは、カーソル直前の 1 文字だけで決まる
- ブロックリスト：手動で削除した単語は `pyim/blocked-words.el` に記録され、以後は候補に出ない
- 新語登録の取り消し：候補を選んだときに pyim が新しい単語を登録した場合、2 秒以内に削除キーを押せば取り消せる
- `M-j` でカーソル直前のピンインを漢字に変換（swiper の中では `M-i`）

`pyim/` の中身：

| ファイル | 用途 | コミット |
| --- | --- | --- |
| `mine.pyim` | 手書きの個人辞書 | する |
| `blocked-words.el` | ブロックリスト。`pkg-input.el` が管理する | する |
| `rime-ice.pyim` | メイン辞書。rime-ice から生成する | しない（`.gitignore`） |
| `dcache/` | pyim の辞書キャッシュと個人の使用頻度 | しない（`.gitignore`） |

### rime-ice.pyim の生成

`pyim/rime-ice.pyim` は、`bin/rime-ice-to-pyim.py` で [rime-ice（雾凇拼音）](https://github.com/iDvel/rime-ice) の `cn_dicts` を変換したものです。rime-ice のデータは GPL-3.0 なので、ファイルは手元で生成するだけでリポジトリにはコミットしません。このファイルがなければ pyim は `pyim-basedict` を使うため、clone したばかりの環境でもすぐに中国語を入力できます。

スクリプトに必要なのは Python 3 の標準ライブラリだけです。

**方法 1：Emacs から生成する（おすすめ）**

```
M-x my/pyim-use-rime-ice
```

スクリプトがバックグラウンドで実行され、ログは `*rime-ice-to-pyim*` バッファに出ます。終わると、実行中の Emacs がすぐに rime-ice の辞書に切り替わり、キャッシュをバックグラウンドで作り直します。使えるようになるまで数秒かかります。以降は起動時にファイルがあれば自動で使われます。辞書を更新したいときも、同じコマンドをもう一度実行するだけです。

切り替えはデーモンごとに行われます。あるデーモンで実行したら、ほかのデーモンは再起動するか、それぞれで同じコマンドを実行してください。

**方法 2：コマンドラインから生成する**

```sh
# GitHub から 8105、base、ext の 3 つの辞書をダウンロードし、pyim/rime-ice.pyim を生成
python3 bin/rime-ice-to-pyim.py

# ダウンロード済みの cn_dicts ディレクトリ（*.dict.yaml が入っている）を使う。ネットワーク不要
python3 bin/rime-ice-to-pyim.py --src ~/path/to/rime-ice/cn_dicts

# マージする辞書を指定する。例：41448 の字表を追加
python3 bin/rime-ice-to-pyim.py --dicts 8105 41448 base ext

# 出力先を変える
python3 bin/rime-ice-to-pyim.py -o /path/to/out.pyim
```

この方法で生成した場合は、Emacs を再起動する（または `M-x my/pyim-use-rime-ice` を一度実行する）と切り替わります。

**変換のしくみ**

- 既定では 3 つの辞書をマージする：`8105`（通用規範漢字の単字）、`base`（基本語彙）、`ext`（拡張語彙）
- rime の辞書は 1 行が「単語 TAB スペース区切りのピンイン TAB 重み」。これを pyim の「`-` でつないだピンイン 単語1 単語2 ...」に変換する
- 同じピンインの単語は重みの大きい順に並べ、pyim はその順で候補を出す。同じ単語が複数の辞書にある場合は、いちばん大きい重みを採用する
- ピンインの列がない辞書（`tencent` など）はスキップする。ピンインが小文字のアルファベットだけでない行、単語にスペースを含む行もスキップする
- いったん `rime-ice.pyim.tmp` に書き出し、書き終えてから本来のファイルと置き換える。途中で失敗しても元の辞書は壊れない

生成されるファイルはおよそ 24 MB、78 万行です。ヘッダーの 2 行目に、使った辞書が記録されます。

```
;; -*- coding: utf-8-unix; -*-
;; 由 bin/rime-ice-to-pyim.py 从雾凇拼音生成，词库：8105 base ext
a 啊 阿 吖 锕 腌 呵 嗄
a-a 啊啊
...
```

## テスト

`test/pyim-test.el` は `pkg-input.el` での pyim のカスタマイズをテストします。ごく小さなダミー辞書を使い、`pyim/dcache` には一切触れないので、個人辞書に影響はありません。

```sh
/Applications/Emacs.app/Contents/MacOS/Emacs --batch -l test/pyim-test.el -f ert-run-tests-batch-and-exit
```
