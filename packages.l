; -*- Mode: Lisp; Encoding: utf-8 -*-
; NetInstaller (xyzzy 0.2.2.300 以降に同梱) 用のパッケージの一覧。UTF-8 で保存すること。
; 公開するときは、"version" と "time" (universal-time) を上げる。time が増えると更新と判定される。
; "file"、"src"、"sha256" は CI が加えるので、書かない。手順は DEVELOPMENT.md。
; ファイルを増やしたら "install-files" と、コンパイルするものは ni-install.l にも加える。
; "install-files" の xygit/ は zip の中のフォルダで、リポジトリでは直下のファイルを指す。
; インストール先の xyzzy-extensions は、前の版から更新できるように変えない。
("name" . "mtakemi/xyzzy-xygit")
("author" . "mtakemi")
("url" . "https://github.com/mtakemi/xyzzy-xygit")
("description" . "xyzzy 0.2.2.300 以降 (派生版) の拡張 xygit")
("packages"
 (("name" . "xygit")
  ("version" . "1.1.0")
  ("time" . 4007573864)
  ("description" . "xyzzy で Git を操作する画面 (Emacs の Magit を参考にしたもの)")
  ("category" "Development")
  ("depends")
  ("changes" . "競合の解決 (e)、過去のコミットに変更を混ぜる機能 (c f)、ファイルの過去の版を開く機能、blame (B)、リポジトリの作成 (I) とクローン (C)、書きかけのコミットメッセージの保存 (C-x C-s) を追加。コミットの画面の RET は、今のファイルではなくその時点の版を開く (今のファイルは o)。ブランチの作成 (b c、b n) は、起点、名前の順に聞く。手元のブランチへの切り替え (b l) を追加し、名前の変更 (b m) は、いまのブランチ以外も選べる。切り替え (b b) の初期値は、カーソルのところのブランチか、直前にいたブランチ。コミット、プッシュ、リベース、ログのメニューで、オプションを選べる。git の実行中に、ファイルを読み直すかを聞かれることがあったのを直す。スタッシュの一覧 (z l) と中身の表示 (z v)、.gitignore への追加 (i)、追跡先の設定 (b u)、送り先と取り込み元の選択 (P e、P o、F e、F E)、1 つのファイルを選んだ版に戻す機能 (X f)、空白の違いを無視する差分 (D)、まだ送っていないコミットを新しいブランチに移す機能 (b s) を追加")
  ("notice" . "xyzzy 0.2.2.300 以降 (派生版) が必要です。
https://github.com/mtakemi/xyzzy
リモートと WSL のリポジトリでは、tramp も必要です (自動ではインストールされません)。
.xyzzy に (ni-autoload) を書いて、xyzzy を起動し直してください。
M-x xygit-status で始めます。")
  ("install-files"
   ("xygit/ni-autoload.l" . "site-lisp/ni-autoload/xyzzy-extensions/xygit.l")
   ("xygit/ni-install.l" . "site-lisp/xygit/")
   ("xygit/xygit.l" . "site-lisp/xygit/")
   ("LICENSE" . "site-lisp/xygit/")
   ("xygit/README.md" . "site-lisp/xygit/"))
  ("load-after-install" . "site-lisp/xygit/ni-install.l")))
