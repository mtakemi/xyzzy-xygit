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
  ("version" . "1.0.3")
  ("time" . 4007786648)
  ("description" . "xyzzy で Git を操作する画面 (Emacs の Magit を参考にしたもの)")
  ("category" "Development")
  ("depends")
  ("changes" . "対話的なリベース (r i)、過去のコミットのメッセージの修正 (r w) とステージした変更を混ぜる修正 (c s)、コミットの画面での差分の表示 (C-c C-d) を追加。プッシュは、pushRemote と pushDefault の設定に従う。設定があれば、追跡先ではなく、そのリモートの同じ名前のブランチに送る。リベースの競合を解決して続けるとき、メッセージの # で始まる行が消えるのを直した。
すべての変更: https://github.com/mtakemi/xyzzy-xygit/blob/main/CHANGELOG.md")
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
