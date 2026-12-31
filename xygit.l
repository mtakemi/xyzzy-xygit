;;; -*- Mode: Lisp; Package: EDITOR; Encoding: utf-8 -*-
;;;
;;; Copyright (C) 2026 m.takemi
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; xygit.l --- xyzzy で Git を操作する画面
;;;
;;; Emacs の Magit (https://magit.vc/) を参考にした。画面の構成とキー操作は Magit に合わせて
;;; いるが、Magit のコードは使わずに新しく書いたもの。使い方は README.md を参照。
;;;
;;; 構成
;;; - git の実行 (xygit-run / xygit-start)。リポジトリの場所によって、ローカルの git、
;;;   WSL の中の git、リモートの git を使う。WSL とリモートでは、拡張の tramp が要る。
;;; - git の出力の解析 (xygit-parse-status / xygit-parse-diff)。
;;; - 画面 (xygit-render)。バッファの内容は、覚えているデータから毎回作り直す。どこに何が
;;;   あるかは xygit-items (xygit-item のリスト) で調べる。
;;; - コマンド。
;;;
;;; 注意していること
;;; - ファイル名やコミットメッセージは、コマンドラインではなく標準入力で渡す。
;;; - 差分は、元のバイト列のまま持っておいて git apply に渡す。画面に出すときだけ文字に
;;;   変換する (Shift_JIS のファイルなどを壊さないように)。

(provide "xygit")

(in-package "editor")

(require "secret")

(export '(xygit-status magit-status xygit-log xygit-log-buffer-file xygit-dispatch xygit-cancel
	  xygit-mode xygit-commit-mode *xygit-mode-hook* *xygit-commit-mode-hook*
	  *xygit-git-program* *xygit-git-arguments* *xygit-log-count* *xygit-recent-count*
	  *xygit-faces* *xygit-save-buffers* *xygit-mode-map* *xygit-commit-mode-map*
	  xygit-conflict-mode *xygit-conflict-mode-map* xygit-next-conflict xygit-previous-conflict
	  xygit-keep-ours xygit-keep-theirs xygit-keep-both
	  xygit-find-file-revision *xygit-blob-mode-map* xygit-blame
	  xygit-init magit-init xygit-clone magit-clone *xygit-clone-mode-map*))

;;; 設定

(defvar *xygit-git-program* nil
  "ローカルのリポジトリで使う git。nil なら PATH から探す。")

(defvar *xygit-git-arguments* nil
  "git に必ず付けるオプションのリスト。例: '(\"-c\" \"diff.algorithm=histogram\")")

(defvar *xygit-log-count* 200
  "ログに最初に表示するコミットの数。+ で増やせる。")

(defvar *xygit-recent-count* 10
  "状態の画面に表示する、最近のコミットの数。")

(defvar *xygit-save-buffers* :ask
  "状態の画面を開くときに、リポジトリの保存していないファイルをどうするか。
:ask なら確認し、t なら保存し、nil なら何もしない。")

(defvar *xygit-commit-diff* t
  "nil でなければ、コミットメッセージの画面を開いたとき、コミットする差分も表示する。")

(defvar *xygit-commit-diff-limit* 3000
  "変更がこの行数より多ければ、自動ではファイルの一覧だけを表示する。nil なら制限しない。")

(defvar *xygit-mode-hook* nil)
(defvar *xygit-commit-mode-hook* nil)

(defvar *xygit-faces*
  '((:section :bold t :foreground 11)
    (:branch :bold t :foreground 14)
    (:remote :bold t :foreground 10)
    (:tag :bold t :foreground 13)
    (:hash :foreground 15)
    (:date :foreground 15)
    (:author :foreground 14)
    (:file :bold t)
    (:hunk :foreground 14 :bold t)
    (:added :foreground 10)
    (:removed :foreground 1)
    (:warning :foreground 1 :bold t)
    (:key :foreground 14 :bold t))
  "画面の色。値は set-text-attribute に渡す引数。色の番号は、共通設定のフォントの表示色。")

;;; 環境

(defvar *xygit-environment*
  ;; 端末では聞かずに、askpass を使わせる (xygit-start を参照)
  '(("GIT_TERMINAL_PROMPT" . "0")
    ("GIT_EDITOR" . "true")
    ("GIT_SEQUENCE_EDITOR" . "true")
    ("GIT_MERGE_AUTOEDIT" . "no")
    ("GIT_PAGER" . "cat")))

(defvar *xygit-default-arguments*
  '("-c" "core.quotepath=false" "-c" "color.ui=false"
    "-c" "i18n.logOutputEncoding=utf-8" "-c" "i18n.commitEncoding=utf-8"))

(defvar *xygit-diff-options*
  '("--no-ext-diff" "--no-color" "--src-prefix=a/" "--dst-prefix=b/" "-M"))

;;; バイト列と文字列

(defun xygit-encode (string)
  "STRING を UTF-8 のバイト列 (文字コードが 0〜255 の文字の文字列) にする。"
  (let ((s (convert-encoding-from-internal *encoding-utf8n* string)))
    (if (every #'(lambda (c) (< (char-code c) 256)) s)
	s
      (with-output-to-string (o)
	(dotimes (i (length s))
	  (let ((code (char-code (char s i))))
	    (when (> code 255)
	      (write-char (code-char (ash code -8)) o))
	    (write-char (code-char (logand code 255)) o)))))))

(defun xygit-utf8-p (bytes)
  "BYTES が UTF-8 として正しければ t を返す (ASCII だけのときも)。"
  (let ((i 0) (len (length bytes)))
    (loop
      (setq i (position-if #'(lambda (c) (> (char-code c) 127)) bytes :start i))
      (unless i
	(return t))
      (let* ((c (char-code (char bytes i)))
	     (trail (cond ((<= #xc2 c #xdf) 1)
			  ((<= #xe0 c #xef) 2)
			  ((<= #xf0 c #xf4) 3)
			  (t (return nil)))))
	(when (> (+ i trail 1) len)
	  (return nil))
	(dotimes (k trail)
	  (unless (= (logand (char-code (char bytes (+ i k 1))) #xc0) #x80)
	    (return-from xygit-utf8-p nil)))
	(incf i (1+ trail))))))

(defun xygit-decode (bytes)
  "git の出力 (UTF-8) を文字列にする。"
  (convert-encoding-to-internal *encoding-utf8n* bytes))

(defun xygit-content-encoding (bytes)
  "ファイルの中身 BYTES の文字コードを推測する。"
  (if (xygit-utf8-p bytes)
      *encoding-utf8n*
    (let ((encoding (detect-char-encoding bytes)))
      (if (and (char-encoding-p encoding)
	       (not (eq (char-encoding-type encoding) :auto-detect)))
	  encoding
	*encoding-sjis*))))

(defun xygit-read-bytes (file)
  (with-open-file (s file :encoding :binary)
    (with-output-to-string (o)
      (let ((chunk (make-vector 65536 :element-type 'character :fill-pointer 0)))
	(loop
	  (setf (fill-pointer chunk) 0)
	  (unless (read-into chunk s nil nil)
	    (return))
	  (princ chunk o))))))

(defun xygit-write-bytes (file bytes)
  (with-open-file (s file :direction :output :if-exists :supersede
		     :if-does-not-exist :create :encoding :binary)
    (princ bytes s)))

(defun xygit-lines (string)
  "STRING を行に分ける。最後の改行のあとの空の行は含まない。"
  (let ((lines (split-string string #\LFD t)))
    (if (and lines (string= (car (last lines)) ""))
	(butlast lines)
      lines)))

(defun xygit-first-line (string)
  (or (find-if #'(lambda (l) (string-match "[^ \t\r]" l)) (xygit-lines string)) ""))

;;; tramp
;;;
;;; tramp が要るのは、リモートと WSL のリポジトリだけ。使うときに読み込む。手元のリポジトリの
;;; 処理では、tramp の関数を呼ばないこと。

(defun xygit-require-tramp ()
  "tramp を読み込む。入っていなければエラーにする。"
  (unless (modulep "tramp")
    (cond ((modulep "tramp-init"))
	  ((find-load-path "tramp/tramp-init")
	   (require "tramp-init" "tramp/tramp-init"))
	  (t
	   (error "WSL とリモートのリポジトリを扱うには、拡張の tramp が必要です")))
    (require "tramp")))

;;; 疑似コンソールの出力

(defun xygit-strip-escape-sequences (string)
  "疑似コンソールの出力から、エスケープシーケンスと CR を取り除く。"
  (let* ((esc (string (code-char 27)))
	 (bel (string (code-char 7)))
	 ;; OSC (ESC ] ... BEL か ESC \)、CSI (ESC [ ... 終端文字)、その他の ESC x
	 (s (substitute-string string
			       (concat esc "\\][^" bel esc "]*\\(" bel "\\|" esc "\\\\\\)")
			       "")))
    (setq s (substitute-string s (concat esc "\\[[0-9;?]*[ -/]*[@-~]") ""))
    (setq s (substitute-string s (concat esc "[@-_]") ""))
    (remove #\RET s)))

(defvar *xygit-console-prompt-regexp*
  "(yes/no[^)\n]*)\\? *$\\|\\([Pp]assword\\|[Pp]assphrase\\|PIN\\|[Vv]erification code\\|[Pp]asscode\\)[^\n]*: *$"
  "Windows の ssh が疑似コンソールに出す質問 (最後の行) の正規表現。")

(defun xygit-console-prompt-p (text)
  "疑似コンソールの出力 TEXT の最後の行が質問なら t を返す。"
  (let* ((s (xygit-strip-escape-sequences text))
	 (pos (position #\LFD s :from-end t)))
    (and (string-match *xygit-console-prompt-regexp*
		       (string-trim " " (subseq s (if pos (1+ pos) 0))))
	 t)))

(defun xygit-error-text (output)
  "OUTPUT から、エラーメッセージに出す最後の数行を取り出す。"
  (let* ((max 2000)
	 (cut (> (length output) max))
	 (lines (split-string (if cut (subseq output (- (length output) max)) output)
			      #\LFD)))
    ;; 途中から始まる行
    (when cut
      (pop lines))
    (format nil "~{~A~^~%~}" (last lines 10))))

;;; リポジトリ

(defstruct xygit-repo
  kind		; :local :wsl :remote
  root		; git から見たルートのディレクトリ (末尾の / はなし)
  (git-dir nil)	; :local で、.git のディレクトリ
  vec)		; :wsl と :remote では、tramp のファイル名の要素

(defun xygit-git-program ()
  (or *xygit-git-program*
      (let ((file (find-program "git")))
	(unless file
	  (error "git が見つかりません。Git for Windows を入れるか、*xygit-git-program* を設定してください"))
	(map-slash-to-backslash file))))

(defun xygit-repo-file-name (repo path)
  "REPO のファイル PATH を、find-file に渡せる名前にする。"
  (let ((full (concat (string-right-trim "/" (xygit-repo-root repo)) "/" path)))
    (if (eq (xygit-repo-kind repo) :local)
	full
      (tramp-make-file-name (tramp-vec-with-path (xygit-repo-vec repo) full)))))

(defun xygit-check-file-names (repo paths)
  "手元か WSL の PATHS に、Shift_JIS にない文字を含む名前があればエラーにする。xyzzy の
ファイルの関数に渡すと名前が化けて (U+7BD2 は /t になる)、リポジトリの外のものも含む、
別のファイルを指すため。リモートのファイルは tramp が扱う。"
  (unless (eq (xygit-repo-kind repo) :remote)
    (dolist (path paths)
      (unless (si:shift-jis-string-p (xygit-repo-file-name repo path))
	(error "Shift_JIS にない文字を含む名前のファイルは、ここでは扱えません~%~A" path)))))

(defun xygit-repo-name (repo)
  (let ((name (file-namestring (string-right-trim "/" (xygit-repo-root repo)))))
    (if (eq (xygit-repo-kind repo) :local)
	name
      (concat (third (xygit-repo-vec repo)) ":" name))))

(defun xygit-repo-equal (a b)
  (and a b (string= (xygit-repo-file-name a "") (xygit-repo-file-name b ""))))

;;; git の実行

(defun xygit-command-line (args)
  (let ((line (format nil "~{~A~^ ~}" (mapcar #'quote-command-argument args))))
    (unless (si:shift-jis-string-p line)
      (error "Shift_JIS にない文字を含むので、git に渡せません~%~A" line))
    line))

(defun xygit-full-arguments (args)
  "git の ARGS に、必ず付けるオプションを足す。"
  (append (list "--no-pager")
	  ;; ファイル名の * や [ をパターンとして扱わせない。stash などは、中でパターンを
	  ;; 使うので付けられない
	  (and (or (member "--pathspec-from-file=-" args :test #'equal)
		   (member (car args) '("clean" "log" "grep") :test #'equal))
	       '("--literal-pathspecs"))
	  *xygit-default-arguments* *xygit-git-arguments* args))

(defun xygit-program-arguments (repo args)
  "REPO で git を ARGS で実行するプログラムと引数のリストを返す。"
  (let ((git-args (xygit-full-arguments args)))
    (if (eq (xygit-repo-kind repo) :wsl)
	(append (list (wsl-program) "-d" (third (xygit-repo-vec repo))
		      "--cd" (xygit-repo-root repo) "--exec" "env")
		(mapcar #'(lambda (x) (concat (car x) "=" (cdr x))) *xygit-environment*)
		(cons "git" git-args))
      (cons (xygit-git-program) git-args))))

(defun xygit-exec-directory (repo)
  (if (eq (xygit-repo-kind repo) :local)
      (xygit-repo-root repo)
    (user-homedir-pathname)))

(defun xygit-run-process (repo args input &optional (program (xygit-program-arguments repo args)))
  (let ((in (make-temp-file-name))
	(out (make-temp-file-name))
	(err (make-temp-file-name)))
    (unwind-protect
	(progn
	  (xygit-write-bytes in (or input ""))
	  (let ((code (call-process (xygit-command-line program)
				    :input in :output out :error err
				    :environ *xygit-environment*
				    :exec-directory (xygit-exec-directory repo)
				    :show :hide :wait t)))
	    (values code (xygit-read-bytes out) (xygit-decode (xygit-read-bytes err)))))
      (dolist (f (list in out err))
	(delete-file f :if-does-not-exist :skip :if-access-denied :skip)))))

(defvar *xygit-remote-script*
  (concat "t=$(mktemp -d) || exit 1\n"
	  "trap 'rm -rf \"$t\"' EXIT\n"
	  "cd -- \"$1\" || exit 1\n"
	  "shift\n"
	  "base64 -d > \"$t/i\" <<'XYGIT_EOF' || exit 1\n~A\nXYGIT_EOF\n"
	  "~{export ~A\n~}"
	  "command -v git >/dev/null 2>&1 || { echo 'git がありません'; exit 1; }\n"
	  "git \"$@\" < \"$t/i\" > \"$t/o\" 2> \"$t/e\"\n"
	  "echo \"XYGIT-CODE $?\"\n"
	  "base64 < \"$t/o\"\n"
	  "echo XYGIT-ERROR\n"
	  "base64 < \"$t/e\"\n"
	  "exit 0"))

(defun xygit-run-remote (repo args input)
  (multiple-value-bind (code output)
      (tramp-send-command
       (xygit-repo-vec repo)
       (format nil *xygit-remote-script*
	       (string-right-trim "\n" (si:base64-encode (or input "")))
	       (mapcar #'(lambda (x) (concat (car x) "=" (tramp-shell-quote (cdr x))))
		       *xygit-environment*))
       (cons (tramp-remote-path (tramp-vec-with-path (xygit-repo-vec repo)
						     (xygit-repo-root repo)))
	     (xygit-full-arguments args)))
    (unless (and (eql code 0)
		 (string-match "^XYGIT-CODE \\([0-9]+\\)\n" output))
      (error "~A~%~A" (xygit-repo-file-name repo "") (tramp-error-text output)))
    (let* ((status (parse-integer (match-string 1)))
	   (start (match-end 0))
	   (middle (string-match "^XYGIT-ERROR\n" output start)))
      (unless middle
	(error "~A~%git の出力を正しく受け取れませんでした" (xygit-repo-file-name repo "")))
      (let ((after (match-end 0)))
	(values status
		(si:base64-decode (subseq output start middle))
		(xygit-decode (si:base64-decode (subseq output after))))))))

(defvar *xygit-prefetched* nil
  "先にまとめて実行した git の結果。((引数 終了コード 標準出力 標準エラー出力) ...)")

(defvar *xygit-prefetch-script*
  (concat "t=$(mktemp -d) || exit 1\n"
	  "trap 'rm -rf \"$t\"' EXIT\n"
	  "~{export ~A\n~}"
	  "f() {\n"
	  "git \"$@\" < /dev/null > \"$t/o\" 2> \"$t/e\"\n"
	  "c=$?\n"
	  "echo \"$c $(($(wc -c < \"$t/o\"))) $(($(wc -c < \"$t/e\")))\"\n"
	  "cat \"$t/o\" \"$t/e\"\n"
	  "}\n"
	  "~{f~{ ~A~}\n~}"))

(defun xygit-prefetch-output (repo script)
  "SCRIPT を REPO で実行した標準出力 (バイト列) を返す。失敗したら nil。"
  (if (eq (xygit-repo-kind repo) :remote)
      (multiple-value-bind (code output)
	  (with-set-buffer
	    (tramp-send-command (xygit-repo-vec repo)
				(concat "cd -- \"$1\" || exit 1\n(\n" script ") | base64\n")
				(list (tramp-remote-path
				       (tramp-vec-with-path (xygit-repo-vec repo)
							    (xygit-repo-root repo))))))
	(and (eql code 0)
	     (si:base64-decode output)))
    (multiple-value-bind (code output)
	(xygit-run-process repo nil (xygit-encode script)
			   (list (wsl-program) "-d" (third (xygit-repo-vec repo))
				 "--cd" (xygit-repo-root repo) "--exec" "sh"))
      (and (eql code 0)
	   output))))

(defun xygit-prefetch (repo commands)
  "COMMANDS (引数のリストのリスト) をまとめて実行し、*xygit-prefetched* に入れる形で返す。
離れたところの git を 1 つずつ動かすと、そのたびに待たされるため。手元の git では何もしない。"
  (unless (eq (xygit-repo-kind repo) :local)
    (let ((output (xygit-prefetch-output
		   repo
		   (format nil *xygit-prefetch-script*
			   (mapcar #'(lambda (x) (concat (car x) "=" (tramp-shell-quote (cdr x))))
				   *xygit-environment*)
			   (mapcar #'(lambda (args)
				       (mapcar #'tramp-shell-quote (xygit-full-arguments args)))
				   commands))))
	  (start 0)
	  (result nil))
      ;; うまく受け取れなかったものは、あとで 1 つずつ実行する
      (dolist (args commands (nreverse result))
	(unless (and output
		     (eql (string-match "\\([0-9]+\\) \\([0-9]+\\) \\([0-9]+\\)\n" output start)
			  start))
	  (return (nreverse result)))
	(let* ((code (parse-integer (match-string 1)))
	       (middle (+ (match-end 0) (parse-integer (match-string 2))))
	       (end (+ middle (parse-integer (match-string 3)))))
	  (when (> end (length output))
	    (return (nreverse result)))
	  (push (list args code (subseq output (match-end 0) middle)
		      (xygit-decode (subseq output middle end)))
		result)
	  (setq start end))))))

(defun xygit-run (repo args &optional input)
  "REPO で git を ARGS で実行し、終わるまで待つ。INPUT (バイト列) は標準入力に渡す。
終了コード、標準出力 (バイト列)、標準エラー出力 (文字列) を多値で返す。"
  (let ((fetched (and (null input)
		      (assoc args *xygit-prefetched* :test #'equal))))
    (cond (fetched
	   (values-list (cdr fetched)))
	  ((eq (xygit-repo-kind repo) :remote)
	   (with-set-buffer
	     (xygit-run-remote repo args input)))
	  (t
	   (xygit-run-process repo args input)))))

(defun xygit-output (repo args)
  "git の標準出力を文字列で返す。失敗したら nil。"
  (multiple-value-bind (code out)
      (xygit-run repo args)
    (and (eql code 0)
	 (xygit-decode out))))

(defun xygit-output-line (repo args)
  (let ((out (xygit-output repo args)))
    (and out (string-right-trim "\r\n" out))))

(defun xygit-paths-input (paths)
  "PATHS を、--pathspec-from-file=- --pathspec-file-nul で渡す形にする。"
  (xygit-encode (format nil "~{~A~^~C~}"
			(mapcan #'(lambda (p) (list p (code-char 0))) paths))))

(defvar *xygit-paths-options* '("--pathspec-from-file=-" "--pathspec-file-nul"))

;;; 実行の記録

(defvar *xygit-process-buffer* "*xygit-process*")

(defun xygit-log-command (args code text)
  (save-excursion
    (set-buffer (get-buffer-create *xygit-process-buffer*))
    (setq need-not-save t)
    (setq buffer-read-only nil)
    (goto-char (point-max))
    (insert (format nil "$ git ~{~A~^ ~}~%" (mapcar #'quote-command-argument args)))
    (let ((text (string-right-trim "\r\n" (substitute-string text "\r" "\n"))))
      (unless (string= text "")
	(insert text "\n")))
    (unless (eql code 0)
      (insert (format nil "(終了コード ~A)~%" code)))
    (insert "\n")
    (setq buffer-read-only t)
    (set-buffer-modified-p nil)))

(defun xygit-show-process ()
  "実行した git のコマンドと出力を表示する。"
  (interactive)
  (pop-to-buffer (get-buffer-create *xygit-process-buffer*) t)
  (goto-char (point-max)))

(defun xygit-failed (args text)
  (error "git ~A に失敗しました~%~A~%~%くわしくは $ で確認できます"
	 (or (find-if #'(lambda (a) (not (string-match "^-" a))) args) "")
	 (xygit-error-text text)))

(defun xygit-do (repo args &optional input)
  "変更を加える git のコマンドを実行する。記録に残し、失敗したらエラーにする。"
  (multiple-value-bind (code out err)
      (xygit-run repo args input)
    (let ((text (concat (xygit-decode out) err)))
      (xygit-log-command args code text)
      (unless (eql code 0)
	(xygit-failed args text))
      text)))

;; 動いている (プロセス . リポジトリ)
;;; 時間のかかるコマンド (コミット、プッシュなど)
;;;
;;; 終わるのを待たずに git を動かし、タイマー (xygit-poll-jobs) で様子を見る。
;;;
;;; パスワードなどの入力
;;; - git と ssh は、端末がないと askpass (GIT_ASKPASS と SSH_ASKPASS のプログラム) を呼ぶ。
;;;   askpass のスクリプトは質問をファイル q に書いて、答えを待つ。答えはファイルに書かない。
;;; - ローカルでは、git を疑似コンソールで動かし、答えはそこから askpass に渡す。Windows の
;;;   OpenSSH は askpass を使わずに、疑似コンソールに直接質問する。
;;; - WSL とリモートでは、tramp の接続のシェルから git を裏で動かし、答えは名前つきパイプで
;;;   渡す。接続のシェルの中 (組み込みの printf) で書くので、ps などにも出ない。
;;; - 質問したのが git なら文面を信用できるので、答えを覚える。ssh の質問は、サーバーが
;;;   文面を決められるので、覚えない。

(defstruct xygit-job
  repo args callback
  (target nil)		; クローンで作るリポジトリ。質問の表示と答えの記憶に、REPO の代わりに使う
  (process nil)		; ローカルの git
  (buffer nil)		; ローカルの git の出力
  (directory nil)	; askpass などを置く一時ディレクトリ (リモートではリモートのパス)
  (console "")		; 疑似コンソールの出力のうち、まだ調べていないもの
  (askpass-used nil)	; askpass で質問されたら t
  (question nil)	; まだ答えていない質問 (質問したもの . 文面)
  (passwords nil)	; 答えた秘密の文字列 ((キー . 答え) ...)
  (cancelled nil)	; 中止した時刻 (get-internal-real-time)
  (killed nil)		; 強制的に止めた時刻
  (mark nil)		; ローカルの git を探すための目印
  (keep-connection nil)
  (held nil)		; 本体に更新を調べさせていないバッファ ((バッファ . 元の値) ...)
  (next 0))		; 次に様子を見る時刻

(defvar *xygit-running* nil)	; 動いている xygit-job のリスト

(defvar *xygit-reading* nil)	; メニューのキーを待っている間は t

(defvar *xygit-polling* nil)

(defvar *xygit-poll-interval* 0.2)

;; $0 の名前 (git か ssh) で、質問したものを区別する
(defvar *xygit-local-askpass-script*
  (concat "#!/bin/sh\n"
	  "d=${0%/*}\n"
	  "{ echo \"${0##*/}\"; printf '%s' \"$1\"; } > \"$d/q.tmp\" && mv \"$d/q.tmp\" \"$d/q\" || exit 1\n"
	  ;; msys のプログラムは疑似コンソールから読めないので、cmd.exe で読む
	  "r=$(MSYS_NO_PATHCONV=1 \"$COMSPEC\" /d /v:off /c "
	  "'chcp 65001>nul&set XYGIT_ANSWER=&set /p XYGIT_ANSWER=<con&set XYGIT_ANSWER 2>nul' | tr -d '\\r')\n"
	  ;; 答えは 16 進数で受け取る。cmd.exe は、日本語や一部の記号をそのまま渡せない
	  "case $r in XYGIT_ANSWER=?*) printf \"$(printf '%s' \"${r#XYGIT_ANSWER=}\" | sed 's/../\\\\x&/g')\"; echo;; *) exit 1;; esac\n"))

(defun xygit-find-job (repo)
  (find repo *xygit-running* :key #'xygit-job-repo :test #'xygit-repo-equal))

;;; 本体は、ウィンドウがアクティブになったときなどに、開いているファイルが書き換わっていないか
;;; を調べて、読み直すかを聞く。git が書き換えたものは、終わったあとに xygit が読み直すので、
;;; 動いている間は調べさせない。編集中のものは読み直さないので、そのまま調べさせる。

(defun xygit-hold-buffers (repo)
  "REPO の変更していないバッファを、本体に調べさせないようにする。xygit-release-buffers に
渡すリストを返す。"
  ;; リモートのバッファの実体は作業用コピーで、git は書き換えない
  (unless (eq (xygit-repo-kind repo) :remote)
    (mapcan #'(lambda (b)
		(save-excursion
		  (set-buffer b)
		  (when (and verify-visited-file-modtime
			     (not (buffer-modified-p b)))
		    (prog1
			(list (cons b verify-visited-file-modtime))
		      (setq verify-visited-file-modtime nil)))))
	    (xygit-repo-buffers repo))))

(defun xygit-release-buffers (held)
  (dolist (x held)
    (unless (deleted-buffer-p (car x))
      (save-excursion
	(set-buffer (car x))
	(setq verify-visited-file-modtime (cdr x))))))

(defun xygit-start (repo args callback &optional message-text target)
  "git を ARGS で実行し、終わるのを待たずに戻る。終わったら CALLBACK を (成功したか 出力)
で呼ぶ。MESSAGE-TEXT は、標準入力 (-F -) で渡すコミットメッセージ。TARGET は、クローンで
作るリポジトリ (REPO は、それを置くディレクトリ)。"
  (when (xygit-find-job repo)
    (error "このリポジトリでは、まだ git が動いています (C-g で中止)"))
  (let ((job (make-xygit-job :repo repo :args args :callback callback :target target))
	(started nil))
    (unwind-protect
	(progn
	  ;; クローンでは、REPO はリポジトリではなく、それを置くディレクトリ
	  (unless target
	    (setf (xygit-job-held job) (xygit-hold-buffers repo)))
	  (if (eq (xygit-repo-kind repo) :local)
	      (xygit-start-local job message-text)
	    (xygit-start-remote job message-text))
	  (push job *xygit-running*)
	  (setq started t))
      (unless started
	(xygit-release-buffers (xygit-job-held job))))
    (message "git ~A... (C-g で中止)" (car args))
    (xygit-schedule-poll)
    job))

(defun xygit-schedule-poll ()
  (stop-timer 'xygit-poll-jobs)
  (when *xygit-running*
    (start-timer *xygit-poll-interval* 'xygit-poll-jobs t)))

(defun xygit-poll-jobs ()
  "動いている git の様子を見る。タイマーから呼ばれる。"
  (unless *xygit-polling*
    (let ((*xygit-polling* t))
      (dolist (job (copy-list *xygit-running*))
	(when (and (member job *xygit-running*)
		   (>= (get-internal-real-time) (xygit-job-next job)))
	  (handler-case
	      (save-excursion
		(if (eq (xygit-repo-kind (xygit-job-repo job)) :local)
		    (xygit-poll-local job)
		  (xygit-poll-remote job)))
	    (quit (c)
	      (xygit-cancel-job job))
	    (error (c)
	      (xygit-job-failed job (format nil "~A" c)))))))
    (xygit-schedule-poll)))

(defun xygit-job-failed (job text)
  "様子を見られなくなった JOB を終わらせる。"
  (when (member job *xygit-running*)
    (let ((process (xygit-job-process job)))
      (if (and process (eq (process-status process) :run))
	  (xygit-kill-local job)
	(xygit-finish-job job nil text)))))

(defun xygit-finish-job (job code text)
  "終わった JOB の後始末をして、CALLBACK を呼ぶ。"
  (when (member job *xygit-running*)
    (setq *xygit-running* (delete job *xygit-running*))
    (let ((repo (xygit-job-repo job))
	  (ok (eql code 0))
	  (cancelled (xygit-job-cancelled job)))
      ;; CALLBACK が続けて別の git を動かすこともあるので、先に読み直す。失敗や中止でも、
      ;; 途中まで書き換えていることがある
      (when (xygit-job-held job)
	(xygit-release-buffers (xygit-job-held job))
	(xygit-revert-buffers repo))
      (when (and cancelled (not ok))
	(setq text (concat "中止しました\n" text)))
      ;; 間違えたパスワードを使い続けないように、成功したときだけ覚える
      (dolist (x (xygit-job-passwords job))
	(if ok
	    (secret-put :xygit (car x) (cdr x))
	  (unless cancelled
	    (secret-forget :xygit (car x)))))
      (setf (xygit-job-passwords job) nil)
      (setf (xygit-job-console job) "")
      (when (and (eq (xygit-repo-kind repo) :wsl)
		 (not (xygit-job-keep-connection job)))
	;; 接続が残っていると、WSL が止まらない
	(ignore-errors (xygit-close-connection repo)))
      (xygit-log-command (xygit-job-args job) code text)
      (funcall (xygit-job-callback job) ok text))))

(defun xygit-cancel-job (job)
  "JOB の git を止める。もう一度呼ぶか、止まらないまま数秒たったら強制的に止める。"
  (when (member job *xygit-running*)
    (let ((force (xygit-job-cancelled job)))
      (unless force
	(setf (xygit-job-cancelled job) (get-internal-real-time)))
      (setf (xygit-job-question job) nil)
      (setf (xygit-job-next job) 0)
      (message "git ~A を中止しています..." (car (xygit-job-args job)))
      (cond ((not (eq (xygit-repo-kind (xygit-job-repo job)) :local))
	     (xygit-signal-remote job (if force "KILL" "TERM")))
	    ((or force (not (xygit-job-directory job)))
	     (xygit-kill-local job))
	    (t
	     ;; Ctrl+Break。質問の答えを待っている askpass には、Ctrl+C も送る
	     (ignore-errors (signal-process (xygit-job-process job)))
	     (ignore-errors
	      (process-send-console-string (xygit-job-process job)
					   (string (code-char 3)))))))))

(defun xygit-overdue-p (job seconds)
  "中止してから SECONDS 秒たっても止まっていなければ t を返す。"
  (and (xygit-job-cancelled job)
       (not (xygit-job-killed job))
       (> (- (get-internal-real-time) (xygit-job-cancelled job))
	  (* seconds internal-time-units-per-second))))

(defun xygit-cancel ()
  "いまのリポジトリで動いている git を中止する。動いていなければ、普通の C-g。"
  (interactive)
  (let ((job (and xygit-repo (xygit-find-job xygit-repo))))
    (if job
	(xygit-cancel-job job)
      (quit))))

;;; 質問に答える

(defvar *xygit-yes-no-regexp* "(yes/no\\(/\\[fingerprint\\]\\)?)")

(defun xygit-can-ask-p ()
  "いま利用者に質問してよければ t を返す。ミニバッファなどの入力の途中には割り込まない。"
  (not (or *xygit-reading*
	   (minibuffer-window-p (selected-window))
	   (si:kbd-macro-running-p))))

(defun xygit-clean-question (text)
  "質問の文面から、改行以外の制御文字を取り除き、長すぎれば切る。"
  (let ((s (string-trim " \n" (remove-if #'(lambda (c)
					     (and (char< c #\SPC) (char/= c #\LFD)))
					 text))))
    (if (> (length s) 2000) (subseq s 0 2000) s)))

(defun xygit-answer (job source text)
  "SOURCE (\"git\" か \"ssh\") の質問 TEXT に答える文字列を返す。やめるときは quit する。"
  (let* ((text (xygit-clean-question text))
	 (repo (or (xygit-job-target job) (xygit-job-repo job)))
	 (name (xygit-repo-name repo))
	 (prompt (format nil "~A: ~A" name (substitute-string text "\n" " "))))
    (cond ((and (string/= source "git")
		(string-match *xygit-yes-no-regexp* text))
	   (if (yes-or-no-p "~A~%~A" name text) "yes" "no"))
	  ((string/= source "git")
	   (read-secret-string prompt :caption "xygit"))
	  (t
	   (let* ((key (format nil "xygit ~A: ~A"
			       (xygit-repo-file-name repo "") text))
		  ;; 同じことをもう一度聞かれたら、前の答えは間違い
		  (again (assoc key (xygit-job-passwords job) :test #'equal))
		  (answer (or (and (not again) (secret-get :xygit key))
			      (read-secret-string prompt :show (string-match "^Username " text)
						  :caption "xygit"))))
	     (setf (xygit-job-passwords job)
		   (cons (cons key answer) (delete again (xygit-job-passwords job))))
	     answer)))))

(defun xygit-answer-question (job sender)
  "JOB に質問があって、いま聞けるなら、答えを SENDER に渡す。"
  (let ((question (xygit-job-question job)))
    (when (and question
	       (not (xygit-job-cancelled job))
	       (xygit-can-ask-p))
      (setf (xygit-job-question job) nil)
      (let ((answer (xygit-answer job (car question) (cdr question))))
	(message "git ~A... (C-g で中止)" (car (xygit-job-args job)))
	(funcall sender answer)))))

(defun xygit-parse-question (bytes)
  "askpass が書いた「質問したもの、改行、文面」を分ける。"
  (let* ((text (xygit-decode bytes))
	 (pos (or (position #\LFD text) (length text))))
    (cons (if (string= (subseq text 0 pos) "git") "git" "ssh")
	  (subseq text (min (length text) (1+ pos))))))

;;; ローカル

(defun xygit-start-local (job message-text)
  (let* ((repo (xygit-job-repo job))
	 (args (xygit-job-args job))
	 (dir (string-right-trim "/" (map-backslash-to-slash
				      (make-temp-file-name "xygit" nil nil t))))
	 (buffer (create-new-buffer " *xygit-run*"))
	 (process nil))
    (setf (xygit-job-directory job) dir)
    (setf (xygit-job-mark job) (pathname-name dir))
    (setf (xygit-job-buffer job) buffer)
    (save-excursion
      (set-buffer buffer)
      (setq need-not-save t))
    (handler-case
	(progn
	  (when message-text
	    (xygit-write-bytes (concat dir "/message") (xygit-encode message-text))
	    (setq args (substitute (concat dir "/message") "-" args :test #'equal)))
	  (dolist (name '("git" "ssh"))
	    (xygit-write-bytes (concat dir "/" name) *xygit-local-askpass-script*))
	  (flet ((start (console)
		   (make-process
		    (xygit-command-line
		     (xygit-program-arguments
		      repo (append (list "-c" (concat "xygit.job=" (xygit-job-mark job))) args)))
		    :output buffer
		    :environ (append (and console
					  `(("GIT_ASKPASS" . ,(concat dir "/git"))
					    ("SSH_ASKPASS" . ,(concat dir "/ssh"))
					    ("DISPLAY" . ,(or (si:getenv "DISPLAY") ":0"))))
				     *xygit-environment*)
		    :exec-directory (xygit-exec-directory repo)
		    :incode *encoding-utf8n* :outcode *encoding-utf8n*
		    :eol-code *eol-lf* :show :hide :pseudo-console console)))
	    (setq process (or (ignore-errors (start t))
			      ;; 疑似コンソールのない Windows。入力には答えられない
			      (prog1 (start nil)
				(xygit-delete-job-directory job))))))
      (error (c)
	(xygit-delete-job-directory job)
	(delete-buffer buffer)
	(error c)))
    (setf (xygit-job-process job) process)
    (when (xygit-job-directory job)
      (set-process-console-filter
       process
       #'(lambda (p string)
	   ;; askpass で答えた文字もここに出るので、使わなければ捨てる
	   (unless (xygit-job-askpass-used job)
	     (let ((s (concat (xygit-job-console job) string)))
	       (setf (xygit-job-console job)
		     (subseq s (max 0 (- (length s) 8000)))))))))
    (set-process-sentinel
     process
     #'(lambda (p)
	 (let ((code (process-exit-code p))
	       (text (save-excursion
		       (set-buffer buffer)
		       (buffer-substring (point-min) (point-max)))))
	   (delete-buffer buffer)
	   (xygit-delete-job-directory job)
	   (xygit-finish-job job code text))))))

(defun xygit-delete-job-directory (job)
  (let ((dir (xygit-job-directory job)))
    (when dir
      (setf (xygit-job-directory job) nil)
      (dolist (name '("git" "ssh" "message" "q" "q.tmp"))
	(delete-file (concat dir "/" name) :if-does-not-exist :skip :if-access-denied :skip))
      (ignore-errors (delete-directory dir)))))

(defun xygit-kill-local (job)
  "git を、git が動かしたものも含めて強制的に止める。"
  (setf (xygit-job-killed job) (get-internal-real-time))
  ;; kill-process で止まるのは、git を動かしている xyzzyenv だけなので、コマンドラインの目印で
  ;; git を探して、その子プロセスごと止める。止まったら sentinel が呼ばれる
  (handler-case
      (call-process
       (concat (quote-command-argument
		(merge-pathnames "System32/WindowsPowerShell/v1.0/powershell.exe"
				 (si:getenv "SystemRoot")))
	       (format nil " -NoProfile -NonInteractive -Command \"Get-CimInstance Win32_Process | Where-Object { $_.ProcessId -ne $PID -and $_.CommandLine -like '*xygit.job=~A*' } | ForEach-Object { taskkill.exe /F /T /PID $_.ProcessId }\""
		       (xygit-job-mark job)))
       :show :hide)
    (error (c)
      (ignore-errors (kill-process (xygit-job-process job))))))

(defun xygit-poll-local (job)
  (let ((dir (xygit-job-directory job))
	(process (xygit-job-process job)))
    ;; どうしても止められないものは、あきらめて切り離す
    (when (and (xygit-job-killed job)
	       (> (- (get-internal-real-time) (xygit-job-killed job))
		  (* 8 internal-time-units-per-second)))
      (set-process-sentinel process nil)
      (xygit-finish-job job nil "git が終わりません。タスクマネージャーで確認してください"))
    (when (and dir (eq (process-status process) :run))
      (let ((file (concat dir "/q")))
	(cond ((xygit-overdue-p job 3)
	       (xygit-kill-local job))
	      ((xygit-job-question job))
	      ((file-exist-p file)
	       (setf (xygit-job-askpass-used job) t)
	       (setf (xygit-job-console job) "")
	       (setf (xygit-job-question job)
		     (xygit-parse-question (xygit-read-bytes file)))
	       (delete-file file :if-does-not-exist :skip))
	      ((and (not (xygit-job-askpass-used job))
		    (xygit-console-prompt-p (xygit-job-console job)))
	       (setf (xygit-job-question job)
		     (cons "ssh" (xygit-strip-escape-sequences (xygit-job-console job))))
	       (setf (xygit-job-console job) ""))))
      (xygit-answer-question
       job #'(lambda (answer)
	       (process-send-console-string
		process
		(concat (if (xygit-job-askpass-used job) (xygit-hex answer) answer) "\r")))))))

(defun xygit-hex (string)
  "STRING の UTF-8 のバイト列を 16 進数で返す。"
  (let ((bytes (xygit-encode string)))
    ;; cmd.exe の set /p が読めるのは 1021 文字まで
    (when (> (length bytes) 510)
      (error "答えが長すぎます。Git Credential Manager などを使ってください"))
    (format nil "~{~2,'0x~}" (map 'list #'char-code bytes))))

;;; WSL とリモート

;; $1: 作業ツリー、残り: git の引数
(defvar *xygit-job-script*
  (concat "umask 077\n"
	  "t=$(mktemp -d) || exit 1\n"
	  "fail() { rm -rf \"$t\"; exit 1; }\n"
	  "cd -- \"$1\" || fail\n"
	  "shift\n"
	  "~{export ~A\n~}"
	  "command -v git >/dev/null 2>&1 || { echo 'git がありません'; fail; }\n"
	  "base64 -d > \"$t/i\" <<'XYGIT_EOF' || fail\n~A\nXYGIT_EOF\n"
	  "cat > \"$t/git\" <<'XYGIT_EOF' || fail\n"
	  "#!/bin/sh\n"
	  "d=${0%/*}\n"
	  ;; 先に開いておくと、答えを書く側が待たされない
	  "exec 3<> \"$d/a\" || exit 1\n"
	  "{ echo \"${0##*/}\"; printf '%s' \"$1\"; } > \"$d/q.tmp\" && mv \"$d/q.tmp\" \"$d/q\" || exit 1\n"
	  "IFS= read -r x <&3 || exit 1\n"
	  "printf '%s\\n' \"$x\"\n"
	  "XYGIT_EOF\n"
	  "cp \"$t/git\" \"$t/ssh\" && chmod 700 \"$t/git\" \"$t/ssh\" && mkfifo \"$t/a\" || fail\n"
	  "cat > \"$t/run\" <<'XYGIT_EOF' || fail\n"
	  "t=$1\n"
	  "shift\n"
	  "done_() { echo \"$1\" > \"$t/c.tmp\"; mv \"$t/c.tmp\" \"$t/c\"; exit; }\n"
	  ;; 中止されたときも、終わったことを残す (終わったプロセスを片付けないコンテナでは、
	  ;; kill -0 で調べられない)。trap は、同じシグナルを受けた git が終わってから動く
	  "trap 'done_ 143' TERM\n"
	  "echo $$ > \"$t/pid\"\n"
	  "git \"$@\" < \"$t/i\" > \"$t/o\" 2>&1\n"
	  "done_ $?\n"
	  "XYGIT_EOF\n"
	  "export GIT_ASKPASS=\"$t/git\" SSH_ASKPASS=\"$t/ssh\" DISPLAY=\"${DISPLAY:-:0}\"\n"
	  ;; 中止するときにまとめて止められるように、別のプロセスグループで動かす
	  "if command -v setsid >/dev/null 2>&1; then\n"
	  "setsid sh \"$t/run\" \"$t\" \"$@\" < /dev/null > /dev/null 2>&1 &\n"
	  "else\n"
	  "(set -m; sh \"$t/run\" \"$t\" \"$@\" < /dev/null > /dev/null 2>&1 &)\n"
	  "fi\n"
	  "echo \"XYGIT-JOB $t\"\n"
	  "exit 0"))

;; $1: 一時ディレクトリ
(defvar *xygit-poll-script*
  (concat "t=$1\n"
	  "done_() {\n"
	  "printf '\\nXYGIT-DONE %s\\n' \"$1\"\n"
	  "base64 < \"$t/o\"\n"
	  "echo XYGIT-END\n"
	  "rm -rf \"$t\"\n"
	  "}\n"
	  "if [ ! -d \"$t\" ]; then printf '\\nXYGIT-DONE 255\\nXYGIT-END\\n'\n"
	  "elif [ -f \"$t/c\" ]; then done_ \"$(cat \"$t/c\")\"\n"
	  "elif [ -f \"$t/pid\" ] && ! kill -0 \"$(cat \"$t/pid\")\" 2>/dev/null; then\n"
	  "if [ -f \"$t/c\" ]; then done_ \"$(cat \"$t/c\")\"; else done_ 143; fi\n"
	  "elif [ -f \"$t/q\" ]; then\n"
	  "printf '\\nXYGIT-ASK\\n'\n"
	  "base64 < \"$t/q\"\n"
	  "echo XYGIT-END\n"
	  "rm -f \"$t/q\"\n"
	  "else printf '\\nXYGIT-RUN\\n'\n"
	  "fi\n"
	  "exit 0"))

(defvar *xygit-signal-script*
  (concat "p=$(cat \"$1/pid\") || exit 0\n"
	  "kill -~A -- \"-$p\" 2>/dev/null || kill -~A \"$p\" 2>/dev/null\n"
	  ;; 強制的に止めると、run は何も残せない
	  "[ ~:*~A = KILL ] && [ ! -f \"$1/c\" ] && echo 137 > \"$1/c\"\n"
	  "exit 0"))

;; 1<> は、読む側がいなくても待たされない
(defvar *xygit-answer-script* "printf '%s\\n' \"$2\" 1<> \"$1/a\"")

(defun xygit-connection (repo)
  (find (tramp-connection-id (xygit-repo-vec repo)) *tramp-connections*
	:key #'tramp-connection-key :test #'equal))

(defun xygit-close-connection (repo)
  (let ((conn (xygit-connection repo)))
    (when (and conn (not (tramp-connection-busy conn)))
      (tramp-close-connection conn))))

(defun xygit-send-script (job script &rest args)
  (with-set-buffer
    (tramp-send-command (xygit-repo-vec (xygit-job-repo job)) script args)))

(defun xygit-remote-root (repo)
  (if (eq (xygit-repo-kind repo) :wsl)
      (xygit-repo-root repo)
    (tramp-remote-path (tramp-vec-with-path (xygit-repo-vec repo) (xygit-repo-root repo)))))

(defun xygit-start-remote (job message-text)
  (let ((repo (xygit-job-repo job)))
    (setf (xygit-job-keep-connection job) (and (xygit-connection repo) t))
    (multiple-value-bind (code output)
	(apply #'xygit-send-script job
	       (format nil *xygit-job-script*
		       (mapcar #'(lambda (x) (concat (car x) "=" (tramp-shell-quote (cdr x))))
			       *xygit-environment*)
		       (string-right-trim "\n" (si:base64-encode
						(xygit-encode (or message-text "")))))
	       (xygit-remote-root repo)
	       (xygit-full-arguments (xygit-job-args job)))
      (unless (and (eql code 0)
		   (string-match "XYGIT-JOB \\(/[^\n]*[^/\n]\\)\n?$" output))
	(error "~A~%~A" (xygit-repo-file-name repo "") (tramp-error-text output)))
      (setf (xygit-job-directory job) (match-string 1)))))

(defun xygit-signal-remote (job signal)
  (setf (xygit-job-killed job) (string= signal "KILL"))
  (let ((conn (xygit-connection (xygit-job-repo job))))
    (if (and conn (tramp-connection-busy conn))
	;; いまは送れないので、次に様子を見るときに送る
	(setf (xygit-job-cancelled job) 0
	      (xygit-job-killed job) nil)
      (xygit-send-script job (format nil *xygit-signal-script* signal signal)
			 (xygit-job-directory job)))))

(defun xygit-poll-remote (job)
  (let ((conn (xygit-connection (xygit-job-repo job)))
	(start (get-internal-real-time))
	;; 接続が切れていたらつなぎ直すが、ここではパスワードを聞かない
	(*tramp-no-prompt* t))
    (declare (special *tramp-no-prompt*))
    (unless (and conn (tramp-connection-busy conn))
      (cond ((xygit-overdue-p job 3)
	     (xygit-signal-remote job "KILL"))
	    ((xygit-job-question job))
	    (t
	     (multiple-value-bind (code output)
		 (xygit-send-script job *xygit-poll-script* (xygit-job-directory job))
	       (cond ((string-match "\nXYGIT-DONE \\([0-9]+\\)\n" output)
		      (let* ((status (parse-integer (match-string 1)))
			     (from (match-end 0))
			     (end (or (string-match "^XYGIT-END\n" output from) from)))
			(xygit-finish-job
			 job status
			 (xygit-decode (si:base64-decode (subseq output from end))))))
		     ((string-match "\nXYGIT-ASK\n" output)
		      (let* ((from (match-end 0))
			     (end (or (string-match "^XYGIT-END\n" output from)
				      (length output))))
			(setf (xygit-job-question job)
			      (xygit-parse-question
			       (si:base64-decode (subseq output from end))))))))
	     ;; 遅い回線では、間を空ける
	     (let ((now (get-internal-real-time)))
	       (setf (xygit-job-next job)
		     (+ now (min (* 5 internal-time-units-per-second)
				 (* 4 (- now start))))))))
      (let ((*tramp-no-prompt* nil))
	(declare (special *tramp-no-prompt*))
	(xygit-answer-question
	 job #'(lambda (answer)
		 (xygit-send-script job *xygit-answer-script*
				    (xygit-job-directory job) answer)))))))

(defun xygit-start-and-refresh (repo args &optional message-text on-success note)
  "git を実行し、終わったら画面を更新して結果を表示する。NOTE は、成功したときに呼び、代わりに
表示する文字列か nil を返す関数。"
  (xygit-start repo args
	       #'(lambda (ok text)
		   (when (and ok on-success)
		     (funcall on-success))
		   (xygit-after-change repo)
		   (cond (ok
			  (message "~A" (or (and note (funcall note))
					    (format nil "git ~A: 終わりました" (car args)))))
			 ((string-match "^中止しました\n" text)
			  (message "git ~A を中止しました" (car args)))
			 (t
			  (message "git ~A に失敗しました: ~A ($ で確認)"
				(car args) (xygit-error-summary text))
			  (ding))))
	       message-text))

(defun xygit-error-summary (text)
  "git の出力から、失敗の理由が書かれていそうな行を選ぶ。"
  (or (find-if #'(lambda (l) (string-match "^\\(fatal\\|error\\|CONFLICT\\| ! \\)" l))
	       (xygit-lines text))
      (xygit-first-line text)))

;;; リポジトリを探す

;; ファイルの過去の版のバッファなら、(リポジトリ コミット パス 開く前のバッファ)
(defvar-local xygit-blob nil)

;; 上のディレクトリも含めて、リポジトリがないとき。.git が壊れているときのメッセージ
;; (not a git repository: 場所) には一致させない
(defvar *xygit-no-repository-regexp* "not a git repository (or any")

(defun xygit-directory-location ()
  "カレントバッファのディレクトリを (種類 パス VEC) で返す。"
  ;; tramp を読み込んでいなければ、リモートのバッファもない
  (let ((vec (and (modulep "tramp") (tramp-buffer-directory-vec (selected-buffer)))))
    (cond (vec
	   (list :remote (tramp-remote-path vec) vec))
	  ((wsl-file-name-p (default-directory))
	   (xygit-require-tramp)
	   (setq vec (tramp-wsl-vec (default-directory)))
	   (list :wsl (fifth vec) vec))
	  (t
	   (list :local (default-directory) nil)))))

(defun xygit-location-repo (location)
  "LOCATION (種類 パス VEC) のディレクトリをルートとする xygit-repo を返す。git では調べない。"
  (multiple-value-bind (kind path vec)
      (values-list location)
    (make-xygit-repo :kind kind :vec vec
		     :root (if (string-match "^\\([A-Za-z]:\\)?/$" path)
			       path
			     (string-right-trim "/" path)))))

(defun xygit-rev-parse (repo &rest options)
  "REPO のディレクトリで git rev-parse を実行し、xygit-run と同じ値を返す。リポジトリでない
ことはメッセージで見分けるので、翻訳させない。"
  (let ((*xygit-environment* (cons '("LC_ALL" . "C") *xygit-environment*)))
    (xygit-run repo (cons "rev-parse" options))))

(defun xygit-find-repo (&optional missing)
  "カレントバッファのディレクトリを含むリポジトリを返す。リポジトリの中でなければ、MISSING が
あれば、そのディレクトリの xygit-repo を渡して呼んだ値を返し、なければエラーにする。"
  (when xygit-blob
    (return-from xygit-find-repo (first xygit-blob)))
  (let ((repo (xygit-location-repo (xygit-directory-location))))
    (multiple-value-bind (code out err)
	(xygit-rev-parse repo "--show-toplevel" "--absolute-git-dir")
      (let* ((lines (xygit-lines (substitute-string (xygit-decode out) "\r" "")))
	     (root (or (first lines) "")))
	(cond ((and (eql code 0) (string/= root ""))
	       (setf (xygit-repo-root repo) root
		     (xygit-repo-git-dir repo) (and (eq (xygit-repo-kind repo) :local)
						    (second lines)))
	       repo)
	      ((and missing (string-match *xygit-no-repository-regexp* err))
	       (funcall missing repo))
	      ((string-match "not a git repository" err)
	       (error "~A~%Git のリポジトリではありません" (xygit-repo-file-name repo "")))
	      (t
	       (error "~A~%~A" (xygit-repo-file-name repo "")
		      (if (string= err "")
			  "作業ツリーのないリポジトリには対応していません"
			(xygit-error-text err)))))))))

;;; 状態の解析

(defstruct xygit-entry
  area		; :untracked :unstaged :staged :unmerged
  code		; "M" "A" "D" "R" など (:unmerged では "UU" など)
  path
  orig)		; 名前を変えたときの元の名前

(defstruct xygit-status
  (head nil)	; ブランチの名前。切り離されていれば nil
  (oid nil)	; コミットがなければ nil
  (upstream nil)
  (ahead 0)
  (behind 0)
  (entries nil))

(defun xygit-nth-field (line n)
  "空白で区切った N 番目から後ろを返す。"
  (let ((pos 0))
    (dotimes (i n (subseq line pos))
      (setq pos (1+ (or (position #\SPC line :start pos)
			(return "")))))))

(defun xygit-parse-status (output)
  "git status --porcelain=v2 --branch -z の出力を xygit-status にする。"
  (let ((status (make-xygit-status))
	(records (split-string output (code-char 0) t))
	(entries nil))
    (loop
      (unless records
	(return))
      (let* ((line (pop records))
	     (type (and (plusp (length line)) (char line 0))))
	(cond ((null type))
	      ((string-match "^# branch\\.oid \\(.+\\)$" line)
	       (let ((oid (match-string 1)))
		 (unless (string= oid "(initial)")
		   (setf (xygit-status-oid status) oid))))
	      ((string-match "^# branch\\.head \\(.+\\)$" line)
	       (let ((head (match-string 1)))
		 (unless (string= head "(detached)")
		   (setf (xygit-status-head status) head))))
	      ((string-match "^# branch\\.upstream \\(.+\\)$" line)
	       (setf (xygit-status-upstream status) (match-string 1)))
	      ((string-match "^# branch\\.ab \\+\\([0-9]+\\) -\\([0-9]+\\)$" line)
	       (let ((ahead (match-string 1)) (behind (match-string 2)))
		 (setf (xygit-status-ahead status) (parse-integer ahead)
		       (xygit-status-behind status) (parse-integer behind))))
	      ((char= type #\?)
	       (push (make-xygit-entry :area :untracked :code "?" :path (subseq line 2))
		     entries))
	      ((char= type #\u)
	       (push (make-xygit-entry :area :unmerged :code (subseq line 2 4)
				       :path (xygit-nth-field line 10))
		     entries))
	      ((or (char= type #\1) (char= type #\2))
	       (let* ((x (char line 2))
		      (y (char line 3))
		      (path (xygit-nth-field line (if (char= type #\1) 8 9)))
		      (orig (and (char= type #\2) (pop records))))
		 (unless (char= x #\.)
		   (push (make-xygit-entry :area :staged :code (string x) :path path
					   :orig (and (find x "RC") orig))
			 entries))
		 (unless (char= y #\.)
		   (push (make-xygit-entry :area :unstaged :code (string y) :path path
					   :orig (and (find y "RC") orig))
			 entries)))))))
    (setf (xygit-status-entries status) (nreverse entries))
    status))

(defun xygit-entries (status area)
  (remove-if-not #'(lambda (e) (eq (xygit-entry-area e) area))
		 (xygit-status-entries status)))

;;; 差分の解析

(defstruct xygit-file-diff
  path
  header		; 最初の @@ の前まで (バイト列、行のリスト)
  (hunks nil)
  (encoding nil))

(defstruct xygit-hunk
  header		; @@ の行 (バイト列)
  lines)		; 行 (バイト列) のリスト

(defun xygit-unquote (bytes)
  "git が \"...\" で囲んだ名前を元に戻す。"
  (if (string-match "^\"\\(.*\\)\"$" bytes)
      (let ((s (match-string 1))
	    (i 0))
	(with-output-to-string (o)
	  (while (< i (length s))
	    (let ((c (char s i)))
	      (incf i)
	      (if (and (char= c #\\) (< i (length s)))
		  (let ((e (char s i)))
		    (cond ((digit-char-p e 8)
			   (write-char (code-char (parse-integer s :start i :end (+ i 3) :radix 8)) o)
			   (incf i 3))
			  (t
			   (write-char (case e (#\n #\LFD) (#\t #\TAB) (#\r #\RET)
					 (#\a (code-char 7)) (#\b (code-char 8))
					 (#\f (code-char 12)) (#\v (code-char 11))
					 (t e))
				       o)
			   (incf i))))
		(write-char c o))))))
    bytes))

(defun xygit-diff-path (header)
  "差分の見出し HEADER (行のリスト) から、ファイル名を取り出す。"
  (flet ((field (regexp)
	   (dolist (line header)
	     (when (string-match regexp line)
	       (return (string-right-trim "\t" (match-string 1))))))
	 (strip (name)
	   (let ((name (xygit-unquote name)))
	     (and (string-match "^[ab]/" name)
		  (subseq name 2)))))
    (let ((new (field "^\\+\\+\\+ \\(.*\\)$"))
	  (old (field "^--- \\(.*\\)$"))
	  (renamed (field "^\\(?:rename\\|copy\\) to \\(.*\\)$")))
      (xygit-decode
       (or (and new (strip new))
	   (and old (strip old))
	   (and renamed (xygit-unquote renamed))
	   ;; 中身のない変更 (モードだけ、空のファイル、バイナリ)。両方の名前は同じ
	   (let ((rest (subseq (car header) (length "diff --git "))))
	     (strip (subseq rest (1+ (floor (length rest) 2)))))
	   "")))))

(defun xygit-parse-diff (output)
  "git diff の出力 (バイト列) を、xygit-file-diff のリストにする。"
  (let ((files nil) (header nil) (hunks nil) (hunk nil) (lines nil))
    (labels ((end-hunk ()
	       (when hunk
		 (push (make-xygit-hunk :header hunk :lines (nreverse lines)) hunks)
		 (setq hunk nil lines nil)))
	     (end-file ()
	       (end-hunk)
	       (when header
		 (let ((h (nreverse header)))
		   (push (make-xygit-file-diff :path (xygit-diff-path h) :header h
					       :hunks (nreverse hunks))
			 files))
		 (setq header nil hunks nil))))
      (dolist (line (xygit-lines output))
	(cond ((string-match "^diff --git " line)
	       (end-file)
	       (push line header))
	      ((null header))
	      ((string-match "^@@ " line)
	       (end-hunk)
	       (setq hunk line))
	      (hunk (push line lines))
	      (t (push line header))))
      (end-file))
    (nreverse files)))

(defun xygit-diff-encoding (diff)
  (or (xygit-file-diff-encoding diff)
      (setf (xygit-file-diff-encoding diff)
	    (xygit-content-encoding
	     (with-output-to-string (o)
	       (let ((n 0))
		 (dolist (h (xygit-file-diff-hunks diff))
		   (dolist (l (xygit-hunk-lines h))
		     (when (> (incf n) 2000)
		       (return))
		     (princ (substring l 1) o)
		     (terpri o)))))))))

(defun xygit-diff-new-p (diff)
  "ファイルの追加か削除の差分なら t を返す。"
  (some #'(lambda (l) (string-match "^\\(new\\|deleted\\) file mode " l))
	(xygit-file-diff-header diff)))

(defun xygit-hunk-patch (diff hunk reverse &optional selected)
  "HUNK を git apply に渡すパッチ (バイト列) にする。SELECTED は、行の番号 (0 から) が
選ばれていれば non-nil を返す関数で、nil なら全体。REVERSE は、逆向きに適用するなら
non-nil。選んだ範囲に変更がなければ nil を返す。"
  (let ((old 0) (new 0) (changed nil) (body nil) (i 0) (kept t))
    (dolist (line (xygit-hunk-lines hunk))
      (let ((c (if (string= line "") #\SPC (char line 0)))
	    (in (or (null selected) (funcall selected i))))
	(cond ((char= c #\\)
	       ;; \ No newline at end of file は、前の行と一緒に扱う
	       (when kept (push line body)))
	      ((char= c #\SPC)
	       (incf old) (incf new)
	       (setq kept t)
	       (push line body))
	      (in
	       (setq changed t kept t)
	       (if (char= c #\+) (incf new) (incf old))
	       (push line body))
	      ;; 選んでいない行のうち、適用する側にすでにあるものは、変わらない行にする
	      ((char= c (if reverse #\+ #\-))
	       (incf old) (incf new)
	       (setq kept t)
	       (push (concat " " (subseq line 1)) body))
	      (t
	       (setq kept nil))))
      (incf i))
    (when changed
      (string-match "^@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)\\(?:,[0-9]+\\)? @@"
		    (xygit-hunk-header hunk))
      (let* ((old-start (parse-integer (match-string 1)))
	     (new-start (parse-integer (match-string 2)))
	     (partial (and selected (xygit-diff-new-p diff)))
	     (header (if partial
			 ;; 一部だけなら、ファイルの追加や削除ではなくなる
			 (let ((path (xygit-encode (xygit-file-diff-path diff))))
			   (list (format nil "diff --git a/~A b/~A" path path)
				 (format nil "--- a/~A" path)
				 (format nil "+++ b/~A" path)))
		       (xygit-file-diff-header diff))))
	(format nil "~{~A~%~}@@ -~D,~D +~D,~D @@~%~{~A~%~}"
		header
		(if (and partial (zerop old-start)) 1 old-start) old
		(if (and partial (zerop new-start)) 1 new-start) new
		(nreverse body))))))

;;; 画面

(defstruct xygit-item
  type		; :section :entry :hunk :commit :stash
  value
  key		; 開いているかどうかを覚えるキー
  start
  (end nil)
  (area nil)
  (diff nil))	; :hunk のファイルの差分

(defvar-local xygit-repo nil)
(defvar-local xygit-view nil)	; :status :log :commit :diff :commit-diff :blame :stashes
(defvar-local xygit-data nil)	; 画面に出すデータ (xygit-view による)
(defvar-local xygit-items nil)
(defvar-local xygit-toggled nil)	; 既定と違う開閉にしたもののキー
(defvar-local xygit-diffs nil)	; ((領域 . 差分のリスト) ...)
(defvar-local xygit-loader nil)	; xygit-data を読み直す関数
(defvar-local xygit-ignore-space nil)	; 差分の画面で、空白の違いを無視していれば t
(defvar-local xygit-origin-buffer nil)	; q で戻るバッファ。nil なら状態の画面
(defvar-local xygit-log-extend nil)	; ログに表示する数を増やす関数

(defun xygit-insert (text &optional face)
  (let ((start (point)))
    (insert text)
    (when face
      (apply #'set-text-attribute start (point) 'xygit (cdr (assoc face *xygit-faces*))))))

(defun xygit-toggled-p (key)
  (and (gethash key xygit-toggled) t))

(defmacro xygit-with-item ((&rest args) &body body)
  "BODY で書いた範囲を、ARGS の xygit-item にする。"
  `(let ((#1=#:item (make-xygit-item :start (point) ,@args)))
     (push #1# xygit-items)
     (prog1
	 (progn ,@body)
       (setf (xygit-item-end #1#) (point)))))

(defun xygit-insert-hunk (diff hunk area)
  (xygit-with-item (:type :hunk :value hunk :area area :diff diff
		    :key (list :hunk area (xygit-file-diff-path diff) (xygit-hunk-header hunk)))
    (let ((encoding (xygit-diff-encoding diff)))
      (flet ((decode (bytes)
	       (substitute-string (convert-encoding-to-internal encoding bytes) "\r$" "")))
	(xygit-insert (decode (xygit-hunk-header hunk)) :hunk)
	(insert "\n")
	(dolist (line (xygit-hunk-lines hunk))
	  (let ((c (if (string= line "") #\SPC (char line 0))))
	    (xygit-insert (decode line)
			  (case c (#\+ :added) (#\- :removed) (#\\ :hash)))
	    (insert "\n")))))))

(defun xygit-insert-diff (diff area)
  (if (xygit-file-diff-hunks diff)
      (dolist (hunk (xygit-file-diff-hunks diff))
	(xygit-insert-hunk diff hunk area))
    (dolist (line (cdr (xygit-file-diff-header diff)))
      (xygit-insert (concat "    " (xygit-decode line)) :hash)
      (insert "\n"))))

(defun xygit-area-diffs (area)
  "AREA (:unstaged か :staged) の差分のリストを返す。初めて使うときに読み込む。"
  (let ((cached (assoc area xygit-diffs)))
    (unless cached
      (multiple-value-bind (code out err)
	  (xygit-run xygit-repo (append '("diff") (if (eq area :staged) '("--cached"))
					*xygit-diff-options*))
	(unless (eql code 0)
	  (error "~A" (xygit-error-text err)))
	(setq cached (cons area (xygit-parse-diff out)))
	(push cached xygit-diffs)))
    (cdr cached)))

(defvar *xygit-code-names*
  '(("M" . "変更") ("A" . "追加") ("D" . "削除") ("R" . "名前変更") ("C" . "コピー")
    ("T" . "種類変更") ("UU" . "競合") ("AA" . "競合 (両方が追加)")
    ("DU" . "競合 (こちらが削除)") ("UD" . "競合 (相手が削除)")
    ("AU" . "競合 (こちらが追加)") ("UA" . "競合 (相手が追加)") ("DD" . "競合 (両方が削除)")))

(defun xygit-insert-entry (entry)
  (let* ((area (xygit-entry-area entry))
	 (path (xygit-entry-path entry))
	 (key (list :entry area path)))
    (xygit-with-item (:type :entry :value entry :area area :key key)
      (unless (eq area :untracked)
	(xygit-insert (format nil "~8A " (or (cdr (assoc (xygit-entry-code entry) *xygit-code-names*
							 :test #'string=))
					     (xygit-entry-code entry)))
		      (and (eq area :unmerged) :warning)))
      (xygit-insert (xygit-display-path path) (and (not (eq area :untracked)) :file))
      (when (xygit-entry-orig entry)
	(insert " (元の名前: " (xygit-display-path (xygit-entry-orig entry)) ")"))
      (insert "\n")
      (when (and (member area '(:unstaged :staged))
		 (xygit-toggled-p key))
	(let ((diff (find path (xygit-area-diffs area)
			  :key #'xygit-file-diff-path :test #'string=)))
	  (if diff
	      (xygit-insert-diff diff area)
	    (insert "    (差分はありません)\n")))))))

(defun xygit-display-path (path)
  "改行などを含む名前で、画面が崩れないようにする。"
  (substitute-if #\? #'(lambda (c) (< (char-code c) 32)) path))

(defun xygit-insert-refs (refs)
  "%D の \"HEAD -> main, origin/main, tag: v1\" を色を付けて書く。"
  (unless (string= refs "")
    (dolist (ref (split-string refs #\, nil " "))
      (cond ((string-match "^HEAD -> \\(.*\\)$" ref)
	     (xygit-insert (match-string 1) :branch))
	    ((string-match "^tag: \\(.*\\)$" ref)
	     (xygit-insert (match-string 1) :tag))
	    (t
	     (xygit-insert ref (if (find #\/ ref) :remote :branch))))
      (insert " "))))

(defun xygit-insert-commit (commit)
  "COMMIT (ハッシュ 参照 件名) を 1 行で書く。"
  (xygit-with-item (:type :commit :value (first commit) :key (list :commit (first commit)))
    (xygit-insert (first commit) :hash)
    (insert " ")
    (xygit-insert-refs (second commit))
    (insert (or (third commit) "") "\n")))

(defun xygit-insert-section (name title items fn)
  "見出し TITLE のあとに、ITEMS を FN で書く。ITEMS がなければ何も書かない。"
  (when items
    (let ((key (list :section name)))
      (xygit-with-item (:type :section :value name :key key)
	(xygit-insert title :section)
	(insert (format nil " (~D)~%" (length items)))
	(unless (xygit-toggled-p key)
	  (mapc fn items)))
      (insert "\n"))))

(defun xygit-insert-stash (stash)
  "STASH (名前 件名 日付) を 1 行で書く。日付はなくてもよい。"
  (xygit-with-item (:type :stash :value (first stash) :key (list :stash (first stash)))
    (xygit-insert (first stash) :hash)
    (when (third stash)
      (insert " ")
      (xygit-insert (third stash) :date))
    (insert " " (or (second stash) "") "\n")))

(defun xygit-render-stashes (data)
  (xygit-insert (format nil "スタッシュ (~D)" (length data)) :section)
  (insert "\n\n")
  (if data
      (mapc #'xygit-insert-stash data)
    (insert "スタッシュはありません\n")))

(defun xygit-render-status (data)
  (let* ((status (getf data :status))
	 (upstream (xygit-status-upstream status)))
    (insert "Head:     ")
    (if (xygit-status-head status)
	(xygit-insert (xygit-status-head status) :branch)
      (xygit-insert "(ブランチから切り離されています)" :warning))
    (insert " ")
    (if (getf data :recent)
	(let ((c (car (getf data :recent))))
	  (xygit-insert (first c) :hash)
	  (insert " " (or (third c) "")))
      (insert "(まだコミットがありません)"))
    (insert "\n")
    (when upstream
      (insert "Upstream: ")
      (xygit-insert upstream :remote)
      (insert (format nil "~:[~*~; (こちらが ~D 個進んでいる)~]~:[~*~; (こちらが ~D 個遅れている)~]~%"
		      (plusp (xygit-status-ahead status)) (xygit-status-ahead status)
		      (plusp (xygit-status-behind status)) (xygit-status-behind status))))
    (when (getf data :operation)
      (xygit-insert (format nil "途中:     ~A" (getf data :operation)) :warning)
      (insert "\n"))
    (insert "\n")
    (xygit-insert-section :unmerged "競合しているファイル"
			  (xygit-entries status :unmerged) #'xygit-insert-entry)
    (xygit-insert-section :untracked "追跡していないファイル"
			  (xygit-entries status :untracked) #'xygit-insert-entry)
    (xygit-insert-section :unstaged "ステージしていない変更"
			  (xygit-entries status :unstaged) #'xygit-insert-entry)
    (xygit-insert-section :staged "ステージした変更"
			  (xygit-entries status :staged) #'xygit-insert-entry)
    (xygit-insert-section :stashes "スタッシュ" (getf data :stashes)
			  #'xygit-insert-stash)
    (xygit-insert-section :unpulled (format nil "~A にあって、まだ取り込んでいないコミット" upstream)
			  (getf data :unpulled) #'xygit-insert-commit)
    (xygit-insert-section :unpushed (format nil "~A にまだ送っていないコミット" upstream)
			  (getf data :unpushed) #'xygit-insert-commit)
    (unless (getf data :unpushed)
      (xygit-insert-section :recent "最近のコミット" (getf data :recent)
			    #'xygit-insert-commit))))

(defun xygit-render-log (data)
  (xygit-insert (getf data :title) :section)
  (insert "\n\n")
  (dolist (line (getf data :lines))
    (if (cdr line)
	(xygit-with-item (:type :commit :value (second line) :key (list :commit (second line)))
	  (insert (first line))
	  (xygit-insert (second line) :hash)
	  (insert " ")
	  (xygit-insert (sixth line) :date)
	  (insert " ")
	  (xygit-insert-refs (third line))
	  (insert (or (fourth line) "") " ")
	  (xygit-insert (concat "<" (fifth line) ">") :author)
	  (insert "\n"))
      (insert (first line) "\n")))
  (unless (getf data :lines)
    (insert "コミットがありません\n"))
  (when (getf data :more)
    (xygit-insert "(+ でさらに表示)" :hash)
    (insert "\n")))

(defun xygit-render-files (diffs)
  "差分のリスト DIFFS を、ファイルごとに書く。"
  (dolist (diff diffs)
    (let ((key (list :entry :commit (xygit-file-diff-path diff))))
      (xygit-with-item (:type :entry :area :commit :key key
			:value (make-xygit-entry :area :commit :code ""
						 :path (xygit-file-diff-path diff)))
	(xygit-insert (xygit-display-path (xygit-file-diff-path diff)) :file)
	(let ((added 0) (removed 0))
	  (dolist (h (xygit-file-diff-hunks diff))
	    (dolist (l (xygit-hunk-lines h))
	      (cond ((string-match "^\\+" l) (incf added))
		    ((string-match "^-" l) (incf removed)))))
	  (insert "  ")
	  (xygit-insert (format nil "+~D" added) :added)
	  (insert " ")
	  (xygit-insert (format nil "-~D" removed) :removed)
	  (insert "\n"))
	(unless (xygit-toggled-p key)
	  (xygit-insert-diff diff :commit))))))

(defun xygit-render-commit (data)
  (xygit-insert (getf data :title) :section)
  (when xygit-ignore-space
    (insert " (空白の違いは無視)"))
  (insert "\n" (getf data :text) "\n")
  (xygit-render-files (getf data :diffs)))

(defun xygit-item-at (point)
  "POINT にある、いちばん内側の xygit-item を返す。"
  (let ((found nil))
    (dolist (item xygit-items found)
      (when (and (<= (xygit-item-start item) point)
		 (< point (xygit-item-end item))
		 (or (null found)
		     (> (xygit-item-start item) (xygit-item-start found))
		     (and (= (xygit-item-start item) (xygit-item-start found))
			  (< (xygit-item-end item) (xygit-item-end found)))))
	(setq found item)))))

(defun xygit-current-item ()
  (xygit-item-at (point)))

(defun xygit-find-item (key)
  (find key xygit-items :key #'xygit-item-key :test #'equal))

(defun xygit-lines-between (from to)
  (save-excursion
    (goto-char to)
    (let ((l (current-line-number)))
      (goto-char from)
      (- l (current-line-number)))))

(defun xygit-render ()
  "xygit-data から画面を作り直す。カーソルは、できるだけ同じ項目に置く。"
  (let* ((item (xygit-current-item))
	 (key (and item (xygit-item-key item)))
	 (parent (and item
		      (find-if #'(lambda (i) (and (not (eq i item))
						  (<= (xygit-item-start i) (xygit-item-start item))
						  (>= (xygit-item-end i) (xygit-item-end item))))
			       xygit-items)))
	 (offset (if item (xygit-lines-between (xygit-item-start item) (point)) 0))
	 (line (current-line-number)))
    (setq buffer-read-only nil)
    (erase-buffer (selected-buffer))
    (clear-all-text-attributes)
    (setq xygit-items nil)
    (unwind-protect
	(case xygit-view
	  (:status (xygit-render-status xygit-data))
	  (:log (xygit-render-log xygit-data))
	  (:blame (xygit-render-blame xygit-data))
	  (:stashes (xygit-render-stashes xygit-data))
	  (t (xygit-render-commit xygit-data)))
      (setq buffer-read-only t)
      (set-buffer-modified-p nil))
    (let ((new (or (and key (xygit-find-item key))
		   (and parent (xygit-find-item (xygit-item-key parent))))))
      (cond ((and new key (equal (xygit-item-key new) key))
	     (goto-char (xygit-item-start new))
	     (forward-line (min offset
				(max 0 (1- (xygit-lines-between (xygit-item-start new)
								(xygit-item-end new)))))))
	    (t
	     (goto-line line))))
    (goto-bol)))

;;; データの読み込み

(defun xygit-recent-arguments ()
  (list (format nil "-n~D" *xygit-recent-count*)))

(defun xygit-log-lines (repo args)
  "ログを (ハッシュ 参照 件名) のリストで返す。"
  (let ((out (xygit-output repo (xygit-log-arguments args))))
    (and out
	 (mapcar #'(lambda (l) (split-string l (code-char 1) t)) (xygit-lines out)))))

(defvar *xygit-operations*
  ;; リベースを break などで止めて、ほかの操作をしていることがあるので、リベースは最後に調べる
  '(("MERGE_HEAD" . "マージ (m a で中止、c c で完了)")
    ("CHERRY_PICK_HEAD" . "チェリーピック (A A で続行、A a で中止)")
    ("REVERT_HEAD" . "リバート (V V で続行、V a で中止)")
    ("REBASE_HEAD" . "リベース (r r で続行、r s で飛ばす、r a で中止)")))

;; REBASE_HEAD は、break や exec の失敗で止まったときにはないので、リベースの途中かどうかは、
;; git が状態を置くフォルダで調べる。rebase-apply は、git am も使う (applying がある)。
;; 離れたところでもほかの git と一緒に実行できるように、シェルを動かす別名にする
(defvar *xygit-rebasing-arguments*
  (list "-c" (concat "alias.xygit-rebasing=!IFS=; set -f; "
		     "test -d $(git rev-parse --git-path rebase-merge) || "
		     "{ d=$(git rev-parse --git-path rebase-apply); test -d $d && ! test -f $d/applying; }")
	"xygit-rebasing"))

(defun xygit-operation-arguments (name)
  "NAME の操作の途中なら成功する git の引数を返す。"
  (if (string= name "REBASE_HEAD")
      *xygit-rebasing-arguments*
    (list "rev-parse" "-q" "--verify" name)))

(defun xygit-operation-p (repo name)
  "NAME の操作の途中なら nil でない値を返す。"
  (if (xygit-repo-git-dir repo)
      (flet ((path (file) (merge-pathnames file (xygit-repo-git-dir repo))))
	(if (string= name "REBASE_HEAD")
	    (or (file-directory-p (path "rebase-merge"))
		(and (file-directory-p (path "rebase-apply"))
		     (not (file-exist-p (path "rebase-apply/applying")))))
	  (file-exist-p (path name))))
    (eql 0 (xygit-run repo (xygit-operation-arguments name)))))

(defun xygit-operation (repo)
  "マージやリベースの途中なら、それを知らせる文字列を返す。"
  ;; git status の文面は言語によるので、参照やフォルダがあるかどうかで調べる
  (some #'(lambda (x)
	    (and (xygit-operation-p repo (car x))
		 (cdr x)))
	*xygit-operations*))

(defvar *xygit-status-arguments*
  '("--no-optional-locks" "status" "--porcelain=v2" "--branch" "-z" "--untracked-files=normal"))
(defvar *xygit-stash-arguments* '("stash" "list" "--format=%gd%x01%gs"))
(defvar *xygit-unpushed-arguments* '("-n200" "@{upstream}..HEAD"))
(defvar *xygit-unpulled-arguments* '("-n200" "HEAD..@{upstream}"))

(defun xygit-log-arguments (args)
  (append '("log" "--decorate=short" "--format=%h%x01%D%x01%s") args '("--")))

(defun xygit-load-status (repo)
  (let ((*xygit-prefetched*
	 (xygit-prefetch repo
			 `(,*xygit-status-arguments*
			   ,*xygit-stash-arguments*
			   ,@(mapcar #'(lambda (x) (xygit-operation-arguments (car x)))
				     *xygit-operations*)
			   ,(xygit-log-arguments (xygit-recent-arguments))
			   ,(xygit-log-arguments *xygit-unpushed-arguments*)
			   ,(xygit-log-arguments *xygit-unpulled-arguments*)))))
    (xygit-load-status-1 repo)))

(defun xygit-load-status-1 (repo)
  (multiple-value-bind (code out err)
      (xygit-run repo *xygit-status-arguments*)
    (unless (eql code 0)
      (error "~A" (xygit-error-text err)))
    (let* ((status (xygit-parse-status (xygit-decode out)))
	   (upstream (xygit-status-upstream status))
	   (stashes (xygit-output repo *xygit-stash-arguments*)))
      (list :status status
	    :operation (and (xygit-status-oid status) (xygit-operation repo))
	    :stashes (and stashes
			  (mapcar #'(lambda (l) (split-string l (code-char 1) t))
				  (xygit-lines stashes)))
	    :recent (and (xygit-status-oid status)
			 (xygit-log-lines repo (xygit-recent-arguments)))
	    :unpushed (and upstream (plusp (xygit-status-ahead status))
			   (xygit-log-lines repo *xygit-unpushed-arguments*))
	    :unpulled (and upstream (plusp (xygit-status-behind status))
			   (xygit-log-lines repo *xygit-unpulled-arguments*))))))

(defun xygit-load-log (repo title args count paths)
  (multiple-value-bind (code out err)
      (xygit-run repo
		 (append (list "log" "--graph" "--decorate=short" (format nil "-n~D" count)
			       "--date=short" "--format=%x01%h%x01%D%x01%s%x01%an%x01%ad")
			 args '("--") paths))
    (unless (eql code 0)
      (error "~A" (xygit-error-text err)))
    (let* ((commits 0)
	   (lines (mapcar #'(lambda (l)
			      (let ((x (split-string l (code-char 1) t)))
				(when (cdr x) (incf commits))
				x))
			  (xygit-lines (xygit-decode out)))))
      (list :title title :lines lines :more (>= commits count)))))

(defvar *xygit-ignore-space* nil
  "差分の画面のデータを読み込む間、空白の違いを無視するなら t。")

(defun xygit-view-diff-options ()
  "コミットや差分の画面で使う、git diff のオプション。"
  (if *xygit-ignore-space*
      (append *xygit-diff-options* '("--ignore-all-space"))
    *xygit-diff-options*))

(defun xygit-load-commit (repo commit)
  (let* ((text (or (xygit-output repo (list "show" "-s" "--decorate=short"
					    (concat "--format=commit %H%n"
						    "Refs:   %D%n"
						    "Author: %an <%ae>%n"
						    "Date:   %ad%n"
						    "Merge:  %P%n%n%B")
					    "--date=iso" commit "--"))
		   (error "コミットが見つかりません: ~A" commit)))
	 (hash (and (string-match "^commit \\([0-9a-f]+\\)$" text)
		    (match-string 1)))
	 (parents (and (string-match "^Merge:  \\([^\n]*\\)$" text)
		       (split-string (match-string 1) #\SPC)))
	 (merge (cdr parents)))
    (multiple-value-bind (code out err)
	(xygit-run repo (if merge
			    (append '("diff") (xygit-view-diff-options)
				    (list (concat commit "^1") commit "--"))
			  (append '("show" "--format=") (xygit-view-diff-options) (list commit "--"))))
      (unless (eql code 0)
	(error "~A" (xygit-error-text err)))
      (list :title (format nil "コミット ~A" commit)
	    :text (if merge
		      (concat text "\n(1 番目の親との差分)\n")
		    (substitute-string text "^Merge:  [^\n]*\n" ""))
	    :revisions (and hash (list (car parents) hash))
	    :diffs (xygit-parse-diff out)))))

(defun xygit-load-diff (repo title args &optional refs)
  "ARGS の差分を読み込む。REFS は、2 つのコミットの差分なら、その (前 後)。"
  (multiple-value-bind (code out err)
      (xygit-run repo (append '("diff") (xygit-view-diff-options) args '("--")))
    (unless (eql code 0)
      (error "~A" (xygit-error-text err)))
    (let ((diffs (xygit-parse-diff out)))
      (list :title title :text (if diffs "" "差分はありません\n") :diffs diffs
	    :revisions (and refs (xygit-commit-hashes repo refs))))))

(defun xygit-commit-hashes (repo refs)
  "REFS のコミットのハッシュのリスト。1 つでもコミットでなければ nil。"
  (let ((out (xygit-output repo (cons "rev-parse"
				      (mapcar #'(lambda (r) (concat r "^{commit}")) refs)))))
    (and out (xygit-lines (substitute-string out "\r" "")))))

(defun xygit-refresh ()
  "画面を、いまのリポジトリの状態に更新する。"
  (interactive)
  (unless xygit-loader
    (plain-error "xygit の画面ではありません"))
  (let ((*xygit-ignore-space* xygit-ignore-space))
    (setq xygit-data (funcall xygit-loader)))
  (setq xygit-diffs nil)
  (xygit-render))

(defun xygit-toggle-ignore-space ()
  "コミットや差分の画面で、空白の違いを無視するかを切り替える。"
  (interactive)
  ;; 状態の画面の差分は、ステージなどで適用するので、元のままでないといけない
  (unless (member xygit-view '(:commit :diff :commit-diff))
    (plain-error "コミットか差分の画面で実行してください"))
  (let ((*xygit-ignore-space* (not xygit-ignore-space)))
    (setq xygit-data (funcall xygit-loader))
    (setq xygit-ignore-space *xygit-ignore-space*))
  (xygit-render)
  (message (if xygit-ignore-space "空白の違いを無視します" "空白の違いも表示します")))

;;; バッファ

(defvar *xygit-mode-map* nil)
(unless *xygit-mode-map*
  (setq *xygit-mode-map* (make-sparse-keymap))
  (dolist (x '((#\g xygit-refresh) (#\q xygit-quit) (#\? xygit-dispatch) (#\h xygit-dispatch)
	       (#\$ xygit-show-process) (#\C-g xygit-cancel)
	       (#\n xygit-next-item) (#\p xygit-previous-item)
	       (#\M-n xygit-next-section) (#\M-p xygit-previous-section)
	       (#\TAB xygit-toggle) (#\RET xygit-visit) (#\o xygit-visit-file)
	       (#\SPC next-page) (#\C-h previous-page)
	       (#\s xygit-stage) (#\S xygit-stage-all)
	       (#\u xygit-unstage) (#\U xygit-unstage-all)
	       (#\k xygit-discard) (#\e xygit-conflict-menu)
	       (#\c xygit-commit-menu) (#\b xygit-branch-menu) (#\d xygit-diff-menu)
	       (#\l xygit-log-menu) (#\+ xygit-log-more)
	       (#\P xygit-push-menu) (#\F xygit-pull-menu) (#\f xygit-fetch-menu)
	       (#\m xygit-merge-menu) (#\r xygit-rebase-menu) (#\z xygit-stash-menu)
	       (#\t xygit-tag-menu) (#\X xygit-reset-menu)
	       (#\A xygit-cherry-pick-menu) (#\V xygit-revert-menu)
	       (#\w xygit-copy-hash) (#\B xygit-blame)
	       (#\D xygit-toggle-ignore-space) (#\i xygit-ignore-menu)
	       (#\I xygit-init) (#\C xygit-clone)))
    (define-key *xygit-mode-map* (first x) (second x))))

(defun xygit-mode ()
  "Git を操作する画面のモード。"
  (kill-all-local-variables)
  (setq buffer-mode 'xygit-mode)
  (setq mode-name "Git")
  (use-keymap *xygit-mode-map*)
  (setq need-not-save t)
  (setq auto-save nil)
  (setq kept-undo-information nil)
  (setq buffer-read-only t)
  (set-buffer-fold-width nil)
  (run-hooks '*xygit-mode-hook*))

(defun xygit-buffer (repo view name)
  "REPO の VIEW の画面のバッファを返す。すでにあれば、それを使う。"
  (let ((buffer (find-if #'(lambda (b)
			     (save-excursion
			       (set-buffer b)
			       (and (eq buffer-mode 'xygit-mode)
				    (eq xygit-view view)
				    (xygit-repo-equal xygit-repo repo))))
			 (buffer-list))))
    (or buffer
	(create-new-buffer (format nil "*~A: ~A*" name (xygit-repo-name repo))))))

(defun xygit-show (repo view name loader &optional keep)
  "REPO の画面を開く。LOADER は、出すデータを読み込む関数。KEEP なら、同じ画面を
作り直すときに、開閉の状態を残す。"
  (let ((data (funcall loader))
	(buffer (xygit-buffer repo view name)))
    (set-buffer buffer)
    (let ((toggled (and keep xygit-toggled)))
      (unless (eq buffer-mode 'xygit-mode)
	(xygit-mode))
      (when (eq (xygit-repo-kind repo) :local)
	(set-default-directory (xygit-repo-root repo)))
      (setq xygit-repo repo
	    xygit-view view
	    xygit-loader loader
	    xygit-data data
	    xygit-diffs nil
	    xygit-ignore-space *xygit-ignore-space*
	    xygit-origin-buffer nil
	    xygit-toggled (or toggled (make-hash-table :test #'equal))))
    (unless keep
      (setq xygit-items nil))
    (xygit-render)
    (unless keep
      (goto-char (point-min)))
    buffer))

(defun xygit-status-buffer (repo)
  (xygit-view-buffer repo :status))

(defun xygit-view-buffer (repo view)
  "REPO の VIEW の画面のバッファを返す。なければ nil。"
  (find-if #'(lambda (b)
	       (save-excursion
		 (set-buffer b)
		 (and (eq buffer-mode 'xygit-mode)
		      (eq xygit-view view)
		      (xygit-repo-equal xygit-repo repo))))
	   (buffer-list)))

(defun xygit-quit ()
  "画面を閉じる。"
  (interactive)
  (case xygit-view
    (:status
     ;; bury-buffer は、バッファを渡すと、ウィンドウの表示を切り替えない
     (let ((buffer (selected-buffer)))
       (set-buffer (other-buffer buffer))
       (bury-buffer buffer)))
    (:blame (xygit-quit-blame))
    (:commit-diff (xygit-quit-commit-diff))
    (t (xygit-quit-to-origin))))

(defun xygit-quit-to-origin ()
  "画面を消して、開く前のバッファか、状態の画面に戻る。"
  (let ((back (if (and xygit-origin-buffer (not (deleted-buffer-p xygit-origin-buffer)))
		  xygit-origin-buffer
		(xygit-status-buffer xygit-repo))))
    (delete-buffer (selected-buffer))
    (when back
      (set-buffer back))))

;;; 開いているファイル

(defun xygit-repo-buffers (repo)
  "REPO のファイルを開いているバッファのリストを返す。"
  (let ((root (xygit-repo-file-name repo "")))
    (remove-if-not #'(lambda (b)
		       (let ((name (buffer-persistent-file-name b)))
			 (and name
			      (> (length name) (length root))
			      (if (eq (xygit-repo-kind repo) :local)
				  (string-equal root (subseq name 0 (length root)))
				(string= root (subseq name 0 (length root)))))))
		   (buffer-list))))

(defun xygit-save-repo-buffers (repo)
  (when *xygit-save-buffers*
    (dolist (b (xygit-repo-buffers repo))
      (when (and (buffer-modified-p b)
		 (or (eq *xygit-save-buffers* t)
		     (yes-no-or-cancel-p "~A~%をセーブしますか?" (buffer-persistent-file-name b))))
	(save-excursion
	  (set-buffer b)
	  (save-buffer))))))

(defun xygit-revert-buffers (repo)
  "git がファイルを変えていたら、変更していないバッファを読み直す。リモートでは、1 つずつ
調べると時間がかかるので行わない。"
  (unless (eq (xygit-repo-kind repo) :remote)
    (dolist (b (xygit-repo-buffers repo))
      (unless (or (buffer-modified-p b)
		  (verify-visited-file-modtime b)
		  (not (file-exist-p (get-buffer-file-name b))))
	(save-excursion
	  (set-buffer b)
	  (ignore-errors (revert-buffer)))))))

(defun xygit-after-change (repo)
  "リポジトリを変えたあとに、画面と、開いているファイルを更新する。"
  (xygit-revert-buffers repo)
  ;; スタッシュの番号は、増減するとずれる。一覧が古いと、別のものを消してしまう
  (dolist (buffer (list (xygit-view-buffer repo :stashes) (xygit-view-buffer repo :commit-diff)
			(xygit-status-buffer repo)))
    (when buffer
      (with-set-buffer
	(save-excursion
	  (set-buffer buffer)
	  (xygit-refresh)))
      (refresh-screen))))

;;; 移動と開閉

(defun xygit-toggle ()
  "カーソルのところを開閉する。"
  (interactive)
  (let ((item (xygit-current-item)))
    (unless item
      (quit))
    ;; 差分の中では、そのファイルを閉じる
    (when (eq (xygit-item-type item) :hunk)
      (setq item (or (find-if #'(lambda (i)
				  (and (eq (xygit-item-type i) :entry)
				       (<= (xygit-item-start i) (point))
				       (< (point) (xygit-item-end i))))
			      xygit-items)
		     item))
      (goto-char (xygit-item-start item)))
    (case (xygit-item-type item)
      ((:commit :stash) (xygit-visit))
      (t
       (let ((key (xygit-item-key item)))
	 (if (xygit-toggled-p key)
	     (remhash key xygit-toggled)
	   (setf (gethash key xygit-toggled) t))
	 (xygit-render))))))

(defun xygit-goto-item (test backward)
  "TEST に合う項目のうち、いちばん近い次 (BACKWARD なら前) の行のものへ移る。"
  (let ((point (progn (goto-bol) (point)))
	(to nil))
    (dolist (item xygit-items)
      (let ((start (xygit-item-start item)))
	(when (and (if backward (< start point) (> start point))
		   (or (null to)
		       (if backward (> start to) (< start to)))
		   (funcall test item))
	  (setq to start))))
    (when to
      (goto-char to))))

(defun xygit-next-item ()
  (interactive)
  (xygit-goto-item #'identity nil))

(defun xygit-previous-item ()
  (interactive)
  (xygit-goto-item #'identity t))

(defun xygit-section-p (item)
  (eq (xygit-item-type item) :section))

(defun xygit-next-section ()
  (interactive)
  (xygit-goto-item #'xygit-section-p nil))

(defun xygit-previous-section ()
  (interactive)
  (xygit-goto-item #'xygit-section-p t))

(defun xygit-hunk-line (item &optional old)
  "差分の中のカーソルの行に当たる、新しいファイル (OLD なら変更する前) の行番号を返す。"
  (let ((n (xygit-lines-between (xygit-item-start item) (point)))
	(line (progn
		(string-match "^@@ -\\([0-9]+\\)[0-9,]* \\+\\([0-9]+\\)"
			      (xygit-hunk-header (xygit-item-value item)))
		(parse-integer (match-string (if old 1 2))))))
    (dolist (l (xygit-hunk-lines (xygit-item-value item)))
      (when (<= (decf n) 0)
	(return))
      (unless (string-match (if old "^[+\\]" "^[-\\]") l)
	(incf line)))
    (max line 1)))

(defun xygit-visit ()
  "カーソルのところのファイルやコミットを開く。コミットの画面などのファイルは、その時点の
版を開く (今のファイルは xygit-visit-file)。"
  (interactive)
  (let* ((item (or (xygit-current-item) (quit)))
	 (repo xygit-repo)
	 (revisions (getf xygit-data :revisions)))
    (case (xygit-item-type item)
      (:commit
       (let ((origin (and (eq xygit-view :blame) (selected-buffer))))
	 (xygit-show-commit repo (xygit-item-value item))
	 (setq xygit-origin-buffer origin)))
      (:uncommitted (plain-error "まだコミットしていない行です"))
      (:stash
       (xygit-show-stash repo (xygit-item-value item)))
      (:section (xygit-toggle))
      (t (if revisions
	     (xygit-visit-revision repo item revisions)
	   (xygit-visit-item repo item))))))

(defun xygit-visit-item (repo item)
  "ファイルか差分 ITEM の、作業ツリーのファイルを開く。"
  (let* ((hunk (eq (xygit-item-type item) :hunk))
	 (path (if hunk
		   (xygit-file-diff-path (xygit-item-diff item))
		 (xygit-entry-path (xygit-item-value item))))
	 (line (and hunk (xygit-hunk-line item))))
    (if (eq (xygit-item-area item) :unmerged)
	(xygit-visit-conflict repo path)
      (xygit-visit-worktree repo path))
    (when line
      (goto-line line))))

(defun xygit-visit-worktree (repo path)
  "作業ツリーの PATH を開く。"
  (when (string-match "/$" path)
    (plain-error "ディレクトリです: ~A" path))
  (xygit-check-file-names repo (list path))
  (let ((file (xygit-repo-file-name repo path)))
    (when (and (not (eq (xygit-repo-kind repo) :remote))
	       (not (file-exist-p file)))
      (plain-error "ファイルがありません: ~A" path))
    (find-file file)))

(defun xygit-show-commit (repo commit)
  (xygit-show repo :commit "xygit-commit" #'(lambda () (xygit-load-commit repo commit))))

(defun xygit-copy-hash ()
  "カーソルのところのコミットのハッシュを、クリップボードに入れる。"
  (interactive)
  (let* ((commit (or (xygit-commit-at-point) (plain-error "コミットの行で実行してください")))
	 (hash (xygit-output-line xygit-repo (list "rev-parse" "--verify" commit))))
    (copy-to-clipboard hash)
    (message "~A" hash)))

;;; ファイルの過去の版
;;;
;;; コミットの画面などで RET を押すと、差分のもとになった版を読み取り専用のバッファに開く。
;;; ファイルとは結び付けないので、保存しても作業ツリーのファイルは変わらない。

(defvar-local xygit-blob-mode nil)

(defvar *xygit-blob-mode-map* nil)
(unless *xygit-blob-mode-map*
  (setq *xygit-blob-mode-map* (make-sparse-keymap))
  (define-key *xygit-blob-mode-map* #\q 'xygit-quit-blob)
  (define-key *xygit-blob-mode-map* #\o 'xygit-visit-file)
  (define-key *xygit-blob-mode-map* #\B 'xygit-blame))

(pushnew '(xygit-blob-mode . "Revision") *minor-mode-alist* :key #'car)

(defun xygit-diff-deleted-p (diff)
  (some #'(lambda (l) (string-match "^deleted file mode " l))
	(xygit-file-diff-header diff)))

(defun xygit-diff-old-path (diff)
  "差分 DIFF の、変更する前のファイル名を返す。"
  (dolist (line (xygit-file-diff-header diff) (xygit-file-diff-path diff))
    (when (string-match "^\\(?:rename\\|copy\\) from \\(.*\\)$" line)
      (return (xygit-decode (xygit-unquote (match-string 1)))))))

(defun xygit-visit-revision (repo item revisions)
  "差分のファイルか行 ITEM の、その時点の版を開く。"
  (apply #'xygit-find-blob repo (xygit-item-revision item revisions)))

(defun xygit-item-revision (item revisions)
  "差分のファイルか行 ITEM の版を (コミット パス 行) で返す。REVISIONS は (前 後) のコミット。
消した行と消したファイルでは、前の版にする。"
  (let* ((hunk (and (eq (xygit-item-type item) :hunk) (xygit-item-value item)))
	 (diff (if hunk
		   (xygit-item-diff item)
		 (find (xygit-entry-path (xygit-item-value item)) (getf xygit-data :diffs)
		       :key #'xygit-file-diff-path :test #'string=)))
	 (n (if hunk (xygit-lines-between (xygit-item-start item) (point)) 0))
	 (old (and (first revisions)
		   (or (xygit-diff-deleted-p diff)
		       (and (plusp n)
			    (string-match "^-" (or (nth (1- n) (xygit-hunk-lines hunk)) "")))))))
    (list (if old (first revisions) (second revisions))
	  (if old (xygit-diff-old-path diff) (xygit-file-diff-path diff))
	  (and hunk (xygit-hunk-line item old)))))

(defun xygit-read-blob (repo commit path)
  "COMMIT の PATH の中身 (バイト列) を返す。"
  (when (find #\LFD path)
    (plain-error "名前に改行を含むファイルの過去の版は、開けません"))
  ;; 名前をコマンドラインに書かないように、標準入力で渡す
  (multiple-value-bind (code out err)
      (xygit-run repo '("cat-file" "--batch") (xygit-encode (concat commit ":" path "\n")))
    (unless (eql code 0)
      (error "~A" (xygit-error-text err)))
    (let* ((start (or (position #\LFD out) (length out)))
	   (header (subseq out 0 start)))
      (unless (string-match "^[0-9a-f]+ blob \\([0-9]+\\)$" header)
	(plain-error "~A には、このファイルがありません: ~A" (xygit-short-hash commit) path))
      (let ((size (parse-integer (match-string 1))))
	(when (< (length out) (+ start 1 size))
	  (error "ファイルの内容を正しく受け取れませんでした: ~A" path))
	(subseq out (1+ start) (+ start 1 size))))))

(defun xygit-short-hash (commit)
  (if (string-match "^[0-9a-f]\\{40,\\}$" commit)
      (subseq commit 0 8)
    commit))

(defun xygit-insert-contents (bytes)
  "ファイルの中身 BYTES を、文字コードと改行コードを判定してカレントバッファに入れる。"
  (let ((file (make-temp-file-name)))
    (unwind-protect
	(let ((*expected-fileio-encoding*
	       (if (eql (string-match (format nil "~C~C~C" (code-char #xef) (code-char #xbb)
					      (code-char #xbf))
				      bytes)
			0)
		   *encoding-utf8*
		 (xygit-content-encoding bytes))))
	  (declare (special *expected-fileio-encoding*))
	  (xygit-write-bytes file bytes)
	  (insert-file-contents file))
      (delete-file file :if-does-not-exist :skip :if-access-denied :skip))))

(defun xygit-find-blob (repo commit path &optional line)
  "COMMIT (ハッシュ) の時点の PATH を、読み取り専用のバッファに開いて LINE 行目へ移る。"
  (let ((origin (selected-buffer))
	(buffer (find-if #'(lambda (b)
			     (let ((blob (buffer-local-value b 'xygit-blob)))
			       (and blob
				    (xygit-repo-equal (first blob) repo)
				    (string= (second blob) commit)
				    (string= (third blob) path))))
			 (buffer-list))))
    (if buffer
	(set-buffer buffer)
      (let ((bytes (xygit-read-blob repo commit path))
	    (name (xygit-display-path (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
	    (done nil))
	(setq buffer (create-new-buffer (format nil "~A (~A)" name (xygit-short-hash commit))))
	(unwind-protect
	    (save-excursion
	      (set-buffer buffer)
	      (xygit-insert-contents bytes)
	      (let ((mode (cdr (assoc-if #'(lambda (x) (string-matchp x name)) *auto-mode-alist*))))
		;; ファイル名のないバッファを考えていないモードでも、中身は見られるようにする
		(when mode
		  (ignore-errors (funcall mode))))
	      ;; モードを変えると消えるので、あとで設定する
	      (setq xygit-blob (list repo commit path nil))
	      (setq xygit-blob-mode t)
	      (set-minor-mode-map *xygit-blob-mode-map*)
	      (make-local-variable 'need-not-save)
	      (setq need-not-save t)
	      (make-local-variable 'auto-save)
	      (setq auto-save nil)
	      (when (eq (xygit-repo-kind repo) :local)
		(set-default-directory (xygit-repo-root repo)))
	      (goto-char (point-min))
	      (set-buffer-modified-p nil)
	      (setq buffer-read-only t)
	      (setq done t))
	  (unless done
	    (delete-buffer buffer)))
	(set-buffer buffer)))
    (unless (eq buffer origin)
      (setf (fourth xygit-blob) origin))
    (when line
      (goto-line line))
    (message "~A の ~A (q で閉じる、o で今のファイル、B で blame)" (xygit-short-hash commit) path)
    buffer))

(defun xygit-find-file-revision (ref)
  "カレントバッファのファイルの、REF (ブランチやコミット) の時点の版を開く。"
  (interactive
      (list (xygit-read-ref "Revision: " (xygit-find-repo)
			    '("refs/heads" "refs/remotes" "refs/tags") "HEAD")))
  (let* ((repo (xygit-find-repo))
	 (path (xygit-buffer-path repo))
	 (line (current-line-number)))
    (xygit-find-blob repo
		     (or (xygit-output-line repo (list "rev-parse" "-q" "--verify"
						       (concat (xygit-check-ref ref) "^{commit}")))
			 (plain-error "コミットが見つかりません: ~A" ref))
		     path line)))

(defun xygit-quit-blob ()
  "過去の版のバッファを閉じて、開く前のバッファに戻る。"
  (interactive)
  (let ((origin (fourth xygit-blob)))
    (delete-buffer (selected-buffer))
    (when (and origin (not (deleted-buffer-p origin)))
      (set-buffer origin))))

(defun xygit-visit-file ()
  "カーソルのところのファイルの、作業ツリーにある今の版を開く。"
  (interactive)
  (cond (xygit-blob
	 (let ((line (current-line-number)))
	   (xygit-visit-worktree (first xygit-blob) (third xygit-blob))
	   (goto-line line)))
	((eq xygit-view :blame)
	 (let ((line (xygit-blame-line-number)))
	   (xygit-visit-worktree xygit-repo (getf xygit-data :path))
	   (goto-line line)))
	(t
	 (let ((item (xygit-current-item)))
	   (unless (and item (member (xygit-item-type item) '(:entry :hunk)))
	     (plain-error "ファイルか差分のところで実行してください"))
	   (xygit-visit-item xygit-repo item)))))

;;; 行ごとの最後の変更 (blame)
;;;
;;; どの行を、どのコミットが最後に変えたかを表示する。B で、その変更の前の版にさかのぼり、
;;; q で 1 つずつ戻る。画面の行は、見出しの 2 行のあとに、ファイルの行がそのまま並ぶ。

(defstruct xygit-origin-commit	; 行を最後に変えたコミット
  hash		; まだコミットしていなければ、0 だけ
  (author "")
  (time 0)	; universal-time
  (previous nil))	; (コミット パス)。変更する前の版。なければ nil

(defstruct xygit-blame-line
  commit	; xygit-origin-commit
  original	; そのコミットの版での行番号
  path		; そのコミットの版でのパス
  text)		; 内容 (バイト列)

(defvar *xygit-blame-header-lines* 2)
(defvar *xygit-blame-author-width* 11)

;; さかのぼる前の (コミット パス 行) のリスト
(defvar-local xygit-blame-stack nil)

(defun xygit-uncommitted-p (hash)
  (string-match "^0+$" hash))

(defun xygit-parse-blame (output)
  "git blame --porcelain の出力 (バイト列) を、xygit-blame-line のリストにする。"
  (let ((commits (make-hash-table :test #'equal))
	(paths (make-hash-table :test #'equal))
	(lines nil) (commit nil) (number nil))
    (dolist (l (xygit-lines output))
      (cond ((and commit (string-match "^\t" l))
	     (push (make-xygit-blame-line
		    :commit commit :original number :text (subseq l 1)
		    :path (gethash (xygit-origin-commit-hash commit) paths))
		   lines)
	     (setq commit nil))
	    ((null commit)
	     (when (string-match "^\\([0-9a-f]+\\) \\([0-9]+\\) [0-9]+" l)
	       (let ((hash (match-string 1)))
		 (setq number (parse-integer (match-string 2)))
		 (setq commit (or (gethash hash commits)
				  (setf (gethash hash commits)
					(make-xygit-origin-commit :hash hash)))))))
	    ((string-match "^author \\(.*\\)$" l)
	     (setf (xygit-origin-commit-author commit) (xygit-decode (match-string 1))))
	    ((string-match "^author-time \\([0-9]+\\)$" l)
	     ;; 1970 年からの秒数を、1900 年からにする
	     (setf (xygit-origin-commit-time commit)
		   (+ (parse-integer (match-string 1)) 2208988800)))
	    ((string-match "^previous \\([0-9a-f]+\\) \\(.*\\)$" l)
	     (let ((hash (match-string 1)) (path (match-string 2)))
	       (setf (xygit-origin-commit-previous commit)
		     (list hash (xygit-decode (xygit-unquote path))))))
	    ((string-match "^filename \\(.*\\)$" l)
	     (setf (gethash (xygit-origin-commit-hash commit) paths)
		   (xygit-decode (xygit-unquote (match-string 1)))))))
    (nreverse lines)))

(defun xygit-load-blame (repo commit path)
  "COMMIT の時点 (nil なら作業ツリー) の PATH を調べる。"
  (message "~A の変更の履歴を調べています..." path)
  (multiple-value-bind (code out err)
      (xygit-run repo `("blame" "--porcelain" ,@(and commit (list commit)) "--" ,path))
    (unless (eql code 0)
      (error "~A" (xygit-error-text err)))
    (clear-message)
    (let ((lines (xygit-parse-blame out)))
      (list :title (format nil "blame: ~A (~A)" (xygit-display-path path)
			   (if commit (concat (xygit-short-hash commit) " の時点") "作業ツリー"))
	    :commit commit :path path :lines lines
	    :encoding (xygit-content-encoding
		       (format nil "~{~A~%~}" (mapcar #'xygit-blame-line-text lines)))))))

(defun xygit-fit-column (string width)
  "STRING を、画面で WIDTH 桁になるように、切るか空白を足す。"
  (let ((column 0) (end 0))
    (dotimes (i (length string))
      (let ((w (char-columns (char string i))))
	(when (> (+ column w) width)
	  (return))
	(incf column w)
	(incf end)))
    (concat (subseq string 0 end)
	    (make-sequence 'string (- width column) :initial-element #\SPC))))

(defun xygit-render-blame (data)
  (xygit-insert (getf data :title) :section)
  (insert "\n\n")
  (let ((encoding (getf data :encoding))
	(lines (getf data :lines))
	(n 0))
    (while lines
      ;; 続いている同じコミットの行を、1 つの項目にする
      (let* ((commit (xygit-blame-line-commit (car lines)))
	     (hash (xygit-origin-commit-hash commit))
	     (new (xygit-uncommitted-p hash))
	     (short (if new "--------" (xygit-short-hash hash)))
	     (date (if new
		       (xygit-fit-column "" 10)
		     (format-date-string "%Y-%m-%d" (xygit-origin-commit-time commit))))
	     (author (xygit-fit-column (if new "未コミット"
					 (xygit-display-path (xygit-origin-commit-author commit)))
				       *xygit-blame-author-width*)))
	(xygit-with-item (:type (if new :uncommitted :commit) :value hash
			  :key (list :blame hash n))
	  (while (and lines (eq (xygit-blame-line-commit (car lines)) commit))
	    (xygit-insert short :hash)
	    (insert " ")
	    (xygit-insert date :date)
	    (insert " ")
	    (xygit-insert author :author)
	    ;; ここまでを 32 桁にして、タブの位置がずれないようにする
	    (insert "|"
		    (substitute-string (convert-encoding-to-internal
					encoding (xygit-blame-line-text (pop lines)))
				       "\r$" "")
		    "\n")
	    (incf n)))))))

(defun xygit-blame-line-number ()
  "blame の画面のカーソルの行に当たる、ファイルの行番号を返す。"
  (max 1 (- (current-line-number) *xygit-blame-header-lines*)))

(defun xygit-show-blame (repo commit path line)
  (xygit-show repo :blame "xygit-blame" #'(lambda () (xygit-load-blame repo commit path)))
  (goto-line (+ *xygit-blame-header-lines*
		(max 1 (min (or line 1) (length (getf xygit-data :lines)))))))

(defun xygit-blame ()
  "ファイルの各行を最後に変えたコミットを表示する。ファイルか過去の版のバッファ、xygit の
画面のファイルや差分のところで使う。この画面の中では、カーソルの行の変更の前にさかのぼる。"
  (interactive)
  (if (eq xygit-view :blame)
      (xygit-blame-previous)
    (let ((origin (selected-buffer)))
      (multiple-value-bind (repo commit path line)
	  (values-list (xygit-blame-target))
	(xygit-show-blame repo commit path line)
	(setq xygit-blame-stack nil)
	(setq xygit-origin-buffer origin)))))

(defun xygit-blame-target ()
  "xygit-blame で調べるものを (リポジトリ コミット パス 行) で返す。"
  (cond (xygit-blob
	 (list (first xygit-blob) (second xygit-blob) (third xygit-blob) (current-line-number)))
	((eq buffer-mode 'xygit-mode)
	 (let ((item (xygit-current-item))
	       (revisions (getf xygit-data :revisions)))
	   (unless (and item (member (xygit-item-type item) '(:entry :hunk)))
	     (plain-error "ファイルか差分のところで実行してください"))
	   (when (eq (xygit-item-area item) :untracked)
	     (plain-error "まだ追跡していないファイルです"))
	   (cons xygit-repo
		 (if revisions
		     (xygit-item-revision item revisions)
		   (if (eq (xygit-item-type item) :hunk)
		       (list nil (xygit-file-diff-path (xygit-item-diff item))
			     (xygit-hunk-line item))
		     (list nil (xygit-entry-path (xygit-item-value item)) 1))))))
	(t
	 (let* ((repo (xygit-find-repo))
		(path (xygit-buffer-path repo)))
	   ;; ファイルを調べるので、保存していないと行がずれる
	   (when (buffer-modified-p (selected-buffer))
	     (unless (yes-or-no-p "保存していない変更があります。保存してから表示しますか?")
	       (quit))
	     (save-buffer))
	   (list repo nil path (current-line-number))))))

(defun xygit-blame-previous ()
  "カーソルの行の、最後の変更の前の版にさかのぼる。"
  (let* ((repo xygit-repo)
	 (line (or (nth (1- (xygit-blame-line-number)) (getf xygit-data :lines))
		   (plain-error "ファイルの行で実行してください")))
	 (commit (xygit-blame-line-commit line))
	 (previous (or (xygit-origin-commit-previous commit)
		       (plain-error "このファイルは、このコミットで加わりました。これより前はありません")))
	 (number (xygit-previous-line repo line previous))
	 (stack (cons (list (getf xygit-data :commit) (getf xygit-data :path)
			    (xygit-blame-line-number))
		      xygit-blame-stack))
	 (origin xygit-origin-buffer))
    (xygit-show-blame repo (first previous) (second previous) number)
    (setq xygit-blame-stack stack)
    (setq xygit-origin-buffer origin)
    (message "~A の前の版です (q で戻る)"
	     (let ((hash (xygit-origin-commit-hash commit)))
	       (if (xygit-uncommitted-p hash) "未コミットの変更" (xygit-short-hash hash))))))

(defun xygit-previous-line (repo line previous)
  "LINE (xygit-blame-line) に当たる、変更する前の版 PREVIOUS での行番号を返す。"
  (let* ((hash (xygit-origin-commit-hash (xygit-blame-line-commit line)))
	 (number (xygit-blame-line-original line)))
    (multiple-value-bind (code out)
	(xygit-run repo
		   (append '("diff" "-U0") *xygit-diff-options*
			   (if (xygit-uncommitted-p hash)
			       (list (first previous) "--" (second previous))
			     (list (concat (first previous) ":" (second previous))
				   (concat hash ":" (xygit-blame-line-path line))))))
      (if (eql code 0)
	  (xygit-map-line-back
	   (mapcan #'(lambda (d) (mapcar #'xygit-hunk-header (xygit-file-diff-hunks d)))
		   (xygit-parse-diff out))
	   number)
	number))))

(defun xygit-map-line-back (headers number)
  "差分の @@ の行のリスト HEADERS を使って、変更した後の行番号 NUMBER を、前の行番号にする。"
  (let ((offset 0))
    (dolist (h headers)
      (when (string-match "^@@ -\\([0-9]+\\)\\(,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(,\\([0-9]+\\)\\)? @@" h)
	(let* ((old (parse-integer (match-string 1)))
	       (old-count (if (match-string 3) (parse-integer (match-string 3)) 1))
	       (new (parse-integer (match-string 4)))
	       (new-count (if (match-string 6) (parse-integer (match-string 6)) 1))
	       ;; 0 行のときの番号は、その前の行を指す
	       (first (if (zerop new-count) (1+ new) new)))
	  (cond ((< number first)
		 (return))
		((< number (+ first new-count))
		 (return-from xygit-map-line-back
		   (max 1 (+ old (min (- number new) (max 0 (1- old-count)))))))
		(t
		 (setq offset (- (+ old old-count (if (zerop old-count) 1 0))
				 (+ first new-count))))))))
    (max 1 (+ number offset))))

(defun xygit-quit-blame ()
  "さかのぼる前の画面に戻る。なければ、開く前のバッファに戻る。"
  (let ((origin xygit-origin-buffer)
	(back (car xygit-blame-stack))
	(rest (cdr xygit-blame-stack)))
    (if back
	(progn
	  (apply #'xygit-show-blame xygit-repo back)
	  (setq xygit-blame-stack rest)
	  (setq xygit-origin-buffer origin))
      (xygit-quit-to-origin))))

;;; 選んだもの

(defun xygit-commit-at-point ()
  (let ((item (xygit-current-item)))
    (cond ((and item (eq (xygit-item-type item) :commit))
	   (xygit-item-value item))
	  ((and (eq xygit-view :commit)
		(string-match "^コミット \\(.+\\)$" (getf xygit-data :title)))
	   (match-string 1)))))

(defun xygit-selection ()
  "選択範囲を (開始 . 終了) で返す。なければ nil。行単位の選択なら、行の全体。"
  ;; selection-start-end は選択を解除するので使わない
  (when (member (get-selection-type) '(1 2))
    (let ((start (min (selection-mark) (selection-point)))
	  (end (max (selection-mark) (selection-point))))
      (when (eql (get-selection-type) 1)
	(save-excursion
	  (setq start (progn (goto-char start) (goto-bol) (point))
		end (progn (goto-char end) (goto-eol) (forward-char 1) (point)))))
      (and (< start end)
	   (cons start end)))))

(defun xygit-selected-entries (areas)
  "選択範囲かカーソルのところにある、AREAS のファイルのリストを返す。見出しなら、その
すべて。差分の中では nil。"
  (let ((range (xygit-selection))
	(item (xygit-current-item)))
    (flet ((ok (i) (and (eq (xygit-item-type i) :entry)
			(member (xygit-item-area i) areas)))
	   (values-of (items)
	     (mapcar #'xygit-item-value (sort (copy-list items) #'< :key #'xygit-item-start))))
      (cond (range
	     (values-of (remove-if-not #'(lambda (i)
					   (and (ok i)
						(< (xygit-item-start i) (cdr range))
						(>= (xygit-item-start i)
						    (save-excursion
						      (goto-char (car range))
						      (goto-bol)
						      (point)))))
				       xygit-items)))
	    ((null item) nil)
	    ((ok item) (list (xygit-item-value item)))
	    ((and (eq (xygit-item-type item) :section)
		  (member (xygit-item-value item) areas))
	     (xygit-entries (getf xygit-data :status) (xygit-item-value item)))))))

(defun xygit-selected-lines (item)
  "差分 ITEM の中の選択範囲を、xygit-hunk-patch に渡す関数にする。選んでいなければ nil。"
  (let ((range (xygit-selection)))
    (when range
      (let* ((start (xygit-item-start item))
	     (from (1- (xygit-lines-between start (max start (car range)))))
	     (to (1- (xygit-lines-between start (min (1- (xygit-item-end item))
						     (max start (1- (cdr range))))))))
	#'(lambda (i) (<= from i to))))))

(defun xygit-current-hunk (areas)
  "カーソルか選択範囲の先頭が AREAS の差分の中にあれば、その xygit-item を返す。"
  (let* ((range (xygit-selection))
	 (item (xygit-item-at (if range (car range) (point)))))
    (when (and item
	       (eq (xygit-item-type item) :hunk)
	       (member (xygit-item-area item) areas))
      (when (and range (> (1- (cdr range)) (1- (xygit-item-end item))))
	(plain-error "1 つの差分 (@@ から次の @@ まで) の中だけを選んでください"))
      item)))

(defun xygit-check-status ()
  (unless (eq xygit-view :status)
    (plain-error "状態の画面で実行してください")))

(defun xygit-entry-paths (entries)
  (mapcan #'(lambda (e)
	      (if (xygit-entry-orig e)
		  (list (xygit-entry-path e) (xygit-entry-orig e))
		(list (xygit-entry-path e))))
	  entries))

;;; ステージ

(defun xygit-apply (repo item reverse options)
  "差分 ITEM を git apply で適用する。"
  (let ((patch (or (xygit-hunk-patch (xygit-item-diff item) (xygit-item-value item) reverse
				     (xygit-selected-lines item))
		   (plain-error "選んだ範囲に変更がありません"))))
    (xygit-do repo (append '("apply" "--whitespace=nowarn") options
			   (and reverse '("--reverse")) '("-"))
	      patch)))

(defun xygit-finish (repo)
  (stop-selection)
  (xygit-after-change repo))

(defun xygit-stage ()
  "カーソルのところのファイルか差分をステージする。差分の中で行を選んでいれば、その行だけ。"
  (interactive)
  (xygit-check-status)
  (let ((repo xygit-repo)
	(hunk (xygit-current-hunk '(:unstaged :staged))))
    (cond ((and hunk (eq (xygit-item-area hunk) :staged))
	   (plain-error "すでにステージしてあります"))
	  (hunk
	   (xygit-apply repo hunk nil '("--cached")))
	  (t
	   (let ((entries (xygit-selected-entries '(:untracked :unstaged :unmerged))))
	     (unless entries
	       (plain-error "ステージするものがありません"))
	     (let ((unmerged (remove-if-not #'(lambda (e) (eq (xygit-entry-area e) :unmerged))
					    entries)))
	       (when unmerged
		 (xygit-confirm-resolved repo unmerged)))
	     (xygit-do repo (append '("add" "-A") *xygit-paths-options*)
		       (xygit-paths-input (xygit-entry-paths entries))))))
    (xygit-finish repo)))

(defun xygit-stage-all ()
  "追跡しているファイルの変更を、すべてステージする。"
  (interactive)
  (xygit-check-status)
  (when (xygit-entries (getf xygit-data :status) :unmerged)
    (plain-error "競合しているファイルがあります。1 つずつステージしてください"))
  (xygit-do xygit-repo '("add" "-u"))
  (xygit-finish xygit-repo))

(defun xygit-unborn-p ()
  (null (xygit-status-oid (getf xygit-data :status))))

(defun xygit-unstage ()
  "カーソルのところのファイルか差分をステージから外す。ファイルの内容は変わらない。"
  (interactive)
  (xygit-check-status)
  (let ((repo xygit-repo)
	(hunk (xygit-current-hunk '(:unstaged :staged))))
    (cond ((and hunk (eq (xygit-item-area hunk) :unstaged))
	   (plain-error "ステージしていません"))
	  (hunk
	   (xygit-apply repo hunk t '("--cached")))
	  (t
	   (let ((entries (xygit-selected-entries '(:staged))))
	     (unless entries
	       (plain-error "ステージから外すものがありません"))
	     (xygit-do repo (append (if (xygit-unborn-p)
					'("rm" "--cached" "-r" "-q" "-f")
				      '("reset" "-q"))
				    *xygit-paths-options*)
		       (xygit-paths-input (xygit-entry-paths entries))))))
    (xygit-finish repo)))

(defun xygit-unstage-all ()
  "すべてステージから外す。ファイルの内容は変わらない。"
  (interactive)
  (xygit-check-status)
  (unless (xygit-entries (getf xygit-data :status) :staged)
    (plain-error "ステージした変更はありません"))
  (when (yes-or-no-p "すべてステージから外しますか?~%(ファイルの内容は変わりません)")
    (if (xygit-unborn-p)
	(xygit-do xygit-repo '("rm" "--cached" "-r" "-q" "-f" "."))
      (xygit-do xygit-repo '("reset" "-q")))
    (xygit-finish xygit-repo)))

;;; 競合の解決
;;;
;;; ファイルの全体を片方の内容にするのは、状態の画面の e (xygit-conflict-menu)。開いたファイル
;;; の中で 1 つずつ選ぶのは、マイナーモード xygit-conflict-mode。
;;; 「こちら」は git の ours (印の上側)、「相手」は theirs (下側)。リベースでは、移す先が
;;; ours で、自分のコミットが theirs になるので、画面にはどのコミットかも出す。

(defun xygit-conflict-sides (repo)
  "競合している 2 つの側の説明を、(こちら 相手) で返す。"
  (flet ((commit (ref)
	   (or (xygit-output-line repo (list "log" "-1" "--format=%h %s" ref "--")) ref)))
    (let ((name (find-if #'(lambda (x)
			     (eql 0 (xygit-run repo (list "rev-parse" "-q" "--verify" x))))
			 (mapcar #'car *xygit-operations*)))
	  (branch (xygit-output-line repo '("symbolic-ref" "--short" "-q" "HEAD"))))
      (list (cond ((equal name "REBASE_HEAD")
		   (concat "移す先: " (commit "HEAD")))
		  (branch
		   (concat branch ": " (commit "HEAD")))
		  (t
		   (commit "HEAD")))
	    (cond ((null name)		; stash pop など
		   "取り込もうとした変更")
		  ((equal name "REBASE_HEAD")
		   (concat "移しているコミット: " (commit name)))
		  ((equal name "REVERT_HEAD")
		   (concat "取り消したあと: " (commit name)))
		  (t
		   (commit name)))))))

(defun xygit-conflict-menu ()
  "カーソルのところの、競合しているファイルを解決する。"
  (interactive)
  (xygit-check-status)
  (let* ((repo xygit-repo)
	 (entries (or (xygit-selected-entries '(:unmerged))
		      (plain-error "競合しているファイルのところで実行してください")))
	 (sides (xygit-conflict-sides repo)))
    (xygit-menu (format nil "競合の解決: ~A~@[ など ~D 個~]"
			(xygit-display-path (xygit-entry-path (car entries)))
			(and (cdr entries) (length entries)))
		(list (list #\o (format nil "ファイル全体を「こちら」にする (~A)" (first sides))
			    #'(lambda () (xygit-adopt repo entries :ours (first sides))))
		      (list #\t (format nil "ファイル全体を「相手」にする (~A)" (second sides))
			    #'(lambda () (xygit-adopt repo entries :theirs (second sides))))
		      (list #\e "ファイルを開いて、1 つずつ選ぶ"
			    #'(lambda ()
				(when (cdr entries)
				  (plain-error "ファイルを 1 つだけ選んでください"))
				(xygit-visit-conflict repo (xygit-entry-path (car entries)))))))))

(defun xygit-path-buffers (repo paths)
  "REPO の PATHS を開いているバッファのリストを返す。"
  (let ((names (mapcar #'(lambda (p) (xygit-repo-file-name repo p)) paths))
	(test (if (eq (xygit-repo-kind repo) :local) #'string-equal #'string=)))
    (remove-if-not #'(lambda (b) (member (buffer-persistent-file-name b) names :test test))
		   (xygit-repo-buffers repo))))

(defun xygit-adopt (repo entries side description)
  "競合している ENTRIES を SIDE (:ours か :theirs) の内容にして、ステージする。その側で
削除されていれば、ファイルを削除する。"
  (let* ((codes (if (eq side :ours) '("UU" "AA" "UD" "AU") '("UU" "AA" "DU" "UA")))
	 (label (if (eq side :ours) "こちら" "相手"))
	 (kept nil)
	 (removed nil))
    (dolist (e entries)
      (if (member (xygit-entry-code e) codes :test #'string=)
	  (push (xygit-entry-path e) kept)
	(push (xygit-entry-path e) removed)))
    (setq kept (nreverse kept) removed (nreverse removed))
    ;; 保存していない古い内容で、あとから上書きしてしまわないようにする
    (let ((modified (find-if #'buffer-modified-p
			     (xygit-path-buffers repo (append kept removed)))))
      (when modified
	(plain-error "保存していない変更があります。保存するか、閉じてください: ~A"
		     (buffer-name modified))))
    (unless (yes-or-no-p "「~A」(~A) を採用して、ステージしますか?~%競合していないところも含めて、ファイル全体が置き換わります。~@[~%~%置き換えるファイル:~{~%  ~A~}~]~@[~%~%「~A」にはないので、削除するファイル:~{~%  ~A~}~]"
			 label description
			 (xygit-abbreviated-paths kept)
			 (and removed label) (xygit-abbreviated-paths removed))
      (quit))
    (when kept
      (xygit-do repo (append (list "checkout" "-q" (if (eq side :ours) "--ours" "--theirs"))
			     *xygit-paths-options*)
		(xygit-paths-input kept))
      (xygit-do repo (append '("add" "-A") *xygit-paths-options*)
		(xygit-paths-input kept)))
    (when removed
      (xygit-do repo (append '("rm" "-q") *xygit-paths-options*)
		(xygit-paths-input removed)))
    ;; リモートのファイルは、xygit-revert-buffers では読み直さない
    (when (eq (xygit-repo-kind repo) :remote)
      (dolist (b (xygit-path-buffers repo kept))
	(save-excursion
	  (set-buffer b)
	  (ignore-errors (revert-buffer)))))
    (xygit-finish repo)
    (message "~D 個のファイルを「~A」の内容にして、ステージしました" (length entries) label)))

(defun xygit-abbreviated-paths (paths)
  "確認の画面に出す PATHS。多ければ、残りを ... にする。"
  (let ((names (mapcar #'xygit-display-path paths)))
    (if (> (length names) 10)
	(append (subseq names 0 10) '("..."))
      names)))

(defun xygit-paths-with-markers (repo paths)
  "PATHS のうち、作業ツリーのファイルに競合の印が残っているもののリストを返す。"
  (let ((args '("grep" "-l" "-z" "-I" "-G"
		"-e" "^<<<<<<< " "-e" "^||||||| " "-e" "^>>>>>>> " "--"))
	(names (format nil "~{~A ~}" paths)))
    (multiple-value-bind (code out err)
	;; git grep は、名前を標準入力から読めない。コマンドラインに書けなければ、全体を探す
	(xygit-run repo (if (and (< (length names) 8000)
				 (si:shift-jis-string-p names))
			    (append args paths)
			  args))
      (case code
	(0 (let ((found (split-string (xygit-decode out) (code-char 0))))
	     (remove-if-not #'(lambda (p) (member p found :test #'string=)) paths)))
	(1 nil)
	(t (error "競合の印を調べられませんでした~%~A" (xygit-error-text err)))))))

(defun xygit-confirm-resolved (repo entries)
  "競合している ENTRIES を、解決したものとしてステージしてよいかを確認する。"
  (let* ((paths (mapcar #'xygit-entry-path entries))
	 (modified (find-if #'buffer-modified-p (xygit-path-buffers repo paths))))
    (when modified
      (plain-error "保存していない変更があります。先に保存してください: ~A" (buffer-name modified)))
    (let ((left (xygit-paths-with-markers repo paths)))
      (unless (if left
		  (yes-or-no-p "競合の印 (<<<<<<< や >>>>>>>) が残っています。~%このままステージしますか?~%~{~%  ~A~}"
			       (xygit-abbreviated-paths left))
		(yes-or-no-p "競合を解決したものとしてステージします。よいですか?~%~{~%  ~A~}"
			     (xygit-abbreviated-paths paths)))
	(quit)))))

;;; ファイルの中の競合

(defvar *xygit-conflict-start-regexp* (compile-regexp "^<<<<<<<\\( \\|$\\)"))
(defvar *xygit-conflict-marker-regexp*
  (compile-regexp "^\\(<<<<<<<\\||||||||\\|=======\\|>>>>>>>\\)\\( \\|$\\)"))

(defvar-local xygit-conflict-mode nil)

(defvar *xygit-conflict-mode-map* nil)
(unless *xygit-conflict-mode-map*
  (setq *xygit-conflict-mode-map* (make-sparse-keymap))
  (dolist (x '((#\n xygit-next-conflict) (#\p xygit-previous-conflict)
	       (#\o xygit-keep-ours) (#\t xygit-keep-theirs) (#\b xygit-keep-both)))
    (define-key *xygit-conflict-mode-map* (list #\C-c #\^ (first x)) (second x))))

(defun xygit-conflict-mode (&optional (arg nil sv))
  "ファイルの中の競合を 1 つずつ解決するマイナーモード。
C-c ^ n / p で次・前の競合へ移り、C-c ^ o / t / b で、こちら・相手・両方を残す。"
  (interactive "p")
  (toggle-mode 'xygit-conflict-mode arg sv)
  (if xygit-conflict-mode
      (set-minor-mode-map *xygit-conflict-mode-map*)
    (unset-minor-mode-map *xygit-conflict-mode-map*))
  (update-mode-line t))

(pushnew '(xygit-conflict-mode . "Conflict") *minor-mode-alist* :key #'car)

(defun xygit-count-conflicts ()
  (save-excursion
    (goto-char (point-min))
    (let ((count 0))
      (while (scan-buffer *xygit-conflict-start-regexp* :no-dup (plusp count))
	(incf count))
      count)))

(defun xygit-visit-conflict (repo path)
  "競合しているファイル PATH を開いて、最初の競合へ移る。"
  (xygit-visit-worktree repo path)
  (let ((count (xygit-count-conflicts)))
    (if (zerop count)
	(message "競合の印はありません")
      (progn
	(xygit-conflict-mode t)
	(goto-char (point-min))
	(scan-buffer *xygit-conflict-start-regexp*)
	(message "競合が ~D 個あります。C-c ^ のあとに o こちら、t 相手、b 両方、n 次、p 前" count)))))

(defun xygit-next-conflict ()
  "次の競合へ移る。"
  (interactive)
  (unless (scan-buffer *xygit-conflict-start-regexp* :no-dup t)
    (plain-error "この先に競合はありません")))

(defun xygit-previous-conflict ()
  "前の競合へ移る。競合の中なら、その先頭へ移る。"
  (interactive)
  (unless (scan-buffer *xygit-conflict-start-regexp* :reverse t :no-dup t)
    (plain-error "この前に競合はありません")))

(defun xygit-conflict-at-point ()
  "カーソルのところの競合の位置を (始め こちらの始め こちらの終わり 相手の始め 相手の終わり
終わり) で返す。競合の中でなければ nil。"
  (save-excursion
    (let ((opoint (progn (goto-bol) (point)))
	  start ours ours-end theirs ambiguous)
      (unless (or (looking-at *xygit-conflict-start-regexp*)
		  (scan-buffer *xygit-conflict-start-regexp* :reverse t :no-dup t))
	(return-from xygit-conflict-at-point nil))
      (setq start (point))
      (while (and (forward-line 1)
		  (scan-buffer *xygit-conflict-marker-regexp*))
	(let ((bol (point))
	      (c (char-after (point)))
	      (next (save-excursion
		      (if (forward-line 1) (point) (point-max)))))
	  (unless ours
	    (setq ours (save-excursion (goto-char start) (forward-line 1) (point))))
	  (case c
	    (#\< (return nil))
	    (#\| (unless (or ours-end theirs)
		   (setq ours-end bol)))
	    (#\= (if theirs
		     (setq ambiguous t)
		   (setq ours-end (or ours-end bol)
			 theirs next)))
	    (#\> (when (or (null theirs) (> opoint bol))
		   (return nil))
	     ;; ファイルの内容にも同じ行があると、どれが区切りか分からない
	     (when ambiguous
	       (plain-error "======= の行が 2 つ以上あります。手で直してください"))
	     (return (list start ours ours-end theirs bol next)))))))))

(defun xygit-keep (side)
  (multiple-value-bind (start ours ours-end theirs theirs-end end)
      (values-list (or (xygit-conflict-at-point)
		       (plain-error "競合 (<<<<<<< から >>>>>>> まで) の中で実行してください")))
    (let ((text (concat (if (member side '(:ours :both)) (buffer-substring ours ours-end) "")
			(if (member side '(:theirs :both)) (buffer-substring theirs theirs-end) ""))))
      (delete-region start end)
      (goto-char start)
      (insert text)
      (goto-char start)
      (let ((count (xygit-count-conflicts)))
	(if (zerop count)
	    (message "競合はなくなりました。保存してから、xygit の画面で s を押してください")
	  (message "残りの競合は ~D 個です" count))))))

(defun xygit-keep-ours ()
  "カーソルのところの競合で、こちら (上側) を残す。"
  (interactive "*")
  (xygit-keep :ours))

(defun xygit-keep-theirs ()
  "カーソルのところの競合で、相手 (下側) を残す。"
  (interactive "*")
  (xygit-keep :theirs))

(defun xygit-keep-both ()
  "カーソルのところの競合で、両方を、こちら、相手の順に残す。"
  (interactive "*")
  (xygit-keep :both))

;;; 変更を捨てる

(defun xygit-backup (repo)
  "捨てる前の変更を、あとで戻せるように控えておき、そのハッシュを返す。作業ツリーと
スタッシュの一覧は変わらない。控えは、git gc で消えるまで残る。"
  (multiple-value-bind (code out err)
      (xygit-run repo '("stash" "create" "xygit backup"))
    ;; 競合しているときや、名前とメールアドレスの設定がないときなど
    (unless (or (eql code 0)
		(yes-or-no-p "捨てる変更の控えを作れませんでした。捨てると戻せません。続けますか?~%~%~A"
			     (xygit-error-text err)))
      (quit))
    (let ((hash (and (eql code 0)
		     (string-right-trim "\r\n" (xygit-decode out)))))
      (when (and hash (string/= hash ""))
	(xygit-log-command (list "stash" "create") 0
			   (format nil "捨てる前の変更の控え: ~A~%戻すには: git stash apply ~A" hash hash))
	hash))))

(defun xygit-untracked-warning (repo paths)
  "追跡していない PATHS を捨てたとき、どうなるかの説明を返す。"
  (cond ((null paths) nil)
	((not (eq (xygit-repo-kind repo) :local))
	 "追跡していないファイルは完全に削除し、戻せません。")
	((some #'(lambda (p) (string-match "/$" p)) paths)
	 "追跡していないファイルはごみ箱に入れますが、フォルダは完全に削除し、戻せません。")
	(t
	 "追跡していないファイルはごみ箱に入れます。")))

(defun xygit-delete-untracked (repo paths)
  (xygit-check-file-names repo paths)
  (if (eq (xygit-repo-kind repo) :local)
      ;; ごみ箱に入れる
      (dolist (path paths)
	(let ((file (string-right-trim "/" (xygit-repo-file-name repo path))))
	  (if (file-directory-p file)
	      (xygit-do repo (list "clean" "-f" "-d" "-q" "--" path))
	    (delete-file file :recycle t))))
    (xygit-do repo (append '("clean" "-f" "-d" "-q" "--") paths))))

(defun xygit-discard ()
  "カーソルのところの変更を捨てる。追跡していないファイルは削除する。"
  (interactive)
  (unless (xygit-stash-at-point)
    (xygit-check-status))
  (let* ((repo xygit-repo)
	 (item (xygit-current-item))
	 (hunk (xygit-current-hunk '(:unstaged :staged))))
    (when (or (and hunk (eq (xygit-item-area hunk) :staged))
	      (and item (eq (xygit-item-area item) :staged))
	      (and item (eq (xygit-item-value item) :staged)))
      (error "ステージした変更は、u でステージから外してから捨ててください"))
    (when (and item (or (eq (xygit-item-area item) :unmerged)
			(eq (xygit-item-value item) :unmerged)))
      (plain-error "競合しているファイルは、e で解決してください"))
    (cond ((and item (eq (xygit-item-type item) :stash))
	   (xygit-stash-drop (xygit-item-value item)))
	  (hunk
	   (unless (yes-or-no-p "~A~%この差分を捨てますか?"
				(xygit-file-diff-path (xygit-item-diff hunk)))
	     (quit))
	   (let ((backup (xygit-backup repo)))
	     (xygit-apply repo hunk t nil)
	     (xygit-finish repo)
	     (xygit-discarded-message backup)))
	  (t
	   (let* ((entries (or (xygit-selected-entries '(:untracked :unstaged))
			       (plain-error "捨てる変更がありません")))
		  (untracked (remove-if-not #'(lambda (e) (eq (xygit-entry-area e) :untracked))
					    entries))
		  (tracked (remove-if #'(lambda (e) (eq (xygit-entry-area e) :untracked))
				      entries))
		  (names (mapcar #'xygit-entry-path entries)))
	     ;; 途中まで捨ててからエラーにならないように、先に調べる
	     (xygit-check-file-names repo (mapcar #'xygit-entry-path untracked))
	     (unless (yes-or-no-p "次の ~D 個の変更を捨てますか?~@[~%~A~]~%~{~%  ~A~}~@[~%  ...~]"
				  (length names)
				  (xygit-untracked-warning repo (mapcar #'xygit-entry-path untracked))
				  (subseq names 0 (min 10 (length names)))
				  (> (length names) 10))
	       (quit))
	     (let ((backup (and tracked (xygit-backup repo))))
	       (when tracked
		 (xygit-do repo (append '("checkout" "-q") *xygit-paths-options*)
			   (xygit-paths-input (mapcar #'xygit-entry-path tracked))))
	       (when untracked
		 (xygit-delete-untracked repo (mapcar #'xygit-entry-path untracked)))
	       (xygit-finish repo)
	       (xygit-discarded-message backup)))))))

(defun xygit-discarded-message (backup)
  (if backup
      (message "捨てました。戻すには git stash apply ~A (くわしくは $)" (subseq backup 0 10))
    (message "捨てました")))

;;; メニュー

(defvar *xygit-menu-buffer* " *xygit-menu*")

(defun xygit-read-key ()
  (read-char *keyboard*))

(defvar *xygit-options* nil
  "メニューで選んだ、git に渡すオプションのリスト。メニューの関数を呼ぶ間だけ値がある。")

(defun xygit-option-p (option)
  (and (member option *xygit-options* :test #'string=) t))

(defun xygit-options-text (options)
  "確認の文面に付ける、OPTIONS の説明。なければ空の文字列。"
  (format nil "~@[~%~%オプション: ~{~A~^ ~}~]" options))

(defun xygit-render-menu (title items switches chosen)
  (setq buffer-read-only nil)
  (erase-buffer (selected-buffer))
  (clear-all-text-attributes)
  (xygit-insert title :section)
  (insert "\n")
  (dolist (x switches)
    (let ((on (cdr (assoc x chosen))))
      (insert " ")
      (xygit-insert (format nil "~A~A" (first x) (second x)) :key)
      (insert (if on " [*] " " [ ] ") (third x) " (")
      (xygit-insert (or on (fourth x)) (and on :added))
      (insert ")\n")))
  (dolist (x items)
    (insert " ")
    (xygit-insert (string (first x)) :key)
    (insert "  " (second x) "\n"))
  (goto-char (point-min))
  (set-buffer-modified-p nil))

(defun xygit-toggle-switch (switch chosen)
  "SWITCH のオンとオフを切り替えた CHOSEN を返す。= で終わるオプションは、オンにするときに
値を聞く。空ならオフのまま。"
  (if (assoc switch chosen)
      (remove switch chosen :key #'car)
    (let* ((option (fourth switch))
	   (value (if (string-match "=$" option)
		      (read-string (concat option " ") :default "")
		    nil)))
      (if (equal value "")
	  chosen
	(acons switch (concat option (or value "")) chosen)))))

(defun xygit-menu (title items &optional switches)
  "ITEMS ((キー 説明 関数) ...) を表示し、押されたキーの関数を呼ぶ。SWITCHES は、2 つのキーで
切り替えるオプション ((1 つ目のキー 2 つ目のキー 説明 オプション) ...)。選んだものは、
関数を呼ぶ間 *xygit-options* に入れる。次に開いたときは、すべてオフに戻る。"
  (let ((conf (current-window-configuration))
	(buffer (selected-buffer))
	(menu (get-buffer-create *xygit-menu-buffer*))
	(choice nil)
	(chosen nil)
	(notice nil)
	(*xygit-reading* t))
    (unwind-protect
	(progn
	  (pop-to-buffer menu (- (min (+ (length items) (length switches) 3) 16)))
	  (setq need-not-save t)
	  (loop
	    (xygit-render-menu title items switches chosen)
	    (refresh-screen)
	    (message "~A" (or notice
			      (if switches
				  "キーを押してください (- などで始まるものはオプションの切り替え、q か C-g で中止)"
				"キーを押してください (q か C-g で中止)")))
	    (setq notice nil)
	    (let ((c (xygit-read-key)))
	      (unless (find c switches :key #'first)
		(setq choice (find c items :key #'first))
		(unless (or choice (member c '(#\q #\C-g #\ESC)))
		  (message "~A は使えません" c)
		  (ding))
		(return))
	      (message "~A" c)
	      (let* ((d (xygit-read-key))
		     (switch (find-if #'(lambda (x) (and (eql (first x) c) (eql (second x) d)))
				      switches)))
		(cond (switch
		       (setq chosen (xygit-toggle-switch switch chosen)))
		      ((member d '(#\C-g #\ESC))
		       (return))
		      (t
		       (setq notice (format nil "~A~A は使えません" c d))
		       (ding)))))))
      (set-window-configuration conf)
      (set-buffer buffer)
      (delete-buffer menu))
    (unless choice
      (quit))
    (clear-message)
    (let ((*xygit-reading* nil)
	  (*xygit-options* (mapcan #'(lambda (x)
				       (let ((on (assoc x chosen)))
					 (and on (list (cdr on)))))
				   switches)))
      (funcall (third choice)))))

(defun xygit-dispatch ()
  "使えるキーの一覧を表示する。"
  (interactive)
  (with-output-to-temp-buffer ("*xygit-help*" t)
    (princ "xygit のキー

カーソルのところ
  TAB  開く・閉じる            RET  ファイルやコミットを開く
  s    ステージする            u    ステージから外す
  S    すべてステージする      U    すべて外す
  k    変更を捨てる            w    コミットのハッシュをコピー
  e    競合を解決する          o    今のファイルを開く
  B    行ごとの最後の変更 (blame)。その画面では、変更の前にさかのぼる
  D    空白の違いを無視するかを切り替える (コミットと差分の画面)
  (コミットの画面の RET は、ファイルのその時点の版を開く)
  (差分の中で行を選んで s / u / k を押すと、その行だけ)

移動
  n p  次・前の項目            M-n M-p  次・前の見出し
  g    更新                    q    閉じる

コマンド (続けてキーを押す。オプションは、-a のように押して切り替える)
  c  コミット      b  ブランチ      l  ログ          d  差分
  P  プッシュ      F  プル          f  フェッチ      z  スタッシュ
  m  マージ        r  リベース      t  タグ          X  リセット
  A  チェリーピック  V  リバート
  i  無視するファイルに加える (.gitignore)
  I  リポジトリを作る (init)     C  クローン

  $    実行した git のコマンドと出力
  C-g  動いている git を中止
")))

(defun xygit-check-ref (name)
  (when (or (null name) (string= name "") (string-match "^-" name)
	    (find-if #'(lambda (c) (<= (char-code c) 32)) name))
    (plain-error "名前が正しくありません: ~A" (or name "")))
  name)

(defun xygit-refs (repo &rest patterns)
  (let ((out (xygit-output repo (append '("for-each-ref" "--format=%(refname:short)") patterns))))
    (and out
	 (remove-if #'(lambda (r) (string-match "/HEAD$\\|^origin$" r)) (xygit-lines out)))))

(defun xygit-read-ref (prompt repo patterns &optional default)
  (xygit-check-ref (completing-read prompt (apply #'xygit-refs repo patterns)
				    :default (or default ""))))

(defun xygit-remotes (repo)
  (let ((out (xygit-output repo '("remote"))))
    (and out (xygit-lines out))))

(defun xygit-read-remote (prompt repo)
  (let ((remotes (or (xygit-remotes repo) (plain-error "リモートが登録されていません"))))
    (if (cdr remotes)
	(xygit-check-ref (completing-read prompt remotes :must-match t
					  :default (or (find "origin" remotes :test #'string=)
						       (car remotes))))
      (car remotes))))

(defun xygit-current-branch (repo)
  (or (xygit-output-line repo '("symbolic-ref" "--short" "-q" "HEAD"))
      (plain-error "ブランチから切り離されています")))

;;; コミット

(defvar *xygit-scissors* "# ------------------------ この行より下は、コミットメッセージに含まれません ------------------------")

(defvar-local xygit-commit-options nil)
(defvar-local xygit-commit-configuration nil)
(defvar-local xygit-commit-key nil)	; 書きかけの種類。xygit-draft-key を参照
(defvar-local xygit-commit-saved nil)	; 書きかけのファイルがあれば t

(defvar *xygit-commit-mode-map* nil)
(unless *xygit-commit-mode-map*
  (setq *xygit-commit-mode-map* (make-sparse-keymap))
  (define-key *xygit-commit-mode-map* '(#\C-c #\C-c) 'xygit-commit-finish)
  (define-key *xygit-commit-mode-map* '(#\C-c #\C-k) 'xygit-commit-cancel)
  (define-key *xygit-commit-mode-map* '(#\C-c #\C-d) 'xygit-commit-show-diff)
  (define-key *xygit-commit-mode-map* '(#\C-x #\C-s) 'xygit-commit-save)
  (define-key *xygit-commit-mode-map* #\C-g 'xygit-cancel))

(defun xygit-commit-mode ()
  "コミットメッセージを書くモード。C-c C-c でコミットし、C-c C-k で中止する。C-x C-s で、
書きかけを保存する。C-c C-d で、コミットする差分を表示する。"
  (interactive)
  (kill-all-local-variables)
  (setq buffer-mode 'xygit-commit-mode)
  (setq mode-name "Git Commit")
  (use-keymap *xygit-commit-mode-map*)
  ;; 本体に確認させると、ファイル名を付けて保存させようとする。閉じるときと終了するときの
  ;; 確認は、xygit-commit-query-kill で行う
  (setq need-not-save t)
  (setq auto-save nil)
  (run-hooks '*xygit-commit-mode-hook*))

;;; 書きかけのメッセージ
;;;
;;; .git (作業ツリーごとのもの) の xygit-draft-* に置く。COMMIT_EDITMSG は git が上書きする
;;; ので使わない。1 行目が xygit-draft-key の値で、残りがメッセージ。

(defun xygit-draft-key (repo options status merging)
  "書きかけの種類を \"種類\" か \"種類 ハッシュ\" で返す。直前のコミットを直しているときと、
マージの途中のものは、同じコミットを直すとき、同じマージのときにだけ戻す。"
  (cond ((member "--amend" options :test #'string=)
	 (format nil "amend ~A" (xygit-status-oid status)))
	(merging
	 (format nil "merge ~A" (or (xygit-output-line repo '("rev-parse" "-q" "--verify" "MERGE_HEAD"))
				    "")))
	(t "commit")))

(defun xygit-draft-name (key)
  (concat "xygit-draft-" (subseq key 0 (position #\SPC key))))

(defun xygit-draft-file (repo key)
  "手元の REPO で、書きかけを置くファイルの名前を返す。"
  (xygit-git-file repo (xygit-draft-name key)))

(defun xygit-git-file (repo name)
  "手元の REPO の .git (作業ツリーごとのもの) にある NAME のパスを返す。"
  (let ((file (concat (string-right-trim "/" (or (xygit-repo-git-dir repo)
						 (xygit-output-line repo '("rev-parse" "--absolute-git-dir"))
						 (error "リポジトリを開けません")))
		      "/" name)))
    (unless (si:shift-jis-string-p file)
      (error "Shift_JIS にない文字を含む場所には保存できません~%~A" file))
    file))

(defun xygit-file-script (repo file script)
  "離れた REPO で、$f を FILE (シェルの式) にして SCRIPT を実行し、出力 (バイト列) を返す。
SCRIPT は、最後に XYGIT-OK を出力する。"
  (let ((output (xygit-prefetch-output repo (format nil "f=~A || exit 1~%~A~%" file script))))
    ;; 終了コードは受け取れないので、最後まで動いたかを印で調べる
    (unless (and output (string-match "XYGIT-OK\n\\'" output))
      (error "~A~%ファイルを読み書きできませんでした" (xygit-repo-file-name repo "")))
    (subseq output 0 (match-beginning 0))))

(defun xygit-draft-script (repo key script)
  "離れた REPO で、書きかけのファイルを $f として SCRIPT を実行し、出力 (バイト列) を返す。"
  (xygit-file-script repo (format nil "$(git rev-parse --git-path ~A)" (xygit-draft-name key)) script))

(defun xygit-write-draft (repo key text)
  (let ((bytes (xygit-encode (concat key "\n" text))))
    (if (eq (xygit-repo-kind repo) :local)
	(xygit-write-bytes (xygit-draft-file repo key) bytes)
      (xygit-draft-script repo key
			  (format nil "base64 -d > \"$f\" <<'XYGIT_EOF' && echo XYGIT-OK~%~A~%XYGIT_EOF"
				  (string-right-trim "\n" (si:base64-encode bytes)))))))

(defun xygit-read-draft (repo key)
  "KEY の書きかけのメッセージを返す。なければ nil。"
  (let* ((bytes (if (eq (xygit-repo-kind repo) :local)
		    (let ((file (xygit-draft-file repo key)))
		      (if (file-exist-p file) (xygit-read-bytes file) ""))
		  (xygit-draft-script repo key
				      "if [ -f \"$f\" ]; then cat \"$f\" || exit 1; fi; echo XYGIT-OK")))
	 (end (position #\LFD bytes)))
    (and end
	 (string= (subseq bytes 0 end) key)
	 (xygit-decode (subseq bytes (1+ end))))))

(defun xygit-delete-draft (repo key)
  (if (eq (xygit-repo-kind repo) :local)
      (delete-file (xygit-draft-file repo key) :if-does-not-exist :skip)
    (xygit-draft-script repo key "rm -f \"$f\" && echo XYGIT-OK")))

(defun xygit-commit-save ()
  "書きかけのメッセージを保存する。次にコミットの画面を開いたときに戻る。空なら、保存して
あるものを消す。"
  (interactive)
  (unless (and xygit-repo (eq buffer-mode 'xygit-commit-mode))
    (plain-error "コミットメッセージの画面ではありません"))
  (let ((text (xygit-commit-message-text)))
    (if text
	(xygit-write-draft xygit-repo xygit-commit-key text)
      (xygit-delete-draft xygit-repo xygit-commit-key))
    (setq xygit-commit-saved (and text t))
    (set-buffer-modified-p nil)
    (message (if text
		 "書きかけのメッセージを保存しました (コミットは C-c C-c)"
	       "メッセージが空なので、保存した書きかけを消しました")))
  t)

(defun xygit-commit-query-kill ()
  "カレントバッファが書きかけのメッセージなら、保存するかを確認する。nil なら閉じない。"
  (when (and (eq buffer-mode 'xygit-commit-mode)
	     xygit-repo
	     (buffer-modified-p (selected-buffer))
	     (yes-no-or-cancel-p "~A~%書きかけのコミットメッセージを保存しますか?"
				 (buffer-name (selected-buffer))))
    (xygit-commit-save))
  t)

(defun xygit-commit-query-kill-xyzzy ()
  "xyzzy を終了するときに、すべての書きかけのメッセージについて確認する。"
  (dolist (b (buffer-list) t)
    (save-excursion
      (set-buffer b)
      (xygit-commit-query-kill))))

(add-hook '*query-kill-buffer-hook* 'xygit-commit-query-kill)
(add-hook '*query-kill-xyzzy-hook* 'xygit-commit-query-kill-xyzzy)

(defvar *xygit-commit-switches*
  '((#\- #\a "追跡しているファイルの変更を、すべて含める" "--all")
    (#\- #\e "変更がなくてもコミットする" "--allow-empty")
    (#\- #\n "フックを動かさない" "--no-verify")
    (#\- #\R "作者と日付を、いまのものにする (直すときだけ)" "--reset-author")
    (#\+ #\s "Signed-off-by を付ける" "--signoff")))

(defun xygit-commit-menu ()
  (interactive)
  (let ((repo xygit-repo)
	(commit (xygit-commit-at-point)))
    (xygit-menu "コミット"
		(list (list #\c "コミットする" #'(lambda () (xygit-commit-start repo)))
		      (list #\a "直前のコミットを直す (メッセージも編集)"
			    #'(lambda () (xygit-commit-amend repo '("--amend"))))
		      (list #\e "直前のコミットに、ステージした変更を足す (メッセージはそのまま)"
			    #'(lambda () (xygit-commit-extend repo)))
		      (list #\f (format nil "ステージした変更を ~A に混ぜる (fixup)"
					(or commit "過去のコミット"))
			    #'(lambda () (xygit-commit-fixup repo commit)))
		      (list #\s (format nil "ステージした変更を ~A に混ぜて、メッセージも直す (squash)"
					(or commit "過去のコミット"))
			    #'(lambda () (xygit-commit-squash repo commit)))
		      (list #\w "直前のコミットのメッセージだけを直す"
			    #'(lambda () (xygit-commit-amend repo '("--amend" "--only")))))
		*xygit-commit-switches*)))

(defun xygit-commit-start (repo)
  (let* ((data (xygit-load-status repo))
	 (status (getf data :status))
	 (merging (string-match "^マージ" (or (getf data :operation) "")))
	 (options *xygit-options*)
	 (all (xygit-option-p "--all")))
    ;; git は、新しいコミットではエラーにする
    (when (xygit-option-p "--reset-author")
      (plain-error "--reset-author は、直前のコミットを直すときだけ使えます"))
    (when (xygit-entries status :unmerged)
      (plain-error "競合しているファイルがあります。解決してステージしてください"))
    (unless (or (xygit-entries status :staged)
		(and all (xygit-entries status :unstaged))
		(getf data :operation)
		(xygit-option-p "--allow-empty"))
      (if (and (not all)
	       (xygit-entries status :unstaged)
	       (yes-or-no-p "ステージした変更がありません。~%追跡しているファイルの変更を、すべてコミットしますか?"))
	  (setq options (cons "--all" options))
	(plain-error "コミットする変更がありません")))
    (xygit-commit-edit repo options
		       (if merging
			   (or (xygit-merge-message repo) "")
			 "")
		       status merging)))

(defun xygit-merge-message (repo)
  (let ((name (xygit-output-line repo '("name-rev" "--name-only" "--no-undefined" "MERGE_HEAD"))))
    (format nil "Merge ~A~%" (if name (concat "branch '" name "'") "commit"))))

(defun xygit-check-pushed (repo &optional (commit "HEAD"))
  "COMMIT がすでに送ってあれば、直してよいかを確認する。"
  (let ((out (xygit-output repo (list "branch" "-r" "--contains" commit "--format=%(refname:short)"))))
    (when (and out (string/= (string-trim "\r\n " out) "")
	       (not (yes-or-no-p "このコミットは、すでに ~A に送ってあります。~%それでも直しますか?"
				 (xygit-first-line out))))
      (quit))))

(defun xygit-commit-amend (repo options)
  (xygit-check-pushed repo)
  ;; メッセージだけを直すとき (--only) は、--all と一緒に使えない
  (setq options (append options
			(if (member "--only" options :test #'string=)
			    (remove "--all" *xygit-options* :test #'string=)
			  *xygit-options*)))
  (let ((message-text (or (xygit-output repo '("log" "-1" "--format=%B"))
			  (plain-error "まだコミットがありません"))))
    (xygit-commit-edit repo options (concat (string-right-trim "\n" message-text) "\n")
		       (getf (xygit-load-status repo) :status))))

(defun xygit-commit-extend (repo)
  (xygit-check-pushed repo)
  (xygit-start-and-refresh repo `("commit" "--amend" "--no-edit" ,@*xygit-options*)))

(defun xygit-commit-edit (repo options message-text status &optional merging)
  (let ((conf (current-window-configuration))
	(buffer (find-if #'(lambda (b)
			     (save-excursion
			       (set-buffer b)
			       (and (eq buffer-mode 'xygit-commit-mode)
				    (xygit-repo-equal xygit-repo repo))))
			 (buffer-list)))
	(key nil)
	(draft nil)
	(problem nil))
    (if buffer
	(progn
	  (pop-to-buffer buffer t)
	  (xygit-auto-show-commit-diff)
	  (message "書きかけのコミットメッセージがあります~:[ (オプションは、書き始めたときのままです)~;~]"
		   (equal options xygit-commit-options)))
      (progn
	(setq key (xygit-draft-key repo options status merging))
	;; 読めなくても、コミットはできるようにする
	(handler-case
	    (setq draft (xygit-read-draft repo key))
	  (error (c)
	    (setq problem (si:*condition-string c))))
	(pop-to-buffer (create-new-buffer (format nil "*xygit-message: ~A*" (xygit-repo-name repo)))
		       t)
	(xygit-commit-mode)
	(setq xygit-repo repo
	      xygit-commit-options options
	      xygit-commit-configuration conf
	      xygit-commit-key key
	      xygit-commit-saved (and draft t))
	(set-buffer-fileio-encoding *encoding-utf8n*)
	(insert (or draft message-text) "\n" *xygit-scissors* "\n"
		"# C-c C-c でコミット、C-c C-k で中止、C-x C-s で書きかけを保存、C-c C-d で差分を表示\n#\n"
		(format nil "# ブランチ: ~A~%~{# オプション: ~A~%~}#~%"
			(or (xygit-status-head status) "(なし)") options))
	(dolist (e (let ((staged (xygit-entries status :staged)))
		     (if (member "--all" options :test #'string=)
			 (append (remove-if #'(lambda (e)
						(find (xygit-entry-path e) (xygit-entries status :unstaged)
						      :key #'xygit-entry-path :test #'string=))
					    staged)
				 (xygit-entries status :unstaged))
		       staged)))
	  (insert (format nil "#   ~A  ~A~%"
			  (or (cdr (assoc (xygit-entry-code e) *xygit-code-names* :test #'string=)) "")
			  (xygit-display-path (xygit-entry-path e)))))
	(goto-char (point-min))
	(save-excursion
	  (when (scan-buffer *xygit-scissors*)
	    (set-text-attribute (point) (point-max) 'xygit :foreground 15)))
	(set-buffer-modified-p nil)
	(xygit-auto-show-commit-diff)
	(message "~A" (cond (draft "保存した書きかけを戻しました")
			    (problem (format nil "保存した書きかけを読めませんでした: ~A"
					     (xygit-first-line problem)))
			    (t "C-c C-c でコミット、C-c C-k で中止")))))))

;;; コミットする差分

(defun xygit-commit-diff-arguments (repo options)
  "OPTIONS を付けた git commit でコミットされる差分を出す、git diff の引数を返す。"
  (let* ((parent (if (member "--amend" options :test #'string=) "HEAD^" "HEAD"))
	 (base (if (eql 0 (xygit-run repo (list "rev-parse" "-q" "--verify" parent)))
		   parent
		 ;; 最初のコミットには親がないので、空のツリーと比べる
		 (or (xygit-output-line repo '("hash-object" "-t" "tree" "--stdin"))
		     (error "コミットする差分を調べられません")))))
    (cond ((member "--only" options :test #'string=)
	   (list base "HEAD"))
	  ((member "--all" options :test #'string=)
	   (list base))
	  (t
	   (list "--cached" base)))))

(defun xygit-diff-summary (repo args)
  "差分の、変更した行の数と、ファイルごとの行の数を書いた文字列を多値で返す。"
  (let* ((total 0)
	 (out (or (xygit-output repo (append '("diff" "--numstat") (xygit-view-diff-options)
					     args '("--")))
		  (error "コミットする差分を調べられません")))
	 (files (mapcar #'(lambda (line)
			    (if (string-match "^\\([0-9]+\\)\t\\([0-9]+\\)\t\\(.*\\)$" line)
				(let ((added (match-string 1))
				      (removed (match-string 2))
				      (path (match-string 3)))
				  (incf total (+ (parse-integer added) (parse-integer removed)))
				  (format nil "~A  +~A -~A" (xygit-display-path path) added removed))
			      ;; バイナリは、行の数の代わりに - が出る
			      (substitute-string line "^-\t-\t" "")))
			(xygit-lines out))))
    (values total (format nil "~{~A~%~}" files))))

(defun xygit-load-commit-diff (repo options limit)
  "コミットする差分を読み込む。変更が LIMIT 行より多ければ、ファイルの一覧だけにする。"
  (let ((args (xygit-commit-diff-arguments repo options))
	(title (cond ((member "--only" options :test #'string=)
		      "直前のコミットの差分 (メッセージだけを直します)")
		     ((member "--amend" options :test #'string=)
		      "コミットする差分 (直前のコミットを含む)")
		     (t "コミットする差分"))))
    (multiple-value-bind (lines summary)
	(and limit (xygit-diff-summary repo args))
      (if (and lines (> lines limit))
	  (list :title title
		:text (format nil "変更が ~D 行あるので、ファイルの一覧だけを表示します。~%メッセージの画面で C-c C-d を押すと、すべて表示します。~%~%~A"
			      lines summary))
	(xygit-load-diff repo title args)))))

(defun xygit-show-commit-diff (limit)
  "カレントバッファのメッセージでコミットする差分を、別のウィンドウに表示する。"
  (let ((origin (selected-buffer))
	(repo xygit-repo)
	(options xygit-commit-options)
	(diff nil))
    (save-excursion
      (setq diff (xygit-show repo :commit-diff "xygit-commit-diff"
			     #'(lambda () (xygit-load-commit-diff repo options limit))))
      (setq xygit-origin-buffer origin))
    (pop-to-buffer diff t)
    (goto-char (point-min))
    (pop-to-buffer origin t)))

(defun xygit-auto-show-commit-diff ()
  "設定してあれば、コミットする差分を表示する。表示できなくても、コミットはできるようにする。"
  (when *xygit-commit-diff*
    (handler-case
	(xygit-show-commit-diff *xygit-commit-diff-limit*)
      (error (c)
	(xygit-log-command '("diff") 1 (si:*condition-string c))))))

(defun xygit-commit-show-diff ()
  "コミットする差分を、別のウィンドウに表示する。多くても、すべて表示する。"
  (interactive)
  (unless (and xygit-repo (eq buffer-mode 'xygit-commit-mode))
    (plain-error "コミットメッセージの画面ではありません"))
  (xygit-show-commit-diff nil))

(defun xygit-quit-commit-diff ()
  "コミットする差分を閉じて、メッセージの画面に移る。"
  (let ((diff (selected-buffer))
	(origin xygit-origin-buffer)
	(status (xygit-status-buffer xygit-repo)))
    (when status
      (set-buffer status))
    (delete-buffer diff)
    (when (and origin (not (deleted-buffer-p origin)))
      (pop-to-buffer origin t))))

(defun xygit-close-commit-buffers (repo buffer conf)
  "メッセージの画面 BUFFER と差分の画面を消す。そのどちらかにいれば、ウィンドウを CONF に戻す。"
  (let ((buffers (list buffer (xygit-view-buffer repo :commit-diff))))
    (when (member (selected-buffer) buffers)
      (ignore-errors (set-window-configuration conf)))
    (dolist (b buffers)
      (when (and b (not (deleted-buffer-p b)))
	(delete-buffer b)))))

(defun xygit-commit-message-text ()
  (save-excursion
    (goto-char (point-min))
    (let ((text (buffer-substring (point-min)
				  (if (scan-buffer *xygit-scissors*) (point) (point-max)))))
      (setq text (string-trim " \t\n" (substitute-string text "[ \t]+$" "")))
      (and (string/= text "")
	   (concat text "\n")))))

(defun xygit-commit-finish ()
  "書いたメッセージでコミットする。失敗したら、メッセージは残る。"
  (interactive)
  (unless (and xygit-repo (eq buffer-mode 'xygit-commit-mode))
    (plain-error "コミットメッセージの画面ではありません"))
  (let ((repo xygit-repo)
	(buffer (selected-buffer))
	(conf xygit-commit-configuration)
	(key xygit-commit-key)
	(saved xygit-commit-saved)
	(text (or (xygit-commit-message-text)
		  (plain-error "コミットメッセージが空です"))))
    (xygit-start repo
		 (append '("commit") xygit-commit-options
			 '("--cleanup=whitespace" "-F" "-"))
		 #'(lambda (ok output)
		     (if ok
			 (progn
			   (unless (deleted-buffer-p buffer)
			     ;; git が動いている間に保存したかもしれない
			     (setq saved (save-excursion
					   (set-buffer buffer)
					   xygit-commit-saved)))
			   (xygit-close-commit-buffers repo buffer conf)
			   (when saved
			     (handler-case
				 (progn
				   (xygit-delete-draft repo key)
				   (setq saved nil))
			       (error () nil)))
			   (xygit-after-change repo)
			   (message "コミットしました: ~A~:[~; (保存した書きかけは消せませんでした)~]"
				    (xygit-first-line output) saved))
		       (progn
			 (xygit-after-change repo)
			 (message "コミットできませんでした: ~A ($ で確認)"
				  (xygit-error-summary output))
			 (ding))))
		 text)))

(defun xygit-commit-cancel ()
  "コミットをやめる。保存した書きかけは残る。"
  (interactive)
  (when (or (not (buffer-modified-p (selected-buffer)))
	    (yes-or-no-p (if xygit-commit-saved
			     "最後に保存したあとの変更を捨てて、コミットをやめますか?"
			   "書いたメッセージを捨てて、コミットをやめますか?")))
    (let ((conf xygit-commit-configuration)
	  (saved xygit-commit-saved)
	  (buffer (selected-buffer)))
      (set-buffer-modified-p nil)
      (xygit-close-commit-buffers xygit-repo buffer conf)
      (message "コミットをやめました~:[~; (保存した書きかけは、次に戻ります)~]" saved))))

;;; 過去のコミットに混ぜる
;;;
;;; ステージした変更を "fixup! ハッシュ" のコミットにして、git rebase --autosquash で混ぜる。
;;; 件名ではなくハッシュで指すので、同じ件名のコミットがほかにあっても間違えない。途中で競合
;;; しなければ、ファイルの内容は変わらない。

(defun xygit-check-mix-options ()
  "過去のコミットに混ぜるときに使えないオプションがあれば、エラーにする。"
  (let ((others (set-difference *xygit-options* '("--all" "--no-verify") :test #'string=)))
    (when others
      (plain-error "過去のコミットに混ぜるときは使えません: ~{~A~^ ~}" others))))

(defun xygit-commit-fixup (repo commit)
  "ステージした変更を COMMIT に混ぜ、それより新しいコミットを作り直す。"
  (unless commit
    (plain-error "混ぜる先のコミットの行で実行してください"))
  (xygit-check-mix-options)
  (let* ((hash (or (xygit-output-line repo (list "rev-parse" "-q" "--verify" (concat commit "^{commit}")))
		   (plain-error "コミットが見つかりません: ~A" commit)))
	 (parent (xygit-output-line repo (list "rev-parse" "-q" "--verify" (concat hash "^1"))))
	 (range (if parent (concat parent "..HEAD") "HEAD")))
    (when (xygit-operation repo)
      (plain-error "マージやリベースの途中です。終わらせるか、中止してから実行してください"))
    (unless (eql 0 (xygit-run repo (list "merge-base" "--is-ancestor" hash "HEAD")))
      (plain-error "~A は、いまのブランチにありません (画面が古ければ g で更新)" commit))
    ;; リベースすると、マージコミットがなくなって履歴が 1 列になってしまう
    (when (string/= (or (xygit-output-line repo (list "rev-list" "--merges" "-n1" range)) "") "")
      (plain-error "~A から先にマージコミットがあるので、混ぜられません" commit))
    (let ((options (xygit-commit-all-options
		    (getf (xygit-load-status repo) :status)))
	  (verify (and (xygit-option-p "--no-verify") '("--no-verify"))))
      (xygit-check-pushed repo hash)
      (let ((newer (1- (parse-integer (xygit-output-line repo (list "rev-list" "--count" range)))))
	    (pending (xygit-pending-fixups repo range)))
	(unless (yes-or-no-p "~:[ステージした~;追跡しているファイルの~]変更を、次のコミットに混ぜますか?~%~%  ~A~@[~%~%これより新しい ~D 個のコミットも、作り直します。~]~@[~%~%次のコミットも、対応するコミットに混ざります。~{~%  ~A~}~]"
			     options
			     (xygit-output-line repo (list "log" "-1" "--format=%h %s" hash "--"))
			     (and (plusp newer) newer)
			     (and (plusp newer) (xygit-abbreviated-paths pending)))
	  (quit))
	(xygit-save-repo-buffers repo)
	(if (zerop newer)
	    (xygit-start-and-refresh repo `("commit" ,@options ,@verify "--amend" "--no-edit"))
	  (xygit-start repo `("commit" ,@options ,@verify "-m" ,(concat "fixup! " hash))
		       #'(lambda (ok text)
			   (if ok
			       (xygit-start-squash repo parent commit)
			     (progn
			       (xygit-after-change repo)
			       (message "混ぜる変更をコミットできませんでした: ~A ($ で確認)"
					(xygit-error-summary text))
			       (ding))))))))))

(defun xygit-commit-all-options (status)
  "ステージした変更があれば nil を返す。なければ、すべてコミットするかを確認して、git commit
に渡すオプションを返す。"
  (cond ((xygit-entries status :unmerged)
	 (plain-error "競合しているファイルがあります。解決してステージしてください"))
	((and (xygit-option-p "--all") (xygit-entries status :unstaged))
	 '("--all"))
	((xygit-entries status :staged)
	 nil)
	((and (xygit-entries status :unstaged)
	      (yes-or-no-p "ステージした変更がありません。~%追跡しているファイルの変更を、すべてコミットしますか?"))
	 '("--all"))
	(t
	 (plain-error "コミットする変更がありません"))))

(defun xygit-pending-fixups (repo range)
  "RANGE にある、まだ混ぜていない fixup! などのコミットのリスト。--autosquash で一緒に混ざる。"
  (let ((out (xygit-output repo (list "log" "--format=%h %s" range "--"))))
    (and out
	 (remove-if-not #'(lambda (l) (string-match "^[^ ]+ \\(fixup\\|squash\\|amend\\)! " l))
			(xygit-lines out)))))

(defun xygit-start-squash (repo parent commit)
  "最後の fixup! のコミットを COMMIT に混ぜる。PARENT は COMMIT の親で、なければ nil。"
  (handler-case
      (let ((before (xygit-output-line repo '("rev-parse" "--short" "HEAD"))))
	(xygit-start repo (append '("rebase" "-i" "--autosquash" "--autostash")
				  (list (or parent "--root")))
		     #'(lambda (ok text)
			 (xygit-after-change repo)
			 (if ok
			     (message "~A に混ぜました (混ぜる前に戻すには git reset --keep ~A)" commit before)
			   (progn
			     (message (cond ((string/= (or (xygit-output repo '("ls-files" "-u")) "") "")
					     "混ぜる途中で競合しました。解決してステージし、r r で続けてください (r a で中止)")
					    ((xygit-operation repo)
					     "混ぜる途中で止まりました。$ で確認し、r r で続けるか、r a で中止してください")
					    (t
					     "混ぜられませんでした。変更は、最後のコミット (fixup!) に入っています ($ で確認)")))
			     (ding))))))
    ;; タイマーから呼ばれるので、エラーは自分で知らせる
    (error (c)
      (xygit-after-change repo)
      (message "混ぜられませんでした。変更は、最後のコミット (fixup!) に入っています: ~A" c)
      (ding))))

;;; ログと差分

(defun xygit-show-log (repo title args &optional paths)
  (let ((count *xygit-log-count*))
    (when *xygit-options*
      (setq title (format nil "~A (~{~A~^ ~})" title *xygit-options*)
	    args (append *xygit-options* args)))
    (xygit-show repo :log "xygit-log"
		#'(lambda () (xygit-load-log repo title args count paths)))
    (setq xygit-log-extend
	  #'(lambda ()
	      (setq count (* count 2))
	      (xygit-refresh)))))

(defun xygit-log-more ()
  "ログに表示するコミットを増やす。"
  (interactive)
  (unless (and (eq xygit-view :log) xygit-log-extend)
    (plain-error "ログの画面で実行してください"))
  (funcall xygit-log-extend))

(defun xygit-log-menu ()
  (interactive)
  (let ((repo xygit-repo))
    (xygit-menu "ログ"
		(list (list #\l "いまのブランチ" #'(lambda () (xygit-show-log repo "ログ: HEAD" '("HEAD"))))
		      (list #\a "すべてのブランチ" #'(lambda () (xygit-show-log repo "ログ: すべて" '("--all"))))
		      (list #\o "ほかのブランチ"
			    #'(lambda ()
				(let ((ref (xygit-read-ref "Log: " repo '("refs/heads" "refs/remotes" "refs/tags"))))
				  (xygit-show-log repo (concat "ログ: " ref) (list ref)))))
		      (list #\r "HEAD の移動の記録 (reflog)"
			    #'(lambda () (xygit-show-log repo "ログ: reflog" '("--no-graph" "-g" "HEAD")))))
		'((#\- #\A "作者で絞り込む" "--author=")
		  (#\- #\F "メッセージで絞り込む" "--grep=")))))

(defun xygit-log ()
  "カレントバッファのリポジトリのログを表示する。"
  (interactive)
  (xygit-show-log (or xygit-repo (xygit-find-repo)) "ログ: HEAD" '("HEAD")))

(defun xygit-buffer-path (repo)
  "カレントバッファのファイルの、REPO のルートからのパスを返す。"
  (when xygit-blob
    (return-from xygit-buffer-path (third xygit-blob)))
  (let ((name (or (buffer-persistent-file-name) (plain-error "ファイルのバッファではありません")))
	(root (xygit-repo-file-name repo "")))
    (unless (and (> (length name) (length root))
		 (string-equal root (subseq name 0 (length root))))
      (error "~A~%リポジトリのファイルではありません" name))
    (subseq name (length root))))

(defun xygit-log-buffer-file ()
  "カレントバッファのファイルの変更の履歴を表示する。"
  (interactive)
  (let* ((repo (xygit-find-repo))
	 (path (xygit-buffer-path repo)))
    (xygit-show-log repo (concat "ログ: " path) '("HEAD" "--follow") (list path))))

(defun xygit-diff-menu ()
  (interactive)
  (let ((repo xygit-repo))
    (flet ((show (title args &optional refs)
	     (let ((*xygit-ignore-space* (xygit-option-p "--ignore-all-space")))
	       (xygit-show repo :diff "xygit-diff"
			   #'(lambda () (xygit-load-diff repo title args refs))))))
      (xygit-menu "差分"
		  (list (list #\d "作業ツリーと HEAD" #'(lambda () (show "差分: 作業ツリーと HEAD" '("HEAD"))))
			(list #\u "ステージしていない変更" #'(lambda () (show "差分: ステージしていない変更" nil)))
			(list #\s "ステージした変更" #'(lambda () (show "差分: ステージした変更" '("--cached"))))
			(list #\r "2 つのブランチやコミット"
			      #'(lambda ()
				  (let* ((refs '("refs/heads" "refs/remotes" "refs/tags"))
					 (from (xygit-read-ref "From: " repo refs))
					 (to (xygit-read-ref "To: " repo refs "HEAD")))
				    (show (format nil "差分: ~A から ~A" from to) (list from to) (list from to))))))
		  '((#\- #\w "空白の違いを無視する" "--ignore-all-space"))))))

;;; ブランチ

(defun xygit-branch-menu ()
  (interactive)
  (let ((repo xygit-repo)
	(commit (xygit-commit-at-point)))
    (flet ((run (&rest args) (xygit-start-and-refresh repo args)))
      (xygit-menu "ブランチ"
		  (list
		   (list #\b "切り替える"
			 #'(lambda ()
			     (xygit-checkout repo (xygit-read-checkout repo commit))))
		   (list #\l "手元のブランチに切り替える (リモートのものは作る)"
			 #'(lambda ()
			     (xygit-checkout repo (xygit-read-local-branch repo commit))))
		   (list #\c "作って切り替える"
			 #'(lambda ()
			     (multiple-value-bind (name start)
				 (xygit-read-new-branch repo "Create and checkout branch from: " commit)
			       (run "checkout" "-b" name start))))
		   (list #\n "作る (切り替えない)"
			 #'(lambda ()
			     (multiple-value-bind (name start)
				 (xygit-read-new-branch repo "Create branch from: " commit)
			       (run "branch" name start))))
		   (list #\s "まだ送っていないコミットを、新しいブランチに移す"
			 #'(lambda () (xygit-spin-off repo)))
		   (list #\m "名前を変える"
			 #'(lambda ()
			     (multiple-value-bind (old new)
				 (xygit-read-rename repo)
			       (run "branch" "-m" old new))))
		   (list #\u "追跡先 (送り先と取り込み元) を決める"
			 #'(lambda () (xygit-set-upstream repo)))
		   (list #\k "削除する"
			 #'(lambda () (xygit-delete-branch repo))))))))

(defun xygit-read-start (repo commit)
  (xygit-read-ref "Start point: " repo '("refs/heads" "refs/remotes" "refs/tags") (or commit "HEAD")))

;;; 作るときは、Magit の既定と同じく、起点、名前の順に聞く。

(defun xygit-head-branch (repo)
  "いまのブランチを返す。ブランチから切り離されていれば nil。"
  (xygit-output-line repo '("symbolic-ref" "--short" "-q" "HEAD")))

(defun xygit-local-branches (repo)
  ;; :short は、同じ名前のタグがあると heads/ が付く
  (let ((out (xygit-output repo '("for-each-ref" "--format=%(refname:lstrip=2)" "refs/heads"))))
    (and out (xygit-lines out))))

(defun xygit-ref-remote (repo ref &optional (remotes (xygit-remotes repo)))
  "REF が リモート/ブランチ の形なら、そのリモートを返す。"
  (find-if #'(lambda (r)
	       (and (> (length ref) (1+ (length r)))
		    (string= (concat r "/") (subseq ref 0 (1+ (length r))))))
	   remotes))

(defun xygit-remote-branch-name (repo ref)
  "REF がリモートのブランチなら、リモートの名前を除いた部分を返す。"
  (let ((remote (and (member ref (xygit-refs repo "refs/remotes") :test #'string=)
		     (xygit-ref-remote repo ref))))
    (and remote
	 (subseq ref (1+ (length remote))))))

(defun xygit-check-new-branch (repo name locals)
  "NAME を新しいブランチの名前に使えなければエラーにする。"
  (xygit-check-ref name)
  (when (member name locals :test #'string=)
    (plain-error "ブランチ ~A は、すでにあります" name))
  (unless (eql 0 (xygit-run repo (list "check-ref-format" (concat "refs/heads/" name))))
    (plain-error "ブランチの名前に使えません: ~A" name))
  name)

(defun xygit-read-new-branch (repo prompt commit)
  "起点と新しいブランチの名前を聞き、(名前 起点) を多値で返す。COMMIT はカーソルのところの
コミットで、あれば起点の初期値にする。"
  (let ((start (xygit-read-ref prompt repo '("refs/heads" "refs/remotes" "refs/tags")
			       (or commit (xygit-head-branch repo) "HEAD")))
	(locals (xygit-local-branches repo)))
    (unless (eql 0 (xygit-run repo (list "rev-parse" "-q" "--verify" (concat start "^{commit}"))))
      (plain-error "起点が見つかりません: ~A" start))
    (let ((name (xygit-remote-branch-name repo start)))
      (values (xygit-check-new-branch
	       repo
	       (read-string "Name for new branch: "
			    :default (if (member name locals :test #'equal) "" (or name "")))
	       locals)
	      start))))

(defun xygit-other-branches (repo current)
  "手元のブランチと、同じ名前のものが手元にないリモートのブランチのリスト。いまのブランチ
CURRENT は除く。"
  (let ((locals (xygit-local-branches repo))
	(remotes (xygit-remotes repo)))
    (append (remove current locals :test #'equal)
	    (remove-if #'(lambda (ref)
			   (let ((remote (xygit-ref-remote repo ref remotes)))
			     (and remote
				  (member (subseq ref (1+ (length remote))) locals :test #'string=))))
		       (xygit-refs repo "refs/remotes")))))

(defun xygit-branch-at-commit (repo commit branches)
  "BRANCHES のうち、COMMIT を指しているものを返す。手元のものを先に選ぶ。なければ nil。"
  (and commit
       (find-if #'(lambda (ref) (member ref branches :test #'string=))
		(xygit-refs repo (concat "--points-at=" commit) "refs/heads" "refs/remotes"))))

(defun xygit-previous-branch (repo current)
  "CURRENT の前にいた、いまもあるブランチを返す。なければ nil。"
  ;; @{-1} は、そのブランチを消していると使えないので、履歴から探す
  (let ((out (xygit-output repo '("log" "-g" "-n50" "--grep-reflog=^checkout:" "--format=%gs" "HEAD" "--")))
	(locals (remove current (xygit-local-branches repo) :test #'equal)))
    (and out
	 (some #'(lambda (line)
		   (and (string-match "^checkout: moving from \\([^ ]+\\) to " line)
			(car (member (match-string 1) locals :test #'string=))))
	       (xygit-lines out)))))

(defun xygit-read-checkout (repo commit)
  "切り替える先を聞く。初期値は、カーソルのところのコミット COMMIT に付いているブランチか、
直前にいたブランチ。ブランチのないコミットは、確かめずに RET を押すとブランチから切り離される
ので、初期値にしない。"
  (let ((current (xygit-head-branch repo)))
    (xygit-check-ref
     (completing-read "Checkout: "
		      (remove current (xygit-refs repo "refs/heads" "refs/remotes") :test #'equal)
		      :default (or (xygit-branch-at-commit repo commit
							   (xygit-other-branches repo current))
				   (xygit-previous-branch repo current)
				   "")))))

(defun xygit-spin-off (repo)
  "いまのブランチの、追跡先にまだないコミットを、新しいブランチに移して切り替える。もとの
ブランチは、追跡先と分かれたところに戻す。移すコミットがなければ、作って切り替えるだけ。"
  (let* ((old (xygit-current-branch repo))
	 (head (or (xygit-output-line repo '("rev-parse" "-q" "--verify" "HEAD"))
		   (plain-error "まだコミットがありません")))
	 (upstream (xygit-output-line repo '("rev-parse" "-q" "--verify" "@{upstream}")))
	 (base (and upstream
		    (or (xygit-output-line repo (list "merge-base" head upstream))
			(plain-error "~A と追跡先に、共通のコミットがありません" old))))
	 (moved (and base
		     (xygit-lines (or (xygit-output repo (list "log" "--format=%h %s" (concat base ".." head) "--"))
				      (error "コミットを調べられません"))))))
    (when (xygit-operation repo)
      (plain-error "マージやリベースの途中です。終わらせるか、中止してから実行してください"))
    (let ((new (xygit-check-new-branch repo (read-string "Spin off branch: ")
				       (xygit-local-branches repo))))
      (when (and moved
		 (not (yes-or-no-p "次の ~D 個のコミットを ~A に移し、~A を ~A に戻しますか?~%(コミットしていない変更は、そのまま残ります)~%~{~%  ~A~}"
				   (length moved) new old (subseq base 0 10)
				   (xygit-abbreviated-paths moved))))
	(quit))
      ;; 新しいブランチは同じコミットを指すので、ファイルは変わらない。もとのブランチは、
      ;; 切り替えたあとに動かす。途中で失敗しても、コミットはどちらかのブランチに残る
      (unwind-protect
	  (progn
	    (xygit-do repo (list "checkout" "-q" "--no-track" "-b" new))
	    (when moved
	      (xygit-do repo (list "branch" "-f" old base))))
	(xygit-after-change repo))
      (message "~A"
	       (cond (moved
		      (format nil "~D 個のコミットを ~A に移しました (~A を元に戻すには git branch -f ~A ~A)"
			      (length moved) new old old (subseq head 0 10)))
		     (upstream
		      (format nil "~A を作りました。移すコミットは、ありませんでした" new))
		     (t
		      (format nil "~A を作りました。~A には追跡先がないので、戻していません" new old)))))))

(defun xygit-read-local-branch (repo commit)
  "手元のブランチか、手元にないリモートのブランチから、切り替える先を聞く。初期値は、カーソルの
ところのコミット COMMIT に付いているブランチ。"
  (let ((branches (or (xygit-other-branches repo (xygit-head-branch repo))
		      (plain-error "切り替えられるブランチが、ほかにありません"))))
    (xygit-check-ref
     (completing-read "Checkout branch: " branches :must-match t
		      :default (or (xygit-branch-at-commit repo commit branches) "")))))

(defun xygit-read-rename (repo)
  "名前を変えるブランチと新しい名前を聞き、多値で返す。"
  (let* ((current (xygit-head-branch repo))
	 (locals (xygit-local-branches repo))
	 ;; 最初のコミットの前は、いまのブランチが一覧に出ない
	 (all (if (and current (not (member current locals :test #'string=)))
		  (cons current locals)
		locals)))
    (unless all
      (plain-error "ブランチがありません"))
    (let ((old (xygit-check-ref (completing-read "Rename branch: " all
						 :must-match t :default (or current "")))))
      (values old
	      (xygit-check-new-branch
	       repo (read-string (format nil "Rename ~A to: " old) :default old) all)))))

(defun xygit-checkout (repo ref)
  (let ((locals (xygit-refs repo "refs/heads"))
	(remote (xygit-ref-remote repo ref)))
    (xygit-save-repo-buffers repo)
    (cond ((member ref locals :test #'string=)
	   (xygit-start-and-refresh repo (list "checkout" ref "--")))
	  ((null remote)
	   (xygit-start-and-refresh repo (list "checkout" ref "--")))
	  (t
	   ;; リモートのブランチなら、それを追跡するブランチを作る
	   (let ((name (subseq ref (1+ (length remote)))))
	     (if (member name locals :test #'string=)
		 (xygit-start-and-refresh repo (list "checkout" name "--"))
	       (xygit-start-and-refresh repo (list "checkout" "-b" name "--track" ref))))))))

(defun xygit-delete-branch (repo)
  (let ((name (xygit-read-ref "Delete branch: " repo '("refs/heads"))))
    (when (equal name (xygit-output-line repo '("symbolic-ref" "--short" "-q" "HEAD")))
      (plain-error "いまのブランチは削除できません"))
    (unless (yes-or-no-p "ブランチ ~A を削除しますか?" name)
      (quit))
    (multiple-value-bind (code out err)
	(xygit-run repo (list "branch" "-d" name))
      (xygit-log-command (list "branch" "-d" name) code (concat (xygit-decode out) err))
      (unless (eql code 0)
	(let ((hash (xygit-output-line repo (list "rev-parse" "--short" (concat "refs/heads/" name)))))
	  (unless (and hash
		       (yes-or-no-p "~A には、まだマージしていないコミットがあります。~%それでも削除しますか?~%~%(戻すには git branch ~A ~A)"
				    name name hash))
	    (quit))
	  (xygit-do repo (list "branch" "-D" name)))))
    (xygit-after-change repo)
    (message "ブランチ ~A を削除しました" name)))

;;; 送受信

(defun xygit-set-upstream (repo)
  "いまのブランチの追跡先を聞いて決める。空にすると、なくす。"
  (let* ((branch (xygit-current-branch repo))
	 (refs (or (xygit-refs repo "refs/remotes")
		   (plain-error "リモートのブランチがありません。先にフェッチするか、P p で送ってください")))
	 (current (xygit-output-line repo '("rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{upstream}")))
	 (ref (completing-read (format nil "~A の追跡先 (空ならなくす): " branch) refs
			       :default (or current
					    (find (concat "origin/" branch) refs :test #'string=)
					    ""))))
    (cond ((string/= ref "")
	   (unless (member ref refs :test #'string=)
	     (plain-error "リモートのブランチではありません: ~A" ref))
	   (xygit-do repo (list "branch" (concat "--set-upstream-to=" ref) branch)))
	  (current
	   (xygit-do repo (list "branch" "--unset-upstream" branch)))
	  (t
	   (plain-error "追跡先は、もともとありません")))
    (xygit-after-change repo)
    (message (if (string= ref "")
		 "~A の追跡先をなくしました"
	       "~A の追跡先を ~A にしました")
	     branch ref)))

(defun xygit-upstream (repo)
  "いまのブランチの追跡先を (リモート ブランチ) で返す。なければ nil。"
  (let* ((branch (xygit-current-branch repo))
	 (remote (xygit-output-line repo (list "config" "--get" (format nil "branch.~A.remote" branch))))
	 (merge (xygit-output-line repo (list "config" "--get" (format nil "branch.~A.merge" branch)))))
    (and remote merge
	 (string-match "^refs/heads/\\(.*\\)$" merge)
	 (list remote (match-string 1)))))

(defun xygit-start-push (repo args)
  (xygit-start-and-refresh repo (cons "push" (append *xygit-options* args)) nil nil
			   (and (xygit-option-p "--dry-run")
				#'(lambda () "試しただけで、送っていません。結果は $ で確認できます"))))

(defun xygit-push-branch (repo branch remote target &optional force options)
  "確認してから、BRANCH を REMOTE の TARGET に送る。"
  (unless (yes-or-no-p "~A を ~A/~A に送りますか?~@[~%(~A では、まだ見たことのないブランチです。なければ作ります)~]~@[~%~%注意: 名前の違うブランチに送ります。~A の内容が変わります。~]~@[~*~%~%強制なので、送り先にだけあるコミットは消えます。~]~A"
		       branch remote target
		       (and (not (member (concat remote "/" target) (xygit-refs repo "refs/remotes")
					 :test #'string=))
			    remote)
		       (and (string/= branch target) (concat remote "/" target))
		       force (xygit-options-text *xygit-options*))
    (quit))
  (xygit-start-push
   repo (append (and force '("--force-with-lease")) options
		(list remote (format nil "refs/heads/~A:refs/heads/~A" branch target)))))

(defun xygit-push-remote (repo branch)
  "git の設定で決めた、BRANCH を送るリモートを返す。なければ nil。"
  (some #'(lambda (name)
	    (let ((remote (xygit-output-line repo (list "config" "--get" name))))
	      ;; . は手元のリポジトリ
	      (and remote
		   (not (member remote '("" ".") :test #'string=))
		   (if (string-match "^-" remote)
		       (plain-error "~A の値が正しくありません: ~A" name remote)
		     remote))))
	(list (format nil "branch.~A.pushRemote" branch) "remote.pushDefault")))

(defun xygit-push (repo &optional force)
  "いまのブランチを送る。送るリモートを git に設定してあれば、その同じ名前のブランチに、
なければ追跡先に送る。"
  (let* ((branch (xygit-current-branch repo))
	 (upstream (xygit-upstream repo))
	 (remote (xygit-push-remote repo branch))
	 (to (cond (remote (list remote branch))
		   ;; 手元のブランチを追跡しているとき (.) は、そこに送ると、そのブランチを
		   ;; 書き換えてしまう
		   ((and upstream (string/= (first upstream) "."))
		    upstream))))
    (xygit-push-branch repo branch
		       (if to (first to) (xygit-read-remote "Push to: " repo))
		       (if to (second to) branch)
		       force
		       (unless upstream '("--set-upstream")))))

(defun xygit-push-elsewhere (repo branch)
  "BRANCH を、選んだリモートのブランチに送る。追跡先は変えない。"
  (let* ((remote (xygit-read-remote "Push to: " repo))
	 (names (mapcan #'(lambda (ref)
			    (and (equal (xygit-ref-remote repo ref (list remote)) remote)
				 (list (subseq ref (1+ (length remote))))))
			(xygit-refs repo "refs/remotes")))
	 (target (xygit-check-ref (completing-read (format nil "~A のブランチ: " remote) names
						   :default branch))))
    (unless (eql 0 (xygit-run repo (list "check-ref-format" (concat "refs/heads/" target))))
      (plain-error "ブランチの名前に使えません: ~A" target))
    (xygit-push-branch repo branch remote target)))

(defun xygit-push-menu ()
  (interactive)
  (let ((repo xygit-repo))
    (xygit-menu "プッシュ"
		(list (list #\p "いまのブランチを送る" #'(lambda () (xygit-push repo)))
		      (list #\f "強制的に送る (--force-with-lease)" #'(lambda () (xygit-push repo t)))
		      (list #\e "いまのブランチを、送り先を選んで送る"
			    #'(lambda () (xygit-push-elsewhere repo (xygit-current-branch repo))))
		      (list #\o "ほかのブランチを、送り先を選んで送る"
			    #'(lambda ()
				(xygit-push-elsewhere
				 repo (xygit-check-ref
				       (completing-read "Push branch: " (xygit-local-branches repo) :must-match t
							:default (or (xygit-head-branch repo) ""))))))
		      (list #\t "タグを 1 つ送る"
			    #'(lambda ()
				(let ((remote (xygit-read-remote "Push to: " repo))
				      (tag (xygit-read-ref "Tag: " repo '("refs/tags"))))
				  (when (yes-or-no-p "タグ ~A を ~A に送りますか?~A" tag remote
						     (xygit-options-text *xygit-options*))
				    (xygit-start-push repo (list remote (concat "refs/tags/" tag))))))))
		'((#\- #\h "フックを動かさない" "--no-verify")
		  (#\- #\n "試すだけで、送らない" "--dry-run")
		  (#\- #\T "すべてのタグも送る" "--tags")))))

(defun xygit-pull-menu ()
  (interactive)
  (let ((repo xygit-repo))
    (flet ((pull (&rest options)
	     (unless (xygit-upstream repo)
	       (plain-error "取り込み元が決まっていません。先に P p で送るか、b u で決めてください"))
	     (xygit-save-repo-buffers repo)
	     (xygit-start-and-refresh repo (cons "pull" options)))
	   (pull-from (option)
	     (let* ((ref (xygit-read-ref "Pull from: " repo '("refs/remotes")))
		    (remote (or (xygit-ref-remote repo ref)
				(plain-error "リモート/ブランチ の形で入力してください: ~A" ref))))
	       (xygit-save-repo-buffers repo)
	       (xygit-start-and-refresh
		repo (list "pull" option remote
			   (concat "refs/heads/" (subseq ref (1+ (length remote)))))))))
      (xygit-menu "プル"
		  (list (list #\p "取り込む (早送りできるときだけ)" #'(lambda () (pull "--ff-only")))
			(list #\m "取り込んでマージする" #'(lambda () (pull "--no-rebase")))
			(list #\r "取り込んでリベースする" #'(lambda () (pull "--rebase")))
			(list #\e "取り込み元を選んで、マージする" #'(lambda () (pull-from "--no-rebase")))
			(list #\E "取り込み元を選んで、リベースする" #'(lambda () (pull-from "--rebase"))))))))

(defun xygit-fetch-menu ()
  (interactive)
  (let ((repo xygit-repo))
    (xygit-menu "フェッチ"
		(list (list #\f "1 つのリモートから"
			    #'(lambda () (xygit-start-and-refresh repo (list "fetch" (xygit-read-remote "Fetch from: " repo)))))
		      (list #\a "すべてのリモートから" #'(lambda () (xygit-start-and-refresh repo '("fetch" "--all"))))
		      (list #\p "すべて。消えたブランチも反映 (--prune)"
			    #'(lambda () (xygit-start-and-refresh repo '("fetch" "--all" "--prune"))))))))

;;; マージ・リベースなど

(defun xygit-merge-menu ()
  (interactive)
  (let ((repo xygit-repo))
    (flet ((merge (&rest options)
	     (let ((ref (xygit-read-ref "Merge: " repo '("refs/heads" "refs/remotes" "refs/tags"))))
	       (xygit-save-repo-buffers repo)
	       (xygit-start-and-refresh repo (append '("merge" "--no-edit") options (list ref))))))
      (xygit-menu "マージ"
		  (list (list #\m "マージする" #'(lambda () (merge)))
			(list #\n "マージコミットを必ず作る (--no-ff)" #'(lambda () (merge "--no-ff")))
			(list #\a "途中のマージを中止する"
			      #'(lambda ()
				  (when (yes-or-no-p "マージを中止して、始める前に戻しますか?")
				    (xygit-start-and-refresh repo '("merge" "--abort"))))))))))

(defun xygit-stash-hash (repo)
  (xygit-output-line repo '("rev-parse" "-q" "--verify" "refs/stash")))

(defun xygit-rebase-menu ()
  (interactive)
  (let ((repo xygit-repo)
	(commit (xygit-commit-at-point)))
    (flet ((run (&rest args)
	     ;; --autostash でしまった変更を戻せなくても、git は成功を返し、スタッシュに残す
	     (let ((stash (xygit-stash-hash repo)))
	       (xygit-start-and-refresh
		repo (cons "rebase" args) nil nil
		#'(lambda ()
		    (unless (equal stash (xygit-stash-hash repo))
		      "しまった変更を戻すと競合するので、スタッシュに残しました (stash@{0})"))))))
      (xygit-menu "リベース"
		  (list (list #\e "ほかのブランチの上に移す"
			      #'(lambda ()
				  (let ((ref (xygit-read-ref "Rebase onto: " repo '("refs/heads" "refs/remotes"))))
				    (when (yes-or-no-p "~A を ~A の上に移しますか?~%(コミットは作り直されます)~A"
						       (xygit-current-branch repo) ref
						       (xygit-options-text *xygit-options*))
				      (xygit-save-repo-buffers repo)
				      (apply #'run (append *xygit-options* (list ref)))))))
			(list #\i (if commit
				     (format nil "~A から後のコミットを、直したり並べ替えたりする" commit)
				   "まだ送っていないコミットを、直したり並べ替えたりする")
			      #'(lambda () (xygit-rebase-interactive repo commit)))
			(list #\w (format nil "~A のメッセージだけを直す" (or commit "選んだコミット"))
			      #'(lambda () (xygit-reword-commit repo commit)))
			(list #\r "続ける (競合を解決してステージしたあと)"
			      #'(lambda ()
				  (xygit-call-with-rebase-editor #'(lambda () (run "--continue")))))
			(list #\s "いまのコミットを飛ばす"
			      #'(lambda ()
				  (when (yes-or-no-p "いまのコミットを飛ばしますか?~%(その変更は、なくなります)")
				    (xygit-call-with-rebase-editor #'(lambda () (run "--skip"))))))
			(list #\a "中止して、始める前に戻す"
			      #'(lambda ()
				  (when (yes-or-no-p "リベースを中止して、始める前に戻しますか?")
				    (run "--abort")))))
		  '((#\- #\A "コミットしていない変更を、しまってから戻す (e と i のとき)" "--autostash"))))))

(defun xygit-sequencer-menu (title command continue-key)
  (let ((repo xygit-repo)
	(commit (xygit-commit-at-point)))
    (flet ((run (&rest args)
	     (xygit-start-and-refresh repo (cons command args))))
      (xygit-menu title
		  (list (list continue-key (if commit
					       (format nil "~A を適用する (途中なら続ける)" commit)
					     "続ける")
			      #'(lambda ()
				  ;; リベースを止めている間に、新しく始めることもある
				  (cond ((string-match (concat "^" title) (or (xygit-operation repo) ""))
					 (run "--continue"))
					((null commit)
					 (plain-error "コミットの行で実行してください"))
					((yes-or-no-p "~A: ~A~%を適用しますか?" title commit)
					 (xygit-save-repo-buffers repo)
					 (if (string= command "revert")
					     (run "--no-edit" commit)
					   (run commit))))))
			(list #\a "途中のものを中止する"
			      #'(lambda ()
				  (when (yes-or-no-p "中止して、始める前に戻しますか?")
				    (run "--abort")))))))))

(defun xygit-cherry-pick-menu ()
  (interactive)
  (xygit-sequencer-menu "チェリーピック" "cherry-pick" #\A))

(defun xygit-revert-menu ()
  (interactive)
  (xygit-sequencer-menu "リバート" "revert" #\V))

(defun xygit-reset-menu ()
  (interactive)
  (let ((repo xygit-repo)
	(commit (xygit-commit-at-point)))
    (flet ((reset (mode explain)
	     (let ((ref (xygit-read-ref "Reset to: " repo '("refs/heads" "refs/remotes" "refs/tags")
					(or commit "HEAD"))))
	       (when (yes-or-no-p "いまのブランチを ~A に合わせますか?~%~A" ref explain)
		 (let ((backup (and (string= mode "--hard") (xygit-backup repo)))
		       (old (xygit-output-line repo '("rev-parse" "--short" "HEAD"))))
		   (xygit-do repo (list "reset" "-q" mode ref "--"))
		   (xygit-after-change repo)
		   (message "~A から ~A に合わせました~@[ (捨てた変更は git stash apply ~A)~]"
			    old ref (and backup (subseq backup 0 10))))))))
      (xygit-menu "リセット"
		  (list (list #\m "ステージも戻す (--mixed)。ファイルは変えない"
			      #'(lambda () (reset "--mixed" "ファイルの内容は変わりません。")))
			(list #\s "ブランチだけを動かす (--soft)"
			      #'(lambda () (reset "--soft" "ファイルの内容とステージは変わりません。")))
			(list #\h "ファイルも戻す (--hard)"
			      #'(lambda () (reset "--hard" "コミットしていない変更は、すべてなくなります。")))
			(list #\f "1 つのファイルを、選んだ版に戻す"
			      #'(lambda () (xygit-restore-file repo commit (xygit-path-at-point)))))))))

(defun xygit-path-at-point ()
  "カーソルのところのファイルか差分のパスを返す。なければ nil。"
  (let ((item (xygit-current-item)))
    (case (and item (xygit-item-type item))
      (:entry (xygit-entry-path (xygit-item-value item)))
      (:hunk (xygit-file-diff-path (xygit-item-diff item))))))

(defun xygit-restore-file (repo commit path)
  "ファイルを 1 つ選んで、作業ツリーとステージを、選んだ版の内容にする。COMMIT と PATH は、
あれば初期値にする。"
  (let* ((ref (xygit-read-ref "Restore from: " repo '("refs/heads" "refs/remotes" "refs/tags")
			      (or commit "HEAD")))
	 ;; ブランチの名前と同じファイルがあっても、取り違えないようにハッシュで渡す
	 (hash (or (xygit-output-line repo (list "rev-parse" "-q" "--verify" (concat ref "^{commit}")))
		   (plain-error "コミットが見つかりません: ~A" ref)))
	 (files (split-string (or (xygit-output repo (list "ls-tree" "-r" "-z" "--name-only" hash)) "")
			      (code-char 0)))
	 (file (completing-read "File: " files :must-match t
				:default (or (car (member path files :test #'equal)) ""))))
    (unless (member file files :test #'string=)
      (plain-error "~A には、ないファイルです: ~A" ref file))
    (xygit-check-file-names repo (list file))
    ;; git は、追跡していないファイルを黙って上書きし、控えにも入らない
    (when (string/= (or (xygit-output repo (list "--literal-pathspecs" "ls-files" "--others" "-z" "--" file))
			(error "ファイルを調べられません: ~A" file))
		    "")
      (plain-error "追跡していないファイルがあるので、上書きしません: ~A" file))
    (unless (yes-or-no-p "~A を ~A の内容に戻して、ステージしますか?~%いまの変更は、控えを作ってから捨てます。"
			 file ref)
      (quit))
    (xygit-save-repo-buffers repo)
    (let ((modified (find-if #'buffer-modified-p (xygit-path-buffers repo (list file)))))
      (when modified
	(plain-error "保存していない変更があります。保存するか、閉じてください: ~A" (buffer-name modified))))
    (let ((backup (xygit-backup repo)))
      (xygit-do repo (append (list "checkout" "-q" hash) *xygit-paths-options*)
		(xygit-paths-input (list file)))
      (xygit-after-change repo)
      (message "~A を ~A の内容に戻しました~@[ (前の変更は git stash apply ~A)~]"
	       file ref (and backup (subseq backup 0 10))))))

;;; 対話的なリベース
;;;
;;; 画面で決めた順番と操作を git-rebase-todo にする。メッセージも先にすべて決めておき、git が
;;; 聞くときに、エディタの代わりのスクリプトで渡す。todo に exec git commit --amend を書く方法は、
;;; 競合したコミットを飛ばすと 1 つ前のコミットを書き換えるので、使わない。
;;;
;;; todo とメッセージ (名前はコミットのハッシュ) は .git/xygit-rebase に書き、リベースが始まったら
;;; rebase-merge の中に移す。終わるか中止すると、git がフォルダごと消すので、あとのリベースに
;;; 混ざらない。

;; 引数は、.git/rebase-merge/git-rebase-todo と .git/COMMIT_EDITMSG。git は後ろに引数を付けて動かすので、
;; set -- で空にしておく。Windows ではプロセスを増やすと遅いので、なるべく sh だけで済ませる
(defvar *xygit-rebase-sequence-editor*
  (concat "f=$1; d=${1%/*}; set --; "
	  "while IFS= read -r l; do printf \"%s\\n\" \"$l\"; done < \"$d/../xygit-rebase/todo\" > \"$f\" || exit 1; "
	  "exec mv \"$d/../xygit-rebase\" \"$d/xygit\""))

;; done の最後の行が、いま作っているコミット。決めておいたメッセージがなく、そのまま使うコミット
;; (競合を解決したあと) なら、元のメッセージにする。ほかは、git と同じように # の行を除く
(defvar *xygit-rebase-editor*
  (concat "m=$1; r=${1%/*}/rebase-merge; set --; c=; h=; "
	  "while read -r a b x; do c=$a; h=$b; done 2>/dev/null < \"$r/done\"; "
	  "if [ -f \"$r/xygit/$h\" ]; then "
	  "while IFS= read -r l; do printf \"%s\\n\" \"$l\"; done < \"$r/xygit/$h\" > \"$m\"; exit; fi; "
	  "if [ \"$c\" = pick ]; then exec git log -1 --format=%B \"$h\" > \"$m\"; fi; "
	  "while IFS= read -r l; do case $l in \"#\"*) ;; *) printf \"%s\\n\" \"$l\";; esac; done < \"$m\" > \"$m.xygit\" || exit 1; "
	  "exec mv -f \"$m.xygit\" \"$m\""))

(defun xygit-call-with-rebase-editor (fn)
  "FN の中で始める git に、決めておいた todo とメッセージを使わせる。"
  (let ((*xygit-environment*
	 (append (list (cons "GIT_EDITOR" *xygit-rebase-editor*)
		       (cons "GIT_SEQUENCE_EDITOR" *xygit-rebase-sequence-editor*))
		 (remove-if #'(lambda (x)
				(member (car x) '("GIT_EDITOR" "GIT_SEQUENCE_EDITOR") :test #'string=))
			    *xygit-environment*)))
	;; メッセージの # で始まる行を残す。git が付ける説明の行は、スクリプトで除く
	(*xygit-git-arguments* (append *xygit-git-arguments*
				       '("-c" "commit.cleanup=whitespace" "-c" "core.commentChar=#"))))
    (funcall fn)))

(defun xygit-write-rebase-files (repo files)
  "FILES ((名前 . 文字列) ...) を、REPO の .git/xygit-rebase に書く。前のものは消す。"
  (if (eq (xygit-repo-kind repo) :local)
      (let ((dir (xygit-git-file repo "xygit-rebase")))
	(if (file-directory-p dir)
	    (dolist (f (directory dir :absolute t :file-only t))
	      (delete-file f))
	  (create-directory dir))
	(dolist (f files)
	  (xygit-write-bytes (concat dir "/" (car f)) (xygit-encode (cdr f)))))
    (xygit-file-script
     repo "$(git rev-parse --git-path xygit-rebase)"
     (format nil "rm -rf \"$f\" && mkdir \"$f\" || exit 1~%~{~A~}echo XYGIT-OK"
	     (mapcar #'(lambda (f)
			 (format nil "base64 -d > \"$f/~A\" <<'XYGIT_EOF' || exit 1~%~A~%XYGIT_EOF~%"
				 (car f)
				 (string-right-trim "\n" (si:base64-encode (xygit-encode (cdr f))))))
		     files)))))

(defstruct xygit-step	; todo の 1 行
  hash short subject
  (action :pick)	; :pick :reword :squash :fixup :drop
  (text nil)		; 決めたメッセージ。:squash では、まとめたあとのもの
  (members nil))	; TEXT を決めたときの xygit-group-members の値

(defstruct xygit-plan
  repo branch head
  base			; 範囲の前のコミット。最初のコミットからなら nil
  autostash
  hashes		; 元の順番のハッシュ
  steps)

(defvar-local xygit-rebase-plan nil)
(defvar-local xygit-rebase-message-target nil)	; (リベースの画面 . xygit-step)
(defvar-local xygit-rebase-message-function nil)	; 決めたら (メッセージ 画面) で呼ぶ関数

(defvar *xygit-step-names*
  '((:pick . "使う") (:reword . "書き直す") (:squash . "まとめる") (:fixup . "混ぜる") (:drop . "捨てる")))

(defun xygit-step-groups (steps)
  "STEPS を、1 つのコミットになるものごとに分ける。捨てるものは除く。"
  (let ((groups nil))
    (dolist (s steps)
      (case (xygit-step-action s)
	(:drop)
	((:squash :fixup)
	 (if groups
	     (push s (car groups))
	   (push (list s) groups)))
	(t (push (list s) groups))))
    (nreverse (mapcar #'reverse groups))))

(defun xygit-group-orphan (groups)
  "混ぜる先のないコミットがあれば返す。"
  (let ((first (car (car groups))))
    (and first
	 (member (xygit-step-action first) '(:squash :fixup))
	 first)))

(defun xygit-group-members (group)
  (mapcar #'(lambda (s)
	      (list (xygit-step-hash s) (xygit-step-action s)
		    (and (eq (xygit-step-action s) :reword) (xygit-step-text s))))
	  group))

(defun xygit-group-custom (group)
  "GROUP のまとめたメッセージを決めてあれば、それを持つ xygit-step を返す。組み合わせが
変わっていれば、使わない。"
  (let ((members (xygit-group-members group)))
    (find-if #'(lambda (s)
		 (and (eq (xygit-step-action s) :squash)
		      (xygit-step-text s)
		      (equal (xygit-step-members s) members)))
	     group)))

(defun xygit-step-message (repo step)
  "STEP のコミットのメッセージを返す。"
  (or (and (eq (xygit-step-action step) :reword) (xygit-step-text step))
      (concat (string-right-trim "\n" (or (xygit-output repo (list "log" "-1" "--format=%B"
								   (xygit-step-hash step) "--"))
					  (error "コミットが見つかりません: ~A" (xygit-step-short step))))
	      "\n")))

(defun xygit-group-text (repo group)
  "GROUP をまとめたコミットのメッセージを返す。決めていなければ、つなげたもの。"
  (let ((custom (xygit-group-custom group)))
    (if custom
	(xygit-step-text custom)
      (format nil "~{~A~^~%~}"
	      (mapcar #'(lambda (s) (xygit-step-message repo s))
		      (remove :fixup group :key #'xygit-step-action))))))

(defun xygit-rebase-files (repo steps)
  "git に渡す todo とメッセージを ((名前 . 文字列) ...) で返す。"
  (let ((files nil))
    (dolist (group (xygit-step-groups steps))
      (let ((first (car group)))
	(when (eq (xygit-step-action first) :reword)
	  (push (cons (xygit-step-hash first) (xygit-step-text first)) files))
	(when (find :squash group :key #'xygit-step-action)
	  ;; git は、混ぜるものの最後で聞く。途中で競合すると、その前にも聞く
	  (let ((text (xygit-group-text repo group)))
	    (dolist (s (cdr group))
	      (push (cons (xygit-step-hash s) text) files))))))
    (cons (cons "todo" (format nil "~{~A~%~}"
			       (mapcar #'(lambda (s)
					   (format nil "~A ~A"
						   (string-downcase (symbol-name (xygit-step-action s)))
						   (xygit-step-hash s)))
				       steps)))
	  (nreverse files))))

(defun xygit-first-changed (plan)
  "元と変わる、いちばん古いコミットの番号を返す。変わらなければ nil。"
  (let ((i 0) (hashes (xygit-plan-hashes plan)))
    (dolist (s (xygit-plan-steps plan) nil)
      (unless (and (eq (xygit-step-action s) :pick)
		   (string= (xygit-step-hash s) (nth i hashes)))
	(return i))
      (incf i))))

;;; 対話的なリベースの画面

(defvar *xygit-rebase-mode-map* nil)
(unless *xygit-rebase-mode-map*
  (setq *xygit-rebase-mode-map* (make-sparse-keymap))
  (dolist (x '((#\p xygit-rebase-pick) (#\r xygit-rebase-reword) (#\s xygit-rebase-squash)
	       (#\f xygit-rebase-fixup) (#\k xygit-rebase-drop)
	       (#\M-p xygit-rebase-move-up) (#\M-n xygit-rebase-move-down)
	       (#\RET xygit-rebase-show-commit) (#\q xygit-rebase-close)
	       (#\$ xygit-show-process) (#\C-g xygit-cancel)
	       ((#\C-c #\C-c) xygit-rebase-start) ((#\C-c #\C-k) xygit-rebase-close)))
    (define-key *xygit-rebase-mode-map* (first x) (second x))))

(defvar *xygit-rebase-message-mode-map* nil)
(unless *xygit-rebase-message-mode-map*
  (setq *xygit-rebase-message-mode-map* (make-sparse-keymap))
  (define-key *xygit-rebase-message-mode-map* '(#\C-c #\C-c) 'xygit-rebase-message-finish)
  (define-key *xygit-rebase-message-mode-map* '(#\C-c #\C-k) 'xygit-rebase-message-cancel)
  (define-key *xygit-rebase-message-mode-map* #\C-g 'xygit-cancel))

(defun xygit-check-rebase-ready (repo autostash)
  "リベースを始められる状態かを確かめる。"
  (when (xygit-operation repo)
    (plain-error "マージやリベースの途中です。終わらせるか、中止してから実行してください"))
  (unless autostash
    (let ((status (getf (xygit-load-status repo) :status)))
      (when (or (xygit-entries status :unmerged) (xygit-entries status :unstaged)
		(xygit-entries status :staged))
	(plain-error "コミットしていない変更があります。コミットするかスタッシュにしまうか、r -A i で開いてください")))))

(defun xygit-head-hash (repo)
  (or (xygit-output-line repo '("rev-parse" "-q" "--verify" "HEAD"))
      (plain-error "まだコミットがありません")))

(defun xygit-make-plan (repo commit autostash)
  "COMMIT から HEAD まで (nil なら、まだ送っていないコミット) の xygit-plan を作る。"
  (let* ((head (xygit-head-hash repo))
	 (first (and commit
		     (or (xygit-output-line repo (list "rev-parse" "-q" "--verify" (concat commit "^{commit}")))
			 (plain-error "コミットが見つかりません: ~A" commit))))
	 (base (if first
		   (xygit-output-line repo (list "rev-parse" "-q" "--verify" (concat first "^1")))
		 (or (xygit-output-line repo '("merge-base" "HEAD" "@{upstream}"))
		     (plain-error "直し始めるコミットの行で実行してください"))))
	 (range (if base (concat base "..HEAD") "HEAD")))
    (when (and first
	       (not (eql 0 (xygit-run repo (list "merge-base" "--is-ancestor" first "HEAD")))))
      (plain-error "~A は、いまのブランチにありません (画面が古ければ g で更新)" commit))
    (when (string/= (or (xygit-output-line repo (list "rev-list" "--merges" "-n1" range)) "") "")
      (plain-error "範囲にマージコミットがあるので、対話的なリベースはできません"))
    (let ((steps (mapcar #'(lambda (l)
			     (let ((x (split-string l (code-char 1) t)))
			       (make-xygit-step :hash (first x) :short (second x)
						:subject (or (third x) ""))))
			 (xygit-lines (or (xygit-output repo (list "log" "--reverse" "--format=%H%x01%h%x01%s"
								   range "--"))
					  (error "コミットを調べられません"))))))
      (unless steps
	(plain-error "まだ送っていないコミットがありません。直し始めるコミットの行で実行してください"))
      (make-xygit-plan :repo repo :head head :base base :autostash autostash
		       :branch (xygit-output-line repo '("symbolic-ref" "--short" "-q" "HEAD"))
		       :hashes (mapcar #'xygit-step-hash steps) :steps steps))))

(defun xygit-rebase-buffer (repo)
  "REPO の対話的なリベースの画面を返す。なければ nil。"
  (find-if #'(lambda (b)
	       (let ((plan (buffer-local-value b 'xygit-rebase-plan)))
		 (and plan (xygit-repo-equal (xygit-plan-repo plan) repo))))
	   (buffer-list)))

(defun xygit-rebase-message-buffer (buffer)
  "リベースの画面 BUFFER のメッセージを書いている画面を返す。なければ nil。"
  (find-if #'(lambda (b)
	       (eq (car (buffer-local-value b 'xygit-rebase-message-target)) buffer))
	   (buffer-list)))

(defun xygit-rebase-interactive (repo commit)
  "COMMIT から後のコミットを、並べ替えたり直したりする画面を開く。"
  (let ((old (xygit-rebase-buffer repo))
	(origin (selected-buffer))
	(autostash (xygit-option-p "--autostash")))
    (cond ((and old
		(not (yes-or-no-p "対話的なリベースの画面が、すでにあります。~%やめて、新しく作りますか?")))
	   (set-buffer old))
	  (t
	   (xygit-check-rebase-ready repo autostash)
	   (let ((plan (xygit-make-plan repo commit autostash)))
	     (when old
	       (let ((message-buffer (xygit-rebase-message-buffer old)))
		 (when message-buffer
		   (delete-buffer message-buffer)))
	       (delete-buffer old))
	     (set-buffer (create-new-buffer (format nil "*xygit-rebase: ~A*" (xygit-repo-name repo))))
	     (kill-all-local-variables)
	     (setq buffer-mode 'xygit-rebase-mode)
	     (setq mode-name "Git Rebase")
	     (use-keymap *xygit-rebase-mode-map*)
	     (setq need-not-save t)
	     (setq auto-save nil)
	     (setq kept-undo-information nil)
	     (set-buffer-fold-width nil)
	     (when (eq (xygit-repo-kind repo) :local)
	       (set-default-directory (xygit-repo-root repo)))
	     (setq xygit-repo repo
		   xygit-rebase-plan plan
		   xygit-origin-buffer (and (not (eq origin old)) origin))
	     (xygit-rebase-render (xygit-step-hash (car (xygit-plan-steps plan)))))))))

(defun xygit-rebase-render (hash)
  "画面を作り直し、HASH のコミットの行にカーソルを置く。"
  (let* ((plan xygit-rebase-plan)
	 (steps (xygit-plan-steps plan))
	 (groups (xygit-step-groups steps))
	 (customs (mapcar #'xygit-group-custom groups))
	 (orphan (xygit-group-orphan groups)))
    (setq buffer-read-only nil)
    (erase-buffer (selected-buffer))
    (clear-all-text-attributes)
    (setq xygit-items nil)
    (xygit-insert (format nil "リベース: ~A (~D コミット)" (or (xygit-plan-branch plan) "HEAD") (length steps))
		  :section)
    (when (xygit-plan-autostash plan)
      (insert " コミットしていない変更は、しまってから戻す"))
    (insert "\n古い順です。上から順に作り直します。\n\n")
    (dolist (s steps)
      (let ((action (xygit-step-action s)))
	(xygit-with-item (:type :commit :value (xygit-step-short s) :key (list :step (xygit-step-hash s)))
	  (xygit-insert (xygit-fit-column (cdr (assoc action *xygit-step-names*)) 10)
			(cond ((eq s orphan) :warning)
			      ((eq action :drop) :removed)
			      ((not (eq action :pick)) :key)))
	  (xygit-insert (xygit-step-short s) :hash)
	  (insert "  ")
	  (xygit-insert (xygit-step-subject s) (and (eq action :drop) :hash))
	  (when (or (and (eq action :reword) (xygit-step-text s))
		    (member s customs))
	    (insert (format nil "  → 「~A」" (xygit-first-line (xygit-step-text s)))))
	  (insert "\n"))))
    (insert "\n")
    (xygit-insert "p 使う  r メッセージを書き直す  k 捨てる
s 上のコミットにまとめる (メッセージもつなげる。もう一度 r で直せる)
f 上のコミットに混ぜる (メッセージは上のものだけ)
M-p M-n 上・下に動かす  RET 差分を見る
C-c C-c 実行  C-c C-k やめる
" :hash)
    (set-buffer-modified-p nil)
    (setq buffer-read-only t)
    (let ((item (xygit-find-item (list :step hash))))
      (goto-char (if item (xygit-item-start item) (point-min))))))

(defun xygit-current-step ()
  (let ((item (xygit-current-item)))
    (or (and item
	     (find (second (xygit-item-key item)) (xygit-plan-steps xygit-rebase-plan)
		   :key #'xygit-step-hash :test #'string=))
	(plain-error "コミットの行で実行してください"))))

(defun xygit-check-rebase-screen ()
  (unless xygit-rebase-plan
    (plain-error "対話的なリベースの画面ではありません"))
  (when (xygit-find-job xygit-repo)
    (plain-error "git が動いています (C-g で中止)"))
  (when (xygit-rebase-message-buffer (selected-buffer))
    (plain-error "メッセージを書いている途中です。先に C-c C-c か C-c C-k で終わらせてください")))

(defun xygit-rebase-update (hash fn)
  "FN で変えて、HASH の行にカーソルを置く。まとめたメッセージを使えなくなったら知らせる。"
  (flet ((customs ()
	   (count-if #'xygit-group-custom (xygit-step-groups (xygit-plan-steps xygit-rebase-plan)))))
    (let ((before (customs)))
      (funcall fn)
      (xygit-rebase-render hash)
      (when (< (customs) before)
	(message "組み合わせが変わったので、まとめたメッセージは作り直します")))))

(defun xygit-rebase-set-action (action)
  "カーソルのところのコミットの操作を ACTION にして、次の行に移る。"
  (xygit-check-rebase-screen)
  (let* ((step (xygit-current-step))
	 (steps (xygit-plan-steps xygit-rebase-plan))
	 (rest (member step steps)))
    (when (and (member action '(:squash :fixup))
	       (every #'(lambda (s) (eq (xygit-step-action s) :drop))
		      (ldiff steps rest)))
      (plain-error "上に、混ぜる先のコミットがありません"))
    (unless (eq (xygit-step-action step) action)
      (xygit-rebase-update (xygit-step-hash step)
			   #'(lambda ()
			       (setf (xygit-step-action step) action
				     (xygit-step-text step) nil
				     (xygit-step-members step) nil))))
    (when (cdr rest)
      (forward-line 1))))

(defun xygit-rebase-pick ()
  "このコミットを、そのまま使う。"
  (interactive)
  (xygit-rebase-set-action :pick))

(defun xygit-rebase-squash ()
  "このコミットを上のコミットに混ぜ、メッセージをまとめる。"
  (interactive)
  (xygit-rebase-set-action :squash))

(defun xygit-rebase-fixup ()
  "このコミットを上のコミットに混ぜる。メッセージは、上のものだけにする。"
  (interactive)
  (xygit-rebase-set-action :fixup))

(defun xygit-rebase-drop ()
  "このコミットを捨てる。"
  (interactive)
  (xygit-rebase-set-action :drop))

(defun xygit-rebase-move (down)
  (xygit-check-rebase-screen)
  (let* ((step (xygit-current-step))
	 (steps (copy-list (xygit-plan-steps xygit-rebase-plan)))
	 (from (position step steps))
	 (to (if down (1+ from) (1- from))))
    (unless (< -1 to (length steps))
      (plain-error "これより~:[上~;下~]には動かせません" down))
    (rotatef (nth from steps) (nth to steps))
    (xygit-rebase-update (xygit-step-hash step)
			 #'(lambda () (setf (xygit-plan-steps xygit-rebase-plan) steps)))))

(defun xygit-rebase-move-up ()
  "このコミットを 1 つ上に動かす。"
  (interactive)
  (xygit-rebase-move nil))

(defun xygit-rebase-move-down ()
  "このコミットを 1 つ下に動かす。"
  (interactive)
  (xygit-rebase-move t))

(defun xygit-rebase-show-commit ()
  "このコミットの差分を開く。q で戻る。"
  (interactive)
  (let ((step (xygit-current-step))
	(origin (selected-buffer)))
    (xygit-show-commit xygit-repo (xygit-step-short step))
    (setq xygit-origin-buffer origin)))

(defun xygit-step-group (step)
  "いまの画面で、STEP と 1 つのコミットになるもののリストを返す。"
  (find-if #'(lambda (g) (member step g))
	   (xygit-step-groups (xygit-plan-steps xygit-rebase-plan))))

(defun xygit-rebase-reword ()
  "このコミットのメッセージを書き直す。まとめるコミットなら、まとめたあとのメッセージ。"
  (interactive)
  (xygit-check-rebase-screen)
  (let* ((step (xygit-current-step))
	 (repo xygit-repo)
	 (squash (eq (xygit-step-action step) :squash))
	 (text (if squash
		   (xygit-group-text repo (xygit-step-group step))
		 (xygit-step-message repo step)))
	 (target (cons (selected-buffer) step)))
    (xygit-open-rebase-message repo (xygit-step-short step) text #'xygit-rebase-decide-message)
    (setq xygit-rebase-message-target target)
    (message "~:[~;まとめたあとの~]メッセージを書いて、C-c C-c で決定、C-c C-k で中止" squash)))

(defun xygit-open-rebase-message (repo name text fn)
  "TEXT を直す画面を開く。C-c C-c を押すと、FN を (メッセージ 画面) で呼ぶ。画面は FN が閉じる。"
  (let ((conf (current-window-configuration)))
    (pop-to-buffer (create-new-buffer (format nil "*xygit-rebase-message: ~A*" name)) t)
    (kill-all-local-variables)
    (setq buffer-mode 'xygit-rebase-message-mode)
    (setq mode-name "Git Rebase Message")
    (use-keymap *xygit-rebase-message-mode-map*)
    (setq need-not-save t)
    (setq auto-save nil)
    (set-buffer-fileio-encoding *encoding-utf8n*)
    (setq xygit-repo repo
	  xygit-rebase-message-function fn
	  xygit-commit-configuration conf)
    (insert text)
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun xygit-close-rebase-message (buffer)
  "メッセージの画面を消す。表示していれば、開く前のウィンドウに戻す。"
  (unless (deleted-buffer-p buffer)
    (let ((conf (buffer-local-value buffer 'xygit-commit-configuration)))
      (when (eq buffer (selected-buffer))
	(ignore-errors (set-window-configuration conf)))
      (delete-buffer buffer))))

(defun xygit-rebase-message-finish ()
  "書いたメッセージに決める。"
  (interactive)
  (unless xygit-rebase-message-function
    (plain-error "メッセージの画面ではありません"))
  (funcall xygit-rebase-message-function
	   (or (xygit-commit-message-text)
	       (plain-error "コミットメッセージが空です"))
	   (selected-buffer)))

(defun xygit-rebase-decide-message (text buffer)
  "対話的なリベースの画面に戻って、メッセージを TEXT に決める。まだ実行はしない。"
  (let ((origin (car xygit-rebase-message-target))
	(step (cdr xygit-rebase-message-target)))
    (when (deleted-buffer-p origin)
      (plain-error "リベースの画面がありません。C-c C-k で閉じてください"))
    (xygit-close-rebase-message buffer)
    (set-buffer origin)
    (if (eq (xygit-step-action step) :squash)
	(setf (xygit-step-members step) (xygit-group-members (xygit-step-group step))
	      (xygit-step-text step) text)
      (let ((same (progn
		    (setf (xygit-step-action step) :pick)
		    (string= text (xygit-step-message xygit-repo step)))))
	(unless same
	  (setf (xygit-step-action step) :reword))
	(setf (xygit-step-text step) (and (not same) text))))
    (xygit-rebase-render (xygit-step-hash step))
    (message "~A" (if (eq (xygit-step-action step) :pick)
		      "メッセージは変わっていません"
		    "メッセージを決めました (実行は C-c C-c)"))))

(defun xygit-rebase-message-cancel ()
  "メッセージを変えずに、元の画面に戻る。"
  (interactive)
  (when (or (not (buffer-modified-p (selected-buffer)))
	    (yes-or-no-p "書いたメッセージを捨てますか?"))
    (set-buffer-modified-p nil)
    (xygit-close-rebase-message (selected-buffer))))

(defun xygit-delete-rebase-buffer (buffer)
  "リベースの画面を消す。表示していれば、開く前の画面に戻る。"
  (unless (deleted-buffer-p buffer)
    (let ((origin (buffer-local-value buffer 'xygit-origin-buffer))
	  (repo (buffer-local-value buffer 'xygit-repo))
	  (selected (eq buffer (selected-buffer))))
      (delete-buffer buffer)
      (when selected
	(let ((back (if (and origin (not (deleted-buffer-p origin)))
			origin
		      (xygit-status-buffer repo))))
	  (when back
	    (set-buffer back)))))))

(defun xygit-rebase-close ()
  "リベースをやめて、画面を閉じる。"
  (interactive)
  (xygit-check-rebase-screen)
  (when (or (null (xygit-first-changed xygit-rebase-plan))
	    (yes-or-no-p "決めた内容を捨てて、リベースをやめますか?"))
    (xygit-delete-rebase-buffer (selected-buffer))
    (message "リベースをやめました")))

(defun xygit-rebase-question (plan changed)
  "実行する前の確認の文を返す。CHANGED は xygit-first-changed の値。"
  (let* ((steps (xygit-plan-steps plan))
	 (after (nthcdr changed steps))
	 (dropped (remove :drop steps :key #'xygit-step-action :test-not #'eq)))
    (flet ((number (&rest actions)
	     (let ((n (count-if #'(lambda (s) (member (xygit-step-action s) actions)) steps)))
	       (and (plusp n) n))))
      (format nil "~A をリベースしますか?~%~%~D 個のコミットを作り直します。~@[~%メッセージを書き直す: ~D 個~]~@[~%上のコミットに混ぜる: ~D 個~]~@[~%捨てる: ~D 個~]~@[~%~{~%  ~A~}~]"
	      (or (xygit-plan-branch plan) "HEAD")
	      (count-if #'(lambda (g) (some #'(lambda (s) (member s after)) g))
			(xygit-step-groups steps))
	      (number :reword) (number :squash :fixup) (number :drop)
	      (xygit-abbreviated-paths
	       (mapcar #'(lambda (s) (format nil "~A ~A" (xygit-step-short s) (xygit-step-subject s)))
		       dropped))))))

(defun xygit-rebase-start ()
  "決めた内容でリベースする。"
  (interactive)
  (xygit-check-rebase-screen)
  (let* ((plan xygit-rebase-plan)
	 (repo xygit-repo)
	 (buffer (selected-buffer))
	 (steps (xygit-plan-steps plan))
	 (groups (xygit-step-groups steps))
	 (orphan (xygit-group-orphan groups))
	 (changed (or (xygit-first-changed plan)
		      (plain-error "変えたところがありません"))))
    (unless groups
      (plain-error "すべてのコミットを捨てることはできません。リセット (X) を使ってください"))
    (when orphan
      (xygit-rebase-render (xygit-step-hash orphan))
      (plain-error "~A には、上に混ぜる先のコミットがありません" (xygit-step-short orphan)))
    (xygit-check-plan-head repo plan)
    (xygit-check-rebase-ready repo (xygit-plan-autostash plan))
    (xygit-check-pushed repo (nth changed (xygit-plan-hashes plan)))
    (unless (yes-or-no-p "~A" (xygit-rebase-question plan changed))
      (quit))
    (xygit-save-repo-buffers repo)
    (xygit-start-plan repo plan #'(lambda () (xygit-delete-rebase-buffer buffer)))))

(defun xygit-check-plan-head (repo plan)
  "PLAN を作ったあとに、ブランチが変わっていないかを確かめる。"
  (unless (and (string= (xygit-plan-head plan) (xygit-head-hash repo))
	       (equal (xygit-plan-branch plan)
		      (xygit-output-line repo '("symbolic-ref" "--short" "-q" "HEAD"))))
    (plain-error "画面を開いたあとに、ブランチが変わりました。C-c C-k で閉じて、開き直してください")))

(defun xygit-start-plan (repo plan close)
  "PLAN のとおりにリベースする。始められたら、終わるか止まったときに CLOSE を呼ぶ。"
  (xygit-write-rebase-files repo (xygit-rebase-files repo (xygit-plan-steps plan)))
  (let ((stash (xygit-stash-hash repo)))
    (xygit-call-with-rebase-editor
     #'(lambda ()
	 (xygit-start repo (append '("rebase" "-i")
				   (and (xygit-plan-autostash plan) '("--autostash"))
				   (list (or (xygit-plan-base plan) "--root")))
		      #'(lambda (ok text)
			  (xygit-rebase-finished repo close plan stash ok text)))))))

(defun xygit-rebase-finished (repo close plan stash ok text)
  "対話的なリベースの git が終わったときに呼ばれる。"
  (let ((stopped (and (not ok) (xygit-operation repo))))
    ;; 始められなかったら、直してもう一度実行できるように、画面を残す
    (when (or ok stopped)
      (funcall close))
    (xygit-after-change repo)
    (cond (ok
	   (message "リベースしました (元に戻すには git reset --keep ~A)~:[~; しまった変更を戻すと競合するので、スタッシュに残しました (stash@{0})~]"
		    (subseq (xygit-plan-head plan) 0 10)
		    (not (equal stash (xygit-stash-hash repo)))))
	  (t
	   (message "~A"
		    (cond ((and stopped
				(string/= (or (xygit-output repo '("ls-files" "-u")) "") ""))
			   "途中で競合しました。解決してステージし、r r で続けてください (r a で中止)")
			  (stopped
			   "途中で止まりました。$ で確認し、r r で続けるか、r a で中止してください")
			  (t
			   (format nil "リベースできませんでした: ~A ($ で確認)" (xygit-error-summary text)))))
	   (ding)))))

;;; 1 つのコミットだけを直す近道

(defun xygit-reword-commit (repo commit)
  "COMMIT のメッセージだけを直し、それより新しいコミットを作り直す。"
  (unless commit
    (plain-error "直すコミットの行で実行してください"))
  (when (xygit-operation repo)
    (plain-error "マージやリベースの途中です。終わらせるか、中止してから実行してください"))
  ;; ファイルの内容は変わらないので、コミットしていない変更は、しまっても必ず戻せる
  (let* ((plan (xygit-make-plan repo commit t))
	 (step (car (xygit-plan-steps plan))))
    (if (string= (xygit-step-hash step) (xygit-plan-head plan))
	(let ((*xygit-options* nil))
	  (xygit-commit-amend repo '("--amend" "--only")))
      (progn
	(xygit-check-pushed repo (xygit-step-hash step))
	(let ((old (xygit-step-message repo step)))
	  (xygit-open-rebase-message
	   repo (xygit-step-short step) old
	   #'(lambda (text buffer)
	       (when (string= text old)
		 (plain-error "メッセージは変わっていません (やめるなら C-c C-k)"))
	       (xygit-check-plan-head repo plan)
	       (when (and (xygit-entries (getf (xygit-load-status repo) :status) :staged)
			  (not (yes-or-no-p "ステージした変更は、終わったあと、ステージしていない変更に戻ります。~%続けますか?")))
		 (quit))
	       (xygit-save-repo-buffers repo)
	       (setf (xygit-step-action step) :reword
		     (xygit-step-text step) text)
	       (xygit-start-plan repo plan #'(lambda () (xygit-close-rebase-message buffer))))))
	(message "メッセージを直して、C-c C-c で実行、C-c C-k で中止 (新しい ~D 個のコミットも作り直します)"
		 (1- (length (xygit-plan-steps plan))))))))

(defun xygit-commit-squash (repo commit)
  "ステージした変更を COMMIT に混ぜて、メッセージも直す。"
  (unless commit
    (plain-error "混ぜる先のコミットの行で実行してください"))
  (xygit-check-mix-options)
  (when (xygit-operation repo)
    (plain-error "マージやリベースの途中です。終わらせるか、中止してから実行してください"))
  (let* ((plan (xygit-make-plan repo commit t))
	 (step (car (xygit-plan-steps plan)))
	 (hash (xygit-step-hash step))
	 (options (append (xygit-commit-all-options (getf (xygit-load-status repo) :status))
			  (and (xygit-option-p "--no-verify") '("--no-verify")))))
    (if (string= hash (xygit-plan-head plan))
	(let ((*xygit-options* options))
	  (xygit-commit-amend repo '("--amend")))
      (progn
	(xygit-check-pushed repo hash)
	(xygit-open-rebase-message
	 repo (xygit-step-short step) (xygit-step-message repo step)
	 #'(lambda (text buffer)
	     (xygit-check-plan-head repo plan)
	     (xygit-save-repo-buffers repo)
	     (xygit-start repo `("commit" ,@options "-m" ,(concat "fixup! " hash))
			  #'(lambda (ok output)
			      (if ok
				  (xygit-start-squash-plan repo hash text buffer)
				(progn
				  (xygit-after-change repo)
				  (message "混ぜる変更をコミットできませんでした: ~A ($ で確認)"
					   (xygit-error-summary output))
				  (ding)))))))
	(message "混ぜたあとのメッセージを書いて、C-c C-c で実行、C-c C-k で中止 (新しい ~D 個のコミットも作り直します)"
		 (1- (length (xygit-plan-steps plan))))))))

(defun xygit-start-squash-plan (repo hash text buffer)
  "最後のコミットを HASH のコミットに混ぜ、メッセージを TEXT にする。"
  (handler-case
      (let* ((plan (xygit-make-plan repo hash t))
	     (steps (xygit-plan-steps plan))
	     (first (car steps))
	     (new (car (last steps))))
	(setf (xygit-step-action new) :squash
	      (xygit-step-text new) text
	      (xygit-step-members new) (xygit-group-members (list first new))
	      (xygit-plan-steps plan) (list* first new (butlast (cdr steps))))
	(xygit-start-plan repo plan #'(lambda () (xygit-close-rebase-message buffer))))
    ;; タイマーから呼ばれるので、エラーは自分で知らせる
    (error (c)
      (xygit-after-change repo)
      (message "混ぜられませんでした。変更は、最後のコミット (fixup!) に入っています: ~A" c)
      (ding))))

;;; 無視するファイル

(defun xygit-ignore-rule (path)
  "PATH だけに一致する、.gitignore の行を返す。"
  (concat "/" (substitute-string (substitute-string path "[][*?\\\\]" "\\\\\\0") " $" "\\\\ ")))

(defun xygit-ignore-file (repo private)
  "手元の REPO で、.gitignore か、PRIVATE なら info/exclude のファイル名を返す。"
  (let* ((name (if private
		   (or (xygit-output-line repo '("rev-parse" "--git-path" "info/exclude"))
		       (error "リポジトリを開けません"))
		 ".gitignore"))
	 (file (if (string-match "^\\([A-Za-z]:\\)?/" name)
		   name
		 (concat (string-right-trim "/" (xygit-repo-root repo)) "/" name))))
    (unless (si:shift-jis-string-p file)
      (error "Shift_JIS にない文字を含む場所には保存できません~%~A" file))
    file))

(defun xygit-ignore-script (repo private script)
  (xygit-file-script repo (if private "$(git rev-parse --git-path info/exclude)" ".gitignore") script))

(defun xygit-add-ignore-rule (repo rule private)
  "RULE の行を加える。すでにあれば、何もせずに nil を返す。"
  (let* ((local (eq (xygit-repo-kind repo) :local))
	 (file (and local (xygit-ignore-file repo private)))
	 (old (cond ((not local)
		     (xygit-ignore-script repo private
					  "if [ -f \"$f\" ]; then cat \"$f\" || exit 1; fi; echo XYGIT-OK"))
		    ((file-exist-p file) (xygit-read-bytes file))
		    (t "")))
	 (line (xygit-encode rule))
	 (eol (if (string-match "\r\n" old) "\r\n" "\n"))
	 (new (concat (if (string-match "[^\n]\\'" old) eol "") line eol)))
    (unless (member line (split-string (substitute-string old "\r" "") #\LFD) :test #'string=)
      (if local
	  (progn
	    (when private
	      (create-directory (directory-namestring file) :if-exists :skip))
	    (xygit-write-bytes file (concat old new)))
	(xygit-ignore-script repo private
			     (format nil "mkdir -p \"$(dirname \"$f\")\" && base64 -d >> \"$f\" <<'XYGIT_EOF' && echo XYGIT-OK~%~A~%XYGIT_EOF"
				     (string-right-trim "\n" (si:base64-encode new)))))
      t)))

(defun xygit-ignore (repo path private)
  (let ((rule (read-string "Ignore: " :default (if path (xygit-ignore-rule path) "")))
	(name (if private ".git/info/exclude" ".gitignore")))
    (when (or (string= rule "") (find #\LFD rule))
      (plain-error "無視するファイルの名前が正しくありません"))
    (when (and (not private)
	       (find-if #'buffer-modified-p (xygit-path-buffers repo '(".gitignore"))))
      (plain-error ".gitignore に保存していない変更があります。先に保存してください"))
    (let ((added (xygit-add-ignore-rule repo rule private)))
      (xygit-after-change repo)
      (message (if added "~A に加えました: ~A" "~A に、すでにあります: ~A") name rule))))

(defun xygit-ignore-menu ()
  "無視するファイルを加える。初期値は、カーソルのところの、追跡していないファイル。"
  (interactive)
  (let* ((repo xygit-repo)
	 (item (xygit-current-item))
	 (path (and item (eq (xygit-item-area item) :untracked)
		    (xygit-path-at-point))))
    (xygit-menu "無視するファイル"
		(list (list #\t "リポジトリの .gitignore に加える (ほかの人にも共有する)"
			    #'(lambda () (xygit-ignore repo path nil)))
		      (list #\p "自分だけの .git/info/exclude に加える"
			    #'(lambda () (xygit-ignore repo path t)))))))

;;; スタッシュとタグ

(defun xygit-stash-at-point ()
  (let ((item (xygit-current-item)))
    (and item (eq (xygit-item-type item) :stash)
	 (xygit-item-value item))))

(defun xygit-stash-list (repo)
  "スタッシュを ((名前 件名 日付) ...) で返す。"
  ;; --date を付けると、%gd が番号ではなく日付になる
  (let ((out (or (xygit-output repo '("stash" "list" "--format=%gd%x01%gs%x01%cs"))
		 (error "スタッシュの一覧を読み込めません"))))
    (mapcar #'(lambda (l) (split-string l (code-char 1) t)) (xygit-lines out))))

(defun xygit-show-stashes (repo)
  (xygit-show repo :stashes "xygit-stashes" #'(lambda () (xygit-stash-list repo))))

(defun xygit-read-stash (repo)
  "中身を見るスタッシュを返す。カーソルのところか、1 つしかなければそれ。なければ聞く。"
  (or (xygit-stash-at-point)
      (let ((stashes (mapcar #'(lambda (s) (concat (first s) " " (second s)))
			     (or (xygit-stash-list repo)
				 (plain-error "スタッシュはありません")))))
	(car (split-string (if (cdr stashes)
			       (completing-read "Show stash: " stashes :must-match t
						:default (car stashes))
			     (car stashes))
			   #\SPC)))))

(defun xygit-stash-untracked (repo hash)
  "スタッシュ HASH に入っている、追跡していなかったファイルの名前のリスト。"
  ;; 3 つ目の親があれば、そこに入っている
  (let ((out (xygit-output repo (list "ls-tree" "-r" "-z" "--name-only" (concat hash "^3") "--"))))
    (and out
	 (split-string out (code-char 0)))))

(defun xygit-show-stash (repo stash)
  "STASH の中身を開く。一覧の画面から開いたら、q で一覧に戻る。"
  (let ((origin (and (eq xygit-view :stashes) (selected-buffer)))
	;; 番号はずれるので、開いている間はハッシュで指す
	(hash (or (xygit-output-line repo (list "rev-parse" "-q" "--verify" (concat stash "^{commit}")))
		  (plain-error "~A がありません (画面が古ければ g で更新)" stash))))
    (xygit-show repo :commit "xygit-commit"
		#'(lambda ()
		    (let* ((refs (list (concat hash "^1") hash))
			   (data (xygit-load-diff repo (format nil "スタッシュ ~A" stash) refs refs))
			   (untracked (xygit-stash-untracked repo hash)))
		      (when untracked
			(setf (getf data :text)
			      (format nil "追跡していなかったファイル:~%~{  ~A~%~}"
				      (mapcar #'xygit-display-path untracked))))
		      data)))
    (setq xygit-origin-buffer origin)))

(defun xygit-stash-drop (stash)
  (when (yes-or-no-p "~A を削除しますか?" stash)
    (let ((hash (xygit-output-line xygit-repo (list "rev-parse" stash))))
      (xygit-do xygit-repo (list "stash" "drop" "-q" stash))
      (xygit-finish xygit-repo)
      (message "削除しました。戻すには git stash store ~A" (or hash "")))))

(defun xygit-stash-menu ()
  (interactive)
  (let ((repo xygit-repo)
	(stash (or (xygit-stash-at-point) "stash@{0}")))
    (flet ((push-stash (&rest options)
	     (let ((text (read-string "Stash message: " :default "")))
	       (xygit-save-repo-buffers repo)
	       (xygit-start-and-refresh
		repo (append '("stash" "push") options
			     (and (string/= text "") (list "-m" text)))))))
      (xygit-menu "スタッシュ"
		  (list (list #\z "変更をしまう" #'(lambda () (push-stash)))
			(list #\u "追跡していないファイルも一緒にしまう"
			      #'(lambda () (push-stash "--include-untracked")))
			(list #\p (format nil "~A を戻して、一覧から消す" stash)
			      #'(lambda () (xygit-start-and-refresh repo (list "stash" "pop" stash))))
			(list #\a (format nil "~A を戻す (一覧に残す)" stash)
			      #'(lambda () (xygit-start-and-refresh repo (list "stash" "apply" stash))))
			(list #\k (format nil "~A を削除する" stash)
			      #'(lambda () (xygit-stash-drop stash)))
			(list #\l "一覧を開く" #'(lambda () (xygit-show-stashes repo)))
			(list #\v "中身を見る"
			      #'(lambda () (xygit-show-stash repo (xygit-read-stash repo)))))))))

(defun xygit-tag-menu ()
  (interactive)
  (let ((repo xygit-repo)
	(commit (xygit-commit-at-point)))
    (xygit-menu "タグ"
		(list (list #\t "作る"
			    #'(lambda ()
				(let ((name (xygit-check-ref (read-string "Tag: ")))
				      (start (xygit-read-start repo commit))
				      (text (read-string "Message (空なら軽量タグ): " :default "")))
				  (xygit-start-and-refresh
				   repo (append '("tag") (and (string/= text "") (list "-a" "-m" text))
						(list name start))))))
		      (list #\k "削除する"
			    #'(lambda ()
				(let ((name (xygit-read-ref "Delete tag: " repo '("refs/tags"))))
				  (when (yes-or-no-p "タグ ~A を削除しますか?" name)
				    (xygit-start-and-refresh repo (list "tag" "-d" name))))))))))

;;; 作成とクローン

(defun xygit-place (repo)
  "REPO のディレクトリを調べ、リポジトリのルートなら :root、リポジトリの中なら :inside、
どちらでもなければ nil を返す。"
  (multiple-value-bind (code out err)
      (xygit-rev-parse repo "--is-inside-work-tree" "--show-prefix")
    (let ((lines (xygit-lines (substitute-string (xygit-decode out) "\r" ""))))
      (cond ((and (eql code 0) (equal (first lines) "true"))
	     (if (equal (or (second lines) "") "") :root :inside))
	    ((string-match *xygit-no-repository-regexp* err)
	     nil)
	    ;; .git の中など
	    ((eql code 0)
	     (error "~A~%.git の中か、作業ツリーのないリポジトリです" (xygit-repo-file-name repo "")))
	    (t
	     (error "~A~%~A" (xygit-repo-file-name repo "") (xygit-error-text err)))))))

(defun xygit-read-directory (prompt default)
  "ディレクトリを聞いて、xygit-repo にして返す (リポジトリでなくてもよい)。DEFAULT は、最初に
入れておく xygit-repo。"
  (let* ((name (append-trail-slash (xygit-repo-file-name default "")))
	 ;; read-directory-name は、リモートのディレクトリを選べない
	 (dir (if (eq (xygit-repo-kind default) :remote)
		  (read-string prompt :default name)
		(read-directory-name prompt :default name))))
    (when (string= dir "")
      (plain-error "場所を入力してください"))
    (xygit-location-repo
     (cond ((and (modulep "tramp") (tramp-file-name-p dir))
	    (let ((vec (tramp-dissect-file-name dir)))
	      (when (string= (fifth vec) "")
		(setq vec (tramp-vec-with-path vec "~")))
	      (list :remote (fifth vec) vec)))
	   (t
	    (setq dir (append-trail-slash (map-backslash-to-slash (namestring dir))))
	    (unless (file-directory-p dir)
	      (plain-error "フォルダがありません: ~A" dir))
	    (if (wsl-file-name-p dir)
		(progn
		  (xygit-require-tramp)
		  (let ((vec (tramp-wsl-vec dir)))
		    (list :wsl (fifth vec) vec)))
	      (list :local dir nil)))))))

(defun xygit-current-directory-repo ()
  "カレントバッファのディレクトリを、xygit-repo にして返す。xygit の画面ならリポジトリのルート。"
  (let ((repo (or xygit-repo (first xygit-blob))))
    (if repo
	(copy-xygit-repo repo)
      (xygit-location-repo (xygit-directory-location)))))

(defun xygit-open-root (repo)
  "作ったばかりの REPO のルートを、git から見た名前にそろえて返す。"
  (let ((out (xygit-output repo '("rev-parse" "--show-toplevel" "--absolute-git-dir"))))
    (multiple-value-bind (root git-dir)
	(values-list (xygit-lines (substitute-string (or out "") "\r" "")))
      (when (or (null root) (string= root ""))
	(error "~A~%リポジトリを開けません" (xygit-repo-file-name repo "")))
      (setf (xygit-repo-root repo) root)
      (when (eq (xygit-repo-kind repo) :local)
	(setf (xygit-repo-git-dir repo) git-dir))
      repo)))

(defun xygit-create (repo)
  "REPO のディレクトリにリポジトリを作り、その xygit-repo を返す。"
  (xygit-do repo '("init"))
  (xygit-open-root repo))

(defun xygit-offer-init (repo)
  "リポジトリでないところで xygit-status を実行したとき、作るかを確認する。"
  (unless (yes-or-no-p "Git のリポジトリではありません。ここに作りますか?~%~%  ~A"
		       (xygit-repo-file-name repo ""))
    (quit))
  (xygit-create repo))

(defun xygit-init ()
  "ディレクトリを聞いて Git のリポジトリを作り (git init)、状態を表示する。"
  (interactive)
  (let ((repo (xygit-read-directory "Create repository in: " (xygit-current-directory-repo))))
    (case (xygit-place repo)
      (:root
       (plain-error "すでに Git のリポジトリです: ~A" (xygit-repo-file-name repo "")))
      (:inside
       (unless (yes-or-no-p "ほかのリポジトリの中です。それでも、ここに作りますか?~%~%  ~A"
			    (xygit-repo-file-name repo ""))
	 (quit))))
    (xygit-show-status (xygit-create repo))
    (message "リポジトリを作りました: ~A" (xygit-repo-file-name repo ""))))

(setf (symbol-function 'magit-init) #'xygit-init)

(defun xygit-check-url (url)
  "クローン元として使えない URL ならエラーにする。"
  (let ((url (string-trim " \t" url)))
    (cond ((or (string= url "") (string-match "^-" url)
	       (find-if #'(lambda (c) (< (char-code c) 32)) url))
	   (plain-error "URL が正しくありません"))
	  ;; コマンドラインと .git/config と実行の記録に残ってしまう
	  ((string-match "^[A-Za-z0-9+.-]+://[^/:]*:[^/]*@" url)
	   (plain-error "URL にパスワードを書かないでください。必要なら、あとで聞きます"))
	  ;; 相対パスは、どこから見たものかが分かりにくい
	  ((not (string-match "^\\([^/\\]+:\\|/\\|\\\\\\\\\\)" url))
	   (plain-error "URL か、絶対パスを入力してください: ~A" url)))
    url))

(defun xygit-url-name (url)
  "URL からクローンしたときのフォルダの名前を返す。git と同じように、最後の部分から .git を除く。"
  (let* ((s (string-right-trim "/\\" url))
	 (s (if (string-match "[/\\]\\.git$" s) (subseq s 0 (match-beginning 0)) s))
	 (pos (position-if #'(lambda (c) (find c "/\\:")) s :from-end t))
	 (s (if pos (subseq s (1+ pos)) s)))
    (if (string-match "\\.git$" s) (subseq s 0 (match-beginning 0)) s)))

(defun xygit-check-directory-name (name)
  (when (or (string= name "") (string-equal name ".git")
	    (string-match "[. ]$" name)
	    (find-if #'(lambda (c) (or (< (char-code c) 32) (find c "/\\:*?\"<>|"))) name))
    (plain-error "フォルダの名前が正しくありません: ~A" name))
  name)

(defun xygit-clone-default-directory ()
  "クローンを置く場所の初期値。リポジトリの中なら、そのリポジトリの隣にする。"
  (let ((repo (case buffer-mode
		(xygit-mode xygit-repo)
		;; xygit-repo は、前に選んだ場所
		(xygit-clone-mode nil)
		(t (ignore-errors (xygit-find-repo))))))
    (if (null repo)
	(xygit-current-directory-repo)
      (let* ((root (xygit-repo-root repo))
	     (pos (position #\/ root :from-end t))
	     (parent (and pos (subseq root 0 (1+ pos)))))
	(xygit-location-repo
	 (list (xygit-repo-kind repo) (or parent root)
	       (and (xygit-repo-vec repo)
		    (tramp-vec-with-path (xygit-repo-vec repo) (or parent root)))))))))

(defun xygit-child-repo (parent name)
  "PARENT のディレクトリの中の NAME をルートとする xygit-repo を返す。"
  (let* ((root (concat (string-right-trim "/" (xygit-repo-root parent)) "/" name))
	 (vec (xygit-repo-vec parent)))
    (make-xygit-repo :kind (xygit-repo-kind parent) :root root
		     :vec (and vec (tramp-vec-with-path vec root)))))

(defun xygit-clone (url)
  "URL のリポジトリをクローンする。置く場所とフォルダの名前を聞き、終わるのを待たずに戻る。"
  (interactive "sClone from: ")
  (let* ((url (xygit-check-url url))
	 (parent (xygit-read-directory "Clone into (parent directory): "
				       (xygit-clone-default-directory)))
	 (name (xygit-check-directory-name
		(read-string "Directory name: " :default (xygit-url-name url))))
	 (target (xygit-child-repo parent name)))
    (when (and (xygit-place parent)
	       (not (yes-or-no-p "ほかのリポジトリの中です。それでも、ここに置きますか?~%~%  ~A"
				 (xygit-repo-file-name target ""))))
      (quit))
    (xygit-check-file-names parent (list name))
    (let ((buffer (xygit-clone-buffer parent target url)))
      (handler-case
	  (xygit-start parent (list "clone" "--" url name)
		       #'(lambda (ok text)
			   (xygit-clone-finished buffer target url ok text))
		       nil target)
	(error (c)
	  (delete-buffer buffer)
	  (error c)))
      (set-buffer buffer))))

(setf (symbol-function 'magit-clone) #'xygit-clone)

;;; クローンの画面。終わっても勝手には切り替えず、RET で状態の画面を開く

(defvar-local xygit-clone-target nil)	; できあがったリポジトリ

(defvar *xygit-clone-mode-map* nil)
(unless *xygit-clone-mode-map*
  (setq *xygit-clone-mode-map* (make-sparse-keymap))
  (define-key *xygit-clone-mode-map* #\RET 'xygit-clone-visit)
  (define-key *xygit-clone-mode-map* #\q 'xygit-clone-quit)
  (define-key *xygit-clone-mode-map* #\$ 'xygit-show-process)
  (define-key *xygit-clone-mode-map* #\C-g 'xygit-cancel))

(defun xygit-clone-buffer (parent target url)
  (let ((buffer (create-new-buffer (format nil "*xygit-clone: ~A*" (xygit-repo-name target)))))
    (save-excursion
      (set-buffer buffer)
      (setq buffer-mode 'xygit-clone-mode)
      (setq mode-name "Git Clone")
      (use-keymap *xygit-clone-mode-map*)
      (setq need-not-save t)
      (setq auto-save nil)
      (setq kept-undo-information nil)
      ;; C-g で中止できるように、動いている git と同じものにする。終わったら nil に戻す
      (setq xygit-repo parent))
    (xygit-clone-render buffer target url "クローンしています... (C-g で中止、q で隠す)" "")
    buffer))

(defun xygit-clone-render (buffer target url state text)
  (save-excursion
    (set-buffer buffer)
    (setq buffer-read-only nil)
    (erase-buffer buffer)
    (clear-all-text-attributes)
    (xygit-insert "クローン" :section)
    (insert (format nil "~%~%元:     ~A~%保存先: ~A~%~%~A~%" url (xygit-repo-file-name target "") state))
    (unless (string= text "")
      (insert "\n" text "\n"))
    (goto-char (point-min))
    (set-buffer-modified-p nil)
    (setq buffer-read-only t)))

(defun xygit-clone-finished (buffer target url ok text)
  "クローンの git が終わったときに呼ばれる。"
  (let ((cancelled (string-match "^中止しました\n" text))
	(name (xygit-repo-name target)))
    (unless (deleted-buffer-p buffer)
      (xygit-clone-render buffer target url
			  (cond (ok "終わりました。RET で状態の画面を開きます (q で閉じる)")
				((and cancelled
				      (not (eq (xygit-repo-kind target) :remote))
				      (file-directory-p (xygit-repo-file-name target "")))
				 "中止しました (q で閉じる)。途中まで作ったフォルダが残っています。中身を確かめて削除してください")
				(cancelled "中止しました (q で閉じる)")
				(t "失敗しました (q で閉じる)"))
			  (if ok ""
			    (xygit-error-text (substitute-string text "\r" "\n"))))
      (save-excursion
	(set-buffer buffer)
	(setq xygit-repo nil)
	(setq xygit-clone-target (and ok target)))
      (refresh-screen))
    (cond (ok
	   (message "~A をクローンしました" name))
	  (cancelled
	   (message "~A のクローンを中止しました" name))
	  (t
	   (message "~A をクローンできませんでした: ~A ($ で確認)" name (xygit-error-summary text))
	   (ding)))))

(defun xygit-clone-visit ()
  "クローンしたリポジトリの状態を表示する。"
  (interactive)
  (let ((buffer (selected-buffer))
	(target (or xygit-clone-target
		    (plain-error "まだクローンできていません"))))
    (xygit-show-status (xygit-open-root target))
    (delete-buffer buffer)))

(defun xygit-clone-quit ()
  "クローンの画面を閉じる。まだ動いていれば、隠すだけにする。"
  (interactive)
  (let ((buffer (selected-buffer)))
    (if xygit-repo
	(progn
	  (set-buffer (other-buffer buffer))
	  (bury-buffer buffer))
      (delete-buffer buffer))))

;;; 入り口

(defun xygit-status ()
  "カレントバッファのファイルがあるリポジトリの状態を表示する。リポジトリでなければ、そこに
作るかを確認する。"
  (interactive)
  (xygit-show-status (or (and (eq buffer-mode 'xygit-mode) xygit-repo)
			 (xygit-find-repo #'xygit-offer-init))))

(defun xygit-show-status (repo)
  (xygit-save-repo-buffers repo)
  (let ((keep (and (xygit-status-buffer repo) t)))
    (xygit-show repo :status "xygit" #'(lambda () (xygit-load-status repo)) keep)))

(setf (symbol-function 'magit-status) #'xygit-status)
