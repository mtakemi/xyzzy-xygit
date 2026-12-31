;;; -*- Mode: Lisp; Package: user; Encoding: utf-8 -*-
;;;
;;; Copyright (C) 2026 m.takemi
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;
;;; xygit.l のテスト。実際の git で、一時フォルダにリポジトリを作って確かめる。
;;;
;;; run-tests.bat で実行する。

;; tramp は、WSL とリモートのテストだけで使う。隣に xyzzy-tramp のリポジトリがなければ、
;; そのテストは飛ばす
(let ((tramp (merge-pathnames "../xyzzy-tramp/tramp-init.l" (directory-namestring *load-pathname*))))
  (when (file-exist-p tramp)
    (load tramp)))
(load (merge-pathnames "xygit.l" (directory-namestring *load-pathname*)))

(defmacro deftest-with-tramp (name args &body body)
  "tramp の関数を使うテスト。tramp がなければ何もしない。"
  (when (ed::modulep "tramp-init")
    `(progn
       (ed::xygit-require-tramp)
       (deftest ,name ,args ,@body))))

(defvar *xygit-tests-dir* nil)

(defun xygit-tests--git (&rest args)
  "テスト用のリポジトリで git を実行し、出力を文字列で返す。失敗したらエラー。"
  (multiple-value-bind (code out err)
      (ed::xygit-run (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*) args)
    (unless (eql code 0)
      (error "git ~S: ~A" args err))
    (string-right-trim "\n" (ed::xygit-decode out))))

(defun xygit-tests--path (name)
  (concat *xygit-tests-dir* "/" name))

(defun xygit-tests--write (name text &optional (encoding *encoding-utf8n*))
  (ed::xygit-write-bytes (xygit-tests--path name)
			 (if (eq encoding :bytes) text
			   (let ((s (convert-encoding-from-internal encoding text)))
			     (with-output-to-string (o)
			       (dotimes (i (length s))
				 (let ((code (char-code (char s i))))
				   (when (> code 255) (write-char (code-char (ash code -8)) o))
				   (write-char (code-char (logand code 255)) o))))))))

(defun xygit-tests--read (name)
  (ed::xygit-read-bytes (xygit-tests--path name)))

(defun xygit-tests--delete-tree (dir)
  (dolist (f (directory dir :absolute t :recursive t :file-only t))
    (delete-file f :if-access-denied :force))
  (dolist (d (sort (directory dir :absolute t :recursive t :directory-only t) #'> :key #'length))
    (delete-directory d))
  (delete-directory dir))

(defmacro with-xygit-tests-repo ((&key (yes t) read ref keys) &body body)
  "一時リポジトリで BODY を実行する。YES は確認の答え、READ は read-string の答えのリスト、
REF は completing-read の答えのリスト、KEYS はメニューで押すキーのリスト。"
  `(let ((*xygit-tests-dir* (string-right-trim "/" (make-temp-file-name nil nil nil t)))
	 (*xygit-save-buffers* nil)
	 (reads ,read) (refs ,ref) (keys ,keys)
	 (buffers (buffer-list)))
     (unwind-protect
	 (save-window-excursion
	   (with-fake-functions
	       ((yes-or-no-p (&rest args) ,yes)
		(read-string (&rest args) (pop reads))
		(completing-read (&rest args) (pop refs))
		(ed::xygit-read-key () (pop keys))
		(ding () nil))
	     (xygit-tests--git "init" "-q" "-b" "main")
	     (dolist (x '(("user.name" "T") ("user.email" "t@example.com")
			  ("core.autocrlf" "false") ("commit.gpgsign" "false")))
	       (apply #'xygit-tests--git "config" x))
	     ,@body))
       (dolist (b (buffer-list))
	 (unless (member b buffers)
	   (set-buffer b)
	   (setq buffer-read-only nil)
	   (set-buffer-modified-p nil)
	   (delete-buffer b)))
       (xygit-tests--delete-tree *xygit-tests-dir*))))

(defun xygit-tests--commit (text &rest files)
  "FILES ((名前 内容) ...) を書いてコミットする。"
  (dolist (f files)
    (apply #'xygit-tests--write f))
  (xygit-tests--git "add" "-A")
  (xygit-tests--git "commit" "-q" "-m" text))

(defun xygit-tests--open ()
  (set-buffer (create-new-buffer "*xygit-tests*"))
  (set-default-directory *xygit-tests-dir*)
  (xygit-status))

(defun xygit-tests--goto (string)
  "画面の STRING のある行へ移る。"
  (goto-char (point-min))
  (unless (scan-buffer string)
    (error "~A がありません~%~A" string (buffer-substring (point-min) (point-max))))
  (goto-bol))

(defun xygit-tests--select (from to)
  "FROM のある行から TO のある行までを選ぶ。"
  (xygit-tests--goto from)
  (start-selection 2 t (point))
  (scan-buffer to)
  (goto-eol)
  (forward-char 1))

(defun xygit-tests--wait ()
  "動いている git が終わるまで待つ。"
  (dotimes (i 200)
    (unless ed::*xygit-running* (return))
    (sleep-for 0.05)
    (do-events)))

(defun xygit-tests--wait-for-file (name)
  "リポジトリに NAME のファイルができるまで待つ。10 秒たってもできなければエラー。"
  (dotimes (i 200 (error "~A ができません" name))
    (when (file-exist-p (xygit-tests--path name)) (return))
    (sleep-for 0.05)
    (do-events)))

(defun xygit-tests--numbers (from to &rest changes)
  "FROM から TO までの数を 1 行ずつ書いた文字列。CHANGES ((番号 文字列) ...) の行は置き換える。"
  (with-output-to-string (o)
    (do ((i from (1+ i))) ((> i to))
      (let ((c (assoc i changes)))
	(if c (princ (cadr c) o) (format o "~D~%" i))))))

(defun xygit-tests--view ()
  (buffer-substring (point-min) (point-max)))

;;; 解析

(deftest xygit-parse-status ()
  (let* ((nul (string (code-char 0)))
	 (s (ed::xygit-parse-status
	     (concat "# branch.oid abc" nul "# branch.head main" nul "# branch.upstream origin/main" nul
		     "# branch.ab +2 -1" nul
		     "1 .M N... 100644 100644 100644 a a b c.txt" nul
		     "2 RM N... 100644 100644 100644 a a R100 new name" nul "old name" nul
		     "u UU N... 1 1 1 1 a a a con flict" nul "? un tracked/" nul))))
    (values (list (ed::xygit-status-head s) (ed::xygit-status-oid s) (ed::xygit-status-upstream s)
		  (ed::xygit-status-ahead s) (ed::xygit-status-behind s))
	    (mapcar #'(lambda (e) (list (ed::xygit-entry-area e) (ed::xygit-entry-code e)
					(ed::xygit-entry-path e) (ed::xygit-entry-orig e)))
		    (ed::xygit-status-entries s))))
  => ("main" "abc" "origin/main" 2 1)
  => ((:unstaged "M" "b c.txt" nil) (:staged "R" "new name" "old name") (:unstaged "M" "new name" nil)
      (:unmerged "UU" "con flict" nil) (:untracked "?" "un tracked/" nil)))

(deftest xygit-unquote ()
  (mapcar #'ed::xygit-unquote '("a/b" "\"a/x\\ty\"" "\"a/q\\\"\\\\z\"" "\"a/\\343\\201\\202\""))
  => ("a/b" "a/x	y" "a/q\"\\z" "a/\X00E3\X0081\X0082"))

(deftest xygit-content-encoding ()
  (mapcar #'(lambda (e) (let ((s (convert-encoding-from-internal e "日本語のテキストです。")))
			  (char-encoding-name
			   (ed::xygit-content-encoding
			    (with-output-to-string (o)
			      (dotimes (i (length s))
				(let ((c (char-code (char s i))))
				  (when (> c 255) (write-char (code-char (ash c -8)) o))
				  (write-char (code-char (logand c 255)) o))))))))
	  (list *encoding-utf8n* *encoding-sjis* *encoding-euc-jp*))
  => ("utf8n" "sjis" "euc-jp"))

(deftest-with-tramp xygit-prefetch ()
  "まとめて実行した結果を分ける。途中で切れていたら、受け取れたところまで使う"
  (let ((repo (ed::make-xygit-repo :kind :remote :root "/r"))
	(output (concat "0 6 0\na\n1 2\n" "128 0 5\nfatal" "0 3 0\nab\n")))
    (with-fake-functions
	((ed::xygit-prefetch-output (repo script) output))
      (values (ed::xygit-prefetch repo '(("a") ("b") ("c")))
	    (progn (setq output (subseq output 0 (- (length output) 1)))
		      (length (ed::xygit-prefetch repo (quote (("a") ("b") ("c"))))))
	      (progn (setq output nil) (ed::xygit-prefetch repo (quote (("a"))))))))
  => ((("a") 0 "a\n1 2\n" "") (("b") 128 "" "fatal") (("c") 0 "ab\n" "")) 
  => 2 => nil)

;;; 状態の画面

(deftest xygit-status-of-empty-repo ()
  (with-xygit-tests-repo ()
    (xygit-tests--write "a.txt" "a\n")
    (xygit-tests--open)
    (let ((a (and (string-match "まだコミットがありません" (xygit-tests--view)) t)))
      (xygit-tests--goto "a.txt")
      (ed::xygit-stage)
      (let ((b (xygit-tests--git "status" "--short")))
	(xygit-tests--goto "a.txt")
	(ed::xygit-unstage)
	(list a b (xygit-tests--git "status" "--short")))))
  => (t "A  a.txt" "?? a.txt"))

(deftest xygit-quit-key ()
  "q で、status は残したまま元のバッファに戻り、ほかの画面は消して status に戻る"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--open)
    (let ((origin (find-buffer "*xygit-tests*"))
	  (status (selected-buffer))
	  (quit (lookup-keymap ed::*xygit-mode-map* #\q))
	  log r)
      (ed::xygit-show-log ed::xygit-repo "log" '("HEAD"))
      (setq log (selected-buffer))
      (funcall quit)
      (push (list (eq (selected-buffer) status) (deleted-buffer-p log)) r)
      ;; 直前に見ていたバッファの順は、refresh-screen に nil でも t でもない値を
      ;; 渡して描き直したときに決まる
      (set-buffer origin)
      (refresh-screen 0)
      (set-buffer status)
      (refresh-screen 0)
      (funcall quit)
      (push (list (eq (selected-buffer) origin) (deleted-buffer-p status)) r)
      (nreverse r)))
  => ((t t) (t nil)))

(deftest xygit-stage-files-with-strange-names ()
  "空白・日本語・- で始まる名前・パターンの文字があっても、そのファイルだけを扱う"
  (with-xygit-tests-repo ()
    (dolist (n '("sp ace.txt" "-dash.txt" "日本語.txt" "[a].txt" "a.txt"))
      (xygit-tests--write n "x\n"))
    (xygit-tests--open)
    (let ((r nil))
      (dolist (n '("sp ace.txt" "-dash.txt" "日本語.txt" "[a].txt"))
	(xygit-tests--goto n)
	(ed::xygit-stage)
	(push (xygit-tests--git "diff" "--cached" "--name-only") r))
      (nreverse r)))
  => ("sp ace.txt" "-dash.txt
sp ace.txt" "-dash.txt
sp ace.txt
日本語.txt" "-dash.txt
[a].txt
sp ace.txt
日本語.txt"))

(deftest xygit-stage-section-and-selection ()
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n") '("b" "b\n") '("c" "c\n") '("d" "d\n"))
    (dolist (n '("a" "b" "c")) (xygit-tests--write n "x\n"))
    (delete-file (xygit-tests--path "d"))
    (xygit-tests--open)
    (let ((r nil))
      (flet ((note () (push (xygit-tests--git "diff" "--cached" "--name-status") r)))
	(xygit-tests--goto "ステージしていない変更")
	(ed::xygit-stage) (note)
	(ed::xygit-unstage-all) (note)
	(xygit-tests--select "変更 b" "変更 c")
	(ed::xygit-stage) (note)
	(ed::xygit-stage-all) (note)
	(xygit-tests--goto "ステージした変更")
	(ed::xygit-unstage) (note))
      (nreverse r)))
  => ("M	a
M	b
M	c
D	d" "" "M	b
M	c" "M	a
M	b
M	c
D	d" ""))

;;; 差分

(deftest xygit-stage-hunk ()
  "開いた差分のうち、カーソルのある 1 つだけをステージし、外す"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" (list "a" (xygit-tests--numbers 1 40)))
    (xygit-tests--write "a" (xygit-tests--numbers 1 40 '(3 "three\n") '(35 "x\ny\n")))
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (ed::xygit-toggle)
    (xygit-tests--goto "+x")
    (ed::xygit-stage)
    (let ((staged (xygit-tests--git "show" ":a")))
      (xygit-tests--goto "ステージした変更")
      (ed::xygit-next-item)
      (ed::xygit-toggle)
      (xygit-tests--goto "@@")
      (scan-buffer "+x")
      (values (string= staged (string-right-trim "\n" (xygit-tests--numbers 1 40 '(35 "x\ny\n"))))
	      (progn (goto-char (point-max)) (scan-buffer "@@" :reverse t)
		     (ed::xygit-item-area (ed::xygit-current-item)))
	      (progn (ed::xygit-unstage) (xygit-tests--git "diff" "--cached" "--stat"))
	      (string= (xygit-tests--read "a") (xygit-tests--numbers 1 40 '(3 "three\n") '(35 "x\ny\n"))))))
  => t => :staged => "" => t)

(deftest xygit-stage-lines ()
  "差分の中で選んだ行だけをステージし、選んだ行だけを外す"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" (list "a" (xygit-tests--numbers 1 9)))
    (xygit-tests--write "a" (xygit-tests--numbers 1 9 '(4 "four\n") '(5 "five\nadd1\nadd2\n")))
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (ed::xygit-toggle)
    (xygit-tests--select "+add1" "+add1")
    (ed::xygit-stage)
    (let ((one (xygit-tests--git "show" ":a")))
      (xygit-tests--select "-4" "-4")
      (ed::xygit-stage)
      (let ((two (xygit-tests--git "show" ":a")))
	(xygit-tests--goto "ステージした変更")
	(ed::xygit-next-item)
	(ed::xygit-toggle)
	(goto-char (point-max))
	(scan-buffer "+add1" :reverse t)
	(goto-bol)
	(start-selection 2 t (point))
	(goto-eol) (forward-char 1)
	(ed::xygit-unstage)
	(list one two (xygit-tests--git "show" ":a")
	      (string= (xygit-tests--read "a")
		       (xygit-tests--numbers 1 9 '(4 "four\n") '(5 "five\nadd1\nadd2\n")))))))
  => ("1
2
3
4
5
add1
6
7
8
9" "1
2
3
5
add1
6
7
8
9" "1
2
3
5
6
7
8
9" t))

(deftest xygit-unstage-lines-of-new-file ()
  "追加したファイルの一部の行だけを、ステージから外す"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("z" "z\n"))
    (xygit-tests--write "新 規" "one\ntwo\nthree\n")
    (xygit-tests--open)
    (xygit-tests--goto "新 規")
    (ed::xygit-stage)
    (xygit-tests--goto "追加 新 規")
    (ed::xygit-toggle)
    (xygit-tests--select "+two" "+two")
    (ed::xygit-unstage)
    (list (xygit-tests--git "show" ":新 規") (xygit-tests--git "status" "--short" "-z")))
  => ("one
three" "AM 新 規\X0000"))

(deftest xygit-keeps-bytes-of-sjis-file ()
  "Shift_JIS・CRLF・最後に改行のないファイルでも、文字化けさせずに表示し、壊さずに適用する"
  (with-xygit-tests-repo ()
    (xygit-tests--write "s.txt" "一行目\r\n二行目\r\n三行目" *encoding-sjis*)
    (xygit-tests--git "add" "-A") (xygit-tests--git "commit" "-qm" "1")
    (xygit-tests--write "s.txt" "変更した表示\r\n二行目\r\n三行目の能力" *encoding-sjis*)
    (let ((after (xygit-tests--read "s.txt")))
      (xygit-tests--open)
      (xygit-tests--goto "s.txt")
      (ed::xygit-toggle)
      (let ((shown (and (string-match "\\+変更した表示\n" (xygit-tests--view))
			(string-match "\\+三行目の能力\n" (xygit-tests--view)) t)))
	(xygit-tests--goto "+変更した表示")
	(ed::xygit-stage)
	(multiple-value-bind (code out)
	    (ed::xygit-run ed::xygit-repo '("show" ":s.txt"))
	  (list shown (string= out after) (string= (xygit-tests--read "s.txt") after)
		(xygit-tests--git "status" "--short"))))))
  => (t t t "M  s.txt"))

;;; 捨てる

(deftest xygit-discard-with-backup ()
  "変更を捨てる前に控えを作り、そこから戻せる"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n") '("b" "b\n"))
    (xygit-tests--write "a" "大事な変更\n")
    (xygit-tests--write "b" "x\n")
    (xygit-tests--open)
    (let ((modified (xygit-tests--read "a")))
      (xygit-tests--goto "変更 a")
      (ed::xygit-discard)
      (let ((discarded (list (xygit-tests--read "a") (xygit-tests--read "b")))
	    (hash (save-excursion
		    (set-buffer ed::*xygit-process-buffer*)
		    (goto-char (point-max))
		    (scan-buffer "git stash apply \\([0-9a-f]+\\)" :regexp t :reverse t)
		    (match-string 1))))
	(xygit-tests--git "checkout" "b")
	(xygit-tests--git "stash" "apply" hash)
	(list discarded (string= (xygit-tests--read "a") modified) (xygit-tests--git "stash" "list")))))
  => (("a
" "x
") t ""))

(deftest xygit-discard-declined ()
  (with-xygit-tests-repo (:yes nil)
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "x\n")
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (list (handler-case (ed::xygit-discard) (quit () :quit)) (xygit-tests--read "a")))
  => (:quit "x
"))

(deftest xygit-discard-hunk-and-staged ()
  "差分の 1 つだけを捨てる。ステージした変更は捨てない"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" (list "a" (xygit-tests--numbers 1 40)))
    (xygit-tests--write "a" (xygit-tests--numbers 1 40 '(3 "three\n") '(35 "x\n")))
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (ed::xygit-toggle)
    (xygit-tests--goto "+x")
    (ed::xygit-discard)
    (let ((ok (string= (xygit-tests--read "a") (xygit-tests--numbers 1 40 '(3 "three\n")))))
      (ed::xygit-stage-all)
      (xygit-tests--goto "変更 a")
      (list ok (handler-case (ed::xygit-discard) (error () :error))
	    (xygit-tests--git "status" "--short"))))
  => (t :error "M  a"))

(deftest xygit-discard-without-backup ()
  "控えを作れないときは、確認で「いいえ」なら捨てない"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "x\n")
    (xygit-tests--git "config" "user.name" "")
    (xygit-tests--git "config" "user.useConfigOnly" "true")
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (let ((asked nil))
      (with-fake-functions
	  ((yes-or-no-p (fmt &rest args)
	     (push fmt asked)
	     (not (string-match "控えを作れません" fmt))))
	(list (handler-case (ed::xygit-discard) (quit () :quit))
	      (length asked) (xygit-tests--read "a")))))
  => (:quit 2 "x\n"))

;;; Shift_JIS にない名前

(defmacro with-xygit-tests-unicode-file ((name) &body body)
  "変更した a と、sub に、追跡していない ..<U+7BD2>victim.txt (NAME) がある状態で BODY を
実行する。NAME を普通の関数に渡すと、追跡している tvictim.txt を指してしまう。"
  `(with-xygit-tests-repo ()
     (create-directory (xygit-tests--path "sub"))
     (xygit-tests--commit "1" '("a" "a\n") '("sub/k" "k\n") '("tvictim.txt" "v\n"))
     (xygit-tests--write "a" "x\n")
     (xygit-tests--write "tmp" "u\n")
     (let* ((,name (concat "sub/.." (string (unicode-char #x7bd2)) "victim.txt"))
	    (path (xygit-tests--path ,name)))
       (si:unicode-move-file (xygit-tests--path "tmp") path)
       (unwind-protect
	   (progn ,@body)
	 ;; 普通の関数では消せないので、Shift_JIS の名前に戻しておく
	 (si:unicode-move-file path (xygit-tests--path "tmp"))))))

(defun xygit-tests--unicode-error (fn)
  "FN が Shift_JIS にない名前のエラーになれば t を返す。"
  (handler-case (progn (funcall fn) nil)
    (error (c) (and (string-match "Shift_JIS にない文字" (si:*condition-string c)) t))))

(deftest xygit-discard-unicode-name ()
  "追跡していないファイルの名前が Shift_JIS になければ、確認もせずにやめて、何も変えない"
  (with-xygit-tests-unicode-file (name)
    (let ((asked 0) (recycled nil) (delete (symbol-function 'delete-file)))
      (xygit-tests--open)
      (with-fake-functions
	  ((yes-or-no-p (&rest args) (incf asked) t)
	   (delete-file (file &rest keys)
	     (if (member :recycle keys)
		 (push file recycled)
	       (apply delete file keys))))
	(xygit-tests--select "victim.txt" "変更 a")
	(list (xygit-tests--unicode-error #'ed::xygit-discard)
	      (xygit-tests--unicode-error
	       #'(lambda () (ed::xygit-delete-untracked ed::xygit-repo (list "tvictim.txt" name))))
	      asked recycled
	      (xygit-tests--read "a") (xygit-tests--read "tvictim.txt")
	      (and (si:unicode-file-information path) t)))))
  => (t t 0 nil "x\n" "v\n" t))

(deftest xygit-visit-unicode-name ()
  "Shift_JIS にない名前のファイルは、別のファイルを開かずにエラーにする"
  (with-xygit-tests-unicode-file (name)
    (xygit-tests--open)
    (xygit-tests--goto "victim.txt")
    (xygit-tests--unicode-error #'ed::xygit-visit))
  => t)

(deftest-with-tramp xygit-check-file-names ()
  "手元と WSL の名前だけを調べる。リモートは tramp が扱える"
  (let ((name (string (unicode-char #x7bd2))))
    (mapcar #'(lambda (repo)
		(list (xygit-tests--unicode-error
		       #'(lambda () (ed::xygit-check-file-names repo (list "日本.txt" "ソ"))))
		      (xygit-tests--unicode-error
		       #'(lambda () (ed::xygit-check-file-names repo (list "a" name))))))
	    (list (ed::make-xygit-repo :kind :local :root "C:/r")
		  (ed::make-xygit-repo :kind :wsl :root "/r"
				       :vec (ed::tramp-wsl-vec "//wsl.localhost/Ubuntu/r/"))
		  (ed::make-xygit-repo :kind :remote :root "/r"
				       :vec (ed::tramp-dissect-file-name "/ssh:h:/r/")))))
  => ((nil t) (nil t) (nil nil)))

(deftest xygit-untracked-warning ()
  (let ((local (ed::make-xygit-repo :kind :local)) (remote (ed::make-xygit-repo :kind :remote)))
    (mapcar #'(lambda (x) (and x (if (string-match "戻せません" x) :lost :recycled)))
	    (list (ed::xygit-untracked-warning local nil)
		  (ed::xygit-untracked-warning local '("a"))
		  (ed::xygit-untracked-warning local '("a" "d/"))
		  (ed::xygit-untracked-warning remote '("a")))))
  => (nil :recycled :lost :lost))

;;; コミット

(deftest xygit-commit ()
  "# で始まる行や日本語を含むメッセージを、そのままコミットする"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--open)
    (ed::xygit-stage-all)
    (ed::xygit-commit-start ed::xygit-repo)
    (goto-char (point-min))
    (insert "日本語の件名 \"引用\"\n\n#123 を直す  \n本文 -x\n\n")
    (ed::xygit-commit-finish)
    (xygit-tests--wait)
    (list (xygit-tests--git "log" "-1" "--format=%B") (xygit-tests--git "status" "--short")
	  (count-if #'(lambda (b) (string-match "xygit-message" (buffer-name b))) (buffer-list))))
  => ("日本語の件名 \"引用\"

#123 を直す
本文 -x" "" 0))

(defun xygit-tests--commit-diff ()
  "コミットする差分の画面の、増えた行と消えた行のリスト。画面がなければ :none。"
  (let ((buffer (ed::xygit-view-buffer (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)
				       :commit-diff)))
    (if buffer
	(save-excursion
	  (set-buffer buffer)
	  (remove-if-not #'(lambda (l) (string-match "^[-+]" l))
			 (split-string (xygit-tests--view) #\LFD)))
      :none)))

(defun xygit-tests--menu-commit-diff ()
  "コミットのメニューから開いた画面の差分を返す。メッセージの画面は閉じる。"
  (ed::xygit-commit-menu)
  (prog1
      (list (xygit-tests--commit-diff) (eq buffer-mode 'ed::xygit-commit-mode) (count-windows))
    (ed::xygit-commit-cancel)))

(deftest xygit-commit-diff ()
  "コミットの種類とオプションに合わせた差分を出す。閉じると、元のウィンドウに戻る"
  (with-xygit-tests-repo (:keys '(#\c #\- #\a #\c #\a #\- #\a #\w))
    (xygit-tests--commit "1" '("a" "a1\n") '("b" "b1\n"))
    (xygit-tests--commit "2" '("a" "a2\n"))
    (xygit-tests--write "a" "a3\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--write "b" "b2\n")
    (xygit-tests--open)
    (delete-other-windows)
    (list (xygit-tests--menu-commit-diff) (xygit-tests--menu-commit-diff)
	  (xygit-tests--menu-commit-diff) (xygit-tests--menu-commit-diff)
	  (xygit-tests--commit-diff) (count-windows) ed::xygit-view))
  => ((("-a2" "+a3") t 2) (("-a2" "+a3" "-b1" "+b2") t 2)
      (("-a1" "+a3") t 2) (("-a1" "+a2") t 2)
      :none 1 :status))

(deftest xygit-commit-diff-first-commit ()
  "最初のコミットと、それを直すとき"
  (with-xygit-tests-repo (:keys '(#\c #\- #\a #\c #\a #\w))
    (xygit-tests--write "a" "a1\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--write "a" "a2\n")
    (xygit-tests--open)
    (let ((first (list (car (xygit-tests--menu-commit-diff)) (car (xygit-tests--menu-commit-diff)))))
      (xygit-tests--git "commit" "-q" "-m" "1")
      (xygit-tests--git "add" "a")
      (append first (list (car (xygit-tests--menu-commit-diff))
			  (car (xygit-tests--menu-commit-diff))))))
  => (("+a1") ("+a2") ("+a2") ("+a1")))

(deftest xygit-commit-diff-limit ()
  "多ければ一覧だけにし、C-c C-d ですべて出す。設定で、自動では出さないようにできる"
  (with-xygit-tests-repo (:keys '(#\c #\c))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\nc\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--open)
    (let ((ed::*xygit-commit-diff-limit* 2) (ed::*xygit-commit-diff* t))
      (flet ((all ()
	       (call-interactively (lookup-keymap ed::*xygit-commit-mode-map* '(#\C-c #\C-d)))
	       (list (xygit-tests--commit-diff) (eq buffer-mode 'ed::xygit-commit-mode))))
	(ed::xygit-commit-menu)
	(let* ((few (xygit-tests--commit-diff))
	       (summary (save-excursion
			  (set-buffer (ed::xygit-view-buffer ed::xygit-repo :commit-diff))
			  (and (string-match "変更が 3 行あるので" (xygit-tests--view))
			       (string-match "^a  \\+2 -1$" (xygit-tests--view))
			       t)))
	       (all (all)))
	  (ed::xygit-commit-cancel)
	  (setq ed::*xygit-commit-diff* nil)
	  (ed::xygit-commit-menu)
	  (list few summary all (xygit-tests--commit-diff) (all))))))
  => (nil t (("-a" "+b" "+c") t) :none (("-a" "+b" "+c") t)))

(deftest xygit-commit-diff-close ()
  "q で差分だけを閉じて、書きかけに移る。コミットすると、差分にいても両方を閉じる"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--open)
    (delete-other-windows)
    (ed::xygit-commit-start ed::xygit-repo)
    (insert "2")
    (let ((message-buffer (selected-buffer)))
      (pop-to-buffer (ed::xygit-view-buffer ed::xygit-repo :commit-diff))
      (ed::xygit-quit)
      (let ((quit (list (xygit-tests--commit-diff) (eq (selected-buffer) message-buffer)
			(save-window-excursion (other-window) ed::xygit-view))))
	(ed::xygit-commit-show-diff)
	(ed::xygit-commit-finish)
	(pop-to-buffer (ed::xygit-view-buffer ed::xygit-repo :commit-diff))
	(xygit-tests--wait)
	(list quit (xygit-tests--commit-diff) (deleted-buffer-p message-buffer)
	      (count-windows) ed::xygit-view (xygit-tests--git "log" "-1" "--format=%s")))))
  => ((:none t :status) :none t 1 :status "2"))

(deftest xygit-commit-empty-message-and-failure ()
  "空のメッセージではコミットしない。フックで失敗したら、メッセージを残す"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--write ".git/hooks/pre-commit" "#!/bin/sh
echo 'hook says no' >&2
exit 1
")
    (xygit-tests--open)
    (ed::xygit-stage-all)
    (ed::xygit-commit-start ed::xygit-repo)
    (let ((buffer (selected-buffer))
	  (empty (handler-case (ed::xygit-commit-finish) (error () :error))))
      (goto-char (point-min))
      (insert "message")
      (ed::xygit-commit-finish)
      (xygit-tests--wait)
      (list empty (deleted-buffer-p buffer)
	    (save-excursion (set-buffer buffer) (ed::xygit-commit-message-text))
	    (xygit-tests--git "log" "--format=%s")
	    (save-excursion (set-buffer ed::*xygit-process-buffer*)
			    (and (string-match "hook says no" (xygit-tests--view)) t)))))
  => (:error nil "message
" "1" t))

(deftest xygit-commit-amend-and-extend ()
  (with-xygit-tests-repo ()
    (xygit-tests--commit "元のメッセージ" '("a" "a\n"))
    (xygit-tests--write "b" "b\n")
    (xygit-tests--git "add" "b")
    (xygit-tests--open)
    (ed::xygit-commit-extend ed::xygit-repo)
    (xygit-tests--wait)
    (let ((extended (xygit-tests--git "log" "--format=%s" "--name-only"))
	  (repo (save-excursion (set-buffer (ed::xygit-status-buffer
					     (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)))
				ed::xygit-repo)))
      (ed::xygit-commit-amend repo '("--amend" "--only"))
      (goto-char (point-min))
      (insert "新しい")
      (ed::xygit-commit-finish)
      (xygit-tests--wait)
      (list extended (xygit-tests--git "log" "--format=%s"))))
  => ("元のメッセージ

a
b" "新しい元のメッセージ"))

(deftest xygit-commit-all-when-nothing-staged ()
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--write "new" "n\n")
    (xygit-tests--open)
    (ed::xygit-commit-start ed::xygit-repo)
    (goto-char (point-min))
    (insert "2")
    (ed::xygit-commit-finish)
    (xygit-tests--wait)
    (list (xygit-tests--git "log" "--format=%s") (xygit-tests--git "status" "--short")))
  => ("2
1" "?? new"))

;;; オプション

(deftest xygit-menu-switches ()
  "オプションを切り替えてから実行する。次に開くとオフに戻る"
  (with-xygit-tests-repo (:keys '(#\- #\a #\- #\x #\- #\v #\- #\e #\+ #\s #\- #\a #\- #\e #\- #\e #\g
				  #\g #\- #\v #\g #\- #\C-g)
			  :read '("日 本" ""))
    (let ((result nil))
      (flet ((menu ()
	       (ed::xygit-menu "t" (list (list #\g "go" #'(lambda () (push ed::*xygit-options* result))))
			       '((#\- #\a "a" "--all") (#\- #\e "e" "--empty") (#\- #\v "v" "--value=")
				 (#\+ #\s "s" "--sign")))))
	(menu) (menu) (menu)
	(push (handler-case (menu) (quit () :quit)) result))
      (list (nreverse result) ed::*xygit-options* (find-buffer ed::*xygit-menu-buffer*))))
  => ((("--empty" "--value=日 本" "--sign") nil nil :quit) nil nil))

(defun xygit-tests--menu-commit (message)
  "コミットのメニューから MESSAGE でコミットし、終わるまで待つ。"
  (ed::xygit-commit-menu)
  (goto-char (point-min))
  (insert message)
  (ed::xygit-commit-finish)
  (xygit-tests--wait))

(deftest xygit-commit-switch-all ()
  "-a なら、ステージしたものがあっても、すべてをコミットする。+s で署名の行を付ける"
  (with-xygit-tests-repo (:yes nil :keys '(#\- #\a #\+ #\s #\c))
    (xygit-tests--commit "1" '("a" "a\n") '("b" "b\n") '("c" "c\n"))
    (dolist (f '("a" "b" "c")) (xygit-tests--write f "x\n"))
    (xygit-tests--git "add" "a" "b")
    (xygit-tests--write "b" "y\n")
    (xygit-tests--open)
    (xygit-tests--menu-commit "2")
    (list (xygit-tests--git "log" "-1" "--format=%B" "--name-only") (xygit-tests--git "status" "--short")))
  => ("2

Signed-off-by: T <t@example.com>


a
b
c" ""))

(deftest xygit-commit-switch-empty-and-no-verify ()
  "-e で空のコミットを作る。-n がなければ、フックで失敗する"
  (with-xygit-tests-repo (:keys '(#\- #\e #\- #\n #\c #\- #\e #\c))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write ".git/hooks/pre-commit" "#!/bin/sh\nexit 1\n")
    (xygit-tests--open)
    (let ((status (selected-buffer)))
      (xygit-tests--menu-commit "2")
      (set-buffer status)
      (xygit-tests--menu-commit "3"))
    (xygit-tests--git "log" "--format=%s"))
  => "2
1")

(deftest xygit-commit-switch-reset-author ()
  "-R は、直前のコミットを直すときだけ使える。メッセージだけを直すときは、-a を付けない"
  (with-xygit-tests-repo (:keys '(#\- #\R #\c #\- #\R #\f #\- #\R #\- #\a #\w))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "commit" "-q" "--amend" "--no-edit" "--author=O <o@example.com>")
    (xygit-tests--write "a" "x\n")
    (xygit-tests--open)
    (let ((new (handler-case (ed::xygit-commit-menu) (error () :error)))
	  (fixup (progn (xygit-tests--goto " 1")
			(handler-case (ed::xygit-commit-menu) (error () :error)))))
      (xygit-tests--menu-commit "new ")
      (list new fixup (xygit-tests--git "log" "--format=%an %s") (xygit-tests--git "status" "--short"))))
  => (:error :error "T new 1" " M a"))

(deftest xygit-push-switches ()
  "-n なら送らない。-h でフックを動かさず、-T でタグも送る"
  (with-xygit-tests-repo (:keys '(#\- #\h #\- #\n #\p #\p #\- #\h #\- #\T #\p))
    (let ((remote (string-right-trim "/" (make-temp-file-name nil nil nil t))))
      (unwind-protect
	  (flet ((push-and-list ()
		   (ed::xygit-push-menu)
		   (xygit-tests--wait)
		   (xygit-tests--git "ls-remote" "--refs" "origin")))
	    (xygit-tests--commit "1" '("a" "a\n"))
	    (xygit-tests--git "tag" "v1")
	    (xygit-tests--git "init" "-q" "--bare" remote)
	    (xygit-tests--git "remote" "add" "origin" remote)
	    (xygit-tests--write ".git/hooks/pre-push" "#!/bin/sh\nexit 1\n")
	    (xygit-tests--open)
	    (list (push-and-list) (push-and-list)
		  (let ((refs (push-and-list)))
		    (list (and (string-match "refs/heads/main" refs) t)
			  (and (string-match "refs/tags/v1" refs) t)))))
	(xygit-tests--delete-tree remote))))
  => ("" "" (t t)))

(deftest xygit-rebase-autostash ()
  "-A で変更をしまって移す。戻すと競合するなら、スタッシュに残して知らせる"
  (with-xygit-tests-repo (:keys '(#\- #\A #\e #\- #\A #\e) :ref '("main" "main"))
    (xygit-tests--commit "1" '("a" "a\n") '("b" "b\n"))
    (xygit-tests--git "checkout" "-q" "-b" "topic")
    (xygit-tests--commit "t" '("t" "t\n"))
    (xygit-tests--git "checkout" "-q" "main")
    (xygit-tests--commit "m" '("a" "main\n"))
    (xygit-tests--git "checkout" "-q" "topic")
    (xygit-tests--write "b" "x\n")
    (xygit-tests--open)
    (let ((status (selected-buffer))
	  (last nil))
      (ed::xygit-rebase-menu)
      (xygit-tests--wait)
      (let ((first (list (xygit-tests--git "log" "--format=%s") (xygit-tests--git "status" "--short")
			 (xygit-tests--git "stash" "list" "--format=%gd"))))
	(xygit-tests--git "checkout" "-q" "b")
	(xygit-tests--git "checkout" "-q" "main")
	(xygit-tests--commit "m2" '("b" "main\n"))
	(xygit-tests--git "checkout" "-q" "topic")
	(xygit-tests--write "b" "x\n")
	(set-buffer status)
	(with-fake-functions ((message (fmt &rest args) (setq last (apply #'format nil fmt args))))
	  (ed::xygit-rebase-menu)
	  (xygit-tests--wait))
	(list first (xygit-tests--git "stash" "list" "--format=%gd")
	      (and (string-match "スタッシュに残しました" last) t)))))
  => (("t
m
1" " M b" "") "stash@{0}" t))

(deftest xygit-log-switches ()
  "作者とメッセージで絞り込む。続きを読んでも絞り込んだまま"
  (with-xygit-tests-repo (:keys '(#\- #\F #\l #\- #\A #\l #\- #\F #\l) :read '("直す" "Other" "none"))
    (xygit-tests--commit "バグを直す" '("a" "a\n"))
    (xygit-tests--commit "足す" '("a" "b\n"))
    (xygit-tests--git "commit" "-q" "--amend" "--no-edit" "--author=Other <o@example.com>")
    (xygit-tests--open)
    (let ((status (selected-buffer)))
      (mapcar #'(lambda (more)
		  (set-buffer status)
		  (ed::xygit-log-menu)
		  (when more (ed::xygit-log-more))
		  (let ((view (xygit-tests--view)))
		    (mapcar #'(lambda (s) (and (string-match s view) t))
			    '("バグを直す" "足す" "コミットがありません"))))
	      '(t nil nil))))
  => ((t nil nil) (nil t nil) (nil nil t)))

;;; 書きかけのメッセージ

(defun xygit-tests--draft-p (kind)
  (and (file-exist-p (xygit-tests--path (concat ".git/xygit-draft-" kind))) t))

(defun xygit-tests--edit (text)
  "状態の画面からコミットの画面を開き、先頭に TEXT を書く。書く前のメッセージを返す。"
  (xygit-tests--open)
  (ed::xygit-commit-start ed::xygit-repo)
  (prog1 (ed::xygit-commit-message-text)
    (goto-char (point-min))
    (insert text)))

(deftest xygit-commit-draft ()
  "保存した書きかけは、中止しても次に戻り、コミットすると消える"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--edit "日本語の件名\n\n# 本文")
    (call-interactively (lookup-keymap ed::*xygit-commit-mode-map* '(#\C-x #\C-s)))
    (let ((modified (buffer-modified-p (selected-buffer)))
	  (log (xygit-tests--git "log" "--format=%s")))
      (ed::xygit-commit-cancel)
      (let ((kept (xygit-tests--draft-p "commit"))
	    (restored (xygit-tests--edit "")))
	(ed::xygit-commit-finish)
	(xygit-tests--wait)
	(list modified log kept restored (xygit-tests--draft-p "commit")
	      (xygit-tests--git "log" "--format=%s")))))
  => (nil "1" t "日本語の件名

# 本文
" nil "日本語の件名
1"))

(deftest xygit-commit-draft-empty ()
  "空にして保存すると、保存してあるものを消す"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--edit "x")
    (ed::xygit-commit-save)
    (let ((before (xygit-tests--draft-p "commit")))
      (delete-region (point-min) (point))
      (ed::xygit-commit-save)
      (list before (xygit-tests--draft-p "commit"))))
  => (t nil))

(deftest xygit-commit-draft-amend ()
  "直前のコミットを直す書きかけは、ふつうのコミットや、別のコミットを直すときには戻さない"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--open)
    (let ((repo ed::xygit-repo)
	  (result nil))
      (flet ((amend ()
	       (ed::xygit-commit-amend repo '("--amend" "--only"))
	       (push (ed::xygit-commit-message-text) result)))
	(amend)
	(goto-char (point-min))
	(insert "new ")
	(ed::xygit-commit-save)
	(ed::xygit-commit-cancel)
	(push (xygit-tests--edit "") result)
	(ed::xygit-commit-cancel)
	(amend)
	(ed::xygit-commit-cancel)
	(xygit-tests--git "commit" "-q" "-m" "2")
	(amend))
      (nreverse result)))
  => ("1
" nil "new 1
" "2
"))

(deftest xygit-commit-query-kill ()
  "変更があるまま閉じるとき、保存する、捨てる、やめるを選べる。変更がなければ聞かない"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--git "add" "a")
    (let ((asked 0) (answer nil) (result nil))
      (with-fake-functions
	  ((yes-no-or-cancel-p (&rest args)
	     (incf asked)
	     (if (eq answer :cancel) (quit) answer)))
	(flet ((try (fn)
		 (let ((buffer (selected-buffer)))
		   (handler-case (funcall fn) (quit () nil))
		   (push (list asked (deleted-buffer-p buffer) (xygit-tests--draft-p "commit"))
			 result)))
	       (kill () (kill-buffer (selected-buffer))))
	  (xygit-tests--edit "x")
	  (setq answer :cancel)
	  (try #'kill)
	  (try #'ed::xygit-commit-query-kill-xyzzy)
	  (setq answer nil)
	  (try #'kill)
	  (xygit-tests--edit "y")
	  (setq answer t)
	  (try #'ed::xygit-commit-query-kill-xyzzy)
	  (try #'kill)))
      (nreverse result)))
  => ((1 nil nil) (2 nil nil) (3 t nil) (4 nil t) (4 t t)))

(deftest xygit-draft-script ()
  "離れたリポジトリで動かすスクリプトを、手元の sh で確かめる"
  (with-xygit-tests-repo ()
    (let ((repo (ed::make-xygit-repo :kind :wsl :root *xygit-tests-dir*))
	  (local (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)))
      (with-fake-functions
	  ((ed::xygit-repo-file-name (repo path) path)
	   (ed::xygit-prefetch-output (repo script)
	     (multiple-value-bind (code out)
		 (ed::xygit-run local (list "-c" "alias.xs=!sh" "xs") (ed::xygit-encode script))
	       (and (eql code 0) out))))
	(let ((none (ed::xygit-read-draft repo "commit")))
	  (ed::xygit-write-draft repo "commit" "件名\n\n$x 'y' XYGIT-OK\n")
	  (let ((text (ed::xygit-read-draft repo "commit"))
		(same (ed::xygit-read-draft local "commit")))
	    (ed::xygit-delete-draft repo "commit")
	    (list none text (equal text same) (xygit-tests--draft-p "commit")
		  (handler-case (ed::xygit-draft-script repo "commit" "false && echo XYGIT-OK")
		    (error () :error))))))))
  => (nil "件名

$x 'y' XYGIT-OK
" t nil :error))

;;; 無視するファイル、追跡先、送り先、ファイルを戻す、空白

(deftest xygit-ignore ()
  "カーソルのところのファイルを加える。記号はそのままの文字にし、改行はファイルに合わせる"
  (with-xygit-tests-repo (:keys '(#\t #\t #\p))
    (xygit-tests--commit "1" (list ".gitignore" (format nil "*.o~C~C*.x" #\RET #\LFD)))
    (xygit-tests--write "[a] b.txt" "x\n")
    (xygit-tests--write "a b.txt" "x\n")
    (xygit-tests--write "日本.log" "x\n")
    (xygit-tests--open)
    (with-xygit-tests-prompts (asked :default "*.x" "*.log")
      (xygit-tests--goto "[a] b.txt")
      (ed::xygit-ignore-menu)
      (goto-char (point-min))
      (ed::xygit-ignore-menu)
      (ed::xygit-ignore-menu)
      (list (mapcar #'second (reverse asked))
	    (string= (xygit-tests--read ".gitignore")
		     (format nil "*.o~C~C*.x~C~C/\\[a\\] b.txt~C~C"
			     #\RET #\LFD #\RET #\LFD #\RET #\LFD))
	    (xygit-tests--git "status" "--short")
	    (and (string-match "^\\*\\.log\n" (xygit-tests--read ".git/info/exclude")) t))))
  => (("/\\[a\\] b.txt" "" "") t " M .gitignore
?? \"a b.txt\"" t))

(deftest xygit-ignore-script ()
  "離れたリポジトリで動かすスクリプトを、手元の sh で確かめる"
  (with-xygit-tests-repo ()
    (let ((repo (ed::make-xygit-repo :kind :wsl :root *xygit-tests-dir*))
	  (local (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)))
      (with-fake-functions
	  ((ed::xygit-repo-file-name (repo path) path)
	   (ed::xygit-prefetch-output (repo script)
	     (multiple-value-bind (code out)
		 (ed::xygit-run local (list "-c" "alias.xs=!sh" "xs") (ed::xygit-encode script))
	       (and (eql code 0) out))))
	(list (ed::xygit-add-ignore-rule repo "/a $x" nil)
	      (ed::xygit-add-ignore-rule repo "/a $x" nil)
	      (ed::xygit-add-ignore-rule repo "*.log" t)
	      (xygit-tests--read ".gitignore")
	      (and (string-match "^\\*\\.log\n" (xygit-tests--read ".git/info/exclude")) t)))))
  => (t nil t "/a $x
" t))

(defmacro with-xygit-tests-remote (&body body)
  "main を送ってある origin (変数 remote) のある状態で、状態の画面を開いて BODY を実行する。"
  `(let ((remote (string-right-trim "/" (make-temp-file-name nil nil nil t))))
     (unwind-protect
	 (progn
	   (xygit-tests--commit "1" '("a" "a\n"))
	   (xygit-tests--git "init" "-q" "--bare" remote)
	   (xygit-tests--git "remote" "add" "origin" remote)
	   (xygit-tests--git "push" "-q" "origin" "main")
	   (xygit-tests--open)
	   ,@body)
       (xygit-tests--delete-tree remote))))

(deftest xygit-set-upstream ()
  "追跡先を決め、空にするとなくす。リモートのブランチでなければ断る"
  (with-xygit-tests-repo (:keys '(#\u #\u #\u #\u))
    (with-xygit-tests-remote
      (with-xygit-tests-prompts (asked :default "main" "" "")
	(flet ((try ()
		 (let ((ok (handler-case (progn (ed::xygit-branch-menu) :ok) (error () :error))))
		   (list ok (second (car asked))
			 (xygit-tests--git "for-each-ref" "--format=%(upstream:short)" "refs/heads/main")))))
	  (list (try) (try) (try) (try))))))
  => ((:ok "origin/main" "origin/main") (:error "origin/main" "origin/main")
      (:ok "origin/main" "") (:error "origin/main" "")))

(deftest xygit-push-elsewhere ()
  "選んだところに送り、追跡先は変えない。手元のブランチを追跡していても、それは書き換えない"
  (with-xygit-tests-repo (:keys '(#\e #\o #\p) :ref '("other" "main" "main2"))
    (with-xygit-tests-remote
      (xygit-tests--git "checkout" "-q" "-b" "topic" "--track" "main")
      (xygit-tests--commit "2" '("a" "b\n"))
      (dotimes (i 3)
	(ed::xygit-push-menu)
	(xygit-tests--wait))
      (list (mapcar #'(lambda (b)
			(xygit-tests--git "log" "-1" "--format=%s" (concat "refs/remotes/origin/" b)))
		    '("other" "main2" "topic"))
	    (xygit-tests--git "for-each-ref" "--format=%(refname:short) %(upstream:short)" "refs/heads/topic")
	    (xygit-tests--git "log" "-1" "--format=%s" "main"))))
  => (("2" "1" "2") "topic main" "1"))

(defmacro with-xygit-tests-push-plan ((try) &body body)
  "main にコミットが 1 つあり、origin/main を追跡する topic にいる状態で BODY を実行する。
(TRY 強制) は P p を実行し、送らずに、git push の引数と、確認の文に名前の警告があるかを返す。"
  `(with-xygit-tests-repo ()
     (xygit-tests--commit "1" '("a" "a\n"))
     (xygit-tests--git "remote" "add" "origin" "../origin")
     (xygit-tests--git "remote" "add" "fork" "../fork")
     (xygit-tests--git "update-ref" "refs/remotes/origin/main" "HEAD")
     (xygit-tests--git "checkout" "-q" "-b" "topic" "--track" "origin/main")
     (xygit-tests--open)
     (let ((sent nil) (text nil))
       (flet ((,try (&optional force)
		(setq sent nil text nil)
		(with-fake-functions
		    ((yes-or-no-p (fmt &rest args) (setq text (apply #'format nil fmt args)) t)
		     (ed::xygit-start-push (repo args) (setq sent args)))
		  (ed::xygit-push ed::xygit-repo force))
		(list sent (and (string-match "名前の違うブランチに送ります。\\([^ ]+\\) の" text)
				(match-string 1)))))
	 ,@body))))

(deftest xygit-push-different-name ()
  "追跡先の名前が違えば警告する。同じ名前なら警告しない"
  (with-xygit-tests-push-plan (try)
    (list (try) (try t)
	  (progn
	    (xygit-tests--git "checkout" "-q" "main")
	    (xygit-tests--git "branch" "-q" "--set-upstream-to=origin/main")
	    (try))))
  => ((("origin" "refs/heads/topic:refs/heads/main") "origin/main")
      (("--force-with-lease" "origin" "refs/heads/topic:refs/heads/main") "origin/main")
      (("origin" "refs/heads/main:refs/heads/main") nil)))

(deftest xygit-push-question ()
  "確認の文。強制の警告は、強制のときだけ出す"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "update-ref" "refs/remotes/origin/main" "HEAD")
    (xygit-tests--open)
    (let ((texts nil))
      (with-fake-functions
	  ((yes-or-no-p (fmt &rest args) (push (apply #'format nil fmt args) texts) t)
	   (ed::xygit-start-push (repo args) nil))
	(ed::xygit-push-branch ed::xygit-repo "main" "origin" "main")
	(ed::xygit-push-branch ed::xygit-repo "main" "origin" "main" t)
	(ed::xygit-push-branch ed::xygit-repo "main" "origin" "new"))
      (nreverse texts)))
  => ("main を origin/main に送りますか?"
      "main を origin/main に送りますか?

強制なので、送り先にだけあるコミットは消えます。"
      "main を origin/new に送りますか?
(origin では、まだ見たことのないブランチです。なければ作ります)

注意: 名前の違うブランチに送ります。origin/new の内容が変わります。"))

(deftest xygit-push-remote-configuration ()
  "remote.pushDefault、それより先に pushRemote に従い、同じ名前のブランチに送る。. は無視する"
  (with-xygit-tests-push-plan (try)
    (list (progn (xygit-tests--git "config" "remote.pushDefault" "origin") (try))
	  (progn (xygit-tests--git "config" "branch.topic.pushRemote" "fork") (try))
	  (progn (xygit-tests--git "config" "branch.topic.pushRemote" ".") (try))
	  (progn (xygit-tests--git "branch" "--unset-upstream") (try))
	  (progn (xygit-tests--git "config" "remote.pushDefault" "--all")
		 (handler-case (try) (error () :error)))))
  => ((("origin" "refs/heads/topic:refs/heads/topic") nil)
      (("fork" "refs/heads/topic:refs/heads/topic") nil)
      (("origin" "refs/heads/topic:refs/heads/topic") nil)
      (("--set-upstream" "origin" "refs/heads/topic:refs/heads/topic") nil)
      :error))

(defun xygit-tests--branches ()
  (xygit-tests--git "for-each-ref" "--format=%(HEAD)%(refname:short) %(subject) %(upstream:short)" "refs/heads"))

(deftest xygit-spin-off ()
  "まだ送っていないコミットを移す。追跡先が進んでいれば、分かれたところに戻す。変更は残る"
  (with-xygit-tests-repo (:keys '(#\s) :read '("new"))
    (with-xygit-tests-remote
      (xygit-tests--commit "remote" '("r" "r\n"))
      (xygit-tests--git "push" "-q" "-u" "origin" "main")
      (xygit-tests--git "reset" "-q" "--hard" "HEAD~1")
      (xygit-tests--commit "2" '("a" "2\n"))
      (xygit-tests--commit "3" '("b" "3\n"))
      (xygit-tests--write "a" "staged\n")
      (xygit-tests--git "add" "a")
      (xygit-tests--write "b" "unstaged\n")
      (ed::xygit-branch-menu)
      (list (xygit-tests--branches) (xygit-tests--git "log" "--format=%s")
	    (xygit-tests--git "status" "--short"))))
  => (" main 1 origin/main
*new 3 " "3
2
1" "M  a
 M b"))

(deftest xygit-spin-off-without-commits ()
  "追跡先がないときと、移すコミットがないときは、作って切り替えるだけ"
  (with-xygit-tests-repo (:keys '(#\s #\s) :read '("one" "two"))
    (with-xygit-tests-remote
      (xygit-tests--commit "2" '("a" "2\n"))
      (ed::xygit-branch-menu)
      (let ((first (xygit-tests--branches)))
	(xygit-tests--git "checkout" "-q" "main")
	(xygit-tests--git "push" "-q" "-u" "origin" "main")
	(ed::xygit-branch-menu)
	(list first (xygit-tests--branches)))))
  => (" main 2 
*one 2 " " main 2 origin/main
 one 2 
*two 2 "))

(deftest xygit-spin-off-refused ()
  "確認で「いいえ」のとき、すでにある名前のとき、マージの途中のときは、何も変えない"
  (with-xygit-tests-repo (:yes nil :read '("new" "topic" "new"))
    (with-xygit-tests-remote
      (xygit-tests--git "branch" "-u" "origin/main")
      (xygit-tests--git "checkout" "-q" "-b" "topic" "--no-track")
      (xygit-tests--commit "t" '("t" "t\n"))
      (xygit-tests--git "checkout" "-q" "main")
      (xygit-tests--commit "2" '("a" "2\n"))
      (let ((before (xygit-tests--branches)))
	(flet ((try ()
		 (list (handler-case (progn (ed::xygit-spin-off ed::xygit-repo) :ok)
			 (quit () :quit)
			 (error () :error))
		       (string= before (xygit-tests--branches)))))
	  (list (try) (try)
		(progn
		  (xygit-tests--git "merge" "-q" "--no-commit" "--no-ff" "topic")
		  (try)))))))
  => ((:quit t) (:error t) (:error t)))

(deftest xygit-pull-elsewhere ()
  "選んだリモートのブランチを、追跡先がなくても取り込む"
  (with-xygit-tests-repo (:keys '(#\e) :ref '("origin/topic"))
    (with-xygit-tests-remote
      (xygit-tests--git "checkout" "-q" "-b" "topic")
      (xygit-tests--commit "2" '("b" "b\n"))
      (xygit-tests--git "push" "-q" "origin" "topic")
      (xygit-tests--git "checkout" "-q" "main")
      (ed::xygit-pull-menu)
      (xygit-tests--wait)
      (xygit-tests--git "log" "--format=%s")))
  => "2
1")

(deftest xygit-restore-file ()
  "1 つのファイルだけを戻してステージし、前の変更は控えから戻せる"
  (with-xygit-tests-repo (:keys '(#\f))
    (xygit-tests--commit "1" '("a" "old\n") '("b" "old\n"))
    (xygit-tests--commit "2" '("a" "new\n") '("b" "new\n"))
    (xygit-tests--write "a" "mine\n")
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (with-xygit-tests-prompts (asked "HEAD~1" :default)
      (ed::xygit-reset-menu)
      (let ((after (list (xygit-tests--read "a") (xygit-tests--read "b")
			 (xygit-tests--git "status" "--short")))
	    (hash (save-excursion
		    (set-buffer ed::*xygit-process-buffer*)
		    (goto-char (point-max))
		    (scan-buffer "git stash apply \\([0-9a-f]+\\)" :regexp t :reverse t)
		    (match-string 1))))
	(list (mapcar #'second (reverse asked)) after (xygit-tests--git "show" (concat hash ":a"))))))
  => (("HEAD" "a") ("old
" "new
" "M  a") "mine"))

(deftest xygit-restore-file-refused ()
  "その版にないファイルと、追跡していないファイルの上書きは断る"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n") '("b" "b\n"))
    (xygit-tests--git "rm" "-q" "b")
    (xygit-tests--git "commit" "-q" "-m" "2")
    (xygit-tests--write "b" "mine\n")
    (xygit-tests--open)
    (mapcar #'(lambda (file)
		(with-xygit-tests-prompts (asked "HEAD~1" file)
		  (list (handler-case (progn (ed::xygit-restore-file ed::xygit-repo nil nil) :ok)
			  (error () :error))
			(xygit-tests--read "b"))))
	    '("none" "b")))
  => ((:error "mine
") (:error "mine
")))

(deftest xygit-ignore-space ()
  "コミットと差分の画面で、空白の違いを無視する。状態の画面では使えない"
  (with-xygit-tests-repo (:keys '(#\- #\w #\d #\d))
    (xygit-tests--commit "1" '("a" "a b\n") '("b" "b\n"))
    (xygit-tests--commit "2" '("a" "a  b\n") '("b" "c\n"))
    (xygit-tests--write "a" "a b\n")
    (xygit-tests--open)
    (let ((status (selected-buffer)))
      (flet ((shown ()
	       (let ((view (xygit-tests--view)))
		 (list (and (string-match "^a  \\+" view) t) (and (string-match "^b  \\+" view) t)
		       (and (string-match "空白の違いは無視" view) t)))))
	(list (handler-case (ed::xygit-toggle-ignore-space) (error () :error))
	      (progn (ed::xygit-show-commit ed::xygit-repo "HEAD") (shown))
	      (progn (ed::xygit-toggle-ignore-space) (shown))
	      (progn (ed::xygit-refresh) (shown))
	      (progn (ed::xygit-toggle-ignore-space) (shown))
	      (progn (set-buffer status) (ed::xygit-diff-menu) (shown))
	      (progn (set-buffer status) (ed::xygit-diff-menu) (shown))))))
  => (:error (t t nil) (nil t t) (nil t t) (t t nil) (nil nil t) (t nil nil)))

;;; 質問と中止

(defun xygit-tests--job (alias &optional cancel-after)
  "シェルのコマンド ALIAS を git の別名として実行し、終わるまで待って (成功したか 出力) を返す。
CANCEL-AFTER 秒たったら中止する。"
  (xygit-tests--git "config" "alias.xt" (concat "!" alias))
  (let ((result nil)
	(start (get-internal-real-time)))
    (ed::xygit-start (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*) '("xt")
		     #'(lambda (ok text) (setq result (list ok text))))
    (dotimes (i 200)
      (when result (return))
      (sleep-for 0.05)
      (do-events)
      (when (and cancel-after ed::*xygit-running*
		 (> (- (get-internal-real-time) start)
		    (* cancel-after internal-time-units-per-second)))
	(setq cancel-after nil)
	(ed::xygit-cancel-job (car ed::*xygit-running*))))
    (or result :timeout)))

(defmacro with-xygit-tests-answers (answers &body body)
  "BODY の実行中に入力を求められたら ANSWERS を順に答える。聞かれた文面と、文字を隠すかを
asked に入れる。"
  `(let ((answers ,answers) (asked nil))
     (clear-secrets)
     (unwind-protect
	 (with-fake-functions
	     ((read-secret-string (prompt &key show caption)
		(push (list (substitute-string prompt "^[^:]*: " "") (not show)) asked)
		(or (pop answers) (quit))))
	   ,@body)
       (clear-secrets))))

(deftest xygit-askpass ()
  "記号や日本語や空白のあるパスワードが、そのまま git に渡る"
  (with-xygit-tests-repo ()
    (with-xygit-tests-answers (list "  p%PATH% ^&|<>\"'!$x\\ 日本 " "taro")
      (let ((r (xygit-tests--job "x=$(\"$GIT_ASKPASS\" 'Password for '\\''http://x'\\'': '); echo \"[$x]\"; \"$GIT_ASKPASS\" 'Username for y: '")))
	(values r (reverse asked)))))
  => (t "[  p%PATH% ^&|<>\"'!$x\\ 日本 ]\ntaro\n")
  => (("Password for 'http://x':" t) ("Username for y:" nil)))

(deftest xygit-askpass-remembers-only-good-git-passwords ()
  "成功したときだけ覚える。ssh の質問 (サーバーが文面を決められる) は覚えない"
  (with-xygit-tests-repo ()
    (with-xygit-tests-answers (list "bad" "good" "ssh1" "ssh2")
      (let ((git "x=$(\"$GIT_ASKPASS\" 'Password for x: '); echo $x; [ $x = good ]")
	    (ssh "\"$SSH_ASKPASS\" 'Password for x: '"))
	(list (car (xygit-tests--job git)) (xygit-tests--job git) (xygit-tests--job git)
	      (xygit-tests--job ssh) (xygit-tests--job ssh) (length asked)))))
  => (nil (t "good\n") (t "good\n") (t "ssh1\n") (t "ssh2\n") 4))

(deftest xygit-askpass-asked-again-in-one-command ()
  "1 回のコマンドで同じことをもう一度聞かれたら、覚えた答えは使わない"
  (with-xygit-tests-repo ()
    (with-xygit-tests-answers (list "one" "two" "three")
      (xygit-tests--job "\"$GIT_ASKPASS\" 'Password for x: '")
      (list (xygit-tests--job "\"$GIT_ASKPASS\" 'Password for x: '; \"$GIT_ASKPASS\" 'Password for x: '")
	    (length asked))))
  => ((t "one\ntwo\n") 2))

(deftest xygit-askpass-host-key ()
  (with-xygit-tests-repo (:yes t)
    (xygit-tests--job "\"$SSH_ASKPASS\" 'Are you sure (yes/no/[fingerprint])? '"))
  => (t "yes\n"))

(deftest xygit-askpass-quit ()
  "質問に C-g で答えたら、git を中止する。一時ファイルは残らない"
  (with-xygit-tests-repo ()
    (with-xygit-tests-answers nil
      (let ((r (xygit-tests--job "echo $GIT_ASKPASS; \"$GIT_ASKPASS\" 'Password for x: '")))
	(list (car r) (and (string-match "^中止しました\n\\(.*\\)/git\n" (cadr r)) t)
	      (file-exist-p (match-string 1)) ed::*xygit-running*))))
  => (nil t nil nil))

(deftest xygit-cancel-hook ()
  "コミットのフックで止まっていても中止でき、ロックが残らず、続けて使える"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--write ".git/hooks/pre-commit" "#!/bin/sh\nsleep 60\n")
    (let ((r (xygit-tests--job "git commit -a -m 2" 0.8)))
      (list (car r) (and (string-match "^中止しました" (cadr r)) t)
	    (file-exist-p (xygit-tests--path ".git/index.lock"))
	    (xygit-tests--git "log" "--format=%s")
	    (xygit-tests--git "commit" "-q" "-n" "-a" "-m" "3")
	    ed::*xygit-running*)))
  => (nil t nil "1" "" nil))

(deftest xygit-cancel-without-job ()
  (with-xygit-tests-repo ()
    (xygit-tests--open)
    (handler-case (progn (xygit-cancel) :returned) (quit () :quit)))
  => :quit)

(deftest xygit-one-job-per-repository ()
  (with-xygit-tests-repo ()
    (let ((repo (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)) (done nil))
      (xygit-tests--git "config" "alias.xt" "!touch .git/xt-started; sleep 60")
      (ed::xygit-start repo '("xt") #'(lambda (ok text) (setq done t)))
      (let ((second (handler-case (ed::xygit-start repo '("status") #'list) (error () :error))))
	;; 起動の途中で中止すると、git.exe のエラー (0xc0000142) のダイアログが出ることがある
	(xygit-tests--wait-for-file ".git/xt-started")
	(ed::xygit-cancel-job (car ed::*xygit-running*))
	(xygit-tests--wait)
	(list second done))))
  => (:error t))

;;; ブランチ・マージ・送受信など

(deftest xygit-branches ()
  (with-xygit-tests-repo (:keys '(#\c #\b #\m #\k) :read '("topic" "renamed") :ref '("HEAD" "main" "main" "topic"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--open)
    (let ((r nil))
      (flet ((note () (xygit-tests--wait) (push (xygit-tests--git "branch" "--format=%(refname:short)") r)
		   (push (xygit-tests--git "symbolic-ref" "--short" "HEAD") r)))
	(ed::xygit-branch-menu) (note)
	(ed::xygit-branch-menu) (note)
	(ed::xygit-branch-menu) (note)
	(ed::xygit-branch-menu) (note))
      (nreverse r)))
  => ("main
topic" "topic" "main
topic" "main" "renamed
topic" "renamed" "renamed" "renamed"))

(defmacro with-xygit-tests-prompts ((asked &rest answers) &body body)
  "BODY の間、ミニバッファの質問に ANSWERS を順に答える。:default なら初期値のまま答える。
ASKED に、質問、初期値、候補のリストを、新しい順に入れる。"
  `(let ((,asked nil) (answers (list ,@answers)))
     (flet ((answer (prompt default &optional refs)
	      (push (list prompt default refs) ,asked)
	      (let ((a (pop answers)))
		(if (eq a :default) default a))))
       (with-fake-functions
	   ((read-string (prompt &key default history) (answer prompt default))
	    (completing-read (prompt refs &key default must-match case-fold history)
	      (answer prompt default refs)))
	 ,@body))))

(deftest xygit-create-branch-prompts ()
  "起点、名前の順に聞く。起点の初期値は、カーソルのところのコミットか、いまのブランチ"
  (with-xygit-tests-repo (:keys '(#\n #\n #\c))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--commit "2" '("a" "b\n"))
    (xygit-tests--git "remote" "add" "origin" ".")
    (xygit-tests--git "update-ref" "refs/remotes/origin/foo" "HEAD^")
    (xygit-tests--open)
    (let ((first (xygit-tests--git "rev-parse" "--short" "HEAD^")))
      (with-xygit-tests-prompts (asked :default "x" :default "y" "origin/foo" :default)
	(goto-char (point-min))
	(ed::xygit-branch-menu)
	(xygit-tests--wait)
	(xygit-tests--goto first)
	(ed::xygit-branch-menu)
	(xygit-tests--wait)
	(goto-char (point-min))
	(ed::xygit-branch-menu)
	(xygit-tests--wait)
	(list (mapcar #'(lambda (a) (if (equal (second a) first) :commit (second a)))
		      (reverse asked))
	      (mapcar #'first (last asked 2))
	      (xygit-tests--git "for-each-ref" "--format=%(refname:short) %(subject) %(upstream:short)"
				"refs/heads")
	      (xygit-tests--git "symbolic-ref" "--short" "HEAD")))))
  => (("main" "" :commit "" "main" "foo")
      ("Name for new branch: " "Create branch from: ")
      "foo 1 origin/foo
main 2 
x 2 
y 1 " "foo"))

(deftest xygit-create-branch-checks ()
  "起点がなければ、名前を聞く前にやめる。使えない名前では作らない"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--open)
    (flet ((try (&rest list)
	     (with-xygit-tests-prompts (asked (first list) (second list))
	       (list (handler-case
			 (progn (ed::xygit-read-new-branch ed::xygit-repo "p" nil) :ok)
		       (error () :error))
		     (length asked)))))
      (list (try "nothing" "x") (try "main" "main") (try "main" "a..b") (try "main" "")
	    (try "main" "x"))))
  => ((:error 1) (:error 2) (:error 2) (:error 2) (:ok 2)))

(deftest xygit-checkout-local-branch ()
  "候補から、いまのブランチと、手元に同じ名前があるリモートのブランチを除く"
  (with-xygit-tests-repo (:keys '(#\l #\l))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "branch" "topic")
    (xygit-tests--git "remote" "add" "origin" ".")
    (dolist (b '("main" "topic" "foo"))
      (xygit-tests--git "update-ref" (concat "refs/remotes/origin/" b) "HEAD"))
    (xygit-tests--open)
    (with-xygit-tests-prompts (asked "origin/foo" "topic")
      (ed::xygit-branch-menu)
      (xygit-tests--wait)
      (let ((made (xygit-tests--git "for-each-ref" "--format=%(HEAD)%(refname:short) %(upstream:short)"
				    "refs/heads/foo")))
	(ed::xygit-branch-menu)
	(xygit-tests--wait)
	(list (mapcar #'third (reverse asked)) made
	      (xygit-tests--git "symbolic-ref" "--short" "HEAD")))))
  => ((("topic" "origin/foo") ("main" "topic")) "*foo origin/foo" "topic"))

(deftest xygit-checkout-default ()
  "初期値は、カーソルのところのブランチか、直前にいたブランチ。ブランチのないコミットにはしない"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "one" '("a" "a\n"))
    (xygit-tests--git "branch" "old")
    (xygit-tests--commit "two" '("a" "b\n"))
    (xygit-tests--commit "three" '("a" "c\n"))
    (xygit-tests--git "remote" "add" "origin" ".")
    (xygit-tests--git "update-ref" "refs/remotes/origin/main" "HEAD")
    (xygit-tests--open)
    (let ((repo ed::xygit-repo)
	  (result nil))
      (flet ((defaults (&optional line)
	       (if line (xygit-tests--goto line) (goto-char (point-min)))
	       (let ((commit (ed::xygit-commit-at-point)))
		 (with-xygit-tests-prompts (asked "old" "old")
		   (ed::xygit-read-checkout repo commit)
		   (ed::xygit-read-local-branch repo commit)
		   (push (mapcar #'second (reverse asked)) result)
		   (third (second asked))))))
	(let ((candidates (defaults)))
	  (defaults " one")
	  (xygit-tests--git "checkout" "-q" "-b" "prev")
	  (xygit-tests--git "checkout" "-q" "-b" "gone")
	  (xygit-tests--git "checkout" "-q" "main")
	  (xygit-tests--git "branch" "-D" "gone")
	  (xygit-tests--git "checkout" "-q" "--detach")
	  (xygit-tests--git "checkout" "-q" "main")
	  (defaults)
	  (defaults " two")
	  (xygit-tests--git "branch" "-D" "prev")
	  ;; 送ってあるだけの、いまのブランチのコミット
	  (defaults " three")
	  (list candidates (nreverse result))))))
  => (("old" "origin/main") (("" "") ("old" "old") ("prev" "") ("prev" "") ("" ""))))

(deftest xygit-rename-other-branch ()
  "いまのもの以外のブランチの名前も変えられる。すでにある名前にはしない"
  (with-xygit-tests-repo (:keys '(#\m #\m))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "branch" "topic")
    (xygit-tests--open)
    (with-xygit-tests-prompts (asked "topic" "main" "topic" "new")
      (let ((taken (handler-case (progn (ed::xygit-branch-menu) :ok) (error () :error))))
	(ed::xygit-branch-menu)
	(xygit-tests--wait)
	(list taken (mapcar #'second (reverse asked))
	      (xygit-tests--git "for-each-ref" "--format=%(HEAD)%(refname:short)" "refs/heads")))))
  => (:error ("main" "topic" "main" "topic") "*main
 new"))

(deftest xygit-rejects-bad-refs ()
  "オプションと間違えられる名前は使わない"
  (mapcar #'(lambda (n) (handler-case (ed::xygit-check-ref n) (error () :error)))
	  '("main" "--force" "" "a b" nil "feature/#1-日本"))
  => ("main" :error :error :error :error "feature/#1-日本"))

(deftest xygit-push-and-pull ()
  (with-xygit-tests-repo ()
    (let ((remote (string-right-trim "/" (make-temp-file-name nil nil nil t))))
      (unwind-protect
	  (progn
	    (xygit-tests--commit "1" '("a" "a\n"))
	    (xygit-tests--git "init" "-q" "--bare" remote)
	    (xygit-tests--git "remote" "add" "origin" remote)
	    (xygit-tests--open)
	    (ed::xygit-push ed::xygit-repo)
	    (xygit-tests--wait)
	    (let ((pushed (xygit-tests--git "rev-parse" "--abbrev-ref" "@{upstream}")))
	      (xygit-tests--commit "2" '("a" "b\n"))
	      (ed::xygit-refresh)
	      (let ((ahead (and (string-match "まだ送っていないコミット (1)" (xygit-tests--view)) t)))
		(ed::xygit-push ed::xygit-repo)
		(xygit-tests--wait)
		(xygit-tests--git "reset" "-q" "--hard" "HEAD^")
		(ed::xygit-refresh)
		(let ((behind (and (string-match "まだ取り込んでいないコミット (1)" (xygit-tests--view)) t)))
		  (setq keys '(#\p))
		  (ed::xygit-pull-menu)
		  (xygit-tests--wait)
		  (list pushed ahead behind (xygit-tests--git "log" "--format=%s"))))))
	(xygit-tests--delete-tree remote))))
  => ("origin/main" t t "2
1"))

(deftest xygit-merge-conflict ()
  "競合を表示し、解決してコミットするまで"
  (with-xygit-tests-repo (:keys '(#\m) :ref '("topic"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "checkout" "-q" "-b" "topic")
    (xygit-tests--commit "t" '("a" "topic\n"))
    (xygit-tests--git "checkout" "-q" "main")
    (xygit-tests--commit "m" '("a" "main\n"))
    (xygit-tests--open)
    (ed::xygit-merge-menu)
    (xygit-tests--wait)
    (let ((view (xygit-tests--view)))
      (xygit-tests--write "a" "both\n")
      (xygit-tests--goto "競合 a")
      (ed::xygit-stage)
      (ed::xygit-commit-start ed::xygit-repo)
      (let ((text (ed::xygit-commit-message-text)))
	(ed::xygit-commit-finish)
	(xygit-tests--wait)
	(list (and (string-match "途中:     マージ" view) (string-match "競合しているファイル (1)" view) t)
	      text (xygit-tests--git "log" "--format=%s %p" "-1" "--no-abbrev-commit" "--format=%s")
	      (xygit-tests--git "status" "--short")))))
  => (t "Merge branch 'topic'
" "Merge branch 'topic'" ""))

(defun xygit-tests--repo ()
  "画面から開いたときと同じ、手元のリポジトリの xygit-repo。"
  (ed::make-xygit-repo :kind :local :root *xygit-tests-dir* :git-dir (xygit-tests--path ".git")))

(defun xygit-tests--rebase (todo)
  "TODO の内容で、最初のコミットから対話的なリベースをする。途中で止まってもよい。"
  (xygit-tests--write ".git/xygit-tests-todo" todo)
  (let ((ed::*xygit-environment* (cons '("GIT_SEQUENCE_EDITOR" . "cp .git/xygit-tests-todo")
				       (remove "GIT_SEQUENCE_EDITOR" ed::*xygit-environment*
					       :key #'car :test #'string=))))
    (ed::xygit-run (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)
		   '("rebase" "-i" "--root"))))

(defun xygit-tests--operation (&optional (repo (xygit-tests--repo)))
  "途中の操作の名前。なければ nil。"
  (let ((s (ed::xygit-operation repo)))
    (and s (subseq s 0 (position #\SPC s)))))

(defun xygit-tests--with-rebase-folders (fn)
  "リベースなどの状態のフォルダを順に作り、それぞれで FN を呼んだ値のリストを返す。"
  (flet ((folder (name) (create-directory (xygit-tests--path name))))
    (list (funcall fn)
	  (progn (folder ".git/rebase-apply") (funcall fn))
	  ;; git am
	  (progn (xygit-tests--write ".git/rebase-apply/applying" "") (funcall fn))
	  (progn (folder ".git/rebase-merge") (funcall fn)))))

(deftest xygit-operation-folders ()
  "リベースの途中かどうかを、フォルダで調べる。git am の途中はリベースとみなさない"
  (with-xygit-tests-repo ()
    (xygit-tests--with-rebase-folders #'xygit-tests--operation))
  => (nil "リベース" nil "リベース"))

(deftest xygit-operation-folders-remote ()
  "離れたところでの調べ方も、同じ結果になる。空白のある作業ツリーでも調べられる"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "worktree" "add" "-q" "-b" "topic" "w t")
    (let ((repo (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*))
	  (tree (ed::make-xygit-repo :kind :local :root (xygit-tests--path "w t"))))
      (list (xygit-tests--with-rebase-folders #'(lambda () (xygit-tests--operation repo)))
	    (xygit-tests--operation tree)
	    (progn
	      (create-directory
	       (concat (xygit-tests--git "-C" "w t" "rev-parse" "--absolute-git-dir") "/rebase-merge"))
	      (xygit-tests--operation tree)))))
  => ((nil "リベース" nil "リベース") nil "リベース"))

(deftest xygit-operation-stopped-rebase ()
  "break や exec の失敗で止まったリベースも、途中とみなす。r r で続けて終われば、みなさない"
  (with-xygit-tests-repo (:keys '(#\r))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--commit "2" '("a" "b\n"))
    (let* ((first (xygit-tests--git "rev-parse" "HEAD~1"))
	   (second (xygit-tests--git "rev-parse" "HEAD"))
	   (stopped (mapcar #'(lambda (stop)
				(xygit-tests--rebase (format nil stop first second))
				(prog1 (xygit-tests--operation)
				  (xygit-tests--git "rebase" "--abort")))
			    '("pick ~A\nexec false\npick ~A\n" "edit ~A\npick ~A\n"))))
      (xygit-tests--rebase (format nil "pick ~A\nbreak\npick ~A\n" first second))
      (xygit-tests--open)
      (let ((view (and (string-match "途中:     リベース" (xygit-tests--view)) t)))
	(ed::xygit-rebase-menu)
	(xygit-tests--wait)
	(list stopped view (xygit-tests--operation)
	      (string= second (xygit-tests--git "rev-parse" "main"))))))
  => (("リベース" "リベース") t nil t))

(deftest xygit-cherry-pick-while-rebasing ()
  "リベースを止めている間に、チェリーピックを始められる。競合したら、そちらの途中とみなす"
  (with-xygit-tests-repo (:keys '(#\A #\A))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "branch" "topic")
    (xygit-tests--commit "2" '("a" "b\n"))
    (xygit-tests--git "checkout" "-q" "topic")
    (xygit-tests--commit "new" '("n" "n\n"))
    (xygit-tests--commit "conflict" '("a" "c\n"))
    (xygit-tests--git "checkout" "-q" "main")
    (create-directory (xygit-tests--path ".git/rebase-merge"))
    (xygit-tests--open)
    (ed::xygit-show-log ed::xygit-repo "log" '("topic"))
    (let ((log (selected-buffer)))
      (flet ((pick (subject)
	       (set-buffer log)
	       (xygit-tests--goto subject)
	       (ed::xygit-cherry-pick-menu)
	       (xygit-tests--wait)
	       (list (xygit-tests--git "log" "-1" "--format=%s") (xygit-tests--operation))))
	(list (pick " new") (pick " conflict")))))
  => (("new" "リベース") ("new" "チェリーピック")))

(deftest xygit-stash ()
  (with-xygit-tests-repo (:keys '(#\u #\p) :read '("しまう"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "b\n")
    (xygit-tests--write "new" "n\n")
    (xygit-tests--open)
    (ed::xygit-stash-menu)
    (xygit-tests--wait)
    (let ((s (xygit-tests--git "status" "--short"))
	  (l (xygit-tests--git "stash" "list" "--format=%gs")))
      (ed::xygit-stash-menu)
      (xygit-tests--wait)
      (list s l (xygit-tests--git "status" "--short") (xygit-tests--git "stash" "list"))))
  => ("" "On main: しまう" " M a
?? new" ""))

(defun xygit-tests--stash (text content)
  (xygit-tests--write "a" content)
  (xygit-tests--git "stash" "push" "-q" "-m" text))

(deftest xygit-stash-list-view ()
  "一覧から中身を開いて戻り、消すと番号がずれた一覧に更新する"
  (with-xygit-tests-repo (:keys '(#\l))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--stash "one" "1\n")
    (xygit-tests--stash "two" "2\n")
    (xygit-tests--open)
    (let ((status (selected-buffer)))
      (ed::xygit-stash-menu)
      (let* ((list (selected-buffer))
	     (view (xygit-tests--view))
	     (shown (progn
		      (xygit-tests--goto "one")
		      (ed::xygit-visit)
		      (prog1 (xygit-tests--view) (ed::xygit-quit))))
	     (back (eq (selected-buffer) list)))
	(xygit-tests--goto "two")
	(ed::xygit-discard)
	(let ((after (xygit-tests--view)))
	  (ed::xygit-quit)
	  (list (and (string-match "^stash@{0} [0-9]+-[0-9]+-[0-9]+ On main: two\nstash@{1} [0-9-]+ On main: one\n" view) t)
		(and (string-match "スタッシュ stash@{1}" shown) t)
		back
		(and (string-match "スタッシュ (1)\n\nstash@{0} [0-9-]+ On main: one\n" after) t)
		(string-match "two" after)
		(eq (selected-buffer) status)
		(xygit-tests--git "stash" "list" "--format=%gs"))))))
  => (t t t t nil t "On main: one"))

(deftest xygit-stash-show ()
  "1 つなら選ばずに開き、複数なら選ぶ。番号がずれても、開いたものを表示し続ける"
  (with-xygit-tests-repo (:keys '(#\v #\v #\v))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--open)
    (let ((status (selected-buffer))
	  (none (handler-case (ed::xygit-stash-menu) (error () :error))))
      (flet ((shown ()
	       (let ((view (xygit-tests--view)))
		 (list (and (string-match "^a  \\+1 -1" view) t)
		       (and (string-match "追跡していなかったファイル:\n  新 規\n" view) t)))))
	(xygit-tests--write "a" "x\n")
	(xygit-tests--write "新 規" "n\n")
	(xygit-tests--git "stash" "push" "-q" "-u" "-m" "one")
	(with-xygit-tests-prompts (asked "stash@{1} On main: one")
	  (goto-char (point-min))
	  (ed::xygit-stash-menu)
	  (let ((single (cons (length asked) (shown))))
	    (xygit-tests--stash "two" "2\n")
	    (set-buffer status)
	    (goto-char (point-min))
	    (ed::xygit-stash-menu)
	    (let ((chosen (shown)))
	      (xygit-tests--git "stash" "drop" "-q" "stash@{0}")
	      (ed::xygit-refresh)
	      (list none single (cdar asked) chosen (shown))))))))
  => (:error (0 t t) ("stash@{0} On main: two" ("stash@{0} On main: two" "stash@{1} On main: one"))
      (t t) (t t)))

(deftest xygit-reset-hard-keeps-backup ()
  (with-xygit-tests-repo (:keys '(#\h) :ref '("HEAD"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--write "a" "x\n")
    (xygit-tests--open)
    (ed::xygit-reset-menu)
    (list (xygit-tests--read "a")
	  (save-excursion (set-buffer ed::*xygit-process-buffer*)
			  (goto-char (point-max))
			  (and (scan-buffer "捨てる前の変更の控え" :reverse t) t))))
  => ("a
" t))

(deftest xygit-cherry-pick-and-revert ()
  (with-xygit-tests-repo (:keys '(#\A #\V))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "checkout" "-q" "-b" "topic")
    (xygit-tests--commit "ほしい" '("b" "b\n"))
    (xygit-tests--git "checkout" "-q" "main")
    (xygit-tests--open)
    (ed::xygit-show-log ed::xygit-repo "log" '("topic"))
    (xygit-tests--goto "ほしい")
    (ed::xygit-cherry-pick-menu)
    (xygit-tests--wait)
    (let ((picked (xygit-tests--git "log" "--format=%s")))
      (ed::xygit-show-log ed::xygit-repo "log" '("HEAD"))
      (xygit-tests--goto "ほしい")
      (ed::xygit-revert-menu)
      (xygit-tests--wait)
      (list picked (xygit-tests--git "log" "-1" "--format=%s") (xygit-tests--git "ls-files"))))
  => ("ほしい
1" "Revert \"ほしい\"" "a"))

(deftest xygit-rebase-conflict-and-abort ()
  (with-xygit-tests-repo (:keys '(#\e #\a) :ref '("main"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "checkout" "-q" "-b" "topic")
    (xygit-tests--commit "t" '("a" "topic\n"))
    (xygit-tests--git "checkout" "-q" "main")
    (xygit-tests--commit "m" '("a" "main\n"))
    (xygit-tests--git "checkout" "-q" "topic")
    (xygit-tests--open)
    (ed::xygit-rebase-menu)
    (xygit-tests--wait)
    (let ((during (and (string-match "途中:     リベース" (xygit-tests--view)) t)))
      (ed::xygit-rebase-menu)
      (xygit-tests--wait)
      (list during (xygit-tests--git "log" "--format=%s") (xygit-tests--read "a"))))
  => (t "t
1" "topic
"))

;;; 競合の解決

(defun xygit-tests--conflict ()
  "a (両方が変更)、b (こちらが変更、相手が削除)、c (こちらが削除、相手が変更) が競合した状態にする。
a には、競合していない相手の変更もある。"
  (xygit-tests--commit "1" (list "a" (xygit-tests--numbers 1 20)) '("b" "b\n") '("c" "c\n"))
  (xygit-tests--git "checkout" "-q" "-b" "topic")
  (delete-file (xygit-tests--path "b"))
  (xygit-tests--commit "topic の件名" '("c" "topic\n")
		       (list "a" (xygit-tests--numbers 1 20 '(3 "topic\n") '(18 "t18\n"))))
  (xygit-tests--git "checkout" "-q" "main")
  (delete-file (xygit-tests--path "c"))
  (xygit-tests--commit "main の件名" '("b" "main\n")
		       (list "a" (xygit-tests--numbers 1 20 '(3 "main\n"))))
  (handler-case (xygit-tests--git "merge" "topic") (error () nil)))

(deftest xygit-adopt-ours ()
  "見出しの上で、すべてを「こちら」にする。こちらで削除したファイルは削除する"
  (with-xygit-tests-repo (:keys '(#\o))
    (xygit-tests--conflict)
    (xygit-tests--open)
    (xygit-tests--goto "競合しているファイル")
    (ed::xygit-conflict-menu)
    (list (string= (xygit-tests--read "a") (xygit-tests--numbers 1 20 '(3 "main\n")))
	  (xygit-tests--read "b")
	  (file-exist-p (xygit-tests--path "c"))
	  (xygit-tests--git "ls-files" "-u")
	  (xygit-tests--git "status" "--short")))
  => (t "main
" nil "" ""))

(deftest xygit-adopt-theirs ()
  "カーソルのところのファイルだけを「相手」にする"
  (with-xygit-tests-repo (:keys '(#\t #\t))
    (xygit-tests--conflict)
    (xygit-tests--open)
    (xygit-tests--goto "競合 a")
    (ed::xygit-conflict-menu)
    (let ((status (xygit-tests--git "status" "--short")))
      (xygit-tests--goto "(相手が削除) b")
      (ed::xygit-conflict-menu)
      (list (string= (xygit-tests--read "a")
		     (xygit-tests--numbers 1 20 '(3 "topic\n") '(18 "t18\n")))
	    status (file-exist-p (xygit-tests--path "b"))
	    (xygit-tests--git "status" "--short"))))
  => (t "M  a
UD b
DU c" nil "M  a
D  b
DU c"))

(deftest xygit-adopt-declined-or-modified ()
  "確認で「いいえ」のときと、保存していない変更があるときは、何も変えない"
  (with-xygit-tests-repo (:yes nil :keys '(#\o #\o))
    (xygit-tests--conflict)
    (let ((before (xygit-tests--read "a")))
      (xygit-tests--open)
      (xygit-tests--goto "競合 a")
      (let ((declined (handler-case (ed::xygit-conflict-menu) (quit () :quit)))
	    (status (selected-buffer)))
	(find-file (xygit-tests--path "a"))
	(insert "x")
	(set-buffer status)
	(list declined
	      (handler-case (ed::xygit-conflict-menu) (error () :error))
	      (handler-case (ed::xygit-stage) (error () :error))
	      (string= before (xygit-tests--read "a"))
	      (xygit-tests--git "status" "--short" "a")))))
  => (:quit :error :error t "UU a"))

(deftest xygit-conflict-sides ()
  "リベースでは、移す先が「こちら」、自分のコミットが「相手」になる"
  (with-xygit-tests-repo ()
    (xygit-tests--conflict)
    (flet ((sides ()
	     (mapcar #'(lambda (s) (substitute-string s "[0-9a-f]\\{7,\\} " ""))
		     (ed::xygit-conflict-sides
		      (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)))))
      (let ((merge (sides)))
	(xygit-tests--git "merge" "--abort")
	(xygit-tests--git "checkout" "-q" "topic")
	(handler-case (xygit-tests--git "rebase" "main") (error () nil))
	(list merge (sides)))))
  => (("main: main の件名" "topic の件名")
      ("移す先: main の件名" "移しているコミット: topic の件名")))

(deftest xygit-stage-warns-of-markers ()
  "印が残っていれば警告し、なければ普通の確認をする"
  (with-xygit-tests-repo ()
    (let ((asked nil))
      (with-fake-functions
	  ((yes-or-no-p (fmt &rest args) (push (apply #'format nil fmt args) asked) nil))
	(xygit-tests--conflict)
	(xygit-tests--open)
	(xygit-tests--goto "競合しているファイル")
	(handler-case (ed::xygit-stage) (quit () nil))
	(xygit-tests--write "a" "=======\n<<<<<<<<<< x\n")
	(handler-case (ed::xygit-stage) (quit () nil)))
      (list (and (string-match "印.*残っています" (second asked)) t)
	    (and (string-match "\n  a$" (second asked)) t)
	    (string-match "\n  b" (second asked))
	    (and (string-match "解決したものとして" (first asked)) t)
	    (xygit-tests--git "status" "--short" "a"))))
  => (t t nil t "UU a"))

(deftest xygit-stage-with-markers-when-confirmed ()
  (with-xygit-tests-repo ()
    (xygit-tests--conflict)
    (xygit-tests--open)
    (xygit-tests--goto "競合 a")
    (ed::xygit-stage)
    (xygit-tests--git "status" "--short" "a"))
  => "M  a")

(deftest xygit-discard-conflict ()
  "競合しているファイルの上の k は、何も変えずに e を案内する"
  (with-xygit-tests-repo ()
    (xygit-tests--conflict)
    (xygit-tests--open)
    (xygit-tests--goto "競合 a")
    (list (handler-case (ed::xygit-discard)
	    (error (c) (and (string-match "e で解決" (format nil "~A" c)) t)))
	  (xygit-tests--git "status" "--short" "a")))
  => (t "UU a"))

(deftest xygit-visit-conflict ()
  "競合しているファイルを開くと、最初の競合へ移り、C-c ^ のキーが使える"
  (with-xygit-tests-repo ()
    (xygit-tests--conflict)
    (xygit-tests--open)
    (xygit-tests--goto "競合 a")
    (ed::xygit-visit)
    (let ((line (current-line-number)))
      (list line ed::xygit-conflict-mode
	    (lookup-keymap (car (minor-mode-map)) '(#\C-c #\^ #\o))
	    (progn (ed::xygit-keep-theirs) (save-buffer)
		   (string= (xygit-tests--read "a")
			    (xygit-tests--numbers 1 20 '(3 "topic\n") '(18 "t18\n")))))))
  => (3 t ed::xygit-keep-ours t))

(defmacro xygit-tests--with-text ((text line) &body body)
  "TEXT を入れたバッファの LINE 行目で BODY を実行し、(値 内容 行) を返す。"
  `(save-excursion
     (let ((buffer (create-new-buffer "*xygit-tests*")))
       (unwind-protect
	   (progn
	     (set-buffer buffer)
	     (insert ,text)
	     (goto-line ,line)
	     (let ((value (handler-case (progn ,@body) (error () :error))))
	       (list value (buffer-substring (point-min) (point-max)) (current-line-number))))
	 (set-buffer-modified-p nil buffer)
	 (delete-buffer buffer)))))

(defvar *xygit-tests-conflicts*
  "1
<<<<<<< HEAD
a
||||||| base
o
=======
b
>>>>>>> topic
2
<<<<<<< HEAD
=======
c
>>>>>>> topic")

(deftest xygit-keep ()
  "こちら、相手、両方を残す。元の内容 (|||||||) は残さない。印の行の上でも使える"
  (flet ((keep (side line)
	   (second (xygit-tests--with-text (*xygit-tests-conflicts* line)
		     (ed::xygit-keep side)))))
    (let ((rest "2\n<<<<<<< HEAD\n=======\nc\n>>>>>>> topic")
	  (first (subseq *xygit-tests-conflicts* 0 (string-match "2\n" *xygit-tests-conflicts*))))
      (list (string= (keep :ours 2) (concat "1\na\n" rest))
	    (string= (keep :theirs 5) (concat "1\nb\n" rest))
	    (string= (keep :both 8) (concat "1\na\nb\n" rest))
	    (string= (keep :ours 10) (concat first "2\n"))
	    (string= (keep :theirs 13) (concat first "2\nc\n")))))
  => (t t t t t))

(deftest xygit-keep-outside ()
  "競合の外、閉じていない競合、区切りが分からない競合では、何も変えない"
  (flet ((unchanged (text line)
	   (let ((r (xygit-tests--with-text (text line) (ed::xygit-keep :ours))))
	     (and (eq (first r) :error) (string= (second r) text)))))
    (list (unchanged *xygit-tests-conflicts* 1)
	  (unchanged *xygit-tests-conflicts* 9)
	  (unchanged "<<<<<<< a\nx\n=======\ny\n" 2)
	  (unchanged "<<<<<<< a\nx\n<<<<<<< a\nx\n=======\ny\n>>>>>>> b\n" 2)
	  (unchanged "<<<<<<< a\nT\n=======\nx\n=======\ny\n>>>>>>> b\n" 2)))
  => (t t t t t))

(deftest xygit-move-between-conflicts ()
  "次・前の競合へ移る。端ではエラーにして、動かない。最後の値は、競合の数"
  (first (xygit-tests--with-text (*xygit-tests-conflicts* 1)
	   (flet ((move (fn)
		    (list (handler-case (progn (funcall fn) t) (error () nil))
			  (current-line-number))))
	     (list (move 'ed::xygit-next-conflict)
		   (move 'ed::xygit-next-conflict)
		   (move 'ed::xygit-next-conflict)
		   (progn (forward-line 1) (move 'ed::xygit-previous-conflict))
		   (move 'ed::xygit-previous-conflict)
		   (move 'ed::xygit-previous-conflict)
		   (ed::xygit-count-conflicts)))))
  => ((t 2) (t 10) (nil 10) (t 10) (t 2) (nil 2) 2))

;;; 過去のコミットに混ぜる

(defun xygit-tests--fixup (string)
  "STRING のある行のコミットに混ぜて、終わるまで待つ。"
  (xygit-tests--goto string)
  (ed::xygit-commit-menu)
  (xygit-tests--wait))

(defun xygit-tests--error (fn)
  (handler-case (progn (funcall fn) :no-error)
    (error (c) (format nil "~A" c))
    (quit () :quit)))

(deftest xygit-fixup ()
  "途中のコミットに混ぜる。件名が同じほかのコミットには混ざらず、ステージしていない変更は残る"
  (with-xygit-tests-repo (:keys '(#\f))
    (xygit-tests--commit "0" '("a" "0\n") '("z" "z\n"))
    (xygit-tests--commit "同じ" '("b" "b\n"))
    (xygit-tests--commit "目印" '("c" "c\n"))
    (xygit-tests--commit "同じ" '("d" "d\n"))
    (let ((target (xygit-tests--git "rev-parse" "--short" "HEAD~2")))
      (xygit-tests--write "b" "fixed\n")
      (xygit-tests--git "add" "b")
      (xygit-tests--write "z" "unstaged\n")
      (xygit-tests--open)
      (xygit-tests--fixup (concat target " 同じ"))
      (list (xygit-tests--git "log" "--format=%s")
	    (xygit-tests--git "show" "HEAD~2:b")
	    (xygit-tests--git "show" "--format=" "--name-only" "HEAD")
	    (xygit-tests--git "status" "--short")
	    (xygit-tests--git "stash" "list"))))
  => ("同じ
目印
同じ
0" "fixed" "d" " M z" ""))

(deftest xygit-fixup-root-and-head ()
  "最初のコミットと、直前のコミットに混ぜる。ステージしていなければ、確認してすべて混ぜる"
  (with-xygit-tests-repo (:keys '(#\f #\f))
    (xygit-tests--commit "最初" '("a" "a\n"))
    (xygit-tests--commit "最後" '("b" "b\n"))
    (xygit-tests--write "a" "a2\n")
    (xygit-tests--open)
    (xygit-tests--fixup "最初")
    (let ((root (xygit-tests--git "show" "HEAD^:a")))
      (xygit-tests--write "b" "b2\n")
      (ed::xygit-refresh)
      (goto-char (point-max))
      (scan-buffer "最近のコミット" :reverse t)
      (forward-line 1)
      (ed::xygit-commit-menu)
      (xygit-tests--wait)
      (list root (xygit-tests--git "show" "HEAD:b") (xygit-tests--git "log" "--format=%s")
	    (xygit-tests--git "status" "--short"))))
  => ("a2" "b2" "最後
最初" ""))

(deftest xygit-fixup-conflict ()
  "混ぜる途中で競合したら、解決して続けられる"
  (with-xygit-tests-repo (:keys '(#\f #\t #\r))
    (xygit-tests--commit "0" '("x" "x\n"))
    (xygit-tests--commit "one" '("a" "one\n"))
    (xygit-tests--commit "two" '("a" "two\n"))
    (xygit-tests--write "a" "three\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--open)
    (xygit-tests--fixup " one")
    (let ((during (and (string-match "途中:     リベース" (xygit-tests--view)) t)))
      (xygit-tests--goto "競合 a")
      (ed::xygit-conflict-menu)
      (ed::xygit-rebase-menu)
      (xygit-tests--wait)
      (list during
	    (xygit-tests--git "show" "HEAD:a")
	    ;; one に three を混ぜたあと、two でもう一度競合する
	    (and (string-match "競合 a" (xygit-tests--view)) t))))
  => (t "three" t))

(deftest xygit-fixup-refused ()
  "混ぜられないときは、何も変えない"
  (with-xygit-tests-repo ()
    (let ((repo (xygit-tests--repo)))
      (flet ((try (commit)
	       (xygit-tests--error #'(lambda () (ed::xygit-commit-fixup repo commit)))))
	(xygit-tests--commit "1" '("a" "a\n"))
	(let ((nothing (try "HEAD")))
	  (xygit-tests--git "checkout" "-q" "-b" "topic")
	  (xygit-tests--commit "t" '("t" "t\n"))
	  (xygit-tests--git "checkout" "-q" "main")
	  (xygit-tests--commit "m" '("m" "m\n"))
	  (xygit-tests--write "a" "x\n")
	  (xygit-tests--git "add" "a")
	  (let ((other (try "topic"))
		(none (try nil)))
	    (xygit-tests--git "stash" "-q")
	    (xygit-tests--git "merge" "-q" "--no-edit" "topic")
	    (xygit-tests--git "stash" "pop" "-q" "--index")
	    (let ((merge (try "HEAD~1")) (head (try "HEAD")))
	      (list (and (string-match "変更がありません" nothing) t)
		    (and (string-match "いまのブランチにありません" other) t)
		    (and (string-match "コミットの行" none) t)
		    (and (string-match "マージコミット" merge) t)
		    (and (string-match "マージコミット" head) t)
		    (xygit-tests--git "log" "--format=%s" "--first-parent")
		    (xygit-tests--git "status" "--short"))))))))
  => (t t t t t "Merge branch 'topic'
m
1" "M  a"))

(deftest xygit-fixup-confirmation ()
  "送ったコミットなら先に確認する。残っている fixup! も一緒に混ざることを知らせる"
  (with-xygit-tests-repo ()
    (let ((repo (xygit-tests--repo))
	  (asked nil) (answers (list t nil nil)))
      (xygit-tests--commit "1" '("a" "a\n"))
      (xygit-tests--git "update-ref" "refs/remotes/origin/main" "HEAD")
      (xygit-tests--commit "2" '("b" "b\n"))
      (xygit-tests--commit "fixup! 2" '("b" "b2\n"))
      (xygit-tests--write "a" "x\n")
      (xygit-tests--git "add" "a")
      (with-fake-functions
	  ((yes-or-no-p (fmt &rest args)
	     (push (apply #'format nil fmt args) asked)
	     (pop answers)))
	(let ((results (list (xygit-tests--error #'(lambda () (ed::xygit-commit-fixup repo "HEAD~2")))
			     (xygit-tests--error #'(lambda () (ed::xygit-commit-fixup repo "HEAD~2"))))))
	  (list results
		(length asked)
		(and (string-match "origin/main に送って" (first asked)) t)
		(and (string-match "新しい 2 個のコミット" (second asked)) t)
		(and (string-match "fixup! 2" (second asked)) t)
		(xygit-tests--git "log" "--format=%s")
		(xygit-tests--git "status" "--short"))))))
  => ((:quit :quit) 3 t t t "fixup! 2
2
1" "M  a"))

;;; 対話的なリベース

(defun xygit-tests--plan-open (string)
  "最近のコミットの STRING のある行から、対話的なリベースの画面を開く。keys の先頭は i にしておく。"
  (xygit-tests--open)
  (xygit-tests--goto "最近のコミット")
  (scan-buffer string)
  (ed::xygit-rebase-menu))

(defun xygit-tests--plan (&rest keys)
  "リベースの画面で、KEYS ((件名 関数 [メッセージ]) ...) を順に実行する。"
  (dolist (k keys)
    (xygit-tests--goto (concat "  " (first k)))
    (funcall (second k))
    (when (third k)
      (erase-buffer (selected-buffer))
      (insert (third k))
      (ed::xygit-rebase-message-finish))))

(defun xygit-tests--plan-rows ()
  "リベースの画面の、コミットの行のリスト。ハッシュは除く。"
  (mapcar #'(lambda (l) (substitute-string l " +[0-9a-f]+  " " "))
	  (remove-if-not #'(lambda (l) (string-match "^[^ ]+ +[0-9a-f]+  " l))
			 (split-string (xygit-tests--view) #\LFD))))

(defun xygit-tests--log ()
  "メッセージを新しい順に / で区切って返す。"
  (substitute-string (substitute-string (xygit-tests--git "log" "--format=%B/") "\n+/" "/") "/\n" "/"))

(deftest xygit-rebase-interactive ()
  "並べ替え、書き直し、まとめ、混ぜ、捨てる。# の行も残り、選んだ前のコミットは変わらない"
  (with-xygit-tests-repo (:keys '(#\i))
    (dolist (n '("zero" "one" "two" "three" "four" "five"))
      (xygit-tests--commit (concat n "\n\n#" n) (list n "x\n")))
    (let ((zero (xygit-tests--git "rev-parse" "HEAD~5")) rows question)
      (xygit-tests--plan-open " one")
      (xygit-tests--plan '("five" ed::xygit-rebase-move-up)
			 '("five" ed::xygit-rebase-reword "新しい五\n\n#5 を残す  \n\n")
			 '("two" ed::xygit-rebase-squash)
			 '("three" ed::xygit-rebase-fixup)
			 '("four" ed::xygit-rebase-drop))
      (setq rows (xygit-tests--plan-rows))
      (with-fake-functions
	  ((yes-or-no-p (fmt &rest args) (setq question (apply #'format nil fmt args)) t))
	(ed::xygit-rebase-start))
      (xygit-tests--wait)
      (list rows (substitute-string question "  [0-9a-f]+ " "  HASH ") (xygit-tests--log)
	    (string= zero (xygit-tests--git "rev-parse" "HEAD~2"))
	    (xygit-tests--git "ls-files") (xygit-tests--git "status" "--short" "-b")
	    ed::xygit-view (ed::xygit-rebase-buffer ed::xygit-repo)
	    (file-exist-p (xygit-tests--path ".git/xygit-rebase"))
	    (file-exist-p (xygit-tests--path ".git/rebase-merge")))))
  => (("使う one" "まとめる two" "混ぜる three" "書き直す five  → 「新しい五」" "捨てる four")
      "main をリベースしますか?

2 個のコミットを作り直します。
メッセージを書き直す: 1 個
上のコミットに混ぜる: 2 個
捨てる: 1 個

  HASH four"
      "新しい五

#5 を残す/one

#one

two

#two/zero

#zero/" t "five
one
three
two
zero" "## main" :status nil nil nil))

(deftest xygit-rebase-squash-message ()
  "まとめたメッセージを直せる。組み合わせを変えると、使わずに作り直す"
  (with-xygit-tests-repo (:keys '(#\i))
    (dolist (n '("zero" "one" "two" "three"))
      (xygit-tests--commit n (list n "x\n")))
    (xygit-tests--plan-open " one")
    (xygit-tests--plan '("two" ed::xygit-rebase-squash) '("two" ed::xygit-rebase-reword "まとめ"))
    (let ((custom (xygit-tests--plan-rows)) added)
      (xygit-tests--plan '("three" ed::xygit-rebase-squash))
      (setq added (xygit-tests--plan-rows))
      (xygit-tests--plan '("three" ed::xygit-rebase-pick))
      (let ((back (equal custom (xygit-tests--plan-rows))))
	(xygit-tests--plan '("three" ed::xygit-rebase-squash) '("three" ed::xygit-rebase-reword "全部"))
	(ed::xygit-rebase-start)
	(xygit-tests--wait)
	(list custom added back (xygit-tests--log)))))
  => (("使う one" "まとめる two  → 「まとめ」" "使う three")
      ("使う one" "まとめる two" "まとめる three") t "全部/zero/"))

(deftest xygit-rebase-from-root ()
  "最初のコミットから直せる。送ってあるコミットなら、先に確認する"
  (with-xygit-tests-repo (:keys '(#\i))
    (xygit-tests--commit "one" '("a" "a\n"))
    (xygit-tests--git "update-ref" "refs/remotes/origin/main" "HEAD")
    (xygit-tests--commit "two" '("b" "b\n"))
    (xygit-tests--plan-open " one")
    (xygit-tests--plan '("one" ed::xygit-rebase-reword "first"))
    (let ((asked nil))
      (with-fake-functions
	  ((yes-or-no-p (fmt &rest args) (push (apply #'format nil fmt args) asked) t))
	(ed::xygit-rebase-start))
      (xygit-tests--wait)
      (list (length asked) (and (string-match "origin/main に送って" (second asked)) t) (xygit-tests--log))))
  => (2 t "two/first/"))

(deftest xygit-rebase-interactive-conflict ()
  "競合したら、r r で続けると決めたメッセージになり、r s で飛ばしてもほかのメッセージは変わらない"
  (with-xygit-tests-repo (:keys '(#\i #\r #\i #\s))
    (flet ((try (resolve)
	     (xygit-tests--plan-open " base")
	     (xygit-tests--plan '("one" ed::xygit-rebase-drop) '("two" ed::xygit-rebase-reword "二\n\n#2"))
	     (ed::xygit-rebase-start)
	     (xygit-tests--wait)
	     (let ((during (and (string-match "途中:     リベース" (xygit-tests--view)) t)))
	       (when resolve
		 (xygit-tests--write "a" "two\n")
		 (xygit-tests--git "add" "a"))
	       (ed::xygit-rebase-menu)
	       (xygit-tests--wait)
	       (list during (xygit-tests--log) (xygit-tests--operation)))))
      (xygit-tests--commit "zero" '("z" "z\n"))
      (xygit-tests--commit "base" '("a" "base\n"))
      (xygit-tests--commit "one" '("a" "one\n"))
      (xygit-tests--commit "two" '("a" "two\n"))
      (let ((head (xygit-tests--git "rev-parse" "HEAD")))
	(list (try t)
	      (progn (xygit-tests--git "reset" "-q" "--hard" head)
		     (try nil))))))
  => ((t "二

#2/base/zero/" nil) (t "base/zero/" nil)))

(deftest xygit-rebase-interactive-refused ()
  "始められないときは、何も変えない"
  (with-xygit-tests-repo (:keys '(#\i #\i #\i #\- #\A #\i))
    (dolist (n '("zero" "one" "two"))
      (xygit-tests--commit n (list n "x\n")))
    (xygit-tests--plan-open " one")
    (let* ((head (xygit-tests--git "rev-parse" "HEAD"))
	   (same (xygit-tests--error #'ed::xygit-rebase-start))
	   (first (xygit-tests--error #'(lambda () (xygit-tests--plan '("one" ed::xygit-rebase-squash)))))
	   (orphan (progn
		     (xygit-tests--plan '("two" ed::xygit-rebase-fixup) '("two" ed::xygit-rebase-move-up))
		     (xygit-tests--error #'ed::xygit-rebase-start)))
	   (all (progn
		  (xygit-tests--plan '("one" ed::xygit-rebase-drop) '("two" ed::xygit-rebase-drop))
		  (xygit-tests--error #'ed::xygit-rebase-start)))
	   (moved (progn
		    (xygit-tests--plan '("two" ed::xygit-rebase-pick))
		    (xygit-tests--git "commit" "-q" "--allow-empty" "-m" "new")
		    (prog1 (xygit-tests--error #'ed::xygit-rebase-start)
		      (xygit-tests--git "reset" "-q" "--soft" "HEAD~1"))))
	   (dirty (progn
		    (ed::xygit-rebase-close)
		    (xygit-tests--write "one" "y\n")
		    (xygit-tests--error #'(lambda () (xygit-tests--plan-open " one")))))
	   (merge (progn
		    (xygit-tests--git "checkout" "-q" "--" "one")
		    (xygit-tests--git "checkout" "-q" "-b" "topic" "HEAD~1")
		    (xygit-tests--commit "t" '("t" "t\n"))
		    (xygit-tests--git "checkout" "-q" "main")
		    (xygit-tests--git "merge" "-q" "--no-edit" "topic")
		    (prog1 (xygit-tests--error #'(lambda () (xygit-tests--plan-open " one")))
		      (xygit-tests--git "reset" "-q" "--hard" head)))))
      (append (mapcar #'(lambda (text regexp) (and (string-match regexp text) t))
		      (list same first orphan all moved dirty merge)
		      '("変えたところがありません" "混ぜる先のコミットがありません" "混ぜる先のコミットがありません"
			"すべてのコミットを捨てる" "ブランチが変わりました" "コミットしていない変更" "マージコミット"))
	      ;; -A なら、しまってから始めて戻す
	      (progn
		(xygit-tests--write "one" "y\n")
		(xygit-tests--plan-open " two")
		(xygit-tests--plan '("two" ed::xygit-rebase-reword "2"))
		(ed::xygit-rebase-start)
		(xygit-tests--wait)
		(list (xygit-tests--log) (xygit-tests--git "status" "--short"))))))
  => (t t t t t t t "2/one/zero/" " M one"))

(deftest xygit-rebase-screens ()
  "RET で差分を開いて q で戻る。メッセージを書いている間は変えられず、中止すれば変わらない"
  (with-xygit-tests-repo (:keys '(#\i))
    (dolist (n '("zero" "one" "two"))
      (xygit-tests--commit n (list n "x\n")))
    (xygit-tests--plan-open " one")
    (delete-other-windows)
    (let ((plan (selected-buffer)))
      (xygit-tests--goto "  two")
      (ed::xygit-rebase-show-commit)
      (let ((shown (and (string-match "^two$\\|two" (xygit-tests--view)) ed::xygit-view)))
	(ed::xygit-quit)
	(let ((back (eq (selected-buffer) plan)))
	  (xygit-tests--plan '("two" ed::xygit-rebase-reword))
	  (let* ((text (xygit-tests--view))
		 (busy (save-excursion
			 (set-buffer plan)
			 (list (xygit-tests--error #'ed::xygit-rebase-drop)
			       (xygit-tests--error #'ed::xygit-rebase-start)))))
	    (insert "x")
	    (ed::xygit-rebase-message-cancel)
	    (let ((rows (xygit-tests--plan-rows)) (windows (count-windows)))
	      (ed::xygit-rebase-close)
	      (list shown back text
		    (every #'(lambda (s) (string-match "書いている途中" s)) busy)
		    rows windows ed::xygit-view (deleted-buffer-p plan))))))))
  => (:commit t "two
" t ("使う one" "使う two") 1 :status t))

(deftest xygit-rebase-files-remote ()
  "離れたリポジトリに todo とメッセージを書くスクリプトを、手元の sh で確かめる。前のものは消す"
  (with-xygit-tests-repo ()
    (let ((repo (ed::make-xygit-repo :kind :wsl :root *xygit-tests-dir*))
	  (local (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*)))
      (with-fake-functions
	  ((ed::xygit-repo-file-name (repo path) path)
	   (ed::xygit-prefetch-output (repo script)
	     (multiple-value-bind (code out)
		 (ed::xygit-run local (list "-c" "alias.xs=!sh" "xs") (ed::xygit-encode script))
	       (and (eql code 0) out))))
	(flet ((files ()
		 (mapcar #'(lambda (f)
			     (cons (file-namestring f) (ed::xygit-decode (ed::xygit-read-bytes f))))
			 (sort (directory (xygit-tests--path ".git/xygit-rebase") :absolute t) #'string<))))
	  (ed::xygit-write-rebase-files repo '(("todo" . "old\n") ("abc" . "old\n")))
	  (ed::xygit-write-rebase-files repo '(("todo" . "pick 1\n") ("def" . "件名\n\n#1 $x 'y'\n")))
	  (let ((remote (files)))
	    (ed::xygit-write-rebase-files (xygit-tests--repo) '(("todo" . "pick 2\n")))
	    (list remote (files)))))))
  => ((("def" . "件名

#1 $x 'y'
") ("todo" . "pick 1
")) (("todo" . "pick 2
"))))

;;; 1 つのコミットだけを直す近道

(defun xygit-tests--shortcut (menu string text)
  "最近のコミットの STRING の行で MENU を開き、メッセージを TEXT にして終わるまで待つ。
入力の画面にあったメッセージを返す。"
  (xygit-tests--open)
  (xygit-tests--goto "最近のコミット")
  (scan-buffer string)
  (funcall menu)
  (prog1 (ed::xygit-commit-message-text)
    (erase-buffer (selected-buffer))
    (insert text)
    (funcall (lookup-keymap (if (eq buffer-mode 'ed::xygit-commit-mode)
				ed::*xygit-commit-mode-map*
			      ed::*xygit-rebase-message-mode-map*)
			    '(#\C-c #\C-c)))
    (xygit-tests--wait)))

(deftest xygit-reword-commit ()
  "過去のコミットのメッセージだけを直す。コミットしていない変更は残る。最新のものも直せる"
  (with-xygit-tests-repo (:keys '(#\w #\- #\A #\w))
    (dolist (n '("zero" "one" "two"))
      (xygit-tests--commit n (list n "x\n")))
    (xygit-tests--write "one" "y\n")
    (let* ((tree (xygit-tests--git "rev-parse" "HEAD^{tree}"))
	   (old (xygit-tests--shortcut #'ed::xygit-rebase-menu " one" "一\n\n#1"))
	   (buffers (count-if #'(lambda (b) (string-match "message" (buffer-name b))) (buffer-list)))
	   (log (xygit-tests--log)))
      ;; 最新のコミットでは、ステージしたものを混ぜずに、そのまま残す
      (xygit-tests--git "add" "one")
      (let ((last (xygit-tests--shortcut #'ed::xygit-rebase-menu " two" "二")))
	(list old buffers log last (xygit-tests--log)
	      (string= tree (xygit-tests--git "rev-parse" "HEAD^{tree}"))
	      (xygit-tests--git "status" "--short")))))
  => ("one
" 0 "two/一

#1/zero/" "two
" "二/一

#1/zero/" t "M  one"))

(deftest xygit-reword-commit-refused ()
  "変えていないか、ステージした変更があって断ったら、何もせずに画面を残す"
  (with-xygit-tests-repo (:keys '(#\w #\w))
    (dolist (n '("zero" "one" "two"))
      (xygit-tests--commit n (list n "x\n")))
    (let* ((head (xygit-tests--git "rev-parse" "HEAD"))
	   (none (progn
		   (xygit-tests--open)
		   (goto-char (point-min))
		   (xygit-tests--error #'ed::xygit-rebase-menu)))
	   (same (progn
		   (xygit-tests--goto "最近のコミット")
		   (scan-buffer " one")
		   (ed::xygit-rebase-menu)
		   (xygit-tests--error #'ed::xygit-rebase-message-finish)))
	   (staged (progn
		     (insert "x")
		     (xygit-tests--write "one" "y\n")
		     (xygit-tests--git "add" "one")
		     (with-fake-functions ((yes-or-no-p (&rest args) nil))
		       (xygit-tests--error #'ed::xygit-rebase-message-finish)))))
      (list (and (string-match "コミットの行で" none) t)
	    (and (string-match "変わっていません" same) t)
	    staged (xygit-tests--view)
	    (string= head (xygit-tests--git "rev-parse" "HEAD")) (xygit-tests--git "status" "--short"))))
  => (t t :quit "xone
" t "M  one"))

(deftest xygit-commit-squash ()
  "ステージした変更を過去のコミットに混ぜて、メッセージも直す。ほかの変更は残る。最新のものにも混ぜられる"
  (with-xygit-tests-repo (:keys '(#\s #\- #\a #\s))
    (dolist (n '("zero" "one" "two"))
      (xygit-tests--commit n (list n "x\n")))
    (xygit-tests--write "new" "n\n")
    (xygit-tests--git "add" "new")
    (xygit-tests--write "zero" "y\n")
    (let* ((old (xygit-tests--shortcut #'ed::xygit-commit-menu " one" "一と新規\n\n#1"))
	   (first (list (xygit-tests--log) (xygit-tests--git "show" "--format=" "--name-only" "HEAD~1")
			(xygit-tests--git "status" "--short"))))
      (xygit-tests--shortcut #'ed::xygit-commit-menu " two" "二")
      (list old first (xygit-tests--log) (xygit-tests--git "show" "--format=" "--name-only" "HEAD")
	    (xygit-tests--git "status" "--short"))))
  => ("one
" ("two/一と新規

#1/zero/" "new
one" " M zero") "二/一と新規

#1/zero/" "two
zero" ""))

(deftest xygit-commit-squash-conflict ()
  "混ぜる途中で競合しても、r r で続けると、決めたメッセージになる"
  (with-xygit-tests-repo (:keys '(#\s #\r #\r))
    (xygit-tests--commit "zero" '("z" "z\n"))
    (xygit-tests--commit "one" '("a" "one\n"))
    (xygit-tests--commit "two" '("a" "two\n"))
    (xygit-tests--write "a" "three\n")
    (xygit-tests--git "add" "a")
    (xygit-tests--shortcut #'ed::xygit-commit-menu " one" "一\n\n#1")
    (flet ((resolve (text)
	     (let ((during (xygit-tests--operation)))
	       (xygit-tests--write "a" text)
	       (xygit-tests--git "add" "a")
	       (ed::xygit-rebase-menu)
	       (xygit-tests--wait)
	       during)))
      (list (resolve "1\n") (resolve "2\n") (xygit-tests--operation) (xygit-tests--log)
	    (xygit-tests--git "show" "HEAD~1:a") (xygit-tests--git "show" "HEAD:a"))))
  => ("リベース" "リベース" nil "two/一

#1/zero/" "1" "2"))

(deftest xygit-commit-squash-refused ()
  "ステージした変更がないときと、使えないオプションがあるときは断る"
  (with-xygit-tests-repo (:keys '(#\s #\- #\e #\s))
    (dolist (n '("zero" "one" "two"))
      (xygit-tests--commit n (list n "x\n")))
    (flet ((try ()
	     (xygit-tests--open)
	     (xygit-tests--goto "最近のコミット")
	     (scan-buffer " one")
	     (xygit-tests--error #'ed::xygit-commit-menu)))
      (mapcar #'(lambda (text regexp) (and (string-match regexp text) t))
	      (list (try) (try)) '("コミットする変更がありません" "使えません: --allow-empty"))))
  => (t t))

;;; ファイルの過去の版

(defun xygit-tests--blob ()
  "過去の版のバッファの (名前のハッシュより前 内容 行 読み取り専用か ファイル名)。"
  (let ((name (buffer-name (selected-buffer))))
    (list (subseq name 0 (or (string-match " ([0-9a-f]+)$" name) 0))
	  (buffer-substring (point-min) (point-max))
	  (current-line-number) buffer-read-only (get-buffer-file-name))))

(deftest xygit-visit-old-version ()
  "コミットの画面の RET は、その時点の版を開く。消した行では前の版。o は今のファイル"
  (with-xygit-tests-repo ()
    (create-directory (xygit-tests--path "d"))
    (xygit-tests--commit "1" '("d/a.l" "1\nold\n3\n"))
    (xygit-tests--commit "2" '("d/a.l" "0\n1\nnew\n3\n"))
    (xygit-tests--commit "3" '("d/a.l" "latest\n"))
    (xygit-tests--open)
    (flet ((visit (string fn)
	     (ed::xygit-show-commit (ed::xygit-find-repo) "HEAD^")
	     (xygit-tests--goto string)
	     (funcall fn)))
      (visit "+new" 'ed::xygit-visit)
      (let ((new (xygit-tests--blob)) (mode buffer-mode) (buffer (selected-buffer)))
	(visit "+new" 'ed::xygit-visit)
	(let ((same (eq buffer (selected-buffer))))
	  (visit "-old" 'ed::xygit-visit)
	  (let ((old (xygit-tests--blob)))
	    (visit "d/a.l" 'ed::xygit-visit)
	    (let ((entry (third (xygit-tests--blob))))
	      (visit "+new" 'ed::xygit-visit-file)
	      (list new mode same old entry
		    (list (file-namestring (get-buffer-file-name))
			  (buffer-substring (point-min) (point-max))))))))))
  => (("a.l" "0
1
new
3
" 3 t nil) ed::lisp-mode t ("a.l" "1
old
3
" 2 t nil) 3 ("a.l" "latest
")))

(deftest xygit-visit-deleted-and-renamed ()
  "消したファイルは、消す前の版を開く。名前を変えたファイルの消した行では、元の名前の版を開く"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("gone" "bye\n") (list "日本 1" (xygit-tests--numbers 1 20)))
    (delete-file (xygit-tests--path "gone"))
    (xygit-tests--git "mv" "日本 1" "日本 2")
    (xygit-tests--commit "2" (list "日本 2" (xygit-tests--numbers 1 20 '(5 "five\n"))))
    (xygit-tests--open)
    (flet ((visit (string)
	     (ed::xygit-show-commit (ed::xygit-find-repo) "HEAD")
	     (xygit-tests--goto string)
	     (ed::xygit-visit)
	     (let ((b (xygit-tests--blob)))
	       (list (first b) (third b)))))
      (list (visit "gone") (visit "-bye") (visit "-5") (visit "+five"))))
  => (("gone" 1) ("gone" 1) ("日本 1" 5) ("日本 2" 5)))

(deftest xygit-visit-old-version-of-diff-and-stash ()
  "2 つのコミットの差分とスタッシュでは、その版を開く。作業ツリーとの差分では、今のファイルを開く"
  (with-xygit-tests-repo (:keys '(#\r #\d) :ref '("main~1" "main~0"))
    (xygit-tests--commit "1" '("a" "one\n"))
    (xygit-tests--commit "2" '("a" "two\n"))
    (xygit-tests--write "a" "stashed\n")
    (xygit-tests--git "stash" "-q")
    (xygit-tests--write "a" "now\n")
    (xygit-tests--open)
    (let ((status (selected-buffer)))
      (flet ((visit (string)
	       (xygit-tests--goto string)
	       (ed::xygit-visit)
	       (prog1 (list (buffer-substring (point-min) (point-max))
			    (and (get-buffer-file-name) t))
		 (set-buffer status))))
	(ed::xygit-diff-menu)
	(let ((range (visit "+two")))
	  (xygit-tests--goto "stash@{0}")
	  (ed::xygit-visit)
	  (let ((stash (visit "+stashed")))
	    (ed::xygit-diff-menu)
	    (list range stash (visit "+now")))))))
  => (("two
" nil) ("stashed
" nil) ("now
" t)))

(deftest xygit-find-file-revision ()
  "開いているファイルの過去の版を開く。文字コードと改行コードは、その版に合わせる"
  (with-xygit-tests-repo ()
    (xygit-tests--write "a" "日本語\r\n二行目\r\n" *encoding-sjis*)
    (xygit-tests--git "add" "a")
    (xygit-tests--git "commit" "-q" "-m" "1")
    (xygit-tests--commit "2" '("a" "日本語\nUTF-8\n"))
    (find-file (xygit-tests--path "a"))
    (goto-line 2)
    (xygit-find-file-revision "HEAD^")
    (let ((old (xygit-tests--blob)) (blob (selected-buffer)))
      ;; 過去の版のバッファからも、ほかの版と今のファイルを開ける
      (xygit-find-file-revision "main")
      (let ((new (second (xygit-tests--blob))))
	(set-buffer blob)
	(let ((missing (xygit-tests--error #'(lambda () (xygit-find-file-revision "nothing")))))
	  (ed::xygit-visit-file)
	  (let ((file (file-namestring (get-buffer-file-name))))
	    (set-buffer blob)
	    (ed::xygit-quit-blob)
	    (list old new missing file (deleted-buffer-p blob)))))))
  => (("a" "日本語
二行目
" 2 t nil) "日本語
UTF-8
" "コミットが見つかりません: nothing" "a" t))

(deftest xygit-blob-missing ()
  "その版にないファイルは、エラーにしてバッファを残さない"
  (with-xygit-tests-repo ()
    (create-directory (xygit-tests--path "d"))
    (xygit-tests--commit "1" '("a" "a\n") '("d/b" "b\n"))
    (xygit-tests--commit "2" '("new" "n\n"))
    (let ((repo (ed::make-xygit-repo :kind :local :root *xygit-tests-dir*))
	  (count (length (buffer-list))))
      (list (and (string-match "このファイルがありません"
			       (xygit-tests--error #'(lambda () (ed::xygit-find-blob repo "HEAD^" "new")))) t)
	    (and (string-match "このファイルがありません"
			       (xygit-tests--error #'(lambda () (ed::xygit-find-blob repo "HEAD" "d")))) t)
	    (- (length (buffer-list)) count))))
  => (t t 0))

;;; blame

(defun xygit-tests--blame-view ()
  "blame の画面の、見出しと、(コミットの件名 内容) のリスト。"
  (list (substitute-string (getf ed::xygit-data :title) "[0-9a-f]\\{8\\}" "HASH")
	(mapcar #'(lambda (l)
		    (let ((hash (ed::xygit-origin-commit-hash (ed::xygit-blame-line-commit l))))
		      (list (if (ed::xygit-uncommitted-p hash) :new
			      (xygit-tests--git "log" "-1" "--format=%s" hash))
			    (ed::xygit-decode (ed::xygit-blame-line-text l)))))
		(getf ed::xygit-data :lines))
	(ed::xygit-blame-line-number)))

(deftest xygit-blame ()
  "行ごとにコミットを出す。B で (名前を変える前にも) さかのぼり、q で 1 つずつ戻って、最後に
元のバッファに戻る"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" (list "a" (xygit-tests--numbers 1 20)))
    (xygit-tests--git "mv" "a" "b")
    (let ((text (concat "top\n" (xygit-tests--numbers 1 20 '(10 "new\n")))))
      (xygit-tests--commit "2" (list "b" text))
      (xygit-tests--write "b" (concat text "added\n")))
    (find-file (xygit-tests--path "b"))
    (goto-line 11)
    (flet ((view ()
	     (multiple-value-bind (title lines line) (values-list (xygit-tests--blame-view))
	       (list title (length lines) line
		     (mapcar #'(lambda (i) (nth i lines)) (list 0 1 (1- line) (1- (length lines))))))))
      (let ((file (selected-buffer)))
	(xygit-blame)
	(let ((now (view)))
	  (xygit-blame)
	  (let ((before (view))
		(end (xygit-tests--error #'xygit-blame)))
	    (ed::xygit-quit)
	    (let ((back (view)))
	      (ed::xygit-quit)
	      (list now before (and (string-match "これより前はありません" end) t)
		    (equal now back) (eq file (selected-buffer)))))))))
  => (("blame: b (作業ツリー)" 22 11 (("2" "top") ("1" "1") ("2" "new") (:new "added")))
      ("blame: a (HASH の時点)" 20 10 (("1" "1") ("1" "2") ("1" "10") ("1" "20")))
      t t t))

(deftest xygit-blame-screen ()
  "32 桁のあとに内容を出す。RET でコミットを開いて q で戻る。o で今のファイルのその行を開く"
  (with-xygit-tests-repo ()
    (xygit-tests--git "config" "user.name" "長い名前の利用者")
    (xygit-tests--write "a" "日本語\r\n二\r\n" *encoding-sjis*)
    (xygit-tests--git "add" "a")
    (xygit-tests--git "commit" "-q" "-m" "件名")
    (xygit-tests--write "a" "日本語\r\n二\r\nnew\r\n" *encoding-sjis*)
    (find-file (xygit-tests--path "a"))
    (xygit-blame)
    (let ((view (xygit-tests--view)) (blame (selected-buffer)))
      (goto-line 4)
      (ed::xygit-visit)
      (let ((commit (and (string-match "件名" (xygit-tests--view)) ed::xygit-view)))
	(ed::xygit-quit)
	(let ((back (eq blame (selected-buffer))))
	  (goto-line 5)
	  (let ((new (xygit-tests--error #'ed::xygit-visit)))
	    (ed::xygit-visit-file)
	    (list (and (string-match "^[0-9a-f]\\{8\\} [0-9]+-[0-9]+-[0-9]+ 長い名前の |日本語\n[0-9a-f]\\{8\\} [0-9]+-[0-9]+-[0-9]+ 長い名前の |二\n-------- +未コミット |new\n$" view) t)
		  commit back (and (string-match "まだコミットしていない" new) t)
		  (file-namestring (get-buffer-file-name)) (current-line-number)))))))
  => (t :commit t t "a" 3))

(deftest xygit-blame-from-views ()
  "コミットの画面と過去の版からは、その時点の版を調べる。状態の画面からは作業ツリー"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "1\nold\n"))
    (xygit-tests--commit "2" '("a" "1\nnew\n"))
    (xygit-tests--commit "3" '("a" "1\nlast\n"))
    (xygit-tests--write "a" "1\nlast\nnow\n")
    (xygit-tests--write "untracked" "u\n")
    (xygit-tests--open)
    (let ((status (selected-buffer)))
      (flet ((blame (string)
	       (xygit-tests--goto string)
	       (xygit-blame)
	       (let ((v (xygit-tests--blame-view)))
		 (list (first v) (mapcar #'first (second v)) (third v)))))
	(let ((work (blame "変更 a")))
	  (set-buffer status)
	  (let ((untracked (xygit-tests--error #'(lambda () (blame "untracked")))))
	    (ed::xygit-show-commit ed::xygit-repo "HEAD^")
	    (let ((new (blame "+new")))
	      (ed::xygit-quit)
	      (let ((view ed::xygit-view) (old (blame "-old")))
		(ed::xygit-quit)
		(xygit-tests--goto "+new")
		(ed::xygit-visit)
		(xygit-blame)
		(list work (and (string-match "追跡していない" untracked) t) new view old
		      (first (xygit-tests--blame-view))))))))))
  => (("blame: a (作業ツリー)" ("1" "3" :new) 1) t
      ("blame: a (HASH の時点)" ("1" "2") 2) :commit
      ("blame: a (HASH の時点)" ("1" "1") 2)
      "blame: a (HASH の時点)"))

(deftest xygit-blame-unsaved ()
  "保存していなければ確認する。「いいえ」なら何もしない"
  (with-xygit-tests-repo (:yes nil)
    (xygit-tests--commit "1" '("a" "a\n"))
    (find-file (xygit-tests--path "a"))
    (insert "x")
    (list (xygit-tests--error #'xygit-blame) (xygit-tests--read "a")))
  => (:quit "a
"))

(deftest xygit-map-line-back ()
  "差分から、変更する前の行番号を求める"
  (flet ((back (headers &rest numbers)
	   (mapcar #'(lambda (n) (ed::xygit-map-line-back headers n)) numbers)))
    (list (back nil 5)
	  (back '("@@ -0,0 +1,2 @@") 1 3)			; 先頭に 2 行加えた
	  (back '("@@ -3,2 +2,0 @@") 2 3)			; 3、4 行目を消した
	  (back '("@@ -2 +2,3 @@ f" "@@ -10,2 +12 @@") 1 2 4 5 12 13)
	  (back '("@@ -4,0 +5,2 @@") 4 5 7)))			; 4 行目のあとに加えた
  => ((5) (1 1) (2 5) (1 2 2 3 10 12) (4 4 5)))

;;; ログとコミットの表示

(deftest xygit-log-and-commit-view ()
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--commit "二つ目" '("a" "b\n") '("日本.txt" "x\n"))
    (xygit-tests--open)
    (ed::xygit-log)
    (let ((log (xygit-tests--view)))
      (xygit-tests--goto "二つ目")
      (ed::xygit-visit)
      (list (length (remove-if-not #'cdr (getf ed::xygit-data :lines)))
	    (and (string-match "^\\* [0-9a-f]+ .*main 二つ目 <T>" log) t)
	    ed::xygit-view
	    (and (string-match "日本.txt  \\+1 -0\n" (xygit-tests--view)) t)
	    (and (string-match "^\\+b\n" (xygit-tests--view)) t))))
  => (0 t :commit t t))

(deftest xygit-merge-commit-view ()
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--git "checkout" "-q" "-b" "topic")
    (xygit-tests--commit "t" '("b" "b\n"))
    (xygit-tests--git "checkout" "-q" "main")
    (xygit-tests--git "merge" "-q" "--no-ff" "-m" "merged" "topic")
    (xygit-tests--open)
    (ed::xygit-show-commit ed::xygit-repo "HEAD")
    (and (string-match "1 番目の親との差分" (xygit-tests--view))
	 (string-match "^b  \\+1 -0" (xygit-tests--view)) t))
  => t)

(deftest xygit-visit-hunk-line ()
  "差分の行から、ファイルのその行を開く"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" (list "a" (xygit-tests--numbers 1 40)))
    (xygit-tests--write "a" (xygit-tests--numbers 1 40 '(3 "three\n") '(35 "x\ny\n")))
    (xygit-tests--open)
    (xygit-tests--goto "変更 a")
    (ed::xygit-toggle)
    (xygit-tests--goto "+y")
    (ed::xygit-visit)
    (list (file-namestring (get-buffer-file-name)) (current-line-number)
	  (buffer-substring (point) (progn (goto-eol) (point)))))
  => ("a" 36 "y"))

(deftest xygit-reverts-open-files ()
  "git がファイルを変えたら、開いているバッファを読み直す。変更したバッファはそのまま"
  (with-xygit-tests-repo ()
    (xygit-tests--commit "1" '("a" "a\n") '("b" "b\n"))
    (xygit-tests--write "a" "changed\n")
    (find-file (xygit-tests--path "a"))
    (let ((a (selected-buffer)))
      (xygit-tests--open)
      (sleep-for 0.1)
      (xygit-tests--goto "変更 a")
      (ed::xygit-discard)
      (save-excursion (set-buffer a) (list (buffer-substring (point-min) (point-max)) (buffer-modified-p)))))
  => ("a
" nil))

(defmacro with-xygit-tests-open-files ((asked) &body body)
  "main にいて、topic で中身の違う a と b を開いた状態で BODY を実行する。変数 a と b は、その
バッファ。本体が読み直すかを聞いたファイルの数を ASKED で数え、「いいえ」と答える。"
  `(let ((,asked 0) a b)
     (xygit-tests--commit "1" '("a" "main\n") '("b" "main\n"))
     (xygit-tests--git "checkout" "-q" "-b" "topic")
     (xygit-tests--commit "2" '("a" "topic\n") '("b" "topic\n"))
     (xygit-tests--git "checkout" "-q" "main")
     (find-file (xygit-tests--path "a"))
     (setq a (selected-buffer))
     (find-file (xygit-tests--path "b"))
     (setq b (selected-buffer))
     ;; 書き換わったことが、時刻で分かるようにする
     (sleep-for 0.1)
     (xygit-tests--open)
     (with-fake-functions ((message-box (&rest args) (incf ,asked) :no))
       ,@body)))

(defun xygit-tests--buffer-state (buffer)
  (save-excursion
    (set-buffer buffer)
    (list (xygit-tests--view) verify-visited-file-modtime)))

(deftest xygit-reverts-without-asking ()
  "git が動いている間に本体が更新を調べても聞かれず、終わったら読み直す"
  (with-xygit-tests-repo (:keys '(#\b) :ref '("topic"))
    (with-xygit-tests-open-files (asked)
      (ed::xygit-branch-menu)
      (dotimes (i 500)
	(unless ed::*xygit-running* (return))
	(verify-buffers-file-modtime)
	(sleep-for 0.02)
	(do-events))
      (verify-buffers-file-modtime)
      (list asked (xygit-tests--buffer-state a) (xygit-tests--buffer-state b))))
  => (0 ("topic
" t) ("topic
" t)))

(deftest xygit-asks-about-modified-buffer ()
  "編集中のバッファは、読み直さず、本体に調べさせたままにする"
  (with-xygit-tests-repo ()
    (with-xygit-tests-open-files (asked)
      (save-excursion (set-buffer a) (insert "edit "))
      (ed::xygit-start-and-refresh ed::xygit-repo '("checkout" "topic" "--"))
      (let ((during (mapcar #'(lambda (x) (second (xygit-tests--buffer-state x))) (list a b))))
	(xygit-tests--wait)
	(verify-buffers-file-modtime)
	(list during asked (xygit-tests--buffer-state a) (xygit-tests--buffer-state b)))))
  => ((t nil) 1 ("edit main
" t) ("topic
" t)))

(deftest xygit-releases-buffers-on-failure ()
  "git が失敗したときと、動かせなかったときも、元に戻す"
  (with-xygit-tests-repo ()
    (with-xygit-tests-open-files (asked)
      (let ((repo ed::xygit-repo)
	    (r nil))
	(save-excursion (set-buffer b) (setq verify-visited-file-modtime :auto))
	(flet ((note ()
		 (push (mapcar #'(lambda (x) (second (xygit-tests--buffer-state x))) (list a b)) r)))
	  (ed::xygit-start-and-refresh repo '("checkout" "nothing" "--"))
	  (note)
	  (xygit-tests--wait)
	  (note)
	  (with-fake-functions ((ed::xygit-start-local (&rest args) (error "x")))
	    (handler-case (ed::xygit-start repo '("status") #'list) (error () nil)))
	  (note))
	(nreverse r))))
  => ((nil nil) (t :auto) (t :auto)))

(deftest xygit-not-a-repository ()
  (let ((dir (make-temp-file-name nil nil nil t)))
    (unwind-protect
	(save-excursion
	  (set-buffer (create-new-buffer "*xygit-tests*"))
	  (set-default-directory dir)
	  (handler-case (progn (ed::xygit-find-repo) :found)
	    (error (c) (and (string-match "Git のリポジトリではありません" (format nil "~A" c)) :error))))
      (delete-directory dir)
      (let ((b (find-buffer "*xygit-tests*"))) (and b (delete-buffer b)))))
  => :error)

(deftest xygit-answer-and-remember ()
  "git の質問の答えは、成功したときだけ覚える。間違い、中止、ssh の質問は覚えない"
  (with-xygit-tests-answers (list "bad" "good" "ssh1" "ssh2" "other")
    (let ((repo (ed::make-xygit-repo :kind :local :root "C:/r")) (ed::*xygit-running* nil))
      (flet ((run (code source text &optional cancelled)
	       (let ((job (ed::make-xygit-job :repo repo :args '("x") :cancelled cancelled
					      :callback #'(lambda (ok text) nil))))
		 (push job ed::*xygit-running*)
		 (prog1 (ed::xygit-answer job source text)
		   (ed::xygit-finish-job job code "")))))
	(list (run 1 "git" "Password for x: ")
	      (run 0 "git" "Password for x: ")
	      (run 1 "git" "Password for x: " 0)	; 中止なら、覚えたものは残す
	      (run 1 "git" "Password for x: ")		; 間違いなら忘れる
	      (secret-keys :xygit)
	      (run 0 "ssh" "Password for x: ")
	      (run 0 "ssh" "Password for x: ")
	      (run 1 "git" "Username for y: ")
	      (reverse (mapcar #'second asked))))))
  => ("bad" "good" "good" "good" nil "ssh1" "ssh2" "other" (t t t t nil)))

;;; 作成とクローン

(defmacro with-xygit-tests-directory ((&rest options) &body body)
  "with-xygit-tests-repo の外に、リポジトリでない一時ディレクトリ dir を用意する。
read-directory-name には、dirs のリストを順に答え、渡された初期値を defaults に入れる。"
  `(with-xygit-tests-repo ,options
     (let ((dir (string-right-trim "/" (make-temp-file-name nil nil nil t)))
	   (dirs nil) (defaults nil))
       (unwind-protect
	   (with-fake-functions
	       ((read-directory-name (prompt &key default)
		  (push default defaults)
		  (or (pop dirs) default)))
	     ,@body)
	 (set-buffer (find-buffer "*scratch*"))
	 (xygit-tests--delete-tree dir)))))

(defun xygit-tests--open-directory (dir)
  (set-buffer (create-new-buffer "*xygit-tests*"))
  (set-default-directory dir))

(defun xygit-tests--same-root (dir)
  "いまの画面が、DIR のリポジトリの状態なら t。"
  (and (eq ed::xygit-view :status)
       (string-equal (ed::xygit-repo-root ed::xygit-repo) (map-backslash-to-slash dir))))

(deftest xygit-status-offers-init ()
  "リポジトリでないところで xygit-status を実行すると、確認してから作る"
  (with-xygit-tests-directory ()
    (xygit-tests--open-directory dir)
    (let ((declined (with-fake-functions ((yes-or-no-p (&rest args) nil))
		      (list (handler-case (progn (xygit-status) :opened) (quit () :quit))
			    (file-exist-p (concat dir "/.git"))))))
      (xygit-status)
      (list declined
	    (xygit-tests--same-root dir)
	    (file-exist-p (concat dir "/.git/HEAD"))
	    (and (ed::xygit-repo-git-dir ed::xygit-repo) t)
	    (and (string-match "まだコミットがありません" (xygit-tests--view)) t))))
  => ((:quit nil) t t t t))

(deftest xygit-status-broken-git-file ()
  ".git が壊れているときは、作るかを聞かずにエラーにする"
  (with-xygit-tests-directory ()
    (ed::xygit-write-bytes (concat dir "/.git") "gitdir: nowhere\n")
    (xygit-tests--open-directory dir)
    (handler-case (progn (xygit-status) :opened) (error () :error)))
  => :error)

(deftest xygit-init ()
  (with-xygit-tests-directory ()
    (create-directory (concat dir "/new dir"))
    (setq dirs (list (concat dir "/new dir")))
    (xygit-tests--open-directory dir)
    (xygit-init)
    (list (xygit-tests--same-root (concat dir "/new dir"))
	  (string-equal (car defaults) (concat dir "/"))
	  (file-exist-p (concat dir "/.git"))
	  ;; もう一度作ろうとしたとき
	  (progn (setq dirs (list (concat dir "/new dir")))
		 (and (string-match "すでに Git のリポジトリです" (xygit-tests--error #'xygit-init)) t))
	  (progn (setq dirs (list (concat dir "/none")))
		 (and (string-match "フォルダがありません" (xygit-tests--error #'xygit-init)) t))))
  => (t t nil t t))

(deftest xygit-init-inside-repository ()
  "ほかのリポジトリの中では確認し、.git の中には作らない"
  (with-xygit-tests-directory ()
    (create-directory (xygit-tests--path "sub"))
    (xygit-tests--open-directory *xygit-tests-dir*)
    (flet ((init (name)
	     (setq dirs (list (xygit-tests--path name)))
	     (handler-case (progn (xygit-init) :created) (quit () :quit) (error () :error))))
      (list (with-fake-functions ((yes-or-no-p (&rest args) nil)) (init "sub"))
	    (file-exist-p (xygit-tests--path "sub/.git"))
	    (init ".git")
	    (init "sub")
	    (file-exist-p (xygit-tests--path "sub/.git/HEAD")))))
  => (:quit nil :error :created t))

(deftest xygit-url-name ()
  (mapcar #'ed::xygit-url-name
	  '("https://example.com/a/repo.git" "https://example.com/a/repo/" "git@example.com:a/repo.git"
	    "host:repo" "C:/a/repo/.git" "C:\\a\\repo" "/srv/repo.git/"))
  => ("repo" "repo" "repo" "repo" "repo" "repo" "repo"))

(deftest xygit-check-url ()
  "オプションになるもの、パスワードを含むもの、相対パスは断る"
  (mapcar #'(lambda (url) (handler-case (ed::xygit-check-url url) (error () :error)))
	  '(" https://me@example.com:8443/a/b.git " "ssh://git@example.com:22/a@b" "git@example.com:a/b"
	    "C:/a b/c" "//server/share/a" "\\\\server\\share"
	    "" "--upload-pack=x" "https://me:pw@example.com/a" "https://me:p@w@example.com/a"
	    "a/b" "../a" "https://x/a\nb"))
  => ("https://me@example.com:8443/a/b.git" "ssh://git@example.com:22/a@b" "git@example.com:a/b"
      "C:/a b/c" "//server/share/a" "\\\\server\\share"
      :error :error :error :error :error :error :error))

(deftest xygit-check-directory-name ()
  (mapcar #'(lambda (name) (handler-case (ed::xygit-check-directory-name name) (error () :error)))
	  '("a b" ".github" "日本語" "" "." ".." ".git" "a/b" "a\\b" "c:x" "a?" "a."))
  => ("a b" ".github" "日本語" :error :error :error :error :error :error :error :error :error))

(deftest xygit-clone ()
  "クローンし、終わったら RET で状態の画面を開く"
  (with-xygit-tests-directory (:read '("my copy"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (xygit-tests--open)
    (setq dirs (list dir))
    ;; bundle なら、Wine でもクローンできる (フォルダからだと、git が sh を使う)
    (xygit-tests--git "bundle" "create" "-q" ".git/r.bundle" "HEAD" "main")
    (xygit-clone (xygit-tests--path ".git/r.bundle"))
    (let* ((buffer (selected-buffer))
	   (running (and (string-match "クローンしています" (xygit-tests--view)) t))
	   (early (handler-case (progn (ed::xygit-clone-visit) :opened) (error () :error))))
      (xygit-tests--wait)
      (set-buffer buffer)
      (let ((done (and (string-match "終わりました" (xygit-tests--view)) t)))
	(ed::xygit-clone-visit)
	(list running early done
	      (deleted-buffer-p buffer)
	      (xygit-tests--same-root (concat dir "/my copy"))
	      (file-exist-p (concat dir "/my copy/a"))
	      ;; 初期値は、いまのリポジトリの隣
	      (string-equal (car defaults) (directory-namestring *xygit-tests-dir*))))))
  => (t :error t t t t t))

(deftest xygit-clone-failure ()
  "失敗したら理由を表示し、すでにあるフォルダには触らない"
  (with-xygit-tests-directory (:read '("used"))
    (xygit-tests--commit "1" '("a" "a\n"))
    (create-directory (concat dir "/used"))
    (ed::xygit-write-bytes (concat dir "/used/keep") "k\n")
    (xygit-tests--open)
    (setq dirs (list dir))
    (xygit-clone *xygit-tests-dir*)
    (let ((buffer (selected-buffer)))
      (xygit-tests--wait)
      (set-buffer buffer)
      (list (and (string-match "失敗しました" (xygit-tests--view)) t)
	    (and (string-match "already exists" (xygit-tests--view)) t)
	    ed::xygit-repo
	    (ed::xygit-read-bytes (concat dir "/used/keep"))
	    (progn (ed::xygit-clone-quit) (deleted-buffer-p buffer)))))
  => (t t nil "k\n" t))

(defmacro with-xygit-tests-clone-job (&body body)
  "git を実行せずに xygit-clone を呼ぶ。job に、作られた xygit-job を入れる。"
  `(let ((ed::*xygit-running* nil))
     (with-fake-functions
	 ((ed::xygit-start-local (job text) nil)
	  (ed::xygit-schedule-poll () nil))
       (xygit-clone "https://example.com/a/r.git")
       (let ((job (car ed::*xygit-running*)))
	 ,@body))))

(deftest xygit-clone-hide-and-cancel ()
  "動いている間の q は隠すだけ。中止したら、残ったフォルダを知らせるが、消さない"
  (with-xygit-tests-directory (:read '("r"))
    (xygit-tests--open)
    (setq dirs (list dir))
    (with-xygit-tests-clone-job
      (let ((buffer (selected-buffer)) hidden)
	(ed::xygit-clone-quit)
	(setq hidden (list (eq (selected-buffer) buffer) (deleted-buffer-p buffer)))
	(create-directory (concat dir "/r"))
	(setf (ed::xygit-job-cancelled job) 0)
	(ed::xygit-finish-job job 1 "")
	(set-buffer buffer)
	(list hidden (ed::xygit-job-args job)
	      (and (string-match "中止しました.*残っています" (xygit-tests--view)) t)
	      (file-directory-p (concat dir "/r"))))))
  => ((nil nil) ("clone" "--" "https://example.com/a/r.git" "r") t t))

(deftest xygit-clone-remembers-password-for-new-repository ()
  "クローンで答えたパスワードを、できたリポジトリのフェッチなどでも使う"
  (with-xygit-tests-directory (:read '("r"))
    (xygit-tests--open)
    (setq dirs (list dir))
    (with-xygit-tests-answers (list "pw")
      (with-xygit-tests-clone-job
	(let* ((text "Password for 'https://me@example.com': ")
	       (first (ed::xygit-answer job "git" text)))
	  (ed::xygit-finish-job job 0 "")
	  (list first
		(ed::xygit-answer (ed::make-xygit-job
				   :repo (ed::make-xygit-repo :kind :local :root (concat dir "/r")))
				  "git" text)
		(length asked))))))
  => ("pw" "pw" 1))

(deftest-with-tramp xygit-read-remote-directory ()
  "リモートのバッファでは、リモートのディレクトリを選ぶ"
  (let ((answers '("/ssh:h:/srv/x" "/ssh:h:" "/ssh:h:/")) (defaults nil))
    (with-fake-functions
	((read-string (prompt &key default) (push default defaults) (pop answers)))
      (let ((from (ed::make-xygit-repo :kind :remote :root "/home/u/r"
				       :vec (ed::tramp-dissect-file-name "/ssh:h:/home/u/r"))))
	(flet ((ask ()
		 (let* ((repo (ed::xygit-read-directory "" from))
			(child (ed::xygit-child-repo repo "n")))
		   (list (ed::xygit-repo-kind repo) (ed::xygit-repo-root repo)
			 (ed::xygit-repo-file-name child "") (ed::xygit-remote-root child)))))
	  (list (ask) (ask) (ask) (car defaults))))))
  => ((:remote "/srv/x" "/ssh:h:/srv/x/n/" "/srv/x/n")
      (:remote "~" "/ssh:h:~/n/" "n")
      (:remote "/" "/ssh:h:/n/" "/n")
      "/ssh:h:/home/u/r/"))

;;; tramp との関係

(defmacro without-xygit-tests-tramp (&body body)
  "BODY で tramp の関数が呼ばれたらエラーにする。"
  `(with-fake-functions
       ,(mapcar #'(lambda (f) `(,f (&rest args) (error "tramp が呼ばれた: ~A" ',f)))
		'(ed::xygit-require-tramp ed::tramp-send-command ed::tramp-read-line
		  ed::tramp-error-text ed::tramp-console-prompt))
     ,@body))

(deftest xygit-local-status-does-not-use-tramp ()
  (without-xygit-tests-tramp
    (with-xygit-tests-repo ()
      (xygit-tests--commit "one" '("a.txt" "1\n"))
      (xygit-tests--write "a.txt" "2\n")
      (xygit-tests--open)
      (xygit-tests--goto "変更 a.txt")
      (ed::xygit-stage)
      (list (xygit-tests--git "status" "--short")
	    (handler-case (ed::xygit-do ed::xygit-repo '("no-such-command"))
	      (error (c) (and (string-match "失敗しました" (si:*condition-string c)) t))))))
  => ("M  a.txt" t))

(deftest xygit-local-askpass-does-not-use-tramp ()
  (without-xygit-tests-tramp
    (with-xygit-tests-repo ()
      (with-xygit-tests-answers (list "pw")
	(xygit-tests--job "\"$GIT_ASKPASS\" 'Password for x: '"))))
  => (t "pw\n"))


(deftest xygit-needs-tramp-for-wsl ()
  "tramp がなければ、WSL のリポジトリでは理由の分かるエラーにする"
  (with-fake-functions
      ((ed::modulep (name) nil)
       (find-load-path (name) nil))
    (handler-case (ed::xygit-require-tramp)
      (error (c) (and (string-match "tramp が必要です" (si:*condition-string c)) t))))
  => t)

(deftest xygit-console-prompt ()
  (mapcar #'ed::xygit-console-prompt-p
	  (list "me@h's password: " "x\nEnter passphrase for key 'k': "
		"Are you sure (yes/no/[fingerprint])? " "Receiving objects: 10%" "password: \ndone"))
  => (t t t nil nil))
