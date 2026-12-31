# xyzzy-xygit の開発

使い方は [README.md](README.md) にあります。

## テスト

`XYZZY` に xyzzy のリポジトリ（ビルド済み）の場所を設定して、`run-tests.bat` を実行します。一時フォルダにリポジトリを作って、実際の git で確かめます。

```bat
set XYZZY=C:\src\xyzzy
run-tests.bat
```

リモートと WSL のテストは、[xyzzy-tramp](https://github.com/mtakemi/xyzzy-tramp) のリポジトリが隣のフォルダ（`..\xyzzy-tramp`）にあるときだけ実行します。

## 公開するとき

`v1.1.0` のように、版と同じ番号のタグを push すると、GitHub Actions（`.github/workflows/release.yml`）が、配布する zip と `packages.l` を作り、Release の下書きに付けます。Release に付く `packages.l` は、このリポジトリのものに zip の URL と SHA-256 を加えたものです。

1. `CHANGELOG.md` に変更を書き、`packages.l` の `version`、`time`、`changes`（主なものだけ）を書き換えて push します。`time` は `(get-universal-time)` の値で、これが増えると「更新あり」と判定されます。
2. タグを付けて push します。

   ```
   git tag -a v1.1.0 -m "v1.1.0"
   git push origin v1.1.0
   ```

3. できた下書きの内容を確かめて、GitHub の画面で公開します。
4. [xyzzy-extensions](https://github.com/mtakemi/xyzzy-extensions) の一覧に、公開した版を載せます。利用者の NetInstaller に届くのは、この一覧を公開したときです。

- 内容を変えたのに版を上げ忘れると、CI が失敗します（公開中の Release と比べます）。
- ファイルを増やしたときは、`packages.l` の `install-files` に、`xygit/` を付けて加えます（zip の中のフォルダの名前です。リポジトリでは直下に置きます）。コンパイルするものは、`ni-install.l` にも加えます。
- 公開した Release のファイルは差し替えないでください。直すときは、版を上げて新しい Release を作ります。

zip を作るところだけを手元で試すこともできます。`dist` にできます。

```
docker run --rm -v "${PWD}:/w" -w /w python:3-slim python .github/make-release.py --tag v1.1.0 --repo mtakemi/xyzzy-xygit
```

zip と `packages.l` には、このリポジトリの CI で作ったことの証明（artifact attestation）を付けます。[GitHub CLI](https://cli.github.com/) で確かめられます。NetInstaller が確かめるのは SHA-256 だけです。

```
gh attestation verify xygit-1.1.0.zip --repo mtakemi/xyzzy-xygit
```
