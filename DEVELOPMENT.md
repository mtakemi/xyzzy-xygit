# xyzzy-xygit の開発

使い方は [README.md](README.md) にあります。

## テスト

`XYZZY` に xyzzy のリポジトリ（ビルド済み）の場所を設定して、`run-tests.bat` を実行します。一時フォルダにリポジトリを作って、実際の git で確かめます。

```bat
set XYZZY=C:\src\xyzzy
run-tests.bat
```

リモートと WSL のテストは、[xyzzy-tramp](https://github.com/mtakemi/xyzzy-tramp) のリポジトリが隣のフォルダ（`..\xyzzy-tramp`）にあるときだけ実行します。

## 開発の流れ

`main` は、公開した内容だけを置くブランチです。直接コミットせず、バージョンごとの `release/vX.Y.Z` で開発し、PR で `main` に入れて公開します。保守するのは最新版だけです。

次の例は、1.0.3 を公開したあと、1.0.4 を作って公開するときのものです。

### 1. 次の版を始める

```
git switch main
git pull --ff-only
git switch -c release/v1.0.4
```

最初のコミットで、次のように書き換えます。

- `packages.l` の `version` を上げ、`time` を `(get-universal-time)` の値にします。`time` が増えると「更新あり」と判定されます。
- `packages.l` の `changes` を「(未定)」にします。前の版の変更は消します。
- `CHANGELOG.md` の先頭に `## 1.0.4` の項目を作り、「リリース日: 未定」と書きます。

すぐに push して、下書きの PR を作ります。変更の一覧と CI の結果は、この PR で見ます。

```
git commit -am "1.0.4 の開発を始める"
git push -u origin release/v1.0.4
gh pr create --repo mtakemi/xyzzy-xygit --base main --head release/v1.0.4 --draft --title "v1.0.4"
```

### 2. 開発する

修正は release ブランチに直接コミットし、`CHANGELOG.md` にも書きます。`feature/...` や `fix/...` のブランチは、大きな変更や、入れる版が決まっていない変更にだけ使います。

### 3. リリースする

1. 手元でテストを実行します。CI はテストを実行しません。確かめるのは、zip を作れることと、版の上げ忘れがないことだけです。
2. `CHANGELOG.md` にリリース日を入れ、`packages.l` の `changes` に主な変更を書き、`time` を今の値にして push します。
3. CI の成功を確かめて、下書きを解除し、マージコミットで `main` に入れます。squash と rebase は使いません。

   ```
   gh pr checks release/v1.0.4 --repo mtakemi/xyzzy-xygit
   gh pr ready release/v1.0.4 --repo mtakemi/xyzzy-xygit
   gh pr merge release/v1.0.4 --repo mtakemi/xyzzy-xygit --merge
   ```

4. `main` のマージコミットに、版と同じ番号のタグを付けて push します。

   ```
   git switch main
   git pull --ff-only
   git tag -a v1.0.4 -m "v1.0.4"
   git push origin v1.0.4
   ```

5. GitHub Actions が、配布する zip と `packages.l` を作り、Release の下書きに付けます。内容を確かめて公開します。Release に付く `packages.l` は、このリポジトリのものに zip の URL と SHA-256 を加えたものです。

   ```
   gh release view v1.0.4 --repo mtakemi/xyzzy-xygit
   gh release edit v1.0.4 --repo mtakemi/xyzzy-xygit --draft=false --latest
   ```

6. [xyzzy-extensions](https://github.com/mtakemi/xyzzy-extensions) の一覧に、公開した版を載せます。利用者の NetInstaller に届くのは、この一覧を公開したときです。
7. 次の版の release ブランチを作ります（1 に戻ります）。

公開した版の release ブランチには、もうコミットしません。release ブランチは最新の 3 つを残し、古いものを消します。タグは消しません。

```
git push origin --delete release/vX.Y.Z
git branch -d release/vX.Y.Z
```

### 急ぎの修正を先に公開するとき

1.0.4 の開発中に、急ぎの修正を先に公開するときは、先に公開するほうを 1.0.4、開発中のものを 1.0.5 にします。

1. `main` から `fix/...` を作って直します。版を 1.0.4 に上げ、`CHANGELOG.md` にも書きます。

   ```
   git switch -c fix/shell-error main
   ```

2. `main` 宛ての PR を作り、「3. リリースする」と同じ手順で公開します。ブランチの名前は `fix/shell-error` に読み替えます。
3. 開発中のブランチから新しい番号のブランチを作り、`main` を取り込みます。

   ```
   git switch -c release/v1.0.5 release/v1.0.4
   git fetch origin
   git merge origin/main
   ```

   `packages.l` と `CHANGELOG.md` が競合したら、`version` を 1.0.5、`time` を今の値にします。`CHANGELOG.md` は、1.0.5 の項目の下に、公開した 1.0.4 の項目を残します。
4. `release/v1.0.5` を push して、新しい下書きの PR を作ります。前の PR は閉じて、公開に使わなかった `release/v1.0.4` は消します。

### 気を付けること

- タグの番号が `packages.l` の版と違うときや、内容を変えたのに版か `time` を上げ忘れたとき（公開中の Release と比べます）は、CI が失敗します。
- CI は、`main` への PR とタグの push で動きます。ブランチの push だけでは動きません。
- `.github` の 2 つのファイル（`make-release.py` と `release.yml`）は、[xyzzy-tramp](https://github.com/mtakemi/xyzzy-tramp) と同じ内容にしておきます。
- ファイルを増やしたときは、`packages.l` の `install-files` に、`xygit/` を付けて加えます（zip の中のフォルダの名前です。リポジトリでは直下に置きます）。コンパイルするものは、`ni-install.l` にも加えます。
- 公開した Release のファイルは差し替えず、公開した版のタグも変えないでください。直すときは、版を上げて新しい Release を作ります。

## zip を手元で作る

`dist` にできます。

```
docker run --rm -v "${PWD}:/w" -w /w python:3-slim python .github/make-release.py --repo mtakemi/xyzzy-xygit
```

## 配布したファイルの証明

zip と `packages.l` には、このリポジトリの CI で作ったことの証明（artifact attestation）を付けます。[GitHub CLI](https://cli.github.com/) で確かめられます。NetInstaller が確かめるのは SHA-256 だけです。

```
gh attestation verify xygit-1.0.2.zip --repo mtakemi/xyzzy-xygit
```
