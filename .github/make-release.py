#!/usr/bin/env python3
# Copyright (C) 2026 m.takemi
# SPDX-License-Identifier: GPL-3.0-or-later
"""NetInstaller で配布する zip と、その SHA-256 を書いた packages.l を作る。

    python3 .github/make-release.py --repo OWNER/REPO [--tag v1.0.0] [--previous 前の packages.l]

リポジトリの packages.l のパッケージごとに、install-files に書いたファイルを入れた
NAME-VERSION.zip を dist/ に作る。zip の中では NAME/ のフォルダに入れるので、install-files
には NAME/ を付けて書く (付けないものは、zip でもフォルダに入れない)。dist/packages.l は、
packages.l に file、src、sha256 を加えたもの。zip は無圧縮で、日時は packages.l の time に
する。ファイルの内容が同じなら、いつ作っても同じ zip (同じハッシュ) になる。

タグは、packages.l の版の前に v を付けたもの。--tag を省くとそれを使い、違うものを指定すると
エラーにする。
"""
import argparse
import datetime
import hashlib
import io
import pathlib
import re
import sys
import zipfile

ROOT = pathlib.Path(__file__).resolve().parent.parent
TOKEN = re.compile(r'\s+|;[^\n]*|(?P<open>\()|(?P<close>\))|(?P<dot>\.(?=\s))'
                   r'|"(?P<str>(?:[^"\\]|\\.)*)"|(?P<int>-?\d+)', re.S)
JST = datetime.timezone(datetime.timedelta(hours=9))


def fail(message):
    sys.exit(f"error: {message}")


def parse(text):
    """packages.l を読み、(値, 終わりの位置) のリストを返す。リストは tuple、文字列は str。"""
    stack, pos = [[]], 0
    while pos < len(text):
        m = TOKEN.match(text, pos)
        if not m:
            fail(f"packages.l: 読めない文字があります: {text[pos:pos + 20]!r}")
        pos = m.end()
        if m.group("open"):
            stack.append([])
        elif m.group("close"):
            if len(stack) == 1:
                fail("packages.l: 閉じ括弧が多すぎます")
            done = tuple(stack.pop())
            stack[-1].append((done, pos))
        elif m.group("str") is not None:
            stack[-1].append((re.sub(r"\\(.)", r"\1", m.group("str"), flags=re.S), pos))
        elif m.group("int"):
            stack[-1].append((int(m.group("int")), pos))
    if len(stack) != 1:
        fail("packages.l: 括弧が閉じていません")
    return stack[0]


def packages(text):
    """パッケージごとに、{項目: (値のリスト, 項目の終わりの位置)} を返す。"""
    for entry, _ in parse(text):
        if entry and entry[0][0] == "packages":
            return [{item[0][0]: ([v for v, _ in item[1:]], end) for item, end in app}
                    for app, _ in entry[1:]]
    fail("packages.l: packages がありません")


def value(app, key):
    if key not in app or len(app[key][0]) != 1:
        fail(f"packages.l: {key} がないか、正しくありません")
    return app[key][0][0]


def source(app, name):
    """zip での名前 NAME に当たる、リポジトリのファイルを返す。"""
    return ROOT / name.removeprefix(value(app, "name") + "/")


def make_zip(app):
    date = (datetime.datetime(1900, 1, 1, tzinfo=datetime.timezone.utc)
            + datetime.timedelta(seconds=value(app, "time"))).astimezone(JST)
    out = io.BytesIO()
    with zipfile.ZipFile(out, "w", zipfile.ZIP_STORED) as z:
        for pair in app["install-files"][0]:
            name = pair[0][0]
            path = source(app, name)
            if not re.fullmatch(r"[A-Za-z0-9_-][A-Za-z0-9._-]*(/[A-Za-z0-9_-][A-Za-z0-9._-]*)*", name) \
                    or not path.is_file() or path.is_symlink():
                fail(f"install-files の {name} がないか、正しくありません")
            info = zipfile.ZipInfo(name, date.timetuple()[:6])
            info.create_system = 0      # 作る OS で変わらないようにする
            z.writestr(info, path.read_bytes())
    return out.getvalue()


def check_listed(apps):
    """install-files に書き忘れた .l がないことを確かめる。"""
    listed = {source(app, pair[0][0]).relative_to(ROOT).as_posix()
              for app in apps for pair in app["install-files"][0]}
    for folder in sorted({(ROOT / name).parent for name in listed}):
        for path in sorted(folder.glob("*.l")):
            name = path.relative_to(ROOT).as_posix()
            if name not in listed and name != "packages.l" and not name.endswith("-tests.l"):
                fail(f"{name} が install-files にありません")


def check_previous(app, digest, previous):
    """内容を変えたのに、版と time を上げ忘れていないことを確かめる。"""
    name = value(app, "name")
    for old in previous:
        if value(old, "name") != name or value(old, "sha256") == digest:
            continue
        if value(app, "version") == value(old, "version") or value(app, "time") <= value(old, "time"):
            fail(f"{name}: 内容が前の Release と違います。version と time を上げてください")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--tag")
    parser.add_argument("--repo", required=True)
    parser.add_argument("--previous", type=pathlib.Path)
    args = parser.parse_args()
    if not re.fullmatch(r"[\w.-]+/[\w.-]+", args.repo):
        fail("repo が正しくありません")
    text = (ROOT / "packages.l").read_bytes().decode("utf-8")
    apps = packages(text)
    previous = packages(args.previous.read_bytes().decode("utf-8")) if args.previous else []
    check_listed(apps)
    tag = args.tag if args.tag is not None else f"v{value(apps[0], 'version')}"
    for app in apps:
        if tag != f"v{value(app, 'version')}":
            fail(f"タグ {tag} が、packages.l の {value(app, 'name')} の版 {value(app, 'version')} と違います")
    dist = ROOT / "dist"
    dist.mkdir(exist_ok=True)
    result = text
    for app in reversed(apps):          # 位置がずれないように、後ろから書き込む
        name, version = value(app, "name"), value(app, "version")
        if not re.fullmatch(r"[A-Za-z0-9_-]+", name) or not re.fullmatch(r"[A-Za-z0-9._-]+", version):
            fail(f"{name} {version}: 名前か版に使えない文字があります")
        if {"file", "src", "sha256"} & app.keys():
            fail(f"{name}: file、src、sha256 は、このスクリプトが書くので消してください")
        data = make_zip(app)
        digest = hashlib.sha256(data).hexdigest()
        check_previous(app, digest, previous)
        file = f"{name}-{version}.zip"
        (dist / file).write_bytes(data)
        end = app["time"][1]
        result = (result[:end]
                  + f'\n  ("file" . "{file}")'
                  + f'\n  ("src" . "https://github.com/{args.repo}/releases/download/{tag}/{file}")'
                  + f'\n  ("sha256" . "{digest}")'
                  + result[end:])
        print(f"{digest}  {file}")
    (dist / "packages.l").write_bytes(result.encode("utf-8"))


main()
