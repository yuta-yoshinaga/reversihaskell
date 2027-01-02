# ReversiHaskell

[![CI](https://github.com/yuta-yoshinaga/reversihaskell/actions/workflows/ci.yml/badge.svg?branch=develop)](https://github.com/yuta-yoshinaga/reversihaskell/actions/workflows/ci.yml)
[![Release](https://img.shields.io/github/v/release/yuta-yoshinaga/reversihaskell)](https://github.com/yuta-yoshinaga/reversihaskell/releases)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

ブラウザで遊べるリバーシです。ルールの判定と CPU の思考は、Haskell で書いたサーバーが行います。

**[遊んでみる](https://reversihaskell.onrender.com/)**（しばらくアクセスがないとサーバーが止まるため、最初の表示に時間がかかることがあります。サーバーが止まっても、同じブラウザなら続きから遊べます）

<img src="docs/images/board.png" alt="対局中の画面" width="480">

## できること

- CPU との対戦（弱い・普通・やや強い・強い、先手か後手を選択）と、1 台での二人対戦
- 6×6 から 16×16 までの盤
- 置ける場所と、裏返せる石の数の表示
- 待った、棋譜の表示、対局の再開
- 直前に置かれた石の印と、CPU の強さごとの戦績（待ったを使わず、最後まで打った対局だけを数えます）
- ゲーム速度、終了アニメーション、色とテーマの変更
- キーボードでの操作

設定と戦績はブラウザに保存されます。同じブラウザならページを再読み込みしても対局を続けられます。

## 動かし方

### Haskell で動かす

GHC 9.12.4 と cabal 3.14 以降が必要です。libgmp と zlib の開発用ファイルも必要です。リポジトリの直下で実行します。

```sh
cabal update
PORT=8080 cabal run exe:server
```

<http://localhost:8080/> を開きます。`PORT` を省略すると 80 番ポートを使います。

### Docker で動かす

```sh
docker build -t reversihaskell .
docker run --rm -p 8080:8080 reversihaskell
```

## 仕組み

ブラウザは操作をサーバーに送り、サーバーは判定と CPU の手を進めて JSON を返します。対局はメモリ上のセッションに保存します。セッションは最後の利用から 24 時間で期限切れになり、最大 10,000 件まで保持します。セッションが失われたときは Cookie に保存した対局から作り直します。

各層は同じパッケージ内の独立したライブラリです。依存の向きに反する参照はビルドで拒否されます。

| 場所 | 役割 |
|---|---|
| `app/` | サーバーの起動処理 |
| `src/domain/` | リバーシのルール、CPU、対局の状態 |
| `src/usecase/` | 対局操作のユースケース |
| `src/adapter/` | リクエストの解釈と応答の組み立て |
| `src/web/` | HTTP ルート、Cookie、セッション、静的ファイル |
| `public/` | 画面（HTML、CSS、JavaScript） |

ドメインは副作用を持ちません。対局は不変の値として扱います。乱数の選択は `Picker m` から受け取り、探索では `ST` 内の unboxed mutable array を使います。HTTP には warp/wai、設定の読み込みには aeson を使います。同時に CPU が考える対局数はプロセッサ数まで（最大 4）です。

`public/` は reversigo v2.0.0 の複製です。`index.html` の 2 行が異なります。`scripts/shared-page.sh check` で確認できます。画面を直すときは reversigo 側を直してください。

`test/golden/` には Go 版との照合用データがあります。乱数を固定して記録した 102 局、8,092 手順の応答と Cookie を、バイト単位で照合します。

コードの説明は [API ドキュメント](https://yuta-yoshinaga.github.io/reversihaskell/) で読めます。`develop` にマージするたびに更新されます。

### Go 版との違い

- セッションの保存先はファイルではなくメモリです
- 形式 1 の Cookie は読み込みません
- `/version` は `RENDER_GIT_COMMIT` の値を返します
- `para` の名前は大文字と小文字を区別し、`null` の値を受け付けません
- `para` は 4,096 文字までです
- 整数は `1.0` のような表記でも受け付けます
- 要求本文の上限は 1 MiB です。操作はフォーム本文だけから読み取ります
- `/` が受け付けるのは GET と HEAD だけです
- 進まない接続は 180 秒後に閉じます。停止時は最長 5 秒待ちます

## ほかの版

同じリバーシを、ほかの言語でも作っています。

[Go](https://github.com/yuta-yoshinaga/reversigo) ／ [Swift](https://github.com/yuta-yoshinaga/reversiswift) ／ [Rust](https://github.com/yuta-yoshinaga/reversirust) ／ [Ruby](https://github.com/yuta-yoshinaga/reversiruby) ／ [PHP](https://github.com/yuta-yoshinaga/reversiphp) ／ [Python](https://github.com/yuta-yoshinaga/ReversiPython) ／ [Java](https://github.com/yuta-yoshinaga/reversijava) ／ [Java（Spring Boot）](https://github.com/yuta-yoshinaga/reversispring) ／ [Node.js](https://github.com/yuta-yoshinaga/reversinodejs) ／ [ASP.NET Core](https://github.com/yuta-yoshinaga/ReversiAspDotNetCore) ／ [Zig](https://github.com/yuta-yoshinaga/reversizig) ／ [Kotlin](https://github.com/yuta-yoshinaga/reversikotlin) ／ [Elixir](https://github.com/yuta-yoshinaga/reversielixir) ／ [C](https://github.com/yuta-yoshinaga/reversic) ／ [C++](https://github.com/yuta-yoshinaga/reversicplusplus) ／ [D](https://github.com/yuta-yoshinaga/reversid) ／ [Objective-C](https://github.com/yuta-yoshinaga/reversiobjectivec) ／ [COBOL](https://github.com/yuta-yoshinaga/reversicobol)

黒、白、青、赤の 4 色で遊ぶ版もあります。

[4 色の Java](https://github.com/yuta-yoshinaga/reversi4colorjava) ／ [4 色の PHP](https://github.com/yuta-yoshinaga/reversi4colorphp)

PC に入れて遊ぶアプリもあります。

2 色: [Electron（Windows・Mac・Linux）](https://github.com/yuta-yoshinaga/electron_reversi) ／ [WPF（Windows）](https://github.com/yuta-yoshinaga/reversiwpf) ／ [Windows Forms（Windows）](https://github.com/yuta-yoshinaga/reversiform)

4 色: [Electron（Windows・Mac・Linux）](https://github.com/yuta-yoshinaga/electron_reversi4color) ／ [WPF（Windows）](https://github.com/yuta-yoshinaga/reversi4colorwpf) ／ [Windows Forms（Windows）](https://github.com/yuta-yoshinaga/reversi4colorform)

ブラウザで遊ぶ版と Electron 版は、共通の画面を使っています。

## 開発

| コマンド | 内容 |
|---|---|
| `cabal test all` | 全テスト |
| `./.claude/receipt-check.sh` | ビルドと全テスト（GHC が無ければ Docker で実行） |
| `scripts/coverage.sh` | 式カバレッジ 80% 以上を確認 |
| `scripts/hooks-test.sh` | 共有フックの試験 |
| `scripts/shared-page.sh check` | 共通画面の複製を確認 |
| `scripts/smoke-image.sh reversihaskell` | Docker イメージを確認 |
| `scripts/api-docs.sh` | API ドキュメントを `_site/` に作成 |

ほかのコマンドと開発の決まりは [CLAUDE.md](CLAUDE.md) にあります。変更は `develop` 向けの Pull Request で送ってください。

`master` にマージすると[本番環境](https://reversihaskell.onrender.com/)に反映され、[Release](https://github.com/yuta-yoshinaga/reversihaskell/releases) も作られます。

## コントリビューション

コントリビューション歓迎です！手順は [CONTRIBUTING.md](CONTRIBUTING.md) を参照してください。

1. Fork する
2. `develop` からブランチを作る (`git switch -c feat/amazing-feature`)
3. コミットする (`git commit -m 'feat: add amazing feature'`)
4. push する (`git push origin feat/amazing-feature`)
5. `develop` へ Pull Request を送る

## ライセンス

[MIT](LICENSE)
