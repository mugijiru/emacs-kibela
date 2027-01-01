# Kibela Emacs パッケージ - エージェント向けガイド

## ファイル構成

- `kibela.el` — 記事や一覧の操作
- `kibela-auth.el` — 認証設定とチーム切り替え
- `kibela-request.el` — Kibela API リクエスト
- `kibela-markdown-mode.el` — 記事の Markdown 編集
- `test/` — ERT テスト

## 計画書を読む

計画書は `.agents/plans/` 配下に置く。
依頼に計画書のファイル名があれば、検索コマンドを使わず、
その名前を付けたパスを直接読む。

たとえば `refactor-split-kibela.md` が指定された場合は、
次のコマンドで内容を確認する。

```sh
sed -n '1,240p' .agents/plans/refactor-split-kibela.md
```

この直接読み込みで失敗した場合は、同じパスの存在を一度確認する。
たとえば次のコマンドを使う。

```sh
test -f .agents/plans/refactor-split-kibela.md
```

見つからなければ他の場所を繰り返し検索せず、計画書が見つからないと報告する。
ファイル名の指定がない場合に限り、次で候補を列挙する。

```sh
rg --files .agents/plans -g '*.md'
```

## まず始めるには

```sh
# 開発用依存パッケージをインストールしてテストを実行する
# （Emacs 31.1 以上と Eask snapshot が必要）

# クリーンアップ、開発用依存パッケージのインストール、
# コンパイル、テストを実行する

eask clean all

eask install-deps --dev

eask compile

eask test ert-runner
```

## テストを 1 件だけ実行する

```sh
# test-name は ERT テスト名全体に置き換える
# 例: test-kibela-switch-team/select-team

# シェルで実行する

eask test ert-runner -- --test=test-name
```

`--test` フラグは **ert-runner** に渡されます。
テストファイルを読み込み、指定したテストだけを実行します。

## lint とコードスタイル

```sh
# パッケージの基本的な lint
# （パッケージメタデータや docstring などを確認）
eask lint package

# インデントを厳密に確認する
# （標準外のインデントがあると失敗）
eask lint indent --strict

# checkdoc を厳密に実行する
# （;;; コメントが正しく書かれているか確認）
eask lint checkdoc --strict

# 外部の lint ツールによる追加チェック

eask lint elint

eask lint elisp-lint
```

これらの lint はすべて CI でも実行されます。

## パッケージをビルドする

```sh
eask package
```

## 開発用依存パッケージ

| パッケージ | 用途 | 備考 |
|---------|-------|-------|
| `ert-runner` | ERT テストの実行 | `ert-runner-run` コマンドを提供 |
| `noflet` | テストで関数をスタブ化 | `kibela-test--use-response-stub` で使用 |
| `undercover` | カバレッジ計測 | `coverage/coverage.json` を生成 |
| `with-simulated-input` | テストで入力をシミュレート | `kibela-switch-team` のテストで使用 |

## 実行時の設定

このパッケージは Kibela 用の Emacs Lisp クライアントです。
主な設定変数は次のとおりです。

- `kibela-auth-list` — `("NAME" "TEAM" "ACCESS_TOKEN")` のリスト。
  認証に使うため、init ファイルで設定します。
- `kibela-per-page` — 1 ページあたりの記事取得件数
  （デフォルトは 40、最大 50 を推奨）。
- `kibela-default-group` — デフォルトグループのキャッシュ。
  チームを切り替えるとクリアされます。

## CI ワークフロー

CI ワークフローを変更する場合は `.github/workflows/test.yml` を確認してください。

---

**注意**: `Eask` の `script "test"` はプレースホルダーで、
常にエラーで終了します。
`eask test ert-runner` を明示して実行してください。
