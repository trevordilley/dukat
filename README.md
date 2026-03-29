# 概要
TypeScript定義ファイルをKotlin宣言に変換するコンバーター

実行にはJRE 1.6以上が必要です。Kotlin 1.1以上に対応するKotlinファイルを生成します（生成された宣言は最新の安定版コンパイラでテストされています）

# インストール方法

最も簡単な方法は、[npm](https://www.npmjs.com/package/dukat)から最新版をインストールすることです：
```shell
npm install -g dukat
```

# 使い方

```shell
dukat [<オプション>] <d.tsファイル>
```

指定可能なオプション：
```shell
    -p  <修飾パッケージ名>            生成ファイルのパッケージ名（デフォルトではfilename.d.tsがfilename.d.ktにリネームされます）
    -m  String                      @file:JsModuleアノテーション値として使用する値を指定します
    -d  <パス>                       変換された宣言ファイルの出力先ディレクトリ（デフォルトではカレントディレクトリに生成されます）
    -v, -version                    バージョンを表示
```

# セットアップとビルド方法

1. このプロジェクトをクローン
  ```shell
  # Windowsベースのプラットフォームでは以下を設定してください: `git config core.autocrlf true`
  git clone <このプロジェクトのURL>
  ```

2. ビルド

 ```shell
 ./gradlew build
 ```

3. （任意）ユニットテストの実行

```shell
./gradlew test -Pdukat.test.failure.always
```

# 最近の変更点

### [0.0.20] - 2019年10月10日
 このリリースでは、idlターゲットは実験的ではなくなりました。ただし、主な目的は変わらず、
 Kotlin/JSの今後のリリースに向けた標準ライブラリの生成です。

 - [idl] レコード型、部分名前空間のサポート
 - [idl] ミックスインと列挙型の軽微な改善
 - [idl] ([#124](https://github.com/Kotlin/dukat/issues/124)) [KEEP-45](https://github.com/Kotlin/KEEP/issues/45)に準拠し、常にpublic可視性修飾子を表示
 - Pick<T, K>をAnyに変換（Tが実際に型パラメータの場合）
 - [#129 - デフォルト値が型パラメータでない場合、デフォルト値を持つジェネリックパラメータの変換に失敗する問題](https://github.com/Kotlin/dukat/issues/129)

#### [0.0.19] - 2019年9月30日
 - [名前空間付きエイリアスが変換時に失われる問題](https://github.com/Kotlin/dukat/issues/119)
 - 継承句、制約パラメータにおけるエンティティの正しいエスケープ処理
 - パラメータなしのtoStringメソッドはすべてoverride
 - [ラムダ型のジェネリックパラメータ情報が失われる問題](https://github.com/Kotlin/dukat/issues/118)
   他のジェネリックパラメータを指すデフォルト値を持つジェネリックパラメータのサポート

[完全な変更履歴はこちら](https://github.com/Kotlin/dukat/blob/master/CHANGELOG.md)

# 関連リンク

- [TypeScript型定義](https://github.com/DefinitelyTyped/DefinitelyTyped)
