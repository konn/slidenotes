# 充足可能性ソルバ (SAT ソルバ) の原理 リターンズ — `slidenotes` 版

`slidenotes` の独立スライドプロジェクト構成（カスタム Haskell / Dunai FRP ウィジェット + 専用 Wasm ランタイム）の実例です。コアライブラリ (`slidenotes-frp` / `slidenotes-runtime`) を一切汚染せず、このディレクトリ単体の Cabal パッケージ `cdcl-slides` として 3 つのインタラクティブデモを実装・テスト・Wasm ビルドしています。

## 収録インタラクティブデモ（Pure Haskell → Wasm）

1. **`CDCLCutDemo`（多段 Backtrack 含意グラフのフリーハンドカット実験）**:
   マウス／タッチでグラフ上に自由な曲線を引くと、有効なカットか判定し、対応する学習節・UIP / 1-UIP 判定・Backjump 先レベルをリアルタイム表示（Cut A / Cut B / 2-UIP / Cut C プリセット付き）。
2. **`CDCLResolutionDemo`（導出の繰り返しによる 1-UIP 学習節生成アニメーション）**:
   スライドのクリック送り・ステップボタンの両方に連動し、含意グラフ上の注目頂点と導出規則（`12` 消去 → `11` 消去 → `1-UIP` 完成）を段階表示。
3. **`TseitinCnfDemo`（Tseitin 変換 AST ↔ CNF 双方向ホバー）**:
   構文木の各ノード（`n₀`, `n₁`, `n₂`, `P`, `Q`, `R`）や CNF の各節にカーソルを合わせる（またはクリック固定する）と、対応する節・ノードが双方向にハイライト。

## テスト・ビルド・起動方法

```sh
# 1. ネイティブ GHC でカスタムウィジェットのテストを実行
cd examples/cdcl-sat-solvers
cabal test -j5 cdcl-slides --test-show-details=direct

# 2. カスタム Wasm ランタイムをビルド (_build/wasm/slidenotes-runtime.wasm)
bash ./build-wasm.sh

# 3. リポジトリルートからスライドをビルドまたはライブ配信
cd ../..
cabal run -j5 slidenotes -- build examples/cdcl-sat-solvers/slides.md -o _build/cdcl-dist
cabal run -j5 slidenotes -- serve examples/cdcl-sat-solvers/slides.md -o _build/cdcl-dist --port 3030
```
