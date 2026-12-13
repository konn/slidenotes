---
title: "充足可能性ソルバ (SATソルバ) の原理 リターンズ"
layout: cover
class: section-cover
---

# 充足可能性ソルバ (SATソルバ) の原理

## リターンズ (2025-03-09)

**Hiromi ISHII**  
Tsukuba Computer Mathematics Seminar 2025  
[https://u.konn-san.com/cdcl25](https://u.konn-san.com/cdcl25)

---
class: section-cover
---

# 1. 充足可能性ソルバ (SATソルバ) の原理

---
incremental: true
incremental-depth: 1
---

## 本日の話題：充足可能性問題と SAT ソルバ

- **充足可能性問題**：与えられた **命題論理式** が **充足可能** か判定する問題
  - **命題論理式**：命題変数 $P_1, \ldots, Q_1, \ldots$ を $\land$（かつ）、$\lor$（または）、$\to$（ならば）、$\lnot$（でない）で結んで得られる論理式
  - **（古典的）充足可能性**：与えられた式を真とするような、命題変数への真偽値 $1$（真）または $0$（偽）の割り当てが存在するか？
- 充足可能性（**SAT**isfiability）を略して **SAT** と呼ぶ。
- **NP-完全**：総当たりで解ける任意の問題が SAT に帰着できる
  - 本来 $\SAT$ は判定問題だが、具体的な求解まで含めて $\SAT$ と呼ぶ事が多い
- 色々な問題が SAT（やその拡張である SMT ソルバ）で解け、実用上も重要（数理最適化ソルバにも応用）

---

## SAT で解ける問題の例：論理パズル

::: {.widget name="Box" color="blue" label="問題：三人の島民 [Smullyan 2008]"}
常に嘘だけをいう嘘吐きと、真実だけをいう正直者だけが住む島で、A, B, C 三人の島民に出会った。彼らのいうことには：

- **A**：「B と C はどちらも正直者だ」
- **B**：「A は嘘吐きで、C は正直者だ」

A, B, C はそれぞれ正直者か、嘘吐きか？
:::

---

## 三人の島民：回答

- $A, B, C$ を「A / B / C が正直者」を表す命題変数とし、$(\mathrm{PA}) \land (\mathrm{PB})$ を充足する解を求める：
  $$(\mathrm{PA}): A \longleftrightarrow B \land C, \qquad (\mathrm{PB}): B \longleftrightarrow \lnot A \land C.$$
- 真理表を書いてみると、**全員嘘吐き**だとわかる（数独などのパズルも $\SAT$ で解ける → おまけ参照）。

::: {.truth-grid}
| $A$ | $B$ | $C$ | $(\mathrm{PA})$ | $(\mathrm{PB})$ | $(\mathrm{PA})\land(\mathrm{PB})$ |
|:---:|:---:|:---:|:---:|:---:|:---:|
| 1 | 1 | 1 | 1 | 0 | 0 |
| 1 | 1 | 0 | 0 | 0 | 0 |
| 1 | 0 | 1 | 0 | 1 | 0 |
| 1 | 0 | 0 | 0 | 1 | 0 |

| $A$ | $B$ | $C$ | $(\mathrm{PA})$ | $(\mathrm{PB})$ | $(\mathrm{PA})\land(\mathrm{PB})$ |
|:---:|:---:|:---:|:---:|:---:|:---:|
| 0 | 1 | 1 | 0 | 1 | 0 |
| 0 | 1 | 0 | 1 | 0 | 0 |
| 0 | 0 | 1 | 1 | 0 | 0 |
| **0** | **0** | **0** | **1** | **1** | **1** |
:::

---

## SAT で解ける問題の例：命題論理の定理自動証明

- SAT ソルバは定理の自動証明にも使える

::: {.widget name="Box" color="blue" label="定理：古典命題論理の完全性定理および健全性定理 (Gödel)"}
任意の古典命題論理式 $\phi$ に対し、$\phi$ がどんな真偽値の割り当てに対しても真であることと、$\phi$ が証明可能であることは同値である。
:::

::: {.widget name="Box" color="green" label="系：証明可能性の特徴付け"}
任意の古典命題論理式 $\phi$ が証明可能である必要十分条件は、$\lnot \phi$ が充足可能でないことである。
:::

- $\lnot \phi$ が充足可能でない事がわかれば、$\phi$ が証明できたことになる！

---
incremental: true
incremental-depth: 1
---

## SAT で解ける問題の例：SMT ソルバへ

- SAT だけでも強力だが、更に **述語論理**（$\forall, \exists$）や個別理論に拡張した **SMT (SAT Modulo Theories) ソルバ**（Z3, cvc5 等）の研究も盛ん
- SMT で扱える理論の例：線型計画法、整数計画問題、同値関係、配列など
  - 工学的にも重要（数理最適化・定理証明系での自動補題証明など）
- SMT は SAT ソルバと外部の理論ソルバを協業させて解くため、**SAT を如何に速く解くか** が SMT の実装にも重要（今回は SMT の詳細は扱いません）

---
class: section-cover
---

# 2. SAT ソルバの原理

---
incremental: true
incremental-depth: 1
---

## SAT は「難しい」

- すべての命題変数の真偽値割り当てを **総当たり** して真理表を作れば原理的には解ける
  - 命題変数 $n$ 個に対して **$2^n$ 通り** の場合分けが必要
- 実は「総当たりで解ける問題」は全て SAT に帰着できる（$\SAT$ は **$\NP$-完全**）
  - $P \neq \NP$ 予想が正しければ、本質的に効率的な解法は存在しない
- それでも **実用的な問題に対し十分速い** 手法が研究されている
  - 以下では主流な **CDCL 法** の原理を紹介する（参考文献 [1, 3, 4, 5]）

---

## 連言標準形（CNF）

- SAT ソルバは **連言標準形 (CNF)** の論理式を扱うことが多い
  - 例：$(P \lor \lnot Q \lor R) \land (Q \lor \lnot R) \land (R) \land (S \lor \lnot T)$

::: {.widget name="Box" color="blue" label="定義：CNF"}
1. 命題変数 $P_i$ とその否定 $\lnot P_i$ を合わせて **リテラル** と呼ぶ。
2. 0 個以上のリテラル $l_i$ を「または」で繋いだ $l_0 \lor \cdots \lor l_{k-1}$ を **節 (clause)** と呼ぶ。
3. 0 個以上の節 $C_i$ を「かつ」で繋いだ $C_0 \land \cdots \land C_{m-1}$ を **連言標準形 (CNF)** と呼ぶ。

*注意*：空の節は **矛盾** に、空の CNF は **恒真** に対応する。
:::

- 任意の古典命題論理式は CNF（充足同値な 3-CNF）へ変換可能 → 以下 CNF の SAT のみ考える

---
incremental: true
incremental-depth: 1
---

## DPLL: CDCL の祖先

- CDCL の基礎は Davis–Putnam–Logemann–Loveland (**DPLL**) アルゴリズム
- 基本戦略：CNF の節やリテラルを **削れるまで削ってから** 場合分けする
  - 充足された節は削除（節が空になれば充足可能）／偽リテラルは節から削除（空節が出たら充足不能）
- 適用する規則：
  - **単位節伝播 (Unit Propagation)**：単一リテラルの節 $(l)$ があれば $l \equiv 1$ と確定し $\lnot l$ を削除
  - **Decide**：他規則が使えないときリテラルを 1 つ選んで仮決め。矛盾したら巻き戻し (**Backtrack**) て否定で確定
  - **純リテラル**：肯定か否定しか現れないリテラルを真にする（コスト面から現代実装では省略されることが多い）

---

## DPLL の動作例

$(\lnot P_1 \lor P_2) \land (P_3 \lor P_4) \land (\lnot P_5 \lor \lnot P_6) \land (\lnot P_2 \lor \lnot P_5 \lor P_6)$ を略記 $(\widebar{1}, 2)(3, 4)(\widebar{5}, \widebar{6})(\widebar{2}, \widebar{5}, 6)$ で追う（[Zeljić 2019]）：

| 手順 | 節の状態（緑: 真 / 灰: 偽 / 赤: 矛盾） | 割り当て列 |
|---|---|---|
| 初期 | $(\widebar{1}, 2)(3, 4)(\widebar{5}, \widebar{6})(\widebar{2}, \widebar{5}, 6)$ | $\varepsilon$ |
| $\Decide\; 1$ | $(\fflit{\widebar{1}}, 2)(3, 4)(\widebar{5}, \widebar{6})(\widebar{2}, \widebar{5}, 6)$ | $\dec{1}$ |
| $\UnitProp\; 2$ | $(\fflit{\widebar{1}}, \ttlit{2})(3, 4)(\widebar{5}, \widebar{6})(\widebar{2}, \widebar{5}, 6)$ | $\dec{1}, 2$ |
| $\Decide\; 3$ | $(\fflit{\widebar{1}}, \ttlit{2})(\ttlit{3}, 4)(\widebar{5}, \widebar{6})(\fflit{\widebar{2}}, \widebar{5}, 6)$ | $\dec{1}, 2, \dec{3}$ |
| $\Decide\; 5$ | $(\fflit{\widebar{1}}, \ttlit{2})(\ttlit{3}, 4)(\fflit{\widebar{5}}, \widebar{6})(\fflit{\widebar{2}}, \fflit{\widebar{5}}, 6)$ | $\dec{1}, 2, \dec{3}, \dec{5}$ |
| $\UnitProp\; 6$ | $(\fflit{\widebar{1}}, \ttlit{2})(\ttlit{3}, 4)(\fflit{\widebar{5}}, \xxlit{\widebar{6}})(\fflit{\widebar{2}}, \fflit{\widebar{5}}, \ttlit{6})$ | $\dec{1}, 2, \dec{3}, \dec{5}, \xxlit{6}$ |
| $\Backtrack$ | $(\fflit{\widebar{1}}, \ttlit{2})(\ttlit{3}, 4)(\ttlit{\widebar{5}}, \widebar{6})(\fflit{\widebar{2}}, \ttlit{\widebar{5}}, 6)$ | $\dec{1}, 2, \dec{3}, \widebar{5}$ |

::: {.click click=1 anim=pop}
$\Rightarrow\; P_1 = P_2 = P_3 = 1,\; P_5 = 0$ で全節充足！
:::

---

## Backtrack しまくる DPLL の動作例

次の 9 節・12 変数の CNF を考える：

$$(\widebar{1},\widebar{2},\widebar{3},\widebar{4},5)(\widebar{3},\widebar{4},\widebar{6})(\widebar{5},6,\widebar{1},7)(\widebar{7},8)(\widebar{2},\widebar{7},9)(\widebar{8},\widebar{9},10)(\widebar{10},11)(\widebar{11},12)(\widebar{10},\widebar{2},\widebar{12})$$

::: {.compact}
- $\Decide\,[1\text{--}4]$ の後、$\UnitProp\,[5\text{--}11]$ が連鎖し、$12$ と $\widebar{12}$ で **矛盾**！
- DPLL は直近の決定 $\dec{4}$ を反転し $\widebar{4}$ へ **1 段階だけ Backtrack** する
- しかし再び $\Decide\,[5\text{--}7] \to \UnitProp\,[8\text{--}11] \to 12/\widebar{12}$ で同じ矛盾！
- さらに $7, 6, 5, 8, 10, 11$ と **延々と無関係な枝で Backtrack を繰り返してしまう**
:::

::: {.widget name="Callout" tail="left" click=1 anim=pop}
本当の原因は $4$ ではなく「$2$ と $10$ が同時に真であること」にある。矛盾の真因を学習して一気に戻れないか？
:::

---
incremental: true
incremental-depth: 1
---

## CDCL: Conflict-Driven Clause Learning

- DPLL は Backtrack で得られる情報が少なく、更に上へ戻ると確定情報も消えてしまう
- Backtrack は **1 段階ずつ** しか戻らないため、入れ子になった場合分けの上位に原因があると無駄な探索が爆発する
- **CDCL (矛盾からの節学習)**：矛盾から逆に辿って矛盾の「理由」を見つけ、**学習節 (learned clause)** として CNF に追加し、必要な深さまで **一気に巻き戻す (Backjump)**！

---
incremental: true
incremental-depth: 1
---

## CDCL：どういう学習節が望ましいか？

- **元々の入力の帰結であること**：任意のタイミングで Backjump しても安全に使い回せる
- **「すぐに使える」こと**：Backjump 直後に新しい情報（特に **単位節** による単位伝播）が得られること
- **なるべく小さいこと**：短い節ほど早期に単位節や矛盾を引き起こしやすい
- **含意グラフ (Implication Graph)** を考えるとこれらを満たす学習節を系統的に得られる

---

## CDCL：含意グラフ

:::: {.columns ratio="1.15:1" gap="24px"}
::: {.column}
::: {.compact}
- これまでに **真偽を割り当てたリテラルを頂点** に持つ有向グラフ
- 単位伝播で真になったリテラルへ、**根拠となったリテラルから辺** を伸ばす
  - 根拠：その節に含まれる他リテラルの否定
  - 決定リテラル・元からの単位節は入次数 $0$
- 右は $(\widebar{1}, 2)(3, 4)(\widebar{5}, \widebar{6})(\widebar{2}, \widebar{5}, 6)$ の含意グラフ
  - 黒丸：過去の決定レベルで仮置きされたリテラル
  - 赤丸：互いに矛盾したリテラル（$6, \widebar{6}$）
:::
:::
::: {.column}
::: {.widget name="CDCLSmallGraph" cut="false"}
:::
:::
::::

---

## CDCL：含意グラフと学習節 1 — カットと矛盾原因

:::: {.columns ratio="1.15:1" gap="24px"}
::: {.column}
::: {.compact}
- 含意グラフを **reason side** と **conflict side** の 2 集合に **カット** すると矛盾の原因が得られる
  - 直接矛盾した頂点は必ず **conflict side**
  - 現在レベル以前の決定頂点は **reason side**
  - それ以外は（逆向き辺を作らない限り）どちらでもよい
- **conflict side に向かう辺を持つ reason side の頂点** の否定の選言が **学習節** になる！
:::
:::
::: {.column}
::: {.widget name="CDCLSmallGraph" cut="true"}
:::
:::
::::

---

## Cut と学習節の例：多段 Backtrack の序盤（インタラクティブ実験）

グラフ上をドラッグして自分でカットを引くか、プリセット（Cut A / B / 2-UIP / Cut C）で学習節と Backjump 先を比較してみてください：

::: {.widget name="CDCLCutDemo" preset="C"}
:::

::: notes
マウスやタッチで自由にカットを引けます。Cut A は (-1,-2,-3,-4)、Cut B は (-2,-7,-8) で非 UIP、Cut C は (-2,-10) で 1-UIP です。逆向き辺を含む無効カットや 12/-12 を分断するカットもリアルタイムに判定されます。
:::

---

## 単位節と UIP (Unique Implication Point)

- Cut に対応する学習節が **単位節 (Asserting Clause)** になるのは、**UIP** と呼ばれる頂点の直後で切ったとき
  - 頂点 $l$ が **UIP** $\Longleftrightarrow$ $l$ を取り除くと、直近の決定リテラルから矛盾頂点へのパスが断たれる（「**必ず通る点**」）
- 前の例では $4, 7, 10$ が UIP（Cut A が $4$、Cut C が $10$ に対応）
- **決定リテラル自身も UIP** なので、少なくとも 1 つは UIP が必ず存在する
- **矛盾に最も近い UIP (1-UIP)** の Cut が経験的に最も優れることが知られている [Zhang et al. 2001]
  - 前の例では $(\widebar{2}, \widebar{10})$ を与える $10$ の直後の Cut C が **1-UIP**

---

## 1-UIP 学習節の生成と導出規則

- 含意グラフは概念として明快だが、実際のソルバでグラフ構造を明示的に構築する必要はない
- 矛盾節に **導出規則 (Resolution)** を単位節になるまで繰り返し適用するだけで 1-UIP 学習節が得られる！

::: {.widget name="Box" color="blue" label="定理：導出規則 (Resolution)"}
次の導出規則は古典命題論理の派生規則である：
$$\frac{c \lor \Phi \qquad \lnot c \lor \Psi}{\Phi \lor \Psi}$$
:::

- 古典的に $c \lor \Phi \equiv (\lnot c \to \Phi)$、$\lnot c \lor \Psi \equiv (c \to \Psi)$ であり、排中律 $c \lor \lnot c$ より $\Phi \lor \Psi$ が従う。

---
clicks: 4
---

## 導出の繰り返しで 1-UIP 学習節を作る（アニメーション）

スライド送りまたはボタンで、$12$ と $11$ が順に消去され 1-UIP 学習節 $(\widebar{2}, \widebar{10})$ が得られる推移を追えます：

::: {.widget name="CDCLResolutionDemo"}
:::

::: notes
クリックまたはボタンで Step 0 から Step 4 まで進めます。根拠節で導出を繰り返すことが、含意グラフ上で原因を手繰っていく操作に一致します。
:::

---

## 同じ例の CDCL の動作

同じ 9 節の CNF に 1-UIP 学習節と Backjump を適用するとどうなるか：

| 手順 | 学習節の追加と状態遷移 | 割り当て列 |
|---|---|---|
| 1. 最初の矛盾 | $\Decide\,[1\text{--}4] \to \UnitProp\,[5\text{--}11] \to 12/\widebar{12}$ 矛盾 | $\ldots, \dec{4}, \ldots, 11, \xxlit{12}$ |
| 2. $\Backjump$ ① | 学習節 **$({\widebar{2}, \widebar{10}})$** を追加しレベル 2 へ一気に戻る | $\dec{1}, \dec{2}$ |
| 3. $\UnitProp\; \widebar{10}$ | 追加した学習節から即座に $\widebar{10}$ が単位伝播！ | $\dec{1}, \dec{2}, \widebar{10}$ |
| 4. 2 回目の矛盾 | $\Decide\,[3\text{--}4] \to \UnitProp\,[5\text{--}8] \to 9/\widebar{9}$ 矛盾 | $\ldots, \widebar{10}, \ldots, 8, \xxlit{9}$ |
| 5. $\Backjump$ ② | 学習節 **$({\widebar{2}, \widebar{7}, 10})$** を追加しレベル 2 へ戻る | $\dec{1}, \dec{2}, \widebar{10}$ |
| 6. $\UnitProp\; \widebar{7}$ | 学習節から $\widebar{7}$ が単位伝播！ | $\dec{1}, \dec{2}, \widebar{10}, \widebar{7}$ |
| 7. 充足解発見 | $\Decide\,[3\text{--}4] \to \UnitProp\,[5, \widebar{6}] \to \Decide\;8 \to \UnitProp\;\widebar{9} \to \Decide\;11 \to \UnitProp\;12$ | 全節充足！ |

::: {.widget name="Callout" tail="left" click=1 anim=pop}
DPLL で延々と Backtrack していた例が、**Backjump たった 2 回だけ** ですんなり解けた！
:::

---

## CDCL：更なる最適化手法

現代の CDCL ソルバでは以下のテクニックにより劇的な高速化が図られている：

- **監視リテラル (Two-Watched Literals)**：単位節・矛盾節の検出を高速化
  - 単位節／矛盾節になるのは未確定リテラル数が 2 以下になったときだけ
  - 各節に最大 2 つの「監視リテラル」を指定し、その真偽が確定したときだけ節を点検する
- **変数選択ヒューリスティクス (VSIDS 等)**
  - 次に Decide する変数と極性の選び方で性能が大きく変化する
  - 最近の矛盾に現れた変数ほど高スコアになり時間減衰する **VSIDS** が標準的 [Liang et al. 2015]

---

## CDCL：更なる最適化手法（続）

- **リスタート (Restart)**：探索履歴の定期的破棄
  - 探索順によって一瞬で解けることも、局所解に嵌り続けることもある
  - 一定衝突数ごとに割り当て履歴を破棄しゼロから解き直す（学習節は保持し間隔を徐々に広げるため完全性を保つ）[Wu 2006]
- **節の忘却 (Clause Deletion / Forgetting)**
  - 衝突のたびに学習節が増え続けるとメモリ・伝播コストが膨張する
  - 活用度（LBD 等）の低い学習節を定期的に削除する（元節は消さないため完全性に影響しない）

---
class: section-cover
---

# 3. 実装・まとめ

---

## CDCL 型 SAT ソルバの実装

- **MiniSat** [10] (`http://minisat.se/`): シンプルかつ高速で、現代 CDCL 実装の標準リファレンス
- **herbrand** [11] (`https://github.com/konn/herbrand`): MiniSat や参考文献を基に Haskell で実装
  - 関数型言語でアルゴリズムを明快に記述できる一方、GC 負荷やメモリ配置は今後の改善余地が大きい
- **skolem** [12] (`https://github.com/konn/skolem-rs`): 上記を Rust へ移植した実装

---

## まとめ

- **SAT ソルバ** は古典命題論理式の充足可能性を判定するプログラム（NP-完全だが実用上極めて高速）
- **CDCL** は衝突ごとに含意グラフ（導出の繰り返し）から **1-UIP 学習節** を生成し、必要な決定レベルまで一気に **Backjump** する
- 監視リテラル・VSIDS・リスタート・節忘却などの最適化と組み合わされ、現代の **SMT ソルバ** の基盤を支えている
  - 動機：Presburger 算術（整数計画法）と未解釈関数つき同値関係の組合せ理論ソルバに向けて、インクリメンタルかつバックトラック可能な整数計画ソルバの知見を募集中！

---

## 参考文献

::: {.bib-list}
1. Aleksandar Zeljić, *"CS357: Advanced Topics in Computer Science"*, Stanford University, 2019. `https://web.stanford.edu/class/cs357/`
2. Derek C. Oppen, *"Complexity, Convexity and Combinations of Theories"*, Theoretical Computer Science, Vol. 12, pp. 291–302, 1980.
3. 鍋島秀和・宋剛秀, 「高速SATソルバーの原理」, 人工知能, Vol. 25, No. 1, pp. 68–76, 2010.
4. 岩沼宏治・鍋島秀和, 「SMT：個別理論を取り扱うSAT技術」, 人工知能, Vol. 25, No. 1, pp. 86–95, 2010.
5. Emina Torlak, *"A Modern SAT Solver"*, Course Material, 2003.
6. Jia Hui Liang et al., *"Understanding VSIDS Branching Heuristics in Conflict-Driven Clause-Learning SAT Solvers"*, HVC 2015, pp. 225–241.
7. Huayue Wu, *"Randomization and Restart Strategies"*, Master's Thesis, Univ. of Waterloo, 2006.
8. レイモンド・スマリヤン, 『スマリヤンの決定不能の論理パズル ゲーデルの定理と様相論理』, 白揚社, 2008.
9. Lintao Zhang et al., *"Efficient Conflict Driven Learning in a Boolean Satisfiability Solver"*, ICCAD-01, pp. 279–285, 2001.
10. Niklas Eén & Niklas Sörensson, *MiniSat*, `http://minisat.se/`.
11. Hiromi ISHII, *herbrand*, `https://github.com/konn/herbrand`.
12. Hiromi ISHII, *skolem*, `https://github.com/konn/skolem-rs` / Clark W. Barrett et al., *CVC4*, CAV 2011.
:::

---
class: section-cover
---

# 御清聴ありがとうございました

### Any Questions?

---
class: section-cover
---

# おまけ

---

## SAT で解ける問題の例：数独 ($4 \times 4$)

:::: {.columns ratio="1.45:1" gap="24px"}
::: {.column}
- $4 \times 4$ の数独を SAT で解くため、各マス $(i, j)$ と数字 $k \le 4$ に対し命題変数 $P^{=k}_{ij}$（「$d_{ij} = k$」）を用意する。
- 各マスに $1, 2, 3, 4$ のいずれか **ちょうど 1 つ** が入る条件：
$$\bigwedge_{i \le 4}\bigwedge_{j \le 4}\left[(P^{=1}_{ij}\lor P^{=2}_{ij}\lor P^{=3}_{ij}\lor P^{=4}_{ij}) \land \bigwedge_{k \le 4}\bigwedge_{l \neq k}(P^{=k}_{ij} \to \lnot P^{=l}_{ij})\right]$$
:::
::: {.column}
::: {.widget name="SudokuGrid4x4"}
:::
:::
::::

---

## SAT で解ける問題の例：数独（続）

- 各行・各列・各 $2 \times 2$ ブロックに各数字 $1, \ldots, 4$ が 1 つずつ入る条件を加える：
  - 各行の条件（各列も $i, j$ を入れ替えて同様）：
    $$\bigwedge_{i \le 4}\bigwedge_{k \le 4} (P^{=k}_{i1} \lor P^{=k}_{i2} \lor P^{=k}_{i3} \lor P^{=k}_{i4})$$
- **演習問題**：
  1. 行・列・ブロックの条件に「一意性」を書かなくてよい理由を考えてみよう。
  2. 各 $2 \times 2$ ブロックの条件を論理式で書き下してみよう。
- あとは初期盤面の数字を $P^{=k}_{ij}$ の連言で加えれば、任意の盤面を SAT ソルバで解ける！

---

## 任意の命題論理式は CNF で表せる（Tseitin 変換インタラクティブ）

任意の命題論理式は、結合子ごとに補助変数 $n_i$ を導入することで **線形サイズの 3-CNF**（充足同値）に変換できる。下の構文木の各ノード（または右側の節）にマウスオーバーしてみてください：

::: {.widget name="TseitinCnfDemo"}
:::

::: notes
構文木の各ノード n0, n1, n2, P, Q, R または右側の各 CNF 節にカーソルを合わせる（クリックで固定可能）と、Tseitin 変換の対応関係が双方向にハイライトされます。
:::
