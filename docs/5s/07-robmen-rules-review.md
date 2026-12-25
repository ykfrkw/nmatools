# nmatools ROB-MEN 自動判定 3 ルールの方法論レビュー

作成日: 2026-12-16 / 対象: `inst/app/modules/_robmen_auto.R`、`module_C_robmen.R`（読み取りのみ。コードは変更していません）

## 0. 結論（3 行）

- 3 ルールとも、公式の ROB-MEN は「人の判断（ドロップダウン）」です。nmatools の自動判定は **提案（暫定値）として出し、人が確定する形** にすれば方法論的に守れます。
- 最大の乖離は 2 点です。(a) k≥10 のとき Egger だけで across を決め、質的判断を上書きしている点（論文は逆で、質的判断が優先）。(b) 小研究効果の NMR を `coef_type = "common"` で当てている点（公式ガイドは unrelated を推奨）。
- オーナーが 1 つだけ決めるなら、**ルール 2（across-study）を「自動確定」にするか「暫定（要確認）」に固定するか**です。推奨は暫定固定です。

## 1. 現行コードの正確な記述

| ルール | 実装（関数） | 内容 |
|---|---|---|
| 1 寄与 | `compute_auto_contrib` | 偏りのある証拠の寄与率 p1（t1 に有利）・p2（t2 に有利）。`|p1−p2| ≥ 15pp` → 「一方に有利な実質的寄与」。そうでなく `max(p1,p2) ≥ 15pp` → 「balanced」。それ以外 → 「実質的寄与なし」。閾値はユーザー変更可。`te` 引数は使われない |
| 2 across | `robmen_egger_auto` / `robmen_across_qual_auto` | k≥10（Group A）: Egger p<0.05 なら切片の符号と `small_values` から有利な治療を決め「Suspected bias favouring X」、それ以外は「No bias」。k<10 と Group C: 偏り点（文献検索なし・過去の出版バイアス証拠・新規薬）− 非偏り点（前向き登録の慣行・未発表研究が整合）が 0 より大なら疑い。方向は利用者指定の「偏り有利順序」（なければ k≥10 でないため効果量に頼らない）。方向が決まらなければ「No bias」＋暫定フラグ |
| 3 SSE | `robmen_sse_auto` | NMA 推定値と、分散を共変量とする NMR の最小分散への外挿値の 95% 区間が重ならなければ「小研究効果あり」。方向が寄与の偏り方向と同じなら reinforcing、違えば not reinforcing。NA は「なし」扱い |

コード確認で気づいた点（レビューの根拠）:

- 寄与ルールの「balanced」（`max ≥ 15pp`）は nmatools 独自の定義です。論文・公式アプリは balanced の定義を利用者に委ねています。
- across の「点数方式（偏り点−非偏り点）」も nmatools 独自の集約です。論文は条件を列挙するだけで、点数化も閾値も示していません。
- `module_C_robmen.R` の across 判定は、Group A かつ k≥10 のとき Egger を優先し、質的ルールを使いません（約 1223〜1262 行）。
- 小研究効果の NMR は `compute_network_nmr(covar = "variance", coef_type = "common", extrapolate_to = "min")` で、頻度論の CI を使います。公式は Bayesian NMR（credible interval）です。

## 2. 公式 ROB-MEN アプリの確認

`esm-ispm-unibe-ch/rob-men`（`server.R`、`scripts/util.R`）を GitHub から取得して確認しました。

- 寄与の評価（`util.R` 約 430 行）: 「No substantial / favouring treat1 / favouring treat2 / balanced」の選択肢のみ。判定ロジックなし。
- across・within の判定（`util.R` 約 221 行）: 「No bias detected / Suspected bias favouring ...」の選択肢のみ。Egger 等の p 値で自動選択するコードなし。
- 小研究効果（`util.R` 約 459 行）: 「Small-study effects favouring ...」の選択肢のみ。
- 自動なのは、寄与率の計算、funnel plot と検定の表示（k≥10 のみ）、NMA/NMR の推定、最終 RoB 判定（Table 2 のルール）です。「置く」ボタンは「全部 No bias にする」だけです。

つまり 3 ルールの自動化は、公式にはない nmatools の拡張です。

## 3. ルール別レビュー

### ルール 1: 寄与（15 パーセントポイント）

**① 現行ルールと根拠**
- 2021 年原著（BMC Med）は、冠動脈疾患の例で「relative difference between treatments was at least 15%」を採用し、抗うつ薬の例では差が「at least 15 percentage points」としています。ただし原著の記述は「we made the decision」という事例ごとの選択です。
- 2023 年ガイダンス論文（BMC Med Res Methodol）は、何%を substantial とするかは「subjective and decided by the user」で、全推定で同じ値を使う（consistent）ことだけを求めています。
- よって 15 は「論文の例で使われた既定」であり、検証済みの閾値ではありません。nmatools が 15 を既定にし変更可能にしているのは論文の趣旨に沿っています。

**② 弱点**
- 閾値に経験的根拠がありません。ネットワークが大きく寄与が分散する場合、15pp は到達しにくく、小さい場合は容易に超えます（ネットワーク構造への依存）。
- 差（|p1−p2|）基準のため、両側が 40% ずつで偏っている場合は「balanced」に分類され、総量 80% の偏りが 1 語で片づきます。
- 「balanced」の定義（max≥15pp）は独自で、論文では利用者が決める箇所です。
- 寄与率は入力となる比較ごとの判定（ルール 2）の誤差をそのまま引き継ぎます。ルール 2 の暫定性が全体に伝播します。

**③ 代替**
- 閾値の感度分析（10 / 15 / 20pp）で判定が変わる推定を表示する。
- 差と総量の 2 軸で表示し、判定は人に任せる。

**④ 推奨: keep（15 既定・変更可）＋感度分析の併記。「balanced」は提案扱いにして、レポートに閾値を必ず記載する。** 理由: 論文自体が主観的閾値を認めており、自動化の害は小さい。

### ルール 2: across-study（Egger p<0.05、k≥10／k<10 は質的点数）

**① 現行ルールと根拠**
- 2021 年原著: 質的条件（検索の不足、新規薬、過去の出版バイアス証拠 / 未発表データと一致、前向き登録の慣行）が基本。k≥10 の比較には「can additionally consider」統計手法（funnel plot、メタ回帰、検定、selection model）。方向は「larger benefits observed in smaller studies」を反映する、とあります。閾値 p<0.05 の指定はありません。
- 抗うつ薬の例では、質的判断が統計手法に「priority」を持ち、Egger 等で有意でなくても新しい薬に有利な偏りを疑いとして残した比較が 2 つあります。nmatools の「k≥10 は Egger のみで決定」はこの運用と逆です。
- Cochrane Handbook 第 13 章（Page, Higgins, Sterne）: 検定は「should be used only when there are at least 10 studies」、「typically have low power」と述べています。有意でないことは非報告バイアスの否定にならない、という趣旨です。p 値の閾値は検定自体には示されず、contour 線（0.01 / 0.05 / 0.1）への言及のみでした。
- k<10 の点数方式は、論文が条件を並べただけの内容を nmatools が集計したものです。

**② 弱点**
- 検出力: k=10 付近は低検出力で、有意でない結果を「No bias」と自動表示すると偽の安心を与えます（Handbook の趣旨）。
- 多重性: k≥10 の比較が多数あると、それぞれ α=0.05 で検定され、偽陽性が積み上がります。
- 小研究効果の原因は出版バイアスに限りません。異質性・研究デザインの差でも非対称になります（Handbook は一般論として述べています）。
- 方向: Egger の切片符号から有利な治療を決める処理は、効果指標（log OR 等）と `small_values` の取り扱い次第で誤りやすく、非有意なら方向を出さない設計は妥当です。
- 質的点数: 見直し単位がレビュー全体（文献検索・登録慣行）の条件なので、比較ごとの差は新規薬の有無だけで決まります。実質、ネットワーク全体が「疑い」か「なし」の二択になり、1 点（新規薬）だけで疑いになります。非偏り点が 1 つでも付くと打ち消されます。この点数に妥当性検証はありません。
- 方向の入力（偏り有利順序）は、利用者の主観に依存し、順序未入力なら方向なしで「No bias」＋暫定になります。この既定は安全側ではありません（見落としに倒れます）。
- 背景知識（本セッションでは一次資料未確認）: log OR など二値指標では Egger 検定の偽陽性が増えることが知られており、代替の検定（Peters、Harbord、Rücker など）が提案されています。

**③ 代替**
- k≥10 は Egger を「参考情報」として併記し、質的判断を上書きしない（原著の運用）。
- 二値アウトカムでは Peters / Harbord / Rücker の検定を併記する。
- selection model（Copas 等）は感度分析として使う。
- 偏り有利順序が空のときは「判定保留（要入力）」とする。

**④ 推奨: suggest-but-require-human-confirmation（暫定固定）。** k≥10 でも Egger 非有意で質的判断を上書きしない。理由: 原著と Handbook はともに、検定は補助で検出力が低いと明言している。

### ルール 3: 小研究効果（NMR vs NMA の CI 非重複）

**① 現行ルールと根拠**
- 2021 年原著: 精度の尺度（分散か標準誤差）を共変量とする NMR で、「extrapolating the regression line to the smallest observed variance」。推定値と NMA の信頼（または確信）区間の重なりを見て、「lack of overlap ... is an indication」。さらに「assumes there is no other explanation」（他の共変量では説明されない前提）と明記しています。
- 2023 年ガイダンス: 係数は unrelated を推奨（「We recommend choosing the less strict assumption of unrelated coefficients」）。収束しない場合のみ exchangeable。判断は利用者がドロップダウンで入力します。
- Handbook 第 13 章: NMA 用の小研究効果検定の記述はなく、ROB-MEN への言及のみ。

**② 弱点**
- 検出力: 外挿値の区間は広く、NMA 区間と重なりやすいため、ほとんどの推定が「証拠なし」になります（感度が低い）。論文の例でもすべて「重なり良好」でした。
- 背景知識（未確認）: 95% 区間の非重複は、統計的には p≈0.005 前後に相当する厳しい基準と言われ、保守的です。
- 論文の括弧書き（「or between one estimate and the interval for the other」）は、点推定が他方の区間外にある場合も含み、nmatools の「区間どうしの重なり」より緩い（感度が高い）基準です。実装との差が検出力に影響します。
- 実装の差: `coef_type = "common"`（全治療で同一の係数）は、公式推奨の unrelated と異なります。common は小研究効果が治療ごとに異なる場合に外挿を歪め、方向判定（reinforcing / not reinforcing）にも影響します。頻度論 CI と Bayesian credible interval の違いも結果を変えます。
- 他の説明（異質性、研究デザイン）と交絡し、NMR を因果的に読めない点は論文自身が前提にしています。
- 方向: NMA−NMR の差から有利な治療を決め、寄与の方向と一致なら reinforcing としますが、寄与方向がないときは「縮小=reinforcing」という旧来の近似に落ちます。
- 欠損（NMR が推定できない）は「証拠なし」と表示され、安全側ではありません。

**③ 代替**
- `coef_type` を unrelated（既定）にし、非収束・パラメータ過多のときだけ exchangeable に切り替える。
- 区間重なりに加え、差の推定値と SE から直接検定する（差の Z 検定）。
- Egger / 比較ごとの funnel plot の補足としてのみ使う。
- NMR が推定不能なら「判定不能」を明示する。

**④ 推奨: suggest-but-require-human-confirmation。** あわせて、`coef_type` を unrelated にそろえる（コード変更の提案）。NA は「判定不能」と表示する。理由: 公式は人の判断で、自動の検出力が低く、NA が安全側に倒れていない。

## 4. 意思決定表（1 回で決められる形）

| ルール | 現行 | 根拠 | 主な弱点 | 推奨 |
|---|---|---|---|---|
| 1 寄与 | 差 ≥15pp → 一方に有利／max ≥15pp → balanced（閾値変更可） | 原著の例と 2023 ガイダンス（閾値は利用者が決めて一貫させる） | 閾値に実証根拠なし。balanced の定義は独自 | keep（15・変更可）。10/15/20 の感度表示を追加し、balanced は提案扱い |
| 2 across | k≥10 は Egger p<0.05 のみ。k<10 は質的点数（偏り−非偏り>0）＋有利順序 | 原著: 質的優先・検定は補助。Handbook: ≥10 研究・低検出力 | 低検出力で非有意を No bias と表示。多重検定。点数方式は独自。k≥10 で質的判断を上書き | suggest-but-require-human-confirmation（暫定固定）。k≥10 でも質的判断を上書きしない |
| 3 SSE | NMR（分散）の外挿値と NMA の 95% 区間が非重複なら小研究効果あり | 原著・2023 ガイダンス（重なりの目視判断。unrelated 推奨） | 区間が広く検出力低い。common 係数は推奨と異なる。NA が「なし」 | suggest-but-require-human-confirmation。coef を unrelated に、NA は「判定不能」 |

## 5. 読めなかった資料・限界

| 資料 | 状態 | URL / 備考 |
|---|---|---|
| Chiocchia 2021 BMC Med（ROB-MEN） | 全文を読了 | Europe PMC `PMC8609747` の fullTextXML |
| Chiocchia 2023 BMC Med Res Methodol（ROB-MEN アプリのガイダンス） | 全文を読了 | PubMed の PMC 全文 `PMC10559514`（DOI 10.1186/s12874-023-02038-9）。Europe PMC は一時的に 500 で、PubMed 側で取得 |
| ROB-MEN 公式 GitHub（`server.R`、`scripts/util.R`） | 部分的（grep で該当箇所を確認、全行は未読） | github.com/esm-ispm-unibe-ch/rob-men |
| Cochrane Handbook 第 13 章 | 部分的（全 101,302 文字のうち先頭 100,000 文字） | cochrane.org の authors/handbooks-and-manuals/handbook/current/chapter-13（training.cochrane.org から 301）。WebFetch の要約経由で、原文の逐語確認ではない |
| Sterne 2011 BMJ d4002（funnel plot 非対称の推奨） | 読めない（出版社が 403、PubMed の抄録なし。書誌情報のみ確認） | doi 10.1136/bmj.d4002。「k≥10」「検出力」は Handbook 経由で確認。Sterne 本文の記述は未確認 |
| Page 2023 BMJ ROB-ME | 読めない（Europe PMC に全文なし、書誌情報のみ） | PMID 37984978 |
| Chaimani & Salanti 2012（NMR による小研究効果）、Mavridis 関連 | 読めない（PubMed 検索で一致なし、取得できず） | 小研究効果 NMR の個別評価は ROB-MEN 2 論文の記述に依存 |

「背景知識」と書いた記述（二値指標での Egger の偽陽性、95% 区間非重複の保守性）は、今回の資料で確認していません。採用前に一次資料で確認してください。

## 6. オーナーが決める 1 点

**ルール 2（across-study）を「自動確定」にするか、「暫定（要確認）」に固定するか。** 推奨は暫定固定です。理由: 3 ルールのうち、最終判定への影響が最も大きく（寄与率の計算の入力になる）、原著と Handbook が検定の補助的位置づけと低検出力を明言しているためです。あわせて、k≥10 で Egger が質的判断を上書きしている現行の挙動を、原著の運用（質的判断を優先）に合わせることを提案します。

## 7. 決定（2026-12-16）

- オーナーは本書の推奨をすべて採用しました。
- Review 画面の確認待ちの一覧に、公式アプリの 2 段目の確認（比較ごとの評価の確認）を 1 項目として加えました。「Ratings for each comparison」の表で評価を見て「Confirm ratings」で確定し、確定は判断の記録に 1 比較 1 行で残り、元に戻せます。欠落の証拠に関する回答を変えると、2 段目は確認し直しになります。
- ルール 2（across-study）とルール 3（小研究効果）は、人が確定する暫定の提案としました。ルール 2 は k≥10 でも回答で決め、Egger の検定は補助情報として表示します（p<0.05 で回答が「No bias detected」のときは要確認の印を付けます）。ルール 3 は NMR が推定できないとき「Could not be judged」とし、公式アプリの空欄（el = 0）と同じ扱いにしました。NMR の係数の既定は unrelated に変えました。
- ルール 1（寄与）は 15 pp の既定を保ち、10 pp と 20 pp で評価が変わる数を表の上に表示します。

## 8. 第 2 の点検（2026-12-16）

公式 ROB-MEN アプリ（`server.R`、`scripts/util.R`、`scripts/netcontrib.R`）と netmeta のソースに照らして、実装をもう一度点検しました。次の点を直しました。

- **間接のみの推定の判定**: `netsplit()$comparison` は直接の試験がない組（k = 0）も含むため、すべての推定が「mixed」になっていました。直接比較の試験数（`netsplit()$k`、無ければネットワークの隣接行列）で判定する共通の関数 `get_evidence_type()` を作り、ROB-MEN と CINeMA の両方で使うようにしました。これで、公式の `ProposeOverallRob` の間接のみの分岐（Low risk・High risk）が働きます。
- **寄与行列のモデル**: `netcontrib()` は固定効果と変量効果の両方を計算するため、固定効果の解析でも変量効果の行列が使われていました。`get_contrib_matrix()` が解析のモデルの行列を返すようにしました（CINeMA の Domain 1・3 も同じ）。
- **③（比較ごとの総合判定）の手入力**: 人が選んだ ③ を、④ 寄与と間接証拠のバイアス、⑤ に使うようにしました。公式アプリで確定した `overall_bias` が下流を決めるのと同じです。①② が後から変わっても人の選択は上書きせず、その比較を暫定（要確認）とし、Review 画面の確認待ちに戻します。③ の見出しの「auto」は、公式の「calculate overall judgement」と同じく提案を写し、人の選択を置き換えます。
- **空欄の扱い**: within・across の空欄は「No bias detected」とせず、空欄（評価なし）のまま扱います。方向のない疑いと空欄は、間接のみの推定で Low risk の根拠になりません。
- **Group B の across-study**: 公式アプリと同じく、Group B にも across-study の判定を出し、回答（質的判断）から提案します。Egger の検定は使いません。
- **Pairwise Comparisons Table の書き出し**: 「Tables」にまとめて、公式アプリの CSV と同じ列・同じ符号（0 空欄、1 No bias、2・3 は各治療に有利）で書き出します。
- **寄与の評価の文言**: 「favouring one treatment」を、画面と書き出しで有利な治療の名前（例: favouring CBT-I）に置き換えました。保存する値は変えていません。
- **NMR の多群試験**: 多群試験を、基準群に対する対比（群の数 − 1）にまとめ、共通の群の分散を共分散とする試験ごとのブロック対角の分散共分散行列で当てはめるようにしました。共変量は公式アプリと同じく試験ごとにまとめた分散です（2026-12-25 訂正: 公式アプリがまとめるのは netmeta の調整済み分散 `seTE.adj^2`。以前は調整前の分散を入れていたため、群の大きさが等しい 3 群試験で共変量が 2/3 になっていました。公式の小数 3 桁への丸めは写していません）。変量効果は、試験内の対比の相関を 0.5 とする通常の対比モデルです。3 群試験を含む例で、共変量が一定のときに netmeta の固定効果 NMA と一致することをテストで確かめています。

残っている点は次のとおりです。

- unrelated の係数が当てはまらないとき、公式アプリは exchangeable を代わりに勧めますが、頻度論の `rma.mv` では同じモデルを組めないため、従来どおり common に落とし、状態を「fallback_common」として残しています（2026-12-25 訂正: common の傾きは、公式の BUGS モデルと同じく基準治療との対比にだけ符号付きで効き、基準以外どうしの対比では 0 です。以前は対比の並び順のまま全対比に同じ符号で入れていました）。
- ⑤a・⑤b を人が直したあと上流が変わると、自動の値で置き換わります（決定ログには残ります）。③ と同じく「人の値を残して要確認にする」形へそろえるかは、今後の判断事項です。
- 寄与の評価・小研究効果・最終判定を自動で提案する点、頻度論の区間を使う点は、§7 の決定どおり意図した違いです。

