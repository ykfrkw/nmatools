# DESIGN.md：nmatools の見た目（共通の正本への案内）

版 0.2.0（2026-12-17）。状態：オーナー承認済み（2026-12-17、正本の判断 3 点も推奨どおり）。

**見た目の正本は pmatools の [`docs/DESIGN.md`](https://github.com/ykfrkw/pmatools/blob/main/docs/DESIGN.md) です。**
pmatools（ペアワイズ）と nmatools（ネットワーク）は同じ研究者が並べて使う道具なので、色・文字・余白・角丸・影・部品・状態表示・アクセシビリティを 1 つの設計書でそろえます。
この文書には値を書き写しません（写しは食い違いの元になるため）。nmatools だけの差分と、移行のメモだけを書きます。

## 1. 文書の分担

| 文書 | 書くこと |
|---|---|
| pmatools の `docs/DESIGN.md` | 両アプリ共通のトークン（色・文字・余白・角丸・影）、部品、状態表示、アクセシビリティ、やってはいけないこと、意図して残す差 |
| この文書 | 正本への案内、nmatools だけの差分、移行のメモ |
| [`docs/5s/DESIGN.md`](5s/DESIGN.md) | 5S の Surface の段で決めた値の記録（2026-12-16 承認）。nmatools にしか無い部品（信号表・判定の選択・確認の一覧・計算中の段・引き出し）の形はここが正 |
| [`docs/5s/05-surface.md`](5s/05-surface.md) | 値を決めた理由と経緯 |

値が食い違ったときは、共通の部分は pmatools の `docs/DESIGN.md`、nmatools にしか無い部品は `docs/5s/DESIGN.md` に従います。`docs/5s/DESIGN.md` には共通の値も決定の記録として残っているため、正本の値が変わったら、nmatools に入れる PR で 5S 側の記録も同時に直します。この文書に出る数値（14 px・400 px）は nmatools だけの差分です。

## 2. nmatools だけの差分（意図して残す）

- 本文は 14 px（pmatools は 16 px）。1280×800 で信号表と主ボタンを 1 画面に収めるため（正本の決定 3）
- 段階の印は丸い札を横に並べる形（1 Data・2 Results・3 CINeMA / ROB-MEN・4 Figures & export）。色・枠・✓ の決まりは共通
- 画面は全幅で、右に 400 px の列を置く
- 判定の色の変数は、共通名 `--cert-*` に加えて `--no-*`・`--some-*`・`--major-*`・`--mod-*`・`--na-*` を別名として残してよい
- 案内はツアーではなく「Advanced」の引き出し

## 3. 移行のメモ

nmatools の色・書体・角丸は、すでに正本の値と同じです（2026-12-16 に FDS の値へ移行済み）。残りは pmatools から持ってくる仕組みです。正本の承認後、別の PR で入れます。

1. アクセシビリティの決まり（pmatools の `shiny/www/theme.css`、値は正本の §4・§7）：キーボードで選んだときの枠（`:focus-visible`）、小さな部品の押せる最小の大きさ（`target-min`）、`prefers-reduced-motion` で動きを止める
2. 計算中の表示を pmatools の `shiny/www/busy.css` の型（上の細い帯＋「Calculating…」の札＋押したボタンの回る印）に寄せる。縦の段の表示は残す
3. 書き出しの Word の表（Arial）を画面に出すときは、書体だけ画面の書体に戻す（pmatools の `shadcn.css` の `.tabwid` の扱い）
4. 判定の色の値を変えるときは、`inst/app/modules/utils.R` の `.NMV_PALETTES` と `cinema_palette()` の 2 か所と、pmatools 側も同時に直す
