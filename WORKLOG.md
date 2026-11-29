# WORKLOG

## 2026-10-21〜22 基礎ページに「各章のコード」を新設

- `basic.qmd` に「各章のコード」の節を作った。表の列は「章 | テーマ | 完成版(.R) | ワークシート(.qmd) | 課題用データ」で，対象は ch03〜29 のうちRを使う13章。課題用データは ch16・19・20 の `NN_kadai_data.R`。置き場所は `codes/Dkiso1/`。ANOVA君はサイトに置かず，`source("https://bit.ly/3WL8VYR")` で読み込む。
- 旧版のコードとデータ(`20_example.R`・`Chapter22ANOVA.R/.Rmd`・`SampleData/chapter22exe1〜3.csv`)は，旧版PDFとKDPペーパーバックが参照しているので，「旧版のコードとデータ」の節に残した。
- `_quarto.yml` の render を `"*.qmd"`・`"WORKLOG.md"`・`"!codes/"` にした。ワークシートの .qmd をページにせず，codes/** を resources として原本のまま配るため。WORKLOG.md を外すと docs/WORKLOG.html が消える。
- `codes.qmd` は基礎ページへの案内だけにした。
- テキストは基礎3.29.16まで更新して反映した。経緯は `psychometrics_syllabus/WORKLOG.md` の 2026-10-21(続き1〜8)。
- 次: ch19・ch20 の演習回を作るときは，採点器の `assignments/b2_ch19/data/`・`b2_ch20/data/` に課題データを置く。テキストのコードを直したら，`codes/Dkiso1/` の該当ファイルも合わせて直す。

## 2026-08-01

### stats.kosugitti.net のHTTPS証明書エラーを解消

**症状**: ブラウザで `http://stats.kosugitti.net/` を開くと「安全なサイトではない」警告。ChromeのHTTPS-Firstが自動で `https://` を試し，`NET::ERR_CERT_COMMON_NAME_INVALID` になっていた。

**原因**: GitHub Pages側でこのドメイン用のLet's Encrypt証明書が未発行だった。サーバが返す証明書がGitHubの汎用証明書 `CN=*.github.io`（SANは `*.github.io` 等のみ）で，ホスト名が一致しなかった。

- DNS側は正常（`stats.kosugitti.net` → CNAME → `kosugitti.github.io` → 185.199.108-111.153）
- `kosugitti.net` のCAAも `letsencrypt.org` を許可済みでブロック要因なし
- `CNAME` ファイル（ルート・docs/ 両方）も `stats.kosugitti.net` で正しい
- API上は `cname` は設定済みだが `https_enforced=false`，`https_certificate` フィールド自体が存在しない＝証明書がまったく作られていない状態だった

**対処**: カスタムドメインを解除→再設定して証明書発行を再トリガした。

```bash
gh api -X PUT repos/kosugitti/kosugi-stats/pages -f cname=              # 解除
gh api -X PUT repos/kosugitti/kosugi-stats/pages -f cname=stats.kosugitti.net  # 再設定
# 証明書 NONE → authorization_pending → approved（約20分）
gh api -X PUT repos/kosugitti/kosugi-stats/pages -F https_enforced=true
```

**結果**: `subject=CN=stats.kosugitti.net` / issuer=Let's Encrypt YR1 / 有効期限 2026-10-30 の正しい証明書に置き換わり，HTTPS 200で疎通。`https_enforced=true`。

- ドメイン再設定の直後にPagesビルドが1回 `errored` になったが，直後の再ビルドが `built` で完了。一過性でサイト内容に影響なし
- 実行時点では `http://` からの301リダイレクトが未反映（Fastlyのエッジキャッシュ切れ待ち・設定自体は入っている）

### 他サイトの横断点検（同じ問題がないか確認）

- GitHub Pages有効リポジトリ21件を全チェック。カスタムドメイン使用は2件のみで，`kosugi-labo`（labo.kosugitti.net）は cert=approved・https_enforced=true で元から正常。残り19件は `*.github.io` 既定ドメインのため問題なし
- Pages以外も実接続で検査し全て正常: `kosugitti.net`，`www.kosugitti.net`，`www.psy.senshu-u.ac.jp`，`www3`，`ext`，`gico`，`kujira`，`sv1`，`sv2`

**引き継ぎ**: `wundt.psy.senshu-u.ac.jp` は接続タイムアウトで応答なし（証明書ではなく到達性の問題。学外から不可か停止中）。今回は未着手なので気になるなら別途調査。

## 2026-04-01（続き）
- CNAME追加（stats.kosugitti.net）
- CLAUDE.md にユーザ操作サポート手順を追記

## 2026-04-01
- kosugi-stats リポジトリ新規作成（psychometrics_syllabus の教材サイト移転先）
- Quarto Website として構築（テーマ: cosmo, lang: ja）
- psychometrics_syllabus から PDF 12ファイル、Rコード 43ファイル、サンプルデータ 11ファイルをコピー
- 6ページ構成: index / basic / applied / lectures / codes / about
- GitHub Pages デプロイ完了: https://kosugitti.github.io/kosugi-stats/
- psychometrics_syllabus に kosugi-stats へのリダイレクト設置（index.html + 404.html）

## CLAUDE.mdからの退避 (2026-07-17)

ホーム索引(~/Dropbox/CLAUDE.md)のステータスセル圧縮時の退避(退避時点の全文):

サイト再構成・稼働中。ベイズ章群(b25-b29)シラバス再編完了。ch07/ch08の回帰例を勉強時間・単語数→テスト点に全面改訂(GPA>4の誤り解消，図はggplot2/ragg/scatterplot3d/TikZ化，図8.5-8.8の矢印・配置も調整)。v3.29.3でビルド→kosugi-statsへ反映済。KDP公開版は旧m系のままで修正は全てV3(ch系)側，V3ベースで出し直す方針(夏休みの宿題)。残作業: ch29本文新規執筆(4節・現状白紙で最優先ブロッカー)，ch27本文圧縮(18.5k→10k字)＋章タイトルのシラバス同期，ch28 JASPバージョン更新，KDP用体裁ラッパ(BasicBook3_kdp.tex)移植，m系SEM章新規執筆。夏休みに集中執筆，普段は空き時間に1節ずつ。詳細→Git/kosugi-stats/WORKLOG.md，Git/psychometrics_syllabus/WORKLOG.md

## 2026-10-28 第20章のコードを新版に
- `codes/Dkiso1/20_BetweenDesign.R`をテキスト3.29.18のコード20.1〜20.11に合わせて書き直し。`20_BetweenDesign_worksheet.qmd`も新版に(一要因・2×2・2×3の下位検定・可視化。問1〜11)
- 課題コード`20_kadai.R`を新規(データ・図は全部書いてあり，学生はanovakunの1行を2か所書く)。basic.qmdの課題データ列を`20_kadai_data.R`→`20_kadai.R`に(旧ファイルは残置)
- 基礎PDFを3.29.18に差し替えてrender・push(87ed3a5)

## 2026-11-20
- `qa-interaction.qmd` を追加(ナビには載せず URL を LINE で配る用)＝LINE「専大心理統計」の質問「独立変数どうしに相関はあるが交互作用はない，をどう解釈するか」への解説。例1(r=.30・交互作用なし＝平行線)と例2(r=0・交互作用あり＝傾きが違う)をシミュレーションで示し，2×2 の表と卒論の書き方の例。set.seed(20261185)＝例1の交互作用が 0.13(p=.76)・例2 が 4.40 になる種を探して選んだ(最初の種では例1が偶然 p=.005 になった)

## 2026-11-29 応用(Dkiso2)の各回のコードをテキストと一対一に
- 先生の方針で作り直し: 各回の `codes/Dkiso2/NN_*.R` はテキストの R の掲載コードだけ(`tools/make_dkiso2_codes.py` で生成・手で書かない)。Stan は載せない(学生が書く)・課題のコードは `kadai/chNN_kadai.R` に別置き(第7〜10回)・rstan 版は廃止して表から外した
- テキストの出力と図を出すコードは `tools/dkiso2_extras/NN.R`(`#@ after X.Y`)から「サイトで追記」として差し込む
- テキストの Stan(R_source_course2/cmdstan の元の名前)を当てて全14回を通しで実行し，最後は 3.3.12 の形で 14/14 通過(scratchpad の dkiso2_run・テスト用 Stan はリポジトリに入れない)
- PDF を後期 3.3.9→3.3.13 に差し替え(05bd12a・480a935・54b9009・65e8c2b・23c2566・8ecd3f3・c9a67dc・63bfa6d)
- 未追跡の `codes/Dkiso1/22_kadai.R` とその docs/ の写しは別件なので触っていない
