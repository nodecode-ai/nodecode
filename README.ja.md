<p align="center">
  <a href="https://nodecode.ai"><picture>
    <source media="(prefers-color-scheme: light)" srcset="resources/assets/readme/banner-light.svg">
    <img alt="Nodecode" src="resources/assets/readme/banner-dark.svg" width="100%">
  </picture></a>
</p>

<p align="center">
  <b>生きているエージェント。</b><br>
  あなたのものになり、時間とともに進化します。
</p>

<p align="center">
  <a href="https://nodecode.ai">Website</a> &nbsp;·&nbsp;
  <a href="https://nodecode.ai/docs">Docs</a> &nbsp;·&nbsp;
  <a href="https://nodecode.ai/cells/browse">Cells</a> &nbsp;·&nbsp;
  <a href="https://foresight-labs.eu/research">Research</a> &nbsp;·&nbsp;
  <a href="https://discord.gg/cujGhaGCnS">Discord</a>
</p>

<br>

<picture>
  <source media="(max-width: 699px), (min-width: 768px) and (max-width: 959px)" srcset="resources/assets/readme/read-pdf-phone.gif">
  <img alt="ターミナル上の Nodecode。「PDF が読めないなら、自分で覚えればいい」と言われると、read-pdf を定義し、レイヤーがそれを保持し、invoices/0421.pdf を読みます：Globex の未払い分 $1,240.00、期限は Oct 24。" src="resources/assets/readme/read-pdf.gif" width="100%">
</picture>

<p align="center"><sub><i>PDF が読めないなら、自分で覚えればいい。</i> Nodecode は <code>read-pdf</code> を定義し、それを保持して、請求書を読みます。シェルとすべての評価は本物です。モデルの返答は台本化されているので、この一連の流れは再現できます。</sub></p>

<sub>この文書は [README.md](README.md) の日本語訳です。</sub>

Nodecode は、自分自身を書き換えるエージェントです。Common Lisp システムである SBCL の中で 1 つのプロセスとして動き、シェルがそれに接続します。モデルの道具は 1 つだけです。実行中のプログラムの中で Lisp を評価し、定義したものを保持します。

## インストール

Linux と macOS：

```sh
curl -fsSL https://nodecode.ai/install.sh | sh
```

Windows（PowerShell）：

```powershell
irm https://nodecode.ai/install.ps1 | iex
```

その後 `nodecode` を実行します。初回起動ではセットアップが開きます。マシン上に別のコーディングエージェント（Claude Code、Codex、Hermes Agent、OpenCode、Cursor CLI、Gemini CLI など 9 種類以上）があれば、セットアップはその名前を挙げ、何かを読む前に確認を求めます。Import を選ぶと、そのエージェントのキー、指示、メモリ、スキル、MCP サーバー、ボット、ジョブを取り込みます。複数見つかった場合は 1 つずつチェックを入れて選べます。Skip を選べば、後から `/import` で取り込めます。次にプロバイダ、モデル、推論の強さを選びます。[Quickstart](https://nodecode.ai/docs/quickstart) と [First run](https://nodecode.ai/docs/first-run) を参照してください。

## 何が違うのか

<picture>
  <source media="(max-width: 479px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-orchid-light.png 1x">
  <source media="(max-width: 479px)" srcset="resources/assets/readme/emblem-orchid-dark.png 1x">
  <source media="(max-width: 1279px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-orchid-light-stack.png 2.62x">
  <source media="(max-width: 1279px)" srcset="resources/assets/readme/emblem-orchid-dark-stack.png 2.62x">
  <source media="(prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-orchid-light-side.png 3.67x">
  <source srcset="resources/assets/readme/emblem-orchid-dark-side.png 3.67x">
  <img align="left" alt="セルで描かれた、花の咲く蘭の枝" src="resources/assets/readme/emblem-orchid-dark.png">
</picture>

### 動きながら更新する

蘭は成長を続けながら新しい花を開きます。インストールされた Nodecode も同じように自分を更新します。ほとんどのリリースは、再起動なしに、変更された定義 1 つずつが実行中のプログラムへそのまま反映されます。自身の成長は世代（generation）として保持されます。`nodecode generations` で一覧でき、`nodecode rollback N` で復元でき、`--pristine` はバイナリ単体で実行します。[Updates](https://nodecode.ai/docs/updates)

<br clear="left">

<picture>
  <source media="(max-width: 479px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-dandelion-light.png 1x">
  <source media="(max-width: 479px)" srcset="resources/assets/readme/emblem-dandelion-dark.png 1x">
  <source media="(max-width: 1279px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-dandelion-light-stack.png 2.62x">
  <source media="(max-width: 1279px)" srcset="resources/assets/readme/emblem-dandelion-dark-stack.png 2.62x">
  <source media="(prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-dandelion-light-side.png 3.67x">
  <source srcset="resources/assets/readme/emblem-dandelion-dark-side.png 3.67x">
  <img align="left" alt="種を 1 つずつのセルとして飛ばす、2 つのタンポポの綿毛" src="resources/assets/readme/emblem-dandelion-dark.png">
</picture>

### すべてがセル

セルは、Nodecode に新しいことを教えるフォルダです。住み着けるチャットルーム、プロバイダのログイン、道具、スキル、GitHub リポジトリ、MCP サーバーなどです。`nodecode add nc://cline` でハブから 1 つインストールすると、接続中のすべてのシェルで有効になります。あるいは、Nodecode に書かせることもできます。[Cells](https://nodecode.ai/docs/cells)

<br clear="left">

<picture>
  <source media="(max-width: 479px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-nautilus-light.png 1x">
  <source media="(max-width: 479px)" srcset="resources/assets/readme/emblem-nautilus-dark.png 1x">
  <source media="(max-width: 1279px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-nautilus-light-stack.png 2.62x">
  <source media="(max-width: 1279px)" srcset="resources/assets/readme/emblem-nautilus-dark-stack.png 2.62x">
  <source media="(prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-nautilus-light-side.png 3.67x">
  <source srcset="resources/assets/readme/emblem-nautilus-dark-side.png 3.67x">
  <img align="left" alt="セルで描かれた、殻の中のオウムガイ" src="resources/assets/readme/emblem-nautilus-dark.png">
</picture>

### 自分のコンテキストを編集する

生物のように、Nodecode は何をコンテキストに残し、何を外すかを自分で決めます。そして外したものは失われません。古いターンは要約に書き換えられることなく、丸ごとウィンドウの外へ出ます。`(recall-entry N)` でどれでも一言一句そのまま読み戻せますし、`/evict` を頼めば空きを作ります。[Context Language Models](https://arxiv.org/abs/2609.37725)（Shao et al., 2026）の背後にある考え方です。[Context and recall](https://nodecode.ai/docs/context)

<br clear="left">

<picture>
  <source media="(max-width: 479px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-mccarthy-light.png 1x">
  <source media="(max-width: 479px)" srcset="resources/assets/readme/emblem-mccarthy-dark.png 1x">
  <source media="(max-width: 1279px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-mccarthy-light-stack.png 2.62x">
  <source media="(max-width: 1279px)" srcset="resources/assets/readme/emblem-mccarthy-dark-stack.png 2.62x">
  <source media="(prefers-color-scheme: light)" srcset="resources/assets/readme/emblem-mccarthy-light-side.png 3.67x">
  <source srcset="resources/assets/readme/emblem-mccarthy-dark-side.png 3.67x">
  <img align="left" alt="セルで描かれた、Lisp を作った John McCarthy" src="resources/assets/readme/emblem-mccarthy-dark.png">
</picture>

### Lisp で自分を書き換える

*「そのプログラムは、そのデータと同じ形式である。」*（John McCarthy, 1984）。コードはデータなので、プログラムは動きながら自分を書き換えられます。モデルの唯一の道具 `eval` は、実行中の Nodecode の中で Lisp を評価します。定義したものは即座に動き、保持されます。定義 1 つにつきファイル 1 つ、git でコミットされ、起動のたびに読み込まれます。道具が足りなければ、自分で書きます。[Eval and the layer](https://nodecode.ai/docs/eval)

<br clear="left">

## 1 つの生物、あらゆるクライアント

ゲートウェイは、すべてのクライアントが接続するローカルサーバーです。ターミナル、ブラウザのタブ（`nodecode web`）、あなたのスマートフォン（`/link`）、Discord・Telegram・Slack のボット、そしてプログラム（`nodecode rpc`）。すべてが同じ実行中の Nodecode と話すので、どれかで書いた道具は、全部に存在します。

Linux と macOS では、バックグラウンドのゲートウェイが既定で有効です。シェルを開いていなくても Nodecode を動かし続け、ログイン時に起動します。状態は `nodecode gateway` で確認できます。Windows では、ターミナルで `nodecode serve` を開いたままにしてください。[The gateway](https://nodecode.ai/docs/gateway) を参照してください。

チャットルームに置くには：

```sh
nodecode gateway setup discord    # or telegram, slack
```

ボットのトークンから接続済みボットまでの 1 チャンネル分を案内します。トークンはプライベートなファイルか環境変数の中に置かれ、設定には入りません。ボットは、あなたが許可したチャンネルと相手にだけ答えます。

## より少ないトークンで、同じゲームに勝利

<picture>
  <source media="(max-width: 600px) and (prefers-color-scheme: light)" srcset="resources/assets/readme/bars-mobile-light.svg">
  <source media="(max-width: 600px)" srcset="resources/assets/readme/bars-mobile-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="resources/assets/readme/bars-light.svg">
  <img alt="ARC-AGI-3 の全 25 の公開ゲームを終えるまでのトークン数。Claude Opus 5.5、両方ともスコア 100：Nodecode 181M トークン（$124）、Claude Code 393M（$210）。GPT-6.1 Sol、両方とも全 25 ゲームに勝利：Nodecode 58M（$33）、Codex CLI 172M（$43）。" src="resources/assets/readme/bars-dark.svg" width="100%">
</picture>

同じモデルで、Nodecode は ARC-AGI-3 の公開ゲームすべてに勝利し、**Claude Code より 54% 少ないトークン**（コストは 41% 減）、**Codex CLI より 66% 少ないトークン**（コストは 24% 減）でした。詳しくは [What ARC-AGI-3 costs](https://foresight-labs.eu/research/fl-2026-006)（Foresight Labs FL-2026-006）。

<details>
<summary><b>実行の測定方法</b></summary>
<br>

ARC-AGI-3 の公開ゲーム 25 本、183 レベル。各ゲームは公式スコアカードのルールで採点し、すべてのハーネスは xhigh の推論設定です。トークンとは、モデルを通したすべてのトークン（入力、キャッシュ読み取り、キャッシュ書き込み、出力）です。コストは 2026 年 10 月 11 日時点の各プロバイダの公式価格を使います。ゲームが複数回プレイされた場合は、すべてのハーネスについて最良の実行を数えます。Claude Opus 5.5 では、Nodecode と Claude Code は両方ともスコア 100 です。GPT-6.1 Sol では、両方とも全 25 ゲームに勝利します。Prime Intellect の公開ゲームアダプタ経由でプレイした Codex CLI は、行動回数が少なかったため Nodecode の 99.5 に対して 99.9 とスコアが上回ります。GPT-6.1 Sol の実行は、LiteLLM ゲートウェイとサードパーティの API リレー経由でモデルに到達しました。

</details>

## 同梱のセル

`/cells` で Space を押して有効化するか、`nodecode add nc://NAME` を使います：

| Cell | What it does |
| --- | --- |
| `discord` · `telegram` · `slack` | ボット経由で Nodecode と話す |
| `web` · `link` | `nodecode web` でブラウザのタブで使う。`/link` でそのページをどこからでも開く |
| `chrome` | コンパニオン拡張機能とともに Chrome を操作する |
| `websearch` | Web 検索とページ取得。キー不要 |
| `mcp` | 設定に挙げた MCP サーバーからの道具 |
| `cron` | スケジュールで動くプロンプト |
| `goal` | セッションは、目標のチェックが通るまでターンを続ける |
| `team` · `board` | 複数のセッションが共有フォルダで 1 つのタスクに取り組む。ボード上のセッションは互いの投稿を読む |
| `prs` | プッシュのたびに数分でプルリクエストをランク付けしレビューする |
| `experience` | 各ターンから学ぶ：振り返りと要約 |
| `context` | 常時表示のコンテキスト編集スキル |
| `cyber-security` | 最新の侵害とそれぞれの修正。6 時間ごとに再スキャン。あなたのサーバーとウェブサイトを確認し、パッチ適用まで案内する |
| `guard` | 危険なシェルコマンドを、実行前に拒否する |
| `qa` | 匿名の利用件数。週に 1 ページ、あなたが許可したときだけ送信 |

さらに、Nodecode とコミュニティによるセルが [nodecode.ai/cells](https://nodecode.ai/cells/browse) にあります。自分で書くには、Nodecode に頼むか、[Cell API](https://nodecode.ai/docs/cell-api) と [docs/CELLS.md](docs/CELLS.md) を読んでください。

## 詳細

<details>
<summary><b>コストはどれくらい？</b></summary>
<br>

Nodecode は MIT ライセンスで無料です。あなた自身のプロバイダキーで動き、請求はプロバイダから来ます。支出は `/usage` が報告します。

</details>

<details>
<summary><b>どのモデルが使える？</b></summary>
<br>

4 つのワイヤ方言のどれかを話すプロバイダなら使えます：`openai-completions`、`openai-responses`、`anthropic`、`google`。`/models` は [models.dev](https://models.dev) カタログからプロバイダを接続し、そのキーを `~/.nodecode/auth.json` に保存して、モデルを選びます。ローカルサーバーは `base_url` 経由で使えます。Backup タブには、ターンが失敗したときに移るモデルの一覧があります。[Models and providers](https://nodecode.ai/docs/models) を参照してください。

</details>

<details>
<summary><b>Lisp を知っている必要はある？</b></summary>
<br>

ありません。あなたは普通の言葉で頼み、モデルが Lisp を書きます。あなたのプロジェクトはどの言語でも構いません。実行されるフォームは画面に表示され、短いものです。

</details>

<details>
<summary><b>実行しても安全？</b></summary>
<br>

Nodecode にサンドボックスは同梱されていません。`eval` は、あなたのユーザーアカウントができることすべてを行う権限で Lisp とシェルコマンドを実行します。`guard` セルは一覧にある危険なコマンドを拒否しますが、セキュリティ境界ではありません。セルは、あなたのファイルとキーへの完全なアクセスを持つコードであり、チャットルームのメッセージも同じ権限で動きます。そのため、送信できる相手は許可リストで決まります。一人で動かしたままにする前に、コンテナか VM の中で実行してください。[Safety and trust](https://nodecode.ai/docs/security) を参照してください。

</details>

<details>
<summary><b>データはどこに住む？</b></summary>
<br>

`~/.nodecode/` の中です。設定、あなたのキー、すべてのセッション、セル、そしてエージェントが保持したもの。ターンが送る内容は、あなたが選んだプロバイダへ行きます。それ以外では、Nodecode は更新のためにリリースフィードを確認し（`update.mode`：`auto`、`ask`、`off`）、models.dev カタログを読みます。`qa` セルは、週次に設定したときだけ匿名の件数を送ります。[Files](https://nodecode.ai/docs/files) を参照してください。

</details>

<details>
<summary><b>対応プラットフォームは？</b></summary>
<br>

- Linux x86_64（glibc 2.34 以降）：Ubuntu 22.04+、Debian 12+、RHEL 9+、Fedora 35+、Arch。
- macOS 11+（Apple Silicon）と macOS 10.15+（Intel）。Homebrew は不要です。ビルドは独自の OpenSSL 3 と CA 証明書を内蔵します。
- Windows x86_64（Git for Windows が必要）。バックグラウンドゲートウェイはありません。代わりに `nodecode serve` を実行してください。

arm64 Linux 向けのビルドはまだありません。[Current support](https://nodecode.ai/docs/support) を参照してください。

</details>

<details>
<summary><b>更新とアンインストール</b></summary>
<br>

インストールされたビルドは既定で自動更新されます。`nodecode update` で今すぐ最新リリースへ移り、`nodecode --version` で実行中のビルド名が分かります。Linux か macOS でアンインストールするには、`nodecode gateway off` を実行し、`~/.local/share/nodecode/` と `~/.local/bin/nodecode` を削除します。Windows では、`%LOCALAPPDATA%\Programs\nodecode\` とユーザーの PATH エントリを削除します。`~/.nodecode/` の削除は、セッション、キー、定義も消すときだけにしてください。[Updates](https://nodecode.ai/docs/updates) を参照してください。

</details>

<details>
<summary><b>パッケージ、SDK、エディタプラグイン</b></summary>
<br>

- **Docker:** [Docker Hub (`foresightlabs/nodecode`)](https://hub.docker.com/r/foresightlabs/nodecode)
- **Snapcraft:** [snapcraft.io/nodecode](https://snapcraft.io/nodecode)（`snap install nodecode`）
- **Arch Linux (AUR):** [`nodecode-bin` on AUR](https://aur.archlinux.org/packages/nodecode-bin)（`yay -S nodecode-bin`）
- **Vim / Neovim:** [`nodecode.vim` on vim.org](https://www.vim.org/scripts/script.php?script_id=6233)（[GitHub](https://github.com/nodecode-ai/nodecode-vim)）
- **Go SDK:** [`nodecode-go` on pkg.go.dev](https://pkg.go.dev/github.com/nodecode-ai/nodecode-go)（[GitHub](https://github.com/nodecode-ai/nodecode-go)）
- **Java / Kotlin SDK:** Maven Central の [`ai.nodecode:nodecode-java`](https://central.sonatype.com/artifact/ai.nodecode/nodecode-java)（[GitHub](https://github.com/nodecode-ai/nodecode-java)）
- **コミュニティ掲載:** [CLiki](https://www.cliki.net/Nodecode) と [models.dev](https://models.dev/providers)

</details>

<details>
<summary><b>ソースからビルド</b></summary>
<br>

SBCL、[Quicklisp](https://www.quicklisp.org/beta/)、git、python3、`just` が必要です。

```sh
git clone https://github.com/nodecode-ai/nodecode && cd nodecode
just test        # run the core suite
just release     # pull the shipped cells, dump ./nodecode
./nodecode
```

`just check` は lint、ドキュメントチェック、ビルド、テストを実行します。ソースビルドは自動更新されません。pull して `just release` を再実行してください。Nodecode 自体に取り組む場合は、[docs/README.md](docs/README.md) から始めてください。

</details>

<details>
<summary><b>助けはどこで得られる？</b></summary>
<br>

`/doctor` を実行してください。不足しているものを一覧し、問題ごとに修正方法を表示します。人に聞くには、[Nodecode Discord](https://discord.gg/cujGhaGCnS) に参加するか、[hi@nodecode.ai](mailto:hi@nodecode.ai) へ書いてください。[Troubleshooting](https://nodecode.ai/docs/troubleshooting) を参照してください。

</details>

<br>

<sub>MIT。[LICENSE](LICENSE) を参照。[NOTICE](NOTICE) には、ターミナルコアの基盤である cl-tuition の帰属表示があります。エンブレムは他者の映像からセルで描かれています。オウムガイは Barord et al., PLOS ONE 9(6): e100799, 2014 の動画 S2 から（CC BY 4.0）、John McCarthy は The Computer Chronicles, 1984 から（© Stewart Cheifet Productions）。すべての出典は [nodecode.ai/credits](https://nodecode.ai/credits) に一覧があります。[Docker Hub](https://hub.docker.com/r/foresightlabs/nodecode)、[Snapcraft](https://snapcraft.io/nodecode)、[AUR](https://aur.archlinux.org/packages/nodecode-bin)、[vim.org](https://www.vim.org/scripts/script.php?script_id=6233) でも配布され、公式 SDK は [pkg.go.dev](https://pkg.go.dev/github.com/nodecode-ai/nodecode-go) と [Maven Central](https://central.sonatype.com/artifact/ai.nodecode/nodecode-java) にあり、[CLiki](https://www.cliki.net/Nodecode) に掲載され、[Zenodo](https://zenodo.org/records/24610519) にアーカイブされています（`10.5281/zenodo.24610519`）。</sub>
