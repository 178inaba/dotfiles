---
name: herdr-dispatch
description: herdr で子の Claude Code セッションを起動して作業を任せるときの運用判断（子の命名・配置・渡す指示・監視・通知後の対応範囲・完了後の片付け）。ユーザーが herdr で新しいエージェント / セッションを立ち上げて作業させることを求めたときに使用
---

# /herdr-dispatch

このセッション（親）が herdr で子のセッションを起動して作業を任せるときの運用判断。herdr の操作は Skill ツールで `herdr` を起動し、その手順に従う。

## 子の命名

- Issue 番号があれば `issue-<番号>`
- 無ければ作業を表す名前

## 子の配置

子は親のタブを分割せず、現在のワークスペースに新しいタブを作って起動する。`herdr tab create --workspace "$HERDR_WORKSPACE_ID" --cwd "$PWD" --label <子の名前> --no-focus` が返す `.result.root_pane` を `herdr agent start` の `--pane` に渡し、`.result.tab` の ID を片付けまで控えておく。

## 子に渡す指示

- Issue がある実装: `/issue-handle <番号> --worktree`
- Issue は無いが PR になる作業: 親が短い仕様ファイルを自分の scratchpad に書き、`/issue-handle --file <絶対パス> --worktree` を渡す
- PR にしない小さな変更: ユーザーが明示したとき（「軽くやって」等）だけ、工程を通さず直接指示する
- `--worktree` は既定で付ける。メインツリーでの確認が必要な作業で外したときは、その理由をユーザーに報告する
- スラッシュコマンドは `herdr agent prompt` で送る。セッション間メッセージ（`SendMessage`）に書いたスラッシュコマンドは実行されない

## 壁打ち

Issue 起票などの壁打ちでは、既定は親が中継する。子の質問の要点と推奨をユーザーに伝え、ユーザーの回答を親が子に入力する。ユーザーが子のペインで直接話すと言ったときだけ、直接対話にする。

## 監視

- 子を起動した同じターンで、その子への `herdr agent wait <名前> --timeout 3600000` を Bash の `run_in_background` で張る
- 通知で再開されて対応を終えたとき、またはタイムアウトで返ったときは、子が作業中なら同じ待ちを張り直す
- 待機・承認待ち・計画の開始の指示待ちの子には `herdr agent wait <名前> --until working` を張り、返ったら上の待ちに張り替える（ユーザーが子のペインで直接答えても監視を途切れさせない）
- 状態が `unknown` の子には、作業中と同じ待ちを張る

## 通知後の対応

- 親は子の承認・質問に自分の判断では答えない（`herdr` スキルの「Start and coordinate an agent」節にある "ask the user before answering it" に従う）。子の画面と、計画なら子の返信にある絶対パスの計画ファイルを読み、要点と推奨をユーザーに伝える
- 計画の開始の指示を待つ子は `blocked` ではなく `idle` / `done` になる。ユーザーが開始に同意したら、`herdr agent prompt` で開始の指示（`Start the plan`）を送る。計画へのコメントも同じ方法で送る
- ユーザーがその承認・質問を任せると言ったときだけ、親が答えて（計画なら開始の指示を送って）何を選んだかを報告する。その許可は次の承認・質問に持ち越さない
- キーを送る直前に画面を読み直し、同じダイアログのままか確かめる
- 子の入力欄に文字が見えるときは `herdr agent read <名前> --format ansi` で読み、薄い表示（SGR 2、`ESC[2m`）なら Claude Code の入力候補として扱い、ユーザーの入力とは報告しない（装飾なしの読み取りでは入力候補と入力を区別できない）

## 完了後

- マージは親が行わない
- マージ後は子のタブを `herdr tab close <タブ ID>` で閉じてから、Skill ツールで `cleanup-merged` を起動する（ペインが開いている間は子の worktree が使用中として残る）
