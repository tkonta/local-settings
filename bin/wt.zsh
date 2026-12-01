#!/bin/zsh
# wt: git worktree へ移動する
#
# 読み込み: ~/.zshrc に `source ~/bin/wt.zsh` を追加
# 使い方:
#   wt            一覧から選んで移動（fzf があれば fzf、なければ番号選択）
#   wt <語>       パス/ブランチに <語> を含むワークツリーへ移動（複数なら選択）
#   wt -l         一覧表示のみ

wt() {
  if ! git rev-parse --git-dir >/dev/null 2>&1; then
    echo "wt: git リポジトリ内で実行してください" >&2
    return 1
  fi

  local -a lines
  lines=("${(@f)$(git worktree list)}")

  if [[ "$1" == "-l" ]]; then
    print -l -- $lines
    return 0
  fi

  if [[ -n "$1" ]]; then
    lines=(${(M)lines:#*$1*})
  fi

  if (( ${#lines} == 0 )); then
    echo "wt: 該当するワークツリーがありません: $1" >&2
    return 1
  fi

  local selected
  if (( ${#lines} == 1 )); then
    selected=$lines[1]
  elif command -v fzf >/dev/null 2>&1; then
    selected=$(print -l -- $lines | fzf --height 40% --reverse) || return 1
  else
    local i
    for i in {1..${#lines}}; do
      printf '%2d) %s\n' $i "$lines[$i]"
    done
    local n
    read "n?番号を選択: "
    if [[ ! "$n" =~ '^[0-9]+$' ]] || (( n < 1 || n > ${#lines} )); then
      echo "wt: キャンセルしました" >&2
      return 1
    fi
    selected=$lines[$n]
  fi

  cd -- "${selected%% *}"
}

# source されずに直接実行された場合（例: `wt.zsh -l`）
# 子プロセスでは cd が呼び出し元に反映されないため、一覧表示と案内のみ行う
if [[ "$ZSH_EVAL_CONTEXT" == toplevel ]]; then
  if [[ "$1" == "-l" ]]; then
    wt -l
  else
    echo "wt.zsh は直接実行しても移動できません。" >&2
    echo "  1. ~/.zshrc に 'source ~/bin/wt.zsh' を追加して source ~/.zshrc" >&2
    echo "  2. 'wt' / 'wt <語>' / 'wt -l' のように関数名で呼び出してください" >&2
    exit 1
  fi
fi
