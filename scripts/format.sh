#!/bin/sh
# 用 fourmolu 统一代码格式。
#
# 用法：
#   scripts/format.sh            格式化仓库里的全部 Haskell 源文件（原地修改）
#   scripts/format.sh --check    只检查，不修改；有文件不合格时以非零退出
#   scripts/format.sh 文件…      只处理给出的文件（可与 --check 连用）
#
# fourmolu 只能从 .cabal 文件里得知已登记模块的 default-extensions；还没登记进 .cabal 的文件
# 解析不了。所以这里把 luwu.cabal 的 common shared 一节里的语言版本和扩展经 -o -X 传给它；
# 其他包文件里的相同设置同步修改。
set -eu
cd "$(dirname "$0")/.."

extensions=$(awk '
  /^  default-language:/ { printf " -o -X%s", $2 }
  /^  default-extensions:/ { inside = 1; next }
  inside && /^    [A-Za-z]/ { printf " -o -X%s", $1; next }
  inside { exit }
' luwu.cabal)

check=0
files=''
for arg in "$@"; do
  case "$arg" in
    --check) check=1 ;;
    *) files="$files $arg" ;;
  esac
done
if [ -z "$files" ]; then
  for dir in luwu-ai/src luwu-ai/test luwu-schema/src luwu-schema/test luwu-baize/src luwu-baize/test luwu-baize/example src proxy test example; do
    [ -d "$dir" ] && files="$files $(find "$dir" -name '*.hs')"
  done
fi

if [ "$check" = 1 ]; then
  # shellcheck disable=SC2086
  fourmolu --mode check $extensions $files
else
  # shellcheck disable=SC2086
  fourmolu --mode inplace $extensions $files
fi
