#!/bin/sh
# saralib-std の eval/core_eval.sara(正本)を、sara2c/tests/core_eval.sara に写す。リポジトリのルートで: sh sara2c/tests/copy_core_eval.sh
# 写しは saralib なしでも動くよう、use core.types; の行を core/types.sara の中身に置き換える
cd "$(dirname "$0")/../.." || exit 2
SARALIB=${SARALIB:-../saralib-std}
sed -e '/^use core\.types;$/{r '"$SARALIB/core/types.sara" -e 'd;}' "$SARALIB/eval/core_eval.sara" >sara2c/tests/core_eval.sara
