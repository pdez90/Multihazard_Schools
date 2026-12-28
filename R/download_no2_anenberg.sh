#!/bin/zsh
# Annual 1 km surface NO2 (ppb), 2010-2020: Mohegh & Anenberg, figshare 10.6084/m9.figshare.12968114.v4
# File ids and MD5s come from the figshare API.
cd "$(dirname "$0")/.." || exit 1
OUT=data/raw/no2_anenberg; mkdir -p $OUT || exit 1; bad=0; n_ok=0
LIST=$(curl -sS -f --retry 5 https://api.figshare.com/v2/articles/12968114 | python3 -I -c "
import json,sys
for f in json.load(sys.stdin)['files']:
  if '2010'<=f['name'][:4]<='2020': print(f['name'],f['id'],f['computed_md5'])")
while read -r n id m; do
  [[ -z $n ]] && continue
  f=$OUT/$n
  for i in 1 2 3 4; do
    [[ -f $f && $(md5 -q $f) == $m ]] && { echo "$(date '+%F %T') ok $f $(stat -f %z $f)"; break }
    [[ $i -ge 3 ]] && rm -f $f
    curl -sS -f -L --retry 5 --retry-delay 10 -C - -o $f https://ndownloader.figshare.com/files/$id
  done
  if [[ -f $f && $(md5 -q $f) == $m ]]; then n_ok=$((n_ok+1)); else echo "$(date '+%F %T') FAILED $f"; bad=$((bad+1)); fi
done <<< "$LIST"
[[ $n_ok -eq 11 && $bad -eq 0 ]] && echo finished || { echo "$n_ok of 11 files are complete; run again"; exit 1 }
