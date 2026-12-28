#!/bin/zsh
# EPA AQS pre-generated files, 2010-2023: daily PM2.5 (88502) and ozone (44201), with the Event Type column, and hourly
# PM2.5 (88101, 88502) and ozone, whose Qualifier column carries the fire codes. No registration needed.
cd "$(dirname "$0")/.." || exit 1
O=data/raw/aqs_events; mkdir -p $O || exit 1; bad=0
for f in daily_88502 daily_44201 hourly_88101 hourly_88502 hourly_44201; do for y in {2010..2023}; do
  z=$O/${f}_$y.zip; [[ -f $z ]] && continue
  for i in 1 2 3; do curl -sS -f --retry 3 -o $z.part https://aqs.epa.gov/aqsweb/airdata/${f}_$y.zip && unzip -tqq $z.part >/dev/null 2>&1 && { mv $z.part $z; break }; sleep 10; done
  [[ -f $z ]] && echo "$(date '+%F %T') ok $z $(stat -f %z $z)" || { echo "FAILED $z"; bad=$((bad+1)) }
done; done
[[ $bad -eq 0 ]] && echo finished || { echo "$bad files failed; run again"; exit 1 }
