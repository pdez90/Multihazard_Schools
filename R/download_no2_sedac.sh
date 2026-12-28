#!/bin/zsh
# download_no2_sedac.sh -- NASA SEDAC AQDH v1.10 (Di et al.) GeoTIFF zips.
# Uses the Earthdata login already saved in ~/.netrc; no credentials are stored or printed here.
#   ./R/download_no2_sedac.sh annual     annual NO2 and PM2.5 (2000-2016, one zip each)
#   ./R/download_no2_sedac.sh daily_pm25 daily PM2.5, one zip per month, 2010-2016
#   ./R/download_no2_sedac.sh daily_no2  daily NO2 (1-hour maximum), one zip per month, 2010-2016
cd "$(dirname "$0")/.." || exit 1
OUT=data/raw/sedac_aqdh
JAR=$(mktemp); trap 'rm -f "$JAR"' EXIT
BASE=https://data.earthdata.nasa.gov/nasa-earth/human-dimensions/sedac-root/downloads/data/aqdh
NO2=aqdh-no2-concentrations-contiguous-us-1-km-v1-10-2000-2016
PM=aqdh-pm2-5-concentrations-contiguous-us-1-km-v1-10-2000-2016
bad=0
get() { # url dest
  mkdir -p "$(dirname "$2")" || return 1
  [[ -f $2 ]] && { echo "have $2"; return 0 }
  for i in 1 2 3 4 5; do
    curl -sS -f -L --netrc -b $JAR -c $JAR --retry 3 --retry-delay 10 -C - -o $2.part "$1"
    if unzip -tqq $2.part >/dev/null 2>&1; then mv $2.part $2; echo "$(date '+%F %T') ok $2 $(stat -f %z $2)"; return 0; fi
    echo "$(date '+%F %T') try $i failed $2 ($(stat -f %z $2.part 2>/dev/null) bytes)"
    [[ $i -ge 2 ]] && rm -f $2.part; sleep $((10*i))
  done
  echo "$(date '+%F %T') FAILED $1"; bad=$((bad+1)); return 1
}
case $1 in
  annual) get $BASE/$NO2/$NO2-annual-geotiff.zip $OUT/no2/$NO2-annual-geotiff.zip
          get $BASE/$PM/$PM-annual-geotiff.zip $OUT/pm25/$PM-annual-geotiff.zip ;;
  daily_pm25) mkdir -p $OUT/pm25/daily
     for y in {2016..2010}; do for m in {01..12}; do ym=$y$m
       free=$(df -g . | tail -1 | awk '{print $4}'); [[ $free -lt 100 ]] && { echo "stopping: $free GB free"; exit 1 }
       get $BASE/$PM/$PM-$ym-geotiff.zip $OUT/pm25/daily/$PM-$ym-geotiff.zip
     done; done ;;
  daily_no2) mkdir -p $OUT/no2/daily
     for y in {2010..2016}; do for m in {01..12}; do ym=$y$m
       free=$(df -g . | tail -1 | awk '{print $4}'); [[ $free -lt 100 ]] && { echo "stopping: $free GB free"; exit 1 }
       get $BASE/$NO2/$NO2-$ym-geotiff.zip $OUT/no2/daily/$NO2-$ym-geotiff.zip
     done; done ;;
  *) echo "say annual, daily_pm25 or daily_no2"; exit 1 ;;
esac
[[ $bad -eq 0 ]] && echo "$(date '+%F %T') finished $1" || { echo "$bad files failed; run again"; exit 1 }
