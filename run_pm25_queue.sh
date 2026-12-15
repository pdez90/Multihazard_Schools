#!/bin/zsh
# Runs the PM2.5 builds one R process at a time: NACR, USHighPM2.5, then the GlobalHighPM2.5
# download (one month at a time) and its extraction. Each step skips finished years or months,
# and is retried up to three times if R stops.
cd "$(dirname "$0")"
mkdir -p logs
for p in nacr ushighpm25; do
  for i in 1 2 3; do PM25_PRODUCT=$p Rscript R/03f_pm25_products.R >> logs/03f_pm25_$p.log 2>&1 && break; done
done
for i in 1 2 3; do Rscript R/download_globalhighpm25.R >> logs/download_globalhighpm25.log 2>&1 && break; done
for i in 1 2 3; do PM25_PRODUCT=globalhighpm25 Rscript R/03f_pm25_products.R >> logs/03f_pm25_globalhighpm25.log 2>&1 && break; done
echo "queue finished $(date)"
