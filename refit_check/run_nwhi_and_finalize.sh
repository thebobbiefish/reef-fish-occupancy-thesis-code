#!/bin/bash
# NWHI started early (5th worker) instead of waiting in the xargs queue; then wait for all regions and build the comparison.
cd /workspace/thesis/rerun_original_2026-11-24
export PATH=/mnt/bot/box/micromamba/envs/rsim/bin:$PATH OUTDIR=out OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
S=$(awk '$1=="NWHI"{print $2}' logs/regions.txt)
nice -n 10 Rscript R/run_original.R NWHI $S > logs/full_NWHI.stdout 2>&1; echo "$(date "+%F %T") NWHI exit $?" >> logs/full_done.txt
while pgrep -f "R/run_original.R" > /dev/null; do sleep 120; done
echo "$(date "+%F %T") ALL REGIONS FINISHED" >> logs/full_done.txt
nice -n 10 python3 compare/compare.py > logs/compare_final.log 2>&1; echo "$(date "+%F %T") compare exit $?" >> logs/full_done.txt
