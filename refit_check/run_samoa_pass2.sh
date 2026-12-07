#!/bin/bash
# Waits for the first Samoa pass, then fits the Samoa species whose objects the script had removed (SECOND_PASS=1).
cd /workspace/thesis/rerun_original_2026-11-24
while pgrep -f "run_original.R --args SAMOA" > /dev/null; do sleep 60; done
export PATH=/mnt/bot/box/micromamba/envs/rsim/bin:$PATH OUTDIR=out SECOND_PASS=1 OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
S=$(awk '$1=="SAMOA"{print $2}' logs/regions.txt)
nice -n 10 Rscript R/run_original.R SAMOA $S > logs/full_SAMOA_pass2.stdout 2>&1; echo "$(date "+%F %T") SAMOA pass2 exit $?" >> logs/full_done.txt
