#!/bin/bash
# Restart (2026-11-24 20:46 CST): five manuscript families only, skipping species blocks whose outputs exist. nice 10, 5 workers.
cd /workspace/thesis/rerun_original_2026-11-24
export PATH=/mnt/bot/box/micromamba/envs/rsim/bin:$PATH OUTDIR=out FAMILY_ONLY=1 SECOND_PASS=1 OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
for R in MARI SAMOA MHI PRIA NWHI; do
  S=$(awk -v r=$R '$1==r{print $2}' logs/regions.txt)
  ( nice -n 10 Rscript R/run_original.R $R $S > logs/fam_$R.stdout 2>&1; echo "$(date "+%F %T") $R family-only run exit $?" >> logs/full_done.txt ) &
done
wait
echo "$(date "+%F %T") ALL REGIONS FINISHED (five-family restriction)" >> logs/full_done.txt
nice -n 10 python3 compare/compare.py > logs/compare_final.log 2>&1; echo "$(date "+%F %T") compare exit $? ; ALL DONE (regions + compare, five families)" >> logs/full_done.txt
