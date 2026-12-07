#!/bin/bash
# Full rerun of the author's original RPresence scripts (4 regions at a time, nice 10). Started 2026-11-24.
cd /workspace/thesis/rerun_original_2026-11-24
export PATH=/mnt/bot/box/micromamba/envs/rsim/bin:$PATH OUTDIR=out OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1
printf "MARI\nSAMOA\nMHI\nPRIA\nNWHI\n" | xargs -P 4 -I{} bash -c 'S=$(awk -v r={} "\$1==r{print \$2}" logs/regions.txt); nice -n 10 Rscript R/run_original.R {} $S > logs/full_{}.stdout 2>&1; echo "$(date "+%F %T") {} exit $?" >> logs/full_done.txt'
echo "$(date "+%F %T") ALL DONE" >> logs/full_done.txt
