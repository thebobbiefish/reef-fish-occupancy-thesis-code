#!/bin/bash
# Five-family unmarked refit (3 workers, nice). Restart-safe: finished tasks in out/aic are skipped. Rerun this script to resume.
cd /workspace/thesis/refit5
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
for try in 1 2 3; do
  nice -n 10 $HOME/micromamba/envs/rsim/bin/Rscript R/fit5.R 3 >> logs/refit5.log 2>&1 && break
  echo "retry $try $(date)" >> logs/refit5.log
done
echo "REFIT5 FINISHED $(date)" >> logs/refit5.log
