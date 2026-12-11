#!/bin/bash
set -eu
export LC_ALL=C OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
exec "${RSCRIPT_BIN:-Rscript}" worker.R
