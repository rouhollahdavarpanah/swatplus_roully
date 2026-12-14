#!/bin/bash
# Regression check on the official Ames_sub1 test data (Linux, gfortran, CMake, Python 3).
# Builds stock SWAT+ 61.0.2.61 and this branch, runs both on Ames_sub1 with
# gs_LAI_method = 0, co2_ref = 330, q_lai = 0 and no co2.cli, and compares every output number.
# Expected result: max abs difference 0.
# usage (from the repository root):  bash co2/tools/check_against_stock.sh
set -e
ROOT=$(pwd); W=${TMPDIR:-/tmp}/swatco2_check; rm -rf $W; mkdir -p $W
git worktree add -f $W/stock 61.0.2.61 >/dev/null
for t in stock co2; do
  src=$W/stock; [ $t = co2 ] && src=$ROOT
  mkdir -p $W/src_$t; cp -r $src/src $src/CMakeLists.txt $W/src_$t/
  # gfortran floating point traps stop stock 61.0.2.61 on Ames_sub1, so they are switched off for both builds
  sed -i 's/-ffpe-trap=invalid,zero,overflow,underflow //; s/-fcheck=all //' $W/src_$t/CMakeLists.txt
  cmake -S $W/src_$t -B $W/build_$t -DCMAKE_BUILD_TYPE=Release -DCMAKE_Fortran_COMPILER=gfortran -DTAG=check >/dev/null
  cmake --build $W/build_$t -j 2 >/dev/null
  cp -r $W/stock/refdata/Ames_sub1 $W/run_$t; rm -f $W/run_$t/*.txt $W/run_$t/*.out
  printf 'time.sim: check\nday_start  yrc_start   day_end   yrc_end      step\n       0      1975         0      1990         0\n' > $W/run_$t/time.sim
done
python3 $ROOT/co2/tools/add_co2_columns.py $W/run_co2 0 330 0.0
for t in stock co2; do (cd $W/run_$t && $(ls $W/build_$t/swatplus-* | head -1) > run.log); done
python3 $ROOT/co2/tools/compare_outputs.py $W/run_stock $W/run_co2
git worktree remove --force $W/stock
