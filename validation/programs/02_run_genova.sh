#!/bin/bash
# GTLab cross-program comparison -- step 2a: GENOVA 3.1 and urGENOVA 2.1 (Brennan).
# Run from the GTLab folder:  bash validation/programs/02_run_genova.sh <folder with genova36.exe and urGENOVA.exe>
# The programs are distributed free by CASMA, University of Iowa (GENOVA for PC, urGENOVA for PC).
# On Windows, run them by hand instead: give the .cc file at the "Unit 5?" prompt (GENOVA) or the
# control-card prompt (urGENOVA), and copy the .out files to validation/programs/output/.
# On Linux or macOS the script uses wine.  Each program asks for its input on the console; the
# answers are supplied on standard input.
set -e
exe_dir=${1:?give the folder that contains genova36.exe and urGENOVA.exe}
here=$(pwd)
work=$(mktemp -d)
cp validation/programs/data/*.cc "$work"/
cp "$exe_dir"/genova36.exe "$exe_dir"/urGENOVA.exe "$work"/
cd "$work"
export WINEDEBUG=-all
for f in *_genova.cc; do
  printf '%s\n%s\n' "$f" "${f%.cc}.out" | wine genova36.exe > /dev/null 2>&1 || true
done
for f in *_urgenova.cc; do
  printf '%s\n' "$f" | wine urGENOVA.exe > /dev/null 2>&1 || true
done
mkdir -p "$here/validation/programs/output"
for f in *_genova.out; do cp "$f" "$here/validation/programs/output/$f"; done
# urGENOVA names its output <data set>.out
for f in *_urgenova.cc; do b=${f%_urgenova.cc}; cp "$b.out" "$here/validation/programs/output/${b}_urgenova.out"; done
cd "$here"; rm -rf "$work"
ls validation/programs/output
