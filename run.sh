#!/bin/bash
cd ./ARTMC-nondet
rm -f ./experiments/rtl.cmx
rm -f ./experiments/rtl_artmc_exprm.cmx
make bin
./runbin
cd -
