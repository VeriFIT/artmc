# ARTMC: Abstract Regular Tree Model Checking

ARTMC is the prototype tool of abstract regular tree model checking, written in OCaml on top of the tree automata
library Timbuk/Taml. A configuration of a system is a tree, sets of configurations are finite tree automata, and steps
of the system are tree transducers. ARTMC over-approximates the reachable configurations with automata abstractions
(predicate abstraction, finite-height abstraction), checks them against the bad configurations, and refines the
abstraction when a counterexample is spurious (CEGAR). Words are unary trees, so the tool also does abstract regular
model checking of words.

This repository holds the last published version of the sources, `ARTMC-nondet` of 2015-05-26 (the version with
nondeterministic automata), as distributed with the [Hades](http://www.fit.vutbr.cz/research/groups/verifit/tools/hades/)
hardware verification tool in
[artmc.tar.gz](http://www.fit.vutbr.cz/research/groups/verifit/tools/hades/download/artmc.tar.gz). The first commit is
that archive without its compiled objects; [`README`](README) is the original description of the prototype.

## Papers

- A. Bouajjani, P. Habermehl, T. Vojnar: *Abstract Regular Model Checking*. CAV 2004, LNCS 3114, pp. 372-386.
  [doi:10.1007/978-3-540-27813-9_29](https://doi.org/10.1007/978-3-540-27813-9_29)
- A. Bouajjani, P. Habermehl, A. Rogalewicz, T. Vojnar: *Abstract Regular Tree Model Checking*. ENTCS 149(1),
  pp. 37-48, 2006. [doi:10.1016/j.entcs.2005.11.015](https://doi.org/10.1016/j.entcs.2005.11.015)
- A. Bouajjani, P. Habermehl, A. Rogalewicz, T. Vojnar: *Abstract Regular Tree Model Checking of Complex Dynamic Data
  Structures*. SAS 2006, LNCS 4134, pp. 52-70. [doi:10.1007/11823230_5](https://doi.org/10.1007/11823230_5)
- L. Holík, A. Rogalewicz: *Counterexample Analysis in Abstract Regular Tree Model Checking of Complex Dynamic Data
  Structures*. MEMICS 2007. [PDF](https://www.fit.vut.cz/person/rogalew/public/pubs/Memics-2007.pdf)

ARTMC is the model checker of the hazard systems of Hades:

- L. Charvát, A. Smrčka, T. Vojnar: *Using Formal Verification of Parameterized Systems in RAW Hazard Analysis in
  Microprocessors*. MTV 2014, pp. 83-89. [doi:10.1109/MTV.2014.21](https://doi.org/10.1109/MTV.2014.21)
- L. Charvát, A. Smrčka, T. Vojnar: *Microprocessor Hazard Analysis via Formal Verification of Parameterized Systems*.
  EUROCAST 2015, LNCS 9520, pp. 605-614. [doi:10.1007/978-3-319-27340-2_75](https://doi.org/10.1007/978-3-319-27340-2_75)
- L. Charvát, A. Smrčka, T. Vojnar: *Hades: Microprocessor Hazard Analysis via Formal Verification of Parameterized
  Systems*. MEMICS 2016, EPTCS 233, pp. 87-93. [doi:10.4204/EPTCS.233.9](https://doi.org/10.4204/EPTCS.233.9)
- L. Charvát: *Automated Verification in HW/SW Co-design*. PhD thesis, Brno University of Technology, 2019, chapter 9.
  [PDF](https://www.fit.vut.cz/study/phd-thesis-file/625/625.pdf)

## Layout

| Path                    | Contents                                                                                     |
| ----------------------- | -------------------------------------------------------------------------------------------- |
| `artmc/`                | the model checker: main loops, abstractions (`colapsing_v3.ml`, `minimize_abstr_fin_length.ml`), transducers, the compilation of pointer programs into transducers (`input.ml`, `create_transducers.ml`, `rotation.ml`) |
| `heuristics/`           | automata algorithms: simulations, reductions, antichain inclusion, bisimulation minimisation |
| `Timbuk_Distrib/`       | Timbuk 2.1 with Taml, the tree automata library ARTMC uses                                    |
| `experiments/`          | the verification problems, see below                                                         |
| `all_nonrbs.spec`       | a Timbuk automaton of the trees that are not red-black trees                                 |
| `example_transducers.ml`| how to write an automaton and a transducer and apply one to the other in the OCaml toplevel  |

The experiments are OCaml programs; `EXPR_SRCS` in the [`Makefile`](Makefile) selects the one compiled into `runbin`.

- [`simple_artmc_exprm.ml`](experiments/simple_artmc_exprm.ml) (run by `simple.ml`): parameterised systems on binary
  trees with one structure-preserving transducer each: token passing, two-way token passing, a tree arbiter,
  percolation, and leader election.
- [`rtl_artmc_exprm-bak.ml`](experiments/rtl_artmc_exprm-bak.ml): a word model (unary trees) of a processor pipeline,
  in the form Hades generates for every hazard case.
- [`dfs.ml`](experiments/dfs.ml) (`main_dfs.ml`): depth-first traversal of a binary tree with parent pointers.
- [`rb_insert_rebalance.ml`](experiments/rb_insert_rebalance.ml) (`main_rb_insert_rebalance.ml`, also with a
  generated test in `*_withGenTest.ml`) and [`rb_delete_rebalance.ml`](experiments/rb_delete_rebalance.ml)
  (`main_rb_delete_rebalance.ml`): rebalancing of a red-black tree after an insertion and a deletion. The pointer
  programs are compiled into one transducer per program line, with tree rotations as their own operations.

## License

ARTMC is under the [MIT license](LICENSE). `Timbuk_Distrib/` stays under the GNU Library General Public License
version 2 of Timbuk, see [`Timbuk_Distrib/COPYING`](Timbuk_Distrib/COPYING).
