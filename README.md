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

## Build

ARTMC builds with OCaml 4.14 and camlp4 (Timbuk's parsers are camlp4 stream parsers). With Nix:

```sh
nix build                # result/bin/artmc-run and result/bin/artmc-dump-program; runs tests/check.sh
nix develop              # a shell with ocaml, camlp4 and make
```

In that shell (or with OCaml 4.14 and camlp4 installed otherwise), the original Makefile builds the experiments:

```sh
make bin && ./runbin                                     # experiments/simple.ml, the default EXPR_SRCS
make clean && make bin EXPR_SRCS="dfs.ml main_dfs.ml" && ./runbin
make tools                                               # ./artmc-run and ./artmc-dump-program
make cleanall
```

`runbin` is relinked only when its objects change: run `make clean` before building another `EXPR_SRCS`.

## artmc-run

```sh
artmc-run [--direction forward|backward] [--predicates all-states|initial-states]
          [--determinism nondeterministic|deterministic] FILE.artmc
```

`artmc-run` checks one problem with the main loop of [`simple_main_loop.ml`](artmc/simple_main_loop.ml): it
over-approximates the configurations reachable from `init` (forward) or backward-reachable from `bad` (backward) with
the backward-collapsing predicate abstraction, where the predicates are the languages of all states of the predicate
automata (`all-states`) or only the languages of the predicate automata (`initial-states`), and refines the predicates
on spurious counterexamples. The options select `do_atrmc_strpres_{fw,bw}comp_bwcoll{_allstpred,}` and
`switch_to_{non,}determinism`, as the wrappers of [`dxn.ml`](artmc/dxn.ml) do; the defaults are those of
`atrmc_strpres_fwcomp_bwcoll_allstpred`.

stdout carries only two lines, everything ARTMC prints goes to stderr:

```
result: safe|unsafe|unknown
operation: <wall-clock seconds of the verification, without parsing>
```

`safe`: a fixpoint disjoint from the bad configurations was found ("Property holds!"); `unsafe`: a bad configuration
is reachable ("Property broken!"); `unknown`: a refinement produced a predicate that was already there ("abstraction
looping"). The exit status is 0 for all three, 2 for malformed input or options.

### Input format

A `.artmc` file is line-oriented; `#` starts a comment that runs to the end of the line. It has the sections

```
sigma <name>:<rank> <name>:<rank> ...
init
<tree automaton>
end
transducer
states <state> ...
final <state> ...
<in> -> <out> : <state>                          # leaf rule
<in>(<state1>,...,<staten>) -> <out> : <state>
end
bad
<tree automaton>
end
predicate
<tree automaton>
end
```

where the `predicate` section is optional and may repeat. The predicates are the initial predicates of the
abstraction; without any, the bad automaton is the only one, as in most of the original experiments. Names are
letters, digits and `_`, starting with a letter.

A tree automaton is in the syntax of Timbuk, read by `Taml.automaton`, for example

```
States p0 p1
Final States p1
Transitions
n -> p0  t -> p1  nn(p0,p0) -> p0  nn(p1,p0) -> p1  nn(p0,p1) -> p1
```

The transducer is structure-preserving: it runs bottom-up and relabels every node. The rule
`f(q1,...,qn) -> g : q` reads a node labelled `f` whose children it reached in `q1`, ..., `qn`, writes `g`, and
reaches `q`; `f` and `g` have the same rank `n`. A tree is related to its relabelling when the root reaches a final
state.

Words are unary trees: the word `l a1 ... an`, with the leaf `l` of rank 0 and the letters `ai` of rank 1, is the tree
`an(...a1(l))`, so word automata and transducers read the word from its first letter. See
[`tests/`](tests) for word and tree problems.

## artmc-dump-program

```sh
artmc-dump-program dfs|rb-insert|rb-delete
```

prints a pointer program of the experiments (`dfs.ml`, `rb_insert_rebalance.ml`, `rb_delete_rebalance.ml`) as
compiled by `Input.compile_program`, with the setup its `main_*.ml` passes to `Main_loop.run_main_loop_predabs`:

```
program <name>
variables <pointer variables>
data <data values>
sigma <alphabet>                    # as in .artmc files
start <line>                        # the line whose configurations are init; the other lines start empty
abstraction all|only <line> ...|except <line> ...
init                                # tree automaton, as in .artmc files
...
end
bad                                 # optional: the bad configurations at the exit line
...
end
good                                # optional: configurations included in good pass the exit check
...
end
predicate <name>                    # the initial predicates of every line
...
end
line <n> one_trans <next>           # then one transducer block
line <n> two_trans <then> <else>    # then two transducer blocks: the condition holds / fails
line <n> trans_set <next> <k>       # then k transducer blocks, applied one after the other
line <n> nondet <next> <next>
line <n> leftrotate <next> <label> ...
line <n> rightrotate <next> <label> ...
line <n> exit
```

The transducer blocks are the `transducer` sections of `.artmc` files. The program steps backwards with the
rule-wise inverse of each transducer (a `trans_set` in the reverse order). A rotation is not a transducer
(`Rotation.do_left_rotate` and `do_right_rotate`): it rotates the tree at the node whose label is one of the listed
labels, which are the labels with the rotated variable.

A configuration is a binary tree: a node label is the variables pointing to the node followed by its data value,
`bot0`/`bot2` are the empty subtrees, and above the heap the left spine holds the `NULL` and `UNDEF` nodes labelled
with the variables that are null or undefined, under the root `normal`. A transducer that finds a memory error writes
`bad` instead of `normal`; such a configuration is an error at every line, and at the exit line the configurations
are also checked against `bad`/`good`.

## Tests

[`tests/check.sh`](tests/check.sh) runs `artmc-run` (`ARTMC_RUN=path`) on the problems in [`tests/`](tests) and checks
the verdicts: token passing on words (safe) and token copying on words (unsafe), and the token passing of
`simple_artmc_exprm.ml` on binary trees. [`tests/original_api.ml`](tests/original_api.ml) runs the same problems through
the original OCaml API, which gives the same verdicts:

```sh
make clean && make bin EXPR_DIR=tests EXPR_SRCS=original_api.ml && ./runbin
```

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
| `driver/`               | `artmc-run` and `artmc-dump-program`                                                         |
| `tests/`                | problems for `artmc-run` and their check                                                     |
| `flake.nix`             | the Nix build                                                                                |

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
