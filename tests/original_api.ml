(* The problems of tests/check.sh run through the original OCaml API of artmc/dxn.ml,
   in the same order; build with
     make bin EXPR_DIR=tests EXPR_SRCS=original_api.ml && ./runbin
   "Property holds!" = safe, "Property broken!" = unsafe,
   "Failure abstraction looping" = unknown. *)
open Dxn

let sigma_u = "s:0 n:1 t:1"
let init_u = "States p0 p1 Final States p1 Transitions s -> p0 n(p0) -> p0 t(p0) -> p1 n(p1) -> p1"

let bad_u =
  "States b0 b1 b2 Final States b0 b2 Transitions
   s -> b0 n(b0) -> b0 t(b0) -> b1 n(b1) -> b1 t(b1) -> b2 n(b2) -> b2 t(b2) -> b2"

let passing_u =
  ( [ "q0"; "q1"; "q2" ], [ "q0"; "q2" ],
    [ ("s", [], "s", "q0"); ("n", [ "q0" ], "n", "q0"); ("t", [ "q0" ], "n", "q1"); ("n", [ "q1" ], "t", "q2");
      ("n", [ "q2" ], "n", "q2") ] )

let copying_u =
  ( [ "q0"; "q1"; "q2" ], [ "q0"; "q2" ],
    [ ("s", [], "s", "q0"); ("n", [ "q0" ], "n", "q0"); ("t", [ "q0" ], "t", "q1"); ("n", [ "q1" ], "t", "q2");
      ("n", [ "q2" ], "n", "q2") ] )

(* token_passing of experiments/simple_artmc_exprm.ml *)
let sigma_b = "n:0 t:0 nn:2 tt:2"
let init_b = "States p0:0 p1:0 Final States p1 Transitions n->p0 t->p1 nn(p0,p0)->p0 nn(p1,p0)->p1 nn(p0,p1)->p1"

let tau_b =
  ( [ "q0"; "q1"; "q2" ], [ "q0"; "q2" ],
    [ ("n", [], "n", "q0"); ("t", [], "n", "q1"); ("tt", [ "q0"; "q0" ], "nn", "q1"); ("nn", [ "q1"; "q0" ], "tt", "q2");
      ("nn", [ "q0"; "q1" ], "tt", "q2"); ("nn", [ "q0"; "q0" ], "nn", "q0"); ("nn", [ "q2"; "q0" ], "nn", "q2");
      ("nn", [ "q0"; "q2" ], "nn", "q2") ] )

let bad_b =
  "States p0 p1 p2 Final States p2 Transitions
   n->p0 t->p1 nn(p0,p0)->p0 tt(p0,p0)->p1 nn(p1,p0)->p1 nn(p0,p1)->p1 tt(p1,p0)->p2
   tt(p0,p1)->p2 nn(p1,p1)->p2 tt(p1,p1)->p2 nn(p2,p0)->p2 nn(p0,p2)->p2 tt(p2,p0)->p2
   tt(p0,p2)->p2 nn(p2,p1)->p2 nn(p1,p2)->p2 tt(p2,p1)->p2 tt(p1,p2)->p2 nn(p2,p2)->p2 tt(p2,p2)->p2"

let sigstar_b = "States p Final States p Transitions n->p t->p nn(p,p)->p tt(p,p)->p"

let run name f =
  Printf.printf "\n##### %s\n%!" name;
  try f () with Failure msg -> Printf.printf "##### %s: Failure %s\n%!" name msg

let () =
  run "token_passing_unary" (fun () -> atrmc_strpres_fwcomp_bwcoll_allstpred sigma_u init_u passing_u bad_u [ bad_u ]);
  run "token_copying_unary" (fun () -> atrmc_strpres_fwcomp_bwcoll_allstpred sigma_u init_u copying_u bad_u [ bad_u ]);
  run "token_passing_unary --direction backward" (fun () ->
      atrmc_strpres_bwcomp_bwcoll_allstpred ~what_run:N sigma_u init_u passing_u bad_u [ bad_u ]);
  run "token_copying_unary --direction backward" (fun () ->
      atrmc_strpres_bwcomp_bwcoll_allstpred ~what_run:N sigma_u init_u copying_u bad_u [ bad_u ]);
  run "token_passing_binary" (fun () -> atrmc_strpres_fwcomp_bwcoll_allstpred sigma_b init_b tau_b bad_b [ bad_b ]);
  run "token_passing_binary_sigstar" (fun () ->
      atrmc_strpres_fwcomp_bwcoll_allstpred sigma_b init_b tau_b bad_b [ sigstar_b ]);
  run "token_passing_binary --direction backward --determinism deterministic" (fun () ->
      atrmc_strpres_bwcomp_bwcoll_allstpred ~what_run:D sigma_b init_b tau_b bad_b [ bad_b ]);
  run "token_passing_binary_sigstar --direction backward --determinism deterministic" (fun () ->
      atrmc_strpres_bwcomp_bwcoll_allstpred ~what_run:D sigma_b init_b tau_b bad_b [ sigstar_b ]);
  run "token_passing_binary --direction backward --predicates initial-states --determinism deterministic" (fun () ->
      atrmc_strpres_bwcomp_bwcoll ~what_run:D sigma_b init_b tau_b bad_b [ bad_b ]);
  run "token_passing_binary --predicates initial-states" (fun () ->
      atrmc_strpres_fwcomp_bwcoll ~what_run:N sigma_b init_b tau_b bad_b [ bad_b ]);
  run "token_passing_binary_sigstar --direction backward --predicates initial-states --determinism deterministic"
    (fun () -> atrmc_strpres_bwcomp_bwcoll ~what_run:D sigma_b init_b tau_b bad_b [ sigstar_b ])
