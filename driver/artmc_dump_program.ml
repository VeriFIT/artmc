(* artmc-dump-program: prints a pointer program of experiments/ compiled by
   Input.compile_program, together with the verification setup of its main_*.ml,
   in the format described in README.md. *)

open Taml

type 'p setup = {
  vars : string list;
  data : string list;
  alpha : Alphabet.t;
  program : 'p Input.compiled_program list;
  init : Automaton.t;
  restriction : Main_loop.restriction_of_abstraction;
  bad_set : (Automaton.t * Automaton.t option) option;
  predicates : (string * Automaton.t) list;
}

let pointer_preds vars data names =
  List.map (fun (n, v) -> (n, Predicate_generation.create_predicate_automaton v vars data)) names

(* The values of experiments/main_dfs.ml, main_rb_insert_rebalance.ml, main_rb_delete_rebalance.ml. *)
let dfs () =
  let vars = [ "root"; "x"; "y" ] and data = [ "marked"; "unmarked" ] in
  { vars; data; alpha = Dfs.alpha; program = Dfs.comp_dfs; init = Dfs.init_dfs; restriction = Main_loop.Unrestricted;
    bad_set = Some (Dfs.bad, None); predicates = pointer_preds vars data [ ("px", "x"); ("py", "y") ] }

let rb_insert () =
  let open Rb_insert_rebalance in
  let vars = [ "root"; "x"; "xp"; "xpp"; "y" ] and data = [ "red"; "black" ] in
  { vars; data; alpha; program = comp_rbt_reb_ins; init = init_rbt_reb_ins; restriction = Main_loop.Positive [ 1 ];
    bad_set = None;
    predicates =
      pointer_preds vars data [ ("px", "x"); ("pxp", "xp"); ("pxpp", "xpp"); ("py", "y"); ("root", "root") ]
      @ [ ("pred", Predicate_generation.create_data_predicate_automaton "red" vars data) ] }

let rb_delete () =
  let open Rb_delete_rebalance in
  let vars = [ "root"; "x"; "xp"; "y"; "w" ] and data = [ "red"; "black" ] in
  { vars; data; alpha; program = comp_rbt_reb_del; init = init_rbt_reb_del; restriction = Main_loop.Positive [ 0 ];
    bad_set = Some (get_all_nonrb_trees_del (), Some all_rb_trees_del);
    predicates =
      pointer_preds vars data [ ("px", "x"); ("pxp", "xp"); ("py", "y"); ("pw", "w"); ("root", "root") ]
      @ [ ("pred", Predicate_generation.create_data_predicate_automaton "red" vars data) ] }

let programs = [ ("dfs", dfs); ("rb-insert", rb_insert); ("rb-delete", rb_delete) ]

let out = Stdout_guard.channel
let printf fmt = Printf.fprintf out fmt

let state = Term.to_string
let states set = String.concat " " (List.map state (State_set.to_list set))

let print_transducer (_, tr_states, tr_finals, rules) =
  printf "transducer\nstates %s\nfinal %s\n" (states tr_states) (states tr_finals);
  List.iter
    (fun (input, children, output, target) ->
      let args = match children with [] -> "" | l -> "(" ^ String.concat "," (List.map state l) ^ ")" in
      printf "%s%s -> %s : %s\n" (Symbol.to_string input) args (Symbol.to_string output) (state target))
    rules;
  output_string out "end\n"

let print_automaton kind aut = printf "%s\n%send\n" kind (Automaton.to_string aut)

let print_line n line =
  let open Input in
  match line with
  | One_trans (tr, _, next) -> printf "line %d one_trans %d\n" n next; print_transducer tr
  | Two_trans (tr_then, _, next_then, tr_else, _, next_else) ->
    printf "line %d two_trans %d %d\n" n next_then next_else;
    print_transducer tr_then;
    print_transducer tr_else
  | Trans_set (trs, _, next) ->
    printf "line %d trans_set %d %d\n" n next (List.length trs);
    List.iter print_transducer trs
  | Nondet (next_then, next_else) -> printf "line %d nondet %d %d\n" n next_then next_else
  | Leftrotate_comp (syms, next) ->
    printf "line %d leftrotate %d %s\n" n next (String.concat " " (List.map Symbol.to_string syms))
  | Rightrotate_comp (syms, next) ->
    printf "line %d rightrotate %d %s\n" n next (String.concat " " (List.map Symbol.to_string syms))
  | Exit_comp -> printf "line %d exit\n" n

let () =
  let usage = "usage: artmc-dump-program " ^ String.concat "|" (List.map fst programs) in
  let name = match Sys.argv with [| _; name |] -> name | _ -> prerr_endline usage; exit 2 in
  let s = match List.assoc_opt name programs with Some f -> f () | None -> prerr_endline usage; exit 2 in
  printf "program %s\nvariables %s\ndata %s\nsigma %s\nstart 0\n" name (String.concat " " s.vars)
    (String.concat " " s.data) (String.trim (Alphabet.to_string s.alpha));
  (match s.restriction with
   | Main_loop.Unrestricted -> output_string out "abstraction all\n"
   | Main_loop.Positive lines -> printf "abstraction only %s\n" (String.concat " " (List.map string_of_int lines))
   | Main_loop.Negative lines -> printf "abstraction except %s\n" (String.concat " " (List.map string_of_int lines)));
  print_automaton "init" s.init;
  (match s.bad_set with
   | None -> ()
   | Some (bad, good) ->
     print_automaton "bad" bad;
     Option.iter (print_automaton "good") good);
  List.iter (fun (n, p) -> print_automaton ("predicate " ^ n) p) s.predicates;
  List.iteri print_line s.program;
  close_out out
