(* artmc-run: checks a structure-preserving tree transducer problem given in the
   .artmc format (see README.md) with the ARTMC main loop of simple_main_loop.ml.
   stdout carries only the metric lines; everything ARTMC prints goes to stderr. *)

open Taml

type direction = Forward | Backward
type predicates = All_states | Initial_states

exception Input_error of int * string

let input_error line fmt = Printf.ksprintf (fun msg -> raise (Input_error (line, msg))) fmt

let name_re = Str.regexp "^[A-Za-z][A-Za-z0-9_]*$"
let is_name s = Str.string_match name_re s 0
let blank_re = Str.regexp "[ \t\r]+"
let words s = Str.split blank_re s

let rule_re =
  let name = "\\([A-Za-z][A-Za-z0-9_]*\\)" and sp = "[ \t\r]*" in
  Str.regexp
    ("^" ^ sp ^ name ^ sp ^ "\\((\\([^()]*\\))\\)?" ^ sp ^ "->" ^ sp ^ name ^ sp ^ ":" ^ sp ^ name ^ sp ^ "$")

let strip_comment l = match String.index_opt l '#' with Some i -> String.sub l 0 i | None -> l

type problem = {
  mutable sigma : (int * string) option;
  mutable init : (int * string) option;
  mutable trans : (int * (string list * string list * (string * string list * string * string) list)) option;
  mutable bad : (int * string) option;
  mutable preds : (int * string) list;  (* reversed *)
}

let parse_rule lineno l =
  if not (Str.string_match rule_re l 0) then input_error lineno "malformed transducer rule";
  let input = Str.matched_group 1 l and output = Str.matched_group 4 l and target = Str.matched_group 5 l in
  let children =
    match Str.matched_group 3 l with
    | exception Not_found -> []
    | args ->
      let args = List.map String.trim (String.split_on_char ',' args) in
      List.iter (fun a -> if not (is_name a) then input_error lineno "bad state name %S" a) args;
      args
  in
  (input, children, output, target)

let parse_transducer first_line body =
  let states = ref None and finals = ref None and rules = ref [] in
  List.iter
    (fun (lineno, l) ->
      match words l with
      | "states" :: qs -> if !states <> None then input_error lineno "duplicate states line"; states := Some (lineno, qs)
      | "final" :: qs -> if !finals <> None then input_error lineno "duplicate final line"; finals := Some (lineno, qs)
      | _ -> rules := (lineno, parse_rule lineno l) :: !rules)
    body;
  let need what = function Some v -> v | None -> input_error first_line "transducer without a %s line" what in
  let states_line, states = need "states" !states and finals_line, finals = need "final" !finals in
  List.iter (fun q -> if not (is_name q) then input_error states_line "bad state name %S" q) states;
  let check line q = if not (List.mem q states) then input_error line "unknown state %S" q in
  List.iter (check finals_line) finals;
  List.iter (fun (line, (_, children, _, target)) -> List.iter (check line) (target :: children)) !rules;
  (states, finals, List.rev_map snd !rules)

let read_problem file =
  let ic = open_in file in
  let rec read_lines n acc =
    match input_line ic with
    | l -> read_lines (n + 1) ((n, strip_comment l) :: acc)
    | exception End_of_file -> close_in ic; List.rev acc
  in
  let lines = List.filter (fun (_, l) -> String.trim l <> "") (read_lines 1 []) in
  let p = { sigma = None; init = None; trans = None; bad = None; preds = [] } in
  let set_once lineno what slot v = match slot with
    | Some _ -> input_error lineno "duplicate %s section" what
    | None -> Some v
  in
  let rec block start acc = function
    | (_, l) :: rest when String.trim l = "end" -> (List.rev acc, rest)
    | line :: rest -> block start (line :: acc) rest
    | [] -> input_error start "unterminated block"
  in
  let text body = String.concat "\n" (List.map snd body) in
  let rec top = function
    | [] -> ()
    | (lineno, l) :: rest ->
      (match words l with
       | "sigma" :: _ ->
         let s = String.trim l in
         p.sigma <- set_once lineno "sigma" p.sigma (lineno, String.sub s 5 (String.length s - 5));
         top rest
       | [ ("init" | "bad" | "predicate" | "transducer") as kind ] ->
         let body, rest = block lineno [] rest in
         (match kind with
          | "init" -> p.init <- set_once lineno "init" p.init (lineno, text body)
          | "bad" -> p.bad <- set_once lineno "bad" p.bad (lineno, text body)
          | "predicate" -> p.preds <- (lineno, text body) :: p.preds
          | _ -> p.trans <- set_once lineno "transducer" p.trans (lineno, parse_transducer lineno body));
         top rest
       | _ -> input_error lineno "expected sigma, init, transducer, bad or predicate")
  in
  top lines;
  p

(* Rules must relabel a symbol by a symbol of the same rank, both in sigma. *)
let check_rules sigma_line sigma rules =
  let arity = Hashtbl.create 64 in
  List.iter (fun (s, a) -> Hashtbl.replace arity (Symbol.to_string s) a) (Alphabet.to_list sigma);
  List.iter
    (fun (input, children, output, _) ->
      List.iter
        (fun sym ->
          match Hashtbl.find_opt arity sym with
          | None -> input_error sigma_line "transducer symbol %S is not in sigma" sym
          | Some a when a <> List.length children ->
            input_error sigma_line "transducer symbol %S has rank %d, used with %d children" sym a (List.length children)
          | Some _ -> ())
        [ input; output ])
    rules

let () =
  let direction = ref Forward and predicates = ref All_states and deterministic = ref false and file = ref None in
  let spec =
    [ ("--direction", Arg.Symbol ([ "forward"; "backward" ], fun s -> direction := if s = "forward" then Forward else Backward),
       " explore forward from init or backward from bad (default forward)");
      ("--predicates", Arg.Symbol ([ "all-states"; "initial-states" ],
         fun s -> predicates := if s = "all-states" then All_states else Initial_states),
       " backward collapsing by all states or initial states of predicates (default all-states)");
      ("--determinism", Arg.Symbol ([ "nondeterministic"; "deterministic" ], fun s -> deterministic := s = "deterministic"),
       " automata representation (default nondeterministic)") ]
  in
  let usage = "usage: artmc-run [OPTIONS] FILE.artmc" in
  Arg.parse spec
    (fun f -> if !file <> None then raise (Arg.Bad "exactly one FILE expected") else file := Some f)
    usage;
  let file = match !file with Some f -> f | None -> prerr_endline usage; exit 2 in
  let init, tr, itr, bad, preds, pred_num =
    try
      let p = read_problem file in
      let need what = function Some v -> v | None -> input_error 0 "missing %s section" what in
      let sigma_line, sigma_str = need "sigma" p.sigma in
      let sigma = try alphabet sigma_str with e -> input_error sigma_line "sigma: %s" (Printexc.to_string e) in
      let aut (line, s) = try automaton sigma s with e -> input_error line "automaton: %s" (Printexc.to_string e) in
      let _, tau = need "transducer" p.trans in
      let _, _, rules = tau in
      check_rules sigma_line sigma rules;
      let init = aut (need "init" p.init) and bad_src = need "bad" p.bad in
      let bad = aut bad_src in
      let pred_srcs = match List.rev p.preds with [] -> [ bad_src ] | l -> l in
      (* Numbered like Simple_main_loop.compile_and_number_preds. *)
      let preds = List.mapi (fun i src -> (string_of_int (i + 1), aut src)) pred_srcs in
      (init, Transducer_st_pres.compile_transducer tau, Transducer_st_pres.inverse_transducer tau, bad, preds,
       List.length preds + 1)
    with
    | Input_error (line, msg) -> Printf.eprintf "artmc-run: %s:%d: %s\n" file line msg; exit 2
    | Sys_error msg -> Printf.eprintf "artmc-run: %s\n" msg; exit 2
  in
  let check =
    let open Simple_main_loop in
    match !direction, !predicates with
    | Forward, All_states -> do_atrmc_strpres_fwcomp_bwcoll_allstpred
    | Forward, Initial_states -> do_atrmc_strpres_fwcomp_bwcoll
    | Backward, All_states -> do_atrmc_strpres_bwcomp_bwcoll_allstpred
    | Backward, Initial_states -> do_atrmc_strpres_bwcomp_bwcoll
  in
  if !deterministic then Simple_main_loop.switch_to_determinism () else Simple_main_loop.switch_to_nondeterminism ();
  let start = Unix.gettimeofday () in
  let result =
    match check init tr itr bad preds pred_num with
    | () -> "unsafe"
    | exception Simple_main_loop.Result_OK _ -> "safe"
    | exception Failure msg when msg = "abstraction looping" -> "unknown"
  in
  let operation = Unix.gettimeofday () -. start in
  flush stdout;
  Printf.fprintf Stdout_guard.channel "result: %s\noperation: %.6f\n" result operation;
  close_out Stdout_guard.channel
