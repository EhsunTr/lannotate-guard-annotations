(**************************************************************************)
(*                                                                        *)
(*  This file is part of the Frama-C's Lannotate plug-in.                 *)
(*                                                                        *)
(*  Copyright (C) 2012-2025                                               *)
(*    CEA (Commissariat à l'énergie atomique et aux énergies              *)
(*         alternatives)                                                  *)
(*                                                                        *)
(*  you can redistribute it and/or modify it under the terms of the GNU   *)
(*  Lesser General Public License as published by the Free Software       *)
(*  Foundation, version 2.1.                                              *)
(*                                                                        *)
(*  It is distributed in the hope that it will be useful,                 *)
(*  but WITHOUT ANY WARRANTY; without even the implied warranty of        *)
(*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the         *)
(*  GNU Lesser General Public License for more details.                   *)
(*                                                                        *)
(*  See the GNU Lesser General Public License version 2.1                 *)
(*  for more details (enclosed in the file LICENSE)                       *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Utils
open Ast_const
open Exp_builder

let array_to_string l r = l ^ ",\n" ^ r

(* ===================================================================== *)
(* Annotation-Based Guard System                                         *)
(*                                                                       *)
(* Allows developers to specify guard relationships using source code    *)
(* comments of the form:                                                 *)
(*   // Lannotate guard: 1->2->3                                         *)
(*   // Lannotate guard: 1->2->3->6; 7->9                               *)
(*   /* Lannotate guard: 1->2 */                                         *)
(*                                                                       *)
(* Numbers are 1-based atom positions. "->" connects a guardian to its   *)
(* dependent within one chain. ";" separates independent chains.         *)
(* Guards are accumulated transitively across the full chain.            *)
(* ===================================================================== *)

(** Guard annotation: a list of (guardian_idx, guarded_idx, edge_negated) triples.
    edge_negated=false: atom[guarded] reachable when atom[guardian] is TRUE  (&&-chain).
    edge_negated=true:  atom[guarded] reachable when atom[guardian] is FALSE (||-chain). *)
type guard_annotation = {
  chains: (int * int * bool) list;
}

(**
   Build guard chains from a list of (atom_index, outgoing_negation) tokens.
   E.g. [(0, true); (1, false); (2, false)] produces [(0,1,true); (1,2,false)],
   meaning: atom[1] reachable when atom[0] is FALSE (OR-chain edge),
            atom[2] reachable when atom[1] is TRUE  (AND-chain edge).
*)
let tokens_to_chains (tokens : (int * bool) list) : (int * int * bool) list =
  let rec aux acc = function
    | [] | [_] -> List.rev acc
    | (a, neg_a) :: ((b, _) :: _ as rest) -> aux ((a, b, neg_a) :: acc) rest
  in
  aux [] tokens

(**
   Read source file lines around the given line number and
   look for a "Lannotate guard:" annotation comment.
   Searches up to [search_range] lines above the expression location.
*)
let parse_guard_annotation (loc : location) : guard_annotation option =
  let pos = fst loc in
  let filepath = (pos.Filepath.pos_path :> string) in
  let expr_line = pos.Filepath.pos_lnum in
  (* How many lines above the expression location to search for the annotation comment.
     1 covers the common case (annotation immediately before the `if`).
     3 is needed when:
       - the `if` is nested inside a block and the condition spans multiple lines
         (Frama-C's eloc may point to a non-first line of the condition), or
       - there is a blank line between the annotation comment and the `if`.
     Keeping this small (≤5) prevents annotations from bleeding across separate
     statements that happen to be in the same function. *)
  let search_range = 5 in
  try
    let ic = open_in filepath in
    let lines = ref [] in
    let line_num = ref 0 in
    (try while true do
       let line = input_line ic in
       incr line_num;
       (* Keep lines in the search window: from (expr_line - search_range) to expr_line *)
       if !line_num >= expr_line - search_range && !line_num <= expr_line then
         lines := line :: !lines
     done with End_of_file -> ());
    close_in ic;
    (* Search for "Lannotate guard:" pattern in collected lines *)
    let guard_re = Str.regexp {|.*[Ll]annotate guard: *\(.*\)|} in
    let found = List.find_opt (fun line ->
        Str.string_match guard_re line 0
      ) !lines
    in
    match found with
    | None -> None
    | Some line ->
      let payload = Str.matched_group 1 line in
      (* Strip trailing comment closers: */ or nothing *)
      let payload = Str.global_replace (Str.regexp {|\*/.*||}) "" payload in
      let payload = String.trim payload in
      (* Syntax: "1->2->3; !4->5"
           Numbers are 1-based.  "->" connects guardian to dependent.
           A "!" prefix on a number means that atom guards the next atom
           via FALSE (OR short-circuit): !N->M means atom M is reachable
           only when atom N is FALSE. *)
      let chains =
        let chain_strs = String.split_on_char ';' payload in
        List.flatten (List.map (fun chain_str ->
            let chain_str = String.trim chain_str in
            let tokens = Str.split (Str.regexp "->") chain_str in
            let parsed = List.filter_map (fun t ->
                let t = String.trim t in
                let neg = String.length t > 0 && t.[0] = '!' in
                let t_num = if neg
                  then String.trim (String.sub t 1 (String.length t - 1))
                  else t in
                (* 1-based in the annotation, 0-based internally *)
                try let n = int_of_string t_num in
                  if n >= 1 then Some (n - 1, neg) else None
                with Failure _ -> None
              ) tokens in
            tokens_to_chains parsed
          ) chain_strs)
      in
      if chains = [] then begin
        Options.warning "Lannotate guard annotation produced no valid chains, ignoring: %s" payload;
        None
      end else
        Some { chains }
  with Sys_error msg ->
    Options.warning "Could not read source file for guard annotation: %s" msg;
    None

(**
   Collect all transitive guardians for a given atom index.
   Returns a list of (guardian_idx, edge_negated) pairs.
   edge_negated=true means the guard expression for that guardian is !atom[guardian_idx].
   E.g. with chains [(0,1,true); (1,2,false)], atom 2 needs guards [(0,true); (1,false)]
   meaning the safe guard prefix for atom 2 is: !atom[0] && atom[1].
*)
let collect_guardians (annot : guard_annotation) (atom_idx : int) : (int * bool) list =
  let direct_guardians idx =
    List.filter_map (fun (g, guarded, neg) ->
        if guarded = idx then Some (g, neg) else None
      ) annot.chains
  in
  let rec collect visited idx =
    let directs = direct_guardians idx in
    List.fold_left (fun acc (g, neg) ->
        if List.exists (fun (gi, _) -> gi = g) acc then acc
        else collect ((g, neg) :: acc) g
      ) visited directs
  in
  let guardians = collect [] atom_idx in
  List.sort (fun (a, _) (b, _) -> compare a b) guardians

(**
   Collect all transitive dependents for a given atom index.
   E.g. with chains [(3,4); (4,5)], atom 3 has dependents [4; 5]
   (atom 3 guards atom 4, atom 4 guards atom 5).
*)
let collect_dependents (annot : guard_annotation) (atom_idx : int) : int list =
  let queue = Queue.create () in
  let visited = Hashtbl.create 8 in
  (* Seed with direct dependents *)
  List.iter (fun (g, d, _) ->
      if g = atom_idx && not (Hashtbl.mem visited d) then begin
        Hashtbl.add visited d ();
        Queue.add d queue
      end
    ) annot.chains;
  while not (Queue.is_empty queue) do
    let current = Queue.pop queue in
    List.iter (fun (g, d, _) ->
        if g = current && not (Hashtbl.mem visited d) then begin
          Hashtbl.add visited d ();
          Queue.add d queue
        end
      ) annot.chains
  done;
  Hashtbl.fold (fun k () acc -> k :: acc) visited []

(**
   Return true when every atom (0 .. n_atoms-1) participates in at least
   one chain pair (i.e. the annotation covers the whole expression).
*)
let all_atoms_in_chain (annot : guard_annotation) (n_atoms : int) : bool =
  let in_chain = Hashtbl.create 8 in
  List.iter (fun (g, d, _) ->
      Hashtbl.replace in_chain g ();
      Hashtbl.replace in_chain d ()
    ) annot.chains;
  let covered = Hashtbl.length in_chain in
  covered >= n_atoms

(**
   Build the guard expression for a given atom.
   Returns None if no guards are needed, or Some(guard_exp) where
   guard_exp is the conjunction of all guardian atoms.
*)
let build_guards_for_atom
    (atoms : exp list)
    (annot : guard_annotation)
    (atom_idx : int) : exp option =
  let signed_guardians = collect_guardians annot atom_idx in
  let valid = List.filter (fun (i, _) -> i >= 0 && i < List.length atoms) signed_guardians in
  match valid with
  | [] -> None
  | _ ->
    (* For each guardian: positive edge → use atom as-is; negative edge → use !atom *)
    let guard_exps = List.map (fun (i, neg) ->
        let a = List.nth atoms i in
        if neg then lnot a else a
      ) valid in
    Some (join LAnd guard_exps)

(**
   Generate labels for n-CC coverage from a Boolean expression.
   And puts them all in a single block statement.

   When a "Lannotate guard:" annotation is present in the source code
   near the expression, guard expressions are prepended to atoms
   that require them (based on transitive guard chains).
*)
let gen_labels_ncc mk_label n (bexpr : exp) : stmt =
  let loc = bexpr.eloc in
  let atoms = atomic_conditions bexpr in
  let natoms = List.length atoms in
  Options.debug "%d atoms in @[%a@]" natoms Printer.pp_exp bexpr;

  (* Check for guard annotation in source comments *)
  let guard_annot = parse_guard_annotation loc in

  (* Compute subsets of m atoms *)
  let n = if n <= 0 then natoms else min n natoms in
  let subsets = combine n atoms in
  Options.debug "%d subsets of %d atoms" (List.length subsets) n;

  (* For each subset of atoms, generate signed subsets and create labels *)
  let for_subset (acc : stmt list) (subset : exp list) : stmt list =
    match guard_annot with
    | None ->
      (* No annotation: use original simple behavior *)
      let signed_subsets = sign_combine ~pos:(fun id -> id) ~neg:lnot subset in
      List.fold_left (fun acc signed_subset ->
          let exp = join LAnd signed_subset in
          mk_label exp [] loc :: acc
        ) acc signed_subsets
    | Some annot ->
      (* With annotation: track original atom indices through sign combinations
         so we can apply the correct guards to each atom. *)
      let indexed_subset = List.map (fun atom ->
          (* Find the original index of this atom in the full atoms list.
             We use physical equality (==) since atoms come from atomic_conditions. *)
          let idx = ref (-1) in
          List.iteri (fun i a -> if a == atom then idx := i) atoms;
          (!idx, atom)
        ) subset
      in
      (* Generate sign combinations, preserving index info *)
      let signed_indexed_subsets = sign_combine
          ~pos:(fun (i, a) -> (i, a, false))     (* positive: original atom *)
          ~neg:(fun (i, a) -> (i, lnot a, true)) (* negative: negated atom *)
          indexed_subset
      in
      List.fold_left (fun acc signed_indexed_subset ->
          (* Build a sign map: orig_idx -> is_negative for every atom in this subset.
             This lets us know whether a guardian is present as positive, negative,
             or absent when deciding how to guard each atom. *)
          let sign_map =
            List.fold_left (fun m (i, _, is_neg) -> (i, is_neg) :: m)
              [] signed_indexed_subset
          in

          (* Classify a guardian's status in the current signed subset:
               `Present_positive  -- guardian is here and positive (guard implicit via &&)
               `Present_negative  -- guardian is here but negated (dangerous for dependents)
               `Absent            -- guardian not in this subset (must prepend explicitly) *)
          let guardian_status g =
            match List.assoc_opt g sign_map with
            | Some false -> `Present_positive
            | Some true  -> `Present_negative
            | None       -> `Absent
          in

          (* Compute the contribution of one atom to the label expression.
             Returns None to signal that the whole label should be dropped
             (infeasible: positive atom whose guardian is false in this subset). *)
          let compute_atom_contribution (orig_idx, signed_atom, is_neg) =
            let signed_guardians = collect_guardians annot orig_idx in
            (* A guardian is "unsatisfied" (its dependent is unreachable) when:
               - positive edge (neg=false): guardian atom is Present_negative (atom=false)
               - negative edge (neg=true):  guardian atom is Present_positive (atom=true) *)
            let any_guardian_unsatisfied =
              List.exists (fun (g, edge_neg) ->
                  match edge_neg, guardian_status g with
                  | false, `Present_negative -> true
                  | true,  `Present_positive -> true
                  | _ -> false
                ) signed_guardians
            in
            (* Build guard expressions for guardians absent from this subset,
               using the correct sign per edge negation flag. *)
            let absent_guard_exps () =
              List.filter_map (fun (g, edge_neg) ->
                  match guardian_status g with
                  | `Absent ->
                    let atom_g = List.nth atoms g in
                    Some (if edge_neg then lnot atom_g else atom_g)
                  | _ -> None
                ) signed_guardians
            in
            if is_neg then begin
              if any_guardian_unsatisfied then
                (* Guardian makes this atom unreachable; cannot safely evaluate
                   even as a negation.  Replace with 1 (STRIP). *)
                Some (one ())
              else begin
                match absent_guard_exps () with
                | [] -> Some signed_atom
                | gs -> Some (binop LAnd (join LAnd gs) signed_atom)
              end
            end else begin
              if any_guardian_unsatisfied then
                (* Positive atom whose guardian is unsatisfied → logically infeasible.
                   Signal the caller to drop the entire label. *)
                None
              else begin
                match absent_guard_exps () with
                | [] -> Some signed_atom
                | gs -> Some (binop LAnd (join LAnd gs) signed_atom)
              end
            end
          in

          (* Evaluate all contributions; drop the label if any atom is infeasible. *)
          let contributions_opt =
            List.map compute_atom_contribution signed_indexed_subset
          in
          if List.mem None contributions_opt then
            acc  (* infeasible combination — skip *)
          else begin
            let contributions = List.filter_map (fun x -> x) contributions_opt in
            let exp = join LAnd contributions in
            mk_label exp [] loc :: acc
          end
        ) acc signed_indexed_subsets
  in
  List.rev (List.fold_left for_subset [] subsets)
  |> Stmt_builder.block

(** Generate DC labels for the given Boolean formula *)
let gen_labels_dc mk_label bexpr =
  let loc = bexpr.eloc in
  let l1 = mk_label bexpr [] loc in
  let l2 = mk_label (lnot bexpr) [] loc in
  Stmt_builder.block [l1;l2]

(** Generate GACC labels for one particular active clause (unannotated) *)
let gen_labels_gacc_for mk_label whole part =
  let loc = whole.eloc in
  let w0 = replace ~whole ~part ~repl:(one ()) in
  let w1 = replace ~whole ~part ~repl:(zero ()) in

  (* rather than to test w0 != w1, do (w0 && !w1) || (!w0 && w1) *)
  let indep = niff w0 w1 in

  let a_indep = binop LAnd part indep in
  let na_indep = binop LAnd (lnot part) indep in

  List.map (fun e -> mk_label e [] loc) [a_indep; na_indep]

(**
   Generate GACC labels for one atom when a guard annotation is present.

   Instead of the standard `part && indep` / `!part && indep` (which moves
   `part` to the left of its guards and causes unsafe dereferences), we keep
   `part` in its natural position inside `whole`:

   - Positive label: `whole` itself — `part` is positive in its natural place,
     guards precede it via short-circuit as written.

   - Negative label (STRIP rule): two cases depending on whether `part` is
     itself a guardian of other atoms:
     * `part` IS a guardian (has dependents): use `!part` alone.
       Evaluating `part`'s dependents inside `whole` when `part` is false
       would be unsafe (they're only reachable when `part` is true).
     * `part` is NOT a guardian (it's a leaf or a guarded atom): use
       `whole[part := !part]` — negate `part` in its natural position.
       The guards of `part` remain on the left and protect the evaluation.
*)
let gen_labels_gacc_for_annotated mk_label whole annot atoms part_idx =
  let part = List.nth atoms part_idx in
  let loc = whole.eloc in

  (* Negative: STRIP if part is a guardian (has any outgoing edge), else negate in place *)
  let is_guardian =
    List.exists (fun (guardian, _, _) -> guardian = part_idx) annot.chains
  in
  let neg_label =
    if is_guardian then begin
      let n_atoms = List.length atoms in
      if all_atoms_in_chain annot n_atoms then
        (* All atoms are in the annotation chain (e.g. "first, second, third" for
           a 3-atom expression).  Use a standalone STRIP expression: the guards of
           `part` prepended to `!part`.  Dependents are completely dropped because
           they are unsafe when `part` is false and there are no non-chain atoms to
           preserve. *)
        match build_guards_for_atom atoms annot part_idx with
        | None      -> lnot part               (* e.g. !ptr *)
        | Some gexp -> binop LAnd gexp (lnot part)  (* e.g. ptr && !ptr->next *)
      else begin
        (* Partial annotation: some atoms are outside the chain (e.g. the three
           OR-connected atoms in test_nested_pointers).  We must keep those
           non-chain atoms in the label.
           Strategy:
             1. Replace `part` with `!part` inside `whole` — the guards of `part`
                are already naturally present in `whole` to the left, so we do NOT
                need to prepend them explicitly.
             2. For every transitive dependent of `part`, replace its expression
                with the integer literal `1` (true, no pointer dereference).
                This makes the downstream chain safe: none of the pointers guarded
                by `part` are dereferenced. *)
        let with_neg = replace ~whole ~part ~repl:(lnot part) in
        let deps = collect_dependents annot part_idx in
        let n_atoms = List.length atoms in
        let deps = List.filter (fun i -> i >= 0 && i < n_atoms) deps in
        List.fold_left (fun expr dep_idx ->
            let dep = List.nth atoms dep_idx in
            replace ~whole:expr ~part:dep ~repl:(one ())
          ) with_neg deps
      end
    end else
      replace ~whole ~part ~repl:(lnot part)  (* whole[part := !part] *)
  in

  [mk_label neg_label [] loc]

let hlab_cacc = ref [| |]

(** Generate GACC labels for the given Boolean formula *)
let gen_labels_gacc mk_label bexpr =
  let loc = bexpr.eloc in
  let atoms = atomic_conditions bexpr in
  match parse_guard_annotation loc with
  | None ->
    (* No annotation: use standard GACC (part && indep) *)
    atoms
    |> List.map (gen_labels_gacc_for mk_label bexpr)
    |> List.flatten
    |> Stmt_builder.block
  | Some annot ->
    (* Annotation present: emit whole once, then one negative label per atom *)
    let pos = mk_label bexpr [] loc in
    let negs =
      List.mapi (fun i _ ->
          gen_labels_gacc_for_annotated mk_label bexpr annot atoms i
        ) atoms
      |> List.flatten
    in
    (pos :: negs) |> Stmt_builder.block

(** Generate CACC labels for one particular active clause *)
let gen_labels_cacc_for mk_label whole part =
  Annotators.label_function_vinfo := !Annotators.pc_label_bindings;
  let loc = whole.eloc in
  let w0 = replace ~whole ~part ~repl:(one ()) in
  let w1 = replace ~whole ~part ~repl:(zero ()) in

  let binding_id = Annotators.next_binding () in

  (* rather than to test w0 != w1, do (w0 && !w1) || (!w0 && w1) *)
  let indep = niff w0 w1 in

  let a_indep = binop LAnd part (Cil.copy_exp indep) in
  let na_indep = binop LAnd (lnot part) (Cil.copy_exp indep) in

  let l = mk_label a_indep [integer binding_id; integer 1 ; mk (Const (CStr "pa")) ; whole] loc in
  let idl = Annotators.getCurrentLabelId () in
  let r = mk_label na_indep [integer binding_id; integer 1 ; mk (Const (CStr "pb")) ; whole] loc in
  let idr = Annotators.getCurrentLabelId () in

  hlab_cacc := Array.append !hlab_cacc [| (idl,idr) |];
  Annotators.label_function_vinfo := !Annotators.pc_label;
  [ l ; r ]

(** Compute the pb (negated) expression for CACC with annotation.
    Same logic as gen_labels_gacc_for_annotated's neg_label:
    - guardian atom: !part standalone (strip unsafe dependents)
    - guarded atom:  whole[part := !part, strip deps] (negate in natural place) *)
let gen_neg_cacc_for_annotated whole annot atoms part_idx =
  let part = List.nth atoms part_idx in
  let is_guardian =
    List.exists (fun (guardian, _, _) -> guardian = part_idx) annot.chains
  in
  if is_guardian then begin
    let n_atoms = List.length atoms in
    if all_atoms_in_chain annot n_atoms then
      match build_guards_for_atom atoms annot part_idx with
      | None      -> lnot part
      | Some gexp -> binop LAnd gexp (lnot part)
    else begin
      let with_neg = replace ~whole ~part ~repl:(lnot part) in
      let deps = collect_dependents annot part_idx in
      let n_atoms = List.length atoms in
      let deps = List.filter (fun i -> i >= 0 && i < n_atoms) deps in
      List.fold_left (fun expr dep_idx ->
          let dep = List.nth atoms dep_idx in
          replace ~whole:expr ~part:dep ~repl:(one ())
        ) with_neg deps
    end
  end else
    replace ~whole ~part ~repl:(lnot part)

(** Generate CACC labels for the given Boolean formula *)
let gen_labels_cacc mk_label bexpr =
  let loc = bexpr.eloc in
  let atoms = atomic_conditions bexpr in
  match parse_guard_annotation loc with
  | None ->
    atoms
    |> List.map (gen_labels_cacc_for mk_label bexpr)
    |> List.flatten
    |> Stmt_builder.block
  | Some annot ->
    Annotators.label_function_vinfo := !Annotators.pc_label_bindings;
    (* pa = whole, shared across all atoms (emit once, reuse its id).
       Each atom gets its own pb and its own hyperlabel <pa_id . pb_id>. *)
    let binding_id_pa = Annotators.next_binding () in
    let pa_stmt = mk_label bexpr [integer binding_id_pa; integer 1; mk (Const (CStr "pa")); bexpr] loc in
    let idl = Annotators.getCurrentLabelId () in
    let pb_stmts =
      List.mapi (fun i _ ->
          let pb_expr = gen_neg_cacc_for_annotated bexpr annot atoms i in
          let binding_id_pb = Annotators.next_binding () in
          let r = mk_label pb_expr [integer binding_id_pb; integer 1; mk (Const (CStr "pb")); bexpr] loc in
          let idr = Annotators.getCurrentLabelId () in
          hlab_cacc := Array.append !hlab_cacc [| (idl, idr) |];
          r
        ) atoms
    in
    Annotators.label_function_vinfo := !Annotators.pc_label;
    Stmt_builder.block (pa_stmt :: pb_stmts)

(** Generate CACC hyperlabels *)
let couple_to_string c = Annotators.next_hl() ^ ") <l" ^ (string_of_int (fst c)) ^ ".l" ^ (string_of_int (snd c)) ^ "|;pa!=pb;>"

let store_hyperlabel_data out str =
  let formatter = Format.formatter_of_out_channel out in
  Format.fprintf formatter "%s@." str

let gen_hyperlabels_cacc = ref (fun () ->
    let data_filename = (Filename.chop_extension (Annotators.get_file_name ())) ^ ".hyperlabels" in
    Options.feedback "write hyperlabel data (to %s)" data_filename;
    let out = open_out_gen [Open_creat; Open_append] 0o644 data_filename in
    store_hyperlabel_data out  (Array.fold_right array_to_string (Array.map couple_to_string !hlab_cacc) "");
    close_out out)



let hlab_racc = ref [| |]

let handle_list_l la a = List.concat [ la ; [  mk (Const (CStr ("cA" ^ (string_of_int ((List.length la) / 2 + 1))))) ; a ] ]
let handle_list_r la a = List.concat [ la ; [  mk (Const (CStr ("cB" ^ (string_of_int ((List.length la) / 2 + 1))))) ; a ] ]

(** Generate RACC labels for one particular active clause *)
let gen_labels_racc_for mk_label whole atoms part =
  Annotators.label_function_vinfo := !Annotators.pc_label_bindings;
  let loc = whole.eloc in
  let w0 = replace ~whole ~part ~repl:(one ()) in
  let w1 = replace ~whole ~part ~repl:(zero ()) in

  let binding_id = Annotators.next_binding () in

  (* rather than to test w0 != w1, do (w0 && !w1) || (!w0 && w1) *)
  let indep = niff w0 w1 in

  let a_indep = binop LAnd part indep in
  let na_indep = binop LAnd (lnot part) indep in

  (* Use physical inequality (!=) not structural (<>) — atoms come from
     atomic_conditions so physical identity is the correct check, and
     structural <> on CIL exp records with shared AST nodes causes
     exponential traversal (OOM on pointer-typed atoms). *)
  let atoms_without_current = List.filter (fun a -> part != a) atoms in
  let l = mk_label a_indep (List.concat [[integer binding_id; integer (List.length atoms_without_current)] ; List.fold_left handle_list_l [] atoms_without_current]) loc in
  let idl = Annotators.getCurrentLabelId () in
  let r = mk_label na_indep (List.concat [[integer binding_id; integer (List.length atoms_without_current)] ; List.fold_left handle_list_r [] atoms_without_current]) loc in
  let idr = Annotators.getCurrentLabelId () in

  hlab_racc := Array.append !hlab_racc [| (idl,(idr,(List.length atoms_without_current))) |];
  Annotators.label_function_vinfo := !Annotators.pc_label;
  [ l ; r ]

(** Generate annotated RACC labels for one particular active clause.
    Instead of extracting `part && indep(part, whole)` / `!part && indep(part, whole)`,
    atoms stay at their natural position:
      pa = whole                                 (part is true, outcome true)
      pb = whole[part := !part, strip deps]      (part is false, outcome negated)
    Independence is enforced by the hyperlabel equality cAj == cBj for other atoms.

    Binding safety: in the pb case, if part is a guardian atom then any dependent
    atom d (e.g. ptr->next when part=ptr) CANNOT be placed directly as a C function
    argument — all args are evaluated eagerly before the call, so ptr->next segfaults
    when ptr=NULL.  Instead we emit  [guards_of_d && d]  as the pb binding value.
    C's own short-circuit evaluation makes this safe: when any guardian is false the
    whole chain short-circuits to 0 before touching the unsafe dereference.  The
    value 0 is also semantically honest — it signals "this atom was unreachable
    because its guard did not hold".  n is preserved so the hyperlabel structure
    (cA1==cB1, …, cAn==cBn) is unchanged. *)
let gen_labels_racc_for_annotated mk_label whole annot atoms part_idx =
  Annotators.label_function_vinfo := !Annotators.pc_label_bindings;
  let part = List.nth atoms part_idx in
  let loc = whole.eloc in
  let binding_id = Annotators.next_binding () in

  (* pa = part && indep  — same structure as unannotated, with guardian prefix
     for atoms that have one.
     pb = [guard &&] !part  — simple negation with guardian prefix for SC safety.

     Special case: NEGATED guardian atom (e.g. annotation "!1->2").
       A negated guardian means: when this atom is TRUE, its dependents are UNSAFE
       (e.g. skip==true means ptr is invalid — dereferencing it
       is illegal).  Short-circuit at || ensures the dependent is never evaluated
       when the guardian is true.
       - pa: `part` alone — SC makes dependents irrelevant; evaluating indep (which
             contains the dependent) would dereference the invalid pointer.
       - pb: `!part && dep1 && dep2 ...` — when the guardian is false, the dependents
             are now SAFE to evaluate (the negated condition holds).  Including them
             gives meaningful coverage of the "other part". *)
  let is_negated_guardian =
    List.exists (fun (g, _, neg) -> g = part_idx && neg) annot.chains
  in
  (* Check if this atom's own guardians include any negated edge ("!K->part_idx").
     When true, `indep` naturally evaluates to !guardian (because whole = G || part,
     so w0=1, w1=G, indep = !G).  We can rely on `indep && part` without an
     extra explicit prepend — the safety check is already inside `indep`. *)
  let guardians_of_part = collect_guardians annot part_idx in
  let has_negated_guardian_edge =
    List.exists (fun (_, neg) -> neg) guardians_of_part
  in
  let w0 = replace ~whole ~part ~repl:(one ()) in
  let w1 = replace ~whole ~part ~repl:(zero ()) in
  let indep = niff w0 w1 in
  let pa_expr =
    if is_negated_guardian then
      (* Part alone: SC at || means guardian=true solely controls the outcome.
         Evaluating indep (which contains a dep dereference) would be unsafe. *)
      part
    else if has_negated_guardian_edge then
      (* indep already contains !guardian naturally — no extra prepend needed.
         Put indep first so SC kicks in before evaluating part's dereference.
         e.g. !skip && p->value >= q->value *)
      binop LAnd indep part
    else
      (* Positive guardian or no guardian: explicit prepend if needed. *)
      match build_guards_for_atom atoms annot part_idx with
      | Some guard -> binop LAnd guard (binop LAnd part indep)
      | None -> binop LAnd part indep
  in
  let pb_expr =
    if is_negated_guardian then begin
      (* !part && dep1 && dep2 ... — guardian false ⟹ dependents safe *)
      let dep_idxs = collect_dependents annot part_idx in
      let n_atoms = List.length atoms in
      let dep_idxs = List.filter (fun i -> i >= 0 && i < n_atoms) dep_idxs in
      let dep_atoms = List.map (List.nth atoms) dep_idxs in
      List.fold_left (binop LAnd) (lnot part) dep_atoms
    end else
      (* Normal case: [guard &&] !part *)
      match build_guards_for_atom atoms annot part_idx with
      | Some guard -> binop LAnd guard (lnot part)
      | None -> lnot part
  in

  (* Build indexed list to track original indices alongside atoms *)
  let indexed_atoms = List.mapi (fun i a -> (i, a)) atoms in
  let indexed_without_current = List.filter (fun (_, a) -> part != a) indexed_atoms in
  let n = List.length indexed_without_current in

  (* Wrap a binding atom with its guardian chain if it has one.
     This ensures every C argument passed to pc_label_bindings is safe to
     evaluate: guard_exp && atom short-circuits when the guardian is false,
     so no unsafe dereference (e.g. ptr->next) is ever reached when its guard
     (ptr) does not hold.  Atoms with no guardian are returned as-is.
     This applies equally to pa and pb binding lists: an atom in the
     "other atoms" list may be a dependent of a *different* guardian from
     the current part (e.g. *(ptr2+0) is a dep of ptr2, not of ptr1), so we
     must guard it regardless of which atom is being focused on. *)
  let guarded_binding (j, atom) =
    match build_guards_for_atom atoms annot j with
    | Some guard_exp -> binop LAnd guard_exp atom
    | None -> atom
  in

  let pa_atoms = List.map guarded_binding indexed_without_current in
  let pb_atoms = List.map guarded_binding indexed_without_current in

  let l = mk_label pa_expr (List.concat [[integer binding_id; integer n] ;
      List.fold_left handle_list_l [] pa_atoms]) loc in
  let idl = Annotators.getCurrentLabelId () in
  let r = mk_label pb_expr (List.concat [[integer binding_id; integer n] ;
      List.fold_left handle_list_r [] pb_atoms]) loc in
  let idr = Annotators.getCurrentLabelId () in

  hlab_racc := Array.append !hlab_racc [| (idl,(idr, n)) |];
  Annotators.label_function_vinfo := !Annotators.pc_label;
  [ l ; r ]

(** Generate RACC labels for the given Boolean formula *)
let gen_labels_racc mk_label bexpr =
  let loc = bexpr.eloc in
  let atoms = atomic_conditions bexpr in
  match parse_guard_annotation loc with
  | None ->
    List.map (gen_labels_racc_for mk_label bexpr atoms) atoms
    |> List.flatten
    |> Stmt_builder.block
  | Some annot ->
    List.mapi (fun i _ -> gen_labels_racc_for_annotated mk_label bexpr annot atoms i) atoms
    |> List.flatten
    |> Stmt_builder.block

(** Generate RACC hyperlabels *)
let rec generate_equalities i =
  match i with
  | 0 -> " "
  | 1 -> "cA1 == cB1"
  | _ -> (generate_equalities (i-1)) ^ " && " ^ "cA" ^ (string_of_int i)  ^ "== cB" ^ (string_of_int i)

let couple_to_string c =
  Annotators.next_hl() ^ ") <l"
  ^ (string_of_int (fst c)) ^ ".l"
  ^ (string_of_int (fst (snd c)))
  ^ "|;"
  ^ generate_equalities (snd (snd c))
  ^ ";>"

let gen_hyperlabels_racc = ref (fun () ->
    let data_filename = (Filename.chop_extension (Annotators.get_file_name ())) ^ ".hyperlabels" in
    Options.feedback "write hyperlabel data (to %s)" data_filename;
    let out = open_out_gen [Open_creat; Open_append] 0o644 data_filename in
    store_hyperlabel_data out  (Array.fold_right array_to_string (Array.map couple_to_string !hlab_racc) "");
    close_out out)




(** Generate GICC labels for the given Boolean formula *)
let gen_labels_gicc_for mk_label whole part =
  let loc = whole.eloc in
  (* Compute negative and positive Shannon's factors wrt to part *)
  let factor0 = replace ~whole ~part ~repl:(zero ()) in
  let factor1 = replace ~whole ~part ~repl:(one ()) in
  (* Check the inactivity of part *)
  let inactive = iff factor0 factor1 in

  let true_inactive = binop LAnd part inactive in
  let false_inactive = binop LAnd (lnot part) inactive in
  let true_inactive_true = binop LAnd true_inactive whole in
  let true_inactive_false = binop LAnd true_inactive (lnot whole) in
  let false_inactive_true = binop LAnd false_inactive whole in
  let false_inactive_false = binop LAnd false_inactive (lnot whole) in
  List.map (fun e -> mk_label e [] loc) [
    true_inactive_true;
    true_inactive_false;
    false_inactive_true;
    false_inactive_false;
  ]

(**
   Generate GICC labels for one atom when a guard annotation is present.

   Natural-position approach — mirrors GACC: never extract a guarded atom to
   the left of the label expression.

   - Non-guarded atom (root guardian, e.g. `ptr`):
     Only emit 2 labels for the *positive* part case: `(part && inactive) && ±whole`.
     The negated case `(!part && inactive) && ±whole` is always infeasible
     (if `part` is false, `whole` is vacuously false) so it is not emitted.

   - Guarded atom (e.g. `ptr->next`):
     Drop the `part/!part` prefix entirely.  Compute `inactive_safe` from a
     version of `whole` where `part`'s own dependents are replaced with
     `one()`.  Emit 2 labels: `inactive_safe && whole`, `inactive_safe && !whole`.
     The atom stays in its natural position inside `whole` and `inactive_safe`
     never requires dereferencing through a null guardian.
*)
let gen_exprs_gicc_for_annotated whole annot atoms part_idx =
  let part = List.nth atoms part_idx in
  let guardians = collect_guardians annot part_idx in
  if guardians <> [] then begin
    (* Guarded atom: strip part's dependents from whole before computing
       cofactors so that inactive_safe contains no unsafe dereferences. *)
    let dependents = collect_dependents annot part_idx in
    let n_atoms = List.length atoms in
    let dependents = List.filter (fun i -> i >= 0 && i < n_atoms) dependents in
    let whole_safe =
      List.fold_left (fun w dep_idx ->
          replace ~whole:w ~part:(List.nth atoms dep_idx) ~repl:(one ())
        ) whole dependents
    in
    let factor0 = replace ~whole:whole_safe ~part ~repl:(zero ()) in
    let factor1 = replace ~whole:whole_safe ~part ~repl:(one ()) in
    let inactive_safe = iff factor0 factor1 in
    (* When every guardian of this atom uses a negated edge (OR-chain), the
       atom is inactive precisely when the guardian is TRUE, which via OR
       short-circuit makes `whole` always TRUE.  So `inactive_safe && !whole`
       would be infeasible and must not be emitted. *)
    let all_guardians_neg =
      List.for_all (fun (_g_idx, neg) -> neg) guardians
    in
    if all_guardians_neg then
      [ binop LAnd inactive_safe whole ]
    else
      [
        binop LAnd inactive_safe whole;
        binop LAnd inactive_safe (lnot whole);
      ]
  end else begin
    (* Root guardian atom (no guardians of its own). Two sub-cases:

       NEGATED guardian (e.g. "!K->dep" annotation): part=K, when K is TRUE the
       dependent is SC-skipped via ||, so K being true makes `dep` UNSAFE to evaluate.
       `inactive` for such an atom = iff(whole[K:=0], whole[K:=1])
                                   = iff(dep, 1)
                                   = dep   ← the unsafe dereference itself!
       So we MUST NOT use `inactive` in the K=true labels.
       Emit:
         part && whole         (K=true → whole=true by SC; whole evaluation safe)
         !part && whole        (K=false → dep is safe to evaluate)
         !part && !whole       (K=false, dep was false)
       Skip `part && !whole` — infeasible (K=true ⟹ whole=true via SC).

       POSITIVE guardian (e.g. "K->dep"): standard 4-label form. *)
    let is_neg_guardian =
      List.exists (fun (g, _, neg) -> g = part_idx && neg) annot.chains
    in
    if is_neg_guardian then begin
      (* NEGATED guardian (||‐chain): when K=false the dependent is safe to
         evaluate.  Use `factor0 = whole[K:=0]` as the safe stand-in for
         `inactive` (avoids dereferencing through a possibly-null pointer in
         the K=true branch).  Emit the standard GICC `inactive && ±whole`
         pattern but with `false_inactive = !part && factor0` so that labels
         keep the `&& ±whole` wrapper — matching the unannotated GICC format
         and preserving coverage of both `whole=true` and `whole=false` cases.
         Skip `part && !whole` — infeasible (K=true ⟹ whole=true via SC). *)
      let factor0 = replace ~whole ~part ~repl:(zero ()) in
      let false_inactive = binop LAnd (lnot part) factor0 in
      [
        binop LAnd part          whole;
        binop LAnd false_inactive whole;
        binop LAnd false_inactive (lnot whole);
      ]
    end
    else begin
      let factor0 = replace ~whole ~part ~repl:(zero ()) in
      let factor1 = replace ~whole ~part ~repl:(one ()) in
      let inactive = iff factor0 factor1 in
      let true_inactive = binop LAnd part inactive in
      [
        binop LAnd true_inactive  whole;
        binop LAnd true_inactive  (lnot whole);
        binop LAnd (lnot part) whole;
        binop LAnd (lnot part) (lnot whole);
      ]
    end
  end

(** Generate GICC labels for the given Boolean formula *)
let gen_labels_gicc mk_label bexpr =
  let loc = bexpr.eloc in
  let atoms = atomic_conditions bexpr in
  match parse_guard_annotation loc with
  | None ->
    atoms
    |> List.map (gen_labels_gicc_for mk_label bexpr)
    |> List.flatten
    |> Stmt_builder.block
  | Some annot ->
    let all_exprs =
      List.mapi (fun i _ ->
          gen_exprs_gicc_for_annotated bexpr annot atoms i
        ) atoms
      |> List.flatten
    in
    (* Deduplicate by string representation to remove labels that become
       identical after guard-safety transformations. *)
    let seen = Hashtbl.create 16 in
    let unique_exprs = List.filter (fun e ->
        let s = Format.asprintf "%a" Cil_printer.pp_exp e in
        if Hashtbl.mem seen s then false
        else (Hashtbl.add seen s (); true)
      ) all_exprs
    in
    unique_exprs
    |> List.map (fun e -> mk_label e [] loc)
    |> Stmt_builder.block

(** Visotor that will store all limits expressions *)
class visitExp = object(self)
  inherit Visitor.frama_c_inplace
  val mutable bexprs = []
  method get_exprs () = bexprs

  method private mk_limit cond exp =
    (* Example
       cond : a < b
       exp : (a - b) + 1
       posComp : exp <= int_delta
       negComp : -exp <= int_delta
       abs : posComp && negComp
       ret: cond && abs
       cf. COQ proof in file LIMIT_proof.v
    *)
    let delta = Options.LimitDelta.get () in
    let posComp = binop Le exp (integer delta) in
    let negComp = binop Le (neg exp) (integer delta) in
    let abs = binop LAnd posComp negComp in
    binop LAnd cond abs

  method! vexpr cond =
    match cond.enode with
    | BinOp ((Lt | Le | Gt | Ge) as op, e1, e2, _) ->
      ignore (Visitor.visitFramacExpr (self :> Visitor.frama_c_visitor) e1);
      ignore (Visitor.visitFramacExpr (self :> Visitor.frama_c_visitor) e2);
      let e = binop MinusA e1 e2 in
      let isInt = Ast_types.is_integral (Cil.typeOf e) in
      if isInt then begin
        begin match op with
          | Lt ->
            let to_zero = binop PlusA e (one()) in
            let new_exp = self#mk_limit cond to_zero in
            bexprs <- new_exp :: bexprs
          | Gt ->
            let to_zero = binop MinusA e (one()) in
            let new_exp = self#mk_limit cond to_zero in
            bexprs <- new_exp :: bexprs
          | Le | Ge ->
            let new_exp = self#mk_limit cond e in
            bexprs <- new_exp :: bexprs
          | _ -> ()
        end
      end;
      Cil.SkipChildren
    | _ -> Cil.DoChildren
end

(** Generate Limit labels for the given Boolean formula *)
let gen_labels_limit mk_label bexpr =
  let loc = bexpr.eloc in
  let ve = new visitExp in
  ignore (Visitor.visitFramacExpr (ve :> Visitor.frama_c_visitor) bexpr);
  List.map (fun exp -> mk_label exp [] loc) (ve#get_exprs())
  |> Stmt_builder.block

(**
   Frama-C in-place visitor that injects labels at each condition/boolean
   expression using some injection function
*)
class visitor gen_labels all_boolean = object(self)
  inherit Visitor.frama_c_inplace

  val mutable bexprs = []

  method! vfunc dec =
    if Annotators.shouldInstrumentFun dec.svar then
      Cil.DoChildren
    else
      Cil.SkipChildren

  method! vstmt_aux stmt =
    match stmt.skind with
    | If (e, thenb, elseb, loc) ->
      (* Use the `if`-statement's own location for annotation lookup.
         `e.eloc` can point into a macro-expansion site (e.g. a header file)
         when the condition contains macro calls, causing parse_guard_annotation
         to search the wrong file/line and miss the "// Lannotate guard:" comment.
         The If-statement `loc` always refers to the `if` keyword in the .c file. *)
      let e_for_annot = { e with eloc = loc } in
      let labels_stmt = gen_labels e_for_annot in
      (* handle visits manually to skip visit of e *)
      let thenb = Visitor.visitFramacBlock (self :> Visitor.frama_c_visitor) thenb in
      let elseb = Visitor.visitFramacBlock (self :> Visitor.frama_c_visitor) elseb in
      stmt.skind <- Block (Cil.mkBlock [labels_stmt; Stmt_builder.mk (If (e, thenb, elseb, loc))]);
      Cil.SkipChildren
    | _ ->
      if all_boolean then
        Cil.DoChildrenPost (fun stmt ->
            match bexprs with
            | [] -> stmt
            | _ ->
              let labels = List.rev_map gen_labels bexprs in
              bexprs <- [];
              stmt.skind <- Block (Cil.mkBlock (labels @ [Stmt_builder.mk stmt.skind]));
              stmt
          )
      else
        Cil.DoChildren

  method! vinst instr =
    if is_label instr then Cil.SkipChildren
    else Cil.DoChildren

  method! vexpr expr =
    if all_boolean && is_boolean expr then begin
      bexprs <- expr :: bexprs;
      Cil.SkipChildren
    end else
      Cil.DoChildren
end

(** Generic condition/boolean expression annotator *)
let apply gen_labels all_boolean file =
  Visitor.visitFramacFileSameGlobals (new visitor gen_labels all_boolean :> Visitor.frama_c_visitor) file


(** n-CC condition/boolean expression annotator *)
let apply_ncc mk_label n all_boolean file =
  Options.debug "n-Condition Coverage config: n=%d, all booleans=%B" n all_boolean;
  apply (gen_labels_ncc mk_label n) all_boolean file


(**
   Condition coverage annotator, special case of n-CC for n=1
*)
module CC = Annotators.Register (struct
    let name = "CC"
    let help = "Condition Coverage"

    let apply mk_label file =
      apply_ncc mk_label 1 (Options.AllBoolExps.get ()) file
  end)

(**
   n-wise condition coverage annotator
*)
module NCC = Annotators.Register (struct
    let name = "NCC"
    let help = "n-wise Condition Coverage"

    let apply mk_label file =
      apply_ncc mk_label (Options.N.get ()) (Options.AllBoolExps.get ()) file
  end)

(**
   Multiple condition coverage annotator, special case of n-CC for n=infinite
   (coded zero)
*)
module MCC = Annotators.Register (struct
    let name = "MCC"
    let help = "Multiple Condition Coverage"

    let apply mk_label file =
      apply_ncc mk_label 0 (Options.AllBoolExps.get ()) file
  end)

(**
   Decision Coverage annotator
*)
module DC = Annotators.Register (struct
    let name = "DC"
    let help = "Decision Coverage"

    let apply mk_label file =
      apply (gen_labels_dc mk_label) (Options.AllBoolExps.get ()) file
  end)

(**
   General Active Clause Coverage annotator
*)
module GACC = Annotators.Register (struct
    let name = "GACC"
    let help = "General Active Clause Coverage (weakened MCDC)"

    let apply mk_label file =
      apply (gen_labels_gacc mk_label) (Options.AllBoolExps.get ()) file
  end)


(**
   Correlated Active Clause Coverage annotator
*)
module CACC = Annotators.Register (struct
    let name = "CACC"
    let help = "Correlated Active Clause Coverage (masking MCDC)"
    let apply mk_label file =
      apply (gen_labels_cacc mk_label) (Options.AllBoolExps.get ()) file;
      !gen_hyperlabels_cacc ()
  end)


(**
   Restricted Active Clause Coverage annotator
*)
module RACC = Annotators.Register (struct
    let name = "RACC"
    let help = "Restricted Active Clause Coverage (strong MCDC)"
    let apply mk_label file =
      apply (gen_labels_racc mk_label) (Options.AllBoolExps.get ()) file;
      !gen_hyperlabels_racc ()
  end)



(**
   General Inactive Clause Coverage annotator
*)
module GICC = Annotators.Register (struct
    let name = "GICC"
    let help = "General Inactive Clause Coverage"
    let apply mk_label file =
      apply (gen_labels_gicc mk_label) (Options.AllBoolExps.get ()) file

  end)


(**
   Limit Coverage annotator
*)
module Limit = Annotators.Register (struct
    let name = "LIMIT"
    let help = "Limit Coverage"
    let apply mk_label file =
      apply (gen_labels_limit mk_label) (Options.AllBoolExps.get ()) file
  end)
