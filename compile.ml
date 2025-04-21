open Printf
open Pretty
open Phases
open Exprs
open Assembly
open Errors
open Graph
module StringSet = Set.Make (String)

module ArgSet = Set.Make (struct
  type t = arg

  let compare = compare
end)

type 'a name_envt = (string * 'a) list

type 'a tag_envt = (tag * 'a) list

let print_name_env env =
  List.iter (fun (str, arg) -> Printf.printf "         %s -> %s\n" str (arg_to_asm arg)) env
;;

let print_env env =
  Printf.printf "Env is\n";
  List.iter (fun (tag, name_envt) -> Printf.printf "  %d -> \n" tag; print_name_env name_envt) env
;;

let size_index = 1

let meta_data_index = 0

let heap_bottom = RegOffset (0, RSP)

let const_true = HexConst 0xFFFFFFFFFFFFFFFFL

let const_false = HexConst 0x7FFFFFFFFFFFFFFFL

let bool_mask = HexConst 0x8000000000000000L

let bool_tag = 0x000000000000000FL

let bool_tag_mask = 0x000000000000000FL

let num_tag = 0x0000000000000000L

let num_tag_mask = 0x0000000000000001L

let heap_tag = 0x0000000000000005L

let closure_tag_mask = 0x0000000000000007L

let char_tag = 0x0000000000000007L

let char_tag_mask = 0x000000000000000FL

let nil_tag = 0x0000000000000001L

let nil_tag_mask = 0x000000000000000FL

let heap_tag_mask = 0x0000000000000007L

let tuple_md = 0x0000000000000002L

let string_md = 0x0000000000000004L

let dict_md = 0x0000000000000006L

let dict_md_mask = 0x0000000000000007L

let closure_md = 0x000000000000000CL

let err_COMP_NOT_NUM = 1L

let err_ARITH_NOT_NUM = 2L

let err_LOGIC_NOT_BOOL = 3L

let err_IF_NOT_BOOL = 4L

let err_OVERFLOW = 5L

let err_GET_NOT_TUPLE = 6L

let err_GET_LOW_INDEX = 7L

let err_GET_HIGH_INDEX = 8L

let err_NIL_DEREF = 9L

let err_OUT_OF_MEMORY = 10L

let err_SET_NOT_TUPLE = 11L

let err_SET_LOW_INDEX = 12L

let err_SET_HIGH_INDEX = 13L

let err_CALL_NOT_CLOSURE = 14L

let err_CALL_ARITY = 15L

let err_INDEX_NOT_NUM = 16L

let err_UNPACK_TUPLE = 17L

let err_STR_NOT_CHAR = 18L

let err_KEY_NOT_STR = 19L

let err_KEY_MISSING = 20L

let err_STR_TO_INT = 21L

let err_FIND_NOT_DICT = 22L

let err_NOT_HEAP_ITEM = 23L

let err_SUB_FORMAT_STR = 24L

let err_DICT_GET_NOT_STR = 25L

let err_CONCAT_NOT_STR = 26L

let err_TO_INT = 26L

let dummy_span = (Lexing.dummy_pos, Lexing.dummy_pos)

let first_six_args_registers = [RDI; RSI; RDX; RCX; R8; R9]

let caller_saved_regs : arg list = [Reg RDI; Reg RSI; Reg RDX; Reg RCX; Reg R8; Reg R9; Reg R10]

let callee_saved_regs : arg list = [Reg R12; Reg R14; Reg RBX]

let heap_reg = R15

let scratch_reg = R11

let nil_address = 0x0000000000000000L

let err_arith_not_num = "?err_arith_not_num"

let err_cmp_not_num = "?err_cmp_not_num"

let err_logic_not_bool = "?logic_exp_boolean"

let err_overflow = "?overflow_occurance"

let err_if_not_bool = "?err_if_not_bool"

let err_index_not_num = "?err_index_not_num"

let err_get_low_index = "?err_get_low_index"

let err_get_high_index = "?err_get_high_index"

let err_set_low_index = "?err_set_low_index"

let err_set_high_index = "?err_set_high_index"

let err_nil_deref = "?err_nil_deref"

let err_out_of_memory = "?err_out_of_memory"

let err_call_not_closure = "?err_call_not_closure"

let err_call_arity = "?err_call_arity"

let err_unpack_tuple = "?err_unpack_tuple"

let err_get_not_tuple = "?err_get_not_tuple"

let err_set_not_tuple = "?err_set_not_tuple"

let err_str_not_char = "?err_str_not_char"

let err_key_not_str = "?err_str_not_key"

let err_key_missing = "?err_key_missing"

let err_str_to_int = "?err_str_to_int"

let err_find_not_dict = "?err_find_not_dict"

let err_not_heap_item = "?err_not_heap_item"

let err_sub_format_str = "?err_sub_format_str"

let err_dict_get_not_str = "?err_dict_get_not_str"

let err_concat_not_str = "?err_concat_not_str"

let heap_end_label = "?HEAP_END"

(* you can add any functions or data defined by the runtime here for future use *)
let initial_val_env =
  [("true", (dummy_span, None)); ("false", (dummy_span, None)); ("nil", (dummy_span, None))]
;;

let prim_bindings =
  [ ("print", (dummy_span, Some 1));
    ("printStack", (dummy_span, Some 0));
    ("istuple", (dummy_span, Some 1));
    ("isbool", (dummy_span, Some 1));
    ("isnum", (dummy_span, Some 1));
    ("add1", (dummy_span, Some 1));
    ("sub1", (dummy_span, Some 1)) ]
;;

let native_fun_bindings =
  [ ("input", (dummy_span, Some 0));
    ("equal", (dummy_span, Some 2));
    ("toString", (dummy_span, Some 1));
    ("toInt", (dummy_span, Some 1)); ]
;;

let initial_fun_env = prim_bindings @ native_fun_bindings

(* You may find some of these helpers useful *)

let rec find (ls : ('a * 'b) list) (x : 'a) =
  match ls with
  | [] -> raise (InternalCompilerError "Name not found")
  | (y, v) :: rest ->
      if y = x then
        v
      else
        find rest x
;;

let count_vars e =
  let rec helpA e =
    match e with
    | ASeq (e1, e2, _) -> max (helpC e1) (helpA e2)
    | ALet (_, bind, body, _) -> 1 + max (helpC bind) (helpA body)
    | ALetRec (binds, body, _) ->
        List.length binds
        + List.fold_left max (helpA body) (List.map (fun (_, rhs) -> helpC rhs) binds)
    | ACExpr e -> helpC e
  and helpC e =
    match e with
    | CIf (_, t, f, _) -> max (helpA t) (helpA f)
    | _ -> 0
  in
  helpA e
;;

let rec replicate x i =
  if i = 0 then
    []
  else
    x :: replicate x (i - 1)
;;

let rec find_decl (ds : 'a decl list) (name : string) : 'a decl option =
  match ds with
  | [] -> None
  | (DFun (fname, _, _, _) as d) :: ds_rest ->
      if name = fname then
        Some d
      else
        find_decl ds_rest name
;;

let rec find_one (l : 'a list) (elt : 'a) : bool =
  match l with
  | [] -> false
  | x :: xs -> elt = x || find_one xs elt
;;

let rec find_dup (l : 'a list) : 'a option =
  match l with
  | [] | [_] -> None
  | x :: xs ->
      if find_one xs x then
        Some x
      else
        find_dup xs
;;

let rec find_opt (env : 'a name_envt) (elt : string) : 'a option =
  match env with
  | [] -> None
  | (x, v) :: rst ->
      if x = elt then
        Some v
      else
        find_opt rst elt
;;

(* Prepends a list-like env onto an name_envt *)
let merge_envs list_env1 list_env2 = list_env1 @ list_env2

(* Combines two name_envts into one, preferring the first one *)
let prepend env1 env2 =
  let rec help env1 env2 =
    match env1 with
    | [] -> env2
    | ((k, _) as fst) :: rst ->
        let rst_prepend = help rst env2 in
        if List.mem_assoc k env2 then
          rst_prepend
        else
          fst :: rst_prepend
  in
  help env1 env2
;;

let env_keys e = List.map fst e

(* Scope_info stores the location where something was defined,
   and if it was a function declaration, then its type arity and argument arity *)
type scope_info = sourcespan * int option

(* Ensures that the program is well formed. No longer assumes that the input is desugared.

Returns the source program if successful, otherwise:
 - throws DuplicateId if two let or let rec assignments in the same let structure use the same id
 - throws ShadowId if two let assignments or two let rec assignments use the same id
 - throws UnboundLambda if a function application refers to an undeclared function
 - throws UnboundId if an identifier is not in the environment
 - throws Overflow if a number can't fit into an int64 

Calling a function using the wrong arity is a Runtime Error.

Shadowing behavior examples:
let foo = 1, foo = 2 in foo                                       -> DuplicateId Error
let foo = 1 in foo = 2 in foo                                     -> ShadowId Error
let rec foo = (lambda ...) in let rec foo = (lambda ...) in 1     -> ShadowId Error
let rec foo = (lambda (x): x) in let foo = 1 in foo               -> ShadowId Error
let foo = 1 in let rec foo = (lambda (x): x) in foo               -> ShadowId Error
*)
let is_well_formed (p : sourcespan program) : sourcespan program fallible =
  let rec wf_E e (env : scope_info name_envt) =
    debug_printf "In wf_E: %s\n" (ExtString.String.join ", " (env_keys env));
    match e with
    | ESeq (e1, e2, _) -> wf_E e1 env @ wf_E e2 env
    | ETuple (es, _) -> List.concat (List.map (fun e -> wf_E e env) es)
    | EString (chars, _) -> List.concat (List.map (fun ch -> wf_E ch env) chars)
    | EDict (items, _) ->
        List.concat (List.map (fun (key, value) -> wf_E key env @ wf_E value env) items)
    | EChar _ -> []
    | EGetItem (e, idx, _) -> wf_E e env @ wf_E idx env
    | ESetItem (e, idx, newval, _) -> wf_E e env @ wf_E idx env @ wf_E newval env
    | ENil _ -> []
    | EBool _ -> []
    | ENumber (n, loc) ->
        if n > Int64.div Int64.max_int 2L || n < Int64.div Int64.min_int 2L then
          [Overflow (n, loc)]
        else
          []
    | EId (x, loc) ->
        if find_one (List.map fst env) x then
          []
        else
          [UnboundId (x, loc)]
    | EPrim1 (_, e, _) -> wf_E e env
    | EPrim2 (_, l, r, _) -> wf_E l env @ wf_E r env
    | EIf (c, t, f, _) -> wf_E c env @ wf_E t env @ wf_E f env
    | ELet (bindings, body, _) ->
        let rec find_locs x (binds : 'a bind list) : 'a list =
          match binds with
          | [] -> []
          | BBlank _ :: rest -> find_locs x rest
          | BName (y, _, loc) :: rest ->
              if x = y then
                loc :: find_locs x rest
              else
                find_locs x rest
          | BTuple (binds, _) :: rest -> find_locs x binds @ find_locs x rest
        in
        let rec find_dupes (binds : 'a bind list) : exn list =
          match binds with
          | [] -> []
          | BBlank _ :: rest -> find_dupes rest
          | BName (x, _, def) :: rest ->
              List.map (fun use -> DuplicateId (x, use, def)) (find_locs x rest) @ find_dupes rest
          | BTuple (binds, _) :: rest -> find_dupes (binds @ rest)
        in
        let dupeId_errors = find_dupes (List.map (fun (b, _, _) -> b) bindings) in
        (* need to examine list of duplicate ids as strings so that we don't raise a ShadowId 
        error when there is already a DuplicateId error *)
        let dupeIds =
          List.map
            (fun dup_error ->
              match dup_error with
              | DuplicateId (id, _, _) -> id
              | _ -> raise (InternalCompilerError "Impossible") )
            dupeId_errors
        in
        let rec process_binds (rem_binds : 'a bind list) (env : scope_info name_envt) =
          match rem_binds with
          | [] -> (env, [])
          | BBlank _ :: rest -> process_binds rest env
          | BTuple (binds, _) :: rest -> process_binds (binds @ rest) env
          | BName (x, allow_shadow, xloc) :: rest ->
              let shadow =
                if allow_shadow || List.mem x dupeIds then
                  []
                else
                  match find_opt env x with
                  | None -> []
                  | Some (existing, _) -> [ShadowId (x, xloc, existing)]
              in
              let new_env = (x, (xloc, None)) :: env in
              let newer_env, errs = process_binds rest new_env in
              (newer_env, shadow @ errs)
        in
        let rec process_bindings bindings (env : scope_info name_envt) =
          match bindings with
          | [] -> (env, [])
          | (b, e, _) :: rest ->
              let errs_e = wf_E e env in
              let env', errs = process_binds [b] env in
              let env'', errs' = process_bindings rest env' in
              (env'', errs @ errs_e @ errs')
        in
        let env2, errs = process_bindings bindings env in
        dupeId_errors @ errs @ wf_E body env2
    | EApp (func, args, _ct, loc) ->
        let rec_errors = List.concat (List.map (fun e -> wf_E e env) (func :: args)) in
        ( match func with
        | EId (funname, _) -> (
          match find_opt env funname with
          | Some (_, Some arg_arity) ->
              let actual = List.length args in
              if actual != arg_arity then
                [Arity (arg_arity, actual, loc)]
              else
                []
          | _ -> [] )
        | _ -> [] )
        @ rec_errors
    | ELetRec (binds, body, _) ->
        let nonfuns =
          List.find_all
            (fun b ->
              match b with
              | BName _, ELambda _, _ -> false
              | _ -> true )
            binds
        in
        let nonfun_errs = List.map (fun (b, _, where) -> LetRecNonFunction (b, where)) nonfuns in
        let rec find_locs x (binds : 'a bind list) : 'a list =
          match binds with
          | [] -> []
          | BBlank _ :: rest -> find_locs x rest
          | BName (y, _, loc) :: rest ->
              if x = y then
                loc :: find_locs x rest
              else
                find_locs x rest
          | BTuple (binds, _) :: rest -> find_locs x binds @ find_locs x rest
        in
        let rec find_dupes (binds : 'a bind list) : exn list =
          match binds with
          | [] -> []
          | BBlank _ :: rest -> find_dupes rest
          | BName (x, _, def) :: rest ->
              List.map (fun use -> DuplicateId (x, use, def)) (find_locs x rest)
          | BTuple (binds, _) :: rest -> find_dupes (binds @ rest)
        in
        let dupeIds = find_dupes (List.map (fun (b, _, _) -> b) binds) in
        let rec process_binds (rem_binds : sourcespan bind list) (env : scope_info name_envt) =
          match rem_binds with
          | [] -> (env, [])
          | BBlank _ :: rest -> process_binds rest env
          | BTuple (binds, _) :: rest -> process_binds (binds @ rest) env
          | BName (x, allow_shadow, xloc) :: rest ->
              let shadow =
                if allow_shadow then
                  []
                else
                  match find_opt env x with
                  | None -> []
                  | Some (existing, _) ->
                      if xloc = existing then
                        []
                      else
                        [ShadowId (x, xloc, existing)]
              in
              let new_env = (x, (xloc, None)) :: env in
              let newer_env, errs = process_binds rest new_env in
              (newer_env, shadow @ errs)
        in
        let env, bind_errs = process_binds (List.map (fun (b, _, _) -> b) binds) env in
        let rec process_bindings bindings env =
          match bindings with
          | [] -> (env, [])
          | (b, e, _) :: rest ->
              let env, errs = process_binds [b] env in
              let errs_e = wf_E e env in
              let env', errs' = process_bindings rest env in
              (env', errs @ errs_e @ errs')
        in
        let new_env, binding_errs = process_bindings binds env in
        let rhs_problems = List.map (fun (_, rhs, _) -> wf_E rhs new_env) binds in
        let body_problems = wf_E body new_env in
        nonfun_errs @ dupeIds @ bind_errs @ binding_errs @ List.flatten rhs_problems @ body_problems
    | ELambda (binds, body, _) ->
        let rec dupe x args =
          match args with
          | [] -> None
          | BName (y, _, loc) :: _ when x = y -> Some loc
          | BTuple (binds, _) :: rest -> dupe x (binds @ rest)
          | _ :: rest -> dupe x rest
        in
        let rec process_args rem_args =
          match rem_args with
          | [] -> []
          | BBlank _ :: rest -> process_args rest
          | BName (x, _, loc) :: rest ->
              ( match dupe x rest with
              | None -> []
              | Some where -> [DuplicateId (x, where, loc)] )
              @ process_args rest
          | BTuple (binds, _) :: rest -> process_args (binds @ rest)
        in
        let rec flatten_bind (bind : sourcespan bind) : (string * scope_info) list =
          match bind with
          | BBlank _ -> []
          | BName (x, _, xloc) -> [(x, (xloc, None))]
          | BTuple (args, _) -> List.concat (List.map flatten_bind args)
        in
        process_args binds @ wf_E body (merge_envs (List.concat (List.map flatten_bind binds)) env)
  and wf_D d (env : scope_info name_envt) =
    match d with
    | DFun (_, args, body, _) ->
        let rec dupe x args =
          match args with
          | [] -> None
          | BName (y, _, loc) :: _ when x = y -> Some loc
          | BTuple (binds, _) :: rest -> dupe x (binds @ rest)
          | _ :: rest -> dupe x rest
        in
        let rec process_args rem_args =
          match rem_args with
          | [] -> []
          | BBlank _ :: rest -> process_args rest
          | BName (x, _, loc) :: rest ->
              ( match dupe x rest with
              | None -> []
              | Some where -> [DuplicateId (x, where, loc)] )
              @ process_args rest
          | BTuple (binds, _) :: rest -> process_args (binds @ rest)
        in
        let rec arg_env args (env : scope_info name_envt) =
          match args with
          | [] -> env
          | BBlank _ :: rest -> arg_env rest env
          | BName (name, _, loc) :: rest -> (name, (loc, None)) :: arg_env rest env
          | BTuple (binds, _) :: rest -> arg_env (binds @ rest) env
        in
        process_args args @ wf_E body (arg_env args env)
  and wf_G (g : sourcespan decl list) (env : scope_info name_envt) =
    let add_funbind (env : scope_info name_envt) d =
      match d with
      | DFun (name, args, _, loc) -> (name, (loc, Some (List.length args))) :: env
    in
    let env = List.fold_left add_funbind env g in
    let errs = List.concat (List.map (fun d -> wf_D d env) g) in
    (errs, env)
  in
  match p with
  | Program (decls, body, _) -> (
      let initial_env =
        List.fold_left
          (fun env (name, (_, arg_count)) -> (name, (dummy_span, arg_count)) :: env)
          initial_fun_env initial_val_env
      in
      let rec find name (decls : 'a decl list) =
        match decls with
        | [] -> None
        | DFun (n, _, _, loc) :: _ when n = name -> Some loc
        | _ :: rest -> find name rest
      in
      let rec dupe_funbinds (decls : sourcespan decl list) =
        match decls with
        | [] -> []
        | DFun (name, _, _, loc) :: rest ->
            ( match find name rest with
            | None -> []
            | Some where -> [DuplicateFun (name, where, loc)] )
            @ dupe_funbinds rest
      in
      let all_decls = List.flatten decls in
      let help_G ((env : scope_info name_envt), (exns : exn list)) g =
        let g_exns, funbinds = wf_G g env in
        (List.fold_left (fun xs x -> x :: xs) env funbinds, exns @ g_exns)
      in
      let env, exns = List.fold_left help_G (initial_env, dupe_funbinds all_decls) decls in
      debug_printf "In wf_P: %s\n" (ExtString.String.join ", " (env_keys env));
      let exns = exns @ wf_E body env in
      match exns with
      | [] -> Ok p
      | _ -> Error exns )
;;

(* ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
   ;;;;;; DESUGARING ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
   ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; *)

(* Desugars a program in the following way: 
  1. And and Or are converted to If-then expressions
  2. BTuple bindings are converted to BName bindings 
  3. ESeq are converted to ELets with BBlanks 
  4. Decls are converted into lambdas bounded within an ELetRec *)

(* QUESTION: is there some kind of desugaring we should be aware of? *)
let desugar (p : sourcespan program) : sourcespan program =
  let gensym =
    let next = ref 0 in
    fun name ->
      next := !next + 1;
      sprintf "%s_%d" name !next
  in
  let rec helpP (p : sourcespan program) =
    match p with
    | Program (decls, body, tag) ->
        (* This particular desugaring will convert declgroups into ELetRecs *)
        let merge_sourcespans ((s1, _) : sourcespan) ((_, s2) : sourcespan) : sourcespan =
          (s1, s2)
        in
        let wrap_G g body =
          match g with
          | [] -> body
          | f :: r ->
              let span = List.fold_left merge_sourcespans (get_tag_D f) (List.map get_tag_D r) in
              ELetRec (helpG g, body, span)
        in
        Program ([], List.fold_right wrap_G decls (helpE body), tag)
  and helpG g = List.map helpD g
  and helpD d =
    match d with
    | DFun (name, args, body, tag) ->
        let helpArg a =
          match a with
          | BTuple (_, tag) ->
              let name = gensym "argtup" in
              let newbind = BName (name, false, tag) in
              (newbind, [(a, EId (name, tag), tag)])
          (* we desugar bblanks into bnames so that we don't lose the register allocation
          info of assignments within this assignment *)
          | BBlank _ -> (BName (gensym "bblank", false, tag), [])
          | _ -> (a, [])
        in
        let newargs, argbinds = List.split (List.map helpArg args) in
        let newbody = ELet (List.flatten argbinds, body, tag) in
        (BName (name, false, tag), ELambda (newargs, helpE newbody, tag), tag)
  and helpBE bind =
    let b, e, btag = bind in
    let e = helpE e in
    match b with
    | BTuple (binds, ttag) -> (
      match e with
      | EId _ -> expandTuple binds ttag e
      | _ ->
          let newname = gensym "tup" in
          (BName (newname, false, ttag), e, btag) :: expandTuple binds ttag (EId (newname, ttag)) )
    | _ -> [(b, e, btag)]
  and expandTuple binds tag source : sourcespan binding list =
    let tupleBind i b =
      match b with
      | BBlank _ -> []
      | BName (_, _, btag) ->
          [(b, EGetItem (source, ENumber (Int64.of_int i, dummy_span), tag), btag)]
      | BTuple (binds, tag) ->
          let newname = gensym "tup" in
          let newexpr = EId (newname, tag) in
          ( BName (newname, false, tag),
            EGetItem (source, ENumber (Int64.of_int i, dummy_span), tag),
            tag )
          :: expandTuple binds tag newexpr
    in
    let size_check =
      EPrim2 (CheckSize, source, ENumber (Int64.of_int (List.length binds), dummy_span), dummy_span)
    in
    let size_check_bind = (BBlank dummy_span, size_check, dummy_span) in
    size_check_bind :: List.flatten (List.mapi tupleBind binds)
  and helpE e =
    match e with
    | ESeq (e1, e2, tag) -> ELet ([(BBlank tag, helpE e1, tag)], helpE e2, tag)
    | ETuple (exprs, tag) -> ETuple (List.map helpE exprs, tag)
    | EString (chars, tag) -> EString (List.map helpE chars, tag)
    | EDict (items, tag) ->
        EDict (List.map (fun (key, value) -> (helpE key, helpE value)) items, tag)
    | EGetItem (e, idx, tag) -> EGetItem (helpE e, helpE idx, tag)
    | ESetItem (e, idx, newval, tag) -> ESetItem (helpE e, helpE idx, helpE newval, tag)
    | EId (x, tag) -> EId (x, tag)
    | ENumber (n, tag) -> ENumber (n, tag)
    | EBool (b, tag) -> EBool (b, tag)
    | ENil (t, tag) -> ENil (t, tag)
    | EChar (c, tag) -> EChar (c, tag)
    | EPrim1 (op, e, tag) -> EPrim1 (op, helpE e, tag)
    | EPrim2 (op, e1, e2, tag) -> (
        let desugared_e1 = helpE e1 in
        let desugared_e2 = helpE e2 in
        match op with
        | And ->
            EIf
              ( EPrim1 (Not, EPrim1 (Not, desugared_e1, tag), tag),
                EPrim1 (Not, EPrim1 (Not, desugared_e2, tag), tag),
                EBool (false, tag),
                tag )
        | Or ->
            EIf
              ( EPrim1 (Not, EPrim1 (Not, desugared_e1, tag), tag),
                EBool (true, tag),
                EPrim1 (Not, EPrim1 (Not, desugared_e2, tag), tag),
                tag )
        | _ -> EPrim2 (op, desugared_e1, desugared_e2, tag) )
    | ELet (binds, body, tag) ->
        let newbinds = List.map helpBE binds in
        List.fold_right (fun binds body -> ELet (binds, body, tag)) newbinds (helpE body)
    | ELetRec (bindexps, body, tag) ->
        (* ASSUMES well-formed letrec, so only BName bindings *)
        let newbinds = List.map (fun (bind, e, tag) -> (bind, helpE e, tag)) bindexps in
        ELetRec (newbinds, helpE body, tag)
    | EIf (cond, thn, els, tag) -> EIf (helpE cond, helpE thn, helpE els, tag)
    | EApp (name, args, call_type, tag) -> EApp (helpE name, List.map helpE args, call_type, tag)
    | ELambda (binds, body, tag) ->
        let expandBind bind =
          match bind with
          | BTuple (_, btag) ->
              let newparam = gensym "tuparg" in
              (BName (newparam, false, btag), helpBE (bind, EId (newparam, btag), btag))
          (* we desugar bblanks into bnames so that we don't lose the register allocation
          info of assignments within this assignment *)
          | BBlank btag -> (BName (gensym "bblank", false, btag), [])
          | _ -> (bind, [])
        in
        let params, newbinds = List.split (List.map expandBind binds) in
        let newbody =
          List.fold_right (fun binds body -> ELet (binds, body, tag)) newbinds (helpE body)
        in
        ELambda (params, newbody, tag)
  in
  helpP p
;;

(* ASSUMES desugaring is complete *)
let rename_and_tag (p : tag program) : tag program =
  let rec rename env p =
    match p with
    | Program (decls, body, tag) ->
        Program (List.map (fun group -> List.map (helpD env) group) decls, helpE env body, tag)
  and helpD env decl =
    match decl with
    | DFun (name, args, body, tag) ->
        let newArgs, env' = helpBS env args in
        DFun (name, newArgs, helpE env' body, tag)
  and helpB env b =
    match b with
    | BBlank _ -> (b, env)
    | BName (name, allow_shadow, tag) ->
        let name' = sprintf "%s_%d" name tag in
        (BName (name', allow_shadow, tag), (name, name') :: env)
    | BTuple (binds, tag) ->
        let binds', env' = helpBS env binds in
        (BTuple (binds', tag), env')
  and helpBS env (bs : tag bind list) =
    match bs with
    | [] -> ([], env)
    | b :: bs ->
        let b', env' = helpB env b in
        let bs', env'' = helpBS env' bs in
        (b' :: bs', env'')
  and helpBG env (bindings : tag binding list) =
    match bindings with
    | [] -> ([], env)
    | (b, e, a) :: bindings ->
        let b', env' = helpB env b in
        let e' = helpE env e in
        let bindings', env'' = helpBG env' bindings in
        ((b', e', a) :: bindings', env'')
  and helpE env e =
    match e with
    | ESeq (e1, e2, tag) -> ESeq (helpE env e1, helpE env e2, tag)
    | ETuple (es, tag) -> ETuple (List.map (helpE env) es, tag)
    | EGetItem (e, idx, tag) -> EGetItem (helpE env e, helpE env idx, tag)
    | ESetItem (e, idx, newval, tag) -> ESetItem (helpE env e, helpE env idx, helpE env newval, tag)
    | EString (chars, tag) -> EString (List.map (helpE env) chars, tag)
    | EDict (items, tag) ->
        EDict (List.map (fun (key, value) -> (helpE env key, helpE env value)) items, tag)
    | EPrim1 (op, arg, tag) -> EPrim1 (op, helpE env arg, tag)
    | EPrim2 (op, left, right, tag) -> EPrim2 (op, helpE env left, helpE env right, tag)
    | EIf (c, t, f, tag) -> EIf (helpE env c, helpE env t, helpE env f, tag)
    | ENumber _ -> e
    | EBool _ -> e
    | ENil _ -> e
    | EChar _ -> e
    | EId (name, tag) -> ( try EId (find env name, tag) with InternalCompilerError _ -> e )
    | EApp (func, args, call_type, tag) ->
        let func = helpE env func in
        EApp (func, List.map (helpE env) args, call_type, tag)
    | ELet (binds, body, tag) ->
        let binds', env' = helpBG env binds in
        let body' = helpE env' body in
        ELet (binds', body', tag)
    | ELetRec (bindings, body, tag) ->
        let revbinds, env =
          List.fold_left
            (fun (revbinds, env) (b, e, t) ->
              let b, env = helpB env b in
              ((b, e, t) :: revbinds, env) )
            ([], env) bindings
        in
        let bindings' =
          List.fold_left (fun bindings (b, e, tag) -> (b, helpE env e, tag) :: bindings) [] revbinds
        in
        let body' = helpE env body in
        ELetRec (bindings', body', tag)
    | ELambda (binds, body, tag) ->
        let binds', env' = helpBS env binds in
        let body' = helpE env' body in
        ELambda (binds', body', tag)
  in
  rename [] p
;;

(* ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
   ;;;;;;; ANFING ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
   ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; *)

(* This data type lets us keep track of how a binding was introduced.
We'll use it to discard unnecessary Seq bindings, and to distinguish
letrec from let. Essentially, it accumulates just enough information
in our binding list to tell us how to reconstruct an appropriate aexpr. *)
type 'a anf_bind =
  | BSeq of 'a cexpr
  | BLet of string * 'a cexpr
  | BLetRec of (string * 'a cexpr) list

(* Converts the given program into A-Normal Form, which means any function-call or operator 
expression contains arguments that are immediate: that is, are numbers or identifiers, 
and therefore don’t perform any computation of their own *)
let anf (p : tag program) : unit aprogram =
  let rec helpP (p : tag program) : unit aprogram =
    match p with
    | Program ([], body, _) -> AProgram (helpA body, ())
    | Program _ -> raise (InternalCompilerError "decls should have been desugared away")
  and helpC (e : tag expr) : unit cexpr * unit anf_bind list =
    match e with
    | EPrim1 (op, arg, _) ->
        let arg_imm, arg_setup = helpI arg in
        (CPrim1 (op, arg_imm, ()), arg_setup)
    | EPrim2 (op, left, right, _) ->
        let left_imm, left_setup = helpI left in
        let right_imm, right_setup = helpI right in
        (CPrim2 (op, left_imm, right_imm, ()), left_setup @ right_setup)
    | EIf (cond, _then, _else, _) ->
        let cond_imm, cond_setup = helpI cond in
        (CIf (cond_imm, helpA _then, helpA _else, ()), cond_setup)
    | ELet ([], body, _) -> helpC body
    | ELet ((BBlank _, exp, b_tag) :: rest, body, pos) ->
        let exp_ans, exp_setup = helpC exp in
        let body_ans, body_setup = helpC (ELet (rest, body, pos)) in
        let bind_value = sprintf "blank_%d" b_tag in
        (body_ans, exp_setup @ [BLet (bind_value, exp_ans)] @ body_setup)
    | ELet ((BName (bind, _, _), exp, _) :: rest, body, pos) ->
        let exp_ans, exp_setup = helpC exp in
        let body_ans, body_setup = helpC (ELet (rest, body, pos)) in
        (body_ans, exp_setup @ [BLet (bind, exp_ans)] @ body_setup)
    | ELetRec (binds, body, _) ->
        let processBind (bind, rhs, _) =
          match bind with
          | BName (name, _, _) -> (name, helpC rhs)
          | _ ->
              raise
                (InternalCompilerError
                   (sprintf "Encountered a non-simple binding in ANFing a let-rec: %s"
                      (string_of_bind bind) ) )
        in
        let names, new_binds_setup = List.split (List.map processBind binds) in
        let new_binds, _ = List.split new_binds_setup in
        let body_ans, body_setup = helpC body in
        (body_ans, BLetRec (List.combine names new_binds) :: body_setup)
    | ELambda (args, body, _) ->
        let processBind bind =
          match bind with
          | BName (name, _, _) -> name
          | _ ->
              raise
                (InternalCompilerError
                   (sprintf "Encountered a non-simple binding in ANFing a lambda: %s"
                      (string_of_bind bind) ) )
        in
        (CLambda (List.map processBind args, helpA body, ()), [])
    | ELet ((BTuple _, _, _) :: _, _, _) ->
        raise (InternalCompilerError "Tuple bindings should have been desugared away")
    | EApp (func, args, call_type, _) ->
        let func_ans, func_setup = helpI func in
        let new_args, new_setup = List.split (List.map helpI args) in
        (CApp (func_ans, new_args, call_type, ()), func_setup @ List.concat new_setup)
    | ESeq (e1, e2, _) ->
        let e1_ans, e1_setup = helpC e1 in
        let e2_ans, e2_setup = helpC e2 in
        (e2_ans, e1_setup @ [BSeq e1_ans] @ e2_setup)
    | ETuple (args, _) ->
        let new_args, new_setup = List.split (List.map helpI args) in
        (CTuple (new_args, ()), List.concat new_setup)
    | EGetItem (tup, idx, _) ->
        let tup_imm, tup_setup = helpI tup in
        let idx_imm, idx_setup = helpI idx in
        (CGetItem (tup_imm, idx_imm, ()), tup_setup @ idx_setup)
    | ESetItem (tup, idx, newval, _) ->
        let tup_imm, tup_setup = helpI tup in
        let idx_imm, idx_setup = helpI idx in
        let new_imm, new_setup = helpI newval in
        (CSetItem (tup_imm, idx_imm, new_imm, ()), tup_setup @ idx_setup @ new_setup)
    | EString (chars, _) ->
        let new_chars, chars_setup = List.split (List.map helpI chars) in
        (CString (new_chars, ()), List.concat chars_setup)
    | EDict (items, _) ->
        let new_items, items_setup =
          List.fold_right
            (fun (key, value) (old_items, old_setup) ->
              let new_key, key_setup = helpI key in
              let new_value, value_setup = helpI value in
              let new_item = (new_key, new_value) in
              let new_items = new_item :: old_items in
              (new_items, key_setup @ value_setup @ old_setup) )
            items ([], [])
        in
        (CDict (new_items, ()), items_setup)
    | _ ->
        let imm, setup = helpI e in
        (CImmExpr imm, setup)
  and helpI (e : tag expr) : unit immexpr * unit anf_bind list =
    match e with
    | ENumber (n, _) -> (ImmNum (n, ()), [])
    | EBool (b, _) -> (ImmBool (b, ()), [])
    | EId (name, _) -> (ImmId (name, ()), [])
    | ENil _ -> (ImmNil (), [])
    | EChar (c, _) -> (ImmChar (c, ()), [])
    | ESeq (e1, e2, _) ->
        let _e1_imm, e1_setup = helpI e1 in
        let e2_imm, e2_setup = helpI e2 in
        (e2_imm, e1_setup @ e2_setup)
    | ETuple (args, tag) ->
        let tmp = sprintf "tup_%d" tag in
        let new_args, new_setup = List.split (List.map helpI args) in
        (ImmId (tmp, ()), List.concat new_setup @ [BLet (tmp, CTuple (new_args, ()))])
    | EString (chars, tag) ->
        let tmp = sprintf "str_%d" tag in
        let new_chars, char_setup = List.split (List.map helpI chars) in
        (ImmId (tmp, ()), List.concat char_setup @ [BLet (tmp, CString (new_chars, ()))])
    | EDict (items, tag) ->
        let tmp = sprintf "dict_%d" tag in
        let new_items, items_setup =
          List.fold_right
            (fun (key, value) (old_items, old_setup) ->
              let new_key, key_setup = helpI key in
              let new_value, value_setup = helpI value in
              let new_item = (new_key, new_value) in
              let new_items = new_item :: old_items in
              (new_items, key_setup @ value_setup @ old_setup) )
            items ([], [])
        in
        (ImmId (tmp, ()), items_setup @ [BLet (tmp, CDict (new_items, ()))])
    | EGetItem (tup, idx, tag) ->
        let tmp = sprintf "get_%d" tag in
        let tup_imm, tup_setup = helpI tup in
        let idx_imm, idx_setup = helpI idx in
        (ImmId (tmp, ()), tup_setup @ idx_setup @ [BLet (tmp, CGetItem (tup_imm, idx_imm, ()))])
    | ESetItem (tup, idx, newval, tag) ->
        let tmp = sprintf "set_%d" tag in
        let tup_imm, tup_setup = helpI tup in
        let idx_imm, idx_setup = helpI idx in
        let new_imm, new_setup = helpI newval in
        ( ImmId (tmp, ()),
          tup_setup @ idx_setup @ new_setup @ [BLet (tmp, CSetItem (tup_imm, idx_imm, new_imm, ()))]
        )
    | EPrim1 (op, arg, tag) ->
        let tmp = sprintf "unary_%d" tag in
        let arg_imm, arg_setup = helpI arg in
        (ImmId (tmp, ()), arg_setup @ [BLet (tmp, CPrim1 (op, arg_imm, ()))])
    | EPrim2 (op, left, right, tag) ->
        let tmp = sprintf "binop_%d" tag in
        let left_imm, left_setup = helpI left in
        let right_imm, right_setup = helpI right in
        ( ImmId (tmp, ()),
          left_setup @ right_setup @ [BLet (tmp, CPrim2 (op, left_imm, right_imm, ()))] )
    | EIf (cond, _then, _else, tag) ->
        let tmp = sprintf "if_%d" tag in
        let cond_imm, cond_setup = helpI cond in
        (ImmId (tmp, ()), cond_setup @ [BLet (tmp, CIf (cond_imm, helpA _then, helpA _else, ()))])
    | EApp (func, args, call_type, tag) ->
        let tmp = sprintf "app_%d" tag in
        let new_func, func_setup = helpI func in
        let new_args, new_setup = List.split (List.map helpI args) in
        ( ImmId (tmp, ()),
          func_setup @ List.concat new_setup @ [BLet (tmp, CApp (new_func, new_args, call_type, ()))]
        )
    | ELet ([], body, _) -> helpI body
    | ELet ((BBlank _, exp, b_tag) :: rest, body, pos) ->
        let exp_ans, exp_setup = helpC exp in
        let body_ans, body_setup = helpI (ELet (rest, body, pos)) in
        let bind_value = sprintf "blank_%d" b_tag in
        (body_ans, exp_setup @ [BLet (bind_value, exp_ans)] @ body_setup)
    | ELetRec (binds, body, tag) ->
        let tmp = sprintf "lam_%d" tag in
        let processBind (bind, rhs, _) =
          match bind with
          | BName (name, _, _) -> (name, helpC rhs)
          | _ ->
              raise
                (InternalCompilerError
                   (sprintf "Encountered a non-simple binding in ANFing a let-rec: %s"
                      (string_of_bind bind) ) )
        in
        let names, new_binds_setup = List.split (List.map processBind binds) in
        let new_binds, new_setup = List.split new_binds_setup in
        let body_ans, body_setup = helpC body in
        ( ImmId (tmp, ()),
          List.concat new_setup
          @ [BLetRec (List.combine names new_binds)]
          @ body_setup
          @ [BLet (tmp, body_ans)] )
    | ELambda (args, body, tag) ->
        let tmp = sprintf "lam_%d" tag in
        let processBind bind =
          match bind with
          | BName (name, _, _) -> name
          | _ ->
              raise
                (InternalCompilerError
                   (sprintf "Encountered a non-simple binding in ANFing a lambda: %s"
                      (string_of_bind bind) ) )
        in
        (ImmId (tmp, ()), [BLet (tmp, CLambda (List.map processBind args, helpA body, ()))])
    | ELet ((BName (bind, _, _), exp, _) :: rest, body, pos) ->
        let exp_ans, exp_setup = helpC exp in
        let body_ans, body_setup = helpI (ELet (rest, body, pos)) in
        (body_ans, exp_setup @ [BLet (bind, exp_ans)] @ body_setup)
    | ELet ((BTuple _, _, _) :: _, _, _) ->
        raise (InternalCompilerError "Tuple bindings should have been desugared away")
  and helpA e : unit aexpr =
    let ans, ans_setup = helpC e in
    List.fold_right
      (fun bind body ->
        match bind with
        | BSeq exp -> ASeq (exp, body, ())
        | BLet (name, exp) -> ALet (name, exp, body, ())
        | BLetRec names -> ALetRec (names, body, ()) )
      ans_setup (ACExpr ans)
  in
  helpP p
;;

let rec update_env overall_env closure_tag append_value =
  match overall_env with
  | [] -> failwith "item not found"
  | (y, v) :: xs ->
      if y = closure_tag then
        (y, v @ append_value) :: xs
      else
        (y, v) :: update_env xs closure_tag append_value
;;

let rec replace_value overall_env closure_tag new_value =
  match overall_env with
  | [] -> failwith "item not found"
  | (y, v) :: xs ->
      if y = closure_tag then
        (y, new_value) :: xs
      else
        (y, v) :: update_env xs closure_tag new_value
;;

(* Builds up an environment that maps each let-bound name to a stack index 
(RegOffset(~-8 * stackIndex, RBP)).

Since this environment-building step comes *after* renaming, this function relies on the 
invariant that every name in the program appears bound exactly once, and therefore those 
names can be used as keys in an environment without worry of shadowing errors.

Furthermore, an invariant in our program is that the end address of the heap is always stored
at [RSP + 0]. So the naive_stack_allocation for local bound values will start at [RSP + 8]

We can assume that all arguments given to lambdas will be accessible starting from [RBP + 24]
and increasing by 8 *)
let naive_stack_allocation (prog : tag aprogram) : tag aprogram * arg name_envt tag_envt =
  (* helper for composite expressions *)
  let rec ns_cexpr
      (e : tag cexpr)
      (current_closure : tag)
      (overall_env : arg name_envt tag_envt)
      (si0 : int) : arg name_envt tag_envt * int =
    match e with
    | CIf (_, thn, els, _) ->
        let thn_env, si1 = ns_aexpr thn current_closure overall_env si0 in
        ns_aexpr els current_closure thn_env si1
    | CLambda (args, body, lambda_tag) ->
        let arg_env = List.mapi (fun i a -> (a, RegOffset (i + 3, RBP))) args in
        let lambda_env = [(lambda_tag, arg_env)] in
        let new_env = overall_env @ lambda_env in
        ns_aexpr body lambda_tag new_env si0
    | _ -> (overall_env, si0)
  (* helper for ANF expressions *)
  and ns_aexpr
      (e : tag aexpr)
      (current_closure : tag)
      (overall_env : arg name_envt tag_envt)
      (si0 : int) : arg name_envt tag_envt * int =
    match e with
    | ALet (id, assign_value, body, _) ->
        let av_env, si1 = ns_cexpr assign_value current_closure overall_env si0 in
        let new_env_additions = [(id, RegOffset (si1 + 1, RSP))] in
        let env_w_addition = update_env av_env current_closure new_env_additions in
        let si2 = si1 + 1 in
        ns_aexpr body current_closure env_w_addition si2
    | ALetRec ((id, assign_value) :: [], body, _) ->
        (* TODO: should we disallow letrecs with more than 1 binding? *)
        let av_env, si1 = ns_cexpr assign_value current_closure overall_env si0 in
        let new_env_additions = [(id, RegOffset (si1 + 1, RSP))] in
        let env_w_addition = update_env av_env current_closure new_env_additions in
        let si2 = si1 + 1 in
        ns_aexpr body current_closure env_w_addition si2
    | ALetRec (_, _, _) -> raise (InternalCompilerError "Mutual Recursion is not supported")
    | ASeq (expr1, expr2, _) ->
        let expr1_env, si1 = ns_cexpr expr1 current_closure overall_env si0 in
        ns_aexpr expr2 current_closure expr1_env si1
    | ACExpr cexpr -> ns_cexpr cexpr current_closure overall_env si0
  in
  match prog with
  | AProgram (main, prog_tag) ->
      let init_env = [(prog_tag, [])] in
      let main_env, _si = ns_aexpr main prog_tag init_env 0 in
      (prog, main_env)
;;

(* IMPLEMENT THIS FROM YOUR PREVIOUS ASSIGNMENT *)

(* Finds the set of free variables in the given aexpr *)
let free_vars (e : 'a aexpr) : StringSet.t =
  let rec immexpr_free_vars (e : 'a immexpr) (bound_vars : StringSet.t) : StringSet.t =
    match e with
    | ImmNum _ -> StringSet.empty
    | ImmBool _ -> StringSet.empty
    | ImmId (str, _) ->
        if StringSet.mem str bound_vars then
          StringSet.empty
        else
          StringSet.of_list [str]
    | ImmNil _ -> StringSet.empty
    | ImmChar _ -> StringSet.empty
  and cexpr_free_vars (e : 'a cexpr) (bound_vars : StringSet.t) : StringSet.t =
    match e with
    | CIf (cond, thn, els, _) ->
        let cond_set = immexpr_free_vars cond bound_vars in
        let thn_set = aexpr_free_vars thn bound_vars in
        let els_set = aexpr_free_vars els bound_vars in
        StringSet.union (StringSet.union cond_set thn_set) els_set
    | CPrim1 (_, expr, _) -> immexpr_free_vars expr bound_vars
    | CPrim2 (_, expr1, expr2, _) ->
        let expr1_set = immexpr_free_vars expr1 bound_vars in
        let expr2_set = immexpr_free_vars expr2 bound_vars in
        StringSet.union expr1_set expr2_set
    | CApp (func, args, _, _) ->
        let func_set = immexpr_free_vars func bound_vars in
        let args_set =
          List.fold_right
            (fun arg old_set -> StringSet.union (immexpr_free_vars arg bound_vars) old_set)
            args StringSet.empty
        in
        StringSet.union func_set args_set
    | CImmExpr immexpr -> immexpr_free_vars immexpr bound_vars
    | CTuple (items, _) ->
        List.fold_right
          (fun arg old_set -> StringSet.union (immexpr_free_vars arg bound_vars) old_set)
          items StringSet.empty
    | CGetItem (tuple, index, _) ->
        let tuple_set = immexpr_free_vars tuple bound_vars in
        let index_set = immexpr_free_vars index bound_vars in
        StringSet.union tuple_set index_set
    | CSetItem (tuple, index, new_val, _) ->
        let tuple_set = immexpr_free_vars tuple bound_vars in
        let index_set = immexpr_free_vars index bound_vars in
        let new_val_set = immexpr_free_vars new_val bound_vars in
        StringSet.union (StringSet.union tuple_set index_set) new_val_set
    | CString (chars, _) ->
        List.fold_right
          (fun arg old_set -> StringSet.union (immexpr_free_vars arg bound_vars) old_set)
          chars StringSet.empty
    | CDict (items, _) ->
        List.fold_right
          (fun (key, value) old_set ->
            StringSet.union
              (immexpr_free_vars key bound_vars)
              (StringSet.union (immexpr_free_vars value bound_vars) old_set) )
          items StringSet.empty
    | CLambda (args, body, _) ->
        let new_bound_vars = StringSet.union (StringSet.of_list args) bound_vars in
        aexpr_free_vars body new_bound_vars
  and aexpr_free_vars (e : 'a aexpr) (bound_vars : StringSet.t) : StringSet.t =
    match e with
    | ASeq (expr1, expr2, _) ->
        let expr1_set = cexpr_free_vars expr1 bound_vars in
        let expr2_set = aexpr_free_vars expr2 bound_vars in
        StringSet.union expr1_set expr2_set
    | ALet (id, assign_val, body, _) ->
        let assign_val_set = cexpr_free_vars assign_val bound_vars in
        let new_seen_vars = StringSet.add id bound_vars in
        let body_set = aexpr_free_vars body new_seen_vars in
        StringSet.union assign_val_set body_set
    | ACExpr cexpr -> cexpr_free_vars cexpr bound_vars
    | ALetRec (bindings, body, _) ->
        let new_seen_vars, free_var_bindings =
          List.fold_right
            (fun binding (old_bound_vars, old_free_vars) ->
              let id, assign_value = binding in
              let seen_vars = StringSet.add id old_bound_vars in
              let assign_value_set = cexpr_free_vars assign_value seen_vars in
              (seen_vars, StringSet.union assign_value_set old_free_vars) )
            bindings (bound_vars, StringSet.empty)
        in
        let body_set = aexpr_free_vars body new_seen_vars in
        StringSet.union free_var_bindings body_set
  in
  aexpr_free_vars e StringSet.empty
;;

(* caches the free variables for every expression in the a program as part of the 'a information *)
let free_vars_cache (prog : 'a aprogram) : (StringSet.t * tag) aprogram =
  let rec immexpr_free_vars_cache (e : 'a immexpr) : (StringSet.t * tag) immexpr =
    let free_set = free_vars (ACExpr (CImmExpr e)) in
    match e with
    | ImmNum (num, t) -> ImmNum (num, (free_set, t))
    | ImmBool (bool, t) -> ImmBool (bool, (free_set, t))
    | ImmId (str, t) -> ImmId (str, (free_set, t))
    | ImmNil t -> ImmNil (free_set, t)
    | ImmChar (c, t) -> ImmChar (c, (free_set, t))
  and cexpr_free_vars_cache (e : 'a cexpr) : (StringSet.t * tag) cexpr =
    match e with
    | CIf (cond, thn, els, tag) ->
        let new_cond = immexpr_free_vars_cache cond in
        let new_thn = aexpr_free_vars_cache thn in
        let new_els = aexpr_free_vars_cache els in
        let free_set = free_vars (ACExpr e) in
        CIf (new_cond, new_thn, new_els, (free_set, tag))
    | CPrim1 (op, expr, tag) ->
        let new_expr = immexpr_free_vars_cache expr in
        let free_set = free_vars (ACExpr e) in
        CPrim1 (op, new_expr, (free_set, tag))
    | CPrim2 (op, expr1, expr2, tag) ->
        let new_expr1 = immexpr_free_vars_cache expr1 in
        let new_expr2 = immexpr_free_vars_cache expr2 in
        let free_set = free_vars (ACExpr e) in
        CPrim2 (op, new_expr1, new_expr2, (free_set, tag))
    | CApp (func, args, call_type, tag) ->
        let new_func = immexpr_free_vars_cache func in
        let new_args =
          List.fold_right
            (fun arg old_args ->
              let new_arg = immexpr_free_vars_cache arg in
              new_arg :: old_args )
            args []
        in
        let free_set = free_vars (ACExpr e) in
        CApp (new_func, new_args, call_type, (free_set, tag))
    | CImmExpr immexpr -> CImmExpr (immexpr_free_vars_cache immexpr)
    | CTuple (items, tag) ->
        let new_items =
          List.fold_right
            (fun item old_items ->
              let new_item = immexpr_free_vars_cache item in
              new_item :: old_items )
            items []
        in
        let free_set = free_vars (ACExpr e) in
        CTuple (new_items, (free_set, tag))
    | CString (chars, tag) ->
        let new_items =
          List.fold_right
            (fun item old_items ->
              let new_item = immexpr_free_vars_cache item in
              new_item :: old_items )
            chars []
        in
        let free_set = free_vars (ACExpr e) in
        CString (new_items, (free_set, tag))
    | CDict (items, tag) ->
        let new_items =
          List.fold_right
            (fun (key, value) old_items ->
              let new_key, new_value =
                (immexpr_free_vars_cache key, immexpr_free_vars_cache value)
              in
              (new_key, new_value) :: old_items )
            items []
        in
        let free_set = free_vars (ACExpr e) in
        CDict (new_items, (free_set, tag))
    | CGetItem (tuple, index, tag) ->
        let new_tuple = immexpr_free_vars_cache tuple in
        let new_index = immexpr_free_vars_cache index in
        let free_set = free_vars (ACExpr e) in
        CGetItem (new_tuple, new_index, (free_set, tag))
    | CSetItem (tuple, index, set_val, tag) ->
        let new_tuple = immexpr_free_vars_cache tuple in
        let new_index = immexpr_free_vars_cache index in
        let new_set_val = immexpr_free_vars_cache set_val in
        let free_set = free_vars (ACExpr e) in
        CSetItem (new_tuple, new_index, new_set_val, (free_set, tag))
    | CLambda (args, body, tag) ->
        let new_body = aexpr_free_vars_cache body in
        let free_set = free_vars (ACExpr e) in
        CLambda (args, new_body, (free_set, tag))
  and aexpr_free_vars_cache (e : 'a aexpr) : (StringSet.t * tag) aexpr =
    match e with
    | ASeq (expr1, expr2, tag) ->
        let new_expr1 = cexpr_free_vars_cache expr1 in
        let new_expr2 = aexpr_free_vars_cache expr2 in
        let free_set = free_vars e in
        ASeq (new_expr1, new_expr2, (free_set, tag))
    | ALet (id, assign_val, body, tag) ->
        let new_assign_val = cexpr_free_vars_cache assign_val in
        let new_body = aexpr_free_vars_cache body in
        let free_set = free_vars e in
        ALet (id, new_assign_val, new_body, (free_set, tag))
    | ACExpr cexpr -> ACExpr (cexpr_free_vars_cache cexpr)
    | ALetRec (bindings, body, tag) ->
        let new_bindings =
          List.fold_right
            (fun binding old_bindings ->
              let id, assign_value = binding in
              let new_assign_value = cexpr_free_vars_cache assign_value in
              (id, new_assign_value) :: old_bindings )
            bindings []
        in
        let new_body = aexpr_free_vars_cache body in
        let free_set = free_vars e in
        ALetRec (new_bindings, new_body, (free_set, tag))
  in
  match prog with
  | AProgram (main, tag) ->
      let new_main = aexpr_free_vars_cache main in
      let free_main_var = free_vars main in
      AProgram (new_main, (free_main_var, tag))
;;

(* IMPLEMENT THE BELOW *)

type freevars = StringSet.t

type livevars = StringSet.t

(* Outputs the set of Live Out variables and the resulting graph of the given aexpr *)
let interfere (e : (freevars * tag) aexpr) : livevars * grapht =
  let rec interfere_immexpr
      (e : (freevars * tag) immexpr)
      (live_out : livevars)
      (current_graph : grapht) : livevars * grapht =
    match e with
    | ImmNum (_, (fv, _))
     |ImmBool (_, (fv, _))
     |ImmNil (fv, _)
     |ImmId (_, (fv, _))
     |ImmChar (_, (fv, _)) ->
        let live_in = StringSet.union fv live_out in
        (live_in, make_interconnected_graph current_graph live_in)
  and interfere_cexpr (e : (freevars * tag) cexpr) (live_out : livevars) (current_graph : grapht) :
      livevars * grapht =
    match e with
    | CIf (cond, thn, els, _) ->
        let els_live_out, els_graph = interfere_aexpr els live_out current_graph in
        let thn_live_out, thn_graph = interfere_aexpr thn live_out els_graph in
        interfere_immexpr cond (StringSet.union els_live_out thn_live_out) thn_graph
    | CLambda (args, body, (_, _)) ->
        let live_in_body = StringSet.union live_out (StringSet.of_list args) in
        interfere_aexpr body live_in_body current_graph
    | CApp (_, _, _, (fv, _)) ->
        let live_in = StringSet.union fv live_out in
        let new_graph = make_interconnected_graph current_graph live_in in
        (live_in, new_graph)
    | CPrim1 (_, _, (fv, _))
     |CPrim2 (_, _, _, (fv, _))
     |CTuple (_, (fv, _))
     |CString (_, (fv, _))
     |CDict (_, (fv, _))
     |CGetItem (_, _, (fv, _))
     |CSetItem (_, _, _, (fv, _)) ->
        let live_in = StringSet.union fv live_out in
        let new_graph = make_interconnected_graph current_graph live_in in
        (live_in, new_graph)
    | CImmExpr immexpr -> interfere_immexpr immexpr live_out current_graph
  and interfere_aexpr (e : (freevars * tag) aexpr) (live_out : livevars) (current_graph : grapht) :
      livevars * grapht =
    match e with
    | ASeq (expr1, expr2, _) ->
        let expr2_live_out, expr2_graph = interfere_aexpr expr2 live_out current_graph in
        interfere_cexpr expr1 expr2_live_out expr2_graph
    | ALet (id, assign_val, body, _) ->
        let new_set = StringSet.add id live_out in
        let body_live_out, body_graph = interfere_aexpr body new_set current_graph in
        let body_without_assign = StringSet.remove id body_live_out in
        let assign_live_out, assign_graph =
          interfere_cexpr assign_val body_without_assign body_graph
        in
        (StringSet.remove id assign_live_out, assign_graph)
    | ALetRec (bindings, body, _) ->
        let fun_names = StringSet.of_list (List.map (fun (name, _) -> name) bindings) in
        let body_live_out, body_graph =
          interfere_aexpr body (StringSet.union fun_names live_out) current_graph
        in
        let assign_live_out, assign_graph =
          List.fold_left
            (fun (live_out, bind_graph) (_, assign_val) ->
              interfere_cexpr assign_val live_out bind_graph )
            (body_live_out, body_graph) bindings
        in
        (assign_live_out, assign_graph)
    | ACExpr cexpr -> interfere_cexpr cexpr live_out current_graph
  in
  let vars, g = interfere_aexpr e StringSet.empty Graph.empty in
  (vars, g)
;;

(* given an existing graph and an inital environment, creates a new environment of
   variable names to registers  *)
let color_graph (g : grapht) (init_env : arg name_envt) : arg name_envt =
  (* finds the node in the graph with the smallest number of neighbors *)
  let rec find_smallest
      (graph : grapht)
      (vertices : string list)
      (current_smallest_size : int)
      (current_smallest_node : string) : int * string =
    match vertices with
    | [] -> (current_smallest_size, current_smallest_node)
    | x :: xs ->
        let neighbors = get_neighbors graph x in
        let total_neighbors = List.length neighbors in
        if total_neighbors < current_smallest_size then
          (total_neighbors, x)
        else
          find_smallest graph xs current_smallest_size current_smallest_node
  (* generates the worklist of nodes in a given graph, by recursively finding the 
     smallest node in the graph until no nodes are left *)
  and generate_worklist (g : grapht) (workstack : string list) : string list =
    let all_vertices = get_vertices g in
    if List.length all_vertices == 0 then
      workstack
    else
      let init_vertex = List.nth all_vertices 0 in
      let init_size = List.length (get_neighbors g init_vertex) in
      let _, smallest_vertex = find_smallest g all_vertices init_size init_vertex in
      let new_graph = remove_node g smallest_vertex in
      let new_workstack = smallest_vertex :: workstack in
      generate_worklist new_graph new_workstack
  (* colors a node in the graph so that it does not have the same "color" as any of its neighbors
     Appends that node and its coloring to the env of current colorings. If no register is available, 
     uses an off-set from RSP *)
  and color_node (node : string) (g : grapht) (current_colorings : arg name_envt) (si : int) :
      int * arg name_envt =
    let all_colors = ArgSet.of_list [Reg R12; Reg R13; Reg R14; Reg RBX] in
    let node_neighbors = get_neighbors g node in
    let used_colors =
      ArgSet.of_list
        (List.fold_right
           (fun neighbor old_colors ->
             let potential_color = find_opt current_colorings neighbor in
             match potential_color with
             | Some x -> x :: old_colors
             | None -> old_colors )
           node_neighbors [] )
    in
    let remaining_colors = ArgSet.diff all_colors used_colors in
    if ArgSet.cardinal remaining_colors = 0 then
      (si + 1, (node, RegOffset (si + 1, RSP)) :: current_colorings)
    else
      let color = ArgSet.min_elt remaining_colors in
      (si, (node, color) :: current_colorings)
  (* creates an environment given a worklist of ndoes to color, the graph that they come from, 
     the current environment, and a starting stack index for when no available registers exist *)
  and create_environment
      (worklist : string list)
      (g : grapht)
      (current_colorings : arg name_envt)
      (si : int) : arg name_envt =
    match worklist with
    | [] -> current_colorings
    | x :: xs -> (
      match find_opt current_colorings x with
      | None ->
          let new_si, new_env = color_node x g current_colorings si in
          create_environment xs g new_env new_si
      | Some _ -> create_environment xs g current_colorings si )
  in
  let final_workstack = generate_worklist g [] in
  let g = create_environment final_workstack g init_env 0 in
  g
;;

let register_allocation (prog : tag aprogram) : tag aprogram * arg name_envt tag_envt =
  (* helper for composite expressions *)
  let rec ns_cexpr
      (e : (freevars * tag) cexpr)
      (current_closure : tag)
      (overall_env : arg name_envt tag_envt) : arg name_envt tag_envt =
    match e with
    | CIf (_, thn, els, _) ->
        let thn_env = ns_aexpr thn current_closure overall_env in
        ns_aexpr els current_closure thn_env
    | CLambda (args, body, (_, lambda_tag)) ->
        (* IDEA -- Should arguments have the same access control?  *)
        let arg_env = List.mapi (fun i a -> (a, RegOffset (i + 3, RBP))) args in
        let lambda_env = [(lambda_tag, arg_env)] in
        let new_env = overall_env @ lambda_env in
        ns_aexpr body lambda_tag new_env
    | _ -> overall_env
  (* helper for ANF expressions *)
  and ns_aexpr
      (e : (freevars * tag) aexpr)
      (current_closure : tag)
      (overall_env : arg name_envt tag_envt) : arg name_envt tag_envt =
    match e with
    | ALet (_, assign_value, body, _) ->
        let _, let_graph = interfere e in
        let current_env = find overall_env current_closure in
        let let_env = color_graph let_graph current_env in
        let env_new = replace_value overall_env current_closure let_env in
        (* We only want to recur if the value is a lambda *)
        let assign_env = ns_cexpr assign_value current_closure env_new in
        ns_aexpr body current_closure assign_env
    | ALetRec ((_, assign_value) :: [], body, _) ->
        let _, let_rec_graph = interfere e in
        let current_env = find overall_env current_closure in
        let let_rec_env = color_graph let_rec_graph current_env in
        let env_new = replace_value overall_env current_closure let_rec_env in
        let av_env = ns_cexpr assign_value current_closure env_new in
        ns_aexpr body current_closure av_env
    | ALetRec (_, _, _) -> raise (InternalCompilerError "Mutual Recursion is not supported")
    | ASeq (expr1, expr2, _) ->
        let _, seq_graph = interfere e in
        let current_env = find overall_env current_closure in
        let seq_env = color_graph seq_graph current_env in
        let env_new = replace_value overall_env current_closure seq_env in
        (* We only want to recur if the value is a lambda *)
        let expr1_env = ns_cexpr expr1 current_closure env_new in
        ns_aexpr expr2 current_closure expr1_env
    | ACExpr cexpr -> ns_cexpr cexpr current_closure overall_env
  in
  let new_prog = free_vars_cache prog in
  match new_prog with
  | AProgram (main, (_, prog_tag)) ->
      let init_env = [(prog_tag, [])] in
      let main_env = ns_aexpr main prog_tag init_env in
      (prog, main_env)
;;

let count_vars e =
  let rec helpA e =
    match e with
    | ASeq (e1, e2, _) -> max (helpC e1) (helpA e2)
    | ALet (_, bind, body, _) -> 1 + max (helpC bind) (helpA body)
    | ALetRec (binds, body, _) ->
        List.length binds
        + List.fold_left max (helpA body) (List.map (fun (_, rhs) -> helpC rhs) binds)
    | ACExpr e -> helpC e
  and helpC e =
    match e with
    | CIf (_, t, f, _) -> max (helpA t) (helpA f)
    | _ -> 0
  in
  helpA e
;;

(* Returns the stack-index (in words) of the deepest stack index used for any
of the variables in this expression *)
let rec deepest_stack e env =
  let rec helpA e =
    match e with
    | ALet (name, bind, body, _) ->
        List.fold_left max 0 [name_to_offset name; helpC bind; helpA body]
    | ALetRec (binds, body, _) ->
        List.fold_left max (helpA body) (List.map (fun (name, _) -> name_to_offset name) binds)
    | ASeq (first, rest, _) -> max (helpC first) (helpA rest)
    | ACExpr e -> helpC e
  and helpC e =
    match e with
    | CIf (c, t, f, _) -> List.fold_left max 0 [helpI c; helpA t; helpA f]
    | CPrim1 (_, i, _) -> helpI i
    | CPrim2 (_, i1, i2, _) -> max (helpI i1) (helpI i2)
    | CApp (_, args, Native, _) -> List.fold_left max 0 (List.map helpI args)
    | CApp (func, args, _, _) -> max (helpI func) (List.fold_left max 0 (List.map helpI args))
    | CTuple (vals, _) -> List.fold_left max 0 (List.map helpI vals)
    | CString (vals, _) -> List.fold_left max 0 (List.map helpI vals)
    | CDict (items, _) ->
        List.fold_left (fun acc (key, value) -> max acc (max (helpI key) (helpI value))) 0 items
    | CGetItem (t, _, _) -> helpI t
    | CSetItem (t, _, v, _) -> max (helpI t) (helpI v)
    | CLambda _ -> 0
    | CImmExpr i -> helpI i
  and helpI i =
    match i with
    | ImmNil _ -> 0
    | ImmNum _ -> 0
    | ImmBool _ -> 0
    | ImmId (name, _) -> name_to_offset name
    | ImmChar _ -> 0
  and name_to_offset name =
    match find_opt env name with
    | Some (RegOffset (words, RBP)) -> words / -1 (* negative because stack direction *)
    | Some (RegOffset (words, RSP)) -> words
    | _ -> 0
  in
  max (helpA e) 0 (* if only parameters are used, helpA might return a negative value *)
;;

let get_imm_tag e =
  match e with
  | ImmNum (_, t) | ImmBool (_, t) | ImmId (_, t) | ImmNil t | ImmChar (_, t) -> t
;;

let rec replicate x i =
  if i = 0 then
    []
  else
    x :: replicate x (i - 1)

and reserve size tag =
  let ok = sprintf "$memcheck_%d" tag in
  [ ILineComment "ABOUT TO GARBAGE COLLECT";
    IMov (Reg R11, Const size);
    IAdd (Reg R11, Reg heap_reg);
    IMov (Reg R10, RegOffset (0, RSP));
    ICmp (Reg R11, Reg R10);
    IMov (Reg RSI, Const 500000000L);
    IJg (Label err_out_of_memory) ]
  (* Pushing values in color registers onto the stack so that they are garbage collected as well *)
  @ [ ISub (Reg RSP, Const 32L);
      IMov (RegOffset (0, RSP), Reg R12);
      IMov (RegOffset (1, RSP), Reg R13);
      IMov (RegOffset (2, RSP), Reg R14);
      IMov (RegOffset (3, RSP), Reg RBX) ]
  @ native_call (Label "?try_gc")
      [ Sized (QWORD_PTR, Reg heap_reg);
        (* alloc_ptr in C *)
        Sized (QWORD_PTR, Const size);
        (* bytes_needed in C *)
        Sized (QWORD_PTR, Reg RBP);
        (* first_frame in C *)
        Sized (QWORD_PTR, Reg RSP) (* stack_top in C *) ]
  @ [ IMov (Reg R12, RegOffset (0, RSP));
      IMov (Reg R13, RegOffset (1, RSP));
      IMov (Reg R14, RegOffset (2, RSP));
      IMov (Reg RBX, RegOffset (3, RSP));
      IAdd (Reg RSP, Const 32L) ]
  @ [ IInstrComment
        ( IMov (Reg heap_reg, Reg RAX),
          "assume gc success if returning here, so RAX holds the new heap_reg value" );
      IMov (Reg scratch_reg, RelLabel heap_end_label);
      IMov (RegOffset (0, RSP), Reg scratch_reg);
      (* Pushing values in color registers onto the stack so that they are garbage collected as well *)
      ILabel ok ]

(* IMPLEMENT THIS FROM YOUR PREVIOUS ASSIGNMENT *)
(* Additionally, you are provided an initial environment of values that you may want to
   assume should take up the first few stack slots.  See the compiliation of Programs
   below for one way to use this ability... *)

(* Compiles the body of the program (Our code starts here) 
   Introduces the invariant that the address for the end of the heap is stored at RSP + 0 *)
and compile_fun name args body (initial_env : arg name_envt tag_envt) tag =
  let o_c_s_h_env = find initial_env tag in
  let var_count = deepest_stack body o_c_s_h_env in
  (* stack alignment must be odd, so stack_size should be even (since RBP is on stack already) *)
  let align_stack =
    if var_count mod 2 = 1 then
      var_count + 1
    else
      var_count
  in
  let stack_size = Int64.of_int ((word_size * align_stack) + 16) in
  let prologue =
    [ILabel name; IPush (Reg RBP); IMov (Reg RBP, Reg RSP); ISub (Reg RSP, Const stack_size)]
    @ clean_stack_func (align_stack + 2)
  in
  let body =
    [ILineComment "starting function execution"]
    @ compile_aexpr body initial_env o_c_s_h_env (List.length args) false
  in
  let epilogue =
    [ILineComment "cleaning up stack"; IMov (Reg RSP, Reg RBP); IPop (Reg RBP); IRet]
  in
  (prologue, body, epilogue)

(* Compiles an ANFed SNAKE expression into an assembly instruction list. *)
and compile_aexpr (e : tag aexpr) overall_env current_env (num_args : int) (is_tail : bool) :
    instruction list =
  match e with
  | ALet (id, assign_val, body, _tag) ->
      let prelude = compile_cexpr assign_val overall_env current_env num_args is_tail in
      let stack_idx =
        match find_opt current_env id with
        | None -> raise (InternalCompilerError (sprintf "Cannot find %s in environment" id))
        | Some si -> si
      in
      let body = compile_aexpr body overall_env current_env num_args is_tail in
      prelude @ [IMov (stack_idx, Reg RAX)] @ body
  | ACExpr expr -> compile_cexpr expr overall_env current_env num_args is_tail
  | ALetRec (bindings, body, _) ->
      let bindings_instr =
        List.concat
          (List.map
             (fun (id, assign_val) ->
               let new_env = [(id, Reg heap_reg)] @ current_env in
               let compiled_assign_val =
                 compile_cexpr assign_val overall_env new_env num_args is_tail
               in
               let stack_idx =
                 match find_opt current_env id with
                 | None -> raise (InternalCompilerError (sprintf "Cannot find %s in environment" id))
                 | Some si -> si
               in
               [ILineComment (sprintf "making lambda for %s" id)]
               @ compiled_assign_val
               @ [IMov (stack_idx, Reg RAX)] )
             bindings )
      in
      let body = compile_aexpr body overall_env current_env num_args is_tail in
      bindings_instr @ body
  | ASeq (expr1, expr2, _) ->
      let expr1_instr = compile_cexpr expr1 overall_env current_env num_args is_tail in
      let expr2_instr = compile_aexpr expr2 overall_env current_env num_args is_tail in
      expr1_instr @ expr2_instr

(* Compiles a compound SNAKE expression into a list of assembly instructions. 
  The memory layout of a lambda is:
    [arity, code pointer, # of free vars, free var 1, free var 2, ...]
  
  Note that the arity and number of free vars in a function is stored as a SNAKEVAL instead of 
  a C integer. This is so that they aren't mistaken for pointers during garbage collection. *)
and compile_cexpr (e : tag cexpr) overall_env current_env num_args is_tail =
  match e with
  | CLambda (args, body, lambda_tag) ->
      let lambda_env = find overall_env lambda_tag in
      let temp_name_start = sprintf "temp_%d" lambda_tag in
      let temp_name_end = sprintf "temp_%d_end" lambda_tag in
      let var_count = deepest_stack body lambda_env in
      let free_variables_set = free_vars (ACExpr e) in
      let free_variables = StringSet.elements free_variables_set in
      let num_free_vars = List.length free_variables in
      let padding =
        if num_free_vars mod 2 = 0 then
          0
        else
          1
      in
      let heap_addition = Int64.of_int ((4 + num_free_vars + padding) * word_size) in
      let move_args_into_closure_instr =
        List.concat
          (List.mapi
             (fun i arg ->
               let arg_mov_value = find current_env arg in
               let reg15_offset = 4 + i in
               match arg_mov_value with
               | Reg R15 ->
                   [ ILineComment (sprintf "moving in closure as var: %s" arg);
                     IMov (Reg RAX, Reg R15);
                     IAdd (Reg RAX, Const heap_tag);
                     IMov (Sized (QWORD_PTR, RegOffset (reg15_offset, heap_reg)), Reg RAX) ]
               | _ ->
                   [ ILineComment (sprintf "moving: %s into closure" arg);
                     IMov (Sized (QWORD_PTR, Reg RAX), arg_mov_value);
                     IMov (Sized (QWORD_PTR, RegOffset (reg15_offset, heap_reg)), Reg RAX) ] )
             free_variables )
      in
      let get_closure_args, _, _, new_env =
        List.fold_left
          (fun (old_instr, old_closure_index, old_stack_slot, old_env) variable ->
            let new_instr =
              [ ILineComment (sprintf "moving variable: %s" variable);
                IMov (Reg RAX, RegOffset (old_closure_index, scratch_reg));
                IMov (RegOffset (old_stack_slot, RBP), Reg RAX) ]
              @ old_instr
            in
            let new_env = (variable, RegOffset (old_stack_slot, RBP)) :: old_env in
            let new_closure_index = old_closure_index + 1 in
            let new_stack_slot = old_stack_slot - 1 in
            (new_instr, new_closure_index, new_stack_slot, new_env) )
          ([], 4, -1, []) free_variables
      in
      let valid_env = new_env @ lambda_env in
      let total_heap_alignment = (4 + num_free_vars + padding) * word_size in
      (* FIXME: reserve heap_addition lambda_tag *)
      let garbage_collection = [] in
      (* stack alignment must be odd, so stack_size should be even (since RBP is on stack already) *)
      let align_stack =
        if var_count mod 2 = 1 then
          var_count + 1
        else
          var_count
      in
      let stack_size_in_words = align_stack + 2 in
      let stack_size = Int64.of_int (stack_size_in_words * word_size) in
      [ IJmp (Label temp_name_end);
        ILabel temp_name_start;
        IPush (Reg RBP);
        IMov (Reg RBP, Reg RSP);
        ILineComment "Unpacking closure setup";
        ISub (Reg RSP, Const (Int64.of_int total_heap_alignment)) ]
      @ clean_stack_func num_free_vars
      @ [IMov (Reg scratch_reg, RegOffset (2, RBP)); ISub (Reg scratch_reg, Const heap_tag)]
      @ get_closure_args
      @ [ISub (Reg RSP, Const stack_size); ILineComment "Cleaning stack"]
      @ clean_stack_func stack_size_in_words
      @ [ ILineComment "Adding address of the end of the heap to the top of stack";
          IMov (Sized (QWORD_PTR, heap_bottom), Reg RDI);
          (* move end of heap pointer to beginning of stack *)
          ILineComment "starting function execution" ]
      @ compile_aexpr body overall_env valid_env (List.length args) false
      @ [ILineComment "cleaning up stack"; IMov (Reg RSP, Reg RBP); IPop (Reg RBP); IRet]
      @ [ILabel temp_name_end]
      @ garbage_collection
      @ [ ILineComment "checking for out of memory before creating closure";
          IMov (Reg R11, Const heap_addition);
          IAdd (Reg R11, Reg heap_reg);
          IMov (Reg R10, heap_bottom);
          ICmp (Reg R11, Reg R10);
          IMov (Reg RSI, Const 5000000000L);
          IJg (Label err_out_of_memory);
          ILineComment "filling in closure info";
          (* The number of args that a lambda takes in will be stored a a SNAKEVAL, 
               not as its actual value. This avoids these values being confused as pointers 
               during garbage collection. *)
          IMov (Sized (QWORD_PTR, RegOffset (meta_data_index, heap_reg)), Const closure_md);
          IMov
            ( Sized (QWORD_PTR, RegOffset (size_index, heap_reg)),
              Const (Int64.of_int (List.length args * 2)) );
          ILea (Reg scratch_reg, RelLabel temp_name_start);
          IMov (Sized (QWORD_PTR, RegOffset (2, heap_reg)), Reg scratch_reg);
          IMov (Sized (QWORD_PTR, RegOffset (3, heap_reg)), Const (Int64.of_int (num_free_vars * 2)))
        ]
      @ move_args_into_closure_instr
      @ [ ILineComment "create closure as a heap thing";
          IMov (Reg RAX, Reg heap_reg);
          IAdd (Reg RAX, Const heap_tag);
          IAdd (Reg heap_reg, Const (Int64.of_int total_heap_alignment)) ]
  | CIf (cond, thn, els, tag) ->
      let then_branch_label = sprintf "then_%d" tag in
      let end_label = sprintf "end_%d" tag in
      let cond_imm = compile_imm cond current_env in
      [ILineComment "checking if predicate is bool"]
      @ compile_cexpr (CPrim1 (IsBool, cond, tag)) overall_env current_env num_args is_tail
      @ [ ILineComment "jumping to error if condition is not a boolean";
          (* in case we call error, we need to put the operand in RSI *)
          IMov (Reg RSI, cond_imm);
          ICmp (Reg RAX, const_true);
          IJne (Label err_if_not_bool) ]
      @ [ ILineComment "checking if condition is true";
          IMov (Reg RAX, cond_imm);
          IMov (Reg R11, const_true);
          ICmp (Reg RAX, Reg R11);
          IJe (Label then_branch_label) ]
      (* else branch *)
      @ compile_aexpr els overall_env current_env num_args is_tail
      @ [IJmp (Label end_label); ILabel then_branch_label]
      (* then branch *)
      @ compile_aexpr thn overall_env current_env num_args is_tail
      @ [ILabel end_label]
  | CPrim1 (op, expr, tag) -> (
      let e_reg = compile_imm expr current_env in
      let expr_tag = get_imm_tag expr in
      match op with
      | Add1 | Sub1 ->
          let is_bool_instr =
            compile_cexpr (CPrim1 (IsBool, expr, tag)) overall_env current_env num_args is_tail
          in
          let op_instr =
            if op = Add1 then
              IAdd (Reg RAX, Const 2L)
            else
              ISub (Reg RAX, Const 2L)
          in
          is_bool_instr
          @ [ ILineComment "jumping to error if input is boolean";
              (* in case we call error, we need to put the operand in RSI *)
              IMov (Reg RSI, e_reg);
              ICmp (Reg RAX, const_true);
              IJe (Label err_arith_not_num);
              ILineComment (sprintf "Performing %s" (string_of_op1 op));
              IMov (Reg RAX, e_reg);
              op_instr;
              IJo (Label err_overflow) ]
      | IsBool ->
          [ ILineComment (sprintf "Performing %s" (string_of_op1 op));
            IMov (Reg RAX, e_reg);
            IMov (Reg R11, HexConst bool_tag_mask);
            IAnd (Reg RAX, Reg R11);
            (* preserves only last tagged bits *)
            IMov (Reg R11, Const 1L);
            IMov (Reg CL, Reg AL);
            IShl (Reg R11, Reg CL);
            IShl (Reg R11, Const (Int64.sub 63L bool_tag));
            IMov (Reg RAX, Reg R11);
            IMov (Reg R11, const_false);
            IOr (Reg RAX, Reg R11) ]
      | IsChar ->
          let end_label = sprintf "is_char_end_%d" expr_tag in
          [ ILineComment (sprintf "Performing %s" (string_of_op1 op));
            IMov (Reg R10, e_reg);
            IMov (Reg RAX, const_true);
            IMov (Reg R11, HexConst char_tag_mask);
            IAnd (Reg R10, Reg scratch_reg);
            (* preserves only last tagged bits *)
            IMov (Reg scratch_reg, HexConst char_tag);
            ICmp (Reg R10, Reg scratch_reg);
            IJe (Label end_label);
            IMov (Reg RAX, const_false);
            ILabel end_label ]
      | IsNum ->
          [ ILineComment (sprintf "Performing %s" (string_of_op1 op));
            IMov (Reg RAX, e_reg);
            IShl (Reg RAX, Const 63L);
            IMov (Reg R11, const_true);
            IXor (Reg RAX, Reg R11) ]
      (* TODO: ABSTRACT IsTuple, IsDict, and IsString bc all very similar*)
      | IsTuple ->
          let end_label = sprintf "is_tuple_check_%d" tag in
          let check_tuple = sprintf "tuple_check_%d" tag in
          (* check that it' a heap item *)
          compile_cexpr (CPrim1 (IsHeapItem, expr, tag)) overall_env current_env num_args is_tail
          @ [ ILineComment "if heap_item, jump to check_tuple";
              IMov (Reg scratch_reg, const_true);
              ICmp (Reg RAX, Reg scratch_reg);
              IJe (Label check_tuple) ]
          (* if not heap_item, check if it's a nil item *)
          @ compile_cexpr (CPrim1 (IsNil, expr, tag)) overall_env current_env num_args is_tail
          @ [IJmp (Label end_label)]
          @ [ ILabel check_tuple;
              (* untag address and get the first block *)
              IMov (Reg scratch_reg, e_reg);
              ISub (Reg scratch_reg, HexConst heap_tag);
              IMov (Reg scratch_reg, Sized (QWORD_PTR, RegOffset (meta_data_index, scratch_reg)));
              (* return true if equals the tuple_md, false otherwise *)
              IMov (Reg RAX, const_true);
              ICmp (Reg scratch_reg, Const tuple_md);
              IJe (Label end_label);
              IMov (Reg RAX, const_false);
              ILabel end_label ]
      | IsNil ->
          let end_label = sprintf "end_heap_item_%d" tag in
          let is_nil =
            [ ILineComment (sprintf "Performing %s" (string_of_op1 op));
              IMov (Reg scratch_reg, e_reg);
              ISub (Reg scratch_reg, Const nil_tag);
              IMov (Reg RAX, const_true);
              ICmp (Reg scratch_reg, Const nil_address);
              IJe (Label end_label);
              IMov (Reg RAX, const_false);
              ILabel end_label ]
          in
          is_nil
      | IsHeapItem ->
          [ ILineComment (sprintf "Performing %s" (string_of_op1 op));
            IMov (Reg RAX, e_reg);
            IMov (Reg R11, HexConst heap_tag_mask);
            IAnd (Reg RAX, Reg R11);
            (* preserves only last tagged bits *)
            IMov (Reg R11, Const heap_tag);
            IMov (Reg CL, Reg AL);
            IShl (Reg R11, Reg CL);
            IShl (Reg R11, Const (Int64.sub 63L heap_tag));
            IMov (Reg RAX, Reg R11);
            IMov (Reg R11, const_false);
            IOr (Reg RAX, Reg R11) ]
      | IsString | IsDict | IsClosure ->
          let end_label = sprintf "check_tag_%d" expr_tag in
          let meta_data =
            match op with
            | IsString -> string_md
            | IsDict -> dict_md
            | IsClosure -> closure_md
            | _ -> raise (InternalCompilerError "impossible")
          in
          let is_heap_item =
            compile_cexpr (CPrim1 (IsHeapItem, expr, tag)) overall_env current_env num_args is_tail
          in
          let is_string =
            [ ILineComment (sprintf "Performing %s" (string_of_op1 op));
              IMov (Reg scratch_reg, const_false);
              ICmp (Reg RAX, Reg scratch_reg);
              IJe (Label end_label);
              (* untag address and get the first block *)
              IMov (Reg scratch_reg, e_reg);
              ISub (Reg scratch_reg, HexConst heap_tag);
              IMov (Reg scratch_reg, Sized (QWORD_PTR, RegOffset (meta_data_index, scratch_reg)));
              (* return true if equals the tuple_md, false otherwise *)
              IMov (Reg RAX, const_true);
              ICmp (Reg scratch_reg, Const meta_data);
              IJe (Label end_label);
              IMov (Reg RAX, const_false);
              ILabel end_label ]
          in
          is_heap_item @ is_string
      | Length ->
          ILineComment "checking if heap_item before getting length"
          :: compile_cexpr (CPrim1 (IsHeapItem, expr, tag)) overall_env current_env num_args is_tail
          @ [ IMov (Reg scratch_reg, const_true);
              ICmp (Reg RAX, Reg scratch_reg);
              IMov (Reg RSI, e_reg);
              IJne (Label err_not_heap_item);
              ILineComment "getting length of item";
              IMov (Reg scratch_reg, e_reg);
              ISub (Reg scratch_reg, HexConst heap_tag);
              IMov (Reg RAX, Sized (QWORD_PTR, RegOffset (size_index, scratch_reg))) ]
      | Print ->
          [ILineComment "preparing to call print"; IMov (Reg RDI, e_reg); ICall (Label "?print")]
      | Not ->
          let is_num_instr =
            compile_cexpr (CPrim1 (IsNum, expr, tag)) overall_env current_env num_args is_tail
          in
          is_num_instr
          @ [ ILineComment "jumping if input is number";
              (* in case we call error, we need to put the operand in RSI *)
              IMov (Reg RSI, e_reg);
              ICmp (Reg RAX, const_true);
              IJe (Label err_logic_not_bool);
              ILineComment (sprintf "Performing %s" (string_of_op1 op));
              IMov (Reg RAX, e_reg);
              IMov (Reg R11, bool_mask);
              IXor (Reg RAX, Reg R11) ]
      | PrintStack ->
          [ ILineComment "printing stack";
            IMov (Reg RDI, Const 1L);
            IMov (Reg RSI, Reg RSP);
            IMov (Reg scratch_reg, Reg RBP);
            (* IAdd (Reg scratch_reg, Const 16L); *)
            IMov (Reg RDX, Reg scratch_reg);
            IMov (Reg RCX, Const 0L);
            (* IMov (Reg scratch_reg, RegOffset (0, RSP)); *)
            ICall (Label "?print_stack") ] )
  | CPrim2 (op, expr1, expr2, tag) -> (
      let type_error_msg =
        match op with
        | Plus | Minus | Times -> err_arith_not_num
        | Less | LessEq | Greater | GreaterEq -> err_cmp_not_num
        | And | Or -> err_logic_not_bool
        | CheckSize -> err_unpack_tuple
        | Concat -> err_concat_not_str
        | Eq -> "Internal error: equality checking should not throw type error"
      in
      let e_reg_1 = compile_imm expr1 current_env in
      let e_reg_2 = compile_imm expr2 current_env in
      match op with
      | Plus | Minus | Times | Less | LessEq | Greater | GreaterEq ->
          let e1_num_instr_check =
            compile_cexpr (CPrim1 (IsNum, expr1, tag)) overall_env current_env num_args is_tail
            @ [ ILineComment "jumping if input is not number";
                IMov (Reg RSI, e_reg_1);
                ICmp (Reg RAX, const_true);
                IJne (Label type_error_msg) ]
          in
          let e2_num_instr_check =
            compile_cexpr (CPrim1 (IsNum, expr2, tag)) overall_env current_env num_args is_tail
            @ [ ILineComment "jumping if input is not number";
                IMov (Reg RSI, e_reg_2);
                ICmp (Reg RAX, const_true);
                IJne (Label type_error_msg) ]
          in
          let mov_expr1_to_rax =
            [ ILineComment "moving e_reg_1 into add";
              IMov (Reg RAX, e_reg_1);
              ILineComment (string_of_op2 op) ]
          in
          let op_instr =
            match op with
            | Plus ->
                [ ILineComment "adding e_reg_2 into add";
                  IAdd (Reg RAX, e_reg_2);
                  IJo (Label err_overflow) ]
            | Minus -> [ISub (Reg RAX, e_reg_2); IJo (Label err_overflow)]
            | Times -> [IMul (Reg RAX, e_reg_2); IJo (Label err_overflow); ISar (Reg RAX, Const 1L)]
            | Greater | GreaterEq | Less | LessEq ->
                let true_branch_string = sprintf "true_branch_%d" tag in
                let end_branch_string = sprintf "end_cmp_%d" tag in
                let jmp_type =
                  match op with
                  | Greater -> IJg (Label true_branch_string)
                  | GreaterEq -> IJge (Label true_branch_string)
                  | Less -> IJl (Label true_branch_string)
                  | LessEq -> IJle (Label true_branch_string)
                  | _ -> raise (InternalCompilerError "Impossible jump type")
                in
                [ IMov (Reg R11, e_reg_2);
                  ICmp (Reg RAX, Reg R11);
                  jmp_type;
                  IMov (Reg RAX, const_false);
                  IJmp (Label end_branch_string);
                  ILabel true_branch_string;
                  IMov (Reg RAX, const_true);
                  ILabel end_branch_string ]
            | _ -> raise (InternalCompilerError "Impossible op type")
          in
          [IMov (Reg RSI, e_reg_2)] (* if we call error, need to put the operand 1 in RSI *)
          @ e1_num_instr_check
          @ [IMov (Reg RSI, e_reg_1)] (* if we call error, we need to put the operand 2 in RSI *)
          @ e2_num_instr_check @ mov_expr1_to_rax @ op_instr
      | And | Or ->
          raise (InternalCompilerError "\n               , all And's and Or's should be rewritten")
      | Eq ->
          let equal_tag = sprintf "equal_%d" tag in
          let end_tag = sprintf "end_%d" tag in
          [ ILineComment "evaluating equal";
            IMov (Reg RAX, e_reg_1);
            IMov (Reg R11, e_reg_2);
            ICmp (Reg RAX, Reg R11);
            IJe (Label equal_tag);
            IMov (Reg RAX, const_false);
            IJmp (Label end_tag);
            ILabel equal_tag;
            IMov (Reg RAX, const_true);
            ILabel end_tag ]
      | CheckSize ->
          [ ILineComment "checking that tuple (arg1) matches expected size (arg2)";
            IMov (Reg RAX, e_reg_1);
            ISub (Reg RAX, HexConst heap_tag);
            IMov (Reg RAX, Sized (QWORD_PTR, RegOffset (size_index, RAX)));
            (* getting size *)
            IMov (Reg R11, e_reg_2);
            (* number is not a snakeval *)
            ICmp (Reg RAX, Reg R11);
            IMov (Reg RSI, e_reg_2);
            IJne (Label err_unpack_tuple) ]
      | Concat ->
        [ ILineComment "concatenating two strings";
          IMov (Reg RDI, e_reg_1);
          IMov (Reg RSI, e_reg_2);
          ICall (Label "?concat");
        ]
         )
  | CApp (lambda_name, args, Snake, tag) ->
      let func_name =
        match lambda_name with
        | ImmId (id, _) -> id
        | _ -> raise (InternalCompilerError "Lambda name must be an ImmId")
      in
      let compiled_lambda = compile_imm lambda_name current_env in
      let arg_length = Const (Int64.of_int (List.length args * 2)) in
      let compiled_args = List.map (fun arg -> compile_imm arg current_env) args in
      let buffer_arg =
        if List.length compiled_args mod 2 = 0 then
          [IMov (Reg scratch_reg, Const 0L); IPush (Reg scratch_reg)]
        else
          []
      in
      let buffer_value =
        if buffer_arg = [] then
          0
        else
          1
      in
      let fixed_args, new_arg_position =
        List.fold_right
          (fun arg (compiled_list, arg_position) ->
            match arg with
            | RegOffset (n, RSP) ->
                (RegOffset (n + arg_position, RSP) :: compiled_list, arg_position + 1)
            | _ -> (arg :: compiled_list, arg_position + 1) )
          compiled_args ([], buffer_value)
      in
      let actual_moving_args =
        List.fold_left
          (fun input_list arg ->
            [ ILineComment "moving a fixed argument";
              IMov (Reg scratch_reg, arg);
              IPush (Reg scratch_reg) ]
            @ input_list )
          [] fixed_args
      in
      let stack_remove = List.length compiled_args + buffer_value + 1 in
      let compiled_lambda_move =
        match compiled_lambda with
        | RegOffset (n, RSP) -> RegOffset (n + new_arg_position, RSP)
        | _ -> compiled_lambda
      in
      [ (* check if closure, error if not *)
        ILineComment (sprintf "checking that %s is actually a function" func_name) ]
      @ compile_cexpr
          (CPrim1 (IsClosure, lambda_name, tag))
          overall_env current_env num_args is_tail
      (* moving into RSI in case we call error *)
      @ [ IMov (Reg scratch_reg, const_true);
          IMov (Reg RSI, compiled_lambda);
          ICmp (Reg RAX, Reg scratch_reg);
          IJne (Label err_call_not_closure);
          (* check that the meta data block holds the closure_md*)
          (* untag closure *)
          IMov (Reg RAX, compiled_lambda);
          ISub (Reg RAX, HexConst heap_tag);
          (* Will be comparing the arity to the SNAKEVAL, not the actual value as that is how
               it is stored in the closure *)
          ILineComment (sprintf "checking arity for %s" func_name);
          ICmp (Sized (QWORD_PTR, RegOffset (size_index, RAX)), arg_length);
          IMov (Reg RSI, arg_length);
          IJne (Label err_call_arity);
          ILineComment "moving heap_end_addr to rdi";
          IMov (Reg RDI, heap_bottom);
          ILineComment "making function call" ]
      @ buffer_arg
      @ actual_moving_args
      @ [ ILineComment "moving the compiled_lambda";
          IMov (Reg scratch_reg, compiled_lambda_move);
          IPush (Reg scratch_reg);
          ICall (RegOffset (2, RAX)) ]
      @ [(* cleaning up stack *) IAdd (Reg RSP, Const (Int64.of_int (word_size * stack_remove)))]
  | CApp (lambda_name, args, Native, _tag) -> (
    match lambda_name with
    | ImmId (name, _) ->
        let fun_name = List.hd (String.split_on_char '_' name) in
        let native_label =
          match fun_name with
          | "input" -> "?input"
          | "equal" -> "?equal"
          | "toString" -> "?toString"
          | "toInt" -> "?toInt"
          | err_name -> raise (InternalCompilerError (sprintf "Invalid native function %s" err_name))
        in
        let compiled_args = List.map (fun arg -> compile_imm arg current_env) args in
        native_call (Label native_label) compiled_args
    | _ -> raise (InternalCompilerError "Native function name must be an ImmId") )
  | CApp (_, _, _, _) ->
      raise
        (InternalCompilerError
           (sprintf "CApp must either be Native or Snake but got %s" (string_of_cexpr e)) )
  | CImmExpr immexpr -> [IMov (Reg RAX, compile_imm immexpr current_env)]
  (* NEW INVARIANT, WHEN COMPILING THESE TYPES, THE NEXT AVAILABLE HEAP INDEX WILL BE STORED IN R8 *)
  | CString (_, tag) | CTuple (_, tag) | CDict (_, tag) ->
      let all_items, key_items, meta_data =
        match e with
        | CString (items, _) -> (items, items, string_md)
        | CTuple (items, _) -> (items, items, tuple_md)
        | CDict (key_values, _) ->
            ( List.fold_right
                (fun (key, value) flattened_list -> key :: value :: flattened_list)
                key_values [],
              List.map (fun (key, _) -> key) key_values,
              dict_md )
        | _ -> raise (InternalCompilerError "impossible")
      in
      let og_heap_thing_size = List.length key_items in
      let mov_r15_val = og_heap_thing_size + 2 in
      let padding =
        match e with
        | CString _ | CTuple _ ->
            if og_heap_thing_size mod 2 = 0 then
              1
            else
              0
        | CDict _ ->
            if og_heap_thing_size mod 2 = 0 then
              0
            else
              1
        | _ -> raise (InternalCompilerError "impossible")
      in
      let total_moving = (mov_r15_val + padding) * word_size in
      (* store size as a SNAKE_VAL *)
      let list_size = Int64.of_int (2 * og_heap_thing_size) in
      let header_instr =
        [ IMov (Sized (QWORD_PTR, RegOffset (meta_data_index, heap_reg)), Const meta_data);
          IMov (Sized (QWORD_PTR, RegOffset (size_index, heap_reg)), Const list_size);
          IMov (Reg R8, Const 2L) ]
      in
      let create_list_instr =
        List.fold_left
          (fun current_instr list_val ->
            let compiled_val = compile_imm list_val current_env in
            match e with
            | CString _ ->
                let list_elem_tag = get_imm_tag list_val in
                let end_label = sprintf "str_content_valid_%d" list_elem_tag in
                let is_str_label = sprintf "is_str_%d" list_elem_tag in
                let format_str_mov = sprintf "format_str_mov_%d" list_elem_tag in
                let isChar =
                  compile_cexpr
                    (CPrim1 (IsChar, list_val, tag))
                    overall_env current_env num_args is_tail
                in
                let check_char_result =
                  [ IMov (Reg scratch_reg, const_true);
                    IMov (Reg RSI, compiled_val);
                    ICmp (Reg RAX, Reg scratch_reg);
                    IJne (Label is_str_label);
                    ILineComment "if a character, move char into heap";
                    IMov (Reg R11, Sized (QWORD_PTR, compiled_val));
                    IMov (Sized (QWORD_PTR, RegOffsetReg (heap_reg, R8, word_size, 0)), Reg R11);
                    IAdd (Reg R8, Const 1L);
                    IJmp (Label end_label);
                    ILabel is_str_label ]
                in
                let isStr =
                  compile_cexpr
                    (CPrim1 (IsString, list_val, tag))
                    overall_env current_env num_args is_tail
                in
                let check_str_result =
                  [ IMov (Reg scratch_reg, const_false);
                    IMov (Reg RSI, compiled_val);
                    ICmp (Reg RAX, Reg scratch_reg);
                    IJe (Label err_str_not_char) ]
                in
                let mov_char_in_str =
                  [ IMov (Reg scratch_reg, compiled_val);
                    ISub (Reg scratch_reg, HexConst heap_tag);
                    (* R10 --> stores total size (SNAKEVAL) *)
                    (* R9 --> stores index of sub string*)
                    (* R8 --> stores index of heap *)
                    ILineComment "before a loop to move substring into non-substring";
                    IMov (Reg R10, RegOffset (size_index, scratch_reg));
                    (* add the length of the substring to the length of the total string*)
                    IAdd (Sized (QWORD_PTR, RegOffset (size_index, heap_reg)), Reg R10);
                    ISub (Sized (QWORD_PTR, RegOffset (size_index, heap_reg)), Const 2L);
                    IShr (Reg R10, Const 1L);
                    IAdd (Reg R10, Const 2L);
                    IMov (Reg R9, Const 2L);
                    ILineComment "starting loop";
                    ILabel format_str_mov;
                    (* checking if we should break out of the loop*)
                    ILineComment "checking if we should break out of loop";
                    ICmp (Reg R9, Reg R10);
                    IJge (Label end_label);
                    (* getting the ith value in the substring --> confirm it's a char*)
                    ILineComment "getting the ith value in the substring";
                    IMov (Reg scratch_reg, RegOffsetReg (scratch_reg, R9, word_size, 0));
                    IMov (Reg RDI, Reg scratch_reg);
                    IAnd (Reg scratch_reg, HexConst char_tag_mask);
                    ICmp (Reg scratch_reg, HexConst char_tag);
                    IJne (Label err_sub_format_str);
                    (* moving ith value into the open heap_reg spot*)
                    ILineComment "moving the ith value into the heap_Reg";
                    IMov (Reg scratch_reg, compiled_val);
                    ISub (Reg scratch_reg, HexConst heap_tag);
                    IMov
                      ( Reg scratch_reg,
                        Sized (QWORD_PTR, RegOffsetReg (scratch_reg, R9, word_size, 0)) );
                    IMov
                      (Sized (QWORD_PTR, RegOffsetReg (heap_reg, R8, word_size, 0)), Reg scratch_reg);
                    (* increment all index registers and move the string back into R10 *)
                    ILineComment "incrementing index registers before re-looping";
                    IAdd (Reg R9, Const 1L);
                    IAdd (Reg R8, Const 1L);
                    IMov (Reg scratch_reg, compiled_val);
                    ISub (Reg scratch_reg, HexConst heap_tag);
                    IJmp (Label format_str_mov);
                    (* end of the loop *)
                    ILabel end_label ]
                in
                current_instr @ isChar @ check_char_result @ isStr @ check_str_result
                @ mov_char_in_str
            | _ ->
                current_instr
                @ [ IMov (Reg R11, Sized (QWORD_PTR, compiled_val));
                    IMov (Sized (QWORD_PTR, RegOffsetReg (heap_reg, R8, word_size, 0)), Reg R11);
                    IAdd (Reg R8, Const 1L) ] )
          [] all_items
      in
      let add_append_ptr_and_padding =
        match e with
        | CString _ | CTuple _ ->
            [ IMov (Reg scratch_reg, RegOffset (size_index, heap_reg));
              IShr (Reg scratch_reg, Const 1L);
              IAdd (Reg scratch_reg, Const 2L);
              IMul (Reg scratch_reg, Const (Int64.of_int word_size));
              IAdd (Reg heap_reg, Reg scratch_reg);
              (* add the padding*)
              IAdd (Reg scratch_reg, Const (Int64.of_int padding));
              IMul (Reg scratch_reg, Const (Int64.of_int word_size));
              IAdd (Reg heap_reg, Reg scratch_reg) ]
        | CDict _ ->
            [ (* move the null pointer as the append pointer in a dictionary *)
              IMov (Reg scratch_reg, RegOffset (size_index, heap_reg));
              IAdd (Reg scratch_reg, Const 2L);
              IMul (Reg scratch_reg, Const (Int64.of_int word_size));
              IAdd (Reg heap_reg, Reg scratch_reg);
              IMov (Reg scratch_reg, HexConst nil_address);
              IAdd (Reg scratch_reg, HexConst nil_tag);
              (* move the append ptr to the fre spot in heap_reg*)
              IMov (Sized (QWORD_PTR, RegOffset (0, heap_reg)), Reg scratch_reg);
              IAdd (Reg heap_reg, Const (Int64.of_int word_size));
              (* add any additional padding *)
              IMov (Reg scratch_reg, Const (Int64.of_int padding));
              IMul (Reg scratch_reg, Const (Int64.of_int word_size));
              IAdd (Reg heap_reg, Reg scratch_reg) ]
        | _ -> raise (InternalCompilerError "impossible")
      in
      (* FIXME: reserve (Int64.of_int total_moving) t_tag *)
      let garbage_collection = [] in
      let checking_out_of_mem =
        [ ILineComment "making heap_thing!!";
          ILineComment "checking for out of memory";
          IMov (Reg R11, Const (Int64.of_int total_moving));
          IAdd (Reg R11, Reg heap_reg);
          IMov (Reg R10, heap_bottom);
          ICmp (Reg R11, Reg R10);
          IMov (Reg RSI, Const (Int64.of_int (mov_r15_val * 2)));
          IJg (Label err_out_of_memory) ]
      in
      let postlude =
        [ IMov (Reg RAX, Reg heap_reg);
          IAdd (Reg RAX, HexConst heap_tag)
          (* IAdd (Reg heap_reg, Const (Int64.of_int total_moving))
           *) ]
      in
      garbage_collection @ checking_out_of_mem @ header_instr @ create_list_instr @ postlude
      @ add_append_ptr_and_padding
  | CGetItem (tuple, index, _) ->
      let compiled_tuple = compile_imm tuple current_env in
      let compiled_index = compile_imm index current_env in
      let arguments = [compiled_tuple; compiled_index] in
      native_call (Label "?getItem") arguments
  | CSetItem (tuple, index, _, tag) ->
      let i_too_small_label, i_too_big_label, expected_tuple_label =
        match e with
        | CSetItem _ -> (err_set_low_index, err_set_high_index, err_set_not_tuple)
        | _ -> raise (InternalCompilerError "Can only have CGetItem or CSetItem here")
      in
      let compile_tuple = compile_imm tuple current_env in
      let compile_index = compile_imm index current_env in
      let tuple_validation_instr =
        [IMov (Reg RSI, compile_tuple); ILineComment "checking if tuple"]
        @ compile_cexpr (CPrim1 (IsTuple, tuple, tag)) overall_env current_env num_args is_tail
        @ [ IMov (Reg R11, const_false);
            ICmp (Reg RAX, Reg R11);
            IJe (Label expected_tuple_label);
            ILineComment "checking if tuple is nil";
            IMov (Reg RAX, compile_tuple);
            ISub (Reg RAX, HexConst nil_tag);
            IMov (Reg R11, HexConst nil_address);
            ICmp (Reg RAX, Reg R11);
            IJe (Label err_nil_deref);
            IMov (Reg RSI, compile_index);
            ILineComment "checking if index is number";
            IMov (Reg RSI, compile_index) ]
        @ compile_cexpr (CPrim1 (IsNum, index, tag)) overall_env current_env num_args is_tail
        @ [ IMov (Reg R11, const_false);
            ICmp (Reg RAX, Reg R11);
            IJe (Label err_index_not_num);
            ILineComment "checking if index is too small" ]
        @ compile_cexpr
            (CPrim2 (Less, index, ImmNum (0L, tag), tag))
            overall_env current_env num_args is_tail
        @ [ IMov (Reg R11, const_true);
            IMov (Reg RSI, compile_index);
            ICmp (Reg RAX, Reg R11);
            IJe (Label i_too_small_label);
            ILineComment "checking if index too big";
            ILineComment "getting list size";
            IMov (Reg RAX, compile_tuple);
            ISub (Reg RAX, HexConst heap_tag);
            (* SIZE is now SNAKE_VAL (so twice the actual size) *)
            IMov (Reg RAX, Sized (QWORD_PTR, RegOffset (size_index, RAX)));
            IShr (Reg RAX, Const 1L);
            IMov (Reg R11, compile_index);
            IShr (Reg R11, Const 1L);
            ICmp (Reg RAX, Reg R11);
            IJle (Label i_too_big_label) ]
      in
      let tuple_access_instr =
        match e with
        | CSetItem (_, _, new_val, _) ->
            let compile_new_val = compile_imm new_val current_env in
            [ ILineComment "mutating tuple at index";
              IMov (Reg RAX, compile_tuple);
              IMov (Reg RDX, compile_new_val);
              ISub (Reg RAX, HexConst heap_tag);
              IMov (Reg R11, compile_index);
              IShr (Reg R11, Const 1L);
              (* add one because of the meta data block *)
              IAdd (Reg R11, Const 1L);
              IMov (RegOffsetReg (RAX, R11, word_size, word_size), Reg RDX);
              IAdd (Reg RAX, HexConst tuple_md);
              IMov (Reg RAX, Reg RDX) ]
        | _ -> raise (InternalCompilerError "Can only have CGetItem or CSetItem here")
      in
      tuple_validation_instr @ tuple_access_instr

(* Compiles an immediate expression into an arg. 
  Throws an InternalCompilerError if the id is not found in the given environment. *)
and compile_imm e env =
  match e with
  | ImmNum (n, _) -> Const (Int64.shift_left n 1)
  | ImmBool (true, _) -> const_true
  | ImmBool (false, _) -> const_false
  | ImmId (x, _) -> find env x
  | ImmNil _ -> HexConst (Int64.add nil_address nil_tag)
  | ImmChar (c, _) ->
      let char_code = Int64.of_int (Char.code c) in
      Const (Int64.add (Int64.shift_left char_code 4) char_tag)

and args_help args regs =
  match (args, regs) with
  | arg :: args, reg :: regs -> IMov (Sized (QWORD_PTR, Reg reg), arg) :: args_help args regs
  | args, [] -> List.rev_map (fun arg -> IPush arg) args
  | [], _ -> []

and clean_stack_func stack_size =
  let clean_stack =
    List.init stack_size (fun i ->
        let stack_location = i in
        IMov (Sized (QWORD_PTR, RegOffset (stack_location, RSP)), Const 51996L) )
  in
  ILineComment "cleaning up stack!!!" :: clean_stack

and native_call label (args : arg list) =
  (* We know that on entry to every function, RSP is 16-byte aligned.
      We know that every frame is a multiple of 16 bytes.
      The call instruction pushes one return pointer onto the stack.
      The first thing we do is push RBP onto the stack
      So, we add 8 bytes of padding IFF the number of spilled args is *ODD*.
  *)
  let num_stack_args = max (List.length args - 6) 0 in
  let padding_needed = num_stack_args mod 2 <> 0 in
  let setup =
    ( if padding_needed then
        [IInstrComment (IPush (Sized (QWORD_PTR, Const 0L)), "Padding to 16-byte alignment")]
      else
        [] )
    @ args_help args first_six_args_registers
  in
  let teardown =
    ( if num_stack_args = 0 then
        []
      else
        [ IInstrComment
            ( IAdd (Reg RSP, Const (Int64.of_int (word_size * num_stack_args))),
              sprintf "Popping %d arguments" num_stack_args ) ] )
    @
    if padding_needed then
      [IInstrComment (IAdd (Reg RSP, Const (Int64.of_int word_size)), "Unpadding one word")]
    else
      []
  in
  setup @ [ICall label] @ teardown
;;

(* This function can be used to take the native functions and produce DFuns whose bodies
   simply contain an EApp (with a Native call_type) to that native function.  Then,
   your existing compilation can turn these DFuns into ELambdas, which can then be called
   as in the rest of Fer-De-Lance, but the Native EApps will do the work of actually
   native_calling the runtime-provided functions. *)
let add_native_lambdas (p : sourcespan program) =
  let wrap_native (name : string) (arity : tag) =
    let argnames = List.init arity (fun i -> sprintf "%s_arg_%d" name i) in
    [ DFun
        ( name,
          List.map (fun name -> BName (name, false, dummy_span)) argnames,
          EApp
            ( EId (name, dummy_span),
              List.map (fun name -> EId (name, dummy_span)) argnames,
              Native,
              dummy_span ),
          dummy_span ) ]
  in
  match p with
  | Program (declss, body, tag) ->
      Program
        ( List.fold_left
            (fun declss (name, (_, arity)) ->
              match arity with
              | None -> raise (InternalCompilerError "Native functions must have arity")
              | Some a -> wrap_native name a :: declss )
            declss native_fun_bindings,
          body,
          tag )
;;

(* Compiles an ANFed SNAKE program (with its environment) into an assembly string. *)
let compile_prog (anfed, (env : arg name_envt tag_envt)) =
  let prelude =
    "section .text\n\
     extern ?error\n\
     extern ?input\n\
     extern ?print\n\
     extern ?print_stack\n\
     extern ?equal\n\
     extern ?toString\n\
     extern ?toInt\n\
     extern ?concat\n\
     extern ?getItem\n\
     extern ?try_gc\n\
     extern ?naive_print_heap\n\
     extern ?HEAP\n\
     extern ?HEAP_END\n\
     extern ?set_stack_bottom\n\
     global ?our_code_starts_here"
  in
  let suffix =
    sprintf
      "\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n\
       %s:%s\n"
      err_cmp_not_num
      (to_asm (native_call (Label "?error") [Const err_COMP_NOT_NUM; Reg RSI]))
      err_arith_not_num
      (to_asm (native_call (Label "?error") [Const err_ARITH_NOT_NUM; Reg RSI]))
      err_logic_not_bool
      (to_asm (native_call (Label "?error") [Const err_LOGIC_NOT_BOOL; Reg RSI]))
      err_if_not_bool
      (to_asm (native_call (Label "?error") [Const err_IF_NOT_BOOL; Reg RSI]))
      err_overflow
      (to_asm (native_call (Label "?error") [Const err_OVERFLOW; Reg RSI]))
      err_get_not_tuple
      (to_asm (native_call (Label "?error") [Const err_GET_NOT_TUPLE; Reg RSI]))
      err_get_low_index
      (to_asm (native_call (Label "?error") [Const err_GET_LOW_INDEX; Reg RSI]))
      err_get_high_index
      (to_asm (native_call (Label "?error") [Const err_GET_HIGH_INDEX]))
      err_nil_deref
      (to_asm (native_call (Label "?error") [Const err_NIL_DEREF; Reg RSI]))
      err_out_of_memory
      (to_asm (native_call (Label "?error") [Const err_OUT_OF_MEMORY; Reg RSI]))
      err_set_not_tuple
      (to_asm (native_call (Label "?error") [Const err_SET_NOT_TUPLE; Reg RSI]))
      err_set_low_index
      (to_asm (native_call (Label "?error") [Const err_SET_LOW_INDEX; Reg RSI]))
      err_set_high_index
      (to_asm (native_call (Label "?error") [Const err_SET_HIGH_INDEX; Reg RSI]))
      err_call_not_closure
      (to_asm (native_call (Label "?error") [Const err_CALL_NOT_CLOSURE; Reg RSI]))
      err_call_arity
      (to_asm (native_call (Label "?error") [Const err_CALL_ARITY; Reg RSI]))
      err_index_not_num
      (to_asm (native_call (Label "?error") [Const err_INDEX_NOT_NUM; Reg RSI]))
      err_unpack_tuple
      (to_asm (native_call (Label "?error") [Const err_UNPACK_TUPLE; Reg RSI]))
      err_str_not_char
      (to_asm (native_call (Label "?error") [Const err_STR_NOT_CHAR; Reg RSI]))
      err_key_not_str
      (to_asm (native_call (Label "?error") [Const err_KEY_NOT_STR; Reg RSI]))
      err_find_not_dict
      (to_asm (native_call (Label "?error") [Const err_FIND_NOT_DICT; Reg RSI]))
      err_not_heap_item
      (to_asm (native_call (Label "?error") [Const err_NOT_HEAP_ITEM; Reg RSI]))
      err_sub_format_str
      (to_asm (native_call (Label "?error") [Const err_SUB_FORMAT_STR; Reg RSI]))
  in
  match anfed with
  | AProgram (body, tag) ->
      (* $heap and $size are mock parameter names, just so that compile_fun knows our_code_starts_here takes in 2 parameters *)
      let prologue, comp_main, epilogue =
        compile_fun "?our_code_starts_here" ["$heap"; "$size"] body env tag
      in
      let heap_start =
        [ ILineComment "heap start";
          IInstrComment
            ( IMov (Sized (QWORD_PTR, Reg heap_reg), Reg RDI),
              "Load heap_reg with our argument, the heap pointer" );
          IInstrComment
            ( IAdd (Sized (QWORD_PTR, Reg heap_reg), Const 15L),
              "Align it to the nearest multiple of 16" );
          IMov (Reg scratch_reg, HexConst 0xFFFFFFFFFFFFFFF0L);
          IInstrComment
            ( IAnd (Sized (QWORD_PTR, Reg heap_reg), Reg scratch_reg),
              "by adding no more than 15 to it" ) ]
      in
      let set_heap_bottom =
        [ ILineComment "putting address of heap end at top of stack (RSP + 0)";
          IMov (Reg scratch_reg, Reg RSI);
          IMul (Reg scratch_reg, Const 8L);
          IAdd (Reg scratch_reg, Reg RDI);
          IMov (Sized (QWORD_PTR, heap_bottom), Reg scratch_reg) ]
      in
      let set_stack_bottom =
        [ ILineComment "saving the bottom of the stack";
          IMov (Reg RDI, Reg RBP);
          ICall (Label "?set_stack_bottom") ]
      in
      let main =
        prologue @ set_heap_bottom @ heap_start @ set_stack_bottom @ comp_main @ epilogue
      in
      sprintf "%s%s%s\n" prelude (to_asm main) suffix
;;

let run_if should_run f =
  if should_run then
    f
  else
    no_op_phase
;;

let run_if should_run f =
  if should_run then
    f
  else
    no_op_phase
;;

let pick_alloc_strategy (strat : alloc_strategy) =
  match strat with
  | Naive -> naive_stack_allocation
  | Register -> register_allocation
;;

let compile_to_string
    ?(no_builtins = false)
    (alloc_strat : alloc_strategy)
    (prog : sourcespan program pipeline) : string pipeline =
  prog
  |> add_err_phase well_formed is_well_formed
  |> run_if (not no_builtins) (add_phase add_natives add_native_lambdas)
  |> add_phase desugared desugar
  |> add_phase tagged tag
  |> add_phase renamed rename_and_tag
  |> add_phase anfed (fun p -> atag (anf p))
  |> add_phase locate_bindings (pick_alloc_strategy alloc_strat)
  |> add_phase result compile_prog
;;
