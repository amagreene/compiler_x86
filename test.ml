open Compile
open Runner
open OUnit2
open Pretty
open Exprs
open Errors

let t name program input expected =
  name >:: test_run ~args:[] ~std_input:input Register program name expected
;;

let tr name program input expected =
  name >:: test_run ~args:[] ~std_input:input Register program name expected
;;

let ta name program input expected =
  name >:: test_run_anf ~args:[] ~std_input:input program name expected
;;

let tgc name heap_size program input expected =
  name >:: test_run ~args:[string_of_int heap_size] ~std_input:input Register program name expected
;;

let tvg name program input expected =
  name >:: test_run_valgrind ~args:[] ~std_input:input Naive program name expected
;;

let tvgc name heap_size program input expected =
  name
  >:: test_run_valgrind
        ~args:[string_of_int heap_size]
        ~std_input:input Register program name expected
;;

let terr name program input expected =
  name >:: test_err ~args:[] ~std_input:input Register program name expected
;;

let tgcerr name heap_size program input expected =
  name >:: test_err ~args:[string_of_int heap_size] ~std_input:input Register program name expected
;;

let tanf name program expected =
  name >:: fun _ -> assert_equal expected (anf (tag program)) ~printer:string_of_aprogram
;;

let tparse name program expected =
  name
  >:: fun _ ->
  assert_equal (untagP expected) (untagP (parse_string name program)) ~printer:string_of_program
;;

let teq name actual expected = name >:: fun _ -> assert_equal expected actual ~printer:(fun s -> s)

(* let tfvs name program expected = name>:: *)
(*   (fun _ -> *)
(*     let ast = parse_string name program in *)
(*     let anfed = anf (tag ast) in *)
(*     let vars = free_vars_P anfed [] in *)
(*     let c = Stdlib.compare in *)
(*     let str_list_print strs = "[" ^ (ExtString.String.join ", " strs) ^ "]" in *)
(*     assert_equal (List.sort c vars) (List.sort c expected) ~printer:str_list_print) *)
(* ;; *)

let builtins_size = 31
(*
  4 (* arity + 0 vars + codeptr + padding *)
  * 1 (* TODO FIXME (List.length Compile.native_fun_bindings) *) *)

let pair_tests =
  [ t "tup1"
      "let t = (4, (5, 6)) in\n\
      \            begin\n\
      \              t[0] := 7;\n\
      \              t\n\
      \            end"
      "" "(7, (5, 6))";
    t "tup2"
      "let t = (4, (5, nil)) in\n\
      \            begin\n\
      \              t[1] := nil;\n\
      \              t\n\
      \            end"
      "" "(4, nil)";
    t "tup3"
      "let t = (4, (5, nil)) in\n\
      \            begin\n\
      \              t[1] := t;\n\
      \              t\n\
      \            end"
      "" "(4, <cyclic tuple 1>)";
    t "tup4" "let t = (4, 6) in\n            (t, t)" "" "((4, 6), (4, 6))" ]
;;

let oom =
  [ tgcerr "oomgc1" (6 + builtins_size) "(1, (3, 4))" "" "out of memory";
    tgc "oomgc2" (8 + builtins_size) "(1, (3, 4))" "" "(1, (3, 4))";
    tvgc "oomgc3" (8 + builtins_size) "(1, (3, 4))" "" "(1, (3, 4))";
    tgc "oomgc4" (4 + builtins_size) "(3, 4)" "" "(3, 4)";
    tgcerr "oomgc5" (9 + builtins_size) "(1, 2, 3, 4, 5, 6, 7, 8, 9, 0)" "" "out of memory";
    tvgc "oomgc_equality" (10 + builtins_size) "equal((3, 4), (4, 3))" "" "false";
    tvgc "oomgc_equality_printing" (10 + builtins_size) "equal(print((3, 4)), print((4, 3)))" ""
      "(3, 4)\n(4, 3)\nfalse";
    tgc "oomgc_fun_with_list" (12 + builtins_size) "def foo(x, y): (x, y)\n foo(3, 4)" "" "(3, 4)";
    tgc "oomgc_lambda_with_list" (11 + builtins_size)
      "let foo = (lambda (x, y): (x, y)) in foo(3, 4)" "" "(3, 4)";
    tgcerr "oomgc_lambda_with_list_fail" (5 + builtins_size)
      "let foo = (lambda (x, y): (x, y)) in foo(3, 4)" "" "out of memory";
    tgcerr "oomgc_lambda_fail" (2 + builtins_size) "let x = (lambda (z): z) in x(3)" ""
      "out of memory";
    tgc "oomgc_lambda_pass" (4 + builtins_size) "let x = (lambda (z): z) in x(3)" "" "3";
    tgc "oomgc_string" (4 + builtins_size) "~hi~" "" "~hi~";
    tgcerr "oomgc_string_err" (3 + builtins_size) "~hi~" "" "out of memory";
    tgc "oomgc_format_string" (8 + builtins_size) "let x= ~hi~ in ~<x>~" "" "~hi~";
    tgcerr "oomgc_format_string_err" (7 + builtins_size) "let x= ~hi~ in ~<x>~" "" "out of memory";
    tgc "oomgc_tuple_w_string" (16 + builtins_size) "(~hi~, ~hello~)" "" "(~hi~, ~hello~)";
    tgcerr "oomgc_tuple_w_string_err" (15 + builtins_size) "(~hi~, ~hello~)" "" "out of memory";
    tgc "oomgc_empty_dict" (4 + builtins_size) "{}" "" "{}";
    tgcerr "oomgc_empty_dict_err" (3 + builtins_size) "{}" "" "out of memory";
    tgc "oomgc_dict_w_contents" (8 + builtins_size) "{~hi~: 3}" "" "{~hi~: 3}";
    tgcerr "oomgc_dict_w_contents_err" (7 + builtins_size) "{~hi~: 3}" "" "out of memory" ]
;;

let input =
  [ tvg "bind_input" "let x = input() in x + 2" "123" "125";
    tvg "input_num" "input()" "4" "4";
    tvg "input_0" "input()" "0" "0";
    tvg "input_neg_num" "input()" "-10" "-10";
    tvg "input_true" "input()" "true" "true";
    tvg "input_false" "input()" "false" "false";
    tvg "input_big_num" "input()" "4611686018427387903" "4611686018427387903";
    terr "input_overflow_error" "input()" "4611686018427387904"
      "Integer overflow: can't use ints that are >=2^62 or <=(-2^62 - 1)";
    tvg "input_big_neg" "input()" "-4611686018427387903" "-4611686018427387903";
    terr "input_neg_overflow_error" "input()" "-4611686018427387905"
      "Integer overflow: can't use ints that are >=2^62 or <=(-2^62 - 1)";
    terr "input_bad_inputs" "input()" "hello" "Must enter 'true', 'false', or an integer";
    tvg "input_in_func"
      "def make_tuple(): let x = input() in let y = input() in (x, y)\n make_tuple()" "3\ntrue"
      "(3, true)" ]
;;

let suite_misc =
  [ (* static overflow *)
    terr "overflow1" "-4611686018427387908" "" "overflow";
    terr "overflow2" "4611686018427387908" "" "overflow";
    (* basic let *)
    t "let_x_4" "let x = 4 in x" "" "4";
    t "let_x_y" "let x = 4, y = 5 in x + y" "" "9";
    t "let_x_y_check_order" "let x = 4, y = 5 in y + x" "" "9";
    (* branch scope shouldn't bleed *)
    t "let_x_then_branch" "let x = if true: 4 else: 5 in let y = x - 10 in y" "" "-6";
    t "let_x_else_branch" "let x = if false: 4 else: 5 in let y = x - 10 in y" "" "-5";
    terr "let_x_2_then" "let x = 1 in if true: let x = 2 in x else: x" ""
      "The identifier x, defined at <let_x_2_then, 1:26-1:27>, shadows one defined at \
       <let_x_2_then, 1:4-1:5>";
    terr "let_x_2_else" "let x = 1 in if false: let x = 2 in x else: x" ""
      "The identifier x, defined at <let_x_2_else, 1:27-1:28>, shadows one defined at \
       <let_x_2_else, 1:4-1:5";
    t "let_print_x" "let x = print(4) in print(x)" "" "4\n4\n4";
    t "let_printx_printy" "let x = print(4), y = 3 in print(y)" "" "4\n3\n3";
    t "let_printx_print_result" "let x = print(4), y = print(3) in print(y)" "" "4\n3\n3\n3";
    t "let1_bind_false" "let fal = false in fal" "" "false";
    t "let1_bind_true" "let tru = true in tru" "" "true" ]
;;

let unit_test_suite = "unit_tests" >::: oom @ pair_tests @ suite_misc @ input

(* pair_tests @ input @ suite_misc *)

let suite_equal =
  "suite_equal"
  >::: [ tvg "equal_trues" "equal(true, true)" "" "true";
         tvg "equal_true_false" "equal(true, false)" "" "false";
         tvg "equal_diff_num" "equal(1, 3)" "" "false";
         tvg "equal_sam_num" "equal(2, 2)" "" "true";
         (* tuple equality *)
         tvg "equal_nils" "equal((), ())" "" "true";
         tvg "equal_nil_and_num" "equal((), 2)" "" "false";
         tvg "equal_list_1_elem" "equal((1,), (1,))" "" "true";
         tvg "equal_list_2_elem" "equal((1, 2), (1, 2))" "" "true";
         tvg "equal_list_diff_elem" "equal((1, 2), (1, 3))" "" "false";
         tvg "equal_list_with_nil" "equal((1, 2), (1, ()))" "" "false";
         tvg "equal_list_diff_size" "equal((1, 3), (1, 3, 4))" "" "false";
         tvg "equal_list_with_lists" "equal((1, (3, 4)), (1, (3, 4)))" "" "true";
         tvg "equal_list_with_diff_lists" "equal((1, (3, 5)), (1, (3, 4)))" "" "false";
         tvg "equal_cyclic_lists"
           "let t = (3, 1, 2) in let y = (t, 1, 2) in let _ = t[0] := y in equal(y, t)" "" "true";
         (* string equality *)
         t "equal_str_true" "equal(~hi~, ~hi~)" "" "true";
         t "equal_str_false" "equal(~hi~, ~hello~)" "" "false";
         t "equal_str_format" "let x = ~hi~ in equal(~<x>~, ~hi~)" "" "true";
         t "equal_str_format_wrong" "let x = ~hi~ in equal(~<x>~, ~lo~)" "" "false";
         t "equal_str_format_part" "let x = ~hi~ in equal(~hi <x>~, ~hi hi~)" "" "true";
         t "equal_str_format_part_err" "let x = ~hi~ in equal(~hi <x>~, ~hi lo~)" "" "false";
         (* dictionary equality *)
         t "equal_dict_empty" "equal({}, {})" "" "true";
         t "equal_dict_1key" "equal({~hi~: 1}, {~hi~: 1})" "" "true";
         t "equal_dict_2key" "equal({~hi~: 1, ~hello~: 2}, {~hi~: 1, ~hello~: 2})" "" "true";
         t "equal_dict_key_diff_val" "equal({~hi~: 0, ~hello~: 0}, {~hi~: 1, ~hello~: 1})" ""
           "false";
         t "equal_dict_subset1" "equal({~hi~: 0, ~hello~: 0}, {~hi~: 0})" "" "false";
         t "equal_dict_subset2" "equal({~hi~: 0, ~hello~: 0}, {~hello~: 0})" "" "false";
         t "equal_dict_misordered" "equal({~hi~: 0, ~hello~: 0}, {~hello~: 0, ~hi~: 0})" "" "true"
       ]
;;

let suite_print =
  "suite_print"
  >::: [ t "print_num" "print(5)" "" "5\n5";
         t "print_true" "print(true)" "" "true\ntrue";
         t "print_false" "print(false)" "" "false\nfalse";
         t "print_with_if" "print(if 3 < 4: 3 else: false)" "" "3\n3";
         t "print_nil" "print(nil)" "" "nil\nnil";
         t "print_empty_list" "print(())" "" "()\n()";
         t "print_1_elem_list" "print((4,))" "" "(4,)\n(4,)";
         t "print_2_elem_list" "(4, 2)" "" "(4, 2)";
         t "print_many_elem" "print((0, 1, 1, 2, 3, 5, 8))" ""
           "(0, 1, 1, 2, 3, 5, 8)\n(0, 1, 1, 2, 3, 5, 8)";
         t "print_sub_lists" "print((0, (1, 1), ((2, 3), 5, (8,))))" ""
           "(0, (1, 1), ((2, 3), 5, (8,)))\n(0, (1, 1), ((2, 3), 5, (8,)))";
         t "print_sub_lists_diff_types" "print((-50, (true, 20, nil), 3))" ""
           "(-50, (true, 20, nil), 3)\n(-50, (true, 20, nil), 3)";
         t "print_falses" "print((false, (false,)))" "" "(false, (false,))\n(false, (false,))";
         t "print_lambda"
           "let x = 10 in\nlet y = 12 in\nlet f = (lambda(z): x + y + z) in\nprint(f)" ""
           "<function: arity 1, free vars 2>\n<function: arity 1, free vars 2>" ]
;;

let suite_lambda =
  "suite_lambda"
  >::: [ tvg "lambda_identity" "let identity = (lambda (x): x) in identity(3)" "" "3";
         tvg "lambda_tuple_arg" "(lambda (x): x[3])((1, 2, 3, 4))" "" "4";
         tvg "decl_identity" "def identity(x): x\n identity(3)" "" "3";
         tvg "lambda_two_arg1" "let first = (lambda (x, y): x) in first(3, 4)" "" "3";
         tvg "lambda_two_arg2" "let second = (lambda (x, y): y) in second(3, 4)" "" "4";
         tvg "lambda_three_arg1" "let first = (lambda (x, y, z): x) in first(3, 4, 5)" "" "3";
         tvg "lambda_three_arg2" "let second = (lambda (x, y, z): y) in second(3, 4, 5)" "" "4";
         tvg "lambda_three_arg3" "let third = (lambda (x, y, z): z) in third(3, 4, 5)" "" "5";
         tvg "lambda_subtraction" "def subtraction(x, y): x - y\n subtraction(3, 5)" "" "-2";
         tvg "lambda_recursion"
           "let rec countdown = (lambda (t): if t == 0: 0 else: countdown(print(t - 1))) in \
            countdown(5)"
           "" "4\n3\n2\n1\n0\n0";
         tvg "decl_basic" "def foo(x): x\n foo(3)" "" "3";
         tvg "fxn_calls_fxn" "def foo(x): x\n def bar(y): foo(y)\n bar(3)" "" "3";
         tvg "complex_lambda" "let foo = (lambda (x): (lambda (y): x)) in foo(5)(17)" "" "5";
         tvg "call_nested_lambda1"
           "let z = 3, foo = \n\
           \    (lambda (x, y): \n\
           \        (lambda (a): a + z)(x)\n\
           \    ) in \n\
           \     foo(2, 4)"
           "" "5";
         tvg "call_nested_lambda2" "let foo = (lambda (x): (lambda (z): z)(x)), z = 3 in foo(2)" ""
           "2";
         (* main calls decl which gets lambda *)
         tvg "given_test" "def foo(w, x, y, z): (lambda (a): a + x + z)\n foo(1, 2, 3, 4)(5)" ""
           "11";
         tvg "given_test_lambda_version"
           "let foo = (lambda (w, x, y, z): (lambda (a): let temp1 = a + x in temp1 + z)) in let \
            temp2 = foo(1, 2, 3, 4) in temp2(5)"
           "" "11";
         tvg "lambda_recursive"
           "let rec fac = (lambda (n): if n < 1: 1 else: n * fac(n - 1)) in fac(5)" "" "120";
         tvg "lambda_bblank" "let bblank_lambda = (lambda (_): 3) in bblank_lambda(3)" "" "3";
         (* bblank behavior in function args *)
         tvg "decl_with_blank1" "def foo(_): print(1)\n foo(nil)" "" "1\n1";
         tvg "decl_with_blank2" "def foo(x, _, z): x + z\n foo(3, 4, 5)" "" "8";
         terr "decl_with_blank_error" "def foo(x, _, z): x + z\n foo(3, 5)" ""
           "The function called at <decl_with_blank_error, 2:1-2:10> expected an arity of 3, but \
            received 2 arguments";
         (* btuple behavior in function args *)
         tvg "lambda_btuple" "let foo = (lambda (((x, y), z)): x - y + z) in foo(((1, 2), 3))" ""
           "2";
         tvg "lambda_btuple_bblank" "let foo = (lambda (((x, _), z)): x - z) in foo(((1, 2), 3))" ""
           "-2";
         (* test that tuple evaluation order is left to right *)
         tvg "tuple_eval_order" "(print(1), print(2), print(3))" "" "1\n2\n3\n(1, 2, 3)";
         tvg "lambda_with_input" "let x = (lambda (y): y + input()) in x(3)" "4" "7";
         tvg "lambda_with_equal" "let z = (lambda (x, y): equal(x, y)) in z((1, 2), (2, 3))" ""
           "false";
         (* calling a non-closure *)
         terr "call_tuple_as_fxn" "let toop = (100, 50) in toop(false)" ""
           "tried to call a non-closure value: (100, 50)";
         terr "call_bool_as_fxn" "let bool = false in bool(1)" ""
           "tried to call a non-closure value: false";
         terr "call_int_as_fxn" "let num = 5 in num(1)" "" "tried to call a non-closure value: 5";
         (* lambdas with duplicate arg names *)
         terr "lambda_dup_args1" "(lambda(y, y, z): y)(2, 3, 1)" ""
           "The identifier y, redefined at <lambda_dup_args1, 1:11-1:12>, duplicates one at \
            <lambda_dup_args1, 1:8-1:9>";
         terr "lambda_dup_args2" "(lambda(y, y, z, z): y)(2, 3, 1)" ""
           "The identifier y, redefined at <lambda_dup_args2, 1:11-1:12>, duplicates one at \
            <lambda_dup_args2, 1:8-1:9>\n\
            The identifier z, redefined at <lambda_dup_args2, 1:17-1:18>, duplicates one at \
            <lambda_dup_args2, 1:14-1:15>";
         (* lambda shadowing behavior *)
         terr "lambda_dup_names" "let foo = (lambda (a, b): a), foo = (lambda (a): 5) in foo" ""
           "The identifier foo, redefined at <lambda_dup_names, 1:30-1:33>, duplicates one at \
            <lambda_dup_names, 1:4-1:7>";
         terr "lambda_dup_names_nested"
           "let foo = (lambda (a, b): a) in let foo = (lambda (a): 5) in foo(nil)" ""
           "The identifier foo, defined at <lambda_dup_names_nested, 1:36-1:39>, shadows one \
            defined at <lambda_dup_names_nested, 1:4-1:7>";
         terr "lambda_dup_names_rec"
           "let rec foo = (lambda (a, b): a) in let rec foo = (lambda (a): 5) in foo" ""
           "The identifier foo, defined at <lambda_dup_names_rec, 1:44-1:47>, shadows one defined \
            at <lambda_dup_names_rec, 1:8-1:11>";
         terr "lambda_dup_names_nested_rec"
           "let foo = (lambda (a, b): a) in let rec foo = (lambda (a): 5) in foo(nil)" ""
           "The identifier foo, defined at <lambda_dup_names_nested_rec, 1:40-1:43>, shadows one \
            defined at <lambda_dup_names_nested_rec, 1:4-1:7>";
         (* calling undefined function *)
         terr "call_undefined_func" "foo(5)" ""
           "The identifier foo, used at <call_undefined_func, 1:0-1:3>, is not in scope";
         (* lambda has undefined free var *)
         terr "lambda_undef_free_var1" "let foo = (lambda(y): y + x) in foo(9)" ""
           "The identifier x, used at <lambda_undef_free_var1, 1:26-1:27>, is not in scope";
         terr "lambda_undef_free_var2" "let x = 5 in let foo = (lambda(y): y + x + z) in foo(9)" ""
           "The identifier z, used at <lambda_undef_free_var2, 1:43-1:44>, is not in scope" ]
;;

let suite_tuple =
  "suite_tuple"
  >::: [ (* Making tuples test*)
         tvg "maketuple_2elem" "(1, 2)" "" "(1, 2)";
         tvg "maketuple_1elem" "(1,)" "" "(1,)";
         tvg "maketuple_nil" "()" "" "()";
         tvg "maketuple_sublists" "(1, (true, false))" "" "(1, (true, false))";
         tvg "tuple_of_lambda" "((lambda (x): x - 1), (lambda (x): x + 1))[1](3)" "" "4";
         (* Tuples with existing prim1s*)
         t "is_bool_nil_case" "isbool(nil)" "" "false";
         t "is_bool_list" "isbool((1,))" "" "false";
         t "is_num_nil_case" "isnum(nil)" "" "false";
         t "is_num_list" "isnum((1,))" "" "false";
         (* is tuple *)
         t "istuple_number" "istuple(4)" "" "false";
         t "istuple_true" "istuple(true)" "" "false";
         t "istuple_false" "istuple(false)" "" "false";
         t "istuple_lambda" "istuple((lambda(x): x))" "" "false";
         t "istuple_sub_expr" "istuple(3 == 5)" "" "false";
         t "istuple_basic_list" "istuple((4, 2))" "" "true";
         t "istuple_empty_list" "istuple(())" "" "true";
         t "istuple_nil_case" "istuple(nil)" "" "true";
         t "istuple_list_with_sub_lists" "istuple((true, nil, (4, 2, 1)))" "" "true";
         (* valid index tuple *)
         t "index_tuple_index1" "(4, 2)[1]" "" "2";
         t "index_tuple_index0" "(4, 2)[0]" "" "4";
         t "index_tuple_index0_list1elem" "(4,)[0]" "" "4";
         t "index_tuple_index0_sublists" "(1, (2, 3))[0]" "" "1";
         t "index_tuple_index1index0" "(true, (2, 3))[1][0]" "" "2";
         t "index_tuple_index1index1" "(1, (2, 3)) [1][1]" "" "3";
         t "index_tuple_many_indexes" "(1, (2, (3, 4, 5, 6), 7))[1][1][2]" "" "5";
         (* invalid index tuple *)
         terr "err_get_idx_too_small_basic" "(4, 2)[-1]" "" "index too small to get, got -1";
         terr "err_get_idx_too_small_1elem" "(4,)[-1]" "" "index too small to get, got -1";
         terr "err_get_idx_too_small_empty" "()[-1]" "" "index too small to get, got -1";
         terr "err_get_idx_too_big_basic" "(4, 2)[4]" "" "index too large to get, got 4";
         terr "err_get_idx_too_big_1elem" "(4,)[1]" "" "index too large to get, got 1";
         terr "err_get_idx_too_big_nil" "()[0]" "" "index too large to get, got 0";
         terr "err_get_idx_nil_tuple" "nil[0]" "" "access component of nil";
         terr "err_get_idx_nil_idx" "()[nil]" "" "expected numeric index, got nil";
         terr "err_get_idx_bool_true" "(4,)[true]" "" "expected numeric index, got true";
         terr "err_get_idx_bool_false" "(4,)[false]" "" "expected numeric index, got false";
         terr "err_set_idx_too_small_basic" "(4, 2)[-1] := 1" "" "index too small to set, got -1";
         terr "err_set_idx_too_small_1elem" "(4,)[-5] := 6 " "" "index too small to set, got -5";
         terr "err_set_idx_too_small_empty" "()[-1] := 5" "" "index too small to set, got -1";
         terr "err_set_idx_too_big_basic" "(4, 2)[4] := 20" "" "index too large to set, got 4";
         terr "err_set_idx_too_big_1elem" "(4,)[1] := 9" "" "index too large to set, got 1";
         terr "err_set_idx_too_big_nil" "()[0] := 3" "" "index too large to set, got 0";
         terr "err_set_idx_nil_tuple" "nil[0] := 2" "" "access component of nil";
         terr "err_set_idx_nil_idx" "()[nil] := 10" "" "expected numeric index, got nil";
         terr "err_set_idx_bool_true" "(4,)[true] := 1" "" "expected numeric index, got true";
         terr "err_set_idx_bool_false" "(4,)[false] := 1" "" "expected numeric index, got false";
         terr "idx_tuple_with_tuple" "(1, 2, 3)[(3, 4)]" ""
           "Error: expected numeric index, got (3, 4)";
         terr "idx_tuple_with_lambda" "(1, 2, 3)[(lambda (x): 5)]" ""
           "Error: expected numeric index, got <function: arity 1, free vars 0>";
         (* tuple mutation *)
         t "settuple_1index" "let three = (0, 0, 0) in let three1 = three[0] := 1 in three" ""
           "(1, 0, 0)";
         t "settuple_return_index" "let three = (0, 0, 0) in let three1 = three[0] := 1 in three1"
           "" "1";
         t "settuple_3index"
           "let three  = (0, 0, 0) in\n\
           \      let three1 = three[0] := 1 in\n\
           \      let three2 = three[1] := 2 in\n\
           \      let three3 = three[2] := 3 in \n\
           \      three"
           "" "(1, 2, 3)";
         (* TODO: FIX ME*)
         t "settuple_3index_returnindex0"
           "let three  = (0, 0, 0) in\n\
           \      let three1 = three[0] := 1 in\n\
           \      let three2 = three[1] := 2 in\n\
           \      let three3 = three[2] := 3 in \n\
           \      three1"
           "" "1";
         t "settuple_3index_returnindex1"
           "let three  = (0, 0, 0) in\n\
           \      let three1 = three[0] := 1 in\n\
           \      let three2 = three[1] := 2 in\n\
           \      let three3 = three[2] := 3 in \n\
           \      three[1]"
           "" "2";
         t "settuple_3index_returnindex2"
           "let three  = (0, 0, 0) in\n\
           \      let three1 = three[0] := 1 in\n\
           \      let three2 = three[1] := 2 in\n\
           \      let three3 = three[2] := 3 in \n\
           \      three[2]"
           "" "3";
         (* FIXME: broken *)
         t "settuple_access_sublists"
           "let three  = (0, 0, (1, 2)) in\n\
           \      let three3 = three[2][1] := (3, 4) in \n\
           \      three"
           "" "(0, 0, (1, (3, 4)))";
         t "settuple_remove_sublists"
           "let three  = (0, 0, (1, 2)) in \n let three3 = three[2] := true in \n three" ""
           "(0, 0, true)";
         (* Destructuring tuples tests *)
         t "destructuring_0elem" "let (x, y) = (2, 3) in x" "" "2";
         t "destructuring_1elem" "let (x, y) = (2, 3) in y" "" "3";
         t "destructuring_mult_destructs_0elem" "let t = (2, 3) in let (x, y) = t in x" "" "2";
         t "destructuring_mult_destructs_1elem" "let t = (2, 3) in let (x, y) = t in y" "" "3";
         t "desturcturing_3elems" "let t = (1, (2, 3), 4) in let (x, y, z) = t in x" "" "1";
         t "desturcturing_sublists" "let t = (1, (2, 3), 4) in let (x, y, z) = t in z" "" "4";
         t "desturcturing_to_list" "let t = (1, (2, 3), 4) in let (x, y, z) = t in y" "" "(2, 3)";
         t "desturcturing_sublists_basecase" "let t = (1, ((2, 3), 4)) in let (x, (y, z)) = t in x"
           "" "1";
         t "destructuring_op_on_subexpr"
           "let t = (3, ((4, true), 5)) in let (x, (y, z)) = t in x + y[0] + z" "" "12";
         t "destructuring_func_args_basic" "def addpairs((x1, y1)): x1 + y1\n addpairs((1, 2))" ""
           "3";
         t "destructuring_func_args_multiple"
           "def addpairs((x1, y1), (x2, y2)): x1 + y1 + x2 + y2\n addpairs((1, 2), (3, 4))" "" "10";
         t "destructuring_mult_destrc_input_outputs"
           "def addpairs((x1, y1), (x2, y2)): x1 + x2 + y1 + y2\n\
           \ let w = (1, 2) in let v = (3, 4) in addpairs(w, v)"
           "" "10";
         terr "unpack_too_few" "let (x, y) = (10, 9, 8) in y" ""
           "number of values to unpack does not match size of tuple";
         terr "unpack_too_many" "let (x, y, z) = (10, 9) in y" ""
           "number of values to unpack does not match size of tuple";
         t "nested_unpack" "let ((a, b), c, d) = ((1, 2), 3, 4) in b" "" "2";
         (* passing in tuples as func param *)
         t "tuple_is_arg1" "def get_first(y): y[0]\n get_first((1, 2))" "" "1";
         t "tuple_is_arg2" "def get_second(y): y[1]\n get_second((1, 2))" "" "2";
         t "tuple_is_arg3" "(lambda (x, y): (x[0], y[0]))((1, 2), (3, 4, 5))" "" "(1, 3)";
         t "tuple_is_return_Value" "def make_tuple(x, y): (x, y)\n make_tuple(2, 3)" "" "(2, 3)";
         (* tuple equality *)
         t "basic_tuple_equal1" "equal((1, 2), (2, 3))" "" "false";
         t "basic_tuple_equal2" "equal((1, 2), (1, 2))" "" "true";
         t "tuple_eq_simple1" "equal((), ())" "" "true";
         t "tuple_eq_simple2" "equal(nil, ())" "" "false";
         t "tuple_eq_simple3" "equal(nil, nil)" "" "true";
         t "tuple_eq_simple4" "equal((1,), (1,))" "" "true";
         t "tuple_eq_diff_length1" "equal((3, 4), (5,))" "" "false";
         t "tuple_eq_diff_length2" "equal((3, 4), (5, 6, 7))" "" "false";
         t "tuple_eq_subset1" "equal((1,), (1, 2))" "" "false";
         t "tuple_eq_subset2" "equal((1, 2, 3, 4), (1, 2, 3))" "" "false";
         t "tuple_eq_cycle"
           "let x = (1, nil) in let y = (1, 1, nil) in x[1] := x; y[2] := y; equal(x, y)" "" "false";
         (* test that tuple evaluation order is left to right *)
         t "tuple_eval_order" "(print(1), print(2), print(3))" "" "1\n2\n3\n(1, 2, 3)";
         (* length of tuple *)
         t "length_tuple0" "length(())" "" "0";
         t "length_tuple1" "length((1,))" "" "1";
         t "length_tuple5" "length((1, 2, 3, 4, 5))" "" "5" ]
;;

(* Only about half of these tests work with garbage collection *)
let suite_gc =
  "suite_check_type"
  >::: [ tgc "gc_lam1" (10 + builtins_size)
           "let f = (lambda: (1, 2)) in\n\
           \       begin\n\
           \         f();\n\
           \         f();\n\
           \         f();\n\
           \         f()\n\
           \       end"
           "" "(1, 2)";
         tgc "deleting_basic_tuple" (30 + builtins_size)
           "def bar(): let x = (1, 2) in (3, 4)\n bar()" "" "(3, 4)";
         tgc "deleting_more_complex_tuple" (30 + builtins_size)
           "def bar(): let y = (1, (2, 3)) in (4, 5)\n let x = bar() in let y = 3 + 1 in x" ""
           "(4, 5)";
         tgc "deleting_many_tuples" (30 + builtins_size)
           "def bar(): let x = (1, (2, 3)) in let y = (4, (5, 6)) in (3, 4) \n\
           \ let y = bar() in let z = (4, 5) in y"
           "" "(3, 4)";
         tgcerr "deleting_many_tuples_oom" (20 + builtins_size)
           "def bar(): let x = (1, (2, 3)) in let y = (4, (5, 6)) in (3, 4) \n\
           \ let y = bar() in let z = (4, 5) in y"
           "" "out of memory";
         tgc "deleting_stuff_nested_tuple" 40
           "def bar(x, y): let tuple = (1, ((2, 3), 4)) in let diff_tuple = (100, 200) in 7 \n\
           \ let z = bar(2, 3) in let d = z + 30 in d"
           "" "37";
         tgc "deleting_stuff_decls" (20 + builtins_size)
           "let x = (4, 5) in let foo = (lambda(y): let index_1 = x[1] in let z = (index_1, y) in \
            z) in let d = foo(3) in d"
           "" "(5, 3)";
         tgc "gc_nested_tuples" 30
           "let add_1 = (lambda (x): x + 1) in let apply = (lambda (f, x): f(x)) in add_1(3)" "" "4";
         tgc "small_space" (20 + builtins_size)
           "let foo = (lambda (x): 3) in let bar = (lambda(c): 3) in let y = bar(3) in (3, 4, 5)" ""
           "(3, 4, 5)";
         tgc "small_space_no_work" 30
           "let foo = (lambda (x): 3) in let bar = (lambda(c): let z = (300, 5) in 3) in let y = \
            bar(3) in (2, 3)"
           "" "(2, 3)";
         tgc "small_space_no_work_2" 30
           "let foo = (lambda (x): 3) in let bar = (lambda(c, g, h): let y = (100, 333) in y) in \
            let y = bar(3, 4, 5) in (2, 3)"
           "" "(2, 3)";
         tgc "small_space_2" 30
           "def foo(): 3\n def bar(): let y = (2, 4) in 3\n let y = bar() in (3, 4, 5)" ""
           "(3, 4, 5)";
         tgc "gc_nested_lambda" (20 + builtins_size)
           "let z = (4, 5), foo = \n\
           \    (lambda (x, y): \n\
           \        (lambda (a): a + z[1])(x)\n\
           \    ) in \n\
           \     let y = foo(2, 4) in let tuple = (1, 2, 3) in y"
           "" "7";
         tgc "lambda_inside_tuple" (20 + builtins_size)
           "let t = (1, 2) in let nested_tuple_func = (lambda: let z = (1, (lambda (x): t), 3) in \
            z[1](2)) in nested_tuple_func()"
           "" "(1, 2)";
         tgc "gc_with_natives" 30
           "let foo = (lambda (x): 3) in let bar = (lambda(c, g, h): let y = (100, 333) in let z = \
            equal(y, (4, 5) in z) in let y = bar(3, 4, 5) in (2, 3)"
           "" "(2, 3)" ]
;;

let suite_check_type =
  "suite_check_type"
  >::: [ (* isnum *)
         t "isnum_number" "isnum(5)" "" "true";
         t "isnum_false" "isnum(false)" "" "false";
         t "isnum_true" "isnum(true)" "" "false";
         t "isnum_expr" "isnum((4 == 4))" "" "false";
         t "isnum_complex_expr" "isnum(if true: 3 else: false)" "" "true";
         t "isnum_lambda" "isnum((lambda (x): x))" "" "false";
         t "isnum_nil" "isnum(nil)" "" "false";
         (* isbool *)
         t "isbool_number" "isbool(6)" "" "false";
         t "isbool_true" "isbool(true)" "" "true";
         t "isbool_false" "isbool(false)" "" "true";
         t "isbool_expr_true" "isbool(3 >= 4)" "" "true";
         t "isbool_expr_false" "isbool(4 + 9)" "" "false";
         t "isbool_big_expr_true" "isbool(if true: true else: false)" "" "true";
         t "isbool_big_expr_false" "isbool(if true: 3 else: 4)" "" "false";
         t "isbool_nil" "isbool(nil)" "" "false";
         t "isbool_lambda" "isbool((lambda (x): x))" "" "false";
         (* istuple *)
         t "istuple_number" "istuple(4)" "" "false";
         t "istuple_true" "istuple(true)" "" "false";
         t "istuple_false" "istuple(false)" "" "false";
         t "istuple_lambda" "istuple((lambda(x): x))" "" "false";
         t "istuple_sub_expr" "istuple(3 == 5)" "" "false";
         t "istuple_basic_list" "istuple((4, 2))" "" "true";
         t "istuple_empty_list" "istuple(())" "" "true";
         t "istuple_nil_case" "istuple(nil)" "" "true";
         t "istuple_list_with_sub_lists" "istuple((true, nil, (4, 2, 1)))" "" "true";
         (* isnil *)
         t "isnil_true" "isnil(nil)" "" "true";
         t "isnil_false" "isnil((1, 2))" "" "false";
         (* isdict *)
         t "isdict_num" "isdict(4)" "" "false";
         t "isdict_true" "isdict(true)" "" "false";
         t "isdict_false" "isdict(false)" "" "false";
         t "isdict_lambda" "isdict((lambda(x): x))" "" "false";
         t "isdict_sub_expr" "isdict(3 == 5)" "" "false";
         t "isdict_list" "isdict((4, 2))" "" "false";
         t "isdict_nil" "isdict(nil)" "" "false";
         t "isdict_emptydict" "isdict({})" "" "true";
         t "isdict_nonempty" "isdict({~hi~: 3, ~hello~: 7})" "" "true";
         (* isstring *)
         t "isstring_number" "isstring(4)" "" "false";
         t "isstring_true" "isstring(true)" "" "false";
         t "isstring_false" "isstring(false)" "" "false";
         t "isstring_lambda" "isstring((lambda(x): x))" "" "false";
         t "isstring_sub_expr" "isstring(3 == 5)" "" "false";
         t "isstring_basic_list" "isstring((4, 2))" "" "false";
         t "isstring_empty_list" "isstring(())" "" "false";
         t "istring_emptydict" "isstring({})" "" "false";
         t "isstring_nonempty" "isstring({~hi~: 3, ~hello~: 7})" "" "false";
         t "isstring_emptystring" "isstring(~~)" "" "true";
         t "isstring_string" "isstring(~hiealdkj~)" "" "true" ]
;;

let suite_string =
  "suite_string"
  >::: [ (* tparse "print_str" "~hello~"
           (Program
              ( [],
                EString
                  ( [ EChar ('h', dummy_span);
                      EChar ('e', dummy_span);
                      EChar ('l', dummy_span);
                      EChar ('l', dummy_span);
                      EChar ('o', dummy_span) ],
                    dummy_span ),
                dummy_span ) );
        tparse "print_var" "~hi <x>~"
        (Program
            ( [],
              EString
                ( [ EChar ('h', dummy_span);
                    EChar ('i', dummy_span);
                    EChar (' ', dummy_span);
                    EId ("x", dummy_span) ],
                  dummy_span ),
              dummy_span ) ); *)
         t "length_str" "length(~hi~)" "" "2";
         t "length_empty" "length(~~)" "" "0";
         t "length_w_var" "let y = ~hola~ in let x = ~hi <y>~ in length(~privet <x> ciao~)" "" "19";
         (* printing strings *)
         t "print_string" "~hello world~" "" "~hello world~";
         t "print_string_in_tuple" "(~hello world~,)" "" "(~hello world~,)";
         t "print_num" "~123409~" "" "~123409~";
         t "print_long_string" "~hi my name is maya and i like pie wowowowowoowowowowowowowowow~" ""
           "~hi my name is maya and i like pie wowowowowoowowowowowowowowow~";
         (* format strings *)
         t "print_var_basic" "let x = ~hi~ in ~<x>~" "" "~hi~";
         t "print_var" "let y = ~hola~ in let x = ~hi <y>~ in ~privet <x> ciao~" ""
           "~privet hi hola ciao~";
         t "print_var_more_complex" "let x = ~hi~ in ~privet <x> ciao~" "" "~privet hi ciao~";
         t "print_var_complex" "let y = ~hola~ in let x = ~hi <y>~ in ~privet <x> ciao~" ""
           "~privet hi hola ciao~";
         t "equal_str_true_w_var" "let x = ~hi~ in equal(~hi~, ~<x>~)" "" "true";
         t "equal_str_false_w_var" "let x = ~hello~ in equal(~hi~, ~<x>~)" "" "false";
         terr "str_only_char" "let x = (1, 2) in ~<x>~" "" "cannot interpolate non-string in format string, got (1, 2)";
         t "str_only_char_valid" "let x = toString((1, 2)) in ~I have the list <x>~" "" "~I have the list (1, 2)~";
         terr "embedded_format_str" "let x = ~3~ in let y = ~hello <<x>>~ in ~world <y>~" "" "Parse error at line 1, col 36: token `~hello <<x>>~`";
         (* toString *)
         t "tostring_int" "toString(4)" "" "~4~";
         t "tostring_true" "toString(true)" "" "~true~";
         t "tostring_false" "toString(false)" "" "~false~";
         t "tostring_nil" "toString(nil)" "" "~nil~";
         t "tostring_tup0" "toString(())" "" "~()~";
         t "tostring_tup1" "toString((1,))" "" "~(1,)~";
         t "tostring_tup2" "toString((1, 2))" "" "~(1, 2)~";
         t "tostring_string" "toString(~hello~)" "" "~hello~";
         (* string concatenation *)
         t "concat_two" "~hello ~ @ ~world~" "" "~hello world~";
         t "concat_empty1" "~world~ @ ~~" "" "~world~";
         t "concat_empty2" "~~ @ ~world~" "" "~world~";
         t "concat_multiple" "~my name ~ @ ~is~ @ ~ amanda~ @ ~ hiiiiii~" ""
           "~my name is amanda hiiiiii~";
         terr "concat_multiple_err" "~hello ~ @ ~world ~ @ nil @ ~ hiiiiii~" ""
           "cannot concatenate non-string nil";
         terr "concat_type_error1" "true @ ~meow~" "" "cannot concatenate non-string true";
         terr "concat_type_error2" "~true~ @ 3" "" "cannot concatenate non-string 3";
         terr "concat_type_error3" "(1, 2, 3) @ ~3~" "" "cannot concatenate non-string (1, 2, 3)";
         terr "concat_str_dict_error" "~meow~ @ {}" "" "cannot concatenate non-string {}";
         (* strings in tuple / lambda / ifs*)
         t "str_in_tuple" "let x = (~hi~, ~hello~) in x[1]" "" "~hello~";
         t "str_in_lambda" "let x = (lambda(y): y @ ~ world~) in x(~hello~)" "" "~hello world~";
         terr "str_in_lambda_err" "let x = (lambda(y): y @ ~ world~) in x(2)" ""
           "cannot concatenate non-string 2";
         t "str_in_lambda_and_tuple"
           "let z = ~ hello~ in let x = (lambda(y): (y, z)) in x(~hi~)[0] @ x(~hi~)[1]" ""
           "~hi hello~";
         t "str_in_if_str"
           "let z = ~ hello~ in let x = (lambda(y): if (isstring(y)): y @ z else: y + z) in x(~hi~)"
           "" "~hi hello~";
         terr "str_in_if_num"
           "let z = ~ hello~ in let x = (lambda(y): if (isstring(y)): y @ z else: y + z) in x(3)" ""
           "arithmetic expected a number, got ~ hello~" ]
;;

let suite_dict =
  "suite_dict"
  >::: [ (* creating a dictionary *)
         terr "invalid_dict" "{~hi~: 3, ~hi~: 5}" ""
           "dictionary contains duplicate keys of value: ~hi~";
         terr "invalid_dict_bad_key" "{3: 5, 7: ~hello~}" ""
           "dictionary keys must be strings, got key 3";
         t "dict_empty" "{}" "" "{}";
         t "dict_len_2" "{~hi~: 3, ~hello~: 4}" "" "{~hi~: 3, ~hello~: 4}";
         t "dict_len_4" "{~hi~: 3, ~hello~: 4, ~bye~: 5, ~goodbye~: 1000}" ""
           "{~hi~: 3, ~hello~: 4, ~bye~: 5, ~goodbye~: 1000}";
         t "dict_len_7"
           "{~hi~: 3, ~hello~: 4, ~bye~: 5, ~goodbye~: 1000, ~adios~: 123, ~hola~: 232, ~nihao~: \
            -5}"
           ""
           "{~hi~: 3, ~hello~: 4, ~bye~: 5, ~goodbye~: 1000, ~adios~: 123, ~hola~: 232, ~nihao~: \
            -5}";
         (* length of dictionary *)
         t "length_dict_basic" "let x = {~hi~: 3, ~hello~: 4} in length(x)" "" "2";
         t "length_empty_dict" "let x = {} in length(x)" "" "0";
         t "length_append_dict1"
           "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~bye~] := 3 in length(x)" "" "3";
         t "length_append_dict2"
           "let x = {~hi~: 3, ~hello~: 4} in let _ = x[~bye~] := 3 in let _ = x[~adios~] := 124 in \
            length(x)"
           "" "4";
         (* using keys to access dictionary values *)
         t "get_val_in_dict" "let x = {~hi~: 3, ~hello~: 4} in x[~hi~]" "" "3";
         terr "err_key_missing" "let x = {~hi~: 3, ~hello~: 4} in x[~bye~]" ""
           "key missing in dictionary, got key: ~bye~";
         terr "err_key_invalid" "let x = {~hi~: 3, ~hello~: 4} in x[123]" ""
           "index for accessing a dictionary value not a string. Got: 123";
         t "dict_key_format_str" "let y = ~hi~ in let x = {~<y>~: 3, ~hello~: 4} in x" ""
           "{~hi~: 3, ~hello~: 4}";
         (* mutate dictionary *)
         t "setdict_0key" "let x = {~hi~: 3, ~hello~: 4} in x[~hi~] := 1; x" ""
           "{~hi~: 1, ~hello~: 4}";
         t "setdict_return_val0"
           "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~hi~] := 1 in value0" "" "1";
         t "setdict_1key" "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~hello~] := 1 in x" ""
           "{~hi~: 3, ~hello~: 1}";
         t "setdict_return_val"
           "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~hello~] := 1 in value0" "" "1";
         t "setdict_appendkey"
           "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~bye~] := 3 in value0" "" "3";
         t "setdict_appendkey_printdict"
           "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~bye~] := 3 in x" ""
           "{~hi~: 3, ~hello~: 4, ~bye~: 3}";
         t "setdict_append2"
           "let x = {~hi~: 3, ~hello~: 4} in let _ = x[~bye~] := 3 in let _ = x[~adios~] := 124 in \
            x"
           "" "{~hi~: 3, ~hello~: 4, ~bye~: 3, ~adios~: 124}";
         t "setdict_equal"
           "let x = {~hi~: 3, ~hello~: 4} in let value0 = x[~bye~] := 3 in let y = {~hi~: 3, \
            ~hello~: 4, ~bye~: 3} in equal(y, x)"
           "" "true";
         (* getting dict keys *)
         t "keys0" "keys({})" "" "()";
         t "keys1" "keys({~hi~: 3, ~hello~: 2})" "" "(~hi~, ~hello~)";
         t "keys2" "let x = {~hi~: 3, ~hello~: 4} in let _ = x[~bye~] := 3 in keys(x)" ""
           "(~hi~, ~hello~, ~bye~)";
         t "keys3"
           "let x = {~hi~: 3, ~hello~: 4} in let _ = x[~bye~] := 3 in let _ = x[~adios~] := 124 in \
            keys(x)"
           "" "(~hi~, ~hello~, ~bye~, ~adios~)";
         (* dict with tuples / dict / lambdas / ifs *)
         t "dict_in_tuple" "let x = ({~hi~: 3}, {~hello~: 4}) in x[0][~hi~]" "" "3";
         t "dict_in_lambda" "let x = (lambda(y): keys(y)) in x({~hello~: {~hi~: 4}})" ""
           "(~hello~,)";
         terr "dict_in_lambda_err" "let x = (lambda(y): keys(y)) in x(~hello~)" ""
           "expected a dictionary, got ~hello~";
         t "dict_in_lambda_and_tuple"
           "let z = ~ hello~ in let x = (lambda(y): {y: z}) in x(~hi~)[~hi~]" "" "~ hello~";
         terr "dict_in_lambda_and_tuple_err"
           "let z = ~ hello~ in let x = (lambda(y): {y: z}) in x(3)[~hi~]" ""
           "dictionary keys must be strings, got key 3";
         t "dict_in_if"
           "let z = ~ hello~ in let x = (lambda(y): if (isdict(y)): keys(y) else: y + z) in \
            x({~hi~: 3})"
           "" "(~hi~,)";
         terr "dict_in_if_num"
           "let z = ~ hello~ in let x = (lambda(y): if (isdict(y)): keys(y) else: y + z) in x(3)" ""
           "arithmetic expected a number, got ~ hello~" ]
;;

let suite_prim1 =
  "suite_prim1"
  >::: [ (* add1 *)
         t "add1_basic" "add1(41)" "" "42";
         terr "add1_error_true" "add1(true)" "" "Error: arithmetic expected a number, got true";
         terr "add1_error_false" "add1(false)" "" "Error: arithmetic expected a number, got false";
         terr "add1_overflow_error" "add1(4611686018427387903)" ""
           "Integer overflow, got 4611686018427387903";
         (* sub 1 *)
         t "sub1_basic" "sub1(41)" "" "40";
         terr "sub1_error_true" "sub1(true)" "" "Error: arithmetic expected a number, got true";
         terr "sub1_error_false" "sub1(false)" "" "Error: arithmetic expected a number, got false";
         terr "sub1_error_overflow" "sub1(-4611686018427387904)" ""
           "Integer overflow, got -4611686018427387904";
         (* not *)
         t "not_true" "!(true)" "" "false";
         t "not_false" "!(false)" "" "true";
         t "not_double_false" "!(!(false))" "" "false";
         t "not_double_true" "!(!(true))" "" "true";
         terr "not_error_number" "!(100)" "" "Error: logic expected a boolean, got 100" ]
;;

let suite_prim2 =
  "suite_prim2"
  >::: [ (* plus *)
         t "add_2_3" "2 + 3" "" "5";
         terr "add_2_false_error" "2 + false" "" "Error: arithmetic expected a number, got false";
         terr "add_2_true_error" "2 + true" "" "Error: arithmetic expected a number, got true";
         terr "add_3_false_error" "false + 3" "" "Error: arithmetic expected a number, got false";
         terr "add_3_true_error" "true + 3" "" "Error: arithmetic expected a number, got true";
         terr "add_overflow_error" "9223372036854775807 + 5" "" "overflow";
         (* minus *)
         t "sub23" "2 - 3" "" "-1";
         terr "sub_2_false_error" "2 - false" "" "Error: arithmetic expected a number, got false";
         terr "sub_2_true_error" "2 - true" "" "Error: arithmetic expected a number, got true";
         terr "sub_3_false_error" "false - 2" "" "Error: arithmetic expected a number, got false";
         terr "sub_3_true_error" "true - 2" "" "Error: arithmetic expected a number, got true";
         terr "sub_overflow_error" "-9223372036854775807 - 5" "" "overflow";
         (* times *)
         t "mul23" "2 * 3" "" "6";
         terr "mul_2_false_error" "2 * false" "" "Error: arithmetic expected a number, got false";
         terr "mul_2_true_error" "2 * true" "" "Error: arithmetic expected a number, got true";
         terr "mul_3_false_error" "false * 2" "" "Error: arithmetic expected a number, got false";
         terr "mul_3_true_error" "true * 2" "" "Error: arithmetic expected a number, got true";
         terr "mul_overflow_error" "9223372036854775800 * 11" "" "overflow";
         (* greater than *)
         t "greater_1_2" "1 > 2" "" "false";
         t "greater_neg_pos" "-50 > 2000" "" "false";
         t "greater_0_0" "0 > 0" "" "false";
         t "greater_5_2" "5 > 2" "" "true";
         terr "greater_true" "true > -3" "" "comparison expected a number, got true";
         terr "greater_false" "5 > false" "" "comparison expected a number, got false";
         t "greater_sub_expr" "(3 + 9) > 10" "" "true";
         terr "greater_bool_sub_expr" "3 + (9 > 10)" "" "arithmetic expected a number, got false";
         (* greater or equal to *)
         t "greater_eq_1_2" "1 >= 2" "" "false";
         t "greater_eq_neg_pos" "-50 >= 2000" "" "false";
         t "greater_eq_0_0" "0 >= 0" "" "true";
         t "greater_eq_5_2" "5 >= 2" "" "true";
         terr "greater_eq_true" "true >= -3" "" "comparison expected a number, got true";
         terr "greater_eq_false" "5 >= false" "" "comparison expected a number, got false";
         (* less than *)
         t "less_1_2" "1 < 2" "" "true";
         t "less_neg_pos" "-50 < 2000" "" "true";
         t "less_0_0" "0 < 0" "" "false";
         t "less_5_2" "5 < 2" "" "false";
         terr "less_true" "true < -3" "" "comparison expected a number, got true";
         terr "less_false" "5 < false" "" "comparison expected a number, got false";
         (* less than or equal to *)
         t "less_eq_1_2" "1 <= 2" "" "true";
         t "less_eq_neg_pos" "-50 <= 2000" "" "true";
         t "less_eq_0_0" "0 <= 0" "" "true";
         t "less_eq_5_2" "5 <= 2" "" "false";
         terr "less_eq_true" "true <= -3" "" "comparison expected a number, got true";
         terr "less_eq_false" "5 <= false" "" "comparison expected a number, got false";
         (* or *)
         t "or_true_3" "print(true) || print(3)" "" "true\ntrue";
         t "or_true_false" "true || false" "" "true";
         t "or_false_true" "false || true" "" "true";
         t "or_true_true" "true || true" "" "true";
         t "or_false_false" "false || false" "" "false";
         terr "or_3_false" "3 || false" "" "logic expected a boolean, got 3";
         t "or_subexpr_left" "(2 < 3) || false" "" "true";
         t "or_subexpr_right" "false || (3 < 2)" "" "false";
         t "or_subexpr_equal" "5 == 5 || 3" "" "true";
         (* short-circuits instead of type error *)
         (* and *)
         t "and_true_false" "true && false" "" "false";
         t "and_false_true" "false && true" "" "false";
         t "and_true_true" "true && true" "" "true";
         t "and_false_false" "false && false" "" "false";
         t "and_false_3" "false && 3" "" "false";
         t "and_true_subexpr" "true && (2 < 3)" "" "true";
         terr "and_3_true" "3 && true" "" "logic expected a boolean, got 3";
         t "and_subexpr_true" "(2 < 3) && true" "" "true";
         (* short-circuits instead of type error *)
         (* reference equality == *)
         t "eq_1_1" "1 == 1" "" "true";
         t "eq_true_true" "true == true" "" "true";
         t "eq_false_false" "false == false" "" "true";
         t "eq_false_true" "false == true" "" "false";
         t "eq_true_false" "true == false" "" "false";
         t "eq_1_2" "1 == 2" "" "false";
         t "eq_subexpr_3" "(1 + 2) == 3" "" "true";
         t "eq_boolexpr_false" "(1 < 3) == false" "" "false";
         t "eq_num_false" "0 == false" "" "false";
         t "eq_tuple_true" "let x = (10, 9) in x == x" "" "true";
         t "eq_tuple_false" "let x = (10, 9), y = (10, 9) in x == y" "" "false";
         t "eq_lambda_true" "let rec x = (lambda (y): y) in x == x" "" "true";
         t "eq_lambda_false" "let rec x = (lambda (y): y) in let rec y = (lambda (z): z) in x == y"
           "" "false";
         (* prims with tuples *)
         terr "tuple_add" "(1, 2) + 3" "" "Error 2: Error: arithmetic expected a number, got (1, 2)";
         terr "tuple_sub" "(1, 2) - (3, 4)" ""
           "Error 2: Error: arithmetic expected a number, got (1, 2)";
         terr "tuple_mul" "(1, 2) * 3" "" "Error 2: Error: arithmetic expected a number, got (1, 2)";
         terr "tuple_greater_than" "(1, 2) > 3" ""
           "Error 1: Error: comparison expected a number, got (1, 2)";
         terr "tuple_less_than" "(1, 2) < 3" ""
           "Error 1: Error: comparison expected a number, got (1, 2)";
         terr "tuple_less_than_equal" "(1, 2) <= 3" ""
           "Error 1: Error: comparison expected a number, got (1, 2)";
         terr "tuple_greater_than_equal" "(1, 2) >= 3" ""
           "Error 1: Error: comparison expected a number, got (1, 2)";
         terr "tuple_and" "(1, 2) && true" "" "Error: if expected a boolean, got (1, 2)";
         terr "tuple_or" "(1, 2) && false" "" "Error 4: Error: if expected a boolean, got (1, 2)";
         (* prims with lambdas *)
         terr "lambda_add" "(lambda (x): x) + 3" ""
           "Error 2: Error: arithmetic expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_sub" "4 - (lambda (x): x)" ""
           "Error 2: Error: arithmetic expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_mul" "(lambda (x): x) * 3" ""
           "Error 2: Error: arithmetic expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_greater_than" "(lambda (x): x) > 3" ""
           "Error 1: Error: comparison expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_less_than" "(lambda (x): x) < 3" ""
           "Error 1: Error: comparison expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_less_than_equal" "(lambda (x): x) <= 3" ""
           "Error 1: Error: comparison expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_greater_than_equal" "(lambda (x): x) >= 3" ""
           "Error 1: Error: comparison expected a number, got <function: arity 1, free vars 0>";
         terr "lambda_and" "(lambda (x): x) && true" ""
           "Error: if expected a boolean, got <function: arity 1, free vars 0>";
         terr "lambda_or" "(lambda (x): x) && false" ""
           "Error 4: Error: if expected a boolean, got <function: arity 1, free vars 0>" ]
;;

let suite_if =
  "suite_if"
  >::: [ t "if_basicTrue" "if true : true else: false" "" "true";
         t "if_basicFalse" "if false : true else: false" "" "false";
         terr "if_expc_bool" "if 3 : 3 else: 5" "" "if expected a boolean, got 3";
         t "if_then_return_num" "if (2 < 3) : 3 else: 5" "" "3";
         t "if_else_return_num" "if (2 == 3) : 3 else: 5" "" "5";
         t "if_printing_then" "if true: print(true) else: print(false)" "" "true\ntrue";
         t "if_printing_else" "if false: print(true) else: print(false)" "" "false\nfalse";
         t "if_error_then_print" "if true: print(true) else: !(7)" "" "true\ntrue";
         t "if_error_else" "if false: !(7) else: print(false)" "" "false\nfalse";
         t "if_error_then" "if true : 3 else: 922337203685477580 * 120" "" "3";
         terr "if_error_else_caught" "if false : 3 else: 922337203685477580 * 120" ""
           "Integer overflow, got 120";
         (* terr "if_cond_lambda" "if ((lambda (x): x)): true else: false" ""
           "if expected a boolean, got <function: arity 1, free vars 0>"; *)
         terr "if_cond_tuple" "if ((2, 3)): true else: false" "" "if expected a boolean, got (2, 3)";
         terr "if_cond_nil" "if (nil): true else: false" "" "if expected a boolean, got nil" ]
;;

let suite_well_formed =
  "suite_well_formed"
  >::: [ (* duplicate id tests *)
         terr "duplicate_id_binding_error" "let x = 5, y = 10, x = 15 in 13" ""
           "The identifier x, redefined at <duplicate_id_binding_error, 1:19-1:20>, duplicates one \
            at <duplicate_id_binding_error, 1:4-1:5>";
         terr "duplicate_id_body" "let x = 5 in let x = 7 in x" ""
           "The identifier x, defined at <duplicate_id_body, 1:17-1:18>, shadows one defined at \
            <duplicate_id_body, 1:4-1:5>";
         t "duplicate_assign_body" "let x = let x = 15 in x in x" "" "15";
         t "dup_id_in_dif_branches" "if false: (let x = 5 in x) else: (let x = 2 in x)" "" "2";
         t "dup_id_in_dif_prims_sides" "(let x = 5 in x) + (let x = 2 in x)" "" "7";
         t "recursive_duplicating" "let x = let y = let z = let x = 3 in x in z in y in x" "" "3";
         (* unbound id tests*)
         terr "unbound_id_basic" "x" ""
           "The identifier x, used at <unbound_id_basic, 1:0-1:1>, is not in scope";
         terr "unbound_id_body" "let x = 4 in HI" ""
           "The identifier HI, used at <unbound_id_body, 1:13-1:15>, is not in scope";
         terr "unbound_id_body_complex" "(let x = 4 in x) + x" ""
           "The identifier x, used at <unbound_id_body_complex, 1:19-1:20>, is not in scope";
         terr "unbound_id_body_complex_diff_loc" "x + (let x = 4 in x)" ""
           "The identifier x, used at <unbound_id_body_complex_diff_loc, 1:0-1:1>, is not in scope";
         terr "unbound_id_else_clause" "if 0: let x = 4 in x else: x" ""
           "The identifier x, used at <unbound_id_else_clause, 1:27-1:28>, is not in scope";
         terr "unbound_id_then_clause" "if 1: x else: let x = 4 in x" ""
           "The identifier x, used at <unbound_id_then_clause, 1:6-1:7>, is not in scope";
         terr "unbound_id_assign_value" "let x = let y = 5 in y in y" ""
           "The identifier y, used at <unbound_id_assign_value, 1:26-1:27>, is not in scope";
         terr "unbound_id_recursive_value" "let rec x = x in 4" ""
           "Binding error at unbound_id_recursive_value, 1:8-1:13: Let-rec expected a name binding \
            to a lambda; got x";
         terr "unbound_id_complex_recursive_value" "let z = let y = 5 in x in 3" ""
           "The identifier x, used at <unbound_id_complex_recursive_value, 1:21-1:22>, is not in \
            scope";
         terr "outside_scope_body" "if let pred = true in pred: pred else: 1" ""
           "The identifier pred, used at <outside_scope_body, 1:28-1:32>, is not in scope";
         terr "outside_scope_else_branch" "if let pred = true in pred: 1 else: pred" ""
           "The identifier pred, used at <outside_scope_else_branch, 1:36-1:40>, is not in scope";
         terr "oustide_scope_then_branch_complex" "if true: let thn = 1 in thn else: thn" ""
           "The identifier thn, used at <oustide_scope_then_branch_complex, 1:34-1:37>, is not in \
            scope";
         terr "outside_scope_then_branch_complex" "if true: thn else: let thn = 1 in thn" ""
           "The identifier thn, used at <outside_scope_then_branch_complex, 1:9-1:12>, is not in \
            scope";
         (* function name and id name interaction *)
         terr "call_id_as_fxn" "let foo = 10 in foo()" "" "tried to call a non-closure value";
         terr "id_duplicates_fname" "def foo(): let foo = 1 in foo \n foo()" ""
           "The identifier foo, defined at <id_duplicates_fname, 1:15-1:18>, shadows one defined \
            at <id_duplicates_fname, 1:0-1:29>";
         (* shadowing behavior *)
         terr "lambda_dup_names" "let foo = (lambda (a, b): a), foo = (lambda (a): 5) in foo" ""
           "The identifier foo, redefined at <lambda_dup_names, 1:30-1:33>, duplicates one at \
            <lambda_dup_names, 1:4-1:7>";
         terr "lambda_dup_names_nested" "let foo = 1 in let foo = 2 in foo" ""
           "The identifier foo, defined at <lambda_dup_names_nested, 1:19-1:22>, shadows one \
            defined at <lambda_dup_names_nested, 1:4-1:7>";
         terr "lambda_dup_names_rec"
           "let rec foo = (lambda (a, b): a) in let rec foo = (lambda (a): 5) in foo(1)" ""
           "The identifier foo, defined at <lambda_dup_names_rec, 1:44-1:47>, shadows one defined \
            at <lambda_dup_names_rec, 1:8-1:11>";
         terr "let_in_letrec_dup_names" "let rec foo = (lambda (x): x) in let foo = 1 in foo" ""
           "The identifier foo, defined at <let_in_letrec_dup_names, 1:37-1:40>, shadows one \
            defined at <let_in_letrec_dup_names, 1:8-1:11>";
         (* let rec should only assign bind names to lambdas *)
         terr "letrec_non_lambda1" "let rec hi = 1 in hi" ""
           "Binding error at letrec_non_lambda1, 1:8-1:14: Let-rec expected a name binding to a \
            lambda; got hi";
         terr "letrec_non_lambda2" "let rec hi = true in hi" ""
           "Binding error at letrec_non_lambda2, 1:8-1:17: Let-rec expected a name binding to a \
            lambda; got hi";
         terr "letrec_non_lambda3" "let rec hi = (1,) in hi" ""
           "Binding error at letrec_non_lambda3, 1:8-1:17: Let-rec expected a name binding to a \
            lambda; got hi" ]
;;

let suite_function =
  "suite_function"
  >::: [ tvg "decl_1_arg" "def foo(x): x\n 5" "" "5";
         tvg "decl_many_args" "def foo(a, b, c, d, e, f, g, h): h\n foo(1, 2, 3, 4, 5, 6, 7, 8)" ""
           "8";
         tvg "decl_call_func" "def foo(x): x\n foo(5)" "" "5";
         tvg "decl_call_two_args" "def foo(x, y): x + y\n foo(3, 7)" "" "10";
         tvg "decl_return_1arg" "def foo(x, y, z): x\n foo(3, 4, 5)" "" "3";
         tvg "decl_return_2_arg" "def foo(x, y, z): y\n foo(3, 4, 5)" "" "4";
         tvg "decl_return_3arg" "def foo(x, y, z): z\n foo(3, 4, 5)" "" "5";
         tvg "decl_funcs_dep"
           "def foo(x, y, z): y + z\n def bar(x, y, z): x + foo(x, y, z)\n bar(3, 4, 6)" "" "13";
         tvg "decl_sum_func" "def sum(x, y): let sum_id = x + y in sum_id\n sum(3, 4)" "" "7";
         tvg "decl_sum_with_lets"
           "def sum(x, y): let x_dup = x, y_dup = y in x_dup + y_dup\n sum(3, 4)" "" "7";
         tvg "decl_max_with_ifs" "def max(x, y): if x > y: x else: y\n max(3, 4)" "" "4";
         tvg "decl_fun_no_args" "def foo(): 1 \n foo()" "" "1";
         tvg "decl_many_args_arithmetic"
           "def sum(a, b, c, d, e, f, g, h): a + b + c + d + e + f + g + h \n\
           \ sum(1, 2, 3, 4, 5, 6, 7, 8)"
           "" "36";
         (* fxn can call other fxn *)
         tvg "decl_func_call_foo" "def foo(x): \n x \n def bar(x): foo(x) \n bar(5)" "" "5";
         (* fxn can recur on self *)
         (* body of function throws dynamic error*)
         terr "def_body_dynamic_error_bool" "def foo(x): !(x)\n foo(3)" ""
           "logic expected a boolean, got 3";
         terr "def_body_dynamic_error_num" "def foo(x): x + 3\n foo(true)" ""
           "arithmetic expected a number, got true";
         (* duplicate function name *)
         terr "def_dup_fxn_error_1_arg" "def foo(x): x\n def foo(x): x\n 1" ""
           "The function name foo, redefined at <def_dup_fxn_error_1_arg, 2:1-2:14>, duplicates \
            one at <def_dup_fxn_error_1_arg, 1:0-1:13>";
         terr "def_dup_fxn_error_diff_parity" "def foo(x): x\n def foo(x, y): x\n 1" ""
           "The function name foo, redefined at <def_dup_fxn_error_diff_parity, 2:1-2:17>, \
            duplicates one at <def_dup_fxn_error_diff_parity, 1:0-1:13>";
         terr "def_dup_fxn_error_not_next_door"
           "def foo(x): x \n def bar(x, y): x \n def foo(x): x \n 1" ""
           "The function name foo, redefined at <def_dup_fxn_error_not_next_door, 3:1-3:14>, \
            duplicates one at <def_dup_fxn_error_not_next_door, 1:0-1:13>";
         (* unbound function name *)
         terr "unbound_fxn_name_basic" "foo(1, 2, 3)" ""
           "The identifier foo, used at <unbound_fxn_name_basic, 1:0-1:3>, is not in scope";
         terr "unbound_fxn_name_misspelling" "def fo(x, y, z): \n x \n foo(1, 2, 3)" ""
           "The identifier foo, used at <unbound_fxn_name_misspelling, 3:1-3:4>, is not in scope";
         (* function application arity *)
         terr "arity_error_too_few" "def foo(x, y): x\n foo(1)" ""
           "The function called at <arity_error_too_few, 2:1-2:7> expected an arity of 2, but \
            received 1 arguments";
         terr "arity_error_too_many" "def foo(x, y): x\n foo(1, 2, 3)" ""
           "The function called at <arity_error_too_many, 2:1-2:13> expected an arity of 2, but \
            received 3 arguments";
         (* duplicate function arguments *)
         terr "dup_fxn_arg_same_2_arg" "def foo(x, x): x\n1" ""
           "The identifier x, redefined at <dup_fxn_arg_same_2_arg, 1:11-1:12>, duplicates one at \
            <dup_fxn_arg_same_2_arg, 1:8-1:9>";
         terr "dup_fxn_arg_same_3_arg" "def foo(y, y, y): x\n1" ""
           "The identifier y, redefined at <dup_fxn_arg_same_3_arg, 1:11-1:12>, duplicates one at \
            <dup_fxn_arg_same_3_arg, 1:8-1:9>\n\
            The identifier y, redefined at <dup_fxn_arg_same_3_arg, 1:14-1:15>, duplicates one at \
            <dup_fxn_arg_same_3_arg, 1:11-1:12>\n\
            The identifier x, used at <dup_fxn_arg_same_3_arg, 1:18-1:19>, is not in scope";
         (* unbound function name *)
         terr "call_undef_error_basic" "foo(4)" ""
           "The identifier foo, used at <call_undef_error_basic, 1:0-1:3>, is not in scope";
         terr "call_undef_error_inside_func" "def bar(x): foo(x) \n bar(4)" ""
           "The identifier foo, used at <call_undef_error_inside_func, 1:12-1:15>, is not in scope";
         (* multiple error messages *)
         terr "many_errors_duplicate_scope"
           "def foo(): let x = 2, x = 3 in x \n def foo(): x \n bar()" ""
           "The function name foo, redefined at <many_errors_duplicate_scope, 2:1-2:13>, \
            duplicates one at <many_errors_duplicate_scope, 1:0-1:32>\n\
            The identifier x, redefined at <many_errors_duplicate_scope, 1:22-1:23>, duplicates \
            one at <many_errors_duplicate_scope, 1:15-1:16>\n\
            The identifier x, used at <many_errors_duplicate_scope, 2:12-2:13>, is not in scope\n\
            The identifier bar, used at <many_errors_duplicate_scope, 3:1-3:4>, is not in scope";
         (* native functions *)
         t "higher_order_equal" "let x = equal in x(4, 5)" "" "false";
         t "input_higher_order" "let x = input in let y = x() in y" "4" "4";
         t "passing_in_native" "def apply(f, x, y): f(x, y) \n apply(equal, 3, 4)" "" "false";
         t "toint_ok" "toInt(~3~)" "" "3";
         t "toint_neg" "toInt(~-30000099~)" "" "-30000099";
         terr "toint_string_err1" "toInt(~hello~)" "" "toInt expected numeric string, got ~hello~";
         terr "toint_string_err2" "toInt(~456h0~)" "" "toInt expected numeric string, got ~456h0~";
         terr "toint_non_string1" "toInt(false)" "" "toInt expected numeric string, got false";
         terr "toint_non_string2" "toInt((1, 2, 3))" ""
           "toInt expected numeric string, got (1, 2, 3)" ]
;;

let temp_suite =
  "temp_suite"
  >::: [ (* t "lambda_reg_reuse"
           "let foo = (lambda (j): let y = j + 1 in y) in let bar = (lambda (x): let z = 1 + x in \
            z) in print(foo(4)); bar(6)"
           "" "5\n7" *)
         (* tvg "decl_with_blank1" "def foo(_): print(1)\n foo(nil)" "" "1\n1"; *)
         (* tvg "toint_ok" "toInt(~3~)" "" "3";
         tvg "toint_neg" "toInt(~-30000099~)" "" "-30000099"; *)
         (* t "poop" "let mydict = {} in mydict[~hi~] := 4" "" "something";
         t "poop2" "#hi \nlet mydict = {} in mydict[~hi~] := 4" "" "something"; *)
         t "poop3" "let x = ~3~ in let y = ~hello <<x>>~ in ~world <y>~" "" "something";
         (* t "poop4" "let x = ~3~ in ~<<x>>~" "" "something"; *)
         (* t "poop5" "let x = ~3~ in let f1 = ~hello <x>~ in ~<x> <f1>~" "" "~3 hello 3~"; *)

         ]
;;

let () =
  run_test_tt_main
    ( "all_tests"
    >::: [ 
      (* input_file_test_suite ();       
    unit_test_suite;
           suite_print;
           suite_string;
           suite_dict;
           unit_test_suite;
           suite_equal;
           suite_lambda;
           suite_tuple;
           suite_check_type;
           suite_prim1;
           suite_prim2;
           suite_if;
           suite_well_formed; *)
           (* suite_function *)
           suite_string;
           (* TODO: BROKEN *)
           (* broken_suite; *)
           (* suite_gc  *) ] )
;;
