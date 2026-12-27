import samples_test_util.{
  compile_sample_erlang, compile_sample_native, expect_equal_string,
  expected_output, run_sample_erlang, run_sample_native,
}

pub fn addition_native_test() {
  expect_equal_string(
    run_sample_native("addition"),
    expected_output("addition"),
  )
}

pub fn addition_erlang_test() {
  expect_equal_string(
    run_sample_erlang("addition"),
    expected_output("addition"),
  )
}

pub fn addition_diff_test() {
  expect_equal_string(
    compile_sample_native("addition"),
    compile_sample_erlang("addition"),
  )
}

pub fn anon_native_test() {
  expect_equal_string(run_sample_native("anon"), expected_output("anon"))
}

pub fn anon_erlang_test() {
  expect_equal_string(run_sample_erlang("anon"), expected_output("anon"))
}

pub fn anon_diff_test() {
  expect_equal_string(
    compile_sample_native("anon"),
    compile_sample_erlang("anon"),
  )
}

pub fn apply_native_test() {
  expect_equal_string(run_sample_native("apply"), expected_output("apply"))
}

pub fn apply_erlang_test() {
  expect_equal_string(run_sample_erlang("apply"), expected_output("apply"))
}

pub fn apply_diff_test() {
  expect_equal_string(
    compile_sample_native("apply"),
    compile_sample_erlang("apply"),
  )
}

pub fn arg_types_native_test() {
  expect_equal_string(
    run_sample_native("arg_types"),
    expected_output("arg_types"),
  )
}

pub fn arg_types_erlang_test() {
  expect_equal_string(
    run_sample_erlang("arg_types"),
    expected_output("arg_types"),
  )
}

pub fn arg_types_diff_test() {
  expect_equal_string(
    compile_sample_native("arg_types"),
    compile_sample_erlang("arg_types"),
  )
}

pub fn bit_array_example_native_test() {
  expect_equal_string(
    run_sample_native("bit_array_example"),
    expected_output("bit_array_example"),
  )
}

pub fn bit_array_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("bit_array_example"),
    expected_output("bit_array_example"),
  )
}

pub fn bit_array_example_diff_test() {
  expect_equal_string(
    compile_sample_native("bit_array_example"),
    compile_sample_erlang("bit_array_example"),
  )
}

pub fn block_example_native_test() {
  expect_equal_string(
    run_sample_native("block_example"),
    expected_output("block_example"),
  )
}

pub fn block_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("block_example"),
    expected_output("block_example"),
  )
}

pub fn block_example_diff_test() {
  expect_equal_string(
    compile_sample_native("block_example"),
    compile_sample_erlang("block_example"),
  )
}

pub fn boolean_native_test() {
  expect_equal_string(run_sample_native("boolean"), expected_output("boolean"))
}

pub fn boolean_erlang_test() {
  expect_equal_string(run_sample_erlang("boolean"), expected_output("boolean"))
}

pub fn boolean_diff_test() {
  expect_equal_string(
    compile_sample_native("boolean"),
    compile_sample_erlang("boolean"),
  )
}

pub fn box_native_test() {
  expect_equal_string(run_sample_native("box"), expected_output("box"))
}

pub fn box_erlang_test() {
  expect_equal_string(run_sample_erlang("box"), expected_output("box"))
}

pub fn box_diff_test() {
  expect_equal_string(
    compile_sample_native("box"),
    compile_sample_erlang("box"),
  )
}

pub fn capture_example_native_test() {
  expect_equal_string(
    run_sample_native("capture_example"),
    expected_output("capture_example"),
  )
}

pub fn capture_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("capture_example"),
    expected_output("capture_example"),
  )
}

pub fn capture_example_diff_test() {
  expect_equal_string(
    compile_sample_native("capture_example"),
    compile_sample_erlang("capture_example"),
  )
}

pub fn case_and_let_exp_native_test() {
  expect_equal_string(
    run_sample_native("case_and_let_exp"),
    expected_output("case_and_let_exp"),
  )
}

pub fn case_and_let_exp_erlang_test() {
  expect_equal_string(
    run_sample_erlang("case_and_let_exp"),
    expected_output("case_and_let_exp"),
  )
}

pub fn case_and_let_exp_diff_test() {
  expect_equal_string(
    compile_sample_native("case_and_let_exp"),
    compile_sample_erlang("case_and_let_exp"),
  )
}

pub fn case_example_native_test() {
  expect_equal_string(
    run_sample_native("case_example"),
    expected_output("case_example"),
  )
}

pub fn case_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("case_example"),
    expected_output("case_example"),
  )
}

pub fn case_example_diff_test() {
  expect_equal_string(
    compile_sample_native("case_example"),
    compile_sample_erlang("case_example"),
  )
}

pub fn case_in_case_native_test() {
  expect_equal_string(
    run_sample_native("case_in_case"),
    expected_output("case_in_case"),
  )
}

pub fn case_in_case_erlang_test() {
  expect_equal_string(
    run_sample_erlang("case_in_case"),
    expected_output("case_in_case"),
  )
}

pub fn case_in_case_diff_test() {
  expect_equal_string(
    compile_sample_native("case_in_case"),
    compile_sample_erlang("case_in_case"),
  )
}

pub fn closure_native_test() {
  expect_equal_string(run_sample_native("closure"), expected_output("closure"))
}

pub fn closure_erlang_test() {
  expect_equal_string(run_sample_erlang("closure"), expected_output("closure"))
}

pub fn closure_diff_test() {
  expect_equal_string(
    compile_sample_native("closure"),
    compile_sample_erlang("closure"),
  )
}

pub fn closure_param_order_native_test() {
  expect_equal_string(
    run_sample_native("closure_param_order"),
    expected_output("closure_param_order"),
  )
}

pub fn closure_param_order_erlang_test() {
  expect_equal_string(
    run_sample_erlang("closure_param_order"),
    expected_output("closure_param_order"),
  )
}

pub fn closure_param_order_diff_test() {
  expect_equal_string(
    compile_sample_native("closure_param_order"),
    compile_sample_erlang("closure_param_order"),
  )
}

pub fn closure_returned_native_test() {
  expect_equal_string(
    run_sample_native("closure_returned"),
    expected_output("closure_returned"),
  )
}

pub fn closure_returned_erlang_test() {
  expect_equal_string(
    run_sample_erlang("closure_returned"),
    expected_output("closure_returned"),
  )
}

pub fn closure_returned_diff_test() {
  expect_equal_string(
    compile_sample_native("closure_returned"),
    compile_sample_erlang("closure_returned"),
  )
}

pub fn closure_used_twice_native_test() {
  expect_equal_string(
    run_sample_native("closure_used_twice"),
    expected_output("closure_used_twice"),
  )
}

pub fn closure_used_twice_erlang_test() {
  expect_equal_string(
    run_sample_erlang("closure_used_twice"),
    expected_output("closure_used_twice"),
  )
}

pub fn closure_used_twice_diff_test() {
  expect_equal_string(
    compile_sample_native("closure_used_twice"),
    compile_sample_erlang("closure_used_twice"),
  )
}

pub fn compare_native_test() {
  expect_equal_string(run_sample_native("compare"), expected_output("compare"))
}

pub fn compare_erlang_test() {
  expect_equal_string(run_sample_erlang("compare"), expected_output("compare"))
}

pub fn compare_diff_test() {
  expect_equal_string(
    compile_sample_native("compare"),
    compile_sample_erlang("compare"),
  )
}

pub fn cons_list_native_test() {
  expect_equal_string(
    run_sample_native("cons_list"),
    expected_output("cons_list"),
  )
}

pub fn cons_list_erlang_test() {
  expect_equal_string(
    run_sample_erlang("cons_list"),
    expected_output("cons_list"),
  )
}

pub fn cons_list_diff_test() {
  expect_equal_string(
    compile_sample_native("cons_list"),
    compile_sample_erlang("cons_list"),
  )
}

pub fn constant_example_native_test() {
  expect_equal_string(
    run_sample_native("constant_example"),
    expected_output("constant_example"),
  )
}

pub fn constant_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("constant_example"),
    expected_output("constant_example"),
  )
}

pub fn constant_example_diff_test() {
  expect_equal_string(
    compile_sample_native("constant_example"),
    compile_sample_erlang("constant_example"),
  )
}

pub fn equality_native_test() {
  expect_equal_string(
    run_sample_native("equality"),
    expected_output("equality"),
  )
}

pub fn equality_erlang_test() {
  expect_equal_string(
    run_sample_erlang("equality"),
    expected_output("equality"),
  )
}

pub fn equality_diff_test() {
  expect_equal_string(
    compile_sample_native("equality"),
    compile_sample_erlang("equality"),
  )
}

pub fn equality_record_native_test() {
  expect_equal_string(
    run_sample_native("equality_record"),
    expected_output("equality_record"),
  )
}

pub fn equality_record_erlang_test() {
  expect_equal_string(
    run_sample_erlang("equality_record"),
    expected_output("equality_record"),
  )
}

pub fn equality_record_diff_test() {
  expect_equal_string(
    compile_sample_native("equality_record"),
    compile_sample_erlang("equality_record"),
  )
}

pub fn equality_sumtype_native_test() {
  expect_equal_string(
    run_sample_native("equality_sumtype"),
    expected_output("equality_sumtype"),
  )
}

pub fn equality_sumtype_erlang_test() {
  expect_equal_string(
    run_sample_erlang("equality_sumtype"),
    expected_output("equality_sumtype"),
  )
}

pub fn equality_sumtype_diff_test() {
  expect_equal_string(
    compile_sample_native("equality_sumtype"),
    compile_sample_erlang("equality_sumtype"),
  )
}

pub fn execution_order_native_test() {
  expect_equal_string(
    run_sample_native("execution_order"),
    expected_output("execution_order"),
  )
}

pub fn execution_order_erlang_test() {
  expect_equal_string(
    run_sample_erlang("execution_order"),
    expected_output("execution_order"),
  )
}

pub fn execution_order_diff_test() {
  expect_equal_string(
    compile_sample_native("execution_order"),
    compile_sample_erlang("execution_order"),
  )
}

pub fn fib_native_test() {
  expect_equal_string(run_sample_native("fib"), expected_output("fib"))
}

pub fn fib_erlang_test() {
  expect_equal_string(run_sample_erlang("fib"), expected_output("fib"))
}

pub fn fib_diff_test() {
  expect_equal_string(
    compile_sample_native("fib"),
    compile_sample_erlang("fib"),
  )
}

pub fn float_example_native_test() {
  expect_equal_string(
    run_sample_native("float_example"),
    expected_output("float_example"),
  )
}

pub fn float_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("float_example"),
    expected_output("float_example"),
  )
}

pub fn float_example_diff_test() {
  expect_equal_string(
    compile_sample_native("float_example"),
    compile_sample_erlang("float_example"),
  )
}

pub fn function_labels_native_test() {
  expect_equal_string(
    run_sample_native("function_labels"),
    expected_output("function_labels"),
  )
}

pub fn function_labels_erlang_test() {
  expect_equal_string(
    run_sample_erlang("function_labels"),
    expected_output("function_labels"),
  )
}

pub fn function_labels_diff_test() {
  expect_equal_string(
    compile_sample_native("function_labels"),
    compile_sample_erlang("function_labels"),
  )
}

pub fn guard_example_native_test() {
  expect_equal_string(
    run_sample_native("guard_example"),
    expected_output("guard_example"),
  )
}

pub fn guard_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("guard_example"),
    expected_output("guard_example"),
  )
}

pub fn guard_example_diff_test() {
  expect_equal_string(
    compile_sample_native("guard_example"),
    compile_sample_erlang("guard_example"),
  )
}

pub fn hello_world_native_test() {
  expect_equal_string(
    run_sample_native("hello_world"),
    expected_output("hello_world"),
  )
}

pub fn hello_world_erlang_test() {
  expect_equal_string(
    run_sample_erlang("hello_world"),
    expected_output("hello_world"),
  )
}

pub fn hello_world_diff_test() {
  expect_equal_string(
    compile_sample_native("hello_world"),
    compile_sample_erlang("hello_world"),
  )
}

pub fn import_example_native_test() {
  expect_equal_string(
    run_sample_native("import_example"),
    expected_output("import_example"),
  )
}

pub fn import_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("import_example"),
    expected_output("import_example"),
  )
}

pub fn import_example_diff_test() {
  expect_equal_string(
    compile_sample_native("import_example"),
    compile_sample_erlang("import_example"),
  )
}

pub fn imported_example_native_test() {
  expect_equal_string(
    run_sample_native("imported_example"),
    expected_output("imported_example"),
  )
}

pub fn imported_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("imported_example"),
    expected_output("imported_example"),
  )
}

pub fn imported_example_diff_test() {
  expect_equal_string(
    compile_sample_native("imported_example"),
    compile_sample_erlang("imported_example"),
  )
}

pub fn indirect_types_native_test() {
  expect_equal_string(
    run_sample_native("indirect_types"),
    expected_output("indirect_types"),
  )
}

pub fn indirect_types_erlang_test() {
  expect_equal_string(
    run_sample_erlang("indirect_types"),
    expected_output("indirect_types"),
  )
}

pub fn indirect_types_diff_test() {
  expect_equal_string(
    compile_sample_native("indirect_types"),
    compile_sample_erlang("indirect_types"),
  )
}

pub fn int_comparison_native_test() {
  expect_equal_string(
    run_sample_native("int_comparison"),
    expected_output("int_comparison"),
  )
}

pub fn int_comparison_erlang_test() {
  expect_equal_string(
    run_sample_erlang("int_comparison"),
    expected_output("int_comparison"),
  )
}

pub fn int_comparison_diff_test() {
  expect_equal_string(
    compile_sample_native("int_comparison"),
    compile_sample_erlang("int_comparison"),
  )
}

pub fn lambda_record_access_native_test() {
  expect_equal_string(
    run_sample_native("lambda_record_access"),
    expected_output("lambda_record_access"),
  )
}

pub fn lambda_record_access_erlang_test() {
  expect_equal_string(
    run_sample_erlang("lambda_record_access"),
    expected_output("lambda_record_access"),
  )
}

pub fn lambda_record_access_diff_test() {
  expect_equal_string(
    compile_sample_native("lambda_record_access"),
    compile_sample_erlang("lambda_record_access"),
  )
}

pub fn leftist_heap_native_test() {
  expect_equal_string(
    run_sample_native("leftist_heap"),
    expected_output("leftist_heap"),
  )
}

pub fn leftist_heap_erlang_test() {
  expect_equal_string(
    run_sample_erlang("leftist_heap"),
    expected_output("leftist_heap"),
  )
}

pub fn leftist_heap_diff_test() {
  expect_equal_string(
    compile_sample_native("leftist_heap"),
    compile_sample_erlang("leftist_heap"),
  )
}

pub fn let_example_native_test() {
  expect_equal_string(
    run_sample_native("let_example"),
    expected_output("let_example"),
  )
}

pub fn let_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("let_example"),
    expected_output("let_example"),
  )
}

pub fn let_example_diff_test() {
  expect_equal_string(
    compile_sample_native("let_example"),
    compile_sample_erlang("let_example"),
  )
}

pub fn list_example_native_test() {
  expect_equal_string(
    run_sample_native("list_example"),
    expected_output("list_example"),
  )
}

pub fn list_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("list_example"),
    expected_output("list_example"),
  )
}

pub fn list_example_diff_test() {
  expect_equal_string(
    compile_sample_native("list_example"),
    compile_sample_erlang("list_example"),
  )
}

pub fn list_of_tuples_native_test() {
  expect_equal_string(
    run_sample_native("list_of_tuples"),
    expected_output("list_of_tuples"),
  )
}

pub fn list_of_tuples_erlang_test() {
  expect_equal_string(
    run_sample_erlang("list_of_tuples"),
    expected_output("list_of_tuples"),
  )
}

pub fn list_of_tuples_diff_test() {
  expect_equal_string(
    compile_sample_native("list_of_tuples"),
    compile_sample_erlang("list_of_tuples"),
  )
}

pub fn mutual_recursion_native_test() {
  expect_equal_string(
    run_sample_native("mutual_recursion"),
    expected_output("mutual_recursion"),
  )
}

pub fn mutual_recursion_erlang_test() {
  expect_equal_string(
    run_sample_erlang("mutual_recursion"),
    expected_output("mutual_recursion"),
  )
}

pub fn mutual_recursion_diff_test() {
  expect_equal_string(
    compile_sample_native("mutual_recursion"),
    compile_sample_erlang("mutual_recursion"),
  )
}

pub fn nested_module_native_test() {
  expect_equal_string(
    run_sample_native("nested/module"),
    expected_output("nested/module"),
  )
}

pub fn nested_module_erlang_test() {
  expect_equal_string(
    run_sample_erlang("nested/module"),
    expected_output("nested/module"),
  )
}

pub fn nested_module_diff_test() {
  expect_equal_string(
    compile_sample_native("nested/module"),
    compile_sample_erlang("nested/module"),
  )
}

pub fn number_formats_test_native_test() {
  expect_equal_string(
    run_sample_native("number_formats_test"),
    expected_output("number_formats_test"),
  )
}

pub fn number_formats_test_erlang_test() {
  expect_equal_string(
    run_sample_erlang("number_formats_test"),
    expected_output("number_formats_test"),
  )
}

pub fn number_formats_test_diff_test() {
  expect_equal_string(
    compile_sample_native("number_formats_test"),
    compile_sample_erlang("number_formats_test"),
  )
}

pub fn option_example_native_test() {
  expect_equal_string(
    run_sample_native("option_example"),
    expected_output("option_example"),
  )
}

pub fn option_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("option_example"),
    expected_output("option_example"),
  )
}

pub fn option_example_diff_test() {
  expect_equal_string(
    compile_sample_native("option_example"),
    compile_sample_erlang("option_example"),
  )
}

pub fn patch_test_native_test() {
  expect_equal_string(
    run_sample_native("patch_test"),
    expected_output("patch_test"),
  )
}

pub fn patch_test_erlang_test() {
  expect_equal_string(
    run_sample_erlang("patch_test"),
    expected_output("patch_test"),
  )
}

pub fn patch_test_diff_test() {
  expect_equal_string(
    compile_sample_native("patch_test"),
    compile_sample_erlang("patch_test"),
  )
}

pub fn pattern_concatenate_test_native_test() {
  expect_equal_string(
    run_sample_native("pattern_concatenate_test"),
    expected_output("pattern_concatenate_test"),
  )
}

pub fn pattern_concatenate_test_erlang_test() {
  expect_equal_string(
    run_sample_erlang("pattern_concatenate_test"),
    expected_output("pattern_concatenate_test"),
  )
}

pub fn pattern_concatenate_test_diff_test() {
  expect_equal_string(
    compile_sample_native("pattern_concatenate_test"),
    compile_sample_erlang("pattern_concatenate_test"),
  )
}

pub fn pattern_with_spread_native_test() {
  expect_equal_string(
    run_sample_native("pattern_with_spread"),
    expected_output("pattern_with_spread"),
  )
}

pub fn pattern_with_spread_erlang_test() {
  expect_equal_string(
    run_sample_erlang("pattern_with_spread"),
    expected_output("pattern_with_spread"),
  )
}

pub fn pattern_with_spread_diff_test() {
  expect_equal_string(
    compile_sample_native("pattern_with_spread"),
    compile_sample_erlang("pattern_with_spread"),
  )
}

pub fn pipe_test_native_test() {
  expect_equal_string(
    run_sample_native("pipe_test"),
    expected_output("pipe_test"),
  )
}

pub fn pipe_test_erlang_test() {
  expect_equal_string(
    run_sample_erlang("pipe_test"),
    expected_output("pipe_test"),
  )
}

pub fn pipe_test_diff_test() {
  expect_equal_string(
    compile_sample_native("pipe_test"),
    compile_sample_erlang("pipe_test"),
  )
}

pub fn record_access_native_test() {
  expect_equal_string(
    run_sample_native("record_access"),
    expected_output("record_access"),
  )
}

pub fn record_access_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_access"),
    expected_output("record_access"),
  )
}

pub fn record_access_diff_test() {
  expect_equal_string(
    compile_sample_native("record_access"),
    compile_sample_erlang("record_access"),
  )
}

pub fn record_access_annotation_native_test() {
  expect_equal_string(
    run_sample_native("record_access_annotation"),
    expected_output("record_access_annotation"),
  )
}

pub fn record_access_annotation_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_access_annotation"),
    expected_output("record_access_annotation"),
  )
}

pub fn record_access_annotation_diff_test() {
  expect_equal_string(
    compile_sample_native("record_access_annotation"),
    compile_sample_erlang("record_access_annotation"),
  )
}

pub fn record_access_variants_native_test() {
  expect_equal_string(
    run_sample_native("record_access_variants"),
    expected_output("record_access_variants"),
  )
}

pub fn record_access_variants_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_access_variants"),
    expected_output("record_access_variants"),
  )
}

pub fn record_access_variants_diff_test() {
  expect_equal_string(
    compile_sample_native("record_access_variants"),
    compile_sample_erlang("record_access_variants"),
  )
}

pub fn record_cons_list_native_test() {
  expect_equal_string(
    run_sample_native("record_cons_list"),
    expected_output("record_cons_list"),
  )
}

pub fn record_cons_list_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_cons_list"),
    expected_output("record_cons_list"),
  )
}

pub fn record_cons_list_diff_test() {
  expect_equal_string(
    compile_sample_native("record_cons_list"),
    compile_sample_erlang("record_cons_list"),
  )
}

pub fn record_detructure_native_test() {
  expect_equal_string(
    run_sample_native("record_detructure"),
    expected_output("record_detructure"),
  )
}

pub fn record_detructure_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_detructure"),
    expected_output("record_detructure"),
  )
}

pub fn record_detructure_diff_test() {
  expect_equal_string(
    compile_sample_native("record_detructure"),
    compile_sample_erlang("record_detructure"),
  )
}

pub fn record_labels_native_test() {
  expect_equal_string(
    run_sample_native("record_labels"),
    expected_output("record_labels"),
  )
}

pub fn record_labels_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_labels"),
    expected_output("record_labels"),
  )
}

pub fn record_labels_diff_test() {
  expect_equal_string(
    compile_sample_native("record_labels"),
    compile_sample_erlang("record_labels"),
  )
}

pub fn record_mixed_native_test() {
  expect_equal_string(
    run_sample_native("record_mixed"),
    expected_output("record_mixed"),
  )
}

pub fn record_mixed_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_mixed"),
    expected_output("record_mixed"),
  )
}

pub fn record_mixed_diff_test() {
  expect_equal_string(
    compile_sample_native("record_mixed"),
    compile_sample_erlang("record_mixed"),
  )
}

pub fn record_nested_native_test() {
  expect_equal_string(
    run_sample_native("record_nested"),
    expected_output("record_nested"),
  )
}

pub fn record_nested_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_nested"),
    expected_output("record_nested"),
  )
}

pub fn record_nested_diff_test() {
  expect_equal_string(
    compile_sample_native("record_nested"),
    compile_sample_erlang("record_nested"),
  )
}

pub fn record_nested_match_native_test() {
  expect_equal_string(
    run_sample_native("record_nested_match"),
    expected_output("record_nested_match"),
  )
}

pub fn record_nested_match_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_nested_match"),
    expected_output("record_nested_match"),
  )
}

pub fn record_nested_match_diff_test() {
  expect_equal_string(
    compile_sample_native("record_nested_match"),
    compile_sample_erlang("record_nested_match"),
  )
}

pub fn record_pattern_labels_native_test() {
  expect_equal_string(
    run_sample_native("record_pattern_labels"),
    expected_output("record_pattern_labels"),
  )
}

pub fn record_pattern_labels_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_pattern_labels"),
    expected_output("record_pattern_labels"),
  )
}

pub fn record_pattern_labels_diff_test() {
  expect_equal_string(
    compile_sample_native("record_pattern_labels"),
    compile_sample_erlang("record_pattern_labels"),
  )
}

pub fn record_recursive_native_test() {
  expect_equal_string(
    run_sample_native("record_recursive"),
    expected_output("record_recursive"),
  )
}

pub fn record_recursive_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_recursive"),
    expected_output("record_recursive"),
  )
}

pub fn record_recursive_diff_test() {
  expect_equal_string(
    compile_sample_native("record_recursive"),
    compile_sample_erlang("record_recursive"),
  )
}

pub fn record_update_example_native_test() {
  expect_equal_string(
    run_sample_native("record_update_example"),
    expected_output("record_update_example"),
  )
}

pub fn record_update_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("record_update_example"),
    expected_output("record_update_example"),
  )
}

pub fn record_update_example_diff_test() {
  expect_equal_string(
    compile_sample_native("record_update_example"),
    compile_sample_erlang("record_update_example"),
  )
}

pub fn recursive_record_access_native_test() {
  expect_equal_string(
    run_sample_native("recursive_record_access"),
    expected_output("recursive_record_access"),
  )
}

pub fn recursive_record_access_erlang_test() {
  expect_equal_string(
    run_sample_erlang("recursive_record_access"),
    expected_output("recursive_record_access"),
  )
}

pub fn recursive_record_access_diff_test() {
  expect_equal_string(
    compile_sample_native("recursive_record_access"),
    compile_sample_erlang("recursive_record_access"),
  )
}

pub fn red_black_native_test() {
  expect_equal_string(
    run_sample_native("red_black"),
    expected_output("red_black"),
  )
}

pub fn red_black_erlang_test() {
  expect_equal_string(
    run_sample_erlang("red_black"),
    expected_output("red_black"),
  )
}

pub fn red_black_diff_test() {
  expect_equal_string(
    compile_sample_native("red_black"),
    compile_sample_erlang("red_black"),
  )
}

pub fn reserved_words_test_native_test() {
  expect_equal_string(
    run_sample_native("reserved_words_test"),
    expected_output("reserved_words_test"),
  )
}

pub fn reserved_words_test_erlang_test() {
  expect_equal_string(
    run_sample_erlang("reserved_words_test"),
    expected_output("reserved_words_test"),
  )
}

pub fn reserved_words_test_diff_test() {
  expect_equal_string(
    compile_sample_native("reserved_words_test"),
    compile_sample_erlang("reserved_words_test"),
  )
}

pub fn result_native_test() {
  expect_equal_string(run_sample_native("result"), expected_output("result"))
}

pub fn result_erlang_test() {
  expect_equal_string(run_sample_erlang("result"), expected_output("result"))
}

pub fn result_diff_test() {
  expect_equal_string(
    compile_sample_native("result"),
    compile_sample_erlang("result"),
  )
}

pub fn shadowed_variables_test_native_test() {
  expect_equal_string(
    run_sample_native("shadowed_variables_test"),
    expected_output("shadowed_variables_test"),
  )
}

pub fn shadowed_variables_test_erlang_test() {
  expect_equal_string(
    run_sample_erlang("shadowed_variables_test"),
    expected_output("shadowed_variables_test"),
  )
}

pub fn shadowed_variables_test_diff_test() {
  expect_equal_string(
    compile_sample_native("shadowed_variables_test"),
    compile_sample_erlang("shadowed_variables_test"),
  )
}

pub fn string_example_native_test() {
  expect_equal_string(
    run_sample_native("string_example"),
    expected_output("string_example"),
  )
}

pub fn string_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("string_example"),
    expected_output("string_example"),
  )
}

pub fn string_example_diff_test() {
  expect_equal_string(
    compile_sample_native("string_example"),
    compile_sample_erlang("string_example"),
  )
}

pub fn todo_panic_native_test() {
  expect_equal_string(
    run_sample_native("todo_panic"),
    expected_output("todo_panic"),
  )
}

pub fn todo_panic_erlang_test() {
  expect_equal_string(
    run_sample_erlang("todo_panic"),
    expected_output("todo_panic"),
  )
}

pub fn todo_panic_diff_test() {
  expect_equal_string(
    compile_sample_native("todo_panic"),
    compile_sample_erlang("todo_panic"),
  )
}

pub fn try_fold_example_native_test() {
  expect_equal_string(
    run_sample_native("try_fold_example"),
    expected_output("try_fold_example"),
  )
}

pub fn try_fold_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("try_fold_example"),
    expected_output("try_fold_example"),
  )
}

pub fn try_fold_example_diff_test() {
  expect_equal_string(
    compile_sample_native("try_fold_example"),
    compile_sample_erlang("try_fold_example"),
  )
}

pub fn tuple_example_native_test() {
  expect_equal_string(
    run_sample_native("tuple_example"),
    expected_output("tuple_example"),
  )
}

pub fn tuple_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("tuple_example"),
    expected_output("tuple_example"),
  )
}

pub fn tuple_example_diff_test() {
  expect_equal_string(
    compile_sample_native("tuple_example"),
    compile_sample_erlang("tuple_example"),
  )
}

pub fn type_alias_example_native_test() {
  expect_equal_string(
    run_sample_native("type_alias_example"),
    expected_output("type_alias_example"),
  )
}

pub fn type_alias_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("type_alias_example"),
    expected_output("type_alias_example"),
  )
}

pub fn type_alias_example_diff_test() {
  expect_equal_string(
    compile_sample_native("type_alias_example"),
    compile_sample_erlang("type_alias_example"),
  )
}

pub fn use_example_native_test() {
  expect_equal_string(
    run_sample_native("use_example"),
    expected_output("use_example"),
  )
}

pub fn use_example_erlang_test() {
  expect_equal_string(
    run_sample_erlang("use_example"),
    expected_output("use_example"),
  )
}

pub fn use_example_diff_test() {
  expect_equal_string(
    compile_sample_native("use_example"),
    compile_sample_erlang("use_example"),
  )
}
