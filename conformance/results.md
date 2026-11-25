# Conformance results

**65 of 215** runnable tests pass (215 selected from OCaml 5.5.2's test suite).

| Outcome | Tests |
|---|---|
| missing primitive | 130 |
| pass | 65 |
| out of memory | 16 |
| wrong result | 3 |
| time limit | 1 |

## Missing primitives

| Name | Tests |
|---|---|
| `caml_obj_tag` | 37 |
| `caml_alloc_dummy` | 17 |
| `caml_ba_create` | 14 |
| `caml_obj_block` | 13 |
| `caml_sys_open` | 5 |
| `caml_sys_temp_dir_name` | 5 |
| `caml_gc_minor_words` | 3 |
| `caml_alloc_dummy_lazy` | 3 |
| `caml_sys_argv` | 3 |
| `caml_floatarray_create` | 3 |
| `caml_ml_condition_new` | 3 |
| `caml_weak_create` | 3 |
| `caml_final_register_called_without_value` | 2 |
| `caml_gc_counters` | 2 |
| `caml_alloc_stack` | 2 |
| `caml_ml_set_buffered` | 2 |
| `caml_array_create_float` | 1 |
| `caml_gc_full_major` | 1 |
| `caml_sys_remove` | 1 |
| `caml_get_exception_raw_backtrace` | 1 |
| `caml_marshal_data_size` | 1 |
| `caml_output_value_to_string` | 1 |
| `caml_obj_with_tag` | 1 |
| `caml_sys_random_seed` | 1 |
| `caml_array_of_uniform_array` | 1 |
| `caml_gc_tweak_get` | 1 |
| `caml_ml_seek_in_64` | 1 |
| `caml_bswap16` | 1 |
| `caml_gc_minor` | 1 |

## All tests

| Test | Outcome | Detail |
|---|---|---|
| `array-functions/test` | missing primitive | caml_array_create_float |
| `array-functions/test_iarray` | pass |  |
| `basic-float/float_compare` | pass |  |
| `basic-float/float_literals` | pass |  |
| `basic-float/tfloat_hex` | missing primitive | caml_obj_tag |
| `basic-float/tfloat_record` | pass |  |
| `basic-float/zero_sized_float_arrays` | pass |  |
| `basic-modules/pr11186` | pass |  |
| `basic-modules/recursive_module_init` | missing primitive | caml_obj_block |
| `basic-more/pr10294` | pass |  |
| `basic-more/pr7683` | pass |  |
| `basic-more/simplif_under_lambda` | missing primitive | caml_final_register_called_without_value |
| `basic/arrays` | missing primitive | caml_gc_full_major |
| `basic/bigints` | pass |  |
| `basic/boxedints` | out of memory |  |
| `basic/divint` | time limit |  |
| `basic/equality` | out of memory |  |
| `basic/eval_order_1` | pass |  |
| `basic/eval_order_2` | pass |  |
| `basic/eval_order_3` | pass |  |
| `basic/eval_order_4` | pass |  |
| `basic/eval_order_6` | pass |  |
| `basic/eval_order_7` | pass |  |
| `basic/eval_order_8` | pass |  |
| `basic/eval_order_9` | pass |  |
| `basic/eval_order_pr10283` | pass |  |
| `basic/float` | pass |  |
| `basic/float_physical_equality` | pass |  |
| `basic/includestruct` | missing primitive | caml_obj_block |
| `basic/localexn` | pass |  |
| `basic/localfunction` | missing primitive | caml_gc_counters |
| `basic/maps` | pass |  |
| `basic/min_int` | pass |  |
| `basic/objects` | missing primitive | caml_obj_block |
| `basic/patmatch` | wrong result | status 2, expected 0; stdout differs; Called from Dune__exe__Zinc in file "bin/zinc.ml", line 257, characters 16-34 |
| `basic/pr7253` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Basic__pr7253.My_exception |
| `basic/pr7533` | pass |  |
| `basic/pr7657` | pass |  |
| `basic/recvalues` | missing primitive | caml_alloc_dummy |
| `basic/sets` | pass |  |
| `basic/stringmatch` | pass |  |
| `basic/switch_opts` | pass |  |
| `basic/tailcalls` | missing primitive | caml_alloc_dummy |
| `basic/trigraph` | pass |  |
| `basic/tuple_match` | missing primitive | caml_gc_minor_words |
| `basic/zero_divided_by_n` | pass |  |
| `effect-syntax/coroutines` | missing primitive | caml_obj_tag |
| `effect-syntax/iterators` | missing primitive | caml_obj_tag |
| `effect-syntax/resume_exn` | missing primitive | caml_obj_tag |
| `effect-syntax/shallow2deep` | missing primitive | caml_obj_tag |
| `effect-syntax/test1` | missing primitive | caml_alloc_stack |
| `effect-syntax/test10` | missing primitive | caml_obj_tag |
| `effect-syntax/test11` | missing primitive | caml_obj_tag |
| `effect-syntax/test2` | missing primitive | caml_obj_tag |
| `effect-syntax/test3` | missing primitive | caml_alloc_stack |
| `effect-syntax/test4` | missing primitive | caml_obj_tag |
| `effect-syntax/test5` | missing primitive | caml_obj_tag |
| `effect-syntax/test6` | missing primitive | caml_obj_tag |
| `effect-syntax/tutorial` | missing primitive | caml_obj_tag |
| `effects/cmphash` | missing primitive | caml_obj_tag |
| `effects/evenodd` | missing primitive | caml_obj_tag |
| `effects/manylive` | missing primitive | caml_ba_create |
| `effects/marshal` | missing primitive | caml_obj_tag |
| `effects/overflow` | missing primitive | caml_obj_tag |
| `effects/partial` | missing primitive | caml_obj_tag |
| `effects/reperform` | missing primitive | caml_obj_tag |
| `effects/sched` | missing primitive | caml_obj_tag |
| `effects/shallow_state` | missing primitive | caml_obj_tag |
| `effects/shallow_state_io` | missing primitive | caml_obj_tag |
| `effects/test1` | missing primitive | caml_obj_tag |
| `effects/test10` | missing primitive | caml_obj_tag |
| `effects/test11` | missing primitive | caml_obj_tag |
| `effects/test2` | missing primitive | caml_obj_tag |
| `effects/test3` | missing primitive | caml_obj_tag |
| `effects/test4` | missing primitive | caml_obj_tag |
| `effects/test5` | missing primitive | caml_obj_tag |
| `effects/test6` | missing primitive | caml_obj_tag |
| `effects/test_lazy` | missing primitive | caml_obj_tag |
| `effects/used_cont` | missing primitive | caml_obj_tag |
| `exotic-syntax/exotic` | missing primitive | caml_obj_block |
| `extension-constructor/test` | missing primitive | caml_obj_tag |
| `float-unboxing/bug13448` | pass |  |
| `float-unboxing/bug13448bis` | pass |  |
| `float-unboxing/unbox_under_assign` | pass |  |
| `generalized-open/accepted_batch` | pass |  |
| `lazy/lazy10` | missing primitive | caml_obj_tag |
| `lazy/lazy9` | missing primitive | caml_alloc_dummy_lazy |
| `letrec-compilation/backreferences` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/class_1` | missing primitive | caml_obj_block |
| `letrec-compilation/class_2` | missing primitive | caml_obj_block |
| `letrec-compilation/evaluation_order_1` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/evaluation_order_2` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/evaluation_order_3` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/float_block_1` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/generic_array` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/labels` | pass |  |
| `letrec-compilation/lazy_` | missing primitive | caml_alloc_dummy_lazy |
| `letrec-compilation/lists` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/mixing_value_closures_1` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/mixing_value_closures_2` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/mutual_functions` | pass |  |
| `letrec-compilation/nested` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/nested2` | pass |  |
| `letrec-compilation/pr12153_miscompilation_of_recursive_atoms` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/pr4989` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/pr8681` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/record_with` | missing primitive | caml_alloc_dummy |
| `letrec-compilation/ref` | missing primitive | caml_alloc_dummy |
| `lexing/newlines` | pass |  |
| `lib-arg/testarg` | missing primitive | caml_sys_remove |
| `lib-atomic/test_atomic` | pass |  |
| `lib-bool/test` | pass |  |
| `lib-buffer/test` | out of memory |  |
| `lib-bytes-utf/test` | out of memory |  |
| `lib-bytes/binary` | missing primitive | caml_obj_tag |
| `lib-channels/bigarrays` | missing primitive | caml_sys_open |
| `lib-channels/buffered` | missing primitive | caml_ml_set_buffered |
| `lib-channels/close_in` | missing primitive | caml_sys_argv |
| `lib-channels/in_channel_length` | missing primitive | caml_sys_open |
| `lib-channels/input_lines` | missing primitive | caml_sys_open |
| `lib-channels/seek_in` | missing primitive | caml_sys_open |
| `lib-char/test` | pass |  |
| `lib-dynarray/heap_sort` | out of memory |  |
| `lib-dynarray/test` | missing primitive | caml_floatarray_create |
| `lib-filename/extension` | missing primitive | caml_sys_temp_dir_name |
| `lib-filename/null` | missing primitive | caml_sys_temp_dir_name |
| `lib-filename/suffix` | missing primitive | caml_sys_temp_dir_name |
| `lib-filename/temp` | missing primitive | caml_sys_temp_dir_name |
| `lib-float/test` | missing primitive | caml_floatarray_create |
| `lib-floatarray/floatarray` | missing primitive | caml_floatarray_create |
| `lib-format/domains` | missing primitive | caml_ml_condition_new |
| `lib-format/mc_pr586_par` | missing primitive | caml_ml_condition_new |
| `lib-format/mc_pr586_par2` | missing primitive | caml_ml_condition_new |
| `lib-format/pp_print_custom_break` | pass |  |
| `lib-format/print_if_newline` | pass |  |
| `lib-fun/test` | missing primitive | caml_get_exception_raw_backtrace |
| `lib-hashtbl/compatibility` | missing primitive | caml_marshal_data_size |
| `lib-hashtbl/hfun` | pass |  |
| `lib-hashtbl/htbl` | out of memory |  |
| `lib-int32/test` | missing primitive | caml_ba_create |
| `lib-int64/issue9460` | pass |  |
| `lib-int64/test` | missing primitive | caml_ba_create |
| `lib-int/test` | missing primitive | caml_ba_create |
| `lib-list/test` | out of memory |  |
| `lib-marshal/intern_final` | missing primitive | caml_sys_open |
| `lib-marshal/marshal_bigarray` | missing primitive | caml_ba_create |
| `lib-nativeint/test` | missing primitive | caml_ba_create |
| `lib-obj/new_obj` | missing primitive | caml_obj_block |
| `lib-obj/reachable_words` | missing primitive | caml_ba_create |
| `lib-obj/reachable_words_bug` | missing primitive | caml_output_value_to_string |
| `lib-obj/with_tag` | missing primitive | caml_obj_with_tag |
| `lib-option/test` | pass |  |
| `lib-pair/test` | pass |  |
| `lib-pqueue/test` | missing primitive | caml_obj_block |
| `lib-queue/test` | pass |  |
| `lib-random/chi2` | missing primitive | caml_ba_create |
| `lib-random/compat_32_64` | missing primitive | caml_ba_create |
| `lib-random/selfinit` | missing primitive | caml_sys_random_seed |
| `lib-random/testvectors` | missing primitive | caml_ba_create |
| `lib-result/test` | pass |  |
| `lib-seq/test` | missing primitive | caml_obj_block |
| `lib-set/testmap` | missing primitive | caml_ba_create |
| `lib-set/testset` | missing primitive | caml_ba_create |
| `lib-stack/test` | pass |  |
| `lib-string/binary` | missing primitive | caml_obj_tag |
| `lib-string/test_string` | out of memory |  |
| `lib-sys/immediate64` | pass |  |
| `lib-sys/opaque` | missing primitive | caml_gc_minor_words |
| `lib-sys/rename` | missing primitive | caml_sys_temp_dir_name |
| `lib-uchar/test` | pass |  |
| `local-functions/tupled` | pass |  |
| `local-functions/tupled2` | missing primitive | caml_array_of_uniform_array |
| `match-exception/allocation` | missing primitive | caml_gc_counters |
| `match-exception/exception_propagation` | pass |  |
| `match-exception/identifier_sharing` | pass |  |
| `match-exception/match_failure` | pass |  |
| `match-exception/nested_handlers` | pass |  |
| `match-exception/raise_from_success_continuation` | pass |  |
| `match-exception/streams` | missing primitive | caml_obj_tag |
| `match-exception/tail_calls` | pass |  |
| `misc/bdd` | out of memory |  |
| `misc/boyer` | out of memory |  |
| `misc/fib` | missing primitive | caml_sys_argv |
| `misc/gc_mark_stack_overflow` | out of memory |  |
| `misc/gctweaks` | missing primitive | caml_gc_tweak_get |
| `misc/gcwords` | missing primitive | caml_gc_minor_words |
| `misc/gpr1370` | pass |  |
| `misc/hamming` | missing primitive | caml_alloc_dummy_lazy |
| `misc/nucleic` | wrong result | status 2, expected 0; stdout differs; Called from Dune__exe__Zinc in file "bin/zinc.ml", line 257, characters 16-34 |
| `misc/sieve` | missing primitive | caml_ml_seek_in_64 |
| `misc/sort_sub` | missing primitive | caml_ba_create |
| `misc/sorts` | out of memory |  |
| `misc/takc` | pass |  |
| `misc/taku` | pass |  |
| `ppx-attributes/warning` | missing primitive | caml_obj_block |
| `prim-bswap/bswap` | missing primitive | caml_bswap16 |
| `runtime-objects/Tests` | missing primitive | caml_obj_block |
| `runtime-objects/toplevel_lets` | missing primitive | caml_obj_block |
| `syntactic-arity/syntactic_arity` | missing primitive | caml_obj_tag |
| `tmc/try_with` | pass |  |
| `translprim/comparison_optim` | pass |  |
| `translprim/sendcache` | missing primitive | caml_obj_block |
| `weak-ephe-final/ephe_custom` | missing primitive | caml_weak_create |
| `weak-ephe-final/ephe_infix` | missing primitive | caml_weak_create |
| `weak-ephe-final/ephetest` | missing primitive | caml_gc_minor |
| `weak-ephe-final/ephetest2` | out of memory |  |
| `weak-ephe-final/ephetest3` | out of memory |  |
| `weak-ephe-final/ephetest_par` | pass |  |
| `weak-ephe-final/finaliser` | out of memory |  |
| `weak-ephe-final/finaliser2` | missing primitive | caml_ml_set_buffered |
| `weak-ephe-final/finaliser_handover` | missing primitive | caml_sys_argv |
| `weak-ephe-final/pr12001` | missing primitive | caml_final_register_called_without_value |
| `weak-ephe-final/weaklifetime` | missing primitive | caml_ba_create |
| `weak-ephe-final/weaklifetime2` | out of memory |  |
| `weak-ephe-final/weaktest` | missing primitive | caml_weak_create |
