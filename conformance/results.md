# Conformance results

**161 of 215** runnable tests pass (215 selected from OCaml 5.5.2's test suite).

| Outcome | Tests |
|---|---|
| pass | 161 |
| missing primitive | 20 |
| time limit | 17 |
| wrong result | 16 |
| out of memory | 1 |

## Missing primitives

| Name | Tests |
|---|---|
| `caml_domain_spawn` | 5 |
| `caml_output_value_to_string` | 4 |
| `caml_sys_remove` | 2 |
| `caml_string_hash` | 2 |
| `caml_ml_output_bigarray` | 1 |
| `caml_sys_mkdir` | 1 |
| `caml_floatarray_make` | 1 |
| `caml_output_value` | 1 |
| `caml_obj_reachable_words` | 1 |
| `caml_bytes_compare` | 1 |
| `caml_bswap` | 1 |

## All tests

| Test | Outcome | Detail |
|---|---|---|
| `array-functions/test` | pass |  |
| `array-functions/test_iarray` | pass |  |
| `basic-float/float_compare` | pass |  |
| `basic-float/float_literals` | pass |  |
| `basic-float/tfloat_hex` | pass |  |
| `basic-float/tfloat_record` | pass |  |
| `basic-float/zero_sized_float_arrays` | pass |  |
| `basic-modules/pr11186` | pass |  |
| `basic-modules/recursive_module_init` | pass |  |
| `basic-more/pr10294` | pass |  |
| `basic-more/pr7683` | pass |  |
| `basic-more/simplif_under_lambda` | wrong result | stdout differs |
| `basic/arrays` | pass |  |
| `basic/bigints` | pass |  |
| `basic/boxedints` | pass |  |
| `basic/divint` | pass |  |
| `basic/equality` | wrong result | status 121, expected 0; stdout differs |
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
| `basic/includestruct` | pass |  |
| `basic/localexn` | pass |  |
| `basic/localfunction` | pass |  |
| `basic/maps` | pass |  |
| `basic/min_int` | pass |  |
| `basic/objects` | pass |  |
| `basic/patmatch` | pass |  |
| `basic/pr7253` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Basic__pr7253.My_exception |
| `basic/pr7533` | pass |  |
| `basic/pr7657` | pass |  |
| `basic/recvalues` | pass |  |
| `basic/sets` | pass |  |
| `basic/stringmatch` | pass |  |
| `basic/switch_opts` | pass |  |
| `basic/tailcalls` | time limit |  |
| `basic/trigraph` | pass |  |
| `basic/tuple_match` | pass |  |
| `basic/zero_divided_by_n` | pass |  |
| `effect-syntax/coroutines` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Out_of_memory |
| `effect-syntax/iterators` | pass |  |
| `effect-syntax/resume_exn` | pass |  |
| `effect-syntax/shallow2deep` | pass |  |
| `effect-syntax/test1` | pass |  |
| `effect-syntax/test10` | pass |  |
| `effect-syntax/test11` | pass |  |
| `effect-syntax/test2` | pass |  |
| `effect-syntax/test3` | pass |  |
| `effect-syntax/test4` | pass |  |
| `effect-syntax/test5` | pass |  |
| `effect-syntax/test6` | pass |  |
| `effect-syntax/tutorial` | pass |  |
| `effects/cmphash` | pass |  |
| `effects/evenodd` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Out_of_memory |
| `effects/manylive` | pass |  |
| `effects/marshal` | missing primitive | caml_output_value_to_string |
| `effects/overflow` | pass |  |
| `effects/partial` | pass |  |
| `effects/reperform` | pass |  |
| `effects/sched` | pass |  |
| `effects/shallow_state` | pass |  |
| `effects/shallow_state_io` | pass |  |
| `effects/test1` | pass |  |
| `effects/test10` | pass |  |
| `effects/test11` | pass |  |
| `effects/test2` | pass |  |
| `effects/test3` | pass |  |
| `effects/test4` | pass |  |
| `effects/test5` | pass |  |
| `effects/test6` | pass |  |
| `effects/test_lazy` | missing primitive | caml_domain_spawn |
| `effects/used_cont` | pass |  |
| `exotic-syntax/exotic` | pass |  |
| `extension-constructor/test` | pass |  |
| `float-unboxing/bug13448` | pass |  |
| `float-unboxing/bug13448bis` | pass |  |
| `float-unboxing/unbox_under_assign` | pass |  |
| `generalized-open/accepted_batch` | pass |  |
| `lazy/lazy10` | pass |  |
| `lazy/lazy9` | pass |  |
| `letrec-compilation/backreferences` | pass |  |
| `letrec-compilation/class_1` | pass |  |
| `letrec-compilation/class_2` | pass |  |
| `letrec-compilation/evaluation_order_1` | pass |  |
| `letrec-compilation/evaluation_order_2` | pass |  |
| `letrec-compilation/evaluation_order_3` | pass |  |
| `letrec-compilation/float_block_1` | pass |  |
| `letrec-compilation/generic_array` | pass |  |
| `letrec-compilation/labels` | pass |  |
| `letrec-compilation/lazy_` | pass |  |
| `letrec-compilation/lists` | pass |  |
| `letrec-compilation/mixing_value_closures_1` | pass |  |
| `letrec-compilation/mixing_value_closures_2` | pass |  |
| `letrec-compilation/mutual_functions` | pass |  |
| `letrec-compilation/nested` | pass |  |
| `letrec-compilation/nested2` | pass |  |
| `letrec-compilation/pr12153_miscompilation_of_recursive_atoms` | pass |  |
| `letrec-compilation/pr4989` | pass |  |
| `letrec-compilation/pr8681` | pass |  |
| `letrec-compilation/record_with` | pass |  |
| `letrec-compilation/ref` | pass |  |
| `lexing/newlines` | pass |  |
| `lib-arg/testarg` | missing primitive | caml_sys_remove |
| `lib-atomic/test_atomic` | pass |  |
| `lib-bool/test` | pass |  |
| `lib-buffer/test` | time limit |  |
| `lib-bytes-utf/test` | out of memory |  |
| `lib-bytes/binary` | time limit |  |
| `lib-channels/bigarrays` | missing primitive | caml_ml_output_bigarray |
| `lib-channels/buffered` | pass |  |
| `lib-channels/close_in` | wrong result | status 2, expected 0; Fatal error: exception Sys_error("zinc: No such file or directory") |
| `lib-channels/in_channel_length` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception End_of_file |
| `lib-channels/input_lines` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Failure("list too short") |
| `lib-channels/seek_in` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception End_of_file |
| `lib-char/test` | pass |  |
| `lib-dynarray/heap_sort` | pass |  |
| `lib-dynarray/test` | time limit |  |
| `lib-filename/extension` | pass |  |
| `lib-filename/null` | pass |  |
| `lib-filename/suffix` | pass |  |
| `lib-filename/temp` | missing primitive | caml_sys_mkdir |
| `lib-float/test` | pass |  |
| `lib-floatarray/floatarray` | missing primitive | caml_floatarray_make |
| `lib-format/domains` | missing primitive | caml_domain_spawn |
| `lib-format/mc_pr586_par` | missing primitive | caml_domain_spawn |
| `lib-format/mc_pr586_par2` | missing primitive | caml_domain_spawn |
| `lib-format/pp_print_custom_break` | pass |  |
| `lib-format/print_if_newline` | pass |  |
| `lib-fun/test` | pass |  |
| `lib-hashtbl/compatibility` | pass |  |
| `lib-hashtbl/hfun` | pass |  |
| `lib-hashtbl/htbl` | missing primitive | caml_string_hash |
| `lib-int32/test` | pass |  |
| `lib-int64/issue9460` | pass |  |
| `lib-int64/test` | pass |  |
| `lib-int/test` | pass |  |
| `lib-list/test` | pass |  |
| `lib-marshal/intern_final` | missing primitive | caml_output_value |
| `lib-marshal/marshal_bigarray` | missing primitive | caml_output_value_to_string |
| `lib-nativeint/test` | pass |  |
| `lib-obj/new_obj` | pass |  |
| `lib-obj/reachable_words` | missing primitive | caml_obj_reachable_words |
| `lib-obj/reachable_words_bug` | missing primitive | caml_output_value_to_string |
| `lib-obj/with_tag` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Assert_failure("lib-obj__with_tag.ml", 27, 2) |
| `lib-option/test` | pass |  |
| `lib-pair/test` | pass |  |
| `lib-pqueue/test` | pass |  |
| `lib-queue/test` | pass |  |
| `lib-random/chi2` | time limit |  |
| `lib-random/compat_32_64` | pass |  |
| `lib-random/selfinit` | pass |  |
| `lib-random/testvectors` | pass |  |
| `lib-result/test` | pass |  |
| `lib-seq/test` | pass |  |
| `lib-set/testmap` | time limit |  |
| `lib-set/testset` | time limit |  |
| `lib-stack/test` | pass |  |
| `lib-string/binary` | time limit |  |
| `lib-string/test_string` | missing primitive | caml_string_hash |
| `lib-sys/immediate64` | pass |  |
| `lib-sys/opaque` | wrong result | stdout differs |
| `lib-sys/rename` | missing primitive | caml_sys_remove |
| `lib-uchar/test` | pass |  |
| `local-functions/tupled` | pass |  |
| `local-functions/tupled2` | pass |  |
| `match-exception/allocation` | pass |  |
| `match-exception/exception_propagation` | pass |  |
| `match-exception/identifier_sharing` | pass |  |
| `match-exception/match_failure` | pass |  |
| `match-exception/nested_handlers` | pass |  |
| `match-exception/raise_from_success_continuation` | pass |  |
| `match-exception/streams` | time limit |  |
| `match-exception/tail_calls` | pass |  |
| `misc/bdd` | pass |  |
| `misc/boyer` | pass |  |
| `misc/fib` | pass |  |
| `misc/gc_mark_stack_overflow` | pass |  |
| `misc/gctweaks` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Assert_failure("misc__gctweaks.ml", 12, 10) |
| `misc/gcwords` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Assert_failure("misc__gcwords.ml", 27, 2) |
| `misc/gpr1370` | pass |  |
| `misc/hamming` | time limit |  |
| `misc/nucleic` | time limit |  |
| `misc/sieve` | pass |  |
| `misc/sort_sub` | time limit |  |
| `misc/sorts` | missing primitive | caml_bytes_compare |
| `misc/takc` | pass |  |
| `misc/taku` | pass |  |
| `ppx-attributes/warning` | pass |  |
| `prim-bswap/bswap` | missing primitive | caml_bswap |
| `runtime-objects/Tests` | missing primitive | caml_output_value_to_string |
| `runtime-objects/toplevel_lets` | pass |  |
| `syntactic-arity/syntactic_arity` | pass |  |
| `tmc/try_with` | pass |  |
| `translprim/comparison_optim` | pass |  |
| `translprim/sendcache` | pass |  |
| `weak-ephe-final/ephe_custom` | pass |  |
| `weak-ephe-final/ephe_infix` | pass |  |
| `weak-ephe-final/ephetest` | wrong result | stdout differs |
| `weak-ephe-final/ephetest2` | time limit |  |
| `weak-ephe-final/ephetest3` | time limit |  |
| `weak-ephe-final/ephetest_par` | pass |  |
| `weak-ephe-final/finaliser` | pass |  |
| `weak-ephe-final/finaliser2` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Assert_failure("weak-ephe-final__finaliser2.ml", 15, 2) |
| `weak-ephe-final/finaliser_handover` | missing primitive | caml_domain_spawn |
| `weak-ephe-final/pr12001` | wrong result | stdout differs |
| `weak-ephe-final/weaklifetime` | time limit |  |
| `weak-ephe-final/weaklifetime2` | time limit |  |
| `weak-ephe-final/weaktest` | time limit |  |
