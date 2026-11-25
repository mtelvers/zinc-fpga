# Conformance results

**95 of 215** runnable tests pass (215 selected from OCaml 5.5.2's test suite).

| Outcome | Tests |
|---|---|
| pass | 95 |
| missing primitive | 83 |
| out of memory | 20 |
| wrong result | 8 |
| time limit | 7 |
| missing opcode | 2 |

## Missing primitives

| Name | Tests |
|---|---|
| `caml_alloc_stack` | 30 |
| `caml_lazy_update_to_forcing` | 9 |
| `caml_sys_open` | 7 |
| `caml_md5_bytes` | 6 |
| `caml_array_blit` | 4 |
| `caml_domain_spawn` | 4 |
| `caml_final_register_called_without_value` | 3 |
| `caml_set_oo_id` | 3 |
| `caml_weak_create` | 3 |
| `caml_sys_remove` | 2 |
| `caml_array_fill` | 1 |
| `caml_array_sub` | 1 |
| `caml_signbit_float` | 1 |
| `caml_restore_raw_backtrace` | 1 |
| `caml_marshal_data_size` | 1 |
| `caml_obj_reachable_words` | 1 |
| `caml_output_value_to_string` | 1 |
| `caml_final_register` | 1 |
| `caml_array_of_uniform_array` | 1 |
| `caml_ml_seek_in_64` | 1 |
| `caml_bswap` | 1 |
| `caml_ephe_create` | 1 |

## Missing opcodes

| Name | Tests |
|---|---|
| `PERFORM` | 2 |

## All tests

| Test | Outcome | Detail |
|---|---|---|
| `array-functions/test` | missing primitive | caml_array_fill |
| `array-functions/test_iarray` | pass |  |
| `basic-float/float_compare` | pass |  |
| `basic-float/float_literals` | pass |  |
| `basic-float/tfloat_hex` | pass |  |
| `basic-float/tfloat_record` | pass |  |
| `basic-float/zero_sized_float_arrays` | pass |  |
| `basic-modules/pr11186` | pass |  |
| `basic-modules/recursive_module_init` | missing primitive | caml_lazy_update_to_forcing |
| `basic-more/pr10294` | pass |  |
| `basic-more/pr7683` | pass |  |
| `basic-more/simplif_under_lambda` | missing primitive | caml_final_register_called_without_value |
| `basic/arrays` | missing primitive | caml_array_sub |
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
| `basic/includestruct` | missing primitive | caml_set_oo_id |
| `basic/localexn` | pass |  |
| `basic/localfunction` | pass |  |
| `basic/maps` | pass |  |
| `basic/min_int` | pass |  |
| `basic/objects` | missing primitive | caml_set_oo_id |
| `basic/patmatch` | wrong result | status 2, expected 0; stdout differs; Called from Dune__exe__Zinc in file "bin/zinc.ml", line 257, characters 16-34 |
| `basic/pr7253` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Basic__pr7253.My_exception |
| `basic/pr7533` | pass |  |
| `basic/pr7657` | pass |  |
| `basic/recvalues` | pass |  |
| `basic/sets` | pass |  |
| `basic/stringmatch` | pass |  |
| `basic/switch_opts` | pass |  |
| `basic/tailcalls` | time limit |  |
| `basic/trigraph` | wrong result | stdout differs |
| `basic/tuple_match` | pass |  |
| `basic/zero_divided_by_n` | pass |  |
| `effect-syntax/coroutines` | missing primitive | caml_alloc_stack |
| `effect-syntax/iterators` | missing primitive | caml_alloc_stack |
| `effect-syntax/resume_exn` | missing primitive | caml_alloc_stack |
| `effect-syntax/shallow2deep` | missing primitive | caml_alloc_stack |
| `effect-syntax/test1` | missing primitive | caml_alloc_stack |
| `effect-syntax/test10` | missing primitive | caml_alloc_stack |
| `effect-syntax/test11` | missing primitive | caml_alloc_stack |
| `effect-syntax/test2` | missing primitive | caml_alloc_stack |
| `effect-syntax/test3` | missing primitive | caml_alloc_stack |
| `effect-syntax/test4` | missing primitive | caml_alloc_stack |
| `effect-syntax/test5` | missing primitive | caml_alloc_stack |
| `effect-syntax/test6` | missing opcode | PERFORM |
| `effect-syntax/tutorial` | missing primitive | caml_alloc_stack |
| `effects/cmphash` | missing primitive | caml_alloc_stack |
| `effects/evenodd` | missing primitive | caml_alloc_stack |
| `effects/manylive` | time limit |  |
| `effects/marshal` | missing primitive | caml_alloc_stack |
| `effects/overflow` | missing primitive | caml_alloc_stack |
| `effects/partial` | missing primitive | caml_alloc_stack |
| `effects/reperform` | missing primitive | caml_alloc_stack |
| `effects/sched` | missing primitive | caml_alloc_stack |
| `effects/shallow_state` | missing primitive | caml_alloc_stack |
| `effects/shallow_state_io` | missing primitive | caml_alloc_stack |
| `effects/test1` | missing primitive | caml_alloc_stack |
| `effects/test10` | missing primitive | caml_alloc_stack |
| `effects/test11` | missing primitive | caml_alloc_stack |
| `effects/test2` | missing primitive | caml_alloc_stack |
| `effects/test3` | missing primitive | caml_alloc_stack |
| `effects/test4` | missing primitive | caml_alloc_stack |
| `effects/test5` | missing primitive | caml_alloc_stack |
| `effects/test6` | missing opcode | PERFORM |
| `effects/test_lazy` | missing primitive | caml_alloc_stack |
| `effects/used_cont` | missing primitive | caml_alloc_stack |
| `exotic-syntax/exotic` | missing primitive | caml_array_blit |
| `extension-constructor/test` | pass |  |
| `float-unboxing/bug13448` | pass |  |
| `float-unboxing/bug13448bis` | pass |  |
| `float-unboxing/unbox_under_assign` | pass |  |
| `generalized-open/accepted_batch` | pass |  |
| `lazy/lazy10` | missing primitive | caml_lazy_update_to_forcing |
| `lazy/lazy9` | missing primitive | caml_lazy_update_to_forcing |
| `letrec-compilation/backreferences` | pass |  |
| `letrec-compilation/class_1` | pass |  |
| `letrec-compilation/class_2` | pass |  |
| `letrec-compilation/evaluation_order_1` | pass |  |
| `letrec-compilation/evaluation_order_2` | pass |  |
| `letrec-compilation/evaluation_order_3` | pass |  |
| `letrec-compilation/float_block_1` | pass |  |
| `letrec-compilation/generic_array` | pass |  |
| `letrec-compilation/labels` | pass |  |
| `letrec-compilation/lazy_` | missing primitive | caml_lazy_update_to_forcing |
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
| `lib-buffer/test` | out of memory |  |
| `lib-bytes-utf/test` | out of memory |  |
| `lib-bytes/binary` | missing primitive | caml_lazy_update_to_forcing |
| `lib-channels/bigarrays` | missing primitive | caml_sys_open |
| `lib-channels/buffered` | wrong result | stdout differs; stderr 4 |
| `lib-channels/close_in` | missing primitive | caml_sys_open |
| `lib-channels/in_channel_length` | missing primitive | caml_sys_open |
| `lib-channels/input_lines` | missing primitive | caml_sys_open |
| `lib-channels/seek_in` | missing primitive | caml_sys_open |
| `lib-char/test` | pass |  |
| `lib-dynarray/heap_sort` | out of memory |  |
| `lib-dynarray/test` | out of memory |  |
| `lib-filename/extension` | pass |  |
| `lib-filename/null` | missing primitive | caml_sys_open |
| `lib-filename/suffix` | pass |  |
| `lib-filename/temp` | missing primitive | caml_md5_bytes |
| `lib-float/test` | missing primitive | caml_signbit_float |
| `lib-floatarray/floatarray` | out of memory |  |
| `lib-format/domains` | missing primitive | caml_domain_spawn |
| `lib-format/mc_pr586_par` | missing primitive | caml_domain_spawn |
| `lib-format/mc_pr586_par2` | missing primitive | caml_domain_spawn |
| `lib-format/pp_print_custom_break` | pass |  |
| `lib-format/print_if_newline` | pass |  |
| `lib-fun/test` | missing primitive | caml_restore_raw_backtrace |
| `lib-hashtbl/compatibility` | missing primitive | caml_marshal_data_size |
| `lib-hashtbl/hfun` | pass |  |
| `lib-hashtbl/htbl` | out of memory |  |
| `lib-int32/test` | time limit |  |
| `lib-int64/issue9460` | pass |  |
| `lib-int64/test` | time limit |  |
| `lib-int/test` | pass |  |
| `lib-list/test` | out of memory |  |
| `lib-marshal/intern_final` | missing primitive | caml_sys_open |
| `lib-marshal/marshal_bigarray` | out of memory |  |
| `lib-nativeint/test` | time limit |  |
| `lib-obj/new_obj` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Failure("Expected failure for custom block") |
| `lib-obj/reachable_words` | missing primitive | caml_obj_reachable_words |
| `lib-obj/reachable_words_bug` | missing primitive | caml_output_value_to_string |
| `lib-obj/with_tag` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Assert_failure("lib-obj__with_tag.ml", 27, 2) |
| `lib-option/test` | pass |  |
| `lib-pair/test` | pass |  |
| `lib-pqueue/test` | missing primitive | caml_array_blit |
| `lib-queue/test` | pass |  |
| `lib-random/chi2` | time limit |  |
| `lib-random/compat_32_64` | pass |  |
| `lib-random/selfinit` | missing primitive | caml_md5_bytes |
| `lib-random/testvectors` | pass |  |
| `lib-result/test` | pass |  |
| `lib-seq/test` | missing primitive | caml_lazy_update_to_forcing |
| `lib-set/testmap` | missing primitive | caml_md5_bytes |
| `lib-set/testset` | missing primitive | caml_md5_bytes |
| `lib-stack/test` | pass |  |
| `lib-string/binary` | missing primitive | caml_lazy_update_to_forcing |
| `lib-string/test_string` | out of memory |  |
| `lib-sys/immediate64` | pass |  |
| `lib-sys/opaque` | missing primitive | caml_final_register |
| `lib-sys/rename` | missing primitive | caml_sys_remove |
| `lib-uchar/test` | pass |  |
| `local-functions/tupled` | pass |  |
| `local-functions/tupled2` | missing primitive | caml_array_of_uniform_array |
| `match-exception/allocation` | pass |  |
| `match-exception/exception_propagation` | pass |  |
| `match-exception/identifier_sharing` | pass |  |
| `match-exception/match_failure` | pass |  |
| `match-exception/nested_handlers` | pass |  |
| `match-exception/raise_from_success_continuation` | pass |  |
| `match-exception/streams` | missing primitive | caml_lazy_update_to_forcing |
| `match-exception/tail_calls` | pass |  |
| `misc/bdd` | out of memory |  |
| `misc/boyer` | out of memory |  |
| `misc/fib` | pass |  |
| `misc/gc_mark_stack_overflow` | out of memory |  |
| `misc/gctweaks` | wrong result | status 2, expected 0; stdout differs; Fatal error: exception Assert_failure("misc__gctweaks.ml", 12, 10) |
| `misc/gcwords` | out of memory |  |
| `misc/gpr1370` | pass |  |
| `misc/hamming` | missing primitive | caml_lazy_update_to_forcing |
| `misc/nucleic` | wrong result | status 2, expected 0; stdout differs; Called from Dune__exe__Zinc in file "bin/zinc.ml", line 257, characters 16-34 |
| `misc/sieve` | missing primitive | caml_ml_seek_in_64 |
| `misc/sort_sub` | missing primitive | caml_md5_bytes |
| `misc/sorts` | out of memory |  |
| `misc/takc` | pass |  |
| `misc/taku` | pass |  |
| `ppx-attributes/warning` | pass |  |
| `prim-bswap/bswap` | missing primitive | caml_bswap |
| `runtime-objects/Tests` | missing primitive | caml_array_blit |
| `runtime-objects/toplevel_lets` | missing primitive | caml_array_blit |
| `syntactic-arity/syntactic_arity` | pass |  |
| `tmc/try_with` | pass |  |
| `translprim/comparison_optim` | pass |  |
| `translprim/sendcache` | missing primitive | caml_set_oo_id |
| `weak-ephe-final/ephe_custom` | missing primitive | caml_weak_create |
| `weak-ephe-final/ephe_infix` | missing primitive | caml_weak_create |
| `weak-ephe-final/ephetest` | missing primitive | caml_ephe_create |
| `weak-ephe-final/ephetest2` | out of memory |  |
| `weak-ephe-final/ephetest3` | out of memory |  |
| `weak-ephe-final/ephetest_par` | pass |  |
| `weak-ephe-final/finaliser` | out of memory |  |
| `weak-ephe-final/finaliser2` | missing primitive | caml_final_register_called_without_value |
| `weak-ephe-final/finaliser_handover` | missing primitive | caml_domain_spawn |
| `weak-ephe-final/pr12001` | missing primitive | caml_final_register_called_without_value |
| `weak-ephe-final/weaklifetime` | missing primitive | caml_md5_bytes |
| `weak-ephe-final/weaklifetime2` | out of memory |  |
| `weak-ephe-final/weaktest` | missing primitive | caml_weak_create |
