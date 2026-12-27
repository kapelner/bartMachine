# The machine code of the engine's hot functions

Written by `scripts/compiled_code_audit.py` (see its description); do not edit. What to do about the candidates, and what was tried, is in `DECISIONS.md` next to this file.

Compiler: g++ (Ubuntu 15.2.0-16ubuntu1) 15.2.0. Fits: `bench <records> <predictors> <trees> <iterations> [class] [ties]` for 200 5 50 8000, 1000 10 50 4000, 1000 10 200 1000, 20000 10 50 200, 200000 10 50 20, 500 300 50 4000, 1000 10 50 3000 class, 1000 10 50 4000 ties.


## Hot functions

Together they are 90% of the samples of every fit. New or changed since the last report: Chain::sample_latent_responses. No longer hot: Chain::complete_residuals, Chain::propose_prune, Chain::release.

| Function | Largest share | In | Code | Instructions |
|---|---|---|---|---|
| `avx2::next_residuals` | 30% | 20000 10 50 200 | same | 790 |
| `avx2::sum_at` | 28% | 20000 10 50 200 | same | 71 |
| `Chain::partition` | 16% | 200000 10 50 20 | same | 170 |
| `std::__introsort_loop<>)` | 16% | 200000 10 50 20 | same | 150 |
| `Chain::sample_tree` | 15% | 200000 10 50 20 | same | 377 |
| `SplitTabulator::count_without_ties` | 11% | 500 300 50 4000 | same | 73 |
| `avx2::split_sums` | 9% | 1000 10 50 4000 ties | same | 146 |
| `avx2::exp_4` | 8% | 1000 10 50 3000 class | same | 35 |
| `Chain::fill_daughter_records` | 7% | 1000 10 200 1000 | same | 141 |
| `avx2::add_fit` | 7% | 1000 10 50 3000 class | same | 251 |
| `parallel_blocks<>)` | 5% | 200000 10 50 20 | same | 504 |
| `Chain::few_records_show_growable` | 5% | 1000 10 50 4000 ties | same | 254 |
| `Chain::flatten` | 5% | 200 5 50 8000 | same | 250 |
| `Chain::sample_leaf_values` | 4% | 200 5 50 8000 | same | 70 |
| `Chain::propose_change` | 4% | 200 5 50 8000 | same | 361 |
| `boost::random::detail::unit_normal_distribution<>` | 4% | 1000 10 50 3000 class | same | 148 |
| `Chain::draw_split_value` | 4% | 500 300 50 4000 | same | 266 |
| `__memmove_avx_unaligned_erms` | 4% | 200 5 50 8000 | not in the engine |  |
| `avx2::split_block` | 4% | 500 300 50 4000 | same | 40 |
| `avx2::add_block` | 4% | 200 5 50 8000 | same | 13 |
| `Chain::set_sums` | 4% | 200 5 50 8000 | same | 58 |
| `Chain::ln_likelihood_ratio_grow` | 4% | 200 5 50 8000 | same | 145 |
| `avx2::normal_cdfs` | 4% | 1000 10 50 3000 class | same | 166 |
| `avx2::sum` | 4% | 200000 10 50 20 | same | 57 |
| `__gnu_cxx::__ops::_Iter_less_val)` | 4% | 200000 10 50 20 | same | 22 |
| `Rng::lower_truncated_gaussian` | 3% | 1000 10 50 3000 class | same | 91 |
| `same_splits` | 3% | 200 5 50 8000 | same | 53 |
| `Chain::keep_if_wanted` | 3% | 20000 10 50 200 | same | 106 |
| `avx2::label_records` | 2% | 1000 10 50 4000 | same | 72 |
| `dqrng::xoshiro256plusplus::next` | 2% | 1000 10 50 3000 class | same | 24 |
| `Chain::sample_latent_response` | 2% | 1000 10 50 3000 class | same | 78 |
| `ForestEvaluator::rank_splits` | 2% | 1000 10 50 3000 class | same | 727 |
| `Chain::can_split` | 2% | 500 300 50 4000 | same | 81 |
| `ForestEvaluator::evaluate` | 2% | 1000 10 50 3000 class | same | 459 |
| `forest_of_mean` | 2% | 200 5 50 8000 | same | 539 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 1% | 1000 10 50 3000 class | same | 142 |
| `Chain::response_sum` | 1% | 200 5 50 8000 | same | 26 |
| `SplitTabulator::tabulate` | 1% | 1000 10 50 4000 ties | same | 186 |
| `avx2::next_residuals_with<>` | 1% | 200 5 50 8000 | same | 83 |
| `SplitTabulator::find_candidate` | 1% | 1000 10 50 4000 ties | same | 158 |
| `Chain::accept` | 1% | 200 5 50 8000 | same | 168 |
| `Chain::sample_latent_responses` | 1% | 1000 10 50 3000 class | new | 36 |
| `Chain::propose_grow` | 1% | 200 5 50 8000 | same | 182 |
| `current` | 1% | 200 5 50 8000 | same | 39 |
| `_int_malloc` | 1% | 500 300 50 4000 | not in the engine |  |
| `Chain::number_leaves` | 1% | 1000 10 200 1000 | same | 42 |

## Innermost loops to look at

Only loops with something in them that may cost time. Not every one is a problem: a loop over nodes calls functions, and few records need no vectors.

### avx2::sum_at (same)

- `bart_kernels_vector.h:26`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _41 = *_40;)

### std::__introsort_loop<>) (same)

- `stl_heap.h:360`, 11 instructions: calls std::__adjust_heap<>)
- `stl_iterator.h:1340`, 14 instructions: calls std::__adjust_heap<>)

### Chain::sample_tree (same)

- `bart_chain.cpp:405`, 36 instructions: calls kernels, indirect call
- `bart_chain.cpp:412`, 28 instructions: scalar arithmetic on doubles (no vectype for stmt: _23 = *_22;)
- `bart_chain.cpp:418`, 11 instructions: scalar arithmetic on doubles (no vectype for stmt: _80 = *_79;)
- `bart_elementary.h:78`, 9 instructions: divides, scalar arithmetic on doubles (unsupported use in stmt.)
- `bart_chain.cpp:455`, 69 instructions: calls Chain::propose_change, calls Chain::reject, scalar arithmetic on doubles (unsupported use in stmt.; vectorization is not profitable.)

### avx2::split_sums (same)

- `bart_kernels_vector.h:198`, 23 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `bart_kernels_vector.h:198`, 22 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)

### Chain::fill_daughter_records (same)

- `bart_chain.cpp:971`, 35 instructions: calls std::forward_iterator_tag) x2, allocates
- `bart_chain.cpp:971`, 27 instructions: calls std::forward_iterator_tag), allocates

### avx2::add_fit (same)

- `bart_kernels_vector.h:213`, 7 instructions: scalar arithmetic on doubles

### parallel_blocks<>) (same)

- `bart_data.cpp:47`, 82 instructions: allocates x2, calls memcpy
- `bart_parallel.h:65`, 78 instructions: allocates x2, calls std::_Sp_counted_base<>::_M_release_last_use_cold, calls std::vector<>

### Chain::flatten (same)

- `bart_chain.cpp:355`, 86 instructions: allocates x2, calls memcpy
- `bart_chain.cpp:370`, 134 instructions: calls std::vector<> x6, allocates x2, calls memcpy
- `bart_chain.cpp:370`, 35 instructions: calls std::vector<> x4

### Chain::sample_leaf_values (same)

- `bart_chain.cpp:459`, 7 instructions: calls Chain::sample_leaf_values
- `bart_rng.h:30`, 19 instructions: calls boost::random::detail::unit_normal_distribution<>, calls sqrt, scalar arithmetic on doubles

### Chain::propose_change (same)

- `bart_chain.cpp:558`, 69 instructions: calls Chain::nodes_above_two_leaves, scalar arithmetic on doubles (no vectype for stmt: _146 = MEM[(const struct vector *)SR.1995_761 + 24B].D.165563._M_impl.D.164903._M_finish;)
- `bart_chain.cpp:610`, 17 instructions: calls Chain::partition
- `bart_elementary.h:78`, 9 instructions: divides, scalar arithmetic on doubles (unsupported use in stmt.)
- `bart_chain.cpp:607`, 51 instructions: divides x8, calls Chain::num_growable_daughters, calls Chain::ln_one_minus_split_prob, scalar arithmetic on doubles

### boost::random::detail::unit_normal_distribution<> (same)

- `uniform_01.hpp:98`, 14 instructions: indirect call, scalar arithmetic on doubles (statement can throw an exception: _300 = OBJ_TYPE_REF(_296;_167->2B) (_167);)
- `uniform_01.hpp:98`, 20 instructions: indirect call, scalar arithmetic on doubles (statement can throw an exception: _300 = OBJ_TYPE_REF(_296;_167->2B) (_167);)
- `exponential_distribution.hpp:336`, 13 instructions: calls boost::random::detail::unit_exponential_distribution<> x2, divides, scalar arithmetic on doubles

### Chain::draw_split_value (same)

- `bart_chain.cpp:1463`, 119 instructions: calls SplitTabulator::count_without_ties, divides, calls Predictors::last_rank_at_most, scalar arithmetic on doubles (no vectype for stmt: _146 = MEM[(const struct vector *)SR.1995_761 + 24B].D.165563._M_impl.D.164903._M_finish;)
- `bart_chain.h:223`, 14 instructions: divides, calls Predictors::last_rank_at_most, scalar arithmetic on doubles (unsupported data-type double)

### Chain::set_sums (same)

- `bart_chain.cpp:881`, 29 instructions: calls Chain::set_sums x2, scalar arithmetic on doubles

### Chain::ln_likelihood_ratio_grow (same)

- `bart_elementary.h:78`, 9 instructions: divides, scalar arithmetic on doubles (unsupported use in stmt.)
- `bart_chain.cpp:795`, 32 instructions: divides x4, scalar arithmetic on doubles

### avx2::normal_cdfs (same)

- `bart_kernels_vector.h:113`, 6 instructions: calls normal_cdf
- `bart_kernels_vector.h:140`, 6 instructions: calls normal_cdf

### avx2::sum (same)

- `bart_kernels_vector.h:13`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _8 = *_7;)

### Rng::lower_truncated_gaussian (same)

- `bart_rng.cpp:89`, 22 instructions: divides x3, calls boost::random::detail::unit_exponential_distribution<> x2, scalar arithmetic on doubles
- `bart_rng.cpp:75`, 10 instructions: calls boost::random::detail::unit_normal_distribution<>, scalar arithmetic on doubles
- `bart_rng.cpp:66`, 9 instructions: calls boost::random::detail::unit_normal_distribution<>, scalar arithmetic on doubles

### Chain::keep_if_wanted (same)

- `bart_chain.cpp:328`, 6 instructions: calls Chain::flatten
- `bart_chain.cpp:349`, 6 instructions: scalar arithmetic on doubles
- `bart_chain.cpp:334`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _14 = *_13;)
- `bart_math.h:26`, 23 instructions: scalar arithmetic on doubles (no vectype for stmt: _194 = MEM[(struct vector *)_199].D.158629._M_impl.D.157928._M_start;; unsupported contro)

### Chain::sample_latent_response (same)

- `bart_chain.cpp:384`, 20 instructions: calls Rng::lower_truncated_gaussian, scalar arithmetic on doubles
- `bart_chain.cpp:391`, 52 instructions: calls normal_cdf, calls normal_quantile, scalar arithmetic on doubles (unsupported use in stmt.; vectorization is not profitable.)

### ForestEvaluator::rank_splits (same)

- `bart_forest.cpp:152`, 44 instructions: calls __gnu_cxx::__ops::_Iter_less_val)
- `stl_vector.h:376`, 9 instructions: allocates
- `bart_forest.h:33`, 25 instructions: calls memset x2, calls std::vector<> x2

### ForestEvaluator::evaluate (same)

- `bart_forest.cpp:228`, 55 instructions: indirect call x2
- `bart_forest.cpp:216`, 21 instructions: calls walk_tree
- `bart_forest.cpp:216`, 23 instructions: calls walk_tree
- `bart_forest.cpp:29`, 25 instructions: indirect call
- `bart_forest.cpp:21`, 13 instructions: indirect call
- `bart_forest.cpp:244`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _142 = *_205;)
- `bart_forest.cpp:232`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _64 = *SR.2041_270;)
- `bart_forest.cpp:218`, 12 instructions: calls walk_tree
- `bart_forest.cpp:79`, 15 instructions: scalar arithmetic on doubles (no vectype for stmt: _194 = MEM[(struct vector *)_199].D.158629._M_impl.D.157928._M_start;; unsupported contro)
- `bart_forest.cpp:79`, 14 instructions: calls normal_cdf
- `bart_forest.cpp:252`, 6 instructions: divides, scalar arithmetic on doubles (no vectype for stmt: _83 = *_209;)
- `bart_forest.cpp:199`, 10 instructions: calls memmove

### forest_of_mean (same)

- `bart_forest.cpp:350`, 83 instructions: calls std::forward_iterator_tag) x2, calls memcpy x2
- `bart_forest.cpp:349`, 24 instructions: calls same_splits
- `bart_forest.cpp:360`, 13 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `bart_forest.cpp:366`, 9 instructions: divides, scalar arithmetic on doubles (unsupported control flow in loop.)
- `vector.tcc:1029`, 28 instructions: calls std::vector<>, calls memcpy

### __gnu_cxx::__ops::_Iter_less_iter) (same)

- `stl_heap.h:360`, 8 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_iterator.h:1340`, 13 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### SplitTabulator::tabulate (same)

- `bart_data.cpp:212`, 62 instructions: calls memmove

### avx2::next_residuals_with<> (same)

- `bart_kernels_vector.h:166`, 12 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)

### Chain::accept (same)

- `bart_chain.cpp:752`, 12 instructions: calls std::vector<>
- `bart_chain.cpp:761`, 38 instructions: calls Chain::fill_daughter_records, calls Chain::new_slot
- `bart_chain.cpp:855`, 21 instructions: calls Chain::release x2, calls std::vector<>

### Chain::sample_latent_responses (new)

- `bart_chain.cpp:376`, 17 instructions: calls Chain::sample_latent_response, scalar arithmetic on doubles (no vectype for stmt: _194 = MEM[(struct vector *)_199].D.158629._M_impl.D.157928._M_start;; no vectype for stm)

### Chain::propose_grow (same)

- `bart_chain.cpp:531`, 54 instructions: calls Chain::draw_split_predictor, calls Chain::draw_split_value, scalar arithmetic on doubles (unsupported use in stmt.; vectorization is not profitable.)
- `bart_chain.cpp:508`, 40 instructions: calls Chain::new_node x2, calls Chain::partition, scalar arithmetic on doubles

### current (same)

- `bart_kernels.cpp:533`, 12 instructions: calls __cxa_guard_acquire

### Chain::number_leaves (same)

- `bart_chain.cpp:248`, 7 instructions: calls Chain::number_leaves

<!-- code: {"Chain::accept": "cbd878096100", "Chain::can_split": "d3fd7e56063c", "Chain::draw_split_value": "87475f063593", "Chain::few_records_show_growable": "26b14579dad0", "Chain::fill_daughter_records": "e934377d16b3", "Chain::flatten": "a201230dfeb8", "Chain::keep_if_wanted": "a2c2622a7646", "Chain::ln_likelihood_ratio_grow": "127be46ef3a5", "Chain::number_leaves": "1f076f3518c1", "Chain::partition": "b784cbce8f85", "Chain::propose_change": "b0fb6fe150ed", "Chain::propose_grow": "e51d03b79e5c", "Chain::response_sum": "f5d90de1a4a2", "Chain::sample_latent_response": "6eabb6c2ab95", "Chain::sample_latent_responses": "a8d42406234d", "Chain::sample_leaf_values": "dcb066e6e6bd", "Chain::sample_tree": "4d5e742204b0", "Chain::set_sums": "c9643f48231f", "ForestEvaluator::evaluate": "4e1e54052728", "ForestEvaluator::rank_splits": "cba991a1e8c7", "Rng::lower_truncated_gaussian": "fe10e1096779", "SplitTabulator::count_without_ties": "5069437f9ccb", "SplitTabulator::find_candidate": "8f2bb1cf16b0", "SplitTabulator::tabulate": "4f5e8e1b934e", "__gnu_cxx::__ops::_Iter_less_iter)": "7ac2e7fc7f10", "__gnu_cxx::__ops::_Iter_less_val)": "7a7bbf9724f7", "avx2::add_block": "5452f54fbaa4", "avx2::add_fit": "a2a021b79da0", "avx2::exp_4": "196843ebc7fa", "avx2::label_records": "49ec0552cb8d", "avx2::next_residuals": "04d6199ca3f7", "avx2::next_residuals_with<>": "fbddaf18d19f", "avx2::normal_cdfs": "c5c0cf1f0d4d", "avx2::split_block": "25c7e6bcbad9", "avx2::split_sums": "4812444c5f2e", "avx2::sum": "91e42bc278ae", "avx2::sum_at": "f0b06ddf68b9", "boost::random::detail::unit_normal_distribution<>": "d72b1e996316", "current": "64d783c68fc9", "dqrng::xoshiro256plusplus::next": "9e049bc0a43f", "forest_of_mean": "ece6de99b330", "parallel_blocks<>)": "f8d3f0630790", "same_splits": "22ea60655307", "std::__introsort_loop<>)": "cd7edb889389"} -->
