# Writing the rows of a split's daughters once instead of twice: tried, not kept

## FINISHED: 2.3.1: new models that change the core assumption
- [x] **Not kept: one copy of the row numbers in `Chain::fill_daughter_records` instead of two.** The function writes the rows of a split into two buffers and
  then copies each into its daughter. No gain in time could be shown, and the gain in memory is small, so the engine is unchanged (measured on v2.3.1, 5f5dd227,
  2026-12-28, with `cpp_tests/bench.cpp` built as `scripts/compiled_code_audit.py` does, one thread, i7-9750H).
  - *What there is to gain.* Share of the user cycles in the second copy (`perf` with call stacks, about 1,000 to 2,300 samples per fit, so give or take 0.5 to 1 point): 2.0%
    (`200 5 50 8000`), 1.3% (`1000 10 50 4000`), 2.5% (`1000 10 200 1000`), 0.7% (`20000 10 50 200`), 1.2% (`200000 10 50 20`), 2.0% (`500 300 50 4000`), 2.4%
    (`1000 10 50 3000 class`), 2.2% (`1000 10 50 4000 ties`). The whole function: 1.3% to 7.9%. Most `memmove` calls come from elsewhere: this copy's are 0.1% to 0.7%.
  - *Tried.* (A) `own_records.resize(n + 1)` in each daughter, the loop writes straight into them, then `pop_back()`; the two buffers go. (B) The same with an allocator that
    leaves new elements unset, as `resize` fills with zeros. Results were identical in every run.
  - *Rule, set before:* the upper end of the 95% interval of the ratio of user cycles (new / old) below 0.99 in one kind of fit, and no interval wholly above 1.005.
  - *Cycles*, 10 or 11 blocks (old A B B A old), in the order of the fits above. A: 1.011 (0.980-1.042), 0.990 (0.970-1.011), 1.002 (0.967-1.038), 1.008 (0.982-1.034),
    0.992 (0.969-1.015), 1.038 (0.983-1.096), 0.996 (0.963-1.030), 1.013 (0.982-1.045). B: 0.992 (0.954-1.030), 0.999 (0.959-1.040), 0.995 (0.974-1.016), 1.010 (0.990-1.030),
    0.983 (0.951-1.016), 1.005 (0.969-1.043), 0.991 (0.962-1.020), 0.988 (0.953-1.023). The machine was busy, so the five fits with a share of 2% or more were run again, 10 new
    blocks on one core: noisier still, and again no upper end below 0.99 (A 0.992 to 1.048, with the fit with classes at 1.048 (1.006-1.092); B 0.989 to 1.039). These intervals
    cannot exclude a gain of 1% to 2%.
  - *Instructions*, which hardly vary: A 0.9990 to 1.0016, B 0.9978 to 1.0000. The room for one more element and the zeros cost about what the copy did.
  - *Memory.* Without the buffers the exact peak of the heap (valgrind's DHAT) falls by 8 bytes per row: 165.5 to 164.0 MB at 200,000 rows and 50 trees, 344.1 to 342.6 MB with 200
    trees, 18.5 to 18.4 MB at 20,000 rows, and not at all in the fits with 200 to 1,000 rows, where the peak is elsewhere. The peak resident memory agrees at 200,000 rows
    (170.7 to 169.0 MB, 351.9 to 349.7 MB); in small fits it moved by up to 1.3 MB either way.
  - *Try again only* on a quiet machine, and for no more than the shares above.
