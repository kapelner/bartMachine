# The other languages on macOS and Windows: what the first runs after the parity merge showed

## NEWS: Other
* JavaScript: the package compiles on macOS again (Apple's compiler refused a line of the native addon).
* Go: the standard deviations of `ReplicateInclusion.MeanSD()` are the same bits on Apple's processors as elsewhere.

## FINISHED: 2.3.0, The other languages
- [x] **The failures of `languages.yml` and `release-matlab.yml` at 84a3c1d** (runs 51304270462, 51304270416) and of `release-js.yml` on macOS (ab89ff4). None was the engine's:
      - The tests of the censored model took `log(time)` with their own language, and MATLAB's and Java's (macOS) differ from the C library's in the last bit. The response is now
        `bindings/reference/extended/censored_response.txt`, which the tests of the 13 languages and `cpp_tests` read; the reference models are unchanged.
      - Go fuses `a + b * c` on arm64: `float64(b * c)` in two tests and in `MeanSD`.
      - Java's captured messages end with `\r\n` on Windows, and `md5sum` writes a backslash before the sum of a path with backslashes (Rust's test).
