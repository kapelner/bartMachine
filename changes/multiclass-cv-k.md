# bartMachineCV() of a multiclass response cross-validates the model that it returns

## NEWS: Corrections
* `bartMachineCV()` for a response with three or more unordered classes cross-validated other models than the one it returned: those of the folds drew `k` along with the trees and had 1,500 draws, the final one kept `k` fixed and had 1,000 (except with
  `multiclass_method = "logit"`). Now all keep `k` fixed unless `sample_k = TRUE` is given, and without `k_cvs` the values 0.5, 1 and 2 are compared, as documented and as in the other languages. **Seeded results of these cross-validations change**, and the default grid has three times as many settings.
