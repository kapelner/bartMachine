"""The options of 2.4.0 together, through the C interface: a quantile, nonparametric errors, counts and multinomial logit exclude each other, in R's words where R has
the combination, and the default of k is that of each model.
python test_combinations.py <libbart.so> <bindings/reference>"""
import csv
import math

from c_interface import *

no_error_prior = "error_prior is only used with nonparametric_errors = TRUE."
rows = list(csv.DictReader(open(reference / "wrappers" / "data.csv")))
n = len(rows)
y = [float(r["y"]) for r in rows]
data = table_of({"x1": [float(r["x1"]) for r in rows], "x2": [float(r["x2"]) for r in rows]}, n)
response, counts = array(f64, y), array(f64, [i % 4 for i in range(n)])
level, labels = array(i32, [i % 3 for i in range(n)]), (c.c_char_p * 3)(b"a", b"b", b"c")
SETTINGS = dict(num_trees=5, num_burn_in=10, num_samples=20, num_chains=1, has_seed=1, seed=7)
model, r = ptr(), ptr()


def refuse(*words, extended=None, **given):
    refused(lib.bart_fit_extended(data, response, None, c.byref(options_default(**SETTINGS, **given)), extended, 1, None, None, c.byref(model)), *words)


def fitted(serialize, status):
    "The bytes of a new model"
    check(status)
    size = c.c_size_t()
    check(serialize(model, None, c.byref(size)))
    buffer = c.create_string_buffer(size.value)
    check(serialize(model, buffer, c.byref(size)))
    return buffer.raw[:size.value]


# a quantile with nonparametric errors
refuse("nonparametric_errors = TRUE does not go with quantile (its errors are asymmetric Laplace).", quantile=0.5, nonparametric_errors=1)
refuse("does not go with quantile (its errors are asymmetric Laplace).", quantile=0.5, nonparametric_errors=1, error_prior_nu=5)
refuse(no_error_prior, quantile=0.5, error_prior_nu=5)
# R checks the quantile first
refuse("quantile must be strictly between 0 and 1.", quantile=1.5, nonparametric_errors=1)
refuse("quantile does not support num_warm_start.", quantile=0.5, nonparametric_errors=1, num_warm_start=2)
refuse("quantile does not support response_transform", quantile=0.5, nonparametric_errors=1, response_transform=1)

# neither with counts nor with several classes, whatever the method
wrapper, multiclass = WrapperOptions(), MulticlassOptions()
lib.bart_wrapper_options_default(c.byref(wrapper), c.c_size_t(c.sizeof(wrapper)))
lib.bart_multiclass_options_default(c.byref(multiclass), c.c_size_t(c.sizeof(multiclass)))
for given, for_counts, for_classes in ((dict(quantile=0.5), "quantile is not possible for this kind of model", "quantile is for regression: y must be numeric."),
                                       (dict(nonparametric_errors=1), "nonparametric_errors", "nonparametric_errors"),
                                       (dict(error_prior_q=0.9), no_error_prior, no_error_prior)):
    o = options_default(**SETTINGS, **given)
    for family in (0, 1):
        wrapper.negative_binomial = family
        refused(lib.bart_fit_count(data, counts, c.byref(o), c.byref(wrapper), 1, None, None, c.byref(model)), for_counts)
    for method in range(4):
        multiclass.method = method
        refused(lib.bart_fit_multiclass(data, level, labels, 3, c.byref(o), c.byref(multiclass), 1, None, None, c.byref(model)), for_classes)

# k that is not given is 2 for all but a quantile model, and one that is given counts
wrapper.negative_binomial, multiclass.method = 0, 3
assert math.isnan(options_default().k)
fits = {
    "count": lambda o: fitted(lib.bart_wrapper_serialize, lib.bart_fit_count(data, counts, o, c.byref(wrapper), 1, None, None, c.byref(model))),
    "logit": lambda o: fitted(lib.bart_multiclass_serialize, lib.bart_fit_multiclass(data, level, labels, 3, o, c.byref(multiclass), 1, None, None, c.byref(model))),
    "nonparametric errors": lambda o: fitted(lib.bart_extended_serialize, lib.bart_fit_extended(data, response, None, o, None, 1, None, None, c.byref(model))),
}
for name, fit in fits.items():
    given = dict(nonparametric_errors=1) if name == "nonparametric errors" else {}
    default, two, five = (fit(c.byref(options_default(**SETTINGS, **given, **k))) for k in ({}, dict(k=2), dict(k=5)))
    assert default == two != five, name
print("ok")
