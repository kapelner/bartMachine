package bartmachine

// #include "bridge.h"
import "C"

import (
	"context"
	"math"
)

// Reduce returns the sums or, with mean, the means of the rows (ofRows) or the columns of a matrix, as R's bartMachine computes them (the engine's
// reduction): plain sums in index order, a mean divided once by its count, so that they equal R's bit for bit. With skipNaN, NaN values are left
// out of the sum and the count; a row or column without any number then gives NaN.
func Reduce(x *Matrix[float64], ofRows, mean, skipNaN bool) ([]float64, error) {
	if x == nil || len(x.Data) != x.Rows*x.Cols {
		return nil, invalid("the matrix must have rows x columns numbers")
	}
	n, err := int32Of("the number of rows", x.Rows)
	if err != nil {
		return nil, err
	}
	m, err := int32Of("the number of columns", x.Cols)
	if err != nil {
		return nil, err
	}
	out := make([]float64, x.Cols)
	if ofRows {
		out = make([]float64, x.Rows)
	}
	err = run(context.Background(), func(s *session) error {
		return s.check(C.bart_reduce(s.numbers(x.Data), n, m, flag(ofRows), flag(mean), flag(skipNaN), s.numbers(out)))
	})
	return out, err
}

// Mean returns the mean of values as R's bartMachine computes it: Reduce of a vector. It is NaN for no values.
func Mean(values []float64) float64 {
	out, err := Reduce(&Matrix[float64]{Rows: len(values), Cols: 1, Data: values}, false, true, false)
	if err != nil {
		return math.NaN()
	}
	return out[0]
}

// RegressionErrors are the errors of predictions of a response: L1 (the sum of the absolute errors), L2 (that of the squared errors), RMSE and
// PseudoRsq (1 - L2 / the sum of the squared deviations of the response from its mean).
type RegressionErrors struct {
	L1, L2, RMSE, PseudoRsq float64
}

// ErrorsOfRegression returns the errors of predictions of y, as R's bartMachine computes them (its summary, k_fold_cv and
// bart_predict_for_test_data), bit for bit.
func ErrorsOfRegression(y, prediction []float64) (RegressionErrors, error) {
	if len(y) != len(prediction) {
		return RegressionErrors{}, invalid("there are %d responses and %d predictions", len(y), len(prediction))
	}
	n, err := int32Of("the number of rows", len(y))
	if err != nil {
		return RegressionErrors{}, err
	}
	out := make([]float64, 4)
	err = run(context.Background(), func(s *session) error {
		return s.check(C.bart_regression_errors(s.numbers(y), s.numbers(prediction), n, s.numbers(out)))
	})
	return RegressionErrors{L1: out[0], L2: out[1], RMSE: out[2], PseudoRsq: out[3]}, err
}

// QuantileErrors are the errors of a model of a quantile (Options.Quantile): CheckLoss, the mean check loss of the predictions; PseudoR1, 1 - its ratio to that of the sample
// quantile of the response (Koenker and Machado 1999); and ShareBelow, the share of the responses at most their predictions, about the quantile for a good model.
type QuantileErrors struct {
	CheckLoss, PseudoR1, ShareBelow float64
}

func errorsOfQuantile(y, prediction []float64, quantile float64) (QuantileErrors, error) {
	n, err := int32Of("the number of rows", len(y))
	if err != nil {
		return QuantileErrors{}, err
	}
	out := make([]float64, 3)
	err = run(context.Background(), func(s *session) error {
		return s.check(C.bart_quantile_errors(s.numbers(y), s.numbers(prediction), n, C.double(quantile), s.numbers(out)))
	})
	return QuantileErrors{CheckLoss: out[0], PseudoR1: out[1], ShareBelow: out[2]}, err
}

// ClassificationErrors are the errors of predicted probabilities of two classes: Counts[actual][predicted], 0 for the first class (the one whose
// probability is given), the share Misclassified, the Brier score and the log loss.
type ClassificationErrors struct {
	Counts                        [2][2]int
	Misclassified, Brier, LogLoss float64
}

// ErrorsOfClassification returns the errors of prob, the probabilities of the first class, for y, 1 for a row of the first class and 0 for the
// second; a row is predicted to be of the first class when its probability is above probRuleClass. As R's confusion matrices, Brier score and log
// loss, bit for bit.
func ErrorsOfClassification(y, prob []float64, probRuleClass float64) (ClassificationErrors, error) {
	if len(y) != len(prob) {
		return ClassificationErrors{}, invalid("there are %d responses and %d probabilities", len(y), len(prob))
	}
	n, err := int32Of("the number of rows", len(y))
	if err != nil {
		return ClassificationErrors{}, err
	}
	counts, out := make([]int32, 4), make([]float64, 3)
	err = run(context.Background(), func(s *session) error {
		return s.check(C.bart_classification_errors(s.numbers(y), s.numbers(prob), n, C.double(probRuleClass), s.integers(counts), s.numbers(out)))
	})
	return ClassificationErrors{Counts: [2][2]int{{int(counts[0]), int(counts[1])}, {int(counts[2]), int(counts[3])}}, Misclassified: out[0], Brier: out[1],
		LogLoss: out[2]}, err
}
