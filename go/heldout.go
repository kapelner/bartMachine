package bartmachine

/*
#include "bridge.h"
#include <stdlib.h>
*/
import "C"

import (
	"context"
	"slices"
	"strings"
	"unsafe"
)

// HeldOutData are test data for the held-out errors of Summary and SummaryValues, R's summary(new_data = , new_y = ): rows that the model was not fitted to
// (this is not checked) and their responses. The errors are held_out_n (the rows) and, for a regression, held_out_rmse and held_out_coverage (the share of
// responses within their 95% prediction interval), both on the scale of the response also for a model of its logarithm; else
// held_out_misclassification_error and held_out_brier_score. A model with a censored response has none. Of a model of the logarithm there is also unreliable_means, as in the results
// of Predict: of how many rows a few extreme draws rule the mean, and so the RMSE. If the model is verbose (SetVerbose), R's warning about them is written to the standard error.
type HeldOutData struct {
	// NewData has the columns of the training data.
	NewData *Table
	// NewY are the responses of a regression.
	NewY []float64
	// NewLabels are the classes, or the levels of an ordinal response, by the names that the model has.
	NewLabels []string
}

// codes are the responses as C takes them: the places of the labels in classes, or the numbers of a regression (classes nil).
func (h *HeldOutData) codes(classes []string) ([]float64, error) {
	if h.NewData == nil {
		return nil, errNil
	}
	if classes == nil {
		if h.NewLabels != nil {
			return nil, invalid("the model is a regression: give NewY and not NewLabels")
		}
		return h.NewY, sameRows("NewY", len(h.NewY), h.NewData)
	}
	if h.NewY != nil {
		return nil, invalid("the model has classes: give NewLabels and not NewY")
	}
	y := make([]float64, len(h.NewLabels))
	var unknown []string
	for i, label := range h.NewLabels {
		k := slices.Index(classes, label)
		if k < 0 && !slices.Contains(unknown, label) {
			unknown = append(unknown, label)
		}
		y[i] = float64(k)
	}
	if len(unknown) > 0 {
		return nil, invalid("new_y has levels the model was not trained on: %s. Drop those rows.", strings.Join(unknown, ", "))
	}
	return y, sameRows("NewLabels", len(y), h.NewData)
}

// heldOut has the errors that call makes of the test data (at most one; none: nil and the text as it is), and the text of a summary with them.
func heldOut(test []HeldOutData, classes []string, numThreads int, text string, use func(ctx context.Context, f func(s *session) error) error,
	call func(table *C.bart_table, y *C.double, threads C.int32_t, s *session, codes []float64, out **C.bart_results) C.bart_status) (Results, string, error) {
	if len(test) == 0 {
		return nil, text, nil
	}
	if len(test) > 1 {
		return nil, "", invalid("give one HeldOutData, not %d", len(test))
	}
	y, err := test[0].codes(classes)
	if err != nil {
		return nil, "", err
	}
	var errors Results
	err = use(context.Background(), func(s *session) error {
		threads, err := int32Of("the number of threads", numThreads)
		if err != nil {
			return err
		}
		table, err := s.table(test[0].NewData)
		if err != nil {
			return err
		}
		var r *C.bart_results
		if err := s.check(call(table, s.numbers(y), threads, s, y, &r)); err != nil {
			return err
		}
		given := C.CString(text)
		defer C.free(unsafe.Pointer(given))
		text, err = s.text(func(buffer *C.char, size *C.size_t) C.bart_status {
			return C.bart_summary_with_held_out(given, r, buffer, size)
		})
		errors = takeResults(r)
		return err
	})
	return errors, text, err
}

func (m *Model) heldOut(test []HeldOutData, classes []string, probRuleClass float64, text string) (Results, string, error) {
	if !m.IsClassification() {
		classes = nil
	} else if classes == nil && len(test) > 0 {
		other, target, known := m.Classes()
		if !known {
			return nil, "", errNoClasses
		}
		classes = []string{other, target}
	}
	return heldOut(test, classes, m.numThreads, text, m.use,
		func(table *C.bart_table, y *C.double, threads C.int32_t, _ *session, _ []float64, out **C.bart_results) C.bart_status {
			return C.bart_held_out_errors(m.model, table, y, C.double(probRuleClass), threads, out)
		})
}

func (m *ExtendedModel) heldOut(test []HeldOutData, text string) (Results, string, error) {
	errors, text, err := heldOut(test, m.Classes(), m.numThreads, text, m.use,
		func(table *C.bart_table, y *C.double, threads C.int32_t, _ *session, _ []float64, out **C.bart_results) C.bart_status {
			return C.bart_extended_held_out_errors(m.model, table, y, threads, out)
		})
	if err == nil && len(test) > 0 {
		err = m.use(context.Background(), func(s *session) error {
			if !m.verbose {
				return nil
			}
			return s.warnOfUnreliableMeans(errors, test[0].NewData.numRows)
		})
	}
	return errors, text, err
}

func (m *MulticlassModel) heldOut(test []HeldOutData, text string) (Results, string, error) {
	return heldOut(test, m.ClassLabels(), m.numThreads, text, m.use,
		func(table *C.bart_table, _ *C.double, threads C.int32_t, s *session, codes []float64, out **C.bart_results) C.bart_status {
			classes := make([]int32, len(codes))
			for i, k := range codes {
				classes[i] = int32(k)
			}
			return C.bart_multiclass_held_out_errors(m.model, table, s.integers(classes), threads, out)
		})
}

// heldOutErrors are the errors alone.
func heldOutErrors(test []HeldOutData, summary func(test ...HeldOutData) (string, error), with func(test []HeldOutData, text string) (Results, string, error)) (Results, error) {
	text, err := summary()
	if err != nil {
		return nil, err
	}
	errors, _, err := with(test, text)
	return errors, err
}

func (m *Model) heldOutErrors(test []HeldOutData, probRuleClass float64) (Results, error) {
	return heldOutErrors(test, m.Summary, func(test []HeldOutData, text string) (Results, string, error) {
		return m.heldOut(test, nil, probRuleClass, text)
	})
}
