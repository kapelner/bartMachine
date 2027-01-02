package bartmachine

import (
	"slices"
	"strconv"
	"strings"
)

// A Table holds the predictors: columns with names, of numbers or factors. Its methods return the table, so that they can be chained:
//
//	x := bartmachine.NewTable().Numbers("area", area).Factor("city", city)
//
// The first mistake, such as a column of another length, is kept and returned by Err and by every function that gets the table.
// The numbers are not copied, so do not change them while the table is in use.
type Table struct {
	numRows int
	columns []column
	err     error
}

type column struct {
	name     string
	isFactor bool
	numbers  []float64
	codes    []int32
	levels   []string
}

// NewTable returns a table without columns.
func NewTable() *Table { return &Table{} }

// Err returns the first mistake in the columns, if any.
func (t *Table) Err() error { return t.err }

// NumRows returns the number of rows.
func (t *Table) NumRows() int { return t.numRows }

// NumColumns returns the number of columns.
func (t *Table) NumColumns() int { return len(t.columns) }

// Numbers adds a column of numbers. A NaN is a missing value.
func (t *Table) Numbers(name string, values []float64) *Table {
	return t.add(column{name: name, numbers: values}, len(values))
}

// Factor adds a factor, which is a categorical variable. Its levels are the different values, sorted by their bytes. Values equal to one of missing,
// such as "", are missing values.
func (t *Table) Factor(name string, values []string, missing ...string) *Table {
	var levels []string
	codeOf := map[string]int32{}
	for _, v := range values {
		if _, known := codeOf[v]; !known && !slices.Contains(missing, v) {
			codeOf[v] = 0
			levels = append(levels, v)
		}
	}
	slices.Sort(levels)
	for l, level := range levels {
		codeOf[level] = int32(l)
	}
	codes := make([]int32, len(values))
	for i, v := range values {
		code, known := codeOf[v]
		if !known {
			code = -1
		}
		codes[i] = code
	}
	return t.add(column{name: name, isFactor: true, codes: codes, levels: levels}, len(values))
}

// FactorCodes adds a factor whose value in row i is levels[codes[i]], or missing if codes[i] is negative. The order of the levels is kept.
func (t *Table) FactorCodes(name string, codes []int32, levels []string) *Table {
	for _, c := range codes {
		if int(c) >= len(levels) {
			return t.fail(invalid("the factor %q has a code beyond its levels", name))
		}
	}
	for l, level := range levels {
		if slices.Contains(levels[:l], level) {
			return t.fail(invalid("the factor %q has the level %q twice", name, level))
		}
	}
	return t.add(column{name: name, isFactor: true, codes: codes, levels: levels}, len(codes))
}

func (t *Table) add(c column, numRows int) *Table {
	if len(t.columns) > 0 && numRows != t.numRows {
		return t.fail(invalid("the column %q has %d rows and those before it have %d", c.name, numRows, t.numRows))
	}
	if t.position(c.name) >= 0 {
		return t.fail(invalid("there are two columns %q", c.name))
	}
	for _, text := range append([]string{c.name}, c.levels...) {
		if strings.IndexByte(text, 0) >= 0 {
			return t.fail(invalid("the name %q has a zero byte", text))
		}
	}
	t.numRows = numRows
	t.columns = append(t.columns, c)
	return t
}

func (t *Table) fail(err error) *Table {
	if t.err == nil {
		t.err = err
	}
	return t
}

func (t *Table) position(name string) int {
	return slices.IndexFunc(t.columns, func(c column) bool { return c.name == name })
}

// positions returns the numbers of columns.
func (t *Table) positions(names []string) ([]int32, error) {
	return t.positionsAdding(names, nil)
}

// positionsAdding also knows the columns added after those of the table.
func (t *Table) positionsAdding(names, added []string) ([]int32, error) {
	out := make([]int32, len(names))
	for i, name := range names {
		j := t.position(name)
		if a := slices.Index(added, name); j < 0 && a >= 0 {
			j = len(t.columns) + a
		}
		if number, err := strconv.Atoi(name); j < 0 && err == nil && number >= len(t.columns) && number < len(t.columns)+len(added) {
			j = number // of an added column, whose name a covariate can have
		}
		if j < 0 {
			return nil, invalid("the data have no column %q", name)
		}
		out[i] = int32(j)
	}
	return out, nil
}

// A Response is what a model explains: numbers (regression), made by Values, or one of two classes per row (classification), made by Classes or
// ClassesOf.
type Response struct {
	y              []float64
	classification bool
	other, target  string
	labels         []string // of a classification, also with err
	err            error
}

// Values is the response of a regression. The numbers are not copied.
func Values(y []float64) Response { return Response{y: y} }

// Classes is the response of a classification. There must be two different labels. The model predicts the probability of the second in the
// order of their bytes: of "yes", not of "no".
func Classes(labels []string) Response {
	different := slices.Compact(slices.Sorted(slices.Values(labels)))
	if len(different) != 2 {
		return Response{labels: labels, err: invalid("classification needs two classes, and the response has %d", len(different))}
	}
	return classes(labels, different[0], different[1])
}

// ClassesOf is the response of a classification whose model predicts the probability of target.
func ClassesOf(labels []string, target string) Response {
	r := Classes(labels)
	switch {
	case r.err != nil || target == r.target:
		return r
	case target == r.other:
		return classes(labels, r.target, r.other)
	}
	return Response{labels: labels, err: invalid("no row has the class %q", target)}
}

func classes(labels []string, other, target string) Response {
	y := make([]float64, len(labels))
	for i, label := range labels {
		if label == target {
			y[i] = 1
		}
	}
	return Response{y: y, classification: true, other: other, target: target, labels: labels}
}
