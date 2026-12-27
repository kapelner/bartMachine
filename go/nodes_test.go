package bartmachine

// The functions of 2.3.0 for convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix,
// against bindings/reference (what R gives: make_convergence_reference.R, make_nodes_reference.R), number for number with ==

import (
	"math"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"testing"
)

// referenceLines reads a file of lines "<name> <numbers>", in its order.
func referenceLines(t *testing.T, name, file string) (names []string, values map[string][]float64) {
	t.Helper()
	values = map[string][]float64{}
	for _, line := range strings.Split(strings.TrimRight(string(referenceFile(t, name, file)), "\n"), "\n") {
		fields := strings.Split(line, " ")
		var numbers []float64
		for _, f := range fields[1:] {
			v, err := strconv.ParseFloat(f, 64)
			if err != nil {
				t.Fatal(err)
			}
			numbers = append(numbers, v)
		}
		names = append(names, fields[0])
		values[fields[0]] = numbers
	}
	return names, values
}

func sameNumbers(t *testing.T, name string, got, want []float64) {
	t.Helper()
	if len(got) != len(want) {
		t.Fatalf("%s: %d numbers, R %d", name, len(got), len(want))
	}
	for k := range got {
		if got[k] != want[k] && !(math.IsNaN(got[k]) && math.IsNaN(want[k])) {
			t.Fatalf("%s[%d]: %v, R %v", name, k, got[k], want[k])
		}
	}
}

// nodeOptions are those of the C tests: options.txt with 2 threads
func nodeOptions(t *testing.T, kind string) (*Options, Response) {
	opts, y := referenceProblem(t, kind, 2)
	return opts, y
}

// firstRows is the table of the first rows of a reference, with every level of group
func firstRows(t *testing.T, kind string, rows int) *Table {
	_, data := readColumns(t, kind, "data.csv")
	levels := []string{"blue", "green", "red"}
	codes := make([]int32, rows)
	for i := range codes {
		codes[i] = int32(slices.Index(levels, data["group"][i]))
	}
	return NewTable().Numbers("x1", floats(t, data["x1"][:rows])).Numbers("x2", floats(t, data["x2"][:rows])).FactorCodes("group", codes, levels)
}

func sameDiagnostics(t *testing.T, kind, file string, d *ConvergenceDiagnostics) {
	t.Helper()
	names, values := referenceLines(t, kind, file+"_values.txt")
	sameDiagnosticsAs(t, kind+"/"+file, names, values, string(referenceFile(t, kind, file+".txt")), d)
}

func sameDiagnosticsAs(t *testing.T, what string, names []string, values map[string][]float64, text string, d *ConvergenceDiagnostics) {
	t.Helper()
	if len(d.Results) != len(names) {
		t.Fatalf("%s: %d results, R %d", what, len(d.Results), len(names))
	}
	for _, name := range names {
		want := values[name]
		if name == "row" || name == "rows" || name == "chains_f" {
			// the reference counts the rows and chains from 1, as R does; Go counts them from 0
			want = slices.Clone(want)
			for i := range want {
				want[i]--
			}
		}
		sameNumbers(t, what+": "+name, d.Results.Values(name), want)
	}
	if d.Text != text || d.String() != text {
		t.Fatalf("%s: the text\n%s\nR's\n%s", what, d.Text, text)
	}
}

func TestConvergenceDiagnosticsAreThoseOfR(t *testing.T) {
	for _, kind := range []string{"regression", "classification"} {
		training := referenceTable(t, kind)
		model := fitReference(t, kind, 2)
		defer model.Close()
		d := must(model.BartMachineConvergenceDiagnostics(background, training, nil))(t)
		sameDiagnostics(t, kind, "convergence_fit", d)
		if converged, known := d.Converged(); converged || !known {
			t.Fatal("the reference models have not converged")
		}
		if kind == "regression" {
			// R's rows 5, 1, 60, 22, 37, from 0
			o := &ConvergenceOptions{Rows: []int{4, 0, 59, 21, 36}, RhatThreshold: 1.05, GewekeFrac1: 0.2, GewekeFrac2: 0.4, GewekeZThreshold: 1, MaxRowsShown: 1}
			rows := must(model.BartMachineConvergenceDiagnostics(background, training, o))(t)
			sameDiagnostics(t, kind, "convergence_rows", rows)
			// the base: the first f(x) entry is row 4 (R's 5), the rows checked start at row 0 (R's 1), and the chains used for f(x) at 0
			quantity, row := rows.Results.Values("quantity"), rows.Results.Values("row")
			first := slices.Index(quantity, 3)
			if first < 0 || row[first] != 4 || !math.IsNaN(row[0]) || !slices.Contains(rows.Results.Values("rows"), 0) || rows.Results.Values("chains_f")[0] != 0 {
				t.Fatal("rows and chains are not counted from 0:", row, rows.Results.Values("rows"), rows.Results.Values("chains_f"))
			}
			opts, y := referenceProblem(t, kind, 2)
			opts.NumChains, opts.Thin, opts.DispersedStarts = 3, 2, true
			uneven := must(BartMachine(background, training, y, opts))(t)
			defer uneven.Close()
			o = DefaultConvergenceOptions()
			o.NumRows = 7
			sameDiagnostics(t, kind, "convergence_uneven", must(uneven.BartMachineConvergenceDiagnostics(background, training, o))(t))
		}
		// refusals: a row beyond the data (60 rows: 0 to 59) or before it, f(x) without the training data, thresholds out of range
		for _, o := range []*ConvergenceOptions{
			{Rows: []int{60}, RhatThreshold: 1.01, GewekeFrac1: 0.1, GewekeFrac2: 0.5, GewekeZThreshold: 1.96},
			{Rows: []int{-1}, RhatThreshold: 1.01, GewekeFrac1: 0.1, GewekeFrac2: 0.5, GewekeZThreshold: 1.96},
			{NumRows: 0, RhatThreshold: 1.01, GewekeFrac1: 0.6, GewekeFrac2: 0.5, GewekeZThreshold: 1.96},
			{NumRows: 0, RhatThreshold: 0.99, GewekeFrac1: 0.1, GewekeFrac2: 0.5, GewekeZThreshold: 1.96},
		} {
			if _, err := model.BartMachineConvergenceDiagnostics(background, training, o); err == nil {
				t.Fatalf("%+v was accepted", o)
			}
		}
		if _, err := model.BartMachineConvergenceDiagnostics(background, nil, nil); err == nil {
			t.Fatal("f(x) without the training data was accepted")
		}

		loaded := must(loadAs[*Model](filepath.Join("..", "bindings", "reference", kind, "model.bart")))(t)
		defer loaded.Close()
		o := DefaultConvergenceOptions()
		o.NumRows = 0
		sameDiagnostics(t, kind, "convergence_loaded", must(loaded.BartMachineConvergenceDiagnostics(background, nil, o))(t))
		loaded.Close()
		if _, err := loaded.BartMachineConvergenceDiagnostics(background, nil, o); err != ErrClosed {
			t.Fatal("a closed model gave diagnostics")
		}
	}
}

func TestNodesAndModelMatrixAreThoseOfR(t *testing.T) {
	const k = 9 // the rows of new data
	for _, kind := range []string{"regression", "classification"} {
		_, expected := referenceLines(t, "nodes", kind+".txt")
		training, firstK := referenceTable(t, kind), firstRows(t, kind, k)
		_, data := readColumns(t, kind, "data.csv")
		y := floats(t, data["y"])
		sameNumbers(t, "ols_residuals", must(OLSResiduals(training, y))(t), expected["ols_residuals"])
		names, matrix, err := DummifyData(training, nil)
		if err != nil {
			t.Fatal(err)
		}
		if !slices.Equal(names, []string{"x1", "x2", "group_blue", "group_green", "group_red"}) {
			t.Fatal(names)
		}
		sameNumbers(t, "model_matrix", matrix.Data, expected["model_matrix"])

		opts, response := nodeOptions(t, kind)
		opts.KeepLeafYAvg = true
		withNames, withOptions, err := DummifyData(training, opts)
		if err != nil || len(withNames) != withOptions.Cols {
			t.Fatal(err, withNames)
		}
		sameNumbers(t, "x1 of the model matrix with the options", withOptions.Data[:60], floats(t, data["x1"]))

		model := must(BartMachine(background, training, response, opts))(t)
		defer model.Close()
		g, m, n := model.NumSamples(), model.NumTrees(), 60
		weights := must(model.GetProjectionWeights(background, training, nil, firstK))(t)
		if weights.Rows != k || weights.Cols != n {
			t.Fatal(weights.Dims())
		}
		sameNumbers(t, "projection_weights", weights.Data, expected["projection_weights"])
		all := must(model.GetProjectionWeights(background, training, nil, nil))(t)
		for i := range n {
			sameNumbers(t, "projection_weights of the training rows", all.Data[i*n:i*n+k], weights.Data[i*k:(i+1)*k])
		}

		same := must(model.NodePredictionTrainingDataIndices(background, training, firstK))(t)
		counts := make([]float64, k*g*m)
		firstTwo := make([]float64, k*2*m*n)
		for i := range n {
			for tree := range m {
				for sample := range g {
					for s := range k {
						v := 0.0
						if same[s+k*(sample+g*(tree+m*i))] {
							v = 1
						}
						counts[s+k*(sample+g*tree)] += v
						if sample < 2 {
							firstTwo[s+k*(sample+2*(tree+m*i))] = v
						}
					}
				}
			}
		}
		sameNumbers(t, "same_leaf_counts", counts, expected["same_leaf_counts"])
		sameNumbers(t, "same_leaf_samples_1_2", firstTwo, expected["same_leaf_samples_1_2"])
		leaves, leavesK := must(model.Leaves(background, training))(t), must(model.Leaves(background, firstK))(t)
		if slices.Min(leaves) < 0 {
			t.Fatal("a leaf below 0, the root")
		}
		for i := range n {
			for tree := range m {
				for sample := range g {
					for s := range k {
						if (leavesK[s+k*(sample+g*tree)] == leaves[i+n*(sample+g*tree)]) != same[s+k*(sample+g*(tree+m*i))] {
							t.Fatal("Leaves and NodePredictionTrainingDataIndices disagree")
						}
					}
				}
			}
		}

		for _, sample := range []int{0, 39} {
			nodes := must(model.ExtractRawNodeData(training, sample))(t)
			if len(nodes) != 13 {
				t.Fatal(nodes.Names())
			}
			// the base: the first tree is 0, its root node 0 at depth 0 (as the reference, from 0 like Go)
			if nodes.Values("tree")[0] != 0 || nodes.Values("node")[0] != 0 || nodes.Values("depth")[0] != 0 {
				t.Fatal("the nodes are not counted from 0")
			}
			for _, column := range nodes {
				name := "nodes_" + strconv.Itoa(sample+1) + "." + column.Name
				sameNumbers(t, name, column.Values, expected[name])
			}
			without := must(model.ExtractRawNodeData(nil, sample))(t)
			for _, v := range append(slices.Clone(without.Values("num_records")), without.Values("posterior_variance")...) {
				if !math.IsNaN(v) {
					t.Fatal("numbers of records without the training data")
				}
			}
			sameNumbers(t, "leaf_value without the training data", without.Values("leaf_value"), nodes.Values("leaf_value"))
		}
		if _, err := model.ExtractRawNodeData(firstK, 0); err == nil {
			t.Fatal("training data of another size were accepted")
		}
		if _, err := model.ExtractRawNodeData(training, g); err == nil {
			t.Fatal("a sample beyond the last was accepted")
		}

		// a loaded model has the trees, without y_avg and the record of sigma^2 and k
		var loaded Model
		if err := loaded.UnmarshalBinary(must(model.MarshalBinary())(t)); err != nil {
			t.Fatal(err)
		}
		defer loaded.Close()
		nodes := must(loaded.ExtractRawNodeData(training, 39))(t)
		sameNumbers(t, "nodes_40.num_records", nodes.Values("num_records"), expected["nodes_40.num_records"])
		sameNumbers(t, "nodes_40.leaf_value", nodes.Values("leaf_value"), expected["nodes_40.leaf_value"])
		for _, v := range append(slices.Clone(nodes.Values("y_avg")), nodes.Values("posterior_variance")...) {
			if !math.IsNaN(v) {
				t.Fatal("a loaded model has y_avg or posterior variances")
			}
		}
		sameNumbers(t, "projection_weights", must(loaded.GetProjectionWeights(background, training, nil, firstK))(t).Data, expected["projection_weights"])

		// cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2)
		if stopAfter, ok := expected["permutation.stop_after"]; ok {
			if got := must(PermutationStopAfter(0.2, 19))(t); float64(got) != stopAfter[0] {
				t.Fatal(got)
			}
			for _, threads := range []int{1, 3} {
				opts.NumThreads = threads
				test := must(CovImportanceTest(background, training, response, opts, []string{"x2"}, 19, 0.2))(t)
				sameNumbers(t, "permutation.fit", []float64{test.Fit}, expected["permutation.fit"])
				sameNumbers(t, "permutation.permuted_fits", test.PermutedFits, expected["permutation.permuted_fits"])
				sameNumbers(t, "permutation.p_value", []float64{test.PValue}, expected["permutation.p_value"])
			}
		}
	}
	for _, c := range []struct {
		alpha float64
		n     int
		want  int
	}{{math.NaN(), 19, 0}, {0, 19, 1}, {0.05, 99, 5}} {
		if got := must(PermutationStopAfter(c.alpha, c.n))(t); got != c.want {
			t.Fatalf("PermutationStopAfter(%v, %d) = %d", c.alpha, c.n, got)
		}
	}
	if _, err := PermutationStopAfter(1.5, 19); err == nil {
		t.Fatal("stop_alpha 1.5 was accepted")
	}
}

// linearity_test(X = x1, x2, g of wrappers/data.csv, y = end_time, stop_alpha = 0.2), which stops early
func TestLinearityTestIsThatOfR(t *testing.T) {
	_, d := readColumns(t, "wrappers", "data.csv")
	_, expected := referenceLines(t, "nodes", "linearity.txt")
	x := NewTable().Numbers("x1", floats(t, d["x1"])).Numbers("x2", floats(t, d["x2"])).Factor("g", d["g"])
	endTime := floats(t, d["end_time"])
	sameNumbers(t, "ols_residuals", must(OLSResiduals(x, endTime))(t), expected["ols_residuals"])
	opts := DefaultOptions()
	opts.NumTrees, opts.NumBurnIn, opts.NumSamples, opts.NumChains, opts.Seed = 10, 50, 100, 2, Seed(11)
	for _, threads := range []int{1, 4} {
		opts.NumThreads = threads
		test := must(LinearityTest(background, x, endTime, opts, 19, 0.2))(t)
		if len(test.PermutedFits) >= 19 {
			t.Fatal("the test did not stop")
		}
		sameNumbers(t, "permutation.fit", []float64{test.Fit}, expected["permutation.fit"])
		sameNumbers(t, "permutation.permuted_fits", test.PermutedFits, expected["permutation.permuted_fits"])
		sameNumbers(t, "permutation.p_value", []float64{test.PValue}, expected["permutation.p_value"])
	}
}
