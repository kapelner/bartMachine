package bartmachine

// The reference models of bindings/reference, which every language reproduces exactly

import (
	"bytes"
	"context"
	"encoding/csv"
	"math"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"
)

var background = context.Background()

func referenceFile(t *testing.T, name, file string) []byte {
	t.Helper()
	data, err := os.ReadFile(filepath.Join("..", "bindings", "reference", name, file))
	if os.IsNotExist(err) {
		t.Skip("the reference models are in the repository, not in the module")
	}
	if err != nil {
		t.Fatal(err)
	}
	return data
}

func readColumns(t *testing.T, name, file string) (header []string, columns map[string][]string) {
	t.Helper()
	rows, err := csv.NewReader(bytes.NewReader(referenceFile(t, name, file))).ReadAll()
	if err != nil {
		t.Fatal(err)
	}
	columns = map[string][]string{}
	for j, h := range rows[0] {
		for _, row := range rows[1:] {
			columns[h] = append(columns[h], row[j])
		}
	}
	return rows[0], columns
}

func floats(t *testing.T, texts []string) []float64 {
	t.Helper()
	out := make([]float64, len(texts))
	for i, s := range texts {
		if out[i] = math.NaN(); s != "" {
			var err error
			if out[i], err = strconv.ParseFloat(s, 64); err != nil {
				t.Fatal(err)
			}
		}
	}
	return out
}

func referenceTable(t *testing.T, name string) *Table {
	_, data := readColumns(t, name, "data.csv")
	return NewTable().Numbers("x1", floats(t, data["x1"])).Numbers("x2", floats(t, data["x2"])).Factor("group", data["group"], "")
}

func fitReference(t *testing.T, name string, threads int) *Model {
	t.Helper()
	opts, y := referenceProblem(t, name, threads)
	m, err := BartMachine(background, referenceTable(t, name), y, opts)
	if err != nil {
		t.Fatal(err)
	}
	return m
}

// referenceProblem gives the options and the response of a reference model.
func referenceProblem(t *testing.T, name string, threads int) (*Options, Response) {
	t.Helper()
	opts := DefaultOptions()
	opts.NumThreads = threads
	for _, line := range strings.Fields(string(referenceFile(t, name, "options.txt"))) {
		key, text, _ := strings.Cut(line, "=")
		value, err := strconv.Atoi(text)
		if err != nil {
			t.Fatal(err)
		}
		switch key {
		case "num_trees":
			opts.NumTrees = value
		case "num_burn_in":
			opts.NumBurnIn = value
		case "num_samples":
			opts.NumSamples = value
		case "num_chains":
			opts.NumChains = value
		case "seed":
			opts.Seed = Seed(int32(value))
		case "sparse":
			opts.Sparse = Bool(value != 0)
		case "sample_k":
			opts.SampleK = nil
			if value >= 0 {
				opts.SampleK = Bool(value != 0)
			}
		case "use_missing_data":
			opts.UseMissingData = value != 0
		case "missing_indicators":
			opts.MissingIndicators = value != 0
		case "classification":
			if name != "classification" {
				t.Fatal("unexpected classification")
			}
		default:
			t.Fatalf("unknown option %s", key)
		}
	}
	_, data := readColumns(t, name, "data.csv")
	y := Classes(data["y"])
	if name == "regression" {
		y = Values(floats(t, data["y"]))
	}
	return opts, y
}

// must gives a result or ends the test.
func must[T any](value T, err error) func(t *testing.T) T {
	return func(t *testing.T) T {
		t.Helper()
		if err != nil {
			t.Fatal(err)
		}
		return value
	}
}

func checkReference(t *testing.T, name string, m *Model) {
	t.Helper()
	same := func(what string, got, want []float64) {
		t.Helper()
		if !slices.Equal(got, want) {
			t.Errorf("%s differs: %v, and not %v", what, got, want)
		}
	}
	x := referenceTable(t, name)
	got := map[string][]float64{"mean": must(m.Predict(background, x))(t)}
	add := func(what string, intervals []Interval) {
		for _, i := range intervals {
			got[what+"_lower"] = append(got[what+"_lower"], i.Lower)
			got[what+"_upper"] = append(got[what+"_upper"], i.Upper)
		}
	}
	add("credible", must(m.CalcCredibleIntervals(background, x, 0.95))(t))
	if !m.IsClassification() {
		add("prediction", must(m.CalcPredictionIntervals(background, x, 0.95, 0))(t))
	}
	header, want := readColumns(t, name, "predictions.csv")
	if len(header) != len(got) {
		t.Fatalf("%d results for %v", len(got), header)
	}
	for _, h := range header {
		same(h, got[h], floats(t, want[h]))
	}
	draws := must(m.BartMachineGetPosterior(background, x))(t)
	_, want = readColumns(t, name, "posterior_row1.csv")
	same("posterior", draws.Row(0), floats(t, want["draw"]))

	counts := must(m.GetVarCountsOverChain(CountSplits))(t)
	header, want = readColumns(t, name, "split_counts.csv")
	if !slices.Equal(header, m.FeatureNames()) {
		t.Errorf("features %v, and not %v", m.FeatureNames(), header)
	}
	for j, h := range header {
		var column []float64
		for _, c := range counts.Col(j) {
			column = append(column, float64(c))
		}
		same("splits on "+h, column, floats(t, want[h]))
	}
	sigsqs, err := m.GetSigsqs()
	if m.IsClassification() {
		if err == nil {
			t.Error("a classification model has sigma^2")
		}
	} else {
		_, want = readColumns(t, name, "sigsqs.csv")
		same("sigma^2", sigsqs, floats(t, want["sigsq"]))
	}
}

func TestReference(t *testing.T) {
	for _, name := range []string{"regression", "classification"} {
		t.Run(name+"/fitted", func(t *testing.T) {
			want := referenceFile(t, name, "model.bart")
			for _, threads := range []int{1, 4} {
				m := fitReference(t, name, threads)
				checkReference(t, name, m)
				if !bytes.Equal(must(m.MarshalBinary())(t), want) {
					t.Error("the bytes of the saved model differ")
				}
			}
			if !bytes.Equal(must(fitReference(t, name, 1).MarshalBinaryVersion(1))(t), referenceFile(t, name, "model_v1.bart")) {
				t.Error("the bytes of version 1 differ")
			}
		})
		t.Run(name+"/array", func(t *testing.T) {
			// R's bartMachineArr(fit, R = 3), averaged as R's predict() of it does
			_, columns := readColumns(t, name, "array_predictions.csv")
			want := floats(t, columns["mean"])
			table := referenceTable(t, name)
			for _, threads := range []int{1, 4} {
				opts, y := referenceProblem(t, name, threads)
				arr := must(BartMachineArr(background, table, y, opts, 3))(t)
				if len(arr) != 3 || !bytes.Equal(must(arr[0].MarshalBinary())(t), referenceFile(t, name, "model.bart")) {
					t.Fatal("the first model of the array is not the reference model")
				}
				if !slices.Equal(must(PredictBartMachineArr(background, arr, table))(t), want) {
					t.Error("the average of the array differs from R's")
				}
				replicates := must(Replicates(background, table, y, opts, 2))(t)
				for i, m := range replicates {
					if !bytes.Equal(must(m.MarshalBinary())(t), must(arr[i+1].MarshalBinary())(t)) {
						t.Errorf("replicate %d differs from the array's", i+1)
					}
				}
			}
			opts, y := referenceProblem(t, name, 1)
			if _, err := Replicates(background, table, y, opts, 0); err == nil {
				t.Error("no replicates were not refused")
			}
		})
		t.Run(name+"/summary", func(t *testing.T) {
			// R's print() of the fit (1 thread) and of the file, with the build time masked
			buildTime := regexp.MustCompile(`built in [0-9.]+ (secs|mins)`)
			mask := func(text string) string { return buildTime.ReplaceAllString(text, "built in TIME") }
			check := func(file, found string, err error) {
				t.Helper()
				if err != nil {
					t.Fatal(err)
				}
				if want := mask(string(referenceFile(t, name, file))); mask(found) != want {
					t.Errorf("%s: the summary is\n%s\nand R's\n%s", file, found, want)
				}
			}
			m := fitReference(t, name, 1)
			if m.NumRows() != 60 {
				t.Errorf("NumRows: %d", m.NumRows())
			}
			text, err := m.Summary()
			check("summary_fit.txt", text, err)
			if name == "classification" {
				text, err = m.SummaryWith([]string{"0", "1"}, 0.7)
				check("summary_fit_prob_rule_0.7.txt", text, err)
			}
			loaded := must(loadAs[*Model](filepath.Join("..", "bindings", "reference", name, "model.bart")))(t)
			if loaded.NumRows() != 0 {
				t.Errorf("NumRows of a loaded model: %d", loaded.NumRows())
			}
			text, err = loaded.Summary()
			check("summary_loaded.txt", text, err)
			if !strings.HasPrefix(loaded.String(), "bartmachine.Model for ") {
				t.Errorf("String: %s", loaded)
			}
		})
		t.Run(name+"/loaded", func(t *testing.T) {
			want := referenceFile(t, name, "model.bart")
			m := must(loadAs[*Model](filepath.Join("..", "bindings", "reference", name, "model.bart")))(t)
			checkReference(t, name, m)
			if !bytes.Equal(must(m.MarshalBinary())(t), want) {
				t.Error("the bytes of the loaded model differ")
			}
			columns := m.TrainingColumns()
			if len(columns) != 3 || columns[0].Name != "x1" || columns[0].Levels != nil || columns[2].Name != "group" ||
				!slices.Equal(columns[2].Levels, []string{"blue", "green", "red"}) {
				t.Errorf("training columns: %v", columns)
			}
		})
	}
}
