//go:build vignette

// The vignette, docs/vignette.md (the counterpart of R's vignette): its code, run, and its numbers, compared with R's.
//
// Every block of Go of the vignette is in this file, word for word and in the order of the vignette (TestVignette checks that): blocks that
// declare types and functions at the level of the file, the others in TestVignette, each followed by endBlock(...). What a block prints must be the
// output shown under it in the vignette, and every number that it prints (the names, if it prints none) must equal, as text, the next of those that the same block of R's
// vignette printed (bindings/vignette/r_outputs.txt, a block per code block of R/vignettes/bartMachine.Rnw, under "##### line N").
//
// The vignette builds a few hundred models, so this file has a build tag of its own:
//
//	go test -tags vignette -run Vignette -timeout 0 .
//
// With VIGNETTE_OUTPUTS=<file> it writes the outputs it found there, for docs/vignette_tool.py, which also writes the blocks into this file.
package bartmachine_test

import (
	"cmp"
	"context"
	"crypto/sha256"
	"encoding/csv"
	"encoding/hex"
	"fmt"
	"image/png"
	"io"
	"math"
	"net/http"
	"os"
	"path/filepath"
	"regexp"
	"runtime"
	"slices"
	"strconv"
	"strings"
	"testing"
	"time"

	bartmachine "github.com/kapelner/bartMachine/go/v2"
)

// numberTokens: the numbers of a text, without the indices of R's vectors and matrices ([1], [1,]) and the digits in names (X1, M_bore)
func numberTokens(text string) []string {
	text = regexp.MustCompile(`\[\d*,?\d*\]`).ReplaceAllString(text, " ")
	var tokens []string
	number := regexp.MustCompile(`-?\d+(?:\.\d+)?(?:[eE][-+]?\d+)?`)
	for _, m := range number.FindAllStringIndex(text, -1) {
		word := func(c byte) bool {
			return c == '_' || c == '.' || c == '-' || c == ']' || (c >= '0' && c <= '9') || (c|0x20 >= 'a' && c|0x20 <= 'z')
		}
		if (m[0] > 0 && word(text[m[0]-1]) && text[m[0]-1] != ']') || (m[1] < len(text) && word(text[m[1]]) && !(text[m[1]] == '.' && (m[1]+1 == len(text) || text[m[1]+1] == ' ' || text[m[1]+1] == '\n'))) {
			continue
		}
		tokens = append(tokens, text[m[0]:m[1]])
	}
	return tokens
}

var buildTime = regexp.MustCompile(`built in [0-9.]+ (secs|mins)`)

// maskBuildTime replaces the time of a summary's "built in X secs", which differs from run to run.
func maskBuildTime(text string) string { return buildTime.ReplaceAllString(text, "built in TIME") }

func rTokens(rOutputs string, line int) []string {
	return numberTokens(maskBuildTime(rOutput(rOutputs, line)))
}

// rWords: the names in an output of R: its strings (a rule of selection as the package names it, "local"), or the values of a factor
func rWords(text string) []string {
	var words []string
	for _, m := range regexp.MustCompile(`"([^"]+)"`).FindAllStringSubmatch(text, -1) {
		words = append(words, regexp.MustCompile(`^important_vars_(\w+)_names$`).ReplaceAllString(m[1], "$1"))
	}
	if factor := regexp.MustCompile(`(?m)^\[1\] (.*)\nLevels:`).FindStringSubmatch(text); words == nil && factor != nil {
		words = strings.Fields(factor[1])
	}
	return words
}

// printedWords: the names that a block prints; what stands before a colon is a label
func printedWords(text string) []string {
	return regexp.MustCompile(`[A-Za-z_]\w*`).FindAllString(regexp.MustCompile(`(?m)^[^:\n]*:`).ReplaceAllString(text, ""), -1)
}

// rOutput: what R's vignette printed in the block of code at this line of bartMachine.Rnw
func rOutput(rOutputs string, line int) string {
	// a line may have a header without code too (the file lists the blocks again): the block is the header followed by code and outputs
	header := fmt.Sprintf("##### line %d (", line)
	for from := 0; ; {
		start := strings.Index(rOutputs[from:], header)
		if start < 0 {
			panic(fmt.Sprintf("r_outputs.txt has no block at line %d", line))
		}
		block := rOutputs[from+start:]
		next := len(block)
		if e := strings.Index(block[1:], "\n##### line "); e >= 0 {
			next = e + 1
		}
		if now := strings.Index(block[:next], "\n----- now\n"); now >= 0 {
			return block[now+len("\n----- now\n") : next]
		}
		from += start + 1
	}
}

type vignetteBlock struct {
	code, output string
	topLevel     bool
}

func vignetteBlocks(markdown string) []vignetteBlock {
	var out []vignetteBlock
	re := regexp.MustCompile("(?ms)^```go\n(.*?)^```\n(?:```text\n(.*?)^```\n)?")
	for _, m := range re.FindAllStringSubmatch(markdown, -1) {
		first := m[1]
		for strings.HasPrefix(first, "//") {
			first = first[strings.Index(first, "\n")+1:]
		}
		out = append(out, vignetteBlock{code: m[1], output: m[2], topLevel: strings.HasPrefix(first, "func ") || strings.HasPrefix(first, "type ")})
	}
	return out
}

var (
	stdout  *os.File
	printed []struct {
		text    string
		rLines  []int
		dropped bool
	}
)

// endBlock: the end of a block of the vignette, whose output is compared with that of the blocks of R's vignette at these lines
func endBlock(rLines ...int) {
	text := Must(os.ReadFile(stdout.Name()))
	if err := stdout.Truncate(0); err != nil {
		panic(err)
	}
	if _, err := stdout.Seek(0, 0); err != nil {
		panic(err)
	}
	printed = append(printed, struct {
		text    string
		rLines  []int
		dropped bool
	}{string(text), rLines, false})
}

func TestTokens(t *testing.T) {
	if got := numberTokens("[1]  9.48 -0.5 X1 M_bore [2,] 1e-05 (4 chains) 4 cores."); !slices.Equal(got, []string{"9.48", "-0.5", "1e-05", "4", "4"}) {
		t.Fatal(got)
	}
}

func TestVignette(t *testing.T) {
	markdown := string(Must(os.ReadFile(filepath.Join("docs", "vignette.md"))))
	blocks := vignetteBlocks(markdown)
	source := strings.Split(string(Must(os.ReadFile("vignette_test.go"))), "\n")
	for i := range source {
		source[i] = strings.TrimSpace(source[i])
	}
	// the blocks at the level of the file and those in vignette() each in their order
	fromOf := map[bool]int{}
	for i, b := range blocks {
		from := fromOf[b.topLevel]
		wanted := strings.Split(strings.TrimRight(b.code, "\n"), "\n")
		for j := range wanted {
			wanted[j] = strings.TrimSpace(wanted[j])
		}
		k := from
		for ; k+len(wanted) <= len(source) && !slices.Equal(source[k:k+len(wanted)], wanted); k++ {
		}
		if k+len(wanted) > len(source) {
			t.Fatalf("block %d of the vignette is not in vignette_test.go (after line %d):\n%s", i+1, from, b.code)
		}
		fromOf[b.topLevel] = k + len(wanted)
	}
	figures := filepath.Join("docs", "vignette")
	if err := os.MkdirAll(figures, 0o755); err != nil {
		t.Fatal(err)
	}
	rOutputs := string(Must(os.ReadFile(filepath.Join("..", "bindings", "vignette", "r_outputs.txt"))))
	stdout = Must(os.CreateTemp("", "vignette"))
	defer os.Remove(stdout.Name())
	real := os.Stdout
	os.Stdout = stdout
	func() {
		defer func() { os.Stdout = real }()
		vignette()
	}()
	var bodyBlocks []vignetteBlock
	for _, b := range blocks {
		if !b.topLevel {
			bodyBlocks = append(bodyBlocks, b)
		}
	}
	if len(printed) != len(bodyBlocks) {
		t.Fatalf("the test ran %d blocks and the vignette has %d", len(printed), len(bodyBlocks))
	}
	if file := os.Getenv("VIGNETTE_OUTPUTS"); file != "" {
		var all strings.Builder
		for i, p := range printed {
			fmt.Fprintf(&all, "----- block %d\n%s", i+1, p.text)
		}
		if err := os.WriteFile(file, []byte(all.String()), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	for i, p := range printed {
		if maskBuildTime(p.text) != maskBuildTime(bodyBlocks[i].output) {
			t.Errorf("block %d: the vignette shows\n%s\nand the code printed\n%s", i+1, bodyBlocks[i].output, p.text)
		}
		if len(p.rLines) == 0 {
			continue
		}
		var r []string
		for _, line := range p.rLines {
			r = append(r, rTokens(rOutputs, line)...)
		}
		tokens := numberTokens(maskBuildTime(p.text))
		if len(tokens) == 0 { // names, all of R's and in its order, or R's TRUE
			var output strings.Builder
			for _, line := range p.rLines {
				output.WriteString(rOutput(rOutputs, line) + "\n")
			}
			words := printedWords(p.text)
			if !(strings.TrimSpace(p.text) == "true" && strings.Contains(output.String(), "TRUE")) && (words == nil || !slices.Equal(words, rWords(output.String()))) {
				t.Errorf("block %d (R's lines %v): %v are not R's names %v", i+1, p.rLines, words, rWords(output.String()))
			}
		}
		position := 0
		for _, token := range tokens {
			k := slices.Index(r[position:], token)
			if k < 0 {
				t.Errorf("block %d (R's lines %v): %s is not among R's numbers %v", i+1, p.rLines, token, r[position:])
				break
			}
			position += k + 1
		}
	}
}

// TOP-LEVEL BLOCKS
type Column struct {
	Name     string
	Numbers  []float64
	Labels   []string
	IsFactor bool
}

type Frame []Column

func ReadCSV(path string) Frame {
	file, err := os.Open(path)
	if err != nil {
		panic(err)
	}
	defer file.Close()
	records, err := csv.NewReader(file).ReadAll()
	if err != nil {
		panic(err)
	}
	frame := make(Frame, len(records[0]))
	for j, name := range records[0] {
		frame[j].Name = name
		for _, record := range records[1:] {
			if _, err := strconv.ParseFloat(record[j], 64); err != nil && record[j] != "" {
				frame[j].IsFactor = true
			}
		}
		for _, record := range records[1:] {
			if frame[j].IsFactor {
				frame[j].Labels = append(frame[j].Labels, record[j])
			} else if v, err := strconv.ParseFloat(record[j], 64); err == nil {
				frame[j].Numbers = append(frame[j].Numbers, v)
			} else {
				frame[j].Numbers = append(frame[j].Numbers, math.NaN())
			}
		}
	}
	return frame
}

func (f Frame) Column(name string) Column {
	for _, c := range f {
		if c.Name == name {
			return c
		}
	}
	panic("no column " + name)
}

func (f Frame) NumRows() int { return max(len(f[0].Numbers), len(f[0].Labels)) }

func (f Frame) IsMissing(i int) bool {
	for _, c := range f {
		if (c.IsFactor && c.Labels[i] == "") || (!c.IsFactor && math.IsNaN(c.Numbers[i])) {
			return true
		}
	}
	return false
}

func (f Frame) Rows(rows []int) Frame {
	out := make(Frame, len(f))
	for j, c := range f {
		out[j] = Column{Name: c.Name, IsFactor: c.IsFactor}
		for _, i := range rows {
			if c.IsFactor {
				out[j].Labels = append(out[j].Labels, c.Labels[i])
			} else {
				out[j].Numbers = append(out[j].Numbers, c.Numbers[i])
			}
		}
	}
	return out
}

func (f Frame) Without(names ...string) Frame {
	var out Frame
	for _, c := range f {
		if !slices.Contains(names, c.Name) {
			out = append(out, c)
		}
	}
	return out
}

func (f Frame) Table() *bartmachine.Table {
	table := bartmachine.NewTable()
	for _, c := range f {
		if c.IsFactor {
			table = table.Factor(c.Name, c.Labels, "")
		} else {
			table = table.Numbers(c.Name, c.Numbers)
		}
	}
	return table
}

func Seq(from, to int) []int {
	var out []int
	for i := from; i < to; i++ {
		out = append(out, i)
	}
	return out
}

func Round(x float64, digits int) float64 {
	v, _ := strconv.ParseFloat(strconv.FormatFloat(x, 'f', digits, 64), 64)
	return v
}

func R7(x float64) float64 {
	v, _ := strconv.ParseFloat(strconv.FormatFloat(x, 'e', 6, 64), 64)
	return v
}

func Must[T any](v T, err error) T {
	if err != nil {
		panic(err)
	}
	return v
}

func KFoldCV(ctx context.Context, x *bartmachine.Table, y []float64, o *bartmachine.Options, kFolds int) string {
	yHat := Must(bartmachine.KFoldCv(ctx, x, bartmachine.Values(y), o, nil, bartmachine.Folds{KFolds: kFolds}))
	e := Must(bartmachine.ErrorsOfRegression(y, yHat.Col(0))) // as R's k_fold_cv computes them
	return fmt.Sprintf("L1_err %v\nL2_err %v\nrmse %v\nPseudoRsq %v", R7(e.L1), R7(e.L2), R7(e.RMSE), R7(e.PseudoRsq))
}

type CV struct {
	Model    *bartmachine.Model
	Best     bartmachine.GridPoint
	Grid     []bartmachine.GridPoint
	OOSError []float64
}

func BartMachineCV(ctx context.Context, x *bartmachine.Table, y []float64, o func(numChains int) *bartmachine.Options, alphaCVs []float64) CV {
	var grid []bartmachine.GridPoint
	for _, alpha := range alphaCVs {
		for _, k := range []float64{2, 3, 5} {
			for _, nuQ := range [][2]float64{{3, 0.9}, {3, 0.99}, {10, 0.75}} {
				for _, numTrees := range []int{50, 200} {
					grid = append(grid, bartmachine.GridPoint{K: k, Nu: nuQ[0], Q: nuQ[1], Alpha: alpha, NumTrees: numTrees})
				}
			}
		}
	}
	cv := Must(bartmachine.KFoldCv(ctx, x, bartmachine.Values(y), o(1), grid, bartmachine.Folds{KFolds: 5}))
	out := CV{Grid: grid}
	best := 0
	for g := range grid {
		out.OOSError = append(out.OOSError, Must(bartmachine.ErrorsOfRegression(y, cv.Col(g))).RMSE)
		if out.OOSError[g] < out.OOSError[best] {
			best = g
		}
	}
	out.Best = grid[best]
	final := o(0) // four chains on four threads, as R's default on four cores
	final.NumThreads = 4
	final.K, final.Nu, final.Q, final.Alpha, final.NumTrees = out.Best.K, out.Best.Nu, out.Best.Q, out.Best.Alpha, out.Best.NumTrees
	out.Model = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), final))
	return out
}

// RVector writes numbers as R prints a vector: with the same decimals for all, as many as one of them needs for 7 significant digits.
func RVector(values []float64) string {
	d := 0
	for _, v := range values {
		if digits := max(0, 6-int(math.Floor(math.Log10(math.Abs(v))))); digits > 0 {
			d = max(d, len(strings.TrimRight(strings.Split(strconv.FormatFloat(v, 'f', digits, 64), ".")[1], "0")))
		}
	}
	var out []string
	for _, v := range values {
		out = append(out, strconv.FormatFloat(v, 'f', d, 64))
	}
	return strings.Join(out, " ")
}

func SavePNG(name string, figure *bartmachine.Figure, err error, width, height int) {
	if err != nil {
		panic(err)
	}
	file := Must(os.Create(filepath.Join("docs", "vignette", name)))
	defer file.Close()
	// as a compressed PNG file: Figure.PNG writes one without compression
	if err := png.Encode(file, figure.Image(width, height, 1)); err != nil {
		panic(err)
	}
}

// columnOfTests writes numbers as R prints a column of a data frame: with the same decimals for all, as many as one of them needs for 7 significant
// digits, or all as powers of ten if that takes more than 10 decimals.
func columnOfTests(values []float64) []string {
	decimals := 0
	for _, v := range values {
		if v == 0 || math.IsNaN(v) {
			continue
		}
		if digits := 6 - int(math.Floor(math.Log10(math.Abs(v)))); digits > 0 {
			decimals = max(decimals, len(strings.TrimRight(strings.Split(strconv.FormatFloat(v, 'f', digits, 64), ".")[1], "0")))
		}
	}
	var out []string
	for _, v := range values {
		if math.IsNaN(v) {
			out = append(out, "NA")
		} else if decimals > 10 {
			out = append(out, strconv.FormatFloat(v, 'e', 6, 64))
		} else {
			out = append(out, strconv.FormatFloat(v, 'f', decimals, 64))
		}
	}
	return out
}

// PrintTests prints the tests of a check, their numbers as R prints them.
func PrintTests(checks *bartmachine.AssumptionChecks) {
	var statistic, df, pValue []float64
	for _, t := range checks.Tests {
		statistic, df, pValue = append(statistic, t.Statistic), append(df, t.DF), append(pValue, t.PValue)
	}
	s, d, p := columnOfTests(statistic), columnOfTests(df), columnOfTests(pValue)
	fmt.Printf("%16s %13s %3s %12s %4s\n", "test", "statistic", "df", "p_value", "n")
	for i, t := range checks.Tests {
		fmt.Printf("%16s %13s %3s %12s %4d\n", t.Test, s[i], d[i], p[i], t.N)
	}
}

// RColumn formats a column as R's format() does: rounded to digits decimals or, if significant, to so many significant digits, and every value
// with the decimals that the value needing most of them needs.
func RColumn(values []float64, digits int, significant bool) []string {
	rounded := make([]float64, len(values))
	decimals := 0
	for i, v := range values {
		if significant {
			rounded[i], _ = strconv.ParseFloat(strconv.FormatFloat(v, 'e', digits-1, 64), 64)
		} else {
			rounded[i] = Round(v, digits)
		}
		if _, fraction, found := strings.Cut(strconv.FormatFloat(rounded[i], 'f', -1, 64), "."); found {
			decimals = max(decimals, len(fraction))
		}
	}
	out := make([]string, len(values))
	for i, v := range values {
		if !significant {
			v = rounded[i]
		}
		out[i] = strconv.FormatFloat(v, 'f', decimals, 64)
	}
	return out
}

// Ends writes intervals as R prints their matrix, a column at a time.
func Ends(intervals []bartmachine.Interval, digits int) string {
	lower, upper := make([]float64, len(intervals)), make([]float64, len(intervals))
	for k, i := range intervals {
		lower[k], upper[k] = i.Lower, i.Upper
	}
	l, u := RColumn(lower, digits, false), RColumn(upper, digits, false)
	rows := make([]string, len(intervals))
	for k := range rows {
		rows[k] = l[k] + " " + u[k]
	}
	return strings.Join(rows, "\n")
}

func Quantile(values []float64, p float64) float64 {
	var v []float64
	for _, value := range values {
		if !math.IsNaN(value) {
			v = append(v, value)
		}
	}
	slices.Sort(v)
	h := float64(len(v)-1) * p
	below := int(math.Floor(h))
	return v[below] + (h-math.Floor(h))*(v[min(below+1, len(v)-1)]-v[below])
}

func PDPlot(ctx context.Context, model *bartmachine.Model, x *bartmachine.Table, valuesOf []float64, feature string) (*bartmachine.Figure, error) {
	var values []float64
	for _, p := range []float64{0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95} {
		values = append(values, Quantile(valuesOf, p))
	}
	dependence, err := model.PdPlot(ctx, x, feature, values, 0.95, true)
	if err != nil {
		return nil, err
	}
	return dependence.Figure, nil
}

// RMSE is the RMSE of a prediction for a response, as R's bart_predict_for_test_data() computes it.
func RMSE(prediction, y []float64) float64 {
	return Must(bartmachine.ErrorsOfRegression(y, prediction)).RMSE
}

// Quantiles are R's quantile(), type 7.
func Quantiles(values []float64, at ...float64) []float64 {
	sorted := slices.Sorted(slices.Values(values))
	var out []float64
	for _, p := range at {
		h := float64(len(sorted)-1) * p
		low := int(h)
		high := min(low+1, len(sorted)-1)
		out = append(out, sorted[low]+(h-float64(low))*(sorted[high]-sorted[low]))
	}
	return out
}

func Mean(values []float64) float64 {
	sum := 0.0
	for _, v := range values {
		sum += v
	}
	return sum / float64(len(values))
}

func Correlation(a, b []float64) float64 {
	meanA, meanB := Mean(a), Mean(b)
	var ab, aa, bb float64
	for i := range a {
		ab += (a[i] - meanA) * (b[i] - meanB)
		aa += (a[i] - meanA) * (a[i] - meanA)
		bb += (b[i] - meanB) * (b[i] - meanB)
	}
	return ab / math.Sqrt(aa*bb)
}

// PrintRounded prints columns as R prints round(data.frame(...), digits). The names of the columns and, if given, of the rows come first.
func PrintRounded(digits int, names, rows []string, columns ...[]float64) {
	text := make([][]string, len(columns))
	for j, c := range columns {
		text[j] = RColumn(c, digits, false)
	}
	fmt.Print(strings.Repeat(" ", 16*min(1, len(rows))))
	for _, name := range names {
		fmt.Printf(" %10s", name)
	}
	fmt.Println()
	for i := range columns[0] {
		if len(rows) > 0 {
			fmt.Printf("%-16s", rows[i])
		}
		for j := range columns {
			fmt.Printf(" %10s", text[j][i])
		}
		fmt.Println()
	}
}

// Share is the share of the rows for which a condition holds.
func Share(n int, holds func(i int) bool) float64 {
	count := 0
	for i := range n {
		if holds(i) {
			count++
		}
	}
	return float64(count) / float64(n)
}

func PimaTe(data string) Frame {
	file := filepath.Join(data, "downloaded", "Pima.te.csv")
	url := "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv"
	if _, err := os.Stat(file); err != nil {
		response := Must(http.Get(url))
		defer response.Body.Close()
		if response.StatusCode != http.StatusOK {
			panic(url + ": " + response.Status)
		}
		body := Must(io.ReadAll(response.Body))
		if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
			panic(err)
		}
		if err := os.WriteFile(file, body, 0o644); err != nil {
			panic(err)
		}
	}
	sum := sha256.Sum256(Must(os.ReadFile(file)))
	expected := "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
	if found := hex.EncodeToString(sum[:]); found != expected {
		panic(file + " (from " + url + ") has the SHA-256 " + found + ", not " + expected + ": these are not the data of R's vignette")
	}
	return ReadCSV(file).Without("rownames")
}

// ConfusionMatrix writes the counts of the engine (as R's k_fold_cv), "No" being the first class, whose probability the model predicts.
func ConfusionMatrix(p []float64, labels []string, rule float64) string {
	isNo := make([]float64, len(labels))
	for i, label := range labels {
		if label == "No" {
			isNo[i] = 1
		}
	}
	counts := Must(bartmachine.ErrorsOfClassification(isNo, p, rule)).Counts
	var m [2][2]float64
	for i := range 2 {
		for j := range 2 {
			m[i][j] = float64(counts[i][j])
		}
	}
	return fmt.Sprintf("           predicted No predicted Yes model errors\n"+
		"actual No  %13.3f  %13.3f  %13.3f\nactual Yes %13.3f  %13.3f  %13.3f\nuse errors %13.3f  %13.3f  %13.3f",
		m[0][0], m[0][1], m[0][1]/(m[0][0]+m[0][1]),
		m[1][0], m[1][1], m[1][0]/(m[1][0]+m[1][1]),
		m[1][0]/(m[0][0]+m[1][0]), m[0][1]/(m[0][1]+m[1][1]), (m[0][1]+m[1][0])/(m[0][0]+m[0][1]+m[1][0]+m[1][1]))
}

type NamedColumn struct {
	Name   string
	Values []string
}

func TableText(rowNames []string, columns ...NamedColumn) string {
	text := fmt.Sprintf("%9s", "")
	for _, c := range columns {
		text += fmt.Sprintf(" %9s", c.Name)
	}
	for i, row := range rowNames {
		text += fmt.Sprintf("\n%9s", row)
		for _, c := range columns {
			text += fmt.Sprintf(" %9s", c.Values[i])
		}
	}
	return text
}

func Format(values []float64) []string {
	out := make([]string, len(values))
	for i, v := range values {
		out[i] = strconv.FormatFloat(v, 'f', -1, 64)
	}
	return out
}

func Lung(data string) Frame {
	file := filepath.Join(data, "downloaded", "lung.csv")
	url := "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv"
	if _, err := os.Stat(file); err != nil {
		response := Must(http.Get(url))
		defer response.Body.Close()
		if response.StatusCode != http.StatusOK {
			panic(url + ": " + response.Status)
		}
		if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
			panic(err)
		}
		if err := os.WriteFile(file, Must(io.ReadAll(response.Body)), 0o644); err != nil {
			panic(err)
		}
	}
	sum := sha256.Sum256(Must(os.ReadFile(file)))
	expected := "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
	if found := hex.EncodeToString(sum[:]); found != expected {
		panic(file + " (from " + url + ") has the SHA-256 " + found + ", not " + expected + ": these are not the data of R's vignette")
	}
	used := ReadCSV(file).Without("rownames", "inst", "ph.karno", "pat.karno", "meal.cal", "wt.loss")
	var complete []int
	for i := range used.NumRows() {
		if !used.IsMissing(i) {
			complete = append(complete, i)
		}
	}
	return used.Rows(complete)
}

// END OF TOP-LEVEL BLOCKS

func vignette() {
	// BLOCKS
	ctx := context.Background()
	numThreads := runtime.GOMAXPROCS(0)
	if n, err := strconv.Atoi(os.Getenv("OMP_NUM_THREADS")); err == nil {
		numThreads = n
	}
	options := func(seed int32, numChains int, changes ...func(o *bartmachine.Options)) *bartmachine.Options {
		o := bartmachine.DefaultOptions()
		o.NumThreads, o.Seed, o.NumChains = numThreads, bartmachine.Seed(seed), numChains
		for _, change := range changes {
			change(o)
		}
		return o
	}
	// R's models have a chain per core on four cores: with NumChains 0 and four threads, a model is the same and its summary says so
	onFourThreads := func(o *bartmachine.Options) { o.NumThreads = 4 }
	endBlock()

	data := filepath.Join("..", "bindings", "vignette", "data")
	automobile := ReadCSV(filepath.Join(data, "automobile.csv"))
	var complete []int
	for i := range automobile.NumRows() {
		if !automobile.IsMissing(i) {
			complete = append(complete, i)
		}
	}
	x := automobile.Rows(complete).Without("log_price").Table()
	y := automobile.Rows(complete).Column("log_price").Numbers
	fmt.Println(x.NumRows(), "rows,", x.NumColumns(), "columns")
	endBlock()

	bartMachine, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 0, onFourThreads))
	if err != nil {
		panic(err)
	}
	endBlock()

	fmt.Println(Must(bartMachine.Summary()))
	endBlock(638)

	fmt.Println(KFoldCV(ctx, x, y, options(1, 1), 10))
	endBlock(694)

	seeded := func(numChains int) *bartmachine.Options { return options(1, numChains) }
	bartMachineCV := BartMachineCV(ctx, x, y, seeded, []float64{0.95})
	best := bartMachineCV.Best
	fmt.Printf("bartMachine CV win: k: %v nu, q: %v, %v m: %v\n", best.K, best.Nu, best.Q, best.NumTrees)
	endBlock(780)

	cvSettings := func(o *bartmachine.Options) { o.K, o.Nu, o.Q, o.NumTrees = best.K, best.Nu, best.Q, best.NumTrees }
	fmt.Println(KFoldCV(ctx, x, y, options(1, 1, cvSettings), 10))
	endBlock(804)

	withAlpha := BartMachineCV(ctx, x, y, seeded, []float64{0.5, 0.95})
	lowest := map[float64]float64{0.5: math.Inf(1), 0.95: math.Inf(1)}
	for g, point := range withAlpha.Grid {
		lowest[point.Alpha] = min(lowest[point.Alpha], withAlpha.OOSError[g])
	}
	fmt.Printf("      0.5      0.95\n%s\n", RVector([]float64{lowest[0.5], lowest[0.95]}))
	endBlock(819)

	firstSeven := automobile.Rows(complete[:7]).Without("log_price").Table()
	fmt.Println(RVector(Must(bartMachineCV.Model.Predict(ctx, firstSeven))))
	endBlock(890)

	normality := Must(bartMachineCV.Model.CheckAssumptionErrorNormality(nil))
	PrintTests(normality)
	SavePNG("residuals_qq.png", normality.Figure, nil, 800, 600)
	endBlock(921)

	constant := bartmachine.DefaultHomoskedasticityOptions()
	constant.Seed = bartmachine.Seed(1)
	variance := Must(bartMachineCV.Model.CheckAssumptionHomoskedasticity(ctx, x, constant))
	PrintTests(variance)
	SavePNG("residuals.png", variance.Figure, nil, 800, 600)
	endBlock(981)

	byBodyStyle := bartmachine.DefaultIndependenceOptions()
	byBodyStyle.Groups, byBodyStyle.Seed = automobile.Rows(complete).Column("body_style").Labels, bartmachine.Seed(1)
	PrintTests(Must(bartMachineCV.Model.CheckAssumptionIndependence(ctx, byBodyStyle)))
	endBlock(1119)

	schools := ReadCSV(filepath.Join(data, "independence_groups.csv"))
	xStudents, scores := schools.Without("school", "score").Table(), schools.Column("score").Numbers
	students := Must(bartmachine.BartMachine(ctx, xStudents, bartmachine.Values(scores), options(7, 1)))
	bySchool := bartmachine.DefaultIndependenceOptions()
	bySchool.Groups, bySchool.Seed = schools.Column("school").Labels, bartmachine.Seed(7)
	PrintTests(Must(students.CheckAssumptionIndependence(ctx, bySchool)))
	endBlock(1133)

	var heldIn, heldOut []int
	for i := range schools.NumRows() {
		if i%5 == 4 {
			heldOut = append(heldOut, i)
		} else {
			heldIn = append(heldIn, i)
		}
	}
	training, newStudents := schools.Rows(heldIn), schools.Rows(heldOut)
	trainingScores, newScores := bartmachine.Values(training.Column("score").Numbers), newStudents.Column("score").Numbers
	plainS := Must(bartmachine.BartMachine(ctx, training.Without("school", "score").Table(), trainingScores, options(7, 1)))
	perSchool := bartmachine.DefaultExtendedOptions()
	perSchool.RandomIntercepts = "school"
	interceptS := Must(bartmachine.BartMachineExtended(ctx, training.Without("score").Table(), trainingScores, options(7, 1), perSchool))
	plainMean := Must(plainS.Predict(ctx, newStudents.Without("school", "score").Table()))
	interceptMean := Must(interceptS.Predict(ctx, newStudents.Without("score").Table(), 0.95, false)).Values("mean")
	fmt.Printf("out-of-sample RMSE: plain %.3f, random intercepts %.3f\n", Must(bartmachine.ErrorsOfRegression(newScores, plainMean)).RMSE,
		Must(bartmachine.ErrorsOfRegression(newScores, interceptMean)).RMSE)
	endBlock(1155)

	readings := ReadCSV(filepath.Join(data, "independence_order.csv"))
	ozone := bartmachine.Values(readings.Column("ozone").Numbers)
	dayModel := Must(bartmachine.BartMachine(ctx, readings.Without("ozone").Table(), ozone, options(8, 1)))
	byDay := bartmachine.DefaultIndependenceOptions()
	byDay.Seed = bartmachine.Seed(8)
	for day := range readings.NumRows() {
		byDay.Order = append(byDay.Order, float64(day+1))
	}
	PrintTests(Must(dayModel.CheckAssumptionIndependence(ctx, byDay)))
	endBlock(1176)

	landPlots := ReadCSV(filepath.Join(data, "independence_coordinates.csv"))
	xLand, yields := landPlots.Without("east", "north", "yield").Table(), bartmachine.Values(landPlots.Column("yield").Numbers)
	land := Must(bartmachine.BartMachine(ctx, xLand, yields, options(8, 1)))
	byPlace := bartmachine.DefaultIndependenceOptions()
	byPlace.Seed = bartmachine.Seed(8)
	byPlace.Coordinates = &bartmachine.Matrix[float64]{Rows: landPlots.NumRows(), Cols: 2, // column by column
		Data: slices.Concat(landPlots.Column("east").Numbers, landPlots.Column("north").Numbers)}
	PrintTests(Must(land.CheckAssumptionIndependence(ctx, byPlace)))
	endBlock(1191)

	model := bartMachineCV.Model
	plots := Must(model.PlotConvergenceDiagnostics())
	SavePNG("sigsqs.png", plots.Sigsqs, nil, 800, 600)
	SavePNG("acceptance.png", plots.MhAcceptance, nil, 800, 600)
	SavePNG("tree_num_nodes.png", plots.NumNodes, nil, 800, 600)
	SavePNG("tree_depths.png", plots.TreeDepths, nil, 800, 600)
	endBlock()

	friedman := ReadCSV(filepath.Join(data, "friedman_chains.csv"))
	xFr, yFr := friedman.Without("y").Table(), friedman.Column("y").Numbers
	dispersed := func(o *bartmachine.Options) { o.DispersedStarts = true }
	bartMachineFr := Must(bartmachine.BartMachine(ctx, xFr, bartmachine.Values(yFr), options(1, 4, dispersed)))
	c := Must(bartMachineFr.Convergence())
	fmt.Printf("sigsq  R-hat %.3f  ESS bulk %.0f  ESS tail %.0f\n", c.RHat, c.ESSBulk, c.ESSTail)
	endBlock(1321)

	diagnosticsFr := Must(bartMachineFr.BartMachineConvergenceDiagnostics(ctx, xFr, nil))
	fmt.Print(diagnosticsFr.Text)
	endBlock(1321)

	SavePNG("sigsqs_friedman.png", Must(bartMachineFr.PlotConvergenceDiagnostics("sigsqs")).Sigsqs, nil, 800, 600)
	endBlock()

	thinned := func(o *bartmachine.Options) { o.DispersedStarts, o.Thin = true, 20 }
	bartMachineThin := Must(bartmachine.BartMachine(ctx, xFr, bartmachine.Values(yFr), options(1, 4, thinned)))
	c = Must(bartMachineThin.Convergence())
	fmt.Printf("sigsq  rhat %.2f  ess_bulk %.2f  ess_tail %.2f\n", c.RHat, c.ESSBulk, c.ESSTail)
	endBlock(1471)

	diagnosticsThin := Must(bartMachineThin.BartMachineConvergenceDiagnostics(ctx, xFr, nil)).Results
	rhat, essBulk, essTail := diagnosticsThin.Values("rhat"), diagnosticsThin.Values("ess_bulk"), diagnosticsThin.Values("ess_tail")
	fmt.Println("  rhat ess_bulk ess_tail")
	for i := range 2 {
		fmt.Printf("%d %.2f %.2f %.2f\n", i+1, rhat[i], essBulk[i], essTail[i])
	}
	endBlock(1471)

	burn := ReadCSV(filepath.Join(data, "burn_in.csv"))
	xBurn := burn.Without("smooth", "jumps").Table()
	burnIn := []int{250, 1000, 4000}
	rowFolds := make([]int32, 1000)
	for i := range rowFolds {
		rowFolds[i] = int32(i % 5)
	}
	fmt.Printf("%6s%6d%6d%6d\n", "", burnIn[0], burnIn[1], burnIn[2])
	for _, name := range []string{"smooth", "jumps"} {
		yBurn := burn.Column(name).Numbers
		fmt.Printf("%-6s", name)
		for _, b := range burnIn {
			o := options(1, 4, func(o *bartmachine.Options) { o.NumBurnIn = b })
			yHat := Must(bartmachine.KFoldCv(ctx, xBurn, bartmachine.Values(yBurn), o, nil, bartmachine.Folds{FoldsVec: rowFolds}))
			fmt.Printf("%6.3f", Must(bartmachine.ErrorsOfRegression(yBurn, yHat.Col(0))).RMSE)
		}
		fmt.Println()
	}
	endBlock(1413)

	start := func() *bartmachine.BartMachineBuild[*bartmachine.Model] {
		return Must(bartmachine.BartMachineNoWait(x, bartmachine.Values(y), options(1, 4, func(o *bartmachine.Options) { o.NumSamples, o.Thin = 4000, 100 })))
	}
	naturalBuild := start()
	endBlock()

	for {
		time.Sleep(2 * time.Second)                     // ... do something else ...
		now := Must(naturalBuild.BartMachineProgress()) // now.Progress, now.NumSamplesCompleted, now.Convergence, ...; naturalBuild.String() is R's message
		if now.Done {
			break
		}
	}
	endBlock()

	natural := Must(naturalBuild.BartMachineWait(ctx))
	endBlock()

	naturalValues := Must(natural.SummaryValues(0.5)).Values
	fmt.Printf("rhat %.6e sampling_error %.6e\n", naturalValues.Values("rhat")[0], naturalValues.Values("sampling_error")[0])
	endBlock(1588)

	build := Must(bartmachine.BartMachineNoWait(x, bartmachine.Values(y), options(1, 4, func(o *bartmachine.Options) { o.NumSamples = 4000 })))
	Must(build.BartMachineWatch(ctx, 5*time.Second, func(now *bartmachine.BuildProgress) error {
		SavePNG("background_watch.png", now.Figure, nil, 1000, 570)
		return nil
	}))
	endBlock()

	manualBuild := start()
	time.Sleep(2 * time.Second)
	if err := manualBuild.BartMachineStop(); err != nil {
		panic(err)
	}
	manual := Must(manualBuild.BartMachineWait(ctx))
	if manual.NumSamples() < 1 || manual.NumSamples() >= 4000 {
		panic("the model is not shorter")
	}
	endBlock()

	sigsq := Must(natural.Convergence())
	fmt.Println("draws  rhat  ess_bulk  rmse_train")
	fmt.Printf(" %d  %.2f   %.2f       %.3f\n", natural.NumSamples(), sigsq.RHat, sigsq.ESSBulk, naturalValues.Values("rmse")[0])
	endBlock(1657)

	shorter := func(o *bartmachine.Options) { o.NumSamples, o.Thin = manual.NumSamples(), 100 }
	again := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, manual.NumChains(), shorter)))
	fmt.Println(slices.Equal(Must(again.Predict(ctx, x)), Must(manual.Predict(ctx, x))))
	endBlock(1681)

	row100 := automobile.Rows(complete[99:100]).Without("log_price").Table()
	fmt.Println(Ends(Must(bartMachineCV.Model.CalcCredibleIntervals(ctx, row100, 0.95)), 2))
	endBlock(1725)

	fmt.Println(Ends(Must(bartMachineCV.Model.CalcPredictionIntervals(ctx, row100, 0.95, 0)), 2))
	endBlock(1733)

	test := ReadCSV(filepath.Join(data, "friedman_intervals_test.csv"))
	xTest, fTest, yTest := test.Without("y", "f").Table(), test.Column("f").Numbers, test.Column("y").Numbers
	covered := func(intervals []bartmachine.Interval, v []float64) float64 {
		n := 0
		for i, interval := range intervals {
			if interval.Lower <= v[i] && v[i] <= interval.Upper {
				n++
			}
		}
		return float64(n) / float64(len(v))
	}
	ci := Must(bartMachineFr.CalcCredibleIntervals(ctx, xTest, 0.95))
	fmt.Println(covered(ci, fTest))
	endBlock(1771)

	pred := Must(bartMachineFr.CalcPredictionIntervals(ctx, xTest, 0.95, 0))
	fmt.Println(covered(pred, yTest))
	endBlock(1778)

	yHatTest := Must(bartMachineFr.Predict(ctx, xTest))
	figure, err := bartmachine.PlotYVsYhat(fTest[:500], yHatTest[:500], ci[:500], bartmachine.CredibleIntervals, 0.95, false)
	SavePNG("y_vs_yhat_credible.png", figure, err, 800, 600)
	figure, err = bartmachine.PlotYVsYhat(yTest[:500], yHatTest[:500], pred[:500], bartmachine.PredictionIntervals, 0.95, false)
	SavePNG("y_vs_yhat_prediction.png", figure, err, 800, 600)
	endBlock()

	checking := bartmachine.DefaultCalibrationOptions()
	checking.Seed = bartmachine.Seed(1)
	fmt.Println(Must(bartMachineCV.Model.CheckCalibration(ctx, x, checking)))
	endBlock(1874)

	countData := ReadCSV(filepath.Join(data, "counts.csv"))
	xCount, yCount := countData.Without("y").Table(), countData.Column("y").Numbers
	// NumChains 0 and four threads, as R's default on four cores: four chains, and one chain in the models of the checks' folds
	poisson := Must(bartmachine.BartMachineCount(ctx, xCount, yCount, options(1, 0, onFourThreads), nil))
	overdispersed := bartmachine.DefaultWrapperOptions()
	overdispersed.Family = bartmachine.NegativeBinomial
	negativeBinomial := Must(bartmachine.BartMachineCount(ctx, xCount, yCount, options(1, 0, onFourThreads), overdispersed))
	calibration := Must(poisson.CheckCalibration(ctx, xCount, checking))
	fmt.Println(calibration)
	SavePNG("calibration_poisson.png", calibration.Figure, nil, 800, 600)
	SavePNG("calibration_negative_binomial.png", Must(negativeBinomial.CheckCalibration(ctx, xCount, checking)).Figure, nil, 800, 600)
	endBlock(1903)

	simulating := bartmachine.DefaultPosteriorPredictiveOptions()
	simulating.Seed = bartmachine.Seed(1)
	fmt.Println(Must(poisson.CheckPosteriorPredictive(ctx, xCount, simulating)))
	endBlock(1969)

	comparing := bartmachine.DefaultLogPredictiveDensityOptions()
	comparing.Seed = bartmachine.Seed(1)
	poissonDensity := Must(poisson.LogPredictiveDensity(ctx, xCount, comparing)).Table
	negativeBinomialDensity := Must(negativeBinomial.LogPredictiveDensity(ctx, xCount, comparing)).Table
	logDensity := columnOfTests([]float64{poissonDensity.LogDensity[0], negativeBinomialDensity.LogDensity[0]})
	densitySE := columnOfTests([]float64{poissonDensity.SE[0], negativeBinomialDensity.SE[0]})
	meanDensity := columnOfTests([]float64{poissonDensity.Mean[0], negativeBinomialDensity.Mean[0]})
	fmt.Printf("%17s %11s %8s %9s %3s\n", "", "log_density", "se", "mean", "n")
	for i, name := range []string{"poisson", "negative_binomial"} {
		fmt.Printf("%17s %11s %8s %9s %3d\n", name, logDensity[i], densitySE[i], meanDensity[i], poissonDensity.N[0])
	}
	endBlock(1989)

	regionData := ReadCSV(filepath.Join(data, "error_regions.csv"))
	xRegion, yRegion := regionData.Without("x2", "x3", "y").Table(), bartmachine.Values(regionData.Column("y").Numbers)
	withoutX2X3 := Must(bartmachine.BartMachine(ctx, xRegion, yRegion, options(1, 0, onFourThreads)))
	searching := bartmachine.DefaultSystematicErrorRegionsOptions()
	searching.SearchIn, searching.Seed = regionData.Without("y").Table(), bartmachine.Seed(1)
	regions := Must(withoutX2X3.CheckSystematicErrorRegions(ctx, xRegion, searching)).Table
	meanErrors, pValues := columnOfTests(regions.MeanError), columnOfTests(regions.PValue)
	fmt.Printf("%27s %3s %10s %7s\n", "region", "n", "mean_error", "p_value")
	for i, region := range regions.Region {
		fmt.Printf("%27s %3d %10s %7s\n", region, regions.N[i], meanErrors[i], pValues[i])
	}
	endBlock(2011)

	newCars := automobile.Rows(complete[:3]).Without("log_price")
	copy(newCars.Column("horsepower").Numbers, []float64{100, 200, 600})
	copy(newCars.Column("width").Numbers, []float64{66, 66, 90})
	fmt.Println(Must(bartMachineCV.Model.CheckExtrapolation(ctx, x, newCars.Table(), nil)))
	endBlock(2042)

	twentyTrees := func(o *bartmachine.Options) { cvSettings(o); o.NumTrees = 20 }
	inclusion := Must(bartmachine.InvestigateVarImportance(ctx, x, bartmachine.Values(y), options(1, 4, twentyTrees), 20, 20, bartmachine.CountSplits))
	figure, err = inclusion.Plot(len(inclusion.Features))
	SavePNG("var_importance.png", figure, err, 1200, 600)
	endBlock()

	byTrees := Must(bartmachine.InvestigateVarImportance(ctx, x, bartmachine.Values(y), options(1, 4, twentyTrees), 5, 20, bartmachine.CountTrees))
	mean, _ := byTrees.MeanSD()
	top := Seq(0, len(mean))
	slices.SortStableFunc(top, func(a, b int) int { return cmp.Compare(mean[b], mean[a]) })
	var names, shares []string
	for _, j := range top[:5] {
		names, shares = append(names, byTrees.Features[j]), append(shares, fmt.Sprint(Round(mean[j], 3)))
	}
	fmt.Println(strings.Join(names, " "))
	fmt.Println(strings.Join(shares, " "))
	endBlock(2104)

	covTest := func(columns ...string) *bartmachine.PermutationTest {
		return Must(bartmachine.CovImportanceTest(ctx, x, bartmachine.Values(y), options(1, 4, cvSettings), columns, 100, 0))
	}
	width := covTest("width")
	bodyStyle := covTest("body_style")
	top10 := covTest("width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base")
	omnibus := covTest()
	for _, test := range []*bartmachine.PermutationTest{width, bodyStyle, top10, omnibus} {
		fmt.Println("p_val = ", R7(test.PValue))
	}
	endBlock(2214)

	figure, err = width.Plot(false, len(y), "bartMachine test for importance of covariate(s): width")
	SavePNG("cov_test_width.png", figure, err, 800, 600)
	figure, err = bodyStyle.Plot(false, len(y), "bartMachine test for importance of covariate(s): body_style")
	SavePNG("cov_test_body_style.png", figure, err, 800, 600)
	figure, err = top10.Plot(false, len(y), "bartMachine test for importance of 10 covariates")
	SavePNG("cov_test_top_10.png", figure, err, 800, 600)
	figure, err = omnibus.Plot(false, len(y), "bartMachine omnibus test for covariate importance")
	SavePNG("cov_test_omnibus.png", figure, err, 800, 600)
	endBlock()

	linearity := Must(bartmachine.LinearityTest(ctx, x, y, options(1, 4), 100, 0))
	fmt.Println("p_val = ", R7(linearity.PValue))
	endBlock(2290)

	completeRows := automobile.Rows(complete)
	figure, err = PDPlot(ctx, bartMachineCV.Model, x, completeRows.Column("horsepower").Numbers, "horsepower")
	SavePNG("pd_horsepower.png", figure, err, 800, 600)
	figure, err = PDPlot(ctx, bartMachineCV.Model, x, completeRows.Column("stroke").Numbers, "stroke")
	SavePNG("pd_stroke.png", figure, err, 800, 600)
	endBlock()

	drawing := func(o *bartmachine.Options) {
		o.NumTrees, o.NumSamples, o.PrintTreeIllustrations = 3, 4, true
	}
	Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(10, 1, drawing)))
	pictures := Must(filepath.Glob("BART_sample_*.png"))
	fmt.Println(strings.Join(pictures, " "))
	if err := os.Rename(pictures[0], filepath.Join("docs", "vignette", "tree_illustrations.png")); err != nil {
		panic(err)
	}
	for _, name := range pictures[1:] {
		os.Remove(name)
	}
	endBlock()

	xAll, yAll := automobile.Without("log_price").Table(), automobile.Column("log_price").Numbers
	withIndicators := func(o *bartmachine.Options) { o.UseMissingData, o.MissingIndicators = true, true }
	bartMachineMissing := Must(bartmachine.BartMachine(ctx, xAll, bartmachine.Values(yAll), options(1, 0, onFourThreads, withIndicators)))
	fmt.Println(Must(bartMachineMissing.Summary()))
	endBlock(2470)

	var newFeatures []string
	for _, feature := range bartMachineMissing.FeatureNames() {
		if !slices.Contains(bartMachine.FeatureNames(), feature) {
			newFeatures = append(newFeatures, feature)
		}
	}
	fmt.Println(strings.Join(newFeatures, " "))
	endBlock()

	missingData := func(o *bartmachine.Options) { o.UseMissingData = true }
	bartMachine = Must(bartmachine.BartMachine(ctx, xAll, bartmachine.Values(yAll), options(1, 4, missingData)))
	xStar := automobile.Rows([]int{19}).Without("log_price")
	fmt.Println(Ends(Must(bartMachine.CalcCredibleIntervals(ctx, xStar.Table(), 0.95)), 2))
	endBlock(2537)

	for j := range xStar {
		if xStar[j].Name == "curb_weight" || xStar[j].Name == "symboling" {
			xStar[j].Numbers = []float64{math.NaN()}
		}
	}
	fmt.Println(Ends(Must(bartMachine.CalcCredibleIntervals(ctx, xStar.Table(), 0.95)), 2))
	endBlock(2545)

	selection := bartmachine.Selection{NumReplicates: 10, NumPermutations: 100, NumTrees: 20, Alpha: 0.05}
	vs := Must(bartmachine.VarSelectionByPermute(ctx, xAll, bartmachine.Values(yAll), options(1, 1, missingData), selection))
	byInclusion := func(names []string) string {
		share := func(name string) float64 { return vs.Inclusion[slices.Index(vs.Features, name)] }
		sorted := slices.Clone(names)
		slices.SortStableFunc(sorted, func(a, b string) int { return cmp.Compare(share(b), share(a)) })
		return strings.Join(sorted, " ")
	}
	fmt.Println("local:", byInclusion(vs.Local))
	fmt.Println("global max:", byInclusion(vs.GlobalMax))
	fmt.Println("global SE:", byInclusion(vs.GlobalSE))
	figure, err = vs.Plot(len(vs.Features))
	SavePNG("var_selection.png", figure, err, 1200, 900)
	endBlock(2575, 2585, 2591)

	vsCV := Must(bartmachine.VarSelectionByPermuteCv(ctx, xAll, bartmachine.Values(yAll), options(1, 4, missingData), bartmachine.DefaultSelectionCV()))
	fmt.Println("best method:", vsCV.BestMethod)
	fmt.Println("important variables:", strings.Join(vsCV.ImportantVarsCV, " "))
	endBlock(2638)

	prior := make([]float64, 100)
	for j := range prior {
		prior[j] = 1
		if j < 5 {
			prior[j] = 10
		}
	}
	train := ReadCSV(filepath.Join(data, "friedman_informed_train.csv"))
	test = ReadCSV(filepath.Join(data, "friedman_informed_test.csv"))
	x, y = train.Without("y").Table(), train.Column("y").Numbers
	xTest, yTest = test.Without("y").Table(), test.Column("y").Numbers
	notSparse := func(o *bartmachine.Options) { o.Sparse = bartmachine.Bool(false) }
	bartMachine = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, notSparse)))
	informed := func(o *bartmachine.Options) { o.CovPriorVec = prior }
	bartMachineInformed := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, informed, notSparse)))
	fmt.Println(R7(RMSE(Must(bartMachine.Predict(ctx, xTest)), yTest)))
	fmt.Println(R7(RMSE(Must(bartMachineInformed.Predict(ctx, xTest)), yTest)))
	endBlock(2731, 2740)

	sparse := func(o *bartmachine.Options) { o.Sparse = bartmachine.Bool(true) }
	bartMachineSparse := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, sparse)))
	fmt.Println(R7(RMSE(Must(bartMachineSparse.Predict(ctx, xTest)), yTest)))
	endBlock(2758)

	splitWeights := Must(bartMachineSparse.SplitProbabilities())
	byWeight := Seq(0, len(splitWeights))
	slices.SortStableFunc(byWeight, func(a, b int) int { return cmp.Compare(splitWeights[b], splitWeights[a]) })
	names, shares = nil, nil
	for _, j := range byWeight[:7] {
		names, shares = append(names, bartMachineSparse.FeatureNames()[j]), append(shares, fmt.Sprint(Round(splitWeights[j], 3)))
	}
	fmt.Println(strings.Join(names, " "))
	fmt.Println(strings.Join(shares, " "))
	endBlock(2765)

	train = ReadCSV(filepath.Join(data, "friedman_interactions_train.csv"))
	x, y = train.Without("y").Table(), train.Column("y").Numbers
	bartMachine = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4)))
	twenty := func(o *bartmachine.Options) { o.NumTrees = 20 }
	interactions := Must(bartmachine.InteractionInvestigator(ctx, x, bartmachine.Values(y), options(1, 4, twenty), 25, 20))
	figure, err = interactions.Plot(10)
	SavePNG("interactions.png", figure, err, 1200, 600)
	endBlock()

	test = ReadCSV(filepath.Join(data, "friedman_interactions_test.csv"))
	xTest, yTest = test.Without("y").Table(), test.Column("y").Numbers
	groups := [][]string{{"X1", "X2"}, {"X3"}, {"X4"}, {"X5"}}
	constrained := func(o *bartmachine.Options) { o.InteractionConstraints = groups }
	bartMachineConstrained := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4, constrained)))
	fmt.Println(R7(RMSE(Must(bartMachine.Predict(ctx, xTest)), yTest)))
	fmt.Println(R7(RMSE(Must(bartMachineConstrained.Predict(ctx, xTest)), yTest)))
	endBlock(2880, 2891)

	heavy := ReadCSV(filepath.Join(data, "heavy_tailed_train.csv"))
	heavyTest := ReadCSV(filepath.Join(data, "heavy_tailed_test.csv"))
	xHeavy, yHeavy := heavy.Without("y").Table(), heavy.Column("y").Numbers
	xHeavyTest, yHeavyTest := heavyTest.Without("y").Table(), heavyTest.Column("y").Numbers
	bartMachineDefault := Must(bartmachine.BartMachine(ctx, xHeavy, bartmachine.Values(yHeavy), options(2, 4)))
	grid100 := func(o *bartmachine.Options) { o.NumCuts = 100 }
	bartMachineGrid := Must(bartmachine.BartMachine(ctx, xHeavy, bartmachine.Values(yHeavy), options(2, 4, grid100)))
	fmt.Println(R7(RMSE(Must(bartMachineDefault.Predict(ctx, xHeavyTest)), yHeavyTest)))
	fmt.Println(R7(RMSE(Must(bartMachineGrid.Predict(ctx, xHeavyTest)), yHeavyTest)))
	endBlock(2917, 2933)

	clinics := ReadCSV(filepath.Join(data, "random_intercepts.csv"))
	parts := bartmachine.DefaultExtendedOptions()
	parts.LinearCovariates, parts.RandomIntercepts = []string{"x1"}, "g"
	mixed := Must(bartmachine.BartMachineExtended(ctx, clinics.Without("y").Table(), bartmachine.Values(clinics.Column("y").Numbers), options(1, 1), parts))
	linearPart := Must(mixed.GetLinearPart())
	fmt.Println(RVector(Quantiles(linearPart.Values("beta"), 0.025, 0.5, 0.975)))
	endBlock(2970)

	trueIntercepts := ReadCSV(filepath.Join(data, "random_intercepts_groups.csv")).Column("intercept").Numbers
	intercepts := Must(bartmachine.Reduce(linearPart.Get("random_intercepts").Matrix(), false, true, false)) // the means of the columns
	fmt.Println(Round(Correlation(trueIntercepts, intercepts), 3))
	endBlock(2987)

	timesData := ReadCSV(filepath.Join(data, "censored.csv"))
	xTimes, logTimes := timesData.Without("y", "censored").Table(), bartmachine.Values(timesData.Column("y").Numbers)
	lost := bartmachine.DefaultExtendedOptions()
	for _, c := range timesData.Column("censored").Numbers {
		lost.Censored = append(lost.Censored, c == 1)
	}
	aft := Must(bartmachine.BartMachineExtended(ctx, xTimes, logTimes, options(2, 1), lost))
	naive := Must(bartmachine.BartMachine(ctx, xTimes, logTimes, options(2, 1)))
	threePoints := bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.5, 0.9}).Numbers("x2", []float64{0.5, 0.5, 0.5})
	ofAft, ofNaive := Must(aft.Predict(ctx, threePoints, 0.95, false)).Values("mean"), Must(naive.Predict(ctx, threePoints))
	atX1 := func(i int) []float64 { return []float64{ofAft[i], ofNaive[i]} }
	PrintRounded(2, []string{"low", "middle", "high"}, []string{"aft", "naive"}, atX1(0), atX1(1), atX1(2))
	endBlock(3010)

	aftCurves := Must(aft.BartMachineAftSurvival(ctx, threePoints, []float64{5, 10, 20, 40}, nil))
	survivalAt := aftCurves.Get("survival_mean").Matrix() // a row per time
	PrintRounded(3, []string{"S(5)", "S(10)", "S(20)", "S(40)"}, nil, survivalAt.Row(0), survivalAt.Row(1), survivalAt.Row(2), survivalAt.Row(3))
	endBlock(3042)

	PrintRounded(6, []string{"estimate", "lower", "upper"}, nil, aftCurves.Values("median_estimate"), aftCurves.Values("median_lower"), aftCurves.Values("median_upper"))
	endBlock(3052)

	noisy := ReadCSV(filepath.Join(data, "heteroskedastic.csv"))
	growingNoise := bartmachine.DefaultExtendedOptions()
	growingNoise.Heteroskedastic = true
	noisyModel := Must(bartmachine.BartMachineExtended(ctx, noisy.Without("y").Table(), bartmachine.Values(noisy.Column("y").Numbers), options(4, 1), growingNoise))
	noisyRows := bartmachine.NewTable().Numbers("x1", []float64{0.5, 0.5, 0.5}).Numbers("x2", []float64{0.1, 0.5, 0.9})
	sdHat := Must(bartmachine.Reduce(Must(noisyModel.BartMachineGetSdPosterior(ctx, noisyRows)), true, true, false)) // the means of the rows
	fmt.Println(strings.Join(RColumn(sdHat, 2, false), " "))
	endBlock(3082)

	ofNoisy := Must(noisyModel.Predict(ctx, noisyRows, 0.95, false))
	PrintRounded(2, []string{"pi_lower", "pi_upper"}, nil, ofNoisy.Values("prediction_lower"), ofNoisy.Values("prediction_upper"))
	endBlock(3095)

	growing, growingTest := ReadCSV(filepath.Join(data, "growing_noise_train.csv")), ReadCSV(filepath.Join(data, "growing_noise_test.csv"))
	xGrowing, xGrowingTest := growing.Without("y", "y_flat", "y_mult").Table(), growingTest.Without("y").Table()
	yGrowing := bartmachine.Values(growing.Column("y").Numbers)
	plain := Must(bartmachine.BartMachine(ctx, xGrowing, yGrowing, options(6, 1)))
	het := Must(bartmachine.BartMachineExtended(ctx, xGrowing, yGrowing, options(6, 1), growingNoise))
	endBlock()

	whiteOnly := bartmachine.DefaultHomoskedasticityOptions()
	whiteOnly.Tests = []string{"white"}
	SavePNG("heteroskedastic_residuals.png", Must(plain.CheckAssumptionHomoskedasticity(ctx, xGrowing, whiteOnly)).Figure, nil, 800, 600)
	endBlock()

	x1Test, x2Test := growingTest.Column("x1").Numbers, growingTest.Column("x2").Numbers
	errorOfMean := func(yHat []float64) float64 {
		sum := 0.0
		for i, v := range yHat {
			sum += math.Pow(5*x1Test[i]+3*x2Test[i]-v, 2)
		}
		return math.Sqrt(sum / float64(len(yHat)))
	}
	hetTest := Must(het.Predict(ctx, xGrowingTest, 0.95, false))
	fmt.Printf("plain %v, heteroskedastic %v\n", Round(errorOfMean(Must(plain.Predict(ctx, xGrowingTest))), 3), Round(errorOfMean(hetTest.Values("mean")), 3))
	endBlock(3157)

	noise, yGrowingTest := make([]float64, len(x1Test)), growingTest.Column("y").Numbers
	for i, v := range x1Test {
		noise[i] = 0.05 + 2.5*v*v
	}
	cuts := Quantiles(noise, 0, 1.0/3, 2.0/3, 1)
	plainEnds := Must(plain.CalcPredictionIntervals(ctx, xGrowingTest, 0.95, 0))
	hetLower, hetUpper := hetTest.Values("prediction_lower"), hetTest.Values("prediction_upper")
	var coverages [3][]float64 // of the rows with low, middle and high noise, by the two models
	for third := range 3 {
		var rows []int
		for i, s := range noise {
			if (s > cuts[third] || third == 0) && s <= cuts[third+1] {
				rows = append(rows, i)
			}
		}
		coverages[third] = []float64{
			Share(len(rows), func(r int) bool { i := rows[r]; return plainEnds[i].Lower <= yGrowingTest[i] && yGrowingTest[i] <= plainEnds[i].Upper }),
			Share(len(rows), func(r int) bool { i := rows[r]; return hetLower[i] <= yGrowingTest[i] && yGrowingTest[i] <= hetUpper[i] })}
	}
	PrintRounded(3, []string{"low", "middle", "high"}, []string{"plain", "heteroskedastic"}, coverages[:]...)
	endBlock(3172)

	allThree := bartmachine.DefaultHomoskedasticityOptions()
	allThree.Seed = bartmachine.Seed(6)
	PrintTests(Must(plain.CheckAssumptionHomoskedasticity(ctx, xGrowing, allThree)))
	endBlock(3195)

	plainFlat := Must(bartmachine.BartMachine(ctx, xGrowing, bartmachine.Values(growing.Column("y_flat").Numbers), options(6, 1)))
	PrintTests(Must(plainFlat.CheckAssumptionHomoskedasticity(ctx, xGrowing, allThree)))
	endBlock(3209)

	ofLog := func(o *bartmachine.Options) { o.ResponseTransform = bartmachine.LogTransform }
	logFit := Must(bartmachine.BartMachineExtended(ctx, xGrowing, bartmachine.Values(growing.Column("y_mult").Numbers), options(8, 1, ofLog), nil))
	ofLogFit := Must(logFit.Predict(ctx, xGrowingTest, 0.95, false))
	fmt.Println(ofLogFit.Names())
	endBlock()

	skewed, fresh := ReadCSV(filepath.Join(data, "skewed_train.csv")), ReadCSV(filepath.Join(data, "skewed_test.csv"))
	xSkew, xFresh := skewed.Without("y_skew", "y_exp").Table(), fresh.Without("y_skew", "y_exp").Table()
	quantileFit := func(p float64) *bartmachine.ExtendedModel {
		ofP := func(o *bartmachine.Options) { o.Quantile = p }
		return Must(bartmachine.BartMachineExtended(ctx, xSkew, bartmachine.Values(skewed.Column("y_skew").Numbers), options(11, 1, ofP), nil))
	}
	q05, q95 := quantileFit(0.05), quantileFit(0.95)
	meanOf := func(model *bartmachine.ExtendedModel, rows *bartmachine.Table) []float64 { return Must(model.Predict(ctx, rows, 0.95, false)).Values("mean") }
	truth := func(p float64) []float64 {
		var out []float64
		for _, x1 := range []float64{0.1, 0.5, 0.9} {
			out = append(out, 4*x1-(0.5+x1)*math.Log(1-p))
		}
		return out
	}
	PrintRounded(2, []string{"q05", "true_q05", "q95", "true_q95"}, nil, meanOf(q05, threePoints), truth(0.05), meanOf(q95, threePoints), truth(0.95))
	endBlock(3287)

	ySkewFresh, lowEnd, highEnd := fresh.Column("y_skew").Numbers, meanOf(q05, xFresh), meanOf(q95, xFresh)
	fmt.Println("below", Round(Share(5000, func(i int) bool { return ySkewFresh[i] < lowEnd[i] }), 3),
		"above", Round(Share(5000, func(i int) bool { return ySkewFresh[i] > highEnd[i] }), 3))
	endBlock(3311)

	yExp, anyErrors := bartmachine.Values(skewed.Column("y_exp").Numbers), func(o *bartmachine.Options) { o.NonparametricErrors = true }
	anyShape := Must(bartmachine.BartMachineExtended(ctx, xSkew, yExp, options(12, 1, anyErrors), nil))
	errorsAt := []float64{-1.5, -0.75, 0, 1, 3}
	density := Must(anyShape.GetErrorDensity(ctx, errorsAt, 0.95))
	trueDensity := make([]float64, 5)
	for i, e := range errorsAt {
		if e >= -1 {
			trueDensity[i] = math.Exp(-(e + 1))
		}
	}
	ends := density.Get("intervals").Matrix()
	PrintRounded(3, []string{"error", "truth", "estimate", "ci_lower", "ci_upper"}, nil, errorsAt, trueDensity, density.Values("density"), ends.Col(0), ends.Col(1))
	endBlock(3337)

	normalErrors := Must(bartmachine.BartMachine(ctx, xSkew, yExp, options(12, 1)))
	shapeEnds, normalEnds := Must(anyShape.Predict(ctx, xFresh, 0.95, false)), Must(normalErrors.CalcPredictionIntervals(ctx, xFresh, 0.95, 0))
	yExpFresh, shapeLower, shapeUpper := fresh.Column("y_exp").Numbers, shapeEnds.Values("prediction_lower"), shapeEnds.Values("prediction_upper")
	below := []float64{Share(5000, func(i int) bool { return yExpFresh[i] < shapeLower[i] }), Share(5000, func(i int) bool { return yExpFresh[i] < normalEnds[i].Lower })}
	above := []float64{Share(5000, func(i int) bool { return yExpFresh[i] > shapeUpper[i] }), Share(5000, func(i int) bool { return yExpFresh[i] > normalEnds[i].Upper })}
	PrintRounded(3, []string{"below", "above"}, []string{"any shape", "normal"}, below, above)
	endBlock(3355)

	visits := ReadCSV(filepath.Join(data, "visits.csv"))
	perHour := bartmachine.DefaultWrapperOptions()
	perHour.Family, perHour.Exposure = bartmachine.NegativeBinomial, visits.Column("hours").Numbers
	visitModel := Must(bartmachine.BartMachineCount(ctx, visits.Without("hours", "visits").Table(), visits.Column("visits").Numbers, options(13, 1), perHour))
	expectedVisits := Must(visitModel.PredictCount(ctx, threePoints, []float64{1, 1, 4}, 0.95, false))
	trueCounts := []float64{math.Exp(1.1), math.Exp(1.5), 4 * math.Exp(1.9)}
	PrintRounded(2, []string{"truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"}, nil, trueCounts, expectedVisits.Values("mean"),
		expectedVisits.Values("lower"), expectedVisits.Values("upper"), expectedVisits.Values("pi_lower"), expectedVisits.Values("pi_upper"), expectedVisits.Values("prob_zero"))
	endBlock(3384)

	kappa := Quantiles(Must(visitModel.SummaryValues()).Values("dispersion"), 0.025, 0.5, 0.975)
	fmt.Println(strings.Join(RColumn(kappa, 2, false), " "))
	endBlock(3400)

	replicates := Must(bartmachine.Replicates(ctx, x, bartmachine.Values(y), options(1, 4), 9))
	yHatArr := Must(bartmachine.PredictBartMachineArr(ctx, append([]*bartmachine.Model{bartMachine}, replicates...), xTest))
	fmt.Println(R7(RMSE(yHatArr, yTest)))
	endBlock(3427)

	bartMachine = Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), options(1, 4)))
	demo := filepath.Join(os.TempDir(), "bart_demo.bart")
	if err := bartMachine.BartMachineSave(demo); err != nil {
		panic(err)
	}
	firstFour := train.Rows([]int{0, 1, 2, 3}).Without("y").Table()
	fmt.Println(R7(float64(Must(os.Stat(demo)).Size()) / 1e6))
	fmt.Println(slices.Equal(Must(Must(bartmachine.BartMachineLoad(demo)).(*bartmachine.Model).Predict(ctx, firstFour)), Must(bartMachine.Predict(ctx, firstFour))))
	endBlock(3542)

	bartMachine = Must(bartmachine.BartMachineLoad(demo)).(*bartmachine.Model)
	firstFour = train.Rows([]int{0, 1, 2, 3}).Without("y").Table()
	fmt.Println(RVector(Must(bartMachine.Predict(ctx, firstFour))))
	endBlock(3465)

	fourThreads := options(1, 4)
	fourThreads.NumThreads = 4
	oneThread := options(1, 4)
	oneThread.NumThreads = 1
	bm4 := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), fourThreads))
	bm1 := Must(bartmachine.BartMachine(ctx, x, bartmachine.Values(y), oneThread))
	fmt.Println(slices.Equal(Must(bm4.Predict(ctx, x)), Must(bm1.Predict(ctx, x))))
	endBlock(3626)

	pima := PimaTe(data)
	x = pima.Without("type").Table()
	labels := pima.Column("type").Labels
	fmt.Println(len(labels), "rows,", len(slices.DeleteFunc(slices.Clone(labels), func(l string) bool { return l != "Yes" })), "with diabetes")
	endBlock()

	classes := bartmachine.ClassesOf(labels, "No")
	// 1 for the first class, "No", whose probability the model predicts; the Brier score as R computes it
	isNo := make([]float64, len(labels))
	for i, label := range labels {
		if label == "No" {
			isNo[i] = 1
		}
	}
	brier := func(p []float64) float64 { return Must(bartmachine.ErrorsOfClassification(isNo, p, 0.5)).Brier }
	var grid []bartmachine.GridPoint
	for _, k := range []float64{2} {
		for _, numTrees := range []int{50, 200} {
			grid = append(grid, bartmachine.GridPoint{K: k, NumTrees: numTrees})
		}
	}
	cv := Must(bartmachine.KFoldCv(ctx, x, classes, options(1, 4), grid, bartmachine.Folds{KFolds: 5}))
	oosError := make([]float64, len(grid))
	bestPoint := 0
	for g := range grid {
		oosError[g] = brier(cv.Col(g))
		if oosError[g] < oosError[bestPoint] {
			bestPoint = g
		}
	}
	k, m := grid[bestPoint].K, grid[bestPoint].NumTrees
	chosen := func(o *bartmachine.Options) { o.K, o.NumTrees = k, m }
	model = Must(bartmachine.BartMachine(ctx, x, classes, options(1, 0, onFourThreads, chosen)))
	fmt.Printf("bartMachine CV win: k: %v m: %v\n", k, m)
	endBlock(3678)

	fmt.Println(Must(model.Summary()))
	endBlock(3689)

	order := Seq(0, len(grid))
	slices.SortStableFunc(order, func(a, b int) int { return cmp.Compare(oosError[a], oosError[b]) })
	for _, g := range order {
		fmt.Printf("%v %d %.4f\n", grid[g].K, grid[g].NumTrees, oosError[g])
	}
	endBlock(3718)

	defaultModel := Must(bartmachine.BartMachine(ctx, x, classes, options(1, 0, onFourThreads)))
	other, target, _ := defaultModel.Classes()
	fmt.Println(Must(defaultModel.SummaryWith([]string{other, target}, 0.7)))
	endBlock(3758)

	oos := Must(bartmachine.KFoldCv(ctx, x, classes, options(1, 4), nil, bartmachine.Folds{KFolds: 10})).Col(0)
	oosErrors := Must(bartmachine.ErrorsOfClassification(isNo, oos, 0.5)) // as R's k_fold_cv computes them
	fmt.Println(ConfusionMatrix(oos, labels, 0.5))
	fmt.Printf("\nbrier_score %v\nlog_loss %v\n", R7(oosErrors.Brier), R7(oosErrors.LogLoss))
	endBlock(3790, 3800)

	firstTwo := pima.Rows([]int{0, 1}).Without("type").Table()
	var probabilitiesOfNo []string
	for _, p := range Must(model.Predict(ctx, firstTwo)) {
		probabilitiesOfNo = append(probabilitiesOfNo, strconv.FormatFloat(p, 'f', 3, 64))
	}
	fmt.Println(strings.Join(probabilitiesOfNo, " "))
	endBlock(3821)

	fmt.Println(Must(model.PredictClass(ctx, firstTwo, 0.5)))
	endBlock(3827)

	age := Must(bartmachine.CovImportanceTest(ctx, x, classes, options(1, 4, chosen), []string{"age"}, 100, 0))
	fmt.Println("p_val = ", R7(age.PValue))
	figure, err = age.Plot(true, len(labels), "bartMachine test for importance of covariate(s): age")
	SavePNG("cov_test_age.png", figure, err, 800, 600)
	endBlock(3850)

	figure, err = PDPlot(ctx, model, x, pima.Column("glu").Numbers, "glu")
	SavePNG("pd_glu.png", figure, err, 800, 600)
	endBlock()

	fmt.Println(Ends(Must(model.CalcCredibleIntervals(ctx, firstTwo, 0.95)), 3))
	endBlock(3898)

	calibration = Must(model.CheckCalibration(ctx, x, checking))
	fmt.Println(calibration)
	SavePNG("calibration_pima.png", calibration.Figure, nil, 800, 600)
	endBlock(3917)

	irisTrain, irisTest := ReadCSV(filepath.Join(data, "iris_train.csv")), ReadCSV(filepath.Join(data, "iris_test.csv"))
	xIris, species := irisTrain.Without("Species").Table(), irisTrain.Column("Species").Labels
	sequential := bartmachine.DefaultMulticlassOptions()
	sequential.MulticlassMethod = bartmachine.Sequential
	mcSequential := Must(bartmachine.BartMachineMulticlass(ctx, xIris, species, options(1, 1), sequential))
	ofThree := Must(mcSequential.Predict(ctx, irisTest.Rows([]int{0, 19, 39}).Without("Species").Table()))
	PrintRounded(3, mcSequential.ClassLabels(), nil, ofThree.Col(0), ofThree.Col(1), ofThree.Col(2))
	endBlock(3966)

	printTestErrors := func(model *bartmachine.MulticlassModel) {
		e := Must(model.BartPredictForTestData(ctx, irisTest.Without("Species").Table(), irisTest.Column("Species").Labels)).Errors
		fmt.Printf("error %.3f  brier %.3f  log_loss %.3f\n", e.Values("misclassified")[0], e.Values("brier")[0], e.Values("log_loss")[0])
	}
	printTestErrors(mcSequential)
	endBlock(3980)

	logLinear := bartmachine.DefaultMulticlassOptions()
	logLinear.MulticlassMethod = bartmachine.Logit
	printTestErrors(Must(bartmachine.BartMachineMulticlass(ctx, xIris, species, options(1, 1), logLinear)))
	endBlock(4015)

	irisGrid := bartmachine.DefaultCVOptions()
	irisGrid.NumTreesCVs, irisGrid.KCVs, irisGrid.Folds = []int{20, 50}, []float64{1, 2}, bartmachine.Folds{KFolds: 3}
	irisCV := Must(bartmachine.BartMachineMulticlassCV(ctx, xIris, species, options(1, 1), nil, irisGrid))
	PrintRounded(3, []string{"k", "num_trees", "brier", "log_loss"}, nil, irisCV.CVStats.Values("k"), irisCV.CVStats.Values("num_trees"),
		irisCV.CVStats.Values("brier_score"), irisCV.CVStats.Values("log_loss"))
	endBlock(4046)

	mcDefault := Must(bartmachine.BartMachineMulticlass(ctx, xIris, species, options(1, 1), nil))
	petalLengths := Quantiles(irisTrain.Column("Petal.Length").Numbers, 0.1, 0.5, 0.9)
	petalLength := Must(mcDefault.PdPlot(ctx, xIris, "Petal.Length", petalLengths, 0.95, false)).Averages // values x draws x classes
	draws, averages := petalLength.Dims[1], make([][]float64, 3)
	for class := range 3 {
		for value := range 3 {
			sum := 0.0
			for draw := range draws {
				sum += petalLength.Values[value+3*(draw+draws*class)]
			}
			averages[class] = append(averages[class], sum/float64(draws))
		}
	}
	PrintRounded(3, mcDefault.ClassLabels(), nil, averages...)
	endBlock(4059)

	petalWidth := Must(bartmachine.CovImportanceTestMulticlass(ctx, xIris, species, options(1, 1), nil, []string{"Petal.Width"}, 20))
	fmt.Println(R7(petalWidth.PValue))
	endBlock(4072)

	grades := ReadCSV(filepath.Join(data, "ordinal.csv"))
	levels := []string{"poor", "fair", "good", "excellent"}
	ordinal := Must(bartmachine.BartMachineOrdinal(ctx, grades.Without("y").Table(), grades.Column("y").Labels, levels, options(3, 1), nil))
	lowAndHigh := bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.9}).Numbers("x2", []float64{0.5, 0.5})
	levelProbs := Must(ordinal.Predict(ctx, lowAndHigh, 0.95, false)).Get("class_probs").Matrix()
	PrintRounded(3, levels, nil, levelProbs.Col(0), levelProbs.Col(1), levelProbs.Col(2), levelProbs.Col(3))
	endBlock(4111)

	cutpoints := Must(bartmachine.Reduce(Must(ordinal.GetCutpoints()), false, true, false)) // the means of the columns
	fmt.Println(strings.Join(RColumn(cutpoints, 2, false), " "))
	endBlock(4126)

	causalData := ReadCSV(filepath.Join(data, "causal.csv"))
	causal := Must(bartmachine.BartMachineCausal(ctx, causalData.Without("z", "y").Table(), causalData.Column("z").Numbers, causalData.Column("y").Numbers,
		options(1, 4), nil))
	summary := Must(causal.SummaryValues())
	estimates := summary.Get("estimates").Matrix()
	n, treated := summary.Values("num_units")[0], summary.Values("num_treated")[0]
	fmt.Printf("n = %g (%g treated), propensity score as covariate: estimated\n", n, treated)
	fmt.Printf("overlap rule \"sd\" flags %g units\n", summary.Values("num_flagged")[0])
	estimands := []string{"ATE", "ATT", "ATC"}
	counts := Format([]float64{n, treated, n - treated})
	fmt.Println(TableText(estimands, NamedColumn{"estimate", RColumn(estimates.Col(0), 4, true)}, NamedColumn{"sd", RColumn(estimates.Col(1), 4, true)},
		NamedColumn{"lower_95", RColumn(estimates.Col(2), 4, true)}, NamedColumn{"upper_95", RColumn(estimates.Col(3), 4, true)}, NamedColumn{"n", counts}))
	endBlock(4171)

	fmt.Println(TableText(estimands, NamedColumn{"estimate", RColumn(estimates.Col(0), 7, true)}, NamedColumn{"std.error", RColumn(estimates.Col(1), 7, true)},
		NamedColumn{"conf.low", RColumn(estimates.Col(2), 7, true)}, NamedColumn{"conf.high", RColumn(estimates.Col(3), 7, true)}, NamedColumn{"n", counts}))
	endBlock(4204)

	assuming := bartmachine.DefaultCausalAssumptionsOptions()
	assuming.Seed = bartmachine.Seed(1)
	assumptions := Must(causal.CheckCausalAssumptions(ctx, causalData.Without("z", "y").Table(), assuming))
	difference, weighted := columnOfTests(assumptions.Balance.Difference), columnOfTests(assumptions.Balance.WeightedDifference)
	fmt.Printf("%9s %12s %19s\n", "covariate", "difference", "weighted_difference")
	for i, covariate := range assumptions.Balance.Covariate {
		fmt.Printf("%9s %12s %19s\n", covariate, difference[i], weighted[i])
	}
	ate := assumptions.Sensitivity // its first row
	fmt.Println("\nestimate    lower strength_estimate strength_interval")
	fmt.Printf("%v %v %17v %17v\n\n", R7(ate.Estimate[0]), R7(ate.Lower[0]), R7(ate.StrengthEstimate[0]), R7(ate.StrengthInterval[0]))
	b := assumptions.Benchmarks
	difference, effect, bias := columnOfTests(b.Difference), columnOfTests(b.Effect), columnOfTests(b.Bias)
	fmt.Printf("%9s %11s %9s %11s\n", "covariate", "difference", "effect", "bias")
	for i, covariate := range b.Covariate {
		fmt.Printf("%9s %11s %9s %11s\n", covariate, difference[i], effect[i], bias[i])
	}
	SavePNG("causal_sensitivity.png", assumptions.Figures.Sensitivity, nil, 800, 600)
	endBlock(4250, 4259, 4267)

	ofForest := func(seed int32, numChains int) *bartmachine.Options {
		o := bartmachine.DefaultBCFModelOptions() // R's: more trees and a longer burn-in
		o.NumThreads, o.Seed, o.NumChains = numThreads, bartmachine.Seed(seed), numChains
		return o
	}
	bcf := Must(bartmachine.BartMachineBcf(ctx, causalData.Without("z", "y").Table(), causalData.Column("z").Numbers, causalData.Column("y").Numbers, ofForest(1, 4), nil))
	bcfSummary := Must(bcf.SummaryValues())
	bcfEstimates, averaged := bcfSummary.Get("estimates").Matrix(), bcfSummary.Values("num_averaged")
	fmt.Printf("n = %g (%g treated), overlap rule \"sd\" flags %g units\n", averaged[0], averaged[1], bcfSummary.Values("num_flagged")[0])
	fmt.Println(TableText(estimands, NamedColumn{"estimate", RColumn(bcfEstimates.Col(0), 3, false)}, NamedColumn{"sd", RColumn(bcfEstimates.Col(1), 5, false)},
		NamedColumn{"lower_95", RColumn(bcfEstimates.Col(2), 3, false)}, NamedColumn{"upper_95", RColumn(bcfEstimates.Col(3), 3, false)},
		NamedColumn{"n", Format(averaged)}))
	endBlock(4303)

	bcfData := ReadCSV(filepath.Join(data, "bcf.csv"))
	known := bartmachine.DefaultBCFOptions()
	known.Propensity = bcfData.Column("propensity").Numbers
	forest := Must(bartmachine.BartMachineBcf(ctx, bcfData.Without("propensity", "z", "y").Table(), bcfData.Column("z").Numbers, bcfData.Column("y").Numbers, ofForest(5, 1), known))
	fmt.Println(strings.Join(RColumn(Quantiles(Must(forest.SummaryValues()).Values("ate_draws"), 0.025, 0.5, 0.975), 2, false), " "))
	endBlock(4335)

	twoRows := bartmachine.NewTable().Numbers("x1", []float64{0.5, 0.5}).Numbers("x2", []float64{0.1, 0.9})
	fmt.Println(strings.Join(RColumn(Must(forest.BcfEffects(ctx, twoRows, []float64{0.5, 0.5}, 0.95)).Values("cate_mean"), 2, false), " "))
	endBlock(4350)

	lung := Lung(data)
	event := make([]int32, lung.NumRows())
	for i, s := range lung.Column("status").Numbers {
		if s == 2 {
			event[i] = 1
		}
	}
	grid20 := bartmachine.DefaultWrapperOptions()
	grid20.NumTimePoints = 20
	surv := Must(bartmachine.BartMachineSurvival(ctx, lung.Without("time", "status").Table(), lung.Column("time").Numbers, event,
		options(1, 0, onFourThreads), grid20))
	patients := bartmachine.NewTable().Numbers("age", []float64{62, 62}).Numbers("sex", []float64{1, 2}).Numbers("ph.ecog", []float64{1, 1})
	curves := Must(surv.PredictSurvival(ctx, patients, 365, 0.95))
	times := curves.Values("times")
	survival := curves.Get("survival_mean").Matrix() // a column per patient
	fmt.Println(strings.Join(Format(times[:6]), " "))
	for i := range 2 {
		fmt.Printf("[%d,] %s\n", i+1, strings.Join(RColumn(survival.Col(i)[:6], 3, false), " "))
	}
	endBlock(4376)

	fmt.Println(TableText([]string{"1", "2"}, NamedColumn{"estimate", Format(curves.Values("median_estimate"))},
		NamedColumn{"lower", Format(curves.Values("median_lower"))}, NamedColumn{"upper", Format(curves.Values("median_upper"))}))
	endBlock(4391)

	fmt.Println(TableText([]string{"1", "2"}, NamedColumn{"estimate", RColumn(curves.Values("rmst_mean"), 1, false)},
		NamedColumn{"sd", RColumn(curves.Values("rmst_sd"), 1, false)}, NamedColumn{"lower", RColumn(curves.Values("rmst_lower"), 1, false)},
		NamedColumn{"upper", RColumn(curves.Values("rmst_upper"), 1, false)}))
	endBlock(4399)

	withSex := func(sex float64) *bartmachine.Table {
		sexes := make([]float64, lung.NumRows())
		for i := range sexes {
			sexes[i] = sex
		}
		return bartmachine.NewTable().Numbers("age", lung.Column("age").Numbers).Numbers("sex", sexes).Numbers("ph.ecog", lung.Column("ph.ecog").Numbers)
	}
	hr := Must(surv.BartMachineHazardRatio(ctx, withSex(2), withSex(1), 1, 0.95))
	last := func(name string) float64 { v := hr.Values(name); return R7(v[len(v)-1]) }
	fmt.Println(len(times)+1, "average", last("mean"), last("median"), last("lower"), last("upper"))
	endBlock(4418)

	following := bartmachine.DefaultSurvivalPredictionsOptions()
	following.Seed = bartmachine.Seed(1)
	fmt.Println(Must(surv.CheckSurvivalPredictions(ctx, lung.Without("time", "status").Table(), following)))
	endBlock(4431)

	risksData := ReadCSV(filepath.Join(data, "competing_risks.csv"))
	cause := make([]int32, risksData.NumRows())
	for i, c := range risksData.Column("cause").Numbers {
		cause[i] = int32(c)
	}
	grid15 := bartmachine.DefaultWrapperOptions()
	grid15.NumTimePoints = 15
	risks := Must(bartmachine.BartMachineCompetingRisks(ctx, risksData.Without("time", "cause").Table(), risksData.Column("time").Numbers, cause, options(1, 4),
		grid15))
	riskPred := Must(risks.PredictSurvival(ctx, bartmachine.NewTable().Numbers("x1", []float64{0.9, 0.1}).Numbers("x2", []float64{0.1, 0.9}), math.NaN(), 0.95))
	riskTimes := riskPred.Values("times")
	incidence := riskPred.Get("incidence_mean").Matrix() // a column per new row, cause after cause
	for c := range 2 {
		fmt.Printf(", , event_%d\n\n", c+1)
		fmt.Println(strings.Join(RColumn([]float64{riskTimes[4], riskTimes[9], riskTimes[14]}, 7, false), " "))
		for i := range 2 {
			at := incidence.Col(c*2 + i)
			fmt.Printf("[%d,] %s\n", i+1, strings.Join(RColumn([]float64{at[4], at[9], at[14]}, 3, false), " "))
		}
		fmt.Println()
	}
	endBlock(4470)

	subjects := ReadCSV(filepath.Join(data, "recurrent.csv"))
	events := ReadCSV(filepath.Join(data, "recurrent_events.csv"))
	eventTimes := make([][]float64, subjects.NumRows())
	for i, s := range events.Column("subject").Numbers {
		eventTimes[int(s)-1] = append(eventTimes[int(s)-1], events.Column("time").Numbers[i])
	}
	xSubjects, endTime := subjects.Without("end_time").Table(), subjects.Column("end_time").Numbers
	recurrent := Must(bartmachine.BartMachineRecurrent(ctx, xSubjects, eventTimes, endTime, options(1, 4), nil))
	expected := Must(recurrent.PredictRecurrent(ctx, xSubjects, eventTimes, endTime, 0.95))
	firstThree := func(name string) []string { return RColumn(expected.Values(name)[:3], 3, false) }
	observed := []float64{float64(len(eventTimes[0])), float64(len(eventTimes[1])), float64(len(eventTimes[2]))}
	fmt.Println(TableText([]string{"1", "2", "3"}, NamedColumn{"x", RColumn(subjects.Column("x").Numbers[:3], 3, false)},
		NamedColumn{"end_time", Format(endTime[:3])}, NamedColumn{"observed", Format(observed)}, NamedColumn{"estimate", firstThree("expected_mean")},
		NamedColumn{"sd", firstThree("expected_sd")}, NamedColumn{"lower", firstThree("expected_lower")}, NamedColumn{"upper", firstThree("expected_upper")}))
	endBlock(4507)

	hurdleData := ReadCSV(filepath.Join(data, "hurdle.csv"))
	hurdle := Must(bartmachine.BartMachineHurdle(ctx, hurdleData.Without("y").Table(), hurdleData.Column("y").Numbers, options(1, 4), nil))
	p := Must(hurdle.PredictHurdle(ctx, bartmachine.NewTable().Numbers("x1", []float64{0.1, 0.9}).Numbers("x2", []float64{0.5, 0.5}), 0.95, nil, false))
	var hurdleColumns []NamedColumn
	for k, name := range []string{"mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"} {
		header := []string{"y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"}[k]
		hurdleColumns = append(hurdleColumns, NamedColumn{header, RColumn(p.Values(name), 3, false)})
	}
	fmt.Println(TableText([]string{"1", "2"}, hurdleColumns...))
	endBlock(4541)

	optionsData := ReadCSV(filepath.Join(data, "wrapper_options.csv"))
	constraints := func(o *bartmachine.Options) {
		o.UseMissingData = true
		o.InteractionConstraints = [][]string{{"x1", "x2", "propensity_score"}, {"treatment"}}
	}
	constrainedCausal := Must(bartmachine.BartMachineCausal(ctx, optionsData.Without("z", "y").Table(), optionsData.Column("z").Numbers, optionsData.Column("y").Numbers,
		options(1, 4, constraints), nil))
	summary = Must(constrainedCausal.SummaryValues())
	estimates = summary.Get("estimates").Matrix()
	n, treated = summary.Values("num_units")[0], summary.Values("num_treated")[0]
	fmt.Println(TableText([]string{"1 ATE", "2 ATT", "3 ATC"}, NamedColumn{"estimate", RColumn(estimates.Col(0), 7, true)},
		NamedColumn{"sd", RColumn(estimates.Col(1), 7, true)}, NamedColumn{"lower", RColumn(estimates.Col(2), 7, true)},
		NamedColumn{"upper", RColumn(estimates.Col(3), 7, true)}, NamedColumn{"n", Format([]float64{n, treated, n - treated})}))
	endBlock(4584)

	cate := Must(constrainedCausal.FitResults()).Values("cate_mean")
	fmt.Println(R7(slices.Min(cate)), R7(slices.Max(cate)))
	endBlock(4602)

	rows := train.Rows([]int{0, 1, 2, 3}).Without("y")
	var lines []string
	for i := -1; i < 4; i++ {
		var fields []string
		for _, c := range rows {
			if i < 0 {
				fields = append(fields, strconv.Quote(c.Name))
			} else {
				fields = append(fields, strconv.FormatFloat(c.Numbers[i], 'e', 14, 64))
			}
		}
		lines = append(lines, strings.Join(fields, ","))
	}
	xNew := filepath.Join(os.TempDir(), "x_new.csv")
	if err := os.WriteFile(xNew, []byte(strings.Join(lines, "\n")+"\n"), 0o644); err != nil {
		panic(err)
	}
	fmt.Println(RVector(Must(bartMachine.Predict(ctx, ReadCSV(xNew).Table()))))
	endBlock(5358)
	// END OF BLOCKS
}

var _, _, _, _, _ = io.EOF, http.StatusOK, sha256.Size, hex.EncodeToString, csv.ErrQuote
var _, _, _ = cmp.Compare[int], runtime.GOMAXPROCS, context.Background
