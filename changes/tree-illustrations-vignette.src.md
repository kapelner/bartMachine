<!-- For bindings/vignette/vignette.src.md: the counterpart of R's section "Drawing the Trees" (bartMachine.Rnw, \label{subsec:drawing_trees}). It goes after "Partial dependence", at
the end of "Understanding a model", before "Missing data and variable selection": X and y (x, y) are still the 160 complete automobiles. The first call goes on from there with each
language's names (threads, run, options, ...).

Names that vignette_names.json needs, each as code (`...`): print_tree_illustrations: `print_tree_illustrations` for rust erlang ruby python stata, `printTreeIllustrations` for java csharp php
javascript swift, `PrintTreeIllustrations` for go matlab; extract_raw_node_data: `extract_raw_node_data` for rust erlang ruby python stata, `extractRawNodeData` for java php javascript swift
matlab, `ExtractRawNodeData` for go csharp.

The option writes into the working directory; each block then moves the first picture into the folder of the vignette's figures, whose path is that of the runners, and deletes the others. If a
runner has another working directory, only that path changes. The files are fixed by the seed, so there is no number to compare with R but the names; the picture has R's labels. Every block below was run on the 160 complete automobiles with its
language's package (Stata in StataNow 19.5): the first picture has the same bytes in all 13. The regions, spans and {{names}} have not been through vignette_source.py.
Julia's vignette is not made from this source: the block at the end is for julia/docs/src/vignette.md. -->

<!-- only swift -->
### Drawing the trees
<!-- end only -->
<!-- only go rust java csharp php erlang ruby javascript python matlab stata -->
## Drawing the trees
<!-- end only -->

The sections above summarize a model over all its trees. The trees themselves can be drawn: with {{print_tree_illustrations}}, a fit draws, after the model is built, the trees of every
posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`, `BART_sample_00002.png`, and so on, in the place of files of these names. A default model would
write 1,000 pictures of 50 trees, and a picture grows wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with
three trees and four posterior samples:

<!-- only stata -->
```stata
bart_machine log_price `predictors', num_trees(3) num_samples(4) num_chains(1) seed(10) nolog print_tree_illustrations
local pictures : dir "." files "BART_sample_*.png"
display `"`pictures'"'
copy BART_sample_00001.png tree_illustrations.png, replace
foreach picture of local pictures {
    erase "`picture'"
}
```
<!-- end only -->
<!-- only matlab -->
```matlab
bartmachine.bartMachine(X, y, 'NumTrees', 3, 'NumSamples', 4, 'NumChains', 1, 'Seed', 10, 'PrintTreeIllustrations', true);
pictures = dir('BART_sample_*.png');
disp({pictures.name}');
[picture, colors] = imread('BART_sample_00001.png');
figure(); image(picture); colormap(colors); axis image off
delete('BART_sample_*.png');
```
<!-- end only -->
<!-- only python -->
```python
from IPython.display import Image

bm.bart_machine(X, y, num_trees=3, num_samples=4, num_chains=1, seed=10, print_tree_illustrations=True)
pictures = sorted(Path(".").glob("BART_sample_*.png"))
print([p.name for p in pictures])
picture = Image(pictures[0].read_bytes())
for p in pictures:
    p.unlink()
picture
```
<!-- end only -->
<!-- only swift -->
```swift
var drawnOptions = BartOptions()
(drawnOptions.numTrees, drawnOptions.numSamples, drawnOptions.numChains, drawnOptions.seed) = (3, 4, 1, 10)
var drawing = run
drawing.printTreeIllustrations = true
_ = try Bart.bartMachine(x, .numeric(y), options: drawnOptions, run: drawing)
let pictures = try FileManager.default.contentsOfDirectory(atPath: ".").filter { $0.hasPrefix("BART_sample_") }.sorted()
print(pictures.joined(separator: " "))
let picture = figures.appendingPathComponent("tree_illustrations.png")
try? FileManager.default.removeItem(at: picture)
try FileManager.default.moveItem(atPath: pictures[0], toPath: picture.path)
for name in pictures.dropFirst() { try FileManager.default.removeItem(atPath: name) }
```
<!-- end only -->
<!-- only javascript -->
```js
await bm.bartMachine(X, y, { numTrees: 3, numSamples: 4, numChains: 1, seed: 10, printTreeIllustrations: true });
const pictures = readdirSync(".").filter((name) => name.startsWith("BART_sample_")).sort();
console.log(pictures.join(" "));
renameSync(pictures[0], "images/tree_illustrations.png");
for (const name of pictures.slice(1)) unlinkSync(name);
```
<!-- end only -->
<!-- only ruby -->
```ruby
BartMachine.bart_machine(x, y, num_trees: 3, num_samples: 4, num_chains: 1, seed: 10, print_tree_illustrations: true)
pictures = Dir["BART_sample_*.png"].sort
puts pictures.join(" ")
File.rename(pictures.first, File.join(IMAGES, "vignette_tree_illustrations.png"))
File.delete(*pictures.drop(1))
```
<!-- end only -->
<!-- only erlang -->
```erlang
{ok, _} = bartmachine:bart_machine(X, Y, Options(10, 1, #{num_trees => 3, num_samples => 4, print_tree_illustrations => true})),
Pictures = filelib:wildcard("BART_sample_*.png"),
io:format("~s~n", [lists:join(" ", Pictures)]),
ok = file:rename(hd(Pictures), "guides/vignette/tree_illustrations.png"),
[ok = file:delete(Name) || Name <- tl(Pictures)].
```
<!-- end only -->
<!-- only php -->
```php
Bart::bartMachine($x, $y, new Options(numTrees: 3, numSamples: 4, numChains: 1, seed: 10), $threads, printTreeIllustrations: true);
$pictures = glob('BART_sample_*.png');
echo implode(' ', $pictures), "\n";
rename($pictures[0], "$figures/tree_illustrations.png");
array_map(unlink(...), array_slice($pictures, 1));
```
<!-- end only -->
<!-- only csharp -->
```csharp
Bart.BartMachine(x, y, new BartOptions { NumTrees = 3, NumSamples = 4, NumChains = 1, Seed = 10 }, threads, printTreeIllustrations: true).Dispose();
string[] pictures = Directory.GetFiles(".", "BART_sample_*.png").Select(file => Path.GetFileName(file)).Order(StringComparer.Ordinal).ToArray();
Console.WriteLine(string.Join(" ", pictures));
File.Move(pictures[0], Path.Combine(figures, "tree_illustrations.png"), true);
Array.ForEach(pictures[1..], File.Delete);
```
<!-- end only -->
<!-- only java -->
```java
Bart.bartMachine(x, Response.numeric(y), BartOptions.builder().numTrees(3).numSamples(4).numChains(1).seed(10).build(), run.withPrintTreeIllustrations(true)).close();
List<Path> pictures;
try (var files = Files.newDirectoryStream(Path.of(""), "BART_sample_*.png")) {
    pictures = StreamSupport.stream(files.spliterator(), false).sorted().toList();
}
System.out.println(pictures);
Files.move(pictures.get(0), figures.resolve("tree_illustrations.png"), StandardCopyOption.REPLACE_EXISTING);
for (Path picture : pictures.subList(1, pictures.size())) {
    Files.delete(picture);
}
```
<!-- end only -->
<!-- only rust -->
```rust
let drawing = options.clone().num_trees(3).num_samples(4).num_chains(1).seed(10).print_tree_illustrations(true);
drawing.bart_machine(&x, &y)?;
let pictures: Vec<String> = (1..=4).map(|g| format!("BART_sample_{g:05}.png")).collect();
println!("{} {:?}", pictures.join(" "), pictures.iter().all(|name| Path::new(name).exists()));
std::fs::rename(&pictures[0], "tree_illustrations.png")?;
for name in &pictures[1..] {
    std::fs::remove_file(name)?;
}
```
<!-- end only -->
<!-- only go -->
```go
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
```
<!-- end only -->
<!-- only java csharp php swift -->
<!-- output -->
<!-- end only -->

<!-- only javascript -->
![The trees of the first posterior sample](images/tree_illustrations.png)
<!-- end only -->
<!-- only ruby -->
![The trees of the first posterior sample](images/vignette_tree_illustrations.png)
<!-- end only -->
<!-- only go rust erlang -->
![The trees of the first posterior sample](vignette/tree_illustrations.png)
<!-- end only -->
<!-- only java csharp php -->
![The trees of the first posterior sample](vignette-figures/tree_illustrations.png)
<!-- end only -->
<!-- only swift -->
![The trees of the first posterior sample](tree_illustrations.png)
<!-- end only -->

A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches a leaf (blue). A nominal predictor is split
through the indicators of its levels, so `wheel_drive_fwd <= 0` sends the cars without front-wheel drive to the left. For regression, the value of a leaf is on the scale of the response (here
the logarithm of the price), as if its tree were the whole model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice
($m - 1$ times) the middle of the range of $y$, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a model that handles missing
values, the picture does not show the side to which a split sends them; {{extract_raw_node_data}} returns it, with everything else about the nodes.

The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts, censoring, heteroskedastic noise), whose picture has the
trees of $f$ only, and for the model that the cross-validated fit finally builds. Models of more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles)
refuse it. {{javascript: So does the package in a browser, which has no files to write to.}}

<!-- For julia/docs/src/vignette.md, after "Partial dependence":

```julia
bart_machine(X, y; num_trees = 3, num_samples = 4, num_chains = 1, seed = 10, print_tree_illustrations = true)
pictures = filter(startswith("BART_sample_"), readdir())
println(join(pictures, " "))
mv(pictures[1], "tree_illustrations.png"; force = true)
foreach(rm, pictures[2:end])
```
-->
