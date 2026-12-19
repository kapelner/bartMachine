# Makes guide/vignette.md from guide/vignette.src.md, as build.rb makes the guide: runs every Ruby block in order, in one program, and puts what it
# printed below it. It first copies the sections of R's vignette that do not depend on the language from the repository
# (bindings/vignette/theory.md) to guide/vignette_theory.md.
#   ruby -Ilib guide/build_vignette.rb
# With BARTMACHINE_VIGNETTE_NUMBERS=<file>, the last block writes the numbers that guide/check_vignette.py compares with R's.
require "stringio"
require "fileutils"

here = __dir__
FileUtils.mkdir_p(File.join(here, "images"))
theory = File.read(File.join(here, "..", "..", "bindings", "vignette", "theory.md"))
File.write(File.join(here, "vignette_theory.md"),
           theory.sub(/\A<!--.*?-->\n*/m, "<!-- Copied from bindings/vignette/theory.md by guide/build_vignette.rb: do not edit. -->\n\n" \
                                          "# The theory of the vignette\n\nThe sections of R's vignette that do not depend on the language, for " \
                                          "[the vignette in Ruby](vignette.md). Equation numbers are those of R's vignette.\n\n"))
source_file = File.join(here, "vignette.src.md")
source = File.read(source_file)
scope = TOPLEVEL_BINDING
out = source.gsub(/^```ruby\n(.*?)^```\n/m) do
  code = Regexp.last_match(1)
  printed = StringIO.new
  $stdout = printed
  begin
    eval(code, scope, source_file) # rubocop:disable Security/Eval
  ensure
    $stdout = STDOUT
  end
  text = printed.string
  text.empty? ? "```ruby\n#{code}```\n" : "```ruby\n#{code}```\n\n```\n#{text.chomp}\n```\n"
end
page = out.sub("It is made from `guide/vignette.src.md` by", "It is made from `guide/vignette.src.md` (edit that file, not this one) by")
# R's summary says how long the fit took: a page that differs only there is kept as it was
time = ->(text) { text.gsub(/built in [0-9.]+ (secs|mins)/, "built in TIME") }
target = File.join(here, "vignette.md")
File.write(target, page) unless File.exist?(target) && time.call(File.read(target)) == time.call(page)
puts "wrote guide/vignette.md and guide/vignette_theory.md"

# The YARD pages (doc/) hold the vignette too: build them again, so that their copy is never older than guide/vignette.md. Not on CI, where the
# docs workflow builds them.
unless ENV["CI"]
  begin
    require "yard"
    Dir.chdir(File.expand_path("..", here)) { YARD::CLI::Yardoc.run("--quiet") }
    puts "rebuilt the YARD pages, doc/"
  rescue LoadError
    puts "YARD is not installed: the YARD pages (doc/) were not rebuilt"
  end
end
