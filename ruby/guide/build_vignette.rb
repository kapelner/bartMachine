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
File.write(File.join(here, "vignette.md"),
           out.sub("It is made from `guide/vignette.src.md` by", "It is made from `guide/vignette.src.md` (edit that file, not this one) by"))
puts "wrote guide/vignette.md and guide/vignette_theory.md"
