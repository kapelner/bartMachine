# Makes guide/guide.md from guide/guide.src.md: runs every Ruby block in order, in one program, and puts what it printed below it.
#   ruby -Ilib guide/build.rb
require "stringio"
require "fileutils"

here = __dir__
IMAGES = File.join(here, "images")
FileUtils.mkdir_p(IMAGES)
source = File.read(File.join(here, "guide.src.md"))
scope = TOPLEVEL_BINDING
out = source.gsub(/^```ruby\n(.*?)^```\n/m) do
  code = Regexp.last_match(1)
  printed = StringIO.new
  $stdout = printed
  begin
    eval(code, scope, "guide.src.md") # rubocop:disable Security/Eval
  ensure
    $stdout = STDOUT
  end
  text = printed.string.gsub(IMAGES, "images")
  text.empty? ? "```ruby\n#{code}```\n" : "```ruby\n#{code}```\n\n```\n#{text.chomp}\n```\n"
end
page = out.sub("It is made from `guide/guide.src.md` by", "It is made from `guide/guide.src.md` (edit that file, not this one) by")
# R's summary says how long the fit took: a page that differs only there is kept as it was
time = ->(text) { text.gsub(/built in [0-9.]+ (secs|mins)/, "built in TIME") }
target = File.join(here, "guide.md")
File.write(target, page) unless File.exist?(target) && time.call(File.read(target)) == time.call(page)
puts "wrote guide/guide.md and #{Dir[File.join(IMAGES, "*.png")].size} images"
