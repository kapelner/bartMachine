require "bartmachine"
ref = ARGV.fetch(0)
read = ->(f) { h, *r = File.readlines("#{ref}/#{f}", chomp: true).map { |l| l.split(",", -1) }; h.zip(r.transpose).to_h }
d = read.call("data.csv")
x = { "x1" => d["x1"].map { |v| v.empty? ? nil : Float(v) }, "x2" => d["x2"].map { |v| Float(v) }, "group" => d["group"] }
want = read.call("predictions.csv")["mean"].map { |v| Float(v) }
got = BartMachine.bart_machine_load("#{ref}/model.bart").predict(x)
puts "ruby #{$LOADED_FEATURES.grep(/bartmachine\.so/).first} equal: #{got == want} #{got.size}"
exit(got == want ? 0 : 1)
