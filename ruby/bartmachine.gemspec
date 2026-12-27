require_relative "lib/bartmachine/version"

Gem::Specification.new do |s|
  s.name = "bartmachine"
  s.version = BartMachine::VERSION
  s.summary = "Bayesian additive regression trees (BART) for regression and classification"
  s.description = "Fits Bayesian additive regression trees, with credible and prediction intervals, missing values, variable selection, " \
                  "cross-validation and partial dependence, on the C++ engine of the R package bartMachine."
  s.authors = ["Adam Kapelner"]
  s.email = "kapelner@qc.cuny.edu"
  s.homepage = "https://github.com/kapelner/bartMachine"
  # the gem is MIT; its engine comes with parts of Eigen, Boost and xoshiro and the font of the plots (ext/bartmachine/engine/LICENSES)
  s.licenses = ["MIT", "MPL-2.0", "BSL-1.0", "CC0-1.0", "BSD-3-Clause", "Apache-2.0", "Bitstream-Vera"]
  s.metadata = {
    "source_code_uri" => "https://github.com/kapelner/bartMachine/tree/master/ruby",
    "changelog_uri" => "https://github.com/kapelner/bartMachine/blob/master/ruby/CHANGELOG.md",
    "bug_tracker_uri" => "https://github.com/kapelner/bartMachine/issues",
    "rubygems_mfa_required" => "true"
  }
  s.required_ruby_version = ">= 3.2"
  # engine/ is ignored by git but belongs to the gem
  s.files = Dir.chdir(__dir__) do
    Dir["lib/**/*.rb", "ext/bartmachine/*.{rb,cpp,hpp}", "ext/bartmachine/engine/**/*", "guide/*.md", "guide/images/*.png", "README.md", "CHANGELOG.md", "LICENSE", ".yardopts"].select { |f| File.file?(f) }
  end
  s.extensions = ["ext/bartmachine/extconf.rb"]
  s.require_paths = ["lib"]
  s.add_dependency "rice", ">= 4.3", "< 5"
  s.add_development_dependency "minitest", ">= 5"
  s.add_development_dependency "rake", ">= 13"
  s.add_development_dependency "rake-compiler", ">= 1.2"
  s.add_development_dependency "yard", ">= 0.9"
end
