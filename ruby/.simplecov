# SimpleCov's settings, read when the tests run with COVERAGE=1 (see the Rakefile): lib/ only, as Cobertura XML for Codecov
require "simplecov-cobertura"

SimpleCov.start do
  add_filter "/test/"
  add_filter "/ext/"
  add_filter "/tmp/"
  track_files "lib/**/*.rb"
  formatter SimpleCov::Formatter::MultiFormatter.new([SimpleCov::Formatter::SimpleFormatter, SimpleCov::Formatter::CoberturaFormatter])
end
