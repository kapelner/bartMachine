require "mkmf-rice"

here = __dir__
engine = File.join(here, "engine")
unless File.exist?(File.join(engine, "VERSION"))
  abort "The engine is missing. In a checkout of the repository, run: python3 bindings/vendor.py ruby/ext/bartmachine/engine"
end

# The objects of the engine are built beside the one of the extension: the names of its files differ
$srcs = Dir[File.join(here, "*.cpp"), File.join(engine, "src", "bart_*.cpp"), File.join(engine, "cpp", "*.cpp")].sort
$VPATH.push("$(srcdir)/engine/src", "$(srcdir)/engine/cpp")
$INCFLAGS << " -I$(srcdir)/engine/cpp -I$(srcdir)/engine/src -I$(srcdir)/engine/include"
$defs << "-DBART_VERSION=\\\"#{File.read(File.join(engine, "VERSION")).strip}\\\""
$CXXFLAGS << " -O3 -fvisibility=hidden" unless IS_MSWIN
# as R's build (bartMachine/configure): no assertions, and without GCC's warnings about Eigen's SIMD types (-Wignored-attributes on
# __m128 and the like), which say nothing about our code
$CXXFLAGS << " -DNDEBUG -DEIGEN_NO_DEBUG -Wno-ignored-attributes" unless IS_MSWIN

# Chains run in parallel with OpenMP. Without it everything works on one thread, with the same results.
program = "#include <omp.h>\nint main() { return omp_get_max_threads() > 0 ? 0 : 1; }\n"
options = IS_MSWIN ? [["/openmp", ""]] : [["-fopenmp", "-fopenmp"], ["-Xpreprocessor -fopenmp", "-lomp"]]
dir_config("libomp") # --with-libomp-dir=$(brew --prefix libomp) on macOS
found = checking_for("OpenMP") do
  options.find { |compile, link| try_link(program, "#{compile} #{link}") }
end
if found
  $CXXFLAGS << " #{found[0]}"
  $LDFLAGS << " #{found[1]}" unless found[1].empty?
else
  warn "OpenMP was not found: bartmachine will use one thread"
end

create_makefile("bartmachine/bartmachine")
