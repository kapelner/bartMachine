# Builds priv/bartmachine_nif.so from the NIF and the engine's sources in engine/ (a copy made by `python3 ../bindings/vendor.py c_src/engine`).
# rebar3 runs it before it compiles (rebar.config); `make -C c_src` by hand does the same. Objects go to c_src/obj.
ERTS_INCLUDE ?= $(shell erl -noshell -eval 'io:format("~ts/erts-~ts/include", [code:root_dir(), erlang:system_info(version)])' -s init stop)
CXX ?= c++
UNAME := $(shell uname -s)

# without -O3 the sampler is tens of times slower; results do not depend on the flags
CXXFLAGS += -std=c++17 -O3 -DNDEBUG -fPIC -fvisibility=hidden -Wno-ignored-attributes
CPPFLAGS += -I$(ERTS_INCLUDE) -Iengine/c -Iengine/cpp -Iengine/src -isystem engine/include -I.
ifeq ($(UNAME),Darwin)
  # Apple's compiler has no OpenMP: the engine then uses one thread, with the same results
  LDFLAGS += -dynamiclib -undefined dynamic_lookup
else
  CXXFLAGS += -fopenmp -pthread
  LDFLAGS += -shared -fopenmp -pthread
endif

SOURCES := bartmachine_nif.cpp bart_c.cpp $(wildcard engine/src/*.cpp) $(wildcard engine/cpp/*.cpp)
OBJECTS := $(patsubst %.cpp,obj/%.o,$(SOURCES))
TARGET := ../priv/bartmachine_nif.so

all: engine/VERSION $(TARGET)

engine/VERSION:
	@echo "the engine is missing: run  python3 ../bindings/vendor.py c_src/engine  in a checkout of the repository"; exit 1

engine_version.h: engine/VERSION
	printf '#define BART_VERSION "%s"\n' "$$(cat engine/VERSION)" > $@

obj/bart_c.o: engine_version.h engine/c/bart_c.cpp
obj/bartmachine_nif.o: engine/c/bart.h

obj/%.o: %.cpp engine/VERSION
	@mkdir -p $(dir $@)
	$(CXX) $(CPPFLAGS) $(CXXFLAGS) -c $< -o $@

$(TARGET): $(OBJECTS)
	@mkdir -p ../priv
	$(CXX) $(OBJECTS) $(LDFLAGS) -o $@

clean:
	rm -rf obj engine_version.h $(TARGET)

.PHONY: all clean
