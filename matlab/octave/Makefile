# pkg install runs make here. The MEX file goes straight into inst/+bartmachine/+internal, where bartmachine.internal.bartmex is looked up.
MKOCTFILE ?= mkoctfile
VERSION := $(shell cat engine/VERSION)
SOURCES := bartmex.cpp $(wildcard engine/cpp/*.cpp) $(wildcard engine/src/*.cpp)
TARGET := ../inst/+bartmachine/+internal/bartmex.mex

all: $(TARGET)

$(TARGET): $(SOURCES)
	CXXFLAGS="$$($(MKOCTFILE) -p CXXFLAGS) -O3 -std=gnu++17 -fopenmp -DNDEBUG -DEIGEN_NO_DEBUG -Wno-ignored-attributes" \
	LDFLAGS="$$($(MKOCTFILE) -p LDFLAGS) -fopenmp" \
	$(MKOCTFILE) --mex -DBART_OCTAVE -DBART_VERSION_NUMBER=$(VERSION) -Iengine/cpp -Iengine/src -Iengine/include -o $(TARGET) $(SOURCES)

.PHONY: all
