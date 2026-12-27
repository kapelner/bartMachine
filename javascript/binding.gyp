{
  "variables": { "libomp": "<!(node scripts/openmp.cjs)" },
  "targets": [{
    "target_name": "bartmachine",
    "sources": ["src/addon.cpp", "<!@(node -p \"['cpp', 'src'].flatMap(d => require('fs').readdirSync('engine/' + d).filter(f => f.endsWith('.cpp')).sort().map(f => 'engine/' + d + '/' + f)).join(' ')\")"],
    "include_dirs": ["<!@(node -p \"require('node-addon-api').include\")", "engine/cpp", "engine/src", "engine/include"],
    "defines": ["NAPI_VERSION=8", "NAPI_CPP_EXCEPTIONS", "NDEBUG", "EIGEN_NO_DEBUG", "BART_VERSION=\"<!(node -p \"require('fs').readFileSync('engine/VERSION', 'utf8').trim()\")\""],
    "cflags!": ["-fno-exceptions"],
    "cflags_cc!": ["-fno-exceptions", "-fno-rtti"],
    "cflags_cc": ["-O3", "-fvisibility=hidden", "-Wno-ignored-attributes"],
    "conditions": [
      ["OS=='linux'", { "cflags_cc": ["-fopenmp"], "ldflags": ["-fopenmp"] }],
      ["OS=='mac'", {
        "xcode_settings": {
          "GCC_ENABLE_CPP_EXCEPTIONS": "YES", "GCC_ENABLE_CPP_RTTI": "YES", "CLANG_CXX_LANGUAGE_STANDARD": "c++17", "MACOSX_DEPLOYMENT_TARGET": "11.0",
          "GCC_OPTIMIZATION_LEVEL": "3", "GCC_SYMBOLS_PRIVATE_EXTERN": "YES", "WARNING_CFLAGS": ["-Wno-ignored-attributes"]
        },
        "conditions": [["libomp!='none'", {
          "include_dirs": ["<(libomp)/include"],
          "xcode_settings": { "OTHER_CPLUSPLUSFLAGS": ["-Xpreprocessor", "-fopenmp"] },
          "libraries": ["<(libomp)/lib/libomp.a"]
        }]]
      }],
      ["OS=='win'", { "msvs_settings": { "VCCLCompilerTool": { "ExceptionHandling": 1, "RuntimeTypeInfo": "true", "AdditionalOptions": ["/std:c++17", "/openmp", "/bigobj"] } } }]
    ]
  }]
}
