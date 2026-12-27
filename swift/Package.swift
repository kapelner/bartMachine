// swift-tools-version: 5.9
import Foundation
import PackageDescription

// The engine is C++. If its sources are in Sources/CBartEngine (releases have them there; `python3 ../bindings/vendor.py Sources/CBartEngine`
// puts them there in the repository of bartMachine), they are compiled with the package, and nothing else is needed. That build has no OpenMP,
// which the package manager cannot ask for, so it uses one thread. Without the sources the package links the library libbart of the machine,
// built with CMake, which uses as many threads as it is given: `swift build -Xlinker -L<its directory>`.
let root = URL(fileURLWithPath: #filePath).deletingLastPathComponent()
let engine = root.appendingPathComponent("Sources/CBartEngine")
let hasSources = FileManager.default.fileExists(atPath: engine.appendingPathComponent("c/bart.h").path)
let version = (try? String(contentsOf: engine.appendingPathComponent("VERSION"), encoding: .utf8))?
    .trimmingCharacters(in: .whitespacesAndNewlines) ?? "0"

let cBart: Target = hasSources
    ? .target(
        name: "CBart",
        path: "Sources/CBartEngine",
        exclude: ["include", "CMakeLists.txt", "VERSION", "LICENSES"],
        sources: ["src", "cpp", "c"],
        publicHeadersPath: "c",
        cxxSettings: [
            .headerSearchPath("include"), .headerSearchPath("src"), .headerSearchPath("cpp"),
            .define("BART_BUILD"), .define("BART_VERSION", to: "\"\(version)\""),
        ])
    : .systemLibrary(name: "CBart", path: "Sources/CBartSystem")

let package = Package(
    name: "BartMachine",
    platforms: [.macOS(.v12), .iOS(.v15)],
    products: [.library(name: "BartMachine", targets: ["BartMachine"])],
    targets: [
        cBart,
        .target(name: "BartMachine", dependencies: ["CBart"]),
        .testTarget(name: "BartMachineTests", dependencies: ["BartMachine"]),
    ],
    cxxLanguageStandard: .cxx17
)
