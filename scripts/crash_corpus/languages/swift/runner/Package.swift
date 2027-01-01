// swift-tools-version: 5.9
import PackageDescription

// The crash corpus in Swift; ../ci.sh builds it. It is not in the folder above, as SwiftPM tells packages apart by the names of their folders
let package = Package(
    name: "Runner",
    platforms: [.macOS(.v12)],
    dependencies: [.package(name: "BartMachine", path: "../../../../../swift")],
    targets: [.executableTarget(name: "Runner", dependencies: [.product(name: "BartMachine", package: "BartMachine")])]
)
