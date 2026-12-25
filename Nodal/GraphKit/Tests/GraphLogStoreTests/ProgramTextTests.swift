import Foundation
import Testing
@testable import GraphLogStore

@Suite struct ProgramTextTests {
    @Test func text() {
        func text(_ commit: String?, _ version: String?, _ build: String?) -> String {
            programText("nodal", commit: commit, version: version, build: build)
        }
        #expect(text("48ab4576", "1.0", "57") == "nodal 48ab4576")
        #expect(text("48ab4576+", "1.0", "57") == "nodal 48ab4576+")
        #expect(text(nil, "1.0", "57") == "nodal 1.0 (57)")
        #expect(text(nil, nil, nil) == "nodal")
        // At most 64 bytes, not characters.
        #expect(text(nil, String(repeating: "1", count: 53), "57").utf8.count == 64)
        #expect(text(nil, String(repeating: "1", count: 54), "57") == "nodal")
        #expect(text(nil, String(repeating: "é", count: 40), nil) == "nodal")
    }

    @Test func textOfABundle() throws {
        let scratch = try Scratch()
        func program(_ name: String, commit: String?) throws -> String {
            let root = scratch.root.appending(path: "\(name).bundle")
            try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
            let info = ["CFBundleShortVersionString": "1.0", "CFBundleVersion": "57"]
            try PropertyListEncoder().encode(info).write(to: root.appending(path: "Info.plist"))
            try commit.map { try Data($0.utf8).write(to: root.appending(path: "Commit.txt")) }
            return try #require(Bundle(url: root)).program(named: "nodal")
        }
        #expect(try program("a", commit: "48ab4576+\n") == "nodal 48ab4576+")
        #expect(try program("b", commit: nil) == "nodal 1.0 (57)")
    }

    #if os(macOS)
    /// The script of the app's build phase, in a repository like this one.
    @Test func writeCommit() throws {
        let scratch = try Scratch()
        let root = scratch.root
        let output = root.appending(path: "Commit.txt")
        @discardableResult
        func run(_ words: [String]) throws -> (status: Int32, output: String) {
            let (process, pipe) = (Process(), Pipe())
            process.executableURL = URL(filePath: "/usr/bin/env")
            process.arguments = words
            process.currentDirectoryURL = root
            process.standardOutput = pipe
            process.standardError = FileHandle.nullDevice
            try process.run()
            let data = try pipe.fileHandleForReading.readToEnd() ?? Data()
            process.waitUntilExit()
            return (process.terminationStatus, String(decoding: data, as: UTF8.self))
        }
        func git(_ words: String...) throws -> String {
            let identity = [
                "user.name=t", "user.email=t@example.com", "commit.gpgsign=false",
            ].flatMap { ["-c", $0] }
            let (status, output) = try run(["git"] + identity + words)
            try #require(status == 0)
            return output
        }
        func commit() throws -> String {
            _ = try git("add", ".")
            _ = try git("commit", "--quiet", "--allow-empty", "-m", "x")
            return String(try git("rev-parse", "HEAD").prefix(8))
        }
        func write(_ path: String, _ text: String = "x") throws {
            let file = root.appending(path: path)
            try FileManager.default.createDirectory(
                at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
            try Data(text.utf8).write(to: file)
        }
        /// What it wrote, or nil if it failed and left no file.
        func written() throws -> String? {
            let status = try run(["bash", "Nodal/write-commit.sh", output.path]).status
            let text = try? String(contentsOf: output, encoding: .utf8)
            #expect((status == 0) == (text != nil))
            return text
        }

        var script = URL(filePath: #filePath)
        for _ in 0..<4 { script.deleteLastPathComponent() }
        try write(
            "Nodal/write-commit.sh",
            String(contentsOf: script.appending(path: "write-commit.sh"), encoding: .utf8))
        for path in [
            "Nodal/Nodal.xcodeproj/project.pbxproj", "Nodal/Nodal/a b.swift",
            "Nodal/GraphKit/Package.swift", "Nodal/GraphKit/Sources/M/a.swift",
            "Nodal/GraphKit/Tests/a.swift", "shared/a.json",
        ] { try write(path) }
        try write(".gitignore", "/Commit.txt\n")

        // An earlier build's file goes.
        try write("Commit.txt", "00000000")
        #expect(try written() == nil)
        _ = try git("init", "--quiet", "--initial-branch=other")
        #expect(try written() == nil)
        let first = try commit()
        #expect(try written() == "\(first)\n")
        // Another commit of the same files, which no branch names, as with jj.
        _ = try git("checkout", "--quiet", "--detach")
        let second = try commit()
        #expect(second != first)
        #expect(try written() == "\(second)\n")

        try write("Nodal/GraphKit/Tests/a.swift", "changed")
        try write("notes.md")
        #expect(try written() == "\(second)\n")
        for path in [
            "Nodal/Nodal/a b.swift", "Nodal/Nodal/new.swift", "Nodal/GraphKit/Package.swift",
            "Nodal/GraphKit/Sources/M/a.swift", "shared/a.json",
        ] {
            try write(path, "changed")
            #expect(try written() == "\(second)+\n", "\(path)")
            _ = try git("stash", "--include-untracked", "--quiet")
            #expect(try written() == "\(second)\n")
        }

        // A private commit above main that changes no source, and one that does.
        _ = try git("branch", "main")
        try write("notes.md", "private")
        _ = try commit()
        #expect(try written() == "\(second)\n")
        try write("shared/a.json", "private")
        let third = try commit()
        #expect(try written() == "\(second)+\n")
        _ = try git("branch", "--force", "main")
        #expect(try written() == "\(third)\n")

        _ = try git("rm", "--quiet", "--cached", "Nodal/Nodal.xcodeproj/project.pbxproj")
        _ = try git("commit", "--quiet", "-m", "x")
        #expect(try written() == nil)
    }
    #endif
}
