import Foundation

extension Bundle {
    /// What the changes of the program in this bundle say of it: this name, and the commit
    /// that it was built from (docs/storage-sync-next/operations.md, "The operation map").
    /// Nodal/write-commit.sh writes the commit. Without one, it is the version and build number.
    public func program(named name: String) -> String {
        let commit = url(forResource: "Commit", withExtension: "txt")
            .flatMap { try? String(contentsOf: $0, encoding: .utf8) }
        return programText(
            name, commit: commit?.trimmingCharacters(in: .whitespacesAndNewlines),
            version: infoDictionary?["CFBundleShortVersionString"] as? String,
            build: infoDictionary?["CFBundleVersion"] as? String)
    }
}

/// Only the name if the text would be longer than a program may write.
func programText(_ name: String, commit: String?, version: String?, build: String?) -> String {
    let parts = commit.map { [$0] } ?? [version, build.map { "(\($0))" }].compactMap(\.self)
    let text = ([name] + parts).joined(separator: " ")
    return text.utf8.count <= 64 ? text : name
}
