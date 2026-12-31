import Foundation

/// What an error of the system is to the user, with its code: for where the file is
/// named already. `ge` says the same (Error/SystemFailure.hs). The codes are those of
/// `sys/errno.h`.
/// - Parameters:
///   - codes: others of the same error, for the parentheses.
///   - isOfFile: whether a file is known that it is about. A connection fails with some of
///     the same codes.
public func systemReason(_ code: Int32, codes: String = "", isOfFile: Bool = true) -> String {
    let meaning = switch code {
    case ENOSPC: "the disk is full; free some space and try again"
    case EDQUOT:
        "the space that this user may take on the disk is used up; free some and try again"
    case EROFS: "its disk can only be read; use another place"
    case EACCES: "there is no permission for it"
    case EPERM: "the system doesn't permit it"
    case ENOENT: "it isn't there"
    case ENOTDIR: "a part of its path is no directory"
    case EISDIR: "it is a directory"
    case EEXIST: "there is something of that name already"
    case ENAMETOOLONG: "its name is too long"
    case EIO: "its disk could not read or write it, and may be failing or gone"
    case ENXIO, ENODEV: "its disk is gone; connect it and try again"
    case EMFILE, ENFILE: "too many files are open; close some programs and try again"
    case ENOEXEC: "it is no program that this computer can run"
    case EDEADLK where isOfFile:
        "its content is only in iCloud, and the system lets this program download nothing;"
            + " download it in Finder and try again"
    case ETIMEDOUT where isOfFile:
        "its content is in iCloud or on a network drive, and didn't come in time;"
            + " check the connection and try again"
    default: "the system could not do it: \(String(cString: strerror(code)))"
    }
    return "\(meaning) (\(code == ENOSPC ? "disk-full, " : "")errno \(code)\(codes))"
}

/// What any error is to the user, with its code. To be used instead of `"\(error)"`,
/// which shows errors of Foundation as they are inside.
public func describe(_ error: any Error) -> String {
    // GraphKit's own errors describe themselves, codes included.
    if let described = error as? any LocalizedError & CustomStringConvertible {
        return described.description
    }
    let ns = error as NSError
    if let decoding = error as? DecodingError {
        return "\(meaning(of: decoding)) (\(ns.domain) \(ns.code))"
    }
    if ns.domain == NSPOSIXErrorDomain { return described(ns, code: ns.code) }
    let underlying = ns.userInfo[NSUnderlyingErrorKey] as? NSError
    // Of a file. What a connection failed with has words, and GraphSyncState reads its code.
    if let underlying, underlying.domain == NSPOSIXErrorDomain, ns.domain == NSCocoaErrorDomain {
        return described(ns, code: underlying.code, codes: ", \(ns.domain) \(ns.code)")
    }
    // The system's own errors have words. Of the others, only those that were given some do.
    if type(of: error) is NSError.Type || ns.domain.hasPrefix("NS") {
        let more = underlying.map { ": \($0.localizedDescription) (\($0.domain) \($0.code))" }
        return "\(ns.localizedDescription)\(more ?? "") (\(ns.domain) \(ns.code))"
    }
    // (asked of the type, since any error can be bridged to one that describes itself)
    if type(of: error) is any CustomStringConvertible.Type { return "\(error)" }
    return "something failed unexpectedly (\(ns.domain) \(ns.code))"
}

/// The reason that the code gives, with the file that the error is about, if it names one.
private func described(_ error: NSError, code: Int, codes: String = "") -> String {
    let path = error.userInfo[NSFilePathErrorKey] as? String
        ?? (error.userInfo[NSURLErrorKey] as? URL)?.path
    let reason = systemReason(Int32(code), codes: codes, isOfFile: path != nil)
    return path.map { "can't use \($0): \(reason)" } ?? reason
}

/// Which value of a JSON file can't be used. The types that the program expected mean
/// nothing to a user.
private func meaning(of error: DecodingError) -> String {
    func place(_ path: [any CodingKey]) -> String {
        path.map { $0.intValue.map(String.init) ?? $0.stringValue }.joined(separator: ".")
    }
    switch error {
    case .typeMismatch(_, let context):
        let path = place(context.codingPath)
        return "invalid JSON: \(path.isEmpty ? "the whole" : path) is a value of another kind"
    case .valueNotFound(_, let context):
        return "invalid JSON: \(place(context.codingPath)) has no value"
    case .keyNotFound(let key, let context):
        return "invalid JSON: \(place(context.codingPath + [key])) is missing"
    case .dataCorrupted(let context):
        let path = place(context.codingPath)
        // Where the JSON ends to be JSON
        let detail = (context.underlyingError as NSError?)?
            .userInfo[NSDebugDescriptionErrorKey] as? String
        return "invalid JSON: \(path.isEmpty ? "" : "\(path): ")\(detail ?? context.debugDescription)"
    @unknown default:
        return "invalid JSON"
    }
}
