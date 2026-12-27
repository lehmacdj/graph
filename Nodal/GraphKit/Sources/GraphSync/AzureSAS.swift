import Foundation

/// A shared access signature (SAS) of Azure Blob Storage: a query that gives access to a
/// container. It must name a stored access policy of the container (`si`), since only such a
/// SAS can be revoked for one device.
///
/// https://learn.microsoft.com/en-us/rest/api/storageservices/create-service-sas
public struct AzureSAS: Sendable, Equatable {
    /// The name of its stored access policy, by which users know it.
    public let policy: String
    /// The parameters as they go into a URL. Whoever has them has access.
    public let query: String

    /// - Parameter text: the SAS, also with a "?" before it, or the URL of the container
    ///   with it.
    public init(_ text: String, endpoint: URL, container: String) throws(AzureSASError) {
        let text = text.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !Self.hasAccountKey(text) else { throw .accountKey }
        let parts = text.split(separator: "?", maxSplits: 1, omittingEmptySubsequences: false)
        var parameters: [(String, String)] = []
        for parameter in parts.last!.split(separator: "&") {
            let pair = parameter.split(
                separator: "=", maxSplits: 1, omittingEmptySubsequences: false)
            guard pair.count == 2, let name = pair[0].removingPercentEncoding,
                let value = pair[1].removingPercentEncoding,
                !parameters.contains(where: { $0.0 == name })
            else { throw .unreadable }
            // The URL of a listing. Whatever else it asks for would be in each request.
            if ["restype", "comp"].contains(name) { continue }
            guard Self.parameters.contains(name) else { throw .otherParameters }
            parameters.append((name, value))
        }
        func value(_ name: String) -> String? {
            parameters.first { $0.0 == name && !$0.1.isEmpty }?.1
        }
        guard value("sig") != nil, let version = value("sv") else { throw .unreadable }
        if parts.count > 1, !parts[0].isEmpty {
            guard let url = URL(string: String(parts[0])), let host = url.host() else {
                throw .unreadable
            }
            guard host.lowercased() == endpoint.host()?.lowercased(), url.port == endpoint.port,
                url.path(percentEncoded: false).split(separator: "/").map(String.init) == [container]
            else { throw .otherContainer(container) }
        }
        guard let policy = value("si") else { throw .noPolicy }
        guard value("sr") == "c" else { throw .notForAContainer }
        // Since then, `api-version` says how a request with a SAS is carried out:
        // https://learn.microsoft.com/en-us/rest/api/storageservices/versioning-for-the-azure-storage-services
        guard version >= "2014-02-14" else { throw .tooOld }
        self.policy = policy
        query = SigV4Signer.canonicalQuery(parameters)
    }

    /// Whether the text is the key of a storage account, 64 bytes in Base64, or a connection
    /// string with one.
    private static func hasAccountKey(_ text: String) -> Bool {
        Data(base64Encoded: text)?.count == 64
            || text.split(separator: ";").contains { $0.lowercased().hasPrefix("accountkey=") }
    }

    /// Those that a SAS for a container has. It can also set headers of answers (`rsce` and
    /// others), which would spoil what is read.
    private static let parameters: Set = [
        "sv", "sr", "si", "sig", "st", "se", "sp", "sip", "spr", "ses",
    ]
}

extension AzureSAS: CustomStringConvertible, CustomReflectable {
    public var description: String { "SAS of the policy \(policy)" }
    public var customMirror: Mirror { Mirror(self, children: ["policy": policy]) }
}

/// Why a text can't be the SAS of a bucket. None of these shows the text.
public enum AzureSASError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case unreadable
    /// The text is the key of the storage account, or a connection string with it.
    case accountKey
    case otherContainer(String)
    case noPolicy
    case notForAContainer
    case otherParameters
    case tooOld
    /// The user named another policy than the SAS has.
    case otherPolicy(given: String, found: String)

    public var description: String {
        switch self {
        case .unreadable:
            "That is no shared access signature (SAS) of Azure. One looks like "
                + "si=<policy>&sv=<version>&sr=c&sig=<signature>, or is a URL that ends so "
                + "(not-a-sas)"
        case .accountKey:
            "That looks like an access key of the storage account, which gives access to all of it "
                + "and can't be revoked for one device. What is wanted is a shared access signature "
                + "(SAS) for the container, made from a stored access policy: it looks like "
                + "si=<policy>&sv=<version>&sr=c&sig=<signature>, or is a URL that ends so "
                + "(account-key-not-sas)"
        case .otherContainer(let container):
            "The URL of that SAS is not the one of the container \(container) in the storage "
                + "account of the endpoint (sas-for-another-container)"
        case .noPolicy:
            "That SAS names no stored access policy (si), so it could be revoked only by changing "
                + "the key of the whole storage account. Make a policy for this device on the "
                + "container, and a SAS from it (sas-without-policy)"
        case .notForAContainer:
            "That SAS is not for a whole container (sr=c), so syncing can't work with it "
                + "(sas-not-for-container)"
        case .otherParameters:
            "That has parameters that aren't part of a SAS. Copy only the SAS token, or make a SAS "
                + "without options for the answers' headers (sas-with-other-parameters)"
        case .tooOld:
            "That SAS is of a version from before 2014-02-14. Make a new one (sas-too-old)"
        case .otherPolicy(let given, let found):
            "That SAS belongs to the stored access policy \(found), not to \(given). The access key "
                + "id can be left out on Azure (sas-of-another-policy)"
        }
    }

    public var errorDescription: String? { description }
}
