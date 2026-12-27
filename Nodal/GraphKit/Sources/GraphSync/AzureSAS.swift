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
    /// How the signature can appear in a text.
    private let signatures: [String]

    /// - Parameter text: the SAS, also with a "?" before it, or the URL of the container
    ///   with it.
    public init(_ text: String, endpoint: URL, container: String) throws(AzureSASError) {
        let text = text.trimmingCharacters(in: .whitespacesAndNewlines)
        let parts = text.split(separator: "?", maxSplits: 1, omittingEmptySubsequences: false)
        var parameters: [(String, String)] = []
        for parameter in parts.last!.split(separator: "&") {
            let pair = parameter.split(
                separator: "=", maxSplits: 1, omittingEmptySubsequences: false)
            guard pair.count == 2, let name = pair[0].removingPercentEncoding,
                let value = pair[1].removingPercentEncoding,
                !parameters.contains(where: { $0.0 == name })
            else { throw .unreadable }
            // A URL can ask for something too, and the store does that by itself.
            if !["restype", "comp", "api-version"].contains(name) {
                parameters.append((name, value))
            }
        }
        func value(_ name: String) -> String? {
            parameters.first { $0.0 == name && !$0.1.isEmpty }?.1
        }
        guard let signature = value("sig") else { throw .unreadable }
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
        self.policy = policy
        query = SigV4Signer.canonicalQuery(parameters)
        signatures = [signature, SigV4Signer.percentEncode(signature, keepSlash: false)]
    }

    /// A text of the service without the signature.
    func removed(from text: String) -> String {
        signatures.reduce(text) { $0.replacingOccurrences(of: $1, with: "…", options: .caseInsensitive) }
    }
}

extension AzureSAS: CustomStringConvertible, CustomReflectable {
    public var description: String { "SAS of the policy \(policy)" }
    public var customMirror: Mirror { Mirror(self, children: ["policy": policy]) }
}

/// Why a text can't be the SAS of a bucket. None of these shows the text.
public enum AzureSASError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case unreadable
    case otherContainer(String)
    case noPolicy
    case notForAContainer
    /// The user named another policy than the SAS has.
    case otherPolicy(given: String, found: String)

    public var description: String {
        switch self {
        case .unreadable:
            "That is no shared access signature (SAS) of Azure. One looks like "
                + "si=<policy>&sv=<version>&sr=c&sig=<signature>, or is a URL that ends so "
                + "(not-a-sas)"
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
        case .otherPolicy(let given, let found):
            "That SAS belongs to the stored access policy \(found), not to \(given). The access key "
                + "id can be left out on Azure (sas-of-another-policy)"
        }
    }

    public var errorDescription: String? { description }
}
