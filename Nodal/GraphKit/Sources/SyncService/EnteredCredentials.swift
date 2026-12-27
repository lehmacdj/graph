import GraphLogStore
import GraphStore
import GraphSync

extension ServiceContext {
    /// The id of the credentials that are stored for the bucket, without the secret. Nil if there
    /// are none.
    public func accessKeyID(for remote: RemoteOptions) throws -> String? {
        try credentials.accessKeyID(for: remote.bucketID)
    }

    /// Stores what a user has entered for the bucket, and tells the service.
    /// - Returns: the id of the credentials.
    @discardableResult
    public func saveCredentials(
        for remote: RemoteOptions, accessKeyID: String?, secret: String
    ) throws -> String {
        try remote.checkEndpoint()
        let entered = try remote.credentials(accessKeyID: accessKeyID, secret: secret)
        try save(entered, for: remote)
        return entered.accessKeyID
    }

    /// Stores what a user has entered for the bucket once the bucket has let it list the prefix.
    /// Until then it is only in memory. So a mistyped secret, a cancellation or a crash leaves
    /// what was stored, which other graphs may use.
    public func saveAcceptedCredentials(
        for remote: RemoteOptions, accessKeyID: String?, secret: String
    ) async throws {
        try remote.checkEndpoint()
        let entered = try remote.credentials(accessKeyID: accessKeyID, secret: secret)
        _ = try await bucket(remote) { entered }.list(
            prefix: remote.prefix.isEmpty ? "" : remote.prefix + "/", delimiter: "/",
            startAfter: nil, continuationToken: nil, maxKeys: 1)
        try Task.checkCancellation()
        try save(entered, for: remote)
    }

    private func save(_ entered: S3Credentials, for remote: RemoteOptions) throws {
        try credentials.save(entered, for: remote.bucketID)
        DarwinNotification.post(ConfigurationFile.changedNotification)
    }
}
