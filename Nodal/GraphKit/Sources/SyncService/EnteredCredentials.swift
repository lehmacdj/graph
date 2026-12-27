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
    public func saveCredentials(
        for remote: RemoteOptions, accessKeyID: String?, secret: String
    ) throws {
        try remote.checkEndpoint()
        let entered = try remote.credentials(accessKeyID: accessKeyID, secret: secret)
        try credentials.save(entered, for: remote.bucketID)
        DarwinNotification.post(ConfigurationFile.changedNotification)
    }
}
