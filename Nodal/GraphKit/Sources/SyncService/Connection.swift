import Network

/// How this device is connected.
public enum Connection {
    /// Whether the connection is mobile data, a personal hotspot or in Low Data Mode, now and after
    /// each change. Nil without a connection, as the next one can be any.
    @Sendable public static func changes() -> AsyncStream<Bool?> {
        AsyncStream(bufferingPolicy: .bufferingNewest(1)) { continuation in
            let task = Task {
                for await path in NWPathMonitor() {
                    continuation.yield(
                        path.status == .satisfied ? path.isExpensive || path.isConstrained : nil)
                }
            }
            continuation.onTermination = { _ in task.cancel() }
        }
    }
}
