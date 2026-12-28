import Darwin
import notify
import Dispatch

/// The Darwin notification (`notify(3)`) that processes sharing a graph
/// post after committing: it carries no data and means only "the database
/// changed, look again".
public enum DarwinNotification {
    public static let changed = "io.github.lehmacdj.graph.changed"

    public static func post(_ name: String = changed) {
        notify_post(name)
    }

    /// The system starts a thread for a serial queue even if as many are busy as
    /// the machine has cores. On a global queue, a notification would wait until
    /// one of them has nothing to do. Handlers only yield, so none holds up
    /// another.
    private static let queue = DispatchSerialQueue(
        label: "DarwinNotification", qos: .utility)

    /// Delivers each posting of `name` from the moment this returns until
    /// the stream is dropped or cancelled. Postings that arrive while the
    /// consumer is busy are coalesced into one element: a notification means
    /// "look again", not "one thing happened".
    public static func observe(_ name: String = changed) -> AsyncStream<Void> {
        let (stream, continuation) = AsyncStream.makeStream(
            of: Void.self, bufferingPolicy: .bufferingNewest(1))
        var token: Int32 = 0
        let status = notify_register_dispatch(name, &token, queue) { _ in
            continuation.yield()
        }
        guard status == NOTIFY_STATUS_OK else {
            continuation.finish()
            return stream
        }
        let registered = token
        continuation.onTermination = { _ in notify_cancel(registered) }
        return stream
    }
}
