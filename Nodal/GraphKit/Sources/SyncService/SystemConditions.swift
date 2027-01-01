import Foundation
import GraphStore
import GraphSync
import Network
#if os(macOS) || targetEnvironment(macCatalyst)
import IOKit.ps
#else
import UIKit
#endif

extension DeviceConditions {
    private enum Event: Sendable {
        case connection(isMetered: Bool?)
        case power
    }

    /// Those of this device, now and after each change, of which the system tells.
    @Sendable public static func changes() -> AsyncStream<DeviceConditions> {
        AsyncStream(bufferingPolicy: .bufferingNewest(1)) { continuation in
            let (events, event) = AsyncStream.makeStream(of: Event.self)
            let sources = [
                Task {
                    for await path in NWPathMonitor() {
                        event.yield(.connection(
                            isMetered: path.status == .satisfied
                                ? path.isExpensive || path.isConstrained : nil))
                    }
                },
                Task { await tell(event, of: .NSProcessInfoPowerStateDidChange) },
                Task {
                    #if os(macOS) || targetEnvironment(macCatalyst)
                    let changes = DarwinNotification.observe(kIOPSNotifyPowerSource)
                    event.yield(.power)
                    for await _ in changes { event.yield(.power) }
                    #else
                    await tell(event, of: UIDevice.batteryStateDidChangeNotification)
                    #endif
                },
            ]
            let task = Task {
                var last: DeviceConditions?
                for await event in events {
                    var now: DeviceConditions
                    switch (event, last) {
                    case (.connection(let isMetered), _): now = DeviceConditions(isMetered: isMetered)
                    case (.power, let last?): now = last
                    // How the device is connected isn't known yet.
                    case (.power, nil): continue
                    }
                    now.savesPower = ProcessInfo.processInfo.isLowPowerModeEnabled
                    if now.savesPower { now.savesPower = await isOnBattery() }
                    if case .power = event, now == last { continue }
                    last = now
                    continuation.yield(now)
                }
            }
            continuation.onTermination = { _ in
                for source in sources { source.cancel() }
                task.cancel()
            }
        }
    }

    /// Also once as soon as it listens, as something can have changed since the first reading.
    private static func tell(
        _ event: AsyncStream<Event>.Continuation, of name: Notification.Name
    ) async {
        // The iterator listens from when it is made, and not only from its first `next`.
        var changes = NotificationCenter.default.notifications(named: name).map({ _ in })
            .makeAsyncIterator()
        repeat { event.yield(.power) } while await changes.next() != nil
    }

    #if os(macOS) || targetEnvironment(macCatalyst)
    private static func isOnBattery() async -> Bool {
        IOPSGetTimeRemainingEstimate() != kIOPSTimeRemainingUnlimited
    }
    #else
    @MainActor private static func isOnBattery() -> Bool {
        // Otherwise the system says neither the state nor its changes, which matter only in the mode.
        UIDevice.current.isBatteryMonitoringEnabled = true
        return UIDevice.current.batteryState == .unplugged
    }
    #endif
}
