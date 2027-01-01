/// What decides whether files that only "keep all files" wants are downloaded now.
public struct DeviceConditions: Sendable, Equatable {
    /// Whether the connection is mobile data, a personal hotspot or in Low Data Mode. Nil without a
    /// connection, as the next one can be any.
    public var isMetered: Bool?
    /// Whether Low Power Mode is on and the device runs on battery. The mode alone isn't enough: a Mac
    /// can be in it all the time, and would never get the files.
    public var savesPower: Bool

    public init(isMetered: Bool?, savesPower: Bool = false) {
        (self.isMetered, self.savesPower) = (isMetered, savesPower)
    }

    /// Nobody waits for these files, and they can be many GB.
    var holdPinnedFiles: Bool { isMetered != false || savesPower }
}
