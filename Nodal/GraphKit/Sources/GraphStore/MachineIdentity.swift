import Darwin
import Foundation
#if !os(macOS)
import Security
#endif

/// The identifier of this machine that the copy marker holds
/// (docs/storage-sync.md at 809106c0, Copies of a database): 16 bytes that a backup, a
/// restore or a migration to another device does not carry.
public enum MachineIdentity {
    /// macOS (and the Mac Catalyst build, which shares graph directories with
    /// the CLI and the service): `gethostuuid()`, all zeros if it cannot be
    /// read. iOS: a Keychain item with
    /// `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly`, 16 random bytes
    /// created on first use; reading it before the first unlock throws
    /// rather than inventing a new identifier.
    public static func current() throws -> Data {
        #if os(macOS) || targetEnvironment(macCatalyst)
        return hostUUID()
        #else
        return try keychainIdentifier()
        #endif
    }

    #if os(macOS) || targetEnvironment(macCatalyst)
    /// `gethostuuid` is unavailable in the iOS SDK that Mac Catalyst builds
    /// against, so it is looked up at run time.
    private static func hostUUID() -> Data {
        typealias GetHostUUID = @convention(c) (
            UnsafeMutablePointer<UInt8>, UnsafePointer<timespec>
        ) -> Int32
        guard let symbol = dlsym(UnsafeMutableRawPointer(bitPattern: -2), "gethostuuid") else {
            return Data(count: 16)
        }
        let function = unsafeBitCast(symbol, to: GetHostUUID.self)
        var uuid = [UInt8](repeating: 0, count: 16)
        var wait = timespec(tv_sec: 0, tv_nsec: 0)
        guard function(&uuid, &wait) == 0 else { return Data(count: 16) }
        return Data(uuid)
    }
    #else
    static let service = "io.github.lehmacdj.graph.machine-id"

    private static func keychainIdentifier() throws -> Data {
        let query: [String: Any] = [
            kSecClass as String: kSecClassGenericPassword,
            kSecAttrService as String: service,
            kSecAttrAccount as String: "machine-id",
        ]
        for _ in 0..<2 {
            var result: CFTypeRef?
            var lookup = query
            lookup[kSecReturnData as String] = true
            let status = SecItemCopyMatching(lookup as CFDictionary, &result)
            if status == errSecSuccess, let data = result as? Data, data.count == 16 {
                return data
            }
            guard status == errSecItemNotFound else {
                throw GraphStoreError.machineIdentifierUnavailable(status: status)
            }
            var bytes = [UInt8](repeating: 0, count: 16)
            guard SecRandomCopyBytes(kSecRandomDefault, 16, &bytes) == errSecSuccess else {
                throw GraphStoreError.machineIdentifierUnavailable(status: errSecAllocate)
            }
            var item = query
            item[kSecValueData as String] = Data(bytes)
            item[kSecAttrAccessible as String] = kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly
            let added = SecItemAdd(item as CFDictionary, nil)
            if added == errSecSuccess { return Data(bytes) }
            // Another process created it first: read theirs.
            guard added == errSecDuplicateItem else {
                throw GraphStoreError.machineIdentifierUnavailable(status: added)
            }
        }
        throw GraphStoreError.machineIdentifierUnavailable(status: errSecDuplicateItem)
    }
    #endif

    /// The copy marker of the database at `path`: the 16-byte machine
    /// identifier followed by the database file's inode number as an 8-byte
    /// big-endian integer.
    package static func copyMarker(machine: Data, databasePath: String) throws(GraphStoreError) -> Data {
        var info = stat()
        guard stat(databasePath, &info) == 0 else {
            throw .fileSystem(path: databasePath, errno: errno)
        }
        var marker = machine.count == 16 ? machine : Data(count: 16)
        let inode = UInt64(info.st_ino)
        for shift in stride(from: 56, through: 0, by: -8) {
            marker.append(UInt8(truncatingIfNeeded: inode >> UInt64(shift)))
        }
        return marker
    }
}
