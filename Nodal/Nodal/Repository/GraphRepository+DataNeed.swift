//
//  DataNeed.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/2/25.
//

import Foundation

typealias DataAvailability = FileAvailability

struct DataWithURL: Equatable, Sendable {
    let data: LocalData
    let url: URL
}

/// What a data subscription (``NodeUpdatesSource/dataUpdates(for:)``) yields: where getting the
/// data at `url` stands. The URL pairs it with the data it belongs to, so that nothing read for
/// earlier data is shown for the node's current data.
enum DataUpdate: Equatable, Sendable {
    case content(LocalData, url: URL)
    /// Asked for, not here yet.
    case pending(url: URL)
    /// Too large to be downloaded before the user asks for it (``GraphRepository/retryData(of:at:)``).
    case offered(url: URL, size: UInt64)
    /// Can't be shown for now. Asking again (``GraphRepository/retryData(of:at:)``) retries.
    case unavailable(url: URL, DataProblem)

    var url: URL {
        switch self {
        case .content(_, let url), .pending(let url), .offered(let url, _), .unavailable(let url, _): url
        }
    }
}

/// Why a node's data can't be shown: a readable description that keeps the raw error.
struct DataProblem: LocalizedError, Equatable, Sendable, CustomStringConvertible {
    enum Kind: Equatable, Sendable {
        /// Something has to be repaired.
        case broken
        /// It can come by itself, and trying again may bring it sooner.
        case waits
        /// It comes once the user lets the graph sync. Trying again before is of no use.
        case notSyncing
    }

    let description: String
    let kind: Kind
    var errorDescription: String? { description }

    init(_ description: String, _ kind: Kind = .broken) {
        self.description = description
        self.kind = kind
    }
}

/// The data of a node, needed even if it is only on other devices (``DataNeed/needDataEvenIfRemote``).
/// A value is complete while the data is pending or unavailable, so that the rest of what depends
/// on it can be shown meanwhile.
enum NeededData: Equatable, Sendable {
    case noData
    case loaded(DataWithURL)
    case pending(URL)
    case offered(URL, size: UInt64)
    case unavailable(URL, DataProblem)

    var url: URL? {
        switch self {
        case .noData: nil
        case .loaded(let data): data.url
        case .pending(let url), .offered(let url, _), .unavailable(let url, _): url
        }
    }

    var loaded: DataWithURL? {
        if case .loaded(let data) = self { data } else { nil }
    }
}

enum DataNeed: Comparable {
    case dataNotNeeded
    case needsAvailabilityOnly
    case wantDataIfLocal
    case needDataEvenIfRemote
}

enum LocalDataValue: Equatable {
    case noData
    case localData(DataWithURL)
    case remoteDataExists(URL)
    /// It is on this device, but can't be shown.
    case unavailable(URL, DataProblem)

    /// For @dynamicMemberLookup syntactic sugar
    var data: Self { self }
}

enum UntypedDataValue: Equatable {
    case dataNotChecked
    case availabilityOnly(DataAvailability)
    case dataIfLocal(LocalDataValue)
    case data(NeededData)

    /// For @dynamicMemberLookup syntactic sugar
    var data: Self { self }
}

struct DataValue {
    let data: NeededData
}

protocol TypedDataNeed {
    associatedtype Value
    var untyped: DataNeed { get }
    func coerceValue(_ value: UntypedDataValue) -> Value?
}

struct DataNotNeeded: TypedDataNeed {
    let untyped = DataNeed.dataNotNeeded
    func coerceValue(_ value: UntypedDataValue) -> NoAugmentation? {
        if case .dataNotChecked = value {
            NoAugmentation()
        } else {
            nil
        }
    }
}

struct NeedsAvailabilityOnly: TypedDataNeed {
    let untyped = DataNeed.needsAvailabilityOnly
    func coerceValue(_ value: UntypedDataValue) -> DataAvailability? {
        if case .availabilityOnly(let availability) = value {
            availability
        } else {
            nil
        }
    }
}

struct WantDataIfLocal: TypedDataNeed {
    let untyped = DataNeed.wantDataIfLocal
    func coerceValue(_ value: UntypedDataValue) -> LocalDataValue? {
        if case .dataIfLocal(let localDataValue) = value {
            localDataValue
        } else {
            nil
        }
    }
}

struct NeedDataEvenIfRemote: TypedDataNeed {
    let untyped = DataNeed.needDataEvenIfRemote
    func coerceValue(_ value: UntypedDataValue) -> DataValue? {
        if case .data(let data) = value {
            DataValue(data: data)
        } else {
            nil
        }
    }
}

extension TypedDataNeed where Self == DataNotNeeded {
    static var dataNotNeeded: DataNotNeeded { .init() }
}

extension TypedDataNeed where Self == NeedsAvailabilityOnly {
    static var needsAvailabilityOnly: NeedsAvailabilityOnly { .init() }
}

extension TypedDataNeed where Self == WantDataIfLocal {
    static var wantDataIfLocal: WantDataIfLocal { .init() }
}

extension TypedDataNeed where Self == NeedDataEvenIfRemote {
    static var needDataEvenIfRemote: NeedDataEvenIfRemote { .init() }
}

