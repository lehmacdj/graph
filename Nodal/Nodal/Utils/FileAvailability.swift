//
//  FileAvailability.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/12/25.
//

import Foundation

enum FileAvailability: Equatable {
    case noData
    case availableRemotely(URL)
    case availableLocally(URL)

    var url: URL? {
        switch self {
        case .noData: nil
        case .availableRemotely(let url), .availableLocally(let url): url
        }
    }
}
