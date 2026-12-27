//
//  Base62.swift
//  Nodal
//
//  Created by Devin Lehmacher on 6/22/24.
//

import Foundation

extension UInt8 {
    /// Of UTF-8. `Character` says the same, but takes much longer.
    var isBase62Digit: Bool {
        switch self {
        case UInt8(ascii: "0")...UInt8(ascii: "9"), UInt8(ascii: "A")...UInt8(ascii: "Z"),
            UInt8(ascii: "a")...UInt8(ascii: "z"):
            true
        default: false
        }
    }
}

extension String {
    static let base62Digits: String =
    "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
}
