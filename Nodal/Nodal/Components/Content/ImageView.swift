//
//  ImageView.swift
//  Nodal
//
//  Created by Devin Lehmacher on 1/2/25.
//

import SwiftUI

struct ImageView: View {
    /// Perhaps with fewer pixels than the original.
    let uiImage: UIImage
    /// Of the original.
    let size: CGSize
    let extraContentVisible: Bool

    var body: some View {
        ZoomableView {
            Image(uiImage: uiImage)
                .resizable()
                .frame(width: size.width, height: size.height)
        }
        .overlay(extraContentVisible ? ImageStats(size: size) : nil, alignment: .bottomTrailing)
        .ignoresSafeArea(.all)
        .preventSleeping(!extraContentVisible)
    }
}

private struct ImageStats: View {
    let size: CGSize

    @ViewBuilder
    var body: some View {
        Text("\(Int(size.width)) x \(Int(size.height))")
            .padding()
            .background(.background, in: Capsule())
            .opacity(0.7)
    }
}

