//
//  Suspense.swift
//  Nodal
//
//  Created by Devin Lehmacher on 4/2/23.
//

import SwiftUI

struct Suspense<T, Content: View, Placeholder: View>: View {
    let result: Loading<T>
    let content: (T) -> Content
    let placeholder: () -> Placeholder

    init(
        _ result: Loading<T>,
        @ViewBuilder content: @escaping (T) -> Content,
        @ViewBuilder placeholder: @escaping () -> Placeholder = { ProgressView() }
    ) {
        self.result = result
        self.content = content
        self.placeholder = placeholder
    }

    var body: some View {
        switch result {
        case .idle, .loading:
            placeholder()
        case .loaded(let t):
            content(t)
        case .failed(let error):
            ErrorIndicator(for: error)
        }
    }
}

fileprivate struct SampleError: Error {}

struct Suspense_Previews: PreviewProvider {
    static var previews: some View {
        let loadingStates: [Loading<Int>] = [
            .idle,
            .loading,
            .loaded(91),
            .failed(SampleError())
        ]
        VStack {
            ForEach(loadingStates) { state in
                Suspense(state) { value in
                    Text("\(value)")
                }.padding()
            }
        }
    }
}
