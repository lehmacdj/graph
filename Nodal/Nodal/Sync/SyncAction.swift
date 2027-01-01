//
//  SyncAction.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import Foundation
import GraphSync
import SyncService

/// One action of the sync settings, from its explanation to its end: what it asks and says, and how
/// far it is. The action itself is in ``SyncService/GraphActions``, which `ge sync` calls too.
@MainActor
@Observable
final class SyncAction: Identifiable {
    /// What a button of the explanation does.
    struct Choice: Identifiable {
        let label: String
        var isDestructive = false
        let work: @Sendable (GraphActions) async throws -> Void
        /// Done once the work has succeeded. It says what came of it.
        var next: (@MainActor () async -> String?)?
        var id: String { label }
    }

    enum Phase: Equatable {
        /// It waits for the user to choose what is explained.
        case explained
        case running
        case asking(String, choices: [String])
        /// The user has to type this name to go on, or makes one of the other choices, which come first.
        case askingForName(String, name: String, others: [String])
        case done
        /// The user ended it before it was done, and this says what goes on.
        case interrupted(String)
        case failed(String)
        /// The user answered no, so nothing was done.
        case declined

        var isEnd: Bool {
            switch self {
            case .explained, .running, .asking, .askingForName: false
            case .done, .interrupted, .failed, .declined: true
            }
        }
    }

    let title: String
    let explanation: String?
    /// None once it has begun, since they can hold what was entered, such as a secret.
    private(set) var choices: [Choice]
    /// Whether it ends with the offer to show the key code, as when a graph is first synced
    /// (docs/storage-sync/encryption.md).
    let offersKeyCode: Bool
    /// Whether it offers that before it begins, since the code can be all that is left.
    let offersKeyCodeFirst: Bool

    private(set) var phase = Phase.explained
    /// How far it is.
    private(set) var progress: String?
    /// What it has said.
    private(set) var lines: [String] = []
    private(set) var isStopping = false

    @ObservationIgnored private let settings: SyncSettings
    @ObservationIgnored private var answer: CheckedContinuation<Int?, Never>?
    @ObservationIgnored private(set) var task: Task<Void, Never>?

    private enum Event {
        case said(String)
        case progress(String)
    }

    init(
        _ title: String, in settings: SyncSettings, explanation: String? = nil,
        offersKeyCode: Bool = false, offersKeyCodeFirst: Bool = false, choices: [Choice]
    ) {
        self.title = title
        self.settings = settings
        self.explanation = explanation
        self.offersKeyCode = offersKeyCode
        self.offersKeyCodeFirst = offersKeyCodeFirst
        self.choices = choices
    }

    func start(_ choice: Choice) {
        guard phase == .explained else { return }
        phase = .running
        choices = []
        let (events, event) = AsyncStream.makeStream(of: Event.self)
        let adapted = settings.adapted
        var context = settings.context
        context.output = { event.yield(.said(adapted($0))) }
        context.errorOutput = context.output
        context.showProgress = { event.yield(.progress(adapted($0))) }
        context.configuration.onWait = {
            event.yield(.progress("Waiting until another program has changed the configuration…"))
        }
        context.confirm = { [weak self] in await self?.ask(.asking(adapted($0), choices: $1)) }
        context.confirmByName = { [weak self] in
            guard let i = await self?.ask(.askingForName(adapted($0), name: $1, others: $2)) else { return nil }
            return i < $2.count ? .other(i) : .name
        }
        context.handlesSignals = false
        context.advice = .app
        let actions = GraphActions(settings.store, context)
        task = Task {
            let listening = Task {
                for await event in events {
                    switch event {
                    case .said(let text): lines.append(text)
                    case .progress(let text): progress = text
                    }
                }
            }
            let end: Phase
            do {
                try await choice.work(actions)
                if let text = await choice.next?() { event.yield(.said(text)) }
                end = .done
            } catch ServiceError.declined {
                end = .declined
            } catch let error as ServiceError {
                switch error {
                case .interrupted, .graphStays: end = .interrupted(adapted(error.description))
                default: end = .failed(adapted(error.description))
                }
            } catch {
                end = .failed(adapted(describe(error)))
            }
            event.finish()
            await listening.value
            progress = nil
            await settings.load().value
            phase = end
        }
    }

    private func ask(_ question: Phase) async -> Int? {
        if Task.isCancelled || isStopping { return nil }
        phase = question
        return await withCheckedContinuation { answer = $0 }
    }

    /// Answers a question, other than by the name.
    /// - Parameter choice: the index of one, or nil to do nothing.
    func reply(_ choice: Int?) {
        guard let answer else { return }
        self.answer = nil
        phase = .running
        answer.resume(returning: choice)
    }

    /// Answers the question of the phase `askingForName`. Another name than the one asked for is no answer.
    func reply(name: String) {
        if isAskedFor(name: name), case .askingForName(_, _, let others) = phase { reply(others.count) }
    }

    func isAskedFor(name typed: String) -> Bool {
        guard case .askingForName(_, let name, _) = phase else { return false }
        return typed.trimmingCharacters(in: .whitespacesAndNewlines)
            == name.trimmingCharacters(in: .whitespacesAndNewlines)
    }

    /// Ends the wait. The action says what goes on without it, or that it is too late.
    func stop() {
        guard phase == .running else { return reply(nil) }
        isStopping = true
        task?.cancel()
    }
}
