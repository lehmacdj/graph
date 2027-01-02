import Foundation
import GraphLogStore
import GraphStore
import GraphSync
@testable import SyncService
import Testing

@Suite(.timeLimit(.forHangs)) struct ForgetGraphTests {
    private typealias Object = [String: Any]

    /// A graph that has sent everything.
    private func synced() async throws -> (Mac, LogStore) {
        let mac = Mac()
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually {
                let (state, unsent) = (try await store.syncState(), try await store.unsentChanges().count)
                return unsent == 0 && state.repair == nil
            }
        }
        return (mac, store)
    }

    private func setRequest(_ mac: Mac, _ store: LogStore) async throws -> GraphConfiguration {
        let state = try await store.syncState()
        var graph = ConfiguredGraph(state.graph, remote: RemoteOptions(
            endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "q"))
        graph.origin = GraphOrigin(.move, from: state.place, to: graph.place, device: state.device)
        let entry = GraphConfiguration(directory: mac.path("g"), graph)
        try mac.configuration.change { $0.graphs = [entry] }
        return entry
    }

    /// As the steps of `ge backup` end, or whoever deletes a graph. Each command names what ends that.
    @Test func forgetsADeletedGraph() async throws {
        let (mac, store) = try await synced()
        _ = try await mac.create("other")
        #expect(try await mac.run(["add", "other"] + mac.remote).status == 0)
        let other = try mac.configuration.load().graph(directory: mac.path("other"))
        let graph = try await store.graphID()
        try FileManager.default.removeItem(at: store.directory)
        let forget = "`ge sync forget \(mac.path("g"))`"
        for command in [["status"], ["status", "g"], ["now"]] {
            let (status, text) = try await mac.run(command)
            #expect(status == 1 && text.contains("There is no graph at \(mac.path("g"))"), "\(text)")
            #expect(text.contains("\(forget) removes its configuration (no-graph-directory)"), "\(text)")
        }
        let error = ServiceError.noGraphOfEntry(try mac.configuration.load().graphs[0])
        #expect(SyncAdvice.app.adapted(describe(error), of: store.directory, hasTerminal: false)
            .contains("on purpose, “Forget” in the list of graphs removes its configuration (no-"))
        let (status, text) = try await mac.run(["forget", "g"])
        #expect(status == 0)
        #expect(text == """
            The sync configuration doesn't name \(mac.path("g")) (graph \(graph.hex), which syncs with \
            \(mac.place)) any more. Nothing in the bucket was changed, and the graph's key and the \
            bucket's credentials stay. Unless this device was retired, the others go on showing it until \
            one of them retires it.
            If the folder was only moved, or its drive isn't connected, what wasn't sent is still in it. \
            Once it is back at \(mac.path("g")), `ge sync add \(mac.path("g"))` syncs it again and sends \
            that. If it is somewhere else now, give that path instead

            """)
        #expect(try mac.configuration.load().graphs == [other])
        #expect(await mac.keys.items(of: graph).count == 1)
        #expect(try await mac.run(["status"]).status == 0)
        let again = try await mac.run(["forget", "g"])
        #expect(again.status == 1 && again.text.contains("nothing to forget"), "\(again.text)")
        #expect(again.text.contains("(not-configured)"))
    }

    /// A paused graph is no error of the status, which still says how to end that.
    @Test func statusOfAPausedGraphNamesIt() async throws {
        let (mac, store) = try await synced()
        #expect(try await mac.run(["pause", "g"]).status == 0)
        try FileManager.default.removeItem(at: store.directory)
        let status = try await mac.run(["status"])
        #expect(status.status == 0)
        #expect(status.text.contains("nothing to sync (`ge sync forget \(mac.path("g"))` removes its"))
        #expect(try await mac.run(["forget", "g"]).status == 0)
        #expect(try mac.configuration.load().graphs.isEmpty)
    }

    @Test func keepsAGraphThatIsThere() async throws {
        let (mac, store) = try await synced()
        let before = try Data(contentsOf: mac.configuration.url)
        func refusal(_ code: String, sourceLocation: SourceLocation = #_sourceLocation) async throws -> String {
            let (status, text) = try await mac.run(["forget", "g", "--yes"])
            #expect(status == 1 && text.contains(code), "\(text)", sourceLocation: sourceLocation)
            #expect(try Data(contentsOf: mac.configuration.url) == before, sourceLocation: sourceLocation)
            return text
        }
        let manager = FileManager.default, g = mac.path("g"), away = mac.path("away")
        let there = try await refusal("(directory-still-there)")
        #expect(there.contains("There is still a graph at \(g), so nothing was changed"))
        #expect(Mac.commands(in: there) == ["ge sync pause \(g)", "ge sync retire \(g)"])

        // Damage isn't a deletion.
        try manager.moveItem(at: store.directory.appending(path: "graph.sqlite3"), to: URL(filePath: away))
        _ = try await refusal("(database-missing)")
        try manager.moveItem(at: URL(filePath: away), to: store.directory.appending(path: "graph.sqlite3"))

        try manager.moveItem(atPath: g, toPath: away)
        try manager.createDirectory(atPath: g, withIntermediateDirectories: false)
        let empty = try await refusal("(directory-still-there)")
        #expect(empty.contains("still something at \(g), but no graph"))
        #expect(Mac.commands(in: empty).first?.hasPrefix("ge sync join \(g) ") == true, "\(empty)")
        try Data().write(to: URL(filePath: g).appending(path: "notes.txt"))
        #expect(try await refusal("(directory-still-there)").contains("but no graph"))

        try manager.removeItem(atPath: g)
        try manager.createSymbolicLink(atPath: g, withDestinationPath: mac.path("nowhere"))
        #expect(try await refusal("(directory-still-there)").contains("but no graph"))
    }

    /// What can't be looked at may be there.
    @Test func keepsWhatCantBeLookedAt() async throws {
        let mac = Mac()
        _ = try await mac.create("private/g")
        #expect(try await mac.run(["add", "private/g"] + mac.remote).status == 0)
        let folder = mac.path("private"), manager = FileManager.default
        let entries = try mac.configuration.load().graphs
        try manager.setAttributes([.posixPermissions: 0], ofItemAtPath: folder)
        defer { try? manager.setAttributes([.posixPermissions: 0o755], ofItemAtPath: folder) }
        let (status, text) = try await mac.run(["forget", "private/g"])
        #expect(status == 1 && text.contains("no permission for it (errno 13)"), "\(text)")
        #expect(try mac.configuration.load().graphs == entries)
    }

    /// The folder can be somewhere else, where `ge sync add` finds the request by this entry.
    @Test func asksBeforeItForgetsAMove() async throws {
        let (mac, store) = try await synced()
        let entry = try await setRequest(mac, store)
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("moved"))
        for answers in [nil, ["n"]] {
            let (status, text) = try await mac.run(["forget", "g"], answers: answers)
            #expect(status == 1)
            #expect(text.contains(answers == nil ? "(needs-confirmation)" : "(declined)"), "\(text)")
            #expect(text.contains("asks for a move of this graph from \(mac.place) to "), "\(text)")
            #expect(try mac.configuration.load().graphs == [entry])
        }
        #expect(try await mac.run(["forget", "g"], answers: ["y"]).status == 0)
        #expect(try mac.configuration.load().graphs.isEmpty)
    }

    /// Nobody was asked about what another program asks for while the question waits.
    @Test func looksAgainAfterTheQuestion() async throws {
        let (mac, store) = try await synced()
        _ = try await setRequest(mac, store)
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("moved"))
        var context = mac.context
        context.confirm = { [configuration = mac.configuration] _, _ in
            try? configuration.change { $0.graphs[0].origin = nil }
            return 0
        }
        try await context.forget(mac.path("g"))
        #expect(try mac.configuration.load().graphs.isEmpty)

        try FileManager.default.moveItem(atPath: mac.path("moved"), toPath: mac.path("g"))
        let entry = try await setRequest(mac, store)
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("moved"))
        context.confirm = { [from = mac.path("moved"), to = mac.path("g")] _, _ in
            try? FileManager.default.moveItem(atPath: from, toPath: to)
            return 0
        }
        await #expect { try await context.forget(mac.path("g")) } throws: {
            describe($0).contains("(directory-still-there)")
        }
        #expect(try mac.configuration.load().graphs == [entry])
    }

    /// Also one that can't be read, and one that was written by hand with another path to the folder.
    @Test func forgetsEntriesMadeByHand() async throws {
        let mac = Mac(), manager = FileManager.default
        try manager.createDirectory(atPath: mac.path("real"), withIntermediateDirectories: true)
        try manager.createSymbolicLink(atPath: mac.path("link"), withDestinationPath: mac.path("real"))
        let linked = mac.root.path + "/link/g"
        func write(_ entries: [Object]) throws {
            try manager.createDirectory(
                at: mac.configuration.url.deletingLastPathComponent(), withIntermediateDirectories: true)
            try JSONSerialization.data(withJSONObject: ["graphs": entries, "future": 1])
                .write(to: mac.configuration.url)
        }
        let good: Object = [
            "directory": linked, "graph": testGraph.hex, "endpoint": "https://e", "bucket": "b",
            "region": "eu-west-1", "prefix": "p",
        ]
        try write([good])
        let (status, text) = try await mac.run(["forget", "link/g"])
        #expect(status == 0)
        // The graph's database doesn't know the region.
        #expect(Mac.commands(in: text) == ["ge sync add \(mac.path("real/g")) --endpoint https://e "
            + "--bucket b --prefix p --region eu-west-1"], "\(text)")
        #expect(try mac.configuration.load().graphs.isEmpty)
        #expect(try String(contentsOf: mac.configuration.url, encoding: .utf8).contains("\"future\" : 1"))

        try write([["directory": linked, "bucket": 1], ["directory": mac.path("x"), "bucket": 1]])
        #expect(try await mac.run(["forget", "real/g"]).status == 0)
        #expect(try mac.configuration.load().unreadable.map(\.directory) == [mac.path("x")])
        try write([["directory": linked, "bucket": 1, "origin": ["kind": "move"]]])
        let asked = try await mac.run(["forget", "real/g"])
        #expect(asked.status == 1 && asked.text.contains("asks for a move or a merge"), "\(asked.text)")
        #expect(try mac.configuration.load().unreadable.count == 1)
    }

    /// A folder that is away as with its drive, and comes back after the graph was forgotten: the
    /// printed command syncs it again, and the edits that were never sent reach the other device.
    @Test func syncsAFolderThatComesBack() async throws {
        let (mac, store) = try await synced()
        let other = Mac(bucketOf: mac)
        let graph = try await store.graphID().hex
        let node = try await store.write { try $0.createNode() }
        #expect(try await store.unsentChanges().count == 1)
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("drive"))
        let (status, text) = try await mac.run(["forget", "g"])
        #expect(status == 0)
        try FileManager.default.moveItem(atPath: mac.path("drive"), toPath: mac.path("g"))
        let add = try #require(Mac.commands(in: text).first)
        #expect(try await mac.follow(add).status == 0)
        try await mac.whileServing {
            try await eventually { try await mac.store("g").unsentChanges().count == 0 }
        }
        try await other.whileServing {
            let join = try await other.run(["join", "h", graph] + mac.remote)
            #expect(join.status == 0, "\(join.text)")
        }
        #expect(try await other.store("h").view(of: node).exists)
    }

    /// The service has to let go of the graph too, and says nothing more of it.
    @Test func theServiceStopsTrying() async throws {
        let (mac, store) = try await synced()
        try await mac.whileServing {
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("moved"))
            let moved = URL(filePath: mac.path("moved"), directoryHint: .isDirectory)
            #expect(try await mac.run(["forget", "g"]).status == 0)
            try await eventually { try !EngineLock.isHeld(graph: moved) }
        }
    }
}
