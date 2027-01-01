//
//  NodalUITests.swift
//  NodalUITests
//
//  Created by Devin Lehmacher on 10/10/21.
//

import AppIntents // else Xcode warns that it finds none in this target
import XCTest

class NodalUITests: XCTestCase {

    override func setUpWithError() throws {
        // Put setup code here. This method is called before the invocation of each test method in the class.

        // In UI tests it is usually best to stop immediately when a failure occurs.
        continueAfterFailure = false

        // In UI tests it’s important to set the initial state - such as interface orientation - required for your tests before they run. The setUp method is a good place to do this.
    }

    override func tearDownWithError() throws {
        // Put teardown code here. This method is called after the invocation of each test method in the class.
    }

    @MainActor func testExample() throws {
        // UI tests must launch the application that they test.
        let app = XCUIApplication()
        app.launch()

        // Use recording to get started writing UI tests.
        // Use XCTAssert and related functions to verify your tests produce the correct results.
    }

    /// What a program that reads the screen gets from the fields for secrets is dots, however the text
    /// came there. Everything here is made up.
    @MainActor func testSecretsAreHiddenFromAccessibility() throws {
        // the list of a graph's devices, sealed with a key that nobody has
        let root = FileManager.default.temporaryDirectory.appending(path: "NodalUITests-\(UUID().uuidString)")
        let bucket = root.appending(path: "b", directoryHint: .isDirectory)
        let graph = String(repeating: "0a", count: 16)
        try FileManager.default.createDirectory(at: bucket, withIntermediateDirectories: true)
        defer { try? FileManager.default.removeItem(at: root) }
        try Data().write(to: bucket.appending(path: ".lock"))
        try (Data("gso".utf8) + [1, 6] + Data(repeating: 7, count: 112))
            .write(to: bucket.appending(path: "\(graph)%2Fdevices%2Fv1%2Fdirectory"))

        let app = XCUIApplication()
        // instead of the Keychain
        app.launchEnvironment["SYNC_SECRETS_DIRECTORY"] = root.path
        func enter(_ text: String, in name: String) {
            app.textFields[name].tap()
            app.textFields[name].typeText(text)
        }
        func enterBucket(at endpoint: String) {
            app.launch()
            // the app opens the last graph again
            let join = app.buttons["Join a synced graph…"]
            if !join.waitForExistence(timeout: 5), app.buttons["folder"].exists { app.buttons["folder"].tap() }
            // below the graphs that are here
            for _ in 0..<10 where !(join.exists && join.isHittable) { app.swipeUp() }
            join.tap()
            enter(endpoint, in: "Endpoint")
            enter("b", in: "Bucket")
        }
        enterBucket(at: "https://localhost:1")
        try checkHidden("Secret access key", in: app)

        enterBucket(at: root.absoluteString)
        app.buttons["Continue"].firstMatch.tap()
        app.buttons[graph].firstMatch.tap()
        app.buttons["Join"].firstMatch.tap()
        try checkHidden("Key code", in: app)
        add(XCTAttachment(screenshot: app.screenshot()))
    }

    @MainActor private func checkHidden(_ name: String, in app: XCUIApplication) throws {
        let secret = "gk1-made-up"
        let field = app.secureTextFields[name]
        // a form has only the rows near those that show, so on a small screen or with large text this one can
        // be missing until someone scrolls to it
        let end = Date.now + 20
        while !field.waitForExistence(timeout: 2), Date.now < end {
            // not swipeUp, which moves nothing while the keyboard covers the lower part of the screen
            app.coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: 0.5))
                .press(forDuration: 0.05, thenDragTo: app.coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: 0.1)))
        }
        XCTAssertTrue(field.exists, "no secure field “\(name)” in \(app.debugDescription)")
        XCTAssertFalse(app.textFields[name].exists)
        func check(_ count: Int, _ how: String) {
            let value = field.value as? String ?? ""
            XCTAssertEqual(value.count, count, how)
            XCTAssertEqual(Set(value).count, 1, how)
            // the whole tree, with every label, value and identifier
            XCTAssertFalse(app.debugDescription.contains("made-up"), how)
        }
        field.tap()
        field.typeText(secret)
        check(secret.count, "typed")
        field.typeText(String(repeating: XCUIKeyboardKey.delete.rawValue, count: secret.count))
        UIPasteboard.general.string = secret
        field.press(forDuration: 1.2)
        app.menuItems["Paste"].tap()
        check(secret.count, "pasted")
        UIPasteboard.general.items = []
    }

    @MainActor func testLaunchPerformance() throws {
        if #available(macOS 10.15, iOS 13.0, tvOS 13.0, watchOS 7.0, *) {
            // This measures how long it takes to launch your application.
            measure(metrics: [XCTApplicationLaunchMetric()]) {
                XCUIApplication().launch()
            }
        }
    }
}
