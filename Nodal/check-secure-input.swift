// Checks by hand that nobody else gets what is entered in Nodal's fields for secrets on a Mac. Run it
// in a terminal beside the signed app (GraphKit/README.md, "By hand, with a signed build"):
//
//   swift check-secure-input.swift
//
// It uses a made-up code, and says only yes or no. It never prints what it reads from the app. The
// terminal needs the accessibility permission, which this doesn't ask for.

import AppKit
import ApplicationServices
import Carbon

let bundleID = "io.github.lehmacdj.view"
let code = "gk1-made-up-7391"
/// No dots and no label can have this part by chance.
let mark = "7391"
let fields = [
    "“Key code” in “Join a synced graph…”",
    "“Key code” in the sync settings of a graph that lacks its key",
    "“Secret access key”, in “Join a synced graph…” with an endpoint such as https://localhost:1",
]

func stop(_ text: String) -> Never {
    print(text)
    exit(1)
}

/// Lets the app and the system go on, and looks again every 50 ms.
/// - Returns: whether it held within a minute.
func wait(until condition: () -> Bool) -> Bool {
    let end = Date.now + 60
    while Date.now < end {
        if condition() { return true }
        RunLoop.current.run(until: .now + 0.05)
    }
    return false
}

func pause(_ seconds: Double) { RunLoop.current.run(until: .now + seconds) }

// MARK: What other programs can read

func value(_ element: AXUIElement, _ attribute: String) -> CFTypeRef? {
    var value: CFTypeRef?
    return AXUIElementCopyAttributeValue(element, attribute as CFString, &value) == .success ? value : nil
}

func text(_ value: CFTypeRef?) -> String? {
    (value as? String) ?? (value as? NSAttributedString)?.string
}

/// Whether the value, the selected text or any other text of the element has the made-up code.
func hasCode(_ element: AXUIElement) -> Bool {
    var names: CFArray?
    AXUIElementCopyAttributeNames(element, &names)
    var texts = (names as? [String] ?? []).map { text(value(element, $0)) }
    texts += [kAXValueAttribute, kAXSelectedTextAttribute].map { text(value(element, $0)) }
    var range = CFRange(location: 0, length: length(element) ?? 0)
    if let range = AXValueCreate(.cfRange, &range) {
        for name in [kAXStringForRangeParameterizedAttribute, kAXAttributedStringForRangeParameterizedAttribute] {
            var part: CFTypeRef?
            AXUIElementCopyParameterizedAttributeValue(element, name as CFString, range, &part)
            texts.append(text(part))
        }
    }
    return texts.contains { $0?.contains(mark) == true }
}

/// How many characters the field has, if that can be read.
func length(_ element: AXUIElement) -> Int? {
    text(value(element, kAXValueAttribute))?.count
        ?? (value(element, kAXNumberOfCharactersAttribute) as? Int)
}

func exists(_ element: AXUIElement) -> Bool {
    var role: CFTypeRef?
    return AXUIElementCopyAttributeValue(element, kAXRoleAttribute as CFString, &role) != .invalidUIElement
}

// MARK: The app

if !AXIsProcessTrusted() {
    stop("""
        This terminal hasn't the accessibility permission. Give it in System Settings > Privacy & \
        Security > Accessibility, start the terminal again, and take it away after the check.
        """)
}
guard let app = NSRunningApplication.runningApplications(withBundleIdentifier: bundleID).first else {
    stop("Nodal isn't running. Start the signed app first.")
}
let nodal = AXUIElementCreateApplication(app.processIdentifier)
AXUIElementSetMessagingTimeout(nodal, 2)

func isInFront() -> Bool { NSWorkspace.shared.frontmostApplication?.processIdentifier == app.processIdentifier }

func focused() -> AXUIElement? {
    guard isInFront(), let element = value(nodal, kAXFocusedUIElementAttribute),
        CFGetTypeID(element) == AXUIElementGetTypeID()
    else { return nil }
    return (element as! AXUIElement)
}

func focusedField() -> AXUIElement? {
    guard let element = focused(), text(value(element, kAXRoleAttribute)) == kAXTextFieldRole else { return nil }
    return element
}

// MARK: The checks

var isGood = true

func report(_ question: String, _ answer: Bool?, good: Bool) {
    let isRight = answer == good
    if !isRight { isGood = false }
    let word = answer.map { $0 ? "yes" : "no" } ?? "wasn't checked, since that didn't happen within a minute"
    print("    \(question): \(word)\(isRight ? "" : "   <- NOT GOOD")")
}

func isSecure(_ field: AXUIElement) -> Bool {
    text(value(field, kAXSubroleAttribute)) == kAXSecureTextFieldSubrole
}

/// Waits until a field for a secret has the focus.
/// - Parameter known: the field, once it is known.
/// - Returns: the field that has the focus then. If the system calls none a secure one, it is whichever
///   text field has the focus in the end.
func focus(_ instruction: String, _ known: AXUIElement? = nil) -> AXUIElement? {
    print("  \(instruction)")
    let isFocused = wait {
        focusedField().map { field in isSecure(field) || known.map { CFEqual($0, field) } ?? false } ?? false
    }
    if isFocused { pause(1) }
    return isFocused || known == nil ? focusedField() : nil
}

/// Watches the field while the user enters the code, and for 3 seconds more.
func enter(_ how: String, _ instruction: String, in field: AXUIElement) {
    print("  \(instruction)")
    var isSeen = false
    let isEmpty = wait {
        isSeen = isSeen || hasCode(field)
        return length(field) == 0
    }
    let isEntered = isEmpty && wait {
        isSeen = isSeen || hasCode(field)
        return (length(field) ?? 0) >= code.count
    }
    for _ in 0..<60 {
        isSeen = isSeen || hasCode(field)
        pause(0.05)
    }
    report("The value or the selected text has the code after \(how)", isEntered || isSeen ? isSeen : nil, good: false)
}

func check(_ name: String) {
    print("\n\(name): go to it in Nodal. Return begins, s and Return skips it.")
    if readLine()?.lowercased() == "s" { return }
    report("Secure input is on before", IsSecureEventInputEnabled(), good: false)
    guard let field = focus("Click into the field.") else {
        return report("The field has the focus", nil, good: true)
    }
    report("The system calls it a secure field", isSecure(field), good: true)
    report("Secure input is on with the focus", IsSecureEventInputEnabled(), good: true)
    enter("typing", "Empty the field if it isn't empty, type \(code) and press Command-A.", in: field)
    NSPasteboard.general.clearContents()
    NSPasteboard.general.setString(code, forType: .string)
    enter("pasting", "Press Delete, then Command-V, then Command-A (the code is in the clipboard).", in: field)
    NSPasteboard.general.clearContents()

    print("  Move the focus away in Nodal: click into another field, or press Tab.")
    let isLeft = wait { isInFront() && focused().map { !CFEqual($0, field) } ?? true }
    pause(1)
    report("Secure input is on after the focus has left", isLeft ? IsSecureEventInputEnabled() : nil, good: false)

    if focus("Click into the field again, wait two seconds, and then click into this terminal.", field) != nil {
        let isBehind = wait { !isInFront() }
        pause(1)
        report("Secure input is on with Nodal in the background",
            isBehind ? IsSecureEventInputEnabled() : nil, good: false)
    }
    if let last = focus("""
        Click into the field again, wait two seconds, and close the window with Command-W. (If a sheet \
        keeps it open, close that first.)
        """, field) {
        let isClosed = wait { !exists(last) }
        pause(1)
        report("Secure input is on after the window has closed",
            isClosed ? IsSecureEventInputEnabled() : nil, good: false)
    }
}

if IsSecureEventInputEnabled() {
    stop("""
        Another program has secure input on, so nothing can be checked. That can be a password field, or \
        “Secure Keyboard Entry” in the menu of the terminal.
        """)
}
for field in fields { check(field) }
print(isGood ? "\nAll that was checked is good." : "\nSomething isn't good, or wasn't checked.")
