# Setting up sync from `ge`: the service, credentials and recovery

Design draft. Nothing here is implemented; the repository is unchanged.

**In short.** Every user-facing setup action on a Mac becomes a `ge sync <command>`, which `ge` hands to the `graph-syncd` executable (one implementation, in Swift, shared with the app). Credentials move to the data protection keychain under one access group shared by Nodal (iOS and Mac Catalyst) and `graph-syncd`. For that, `graph-syncd` becomes an app-like bundle with its own provisioning profile, both when embedded in Nodal and when installed without it. `ge` never touches the Keychain. Rebuilding, re-seeding and joining a re-seeded remote get one shared procedure, which runs while it holds the graph's engine lock. Its entry points are `ge sync rebuild|reseed|join` and a Recovery section of the app's sync settings, on iOS and on the Mac. The service rereads its configuration and credentials when a Darwin notification tells it they changed. It no longer needs `launchctl kickstart`, so the Mac app can change the configuration too.

## 1. What exists today

Findings from the code (paths relative to the repository):

- `graph-syncd` is a bare command-line tool target (`productType = com.apple.product-type.tool`, no entitlements file). Nodal's Mac Catalyst build copies it to `Contents/MacOS/graph-syncd`, and its launch agent plist (`Nodal/Nodal/LaunchAgents/…plist`) runs it with `BundleProgram Contents/MacOS/graph-syncd`.
- `graph-syncd` stores credentials with `KeychainCredentialStore()`: no access group, so on macOS the item goes to the **file-based login keychain** (`Nodal/GraphKit/Sources/SyncService/Service.swift`, `Credentials.swift`).
- The app stores them with `KeychainCredentialStore.app`: no access group, `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly`. Under Mac Catalyst that is the **data protection keychain**, in the app's default group (its application identifier). The Mac build doesn't even show the credential fields (`SyncSettingsScreen` shows them only when `session.runsEngine`). Instead its footer tells the user to paste a `graph-syncd add-graph` command into a shell and run `set-credentials`.
- So today the Mac app and the service never share credentials. The spec's sentence "share the R2 credentials through one Keychain access group" describes no code.
- The spec says the app registers its agent on launch; the code registers it only from a "Register graph-syncd" button.
- The service reads its configuration and credentials once, when it starts. `add-graph`, `remove-graph` and `set-credentials` restart it with `launchctl kickstart -k`. With no graph configured it exits.
- The recovery operations exist only as library calls: `SyncEngine.rebuild()`, `GraphStore.reseed(at:)` and `GraphStore.joinReseeded(at:graphID:)`. The last two say "Stop the engine first; reopen the graph afterwards". A running engine can't follow a new graph id: `SyncEngine.layout` is a `let`, fixed from `store.graphID` when the engine is made (`SyncEngine.swift:148,262`). Engine-role transactions may write during maintenance; only client ones are refused (`GraphStore.swift:250`).
- Nodal's Catalyst build is not sandboxed. `Nodal.entitlements` has no `com.apple.security.app-sandbox`, and the project sets no `ENABLE_APP_SANDBOX`. That is how it reaches `~/Library/Application Support` and graph folders outside its container today.

## 2. What each program can do with the Keychain

Sources: [H] SDK headers (`MacOSX.sdk`, Security framework, Xcode 27 beta 6). [C] a compile check. [D] Apple documentation. [F] Apple DTS on the developer forums. [E] my experiment on a temporary keychain. Section 2.2 says exactly what each showed.

| Program | Data protection keychain | File-based (login) keychain |
|---|---|---|
| Mac Catalyst app, sandboxed or not (Nodal on a Mac) | Yes, and it is the only one. Its access groups come from entitlements authorized by its provisioning profile: `keychain-access-groups`, then the application identifier, then app groups [D: TN3137, "Sharing access to keychain items"]. The sandbox doesn't change this. | No. `SecItem` always targets the data protection keychain and ignores `kSecUseDataProtectionKeychain` [D: TN3137]. `SecKeychain*`, `SecAccess*` and `SecTrustedApplication*` are `API_UNAVAILABLE(macCatalyst)`, and `kSecAttrAccess` and `kSecUseKeychain` are `ios(NA)` [H], so they don't compile [C]. |
| Bare tool, embedded in the app or standalone (`graph-syncd` today) | No. Access groups need entitlements authorized by a provisioning profile, and a bare executable can't embed one [D: TN3137, "Signing a daemon with a restricted entitlement"; F: thread 786625, "the same basic logic applies to agents"]. An unauthorized claim of a validation-required entitlement clears the entitlements-validated flag, and the data protection keychain then refuses those entitlements [F: thread 721701]. | Yes. An item it creates is trusted to the creator only. Other programs can read its attributes, and can even overwrite its secret and account, but can't read the secret without a prompt [E]. The ACL names the creator by its designated requirement: the cdhash for ad-hoc code, so a rebuild loses access [E]. |
| App-like bundle with its own profile, embedded or standalone (proposed `graph-syncd.app`) | Yes, with any group in its `keychain-access-groups`, including one shared with Nodal [D: TN3137, "Sharing access…"; F: 786625]. Only in a user login context, which a launch agent and a Terminal session at the Mac's screen are; a launchd daemon is not [D: TN3137]. | Yes, as above. |
| Unsigned CLI (`ge`) | No. It has no entitlements and no profile. | Same as a bare tool. Its signature is the linker's ad-hoc one, so its designated requirement is its cdhash (verified on the current `ge` build), and every rebuild of `ge` loses access to what it stored [E]. When it creates an item it can name other programs that may read it (`SecAccessCreate` with a trusted list) [E]. Those names are pinned to designated requirements too. |

### 2.1 Consequences

- Under Mac Catalyst the app can only reach the data protection keychain, so a credential the Mac app sets is only shared with programs in a common access group. Those programs need a provisioning profile, and `graph-syncd` needs an app-like bundle to carry one. This holds for the copy embedded in the app as much as for a standalone one: entitlements are per process. TN3137 notes that even library code gets "the entitlements of the host process's main executable".
- `ge` can never write to the data protection keychain. It has to ask a program that can. On a Mac only engines read credentials (requirement 4), so `ge` asks the engine's own executable, `graph-syncd`, to store them.
- The alternative keeps everything in the file-based login keychain, owned by `graph-syncd`. It fails requirement 3 cheaply: the Catalyst app can't write there at all, so the Mac app would have to start `graph-syncd` as a subprocess to save credentials, while iOS saves them directly. The two platforms' save paths would then differ. Any program could overwrite the stored secret without a prompt [E]. Any copy of `graph-syncd` with a different designated requirement (an ad-hoc `swift build`, a differently signed copy) would raise a Keychain prompt from a background agent at login. TN3137 also calls the file-based keychain "on the road to deprecation" and says to "default to targeting the data protection keychain".

### 2.2 How I verified it

- **Headers [H].** `SecItem.h`: `kSecAttrAccessGroup` and `kSecAttrAccessible` apply on macOS only "if kSecAttrSynchronizable and/or kSecUseDataProtectionKeychain set". `kSecAttrAccess API_AVAILABLE(macos(10.7), ios(NA))` and `kSecUseKeychain … ios(NA)`. The `kSecAttrAccessGroup` doc gives the group list and the default group. `SecAccess.h`, `SecTrustedApplication.h` and `SecKeychainItem.h` mark their functions `API_UNAVAILABLE(ios, watchos, tvos, macCatalyst)`. `SecBase.h` gives the codes used below.
- **Compile check [C].** A C file using `SecKeychainOpen`, `SecAccessCreate`, `SecTrustedApplicationCreateFromPath`, `kSecAttrAccess`, `kSecUseKeychain`, `kSecUseDataProtectionKeychain` and `kSecAttrAccessGroup`:
  - `-target arm64-apple-macos26.0` compiles cleanly;
  - `-target arm64-apple-ios26.0-macabi` fails with "is unavailable: not available on macCatalyst" for the first five, and accepts the last two.
- **Apple documentation [D].** "TN3137: On Mac keychain APIs and implementations", "Sharing access to keychain items among a collection of apps", "Signing a daemon with a restricted entitlement", and the Service Management pages on `SMAppService.agent(plistName:)` and BundleProgram.
- **DTS forum posts [F].** Quinn on "App Groups: macOS vs iOS: Working Towards Harmony" (thread 721701) covers the entitlements-validated flag and the data protection keychain. Thread 786625 says an app-like wrapper "is the only way for your agent to use restricted entitlements".
- **Experiment [E].** All of it ran on a keychain made with `security create-keychain` in my scratch directory; the user search list was unchanged before and after. Every add named that keychain with `kSecUseKeychain`, and every query limited itself to it with `kSecMatchSearchList`. User interaction was turned off, so an access that would prompt failed instead. Two ad-hoc-signed probes, A and B, were built from one source with different cdhashes. Results:
  - A created an item. A read it (0). B read its attributes (0). B's read of the secret failed with -25293 (`errSecAuthFailed`). B's `SecItemUpdate` of the secret and of the account both succeeded (0), and A then read B's values. B's delete failed with -25244 (`errSecInvalidOwnerEdit`).
  - A created an item trusting A and B: B read the secret (0).
  - B rebuilt at the same path (new cdhash) failed to read it (-25293).
  - The keychain was deleted afterwards with `security delete-keychain`. The real login keychain and the data protection keychain were never queried.
- **Not verified** (each needs a provisioned build and the real data protection keychain, which the rules forbid me to touch):
  - that `graph-syncd.app` and Nodal, signed by team YJTZ9H869C with one shared group, read each other's item with no prompt;
  - that `SMAppService` runs an agent whose `BundleProgram` points into a nested `Contents/Helpers/graph-syncd.app`;
  - what `SecItem` returns when `ge sync set-credentials` runs over SSH with nobody logged in at the Mac's screen. I expect -25308 (`errSecInteractionNotAllowed`) or -25291 (`errSecNotAvailable`).

  Section 9 lists a manual test for each.

## 3. The model

Concepts the user deals with:

- **The service**: `graph-syncd`, run by launchd under the label `io.github.lehmacdj.graph-syncd`. Either the Nodal app registers its embedded copy, or `ge sync install` installs one without the app; never both.
- **Credentials**: one access key id and secret per device, used by every graph whose endpoint needs them.
- **A graph's remote**: endpoint, bucket, region and prefix, per graph, in the service's configuration.
- **A graph's identity**: graph id and device id, in its database.

Rules the design keeps:

1. **Every user-facing setup action on a Mac is `ge sync <command>` or the app.** `graph-syncd`'s command line is the same language under another name; users aren't pointed at it.
2. **One implementation.** The setup logic (configuration, Keychain, launchd, recovery) lives in GraphKit's `SyncService` module. The app calls it as a library, and `ge sync` runs `graph-syncd`, which calls it.
3. **Only engines read secrets.** Programs that set credentials (`ge` through `graph-syncd`, the app on a Mac) may read the account (the access key id) to show it, never the secret.
4. **Configuration is state the service reconciles.** Whoever changes the configuration or the credentials posts `io.github.lehmacdj.graph-syncd.configuration-changed`. The service rereads both and starts and stops engines to match; it also reads them when it starts. This mirrors `io.github.lehmacdj.graph.changed` for databases, and nothing is lost if a notification is missed.
5. **A recovery step runs as the engine.** Rebuild, re-seed and join change what the engine works on, so the program that makes the change holds the graph's engine lock (`sync.lock`) while it does. A host first lets go of the graph: the service by pausing it, the iOS app by stopping its engine. The engine then finishes the work as it finishes interrupted maintenance today.

## 4. Commands

### 4.1 `ge sync`

`ge sync <command> [arguments]` replaces `ge` with the `graph-syncd` executable before anything else runs (`executeFile`, with `argv[0]` set to `ge sync`). That executable's parser defines the commands. The working directory, environment, standard streams and exit status are those of the `ge` process. `graph-syncd` names itself after `argv[0]` in its usage and errors, so messages read `ge sync: …`, and its hints name `ge sync` commands.

A graph directory called `sync` in the working directory must now be written `./sync`. That is the one compatibility cost; see question Q1.

`ge` finds the executable this way:

1. `$GRAPH_SYNCD`, if set (tests, and running a build directly).
2. `ge sync install <bundle>` uses `<bundle>/Contents/MacOS/graph-syncd`.
3. Otherwise, the program the service runs: the symbolic link `~/Library/Application Support/graph-syncd/program` (next to `config.json`). `ge sync install` points it at the standalone copy, and the app points it at its embedded copy when it registers that. `ge` resolves the link before running the target, so the target runs from inside its bundle.

If none is there:

```
$ ge sync status
ge sync: the sync service, graph-syncd, isn't installed on this Mac (sync-service-not-found): open the Nodal app and turn syncing on in a graph's sync settings, or install it without the app with ge sync install <path of graph-syncd.app>
[exit code 1]
```

A link whose target is gone gives the same error, naming the missing path (`sync-service-not-found`).

`ge --help` gets one line: `ge sync <command> sets up syncing on this Mac; ge sync help lists the commands.`

### 4.2 The commands

The general options `--config <file>`, `--launch-agents-dir <dir>` and `--no-launchctl` stay, for tests, and are not shown in `help`. Errors keep today's form: a readable sentence with a code in parentheses, and the raw `OSStatus` for Keychain errors.

**`ge sync install <path of graph-syncd.app>`**

Writes `~/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist`, with `ProgramArguments` = `[<bundle>/Contents/MacOS/graph-syncd, run]`. Points the `program` link at that executable and loads the agent with `launchctl bootstrap gui/<uid>`. Installing again replaces an earlier standalone install, for example after a rebuild. The bundle is used where it is (Q8).

It refuses while the app's agent is loaded, which shows as the label loaded with no standalone plist present. The two would share the label:

```
$ ge sync install ~/Applications/graph-syncd.app
ge sync: the Nodal app runs the sync service on this Mac already (sync-service-in-app); to install it without the app, turn it off in the app's sync settings or in System Settings › General › Login Items first
[exit code 1]
```

**`ge sync uninstall`**

Unloads the standalone agent and removes its plist and the `program` link. If only the app's agent runs, it refuses with `sync-service-in-app` and says where to turn it off. Credentials and configuration are kept.

**`ge sync set-credentials [--access-key-id <id>]`**

On a terminal it asks for the access key id (unless given) and then the secret, without echo. Otherwise it needs `--access-key-id` and reads the secret from standard input. It stores both in the shared Keychain group (section 5), posts `configuration-changed`, and prints `Stored the credentials for <id> in the Keychain`.

Readable errors, using the `SecBase.h` constants:

- `errSecMissingEntitlement` (-34018): `this graph-syncd isn't signed with the Keychain group that the sync service uses (keychain-group-missing, OSStatus -34018): use the graph-syncd.app that Xcode builds, with its provisioning profile`.
- `errSecInteractionNotAllowed` (-25308) and `errSecNotAvailable` (-25291): `the Keychain of this Mac isn't available (keychain-not-available, OSStatus …): log in at the Mac's screen first`.
- Any other status: `can't store the credentials in the Keychain: <SecCopyErrorMessageString> (keychain-error, OSStatus <n>)`.

**`ge sync add <dir> [--endpoint <url> --bucket <name> --prefix <prefix> [--region <region>]]`**

Syncs the SQLite graph at `<dir>`:

- switches it to synced if it is local (seed operations, as today);
- writes or replaces its configuration entry, unpausing it;
- posts `configuration-changed`;
- prints the graph id and how other devices join it.

The remote options are required unless the graph is configured already; `add` without them is how a paused graph is resumed. When the endpoint needs credentials and none are stored, it asks for them on a terminal, as `set-credentials` does, and otherwise warns `no-credentials`. Refusals:

- a graph of node files: `not-a-sqlite-graph`, with the `ge --import-node-files` hint;
- nothing at `<dir>`: `no-graph-directory`, pointing at `ge --new --sqlite` and `ge sync join`;
- a folder macOS protects from background programs: warns as today.

```
$ ge sync add ~/Graphs/main --endpoint https://0123abcd.r2.cloudflarestorage.com --bucket graphs --prefix main
Switched /Users/devin/Graphs/main from local to synced
No object storage credentials are stored on this Mac yet.
Access key id: 3c1f…
Secret access key:
Stored the credentials for 3c1f… in the Keychain
Syncing /Users/devin/Graphs/main (graph 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60) with https://0123abcd.r2.cloudflarestorage.com bucket graphs prefix main
On another device: ge sync join <dir> 5e0c1f2a9b3d4c6e8f7a1b2c3d4e5f60 --endpoint … --bucket graphs --prefix main
```

**`ge sync remove <dir>`**

Removes the entry and posts `configuration-changed`. The service flushes and stops that engine. The graph stays synced, and `ge` warns when opening it that its changes aren't uploaded.

**`ge sync join <dir> <graph id> [--endpoint … --bucket … --prefix … [--region …]] [--merge]`**

Makes `<dir>` a device of the graph with that id. Before changing anything it lists `<prefix>/<graph id>/ops/v1/` and refuses if nothing is there:

```
ge sync: graph 5e0c… has nothing at https://… bucket graphs prefix main (graph-not-found): check the id (ge sync status on a device that syncs it shows it)
```

This keeps a mistyped id from moving a graph to an empty remote. Then:

- `<dir>` missing or empty: creates it as a new, empty synced store with that graph id. This is today's `add-graph --join`. Remote options are required.
- `<dir>` a synced graph: joins a re-seeded remote (spec, Re-seeding a lost remote, steps 1 to 5), through the recovery procedure (4.4). The remote options default to its configured remote; give them when the re-seed went to another bucket. The graph's facts that the new remote lacks are added; data that differs is reported in a `join conflict` notice.
- `<dir>` a local graph: see Q3. Recommended: merge it in the same way, under the same rule. Example: the same node files imported on two Macs, then joined, give one graph with nothing duplicated.
- `--merge` is required whenever `<dir>` already holds a graph, since merging into another graph can't be undone (`merge-needed`).

It waits until the join has merged, printing progress (4.4), then prints any notices it left.

**`ge sync rebuild <dir>`**

A synced, configured graph. It checks that the remote can be listed, then runs the recovery procedure with `beginRebuild`. It waits until the service has downloaded everything again and cleared the maintenance. The device's own operations that aren't uploaded are kept (spec, Rebuilding).

**`ge sync reseed <dir> [--endpoint … --bucket … --prefix … [--region …]]`**

A synced, configured graph. It runs the recovery procedure with `reseed`: a new graph id, a new device id, and seed operations for every live fact. With remote options, the entry gets the new remote in the same step, for when the bucket itself was lost. It waits until every seed operation is uploaded, and only then prints the new id:

```
$ ge sync reseed ~/Graphs/main
Re-seeding /Users/devin/Graphs/main under a new graph id; history before now is not kept
Waiting for the sync service to stop syncing /Users/devin/Graphs/main…
Uploading: 3 of 12 operations…
Re-seeded /Users/devin/Graphs/main as graph 9a8b7c6d5e4f30211203f4e5d6c7b8a9
On each other device: ge sync join --merge <dir> 9a8b7c6d5e4f30211203f4e5d6c7b8a9
```

It works whatever state the old remote is in, so it is also how a graph moves to another provider, losing its history. If interrupted after the local step, the upload goes on in the service, and `ge sync status` shows the id with its pending count. The spec's rule is to give the id out only once nothing is pending.

**`ge sync status [<dir>]`**

Today's output, plus three lines at the top:

- the service: `installed by the Nodal app`, `installed separately at <path>`, or `not installed`, and whether launchd has it loaded;
- the credentials: `stored for <access key id>`, read from attributes only, or `none (ge sync set-credentials stores them)`;
- the configuration file.

A paused graph says `paused by a recovery that didn't finish; ge sync add <dir> resumes it`. With `<dir>` it shows that graph only, also when it isn't configured.

**`ge sync dismiss <dir>`**

As today: deletes the notices.

**Kept for launchd and tests only**

`graph-syncd run` and `print-plist` keep their names and are not in `ge sync help`.

`ge`'s own warnings change their hints. The notices hint becomes `ge sync dismiss <dir> dismisses the notes of the sync service`. `sync-service-not-running` gains `; ge sync status says why`. In particular, a service that can't start a graph's engine because no credentials are stored records nothing in the database, since it doesn't hold the lock.

### 4.3 The service (`graph-syncd run`)

- It registers for `io.github.lehmacdj.graph-syncd.configuration-changed` before it first reads the configuration and credentials, so that a change made in between isn't missed.
- On the notification it rereads both, coalescing bursts:
  - stops (flushing) the engines of entries that are gone, paused or changed;
  - starts engines for new, changed or unpaused entries, each waiting for its lock as today;
  - restarts the engines whose endpoint needs credentials when the credentials changed.
- It stays running with nothing configured, waiting for the notification, instead of exiting. Otherwise adding the first graph would need `launchctl`.
- Commands no longer run `launchctl kickstart -k`; launchd is used only by `install` and `uninstall`.
- A configuration entry gains an optional `"paused": true`. Older files read as not paused.

### 4.4 Recovery: one procedure, two hosts

A function in `SyncService`, used by `graph-syncd`'s three commands, by the Mac app and by the iOS app:

1. **Check.** The graph is SQLite and synced (or, for `join`, as in 4.2). No maintenance is in progress: a rebuild started during a join would orphan `join_saved_state`, so the step runs with the client check (`graph-in-maintenance`). The remote can be listed with the stored credentials. For `join`, the new graph id has segments.
2. **The host lets go of the graph.**
   - Service host (Mac: `graph-syncd` run by `ge`, or the Mac app): set `paused` on the entry, save, post `configuration-changed`.
   - App host (iOS): `session.stopEngine()`.
3. **Take the engine lock exclusively.** Wait up to 60 s while the service flushes and stops that engine (`Waiting for the sync service to stop syncing <dir>…`). On timeout: resume (step 5) and fail `sync-service-busy`.
4. **The step**, one transaction, GraphKit's existing functions:
   - rebuild: `beginRebuild`;
   - re-seed: `reseed`, plus the new remote, if any, into the entry;
   - join: `create(mode: .synced, graphID:)` or `beginJoining`.
5. **Resume.**
   - Service host: clear `paused`, save, post, then release the lock. The service is already waiting for that lock and takes it over.
   - App host: release the lock, reopen the graph's session (the graph id may have changed), start its engine.
6. **Wait for the outcome**, watching the database as `ge` waits for blobs (change notification, then `data_version`):
   - rebuild and join: until `meta.maintenance` is clear;
   - re-seed: until `uploaded_seq` reaches the last seed seq.

   If no engine is running (`EngineLock.isHeld` is false after the hand-over time), it says the work finishes when the sync service runs (`sync-service-not-running`) and stops waiting with status 0. Interrupting stops only the waiting.

Nothing in GraphKit's engine changes. The engine already finishes `rebuilding` and joining maintenance when it starts, and it starts afresh after step 5, so it never sees an identity change made under it. A crash between steps 2 and 5 leaves the entry paused. The database step either committed, and the engine finishes it once resumed, or it didn't. `ge sync status` says how to resume.

### 4.5 The app

`SyncSettingsScreen` becomes one screen on both platforms. Its sections:

- **Graph**: as today.
- **Object storage**: endpoint, bucket, region, prefix, split out of `ObjectStorageFields`. On iOS they are saved in user defaults, as today. On a Mac they are the graph's entry in the service's configuration, through the same `SyncService` function `ge sync add` uses. On a Mac, "Enable sync" therefore adds the graph to the service. The shell-command footer goes.
- **Credentials**: the same `CredentialFields` on both. It shows "Not set: enter the access key id and secret of your bucket" when none are stored, and "Saved on this device for <id>; leave empty to keep them" otherwise. It saves through `KeychainCredentialStore.shared` (section 5). Afterwards iOS restarts its own engine (as now), and the Mac posts `configuration-changed`. The Mac reads only the account attribute.
- **Sync service** (Mac only): running or not, and how it is installed. "Turn on" registers the embedded agent (spec: on launch too), unless it is installed separately. "Turn off" unregisters it. Registering points the `program` link at the embedded `graph-syncd`; turning off removes the link if it points into the app.
- **Status** and **Notices**: as today.
- **Recovery** (synced graphs), with a confirmation for each that says what it does:
  - "Rebuild from the remote";
  - "Re-seed a lost remote", with optional new object storage fields; shows the new graph id with a copy button once uploaded;
  - "Join a re-seeded remote", with a field for the graph id.

  Each runs 4.4, with the app host on iOS and the service host on a Mac.

## 5. Credentials on each platform

One generic password item:

| Field | Value |
|---|---|
| `kSecUseDataProtectionKeychain` | `true` (ignored on iOS and Mac Catalyst; needed by `graph-syncd.app` on macOS) |
| `kSecAttrAccessGroup` | `$(AppIdentifierPrefix)io.github.lehmacdj.graph`, i.e. `YJTZ9H869C.io.github.lehmacdj.graph` |
| `kSecAttrService` | `io.github.lehmacdj.graph-syncd` (as today) |
| `kSecAttrAccount` | the access key id |
| `kSecValueData` | the secret, UTF-8 |
| `kSecAttrAccessible` | `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly` on every platform: readable by a launch agent or a background refresh after the first unlock, and never carried to another device by backup or migration |

Entitlements: `keychain-access-groups = [$(AppIdentifierPrefix)io.github.lehmacdj.graph]` in `Nodal.entitlements`, which serves both the iOS and Catalyst builds, and in a new `graph-syncd.entitlements`. Xcode's Keychain Sharing capability adds them and puts the group into each target's provisioning profile.

| Platform | Who writes | Who reads the secret | Why it works |
|---|---|---|---|
| iOS | the app | the app's embedded engine | Same process; the group is the app's own entitlement. |
| Mac, with the app | the app (Catalyst, data protection keychain only); `ge` via `graph-syncd set-credentials` | `graph-syncd.app` embedded at `Nodal.app/Contents/Helpers/graph-syncd.app` | Both are signed by YJTZ9H869C with profiles that authorize the same group [D: "Sharing access…": "each application must have a common group listed in its keychain-access-groups entitlement"]. |
| Mac, standalone | `ge` via `graph-syncd set-credentials` | the same `graph-syncd.app`, installed with `ge sync install` | Same bundle id and group; the program that writes is the one that reads. |

`graph-syncd` must therefore be an app-like bundle with its own App ID `io.github.lehmacdj.graph-syncd`. Per "Signing a daemon with a restricted entitlement": an app target with its UI content removed, no App Sandbox, Hardened Runtime on, and `embedded.provisionprofile`. Its executable sits at `Contents/MacOS/graph-syncd`. The app embeds the whole bundle at `Contents/Helpers/graph-syncd.app`, and the embedded plist's `BundleProgram` becomes `Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`.

Costs:

- The service can't be built with `swift build` and still reach the Keychain. Tests use `InMemoryCredentialStore` and `file:` endpoints, as they do now.
- Development profiles name the Macs they run on and expire, as Nodal's already do (it has iCloud entitlements).
- A copy for other Macs needs a Developer ID profile.

`ge` stays unsigned and never calls Security. That suits requirement 4: on a Mac only `graph-syncd` reads the secret, and the Mac app and `ge` set it.

## 6. Spec changes (proposed text for `docs/storage-sync.md`)

**Processes on one device, table rows:**

| Process | Role |
|---|---|
| `graph-syncd` (macOS) | engine; waits for the lock; the only program on a Mac that reads the credentials |
| Nodal on a Mac (Mac Catalyst build) | client only; it never runs an engine. It sets the credentials and the service's configuration, and reports when the service is not running |
| CLI | client only; it never reads credentials. `ge sync` runs `graph-syncd` to set up syncing |

**Installing the service** (replaces the three bullets and the credentials paragraph after them):

> **Installing the service.** `graph-syncd` is an app-like bundle, `graph-syncd.app`, so that it can carry a provisioning profile: the data protection keychain honours the keychain access group that it shares with the app only when a profile authorizes it. It comes with the app and can also be installed without it:
>
> - The Mac Catalyst build of Nodal embeds `graph-syncd.app` at `Contents/Helpers/graph-syncd.app` and its LaunchAgent plist at `Contents/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` (with `BundleProgram` `Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd`). The app registers it on launch with `SMAppService.agent(plistName:)`, and macOS asks the user to allow it under Login Items. `SMAppService` is available on macOS and Mac Catalyst but not on iOS, which is why the Mac build is Catalyst rather than the iPad build running on the Mac. The iOS build does not contain the agent.
> - Standalone, `ge sync install <path of graph-syncd.app>` writes `~/Library/LaunchAgents/io.github.lehmacdj.graph-syncd.plist` pointing at the bundle's executable where it is and loads it with `launchctl bootstrap gui/<uid>`; `ge sync uninstall` reverses it.
> - Both use the launchd label `io.github.lehmacdj.graph-syncd`. The app does not register its embedded agent when the standalone plist exists, and `ge sync install` refuses while the app's agent is loaded; the engine lock keeps two running copies from both syncing one database regardless.
> - Whichever installs the service points the symbolic link `~/Library/Application Support/graph-syncd/program` at the executable that launchd runs; `ge sync` runs that executable for every command.
>
> **Credentials.** The access key id and secret are one generic password item in the data protection keychain (`kSecUseDataProtectionKeychain`), in the access group `<team id>.io.github.lehmacdj.graph`, with service `io.github.lehmacdj.graph-syncd`, the access key id as the account and the secret as the data, accessible after first unlock on this device only. Nodal (iOS and Mac Catalyst) and `graph-syncd.app` list the group in their `keychain-access-groups` entitlement, authorized by their provisioning profiles; the group is the only way to share an item between them, since a Mac Catalyst app can use no other keychain. Only engines read the secret: on iOS the app's engine, on a Mac `graph-syncd`. The Mac app writes the item and reads only its account, to show it. `ge` is unsigned and cannot use the data protection keychain, so `ge sync set-credentials` runs `graph-syncd`, which stores them. On iOS the graph directory is in the app's own Application Support, never in iCloud Drive.

**Re-seeding a lost remote**, new paragraph after "Every other device then joins…" list:

> **Running a recovery.** Rebuilding, re-seeding and joining change what an engine works on (its tables, or its graph id and with it the remote prefix), so the program that runs one holds the graph's engine lock for its local step, as an engine would, and the engine that runs afterwards finishes the work as it finishes interrupted maintenance. A host first lets go of the graph: `graph-syncd` stops syncing a graph whose configuration entry is paused, and the iOS app stops its embedded engine. The local step refuses while other maintenance is in progress. The entry points are `ge sync rebuild <dir>`, `ge sync reseed <dir>` and `ge sync join --merge <dir> <graph id>` on a Mac, and the Recovery section of a graph's sync settings in the app on iOS and on a Mac. Each checks first that the remote can be listed (for a join, that the new graph id has segments), and waits for the outcome: a re-seed shows the new graph id only once every seed operation is uploaded.

**Sync configuration** (replaces the section):

> The sync service keeps its configuration outside the graph: a list of graph directories, each with an endpoint URL, bucket, region (`auto` for R2), prefix, and whether it is paused (by a recovery in progress). Credentials (access key id and secret) are in the Keychain (see Installing the service). Only engines read credentials. The CLI and the app on a Mac never run an engine: in synced mode they write the database and blobs, notify the service, and request blobs from it.
>
> `graph-syncd` keeps the list in `~/Library/Application Support/graph-syncd/config.json`. It reads the list and the credentials when it starts and again whenever the Darwin notification `io.github.lehmacdj.graph-syncd.configuration-changed` is posted, which every program that changes either posts after the change; it registers for the notification before it first reads them. It then starts and stops engines to match: an entry that is gone, paused or changed stops its engine (flushing it first), and a new or changed one starts an engine, which waits for the graph's lock. It keeps running when nothing is configured. On a Mac the commands are `ge sync add`, `remove`, `join`, `set-credentials`, `status`, `dismiss`, `install`, `uninstall`, `rebuild` and `reseed`; the app's sync settings do the same. Adding a graph is also how a graph becomes synced: `ge sync add` switches a local graph to synced (see Modes), and `ge sync join` creates the directory as a new device of an existing graph (an empty synced store with that graph id, which downloads everything) or merges a graph already there into it (as a join of a re-seeded remote). `ge sync status` shows how the service is installed, whose credentials are stored, and each graph's id, whether its engine is running, the own operations not yet uploaded, deferred and invalid operations, the clock offset and the last error. An endpoint may also be a `file:` URL of a local directory holding buckets, with the same semantics as object storage; tests use it to sync processes on one machine without a network.

**Command-line behavior** (replaces the bullets):

> - `ge <dir>` opens a SQLite graph when `<dir>/graph.sqlite3` exists.
> - Creating and importing: `ge --new --sqlite <dir>` creates an empty SQLite graph in local mode; `ge --import-node-files <src.g> <dir>` creates a SQLite graph containing the node-file graph `<src.g>` (its edges, nodes and data).
> - Each command is one transaction (the scope the CLI already uses for one command) and, in synced mode, one operation.
> - `ge sync <command>` runs the `graph-syncd` executable with the command, for everything about syncing on a Mac (see Sync configuration); a graph directory named `sync` is written `./sync`.
> - `fsck` and `fix` concern damage between node files, which cannot occur in a SQLite graph; on a SQLite graph they say so.

**Implementation plan**, item 5 becomes:

> 5. `graph-syncd`: macOS launchd agent in `Nodal.xcodeproj`, built as an app-like bundle with its own provisioning profile and the shared keychain access group, using `GraphKit`; `ge sync` commands; then the Mac Catalyst destination for Nodal, embedding the bundle and registering the agent with `SMAppService`.

Also:

- the second sentence of Discovery's "The engine double-checks" paragraph ("re-seeding is the recovery") gains "(`ge sync reseed`)";
- `docs/storage-sync-decisions.md` gets a "Setup and recovery" entry recording the owner's answers to section 10.

## 7. Changes to `cli/docs/sqlite-graphs.md`

- The introduction says `ge` sets up syncing through `ge sync`, which runs `graph-syncd`, and still never talks to object storage or reads credentials.
- "Synced graphs":
  - the `--enable-sync` bullet is replaced by a short `ge sync` bullet, pointing at the spec for the commands (if Q2 makes `--enable-sync` internal);
  - the warnings bullet names `ge sync dismiss <dir>`.
- "The code" gains `Executable.GraphEditor.SyncCommand`: the lookup of `graph-syncd` and the `executeFile`.
- "Tests" gains the `ge sync` tests (section 9).

## 8. Migration

| Today | Proposed |
|---|---|
| `graph-syncd add-graph <dir> --endpoint … --bucket … --prefix … [--region …]` | `ge sync add <dir> …` (same options) |
| `graph-syncd add-graph <dir> … --join <id>` | `ge sync join <dir> <id> …` |
| `graph-syncd remove-graph <dir>` | `ge sync remove <dir>` |
| `graph-syncd set-credentials --access-key-id <id>` | `ge sync set-credentials [--access-key-id <id>]` |
| `graph-syncd status` | `ge sync status [<dir>]` |
| `graph-syncd dismiss <dir>` | `ge sync dismiss <dir>` |
| `graph-syncd install` / `uninstall` | `ge sync install <graph-syncd.app>` / `ge sync uninstall` |
| `graph-syncd run`, `print-plist` | unchanged, not shown in help |
| `ge --enable-sync` | `ge sync add` (Q2: kept as an internal option for tests and fixtures) |
| (none) | `ge sync rebuild`, `reseed`, `join --merge`; the app's Recovery section |

`graph-syncd`'s command names change with `ge sync`'s, since one parser serves both, and the old names are dropped. Only the owner, the end-to-end script and tests use them, and nothing is released yet.

**Data.**

- `config.json` is read as before; `paused` is optional.
- Credentials don't carry over:
  - on a Mac the old item is in the login keychain, which the new `graph-syncd.app` doesn't read;
  - on iOS it is in the app's default group, not the shared one.

  Recommended: enter them once again (`ge sync set-credentials`, or the app's Credentials section) and delete the old login keychain item in Keychain Access. That leaves no migration code behind (Q6).
- The standalone service is installed again from the new bundle: `ge sync uninstall` with the old build, which still understands it as `graph-syncd uninstall`, then `ge sync install`.

**Code, in the order the tests can be written first:**

1. `SyncService`:
   - the parser renames, `argv[0]` naming, and hints naming `ge sync`;
   - `paused` in `GraphConfiguration`;
   - `configuration-changed` posted by every writer, replacing `restartService()`;
   - `ServiceRunner` reloading and staying up;
   - `KeychainCredentialStore.shared` with the group, plus readable `OSStatus` mapping;
   - status lines; the `program` link;
   - the `join` remote check;
   - the recovery procedure with a host protocol.
2. Xcode:
   - `graph-syncd` becomes an app target (macOS) with `graph-syncd.entitlements`, Keychain Sharing, Hardened Runtime and no sandbox;
   - Nodal gains Keychain Sharing, and embeds the bundle in `Contents/Helpers` (Catalyst only);
   - the embedded plist's `BundleProgram` and `LaunchAgentPlistTests` change.
3. Nodal:
   - the shared `SyncSettingsScreen` sections, with `CredentialFields` and `RemoteFields`;
   - `SyncServiceAgent` writes the `program` link and offers Turn off;
   - the iOS session reopens after a recovery.
4. `ge`:
   - `ge sync` dispatch before `execParser`, in a small module;
   - the help line and the warning hints;
   - `--enable-sync` made `internal` (Q2).
5. `scripts/sync-e2e.sh`: `GRAPH_SYNCD` points into the built bundle, and every call goes through `ge sync`. Its configuration stays in its own scratch directory (`--config`), and it never installs an agent.
6. Docs: the spec (section 6), `cli/docs/sqlite-graphs.md` (section 7), `Nodal/GraphKit/README.md`, `docs/storage-sync-vectors/fixtures/README.md`.

## 9. Tests (each written to fail first)

- **`SyncServiceTests`:**
  - parsing of each renamed command and its options, and usage under the name `ge sync` (from `argv[0]`);
  - `add` without remote options resumes a paused entry, and fails `needs --endpoint` for an unknown graph;
  - `set-credentials` posts the notification (observed with `DarwinNotification` in the test);
  - a `ServiceRunner` given a configuration change while running stops the removed graph's engine (its lock becomes free) and starts the added one's;
  - a credentials change restarts an engine whose endpoint needs them;
  - the runner stays up with nothing configured;
  - `status` shows the credentials line and a paused graph;
  - the `OSStatus` mapping for -34018, -25308, -25291 and another code;
  - `join` refuses `graph-not-found` against an empty `InMemoryObjectStore`, and requires `--merge` for a directory holding a graph;
  - `install` refuses when the label is loaded with no standalone plist (fake `Launchctl`).
- **Recovery** (`SyncServiceTests` with `InMemoryObjectStore` and two stores):
  - a rebuild through the service host while a runner syncs the graph ends with the same tables and the own unuploaded operations kept;
  - a re-seed prints the id only after the fake remote holds every seed segment;
  - a join merges and leaves the `join conflict` notice;
  - a recovery refused during maintenance changes nothing;
  - a recovery killed after step 2 leaves the entry paused, and `add` resumes it;
  - the 60 s wait times out against a lock held by the test (`sync-service-busy`), and unpauses.
- **`ge`** (`GoldenSpec`, outside the sandbox):
  - `ge sync status` runs `$GRAPH_SYNCD` with `argv[0]` `ge sync` and the arguments (a stub script that prints them);
  - `ge sync` without `GRAPH_SYNCD` and with no `program` link fails `sync-service-not-found`;
  - a dangling link names its path;
  - `ge ./sync` still opens a graph called `sync`;
  - the notices hint names `ge sync dismiss`.
- **Nodal:**
  - `LaunchAgentPlistTests` with the new `BundleProgram`;
  - the iOS recovery path through the app host (engine stopped, session reopened with the new graph id).
- **End to end** (`scripts/sync-e2e.sh`): today's steps through `ge sync`, plus a rebuild, a re-seed into a second `file:` bucket followed by the other device's `join --merge`, and a check that a fact only the joining device had survives.
- **Manual, by the owner** (needs the real Keychain and a provisioned build; agents must not):
  - with Nodal built for Mac and its agent registered, save credentials in the Mac app, then check `ge sync status` shows the id and the service syncs an `https:` remote;
  - `ge sync set-credentials` on a Mac where Nodal is installed, then the Mac app shows "Saved … for <id>";
  - the same with a standalone `graph-syncd.app` and no app;
  - `ge sync set-credentials` over SSH with no one logged in at the screen gives `keychain-not-available`;
  - no Keychain prompt appears at any step, including after rebuilding `graph-syncd.app`.

## 10. Open questions for the owner

**Q1. The shape of `ge`'s sync commands.**

- `ge sync <command>` (recommended): a namespace that reads naturally and maps one to one onto `graph-syncd`'s parser, so the language is defined once. Cost: `ge sync` no longer opens a graph directory named `sync` (write `./sync`).
- Options on `ge`'s command line (`ge --sync-add <dir> --endpoint …`): no new namespace, but `ge` would have to parse every sync option itself, duplicating `graph-syncd`'s parser, and machine-wide actions (`install`, `set-credentials`) would make the graph directory optional for some options.

**Q2. `ge --enable-sync`.**

- Make it internal (recommended): `ge sync add` is the one way users sync a graph, and it also configures the service, so `ge` never leaves a synced graph that nothing uploads. The Haskell switch stays for tests and for `docs/storage-sync-vectors/fixtures/generate-ge.sh`, which need `ge` to write synced databases without Swift.
- Keep it public: a scriptable switch that needs no service, but two user-facing ways to sync, one of which leaves the service unconfigured.

**Q3. `ge sync join --merge` of a local graph.**

- Allow (recommended): one rule ("join makes `<dir>` a device of that graph, keeping what it holds") for new, synced and local graphs. The typical use is the same node files imported on two Macs, then joined. GraphKit's `beginJoining` would accept a local graph and switch it in the same transaction.
- Refuse (`local-graph`, pointing at `ge sync add`): a smaller first version, at the cost of one exception in the rule, and a user with two imports has to pick one and lose the other's differences.

**Q4. How a Mac host lets go of a graph for a recovery.**

- Pause its configuration entry (recommended): needs the service to reload its configuration on a notification, which section 4.3 also uses so that the Mac app can save credentials and settings without running `launchctl`. Other graphs keep syncing. A crash leaves a visible paused entry that `ge sync add` resumes.
- Stop the whole service (`launchctl kill TERM`, then `kickstart`): no new configuration field and no reload, but every graph stops syncing meanwhile, the Mac app would have to run `launchctl` itself, and a crash leaves the service stopped.

**Q5. The Mac app's share of the settings screen.**

- The whole screen (recommended): credentials, object storage (writing the service's configuration), Recovery. Mac and iOS show the same screen, and the shell-command footer goes.
- Credentials only, the minimum requirement 3 asks for: less work now, but the Mac keeps telling users to go to a terminal to add a graph.

**Q6. Credentials stored before the change.**

- Enter them again (recommended): no code.
- Migrate: `graph-syncd` copies the login keychain item into the shared group on first start (no prompt only if its designated requirement still matches the creator's), and the iOS app moves its item from its default group. This is code kept for a one-time move on the owner's own devices.

**Q7. Whether `rebuild`, `join` and `reseed` wait.**

- Wait with progress (recommended): the user learns the outcome, and the re-seed must wait anyway before it may show the id. Interrupting stops only the waiting.
- Return after the local step: quicker to script, but the user then polls `ge sync status`.

**Q8. Where the standalone bundle lives.**

- In place (recommended): `ge sync install <bundle>` points the agent at the bundle where it is. A rebuild in place takes effect at the next service restart, and deleting the build directory breaks the agent (shown by `ge sync status`).
- Copied to `~/Library/Application Support/graph-syncd/graph-syncd.app`: robust against cleaning builds, but every update needs `install` again.

**Q9. The cost of the data protection keychain itself.**

- Accept (recommended): `graph-syncd` needs its own App ID and provisioning profile (Mac-bound development profiles that expire, as Nodal's do; a Developer ID profile for other Macs) and can no longer reach the Keychain from a `swift build`. In return: one code path on iOS and Mac, no prompts ever, and the group the spec already promises.
- File-based login keychain owned by `graph-syncd`: no profile, but the Catalyst app can't write there, so it must run `graph-syncd` to save. Any program can overwrite the secret. Copies with different signatures (including ad-hoc builds after each rebuild) cause Keychain prompts from a background agent.

## Sources

- [TN3137: On Mac keychain APIs and implementations](https://developer.apple.com/documentation/technotes/tn3137-on-mac-keychains)
- [Sharing access to keychain items among a collection of apps](https://developer.apple.com/documentation/security/sharing-access-to-keychain-items-among-a-collection-of-apps)
- [Signing a daemon with a restricted entitlement](https://developer.apple.com/documentation/xcode/signing-a-daemon-with-a-restricted-entitlement)
- [SMAppService.agent(plistName:)](https://developer.apple.com/documentation/servicemanagement/smappservice/agent(plistname:)) and [Updating helper executables from earlier versions of macOS](https://developer.apple.com/documentation/servicemanagement/updating-helper-executables-from-earlier-versions-of-macos)
- [App Groups: macOS vs iOS: Working Towards Harmony (DTS, thread 721701)](https://developer.apple.com/forums/thread/721701)
- [How can I bundle resources along with my launch agent? (DTS, thread 786625)](https://developer.apple.com/forums/thread/786625)
- SDK: `Security.framework/Headers/SecItem.h`, `SecBase.h`, `SecAccess.h`, `SecTrustedApplication.h`, `SecKeychainItem.h` in `MacOSX.sdk` (Xcode 27 beta 6)
- Experiment sources: `work/kc/kc.c` and `work/catalyst/legacy.c` in this scratch directory
