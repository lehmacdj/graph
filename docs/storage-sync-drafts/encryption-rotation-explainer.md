# How replacing a graph's key works

This page explains key rotation in the combined encryption design (`design.md` next to it) in plain terms. "Rotation" just means replacing a graph's key with a new one.

## The pieces

Each graph has a **key**: 32 random bytes. Your devices keep it in iCloud Keychain, so every device signed in to your Apple account has it, and Cloudflare never does. Everything in the bucket is locked with a key, and every file's first few bytes say which key locked it (by a short id, not the key itself).

The bucket also holds a small **key file** for each key, locked with that key. It proves the key belongs to this graph, and it holds copies of all the older keys. So whoever has the newest key can open everything ever stored, and whoever has only an old key can't open anything newer.

## Before a rotation

Say the graph has one key, A. The bucket holds:

- `keys/v1/A.key`: the key file for A;
- the segments (batches of changes) of each device, all locked with A;
- the blobs (file contents), all locked with A.

Every device has A in its Keychain and uses it for everything.

## What a rotation does

You press "Replace this graph's key" on one device, say your Mac. The Mac:

1. makes a new key B and saves it in the Keychain, where iCloud Keychain starts carrying it to your other devices;
2. uploads `keys/v1/B.key`: B's key file, locked with B, holding a copy of A inside;
3. uploads `keys/v1/A.next-B`: a short note locked with A that says "A has been replaced by B". It doesn't contain B. It only lets devices that know A trust the message;
4. locks everything it uploads from then on with B.

After the rotation, the bucket holds everything it held before, unchanged, plus those two small files, plus new segments and blobs locked with B. Nothing old is rewritten or re-uploaded. Old files keep their names. With the recommended setup, a blob uploaded before the rotation keeps its name, so it isn't uploaded again when a new change uses it. The provider can see that a rotation happened and when, since new files name a different key id. It can't see anything else.

## What each device does and sees

- **The Mac that rotated** carries on. Its next upload waits a moment until the two new files are up, and then it uses B.
- **A device that already has B** (iCloud Keychain usually delivers it within minutes, if the device is online and unlocked) notices the change at its next start, at its hourly check, or as soon as it downloads something locked with B. It switches to B without telling you anything.
- **A device that sees the "A replaced by B" note before B has arrived** stops uploading. Your edits on it are kept and wait. The sync status says it is waiting for the graph's new key to arrive through iCloud Keychain, and how many changes are waiting. It keeps downloading and showing what others did, as long as it can open it. When B arrives (the device checks its Keychain each time it looks for changes), it uploads everything that waited, locked with B.
- **A device that's switched off** notices when it next runs, and behaves like one of the two above.
- **A device that hasn't noticed yet** may upload a few more changes locked with A. That's fine. Every device can still open them, since A is inside B's key file. They're just readable by whoever holds A too.

You never type anything on any device.

## A lost or stolen phone, step by step

Say your iPhone is stolen. It has the key, its own access token for the bucket, and the whole graph in its database.

1. **Revoke the phone's bucket token** in the Cloudflare dashboard. Each device has its own token, so the others keep working. From that moment the phone can't read, write or delete anything in the bucket. This is the step that matters most. As long as the token works, the phone can even write changes your other devices would accept.
2. **Take the phone out of iCloud Keychain**: remove it from your Apple account in Find My or in the account's device list, or erase it remotely. This has to come before step 3. Otherwise iCloud Keychain would deliver the new key to the stolen phone too, and the rotation would protect nothing.
3. **Replace the key** of every graph the phone synced (each graph has its own key) from your Mac or iPad. Your other devices get the new keys through iCloud Keychain and carry on after a short pause, as described above.
4. Later, once device retirement exists, **retire the phone's device id**, so that its old changes are marked as a device that's gone.

What you get: anything uploaded from now on can't be read by the thief, even if they later get a copy of the bucket some other way, such as a breach at the provider.

What you don't get: the graph as it was when the phone was taken is in the phone's database, readable by anyone who can unlock it. And anything uploaded before the rotation can still be read with the old key by anyone who gets the bucket's contents.

## Two devices rotating at once

Say you press "Replace key" on the Mac and on the iPad within the same minute. The Mac makes B and the iPad makes C. Both upload a key file and an "A replaced by …" note, so the bucket holds both `A.next-B` and `A.next-C`. Neither one is wrong. Each device uses its own new key at first.

iCloud Keychain then carries B to the iPad and C to the Mac. Once a device has both, it follows a fixed rule: use the one whose id sorts higher. Every device ends up on the same key without being told. Until a device has both keys, changes locked with the one it lacks wait to be shown, and it says it's waiting for a key. They're never lost, and nothing asks you to choose.

## What rotation does not protect

- **Anything uploaded before it.** The provider, or anyone who copied the bucket, can open older files with the old key forever. Nothing is re-encrypted, because history is kept forever and a copy taken earlier can't be recalled anyway.
- **The data on the lost device itself.** Its database holds the current graph unencrypted, protected only by its passcode.
- **Bucket access.** Rotation doesn't stop anyone from writing, deleting or reading the bucket. Revoking the token does. A thief with the old key and a working token could still write old-key changes that your devices accept.
- **Anything, while the lost device is still in iCloud Keychain.** It would receive the new key.
- **Recognising files, with the recommended naming.** File names in the bucket come from a naming key that never changes, so rotation doesn't rename or re-upload anything. The flip side: someone with an old key and the bucket's file list could check whether a file they already have, such as a public PDF, was uploaded after the rotation. They still couldn't open new files or see where a file is used. The alternative, a new naming key at every rotation, closes this gap. It costs re-uploads and extra rules. That choice is open question 1 in the design.
- **What the provider always sees:** how many devices you have, how many changes each makes and when, the rough sizes of files, and when keys were replaced.
