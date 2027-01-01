# Buckets for `ge sync`

This makes a private bucket for your graphs, and one credential for it, which all your devices share.

## Choose a provider

R2 is the default choice. **If a stolen device is a worry, choose S3 or Azure.**

| | Cloudflare R2 | Amazon S3 | Azure |
|---|---|---|---|
| A stolen credential can delete | **everything in the bucket** | nothing | nothing |
| Overwritten objects stay as old versions | **no** | yes | yes |
| A stolen credential can lock objects | no | no | **yes**, until `unlock` |
| Storage, a GB and month | $0.0185, 10 GB free | $0.023 | $0.026 |
| Downloads, a GB, beyond 100 GB a month | free | from $0.09 | from $0.087 |
| 10 GB, a month [at rest to busy](../docs/storage-sync/discovery-and-upload.md#when-discovery-runs) | $0 | $0.23 to $1.15 | $0.26 to $1.30 |

Everywhere, a thief can read, overwrite and store more at your cost until you revoke the credential. Old versions cost storage, and nothing here deletes them. Prices are of 2026-12-27, for US East, without tax: [R2](https://developers.cloudflare.com/r2/pricing/), [S3](https://aws.amazon.com/s3/pricing/), [Azure](https://azure.microsoft.com/en-us/pricing/details/storage/blobs/).

## Make the bucket

1. Install the tools. In the settings of the 1Password app, under Developer, turn on "Integrate with 1Password CLI".

   ```
   brew install opentofu jq 1password-cli
   ```

2. In this directory, name your provider, `r2`, `s3` or `azure`, and copy its settings:

   ```
   provider=r2
   cp -n $provider/example.env.tpl $provider/.env.tpl
   ```

3. Get access as an administrator, and fill in `.env.tpl` in the provider's directory. Items go into the vault Personal of 1Password, with the type API Credential.

   - **R2:** In the [dashboard](https://dash.cloudflare.com), open R2 and turn it on, which asks for a way to pay. In your profile, under API Tokens, create a custom token, only for your account, with the permissions "Account, Workers R2 Storage, Edit" and "Account, Account API Tokens, Edit". If the second isn't offered there, create the token, with both, under Manage account, Settings, Access management, Account API tokens instead. Put it into an item `graph-sync-admin-r2`, field `credential`, and nowhere else: **it can make tokens with any rights in the account.** Fill in the account id, which the R2 page shows.
   - **S3:** `brew install awscli`. In the IAM console, make a user `graph-buckets-admin` without console access, with the policies `AmazonS3FullAccess` and `IAMFullAccess`, and an access key. Put its id and secret into an item `graph-sync-admin-s3`, fields `username` and `credential`. **It can do everything in the AWS account,** so deactivate it there while you don't need it. Fill in the region and a name for the bucket that nobody else on S3 has.
   - **Azure:** `brew install azure-cli`, then `az login` as an Owner of the subscription. Fill in its id, which `az account list --output table` shows, a region with availability zones, and a name for the storage account that nobody else in Azure has, 3 to 20 lowercase letters and digits.

4. Make the passphrase for what OpenTofu remembers, unless it is there:

   ```
   op item get graph-sync-state --vault Personal >/dev/null ||
     op item create --category password --title graph-sync-state \
       --vault Personal --generate-password=40,letters,digits >/dev/null
   ```

5. Make the bucket. Look at what this says it will do, and type `yes`:

   ```
   ./buckets $provider apply
   ```

6. Make the credential:

   ```
   ./buckets $provider add shared
   ```

7. On Azure, wait 30 seconds. Then run two of the commands that it printed, on your first device: `op read … | ge sync set-credentials …`, and `ge sync add <dir> …` with the directory of your graph for `<dir>`.
8. On each other device, choose "Join a synced graph…" in the app, or run `ge sync join <new dir>`. iCloud Keychain brings the credential. Without it, enter what step 6 printed, and the credential from the 1Password item `graph-sync-<provider>-shared`.
9. On Azure, run `az logout`. Until then, your sign-in is in `~/.azure` as a plain file.

**For everything below,** first run `provider=r2`, or what yours is, in this directory. On Azure, also `az login` before and `az logout` after. `./buckets` alone lists all commands.

## A lost or stolen device

Keep this order, and don't use `replace`: iCloud Keychain would give the thief the new credential too.

1. `./buckets $provider revoke shared`. If it doesn't say "shared is cut off", run it again. No device syncs until step 5, but they keep their edits.
2. On Azure, `./buckets azure unlock`.
3. Erase it in Find My, and leave it in your account if Find My says that it was erased, since that keeps Activation Lock. If it can't be reached, take it out of your Apple Account, in the account's list of devices, although that ends Activation Lock: otherwise iCloud Keychain gives it the new credential.
4. If the thief could open 1Password on it, end the administrator's token or key at Cloudflare or AWS too, and make a new one.
5. **Only then** `./buckets $provider add shared`, and on one device the `op read … | ge sync set-credentials …` that it prints.
6. On each Mac, `ge sync repair <dir>` puts back what the thief may have deleted or overwritten, if the Mac has it.
7. Retire the device, and replace the key of each graph, which it still has. [The specification](../docs/storage-sync/encryption.md#a-lost-or-stolen-device) says how, in its steps 4 and 5.

**Without this Mac,** do step 1 in the browser, and run it later too:

- **R2:** under Manage account, Settings, Access management, Account API tokens, delete `graph-sync-shared`.
- **S3:** in the IAM console, delete the user `graph-sync-shared`, not only its key. Otherwise a thief can go on for up to 36 hours.
- **Azure:** in the portal, open the container, then Access policy. Delete `shared-<date>-<8 letters or digits>`, press Save if there is such a button, and open the page again to see that it is gone. **Never make a policy with the name of a deleted one:** that lets the old credential in again.

## Replace the credential, if nothing was stolen

`./buckets $provider replace shared`, and on one device the `op read … | ge sync set-credentials …` that it prints. Until then no device syncs. On Azure, do this after ten years, or if you changed the key of the storage account.

## A test bucket

`./buckets $provider add test` makes a separate bucket, whose credential can also delete, but can't reach your graphs. `./buckets $provider revoke test` removes both, **with everything in the bucket.**

## Remove everything

1. **Files that no device has downloaded are only in the bucket.** To keep them, run `ge sync all-files <dir> on` for each graph on one Mac, and wait until `ge sync status` says "Up to date" and that no files wait.
2. **Edits that a device hasn't sent are only there.** Wait until each device says "Up to date", and pause each graph on it, in the app or with `ge sync pause <dir>`.
3. Run `./buckets $provider revoke <name>` for each name that `./buckets $provider devices` lists.
4. Delete the bucket in the browser. On R2 and S3, empty it first. On Azure, remove the lock `holds-graphs` of the storage account, then delete the resource group `graph-sync`.
5. Put `terraform.tfstate` in the provider's directory into the Trash. On R2 and S3, delete the administrator's token or user too.

## The state is lost

OpenTofu remembers the bucket in `<provider>/terraform.tfstate`. **Git ignores it, so keep this directory in your backups,** and don't run `git clean -x` here. Without it, syncing, `add` and `revoke` go on working, but not `apply` and the test bucket.

1. If a backup or another computer has the file, copy it back, and you are done. If `.env.tpl` is gone too, do steps 2 and 3 of "Make the bucket" again, with the same names.
2. If not, or if the passphrase is lost, move what is left of the file away, and do step 4 there again.
3. `./buckets $provider import`, then `./buckets $provider apply`. It may add settings. If it wants to destroy something, answer `no`.

Don't run `tofu state pull`: it prints secrets.
