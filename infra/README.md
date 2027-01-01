# Buckets for `ge sync`

This makes object storage for syncing graphs, on Cloudflare R2, Amazon S3 or Azure Blob Storage: one private bucket, and one credential, which all your devices share. You need only one provider, and R2 is the default choice. Everything goes through the script `buckets`. It makes the bucket with [OpenTofu](https://opentofu.org), and the credentials with the API of the provider.

## From nothing to a synced graph, on R2

1. Install the tools: `brew install opentofu jq 1password-cli`. Turn on "Integrate with 1Password CLI" in the settings of the 1Password app, under Developer.
2. Make a passphrase in 1Password, unless it is there already. It encrypts what OpenTofu remembers, for all providers:

   ```
   op item get graph-sync-state --vault Personal >/dev/null ||
     op item create --category password --title graph-sync-state \
       --vault Personal --generate-password=40,letters,digits >/dev/null
   ```

3. In the [Cloudflare dashboard](https://dash.cloudflare.com), open R2 and turn it on. It asks for a way to pay, also for the free tier.
4. Create the token that makes the others. You have to be a Super Administrator of the account, or have its role API Token Provisioning. In your profile, under API Tokens, choose Create Token and then a custom token. Give it two permissions, and limit it to your account: Account, Workers R2 Storage, Edit; and Account, Account API Tokens, Edit. If the second one isn't offered there, make an account token with the same two instead: Manage account, Settings, Access management, Account API tokens, Create token. Cloudflare's pages name the permission, but don't say which of the two lists has it. **This token can make tokens with other rights in the account,** so keep it only in 1Password.
5. In the 1Password app, make an item of the type API Credential in the vault Personal, with the title `graph-sync-admin-r2`. Put the token into its field `credential`.
6. Copy `r2/example.env.tpl` to `r2/.env.tpl`, and fill in the account id, which the R2 page shows.
7. Make the bucket, and then the credential. Its name, here `shared`, is only for you. `apply` shows what it will do and asks first:

   ```
   ./buckets r2 apply
   ./buckets r2 add shared
   ```

8. It ends with the commands to run, which look like this:

   ```
   op read "op://Personal/…/credential" |
     ge sync set-credentials --endpoint https://….r2.cloudflarestorage.com --bucket graphs --access-key-id …
   ge sync add ~/Graphs/main --endpoint https://….r2.cloudflarestorage.com --bucket graphs --prefix main
   ```

**That is all for every device of your Apple Account.** iCloud Keychain brings them the credential, as it brings the keys of the graphs. On another one, choose "Join a synced graph…" in the app and tap the graph, or run `ge sync join <dir>`. Without iCloud Keychain, or on a device of another Apple Account, enter the same credential there.

## Credentials

These work the same for `r2`, `s3` and `azure`:

| To | Run |
|---|---|
| make the credential | `./buckets r2 add shared` |
| see the commands for it again | `./buckets r2 add shared` |
| **end it, after a theft** | `./buckets r2 revoke shared`, and then [the other steps](#a-lost-or-stolen-device) |
| replace it, if no device was stolen | `./buckets r2 replace shared`, then store the new one on one device |
| list the credentials | `./buckets r2 devices` |

The provider's own list of the credentials is the only one, and the script asks for it each time. So these commands work on every computer that has this directory, a filled in `.env.tpl` and 1Password, also if the bucket was made elsewhere. `revoke` says "is cut off" only once that list has no credential of that name any more. If it can't get the list, it says so and fails.

If a command stops halfway, for whatever reason, run the same command again. It looks at what there is, and does the rest or says what to run.

No command makes, changes or deletes a credential that you didn't name. One that you disabled in the browser stays disabled.

After `revoke` or `replace`, no device can sync until it has the new credential. They keep their edits and send them then. AWS says that a change of IAM can take a while to reach all its servers.

You can give a device a credential of its own, under another name, if it isn't in your Apple Account. Between devices that share iCloud Keychain, the one that was entered last replaces the other.

## A lost or stolen device

The order matters, and [the specification](../docs/storage-sync/encryption.md#a-lost-or-stolen-device) says why:

1. `./buckets r2 revoke shared`. On Azure, then also `./buckets azure unlock`.
2. Take the device out of your Apple Account, in Find My or in the account's list of devices. Until then, iCloud Keychain gives it every new credential too. So don't use `replace`, which makes one at once.
3. Only then `./buckets r2 add shared`, and enter the new credential on one of your devices.
4. Go on with the steps of the specification: retire the device, and replace the key of each graph.

**Without this Mac,** revoke in the browser, and run `revoke` later too:

- R2: in the dashboard, under Manage account, Settings, Access management, Account API tokens, delete `graph-sync-shared`.
- S3: in the IAM console, delete the user `graph-sync-shared`, and not only its access key. With the key, a thief can make temporary credentials, which go on working for up to 36 hours without it.
- Azure: in the portal, open the container, then Access policy. Delete the policy `shared-<date>-<8 letters or digits>`, such as `shared-2026-12-27-80506a92`. `shared-2-2026-12-27-b56c7839` is another credential, `shared-2`. If the page has a Save button, the policy is only gone after you press it. Open the page again to see that it is.

## Amazon S3

1. Do steps 1 and 2 above, and `brew install awscli`.
2. In the IAM console, make a user `graph-buckets-admin` without access to the console, with the policies `AmazonS3FullAccess` and `IAMFullAccess`. Create an access key for it.
3. In 1Password, make an API Credential `graph-sync-admin-s3` in Personal, with the access key id as `username` and the secret as `credential`. **This key can do everything in the AWS account,** since it can give itself any right. You can deactivate it in the console while you don't need it.
4. Copy `s3/example.env.tpl` to `s3/.env.tpl` and fill it in.
5. `./buckets s3 apply`
6. `./buckets s3 add shared`

## Azure Blob Storage

1. Do steps 1 and 2 above, and `brew install azure-cli`.
2. Run `az login` as an Owner of the subscription. `az account list --output table` shows the id of each subscription.
3. Copy `azure/example.env.tpl` to `azure/.env.tpl` and fill it in. The location needs availability zones.
4. `./buckets azure apply`, which makes the storage account and the container.
5. `./buckets azure add shared`. A new credential can take 30 seconds to work.
6. `az logout`

Do steps 2 and 6 around every use of `./buckets azure`.

A container can have five credentials at a time. The script refuses a sixth.

**Never make an access policy by hand with the name of a deleted one.** That would let the old credential in again, also on a stolen device. The script chooses each name itself, with the date and random digits, so it can't happen there.

The credentials work for about ten years. Changing the key of the storage account ends all of them.

## What protects the data

| | R2 | S3 | Azure |
|---|---|---|---|
| A device can't delete | **no** | yes | yes |
| Overwritten objects are kept | **no** | yes | yes |
| A device can't lock objects for the others | yes | yes | **no** |
| `tofu destroy`, or a setting that would replace the bucket | refused | refused | refused |
| Deleting the bucket elsewhere | refused unless it is empty | refused unless it is empty | the account has a lock, and a deleted container can be restored for 365 days |

- **If a stolen device is a worry, choose S3 or Azure.** On R2, it can delete what is in the bucket until you revoke the credential. On the others it can't.
- On every provider, a stolen device can read the bucket, overwrite objects and store more of them, which costs money, until you revoke the credential.
- **On Azure, it can also lock objects,** with a lease that never ends. The right to write includes that. Such a lease stays after you revoke the credential, and stops all others from writing the object. `ge sync` then says that the object is locked. After `revoke`, run `./buckets azure unlock`, which ends all leases. `ge sync` itself never uses one.
- On S3, the credentials allow only the ordinary storage class, so that nobody can move objects to an archive where they can't be read. On Azure, an account with three data centers, as here, has no such archive. The credentials that an earlier version of this script made on S3 don't have this limit: `replace` makes a new one.
- R2 has no permission between "read only" and "read, write and delete", and keeps no old versions. Until you revoke it, a stolen credential can empty the bucket. `ge sync repair` then puts back what your devices hold.
- R2 has bucket locks, which could stop this for some names. They aren't used, since they also refuse to write an object again that is there already, and `ge sync` does that when it tries an upload again.
- On Azure, blobs have no soft delete, since versions protect them already. It would only help against an administrator who deletes single versions.
- No setting here deletes or expires an object or an old version. Only the parts of an upload that was never finished go after 7 days: on S3 by a rule here, on R2 and Azure by the provider's own. So old versions stay on S3 and Azure, and cost storage. They are mostly the small status objects of the devices.
- A device may still overwrite on S3 and Azure. The old version stays, and an administrator can restore it.

**To delete a bucket on purpose,** first make sure that nothing syncs with it. Then delete it in the browser. On R2 and S3, empty it first. On Azure, remove the lock `holds-graphs` of the storage account, and then delete the resource group `graph-sync`. Then move `terraform.tfstate` away.

## Where the secrets are

| Secret | Where it is |
|---|---|
| Administrator's credential for R2 or S3 | 1Password. `op run` gives it to OpenTofu, `aws` or a short script around `curl` as an environment variable while that runs |
| Administrator's sign-in for Azure | in `~/.azure`, **as a plain file**, from `az login` until `az logout`. The Azure CLI encrypts it only on Windows |
| Passphrase of the state | 1Password, item `graph-sync-state` |
| Credential of the bucket | 1Password, item `graph-sync-<provider>-shared`, and iCloud Keychain, so every device of the Apple Account |
| Keys of the Azure storage account | the state, and Azure |

The state is `<provider>/terraform.tfstate`. OpenTofu writes it only encrypted (AES-GCM, with a key from the passphrase), and git ignores it. The script passes secrets through pipes, never as arguments, and prints none. `tofu state pull` would print those in the state, so don't run it by hand.

`.env.tpl` names the items of 1Password and has no secret in it. git ignores it too.

**If the state or the passphrase is lost,** the buckets and all devices go on working, and so do `add`, `revoke`, `replace` and `devices`. Only `apply` and the test bucket need the state. `apply` refuses to go on without it if the bucket exists. If the state is still on another computer, copy it from there. If not, move what is left of it away, make a new passphrase as in step 2 if that is what you lost, and run `./buckets r2 import` and then `./buckets r2 apply`. This tells OpenTofu about the bucket and changes nothing in it. So keep this directory in your backups, and don't run `git clean -x` here.

## A test bucket

`./buckets r2 add test` makes a second, separate bucket, whose credential may also delete. It can't reach the graphs. On Azure it is a storage account of its own. It serves `40_real_bucket.py` (`tmp/agent-runs/removals/new-8968/py/` on Devin's Mac, for all three providers), and the script prints how to call it. That asks for the credential, which you copy from 1Password.

`./buckets r2 revoke test` removes the credential, and the bucket **with everything in it**.

## Costs

Prices for US East (R2 has one price everywhere), without tax, looked up on 2026-12-27. "A busy month" is the [worst case of the specification](../docs/storage-sync/discovery-and-upload.md#when-discovery-runs) for three Macs that are always on and a phone, after a year: about 94,000 writes and listings, and 1.1 million reads.

| | R2 | S3 Standard | Azure, Hot, ZRS |
|---|---|---|---|
| Storage, a GB and month | $0.0185, first 10 GB free | $0.023 | $0.026 |
| A million writes or listings | $4.50, first million a month free | $5.00 | $6.25 |
| A million reads | $0.36, first 10 million a month free | $0.40 | $0.40 |
| Downloads | free | 100 GB a month free, then from $0.09 a GB | 100 GB a month free, then from $0.087 a GB |
| **10 GB at rest, a month** | $0 | $0.23 | $0.26 |
| **10 GB in a busy month** | $0 | about $1.15 | about $1.30 |

- R2: [pricing](https://developers.cloudflare.com/r2/pricing/), updated 2026-12-15. A subscription from before 2027 pays $0.015 for storage until 2027-03-15.
- S3: Amazon's [price list](https://pricing.us-east-1.amazonaws.com/offers/v1.0/aws/AmazonS3/current/us-east-1/index.csv) of 2026-12-14, and [pricing](https://aws.amazon.com/s3/pricing/) for reads and downloads. The download price there is an example for Ireland.
- Azure: the [Retail Prices API](https://prices.azure.com/api/retail/prices) and [bandwidth](https://azure.microsoft.com/en-us/pricing/details/bandwidth/).

Azure uses ZRS, with copies in three data centers. LRS would keep them in one, for $0.0208 a GB. S3 Standard also spreads its copies over several. The credentials, the lock and the policies are free. The test buckets cost nothing worth counting while they are empty.

## Changing this

- `./test` checks everything without a cloud or 1Password, in about six minutes: who may do what, that the bucket can't be destroyed, and the script. For R2 and S3 it uses the real providers and the real AWS CLI with pretended servers. It needs `tofu`, `jq` and `uv`.
- `./buckets r2 plan` shows what `apply` would do.
- To update a provider, run `./buckets r2 init -upgrade`, then `tofu providers lock -platform=darwin_arm64 -platform=linux_amd64` in its directory, `./test`, and `./buckets r2 plan`. Commit `.terraform.lock.hcl`.

Each provider is a configuration of its own, so using one needs no account at the others. The credentials aren't in OpenTofu. It would know only those in its own state, so none could be revoked without that file, and it would keep their secrets there. For Azure's access policies, OpenTofu has no provider that can make them.

An earlier version did have the credentials for R2 and S3 in the state. They go on working. The next `apply` makes OpenTofu forget them ("… to forget"), without deleting them.
