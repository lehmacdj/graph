# Object storage for ge sync on Cloudflare R2. See ../README.md.
terraform {
  required_version = "~> 1.13"

  required_providers {
    cloudflare = {
      source  = "cloudflare/cloudflare"
      version = "~> 5.30"
    }
  }

  # The state holds secrets, so it is only ever written encrypted. The key comes
  # from 1Password.
  encryption {
    key_provider "pbkdf2" "state" {
      passphrase = var.state_passphrase
    }
    method "aes_gcm" "state" {
      keys = key_provider.pbkdf2.state
    }
    state {
      method   = method.aes_gcm.state
      enforced = true
    }
    plan {
      method   = method.aes_gcm.state
      enforced = true
    }
  }
}

variable "state_passphrase" {
  description = "Encrypts the state: 16 characters or more, from 1Password."
  type        = string
  sensitive   = true
}

variable "account_id" {
  type = string
}

variable "bucket" {
  type    = string
  default = "graphs"
}

variable "devices" {
  description = "The devices that sync. Each has a credential of its own."
  type        = set(string)
  default     = []

  validation {
    condition = alltrue([
      for d in var.devices : can(regex("^[a-z][a-z0-9-]{0,30}$", d)) && d != "test"
    ])
    error_message = "A device name is 1 to 31 of a-z, 0-9 and -, begins with a letter, and is not test."
  }
}

variable "test_bucket" {
  description = "Whether there is also a small bucket for tests."
  type        = bool
  default     = false
}

resource "cloudflare_r2_bucket" "graphs" {
  account_id = var.account_id
  name       = var.bucket

  lifecycle {
    prevent_destroy = true
  }
}

# Nobody can read the bucket without a credential.
resource "cloudflare_r2_managed_domain" "graphs" {
  account_id  = var.account_id
  bucket_name = cloudflare_r2_bucket.graphs.name
  enabled     = false
}

resource "cloudflare_r2_bucket" "test" {
  count = var.test_bucket ? 1 : 0

  account_id    = var.account_id
  name          = "${var.bucket}-test"
  force_destroy = true
}

data "cloudflare_account_api_token_permission_groups_list" "object_write" {
  account_id = var.account_id
  scope      = "com.cloudflare.edge.r2.bucket"
}

locals {
  # Reads, lists, writes and also deletes: R2 has nothing between this and
  # read-only.
  object_write = one([
    for group in data.cloudflare_account_api_token_permission_groups_list.object_write.result :
    group.id if group.name == "Workers R2 Storage Bucket Item Write"
  ])

  # The bucket that each credential is for.
  buckets = merge(
    { for device in var.devices : device => cloudflare_r2_bucket.graphs.name },
    { for bucket in cloudflare_r2_bucket.test : "test" => bucket.name },
  )
}

resource "cloudflare_account_token" "device" {
  for_each = local.buckets

  account_id = var.account_id
  name       = "graph-sync-${each.key}"
  policies = [{
    effect            = "allow"
    permission_groups = [{ id = local.object_write }]
    resources = jsonencode({
      "com.cloudflare.edge.r2.bucket.${var.account_id}_default_${each.value}" = "*"
    })
  }]
}

# https://developers.cloudflare.com/r2/api/tokens/ says how the S3 credentials
# follow from a token.
output "credentials" {
  sensitive = true
  value = {
    for name, token in cloudflare_account_token.device : name => {
      endpoint = "https://${var.account_id}.r2.cloudflarestorage.com"
      region   = "auto"
      bucket   = local.buckets[name]
      id       = token.id
      # Cloudflare gives the value only once, so an imported token has none.
      secret = token.value == null ? null : sha256(token.value)
    }
  }
}
