# Object storage for ge sync on Cloudflare R2. See ../README.md.
#
# The credentials of the devices aren't here: ../buckets makes them.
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

variable "test_bucket" {
  description = "Whether there is also a small bucket for tests."
  type        = bool
  default     = false
}

# It has no bucket locks, which could keep a stolen credential from deleting:
# they also refuse to write an object again that is there, and ge sync does that
# when it tries an upload again.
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

# An earlier version made the credentials of the devices here. Now ../buckets
# makes them, and OpenTofu only forgets those that it knows.
removed {
  from = cloudflare_account_token.device

  lifecycle {
    destroy = false
  }
}
