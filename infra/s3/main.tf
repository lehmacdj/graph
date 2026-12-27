# Object storage for ge sync on Amazon S3. See ../README.md.
terraform {
  required_version = "~> 1.13"

  required_providers {
    aws = {
      source  = "hashicorp/aws"
      version = "~> 6.75"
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

variable "region" {
  type = string
}

variable "bucket" {
  description = "A name that nobody else on S3 uses."
  type        = string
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

provider "aws" {
  region = var.region
}

resource "aws_s3_bucket" "graphs" {
  bucket = var.bucket

  lifecycle {
    prevent_destroy = true
  }
}

# What is overwritten or deleted stays as an older version. No lifecycle rule
# ever removes one.
resource "aws_s3_bucket_versioning" "graphs" {
  bucket = aws_s3_bucket.graphs.id

  versioning_configuration {
    status = "Enabled"
  }

  lifecycle {
    prevent_destroy = true
  }
}

resource "aws_s3_bucket" "test" {
  count = var.test_bucket ? 1 : 0

  bucket        = "${var.bucket}-test"
  force_destroy = true
}

locals {
  # The bucket that each credential is for.
  buckets = merge(
    { for device in var.devices : device => var.bucket },
    { for bucket in aws_s3_bucket.test : "test" => bucket.bucket },
  )
}

resource "aws_s3_bucket_public_access_block" "private" {
  for_each = merge(
    { graphs = aws_s3_bucket.graphs.id },
    { for bucket in aws_s3_bucket.test : "test" => bucket.id },
  )

  bucket                  = each.value
  block_public_acls       = true
  block_public_policy     = true
  ignore_public_acls      = true
  restrict_public_buckets = true
}

resource "aws_iam_user" "device" {
  for_each = local.buckets

  name = "graph-sync-${each.key}"
  # Revoking a device also works if somebody made it another key by hand.
  force_destroy = true
}

resource "aws_iam_user_policy" "device" {
  for_each = local.buckets

  name = "sync"
  user = aws_iam_user.device[each.key].name
  policy = jsonencode({
    Version = "2012-10-17"
    Statement = [
      {
        Effect   = "Allow"
        Action   = "s3:ListBucket"
        Resource = "arn:aws:s3:::${each.value}"
      },
      {
        Effect = "Allow"
        # Only the test deletes what it wrote.
        Action = concat(
          ["s3:GetObject", "s3:PutObject"],
          each.key == "test" ? ["s3:DeleteObject"] : [],
        )
        Resource = "arn:aws:s3:::${each.value}/*"
      },
    ]
  })
}

resource "aws_iam_access_key" "device" {
  for_each = local.buckets

  user = aws_iam_user.device[each.key].name
}

output "credentials" {
  sensitive = true
  value = {
    for name, key in aws_iam_access_key.device : name => {
      endpoint = "https://s3.${var.region}.amazonaws.com"
      region   = var.region
      bucket   = local.buckets[name]
      id       = key.id
      secret   = key.secret
    }
  }
}
