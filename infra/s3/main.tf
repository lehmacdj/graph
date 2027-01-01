# Object storage for ge sync on Amazon S3. See ../README.md.
#
# The credentials of the devices aren't here: ../buckets makes them.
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

# What is overwritten or deleted stays as an older version. The only lifecycle
# rule, below, removes no object and no version.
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

# Parts of an upload that was never finished show in no listing of objects, and
# cost storage until somebody ends the upload. The devices may not, and whoever
# has one of their credentials could begin many.
resource "aws_s3_bucket_lifecycle_configuration" "unfinished" {
  for_each = merge(
    { graphs = aws_s3_bucket.graphs.id },
    { for bucket in aws_s3_bucket.test : "test" => bucket.id },
  )

  bucket = each.value

  rule {
    id     = "end-unfinished-uploads"
    status = "Enabled"

    # all names
    filter {}

    abort_incomplete_multipart_upload {
      days_after_initiation = 7
    }
  }
}

# An earlier version made the credentials of the devices here. Now ../buckets
# makes them, and OpenTofu only forgets those that it knows.
removed {
  from = aws_iam_user.device

  lifecycle {
    destroy = false
  }
}

removed {
  from = aws_iam_user_policy.device

  lifecycle {
    destroy = false
  }
}

removed {
  from = aws_iam_access_key.device

  lifecycle {
    destroy = false
  }
}
