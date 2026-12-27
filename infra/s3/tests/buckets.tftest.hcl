# Run by ../test, without any cloud.
mock_provider "aws" {
  mock_resource "aws_iam_access_key" {
    defaults = { secret = "secret" }
  }
}

variables {
  region  = "us-east-1"
  bucket  = "my-graphs"
  devices = ["mac", "phone"]
}

run "each_device_reads_lists_and_writes_only_this_bucket" {
  assert {
    condition = alltrue([for name in ["mac", "phone"] :
      jsondecode(aws_iam_user_policy.device[name].policy).Statement == [
        { Effect = "Allow", Action = "s3:ListBucket", Resource = "arn:aws:s3:::my-graphs" },
        { Effect = "Allow", Action = ["s3:GetObject", "s3:PutObject"], Resource = "arn:aws:s3:::my-graphs/*" },
    ]])
    error_message = "a device may do something else"
  }
  assert {
    condition     = aws_iam_access_key.device["mac"].user != aws_iam_access_key.device["phone"].user
    error_message = "two devices share a user"
  }
  assert {
    condition = alltrue([for b in aws_s3_bucket_public_access_block.private :
    b.block_public_acls && b.block_public_policy && b.ignore_public_acls && b.restrict_public_buckets])
    error_message = "the bucket can be made public"
  }
  assert {
    condition     = aws_s3_bucket_versioning.graphs.versioning_configuration[0].status == "Enabled" && aws_s3_bucket.graphs.force_destroy != true
    error_message = "data can be lost"
  }
}

run "revoking_one_leaves_the_other" {
  variables {
    devices   = ["mac"]
    id_before = run.each_device_reads_lists_and_writes_only_this_bucket.credentials["mac"].id
  }
  assert {
    condition     = aws_iam_access_key.device["mac"].id == var.id_before && length(aws_iam_user.device) == 1
    error_message = "the key of mac changed"
  }
}

run "the_test_deletes_only_in_its_own_bucket" {
  variables {
    test_bucket = true
  }
  assert {
    condition = (
      contains(jsondecode(aws_iam_user_policy.device["test"].policy).Statement[1].Action, "s3:DeleteObject") &&
      !strcontains(aws_iam_user_policy.device["test"].policy, "my-graphs/") &&
      !strcontains(aws_iam_user_policy.device["mac"].policy, "Delete") &&
      length(aws_s3_bucket_public_access_block.private) == 2
    )
    error_message = "the wrong credential can delete"
  }
}

run "no_device_is_named_test" {
  command = plan
  variables {
    devices = ["test"]
  }
  expect_failures = [var.devices]
}
