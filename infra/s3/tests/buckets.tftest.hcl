# Run by ../test, without any cloud.
mock_provider "aws" {}

variables {
  region = "us-east-1"
  bucket = "my-graphs"
}

run "the_bucket_is_private_and_keeps_versions" {
  assert {
    condition     = aws_s3_bucket_versioning.graphs.versioning_configuration[0].status == "Enabled" && aws_s3_bucket.graphs.force_destroy != true
    error_message = "data can be lost"
  }
  assert {
    condition     = length(aws_s3_bucket.test) == 0
    error_message = "a test bucket that nobody asked for"
  }
}

run "the_test_has_its_own_bucket" {
  variables {
    test_bucket = true
  }
  assert {
    condition     = aws_s3_bucket.test[0].bucket == "my-graphs-test"
    error_message = "the test has another bucket than the script says"
  }
  assert {
    condition = length(aws_s3_bucket_public_access_block.private) == 2 && alltrue([
      for b in aws_s3_bucket_public_access_block.private :
      b.block_public_acls && b.block_public_policy && b.ignore_public_acls && b.restrict_public_buckets
    ])
    error_message = "a bucket can be made public"
  }
}
