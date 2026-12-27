# Run by ../test, without any cloud.
mock_provider "cloudflare" {}

variables {
  account_id = "0123"
}

run "the_bucket_is_private" {
  assert {
    condition     = !cloudflare_r2_managed_domain.graphs.enabled && cloudflare_r2_managed_domain.graphs.bucket_name == "graphs"
    error_message = "the bucket is public"
  }
  assert {
    condition     = length(cloudflare_r2_bucket.test) == 0
    error_message = "a test bucket that nobody asked for"
  }
}

run "the_test_has_its_own_bucket" {
  variables {
    test_bucket = true
  }
  assert {
    condition     = cloudflare_r2_bucket.test[0].name == "graphs-test"
    error_message = "the test has another bucket than the script says"
  }
}
