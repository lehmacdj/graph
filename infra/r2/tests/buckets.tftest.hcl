# Run by ../test, without any cloud.
mock_provider "cloudflare" {
  mock_data "cloudflare_account_api_token_permission_groups_list" {
    defaults = {
      result = [
        { id = "read", name = "Workers R2 Storage Bucket Item Read", category = "", is_selectable = true, scopes = [] },
        { id = "write", name = "Workers R2 Storage Bucket Item Write", category = "", is_selectable = true, scopes = [] },
        { id = "admin", name = "Workers R2 Storage Write", category = "", is_selectable = true, scopes = [] },
      ]
    }
  }
  mock_resource "cloudflare_account_token" {
    defaults = { value = "token" }
  }
}

variables {
  account_id = "0123"
  bucket     = "graphs"
  devices    = ["mac", "phone"]
}

run "each_device_has_a_token_for_this_bucket_only" {
  assert {
    condition     = toset(keys(cloudflare_account_token.device)) == toset(["mac", "phone"])
    error_message = "not one token for each device"
  }
  assert {
    condition = alltrue([for t in cloudflare_account_token.device :
      t.policies[0].permission_groups[0].id == "write" && length(t.policies) == 1 &&
      t.policies[0].resources == jsonencode({ "com.cloudflare.edge.r2.bucket.0123_default_graphs" = "*" })
    ])
    error_message = "a token allows something else"
  }
  assert {
    condition     = nonsensitive(output.credentials["mac"].secret) == sha256("token")
    error_message = "the secret isn't the hash of the token"
  }
  assert {
    condition     = !cloudflare_r2_managed_domain.graphs.enabled && length(cloudflare_r2_bucket.test) == 0
    error_message = "public, or a test bucket that nobody asked for"
  }
}

run "revoking_one_leaves_the_other" {
  variables {
    devices   = ["mac"]
    id_before = run.each_device_has_a_token_for_this_bucket_only.credentials["mac"].id
  }
  assert {
    condition     = cloudflare_account_token.device["mac"].id == var.id_before && length(cloudflare_account_token.device) == 1
    error_message = "the token of mac changed"
  }
}

run "the_test_has_its_own_bucket" {
  variables {
    test_bucket = true
  }
  assert {
    condition     = nonsensitive(output.credentials["test"].bucket) == "graphs-test" && strcontains(cloudflare_account_token.device["test"].policies[0].resources, "_graphs-test\"")
    error_message = "the test can reach another bucket"
  }
}

run "no_device_is_named_test" {
  command = plan
  variables {
    devices = ["test"]
  }
  expect_failures = [var.devices]
}
