# Destroys what it made at its end, as every test does. ../test checks that
# OpenTofu refuses.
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
}

run "it_exists" {}
