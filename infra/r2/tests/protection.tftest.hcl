# Destroys what it made at its end, as every test does. ../test checks that
# OpenTofu refuses.
mock_provider "cloudflare" {}

variables {
  account_id = "0123"
}

run "it_exists" {}
