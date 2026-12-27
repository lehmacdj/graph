# Destroys what it made at its end, as every test does. ../test checks that
# OpenTofu refuses.
mock_provider "aws" {}

variables {
  region = "us-east-1"
  bucket = "my-graphs"
}

run "it_exists" {}
