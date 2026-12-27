# Destroys what it made at its end, as every test does. ../test checks that
# OpenTofu refuses.
mock_provider "azurerm" {
  mock_resource "azurerm_resource_group" {
    defaults = { id = "/subscriptions/0000/resourceGroups/graph-sync" }
  }
  mock_resource "azurerm_storage_account" {
    defaults = { id = "/subscriptions/0000/resourceGroups/graph-sync/providers/Microsoft.Storage/storageAccounts/mygraphs" }
  }
}

variables {
  account  = "mygraphs"
  location = "eastus"
}

run "it_exists" {}
