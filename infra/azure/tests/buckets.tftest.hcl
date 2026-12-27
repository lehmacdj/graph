# Run by ../test, without any cloud.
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

run "the_account_is_what_ge_sync_needs" {
  assert {
    condition = (
      !azurerm_storage_account.graphs.is_hns_enabled &&
      azurerm_storage_account.graphs.shared_access_key_enabled &&
      !azurerm_storage_account.graphs.allow_nested_items_to_be_public &&
      azurerm_storage_account.graphs.blob_properties[0].versioning_enabled &&
      azurerm_storage_container.graphs.container_access_type == "private" &&
      azurerm_management_lock.graphs.lock_level == "CanNotDelete"
    )
    error_message = "a setting is wrong"
  }
  assert {
    condition     = output.containers == { graphs = { subscription = "0000", account = "mygraphs", bucket = "graphs" } }
    error_message = "the script gets something else"
  }
}

run "the_test_has_an_account_of_its_own" {
  variables {
    test_bucket = true
  }
  assert {
    condition     = azurerm_storage_account.test[0].name == "mygraphstest" && azurerm_storage_container.test[0].container_access_type == "private"
    error_message = "the test shares something"
  }
}
