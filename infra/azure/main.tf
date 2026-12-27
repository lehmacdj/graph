# Object storage for ge sync on Azure Blob Storage. See ../README.md.
#
# The devices aren't here: no provider can make a stored access policy, so
# ../buckets does that with the Azure CLI.
terraform {
  required_version = "~> 1.13"

  required_providers {
    azurerm = {
      source  = "hashicorp/azurerm"
      version = "~> 5.16"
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

variable "account" {
  description = "A name that no other storage account in Azure has."
  type        = string

  validation {
    condition     = can(regex("^[a-z0-9]{3,20}$", var.account))
    error_message = "The account name is 3 to 20 of a-z and 0-9, so that there is room for the one of the test."
  }
}

variable "location" {
  description = "A region with availability zones."
  type        = string
}

variable "container" {
  type    = string
  default = "graphs"
}

variable "test_bucket" {
  description = "Whether there is also a small container for tests."
  type        = bool
  default     = false
}

provider "azurerm" {
  resource_provider_registrations = "none"
  resource_providers_to_register  = ["Microsoft.Storage"]
  features {}
}

resource "azurerm_resource_group" "graphs" {
  name     = "graph-sync"
  location = var.location

  lifecycle {
    prevent_destroy = true
  }
}

resource "azurerm_storage_account" "graphs" {
  name                = var.account
  resource_group_name = azurerm_resource_group.graphs.name
  location            = azurerm_resource_group.graphs.location
  account_kind        = "StorageV2"
  account_tier        = "Standard"
  # Three copies in different data centers of one region. A copy in another
  # region could lose the last writes in a failover.
  account_replication_type = "ZRS"

  # ge sync needs both of these: a hierarchical namespace lists in another
  # order, and no SAS of a device works without the shared key.
  is_hns_enabled            = false
  shared_access_key_enabled = true

  allow_nested_items_to_be_public = false
  https_traffic_only_enabled      = true
  local_user_enabled              = false

  blob_properties {
    # What is overwritten or deleted stays as an older version. No lifecycle
    # rule ever removes one.
    versioning_enabled = true
    # A deleted container can be restored for this long.
    container_delete_retention_policy {
      days = 365
    }
  }

  lifecycle {
    prevent_destroy = true
  }
}

# Unlike a bucket, a storage account can be deleted with everything in it. This
# stops that in the portal and the Azure CLI too.
resource "azurerm_management_lock" "graphs" {
  name       = "holds-graphs"
  scope      = azurerm_storage_account.graphs.id
  lock_level = "CanNotDelete"
  notes      = "Holds the graphs of ge sync."

  lifecycle {
    prevent_destroy = true
  }
}

resource "azurerm_storage_container" "graphs" {
  name                  = var.container
  storage_account_id    = azurerm_storage_account.graphs.id
  container_access_type = "private"

  lifecycle {
    prevent_destroy = true
  }
}

# An account of its own, so that the graphs' account keeps no versions of what
# the test deletes, and so that it goes away as a whole.
resource "azurerm_storage_account" "test" {
  count = var.test_bucket ? 1 : 0

  name                            = "${var.account}test"
  resource_group_name             = azurerm_resource_group.graphs.name
  location                        = azurerm_resource_group.graphs.location
  account_kind                    = "StorageV2"
  account_tier                    = "Standard"
  account_replication_type        = "LRS"
  is_hns_enabled                  = false
  shared_access_key_enabled       = true
  allow_nested_items_to_be_public = false
  https_traffic_only_enabled      = true
  local_user_enabled              = false
}

resource "azurerm_storage_container" "test" {
  count = var.test_bucket ? 1 : 0

  name                  = "test"
  storage_account_id    = azurerm_storage_account.test[0].id
  container_access_type = "private"
}

# What ../buckets needs to make the policies.
output "containers" {
  value = {
    for name, container in merge(
      { graphs = azurerm_storage_container.graphs },
      { for container in azurerm_storage_container.test : "test" => container },
    ) :
    name => {
      subscription = split("/", container.storage_account_id)[2]
      account      = split("/", container.storage_account_id)[8]
      bucket       = container.name
    }
  }
}
