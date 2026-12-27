# Copy this to .env.tpl, which git ignores, and fill it in. No secret goes in
# here, only where 1Password has it.
ARM_SUBSCRIPTION_ID="<subscription id>"
TF_VAR_state_passphrase="op://Personal/graph-sync-state/password"
TF_VAR_location="eastus"
TF_VAR_account="<a name that no other storage account in Azure has>"
TF_VAR_container="graphs"
