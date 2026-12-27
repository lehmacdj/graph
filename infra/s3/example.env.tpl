# Copy this to .env.tpl, which git ignores, and fill it in. No secret goes in
# here, only where 1Password has it.
AWS_ACCESS_KEY_ID="op://Personal/graph-sync-admin-s3/username"
AWS_SECRET_ACCESS_KEY="op://Personal/graph-sync-admin-s3/credential"
TF_VAR_state_passphrase="op://Personal/graph-sync-state/password"
TF_VAR_region="us-east-1"
# A name that nobody else on S3 uses, and at most 58 characters, so that there
# is room for the one of the test bucket.
TF_VAR_bucket="<name>"
