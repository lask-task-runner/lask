# The prd deployer: reads prd's secrets and nothing else. The staging
# role cannot read production's deploy token, and the other way round.
path "secret/data/webapp/prd/*" {
  capabilities = ["read"]
}
