---
name: acapy
description: This skill provides instructions for running Aries Cloud Agent Python (ACA-Py) directly via Docker and driving workflows (connections, credential issuance, proof requests) through its admin HTTP API.
---

# Skill: ACA-Py Docker Management & API Testing

ACA-Py exposes an **admin HTTP API** (default port 8000) that a controller uses to drive the agent. The agent-to-agent DIDComm transport runs on a separate port (default 8001). This skill covers spinning up agents directly with `docker run` and exercising full workflows via the admin API.

## Ledger

Use the **BCovrin Test** public Indy ledger — no local ledger setup needed:

```
GENESIS_URL=http://test.bcovrin.vonx.io/genesis
```

## Image Selection

**Critical: choose the right image for the credential format in use.**

| Scenario | Image | Wallet type |
|----------|-------|-------------|
| Indy/hlindy format (`hlindy/cred-abstract@v2.0`) | `ghcr.io/hyperledger/aries-cloudagent-python:py3.9-0.12.1` | `askar` |
| AnonCreds format (`anoncreds/credential-offer@v1.0`) | `ghcr.io/openwallet-foundation/acapy-agent:py3.13-1.6.0` | `askar-anoncreds` |
| `did:webvh` DIDs or OIDC VC auth flows | `ghcr.io/openwallet-foundation/acapy-vc-authn-oidc-agent:latest` | `askar` |

**Traction (BCGov) uses the AnonCreds format.** The old `ghcr.io/hyperledger/aries-cloudagent-python` images only understand `hlindy/` and will fail with `Unable to create credential request. No supported formats` when an issuer sends `anoncreds/credential-offer@v1.0`. Use `ghcr.io/openwallet-foundation/acapy-agent:py3.13-1.6.0` as the holder when connecting to Traction.

The OWF image entrypoint is `aca-py` (not a shell wrapper), so pass `start` as the first argument directly.

## Linux Networking

On Linux, `host.docker.internal` does **not** resolve inside containers by default. Two options:

1. `--network=host` — container shares host network stack, ports bind directly on host (simplest for local dev)
2. `--add-host=host.docker.internal:host-gateway` — adds the alias without full host networking

When the issuer is a cloud-hosted agent (e.g. Traction sandbox), Alice's DIDComm endpoint must be publicly reachable. Use ngrok:

```bash
ngrok http 8011 --log=stdout --log-level=warn > /tmp/ngrok.log 2>&1 &
sleep 3
ALICE_ENDPOINT=$(curl -sf http://localhost:4040/api/tunnels \
  | jq -r '.tunnels[] | select(.proto=="https") | .public_url')
```

Then pass `--endpoint "$ALICE_ENDPOINT"` to the agent.

## 1. Run an Agent with Docker

**Standard agent (hlindy format, both-local scenario):**

```bash
docker run --rm -it \
  -p 8000:8000 \
  -p 8001:8001 \
  ghcr.io/hyperledger/aries-cloudagent-python:py3.9-0.12.1 \
  start \
    --label MyAgent \
    --inbound-transport http 0.0.0.0 8001 \
    --outbound-transport http \
    --endpoint http://host.docker.internal:8001 \
    --genesis-url http://test.bcovrin.vonx.io/genesis \
    --wallet-type askar \
    --wallet-name my_wallet \
    --wallet-key secret \
    --auto-provision \
    --admin 0.0.0.0 8000 \
    --admin-insecure-mode \
    --log-level info \
    --auto-accept-invites \
    --auto-accept-requests \
    --auto-ping-connection \
    --auto-store-credential \
    --auto-respond-credential-offer \
    --auto-respond-credential-request \
    --auto-respond-presentation-request \
    --auto-verify-presentation
```

**AnonCreds holder (for use with Traction or other AnonCreds issuers) on Linux:**

```bash
# ngrok must be running: ngrok http 8011
ALICE_ENDPOINT=$(curl -sf http://localhost:4040/api/tunnels \
  | jq -r '.tunnels[] | select(.proto=="https") | .public_url')

docker run --rm -d --name alice \
  --network=host \
  ghcr.io/openwallet-foundation/acapy-agent:py3.13-1.6.0 \
  start \
    --label Alice \
    --inbound-transport http 0.0.0.0 8011 \
    --outbound-transport http \
    --endpoint "$ALICE_ENDPOINT" \
    --genesis-url http://test.bcovrin.vonx.io/genesis \
    --wallet-type askar-anoncreds \
    --wallet-name alice_wallet \
    --wallet-key alice_secret \
    --auto-provision \
    --admin 0.0.0.0 8010 \
    --admin-insecure-mode \
    --log-level info \
    --auto-accept-invites \
    --auto-accept-requests \
    --auto-ping-connection \
    --auto-store-credential \
    --auto-respond-credential-offer \
    --auto-respond-credential-request \
    --auto-respond-presentation-request \
    --auto-verify-presentation
```

**Running two agents locally (issuer + holder, both hlindy):**

```bash
# Issuer / Faber — ports 8000/8001
docker run --rm -d --name faber \
  -p 8000:8000 -p 8001:8001 \
  ghcr.io/hyperledger/aries-cloudagent-python:py3.9-0.12.1 \
  start \
    --label Faber \
    --inbound-transport http 0.0.0.0 8001 \
    --outbound-transport http \
    --endpoint http://host.docker.internal:8001 \
    --genesis-url http://test.bcovrin.vonx.io/genesis \
    --wallet-type askar \
    --wallet-name faber_wallet \
    --wallet-key faber_secret \
    --auto-provision \
    --admin 0.0.0.0 8000 \
    --admin-insecure-mode \
    --seed Faber000000000000000000000000001 \
    --log-level info \
    --auto-accept-invites \
    --auto-accept-requests \
    --auto-ping-connection \
    --auto-store-credential \
    --auto-respond-credential-offer \
    --auto-respond-credential-request \
    --auto-respond-presentation-request \
    --auto-verify-presentation

# Holder / Alice — ports 8010/8011
docker run --rm -d --name alice \
  -p 8010:8000 -p 8011:8001 \
  ghcr.io/hyperledger/aries-cloudagent-python:py3.9-0.12.1 \
  start \
    --label Alice \
    --inbound-transport http 0.0.0.0 8001 \
    --outbound-transport http \
    --endpoint http://host.docker.internal:8011 \
    --genesis-url http://test.bcovrin.vonx.io/genesis \
    --wallet-type askar \
    --wallet-name alice_wallet \
    --wallet-key alice_secret \
    --auto-provision \
    --admin 0.0.0.0 8000 \
    --admin-insecure-mode \
    --log-level info \
    --auto-accept-invites \
    --auto-accept-requests \
    --auto-ping-connection \
    --auto-store-credential \
    --auto-respond-credential-offer \
    --auto-respond-credential-request \
    --auto-respond-presentation-request \
    --auto-verify-presentation
```

Variables used in the sections below:
```bash
FABER=http://localhost:8000
ALICE=http://localhost:8010
```

## 2. Health Check

```bash
curl -s $FABER/status | jq .
curl -s $FABER/wallet/did/public | jq .
```

## 3. Connection Workflow

```bash
# 1. Faber creates an OOB invitation
INVITE=$(curl -s -X POST "$FABER/out-of-band/create-invitation" \
  -H "Content-Type: application/json" \
  -d '{"handshake_protocols":["https://didcomm.org/didexchange/1.0"]}')
echo $INVITE | jq .

# 2. Alice receives the invitation
# NOTE: if the invitation contains a "goal" field without "goal_code", ACA-Py
# will reject it with: {"_schema": ["Model cannot have goal without goal_code"]}
# Strip both fields before passing to Alice:
curl -s -X POST "$ALICE/out-of-band/receive-invitation" \
  -H "Content-Type: application/json" \
  -d "$(echo $INVITE | jq '.invitation | del(.goal, .goal_code)')" | jq .

# 3. Check connection state on both sides (wait for "active")
curl -s "$FABER/connections" | jq '.results[] | {id:.connection_id, state:.state}'
curl -s "$ALICE/connections" | jq '.results[] | {id:.connection_id, state:.state}'

# 4. Capture the active connection ID
FABER_CONN_ID=$(curl -s "$FABER/connections?state=active" | jq -r '.results[0].connection_id')
```

## 4. Schema & Credential Definition (Faber must have a public DID)

A public DID is required to write to the ledger. The `--seed` flag provisions one on BCovrin at startup.

```bash
# Publish schema
SCHEMA_ID=$(curl -s -X POST "$FABER/schemas" \
  -H "Content-Type: application/json" \
  -d '{
    "schema_name": "degree schema",
    "schema_version": "1.0",
    "attributes": ["name", "date", "degree", "age"]
  }' | jq -r '.schema_id')
echo "Schema: $SCHEMA_ID"

# Publish credential definition
CRED_DEF_ID=$(curl -s -X POST "$FABER/credential-definitions" \
  -H "Content-Type: application/json" \
  -d "{
    \"schema_id\": \"$SCHEMA_ID\",
    \"support_revocation\": false,
    \"tag\": \"default\"
  }" | jq -r '.credential_definition_id')
echo "Cred Def: $CRED_DEF_ID"
```

## 5. Issue a Credential

The `filter` key controls which credential format is used. Match it to what the issuer supports.

```bash
# hlindy format (standard ACA-Py issuers)
curl -s -X POST "$FABER/issue-credential-2.0/send-offer" \
  -H "Content-Type: application/json" \
  -d "{
    \"connection_id\": \"$FABER_CONN_ID\",
    \"credential_preview\": {
      \"@type\": \"https://didcomm.org/issue-credential/2.0/credential-preview\",
      \"attributes\": [
        {\"name\": \"name\",   \"value\": \"Alice Smith\"},
        {\"name\": \"date\",   \"value\": \"2024-01-01\"},
        {\"name\": \"degree\", \"value\": \"Maths\"},
        {\"name\": \"age\",    \"value\": \"24\"}
      ]
    },
    \"filter\": {
      \"indy\": {\"cred_def_id\": \"$CRED_DEF_ID\"}
    }
  }" | jq .

# anoncreds format (Traction / OWF acapy-agent issuers)
# Requires holder to use askar-anoncreds wallet and OWF image
curl -s -X POST "$FABER/issue-credential-2.0/send-offer" \
  -H "Content-Type: application/json" \
  -d "{
    \"connection_id\": \"$FABER_CONN_ID\",
    \"credential_preview\": {
      \"@type\": \"https://didcomm.org/issue-credential/2.0/credential-preview\",
      \"attributes\": [
        {\"name\": \"name\",   \"value\": \"Alice Smith\"}
      ]
    },
    \"filter\": {
      \"anoncreds\": {\"cred_def_id\": \"$CRED_DEF_ID\"}
    }
  }" | jq .

# Poll exchange records until state = "done"
curl -s "$FABER/issue-credential-2.0/records" \
  | jq '.results[] | {id:.cred_ex_id, state:.state}'

# Alice's wallet -- verify credential stored (also contains rev_reg_id, cred_rev_id)
curl -s "$ALICE/credentials" | jq '.results[] | {referent, schema_id, cred_def_id, rev_reg_id, cred_rev_id}'
```

## 6. Request a Proof

```bash
# Faber sends proof request to Alice
curl -s -X POST "$FABER/present-proof-2.0/send-request" \
  -H "Content-Type: application/json" \
  -d "{
    \"connection_id\": \"$FABER_CONN_ID\",
    \"presentation_request\": {
      \"indy\": {
        \"name\": \"proof-of-degree\",
        \"version\": \"1.0\",
        \"requested_attributes\": {
          \"attr_name\": {
            \"name\": \"name\",
            \"restrictions\": [{\"cred_def_id\": \"$CRED_DEF_ID\"}]
          }
        },
        \"requested_predicates\": {
          \"pred_age\": {
            \"name\": \"age\",
            \"p_type\": \">=\",
            \"p_value\": 18,
            \"restrictions\": [{\"cred_def_id\": \"$CRED_DEF_ID\"}]
          }
        }
      }
    }
  }" | jq .

# Poll until verified = "true"
curl -s "$FABER/present-proof-2.0/records" \
  | jq '.results[] | {id:.pres_ex_id, state:.state, verified:.verified}'
```

## 7. Simulating Webhooks in Local Dev

When the issuer is a cloud-hosted agent (e.g. Traction sandbox), it cannot POST webhooks to `localhost`. Simulate them directly against the server's webhook endpoint using data from Alice's wallet:

```bash
# Get revocation details from Alice's stored credential
ALICE_CRED=$(curl -s "$ALICE/credentials" | jq '.results[0]')
REV_REG_ID=$(echo "$ALICE_CRED" | jq -r '.rev_reg_id')
CRED_REV_ID=$(echo "$ALICE_CRED" | jq -r '.cred_rev_id')

# POST the credential-issued webhook the server would normally receive from Traction
curl -s -X POST "http://localhost:5000/digital-trust/showcase/demo/whook/topic/issue_credential_v2_0" \
  -H "Content-Type: application/json" \
  -H "x-api-key: secret" \
  -d "{
    \"cred_ex_id\": \"$CRED_EX_ID\",
    \"connection_id\": \"$SERVER_CONN_ID\",
    \"state\": \"credential-issued\",
    \"revoc_reg_id\": \"$REV_REG_ID\",
    \"revocation_id\": \"$CRED_REV_ID\",
    \"by_format\": {
      \"cred_issue\": {
        \"anoncreds\": {
          \"cred_def_id\": \"$CRED_DEF_ID\"
        }
      }
    }
  }"
```

## 8. Alternative Image: did:webvh Support

If the workflow requires **`did:webvh`** (Web Verifiable History), use the `acapy-vc-authn-oidc-agent` image from the OpenWallet Foundation instead. It bundles the webvh DID resolver and related plugins.

```bash
docker run --rm -d --name faber \
  -p 8000:8000 -p 8001:8001 \
  ghcr.io/openwallet-foundation/acapy-vc-authn-oidc-agent:latest \
  start \
    --label Faber \
    --inbound-transport http 0.0.0.0 8001 \
    --outbound-transport http \
    --endpoint http://host.docker.internal:8001 \
    --genesis-url http://test.bcovrin.vonx.io/genesis \
    --wallet-type askar \
    --wallet-name faber_wallet \
    --wallet-key faber_secret \
    --auto-provision \
    --admin 0.0.0.0 8000 \
    --admin-insecure-mode \
    --log-level info \
    --auto-accept-invites \
    --auto-accept-requests \
    --auto-store-credential \
    --auto-respond-credential-offer \
    --auto-respond-credential-request \
    --auto-respond-presentation-request \
    --auto-verify-presentation
```

The `did:webvh` method does not require an Indy ledger. Omit `--genesis-url` and `--seed` when operating purely with webvh DIDs.

## 9. Key CLI Flags Reference

### Automation
| Flag | Effect |
|------|--------|
| `--auto-accept-invites` | Accept OOB/connection invitations |
| `--auto-accept-requests` | Accept connection requests |
| `--auto-ping-connection` | Keepalive trust-pings |
| `--auto-store-credential` | Store received credentials without prompting |
| `--auto-respond-credential-offer` | Reply to offers with a request |
| `--auto-respond-credential-request` | Issue credential on request |
| `--auto-respond-presentation-request` | Auto-build and send proof |
| `--auto-verify-presentation` | Verify received presentations |

### Wallet Types
| Value | Use case |
|-------|----------|
| `askar` | Indy AIP 1.0/2.0, JSON-LD VCs, hlindy format |
| `askar-anoncreds` | AnonCreds v2 (`anoncreds/` format) -- required for Traction |

### Multitenancy
```
--multitenant
--multitenant-admin
--jwt-secret <secret>
--admin-api-key <key>   # replaces --admin-insecure-mode
```

Create a tenant:
```bash
curl -s -X POST "$FABER/multitenancy/wallet" \
  -H "Content-Type: application/json" \
  -H "X-API-Key: <key>" \
  -d '{"wallet_name":"tenant1","wallet_key":"t1key","wallet_type":"askar","label":"Tenant 1"}' \
  | jq '{wallet_id:.wallet_id, token:.token}'
# Use returned token as: -H "Authorization: Bearer <token>"
```

### Revocation
```
--tails-server-base-url <url>   # required when support_revocation: true
```
