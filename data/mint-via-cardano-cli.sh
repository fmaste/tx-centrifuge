#!/usr/bin/env bash
#
# An "external" builder helper for tx-centrifuge that produces the same
# transaction shape as the built-in "mint" builder, but assembles it with
# `cardano-cli transaction build-raw` instead of cardano-api, and calibrates
# its redeemer and execution units with cardano-node's `calibrate-script`
# instead of taking them from the config.
#
# Point a builder at it:
#
#   "builder": {
#     "type": "external",
#     "params": {
#       "command": [ "data/mint-via-cardano-cli.sh",
#                    "--script-file", "data/LoopV3.plutus" ],
#       "inputs_per_tx": 1,
#       "destination_signing_keys": [ "dest0.skey" ],
#       "response_timeout_seconds": 300
#     },
#     "recycle": { "type": "on_pull" }
#   }
#
# Note the timeout: calibration runs before the first transaction is answered
# and can take a while, so give the first response room. Everything after it is
# a few cardano-cli invocations per transaction, which is why this caps out
# somewhere in the low hundreds of TPS — the built-in "mint" builder exists so
# the fast path never pays that.
#
# The chain's facts — network, protocol parameters, node config path — arrive
# in the init line, so they are not configured here and cannot drift from what
# the generator is actually submitting to. --protocol-params, --testnet-magic
# and --mainnet remain as overrides for driving this by hand.
#
# Requires on PATH: cardano-cli, calibrate-script (cardano-node's
# bench/tx-generator), jq, awk.
#
# == What it builds
#
# Exactly the built-in's shape, for the same reasons (see
# lib/cardano/Cardano/Benchmarking/TxCentrifuge/TxAssembly/README.md):
#
#   call 1       reserve the first offered fund as collateral, answer "drop"
#   call 2       spend the batch, mint 1 token, turn the whole batch into the
#                token UTxO — no change output, so nothing is recycled
#   call 3..n    spend the batch and the token UTxO, mint 1 more token, recreate
#                the token UTxO unchanged and pay the change to a destination
#
# The token UTxO lives at an address this script generates for itself, never at a
# destination address: tx-centrifuge recycles an output only when its address
# matches a destination, and a recycled fund is accounted in lovelace alone, so
# a token sitting at a destination would be silently dropped from the books.
#
# == What it cannot do
#
# Nothing here recovers from a rollback. The token UTxO is chained from the
# previous transaction's id, so a transaction that never reaches the chain
# strands it, and this script has no way to notice — same trade as the built-in,
# and fine for a benchmark where a run is a measurement.

set -euo pipefail

#-------------------------------------------------------------------------------
# Arguments.
#-------------------------------------------------------------------------------

SCRIPT_FILE=""
PPARAMS=""
NETWORK=()
FEE=""
STRATEGY="txbudget"
WORK_DIR=""
ASSET_NAME_HEX="7463"   # "tc", the same two bytes the built-in mints

die() { printf 'mint-via-cardano-cli: %s\n' "$*" >&2; exit 1; }
note() { printf 'mint-via-cardano-cli: %s\n' "$*" >&2; }

while [ $# -gt 0 ]; do
  case "$1" in
    --script-file)     SCRIPT_FILE="$2"; shift 2 ;;
    --protocol-params) PPARAMS="$2"; shift 2 ;;
    --testnet-magic)   NETWORK=(--testnet-magic "$2"); shift 2 ;;
    --mainnet)         NETWORK=(--mainnet); shift 1 ;;
    --fee)             FEE="$2"; shift 2 ;;
    --strategy)        STRATEGY="$2"; shift 2 ;;
    --work-dir)        WORK_DIR="$2"; shift 2 ;;
    --asset-name-hex)  ASSET_NAME_HEX="$2"; shift 2 ;;
    *) die "unknown argument: $1" ;;
  esac
done

[ -n "$SCRIPT_FILE" ] || die "--script-file is required"
[ -r "$SCRIPT_FILE" ] || die "--script-file is not readable: $SCRIPT_FILE"
[ -z "$PPARAMS" ] || [ -r "$PPARAMS" ] \
  || die "--protocol-params is not readable: $PPARAMS"

for tool in cardano-cli calibrate-script jq awk; do
  command -v "$tool" >/dev/null 2>&1 || die "$tool is not on PATH"
done

if [ -z "$WORK_DIR" ]; then
  WORK_DIR="$(mktemp -d)"
  trap 'rm -rf "$WORK_DIR"' EXIT
else
  mkdir -p "$WORK_DIR"
fi

#-------------------------------------------------------------------------------
# The init line: era and destinations.
#-------------------------------------------------------------------------------

IFS= read -r init_line || die "stdin closed before the init line"

ERA="$(printf '%s' "$init_line" | jq -r '.init.era')"
VERSION="$(printf '%s' "$init_line" | jq -r '.init.version')"
DEST_ADDR="$(printf '%s' "$init_line" | jq -r '.init.destinations[0]')"

# A version this helper predates may still speak a superset it understands, and
# added keys are not a break — so refuse only versions BELOW the one written
# against, never above.
[ "$VERSION" -ge 1 ] 2>/dev/null \
  || die "unsupported protocol version $VERSION (this helper needs >= 1)"
[ -n "$DEST_ADDR" ] && [ "$DEST_ADDR" != "null" ] || die "init carried no destinations"

# The chain's facts come from the init line, so this helper cannot be pointed
# at a different chain than the generator submits to. The flags stay as
# overrides for driving it by hand.
if [ ${#NETWORK[@]} -eq 0 ]; then
  if [ "$(printf '%s' "$init_line" | jq -r '.init.network.mainnet')" = "true" ]; then
    NETWORK=(--mainnet)
  else
    magic="$(printf '%s' "$init_line" | jq -r '.init.network.magic')"
    [ -n "$magic" ] && [ "$magic" != "null" ] \
      || die "init carried no network and neither --mainnet nor --testnet-magic was given"
    NETWORK=(--testnet-magic "$magic")
  fi
  note "network from init: ${NETWORK[*]}"
fi

# The parameters arrive as the ledger's own PParams JSON, which is exactly what
# --protocol-params-file reads, so writing the object to a file is all it takes.
if [ -z "$PPARAMS" ]; then
  printf '%s' "$init_line" | jq -e '.init.protocol_parameters' >/dev/null 2>&1 \
    || die "the init line carried no protocol_parameters and --protocol-params \
was not given; build-raw cannot build a script transaction without them"
  PPARAMS="$WORK_DIR/pparams.json"
  printf '%s' "$init_line" | jq '.init.protocol_parameters' > "$PPARAMS"
  note "protocol parameters from init, written to $PPARAMS"
fi

# cardano-cli groups transaction commands under an era: "conway", "dijkstra",
# ... The init names the era tx-centrifuge builds in, which is the one this must
# produce, so lower-case it into the subcommand.
ERA_CMD="$(printf '%s' "$ERA" | tr '[:upper:]' '[:lower:]')"
note "era $ERA (cardano-cli subcommand '$ERA_CMD'), paying change to $DEST_ADDR"

#-------------------------------------------------------------------------------
# Calibration, once, before the first transaction is answered.
#
# calibrate-script searches for the redeemer that exhausts the chosen budget and
# reports what it costs. It writes summaries_<script>.json into the working
# directory, keyed by the strategy name for the unscaled baseline run.
#-------------------------------------------------------------------------------

note "calibrating $SCRIPT_FILE with strategy $STRATEGY (this is the slow step)"
(
  cd "$WORK_DIR"
  calibrate-script run "$SCRIPT_FILE" "$STRATEGY" --param "$PPARAMS" >&2
) || die "calibrate-script failed"

SUMMARIES="$(ls "$WORK_DIR"/summaries_*.json 2>/dev/null | head -n 1)"
[ -n "$SUMMARIES" ] || die "calibrate-script wrote no summaries_*.json in $WORK_DIR"

# The baseline entry is keyed by the bare strategy name; the scaled runs append
# their factors to it. Prefer the baseline, fall back to the first entry.
read -r REDEEMER_INT STEPS MEMORY <<EOF
$(jq -r --arg s "$STRATEGY" '
    (.[$s] // (to_entries | .[0].value)) as $b
    | "\($b.scriptArgRedeemer.int) \($b.budgetUsedPerTxInput.steps) \($b.budgetUsedPerTxInput.memory)"
  ' "$SUMMARIES")
EOF

[ -n "$REDEEMER_INT" ] && [ "$REDEEMER_INT" != "null" ] \
  || die "could not read scriptArgRedeemer.int from $SUMMARIES"
note "calibrated: redeemer {\"int\": $REDEEMER_INT}, steps $STEPS, memory $MEMORY"

#-------------------------------------------------------------------------------
# Fee.
#
# build-raw states the fee, so it has to be at least the ledger's minimum:
#
#   minFee = size * txFeePerByte + txFeeFixed + txscriptfee(prices, units)
#
# The last two terms are known now; only size is not, so a margin is added for
# it. --fee overrides the whole calculation.
#-------------------------------------------------------------------------------

if [ -z "$FEE" ]; then
  FEE="$(jq -r '
      # tolerate both the cli spelling and the ledger one
      (.executionUnitPrices.priceMemory // .prices.prMem)   as $pm
    | (.executionUnitPrices.priceSteps  // .prices.prSteps) as $ps
    | (.txFeeFixed   // .minFeeConstant   // .minFeeB)      as $fixed
    | (.txFeePerByte // .minFeeCoefficient // .minFeeA)     as $perbyte
    | [$pm, $ps, $fixed, $perbyte] | @tsv
    ' "$PPARAMS" \
    | awk -v mem="$MEMORY" -v steps="$STEPS" '
        { script = mem * $1 + steps * $2
          # ceiling, then a 1000-byte allowance for the size term
          printf "%d\n", int(script) + (script > int(script) ? 1 : 0) + $3 + 1000 * $4 }')"
  [ -n "$FEE" ] && [ "$FEE" != "0" ] || die "could not derive a fee from $PPARAMS; pass --fee"
  note "fee not given, using $FEE lovelace (script fee + txFeeFixed + 1000 bytes of margin)"
else
  note "fee $FEE lovelace (given)"
fi

#-------------------------------------------------------------------------------
# Keys and the policy.
#
# The token UTxO needs an address this script can spend, and one that is NOT a
# destination. Generating a key here gives both — and the generated .skey tells
# us the text-envelope "type" string to reuse when materialising the funds'
# keys, so it never has to be hardcoded.
#-------------------------------------------------------------------------------

cardano-cli address key-gen \
  --verification-key-file "$WORK_DIR/token-utxo.vkey" \
  --signing-key-file      "$WORK_DIR/token-utxo.skey"

TOKEN_UTXO_ADDR="$(cardano-cli address build \
                  --payment-verification-key-file "$WORK_DIR/token-utxo.vkey" \
                  "${NETWORK[@]}")"
SKEY_TYPE="$(jq -r '.type' "$WORK_DIR/token-utxo.skey")"

POLICY_ID="$(cardano-cli "$ERA_CMD" transaction policyid \
               --script-file "$SCRIPT_FILE")"
ASSET="$POLICY_ID.$ASSET_NAME_HEX"

note "policy $POLICY_ID, asset $ASSET, token UTxO address $TOKEN_UTXO_ADDR"

# Write one of the funds' CBOR-hex keys out as a .skey cardano-cli will read.
# $1 the hex from the wire, $2 the file to write.
write_skey() {
  jq -n --arg t "$SKEY_TYPE" --arg c "$1" \
    '{type: $t, description: "", cborHex: $c}' > "$2"
}

#-------------------------------------------------------------------------------
# State carried between requests.
#-------------------------------------------------------------------------------

COLLATERAL_TXIN=""          # reserved on the first request, never spent
TOKEN_UTXO_TXIN=""             # empty until the bootstrap transaction
TOKEN_UTXO_LOVELACE=""
TOKEN_UTXO_QUANTITY=0

respond() { printf '%s\n' "$1"; }
respond_drop()  { respond "$(jq -nc --arg r "$1" '{drop: $r}')"; }
respond_abort() { respond "$(jq -nc --arg r "$1" '{abort: $r}')"; exit 1; }

#-------------------------------------------------------------------------------
# The request loop.
#-------------------------------------------------------------------------------

while IFS= read -r line; do
  # The funds offered for this transaction, as parallel arrays.
  mapfile -t TXINS    < <(printf '%s' "$line" | jq -r '.funds[].tx_in')
  mapfile -t LOVELACE < <(printf '%s' "$line" | jq -r '.funds[].lovelace')
  mapfile -t SKEYHEX  < <(printf '%s' "$line" | jq -r '.funds[].skey_cbor_hex')

  if [ "${#TXINS[@]}" -eq 0 ]; then
    respond_abort "a request offered no funds"
  fi

  TOTAL_IN=0
  for amount in "${LOVELACE[@]}"; do TOTAL_IN=$(( TOTAL_IN + amount )); done
  CHANGE=$(( TOTAL_IN - FEE ))

  # --- Request 1: reserve the collateral and drop the batch. The ledger wants
  # collateral on any transaction carrying redeemers, and a collateral UTxO must
  # stay unspent, so it cannot also be an input. Dropping is how a fund leaves
  # the queue for good.
  if [ -z "$COLLATERAL_TXIN" ]; then
    COLLATERAL_TXIN="${TXINS[0]}"
    write_skey "${SKEYHEX[0]}" "$WORK_DIR/collateral.skey"
    note "reserved $COLLATERAL_TXIN (${LOVELACE[0]} lovelace) as collateral"
    respond_drop "reserved $COLLATERAL_TXIN as this helper's collateral"
    continue
  fi

  # A recovery re-query can hand back a fund this helper is already using.
  for txin in "${TXINS[@]}"; do
    if [ "$txin" = "$COLLATERAL_TXIN" ] || [ "$txin" = "$TOKEN_UTXO_TXIN" ]; then
      respond_abort "fund $txin is this helper's collateral or token UTxO, offered back as spendable"
    fi
  done

  if [ "$CHANGE" -le 0 ]; then
    respond_drop "inputs ($TOTAL_IN lovelace) do not cover the fee ($FEE)"
    continue
  fi

  # --- Assemble the common parts.
  ARGS=()
  SIGN_ARGS=()
  for i in "${!TXINS[@]}"; do
    ARGS+=(--tx-in "${TXINS[$i]}")
    write_skey "${SKEYHEX[$i]}" "$WORK_DIR/fund-$i.skey"
    SIGN_ARGS+=(--signing-key-file "$WORK_DIR/fund-$i.skey")
  done
  SIGN_ARGS+=(--signing-key-file "$WORK_DIR/collateral.skey")

  if [ -z "$TOKEN_UTXO_TXIN" ]; then
    # --- Bootstrap: no token UTxO to spend, so the batch becomes one. Its whole
    # value less the fee is parked there and no change output is made, which is
    # why this transaction recycles nothing.
    NEW_QUANTITY=1
    NEW_TOKEN_UTXO_LOVELACE="$CHANGE"
    ARGS+=(--tx-out "$TOKEN_UTXO_ADDR+$NEW_TOKEN_UTXO_LOVELACE+$NEW_QUANTITY $ASSET")
  else
    # --- Steady state: spend the token UTxO and recreate it one token richer, at
    # the same lovelace, and pay the key-side change to a destination so
    # tx-centrifuge recycles it.
    NEW_QUANTITY=$(( TOKEN_UTXO_QUANTITY + 1 ))
    NEW_TOKEN_UTXO_LOVELACE="$TOKEN_UTXO_LOVELACE"
    ARGS+=(--tx-in "$TOKEN_UTXO_TXIN")
    ARGS+=(--tx-out "$TOKEN_UTXO_ADDR+$NEW_TOKEN_UTXO_LOVELACE+$NEW_QUANTITY $ASSET")
    ARGS+=(--tx-out "$DEST_ADDR+$CHANGE")
    SIGN_ARGS+=(--signing-key-file "$WORK_DIR/token-utxo.skey")
  fi

  # The mint field is what puts the policy in the scripts-needed set and makes
  # the script run. One policy is one invocation however much is minted, so the
  # quantity is 1: the cheapest value that keeps the field non-empty.
  ARGS+=(--mint "1 $ASSET"
         --mint-script-file "$SCRIPT_FILE"
         --mint-redeemer-value "$REDEEMER_INT"
         --mint-execution-units "($STEPS,$MEMORY)"
         --tx-in-collateral "$COLLATERAL_TXIN"
         --fee "$FEE"
         --protocol-params-file "$PPARAMS")

  if ! cardano-cli "$ERA_CMD" transaction build-raw \
         "${ARGS[@]}" --out-file "$WORK_DIR/body.json" 2>"$WORK_DIR/err"; then
    respond_abort "build-raw failed: $(tr '\n' ' ' < "$WORK_DIR/err")"
  fi

  if ! cardano-cli "$ERA_CMD" transaction sign \
         --tx-body-file "$WORK_DIR/body.json" \
         "${SIGN_ARGS[@]}" \
         --out-file "$WORK_DIR/signed.json" 2>"$WORK_DIR/err"; then
    respond_abort "sign failed: $(tr '\n' ' ' < "$WORK_DIR/err")"
  fi

  # The token UTxO is output 0 of this transaction, which is how the next one finds
  # it. The id comes off the body, so it is known before signing.
  TXID="$(cardano-cli "$ERA_CMD" transaction txid --tx-file "$WORK_DIR/signed.json")"
  TOKEN_UTXO_TXIN="$TXID#0"
  TOKEN_UTXO_LOVELACE="$NEW_TOKEN_UTXO_LOVELACE"
  TOKEN_UTXO_QUANTITY="$NEW_QUANTITY"

  # A signed transaction's text envelope already holds exactly the CBOR
  # tx-centrifuge wants: the era's mempool encoding, hex.
  respond "$(jq -c '{tx_cbor_hex: .cborHex}' "$WORK_DIR/signed.json")"
done

# stdin at EOF means tx-centrifuge is gone.
note "stdin closed, exiting"
