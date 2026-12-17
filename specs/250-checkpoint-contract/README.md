# Read an output and its proof at a chosen checkpoint

## Who this is for

As an engine implementer, you need a checkpoint's exact meaning, its source owner and the experiment's limits before writing a storage prototype. As a reviewer, you need to see which statements come from inspected source and which choices still need a ruling.

This is the **checkpoint contract** for [the checkpoint contract ticket](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/250). Source observations are bound in [the inventory](sources.json). Its behavioural choices were decided on 9 December 2026 ([the decisions](spec.md#decisions-recorded-9-december-2026)): the stable point is always served, other points are held by one cursor per exponential depth band, there are no sessions, and a read at a point not held is refused by name. The experiment proposal is not approved for this host; large-state measurements wait for a separate machine. No engine, model conformance, storage winner or feasibility verdict is delivered by these documents.

```mermaid
flowchart TD
    C[Draft checkpoint contract] -->|recorded decision| F[Frozen semantics and limits]
    F -->|bounded measurements| E[Storage experiment]
    E -->|measured review| D[GO or NO-GO]
```

The diagram shows the required order. The behavioural decisions were recorded on 9 December 2026; the numerical limits are not approved for this host. [The feasibility decision](https://github.com/lambdasistemi/cardano-utxo-csmt/issues/253) owns GO or NO-GO; this ticket cannot choose a representation in advance.

Read [the contract](spec.md), then [source and model correspondence](correspondence.md), [package ownership](ownership.md), and [the measurement proposal](measurements.md). [Experiment inputs](experiment.json) and [acceptance cases](acceptance.json) are machine readable. Each unexecuted case has a null receipt and remains unverified.

## What can be checked now

The JSON files can be parsed using a real JSON parser:

```bash
jq -e '.schema_version == 1 and .status == "source-inventory-only" and (.sources | length > 0)' specs/250-checkpoint-contract/sources.json
jq -e '.schema_version == 1 and .status == "superseded-not-approved-for-this-host" and .approved_envelope == null and .feasibility_verdict == null' specs/250-checkpoint-contract/experiment.json
jq -e '.schema_version == 1 and .status == "draft-unverified" and all(.cases[]; .status == "unverified" and .receipt == null)' specs/250-checkpoint-contract/acceptance.json
```

These commands check the documents' shape and their recorded state. They do not run checkpoint behavior or establish a performance limit. The acceptance manifest specifies the observations and controls for later executable cases; no checkpoint runner exists in this ticket.

Run the repository's aggregate recipe `nix develop --quiet -c just CI` before push. Setup failures and hosted CI remain separate from document parsing and source inspection.
