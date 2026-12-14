---
name: retriever-cli
description: Execute SQL queries against Datadog Retriever (DDSQL/Beagle, Trino, DataFusion)
---

# retriever-cli

Run SQL queries against Datadog's Retriever service.

## Usage

When the user asks to run a query, execute it with `retriever-cli`:

```bash
# DDSQL/Beagle (default)
retriever-cli -d us1.staging.dog -q 'SELECT ...'

# Trino
retriever-cli -d us1.staging.dog -e trino -q 'SELECT ...'

# DataFusion
retriever-cli -d us1.staging.dog -e substrait -q 'SELECT ...'
```

## Engines

- `ddsql` (default) - DDSQL/Beagle
- `trino` - Trino
- `substrait` - DataFusion

## Options

- `-e <engine>` - execution engine
- `-d <datacenter>` - default `us1.staging.dog`
- `-q '<sql>'` - the query
- `--timeout <duration>` - e.g. `10m`, `1h` (default 5m)
- `--json` - output JSON for parsing

## Shareable Pup Links

When referencing a query reproduction in a PR description or Slack message, use `retriever-cli link` with the same flags to generate a clickable Pup URL instead of pasting a raw `retriever-cli` shell command:

```bash
retriever-cli link -d us1.staging.dog -o 2 -e substrait --settings dialect=usersql -q 'SELECT ...'
```

## Comparing Against Current UserSQL Product Behavior

When checking parity for native UserSQL (`-e substrait --settings dialect=usersql`), compare against the **DDSQL Editor / AQA** product path rather than raw Retriever Trino (`-e trino`), because AQA's UserSQL translator applies its own allowlists and rewrites on top of Trino:

```bash
pup ddsql table --query "SELECT ..." -o table
```

For a clickable DDSQL Editor link in a PR description, URL-encode the query into the `q` parameter:

- Staging: `https://dd.datad0g.com/ddsql/editor?q=<urlencoded-sql>`
- Prod: `https://dd.datadoghq.com/ddsql/editor?q=<urlencoded-sql>`
