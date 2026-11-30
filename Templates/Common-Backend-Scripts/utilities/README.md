# Contents

This folder contains utility scripts, that are sourced by the primary common backend scripts.

| File | Description |
|------|-------------|
| `baselineRefUtils.sh` | Reads `baselineRef.yaml` with correct encoding and resolves the baseline reference for a given branch. |
| `dbbzBuilderUtils.sh` | zBuilder-specific helpers used by `zBuilder.sh` (baseline computation, build list evaluation). |
| `packagingUtilities.sh` | Packaging helpers used by the release and impact lifecycles. |
| `prepareLogsUtils.sh` | Exposes `prepareLogs` — tars the pipeline log directory so the orchestrator can download it. Called by `zBuilder.sh -l`. |