# CreateIDDComponentVersion Custom Task

## Overview

The `CreateIDDComponentVersion` custom Groovy task generates an IBM DevOps Deploy (IDD, formerly UrbanCode Deploy) shiplist XML file from the DBB build report of the current zBuilder build, then invokes `buztool.sh` to register a new IDD component version.

The task is a zBuilder `TaskScript` and processes the build report of the current build only.

## Contents

| File | Description |
| --- | --- |
| `groovy/CreateIDDComponentVersion.groovy` | Groovy task script (reads the build report, generates the shiplist, calls buztool). |
| `CreateIDDComponentVersion.yaml` | Task and variable configuration — include in `dbb-build.yaml`. |

## Prerequisites

- IBM DBB 3.0 or later with zBuilder.
- IBM DevOps Deploy agent installed on z/OS USS with `buztool.sh` accessible.
- `buztool.sh` version that supports the `-o` output-properties option (UrbanCode Deploy 6.2.6+).
- For the IDD packaging format v2: UrbanCode Deploy 7.2.1 or later, or IBM DevOps Deploy, and a buztool property file (`IDD_BUZTOOL_PROPERTY_FILE`) that maps the deploy types of the build outputs to copy types, see [Deploy type to copy type mapping](#deploy-type-to-copy-type-mapping-v2-package-format).
- To create shiplist entries for deleted members, the [ProcessDeletedFiles](../ProcessDeletedFiles) extension must run before this task. It adds the `DELETE_RECORD` entries to the build report.

## Installation

### 1. Copy Files

Copy both files to your `$DBB_BUILD` directory:

```
$DBB_BUILD/
├── groovy/
│   └── CreateIDDComponentVersion.groovy   ← must be in groovy/ subdirectory
└── CreateIDDComponentVersion.yaml
```

> **Note:** The Groovy script must reside in the `$DBB_BUILD/groovy` subdirectory so it is automatically discovered by the task configuration.

### 2. Configure Variables

Edit `CreateIDDComponentVersion.yaml` (or override in `dbb-app.yaml`). The values below are the defaults of the sample file.

| Variable | Required | Sample value | Description |
| --- | --- | --- | --- |
| `IDD_BUZTOOL_PATH` | ✅ | `/var/ucd/agent/bin/buztool.sh` | Absolute USS path to `buztool.sh` |
| `IDD_COMPONENT` | ✅ | `${APPLICATION}-Comp` | Name of the IDD component to create the version in |
| `IDD_VERSION_NAME` | Optional | `${BUILD_IDENTIFIER}` | Explicit version name; omit to let IDD assign one |
| `IDD_V2_PACKAGE_FORMAT` | Optional | `"true"` | `"true"` to use the IDD v2 package format (`createzosversion2`) |
| `IDD_BUZTOOL_PROPERTY_FILE` | ✅ for v2 | `/var/ucd/agent/conf/artifactrepository/myapp.properties` | buztool property file (`-prop`). Defines the deployType to copyType mapping, see below |
| `EXECUTE_BUZTOOL` | Optional | `false` | Boolean, default `true`. Set to `false` to generate the shiplist without calling `buztool.sh` |
| `IDD_PIPELINE_URL` | Optional | | CI pipeline URL — stored as version property |
| `IDD_PULL_REQUEST_URL` | Optional | | Pull/merge request URL — stored as version property |
| `IDD_GIT_BRANCH` | Optional | | Git branch — stored as version property |
| `IDD_GIT_COMMIT_URL_PREFIX` | Optional | | Git commit URL prefix for traceability links |
| `IDD_GIT_TREE_URL_PREFIX` | Optional | | Git tree URL prefix for source links |

The sample `CreateIDDComponentVersion.yaml` sets `EXECUTE_BUZTOOL` to `false`, so a build generates the shiplist only. Set it to `true` (or remove it) to create the component version.

The task stops with an assertion if `IDD_BUZTOOL_PATH`, `IDD_COMPONENT` or the build context variable `LOGS` is missing, or if `IDD_V2_PACKAGE_FORMAT` is `"true"` and `IDD_BUZTOOL_PROPERTY_FILE` is missing. The last check only applies if `buztool.sh` is executed.

### Deploy type to copy type mapping (v2 package format)

The copy type (`EXEC`, `BINARY` or `TEXT`) of each dataset is not configured in this task. The shiplist contains the `deployType` of the build output on every dataset container, and `buztool.sh` maps it to a copy type with the entries `deploytype.<DEPLOYTYPE>=<COPYTYPE>` of the property file passed with `-prop`. By default `LOAD` is mapped to `EXEC`, `OBJ` and `DBRM` to `BINARY`, and `TEXT` to `TEXT`. Any other deployType, for example `JCL` or `COPY`, must be added to the property file:

```
deploytype.JCL=TEXT
deploytype.COPY=TEXT
```

See [Creating z/OS component version using the v2 package format](https://www.ibm.com/docs/en/devops-deploy/8.2.2?topic=czcv-creating-zos-component-version-using-v2-package-format). For deleted members the deployType is not known, therefore the last qualifier of the dataset is used.

### 3. Integrate with `dbb-build.yaml`

Include the YAML file and add the task as a post-`Languages` step. The task reads the outputs of the build, so it needs to run after the `Languages` stage, and after `Package` if the package is created in the same lifecycle:

```yaml
include:
  - file: Languages.yaml
  - file: CreateIDDComponentVersion.yaml

lifecycles:
  - lifecycle: impact
    tasks:
      - Start
      - ScannerInit
      - MetadataInit
      - ImpactAnalysis
      - Languages              # Defined in Languages.yaml
      - task: CreateIDDComponentVersion  # Defined in CreateIDDComponentVersion.yaml
        condition: ${STATUS} == 2 || ${STATUS} == 0 # Skip task on build error or PREVIEW
      - Finish
```

## Sample in this repository

- [`zBuilder/build/dbb-build.yaml`](../../build/dbb-build.yaml) includes `CreateIDDComponentVersion.yaml` and defines the lifecycle `ucd`, which is the lifecycle `package` followed by this task.
- [`zBuilder/MortgageApplication/dbb-app.yaml`](../../MortgageApplication/dbb-app.yaml) sets `EXECUTE_BUZTOOL` to `false` for the task, because the tests have no IDD agent.
- [`Templates/Common-Backend-Scripts/test/testGenericWrapper.sh`](../../../Templates/Common-Backend-Scripts/test/testGenericWrapper.sh) stages the two files of this extension into `$DBB_BUILD`, runs the scenario `testMortgageApplication-Main-Ucd-Build-2` (`zBuilder.sh -t ucd`) and checks that the package tar and the `shiplist.xml` were created.

## How It Works

1. **Read configuration** — The required and optional variables are read from the build context.
2. **Read the build report** — Reads the in-memory build report of the current build (`BuildReportFactory.getBuildReport()`). The report is not modified. Collects the following records:

   | Record | Shiplist entry |
   | --- | --- |
   | `EXECUTE` and `COPY_TO_PDS` | PDS member in a `PDS` container |
   | `USS_RECORD` (`outputs` attribute) | file in a `directory` container |
   | `COPY_TO_UNIX` | file in a `directory` container |
   | `DELETE_RECORD` (`deletedBuildOutputs` attribute) | PDS member in the `<deleted>` section |

   Outputs with no `deployType` and `ZUNIT-TESTCASE` outputs are ignored. A `USS_RECORD` without the `outputs` attribute is skipped.
3. **Generate `shiplist.xml`** — Writes one shiplist entry per output and one `<deleted>` entry per deleted member, and writes the shiplist to `$LOGS/shiplist.xml`. Outputs that no longer exist on the system are skipped with a message, and an output is listed once only. A delete entry is always written, also when the same member name was built again into another dataset. The shiplist includes:
   - Optional CI pipeline, pull-request, and git branch properties at the version level.
   - DBB build-result URL and build properties.
   - Per-artifact git hash traceability links when `IDD_GIT_COMMIT_URL_PREFIX` and `IDD_GIT_TREE_URL_PREFIX` are set.
   - Dependency inputs from `DependencySet` records, for PDS members.
4. **Invoke buztool.sh** — Calls `buztool.sh createzosversion` (or `createzosversion2` for the v2 format) with `-c <component>`, `-s <shiplist>` and `-o <buztool.output>`. `-prop` and `-v` are added when `IDD_BUZTOOL_PROPERTY_FILE` and `IDD_VERSION_NAME` are set. The command is printed to the log. Logs the output properties from `buztool.output` and returns the buztool exit code.

If no shiplist entry is written, the task returns `0` (no-op), writes no shiplist and does not call `buztool.sh`. With `EXECUTE_BUZTOOL` set to `false` the shiplist is generated and the `buztool.sh` command is printed, but `buztool.sh` is not called.

## Output

| File | Description |
| --- | --- |
| `$LOGS/shiplist.xml` | Generated IDD shiplist |
| `$LOGS/buztool.output` | Output properties of `buztool.sh`, written by `buztool.sh` |

`$LOGS` is the zBuilder logs folder of the application. `zBuilder.sh` copies it to the build workspace.

## Example: IDD Packaging Format v2

```yaml
variables:
  - name: IDD_BUZTOOL_PATH
    value: "/var/ucd/agent/bin/buztool.sh"
  - name: IDD_COMPONENT
    value: "MortgageApplication"
  - name: IDD_BUZTOOL_PROPERTY_FILE
    value: "/u/build/conf/mortgageapp.ucd.properties"
  - name: IDD_V2_PACKAGE_FORMAT
    value: "true"
  - name: EXECUTE_BUZTOOL
    value: true
  - name: IDD_PIPELINE_URL
    value: "https://ci-server/job/MortgageApplication/42/"
  - name: IDD_GIT_BRANCH
    value: "main"
  - name: IDD_GIT_COMMIT_URL_PREFIX
    value: "https://github.com/org/mortgageapp/commit"
  - name: IDD_GIT_TREE_URL_PREFIX
    value: "https://github.com/org/mortgageapp/tree"
```
