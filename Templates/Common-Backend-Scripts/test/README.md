# Test driver
Test driver is a shell script that builds the sample [MortgageApplication](../../../zBuilder/MortgageApplication) with [zBuilder.sh](../zBuilder.sh) and the [zBuilder sample configuration](../../../zBuilder/build), and generates a Wazi Deploy deployment plan with [wazideploy-generate.sh](../wazideploy-generate.sh). It does not clone the application from another repository, and it does not upload to or download from an artifact repository.

## Pre-requisite
* Installed and configured IBM Dependency Based Build 3.0 or later. `DBB_HOME` must be set.
* A clone of this repository on z/OS UNIX System Services.
* The pipeline backend scripts configuration in [pipelineBackend.config](../pipelineBackend.config) matching your environment (for instance `HLQPrefix` and the DBB metadata store), and the datasets and metadata store settings in [zBuilder/build](../../../zBuilder/build) matching your system.
* Wazi Deploy installed, and `wdDeploymentMethod` in [pipelineBackend.config](../pipelineBackend.config) pointing to an existing deployment method file (required by `testMortgageApplication-Main-Pkg-Build-1`).

## Instruction to run
The test driver runs directly on z/OS UNIX System Services, from a clone of this repository.

1. Locate testGenericWrapper.sh in your clone on z/OS UNIX System Services.
1. Make sure `DBB_HOME` is set in your session.
1. Set `PIPELINE_WORKSPACE` to an existing directory on z/OS UNIX System Services. It is used as build root directory.
1. Optionally, set `verbose` in the test configuration section of the script to `-v` to enable verbose logging of zBuilder.sh
1. Invoke the script as example below

Based on its own location within the clone, the script temporarily sets the following environment variables for the duration of the test run. Your profile is not modified.

Variable | Value
---------- | ----------------------------------------------------------------------------------------
`PIPELINE_SCRIPTS` | `<clone>/Templates/Common-Backend-Scripts`, also added to `PATH`
`DBB_BUILD` | `<clone>/zBuilder/build`

Sample Invocation

```
export PIPELINE_WORKSPACE=/u/ibmuser/workspace_cbs
bash Templates/Common-Backend-Scripts/test/testGenericWrapper.sh
```

The test driver outputs a test summary at the end of the execution:

```
Test Summary
============
 testMortgageApplication-Main-Bld-Build-0 	 passed , rc=0
 testMortgageApplication-Main-Pkg-Build-1 	 passed , rc=0
 testMortgageApplication-Main-Ucd-Build-2 	 passed , rc=0
```

The scenarios run in sequence. The run stops after the first failed scenario.

## Test process overview

The test script is running through the below stages:
1. Validation that `PIPELINE_WORKSPACE` is set and that the directory exists
1. Staging of the zBuilder extension [CreateIDDComponentVersion](../../../zBuilder/extensions/CreateIDDComponentVersion) into `$DBB_BUILD` (`CreateIDDComponentVersion.yaml` and `groovy/CreateIDDComponentVersion.groovy`), because [dbb-build.yaml](../../../zBuilder/build/dbb-build.yaml) includes it. The staged files are ignored by git.
1. For each test scenario:
   1. Creation of a unique workspace per test scenario, based on a counter and a timestamp, e.g. `$PIPELINE_WORKSPACE/MortApp/main/build-1-20261201-134015`
   1. Linking `<clone>/zBuilder/MortgageApplication` into the workspace, because zBuilder.sh expects the application below the workspace
   1. Invocation of `zBuilder.sh -w <workspace> -a MortgageApplication -b main -p build -t <lifecycle>`
   1. Only `testMortgageApplication-Main-Pkg-Build-1`: Lookup of the local package tar in `<workspace>/logs/packages/deployment`, and invocation of `wazideploy-generate.sh -w <workspace> -a MortgageApplication -i <local package tar> -o applicationArchive.tar`

### Test scenarios

Test | Description
---------- | ----------------------------------------------------------------------------------------
testMortgageApplication-Main-Bld-Build-0 | Full build using the zBuilder lifecycle `full`
testMortgageApplication-Main-Pkg-Build-1 | Full build using the zBuilder lifecycle `package` (creates the package tar locally, no `PackageInit` and no `Publish`), followed by `wazideploy-generate.sh` using the local tar file as package input. The build identifier (`-i`) is set to the counter and timestamp of the workspace.
testMortgageApplication-Main-Ucd-Build-2 | Full build using the zBuilder lifecycle `ucd`, which is the lifecycle `package` followed by the `CreateIDDComponentVersion` task of the zBuilder extension. The test checks that the local package tar and the IDD `shiplist.xml` were created by the run. The task runs with `EXECUTE_BUZTOOL=false`, which is set for the task in [zBuilder/MortgageApplication/dbb-app.yaml](../../../zBuilder/MortgageApplication/dbb-app.yaml), so `buztool.sh` is not invoked and no IDD server is required.

## Assumptions / Limitations
* The lifecycle `package` is defined in [dbb-build.yaml](../../../zBuilder/build/dbb-build.yaml). It runs the `Package` task without the `Publish` task. Copy it to your `$DBB_BUILD` if it is not the clone's `zBuilder/build`.
* `wazideploy-generate.sh` is called without `-P` and `-I`, so that it does not compute the package url in the artifact repository. The `-o` option points to `<workspace>/deployPkgDir/applicationArchive.tar`, which is the convention shared with `wazideploy-deploy.sh`.
* The package tar is created by the zBuilder `Package` task in `logs/packages/deployment/<application>-<branch>-<buildIdentifier>-deploy.tar` and copied recursively by `zBuilder.sh` to `<workspace>/logs/packages/deployment`. `findPackageTar` selects it by the build identifier of the run, because the `logs` folder of the application in the clone keeps the packages of previous runs.
* The zBuilder logs are written to the `logs` folder of the application in the clone (ignored by git) and are copied by zBuilder.sh to `<workspace>/logs`.
* Workspaces are not removed, neither before nor at the end of the run, so that the build outputs and logs can be reviewed. Remove old workspaces manually.
